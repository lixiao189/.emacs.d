;;; init-buffer-completion.el --- In-buffer completion -*- lexical-binding: t; -*-

;;; Commentary:

;; Company renders the popup and `company-capf' bridges the standard
;; `completion-at-point-functions' chain, so every candidate comes from a Capf
;; and no language-specific backend is installed.  The popup follows the VS
;; Code widget: first candidate preselected, TAB/RET accept it, arrows cycle,
;; Escape closes, and typing never accepts.  LSP buffers query after 10 ms with
;; one character, other buffers after 250 ms with two; a server trigger skips
;; the prefix threshold.  Cape supplies file, keyword and buffer words as the
;; local fallback.

;;; Code:

(require 'use-package)

(declare-function yas-reload-all "yasnippet" (&optional no-jit interactive))
(declare-function cape-dabbrev "cape" (&optional interactive))
(declare-function company-capf "company-capf" (command &rest args))
(declare-function lsp-completion-at-point "lsp-completion" ())
(declare-function lsp--capability-for-method "lsp-mode" (method))
(declare-function lsp-completion--looking-back-trigger-characterp "lsp-completion"
                  (trigger-characters))
(declare-function lsp:completion-options-trigger-characters? "lsp-protocol" (options))
(defvar cape-dabbrev-buffer-function)

(defconst my/lsp-company-settings
  '((company-idle-delay . 0.01)
    (company-minimum-prefix-length . 1))
  "Company settings for LSP completion buffers.")

(defvar-local my/lsp-company-previous-settings nil
  "Company variables and any local values from before LSP completion.")

(defun my/completion-setup-ignore-case ()
  "Make in-buffer completion case-insensitive, as in VS Code."
  (setq-local completion-ignore-case t))

(defvar my/cape-dabbrev-full-scan-limit (* 100 1024)
  "Buffers larger than this many characters use a windowed dabbrev scan.
`cape-dabbrev' keeps every matching expansion, so its cost grows with buffer
size and shared prefixes; large identifier-dense files would stall completion.")

(defvar my/cape-dabbrev-window (* 20 1024)
  "Characters scanned on each side of point for windowed dabbrev.")

(defun my/cape-dabbrev--scoped (capf)
  "Restrict CAPF's candidate scan to a window around point.
The window is widened to whole words so a symbol straddling the boundary is
scanned intact.  Only the completion-table query is narrowed, leaving field
bounds and metadata untouched.  The restriction must be labeled because
`dabbrev--try-find' calls `widen' internally, so `save-restriction' would not
bound the scan."
  (let ((table (nth 2 capf)))
    (setf (nth 2 capf)
          (lambda (string pred action)
            (if (or (eq action 'metadata) (eq (car-safe action) 'boundaries))
                (funcall table string pred action)
              (let ((lo (save-excursion
                          (goto-char (max (point-min) (- (point) my/cape-dabbrev-window)))
                          (skip-syntax-backward "w_")
                          (point)))
                    (hi (save-excursion
                          (goto-char (min (point-max) (+ (point) my/cape-dabbrev-window)))
                          (skip-syntax-forward "w_")
                          (point))))
                (with-restriction lo hi :label 'my/cape-dabbrev
                  (funcall table string pred action))))))
    capf))

(defun my/cape-dabbrev ()
  "Complete words from this buffer when user input is not pending.
Buffers above `my/cape-dabbrev-full-scan-limit' characters are scanned only
`my/cape-dabbrev-window' characters around point; `M-x cape-dabbrev' still
scans the whole buffer."
  (unless (input-pending-p)
    (let ((capf (cape-dabbrev)))
      (if (and capf (> (buffer-size) my/cape-dabbrev-full-scan-limit))
          (my/cape-dabbrev--scoped capf)
        capf))))

(defun my/lsp-completion-trigger-at-point-p ()
  "Non-nil when a server completion trigger character ends at point.
Unlike LSP Mode's own check, which scans two characters back from the symbol
start, this inspects only the text immediately before point.  That keeps the
real member-access triggers (dot, bracket, arrow, scope operator, quotes) but
refuses to read a closing delimiter as one: once a string literal's closing
quote is followed by a paren, the old scan skipped the paren and found the
quote, popping up an empty-prefix keyword list."
  (when (fboundp 'lsp-completion--looking-back-trigger-characterp)
    (when-let* ((capability (and (fboundp 'lsp--capability-for-method)
                                 (lsp--capability-for-method
                                  "textDocument/completion")))
                (triggers (lsp:completion-options-trigger-characters?
                           capability)))
      (lsp-completion--looking-back-trigger-characterp triggers))))

(defun my/lsp-company-capf ()
  "Return the native LSP Capf for Company.
The table ends an interrupted query instead of letting another completion
style look up the stale prefix, and marks the lookup interruptible.

LSP Mode reports an empty-prefix Capf as trigger-initiated by scanning two
characters back from the symbol start.  A call that ends in a string literal
whose closing quote is followed by a paren is therefore mistaken for the quote
trigger and pops up the keyword list.  The flag is kept only when a trigger
character really ends at point; otherwise it is dropped and the true (zero)
prefix length gates the popup.  The flag only matters for an empty prefix,
since a non-empty prefix already clears `company-minimum-prefix-length'.

The result stays exclusive: a non-exclusive Capf makes
`completion--capf-wrapper' probe the table on every data lookup, which
re-queries the server and invalidates the markers used by LSP Mode's
`:exit-function'.  Where the server declines the position, the Capf returns
nil and the Cape fallbacks take over."
  (pcase (lsp-completion-at-point)
    (`(,beg ,end ,table . ,properties)
     (let ((properties
            (if (and (eq (plist-get properties :company-prefix-length) t)
                     (= beg (point))
                     (not (my/lsp-completion-trigger-at-point-p)))
                (plist-put (copy-sequence properties)
                           :company-prefix-length nil)
              properties)))
       `(,beg ,end
         ,(lambda (string predicate action)
            ;; `company--capf-wrapper' marks the buffer read-only while a Capf
            ;; is queried; a slow server reply is awaited inside that scope, so
            ;; writing stays allowed for its duration.
            (let ((buffer-read-only nil)
                  (inhibit-read-only t))
              (prog1 (funcall table string predicate action)
                ;; An interrupted query can return an empty or stale result.
                ;; End it before another style looks up the old prefix.
                (when (and throw-on-input (input-pending-p))
                  (throw throw-on-input t)))))
         :company-use-while-no-input t ,@properties)))))

(defun my/lsp-setup-completion ()
  "Adjust native completion and popup thresholds in this buffer."
  (if (bound-and-true-p lsp-completion-mode)
      (progn
        (when (memq #'lsp-completion-at-point completion-at-point-functions)
          (setq-local completion-at-point-functions
                      (mapcar (lambda (capf)
                                (if (eq capf #'lsp-completion-at-point)
                                    #'my/lsp-company-capf
                                  capf))
                              (remq #'my/lsp-company-capf
                                    completion-at-point-functions))))
        (my/completion-setup-ignore-case)
        (unless my/lsp-company-previous-settings
          (dolist (setting my/lsp-company-settings)
            (let ((variable (car setting)))
              (push (cons variable (when (local-variable-p variable)
                                     (list (symbol-value variable))))
                    my/lsp-company-previous-settings)
              (set (make-local-variable variable) (cdr setting))))))
    (setq-local completion-at-point-functions
                (remq #'my/lsp-company-capf completion-at-point-functions))
    (dolist (setting my/lsp-company-previous-settings)
      (if (cdr setting)
          (set (car setting) (cadr setting))
        (kill-local-variable (car setting))))
    (setq my/lsp-company-previous-settings nil)))

(add-hook 'lsp-completion-mode-hook #'my/lsp-setup-completion)

(use-package company
  :if (or (locate-library "company") use-package-always-ensure)
  :hook ((prog-mode . company-mode)
         (shell-mode . company-mode)
         (eshell-mode . company-mode)
         (conf-mode . company-mode)
         (company-mode . my/completion-setup-ignore-case))
  :custom
  (company-backends '(company-capf)) ; candidates come only from the Capf chain
  (company-frontends '(company-childframe-frontend))
  (company-idle-delay 0.25)
  (company-minimum-prefix-length 2)
  ;; VS Code preselects the first candidate, including a unique match.
  (company-selection-default 0)
  (company-abort-on-unique-match nil)
  ;; Typing is never blocked by a required match.
  (company-require-match nil)
  (company-selection-wrap-around t)
  (company-tooltip-limit 12)
  (company-tooltip-minimum-width 25)
  (company-tooltip-maximum-width 80)
  (company-tooltip-align-annotations t)
  (company-format-margin-function nil)
  ;; TAB indents, like VS Code; when the popup is already open, the
  ;; `company-active-map' binding accepts the selected candidate instead.
  (tab-always-indent t)
  :bind (:map company-active-map
              ("TAB" . company-complete-selection)
              ("<tab>" . company-complete-selection)
              ("RET" . company-complete-selection)
              ("<return>" . company-complete-selection)
              ("<down>" . company-select-next)
              ("C-n" . company-select-next)
              ("<up>" . company-select-previous)
              ("C-p" . company-select-previous)
              ("M-TAB" . company-complete)
              ("<escape>" . company-abort))
  :config
  (require 'company-childframe)
  ;; A zero width removes the outline: on some builds its left inset renders as
  ;; a blank strip before the selected candidate.
  (setq company-childframe-border-width 0)
  ;; `company-mode-map' already remaps `completion-at-point' to Company.
  (keymap-set company-mode-map "M-<escape>" #'company-manual-begin))

(use-package cape
  :if (or (locate-library "cape") use-package-always-ensure)
  :after company
  :demand t
  :custom
  (cape-dabbrev-buffer-function #'current-buffer)
  :config
  (add-hook 'completion-at-point-functions #'cape-file 90)
  (add-hook 'completion-at-point-functions #'my/cape-dabbrev 90)
  (add-hook 'completion-at-point-functions #'cape-keyword 90))

(use-package yasnippet
  :if (or (locate-library "yasnippet") use-package-always-ensure)
  :hook (prog-mode . yas-minor-mode)
  :init
  (setq yas-verbosity 0)
  :config
  (yas-reload-all))

(provide 'init-buffer-completion)
;;; init-buffer-completion.el ends here
