;;; init-buffer-completion.el --- In-buffer completion -*- lexical-binding: t; -*-

;;; Commentary:

;; Company renders the in-buffer popup and `company-capf' bridges the standard
;; `completion-at-point-functions' chain.  LSP Mode keeps providing the native
;; Capf, so `company-capf' is the only backend: no language-specific Company
;; backend is installed and every candidate comes from the Capf list.
;;
;; The popup follows the VS Code suggestion widget: the first candidate is
;; preselected, TAB and RET accept it, the arrow keys move through the list,
;; Escape closes it, and the selected candidate is never inserted as you type.
;; LSP buffers query after a 10 ms pause with a one-character prefix, ordinary
;; buffers after 250 ms with two characters; a server trigger character skips
;; the prefix threshold through the LSP `:company-prefix-length' property.
;; Cape supplies file, keyword and current-buffer words as a local fallback.

;;; Code:

(require 'use-package)

(declare-function yas-reload-all "yasnippet" (&optional no-jit interactive))
(declare-function cape-dabbrev "cape" (&optional interactive))
(declare-function company-call-backend "company" (&rest args))
(declare-function company-capf "company-capf" (command &rest args))
(declare-function lsp-completion-at-point "lsp-completion" ())
(declare-function nerd-icons-codicon "nerd-icons" (icon-name))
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
`cape-dabbrev' scans the whole current buffer and keeps every
matching expansion.  Its cost grows with both buffer size and the
number of shared prefixes, so a large identifier-dense file can stall
completion for seconds.  Short buffers keep the exact full-buffer
scan; larger ones only look around point.  `buffer-size' and
`point' are character counts.")

(defvar my/cape-dabbrev-window (* 20 1024)
  "Characters scanned on each side of point for windowed dabbrev.
This keeps nearby candidates available in large buffers without an
O(buffer) scan on every completion request.")

(defun my/cape-dabbrev--scoped (capf)
  "Restrict CAPF's candidate scan to a window around point.
The window is widened to whole words at both edges, so a symbol that
straddles the boundary is scanned intact instead of offering a
truncated candidate.  Only the completion-table query is narrowed; the
field bounds and metadata are untouched, so Company still sees an
ordinary Capf result.  A labeled `with-restriction' is required because
`dabbrev--try-find' calls `widen' internally; a plain
`save-restriction'/`narrow-to-region' would not bound the scan."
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
Buffers larger than `my/cape-dabbrev-full-scan-limit' characters are
scanned only `my/cape-dabbrev-window' characters around point to avoid
an O(buffer) stall.  For an explicit full-buffer completion of a large
file use its stock interactive command, `M-x cape-dabbrev'."
  (unless (input-pending-p)
    (let ((capf (cape-dabbrev)))
      (if (and capf (> (buffer-size) my/cape-dabbrev-full-scan-limit))
          (my/cape-dabbrev--scoped capf)
        capf))))

(defun my/lsp-company-capf ()
  "Return the native LSP Capf for Company.
The completion table ends an interrupted query instead of letting
another completion style look up the stale prefix, and marks the lookup
as interruptible so Company runs it inside `while-no-input'.

The result stays exclusive.  A non-exclusive Capf makes
`completion--capf-wrapper' probe the table on every Company data lookup,
which re-queries the server and invalidates the markers that LSP Mode's
`:exit-function' edits with.  Where the server declines the position
entirely, the Capf returns nil and the Cape fallbacks in
`completion-at-point-functions' take over."
  (pcase (lsp-completion-at-point)
    (`(,beg ,end ,table . ,properties)
     `(,beg ,end
       ,(lambda (string predicate action)
          ;; `company--capf-wrapper' temporarily marks the buffer read-only
          ;; while a Capf is queried.  A slow server reply is awaited inside
          ;; that scope, so process filters and timers that write to the
          ;; buffer would fail.  The LSP table never edits the buffer, so
          ;; writing stays allowed for its duration.
          (let ((buffer-read-only nil)
                (inhibit-read-only t))
            (prog1 (funcall table string predicate action)
              ;; LSP can return an empty result or its last result when input
              ;; cancels a request. End the interrupted query before another
              ;; completion style or Capf looks up the old prefix.
              (when (and throw-on-input (input-pending-p))
                (throw throw-on-input t)))))
       :company-use-while-no-input t ,@properties))))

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

;;; Candidate icons

(defconst my/company-kind-icons
  '((array . "symbol_array")
    (boolean . "symbol_boolean")
    (class . "symbol_class")
    (color . "symbol_color")
    (constant . "symbol_constant")
    (constructor . "triangle_right")
    (enum . "symbol_enum")
    (enum-member . "symbol_enum_member")
    (event . "symbol_event")
    (field . "symbol_field")
    (file . "symbol_file")
    (folder . "folder")
    (function . "symbol_method")
    (interface . "symbol_interface")
    (keyword . "symbol_keyword")
    (method . "symbol_method")
    (module . "file_submodule")
    (numeric . "symbol_numeric")
    (operator . "symbol_operator")
    (property . "symbol_property")
    (reference . "references")
    (snippet . "symbol_snippet")
    (string . "symbol_string")
    (struct . "symbol_structure")
    (text . "symbol_key")
    (type-parameter . "list_unordered")
    (unit . "symbol_ruler")
    (value . "symbol_field")
    (variable . "symbol_variable"))
  "Completion kind to the codicon used in the popup margin.")

(defconst my/company-default-icon "symbol_misc"
  "Codicon used when a candidate kind has no mapping.")

(defun my/company-icon (kind)
  "Return the Nerd Icon glyph for completion KIND.
Return an empty string when `nerd-icons' or the icon is unavailable, so a
missing package leaves the popup usable without icons."
  (if (require 'nerd-icons nil t)
      (or (ignore-errors
            (nerd-icons-codicon
             (concat "nf-cod-" (or (alist-get kind my/company-kind-icons)
                                   my/company-default-icon))))
          "")
    ""))

(defun my/company-nerd-icons-margin (candidate _selected)
  "Return the popup margin for CANDIDATE with a Nerd Icon for its kind.
Company calls this with a nil CANDIDATE to measure the default margin."
  (when candidate
    (let ((icon (my/company-icon (ignore-errors
                                   (company-call-backend 'kind candidate)))))
      (unless (string-empty-p icon)
        (concat icon " ")))))

(use-package company
  :if (or (locate-library "company") use-package-always-ensure)
  :hook ((prog-mode . company-mode)
         (shell-mode . company-mode)
         (eshell-mode . company-mode)
         (conf-mode . company-mode)
         (company-mode . my/completion-setup-ignore-case))
  :custom
  ;; Every candidate comes from the Capf chain, never from a backend that
  ;; parses the buffer on its own.
  (company-backends '(company-capf))
  ;; The childframe widget is the whole popup, exactly as in VS Code: a single
  ;; candidate still gets a widget and nothing is previewed inline in the
  ;; buffer.
  (company-frontends '(company-childframe-frontend))
  (company-idle-delay 0.25)
  (company-minimum-prefix-length 2)
  ;; VS Code preselects the first candidate and keeps it selected, including
  ;; when it is the only match.
  (company-selection-default 0)
  (company-abort-on-unique-match nil)
  ;; Typing never gets blocked by a required match; a non-matching character
  ;; simply closes the popup, as in VS Code.
  (company-require-match nil)
  (company-selection-wrap-around t)
  (company-tooltip-limit 12)
  (company-tooltip-minimum-width 25)
  (company-tooltip-maximum-width 80)
  (company-tooltip-align-annotations t)
  (company-format-margin-function #'my/company-nerd-icons-margin)
  (tab-always-indent 'complete)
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
  ;; The childframe frontend lives in its own library.
  (require 'company-childframe)
  ;; `company-mode-map' already remaps `completion-at-point' and
  ;; `complete-symbol' to Company, so this mirrors the old manual trigger.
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
