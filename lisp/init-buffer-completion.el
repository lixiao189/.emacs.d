;;; init-buffer-completion.el --- In-buffer completion -*- lexical-binding: t; -*-

;;; Code:

(require 'use-package)

(declare-function yas-reload-all "yasnippet" (&optional no-jit interactive))
(declare-function cape-dabbrev "cape" (&optional interactive))
(declare-function cape-wrap-buster "cape" (capf &optional valid))
(declare-function lsp-completion-at-point "lsp-completion" ())
(defvar yas-verbosity)
(defconst my/lsp-corfu-settings
  '((corfu-auto-delay . 0.01)
    (corfu-auto-prefix . 1)
    (corfu-popupinfo-delay . nil))
  "Corfu settings for LSP completion buffers.")

(defvar-local my/lsp-corfu-previous-settings nil
  "Corfu variables and any local values from before LSP completion.")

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
field bounds and metadata are untouched, so Corfu still sees an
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

(defun my/lsp-nonexclusive-capf ()
  "Use the native LSP completion table with local candidate fallback."
  (pcase (lsp-completion-at-point)
    (`(,beg ,end ,table . ,properties)
     `(,beg ,end
       ,(lambda (string predicate action)
          (prog1 (funcall table string predicate action)
            ;; LSP can return an empty result or its last result when input
            ;; cancels a request. End the interrupted query before another
            ;; completion style or CAPF looks up the old prefix.
            (when (and throw-on-input (input-pending-p))
              (throw throw-on-input t))))
       :exclusive no ,@properties))))

(defun my/lsp-completion-capf ()
  "Refresh the LSP CAPF as the completion field changes."
  ;; Corfu keeps a completion table for the life of the popup. Cape
  ;; refreshes that table while LSP Mode retains its own complete-list cache.
  (if (fboundp 'cape-wrap-buster)
      (cape-wrap-buster #'my/lsp-nonexclusive-capf)
    (my/lsp-nonexclusive-capf)))

(defun my/lsp-setup-completion ()
  "Adjust native completion and popup documentation in this buffer."
  (if (bound-and-true-p lsp-completion-mode)
      (progn
        (when (memq #'lsp-completion-at-point completion-at-point-functions)
          (setq-local completion-at-point-functions
                      (mapcar (lambda (capf)
                                (if (eq capf #'lsp-completion-at-point)
                                    #'my/lsp-completion-capf
                                  capf))
                              (remq #'my/lsp-completion-capf
                                    completion-at-point-functions))))
        (my/completion-setup-ignore-case)
        (unless my/lsp-corfu-previous-settings
          (dolist (setting my/lsp-corfu-settings)
            (let ((variable (car setting)))
              (push (cons variable (when (local-variable-p variable)
                                     (list (symbol-value variable))))
                    my/lsp-corfu-previous-settings)
              (set (make-local-variable variable) (cdr setting))))))
    (setq-local completion-at-point-functions
                (remq #'my/lsp-completion-capf completion-at-point-functions))
    (dolist (setting my/lsp-corfu-previous-settings)
      (if (cdr setting)
          (set (car setting) (cadr setting))
        (kill-local-variable (car setting))))
    (setq my/lsp-corfu-previous-settings nil)))

(add-hook 'lsp-completion-mode-hook #'my/lsp-setup-completion)

(use-package corfu
  :if (or (locate-library "corfu") use-package-always-ensure)
  :hook ((prog-mode . corfu-mode)
         (shell-mode . corfu-mode)
         (eshell-mode . corfu-mode)
         (conf-mode . corfu-mode)
         (corfu-mode . my/completion-setup-ignore-case))
  :custom
  (corfu-auto t)
  (corfu-auto-delay 0.25)
  (corfu-auto-prefix 2)
  ;; Ordinary Corfu buffers trigger only from the delayed auto path.
  (corfu-auto-trigger "")
  (corfu-preselect 'first)
  (corfu-preview-current nil)
  (corfu-on-exact-match nil)
  (corfu-quit-at-boundary 'separator)
  (corfu-quit-no-match 'separator)
  (corfu-count 12)
  (corfu-min-width 25)
  (corfu-max-width 80)
  (corfu-cycle t)
  (corfu-scroll-margin 4)
  (tab-always-indent 'complete)
  :bind (:map corfu-map
              ("TAB" . corfu-insert)
              ("<tab>" . corfu-insert)
              ("RET" . corfu-insert)
              ("<return>" . corfu-insert)
              ("<down>" . corfu-next)
              ("C-n" . corfu-next)
              ("<up>" . corfu-previous)
              ("C-p" . corfu-previous)
              ("M-TAB" . corfu-complete)
              ("M-d" . corfu-popupinfo-toggle)
              ("M-n" . corfu-popupinfo-scroll-up)
              ("M-p" . corfu-popupinfo-scroll-down)
              ("<escape>" . corfu-quit))
  :config
  (keymap-set corfu-mode-map "M-<escape>" #'completion-at-point))

(use-package corfu-popupinfo
  :ensure nil
  :after corfu
  :demand t
  :custom
  (corfu-popupinfo-delay '(nil . 0.5))
  (corfu-popupinfo-hide t)
  (corfu-popupinfo-max-height 15)
  (corfu-popupinfo-max-width 70)
  :config
  (corfu-popupinfo-mode 1))

(use-package corfu-history
  :ensure nil
  :after corfu
  :demand t
  :config
  (corfu-history-mode 1))

(use-package nerd-icons-corfu
  :if (or (locate-library "nerd-icons-corfu") use-package-always-ensure)
  :after corfu
  :demand t
  :config
  (add-to-list 'corfu-margin-formatters #'nerd-icons-corfu-formatter))

(use-package cape
  :if (or (locate-library "cape") use-package-always-ensure)
  :after corfu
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
