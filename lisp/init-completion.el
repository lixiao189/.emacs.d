;;; init-completion.el --- Minibuffer and in-buffer completion -*- lexical-binding: t; -*-

;;; Code:

(require 'use-package)

(eval-when-compile (when (bound-and-true-p byte-compile-current-file)
                     (require 'orderless nil t)))

(declare-function project-root "project" (project))
(declare-function yas-reload-all "yasnippet" (&optional no-jit interactive))
(declare-function cape-dabbrev "cape" (&optional interactive))
(declare-function eglot-managed-p "eglot" ())
(declare-function eglot-completion-at-point "eglot" ())
(declare-function corfu--in-region "corfu" (&rest args))
(declare-function my/ec-release-auto "init-eglot-corfu" ())
(declare-function my/eglot-corfu-mode "init-eglot-corfu" (&optional arg))
(defvar yas-verbosity)
(defvar corfu-mode)
(defvar my/eglot-corfu-mode)
(defvar-local my--eglot-capf nil "Legacy wrapped CAPF to remove on reload.")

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

(defun my/eglot-setup-capf ()
  "Coordinate the buffer-local Eglot and Corfu completion lifecycle."
  (when my--eglot-capf
    (setq-local completion-at-point-functions
                (let ((chain completion-at-point-functions))
                  (if (and (featurep 'eglot) (eglot-managed-p))
                      (mapcar (lambda (fn) (if (eq fn my--eglot-capf)
                                              #'eglot-completion-at-point fn)) chain)
                    (remq my--eglot-capf chain)))
                my--eglot-capf nil))
  (when (and (featurep 'eglot) (eglot-managed-p))
    (my/completion-setup-ignore-case))
  (if (and (featurep 'eglot) (eglot-managed-p)
           (featurep 'corfu) corfu-mode
           (eq completion-in-region-function #'corfu--in-region)
           (locate-library "init-eglot-corfu")
           (require 'init-eglot-corfu nil t))
      (my/eglot-corfu-mode 1)
    (when (bound-and-true-p my/eglot-corfu-mode)
      (my/eglot-corfu-mode -1))
    (when (and (featurep 'init-eglot-corfu)
               (not (and (featurep 'eglot) (eglot-managed-p))))
      (my/ec-release-auto))))

(add-hook 'eglot-managed-mode-hook #'my/eglot-setup-capf)
(add-hook 'corfu-mode-hook #'my/eglot-setup-capf)

(use-package vertico
  :if (or (locate-library "vertico") use-package-always-ensure)
  :hook (after-init . vertico-mode)
  :custom
  (vertico-count 15)
  (vertico-cycle t)
  (vertico-resize nil)
  :bind (:map vertico-map
              ("C-j" . vertico-next)
              ("C-k" . vertico-previous)
              ("C-n" . vertico-next)
              ("C-p" . vertico-previous)
              ("<escape>" . abort-recursive-edit)))

(use-package vertico-directory
  :ensure nil
  :after vertico
  :bind (:map vertico-map
              ("RET" . vertico-directory-enter)
              ("DEL" . vertico-directory-delete-word))
  :hook (rfn-eshadow-update-overlay . vertico-directory-tidy))

(use-package orderless
  :if (or (locate-library "orderless") use-package-always-ensure)
  :after vertico
  :demand t
  :custom
  (completion-styles '(orderless basic))
  (completion-category-defaults nil)
  (completion-category-overrides
   '((file (styles basic partial-completion))
     (eglot-capf (styles my/orderless-eglot basic))))
  :config
  (orderless-define-completion-style my/orderless-eglot
    (orderless-matching-styles '(orderless-literal
                                 orderless-prefixes
                                 orderless-initialism
                                 orderless-flex))))

(use-package marginalia
  :if (or (locate-library "marginalia") use-package-always-ensure)
  :hook (after-init . marginalia-mode))

(use-package nerd-icons-completion
  :if (or (locate-library "nerd-icons-completion") use-package-always-ensure)
  :after marginalia
  :hook (marginalia-mode . nerd-icons-completion-marginalia-setup)
  :config
  (nerd-icons-completion-mode 1))

(use-package consult
  :if (or (locate-library "consult") use-package-always-ensure)
  :bind (("C-x b" . consult-buffer)
         ("C-x 4 b" . consult-buffer-other-window)
         ("C-x p b" . consult-project-buffer)
         ("M-y" . consult-yank-pop)
         ("M-g g" . consult-goto-line)
         ("M-g i" . consult-imenu)
         ("M-g I" . consult-imenu-multi)
         ("M-g f" . consult-flymake)
         ("M-s l" . consult-line)
         ("M-s L" . consult-line-multi)
         ("M-s r" . consult-ripgrep)
         ("M-s f" . consult-fd))
  :init
  (setq xref-show-xrefs-function #'consult-xref
        xref-show-definitions-function #'consult-xref
        register-preview-function #'consult-register-format)
  :custom
  (consult-narrow-key "<")
  :config
  (setq consult-project-function
        (lambda (may-prompt)
          (when-let* ((project (project-current may-prompt)))
            (project-root project)))))

(use-package embark
  :if (or (locate-library "embark") use-package-always-ensure)
  :commands embark-dwim
  :bind (("C-." . embark-act)
         ("C-h B" . embark-bindings)))

(use-package embark-consult
  :if (or (locate-library "embark-consult") use-package-always-ensure)
  :after (embark consult)
  :demand t
  :hook (embark-collect-mode . consult-preview-at-point-mode))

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

(provide 'init-completion)
;;; init-completion.el ends here
