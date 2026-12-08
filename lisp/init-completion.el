;;; init-completion.el --- Minibuffer and in-buffer completion -*- lexical-binding: t; -*-

;;; Code:

(require 'use-package)

(eval-when-compile (when (bound-and-true-p byte-compile-current-file)
                     (require 'orderless nil t)))

(declare-function project-root "project" (project))
(declare-function yas-reload-all "yasnippet" (&optional no-jit interactive))
(declare-function cape-capf-buster "cape" (capf &rest args))
(declare-function cape-capf-nonexclusive "cape" (capf &rest args))
(declare-function eglot-completion-at-point "eglot" (&rest args))
(declare-function eglot-managed-p "eglot" ())
(defvar yas-verbosity)

(defun my/completion-setup-ignore-case ()
  "Make in-buffer completion case-insensitive, as in VS Code."
  (setq-local completion-ignore-case t))

(defvar-local my--eglot-capf nil
  "The Cape-wrapped Eglot CAPF installed in this buffer, if any.")

(defun my/eglot-setup-capf ()
  "Make Eglot's completion fuzzy and non-exclusive through Cape.
Idempotent across repeated `eglot-managed-mode-hook' runs (for
example after `eglot-reconnect'): the wrapper is replaced in place
when present, prepended otherwise.  When Eglot stops managing the
buffer, the wrapper recorded in `my--eglot-capf' is removed again."
  (cond
   ((not (eglot-managed-p))
    (when (and my--eglot-capf
               (memq my--eglot-capf completion-at-point-functions))
      (setq-local completion-at-point-functions
                  (remq my--eglot-capf completion-at-point-functions)))
    (setq-local my--eglot-capf nil))
   ((and (locate-library "cape")
         (require 'cape nil t))
    ;; Drop a previous wrapper first so repeated hook runs stay idempotent.
    ;; `remq' copies instead of destructively modifying the list, which may
    ;; share structure with the global/default `completion-at-point-functions'.
    (when (and my--eglot-capf
               (memq my--eglot-capf completion-at-point-functions))
      (setq-local completion-at-point-functions
                  (remq my--eglot-capf completion-at-point-functions)))
    (let ((wrapped (cape-capf-nonexclusive
                    (cape-capf-buster #'eglot-completion-at-point))))
      (setq-local completion-at-point-functions
                  (if (memq #'eglot-completion-at-point
                            completion-at-point-functions)
                      (mapcar (lambda (fn)
                                (if (eq fn #'eglot-completion-at-point)
                                    wrapped
                                  fn))
                              completion-at-point-functions)
                    (cons wrapped completion-at-point-functions)))
      (setq-local my--eglot-capf wrapped)))))

(with-eval-after-load 'eglot
  (add-hook 'eglot-managed-mode-hook #'my/completion-setup-ignore-case)
  (when (locate-library "cape")
    (add-hook 'eglot-managed-mode-hook #'my/eglot-setup-capf)))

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
  (corfu-auto-delay 0.1)
  (corfu-auto-prefix 1)
  (corfu-auto-trigger ".:>/")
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
  (corfu-popupinfo-delay '(0.25 . 0.1))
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
  :config
  (add-hook 'completion-at-point-functions #'cape-file 90)
  (add-hook 'completion-at-point-functions #'cape-dabbrev 90)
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
