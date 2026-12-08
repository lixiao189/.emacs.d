;;; init-completion.el --- Minibuffer and in-buffer completion -*- lexical-binding: t; -*-

;;; Code:

(require 'use-package)

(declare-function project-root "project" (project))
(declare-function yas-reload-all "yasnippet" (&optional no-jit interactive))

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
     (eglot (styles orderless))
     (eglot-capf (styles orderless)))))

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
         (conf-mode . corfu-mode))
  :custom
  (corfu-auto t)
  (corfu-auto-delay 0.15)
  (corfu-auto-prefix 2)
  (corfu-cycle t)
  (corfu-preselect 'prompt)
  (corfu-quit-no-match 'separator)
  (corfu-scroll-margin 4)
  (tab-always-indent 'complete)
  :bind (:map corfu-map
              ("TAB" . corfu-next)
              ("<tab>" . corfu-next)
              ("C-n" . corfu-next)
              ("S-TAB" . corfu-previous)
              ("<backtab>" . corfu-previous)
              ("C-p" . corfu-previous)
              ("M-d" . corfu-popupinfo-toggle)
              ("<escape>" . corfu-quit)))

(use-package corfu-popupinfo
  :ensure nil
  :after corfu
  :demand t
  :custom
  (corfu-popupinfo-delay '(0.4 . 0.2))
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
  :custom
  (yas-verbosity 0)
  :config
  (yas-reload-all))

(provide 'init-completion)
;;; init-completion.el ends here
