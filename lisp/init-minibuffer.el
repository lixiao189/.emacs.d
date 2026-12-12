;;; init-minibuffer.el --- Minibuffer completion -*- lexical-binding: t; -*-

;;; Code:

(eval-when-compile (require 'use-package))

(eval-when-compile (when (bound-and-true-p byte-compile-current-file)
                     (require 'orderless nil t)))

(declare-function project-root "project" (project))

(defvar my/internal-buffer-names) ; Defined in init-editor, also used by `Cmd+W'.

(defun my/consult-internal-buffer-regexps ()
  "Return regexps for buffers hidden from `consult-buffer'.

These are logs, caches, and package state that Emacs or the owning package
recreates on demand, so they only add noise to `C-x b'.  They remain
reachable through the hidden-buffer source after `< SPC' and through
`C-x C-b', and `Cmd+W' still refuses to close the ones listed in
`my/internal-buffer-names'."
  (append
   ;; Logs and caches that `Cmd+W' must not close either.
   (mapcar (lambda (name) (concat "\\`" (regexp-quote name) "\\'"))
           (bound-and-true-p my/internal-buffer-names))
   ;; Package state that is recreated on demand.
   '("\\`\\*dashboard\\*\\'"
     "\\`\\*lsp-log: [^*]+\\*\\'"
     "\\`\\*lsp-[^*]+\\*\\'"
     "\\`\\*rust-analyzer [^*]+\\*\\'"
     "\\`\\*apheleia-[^*]+\\*\\'"
     "\\`\\*Async-native-compile-log\\*\\'"
     "\\`\\*native-compile-log\\*\\'")))

(defvar my--minibuffer-completion-enabled nil)

(defun my/enable-minibuffer-completion (&rest _)
  "Enable Vertico and Marginalia before the first minibuffer prompt or on idle."
  (unless my--minibuffer-completion-enabled
    (setq my--minibuffer-completion-enabled t)
    (advice-remove 'read-from-minibuffer #'my/enable-minibuffer-completion)
    (advice-remove 'completing-read-default #'my/enable-minibuffer-completion)
    (when (and (locate-library "vertico") (fboundp 'vertico-mode))
      (vertico-mode 1))
    (when (and (locate-library "marginalia") (fboundp 'marginalia-mode))
      (marginalia-mode 1))))

(defun my/schedule-minibuffer-completion ()
  "Warm up minibuffer completion shortly after startup."
  (run-with-idle-timer 0.4 nil #'my/enable-minibuffer-completion))

(add-hook 'emacs-startup-hook #'my/schedule-minibuffer-completion)
(advice-add 'read-from-minibuffer :before #'my/enable-minibuffer-completion)
(advice-add 'completing-read-default :before #'my/enable-minibuffer-completion)

(use-package vertico
  :if (or (locate-library "vertico") use-package-always-ensure)
  :commands vertico-mode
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
              ("DEL" . vertico-directory-delete-char)
              ("M-DEL" . vertico-directory-delete-word))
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
     (lsp-capf (styles my/orderless-lsp basic))))
  :config
  (orderless-define-completion-style my/orderless-lsp
    (orderless-matching-styles '(orderless-literal
                                 orderless-prefixes
                                 orderless-initialism
                                 orderless-flex))))

(use-package marginalia
  :if (or (locate-library "marginalia") use-package-always-ensure)
  :commands marginalia-mode)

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
            (project-root project))))
  (dolist (regexp (my/consult-internal-buffer-regexps))
    (add-to-list 'consult-buffer-filter regexp t)))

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

(provide 'init-minibuffer)
;;; init-minibuffer.el ends here
