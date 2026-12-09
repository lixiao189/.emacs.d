;;; init-core.el --- Package bootstrap and editor defaults -*- lexical-binding: t; -*-

(require 'seq)

(defvar recentf-exclude)
(defvar my--gc-idle-timer nil)
(defvar my--minibuffer-gc-thresholds nil)

(defun my/collect-garbage ()
  "Collect garbage outside active minibuffer sessions."
  (unless (active-minibuffer-window)
    (garbage-collect)))

(defun my/collect-garbage-on-focus-loss ()
  "Collect garbage when no frame has focus."
  (unless (seq-some #'frame-focus-state (frame-list))
    (my/collect-garbage)))

(defun my/raise-minibuffer-gc-threshold ()
  "Suspend automatic garbage collection in the minibuffer."
  (push gc-cons-threshold my--minibuffer-gc-thresholds)
  (setq gc-cons-threshold most-positive-fixnum))

(defun my/restore-minibuffer-gc-threshold ()
  "Restore the threshold from before the current minibuffer session."
  (when my--minibuffer-gc-thresholds
    (setq gc-cons-threshold (pop my--minibuffer-gc-thresholds))))

(defun my/setup-startup-gc ()
  "Set up steady-state and idle garbage collection."
  (setq gc-cons-threshold (* 96 1024 1024)
        gc-cons-percentage 0.1)
  (add-function :after after-focus-change-function #'my/collect-garbage-on-focus-loss)
  (unless (timerp my--gc-idle-timer)
    (setq my--gc-idle-timer (run-with-idle-timer 15 t #'my/collect-garbage)))
  (add-hook 'minibuffer-setup-hook #'my/raise-minibuffer-gc-threshold)
  (add-hook 'minibuffer-exit-hook #'my/restore-minibuffer-gc-threshold))

(add-hook 'after-init-hook #'my/setup-startup-gc 90)

(when (eq system-type 'darwin)
  (setq ns-command-modifier 'super
        ns-alternate-modifier 'meta
        ns-use-proxy-icon nil))
(setq frame-title-format '("%b — Emacs"))

(set-default-coding-systems 'utf-8)
(setq use-short-answers t
      ring-bell-function #'ignore
      create-lockfiles nil
      make-backup-files nil
      confirm-kill-processes nil
      global-auto-revert-non-file-buffers t
      recentf-max-saved-items 100
      show-paren-delay 0.1)
(setq-default tab-width 4
              indent-tabs-mode nil
              require-final-newline t)

(defun my/enable-editor-services ()
  "Enable editor services after init and keep internal paths out of recentf."
  (when (featurep 'no-littering)
    (require 'recentf)
    (dolist (directory (list no-littering-var-directory no-littering-etc-directory))
      (add-to-list 'recentf-exclude
                   (concat "\\`" (regexp-quote (file-name-as-directory directory))))))
  (global-auto-revert-mode 1)
  (global-so-long-mode 1)
  (savehist-mode 1)
  (save-place-mode 1)
  (recentf-mode 1)
  (my/enable-gui-scrolling))

(defun my/enable-gui-scrolling ()
  "Enable precise scrolling when a graphical frame is available."
  (when (display-graphic-p)
    (pixel-scroll-precision-mode 1)))

(add-hook 'after-init-hook #'my/enable-editor-services)
(add-hook 'server-after-make-frame-hook #'my/enable-gui-scrolling)

(delete-selection-mode 1)
(show-paren-mode 1)
(add-hook 'prog-mode-hook #'electric-pair-local-mode)

(require 'package)

(setq package-archives '(("gnu" . "https://elpa.gnu.org/packages/")
                         ("nongnu" . "https://elpa.nongnu.org/nongnu/")
                         ("melpa" . "https://melpa.org/packages/"))
      package-archive-priorities '(("gnu" . 2) ("nongnu" . 1) ("melpa" . 0))
      package-quickstart t
      package-quickstart-file (expand-file-name "var/package-quickstart.el" user-emacs-directory))

(make-directory (file-name-directory package-quickstart-file) t)
(package-initialize)

(eval-and-compile
  (require 'use-package)
  (setq use-package-always-ensure (and (getenv "EMACS_BOOTSTRAP") t)
        use-package-always-defer t))

(defun my/update-package-quickstart ()
  "Refresh the package quickstart cache."
  (interactive)
  (make-directory (file-name-directory package-quickstart-file) t)
  (package-quickstart-refresh))

(defconst my/bootstrap-package-list
  '(no-littering exec-path-from-shell doom-themes nerd-icons doom-modeline
    centaur-tabs dashboard indent-bars rainbow-delimiters avy vertico orderless
    marginalia nerd-icons-completion consult embark embark-consult corfu
    nerd-icons-corfu cape yasnippet lsp-mode lsp-pyright vterm vterm-toggle treemacs
    treemacs-nerd-icons treemacs-magit diff-hl magit eldoc-box apheleia)
  "Installable packages declared across the configuration modules.")

(defun my/bootstrap-packages ()
  "Refresh archives, install missing packages and refresh quickstart."
  (interactive)
  (package-refresh-contents)
  (let (failed)
    (unwind-protect
        (dolist (package my/bootstrap-package-list)
          (unless (package-installed-p package)
            (condition-case err
                (package-install package)
              (error (push package failed)
                     (display-warning 'init (error-message-string err))))))
      (my/update-package-quickstart))
    (if failed
        (user-error "Failed to install: %s" (mapconcat #'symbol-name (nreverse failed) ", "))
      (message "Packages installed and quickstart refreshed. Restart Emacs to enable them."))))

(defun my/reload-init ()
  "Reload init.el and Custom settings.  Already loaded modules stay loaded."
  (interactive)
  (load (expand-file-name "init.el" user-emacs-directory) nil 'nomessage))

(use-package no-littering
  :if (or (locate-library "no-littering") use-package-always-ensure)
  :demand t
  :config
  (no-littering-theme-backups)
  (let ((directory (no-littering-expand-var-file-name "auto-save/")))
    (make-directory directory t)
    (setq auto-save-file-name-transforms `((".*" ,directory t)))))

(when (and (eq system-type 'darwin)
           (or (display-graphic-p) (daemonp))
           (not (bound-and-true-p ns-emacs-plus-injected-path)))
  (use-package exec-path-from-shell
    :if (or (locate-library "exec-path-from-shell") use-package-always-ensure)
    :demand t
    :config (exec-path-from-shell-initialize)))

(provide 'init-core)
;;; init-core.el ends here
