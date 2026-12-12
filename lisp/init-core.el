;;; init-core.el --- Package bootstrap and editor defaults -*- lexical-binding: t; -*-

(require 'seq)

(defvar recentf-exclude)
(defvar recentf-auto-cleanup)
(defvar package-archives)
(defvar package-archive-priorities)
(defvar package--initialized)
(declare-function package-refresh-contents "package" (&optional async))
(declare-function package-install "package" (pkg &optional dont-select))
(declare-function package-quickstart-refresh "package" ())
(defvar my--gc-idle-timer nil)
(defvar my--minibuffer-gc-thresholds nil)
(defvar my--deferred-editor-services-enabled nil)

;; Adaptive idle collection (the Garbage Collector Magic Hack idea): wait a
;; multiple of the last measured collection, so a cheap one stays frequent and
;; an expensive one is not repeated too often.  A collection cannot be
;; interrupted, so its pause is exactly the measured time, which is what makes
;; that measurement usable as the next delay.  The factor is therefore the
;; inverse of the idle CPU budget, and the lower bound keeps cheap collections
;; no more frequent than the fixed delay this replaced.

(defcustom my/gc-idle-delay-factor 100
  "Multiple of the last collection time to wait before the next idle one."
  :type 'number
  :group 'alloc)

(defcustom my/gc-idle-delay-min 15.0
  "Shortest wait, in seconds, between an idle garbage collection and the next."
  :type 'number
  :group 'alloc)

(defcustom my/gc-idle-delay-max 60.0
  "Longest wait, in seconds, between an idle garbage collection and the next."
  :type 'number
  :group 'alloc)

(defvar my--gc-last-duration 0.05
  "Seconds the last garbage collection took.")

(defun my/gc-idle-delay ()
  "Return the idle seconds to wait before the next garbage collection."
  (min my/gc-idle-delay-max
       (max my/gc-idle-delay-min
            (* my/gc-idle-delay-factor my--gc-last-duration))))

(defun my/collect-garbage ()
  "Collect garbage outside active minibuffer sessions and time it."
  (unless (active-minibuffer-window)
    (let ((start (current-time)))
      (garbage-collect)
      (setq my--gc-last-duration (float-time (time-since start))))))

(defun my/collect-garbage-on-focus-loss ()
  "Collect garbage when no frame has focus."
  (unless (seq-some #'frame-focus-state (frame-list))
    (my/collect-garbage)))

(defun my/schedule-gc-idle-timer ()
  "Collect garbage now, then re-arm the idle timer with the new delay."
  (my/collect-garbage)
  (my/arm-gc-idle-timer t))

(defun my/arm-gc-idle-timer (&optional from-idle)
  "Arm idle garbage collection, reusing `my--gc-idle-timer' when it exists.
FROM-IDLE is non-nil when re-arming from the idle callback itself, which then
waits for the next idle period: with DONT-WAIT non-nil a timer fires right away
when Emacs has already been idle longer than the delay, so re-arming from the
callback would collect in a loop while the session stays idle.

A timer that already fired or was cancelled is re-armed, so reloading the
configuration cannot stop idle collection; an armed one is left alone because
`timer-activate-when-idle' signals on a timer still in `timer-idle-list'."
  (cond
   ((not (timerp my--gc-idle-timer))
    (setq my--gc-idle-timer
          (run-with-idle-timer (my/gc-idle-delay) nil #'my/schedule-gc-idle-timer)))
   ((memq my--gc-idle-timer timer-idle-list))
   (t
    (timer-set-idle-time my--gc-idle-timer (my/gc-idle-delay) nil)
    (timer-activate-when-idle my--gc-idle-timer (not from-idle))))
  my--gc-idle-timer)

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
  ;; `run-with-idle-timer' only repeats once per idle period, so the callback
  ;; reschedules the same one-shot timer instead.
  (my/arm-gc-idle-timer)
  (add-hook 'minibuffer-setup-hook #'my/raise-minibuffer-gc-threshold)
  (add-hook 'minibuffer-exit-hook #'my/restore-minibuffer-gc-threshold))

(add-hook 'after-init-hook #'my/setup-startup-gc 90)

;; `ns-pop-up-frames' defaults to `fresh', which only reuses an existing frame
;; when a window visibly shows `*scratch*'.  Dashboard takes the only window at
;; startup, so every Finder request used to open a new frame; nil makes
;; `ns-find-file' run plain `find-file' in the selected window.
(when (eq system-type 'darwin)
  (setq ns-command-modifier 'super
        ns-alternate-modifier 'meta
        ns-use-proxy-icon nil
        ns-pop-up-frames nil))
(setq frame-title-format '("%b — Emacs"))

(set-default-coding-systems 'utf-8)
(setq use-short-answers t
      ring-bell-function #'ignore
      create-lockfiles nil
      make-backup-files nil
      confirm-kill-processes nil
      global-auto-revert-non-file-buffers t
      recentf-max-saved-items 100
      recentf-auto-cleanup 'never
      blink-matching-paren nil
      show-paren-delay 0.1)
(setq-default tab-width 4
              indent-tabs-mode nil
              require-final-newline t)

(defun my/enable-deferred-editor-services (&rest _)
  "Enable non-first-frame editor services on first file open or idle."
  (unless my--deferred-editor-services-enabled
    (setq my--deferred-editor-services-enabled t)
    (advice-remove 'find-file-noselect #'my/enable-deferred-editor-services)
    (global-auto-revert-mode 1)
    (global-so-long-mode 1)
    (savehist-mode 1)
    (save-place-mode 1)))

(defun my/enable-editor-services ()
  "Enable startup editor services and schedule the rest."
  (when (featurep 'no-littering)
    (require 'recentf)
    (dolist (directory (list no-littering-var-directory no-littering-etc-directory))
      (add-to-list 'recentf-exclude
                   (concat "\\`" (regexp-quote (file-name-as-directory directory))))))
  (recentf-mode 1)
  (my/enable-gui-scrolling))

(defun my/enable-gui-scrolling ()
  "Enable precise scrolling when a graphical frame is available."
  (when (display-graphic-p)
    (pixel-scroll-precision-mode 1)))

(defun my/schedule-deferred-editor-services ()
  "Schedule deferred editor services shortly after startup."
  (run-with-idle-timer 0.3 nil #'my/enable-deferred-editor-services))

(add-hook 'after-init-hook #'my/enable-editor-services)
(add-hook 'emacs-startup-hook #'my/schedule-deferred-editor-services)
(add-hook 'server-after-make-frame-hook #'my/enable-gui-scrolling)
(advice-add 'find-file-noselect :before #'my/enable-deferred-editor-services)

(delete-selection-mode 1)
(show-paren-mode 1)
(add-hook 'prog-mode-hook #'electric-pair-local-mode)

(setq package-archives '(("gnu" . "https://elpa.gnu.org/packages/")
                         ("nongnu" . "https://elpa.nongnu.org/nongnu/")
                         ("melpa" . "https://melpa.org/packages/"))
      package-archive-priorities '(("gnu" . 2) ("nongnu" . 1) ("melpa" . 0))
      package-quickstart t
      package-quickstart-file (expand-file-name "var/package-quickstart.el" user-emacs-directory))

(eval-and-compile
  (require 'use-package)
  (setq use-package-always-ensure (and (getenv "EMACS_BOOTSTRAP") t)
        use-package-always-defer t))

;; Regular startup activates installed packages via `package-activate-all'
;; (preloaded in Emacs 31), avoiding the cost of loading `package.el' and its
;; network stack unless bootstrapping packages.
(if use-package-always-ensure
    (progn
      (require 'package)
      (make-directory (file-name-directory package-quickstart-file) t)
      (package-initialize))
  (unless (bound-and-true-p package--activated)
    (package-activate-all)))

(defun my/update-package-quickstart ()
  "Refresh the package quickstart cache."
  (interactive)
  (require 'package)
  (make-directory (file-name-directory package-quickstart-file) t)
  (package-quickstart-refresh))

(defconst my/bootstrap-package-list
  '(no-littering exec-path-from-shell doom-themes nerd-icons doom-modeline
    centaur-tabs dashboard indent-bars rainbow-delimiters avy vertico orderless
    marginalia nerd-icons-completion consult consult-lsp embark embark-consult corfu
    cape yasnippet lsp-mode lsp-pyright vterm vterm-toggle treemacs
    treemacs-nerd-icons treemacs-magit nerd-icons-dired diff-hl magit eldoc-box
    apheleia markdown-mode)
  "Installable packages declared across the configuration modules.")

(defun my/bootstrap-packages ()
  "Refresh archives, install missing packages and refresh quickstart."
  (interactive)
  (require 'package)
  (unless (bound-and-true-p package--initialized)
    (package-initialize t))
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
