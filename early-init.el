;;; early-init.el --- Settings before the first frame -*- lexical-binding: t; -*-

(setq gc-cons-threshold (* 256 1024 1024)
      gc-cons-percentage 0.6)

(defvar my--file-name-handler-alist file-name-handler-alist)
(setq file-name-handler-alist nil)

(defun my/restore-file-name-handlers ()
  "Restore startup handlers while keeping handlers registered during init."
  (dolist (handler my--file-name-handler-alist)
    (add-to-list 'file-name-handler-alist handler t)))

(add-hook 'after-init-hook #'my/restore-file-name-handlers -99)

(when (fboundp 'startup-redirect-eln-cache)
  (startup-redirect-eln-cache (expand-file-name "var/eln-cache/" user-emacs-directory)))
(setq native-comp-jit-compilation t
      native-comp-async-report-warnings-errors 'silent
      load-prefer-newer t)

(setq package-enable-at-startup nil
      package-quickstart t
      package-quickstart-file (expand-file-name "var/package-quickstart.el" user-emacs-directory))

;; `lsp-protocol' reads this at byte-compile time, so it must not change between
;; installing and later sessions.  To change it, delete the lsp packages,
;; reinstall them through this file, then drop the native-comp cache.
(setenv "LSP_USE_PLISTS" "true")

(dolist (parameter '((tool-bar-lines . 0)
                     (vertical-scroll-bars . nil)
                     (horizontal-scroll-bars . nil)
                     (cursor-type . (bar . 2))
                     (ns-transparent-titlebar . t)
                     (ns-appearance . dark)
                     (background-color . "#1a1b26")
                     (foreground-color . "#c0caf5")))
  (setf (alist-get (car parameter) default-frame-alist) (cdr parameter)))

;; Set the first GUI frame's size after Emacs processes -geometry.
(when initial-window-system
  (add-hook 'before-init-hook
            (lambda ()
              (dolist (size '((width . 0.85) (height . 0.85)))
                (unless (assq (car size) initial-frame-alist)
                  (push size initial-frame-alist))))))

;; `display-graphic-p' still sees the bootstrap terminal at this point.
(unless initial-window-system
  (menu-bar-mode -1))

(setq frame-inhibit-implied-resize t
      frame-resize-pixelwise t
      inhibit-startup-screen t
      inhibit-startup-message t
      inhibit-startup-echo-area-message user-login-name
      inhibit-default-init t
      initial-scratch-message nil
      initial-major-mode 'fundamental-mode
      read-process-output-max (* 4 1024 1024)
      process-adaptive-read-buffering nil
      auto-mode-case-fold nil
      redisplay-skip-fontification-on-input t
      jit-lock-defer-time 0
      fast-but-imprecise-scrolling t
      auto-window-vscroll nil
      inhibit-compacting-font-caches t)

(setq-default bidi-paragraph-direction 'left-to-right
              bidi-inhibit-bpa t)

(provide 'init-early)
;;; early-init.el ends here
