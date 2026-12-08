;;; init.el --- Emacs configuration entry point -*- lexical-binding: t; -*-

(when (< emacs-major-version 31)
  (display-warning 'init "This configuration targets Emacs 31 or newer."))

(add-to-list 'load-path (expand-file-name "lisp" user-emacs-directory))
(require 'init-core)
(require 'init-ui)
(require 'init-editor)
(require 'init-completion)
(require 'init-tools)
(require 'init-treesit)
(require 'init-dev)

(setq custom-file (expand-file-name "custom.el" user-emacs-directory))
(when (file-exists-p custom-file)
  (load custom-file nil 'nomessage))

(defun my/report-init-time ()
  "Report startup time and garbage collection count."
  (message "Emacs startup: emacs-init-time=%s gcs-done=%d startup-elapsed=%.3fs"
           (emacs-init-time) gcs-done
           (float-time (time-since before-init-time))))

(add-hook 'emacs-startup-hook #'my/report-init-time 90)

(provide 'init-main)
;;; init.el ends here
