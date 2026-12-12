;;; init-tools.el --- Terminal, file tree, and project tools -*- lexical-binding: t; -*-

;;; Code:

(eval-when-compile
  (require 'use-package)
  (require 'cl-lib))

(defvar vterm-buffer-name)
(declare-function vterm-send-escape "vterm" ())
(declare-function treemacs-follow-mode "treemacs-follow-mode" (&optional arg))
(declare-function treemacs-project-follow-mode "treemacs-project-follow-mode" (&optional arg))
(declare-function treemacs-filewatch-mode "treemacs-filewatch-mode" (&optional arg))
(declare-function treemacs-git-mode "treemacs-async" (&optional arg))
(declare-function treemacs-load-theme "treemacs-themes" (name))
(declare-function diff-hl-update "diff-hl" ())
(declare-function diff-hl-dired-update "diff-hl-dired" ())
(declare-function diff-hl-magit-post-refresh "diff-hl" ())
(declare-function vc-exec-after "vc-dispatcher" (code &optional okstatus proc))

(defvar my/vterm-escape-map
  `((t . ,(define-keymap "<escape>" #'vterm-send-escape)))
  "Emulation map that gives Vterm priority for Escape.")

(defun my-vterm-mode-setup ()
  "Disable editor decorations in the current terminal buffer."
  (display-line-numbers-mode -1)
  (hl-line-mode -1)
  (show-paren-local-mode -1)
  (setq-local confirm-kill-processes nil
              cursor-type 'box
              emulation-mode-map-alists
              (cons 'my/vterm-escape-map
                    (remq 'my/vterm-escape-map emulation-mode-map-alists))))

(defun my-vterm-display-buffer-p (buffer-name _action)
  "Match BUFFER-NAME for the terminal side window."
  (with-current-buffer buffer-name
    ;; Vterm displays a new buffer before running `vterm-mode'.
    (or (derived-mode-p 'vterm-mode)
        (string-prefix-p vterm-buffer-name buffer-name))))

(defun my-vterm-compile-save-windows (compile-module &rest args)
  "Run COMPILE-MODULE with ARGS, then restore the editing layout."
  (save-window-excursion
    (apply compile-module args)))

(use-package vterm
  :if (or (locate-library "vterm") use-package-always-ensure)
  :commands (vterm vterm-other-window)
  :hook (vterm-mode . my-vterm-mode-setup)
  :custom
  (vterm-max-scrollback 10000)
  (vterm-buffer-name-string "vterm %s")
  (vterm-kill-buffer-on-exit t)
  (vterm-timer-delay 0.01)
  :init
  ;; If the module is missing, interactive Vterm prompts before compiling.
  ;; M-x vterm-module-compile also works without loading Vterm first.
  (setq vterm-always-compile-module nil)
  (advice-add 'vterm-module-compile :around #'my-vterm-compile-save-windows)
  :config
  (add-to-list 'display-buffer-alist
               '(my-vterm-display-buffer-p
                 (display-buffer-in-side-window)
                 (side . bottom)
                 (window-height . 0.30)
                 (dedicated . t))))

(use-package vterm-toggle
  :if (or (locate-library "vterm-toggle") use-package-always-ensure)
  :commands (vterm-toggle vterm-toggle-cd)
  :bind (("C-`" . vterm-toggle)
         ("s-j" . vterm-toggle)
         ("C-c t t" . vterm-toggle)
         ("C-c t c" . vterm-toggle-cd))
  :custom
  (vterm-toggle-fullscreen-p nil)
  (vterm-toggle-scope 'project)
  (vterm-toggle-reset-window-configration-after-exit t))

(use-package treemacs
  :if (or (locate-library "treemacs") use-package-always-ensure)
  :commands (treemacs treemacs-select-window treemacs-find-file)
  :bind (("s-E" . treemacs-select-window)
         ("s-b" . treemacs)
         ("C-c o p" . treemacs)
         ("C-c o P" . treemacs-select-window))
  :hook (treemacs-mode . my-treemacs-mode-setup)
  :custom
  (treemacs-width 32)
  (treemacs-is-never-other-window t)
  (treemacs-silent-refresh t)
  (treemacs-silent-filewatch t)
  (treemacs-sorting 'alphabetic-asc)
  (treemacs-show-hidden-files t)
  (treemacs-collapse-dirs 3)
  :preface
  (defun my-treemacs-mode-setup ()
    "Hide line numbers in the file tree."
    (display-line-numbers-mode -1))
  :config
  (treemacs-follow-mode t)
  (treemacs-project-follow-mode t)
  (treemacs-filewatch-mode t)
  (treemacs-git-mode 'deferred))

(use-package treemacs-nerd-icons
  :if (or (locate-library "treemacs-nerd-icons") use-package-always-ensure)
  :after treemacs
  :demand t
  :config
  (treemacs-load-theme "nerd-icons"))

(use-package treemacs-magit
  :if (or (locate-library "treemacs-magit") use-package-always-ensure)
  :after (treemacs magit)
  :demand t)

(use-package nerd-icons-dired
  :if (or (locate-library "nerd-icons-dired") use-package-always-ensure)
  :hook (dired-mode . nerd-icons-dired-mode))

(defun my/diff-hl-update-display ()
  "Choose margin or fringe highlighting for the current buffer and frame."
  (when (fboundp 'diff-hl-margin-local-mode)
    (let ((margin (and (or (bound-and-true-p diff-hl-mode)
                           (bound-and-true-p diff-hl-dired-mode))
                       (not (display-graphic-p)))))
      (unless (eq margin (bound-and-true-p diff-hl-margin-local-mode))
        (diff-hl-margin-local-mode (if margin 1 -1))
        t))))

(defun my/diff-hl-refresh-window (frame)
  "Refresh diff-hl if its display style changes for FRAME's selected buffer."
  (when (eq frame (selected-frame))
    (with-current-buffer (window-buffer (frame-selected-window frame))
      (when (my/diff-hl-update-display)
        (cond ((bound-and-true-p diff-hl-mode) (diff-hl-update))
              ((bound-and-true-p diff-hl-dired-mode) (diff-hl-dired-update)))))))

(defvar my/diff-hl-updating nil)
(defvar my/diff-hl-pending-buffers nil)

(defun my/diff-hl-finish-update ()
  "Release the shared diff buffers and run queued refreshes."
  (let ((buffers (nreverse my/diff-hl-pending-buffers)))
    (setq my/diff-hl-updating nil
          my/diff-hl-pending-buffers nil)
    (dolist (buffer buffers)
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (when (bound-and-true-p diff-hl-mode)
            (condition-case-unless-debug err
                (diff-hl-update)
              (error (message "Diff-hl refresh failed: %s"
                              (error-message-string err))))))))))

(defun my/diff-hl-serialize-update (update)
  "Keep UPDATE's shared result buffers available until their diffs are read."
  (if my/diff-hl-updating
      (cl-pushnew (current-buffer) my/diff-hl-pending-buffers :test #'eq)
    (setq my/diff-hl-updating t)
    (unwind-protect
        (funcall update)
      ;; Both VC diff and flydiff reuse their output buffers across source
      ;; buffers.  Wait for both working and reference output, including
      ;; failures.  Continue after the existing result readers have run.
      (let* ((processes (delq nil (mapcar #'get-buffer-process
                                        '(" *diff-hl* " " *diff-hl-diff*" " *diff-hl-reference* "))))
             (remaining (length processes)))
        (if processes
            (dolist (process processes)
              (vc-exec-after
               (lambda ()
                 (when (zerop (cl-decf remaining))
                   (run-at-time 0 nil #'my/diff-hl-finish-update)))
               nil process))
          (if my/diff-hl-pending-buffers
              (run-at-time 0 nil #'my/diff-hl-finish-update)
            (setq my/diff-hl-updating nil)))))))

(use-package diff-hl
  :if (or (locate-library "diff-hl") use-package-always-ensure)
  :hook ((prog-mode . diff-hl-mode)
         (text-mode . diff-hl-mode)
         (conf-mode . diff-hl-mode)
         (dired-mode . diff-hl-dired-mode))
  :bind (("C-c g n" . diff-hl-next-hunk)
         ("C-c g p" . diff-hl-previous-hunk)
         ("C-c g r" . diff-hl-revert-hunk)
         ("C-c g s" . diff-hl-stage-current-hunk)
         ("C-c g =" . diff-hl-show-hunk))
  :custom
  (diff-hl-side 'left)
  (diff-hl-update-async t)
  (diff-hl-flydiff-delay 1.0)
  (diff-hl-fringe-bmp-function (lambda (_type _position) 'my-diff-hl-bar))
  :config
  (when (fboundp 'define-fringe-bitmap)
    (define-fringe-bitmap 'my-diff-hl-bar [3] nil 2 '(center t)))
  (advice-add 'diff-hl--update :around #'my/diff-hl-serialize-update)
  (diff-hl-flydiff-mode 1)
  (if (and (not (display-graphic-p)) (not (daemonp)))
      (diff-hl-margin-mode 1)
    (add-hook 'diff-hl-mode-hook #'my/diff-hl-update-display)
    (add-hook 'diff-hl-dired-mode-hook #'my/diff-hl-update-display)
    (add-hook 'window-selection-change-functions #'my/diff-hl-refresh-window)
    (add-hook 'window-buffer-change-functions #'my/diff-hl-refresh-window))
  (add-hook 'magit-post-refresh-hook #'diff-hl-magit-post-refresh))

(use-package magit
  :if (or (locate-library "magit") use-package-always-ensure)
  :commands (magit-status magit-dispatch magit-file-dispatch magit-project-status)
  :bind (("C-x g" . magit-status)
         ("C-S-g" . magit-status)
         ("C-c g g" . magit-status)
         ("C-c g d" . magit-dispatch)
         ("C-c g f" . magit-file-dispatch))
  :custom
  (magit-display-buffer-function #'magit-display-buffer-same-window-except-diff-v1)
  (magit-save-repository-buffers 'dontask))

(use-package project
  :ensure nil
  :custom
  (project-vc-extra-root-markers
   '(".project" "Cargo.toml" "go.mod" "go.work" "pyproject.toml"))
  (project-switch-commands
   '((project-find-file "Find file" ?f)
     (consult-ripgrep "Search with ripgrep" ?g)
     (magit-project-status "Magit status" ?m)
     (vterm-toggle-cd "Open terminal" ?t)
     (project-dired "Open Dired" ?d))))

(provide 'init-tools)
;;; init-tools.el ends here
