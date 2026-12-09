;;; init-ui.el --- Fonts, themes, tabs, and display modes -*- lexical-binding: t; -*-

(require 'seq)

(defconst my/maple-font-family "Maple Mono NF CN"
  "Preferred family for both monospace text and Chinese characters.")

(defconst my/code-font-candidates
  (list my/maple-font-family "SF Mono" "Menlo")
  "Preferred monospace family followed by macOS fallbacks.")

(defconst my/chinese-font-family "PingFang SC"
  "Chinese fallback when Maple Mono NF CN is unavailable.")

(defconst my/nerd-icon-font-family "Symbols Nerd Font Mono"
  "Icon-only Nerd Font family that `nerd-icons' installs and uses.

A dedicated icon font keeps icon ink inside a full em advance.")

(defvar nerd-icons-font-family my/nerd-icon-font-family)

(declare-function nerd-icons-install-fonts "nerd-icons" (&optional pfx))

(defconst my/nerd-icon-char-ranges
  '((#xe000 . #xe00a)                      ; Pomicons
    (#xe0a0 . #xe0a3) (#xe0b0 . #xe0d7)   ; Powerline
    (#xe200 . #xe2a9)                     ; Font Awesome Extension
    (#xe300 . #xe3e3)                     ; Weather
    (#xe5fa . #xe6bb)                     ; Seti-UI + Custom
    (#xe700 . #xe958)                     ; Devicons
    (#xea60 . #xec84)                     ; Codicons
    (#xed00 . #xf2ff)                     ; Font Awesome
    (#xf300 . #xf385)                     ; Font Logos
    (#xf400 . #xf533)                     ; Octicons (PUA)
    (#xf500 . #xf8ff) (#xf0001 . #xf1af0)) ; Material Design Icons (PUA)
  "Private Use Area ranges used by `nerd-icons'.")

(defun my/code-font-family (&optional frame)
  "Return the first installed body font family on FRAME."
  (seq-find (lambda (family) (find-font (font-spec :family family) frame))
            my/code-font-candidates))

(defun my/apply-icon-fontset (frame family)
  "Render Nerd Font icon codepoints on FRAME with icon-only FAMILY.

The mapping is prepended to the fontset of FRAME, so it outranks the
:family recorded in icon face specifications.  Icon faces built before a
graphical frame existed therefore stay unclipped as well."
  (dolist (range my/nerd-icon-char-ranges)
    (set-fontset-font nil range (font-spec :family family) frame 'prepend)))

(defun my/setup-fonts (&optional frame)
  "Set up the monospace, icon, and Chinese fonts for graphical FRAME."
  (let ((frame (or frame (selected-frame))))
    (when (display-graphic-p frame)
      (with-selected-frame frame
        (let* ((family (my/code-font-family frame))
               (han-family (if (equal family my/maple-font-family)
                               family
                             my/chinese-font-family)))
          (when family
            (dolist (face '(default fixed-pitch))
              (set-face-attribute face frame :family family :height 140)))
          (when (find-font (font-spec :family my/nerd-icon-font-family) frame)
            (setq nerd-icons-font-family my/nerd-icon-font-family)
            (my/apply-icon-fontset frame my/nerd-icon-font-family))
          (when (find-font (font-spec :family han-family) frame)
            (set-fontset-font t 'han (font-spec :family han-family) frame)))))))

(defvar my/nerd-font-install-attempted nil
  "Non-nil once this session tried to install the icon fonts.")

(defun my/ensure-nerd-icon-font (&optional frame)
  "Install `Symbols Nerd Font Mono' on graphical FRAME when it is missing.

The check runs only in an interactive graphical frame with `nerd-icons'
installed.  This function loads the package only when the font is
missing.  It attempts the download at most once per session and logs
failures such as an offline network."
  (let ((frame (or frame (selected-frame))))
    (when (and (not noninteractive)
               (display-graphic-p frame)
               (locate-library "nerd-icons")
               (not my/nerd-font-install-attempted)
               (not (find-font (font-spec :family my/nerd-icon-font-family) frame)))
      (setq my/nerd-font-install-attempted t)
      (condition-case err
          (when (require 'nerd-icons nil t)
            (nerd-icons-install-fonts t)
            (my/setup-fonts frame))
        (error
         (message "Nerd Font install skipped: %s" (error-message-string err)))))))

(use-package doom-themes
  :if (or (locate-library "doom-themes") use-package-always-ensure)
  :demand t
  :config
  (load-theme 'doom-tokyo-night t)
  (doom-themes-visual-bell-config)
  (custom-theme-set-faces 'doom-tokyo-night
   '(tab-bar ((t (:background "#1a1b26" :foreground "#c0caf5"
                  :box (:line-width (2 . 4) :color "#1a1b26")))) t)
   '(tab-bar-tab ((t (:background "#292e42" :foreground "#c0caf5" :weight semi-bold
                      :box (:line-width (6 . 4) :color "#292e42")))) t)
   '(tab-bar-tab-inactive ((t (:background "#1a1b26" :foreground "#a9b1d6" :weight normal
                               :box (:line-width (6 . 4) :color "#1a1b26")))) t)
   '(centaur-tabs-selected-modified ((t (:inherit centaur-tabs-selected))))
   '(centaur-tabs-unselected-modified ((t (:inherit centaur-tabs-unselected))))
   '(centaur-tabs-active-bar-face ((t (:background "#7aa2f7"))))))

(unless (memq 'doom-tokyo-night custom-enabled-themes)
  (load-theme 'modus-vivendi-tinted t))

(my/setup-fonts)
(my/ensure-nerd-icon-font)
(add-hook 'after-make-frame-functions #'my/setup-fonts)
(add-hook 'after-make-frame-functions #'my/ensure-nerd-icon-font)

(use-package nerd-icons
  :if (or (locate-library "nerd-icons") use-package-always-ensure))

(use-package doom-modeline
  :if (or (locate-library "doom-modeline") use-package-always-ensure)
  :hook (after-init . doom-modeline-mode)
  :init
  (setq doom-modeline-height 26
        doom-modeline-bar-width 3
        doom-modeline-icon t
        doom-modeline-major-mode-icon t
        doom-modeline-buffer-file-name-style 'truncate-upto-project
        doom-modeline-modal nil
        doom-modeline-modal-icon nil
        doom-modeline-lsp t
        doom-modeline-vcs-max-length 20
        doom-modeline-env-version nil))

;;; File-buffer tabs

(declare-function centaur-tabs-mode "centaur-tabs" (&optional arg))
(declare-function centaur-tabs-current-tabset "centaur-tabs-functions" (&optional update))
(declare-function centaur-tabs-select-visible-tab "centaur-tabs-interactive" ())
(declare-function centaur-tabs-backward-tab "centaur-tabs-functions" ())
(declare-function centaur-tabs-forward-tab "centaur-tabs-functions" ())
(declare-function my/editor-buffer-p "init-editor" (buffer))

(defun my/centaur-tabs-buffer-list ()
  "Return file buffers and new editor buffers for Centaur Tabs."
  (seq-filter #'my/editor-buffer-p (buffer-list)))

(defun my/start-centaur-tabs ()
  "Enable Centaur Tabs when opening the first editor buffer."
  (unless (bound-and-true-p centaur-tabs-mode)
    (when (require 'centaur-tabs nil t)
      (centaur-tabs-mode 1))))

(defun my/select-centaur-tab ()
  "Select a visible editor tab even when redisplay is pending."
  (interactive)
  (when (centaur-tabs-current-tabset t)
    (centaur-tabs-select-visible-tab)))

(use-package centaur-tabs
  :if (or (locate-library "centaur-tabs") use-package-always-ensure)
  :hook (find-file . my/start-centaur-tabs)
  :init
  (advice-add 'my/new-empty-buffer :after #'my/start-centaur-tabs)
  (setq centaur-tabs-style "bar"
        centaur-tabs-height 26
        centaur-tabs-set-bar 'left
        centaur-tabs-set-modified-marker t
        centaur-tabs-show-new-tab-button nil
        centaur-tabs-cycle-scope 'tabs
        centaur-tabs-buffer-list-function #'my/centaur-tabs-buffer-list
        centaur-tabs-buffer-groups-function (lambda () '("Editor")))
  :config
  (when (require 'nerd-icons nil t)
    (setq centaur-tabs-set-icons t
          centaur-tabs-icon-type 'nerd-icons))
  (dolist (i (number-sequence 1 9))
    (keymap-set centaur-tabs-mode-map (format "s-%d" i) #'my/select-centaur-tab))
  (keymap-set centaur-tabs-mode-map "s-{" #'centaur-tabs-backward-tab)
  (keymap-set centaur-tabs-mode-map "s-}" #'centaur-tabs-forward-tab)
  (keymap-set centaur-tabs-mode-map "M-s-<left>" #'centaur-tabs-backward-tab)
  (keymap-set centaur-tabs-mode-map "M-s-<right>" #'centaur-tabs-forward-tab))

(use-package tab-bar
  :ensure nil
  :hook (after-init . tab-bar-history-mode)
  :init
  ;; Centaur Tabs owns the visible strip; keep the frame tab bar hidden while
  ;; leaving its window-configuration workspaces reachable through `C-x t'.
  (setq tab-bar-show nil)
  :bind (("s-t" . tab-new)
         ("s-T" . tab-undo)))

(declare-function dashboard-open "dashboard")
(declare-function dashboard-resize-on-hook "dashboard")

(defun my/setup-dashboard-startup ()
  "Open Dashboard on blank interactive startup and configure emacsclient."
  (when (locate-library "dashboard")
    (setq initial-buffer-choice #'dashboard-open)
    (when (and (not noninteractive)
               (not (daemonp))
               (eq (current-buffer) (get-buffer "*scratch*"))
               (< (length command-line-args) 2))
      (dashboard-open))))

(use-package dashboard
  :if (or (locate-library "dashboard") use-package-always-ensure)
  :commands dashboard-open
  :init
  (setq dashboard-icon-type 'nerd-icons
        dashboard-display-icons-p t
        dashboard-set-heading-icons t
        dashboard-set-file-icons t
        dashboard-center-content t
        dashboard-vertically-center-content t
        dashboard-startup-banner 'logo
        dashboard-banner-logo-title "Emacs 31 · Fast Native Dev Environment"
        dashboard-projects-backend 'project-el
        dashboard-items '((recents . 8) (projects . 6))
        dashboard-footer-messages '("Tree-sitter + LSP Mode · Cmd+P files · Cmd+Shift+P commands"))
  (add-hook 'emacs-startup-hook #'my/setup-dashboard-startup 90)
  :config
  (add-hook 'window-size-change-functions #'dashboard-resize-on-hook 100))

(use-package indent-bars
  :if (or (locate-library "indent-bars") use-package-always-ensure)
  :hook (prog-mode . indent-bars-mode)
  :init
  (setq indent-bars-treesit-support t
        indent-bars-treesit-ignore-blank-lines-types '("module")
        ;; The same buffer can be shown in both NS and TTY clients.
        indent-bars-prefer-character (or (daemonp) (not (display-graphic-p)))
        indent-bars-no-descend-lists t
        indent-bars-width-frac 0.15
        indent-bars-pad-frac 0.1
        indent-bars-zigzag nil
        indent-bars-color '(highlight :face-bg t :blend 0.22)
        indent-bars-color-by-depth nil))

(setq-default display-line-numbers-type t
              display-line-numbers-width-start t)
(dolist (hook '(prog-mode-hook text-mode-hook conf-mode-hook))
  (add-hook hook #'display-line-numbers-mode))
(dolist (hook '(prog-mode-hook text-mode-hook))
  (add-hook hook #'hl-line-mode))

;; Use a thin bar in the selected window and hollow cursors elsewhere.
(setq-default cursor-type '(bar . 2)
              cursor-in-non-selected-windows 'hollow)

(use-package rainbow-delimiters
  :if (or (locate-library "rainbow-delimiters") use-package-always-ensure)
  :hook (prog-mode . rainbow-delimiters-mode))

(provide 'init-ui)
;;; init-ui.el ends here
