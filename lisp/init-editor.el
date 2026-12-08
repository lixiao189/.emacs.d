;;; init-editor.el --- Meow and editing shortcuts -*- lexical-binding: t; -*-

(defun my/consult-buffer ()
  "Switch buffers with Consult when its command is available."
  (interactive)
  (call-interactively (if (commandp 'consult-buffer)
                          #'consult-buffer
                        #'switch-to-buffer)))

(defun my/project-menu ()
  "Read a project command using the same bindings as C-x p."
  (interactive)
  (set-transient-map (keymap-lookup global-map "C-x p")))

(use-package meow
  :if (or (locate-library "meow") use-package-always-ensure)
  :demand t
  :init
  (setq meow-use-clipboard t
        meow-use-cursor-position-hack t
        meow-expand-hint-remove-delay 1.5)
  :config
  (setq meow-cheatsheet-layout meow-cheatsheet-layout-qwerty)
  (dolist (rule '((vterm-mode . insert)
                  (dashboard-mode . motion)
                  (treemacs-mode . motion)
                  (magit-status-mode . motion)
                  (help-mode . motion)
                  (compilation-mode . motion)))
    (setf (alist-get (car rule) meow-mode-state-list) (cdr rule)))
  (meow-define-keys 'motion
   '("j" . meow-next)
   '("k" . meow-prev)
   '("<escape>" . ignore))
  ;; Meow defaults to `mode-specific-map', which also backs global C-c.
  (let ((leader (make-sparse-keymap)))
    (set-keymap-parent leader mode-specific-map)
    (setf (alist-get 'leader meow-keymap-alist) leader))
  (meow-leader-define-key
   '("1" . meow-digit-argument)
   '("2" . meow-digit-argument)
   '("3" . meow-digit-argument)
   '("4" . meow-digit-argument)
   '("5" . meow-digit-argument)
   '("6" . meow-digit-argument)
   '("7" . meow-digit-argument)
   '("8" . meow-digit-argument)
   '("9" . meow-digit-argument)
   '("0" . meow-digit-argument)
   '("?" . meow-cheatsheet)
   '("/" . meow-keypad-describe-key)
   '("f" . find-file)
   '("b" . my/consult-buffer)
   '("p" . my/project-menu)
   '("e" . eldoc-box-help-at-point)
   '("m" . magit-status)
   '("s" . consult-ripgrep)
   '("l" . consult-line)
   '("o" . treemacs)
   '("t" . vterm-toggle))
  (meow-normal-define-key
   '("0" . meow-expand-0)
   '("9" . meow-expand-9)
   '("8" . meow-expand-8)
   '("7" . meow-expand-7)
   '("6" . meow-expand-6)
   '("5" . meow-expand-5)
   '("4" . meow-expand-4)
   '("3" . meow-expand-3)
   '("2" . meow-expand-2)
   '("1" . meow-expand-1)
   '("-" . negative-argument)
   '(";" . meow-reverse)
   '("," . meow-inner-of-thing)
   '("." . meow-bounds-of-thing)
   '("[" . meow-beginning-of-thing)
   '("]" . meow-end-of-thing)
   '("a" . meow-append)
   '("A" . meow-open-below)
   '("b" . meow-back-word)
   '("B" . meow-back-symbol)
   '("c" . meow-change)
   '("d" . meow-delete)
   '("D" . meow-backward-delete)
   '("e" . meow-next-word)
   '("E" . meow-next-symbol)
   '("f" . meow-find)
   '("g" . meow-cancel-selection)
   '("G" . meow-grab)
   '("h" . meow-left)
   '("H" . meow-left-expand)
   '("i" . meow-insert)
   '("I" . meow-open-above)
   '("j" . meow-next)
   '("J" . meow-next-expand)
   '("k" . meow-prev)
   '("K" . meow-prev-expand)
   '("l" . meow-right)
   '("L" . meow-right-expand)
   '("m" . meow-join)
   '("n" . meow-search)
   '("o" . meow-block)
   '("O" . meow-to-block)
   '("p" . meow-yank)
   '("q" . meow-quit)
   '("Q" . meow-goto-line)
   '("r" . meow-replace)
   '("R" . meow-swap-grab)
   '("s" . meow-kill)
   '("t" . meow-till)
   '("u" . meow-undo)
   '("U" . meow-undo-in-selection)
   '("v" . meow-visit)
   '("w" . meow-mark-word)
   '("W" . meow-mark-symbol)
   '("x" . meow-line)
   '("X" . meow-goto-line)
   '("y" . meow-save)
   '("Y" . meow-sync-grab)
   '("z" . meow-pop-selection)
   '("'" . repeat)
   '("<escape>" . ignore))
  (meow-global-mode 1))

(keymap-global-set "s-s" #'save-buffer)
(keymap-global-set "s-z" #'undo)
(keymap-global-set "s-Z" #'undo-redo)
(keymap-global-set "s-c" #'kill-ring-save)
(keymap-global-set "s-v" #'yank)
(keymap-global-set "s-x" #'kill-region)
(keymap-global-set "s-a" #'mark-whole-buffer)
(keymap-global-set "s-p" #'project-find-file)
(keymap-global-set "s-P" #'execute-extended-command)
(keymap-global-set "s-f" #'consult-line)
(keymap-global-set "s-F" #'consult-ripgrep)
(keymap-global-set "s-/" #'comment-line)
(keymap-global-set "s-=" #'text-scale-increase)
(keymap-global-set "s--" #'text-scale-decrease)
(keymap-global-set "s-0" (lambda () (interactive) (text-scale-set 0)))

(use-package which-key
  :ensure nil
  :hook (after-init . which-key-mode)
  :init (setq which-key-idle-delay 0.4)
  :config
  (which-key-add-key-based-replacements
    "C-c c" "Code/LSP"
    "C-c g" "Git"
    "C-c t" "Terminal"
    "C-c o" "Open"
    "C-x p" "Project"))

(use-package repeat
  :ensure nil
  :hook (after-init . repeat-mode))

(use-package editorconfig
  :ensure nil
  :hook (after-init . editorconfig-mode))

(use-package avy
  :if (or (locate-library "avy") use-package-always-ensure)
  :bind ("C-;" . avy-goto-char-timer))

(provide 'init-editor)
;;; init-editor.el ends here
