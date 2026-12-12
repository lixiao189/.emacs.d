;;; init-editor.el --- Editing basics and VS Code style keybindings -*- lexical-binding: t; -*-

;;; Commentary:

;; `init-core' maps the macOS Command key to `super' and Option to `meta', so
;; the bindings read as Cmd+X ("s-x") and Option+X ("M-x").  Search, navigation
;; and formatting entry points fall back to built-in commands when a package is
;; missing.

;;; Code:

(require 'seq)
(eval-when-compile (require 'use-package))

(declare-function apheleia-format-buffer "apheleia" (&optional callback))
(declare-function avy-goto-char-timer "avy" (&optional arg))
(declare-function consult-imenu "consult-imenu" (&optional arg))
(declare-function consult-imenu-multi "consult-imenu" (&optional query))
(declare-function consult-line "consult" (&optional arg))
(declare-function consult-ripgrep "consult" (&optional arg))
(declare-function lsp-execute-code-action "lsp-mode" (action))
(declare-function lsp-feature? "lsp-mode" (method))
(declare-function lsp-format-region "lsp-mode" (start end))
(declare-function lsp-format-buffer "lsp-mode" ())
(declare-function my/lsp-workspace-symbol "init-lsp" ())
(declare-function eldoc-box-help-at-point "eldoc-box" (&optional at-point))
(declare-function embark-dwim "embark" (&optional arg))
(declare-function project-current "project" (&optional maybe-prompt directory))
(declare-function project-find-file "project" (&optional all-files))
(declare-function project-find-regexp "project" (regexp))
(declare-function project-query-replace-regexp "project" (from to &optional delimited))
(declare-function xref-backend-identifier-at-point "xref" (backend))
(declare-function xref-find-backend "xref" ())
(declare-function xref-find-definitions "xref" (identifier))
(declare-function xref-find-definitions-other-window "xref" (identifier))
(declare-function xref-find-references "xref" (identifier))

(defvar apheleia-formatter)
(defvar apheleia-mode)
(defvar apheleia-mode-alist)

(defun my/call-if-available (primary fallback)
  "Call PRIMARY interactively when it is a command, otherwise FALLBACK."
  (call-interactively (if (commandp primary) primary fallback)))

;;; Regions, lines, and indentation

(defun my/copy-region-or-line ()
  "Copy the region, or the whole current line when there is no region."
  (interactive)
  (if (use-region-p)
      (kill-ring-save (region-beginning) (region-end))
    (kill-ring-save (line-beginning-position) (line-beginning-position 2))
    (message "Copied line")))

(defun my/kill-region-or-line ()
  "Kill the region, or the whole current line when there is no region."
  (interactive)
  (if (use-region-p)
      (kill-region (region-beginning) (region-end))
    (kill-whole-line)))

(defun my/kill-whole-lines ()
  "Kill the current line, or every line touched by the region."
  (interactive)
  (if (use-region-p)
      (kill-region (save-excursion
                     (goto-char (region-beginning))
                     (line-beginning-position))
                   (save-excursion
                     (goto-char (region-end))
                     (if (bolp) (point) (line-beginning-position 2))))
    (kill-whole-line)))

(defun my/mark-line ()
  "Select the current line, extending the selection on repeated calls."
  (interactive)
  (let* ((extending (and (eq last-command 'my/mark-line) (use-region-p)))
         (beg (if extending
                  (save-excursion (goto-char (region-beginning))
                                  (line-beginning-position))
                (line-beginning-position)))
         (end (progn (goto-char (line-end-position (if extending 2 1)))
                     (point))))
    (set-mark beg)
    (goto-char end)
    (activate-mark)
    (setq deactivate-mark nil)))

(defun my/newline-below ()
  "Insert an indented empty line below the current line."
  (interactive)
  (goto-char (line-end-position))
  (newline-and-indent))

(defun my/newline-above ()
  "Insert an indented empty line above the current line."
  (interactive)
  (beginning-of-line)
  (open-line 1)
  (indent-according-to-mode))

(defun my/shift-indentation (columns)
  "Shift the current line or region by COLUMNS of indentation."
  (indent-rigidly (if (use-region-p) (region-beginning) (line-beginning-position))
                  (if (use-region-p) (region-end) (line-end-position))
                  columns))

(defun my/indent-line-or-region ()
  "Indent the current line or region one level."
  (interactive)
  (my/shift-indentation tab-width))

(defun my/outdent-line-or-region ()
  "Outdent the current line or region one level."
  (interactive)
  (my/shift-indentation (- tab-width)))

(defun my/comment-line-or-region ()
  "Comment the current line, or the lines of the region."
  (interactive)
  (if (use-region-p)
      (comment-region (region-beginning) (region-end))
    (comment-line 1)))

(defun my/comment-block ()
  "Comment the current line or region using the mode's multi-line style."
  (interactive)
  (let ((comment-style 'multi-line))
    (comment-region (if (use-region-p) (region-beginning) (line-beginning-position))
                    (if (use-region-p) (region-end) (line-end-position)))))

(defun my/uncomment-line-or-region ()
  "Uncomment the current line, or the lines of the region."
  (interactive)
  (uncomment-region (if (use-region-p) (region-beginning) (line-beginning-position))
                    (if (use-region-p) (region-end) (line-end-position))))

;;; Line motion

(defun my/beginning-of-line-dwim ()
  "Move to the first non-blank character, toggling with the line start."
  (interactive "^")
  (let ((first-non-blank (save-excursion (back-to-indentation) (point))))
    (if (= (point) first-non-blank)
        (move-beginning-of-line 1)
      (back-to-indentation))))

(defun my/delete-to-line-start ()
  "Kill from point to the beginning of the line."
  (interactive)
  (kill-line 0))

(defun my/select-symbol ()
  "Select the symbol or word at point."
  (interactive)
  (if-let* ((bounds (or (bounds-of-thing-at-point 'symbol)
                        (bounds-of-thing-at-point 'word))))
      (progn
        (set-mark (car bounds))
        (goto-char (cdr bounds))
        (activate-mark)
        (setq deactivate-mark nil))
    (user-error "Nothing to select at point")))

(defun my/goto-matching-paren ()
  "Jump to the parenthesis matching the one at point."
  (interactive)
  (cond ((memq (char-after) '(?\( ?\[ ?{)) (forward-list 1))
        ((memq (char-before) '(?\) ?\] ?})) (backward-list 1))
        (t (user-error "No parenthesis at point"))))

;;; Moving and duplicating lines

(defun my--move-lines-step (beg end down)
  "Move the whole lines between BEG and END one line DOWN or up.
Return the new beginning of the moved lines, or nil when they
cannot move in that direction."
  (if down
      (let ((next-beg (save-excursion (goto-char end) (forward-line 1) (point))))
        (when (< next-beg (point-max))
          (let* ((next-end (save-excursion (goto-char next-beg)
                                           (line-end-position)))
                 (next (buffer-substring-no-properties next-beg next-end))
                 (block (buffer-substring-no-properties beg end)))
            (delete-region beg next-end)
            (goto-char beg)
            (insert next "\n" block)
            (+ beg (1+ (length next))))))
    (when (> beg (point-min))
      (let* ((previous-beg (save-excursion (goto-char beg)
                                           (forward-line -1)
                                           (line-beginning-position)))
             (previous (buffer-substring-no-properties
                        previous-beg
                        (save-excursion (goto-char previous-beg)
                                        (line-end-position))))
             (block (buffer-substring-no-properties beg end)))
        (delete-region previous-beg end)
        (goto-char previous-beg)
        (insert block "\n" previous)
        previous-beg))))

(defun my/move-lines (arg)
  "Move the current line, or the lines of the region, ARG lines.
A positive ARG moves the lines down and a negative ARG moves them up."
  (interactive "p")
  (let* ((region (use-region-p))
         (beg (save-excursion (goto-char (if region (region-beginning) (point)))
                              (line-beginning-position)))
         (end (save-excursion (goto-char (if region (region-end) (point)))
                              ;; A region ending at a line start only covers
                              ;; the line above it.
                              (line-end-position (if (and region (bolp)) 0 1))))
         (size (- end beg))
         (point-offset (- (point) beg))
         (mark-offset (and region (- (mark) beg)))
         (down (> arg 0)))
    (dotimes (_ (abs arg))
      (when-let* ((new-beg (my--move-lines-step beg end down)))
        (setq beg new-beg
              end (+ new-beg size))))
    (goto-char (+ beg point-offset))
    (when region
      (set-mark (+ beg mark-offset))
      (activate-mark)
      (setq deactivate-mark nil))))

(defun my/move-lines-up (&optional arg)
  "Move the current line or region ARG lines up."
  (interactive "p")
  (my/move-lines (- (or arg 1))))

(defun my/move-lines-down (&optional arg)
  "Move the current line or region ARG lines down."
  (interactive "p")
  (my/move-lines (or arg 1)))

(defun my/duplicate-up ()
  "Duplicate the current line or region above point."
  (interactive)
  (let* ((beg (if (use-region-p) (region-beginning) (line-beginning-position)))
         (end (if (use-region-p) (region-end) (line-end-position)))
         (text (buffer-substring-no-properties beg end)))
    (save-excursion
      (goto-char beg)
      (insert text)
      (unless (bolp)
        (insert "\n")))))

;;; Mouse: Cmd+click on definitions

(defun my--mouse-xref (event command)
  "Run xref COMMAND on the identifier at the position of mouse EVENT."
  (require 'xref)
  (mouse-set-point event)
  (let ((identifier (ignore-errors
                      (xref-backend-identifier-at-point (xref-find-backend)))))
    (if identifier
        (funcall command identifier)
      (user-error "No identifier at the click"))))

(defun my/mouse-goto-definition (event)
  "Jump to the definition of the identifier clicked in EVENT."
  (interactive "e")
  (my--mouse-xref event #'xref-find-definitions))

(defun my/mouse-goto-definition-other-window (event)
  "Show the definition of the identifier clicked in EVENT elsewhere."
  (interactive "e")
  (my--mouse-xref event #'xref-find-definitions-other-window))

(defun my/mouse-find-references (event)
  "List the references of the identifier clicked in EVENT."
  (interactive "e")
  (my--mouse-xref event #'xref-find-references))

;;; Files, windows, search, and code actions

(defun my/find-file-dwim ()
  "Find a file in the current project, or a file anywhere else."
  (interactive)
  (if (project-current)
      (call-interactively #'project-find-file)
    (call-interactively #'find-file)))

(defun my/search-buffer ()
  "Search the current buffer with Consult, or with Isearch."
  (interactive)
  (my/call-if-available 'consult-line #'isearch-forward))

(defun my/search-project ()
  "Search the current project with Consult, or with project.el."
  (interactive)
  (my/call-if-available 'consult-ripgrep #'project-find-regexp))

(defun my/jump-to-symbol ()
  "Jump to a definition in the current buffer."
  (interactive)
  (my/call-if-available 'consult-imenu #'imenu))

(defun my/jump-to-workspace-symbol ()
  "Jump to a symbol in the current workspace or project."
  (interactive)
  (cond ((and (bound-and-true-p lsp-managed-mode)
              (fboundp 'lsp-feature?)
              (lsp-feature? "workspace/symbol")
              (fboundp 'my/lsp-workspace-symbol))
         (call-interactively #'my/lsp-workspace-symbol))
        ((commandp 'consult-imenu-multi)
         (call-interactively #'consult-imenu-multi))
        ((and (fboundp 'xref-find-backend) (xref-find-backend))
         (call-interactively #'xref-find-apropos))
        (t (call-interactively #'imenu))))

(defun my/find-next-symbol ()
  "Search forward for the next occurrence of the symbol at point."
  (interactive)
  (isearch-forward-symbol-at-point 1))

(defun my/find-previous-symbol ()
  "Search backward for the previous occurrence of the symbol at point."
  (interactive)
  (isearch-forward-symbol-at-point -1))

(defun my/confirm-close-untitled-buffer ()
  "Confirm before discarding unsaved text in the current untitled buffer."
  (or buffer-file-name
      (not (buffer-modified-p))
      (yes-or-no-p (format "Discard unsaved text in %s? " (buffer-name)))))

(defun my/new-empty-buffer ()
  "Switch to a new empty buffer."
  (interactive)
  (switch-to-buffer (generate-new-buffer "untitled"))
  (add-hook 'kill-buffer-query-functions #'my/confirm-close-untitled-buffer nil t))

(defun my/editor-buffer-p (buffer)
  "Return non-nil if BUFFER visits a file or is a new editor buffer."
  (or (buffer-file-name buffer)
      (memq #'my/confirm-close-untitled-buffer
            (buffer-local-value 'kill-buffer-query-functions buffer))))

(defconst my/internal-buffer-names
  '("*Messages*" "*eldoc*" "*Warnings*" "*Flymake log*"
    "*Flymake diagnostics*" "*Compile-Log*" "*Backtrace*")
  "Buffers that `Cmd+W' must never close.

These are package caches and logs that are recreated on demand, so closing
them destroys state without giving the user anything back.  Hidden buffers,
whose names start with a space, are excluded by `my/closable-buffer-p'.")

(defun my/closable-buffer-p (buffer)
  "Return non-nil when `Cmd+W' may close BUFFER.

Unlike `my/editor-buffer-p', which mirrors the Centaur Tabs list and only
accepts file buffers, this accepts tool buffers such as Dired, help and grep.
`kill-buffer' still asks about modified contents, running processes and
untitled buffers through `kill-buffer-query-functions'."
  (let ((name (buffer-name buffer)))
    (and (not (minibufferp buffer))
         (not (string-prefix-p " " name))
         (not (member name my/internal-buffer-names)))))

(defun my/open-init-file ()
  "Open this configuration's init.el."
  (interactive)
  (find-file (expand-file-name "init.el" user-emacs-directory)))

(defun my/split-window-right-and-focus ()
  "Split the selected window to the right and select the new window."
  (interactive)
  (split-window-right)
  (other-window 1))

(declare-function ns-do-hide-emacs "ns-win" ())

(defun my/close-frame ()
  "Close the selected frame, hiding Emacs if it has its last NS frame."
  (let ((frame (selected-frame)))
    (if (and (eq window-system 'ns)
             (not (daemonp))
             (not (frame-parameter frame 'client))
             ;; Popup child frames can outlive the last visible NS window.
             (not (seq-some
                   (lambda (other)
                     (and (not (eq other frame))
                          (eq (frame-terminal other) (frame-terminal frame))
                          (frame-visible-p other)
                          (not (frame-parameter other 'parent-frame))
                          (not (frame-parameter other 'delete-before))))
                   (frame-list))))
        (ns-do-hide-emacs)
      (delete-frame frame))))

(defun my/close-split-buffer-or-frame ()
  "Close the selected split, tab, buffer, or frame in that order.

`window-deletable-p' reports `tab' when closing the tab is what actually
removes the window, that is when the tab holds a single split.  Closing the
tab keeps its buffers alive, like closing a split does."
  (interactive)
  (let* ((window (selected-window))
         (buffer (window-buffer window))
         (deletable (window-deletable-p window)))
    (cond
     ((eq deletable 'tab) (tab-bar-close-tab))
     ((eq deletable t) (delete-window window))
     ((my/closable-buffer-p buffer)
      (if (delq window (get-buffer-window-list buffer nil t))
          (switch-to-prev-buffer window 'bury)
        (kill-buffer buffer)))
     ((eq window (window-main-window)) (my/close-frame))
     (t (user-error "Cannot close this window")))))

(defun my/reset-text-scale ()
  "Reset the text scale of the current buffer."
  (interactive)
  (text-scale-set 0))

(defun my/keyboard-escape ()
  "Deactivate the region, or abort the pending command."
  (interactive)
  (cond ((minibufferp) (abort-recursive-edit))
        ((region-active-p) (deactivate-mark t))
        (t (keyboard-quit))))

;;; Formatting and code actions

(defun my/format-buffer ()
  "Format the buffer with Apheleia, LSP Mode, or plain indentation."
  (interactive)
  (cond ((and (locate-library "apheleia")
              (require 'apheleia nil t)
              (or (bound-and-true-p apheleia-formatter)
                  (assq major-mode apheleia-mode-alist)))
         (call-interactively #'apheleia-format-buffer))
        ((bound-and-true-p lsp-managed-mode)
         (call-interactively #'lsp-format-buffer))
        (t (indent-region (point-min) (point-max))
           (message "Indented the buffer without an external formatter"))))

(defun my/format-region-or-buffer ()
  "Format the active region, or the whole buffer."
  (interactive)
  (if (use-region-p)
      (let ((beg (region-beginning))
            (end (region-end)))
        (cond ((and (bound-and-true-p lsp-managed-mode)
                    (ignore-errors (lsp-format-region beg end) t)))
              (t (indent-region beg end)
                 (message "Indented the region without an external formatter"))))
    (my/format-buffer)))

(defun my/code-action ()
  "Run the LSP code action menu, `embark-dwim', or `complete-symbol'."
  (interactive)
  (cond ((bound-and-true-p lsp-managed-mode)
         (call-interactively #'lsp-execute-code-action))
        ((commandp 'embark-dwim)
         (call-interactively #'embark-dwim))
        (t (call-interactively #'complete-symbol))))

(defun my/documentation-at-point ()
  "Show the documentation of the symbol at point."
  (interactive)
  (cond ((commandp 'eldoc-box-help-at-point)
         (call-interactively #'eldoc-box-help-at-point))
        ((fboundp 'eldoc-print-current-symbol-info)
         (eldoc-print-current-symbol-info))
        (t (call-interactively #'describe-symbol))))

;;; Key bindings

(defvar my/coding-keys
  (let ((map (make-sparse-keymap)))
    (keymap-set map "s-i" #'my/documentation-at-point)
    (keymap-set map "s-f" #'my/format-region-or-buffer)
    (keymap-set map "s-c" #'my/comment-line-or-region)
    (keymap-set map "s-u" #'my/uncomment-line-or-region)
    map)
  "Prefix keymap for the `s-k' chord, following the VS Code Cmd+K prefixes.")

(keymap-global-set "s-k" my/coding-keys)

;; Editing.
(keymap-global-set "s-c" #'my/copy-region-or-line)
(keymap-global-set "s-x" #'my/kill-region-or-line)
(keymap-global-set "s-v" #'yank)
(keymap-global-set "s-z" #'undo)
(keymap-global-set "s-Z" #'undo-redo)
(keymap-global-set "s-a" #'mark-whole-buffer)
(keymap-global-set "s-l" #'my/mark-line)
(keymap-global-set "s-K" #'my/kill-whole-lines)
(keymap-global-set "s-<return>" #'my/newline-below)
(keymap-global-set "S-s-<return>" #'my/newline-above)
(keymap-global-set "M-<up>" #'my/move-lines-up)
(keymap-global-set "M-<down>" #'my/move-lines-down)
(keymap-global-set "M-S-<up>" #'my/duplicate-up)
(keymap-global-set "M-S-<down>" #'duplicate-dwim)
(keymap-global-set "s-]" #'my/indent-line-or-region)
(keymap-global-set "s-[" #'my/outdent-line-or-region)
(keymap-global-set "s-/" #'comment-line)
(keymap-global-set "M-A" #'my/comment-block)
(keymap-global-set "s-<backspace>" #'my/delete-to-line-start)
(keymap-global-set "s-<left>" #'my/beginning-of-line-dwim)
(keymap-global-set "s-<right>" #'move-end-of-line)
(keymap-global-set "s-<up>" #'beginning-of-buffer)
(keymap-global-set "s-<down>" #'end-of-buffer)
(keymap-global-set "s-|" #'my/goto-matching-paren)
(keymap-global-set "s-d" #'my/select-symbol)
(keymap-global-set "<escape>" #'my/keyboard-escape)

;; Files and windows.
(keymap-global-set "s-p" #'my/find-file-dwim)
(keymap-global-set "s-P" #'execute-extended-command)
(keymap-global-set "<f1>" #'execute-extended-command)
(keymap-global-set "s-o" #'find-file)
(keymap-global-set "s-n" #'my/new-empty-buffer)
(keymap-global-set "s-s" #'save-buffer)
(keymap-global-set "s-S" #'write-file)
(keymap-global-set "M-s-s" #'save-some-buffers)
(keymap-global-set "s-q" #'save-buffers-kill-terminal)
(keymap-global-set "s-w" #'my/close-split-buffer-or-frame)
(keymap-global-set "s-," #'my/open-init-file)
(keymap-global-set "s-\\" #'my/split-window-right-and-focus)
(keymap-global-set "M-z" #'visual-line-mode)

;; Search, navigation, and code.
(keymap-global-set "s-f" #'my/search-buffer)
(keymap-global-set "s-F" #'my/search-project)
(keymap-global-set "M-s-f" #'query-replace)
(keymap-global-set "s-H" #'project-query-replace-regexp)
(keymap-global-set "s-g" #'my/find-next-symbol)
(keymap-global-set "s-G" #'my/find-previous-symbol)
(keymap-global-set "s-t" #'my/jump-to-workspace-symbol)
(keymap-global-set "s-O" #'my/jump-to-symbol)
(keymap-global-set "<f12>" #'xref-find-definitions)
(keymap-global-set "M-<f12>" #'xref-find-definitions-other-window)
(keymap-global-set "S-<f12>" #'xref-find-references)
(keymap-global-set "C--" #'xref-go-back)
(keymap-global-set "C-S--" #'xref-go-forward)
(keymap-global-set "s-." #'my/code-action)
(keymap-global-set "M-F" #'my/format-buffer)

;; Mouse: definitions and references.  Ignoring press and drag keeps Cmd+click
;; from reporting an undefined binding or dragging a selection.
(keymap-global-set "s-<down-mouse-1>" #'ignore)
(keymap-global-set "s-<drag-mouse-1>" #'ignore)
(keymap-global-set "s-<mouse-1>" #'my/mouse-goto-definition)
(keymap-global-set "M-s-<down-mouse-1>" #'ignore)
(keymap-global-set "M-s-<drag-mouse-1>" #'ignore)
(keymap-global-set "M-s-<mouse-1>" #'my/mouse-goto-definition-other-window)
(keymap-global-set "S-s-<down-mouse-1>" #'ignore)
(keymap-global-set "S-s-<drag-mouse-1>" #'ignore)
(keymap-global-set "S-s-<mouse-1>" #'my/mouse-find-references)

;; Zoom.
(keymap-global-set "s-=" #'text-scale-increase)
(keymap-global-set "s--" #'text-scale-decrease)
(keymap-global-set "s-0" #'my/reset-text-scale)

;; Repeat a symbol search from inside Isearch, so Cmd+G keeps working there.
(with-eval-after-load 'isearch
  (keymap-set isearch-mode-map "s-g" #'isearch-repeat-forward)
  (keymap-set isearch-mode-map "s-G" #'isearch-repeat-backward))

;;; Packages

(use-package hideshow
  :ensure nil
  :bind (:map hs-minor-mode-map
              ("M-s-[" . hs-hide-block)
              ("M-s-]" . hs-show-block)
              ("s-k s-0" . hs-hide-all)
              ("s-k s-j" . hs-show-all))
  :custom
  ;; Per-line Tree-sitter indicator scans run inside jit-lock and dominate
  ;; fontification cost; keep keyboard folding without drawing margin arrows.
  (hs-show-indicators nil))

(defvar my--editorconfig-enabled nil)

(defun my/enable-editorconfig (&rest _)
  "Enable `editorconfig-mode' on the first file open or idle."
  (unless my--editorconfig-enabled
    (setq my--editorconfig-enabled t)
    (advice-remove 'find-file-noselect #'my/enable-editorconfig)
    (editorconfig-mode 1)))

(defun my/enable-deferred-editor-modes ()
  "Enable non-first-frame editor minor modes shortly after startup."
  (which-key-mode 1)
  (repeat-mode 1)
  (my/enable-editorconfig))

(defun my/schedule-deferred-editor-modes ()
  "Schedule deferred editor minor modes once Emacs is idle."
  (run-with-idle-timer 0.3 nil #'my/enable-deferred-editor-modes))

(add-hook 'emacs-startup-hook #'my/schedule-deferred-editor-modes)
(advice-add 'find-file-noselect :before #'my/enable-editorconfig)

(use-package which-key
  :ensure nil
  :commands which-key-mode
  :init (setq which-key-idle-delay 0.4)
  :config
  (which-key-add-key-based-replacements
    "s-k" "Coding"
    "C-c c" "Code/LSP"
    "C-c g" "Git"
    "C-c m" "Markdown"
    "C-c t" "Terminal"
    "C-c o" "Open"
    "C-x p" "Project"))

(use-package repeat
  :ensure nil
  :commands repeat-mode)

(use-package editorconfig
  :ensure nil
  :commands editorconfig-mode)

(use-package avy
  :if (or (locate-library "avy") use-package-always-ensure)
  :bind ("C-;" . avy-goto-char-timer))

(provide 'init-editor)
;;; init-editor.el ends here
