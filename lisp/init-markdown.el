;;; init-markdown.el --- Markdown editing, preview, and math rendering -*- lexical-binding: t; -*-

(require 'seq)
(eval-when-compile (require 'use-package))

(declare-function markdown-insert-inline-image "markdown-mode" (text url &optional title))
(declare-function gfm-mode "markdown-mode" ())
(declare-function markdown-live-preview-mode "markdown-mode" (&optional arg))
(declare-function markdown-live-preview-window-eww "markdown-mode" (file))
(declare-function markdown-preview "markdown-mode" (&optional output-buffer-name))
(declare-function markdown-toggle-inline-images "markdown-mode" ())
(declare-function markdown-toggle-markup-hiding "markdown-mode" (&optional arg))
(declare-function my/treesit-markdown-mode "init-treesit" ())
(declare-function url-hexify-string "url-util" (string &optional allowed-chars))
(declare-function xwidget-webkit-browse-url "xwidget" (url &optional new-session))
(declare-function xwidget-webkit-current-session "xwidget" ())
(declare-function xwidget-webkit-goto-uri "xwidget" (xwidget uri))
(declare-function xwidget-webkit-last-session-buffer "xwidget" ())

(defvar markdown-code-lang-modes)
(defvar markdown-live-preview-buffer)
(defvar markdown-live-preview-window-function)
(defvar markdown-mode-map)
(defvar no-littering-var-directory)
(defvar url-path-allowed-chars)

;;; Mode selection with offline fallback

(defun my/markdown-select-mode ()
  "Select `gfm-mode' when `markdown-mode' is installed, else Tree-sitter or text."
  (cond
   ((locate-library "markdown-mode")
    (gfm-mode))
   ((fboundp 'my/treesit-markdown-mode)
    (my/treesit-markdown-mode))
   (t
    (text-mode))))

(add-to-list 'auto-mode-alist
             '("\\.\\(?:md\\|markdown\\|mkd\\|mdx\\)\\'" . my/markdown-select-mode))

;;; HTML preview backend and MathJax styling

(defcustom my/markdown-mathjax-url
  "https://cdn.jsdelivr.net/npm/mathjax@3/es5/tex-svg.js"
  "Script URL used by HTML previews to render LaTeX math with MathJax.
Set this to a local file:// URL for offline MathJax rendering."
  :type 'string
  :group 'markdown)

(defun my/markdown-resolve-command ()
  "Prefer Pandoc with MathJax, then the first available fallback."
  (let ((pandoc "pandoc --from=gfm+tex_math_dollars --to=html5 --math-method=mathjax"))
    (or (and (executable-find "pandoc") pandoc)
        (seq-find #'executable-find '("marked" "cmark" "multimarkdown"))
        pandoc)))

(defun my/markdown-xhtml-header ()
  "Build the HTML <head> snippet with theme-aware CSS and MathJax 3 config."
  (concat
   "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">\n"
   "<style>\n"
   ":root {\n"
   "  color-scheme: dark light;\n"
   "  --bg: #1a1b26;\n"
   "  --fg: #c0caf5;\n"
   "  --muted: #9aa5ce;\n"
   "  --accent: #7aa2f7;\n"
   "  --surface: #24283b;\n"
   "  --border: #3b4261;\n"
   "  --code-fg: #e0af68;\n"
   "}\n"
   "@media (prefers-color-scheme: light) {\n"
   "  :root {\n"
   "    --bg: #ffffff;\n"
   "    --fg: #24292f;\n"
   "    --muted: #57606a;\n"
   "    --accent: #0969da;\n"
   "    --surface: #f6f8fa;\n"
   "    --border: #d0d7de;\n"
   "    --code-fg: #953800;\n"
   "  }\n"
   "}\n"
   "body {\n"
   "  box-sizing: border-box;\n"
   "  max-width: 880px;\n"
   "  margin: 0 auto;\n"
   "  padding: 28px 36px 64px;\n"
   "  background: var(--bg);\n"
   "  color: var(--fg);\n"
   "  font-family: -apple-system, BlinkMacSystemFont, \"PingFang SC\", \"Segoe UI\", Helvetica, Arial, sans-serif;\n"
   "  font-size: 16px;\n"
   "  line-height: 1.7;\n"
   "  word-wrap: break-word;\n"
   "}\n"
   "h1, h2, h3, h4, h5, h6 {\n"
   "  color: var(--accent);\n"
   "  margin-top: 1.4em;\n"
   "  margin-bottom: 0.6em;\n"
   "  font-weight: 600;\n"
   "  line-height: 1.3;\n"
   "}\n"
   "h1, h2 { padding-bottom: 0.3em; border-bottom: 1px solid var(--border); }\n"
   "a { color: var(--accent); text-decoration: none; }\n"
   "a:hover { text-decoration: underline; }\n"
   "code, pre {\n"
   "  font-family: \"Maple Mono NF CN\", \"SF Mono\", Menlo, Consolas, monospace;\n"
   "  font-size: 0.9em;\n"
   "}\n"
   ":not(pre) > code {\n"
   "  background: var(--surface);\n"
   "  color: var(--code-fg);\n"
   "  padding: 0.15em 0.4em;\n"
   "  border-radius: 5px;\n"
   "}\n"
   "pre {\n"
   "  background: var(--surface);\n"
   "  border: 1px solid var(--border);\n"
   "  border-radius: 8px;\n"
   "  padding: 14px 16px;\n"
   "  overflow-x: auto;\n"
   "  line-height: 1.5;\n"
   "}\n"
   "blockquote {\n"
   "  margin: 1em 0;\n"
   "  padding: 0.2em 1em;\n"
   "  color: var(--muted);\n"
   "  border-left: 4px solid var(--accent);\n"
   "  background: var(--surface);\n"
   "  border-radius: 0 6px 6px 0;\n"
   "}\n"
   "table {\n"
   "  border-collapse: collapse;\n"
   "  margin: 1em 0;\n"
   "  width: auto;\n"
   "  max-width: 100%;\n"
   "  display: block;\n"
   "  overflow-x: auto;\n"
   "}\n"
   "th, td { border: 1px solid var(--border); padding: 6px 12px; }\n"
   "th { background: var(--surface); font-weight: 600; }\n"
   "img { max-width: 100%; height: auto; border-radius: 6px; }\n"
   "hr { border: none; border-top: 1px solid var(--border); margin: 1.8em 0; }\n"
   "mjx-container { overflow-x: auto; overflow-y: hidden; }\n"
   "</style>\n"
   "<script>\n"
   "window.MathJax = {\n"
   "  tex: {\n"
   "    inlineMath: [['$', '$'], ['\\\\(', '\\\\)']],\n"
   "    displayMath: [['$$', '$$'], ['\\\\[', '\\\\]']],\n"
   "    processEscapes: true,\n"
   "    processEnvironments: true\n"
   "  },\n"
   "  svg: { fontCache: 'global' }\n"
   "};\n"
   "</script>\n"
   (format "<script id=\"MathJax-script\" async src=\"%s\"></script>\n"
           my/markdown-mathjax-url)))

(defun my/markdown-live-preview-window (file)
  "Render exported Markdown HTML FILE in an embedded WebKit xwidget or EWW.
Uses `xwidget-webkit' in GUI frames when Emacs is built with XWIDGETS so CSS
and MathJax formulas render natively; falls back to EWW in terminal sessions."
  (if (and (display-graphic-p)
           (featurep 'xwidget-internal)
           (require 'xwidget nil t)
           (require 'url-util nil t))
      (let* ((uri (concat "file://" (url-hexify-string (expand-file-name file)
                                                       url-path-allowed-chars)))
             (existing (and (buffer-live-p markdown-live-preview-buffer)
                            (with-current-buffer markdown-live-preview-buffer
                              (derived-mode-p 'xwidget-webkit-mode))
                            markdown-live-preview-buffer)))
        (if existing
            (with-current-buffer existing
              (when-let* ((session (xwidget-webkit-current-session)))
                (xwidget-webkit-goto-uri session uri))
              existing)
          (xwidget-webkit-browse-url uri t)
          (or (and (fboundp 'xwidget-webkit-last-session-buffer)
                   (xwidget-webkit-last-session-buffer))
              (current-buffer))))
    (markdown-live-preview-window-eww file)))

;;; Inline LaTeX math overlay rendering

(defcustom my/markdown-math-preview-scale 1.25
  "Scale factor for inline LaTeX math SVG/PNG previews in Markdown buffers."
  :type 'number
  :group 'markdown)

(defcustom my/markdown-math-preview-preamble
  "\\documentclass[12pt]{article}\n\\usepackage[utf8]{inputenc}\n\\usepackage{amsmath,amssymb,xcolor}\n\\pagestyle{empty}\n"
  "LaTeX preamble used when rendering inline Markdown math overlays."
  :type 'string
  :group 'markdown)

(defvar-local my--markdown-math-overlays nil
  "List of active inline math preview overlays in the current buffer.")

(defun my/markdown-math-cache-dir ()
  "Return the cache directory for rendered Markdown LaTeX formulas."
  (let ((dir (if (bound-and-true-p no-littering-var-directory)
                 (expand-file-name "markdown-math-cache" no-littering-var-directory)
               (expand-file-name "var/markdown-math-cache" user-emacs-directory))))
    (make-directory dir t)
    dir))

(defun my/markdown-math-backend ()
  "Return the available local LaTeX-to-image backend symbol, or nil.
Prefers `dvisvgm' (crisp vector SVG), then `dvipng' (transparent PNG)."
  (when (executable-find "latex")
    (cond
     ((and (executable-find "dvisvgm") (image-type-available-p 'svg)) 'dvisvgm)
     ((and (executable-find "dvipng") (image-type-available-p 'png)) 'dvipng)
     (t nil))))

(defun my/markdown--foreground-hex ()
  "Return the current default foreground color as a 6-digit uppercase hex string."
  (let* ((fg (or (face-foreground 'default nil t) "#c0caf5"))
         (rgb (color-name-to-rgb fg)))
    (if rgb
        (format "%02X%02X%02X"
                (round (* 255 (nth 0 rgb)))
                (round (* 255 (nth 1 rgb)))
                (round (* 255 (nth 2 rgb))))
      "C0CAF5")))

(defun my/markdown--find-math-regions ()
  "Return (BEG END FORMULA DISPLAY-P) spans outside Markdown code."
  (let (regions)
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward
              (rx (or (seq bol (* (any " \t")) (group (or (>= 3 "`") (>= 3 "~"))))
                      (any "`$\\")))
              nil t)
        (cond
         ((match-beginning 1)
          (let ((fence (match-string-no-properties 1)))
            (forward-line 1)
            (when (re-search-forward
                   (concat "^[ \t]*" (regexp-quote fence) "[ \t]*$") nil 'move)
              (forward-line 1))))
         ((eq (char-before) ?`)
          (let ((ticks (1+ (skip-chars-forward "`"))))
            (search-forward (make-string ticks ?`) nil t)))
         ((eq (char-before) ?\\)
          (cond
           ((looking-at (rx (or (seq "[" (group (+? anything)) "\\]")
                                (seq "(" (group (+? anything)) "\\)"))))
            (let ((display-p (and (match-beginning 1) t)))
              (push (list (1- (point)) (match-end 0)
                          (match-string-no-properties (if display-p 1 2)) display-p)
                    regions))
            (goto-char (match-end 0)))
           ((not (eobp)) (forward-char 1))))
         (t
          (let ((display-p (eq (char-after) ?$)))
            (when (looking-at
                   (if display-p
                       "\\$\\(\\(?:[^$]\\|\\\\\\$\\|\\$[^$]\\)+?\\)\\$\\$"
                     "\\([^ \t\n$]\\(?:[^\n$]\\|\\\\\\$\\)*?[^ \t\n$\\]\\|[^ \t\n$\\]\\)\\$"))
              (let ((beg (1- (point)))
                    (end (match-end 0))
                    (body (match-string-no-properties 1)))
                (when display-p (setq body (string-trim body)))
                (unless (string-empty-p body)
                  (push (list beg end body display-p) regions))
                (goto-char end))))))))
    (nreverse regions)))

(defun my/markdown--render-math-image (formula display-p backend fg-hex &optional force)
  "Render FORMULA using BACKEND (`dvisvgm' or `dvipng') and return the image path.
DISPLAY-P selects display-style math.  FG-HEX sets the foreground color.
When FORCE is non-nil, ignore cached files."
  (let* ((ext (if (eq backend 'dvisvgm) "svg" "png"))
         (key (secure-hash 'sha1
                           (format "%s|%s|%s|%s|%s|%s"
                                   backend fg-hex my/markdown-math-preview-scale
                                   display-p my/markdown-math-preview-preamble
                                   formula)))
         (out-file (expand-file-name (format "%s.%s" key ext)
                                     (my/markdown-math-cache-dir))))
    (when (or force (not (file-exists-p out-file)))
      (let* ((tmp-dir (make-temp-file "emacs-md-math-" t))
             (tex-file (expand-file-name "formula.tex" tmp-dir))
             (dvi-file (expand-file-name "formula.dvi" tmp-dir))
             (wrapped (if display-p
                          (format "\\[%s\\]" formula)
                        (format "$%s$" formula))))
        (unwind-protect
            (progn
              (with-temp-file tex-file
                (insert my/markdown-math-preview-preamble
                        "\\begin{document}\n"
                        (format "\\color[HTML]{%s}\n" fg-hex)
                        wrapped "\n"
                        "\\end{document}\n"))
              (unless (eq 0 (call-process "latex" nil nil nil
                                          "-interaction=nonstopmode"
                                          "-halt-on-error"
                                          (concat "-output-directory=" tmp-dir)
                                          tex-file))
                (error "latex failed for formula"))
              (pcase backend
                ('dvisvgm
                 (unless (eq 0 (call-process "dvisvgm" nil nil nil
                                             "--no-fonts"
                                             "--exact-bbox"
                                             (format "--scale=%.2f"
                                                     my/markdown-math-preview-scale)
                                             "-o" out-file
                                             dvi-file))
                   (error "dvisvgm failed for formula")))
                ('dvipng
                 (unless (eq 0 (call-process "dvipng" nil nil nil
                                             "-bg" "Transparent"
                                             "-T" "tight"
                                             "-D" (number-to-string
                                                   (round (* 140 my/markdown-math-preview-scale)))
                                             "-o" out-file
                                             dvi-file))
                   (error "dvipng failed for formula")))))
          (ignore-errors (delete-directory tmp-dir t)))))
    (and (file-exists-p out-file) out-file)))

(defun my/markdown-clear-math-preview ()
  "Remove all inline LaTeX math preview overlays in the current buffer."
  (interactive)
  (mapc #'delete-overlay my--markdown-math-overlays)
  (setq my--markdown-math-overlays nil))

(defun my/markdown-preview-math (&optional force)
  "Render LaTeX math expressions in the current Markdown buffer as overlays.
With prefix argument FORCE, re-render formulas without reusing the cache."
  (interactive "P")
  (let ((backend (my/markdown-math-backend)))
    (unless backend
      (user-error
       "Inline math preview needs `latex' and `dvisvgm' (or `dvipng'). Install with `tlmgr install dvisvgm', or use C-c m p for MathJax side preview"))
    (my/markdown-clear-math-preview)
    (let* ((regions (my/markdown--find-math-regions))
           (fg-hex (my/markdown--foreground-hex))
           (img-type (if (eq backend 'dvisvgm) 'svg 'png))
           (rendered 0)
           (failed 0))
      (dolist (region regions)
        (pcase-let ((`(,beg ,end ,formula ,display-p) region))
          (condition-case nil
              (when-let* ((img-file (my/markdown--render-math-image
                                     formula display-p backend fg-hex force)))
                (let ((ov (make-overlay beg end)))
                  (overlay-put ov 'my-markdown-math t)
                  (overlay-put ov 'display
                               (create-image img-file img-type nil :ascent 'center))
                  (overlay-put ov 'help-echo formula)
                  (push ov my--markdown-math-overlays)
                  (setq rendered (1+ rendered))))
            (error (setq failed (1+ failed))))))
      (message "Markdown math preview: %d rendered%s"
               rendered
               (if (> failed 0) (format ", %d failed" failed) "")))))

(defun my/markdown-toggle-math-preview (&optional force)
  "Toggle inline LaTeX math overlays in the current Markdown buffer.
With prefix argument FORCE, re-render all formulas."
  (interactive "P")
  (if (and my--markdown-math-overlays (not force))
      (progn
        (my/markdown-clear-math-preview)
        (message "Markdown math preview cleared"))
    (my/markdown-preview-math force)))

;;; Markdown mode setup

(defun my/markdown-clipboard-png ()
  "Return PNG bytes from the macOS clipboard, or nil."
  (when-let* ((program (or (executable-find "pngpaste")
                           (and (file-executable-p "/opt/homebrew/bin/pngpaste")
                                "/opt/homebrew/bin/pngpaste"))))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (let ((coding-system-for-read 'binary)
            (default-directory temporary-file-directory))
        (when (and (equal 0 (call-process program nil '(t nil) nil "-"))
                   (string-prefix-p "\211PNG\r\n\032\n" (buffer-string)))
          (buffer-string))))))

(defun my/markdown-paste-image (&optional allow-text)
  "Save a clipboard PNG next to the document and insert a Markdown link.
With ALLOW-TEXT, fall back to normal yank when there is no image."
  (interactive "*")
  (barf-if-buffer-read-only)
  (if-let* ((png (my/markdown-clipboard-png)))
      (progn
        (unless (and buffer-file-name (not (file-remote-p buffer-file-name)))
          (user-error "Save the Markdown document locally before pasting images"))
        (let* ((dir (file-name-directory buffer-file-name))
               (prefix (expand-file-name "assets/image-" dir))
               (coding-system-for-write 'binary))
          (make-directory (file-name-directory prefix) t)
          (let ((file (make-temp-file prefix nil ".png" png)))
            (condition-case err
                (markdown-insert-inline-image nil (file-relative-name file dir))
              (error (delete-file file) (signal (car err) (cdr err)))))))
    (if allow-text
        (call-interactively #'yank)
      (user-error "No clipboard image found. Check pngpaste (brew install pngpaste)"))))

(defun my/markdown-paste ()
  "Paste an image or yank text.  With a prefix, always yank text."
  (interactive)
  (if current-prefix-arg
      (call-interactively #'yank)
    (my/markdown-paste-image t)))

(defun my/markdown-editing-setup ()
  "Enable reading and editing conveniences for Markdown buffers."
  (visual-line-mode 1)
  (electric-pair-local-mode 1)
  (setq-local markdown-command (my/markdown-resolve-command)
              markdown-xhtml-header-content (my/markdown-xhtml-header)))

(use-package markdown-mode
  :if (or (locate-library "markdown-mode") use-package-always-ensure)
  :commands (markdown-mode gfm-mode)
  :hook (markdown-mode . my/markdown-editing-setup)
  :bind (:map markdown-mode-map
              ("s-v" . my/markdown-paste)
              ("C-c m y" . my/markdown-paste-image)
              ("s-V" . markdown-live-preview-mode)
              ("s-k v" . markdown-live-preview-mode)
              ("C-c m p" . markdown-live-preview-mode)
              ("C-c m o" . markdown-preview)
              ("C-c m l" . my/markdown-toggle-math-preview)
              ("C-c m m" . markdown-toggle-markup-hiding)
              ("C-c m i" . markdown-toggle-inline-images))
  :custom
  (markdown-enable-math t)
  (markdown-enable-wiki-links t)
  (markdown-asymmetric-header t)
  (markdown-fontify-code-blocks-natively t)
  (markdown-gfm-use-electric-backquote-code-block t)
  (markdown-header-scaling t)
  (markdown-header-scaling-values '(1.45 1.3 1.18 1.08 1.02 1.0))
  (markdown-hide-urls t)
  (markdown-max-image-size '(800 . 600))
  (markdown-split-window-direction 'right)
  (markdown-live-preview-delete-export 'delete-on-destroy)
  (markdown-live-preview-window-function #'my/markdown-live-preview-window)
  :config
  (dolist (entry '(("c" c . c-ts-mode)
                   ("cpp" cpp . c++-ts-mode)
                   ("c++" cpp . c++-ts-mode)
                   ("python" python . python-ts-mode)
                   ("py" python . python-ts-mode)
                   ("go" go . go-ts-mode)
                   ("rust" rust . rust-ts-mode)
                   ("rs" rust . rust-ts-mode)
                   ("json" json . json-ts-mode)
                   ("yaml" yaml . yaml-ts-mode)
                   ("yml" yaml . yaml-ts-mode)
                   ("toml" toml . toml-ts-mode)
                   ("bash" bash . bash-ts-mode)
                   ("sh" bash . bash-ts-mode)
                   ("zsh" bash . bash-ts-mode)
                   ("cmake" cmake . cmake-ts-mode)
                   ("dockerfile" dockerfile . dockerfile-ts-mode)))
    (pcase-let ((`(,name ,lang . ,mode) entry))
      (when (and (fboundp 'treesit-language-available-p)
                 (treesit-language-available-p lang))
        (setf (alist-get name markdown-code-lang-modes nil nil #'equal) mode)))))

(provide 'init-markdown)
;;; init-markdown.el ends here
