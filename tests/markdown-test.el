;;; markdown-test.el --- Tests for Markdown editing, preview, and math rendering -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'ert)
(require 'package)

(defconst my/markdown-test-root
  (file-name-directory
   (directory-file-name (file-name-directory load-file-name))))

(setq package-user-dir (expand-file-name "elpa" my/markdown-test-root)
      package-quickstart nil)
(package-initialize)
(add-to-list 'load-path (expand-file-name "lisp" my/markdown-test-root))
(require 'use-package)
(setq use-package-always-defer t)
(require 'init-treesit)
(require 'init-markdown)

(ert-deftest my/markdown-image-paste ()
  (let ((dir (make-temp-file "markdown paste " t))
        (bytes (unibyte-string 137 80 78 71 13 10 26 10 0 255)))
    (unwind-protect
        (with-temp-buffer
          (gfm-mode)
          (should (eq (key-binding (kbd "s-v")) #'my/markdown-paste))
          (cl-letf (((symbol-function 'my/markdown-clipboard-png) (lambda () bytes)))
            (should-error (my/markdown-paste) :type 'user-error)
            (setq buffer-file-name (expand-file-name "note.md" dir))
            (my/markdown-paste)
            (should (looking-at "]("))
            (goto-char (point-max))
            (my/markdown-paste-image)
            (let ((files (directory-files (expand-file-name "assets" dir) t "png$")))
              (should (= 2 (length files)))
              (dolist (file files)
                (should (string-search (concat "![](assets/" (file-name-nondirectory file) ")")
                                       (buffer-string)))
                (with-temp-buffer
                  (set-buffer-multibyte nil)
                  (insert-file-contents-literally file)
                  (should (equal bytes (buffer-string))))))))
      (delete-directory dir t))))

(ert-deftest my/markdown-text-paste ()
  (with-temp-buffer
    (gfm-mode)
    (let ((kill-ring '("ordinary text"))
          (interprogram-paste-function nil))
      (cl-letf (((symbol-function 'my/markdown-clipboard-png) #'ignore))
        (should-error (my/markdown-paste-image) :type 'user-error)
        (my/markdown-paste)
        (should (equal "ordinary text" (buffer-string)))))))

(ert-deftest my/markdown-select-mode-prefers-gfm-and-falls-back ()
  "Opening Markdown selects `gfm-mode' when installed and falls back offline."
  (with-temp-buffer
    (my/markdown-select-mode)
    (should (eq major-mode 'gfm-mode))
    (should (bound-and-true-p visual-line-mode))
    (should (bound-and-true-p electric-pair-mode))
    (should (bound-and-true-p markdown-enable-math)))
  (let ((fallback-called nil))
    (cl-letf (((symbol-function 'locate-library) (lambda (&rest _) nil))
              ((symbol-function 'my/treesit-markdown-mode)
               (lambda () (setq fallback-called t) (text-mode))))
      (with-temp-buffer
        (my/markdown-select-mode)
        (should fallback-called)
        (should (eq major-mode 'text-mode))))))

(ert-deftest my/markdown-resolve-command-priority ()
  "Command resolution prefers pandoc, then marked, then cmark, then multimarkdown."
  (cl-letf (((symbol-function 'executable-find)
             (lambda (cmd &rest _) (and (equal cmd "pandoc") "/usr/bin/pandoc"))))
    (should (string-match-p "^pandoc .*--math-method=mathjax"
                            (my/markdown-resolve-command))))
  (cl-letf (((symbol-function 'executable-find)
             (lambda (cmd &rest _) (and (equal cmd "marked") "/usr/bin/marked"))))
    (should (equal (my/markdown-resolve-command) "marked")))
  (cl-letf (((symbol-function 'executable-find)
             (lambda (cmd &rest _) (and (equal cmd "cmark") "/usr/bin/cmark"))))
    (should (equal (my/markdown-resolve-command) "cmark"))))

(ert-deftest my/markdown-xhtml-header-includes-css-and-mathjax ()
  "HTML preview header injects dark/light CSS and MathJax 3 configuration."
  (let ((header (my/markdown-xhtml-header)))
    (should (string-match-p "color-scheme: dark light" header))
    (should (string-match-p "window\\.MathJax" header))
    (should (string-match-p "inlineMath" header))
    (should (string-match-p (regexp-quote my/markdown-mathjax-url) header))))

(ert-deftest my/markdown-find-math-regions-skips-code ()
  "Math scanner finds inline/display formulas while ignoring code blocks and spans."
  (with-temp-buffer
    (insert "# Title\n\n"
            "Inline $a^2 + b^2 = c^2$ and \\(x + y\\).\n\n"
            "Price is \\$5 and `$not_math$` or ``$also_not$``.\n\n"
            "```bash\n"
            "echo $HOME $$not_math$$\n"
            "```\n\n"
            "$$\n"
            "\\int_0^\\infty e^{-x^2}\\,dx = \\frac{\\sqrt{\\pi}}{2}\n"
            "$$\n\n"
            "\\[E = mc^2\\]\n")
    (let ((regions (my/markdown--find-math-regions)))
      (should (= (length regions) 4))
      (should (equal (nth 2 (nth 0 regions)) "a^2 + b^2 = c^2"))
      (should-not (nth 3 (nth 0 regions)))
      (should (equal (nth 2 (nth 1 regions)) "x + y"))
      (should-not (nth 3 (nth 1 regions)))
      (should (equal (nth 2 (nth 2 regions))
                     "\\int_0^\\infty e^{-x^2}\\,dx = \\frac{\\sqrt{\\pi}}{2}"))
      (should (nth 3 (nth 2 regions)))
      (should (equal (nth 2 (nth 3 regions)) "E = mc^2"))
      (should (nth 3 (nth 3 regions))))))

(ert-deftest my/markdown-math-bounds-and-unclosed-fence ()
  (with-temp-buffer
    (insert "正文 $x$\\(y\\)$$ z $$\\[w\\]\n"
            "  ~~~text\n$skip$\n  ~~~\n"
            "\\$5 and `$skip$` $a$\n   ```\n$unfinished$")
    (let ((regions (my/markdown--find-math-regions)))
      (should (= (point) (point-max)))
      (should (equal (mapcar (lambda (span)
                               (buffer-substring (car span) (cadr span)))
                             regions)
                     '("$x$" "\\(y\\)" "$$ z $$" "\\[w\\]" "$a$"))))))

(ert-deftest my/markdown-toggle-math-preview-creates-and-clears-overlays ()
  "Inline math preview creates display overlays and toggles them cleanly."
  (let ((fake-svg (make-temp-file "md-math-test-" nil ".svg")))
    (unwind-protect
        (progn
          (with-temp-file fake-svg
            (insert "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"10\" height=\"10\"/>"))
          (cl-letf (((symbol-function 'my/markdown-math-backend) (lambda () 'dvisvgm))
                    ((symbol-function 'my/markdown--render-math-image)
                     (lambda (&rest _) fake-svg)))
            (with-temp-buffer
              (insert "Formula $a+b$ and $$c+d$$.\n")
              (my/markdown-toggle-math-preview)
              (should (= (length my--markdown-math-overlays) 2))
              (should (overlay-get (car my--markdown-math-overlays) 'display))
              (my/markdown-toggle-math-preview)
              (should (null my--markdown-math-overlays)))))
      (ignore-errors (delete-file fake-svg)))))

(ert-deftest my/markdown-live-preview-falls-back-to-eww-in-tty ()
  "Non-graphical sessions use EWW for live preview."
  (let ((eww-file nil))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) nil))
              ((symbol-function 'markdown-live-preview-window-eww)
               (lambda (file) (setq eww-file file) (current-buffer))))
      (my/markdown-live-preview-window "/tmp/sample.html")
      (should (equal eww-file "/tmp/sample.html")))))

(provide 'markdown-test)
;;; markdown-test.el ends here
