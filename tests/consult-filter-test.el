;;; consult-filter-test.el --- Tests for C-x b buffer filtering -*- lexical-binding: t; -*-

(require 'ert)
(require 'package)

(defconst my/consult-filter-test-root
  (file-name-directory
   (directory-file-name (file-name-directory load-file-name))))

(setq package-user-dir (expand-file-name "elpa" my/consult-filter-test-root)
      package-quickstart nil)
(package-initialize)
(add-to-list 'load-path (expand-file-name "lisp" my/consult-filter-test-root))
(require 'use-package)
(setq use-package-always-defer t)
(require 'init-editor)
(require 'init-minibuffer)
(require 'consult)

;;; Helpers

(defun my/consult-filter-test-visible ()
  "Return the buffer names `consult-buffer' lists by default."
  (consult--buffer-query :filter t :as #'buffer-name))

(defun my/consult-filter-test-hidden ()
  "Return the buffer names only the hidden-buffer source lists."
  (consult--buffer-query :filter 'invert :as #'buffer-name))

;;; Tests

(ert-deftest my/consult-filter-covers-cmd-w-names ()
  "Every buffer `Cmd+W' refuses to close is hidden from `C-x b'."
  (let ((regexps (my/consult-internal-buffer-regexps)))
    (dolist (name my/internal-buffer-names)
      (should (member (concat "\\`" (regexp-quote name) "\\'")
                      regexps))
      (should (member (concat "\\`" (regexp-quote name) "\\'")
                      consult-buffer-filter)))))

(ert-deftest my/consult-filter-hides-logs-and-state ()
  "Logs, caches, and package state stay out of the default buffer list."
  (let ((names '("*Messages*" "*Warnings*" "*eldoc*" "*dashboard*"
                 "*lsp-log*" "*lsp-log: foo:1*" "*lsp-documentation*"
                 "*apheleia-clang-format-log*" "*rust-analyzer hir*"
                 "*Async-native-compile-log*")))
    (dolist (name names)
      (get-buffer-create name))
    (let ((visible (my/consult-filter-test-visible))
          (hidden (my/consult-filter-test-hidden)))
      (dolist (name names)
        (should-not (member name visible))
        (should (member name hidden))))
    (dolist (name names)
      (kill-buffer name))))

(ert-deftest my/consult-filter-keeps-editor-and-tool-buffers ()
  "Scratch, file buffers, help, grep, and vterm stay reachable."
  (let ((file (find-file-noselect (expand-file-name "init.el"
                                                    my/consult-filter-test-root))))
    (dolist (name '("*scratch*" "*Help*" "*grep*" "vterm"))
      (get-buffer-create name))
    (let ((visible (my/consult-filter-test-visible)))
      (dolist (name '("*scratch*" "*Help*" "*grep*" "vterm"))
        (should (member name visible)))
      (should (member (buffer-name file) visible)))
    (with-current-buffer file (set-buffer-modified-p nil))
    (kill-buffer file)
    (dolist (name '("*Help*" "*grep*" "vterm"))
      (kill-buffer name))))

(provide 'consult-filter-test)
;;; consult-filter-test.el ends here
