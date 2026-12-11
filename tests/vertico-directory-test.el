;;; vertico-directory-test.el --- Minibuffer DEL binding tests -*- lexical-binding: t; -*-

;; Focused tests for the `DEL' handling in `vertico-map' from `init-minibuffer.el'.
;; `vertico-directory-delete-word' unguarded deletes the whole word before
;; point, so a single-word command prompt such as `M-x vterm' lost all of its
;; input on one backspace.  DEL must delete one character and only collapse a
;; path component directly after a "/" in file prompts, where
;; `vertico-directory-up' checks the `file' category.  Word deletion stays on
;; M-DEL, matching the bindings documented by `vertico-directory'.
;;
;; Batch Emacs cannot start a real minibuffer session, so the commands run in a
;; temporary buffer which stands in for the minibuffer: `minibuffer-prompt-end'
;; and `vertico--metadata-get' are stubbed.
;;
;; Run standalone:
;;   emacs -Q --batch -l tests/vertico-directory-test.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'package)

(defconst my/vertico-dir-test-root
  (file-name-directory
   (directory-file-name (file-name-directory load-file-name))))

(setq package-user-dir (or (getenv "EMACS_TEST_ELPA")
                           (expand-file-name "elpa" my/vertico-dir-test-root))
      package-quickstart nil)
(package-initialize)
(add-to-list 'load-path (expand-file-name "lisp" my/vertico-dir-test-root))
(require 'use-package)
(setq use-package-always-defer t)
(require 'vertico)
(require 'vertico-directory)
(require 'init-minibuffer)

(defun my/vertico-dir-test--with-input (text category fn)
  "Call FN in a stand-in minibuffer holding TEXT with completion CATEGORY.
Point is at end of the input, as after typing TEXT."
  (with-temp-buffer
    (insert text)
    (goto-char (point-max))
    (cl-letf (((symbol-function 'minibuffer-prompt-end) (lambda () (point-min)))
              ((symbol-function 'vertico--metadata-get) (lambda (&rest _) category)))
      (funcall fn)
      (buffer-substring-no-properties (point-min) (point-max)))))

(ert-deftest my/vertico-del-binding-keeps-char-deletion ()
  "DEL deletes a single character; word deletion is on M-DEL."
  (should (eq (keymap-lookup vertico-map "DEL")
              #'vertico-directory-delete-char))
  (should (eq (keymap-lookup vertico-map "M-DEL")
              #'vertico-directory-delete-word))
  (should (eq (keymap-lookup vertico-map "RET")
              #'vertico-directory-enter)))

(ert-deftest my/vertico-del-deletes-one-char-in-command-prompt ()
  "One DEL removes one character of a single-word command name."
  (should (equal (my/vertico-dir-test--with-input
                  "vterm" 'command
                  (lambda () (vertico-directory-delete-char 1)))
                 "vter"))
  (should (equal (my/vertico-dir-test--with-input
                  "consult-buffer" 'command
                  (lambda () (vertico-directory-delete-char 1)))
                 "consult-buffe")))

(ert-deftest my/vertico-del-ignores-slash-outside-file-prompts ()
  "A trailing slash outside file prompts is deleted like any character."
  (should (equal (my/vertico-dir-test--with-input
                  "foo/bar/" 'command
                  (lambda () (vertico-directory-delete-char 1)))
                 "foo/bar")))

(ert-deftest my/vertico-del-collapses-directory-in-file-prompt ()
  "In file prompts DEL removes the path component before a trailing slash."
  (should (equal (my/vertico-dir-test--with-input
                  "~/proj/sub/" 'file
                  (lambda () (vertico-directory-delete-char 1)))
                 "~/proj/"))
  (should (equal (my/vertico-dir-test--with-input
                  "~/proj/su" 'file
                  (lambda () (vertico-directory-delete-char 1)))
                 "~/proj/s")))

(provide 'vertico-directory-test)
;;; vertico-directory-test.el ends here
