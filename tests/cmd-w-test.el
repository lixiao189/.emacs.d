;;; cmd-w-test.el --- Tests for Cmd+W tab, split and buffer closing -*- lexical-binding: t; -*-

(require 'ert)
(require 'package)

(defconst my/cmd-w-test-root
  (file-name-directory
   (directory-file-name (file-name-directory load-file-name))))

(setq package-user-dir (expand-file-name "elpa" my/cmd-w-test-root)
      package-quickstart nil)
(package-initialize)
(add-to-list 'load-path (expand-file-name "lisp" my/cmd-w-test-root))
(require 'use-package)
(setq use-package-always-defer t)
(require 'init-editor)

;;; Helpers

(defun my/cmd-w-test-tab-count ()
  "Return the number of tabs on the selected frame."
  (length (funcall tab-bar-tabs-function nil)))

(defun my/cmd-w-test-reset ()
  "Restore the batch window and tab state."
  (tab-bar-mode -1)
  (set-frame-parameter nil 'tabs nil)
  (set-frame-parameter nil 'tab-bar-lines 0)
  (delete-other-windows)
  (switch-to-buffer "*scratch*"))

(defmacro my/cmd-w-test-with-tabs (&rest body)
  "Run BODY with a visible tab bar and reset window state afterwards."
  `(unwind-protect
       (progn
         (set-frame-parameter nil 'tab-bar-lines 1)
         (tab-bar-mode 1)
         (switch-to-buffer "*scratch*")
         ,@body)
     (my/cmd-w-test-reset)))

;;; Tests

(ert-deftest my/cmd-w-closes-tab-with-single-split ()
  "Cmd+W closes a tab holding one split and keeps its buffer alive."
  (my/cmd-w-test-with-tabs
   (let ((target (get-buffer-create "*cmd-w-tab*")))
     (tab-new)
     (set-window-buffer (selected-window) target)
     (should (= (my/cmd-w-test-tab-count) 2))
     (should (eq (window-deletable-p (selected-window)) 'tab))
     (my/close-split-buffer-or-frame)
     (should (= (my/cmd-w-test-tab-count) 1))
     (should (buffer-live-p target))
     (kill-buffer target))))

(ert-deftest my/cmd-w-closes-split-before-tab ()
  "Cmd+W closes the split first and leaves the tab and buffer alone."
  (my/cmd-w-test-with-tabs
   (let ((target (get-buffer-create "*cmd-w-split*")))
     (tab-new)
     (select-window (split-window-right))
     (set-window-buffer (selected-window) target)
     (should (eq (window-deletable-p (selected-window)) t))
     (my/close-split-buffer-or-frame)
     (should (= (length (window-list)) 1))
     (should (= (my/cmd-w-test-tab-count) 2))
     (should (buffer-live-p target))
     (kill-buffer target))))

(ert-deftest my/cmd-w-closes-tab-holding-dired ()
  "Cmd+W closes a tab holding Dired instead of killing the Dired buffer."
  (my/cmd-w-test-with-tabs
   (let* ((dir (make-temp-file "cmd-w-dired-" t))
          (target (find-file-noselect dir)))
     (unwind-protect
         (progn
           (tab-new)
           (set-window-buffer (selected-window) target)
           (should (eq (window-deletable-p (selected-window)) 'tab))
           (my/close-split-buffer-or-frame)
           (should (= (my/cmd-w-test-tab-count) 1))
           (should (buffer-live-p target)))
       (when (buffer-live-p target) (kill-buffer target))
       (delete-directory dir t)))))

(ert-deftest my/cmd-w-keeps-internal-buffers ()
  "Cmd+W never kills log buffers and never closes the last frame."
  (my/cmd-w-test-with-tabs
   (let ((target (get-buffer-create "*Messages*")))
     (tab-new)
     (set-window-buffer (selected-window) target)
     (should (eq (window-deletable-p (selected-window)) 'tab))
     (my/close-split-buffer-or-frame)
     (should (= (my/cmd-w-test-tab-count) 1))
     (should (buffer-live-p target)))
   (switch-to-buffer "*scratch*")
   (set-window-buffer (selected-window) (get-buffer-create "*eldoc*"))
   (should-not (my/closable-buffer-p (window-buffer (selected-window))))
   (should (= (length (frame-list)) 1))))

(ert-deftest my/cmd-w-kills-dired-in-single-window ()
  "Cmd+W kills a Dired buffer when it is the only window."
  (unwind-protect
      (let* ((dir (make-temp-file "cmd-w-dired-solo-" t))
             (target (find-file-noselect dir)))
        (unwind-protect
            (progn
              (delete-other-windows)
              (set-window-buffer (selected-window) target)
              (should-not (window-deletable-p (selected-window)))
              (my/close-split-buffer-or-frame)
              (should-not (buffer-live-p target))
              (should (= (length (window-list)) 1)))
          (delete-directory dir t)))
    (my/cmd-w-test-reset)))

(provide 'cmd-w-test)
;;; cmd-w-test.el ends here
