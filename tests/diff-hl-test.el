;;; diff-hl-test.el --- Asynchronous diff-hl integration -*- lexical-binding: t; -*-

(require 'ert)
(require 'package)
(require 'seq)

(defconst my/diff-hl-test-root
  (file-name-directory
   (directory-file-name (file-name-directory load-file-name))))
(setq package-user-dir (expand-file-name "elpa" my/diff-hl-test-root)
      package-quickstart nil)
(package-initialize)
(add-to-list 'load-path (expand-file-name "lisp" my/diff-hl-test-root))
(require 'use-package)
(setq use-package-always-defer t)
(require 'init-tools)
(require 'diff-hl)
(require 'diff)

(defun my/diff-hl-test-hunk-lines (buffer)
  (with-current-buffer buffer
    (mapcar (lambda (overlay) (line-number-at-pos (overlay-start overlay)))
            (seq-filter (lambda (overlay) (overlay-get overlay 'diff-hl-hunk))
                        (overlays-in (point-min) (point-max))))))

(defun my/diff-hl-test-overlap (cancel-first)
  (let* ((default-directory (file-name-as-directory (make-temp-file "diff-hl-ert-" t)))
         (create-lockfiles nil)
         (diff-command "sh -c 'sleep 0.25; exec diff \"$@\"' sh")
         (diff-use-labels 'unsupported)
         (my/diff-hl-updating nil)
         (my/diff-hl-pending-buffers nil)
         (sources '("first.c" "second.c"))
         buffers first-process)
    (unwind-protect
        (progn
          (should (zerop (call-process "git" nil nil nil "init" "-q")))
          (with-temp-file "first.c" (insert "int a;\n"))
          (with-temp-file "second.c" (insert "int a;\nint b;\nint c;\n"))
          (should (zerop (apply #'call-process "git" nil nil nil "add" "--" sources)))
          (should (zerop (call-process "git" nil nil nil "-c" "user.name=Test"
                                       "-c" "user.email=test@example.invalid" "-c" "commit.gpgsign=false"
                                       "commit" "-qm" "Initial")))
          (setq buffers (mapcar #'find-file-noselect sources))
          (dolist (buffer buffers)
            (with-current-buffer buffer
              (goto-char (point-max))
              (insert "int added;\n")
              (diff-hl-flydiff-update))
            (unless first-process
              (setq first-process (get-buffer-process " *diff-hl-diff*"))
              (should (process-live-p first-process))))
          (should (eq first-process (get-buffer-process " *diff-hl-diff*")))
          (when cancel-first (delete-process first-process))
          (let ((deadline (+ (float-time) 4)))
            (while (and my/diff-hl-updating (< (float-time) deadline))
              (accept-process-output nil 0.02)))
          (should-not my/diff-hl-updating)
          (should (equal (my/diff-hl-test-hunk-lines (car buffers)) (unless cancel-first '(2))))
          (should (equal (my/diff-hl-test-hunk-lines (cadr buffers)) '(4))))
      (dolist (buffer buffers)
        (with-current-buffer buffer (set-buffer-modified-p nil))
        (kill-buffer buffer))
      (delete-directory default-directory t))))

(ert-deftest my/diff-hl-keeps-overlapping-file-diffs-separate ()
  (my/diff-hl-test-overlap nil))

(ert-deftest my/diff-hl-resumes-queued-refresh-after-cancellation ()
  (my/diff-hl-test-overlap t))

;;; diff-hl-test.el ends here
