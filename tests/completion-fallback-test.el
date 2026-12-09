;;; completion-fallback-test.el --- Plain-Corfu Cape fallback tests -*- lexical-binding: t; -*-

;; Focused tests for `my/cape-dabbrev' (the plain, non-Eglot Corfu
;; fallback).  They exercise buffer-size-independent responsiveness:
;; small buffers keep the exact full-buffer dabbrev scan, large buffers
;; are scanned within a labeled window around point, and the labeled
;; `with-restriction' is required because Emacs 31 `dabbrev--try-find'
;; calls `widen' internally.
;;
;; Run standalone, mirroring tests/eglot-corfu-test.el bootstrap:
;;   emacs -Q --batch -l tests/completion-fallback-test.el \
;;         -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'package)

(defconst my/comp-fallback-test-root
  (file-name-directory
   (directory-file-name (file-name-directory load-file-name))))

(setq package-user-dir (or (getenv "EMACS_TEST_ELPA")
                           (expand-file-name "elpa" my/comp-fallback-test-root))
      package-quickstart nil)
(package-initialize)
(add-to-list 'load-path (expand-file-name "lisp" my/comp-fallback-test-root))
(require 'use-package)
(setq use-package-always-defer t)
(require 'init-completion)
(require 'cape)

(defun my/comp-fallback--downcase (cands)
  (mapcar #'downcase cands))

(defun my/comp-fallback--with-buffer (content window limit fn)
  "Insert CONTENT into a temp `emacs-lisp-mode' buffer, append a literal
\"aaa\" prefix at end of buffer with point after it, bind
`my/cape-dabbrev-window'/`my/cape-dabbrev-full-scan-limit' (when non-nil),
and call FN in that buffer."
  (with-temp-buffer
    (insert content)
    (emacs-lisp-mode)
    (goto-char (point-max))
    (insert "aaa")
    (let ((my/cape-dabbrev-window (or window my/cape-dabbrev-window))
          (my/cape-dabbrev-full-scan-limit
           (or limit my/cape-dabbrev-full-scan-limit))
          (cape-dabbrev-buffer-function #'current-buffer))
      (funcall fn))))

(defun my/comp-fallback--my-cands (content window limit)
  (my/comp-fallback--with-buffer
   content window limit
   (lambda () (my/comp-fallback--downcase
               (all-completions "aaa" (nth 2 (my/cape-dabbrev)) nil)))))

(defun my/comp-fallback--stock-cands (content window limit)
  (my/comp-fallback--with-buffer
   content window limit
   (lambda () (my/comp-fallback--downcase
               (all-completions "aaa" (nth 2 (cape-dabbrev)) nil)))))

;;; --- Small-buffer behaviour (full scan preserved) ---

(ert-deftest my/comp-fallback-small-buffer-unchanged ()
  "A short buffer is scanned in full: a distant word is still offered and the
candidate set matches stock `cape-dabbrev' exactly."
  (let* ((content (concat "aaaDISTANTWORD " (make-string 120 ?\s) "aaaNEARWORD "))
         (mine (my/comp-fallback--my-cands content nil nil))   ; default 100 KiB limit
         (stock (my/comp-fallback--stock-cands content nil nil)))
    (should (equal mine stock))
    (should (member "aaadistantword" mine))
    (should (member "aaanearword" mine))))

(ert-deftest my/comp-fallback-input-pending-skips-scan ()
  "With queued input `my/cape-dabbrev' returns nil without touching dabbrev."
  (with-temp-buffer
    (insert "aaaWord")
    (emacs-lisp-mode)
    (goto-char (point-max))
    (cl-letf (((symbol-function 'input-pending-p) (lambda (&rest _) t))
              ((symbol-function 'cape-dabbrev)
               (lambda (&rest _) (ert-fail "dabbrev scanned with queued input"))))
      (should-not (my/cape-dabbrev)))))

;;; --- Large-buffer windowing ---

(ert-deftest my/comp-fallback-window-excludes-far-candidate ()
  "A candidate beyond the window is excluded even though Emacs 31
`dabbrev--try-find' widens internally; the near candidate is kept.  This is
the regression guard for using a labeled `with-restriction'."
  (let* ((content (concat "aaaFARTOKEN " (make-string 300 ?\s) "aaaNEARTOKEN "))
         (mine (my/comp-fallback--my-cands content 40 5))
         (stock (my/comp-fallback--stock-cands content 40 5)))
    ;; Stock (whole buffer) sees both distant and near words.
    (should (member "aaafartoken" stock))
    (should (member "aaaneartoken" stock))
    ;; Windowed `my/cape-dabbrev' keeps only the near word.
    (should (member "aaaneartoken" mine))
    (should-not (member "aaafartoken" mine))
    ;; Everything the window offers is a subset of the full scan.
    (should (seq-every-p (lambda (c) (member c stock)) mine))))

;;; --- Window edge completeness ---

(ert-deftest my/comp-fallback-window-edge-keeps-whole-symbol ()
  "A symbol that straddles the left window boundary is scanned intact and is
offered whole; no truncated fragment appears."
  (let* ((content (concat "aaaFARWORD " (make-string 180 ?\s)
                          "aaaEDGEWORDXYZ " (make-string 190 ?\s)))
         ;; window 200 puts the left boundary inside aaaEDGEWORDXYZ.
         (mine (my/comp-fallback--my-cands content 200 5)))
    (should (member "aaaedgewordxyz" mine))
    (should-not (member "edgewordxyz" mine))
    (should-not (member "dgewordxyz" mine))
    (should-not (member "ewordxyz" mine))))

;;; --- Metadata / boundaries preserved ---

(ert-deftest my/comp-fallback-metadata-and-boundaries ()
  "The windowed table keeps the Capf `:category' and answers metadata and
boundaries without error."
  (let ((content (concat "aaaFARTOKEN " (make-string 300 ?\s) "aaaNEARTOKEN ")))
    (my/comp-fallback--with-buffer
     content 40 5
     (lambda ()
       (let* ((stock (cape-dabbrev))
              (mine (my/cape-dabbrev))
              (stock-table (nth 2 stock))
              (mine-table (nth 2 mine)))
         ;; Extra properties (the Capf plist) are untouched.
         (should (eq (plist-get (nthcdr 3 mine) :category)
                     (plist-get (nthcdr 3 stock) :category)))
         ;; metadata answer is identical to stock.
         (should (equal (completion-metadata-get
                         (completion-metadata "aaa" mine-table nil) 'category)
                        (completion-metadata-get
                         (completion-metadata "aaa" stock-table nil) 'category)))
         ;; boundaries is answered without error through the wrapper.
         (should (consp (completion-boundaries "aaa" mine-table nil ""))))))))

;;; --- Interaction with a user narrowing ---

(ert-deftest my/comp-fallback-respects-user-narrowing ()
  "Windowing inside an already-narrowed buffer stays within the user
narrowing and does not error."
  (with-temp-buffer
    (insert "aaaFARWORD " (make-string 120 ?\s) "aaaNEARWORD ")
    (emacs-lisp-mode)
    (let ((narrow-beg (save-excursion
                        (goto-char (point-min))
                        (search-forward "aaaNEARWORD")
                        (- (point) (length "aaaNEARWORD")))))
      (goto-char (point-max))
      (insert "aaa")
      (save-restriction
        (narrow-to-region narrow-beg (point-max))
        (let ((my/cape-dabbrev-window 100000)
              (my/cape-dabbrev-full-scan-limit 0)  ; force the windowed path
              (cape-dabbrev-buffer-function #'current-buffer))
          (let ((cands (my/comp-fallback--downcase
                        (all-completions "aaa" (nth 2 (my/cape-dabbrev)) nil))))
            (should (member "aaanearword" cands))
            (should-not (member "aaafarword" cands))))))))

(provide 'completion-fallback-test)
;;; completion-fallback-test.el ends here
