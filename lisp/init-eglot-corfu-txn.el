;;; init-eglot-corfu-txn.el --- Confirmed completion edit transactions -*- lexical-binding: t; -*-

;; The bridge coordinator requires this module, which uses the Eglot adapter
;; for position and snippet handling.  The coordinator owns the session state
;; and the change group that wraps each call.
;;
;; The whole "apply the confirmed completion" boundary lives here: LSP
;; position comparison, range validation against the request snapshot, and
;; the ordered write of the main edit plus `additionalTextEdits'.  Validation
;; of every real edit runs before any of them is written, but the field swap
;; that restores the request snapshot happens first, so this function must run
;; inside the caller's `atomic-change-group': a protocol violation then rolls
;; back to the typed input instead of leaving a half-written field behind.
;;
;; Inputs and results are plain values, never the coordinator's state structs:
;; `my/ec-apply-edits' returns the inserted text and the coordinator records it
;; in `my/ec-inserted', which stays its own dynamic contract with `corfu--insert'.

(require 'cl-lib)
(require 'init-eglot-corfu-eglot)

(defun my/ec-pos-<= (a b)
  "Return non-nil when LSP position A is not after B."
  (or (< (plist-get a :line) (plist-get b :line))
      (and (= (plist-get a :line) (plist-get b :line))
           (<= (plist-get a :character) (plist-get b :character)))))

(defun my/ec-pos= (a b)
  "Return non-nil when LSP positions A and B are numerically equal.
JSON decodes `:line' and `:character' in the order the server sent
them, so `equal' on the whole plist is not a position comparison."
  (and (eql (plist-get a :line) (plist-get b :line))
       (eql (plist-get a :character) (plist-get b :character))))

(defun my/ec-range (range)
  "Validate LSP RANGE against the accessible buffer and return (BEG . END)."
  (let ((start (plist-get range :start)) (end (plist-get range :end)))
    (unless (cl-every (lambda (pos) (and (natnump (plist-get pos :line))
                                         (natnump (plist-get pos :character))))
                      (list start end))
      (error "Invalid completion edit position"))
    (pcase-let ((`(,beg . ,fin) (my/ec-eglot-range-region range)))
      (unless (and (<= (point-min) beg fin (point-max))
                   (cl-every (lambda (pair)
                               (let ((actual (my/ec-eglot-position (cdr pair)))
                                     (expected (car pair)))
                                 (and (eql (plist-get actual :line) (plist-get expected :line))
                                      (eql (plist-get actual :character)
                                           (plist-get expected :character)))))
                             (list (cons start beg) (cons end fin))))
        (error "Completion edit outside the accessible document"))
      (list beg fin))))

(defun my/ec-primary-region (range point)
  "Validate primary edit RANGE for a request at POINT and return (BEG . END).
RANGE must be single-line and contain POINT, both in request-snapshot
coordinates.  Protocol violations signal before any buffer change."
  (let ((start (plist-get range :start)) (end (plist-get range :end)))
    (unless (and (equal (plist-get start :line) (plist-get end :line))
                 (my/ec-pos-<= start point) (my/ec-pos-<= point end))
      (error "Completion edit does not cover the request point on one line"))
    (my/ec-range range)))

(defun my/ec-edit-region (edit point)
  "Return the region of primary EDIT, validating every range it carries.
For `InsertReplaceEdit', both `insert' and `replace' must be single-line
and contain POINT, share their start, and insert must be a prefix of
replace."
  (let ((insert (plist-get edit :insert)) (replace (plist-get edit :replace)))
    (if (or insert replace)
        (let ((insert-region (my/ec-primary-region insert point))
              (replace-region (my/ec-primary-region replace point)))
          (unless (and (my/ec-pos= (plist-get insert :start) (plist-get replace :start))
                       (my/ec-pos-<= (plist-get insert :end) (plist-get replace :end)))
            (error "Completion insert range is not a prefix of the replace range"))
          (ignore insert-region)
          replace-region)
      (my/ec-primary-region (plist-get edit :range) point))))

(defun my/ec-apply-edits (beg origin-field origin-point origin-end item proxy)
  "Apply the edits of completion ITEM confirmed on the current field.
BEG is where the field Corfu shows starts and PROXY is its text.  The
request snapshot the server answered is passed as ORIGIN-FIELD,
ORIGIN-POINT and ORIGIN-END, so this function needs no bridge state.

Return the main edit's replacement string, which can be a snippet
template.  Signal on invalid, overlapping, or read-only edits before
applying them.  The caller's change group also rolls back the temporary
field restoration on failure."
  (let* ((edit (plist-get item :textEdit))
         (snippet (and (eql (plist-get item :insertTextFormat) 2)
                       (my/ec-eglot-snippet-fn)))
         (text (if edit (plist-get edit :newText)
                 (if snippet (or (plist-get item :insertText) (plist-get item :label))
                   (substring-no-properties proxy))))
         (extra (plist-get item :additionalTextEdits))
         (destination (make-marker))
         (inserted nil))
    (unless (and (= (point) (+ beg (length proxy)))
                 (equal (buffer-substring-no-properties beg (point))
                        (substring-no-properties proxy)))
      (error "Completion field changed during insertion"))
    ;; Restore the snapshot the server answered in before validating the
    ;; edits it returns; those positions are only meaningful there.
    (delete-region beg (point))
    (insert origin-field)
    (goto-char origin-point)
    (let* ((point-pos (my/ec-eglot-position (point)))
           (main (append (if edit (my/ec-edit-region edit point-pos)
                           (list beg origin-end))
                         (list text t)))
           (edits (cons main (mapcar (lambda (entry)
                                      (append (my/ec-range (plist-get entry :range))
                                              (list (plist-get entry :newText) nil)))
                                     extra)))
           (ordered (sort edits (lambda (a b) (> (car a) (car b)))))
           (previous nil))
      (dolist (entry ordered)
        (pcase-let ((`(,start ,end ,newtext ,_) entry))
          (unless (and (stringp newtext)
                       (or (not previous) (and (< start previous) (<= end previous)))
                       (not (text-property-not-all start end 'read-only nil)))
            (error "Invalid, overlapping or read-only completion edits"))
          (setq previous start)))
      (unwind-protect
          (progn
            (dolist (entry ordered)
              (pcase-let ((`(,start ,end ,newtext ,main-p) entry))
                (goto-char start)
                (delete-region start end)
                (funcall (or (and main-p snippet) #'insert) newtext)
                (when main-p
                  (setq inserted newtext)
                  (set-marker destination (point)))))
            (goto-char destination))
        (set-marker destination nil))
      inserted)))

(provide 'init-eglot-corfu-txn)
;;; init-eglot-corfu-txn.el ends here
