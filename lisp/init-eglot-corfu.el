;;; init-eglot-corfu.el --- Async Eglot completion for Corfu -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'subr-x)
(require 'thingatpt)

;; Loaded by init-completion after both packages are active.  Keep their
;; private interfaces here so an upgrade has a single integration boundary.
(declare-function eglot-managed-p "eglot" ())
(declare-function eglot-current-server "eglot" ())
(declare-function eglot-server-capable "eglot" (&rest features))
(declare-function eglot-completion-at-point "eglot" ())
(declare-function eglot--TextDocumentPositionParams "eglot" ())
(declare-function eglot--signal-textDocument/didChange "eglot" ())
(declare-function eglot--capf-session-flush "eglot" (&optional _))
(declare-function eglot--request "eglot" (server method params &rest args))
(declare-function eglot--format-markup "eglot" (markup &optional mode))
(declare-function eglot--pos-to-lsp-position "eglot" (&optional pos))
(declare-function eglot-range-region "eglot" (range &optional markers))
(declare-function eglot--snippet-expansion-fn "eglot" ())
(declare-function jsonrpc-running-p "jsonrpc" (server))
(declare-function jsonrpc-notify "jsonrpc" (server method params))
(declare-function info-complete-symbol "info" (&optional arg))
(declare-function jsonrpc-async-request "jsonrpc" (server method params &rest args))
(declare-function jsonrpc--remove "jsonrpc" (server id &optional deferred-spec))
(declare-function corfu--in-region "corfu" (&rest args))
(declare-function corfu-auto--post-command "corfu-auto" ())
(declare-function corfu-popupinfo-toggle "corfu-popupinfo" ())
(declare-function corfu--popup-support-p "corfu" ())
(declare-function corfu--match-symbol-p "corfu" (pattern symbol))
(declare-function corfu--capf-wrapper "corfu" (fun &optional prefix))
(declare-function corfu--try-completion "corfu" (str table pred pt))
(declare-function corfu--setup "corfu" (beg end table pred))
(declare-function corfu--exhibit "corfu" ())
(declare-function corfu--replace "corfu" (beg end str))
(declare-function corfu--insert "corfu" (status))
(declare-function corfu-insert "corfu" ())
(declare-function corfu-quit "corfu" ())
(declare-function corfu-complete "corfu" ())
(declare-function corfu-popupinfo--hide "corfu-popupinfo" ())
(declare-function corfu-popupinfo--show "corfu-popupinfo" (candidate))
(declare-function corfu-popupinfo--get-documentation "corfu-popupinfo" (candidate))
(declare-function cape--bounds "cape" (thing))

(defvar eglot--capf-session)
(defvar eglot--recent-changes)
(defvar eglot--docver)
(defvar eglot-advertise-cancellation)
(defvar corfu-mode)
(defvar corfu-map)
(defvar corfu-auto)
(defvar corfu-auto-prefix)
(defvar corfu-auto-commands)
(defvar corfu-auto--timer)
(defvar corfu--candidates)
(defvar corfu--index)
(defvar corfu--preselect)
(defvar corfu--base)
(defvar corfu--change-group)
(defvar corfu-on-exact-match)
(defvar corfu-preview-current)
(defvar corfu-popupinfo--timer)
(defvar corfu-popupinfo--candidate)
(defvar corfu-popupinfo--toggle)
(defvar corfu-popupinfo--function)
(defvar corfu-popupinfo-delay)
(defvar cape-file-directory)
(defvar cape-file-prefix)
(defvar my/eglot-corfu-mode)
(defvar my/ec-menu-map)

(cl-defstruct (my/ec-context (:constructor my/ec-context-create))
  buffer window frame server file generation tick point min max depth
  version beg end field anchor trigger)
(cl-defstruct (my/ec-request (:constructor my/ec-request-create))
  token context kind id status)
(cl-defstruct (my/ec-response (:constructor my/ec-response-create))
  context revision incomplete proxies resolved)
(cl-defstruct (my/ec-view (:constructor my/ec-view-create))
  context token type response table props marker selected)
(cl-defstruct (my/ec-state (:constructor my/ec-state-create))
  server triggers auto-hook manual (generation 0) context timer retry
  command before change intent request ready response refresh view
  armed doc-timer doc-candidate doc-intent doc-request doc-ready confirming)

(defvar-local my/ec-state nil)
(defvar my/ec-owner nil "The state owning the selected completion context.")
(defvar my/ec-quitting nil)
(defvar my/ec-replaying nil)
(defvar my/ec-rpc-scope nil)
(defvar my/ec-prefix-only nil)
(defvar my/ec-confirmation nil)
(defvar my/ec-inserted nil "Text inserted by the current bridge confirmation.")
(defvar my/ec-raw-insert nil "When non-nil, `my/ec-confirm' delegates immediately.")
(defvar-local my/ec-disabled nil)
(defvar-local my/ec-suspended-auto nil)
(defvar-local my/ec-trace-enabled nil)
(defvar-local my/ec-trace nil)
(defvar-local my/ec-trace-index 0)
(defvar-local my/ec-trace-time 0.0)
(defconst my/ec-trace-start (current-time))
(defconst my/ec-quick-suggest-delay 0.01
  "Seconds of quiet before typing starts an initial completion request.")

(define-error 'my/ec-abi-error "Eglot/Corfu completion interface mismatch")
(define-error 'my/ec-capability-error "Server does not support completion")

(defun my/ec-log (state stage &rest counts)
  (when my/ec-trace-enabled
    (unless my/ec-trace (setq my/ec-trace (make-vector 256 nil)))
    (setq my/ec-trace-time (max my/ec-trace-time (float-time (time-since my/ec-trace-start))))
    (aset my/ec-trace (% my/ec-trace-index (length my/ec-trace))
          (cl-list* my/ec-trace-time (my/ec-state-generation state) stage counts))
    (cl-incf my/ec-trace-index)))

(defun my/ec-slot (from to chain)
  "Replace the first FROM in CHAIN with TO and omit duplicate slots."
  (if (not (memq from chain)) chain
    (let ((found nil))
      (remq nil (mapcar (lambda (fn)
                        (if (eq fn from)
                            (unless found (setq found t) to)
                          fn))
                       (remq to chain))))))

(defun my/ec-capture (state)
  (my/ec-context-create
   :buffer (current-buffer) :window (selected-window) :frame (selected-frame)
   :server (my/ec-state-server state) :file buffer-file-name
   :generation (my/ec-state-generation state) :tick (buffer-chars-modified-tick)
   :point (point) :min (point-min) :max (point-max) :depth (recursion-depth)))

(defun my/ec-owned-view (state)
  (when-let* ((view (and state (my/ec-state-view state)))
              (marker (my/ec-view-marker view)))
    (and completion-in-region-mode
         (eq (nth 2 completion-in-region--data) (my/ec-view-table view))
         (eq (nth 1 completion-in-region--data) marker)
         (eq (marker-buffer marker) (my/ec-context-buffer (my/ec-view-context view)))
         view)))

(defun my/ec-selected-p (context)
  (let ((window (my/ec-context-window context))
        (buffer (my/ec-context-buffer context))
        (frame (my/ec-context-frame context)))
    (and (buffer-live-p buffer) (window-live-p window) (frame-live-p frame)
         (eq window (selected-window)) (eq frame (selected-frame))
         (eq (window-buffer window) buffer))))

(defun my/ec-exact-p (state context &optional visible)
  (and context (eq my/ec-owner state) (eq my/ec-state state)
       (eq (my/ec-state-context state) context)
       (my/ec-selected-p context) (eq (current-buffer) (my/ec-context-buffer context))
       (= (my/ec-state-generation state) (my/ec-context-generation context))
       (= (buffer-chars-modified-tick) (my/ec-context-tick context))
       (= (point) (my/ec-context-point context))
       (= (point-min) (my/ec-context-min context)) (= (point-max) (my/ec-context-max context))
       (= (recursion-depth) (my/ec-context-depth context))
       (equal buffer-file-name (my/ec-context-file context))
       (not (or (active-minibuffer-window) buffer-read-only defining-kbd-macro
                executing-kbd-macro (my/ec-state-confirming state)))
       my/eglot-corfu-mode corfu-mode (eq completion-in-region-function #'corfu--in-region)
       (corfu--popup-support-p) (eglot-managed-p)
       (eq (eglot-current-server) (my/ec-context-server context))
       (jsonrpc-running-p (my/ec-context-server context))
       (eglot-server-capable :completionProvider)
       (or (not completion-in-region-mode) (my/ec-owned-view state))
       (or (not visible)
           (and (eq t (frame-visible-p (my/ec-context-frame context)))
                (pos-visible-in-window-p (point) (my/ec-context-window context))))))

(defun my/ec-busy-p (state)
  (or (input-pending-p) (my/ec-state-command state)))

(defun my/ec-capable-p ()
  "Return non-nil when the current Eglot server offers completion.
A server without `:completionProvider' legitimately answers with a
nil CAPF, so this must be checked separately from the ABI probe."
  (and (eglot-managed-p) (eglot-server-capable :completionProvider)))

(defun my/ec-standdown-p ()
  "Non-nil when the bridge must hand completion back to stock.
The buffer is still Eglot-managed and Corfu is enabled, but the server
no longer offers `:completionProvider', e.g. because it was added to
`eglot-ignored-server-capabilities' after the bridge was installed."
  (and my/eglot-corfu-mode corfu-mode (eglot-managed-p)
       (not (eglot-server-capable :completionProvider))))

(defun my/ec-flush-changes ()
  "Send pending changes for this buffer and connection.
Return non-nil when the change is still pending: either edits were
recorded while the notification was being sent, or delivery failed
with an uncertain outcome.  A failed delivery marks the document for
a full resynchronization, so a retry never replays an incremental
edit the server may already have applied."
  (when (and eglot--recent-changes (eglot-managed-p) (eglot-current-server))
    (let* ((buffer (current-buffer))
           (server (eglot-current-server))
           (version eglot--docver)
           (failed nil) (pending nil))
      (condition-case nil
          (eglot--signal-textDocument/didChange)
        (error (setq failed t)))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (when (eq server (eglot-current-server))
            ;; Eglot clears `eglot--recent-changes' only after
            ;; `jsonrpc-notify' returns.  A non-nil value here means
            ;; the server may or may not hold the incremental edit.
            (when (and failed eglot--recent-changes)
              (setq eglot--recent-changes :emacs-messup))
            ;; Eglot cleared the queue, so an edit recorded meanwhile
            ;; would otherwise be lost.
            (when (> eglot--docver version)
              (setq eglot--recent-changes :emacs-messup))
            (setq pending (not (null eglot--recent-changes))))))
      pending)))

(defun my/ec-sync-changes ()
  "Flush pending changes until the server has received all of them.
Return non-nil when the current buffer and its server are in sync."
  (let ((attempt 0) (pending t))
    (while (and pending (< attempt 3))
      (cl-incf attempt)
      (setq pending (my/ec-flush-changes)))
    (not pending)))

(defun my/ec-sync-after-commit ()
  "Synchronize after a committed completion without hiding failures.
Return non-nil when the server received every pending change.  A
failed or exhausted flush keeps its retryable state for the next one."
  (condition-case nil (my/ec-sync-changes) (error nil)))

(defun my/ec-cancel-id (server id)
  (when id
    (condition-case nil
        (progn
          (jsonrpc--remove server id)
          (when (and eglot-advertise-cancellation (jsonrpc-running-p server))
            (jsonrpc-notify server '$/cancelRequest (list :id id))))
      (error nil))))

(defun my/ec-cancel (state slot)
  (let ((request (if (eq slot 'doc) (my/ec-state-doc-request state)
                   (my/ec-state-request state))))
    (if (eq slot 'doc) (setf (my/ec-state-doc-request state) nil)
      (setf (my/ec-state-request state) nil))
    (when-let* ((id (and request (my/ec-request-id request)))
                (server (my/ec-context-server (my/ec-request-context request))))
      (my/ec-log state 'cancel id)
      (run-at-time 0 nil #'my/ec-cancel-id server id))))

(defun my/ec-clear-doc (state)
  (my/ec-cancel state 'doc)
  (when-let* ((timer (my/ec-state-doc-timer state))) (cancel-timer timer))
  (setf (my/ec-state-doc-timer state) nil (my/ec-state-doc-candidate state) nil
        (my/ec-state-doc-intent state) nil (my/ec-state-doc-ready state) nil))

(defun my/ec-close (state)
  (let ((view (my/ec-state-view state)))
    (when (my/ec-owned-view state)
      (when (bound-and-true-p corfu-popupinfo--timer)
        (cancel-timer corfu-popupinfo--timer)
        (setq corfu-popupinfo--timer nil))
      (let ((my/ec-quitting t)) (corfu-quit)))
    (when-let* ((marker (and view (my/ec-view-marker view))))
      (set-marker marker nil))
    (setf (my/ec-state-view state) nil)))

(defun my/ec-reset (state)
  (cl-incf (my/ec-state-generation state))
  (when (eq my/ec-owner state) (setq my/ec-owner nil))
  (my/ec-cancel state 'completion)
  (my/ec-clear-doc state)
  (when-let* ((timer (my/ec-state-timer state))) (cancel-timer timer))
  (setf (my/ec-state-context state) nil (my/ec-state-intent state) nil
        (my/ec-state-timer state) nil (my/ec-state-ready state) nil
        (my/ec-state-response state) nil (my/ec-state-refresh state) nil
        (my/ec-state-armed state) nil)
  (my/ec-close state))

(defun my/ec-reset-buffer ()
  (when my/ec-state (my/ec-reset my/ec-state)))

(defun my/ec-reset-owner ()
  (when-let* ((state my/ec-owner) (context (my/ec-state-context state)))
    (when (buffer-live-p (my/ec-context-buffer context))
      (with-current-buffer (my/ec-context-buffer context) (my/ec-reset state)))))

(defun my/ec-window-change (&optional _)
  (when-let* ((state my/ec-owner) (context (my/ec-state-context state)))
    (unless (my/ec-selected-p context) (my/ec-reset-owner))))

(defun my/ec-global-pre ()
  (my/ec-window-change)
  (when-let* ((state my/ec-owner) (context (my/ec-state-context state)))
    (unless (and (eq (current-buffer) (my/ec-context-buffer context))
                 (my/ec-exact-p state context)
                 (not (memq this-command '(keyboard-quit keyboard-escape-quit
                                           my/keyboard-escape corfu-quit
                                           abort-recursive-edit))))
      (my/ec-reset-owner))))

(defun my/ec-pre ()
  (when-let* ((state my/ec-state))
    (setf (my/ec-state-command state) t (my/ec-state-change state) nil
          (my/ec-state-before state) (my/ec-capture state))))

(defun my/ec-before-change (beg end)
  (when-let* ((state my/ec-state))
    (when (my/ec-state-command state)
      (setf (my/ec-state-change state)
            (if (my/ec-state-change state) 'complex (cons beg end))))))

(defun my/ec-after-change (beg end old)
  (when-let* ((state my/ec-state))
    (when (my/ec-state-command state)
      (let ((change (my/ec-state-change state)))
        (setf (my/ec-state-change state)
              (if (and (consp change) (= (car change) beg) (integerp (cdr change))
                       (= (cdr change) (+ beg old)))
                  (list beg end old)
                'complex))))))

(defun my/ec-schedule (state &optional delay)
  (unless (or (my/ec-state-timer state) (my/ec-state-confirming state))
    (when-let* ((context (my/ec-state-context state)))
      (setf (my/ec-state-timer state) (run-at-time (or delay 0) nil #'my/ec-work state context)))))

(defun my/ec-edit-trigger (state intent)
  "Return the server trigger string inserted by edit INTENT, if any."
  (let ((change (nth 1 (and (consp intent) intent))))
    (when (if (consp change)
              (and (= (nth 1 change) (point)) (> (nth 1 change) (car change)))
            (and (eq change 'complex) (> (point) (nth 2 intent))))
      (my/ec-suffix state (point)))))

(defun my/ec-quick-suggest-p (state intent trigger)
  "Non-nil when INTENT should reset the initial quick-suggest timer.
TRIGGER is the trigger string already derived from INTENT."
  (let ((change (nth 1 (and (consp intent) intent))))
    (and (null trigger) (null (my/ec-state-response state))
         (null (my/ec-owned-view state))
         (consp change) (= (nth 2 change) 0)
         (= (nth 1 change) (point)) (< (nth 0 change) (nth 1 change))
         (memq (char-syntax (or (char-before) ?\s)) '(?w ?_)))))

(defun my/ec-queue (state intent)
  (unless (eq my/ec-owner state) (my/ec-reset-owner))
  (cl-incf (my/ec-state-generation state))
  (my/ec-cancel state 'completion)
  (my/ec-clear-doc state)
  (when-let* ((timer (my/ec-state-timer state))) (cancel-timer timer))
  (let* ((context (my/ec-capture state))
         (trigger (my/ec-edit-trigger state intent))
         (delay (if (my/ec-quick-suggest-p state intent trigger)
                    my/ec-quick-suggest-delay 0)))
    (setf (my/ec-context-trigger context) trigger
          (my/ec-state-context state) context
          (my/ec-state-timer state) nil (my/ec-state-ready state) nil
          (my/ec-state-retry state) nil (my/ec-state-refresh state) nil
          (my/ec-state-intent state) intent (my/ec-state-manual state) (eq intent 'manual))
    (setq my/ec-owner state)
    (my/ec-schedule state delay)))

(defun my/ec-continuous-p (response before change)
  "Check that CHANGE only extends the original field or retracts that extension."
  (when (and response (consp change))
    (let ((origin (my/ec-response-context response))
          (old-point (my/ec-context-point before))
          (beg (nth 0 change)) (end (nth 1 change)) (old (nth 2 change)))
      (and (= (my/ec-context-point origin) (my/ec-context-end origin))
           (>= beg (my/ec-context-end origin))
           (= (+ beg old) old-point) (= end (point))
           (or (= old 0) (= beg end))
           (= (my/ec-context-min before) (point-min))
           (= (+ (my/ec-context-max before) (- end beg old)) (point-max))))))

(defun my/ec-post ()
  (when-let* ((state my/ec-state) (before (my/ec-state-before state)))
    (setf (my/ec-state-command state) nil (my/ec-state-before state) nil)
    (unless (my/ec-state-confirming state)
      (let ((changed (/= (my/ec-context-tick before) (buffer-chars-modified-tick)))
            (ctx (my/ec-state-context state))
            (change (my/ec-state-change state)))
        (cond
         ((my/ec-standdown-p) (my/ec-stand-down))
         ((and ctx (not (my/ec-selected-p ctx))) (my/ec-reset state))
         ;; A manual command can install its context before post-command.
         ((and ctx (eq (my/ec-state-intent state) 'manual) (my/ec-exact-p state ctx))
          (my/ec-schedule state))
         ((and changed corfu-auto (not my/ec-replaying)
               (or (memq this-command '(my/ec-menu-complete c-electric-backspace
                                        python-indent-dedent-line-backspace))
                   (corfu--match-symbol-p corfu-auto-commands this-command))
               (not (or defining-kbd-macro executing-kbd-macro buffer-read-only))
               (eq (window-buffer (selected-window)) (current-buffer))
               (corfu--popup-support-p))
          (unless (my/ec-continuous-p (my/ec-state-response state) before change)
            (setf (my/ec-state-response state) nil))
          (my/ec-queue state (list 'edit change (my/ec-context-point before)
                                   (and ctx (my/ec-context-anchor ctx) (my/ec-context-beg ctx))))
          (my/ec-log state 'command))
         ((and ctx (not (my/ec-exact-p state ctx))) (my/ec-reset state))
         (ctx
          (when (and (my/ec-owned-view state)
                     (memq this-command '(corfu-next corfu-previous corfu-first corfu-last
                                         corfu-scroll-up corfu-scroll-down)))
            (let ((view (my/ec-owned-view state)))
              (setf (my/ec-view-selected view) (my/ec-item (my/ec-candidate)))
              (my/ec-doc-select state view))
            (unless (my/ec-state-refresh state)
              (setf (my/ec-state-refresh state) 'navigate)))
          (setf (my/ec-state-retry state) nil)
          (when (my/ec-work-pending-p state) (my/ec-schedule state))))))))

(defun my/ec-field (context)
  (let* ((bounds (or (bounds-of-thing-at-point 'symbol) (cons (point) (point))))
         (beg (car bounds)) (end (cdr bounds)))
    (setf (my/ec-context-beg context) beg (my/ec-context-end context) end
          (my/ec-context-field context) (buffer-substring-no-properties beg end))))

(defun my/ec-suffix (state position)
  (seq-find (lambda (trigger)
              (let ((start (- position (length trigger))))
                (and (>= start (point-min))
                     (equal trigger (buffer-substring-no-properties start position)))))
            (my/ec-state-triggers state)))

(defun my/ec-reusable-p (response context)
  (let ((origin (my/ec-response-context response)))
    (or (eq origin context)
        (and (= (my/ec-context-tick origin) (my/ec-context-tick context))
             (= (my/ec-context-point origin) (my/ec-context-point context))
             (= (my/ec-context-min origin) (my/ec-context-min context))
             (= (my/ec-context-max origin) (my/ec-context-max context)))
        (and (= (my/ec-context-beg origin) (my/ec-context-beg context))
             (= (my/ec-context-min origin) (my/ec-context-min context))
             (= (my/ec-context-point context) (my/ec-context-end context))
             (equal (my/ec-context-anchor origin) (my/ec-context-anchor context))
             (string-prefix-p (my/ec-context-field origin) (my/ec-context-field context))
             (= (- (my/ec-context-end context) (my/ec-context-end origin))
                (- (my/ec-context-max context) (my/ec-context-max origin)))))))

(defun my/ec-arrived (state request slot outcome value)
  ;; Process filters can dispatch in a temporary buffer.  They only deposit
  ;; the result, and the selected-buffer worker decides whether to display it.
  (let* ((context (my/ec-request-context request))
         (buffer (my/ec-context-buffer context))
         (doc (eq slot 'doc)))
    (when (and (buffer-live-p buffer) (eq my/ec-owner state))
      (with-current-buffer buffer
        (when (and (eq my/ec-state state) (eq context (my/ec-state-context state))
                   (eq request (if doc (my/ec-state-doc-request state)
                                 (my/ec-state-request state))))
          (my/ec-cancel-timeout state request outcome)
          (if doc
              (setf (my/ec-state-doc-request state) nil
                    (my/ec-state-doc-ready state) (list outcome value))
            (setf (my/ec-state-request state) nil
                  (my/ec-state-ready state) (list outcome value)))
          (my/ec-log state 'receive (my/ec-request-id request) slot outcome)
          (my/ec-schedule state))))))

(defun my/ec-cancel-timeout (state request outcome)
  (when (eq outcome 'timeout)
    (my/ec-cancel state (if (eq (my/ec-request-kind request) 'resolve) 'doc 'completion))))

(defun my/ec-abandon (state request slot)
  "Discard REQUEST after a failed post-send guard.
Only clear the slot and the session when both still belong to REQUEST's
context, so a newer reentrant generation is never clobbered."
  (let ((current (if (eq slot 'doc) (my/ec-state-doc-request state)
                   (my/ec-state-request state))))
    (when (eq current request)
      (if (eq slot 'doc) (setf (my/ec-state-doc-request state) nil)
        (setf (my/ec-state-request state) nil))
      (when (and (eq my/ec-owner state)
                 (eq (my/ec-state-context state) (my/ec-request-context request)))
        (my/ec-reset state)))))

(defun my/ec-send (state context kind params)
  (let* ((doc (eq kind 'resolve)) (slot (if doc 'doc 'completion))
         (server (my/ec-context-server context))
         (request (my/ec-request-create :token (make-symbol "request")
                                        :context context :kind kind :status 'sending)))
    (if doc (setf (my/ec-state-doc-request state) request)
      (setf (my/ec-state-request state) request))
    (condition-case nil
        (let ((id (car (jsonrpc-async-request
                        server (if doc :completionItem/resolve :textDocument/completion) params
                        :timeout 2
                        :success-fn (lambda (value) (my/ec-arrived state request slot 'ok value))
                        :error-fn (lambda (value) (my/ec-arrived state request slot 'error value))
                        :timeout-fn (lambda () (my/ec-arrived state request slot 'timeout nil))))))
          (my/ec-log state 'send id kind)
          (if (and (my/ec-exact-p state context)
                   (eq request (if doc (my/ec-state-doc-request state) (my/ec-state-request state))))
              (setf (my/ec-request-id request) id (my/ec-request-status request) 'pending)
            (run-at-time 0 nil #'my/ec-cancel-id server id)
            (my/ec-abandon state request slot)))
      (error (my/ec-arrived state request slot 'error nil)))))

(defun my/ec-start (state context intent)
  (my/ec-field context)
  (cl-block my/ec-start
  (let* ((change (nth 1 (and (consp intent) intent)))
         (trigger (my/ec-context-trigger context))
         (anchor (my/ec-suffix state (my/ec-context-beg context)))
         (response (my/ec-state-response state))
         (manual (eq intent 'manual))
         (member-delete (and anchor (consp change) (= (car change) (cadr change))
                             (eql (point) (nth 3 intent)))))
    (setf (my/ec-context-anchor context) anchor)
    (unless (my/ec-capable-p)
      (my/ec-stand-down)
      (cl-return-from my/ec-start nil))
    (unless (and (not trigger) response (my/ec-reusable-p response context)
                 (or (not manual)
                     (= (my/ec-context-tick (my/ec-response-context response))
                        (my/ec-context-tick context))))
      (setf (my/ec-state-response state) nil)
      (setq response nil))
    (cond
     ((and response (not (my/ec-response-incomplete response))
           (or (my/ec-response-proxies response) (eq (my/ec-response-context response) context)))
      (setf (my/ec-state-intent state) nil (my/ec-state-refresh state) intent))
     ((or manual trigger
          (and (consp change) (or (> (point) (my/ec-context-beg context))
                                  member-delete (and anchor response))))
      (let ((kind (cond (trigger 2) ((and response (not manual)) 3) (t 1))))
        (my/ec-log state 'didChange eglot--docver)
        ;; Never let a completion reference text the server has not received.
        (if (not (my/ec-sync-changes))
            (my/ec-retry state)
          (when (and (my/ec-exact-p state context t) (not (my/ec-busy-p state)))
            (setf (my/ec-context-version context) eglot--docver
                  (my/ec-state-intent state) nil (my/ec-state-refresh state) intent)
            (my/ec-send state context kind
                        (append (eglot--TextDocumentPositionParams)
                                (list :context (if trigger
                                                   (list :triggerKind kind :triggerCharacter trigger)
                                                 (list :triggerKind kind)))))))))
     (t (my/ec-reset state))))))

(defun my/ec-proxy (item)
  (let ((label (and (proper-list-p item) (plist-get item :label)))
        (text (and (proper-list-p item) (plist-get item :insertText))))
    (when (stringp label)
      (let ((proxy (if (or (eql (plist-get item :insertTextFormat) 2)
                           (plist-get item :textEdit) (not (stringp text)) (string-empty-p text))
                       (string-trim-left label) text)))
        (unless (string-empty-p proxy)
          (setq proxy (copy-sequence proxy))
          (put-text-property 0 1 'eglot--lsp-item item proxy)
          proxy)))))

(defun my/ec-shape (state context)
  "Normalize one bounded slice of the raw completion response."
  (pcase-let ((`(,outcome ,raw . ,progress) (my/ec-state-ready state)))
    (let* ((items (if (vectorp raw) raw (and (proper-list-p raw) (plist-get raw :items))))
           (incomplete (and (proper-list-p raw) (eq (plist-get raw :isIncomplete) t)))
           (valid (and (eq outcome 'ok)
                       (or (null raw) (vectorp raw)
                           (and (proper-list-p raw) (plist-member raw :items)
                                (or (null items) (vectorp items))))))
           (index (or (car progress) 0)) (proxies (cadr progress))
           (limit (min (+ index 128) (if (and valid items) (length items) 0)))
           (deadline (+ (float-time) 0.001)))
      (while (and (< index limit) (< (float-time) deadline))
        (when-let* ((proxy (my/ec-proxy (aref items index)))) (push proxy proxies))
        (cl-incf index))
      (when (my/ec-exact-p state context t)
        (if (and valid items (< index (length items)))
            (progn
            (setf (my/ec-state-ready state) (list outcome raw index proxies))
            (my/ec-log state 'shape-slice index))
          (setf (my/ec-state-ready state) nil
                (my/ec-state-response state)
                (if (not valid) (my/ec-state-response state)
                  (my/ec-response-create
                            :context context :revision (make-symbol "revision")
                            :incomplete incomplete :proxies (nreverse proxies)
                            :resolved (make-hash-table :test #'eq)))
                (my/ec-state-refresh state) t)
          (my/ec-log state 'shape index))))))

(defun my/ec-shape-ready (state context)
  ;; Small slices check for input between batches.  A turn can consume a
  ;; few inexpensive slices before yielding, avoiding one wakeup per 128
  ;; items on the NS event loop.
  (my/ec-log state 'shape-start)
  (let ((remaining 8) (deadline (+ (float-time) 0.004)))
    (while (and (> remaining 0) (< (float-time) deadline)
                (my/ec-state-ready state) (not (my/ec-busy-p state))
                (my/ec-exact-p state context t))
      (cl-decf remaining)
      (my/ec-shape state context))))

(defun my/ec-guard-rpc (original server method &rest args)
  (when (and my/ec-rpc-scope (eq server (cdr my/ec-rpc-scope))
             (eq (current-buffer) (car my/ec-rpc-scope)))
    (signal 'my/ec-abi-error (list method)))
  (apply original server method args))

(defun my/ec-item (proxy)
  (and (stringp proxy) (> (length proxy) 0)
       (get-text-property 0 'eglot--lsp-item proxy)))

(defun my/ec-candidate ()
  (and (>= corfu--index 0) (nth corfu--index corfu--candidates)))

(defun my/ec-doc-content (response original property proxy)
  (let* ((item (my/ec-item proxy))
         (cache (my/ec-response-resolved response))
         (resolve (and (plist-get item :data)
                       (eglot-server-capable :completionProvider :resolveProvider))))
    (cond
     ((or (not resolve) (gethash item cache)) (funcall original proxy))
     ((when-let* ((markup (plist-get item property))
                 (text (eglot--format-markup markup (and (eq property :detail) major-mode))))
        (if (eq property :detail) text
          (with-current-buffer (get-buffer-create " *eglot doc*")
            (erase-buffer) (insert text) (current-buffer))))))))

(defun my/ec-build-capf (state context response)
  (let* ((origin (my/ec-response-context response))
         (server (my/ec-context-server context))
         (eglot--capf-session (list (cons (my/ec-context-beg origin) (my/ec-context-end origin))
                                   (my/ec-response-proxies response) (my/ec-response-resolved response)
                                   (my/ec-context-point origin) (my/ec-context-field origin)))
         (my/ec-rpc-scope (cons (current-buffer) server))
         (capf (eglot-completion-at-point))
         (table (nth 2 capf))
         (props (nthcdr 3 capf)))
    ;; Eglot returns nil when the server lacks `:completionProvider'.
    ;; With the capability still advertised, a nil CAPF is an interface
    ;; mismatch and must fail closed, not silently keep the bridge.
    (cond
     ((null capf)
      (signal (if (my/ec-capable-p) 'my/ec-abi-error 'my/ec-capability-error)
              (list 'null-capf)))
     ((not (and (functionp table) (integer-or-marker-p (car capf))
                (integer-or-marker-p (cadr capf)) (= (car capf) (my/ec-context-beg context))
                (= (cadr capf) (my/ec-context-end context))
                (my/ec-reusable-p response context)))
      (signal 'my/ec-abi-error '(cache-bounds)))
     (t
      (setq props (plist-put props :exclusive 'no))
      (when (or (my/ec-context-anchor context) (my/ec-context-trigger context))
        (setq props (plist-put props :company-prefix-length t)))
      (dolist (pair '((:company-doc-buffer . :documentation) (:company-docsig . :detail)))
        (let ((original (plist-get props (car pair))) (property (cdr pair)))
          (setq props (plist-put props (car pair)
                                 (lambda (proxy)
                                   (let ((my/ec-rpc-scope (cons (current-buffer) server)))
                                     (my/ec-doc-content response original property proxy)))))))
      (let ((exit (plist-get props :exit-function)))
        (setq props (plist-put props :exit-function
                               (lambda (proxy status)
                                 (my/ec-exit state context response exit proxy status)))))
      (append (list (car capf) (cadr capf)
                    (lambda (string pred action)
                      (let ((my/ec-rpc-scope (cons (current-buffer) server)))
                        (funcall table string pred action))))
              props)))))

(defun my/ec-capf ()
  "Read the current LSP snapshot without requesting completions."
  (when-let* ((state my/ec-state) (context (my/ec-state-context state))
              (response (my/ec-state-response state)))
    (when (and (my/ec-context-field context) (my/ec-exact-p state context)
               (my/ec-reusable-p response context))
      (my/ec-build-capf state context response))))

(defun my/ec-cape-file-bounds ()
  "Return the bounds of the filename field Cape would complete, or nil.
Follows `cape.el' exactly: the optional `cape-file-prefix' match wins,
otherwise the whole `filename' field is used."
  (let* ((prefix (and cape-file-prefix
                      (looking-back (concat (regexp-opt (ensure-list cape-file-prefix) t)
                                            "[^ \n\t]*")
                                    (pos-bol))
                      (match-end 1)))
         (bounds (if prefix (cons prefix (point)) (bounds-of-thing-at-point 'filename))))
    (and bounds (car bounds) (cdr bounds) bounds)))

(defun my/ec-cape-file-target ()
  "Return the filename Cape would complete, or nil when it has no bounds."
  (when-let* ((bounds (my/ec-cape-file-bounds)))
    (buffer-substring-no-properties (car bounds) (cdr bounds))))

(defun my/ec-cape-file-left-target ()
  "Return the cursor-left prefix Corfu exposes to Cape's file table.
Corfu asks `completion-boundaries' for `beg..point' independently of
the whole field, so the TRAMP guard must inspect this substring too."
  (when-let* ((bounds (my/ec-cape-file-bounds))
              (left (buffer-substring-no-properties
                     (car bounds) (min (point) (cdr bounds)))))
    (unless (string-empty-p left) left)))

(defun my/ec-cape-file-unescape (target)
  "Return TARGET after the Comint unescaping Cape applies to it.
`cape-file' passes `read-file-name-internal' through
`completion-table-with-quoting' with `comint-unquote-function', so a
shell-escaped remote prefix (for example /ssh\\:host:/tmp) reaches
the file table unescaped.  The guard must inspect that same string."
  (unless (boundp 'comint-unquote-function)
    (require 'comint nil t))
  (if (and (boundp 'comint-unquote-function)
           (functionp comint-unquote-function))
      (condition-case nil
          (or (funcall comint-unquote-function target) target)
        (error target))
    target))

(defun my/ec-cape-file-remote-p (target)
  "Non-nil when TARGET could name a remote file in any spelling.
Checks the raw text, environment substitution, the Comint-unescaped
form Cape actually uses, and both expanded spellings against the
effective `default-directory'."
  (when (and (stringp target) (not (string-empty-p target)))
    (let ((raw (substitute-in-file-name target))
          (unescaped (my/ec-cape-file-unescape target)))
      (or (file-remote-p raw)
          (file-remote-p unescaped)
          (file-remote-p (substitute-in-file-name unescaped))
          (file-remote-p (expand-file-name raw default-directory))
          (file-remote-p (expand-file-name unescaped default-directory))))))

(defun my/ec-cape-file-local-p ()
  "Non-nil when automatic `cape-file' would only touch local paths.
Both the whole field and the cursor-left prefix are checked, because
Corfu queries `completion-boundaries' for `beg..point' separately."
  (and (not (file-remote-p default-directory))
       (not (my/ec-cape-file-remote-p (my/ec-cape-file-target)))
       (not (my/ec-cape-file-remote-p (my/ec-cape-file-left-target)))))

(defun my/ec-fallback (manual)
  (let ((completion-at-point-functions
         (remq #'my/ec-capf (remq #'eglot-completion-at-point completion-at-point-functions))))
    (run-hook-wrapped
     'completion-at-point-functions
     (lambda (fn)
       (cond
        ((memq fn '(my/ec-capf eglot-completion-at-point)) nil)
        (manual (corfu--capf-wrapper fn))
        ((memq fn '(my/cape-dabbrev cape-keyword)) (corfu--capf-wrapper fn corfu-auto-prefix))
        ((and (eq fn 'cape-file) (not (file-remote-p default-directory)))
         (let* ((dir cape-file-directory)
                (default-directory (cond ((functionp dir) (funcall dir))
                                         ((stringp dir) dir) (t default-directory)))
                (cape-file-directory nil))
           (when (my/ec-cape-file-local-p)
             (corfu--capf-wrapper fn corfu-auto-prefix)))))))))

(defun my/ec-item-key (item)
  (mapcar (lambda (key) (plist-get item key)) '(:label :kind :detail :insertText :textEdit :data)))

(defun my/ec-restore-index (state selected)
  (when selected
    (let* ((candidates (alist-get 'corfu--candidates state))
           (identity (cl-position selected candidates :key #'my/ec-item :test #'eq)))
      (or identity
          (let* ((key (my/ec-item-key selected))
                 (matches (cl-loop for c in candidates for i from 0
                                   when (equal key (my/ec-item-key (my/ec-item c))) collect i)))
            (and (not (cdr matches)) (car matches)))))))

(defun my/ec-armed-show (candidate)
  (when candidate
    (let ((corfu-popupinfo-delay nil))
      (corfu-popupinfo--show candidate))))

(defun my/ec-info-hide ()
  (when (featurep 'corfu-popupinfo)
    (when corfu-popupinfo--timer (cancel-timer corfu-popupinfo--timer))
    (setq corfu-popupinfo--timer nil corfu-popupinfo--candidate nil)
    (corfu-popupinfo--hide)))

(defun my/ec-doc-deferred (state context view candidate)
  (when (and (my/ec-selected-p context) (eq my/ec-owner state))
    (with-current-buffer (my/ec-context-buffer context)
      (when (and (eq my/ec-state state) (eq (my/ec-state-context state) context)
                 (my/ec-state-armed state) (eq view (my/ec-owned-view state))
                 (eq candidate (my/ec-state-doc-candidate state)))
        (setf (my/ec-state-doc-timer state) nil
              (my/ec-state-doc-intent state) (list view candidate))
        (my/ec-schedule state)))))

(defun my/ec-document (state context)
  (let* ((ready (my/ec-state-doc-ready state))
         (intent (my/ec-state-doc-intent state))
         (view (my/ec-owned-view state))
         (candidate (my/ec-candidate))
         (item (my/ec-item candidate)))
    ;; Always consume the queued intent.  Leaving a stale one behind would
    ;; re-arm a zero-delay timer on every worker turn.
    (when intent (setf (my/ec-state-doc-intent state) nil))
    (when ready (setf (my/ec-state-doc-ready state) nil))
    (cond
     ((null candidate)
      ;; The prompt line carries no selection.  A resolve reply can arrive
      ;; after an extension moved `corfu--index' to -1; drop its candidate,
      ;; pending timer/request and popup instead of keeping stale state.
      (my/ec-clear-doc state)
      (my/ec-info-hide))
     ((and view (my/ec-state-armed state)
           (eq context (my/ec-view-context view)))
      (cond
       ((and ready (eq candidate (my/ec-state-doc-candidate state)))
        (when (and (eq (car ready) 'ok) (proper-list-p (cadr ready))
                   (stringp (plist-get (cadr ready) :label)))
          (puthash item (my/ec-merge-item item (cadr ready))
                   (my/ec-response-resolved (my/ec-view-response view)))
          (setq corfu-popupinfo--candidate nil)
          (my/ec-armed-show candidate)))
       ((and (eq view (car intent)) (eq candidate (cadr intent)))
        (setq corfu-popupinfo--function #'corfu-popupinfo--get-documentation
              corfu-popupinfo--toggle t)
        (my/ec-armed-show candidate)
        (when (and (plist-get item :data) (not (my/ec-state-doc-request state))
                   (eglot-server-capable :completionProvider :resolveProvider)
                   (not (gethash item (my/ec-response-resolved (my/ec-view-response view))))
                   (my/ec-exact-p state context t) (not (my/ec-busy-p state))
                   (eq view (my/ec-owned-view state)) (eq candidate (my/ec-candidate)))
          (my/ec-log state 'resolve)
          (my/ec-send state context 'resolve item)))
       ;; The selection changed without a tracked navigation command, e.g.
       ;; via a Corfu extension.  Refresh once for the current candidate.
       ;; This also discards an in-flight resolve that completed for a
       ;; candidate the user has already left behind, instead of leaving the
       ;; document stuck on the stale item.
       ((not (eq candidate (my/ec-state-doc-candidate state)))
        (my/ec-doc-select state view)))))))

(defun my/ec-doc-select (state view &optional immediate)
  (when (and (featurep 'corfu-popupinfo) (my/ec-state-armed state))
    (let ((candidate (my/ec-candidate)) (context (my/ec-state-context state)))
      (when (or immediate (not (eq candidate (my/ec-state-doc-candidate state))))
        (my/ec-clear-doc state)
        (my/ec-info-hide)
        (setf (my/ec-state-doc-candidate state) candidate)
        (when candidate
          (if immediate
              (my/ec-doc-deferred state context view candidate)
            (setf (my/ec-state-doc-timer state)
                  (run-at-time (or (cdr-safe corfu-popupinfo-delay) 0.5) nil
                               #'my/ec-doc-deferred state context view candidate))))))))

(defun my/ec-toggle-doc ()
  (interactive)
  (let* ((state my/ec-state) (view (my/ec-handoff state)))
    (when view
      (if (eq (my/ec-view-type view) :fallback)
          (call-interactively #'corfu-popupinfo-toggle)
        (setf (my/ec-state-armed state) (not (my/ec-state-armed state)))
        (if (my/ec-state-armed state)
            (my/ec-doc-select state view t)
          (my/ec-clear-doc state)
          (setq corfu-popupinfo--toggle nil)
          (my/ec-info-hide))))))

(defun my/ec-exhibit (view)
  (let ((corfu-on-exact-match nil) (corfu-preview-current nil)
        (corfu-popupinfo-delay (if (eq (my/ec-view-type view) :lsp) nil
                                (bound-and-true-p corfu-popupinfo-delay))))
    (corfu--exhibit)))

(defun my/ec-field-valid-p ()
  (when-let* ((state my/ec-state) (view (my/ec-owned-view state)))
    (my/ec-exact-p state (my/ec-view-context view))))

(defun my/ec-publish (state context response result &optional no-draw)
  (pcase-let* ((`(,_ ,beg ,end ,table :corfu--state ,computed . ,props) result)
               (old (my/ec-owned-view state))
               (type (if response :lsp :fallback))
               (swap (and old (eq type (my/ec-view-type old))
                          (= beg (car completion-in-region--data))))
               (pred (plist-get props :predicate))
               (view (my/ec-view-create :context context :token (make-symbol "view")
                                        :type type :response response :table table :props props))
               (completion-in-region-mode-predicate #'my/ec-field-valid-p)
               (completion-extra-properties (cons :corfu--state (cons computed props))))
    (when-let* ((selected (and response old (my/ec-view-selected old)))
                (index (my/ec-restore-index computed selected)))
      (setf (alist-get 'corfu--index computed) index
            (my/ec-view-selected view) (my/ec-item (nth index (alist-get 'corfu--candidates computed)))))
    (my/ec-clear-doc state)
    (when (and old (eq (my/ec-view-type old) :lsp)) (my/ec-info-hide))
    (if swap
        (let ((marker (my/ec-view-marker old)))
          (set-marker marker end)
          (setq completion-in-region--data (list beg marker table pred props))
          (setq completion-in-region-mode--predicate completion-in-region-mode-predicate)
          (dolist (entry computed) (set (car entry) (cdr entry))))
      (my/ec-close state)
      (corfu--setup beg end table pred))
    (when (and completion-in-region-mode (eq table (nth 2 completion-in-region--data)))
      (setf (my/ec-view-marker view) (nth 1 completion-in-region--data))
      (if (not (and (eq my/ec-state state) (eq my/ec-owner state)
                    (eq context (my/ec-state-context state))))
          (let ((my/ec-quitting t))
            (corfu-quit)
            (set-marker (my/ec-view-marker view) nil))
        (setf (my/ec-state-view state) view
              (alist-get 'completion-in-region-mode minor-mode-overriding-map-alist) my/ec-menu-map)
        (my/ec-log state (if swap 'swap 'setup) (alist-get 'corfu--total computed))
        (when (and (not no-draw) (my/ec-exact-p state context t) (not (my/ec-busy-p state)))
          (my/ec-exhibit view)
          (when (and (eq view (my/ec-owned-view state)) (my/ec-exact-p state context t))
            (when response (my/ec-doc-select state view))
            (my/ec-log state 'exhibit)))
        view))))

(defun my/ec-compute (original input table pred)
  ;; Orderless matches the whole input.  For a completion requested in the
  ;; middle of a symbol, match the prefix while keeping the full edit field.
  (let ((pt (cdr input)) (field (car input)))
    (if (and my/ec-prefix-only (< pt (length field)))
        (let ((computed (funcall original (cons (substring field 0 pt) pt) table pred)))
          (setf (alist-get 'corfu--input computed) input)
          computed)
      (funcall original input table pred))))

(defun my/ec-display (state context manual &optional handoff)
  (let ((view (my/ec-owned-view state)))
    (if (and (not handoff) view (eq (my/ec-view-type view) :lsp)
             (eq context (my/ec-view-context view))
             (eq (my/ec-state-response state) (my/ec-view-response view)))
        (progn
          (my/ec-exhibit view)
          (when (eq view (my/ec-owned-view state)) (my/ec-doc-select state view))
          t)
      (my/ec-compute-view state context manual handoff))))

(defun my/ec-compute-view (state context manual handoff)
  (let* ((response (my/ec-state-response state)) (non-essential t)
         (my/ec-rpc-scope (cons (current-buffer) (my/ec-context-server context)))
         (_ (my/ec-log state 'compute))
         (result (while-no-input
                   (cons t (when response
                             (let ((my/ec-prefix-only t))
                               (corfu--capf-wrapper #'my/ec-capf)))))))
    (when (and (consp result) (my/ec-exact-p state context t)
               (not (or (input-pending-p) (and (not handoff) (my/ec-state-command state)))))
      (let* ((lsp (cdr result))
             (pending (or (my/ec-state-request state) (my/ec-state-ready state)
                          (my/ec-state-intent state)))
             (result (if (or lsp pending handoff) result
                       (while-no-input (cons t (my/ec-fallback manual))))))
        (when (and (consp result) (my/ec-exact-p state context t) (not (input-pending-p)))
          (pcase (cdr result)
            (`(,fn ,_beg ,_end ,table :corfu--state ,computed . ,props)
             (pcase-let ((`(,str . ,pt) (alist-get 'corfu--input computed)))
               (if (or manual handoff (my/ec-owned-view state)
                       (not (equal (alist-get 'corfu--candidates computed) (list str)))
                       (consp (corfu--try-completion str table (plist-get props :predicate) pt)))
                   (my/ec-publish state context (and (eq fn #'my/ec-capf) response) (cdr result) handoff)
                 (my/ec-close state))))
            (_ (my/ec-close state)
               (when (and manual (not pending) (not handoff)) (message "No completion matches"))))
          t)))))

(defun my/ec-work-pending-p (state)
  (or (my/ec-state-intent state) (my/ec-state-ready state) (my/ec-state-refresh state)
      (my/ec-state-doc-ready state) (my/ec-state-doc-intent state)))

(defun my/ec-retry (state)
  (unless (or (my/ec-state-retry state) (my/ec-state-command state))
    (setf (my/ec-state-retry state) t)
    (my/ec-schedule state 0.005)))

(defun my/ec-work (state context)
  ;; A capability removed after install must restore stock completion
  ;; rather than leaving a half-installed bridge behind.
  (when (my/ec-standdown-p) (my/ec-stand-down))
  (when (and (eq my/ec-owner state) (eq context (my/ec-state-context state)))
    (setf (my/ec-state-timer state) nil)
    (cond
     ((not (my/ec-selected-p context)) (my/ec-reset-owner))
     ((not (eq (current-buffer) (my/ec-context-buffer context))) (my/ec-retry state))
     ((my/ec-busy-p state) (my/ec-retry state))
     ((not (my/ec-exact-p state context)) (my/ec-reset state))
     (t
      (condition-case err
          (progn
            (when (my/ec-state-intent state) (redisplay) (my/ec-log state 'redisplay))
            (cond
             ((my/ec-busy-p state) (my/ec-retry state))
             ((not (my/ec-exact-p state context t)) (my/ec-reset state))
             (t
              (let ((my/ec-rpc-scope (cons (current-buffer) (my/ec-context-server context)))
                    (interrupted nil))
                (when-let* ((intent (my/ec-state-intent state)))
                  (my/ec-start state context intent))
                (when (and (my/ec-exact-p state context t) (not (my/ec-busy-p state)))
                  (when (my/ec-state-ready state) (my/ec-shape-ready state context))
                  (when-let* ((refresh (my/ec-state-refresh state)))
                    (unless (my/ec-busy-p state)
                      (setq interrupted
                            (not (if (eq refresh 'navigate)
                                     (progn
                                       (when-let* ((view (my/ec-owned-view state)))
                                         (my/ec-exhibit view)
                                         (when (eq (my/ec-view-type view) :lsp)
                                           (my/ec-doc-select state view)))
                                       t)
                                   (my/ec-display state context (my/ec-state-manual state)))))
                      (when (and (not interrupted) (my/ec-exact-p state context))
                        (setf (my/ec-state-refresh state) nil))))
                  (when (and (or (my/ec-state-doc-ready state) (my/ec-state-doc-intent state))
                             (my/ec-exact-p state context t) (not (my/ec-busy-p state)))
                    (my/ec-document state context)))
                (when (and (my/ec-exact-p state context) (my/ec-work-pending-p state))
                  (if (or interrupted (my/ec-busy-p state))
                      (my/ec-retry state)
                    (my/ec-schedule state)))))))
        (my/ec-abi-error (my/ec-disable err))
        (my/ec-capability-error (my/ec-stand-down))
        (error (my/ec-log state 'error (car err)) (my/ec-reset state)))))))

(defun my/ec-merge-item (item resolved)
  (unless (and (proper-list-p resolved) (stringp (plist-get resolved :label)))
    (error "Invalid completionItem/resolve result"))
  (let ((merged (copy-sequence item)))
    (cl-loop for (key value) on resolved by #'cddr do
             (setq merged (plist-put merged key value)))
    merged))

(defun my/ec-range (range)
  (let ((start (plist-get range :start)) (end (plist-get range :end)))
    (unless (cl-every (lambda (pos) (and (natnump (plist-get pos :line))
                                         (natnump (plist-get pos :character))))
                      (list start end))
      (error "Invalid completion edit position"))
    (pcase-let ((`(,beg . ,fin) (eglot-range-region range)))
      (unless (and (<= (point-min) beg fin (point-max))
                   (cl-every (lambda (pair)
                               (let ((actual (eglot--pos-to-lsp-position (cdr pair)))
                                     (expected (car pair)))
                                 (and (eql (plist-get actual :line) (plist-get expected :line))
                                      (eql (plist-get actual :character) (plist-get expected :character)))))
                             (list (cons start beg) (cons end fin))))
        (error "Completion edit outside the accessible document"))
      (list beg fin))))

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

(defun my/ec-edits (context response item proxy)
  "Apply the main and additional edits using the response's coordinates."
  (let* ((origin (my/ec-response-context response))
         (beg (my/ec-context-beg context))
         (edit (plist-get item :textEdit))
         (snippet (and (eql (plist-get item :insertTextFormat) 2)
                       (eglot--snippet-expansion-fn)))
         (text (if edit (plist-get edit :newText)
                 (if snippet (or (plist-get item :insertText) (plist-get item :label))
                   (substring-no-properties proxy))))
         (extra (plist-get item :additionalTextEdits))
         (destination (make-marker)))
    (unless (and (= (point) (+ beg (length proxy)))
                 (equal (buffer-substring-no-properties beg (point)) (substring-no-properties proxy)))
      (error "Completion field changed during insertion"))
    (delete-region beg (point))
    (insert (my/ec-context-field origin))
    (goto-char (my/ec-context-point origin))
    (let* ((point-pos (eglot--pos-to-lsp-position (point)))
           (main (append (if edit (my/ec-edit-region edit point-pos)
                           (list beg (my/ec-context-end origin)))
                         (list text t)))
           (edits (cons main (mapcar (lambda (entry)
                                      (append (my/ec-range (plist-get entry :range))
                                              (list (plist-get entry :newText) nil))) extra)))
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
                  (setq my/ec-inserted newtext)
                  (set-marker destination (point)))))
            (goto-char destination))
        (set-marker destination nil)))))

(defun my/ec-exit (state context response original proxy status)
  (when (memq status '(finished exact))
    (pcase-let ((`(,owner ,view ,candidate ,resolved) my/ec-confirmation))
      ;; Corfu tears down its popup before calling the saved exit function.
      (unless (and (eq state owner) view (eq response (my/ec-view-response view))
                   (eq context (my/ec-view-context view)) (equal proxy candidate))
        (error "Completion was not explicitly confirmed"))
      (let ((item (or (my/ec-item proxy) (my/ec-item candidate))))
        (unless (eq item (my/ec-item candidate)) (error "Completion selection changed"))
        (if (or (plist-get resolved :textEdit) (plist-get resolved :additionalTextEdits))
            (progn (eglot--capf-session-flush) (my/ec-edits context response resolved proxy))
          (funcall original candidate status))))))

(defun my/ec-suppress-flush (original &rest args)
  ;; The native Eglot exit function flushes at its end.  Commit the change
  ;; group first so a failed exit cannot publish the temporary proxy text.
  (unless (and my/ec-confirmation (eq (car my/ec-confirmation) my/ec-state))
    (apply original args)))

(defun my/ec-handoff (state)
  (when-let* ((view (my/ec-owned-view state)) (context (my/ec-state-context state)))
    (if (and (eq context (my/ec-view-context view)) (my/ec-exact-p state context t)) view
      (when (and (my/ec-exact-p state context t) (not (input-pending-p)))
        (my/ec-field context)
        (setf (my/ec-context-anchor context) (my/ec-suffix state (my/ec-context-beg context)))
        (let ((response (my/ec-state-response state)))
          (if (and response (my/ec-reusable-p response context)
                   (not (my/ec-suffix state (point))))
              (condition-case err
                  (progn (my/ec-display state context t t) (my/ec-owned-view state))
                (my/ec-abi-error (my/ec-disable err) nil)
                (my/ec-capability-error (my/ec-stand-down) nil)
                (error (my/ec-log state 'error (car err)) (my/ec-reset state) nil))
            (my/ec-close state)))))))

(defun my/ec-confirm (original status)
  (let* ((state my/ec-state) (view (my/ec-owned-view state)))
    (if (not (and view (eq (my/ec-view-type view) :lsp)))
        (funcall original status)
      (when-let* ((view (my/ec-handoff state)) (candidate (my/ec-candidate))
                  (item (my/ec-item candidate)))
        (let* ((context (my/ec-view-context view))
               (response (my/ec-view-response view))
               (cache (my/ec-response-resolved response))
               (server (my/ec-context-server context))
               (position (point))
               (committed nil))
          (setq my/ec-inserted nil)
          (my/ec-log state 'confirm)
          (my/ec-cancel state 'completion)
          (my/ec-clear-doc state)
          (setf (my/ec-state-confirming state) t)
          (unwind-protect
              (condition-case err
                  (let* ((resolved
                          (or (gethash item cache)
                              (if (and (plist-get item :data)
                                       (eglot-server-capable :completionProvider :resolveProvider))
                                  (my/ec-merge-item
                                   item (eglot--request server :completionItem/resolve item
                                                        :immediate t :timeout 2))
                                item)))
                         (my/ec-confirmation (list state view candidate resolved))
                         (my/ec-quitting t))
                    (setf (my/ec-state-confirming state) nil)
                    (unless (and (my/ec-exact-p state context t) (eq view (my/ec-owned-view state))
                                 (eq candidate (my/ec-candidate)))
                      (error "Completion context changed"))
                    (puthash item resolved cache)
                    ;; Record the text this confirmation inserts for callers
                    ;; that need `corfu--insert's return value.
                    (setq my/ec-inserted
                          (or (plist-get resolved :insertText)
                              (plist-get (plist-get resolved :textEdit) :newText)
                              (substring-no-properties candidate)))
                    ;; Corfu's group began when the menu opened.  Finish it
                    ;; before the transaction so undo leaves typed input intact.
                    (accept-change-group corfu--change-group)
                    (setq corfu--change-group nil)
                    (undo-boundary)
                    (atomic-change-group (funcall original 'finished))
                    (undo-boundary)
                    (setq committed t)
                    (prog1 my/ec-inserted
                      (let ((my/ec-confirmation nil))
                        (unless (my/ec-sync-after-commit)
                          (message "Completion applied; document sync pending retry")))))
                ((error quit)
                 (when (and (eq (current-buffer) (my/ec-context-buffer context))
                            (<= (point-min) (my/ec-context-beg context) position (point-max))
                            (equal (buffer-substring-no-properties
                                    (my/ec-context-beg context)
                                    (min (point-max) (my/ec-context-end context)))
                                   (my/ec-context-field context)))
                   (goto-char position))
                 (unless committed (setq my/ec-inserted nil))
                 (cond
                  ;; Edits were committed; report the sync failure truthfully
                  ;; and keep the pending changes retryable.
                  (committed
                   (unless (eq (car err) 'quit)
                     (message "Completion applied, but the server did not receive the change: %s"
                              (error-message-string err)))
                   nil)
                  ((eq (car err) 'quit) (signal 'quit nil))
                  (t (message "Completion could not be applied. Trigger completion again")
                     nil))))
            (setf (my/ec-state-confirming state) nil)
            (when (eq (my/ec-state-context state) context) (my/ec-reset state))))))))

(defun my/ec-replay-key ()
  (let* ((keys (this-command-keys-vector))
         (binding (and (= (length keys) 1) (key-binding keys t)))
         (my/ec-replaying t)
         (completion-at-point-functions (remq #'my/ec-capf completion-at-point-functions)))
    (when (and (commandp binding) (not (memq binding '(my/ec-menu-insert my/ec-menu-complete))))
      (call-interactively binding))))

(defun my/ec-menu-insert ()
  (interactive)
  (let ((view (my/ec-handoff my/ec-state)))
    (cond ((not view) (my/ec-replay-key))
          ((my/ec-candidate) (corfu-insert))
          (t (my/ec-reset my/ec-state)))))

(defun my/ec-menu-complete ()
  (interactive)
  (if current-prefix-arg
      ;; Honor the native `complete-symbol' prefix semantics (Info index).
      (let ((state my/ec-state))
        (when state (my/ec-reset state))
        (call-interactively #'complete-symbol))
    (let ((view (my/ec-handoff my/ec-state)))
      (cond
       ((not view) (my/ec-replay-key))
       ((eq (my/ec-view-type view) :fallback) (corfu-complete))
       ((my/ec-candidate) (corfu-insert))
       (t
        (pcase-let* ((`(,beg ,end ,table ,pred . ,_) completion-in-region--data)
                     (str (buffer-substring-no-properties beg end)) (pt (- (point) beg)))
          (pcase (corfu--try-completion str table pred pt)
            ('t (when (and (not (cdr corfu--candidates)) (car corfu--candidates))
                  (setq corfu--index 0) (corfu-insert)))
            (`(,newstr . ,newpt)
             (unless (and (equal str newstr) (= pt newpt))
               (corfu--replace beg end newstr)
               (goto-char (+ beg newpt)))))))))))

(defun my/ec-menu-request ()
  "Explicitly request completion at point while a popup is active."
  (interactive)
  (completion-at-point))

(defvar my/ec-menu-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map corfu-map)
    (dolist (key '("TAB" "<tab>" "RET" "<return>")) (keymap-set map key #'my/ec-menu-insert))
    (dolist (key '("M-TAB" "C-M-i")) (keymap-set map key #'my/ec-menu-complete))
    (keymap-set map "M-<escape>" #'my/ec-menu-request)
    (keymap-set map "<remap> <completion-at-point>" #'my/ec-menu-complete)
    (keymap-set map "M-d" #'my/ec-toggle-doc)
    map))

(defun my/ec-native-capfs ()
  (my/ec-slot #'my/ec-capf #'eglot-completion-at-point completion-at-point-functions))

(defun my/ec-candidate-index (string)
  "Return the index of the single Corfu candidate spelled STRING.
Candidate text is compared with `corfu--base' prepended, honouring the
buffer-local `completion-ignore-case' the completion UI uses."
  (when (and (stringp string) (not (string-empty-p string)))
    (let ((fold (if completion-ignore-case #'string-equal #'string=))
          (matches nil))
      (cl-loop for candidate in corfu--candidates for index from 0
               when (funcall fold (concat corfu--base (substring-no-properties candidate))
                             string)
               do (push index matches))
      (and (= 1 (length matches)) (car matches)))))

(defun my/ec-complete-target ()
  "Return the candidate index `corfu-complete' should confirm, or nil.
A selected candidate is used as-is.  On the unselected prompt line only
a sole candidate may be confirmed through the bridge; a shared prefix
of several candidates (Widget / WidgetExtra) must stay an expansion."
  (if (>= corfu--index 0)
      corfu--index
    (when (and (= 1 (length corfu--candidates)) (consp completion-in-region--data))
      (pcase-let* ((`(,beg ,_end ,table ,pred . ,_) completion-in-region--data)
                   (str (buffer-substring-no-properties beg (point)))
                   (pt (- (point) beg)))
        (when (and (stringp str) table)
          (pcase (corfu--try-completion str table pred (max 0 pt))
            ('t (my/ec-candidate-index str))
            (`(,newstr . ,_) (my/ec-candidate-index newstr))))))))

(defun my/ec-complete (original)
  "Route bridge-owned `corfu-complete' to the bridge confirmation entry.
Returns the inserted string on success, or nil when the confirmation
failed and rolled back.  A menu without a selected candidate confirms
a sole candidate through the bridge, so stock `corfu-expand' never
finishes it without explicit confirmation.  Ambiguous prefixes and
stock popups delegate unchanged."
  ;; Never leak the text of a previous confirmation: an invalidated menu
  ;; that inserts nothing must return nil, not a stale `my/ec-inserted'.
  (let ((my/ec-inserted nil))
    (let ((view (my/ec-owned-view my/ec-state)))
      (cond
       ((or my/ec-raw-insert (not (and view (eq (my/ec-view-type view) :lsp))))
        (funcall original))
       (t
        (let ((index (my/ec-complete-target)))
          (if (not index) (funcall original)
            (setq corfu--index index)
            (or (corfu--insert 'finished) my/ec-inserted))))))))

(defun my/ec-manual (original &rest args)
  (cond
   (my/ec-replaying nil)
   ((not (and my/ec-state my/eglot-corfu-mode)) (apply original args))
   ((or (not (corfu--popup-support-p)) defining-kbd-macro executing-kbd-macro
        (not (eq completion-in-region-function #'corfu--in-region))
        (not (my/ec-capable-p)))
    ;; A capability removed at runtime also restores the stock auto hook.
    (when (my/ec-standdown-p) (my/ec-stand-down))
    (let ((completion-at-point-functions (my/ec-native-capfs))) (apply original args)))
   (t
    (barf-if-buffer-read-only)
    (unless (and (eq my/ec-owner my/ec-state)
                 (my/ec-exact-p my/ec-state (my/ec-state-context my/ec-state))
                 (my/ec-state-response my/ec-state))
      (my/ec-reset my/ec-state))
    (when (or (not completion-in-region-mode) (my/ec-owned-view my/ec-state))
      (my/ec-queue my/ec-state 'manual)
      t))))

(defun my/ec-corfu-post (original &rest args)
  (unless (my/ec-owned-view my/ec-owner) (apply original args)))

(defun my/ec-corfu-pre (original &rest args)
  (let* ((state my/ec-state) (view (my/ec-owned-view state)))
    (if (not view) (apply original args)
      (when (and (memq this-command '(corfu-next corfu-previous corfu-first corfu-last
                                      corfu-scroll-up corfu-scroll-down))
                 (not (my/ec-handoff state)))
        (setq this-command #'ignore)))))

(defun my/ec-region-mode (original &rest args)
  (let* ((state my/ec-owner) (view (my/ec-owned-view state)))
    (prog1 (apply original args)
      (when (and view (not my/ec-quitting) (not (my/ec-owned-view state)))
        (my/ec-reset-owner)))))

(defun my/ec-popupinfo-toggle (original &rest args)
  (if (eq :lsp (when-let* ((view (my/ec-owned-view my/ec-state))) (my/ec-view-type view)))
      (my/ec-toggle-doc)
    (apply original args)))

(defun my/ec-disable (err)
  (unless my/ec-disabled
    (setq my/ec-disabled t)
    (message "Async Eglot completion disabled for this buffer (%s)" (error-message-string err)))
  (my/eglot-corfu-mode -1))

(defun my/ec-abi-p ()
  (and (boundp 'eglot--capf-session) (boundp 'corfu--index)
       (cl-every #'fboundp '(eglot--request eglot--TextDocumentPositionParams
                            eglot--signal-textDocument/didChange jsonrpc--remove
                            corfu--popup-support-p corfu--capf-wrapper corfu--setup
                            corfu--exhibit corfu--compute corfu--prepare corfu--post-command corfu--insert))))

(defun my/ec-suspend-auto ()
  (let ((installed (memq 'corfu-auto--post-command post-command-hook)))
    (remove-hook 'post-command-hook #'corfu-auto--post-command t)
    (when (and (boundp 'corfu-auto--timer)
               (timerp corfu-auto--timer)
               (eq (current-buffer) (nth 1 (car (timer--args corfu-auto--timer)))))
      (cancel-timer corfu-auto--timer))
    installed))

(defun my/ec-install ()
  (let* ((server (eglot-current-server))
         (triggers (plist-get (eglot-server-capable :completionProvider) :triggerCharacters))
         (state (my/ec-state-create
                 :server server :auto-hook (or (my/ec-suspend-auto) my/ec-suspended-auto)
                 :triggers (sort (seq-filter (lambda (item) (and (stringp item) (not (string-empty-p item))))
                                             (append triggers nil))
                                 (lambda (a b) (> (length a) (length b)))))))
    (setq my/ec-state state my/ec-suspended-auto nil)
    (setq-local completion-at-point-functions
                (my/ec-slot #'eglot-completion-at-point #'my/ec-capf completion-at-point-functions))
    (add-hook 'pre-command-hook #'my/ec-pre -90 t)
    (add-hook 'post-command-hook #'my/ec-post 95 t)
    (add-hook 'before-change-functions #'my/ec-before-change -90 t)
    (add-hook 'after-change-functions #'my/ec-after-change -90 t)
    (add-hook 'kill-buffer-hook #'my/ec-uninstall nil t)
    (add-hook 'change-major-mode-hook #'my/ec-uninstall nil t)
    (add-hook 'before-revert-hook #'my/ec-reset-buffer nil t)
    (add-hook 'after-set-visited-file-name-hook #'my/ec-reset-buffer nil t)))

(defun my/ec-uninstall ()
  (when-let* ((state my/ec-state))
    (my/ec-reset state)
    (setq my/ec-state nil)
    (dolist (entry '((pre-command-hook . my/ec-pre) (post-command-hook . my/ec-post)
                     (before-change-functions . my/ec-before-change) (after-change-functions . my/ec-after-change)
                     (kill-buffer-hook . my/ec-uninstall) (change-major-mode-hook . my/ec-uninstall)
                     (before-revert-hook . my/ec-reset-buffer)
                     (after-set-visited-file-name-hook . my/ec-reset-buffer)))
      (remove-hook (car entry) (cdr entry) t))
    (setq-local completion-at-point-functions
                (if (eglot-managed-p) (my/ec-native-capfs)
                  (remq #'my/ec-capf completion-at-point-functions)))
    (when (and corfu-mode (my/ec-state-auto-hook state))
      (setq my/ec-suspended-auto t)
      (unless (eglot-managed-p) (my/ec-release-auto)))))

(defun my/ec-release-auto ()
  "Restore stock auto completion after the buffer stops using the bridge."
  (when my/ec-suspended-auto
    (when corfu-mode (add-hook 'post-command-hook #'corfu-auto--post-command 10 t))
    (setq my/ec-suspended-auto nil)))

(defun my/ec-stand-down ()
  "Keep stock completion for a server that offers no `:completionProvider'.
This is a legitimate capability, not an ABI failure, so the buffer must
retain `eglot-completion-at-point' and its stock Corfu auto hook."
  (when-let* ((state my/ec-state))
    (my/ec-reset state)
    (setq my/ec-state nil)
    ;; Remember whether installing the bridge suspended stock auto, so
    ;; `my/ec-release-auto' can put it back.
    (when (my/ec-state-auto-hook state)
      (setq my/ec-suspended-auto t))
    (dolist (entry '((pre-command-hook . my/ec-pre) (post-command-hook . my/ec-post)
                     (before-change-functions . my/ec-before-change)
                     (after-change-functions . my/ec-after-change)
                     (kill-buffer-hook . my/ec-uninstall) (change-major-mode-hook . my/ec-uninstall)
                     (before-revert-hook . my/ec-reset-buffer)
                     (after-set-visited-file-name-hook . my/ec-reset-buffer)))
      (remove-hook (car entry) (cdr entry) t)))
  (setq-local completion-at-point-functions (my/ec-native-capfs))
  (my/ec-release-auto))

(define-minor-mode my/eglot-corfu-mode
  "Use asynchronous Eglot completion in the current Corfu buffer."
  :init-value nil :interactive nil
  (cond
   ((not (and my/eglot-corfu-mode corfu-mode (eglot-managed-p)
              (eq completion-in-region-function #'corfu--in-region)))
    (setq my/eglot-corfu-mode nil)
    (my/ec-uninstall))
   ;; A server without completion support is valid: leave stock completion
   ;; in place instead of disabling it as an ABI mismatch.
   ((not (my/ec-capable-p)) (my/ec-stand-down))
   ((or my/ec-disabled (not (my/ec-abi-p)))
    (when (my/ec-suspend-auto) (setq my/ec-suspended-auto t))
    (my/ec-disable '(my/ec-abi-error missing-interface)))
   ((not my/ec-state) (my/ec-install))
   ((not (eq (eglot-current-server) (my/ec-state-server my/ec-state)))
    (my/ec-uninstall)
    (my/ec-install))))

;; These entry points delegate immediately outside the scoped CAPF or the
;; active bridge.  Keeping them together also makes the private ABI auditable.
(advice-add 'eglot--request :around #'my/ec-guard-rpc)
(advice-add 'jsonrpc-request :around #'my/ec-guard-rpc)
(advice-add 'eglot--signal-textDocument/didChange :around #'my/ec-suppress-flush)
(advice-add 'completion-at-point :around #'my/ec-manual)
(advice-add 'completion-in-region-mode :around #'my/ec-region-mode)
(advice-add 'corfu--compute :around #'my/ec-compute)
(advice-add 'corfu--post-command :around #'my/ec-corfu-post)
(advice-add 'corfu--prepare :around #'my/ec-corfu-pre)
(advice-add 'corfu--insert :around #'my/ec-confirm)
(advice-add 'corfu-complete :around #'my/ec-complete)
(with-eval-after-load 'corfu-popupinfo
  (advice-add 'corfu-popupinfo--toggle :around #'my/ec-popupinfo-toggle))
(add-hook 'pre-command-hook #'my/ec-global-pre -99)
(add-hook 'window-selection-change-functions #'my/ec-window-change)
(add-hook 'window-buffer-change-functions #'my/ec-window-change)
(add-hook 'minibuffer-setup-hook #'my/ec-reset-owner)

(provide 'init-eglot-corfu)
;;; init-eglot-corfu.el ends here
