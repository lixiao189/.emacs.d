;;; init-eglot-corfu-eglot.el --- Eglot/jsonrpc adapter for async completion -*- lexical-binding: t; -*-

;; Dependency direction: the bridge coordinator requires this module, and this
;; module requires nothing of the bridge.  Loading it installs no advice, no
;; hook and no buffer-local state: `my/ec-eglot-advise' is the explicit step the
;; coordinator takes at load time, so a reload never stacks a second layer.
;;
;; Every Eglot/jsonrpc private symbol the bridge touches is accessed from this
;; file, together with the probe that guards them.  When Eglot or jsonrpc
;; renames one of these, this file plus the Corfu half of `my/ec-abi-p' is the
;; whole audit surface; nothing else in the bridge reaches into Eglot.

(require 'cl-lib)
(require 'subr-x)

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
(declare-function jsonrpc--remove "jsonrpc" (server id &optional deferred-spec))

(defvar eglot--capf-session)
(defvar eglot--recent-changes)
(defvar eglot--docver)
(defvar eglot-advertise-cancellation)

(defvar my/ec-rpc-scope nil
  "When non-nil, a (BUFFER . SERVER) pair that must not make synchronous RPCs.
The coordinator binds this around bridge-owned CAPF and completion-table
calls, so a reentrant synchronous request signals instead of blocking.")

(define-error 'my/ec-abi-error "Eglot/Corfu completion interface mismatch")
(define-error 'my/ec-capability-error "Server does not support completion")

;;; Capability and ABI

(defun my/ec-capable-p ()
  "Return non-nil when the current Eglot server offers completion.
A server without `:completionProvider' legitimately answers with a
nil CAPF, so this must be checked separately from the ABI probe."
  (and (eglot-managed-p) (eglot-server-capable :completionProvider)))

(defun my/ec-eglot-standdown-p ()
  "Non-nil when the server no longer offers `:completionProvider'.
This is a legitimate capability, not an interface mismatch: the buffer
must keep stock Eglot completion and its stock Corfu auto hook."
  (and (eglot-managed-p) (not (eglot-server-capable :completionProvider))))

(defun my/ec-eglot-abi-p ()
  "Return non-nil when the Eglot/jsonrpc interfaces the bridge uses exist."
  (and (boundp 'eglot--capf-session)
       (cl-every #'fboundp '(eglot--request eglot--TextDocumentPositionParams
                            eglot--signal-textDocument/didChange jsonrpc--remove
                            eglot-range-region eglot--pos-to-lsp-position
                            eglot--format-markup eglot--snippet-expansion-fn))))

;;; Private ABI accessors
;;
;; One-line adapters on purpose: they keep every private symbol in this file
;; instead of spreading Eglot internals through the state machine.

(defun my/ec-eglot-docver ()
  "Return the document version Eglot last sent to the server."
  eglot--docver)

(defun my/ec-eglot-position (&optional pos)
  "Convert buffer position POS to an LSP position."
  (eglot--pos-to-lsp-position pos))

(defun my/ec-eglot-position-params ()
  "Return the `TextDocumentPositionParams' for point."
  (eglot--TextDocumentPositionParams))

(defun my/ec-eglot-range-region (range)
  "Return the buffer region of LSP RANGE."
  (eglot-range-region range))

(defun my/ec-eglot-snippet-fn ()
  "Return Eglot's snippet expansion function."
  (eglot--snippet-expansion-fn))

(defun my/ec-eglot-markup (markup &optional mode)
  "Format LSP MARKUP as text, honoring MODE."
  (eglot--format-markup markup mode))

(defun my/ec-eglot-flush-session ()
  "Discard Eglot's cached CAPF session."
  (eglot--capf-session-flush))

;;; Completion candidates
;;
;; The `eglot--lsp-item' text property is the private channel between Eglot's
;; CAPF table and its exit function.  The bridge carries the raw item on the
;; proxy candidate, so both ends of that property live here.

(defun my/ec-proxy (item)
  "Return a candidate string for LSP completion ITEM carrying ITEM itself."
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

(defun my/ec-item (proxy)
  "Return the LSP item PROXY was built from."
  (and (stringp proxy) (> (length proxy) 0)
       (get-text-property 0 'eglot--lsp-item proxy)))

(defun my/ec-merge-item (item resolved)
  "Return ITEM updated with the fields of a `completionItem/resolve' RESOLVED."
  (unless (and (proper-list-p resolved) (stringp (plist-get resolved :label)))
    (error "Invalid completionItem/resolve result"))
  (let ((merged (copy-sequence item)))
    (cl-loop for (key value) on resolved by #'cddr do
             (setq merged (plist-put merged key value)))
    merged))

;;; Change synchronization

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

;;; Requests

(defun my/ec-cancel-id (server id)
  "Forget and cancel request ID on SERVER."
  (when id
    (condition-case nil
        (progn
          (jsonrpc--remove server id)
          (when (and eglot-advertise-cancellation (jsonrpc-running-p server))
            (jsonrpc-notify server '$/cancelRequest (list :id id))))
      (error nil))))

(defun my/ec-eglot-resolve (server item)
  "Resolve completion ITEM synchronously on SERVER.
Only an explicit confirmation may resolve, and it may block."
  (eglot--request server :completionItem/resolve item :immediate t :timeout 2))

;;; Completion snapshot

(defun my/ec-eglot-capf (server beg end items resolved point field)
  "Return Eglot's CAPF answering from an injected completion snapshot.
BEG..END is the edit range, ITEMS the proxy list, RESOLVED the resolve
cache, POINT and FIELD the request point and field text.  SERVER scopes
the synchronous RPC guard.  Returns nil when Eglot declines, for example
for a server without `:completionProvider'."
  (let ((eglot--capf-session (list (cons beg end) items resolved point field))
        (my/ec-rpc-scope (cons (current-buffer) server)))
    (eglot-completion-at-point)))

;;; Advice
;;
;; The functions below are installed by `my/ec-eglot-advise' only.  Keeping the
;; names stable matters: a reload re-adds the same symbol, so Emacs never ends
;; up with two guard layers.

(defun my/ec-guard-rpc (original server method &rest args)
  "Refuse a synchronous RPC from bridge-scoped code, then call ORIGINAL.
A synchronous request there would block the UI on a server round trip,
so the bridge fails closed instead."
  (when (and my/ec-rpc-scope (eq server (cdr my/ec-rpc-scope))
             (eq (current-buffer) (car my/ec-rpc-scope)))
    (signal 'my/ec-abi-error (list method)))
  (apply original server method args))

(defun my/ec-eglot-advise (&optional change-flush)
  "Install the Eglot/jsonrpc advice the bridge needs.
CHANGE-FLUSH is the coordinator's wrapper around
`eglot--signal-textDocument/didChange', passed in so this module keeps no
dependency on the coordinator.  Calling this again is idempotent."
  (advice-add 'eglot--request :around #'my/ec-guard-rpc)
  (advice-add 'jsonrpc-request :around #'my/ec-guard-rpc)
  (when change-flush
    (advice-add 'eglot--signal-textDocument/didChange :around change-flush)))

(provide 'init-eglot-corfu-eglot)
;;; init-eglot-corfu-eglot.el ends here
