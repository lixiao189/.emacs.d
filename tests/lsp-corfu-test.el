;;; lsp-corfu-test.el --- LSP Mode + native Corfu integration tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Integration tests for the production LSP Mode + native Corfu setup.
;;
;; Every test opens a real C++ file through the configuration entry point:
;; the buffer is visited with `find-file-noselect', so whatever the
;; `c++-mode'/`c++-ts-mode' hooks in `lisp/init-dev.el' do is what starts the
;; workspace.  Tests never call `lsp' themselves.  A mock stdio server is
;; launched by replacing the clangd executable of the production clangd
;; client, so the production client, its arguments and its server-id stay
;; untouched.  Tests that need a real language server use clangd directly.
;;
;; Run from the repository root:
;;
;;   emacs -Q --batch -l tests/lsp-corfu-test.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'json)
(require 'package)
(require 'subr-x)

(defconst my/lsp-test-root
  (file-name-directory
   (directory-file-name
    (file-name-directory (or load-file-name buffer-file-name)))))

;; The repository also contains freshly generated .elc files; always test the
;; sources that are being edited.
(setq load-prefer-newer t)

;; The lsp packages are byte-compiled for plist deserialization, which
;; `lsp-protocol' fixes at compile time from this environment variable.  The
;; production value comes from `early-init.el'; this harness never loads that
;; file, so it must repeat the setting before `lsp-mode' and its clients load.
(setenv "LSP_USE_PLISTS" "true")

(setq package-user-dir (or (getenv "EMACS_TEST_ELPA")
                           (expand-file-name "elpa" my/lsp-test-root))
      package-quickstart nil)
(package-initialize)
(add-to-list 'load-path (expand-file-name "lisp" my/lsp-test-root))
(add-to-list 'treesit-extra-load-path
             (expand-file-name "tree-sitter" my/lsp-test-root))
(require 'use-package)
(setq use-package-always-defer t)
(require 'init-completion)
(require 'init-dev)
(require 'corfu)
(require 'corfu-auto)
(require 'corfu-popupinfo)
(require 'cape)
(require 'yasnippet)
(require 'cc-mode)
(require 'c-ts-mode)
(require 'lsp-mode)
(require 'lsp-clangd)
(require 'lsp-completion)
(require 'lsp-diagnostics)

;;; Log helpers

(defvar my/lsp-test-directory nil)
(defvar my/lsp-test-log nil)
(defvar my/lsp-test-draws 0)
(defvar my/lsp-test-sync-requests nil
  "Completion requests issued through the blocking `lsp-request' API.")
(defvar my/lsp-test-timeout 30)

(defun my/lsp-test--entries (&optional method)
  "Return log entries, optionally only those for METHOD."
  (when (and my/lsp-test-log (file-exists-p my/lsp-test-log))
    (with-temp-buffer
      (insert-file-contents my/lsp-test-log)
      (cl-loop until (eobp)
               for line = (buffer-substring-no-properties
                           (line-beginning-position) (line-end-position))
               for entry = (ignore-errors
                             (json-parse-string line :object-type 'plist))
               do (forward-line 1)
               when (and entry (not (plist-member entry :reply))
                         (or (not method) (equal method (plist-get entry :method))))
               collect entry))))

(defun my/lsp-test-replies ()
  "Return reply records logged by the mock server."
  (when (and my/lsp-test-log (file-exists-p my/lsp-test-log))
    (with-temp-buffer
      (insert-file-contents my/lsp-test-log)
      (cl-loop until (eobp)
               for line = (buffer-substring-no-properties
                           (line-beginning-position) (line-end-position))
               for entry = (ignore-errors
                             (json-parse-string line :object-type 'plist))
               do (forward-line 1)
               when (and entry (plist-member entry :reply)) collect entry))))

(defun my/lsp-test-completions ()
  (or (my/lsp-test--entries "textDocument/completion") '()))

(defun my/lsp-test-resolves ()
  (or (my/lsp-test--entries "completionItem/resolve") '()))

(defun my/lsp-test-didchanges ()
  (or (my/lsp-test--entries "textDocument/didChange") '()))

(defun my/lsp-test-completion-replied-p ()
  "Non-nil when the mock has replied to at least one completion request."
  (let ((ids (mapcar (lambda (entry) (plist-get entry :id))
                     (my/lsp-test-completions)))
        (replies (mapcar (lambda (entry) (plist-get entry :reply))
                         (my/lsp-test-replies))))
    (seq-some (lambda (id) (memq id replies)) ids)))

(defun my/lsp-test-kinds ()
  (mapcar (lambda (entry)
            (plist-get (plist-get (plist-get entry :params) :context)
                       :triggerKind))
          (my/lsp-test-completions)))

(defun my/lsp-test-trigger-characters ()
  (mapcar (lambda (entry)
            (plist-get (plist-get (plist-get entry :params) :context)
                       :triggerCharacter))
          (my/lsp-test-completions)))

;;; Wait / command helpers

(defun my/lsp-test-wait (predicate &optional seconds label)
  "Wait for PREDICATE, failing after SECONDS."
  (let ((deadline (+ (float-time) (or seconds 5))))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.01))
    (unless (funcall predicate)
      (ert-fail (list 'timeout (or label predicate)
                      (list :completions (my/lsp-test-kinds)
                            :candidates (and (boundp 'corfu--candidates)
                                             (mapcar #'substring-no-properties
                                                     corfu--candidates))
                            :draws my/lsp-test-draws
                            :sync my/lsp-test-sync-requests))))
    t))

(defun my/lsp-test-command (command &optional event)
  "Run COMMAND with EVENT and the real pre/post command hooks."
  (let ((this-command command)
        (last-command-event event)
        (start (float-time)))
    (run-hooks 'pre-command-hook)
    (call-interactively command)
    (run-hooks 'post-command-hook)
    (* 1000 (- (float-time) start))))

(defun my/lsp-test-type (char)
  "Insert CHAR as a real `self-insert-command' and return its duration in ms."
  (my/lsp-test-command #'self-insert-command char))

(defun my/lsp-test-popup-p ()
  (and completion-in-region-mode (> my/lsp-test-draws 0) (consp corfu--candidates)))

(defun my/lsp-test-labels ()
  (mapcar #'substring-no-properties corfu--candidates))

(defun my/lsp-test-eob-goto (needle)
  (goto-char (point-min))
  (search-forward needle)
  (goto-char (match-end 0)))

;;; Workspace harness

(defun my/lsp-test--shim (directory options)
  "Write a clangd shim into DIRECTORY that runs the mock server.
OPTIONS is a plist of mock server switches."
  (let* ((shim (expand-file-name "clangd" directory))
         (mock (expand-file-name "tests/mock-completion-lsp.py"
                                 my/lsp-test-root))
         (args (append (list "--log" my/lsp-test-log)
                       (cl-loop for (key option) on
                                '(:scenario "--scenario"
                                  :delay "--delay"
                                  :plan "--plan"
                                  :resolve "--resolve"
                                  :resolve-delay "--resolve-delay"
                                  :count "--count"
                                  :triggers "--triggers"
                                  :encoding "--encoding")
                                by #'cddr
                                when (plist-member options key)
                                append (list option
                                             (format "%s" (plist-get options key))))
                       (when (plist-get options :honor-cancel)
                         (list "--honor-cancel"))
                       (when (plist-get options :sync-kind)
                         (list "--sync-kind"
                               (format "%s" (plist-get options :sync-kind)))))))
    (write-region
     (concat "#!/bin/sh\nexec " (shell-quote-argument (or (executable-find "python3")
                                                          "python3"))
             " " (shell-quote-argument mock) " "
             (mapconcat #'shell-quote-argument args " ") "\n")
     nil shim nil 'quiet)
    (set-file-modes shim #o755)
    shim))

(defun my/lsp-test--kill-buffers ()
  (dolist (buffer (buffer-list))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (when (and buffer-file-name my/lsp-test-directory
                   (string-prefix-p my/lsp-test-directory buffer-file-name))
          (set-buffer-modified-p nil)
          (ignore-errors (kill-buffer buffer)))))))

(defun my/lsp-test--cleanup ()
  "Stop the workspace of the current test and remove its buffers.
Wait for the server process to be reaped before killing its buffers so
that a late process sentinel never runs against a deleted buffer."
  (let ((processes (mapcar #'lsp--workspace-proc (lsp-workspaces)))
        (deadline (+ (float-time) 5)))
    (when (lsp-workspaces)
      (ignore-errors (lsp-workspace-shutdown (car (lsp-workspaces)))))
    (while (and (or (lsp-workspaces)
                    (seq-some #'process-live-p processes))
                (< (float-time) deadline))
      (accept-process-output nil 0.05))
    ;; Let LSP Mode's own sentinel observe the exit while the buffers are
    ;; still alive; forcing the process here makes the sentinel run later,
    ;; after the buffers are gone.
    (dotimes (_ 10) (accept-process-output nil 0.02)))
  (my/lsp-test--kill-buffers)
  (setq lsp--session nil
        lsp-completion--cache nil
        lsp-completion--last-result nil))

(cl-defmacro my/lsp-test-with-workspace ((source &rest options) &rest body)
  "Run BODY in a temporary C++ project with a production-configured workspace.
SOURCE is written to main.cpp.  OPTIONS:
  :server      `mock' (default) or `clangd' for the real server
  :scenario    mock completion scenario
  :delay       mock completion delay"
  (declare (indent 1) (debug ((form &rest form) body)))
  `(let* ((my/lsp-test-directory (file-name-as-directory
                                  (make-temp-file "lsp-corfu-" t)))
          (my/lsp-test-log (expand-file-name "wire.jsonl" my/lsp-test-directory))
          (my/lsp-test-draws 0)
          (my/lsp-test-sync-requests nil)
          (file (expand-file-name "main.cpp" my/lsp-test-directory))
          (mock (not (eq (plist-get ',options :server) 'clangd)))
          (shim (and mock (my/lsp-test--shim my/lsp-test-directory ',options)))
          (lsp-clients-clangd-executable
           (if mock shim (or (executable-find "clangd") "clangd")))
          (lsp-auto-guess-root t)
          (lsp-session-file (expand-file-name "session" my/lsp-test-directory))
          (lsp-log-io nil)
          (lsp-keep-workspace-alive nil)
          (lsp-restart 'ignore)
          (lsp-enable-file-watchers nil)
          (lsp-idle-delay 0.05)
          (lsp-response-timeout 20)
          (original-lsp-request (symbol-function 'lsp-request)))
     (unwind-protect
         (save-window-excursion
           (write-region ,source nil file nil 'quiet)
           (call-process "git" nil nil nil "init" "-q" my/lsp-test-directory)
           ;; The production hook calls `lsp-deferred', whose idle timer does
           ;; not fire in a batch wait loop.  Replace only that entry point so
           ;; the hook itself is still what starts the workspace.
           (should (memq 'my/lsp-ensure-maybe c++-mode-hook))
           (cl-letf (((symbol-function 'lsp-deferred)
                      (lambda (&optional _) (lsp)))
                     ((symbol-function 'corfu--popup-support-p) (lambda () t))
                     ((symbol-function 'pos-visible-in-window-p) (lambda (&rest _) t))
                     ((symbol-function 'corfu--popup-show)
                      (lambda (&rest _) (cl-incf my/lsp-test-draws)))
                     ((symbol-function 'corfu-popupinfo--show) #'ignore)
                     ((symbol-function 'lsp-request)
                      (lambda (method &rest args)
                        (when (member method '("textDocument/completion"
                                               "completionItem/resolve"))
                          (push method my/lsp-test-sync-requests))
                        (apply original-lsp-request method args))))
             ;; Production entry point: visiting the file must start the
             ;; language server through the configured mode hooks.
             (switch-to-buffer (find-file-noselect file))
             (my/lsp-test-wait
              (lambda ()
                (and (lsp-workspaces)
                     (eq (lsp--workspace-status (car (lsp-workspaces))) 'initialized)
                     (bound-and-true-p lsp-managed-mode)))
              ,(or (plist-get options :startup-timeout) 20)
              "workspace did not initialize from the production mode hook")
             (should (eq (lsp--workspace-server-id (car (lsp-workspaces))) 'clangd))
             ;; Show the buffer: batch Emacs has no redisplay, and Flymake
             ;; defers its first check until the buffer is displayed.
             (switch-to-buffer (current-buffer))
             ,@body))
       (my/lsp-test--cleanup)
       (when my/lsp-test-directory
         (delete-directory my/lsp-test-directory t)))))

(defun my/lsp-test-clangd-available-p ()
  (executable-find "clangd"))

(defun my/lsp-test-mock-available-p ()
  (and (executable-find "python3")
       (file-exists-p (expand-file-name "tests/mock-completion-lsp.py"
                                        my/lsp-test-root))))

;;; Smoke: production wiring

(ert-deftest my/lsp-corfu-production-configuration ()
  "The production entry starts LSP and installs Corfu on the native Capf."
  (skip-unless (my/lsp-test-mock-available-p))
  (my/lsp-test-with-workspace ("int main() { return 0; }\n"
                               :scenario "complete")
    (should (memq major-mode '(c++-mode c++-ts-mode)))
    ;; Upstream Capf integration only.
    (should (eq lsp-completion-provider :none))
    ;; JSON deserializes into plists, matching how the packages were compiled.
    (should lsp-use-plists)
    (should lsp-completion-enable)
    (should lsp-enable-snippet)
    (should lsp-completion-enable-additional-text-edit)
    ;; Either value selects Flymake; :auto must not fall back to flycheck.
    (should (memq lsp-diagnostics-provider '(:flymake t)))
    ;; Nothing wakes the server on every edit: no IO log, no file watchers, no
    ;; document links on idle and no document colors per change.
    (should-not lsp-log-io)
    (should-not lsp-enable-file-watchers)
    (should-not lsp-enable-links)
    (should-not lsp-enable-text-document-color)
    (should-not lsp-enable-indentation)
    (should-not lsp-enable-folding)
    ;; Production replaces the upstream Capf with its exclusive async wrapper
    ;; while keeping the native LSP completion table.
    (should (memq 'my/lsp-completion-capf completion-at-point-functions))
    (should-not (memq 'lsp-completion-at-point completion-at-point-functions))
    (should (bound-and-true-p lsp-completion-mode))
    (should (lsp-feature? "textDocument/completion"))
    ;; Corfu renders the native Capf and preselects the first candidate.
    (should (bound-and-true-p corfu-mode))
    (should (= corfu-auto-delay 0.01))
    (should (= corfu-auto-prefix 1))
    (should-not corfu-popupinfo-delay)
    (should (eq corfu-preselect 'first))
    (should-not corfu-preview-current)
    (should (eq corfu-on-exact-match 'show))
    (should (eq tab-always-indent t))
    (should (local-variable-p 'completion-ignore-case))
    (should completion-ignore-case)
    ;; The removed private bridge library must not be loaded.
    (should-not (featurep 'init-eglot-corfu))
    (lsp-completion-mode -1)
    (should (= corfu-auto-delay 0.25))
    (should (= corfu-auto-prefix 2))
    (setq-local corfu-auto-prefix 4)
    (lsp-completion-mode 1)
    (lsp-completion-mode 1)
    (should (= corfu-auto-prefix 1))
    (lsp-completion-mode -1)
    (should (= corfu-auto-prefix 4))
    (should-not (local-variable-p 'corfu-auto-delay))))

;;; Auto candidates, cache and responsiveness

(ert-deftest my/lsp-corfu-stops-query-when-input-is-pending ()
  "A cancelled lookup must not fall through to other completion styles."
  (let (pending)
    (cl-letf (((symbol-function 'input-pending-p) (lambda (&optional _) pending))
              ((symbol-function 'lsp-completion-at-point)
               (lambda ()
                 (list 1 1 (lambda (&rest _)
                             (setq pending t)
                             '("Widget"))))))
      (let ((table (nth 2 (my/lsp-corfu-capf))))
        (should (eq (while-no-input
                      (funcall table "W" nil t)
                      (ert-fail "Continued an interrupted query"))
                    t))
        (should (equal (funcall table "W" nil t) '("Widget")))))))

(ert-deftest my/lsp-corfu-auto-candidates-do-not-block-typing ()
  "A slow server must not delay self-insert or add synchronous RPCs."
  (skip-unless (my/lsp-test-mock-available-p))
  (my/lsp-test-with-workspace
      ("// Widget\nint main() {\n  obj\n}\n"
       :scenario "complete" :delay 0.4 :honor-cancel t)
    (my/lsp-test-eob-goto "obj")
    (should (bound-and-true-p corfu-mode))
    ;; Type the server's trigger character: Corfu must start a candidate
    ;; request without a blocking command.
    (should (< (my/lsp-test-type ?.) 150))
    (my/lsp-test-wait #'my/lsp-test-popup-p 5 "auto popup did not appear")
    (should (member "Widget" (my/lsp-test-labels)))
    (should (= 1 (length (my/lsp-test-completions))))
    ;; Corfu fetches non-essentially, so the server sees the trigger
    ;; character and answers with its trigger-character completion list.
    (should (equal (my/lsp-test-kinds) '(2)))
    (should (equal (my/lsp-test-trigger-characters) '(".")))
    ;; The server trigger character is what made the empty-prefix popup
    ;; possible even though `corfu-auto-prefix' is 1.
    (let ((capf (my/lsp-corfu-capf)))
      (should capf)
      (should (eq (plist-get (nthcdr 3 capf) :company-prefix-length) t)))
    ;; The mock is driven by the production clangd client.
    (let* ((entry (car (my/lsp-test-completions)))
           (entries (my/lsp-test--entries))
           (previous (nth (1- (cl-position entry entries :test #'equal))
                          entries)))
      (should (equal (plist-get previous :method) "textDocument/didChange"))
      (should (equal (plist-get entry :text) (plist-get previous :text)))
      (should (plist-get entry :text)))
    ;; Typing while the popup is open stays local: the complete result is
    ;; reused instead of re-requesting.
    (should (< (my/lsp-test-type ?w) 150))
    (my/lsp-test-wait (lambda () (member "Window" (my/lsp-test-labels))) 3)
    (should (= 1 (length (my/lsp-test-completions))))
    (should-not (my/lsp-test-resolves))
    (should-not my/lsp-test-sync-requests)))

(ert-deftest my/lsp-corfu-pending-request-is-interruptible ()
  "While a slow completion request is pending, the command loop stays usable."
  (skip-unless (my/lsp-test-mock-available-p))
  (my/lsp-test-with-workspace
      ("// Widget\nint main() {\n  obj\n}\n"
       :scenario "complete" :delay 1.0 :honor-cancel t)
    (my/lsp-test-eob-goto "obj")
    (let* ((buffer (current-buffer))
           (scheduled (float-time))
           (inserted nil)
           (insert-cost nil)
           (replies-at-insertion nil))
      ;; Schedule an edit that lands while the 1 s server reply is still in
      ;; flight.  If the fetch blocked hard, this timer could not run in time.
      (run-with-timer
       0.5 nil
       (lambda ()
         (when (buffer-live-p buffer)
           (with-current-buffer buffer
             (setq replies-at-insertion (my/lsp-test-completion-replied-p))
             (let ((start (float-time)))
               (goto-char (point-max))
               (insert "i")
               (setq insert-cost (* 1000 (- (float-time) start))
                     inserted (float-time)))))))
      (should (< (my/lsp-test-type ?.) 150))
      (my/lsp-test-wait (lambda () (my/lsp-test-completions)) 5
                        "completion request was not sent")
      (my/lsp-test-wait (lambda () inserted) 5
                        "edit scheduled during the request did not run")
      (should (< insert-cost 150))
      (should-not replies-at-insertion)
      (should (< (- inserted scheduled) 0.9))
      ;; The reply finally arrives and is delivered asynchronously.
      (my/lsp-test-wait (lambda () (my/lsp-test-replies)) 5
                        "mock reply was never delivered")
      (should-not (my/lsp-test-resolves))
      (should-not my/lsp-test-sync-requests))))

;;; Additional text edits and snippets

(ert-deftest my/lsp-corfu-applies-additional-text-edits ()
  "Accepting a candidate applies the server's additionalTextEdits once."
  (skip-unless (my/lsp-test-mock-available-p))
  (my/lsp-test-with-workspace
      ("// heading\nint main() {\n  obj\n}\n// end"
       :scenario "textedit")
    (my/lsp-test-eob-goto "obj")
    (my/lsp-test-type ?.)
    (my/lsp-test-wait #'my/lsp-test-popup-p 5 "popup did not appear")
    (should (member "Widget" (my/lsp-test-labels)))
    (call-interactively #'corfu-insert)
    (should (equal (buffer-string)
                   "import;\n// heading\nint main() {\n  obj.Widget_1_0\n}\n// end\n// tail"))
    (should-not (my/lsp-test-resolves))))

(ert-deftest my/lsp-corfu-expands-snippets-with-yasnippet ()
  "A snippet candidate is expanded by yasnippet and TAB moves to $0."
  (skip-unless (my/lsp-test-mock-available-p))
  (my/lsp-test-with-workspace ("// heading\nint main() {\n  obj\n}\n"
                               :scenario "snippet")
    (my/lsp-test-eob-goto "obj")
    (should (bound-and-true-p yas-minor-mode))
    (my/lsp-test-type ?.)
    (my/lsp-test-wait #'my/lsp-test-popup-p 5 "popup did not appear")
    (call-interactively #'corfu-insert)
    (should (equal (buffer-string)
                   "// heading\nint main() {\n  obj.Widget(arg)\n}\n"))
    (should (yas-active-snippets))
    (should (looking-at "arg"))
    (yas-next-field)
    ;; The snippet's $0 sits right after the closing paren at the end of
    ;; the line; the closing brace is on the next line.
    (should (looking-at-p "\n"))
    (should (eq (char-before) ?\)))))

(ert-deftest my/lsp-corfu-applies-resolved-additional-text-edits ()
  "Edits delivered by completionItem/resolve are applied asynchronously."
  (skip-unless (my/lsp-test-mock-available-p))
  (my/lsp-test-with-workspace
      ("// heading\nint main() {\n  obj\n}\n// end"
       :scenario "resolve-edit" :resolve "ok")
    (my/lsp-test-eob-goto "obj")
    (my/lsp-test-type ?.)
    (my/lsp-test-wait #'my/lsp-test-popup-p 5 "popup did not appear")
    (call-interactively #'corfu-insert)
    (my/lsp-test-wait
     (lambda ()
       (and (string-match-p "\\`import;\n" (buffer-string))
            (string-match-p "// tail\\'" (buffer-string))))
     5 "resolved additionalTextEdits were not applied")
    (should (equal (buffer-string)
                   "import;\n// heading\nint main() {\n  obj.Widget_1_0\n}\n// end\n// tail"))
    ;; lsp-mode resolves once for the edits and once for the command.
    (should (>= (length (my/lsp-test-resolves)) 1))
    ;; The automatic path stays asynchronous: no blocking lsp-request.
    (should-not my/lsp-test-sync-requests)))

;;; Candidate session, incomplete results and CAPF fallback

(ert-deftest my/lsp-corfu-incomplete-session-is-requested-again ()
  "An incomplete result is re-requested as TriggerForIncompleteCompletions."
  (skip-unless (my/lsp-test-mock-available-p))
  (my/lsp-test-with-workspace
      ("// heading\nint main() {\n  obj\n}\n"
       :scenario "revision" :delay 0.1)
    (my/lsp-test-eob-goto "obj")
    (my/lsp-test-type ?.)
    (my/lsp-test-wait #'my/lsp-test-popup-p 5 "popup did not appear")
    (should (equal (my/lsp-test-labels) '("Widget" "Wing")))
    (should (equal (my/lsp-test-kinds) '(2)))
    ;; Close the popup so the next keystroke rebuilds the Capf state.  The
    ;; cached result is marked incomplete, so it must be re-requested.
    (call-interactively #'corfu-quit)
    (my/lsp-test-type ?w)
    (my/lsp-test-wait (lambda () (= 2 (length (my/lsp-test-completions)))) 5
                      "incomplete result was not requested again")
    (should (equal (my/lsp-test-kinds) '(2 3)))
    (my/lsp-test-wait (lambda () (member "Wizard" (my/lsp-test-labels))) 5)
    (call-interactively #'corfu-insert)
    (should (equal (buffer-string)
                   "// heading\nint main() {\n  obj.Widget_2_0\n}\n"))
    (should (= 2 (length (my/lsp-test-completions))))
    (should-not (my/lsp-test-resolves))))

(ert-deftest my/lsp-corfu-open-incomplete-popup-refreshes-async ()
  "Typing into an open incomplete popup stays non-blocking and refreshes async."
  (skip-unless (my/lsp-test-mock-available-p))
  (my/lsp-test-with-workspace
      ("// heading\nint main() {\n  obj\n}\n"
       :scenario "revision" :delay 0.4 :honor-cancel t)
    (my/lsp-test-eob-goto "obj")
    (my/lsp-test-type ?.)
    (my/lsp-test-wait #'my/lsp-test-popup-p 5 "popup did not appear")
    (should (equal (my/lsp-test-labels) '("Widget" "Wing")))
    ;; Keep the popup open and type with no queued input: the 400 ms incomplete
    ;; re-query must run asynchronously instead of blocking `post-command-hook'.
    (should (< (my/lsp-test-type ?w) 150))
    (should (member "Widget" (my/lsp-test-labels)))
    ;; Once the slow server replies, the popup refreshes with the new revision.
    (my/lsp-test-wait (lambda () (member "Wizard" (my/lsp-test-labels))) 5
                      "async refresh did not deliver the new revision")
    (should (= 2 (length (my/lsp-test-completions))))
    (should (equal (my/lsp-test-kinds) '(2 3)))
    (should-not my/lsp-test-sync-requests)))

(ert-deftest my/lsp-corfu-falls-back-to-cape-candidates ()
  "Where the server has no candidates, the Cape Capfs still complete."
  (skip-unless (my/lsp-test-mock-available-p))
  (my/lsp-test-with-workspace ("// alpha al\nint main() { return 0; }\n"
                               :scenario "complete")
    ;; clangd does not complete inside comments; the LSP Capf must decline.
    (my/lsp-test-eob-goto "alpha al")
    (should-not (lsp-completion-at-point))
    ;; Auto completion in the comment must come from a Cape Capf.
    (my/lsp-test-type ?p)
    (my/lsp-test-wait (lambda () (and completion-in-region-mode
                                      (member "alpha" (my/lsp-test-labels))))
                      5 "Cape fallback candidate did not appear")
    (should (member "alpha" (my/lsp-test-labels)))
    ;; The fallback never queried the language server.
    (should-not (my/lsp-test-completions))
    (should-not my/lsp-test-sync-requests)))

(ert-deftest my/lsp-corfu-incremental-sync-before-completion ()
  "With incremental sync, didChange still precedes the completion request."
  (skip-unless (my/lsp-test-mock-available-p))
  (my/lsp-test-with-workspace
      ("// heading\nint main() {\n  obj\n}\n"
       :scenario "complete" :sync-kind 2)
    (my/lsp-test-eob-goto "obj")
    (my/lsp-test-type ?.)
    (my/lsp-test-wait #'my/lsp-test-popup-p 5 "popup did not appear")
    (let ((changes (my/lsp-test-didchanges)))
      (should changes)
      (should (= 2 (plist-get (car changes) :syncKind)))
      (should (consp (append (plist-get (car changes) :changes) nil))))
    (let* ((entry (car (my/lsp-test-completions)))
           (entries (my/lsp-test--entries))
           (previous (nth (1- (cl-position entry entries :test #'equal))
                          entries)))
      (should (equal (plist-get previous :method) "textDocument/didChange"))
      (should (equal (plist-get entry :text) (plist-get previous :text)))
      (should (= (plist-get entry :version) (plist-get previous :version))))
    (should-not (my/lsp-test-resolves))))

;;; Popup behaviour (VS Code suggestion widget)

(ert-deftest my/lsp-corfu-popup-keys-match-vscode ()
  "TAB and RET accept, the arrows and C-n/C-p move, Escape closes."
  (skip-unless (my/lsp-test-mock-available-p))
  (my/lsp-test-with-workspace
      ("// heading\nint main() {\n  obj\n}\n"
       :scenario "revision" :delay 0.1)
    (my/lsp-test-eob-goto "obj")
    (my/lsp-test-type ?.)
    (my/lsp-test-wait #'my/lsp-test-popup-p 5 "popup did not appear")
    ;; The first candidate is preselected, so accepting needs no navigation.
    (should (zerop corfu--index))
    ;; The VS Code navigation keys move the selection and wrap around.
    (dolist (key '("C-n" "<down>"))
      (let ((start corfu--index))
        (call-interactively (lookup-key corfu-map (kbd key)))
        (should (/= start corfu--index))))
    (dolist (key '("C-p" "<up>"))
      (let ((start corfu--index))
        (call-interactively (lookup-key corfu-map (kbd key)))
        (should (/= start corfu--index))))
    ;; Escape closes the widget without touching the buffer text.
    (let ((before (buffer-string)))
      (call-interactively (lookup-key corfu-map (kbd "<escape>")))
      (should-not completion-in-region-mode)
      (should (equal (buffer-string) before)))
    ;; TAB accepts the preselected candidate and applies the server edit.
    (my/lsp-test-type ?w)
    (my/lsp-test-wait (lambda () (member "Wizard" (my/lsp-test-labels))) 5
                      "second revision was not shown")
    (let ((tab (lookup-key corfu-map (kbd "TAB"))))
      (should (eq tab #'corfu-insert))
      (call-interactively tab))
    (should (equal (buffer-string)
                   "// heading\nint main() {\n  obj.Widget_2_0\n}\n"))))

;;; Empty-prefix triggers (no spurious keyword popup)

(ert-deftest my/lsp-corfu-drops-false-trigger-after-closing-delimiter ()
  "An empty-prefix Capf flagged as triggered is demoted when no trigger ends at point."
  (with-temp-buffer
    (insert "print(\"x\")")
    (cl-letf (((symbol-function 'lsp-completion-at-point)
               (lambda ()
                 (list (point) (point) (lambda (&rest _) nil)
                       :company-prefix-length t)))
              ((symbol-function 'my/lsp-completion-trigger-at-point-p)
               (lambda () nil)))
      (should-not (plist-get (nthcdr 3 (my/lsp-corfu-capf))
                             :company-prefix-length)))))

(ert-deftest my/lsp-corfu-keeps-real-trigger-flag ()
  "A genuine trigger character at point keeps the empty-prefix flag."
  (with-temp-buffer
    (insert "obj.")
    (cl-letf (((symbol-function 'lsp-completion-at-point)
               (lambda ()
                 (list (point) (point) (lambda (&rest _) nil)
                       :company-prefix-length t)))
              ((symbol-function 'my/lsp-completion-trigger-at-point-p)
               (lambda () ".")))
      (should (eq (plist-get (nthcdr 3 (my/lsp-corfu-capf))
                             :company-prefix-length)
                  t)))))

(ert-deftest my/lsp-corfu-closing-delimiter-does-not-popup ()
  "A closing delimiter after a string literal must not open the menu.
pyright triggers completion on the double quote; lsp-mode scans two characters
back and would read that quote past the `)' as the trigger, popping an
empty-prefix keyword list.  The wrapper demotes it, so no popup and not even a
candidate request reaches the server."
  (skip-unless (my/lsp-test-mock-available-p))
  (my/lsp-test-with-workspace
      ("// heading\nint main() {\n  f(\"x\"\n}\n"
       :scenario "complete" :triggers "[\".\", \"\\\"\"]" :delay 0)
    (my/lsp-test-eob-goto "f(\"x\"")
    (should (< (my/lsp-test-type ?\)) 150))
    (let ((deadline (+ (float-time) 0.3)))
      (while (< (float-time) deadline) (accept-process-output nil 0.02)))
    (should-not (my/lsp-test-popup-p))
    (should-not (my/lsp-test-completions))
    (let ((capf (my/lsp-corfu-capf)))
      (should capf)
      (should-not (plist-get (nthcdr 3 capf) :company-prefix-length)))))

;;; Real clangd: snippets, RET and Flymake

(ert-deftest my/lsp-corfu-clangd-make-unique-snippet ()
  "Accepting make_unique visits the template field before the arguments."
  (skip-unless (my/lsp-test-clangd-available-p))
  (my/lsp-test-with-workspace
      ("#include <memory>\nint main() {\n  auto p = std::make_uniq\n}\n"
       :server clangd :startup-timeout 30)
    (my/lsp-test-eob-goto "make_uniq")
    ;; The unfinished statement produces a diagnostic after the first parse.
    (flymake-start nil t)
    (my/lsp-test-wait
     (lambda () (flymake-diagnostics (point-min) (point-max))) 20
     "no initial clangd diagnostics")
    (my/lsp-test-type ?u)
    (my/lsp-test-wait #'my/lsp-test-popup-p 15 "no make_unique completion")
    (call-interactively #'corfu-insert)
    (should (yas-active-snippets))
    (should (looking-back "std::make_unique<" (line-beginning-position)))
    (yas-next-field)
    (should (looking-back ">(" (line-beginning-position)))
    (should-not (looking-at-p ")"))))

(ert-deftest my/lsp-corfu-cpp-ret-keeps-electric-indentation ()
  "RET between braces keeps c++-mode indentation instead of server formatting."
  (skip-unless (my/lsp-test-clangd-available-p))
  (my/lsp-test-with-workspace ("int main() {\n}\n" :server clangd
                               :startup-timeout 30)
    (should (memq major-mode '(c++-mode c++-ts-mode)))
    (my/lsp-test-eob-goto "{")
    (should (< (my/lsp-test-command (key-binding (kbd "RET"))) 500))
    (let ((lines (split-string (buffer-string) "\n")))
      (should (= 4 (length lines)))
      (should (equal (nth 0 lines) "int main() {"))
      (should (string-match-p "\\`[ \t]+\\'" (nth 1 lines)))
      (should (equal (nth 2 lines) "}"))
      (should (equal (nth 3 lines) "")))
    (should (= (line-number-at-pos) 2))
    (should (= (current-column) 2))
    ;; Emacs owns RET; the server must not format on type.
    (should-not lsp-enable-on-type-formatting)
    (should-not (memq 'lsp--on-type-formatting post-self-insert-hook))))

(ert-deftest my/lsp-corfu-real-clangd-flymake-diagnostics ()
  "clangd diagnostics reach Flymake and clear when the error is fixed."
  (skip-unless (my/lsp-test-clangd-available-p))
  (my/lsp-test-with-workspace ("int main() { return undeclared_symbol; }\n"
                               :server clangd :startup-timeout 30)
    (should (memq 'lsp-diagnostics--flymake-backend
                  flymake-diagnostic-functions))
    ;; Batch Emacs never redisplays, so Flymake's `on-display' deferral is
    ;; resolved explicitly.  Interactive sessions trigger it on redisplay.
    (flymake-start nil t)
    (my/lsp-test-wait
     (lambda () (flymake-diagnostics (point-min) (point-max))) 20
     "no Flymake diagnostics from clangd")
    (let ((diagnostics (flymake-diagnostics (point-min) (point-max))))
      (should (seq-some (lambda (diagnostic)
                          (and (eq (flymake-diagnostic-type diagnostic) :error)
                               (string-match-p "undeclared_symbol"
                                               (flymake-diagnostic-text diagnostic))))
                        diagnostics)))
    ;; Fix the error; the same Flymake backend must report the update.
    (goto-char (point-min))
    (search-forward "undeclared_symbol")
    (replace-match "0" t t)
    (flymake-start nil t)
    (my/lsp-test-wait
     (lambda () (null (flymake-diagnostics (point-min) (point-max)))) 20
     "clangd diagnostics did not clear after the fix")))

(ert-deftest my/lsp-completion-retry-ignores-stale-callbacks ()
  (with-temp-buffer
    (let (requests delivered)
      (cl-letf (((symbol-function 'lsp-request-async)
                 (lambda (_method _params callback &rest options)
                   (push (cons callback options) requests)))
                ((symbol-function 'my/lsp-deliver-completion)
                 (lambda (_beg _key resp) (push resp delivered))))
        (dotimes (_ 2) (my/lsp-async-request-completion 1 "test" nil))
        (should (= (length requests) 1))
        (pcase-let ((`(,reply . ,options) (car requests)))
          (funcall (plist-get options :cancel-handler))
          (should-not my/lsp-async-completion-inflight)
          (my/lsp-async-request-completion 1 "test" nil)
          (funcall (plist-get options :error-handler) 'late)
          (funcall reply 'old)
          (should my/lsp-async-completion-inflight)
          (funcall (caar requests) 'new)
          (should (equal delivered '(new)))
          (should-not my/lsp-async-completion-inflight))))))

(provide 'lsp-corfu-test)
;;; lsp-corfu-test.el ends here
