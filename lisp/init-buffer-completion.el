;;; init-buffer-completion.el --- In-buffer completion -*- lexical-binding: t; -*-

;;; Commentary:

;; Corfu renders the popup in an optimized child frame (native Emacs 31
;; geometry diffing and atomic positioning on GUI, native child frame on TTY)
;; directly from the standard `completion-at-point-functions' chain.  The popup
;; follows the VS Code widget: first candidate preselected, TAB/RET accept it,
;; arrows cycle, Escape closes, and typing never accepts.  LSP buffers query
;; asynchronously after 10 ms with one character so typing never blocks; other
;; buffers use 250 ms with two characters.  Cape supplies file, keyword and
;; buffer words as the local fallback.

;;; Code:

(eval-when-compile
  (require 'cl-lib)
  (require 'use-package))

(declare-function yas-reload-all "yasnippet" (&optional no-jit interactive))
(declare-function cape-dabbrev "cape" (&optional interactive))
(declare-function cape-wrap-buster "cape" (capf &optional valid))
(declare-function corfu-auto--complete-deferred "corfu-auto" (&optional tick))
(declare-function corfu--exhibit "corfu" ())
(declare-function corfu-popupinfo-mode "corfu-popupinfo" (&optional arg))
(declare-function corfu-history-mode "corfu-history" (&optional arg))
(declare-function lsp-completion-at-point "lsp-completion" ())
(declare-function lsp--capability-for-method "lsp-mode" (method))
(declare-function lsp-request-async "lsp-mode" (method params callback &rest args))
(declare-function lsp-request-while-no-input "lsp-mode" (method params))
(declare-function lsp-completion-list? "lsp-protocol" (object))
(declare-function lsp:completion-list-is-incomplete "lsp-protocol" (object))
(declare-function lsp-completion--looking-back-trigger-characterp "lsp-completion"
                  (trigger-characters))
(declare-function lsp:completion-options-trigger-characters? "lsp-protocol" (options))
(defvar cape-dabbrev-buffer-function)
(defvar corfu--input)
(defvar corfu-mode-map)
(defvar lsp-completion--last-result)
(defvar yas-verbosity)

(defconst my/lsp-corfu-settings
  '((corfu-auto-delay . 0.01)
    (corfu-auto-prefix . 1)
    (corfu-popupinfo-delay . nil))
  "Corfu settings for LSP completion buffers.")

(defvar-local my/lsp-corfu-previous-settings nil
  "Corfu variables and any local values from before LSP completion.")

(defvar-local my/lsp-async-completion-ready nil
  "Delivered async completion response as (BOUNDS-START . RESP-OR-EMPTY).")

(defvar-local my/lsp-async-completion-inflight nil
  "Key (TICK . POINT) of the currently in-flight async completion request.")

(defun my/completion-setup-ignore-case ()
  "Make in-buffer completion case-insensitive, as in VS Code."
  (setq-local completion-ignore-case t))

(defun my/corfu-auto-non-essential (orig &rest args)
  "Bind `non-essential' during automatic Corfu completion."
  (let ((non-essential t))
    (apply orig args)))

(defvar my/cape-dabbrev-full-scan-limit (* 100 1024)
  "Buffers larger than this many characters use a windowed dabbrev scan.
`cape-dabbrev' keeps every matching expansion, so its cost grows with buffer
size and shared prefixes; large identifier-dense files would stall completion.")

(defvar my/cape-dabbrev-window (* 20 1024)
  "Characters scanned on each side of point for windowed dabbrev.")

(defun my/cape-dabbrev--scoped (capf)
  "Restrict CAPF's candidate scan to a window around point.
The window is widened to whole words so a symbol straddling the boundary is
scanned intact.  Only the completion-table query is narrowed, leaving field
bounds and metadata untouched.  The restriction must be labeled because
`dabbrev--try-find' calls `widen' internally, so `save-restriction' would not
bound the scan."
  (let ((table (nth 2 capf)))
    (setf (nth 2 capf)
          (lambda (string pred action)
            (if (or (eq action 'metadata) (eq (car-safe action) 'boundaries))
                (funcall table string pred action)
              (let ((lo (save-excursion
                          (goto-char (max (point-min) (- (point) my/cape-dabbrev-window)))
                          (skip-syntax-backward "w_")
                          (point)))
                    (hi (save-excursion
                          (goto-char (min (point-max) (+ (point) my/cape-dabbrev-window)))
                          (skip-syntax-forward "w_")
                          (point))))
                (with-restriction lo hi :label 'my/cape-dabbrev
                  (funcall table string pred action))))))
    capf))

(defun my/cape-dabbrev ()
  "Complete words from this buffer when user input is not pending.
Buffers above `my/cape-dabbrev-full-scan-limit' characters are scanned only
`my/cape-dabbrev-window' characters around point; `M-x cape-dabbrev' still
scans the whole buffer."
  (unless (input-pending-p)
    (let ((capf (cape-dabbrev)))
      (if (and capf (> (buffer-size) my/cape-dabbrev-full-scan-limit))
          (my/cape-dabbrev--scoped capf)
        capf))))

(defun my/lsp-completion-trigger-at-point-p ()
  "Non-nil when a server completion trigger character ends at point.
Unlike LSP Mode's own check, which scans two characters back from the symbol
start, this inspects only the text immediately before point.  That keeps the
real member-access triggers (dot, bracket, arrow, scope operator, quotes) but
refuses to read a closing delimiter as one: once a string literal's closing
quote is followed by a paren, the old scan skipped the paren and found the
quote, popping up an empty-prefix keyword list."
  (when (fboundp 'lsp-completion--looking-back-trigger-characterp)
    (when-let* ((capability (and (fboundp 'lsp--capability-for-method)
                                 (lsp--capability-for-method
                                  "textDocument/completion")))
                (triggers (lsp:completion-options-trigger-characters?
                           capability)))
      (lsp-completion--looking-back-trigger-characterp triggers))))

(defun my/lsp-async-request-completion (beg method params)
  "Send an asynchronous completion request for BEG without blocking input.
When the server replies, store the result and refresh Corfu if the buffer
context is still valid."
  (let* ((buf (current-buffer))
         (tick (buffer-chars-modified-tick))
         (pt (point))
         (key (cons tick pt)))
    (unless (equal my/lsp-async-completion-inflight key)
      (setq my/lsp-async-completion-inflight key)
      (lsp-request-async
       method params
       (lambda (resp)
         (when (buffer-live-p buf)
           (with-current-buffer buf
             (when (equal my/lsp-async-completion-inflight key)
               (setq my/lsp-async-completion-inflight nil)
               (when (and (eq (window-buffer (selected-window)) buf)
                          (bound-and-true-p corfu-mode)
                          (bound-and-true-p lsp-completion-mode)
                          (>= (point) beg)
                          (<= (point) (line-end-position)))
                 (let ((cur-tick (buffer-chars-modified-tick))
                       (cur-pt (point))
                       (incomplete (and (fboundp 'lsp-completion-list?)
                                        (lsp-completion-list? resp)
                                        (lsp:completion-list-is-incomplete resp))))
                   ;; Complete lists stay valid even if the user typed more of
                   ;; the same prefix while waiting; incomplete lists require
                   ;; an exact tick/point match.
                   (when (or (not incomplete)
                             (and (= cur-tick tick) (= cur-pt pt)))
                     (setq my/lsp-async-completion-ready (cons beg (or resp :empty)))
                     (if (bound-and-true-p completion-in-region-mode)
                         (progn
                           (setq corfu--input nil)
                           (corfu--exhibit))
                       (when (fboundp 'corfu-auto--complete-deferred)
                         (corfu-auto--complete-deferred))))))))))
       :mode 'detached
       :cancel-token 'my/lsp-async-completion
       :error-handler (lambda (_err)
                        (when (buffer-live-p buf)
                          (with-current-buffer buf
                            (when (equal my/lsp-async-completion-inflight key)
                              (setq my/lsp-async-completion-inflight nil)))))
       :cancel-handler (lambda ()
                         (when (buffer-live-p buf)
                           (with-current-buffer buf
                             (when (equal my/lsp-async-completion-inflight key)
                               (setq my/lsp-async-completion-inflight nil)))))))))

(defun my/lsp-corfu-capf ()
  "Return the native LSP Capf for Corfu with non-blocking async requests.
Automatic (`non-essential') cache misses dispatch `lsp-request-async' and return
immediately instead of waiting inside `post-command-hook'.  While a popup is
already open on an incomplete list, the previous candidates are filtered
locally until the fresh reply arrives.

LSP Mode reports an empty-prefix Capf as trigger-initiated by scanning two
characters back from the symbol start.  A call that ends in a string literal
whose closing quote is followed by a paren is therefore mistaken for the quote
trigger and pops up the keyword list.  The flag is kept only when a trigger
character really ends at point; otherwise it is dropped and the true (zero)
prefix length gates the popup.  The flag only matters for an empty prefix,
since a non-empty prefix already clears `corfu-auto-prefix'.

The result stays exclusive: a non-exclusive Capf makes
`completion--capf-wrapper' probe the table on every data lookup, which
re-queries the server and invalidates the markers used by LSP Mode's
`:exit-function'.  Where the server declines the position, the Capf returns
nil and the Cape fallbacks take over."
  (pcase (lsp-completion-at-point)
    (`(,beg ,end ,table . ,properties)
     (let ((properties
            (if (and (eq (plist-get properties :company-prefix-length) t)
                     (= beg (point))
                     (not (my/lsp-completion-trigger-at-point-p)))
                (plist-put (copy-sequence properties)
                           :company-prefix-length nil)
              properties)))
       `(,beg ,end
         ,(lambda (string predicate action)
            (prog1
                (if (and non-essential
                         (not (eq action 'metadata))
                         (not (eq (car-safe action) 'boundaries))
                         (fboundp 'lsp-request-async))
                    (let ((res
                           (catch 'my/lsp-async-pending
                             (cl-letf (((symbol-function 'lsp-request-while-no-input)
                                        (lambda (method params)
                                          (if (and my/lsp-async-completion-ready
                                                   (eql (car my/lsp-async-completion-ready) beg))
                                              (let ((resp (cdr my/lsp-async-completion-ready)))
                                                (setq my/lsp-async-completion-ready nil)
                                                (unless (eq resp :empty) resp))
                                            (my/lsp-async-request-completion beg method params)
                                            (throw 'my/lsp-async-pending 'my/lsp-async-pending)))))
                               (funcall table string predicate action)))))
                      (if (eq res 'my/lsp-async-pending)
                          ;; Keep filtering existing candidates locally while the
                          ;; popup is open and the server computes the new list.
                          (when (and (bound-and-true-p completion-in-region-mode)
                                     (bound-and-true-p lsp-completion--last-result))
                            (complete-with-action action lsp-completion--last-result
                                                  string predicate))
                        res))
                  (funcall table string predicate action))
              ;; An interrupted query can return an empty or stale result.
              ;; End it before another style looks up the old prefix.
              (when (and throw-on-input (input-pending-p))
                (throw throw-on-input t))))
         ,@properties)))))

(defun my/lsp-completion-capf ()
  "Refresh the async LSP Capf when input changes or an async reply arrives."
  (if (fboundp 'cape-wrap-buster)
      (cape-wrap-buster
       #'my/lsp-corfu-capf
       (lambda (old new)
         (and (not my/lsp-async-completion-ready)
              (equal old new))))
    (my/lsp-corfu-capf)))

(defun my/lsp-setup-completion ()
  "Adjust native completion and popup thresholds in this buffer."
  (if (bound-and-true-p lsp-completion-mode)
      (progn
        (when (memq #'lsp-completion-at-point completion-at-point-functions)
          (setq-local completion-at-point-functions
                      (mapcar (lambda (capf)
                                (if (eq capf #'lsp-completion-at-point)
                                    #'my/lsp-completion-capf
                                  capf))
                              (remq #'my/lsp-completion-capf
                                    completion-at-point-functions))))
        (my/completion-setup-ignore-case)
        (unless my/lsp-corfu-previous-settings
          (dolist (setting my/lsp-corfu-settings)
            (let ((variable (car setting)))
              (push (cons variable (when (local-variable-p variable)
                                     (list (symbol-value variable))))
                    my/lsp-corfu-previous-settings)
              (set (make-local-variable variable) (cdr setting))))))
    (setq-local completion-at-point-functions
                (remq #'my/lsp-completion-capf completion-at-point-functions))
    (setq my/lsp-async-completion-ready nil
          my/lsp-async-completion-inflight nil)
    (dolist (setting my/lsp-corfu-previous-settings)
      (if (cdr setting)
          (set (car setting) (cadr setting))
        (kill-local-variable (car setting))))
    (setq my/lsp-corfu-previous-settings nil)))

(add-hook 'lsp-completion-mode-hook #'my/lsp-setup-completion)

(use-package corfu
  :if (or (locate-library "corfu") use-package-always-ensure)
  :hook ((prog-mode . corfu-mode)
         (shell-mode . corfu-mode)
         (eshell-mode . corfu-mode)
         (conf-mode . corfu-mode)
         (corfu-mode . my/completion-setup-ignore-case))
  :custom
  (corfu-auto t)
  (corfu-auto-delay 0.25)
  (corfu-auto-prefix 2)
  ;; Ordinary Corfu buffers trigger only from the delayed auto path.
  (corfu-auto-trigger "")
  ;; VS Code preselects the first candidate, including a unique match.
  (corfu-preselect 'first)
  (corfu-preview-current nil)
  (corfu-on-exact-match 'show)
  (corfu-quit-at-boundary 'separator)
  (corfu-quit-no-match 'separator)
  (corfu-count 12)
  (corfu-min-width 25)
  (corfu-max-width 80)
  (corfu-cycle t)
  (corfu-scroll-margin 4)
  ;; TAB indents, like VS Code; when the popup is already open, the
  ;; `corfu-map' binding accepts the selected candidate instead.
  (tab-always-indent t)
  :bind (:map corfu-map
              ("TAB" . corfu-insert)
              ("<tab>" . corfu-insert)
              ("RET" . corfu-insert)
              ("<return>" . corfu-insert)
              ("<down>" . corfu-next)
              ("C-n" . corfu-next)
              ("<up>" . corfu-previous)
              ("C-p" . corfu-previous)
              ("M-TAB" . corfu-complete)
              ("M-h" . corfu-popupinfo-toggle)
              ("M-d" . corfu-popupinfo-toggle)
              ("M-n" . corfu-popupinfo-scroll-up)
              ("M-p" . corfu-popupinfo-scroll-down)
              ("<escape>" . corfu-quit))
  :config
  (keymap-set corfu-mode-map "M-<escape>" #'completion-at-point)
  (with-eval-after-load 'corfu-auto
    (advice-add 'corfu-auto--complete-deferred :around
                #'my/corfu-auto-non-essential)))

(use-package corfu-popupinfo
  :ensure nil
  :after corfu
  :demand t
  :custom
  (corfu-popupinfo-delay nil)
  (corfu-popupinfo-hide t)
  (corfu-popupinfo-max-height 15)
  (corfu-popupinfo-max-width 70)
  :config
  (corfu-popupinfo-mode 1))

(use-package corfu-history
  :ensure nil
  :after corfu
  :demand t
  :config
  (corfu-history-mode 1))

(use-package cape
  :if (or (locate-library "cape") use-package-always-ensure)
  :after corfu
  :demand t
  :custom
  (cape-dabbrev-buffer-function #'current-buffer)
  :config
  (add-hook 'completion-at-point-functions #'cape-file 90)
  (add-hook 'completion-at-point-functions #'my/cape-dabbrev 90)
  (add-hook 'completion-at-point-functions #'cape-keyword 90))

(use-package yasnippet
  :if (or (locate-library "yasnippet") use-package-always-ensure)
  :hook (prog-mode . yas-minor-mode)
  :init
  (setq yas-verbosity 0)
  :config
  (yas-reload-all))

(provide 'init-buffer-completion)
;;; init-buffer-completion.el ends here
