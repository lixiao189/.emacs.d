;;; init-buffer-completion.el --- In-buffer completion -*- lexical-binding: t; -*-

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
  "Limit CAPF scans to whole words near point, leaving metadata untouched.
The label prevents internal `widen' calls in dabbrev from removing the limit."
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
  "Check for a trigger immediately before point.
LSP Mode's wider scan can mistake the quote before a closing paren for one."
  (when (fboundp 'lsp-completion--looking-back-trigger-characterp)
    (when-let* ((capability (and (fboundp 'lsp--capability-for-method)
                                 (lsp--capability-for-method
                                  "textDocument/completion")))
                (triggers (lsp:completion-options-trigger-characters?
                           capability)))
      (lsp-completion--looking-back-trigger-characterp triggers))))

(defun my/lsp-deliver-completion (beg key resp)
  "Refresh Corfu for the response RESP to request KEY starting at BEG."
  (when (and (eq (window-buffer) (current-buffer))
             (bound-and-true-p corfu-mode)
             (bound-and-true-p lsp-completion-mode)
             (>= (point) beg)
             ;; Only complete lists can be filtered after further typing.
             (or (and (= (car key) (buffer-chars-modified-tick))
                      (= (cdr key) (point)))
                 (not (and (fboundp 'lsp-completion-list?)
                           (lsp-completion-list? resp)
                           (lsp:completion-list-is-incomplete resp)))))
    (setq my/lsp-async-completion-ready (cons beg (or resp :empty)))
    (cond
     ((bound-and-true-p completion-in-region-mode)
      (setq corfu--input nil)
      (corfu--exhibit))
     ((fboundp 'corfu-auto--complete-deferred)
      (corfu-auto--complete-deferred)))))

(defun my/lsp-async-request-completion (beg method params)
  "Request METHOD with PARAMS once per pending edit and position at BEG."
  (let ((tick (buffer-chars-modified-tick))
        (pt (point)))
    (unless (and (eql tick (car my/lsp-async-completion-inflight))
                 (eql pt (cdr my/lsp-async-completion-inflight)))
      ;; A retry at the same position has a distinct key by identity.
      (let* ((key (cons tick pt))
             (buf (current-buffer))
             (clear (lambda (&optional _err)
                      (when (buffer-live-p buf)
                        (with-current-buffer buf
                          (when (eq my/lsp-async-completion-inflight key)
                            (setq my/lsp-async-completion-inflight nil)
                            t))))))
        (setq my/lsp-async-completion-inflight key)
        (lsp-request-async
         method params
         (lambda (resp)
           (when (funcall clear)
             (with-current-buffer buf
               (my/lsp-deliver-completion beg key resp))))
         :mode 'detached
         :cancel-token 'my/lsp-async-completion
         :error-handler clear
         :cancel-handler clear)))))

(defun my/lsp-corfu-capf ()
  "Keep the LSP Capf exclusive and handle automatic cache misses asynchronously.
Filter existing candidates while waiting for an updated list.  Return nil
when LSP declines the position so Cape can take over."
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
