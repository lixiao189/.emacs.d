;;; init-lsp.el --- LSP Mode client options and language entry points -*- lexical-binding: t; -*-

;;; Commentary:

;; LSP Mode is the language-server client for C, C++, Python, Go and Rust.
;; Company consumes `lsp-completion-at-point' through `company-capf' because
;; the completion provider is `:none', so no language-specific Company backend
;; is installed.  Flymake renders diagnostics and xref provides navigation;
;; both are the built-in defaults.
;;
;; Servers start only for local source buffers up to two megabytes, the
;; client loads on demand, and a missing package or server leaves the buffer
;; editable offline without ever attempting a download.  The `ty', pyright
;; family fallback is implemented with client priorities so only one Python
;; server is selected: ty, then basedpyright, then pyright, then pylsp.
;;
;; The tuning recommended by the upstream performance page is spread over
;; three files: native JSON comes from the Emacs build, `early-init.el' sets
;; LSP_USE_PLISTS and `read-process-output-max', `init-core.el' owns the
;; steady-state GC threshold, and this file turns off IO logging, file
;; watchers and the idle features that would otherwise query the server after
;; every edit.  `lsp-doctor' validates the result in a live buffer.

;;; Code:

(require 'use-package)

(declare-function lsp-deferred "lsp-mode" ())
(declare-function lsp "lsp-mode" (&optional arg))
(declare-function lsp-register-client "lsp-mode" (client))
(declare-function lsp-register-custom-settings "lsp-mode" (props))
(declare-function lsp-activate-on "lsp-mode" (&rest languages))
(declare-function lsp-stdio-connection "lsp-mode" (command &optional test-command))
(declare-function make-lsp-client "lsp-mode" (&rest args))
(declare-function lsp-find-definition "lsp-mode" (&rest args))
(declare-function lsp-find-references "lsp-mode" (&rest args))
(declare-function lsp-find-implementation "lsp-mode" (&rest args))
(declare-function lsp-find-type-definition "lsp-mode" (&rest args))
(declare-function lsp-rename "lsp-mode" (newname))
(declare-function lsp-organize-imports "lsp-mode" ())
(declare-function lsp-execute-code-action "lsp-mode" (action))
(declare-function lsp-format-buffer "lsp-mode" ())
(declare-function lsp-workspace-restart "lsp-mode" (workspace))
(declare-function lsp-inlay-hints-mode "lsp-mode" (&optional arg))
(declare-function lsp-feature? "lsp-mode" (method))
(declare-function consult-lsp-symbols "consult-lsp" (arg))
(declare-function xref-push-marker-stack "xref" (&optional m))
(declare-function which-key-add-key-based-replacements "which-key"
                  (key-sequence replacement))

;; Forward declarations silence byte-compilation without binding the
;; variables, so the matching `defcustom's keep the values assigned below
;; even though `lsp-mode' and its clients load on demand.
(defvar lsp-keymap-prefix)
(defvar lsp-completion-provider)
(defvar lsp-diagnostics-provider)
(defvar lsp-enable-on-type-formatting)
(defvar lsp-before-save-edits)
(defvar lsp-format-buffer-on-save)
(defvar lsp-fix-all-on-save)
(defvar lsp-enable-suggest-server-download)
(defvar lsp-auto-guess-root)
(defvar lsp-warn-no-matched-clients)
(defvar lsp-keep-workspace-alive)
(defvar lsp-enable-file-watchers)
(defvar lsp-log-io)
(defvar lsp-enable-links)
(defvar lsp-enable-text-document-color)
(defvar lsp-enable-dap-auto-configure)
(defvar lsp-signature-auto-activate)
(defvar lsp-enable-symbol-highlighting)
(defvar lsp-headerline-breadcrumb-enable)
(defvar lsp-modeline-code-actions-enable)
(defvar lsp-modeline-diagnostics-enable)
(defvar lsp-modeline-workspace-status-enable)
(defvar lsp-lens-enable)
(defvar lsp-semantic-tokens-enable)
(defvar lsp-idle-delay)
(defvar lsp-request-while-no-input-may-block)
(defvar lsp-session-file)
(defvar lsp-client-packages)
(defvar lsp-clients-clangd-args)
(defvar lsp-go-gopls-server-args)
(defvar lsp-pyright-langserver-command)
(defvar lsp-go-use-placeholders)
(defvar lsp-go-analyses)
(defvar lsp-rust-all-features)
(defvar lsp-rust-analyzer-cargo-watch-command)
(defvar lsp-rust-analyzer-proc-macro-enable)
(defvar lsp-disabled-clients)

(defconst my/lsp-source-size-limit (* 2 1024 1024)
  "Largest local buffer, in characters, that may start a language server.")

(defun my/lsp-ensure-maybe ()
  "Start LSP for small, local source buffers.
Skip remote files, buffers larger than `my/lsp-source-size-limit', and
buffers visiting no file.  Do nothing when `lsp-mode' is not installed, so a
missing package leaves the buffer editable offline."
  (when (and buffer-file-name
             (not (file-remote-p default-directory))
             (<= (buffer-size) my/lsp-source-size-limit)
             (fboundp 'lsp-deferred))
    (lsp-deferred)))

(dolist (hook '(c-ts-mode-hook c++-ts-mode-hook c-mode-hook c++-mode-hook
                python-ts-mode-hook python-mode-hook go-ts-mode-hook go-mode-hook
                rust-ts-mode-hook rust-mode-hook))
  (add-hook hook #'my/lsp-ensure-maybe 90))

(defun my/lsp-register-ty ()
  "Register `ty' as the preferred Python server.
The bundled `ty-ls' client is disabled and replaced by a higher priority
client so `ty' is selected ahead of pyright and pylsp."
  (lsp-register-client
   (make-lsp-client
    :new-connection (lsp-stdio-connection '("ty" "server"))
    :activation-fn (lsp-activate-on "python")
    :priority 3
    :server-id 'ty))
  (add-to-list 'lsp-disabled-clients 'ty-ls))

(defun my/lsp-configure-clients ()
  "Configure the language-server clients for the supported languages."
  ;; C/C++: keep the project's clangd flags.
  (setq lsp-clients-clangd-args
        '("--background-index" "--clang-tidy" "--completion-style=detailed"
          "--header-insertion=iwyu" "--pch-storage=memory"))
  ;; Python: ty (registered here) > basedpyright/pyright (lsp-pyright,
  ;; which runs basedpyright when it is installed) > pylsp (bundled).
  (setq lsp-pyright-langserver-command
        (if (executable-find "basedpyright-langserver") "basedpyright" "pyright"))
  (my/lsp-register-ty)
  ;; Go: keep the gopls options used before the migration and run gopls
  ;; directly instead of lsp-mode's default `-remote=auto' daemon sharing.
  ;; `lsp-go-analyses' must be a JSON-serializable hash table: an alist with
  ;; string keys breaks `json-serialize' ("wrong-type-argument symbolp").
  (setq lsp-go-gopls-server-args nil
        lsp-go-use-placeholders t
        lsp-go-analyses (let ((table (make-hash-table :test #'equal)))
                          (puthash "unusedparams" t table)
                          (puthash "shadow" t table)
                          table))
  (lsp-register-custom-settings '(("gopls.staticcheck" t t)))
  ;; Rust: all cargo features, clippy on save-check, proc-macros enabled.
  (setq lsp-rust-all-features t
        lsp-rust-analyzer-cargo-watch-command "clippy"
        lsp-rust-analyzer-proc-macro-enable t))

(use-package lsp-mode
  :if (or (locate-library "lsp-mode") use-package-always-ensure)
  :defer t
  :commands (lsp lsp-deferred)
  :bind (:map lsp-mode-map
              ;; Navigation and refactoring mirror the binding set kept from the
              ;; Eglot configuration.  `C-c l' remains the `lsp-command-map'
              ;; prefix, so it never clashes with this `C-c c' group.
              ("<f12>"   . lsp-find-definition)
              ("M-<f12>" . xref-find-definitions-other-window)
              ("S-<f12>" . lsp-find-references)
              ("s-<f12>" . lsp-find-implementation)
              ("<f2>"    . lsp-rename)
              ("M-O"     . lsp-organize-imports)
              ("s-."     . lsp-execute-code-action)
              ("C-c c a" . lsp-execute-code-action)
              ("C-c c O" . lsp-organize-imports)
              ("C-c c r" . lsp-rename)
              ("C-c c f" . lsp-format-buffer)
              ("C-c c d" . lsp-find-definition)
              ("C-c c R" . lsp-find-references)
              ("C-c c i" . lsp-find-implementation)
              ("C-c c t" . lsp-find-type-definition)
              ("C-c c I" . lsp-inlay-hints-mode)
              ("C-c c x" . lsp-workspace-restart))
  :init
  (setq lsp-keymap-prefix "C-c l"          ; keep `s-l' and `C-c c' free
        ;; Load only the clients this configuration supports.  This keeps the
        ;; first start lean, registers lsp-pyright (whose autoloads do not
        ;; require the client), and avoids the ccls C/C++ client shadowing
        ;; clangd.
        lsp-client-packages '(lsp-clangd lsp-go lsp-rust lsp-pylsp lsp-pyright)
        lsp-session-file (expand-file-name "var/lsp-session-v1" user-emacs-directory)
        lsp-request-while-no-input-may-block nil ; candidates never block input
        lsp-completion-provider :none       ; Company reads the native CAPF
        lsp-diagnostics-provider :flymake   ; Flymake, never Flycheck
        lsp-enable-on-type-formatting nil   ; no on-type edits (RET between braces)
        lsp-before-save-edits nil           ; no server edits before saving
        lsp-format-buffer-on-save nil
        lsp-fix-all-on-save nil
        lsp-enable-suggest-server-download nil ; never auto-install servers
        lsp-log-io nil                      ; keep IO logging off for good
        lsp-auto-guess-root t               ; no interactive project-root prompt
        lsp-warn-no-matched-clients nil     ; stay quiet and editable with no server
        lsp-keep-workspace-alive nil        ; stop the server with its last buffer
        lsp-enable-file-watchers nil        ; avoid large repository watch prompts
        lsp-enable-links nil                ; no documentLink request per idle
        lsp-enable-text-document-color nil  ; no documentColor per buffer change
        lsp-enable-dap-auto-configure nil   ; nothing here debugs through dap-mode
        lsp-signature-auto-activate nil     ; keep signature help on demand
        lsp-enable-symbol-highlighting nil
        lsp-headerline-breadcrumb-enable nil
        lsp-modeline-code-actions-enable nil
        lsp-modeline-diagnostics-enable nil
        lsp-modeline-workspace-status-enable nil
        lsp-lens-enable nil
        lsp-semantic-tokens-enable nil
        lsp-idle-delay 0.5)
  :config
  (my/lsp-configure-clients)
  (when (fboundp 'which-key-add-key-based-replacements)
    (which-key-add-key-based-replacements "C-c l" "LSP")))

(use-package consult-lsp
  :if (or (locate-library "consult-lsp") use-package-always-ensure)
  :commands (consult-lsp-symbols consult-lsp-file-symbols consult-lsp-diagnostics)
  :custom
  (consult-lsp-min-query-length 1))

(defun my/lsp-workspace-symbol ()
  "Search workspace symbols via `consult-lsp-symbols' or `xref-find-apropos'."
  (interactive)
  (unless (and (bound-and-true-p lsp-managed-mode)
               (lsp-feature? "workspace/symbol"))
    (user-error "Current LSP workspace does not support workspace/symbol"))
  (if (commandp 'consult-lsp-symbols)
      (let ((origin (point-marker))
            selected)
        (unwind-protect
            (setq selected (call-interactively #'consult-lsp-symbols))
          (if selected
              (progn
                (require 'xref)
                (xref-push-marker-stack origin))
            (set-marker origin nil))))
    (call-interactively #'xref-find-apropos)))

(provide 'init-lsp)
;;; init-lsp.el ends here
