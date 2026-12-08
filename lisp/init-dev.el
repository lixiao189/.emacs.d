;;; init-dev.el --- C, C++, Python, Go and Rust development -*- lexical-binding: t; -*-

(require 'use-package)

(declare-function eglot-alternatives "eglot" (alternatives))

(defun my/eglot-ensure-maybe ()
  "Arrange automatic LSP startup for small, local files."
  (when (and buffer-file-name
             (not (file-remote-p default-directory))
             (<= (buffer-size) (* 2 1024 1024)))
    (eglot-ensure)))

(dolist (hook '(c-ts-mode-hook c++-ts-mode-hook c-mode-hook c++-mode-hook
                python-ts-mode-hook python-mode-hook go-ts-mode-hook go-mode-hook
                rust-ts-mode-hook rust-mode-hook))
  (add-hook hook #'my/eglot-ensure-maybe 90))

(use-package eglot
  :ensure nil
  :commands eglot-ensure
  :bind (:map eglot-mode-map
              ("<f12>" . xref-find-definitions)
              ("M-<f12>" . xref-find-definitions-other-window)
              ("S-<f12>" . xref-find-references)
              ("s-<f12>" . eglot-find-implementation)
              ("<f2>" . eglot-rename)
              ("M-O" . eglot-code-action-organize-imports)
              ("s-." . eglot-code-actions)
              ("C-c c a" . eglot-code-actions)
              ("C-c c O" . eglot-code-action-organize-imports)
              ("C-c c r" . eglot-rename)
              ("C-c c f" . eglot-format-buffer)
              ("C-c c d" . xref-find-definitions)
              ("C-c c R" . xref-find-references)
              ("C-c c i" . eglot-find-implementation)
              ("C-c c t" . eglot-find-typeDefinition)
              ("C-c c I" . eglot-inlay-hints-mode)
              ("C-c c x" . eglot-reconnect))
  :custom
  (eglot-autoshutdown t)
  (eglot-sync-connect nil)
  (eglot-connect-timeout 30)
  (eglot-events-buffer-config '(:size 0 :format full))
  (eglot-extend-to-xref t)
  (eglot-report-progress nil)
  ;; Servers such as clangd advertise `:documentOnTypeFormattingProvider'
  ;; with "\n" as the trigger character.  Eglot then reformats on every
  ;; RET before our own `electric-pair-local-mode'/`electric-indent-mode'
  ;; run, which rewrites `int main() {|} + RET' into `int main() {\n\n|}'
  ;; (cursor parked on the closing brace) instead of the expected indented
  ;; blank line.  Disabling on-type formatting keeps newline handling under
  ;; Emacs' electric modes; full/range formatting still works via
  ;; `eglot-format-buffer' and Apheleia.
  (eglot-ignored-server-capabilities '(:documentOnTypeFormattingProvider))
  (eglot-workspace-configuration
   '(:gopls (:usePlaceholders t :staticcheck t :completeUnimported t
             :analyses (:unusedparams t :shadow t))
     :rust-analyzer (:cargo (:features "all") :check (:command "clippy")
                     :procMacro (:enable t))))
  :config
  ;; Preserve Eglot's shared server sessions and other built-in contacts.
  (setf (alist-get '(c-mode c-ts-mode c++-mode c++-ts-mode objc-mode)
                   eglot-server-programs nil nil #'equal)
        '("clangd" "--background-index" "--clang-tidy"
          "--completion-style=detailed" "--header-insertion=iwyu"
          "--pch-storage=memory")
        (alist-get '(python-mode python-ts-mode)
                   eglot-server-programs nil nil #'equal)
        (eglot-alternatives '(("ty" "server")
                              ("basedpyright-langserver" "--stdio")
                              ("pyright-langserver" "--stdio")
                              ("pylsp")))
        (alist-get '(go-mode go-dot-mod-mode go-dot-work-mode go-ts-mode
                            go-mod-ts-mode go-work-ts-mode)
                   eglot-server-programs nil nil #'equal)
        '("gopls")
        (alist-get '(rust-ts-mode rust-mode)
                   eglot-server-programs nil nil #'equal)
        '("rust-analyzer")))

(declare-function consult-flymake "consult-flymake")
(declare-function flymake-show-buffer-diagnostics "flymake")

(defun my/flymake-diagnostics ()
  "Show diagnostics for the current buffer."
  (interactive)
  (call-interactively (if (fboundp 'consult-flymake)
                          #'consult-flymake
                        #'flymake-show-buffer-diagnostics)))

(use-package flymake
  :ensure nil
  :bind (:map flymake-mode-map
              ("<f8>" . flymake-goto-next-error)
              ("S-<f8>" . flymake-goto-prev-error)
              ("s-M" . my/flymake-diagnostics)
              ("C-c c n" . flymake-goto-next-error)
              ("C-c c p" . flymake-goto-prev-error)
              ("C-c c e" . my/flymake-diagnostics))
  :custom
  (flymake-fringe-indicator-position 'right-fringe)
  (flymake-no-changes-timeout 0.5))

(use-package eldoc
  :ensure nil
  :defer t
  :custom
  (eldoc-echo-area-use-multiline-p nil)
  (eldoc-idle-delay 0.3))

(use-package eldoc-box
  :if (or (locate-library "eldoc-box") use-package-always-ensure)
  :commands (eldoc-box-help-at-point eldoc-box-hover-mode)
  :bind ("C-c c h" . eldoc-box-help-at-point))

(defun my/rustfmt-edition ()
  "Read the current crate's effective edition, including workspace inheritance."
  (if-let* ((root (locate-dominating-file default-directory "Cargo.toml")))
      (let ((manifest (file-truename (expand-file-name "Cargo.toml" root)))
            (default-directory root))
        (with-temp-buffer
          (unless (eq 0 (process-file "cargo" nil '(t nil) nil
                                      "metadata" "--offline" "--no-deps"
                                      "--format-version" "1"
                                      "--manifest-path" manifest))
            (user-error "Cargo could not read the edition from %s" manifest))
          (goto-char (point-min))
          (let* ((packages (plist-get (json-parse-buffer :object-type 'plist)
                                      :packages))
                 (package (seq-find (lambda (entry)
                                     (file-equal-p (plist-get entry :manifest_path)
                                                   manifest))
                                   packages)))
            (or (plist-get package :edition)
                (user-error "No crate found for %s" manifest)))))
    "2024"))

(defun my/go-formatter ()
  "Choose the available Go formatter in the current environment."
  (if (executable-find "goimports" t) "goimports" "gofmt"))

(defun my/go-format-before-save ()
  "Apply the Go formatter in memory before the single file write."
  (when (and buffer-file-name
             (not (file-remote-p default-directory))
             (not (buffer-narrowed-p)))
    (when-let* ((program (executable-find (my/go-formatter))))
      (let ((output (generate-new-buffer " *go-format*"))
            (coding-system-for-read 'utf-8-unix)
            (coding-system-for-write 'utf-8-unix))
        (unwind-protect
            (if (eq 0 (call-process-region (point-min) (point-max) program
                                           nil (list output nil)))
                (replace-region-contents (point-min) (point-max) output)
              (message "%s failed; saving without formatting" program))
          (kill-buffer output))))))

(defun my/go-configure-format-on-save ()
  "Use Go's synchronous save path when Apheleia mode is enabled."
  (when (derived-mode-p 'go-ts-mode 'go-mode)
    (remove-hook 'after-save-hook #'apheleia-format-after-save t)
    (if apheleia-mode
        (add-hook 'before-save-hook #'my/go-format-before-save 90 t)
      (remove-hook 'before-save-hook #'my/go-format-before-save t))))

(use-package apheleia
  :if (or (locate-library "apheleia") use-package-always-ensure)
  :hook (apheleia-mode . my/go-configure-format-on-save)
  :bind (("C-c c F" . apheleia-format-buffer)
         ("C-c t f" . apheleia-mode))
  :config
  ;; Reuse Apheleia's formatter recipes, including file-aware Ruff and Clang.
  (unless (assq 'ruff-isort apheleia-formatters)
    (setf (alist-get 'ruff-isort apheleia-formatters)
          '("ruff" "check" "--select" "I" "--fix-only" "--silent"
            "--stdin-filename" filepath "-")))
  (setf (alist-get 'rustfmt apheleia-formatters)
        '("rustfmt" "--quiet" "--emit" "stdout" "--edition" (my/rustfmt-edition))
        (alist-get 'my-go-format apheleia-formatters) '((my/go-formatter))
        (alist-get 'c-ts-mode apheleia-mode-alist) 'clang-format
        (alist-get 'c++-ts-mode apheleia-mode-alist) 'clang-format
        (alist-get 'c-mode apheleia-mode-alist) 'clang-format
        (alist-get 'c++-mode apheleia-mode-alist) 'clang-format
        (alist-get 'python-ts-mode apheleia-mode-alist) '(ruff-isort ruff)
        (alist-get 'python-mode apheleia-mode-alist) '(ruff-isort ruff)
        (alist-get 'go-ts-mode apheleia-mode-alist) 'my-go-format
        (alist-get 'go-mode apheleia-mode-alist) 'my-go-format
        (alist-get 'rust-ts-mode apheleia-mode-alist) 'rustfmt
        (alist-get 'rust-mode apheleia-mode-alist) 'rustfmt))

(defconst my/c-indent-offset 4
  "Indent step for C buffers.")

(defconst my/c++-indent-offset 2
  "Indent step for C++ buffers, matching the project's two-space style.")

(defun my/c-ts-indent-setup (offset)
  "Apply OFFSET to the current C or C++ Tree-sitter buffer.

Emacs 31 uses `c-ts-indent-offset'; `c-ts-mode-indent-offset' is only an
obsolete alias.  `tab-width' follows the offset so that tabs, should they
appear, stay one indent step wide."
  (setq-local c-ts-indent-offset offset
              tab-width offset))

(defun my/c-ts-mode-indent-setup ()
  "Indent C buffers with `my/c-indent-offset'."
  (my/c-ts-indent-setup my/c-indent-offset))

(defun my/c++-ts-mode-indent-setup ()
  "Indent C++ buffers with `my/c++-indent-offset'."
  (my/c-ts-indent-setup my/c++-indent-offset))

(defun my/c-mode-indent-setup ()
  "Indent traditional C buffers with `my/c-indent-offset'."
  (setq-local c-basic-offset my/c-indent-offset
              tab-width my/c-indent-offset))

(defun my/c++-mode-indent-setup ()
  "Indent traditional C++ buffers with `my/c++-indent-offset'."
  (setq-local c-basic-offset my/c++-indent-offset
              tab-width my/c++-indent-offset))

(use-package c-ts-mode
  :ensure nil
  :bind (:map c-ts-base-mode-map ("C-c c o" . ff-find-other-file))
  :hook ((c-ts-mode . my/c-ts-mode-indent-setup)
         (c++-ts-mode . my/c++-ts-mode-indent-setup))
  :custom
  (c-ts-indent-offset my/c-indent-offset)
  (c-ts-mode-indent-style 'bsd))

(use-package cc-mode
  :ensure nil
  :bind (:map c-mode-base-map ("C-c c o" . ff-find-other-file))
  :hook ((c-mode . my/c-mode-indent-setup)
         (c++-mode . my/c++-mode-indent-setup))
  :custom
  (c-default-style '((java-mode . "java") (awk-mode . "awk") (other . "bsd")))
  (c-basic-offset my/c-indent-offset))

(defun my/python-project-virtualenv ()
  "Use the closest project .venv in the current Python buffer."
  (unless (file-remote-p default-directory)
    (when-let* ((root (locate-dominating-file
                      default-directory
                      (lambda (dir)
                        (let ((python (expand-file-name ".venv/bin/python" dir)))
                          (and (file-regular-p python) (file-executable-p python))))))
                (venv (expand-file-name ".venv" root))
                (bin (expand-file-name "bin" venv)))
      (let* ((path (getenv "PATH"))
             (entries (and path (split-string path path-separator))))
        (setq-local python-shell-virtualenv-root venv
                    exec-path (cons bin (remove bin exec-path))
                    process-environment (copy-sequence process-environment))
        (setenv "VIRTUAL_ENV" venv)
        (setenv "PATH" (mapconcat #'identity (cons bin (remove bin entries))
                                  path-separator))))))

(use-package python
  :ensure nil
  :hook ((python-mode python-ts-mode) . my/python-project-virtualenv)
  :custom
  (python-indent-offset 4)
  (python-shell-interpreter "python3"))

(defvar go-ts-indent-offset)

(defun my/go-editing-setup ()
  "Indent with tabs in Go buffers."
  (setq-local indent-tabs-mode t
              tab-width go-ts-indent-offset))

(use-package go-ts-mode
  :ensure nil
  :hook (go-ts-mode . my/go-editing-setup)
  :custom
  (go-ts-indent-offset 4))

(defun my/rust-cargo (subcommand)
  "Run Cargo SUBCOMMAND in the directory of the nearest manifest."
  (let ((default-directory (or (locate-dominating-file default-directory "Cargo.toml")
                               (user-error "No Cargo.toml in a parent directory"))))
    (compile (concat "cargo " subcommand " --color=always"))))

(defun my/rust-cargo-check ()
  "Check the current Rust crate."
  (interactive)
  (my/rust-cargo "check"))

(defun my/rust-cargo-test ()
  "Test the current Rust crate."
  (interactive)
  (my/rust-cargo "test"))

(defun my/rust-cargo-clippy ()
  "Run Clippy for the current Rust crate."
  (interactive)
  (my/rust-cargo "clippy"))

(use-package rust-ts-mode
  :ensure nil
  :bind (:map rust-ts-mode-map
              ("C-c c b" . my/rust-cargo-check)
              ("C-c c T" . my/rust-cargo-test)
              ("C-c c l" . my/rust-cargo-clippy))
  :custom
  (rust-ts-indent-offset 4))

(use-package compile
  :ensure nil
  :hook (compilation-filter . ansi-color-compilation-filter)
  :custom
  (compilation-scroll-output 'first-error)
  (compilation-always-kill t))

(provide 'init-dev)
;;; init-dev.el ends here
