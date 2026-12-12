;;; init-treesit.el --- Native Tree-sitter setup -*- lexical-binding: t; -*-

(eval-when-compile
  (when (bound-and-true-p byte-compile-current-file)
    (require 'cl-lib)
    (require 'treesit)))

(declare-function markdown-ts-mode "markdown-ts-mode")
(defvar hs-find-block-beginning-function)
(defvar my--treesit-initialized nil
  "Non-nil once Tree-sitter options and enabled modes have been configured.")

(defconst my/treesit-language-source-alist
  '((c "https://github.com/tree-sitter/tree-sitter-c"
       :commit "3aa2995549d5d8b26928e8d3fa2770fd4327414e")
    (cpp "https://github.com/tree-sitter/tree-sitter-cpp"
         :commit "f41b4f66a42100be405f96bdc4ebc4a61095d3e8")
    (python "https://github.com/tree-sitter/tree-sitter-python"
            :commit "bffb65a8cfe4e46290331dfef0dbf0ef3679de11")
    (go "https://github.com/tree-sitter/tree-sitter-go"
        :commit "12fe553fdaaa7449f764bc876fd777704d4fb752")
    (gomod "https://github.com/camdencheek/tree-sitter-go-mod"
           :commit "3b01edce2b9ea6766ca19328d1850e456fde3103")
    (rust "https://github.com/tree-sitter/tree-sitter-rust"
          :commit "18b0515fca567f5a10aee9978c6d2640e878671a")
    (cmake "https://github.com/uyha/tree-sitter-cmake"
           :commit "e409ae33f00e04cde30f2bcffb979caf1a33562a")
    (toml "https://github.com/tree-sitter-grammars/tree-sitter-toml"
          :commit "64b56832c2cffe41758f28e05c756a3a98d16f41")
    (json "https://github.com/tree-sitter/tree-sitter-json"
          :commit "4d770d31f732d50d3ec373865822fbe659e47c75")
    (yaml "https://github.com/tree-sitter-grammars/tree-sitter-yaml"
          :commit "b733d3f5f5005890f324333dd57e1f0badec5c87")
    (bash "https://github.com/tree-sitter/tree-sitter-bash"
          :commit "487734f87fd87118028a65a4599352fa99c9cde8")
    (dockerfile "https://github.com/camdencheek/tree-sitter-dockerfile"
                :commit "087daa20438a6cc01fa5e6fe6906d77c869d19fe")
    (markdown "https://github.com/tree-sitter-grammars/tree-sitter-markdown"
              :commit "413285231ce8fa8b11e7074bbe265b48aa7277f9"
              :source-dir "tree-sitter-markdown/src")
    (markdown-inline "https://github.com/tree-sitter-grammars/tree-sitter-markdown"
                     :commit "413285231ce8fa8b11e7074bbe265b48aa7277f9"
                     :source-dir "tree-sitter-markdown-inline/src"))
  "Upstream grammar revisions compatible with Emacs 31 built-in modes.")

(defconst my/treesit-mode-grammars
  '((c-ts-mode c) (c++-ts-mode cpp) (python-ts-mode python)
    (go-ts-mode go) (go-mod-ts-mode gomod) (rust-ts-mode rust)
    (cmake-ts-mode cmake) (toml-ts-mode toml) (json-ts-mode json)
    (yaml-ts-mode yaml) (bash-ts-mode bash) (dockerfile-ts-mode dockerfile)
    (markdown-ts-mode markdown markdown-inline))
  "Grammars required by each configured Tree-sitter mode.")

(defun my/treesit-refresh-enabled-modes ()
  "Enable only modes with all of their required grammars available."
  (setopt treesit-enabled-modes
          (mapcar #'car
                  (seq-filter (lambda (entry)
                                (seq-every-p #'treesit-language-available-p (cdr entry)))
                              my/treesit-mode-grammars))))

(defun my/treesit-ensure-initialized ()
  "Configure Tree-sitter options and probe grammar availability once.
Deferred out of cold startup so Emacs does not `dlopen' grammar shared
libraries until the first file mode selection or idle time."
  (unless my--treesit-initialized
    (setq my--treesit-initialized t)
    (require 'cl-lib)
    (require 'treesit)
    ;; Level 3 balances detail and fontification cost.  Set it to 4 for more detail.
    (setopt treesit-font-lock-level 3
            treesit-auto-install-grammar 'ask)
    ;; Markdown is experimental in Emacs 31 and absent from the Custom choices.
    (let* ((type (get 'treesit-enabled-modes 'custom-type))
           (choices (assq 'set (cdr type)))
           (markdown '(function-item markdown-ts-mode)))
      (when (and choices (not (member markdown choices)))
        (put 'treesit-enabled-modes 'custom-type
             (cl-subst (append choices (list markdown)) choices type :test #'eq))))
    ;; Use the upstream revisions selected by Emacs 31's built-in modes so their
    ;; queries and the grammar ABI stay compatible.
    (setopt treesit-language-source-alist my/treesit-language-source-alist)
    (my/treesit-refresh-enabled-modes)
    (add-to-list 'major-mode-remap-alist '(go-ts-mode-maybe . my/treesit-go-mode))
    (add-to-list 'major-mode-remap-alist '(rust-ts-mode-maybe . my/treesit-rust-mode))))

(defun my/treesit-set-auto-mode (set-mode &rest args)
  "Keep automatic mode selection out of Tree-sitter in oversized buffers."
  (my/treesit-ensure-initialized)
  (if (<= (position-bytes (point-max)) treesit-max-buffer-size)
      (apply set-mode args)
    (let ((major-mode-remap-alist
           (append '((go-ts-mode-maybe . my/treesit-go-fallback)
                     (rust-ts-mode-maybe . my/treesit-rust-fallback))
                   (seq-remove (lambda (entry)
                                 (or (eq (cdr entry) 'c-or-c++-ts-mode)
                                     (assq (cdr entry) my/treesit-mode-grammars)))
                               major-mode-remap-alist))))
      (apply set-mode args))))

(defun my/treesit-go-fallback ()
  "Use Go legacy mode if installed, otherwise use basic editing."
  (if (fboundp 'go-mode) (go-mode) (prog-mode)))

(defun my/treesit-rust-fallback ()
  "Use Rust legacy mode if installed, otherwise use basic editing."
  (if (fboundp 'rust-mode) (rust-mode) (prog-mode)))

(defun my/treesit-go-mode ()
  "Select Go mode according to grammar availability."
  (if (treesit-language-available-p 'go) (go-ts-mode) (my/treesit-go-fallback)))

(defun my/treesit-rust-mode ()
  "Select Rust mode according to grammar availability."
  (if (treesit-language-available-p 'rust) (rust-ts-mode) (my/treesit-rust-fallback)))

(defun my/treesit-enable-folding ()
  "Enable Hideshow in modes that set up Tree-sitter block navigation."
  (when (and (local-variable-p 'hs-find-block-beginning-function)
             (eq hs-find-block-beginning-function #'treesit-hs-find-block-beginning)
             comment-start comment-end)
    (hs-minor-mode 1)))

(defun my/treesit-schedule-init ()
  "Warm up Tree-sitter grammar availability once Emacs becomes idle."
  (run-with-idle-timer 1.0 nil #'my/treesit-ensure-initialized))

(when (and (fboundp 'treesit-available-p) (treesit-available-p))
  (add-hook 'after-change-major-mode-hook #'my/treesit-enable-folding)
  (advice-add 'set-auto-mode :around #'my/treesit-set-auto-mode)
  (autoload 'markdown-ts-mode "markdown-ts-mode" nil t)
  (add-to-list 'auto-mode-alist
               '("\\.\\(?:md\\|markdown\\)\\'" . my/treesit-markdown-mode))
  (add-hook 'emacs-startup-hook #'my/treesit-schedule-init))

(defun my/treesit-markdown-mode ()
  "Select native Markdown mode when both grammars and buffer size allow it."
  (my/treesit-ensure-initialized)
  (if (and (treesit-language-available-p 'markdown)
           (treesit-language-available-p 'markdown-inline)
           (<= (position-bytes (point-max)) treesit-max-buffer-size))
      (markdown-ts-mode)
    (text-mode)))

(defun my/treesit-install-all-grammars ()
  "Install missing grammars and summarize the outcome."
  (interactive)
  (unless (and (fboundp 'treesit-available-p) (treesit-available-p))
    (user-error "This Emacs has no Tree-sitter support"))
  (my/treesit-ensure-initialized)
  (let ((installed 0)
        (skipped 0)
        (out-dir (or (seq-find #'file-writable-p treesit-extra-load-path)
                     (locate-user-emacs-file "tree-sitter")))
        failed)
    (dolist (lang (delete-dups (mapcar #'car treesit-language-source-alist)))
      (condition-case err
          (if (treesit-language-available-p lang)
              (cl-incf skipped)
            (treesit-install-language-grammar lang out-dir)
            (if (treesit-language-available-p lang)
                (cl-incf installed)
              (push lang failed)))
        (error
         (push lang failed)
         (message "Tree-sitter %s: %s" lang (error-message-string err)))))
    (my/treesit-refresh-enabled-modes)

    (message "Tree-sitter: %d installed, %d already available, %d failed%s"
             installed skipped (length failed)
             (if failed
                 (format " (%s)" (mapconcat #'symbol-name (nreverse failed) ", "))
               ""))))

(defun my/treesit-status ()
  "Report the Tree-sitter ABI range and availability of configured grammars."
  (interactive)
  (unless (and (fboundp 'treesit-available-p) (treesit-available-p))
    (user-error "This Emacs has no Tree-sitter support"))
  (my/treesit-ensure-initialized)
  (message "%s"
           (mapconcat
            #'identity
            (cons (format "Tree-sitter ABI %d (minimum %d)"
                          (treesit-library-abi-version)
                          (treesit-library-abi-version t))
                  (mapcar (lambda (lang)
                            (format "  %-16s %s" lang
                                    (if (treesit-language-available-p lang)
                                        "available" "unavailable")))
                          (delete-dups (mapcar #'car treesit-language-source-alist))))
            "\n")))

(provide 'init-treesit)
;;; init-treesit.el ends here
