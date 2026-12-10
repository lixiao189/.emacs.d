;;; workspace-symbol-test.el --- Tests for Cmd+T workspace symbol jump -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'package)

(defconst my/workspace-symbol-test-root
  (file-name-directory
   (directory-file-name (file-name-directory load-file-name))))

(setenv "LSP_USE_PLISTS" "true")
(setq package-user-dir (expand-file-name "elpa" my/workspace-symbol-test-root)
      package-quickstart nil)
(package-initialize)
(add-to-list 'load-path (expand-file-name "lisp" my/workspace-symbol-test-root))

(require 'use-package)
(setq use-package-always-defer t)
(require 'init-ui)
(require 'init-editor)
(require 'init-minibuffer)
(require 'init-lsp)
(require 'consult-lsp)

(ert-deftest my/cmd-t-binds-workspace-symbol ()
  "Cmd+T is bound to `my/jump-to-workspace-symbol', not `tab-new'."
  (should (eq (keymap-global-lookup "s-t") #'my/jump-to-workspace-symbol))
  (should (eq (keymap-global-lookup "s-T") #'tab-undo))
  (should (= consult-lsp-min-query-length 1)))

(ert-deftest my/workspace-symbol-dispatch-fallbacks ()
  "Verify LSP, Consult multi-imenu, xref apropos, and imenu fallbacks."
  (let (called)
    ;; 1. LSP active with workspace/symbol
    (cl-letf (((symbol-function 'lsp-feature?) (lambda (m) (equal m "workspace/symbol")))
              ((symbol-function 'my/lsp-workspace-symbol) (lambda () (interactive) (setq called 'lsp)))
              ((symbol-function 'consult-imenu-multi) (lambda (&optional _) (interactive) (setq called 'imenu-multi)))
              ((symbol-function 'xref-find-apropos) (lambda (_) (interactive) (setq called 'apropos)))
              ((symbol-function 'imenu) (lambda (_) (interactive) (setq called 'imenu))))
      (let ((lsp-managed-mode t))
        (my/jump-to-workspace-symbol)
        (should (eq called 'lsp)))
      ;; 2. LSP inactive -> consult-imenu-multi
      (let ((lsp-managed-mode nil))
        (my/jump-to-workspace-symbol)
        (should (eq called 'imenu-multi))))
    ;; 3. No consult-imenu-multi, xref backend present -> xref-find-apropos
    (cl-letf (((symbol-function 'commandp) (lambda (fn &rest _) (not (eq fn 'consult-imenu-multi))))
              ((symbol-function 'xref-find-backend) (lambda () 'elisp))
              ((symbol-function 'xref-find-apropos) (lambda (&optional _) (interactive) (setq called 'apropos)))
              ((symbol-function 'imenu) (lambda (&optional _) (interactive) (setq called 'imenu))))
      (let ((lsp-managed-mode nil))
        (my/jump-to-workspace-symbol)
        (should (eq called 'apropos))))
    ;; 4. No consult-imenu-multi, no xref backend -> imenu
    (cl-letf (((symbol-function 'commandp) (lambda (fn &rest _) (not (eq fn 'consult-imenu-multi))))
              ((symbol-function 'xref-find-backend) (lambda () nil))
              ((symbol-function 'imenu) (lambda (&optional _) (interactive) (setq called 'imenu))))
      (let ((lsp-managed-mode nil))
        (my/jump-to-workspace-symbol)
        (should (eq called 'imenu))))))

(ert-deftest my/lsp-workspace-symbol-pushes-xref-marker-on-selection ()
  "Selecting a symbol via `consult-lsp-symbols' records the origin on the xref stack."
  (with-temp-buffer
    (insert "int main() {}\n")
    (goto-char 5)
    (let ((lsp-managed-mode t)
          pushed-marker)
      (cl-letf (((symbol-function 'lsp-feature?) (lambda (m) (equal m "workspace/symbol")))
                ((symbol-function 'xref-push-marker-stack) (lambda (&optional m) (setq pushed-marker m)))
                ((symbol-function 'consult-lsp-symbols) (lambda (&optional _) (interactive) nil)))
        (my/lsp-workspace-symbol)
        (should-not pushed-marker))
      (cl-letf (((symbol-function 'lsp-feature?) (lambda (m) (equal m "workspace/symbol")))
                ((symbol-function 'xref-push-marker-stack) (lambda (&optional m) (setq pushed-marker m)))
                ((symbol-function 'consult-lsp-symbols) (lambda (&optional _) (interactive) '(:name "main"))))
        (my/lsp-workspace-symbol)
        (should (markerp pushed-marker))
        (should (eq (marker-buffer pushed-marker) (current-buffer)))
        (should (= (marker-position pushed-marker) 5))))))

(ert-deftest my/lsp-workspace-symbol-falls-back-without-consult-lsp ()
  "Missing `consult-lsp-symbols' falls back to `xref-find-apropos'."
  (let ((lsp-managed-mode t)
        called)
    (cl-letf (((symbol-function 'lsp-feature?) (lambda (m) (equal m "workspace/symbol")))
              ((symbol-function 'commandp) (lambda (fn &rest _) (not (eq fn 'consult-lsp-symbols))))
              ((symbol-function 'xref-find-apropos) (lambda (&optional _) (interactive) (setq called 'apropos))))
      (my/lsp-workspace-symbol)
      (should (eq called 'apropos)))))

;;; workspace-symbol-test.el ends here
