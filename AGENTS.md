# Emacs 配置开发指南

目标运行时是 Homebrew tap `d12frosted/emacs-plus` 的 GNU Emacs 31.1 for macOS，包含 `NATIVE_COMP`、`TREE_SITTER`、`MODULES` 和 `NS`。无需为旧版 Emacs 增加兼容代码。

## 模块职责

| 文件 | 职责 |
| --- | --- |
| `early-init.el` | 启动 GC、文件名处理器、原生编译缓存、包激活和首帧默认值 |
| `init.el` | 按表中顺序加载下列七个模块，读取 `custom.el`，记录启动耗时 |
| `lisp/init-core.el` | 包安装与 quickstart、稳态 GC、macOS 修饰键和编辑基础服务 |
| `lisp/init-ui.el` | 字体、主题、模式栏、标签栏、Dashboard 和代码装饰 |
| `lisp/init-editor.el` | Meow 状态和 Leader、macOS Cmd 键、Which-Key、EditorConfig 和 Avy |
| `lisp/init-completion.el` | minibuffer 搜索与补全、Corfu、Cape 和 Yasnippet |
| `lisp/init-tools.el` | Vterm、Treemacs、Diff-hl、Magit 和 Project |
| `lisp/init-treesit.el` | 语法版本、可用性检测、安装与状态命令、主模式回退 |
| `lisp/init-dev.el` | Eglot、Flymake、Eldoc、多语言格式化与编译入口 |

## 架构不变量

- 保留 `my/restore-file-name-handlers` 在 `after-init-hook` 深度 `-99` 的恢复顺序。合并启动期间新增的处理器，并在 `recentf` 和命令行文件处理之前恢复 `.gz` 和 TRAMP 支持。
- 常规启动须离线可用。第三方包用 `locate-library` 或显式 bootstrap 条件防护，缺包时保留内置 `modus-vivendi-tinted` 与基本编辑能力。安装由 `M-x my/bootstrap-packages` 显式触发并刷新 quickstart，或在安装会话设置 `EMACS_BOOTSTRAP=1`，完成后运行 `M-x my/update-package-quickstart`。普通启动取消该环境变量。
- 保持 `use-package-always-defer t`。新增包通过命令、绑定或实际使用场景的 hook 加载，避免把功能带入冷启动。保留必要的启动组件及其加载顺序。
- 图标统一使用 `nerd-icons`，禁止引入 `all-the-icons`。GUI 的 `diff-hl` 使用左 fringe，`flymake` 使用右 fringe。TTY 的 `diff-hl` 使用 margin。
- 按 `treesit-language-available-p` 检查每个模式的全部语法库，再写入 `treesit-enabled-modes`。保留缺库和超大缓冲区回退，以及 Markdown 双语法检查。
- `vterm-mode` 默认处于 Meow Insert，并用缓冲区局部 emulation map 将裸 `<escape>` 交给 `vterm-send-escape`。
- Go 启用 Apheleia 时，由缓冲区局部 `before-save-hook` 在内存中同步格式化并随正常保存单次写盘。保留对 `apheleia-format-after-save` 的移除，避免与保存 hook 竞争。Rust `rustfmt` 通过离线 Cargo metadata 读取 crate 的有效 edition，涵盖 workspace 继承。只有找不到父目录 `Cargo.toml` 时才使用 `2024`。
- 保持 `etc/` 中手工维护的文件可追踪，例如 `etc/yasnippet/snippets/`。包、语法二进制、本地 Custom 和生成状态均由 `.gitignore` 排除。

## 修改后的验证

用目标版本的 `emacs`。从仓库根目录运行括号检查，并在临时副本中刷新 quickstart 和字节编译，保留原配置目录中的包、缓存与本地设置。

```sh
emacs -Q --batch --eval '(dolist (file (append (list "early-init.el" "init.el")
                                                (directory-files "lisp" t "[.]el$")))
  (with-temp-buffer (insert-file-contents file) (emacs-lisp-mode) (check-parens)))'

(
  set -eu
  check_dir=$(mktemp -d "${TMPDIR:-/tmp}/emacs31-check.XXXXXX")
  mkdir "$check_dir/elpa"
  cp early-init.el init.el "$check_dir/"
  cp -R lisp "$check_dir/"
  if [ -d elpa ]; then rsync -a --exclude=gnupg/ elpa/ "$check_dir/elpa/"; fi
  cd "$check_dir"
  env -u EMACS_BOOTSTRAP emacs --batch --init-directory "$check_dir" \
    -l early-init.el -l init.el -f my/update-package-quickstart
  env -u EMACS_BOOTSTRAP emacs --batch --init-directory "$check_dir" \
    -l early-init.el -l init.el -f batch-byte-compile early-init.el init.el lisp/*.el
)
```

日常包更新后在实际配置中运行 `M-x my/update-package-quickstart`，然后重启。

从仓库根目录创建独立的空包目录测试。运行以下非 batch 会话需要终端。macOS 上的 `sandbox-exec` 在该会话中禁止网络。

```sh
empty_dir=$(mktemp -d "${TMPDIR:-/tmp}/emacs31-empty.XXXXXX")
mkdir "$empty_dir/elpa"
cp early-init.el init.el "$empty_dir/"
cp -R lisp "$empty_dir/"
sandbox-exec -p '(version 1) (allow default) (deny network*)' \
  env -u EMACS_BOOTSTRAP emacs -nw --init-directory "$empty_dir" --eval \
  '(unless (and (not init-file-had-error)
                (memq (quote modus-vivendi-tinted) custom-enabled-themes)
                (find-file-name-handler "sample.gz" (quote insert-file-contents))
                (file-remote-p "/ssh:example.invalid:/tmp")
                (null (directory-files package-user-dir nil "^[^.]")))
     (error "Empty package profile failed"))'
```

检查 `*Messages*` 的启动报告。带包环境从实际配置目录进行至少三次全新进程启动，每次记录 `emacs-init-time`、`gcs-done`、`startup-elapsed`，并核查延迟加载。使用 `C-x C-c` 退出每次会话，变更启动路径时同时复测 GUI。

```sh
env -u EMACS_BOOTSTRAP emacs -nw --init-directory "$PWD" --eval \
  '(add-hook (quote emacs-startup-hook)
             (lambda ()
               (message "Deferred features loaded: %S"
                        (seq-filter (function featurep)
                                    (quote (eglot magit vterm treemacs dashboard consult corfu apheleia)))))
             95)'
```

空白启动时期望 `Deferred features loaded: nil`。涉及终端、语言或保存链路的改动，还需实际触发相应模式和命令，确认 `<escape>` 透传、缺语法回退、Go 单次写盘或 Rust workspace edition 等相关行为。
