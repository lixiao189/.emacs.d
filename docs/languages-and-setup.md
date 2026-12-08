# 环境、部署与语言支持

本页承接环境依赖、首次部署、多语言配置、启动实测与常见问题。快捷键见 [`keybindings.md`](keybindings.md)，开发验证流程见 [`verification.md`](verification.md)。

## 环境依赖

- Homebrew tap `d12frosted/emacs-plus` 的 `emacs-plus@31`，目标版本 GNU Emacs 31.1，包含 `NATIVE_COMP`、`TREE_SITTER`、`MODULES` 和 `NS`。
- GUI 首选字体 `Maple Mono NF CN`，字号 14 pt。缺失时尝试 `JetBrainsMono Nerd Font Mono`，中文字形可用 `PingFang SC` 补齐。两款等宽字体都缺失时沿用 Emacs 默认等宽字体。
- `rg` 用于 Consult 内容搜索，`fd` 用于 `consult-fd`，`git` 用于版本控制与拉取语法源码。安装语法库需要 C/C++ 工具链，macOS 可用 Xcode Command Line Tools。`cmake`、`libtool` 用于 Vterm 模块构建。
- LSP 和格式化工具按语言安装。C/C++ 使用 `clangd`、`clang-format`，Python 使用 `ty`、`ruff`，Go 使用 `gopls`、`goimports` 和 Go 工具链提供的 `gofmt`，Rust 使用 `rust-analyzer`、`rustfmt` 和 Cargo，运行 Clippy 还需 `clippy` 组件。

```sh
brew tap d12frosted/emacs-plus
brew install emacs-plus@31 ripgrep fd git cmake libtool
```

## 首次部署与维护

1. 将仓库检出到 `~/.emacs.d`。已有配置时，可以先从其他检出目录试用，在仓库根目录运行 `emacs --init-directory "$PWD"`。
2. 第一次打开 Emacs 可以先离线使用内置主题与基础编辑。准备安装时运行 `M-x my/bootstrap-packages`。该命令刷新包源、安装缺少的配置包并刷新 quickstart。完成后重启 Emacs。
3. 运行 `M-x my/treesit-install-all-grammars` 安装缺少的语法库，再用 `M-x my/treesit-status` 查看 ABI 范围和各语法库状态。安装命令会刷新已启用的模式，已打开的文件可重新打开以应用模式选择。
4. 手动安装、删除或更新包后，运行 `M-x my/update-package-quickstart` 并重启。`M-x my/reload-init` 会重读入口和 Custom，已经由 `require` 加载的模块仍留在会话中。

如需启用 `use-package` 的安装路径，可用 `EMACS_BOOTSTRAP=1 emacs` 启动安装会话，按需触发对应功能，再刷新 quickstart。普通启动时取消该环境变量。

## 多语言支持

| 语言 | 语法模式与回退 | Eglot 服务器 | Apheleia 格式化 | 项目与编译入口 |
| --- | --- | --- | --- | --- |
| C/C++ | `c-ts-mode` / `c++-ts-mode`（C 4 空格，C++ 2 空格），回退到 `c-mode` / `c++-mode` | `clangd`，开启后台索引和 clang-tidy | `clang-format` | `C-c c o` 切换头文件与源文件，`C-x p c` 项目编译 |
| Python | `python-ts-mode`，回退到 `python-mode` | 依次尝试 `ty server`、`basedpyright-langserver --stdio`、`pyright-langserver --stdio`、`pylsp` | Ruff 先整理导入，再运行格式化 | `pyproject.toml` 可标记项目根，`C-x p c` 项目编译 |
| Go | `go-ts-mode`，缺语法时用可用的 `go-mode` 或 `prog-mode`。`go-mod-ts-mode` 需要 `gomod` 语法 | `gopls` | 优先 `goimports`，否则 `gofmt`。启用 Apheleia 时，本地未缩窄缓冲区在写盘前同步格式化 | `go.mod`、`go.work` 可标记项目根，`C-x p c` 项目编译 |
| Rust | `rust-ts-mode`，缺语法时用可用的 `rust-mode` 或 `prog-mode` | `rust-analyzer`，启用全部 Cargo features 并用 Clippy 检查 | `rustfmt`，通过离线 Cargo metadata 读取 crate 或 workspace 继承的 edition。无父级 `Cargo.toml` 时用 `2024` | `Cargo.toml` 可标记项目根。`rust-ts-mode` 的 `C-c c b` / `T` / `l` 分别运行 Cargo check / test / clippy |

Eglot 自动启动只挂在上述语言的源码模式。缓冲区须访问本地文件，且 `buffer-size` 不超过 `2 × 1024 × 1024`。连接为异步，超时 30 秒。Python 会选取最近一个带可执行 `.venv/bin/python` 的父目录，把该虚拟环境加入当前缓冲区的可执行文件搜索路径。Project 还识别 `.project`，项目切换菜单可查找文件、搜索项目、打开 Magit、终端或 Dired。

## 启动实测

Apple M5、macOS、GNU Emacs 31.1，使用隔离配置目录和 `TERM=vt100` 的 `emacs -nw`。每次创建新进程，带包测试复用已生成的 quickstart 和原生编译缓存。以下数字以秒计。

| 配置 | `emacs-init-time` | `startup-elapsed` | `gcs-done` |
| --- | ---: | ---: | ---: |
| 带包，第 1 次 | 0.241 | 0.400 | 2 |
| 带包，第 2 次 | 0.234 | 0.388 | 2 |
| 带包，第 3 次 | 0.233 | 0.388 | 2 |
| 空 `elpa/`，禁止网络 | 0.180 | 0.220 | 1 |

带包的三次空白启动均未载入 Eglot、Magit、Vterm、Treemacs、Dashboard、Consult、Corfu 和 Apheleia，延迟加载核查输出 `Deferred features loaded: nil`。空包测试验证了内置主题回退、Go 基础模式以及 `.gz` 和 TRAMP 文件名处理器。用 `*Messages*` 中的 `Emacs startup` 行查看本机数据。GUI、字体和首次编译成本会随环境变化。

## 常见问题

- **主题或插件快捷键不可用**。缺少 `doom-themes` 时使用 `modus-vivendi-tinted`。运行 `M-x my/bootstrap-packages`，等待安装完成后重启。图标显示为空框时检查 Nerd Font 是否已安装。
- **文件进入传统模式或 `prog-mode`**。运行 `M-x my/treesit-status` 检查语法库。Markdown 同时需要 `markdown` 和 `markdown-inline`，否则使用 `text-mode`。超出 `treesit-max-buffer-size` 的缓冲区也会回退。Emacs 在适用的语法自动安装路径上采用询问策略。
- **服务器或格式化器未启动**。在对应缓冲区用 `M-: (executable-find "工具名")` 检查 Emacs 的搜索路径。图形或 daemon 会话在 emacs-plus 未注入路径时可用 `exec-path-from-shell`。Eglot 连接可用 `M-x eglot` 检查。
- **Vterm 首次打开提示编译**。准备好本机编译依赖后同意提示，或运行 `M-x vterm-module-compile`。Vterm 默认底部侧窗占约 30% 高度，裸 `<escape>` 会传给终端。
- **普通启动停在包安装**。检查启动环境中的 `EMACS_BOOTSTRAP`，正常使用时取消设置。若包已更新，刷新 quickstart 后再启动。
