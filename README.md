# Emacs 31 macOS 开发配置

面向 macOS 的模块化 Emacs 31 配置：内置 Project、Tree-sitter 和 Flymake 打底，LSP Mode 提供语言服务，Company 展示缓冲区补全，Centaur Tabs 用 Nerd Icons 显示文件标签。quickstart、启动期 GC 调整与按需加载缩短冷启动，编辑键位对齐 macOS 版 VS Code（`Cmd` 家族、`Cmd+K` 前缀、`Cmd`+鼠标左键跳转定义），同时保留 `C-c` / `C-x` 前缀。

## 目录结构

| 路径 | 内容 |
| --- | --- |
| `early-init.el` | 首帧默认值、GC、文件名处理器和包激活策略 |
| `init.el` | 模块入口、`custom.el` 和启动计时 |
| `lisp/init-core.el` | 包安装、quickstart、编辑服务和 macOS 修饰键 |
| `lisp/init-ui.el` | 字体（`Maple Mono NF CN` 正文和中文、macOS 系统字体回退、图标字体映射与缺失补装）、主题、模式栏、标签栏和 Dashboard |
| `lisp/init-editor.el` | VS Code 风格 Cmd 键位、`Cmd+K` 前缀、鼠标跳转定义、Which-Key 和 Repeat |
| `lisp/init-completion.el` | 补全配置入口，加载 minibuffer 与缓冲区补全模块 |
| `lisp/init-minibuffer.el` | Vertico、Orderless、Marginalia、Nerd Icons、Consult 和 Embark |
| `lisp/init-buffer-completion.el` | Company、Cape、Yasnippet 与 LSP CAPF 接线 |
| `lisp/init-tools.el` | Vterm、Treemacs、Diff-hl、Magit 和 Project |
| `lisp/init-treesit.el` | Tree-sitter 语法安装、状态、主模式选择、回退和代码折叠 |
| `lisp/init-dev.el` | 语言服务器、诊断、格式化和语言专用命令 |
| `lisp/init-lsp.el` | LSP Mode 的按需启动、服务器选择和键位 |
| `docs/keybindings.md` | 配置新增或覆盖的快捷键与鼠标绑定参考 |
| `docs/languages-and-setup.md` | 环境依赖、部署、多语言支持、启动实测与常见问题 |
| `docs/architecture.md` | 提交历史审计与补全模块边界 |
| `docs/verification.md` | 修改后的验证脚本与其他验收步骤 |
| `elpa/`、`var/`、`tree-sitter/` | 本机包、缓存及运行状态、编译后的语法库 |
| `custom.el`、`etc/yasnippet/snippets/` | 本机 Custom 设置、启用 `no-littering` 后可维护并提交的 Yasnippet 片段目录 |

## 快速上手

1. 运行 `brew tap d12frosted/emacs-plus && brew install emacs-plus@31 ripgrep fd git cmake libtool` 安装运行时与依赖。检出到 `~/.emacs.d`，或先用 `emacs --init-directory "$PWD"` 试用。GUI 正文与中文首选 `Maple Mono NF CN`，缺失时使用 macOS 系统字体。已安装 `nerd-icons` 的交互式图形会话会在缺少 `Symbols Nerd Font Mono` 时尝试下载一次。也可用 `brew install --cask font-symbols-only-nerd-font` 预先安装。
2. 首次启动可离线使用内置主题与基础编辑；准备安装时运行 `M-x my/bootstrap-packages`，其中包含 LSP Mode 与 Python 客户端。安装完成后重启。
3. 运行 `M-x my/treesit-install-all-grammars` 安装语法库，用 `M-x my/treesit-status` 查看 ABI 与各语法库状态。

## 核心快捷键

| 键 | 操作 |
| --- | --- |
| `Cmd+P` / `Cmd+Shift+P` | 查找项目文件 / 运行 `M-x` |
| `Cmd+左键`（`Cmd+Option+左键` / `Cmd+Shift+左键`） | 跳转定义 / 另一窗口跳转定义 / 查找引用 |
| `Cmd+F` / `Cmd+Shift+F` | 搜索当前缓冲区 / 项目 ripgrep 搜索 |
| `Cmd+S` / `Cmd+Z` / `Cmd+/` | 保存 / 撤销 / 切换当前行或选区的注释 |
| `Cmd+J` / `Cmd+B` | 切换终端 / 切换文件树 |
| `Option+Cmd+[` / `Option+Cmd+]` | 在支持的 Tree-sitter 模式中折叠 / 展开当前代码块 |
| `Cmd+W` | 优先关闭分屏，单编辑区时关闭当前标签 |

其余键位（编辑、行操作、`Cmd+K` 前缀、LSP、诊断、`C-c` / `C-x` 前缀）见 [`docs/keybindings.md`](docs/keybindings.md)。用 `C-x d` 打开目录，常见操作见 [Dired 文件管理](docs/keybindings.md#dired-文件管理)。

## 文档

- [`docs/keybindings.md`](docs/keybindings.md)：全部 macOS Cmd 键位、鼠标跳转、`Cmd+K` 前缀、保留的 Emacs 前缀与缺包回退。
- [`docs/languages-and-setup.md`](docs/languages-and-setup.md)：环境依赖、首次部署、C/C++/Python/Go/Rust 配置、启动实测与常见问题。
- [补全架构与 Git 提交审计](docs/architecture.md)
- [`docs/verification.md`](docs/verification.md)：括号检查、临时副本 quickstart 与字节编译、空包离线验收、启动实测与场景复测。
