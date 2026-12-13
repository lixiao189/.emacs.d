# Emacs 31 macOS 开发配置

适用于 macOS 的 Emacs 31.1，提供 VS Code 风格的 Cmd 键位，保留 Emacs 的 `C-c` 和 `C-x` 前缀。使用内置 Project、Tree-sitter 和 Flymake，按需启动 LSP Mode，由 Corfu 显示补全。

## 快速上手

1. 运行 `brew tap d12frosted/emacs-plus && brew install emacs-plus@31 ripgrep fd git cmake libtool`。检出到 `~/.emacs.d`，或先用 `emacs --init-directory "$PWD"` 试用。缺失 `Maple Mono NF CN` 时正文回退到 macOS 系统字体；交互式图形会话在缺少 `Symbols Nerd Font Mono` 时会尝试下载一次，也可用 `brew install --cask font-symbols-only-nerd-font` 预先安装。
2. 首次启动离线可用（内置主题与基础编辑）。准备安装时运行 `M-x my/bootstrap-packages`，完成后重启。
3. 运行 `M-x my/treesit-install-all-grammars` 安装语法库，用 `M-x my/treesit-status` 查看 ABI 与语法库状态。

## 核心快捷键

| 键 | 操作 |
| --- | --- |
| `Cmd+P` / `Cmd+Shift+P` | 查找项目文件 / 运行 `M-x` |
| `Cmd+左键`（`Cmd+Option+左键` / `Cmd+Shift+左键`） | 跳转定义 / 另一窗口跳转定义 / 查找引用 |
| `Cmd+F` / `Cmd+Shift+F` | 搜索当前缓冲区 / 项目 ripgrep 搜索 |
| `Cmd+S` / `Cmd+Z` / `Cmd+/` | 保存 / 撤销 / 切换当前行或选区的注释 |
| `Cmd+J` / `Cmd+B` | 切换终端 / 切换文件树 |
| `Option+Cmd+[` / `Option+Cmd+]` | 在支持的 Tree-sitter 模式中折叠 / 展开当前代码块 |
| `Cmd+W` | 优先关闭分屏，其次关闭只剩一个分屏的 tab，最后关闭当前缓冲区（含 Dired 等工具缓冲区） |

完整键位与 [Dired 文件管理](docs/keybindings.md#dired-文件管理)见快捷键参考。

## 文档

- [`docs/keybindings.md`](docs/keybindings.md)：全部 macOS Cmd 键位、鼠标跳转、`Cmd+K` 前缀、保留的 Emacs 前缀与缺包回退。
- [`docs/languages-and-setup.md`](docs/languages-and-setup.md)：环境依赖、首次部署、C/C++/Python/Go/Rust 配置、启动实测与常见问题。
- [`docs/architecture.md`](docs/architecture.md)：模块职责、补全与语言服务数据流、启动与 GC 策略。
- [`docs/verification.md`](docs/verification.md)：括号检查、临时副本 quickstart 与字节编译、空包离线验收、启动实测与场景复测。

模块分工见[配置架构](docs/architecture.md#模块职责)。`elpa/`、`var/`、`tree-sitter/` 和 `custom.el` 仅保存在本机，自定义片段可提交到 `etc/yasnippet/snippets/`。
