# Emacs 31 macOS 开发配置

面向 macOS 的模块化 Emacs 31 配置。使用内置 Project、Tab Bar、Tree-sitter、Eglot 和 Flymake 作为基础，通过 quickstart、启动期 GC 调整及按需加载缩短冷启动。Meow 提供模态编辑和 Leader 键，macOS `Cmd` 保留常用的编辑、导航和窗口操作。

## 目录结构

| 路径 | 内容 |
| --- | --- |
| `early-init.el` | 首帧默认值、GC、文件名处理器和包激活策略 |
| `init.el` | 模块入口、`custom.el` 和启动计时 |
| `lisp/init-core.el` | 包安装、quickstart、编辑服务和 macOS 修饰键 |
| `lisp/init-ui.el` | 字体、主题、模式栏、标签栏和 Dashboard |
| `lisp/init-editor.el` | Meow、Leader、Cmd 快捷键和 EditorConfig |
| `lisp/init-completion.el` | Vertico、Consult、Embark、Corfu 和 Yasnippet |
| `lisp/init-tools.el` | Vterm、Treemacs、Git 和项目工具 |
| `lisp/init-treesit.el` | Tree-sitter 语法安装、状态、主模式选择和回退 |
| `lisp/init-dev.el` | Eglot、诊断、格式化和语言专用命令 |
| `elpa/`、`var/`、`tree-sitter/` | 本机包、缓存及运行状态、编译后的语法库 |
| `custom.el`、`etc/yasnippet/snippets/` | 本机 Custom 设置、可自行维护并提交的片段目录 |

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

## 快捷键

`Cmd` 在 macOS GUI 中映射为 Emacs 的 `s-`。大写键表示同时按下 Shift。插件快捷键要求相关包已安装，模式专用键在对应模式中生效。

### Meow

| 键或状态 | 操作 |
| --- | --- |
| Normal `h` / `j` / `k` / `l` | 左、下、上、右，使用大写键扩展选区 |
| Normal `i` / `a`，Insert `<escape>` | 在光标处插入或向后追加，从 Insert 返回 Normal。Vterm 的裸 `<escape>` 交给终端 |
| Normal `w` / `x` / `y` / `p` / `u` | 选词、选行、复制、粘贴、撤销 |
| Motion `j` / `k` | 向下或向上移动。Dashboard、Treemacs、Magit 状态、帮助和编译缓冲区默认使用 Motion |
| `SPC ?` / `SPC /` | Meow 键位表、查询 Keypad 键 |
| `SPC f` / `b` / `p` | 打开文件、切换缓冲区、打开与 `C-x p` 相同的项目菜单 |
| `SPC s` / `l` / `e` | 用 ripgrep 搜索、搜索当前缓冲区、显示光标处文档 |
| `SPC m` / `o` / `t` | Magit 状态、Treemacs、Vterm |
| `SPC c` / `SPC x` / `SPC h` | Keypad 输入 `C-c` / `C-x` / `C-h` 前缀并继续组合，例如 `SPC x f` 对应 `C-x C-f` |

### macOS Cmd

| 键 | 操作 |
| --- | --- |
| `Cmd+S`、`Cmd+Z`、`Cmd+Shift+Z` | 保存、撤销、重做 |
| `Cmd+C/V/X/A` | 复制、粘贴、剪切、全选 |
| `Cmd+P`、`Cmd+Shift+P` | 查找项目文件、运行 `M-x` |
| `Cmd+F`、`Cmd+Shift+F` | `consult-line`、`consult-ripgrep` |
| `Cmd+/`、`Cmd+=/-/0`、`Cmd+.` | 注释行、增大/缩小/重置缓冲区字号、Embark 智能操作 |
| `Cmd+J`、`Cmd+B` | 切换项目终端、打开文件树 |
| `Cmd+T/W/1–9`、`Cmd+{/}` | 新建/关闭/选择指定标签、切换到上一个或下一个标签 |

### 代码、Git 与工具前缀

| 键 | 操作 |
| --- | --- |
| `C-c c a` / `O` / `r` / `f` | Eglot 代码操作、整理导入、重命名、LSP 格式化 |
| `C-c c d` / `R` / `i` / `t` | 查找定义、引用、实现、类型定义 |
| `C-c c I` / `x` | 切换 Eglot inlay hints、重新连接 |
| `C-c c n` / `p` / `e` / `h` | 下一条/上一条 Flymake 诊断、当前缓冲区诊断、Eldoc Box 文档 |
| `C-c c F`、`C-c t f` | 用 Apheleia 手动格式化、切换 Apheleia 模式 |
| `C-c g g` / `d` / `f`，`C-x g` | Magit 状态/命令菜单/文件菜单，`C-x g` 也打开状态 |
| `C-c g n` / `p` / `r` / `s` / `=` | 下一处/上一处改动、还原、暂存、查看改动块 |
| `C-c t t` / `c`，`C-c o p` / `P` | 切换 Vterm/按目录打开 Vterm，打开 Treemacs/选中文件树窗口 |
| `C-x p f` / `c` | 查找项目文件、项目编译 |

## 多语言支持

| 语言 | 语法模式与回退 | Eglot 服务器 | Apheleia 格式化 | 项目与编译入口 |
| --- | --- | --- | --- | --- |
| C/C++ | `c-ts-mode` / `c++-ts-mode`，回退到 `c-mode` / `c++-mode` | `clangd`，开启后台索引和 clang-tidy | `clang-format` | `C-c c o` 切换头文件与源文件，`C-x p c` 项目编译 |
| Python | `python-ts-mode`，回退到 `python-mode` | 依次尝试 `ty server`、`basedpyright-langserver --stdio`、`pyright-langserver --stdio`、`pylsp` | Ruff 先整理导入，再运行格式化 | `pyproject.toml` 可标记项目根，`C-x p c` 项目编译 |
| Go | `go-ts-mode`，缺语法时用可用的 `go-mode` 或 `prog-mode`。`go-mod-ts-mode` 需要 `gomod` 语法 | `gopls` | 优先 `goimports`，否则 `gofmt`。启用 Apheleia 时，本地未缩窄缓冲区在写盘前同步格式化 | `go.mod`、`go.work` 可标记项目根，`C-x p c` 项目编译 |
| Rust | `rust-ts-mode`，缺语法时用可用的 `rust-mode` 或 `prog-mode` | `rust-analyzer`，启用全部 Cargo features 并用 Clippy 检查 | `rustfmt`，通过离线 Cargo metadata 读取 crate 或 workspace 继承的 edition。无父级 `Cargo.toml` 时用 `2024` | `Cargo.toml` 可标记项目根。`rust-ts-mode` 的 `C-c c b` / `T` / `l` 分别运行 Cargo check / test / clippy |

Eglot 自动启动只挂在上述语言的源码模式。缓冲区须访问本地文件，且 `buffer-size` 不超过 `2 × 1024 × 1024`。连接为异步，超时 30 秒。Python 会选取最近一个带可执行 `.venv/bin/python` 的父目录，把该虚拟环境加入当前缓冲区的可执行文件搜索路径。Project 还识别 `.project`，项目切换菜单可查找文件、搜索项目、打开 Magit、终端或 Dired。

## 启动实测

Apple M5、macOS、GNU Emacs 31.1，使用隔离配置目录和 `TERM=vt100` 的 `emacs -nw`。每次创建新进程，带包测试复用已生成的 quickstart 和原生编译缓存。以下数字以秒计。

| 配置 | `emacs-init-time` | `startup-elapsed` | `gcs-done` |
| --- | ---: | ---: | ---: |
| 带包，第 1 次 | 0.277 | 0.450 | 2 |
| 带包，第 2 次 | 0.259 | 0.403 | 2 |
| 带包，第 3 次 | 0.292 | 0.461 | 2 |
| 空 `elpa/`，禁止网络 | 0.190 | 0.235 | 1 |

带包的三次空白启动均未载入 Eglot、Magit、Vterm、Treemacs、Dashboard、Consult、Corfu 和 Apheleia。空包测试验证了内置主题回退、Go 基础模式以及 `.gz` 和 TRAMP 文件名处理器。用 `*Messages*` 中的 `Emacs startup` 行查看本机数据。GUI、字体和首次编译成本会随环境变化。

## 常见问题

- **主题或插件快捷键不可用**。缺少 `doom-themes` 时使用 `modus-vivendi-tinted`。运行 `M-x my/bootstrap-packages`，等待安装完成后重启。图标显示为空框时检查 Nerd Font 是否已安装。
- **文件进入传统模式或 `prog-mode`**。运行 `M-x my/treesit-status` 检查语法库。Markdown 同时需要 `markdown` 和 `markdown-inline`，否则使用 `text-mode`。超出 `treesit-max-buffer-size` 的缓冲区也会回退。Emacs 在适用的语法自动安装路径上采用询问策略。
- **服务器或格式化器未启动**。在对应缓冲区用 `M-: (executable-find "工具名")` 检查 Emacs 的搜索路径。图形或 daemon 会话在 emacs-plus 未注入路径时可用 `exec-path-from-shell`。Eglot 连接可用 `M-x eglot` 检查。
- **Vterm 首次打开提示编译**。准备好本机编译依赖后同意提示，或运行 `M-x vterm-module-compile`。Vterm 默认底部侧窗占约 30% 高度，裸 `<escape>` 会传给终端。
- **普通启动停在包安装**。检查启动环境中的 `EMACS_BOOTSTRAP`，正常使用时取消设置。若包已更新，刷新 quickstart 后再启动。
