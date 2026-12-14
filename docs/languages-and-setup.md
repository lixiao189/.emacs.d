# 环境、部署与语言支持

本页承接环境依赖、首次部署、多语言配置、启动实测与常见问题。快捷键见 [`keybindings.md`](keybindings.md)，开发验证流程见 [`verification.md`](verification.md)。

## 环境依赖

- Homebrew tap `d12frosted/emacs-plus` 的 `emacs-plus@31`，目标版本 GNU Emacs 31.1，包含 `NATIVE_COMP`、`TREE_SITTER`、`MODULES` 和 `NS`。
- GUI 正文和中文首选 `Maple Mono NF CN`，正文字号 14 pt。缺失时，正文依次回退到 macOS 自带的 `SF Mono`、`Menlo`，中文使用 `PingFang SC`。系统候选也缺失时，由 Emacs 使用默认字体。
- Nerd Font 图标由只含图标的 `Symbols Nerd Font Mono` 渲染，步进宽度 1 em，避免图标被正文的窄字符格裁切。该字体缺失时，已安装 `nerd-icons` 的交互式图形会话会尝试下载到 `~/Library/Fonts`（详见常见问题），也可用 `brew install --cask font-symbols-only-nerd-font` 手动安装。
- `rg` 用于 Consult 内容搜索，`fd` 用于 `consult-fd`，`git` 用于版本控制与拉取语法源码。安装语法库需要 C/C++ 工具链，macOS 可用 Xcode Command Line Tools。`cmake`、`libtool` 用于 Vterm 模块构建。
- LSP 和格式化工具按语言安装。C/C++ 使用 `clangd`、`clang-format`，Python 使用 `pyright`（或 `basedpyright`）、`ruff`，Go 使用 `gopls`、`goimports` 和 Go 工具链提供的 `gofmt`，Rust 使用 `rust-analyzer`、`rustfmt` 和 Cargo，运行 Clippy 还需 `clippy` 组件。
- Markdown 预览与公式渲染：安装 `pandoc`（回退 `marked`、`cmark`、`multimarkdown`）用于导出 HTML5 与 MathJax 3 公式；如需在编辑器缓冲区内直接将 LaTeX 公式渲染为内联 SVG/PNG，需要 `latex`（如 TinyTeX / TeX Live）与 `dvisvgm`（或 `dvipng`，TinyTeX 可运行 `tlmgr install dvisvgm`）。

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

直接启动图形版 Emacs 时，首个窗口的宽和高各约占屏幕可用区域的 85%。可在 `early-init.el` 中调整 `initial-frame-alist` 的 `width` 和 `height`，重启后生效。

## 多语言支持

| 语言 | 语法模式与回退 | LSP Mode 服务器 | Apheleia 格式化 | 项目与编译入口 |
| --- | --- | --- | --- | --- |
| C/C++ | `c-ts-mode` / `c++-ts-mode`（C 4 空格，C++ 2 空格），回退到 `c-mode` / `c++-mode` | `clangd`，开启后台索引和 clang-tidy | `clang-format` | `C-c c o` 切换头文件与源文件，`C-x p c` 项目编译 |
| Python | `python-ts-mode`，回退到 `python-mode` | 依次尝试 `basedpyright-langserver --stdio`、`pyright-langserver --stdio`、`pylsp` | Ruff 先整理导入，再运行格式化 | `pyproject.toml` 可标记项目根，`C-x p c` 项目编译 |
| Go | `go-ts-mode`，缺语法时用可用的 `go-mode` 或 `prog-mode`。`go-mod-ts-mode` 需要 `gomod` 语法 | `gopls` | 优先 `goimports`，否则 `gofmt`。本地、未缩窄的 Go 源码缓冲区访问文件且开启 Apheleia 时，在写盘前同步格式化 | `go.mod`、`go.work` 可标记项目根，`C-x p c` 项目编译 |
| Rust | `rust-ts-mode`，缺语法时用可用的 `rust-mode` 或 `prog-mode` | `rust-analyzer`，启用全部 Cargo features 并用 Clippy 检查 | `rustfmt`，通过离线 Cargo metadata 读取 crate 或 workspace 继承的 edition。无父级 `Cargo.toml` 时用 `2024` | `Cargo.toml` 可标记项目根。`rust-ts-mode` 的 `C-c c b` / `T` / `l` 分别运行 Cargo check / test / clippy |

表格里的 Apheleia 列是可用的格式化器；保存时自动执行默认关闭，见下文「保存自动格式化」。

LSP Mode 按需启动，自动连接挂在上述语言的源码模式，只处理本地文件，缓冲区大小上限为 `2 × 1024 × 1024` 个字符。缺少对应可执行文件时仍可用本地补全和编辑。Python 会选取最近一个带可执行 `.venv/bin/python` 的父目录，并将该虚拟环境纳入当前缓冲区的可执行文件搜索路径。用 `M-x lsp` 手动连接。Project 还识别 `.project`，可通过 `C-x p p` 使用项目菜单。

`lsp-pyright` 首次加载时根据可执行文件搜索路径决定使用 basedpyright 还是 pyright；要让多个项目共用 basedpyright，把它安装在 Emacs 启动时可见的路径中。

LSP Mode 按[上游性能指南](https://emacs-lsp.github.io/lsp-mode/page/performance/)调优：进程单次读取上限 4 MB，`lsp-idle-delay` 为 0.5 秒，服务端文件监听、IO 日志、文档链接、文档颜色与 DAP 自动配置均关闭，因此空闲与每次改动都不会额外查询服务器。JSON 反序列化为 plist、稳态 GC 阈值与空闲回收的细节见[配置架构](architecture.md#垃圾回收)。连接服务器后用 `M-x lsp-doctor` 核对结果；`LSP_USE_PLISTS` 的约束见[语言服务与格式化](architecture.md#语言服务与格式化)。

### 语法诊断

LSP Mode 把语言服务器诊断交给 Flymake。图形窗口在右 fringe 显示标记。本地诊断跳转和列表见[快捷键参考](keybindings.md#lsp诊断与格式化)。

### 补全

- `prog-mode`、`shell-mode`、`eshell-mode` 和 `conf-mode` 使用 Corfu，候选窗口采用独立 child frame（不截断行号栏，GUI 与 Emacs 31 终端下均可用），样式对齐 VS Code 的建议控件（[VS Code 快速建议默认值](https://code.visualstudio.com/docs/editing/intellisense#_settings)）。LSP 补全缓冲区在停顿 10 ms、前缀达到一个字符后异步查询，触发串可跳过字符阈值，等待期间仍可继续输入；普通缓冲区用 0.25 秒和两个字符。也可用 `Option+Esc` 或 `Ctrl+Option+I` 手动调用补全。
- 首个候选默认选中，`TAB` 或 `RET` 确认，`↓`、`↑`、`C-n`、`C-p` 循环切换，`Escape` 关闭。候选文档不自动弹出：`Option+H` / `Option+D` 切换选中候选的文档弹窗，`Cmd+K Cmd+I` 看光标处符号。LSP 片段由 Yasnippet 展开，占位符用 `TAB` 跳转；服务器延迟提供的附加编辑可能在确认后异步应用。
- Cape 提供文件、当前缓冲区的单词和语言关键字。缓冲区超过 102,400 个字符时，单词补全只扫描光标前后各约 20,480 个字符，有待处理的按键时跳过扫描；`M-x cape-dabbrev` 可显式扫描全缓冲区。
- Corfu 缓冲区局部启用 `completion-ignore-case`。安装 Orderless 时，LSP 候选可用文字、前缀、首字母和 flex 匹配，例如用 `wid` 匹配 `Widget`。完整按键见[快捷键参考](keybindings.md#代码补全)。

### 代码折叠

C、C++、Python、Go、Rust、Bash、JSON、YAML 和 TOML 的 Tree-sitter 模式会自动启用 Emacs 31 内置的 Hideshow。可折叠的范围由各模式的语法节点定义，例如函数体、嵌套代码块和多行数据结构。只需安装相应的语法库。回退到传统主模式时不会自动启用 Hideshow。默认关闭行侧折叠箭头（`hs-show-indicators` 为 `nil`），避免 `jit-lock` 逐行执行 Tree-sitter 查询拖慢输入与滚动；保留全部键盘折叠操作，按键见[代码折叠](keybindings.md#代码折叠)。

### Git 差异标记

本地 Git 文件的 `diff-hl` 使用 Emacs 31 的异步差异进程。编辑时差异标记在空闲后刷新，图形窗口使用左 fringe，终端使用 margin。

### Markdown 编辑与公式渲染

安装 `brew install pngpaste` 后，在本地 Markdown 文件（`gfm-mode` 或 `markdown-mode`）中用 `Ctrl+Cmd+Shift+4` 截图到剪贴板，再按 `Cmd+V`。图片保存在文档同级的 `assets/image-*.png`，光标停在替代文本处。撤销链接会保留图片文件。无图片或缺少工具时照常粘贴文本，`C-y` 可直接粘贴文本。`C-c m y` 只粘贴图片，无图时提示。

- `.md`、`.markdown`、`.mkd`、`.mdx` 优先进入 `gfm-mode`（支持标题分级缩放、原生代码块语法高亮、隐藏链接 URL、LaTeX 数学语法高亮、自动视觉折行与括号配对）；未安装 `markdown-mode` 时自动回退到 `markdown-ts-mode` 或 `text-mode`。
- **侧边实时渲染预览（`Cmd+Shift+V` / `Cmd+K v` / `C-c m p`）**：通过 `pandoc`（`--from=gfm+tex_math_dollars --to=html5 --math-method=mathjax`，缺省回退 `marked`/`cmark`/`multimarkdown`）导出带暗色/亮色自适应 CSS 和 MathJax 3 的 HTML。Emacs GUI 启用 `XWIDGETS` 时直接在右侧分屏用内置 `xwidget-webkit` 渲染并在保存时自动刷新，终端会话回退到 EWW；`C-c m o` 可在系统默认浏览器打开。
- **缓冲区内公式渲染（`C-c m l`）**：扫描 `$...$`、`$$...$$`、`\(...\)`、`\[...\]`（自动跳过代码块与行内代码），经 `latex` + `dvisvgm`（或 `dvipng`）按当前主题前景色生成透明 SVG/PNG 并缓存在 `var/markdown-math-cache/` 中。
- `C-c m m` 切换隐藏 Markdown 语法标记，`C-c m i` 切换内联图片显示。

### 保存自动格式化

保存时自动格式化**默认关闭**。需要时用 `C-c t f` 在当前缓冲区开启 `apheleia-mode`，或用 `Option+Shift+F`、`Cmd+K Cmd+F`、`C-c c F` 手动格式化。Go 源码缓冲区开启后，缓冲区局部 `before-save-hook` 在访问本地文件且未缩窄时于内存中格式化，随正常保存写盘一次，并保持移除 `apheleia-format-after-save`。Apheleia 在首次调用其格式化入口或启用其模式时加载。

LSP Mode 默认关闭按键触发的服务器格式化、保存前编辑和保存时格式化。花括号之间按 `RET` 由 Emacs 的电动配对与缩进处理；服务器支持格式化时可显式调用 `lsp-format-buffer` 或 `lsp-format-region`。

## 启动实测

2026-12-09 在 Apple M5、macOS 27.2.1、GNU Emacs 31.1 上取样。每次从隔离配置目录启动新进程，TTY 使用 `TERM=vt100`，带包会话共用同一份生成好的 quickstart。以下时间以秒计。

| 配置 | `emacs-init-time` | `startup-elapsed` | `gcs-done` |
| --- | ---: | ---: | ---: |
| 带包 TTY，第 1 次 | 0.340 | 0.525 | 1 |
| 带包 TTY，第 2 次 | 0.318 | 0.462 | 1 |
| 带包 TTY，第 3 次 | 0.295 | 0.448 | 1 |
| 带包 GUI | 0.571 | 0.751 | 1 |
| 空 `elpa/` TTY，禁止网络 | 0.195 | 0.293 | 1 |

启动探针结束时 LSP Mode、Corfu、Cape、Yasnippet、Magit、Vterm、Treemacs、Dashboard、Consult 和 Apheleia 仍处于延迟加载状态；Orderless 随 Vertico、`nerd-icons` 可随 Doom Modeline 在 `after-init-hook` 载入。空包启动验证了内置主题回退、空包目录和 `.gz`、TRAMP 文件名处理器。用 `*Messages*` 中的 `Emacs startup` 行查看本机数据；GUI、字体和首次编译成本随环境变化。

## 常见问题

- **主题或插件快捷键不可用**。默认使用 Xcode 深色主题（`doom-xcode`），缺少 `doom-themes` 时使用 `modus-vivendi-tinted`。运行 `M-x my/bootstrap-packages`，等待安装完成后重启。图标显示为空框时检查 Nerd Font 是否已安装，参见下两条。
- **图标只显示左半边或被右侧裁切**。图标码位被映射到编程字体（0.6 em 步进宽度），字形墨迹超出步进宽度后被 Emacs 裁切。`my/setup-fonts` 在每个图形 frame 上把 `my/nerd-icon-char-ranges`（私用区码位）前置映射到 `Symbols Nerd Font Mono`，并将 `nerd-icons-font-family` 指向该字体。用 `M-: (find-font (font-spec :family "Symbols Nerd Font Mono"))` 确认字体存在。修改字体后重启，daemon 会话需要新 frame 才应用映射。
- **图标字体首次自动下载**。交互式会话在初次设置或新建图形 frame 时，若 `Symbols Nerd Font Mono` 缺失且 `nerd-icons` 已安装，`my/ensure-nerd-icon-font` 会调用 `nerd-icons-install-fonts` 下载到 `~/Library/Fonts`，每个会话最多尝试一次，成功后重新应用字体设置。下载出错时在 `*Messages*` 中记录 `Nerd Font install skipped: ...` 并继续启动；当前进程仍找不到新字体时重启 Emacs。
- **文件进入传统模式或 `prog-mode`**。运行 `M-x my/treesit-status` 检查语法库。Markdown 同时需要 `markdown` 和 `markdown-inline`，否则使用 `text-mode`。超出 `treesit-max-buffer-size` 的缓冲区也会回退。Emacs 在适用的语法自动安装路径上采用询问策略。
- **保存后代码没有变整齐**。保存时自动格式化默认关闭。用 `C-c t f` 在当前缓冲区开启 `apheleia-mode`，或按 `Option+Shift+F` / `Cmd+K Cmd+F` 手动格式化；Go 缓冲区开启后仍只写盘一次。
- **服务器或格式化器未启动**。在对应缓冲区用 `M-: (executable-find "工具名")` 检查 Emacs 的搜索路径。图形或 daemon 会话在 emacs-plus 未注入路径时可用 `exec-path-from-shell`。用 `M-x lsp` 手动连接服务器。
- **Vterm 首次打开提示编译**。准备好本机编译依赖后同意提示，或运行 `M-x vterm-module-compile`。Vterm 默认底部侧窗占约 30% 高度，裸 `<escape>` 会传给终端。
- **普通启动停在包安装**。检查启动环境中的 `EMACS_BOOTSTRAP`，正常使用时取消设置。若包已更新，刷新 quickstart 后再启动。
