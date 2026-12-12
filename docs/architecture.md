# 配置架构

本文描述各模块的职责与需要保持的行为约定。面向使用者的操作说明见 [`keybindings.md`](keybindings.md) 与 [`languages-and-setup.md`](languages-and-setup.md)。

## 加载顺序

`early-init.el` 负责首帧之前的一切：提高启动期 GC 阈值、清空并恢复 `file-name-handler-alist`、重定向原生编译缓存、启用 quickstart、写入首帧默认值。`init.el` 依次 `require` 七个模块，再读取 `custom.el`，最后记录启动耗时。`init-completion` 先加载 `init-minibuffer`，再加载 `init-buffer-completion`；`init-dev` 依赖 `init-lsp` 与 `init-markdown`。

## 模块职责

| 文件 | 职责 |
| --- | --- |
| `early-init.el` | 启动 GC、文件名处理器、原生编译缓存、包激活和首帧默认值 |
| `init.el` | 按顺序加载七个模块，读取 `custom.el`，记录启动耗时 |
| `lisp/init-core.el` | 包安装与 quickstart、稳态与自适应空闲 GC、macOS 修饰键和编辑基础服务 |
| `lisp/init-ui.el` | 字体、主题、模式栏、标签栏、Dashboard 和代码装饰 |
| `lisp/init-editor.el` | VS Code 风格 Cmd 键位、`Cmd+K` 前缀、Cmd+鼠标左键跳转定义、Which-Key、Repeat、EditorConfig 和 Avy |
| `lisp/init-completion.el` | 按顺序装配 minibuffer 与缓冲区补全 |
| `lisp/init-minibuffer.el` | minibuffer 搜索、匹配与候选操作 |
| `lisp/init-buffer-completion.el` | Corfu、Cape、Yasnippet 和 LSP CAPF 的缓冲区补全 |
| `lisp/init-tools.el` | Vterm、Treemacs、Dired 图标、Diff-hl、Magit 和 Project |
| `lisp/init-treesit.el` | 语法版本、可用性检测、安装与状态命令、主模式回退 |
| `lisp/init-dev.el` | 开发模块入口、Flymake、Eldoc、多语言格式化与编译 |
| `lisp/init-lsp.el` | LSP Mode 的按需启动、服务器选择和键位 |
| `lisp/init-markdown.el` | Markdown（GFM）编辑、侧边 HTML/MathJax 实时预览与 Buffer 内 LaTeX 公式渲染 |

## 启动与包管理

`my/restore-file-name-handlers` 挂在 `after-init-hook` 深度 `-99`：它合并启动期间新增的处理器，在 `recentf` 和命令行文件处理之前恢复 `.gz` 与 TRAMP 支持。这个顺序不能改动。

常规启动须离线可用。第三方包用 `locate-library` 或显式 bootstrap 条件防护，缺包时保留内置 `modus-vivendi-tinted` 与基本编辑能力。常规启动直接调用 Emacs 31 预加载的 `package-activate-all` 加载 `package-quickstart`（缺失时自动回退到扫描 `elpa/`），不加载 `package.el` 及其网络栈；仅在设置 `EMACS_BOOTSTRAP=1` 或显式调用 `M-x my/bootstrap-packages`、`M-x my/update-package-quickstart` 时按需 `(require 'package)`。安装完成后运行 `M-x my/update-package-quickstart`，普通启动取消该环境变量。

`use-package-always-defer` 保持 `t`。新增包通过命令、绑定或实际使用场景的 hook 加载，避免把功能带入冷启动。非首帧必需的基础服务与辅助模式（`global-auto-revert-mode`、`global-so-long-mode`、`savehist-mode`、`save-place-mode`、`editorconfig-mode`、`which-key-mode`、`repeat-mode`、`vertico-mode`、`marginalia-mode`）通过首次 `find-file-noselect` / minibuffer 触发或 `emacs-startup-hook` 后的短空闲计时器延迟启用；`recentf-auto-cleanup` 设为 `'never`，避免启动期同步检查历史文件路径。

## 垃圾回收

稳态阈值 96 MiB，`gc-cons-percentage` 为 0.1，空闲回收按上次实测耗时自适应：间隔等于 `my/gc-idle-delay-factor`（100）乘上次耗时，夹在 15–60 秒之间。稳态一次回收约 12–17 ms，低于 150 ms 都落在 15 秒下界，因此常规会话的回收频率与原先的固定 15 秒相同；只有大堆（实测 300 MB 堆 197 ms、455 MB 堆 291 ms）才会拉长到 20–60 秒，空闲 CPU 占用始终不超过 1%。下界不得低于原来的固定值。

回收不可中断，实测耗时就是暂停时间，可作为下次延迟。计时器在自身回调里用 `timer-set-idle-time` 与 `timer-activate-when-idle` 重排同一个对象，不使用 `run-with-idle-timer` 的 REPEAT（每段空闲只触发一次，无法跟随变化的延迟），也不挂 `post-command-hook`（会每键分配）。从空闲回调重排时 `DONT-WAIT` 必须为 `nil`，否则当前空闲已超过延迟时会在同一段空闲里立刻再次触发，形成空闲时反复全量回收的死循环。`my/collect-garbage` 在 minibuffer 活跃时既不回收也不覆盖测量值。

## 补全数据流

```mermaid
flowchart LR
    A[init-completion] --> M[init-minibuffer]
    A --> B[init-buffer-completion]
    D[开发模块] -. 按需加载 .-> L[LSP Mode]
    L --> C[completion-at-point-functions]
    B --> C
    C --> U[Corfu]
```

LSP Mode 提供原生 CAPF，`lsp-completion-provider` 为 `:none`，Corfu 直接消费标准 CAPF，Cape 提供本地回退。CAPF 保持独占（不设 `:exclusive no`）：非独占会让 `completion--capf-wrapper` 在每次取数据时探测补全表，重复请求服务器并使 `:exit-function` 使用的 marker 失效。自动候选查询由 `my/lsp-corfu-capf` 经 `lsp-request-async` 异步发起并立即返回（`corfu-auto--complete-deferred` 绑定 `non-essential` 为 `t` 区分自动与手动触发），避免慢速语言服务器（如 Python pyright 或返回 `isIncomplete` 的会话）在 `post-command-hook` 中阻塞输入；弹窗已打开时先按本地已有候选过滤，待服务器异步回包后再无缝刷新。不自动查询候选文档，文档由 `M-h`/`M-d`（`corfu-popupinfo-toggle`）与 `Cmd+K Cmd+I` 显式查看。LSP 缓冲区用 0.01 秒和 1 字符阈值，普通缓冲区用 0.25 秒和 2 字符阈值，缓冲区局部 `completion-ignore-case` 为 `t`。

Corfu 使用独立 child frame 渲染浮窗（不会像 overlay 浮窗那样截断 `display-line-numbers-mode` 行号栏，且在 macOS / Emacs 31 下具备参数 diff、几何缓存、`set-frame-size-and-position-pixelwise` 原子定位、0 秒延迟隐藏与原生 TTY child frame 支持），`corfu-preselect` 为 `'first`、`corfu-preview-current` 为 `nil`、`corfu-on-exact-match` 为 `'show`，对齐 VS Code 的预选与不自动插入。`tab-always-indent` 为 `t`：`TAB` 只缩进，不主动弹出补全（弹窗已打开时仍由 `corfu-map` 接受候选）。lsp-mode 通过向前扫描两个字符判断“由触发字符发起”，于是 `print("x")` 后再输入 `)` 会把跳过 `)` 后看到的字符串引号误当成触发字符；`my/lsp-corfu-capf` 仅在触发字符确实紧邻 point 时才保留该标记，空前缀的关键词列表因此不再弹出。`cape-dabbrev-buffer-function` 为 `#'current-buffer`，大缓冲区的扫描窗口用带标签的 `with-restriction`，确保 Emacs 内部的 `widen` 无法解除边界。

## 语言服务与格式化

LSP 在支持的本地源码缓冲区按需启动，关闭 IO 日志、文件监听、文档链接、文档颜色、按键触发格式化、缩进接管、LSP 折叠、保存前编辑和保存时格式化，避免空闲与每次改动反复查询服务器。`LSP_USE_PLISTS` 由 `early-init.el` 设为 `"true"`，`lsp-protocol` 在字节编译时读取它，值必须与 lsp 包的编译方式一致：改动它须删除 `elpa/lsp-mode-*`、由经过 `early-init.el` 的会话重装，并清空 `eln-cache` 与 `var/eln-cache`。`tests/lsp-corfu-test.el` 不加载 `early-init.el`，因此自行设置同一变量。

Go 启用 Apheleia 时由缓冲区局部 `before-save-hook` 在内存中同步格式化，随正常保存单次写盘，并移除 `apheleia-format-after-save` 以避免竞争。保存时自动格式化默认关闭（不在 `prog-mode` 挂 `apheleia-mode`），`my/format-buffer` 用 `locate-library` 加 `(require 'apheleia nil t)` 惰性加载。Rust `rustfmt` 通过离线 Cargo metadata 读取 crate 的有效 edition，涵盖 workspace 继承；只有找不到父目录 `Cargo.toml` 时用 `2024`。

## 字体与图标

图标统一使用 `nerd-icons`，不引入 `all-the-icons`。Dired 图标由 `nerd-icons-dired` 在 `dired-mode-hook` 挂载，以 overlay 的 `after-string` 显示，不改写缓冲区文本，因此 `dired-get-filename`、标记与 Wdired 行为不变。图标码位必须由只含图标的 `Symbols Nerd Font Mono` 渲染：`my/setup-fonts` 通过前置 `my/nerd-icon-char-ranges`（仅 `nerd-icons` 使用的私用区码位）的 fontset 映射实现，并同步 `nerd-icons-font-family`。GUI 正文与 `han` 首选 `Maple Mono NF CN`，缺失时正文回退 `SF Mono`、`Menlo`，`han` 回退 `PingFang SC`；每个图形 frame（含 daemon 新建 frame）都重新应用。

字体缺失时只允许 `my/ensure-nerd-icon-font` 补装：限交互式图形 frame、`locate-library` 命中 `nerd-icons`、字体已存在时不 `require`、单会话防重入，并用 `condition-case` 包住安装调用，保证离线启动从不报错。

## 界面与工具约定

`diff-hl` 在 GUI 用左 fringe、TTY 用 margin，本地异步刷新：上一组结果读完后再启动排队的刷新，防止复用同一输出缓冲区时标记错位。`flymake` 用右 fringe。`vterm-mode` 用缓冲区局部 emulation map 把裸 `<escape>` 交给 `vterm-send-escape`，并关闭行号、`hl-line` 与 `show-paren` 装饰。

缓冲区可见性由一条统一取舍决定：内部状态不 kill，只在入口处隐藏。`my/internal-buffer-names`（`init-editor`）标记 `Cmd+W` 永不关闭的日志缓存，`init-minibuffer` 把同一批名称加上 `*dashboard*`、`*lsp-*`、`*apheleia-*`、rust-analyzer 与原生编译日志写进 `consult-buffer-filter`，因此 `C-x b` 只列编辑器与工具缓冲区；这些名字仍可从 Consult 的 hidden-buffer 源（`< SPC`）和 `C-x C-b` 取回，`*Messages*`、`*Warnings*` 的历史与包状态不会被 kill 掉。Centaur Tabs 的可见标签另由 `my/editor-buffer-p`（`init-ui`）限定为文件与 `untitled` 缓冲区。

Tree-sitter 按 `treesit-language-available-p` 检查每个模式的全部语法库，再写入 `treesit-enabled-modes`；该初始化通过 `my/treesit-ensure-initialized` 延迟至首次 `set-auto-mode`、Markdown/状态/安装命令或启动后空闲时执行，避免冷启动同步加载语法动态库；保留缺库和超大缓冲区回退，以及 Markdown 双语法检查。Markdown 文件由 `my/markdown-select-mode` 优先进入 `gfm-mode`（支持标题缩放、原生代码块高亮、隐藏 URL 与数学高亮），缺包时回退至 `my/treesit-markdown-mode`（`markdown-ts-mode` 或 `text-mode`）；实时预览经 Pandoc（回退 `marked`/`cmark`/`multimarkdown`）导出暗色 CSS + MathJax 3 HTML，GUI 支持 `xwidget-internal` 时在右侧分屏用 `xwidget-webkit` 原地刷新，TTY 回退 EWW；Buffer 内公式覆盖渲染将 `latex` + `dvisvgm`/`dvipng` 产物按内容哈希缓存在 `var/markdown-math-cache/`。

## 验证

自动门禁与需人工确认的场景见 [`verification.md`](verification.md)。
