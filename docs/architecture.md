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

稳态阈值为 96 MiB，`gc-cons-percentage` 为 0.1。[阈值实测](verification.md#补全与语言服务回归真实按键)记录了重绘延迟和内存开销。空闲延迟取上次 GC 耗时的 100 倍，限制在 15–60 秒。保持 15 秒下限。minibuffer 活跃时跳过回收并保留上次测量值。

回调通过 `timer-set-idle-time` 和 `timer-activate-when-idle` 重排同一个单次计时器，避免每键分配。回调内必须传 `DONT-WAIT=nil`，否则同一段空闲可能反复触发全量回收。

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

- `lsp-completion-provider` 为 `:none`。Corfu 使用原生 CAPF，保持独占。设为 `:exclusive no` 会让 `completion--capf-wrapper` 反复探测补全表，重复请求并使 `:exit-function` 的 marker 失效。
- 自动触发时，`corfu-auto--complete-deferred` 绑定 `non-essential`，缓存未命中就异步请求，已有弹窗先过滤旧候选。同一修改版本和光标位置只保留一个在途请求。回调用对象身份区分同位置的重试，过期回调不能清除新请求。对于 `isIncomplete`，版本和位置都未变化才接收。
- LSP 缓冲区输入 1 字符后等待 10 ms，普通缓冲区输入 2 字符后等待 250 ms。空前缀只接受紧邻光标的触发符，避免将右括号前的引号误判为触发符。局部 `completion-ignore-case` 为 `t`。
- Corfu 用子 frame 保留行号栏。预选首项，关闭自动预览，精确匹配仍显示。弹窗外 `TAB` 只缩进，候选文档按键查看。详见[快捷键](keybindings.md)。
- LSP 不接管当前位置时由 Cape 回退。`cape-dabbrev` 只扫描当前缓冲区。大文件用带标签的 `with-restriction` 限制搜索范围，防止内部 `widen` 解除限制。

## 语言服务与格式化

LSP 在支持的本地源码缓冲区按需启动，关闭 IO 日志、文件监听、文档链接、文档颜色、按键触发格式化、缩进接管、LSP 折叠、保存前编辑和保存时格式化，避免空闲与每次改动反复查询服务器。`LSP_USE_PLISTS` 由 `early-init.el` 设为 `"true"`，`lsp-protocol` 在字节编译时读取它，值必须与 lsp 包的编译方式一致：改动它须删除 `elpa/lsp-mode-*`、由经过 `early-init.el` 的会话重装，并清空 `eln-cache` 与 `var/eln-cache`。`tests/lsp-corfu-test.el` 不加载 `early-init.el`，因此自行设置同一变量。

Go 启用 Apheleia 时由缓冲区局部 `before-save-hook` 在内存中同步格式化，随正常保存单次写盘，并移除 `apheleia-format-after-save` 以避免竞争。保存时自动格式化默认关闭（不在 `prog-mode` 挂 `apheleia-mode`），`my/format-buffer` 用 `locate-library` 加 `(require 'apheleia nil t)` 惰性加载。Rust `rustfmt` 通过离线 Cargo metadata 读取 crate 的有效 edition，涵盖 workspace 继承；只有找不到父目录 `Cargo.toml` 时用 `2024`。

## 字体与图标

图标统一使用 `nerd-icons`，不引入 `all-the-icons`。Dired 图标由 `nerd-icons-dired` 在 `dired-mode-hook` 挂载，以 overlay 的 `after-string` 显示，不改写缓冲区文本，因此 `dired-get-filename`、标记与 Wdired 行为不变。图标码位必须由只含图标的 `Symbols Nerd Font Mono` 渲染：`my/setup-fonts` 通过前置 `my/nerd-icon-char-ranges`（仅 `nerd-icons` 使用的私用区码位）的 fontset 映射实现，并同步 `nerd-icons-font-family`。GUI 正文与 `han` 首选 `Maple Mono NF CN`，缺失时正文回退 `SF Mono`、`Menlo`，`han` 回退 `PingFang SC`；每个图形 frame（含 daemon 新建 frame）都重新应用。

字体缺失时只允许 `my/ensure-nerd-icon-font` 补装：限交互式图形 frame、`locate-library` 命中 `nerd-icons`、字体已存在时不 `require`、单会话防重入，并用 `condition-case` 包住安装调用，保证离线启动从不报错。

## 界面与工具约定

`diff-hl` 在 GUI 用左 fringe、TTY 用 margin，本地异步刷新：上一组结果读完后再启动排队的刷新，防止复用同一输出缓冲区时标记错位。`flymake` 用右 fringe。`vterm-mode` 用缓冲区局部 emulation map 把裸 `<escape>` 交给 `vterm-send-escape`，并关闭行号、`hl-line` 与 `show-paren` 装饰。

`Cmd+W` 保护 `init-editor` 中的 `my/internal-buffer-names`。Consult 默认隐藏这些日志及包状态缓冲区，可用 `< SPC` 或 `C-x C-b` 找回。Centaur Tabs 通过 `my/editor-buffer-p` 只显示文件和新建的 `untitled` 缓冲区。

首次 `set-auto-mode`、Markdown 回退、语法状态或安装命令、启动后空闲时，`my/treesit-ensure-initialized` 检查各模式需要的全部语法库，写入 `treesit-enabled-modes`。保留缺库和超大缓冲区回退。Markdown 优先用 `gfm-mode`，缺包时仅在大小允许且两套语法齐全时使用 `markdown-ts-mode`，否则用 `text-mode`。

Markdown 侧边预览优先用 WebKit，不可用时回退 EWW。缓冲区公式扫描跳到定界符，跳过代码块和行内代码。渲染结果按内容、样式和后端哈希缓存在 `var/markdown-math-cache/`。

## 验证

自动门禁与需人工确认的场景见 [`verification.md`](verification.md)。
