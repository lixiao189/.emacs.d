# Emacs 配置开发指南

目标运行时是 Homebrew tap `d12frosted/emacs-plus` 的 GNU Emacs 31.1 for macOS，包含 `NATIVE_COMP`、`TREE_SITTER`、`MODULES` 和 `NS`。无需为旧版 Emacs 增加兼容代码。本文件只记录开发约束；面向使用者的说明一律写入 `README.md` 和 `docs/`。

## 模块职责

| 文件 | 职责 |
| --- | --- |
| `early-init.el` | 启动 GC、文件名处理器、原生编译缓存、包激活和首帧默认值 |
| `init.el` | 按表中顺序加载七个模块，读取 `custom.el`，记录启动耗时 |
| `lisp/init-core.el` | 包安装与 quickstart、稳态与自适应空闲 GC、macOS 修饰键和编辑基础服务 |
| `lisp/init-ui.el` | 字体、主题、模式栏、标签栏、Dashboard 和代码装饰 |
| `lisp/init-editor.el` | VS Code 风格 Cmd 键位、`Cmd+K` 前缀、Cmd+鼠标左键跳转定义、Which-Key、Repeat、EditorConfig 和 Avy |
| `lisp/init-completion.el` | 按顺序装配 minibuffer 与缓冲区补全 |
| `lisp/init-minibuffer.el` | minibuffer 搜索、匹配与候选操作 |
| `lisp/init-buffer-completion.el` | Company、Cape、Yasnippet 和 LSP CAPF 的缓冲区补全 |
| `lisp/init-tools.el` | Vterm、Treemacs、Diff-hl、Magit 和 Project |
| `lisp/init-treesit.el` | 语法版本、可用性检测、安装与状态命令、主模式回退 |
| `lisp/init-dev.el` | 开发模块入口、Flymake、Eldoc、多语言格式化与编译 |
| `lisp/init-lsp.el` | LSP Mode 的按需启动、服务器选择和键位 |
| `docs/` | 使用者参考：快捷键、环境与语言支持、验证流程 |

## 架构不变量

- 保留 `my/restore-file-name-handlers` 在 `after-init-hook` 深度 `-99` 的恢复顺序。合并启动期间新增的处理器，并在 `recentf` 和命令行文件处理之前恢复 `.gz` 和 TRAMP 支持。
- 常规启动须离线可用。第三方包用 `locate-library` 或显式 bootstrap 条件防护，缺包时保留内置 `modus-vivendi-tinted` 与基本编辑能力。安装由 `M-x my/bootstrap-packages` 显式触发并刷新 quickstart，或在安装会话设置 `EMACS_BOOTSTRAP=1`，完成后运行 `M-x my/update-package-quickstart`。普通启动取消该环境变量。
- 保持 `use-package-always-defer t`。新增包通过命令、绑定或实际使用场景的 hook 加载，避免把功能带入冷启动。保留必要的启动组件及其加载顺序。
- `init-completion` 先加载 `init-minibuffer`，再加载 `init-buffer-completion`。两个子模块各自注册配置。Company 挂 prog/shell/eshell/conf 模式，`company-backends` 只含 `company-capf`，Cape 随 Company 加载，Yasnippet 按需加载。补全缓冲区局部设置 `completion-ignore-case` 为 `t`。
- LSP Mode 在支持的本地源码缓冲区按需启动，使用原生 CAPF 和 `lsp-completion-provider :none`。Company 自动候选查询应可被新输入打断。LSP 的 Capf 保持独占（不设 `:exclusive no`）：非独占会让 `completion--capf-wrapper` 在每次取数据时探测补全表，从而重复请求服务器并使 `:exit-function` 使用的 marker 失效。补全不自动查询候选文档，文档由 `M-h` 与 `Cmd+K Cmd+I` 显式查看。LSP 禁用按键触发的格式化、保存前编辑和保存时格式化。
- `lisp/init-core.el` 的稳态 GC 阈值为 96 MiB、`gc-cons-percentage` 为 0.1，空闲回收按上次实测的回收耗时自适应：`my/gc-idle-delay` 返回 `my/gc-idle-delay-factor` 乘上次耗时，并夹在 `my/gc-idle-delay-min` 与 `my/gc-idle-delay-max` 之间。因子取 100、下界取 15 秒：稳态实测一次回收约 12–17 ms，任何低于 150 ms 的回收都落在 15 秒下界，因此常规会话的空闲回收频率与原先的固定 15 秒完全相同，只有大堆（实测 300 MB 堆时单次回收 197 ms、455 MB 堆时 291 ms）才会把间隔拉长到 20–60 秒，空闲 CPU 占用始终不超过 1%。下界不得低于原来的固定值，否则空闲 GC 会比改造前更频繁。回收不可中断，因此实测耗时就是它造成的暂停，可作为下次延迟依据。计时器在自身回调里用 `timer-set-idle-time` 与 `timer-activate-when-idle` 重排同一个对象，不使用 `run-with-idle-timer` 的 REPEAT（每段空闲只触发一次，无法跟随变化的延迟），也不挂 `post-command-hook`（会每键分配）。从空闲回调重排时 `DONT-WAIT` 必须为 `nil`：传非 nil 时，若当前空闲时长已超过延迟，计时器会在同一段空闲里立刻再次触发，形成空闲时反复全量回收的死循环。`my/collect-garbage` 在 minibuffer 活跃时既不回收也不覆盖测量值。
- `LSP_USE_PLISTS` 由 `early-init.el` 设为 `"true"`，JSON 反序列化为 plist。`lsp-protocol` 在字节编译时读取该环境变量，值必须与 lsp 包的编译方式一致：改动它须删除 `elpa/lsp-mode-*`、由经过 `early-init.el` 的会话重装，并清空 `eln-cache` 与 `var/eln-cache`。`tests/lsp-company-test.el` 不加载 `early-init.el`，因此自行设置同一变量。保持 `lsp-log-io`、`lsp-enable-file-watchers`、`lsp-enable-links` 与 `lsp-enable-text-document-color` 为 `nil`，避免空闲与每次改动反复查询服务器；`read-process-output-max`、稳态 GC 阈值和 `lsp-idle-delay` 沿用现有取值。
- Company 的补全窗口固定使用 `company-childframe-frontend`，`company-selection-default` 为 `0`、`company-abort-on-unique-match` 为 `nil`、`company-require-match` 为 `nil`，对齐 VS Code 的预选与不强制匹配行为；`TAB`/`RET` 接受候选，方向键与 `C-n`/`C-p` 循环切换，`Escape` 关闭。LSP 补全缓冲区使用 0.01 秒和 1 字符阈值，普通缓冲区使用 0.25 秒和 2 字符阈值。候选图标由 `my/company-nerd-icons-margin` 用 `nerd-icons` 的 codicon 渲染，缺包时退化为无图标。`cape-dabbrev-buffer-function` 为 `#'current-buffer`，用 `my/cape-dabbrev` 在 `input-pending-p` 时跳过扫描。大缓冲区的扫描窗口使用带标签的 `with-restriction`，确保 Emacs 内部的 `widen` 无法解除边界。
- 图标统一使用 `nerd-icons`，禁止引入 `all-the-icons`。GUI 的 `diff-hl` 使用左 fringe，`flymake` 使用右 fringe。TTY 的 `diff-hl` 使用 margin。Diff-hl 在本地用异步差异进程刷新，上一组结果读完后再启动排队的刷新，防止复用同一输出缓冲区时标记错位。
- 图标码位必须由只含图标的 `Symbols Nerd Font Mono` 渲染，不能用编程字体。`my/setup-fonts` 通过前置 `my/nerd-icon-char-ranges`（仅含 `nerd-icons` 使用的私用区 PUA 码位，不拦截普通 Unicode 符号）的 fontset 映射实现，并同步 `nerd-icons-font-family`。GUI 正文和 `han` 首选 `Maple Mono NF CN`，缺失时正文依次回退到 `SF Mono`、`Menlo`，`han` 回退到 `PingFang SC`。在每个图形 frame（含 daemon 新建 frame）上重新应用字体设置。
- 图标字体缺失时仅允许 `my/ensure-nerd-icon-font` 补装：限交互式图形 frame、`locate-library` 命中 `nerd-icons`、字体已存在时不 `require`、单会话防重入标记，并用 `condition-case` 包住 `(require 'nerd-icons nil t)` 与 `(nerd-icons-install-fonts t)`，保证离线启动从不报错。
- 按 `treesit-language-available-p` 检查每个模式的全部语法库，再写入 `treesit-enabled-modes`。保留缺库和超大缓冲区回退，以及 Markdown 双语法检查。
- `vterm-mode` 用缓冲区局部 emulation map 将裸 `<escape>` 交给 `vterm-send-escape`，并关闭行号、`hl-line` 与 `show-paren` 装饰。
- Go 启用 Apheleia 时，由缓冲区局部 `before-save-hook` 在内存中同步格式化并随正常保存单次写盘。保留对 `apheleia-format-after-save` 的移除，避免与保存 hook 竞争。保存时自动格式化默认关闭（不在 `prog-mode` 挂 `apheleia-mode`），`my/format-buffer` 用 `locate-library` 加 `(require 'apheleia nil t)` 惰性加载。Rust `rustfmt` 通过离线 Cargo metadata 读取 crate 的有效 edition，涵盖 workspace 继承。只有找不到父目录 `Cargo.toml` 时才使用 `2024`。
- 保持 `etc/` 中手工维护的文件可追踪，例如可自行创建的 `etc/yasnippet/snippets/`。包、语法二进制、本地 Custom 和生成状态均由 `.gitignore` 排除。

## 验证门禁

- 自动门禁由 agent 在无 tty 的 `emacs --batch` 会话中直接运行，必须全部通过：`docs/verification.md` 的括号检查、临时副本 quickstart 刷新与字节编译、空包离线验收和 ERT 回归。括号检查无输出，quickstart 刷新与字节编译无错误，空包验收退出码为 0，ERT 全绿。
- 涉及启动路径、终端、语言或保存链路时，`docs/verification.md` 中依赖真实终端、图形 frame 或实际按键的“需人工执行”清单（带包启动实测、真实 clangd 与补全按键、场景复测）由人工逐项确认。agent 不要用 `emacs -nw`、`script` 等方式尝试绕过无 tty 的限制。
- 未通过自动门禁不得提交；`README.md` 和 `docs/` 中的说明须与 `lisp/*.el` 的实际绑定与行为保持一致。
