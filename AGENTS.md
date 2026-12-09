# Emacs 配置开发指南

目标运行时是 Homebrew tap `d12frosted/emacs-plus` 的 GNU Emacs 31.1 for macOS，包含 `NATIVE_COMP`、`TREE_SITTER`、`MODULES` 和 `NS`。无需为旧版 Emacs 增加兼容代码。本文件只记录开发约束；面向使用者的说明一律写入 `README.md` 和 `docs/`。

## 模块职责

| 文件 | 职责 |
| --- | --- |
| `early-init.el` | 启动 GC、文件名处理器、原生编译缓存、包激活和首帧默认值 |
| `init.el` | 按表中顺序加载七个模块，读取 `custom.el`，记录启动耗时 |
| `lisp/init-core.el` | 包安装与 quickstart、稳态 GC、macOS 修饰键和编辑基础服务 |
| `lisp/init-ui.el` | 字体、主题、模式栏、标签栏、Dashboard 和代码装饰 |
| `lisp/init-editor.el` | VS Code 风格 Cmd 键位、`Cmd+K` 前缀、Cmd+鼠标左键跳转定义、Which-Key、Repeat、EditorConfig 和 Avy |
| `lisp/init-completion.el` | 按顺序装配 minibuffer 与缓冲区补全 |
| `lisp/init-minibuffer.el` | minibuffer 搜索、匹配与候选操作 |
| `lisp/init-buffer-completion.el` | Corfu、Cape、Yasnippet 与 Eglot 桥接的缓冲区生命周期 |
| `lisp/init-eglot-corfu.el` | 延迟加载的桥接入口，拥有会话状态、调度、CAPF 与 Corfu 交互 |
| `lisp/init-eglot-corfu-eglot.el` | Eglot 与 jsonrpc 私有接口适配和检查 |
| `lisp/init-eglot-corfu-txn.el` | 显式确认编辑的验证与应用，依赖 Eglot 适配层 |
| `lisp/init-tools.el` | Vterm、Treemacs、Diff-hl、Magit 和 Project |
| `lisp/init-treesit.el` | 语法版本、可用性检测、安装与状态命令、主模式回退 |
| `lisp/init-dev.el` | Eglot、Flymake、Eldoc、多语言格式化与编译入口 |
| `docs/` | 使用者参考：快捷键、环境与语言支持、验证流程 |

## Herdr 协作

- 先读 `~/.config/herdr-app/AGENTS.md`，有 `AGENTS.local.md` 时一并读取。用 `hc --skill` 核对 Core 的调度命令，用 `hc ls --table` 查看现有终端。`herdr-app` 管窗口，`hc` 管 Pi 会话。
- 主控负责拆分任务、划定文件归属、审阅差异和运行最终门禁。按独立故障链路分工，例如诊断与 Flymake、Eglot/Corfu 补全、其他输入钩子。各 Pi 在明确的文件范围内工作；同一文件可能被多个任务修改时，先并行只读排查，再由主控指定一个写入者或依次实施。默认由主控处理跨模块修改和用户文档。
- 实现每个新需求、排查每个新问题都用 `hc run` 启动新的交互式 Pi，会话名应体现任务。既有 Pi 会话只用于它正在处理的同一任务的追问、修订或复测。启动时省略 `--continue`、`--resume`、`--session` 和 `--fork`，也不使用 `pi -p`。
- 把目标、可写文件、要保留的行为、验证命令和汇报目标放进首条任务。以下命令从 Herdr 的主控终端在仓库根目录运行。

  ```sh
  hc run --bg --json --name emacs-diagnostics --cwd "$PWD" -- pi \
    "核对 Eglot/Flymake 的诊断链路。仅可编辑 lisp/init-dev.el。请附复现、变更和验证结果；不要提交或启动子代理。完成或卡住时用 hc send $HC_TERMINAL_ID 汇报。"
  ```

- 记录返回的终端地址。启动失败时先用 `hc get <地址>` 和 `hc read <地址> --lines 40` 核对状态与任务是否送达。协作者工作期间继续独立工作；需要汇报时用 `hc wait --children all`，或用 `hc wait <地址>` 等待指定会话。同任务追加要求用 `hc send <地址> "…"`。主控核对实际差异和测试输出，只清理本轮由自己创建且已验收的终端。

## 架构不变量

- 保留 `my/restore-file-name-handlers` 在 `after-init-hook` 深度 `-99` 的恢复顺序。合并启动期间新增的处理器，并在 `recentf` 和命令行文件处理之前恢复 `.gz` 和 TRAMP 支持。
- 常规启动须离线可用。第三方包用 `locate-library` 或显式 bootstrap 条件防护，缺包时保留内置 `modus-vivendi-tinted` 与基本编辑能力。安装由 `M-x my/bootstrap-packages` 显式触发并刷新 quickstart，或在安装会话设置 `EMACS_BOOTSTRAP=1`，完成后运行 `M-x my/update-package-quickstart`。普通启动取消该环境变量。
- 保持 `use-package-always-defer t`。新增包通过命令、绑定或实际使用场景的 hook 加载，避免把功能带入冷启动。保留必要的启动组件及其加载顺序。
- `init-completion` 先加载 `init-minibuffer`，再加载 `init-buffer-completion`。两个子模块独立注册配置，互不 `require`。补全链路保持延迟加载。Corfu 挂 prog/shell/eshell/conf 模式。Cape 在 Corfu 激活后可用，Yasnippet 按需加载。`my/eglot-setup-capf` 协调 `eglot-managed-mode-hook` 和 `corfu-mode-hook`，用 `remq` 保留其他 CAPF 及原顺序，重复运行和退出均须幂等。补全缓冲区局部设置 `completion-ignore-case` 为 `t`，Eglot 保留 `:documentOnTypeFormattingProvider` 屏蔽。
- Eglot 受管且 Corfu 支持弹窗时，输入命令只记录补全状态。需要向服务器请求补全时，桥接在命令返回后先刷新待发送的 `didChange`，再发送异步 completion。快照和弹窗均未出现时，普通符号输入重置 10 ms 的首轮自动补全计时器。服务器触发串、手动请求和已有弹窗或快照的处理沿用零延迟调度。桥接 CAPF 只读取有效快照，可复用的不完整表同时异步刷新。以 generation、point、tick、window 和 server 等条件拒绝过期响应。自动补全及文档更新禁止同步 completion/resolve，显式确认可以执行必要的 resolve。升级 Eglot、jsonrpc 或 Corfu 后重跑私有接口与 mock 门禁。
- 桥接入口持有会话状态和 hook 生命周期。Eglot 适配与补全编辑模块可以脱离桥接入口加载，编辑模块依赖适配层。加载这两个模块时不安装 advice 或 hook。显式编辑的缓冲区写入由桥接入口的原子修改组保护。
- 保留普通 Corfu 的 `corfu-auto-trigger ""`、0.25 秒和 2 字符阈值。`corfu-popupinfo-delay` 为 `'(nil . 0.5)`，`corfu-popupinfo-hide` 为 `t`。`cape-dabbrev-buffer-function` 为 `#'current-buffer`，用 `my/cape-dabbrev` 在 `input-pending-p` 时跳过扫描。大缓冲区的扫描窗口使用带标签的 `with-restriction`，确保 Emacs 内部的 `widen` 无法解除边界。
- 图标统一使用 `nerd-icons`，禁止引入 `all-the-icons`。GUI 的 `diff-hl` 使用左 fringe，`flymake` 使用右 fringe。TTY 的 `diff-hl` 使用 margin。Diff-hl 在本地用异步差异进程刷新，上一组结果读完后再启动排队的刷新，防止复用同一输出缓冲区时标记错位。
- 图标码位必须由只含图标的 `Symbols Nerd Font Mono` 渲染，不能用编程字体。`my/setup-fonts` 通过前置 `my/nerd-icon-char-ranges`（仅含 `nerd-icons` 使用的私用区 PUA 码位，不拦截普通 Unicode 符号）的 fontset 映射实现，并同步 `nerd-icons-font-family`。GUI 正文和 `han` 首选 `Maple Mono NF CN`，缺失时正文依次回退到 `SF Mono`、`Menlo`，`han` 回退到 `PingFang SC`。在每个图形 frame（含 daemon 新建 frame）上重新应用字体设置。
- 图标字体缺失时仅允许 `my/ensure-nerd-icon-font` 补装：限交互式图形 frame、`locate-library` 命中 `nerd-icons`、字体已存在时不 `require`、单会话防重入标记，并用 `condition-case` 包住 `(require 'nerd-icons nil t)` 与 `(nerd-icons-install-fonts t)`，保证离线启动从不报错。
- 按 `treesit-language-available-p` 检查每个模式的全部语法库，再写入 `treesit-enabled-modes`。保留缺库和超大缓冲区回退，以及 Markdown 双语法检查。
- `vterm-mode` 用缓冲区局部 emulation map 将裸 `<escape>` 交给 `vterm-send-escape`，并关闭行号、`hl-line` 与 `show-paren` 装饰。
- Go 启用 Apheleia 时，由缓冲区局部 `before-save-hook` 在内存中同步格式化并随正常保存单次写盘。保留对 `apheleia-format-after-save` 的移除，避免与保存 hook 竞争。保存时自动格式化默认关闭（不在 `prog-mode` 挂 `apheleia-mode`），`my/format-buffer` 用 `locate-library` 加 `(require 'apheleia nil t)` 惰性加载。Rust `rustfmt` 通过离线 Cargo metadata 读取 crate 的有效 edition，涵盖 workspace 继承。只有找不到父目录 `Cargo.toml` 时才使用 `2024`。
- 保持 `etc/` 中手工维护的文件可追踪，例如可自行创建的 `etc/yasnippet/snippets/`。包、语法二进制、本地 Custom 和生成状态均由 `.gitignore` 排除。

## 验证门禁

- 改动后必须执行 `docs/verification.md` 的括号检查、临时副本 quickstart 刷新和字节编译，无输出、无错误才算通过。
- 涉及启动路径、终端、语言或保存链路时，补齐该文档的空包离线验收、三次带包启动实测和场景复测。
- 补全改动还需运行 `docs/verification.md` 中的 ERT/mock、真实 clangd 与延迟门禁。
- 未通过验证不得提交；`README.md` 和 `docs/` 中的说明须与 `lisp/*.el` 的实际绑定与行为保持一致。
