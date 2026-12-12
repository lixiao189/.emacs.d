# Emacs 配置开发指南

目标运行时是 Homebrew tap `d12frosted/emacs-plus` 的 GNU Emacs 31.1 for macOS，包含 `NATIVE_COMP`、`TREE_SITTER`、`MODULES` 和 `NS`。无需为旧版 Emacs 增加兼容代码。本文件只记录开发约束；架构与行为说明写在 `docs/architecture.md`，面向使用者的说明写在 `README.md` 和 `docs/`。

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
| `docs/` | 使用者参考：快捷键、环境与语言支持、架构、验证流程 |

## 开发约束

- 常规启动须离线可用：第三方包用 `locate-library` 或显式 bootstrap 条件防护，缺包时保留内置 `modus-vivendi-tinted` 与基本编辑能力。架构取舍及其理由见 `docs/architecture.md`，改动时先读该文档。
- 保持 `use-package-always-defer t`。新增包通过命令、绑定或实际使用场景的 hook 加载，避免把功能带入冷启动。
- 图标统一使用 `nerd-icons`，禁止引入 `all-the-icons`。
- 修改 `LSP_USE_PLISTS`、稳态 GC 阈值、补全 CAPF 的独占性或字体 fontset 映射前，先确认 `docs/architecture.md` 中记录的约束，并按其中步骤清理缓存重装。
- `etc/` 中手工维护的文件保持可追踪，例如可自行创建的 `etc/yasnippet/snippets/`。包、语法二进制、本地 Custom 和生成状态均由 `.gitignore` 排除。
- `README.md` 和 `docs/` 中的说明须与 `lisp/*.el` 的实际绑定与行为保持一致。

## 验证门禁

- 自动门禁由 agent 在无 tty 的 `emacs --batch` 会话中直接运行，必须全部通过：`docs/verification.md` 的括号检查、临时副本 quickstart 刷新与字节编译、空包离线验收和 ERT 回归。括号检查无输出，quickstart 刷新与字节编译无错误，空包验收退出码为 0，ERT 全绿。
- 涉及启动路径、终端、语言或保存链路时，`docs/verification.md` 中依赖真实终端、图形 frame 或实际按键的“需人工执行”清单（带包启动实测、真实 clangd 与补全按键、场景复测）由人工逐项确认。agent 不要用 `emacs -nw`、`script` 等方式尝试绕过无 tty 的限制。
- 未通过自动门禁不得提交。
