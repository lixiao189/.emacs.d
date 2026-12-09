# 环境、部署与语言支持

本页承接环境依赖、首次部署、多语言配置、启动实测与常见问题。快捷键见 [`keybindings.md`](keybindings.md)，开发验证流程见 [`verification.md`](verification.md)。

## 环境依赖

- Homebrew tap `d12frosted/emacs-plus` 的 `emacs-plus@31`，目标版本 GNU Emacs 31.1，包含 `NATIVE_COMP`、`TREE_SITTER`、`MODULES` 和 `NS`。
- GUI 正文字体使用 macOS 系统自带的 `SF Mono`，缺失时回退 `Menlo`，字号 14 pt，不依赖额外字体包。中文字符集 `han` 用系统自带的 `PingFang SC` 补齐，两款都缺失时沿用 Emacs 默认等宽字体与默认中文字形。
- Nerd Font 图标统一使用只含图标的 `Symbols Nerd Font Mono` 渲染。该字体缺失时，交互式图形会话会在 `nerd-icons` 已安装的前提下自动调用 `nerd-icons-install-fonts` 下载到 `~/Library/Fonts`，详见常见问题“图标字体首次自动下载”；也可用 `brew install --cask font-symbols-nerd-font` 手动安装。正文编程字体不带图标字形，即使回退到自带图标字形的编程字体，其 0.6 em 步进宽度也会被 Emacs 用于裁切，所以图标必须由步进宽度为 1 em 的图标字体绘制。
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

表格里的 Apheleia 列是可用的格式化器；保存时自动执行默认关闭，见下文「保存自动格式化」。

Eglot 自动启动只挂在上述语言的源码模式。缓冲区须访问本地文件，且 `buffer-size` 不超过 `2 × 1024 × 1024`。连接为异步，超时 30 秒。Python 会选取最近一个带可执行 `.venv/bin/python` 的父目录，把该虚拟环境加入当前缓冲区的可执行文件搜索路径。Project 还识别 `.project`，项目切换菜单可查找文件、搜索项目、打开 Magit、终端或 Dired。

### 语法诊断

语言服务器在独立进程里检查源码。Eglot 接收服务器推送的诊断，或在服务器支持时异步请求诊断。输入可以在服务器回复前继续。Eglot 和 Flymake 在 Emacs 主线程转换结果并绘制标记，单次返回大量诊断时仍可能造成短暂停顿。图形窗口使用右 fringe。诊断跳转和列表见[快捷键参考](keybindings.md#lsp诊断与格式化)。

### 补全（与 VS Code 对齐）

**Eglot 托管区。** 支持 Corfu 弹窗时，普通符号输入停顿 10 ms 后发起首轮异步补全。更密集的按键会重置计时器，只发送最新位置的请求。服务器声明的触发串和手动补全在命令返回后立即安排。已打开的完整列表在同一字段内本地收窄。不完整列表在继续输入时先向服务器送出异步刷新，随后在同一 worker 内用现有候选本地过滤并立即展示。首个候选默认选中，显式确认后才写入文本。`M-d` 打开文档后才按需异步 resolve，确认候选时可同步补齐插入所需的编辑。一些终端没有子 frame 支持，此时沿用 Emacs 原生手动补全。 [VS Code 快速建议延迟](https://github.com/microsoft/vscode/blob/main/src/vs/editor/common/config/editorOptions.ts)

**常规 Corfu。** `prog-mode`、`shell-mode`、`eshell-mode` 和 `conf-mode` 中启用 Corfu，未受 Eglot 桥接控制时沿用 0.25 秒延迟和两个字符的阈值。完整键位见 [快捷键参考](keybindings.md#代码补全)。

- Eglot 没有匹配项时，自动回退可尝试本地文件（`cape-file`）、当前缓冲区的单词（`my/cape-dabbrev`）和语言关键字（`cape-keyword`）。日常单词补全在缓冲区超过 102,400 字符时扫描光标前后约 20,480 字符，有待处理的按键时跳过扫描。要查找较远的单词，可显式运行 `M-x cape-dabbrev`。手动触发也允许模式提供的其他 CAPF 和远程文件路径。
- 补全缓冲区使用局部 `completion-ignore-case` 为 `t`，所以小写缩写能命中驼峰符号（`wid` → `Widget`）；Orderless 自定义样式 `my/orderless-eglot` 组合 literal、prefixes、initialism 与 flex 四种匹配，并以 `basic` 兜底。
- LSP 的 snippet 由 yasnippet 展开；`yas-minor-mode` 已安装才会向服务器声明 `snippetSupport`，占位符跳转沿用 `TAB`。

### Git 差异标记

本地 Git 文件的 `diff-hl` 使用 Emacs 31 的异步差异进程。编辑时差异标记在空闲后刷新，图形窗口使用左 fringe，终端使用 margin。

### 保存自动格式化

保存时自动格式化**默认关闭**，保存只写盘。需要时用 `C-c t f` 在当前缓冲区开启 `apheleia-mode`，或用 `Option+Shift+F`、`Cmd+K Cmd+F`、`C-c c F` 手动格式化。Go 缓冲区开启 `apheleia-mode` 后由缓冲区局部的 `before-save-hook` 在内存中同步格式化，仍然只写盘一次；`apheleia-format-after-save` 保持移除，避免与保存 hook 竞争。Apheleia 本身在首次手动格式化或启用时加载，不进入冷启动。

Eglot 屏蔽了服务器的 `:documentOnTypeFormattingProvider`（`eglot-ignored-server-capabilities`）。clangd 以换行作为触发字符，若不禁用，按 `RET` 时它会先重排缓冲区，把 `int main() {|}` 的回车变成“光标停在右花括号上”，与 `electric-pair-local-mode` 和 `electric-indent-mode` 的括号回车缩进冲突。整缓冲区与选区格式化仍可用 `eglot-format-buffer` / `eglot-format`。

## 启动实测

Apple M5、macOS 27.2.1、GNU Emacs 31.1。每次从隔离配置目录启动新进程，TTY 使用 `TERM=vt100`，带包会话复用已生成的 quickstart 和原生编译缓存。以下时间以秒计。

| 配置 | `emacs-init-time` | `startup-elapsed` | `gcs-done` |
| --- | ---: | ---: | ---: |
| 带包 TTY，第 1 次 | 0.277 | 0.488 | 2 |
| 带包 TTY，第 2 次 | 0.266 | 0.467 | 2 |
| 带包 TTY，第 3 次 | 0.285 | 0.489 | 2 |
| 带包 GUI | 0.529 | 0.834 | 2 |
| 空 `elpa/` TTY，禁止网络 | 0.200 | 0.312 | 1 |

四次带包空白启动的延迟核查均为 `Deferred features loaded: nil`，覆盖异步桥接、Eglot、Corfu、Cape、Yasnippet、Magit、Vterm、Treemacs、Dashboard、Consult 和 Apheleia。Orderless 属于 `completion-styles`，由 `vertico-mode` 在 `after-init-hook` 载入，与本次数字无关，也不在上述延迟列表内。空包启动验证了内置主题回退、基本编辑和 `.gz`、TRAMP 文件名处理器。另用缺语法场景确认了 Go、Rust 和 Markdown 的回退模式。`nerd-icons` 由 `doom-modeline` 在 `after-init-hook` 载入，不属于上述延迟列表；图标字体已安装时 `my/ensure-nerd-icon-font` 不触发下载，`my/nerd-font-install-attempted` 保持 nil。用 `*Messages*` 中的 `Emacs startup` 行查看本机数据。GUI、字体和首次编译成本会随环境变化。

## 常见问题

- **主题或插件快捷键不可用**。缺少 `doom-themes` 时使用 `modus-vivendi-tinted`。运行 `M-x my/bootstrap-packages`，等待安装完成后重启。图标显示为空框时检查 Nerd Font 是否已安装，参见下两条。
- **图标只显示左半边或被右侧裁切**。图标码位被映射到编程字体（0.6 em 步进宽度），字形墨迹超出步进宽度后由 Emacs 裁切。`my/setup-fonts` 会在每个图形 frame 上把 `my/nerd-icon-char-ranges`（私用区码位）前置映射到 `Symbols Nerd Font Mono`，并将 `nerd-icons-font-family` 指向该字体。用 `M-: (find-font (font-spec :family "Symbols Nerd Font Mono"))` 确认图标字体存在；缺失时会自动尝试补装或可手动安装。修改字体后重启，daemon 会话需要新 frame 才应用映射。
- **图标字体首次自动下载**。图形会话启动时 `my/ensure-nerd-icon-font` 发现 `Symbols Nerd Font Mono` 缺失且 `nerd-icons` 已安装，会不询问地调用 `nerd-icons-install-fonts` 下载到 `~/Library/Fonts`，每个会话最多尝试一次。下载需要网络；离线或下载失败时只在 `*Messages*` 记录 `Nerd Font install skipped: ...` 并继续启动。字体已存在时该检查不加载 `nerd-icons`，下载成功后需要重启 Emacs 才能命中新字体；也可用 `brew install --cask font-symbols-nerd-font` 手动安装。
- **文件进入传统模式或 `prog-mode`**。运行 `M-x my/treesit-status` 检查语法库。Markdown 同时需要 `markdown` 和 `markdown-inline`，否则使用 `text-mode`。超出 `treesit-max-buffer-size` 的缓冲区也会回退。Emacs 在适用的语法自动安装路径上采用询问策略。
- **保存后代码没有变整齐**。保存时自动格式化默认关闭。用 `C-c t f` 在当前缓冲区开启 `apheleia-mode`，或按 `Option+Shift+F` / `Cmd+K Cmd+F` 手动格式化；Go 缓冲区开启后仍只写盘一次。
- **服务器或格式化器未启动**。在对应缓冲区用 `M-: (executable-find "工具名")` 检查 Emacs 的搜索路径。图形或 daemon 会话在 emacs-plus 未注入路径时可用 `exec-path-from-shell`。Eglot 连接可用 `M-x eglot` 检查。
- **Vterm 首次打开提示编译**。准备好本机编译依赖后同意提示，或运行 `M-x vterm-module-compile`。Vterm 默认底部侧窗占约 30% 高度，裸 `<escape>` 会传给终端。
- **普通启动停在包安装**。检查启动环境中的 `EMACS_BOOTSTRAP`，正常使用时取消设置。若包已更新，刷新 quickstart 后再启动。
