# 快捷键参考

本页对应 `lisp/` 与 `early-init.el` 中的实际绑定。

`Cmd` 在 macOS GUI 中映射为 Emacs 的 `s-`，`Option` 映射为 `M-`，`Ctrl` 仍是 `C-`。大写字母表示同时按下 Shift。`Cmd+K` 是独立前缀，按下后再接一个 `Cmd` 组合键。插件绑定要求相关包已安装，模式专用键只在对应模式生效；缺包时退回内置命令（`isearch`、`imenu`、`project-find-regexp`、`indent-region` 等），见文末[缺包回退](#缺包回退)。Which-Key 会为 `s-k`、`C-c c`、`C-c g`、`C-c m`、`C-c t`、`C-c o` 和 `C-x p` 显示分组名。

## 文件、窗口与标签页

| 键 | 操作 |
| --- | --- |
| `Cmd+P` | 查找项目文件；不在项目内时退回 `find-file` |
| `Cmd+Shift+P`、`F1` | `M-x` |
| `Cmd+O` | `find-file` |
| `Cmd+N` | 新建空缓冲区 `untitled` |
| `Cmd+S`、`Cmd+Shift+S`、`Option+Cmd+S` | 保存、另存为、询问是否保存有改动的缓冲区 |
| `Cmd+Q` | 询问保存后退出 Emacs，或在客户端会话中结束客户端连接 |
| `Cmd+,` | 打开本配置的 `init.el` |
| `Cmd+\` | 向右分屏并选中新窗口 |
| `C-x 5 2` / `C-x 5 0` | 新建 frame / 关闭当前 frame（macOS 上的整个 Emacs 窗口） |
| `C-x 0` / `C-x 1` | 关闭当前分屏 / 保留当前分屏并关闭同一 frame 内的其他分屏 |
| `Cmd+W` | 优先关闭当前分屏；分屏关完且当前 tab 只剩一个分屏时关闭该 tab；只剩主编辑区时关闭当前缓冲区，没有可关闭的缓冲区时关闭 frame |
| `Cmd+1` 至 `Cmd+9`、`Cmd+{` / `Cmd+}`、`Option+Cmd+←/→` | 在 Centaur Tabs 中选择第 N 个可见标签、上一个或下一个标签 |
| `Cmd+Shift+T` | 恢复关闭的工作区布局。新建等其他布局操作使用 `C-x t` 前缀 |
| `Option+Z` | 切换 `visual-line-mode` |
| `Cmd+B`、`Cmd+Shift+E` | 切换 Treemacs、选中 Treemacs 窗口 |
| `Cmd+J`、`Ctrl+反引号`、`C-c t t` | 切换项目 Vterm |

Centaur Tabs 在编辑分屏顶部显示已打开的文件和 `Cmd+N` 创建的 `untitled` 缓冲区，用 Nerd Icons 显示文件类型；未保存的内容在关闭缓冲区时会询问确认。`Cmd+W` 关闭分屏时保留其中的缓冲区和改动；分屏已是当前 tab 的最后一个分屏时关闭整个 tab，其中的缓冲区同样保留在缓冲区列表。只剩主编辑区时，如果当前缓冲区同时显示在其他 frame，则切走当前视图而不关闭缓冲区。除文件与 `untitled` 缓冲区外，`Cmd+W` 也关闭 Dired、`*Help*`、`*grep*`、Vterm 等工具缓冲区（进程类会先询问），只有 `*Messages*`、`*eldoc*`、`*Flymake log*` 这类日志缓存和名称以空格开头的内部缓冲区不会被关闭，此时按关闭 frame 处理。关闭布局后仍可用 `C-x b` 找回缓冲区。用 `Cmd+W` 关闭最后一个独立的 macOS 窗口时，Emacs 隐藏并保留会话，从 Dock 点击图标可回来；退出 Emacs 用 `Cmd+Q`。

从 Finder、`open -a` 或拖放送来的文件在原 frame 内打开：`ns-pop-up-frames` 为 `nil`，文件替换当前选中窗口的缓冲区；默认值 `fresh` 只在某个窗口可见 `*scratch*` 时才复用 frame，Dashboard 启动后该条件不成立。文件已显示在某个窗口时直接选中并抬升那个 frame。

## Dired 文件管理

按 `C-x d` 输入目录并回车，也可以用 `M-x dired`。从 `C-x p p` 选择项目后再按 `d`，可直接打开项目根目录。每个条目前面显示 Nerd Icons 图标，用 `M-x nerd-icons-dired-mode` 可临时关闭或重新打开。

| 键 | 操作 |
| --- | --- |
| `n` / `p` | 移到下一个 / 上一个条目 |
| `RET` / `^` | 打开光标下的文件或目录 / 返回上一级 |
| `o` / `q` | 在另一分屏打开条目 / 退出当前 Dired 视图 |
| `g` / `(` | 刷新目录 / 切换详细信息 |
| `+` | 创建目录 |
| `m` / `u` / `U` | 标记条目 / 取消当前标记 / 清除所有标记 |
| `% m` | 用正则表达式批量标记 |
| `C` / `R` | 复制 / 重命名或移动。优先处理已标记项，否则处理当前项 |
| `d`、`x` | 标记待删除项，再确认删除。确认前可用 `u` 撤销标记 |
| `C-x C-q` | 进入 Wdired，直接编辑文件名。用 `C-c C-c` 应用，或用 `C-c C-k` 取消 |
| `h` | 查看 Dired 的命令帮助 |

## 编辑、行与选区

| 键 | 操作 |
| --- | --- |
| `Cmd+C`、`Cmd+X`、`Cmd+V`、`Cmd+A` | 复制（无选区时复制整行）、剪切（无选区时剪切整行）、粘贴、全选 |
| `Cmd+Z`、`Cmd+Shift+Z` | 撤销、重做 |
| `Cmd+L` | 选中当前行，重复按键继续扩展一行 |
| `Cmd+Shift+K` | 删除当前行，或删除选区覆盖的整行 |
| `Cmd+Return`、`Cmd+Shift+Return` | 在下方、上方插入保持缩进的新行 |
| `Option+↑`、`Option+↓` | 上移、下移当前行或选区 |
| `Option+Shift+↑`、`Option+Shift+↓` | 向上复制当前行或选区、向下复制（`duplicate-dwim`） |
| `Cmd+]`、`Cmd+[` | 按当前缓冲区的 `tab-width` 增加或减少缩进 |
| `Cmd+/` | 切换当前行或选区的注释（`comment-line`） |
| `Option+Shift+A` | 按当前主模式支持的注释语法，以多行注释样式包裹当前行或选区 |
| `Cmd+Backspace` | 删除光标到行首的内容 |
| `Cmd+←`、`Cmd+→` | 移到首个非空白字符（再按一次到行首）、移到行尾 |
| `Cmd+↑`、`Cmd+↓` | 缓冲区开头、缓冲区结尾 |
| `Cmd+D` | 选中光标处的符号或单词 |
| `Cmd+\|` | 跳到匹配的括号 |
| `Cmd+=`、`Cmd+-`、`Cmd+0` | 增大、缩小、重置缓冲区字号 |
| `Escape` | 补全弹窗内关闭弹窗。在 minibuffer 中中止递归编辑，在 Vterm 中传给终端，其余场景有选区时取消选区，否则执行 `keyboard-quit` |

## 搜索、替换与代码导航

| 键 | 操作 |
| --- | --- |
| `Cmd+F` | 搜索当前缓冲区（`consult-line`，缺包时 `isearch-forward`） |
| `Cmd+Shift+F` | 用 ripgrep 搜索项目（`consult-ripgrep`，缺包时 `project-find-regexp`） |
| `Cmd+G`、`Cmd+Shift+G` | 下一个、上一个符号出现位置；在 Isearch 内重复或反向重复搜索 |
| `Cmd+T` | 跳转到工作区符号（LSP Mode 支持时使用 `consult-lsp-symbols`，其次 `consult-imenu-multi`，缺包时 `xref-find-apropos` 或 `imenu`） |
| `Cmd+Shift+O` | 跳转到缓冲区内的符号（`consult-imenu`，缺包时 `imenu`） |
| `Option+Cmd+F` | `query-replace` |
| `Cmd+Shift+H` | 项目级正则替换 |
| `F12`、`Option+F12`、`Shift+F12` | 查找定义、在另一窗口查找定义、查找引用 |
| `Cmd+F12` | LSP Mode 管理时查找实现 |
| `Ctrl+-`、`Ctrl+Shift+-` | 返回上一处跳转、前进到下一处跳转（`xref-go-back` / `xref-go-forward`） |

## Minibuffer 与命令输入

`M-x`、`Cmd+Shift+P`、`Cmd+P`、`C-x b` 等命令与文件输入都使用同一套 Vertico 键位。

| 键 | 操作 |
| --- | --- |
| `C-j`、`C-k`、`C-n`、`C-p` | 下一个、上一个候选，到末尾后回到开头 |
| `RET` | 接受选中候选；文件输入中候选是目录时先进入该目录 |
| `DEL` | 删除光标前一个字符；仅在文件输入的路径部分且光标紧跟 `/` 时回退一级目录 |
| `Option+DEL` | 删除光标前一个单词（`M-DEL`，文件路径中紧跟 `/` 时回退一级目录） |
| `Escape` | 中止 minibuffer |

删除键按字符处理，不会清空整段输入：单一单词的命令名（如 `M-x vterm`）按一次 `DEL` 只少一个字符，整词删除保留给 `Option+DEL`。

## 代码补全

LSP 补全缓冲区输入一个字符并停顿 10 ms 后异步查询，服务端触发串可跳过字符阈值；服务器回复较慢时可继续输入，绝不阻塞按键。普通缓冲区使用 0.25 秒和两个字符的阈值。候选窗口是 Corfu 的原生 child frame 浮窗（不遮挡行号栏，GUI 与 Emacs 31 终端均可用），对齐 VS Code：第一个候选默认选中，输入时不把选中候选写入缓冲区。

| 键 | 操作 |
| --- | --- |
| `Option+Esc` | 启用 Corfu 时手动请求补全（`completion-at-point`） |
| `Option+Tab`、`Ctrl+Option+I` | 调用原生补全；弹窗内的 `Option+Tab` 执行 `corfu-complete` |
| `TAB`、`RET` | 弹窗打开时接受选中的候选 |
| `↓`、`↑`、`C-n`、`C-p` | 循环切换候选，到达末尾后回到开头 |
| `Option+H`、`Option+D` | 切换选中候选的文档弹窗（`corfu-popupinfo-toggle`），`Option+N`/`Option+P` 滚动 |
| `Escape`、`C-g` | 关闭补全弹窗 |

候选文档不随选择自动弹出，用 `Option+H` / `Option+D`（`corfu-popupinfo-toggle`）或 `Cmd+K Cmd+I`（`eldoc-box-help-at-point`）查看；LSP 缓冲区也可用 `C-c c h`。`TAB` 绑定到 `indent-for-tab-command` 的模式中只做缩进（`tab-always-indent` 为 `t`），不会主动弹出补全；补全由输入停顿、服务端触发字符或 `Option+Tab` 触发，弹窗打开后 `TAB` 才接受当前候选。yasnippet 片段占位符（含 LSP snippet）中 `TAB` 跳到下一个字段。

## 代码折叠

支持折叠的 Tree-sitter 缓冲区自动启用 `hs-minor-mode`。为降低编辑与滚动时的 Tree-sitter 查询开销，默认不显示折叠箭头（`hs-show-indicators` 为 `nil`），折叠后的省略号仍可点击展开。用键盘操作单个块时，把光标放在块的起始行或块内。

| macOS GUI | Emacs 通用键 | 操作 |
| --- | --- | --- |
| `Option+Cmd+[` | `C-c @ C-d` | 折叠当前块 |
| `Option+Cmd+]` | `C-c @ C-s` | 展开当前块 |
| `Cmd+K Cmd+0` | `C-c @ C-t` | 折叠缓冲区的顶层块 |
| `Cmd+K Cmd+J` | `C-c @ C-a` | 展开缓冲区中的全部折叠 |

## 鼠标

按住 `Cmd` 点击标识符即可跳转。按下与拖拽事件被忽略，因此不会拖出选区或报未定义绑定。点击处没有标识符时提示 `No identifier at the click`；未连接 LSP 时由 `xref` 的可用后端处理。

| 键 | 操作 |
| --- | --- |
| `Cmd+左键` | 跳到点击处的定义 |
| `Cmd+Option+左键` | 在另一窗口显示定义 |
| `Cmd+Shift+左键` | 列出点击处标识符的引用 |

## Cmd+K 前缀

`s-k` 是独立前缀键表，按下后再接一个 `Cmd` 组合键。前缀本身不执行命令，可用 `Escape` 或 `C-g` 退出。

| 键 | 操作 |
| --- | --- |
| `Cmd+K Cmd+I` | 显示光标处符号的文档（Eldoc Box，缺包时 `eldoc` 或 `describe-symbol`） |
| `Cmd+K Cmd+F` | 有选区时尝试 LSP Mode 范围格式化，失败或未连接时缩进选区。无选区时走整缓冲区格式化 |
| `Cmd+K Cmd+C` | 注释当前行或选区 |
| `Cmd+K Cmd+U` | 取消注释当前行或选区 |
| `Cmd+K Cmd+0` / `Cmd+K Cmd+J` | 折叠顶层块 / 展开全部折叠，仅在 `hs-minor-mode` 中可用 |
| `Cmd+K v` | 切换 Markdown 侧边实时渲染预览（仅在 `markdown-mode` / `gfm-mode` 中可用） |

## LSP、诊断与格式化

| 键 | 操作 |
| --- | --- |
| `Cmd+.` | 代码操作：LSP Mode 代码操作，其次 `embark-dwim`，最后 `complete-symbol` |
| `F2` | LSP Mode 管理时重命名（`lsp-rename`） |
| `Option+Shift+O` | LSP Mode 管理时整理导入（`lsp-organize-imports`） |
| `Cmd+Shift+M` | Flymake 开启时显示诊断列表（`consult-flymake`，缺包时 `flymake-show-buffer-diagnostics`） |
| `F8`、`Shift+F8` | Flymake 开启时跳到下一条、上一条诊断 |
| `Option+Shift+F` | 格式化整个缓冲区。优先使用已配置格式化器的 Apheleia，其次使用已连接的 LSP Mode，否则执行 `indent-region` |
| `Ctrl+;` | `avy-goto-char-timer` 跳转 |

保存时自动格式化默认关闭。需要自动格式化时用 `C-c t f` 在当前缓冲区开启 `apheleia-mode`。访问本地文件且未缩窄的 Go 源码缓冲区在写盘前运行格式化器，随正常保存写盘一次。

## 保留的 Emacs `C-c` / `C-x` 前缀

| 键 | 操作 |
| --- | --- |
| `C-c c a` / `O` / `r` / `f` | LSP Mode 代码操作、整理导入、重命名、格式化缓冲区 |
| `C-c c d` / `R` / `i` / `t` | 查找定义、引用、实现、类型定义 |
| `C-c c I` / `x` | 切换 inlay hints、重启工作区的语言服务器 |
| `C-c l` | LSP Mode 自带的命令前缀 |
| `C-c c n` / `p` / `e` | 下一条、上一条 Flymake 诊断，当前缓冲区诊断列表（随 Flymake 启用） |
| `C-c c h` | `eldoc-box-help-at-point` |
| `C-c c F`、`C-c t f` | 用 Apheleia 手动格式化当前缓冲区、切换当前缓冲区的保存自动格式化（`apheleia-mode`） |
| `C-c c o` | C/C++ 头文件与源文件互跳（`ff-find-other-file`） |
| `C-c c b` / `T` / `l` | `rust-ts-mode` 中运行 Cargo check / test / clippy |
| `Cmd+V` / `C-c m y` | Markdown 优先粘贴图片、无图时粘贴文本 / 仅粘贴图片（需要 `pngpaste`） |
| `Cmd+Shift+V`、`C-c m p` | Markdown 侧边实时渲染预览（GUI 使用内置 WebKit + MathJax，TTY 回退 EWW） |
| `C-c m o` | 在系统默认浏览器中预览渲染后的 Markdown 与公式 |
| `C-c m l` | 切换 Markdown 缓冲区内 LaTeX 公式内联渲染（`C-u C-c m l` 强制刷新缓存） |
| `C-c m m` / `C-c m i` | 切换隐藏 Markdown 语法标记 / 切换内联图片显示 |
| `C-x g`、`Ctrl+Shift+G`、`C-c g g` | 打开 Magit 状态 |
| `C-c g d`、`C-c g f` | Magit 命令菜单、文件菜单 |
| `C-c g n` / `p` / `r` / `s` / `=` | 下一处、上一处改动，还原改动，暂存改动，查看改动块 |
| `C-c t t`、`C-c t c` | 切换 Vterm、按当前目录打开 Vterm |
| `C-c o p`、`C-c o P` | 切换 Treemacs、选中 Treemacs 窗口 |
| `C-x p f` / `b` / `c` | 项目内查找文件、项目缓冲区、项目编译 |
| `C-x p p`，选项目后按 `f` / `g` / `m` / `t` / `d` | 在所选项目中查找文件、用 Consult 做 ripgrep 搜索、打开 Magit 状态、Vterm 或 Dired |
| `C-x b`、`C-x 4 b`、`C-x p b` | `consult-buffer`、另一窗口版本、项目缓冲区。日志与包状态缓冲区（`*Messages*`、`*Warnings*`、`*dashboard*`、`*lsp-*`、`*apheleia-*` 等）默认不列出，按 `< SPC` 在 hidden-buffer 源中仍可访问 |
| `M-g g` / `i` / `I` / `f` | 跳转行、`consult-imenu`、多缓冲区 imenu、`consult-flymake` |
| `M-s l` / `L` / `r` | `consult-line`、`consult-line-multi`、`consult-ripgrep` |
| `M-s f` | `consult-fd` |
| `M-y` | `consult-yank-pop` |
| `C-.`、`C-h B` | `embark-act`、`embark-bindings` |

## 缺包回退

Vterm Toggle、Treemacs、Magit、Diff-hl、Apheleia 等第三方包的专用键位只在对应包可用时注册。`C-c c` 等前缀也包含 LSP Mode、Flymake 和 C/C++ 主模式的绑定。下表列出带回退的入口。

| 键 | 首选命令 | 缺包回退 |
| --- | --- | --- |
| `Cmd+P` | `project-find-file` | `find-file`（不在项目内） |
| `Cmd+F` | `consult-line` | `isearch-forward` |
| `Cmd+Shift+F` | `consult-ripgrep` | `project-find-regexp` |
| `Cmd+T` | `consult-lsp-symbols` / `consult-imenu-multi` | `xref-find-apropos` 或 `imenu` |
| `Cmd+Shift+O` | `consult-imenu` | `imenu` |
| `Cmd+Shift+M`（Flymake 开启时） | `consult-flymake` | `flymake-show-buffer-diagnostics` |
| `Cmd+.` | `lsp-execute-code-action` | `embark-dwim`，再退到 `complete-symbol` |
| `Cmd+K Cmd+I` | `eldoc-box-help-at-point` | `eldoc-print-current-symbol-info` 或 `describe-symbol` |
| `Option+Shift+F` | `apheleia-format-buffer` | `lsp-format-buffer`，再退到 `indent-region` |
