# 快捷键参考

本页对应 `lisp/init-editor.el`、`lisp/init-ui.el`、`lisp/init-minibuffer.el`、`lisp/init-buffer-completion.el`、`lisp/init-eglot-corfu.el`、`lisp/init-tools.el` 和 `lisp/init-dev.el` 中的实际绑定。

`Cmd` 在 macOS GUI 中映射为 Emacs 的 `s-`，`Option` 映射为 `M-`，`Ctrl` 仍是 `C-`。大写字母表示同时按下 Shift。`Cmd+K` 是独立前缀，按下后再接一个 `Cmd` 组合键。插件绑定要求相关包已安装，模式专用键只在对应模式生效；缺包时 `init-editor.el` 的绑定退回内置命令（`isearch`、`imenu`、`project-find-regexp`、`indent-region` 等）。Which-Key 会为 `s-k`、`C-c c`、`C-c g`、`C-c t`、`C-c o` 和 `C-x p` 显示分组名。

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
| `Cmd+T`、`Cmd+W`、`Cmd+Shift+T` | 新建标签页、关闭标签页、恢复关闭的标签页 |
| `Cmd+1` 至 `Cmd+9`、`Cmd+{` / `Cmd+}`、`Option+Cmd+←/→` | 选择第 N 个标签页、上一个/下一个标签页 |
| `Option+Z` | 切换 `visual-line-mode` |
| `Cmd+B`、`Cmd+Shift+E` | 切换 Treemacs、选中 Treemacs 窗口 |
| `Cmd+J`、`Ctrl+反引号`、`C-c t t` | 切换项目 Vterm |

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
| `Cmd+Shift+O` | 跳转到缓冲区内的符号（`consult-imenu`，缺包时 `imenu`） |
| `Option+Cmd+F` | `query-replace` |
| `Cmd+Shift+H` | 项目级正则替换 |
| `F12`、`Option+F12`、`Shift+F12` | 查找定义、在另一窗口查找定义、查找引用 |
| `Cmd+F12` | Eglot 管理时查找实现 |
| `Ctrl+-`、`Ctrl+Shift+-` | 返回上一处跳转、前进到下一处跳转（`xref-go-back` / `xref-go-forward`） |

## 代码补全

在 Eglot 管理且支持 Corfu 弹窗的缓冲区，尚无快照和弹窗时，普通符号输入在最后一次按键后等待 10 ms 再发出首轮异步请求。服务器声明的触发串（例如 `.`、`::`、`->`）和手动请求在命令返回后立即调度。弹窗打开后，追加输入或删除追加的字符时，可复用的完整列表在本地过滤。可复用的不完整列表先发送异步刷新，再用现有候选本地过滤。有可展示的候选时才弹出菜单。常规 Corfu 使用 0.25 秒延迟和两个字符的阈值。

| 键 | 操作 |
| --- | --- |
| `Option+Esc` | 启用 Corfu 时手动请求或刷新补全（`completion-at-point`） |
| `Option+Tab`、`Ctrl+Option+I` | Eglot 异步菜单关闭时请求补全，打开时接受选中项或扩展公共前缀。常规 Corfu 弹窗中的 `Option+Tab` 执行 `corfu-complete` |
| `TAB`、`RET` | 弹窗打开时接受候选。异步菜单失效（handoff 返回 nil）且该键为单个、可解析为命令的事件时，回放该键的原命令；此时 `completion-at-point` 不再触发补全 |
| `↓`、`↑`、`C-n`、`C-p` | 循环切换候选 |
| `Option+D` | 打开或关闭候选文档。Eglot 文档在打开后按需异步获取，切换候选后延迟 0.5 秒更新 |
| `Option+N`、`Option+P` | 上滚、下滚候选文档浮窗 |
| `Escape`、`C-g` | 关闭补全弹窗并取消该会话的异步请求 |

在 `TAB` 绑定到 `indent-for-tab-command` 的模式中，弹窗之外先缩进当前行，已经缩进到位时再触发补全（`tab-always-indent` 为 `complete`）。在 yasnippet 片段占位符内，`TAB` 跳到下一个字段。LSP 片段（snippet）由 yasnippet 展开，占位符沿用同一套 `TAB` 行为。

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
| `Cmd+K Cmd+F` | 有选区时尝试 Eglot 范围格式化，失败或未连接时缩进选区。无选区时走整缓冲区格式化 |
| `Cmd+K Cmd+C` | 注释当前行或选区 |
| `Cmd+K Cmd+U` | 取消注释当前行或选区 |

## LSP、诊断与格式化

| 键 | 操作 |
| --- | --- |
| `Cmd+.` | 代码操作：Eglot 代码操作，其次 `embark-dwim`，最后 `complete-symbol` |
| `F2` | Eglot 管理时重命名（`eglot-rename`） |
| `Option+Shift+O` | Eglot 管理时整理导入（`eglot-code-action-organize-imports`） |
| `Cmd+Shift+M` | Flymake 开启时显示诊断列表（`consult-flymake`，缺包时 `flymake-show-buffer-diagnostics`） |
| `F8`、`Shift+F8` | Flymake 开启时跳到下一条、上一条诊断 |
| `Option+Shift+F` | 格式化整个缓冲区。优先使用已配置格式化器的 Apheleia，其次使用已连接的 Eglot，否则执行 `indent-region` |
| `Ctrl+;` | `avy-goto-char-timer` 跳转 |

保存时自动格式化默认关闭。需要自动格式化时用 `C-c t f` 在当前缓冲区开启 `apheleia-mode`。访问本地文件且未缩窄的 Go 源码缓冲区在写盘前运行格式化器，随正常保存写盘一次。

## 保留的 Emacs `C-c` / `C-x` 前缀

| 键 | 操作 |
| --- | --- |
| `C-c c a` / `O` / `r` / `f` | Eglot 代码操作、整理导入、重命名、格式化缓冲区 |
| `C-c c d` / `R` / `i` / `t` | 查找定义、引用、实现、类型定义 |
| `C-c c I` / `x` | 切换 Eglot inlay hints、重连服务器 |
| `C-c c n` / `p` / `e` | 下一条、上一条 Flymake 诊断，当前缓冲区诊断列表（随 Flymake 启用） |
| `C-c c h` | `eldoc-box-help-at-point` |
| `C-c c F`、`C-c t f` | 用 Apheleia 手动格式化当前缓冲区、切换当前缓冲区的保存自动格式化（`apheleia-mode`） |
| `C-c c o` | C/C++ 头文件与源文件互跳（`ff-find-other-file`） |
| `C-c c b` / `T` / `l` | `rust-ts-mode` 中运行 Cargo check / test / clippy |
| `C-x g`、`Ctrl+Shift+G`、`C-c g g` | 打开 Magit 状态 |
| `C-c g d`、`C-c g f` | Magit 命令菜单、文件菜单 |
| `C-c g n` / `p` / `r` / `s` / `=` | 下一处、上一处改动，还原改动，暂存改动，查看改动块 |
| `C-c t t`、`C-c t c` | 切换 Vterm、按当前目录打开 Vterm |
| `C-c o p`、`C-c o P` | 切换 Treemacs、选中 Treemacs 窗口 |
| `C-x p f` / `b` / `c` | 项目内查找文件、项目缓冲区、项目编译 |
| `C-x p p`，选项目后按 `f` / `g` / `m` / `t` / `d` | 在所选项目中查找文件、用 Consult 做 ripgrep 搜索、打开 Magit 状态、Vterm 或 Dired |
| `C-x b`、`C-x 4 b`、`C-x p b` | `consult-buffer`、另一窗口版本、项目缓冲区 |
| `M-g g` / `i` / `I` / `f` | 跳转行、`consult-imenu`、多缓冲区 imenu、`consult-flymake` |
| `M-s l` / `L` / `r` | `consult-line`、`consult-line-multi`、`consult-ripgrep` |
| `M-s f` | `consult-fd` |
| `M-y` | `consult-yank-pop` |
| `C-.`、`C-h B` | `embark-act`、`embark-bindings` |

## 缺包回退

Vterm Toggle、Treemacs、Magit、Diff-hl、Apheleia 等第三方包的专用键位只在对应包可用时注册。`C-c c` 等前缀也包含 Eglot、Flymake、C/C++ 主模式提供的内置绑定。下表列出带回退的入口。

| 键 | 首选命令 | 缺包回退 |
| --- | --- | --- |
| `Cmd+P` | `project-find-file` | `find-file`（不在项目内） |
| `Cmd+F` | `consult-line` | `isearch-forward` |
| `Cmd+Shift+F` | `consult-ripgrep` | `project-find-regexp` |
| `Cmd+Shift+O` | `consult-imenu` | `imenu` |
| `Cmd+Shift+M`（Flymake 开启时） | `consult-flymake` | `flymake-show-buffer-diagnostics` |
| `Cmd+.` | `eglot-code-actions` | `embark-dwim`，再退到 `complete-symbol` |
| `Cmd+K Cmd+I` | `eldoc-box-help-at-point` | `eldoc-print-current-symbol-info` 或 `describe-symbol` |
| `Option+Shift+F` | `apheleia-format-buffer` | `eglot-format-buffer`，再退到 `indent-region` |
