# 快捷键参考

本页与 `lisp/init-editor.el`、`lisp/init-ui.el`、`lisp/init-completion.el`、`lisp/init-tools.el` 和 `lisp/init-dev.el` 中的实际绑定保持一致。

`Cmd` 在 macOS GUI 中映射为 Emacs 的 `s-`，`Option` 映射为 `M-`，`Ctrl` 仍是 `C-`。大写字母表示同时按下 Shift。`Cmd+K` 是独立前缀，按下后再接一个 `Cmd` 组合键。插件绑定要求相关包已安装，模式专用键只在对应模式生效；缺包时 `init-editor.el` 的绑定退回内置命令（`isearch`、`imenu`、`project-find-regexp`、`indent-region` 等）。Which-Key 会为 `s-k`、`C-c c`、`C-c g`、`C-c t`、`C-c o` 和 `C-x p` 显示分组名。

## 文件、窗口与标签页

| 键 | 操作 |
| --- | --- |
| `Cmd+P` | 查找项目文件；不在项目内时退回 `find-file` |
| `Cmd+Shift+P`、`F1` | `M-x` |
| `Cmd+O` | `find-file` |
| `Cmd+N` | 新建空缓冲区 `untitled` |
| `Cmd+S`、`Cmd+Shift+S`、`Option+Cmd+S` | 保存、另存为、保存所有缓冲区 |
| `Cmd+Q` | 保存后关闭全部缓冲区并退出 |
| `Cmd+,` | 打开本配置的 `init.el` |
| `Cmd+\` | 向右分屏并选中新窗口 |
| `Cmd+T`、`Cmd+W`、`Cmd+Shift+T` | 新建标签页、关闭标签页、恢复关闭的标签页 |
| `Cmd+1` 至 `Cmd+9`、`Cmd+{` / `Cmd+}`、`Option+Cmd+←/→` | 选择第 N 个标签页、上一个/下一个标签页 |
| `Option+Z` | 切换 `visual-line-mode` |
| `Cmd+B`、`Cmd+Shift+E` | 打开 Treemacs、选中 Treemacs 窗口 |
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
| `Cmd+]`、`Cmd+[` | 增加、减少一级缩进 |
| `Cmd+/` | 注释或取消注释当前行（`comment-line`） |
| `Option+Shift+A` | 用块注释包裹当前行或选区 |
| `Cmd+Backspace` | 删除光标到行首的内容 |
| `Cmd+←`、`Cmd+→` | 移到首个非空白字符（再按一次到行首）、移到行尾 |
| `Cmd+↑`、`Cmd+↓` | 缓冲区开头、缓冲区结尾 |
| `Cmd+D` | 选中光标处的符号或单词 |
| `Cmd+\|` | 跳到匹配的括号 |
| `Cmd+=`、`Cmd+-`、`Cmd+0` | 增大、缩小、重置缓冲区字号 |
| `Escape` | 补全弹窗内关闭弹窗；minibuffer 中中止递归编辑，有选区时取消选区，否则 `keyboard-quit` |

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
| `Cmd+F12` | Eglot 查找实现 |
| `Ctrl+-`、`Ctrl+Shift+-` | 返回上一处跳转、前进到下一处跳转（`xref-go-back` / `xref-go-forward`） |

## 代码补全

`corfu-mode` 在 `prog-mode`、`shell-mode`、`eshell-mode` 和 `conf-mode` 缓冲区中启用；输入时自动弹窗（`corfu-auto-delay` 0.1 秒、`corfu-auto-prefix` 1；输入 `.` `:` `>` `/` 时立即弹窗，不受前缀长度限制）。首个候选默认选中，但不会预览插入：继续输入只缩小候选范围，只有 `TAB` 或 `RET` 才插入。LSP 候选经 Cape 包装为非独占，clangd 没有候选时回退到文件名、缓冲区单词与关键字；匹配不区分大小写（缓冲区局部 `completion-ignore-case`）。

| 键 | 操作 |
| --- | --- |
| `Option+Esc` | 在 `corfu-mode` 生效的缓冲区手动触发补全（`completion-at-point`） |
| `Option+Tab`、`Ctrl+Option+I` | 手动触发补全（`M-TAB` / `C-M-i` → `completion-at-point`）。弹窗打开时 `Option+Tab` 改为 `corfu-complete`：插入当前候选，没有选中候选时展开公共前缀 |
| `TAB`、`RET` | 弹窗打开时插入当前候选（`corfu-insert`）；无候选时 `RET` 关闭弹窗 |
| `↓`、`↑`、`C-n`、`C-p` | 切换候选（`corfu-next` / `corfu-previous`），选区循环到首尾 |
| `Option+D` | 切换候选文档浮窗（`corfu-popupinfo-toggle`） |
| `Option+N`、`Option+P` | 上滚、下滚候选文档浮窗（`corfu-popupinfo-scroll-up` / `corfu-popupinfo-scroll-down`） |
| `Escape`、`C-g` | 关闭补全弹窗（`corfu-quit`） |

弹窗之外 `TAB` 仍是 `indent-for-tab-command`：先缩进当前行，已经缩进到位时再触发补全（`tab-always-indent` 为 `complete`）；在 yasnippet 片段占位符内 `TAB` 跳到下一个字段。LSP 片段（snippet）由 yasnippet 展开，占位符沿用同一套 `TAB` 行为。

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
| `Cmd+K Cmd+F` | 格式化选区或整个缓冲区 |
| `Cmd+K Cmd+C` | 注释当前行或选区 |
| `Cmd+K Cmd+U` | 取消注释当前行或选区 |

## LSP、诊断与格式化

| 键 | 操作 |
| --- | --- |
| `Cmd+.` | 代码操作：Eglot 代码操作，其次 `embark-dwim`，最后 `complete-symbol` |
| `F2` | `eglot-rename` |
| `Option+Shift+O` | `eglot-code-action-organize-imports` |
| `Cmd+Shift+M` | 诊断列表（`consult-flymake`，缺包时 `flymake-show-buffer-diagnostics`） |
| `F8`、`Shift+F8` | 下一条、上一条 Flymake 诊断 |
| `Option+Shift+F` | 格式化整个缓冲区：Apheleia，其次 Eglot，最后 `indent-region`。Apheleia 在首次使用时才加载 |
| `Ctrl+;` | `avy-goto-char-timer` 跳转 |

保存时自动格式化默认关闭，保存只写盘。需要自动格式化时用 `C-c t f` 在当前缓冲区开启 `apheleia-mode`；Go 缓冲区由缓冲区局部的 `before-save-hook` 在内存中格式化，仍然只写盘一次。

## 保留的 Emacs `C-c` / `C-x` 前缀

| 键 | 操作 |
| --- | --- |
| `C-c c a` / `O` / `r` / `f` | Eglot 代码操作、整理导入、重命名、格式化缓冲区 |
| `C-c c d` / `R` / `i` / `t` | 查找定义、引用、实现、类型定义 |
| `C-c c I` / `x` | 切换 Eglot inlay hints、重连服务器 |
| `C-c c n` / `p` / `e` | 下一条、上一条 Flymake 诊断，当前缓冲区诊断列表 |
| `C-c c h` | `eldoc-box-help-at-point` |
| `C-c c F`、`C-c t f` | 用 Apheleia 手动格式化当前缓冲区、切换当前缓冲区的保存自动格式化（`apheleia-mode`） |
| `C-c c o` | C/C++ 头文件与源文件互跳（`ff-find-other-file`） |
| `C-c c b` / `T` / `l` | `rust-ts-mode` 中运行 Cargo check / test / clippy |
| `C-x g`、`Ctrl+Shift+G`、`C-c g g` | 打开 Magit 状态 |
| `C-c g d`、`C-c g f` | Magit 命令菜单、文件菜单 |
| `C-c g n` / `p` / `r` / `s` / `=` | 下一处、上一处改动，还原改动，暂存改动，查看改动块 |
| `C-c t t`、`C-c t c` | 切换 Vterm、按当前目录打开 Vterm |
| `C-c o p`、`C-c o P` | 打开 Treemacs、选中 Treemacs 窗口 |
| `C-x p f` / `b` / `c` | 项目内查找文件、项目缓冲区、项目编译 |
| `C-x p` 菜单 `f` / `g` / `m` / `t` / `d` | 查找文件、ripgrep 搜索、Magit 状态、Vterm、Dired |
| `C-x b`、`C-x 4 b`、`C-x p b` | `consult-buffer`、另一窗口版本、项目缓冲区 |
| `M-g g` / `i` / `I` / `f` | 跳转行、`consult-imenu`、多缓冲区 imenu、`consult-flymake` |
| `M-s l` / `L` / `r` | `consult-line`、`consult-line-multi`、`consult-ripgrep` |
| `M-s f` | `consult-fd` |
| `M-y` | `consult-yank-pop` |
| `C-.`、`C-h B` | `embark-act`、`embark-bindings` |

## 缺包回退

未安装的插件不会定义自己的绑定（`Cmd+J`、`Cmd+B`、`Cmd+Shift+E`、`C-c c …`、`C-c g …`、`C-c t …` 等仅在对应包存在时生效）。`init-editor.el` 中的关键入口保留内置回退：

| 键 | 首选命令 | 缺包回退 |
| --- | --- | --- |
| `Cmd+P` | `project-find-file` | `find-file`（不在项目内） |
| `Cmd+F` | `consult-line` | `isearch-forward` |
| `Cmd+Shift+F` | `consult-ripgrep` | `project-find-regexp` |
| `Cmd+Shift+O` | `consult-imenu` | `imenu` |
| `Cmd+Shift+M` | `consult-flymake` | `flymake-show-buffer-diagnostics` |
| `Cmd+.` | `eglot-code-actions` | `embark-dwim`，再退到 `complete-symbol` |
| `Cmd+K Cmd+I` | `eldoc-box-help-at-point` | `eldoc-print-current-symbol-info` 或 `describe-symbol` |
| `Option+Shift+F` | `apheleia-format-buffer` | `eglot-format-buffer`，再退到 `indent-region` |
