# 修改后的验证

用目标版本的 `emacs`。从仓库根目录运行。

## 验证分类

验证分两类，执行方式不同：

- **自动门禁**：在无 tty 的 `emacs --batch` 会话中运行，agent 可直接执行，必须全部通过（括号检查无输出、quickstart 刷新与字节编译无错误、空包验收退出码为 0、ERT 全绿）。
- **需人工执行**：依赖真实终端、图形 frame 或实际按键注入，agent 环境（无 tty）无法自动化。批处理里 `emacs -nw` 会报错或挂起，`script` 包装同样会挂，不要用这类手段绕过；直接按“需人工执行”清单交给人工逐项确认。

先跑完全部自动门禁；涉及启动、终端、语言或保存链路的改动，再按需人工项复测。

## 自动门禁（`emacs --batch`，无 tty）

### 括号检查

```sh
emacs -Q --batch --eval '(dolist (file (append (list "early-init.el" "init.el")
                                                (directory-files "lisp" t "[.]el$")
                                                (directory-files "tests" t "[.]el$")))
  (with-temp-buffer (insert-file-contents file) (emacs-lisp-mode) (check-parens)))'
```

括号检查须无输出。

### 临时副本 quickstart 与字节编译

在临时副本中刷新 quickstart 和字节编译，保留原配置目录中的包、缓存与本地设置。

```sh
(
  set -eu
  check_dir=$(mktemp -d "${TMPDIR:-/tmp}/emacs31-check.XXXXXX")
  mkdir "$check_dir/elpa"
  cp early-init.el init.el "$check_dir/"
  cp -R lisp "$check_dir/"
  if [ -d elpa ]; then rsync -a --exclude=gnupg/ elpa/ "$check_dir/elpa/"; fi
  cd "$check_dir"
  env -u EMACS_BOOTSTRAP emacs --batch --init-directory "$check_dir" \
    -l early-init.el -l init.el -f my/update-package-quickstart
  env -u EMACS_BOOTSTRAP emacs --batch --init-directory "$check_dir" \
    -l early-init.el -l init.el -f batch-byte-compile early-init.el init.el lisp/*.el
)
```

quickstart 刷新与字节编译须无错误，仓库 Elisp 须无编译警告。当前使用的 Magit 4.7.2 会在首次生成 quickstart 时报告 `magit-view-git-manual-method` 的自由变量警告。遇到该版本时，在临时副本中用下面的命令替换刷新步骤，再继续字节编译。

```sh
env -u EMACS_BOOTSTRAP emacs --batch --init-directory "$check_dir" \
  -l early-init.el -l init.el --eval '(require (quote magit-base))' \
  -f my/update-package-quickstart
```

MELPA 的 LSP Mode 20261203.1354 也包含若干引用其他 LSP 模块的 autoload。若 quickstart 字节编译报这些引用的警告，可让刷新用的批处理进程先加载对应模块，再执行常规字节编译。

```sh
env -u EMACS_BOOTSTRAP emacs --batch --init-directory "$check_dir" \
  -l early-init.el -l init.el \
  --eval "(mapc #'require '(magit-base lsp-mode lsp-completion lsp-diagnostics lsp-inline-completion lsp-cobol))" \
  -f my/update-package-quickstart
```

日常包更新后在实际配置中运行 `M-x my/update-package-quickstart`，然后重启。

### 空包离线验收（batch）

从仓库根目录创建独立的空包目录测试。这是 batch 会话，不需要终端；macOS 的 `sandbox-exec` 在其中禁止网络。批处理用 `-l` 加载配置不会自动触发 `after-init-hook`，因此显式补一次 `(run-hooks 'after-init-hook)`，让 `my/restore-file-name-handlers` 恢复 `.gz` 与 TRAMP 处理器后再断言。

```sh
empty_dir=$(mktemp -d "${TMPDIR:-/tmp}/emacs31-empty.XXXXXX")
mkdir "$empty_dir/elpa"
cp early-init.el init.el "$empty_dir/"
cp -R lisp "$empty_dir/"
(
  cd "$empty_dir"
  sandbox-exec -p '(version 1) (allow default) (deny network*)' \
    env -u EMACS_BOOTSTRAP emacs --batch --init-directory "$empty_dir" \
      -l early-init.el -l init.el \
      --eval '(run-hooks (quote after-init-hook))' \
      --eval '(unless (and (not init-file-had-error)
                           (memq (quote modus-vivendi-tinted) custom-enabled-themes)
                           (find-file-name-handler "sample.gz" (quote insert-file-contents))
                           (file-remote-p "/ssh:example.invalid:/tmp")
                           (null (directory-files package-user-dir nil "^[^.]")))
                (error "Empty package profile failed"))'
)
```

退出码为 0 即通过（`(run-hooks 'after-init-hook)` 可能打印 recentf 清理信息，属正常）。该断言检查初始化错误、`modus-vivendi-tinted` 主题、`.gz` 与 TRAMP 文件名处理器，以及 `package-user-dir` 中是否有非隐藏条目。

### ERT 回归

使用目标 Emacs、仓库的 ELPA 包与 Python 3。从仓库根目录运行以下命令。`tests/lsp-company-test.el` 里的真实 C++ 用例需要可用的 `clangd` 和 C、C++ Tree-sitter 语法库。

```sh
emacs -Q --batch -l tests/lsp-company-test.el -f ert-run-tests-batch-and-exit
emacs -Q --batch -l tests/completion-fallback-test.el -f ert-run-tests-batch-and-exit
emacs -Q --batch -l tests/gc-idle-test.el -f ert-run-tests-batch-and-exit
emacs -Q --batch -l tests/cmd-w-test.el -f ert-run-tests-batch-and-exit
emacs -Q --batch -l tests/diff-hl-test.el -f ert-run-tests-batch-and-exit
emacs -Q --batch -l tests/workspace-symbol-test.el -f ert-run-tests-batch-and-exit
emacs -Q --batch -l tests/vertico-directory-test.el -f ert-run-tests-batch-and-exit
emacs -Q --batch -l tests/consult-filter-test.el -f ert-run-tests-batch-and-exit
```

LSP 测试进程不会加载 `early-init.el`，因此在加载包之前自行设置 `LSP_USE_PLISTS`，与 lsp 包的编译方式保持一致。若该用例报告 plist 相关的失败，先按[语言支持](languages-and-setup.md#多语言支持)中的步骤重装 lsp 包，而不是放宽断言。

`emacs -Q --batch` 不加载 `early-init.el`，其原生编译产物写入 `~/.emacs.d/eln-cache/`；常规会话经 `startup-redirect-eln-cache` 写入 `var/eln-cache/`。两处并存是正常现象，不是缓存损坏：怀疑缓存问题时删除这两个目录和 `var/package-quickstart.el`，再用 `M-x my/update-package-quickstart` 重建。

`cmd-w-test` 核对 `Cmd+W` 的分层行为：一个 tab 只剩一个分屏时关闭该 tab 并保留缓冲区，tab 内有多个分屏时只关分屏，Dired 在唯一窗口中被 kill、在 tab 中随 tab 关闭而保留，以及 `*Messages*`、`*eldoc*` 这类日志缓冲区永不被关闭。批处理下用 `tab-bar-mode` 与 frame 参数 `tab-bar-lines` 模拟多 tab。

`diff-hl-test` 核对慢差异进程返回前可继续处理另一缓冲区的编辑、两个文件的标记分别落在正确行，以及取消进程后排队的刷新继续执行。

`vertico-directory-test` 核对 minibuffer 的删除键：`DEL` 是 `vertico-directory-delete-char`（单字符，仅在 file 类别且光标紧跟 `/` 时回退一级目录），`M-DEL` 是 `vertico-directory-delete-word`。旧的 `DEL` 绑定为 `vertico-directory-delete-word` 且不检查类别，单字的命令输入（如 `M-x vterm`）按一次退格会清空全部内容。批处理无法启动真实 minibuffer，用例在临时缓冲区中桩替 `minibuffer-prompt-end` 与 `vertico--metadata-get`。

`consult-filter-test` 核对 `C-x b` 的可见性：`my/internal-buffer-names` 中每个名称都有对应的 `consult-buffer-filter` 正则，日志与包状态缓冲区（`*Messages*`、`*Warnings*`、`*dashboard*`、`*lsp-*`、`*apheleia-*` 等）既不出现在默认候选里、又能从 hidden-buffer 源取回，而 `*scratch*`、文件缓冲区、`*Help*`、`*grep*` 与 Vterm 仍然列出。

`gc-idle-test` 核对自适应空闲回收：延迟等于因子乘上次实测耗时并受上下界夹取、`my/collect-garbage` 记录耗时且在 minibuffer 活跃时既不回收也不覆盖测量值、回调重排同一个计时器对象并保留在 `timer-idle-list`、从回调重排时等待下一段空闲（`timer--triggered` 为 `t`，不等待则空闲时会反复全量回收）、非空闲时重排立即生效、重复 `my/arm-gc-idle-timer` 不会报错且能复活已触发或已取消的计时器（`my/reload-init` 依赖这一点），以及没有 `post-command-hook` 条目。批处理会话从不空闲（`current-idle-time` 返回 `nil`），因此用例直接调用回调并用 `timer-event-handler` 的方式驱动计时器，不等待真实空闲。

## 需人工执行（交互式，agent 无法自动化）

以下门禁依赖真实终端、图形 frame 或实际按键注入。agent 无 tty，批处理里 `emacs -nw` 会报错或挂起，`script` 包装同样会挂；不要尝试绕过，按清单交给人工逐项确认。

### 带包启动实测

检查 `*Messages*` 的启动报告。在带包的配置目录进行至少三次全新进程启动，每次记录 `emacs-init-time`、`gcs-done`、`startup-elapsed`，并核查延迟加载。可使用临时副本复测。使用 `C-x C-c` 退出每次会话，变更启动路径时同时复测 GUI（去掉 `-nw`）。该步骤需要真实启动序列与终端，属交互式门禁。

```sh
env -u EMACS_BOOTSTRAP emacs -nw --init-directory "$PWD" --eval \
  '(add-hook (quote emacs-startup-hook)
             (lambda ()
               (message "Deferred features loaded: %S"
                        (seq-filter (lambda (feature)
                                      (memq feature (quote (lsp-mode lsp-completion lsp-pyright company company-capf cape yasnippet magit vterm treemacs dashboard consult consult-lsp apheleia))))
                                    features)))
             95)'
```

GUI 复测时去掉 `-nw`。上述命令带有 `--eval` 参数且不访问项目文件，期望输出 `Deferred features loaded: nil`。基准数据见 [启动实测](languages-and-setup.md#启动实测)。

### 补全与语言服务回归（真实按键）

确认 LSP 管理的缓冲区使用原生 CAPF（`lsp-completion-provider` 为 `:none`）。用 `M-: (list company-backends company-idle-delay company-minimum-prefix-length)` 查看当前缓冲区设置：LSP 补全启用时返回 `((company-capf) 0.01 1)`，普通缓冲区返回 `((company-capf) 0.25 2)`；关闭 LSP 补全后应恢复原局部设置。用 `M-: company-frontends` 与 `M-: company-format-margin-function` 核对补全窗口使用 `company-childframe-frontend` 且没有图标列（`nil`，候选文本从行首开始）。用 `M-: completion-at-point-functions` 核对只有一个 LSP 候选源且其余 CAPF 保留。空候选、关闭语言服务与缺包场景应保留本地补全。

用 `tests/mock-completion-lsp.py --delay 0.3 --resolve ok --resolve-delay 0.3 --scenario incomplete --honor-cancel --log <新路径>` 作为临时 clangd 联系命令，每次使用独立日志。对照已有弹窗与尚未弹窗的场景，从外部 TTY 或 NS 实际注入按键，待日志确认发出 `textDocument/completion` 后发送下一键。记录写入按键到文本插入、命令结束和候选出现的独立耗时，确认新键在服务器回包前写入、最终文本完整、协议中有取消、浏览候选期间没有 `completionItem/resolve`。停下来时确认候选出现，再手动用 `M-h` 验证文档查询。用 `revision` 场景核对菜单打开后服务器更换候选的行为。

在原生图形会话对照 100 和 1,000 候选，从回复到 `(redisplay t)` 返回的 p95 门限分别为 10 ms 和 16 ms，另记首次弹窗的冷态开销。有菜单时复测空候选回退、导入、片段、一键撤销的实际粒度，以及 `TAB`、`RET` 和手动文档键。终端无子 frame 支持时验证 `M-TAB` 或 `C-M-i` 能调用原生补全。

稳态 GC 阈值用同一探针对照过 64、96 和 128 MiB：0 ms mock、10 ms 自动补全延迟、C++ Tree-sitter 模式，1,000 候选每档两轮、每轮 120 个暖态样本。GC 计数只涵盖回复到重绘返回的区间，RSS 取两轮各自的进程峰值。采用 96 MiB。

| 稳态阈值 | 重绘 p95 | 重绘 p99 | 最慢重绘 | 重绘期间 GC | 峰值 RSS |
| --- | ---: | ---: | ---: | ---: | ---: |
| 64 MiB | 13.31 ms | 59.33 ms | 66.05 ms | 8 | 292–294 MiB |
| 96 MiB | 11.70 ms | 19.32 ms | 66.56 ms | 2 | 319–320 MiB |
| 128 MiB | 13.46 ms | 66.16 ms | 74.76 ms | 4 | 357–363 MiB |

落盘后以实际启动配置复测，100 / 1,000 候选的 p95 为 8.97 / 11.46 ms，两档均通过。300 ms mock 下已有弹窗时以 80 ms 间隔输入，单键插入延迟最高 3.34 ms。这些数据来自 Company 迁移后的探针，换机器或改配置后须重测。使用多字符触发串的 mock 在缓冲区开头会触发当前 LSP Mode 的前缀范围错误，可在有至少两个前置字符的位置复测。

### 场景复测

涉及终端、语言或保存链路的改动，还需实际触发相应模式和命令：

- 在 `vterm-mode` 中确认裸 `<escape>` 透传到终端，行号、`hl-line` 和 `show-paren` 已关闭。
- 移除或模拟缺失语法库，确认 `go-ts-mode` / `rust-ts-mode` / Markdown 的回退模式。
- 在图形窗口打开含多个多行函数的 C++ 或 Python 文件。确认函数起始行左侧有箭头，点击一次折叠，再点击一次展开。修改函数起始行后，确认 Git 差异标记和折叠箭头可同时显示。用 `Option+Cmd+[` 和 `Option+Cmd+]` 复测单块折叠与展开，再用 `Cmd+K Cmd+0` 折叠顶层块、用 `Cmd+K Cmd+J` 展开全部。在终端打开同一个文件，确认折叠标记显示在行尾，并复测 `C-c @` 下的折叠按键。
- 在 C++ 缓冲区用 `c++-ts-mode` 连上真实 `clangd`，在 `int main() {|}` 的 `{` 后按 RET。结果须为三行，依次是 `int main() {`、两个空格和 `}`。光标停在第 2 行，`(current-column)` 返回 2。另用 `M-: lsp-enable-on-type-formatting` 核对结果为 `nil`。
- 在 C++ 缓冲区等待自动弹窗后用 `TAB` 与 `RET` 分别接受候选；用 `↓`/`↑`/`C-n`/`C-p` 切换并确认到达末尾后回到开头；`M-h` 打开选中候选的文档；`Escape` 关闭弹窗；`M-TAB`/`C-M-i`/`M-<escape>` 手动触发。确认首个候选默认选中，且输入新字符时不会把选中候选写入缓冲区。
- 在 Python（pyright/basedpyright）缓冲区于 `print("x")` 之后输入 `)`，确认不弹出关键词补全菜单；在没有任何单词前缀的位置单独按 `TAB`，确认只做缩进、不弹出补全；而输入 `obj.`、`obj[` 等触发字符后仍会弹出补全。
- 在服务器提供 `Widget` 时，输入小写 `wid` 应能匹配。用 `M-: (list (local-variable-p 'completion-ignore-case) completion-ignore-case)` 核对当前缓冲区的局部设置，期望为 `(t t)`。Orderless 默认还会对全小写输入应用智能大小写。
- 确认 LSP 片段由 yasnippet 展开：选择 `Widget(std::string)` 这类带参数的候选，占位符跳转用 `TAB`。
- 确认本地回退：在 clangd 完全不接管的位置（如注释后的普通单词前缀）仍能获得 `cape-dabbrev`/`cape-keyword` 候选；`cape-dabbrev` 只扫描当前缓冲区，并在 `(input-pending-p)` 为真时跳过，不阻塞待处理按键。服务器接管但返回空列表时，Company 不显示候选窗口，与 VS Code 一致。
- 用包含可格式化内容的本地源码复测。未开 `apheleia-mode` 时保存 C/C++/Python/Go/Rust 文件，确认保存过程没有重新格式化。再在未缩窄的本地 Go 源码缓冲区开启 `apheleia-mode`，确认缓冲区局部 `before-save-hook` 调用了可用的 Go 格式化器，格式化结果随正常保存写盘一次。
- 在 Rust workspace 成员中格式化，确认 `rustfmt` 使用离线 Cargo metadata 解析出的 edition。
- 绑定变更后按 [`keybindings.md`](keybindings.md) 抽查 `Cmd` 键、`Cmd+K` 前缀与 Cmd+鼠标左键跳转。
- 字体或图标变更后，在图形会话里检查默认 face 的 family 与 `(my/code-font-family)` 一致。安装了 `Maple Mono NF CN` 时，ASCII 和中文 `han` 字形均由它渲染。缺失时确认正文命中 `SF Mono` 或 `Menlo`，中文命中 `PingFang SC`。在新建的图形 frame 上复查，可用 `(font-get (font-at (point)) :family)` 检查光标下的字形。
- 使用 `string-pixel-width` 检查图标。图标的 1 em 步进宽度应大于正文 ASCII 字符的步进宽度。下面的检查在图形会话中应输出 `t`。

  ```elisp
  (let* ((fr (selected-frame))
         (icon (string-pixel-width (propertize (string #xe61d) 'face 'default)))
         (char (string-pixel-width (propertize "a" 'face 'default))))
    (and (display-graphic-p fr) (> icon char)))
  ```

  再确认 `nerd-icons-font-family` 指向已安装的图标字体，且 Treemacs 目录图标与 `doom-modeline` 主模式图标均无右侧裁切。
- 在带包的临时副本中批量加载 `early-init.el` 和 `init.el`，再评估下面的 Elisp。绑定 `noninteractive` 模拟交互会话。已安装字体和 TTY 两种场景均应保留尝试标记为 `nil`，可以用桩函数确认安装器未被调用。

  ```elisp
  (require 'cl-lib)
  (let ((noninteractive nil)
        (my/nerd-font-install-attempted nil)
        (loaded (featurep 'nerd-icons)))
    (cl-assert (locate-library "nerd-icons"))
    (cl-letf (((symbol-function 'nerd-icons-install-fonts)
               (lambda (&rest _) (error "Unexpected font download"))))
      (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) t))
                ((symbol-function 'find-font) (lambda (&rest _) (font-spec :family "stub"))))
        (my/ensure-nerd-icon-font))
      (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) nil))
                ((symbol-function 'find-font) (lambda (&rest _) nil)))
        (my/ensure-nerd-icon-font)))
    (cl-assert (not my/nerd-font-install-attempted))
    (cl-assert (eq loaded (featurep 'nerd-icons))))
  ```

  模拟缺失时先加载 `nerd-icons`，再将 `noninteractive`、`my/nerd-font-install-attempted` 动态绑定为 `nil`，让 `display-graphic-p` 返回 `t`、`find-font` 返回 `nil`，并用桩替换 `my/setup-fonts`。将安装器替换为计数桩后，连续调用检查函数两次，计数应为 1。重新绑定尝试标记为 `nil`，将安装器替换为抛出 `offline` 的桩后，检查函数应记录 `Nerd Font install skipped: offline` 并返回。
