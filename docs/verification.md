# 修改后的验证

用目标版本的 `emacs`。从仓库根目录运行括号检查，并在临时副本中刷新 quickstart 和字节编译，保留原配置目录中的包、缓存与本地设置。

```sh
emacs -Q --batch --eval '(dolist (file (append (list "early-init.el" "init.el")
                                                (directory-files "lisp" t "[.]el$")
                                                (directory-files "tests" t "[.]el$")))
  (with-temp-buffer (insert-file-contents file) (emacs-lisp-mode) (check-parens)))'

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

括号检查须无输出，quickstart 刷新与字节编译须无错误，仓库 Elisp 须无编译警告。当前使用的 Magit 4.7.2 会在首次生成 quickstart 时报告 `magit-view-git-manual-method` 的自由变量警告。遇到该版本时，在临时副本中用下面的命令替换刷新步骤，再继续字节编译。

```sh
env -u EMACS_BOOTSTRAP emacs --batch --init-directory "$check_dir" \
  -l early-init.el -l init.el --eval '(require (quote magit-base))' \
  -f my/update-package-quickstart
```

日常包更新后在实际配置中运行 `M-x my/update-package-quickstart`，然后重启。

## 空包离线验收

从仓库根目录创建独立的空包目录测试。运行以下非 batch 会话需要终端。macOS 上的 `sandbox-exec` 在该会话中禁止网络。

```sh
empty_dir=$(mktemp -d "${TMPDIR:-/tmp}/emacs31-empty.XXXXXX")
mkdir "$empty_dir/elpa"
cp early-init.el init.el "$empty_dir/"
cp -R lisp "$empty_dir/"
sandbox-exec -p '(version 1) (allow default) (deny network*)' \
  env -u EMACS_BOOTSTRAP emacs -nw --init-directory "$empty_dir" --eval \
  '(unless (and (not init-file-had-error)
                (memq (quote modus-vivendi-tinted) custom-enabled-themes)
                (find-file-name-handler "sample.gz" (quote insert-file-contents))
                (file-remote-p "/ssh:example.invalid:/tmp")
                (null (directory-files package-user-dir nil "^[^.]")))
     (error "Empty package profile failed"))'
```

启动后确认没有出现 `Empty package profile failed`。该断言检查初始化错误、`modus-vivendi-tinted` 主题、`.gz` 与 TRAMP 文件名处理器，以及 `package-user-dir` 中是否有非隐藏条目。可在 `*scratch*` 输入几行文字验证基本编辑，用 `C-x C-c` 退出。

## 带包启动实测

检查 `*Messages*` 的启动报告。在带包的配置目录进行至少三次全新进程启动，每次记录 `emacs-init-time`、`gcs-done`、`startup-elapsed`，并核查延迟加载。可使用临时副本复测。使用 `C-x C-c` 退出每次会话，变更启动路径时同时复测 GUI。

```sh
env -u EMACS_BOOTSTRAP emacs -nw --init-directory "$PWD" --eval \
  '(add-hook (quote emacs-startup-hook)
             (lambda ()
               (message "Deferred features loaded: %S"
                        (seq-filter (lambda (feature)
                                      (or (memq feature (quote (init-eglot-corfu eglot corfu cape yasnippet magit vterm treemacs dashboard consult apheleia)))
                                          (string-prefix-p "init-eglot-corfu-" (symbol-name feature))))
                                    features)))
             95)'
```

GUI 复测时去掉 `-nw`。上述命令带有 `--eval` 参数且不访问项目文件，期望输出 `Deferred features loaded: nil`。基准数据见 [启动实测](languages-and-setup.md#启动实测)。

修改补全配置后，在临时副本根目录运行以下命令，核对对应库加载后的变量值。目标 Emacs 的 `use-package` 默认通过 Custom theme 应用 `:custom`。如果库把选项改为普通 `defvar`，在库加载前登记的值可能不会生效。`yas-verbosity` 由配置在 `:init` 中直接设置。

```sh
env -u EMACS_BOOTSTRAP emacs --batch --init-directory "$PWD" -l early-init.el -l init.el \
  --eval '(run-hooks (quote after-init-hook))' \
  --eval '(progn (require (quote corfu)) (require (quote corfu-auto)) (require (quote corfu-popupinfo))
                 (require (quote cape)) (require (quote eglot)) (require (quote yasnippet))
                 (message "auto=%S delay=%S prefix=%S trigger=%S preselect=%S preview=%S count=%S popupinfo=%S/%S delay2=%S hide=%S dabbrev-buf=%S yas-verb=%S ignored=%S"
                          corfu-auto corfu-auto-delay corfu-auto-prefix corfu-auto-trigger
                          corfu-preselect corfu-preview-current corfu-count
                          corfu-popupinfo-max-width corfu-popupinfo-max-height
                          corfu-popupinfo-delay corfu-popupinfo-hide cape-dabbrev-buffer-function
                          yas-verbosity eglot-ignored-server-capabilities))'
```

期望包含 `auto=t delay=0.25 prefix=2 trigger="" preselect=first preview=nil count=12 popupinfo=70/15 delay2=(nil . 0.5) hide=t dabbrev-buf=current-buffer yas-verb=0 ignored=(:documentOnTypeFormattingProvider)`。

## 异步补全回归

使用目标 Emacs、仓库的 ELPA 包和 Python 3。从仓库根目录运行：

```sh
emacs -Q --batch -l tests/eglot-corfu-test.el -f ert-run-tests-batch-and-exit
emacs -Q --batch -l tests/completion-fallback-test.el -f ert-run-tests-batch-and-exit
```

ERT 在临时目录中通过 stdio 连接模拟服务器。覆盖首字符及服务器触发串、首轮计时器重置、`didChange` 顺序、完整和不完整列表、取消与回包顺序、CAPF 回退、文档与显式编辑，并拦截自动路径的同步 RPC。首轮计时器测试会放大延迟以避免时钟竞争。真实 C++ 回归还需要可用的 `clangd` 和 `c`、`cpp` 两个语法库。找不到 `clangd` 时跳过该用例。

Cape 回归覆盖小缓冲区的全范围扫描、大缓冲区的附近候选、窗口边缘的完整标识符、用户缩窄、CAPF 元数据和待处理输入。

一次使用独立探针的 300 ms mock 对照中，以 4 ms 间隔输入 `Widget` 时，加入 10 ms 窗口后，补全请求由 6 次降为 1 次，取消由 5 次降为 0 次，`didChange` 由 6 次合并为 1 次，服务器收到的最终文本为 `Widget`。30 ms 间隔超出合并窗口，对照的两组均发送 6 次补全请求。

```sh
emacs -Q --batch -l tests/eglot-corfu-test.el -f my/ec-test-benchmark
```

batch 探针用模拟的弹窗显示测量按键命令与 hook、发包及预计算交接。核对三个 p95 门禁。按键路径不超过 2 ms，已有不完整列表的增量同步场景从命令结束到发出补全请求不超过 5 ms，预计算交接低于 2 ms。探针分别记录 100、1,000、10,000 候选的本地刷新与 GC，并用 100 候选和 0/30/300 ms mock 延迟测量发包路径。命令结束后须对照输出判断门禁，退出码只表示探针是否正常执行。

发包探针输出两组数据。`sync=full` 对应 `didChange` 的 `syncKind=1`，`sync=incremental` 对应 `syncKind=2`。

GUI 重绘门禁需要独立的图形探针，从 Emacs 接收 JSON-RPC 补全回复计时，到原生图形会话中的 `(redisplay t)` 返回为止。100 候选的 p95 须不超过 8 ms，1,000 候选须不超过 16 ms。另记首次创建子 frame 的冷态样本、复用子 frame 的暖态样本、mock 延迟、连续输入间隔及 GC。历史屏幕采样以 ScreenCaptureKit 的 60 fps 帧记录色标首次可见的时间，供观察系统合成与采样延迟。

下表记录 2026-12-09 在 Apple M5 上的一批历史样本。mock 延迟为 0 ms，每组 100 个暖态样本，另各一条冷态样本，单位为 ms。

| 候选规模 | 预计算交接 p95 | 回复到达至 NS 重绘返回 p95 | 回复到达至像素可见 p95 | 冷态像素 |
| --- | ---: | ---: | ---: | ---: |
| 100 | 0.018 | 3.91 | 33.33 | 28.42 |
| 1000 | 0.017 | 11.05 | 41.08 | 34.01 |

另一次 300 ms mock 的屏幕采样确认首字符可在服务器回复前可见。

2026-12-09 输入延迟复测中，100 / 1000 候选的 NS 重绘返回 p95 为 5.25 / 12.30 ms，两档均通过。`c++-mode` 的混合输入 batch 按键 p95 为 1.13–1.38 ms，发包 p95 为 0.44–0.53 ms。30 ms mock 的分阶段探针显示，主要开销在 `cc-mode` 的修改钩子。同一探针换成 `c++-ts-mode` 测得按键 p95 为 0.64 ms。另一次对照测试在开启 Font Lock 后测得 `c++-mode` 为 1.57 ms，`c++-ts-mode` 为 0.79 ms，均通过 2 ms 按键门禁。该对照测量不含 GUI 重绘。

在图形会话用 `emacs --init-directory "$PWD"` 打开源码，输入首字母或语言服务器的触发串。在弹窗中继续输入和删除，检查选择、文档、导入及一次撤销。用 `emacs -nw --init-directory "$PWD"` 复查终端，无子 frame 支持时用 `M-TAB` 或 `C-M-i` 调用原生补全。需要固定响应时，在源码缓冲区用 `C-u M-x eglot` 指定 `python3 /绝对路径/tests/mock-completion-lsp.py --delay 0.3 --scenario incomplete` 作为服务器。需要记录协议时附加 `--log` 和本次会话专用的新路径，模拟服务器会向该文件追加。

## 场景复测

涉及终端、语言或保存链路的改动，还需实际触发相应模式和命令：

- 在 `vterm-mode` 中确认裸 `<escape>` 透传到终端，行号、`hl-line` 和 `show-paren` 已关闭。
- 修改 `diff-hl` 刷新链路后，用 `emacs -Q --batch -l tests/diff-hl-test.el -f ert-run-tests-batch-and-exit` 核对慢差异进程返回前可继续处理另一缓冲区的编辑、两个文件的标记分别落在正确行，以及取消进程后排队的刷新继续执行。
- 移除或模拟缺失语法库，确认 `go-ts-mode` / `rust-ts-mode` / Markdown 的回退模式。
- 在 C++ 缓冲区用 `c++-ts-mode` 连上真实 `clangd`，在 `int main() {|}` 的 `{` 后按 RET。结果须为三行，依次是 `int main() {`、两个空格和 `}`。光标停在第 2 行，`(current-column)` 返回 2。另用 `M-: (memq :documentOnTypeFormattingProvider eglot-ignored-server-capabilities)` 核对忽略设置。
- 在 C++ 缓冲区等待自动弹窗后用 `TAB` 与 `RET` 分别接受候选；用 `↓`/`↑`/`C-n`/`C-p` 切换；`M-d` 开关文档浮窗，`M-n`/`M-p` 滚动；`Escape` 关闭弹窗；`M-TAB`/`C-M-i`/`M-<escape>` 手动触发。
- 在服务器提供 `Widget` 时，输入小写 `wid` 应能匹配。用 `M-: (list (local-variable-p 'completion-ignore-case) completion-ignore-case)` 核对当前缓冲区的局部设置，期望为 `(t t)`。Orderless 默认还会对全小写输入应用智能大小写。
- 确认 LSP 片段由 yasnippet 展开：选择 `Widget(std::string)` 这类带参数的候选，占位符跳转用 `TAB`。
- 确认非独占回退：在 clangd 无候选的位置（如注释后的普通单词前缀）仍能获得 `cape-dabbrev`/`cape-keyword` 候选，而不是空弹窗；`cape-dabbrev` 只扫描当前缓冲区，并在 `(input-pending-p)` 为真时跳过，不阻塞待处理按键。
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
