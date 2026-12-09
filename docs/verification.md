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

括号检查须无输出，quickstart 刷新与字节编译须无错误，仓库 Elisp 须无编译警告。如果 Magit 4.7.2 在生成的 quickstart 中报告 `magit-view-git-manual-method`，可在临时复制环境刷新命令的 `-f` 前加 `--eval '(require (quote magit-base))'` 预载入该变量定义。日常包更新后在实际配置中运行 `M-x my/update-package-quickstart`，然后重启。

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

验收条件：无 `init-file-had-error`，启用 `modus-vivendi-tinted`，`.gz` 与 TRAMP 文件名处理器可用，`package-user-dir` 为空。

## 带包启动实测

检查 `*Messages*` 的启动报告。带包环境从实际配置目录进行至少三次全新进程启动，每次记录 `emacs-init-time`、`gcs-done`、`startup-elapsed`，并核查延迟加载。使用 `C-x C-c` 退出每次会话，变更启动路径时同时复测 GUI。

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

空白启动时期望 `Deferred features loaded: nil`。基准数据见 [`languages-and-setup.md`](languages-and-setup.md#启动实测)。

延迟加载通过不代表 `:custom` 生效：`use-package :custom` 只对 `defcustom` 有效，设置在 `defvar` 上会静默丢失（插件版本升级后变量定义搬去另一个文件也一样）。修改补全相关设置后，在临时副本里跑一次生效核查：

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

期望输出 `auto=t delay=0.25 prefix=2 trigger="" preselect=first preview=nil count=12 popupinfo=70/15 delay2=(nil . 0.5) hide=t dabbrev-buf=current-buffer yas-verb=0 ignored=(:documentOnTypeFormattingProvider)`；`yas-verb=3` 或 `ignored=nil` 属于 `:custom` 未生效。

## 异步补全回归

使用目标 Emacs、仓库的 ELPA 包和 Python 3。从仓库根目录运行：

```sh
emacs -Q --batch -l tests/eglot-corfu-test.el -f ert-run-tests-batch-and-exit
emacs -Q --batch -l tests/completion-fallback-test.el -f ert-run-tests-batch-and-exit
```

ERT 在临时目录中通过 stdio 连接模拟服务器。覆盖首字符及服务器触发串、10 ms 首轮合并、`didChange` 顺序、完整和不完整列表、取消与回包顺序、CAPF 回退、文档与显式编辑，并拦截自动路径的同步 RPC。若 `clangd` 可用，同时检查 C++ 补全及括号中的回车缩进。

Cape 回归覆盖小缓冲区的全范围扫描、大缓冲区的附近候选、窗口边缘的完整标识符、用户缩窄、CAPF 元数据和待处理输入。

首轮合并用 300 ms mock 复测。以 4 ms 间隔输入 `Widget` 时，补全请求由 6 次降为 1 次，取消由 5 次降为 0 次，`didChange` 由 6 次合并为 1 次，服务器收到的最终文本为 `Widget`。30 ms 间隔超出合并窗口，两次实测均发送 6 次补全请求。本次的 100 / 1000 候选 NS 重绘返回 p95 为 5.84 / 15.85 ms。传统 `c++-mode` 的混合输入 batch 按键 p95 为 1.08–1.36 ms，通过 2 ms 门禁。

```sh
emacs -Q --batch -l tests/eglot-corfu-test.el -f my/ec-test-benchmark
```

batch 探针测量按键、发包及预计算交接成本。按键路径 p95 不超过 2 ms。已打开的不完整列表在命令结束到小增量发包间的 p95 不超过 5 ms，预计算交接 p95 低于 2 ms。首轮普通符号输入的 10 ms 合并窗口单独验证。Emacs 进程内的回复延迟目标是**从 JSON-RPC 补全回复到达起，到 `ns-redisplay` 返回止**，100 候选 p95 `≤8 ms`，1000 候选 p95 `≤16 ms`，两档均 PASS（实测 `3.91 ms` / `11.05 ms`）。区分冷子 frame、暖子 frame、0/30/300 ms 服务器延迟及 10/30 ms 连续输入，并单列 10000 候选和 GC。

`emacs -Q --batch ... -f my/ec-test-benchmark` 现在同时输出 `sync=full` 与 `sync=incremental` 两组线路数据，并注明每组 `didChange` 的 `syncKind`，因此两种同步模式不会混淆。

延迟观测分两类，量纲不同，不可互相替代：

- **回复到达 → NS 重绘返回（进程内，门禁目标）**：自 JSON-RPC 补全回复到达 Emacs 起，到 `ns-redisplay` 返回止。目标为 100/1000 候选的 `≤8 ms` / `≤16 ms`，实测 `3.91 ms` / `11.05 ms`，两档均 PASS。
- **回复到达 → 像素可见（60 fps 合成器观测，非门禁）**：ScreenCaptureKit 以 60 fps 捕获应用窗口，自 JSON-RPC 补全回复到达起，到色标像素首次可见止。它包含 1–2 个 60 Hz VSync 合成帧（每帧 16.67 ms），因此天然比进程内返回晚约 16–33 ms。实测 `33.33 ms` / `41.08 ms`；该数值属于合成器观测，不是上述进程内重绘门禁的失败判据。

下表只列一个明确标注的批次，避免混用不同批次的数据：2026-12-09、Apple M5、0 ms mock、每组 100 个暖态样本，另各一条独立冷态样本，单位为 ms。

| 候选规模 | 预计算交接 p95 | 回复到达至 NS 重绘返回 p95 | 回复到达至像素可见 p95 | 冷态像素 |
| --- | ---: | ---: | ---: | ---: |
| 100 | 0.018 | 3.91 | 33.33 | 28.42 |
| 1000 | 0.017 | 11.05 | 41.08 | 34.01 |

同机 300 ms mock 场景另行测得 batch 按键路径 p95 为 0.242 ms，命令结束到发包 p95 为 0.089 ms；屏幕采样确认首字符可在服务器回复前可见。

2026-12-09 输入延迟复测中，100 / 1000 候选的 NS 重绘返回 p95 为 5.25 / 12.30 ms，两档均通过。`c++-mode` 的混合输入 batch 按键 p95 为 1.13–1.38 ms，发包 p95 为 0.44–0.53 ms。30 ms mock 的分阶段探针显示，主要开销在 `cc-mode` 的修改钩子。同一探针换成 `c++-ts-mode` 测得按键 p95 为 0.64 ms。另一次对照测试在开启 Font Lock 后测得 `c++-mode` 为 1.57 ms，`c++-ts-mode` 为 0.79 ms，均通过 2 ms 按键门禁。该对照测量不含 GUI 重绘。

在图形会话用 `emacs --init-directory "$PWD"` 打开源码，输入首字母或语言服务器的触发串。在弹窗中继续输入和删除，检查选择、文档、导入及一次撤销。用 `emacs -nw --init-directory "$PWD"` 复查终端，无子 frame 支持时用 `M-TAB` 或 `C-M-i` 调用原生补全。需要固定响应时，在源码缓冲区用 `C-u M-x eglot` 指定 `python3 /绝对路径/tests/mock-completion-lsp.py --delay 0.3 --scenario incomplete --log /tmp/mock-completion.jsonl` 作为服务器。

## 场景复测

涉及终端、语言或保存链路的改动，还需实际触发相应模式和命令：

- 在 `vterm-mode` 中确认裸 `<escape>` 透传到终端，行号、`hl-line` 和 `show-paren` 已关闭。
- 修改 `diff-hl` 刷新链路后，用 `emacs -Q --batch -l tests/diff-hl-test.el -f ert-run-tests-batch-and-exit` 核对慢差异进程返回前可继续处理另一缓冲区的编辑、两个文件的标记分别落在正确行，以及取消进程后排队的刷新继续执行。
- 移除或模拟缺失语法库，确认 `go-ts-mode` / `rust-ts-mode` / Markdown 的回退模式。
- 在 C++ 缓冲区用 `c++-ts-mode` 连上真实 `clangd`，在 `int main() {|}` 的 `{` 后按 RET：结果须精确为 `int main() {` / 两个空格 / `}`，光标停在第 2 行第 2 列。这同时验证 `eglot-ignored-server-capabilities` 已屏蔽 `:documentOnTypeFormattingProvider`，否则 clangd 会抢先重排并把光标停在右花括号上。
- 在 C++ 缓冲区等待自动弹窗后用 `TAB` 与 `RET` 分别接受候选；用 `↓`/`↑`/`C-n`/`C-p` 切换；`M-d` 开关文档浮窗，`M-n`/`M-p` 滚动；`Escape` 关闭弹窗；`M-TAB`/`C-M-i`/`M-<escape>` 手动触发。
- 确认 LSP 候选大小写不敏感：输入小写 `wid` 应列出 `Widget`；同一位置把 `completion-ignore-case` 临时设为 `nil` 后候选为空，说明缓冲区局部值为 `t` 且已生效。
- 确认 LSP 片段由 yasnippet 展开：选择 `Widget(std::string)` 这类带参数的候选，占位符跳转用 `TAB`。
- 确认非独占回退：在 clangd 无候选的位置（如注释后的普通单词前缀）仍能获得 `cape-dabbrev`/`cape-keyword` 候选，而不是空弹窗；`cape-dabbrev` 只扫描当前缓冲区，并在 `(input-pending-p)` 为真时跳过，不阻塞待处理按键。
- 确认保存不自动格式化：未开 `apheleia-mode` 时保存 C/C++/Python/Go/Rust 文件，磁盘内容与缓冲区一致；`M-x apheleia-mode` 或 `C-c t f` 开启后，Go 缓冲区仍走缓冲区局部 `before-save-hook` 且只写盘一次。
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
- 自动补装逻辑不得影响常规启动。图标字体已安装时 `my/ensure-nerd-icon-font` 不下载字体、不加载 `nerd-icons`，`my/nerd-font-install-attempted` 保持 nil（`nerd-icons` 最终是否加载由 `doom-modeline` 等图标使用者决定，不属于延迟列表）。下面前两条在 `emacs -Q --batch` 中加载 `lisp/init-ui.el` 后执行，均为期望值。

  ```elisp
  (require 'cl-lib)
  (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) t))
            ((symbol-function 'find-font) (lambda (&rest _) (font-spec :family "stub"))))
    (my/ensure-nerd-icon-font))
  ;; => my/nerd-font-install-attempted nil，(featurep 'nerd-icons) nil

  (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) nil))
            ((symbol-function 'find-font) (lambda (&rest _) nil)))
    (my/ensure-nerd-icon-font))
  ;; => TTY frame 不触发下载
  ```

  模拟缺失时另把 `nerd-icons-install-fonts` 替换为计数桩：`(my/ensure-nerd-icon-font)` 只计数一次，再调一次不再增加；把它替换为 `(lambda (&optional _) (error "offline"))` 时错误被 `condition-case` 吞掉而进入 `*Messages*` 的 `Nerd Font install skipped: offline`，`init-file-had-error` 保持 nil。
