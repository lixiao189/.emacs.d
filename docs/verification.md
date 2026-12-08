# 修改后的验证

用目标版本的 `emacs`。从仓库根目录运行括号检查，并在临时副本中刷新 quickstart 和字节编译，保留原配置目录中的包、缓存与本地设置。

```sh
emacs -Q --batch --eval '(dolist (file (append (list "early-init.el" "init.el")
                                                (directory-files "lisp" t "[.]el$")))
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

括号检查必须无输出，quickstart 刷新和字节编译必须无错误。日常包更新后在实际配置中运行 `M-x my/update-package-quickstart`，然后重启。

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
                        (seq-filter (function featurep)
                                    (quote (eglot magit vterm treemacs dashboard consult corfu apheleia)))))
             95)'
```

空白启动时期望 `Deferred features loaded: nil`。基准数据见 [`languages-and-setup.md`](languages-and-setup.md#启动实测)。

## 场景复测

涉及终端、语言或保存链路的改动，还需实际触发相应模式和命令：

- 在 `vterm-mode` 中确认裸 `<escape>` 透传到终端，行号、`hl-line` 和 `show-paren` 已关闭。
- 移除或模拟缺失语法库，确认 `go-ts-mode` / `rust-ts-mode` / Markdown 的回退模式。
- 在 Go 缓冲区保存文件，确认 Apheleia 走缓冲区局部 `before-save-hook` 且只写盘一次。
- 在 Rust workspace 成员中格式化，确认 `rustfmt` 使用离线 Cargo metadata 解析出的 edition。
- 绑定变更后按 [`keybindings.md`](keybindings.md) 抽查 `Cmd` 键、`Cmd+K` 前缀与 Cmd+鼠标左键跳转。
- 字体或图标变更后，先在图形会话中确认正文字体命中系统自带字体：`(font-get (find-font (font-spec :family "SF Mono")) :family)` 与 `Menlo` 至少一项非 nil，`(find-font (font-spec :family "PingFang SC"))` 非 nil，且 `(face-attribute 'default :family)` 等于命中的编程字体。
- 确认图标完整显示：图标码位的 `string-pixel-width` 应等于图标字体的 1 em 步进宽度，而不是编程字体的 0.6 em。下面的检查在图形会话中应输出 `t`。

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
