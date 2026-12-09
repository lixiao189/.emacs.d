# 配置架构与变更范围

## 提交历史审计

审计范围是仓库初始化 `f338070` 至 `0fe4984`。下表列出初始化后的全部八个提交。用 `git log --numstat --oneline f338070..0fe4984` 复核新增与删除行数。运行时代码只计入启动文件和 `lisp/` 下的 Elisp，文档、测试、模拟服务器和 Git 配置另计。

| 提交 | 运行时文件 | 运行时变动行数 | 变更内容 |
| --- | ---: | ---: | --- |
| `6a79532` | 1 | 18 | 空白启动自动打开 Dashboard |
| `b37878e` | 7 | 688 | 移除 Meow，同时调整全局键位、光标、终端与 C/C++ 缩进 |
| `8774e94` | 0 | 0 | 重组使用文档 |
| `7b562e5` | 1 | 96 | macOS 字体与 Nerd Icons 映射 |
| `eaf19a6` | 3 | 122 | 补全键位、C++ 括号换行、关闭保存时格式化 |
| `a19cc1e` | 2 | 1588 | 新增异步 Eglot/Corfu 补全，测试与模拟服务器另新增 1491 行 |
| `e39bf28` | 3 | 140 | 首轮补全合并、Cape 扫描范围、Diff-hl 异步刷新三条路径 |
| `0fe4984` | 1 | 24 | GUI 正文首选 Maple Mono NF CN |

八个提交中有七个触及至多三个运行时文件。两个字体提交分别只改 `init-ui.el`，其中 `0fe4984` 同步调整了四份文档。`b37878e` 的七个文件主要对应一次提交内同时变动的多项功能。样本只有八个，且包含集中引入新功能的提交，适合用来定位需要读代码核实的地方。

补全是需要收紧的边界。原先的 `init-completion.el` 同时管理 minibuffer 和编辑缓冲区补全，而两者的启用条件和回归场景各自独立。原先的异步桥接有 1516 行，命令调度、Eglot/jsonrpc 的私有接口、Corfu 列表、异步文档和显式确认共处一处。桥接卸载和能力降级还各维护了一份本地 hook 清单。改动任一环节时，需要辨认哪些逻辑依赖同一组状态与回调，hook 清单也容易在两个分支之间失去同步。

## 模块边界

`init.el` 通过原来的 `init-completion` 入口装配 minibuffer 与缓冲区补全。`init-minibuffer` 负责搜索、匹配和候选操作。`init-buffer-completion` 负责 Corfu、Cape、Yasnippet 和接入桥接的 hook。两个模块各自依赖所需的 Emacs 功能和插件。

```mermaid
flowchart LR
    A[init-completion] --> M[init-minibuffer]
    A --> B[init-buffer-completion]
    B -. 按需加载 .-> C[init-eglot-corfu]
    C --> E[init-eglot-corfu-eglot]
    C --> T[init-eglot-corfu-txn]
    T --> E
```

缓冲区同时由 Eglot 管理并使用 Corfu 的 `completion-in-region-function` 时，`my/eglot-setup-capf` 才加载 `init-eglot-corfu`。该入口检查服务器补全能力与依赖包接口，并管理会话状态、请求调度、过期响应、Corfu 弹窗和 CAPF 降级。本地 hook 的安装与清理共享定义。`init-eglot-corfu-eglot` 封装 Eglot 与 jsonrpc 的协议操作及接口检查。`init-eglot-corfu-txn` 根据请求时的范围验证并应用显式确认的主编辑和附加编辑，回滚由桥接入口的原子修改组负责。

新增行为时，先在负责该行为的模块里实现并验证。修改跨边界约定时，增加覆盖调用两端的场景。日后审计提交时，分别记录功能目的、运行时文件和测试文档范围，多条独立故障链路可以单独评审。补全边界的运行时验收见[修改后的验证](verification.md#异步补全回归)。
