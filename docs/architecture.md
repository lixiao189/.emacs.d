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

## 模块边界

`init.el` 通过 `init-completion` 加载 minibuffer 和缓冲区补全。两个模块分别注册配置。`init-minibuffer` 负责搜索、匹配和候选操作。`init-buffer-completion` 负责 Company、Cape 和 Yasnippet。开发模块负责在支持的源码缓冲区启动语言服务器。

```mermaid
flowchart LR
    A[init-completion] --> M[init-minibuffer]
    A --> B[init-buffer-completion]
    D[开发模块] -. 按需加载 .-> L[LSP Mode]
    L --> C[completion-at-point-functions]
    B --> C
    C --> U[Company]
```

LSP Mode 提供原生 CAPF，Company 通过 `company-capf` 使用标准补全表显示结果，Cape 提供本地候选回退。自动候选查询可被新输入打断。候选文档由用户显式打开。确认候选后由 LSP Mode 与 Yasnippet 处理插入和附加编辑。

补全与语言服务的运行时门禁见[修改后的验证](verification.md#补全与语言服务回归)。
