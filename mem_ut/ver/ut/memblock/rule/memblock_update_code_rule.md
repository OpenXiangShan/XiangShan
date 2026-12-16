# memblock RTL 源码更新规则

## 触发条件

当用户要求更新、拉取或同步最新 RTL 源码，或表达类似含义时，使用本规则。本文处理的是被验证环境引用的 RTL 源码仓库，不要求在 `mem_ut_uvm_v2` 测试分支中更新或合并 RTL 代码。

本规则保存通用流程。V2 上游分支和 RTL 生成方式由以下 profile 定义：

```text
mem_ut/ver/ut/memblock/rule/version/v2/branch_policy.md
mem_ut/ver/ut/memblock/rule/version/v2/memblock_rtl_profile.md
```

## 确认当前 RTL 仓库路径

更新前，先确认验证环境当前实际引用的 RTL 仓库路径。优先检查：

- `mem_ut/ver/ut/memblock/sim/Makefile` 中 `MEMBLOCK_RTL_HOME` 的赋值和默认值。
- `mem_ut/ver/ut/memblock/scripts/eda01_entry.sh` 中对 `MEMBLOCK_RTL_HOME` 的导出。
- `mem_ut/ver/ut/memblock/cfg/rtl.f` 中实际使用的 RTL filelist 路径。
- 若当前仿真使用显式环境变量或命令行覆盖，确认其最终生效值。

后续更新必须针对这个实际 RTL 仓库路径，不得因为当前测试框架分支名而默认在测试框架仓库内更新 RTL。

## 更新前检查与脏仓库处理

对确认的 RTL 仓库运行 `git status`，并确认当前分支、上游和 HEAD：

```bash
git -C <MEMBLOCK_RTL_HOME> status
git -C <MEMBLOCK_RTL_HOME> branch --show-current
git -C <MEMBLOCK_RTL_HOME> branch -vv
git -C <MEMBLOCK_RTL_HOME> rev-parse HEAD
```

如果仓库干净，按下文流程直接更新。

如果仓库存在已修改、已暂存或未跟踪文件，必须暂停会影响该仓库的 fetch、merge、pull、切换分支和 RTL 生成，并向用户说明实际 RTL 路径及脏文件状态。由用户选择：

1. 保留当前路径的本地修改，待用户明确决定如何提交或暂存后再在该路径更新。
2. 保留当前路径不动，改用一个新的独立 RTL 路径拉取目标分支，并让验证环境改为引用该新路径。

不得自动 stash、提交、清理文件、覆盖 build 产物或切换到新路径。选择新路径时，先检查目标路径不存在或为空，再建立隔离 checkout；若路径已有内容，同样先停止并报告。切换验证环境的路径属于环境配置修改，须在操作前检查并明确列出会改的配置文件。

## V2 目标分支与更新命令

当前测试分支为 `mem_ut_uvm_v2` 时，RTL 仓库的目标上游分支是 `origin/kunminghu-v2`。测试框架分支与 RTL 仓库路径、分支是不同对象；不得在 `mem_ut_uvm_v2` 测试框架仓库中合并设计源码来代替更新 RTL 仓库。

RTL 仓库干净并确认当前分支为目标分支或其祖先后，先 fetch，再执行仅快进合并：

```bash
git -C <MEMBLOCK_RTL_HOME> fetch origin kunminghu-v2
git -C <MEMBLOCK_RTL_HOME> merge --ff-only FETCH_HEAD
```

`--ff-only` 只在本地分支是远端目标提交祖先时前移分支指针，不会重写本地提交。不要用 `git pull` 替代以上两步。若当前分支与目标分支已经分叉，命令会失败；此时停止，不创建 merge commit、不解决冲突、不重置或改写提交历史，报告 RTL 路径、本地 HEAD、目标分支 HEAD 和分叉状态，由用户决定下一步。若当前 RTL 仓库不在预期的 V2 分支，也先报告实际分支、upstream 和目标分支关系。

## 更新后 submodule 同步

RTL 仓库快进更新成功后、生成 RTL 前，在该 RTL 仓库根目录运行：

```bash
make init
```

该命令把 submodule 同步到 RTL 仓库新 HEAD 记录的 gitlink revision，不是追踪各 submodule 远端最新 master。若命令失败或执行后 submodule 仍显示脏状态，停止 RTL 生成，报告 submodule 路径、期望 gitlink 和实际 checkout revision。

## 重新生成 RTL

更新并同步 submodule 后，参考：

```text
AI_DOC/memblock_rtl生成规则.md
mem_ut/ver/ut/memblock/rule/version/v2/memblock_rtl_profile.md
```

从目标 RTL 仓库根目录重新生成：

```bash
cd <MEMBLOCK_RTL_HOME>
scripts/generate_memblock_rtl.sh
```

生成成功至少确认以下非空产物：

```text
build/rtl/filelist.f
build/rtl/MemBlock.sv
```

V2 当前不要求 `MemBlockTop.sv`；具体产物以 V2 profile 为准。生成后记录 RTL 仓库 HEAD、生成命令及产物路径，确保验证环境仍指向刚更新并生成的同一 RTL 路径。

## DUT 接口核对与 UVM 适配

RTL 刷新成功后，必须继续参考：

```text
mem_ut/ver/ut/memblock/rule/memblock_latest_dut_adapt_rule.md
mem_ut/ver/ut/memblock/rule/version/v2/dut_interface_baseline.md
```

从 `mem_ut/ver/ut/memblock/tb/top_tb.sv` 展开的全部 RTL 交接 interface 入手，对比新生成的 `MemBlock.sv`、filelist 和内部模块层级。

- 若顶层端口、方向或位宽改变，按需适配 `tb/dut_inst.sv` 和相关连接。
- 若接口、层级、channel 或信号语义变化，按需同步对应 `tb/*_agent_connect.sv`、agent interface、transaction/xaction、driver、monitor，以及受影响的 env、RM、sequence 和 cfg。
- 若没有接口或层级变化，记录比较结果，不为形式上的更新制造无关改动。

任何代码/配置适配前，遵循项目代码修改授权规则；用户明确要求更新 RTL 和验证环境时，授权只覆盖完成此次同步所必需的适配范围。

完成适配后，在 mem_ut 仿真目录按远端 EDA 流程编译验证；若接口/行为改动需要运行仿真，还应执行相应测试。报告实际 RTL 路径与 HEAD、生成产物、接口差异、修改文件和编译/仿真结果。

## 失败处理

若 fetch、快进更新、`make init`、RTL 生成、接口适配或编译失败：

- 停止后续依赖步骤。
- 保留当前 RTL 仓库、生成产物和测试环境现场，不自动回滚用户修改。
- 报告失败命令、关键错误、RTL 路径和仓库状态。
