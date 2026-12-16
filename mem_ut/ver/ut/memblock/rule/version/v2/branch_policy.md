# mem_ut V2 RTL 源码分支策略

## 适用范围

本 profile 规定 V2 验证环境所使用的 RTL 源码仓库的上游分支。它不要求、也不允许把 RTL 更新操作默认施加到 `mem_ut_uvm_v2` 测试框架仓库。

## 分支映射

| 项目 | 取值 |
|---|---|
| 验证框架分支 | `mem_ut_uvm_v2`；仅用于识别当前版本，不是 RTL 更新目标 |
| RTL 仓库目标上游 | `origin/kunminghu-v2` |
| 当前文档记录的 V2 基线 commit | `2acbf327cf7fb514593acc00d4c41117ec499e08` |
| 基线 commit message | ``fix(MemBlock): `vSegmentUnit` needs to connect `ready` to `IQ` (#6123)`` |

## 更新流程

先从 `MEMBLOCK_RTL_HOME` 及 `mem_ut/ver/ut/memblock/cfg/rtl.f` 确认当前验证实际引用的 RTL 仓库路径。只在该 RTL 仓库执行干净状态检查和更新，不要在 `mem_ut_uvm_v2` 测试仓库合并 RTL 代码。

确认该 RTL 仓库 `git status` 干净且其当前分支/upstream 与 V2 目标相符后，按以下命令更新：

```bash
git -C <MEMBLOCK_RTL_HOME> fetch origin kunminghu-v2
git -C <MEMBLOCK_RTL_HOME> merge --ff-only FETCH_HEAD
```

`--ff-only` 只允许本地分支沿目标分支前进，不改写本地提交。若本地分支与目标分支分叉，更新命令会失败；停止并报告两侧 HEAD 和分支关系，由用户决定后续处理，不自动创建 merge commit、解决冲突、重置或改写历史。

如果该 RTL 仓库有已修改、已暂存或未跟踪文件，停止更新和生成，并让用户选择在原路径处理本地修改，或保留原仓库并新建独立 RTL checkout；不得自动 stash、提交、清理或覆盖。

快进更新成功后在 RTL 仓库执行 `make init`、重新生成 `build/rtl/filelist.f` 和 `build/rtl/MemBlock.sv`，再按 `memblock_latest_dut_adapt_rule.md` 核对 UVM 接口和必要适配。接口变化后才修改相应连接/agent，并按远端仿真流程编译验证。

## 非目标

- 不要把 RTL 仓库更新到 `origin/kunminghu-v3`。
- 不要把 V3 设计源码或生成产物混入 V2 RTL 更新路径。
- 不要自动 push。
