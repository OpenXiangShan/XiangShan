# V2 memblock RTL 规则 profile

## 版本事实

| 项目 | V2 取值 |
|---|---|
| 构建系统 | `build.sc` |
| Mill module | `xiangshan` |
| Chisel 版本 | `6.7.0` |
| firtool 来源 | `build.sc` 通过 `chisel3.BuildInfo.firtoolVersion` 解析 |
| V2 中已找到的默认顶层入口 | `top.TopMain` |
| 源码中已找到的 V2 config | `KunminghuV2Config` |
| 已有 MemBlock class | `xiangshan.mem.MemBlock` |
| 已有独立 MemBlock main | 本次迁移前不存在 |

## RTL 生成方向

V2 不得直接复用以下 V3-only 假设：

```text
top.MemBlockTopMain
TLConfig
Chisel 7.3.0
firtool 1.135.0 as a hard requirement
build.mill
```

V2 RTL flow 应使用 `build.sc`、Chisel 6.7.0，以及 V2 专用 MemBlock
harness/main。默认 config 为 `KunminghuV2Config`；只有后续 V2 验证明
确需要更小 config 时，才允许调整。

## 期望产物

mem_ut 环境仍期望以下产物：

```text
build/rtl/filelist.f
build/rtl/MemBlock.sv
```

当前 V2 整核 `top.TopMain` flow 的有效 filelist 直接以 `MemBlock.sv` 为 DUT 顶层产物，
没有生成 `build/rtl/MemBlockTop.sv`。后续不得把不存在的 wrapper
列为接口检查或测试框架 plan 的必需输入。如果 V2 生成入口再次改变产物名，
必须在同一次变更中更新脚本和 `mem_ut/ver/ut/memblock/cfg/rtl.f`，并在本
profile 记录映射关系。

## UVM RTL 路径

V2 验证框架与 RTL 源码可以位于不同仓库路径。`mem_ut/ver/ut/memblock/cfg/rtl.f` 必须通过 `MEMBLOCK_RTL_HOME` 引用当前验证实际使用的生成 RTL，不得假设 RTL 必须生成在 `mem_ut_uvm_v2` 测试仓库内，也不得硬编码 `$MEMBLOCK_PROJECT/XiangShan/...`。

当前 V2 规则为：

```text
-F $MEMBLOCK_RTL_HOME/build/rtl/filelist.f
```

`mem_ut/ver/ut/memblock/scripts/eda01_entry.sh` 默认令 `MEMBLOCK_RTL_HOME` 等于 `MEMBLOCK_XS_HOME`，但可由验证环境显式指定独立 RTL 仓库路径。更新 RTL 前必须检查 `MEMBLOCK_RTL_HOME` 最终生效值和 `cfg/rtl.f`，并更新该实际路径中的 V2 源码；若需切换路径，按 `memblock_update_code_rule.md` 由用户选择后修改验证环境配置。

从目标 RTL 仓库运行 `scripts/generate_memblock_rtl.sh`，生成该仓库下的 `build/rtl/filelist.f` 和 `build/rtl/MemBlock.sv`。生成脚本默认将 `MEMBLOCK_XS_HOME` 设为脚本所在 RTL 仓库根目录；这不改变 UVM 仿真时的独立 `MEMBLOCK_XS_HOME`（验证框架源码根）与 `MEMBLOCK_RTL_HOME`（DUT RTL 根）职责划分。

## 当前状态

当前 worktree 的 V2 RTL 生成已通过；mem_ut 实际编译入口使用
`build/rtl/filelist.f`，DUT 顶层接口权威文件为
`build/rtl/MemBlock.sv`。
生成结果和历史失败细节记录在：

```text
AI_DOC/analysis/rtl/v2/memblock_rtl_generation_result_20260706.md
```
