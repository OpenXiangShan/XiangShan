# MemBlock V2 Branch 覆盖率缺口

基准采用 2026-12-14 新 RTL `f2145ad6dd8cd2568711123c28ea5859ef1a60f6` 和已结算的 22 个严格 PASS。工作树基于 `08e8cda5f167eb38e46f11a05fe855133f8baeb7` 及本轮编译适配，真实输入以 `branch_campaign_baseline_fresh` 的控制器日志、VDB 和被冻结 cfg 为准。历史 PASS1533 合并库使用 RTL `015cc225bb165353b4deab0673ba0fbfe4643587`，其 `.cmoptions` 为 `branch 0`，可供调查历史用例，Branch 数值由本版起建立。

## 统计口径

Branch 计数单位是指定实例、分支决定和一条工具路径取值。简单二分分支的路径显示真或假。嵌套选择可能有多个路径，例如 `1,0,1` 表示按报告标记求值，`-` 表示该条件在此条路径未求值或无关。复查键为 `实例:分支号:路径号`，另保存两个校验值、条件、路径签名、源文件、RTL 行和工具模板行。DUT 实例只统计 `top_tb.U_MEMBLOCK`。模块合并和 TB 层级显示的分母另有定义。

| 口径 | 命中 | 总数 | 缺失 | 覆盖率 |
|---|---:|---:|---:|---:|
| DUT 原始实例，22 PASS | 53,617 | 77,586 | 23,969 | 69.1065% |
| 去向量专属子树，22 PASS | 52,816 | 73,111 | 20,295 | 72.2408% |
| 历史额外范围候选单列 | 172 | 334 | 162 | 51.4970% |
| 原始 8 PASS 快照 | 53,064 | 77,586 | 24,522 | 68.3938% |
| 去向量专属子树，8 PASS 快照 | 52,263 | 73,111 | 20,848 | 71.4845% |

原始证据位于 `~/.tmp/cov_closure_20261214/branch_pass_checkpoint`。8 个 PASS 的配置覆盖 case 042/043/044/045，实际测试名逐项与 URG `tests.txt` 一致。数据提取位于 `~/.tmp/cov_closure_20261214/branch/checkpoint_8`，其中 `branch_vectors.csv` 含全部 77,586 项，`uncovered_branch.csv` 含全部 24,522 项未命中，`audit.json` 保存 8 文件哈希、总数和校验结果。工具以模板为实例签名来源。原始 VDB 位图在每个分支组内按模板路径号逆序，40,204 个 URG 文本明细逐项验证一致。大型组的文本不打印完整向量，其完整清单由 VDB 位图提供。571 个 DUT 实例的命中数与分母分别与 URG 一致。

82 项于 2026-12-14 21:08:15 CST 结算，22 项 PASS、60 项 FAIL。全部 22 个 PASS 在 case 042/043/044/045，分别为 9/9/1/3 个。对账确认最终名单和先前 22-PASS 报告的测试名、PASS 分支位图及证书哈希一致。该报告和逐路径导出位于 `~/.tmp/cov_closure_20261214/branch/checkpoint_settled_80`，最终名单和控制器结果哈希位于 `~/.tmp/cov_closure_20261214/branch/final_pass22`。和 8-PASS 快照相比，命中增加 553 个路径，18 个人工复核路径仍未命中。

## 排除范围

- 编译保留 `-cm_hier ../cfg/vcs_mk/coverage_exclude.cfg`，内容 `-tree top_tb.U_MEMBLOCK.inner_ptw`。分支模板和清单中此子树为零。对外 TileLink buffer `inner_ptw_to_l2_buffer` 的活跃项仍在。
- 向量口径沿用 13 棵专属子树。经生成 RTL 实例名确认 `inner_VlSplitConnectLdu{,_1}`、`inner_VsSplitConnectStu{,_1}`、`inner_vlSplit_{0,1}`、`inner_vsSplit_{0,1}`、`inner_vlMergeBuffer`、`inner_vsMergeBuffer_{0,1}`、`inner_vSegmentUnit`、`inner_vfofBuffer`。这 13 棵树共 4,475 项，命中 801 项，已在标量口径中裁掉。共享 LoadUnit、StoreUnit、LSQ、MemBlock 保留。当前 `fcov=off`，以 `_fcov` 和 `_sva` 分类的验证辅助路径项为零。
- 历史 Line 报告还排除了 PTW 对外缓冲、MBIST 和 CLINT/MSI 专用子树，以及共享顶层的若干 Line 块。Branch 清单将这些子树的 334 项标为历史范围候选。先复核可观察命中、RTL 构型和 testbench 入口再施加对应 Branch 精确路径排除。旧版基本块编号只用于历史 Line 证据。
- Branch 定位始终使用具体路径向量。对同模块实例重复的 branch ID 逐实例审核。满足静态证明的路径待独立评审，候选清单与原分母均保留。

## 缺口归类

22-PASS 基准中，LSQ/依赖/重放剩余 9,141 项，DCache/TL/阵列 3,120 项，Sbuffer 2,010 项，预取 1,576 项，DTLB 1,433 项，Load 流水 745 项。规模主要受 Load/预取及错误回包配置偏重影响。以下选出可审计目标，剩余项留在完整清单按实例和特性检索。

| 分组 | 复查键及 RTL 条件 | 原因与测试构建 |
|---|---|---|
| BR-01 Sbuffer 写合并 | `inner_sbuffer.dataModule:8:0/1`，`SbufferData.sv:11486` 的 `write_byte_1032` 第一选择及后备 `write_byte_8` | 第二路径须相应 line 路由与 byte 8 mask，或全线写，见 `:7709–7711`。用正常 Cacheable Store 及 flush，先看 line/写入口选择，再尝试合法相邻地址大小和并发。实际接受、合并和后端写回全部关联，局部端口禁止任意驱动。 |
| BR-02 LSQ replay | `inner_lsq.loadQueue.loadQueueReplay:86:1`，`LoadQueueReplay.sv:12243–12246` 的 `needEnqueue_0` 路径向量 `1,0,1` | `:3833` 要求输入有效、有 replay 原因且未被 redirect 击杀，选择落到特定条目。用冷/热混合 Load、合法延迟 D 响应及 Hint 产生真实 replay，追踪相同 ROB、cause、分配槽，后续同身份完成。 |
| BR-03 虚拟化翻译 | `inner_dtlb_ld_tlb_ld:0:0`，`TLBNonBlock.sv:515–521` 的 `isHyperInst_0=1` | 需要当前 lane 的有效 Hypervisor Load 与对应权限，模式使用 SPVP。复用已注册的 `memblock_pmm_s2_alias_real_vseq`。`memblock_pmm_real_vseq.sv:104` 建立四条真实访存，含 HLVD 和 HSVD，并固定对应翻译上下文。首先观察实际 issue、翻译阶段及预期完成/异常。 |
| BR-04 CMO 请求 | `inner_dcache.dcache.missQueue.cmo_unit:2:0`，`CMOUnit.sv:137` 的 `_req_T=1` | 被允许的 CBO 真请求抵达 CMOUnit 才捕获地址/opcode。已有 `memblock_dispatch_real_cbo_directed_vseq` 配套 clean/flush/inval cfg。记录 CMO Req、同 source A/D 及 LSQ 结束。 |
| BR-05 原子 CAS | `inner_atomicsUnit:0:0`，`AtomicsUnit.sv:199` 的 `isAMOCAS=1` | 当前 8 PASS 没有 CAS 专项。使用 `tc_dispatch_real_casq_check_store`，核对顶层 issue、CAS.Q 的有效分段、低半操作数选择及实际回写。 |
| BR-06 Load 拆分 | `inner_loadMisalignBuffer:0:0`，`LoadMisalignBuffer.sv:355` 的 `io_enq_0_req_valid` 向量 `1,-` | 打开 Load 非对齐修复，复用跨界 config 和合法跨 16B LD。按真实 lane 选择和同一 ROB 的 split req/resp 做确认。 |
| BR-07 互斥守卫 | `top_tb.U_MEMBLOCK:129:45/46`，`MemBlock.sv:8052–8063` | URG 对应 guard 列 24 为 1、25 为 0，先满足 ready 与 req_valid，再要求 req_valid 为假。两个状态由 outstanding 取值区分，均待精确排除评审。 |
| BR-08 NC lane0 | `inner_lsq.loadQueue.uncacheBuffer.pipelineReg_2:1:0`，`PipelineRegModule_2.sv:148,198` 的 `_io_out_bits_T=1` | `LoadQueueUncache.sv:11086` 把该实例的 `io_in_valid` 绑 0。只审核本实例真路径，活动 lane1/2 走真实 PBMT NC。 |
| BR-09 L3 地址流水 | `top_tb.U_MEMBLOCK:137:0/138:0/139:0/140:0`，`MemBlock.sv:8136–8143` 的 4 个 valid 真路径 | `StreamBitVectorArray.sv:1456–1461` 和 `L1Prefetcher.sv:273–289` 令有效 Stream/Stride sink=1，`MutiLevelPrefetchFilter.sv:8249` 等要求 sink=2 产生 L3 请求。精确真路径待审核，保留对应假路径。 |
| BR-10 Trace | `top_tb.U_MEMBLOCK:154:0/155:0/156:0/157:0`，`MemBlock.sv:8551–8591` | 当前 `tb/dut_inst.sv:2089–2101` 将 3 组 valid 绑低。设计有已接顶层端口，等待侧带范围决定。若纳入，在真实顶层驱动独立和连续脉冲并检查旁路。 |

候选清单带 18 个签名。7 项为 BR-07 至 BR-09 的静态候选。BR-10 的 4 项依据当前台架范围单列。失败证据按 controller 保存，任何 RM 比对错误待责任分类后处理。参见 [复核清单](memblock_branch_review_bins_20261214.csv) 和 [待评审方案](../../plan/test_framework/plan/undo/memblock_branch_closure_plan_20261214.md)。

本次基线使用 RTL `f2145ad6`。复查时可用 [22 个 PASS 测试名单](/nfs/home/lixiangrui/.tmp/mem_ut_cov_merge_20261216.5j9gw3fz/archive/pass_tests.txt) 从[归档的原始覆盖库](/nfs/home/lixiangrui/.tmp/mem_ut_cov_merge_20261216.5j9gw3fz/archive/.codex_cov_branch_20261214/mem_ut/ver/ut/memblock/sim/cov_branch_baseline_82_20261214/cov/simv.vdb/vcs_cov/simv_rtl.cm.vdb)筛选对应测试。
