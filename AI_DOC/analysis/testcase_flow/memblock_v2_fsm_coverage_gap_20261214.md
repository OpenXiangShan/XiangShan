# MemBlock V2 FSM 覆盖率缺口（2026-12-14）

状态：已完成 82 项回归的正式 PASS 基线、两项精确排除的报告验收、A1/C1 专项和 C2 首轮取证。C2 voluntary Release 仍缺证据，seed `2026121426` 保持 `PAUSED_ANALYSIS`。

## 统计口径

| 输入 | 设计身份与选择 | FSM 结果 |
| --- | --- | --- |
| 2026-12-09 历史合并 VDB | `015cc225bb165353b4deab0673ba0fbfe4643587`，原 1,533 个 PASS，URG 合为单个 `pass1533` 记录 | 1,499 / 3,078（48.70%），用于选择补测场景 |
| 2026-12-14 smoke | `f2145ad6dd8cd2568711123c28ea5859ef1a60f6`，`basicTest`、`memblock_dispatch_real_smoke_vseq`、`tc_dispatch_real_smoke`、seed `948879651` 通过 | 1 / 3,078 迁移，0.03%。状态命中 45 / 283 |
| 2026-12-14 fresh | 同一 RTL 目录，`cov_branch_baseline_82_20261214` 在运行。覆盖率配置含 `line+cond+branch+fsm+tgl` | 22 个严格 PASS，58 / 3,078 迁移（1.88%），88 / 283 状态。整池 22 PASS、60 FAIL、无未知远端作业 |

RTL 以 `RTL/XiangShan_latest_v2_20261210/build/rtl` 的生成 Verilog 为准。历史版本从 `campaign_config.json` 及 `compile_source_snapshot_after_bind_fix.json` 核对，当前版本从 RTL HEAD 与两份 VCS 编译日志的 `Parsing design file` 路径核对。fresh 的编译来源凭现有编译日志、工作区和指纹核对。FSM 分数的分母是实例迁移，URG 在此配置另列状态且注明状态不计分。模块定义合并计 2,720 条，逐个实例统计计 3,078 条。44 个实例级对象来自 43 个实例，`Uncache` 有两个对象。历史与 smoke 按实例、状态机、仓类型和签名匹配，共 3,361 个键完全一致。其中 71 个键的模块与指标组合校验值变化，分布为 `AtomicsUnit.state` 45、`StoreQueue.mmioState` 12、`MemBlock.inner_uncacheState` 7、`LsqWrapper.pendingstate` 7。报告保留各版本的 RTL 行号和命中来源。

[历史报告](/nfs/home/lixiangrui/.tmp/cov_closure_20261214/fsm/old_ratios/dashboard.txt) · [Smoke 汇总](/nfs/home/lixiangrui/.tmp/cov_closure_20261214/fsm/smoke_ratios/dashboard.txt) · [fresh 证据](/nfs/home/lixiangrui/.tmp/cov_closure_20261214/branch_campaign_baseline_fresh)

## 可复查清单

[正式通过测试列表](/nfs/home/lixiangrui/.tmp/cov_closure_20261214/fsm/final_baseline/pass_tests.txt) · [正式逐仓清单](/nfs/home/lixiangrui/.tmp/cov_closure_20261214/fsm/final_baseline/audit/fsm_bins.csv) · [正式实例汇总](/nfs/home/lixiangrui/.tmp/cov_closure_20261214/fsm/final_baseline/audit/fsm_instance_summary.csv)

逐仓唯一键为 `实例 + 状态机 + 状态或迁移 + URG 签名`。清单附模块和指标校验和、对象校验和、RTL 报告行、源文本行、来源是实例或单实例模块、覆盖状态、场景编号和证据。多实例模块逐实例取数。单实例模块按 URG 明示继承其模块明细。模板由 `-dump full_exclusions fsm` 导出，保留为原始证据。

[Smoke 逐仓清单](/nfs/home/lixiangrui/.tmp/cov_closure_20261214/fsm/smoke_audit/fsm_bins.csv) · [实例汇总](/nfs/home/lixiangrui/.tmp/cov_closure_20261214/fsm/smoke_audit/fsm_instance_summary.csv) · [报告正文](/nfs/home/lixiangrui/.tmp/cov_closure_20261214/fsm/smoke_ratios/modinfo.txt) · [对象签名原始模板](/nfs/home/lixiangrui/.tmp/cov_closure_20261214/fsm/fullexclude.fsm) · [提取程序](/nfs/home/lixiangrui/.tmp/cov_closure_20261214/fsm/extract_fsm.py)

| Smoke 未命中迁移分类 | 数量 | 结论 |
| --- | ---: | --- |
| 仲裁器的最近授权索引 | 2,198 | 保留。核对实际输出更新门控及选中目标索引。逐实例核对每路输入来源后再判断特定索引对 |
| 组合分配索引 | 489 | 保留。需要同时记录队列占用、释放及实际分配握手，裸索引可在无请求期间变化 |
| L3 专用预取仲裁 | 240 | 当前构型无合法 `sink=2`，已通过报告级排除验收 |
| 功能状态机的正常迁移 | 108 | 先用既有真实 DUT cfg；尚缺同版本命中证据 |
| 功能状态机的静态不可达候选 | 23 | 逐源态核对优先级与赋值条件，提交独立评审 |
| 功能状态机的复位候选 | 19 | reset 分支赋值可见。确认 URG 对中途复位的计分语义及当前范围后再处理 |
| 合计 | 3,077 | 另有 238 个未命中状态 |

## 每组 RTL 条件与用例落点

以下行号均对应 `f2145ad6` 生成 RTL。历史命中只用于挑选场景，用同版本稳定报告复核逐仓命中和归类。

| 编号 | 实例对象 | RTL 条件和证据 | 用例入口 |
| --- | --- | --- | --- |
| A1 | `inner_atomicsUnit.state` | `AtomicsUnit.sv:236–237,282–289,332–334,415–523`。0→1 需真实 issue，1→2 需有效非 miss DTLB 响应，2 按权限及 Sbuffer 是否清空到 3、4 或 7。3→4 需清空，4→5 需 DCache 接收，5→4 需 miss/replay，5→6 需非 miss 应答，6→7 完成，7→0 或 7→8 由输出及 CAS.Q 决定，8→0 消费第二结果。7→8 在 RTL 有路径，当前 URG 未列该迁移。历史 2→0 标为命中，当前 RTL 从 2 返回 0 只满足复位赋值，需复核历史命中的复位与工具采样 | 既有 AMO、LR/SC、CAS.Q、对齐/异常 cfg。若残留 5→4，用合法同组冲突和 DCache 应答延迟，核对 replay 后重发 |
| C1 | `inner_dcache.dcache.missQueue.cmo_unit.state` | `CMOUnit.sv:81–137`。0→1 接收 CMO，1→2 Req A 握手，2→3 Resp D 握手，3→0 LSQ 消费。URG 的 1→0、2→0 来自 reset 置零，2→1、3→1 正常赋值守卫不满足 | 复用 `memblock_dispatch_real_cbo_directed_vseq` 的 clean、flush、inval、cold denied/corrupt presets，核对 CMO Req→Req A→Resp D→LSQ 结束 |
| C2 | `inner_dcache.dcache.probeQueue.entries_i.state` 与 `inner_dcache.dcache.wb.entries_i.state` | `ProbeEntry.sv:82–115`，0→1 需 Probe 入队，1→2 需主流水接收且 LR/SC 未锁相同块，2→0 需对应 ID 响应。1→0 候选为复位。 `WritebackEntry*.sv:87–122`，0→1 为 primary 入队，1→0 为非 voluntary release 末拍，2→0 为 voluntary 收到 grant。RTL 的 1→2 由 `req_voluntary` 选中，当前 URG 未单列该迁移 | `tc_dispatch_real_l2cache_model` 的模型配置加已有 Probe plusargs，合法同组替换生成 voluntary Release。先增加可解释并发占用，核对实例分配与 C/D 对应 |
| N1 | `inner_lsq.storeQueue.mmioState`、`inner_lsq.pendingstate`、`inner_uncache.uState`、`U_MEMBLOCK.inner_uncacheState` | `StoreQueue.sv:11964–11977,43997–44008,52403–52449`。MMIO 从 ROB 头待发到握手并应答，再等 WB/commit。本对象 URG 列 0→1、1→0、1→2、2→0、2→3、3→0、4→0。CBO request 握手需 `mmioState==1`，可走 1→2。RTL 的 2→1 可用于 CBO.ZERO 多段重发，3→4 为无异常后等 commit，URG 未单列这两条。 `LsqWrapper.sv:1825–1836` 中应答阻塞模式正常分 Load、Store 两路。 `Uncache.sv:3671–3680` 串行态 0→1→2→0，2→1 无正常赋值。MemBlock 见排除候选 | `tc_dispatch_real_mmu_sv39_strict_nc_100k`、`tc_dispatch_real_cbo_zero_uncache` 和 denied 配套。另以真实 PBMT=IO 或 PMA MMIO region 生成读写，按 outstanding CSR 两态核对 |
| N2 | `inner_lsq.loadQueue.uncacheBuffer.ncReqArb.lastGrant`、`inner_uncache.e0_allocIdx` | `RRArbiterInit_11.sv:507–542`、`LoadQueueUncache.sv:9552–9721` 的最近授权需有效 NC 输出握手。历史前者 240 / 240，说明该类激励可优先复用。 `Uncache.sv:849–994` 的后者是可用槽优先编码的组合 wire，当前报告 196 条迁移 | 先用 NC cfg 的非阻塞发射与 uncache responder 延时配置，记录 16 槽占用及真实分配。提高占用后安排释放低索引，再判断目标对需要怎样的释放顺序 |
| T1 | `inner_dtlbRepeater.ptw_arb.lastGrant` 及 Load/Store/Prefetch 分配索引 | `PTWNewFilter.sv:591,638,694–711`、`RRArbiterInit_12.sv:90–110` 的三个输入是 Data Load、Store、硬件预取。 `PTWFilterEntry.sv:2264–2357`、`PTWFilterEntry_1.sv:1175–1218` 的 `enqidx_0` 是可用槽优先编码，`enqvalid_0` 再门控真实入队 | 从真实 Sv39 混合 load/store 请求发起独立 VPN miss，延后 L2TLB 应答并配合软件训练引入硬件预取。分别记录三路输出握手、过滤器实际接收与占用 |
| P1 | `inner_prefetcherOpt.pf_filter` 与 `inner_l1PrefetcherOpt.pf_queue_filter` 的各仲裁 | `RRArbiterInit_{5,6,7,9}.sv` 用 `io_out_valid_0` 更新授权，没有独立 ready。`RRArbiterInit_8.sv:333` 还要求 `io_out_ready`。SMS 与 Stream/Stride 是不同请求来源，L1/L2 下游是不同对象。既有历史多个对象命中过，但 L3 同模块实例始终 0 / 240 | 复用现有 `dtlb_hwpf_sms_training.cfg` 和 `dtlb_hwpf_stream_training.cfg` 草案核对真实 CSR/地址参数。稳定 stride、跨多个 region 的循环访问及 DTLB 延迟，减少相同页反复命中掩盖翻译请求 |

## 排除门禁

2026-12-14 独立评审批准首轮既有 cfg 的试跑范围，确认 L3 和 MemBlock 两项静态证明。稳定 PASS VDB 已通过同实例签名与差分验收。[FSM 独立评审](/nfs/home/lixiangrui/.tmp/cov_closure_20261214/fsm_independent_review.md)

- fresh 和 smoke 的编译排除文件均只有 `-tree top_tb.U_MEMBLOCK.inner_ptw`。DTLB 与 L2TLB agent 的交接侧 `inner_dtlbRepeater` 仍在范围。历史 Line 排除脚本含向量专属子树、验证辅助和 MBIST/侧带八棵专属子树，并带旧版本基本块签名。从历史范围 CSV 和主工作区编译排除配置取 75 个实例树前缀，逐项核对新报告 43 个 FSM 实例，交集为 0。[实例树比对结果](/nfs/home/lixiangrui/.tmp/cov_closure_20261214/fsm/history_scope.audit.txt)沿用其范围语义，历史 Line 签名只用于历史 Line 报告。共享的 MemBlock/LSQ、Probe、DCache、预取非 L3 对象都保留。
- 静态范围候选为 `top_tb.U_MEMBLOCK.inner_l1PrefetcherOpt.pf_queue_filter.l3_pf_req_arb` 的 240 条迁移，当前对象校验和 `2000720534`。`StreamBitVectorArray.sv:1456–1461` 中 valid 为真时 sink 恒 1，`L1Prefetcher.sv:273–287` 中 Stride sink 也为 1。 `MutiLevelPrefetchFilter.sv:889,1087,1731,2449–2463,3948–3960,4082,4243,8240–9579` 从有效请求捕获 sink，每个对应仲裁输入需要有效且 sink=2。复位后无槽可满足，输出有效门控始终禁止更新 `lastGrant`。仅此实例候选。相同 `RRArbiterInit_6` 定义还有 `inner_prefetcherOpt.pf_filter.pf_req_arb`，应独立保留。
- `top_tb.U_MEMBLOCK.inner_uncacheState` 的对象校验和为 `4065641468`。在 `MemBlock.sv:8051–8068`，到 2 的唯一赋值要求外层 `_inner_lsq_io_uncache_req_valid=1`，内层却落入同一信号为 0 的分支。由复位初始 0 得 2 不可进入，故精确候选为状态 `2`、迁移 `0->2` 和 `2->0`。 `0->1` 和 `1->0` 留给实际 NC/MMIO。
- 其余静态或复位候选逐仓审阅。组合索引及仲裁器保留至获得逐仓的边界证据。已命中的候选自动进入解释队列，先确认具体 seed、值和工具采样语义。独立评审须复核精确实例签名与当前源码、排除前后 `covered/total` 的差分及异构型恢复条件。详细执行入口见配套方案。[待评审 FSM 补测方案](../../plan/test_framework/plan/undo/memblock_v2_fsm_closure_plan_20261214.md)

将已独立评审的排除项应用于 22 个严格 PASS 的正式基线后，`-excl_strict` 显示迁移从 58 / 3,078 到 58 / 2,836（2.05%），命中总数不变。状态统计从 88 / 283 到 88 / 282。MemBlock 的状态 2 显示为 Excluded。L3 专有仲裁标为排除，同模块 SMS 实例仍保留 240 条迁移。[正式原始报告](/nfs/home/lixiangrui/.tmp/cov_closure_20261214/fsm/final_baseline/report/dashboard.txt) · [正式排除报告](/nfs/home/lixiangrui/.tmp/cov_closure_20261214/fsm/final_baseline/exclusion_report/dashboard.txt)

## 首轮 A1、C1 仿真

| 样本 | 严格 PASS | 目标 FSM 状态 | 目标 FSM 迁移 | 全部实例迁移 |
| --- | ---: | ---: | ---: | ---: |
| C1 正常 clean、flush、inval 和隔离冷 CBO corrupt、denied | 5 | CMOUnit 4 / 4 | CMOUnit 4 / 8 | 30 / 3,078 |
| A1 AMOADD.D 与 CAS.Q | 2 | AtomicsUnit 9 / 9 | AtomicsUnit 10 / 36 | 27 / 3,078 |

- 第一轮 `cov_fsm_a1c1_20261214` 编译实际使用 `f2145ad6` 生成 RTL。12 项计划在 3 项正常 CBO PASS 后联停，冷 CBO 6112017 和 6112018 在建表阶段报错，mixed 6112010、AMO misaligned 6112024 联停，5 项待启动。日志稳定收尾，远端未知作业为 0。[首轮结果](/nfs/home/lixiangrui/.tmp/cov_closure_20261214/fsm/a1_c1/results/summary.log)
- 我从历史清单构造第一轮任务参数时漏传隔离冷 CBO 覆写。临时清单补齐 `+MEMBLOCK_MAIN_TRANS_NUM=3` 和 `+MEMBLOCK_CONTROL_WORKER_TOPOLOGY_MODE=0` 后，原 seed 复用仿真产物，2 / 2 严格 PASS。6112017 和 6112018 的 `CMO_COLD_FAULT_COVERAGE` 分别记录真实 CBOAck 错误类型 2（corrupt）和 3（denied）。五个 PASS 的合并覆盖了 CMOUnit 的 0→1、1→2、2→3、3→0。原失败日志继续保留。[临时清单修复与验收](/nfs/home/lixiangrui/.tmp/cov_closure_20261214/fsm/a1_c1/cold_cbo_manifest_fix_plan.md) · [专项复测](/nfs/home/lixiangrui/.tmp/cov_closure_20261214/fsm/a1_c1/cold_cbo_retry_results/summary.log) · [C1 逐仓报告](/nfs/home/lixiangrui/.tmp/cov_closure_20261214/fsm/a1_c1/pass_report/audit/fsm_bins.csv)
- A1 复用 Cond 专项同版、同 cfg 的 6112026 和 6112030。控制器 2 / 2 严格 PASS。FSM 从该 VDB 精确选择这两个测试。其余未完成任务为 6112010、6112024、6112025、6112032、6112039。[A1 复用记录](/nfs/home/lixiangrui/.tmp/cov_closure_20261214/cond/c04_run/results/summary.log) · [A1 逐仓报告](/nfs/home/lixiangrui/.tmp/cov_closure_20261214/fsm/a1_cond_reuse/audit/fsm_bins.csv)

C1、A1 专项与 22 个基线 PASS 的 3,361 个仓在实例、签名、校验值和 RTL 报告行上一一对应。按仓求命中并集得到 81 / 3,078 条迁移、106 / 283 个状态，比基线新增 23 条迁移、18 个状态。[专项增量明细](/nfs/home/lixiangrui/.tmp/cov_closure_20261214/fsm/final_baseline/specialty_delta.csv)

## C2 Probe、写回和可缓存访问

| 批次 | testcase/cfg | seed | 结果 | 波形与覆盖率结论 |
| --- | --- | ---: | --- | --- |
| C2 短样本 | `basicTest` / `tc_dispatch_real_l2cache_model` | `2026121421–2026121423` | 3 / 3 严格 PASS | Probe 权重已开启，但三项样本没有形成可归属的 DCache A/B 请求，未新增 Probe/Writeback 仓命中 |
| C2 Probe | `basicTest` / `tc_dispatch_real_mmu_sv39_pbmt0_non_nc_100k_safe_nocross16` | `2026121424` | 严格 PASS | 实际观察到 Probe B 和 ProbeAck C，C opcode 为 4。`probeQueue.entries_0` 命中 `0→1→2→0`，`wb.entries_0` 命中非 voluntary 的 `0→1→0` |
| C2 Store 对照 | 同上，384 笔 Store、64 KiB 地址窗口 | `2026121425` | 严格 PASS | 大量 Store 因 `0x8000` page fault 提前结束，未观察到有效 C/D 请求，voluntary Release/ReleaseData 仍未覆盖 |

上述两批 PASS 与基线、A1/C1 专项按实例、状态机、仓签名和校验值合并。C2 短样本自身新增 26 条迁移和 14 个状态，可缓存 Probe/写回批次将累计 C2 增量更新为 **28 条迁移和 15 个状态**。累计覆盖为 **109 / 3,078 条迁移、121 / 283 个状态**。新增命中主要落在 `PTWFilterEntry`、`Uncache`、`LsqWrapper` 和 `MemBlock`。`ProbeEntry` 与 `WritebackEntry` 的已观察迁移与此前批次的对应仓一致，没有重复计数。[C2 逐仓增量](/nfs/home/lixiangrui/.tmp/cov_closure_20261214/fsm/c2_cacheable/pass_report/fsm_delta.csv) · [C2 短批次汇总](/nfs/home/lixiangrui/.tmp/cov_closure_20261214/fsm/c2_short/results/summary.log) · [C2 可缓存汇总](/nfs/home/lixiangrui/.tmp/cov_closure_20261214/fsm/c2_cacheable/results/summary.log)

`2026121424` 的 Probe 波形同时证明了真实 B/C 一致性通路和两个目标 FSM 的内部状态变化。`2026121425` 只能证明配置和普通提交链路可稳定结束，不能将 page fault 事务解释为 voluntary Release。后续补测必须先保证合法可缓存 Store、同组替换和脏线保留，再以有效 C `Release/ReleaseData` 与 D `ReleaseAck` 握手作为归属条件。

## C2 失败样本和责任状态

`2026121426` 复用了上述可缓存 cfg，增加 384 笔 Store，并恢复 S1/S2 的 R/W/A/D/V/U 权限。样本在 `3752.700ns` 首次触发 `INT_WB_STA0_TRIGGER_PROVENANCE`，控制器稳定收尾，结果为 FAIL，`remote_unknown_jobs=0`。失败样本不进入 FSM 覆盖率合并。[稳定最终日志](/nfs/home/lixiangrui/.tmp/cov_closure_20261214/fsm/c2_dirty_permitted/results/status/seed_2026121426.final.log) · [失败波形摘录](/nfs/home/lixiangrui/.tmp/cov_closure_20261214/fsm/c2_dirty_permitted/wave/sta0.csv)

波形显示 `3690.200ns` 的 Store 地址为 `0x8000194b`，`fuOp=3`，事务为 8B Store，起始低四位为 `0xb`，实际跨越 16B。日志将 `ROB=1/10` 关联到 UID 170，`3745.200ns` 同一 ROB 的有效 MAB 写回被选到 STA0，`trigger=0`、`breakpoint=0`、MMIO/NCIO 均为 0。当前配置将跨 16B 权重设为 0，因此该地址与配置意图不一致。现有证据只能确认失败与历史 W38 的 STA0 触发来源签名一致，尚不足以确认 RTL、测试框架或地址生成责任。该样本保持 `PAUSED_ANALYSIS`，待从 FSDB 补取 UID 170 的 MAB enqueue、最终地址和权限来源后再决定是否更新历史记录。[历史同类记录](../../buglist/rtl/v2/rtl_buglist_2026-W38_20260914.md)

## 本轮异常

fresh 已观察到 seed `1301893402` 的 `RM_EXCEPTION_ADDRESS_MISMATCH`，第一条为 `357948.600ns`、UID `2243`、实际 VA `8847fbc0`、预期 `856db940`，同版本历史专项已有相同端点的确认记录。该 seed 不计入 FSM PASS 合并。该失败的历史证据和本次日志一并保留，供总控汇总责任。[当前稳定最终日志](/nfs/home/lixiangrui/.tmp/cov_closure_20261214/branch_campaign_baseline_fresh/status/seed_1301893402.final.log)

本次基线使用 RTL `f2145ad6`。复查时可用 [22 个 PASS 测试名单](/nfs/home/lixiangrui/.tmp/mem_ut_cov_merge_20261216.5j9gw3fz/archive/pass_tests.txt) 从[归档的原始覆盖库](/nfs/home/lixiangrui/.tmp/mem_ut_cov_merge_20261216.5j9gw3fz/archive/.codex_cov_branch_20261214/mem_ut/ver/ut/memblock/sim/cov_branch_baseline_82_20261214/cov/simv.vdb/vcs_cov/simv_rtl.cm.vdb)筛选对应测试。 [FSM 报告级排除文件](/nfs/home/lixiangrui/.tmp/cov_closure_20261214/fsm/final_baseline/reviewed_preview.elfile) 对应本版本的两项静态证明。
