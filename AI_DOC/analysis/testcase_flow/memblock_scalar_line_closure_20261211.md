# MemBlock V2 标量 Line 补测记录

## 1. 验收口径

- 同一 DUT：`015cc225bb165353b4deab0673ba0fbfe4643587`。原基线为 2026-12-09 的 1,533 条 PASS，用已审定的排除文件复算得 **159,949 / 167,060（95.7434%）**，未命中 7,111 项。
- 排除沿用原口径：向量专有模块、覆盖率／断言辅助模块、已审定不可达行、L2TLB/PTW、MBIST、I06/I08/I12。在共享实例中属于向量专用的场景单列；只有逐行证明且复算后才会从分母减除。一个可达场景碰撞不到或当前缺 driver，先保留为未完成项。
- 优先配置既有顶层事务。只有 cfg 无法控制关键先后关系时，才增加定向用例。定向只能经 MemBlock 的访存发射、LSQ、CSR、redirect、缓存／非缓存总线等顶层接口发送；内部状态仅供观察，不用 `force` 造事件。
- 只有日志通过的 seed 才进入覆盖合并。复算采用同一 RTL 源文件、可覆盖对象、实例及报告排除口径。单用例目标和合并后的净增分开记录；每个 Line 项按 URG 统计，不能用请求数替代。

原始基线目录：`/nfs/home/lixiangrui/.tmp/coverage_all_20261209/urg_analysis.tEZhm9`。在最终排除报告重新提取的 [7111 项实例/行明细](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/baseline_filtered_uncovered.csv) 已和既有场景 CSV 按实例、源码文件、行号全部对上。

## 2. 已实测：I05 原子地址从 STA1 发射

| 用例 | seed | 实际结果 |
|---|---:|---|
| `tc_dispatch_real_amoaddd_check_store` 默认 STA0 | 363706809 | PASS；STA0 发射和反馈，LDA0 写回；`MemBlock.sv:8026` 为 **0/1**。 |
| 同 cfg，`+MEMBLOCK_AMO_STA_PIPE_INDEX=1` | 20505005 | PASS；STA0 无竞争请求，STA1 握手、进入 `inner_state=2`、STA1 反馈，同 ROB LDA0 写回，CHECK_STORE 通过；同一 Line 为 **1/1**。 |
| `tc_dispatch_real_casq_check_store` STA1 | 666666 | PASS；slot 0/2 均从 STA1 发，逐片收到反馈；两次 LDA0 写回、CHECK_STORE 通过。 |
| `tc_dispatch_real_amo_misaligned_check_store` STA1 | 1472279988 | PASS；异常 `0x40` 符合预期且没有正常写效果。 |

基础仿真和 dispatch smoke 同样通过。此专项编译用于逐行 I05 对照，单独保存 VDB 和波形；不能直接拿它作整体累计分数。相关用例已登记到 [STA 专项 CSV](../../seq/memblock_amo_sta_lane_real_dut_testcases_20261211.csv)。专项证据目录：`/nfs/home/lixiangrui/.tmp/memblock_atomic_sta_lane_20261211.BJw9bc`。

## 3. 补测用例及实际结果

`+define+SYNTHESIS`、Line/contassign、编译时排除 `inner_ptw`，关闭波形和功能覆盖率。默认入口为 `basicTest / memblock_dispatch_real_smoke_vseq`。表中“独立新增”是每个用例与同口径基线单独合并的结果，同一行可被多个用例命中，不能相加。

| 配置或专项 | seed、规模和结果 | 独立新增及目标结论 |
|---|---|---|
| `cov_sbuffer_dual_store`，B1/B2 | 261211101：打开顶层周期 flushSb（4096 拍），4,000 项 PASS；261211112：512 拍、256 项 PASS | +990 / +224；二者合并相对 I05 净增 +1,001（B1 +792、B2 +206、B3 +3）。 |
| `cov_dcache_probe_batch`，D5/D6 | 261211122，384 项、512 拍周期排空，PASS | +241；累计差集中 D5/D6 目标项没有命中，新增来自其它路径。 |
| `cov_sbuffer_revisit_inflight`，B3 | 原 261211209/210 FAIL；保留复用源宽度并启用周期排空后，261211124，384 项 PASS | 新变体独立 +239；B3 累计命中 4/5。详见下方失败归属。 |
| `cov_dcache_release_queue_pressure`，D6 | 261211125，384 项、512 拍周期排空，PASS | +304；D6 所列尾部槽没有命中。 |
| `cov_dcache_mshr_hint_mlp`，S02 | 降低响应延迟且只生成 Load 的 128 项变体，261211139 PASS | +0；未命中 lane1/2 在目标 D beat 上的旁路。 |
| `cov_lsq_replay_stdep`，L1/L2 | 261211121（384 项）、261211137（128 项降压）均 ABORTED | 261211137 到达 terminal 前缀 128，但停在 flushSb 等待 empty，周期请求积累；无 PASS VDB。 |
| `cov_uncache_d_denied` / `cov_uncache_d_corrupt`，U3 | 261211205–208，256 项/seed，4/4 PASS | 两组均 +0；当前静态 Sv39 关闭 Uncache outstanding，不能把实际取得的 source 扩展解释为高槽已测。 |
| `tc_dispatch_real_cbo_zero`，B1 | 现有 CBO 定向入口，261211133，固定 6 笔访存 + 1 个 CHECK_STORE，PASS | +0；未触及 B1 剩余的全行写入目标。 |
| 原 Stream/SMS 训练，T1/H1/H2 | 261211131/132，512/256 笔 Load，2/2 PASS | +0/+0；不同 Load 的低位 PC 变化。 |
| `cov_dtlb_hwpf_stream_same_pc_index` / `cov_dtlb_hwpf_sms_same_pc_index` | 261211135/136，原训练入口 512/256 笔 Load，运行时覆盖 PC 步长，2/2 PASS | +389/+804；合并净增 +810，含 T1 +754、T5 +18、H1 +14、H2 +8、H3 +12、I01 +4。 |

预取对照只改已存在的 `MEMBLOCK_PC_STRIDE=33554432`（即 2²⁵）。真实 issue 的完整 PC 仍是 base + UID×stride；当前 Stream 的 PC hash 使用低 25 位，SMS PHT 的索引和标签也在该范围内。低位保持稳定后，多条真实 Load 可以训练同一索引。没有驱动内部 DTLB 请求。两份新 cfg 固化了对应变体的有效参数；新增名称不改写历史 VDB 的 cfg 身份。

两份新 cfg 随后以正式配置名复跑：Stream 的 261211141、SMS 的 261211144 均 PASS。再分别尝试 S1 PF 权重 10（261211142、261211145）与 S1 level=1（261211143、261211146，关闭固定主存范围以启用页级权重），保持 512/256 笔 Load，均 PASS。六个 PASS 合并后仅增 H3 的 4 项，T1/T5 没有进一步增量；参数打开或用例通过不等同于目标预取端口收到了该属性的响应。见[页级/故障对照](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/pf_page_fault.VRZV42/results/results.tsv)。

扩大训练地址窗口到 1 MiB、每个 seed 2,048 笔，保留相同 PC 索引。Stream 运行 261211151/152/153，SMS 运行 261211154/155/156；每组依次为正常、S1 PF 权重 15、S1 level 0/1 权重 30/70，6/6 PASS。与上一轮合并报告相比新增 **1,994 项**：T1 +1,972、T5 +18、H3 +1、D8 +3。见[仿真结果](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/pf_more_ways.RGvAdg/results/results.tsv)和[冻结参数](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/pf_more_ways.RGvAdg/tasks.json)。T1 达到本轮 Line 目标；这一结果不替代逐阶段权限功能覆盖检查。

原批次记录保留：[首批](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/first_cfg_run.4wQ5VM/results/results.tsv) 除 I05 PASS 外，261211101–108 共 8 次因未自然退出而中止；[第二批](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/second_cfg_run.kJirMj/results/results.tsv) 261211209/210 FAIL，205–208、211–212 因联停 ABORTED。后续结果见 [排空对照](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/flush_diag.CdFgSx/results/results.tsv)、[压力小样](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/cfg_pilots.FboqtW/results/results.tsv)、[Uncache/CBO 恢复](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/nc_cbo_recovery.jpEJU6/results/results.tsv)、[PC 与降压对照](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/targeted_cfg_retry.qg0ERa/results/results.tsv)。原运行与改变参数的诊断变体分别记账。

- **排空**：原 seed 261211101 在终结 4,000 项后无全局收尾；保持 seed、请求数，仅打开周期排空后完成。本现象与长 Sbuffer 超时和收尾要求看到新鲜 `sbIsEmpty=1` 一致。261211137 则已经发起 flush，等待 empty 超过 40,000 拍，仍需核对实际 Sbuffer/Uncache 哪个未空，暂不判定为 RTL 缺陷。
- **W38 已知 RTL 问题**：261211209 已重新开波形并独立确认。跨 16B 的 SD 从 STA0 进入 StoreUnit，实际 trigger 为 `f`，写入拆分缓冲的母请求却带 `0`；两个子请求完成后，缓冲仍用母请求的 `0` 经 STA0 写回，检查于 803.100ns 报错。见 [波形复核](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/revisit_wave.ajLJfZ/sta0_independent_review.md)和 [W38 原记录](../../buglist/rtl/v2/rtl_buglist_2026-W38_20260914.md)。261211210 同报错，尚未逐拍确认同源。检查保持开启。

## 4. 逐场景剩余点

[剩余逐行 CSV](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/urg_scalar.5gvQxW/remaining_scalar_lines.csv) 按实例、源码和行号关联场景。下表“新增”是所有 PASS 的并集；已排除项只记在排除列。顶层可构造但尚未验证的场景仍保留在分母。

| 场景 | 基线未命中 | 新增 | 排除 | 仍未命中 | 入口和下一步 |
|---|---:|---:|---:|---:|---|
| T1 | 2,726 | 2,726 | 0 | 0 | 扩大真实 Load 训练窗口后，本次基线列出的 T1 Line 已全部命中。 |
| L1 | 1,221 | 0 | 0 | 1,221 | 随机与降压 cfg 均未自然结束。用较老 Store 延迟送 STA，年轻 Load 的顶层 issue 指明等待 ROB；分别对照 strict，检查实际 cause[0]、槽号和自然排空。 |
| B1 | 976 | 841 | 0 | 135 | 密集 Store 与合法 flushSb 已覆盖 841 项；剩余 135 项包括全行写和组合。CBO.ZERO 单测通过但增量为零，需查目标口选择与提交并发。 |
| L2 | 310 | 0 | 0 | 310 | 复用顶层 issue 入口，先发真实 STA，再延迟其 STD；年轻 Load 读取同地址，观测 data-invalid、重放最终写回及槽号。 |
| L3 | 264 | 0 | 0 | 264 | 先配置 AF/PF 概率和 ROB 环回起点；多个候选仍需顶层并发故障与环回位对照。 |
| I13 | 247 | 0 | 0 | 247 | 先查 CSR 写入和事件输入的顶层可控性；覆盖有效事件、过滤、关闭对照。缺接口则明确列出。 |
| B2 | 206 | 206 | 0 | 0 | 密集可缓存 Store + 周期 flushSb 已覆盖全部。 |
| U1 | 187 | 0 | 0 | 187 | 第二批 NC 同窗和地址复用，拉长旧项在 A 前的等待；严格拍序以顶层背压定向。 |
| I11 | 138 | 0 | 0 | 138 | 需 Frontend/I-Cache 顶层接口的真实请求与匹配响应；当前 agent 不提供驱动，保持缺口。 |
| T5 | 103 | 36 | 0 | 67 | 预取训练实增 36 项；剩余加大 TLB 并行，按真实请求测试 stage、页级和各 slot。 |
| P1 | 97 | 0 | 0 | 97 | 先核实 PMP 高组 CSR 输入和 RM 对应；按 csr 写掩码/锁定再发不同权限访存。 |
| D4 | 91 | 0 | 0 | 91 | 合法 MMIO 访问 DCache CtrlUnit；先核对寄存器访问路由，与 I10 一起构造。 |
| D3 | 90 | 0 | 0 | 90 | 需要同一物理块、前一拍 Load/Prefetch 建项及下一拍已提交 Store；优先 cfg 压力，必要时顶层定向。 |
| L5 | 65 | 0 | 65 | 0 | 共享 LSQ 中只服务向量提交、反馈和异常的块已排除。 |
| T3 | 62 | 0 | 0 | 62 | 以虚拟化 cfg 提高 Guest GPA 补取机会；精确等待取消再由合法顶层响应与 redirect 定向。 |
| I10 | 44 | 0 | 0 | 44 | 检视顶层 MMIO 窗口的合法读写是否能到达；按软硬件握手定向填满并回卷队列。 |
| D6 | 38 | 0 | 0 | 38 | Release 压力 cfg PASS；目标槽未命中。顶层用同 set 不同 tag 的 dirty victim 并延迟真实 C.source 匹配的 ReleaseAck。 |
| S02 | 36 | 0 | 0 | 36 | 常规 cfg 未自然结束，128 笔纯 Load 短延时变体 PASS 但无增量。按真实 miss 和 D.source 锁定回包 beat，改变目标 Load lane 发射相位。 |
| U2 | 30 | 0 | 0 | 30 | 第二批 NC 压力；高槽及字节重叠不足时，以合法总线控制驻留。 |
| U3 | 30 | 0 | 0 | 30 | 第二批 NC 错误响应；通过真实 A.source 返回匹配 D。历史异常不计 PASS 覆盖。 |
| H3 | 24 | 17 | 0 | 7 | 已命中 17/24；提高双来源候选并发，剩余按真实相邻握手观察选中顺序。 |
| D5 | 22 | 0 | 0 | 22 | Probe 批 cfg PASS；不足以占满低槽。下一步从顶层 B 连续发合法 Probe，按匹配的 C 握手验证高槽。 |
| S04 | 17 | 0 | 17 | 0 | 同一个合法 DCache 响应的 miss 与 replay 相等。状态判断需要 miss=1 且 replay 不取真，在该 RTL 构型不可达。 |
| H1 | 14 | 14 | 0 | 0 | Stream 稳定 PC 训练已全部命中。 |
| D8 | 12 | 3 | 0 | 9 | 预取负载新增 3 项；余项与 D4 一起核对伪错误控制是否有合法 MMIO 入口；预取监控用普通访存训练。 |
| H2 | 8 | 8 | 0 | 0 | SMS 稳定 PC 训练已全部命中。 |
| I01 | 8 | 4 | 0 | 4 | 普通预取训练已覆盖一半；按真实 PF0/PF1 请求检查阶段选择，剩余组合需对应的顶层 CSR 和 L2TLB 合法响应。 |
| T2 | 8 | 0 | 0 | 8 | 先核实合法顶层翻译事务可否保留重叠映射；不可由合法事务构造时必须有静态证明。 |
| B3 | 5 | 4 | 0 | 1 | 已覆盖 4/5；剩余槽由真实 cache 请求和回复背压控制旧项在途，再发同物理行。 |
| S08 | 5 | 0 | 0 | 5 | 跨页 Store，按真实 S1 或两阶段 miss 回包令第二子页故障。 |
| I03 | 4 | 0 | 0 | 4 | 通过 Guest 合法 GPF 回包及较老未完成访存拉长等待 ROB 队首窗口。 |
| L6 | 4 | 0 | 0 | 4 | 先以 CBO 与正常访存配置拉高冲突；同拍入队取消由合法 redirect 序列定向。 |
| S05 | 4 | 0 | 0 | 4 | STA1 CAS.Q 专项只证明地址 STA1；STD1 路由需单独核实 RTL 与顶层发射约束。 |
| I02 | 3 | 0 | 0 | 3 | 调低 L2TLB 回包速度并增加同页并发；若需精确重叠，按顶层 miss 和 response 握手定向。 |
| I07 | 3 | 0 | 3 | 0 | 顶层只锁存向量 Segment 异常的块已排除，共享异常输出保留。 |
| S06 | 3 | 0 | 0 | 3 | 跨 16B Load + 较老合法 redirect；按分裂待响应窗口发冲刷。 |
| S03 | 2 | 0 | 0 | 2 | 增加 AMO 与缓存冲突机会；有需求时用真实 WBQ 占用和 AMO 请求做定向。 |
| S09 | 2 | 0 | 0 | 2 | 跨页 Store，只让一个子页未命中；等待真实翻译后检查有限重发。 |
| D9 | 1 | 0 | 0 | 1 | LR/SC 期间通过同物理块合法 Probe/dirty victim 制造 Writeback；比较 reservation。 |
| I05 | 1 | 1 | 0 | 0 | AMOADD.D + STA1，专项已核对 Line 8026。 |

## 5. 分母复算及累计覆盖

| 口径 | 命中 / 总项 | 未命中 |
|---|---:|---:|
| 原基线原排除 | 159,949 / 167,060 | 7,111 |
| 加入 S04 静态不可达排除 | 159,949 / 167,043 | 7,094 |
| 加入共享实例的 68 项向量专用排除 | 159,949 / 166,975 | 7,026 |
| 合入 28 个补测 PASS | **163,809 / 166,975（98.1039%）** | **3,166** |

- S04 的同一合法 DCache 响应的 miss/replay 两位恒等。见 `MainPipe.sv:2632/2634`、`DCache.sv:20348`；两位若都为 X，`if (miss)` 也不取真。因此 `AtomicsUnit.sv:441–451,453–458` 对应 Block 71–81、83–88 仅减去 17 个分母项。
- 向量专用只排十个块：MemBlock 590；VirtualLoadQueue 2558/2559；StoreQueue 5079–5082、7061、7067、7069。包括向量 Segment 异常寄存器、向量提交和异常 ROB key。保持相邻的共享异常输出、S2 等待及标量 CBO/MMIO。见 [独立映射](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/revisit_wave.ajLJfZ/vector_exclusion_handoff.txt)。
- [排除文件](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/memblock_line_exclude_scalar.elfile)、[同口径基线](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/baseline_exclude_scalar/hierarchy.html:100)、[累计报告](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/urg_scalar.5gvQxW/cumulative/hierarchy.html:100)、[PASS 选择](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/urg_scalar.5gvQxW/pass_rows.tsv)及[逐项差值](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/urg_scalar.5gvQxW/delta/line_delta.csv)。相对于同一分母基线实增 3,860 项；85 项排除未进入新增计数。
- 本轮未到 100%。T1 已补齐，L1/L2 仍缺 1,531。后续优先处理 LSQ 收尾及顶层定向；多路响应择拍、尾部槽占用再使用顶层定向。对 I11 等缺对端的场景，先补合法顶层事务和检查。尚未查清可达性或缺驱动的项不作为分母排除。
