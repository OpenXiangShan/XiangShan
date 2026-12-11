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

## 3.1 LSQ 地址依赖、性能事件和内部 MMIO 补测

| 目标 | 激励与实际规模 | 仿真、Line 结果 |
|---|---|---|
| L1：两种等待策略 | 定向 `memblock_lsq_addr_wait_line_vseq / cov_lsq_addr_wait_directed`，261211161/162。主表固定两笔：较老 SD 延迟 64 拍，年轻 LD 同址并带真实依赖；分别设置 strict 权重 0/100。 | 两次 PASS。年轻 LD 先握手，最终读回 SD 数据 `0x12345678aabbccdd`，两条都退休后通过一次顶层 `flushSb` 完成。URG 相对上一轮并集 +3：`LoadQueueReplay.sv:18359,31738,31739`。写入在有效 enqueue、`cause[0]`、槽 0 条件下发生。 |
| L1：三路与多槽 | 复用 `cov_sbuffer_dual_store`，减到 512 笔、周期排空 512 拍，地址复用偏向 Load-after-Store，打开 MDP wait。261211163/164 分别用 non-strict/strict。 | 261211164 PASS，L1 +323；新增覆盖涉及 lane0/1/2。261211163 的 512 笔访存均退休、首笔 flush 已发，但长期等待 empty，收敛后为 ABORTED。 |
| L1：扩大可缓存 Load 并发 | 同一 cfg 改 Load:Store 权重至 7:1，三路 Load，增加延迟变化，排空周期 2048 拍；261211167/168 strict 权重 100，261211169 为 50；均 768 笔。 | 261211169 PASS，L1 +503。前两笔 seed 的 768 笔访存均到 terminal，随后至少十万服务拍没有提交/排空进展，收敛后为 ABORTED。仍需核对 Sbuffer/Uncache 的实际不空来源；这不是 RTL 责任结论。 |
| L3：PF 和 ROB 环回 | 复用 `cov_sbuffer_dual_store`，261211165，512 笔 Load；关闭固定映射窗口，S1 PF 权重 15，ROB 从靠近环回处起步。 | PASS，最后一笔到 ROB flag=1；普通 PF 路径和环回通过，但 L3 +0。剩余项需要当拍两个有效候选、或较早异常仍保存时加入新候选；需要区分真正只接向量的入口与共享的仲裁块。 |
| I13：性能事件 CSR | 定向 `memblock_csr_perf_event_line_vseq`，261211166。复用 address-wait 的两笔主表，在 Sv39 放行前经 CSR agent 对 `0x323–0x33A` 先写 OF/INH，再逐项清零，共 48 笔分发写。 | PASS，I13 +247，剩余 0。Line 核对每个未覆盖实例的寄存器赋值；未以此声称所有计数器统计语义均已覆盖。 |
| D4/I10：内部 DCacheCtrl 读 | 先用 cfg 覆盖，261211170，8 笔 Load；VA 页内偏移限制在 128B，Sv39 映射到 `0x38022000–0x3802207f`，保留真实 MMIO 路径。 | FAIL。VA `0x8000001c` 译成 PA `0x3802201c`，首笔在 RM 等待外部 Uncache D 账本时无法比较，另外两条错误为未消费随报。Scala 的 `Uncache → uncache_xbar → DCacheCtrl` 和生成的 `TLXbar_6` 表明这是内部路由，不在通用外部 responder 取证范围。需要核实内部 A/D 和 DCacheCtrl 寄存器语义后补专用模型；现有 FAIL 不合并，暂不定性为 RTL 缺陷。 |
| L2：单 STD、多 STA | 复用 `cov_sbuffer_dual_store`，261211171/172，384 笔/seed。限制 STD=1，保留 STA=2，使用 Load-after-Store 地址复用且关闭 MDP 地址等待。 | 261211172 PASS，合并净增 0；261211171 已到 terminal 384 但等不到 flush empty，ABORTED。无法用这一 cfg 固定目标 STA/STD 的先后间隔。见[结果](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/lsq_std_pressure.VgDA7b/results/results.tsv)。 |
| T3/I03：Guest 翻译与异常 | 复用 `tc_memblock_csr_random_config`，261211174/175 各 96 笔 Load，初始 VU + VS Sv39 + G-stage Sv39x4，S2 GPF 权重分别为 0/20。 | 两个 PASS；日志确认真实 all-stage 翻译，175 另有 5 笔 GPF 写回；合并后 T3 +12、I03 +4，I03 缺口归零。见[结果](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/guest_csr_line.IGwj4L/results/results.tsv)。 |
| L2：固定 STA、Load、STD 顺序 | `memblock_lsq_data_wait_line_vseq`，261211173，14 笔：1 笔预热 Load、1 笔较老 SD、12 笔同地址年轻 LD。只在手工主表中为这笔 SD 指定首次 STD 延迟，不改普通调度。 | PASS；STA 于 920.9/1260.9ns 实际握手，年轻 LDA 三路于 1890.9–1920.9ns 进入，STD 于 3190.9ns 才握手；12 条均返回 `0x0fedcba987654321`。URG 核对 `LoadQueueReplay` 的 `cause[2]` SQ 阻塞索引写入，L2 +14。见[结果](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/lsq_data_directed.j5MZVw/results/results.tsv)。 |

最新源码另执行基础、真实 dispatch smoke 和原 L1 回归，261211176–178 均 PASS，见[复测](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/lsq_data_default_smoke.KNxoB6/results/results.tsv)。这 3 个冒烟验证不计入下表的补测 VDB 数量。

仿真证据：[两笔地址依赖](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/lsq_addr_wait.Nztlw6/results/results.tsv)、[512 笔变体与 PF](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/lsq_cfg_replay_fault.91oHod/results/results.tsv)、[768 笔变体](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/lsq_high_replay.fRsVQj/results/results.tsv)、[性能事件寄存器](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/csr_perf_line.cCAVdk/results/results.tsv)、[DCacheCtrl 诊断](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/dcache_ctrl_read.VHcuNw/results/results.tsv)。多次运行复用同一 cfg 名时，以对应结果目录下冻结的 `effective_plusargs.txt` 或 per-task `effective_plusargs.txt` 为准。

## 4. 逐场景剩余点

[剩余逐行 CSV](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/urg_data_scalar.mDgyye/remaining_scalar_lines.csv) 按实例、源码和行号关联场景。下表“新增”是所有 PASS 的并集；已排除项只记在排除列。顶层可构造但尚未验证的场景仍保留在分母。

| 场景 | 基线未命中 | 新增 | 排除 | 仍未命中 | 入口和下一步 |
|---|---:|---:|---:|---:|---|
| T1 | 2,726 | 2,726 | 0 | 0 | 扩大真实 Load 训练窗口后，本次基线列出的 T1 Line 已全部命中。 |
| L1 | 1,221 | 829 | 0 | 392 | 两笔定向证实 lane0、槽 0 的 cause[0] 入队；512 笔 strict 和 768 笔混合 strict 扩至多 lane／槽位。其余 lane／槽组合按逐行 CSV 复核。 |
| B1 | 976 | 841 | 0 | 135 | 密集 Store 与合法 flushSb 已覆盖 841 项；剩余 135 项包括全行写和组合。CBO.ZERO 单测通过但增量为零，需查目标口选择与提交并发。 |
| L2 | 310 | 14 | 0 | 296 | 顶层三路定向已证明 STA→Load→STD 及 data-invalid 回放。后续扩大同一时窗内的在途请求，覆盖各 lane/槽的组合。 |
| L3 | 264 | 0 | 40 | 224 | 普通 PF + ROB 环回（261211165）通过，目标 +0。40 项已证实为向量专用输入锁存并排除。其余保留；按标量、Uncache 专口和共享仲裁继续复核。 |
| I13 | 247 | 247 | 0 | 0 | 经顶层 CSR 分发两轮写 mhpmevent3–26，原缺口全部命中。 |
| B2 | 206 | 206 | 0 | 0 | 密集可缓存 Store + 周期 flushSb 已覆盖全部。 |
| U1 | 187 | 0 | 0 | 187 | 第二批 NC 同窗和地址复用，拉长旧项在 A 前的等待；严格拍序以顶层背压定向。 |
| I11 | 138 | 0 | 0 | 138 | 需 Frontend/I-Cache 顶层接口的真实请求与匹配响应；当前 agent 不提供驱动，保持缺口。 |
| T5 | 103 | 36 | 0 | 67 | 预取训练实增 36 项；剩余加大 TLB 并行，按真实请求测试 stage、页级和各 slot。 |
| P1 | 97 | 0 | 0 | 97 | 先核实 PMP 高组 CSR 输入和 RM 对应；按 csr 写掩码/锁定再发不同权限访存。 |
| D4 | 91 | 0 | 0 | 91 | cfg 能产生目标范围的 MMIO Load，但内部分支缺独立取证及设备语义；先补 DCacheCtrl 专用只读观察和寄存器参考，再测试写掩码与注错流水。 |
| D3 | 90 | 0 | 0 | 90 | 需要同一物理块、前一拍 Load/Prefetch 建项及下一拍已提交 Store；优先 cfg 压力，必要时顶层定向。 |
| L5 | 65 | 0 | 65 | 0 | 共享 LSQ 中只服务向量提交、反馈和异常的块已排除。 |
| T3 | 62 | 12 | 0 | 50 | Guest 两阶段 cfg 已命中 12 项；剩余补取请求取消、各端口和指定先后用顶层响应与 redirect 定向。 |
| I10 | 44 | 0 | 0 | 44 | 经顶层 Load/Store 到内部 DCacheCtrl；先补同 D4 的合法事务与检查，然后按真实握手验证队列填满和回卷。 |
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
| I03 | 4 | 4 | 0 | 0 | Guest 两阶段 cfg 已命中全部原缺口。 |
| L6 | 4 | 0 | 0 | 4 | 先以 CBO 与正常访存配置拉高冲突；同拍入队取消由合法 redirect 序列定向。 |
| S05 | 4 | 0 | 0 | 4 | STA1 CAS.Q 专项只证明地址 STA1；STD1 路由需单独核实 RTL 与顶层发射约束。 |
| I02 | 3 | 0 | 0 | 3 | 调低 L2TLB 回包速度并增加同页并发；若需精确重叠，按顶层 miss 和 response 握手定向。 |
| I07 | 3 | 0 | 3 | 0 | 顶层只锁存向量 Segment 异常的块已排除，共享异常输出保留。 |
| S06 | 3 | 0 | 0 | 3 | 跨 16B Load + 较老合法 redirect；按分裂待响应窗口发冲刷。 |
| S03 | 2 | 0 | 0 | 2 | 增加 AMO 与缓存冲突机会；有需求时用真实 WBQ 占用和 AMO 请求做定向。 |
| S09 | 2 | 0 | 1 | 1 | Block 141 的写入需要状态 1/3 同拍成立，已排除；保留跨页 Store 子请求的合法待重发路径。 |
| D9 | 1 | 0 | 0 | 1 | LR/SC 期间通过同物理块合法 Probe/dirty victim 制造 Writeback；比较 reservation。 |
| I05 | 1 | 1 | 0 | 0 | AMOADD.D + STA1，专项已核对 Line 8026。 |

## 5. 分母复算及累计覆盖

| 口径 | 命中 / 总项 | 未命中 |
|---|---:|---:|
| 原基线原排除 | 159,949 / 167,060 | 7,111 |
| 加入 S04 静态不可达排除 | 159,949 / 167,043 | 7,094 |
| 加入共享实例的 68 项向量专用排除 | 159,949 / 166,975 | 7,026 |
| 额外排除 40 项向量锁存及 1 项互斥分支 | 159,949 / 166,934 | 6,985 |
| 合入 38 个补测 PASS | **164,915 / 166,934（98.7905%）** | **2,019** |

- S04 的同一合法 DCache 响应的 miss/replay 两位恒等。见 `MainPipe.sv:2632/2634`、`DCache.sv:20348`；两位若都为 X，`if (miss)` 也不取真。因此 `AtomicsUnit.sv:441–451,453–458` 对应 Block 71–81、83–88 仅减去 17 个分母项。
- 向量专用只排十个块：MemBlock 590；VirtualLoadQueue 2558/2559；StoreQueue 5079–5082、7061、7067、7069。包括向量 Segment 异常寄存器、向量提交和异常 ROB key。保持相邻的共享异常输出、S2 等待及标量 CBO/MMIO。见 [独立映射](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/revisit_wave.ajLJfZ/vector_exclusion_handoff.txt)。
- 本轮追加 40 项向量输入锁存：`LqExceptionBuffer.sv` Block 182/185（输入 3/4）仅来自 LoadQueue 的向量反馈，`StoreExceptionBuffer.sv` Block 208/211（输入 4/5）仅来自 StoreQueue 的向量反馈。保留相邻标量/Uncache 候选和未单独核完的共享仲裁块。
- 追加排除 `StoreMisalignBuffer.sv:803` Block 141：外层 `_GEN_15` 需要 `bufferState==3`（等子请求响应），内层 `_GEN_36` 需要 `bufferState==1`（生成拆分请求），两条件同拍互斥。保留状态 3 的真实 replay 路径。
- [排除文件](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/urg_scalar_scope.QcVIHW/memblock_line_exclude_scalar.elfile)、[同口径基线](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/urg_scalar_scope.QcVIHW/baseline/hierarchy.html:100)、[累计报告](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/urg_data_scalar.mDgyye/cumulative/hierarchy.html:100)、[全部新增 PASS 选择](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/urg_data_scalar.mDgyye/all_supplement_pass_rows.tsv)及[逐项差值](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/urg_data_scalar.mDgyye/delta/line_delta.csv)。相对于同一分母基线实增 4,966 项；126 项排除未进入新增计数。
- 本轮未到 100%。L1/L2 仍缺 688 项。已有两个合法顶层触发路径，后续扩大各 lane、队列槽和环回组合；多路响应和尾槽场景需要从顶层定向。I11 缺前端桥对端；D4/I10 已用 cfg 到达内部地址窗，需要补内部分支的只读取证和寄存器模型。U1/U2/U3 需启动真实 outstanding 并控制外部 A/D 的驻留。未验证可达性或缺驱动的项继续保留在分母。
