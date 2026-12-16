# MemBlock V2 剩余 30 个 Line 场景的用例构造清单

基准为前轮 [标量 Line 补测记录](memblock_scalar_line_closure_20261211.md)：164,915/166,934，缺 2,019 项。下表是待验证的构造路线，不能把计划、合法性推断或普通 PASS 当成命中结论。逐项与基准的实例、源码行及 URG Block 对照。第一批 L1/L2 有独立实现方案；需要驱动、RM 或路由改动的后续项，先完成对应专项设计与独立审查。

| ID（项数） | 顶层用例构造 | 满足条件及验收 |
|---|---|---|
| L1 (392) | 定向：较老同址 SD 延迟 STA；年轻 LD 多路入队；strict=0/100 对照。 | 实际 Replay `cause[0]`，按入队 mask 与分配槽核对阻塞 SQ 索引、strict 和最终 LD 数据。 |
| L2 (296) | 定向：预热；同址 SD 先发 STA、延迟 STD；其间分批发 LD。 | 实际 `cause[2]`；逐槽/逐 mask 核对。若节奏不足，再调相位或依次消耗实际空槽。 |
| L3 (224) | 定向：较老指令短期阻塞提交，使多条标量 PF/AF 或真实 Uncache 故障重叠，分别安排在 ROB 环回前后。 | 观察两个候选同时有效、故障队头、VA/GPA 清理和重发；向量独占块逐项证明后另审，标量/共享块保留。 |
| U1 (187) | 先用既有 CSR 配置将 Uncache outstanding 打开，PBMT=NC；顶层响应器对真实 A 调整接收/返回节奏，并使两笔同 sector 不同 byte mask 的请求相邻到达。 | 旧槽在可合并窗口，掩码确实重叠或扩展；核对按槽地址、掩码、数据与最终内存。 |
| U2 (30) | U1 多地址对照，把待响应 NC Store 驻留到高槽，年轻 LD 分覆盖/不覆盖的 mask。 | 实际槽位和前递候选、最终字节数据正确；若普通 ROB 顺序禁止五个并存，先证实并重新规划。 |
| U3 (30) | 同 U1 建立高槽，多 source A 真实握手后返回匹配的 AccessAck/Data；正常/denied/corrupt 分开。 | 核对对应槽及异常归属、期望结果，失败 seed 不进并集。 |
| I11 (138) | 先核实前端桥的真实顶层 requester，补最小对端；发送多个合法取指、返回匹配 source/size 的 D，拉开下游接收窗口。 | 核对队列 enq/deq、wrap、source 与数据；顶层不可驱动的输入单独给静态证明。 |
| B1 (135) | cfg 优先：密集双 Store，地址步进覆盖一行四个 16B 块；按字节、半字、字、双字选择 mask；CBO.ZERO 单独核对全行。 | Sbuffer 第二输入真实握手及对应槽/字节写入，最终 cacheable Store 可见。 |
| B3 (1) | 定向：先用合法顶层缓存总线背压保持同物理行旧槽在途，填到第 15 槽再发相同行。 | 新槽保存等待掩码，旧项完成后才允许发出。 |
| D4 (91) | 实际发射到 DCacheCtrl MMIO 地址窗口；增加内部设备专项 RM 后，用不同字节宽度读写已核实寄存器。 | 设备 A/D 真握手、字节掩码与设备状态比较；不伪造外部 D。 |
| I10 (44) | 复用 D4 内部 MMIO 读写，排列可合法重叠的响应和背压。 | 核对内部缓冲各槽、入出队和回卷；若串行性阻挡先验证接口上界。 |
| D8 (9) | 合法 MMIO 配置伪错误的目标 bank，再用可缓存读写目标 bank；非目标 bank 作对照。 | 实际注错选择器只置对应位，检查预期错误与数据，不屏蔽既有异常检查。 |
| D3 (90) | 先让冷 Load/训练预取占用不同 MSHR，再经 ROB 提交同物理行、同 alias 的 Store，扫描相对间隔。 | 确认真实 primary 分配后的正确周期完成 merge，并核对行地址和数据。 |
| D5 (22) | cfg 批量 Probe 若不足，顶层 B 发多个协议合法、各自可追踪的 Probe，合法拖延 C 流量。 | 观察高 Probe 槽分配、对端接收与同 ID 反馈后清槽。 |
| D6 (38) | 带写分配的同 set 不同 tag 定向制造 dirty victim，经真实 C 保留未 ACK 源，之后归还匹配 ReleaseAck。 | 占用、高槽、wrap、回收和写回数据逐一核对。 |
| S02 (36) | 冷 Load 取得真实 A source；匹配 Hint/GrantData beat 调相位，并让目标 Load 经过 lane1/2。 | 按 D source、MSHR、beat/行内偏移观察旁路；用不同字节的数据检查最终写回。 |
| T2 (8) | 先核实允许运行中经合法 PTE 更新、fence 和上下文形成多重命中的顺序；只由真实 miss 得到合法回复。 | raw 多重命中、筛选和计数事件都须出现。处于未证实时不把冲突回包作为激励。 |
| T3 (50) | Guest Sv39/Sv39x4，向已缓存 GPF 的页分批发 Load/HSV，改变端口竞争及较老 redirect 对 GPA 持有窗口的相位。 | 核对 GPA owner、ROB key、有效 flush 及异常 VA/GPA。 |
| T5 (67) | 扩展真实 miss 的 VPN 和端口并发；选 noS2/onlyS2/allStage 合法上下文，按实际 request 返回对应页级。 | 筛选器高槽实际有效，且仅命中有效 VPN 覆盖范围；相邻页作对照。 |
| I01 (4) | 同 PC 真实访存训练预取；按预取口的实际请求阶段设计合法页级回包。 | 预取第 1 请求者确实到 PTW 口 7；逐段核对去重。阶段无入口时先出可达性证明。 |
| I02 (3) | 同 VPN 多路请求与仍在途的真实回包对齐，尝试普通 Load 和 HLV 的不同阶段对照。 | 确认新 miss 未被上游提前滤去，且 replay 位实际变化并被锁存。 |
| H3 (7) | cfg 复用同 PC Stream/SMS 训练，调整访问步长及两个来源的时钟相位。 | 目标来源当拍有效、赢得仲裁并更新 lastGrant。 |
| P1 (97) | 静态 CSR sequence 追加 PMP 高组合法分发写；先写地址、后设权限，锁位放末尾；每个对照重新启动。 | 确认高组真实 CSR 地址、掩码和锁字段，给出 allow/deny 访问及 RM 预期。 |
| S03 (2) | AMO 前留在途的合法 dirty victim/总线背压，使 AMO MainPipe 请求遇到 WBQ/MSHR 资源占用。 | 原子实际收到 miss/replay 并重试，最终只生效一次。 |
| S05 (4) | 核实整核原子数据可走 STD1 后，定向 CAS.Q 分片切换 STD lane；相等、不等对照，各 64 位图样不同。 | 各分片送对位置；观察 STD1 捕获字段并校验最终旧值和内存。 |
| S06 (3) | 定向跨 16B Load；暂缓真实拆分子请求返回，使用较老合法 redirect 冲刷。 | 拆分缓冲确实在用，flush 后旧实例不完成，重发实例正常。 |
| S08 (5) | 顶层跨页 Store，首子页允许、次子页明确 PF/GPF，在真正进入 pending 后回包。 | 异常属同 ROB 子请求，未发送位按分支清除；如命中 W38 老缺陷保留原证据。 |
| S09 (1) | 顶层跨页 SD，第二子页初始 DTLB miss；合法延迟回包使同 ROB 子请求先产生 need_rep。 | 原位图待重发分支保持，回填后重新发出；须确认 URG 计入该分支。 |
| L6 (4) | 定向在真实更老违例/故障 redirect 的一拍前后，提供正待确认入队的 younger LD。 | 核对取消数锁存、LQ 指针、旧请求提交无副作用。 |
| D9 (1) | LR 后在 reservation 窗口内用合法 Probe/脏替换让同物理行进入 Writeback，再发 SC。 | 观察写回选中地址清除 reservation，SC 不得写入；异址做对照。 |

维护该清单时，每次试跑登记实际配置、种子、请求数、PASS/FAIL、首个未满足条件和新增 Line；仅以同排除口径的 PASS 并集更新累计值。历史基线中已经排除的向量、L2TLB/PTW、MBIST、I06/I08/I12 等不在这些激励的目标内。


## 2026-12-12 仿真与覆盖证据

DUT 为 `015cc225bb165353b4deab0673ba0fbfe4643587`；固定分母 166,934。现有排除不变。按实例与源码行分别对比每个阶段的 URG 未命中项：

| 批次 | seed / 实际请求数 | 结果 | 本阶段新增 / 剩余 |
|---|---|---|---|
| LSQ 对照及三路扩大窗口 | 261212001–010；含 2/14 笔原用例和 32/68 笔试点 | 10/10 PASS | L1 +37，L2 +46 |
| LSQ 双路，固定入队宽度 2/3/4 | 261212020–028；各 68 笔 | 9/9 PASS | L1 +44/剩 311；L2 +16/剩 234 |
| PBMT=NC 多在途 | 261212307–309；64/96/128 笔 | 3/3 PASS，309 实际 A.source=15 | U2 +30、U3 +30，均闭合；U1 +75/剩 112 |
| Sbuffer 配置补测 | 261212301–303 各 4,000；304 为 384；305/306 各 768 | 6/6 PASS | B1 +135、B3 +1，均闭合 |

Sbuffer 301 的普通指令均已退休；周期 flushSb 在收尾等待超过一百万拍，最终仍正常结束，无 UVM ERROR/FATAL；保存告警备查。B1/B3 的 Line 结果经独立复核，不能代替 CBO.ZERO 整行写语义的功能检查。

- [本阶段累计](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/urg_sbuffer.idTzGv/cumulative/hierarchy.html:100)：**165,329/166,934（99.0385%）**；较本轮起点 +414，剩 1,605 项、27 组。
- [LSQ 对照及三路](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/lsq_slots_pilot.NRlUpo/results/results.tsv)、[68 笔补跑](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/lsq_slots_full.b3TLXD/results/results.tsv)、[双路](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/lsq_pair.v9w1GS/results/results.tsv)、[NC 多在途](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/nc_slots.bAsAKy/results/results.tsv)、[Sbuffer](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/sbuffer_slots.RA9tIK/results/results.tsv)。
- U1 专项经独立复核：允许第一笔同类 NC 完成 Uncache 内部 A 握手后等 D；第二笔同址进入 `waitSame`，第三笔在 D 前合进第二项。三笔同地址同宽度足以覆盖对应槽 7 项。先复用现有同类地址复用和长 D 延迟 cfg，并混入不同地址以遍历槽；顶层 A 未握手不代表内部 A 未握手。验收用实际合并、同 sid、最终数据/提交和 Line。

### 专项补跑后的实际结果

| 批次 | seed / 实际请求数 | 仿真 | 目标 Line |
|---|---|---|---|
| [PMP/PMA 寄存器写入](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/pma_pmp_line.rHw6Iw/results/results.tsv) | 261212311/312，1/64 笔；默认及原冒烟 261212313/314，100/64 笔 | 4/4 PASS | P1 +97，剩 0 |
| [NC 合并与 LSQ 三路试点](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/lsq_middle_nc.lptxcT/results/results.tsv) | 261212320–323 各 512 笔 NC；261212040–042 各 9 笔 LSQ | 7/7 PASS | U1 +112，剩 0；L1 +3、L2 +28，分别剩 308、206 |
| [LSQ 三路相位对照](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/lsq_align.tXikc4/results/results.tsv) | 261212043–045，各 9 笔 | 3/3 PASS | 没有三路同拍首发，目标无增量 |
| [较老 MMIO Store 故障替换较年轻 PF](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/sq_exception_line.hxMZF7/results/results.tsv) | 261212340/341，各 2 笔；普通和 ROB 环回（159→0）分别运行 | 2/2 PASS | L3 +10，剩 214 |

[累计 URG](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/urg_sq.XFip0M/cumulative/hierarchy.html:100)：**165,579/166,934（99.1883%）**，本轮 +664，剩 **1,355** 项。现有排除文件及分母不变。

L3 对余下 214 项的独立源码判定：178 项依赖向量语义；34 项存在标量构造路线（SQ 16、LQ 18）；SQ 第 536/570 行各 1 项要求已到 ROB 头部的 MMIO Store 还存在较老的异常候选，需要单独保留不可达证明。这些条目目前全部留在分母；不能将判定当作已覆盖，也没有把它们加入排除文件。

### LSQ 同拍发射与 SQ 同拍仲裁

- [LSQ 三路定向](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/lsq_cohort.c7pkDW/results/results.tsv)：261212046–048 各 9 笔，默认和原冒烟 261212049/050 分别 100/64 笔，5/5 PASS。真实 LDA0/1/2 握手同拍；L1 +4、L2 +4，分别剩 304、202。原先按独立延迟的 6 个 seed 没有 LDA2 握手；现在按组等待所有候选可发射，再走原 driver。
- [SQ 同拍专项](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/sq_overlap.5zNup1/results/results.tsv)：261212350–369，20/20 PASS，分别覆盖无驻留、有驻留的标量异常候选与真实 MMIO denied 同拍条件。SQ 的 16 个目标项全部命中；L3 还剩 LQ 的 18 个标量项、178 个向量依赖项及 2 个合法标量顺序不可达项。
- [合并 URG 报告](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/urg_overlap_cohort.dwcaDb/cumulative/hierarchy.html:100)：**165,603/166,934（99.2027%）**，剩 **1,331** 项；与前一检查点相比新增 24 项。覆盖分母与排除不变。

[LSQ 波形逐拍摘录](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/lsq_cohort_wave.Xui3cP/cohort_fsdb_edges.tsv) 核实三个专项 seed 均触发两次 `needEnqueue=101` 和 `newEnqueue=101`，实际分配槽 2/3、4/5；046/047 为地址依赖（strict 分别为 0/1），048 为数据依赖。两次分配验证了掩码，但没有遍历槽位和 SQ 环回，余项保持开放。

### 相邻 Replay 掩码与后续验证

- [相邻掩码试跑](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/lsq_adjacent.b7PevK/results/results.tsv)：261212051–053 各 9 笔，3/3 PASS。[波形摘录](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/lsq_adjacent_wave.kPuR6A/adjacent_fsdb_edges.tsv) 确认 `needEnqueue=newEnqueue=111/011`、槽 3/4/5 和 6/7，覆盖地址依赖 strict=0/1 及数据依赖三种对照。固定排除文件下新增 `LoadQueueReplay.sv:27254/27255` 两项。后续按实际分配槽和 SQ key 扫描，不能从主表或 ROB 编号推断槽号。
- [同口径累计 URG](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/urg_lsq_adjacent_fixed.VcdNJf/cumulative/hierarchy.html:100)：**165,605/166,934（99.2039%）**，本轮累计 +690，仍缺 1,329 项。
- LQ 第一轮 30/30 PASS、18 项目标均未命中。波形确认空缓冲组两种候选相差两拍；有驻留组需先确认初次 E 真正产生 PF。第二轮通过[独立审核](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/lq_phase2_independent_review.md)，并启动 [35 seed 校准](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/lq_phase2.Vkc5Ho)，继续核对真实仲裁与逐行证据。
- D6 新配置 `cov_dcache_release_queue_deep` 通过[独立审核](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d6_pilot_independent_review.md)，[三 seed 在途](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d6_pressure.FlaOhw)。每 seed 4,000 笔、使用真实 C/D 握手，暂不计入新增。
- L6 的 `StoreQueue.sv:53040/53044` 经独立源码比对，在当前合法流量下无构造路线：前者需相同请求 valid 同时为真和假，后者需已完成的普通 MMIO 响应留到 CBO 成为队首后才返回。二者仍留在现有分母；`53051` 的普通 MMIO 转 CBO 和 `VirtualLoadQueue.sv:9252` 的派发与 redirect 碰撞仍可继续构造。

### 状态更新：Replay、LQ/SQ 与 I11

| 项目 | 结果 |
|---|---|
| L1/L2 Replay | 真实槽位、掩码及环回已在专项波形中核实，补齐最后 11 项；Replay 目标剩 0。提交 `46d644c648`。 |
| L3 SQ/LQ | SQ 22/22 PASS，目标 26/26；LQ 第二轮 35/35 PASS，5 个波形确认 seed 对应的独立报告 18/18。178 项依赖向量，2 项在合法标量 ROB 顺序下不可达，均仍留在分母。 |
| I11 | 3/3 PASS（2 专项 + 1 默认对照），138/138：ICache 50、ICacheCtrl 44、InstrUncache 44。提交 `9940e5ee12`。 |

[合并报告](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/urg_replay_lq_i11.EoZxAh/cumulative/hierarchy.html:100)：**166,265 / 166,934（99.60%）**，较本轮起点增加 1,350 项，余 669。只加入真实 PASS，既有排除不变。

### S05：CAS.Q 的 STD1 配对

- [6 个真实 DUT seed](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/s05_casq_pair.70Hzjs/results/results.tsv) 全部通过，每 seed 8 个业务请求及 1 个 CHECK_STORE。默认对照不走 STD1；STA0 配对把逻辑片 1/3 送入 STD1，命中 `AtomicsUnit.sv:600/604`；STA1 配对把逻辑片 0/2 送入 STD1，命中 `608/612`。保留原有分片、数据、写回与内存效果检查，源码提交 `2b600ea262`。
- [实际 STD1 握手](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/urg_s05_paired.W1uCkS/std1_fire.tsv) 与 [逐行报告](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/urg_s05_paired.W1uCkS/line_results.tsv) 对应，目标 4/4。关闭 CAS 预填的对照未产生成功写效果，该对照未额外检查失败 CAS 后的内存。软件自测 seed 261212557 的 CSR 采样错误在改动前的二进制也复现，未纳入覆盖。
- [同口径累计报告](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/urg_s05_cumulative.pxWVqF/cumulative/hierarchy.html:100)：**166,269 / 166,934（99.60%）**，本轮累计 +1,354，剩 **665** 项。余项中现已确认 178 项依赖向量、4 项在指定的合法标量条件下不可达，仍留在该报告分母内。

### D5 真实 DUT 闭环（2026-12-14）

- 使用 `basicTest / memblock_dcache_probe_queue_line_vseq`、`cov_dcache_probe_queue_line` 和种子 261212531。16 个暖 Load 建立驻留，144 个 Store 产生替换，ReleaseAck 的自然积压使 ProbeQueue 高槽完成真实分配与释放。[实施计划](../../plan/test_framework/plan/do/memblock_dcache_probe_queue_line_plan_20261212.md) · [实现评审](../../plan/test_framework/review_doc/undo/memblock_dcache_probe_queue_line_implementation_review_20261214.md)
- 固定排除文件下，`ProbeEntry.sv` 的 96、98、100、104–107 和 144–147 行在 `entries_6` 和 `entries_7` 各新增 11 项。累计由 166,409 增至 **166,431 / 166,934（99.6987%）**，剩 503 项。[累计 URG](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d5_natural.t6AICN/cumulative/hierarchy.txt) · [新增项](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d5_natural.t6AICN/d5_exact_hits.tsv) · [剩余清单](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d5_natural.t6AICN/remaining_lines.csv)

### T5 与 H3 的长延迟预取试跑（2026-12-14）

- 使用既有 SMS 和 Stream 预取训练 cfg，每个 seed 768 个主表项，L2TLB 回包固定等待 64 拍。SMS 为 261214611/612，Stream 为 261214613/614。4/4 PASS，全部 `EXIT_CONFIRMED`，UVM error/fatal 为 0，`remote_unknown_jobs=0`。[冻结运行参数](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/t5_cfg.u4k01H/tasks.json) · [批次结果](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/t5_cfg.u4k01H/results/results.tsv)
- 固定排除口径下新增 21 项，T5 命中 18 项，H3 命中 3 项。累计 **166,452 / 166,934（99.7113%）**，剩 **482** 项。T5 剩预取筛选器 40 项、Load 筛选器 9 项。[累计 URG](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/t5_cfg.u4k01H/cumulative/hierarchy.txt) · [21 项差集](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/t5_cfg.u4k01H/t5_trial_exact_hits.csv) · [剩余逐项清单](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/t5_cfg.u4k01H/remaining_lines.csv)

### D3 等宽地址复用对照（2026-12-14）

首次地址复用试跑的 261214601–603 复现 W38 的 MAB 母请求 trigger 丢失。261214604 联停。三笔失败的逐拍证据已补入原缺陷章节。[W38 复现记录](../../buglist/rtl/v2/rtl_buglist_2026-W38_20260914.md)

对照使用同一 cfg 和种子，每个 seed 768 项，仅生成 LD/SD 并保持被复用地址的访问宽度。261214601、261214603、261214604 PASS。三个 VDB 的运行参数、启动及结束时间分别匹配对应 ACK/RC 与最终日志。261214602 完成 768 个主表项后持续等待 flushSb empty，控制器在仿真运行超过 1.4 ms 后发出 TERM，终态为 `ABORTED / EXIT_CONFIRMED`，`remote_unknown_jobs=0`。排空原因待波形定位。[等宽配置](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d3_aligned.e3jZYu/tasks.json) · [批次终态](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d3_aligned.e3jZYu/results/results.tsv) · [VDB 对应关系](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d3_aligned.e3jZYu/vdb_identity.tsv)

合并三个 PASS 后，累计仍为 **166,452 / 166,934（99.7113%）**，逐行清单与 T5 后一致。D3 仍缺 90 项。下一轮需让同物理行、同 alias 的真实 Store miss 紧跟入口流水中的 Load 或 Prefetch miss，随后核对 `merge_req` 及目标 MissEntry 的更新。延迟 Grant 只能延长已分配项的驻留时间。[同口径合并报告](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/urg_d3_cumulative.MyNMw7/cumulative/hierarchy.txt)

### L3 排除候选审核（2026-12-14）

将 180 项余量逐项对照基准 VDB 的覆盖块定义和 URG 排除模板，核对实例、块签名校验以及块内全部计数行。178 项映射到 90 个块，属于只在向量反馈有效时才能参与的仲裁路径或向量 ROB 字段。依据为 LQ 的输入 3/4 来自向量反馈，SQ 的输入 4/5 来自向量反馈，以及共享仲裁树对应分支的有效条件。另两项为 `StoreExceptionBuffer.sv:536/570`，映射到 Block 80/102。其入口要求已在 ROB 头部启动的标量 MMIO Store 到达异常入口时仍存在更老的驻留异常，按合法 ROB 退休次序列为不可达候选。两类候选仍在正式分母内。[逐项与覆盖块对应表](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/l3_exclusion_audit.ufuMae/block_audit.csv)

L3 候选排除单独使用相同的 PASS 并集复算。分子保持 166,452，分母由 166,934 降至 166,754。逐项差分只减少对应的 180 项。[候选 URG](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/l3_exclusion_audit.ufuMae/candidate_report/hierarchy.txt)

### T5 扩大地址窗口（2026-12-14）

SMS 与 Stream 专用训练各使用 2,048 笔、1 MiB 地址窗口，每拍最多入队 3 笔。两组分别运行 96 和 160 拍的固定 L2TLB 回包延迟。261214631–634 全部 PASS，`remote_unknown_jobs=0`。固定排除口径下新增 14 项，分别为 T5 Load 筛选器 9 项、H3 3 项和 D8 2 项。T5 剩预取筛选器 40 项，H3 剩 1 项，D8 剩 7 项。正式累计 **166,466 / 166,934（99.7196%）**，剩 **468** 项。[冻结配置](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/t5_wide_long.ZKRQAk/tasks.json) · [结果](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/t5_wide_long.ZKRQAk/results/results.tsv) · [累计 URG](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/t5_wide_long.ZKRQAk/cumulative/hierarchy.txt) · [新增差集](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/t5_wide_long.ZKRQAk/t5_wide_exact_hits.csv) · [余项](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/t5_wide_long.ZKRQAk/remaining_lines.csv)


### T5 高并发与长延迟压力补测（2026-12-14）

在相同 SMS/Stream 训练 cfg 下将每个 seed 扩至 4,096 个主表项，地址窗口保持 1 MiB、每拍最多入队 4 笔，L2TLB 固定长延迟分别为 256 和 512 拍。seed 261214641–644 全部 `PASS / EXIT_CONFIRMED`，RC=0、UVM error/fatal=0、`remote_unknown_jobs=0`，controller rc=0。按每个精确 PASS test 名单独合并 coverage 并复算后，只有 seed 261214642 和 261214644 命中 `RRArbiterInit_7.sv:514`，对应 H3 仲裁状态更新分支；另外两 seed 通过但未命中该行。四个 seed 合并仅新增 1 项，固定分母下正式累计为 **166,467 / 166,934（99.7202%）**，剩 **467** 项。T5 预取筛选器仍缺 40 项；本批次未新增 T5 line。[任务配置](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/t5_filter_pressure.uykHq8/tasks.json) · [批次结果](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/t5_filter_pressure.uykHq8/results/results.tsv) · [稳定摘要](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/t5_filter_pressure.uykHq8/results/summary.log) · [累计 URG](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/t5_filter_pressure_cumulative.s0pp3g/cumulative/hierarchy.txt) · [逐 seed 精确报告](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/t5_filter_pressure_cumulative.s0pp3g/per_seed)

### T3 合法 VS 叶子与 D4 双路零翻转（2026-12-15）

基准为 `b9b2b014e4aa6cfc8322e9b8ade947fb3a8c4627`，DUT 为 `015cc225bb165353b4deab0673ba0fbfe4643587`。T3 复用已编译版本，D4 使用指定工作树的冻结副本，副本开启 `MEMBLOCK_RM_DCACHECTRL_EN`。每批 controller 均以 0 退出，逐 seed 核对 PASS、EXIT_CONFIRMED、RC=0、UVM ERROR/FATAL=0、TEST_PASS、$finish 及批次 remote_unknown_jobs=0。合并以绝对 test 标识筛选，排除表沿用历史版本。URG 报出的实例不匹配位于测试台 top_tb，DUT 分母为 166,934，逐实例提取 issues=0。

| 场景 | 构造及实测 | 相对上一批增量 | 累计 |
|---|---|---|---|
| [T3 普通与长延迟](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/guest.json) | 261215311–314，VU Sv39/Sv39x4，S1 固定 RWUADV=1、X=0、PBMT0，S2 GPF 权重 30，默认延迟和 32 拍。每 seed 256 笔，主表实际含 8、7、6、3 笔 Store，其余为整数 Load。另有收尾检查。 | Load DTLB 4、Store DTLB 13 | 166,484 |
| [D4 Tag/Data](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/pilot.json) | 261215401、402，两路分别触发、关闭、消费。403 原 30 笔设备读写，404 普通缓存，405 外部 MMIO denied 对照通过。仅合并 401、402。 | CtrlUnit 175/177/184/186/188，两个 NewPipelineConnectPipe_27 各 32，BankedDataArray 1590，共 70 | 166,554 |
| [T3 并发](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/dual.json) | 261215321、322 各 256 笔 Store，323、324 以 Load 地址复用为主，各含 6、5 笔 Store，固定每拍最多 4 笔入队。 | Store DTLB 端口 1 的 TLBNonBlock_1.sv:1939 | 166,555 |

D4 从 VA 0xd7fde000 的 LD 预热 PA 0x80000000。VA 0x90000000 映射设备 PA 0x38022000。两段依次 SD DELAY=4、SD CTRL=0x17 或 0x1f、LD CTRL、SD CTRL=0、LD 暖行。每个专项通过 8 次设备比较，两个控制窗口各有一次 bank0 输入与一次关闭后输出，掩码全零。401 的波形上升沿时间依次为 1015.700、3140.700、3350.700、6650.700 ns。验证范围为零翻转流水及真实消费，非零 ECC 翻转仍需另证。[配置和对照](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/control.json) · [首轮结果](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/p1/results.tsv) · [对照结果](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/control/results.tsv) · [双路时序](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/d4_handshakes.tsv) · [波形事件](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/d4_wave_events.tsv) · [精确 test](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/d4.tests)

T3 原失败 261214624 归属 L2TLB 测试框架，固定权限为独立覆盖对照。首轮复核提出的 A=0 遗漏已在方案中修正，复审通过。原 seed 仍待修复复测。[W51 记录](../../buglist/rm/v2/rm_buglist_2026-W51_20261214.md) · [首批结果](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/guest/results.tsv) · [并发结果](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/dual/results.tsv)

累计 166,555 / 166,934（99.7730%），余 379。将已确认用于辅助分析的 261211209、210 单独加入后，379 个未命中键及计数与正式集合完全一致，辅助净增 0。[正式 URG](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/report_dual/hierarchy.txt) · [辅助 URG](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/aux_dual/hierarchy.txt) · [相对 467 项基准的 88 项新增](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/dual_hits.csv) · [逐项余表](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/dual_remaining.csv) · [合并命令](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/dual.merge.sh)

### 2026-12-15 定向补测与失败复核

下表按冻结数据库的合并顺序统计。每项计数以实例、源码文件和行号定位。仿真均以 basicTest 从真实 MemBlock 接口驱动，命令使用 --coverage --monitor --record。每批的 config.txt、results.tsv 和 status 目录分别保留配置、终态和最终日志。

| 目标 | 构造和结果 | 正式增量 | 累计命中 |
|---|---|---:|---:|
| D3 合并时序校准 | 261215502–511，10/10 PASS。288、290 拍提交 flushSb，Store 先到。 | 0 | 166555 |
| S06 跨页异常 | [801–804](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/s06page.json)，每例 16 笔跨页 LD，S1 PF 权重 40，TLB 一拍。4/4 PASS，LoadMisalignBuffer.sv 1021。 | 1 | 166556 |
| T5、I01 预取口 | 261215603、601、602，3/3 PASS，PTWFilterEntry_1 的 40 项及 MemBlock.sv 7151、7162、7175、7183。 | 44 | 166600 |
| D3 入口合并 | 261216001–054，54/54 PASS，9 个 MissEntry 各 10 项。 | 90 | 166690 |
| D8 首轮 | [701–703](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/d8train.json)，默认权限含预期页故障，3/3 PASS。 | 0 | 166690 |
| S08 首地址异常 | [821](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/s08io.json)，PBMT 2，首地址 Store AF 比较通过。 | 0 | 166690 |
| D8 合法翻译 | [711–713](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/d8legal.json)，3/3 PASS，PrefetcherMonitor.sv 122、123。 | 2 | 166692 |
| L6、S08 对照 | [831–834](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/l6cbo.json) 的 CBO.CLEAN 与 [822](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/s08mix.json)、[824](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/s08mix4.json) 的跨页 SD 均通过。 | 0 | 166692 |
| D8 软件预取、长流 | [731、732](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/swpf.json) 和 [721](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/d8long.json)，3/3 PASS。 | 0 | 166692 |

#### D3 同物理行的 Load 分配和 Store 合并

memblock_dcache_store_merge_line_vseq 使用 cov_dcache_probe_queue_line。以 0x80000000 为基址，先 LD 暖翻译，再以延迟 100 的 SD 写 +0x40，延迟 188 的 N 笔独立 LD 从 +0x100 起跨行占槽，延迟 220 的 LD 读 +0x60，末笔延迟 480 的 LD 检查 +0x40。GrantData 在公共入队前增加 64 拍。261215501 在 220 拍发起的冲刷早于 Store 退休，终态冲刷排在首个请求之后，触发 20000 拍看门狗。独立复核归入试验时序，之后固定 L2 额外随机延迟为零、TLB 一拍，校准后向后扫相位。[首轮](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/d3pilot.json) · [复核](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/d3_review.md) · [校准](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/d3cal.json) · [九槽对照](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/d3test.json)

每个槽从 291 扫到 296。下列 9 例相对于波形中 flush 的第 4 拍为 Load 分配、第 5 拍为 Store 合并，来源 0→1，物理块 0x80000040、alias 一致。九份日志均核对两次 flushSb 完成，末笔 LD 比较为 0xd3102718aa555aa5。URG 命中 MissEntry.sv 478、479、689–696。[全部配置](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/scanA.json) · [逐拍表](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/scanA_events.tsv) · [最终日志和状态](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/d3p4/results.tsv) · [覆盖报告](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/report_scanA/hierarchy.txt)

| 槽 | 3 | 6 | 7 | 9 | 10 | 11 | 12 | 13 | 14 |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| 相位 | 291 | 292 | 293 | 293 | 294 | 294 | 294 | 295 | 295 |
| seed 前缀 261216 | 001 | 008 | 015 | 021 | 028 | 034 | 040 | 047 | 053 |

#### T5、I01 顶层 L2 翻译查询

memblock_l2_query_line_vseq 复用 cov_dcache_probe_queue_line，静态 Sv39/U、noS2，延迟 640 拍的 LD 保持服务。镜像屏障后 48 拍通过 top_tb.io_l2_tlb_req_req_* 的独立 TB 输入寄存器送出四个读预取，VA 为 0x80008040 + 0x9000 × i，cmd=0、fromHwPrefetch=1。256 拍后重查。首次 601 连拍请求的填入 way 为 0、0、32、32，首地址复查仍 miss。独立复核定位为用例的驻留假设，改为间隔一空拍，保留命中断言。603 依次进入槽 7、6、5、4，way 为 0、32、16、40。32 和 64 拍延迟复测每例均完成四次 miss、四次 hit，命中时 PA=VA、PBMT=0、PF/GPF/AF=0。[首轮日志](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/t5p1/status/seed_261215601.final.log) · [原替换](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/plru261215601.txt) · [603](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/queryfix.json) · [修订后波形](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/t5261215603.tsv) · [替换结果](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/plru261215603.txt) · [原 seed 及对照](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/querycheck.json) · [复测](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/t5p3/results.tsv)

#### S06、S08、S09 跨页与冲刷

S06 的 1021 行是有效子响应带异常或非缓存属性时清空待发位图。原 261212621 年轻请求在 ROB 头之前被阻止入缓冲区。S09 原 261212601 的队首 STA 未重发见 W51，调度原因仍待定位。[S06 结果](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/s06page/results.tsv) · [原场景复核](memblock_s06_s09_line_closure_failure_analysis_20261214.md) · [W51](../../buglist/rm/v2/rm_buglist_2026-W51_20261214.md)

跨页 SD 缩至单笔，261215811 及原 seed 波形重跑均报 INT_WB_STA0_TRIGGER_PROVENANCE。812 的 rc=125，813–818 联停未运行。PBMTE 打开后，821、822、824 在第一地址已报预期 Store AF。823、825 在第二子页的有效响应上 hasException=1，母请求 trigger 为 0，子响应为 0xf。写回时断点、PF、MMIO、NC 位均为 0，独立复核与 W38 同因。826 联停。完整日志的 811、823 仅用于辅助覆盖，825 的 rc=125 仅保留诊断。对应 StoreMisalignBuffer.sv 800、1175–1178 的异常处理与 804 的重放分支共 6 项。[初始配置](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/s08one.json) · [原始终态](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/s08one/results.tsv) · [波形重跑](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/s08wave/results.tsv) · [混合组](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/s08p4/results.tsv) · [W38 逐拍分析](../../buglist/rtl/v2/rtl_buglist_2026-W38_20260914.md) · [辅助名单](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/explained.tests)

#### D8 预取监测窗口

前两批每例 8192 笔，依次为 Stream 单发、Stream 每拍最多四笔、SMS 每拍最多四笔。固定合法 RWUADV 后，711、712 分别观察到 10、11 个 total=1000 的窗口，窗口末 late_miss 最大为 3、2。713 最终 total=143，bad=25。721 将 Stream 扩至 32768 笔，42 个窗口末 late_miss 最大值仍为 2。软件预取对照 731 固定 64 B 窗口、1600 笔 PREFETCH.R，首次 total=1000 时 late_hit=933，enable、confidence 下降，结束时两个退避计数仅 1751。732 扩至 512 KiB、4096 笔。[711](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/d8_711.txt) · [712](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/d8_712.txt) · [713](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/d8_713.txt) · [721](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/d8_721.txt) · [731](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/d8_731.txt) · [软件预取结果](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/swpf1/results.tsv) · [长流结果](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/d8p3/results.tsv)

定向用例 memblock_prefetch_window_line_vseq 继承 D3 的 GrantData 延迟。前 2400 笔交替对冷行 LD、PREFETCH.R，随后一笔 LD 加 1599 笔同址预取，末笔 LD 延迟 210000 拍。741 在 53205.1 ns 达到 1000 次迟到命中。553210.1 ns、1053210.1 ns 两计数分别到 100000、200000，下一拍各自清零并恢复使能和置信度。末笔 LD 比较通过，新增 PrefetcherMonitor.sv 130、134。窗口末 late_miss 峰值 55。[配置](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/window.json) · [波形](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/d8_741.txt) · [结果](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/window1/results.tsv)

S06 的 memblock_load_split_redirect_vseq 通过公共后端提交单笔队首跨行 LD 的自身冲刷。841 在 655.9 ns 触发 flush，660.9 ns 状态和待发位图清零，745.9 ns 再次入队，1613.9 ns 数据比较通过。新增 LoadMisalignBuffer.sv 1014、1015，S06 全部命中。至此累计 166696 / 166934。[配置](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/split.json) · [波形](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/split_841.txt) · [结果](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/split1/results.tsv) · [正式报告](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/report_split/hierarchy.txt)

742 将 PC 步长改为 4、Load 发射限制为一路，每窗口末 late_miss 分别为 85、31、18、48、0。最后一笔 LD 于 1107623.9 ns 比较通过，覆盖增量 0。[配置](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/windowB.json) · [波形](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/d8_742.txt) · [日志](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/window2/status/seed_261215742.final.log)

743 使用 memblock_prefetch_late_line_vseq，在四个页内按反转的六位行号依次访问 256 个冷行。每组一笔 LD 后发七笔同址 PREFETCH.R，预取延迟 5 拍，复用 D3 的 GrantData 延迟。13050.5 ns 和 25465.5 ns 两个窗口达到 1000 次预取时，late_miss 分别为 644 和 294，均大于 199。仿真通过，URG 新增 PrefetcherMonitor.sv 102、103，D8 全部命中。[冻结配置](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/late.json) · [计数波形](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/d8_743.txt) · [最终日志](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/late1/status/seed_261215743.final.log) · [精确名单](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/late.tests)

#### S03 和 D9 同组替换

两例复用 cov_dcache_probe_queue_line，在 0x80000000 起按 0x4000 间隔选八个页。先读偏移 0x40，再读偏移 0，后者按 32 拍错开填充四路。两例的末笔 LD 都通过 RM 数据比较。[公共主表](../../../mem_ut/ver/ut/memblock/seq/base_seq/memblock_atomic_replacement_line_main_sequence.sv) · [用例入口](../../../mem_ut/ver/ut/memblock/seq/virtual_sequence/memblock_atomic_replacement_line_vseq.sv) · [合并名单](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/repl.tests)

S03 运行 261215851，沿用 D6 对端的 512 拍 ReleaseAck 延迟。1935.2 ns 首行写回握手，2540.2 至 4540.2 ns 发生 101 次有效 miss/replay。4535.2 ns WBQ 阻挡时 MSHR ready 为 1，4540.2 ns 收到重试，4545.2 ns 状态从 5 回到 4 并重发。4625.2 ns 收到正常响应。原值 0xd8dfea71e6e3fb49 加 0x1234 后，UID 17 读回 0xd8dfea71e6e40d7d。严格 PASS，URG 命中 AtomicsUnit.sv 439、440。[配置](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/repl_atomic.json) · [波形摘录](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/repl851.txt) · [日志](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/replA/status/seed_261215851.final.log)

D9 运行 261215852，使用正常 L2 对端。1900.1 ns LR.D 建立预留，计数为 63。2070.1 ns 写回地址和锁定地址均为 0x80000000，握手时计数为 29。2075.1 ns 失效信号置位，2080.1 ns 计数清零。2245.1 ns SC.D 返回 1，UID 21 读回原值 0xd8dfea71e6e3fb49。严格 PASS，URG 命中 MainPipe.sv 1504。[配置](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/repl_lr.json) · [波形摘录](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/repl852.txt) · [日志](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/replB/status/seed_261215852.final.log)

## 2026-12-15 本轮 Line 结算

在原 467 项缺口的基线上追加 117 个精确 PASS test，累计命中 **166,708 / 166,934（99.8646%）**，余 226 项。合入已解释 FAIL 后命中 **166,714 / 166,934（99.8682%）**，余 220 项。差异为 W38 的 S08 五项和 S09 一项。两套报告使用同一批准排除表，解析 issues=0。这 117 个 test 包含补入名单的 261215862、874、881 至 886 和 891，历史基线已含 D5。[正式 URG](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/report_t2real/hierarchy.txt) · [正式差分](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/delta_t2real.log) · [辅助 URG](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/aux_t2real/hierarchy.txt) · [辅助差分](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/aux_delta_t2real.log) · [精确 PASS 名单](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/pass_tests_t2real.txt)

GPA 顺序 LD 定向运行 261215861 使用合法 VU Sv39/Sv39x4、G 阶段 GPF 权重 100 和 32 拍 L2TLB 响应。有效 GPA owner 建立后收到补取回复，正常 GPF 异常 redirect 清除 owner 与 VPN。该波形证实四项 T3 增量来自有效请求、清除和 GVPN 保存/填充分支。861 中曾尝试提交一次自身冲刷，但被取消次数增长，最终 accepted=0，因此不把命中归因于这次自提交冲刷。移除未获接受的冲刷逻辑后，顺序 LD 用例 261215863 严格 PASS，波形确认端口 3 的真实请求 cmd=0、fromHwPrefetch=1。其四项增量与 861 重叠，未再增加覆盖。T3 从 32 项降至 28 项，四项为 TLBNonBlock.sv:3710, 4146, 4147, 4148。[861 配置](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/gpa.json) · [861 波形](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/gpa861.txt) · [863 修订配置](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/natural.json) · [863 波形](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/natural863.txt) · [863 严格 PASS 日志](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/natural1/status/seed_261215863.final.log) · [用例源码](../../../mem_ut/ver/ut/memblock/seq/base_seq/memblock_gpa_redirect_main_sequence.sv)

原生 CSR 随机对照 261215862 首轮把物理地址范围误缩为 0x1000，在 CSR sequence 启动前触发配置检查 fatal，该失败 VDB 未合并。移除 PADDR_RANGE 覆盖、仅保留 MAIN_VADDR_RANGE=1000 后用原 seed 复跑严格 PASS，增量为 0。[修正配置](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/page_fix.json) · [修正运行日志](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/page_fix1/status/seed_261215862.final.log)

S03、D9 已分别通过同组替换原子请求重试和 LR 锁定期间同址写回验证，共命中三项，已从剩余表移除。[原子替换波形](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/repl851.txt) · [LR 替换波形](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/repl852.txt)

| 特性 | 正式余项 | 辅助余项 | 当前结论 |
|---|---:|---:|---|
| L3 | 180 | 180 | 已按实例、源码行和 Block 逐项对应。178 项依赖向量反馈，StoreExceptionBuffer.sv 536、570 要求到达 ROB 头的 MMIO Store 仍有更老的异常候选。详见[逐项审计](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/../l3_exclusion_audit.ufuMae/block_audit.csv)。 |
| T3 | 28 | 28 | Load 18、Store 4、预取 6。已观察到 Load 端口 3 优先清除，低优先级回填路径和预取 GPA 入口仍有约束，详见下文。 |
| T2 | 8 | 8 | 261215891 的 9 个不同 VPN 只产生一次大页回填，多命中计数增量为 0。 |
| L6 | 4 | 4 | StoreQueue 53040 的使能相互矛盾，53044 受普通 MMIO 响应先后次序约束。53051 仍需验证 s_wait 和提交重叠，VirtualLoadQueue 9252 仍需合法入队与寄存 redirect 同拍。 |
| I02 | 0 | 0 | 261215886 触发端口 0 replay，三位共用更新使能，独立 URG 差分确认 MemBlock.sv 7897 至 7899 全部命中。 |
| S08、S09 | 0 | 6 | 只在已解释 FAIL 辅助集合命中，W38 的 StoreUnit 至 MAB trigger 丢失阻止严格验收。 |

I02 定向试验 261215871 在修正 32 拍长延迟后严格 PASS。首轮 4 拍配置因长延迟小于中延迟而在启动前失败，没有合并。修正运行在 370.3 ns、375.3 ns 接收同 VPN 的 s2xlate=0、2 请求，L2TLB 记录两者均创建 PTW token；波形中 inner_tlbreplay_0/1/2 与寄存位始终为 0，因此未命中 I02。872、873 分别扩至 128、512 笔并将长延迟设为 256 拍，均严格 PASS，仍无目标 Line 增量。三例均保留为定向试探记录。[修正配置](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/replay3.json) · [运行日志](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/replay3/status/seed_261215871.final.log) · [PTW/replay 波形](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/replay871.txt) · [872 运行日志](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/replay4/status/seed_261215872.final.log) · [872 波形](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/replay872.txt) · [873 运行日志](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/replay5/status/seed_261215873.final.log) · [873 波形](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/replay873.txt) · [本次增量名单](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/pass_tests_replayfinal.txt)

261215881 至 886 每例 48 笔，L2TLB 长延迟依次为 5、7、9、15、19、21 拍，均严格 PASS。前五例在回包有效时三个 Load PTW 请求均无效。886 在 480.6 ns 收到 s2xlate=2 的回包，vector[0]=1，同时端口 0 对 VPN 0x80000 发出 s2xlate=0 请求。485.6 ns 锁存位 0 拉高，490.6 ns 清零。端口 1、2 保持零。对比 874 后的累计集合，仅加入 886 与加入全部六例的未覆盖键完全相同，均减少三项。[配置](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/early.json) · [结果](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/early1/results.tsv) · [波形](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/phase886.txt) · [886 独立增量合并命令](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/report_only886.cmd) · [差分](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/delta_only886.log)

261215874 使用 64 笔非阻塞 LD，严格 PASS。四个清除条件在波形中同时拉高 63 次，端口 3 有效请求始终为 cmd=0、fromHwPrefetch=1。与 108 个增量 test 的检查点比较，补入 862 和 874 后的未覆盖键仍为原 229 项。[配置](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/gpa_multi.json) · [结果](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/gpa_multi/results.tsv) · [波形](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/gpa874.txt) · [差分](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/delta_multi.log)

#### T2 大页回填与余项判定

261215891 前两次沿用 CSR 随机场景。首次在 0 ns 触发页级权重与主存范围模型互斥的检查，关闭主存范围模型后又在 200.8 ns 触发该场景的前置检查。两次均排除在合并名单之外。原 seed 改用 basicTest、memblock_dispatch_real_smoke_vseq 和 tc_dispatch_real_mmu_sv39_smoke，固定一级叶子、2 MiB 窗口、128 笔 LD、非阻塞发射和 32 拍延迟，controller 返回 0，严格 PASS。[首跑](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/t2large_run/results.tsv) · [第二次](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/t2fix_run/results.tsv) · [有效配置](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/t2real.json) · [复测结果](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/t2real_run/results.tsv)

Load DTLB 阵列端口 0 有效查询覆盖 108 个不同 VPN。按时钟上升沿前的稳定值统计，inner_dtlbRepeater 的 PTW 口 0 握手 9 次，涉及 9 个不同 VPN。该模块输入响应有效 9 拍，inner_ptw_resp_v 有效 1 拍，Load 阵列写入 1 次。730.8 ns 写使能置位，way 为 0，S1 level 为 1。与 116 项增量检查点相比，加入此 PASS 后两套报告各自的未覆盖键均与加入前完全一致。此试验只验证同一大页并发请求路径，T2 八项保留。[逐拍波形](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/t2return891.txt) · [阵列波形](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/t2ld891.txt) · [追加 test](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/t2real.tests) · [正式累计报告](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/report_t2real/hierarchy.txt) · [差分](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/delta_t2real.log)

T3 的 Load 端口 3 接收 L1 预取请求。TLBNonBlock.sv 第 1740 至 1750 行建立 GPA 请求时要求 fromHwPrefetch 为 0。第 847、1137、1439、1734 行的清除条件共用 owner、redirect、延迟清除、计数和多命中信号，命令低两位决定是否按取指处理。第 3709 至 3724 行优先选择高号端口。四个回复判定均依赖同一 need_gpa、返回阶段与等待 VPN，端口分支的赋值还需相应高号分支被跳过。874 的同步清除波形只支撑本次合法命令下的优先级，低优先级分支仍保留。预取端口 1 由顶层 io_l2_tlb_req_req_bits_fromHwPrefetch 输入决定，当前预取用例按实际来源驱动 1。

L6 的 StoreQueue.sv 第 53040 行要求 deqCanDoCbo 与 mmioDoReq 同时为真。第 11129、11130 行显示 mmioDoReq 依赖 io_uncache_req_valid_0，第 11795 行该 valid 又要求 deqCanDoCbo 为假。第 53044 行要求非 NC 的 Uncache 响应且 CMO 响应分支未选中。第 53051 行要求 mmioState 为 4 且 scommit_next_r 非零。VirtualLoadQueue 的入队直连顶层，redirect 经过寄存，公共 LSQ driver 在 dispatch_flush_in_progress 或 epoch 变化时驱动空闲。上述限制用于解释余项，所有统计沿用原排除表。

#### GPA 端口优先级复核

将 TLBNonBlock 和 TLBNonBlock_1 的组合 wire 递归展开，Load 的 _readResult_T_37、78、119、160 与 Store 的 _readResult_T_37、78 得到相同的回复条件。设 R 为该实例的匹配回复，C 为共享清除条件，A[i] 为各口新建请求条件。命令低两位均为已知非取指编码时，各口 C 相同。R 要求 need_gpa 为 1，A[i] 要求它为 0。因此出现回复时所有端口的跳过条件 C 或 A[i] 或非 R 都等于 C，最高号口处理回复或所有口同时跳过。低号口的 GVPN、叶子及假 PTE 保存分支均被遮蔽。

页级赋值另有优先级。首次枚举允许 Load 端口 3 新建请求，在 C=0、A[3]=1、A[1]=0 时可走到 4153 的判断。MemBlock.sv 24329、24339 接 L1 预取器，MutiLevelPrefetchFilter.sv 3966、3997 在有效选择时给出读命令和硬件预取标志。该标志使 A[3]=0。带入这一条件，枚举 need_gpa、C、回复其余条件和每个需求口的新建资格共 64 组 Load、32 组 Store，低优先级页级赋值都无法选中。该推导针对已知合法标量命令和当前预取来源。T3 的 18 个 Load、4 个 Store 余项按此记录，另外 6 个预取项单列，全部保留在 URG 分母。

逐行表按实例、源码文件和行号对齐 467 个基准键，严格 PASS 新增 241 项，仅辅助命中 6 项，两套报告均未命中 220 项。[逐行结算表](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/closure_lines_t2real.csv) · [测试用例清单](../../seq/memblock_line_closure_real_dut_testcases_20261211.csv)

### 2026-12-15 标量行覆盖排除与复算

按本轮约定，PASS 和 FAIL VDB 的真实命中均纳入分子，保留原有功能判定。W38 的 S08 五项和 S09 一项计入命中。[extern_cfg.mk](../../../mem_ut/ver/ut/memblock/cfg/extern_cfg.mk) 为 VCS cov_line、cov_txt 和 cov_txt_sum 加载 URG 清单。line_baseline.elfile 固化原范围，[line_unreachable.elfile](../../../mem_ut/ver/ut/memblock/cfg/vcs_mk/line_unreachable.elfile) 新增 26 个 Block，对应下列 30 项。依据限当前 V2 实例接线、合法标量命令和时序，RTL 变更后需复核签名和接线。

| 生成 RTL 和行号 | 项数 | 不可达依据 |
|---|---:|---|
| StoreExceptionBuffer.sv 536、570 | 2 | Block 80、102 要求到达 ROB 队首的普通 MMIO Store 仍有更老的有效异常。更老异常必须先处理，受冲刷的年轻 Store 无法继续该次队首响应。 |
| TLBNonBlock.sv 3712、3718、3722、3731、3741、3751、4151、4153、4154、4157、4165、4168、4175、4178、4184、4187、4193、4196 | 18 | 四口清除和匹配回复条件相同，新建与回复对 need_gpa 的要求互斥。最高号端口先处理或全部跳过。L1 硬件预取占用端口 3，封住该口新建条件。页级优先级枚举见上节。 |
| TLBNonBlock_1.sv 1948、2173、2181、2184 | 4 | Store 两口共享清除和回复，高号口遮蔽低号清零与保存分支。两实例的 isLeaf 与 isFakePte 成对共用 Block。 |
| TLBNonBlock_2.sv 1484、1486、1488、1720 | 4 | SMSPrefetcher.scala 976 与 BestOffsetPrefetch.scala 569 均标记硬件预取，L2Top.scala 351 将 isPrefetch 接给 fromHwPrefetch。564、767 要求该标志为零才能新建，复位后 need_gpa 保持零，两口 VPN 建立和计数递增均被阻断。同步清除时 1482 优先于 1486。multiHit 仍可触发 1482、1718，保留两行。 |
| StoreQueue.sv 53040 | 1 | 外层要求 deqCanDoCbo，内层 mmioDoReq 经 11129、11130 依赖 io_uncache_req_valid_0，而 11796 又要求 deqCanDoCbo 为零。 |
| StoreQueue.sv 53044 | 1 | CBO 等待响应时须收到非 NC 的普通 Uncache 响应且 CMO 响应未被选中。普通 MMIO 收到响应写回后才能让出队首，CBO 使用独立通道，串行协议下无法出现滞留响应。 |

两个异常缓冲区各 45 个 Block、89 项依赖向量反馈。[临时向量清单](../../../mem_ut/ver/ut/memblock/cfg/vcs_mk/line_vector.elfile) 控制这 178 项。[逐块审计](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/../l3_exclusion_audit.ufuMae/block_audit.csv)

在 eda01 加载项目工具后进入 memblock/sim，下面两条命令分别复算本轮定向前的 [标量报告](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/line_final.OqRHd7/scope/hierarchy.txt:10) 166714/166726 和 [恢复向量对照](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/line_final.OqRHd7/shared/hierarchy.txt:10) 166714/166904。恢复开关仅针对本轮 178 项。用 COV_ADD_MERGE 追加其他 VDB。

```bash
make cov_line line_vdb="$(xargs < /nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/line_final.OqRHd7/vdb.list)" line_report=urgScalar
make cov_line line_vdb="$(xargs < /nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/line_final.OqRHd7/vdb.list)" line_exclude_vector=0 line_report=urgShared
```

#### 最终闭环与向量恢复对照

2026-12-15 在原 PASS 和 FAIL 数据库集合上仅追加 [四个定向 test](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/line_final.OqRHd7/final.tests)，四个用例 UVM_ERROR、UVM_FATAL 均为 0，均完成覆盖率落盘。[最终 URG 报告](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/line_final.OqRHd7/final/hierarchy.txt:10) 中 top_tb.U_MEMBLOCK 的 Line 为 **166726/166726，100%**。恢复本轮临时向量排除后为 [166726/166904](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/line_final.OqRHd7/final_shared/hierarchy.txt:10)，两个异常缓冲区各余 89 项。合并日志中 39 条实例数据差异指向 top_tb，2 条实例缺失指向 top_tb.u_dcachectrl_monitor，均在 U_MEMBLOCK 统计树之外。[合并日志](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/line_final.OqRHd7/final.log)

2026-12-16 在 eda01 使用同一份 `line_scalar.list` 独立合并 54 个历史 PASS VDB 和四例定向合并库 `directed.vdb`，移除辅助库 `failed_only.vdb` 和 `explained.vdb`。严格 PASS 实测 **166720/166726（99.9964%）**，URG 显示 99.99%。[输入清单](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/line_final.OqRHd7/strict_pass.list) · [严格 PASS 报告](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/line_final.OqRHd7/strict_pass/hierarchy.txt:10) · [合并日志](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/line_final.OqRHd7/strict_pass.log)

按实例、源码文件、源码行核对，严格 PASS 的 6 项缺口与阶段逐行表的“仅辅助命中”完全一致，均在 `inner_storeMisalignBuffer` 的 `StoreMisalignBuffer.sv`。S08 的 800、1175–1178 行由 261215823 的第二子页异常触发，S09 的 804 行由 261215811 的子请求重放触发。两例均复现 W38 的母请求 trigger 丢失，功能判定为 FAIL。[缺口清单](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/line_final.OqRHd7/strict_pass_delta/baseline_filtered_uncovered.csv) · [辅助用例](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/explained.tests) · [W38 复现记录](../../buglist/rtl/v2/rtl_buglist_2026-W38_20260914.md:216)

三份报告逐行解析均为 `issues=0`。严格 PASS、合入已解释 FAIL、再恢复本轮向量项的缺口依次为 6、0、178。恢复的 178 项分别位于 LqExceptionBuffer 和 StoreExceptionBuffer，各 89 项。[严格 PASS 差分](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/line_final.OqRHd7/strict_pass_delta.log) · [合并差分](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/line_final.OqRHd7/final_delta.log) · [向量恢复差分](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/line_final.OqRHd7/final_shared_delta.log)

| 用例 | 施加条件与判定 | 增量 |
|---|---|---:|
| [261215913](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/line_final.OqRHd7/261215913.log) | 如上节，三组扇区同时验证 LD、SD、L2 预取。 | 8 |
| [261215916](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/line_final.OqRHd7/261215916.log) | 914、915 初版折返训练通过但未新增。915 的 SMS 口查询 A、B 后未重访 A。[波形](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/line_final.OqRHd7/261215915.txt) 中 Load 阵列虽有多命中，端口 3 仍缺。最终 [训练序列](../../../mem_ut/ver/ut/memblock/seq/virtual_sequence/memblock_dtlb_hwpf_training_vseq.sv) 对六个扇区先通过 LD 和 L2 预取分别预热 A、B，再从前一页递增并折返，命中 TLBFA_1.sv 17159 和 TLBFA_3.sv 10590。 | 2 |
| [261215917](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/line_final.OqRHd7/261215917.log) | [在途取消用例](../../../mem_ut/ver/ut/memblock/seq/virtual_sequence/memblock_lq_cancel_line_vseq.sv) 通过 redirect 和 lsqenq 两个 sequencer 依次驱动 ROB 0 冲刷与 ROB 1 的一笔标量 LD。MemBlock 寄存后的 redirect 与入队重叠，numLsElem=1，顶层 lqCancelCnt=1，命中 VirtualLoadQueue.sv 9252。[阶段报告](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/line_final.OqRHd7/warm917/hierarchy.txt:10) | 1 |
| [261215919](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/line_final.OqRHd7/261215919.log) | [918 对照](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/line_final.OqRHd7/261215918.log) 首笔 SD 走 Bare，PBMT 未生效。改用静态 Sv39、PBMT IO、非阻塞发射。首笔 SD 在 768.3 ns 写回，下一笔 CBO 在 783.3 ns 已接管队首，793.3 ns 时 mmioState=4、deqCanDoCbo=1、scommit_next_r=1 同时成立，命中 StoreQueue.sv 53051。[时序](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/line_final.OqRHd7/261215919.txt) | 1 |

以下命令与上节 913 共用同一编译目录，适用于已加载项目工具的 eda01。先执行上节 913，再依次运行下面三个用例。最后三条命令依次复算严格 PASS、合入已解释 FAIL 的标量结果和恢复本轮向量项的对照结果。后续重新仿真时可将 COV_ADD_MERGE 指向新生成的同版本 VDB。

```bash
make batch_run tc=basicTest ts=memblock_sector_training_vseq cfg=cov_dtlb_hwpf_sms_same_pc_index plus_file=../seq/plus_cfg mode=sector_final seed=261215916 pl=UVM_LOW wave=on ccov=on fcov=off plus_arg='+MEMBLOCK_MAIN_TRANS_NUM=2316 +MEMBLOCK_MAIN_VADDR_RANGE=40000 +MEMBLOCK_L2TLB_RESP_1C_WT=1 +MEMBLOCK_L2TLB_RESP_MID_WT=0 +MEMBLOCK_L2TLB_RESP_LONG_WT=0 +MEMBLOCK_ENQ_PER_CYCLE=4 +MEMBLOCK_L2_RSP_DELAY_ZERO_WT=1 +MEMBLOCK_L2_RSP_DELAY_SMALL_WT=0 +MEMBLOCK_L2_RSP_DELAY_MEDIUM_WT=0 +MEMBLOCK_L2_RSP_DELAY_LARGE_WT=0 +MEMBLOCK_L2TLB_S1_PTE_R_1_WT=100 +MEMBLOCK_L2TLB_S1_PTE_W_1_WT=100 +MEMBLOCK_L2TLB_S1_PTE_X_1_WT=0 +MEMBLOCK_L2TLB_S1_PTE_U_1_WT=100 +MEMBLOCK_L2TLB_S1_PTE_G_1_WT=0 +MEMBLOCK_L2TLB_S1_PTE_A_1_WT=100 +MEMBLOCK_L2TLB_S1_PTE_D_1_WT=100 +MEMBLOCK_L2TLB_S1_PTE_V_1_WT=100 +MEMBLOCK_L2TLB_S1_PTE_N_1_WT=0 +MEMBLOCK_PADDR_RANGE=40000'
make batch_run tc=basicTest ts=memblock_lq_cancel_line_vseq cfg=tc_dispatch_real_mmu_sv39_smoke plus_file=../seq/plus_cfg mode=sector_final seed=261215917 pl=UVM_LOW wave=on ccov=on fcov=off plus_arg='+MEMBLOCK_L2TLB_SEQ_EN=0'
make batch_run tc=basicTest ts=memblock_dispatch_real_cbo_directed_vseq cfg=tc_dispatch_real_cbo_clean plus_file=../seq/plus_cfg mode=sector_final seed=261215919 pl=UVM_LOW wave=on ccov=on fcov=off plus_arg='+MEMBLOCK_MMU_SV39_M_PBMTE_EN=1 +MEMBLOCK_L2TLB_S1_PBMT_0_WT=0 +MEMBLOCK_L2TLB_S1_PBMT_1_WT=0 +MEMBLOCK_L2TLB_S1_PBMT_2_WT=100 +MEMBLOCK_L2TLB_S1_PTE_N_1_WT=0 +MEMBLOCK_L2TLB_S1_PTE_X_1_WT=0 +MEMBLOCK_ENQ_PER_CYCLE=3 +MEMBLOCK_ENQ_PER_CYCLE_RAND_EN=0 +MEMBLOCK_DISPATCH_ISSUE_NONBLOCKING_EN=1 +MEMBLOCK_L2TLB_RESP_1C_WT=1 +MEMBLOCK_L2TLB_RESP_MID_WT=0 +MEMBLOCK_L2TLB_RESP_LONG_WT=0 +MEMBLOCK_CONTROL_WORKER_TOPOLOGY_MODE=0 +MEMBLOCK_MAIN_TRANS_NUM=6'
make cov_line line_vdb="$(xargs < /nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/line_final.OqRHd7/strict_pass.list)" line_report=urgStrictPass
make cov_line line_vdb="$(xargs < /nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/line_final.OqRHd7/vdb.list)" COV_ADD_MERGE=/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/line_final.OqRHd7/directed.vdb line_report=urgFinal
make cov_line line_vdb="$(xargs < /nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/line_final.OqRHd7/vdb.list)" COV_ADD_MERGE=/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/line_final.OqRHd7/directed.vdb line_exclude_vector=0 line_report=urgFinalShared
```

#### 扇区多命中定向

[主序列](../../../mem_ut/ver/ut/memblock/seq/base_seq/memblock_sector_line_main_sequence.sv) 使用 Sv39、4 KiB 页和固定权限，先接收 A 页，再把 B 页的有效位从 02 扩展到 03，保留请求选择位 02。TlbSectorEntry.wbhit 仅在有效位数为 1 时检查重复，查询 A 时两个 way 同时命中。公共 L2TLB 继续持有请求身份，专项只扩展回包。三个独立扇区分别由 LD、SD 和顶层 L2 查询驱动。

261215911 首跑存在 HDL 返回值比较位宽和 Store 终态排空问题，已停止。261215912 的 VCS 缓存损坏，重建缓存后，261215913 的三次合并返回均可见，UVM_ERROR 与 UVM_FATAL 均为零。[日志](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/line_final.OqRHd7/261215913.log) · [累计报告](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/line_final.OqRHd7/sector913/hierarchy.txt:10)

相对 166714/166726 新增 8 项，累计 166722/166726。TLBFA_1.sv 17138、17145、17152，TLBFA_2.sv 10586、10593，TLBFA_3.sv 10597，TLBNonBlock_2.sv 1482、1718。余 TLBFA_1.sv 17159、TLBFA_3.sv 10590、StoreQueue.sv 53051、VirtualLoadQueue.sv 9252。

```bash
make eda_run tc=basicTest ts=memblock_sector_line_vseq cfg=cov_dcache_probe_queue_line plus_file=../seq/plus_cfg mode=sector_final seed=261215913 pl=UVM_LOW wave=on ccov=on fcov=off MEMBLOCK_RTL_HOME=/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/RTL/XiangShan plus_arg='+MEMBLOCK_MAIN_TRANS_NUM=10 +MEMBLOCK_L2TLB_RESP_1C_WT=0 +MEMBLOCK_L2TLB_RESP_MID_WT=0 +MEMBLOCK_L2TLB_RESP_LONG_WT=1 +MEMBLOCK_L2TLB_RESP_LONG_LATENCY=32'
make cov_line line_vdb="$(xargs < /nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/line_final.OqRHd7/vdb.list)" COV_ADD_MERGE=/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/line_final.OqRHd7/sector913.vdb line_report=urgSector
```
