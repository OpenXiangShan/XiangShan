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
