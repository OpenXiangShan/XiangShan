# MemBlock V2 DCache 写回队列高槽 Line 补测（2026-12-12）

## 1. 术语与抽象功能

- WB entry：DCache 的写回队列槽，记录已经选中的替换行。当前共有 18 个槽，目标为槽 16、17。
- TileLink C ReleaseData / D ReleaseAck：MemBlock 发出脏行写回数据和来源编号，对端完整接收 C 事务后返 D 确认。Grant/GrantData 则响应请求新缓存行，属于另一类 D 事务。
- set / way：缓存地址组和组内存放行的位置。当前生成 RTL 的 set 使用 VA[13:6]，四路组相联。
- eligible cycle：对端保存的响应最早可发周期；队列 token、source 和容量属于原有协议记账。

## 2. 证据、目标与原配置

当前排除口径下槽 16/17 各剩 19 个 Line。生成 RTL 选最低编号可用槽，槽 16/17 的 C source 是 33/34（releaseIdBase=17）。先运行配置 `cov_dcache_release_queue_deep`，保持现有调度，三项种子 261212501–503。实测当前作业仍活跃、已有 3.3 ms 仿真心跳、无最终 PASS；该配置的 LARGE 档同时延后 Grant 和 ReleaseAck，不能由运行时长或请求量推断已生成尾槽。

合入验收需要三类证据：真实 C 完成、匹配 source 的 D ReleaseAck、相同排除口径的目标实例 Line 新增，且原自检通过。观察信号可以来自波形，不能直接驱动内部槽或指针。

## 3. 已审核的定向场景：固定组索引的脏行替换

新建专项 vseq，在 `basicTest` 中启用原 real dispatch 检查和现有顶层接口。沿用深度 cfg 的静态翻译、PMP/PMA、触发器和检查逻辑；命令行仅覆盖请求数为 144、共享 D 计时为 0、关闭周期 flushSb。正常主表完成后走一次真实 flushSb。

- **专项主表的抽象职责**：按顺序发出足够密集、确实造成组内不同 tag 的写入。建表按 `round=0..5`、`set=0..23` 的次序构造 `SD 0x80000000 + round*0x4000 + set*64`。先填四轮，再用第五和第六轮替换。组间轮转避开单组同周期冲突带来的发射串行。现有 1 MiB VA/PA 窗在同一 4 KiB 翻译语义下按 VPN 派生 PPN，各轮页面不重叠。主表按原顺序赋 ROB key，写入不同记号数据用于已有 Store 检查。
- **专项对端的方法抽象职责**：只调整接收到完整 C 后产生的 ReleaseAck 最早可发送周期。覆写已有 `enqueue_dcache_response()`：若记录 kind 是 ReleaseAck，将原 eligible cycle 增加固定有限的 512 个 responder service 周期；其它记录原样通过。调用父类原方法，由其保留容量和正常调度；对端收到 16 个共用响应记录时按协议关闭新的 A/C ready，已有预约的后续 C beat 仍能完成。不等待 18 笔 C 成交后才开始归还。
- **启动方法抽象职责**：专项在原真实 DCache sequencer 启动唯一的派生对端，其余 Sbuffer/redirect/CSR/LSQ 和结束流程照常运行。优先用默认委托原类型的单一启动入口，避免复制共用并行流程；与其他修改并发时只修改已确定归属的行。

## 4. 验收顺序

先跑一个有波形的专项 seed，核对生成脏行、旧 C 未返回对端应答、目标槽分配与真实 C/D source；通过后用两个不同 seed 对照，选择正常通过的 VDB 合并。若尾槽没达到，只读记录最大同期 WB 占用和 C 背压，区分队列分配、C 保留、D 归还阶段。若只有脏行相关路径命中，另审 clean victim 路线，不把未证明的目标判为不可达。

## 5. 执行中补充（IMPLEMENTATION_DELTA）

- 静态 Sv39 场景用 `MEMBLOCK_CONTROL_TOPOLOGY_DISABLED`。现有主表政策拒绝在此模式插入专用 `CHECK_STORE` 控制 marker。专项保留原真实 ROB 提交、共享 Store 检查及 responder 审核；全部事务到终态后通过常规请求队列发一次顶层 flushSb，再由父类判定排空。周期性 flushSb 禁用。
- 有限等待通过专项的 `all_transactions_terminal_done()` 检查：未结束的场景在 20000 个 dispatch service 周期后报错，便于区分验证失败与随机试点仍运行。响应时序仍由 DCache responder 的 service cycle 决定。
- 实现文件为 `memblock_dcache_release_queue_line_main_sequence.sv`、`memblock_dcache_release_queue_line_vseq.sv`，在 `basicTest` 登记静态 CSR/L2TLB 的唯一启动所有者；`memblock_dispatch_real_smoke_vseq::start_dcache_responder()` 默认保持现有对端类型。
- 首次定向运行：`basicTest / memblock_dcache_release_queue_line_vseq`，cfg 为 `cov_dcache_release_queue_deep`，seed 261212511，VCS Line 及 FSDB 开启。运行时覆盖四个已有参数：`MEMBLOCK_MAIN_TRANS_NUM=144`、`MEMBLOCK_L2_RSP_DELAY_ZERO_WT=100`、`MEMBLOCK_L2_RSP_DELAY_LARGE_WT=0`、`MEMBLOCK_FLUSHSB_SEQ_EN=0`。

## 6. 实测结论

- eda01 VCS 编译通过，真实 RTL 为 `015cc225bb`。目标场景 261212511–513 共 3/3 PASS，零 UVM ERROR/FATAL。默认 `virtual_base_sequence / default`、原 `memblock_dispatch_real_smoke_vseq / tc_dispatch_real_smoke` 均通过，分别为 261212515、261212514，各 64 项。
- 261212511 实际采到 144 笔 A AcquireBlock，24 组各 6 个物理 tag。WB 的峰值为 18/18，顶层已经完成 C 且还未收到 D 的峰值为 16。48 条脏行各包含两拍 ReleaseData，随后收到 48 个匹配的 ReleaseAck；结束时无残留。
- 波形中 source 34 第一次 C 最后拍在 3380.6 ns、对应 D 在 5955.6 ns；source 33 分别在 5540.6 ns、8115.6 ns；二者实测间距均为 2575 ns（515 个 5 ns 周期）。两个 source 各完成两次。原有 flushSb 在 8688.1 ns 观察到完成，DCache responder 自然退出后用例 PASS。
- 同一标量排除文件下，槽 16/17 各新增 19 条 Line、由 29/48 变为 48/48，合计 38/38。此轮不扩大对端容量，也不额外引入 clean victim 场景。
- 证据：`$HOME/.tmp/atomic_sta1_coverage/d6_target.nNHebE/{pilot,retest,smoke,base,261212511_wave.tsv}`；同排除范围的 PASS-only 数据库与报告为 `$HOME/.tmp/atomic_sta1_coverage/urg_d6_target.fnTQp8/{pass_0.vdb,cumulative,delta}`。4,000 项的 cfg-only 诊断批与定向验收独立，没有计入本次新增。
