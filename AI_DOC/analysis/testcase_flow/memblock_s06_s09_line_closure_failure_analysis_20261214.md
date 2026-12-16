# MemBlock S06、S09 未覆盖场景失败分析

> 2026-12-15 补测更新：S09 原超时已定位到测试框架未重发队首 STA；对照运行未正常收尾，不记 PASS。S06 已修正首次发射时间，详见时序复核。详见[W51 责任记录](/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/.codex_atomic_sta1_20261211/AI_DOC/buglist/rm/v2/rm_buglist_2026-W51_20261214.md)。下文保留 12 月 14 日初筛结论。

**状态**：`PAUSED_ANALYSIS`（覆盖闭环继续推进；本记录不作为确认 Buglist）  
**版本/分支**：V2 / `codex/atomic-sta1-20261211`  
**DUT 版本**：`015cc225bb165353b4deab0673ba0fbfe4643587`  
**记录日期**：2026-12-14

## 12 月 14 日初筛目的和判定边界

本记录汇总 S06 split Load flush 与 S09 split Store replay 的仿真证据，区分“测试通过”和“目标 RTL 行命中”。两项目前均未形成目标 Line 覆盖闭环。S06 波形已证明当前场景未产生需要的 redirect/flush 条件；S09 因 UVM phase timeout 退出，虽日志存在大量重放活动，但尚未证明重放由 RTL 还是测试环境状态造成。按 Buglist 规则，责任未明时只保留分析记录，不登记成确认 RTL/RM/测试框架缺陷。

## S06：年轻跨行 Load 未被较老异常 redirect 冲刷

### 运行身份

- testcase：`basicTest`
- VSEQ：`memblock_load_misalign_flush_line_vseq`
- cfg：`/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/.codex_split_misalign_flush_frozen_20261212/mem_ut/ver/ut/memblock/seq/plus_cfg/cov_load_misalign_fault_flush.cfg`
- seed：`261212621`
- 专项波形运行目录：`/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/.codex_split_misalign_flush_frozen_20261212/mem_ut/ver/ut/memblock/sim/s06_flush_wave_20261214/`
- FSDB：`/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/.codex_split_misalign_flush_frozen_20261212/mem_ut/ver/ut/memblock/sim/s06_flush_wave_20261214/wave/tc=basicTest_ts=memblock_load_misalign_flush_line_vseq_cfg=cov_load_misalign_fault_flush_seed=261212621_rtl_eda_reg_20261214_103107_4091418_25855.fsdb`
- 日志：`/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/.codex_split_misalign_flush_frozen_20261212/mem_ut/ver/ut/memblock/sim/s06_flush_wave_20261214/log/tc=basicTest_ts=memblock_load_misalign_flush_line_vseq_cfg=cov_load_misalign_fault_flush_seed=261212621_rtl_eda_reg_20261214_103107_4091418_25855.log`
- 仿真结果：PASS，`remote_unknown_jobs=0`。相同 seed 的 70/90 拍调整运行也 PASS，但目标行仍未命中；这些 PASS 不能记为覆盖。

### 已证实的请求流程

1. 老请求 UID0、ROB 0/0 在 1010.5 ns 从 LoadUnit0 发射，地址 `0x0000400080004000`。
2. 1028.0 ns 后端 Load 写回报告异常 `exception_vec=0x2000`；1048.5 ns RM 按预期将其作为 Load fault 比较并通过。1053.0 ns UID0 fault terminal 完成，1058.5 ns 异常地址检查通过。因此老请求的异常本身是本场景预期事件，不是仿真失败。
3. UID1、ROB 0/1 访问 0x8000207c，555.5 ns 首次发射。605.5 ns 虽然 `toMisalignBufferValid=1`，但 `robDeqIdx=0`，`s3_misalign_can_go=0`，没有进入跨界缓冲区。
4. 1040.5–1045.5 ns 顶层 redirect 有效时，缓冲区仍空。1085.5 ns ROB 头移至 1。1120.5 ns 为 UID1 重发，1130.5 ns 入队信号有效，1135.5 ns `req_valid=1`，1583.5 ns 数据比较通过。

### 时序复核

`LoadUnit.scala:1599,1621–1622,1647` 在 s2_fire 时寄存 `!isAfter(s2_out.uop.robIdx, io.robDeqIdx)`，并据此决定 s3 入队和拒绝重试，对应 `LoadUnit.sv:3148,4656`。只调整老请求的延迟无法让位于 ROB 头之后的年轻标量 Load 提前驻留。对同 ROB 的自身冲刷，`LoadMisalignBuffer.sv:875–879` 还允许 `io_redirect_bits_level=1` 时匹配当前请求，需单独核验 1014、1015 两行。[ROB 与入队](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/s06_rob.txt) · [缓冲区状态](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/s06_first_issue.txt)

## S09：跨页 Store 第二子请求重放未收敛

### 运行身份

- testcase：`basicTest`
- VSEQ：`memblock_dispatch_real_smoke_vseq`
- cfg：`/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/s09_s06_pilot.wOPDXF/s09/frozen_plus_cfg/cov_store_misalign_second_page_replay.cfg`
- 首错 seed：`261212601`；seed `261212602`、`261212603` 因首错联停为 ABORTED，不计覆盖。
- mode：`split_misalign_line_20261212`
- 结果：1 FAIL、2 ABORTED，`remote_unknown_jobs=0`；100,000,000 ns 触发 UVM_FATAL `[PH_TIMEOUT]`。
- 首错 trigger：`/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/s09_s06_pilot.wOPDXF/s09/monitor/261212601.trigger`
- 最终日志：`/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/s09_s06_pilot.wOPDXF/s09/status/seed_261212601.final.log`
- launcher 原始日志：`/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/s09_s06_pilot.wOPDXF/s09/launcher/seed_261212601.log`
- 配置和参数：同结果目录的 `config.txt`、`effective_plusargs.txt`、`frozen_plus_cfg/cov_store_misalign_second_page_replay.cfg`。

### 观察到的失败现象

日志结束于 UVM phase timeout，不是 DUT mismatch：`UVM_ERROR=0`，`UVM_FATAL=1`，唯一 fatal 为 `[PH_TIMEOUT]`。日志统计约有 9,523,727 条 `lintsissue_agent_agent_driver` 记录、9,523,696 条 `STA_LATE_TOMBSTONE` 和 9,523,732 条 `WB_STATUS`。末尾 UID7、UID8、UID10 的 STA 持续重复发射并合并 tombstone/replay 记录，直到 100,000,000 ns 超时。此前多个 Store 比较记录通过，但这不证明目标 need-replay 状态正确完成，也不构成目标行覆盖。

### 责任分类与补证要求

现有证据说明场景没有收敛，并有极高频率的 STA replay/tombstone 活动；它没有证明 RTL 对某一具体 split Store 请求给出了错误状态，也没有证明 sequence、RM 或 responder 丢失了应有事件。当前责任类别保持**未决**，不能写成新 RTL bug 或环境 bug。

下一步应保留原始大日志和结果目录，使用日志中的首批 Store/重放事务，关联 UID、ROB、StoreUnit0 子请求地址与第二 VPN、L2TLB token 接受/完成、`need_rep`、StoreMisalignBuffer 状态和 `curPtr/unSentStores`，找出第一次重复重放开始时的状态。如果无法从完整日志抽取首个循环起点，应对原 seed 做一次受控 debug 复现并缩短诊断输出，波形需观察上述信号；不得用换 seed 或延长 timeout 将失败规避掉。需要证明回填后同一子请求有机会成功、框架没有反复重发旧/无效动态实例，才能完成责任分类及确认目标状态。

## 当前覆盖与任务状态

- S06：PASS 但无目标 flush 条件；目标 Line 未覆盖，场景构造待修正。
- S09：FAIL/ABORTED；不计入覆盖，责任未决；失败原始日志和结果必须保留。
- 两项均不得并入累计 URG PASS 并集。覆盖任务可继续处理其他已审方案/场景，不因 S09 调查而停摆。
- 独立责任审查：S06 reviewer 复核波形后要求修订 redirect 时序描述，结论为未撞上目标条件、无 RTL 缺陷证据；S09 reviewer 结论为证据不足，指出需按原 seed 观察 split 子请求 `req.fire`、响应 `need_rep`、`curPtr/unSentStores` 与 L2TLB token 的关联。两项均不满足正式 Buglist 登记的责任分类门槛；S09 必须保留 `PAUSED_ANALYSIS`，S06 需修正激励后再验覆盖。分析记录未被提升为确认缺陷。

## 2026-12-15 定向复测结论

S06 已闭环。261215801–804 命中 LoadMisalignBuffer.sv 1021。261215841 用单笔跨行 LD，在缓冲区驻留时通过公共后端提交同 ROB 的 flushItself。635.9 ns 请求有效，650.9 ns 顶层 redirect 有效，655.9 ns 缓冲区收到 level=1、ROB=0 并拉高 flush，660.9 ns req_valid、bufferState、unSentLoads 全部清零。745.9 ns 再次驻留，1613.9 ns 比较数据 0xf3c55fccc0bcc8d4 通过。PASS 逐行差集新增 1014、1015。[配置](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/split.json) · [波形](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/split_841.txt) · [最终日志](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/split1/status/seed_261215841.final.log) · [累计差集](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/split_hits.csv)

S09 原 24 笔超时按 W51 记录跟踪。单笔重放遇到 W38 已知 RTL 问题，804 仅获辅助命中，正式 PASS 仍缺该项。[W51](../../buglist/rm/v2/rm_buglist_2026-W51_20261214.md) · [W38](../../buglist/rtl/v2/rtl_buglist_2026-W38_20260914.md)
