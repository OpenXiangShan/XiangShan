# DCache 写回队列高槽 Line 补测配置评审（2026-12-12）

## 1. 术语与抽象功能说明

- WB queue：DCache 的写回队列，接收被替换行及探测应答，辅助保留数据和响应状态。
- TileLink C / D：C 向外发送 `Release` 或 `ReleaseData`；D 以相同 source 返回 `ReleaseAck`，供对应 WB entry 退出等待。这里只讨论自愿写回。
- response record：当前验证环境中保存一个待发送 D 响应及其占用的记录，Grant/ReleaseAck 共用其容量。
- Line：本任务以已排除范围内的行覆盖缺口为目标，D6 的未命中项落在 DCache WB entry 16、17。

## 2. 独立评审结论

同意先运行配置专项 `basicTest / memblock_dispatch_real_smoke_vseq / cov_dcache_release_queue_deep`。该方案通过现有对端制造可重复的容量压力，功能检查和顶层接口仍正常使用；命中尾槽的结论需等待实际证据。新配置复用 `cov_dcache_release_queue_pressure` 场景，将负载设置为 4,000 笔自然对齐 SD，VA/PA 窗口各 1 MiB，不启用随机地址复用，使用既有大延迟权重，并将周期 flushSb 的等待上限设为 20,000。它仍使用既有的 trigger、XZ、RM 和完成检查。

## 3. 源码因果关系

1. `DCacheWrapper.scala` 的 `releaseIdBase = cfg.nMissEntries + 1`，当前 `nMissEntries=16`、`nReleaseEntries=18`。`WritebackQueue` 从最低编号可用 entry 接收，entry 的 ID 是 `releaseIdBase + i`，所以 entry16/17 的 source 分别为 33/34。实际 C 成交后进入等待 ReleaseAck，匹配的 D 应答完成才回到空闲。
2. `dcache_mem__access_base_sequence::has_dcache_response_capacity()` 的抽象职责是判断对端能否接收一笔需要回复的新请求。它委托计数方法累加排队记录、活动 D、收集中的 ReleaseData 保留及其它有效保留，并检查小于编译上限 16。`can_accept_dcache_release_c_request()` 在新 Release/Data 上消费这个容量判断；已预留记录的后续 C beat 继续收完。
3. 该上限限制真实 C 首拍成交，而 DUT 可以先在本地分配 WB entry，之后才等待 C ready。因而前面的 WB 项还未完成时，尾部项可以先在 `C.valid && !C.ready` 背压窗口中活跃，硬件上可达。另一方面，这个容量也限制新 A；LARGE 档同时将 Grant 和 ReleaseAck 的等待放大到 101–1000 个 responder service 周期，可能压低新脏行产生速度。增加数量或提高延迟都不能保证两尾槽必然同时活跃。

## 4. 验收

逐 seed 先确认正常结束、UVM ERROR/FATAL 为零。采集 C 端真实握手的 opcode、source 和地址，确认合法 Release/ReleaseData 的 source=33/34；用对应 source 的 D ReleaseAck 验证归还，不以高水位或等待日志替代。再用同排除范围的 URG 查看两个 entry 的逐行新增。若仍无尾槽真实成交，记录这轮未达目标；下一步优先考虑按地址定向制造同 set 的 dirty victim，必要时再评审 ReleaseAck 相对 Grant 的独立延迟控制。评审阶段未把 cfg 的结构可达性计为覆盖命中。
