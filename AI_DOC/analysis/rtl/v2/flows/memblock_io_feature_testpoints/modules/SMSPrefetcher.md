# SMSPrefetcher 一级模块 IO 特性分析

版本：V2；分支：`mem_ut_uvm_v2`；核验日期：2026-11-29。

从实际读访问学习空间访问模式，为候选地址进行翻译并发布 L2 预取地址。

## 来源与真实边界

- Scala 主要依据：`src/main/scala/xiangshan/mem/prefetch/SMSPrefetcher.scala:1219`。
- 生成 Verilog 准则：`build/rtl/SMSPrefetcher.sv:58`。SHA-256：`0c8753a1e8acfd5df8e0946db4cea9b0a18c5c38248ee2423c594b4da6d3a3d4`。
- MemBlock 真实一级实例：`MemBlock.inner_prefetcherOpt`（`build/rtl/MemBlock.sv:19680`）。
- 不展开模块内部二级实例。端口方向和位宽以文末完整清单为准。

## 采样、术语与合法边界

所有正式条件只使用本模块本拍 IO，统一在模块 clock 上升沿读取更新前值；每条 active condition 已包含 `!reset`。未知值不作为命中。接收事件使用真实 valid 与 ready；没有 ready 的通道只用 valid。每条条件命中只说明所命名事件发生，不能代替数据、顺序、异常优先级正确性检查。

预取是提前请求可能使用的缓存行；训练事件提供访问地址/PC/缓存属性，不能仅靠当前训练端口证明历史模式已学习成功。PBMT=0 采用 PMA、1 非缓存主存、2 IO，见 `src/main/scala/xiangshan/cache/mmu/MMUBundle.scala:435-445`。预取来源定义见 `src/main/scala/xiangshan/mem/prefetch/L1PrefetchInterface.scala:30-40` 与 `utility/src/main/scala/utility/TLUtils/BusKeyField.scala:24-38`。

合法性限定：不把保留编码和当前被常量裁剪的输出计入正向覆盖目标。本表分别覆盖可合法出现的分类值，不要求全部分类做笛卡尔交叉。实例内裸索引不能用于跨实例配对。

训练有 3 条真实通道，每条分别列出。PMP 响应无有效标志；不把当拍翻译响应与 PMP 裸位相与。预测表命中、内部替换、历史步长学习不作为 IO 功能特性。

## 训练输入

| 稳定编号 | 通俗事件 | 完整当前 IO condition | 预期行为（独立检查） | 采样与边界 |
|---|---|---|---|---|
| SMS-TRAIN-L0-EN0 | 训练输入（通道 0），全局使能=0 | `!reset && (io_ld_in_0_valid && io_enable == 0)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | 输入为 Valid-only，不造 ready；禁用时仍可观察到输入，不称为已用于预测。 |
| SMS-TRAIN-L0-EN1 | 训练输入（通道 0），全局使能=1 | `!reset && (io_ld_in_0_valid && io_enable == 1)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | 输入为 Valid-only，不造 ready；禁用时仍可观察到输入，不称为已用于预测。 |
| SMS-TRAIN-L1-EN0 | 训练输入（通道 1），全局使能=0 | `!reset && (io_ld_in_1_valid && io_enable == 0)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | 输入为 Valid-only，不造 ready；禁用时仍可观察到输入，不称为已用于预测。 |
| SMS-TRAIN-L1-EN1 | 训练输入（通道 1），全局使能=1 | `!reset && (io_ld_in_1_valid && io_enable == 1)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | 输入为 Valid-only，不造 ready；禁用时仍可观察到输入，不称为已用于预测。 |
| SMS-TRAIN-L2-EN0 | 训练输入（通道 2），全局使能=0 | `!reset && (io_ld_in_2_valid && io_enable == 0)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | 输入为 Valid-only，不造 ready；禁用时仍可观察到输入，不称为已用于预测。 |
| SMS-TRAIN-L2-EN1 | 训练输入（通道 2），全局使能=1 | `!reset && (io_ld_in_2_valid && io_enable == 1)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | 输入为 Valid-only，不造 ready；禁用时仍可观察到输入，不称为已用于预测。 |
| SMS-TRAIN-PAIR-01 | 两个训练通道同拍有效（0/1） | `!reset && (io_enable && io_ld_in_0_valid && io_ld_in_1_valid)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | 只表示接口并行输入，不声称两个输入都被内部过滤器选用。 |
| SMS-TRAIN-PAIR-02 | 两个训练通道同拍有效（0/2） | `!reset && (io_enable && io_ld_in_0_valid && io_ld_in_2_valid)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | 只表示接口并行输入，不声称两个输入都被内部过滤器选用。 |
| SMS-TRAIN-PAIR-12 | 两个训练通道同拍有效（1/2） | `!reset && (io_enable && io_ld_in_1_valid && io_ld_in_2_valid)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | 只表示接口并行输入，不声称两个输入都被内部过滤器选用。 |
| SMS-EVICT | 收到 DCache 淘汰地址通知 | `!reset && (io_dcache_evict_valid)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | 没有 ready，只有通知事件；不能推断内部表必然发生替换。 |

## 使能与模式

| 稳定编号 | 通俗事件 | 完整当前 IO condition | 预期行为（独立检查） | 采样与边界 |
|---|---|---|---|---|
| SMS-MODE-L0-A0P0 | 训练时 AGT=0、PHT=0（通道 0） | `!reset && (io_enable && io_ld_in_0_valid && io_agt_en == 0 && io_pht_en == 0)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | AGT 是活动区域生成表，PHT 是访问图案历史表；仅控制输入分类，不用内部命中作特性。 |
| SMS-MODE-L0-A0P1 | 训练时 AGT=0、PHT=1（通道 0） | `!reset && (io_enable && io_ld_in_0_valid && io_agt_en == 0 && io_pht_en == 1)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | AGT 是活动区域生成表，PHT 是访问图案历史表；仅控制输入分类，不用内部命中作特性。 |
| SMS-MODE-L0-A1P0 | 训练时 AGT=1、PHT=0（通道 0） | `!reset && (io_enable && io_ld_in_0_valid && io_agt_en == 1 && io_pht_en == 0)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | AGT 是活动区域生成表，PHT 是访问图案历史表；仅控制输入分类，不用内部命中作特性。 |
| SMS-MODE-L0-A1P1 | 训练时 AGT=1、PHT=1（通道 0） | `!reset && (io_enable && io_ld_in_0_valid && io_agt_en == 1 && io_pht_en == 1)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | AGT 是活动区域生成表，PHT 是访问图案历史表；仅控制输入分类，不用内部命中作特性。 |
| SMS-MODE-L1-A0P0 | 训练时 AGT=0、PHT=0（通道 1） | `!reset && (io_enable && io_ld_in_1_valid && io_agt_en == 0 && io_pht_en == 0)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | AGT 是活动区域生成表，PHT 是访问图案历史表；仅控制输入分类，不用内部命中作特性。 |
| SMS-MODE-L1-A0P1 | 训练时 AGT=0、PHT=1（通道 1） | `!reset && (io_enable && io_ld_in_1_valid && io_agt_en == 0 && io_pht_en == 1)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | AGT 是活动区域生成表，PHT 是访问图案历史表；仅控制输入分类，不用内部命中作特性。 |
| SMS-MODE-L1-A1P0 | 训练时 AGT=1、PHT=0（通道 1） | `!reset && (io_enable && io_ld_in_1_valid && io_agt_en == 1 && io_pht_en == 0)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | AGT 是活动区域生成表，PHT 是访问图案历史表；仅控制输入分类，不用内部命中作特性。 |
| SMS-MODE-L1-A1P1 | 训练时 AGT=1、PHT=1（通道 1） | `!reset && (io_enable && io_ld_in_1_valid && io_agt_en == 1 && io_pht_en == 1)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | AGT 是活动区域生成表，PHT 是访问图案历史表；仅控制输入分类，不用内部命中作特性。 |
| SMS-MODE-L2-A0P0 | 训练时 AGT=0、PHT=0（通道 2） | `!reset && (io_enable && io_ld_in_2_valid && io_agt_en == 0 && io_pht_en == 0)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | AGT 是活动区域生成表，PHT 是访问图案历史表；仅控制输入分类，不用内部命中作特性。 |
| SMS-MODE-L2-A0P1 | 训练时 AGT=0、PHT=1（通道 2） | `!reset && (io_enable && io_ld_in_2_valid && io_agt_en == 0 && io_pht_en == 1)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | AGT 是活动区域生成表，PHT 是访问图案历史表；仅控制输入分类，不用内部命中作特性。 |
| SMS-MODE-L2-A1P0 | 训练时 AGT=1、PHT=0（通道 2） | `!reset && (io_enable && io_ld_in_2_valid && io_agt_en == 1 && io_pht_en == 0)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | AGT 是活动区域生成表，PHT 是访问图案历史表；仅控制输入分类，不用内部命中作特性。 |
| SMS-MODE-L2-A1P1 | 训练时 AGT=1、PHT=1（通道 2） | `!reset && (io_enable && io_ld_in_2_valid && io_agt_en == 1 && io_pht_en == 1)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | AGT 是活动区域生成表，PHT 是访问图案历史表；仅控制输入分类，不用内部命中作特性。 |
| SMS-THRESH-0 | 训练时活动阈值=0 | `!reset && (io_ld_in_0_valid && io_act_threshold == 0)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | 这是当前配置输入，覆盖最小、邻近最小和最大编码；不推断预测准确率。 |
| SMS-THRESH-1 | 训练时活动阈值=1 | `!reset && (io_ld_in_0_valid && io_act_threshold == 1)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | 这是当前配置输入，覆盖最小、邻近最小和最大编码；不推断预测准确率。 |
| SMS-THRESH-15 | 训练时活动阈值=15 | `!reset && (io_ld_in_0_valid && io_act_threshold == 15)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | 这是当前配置输入，覆盖最小、邻近最小和最大编码；不推断预测准确率。 |

## 地址翻译

| 稳定编号 | 通俗事件 | 完整当前 IO condition | 预期行为（独立检查） | 采样与边界 |
|---|---|---|---|---|
| SMS-TLB-REQ | 发出翻译请求 | `!reset && (io_tlb_req_req_valid)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | 真实无 ready；不增加握手条件。 |
| SMS-TLB-MISS0 | 收到翻译响应 miss=0 | `!reset && (io_tlb_req_resp_valid && io_tlb_req_resp_bits_miss == 0)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | 非 miss 不表示一定无权限异常。 |
| SMS-TLB-MISS1 | 收到翻译响应 miss=1 | `!reset && (io_tlb_req_resp_valid && io_tlb_req_resp_bits_miss == 1)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | 非 miss 不表示一定无权限异常。 |
| SMS-TLB-pf_ld | 收到翻译故障：读页故障 | `!reset && (io_tlb_req_resp_valid && io_tlb_req_resp_bits_excp_0_pf_ld)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | 分为读页故障、读客户机页故障、读访问故障。 |
| SMS-TLB-gpf_ld | 收到翻译故障：读客户机页故障 | `!reset && (io_tlb_req_resp_valid && io_tlb_req_resp_bits_excp_0_gpf_ld)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | 分为读页故障、读客户机页故障、读访问故障。 |
| SMS-TLB-af_ld | 收到翻译故障：读访问故障 | `!reset && (io_tlb_req_resp_valid && io_tlb_req_resp_bits_excp_0_af_ld)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | 分为读页故障、读客户机页故障、读访问故障。 |
| SMS-PBMT-0 | 收到非 miss PBMT=0 | `!reset && (io_tlb_req_resp_valid && !io_tlb_req_resp_bits_miss && io_tlb_req_resp_bits_pbmt_0 == 0)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | 0 默认 PMA、1 非缓存主存、2 IO，3 保留排除。 |
| SMS-PBMT-1 | 收到非 miss PBMT=1 | `!reset && (io_tlb_req_resp_valid && !io_tlb_req_resp_bits_miss && io_tlb_req_resp_bits_pbmt_0 == 1)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | 0 默认 PMA、1 非缓存主存、2 IO，3 保留排除。 |
| SMS-PBMT-2 | 收到非 miss PBMT=2 | `!reset && (io_tlb_req_resp_valid && !io_tlb_req_resp_bits_miss && io_tlb_req_resp_bits_pbmt_0 == 2)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | 0 默认 PMA、1 非缓存主存、2 IO，3 保留排除。 |

## 预取发布

| 稳定编号 | 通俗事件 | 完整当前 IO condition | 预期行为（独立检查） | 采样与边界 |
|---|---|---|---|---|
| SMS-L2 | 发布 L2 预取地址 | `!reset && (io_l2_req_valid)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | Valid-only 输出；不称下游已接收。 |

## 排除项与 review 状态

- `SMSPrefetcher-EX-PMP`：权限结果属于当前事务的拒绝场景。排除原因：当前 IO 组合不能证明权限结果的事务归属；时序 checker 可在授权实现时建立关联，本任务不使用历史 condition。

不使用历史采样辅助状态建立正式条件。需要“先发生 A、再发生 B 且同事务”的正确性目标交由独立 checker；当前 IO 不足时，不把并发相关当作原目标已覆盖。本轮 module_infrastructure 已完成独立静态复查并修正记录的问题，结论见 ../module_review_special.md。未运行仿真，不声称已命中。


## 独立复查补充与明确排除

| 稳定编号 | 通俗事件 | 完整当前 IO condition | 预期行为（独立检查） | 采样与边界 |
|---|---|---|---|---|
| SMSPrefetcher-EX-PMP | 权限结果属于当前事务的拒绝场景 | `1'b0` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | 权限结果本身没有当前事务有效标志；不能将当前请求或响应直接相与代替延迟归属。 **排除：当前 IO 组合不能证明权限结果的事务归属；时序 checker 可在授权实现时建立关联，本任务不使用历史 condition。** |
| SMS-ACTSTRIDE-L0-0 | 活动表预取跨度输入=0（训练通道 0） | `!reset && (io_enable && io_ld_in_0_valid && io_act_stride == 6'd0)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | 当前配置输入与训练并发；不等同已学习出的访问步长。跨度是 ActiveGenerationTable 的 IO 控制，非独立 stride predictor 使能。 |
| SMS-ACTSTRIDE-L0-1 | 活动表预取跨度输入=1（训练通道 0） | `!reset && (io_enable && io_ld_in_0_valid && io_act_stride == 6'd1)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | 当前配置输入与训练并发；不等同已学习出的访问步长。跨度是 ActiveGenerationTable 的 IO 控制，非独立 stride predictor 使能。 |
| SMS-ACTSTRIDE-L0-30 | 活动表预取跨度输入=30（训练通道 0） | `!reset && (io_enable && io_ld_in_0_valid && io_act_stride == 6'd30)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | 当前配置输入与训练并发；不等同已学习出的访问步长。跨度是 ActiveGenerationTable 的 IO 控制，非独立 stride predictor 使能。 |
| SMS-ACTSTRIDE-L0-63 | 活动表预取跨度输入=63（训练通道 0） | `!reset && (io_enable && io_ld_in_0_valid && io_act_stride == 6'd63)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | 当前配置输入与训练并发；不等同已学习出的访问步长。跨度是 ActiveGenerationTable 的 IO 控制，非独立 stride predictor 使能。 |
| SMS-ACTSTRIDE-L1-0 | 活动表预取跨度输入=0（训练通道 1） | `!reset && (io_enable && io_ld_in_1_valid && io_act_stride == 6'd0)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | 当前配置输入与训练并发；不等同已学习出的访问步长。跨度是 ActiveGenerationTable 的 IO 控制，非独立 stride predictor 使能。 |
| SMS-ACTSTRIDE-L1-1 | 活动表预取跨度输入=1（训练通道 1） | `!reset && (io_enable && io_ld_in_1_valid && io_act_stride == 6'd1)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | 当前配置输入与训练并发；不等同已学习出的访问步长。跨度是 ActiveGenerationTable 的 IO 控制，非独立 stride predictor 使能。 |
| SMS-ACTSTRIDE-L1-30 | 活动表预取跨度输入=30（训练通道 1） | `!reset && (io_enable && io_ld_in_1_valid && io_act_stride == 6'd30)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | 当前配置输入与训练并发；不等同已学习出的访问步长。跨度是 ActiveGenerationTable 的 IO 控制，非独立 stride predictor 使能。 |
| SMS-ACTSTRIDE-L1-63 | 活动表预取跨度输入=63（训练通道 1） | `!reset && (io_enable && io_ld_in_1_valid && io_act_stride == 6'd63)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | 当前配置输入与训练并发；不等同已学习出的访问步长。跨度是 ActiveGenerationTable 的 IO 控制，非独立 stride predictor 使能。 |
| SMS-ACTSTRIDE-L2-0 | 活动表预取跨度输入=0（训练通道 2） | `!reset && (io_enable && io_ld_in_2_valid && io_act_stride == 6'd0)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | 当前配置输入与训练并发；不等同已学习出的访问步长。跨度是 ActiveGenerationTable 的 IO 控制，非独立 stride predictor 使能。 |
| SMS-ACTSTRIDE-L2-1 | 活动表预取跨度输入=1（训练通道 2） | `!reset && (io_enable && io_ld_in_2_valid && io_act_stride == 6'd1)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | 当前配置输入与训练并发；不等同已学习出的访问步长。跨度是 ActiveGenerationTable 的 IO 控制，非独立 stride predictor 使能。 |
| SMS-ACTSTRIDE-L2-30 | 活动表预取跨度输入=30（训练通道 2） | `!reset && (io_enable && io_ld_in_2_valid && io_act_stride == 6'd30)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | 当前配置输入与训练并发；不等同已学习出的访问步长。跨度是 ActiveGenerationTable 的 IO 控制，非独立 stride predictor 使能。 |
| SMS-ACTSTRIDE-L2-63 | 活动表预取跨度输入=63（训练通道 2） | `!reset && (io_enable && io_ld_in_2_valid && io_act_stride == 6'd63)` | 检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。 | 当前配置输入与训练并发；不等同已学习出的访问步长。跨度是 ActiveGenerationTable 的 IO 控制，非独立 stride predictor 使能。 |
| SMS-EX-L1 | SMS 向 L1 发出预取请求 | `1'b0` | 当前配置不产生此类请求。 | SMSPrefetcher.scala:1333-1339 明确 io.l1_req.valid=false；生成 SMSPrefetcher.sv 未保留 L1 请求端口。 **排除：生成 RTL 已将恒无效 L1 请求裁剪，不属于当前可达动态目标。** |

## 完整真实 IO 清单

| 信号 | 方向 | 位宽 |
|---|---|---|
| `clock` | input | `1` |
| `reset` | input | `1` |
| `io_ld_in_0_valid` | input | `1` |
| `io_ld_in_0_bits_uop_pc` | input | `[49:0]` |
| `io_ld_in_0_bits_uop_robIdx_flag` | input | `1` |
| `io_ld_in_0_bits_uop_robIdx_value` | input | `[7:0]` |
| `io_ld_in_0_bits_vaddr` | input | `[49:0]` |
| `io_ld_in_0_bits_paddr` | input | `[47:0]` |
| `io_ld_in_1_valid` | input | `1` |
| `io_ld_in_1_bits_uop_pc` | input | `[49:0]` |
| `io_ld_in_1_bits_uop_robIdx_flag` | input | `1` |
| `io_ld_in_1_bits_uop_robIdx_value` | input | `[7:0]` |
| `io_ld_in_1_bits_vaddr` | input | `[49:0]` |
| `io_ld_in_1_bits_paddr` | input | `[47:0]` |
| `io_ld_in_2_valid` | input | `1` |
| `io_ld_in_2_bits_uop_pc` | input | `[49:0]` |
| `io_ld_in_2_bits_uop_robIdx_flag` | input | `1` |
| `io_ld_in_2_bits_uop_robIdx_value` | input | `[7:0]` |
| `io_ld_in_2_bits_vaddr` | input | `[49:0]` |
| `io_ld_in_2_bits_paddr` | input | `[47:0]` |
| `io_tlb_req_req_valid` | output | `1` |
| `io_tlb_req_req_bits_vaddr` | output | `[49:0]` |
| `io_tlb_req_req_bits_fullva` | output | `[63:0]` |
| `io_tlb_req_req_bits_checkfullva` | output | `1` |
| `io_tlb_req_req_bits_cmd` | output | `[2:0]` |
| `io_tlb_req_req_bits_hyperinst` | output | `1` |
| `io_tlb_req_req_bits_hlvx` | output | `1` |
| `io_tlb_req_req_bits_size` | output | `[2:0]` |
| `io_tlb_req_req_bits_kill` | output | `1` |
| `io_tlb_req_req_bits_isPrefetch` | output | `1` |
| `io_tlb_req_req_bits_no_translate` | output | `1` |
| `io_tlb_req_req_bits_pmp_addr` | output | `[47:0]` |
| `io_tlb_req_req_bits_frm_mabuf` | output | `1` |
| `io_tlb_req_req_bits_debug_robIdx_flag` | output | `1` |
| `io_tlb_req_req_bits_debug_robIdx_value` | output | `[7:0]` |
| `io_tlb_req_resp_valid` | input | `1` |
| `io_tlb_req_resp_bits_paddr_0` | input | `[47:0]` |
| `io_tlb_req_resp_bits_pbmt_0` | input | `[1:0]` |
| `io_tlb_req_resp_bits_miss` | input | `1` |
| `io_tlb_req_resp_bits_excp_0_gpf_ld` | input | `1` |
| `io_tlb_req_resp_bits_excp_0_pf_ld` | input | `1` |
| `io_tlb_req_resp_bits_excp_0_af_ld` | input | `1` |
| `io_pmp_resp_ld` | input | `1` |
| `io_pmp_resp_mmio` | input | `1` |
| `io_l2_req_valid` | output | `1` |
| `io_l2_req_bits_addr` | output | `[47:0]` |
| `io_enable` | input | `1` |
| `io_agt_en` | input | `1` |
| `io_pht_en` | input | `1` |
| `io_act_threshold` | input | `[3:0]` |
| `io_act_stride` | input | `[5:0]` |
| `io_dcache_evict_valid` | input | `1` |
| `io_dcache_evict_bits_vaddr` | input | `[49:0]` |
| `boreChildrenBd_bore_addr` | input | `[5:0]` |
| `boreChildrenBd_bore_addr_rd` | input | `[5:0]` |
| `boreChildrenBd_bore_wdata` | input | `[147:0]` |
| `boreChildrenBd_bore_wmask` | input | `[1:0]` |
| `boreChildrenBd_bore_re` | input | `1` |
| `boreChildrenBd_bore_we` | input | `1` |
| `boreChildrenBd_bore_rdata` | output | `[147:0]` |
| `boreChildrenBd_bore_ack` | input | `1` |
| `boreChildrenBd_bore_selectedOH` | input | `1` |
| `boreChildrenBd_bore_array` | input | `[6:0]` |
| `sigFromSrams_bore_ram_hold` | input | `1` |
| `sigFromSrams_bore_ram_bypass` | input | `1` |
| `sigFromSrams_bore_ram_bp_clken` | input | `1` |
| `sigFromSrams_bore_ram_aux_clk` | input | `1` |
| `sigFromSrams_bore_ram_aux_ckbp` | input | `1` |
| `sigFromSrams_bore_ram_mcp_hold` | input | `1` |
| `sigFromSrams_bore_cgen` | input | `1` |

## 独立复查与统一采样门控

本文件的正式条件在 `MemBlock.clock` 上升沿更新前采样；`MemBlock.reset==0` 且当前观察实例的 `reset==0`，参与表达式的端口没有 X/Z 时才记录。多实例分别采集，当前 IO 事件不解释为未记录的历史过程。

[本模块独立复查记录](../module_review_special.md)。当前有效/排除条目以正式 catalog 和最终汇总为准；复查记录中的数量保留各轮核验时点。
