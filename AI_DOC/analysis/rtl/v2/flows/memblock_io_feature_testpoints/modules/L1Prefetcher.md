# L1Prefetcher 一级模块 IO 特性分析

版本：V2；分支：`mem_ut_uvm_v2`；核验日期：2026-11-29。

从流式和固定步长训练形成候选地址，翻译过滤后向 L1、L2、L3 发布预取。

## 来源与真实边界

- Scala 主要依据：`src/main/scala/xiangshan/mem/prefetch/L1PrefetchComponent.scala:846`。
- 生成 Verilog 准则：`build/rtl/L1Prefetcher.sv:58`。SHA-256：`5aae71695917534ae5290119aab9053ee399c4a8a515b21906a7c6ed0913834f`。
- MemBlock 真实一级实例：`MemBlock.inner_l1PrefetcherOpt`（`build/rtl/MemBlock.sv:19830`）。
- 不展开模块内部二级实例。端口方向和位宽以文末完整清单为准。

## 采样、术语与合法边界

所有正式条件只使用本模块本拍 IO，统一在模块 clock 上升沿读取更新前值；每条 active condition 已包含 `!reset`。未知值不作为命中。接收事件使用真实 valid 与 ready；没有 ready 的通道只用 valid。每条条件命中只说明所命名事件发生，不能代替数据、顺序、异常优先级正确性检查。

预取是提前请求可能使用的缓存行；训练事件提供访问地址/PC/缓存属性，不能仅靠当前训练端口证明历史模式已学习成功。PBMT=0 采用 PMA、1 非缓存主存、2 IO，见 `src/main/scala/xiangshan/cache/mmu/MMUBundle.scala:435-445`。预取来源定义见 `src/main/scala/xiangshan/mem/prefetch/L1PrefetchInterface.scala:30-40` 与 `utility/src/main/scala/utility/TLUtils/BusKeyField.scala:24-38`。

合法性限定：不把保留编码和当前被常量裁剪的输出计入正向覆盖目标。本表分别覆盖可合法出现的分类值，不要求全部分类做笛卡尔交叉。实例内裸索引不能用于跨实例配对。

训练有 3 条真实通道，每条分别列出。PMP 响应无有效标志；不把当拍翻译响应与 PMP 裸位相与。预测表命中、内部替换、历史步长学习不作为 IO 功能特性。

## 训练输入

| 稳定编号 | 通俗事件 | 完整当前 IO condition | 预期行为（独立检查） | 采样与边界 |
|---|---|---|---|---|
| L1PF-TRAIN-L0-EN0 | 训练输入（通道 0），全局使能=0 | `!reset && (io_ld_in_0_valid && io_enable == 0)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | 输入为 Valid-only，不造 ready；禁用时仍可观察到输入，不称为已用于预测。 |
| L1PF-TRAIN-L0-EN1 | 训练输入（通道 0），全局使能=1 | `!reset && (io_ld_in_0_valid && io_enable == 1)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | 输入为 Valid-only，不造 ready；禁用时仍可观察到输入，不称为已用于预测。 |
| L1PF-MISS-L0-0 | 流式训练 miss=0（通道 0） | `!reset && (io_enable && io_ld_in_0_valid && io_ld_in_0_bits_miss == 0)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | miss=0 不自动意味着新请求已受益于预取，元数据另分类。 |
| L1PF-MISS-L0-1 | 流式训练 miss=1（通道 0） | `!reset && (io_enable && io_ld_in_0_valid && io_ld_in_0_bits_miss == 1)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | miss=0 不自动意味着新请求已受益于预取，元数据另分类。 |
| L1PF-META-L0-0 | 训练缓存行来源=0（通道 0） | `!reset && (io_enable && io_ld_in_0_valid && io_ld_in_0_bits_meta_prefetch == 0)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | 0 无预取、1 已清除、2 步长、3 流式、4 存储来源；见 L1PrefetchInterface 定义。 |
| L1PF-META-L0-1 | 训练缓存行来源=1（通道 0） | `!reset && (io_enable && io_ld_in_0_valid && io_ld_in_0_bits_meta_prefetch == 1)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | 0 无预取、1 已清除、2 步长、3 流式、4 存储来源；见 L1PrefetchInterface 定义。 |
| L1PF-META-L0-2 | 训练缓存行来源=2（通道 0） | `!reset && (io_enable && io_ld_in_0_valid && io_ld_in_0_bits_meta_prefetch == 2)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | 0 无预取、1 已清除、2 步长、3 流式、4 存储来源；见 L1PrefetchInterface 定义。 |
| L1PF-META-L0-3 | 训练缓存行来源=3（通道 0） | `!reset && (io_enable && io_ld_in_0_valid && io_ld_in_0_bits_meta_prefetch == 3)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | 0 无预取、1 已清除、2 步长、3 流式、4 存储来源；见 L1PrefetchInterface 定义。 |
| L1PF-META-L0-4 | 训练缓存行来源=4（通道 0） | `!reset && (io_enable && io_ld_in_0_valid && io_ld_in_0_bits_meta_prefetch == 4)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | 0 无预取、1 已清除、2 步长、3 流式、4 存储来源；见 L1PrefetchInterface 定义。 |
| L1PF-STRIDE-L0-EN0 | 步长训练输入（通道 0），使能=0 | `!reset && (stride_train_0_valid && io_enable == 0)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | PC 与地址只能在该通道 valid 下解释。 |
| L1PF-STRIDE-L0-EN1 | 步长训练输入（通道 0），使能=1 | `!reset && (stride_train_0_valid && io_enable == 1)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | PC 与地址只能在该通道 valid 下解释。 |
| L1PF-TRAIN-L1-EN0 | 训练输入（通道 1），全局使能=0 | `!reset && (io_ld_in_1_valid && io_enable == 0)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | 输入为 Valid-only，不造 ready；禁用时仍可观察到输入，不称为已用于预测。 |
| L1PF-TRAIN-L1-EN1 | 训练输入（通道 1），全局使能=1 | `!reset && (io_ld_in_1_valid && io_enable == 1)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | 输入为 Valid-only，不造 ready；禁用时仍可观察到输入，不称为已用于预测。 |
| L1PF-MISS-L1-0 | 流式训练 miss=0（通道 1） | `!reset && (io_enable && io_ld_in_1_valid && io_ld_in_1_bits_miss == 0)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | miss=0 不自动意味着新请求已受益于预取，元数据另分类。 |
| L1PF-MISS-L1-1 | 流式训练 miss=1（通道 1） | `!reset && (io_enable && io_ld_in_1_valid && io_ld_in_1_bits_miss == 1)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | miss=0 不自动意味着新请求已受益于预取，元数据另分类。 |
| L1PF-META-L1-0 | 训练缓存行来源=0（通道 1） | `!reset && (io_enable && io_ld_in_1_valid && io_ld_in_1_bits_meta_prefetch == 0)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | 0 无预取、1 已清除、2 步长、3 流式、4 存储来源；见 L1PrefetchInterface 定义。 |
| L1PF-META-L1-1 | 训练缓存行来源=1（通道 1） | `!reset && (io_enable && io_ld_in_1_valid && io_ld_in_1_bits_meta_prefetch == 1)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | 0 无预取、1 已清除、2 步长、3 流式、4 存储来源；见 L1PrefetchInterface 定义。 |
| L1PF-META-L1-2 | 训练缓存行来源=2（通道 1） | `!reset && (io_enable && io_ld_in_1_valid && io_ld_in_1_bits_meta_prefetch == 2)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | 0 无预取、1 已清除、2 步长、3 流式、4 存储来源；见 L1PrefetchInterface 定义。 |
| L1PF-META-L1-3 | 训练缓存行来源=3（通道 1） | `!reset && (io_enable && io_ld_in_1_valid && io_ld_in_1_bits_meta_prefetch == 3)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | 0 无预取、1 已清除、2 步长、3 流式、4 存储来源；见 L1PrefetchInterface 定义。 |
| L1PF-META-L1-4 | 训练缓存行来源=4（通道 1） | `!reset && (io_enable && io_ld_in_1_valid && io_ld_in_1_bits_meta_prefetch == 4)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | 0 无预取、1 已清除、2 步长、3 流式、4 存储来源；见 L1PrefetchInterface 定义。 |
| L1PF-STRIDE-L1-EN0 | 步长训练输入（通道 1），使能=0 | `!reset && (stride_train_1_valid && io_enable == 0)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | PC 与地址只能在该通道 valid 下解释。 |
| L1PF-STRIDE-L1-EN1 | 步长训练输入（通道 1），使能=1 | `!reset && (stride_train_1_valid && io_enable == 1)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | PC 与地址只能在该通道 valid 下解释。 |
| L1PF-TRAIN-L2-EN0 | 训练输入（通道 2），全局使能=0 | `!reset && (io_ld_in_2_valid && io_enable == 0)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | 输入为 Valid-only，不造 ready；禁用时仍可观察到输入，不称为已用于预测。 |
| L1PF-TRAIN-L2-EN1 | 训练输入（通道 2），全局使能=1 | `!reset && (io_ld_in_2_valid && io_enable == 1)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | 输入为 Valid-only，不造 ready；禁用时仍可观察到输入，不称为已用于预测。 |
| L1PF-MISS-L2-0 | 流式训练 miss=0（通道 2） | `!reset && (io_enable && io_ld_in_2_valid && io_ld_in_2_bits_miss == 0)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | miss=0 不自动意味着新请求已受益于预取，元数据另分类。 |
| L1PF-MISS-L2-1 | 流式训练 miss=1（通道 2） | `!reset && (io_enable && io_ld_in_2_valid && io_ld_in_2_bits_miss == 1)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | miss=0 不自动意味着新请求已受益于预取，元数据另分类。 |
| L1PF-META-L2-0 | 训练缓存行来源=0（通道 2） | `!reset && (io_enable && io_ld_in_2_valid && io_ld_in_2_bits_meta_prefetch == 0)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | 0 无预取、1 已清除、2 步长、3 流式、4 存储来源；见 L1PrefetchInterface 定义。 |
| L1PF-META-L2-1 | 训练缓存行来源=1（通道 2） | `!reset && (io_enable && io_ld_in_2_valid && io_ld_in_2_bits_meta_prefetch == 1)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | 0 无预取、1 已清除、2 步长、3 流式、4 存储来源；见 L1PrefetchInterface 定义。 |
| L1PF-META-L2-2 | 训练缓存行来源=2（通道 2） | `!reset && (io_enable && io_ld_in_2_valid && io_ld_in_2_bits_meta_prefetch == 2)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | 0 无预取、1 已清除、2 步长、3 流式、4 存储来源；见 L1PrefetchInterface 定义。 |
| L1PF-META-L2-3 | 训练缓存行来源=3（通道 2） | `!reset && (io_enable && io_ld_in_2_valid && io_ld_in_2_bits_meta_prefetch == 3)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | 0 无预取、1 已清除、2 步长、3 流式、4 存储来源；见 L1PrefetchInterface 定义。 |
| L1PF-META-L2-4 | 训练缓存行来源=4（通道 2） | `!reset && (io_enable && io_ld_in_2_valid && io_ld_in_2_bits_meta_prefetch == 4)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | 0 无预取、1 已清除、2 步长、3 流式、4 存储来源；见 L1PrefetchInterface 定义。 |
| L1PF-STRIDE-L2-EN0 | 步长训练输入（通道 2），使能=0 | `!reset && (stride_train_2_valid && io_enable == 0)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | PC 与地址只能在该通道 valid 下解释。 |
| L1PF-STRIDE-L2-EN1 | 步长训练输入（通道 2），使能=1 | `!reset && (stride_train_2_valid && io_enable == 1)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | PC 与地址只能在该通道 valid 下解释。 |
| L1PF-TRAIN-PAIR-01 | 两个训练通道同拍有效（0/1） | `!reset && (io_enable && io_ld_in_0_valid && io_ld_in_1_valid)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | 只表示接口并行输入，不声称两个输入都被内部过滤器选用。 |
| L1PF-TRAIN-PAIR-02 | 两个训练通道同拍有效（0/2） | `!reset && (io_enable && io_ld_in_0_valid && io_ld_in_2_valid)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | 只表示接口并行输入，不声称两个输入都被内部过滤器选用。 |
| L1PF-TRAIN-PAIR-12 | 两个训练通道同拍有效（1/2） | `!reset && (io_enable && io_ld_in_1_valid && io_ld_in_2_valid)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | 只表示接口并行输入，不声称两个输入都被内部过滤器选用。 |

## 使能与模式

| 稳定编号 | 通俗事件 | 完整当前 IO condition | 预期行为（独立检查） | 采样与边界 |
|---|---|---|---|---|
| L1PF-LOCAL-OFF-L0 | 局部关闭时训练出现（通道 0） | `!reset && (io_enable && !pf_ctrl_enable && io_ld_in_0_valid)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | pf_ctrl 只控制输出发布，不能将输入事件命名为预测已成功。 |
| L1PF-LOCAL-OFF-L1 | 局部关闭时训练出现（通道 1） | `!reset && (io_enable && !pf_ctrl_enable && io_ld_in_1_valid)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | pf_ctrl 只控制输出发布，不能将输入事件命名为预测已成功。 |
| L1PF-LOCAL-OFF-L2 | 局部关闭时训练出现（通道 2） | `!reset && (io_enable && !pf_ctrl_enable && io_ld_in_2_valid)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | pf_ctrl 只控制输出发布，不能将输入事件命名为预测已成功。 |

## 地址翻译

| 稳定编号 | 通俗事件 | 完整当前 IO condition | 预期行为（独立检查） | 采样与边界 |
|---|---|---|---|---|
| L1PF-TLB-REQ | 发出翻译请求 | `!reset && (io_tlb_req_req_valid)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | 真实无 ready；不增加握手条件。 |
| L1PF-TLB-MISS0 | 收到翻译响应 miss=0 | `!reset && (io_tlb_req_resp_valid && io_tlb_req_resp_bits_miss == 0)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | 非 miss 不表示一定无权限异常。 |
| L1PF-TLB-MISS1 | 收到翻译响应 miss=1 | `!reset && (io_tlb_req_resp_valid && io_tlb_req_resp_bits_miss == 1)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | 非 miss 不表示一定无权限异常。 |
| L1PF-TLB-pf_ld | 收到翻译故障：读页故障 | `!reset && (io_tlb_req_resp_valid && io_tlb_req_resp_bits_excp_0_pf_ld)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | 分为读页故障、读客户机页故障、读访问故障。 |
| L1PF-TLB-gpf_ld | 收到翻译故障：读客户机页故障 | `!reset && (io_tlb_req_resp_valid && io_tlb_req_resp_bits_excp_0_gpf_ld)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | 分为读页故障、读客户机页故障、读访问故障。 |
| L1PF-TLB-af_ld | 收到翻译故障：读访问故障 | `!reset && (io_tlb_req_resp_valid && io_tlb_req_resp_bits_excp_0_af_ld)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | 分为读页故障、读客户机页故障、读访问故障。 |
| L1PF-PBMT-0 | 收到非 miss PBMT=0 | `!reset && (io_tlb_req_resp_valid && !io_tlb_req_resp_bits_miss && io_tlb_req_resp_bits_pbmt_0 == 0)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | 0 默认 PMA、1 非缓存主存、2 IO，3 保留排除。 |
| L1PF-PBMT-1 | 收到非 miss PBMT=1 | `!reset && (io_tlb_req_resp_valid && !io_tlb_req_resp_bits_miss && io_tlb_req_resp_bits_pbmt_0 == 1)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | 0 默认 PMA、1 非缓存主存、2 IO，3 保留排除。 |
| L1PF-PBMT-2 | 收到非 miss PBMT=2 | `!reset && (io_tlb_req_resp_valid && !io_tlb_req_resp_bits_miss && io_tlb_req_resp_bits_pbmt_0 == 2)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | 0 默认 PMA、1 非缓存主存、2 IO，3 保留排除。 |

## 预取发布

| 稳定编号 | 通俗事件 | 完整当前 IO condition | 预期行为（独立检查） | 采样与边界 |
|---|---|---|---|---|
| L1PF-L2 | 发布 L2 预取地址 | `!reset && (io_l2_req_valid)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | Valid-only 输出；不称下游已接收。 |
| L1PF-L1-RDY0 | L1 请求受背压 | `!reset && (io_l1_req_valid && io_l1_req_ready == 0)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | 背压与接收分别统计。 |
| L1PF-L1-RDY1 | L1 请求被接收 | `!reset && (io_l1_req_valid && io_l1_req_ready == 1)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | 背压与接收分别统计。 |
| L1PF-L1-S2-C0 | L1 来源=2、置信度=0 | `!reset && (io_l1_req_valid && io_l1_req_ready && io_l1_req_bits_pf_source_value == 2 && io_l1_req_bits_confidence == 0)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | 来源 2 步长、3 流式；只对真实输出类型分类。 |
| L1PF-L1-S2-C1 | L1 来源=2、置信度=1 | `!reset && (io_l1_req_valid && io_l1_req_ready && io_l1_req_bits_pf_source_value == 2 && io_l1_req_bits_confidence == 1)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | 来源 2 步长、3 流式；只对真实输出类型分类。 |
| L1PF-L1-S3-C0 | L1 来源=3、置信度=0 | `!reset && (io_l1_req_valid && io_l1_req_ready && io_l1_req_bits_pf_source_value == 3 && io_l1_req_bits_confidence == 0)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | 来源 2 步长、3 流式；只对真实输出类型分类。 |
| L1PF-L1-S3-C1 | L1 来源=3、置信度=1 | `!reset && (io_l1_req_valid && io_l1_req_ready && io_l1_req_bits_pf_source_value == 3 && io_l1_req_bits_confidence == 1)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | 来源 2 步长、3 流式；只对真实输出类型分类。 |
| L1PF-L2-S11 | L2 发布来源=11 | `!reset && (io_l2_req_valid && io_l2_req_bits_source == 11)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | MemReqSource 顺序枚举：11 流式、12 步长。 |
| L1PF-L2-S12 | L2 发布来源=12 | `!reset && (io_l2_req_valid && io_l2_req_bits_source == 12)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | MemReqSource 顺序枚举：11 流式、12 步长。 |
| L1PF-L3 | 发布 L3 预取地址 | `!reset && (io_l3_req_valid)` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | 真实 L3 输出没有 source 和 ready，不编造来源分类。 |

## 排除项与 review 状态

- `L1Prefetcher-EX-PMP`：权限结果属于当前事务的拒绝场景。排除原因：当前 IO 组合不能证明权限结果的事务归属；时序 checker 可在授权实现时建立关联，本任务不使用历史 condition。

不使用历史采样辅助状态建立正式条件。需要“先发生 A、再发生 B 且同事务”的正确性目标交由独立 checker；当前 IO 不足时，不把并发相关当作原目标已覆盖。本轮 module_infrastructure 已完成独立静态复查并修正记录的问题，结论见 ../module_review_special.md。未运行仿真，不声称已命中。


## 独立复查补充与明确排除

| 稳定编号 | 通俗事件 | 完整当前 IO condition | 预期行为（独立检查） | 采样与边界 |
|---|---|---|---|---|
| L1Prefetcher-EX-PMP | 权限结果属于当前事务的拒绝场景 | `1'b0` | 检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。 | 权限结果本身没有当前事务有效标志；不能将当前请求或响应直接相与代替延迟归属。 **排除：当前 IO 组合不能证明权限结果的事务归属；时序 checker 可在授权实现时建立关联，本任务不使用历史 condition。** |

## 完整真实 IO 清单

| 信号 | 方向 | 位宽 |
|---|---|---|
| `clock` | input | `1` |
| `reset` | input | `1` |
| `io_ld_in_0_valid` | input | `1` |
| `io_ld_in_0_bits_uop_robIdx_flag` | input | `1` |
| `io_ld_in_0_bits_uop_robIdx_value` | input | `[7:0]` |
| `io_ld_in_0_bits_vaddr` | input | `[49:0]` |
| `io_ld_in_0_bits_miss` | input | `1` |
| `io_ld_in_0_bits_meta_prefetch` | input | `[2:0]` |
| `io_ld_in_1_valid` | input | `1` |
| `io_ld_in_1_bits_uop_robIdx_flag` | input | `1` |
| `io_ld_in_1_bits_uop_robIdx_value` | input | `[7:0]` |
| `io_ld_in_1_bits_vaddr` | input | `[49:0]` |
| `io_ld_in_1_bits_miss` | input | `1` |
| `io_ld_in_1_bits_meta_prefetch` | input | `[2:0]` |
| `io_ld_in_2_valid` | input | `1` |
| `io_ld_in_2_bits_uop_robIdx_flag` | input | `1` |
| `io_ld_in_2_bits_uop_robIdx_value` | input | `[7:0]` |
| `io_ld_in_2_bits_vaddr` | input | `[49:0]` |
| `io_ld_in_2_bits_miss` | input | `1` |
| `io_ld_in_2_bits_meta_prefetch` | input | `[2:0]` |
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
| `io_l1_req_ready` | input | `1` |
| `io_l1_req_valid` | output | `1` |
| `io_l1_req_bits_paddr` | output | `[47:0]` |
| `io_l1_req_bits_alias` | output | `[1:0]` |
| `io_l1_req_bits_confidence` | output | `1` |
| `io_l1_req_bits_is_store` | output | `1` |
| `io_l1_req_bits_pf_source_value` | output | `[2:0]` |
| `io_l2_req_valid` | output | `1` |
| `io_l2_req_bits_addr` | output | `[47:0]` |
| `io_l2_req_bits_source` | output | `[4:0]` |
| `io_l3_req_valid` | output | `1` |
| `io_l3_req_bits` | output | `[47:0]` |
| `io_enable` | input | `1` |
| `pf_ctrl_enable` | input | `1` |
| `pf_ctrl_confidence` | input | `1` |
| `stride_train_0_valid` | input | `1` |
| `stride_train_0_bits_uop_pc` | input | `[49:0]` |
| `stride_train_0_bits_uop_robIdx_flag` | input | `1` |
| `stride_train_0_bits_uop_robIdx_value` | input | `[7:0]` |
| `stride_train_0_bits_vaddr` | input | `[49:0]` |
| `stride_train_1_valid` | input | `1` |
| `stride_train_1_bits_uop_pc` | input | `[49:0]` |
| `stride_train_1_bits_uop_robIdx_flag` | input | `1` |
| `stride_train_1_bits_uop_robIdx_value` | input | `[7:0]` |
| `stride_train_1_bits_vaddr` | input | `[49:0]` |
| `stride_train_2_valid` | input | `1` |
| `stride_train_2_bits_uop_pc` | input | `[49:0]` |
| `stride_train_2_bits_uop_robIdx_flag` | input | `1` |
| `stride_train_2_bits_uop_robIdx_value` | input | `[7:0]` |
| `stride_train_2_bits_vaddr` | input | `[49:0]` |

## 独立复查与统一采样门控

本文件的正式条件在 `MemBlock.clock` 上升沿更新前采样；`MemBlock.reset==0` 且当前观察实例的 `reset==0`，参与表达式的端口没有 X/Z 时才记录。多实例分别采集，当前 IO 事件不解释为未记录的历史过程。

[本模块独立复查记录](../module_review_special.md)。当前有效/排除条目以正式 catalog 和最终汇总为准；复查记录中的数量保留各轮核验时点。
