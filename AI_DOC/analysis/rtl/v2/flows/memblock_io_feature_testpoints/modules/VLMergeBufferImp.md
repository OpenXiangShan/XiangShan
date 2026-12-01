# VLMergeBufferImp 一级模块 IO 特性分析

版本：V2；分支：`mem_ut_uvm_v2`；核验日期：2026-11-29。

接收多个读片段的数据，按字节位置合并，汇总异常和有效长度，向后端及 LSQ 报告结果。

## 来源与真实边界

- Scala 主要依据：`src/main/scala/xiangshan/mem/vector/VMergeBuffer.scala:64,422`。
- 生成 Verilog 准则：`build/rtl/VLMergeBufferImp.sv:58`。SHA-256：`113ad494cae9da7f27713066a52e62b523c146322e882432f7d52b0a2c775a7e`。
- MemBlock 真实一级实例：`MemBlock.inner_vlMergeBuffer`（`build/rtl/MemBlock.sv:17352`）。
- 不展开模块内部二级实例。端口方向和位宽以文末完整清单为准。

## 采样、术语与合法边界

所有正式条件只使用本模块本拍 IO，统一在模块 clock 上升沿读取更新前值；每条 active condition 已包含 `!reset`。未知值不作为命中。接收事件使用真实 valid 与 ready；没有 ready 的通道只用 valid。每条条件命中只说明所命名事件发生，不能代替数据、顺序、异常优先级正确性检查。

微操作是一份执行工作；片段是其中一次访存；mBIndex 标记合并项。VL 是有效元素数量，vstart 是起始元素位置，EEW 是内存或索引元素宽度，SEW 是数据元素宽度，LMUL 是寄存器组倍率。掩码控制元素是否参与。FOF 为首故障语义：后续元素故障可缩短 VL，首个应报告异常仍需异常处理。预取是提前请求可能要使用的缓存行，不是完成架构 load。

枚举证据：向量操作编码见 `src/main/scala/xiangshan/package.scala:93-145`；地址模式见 `src/main/scala/xiangshan/mem/vector/VecCommon.scala:89-95`；TriggerAction 见 `src/main/scala/xiangshan/Bundle.scala:755-766`（0 断点、1 调试、15 无动作，不能用非零判断动作）；PBMT 见 `src/main/scala/xiangshan/cache/mmu/MMUBundle.scala:435-445`；预取来源见 `src/main/scala/xiangshan/mem/prefetch/L1PrefetchInterface.scala:30-40` 和 `utility/src/main/scala/utility/TLUtils/BusKeyField.scala:24-38`。

合法性限定：不把保留编码、超出寄存器组限制的 NF/LMUL/EEW 组合、违反上游 admission 的输入计入正向覆盖目标。本表分别覆盖可合法出现的分类值，不要求全部分类做笛卡尔交叉。实例内裸索引不能用于跨实例配对。

输入 src_0 为基地址，src_1 为步长或索引向量，src_2 为向量数据/旧目的数据，src_3 为元素掩码，src_4 低 8 位为 VL。依据 `src/main/scala/xiangshan/backend/Bundles.scala:973-978`。

## 接口事件

| 稳定编号 | 通俗事件 | 完整当前 IO condition | 预期行为（独立检查） | 采样与边界 |
|---|---|---|---|---|
| VLM-01-L0 | 向量读合并申请入口握手（通道 0） | `!reset && (io_fromSplit_0_req_valid && io_fromSplit_0_req_ready)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 另一入口为端口 1。按 flowNum=0/1/2/>2 分类。 req.valid && ready 仅表示申请边界握手；redirect 可取消实际分配，不能凭此条件声称条目已建立。 |
| VLM-01-L1 | 向量读合并申请入口握手（通道 1） | `!reset && (io_fromSplit_1_req_valid && io_fromSplit_1_req_ready)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 另一入口为端口 1。按 flowNum=0/1/2/>2 分类。 req.valid && ready 仅表示申请边界握手；redirect 可取消实际分配，不能凭此条件声称条目已建立。 |
| VLM-02 | 两个合并申请入口同拍握手 | `!reset && (io_fromSplit_0_req_valid && io_fromSplit_0_req_ready && io_fromSplit_1_req_valid && io_fromSplit_1_req_ready)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 只记录两个入口同时握手，不声称两个项一定建立。 req.valid && ready 仅表示申请边界握手；redirect 可取消实际分配，不能凭此条件声称条目已建立。 |
| VLM-03-L0 | 合并申请握手且索引回送有效（通道 0） | `!reset && (io_fromSplit_0_req_valid && io_fromSplit_0_req_ready && io_fromSplit_0_resp_valid)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | resp 没有 ready；mBIndex 是后续访存片段关联的标记。 req.valid && ready 仅表示申请边界握手；redirect 可取消实际分配，不能凭此条件声称条目已建立。 |
| VLM-03-L1 | 合并申请握手且索引回送有效（通道 1） | `!reset && (io_fromSplit_1_req_valid && io_fromSplit_1_req_ready && io_fromSplit_1_resp_valid)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | resp 没有 ready；mBIndex 是后续访存片段关联的标记。 req.valid && ready 仅表示申请边界握手；redirect 可取消实际分配，不能凭此条件声称条目已建立。 |
| VLM-04-L0 | 接收 FOF 合并工作项（通道 0） | `!reset && (io_fromSplit_0_req_valid && io_fromSplit_0_req_ready && io_fromSplit_0_req_bits_fof)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | FOF 元素异常可导致 VL 缩短，首元素异常仍需上报；正确性另检。 req.valid && ready 仅表示申请边界握手；redirect 可取消实际分配，不能凭此条件声称条目已建立。 |
| VLM-04-L1 | 接收 FOF 合并工作项（通道 1） | `!reset && (io_fromSplit_1_req_valid && io_fromSplit_1_req_ready && io_fromSplit_1_req_bits_fof)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | FOF 元素异常可导致 VL 缩短，首元素异常仍需上报；正确性另检。 req.valid && ready 仅表示申请边界握手；redirect 可取消实际分配，不能凭此条件声称条目已建立。 |
| VLM-05-L0 | 接收带部分元素掩码的工作项（通道 0） | `!reset && (io_fromSplit_0_req_valid && io_fromSplit_0_req_ready && io_fromSplit_0_req_bits_mask != 0 && io_fromSplit_0_req_bits_mask != 16'hffff)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 局部合并掩码非空且非满。 req.valid && ready 仅表示申请边界握手；redirect 可取消实际分配，不能凭此条件声称条目已建立。 |
| VLM-05-L1 | 接收带部分元素掩码的工作项（通道 1） | `!reset && (io_fromSplit_1_req_valid && io_fromSplit_1_req_ready && io_fromSplit_1_req_bits_mask != 0 && io_fromSplit_1_req_bits_mask != 16'hffff)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 局部合并掩码非空且非满。 req.valid && ready 仅表示申请边界握手；redirect 可取消实际分配，不能凭此条件声称条目已建立。 |
| VLM-06-L0 | 从流水线收到元素结果（通道 0） | `!reset && (io_fromPipeline_0_valid)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 反馈端口 0/1/2 均无 ready。按 alignedType=4 与 0..3 分类数据布局。 |
| VLM-06-L1 | 从流水线收到元素结果（通道 1） | `!reset && (io_fromPipeline_1_valid)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 反馈端口 0/1/2 均无 ready。按 alignedType=4 与 0..3 分类数据布局。 |
| VLM-06-L2 | 从流水线收到元素结果（通道 2） | `!reset && (io_fromPipeline_2_valid)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 反馈端口 0/1/2 均无 ready。按 alignedType=4 与 0..3 分类数据布局。 |
| VLM-09-L0 | 收到带异常标记的元素结果（通道 0） | `!reset && (io_fromPipeline_0_valid && io_fromPipeline_0_bits_hasException)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 具体类别按真实 exceptionVec_3/4/5/13/19/21 分仓。hasException 不替代异常种类。 |
| VLM-09-L1 | 收到带异常标记的元素结果（通道 1） | `!reset && (io_fromPipeline_1_valid && io_fromPipeline_1_bits_hasException)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 具体类别按真实 exceptionVec_3/4/5/13/19/21 分仓。hasException 不替代异常种类。 |
| VLM-09-L2 | 收到带异常标记的元素结果（通道 2） | `!reset && (io_fromPipeline_2_valid && io_fromPipeline_2_bits_hasException)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 具体类别按真实 exceptionVec_3/4/5/13/19/21 分仓。hasException 不替代异常种类。 |
| VLM-12-L0 | 产生读数据写回（通道 0） | `!reset && (io_uopWriteback_0_valid && io_uopWriteback_0_ready)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 另一写回端口为 1；按掩码策略、vstart、vl 和异常位进一步分类。 |
| VLM-12-L1 | 产生读数据写回（通道 1） | `!reset && (io_uopWriteback_1_valid && io_uopWriteback_1_ready)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 另一写回端口为 1；按掩码策略、vstart、vl 和异常位进一步分类。 |
| VLM-13 | 两个结果同拍写回 | `!reset && (io_uopWriteback_0_valid && io_uopWriteback_0_ready && io_uopWriteback_1_valid && io_uopWriteback_1_ready)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 输出吞吐场景，不宣称两个结果必然同属一条指令。 |
| VLM-14-L0 | 写回受到背压（通道 0） | `!reset && (io_uopWriteback_0_valid && !io_uopWriteback_0_ready)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 保持数据和有效性属于独立协议检查。 |
| VLM-14-L1 | 写回受到背压（通道 1） | `!reset && (io_uopWriteback_1_valid && !io_uopWriteback_1_ready)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 保持数据和有效性属于独立协议检查。 |
| VLM-15-L0 | 带异常的读结果写回（通道 0） | `!reset && (io_uopWriteback_0_valid && io_uopWriteback_0_ready && io_uopWriteback_0_bits_uop_exceptionVec_13)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 此例为读页故障；其余异常类别独立按存在的 exceptionVec 位分仓。 |
| VLM-15-L1 | 带异常的读结果写回（通道 1） | `!reset && (io_uopWriteback_1_valid && io_uopWriteback_1_ready && io_uopWriteback_1_bits_uop_exceptionVec_13)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 此例为读页故障；其余异常类别独立按存在的 exceptionVec 位分仓。 |
| VLM-16-L0 | 向 LSQ 报告完成（通道 0） | `!reset && (io_toLsq_0_valid)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 使用 robidx/uopidx 关联完成，不能用写回数据是否非零代替完成。 |
| VLM-16-L1 | 向 LSQ 报告完成（通道 1） | `!reset && (io_toLsq_1_valid)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 使用 robidx/uopidx 关联完成，不能用写回数据是否非零代替完成。 |
| VLM-17 | 合并缓冲发出低余量提示 | `!reset && (io_toSplit_threshold)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | RTL 门限为空余项 <=6；这是限流提示，不等价于缓冲已满。 |
| VLM-18-L0 | 申请工作项受到背压（通道 0） | `!reset && (io_fromSplit_0_req_valid && !io_fromSplit_0_req_ready)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 端口 1 单独建同类仓。 req.valid && ready 仅表示申请边界握手；redirect 可取消实际分配，不能凭此条件声称条目已建立。 |
| VLM-18-L1 | 申请工作项受到背压（通道 1） | `!reset && (io_fromSplit_1_req_valid && !io_fromSplit_1_req_ready)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 端口 1 单独建同类仓。 req.valid && ready 仅表示申请边界握手；redirect 可取消实际分配，不能凭此条件声称条目已建立。 |
| VLM-19-L0 | 重定向与元素结果同拍（通道 0） | `!reset && (io_redirect_valid && io_fromPipeline_0_valid)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 流水线反馈没有 ROB 标签；本组合不能认定结果正被取消。 |
| VLM-19-L1 | 重定向与元素结果同拍（通道 1） | `!reset && (io_redirect_valid && io_fromPipeline_1_valid)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 流水线反馈没有 ROB 标签；本组合不能认定结果正被取消。 |
| VLM-19-L2 | 重定向与元素结果同拍（通道 2） | `!reset && (io_redirect_valid && io_fromPipeline_2_valid)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 流水线反馈没有 ROB 标签；本组合不能认定结果正被取消。 |
| VLM-20-L0 | 收到附带客户机地址的异常结果（通道 0） | `!reset && (io_fromPipeline_0_valid && io_fromPipeline_0_bits_exceptionVec_21 && io_fromPipeline_0_bits_isForVSnonLeafPTE)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 读客户机页故障与 VS 非叶子页表情形；gpaddr 是模块 IO，可作为检查输入。 |
| VLM-20-L1 | 收到附带客户机地址的异常结果（通道 1） | `!reset && (io_fromPipeline_1_valid && io_fromPipeline_1_bits_exceptionVec_21 && io_fromPipeline_1_bits_isForVSnonLeafPTE)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 读客户机页故障与 VS 非叶子页表情形；gpaddr 是模块 IO，可作为检查输入。 |
| VLM-20-L2 | 收到附带客户机地址的异常结果（通道 2） | `!reset && (io_fromPipeline_2_valid && io_fromPipeline_2_bits_exceptionVec_21 && io_fromPipeline_2_bits_isForVSnonLeafPTE)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 读客户机页故障与 VS 非叶子页表情形；gpaddr 是模块 IO，可作为检查输入。 |
| VLM-21-L0 | 连续地址反馈带拼接偏移（通道 0） | `!reset && (io_fromPipeline_0_valid && io_fromPipeline_0_bits_alignedType == 4 && io_fromPipeline_0_bits_reg_offset != 0)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 用真实结果偏移覆盖头部非对齐的数据落位输入。 |
| VLM-21-L1 | 连续地址反馈带拼接偏移（通道 1） | `!reset && (io_fromPipeline_1_valid && io_fromPipeline_1_bits_alignedType == 4 && io_fromPipeline_1_bits_reg_offset != 0)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 用真实结果偏移覆盖头部非对齐的数据落位输入。 |
| VLM-21-L2 | 连续地址反馈带拼接偏移（通道 2） | `!reset && (io_fromPipeline_2_valid && io_fromPipeline_2_bits_alignedType == 4 && io_fromPipeline_2_bits_reg_offset != 0)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 用真实结果偏移覆盖头部非对齐的数据落位输入。 |
| VLM-22-L0 | 反馈只更新部分字节（通道 0） | `!reset && (io_fromPipeline_0_valid && io_fromPipeline_0_bits_mask != 0 && io_fromPipeline_0_bits_mask != 16'hffff)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 部分有效字节的结果到达，旧数据保留正确性另检。 |
| VLM-22-L1 | 反馈只更新部分字节（通道 1） | `!reset && (io_fromPipeline_1_valid && io_fromPipeline_1_bits_mask != 0 && io_fromPipeline_1_bits_mask != 16'hffff)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 部分有效字节的结果到达，旧数据保留正确性另检。 |
| VLM-22-L2 | 反馈只更新部分字节（通道 2） | `!reset && (io_fromPipeline_2_valid && io_fromPipeline_2_bits_mask != 0 && io_fromPipeline_2_bits_mask != 16'hffff)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 部分有效字节的结果到达，旧数据保留正确性另检。 |
| VLM-23-L0 | 向量读结果要求掩码保留策略（通道 0） | `!reset && (io_uopWriteback_0_valid && io_uopWriteback_0_ready && !io_uopWriteback_0_bits_uop_vpu_vma)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | vma=0 表示未活动元素保留，vma=1 可无关；按两类分仓。 |
| VLM-23-L1 | 向量读结果要求掩码保留策略（通道 1） | `!reset && (io_uopWriteback_1_valid && io_uopWriteback_1_ready && !io_uopWriteback_1_bits_uop_vpu_vma)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | vma=0 表示未活动元素保留，vma=1 可无关；按两类分仓。 |
| VLM-24-L0 | 向量读结果要求尾部保留策略（通道 0） | `!reset && (io_uopWriteback_0_valid && io_uopWriteback_0_ready && !io_uopWriteback_0_bits_uop_vpu_vta)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | vta=0 表示尾部保留，vta=1 可无关；策略正确性由数据检查验证。 |
| VLM-24-L1 | 向量读结果要求尾部保留策略（通道 1） | `!reset && (io_uopWriteback_1_valid && io_uopWriteback_1_ready && !io_uopWriteback_1_bits_uop_vpu_vta)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | vta=0 表示尾部保留，vta=1 可无关；策略正确性由数据检查验证。 |
| VLM-25-L0 | 读结果带非零异常恢复起点（通道 0） | `!reset && (io_uopWriteback_0_valid && io_uopWriteback_0_ready && io_uopWriteback_0_bits_uop_vpu_vstart != 0)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 结果携带非零 vstart，不把它自动解释为一定有异常。 |
| VLM-25-L1 | 读结果带非零异常恢复起点（通道 1） | `!reset && (io_uopWriteback_1_valid && io_uopWriteback_1_ready && io_uopWriteback_1_bits_uop_vpu_vstart != 0)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 结果携带非零 vstart，不把它自动解释为一定有异常。 |

## 片段合并

| 稳定编号 | 通俗事件 | 完整当前 IO condition | 预期行为（独立检查） | 采样与边界 |
|---|---|---|---|---|
| VLM-07-L01 | 两个流水线结果同属一个合并项（通道 0/1） | `!reset && (io_fromPipeline_0_valid && io_fromPipeline_1_valid && io_fromPipeline_0_bits_mBIndex == io_fromPipeline_1_bits_mBIndex)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 同拍合并同一工作项的多个访存片段。端口对 0/2、1/2 同理。 |
| VLM-07-L02 | 两个流水线结果同属一个合并项（通道 0/2） | `!reset && (io_fromPipeline_0_valid && io_fromPipeline_2_valid && io_fromPipeline_0_bits_mBIndex == io_fromPipeline_2_bits_mBIndex)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 同拍合并同一工作项的多个访存片段。端口对 0/2、1/2 同理。 |
| VLM-07-L12 | 两个流水线结果同属一个合并项（通道 1/2） | `!reset && (io_fromPipeline_1_valid && io_fromPipeline_2_valid && io_fromPipeline_1_bits_mBIndex == io_fromPipeline_2_bits_mBIndex)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 同拍合并同一工作项的多个访存片段。端口对 0/2、1/2 同理。 |
| VLM-08-L01 | 两个流水线结果属于不同合并项（通道 0/1） | `!reset && (io_fromPipeline_0_valid && io_fromPipeline_1_valid && io_fromPipeline_0_bits_mBIndex != io_fromPipeline_1_bits_mBIndex)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 同拍处理独立工作项。 |
| VLM-08-L02 | 两个流水线结果属于不同合并项（通道 0/2） | `!reset && (io_fromPipeline_0_valid && io_fromPipeline_2_valid && io_fromPipeline_0_bits_mBIndex != io_fromPipeline_2_bits_mBIndex)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 同拍处理独立工作项。 |
| VLM-08-L12 | 两个流水线结果属于不同合并项（通道 1/2） | `!reset && (io_fromPipeline_1_valid && io_fromPipeline_2_valid && io_fromPipeline_1_bits_mBIndex != io_fromPipeline_2_bits_mBIndex)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 同拍处理独立工作项。 |
| VLM-10-L01 | 两个同工作项结果均带异常（通道 0/1） | `!reset && (io_fromPipeline_0_valid && io_fromPipeline_1_valid && io_fromPipeline_0_bits_mBIndex == io_fromPipeline_1_bits_mBIndex && io_fromPipeline_0_bits_hasException && io_fromPipeline_1_bits_hasException)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 按两个 elemIdx 的大小关系分类，检查应选择较早异常元素。 |
| VLM-10-L02 | 两个同工作项结果均带异常（通道 0/2） | `!reset && (io_fromPipeline_0_valid && io_fromPipeline_2_valid && io_fromPipeline_0_bits_mBIndex == io_fromPipeline_2_bits_mBIndex && io_fromPipeline_0_bits_hasException && io_fromPipeline_2_bits_hasException)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 按两个 elemIdx 的大小关系分类，检查应选择较早异常元素。 |
| VLM-10-L12 | 两个同工作项结果均带异常（通道 1/2） | `!reset && (io_fromPipeline_1_valid && io_fromPipeline_2_valid && io_fromPipeline_1_bits_mBIndex == io_fromPipeline_2_bits_mBIndex && io_fromPipeline_1_bits_hasException && io_fromPipeline_2_bits_hasException)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 按两个 elemIdx 的大小关系分类，检查应选择较早异常元素。 |
| VLM-DATA-L0-W0 | 结果布局大小编码 0（通道 0） | `!reset && (io_fromPipeline_0_valid && io_fromPipeline_0_bits_alignedType == 0)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 只统计输入结果布局，不把内容正确作为命中门控。 |
| VLM-DATA-L0-W1 | 结果布局大小编码 1（通道 0） | `!reset && (io_fromPipeline_0_valid && io_fromPipeline_0_bits_alignedType == 1)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 只统计输入结果布局，不把内容正确作为命中门控。 |
| VLM-DATA-L0-W2 | 结果布局大小编码 2（通道 0） | `!reset && (io_fromPipeline_0_valid && io_fromPipeline_0_bits_alignedType == 2)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 只统计输入结果布局，不把内容正确作为命中门控。 |
| VLM-DATA-L0-W3 | 结果布局大小编码 3（通道 0） | `!reset && (io_fromPipeline_0_valid && io_fromPipeline_0_bits_alignedType == 3)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 只统计输入结果布局，不把内容正确作为命中门控。 |
| VLM-DATA-L0-W4 | 结果布局大小编码 4（通道 0） | `!reset && (io_fromPipeline_0_valid && io_fromPipeline_0_bits_alignedType == 4)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 只统计输入结果布局，不把内容正确作为命中门控。 |
| VLM-DATA-L1-W0 | 结果布局大小编码 0（通道 1） | `!reset && (io_fromPipeline_1_valid && io_fromPipeline_1_bits_alignedType == 0)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 只统计输入结果布局，不把内容正确作为命中门控。 |
| VLM-DATA-L1-W1 | 结果布局大小编码 1（通道 1） | `!reset && (io_fromPipeline_1_valid && io_fromPipeline_1_bits_alignedType == 1)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 只统计输入结果布局，不把内容正确作为命中门控。 |
| VLM-DATA-L1-W2 | 结果布局大小编码 2（通道 1） | `!reset && (io_fromPipeline_1_valid && io_fromPipeline_1_bits_alignedType == 2)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 只统计输入结果布局，不把内容正确作为命中门控。 |
| VLM-DATA-L1-W3 | 结果布局大小编码 3（通道 1） | `!reset && (io_fromPipeline_1_valid && io_fromPipeline_1_bits_alignedType == 3)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 只统计输入结果布局，不把内容正确作为命中门控。 |
| VLM-DATA-L1-W4 | 结果布局大小编码 4（通道 1） | `!reset && (io_fromPipeline_1_valid && io_fromPipeline_1_bits_alignedType == 4)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 只统计输入结果布局，不把内容正确作为命中门控。 |
| VLM-DATA-L2-W0 | 结果布局大小编码 0（通道 2） | `!reset && (io_fromPipeline_2_valid && io_fromPipeline_2_bits_alignedType == 0)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 只统计输入结果布局，不把内容正确作为命中门控。 |
| VLM-DATA-L2-W1 | 结果布局大小编码 1（通道 2） | `!reset && (io_fromPipeline_2_valid && io_fromPipeline_2_bits_alignedType == 1)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 只统计输入结果布局，不把内容正确作为命中门控。 |
| VLM-DATA-L2-W2 | 结果布局大小编码 2（通道 2） | `!reset && (io_fromPipeline_2_valid && io_fromPipeline_2_bits_alignedType == 2)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 只统计输入结果布局，不把内容正确作为命中门控。 |
| VLM-DATA-L2-W3 | 结果布局大小编码 3（通道 2） | `!reset && (io_fromPipeline_2_valid && io_fromPipeline_2_bits_alignedType == 3)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 只统计输入结果布局，不把内容正确作为命中门控。 |
| VLM-DATA-L2-W4 | 结果布局大小编码 4（通道 2） | `!reset && (io_fromPipeline_2_valid && io_fromPipeline_2_bits_alignedType == 4)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 只统计输入结果布局，不把内容正确作为命中门控。 |

## 异常与调试

| 稳定编号 | 通俗事件 | 完整当前 IO condition | 预期行为（独立检查） | 采样与边界 |
|---|---|---|---|---|
| VLM-11-L0-A0 | 收到带触发器动作的元素结果：断点异常 | `!reset && (io_fromPipeline_0_valid && io_fromPipeline_0_bits_trigger == 4'd0)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | TriggerAction 0=断点异常、1=调试模式、15=无动作；trace 2/3/4 在当前生成路径无来源，不进正向分母。 |
| VLM-11-L1-A0 | 收到带触发器动作的元素结果：断点异常 | `!reset && (io_fromPipeline_1_valid && io_fromPipeline_1_bits_trigger == 4'd0)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | TriggerAction 0=断点异常、1=调试模式、15=无动作；trace 2/3/4 在当前生成路径无来源，不进正向分母。 |
| VLM-11-L2-A0 | 收到带触发器动作的元素结果：断点异常 | `!reset && (io_fromPipeline_2_valid && io_fromPipeline_2_bits_trigger == 4'd0)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | TriggerAction 0=断点异常、1=调试模式、15=无动作；trace 2/3/4 在当前生成路径无来源，不进正向分母。 |
| VLM-11-L0-A1 | 收到带触发器动作的元素结果：进入调试模式 | `!reset && (io_fromPipeline_0_valid && io_fromPipeline_0_bits_trigger == 4'd1)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | TriggerAction 0=断点异常、1=调试模式、15=无动作；trace 2/3/4 在当前生成路径无来源，不进正向分母。 |
| VLM-11-L1-A1 | 收到带触发器动作的元素结果：进入调试模式 | `!reset && (io_fromPipeline_1_valid && io_fromPipeline_1_bits_trigger == 4'd1)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | TriggerAction 0=断点异常、1=调试模式、15=无动作；trace 2/3/4 在当前生成路径无来源，不进正向分母。 |
| VLM-11-L2-A1 | 收到带触发器动作的元素结果：进入调试模式 | `!reset && (io_fromPipeline_2_valid && io_fromPipeline_2_bits_trigger == 4'd1)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | TriggerAction 0=断点异常、1=调试模式、15=无动作；trace 2/3/4 在当前生成路径无来源，不进正向分母。 |
| VLM-11-L0-A15 | 收到无触发器动作的元素结果 | `!reset && (io_fromPipeline_0_valid && io_fromPipeline_0_bits_trigger == 4'd15)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | TriggerAction 0=断点异常、1=调试模式、15=无动作；trace 2/3/4 在当前生成路径无来源，不进正向分母。 |
| VLM-11-L1-A15 | 收到无触发器动作的元素结果 | `!reset && (io_fromPipeline_1_valid && io_fromPipeline_1_bits_trigger == 4'd15)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | TriggerAction 0=断点异常、1=调试模式、15=无动作；trace 2/3/4 在当前生成路径无来源，不进正向分母。 |
| VLM-11-L2-A15 | 收到无触发器动作的元素结果 | `!reset && (io_fromPipeline_2_valid && io_fromPipeline_2_bits_trigger == 4'd15)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | TriggerAction 0=断点异常、1=调试模式、15=无动作；trace 2/3/4 在当前生成路径无来源，不进正向分母。 |
| VLM-EXIN-L0-B3 | 元素反馈带异常：断点（通道 0） | `!reset && (io_fromPipeline_0_valid && io_fromPipeline_0_bits_exceptionVec_3)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 异常位含义见 ExceptionNO；位 3 是断点异常，19 为硬件错误，21/23 为读/写客户机页故障。 |
| VLM-EXIN-L0-B4 | 元素反馈带异常：读地址未对齐（通道 0） | `!reset && (io_fromPipeline_0_valid && io_fromPipeline_0_bits_exceptionVec_4)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 异常位含义见 ExceptionNO；位 3 是断点异常，19 为硬件错误，21/23 为读/写客户机页故障。 |
| VLM-EXIN-L0-B5 | 元素反馈带异常：读访问故障（通道 0） | `!reset && (io_fromPipeline_0_valid && io_fromPipeline_0_bits_exceptionVec_5)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 异常位含义见 ExceptionNO；位 3 是断点异常，19 为硬件错误，21/23 为读/写客户机页故障。 |
| VLM-EXIN-L0-B13 | 元素反馈带异常：读页故障（通道 0） | `!reset && (io_fromPipeline_0_valid && io_fromPipeline_0_bits_exceptionVec_13)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 异常位含义见 ExceptionNO；位 3 是断点异常，19 为硬件错误，21/23 为读/写客户机页故障。 |
| VLM-EXIN-L0-B19 | 元素反馈带异常：硬件错误（通道 0） | `!reset && (io_fromPipeline_0_valid && io_fromPipeline_0_bits_exceptionVec_19)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 异常位含义见 ExceptionNO；位 3 是断点异常，19 为硬件错误，21/23 为读/写客户机页故障。 |
| VLM-EXIN-L0-B21 | 元素反馈带异常：读客户机页故障（通道 0） | `!reset && (io_fromPipeline_0_valid && io_fromPipeline_0_bits_exceptionVec_21)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 异常位含义见 ExceptionNO；位 3 是断点异常，19 为硬件错误，21/23 为读/写客户机页故障。 |
| VLM-EXIN-L1-B3 | 元素反馈带异常：断点（通道 1） | `!reset && (io_fromPipeline_1_valid && io_fromPipeline_1_bits_exceptionVec_3)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 异常位含义见 ExceptionNO；位 3 是断点异常，19 为硬件错误，21/23 为读/写客户机页故障。 |
| VLM-EXIN-L1-B4 | 元素反馈带异常：读地址未对齐（通道 1） | `!reset && (io_fromPipeline_1_valid && io_fromPipeline_1_bits_exceptionVec_4)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 异常位含义见 ExceptionNO；位 3 是断点异常，19 为硬件错误，21/23 为读/写客户机页故障。 |
| VLM-EXIN-L1-B5 | 元素反馈带异常：读访问故障（通道 1） | `!reset && (io_fromPipeline_1_valid && io_fromPipeline_1_bits_exceptionVec_5)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 异常位含义见 ExceptionNO；位 3 是断点异常，19 为硬件错误，21/23 为读/写客户机页故障。 |
| VLM-EXIN-L1-B13 | 元素反馈带异常：读页故障（通道 1） | `!reset && (io_fromPipeline_1_valid && io_fromPipeline_1_bits_exceptionVec_13)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 异常位含义见 ExceptionNO；位 3 是断点异常，19 为硬件错误，21/23 为读/写客户机页故障。 |
| VLM-EXIN-L1-B19 | 元素反馈带异常：硬件错误（通道 1） | `!reset && (io_fromPipeline_1_valid && io_fromPipeline_1_bits_exceptionVec_19)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 异常位含义见 ExceptionNO；位 3 是断点异常，19 为硬件错误，21/23 为读/写客户机页故障。 |
| VLM-EXIN-L1-B21 | 元素反馈带异常：读客户机页故障（通道 1） | `!reset && (io_fromPipeline_1_valid && io_fromPipeline_1_bits_exceptionVec_21)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 异常位含义见 ExceptionNO；位 3 是断点异常，19 为硬件错误，21/23 为读/写客户机页故障。 |
| VLM-EXIN-L2-B3 | 元素反馈带异常：断点（通道 2） | `!reset && (io_fromPipeline_2_valid && io_fromPipeline_2_bits_exceptionVec_3)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 异常位含义见 ExceptionNO；位 3 是断点异常，19 为硬件错误，21/23 为读/写客户机页故障。 |
| VLM-EXIN-L2-B4 | 元素反馈带异常：读地址未对齐（通道 2） | `!reset && (io_fromPipeline_2_valid && io_fromPipeline_2_bits_exceptionVec_4)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 异常位含义见 ExceptionNO；位 3 是断点异常，19 为硬件错误，21/23 为读/写客户机页故障。 |
| VLM-EXIN-L2-B5 | 元素反馈带异常：读访问故障（通道 2） | `!reset && (io_fromPipeline_2_valid && io_fromPipeline_2_bits_exceptionVec_5)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 异常位含义见 ExceptionNO；位 3 是断点异常，19 为硬件错误，21/23 为读/写客户机页故障。 |
| VLM-EXIN-L2-B13 | 元素反馈带异常：读页故障（通道 2） | `!reset && (io_fromPipeline_2_valid && io_fromPipeline_2_bits_exceptionVec_13)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 异常位含义见 ExceptionNO；位 3 是断点异常，19 为硬件错误，21/23 为读/写客户机页故障。 |
| VLM-EXIN-L2-B19 | 元素反馈带异常：硬件错误（通道 2） | `!reset && (io_fromPipeline_2_valid && io_fromPipeline_2_bits_exceptionVec_19)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 异常位含义见 ExceptionNO；位 3 是断点异常，19 为硬件错误，21/23 为读/写客户机页故障。 |
| VLM-EXIN-L2-B21 | 元素反馈带异常：读客户机页故障（通道 2） | `!reset && (io_fromPipeline_2_valid && io_fromPipeline_2_bits_exceptionVec_21)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 异常位含义见 ExceptionNO；位 3 是断点异常，19 为硬件错误，21/23 为读/写客户机页故障。 |
| VLM-EXOUT-L0-B3 | 写回异常：断点（通道 0） | `!reset && (io_uopWriteback_0_valid && io_uopWriteback_0_ready && io_uopWriteback_0_bits_uop_exceptionVec_3)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 输出事件单独统计，不与原始异常输入要求同拍。 |
| VLM-EXOUT-L0-B4 | 写回异常：读地址未对齐（通道 0） | `!reset && (io_uopWriteback_0_valid && io_uopWriteback_0_ready && io_uopWriteback_0_bits_uop_exceptionVec_4)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 输出事件单独统计，不与原始异常输入要求同拍。 |
| VLM-EXOUT-L0-B5 | 写回异常：读访问故障（通道 0） | `!reset && (io_uopWriteback_0_valid && io_uopWriteback_0_ready && io_uopWriteback_0_bits_uop_exceptionVec_5)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 输出事件单独统计，不与原始异常输入要求同拍。 |
| VLM-EXOUT-L0-B19 | 写回异常：硬件错误（通道 0） | `!reset && (io_uopWriteback_0_valid && io_uopWriteback_0_ready && io_uopWriteback_0_bits_uop_exceptionVec_19)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 输出事件单独统计，不与原始异常输入要求同拍。 |
| VLM-EXOUT-L0-B21 | 写回异常：读客户机页故障（通道 0） | `!reset && (io_uopWriteback_0_valid && io_uopWriteback_0_ready && io_uopWriteback_0_bits_uop_exceptionVec_21)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 输出事件单独统计，不与原始异常输入要求同拍。 |
| VLM-EXOUT-L1-B3 | 写回异常：断点（通道 1） | `!reset && (io_uopWriteback_1_valid && io_uopWriteback_1_ready && io_uopWriteback_1_bits_uop_exceptionVec_3)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 输出事件单独统计，不与原始异常输入要求同拍。 |
| VLM-EXOUT-L1-B4 | 写回异常：读地址未对齐（通道 1） | `!reset && (io_uopWriteback_1_valid && io_uopWriteback_1_ready && io_uopWriteback_1_bits_uop_exceptionVec_4)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 输出事件单独统计，不与原始异常输入要求同拍。 |
| VLM-EXOUT-L1-B5 | 写回异常：读访问故障（通道 1） | `!reset && (io_uopWriteback_1_valid && io_uopWriteback_1_ready && io_uopWriteback_1_bits_uop_exceptionVec_5)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 输出事件单独统计，不与原始异常输入要求同拍。 |
| VLM-EXOUT-L1-B19 | 写回异常：硬件错误（通道 1） | `!reset && (io_uopWriteback_1_valid && io_uopWriteback_1_ready && io_uopWriteback_1_bits_uop_exceptionVec_19)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 输出事件单独统计，不与原始异常输入要求同拍。 |
| VLM-EXOUT-L1-B21 | 写回异常：读客户机页故障（通道 1） | `!reset && (io_uopWriteback_1_valid && io_uopWriteback_1_ready && io_uopWriteback_1_bits_uop_exceptionVec_21)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 输出事件单独统计，不与原始异常输入要求同拍。 |

## 结果与策略

| 稳定编号 | 通俗事件 | 完整当前 IO condition | 预期行为（独立检查） | 采样与边界 |
|---|---|---|---|---|
| VLM-vma-L0-0 | 写回 vma=0（通道 0） | `!reset && (io_uopWriteback_0_valid && io_uopWriteback_0_ready && io_uopWriteback_0_bits_uop_vpu_vma == 0)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 0 为保留未活动/尾部元素；1 为允许无关。 |
| VLM-vma-L0-1 | 写回 vma=1（通道 0） | `!reset && (io_uopWriteback_0_valid && io_uopWriteback_0_ready && io_uopWriteback_0_bits_uop_vpu_vma == 1)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 0 为保留未活动/尾部元素；1 为允许无关。 |
| VLM-vta-L0-0 | 写回 vta=0（通道 0） | `!reset && (io_uopWriteback_0_valid && io_uopWriteback_0_ready && io_uopWriteback_0_bits_uop_vpu_vta == 0)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 0 为保留未活动/尾部元素；1 为允许无关。 |
| VLM-vta-L0-1 | 写回 vta=1（通道 0） | `!reset && (io_uopWriteback_0_valid && io_uopWriteback_0_ready && io_uopWriteback_0_bits_uop_vpu_vta == 1)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 0 为保留未活动/尾部元素；1 为允许无关。 |
| VLM-vma-L1-0 | 写回 vma=0（通道 1） | `!reset && (io_uopWriteback_1_valid && io_uopWriteback_1_ready && io_uopWriteback_1_bits_uop_vpu_vma == 0)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 0 为保留未活动/尾部元素；1 为允许无关。 |
| VLM-vma-L1-1 | 写回 vma=1（通道 1） | `!reset && (io_uopWriteback_1_valid && io_uopWriteback_1_ready && io_uopWriteback_1_bits_uop_vpu_vma == 1)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 0 为保留未活动/尾部元素；1 为允许无关。 |
| VLM-vta-L1-0 | 写回 vta=0（通道 1） | `!reset && (io_uopWriteback_1_valid && io_uopWriteback_1_ready && io_uopWriteback_1_bits_uop_vpu_vta == 0)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 0 为保留未活动/尾部元素；1 为允许无关。 |
| VLM-vta-L1-1 | 写回 vta=1（通道 1） | `!reset && (io_uopWriteback_1_valid && io_uopWriteback_1_ready && io_uopWriteback_1_bits_uop_vpu_vta == 1)` | 检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。 | 0 为保留未活动/尾部元素；1 为允许无关。 |

## 排除项与 review 状态


不使用历史采样辅助状态建立正式条件。需要“先发生 A、再发生 B 且同事务”的正确性目标交由独立 checker；当前 IO 不足时，不把并发相关当作原目标已覆盖。本轮 module_infrastructure 已完成独立静态复查并修正记录的问题，结论见 ../module_review_special.md。未运行仿真，不声称已命中。

## 完整真实 IO 清单

| 信号 | 方向 | 位宽 |
|---|---|---|
| `clock` | input | `1` |
| `reset` | input | `1` |
| `io_redirect_valid` | input | `1` |
| `io_redirect_bits_robIdx_flag` | input | `1` |
| `io_redirect_bits_robIdx_value` | input | `[7:0]` |
| `io_redirect_bits_level` | input | `1` |
| `io_fromPipeline_0_valid` | input | `1` |
| `io_fromPipeline_0_bits_mBIndex` | input | `[3:0]` |
| `io_fromPipeline_0_bits_trigger` | input | `[3:0]` |
| `io_fromPipeline_0_bits_exceptionVec_3` | input | `1` |
| `io_fromPipeline_0_bits_exceptionVec_4` | input | `1` |
| `io_fromPipeline_0_bits_exceptionVec_5` | input | `1` |
| `io_fromPipeline_0_bits_exceptionVec_13` | input | `1` |
| `io_fromPipeline_0_bits_exceptionVec_19` | input | `1` |
| `io_fromPipeline_0_bits_exceptionVec_21` | input | `1` |
| `io_fromPipeline_0_bits_hasException` | input | `1` |
| `io_fromPipeline_0_bits_vaddr` | input | `[63:0]` |
| `io_fromPipeline_0_bits_vaNeedExt` | input | `1` |
| `io_fromPipeline_0_bits_gpaddr` | input | `[63:0]` |
| `io_fromPipeline_0_bits_isForVSnonLeafPTE` | input | `1` |
| `io_fromPipeline_0_bits_vstart` | input | `[7:0]` |
| `io_fromPipeline_0_bits_vecTriggerMask` | input | `[15:0]` |
| `io_fromPipeline_0_bits_elemIdx` | input | `[7:0]` |
| `io_fromPipeline_0_bits_mask` | input | `[15:0]` |
| `io_fromPipeline_0_bits_alignedType` | input | `[2:0]` |
| `io_fromPipeline_0_bits_reg_offset` | input | `[3:0]` |
| `io_fromPipeline_0_bits_elemIdxInsideVd` | input | `[7:0]` |
| `io_fromPipeline_0_bits_vecdata` | input | `[127:0]` |
| `io_fromPipeline_1_valid` | input | `1` |
| `io_fromPipeline_1_bits_mBIndex` | input | `[3:0]` |
| `io_fromPipeline_1_bits_trigger` | input | `[3:0]` |
| `io_fromPipeline_1_bits_exceptionVec_3` | input | `1` |
| `io_fromPipeline_1_bits_exceptionVec_4` | input | `1` |
| `io_fromPipeline_1_bits_exceptionVec_5` | input | `1` |
| `io_fromPipeline_1_bits_exceptionVec_13` | input | `1` |
| `io_fromPipeline_1_bits_exceptionVec_19` | input | `1` |
| `io_fromPipeline_1_bits_exceptionVec_21` | input | `1` |
| `io_fromPipeline_1_bits_hasException` | input | `1` |
| `io_fromPipeline_1_bits_vaddr` | input | `[63:0]` |
| `io_fromPipeline_1_bits_vaNeedExt` | input | `1` |
| `io_fromPipeline_1_bits_gpaddr` | input | `[63:0]` |
| `io_fromPipeline_1_bits_isForVSnonLeafPTE` | input | `1` |
| `io_fromPipeline_1_bits_vstart` | input | `[7:0]` |
| `io_fromPipeline_1_bits_vecTriggerMask` | input | `[15:0]` |
| `io_fromPipeline_1_bits_elemIdx` | input | `[7:0]` |
| `io_fromPipeline_1_bits_mask` | input | `[15:0]` |
| `io_fromPipeline_1_bits_alignedType` | input | `[2:0]` |
| `io_fromPipeline_1_bits_reg_offset` | input | `[3:0]` |
| `io_fromPipeline_1_bits_elemIdxInsideVd` | input | `[7:0]` |
| `io_fromPipeline_1_bits_vecdata` | input | `[127:0]` |
| `io_fromPipeline_2_valid` | input | `1` |
| `io_fromPipeline_2_bits_mBIndex` | input | `[3:0]` |
| `io_fromPipeline_2_bits_trigger` | input | `[3:0]` |
| `io_fromPipeline_2_bits_exceptionVec_3` | input | `1` |
| `io_fromPipeline_2_bits_exceptionVec_4` | input | `1` |
| `io_fromPipeline_2_bits_exceptionVec_5` | input | `1` |
| `io_fromPipeline_2_bits_exceptionVec_13` | input | `1` |
| `io_fromPipeline_2_bits_exceptionVec_19` | input | `1` |
| `io_fromPipeline_2_bits_exceptionVec_21` | input | `1` |
| `io_fromPipeline_2_bits_hasException` | input | `1` |
| `io_fromPipeline_2_bits_vaddr` | input | `[63:0]` |
| `io_fromPipeline_2_bits_vaNeedExt` | input | `1` |
| `io_fromPipeline_2_bits_gpaddr` | input | `[63:0]` |
| `io_fromPipeline_2_bits_isForVSnonLeafPTE` | input | `1` |
| `io_fromPipeline_2_bits_vstart` | input | `[7:0]` |
| `io_fromPipeline_2_bits_vecTriggerMask` | input | `[15:0]` |
| `io_fromPipeline_2_bits_elemIdx` | input | `[7:0]` |
| `io_fromPipeline_2_bits_mask` | input | `[15:0]` |
| `io_fromPipeline_2_bits_alignedType` | input | `[2:0]` |
| `io_fromPipeline_2_bits_reg_offset` | input | `[3:0]` |
| `io_fromPipeline_2_bits_elemIdxInsideVd` | input | `[7:0]` |
| `io_fromPipeline_2_bits_vecdata` | input | `[127:0]` |
| `io_fromSplit_0_req_ready` | output | `1` |
| `io_fromSplit_0_req_valid` | input | `1` |
| `io_fromSplit_0_req_bits_mask` | input | `[15:0]` |
| `io_fromSplit_0_req_bits_vaddr` | input | `[49:0]` |
| `io_fromSplit_0_req_bits_flowNum` | input | `[4:0]` |
| `io_fromSplit_0_req_bits_uop_fuOpType` | input | `[8:0]` |
| `io_fromSplit_0_req_bits_uop_vecWen` | input | `1` |
| `io_fromSplit_0_req_bits_uop_v0Wen` | input | `1` |
| `io_fromSplit_0_req_bits_uop_vlWen` | input | `1` |
| `io_fromSplit_0_req_bits_uop_vpu_vma` | input | `1` |
| `io_fromSplit_0_req_bits_uop_vpu_vta` | input | `1` |
| `io_fromSplit_0_req_bits_uop_vpu_vsew` | input | `[1:0]` |
| `io_fromSplit_0_req_bits_uop_vpu_vlmul` | input | `[2:0]` |
| `io_fromSplit_0_req_bits_uop_vpu_vm` | input | `1` |
| `io_fromSplit_0_req_bits_uop_vpu_vuopIdx` | input | `[6:0]` |
| `io_fromSplit_0_req_bits_uop_vpu_vl` | input | `[7:0]` |
| `io_fromSplit_0_req_bits_uop_vpu_nf` | input | `[2:0]` |
| `io_fromSplit_0_req_bits_uop_vpu_veew` | input | `[1:0]` |
| `io_fromSplit_0_req_bits_uop_uopIdx` | input | `[6:0]` |
| `io_fromSplit_0_req_bits_uop_pdest` | input | `[7:0]` |
| `io_fromSplit_0_req_bits_uop_robIdx_flag` | input | `1` |
| `io_fromSplit_0_req_bits_uop_robIdx_value` | input | `[7:0]` |
| `io_fromSplit_0_req_bits_data` | input | `[127:0]` |
| `io_fromSplit_0_req_bits_vdIdx` | input | `[2:0]` |
| `io_fromSplit_0_req_bits_fof` | input | `1` |
| `io_fromSplit_0_req_bits_vlmax` | input | `[7:0]` |
| `io_fromSplit_0_resp_valid` | output | `1` |
| `io_fromSplit_0_resp_bits_mBIndex` | output | `[3:0]` |
| `io_fromSplit_1_req_ready` | output | `1` |
| `io_fromSplit_1_req_valid` | input | `1` |
| `io_fromSplit_1_req_bits_mask` | input | `[15:0]` |
| `io_fromSplit_1_req_bits_vaddr` | input | `[49:0]` |
| `io_fromSplit_1_req_bits_flowNum` | input | `[4:0]` |
| `io_fromSplit_1_req_bits_uop_fuOpType` | input | `[8:0]` |
| `io_fromSplit_1_req_bits_uop_vecWen` | input | `1` |
| `io_fromSplit_1_req_bits_uop_v0Wen` | input | `1` |
| `io_fromSplit_1_req_bits_uop_vlWen` | input | `1` |
| `io_fromSplit_1_req_bits_uop_vpu_vma` | input | `1` |
| `io_fromSplit_1_req_bits_uop_vpu_vta` | input | `1` |
| `io_fromSplit_1_req_bits_uop_vpu_vsew` | input | `[1:0]` |
| `io_fromSplit_1_req_bits_uop_vpu_vlmul` | input | `[2:0]` |
| `io_fromSplit_1_req_bits_uop_vpu_vm` | input | `1` |
| `io_fromSplit_1_req_bits_uop_vpu_vuopIdx` | input | `[6:0]` |
| `io_fromSplit_1_req_bits_uop_vpu_vl` | input | `[7:0]` |
| `io_fromSplit_1_req_bits_uop_vpu_nf` | input | `[2:0]` |
| `io_fromSplit_1_req_bits_uop_vpu_veew` | input | `[1:0]` |
| `io_fromSplit_1_req_bits_uop_uopIdx` | input | `[6:0]` |
| `io_fromSplit_1_req_bits_uop_pdest` | input | `[7:0]` |
| `io_fromSplit_1_req_bits_uop_robIdx_flag` | input | `1` |
| `io_fromSplit_1_req_bits_uop_robIdx_value` | input | `[7:0]` |
| `io_fromSplit_1_req_bits_data` | input | `[127:0]` |
| `io_fromSplit_1_req_bits_vdIdx` | input | `[2:0]` |
| `io_fromSplit_1_req_bits_fof` | input | `1` |
| `io_fromSplit_1_req_bits_vlmax` | input | `[7:0]` |
| `io_fromSplit_1_resp_valid` | output | `1` |
| `io_fromSplit_1_resp_bits_mBIndex` | output | `[3:0]` |
| `io_uopWriteback_0_ready` | input | `1` |
| `io_uopWriteback_0_valid` | output | `1` |
| `io_uopWriteback_0_bits_uop_exceptionVec_3` | output | `1` |
| `io_uopWriteback_0_bits_uop_exceptionVec_4` | output | `1` |
| `io_uopWriteback_0_bits_uop_exceptionVec_5` | output | `1` |
| `io_uopWriteback_0_bits_uop_exceptionVec_13` | output | `1` |
| `io_uopWriteback_0_bits_uop_exceptionVec_19` | output | `1` |
| `io_uopWriteback_0_bits_uop_exceptionVec_21` | output | `1` |
| `io_uopWriteback_0_bits_uop_trigger` | output | `[3:0]` |
| `io_uopWriteback_0_bits_uop_fuOpType` | output | `[8:0]` |
| `io_uopWriteback_0_bits_uop_vecWen` | output | `1` |
| `io_uopWriteback_0_bits_uop_v0Wen` | output | `1` |
| `io_uopWriteback_0_bits_uop_vlWen` | output | `1` |
| `io_uopWriteback_0_bits_uop_flushPipe` | output | `1` |
| `io_uopWriteback_0_bits_uop_vpu_vma` | output | `1` |
| `io_uopWriteback_0_bits_uop_vpu_vta` | output | `1` |
| `io_uopWriteback_0_bits_uop_vpu_vsew` | output | `[1:0]` |
| `io_uopWriteback_0_bits_uop_vpu_vlmul` | output | `[2:0]` |
| `io_uopWriteback_0_bits_uop_vpu_vm` | output | `1` |
| `io_uopWriteback_0_bits_uop_vpu_vstart` | output | `[7:0]` |
| `io_uopWriteback_0_bits_uop_vpu_vuopIdx` | output | `[6:0]` |
| `io_uopWriteback_0_bits_uop_vpu_vmask` | output | `[127:0]` |
| `io_uopWriteback_0_bits_uop_vpu_vl` | output | `[7:0]` |
| `io_uopWriteback_0_bits_uop_vpu_nf` | output | `[2:0]` |
| `io_uopWriteback_0_bits_uop_vpu_veew` | output | `[1:0]` |
| `io_uopWriteback_0_bits_uop_pdest` | output | `[7:0]` |
| `io_uopWriteback_0_bits_uop_robIdx_flag` | output | `1` |
| `io_uopWriteback_0_bits_uop_robIdx_value` | output | `[7:0]` |
| `io_uopWriteback_0_bits_uop_replayInst` | output | `1` |
| `io_uopWriteback_0_bits_data` | output | `[127:0]` |
| `io_uopWriteback_0_bits_vdIdxInField` | output | `[2:0]` |
| `io_uopWriteback_1_ready` | input | `1` |
| `io_uopWriteback_1_valid` | output | `1` |
| `io_uopWriteback_1_bits_uop_exceptionVec_3` | output | `1` |
| `io_uopWriteback_1_bits_uop_exceptionVec_4` | output | `1` |
| `io_uopWriteback_1_bits_uop_exceptionVec_5` | output | `1` |
| `io_uopWriteback_1_bits_uop_exceptionVec_13` | output | `1` |
| `io_uopWriteback_1_bits_uop_exceptionVec_19` | output | `1` |
| `io_uopWriteback_1_bits_uop_exceptionVec_21` | output | `1` |
| `io_uopWriteback_1_bits_uop_trigger` | output | `[3:0]` |
| `io_uopWriteback_1_bits_uop_fuOpType` | output | `[8:0]` |
| `io_uopWriteback_1_bits_uop_vecWen` | output | `1` |
| `io_uopWriteback_1_bits_uop_v0Wen` | output | `1` |
| `io_uopWriteback_1_bits_uop_vlWen` | output | `1` |
| `io_uopWriteback_1_bits_uop_flushPipe` | output | `1` |
| `io_uopWriteback_1_bits_uop_vpu_vma` | output | `1` |
| `io_uopWriteback_1_bits_uop_vpu_vta` | output | `1` |
| `io_uopWriteback_1_bits_uop_vpu_vsew` | output | `[1:0]` |
| `io_uopWriteback_1_bits_uop_vpu_vlmul` | output | `[2:0]` |
| `io_uopWriteback_1_bits_uop_vpu_vm` | output | `1` |
| `io_uopWriteback_1_bits_uop_vpu_vstart` | output | `[7:0]` |
| `io_uopWriteback_1_bits_uop_vpu_vuopIdx` | output | `[6:0]` |
| `io_uopWriteback_1_bits_uop_vpu_vmask` | output | `[127:0]` |
| `io_uopWriteback_1_bits_uop_vpu_vl` | output | `[7:0]` |
| `io_uopWriteback_1_bits_uop_vpu_nf` | output | `[2:0]` |
| `io_uopWriteback_1_bits_uop_vpu_veew` | output | `[1:0]` |
| `io_uopWriteback_1_bits_uop_pdest` | output | `[7:0]` |
| `io_uopWriteback_1_bits_uop_robIdx_flag` | output | `1` |
| `io_uopWriteback_1_bits_uop_robIdx_value` | output | `[7:0]` |
| `io_uopWriteback_1_bits_uop_replayInst` | output | `1` |
| `io_uopWriteback_1_bits_data` | output | `[127:0]` |
| `io_uopWriteback_1_bits_vdIdxInField` | output | `[2:0]` |
| `io_toSplit_threshold` | output | `1` |
| `io_toLsq_0_valid` | output | `1` |
| `io_toLsq_0_bits_robidx_flag` | output | `1` |
| `io_toLsq_0_bits_robidx_value` | output | `[7:0]` |
| `io_toLsq_0_bits_uopidx` | output | `[6:0]` |
| `io_toLsq_0_bits_vaddr` | output | `[63:0]` |
| `io_toLsq_0_bits_vaNeedExt` | output | `1` |
| `io_toLsq_0_bits_gpaddr` | output | `[63:0]` |
| `io_toLsq_0_bits_isForVSnonLeafPTE` | output | `1` |
| `io_toLsq_0_bits_feedback_0` | output | `1` |
| `io_toLsq_0_bits_vl` | output | `[7:0]` |
| `io_toLsq_0_bits_exceptionVec_3` | output | `1` |
| `io_toLsq_0_bits_exceptionVec_4` | output | `1` |
| `io_toLsq_0_bits_exceptionVec_5` | output | `1` |
| `io_toLsq_0_bits_exceptionVec_13` | output | `1` |
| `io_toLsq_0_bits_exceptionVec_19` | output | `1` |
| `io_toLsq_0_bits_exceptionVec_21` | output | `1` |
| `io_toLsq_1_valid` | output | `1` |
| `io_toLsq_1_bits_robidx_flag` | output | `1` |
| `io_toLsq_1_bits_robidx_value` | output | `[7:0]` |
| `io_toLsq_1_bits_uopidx` | output | `[6:0]` |
| `io_toLsq_1_bits_vaddr` | output | `[63:0]` |
| `io_toLsq_1_bits_vaNeedExt` | output | `1` |
| `io_toLsq_1_bits_gpaddr` | output | `[63:0]` |
| `io_toLsq_1_bits_isForVSnonLeafPTE` | output | `1` |
| `io_toLsq_1_bits_feedback_0` | output | `1` |
| `io_toLsq_1_bits_vl` | output | `[7:0]` |
| `io_toLsq_1_bits_exceptionVec_3` | output | `1` |
| `io_toLsq_1_bits_exceptionVec_4` | output | `1` |
| `io_toLsq_1_bits_exceptionVec_5` | output | `1` |
| `io_toLsq_1_bits_exceptionVec_13` | output | `1` |
| `io_toLsq_1_bits_exceptionVec_19` | output | `1` |
| `io_toLsq_1_bits_exceptionVec_21` | output | `1` |

## 独立复查与统一采样门控

本文件的正式条件在 `MemBlock.clock` 上升沿更新前采样；`MemBlock.reset==0` 且当前观察实例的 `reset==0`，参与表达式的端口没有 X/Z 时才记录。多实例分别采集，当前 IO 事件不解释为未记录的历史过程。

[本模块独立复查记录](../module_review_special.md)。当前有效/排除条目以正式 catalog 和最终汇总为准；复查记录中的数量保留各轮核验时点。
