# VSMergeBufferImp 一级模块 IO 特性分析

版本：V2；分支：`mem_ut_uvm_v2`；核验日期：2026-11-29。

汇总写片段完成与异常；未完成的片段通过部分重放反馈重试，完成后通知后端及 LSQ。

## 来源与真实边界

- Scala 主要依据：`src/main/scala/xiangshan/mem/vector/VMergeBuffer.scala:64,499`。
- 生成 Verilog 准则：`build/rtl/VSMergeBufferImp.sv:58`。SHA-256：`017c6eba971e978ad501deb34e30019f8f80e5fa06aba7c9787843b25a08e5f0`。
- MemBlock 真实一级实例：`MemBlock.inner_vsMergeBuffer_0`（`build/rtl/MemBlock.sv:17826`）、`MemBlock.inner_vsMergeBuffer_1`（`build/rtl/MemBlock.sv:18084`）。
- 不展开模块内部二级实例。端口方向和位宽以文末完整清单为准。

## 采样、术语与合法边界

所有正式条件只使用本模块本拍 IO，统一在模块 clock 上升沿读取更新前值；每条 active condition 已包含 `!reset`。未知值不作为命中。接收事件使用真实 valid 与 ready；没有 ready 的通道只用 valid。每条条件命中只说明所命名事件发生，不能代替数据、顺序、异常优先级正确性检查。

微操作是一份执行工作；片段是其中一次访存；mBIndex 标记合并项。VL 是有效元素数量，vstart 是起始元素位置，EEW 是内存或索引元素宽度，SEW 是数据元素宽度，LMUL 是寄存器组倍率。掩码控制元素是否参与。FOF 为首故障语义：后续元素故障可缩短 VL，首个应报告异常仍需异常处理。预取是提前请求可能要使用的缓存行，不是完成架构 load。

枚举证据：向量操作编码见 `src/main/scala/xiangshan/package.scala:93-145`；地址模式见 `src/main/scala/xiangshan/mem/vector/VecCommon.scala:89-95`；TriggerAction 见 `src/main/scala/xiangshan/Bundle.scala:755-766`（0 断点、1 调试、15 无动作，不能用非零判断动作）；PBMT 见 `src/main/scala/xiangshan/cache/mmu/MMUBundle.scala:435-445`；预取来源见 `src/main/scala/xiangshan/mem/prefetch/L1PrefetchInterface.scala:30-40` 和 `utility/src/main/scala/utility/TLUtils/BusKeyField.scala:24-38`。

合法性限定：不把保留编码、超出寄存器组限制的 NF/LMUL/EEW 组合、违反上游 admission 的输入计入正向覆盖目标。本表分别覆盖可合法出现的分类值，不要求全部分类做笛卡尔交叉。实例内裸索引不能用于跨实例配对。

输入 src_0 为基地址，src_1 为步长或索引向量，src_2 为向量数据/旧目的数据，src_3 为元素掩码，src_4 低 8 位为 VL。依据 `src/main/scala/xiangshan/backend/Bundles.scala:973-978`。

写回 data、vdIdxInField 在 Scala 为 DontCare，虽有端口也不能作为存储数据检查入口。真实存储数据应在 VSSplitImp.vstd 或 Sbuffer 接口观察。

## 接口事件

| 稳定编号 | 通俗事件 | 完整当前 IO condition | 预期行为（独立检查） | 采样与边界 |
|---|---|---|---|---|
| VSM-01 | 向量写合并申请入口握手 | `!reset && (io_fromSplit_0_req_valid && io_fromSplit_0_req_ready)` | 检查片段完成归并、异常归属和部分重放掩码正确，不重复完成。 | 每个实例只有一个分配入口和一个反馈入口。按 flowNum=0/1/>1 分类。 req.valid && ready 仅表示申请边界握手；redirect 可取消实际分配，不能凭此条件声称条目已建立。 |
| VSM-02 | 申请受到背压 | `!reset && (io_fromSplit_0_req_valid && !io_fromSplit_0_req_ready)` | 检查片段完成归并、异常归属和部分重放掩码正确，不重复完成。 | 本拍没有建立新工作项。 req.valid && ready 仅表示申请边界握手；redirect 可取消实际分配，不能凭此条件声称条目已建立。 |
| VSM-03 | 合并申请握手且索引回送有效 | `!reset && (io_fromSplit_0_req_valid && io_fromSplit_0_req_ready && io_fromSplit_0_resp_valid)` | 检查片段完成归并、异常归属和部分重放掩码正确，不重复完成。 | 后续用 mBIndex 关联元素反馈。 req.valid && ready 仅表示申请边界握手；redirect 可取消实际分配，不能凭此条件声称条目已建立。 |
| VSM-04 | 写片段反馈报告 hit=1 | `!reset && (io_fromPipeline_0_valid && io_fromPipeline_0_bits_hit)` | 检查片段完成归并、异常归属和部分重放掩码正确，不重复完成。 | hit 表示地址执行侧反馈成功，可与 hasException 并存；不等于实际已写入 DCache 或主存。 |
| VSM-05 | 收到需要重试的写片段反馈 | `!reset && (io_fromPipeline_0_valid && !io_fromPipeline_0_bits_hit)` | 检查片段完成归并、异常归属和部分重放掩码正确，不重复完成。 | 以 splitIndex 标识未完成片段，形成部分重放掩码。 |
| VSM-06 | 收到写异常 | `!reset && (io_fromPipeline_0_valid && io_fromPipeline_0_bits_hasException)` | 检查片段完成归并、异常归属和部分重放掩码正确，不重复完成。 | 具体按 exceptionVec_3/6/7/15/19/23 分类。 |
| VSM-08 | 向发射侧反馈 hit=1 | `!reset && (io_feedback_0_valid && io_feedback_0_bits_hit)` | 检查片段完成归并、异常归属和部分重放掩码正确，不重复完成。 | 表示本微操作无需该反馈路径部分重放；异常类别独立统计，不把 hit=1 等同无异常完成。 |
| VSM-09 | 部分重放反馈 | `!reset && (io_feedback_0_valid && !io_feedback_0_bits_hit && io_feedback_0_bits_isVecPartReplay && io_feedback_0_bits_vecReplayMask != 0)` | 检查片段完成归并、异常归属和部分重放掩码正确，不重复完成。 | 仅重试未完成片段，vecReplayMbIdx 指向继续保留的合并工作项。 |
| VSM-10 | 写操作向后端写回 | `!reset && (io_uopWriteback_0_valid && io_uopWriteback_0_ready)` | 检查片段完成归并、异常归属和部分重放掩码正确，不重复完成。 | 该写回报告完成与异常；data/vdIdxInField 在 Scala 中为 DontCare，不能作为存储数据验证接口。 |
| VSM-11 | 写回受背压 | `!reset && (io_uopWriteback_0_valid && !io_uopWriteback_0_ready)` | 检查片段完成归并、异常归属和部分重放掩码正确，不重复完成。 | 保持与重定向清除应由独立协议检查验证。 |
| VSM-12 | 写页故障结果写回 | `!reset && (io_uopWriteback_0_valid && io_uopWriteback_0_ready && io_uopWriteback_0_bits_uop_exceptionVec_15)` | 检查片段完成归并、异常归属和部分重放掩码正确，不重复完成。 | 其余异常按存在的 exceptionVec 位分别分仓。 |
| VSM-13 | 向 LSQ 报告微操作完成 | `!reset && (io_toLsq_0_valid)` | 检查片段完成归并、异常归属和部分重放掩码正确，不重复完成。 | 使用 robidx/uopidx 作为完成归属。 |
| VSM-14 | 合并缓冲低余量提示 | `!reset && (io_toSplit_threshold)` | 检查片段完成归并、异常归属和部分重放掩码正确，不重复完成。 | RTL 门限为空余项 <=3，不等于队列满。 |
| VSM-15 | 重定向与结果反馈同拍 | `!reset && (io_redirect_valid && io_fromPipeline_0_valid)` | 检查片段完成归并、异常归属和部分重放掩码正确，不重复完成。 | 没有该反馈对应 ROB 的历史映射时，不把此场景命名为取消该反馈。 |
| VSM-16 | 写客户机页故障且涉及 VS 非叶子页表 | `!reset && (io_fromPipeline_0_valid && io_fromPipeline_0_bits_exceptionVec_23 && io_fromPipeline_0_bits_isForVSnonLeafPTE)` | 检查片段完成归并、异常归属和部分重放掩码正确，不重复完成。 | vaddr/gpaddr/vaNeedExt 均为真实入口，可供异常地址检查。 |
| VSM-17 | 未成功片段带异常 | `!reset && (io_fromPipeline_0_valid && !io_fromPipeline_0_bits_hit && io_fromPipeline_0_bits_hasException)` | 检查片段完成归并、异常归属和部分重放掩码正确，不重复完成。 | 覆盖重试状态与异常输入重叠，不能仅用 hit=0 推断异常。 |
| VSM-18 | 部分重放覆盖多个片段 | `!reset && (io_feedback_0_valid && !io_feedback_0_bits_hit && io_feedback_0_bits_isVecPartReplay && (io_feedback_0_bits_vecReplayMask & (io_feedback_0_bits_vecReplayMask - 16'd1)) != 0)` | 检查片段完成归并、异常归属和部分重放掩码正确，不重复完成。 | 多个未完成片段合成同一重放掩码。 |
| VSM-19 | 结果携带非零恢复起点 | `!reset && (io_uopWriteback_0_valid && io_uopWriteback_0_ready && io_uopWriteback_0_bits_uop_vpu_vstart != 0)` | 检查片段完成归并、异常归属和部分重放掩码正确，不重复完成。 | 非零 vstart 作为输出属性采集，异常类型另按异常位检查。 |

## 异常与调试

| 稳定编号 | 通俗事件 | 完整当前 IO condition | 预期行为（独立检查） | 采样与边界 |
|---|---|---|---|---|
| VSM-07-L0-A0 | 收到触发器动作：断点异常 | `!reset && (io_fromPipeline_0_valid && io_fromPipeline_0_bits_trigger == 4'd0)` | 检查片段完成归并、异常归属和部分重放掩码正确，不重复完成。 | TriggerAction 0=断点异常、1=调试模式、15=无动作；trace 2/3/4 在当前生成路径无来源，不进正向分母。 |
| VSM-07-L0-A1 | 收到触发器动作：进入调试模式 | `!reset && (io_fromPipeline_0_valid && io_fromPipeline_0_bits_trigger == 4'd1)` | 检查片段完成归并、异常归属和部分重放掩码正确，不重复完成。 | TriggerAction 0=断点异常、1=调试模式、15=无动作；trace 2/3/4 在当前生成路径无来源，不进正向分母。 |
| VSM-07-L0-A15 | 收到无触发器动作的反馈 | `!reset && (io_fromPipeline_0_valid && io_fromPipeline_0_bits_trigger == 4'd15)` | 检查片段完成归并、异常归属和部分重放掩码正确，不重复完成。 | TriggerAction 0=断点异常、1=调试模式、15=无动作；trace 2/3/4 在当前生成路径无来源，不进正向分母。 |
| VSM-EXIN-L0-B3 | 元素反馈带异常：断点（通道 0） | `!reset && (io_fromPipeline_0_valid && io_fromPipeline_0_bits_exceptionVec_3)` | 检查片段完成归并、异常归属和部分重放掩码正确，不重复完成。 | 异常位含义见 ExceptionNO；位 3 是断点异常，19 为硬件错误，21/23 为读/写客户机页故障。 |
| VSM-EXIN-L0-B6 | 元素反馈带异常：写地址未对齐（通道 0） | `!reset && (io_fromPipeline_0_valid && io_fromPipeline_0_bits_exceptionVec_6)` | 检查片段完成归并、异常归属和部分重放掩码正确，不重复完成。 | 异常位含义见 ExceptionNO；位 3 是断点异常，19 为硬件错误，21/23 为读/写客户机页故障。 |
| VSM-EXIN-L0-B7 | 元素反馈带异常：写访问故障（通道 0） | `!reset && (io_fromPipeline_0_valid && io_fromPipeline_0_bits_exceptionVec_7)` | 检查片段完成归并、异常归属和部分重放掩码正确，不重复完成。 | 异常位含义见 ExceptionNO；位 3 是断点异常，19 为硬件错误，21/23 为读/写客户机页故障。 |
| VSM-EXIN-L0-B15 | 元素反馈带异常：写页故障（通道 0） | `!reset && (io_fromPipeline_0_valid && io_fromPipeline_0_bits_exceptionVec_15)` | 检查片段完成归并、异常归属和部分重放掩码正确，不重复完成。 | 异常位含义见 ExceptionNO；位 3 是断点异常，19 为硬件错误，21/23 为读/写客户机页故障。 |
| VSM-EXIN-L0-B19 | 元素反馈带异常：硬件错误（通道 0） | `!reset && (io_fromPipeline_0_valid && io_fromPipeline_0_bits_exceptionVec_19)` | 检查片段完成归并、异常归属和部分重放掩码正确，不重复完成。 | 异常位含义见 ExceptionNO；位 3 是断点异常，19 为硬件错误，21/23 为读/写客户机页故障。 |
| VSM-EXIN-L0-B23 | 元素反馈带异常：写客户机页故障（通道 0） | `!reset && (io_fromPipeline_0_valid && io_fromPipeline_0_bits_exceptionVec_23)` | 检查片段完成归并、异常归属和部分重放掩码正确，不重复完成。 | 异常位含义见 ExceptionNO；位 3 是断点异常，19 为硬件错误，21/23 为读/写客户机页故障。 |
| VSM-EXOUT-L0-B3 | 写回异常：断点（通道 0） | `!reset && (io_uopWriteback_0_valid && io_uopWriteback_0_ready && io_uopWriteback_0_bits_uop_exceptionVec_3)` | 检查片段完成归并、异常归属和部分重放掩码正确，不重复完成。 | 输出事件单独统计，不与原始异常输入要求同拍。 |
| VSM-EXOUT-L0-B6 | 写回异常：写地址未对齐（通道 0） | `!reset && (io_uopWriteback_0_valid && io_uopWriteback_0_ready && io_uopWriteback_0_bits_uop_exceptionVec_6)` | 检查片段完成归并、异常归属和部分重放掩码正确，不重复完成。 | 输出事件单独统计，不与原始异常输入要求同拍。 |
| VSM-EXOUT-L0-B7 | 写回异常：写访问故障（通道 0） | `!reset && (io_uopWriteback_0_valid && io_uopWriteback_0_ready && io_uopWriteback_0_bits_uop_exceptionVec_7)` | 检查片段完成归并、异常归属和部分重放掩码正确，不重复完成。 | 输出事件单独统计，不与原始异常输入要求同拍。 |
| VSM-EXOUT-L0-B19 | 写回异常：硬件错误（通道 0） | `!reset && (io_uopWriteback_0_valid && io_uopWriteback_0_ready && io_uopWriteback_0_bits_uop_exceptionVec_19)` | 检查片段完成归并、异常归属和部分重放掩码正确，不重复完成。 | 输出事件单独统计，不与原始异常输入要求同拍。 |
| VSM-EXOUT-L0-B23 | 写回异常：写客户机页故障（通道 0） | `!reset && (io_uopWriteback_0_valid && io_uopWriteback_0_ready && io_uopWriteback_0_bits_uop_exceptionVec_23)` | 检查片段完成归并、异常归属和部分重放掩码正确，不重复完成。 | 输出事件单独统计，不与原始异常输入要求同拍。 |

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
| `io_fromPipeline_0_bits_hit` | input | `1` |
| `io_fromPipeline_0_bits_trigger` | input | `[3:0]` |
| `io_fromPipeline_0_bits_exceptionVec_3` | input | `1` |
| `io_fromPipeline_0_bits_exceptionVec_6` | input | `1` |
| `io_fromPipeline_0_bits_exceptionVec_7` | input | `1` |
| `io_fromPipeline_0_bits_exceptionVec_15` | input | `1` |
| `io_fromPipeline_0_bits_exceptionVec_19` | input | `1` |
| `io_fromPipeline_0_bits_exceptionVec_23` | input | `1` |
| `io_fromPipeline_0_bits_hasException` | input | `1` |
| `io_fromPipeline_0_bits_vaddr` | input | `[63:0]` |
| `io_fromPipeline_0_bits_vaNeedExt` | input | `1` |
| `io_fromPipeline_0_bits_gpaddr` | input | `[63:0]` |
| `io_fromPipeline_0_bits_isForVSnonLeafPTE` | input | `1` |
| `io_fromPipeline_0_bits_vstart` | input | `[7:0]` |
| `io_fromPipeline_0_bits_elemIdx` | input | `[7:0]` |
| `io_fromPipeline_0_bits_mask` | input | `[15:0]` |
| `io_fromPipeline_0_bits_splitIndex` | input | `[4:0]` |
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
| `io_fromSplit_0_req_bits_uop_vpu_vmask` | input | `[127:0]` |
| `io_fromSplit_0_req_bits_uop_vpu_vl` | input | `[7:0]` |
| `io_fromSplit_0_req_bits_uop_vpu_nf` | input | `[2:0]` |
| `io_fromSplit_0_req_bits_uop_vpu_veew` | input | `[1:0]` |
| `io_fromSplit_0_req_bits_uop_uopIdx` | input | `[6:0]` |
| `io_fromSplit_0_req_bits_uop_pdest` | input | `[7:0]` |
| `io_fromSplit_0_req_bits_uop_robIdx_flag` | input | `1` |
| `io_fromSplit_0_req_bits_uop_robIdx_value` | input | `[7:0]` |
| `io_fromSplit_0_req_bits_uop_lqIdx_flag` | input | `1` |
| `io_fromSplit_0_req_bits_uop_lqIdx_value` | input | `[6:0]` |
| `io_fromSplit_0_req_bits_uop_sqIdx_flag` | input | `1` |
| `io_fromSplit_0_req_bits_uop_sqIdx_value` | input | `[5:0]` |
| `io_fromSplit_0_req_bits_vlmax` | input | `[7:0]` |
| `io_fromSplit_0_resp_valid` | output | `1` |
| `io_fromSplit_0_resp_bits_mBIndex` | output | `[3:0]` |
| `io_uopWriteback_0_ready` | input | `1` |
| `io_uopWriteback_0_valid` | output | `1` |
| `io_uopWriteback_0_bits_uop_exceptionVec_3` | output | `1` |
| `io_uopWriteback_0_bits_uop_exceptionVec_6` | output | `1` |
| `io_uopWriteback_0_bits_uop_exceptionVec_7` | output | `1` |
| `io_uopWriteback_0_bits_uop_exceptionVec_15` | output | `1` |
| `io_uopWriteback_0_bits_uop_exceptionVec_19` | output | `1` |
| `io_uopWriteback_0_bits_uop_exceptionVec_23` | output | `1` |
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
| `io_toLsq_0_bits_feedback_1` | output | `1` |
| `io_toLsq_0_bits_exceptionVec_3` | output | `1` |
| `io_toLsq_0_bits_exceptionVec_6` | output | `1` |
| `io_toLsq_0_bits_exceptionVec_7` | output | `1` |
| `io_toLsq_0_bits_exceptionVec_15` | output | `1` |
| `io_toLsq_0_bits_exceptionVec_19` | output | `1` |
| `io_toLsq_0_bits_exceptionVec_23` | output | `1` |
| `io_feedback_0_valid` | output | `1` |
| `io_feedback_0_bits_hit` | output | `1` |
| `io_feedback_0_bits_sqIdx_flag` | output | `1` |
| `io_feedback_0_bits_sqIdx_value` | output | `[5:0]` |
| `io_feedback_0_bits_lqIdx_flag` | output | `1` |
| `io_feedback_0_bits_lqIdx_value` | output | `[6:0]` |
| `io_feedback_0_bits_isVecPartReplay` | output | `1` |
| `io_feedback_0_bits_vecReplayMask` | output | `[15:0]` |
| `io_feedback_0_bits_vecReplayMbIdx` | output | `[3:0]` |

## 独立复查与统一采样门控

本文件的正式条件在 `MemBlock.clock` 上升沿更新前采样；`MemBlock.reset==0` 且当前观察实例的 `reset==0`，参与表达式的端口没有 X/Z 时才记录。多实例分别采集，当前 IO 事件不解释为未记录的历史过程。

[本模块独立复查记录](../module_review_special.md)。当前有效/排除条目以正式 catalog 和最终汇总为准；复查记录中的数量保留各轮核验时点。
