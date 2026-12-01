# VfofBuffer 一级模块 IO 特性分析

版本：V2；分支：`mem_ut_uvm_v2`；核验日期：2026-11-29。

收集非分段 FOF 读的长度反馈，为特殊末尾微操作输出最终 VL。FOF 表示后续元素故障时可以缩短有效长度。

## 来源与真实边界

- Scala 主要依据：`src/main/scala/xiangshan/mem/vector/VfofBuffer.scala:38`。
- 生成 Verilog 准则：`build/rtl/VfofBuffer.sv:58`。SHA-256：`789650285b845a74983d6725b6f69c3fb53183f191b83d8aaf2ed3086d727520`。
- MemBlock 真实一级实例：`MemBlock.inner_vfofBuffer`（`build/rtl/MemBlock.sv:18617`）。
- 不展开模块内部二级实例。端口方向和位宽以文末完整清单为准。

## 采样、术语与合法边界

所有正式条件只使用本模块本拍 IO，统一在模块 clock 上升沿读取更新前值；每条 active condition 已包含 `!reset`。未知值不作为命中。接收事件使用真实 valid 与 ready；没有 ready 的通道只用 valid。每条条件命中只说明所命名事件发生，不能代替数据、顺序、异常优先级正确性检查。

微操作是一份执行工作；片段是其中一次访存；mBIndex 标记合并项。VL 是有效元素数量，vstart 是起始元素位置，EEW 是内存或索引元素宽度，SEW 是数据元素宽度，LMUL 是寄存器组倍率。掩码控制元素是否参与。FOF 为首故障语义：后续元素故障可缩短 VL，首个应报告异常仍需异常处理。预取是提前请求可能要使用的缓存行，不是完成架构 load。

枚举证据：向量操作编码见 `src/main/scala/xiangshan/package.scala:93-145`；地址模式见 `src/main/scala/xiangshan/mem/vector/VecCommon.scala:89-95`；TriggerAction 见 `src/main/scala/xiangshan/Bundle.scala:755-766`（0 断点、1 调试、15 无动作，不能用非零判断动作）；PBMT 见 `src/main/scala/xiangshan/cache/mmu/MMUBundle.scala:435-445`；预取来源见 `src/main/scala/xiangshan/mem/prefetch/L1PrefetchInterface.scala:30-40` 和 `utility/src/main/scala/utility/TLUtils/BusKeyField.scala:24-38`。

合法性限定：不把保留编码、超出寄存器组限制的 NF/LMUL/EEW 组合、违反上游 admission 的输入计入正向覆盖目标。本表分别覆盖可合法出现的分类值，不要求全部分类做笛卡尔交叉。实例内裸索引不能用于跨实例配对。

模块仅有单指令上下文；两个输入同拍 FOF 条件必须比较 ROB flag 与 value。所有 ready 已被生成过程裁剪，不能造 fire；输出没有 exceptionVec、isVleff 或 lastUop。

## 接口事件

| 稳定编号 | 通俗事件 | 完整当前 IO condition | 预期行为（独立检查） | 采样与边界 |
|---|---|---|---|---|
| VFOF-01-L0 | 接收 FOF 工作微操作（通道 0） | `!reset && (io_in_0_valid && io_in_0_bits_uop_vpu_isVleff && !io_in_0_bits_uop_vpu_lastUop)` | 检查只使用当前 FOF 指令的反馈，最终 data 与 VL 正确且取消后无旧结果。 | 另一入口为 1。真实 IO 没有 in_ready，valid 为事件。 |
| VFOF-01-L1 | 接收 FOF 工作微操作（通道 1） | `!reset && (io_in_1_valid && io_in_1_bits_uop_vpu_isVleff && !io_in_1_bits_uop_vpu_lastUop)` | 检查只使用当前 FOF 指令的反馈，最终 data 与 VL 正确且取消后无旧结果。 | 另一入口为 1。真实 IO 没有 in_ready，valid 为事件。 |
| VFOF-02-L0 | 接收最终 VL 修正微操作（通道 0） | `!reset && (io_in_0_valid && io_in_0_bits_uop_vpu_isVleff && io_in_0_bits_uop_vpu_lastUop)` | 检查只使用当前 FOF 指令的反馈，最终 data 与 VL 正确且取消后无旧结果。 | 最后一个特殊微操作携带 VL 写回目标。 |
| VFOF-02-L1 | 接收最终 VL 修正微操作（通道 1） | `!reset && (io_in_1_valid && io_in_1_bits_uop_vpu_isVleff && io_in_1_bits_uop_vpu_lastUop)` | 检查只使用当前 FOF 指令的反馈，最终 data 与 VL 正确且取消后无旧结果。 | 最后一个特殊微操作携带 VL 写回目标。 |
| VFOF-03 | 同一 FOF 指令两入口同拍出现 | `!reset && (io_in_0_valid && io_in_0_bits_uop_vpu_isVleff && io_in_1_valid && io_in_1_bits_uop_vpu_isVleff && io_in_0_bits_uop_robIdx_flag == io_in_1_bits_uop_robIdx_flag && io_in_0_bits_uop_robIdx_value == io_in_1_bits_uop_robIdx_value)` | 检查只使用当前 FOF 指令的反馈，最终 data 与 VL 正确且取消后无旧结果。 | 合法输入须属于同一 FOF 指令；不能把同拍两个不同 ROB 指令当合法吞吐目标。 |
| VFOF-04-L0 | 收到合并后的元素长度反馈（通道 0） | `!reset && (io_mergeUopWriteback_0_valid)` | 检查只使用当前 FOF 指令的反馈，最终 data 与 VL 正确且取消后无旧结果。 | 端口 1 同理。按 vl==0、vl>0 分类。没有 ready 端口。 |
| VFOF-04-L1 | 收到合并后的元素长度反馈（通道 1） | `!reset && (io_mergeUopWriteback_1_valid)` | 检查只使用当前 FOF 指令的反馈，最终 data 与 VL 正确且取消后无旧结果。 | 端口 1 同理。按 vl==0、vl>0 分类。没有 ready 端口。 |
| VFOF-05 | 同一指令两份 VL 反馈同拍到达 | `!reset && (io_mergeUopWriteback_0_valid && io_mergeUopWriteback_1_valid && io_mergeUopWriteback_0_bits_robidx_flag == io_mergeUopWriteback_1_bits_robidx_flag && io_mergeUopWriteback_0_bits_robidx_value == io_mergeUopWriteback_1_bits_robidx_value)` | 检查只使用当前 FOF 指令的反馈，最终 data 与 VL 正确且取消后无旧结果。 | 按两个 vl 的 <、==、> 分类，覆盖 VL 收敛的同时输入条件。 |
| VFOF-06-L0 | 收到带异常的 VL 反馈（通道 0） | `!reset && (io_mergeUopWriteback_0_valid && (io_mergeUopWriteback_0_bits_exceptionVec_3 \|\| io_mergeUopWriteback_0_bits_exceptionVec_4 \|\| io_mergeUopWriteback_0_bits_exceptionVec_5 \|\| io_mergeUopWriteback_0_bits_exceptionVec_13 \|\| io_mergeUopWriteback_0_bits_exceptionVec_19 \|\| io_mergeUopWriteback_0_bits_exceptionVec_21))` | 检查只使用当前 FOF 指令的反馈，最终 data 与 VL 正确且取消后无旧结果。 | 端口 1 同理；反馈并不一定属于当前缓存指令，归属检查另行核验。 |
| VFOF-06-L1 | 收到带异常的 VL 反馈（通道 1） | `!reset && (io_mergeUopWriteback_1_valid && (io_mergeUopWriteback_1_bits_exceptionVec_3 \|\| io_mergeUopWriteback_1_bits_exceptionVec_4 \|\| io_mergeUopWriteback_1_bits_exceptionVec_5 \|\| io_mergeUopWriteback_1_bits_exceptionVec_13 \|\| io_mergeUopWriteback_1_bits_exceptionVec_19 \|\| io_mergeUopWriteback_1_bits_exceptionVec_21))` | 检查只使用当前 FOF 指令的反馈，最终 data 与 VL 正确且取消后无旧结果。 | 端口 1 同理；反馈并不一定属于当前缓存指令，归属检查另行核验。 |
| VFOF-07 | 产生零长度修正结果 | `!reset && (io_uopWriteback_valid && io_uopWriteback_bits_uop_vpu_vl == 0)` | 检查只使用当前 FOF 指令的反馈，最终 data 与 VL 正确且取消后无旧结果。 | 统计真实输出修正结果。 |
| VFOF-08 | 产生非零长度修正结果 | `!reset && (io_uopWriteback_valid && io_uopWriteback_bits_uop_vpu_vl != 0)` | 检查只使用当前 FOF 指令的反馈，最终 data 与 VL 正确且取消后无旧结果。 | data 是零扩展的最终 VL；data==VL 属于独立正确性检查，不并入命中条件。 |
| VFOF-09-L0 | FOF 输入与重定向同拍（通道 0） | `!reset && (io_in_0_valid && io_in_0_bits_uop_vpu_isVleff && io_redirect_valid)` | 检查只使用当前 FOF 指令的反馈，最终 data 与 VL 正确且取消后无旧结果。 | 按 ROB 指针和 level 划分取消关系，不能只凭 redirect_valid 宣称当前指令已取消。 |
| VFOF-09-L1 | FOF 输入与重定向同拍（通道 1） | `!reset && (io_in_1_valid && io_in_1_bits_uop_vpu_isVleff && io_redirect_valid)` | 检查只使用当前 FOF 指令的反馈，最终 data 与 VL 正确且取消后无旧结果。 | 按 ROB 指针和 level 划分取消关系，不能只凭 redirect_valid 宣称当前指令已取消。 |
| VFOF-10-L0 | 长度反馈与重定向同拍（通道 0） | `!reset && (io_mergeUopWriteback_0_valid && io_redirect_valid)` | 检查只使用当前 FOF 指令的反馈，最终 data 与 VL 正确且取消后无旧结果。 | 记录竞争输入场景，不能仅凭同拍认定反馈被丢弃。 |
| VFOF-10-L1 | 长度反馈与重定向同拍（通道 1） | `!reset && (io_mergeUopWriteback_1_valid && io_redirect_valid)` | 检查只使用当前 FOF 指令的反馈，最终 data 与 VL 正确且取消后无旧结果。 | 记录竞争输入场景，不能仅凭同拍认定反馈被丢弃。 |
| VFOF-11 | 两份反馈的长度不同 | `!reset && (io_mergeUopWriteback_0_valid && io_mergeUopWriteback_1_valid && io_mergeUopWriteback_0_bits_robidx_flag == io_mergeUopWriteback_1_bits_robidx_flag && io_mergeUopWriteback_0_bits_robidx_value == io_mergeUopWriteback_1_bits_robidx_value && io_mergeUopWriteback_0_bits_vl != io_mergeUopWriteback_1_bits_vl)` | 检查只使用当前 FOF 指令的反馈，最终 data 与 VL 正确且取消后无旧结果。 | 明确比较同一 ROB 指令的两份长度信息，覆盖选择较短有效长度的输入竞争。 |
| VFOF-12 | 收到其他 ROB 指令的并行反馈 | `!reset && (io_mergeUopWriteback_0_valid && io_mergeUopWriteback_1_valid && (io_mergeUopWriteback_0_bits_robidx_flag != io_mergeUopWriteback_1_bits_robidx_flag \|\| io_mergeUopWriteback_0_bits_robidx_value != io_mergeUopWriteback_1_bits_robidx_value))` | 检查只使用当前 FOF 指令的反馈，最终 data 与 VL 正确且取消后无旧结果。 | 只表示两个结果归属不同，不能据此断言两者之一属于当前 FOF。 |

## 长度反馈

| 稳定编号 | 通俗事件 | 完整当前 IO condition | 预期行为（独立检查） | 采样与边界 |
|---|---|---|---|---|
| VFOF-FB-L0-E3 | 长度反馈带异常：断点（通道 0） | `!reset && (io_mergeUopWriteback_0_valid && io_mergeUopWriteback_0_bits_exceptionVec_3)` | 检查只使用当前 FOF 指令的反馈，最终 data 与 VL 正确且取消后无旧结果。 | 该输入可能属于其他 ROB；仅表示反馈输入，不宣称已影响当前 FOF。 |
| VFOF-FB-L0-E4 | 长度反馈带异常：读地址未对齐（通道 0） | `!reset && (io_mergeUopWriteback_0_valid && io_mergeUopWriteback_0_bits_exceptionVec_4)` | 检查只使用当前 FOF 指令的反馈，最终 data 与 VL 正确且取消后无旧结果。 | 该输入可能属于其他 ROB；仅表示反馈输入，不宣称已影响当前 FOF。 |
| VFOF-FB-L0-E5 | 长度反馈带异常：读访问故障（通道 0） | `!reset && (io_mergeUopWriteback_0_valid && io_mergeUopWriteback_0_bits_exceptionVec_5)` | 检查只使用当前 FOF 指令的反馈，最终 data 与 VL 正确且取消后无旧结果。 | 该输入可能属于其他 ROB；仅表示反馈输入，不宣称已影响当前 FOF。 |
| VFOF-FB-L0-E13 | 长度反馈带异常：读页故障（通道 0） | `!reset && (io_mergeUopWriteback_0_valid && io_mergeUopWriteback_0_bits_exceptionVec_13)` | 检查只使用当前 FOF 指令的反馈，最终 data 与 VL 正确且取消后无旧结果。 | 该输入可能属于其他 ROB；仅表示反馈输入，不宣称已影响当前 FOF。 |
| VFOF-FB-L0-E19 | 长度反馈带异常：硬件错误（通道 0） | `!reset && (io_mergeUopWriteback_0_valid && io_mergeUopWriteback_0_bits_exceptionVec_19)` | 检查只使用当前 FOF 指令的反馈，最终 data 与 VL 正确且取消后无旧结果。 | 该输入可能属于其他 ROB；仅表示反馈输入，不宣称已影响当前 FOF。 |
| VFOF-FB-L0-E21 | 长度反馈带异常：读客户机页故障（通道 0） | `!reset && (io_mergeUopWriteback_0_valid && io_mergeUopWriteback_0_bits_exceptionVec_21)` | 检查只使用当前 FOF 指令的反馈，最终 data 与 VL 正确且取消后无旧结果。 | 该输入可能属于其他 ROB；仅表示反馈输入，不宣称已影响当前 FOF。 |
| VFOF-FB-L0-VL0 | 长度反馈 VL=0（通道 0） | `!reset && (io_mergeUopWriteback_0_valid && io_mergeUopWriteback_0_bits_vl == 0)` | 检查只使用当前 FOF 指令的反馈，最终 data 与 VL 正确且取消后无旧结果。 | 按 valid 采样，无 ready。 |
| VFOF-FB-L0-VL1 | 长度反馈 VL=1（通道 0） | `!reset && (io_mergeUopWriteback_0_valid && io_mergeUopWriteback_0_bits_vl == 1)` | 检查只使用当前 FOF 指令的反馈，最终 data 与 VL 正确且取消后无旧结果。 | 按 valid 采样，无 ready。 |
| VFOF-FB-L1-E3 | 长度反馈带异常：断点（通道 1） | `!reset && (io_mergeUopWriteback_1_valid && io_mergeUopWriteback_1_bits_exceptionVec_3)` | 检查只使用当前 FOF 指令的反馈，最终 data 与 VL 正确且取消后无旧结果。 | 该输入可能属于其他 ROB；仅表示反馈输入，不宣称已影响当前 FOF。 |
| VFOF-FB-L1-E4 | 长度反馈带异常：读地址未对齐（通道 1） | `!reset && (io_mergeUopWriteback_1_valid && io_mergeUopWriteback_1_bits_exceptionVec_4)` | 检查只使用当前 FOF 指令的反馈，最终 data 与 VL 正确且取消后无旧结果。 | 该输入可能属于其他 ROB；仅表示反馈输入，不宣称已影响当前 FOF。 |
| VFOF-FB-L1-E5 | 长度反馈带异常：读访问故障（通道 1） | `!reset && (io_mergeUopWriteback_1_valid && io_mergeUopWriteback_1_bits_exceptionVec_5)` | 检查只使用当前 FOF 指令的反馈，最终 data 与 VL 正确且取消后无旧结果。 | 该输入可能属于其他 ROB；仅表示反馈输入，不宣称已影响当前 FOF。 |
| VFOF-FB-L1-E13 | 长度反馈带异常：读页故障（通道 1） | `!reset && (io_mergeUopWriteback_1_valid && io_mergeUopWriteback_1_bits_exceptionVec_13)` | 检查只使用当前 FOF 指令的反馈，最终 data 与 VL 正确且取消后无旧结果。 | 该输入可能属于其他 ROB；仅表示反馈输入，不宣称已影响当前 FOF。 |
| VFOF-FB-L1-E19 | 长度反馈带异常：硬件错误（通道 1） | `!reset && (io_mergeUopWriteback_1_valid && io_mergeUopWriteback_1_bits_exceptionVec_19)` | 检查只使用当前 FOF 指令的反馈，最终 data 与 VL 正确且取消后无旧结果。 | 该输入可能属于其他 ROB；仅表示反馈输入，不宣称已影响当前 FOF。 |
| VFOF-FB-L1-E21 | 长度反馈带异常：读客户机页故障（通道 1） | `!reset && (io_mergeUopWriteback_1_valid && io_mergeUopWriteback_1_bits_exceptionVec_21)` | 检查只使用当前 FOF 指令的反馈，最终 data 与 VL 正确且取消后无旧结果。 | 该输入可能属于其他 ROB；仅表示反馈输入，不宣称已影响当前 FOF。 |
| VFOF-FB-L1-VL0 | 长度反馈 VL=0（通道 1） | `!reset && (io_mergeUopWriteback_1_valid && io_mergeUopWriteback_1_bits_vl == 0)` | 检查只使用当前 FOF 指令的反馈，最终 data 与 VL 正确且取消后无旧结果。 | 按 valid 采样，无 ready。 |
| VFOF-FB-L1-VL1 | 长度反馈 VL=1（通道 1） | `!reset && (io_mergeUopWriteback_1_valid && io_mergeUopWriteback_1_bits_vl == 1)` | 检查只使用当前 FOF 指令的反馈，最终 data 与 VL 正确且取消后无旧结果。 | 按 valid 采样，无 ready。 |
| VFOF-REL-LT | 同 ROB 两份长度反馈：通道 0 较小 | `!reset && (io_mergeUopWriteback_0_valid && io_mergeUopWriteback_1_valid && io_mergeUopWriteback_0_bits_robidx_flag == io_mergeUopWriteback_1_bits_robidx_flag && io_mergeUopWriteback_0_bits_robidx_value == io_mergeUopWriteback_1_bits_robidx_value && io_mergeUopWriteback_0_bits_vl < io_mergeUopWriteback_1_bits_vl)` | 检查只使用当前 FOF 指令的反馈，最终 data 与 VL 正确且取消后无旧结果。 | 只比较本拍同 ROB 的两个反馈，不推断内部已选哪个。 |
| VFOF-REL-EQ | 同 ROB 两份长度反馈：两者相等 | `!reset && (io_mergeUopWriteback_0_valid && io_mergeUopWriteback_1_valid && io_mergeUopWriteback_0_bits_robidx_flag == io_mergeUopWriteback_1_bits_robidx_flag && io_mergeUopWriteback_0_bits_robidx_value == io_mergeUopWriteback_1_bits_robidx_value && io_mergeUopWriteback_0_bits_vl == io_mergeUopWriteback_1_bits_vl)` | 检查只使用当前 FOF 指令的反馈，最终 data 与 VL 正确且取消后无旧结果。 | 只比较本拍同 ROB 的两个反馈，不推断内部已选哪个。 |
| VFOF-REL-GT | 同 ROB 两份长度反馈：通道 0 较大 | `!reset && (io_mergeUopWriteback_0_valid && io_mergeUopWriteback_1_valid && io_mergeUopWriteback_0_bits_robidx_flag == io_mergeUopWriteback_1_bits_robidx_flag && io_mergeUopWriteback_0_bits_robidx_value == io_mergeUopWriteback_1_bits_robidx_value && io_mergeUopWriteback_0_bits_vl > io_mergeUopWriteback_1_bits_vl)` | 检查只使用当前 FOF 指令的反馈，最终 data 与 VL 正确且取消后无旧结果。 | 只比较本拍同 ROB 的两个反馈，不推断内部已选哪个。 |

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
| `io_in_0_valid` | input | `1` |
| `io_in_0_bits_uop_fuOpType` | input | `[8:0]` |
| `io_in_0_bits_uop_vecWen` | input | `1` |
| `io_in_0_bits_uop_v0Wen` | input | `1` |
| `io_in_0_bits_uop_vlWen` | input | `1` |
| `io_in_0_bits_uop_vpu_vma` | input | `1` |
| `io_in_0_bits_uop_vpu_vta` | input | `1` |
| `io_in_0_bits_uop_vpu_vsew` | input | `[1:0]` |
| `io_in_0_bits_uop_vpu_vlmul` | input | `[2:0]` |
| `io_in_0_bits_uop_vpu_vm` | input | `1` |
| `io_in_0_bits_uop_vpu_vstart` | input | `[7:0]` |
| `io_in_0_bits_uop_vpu_vuopIdx` | input | `[6:0]` |
| `io_in_0_bits_uop_vpu_lastUop` | input | `1` |
| `io_in_0_bits_uop_vpu_nf` | input | `[2:0]` |
| `io_in_0_bits_uop_vpu_veew` | input | `[1:0]` |
| `io_in_0_bits_uop_vpu_isVleff` | input | `1` |
| `io_in_0_bits_uop_pdest` | input | `[7:0]` |
| `io_in_0_bits_uop_robIdx_flag` | input | `1` |
| `io_in_0_bits_uop_robIdx_value` | input | `[7:0]` |
| `io_in_0_bits_src_4` | input | `[127:0]` |
| `io_in_1_valid` | input | `1` |
| `io_in_1_bits_uop_fuOpType` | input | `[8:0]` |
| `io_in_1_bits_uop_vecWen` | input | `1` |
| `io_in_1_bits_uop_v0Wen` | input | `1` |
| `io_in_1_bits_uop_vlWen` | input | `1` |
| `io_in_1_bits_uop_vpu_vma` | input | `1` |
| `io_in_1_bits_uop_vpu_vta` | input | `1` |
| `io_in_1_bits_uop_vpu_vsew` | input | `[1:0]` |
| `io_in_1_bits_uop_vpu_vlmul` | input | `[2:0]` |
| `io_in_1_bits_uop_vpu_vm` | input | `1` |
| `io_in_1_bits_uop_vpu_vstart` | input | `[7:0]` |
| `io_in_1_bits_uop_vpu_vuopIdx` | input | `[6:0]` |
| `io_in_1_bits_uop_vpu_lastUop` | input | `1` |
| `io_in_1_bits_uop_vpu_nf` | input | `[2:0]` |
| `io_in_1_bits_uop_vpu_veew` | input | `[1:0]` |
| `io_in_1_bits_uop_vpu_isVleff` | input | `1` |
| `io_in_1_bits_uop_pdest` | input | `[7:0]` |
| `io_in_1_bits_uop_robIdx_flag` | input | `1` |
| `io_in_1_bits_uop_robIdx_value` | input | `[7:0]` |
| `io_in_1_bits_src_4` | input | `[127:0]` |
| `io_mergeUopWriteback_0_valid` | input | `1` |
| `io_mergeUopWriteback_0_bits_robidx_flag` | input | `1` |
| `io_mergeUopWriteback_0_bits_robidx_value` | input | `[7:0]` |
| `io_mergeUopWriteback_0_bits_vl` | input | `[7:0]` |
| `io_mergeUopWriteback_0_bits_exceptionVec_3` | input | `1` |
| `io_mergeUopWriteback_0_bits_exceptionVec_4` | input | `1` |
| `io_mergeUopWriteback_0_bits_exceptionVec_5` | input | `1` |
| `io_mergeUopWriteback_0_bits_exceptionVec_13` | input | `1` |
| `io_mergeUopWriteback_0_bits_exceptionVec_19` | input | `1` |
| `io_mergeUopWriteback_0_bits_exceptionVec_21` | input | `1` |
| `io_mergeUopWriteback_1_valid` | input | `1` |
| `io_mergeUopWriteback_1_bits_robidx_flag` | input | `1` |
| `io_mergeUopWriteback_1_bits_robidx_value` | input | `[7:0]` |
| `io_mergeUopWriteback_1_bits_vl` | input | `[7:0]` |
| `io_mergeUopWriteback_1_bits_exceptionVec_3` | input | `1` |
| `io_mergeUopWriteback_1_bits_exceptionVec_4` | input | `1` |
| `io_mergeUopWriteback_1_bits_exceptionVec_5` | input | `1` |
| `io_mergeUopWriteback_1_bits_exceptionVec_13` | input | `1` |
| `io_mergeUopWriteback_1_bits_exceptionVec_19` | input | `1` |
| `io_mergeUopWriteback_1_bits_exceptionVec_21` | input | `1` |
| `io_uopWriteback_valid` | output | `1` |
| `io_uopWriteback_bits_uop_fuOpType` | output | `[8:0]` |
| `io_uopWriteback_bits_uop_vecWen` | output | `1` |
| `io_uopWriteback_bits_uop_v0Wen` | output | `1` |
| `io_uopWriteback_bits_uop_vlWen` | output | `1` |
| `io_uopWriteback_bits_uop_vpu_vma` | output | `1` |
| `io_uopWriteback_bits_uop_vpu_vta` | output | `1` |
| `io_uopWriteback_bits_uop_vpu_vsew` | output | `[1:0]` |
| `io_uopWriteback_bits_uop_vpu_vlmul` | output | `[2:0]` |
| `io_uopWriteback_bits_uop_vpu_vm` | output | `1` |
| `io_uopWriteback_bits_uop_vpu_vstart` | output | `[7:0]` |
| `io_uopWriteback_bits_uop_vpu_vuopIdx` | output | `[6:0]` |
| `io_uopWriteback_bits_uop_vpu_vl` | output | `[7:0]` |
| `io_uopWriteback_bits_uop_vpu_nf` | output | `[2:0]` |
| `io_uopWriteback_bits_uop_vpu_veew` | output | `[1:0]` |
| `io_uopWriteback_bits_uop_pdest` | output | `[7:0]` |
| `io_uopWriteback_bits_uop_robIdx_flag` | output | `1` |
| `io_uopWriteback_bits_uop_robIdx_value` | output | `[7:0]` |
| `io_uopWriteback_bits_data` | output | `[127:0]` |

## 独立复查与统一采样门控

本文件的正式条件在 `MemBlock.clock` 上升沿更新前采样；`MemBlock.reset==0` 且当前观察实例的 `reset==0`，参与表达式的端口没有 X/Z 时才记录。多实例分别采集，当前 IO 事件不解释为未记录的历史过程。

[本模块独立复查记录](../module_review_special.md)。当前有效/排除条目以正式 catalog 和最终汇总为准；复查记录中的数量保留各轮核验时点。
