# VSSplitImp 一级模块 IO 特性分析

版本：V2；分支：`mem_ut_uvm_v2`；核验日期：2026-11-29。

把向量写微操作拆成地址与数据两条通路，并与合并项、SQ 和非对齐写路径协调。

## 来源与真实边界

- Scala 主要依据：`src/main/scala/xiangshan/mem/vector/VSplit.scala:612`。
- 生成 Verilog 准则：`build/rtl/VSSplitImp.sv:58`。SHA-256：`5005ee2d547e5d25b564aa7c409d9b17bd4262e92796137d13031e1841a08fc5`。
- MemBlock 真实一级实例：`MemBlock.inner_vsSplit_0`（`build/rtl/MemBlock.sv:16920`）、`MemBlock.inner_vsSplit_1`（`build/rtl/MemBlock.sv:17136`）。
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
| VSSP-01 | 接收连续地址向量写 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'h100)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 普通连续地址向量存储。 |
| VSSP-02 | 接收固定步长向量写 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'h140)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 按 io_in_bits_src_1 的零、正、负步长分类。 |
| VSSP-03 | 接收无序索引向量写 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'h120)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 按索引向量选择元素地址。 |
| VSSP-04 | 接收有序索引向量写 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'h160)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 覆盖有顺序语义的索引写输入。 |
| VSSP-05 | 接收整个寄存器写 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'h108)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 整个向量寄存器的数据送往存储。 |
| VSSP-06 | 接收掩码寄存器写 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'h10b)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 以掩码寄存器为存储对象。 |
| VSSP-07 | 接收带元素掩码的写 | `!reset && (io_in_valid && io_in_ready && !io_in_bits_uop_vpu_vm && io_in_bits_src_3 != 0 && io_in_bits_src_3 != 128'hffffffffffffffffffffffffffffffff)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 输入有开有关的元素；输出局部掩码另行观察。 |
| VSSP-08 | 从非零元素恢复写 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_vpu_vstart != 0)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 按 vstart 排除已经完成的前缀。 |
| VSSP-09 | 接收部分重放写 | `!reset && (io_in_valid && io_in_ready && io_in_bits_isVecPartReplay && io_in_bits_vecReplayMask != 0)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 重试未成功的元素，复用合并项索引。 |
| VSSP-10 | 申请无实际访存片段的工作项 | `!reset && (io_toMergeBuffer_req_valid && io_toMergeBuffer_req_ready && io_toMergeBuffer_req_bits_flowNum == 0)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 覆盖全部被掩掉等导致的空工作项。 |
| VSSP-11 | 申请非空合并工作项 | `!reset && (io_toMergeBuffer_req_valid && io_toMergeBuffer_req_ready && io_toMergeBuffer_req_bits_flowNum > 0)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 按 1、2、>2 个活动访存片段分类。 |
| VSSP-12 | 向量地址片段被接收 | `!reset && (io_out_valid && io_out_ready)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 按 io_out_bits_alignedType=0/1/2/3/4 分类元素宽度或 128 位连续地址片段。 |
| VSSP-13 | 连续地址片段带部分字节掩码 | `!reset && (io_out_valid && io_out_ready && io_out_bits_alignedType == 4 && io_out_bits_mask != 16'hffff)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 头尾不满 16 字节等情形；由输出掩码直接识别。 |
| VSSP-14 | 存储数据被送往 SQ | `!reset && (io_vstd_valid)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 该通道没有 ready，valid 即有效事件。数据与地址可能不同拍；不能强行要求同时发生。 |
| VSSP-15 | 地址与数据同拍发出 | `!reset && (io_out_valid && io_out_ready && io_vstd_valid && io_out_bits_uop_sqIdx_flag == io_vstd_bits_uop_sqIdx_flag && io_out_bits_uop_sqIdx_value == io_vstd_bits_uop_sqIdx_value)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 地址和数据属于同一 SQ 项的同拍组合。 |
| VSSP-16 | 地址输出遇到背压 | `!reset && (io_out_valid && !io_out_ready)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 片段出现但未被下游接收。 |
| VSSP-17 | 与标量发射及非对齐缓冲占用同拍 | `!reset && (io_in_valid && io_vstdMisalign_scalaIssueValid && !io_vstdMisalign_storeMisalignBufferEmpty)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 仅覆盖输入竞争场景，不把输入同拍推断成内部正在等待。 |
| VSSP-18 | 向量 SQ 出队与输入同拍 | `!reset && (io_in_valid && io_vstdMisalign_sqDeqIsVec)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 覆盖向量出队状态与向量写输入重叠。 |
| VSSP-19 | 输入与重定向同拍 | `!reset && (io_in_valid && io_redirect_valid)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 按 ROB 指针与 level 判断取消关系另作分类。 |
| VSSP-20 | 合并缓冲申请受到背压 | `!reset && (io_toMergeBuffer_req_valid && !io_toMergeBuffer_req_ready)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 申请未在本拍接收。 |
| VSSP-21 | 连续地址写输入从 16 字节边界开始 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType[6:5] == 0 && io_in_bits_src_0[3:0] == 0)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 对齐输入场景；由后续 mask 和实际地址确认输出布局。 |
| VSSP-22 | 连续地址写输入带字节偏移 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType[6:5] == 0 && io_in_bits_src_0[3:0] != 0)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 非对齐起点不一定产生两个有效片段，避免过度命名。 |
| VSSP-23 | 所有存储元素被掩掉 | `!reset && (io_in_valid && io_in_ready && !io_in_bits_uop_vpu_vm && io_in_bits_src_3 == 0)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 覆盖空存储工作输入，不要求有地址输出。 |
| VSSP-24 | 接收零 VL 存储 | `!reset && (io_in_valid && io_in_ready && io_in_bits_src_4[7:0] == 0)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 普通向量操作与整寄存器操作需按 fuOpType 分开分类。 |
| VSSP-25 | 向量片段从首个活动元素发出 | `!reset && (io_out_valid && io_out_ready && io_out_bits_vecIsFirstActiveElement)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 首个活动元素不一定 elemIdx 为零。 |

## 操作模式与宽度

| 稳定编号 | 通俗事件 | 完整当前 IO condition | 预期行为（独立检查） | 采样与边界 |
|---|---|---|---|---|
| VSSP-MODE-US-E0 | 接收连续地址，EEW=8 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd256 && io_in_bits_uop_vpu_veew == 2'd0)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 |
| VSSP-MODE-US-E1 | 接收连续地址，EEW=16 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd256 && io_in_bits_uop_vpu_veew == 2'd1)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 |
| VSSP-MODE-US-E2 | 接收连续地址，EEW=32 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd256 && io_in_bits_uop_vpu_veew == 2'd2)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 |
| VSSP-MODE-US-E3 | 接收连续地址，EEW=64 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd256 && io_in_bits_uop_vpu_veew == 2'd3)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 |
| VSSP-MODE-STR-E0 | 接收固定步长，EEW=8 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd320 && io_in_bits_uop_vpu_veew == 2'd0)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 |
| VSSP-MODE-STR-E1 | 接收固定步长，EEW=16 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd320 && io_in_bits_uop_vpu_veew == 2'd1)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 |
| VSSP-MODE-STR-E2 | 接收固定步长，EEW=32 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd320 && io_in_bits_uop_vpu_veew == 2'd2)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 |
| VSSP-MODE-STR-E3 | 接收固定步长，EEW=64 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd320 && io_in_bits_uop_vpu_veew == 2'd3)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 |
| VSSP-MODE-IDXU-E0 | 接收无序索引，EEW=8 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd288 && io_in_bits_uop_vpu_veew == 2'd0)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 |
| VSSP-MODE-IDXU-E1 | 接收无序索引，EEW=16 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd288 && io_in_bits_uop_vpu_veew == 2'd1)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 |
| VSSP-MODE-IDXU-E2 | 接收无序索引，EEW=32 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd288 && io_in_bits_uop_vpu_veew == 2'd2)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 |
| VSSP-MODE-IDXU-E3 | 接收无序索引，EEW=64 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd288 && io_in_bits_uop_vpu_veew == 2'd3)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 |
| VSSP-MODE-IDXO-E0 | 接收有序索引，EEW=8 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd352 && io_in_bits_uop_vpu_veew == 2'd0)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 |
| VSSP-MODE-IDXO-E1 | 接收有序索引，EEW=16 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd352 && io_in_bits_uop_vpu_veew == 2'd1)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 |
| VSSP-MODE-IDXO-E2 | 接收有序索引，EEW=32 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd352 && io_in_bits_uop_vpu_veew == 2'd2)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 |
| VSSP-MODE-IDXO-E3 | 接收有序索引，EEW=64 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd352 && io_in_bits_uop_vpu_veew == 2'd3)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 |
| VSSP-MODE-WHOLE-E0 | 接收整寄存器，EEW=8 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd264 && io_in_bits_uop_vpu_veew == 2'd0)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 |
| VSSP-MODE-WHOLE-E1 | 接收整寄存器，EEW=16 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd264 && io_in_bits_uop_vpu_veew == 2'd1)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 证据：rocket-chip/src/main/scala/rocket/Instructions.scala:729-732；src/main/scala/xiangshan/backend/decode/DecodeUnit.scala:1051。 **排除：当前 VS1R/VS2R/VS4R/VS8R 指令 WIDTH 固定 000；DecodeUnit 直接把 WIDTH 传到 veew，所以整寄存器 store 的 veew=1/2/3 在合法输入中不可达。** |
| VSSP-MODE-WHOLE-E2 | 接收整寄存器，EEW=32 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd264 && io_in_bits_uop_vpu_veew == 2'd2)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 证据：rocket-chip/src/main/scala/rocket/Instructions.scala:729-732；src/main/scala/xiangshan/backend/decode/DecodeUnit.scala:1051。 **排除：当前 VS1R/VS2R/VS4R/VS8R 指令 WIDTH 固定 000；DecodeUnit 直接把 WIDTH 传到 veew，所以整寄存器 store 的 veew=1/2/3 在合法输入中不可达。** |
| VSSP-MODE-WHOLE-E3 | 接收整寄存器，EEW=64 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd264 && io_in_bits_uop_vpu_veew == 2'd3)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 证据：rocket-chip/src/main/scala/rocket/Instructions.scala:729-732；src/main/scala/xiangshan/backend/decode/DecodeUnit.scala:1051。 **排除：当前 VS1R/VS2R/VS4R/VS8R 指令 WIDTH 固定 000；DecodeUnit 直接把 WIDTH 传到 veew，所以整寄存器 store 的 veew=1/2/3 在合法输入中不可达。** |
| VSSP-MODE-MASK-E0 | 接收掩码寄存器，EEW=8 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd267 && io_in_bits_uop_vpu_veew == 2'd0)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 |

## 向量配置

| 稳定编号 | 通俗事件 | 完整当前 IO condition | 预期行为（独立检查） | 采样与边界 |
|---|---|---|---|---|
| VSSP-CFG-vsew-0 | 接收配置 vsew=0 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_vpu_vsew == 0)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 只统计符合 ISA 寄存器分组/EMUL 约束的实际合法输入；vlmul=4 保留编码排除。 |
| VSSP-CFG-vsew-1 | 接收配置 vsew=1 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_vpu_vsew == 1)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 只统计符合 ISA 寄存器分组/EMUL 约束的实际合法输入；vlmul=4 保留编码排除。 |
| VSSP-CFG-vsew-2 | 接收配置 vsew=2 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_vpu_vsew == 2)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 只统计符合 ISA 寄存器分组/EMUL 约束的实际合法输入；vlmul=4 保留编码排除。 |
| VSSP-CFG-vsew-3 | 接收配置 vsew=3 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_vpu_vsew == 3)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 只统计符合 ISA 寄存器分组/EMUL 约束的实际合法输入；vlmul=4 保留编码排除。 |
| VSSP-CFG-vlmul-0 | 接收配置 vlmul=0 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_vpu_vlmul == 0)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 只统计符合 ISA 寄存器分组/EMUL 约束的实际合法输入；vlmul=4 保留编码排除。 |
| VSSP-CFG-vlmul-1 | 接收配置 vlmul=1 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_vpu_vlmul == 1)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 只统计符合 ISA 寄存器分组/EMUL 约束的实际合法输入；vlmul=4 保留编码排除。 |
| VSSP-CFG-vlmul-2 | 接收配置 vlmul=2 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_vpu_vlmul == 2)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 只统计符合 ISA 寄存器分组/EMUL 约束的实际合法输入；vlmul=4 保留编码排除。 |
| VSSP-CFG-vlmul-3 | 接收配置 vlmul=3 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_vpu_vlmul == 3)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 只统计符合 ISA 寄存器分组/EMUL 约束的实际合法输入；vlmul=4 保留编码排除。 |
| VSSP-CFG-vlmul-5 | 接收配置 vlmul=5 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_vpu_vlmul == 5)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 只统计符合 ISA 寄存器分组/EMUL 约束的实际合法输入；vlmul=4 保留编码排除。 |
| VSSP-CFG-vlmul-6 | 接收配置 vlmul=6 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_vpu_vlmul == 6)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 只统计符合 ISA 寄存器分组/EMUL 约束的实际合法输入；vlmul=4 保留编码排除。 |
| VSSP-CFG-vlmul-7 | 接收配置 vlmul=7 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_vpu_vlmul == 7)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 只统计符合 ISA 寄存器分组/EMUL 约束的实际合法输入；vlmul=4 保留编码排除。 |

## 掩码与起点

| 稳定编号 | 通俗事件 | 完整当前 IO condition | 预期行为（独立检查） | 采样与边界 |
|---|---|---|---|---|
| VSSP-VM-0 | 接收 vm=0 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_vpu_vm == 0)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | vm=1 不使用元素掩码；vm=0 使用 src_3。 |
| VSSP-VM-1 | 接收 vm=1 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_vpu_vm == 1)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | vm=1 不使用元素掩码；vm=0 使用 src_3。 |
| VSSP-VL-1 | 输入 VL=一个元素 | `!reset && (io_in_valid && io_in_ready && io_in_bits_src_4[7:0] == 1)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 整寄存器与其他操作分别解释长度，不将 VL=0 一律视作不访存。 |
| VSSP-VL-MID | 输入 VL 大于 1 且小于 128 | `!reset && (io_in_valid && io_in_ready && io_in_bits_src_4[7:0] > 1 && io_in_bits_src_4[7:0] < 128)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | VL 上限受 SEW/LMUL 约束；只统计实际合法配置。 |
| VSSP-VL-MAX | 输入 VL=128 | `!reset && (io_in_valid && io_in_ready && io_in_bits_src_4[7:0] == 128)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | VL 上限受 SEW/LMUL 约束；只统计实际合法配置。 |

## 地址模式

| 稳定编号 | 通俗事件 | 完整当前 IO condition | 预期行为（独立检查） | 采样与边界 |
|---|---|---|---|---|
| VSSP-STRIDE-ZERO | 固定步长操作数为零 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType[6:5] == 2 && io_in_bits_src_1[63:0] == 0)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 只按本拍步长操作数有符号值分类，不借此推断访问序列已执行。 |
| VSSP-STRIDE-POS | 固定步长操作数为正 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType[6:5] == 2 && !io_in_bits_src_1[63] && io_in_bits_src_1[63:0] != 0)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 只按本拍步长操作数有符号值分类，不借此推断访问序列已执行。 |
| VSSP-STRIDE-NEG | 固定步长操作数为负 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType[6:5] == 2 && io_in_bits_src_1[63])` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 只按本拍步长操作数有符号值分类，不借此推断访问序列已执行。 |

## 片段输出

| 稳定编号 | 通俗事件 | 完整当前 IO condition | 预期行为（独立检查） | 采样与边界 |
|---|---|---|---|---|
| VSSP-OUT-W0 | 发出片段大小编码 0 | `!reset && (io_out_valid && io_out_ready && io_out_bits_alignedType == 0)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 0/1/2/3 对应 1/2/4/8 字节，4 为连续地址 16 字节片段。 |
| VSSP-OUT-W1 | 发出片段大小编码 1 | `!reset && (io_out_valid && io_out_ready && io_out_bits_alignedType == 1)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 0/1/2/3 对应 1/2/4/8 字节，4 为连续地址 16 字节片段。 |
| VSSP-OUT-W2 | 发出片段大小编码 2 | `!reset && (io_out_valid && io_out_ready && io_out_bits_alignedType == 2)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 0/1/2/3 对应 1/2/4/8 字节，4 为连续地址 16 字节片段。 |
| VSSP-OUT-W3 | 发出片段大小编码 3 | `!reset && (io_out_valid && io_out_ready && io_out_bits_alignedType == 3)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 0/1/2/3 对应 1/2/4/8 字节，4 为连续地址 16 字节片段。 |
| VSSP-OUT-W4 | 发出片段大小编码 4 | `!reset && (io_out_valid && io_out_ready && io_out_bits_alignedType == 4)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | 0/1/2/3 对应 1/2/4/8 字节，4 为连续地址 16 字节片段。 |

## 合并项申请

| 稳定编号 | 通俗事件 | 完整当前 IO condition | 预期行为（独立检查） | 采样与边界 |
|---|---|---|---|---|
| VSSP-ALLOC-ONE | 申请 1 个活动片段 | `!reset && (io_toMergeBuffer_req_valid && io_toMergeBuffer_req_ready && io_toMergeBuffer_req_bits_flowNum == 1)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | flowNum 是当前微操作的活动访存片段数。 |
| VSSP-ALLOC-TWO | 申请 2 个活动片段 | `!reset && (io_toMergeBuffer_req_valid && io_toMergeBuffer_req_ready && io_toMergeBuffer_req_bits_flowNum == 2)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | flowNum 是当前微操作的活动访存片段数。 |
| VSSP-ALLOC-MULTI | 申请多于 2 个活动片段 | `!reset && (io_toMergeBuffer_req_valid && io_toMergeBuffer_req_ready && io_toMergeBuffer_req_bits_flowNum > 2)` | 检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。 | flowNum 是当前微操作的活动访存片段数。 |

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
| `io_in_ready` | output | `1` |
| `io_in_valid` | input | `1` |
| `io_in_bits_uop_ftqPtr_flag` | input | `1` |
| `io_in_bits_uop_ftqPtr_value` | input | `[5:0]` |
| `io_in_bits_uop_ftqOffset` | input | `[3:0]` |
| `io_in_bits_uop_fuOpType` | input | `[8:0]` |
| `io_in_bits_uop_vecWen` | input | `1` |
| `io_in_bits_uop_v0Wen` | input | `1` |
| `io_in_bits_uop_vlWen` | input | `1` |
| `io_in_bits_uop_vpu_vma` | input | `1` |
| `io_in_bits_uop_vpu_vta` | input | `1` |
| `io_in_bits_uop_vpu_vsew` | input | `[1:0]` |
| `io_in_bits_uop_vpu_vlmul` | input | `[2:0]` |
| `io_in_bits_uop_vpu_vm` | input | `1` |
| `io_in_bits_uop_vpu_vstart` | input | `[7:0]` |
| `io_in_bits_uop_vpu_vuopIdx` | input | `[6:0]` |
| `io_in_bits_uop_vpu_vmask` | input | `[127:0]` |
| `io_in_bits_uop_vpu_nf` | input | `[2:0]` |
| `io_in_bits_uop_vpu_veew` | input | `[1:0]` |
| `io_in_bits_uop_pdest` | input | `[7:0]` |
| `io_in_bits_uop_robIdx_flag` | input | `1` |
| `io_in_bits_uop_robIdx_value` | input | `[7:0]` |
| `io_in_bits_uop_lqIdx_flag` | input | `1` |
| `io_in_bits_uop_lqIdx_value` | input | `[6:0]` |
| `io_in_bits_uop_sqIdx_flag` | input | `1` |
| `io_in_bits_uop_sqIdx_value` | input | `[5:0]` |
| `io_in_bits_src_0` | input | `[127:0]` |
| `io_in_bits_src_1` | input | `[127:0]` |
| `io_in_bits_src_2` | input | `[127:0]` |
| `io_in_bits_src_3` | input | `[127:0]` |
| `io_in_bits_src_4` | input | `[127:0]` |
| `io_in_bits_flowNum` | input | `[4:0]` |
| `io_in_bits_isVecPartReplay` | input | `1` |
| `io_in_bits_vecReplayMask` | input | `[15:0]` |
| `io_in_bits_vecReplayMbIdx` | input | `[3:0]` |
| `io_toMergeBuffer_req_ready` | input | `1` |
| `io_toMergeBuffer_req_valid` | output | `1` |
| `io_toMergeBuffer_req_bits_mask` | output | `[15:0]` |
| `io_toMergeBuffer_req_bits_vaddr` | output | `[49:0]` |
| `io_toMergeBuffer_req_bits_flowNum` | output | `[4:0]` |
| `io_toMergeBuffer_req_bits_uop_fuOpType` | output | `[8:0]` |
| `io_toMergeBuffer_req_bits_uop_vecWen` | output | `1` |
| `io_toMergeBuffer_req_bits_uop_v0Wen` | output | `1` |
| `io_toMergeBuffer_req_bits_uop_vlWen` | output | `1` |
| `io_toMergeBuffer_req_bits_uop_vpu_vma` | output | `1` |
| `io_toMergeBuffer_req_bits_uop_vpu_vta` | output | `1` |
| `io_toMergeBuffer_req_bits_uop_vpu_vsew` | output | `[1:0]` |
| `io_toMergeBuffer_req_bits_uop_vpu_vlmul` | output | `[2:0]` |
| `io_toMergeBuffer_req_bits_uop_vpu_vm` | output | `1` |
| `io_toMergeBuffer_req_bits_uop_vpu_vuopIdx` | output | `[6:0]` |
| `io_toMergeBuffer_req_bits_uop_vpu_vmask` | output | `[127:0]` |
| `io_toMergeBuffer_req_bits_uop_vpu_vl` | output | `[7:0]` |
| `io_toMergeBuffer_req_bits_uop_vpu_nf` | output | `[2:0]` |
| `io_toMergeBuffer_req_bits_uop_vpu_veew` | output | `[1:0]` |
| `io_toMergeBuffer_req_bits_uop_uopIdx` | output | `[6:0]` |
| `io_toMergeBuffer_req_bits_uop_pdest` | output | `[7:0]` |
| `io_toMergeBuffer_req_bits_uop_robIdx_flag` | output | `1` |
| `io_toMergeBuffer_req_bits_uop_robIdx_value` | output | `[7:0]` |
| `io_toMergeBuffer_req_bits_uop_lqIdx_flag` | output | `1` |
| `io_toMergeBuffer_req_bits_uop_lqIdx_value` | output | `[6:0]` |
| `io_toMergeBuffer_req_bits_uop_sqIdx_flag` | output | `1` |
| `io_toMergeBuffer_req_bits_uop_sqIdx_value` | output | `[5:0]` |
| `io_toMergeBuffer_req_bits_vlmax` | output | `[7:0]` |
| `io_toMergeBuffer_resp_valid` | input | `1` |
| `io_toMergeBuffer_resp_bits_mBIndex` | input | `[3:0]` |
| `io_out_ready` | input | `1` |
| `io_out_valid` | output | `1` |
| `io_out_bits_vaddr` | output | `[63:0]` |
| `io_out_bits_basevaddr` | output | `[49:0]` |
| `io_out_bits_mask` | output | `[15:0]` |
| `io_out_bits_reg_offset` | output | `[3:0]` |
| `io_out_bits_alignedType` | output | `[2:0]` |
| `io_out_bits_vecActive` | output | `1` |
| `io_out_bits_vecIsFirstActiveElement` | output | `1` |
| `io_out_bits_uop_exceptionVec_6` | output | `1` |
| `io_out_bits_uop_exceptionVec_19` | output | `1` |
| `io_out_bits_uop_trigger` | output | `[3:0]` |
| `io_out_bits_uop_preDecodeInfo_isRVC` | output | `1` |
| `io_out_bits_uop_ftqPtr_flag` | output | `1` |
| `io_out_bits_uop_ftqPtr_value` | output | `[5:0]` |
| `io_out_bits_uop_ftqOffset` | output | `[3:0]` |
| `io_out_bits_uop_fuOpType` | output | `[8:0]` |
| `io_out_bits_uop_rfWen` | output | `1` |
| `io_out_bits_uop_fpWen` | output | `1` |
| `io_out_bits_uop_vpu_vstart` | output | `[7:0]` |
| `io_out_bits_uop_vpu_veew` | output | `[1:0]` |
| `io_out_bits_uop_uopIdx` | output | `[6:0]` |
| `io_out_bits_uop_pdest` | output | `[7:0]` |
| `io_out_bits_uop_robIdx_flag` | output | `1` |
| `io_out_bits_uop_robIdx_value` | output | `[7:0]` |
| `io_out_bits_uop_storeSetHit` | output | `1` |
| `io_out_bits_uop_waitForRobIdx_flag` | output | `1` |
| `io_out_bits_uop_waitForRobIdx_value` | output | `[7:0]` |
| `io_out_bits_uop_loadWaitBit` | output | `1` |
| `io_out_bits_uop_loadWaitStrict` | output | `1` |
| `io_out_bits_uop_lqIdx_flag` | output | `1` |
| `io_out_bits_uop_lqIdx_value` | output | `[6:0]` |
| `io_out_bits_uop_sqIdx_flag` | output | `1` |
| `io_out_bits_uop_sqIdx_value` | output | `[5:0]` |
| `io_out_bits_mBIndex` | output | `[3:0]` |
| `io_out_bits_elemIdx` | output | `[7:0]` |
| `io_out_bits_elemIdxInsideVd` | output | `[7:0]` |
| `io_out_bits_splitIndex` | output | `[4:0]` |
| `io_vstd_valid` | output | `1` |
| `io_vstd_bits_uop_fuOpType` | output | `[8:0]` |
| `io_vstd_bits_uop_sqIdx_flag` | output | `1` |
| `io_vstd_bits_uop_sqIdx_value` | output | `[5:0]` |
| `io_vstd_bits_data` | output | `[127:0]` |
| `io_vstdMisalign_storeMisalignBufferEmpty` | input | `1` |
| `io_vstdMisalign_scalaIssueValid` | input | `1` |
| `io_vstdMisalign_scalaIssueRobIdx_flag` | input | `1` |
| `io_vstdMisalign_scalaIssueRobIdx_value` | input | `[7:0]` |
| `io_vstdMisalign_sqDeqIsVec` | input | `1` |
| `io_threshold_valid` | input | `1` |
| `io_threshold_bits_robIdx_flag` | input | `1` |
| `io_threshold_bits_robIdx_value` | input | `[7:0]` |
| `io_threshold_bits_uopIdx` | input | `[6:0]` |

## 独立复查与统一采样门控

本文件的正式条件在 `MemBlock.clock` 上升沿更新前采样；`MemBlock.reset==0` 且当前观察实例的 `reset==0`，参与表达式的端口没有 X/Z 时才记录。多实例分别采集，当前 IO 事件不解释为未记录的历史过程。

[本模块独立复查记录](../module_review_special.md)。当前有效/排除条目以正式 catalog 和最终汇总为准；复查记录中的数量保留各轮核验时点。
