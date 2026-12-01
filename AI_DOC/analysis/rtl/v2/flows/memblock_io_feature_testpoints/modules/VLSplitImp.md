# VLSplitImp 一级模块 IO 特性分析

版本：V2；分支：`mem_ut_uvm_v2`；核验日期：2026-11-29。

把向量读微操作拆成活动访存片段，为返回数据申请合并项，输出给 LoadUnit 复用访存流水线。

## 来源与真实边界

- Scala 主要依据：`src/main/scala/xiangshan/mem/vector/VSplit.scala:589`。
- 生成 Verilog 准则：`build/rtl/VLSplitImp.sv:58`。SHA-256：`e442aa761e258cc13885544c9f814a4305736f7d551d5650786dce0e7fa17cd0`。
- MemBlock 真实一级实例：`MemBlock.inner_vlSplit_0`（`build/rtl/MemBlock.sv:16498`）、`MemBlock.inner_vlSplit_1`（`build/rtl/MemBlock.sv:16709`）。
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
| VLSP-01 | 接收连续地址向量读 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'h080)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 普通连续地址读被接收，后续地址、掩码与数据正确性由独立检查负责。 |
| VLSP-02 | 接收固定步长向量读 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'h0c0)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 按固定间隔读取元素。步长分类可再按 io_in_bits_src_1 为零、正、负分别建仓。 |
| VLSP-03 | 接收无序索引向量读 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'h0a0)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 用索引向量决定每个元素地址，允许流水线并行处理。 |
| VLSP-04 | 接收有序索引向量读请求 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'h0e0)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 有顺序约束的索引读请求被接收。顺序是否保持属于检查，不能凭该仓声称已检查正确。 |
| VLSP-05 | 接收整个寄存器读 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'h088)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 整寄存器加载按该操作编码识别。 |
| VLSP-06 | 接收掩码寄存器读 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'h08b)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 掩码寄存器加载，与“普通读指令的元素掩码”分开。 |
| VLSP-07 | 接收首个故障读 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'h090)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 接收 fault-only-first 读，FOF 的意思是后续元素故障时可缩短有效长度。 |
| VLSP-08 | 接收带元素掩码的读 | `!reset && (io_in_valid && io_in_ready && !io_in_bits_uop_vpu_vm && io_in_bits_src_3 != 0 && io_in_bits_src_3 != 128'hffffffffffffffffffffffffffffffff)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 输入同时含打开和关闭的元素。条件不保证当前微操作对应的局部片段非空。 |
| VLSP-09 | 从非零元素位置恢复 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_vpu_vstart != 0)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | vstart 指定已经执行过的前缀；不把此输入条件等同于输出正确。 |
| VLSP-10 | 接收部分重放读 | `!reset && (io_in_valid && io_in_ready && io_in_bits_isVecPartReplay && io_in_bits_vecReplayMask != 0)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 只重试给定掩码里的元素，并复用 io_in_bits_vecReplayMbIdx 指定的合并项。 |
| VLSP-11 | 向合并缓冲申请空工作项 | `!reset && (io_toMergeBuffer_req_valid && io_toMergeBuffer_req_ready && io_toMergeBuffer_req_bits_flowNum == 0)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 该微操作没有实际活动访存片段，仍可通过合并路径完成。 |
| VLSP-12 | 向合并缓冲申请一个或多个访存片段 | `!reset && (io_toMergeBuffer_req_valid && io_toMergeBuffer_req_ready && io_toMergeBuffer_req_bits_flowNum > 0)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 按 flowNum 的 1、2、>2 分类；此计数是有效片段数，不是队列深度。 |
| VLSP-13 | 合并项申请受到背压 | `!reset && (io_toMergeBuffer_req_valid && !io_toMergeBuffer_req_ready)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 申请出现但本拍未被接收。 |
| VLSP-14 | 实际发出连续地址片段 | `!reset && (io_out_valid && io_out_ready && io_out_bits_alignedType == 3'd4)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 128 位连续地址访问片段。按 io_out_bits_mask 为满掩码或部分掩码分类。 |
| VLSP-15 | 实际发出元素宽度片段 | `!reset && (io_out_valid && io_out_ready && io_out_bits_alignedType < 3'd4)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 按 alignedType 的 0、1、2、3 分别覆盖 1、2、4、8 字节元素。 |
| VLSP-16 | 片段输出受到背压 | `!reset && (io_out_valid && !io_out_ready)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 输出已有有效活动元素，但下游尚未接收。 |
| VLSP-17 | 首个活动元素发出 | `!reset && (io_out_valid && io_out_ready && io_out_bits_vecIsFirstActiveElement)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 该微操作实际发出的首个活动元素，不能用 elemIdx==0 替代。 |
| VLSP-18-L0 | 接收到与当前输出相同合并项的反馈（通道 0） | `!reset && (io_fromPipeline_0_valid && io_out_valid && io_fromPipeline_0_bits_mBIndex == io_out_bits_mBIndex)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 只表示同拍接口关联条件；不推断有序索引等待状态。端口 1、2 同理。 |
| VLSP-18-L1 | 接收到与当前输出相同合并项的反馈（通道 1） | `!reset && (io_fromPipeline_1_valid && io_out_valid && io_fromPipeline_1_bits_mBIndex == io_out_bits_mBIndex)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 只表示同拍接口关联条件；不推断有序索引等待状态。端口 1、2 同理。 |
| VLSP-18-L2 | 接收到与当前输出相同合并项的反馈（通道 2） | `!reset && (io_fromPipeline_2_valid && io_out_valid && io_fromPipeline_2_bits_mBIndex == io_out_bits_mBIndex)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 只表示同拍接口关联条件；不推断有序索引等待状态。端口 1、2 同理。 |
| VLSP-19 | 输入在重定向同拍出现 | `!reset && (io_in_valid && io_redirect_valid)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 再按 ROB 指针和 level 分类是否被清除；单纯同拍不等于该请求被清除。 |
| VLSP-20 | 合并缓冲限流时输入受阻 | `!reset && (io_threshold_valid && io_in_valid && !io_in_ready)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 明确记录限流与背压同拍，不能仅凭该组合断言背压唯一根因。 |
| VLSP-21 | 输入地址对齐到 16 字节 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType[6:5] == 0 && io_in_bits_src_0[3:0] == 0)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 连续地址微操作从 16 字节边界开始；与最终是否只需一个片段分开统计。 |
| VLSP-22 | 输入地址偏离 16 字节边界 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType[6:5] == 0 && io_in_bits_src_0[3:0] != 0)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 连续地址输入有偏移，是否跨边界还取决于有效掩码，不直接称为必然拆成两片。 |
| VLSP-23 | 输入零 VL | `!reset && (io_in_valid && io_in_ready && io_in_bits_src_4[7:0] == 0)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 普通按 VL 执行的操作可不产生访存；整寄存器操作的长度规则不同，不合并推断。 |
| VLSP-24 | 所有元素被掩掉 | `!reset && (io_in_valid && io_in_ready && !io_in_bits_uop_vpu_vm && io_in_bits_src_3 == 0)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 输入掩码为空，不能用输出不存在来作为命中条件。 |
| VLSP-25 | 读片段带字节偏移 | `!reset && (io_out_valid && io_out_ready && io_out_bits_reg_offset != 0)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 覆盖非零结果拼接偏移，mask/reg_offset 共同描述连续地址结果的落位。 |

## 操作模式与宽度

| 稳定编号 | 通俗事件 | 完整当前 IO condition | 预期行为（独立检查） | 采样与边界 |
|---|---|---|---|---|
| VLSP-MODE-US-E0 | 接收连续地址，EEW=8 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd128 && io_in_bits_uop_vpu_veew == 2'd0)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 |
| VLSP-MODE-US-E1 | 接收连续地址，EEW=16 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd128 && io_in_bits_uop_vpu_veew == 2'd1)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 |
| VLSP-MODE-US-E2 | 接收连续地址，EEW=32 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd128 && io_in_bits_uop_vpu_veew == 2'd2)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 |
| VLSP-MODE-US-E3 | 接收连续地址，EEW=64 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd128 && io_in_bits_uop_vpu_veew == 2'd3)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 |
| VLSP-MODE-STR-E0 | 接收固定步长，EEW=8 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd192 && io_in_bits_uop_vpu_veew == 2'd0)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 |
| VLSP-MODE-STR-E1 | 接收固定步长，EEW=16 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd192 && io_in_bits_uop_vpu_veew == 2'd1)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 |
| VLSP-MODE-STR-E2 | 接收固定步长，EEW=32 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd192 && io_in_bits_uop_vpu_veew == 2'd2)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 |
| VLSP-MODE-STR-E3 | 接收固定步长，EEW=64 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd192 && io_in_bits_uop_vpu_veew == 2'd3)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 |
| VLSP-MODE-IDXU-E0 | 接收无序索引，EEW=8 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd160 && io_in_bits_uop_vpu_veew == 2'd0)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 |
| VLSP-MODE-IDXU-E1 | 接收无序索引，EEW=16 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd160 && io_in_bits_uop_vpu_veew == 2'd1)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 |
| VLSP-MODE-IDXU-E2 | 接收无序索引，EEW=32 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd160 && io_in_bits_uop_vpu_veew == 2'd2)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 |
| VLSP-MODE-IDXU-E3 | 接收无序索引，EEW=64 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd160 && io_in_bits_uop_vpu_veew == 2'd3)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 |
| VLSP-MODE-IDXO-E0 | 接收有序索引，EEW=8 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd224 && io_in_bits_uop_vpu_veew == 2'd0)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 |
| VLSP-MODE-IDXO-E1 | 接收有序索引，EEW=16 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd224 && io_in_bits_uop_vpu_veew == 2'd1)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 |
| VLSP-MODE-IDXO-E2 | 接收有序索引，EEW=32 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd224 && io_in_bits_uop_vpu_veew == 2'd2)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 |
| VLSP-MODE-IDXO-E3 | 接收有序索引，EEW=64 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd224 && io_in_bits_uop_vpu_veew == 2'd3)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 |
| VLSP-MODE-WHOLE-E0 | 接收整寄存器，EEW=8 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd136 && io_in_bits_uop_vpu_veew == 2'd0)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 |
| VLSP-MODE-WHOLE-E1 | 接收整寄存器，EEW=16 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd136 && io_in_bits_uop_vpu_veew == 2'd1)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 |
| VLSP-MODE-WHOLE-E2 | 接收整寄存器，EEW=32 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd136 && io_in_bits_uop_vpu_veew == 2'd2)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 |
| VLSP-MODE-WHOLE-E3 | 接收整寄存器，EEW=64 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd136 && io_in_bits_uop_vpu_veew == 2'd3)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 |
| VLSP-MODE-MASK-E0 | 接收掩码寄存器，EEW=8 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd139 && io_in_bits_uop_vpu_veew == 2'd0)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 |
| VLSP-MODE-FOF-E0 | 接收首故障，EEW=8 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd144 && io_in_bits_uop_vpu_veew == 2'd0)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 |
| VLSP-MODE-FOF-E1 | 接收首故障，EEW=16 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd144 && io_in_bits_uop_vpu_veew == 2'd1)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 |
| VLSP-MODE-FOF-E2 | 接收首故障，EEW=32 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd144 && io_in_bits_uop_vpu_veew == 2'd2)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 |
| VLSP-MODE-FOF-E3 | 接收首故障，EEW=64 位 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType == 9'd144 && io_in_bits_uop_vpu_veew == 2'd3)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | EEW 是数据元素宽度或索引宽度；索引访存的数据宽度由 SEW 决定。 |

## 向量配置

| 稳定编号 | 通俗事件 | 完整当前 IO condition | 预期行为（独立检查） | 采样与边界 |
|---|---|---|---|---|
| VLSP-CFG-vsew-0 | 接收配置 vsew=0 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_vpu_vsew == 0)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 只统计符合 ISA 寄存器分组/EMUL 约束的实际合法输入；vlmul=4 保留编码排除。 |
| VLSP-CFG-vsew-1 | 接收配置 vsew=1 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_vpu_vsew == 1)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 只统计符合 ISA 寄存器分组/EMUL 约束的实际合法输入；vlmul=4 保留编码排除。 |
| VLSP-CFG-vsew-2 | 接收配置 vsew=2 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_vpu_vsew == 2)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 只统计符合 ISA 寄存器分组/EMUL 约束的实际合法输入；vlmul=4 保留编码排除。 |
| VLSP-CFG-vsew-3 | 接收配置 vsew=3 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_vpu_vsew == 3)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 只统计符合 ISA 寄存器分组/EMUL 约束的实际合法输入；vlmul=4 保留编码排除。 |
| VLSP-CFG-vlmul-0 | 接收配置 vlmul=0 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_vpu_vlmul == 0)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 只统计符合 ISA 寄存器分组/EMUL 约束的实际合法输入；vlmul=4 保留编码排除。 |
| VLSP-CFG-vlmul-1 | 接收配置 vlmul=1 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_vpu_vlmul == 1)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 只统计符合 ISA 寄存器分组/EMUL 约束的实际合法输入；vlmul=4 保留编码排除。 |
| VLSP-CFG-vlmul-2 | 接收配置 vlmul=2 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_vpu_vlmul == 2)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 只统计符合 ISA 寄存器分组/EMUL 约束的实际合法输入；vlmul=4 保留编码排除。 |
| VLSP-CFG-vlmul-3 | 接收配置 vlmul=3 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_vpu_vlmul == 3)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 只统计符合 ISA 寄存器分组/EMUL 约束的实际合法输入；vlmul=4 保留编码排除。 |
| VLSP-CFG-vlmul-5 | 接收配置 vlmul=5 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_vpu_vlmul == 5)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 只统计符合 ISA 寄存器分组/EMUL 约束的实际合法输入；vlmul=4 保留编码排除。 |
| VLSP-CFG-vlmul-6 | 接收配置 vlmul=6 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_vpu_vlmul == 6)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 只统计符合 ISA 寄存器分组/EMUL 约束的实际合法输入；vlmul=4 保留编码排除。 |
| VLSP-CFG-vlmul-7 | 接收配置 vlmul=7 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_vpu_vlmul == 7)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 只统计符合 ISA 寄存器分组/EMUL 约束的实际合法输入；vlmul=4 保留编码排除。 |

## 掩码与起点

| 稳定编号 | 通俗事件 | 完整当前 IO condition | 预期行为（独立检查） | 采样与边界 |
|---|---|---|---|---|
| VLSP-VM-0 | 接收 vm=0 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_vpu_vm == 0)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | vm=1 不使用元素掩码；vm=0 使用 src_3。 |
| VLSP-VM-1 | 接收 vm=1 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_vpu_vm == 1)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | vm=1 不使用元素掩码；vm=0 使用 src_3。 |
| VLSP-VL-1 | 输入 VL=一个元素 | `!reset && (io_in_valid && io_in_ready && io_in_bits_src_4[7:0] == 1)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 整寄存器与其他操作分别解释长度，不将 VL=0 一律视作不访存。 |
| VLSP-VL-MID | 输入 VL 大于 1 且小于 128 | `!reset && (io_in_valid && io_in_ready && io_in_bits_src_4[7:0] > 1 && io_in_bits_src_4[7:0] < 128)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | VL 上限受 SEW/LMUL 约束；只统计实际合法配置。 |
| VLSP-VL-MAX | 输入 VL=128 | `!reset && (io_in_valid && io_in_ready && io_in_bits_src_4[7:0] == 128)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | VL 上限受 SEW/LMUL 约束；只统计实际合法配置。 |

## 地址模式

| 稳定编号 | 通俗事件 | 完整当前 IO condition | 预期行为（独立检查） | 采样与边界 |
|---|---|---|---|---|
| VLSP-STRIDE-ZERO | 固定步长操作数为零 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType[6:5] == 2 && io_in_bits_src_1[63:0] == 0)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 只按本拍步长操作数有符号值分类，不借此推断访问序列已执行。 |
| VLSP-STRIDE-POS | 固定步长操作数为正 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType[6:5] == 2 && !io_in_bits_src_1[63] && io_in_bits_src_1[63:0] != 0)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 只按本拍步长操作数有符号值分类，不借此推断访问序列已执行。 |
| VLSP-STRIDE-NEG | 固定步长操作数为负 | `!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType[6:5] == 2 && io_in_bits_src_1[63])` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 只按本拍步长操作数有符号值分类，不借此推断访问序列已执行。 |

## 片段输出

| 稳定编号 | 通俗事件 | 完整当前 IO condition | 预期行为（独立检查） | 采样与边界 |
|---|---|---|---|---|
| VLSP-OUT-W0 | 发出片段大小编码 0 | `!reset && (io_out_valid && io_out_ready && io_out_bits_alignedType == 0)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 0/1/2/3 对应 1/2/4/8 字节，4 为连续地址 16 字节片段。 |
| VLSP-OUT-W1 | 发出片段大小编码 1 | `!reset && (io_out_valid && io_out_ready && io_out_bits_alignedType == 1)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 0/1/2/3 对应 1/2/4/8 字节，4 为连续地址 16 字节片段。 |
| VLSP-OUT-W2 | 发出片段大小编码 2 | `!reset && (io_out_valid && io_out_ready && io_out_bits_alignedType == 2)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 0/1/2/3 对应 1/2/4/8 字节，4 为连续地址 16 字节片段。 |
| VLSP-OUT-W3 | 发出片段大小编码 3 | `!reset && (io_out_valid && io_out_ready && io_out_bits_alignedType == 3)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 0/1/2/3 对应 1/2/4/8 字节，4 为连续地址 16 字节片段。 |
| VLSP-OUT-W4 | 发出片段大小编码 4 | `!reset && (io_out_valid && io_out_ready && io_out_bits_alignedType == 4)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | 0/1/2/3 对应 1/2/4/8 字节，4 为连续地址 16 字节片段。 |

## 合并项申请

| 稳定编号 | 通俗事件 | 完整当前 IO condition | 预期行为（独立检查） | 采样与边界 |
|---|---|---|---|---|
| VLSP-ALLOC-ONE | 申请 1 个活动片段 | `!reset && (io_toMergeBuffer_req_valid && io_toMergeBuffer_req_ready && io_toMergeBuffer_req_bits_flowNum == 1)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | flowNum 是当前微操作的活动访存片段数。 |
| VLSP-ALLOC-TWO | 申请 2 个活动片段 | `!reset && (io_toMergeBuffer_req_valid && io_toMergeBuffer_req_ready && io_toMergeBuffer_req_bits_flowNum == 2)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | flowNum 是当前微操作的活动访存片段数。 |
| VLSP-ALLOC-MULTI | 申请多于 2 个活动片段 | `!reset && (io_toMergeBuffer_req_valid && io_toMergeBuffer_req_ready && io_toMergeBuffer_req_bits_flowNum > 2)` | 检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。 | flowNum 是当前微操作的活动访存片段数。 |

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
| `io_toMergeBuffer_req_bits_uop_vpu_vl` | output | `[7:0]` |
| `io_toMergeBuffer_req_bits_uop_vpu_nf` | output | `[2:0]` |
| `io_toMergeBuffer_req_bits_uop_vpu_veew` | output | `[1:0]` |
| `io_toMergeBuffer_req_bits_uop_uopIdx` | output | `[6:0]` |
| `io_toMergeBuffer_req_bits_uop_pdest` | output | `[7:0]` |
| `io_toMergeBuffer_req_bits_uop_robIdx_flag` | output | `1` |
| `io_toMergeBuffer_req_bits_uop_robIdx_value` | output | `[7:0]` |
| `io_toMergeBuffer_req_bits_data` | output | `[127:0]` |
| `io_toMergeBuffer_req_bits_vdIdx` | output | `[2:0]` |
| `io_toMergeBuffer_req_bits_fof` | output | `1` |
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
| `io_out_bits_uop_exceptionVec_4` | output | `1` |
| `io_out_bits_uop_exceptionVec_5` | output | `1` |
| `io_out_bits_uop_exceptionVec_13` | output | `1` |
| `io_out_bits_uop_exceptionVec_19` | output | `1` |
| `io_out_bits_uop_exceptionVec_21` | output | `1` |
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
| `io_threshold_valid` | input | `1` |
| `io_threshold_bits_robIdx_flag` | input | `1` |
| `io_threshold_bits_robIdx_value` | input | `[7:0]` |
| `io_threshold_bits_uopIdx` | input | `[6:0]` |
| `io_fromPipeline_0_valid` | input | `1` |
| `io_fromPipeline_0_bits_mBIndex` | input | `[3:0]` |
| `io_fromPipeline_1_valid` | input | `1` |
| `io_fromPipeline_1_bits_mBIndex` | input | `[3:0]` |
| `io_fromPipeline_2_valid` | input | `1` |
| `io_fromPipeline_2_bits_mBIndex` | input | `[3:0]` |

## 独立复查与统一采样门控

本文件的正式条件在 `MemBlock.clock` 上升沿更新前采样；`MemBlock.reset==0` 且当前观察实例的 `reset==0`，参与表达式的端口没有 X/Z 时才记录。多实例分别采集，当前 IO 事件不解释为未记录的历史过程。

[本模块独立复查记录](../module_review_special.md)。当前有效/排除条目以正式 catalog 和最终汇总为准；复查记录中的数量保留各轮核验时点。
