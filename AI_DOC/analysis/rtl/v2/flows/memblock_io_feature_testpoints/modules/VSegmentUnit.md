# VSegmentUnit 一级模块 IO 特性分析

版本：V2；分支：`mem_ut_uvm_v2`；核验日期：2026-11-29。

把每个元素包含多个字段的分段向量访存，转换为翻译、缓存读或 Sbuffer 写，并汇总结果与异常。

## 来源与真实边界

- Scala 主要依据：`src/main/scala/xiangshan/mem/vector/VSegmentUnit.scala:71`。
- 生成 Verilog 准则：`build/rtl/VSegmentUnit.sv:58`。SHA-256：`5799b0a60adde8f2696e0c4734c7364ac5c047ea3245cc1d7d02dcaef0808f90`。
- MemBlock 真实一级实例：`MemBlock.inner_vSegmentUnit`（`build/rtl/MemBlock.sv:18342`）。
- 不展开模块内部二级实例。端口方向和位宽以文末完整清单为准。

## 采样、术语与合法边界

所有正式条件只使用本模块本拍 IO，统一在模块 clock 上升沿读取更新前值；每条 active condition 已包含 `!reset`。未知值不作为命中。接收事件使用真实 valid 与 ready；没有 ready 的通道只用 valid。每条条件命中只说明所命名事件发生，不能代替数据、顺序、异常优先级正确性检查。

微操作是一份执行工作；片段是其中一次访存；mBIndex 标记合并项。VL 是有效元素数量，vstart 是起始元素位置，EEW 是内存或索引元素宽度，SEW 是数据元素宽度，LMUL 是寄存器组倍率。掩码控制元素是否参与。FOF 为首故障语义：后续元素故障可缩短 VL，首个应报告异常仍需异常处理。预取是提前请求可能要使用的缓存行，不是完成架构 load。

枚举证据：向量操作编码见 `src/main/scala/xiangshan/package.scala:93-145`；地址模式见 `src/main/scala/xiangshan/mem/vector/VecCommon.scala:89-95`；TriggerAction 见 `src/main/scala/xiangshan/Bundle.scala:755-766`（0 断点、1 调试、15 无动作，不能用非零判断动作）；PBMT 见 `src/main/scala/xiangshan/cache/mmu/MMUBundle.scala:435-445`；预取来源见 `src/main/scala/xiangshan/mem/prefetch/L1PrefetchInterface.scala:30-40` 和 `utility/src/main/scala/utility/TLUtils/BusKeyField.scala:24-38`。

合法性限定：不把保留编码、超出寄存器组限制的 NF/LMUL/EEW 组合、违反上游 admission 的输入计入正向覆盖目标。本表分别覆盖可合法出现的分类值，不要求全部分类做笛卡尔交叉。实例内裸索引不能用于跨实例配对。

输入 src_0 为基地址，src_1 为步长或索引向量，src_2 为向量数据/旧目的数据，src_3 为元素掩码，src_4 低 8 位为 VL。依据 `src/main/scala/xiangshan/backend/Bundles.scala:973-978`。

当前生成端口没有 redirect、in_ready、uopwriteback_ready、DTLB ready、feedback_hit。PMP 不具有当拍有效标志，相关事务归属场景列为 excluded；延迟错误输入位由上游 LoadPipe 的 s3_valid 门控，但共享端口不能证明该错误属于当前分段事务。

## 接口事件

| 稳定编号 | 通俗事件 | 完整当前 IO condition | 预期行为（独立检查） | 采样与边界 |
|---|---|---|---|---|
| VSEG-01 | 接收多字段分段访存 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf != 0)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | nf 编码为字段数减一，1..7 对应 2..8 字段。实际接口没有 in_ready。 |
| VSEG-02 | 连续地址分段输入 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf != 0 && io_in_bits_uop_fuOpType[6:5] == 2'b00)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 对合法分段 load/store 输入适用，按 nf 分类。 |
| VSEG-03 | 固定步长分段输入 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf != 0 && io_in_bits_uop_fuOpType[6:5] == 2'b10)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | src_1 为固定步长。 |
| VSEG-04 | 索引分段输入 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf != 0 && io_in_bits_uop_fuOpType[5])` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | mop=01/11 分别覆盖无序/有序索引类别，src_1 为索引向量。 |
| VSEG-05 | 掩码分段输入 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf != 0 && !io_in_bits_uop_vpu_vm && io_in_bits_src_3 != 0 && io_in_bits_src_3 != 128'hffffffffffffffffffffffffffffffff)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 只覆盖输入掩码有开有关；实际当前元素是否活动由请求事件另记。 |
| VSEG-06 | 非零起点的分段输入 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf != 0 && io_in_bits_uop_vpu_vstart != 0)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 从指定元素继续执行。 |
| VSEG-07 | 向 DTLB 发出读翻译 | `!reset && (io_dtlb_req_valid && io_dtlb_req_bits_cmd == 3'd0)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 无 req_ready，valid 即请求事件。按 size=0/1/2/3 分类元素大小。 |
| VSEG-08 | 向 DTLB 发出写翻译 | `!reset && (io_dtlb_req_valid && io_dtlb_req_bits_cmd == 3'd1)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 按字段间地址关系检查需由 IO 请求序列关联，当前仓只统计翻译命令。 |
| VSEG-09 | 收到翻译缺失响应 | `!reset && (io_dtlb_resp_valid && io_dtlb_resp_bits_miss)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 该元素尚未得到可用翻译，后续会重试；重复翻译行为正确性另检。 |
| VSEG-10 | 非 miss 翻译响应带读页故障 | `!reset && (io_dtlb_resp_valid && !io_dtlb_resp_bits_miss && io_dtlb_resp_bits_excp_0_pf_ld)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 同理分别覆盖 pf_st/gpf_ld/gpf_st/af_ld/af_st。非 miss 不代表无异常。 |
| VSEG-11 | 收到非缓存属性翻译 | `!reset && (io_dtlb_resp_valid && !io_dtlb_resp_bits_miss && (io_dtlb_resp_bits_pbmt_0 == 1 \|\| io_dtlb_resp_bits_pbmt_0 == 2))` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | PBMT=1/2 分别统计；保留的 3 不纳入合法覆盖目标。分段路径将非缓存属性视作访问故障。 |
| VSEG-13 | 要求清空旧存储 | `!reset && (io_flush_sbuffer_valid && !io_flush_sbuffer_empty)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 分段处理使用已有 Sbuffer 空状态协调顺序。不能解读为段内所有访存已完成。 |
| VSEG-14 | 分段读请求被缓存接收 | `!reset && (io_rdcache_req_valid && io_rdcache_req_ready)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 按 io_rdcache_is128Req=0/1 分类跨 16 字节拆分形式。 |
| VSEG-15 | 分段读请求遇到背压 | `!reset && (io_rdcache_req_valid && !io_rdcache_req_ready)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 当前缓存请求未被接收。 |
| VSEG-16 | 缓存返回 miss | `!reset && (io_rdcache_resp_valid && io_rdcache_resp_bits_miss)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 重试触发输入；重试是否最终成功属于检查。 |
| VSEG-17 | 缓存响应遇到 bank 冲突 | `!reset && (io_rdcache_resp_valid && io_rdcache_s2_bank_conflict)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 同拍响应与冲突触发；不能用 miss 位替代 bank 冲突。 |
| VSEG-19 | 分段写数据被 Sbuffer 接收 | `!reset && (io_sbuffer_valid && io_sbuffer_ready)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 按 mask 的满/部分、addr 与 vaddr 低位分类，data 是真实存储数据入口。 |
| VSEG-20 | 分段写遇到 Sbuffer 背压 | `!reset && (io_sbuffer_valid && !io_sbuffer_ready)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 与读缓存背压分别统计。 |
| VSEG-21 | 产生分段写回结果 | `!reset && (io_uopwriteback_valid)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 实际没有 uopwriteback_ready，valid 即事件；按 nf、异常位、vstart、vl 分类。 |
| VSEG-22 | 上报异常地址信息 | `!reset && (io_exceptionInfo_valid)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 真实输出仅含 vaddr/gpaddr/isForVSnonLeafPTE，未保留 robidx/uopidx/vstart；关联身份须用同拍或对应写回接口核验。 |
| VSEG-23 | 向发射侧报告完成 | `!reset && (io_feedback_valid)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 真实 feedback 仅保留 sqIdx/lqIdx；没有 hit 输出，不能编造 hit 条件。 |
| VSEG-24 | FOF 修正长度微操作输入 | `!reset && (io_in_valid && io_in_bits_uop_fuOpType == 9'h090 && io_in_bits_uop_vpu_lastUop)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 分段 FOF 有自身 VL 处理，不经过 VfofBuffer。该仓记录修正长度微操作输入。 |
| VSEG-25 | 收到客户机页故障翻译 | `!reset && (io_dtlb_resp_valid && !io_dtlb_resp_bits_miss && (io_dtlb_resp_bits_excp_0_gpf_ld \|\| io_dtlb_resp_bits_excp_0_gpf_st))` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 按读/写和 isForVSnonLeafPTE 分类客户机页故障输入。 |
| VSEG-27 | 写回带硬件错误 | `!reset && (io_uopwriteback_valid && io_uopwriteback_bits_uop_exceptionVec_19)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 硬件错误输出作为独立事件；不与缓存错误输入强制同拍。 |
| VSEG-28 | 跨 16 字节边界的缓存请求形式 | `!reset && (io_rdcache_req_valid && io_rdcache_req_ready && !io_rdcache_is128Req)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | is128Req=0 表示跨 16 字节边界的拆分请求形式，不代表所有非对齐访问；不能只凭此条件声称已经完成两次拆分读取。 |
| VSEG-29 | 空元素掩码输入 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf != 0 && !io_in_bits_uop_vpu_vm && io_in_bits_src_3 == 0)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 空掩码输入与真实访存请求分别记仓，避免用“没请求”推断覆盖。 |

## 缓存错误

| 稳定编号 | 通俗事件 | 完整当前 IO condition | 预期行为（独立检查） | 采样与边界 |
|---|---|---|---|---|
| VSEG-18-denied | 延迟缓存错误输入位：denied | `!reset && (io_rdcache_resp_bits_tl_error_delayed_tl_denied)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 仅报告输入位当前置位；上游 LoadPipe 已按 s3_valid 门控。此端口共享读通路，不宣称错误一定属于当前分段指令，也不与 s2 的 resp_valid 相与。 |
| VSEG-18-corrupt | 延迟缓存错误输入位：corrupt | `!reset && (io_rdcache_resp_bits_tl_error_delayed_tl_corrupt)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 仅报告输入位当前置位；上游 LoadPipe 已按 s3_valid 门控。此端口共享读通路，不宣称错误一定属于当前分段指令，也不与 s2 的 resp_valid 相与。 |

## 异常与调试

| 稳定编号 | 通俗事件 | 完整当前 IO condition | 预期行为（独立检查） | 采样与边界 |
|---|---|---|---|---|
| VSEG-26-L0-A0 | 写回带触发器动作：断点异常 | `!reset && (io_uopwriteback_valid && io_uopwriteback_bits_uop_trigger == 4'd0)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | TriggerAction 0=断点异常、1=调试模式、15=无动作；trace 2/3/4 在当前生成路径无来源，不进正向分母。 |
| VSEG-26-L0-A1 | 写回带触发器动作：进入调试模式 | `!reset && (io_uopwriteback_valid && io_uopwriteback_bits_uop_trigger == 4'd1)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | TriggerAction 0=断点异常、1=调试模式、15=无动作；trace 2/3/4 在当前生成路径无来源，不进正向分母。 |
| VSEG-26-L0-A15 | 写回结果未携带触发器动作 | `!reset && (io_uopwriteback_valid && io_uopwriteback_bits_uop_trigger == 4'd15)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | TriggerAction 0=断点异常、1=调试模式、15=无动作；trace 2/3/4 在当前生成路径无来源，不进正向分母。 |
| VSEG-EXOUT-3 | 分段写回带异常：断点 | `!reset && (io_uopwriteback_valid && io_uopwriteback_bits_uop_exceptionVec_3)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 真实生成写回异常位；分别统计，预期另检。 |
| VSEG-EXOUT-5 | 分段写回带异常：读访问故障 | `!reset && (io_uopwriteback_valid && io_uopwriteback_bits_uop_exceptionVec_5)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 真实生成写回异常位；分别统计，预期另检。 |
| VSEG-EXOUT-7 | 分段写回带异常：写访问故障 | `!reset && (io_uopwriteback_valid && io_uopwriteback_bits_uop_exceptionVec_7)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 真实生成写回异常位；分别统计，预期另检。 |
| VSEG-EXOUT-13 | 分段写回带异常：读页故障 | `!reset && (io_uopwriteback_valid && io_uopwriteback_bits_uop_exceptionVec_13)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 真实生成写回异常位；分别统计，预期另检。 |
| VSEG-EXOUT-15 | 分段写回带异常：写页故障 | `!reset && (io_uopwriteback_valid && io_uopwriteback_bits_uop_exceptionVec_15)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 真实生成写回异常位；分别统计，预期另检。 |
| VSEG-EXOUT-21 | 分段写回带异常：读客户机页故障 | `!reset && (io_uopwriteback_valid && io_uopwriteback_bits_uop_exceptionVec_21)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 真实生成写回异常位；分别统计，预期另检。 |
| VSEG-EXOUT-23 | 分段写回带异常：写客户机页故障 | `!reset && (io_uopwriteback_valid && io_uopwriteback_bits_uop_exceptionVec_23)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 真实生成写回异常位；分别统计，预期另检。 |

## 分段操作与字段

| 稳定编号 | 通俗事件 | 完整当前 IO condition | 预期行为（独立检查） | 采样与边界 |
|---|---|---|---|---|
| VSEG-NF-1 | 输入 2 字段分段操作 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf == 1)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | nf 编码为字段数减一；只统计满足总寄存器组大小约束的合法输入。 |
| VSEG-NF-2 | 输入 3 字段分段操作 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf == 2)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | nf 编码为字段数减一；只统计满足总寄存器组大小约束的合法输入。 |
| VSEG-NF-3 | 输入 4 字段分段操作 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf == 3)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | nf 编码为字段数减一；只统计满足总寄存器组大小约束的合法输入。 |
| VSEG-NF-4 | 输入 5 字段分段操作 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf == 4)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | nf 编码为字段数减一；只统计满足总寄存器组大小约束的合法输入。 |
| VSEG-NF-5 | 输入 6 字段分段操作 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf == 5)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | nf 编码为字段数减一；只统计满足总寄存器组大小约束的合法输入。 |
| VSEG-NF-6 | 输入 7 字段分段操作 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf == 6)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | nf 编码为字段数减一；只统计满足总寄存器组大小约束的合法输入。 |
| VSEG-NF-7 | 输入 8 字段分段操作 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf == 7)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | nf 编码为字段数减一；只统计满足总寄存器组大小约束的合法输入。 |
| VSEG-LD-M0-E0 | 分段读 连续地址，EEW=8 位 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf != 0 && io_in_bits_uop_fuOpType[8:7] == 1 && io_in_bits_uop_fuOpType[6:5] == 0 && io_in_bits_uop_vpu_veew == 0)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 模式 0=连续、1=无序索引、2=固定步长、3=有序索引；索引 EEW 指索引宽度，SEW 指数据宽度。 |
| VSEG-LD-M0-E1 | 分段读 连续地址，EEW=16 位 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf != 0 && io_in_bits_uop_fuOpType[8:7] == 1 && io_in_bits_uop_fuOpType[6:5] == 0 && io_in_bits_uop_vpu_veew == 1)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 模式 0=连续、1=无序索引、2=固定步长、3=有序索引；索引 EEW 指索引宽度，SEW 指数据宽度。 |
| VSEG-LD-M0-E2 | 分段读 连续地址，EEW=32 位 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf != 0 && io_in_bits_uop_fuOpType[8:7] == 1 && io_in_bits_uop_fuOpType[6:5] == 0 && io_in_bits_uop_vpu_veew == 2)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 模式 0=连续、1=无序索引、2=固定步长、3=有序索引；索引 EEW 指索引宽度，SEW 指数据宽度。 |
| VSEG-LD-M0-E3 | 分段读 连续地址，EEW=64 位 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf != 0 && io_in_bits_uop_fuOpType[8:7] == 1 && io_in_bits_uop_fuOpType[6:5] == 0 && io_in_bits_uop_vpu_veew == 3)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 模式 0=连续、1=无序索引、2=固定步长、3=有序索引；索引 EEW 指索引宽度，SEW 指数据宽度。 |
| VSEG-LD-M1-E0 | 分段读 无序索引，EEW=8 位 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf != 0 && io_in_bits_uop_fuOpType[8:7] == 1 && io_in_bits_uop_fuOpType[6:5] == 1 && io_in_bits_uop_vpu_veew == 0)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 模式 0=连续、1=无序索引、2=固定步长、3=有序索引；索引 EEW 指索引宽度，SEW 指数据宽度。 |
| VSEG-LD-M1-E1 | 分段读 无序索引，EEW=16 位 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf != 0 && io_in_bits_uop_fuOpType[8:7] == 1 && io_in_bits_uop_fuOpType[6:5] == 1 && io_in_bits_uop_vpu_veew == 1)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 模式 0=连续、1=无序索引、2=固定步长、3=有序索引；索引 EEW 指索引宽度，SEW 指数据宽度。 |
| VSEG-LD-M1-E2 | 分段读 无序索引，EEW=32 位 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf != 0 && io_in_bits_uop_fuOpType[8:7] == 1 && io_in_bits_uop_fuOpType[6:5] == 1 && io_in_bits_uop_vpu_veew == 2)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 模式 0=连续、1=无序索引、2=固定步长、3=有序索引；索引 EEW 指索引宽度，SEW 指数据宽度。 |
| VSEG-LD-M1-E3 | 分段读 无序索引，EEW=64 位 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf != 0 && io_in_bits_uop_fuOpType[8:7] == 1 && io_in_bits_uop_fuOpType[6:5] == 1 && io_in_bits_uop_vpu_veew == 3)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 模式 0=连续、1=无序索引、2=固定步长、3=有序索引；索引 EEW 指索引宽度，SEW 指数据宽度。 |
| VSEG-LD-M2-E0 | 分段读 固定步长，EEW=8 位 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf != 0 && io_in_bits_uop_fuOpType[8:7] == 1 && io_in_bits_uop_fuOpType[6:5] == 2 && io_in_bits_uop_vpu_veew == 0)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 模式 0=连续、1=无序索引、2=固定步长、3=有序索引；索引 EEW 指索引宽度，SEW 指数据宽度。 |
| VSEG-LD-M2-E1 | 分段读 固定步长，EEW=16 位 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf != 0 && io_in_bits_uop_fuOpType[8:7] == 1 && io_in_bits_uop_fuOpType[6:5] == 2 && io_in_bits_uop_vpu_veew == 1)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 模式 0=连续、1=无序索引、2=固定步长、3=有序索引；索引 EEW 指索引宽度，SEW 指数据宽度。 |
| VSEG-LD-M2-E2 | 分段读 固定步长，EEW=32 位 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf != 0 && io_in_bits_uop_fuOpType[8:7] == 1 && io_in_bits_uop_fuOpType[6:5] == 2 && io_in_bits_uop_vpu_veew == 2)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 模式 0=连续、1=无序索引、2=固定步长、3=有序索引；索引 EEW 指索引宽度，SEW 指数据宽度。 |
| VSEG-LD-M2-E3 | 分段读 固定步长，EEW=64 位 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf != 0 && io_in_bits_uop_fuOpType[8:7] == 1 && io_in_bits_uop_fuOpType[6:5] == 2 && io_in_bits_uop_vpu_veew == 3)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 模式 0=连续、1=无序索引、2=固定步长、3=有序索引；索引 EEW 指索引宽度，SEW 指数据宽度。 |
| VSEG-LD-M3-E0 | 分段读 有序索引，EEW=8 位 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf != 0 && io_in_bits_uop_fuOpType[8:7] == 1 && io_in_bits_uop_fuOpType[6:5] == 3 && io_in_bits_uop_vpu_veew == 0)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 模式 0=连续、1=无序索引、2=固定步长、3=有序索引；索引 EEW 指索引宽度，SEW 指数据宽度。 |
| VSEG-LD-M3-E1 | 分段读 有序索引，EEW=16 位 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf != 0 && io_in_bits_uop_fuOpType[8:7] == 1 && io_in_bits_uop_fuOpType[6:5] == 3 && io_in_bits_uop_vpu_veew == 1)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 模式 0=连续、1=无序索引、2=固定步长、3=有序索引；索引 EEW 指索引宽度，SEW 指数据宽度。 |
| VSEG-LD-M3-E2 | 分段读 有序索引，EEW=32 位 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf != 0 && io_in_bits_uop_fuOpType[8:7] == 1 && io_in_bits_uop_fuOpType[6:5] == 3 && io_in_bits_uop_vpu_veew == 2)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 模式 0=连续、1=无序索引、2=固定步长、3=有序索引；索引 EEW 指索引宽度，SEW 指数据宽度。 |
| VSEG-LD-M3-E3 | 分段读 有序索引，EEW=64 位 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf != 0 && io_in_bits_uop_fuOpType[8:7] == 1 && io_in_bits_uop_fuOpType[6:5] == 3 && io_in_bits_uop_vpu_veew == 3)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 模式 0=连续、1=无序索引、2=固定步长、3=有序索引；索引 EEW 指索引宽度，SEW 指数据宽度。 |
| VSEG-ST-M0-E0 | 分段写 连续地址，EEW=8 位 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf != 0 && io_in_bits_uop_fuOpType[8:7] == 2 && io_in_bits_uop_fuOpType[6:5] == 0 && io_in_bits_uop_vpu_veew == 0)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 模式 0=连续、1=无序索引、2=固定步长、3=有序索引；索引 EEW 指索引宽度，SEW 指数据宽度。 |
| VSEG-ST-M0-E1 | 分段写 连续地址，EEW=16 位 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf != 0 && io_in_bits_uop_fuOpType[8:7] == 2 && io_in_bits_uop_fuOpType[6:5] == 0 && io_in_bits_uop_vpu_veew == 1)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 模式 0=连续、1=无序索引、2=固定步长、3=有序索引；索引 EEW 指索引宽度，SEW 指数据宽度。 |
| VSEG-ST-M0-E2 | 分段写 连续地址，EEW=32 位 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf != 0 && io_in_bits_uop_fuOpType[8:7] == 2 && io_in_bits_uop_fuOpType[6:5] == 0 && io_in_bits_uop_vpu_veew == 2)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 模式 0=连续、1=无序索引、2=固定步长、3=有序索引；索引 EEW 指索引宽度，SEW 指数据宽度。 |
| VSEG-ST-M0-E3 | 分段写 连续地址，EEW=64 位 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf != 0 && io_in_bits_uop_fuOpType[8:7] == 2 && io_in_bits_uop_fuOpType[6:5] == 0 && io_in_bits_uop_vpu_veew == 3)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 模式 0=连续、1=无序索引、2=固定步长、3=有序索引；索引 EEW 指索引宽度，SEW 指数据宽度。 |
| VSEG-ST-M1-E0 | 分段写 无序索引，EEW=8 位 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf != 0 && io_in_bits_uop_fuOpType[8:7] == 2 && io_in_bits_uop_fuOpType[6:5] == 1 && io_in_bits_uop_vpu_veew == 0)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 模式 0=连续、1=无序索引、2=固定步长、3=有序索引；索引 EEW 指索引宽度，SEW 指数据宽度。 |
| VSEG-ST-M1-E1 | 分段写 无序索引，EEW=16 位 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf != 0 && io_in_bits_uop_fuOpType[8:7] == 2 && io_in_bits_uop_fuOpType[6:5] == 1 && io_in_bits_uop_vpu_veew == 1)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 模式 0=连续、1=无序索引、2=固定步长、3=有序索引；索引 EEW 指索引宽度，SEW 指数据宽度。 |
| VSEG-ST-M1-E2 | 分段写 无序索引，EEW=32 位 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf != 0 && io_in_bits_uop_fuOpType[8:7] == 2 && io_in_bits_uop_fuOpType[6:5] == 1 && io_in_bits_uop_vpu_veew == 2)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 模式 0=连续、1=无序索引、2=固定步长、3=有序索引；索引 EEW 指索引宽度，SEW 指数据宽度。 |
| VSEG-ST-M1-E3 | 分段写 无序索引，EEW=64 位 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf != 0 && io_in_bits_uop_fuOpType[8:7] == 2 && io_in_bits_uop_fuOpType[6:5] == 1 && io_in_bits_uop_vpu_veew == 3)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 模式 0=连续、1=无序索引、2=固定步长、3=有序索引；索引 EEW 指索引宽度，SEW 指数据宽度。 |
| VSEG-ST-M2-E0 | 分段写 固定步长，EEW=8 位 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf != 0 && io_in_bits_uop_fuOpType[8:7] == 2 && io_in_bits_uop_fuOpType[6:5] == 2 && io_in_bits_uop_vpu_veew == 0)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 模式 0=连续、1=无序索引、2=固定步长、3=有序索引；索引 EEW 指索引宽度，SEW 指数据宽度。 |
| VSEG-ST-M2-E1 | 分段写 固定步长，EEW=16 位 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf != 0 && io_in_bits_uop_fuOpType[8:7] == 2 && io_in_bits_uop_fuOpType[6:5] == 2 && io_in_bits_uop_vpu_veew == 1)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 模式 0=连续、1=无序索引、2=固定步长、3=有序索引；索引 EEW 指索引宽度，SEW 指数据宽度。 |
| VSEG-ST-M2-E2 | 分段写 固定步长，EEW=32 位 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf != 0 && io_in_bits_uop_fuOpType[8:7] == 2 && io_in_bits_uop_fuOpType[6:5] == 2 && io_in_bits_uop_vpu_veew == 2)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 模式 0=连续、1=无序索引、2=固定步长、3=有序索引；索引 EEW 指索引宽度，SEW 指数据宽度。 |
| VSEG-ST-M2-E3 | 分段写 固定步长，EEW=64 位 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf != 0 && io_in_bits_uop_fuOpType[8:7] == 2 && io_in_bits_uop_fuOpType[6:5] == 2 && io_in_bits_uop_vpu_veew == 3)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 模式 0=连续、1=无序索引、2=固定步长、3=有序索引；索引 EEW 指索引宽度，SEW 指数据宽度。 |
| VSEG-ST-M3-E0 | 分段写 有序索引，EEW=8 位 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf != 0 && io_in_bits_uop_fuOpType[8:7] == 2 && io_in_bits_uop_fuOpType[6:5] == 3 && io_in_bits_uop_vpu_veew == 0)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 模式 0=连续、1=无序索引、2=固定步长、3=有序索引；索引 EEW 指索引宽度，SEW 指数据宽度。 |
| VSEG-ST-M3-E1 | 分段写 有序索引，EEW=16 位 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf != 0 && io_in_bits_uop_fuOpType[8:7] == 2 && io_in_bits_uop_fuOpType[6:5] == 3 && io_in_bits_uop_vpu_veew == 1)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 模式 0=连续、1=无序索引、2=固定步长、3=有序索引；索引 EEW 指索引宽度，SEW 指数据宽度。 |
| VSEG-ST-M3-E2 | 分段写 有序索引，EEW=32 位 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf != 0 && io_in_bits_uop_fuOpType[8:7] == 2 && io_in_bits_uop_fuOpType[6:5] == 3 && io_in_bits_uop_vpu_veew == 2)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 模式 0=连续、1=无序索引、2=固定步长、3=有序索引；索引 EEW 指索引宽度，SEW 指数据宽度。 |
| VSEG-ST-M3-E3 | 分段写 有序索引，EEW=64 位 | `!reset && (io_in_valid && io_in_bits_uop_vpu_nf != 0 && io_in_bits_uop_fuOpType[8:7] == 2 && io_in_bits_uop_fuOpType[6:5] == 3 && io_in_bits_uop_vpu_veew == 3)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 模式 0=连续、1=无序索引、2=固定步长、3=有序索引；索引 EEW 指索引宽度，SEW 指数据宽度。 |

## 翻译与属性

| 稳定编号 | 通俗事件 | 完整当前 IO condition | 预期行为（独立检查） | 采样与边界 |
|---|---|---|---|---|
| VSEG-TLB-pf_st | 非 miss 翻译响应带 写页故障 | `!reset && (io_dtlb_resp_valid && !io_dtlb_resp_bits_miss && io_dtlb_resp_bits_excp_0_pf_st)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 异常输入事件，不假定当拍已有异常写回。 |
| VSEG-TLB-gpf_ld | 非 miss 翻译响应带 读客户机页故障 | `!reset && (io_dtlb_resp_valid && !io_dtlb_resp_bits_miss && io_dtlb_resp_bits_excp_0_gpf_ld)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 异常输入事件，不假定当拍已有异常写回。 |
| VSEG-TLB-gpf_st | 非 miss 翻译响应带 写客户机页故障 | `!reset && (io_dtlb_resp_valid && !io_dtlb_resp_bits_miss && io_dtlb_resp_bits_excp_0_gpf_st)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 异常输入事件，不假定当拍已有异常写回。 |
| VSEG-TLB-af_ld | 非 miss 翻译响应带 读访问故障 | `!reset && (io_dtlb_resp_valid && !io_dtlb_resp_bits_miss && io_dtlb_resp_bits_excp_0_af_ld)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 异常输入事件，不假定当拍已有异常写回。 |
| VSEG-TLB-af_st | 非 miss 翻译响应带 写访问故障 | `!reset && (io_dtlb_resp_valid && !io_dtlb_resp_bits_miss && io_dtlb_resp_bits_excp_0_af_st)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 异常输入事件，不假定当拍已有异常写回。 |
| VSEG-PBMT-0 | 非 miss 翻译属性 PBMT=0 | `!reset && (io_dtlb_resp_valid && !io_dtlb_resp_bits_miss && io_dtlb_resp_bits_pbmt_0 == 0)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 0 随 PMA，1 非缓存主存，2 IO；3 保留编码不进合法分母。 |
| VSEG-PBMT-1 | 非 miss 翻译属性 PBMT=1 | `!reset && (io_dtlb_resp_valid && !io_dtlb_resp_bits_miss && io_dtlb_resp_bits_pbmt_0 == 1)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 0 随 PMA，1 非缓存主存，2 IO；3 保留编码不进合法分母。 |
| VSEG-PBMT-2 | 非 miss 翻译属性 PBMT=2 | `!reset && (io_dtlb_resp_valid && !io_dtlb_resp_bits_miss && io_dtlb_resp_bits_pbmt_0 == 2)` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 0 随 PMA，1 非缓存主存，2 IO；3 保留编码不进合法分母。 |

## 排除项与 review 状态

- `VSegmentUnit-EX-PMP`：权限结果属于当前事务的拒绝场景。排除原因：当前 IO 组合不能证明权限结果的事务归属；时序 checker 可在授权实现时建立关联，本任务不使用历史 condition。

不使用历史采样辅助状态建立正式条件。需要“先发生 A、再发生 B 且同事务”的正确性目标交由独立 checker；当前 IO 不足时，不把并发相关当作原目标已覆盖。本轮 module_infrastructure 已完成独立静态复查并修正记录的问题，结论见 ../module_review_special.md。未运行仿真，不声称已命中。


## 独立复查补充与明确排除

| 稳定编号 | 通俗事件 | 完整当前 IO condition | 预期行为（独立检查） | 采样与边界 |
|---|---|---|---|---|
| VSegmentUnit-EX-PMP | 权限结果属于当前事务的拒绝场景 | `1'b0` | 检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。 | 权限结果本身没有当前事务有效标志；不能将当前请求或响应直接相与代替延迟归属。 **排除：当前 IO 组合不能证明权限结果的事务归属；时序 checker 可在授权实现时建立关联，本任务不使用历史 condition。** |

## 完整真实 IO 清单

| 信号 | 方向 | 位宽 |
|---|---|---|
| `clock` | input | `1` |
| `reset` | input | `1` |
| `io_in_valid` | input | `1` |
| `io_in_bits_uop_fuType` | input | `[34:0]` |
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
| `io_in_bits_uop_vpu_lastUop` | input | `1` |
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
| `io_uopwriteback_valid` | output | `1` |
| `io_uopwriteback_bits_uop_exceptionVec_3` | output | `1` |
| `io_uopwriteback_bits_uop_exceptionVec_5` | output | `1` |
| `io_uopwriteback_bits_uop_exceptionVec_7` | output | `1` |
| `io_uopwriteback_bits_uop_exceptionVec_13` | output | `1` |
| `io_uopwriteback_bits_uop_exceptionVec_15` | output | `1` |
| `io_uopwriteback_bits_uop_exceptionVec_19` | output | `1` |
| `io_uopwriteback_bits_uop_exceptionVec_21` | output | `1` |
| `io_uopwriteback_bits_uop_exceptionVec_23` | output | `1` |
| `io_uopwriteback_bits_uop_trigger` | output | `[3:0]` |
| `io_uopwriteback_bits_uop_fuOpType` | output | `[8:0]` |
| `io_uopwriteback_bits_uop_vecWen` | output | `1` |
| `io_uopwriteback_bits_uop_v0Wen` | output | `1` |
| `io_uopwriteback_bits_uop_vlWen` | output | `1` |
| `io_uopwriteback_bits_uop_vpu_vma` | output | `1` |
| `io_uopwriteback_bits_uop_vpu_vta` | output | `1` |
| `io_uopwriteback_bits_uop_vpu_vsew` | output | `[1:0]` |
| `io_uopwriteback_bits_uop_vpu_vlmul` | output | `[2:0]` |
| `io_uopwriteback_bits_uop_vpu_vm` | output | `1` |
| `io_uopwriteback_bits_uop_vpu_vstart` | output | `[7:0]` |
| `io_uopwriteback_bits_uop_vpu_vuopIdx` | output | `[6:0]` |
| `io_uopwriteback_bits_uop_vpu_vmask` | output | `[127:0]` |
| `io_uopwriteback_bits_uop_vpu_vl` | output | `[7:0]` |
| `io_uopwriteback_bits_uop_vpu_nf` | output | `[2:0]` |
| `io_uopwriteback_bits_uop_vpu_veew` | output | `[1:0]` |
| `io_uopwriteback_bits_uop_pdest` | output | `[7:0]` |
| `io_uopwriteback_bits_uop_robIdx_flag` | output | `1` |
| `io_uopwriteback_bits_uop_robIdx_value` | output | `[7:0]` |
| `io_uopwriteback_bits_data` | output | `[127:0]` |
| `io_uopwriteback_bits_vdIdxInField` | output | `[2:0]` |
| `io_uopwriteback_bits_debug_isMMIO` | output | `1` |
| `io_uopwriteback_bits_debug_isNCIO` | output | `1` |
| `io_uopwriteback_bits_debug_isPerfCnt` | output | `1` |
| `io_csrCtrl_cache_error_enable` | input | `1` |
| `io_rdcache_req_ready` | input | `1` |
| `io_rdcache_req_valid` | output | `1` |
| `io_rdcache_req_bits_vaddr` | output | `[49:0]` |
| `io_rdcache_req_bits_vaddr_dup` | output | `[49:0]` |
| `io_rdcache_resp_valid` | input | `1` |
| `io_rdcache_resp_bits_data_delayed` | input | `[127:0]` |
| `io_rdcache_resp_bits_miss` | input | `1` |
| `io_rdcache_resp_bits_tl_error_delayed_tl_denied` | input | `1` |
| `io_rdcache_resp_bits_tl_error_delayed_tl_corrupt` | input | `1` |
| `io_rdcache_is128Req` | output | `1` |
| `io_rdcache_s1_paddr_dup_lsu` | output | `[47:0]` |
| `io_rdcache_s1_paddr_dup_dcache` | output | `[47:0]` |
| `io_rdcache_s2_bank_conflict` | input | `1` |
| `io_sbuffer_ready` | input | `1` |
| `io_sbuffer_valid` | output | `1` |
| `io_sbuffer_bits_vaddr` | output | `[49:0]` |
| `io_sbuffer_bits_data` | output | `[127:0]` |
| `io_sbuffer_bits_mask` | output | `[15:0]` |
| `io_sbuffer_bits_addr` | output | `[47:0]` |
| `io_sbuffer_bits_vecValid` | output | `1` |
| `io_dtlb_req_valid` | output | `1` |
| `io_dtlb_req_bits_vaddr` | output | `[49:0]` |
| `io_dtlb_req_bits_fullva` | output | `[63:0]` |
| `io_dtlb_req_bits_cmd` | output | `[2:0]` |
| `io_dtlb_req_bits_size` | output | `[2:0]` |
| `io_dtlb_req_bits_debug_robIdx_flag` | output | `1` |
| `io_dtlb_req_bits_debug_robIdx_value` | output | `[7:0]` |
| `io_dtlb_resp_valid` | input | `1` |
| `io_dtlb_resp_bits_paddr_0` | input | `[47:0]` |
| `io_dtlb_resp_bits_gpaddr_0` | input | `[63:0]` |
| `io_dtlb_resp_bits_fullva` | input | `[63:0]` |
| `io_dtlb_resp_bits_pbmt_0` | input | `[1:0]` |
| `io_dtlb_resp_bits_miss` | input | `1` |
| `io_dtlb_resp_bits_isForVSnonLeafPTE` | input | `1` |
| `io_dtlb_resp_bits_excp_0_gpf_ld` | input | `1` |
| `io_dtlb_resp_bits_excp_0_gpf_st` | input | `1` |
| `io_dtlb_resp_bits_excp_0_pf_ld` | input | `1` |
| `io_dtlb_resp_bits_excp_0_pf_st` | input | `1` |
| `io_dtlb_resp_bits_excp_0_af_ld` | input | `1` |
| `io_dtlb_resp_bits_excp_0_af_st` | input | `1` |
| `io_pmpResp_ld` | input | `1` |
| `io_pmpResp_st` | input | `1` |
| `io_pmpResp_instr` | input | `1` |
| `io_pmpResp_mmio` | input | `1` |
| `io_pmpResp_atomic` | input | `1` |
| `io_flush_sbuffer_valid` | output | `1` |
| `io_flush_sbuffer_empty` | input | `1` |
| `io_feedback_valid` | output | `1` |
| `io_feedback_bits_sqIdx_flag` | output | `1` |
| `io_feedback_bits_sqIdx_value` | output | `[5:0]` |
| `io_feedback_bits_lqIdx_flag` | output | `1` |
| `io_feedback_bits_lqIdx_value` | output | `[6:0]` |
| `io_exceptionInfo_valid` | output | `1` |
| `io_exceptionInfo_bits_vaddr` | output | `[63:0]` |
| `io_exceptionInfo_bits_gpaddr` | output | `[63:0]` |
| `io_exceptionInfo_bits_isForVSnonLeafPTE` | output | `1` |
| `io_fromCsrTrigger_tdataVec_0_matchType` | input | `[1:0]` |
| `io_fromCsrTrigger_tdataVec_0_select` | input | `1` |
| `io_fromCsrTrigger_tdataVec_0_timing` | input | `1` |
| `io_fromCsrTrigger_tdataVec_0_action` | input | `[3:0]` |
| `io_fromCsrTrigger_tdataVec_0_chain` | input | `1` |
| `io_fromCsrTrigger_tdataVec_0_store` | input | `1` |
| `io_fromCsrTrigger_tdataVec_0_load` | input | `1` |
| `io_fromCsrTrigger_tdataVec_0_tdata2` | input | `[63:0]` |
| `io_fromCsrTrigger_tdataVec_1_matchType` | input | `[1:0]` |
| `io_fromCsrTrigger_tdataVec_1_select` | input | `1` |
| `io_fromCsrTrigger_tdataVec_1_timing` | input | `1` |
| `io_fromCsrTrigger_tdataVec_1_action` | input | `[3:0]` |
| `io_fromCsrTrigger_tdataVec_1_chain` | input | `1` |
| `io_fromCsrTrigger_tdataVec_1_store` | input | `1` |
| `io_fromCsrTrigger_tdataVec_1_load` | input | `1` |
| `io_fromCsrTrigger_tdataVec_1_tdata2` | input | `[63:0]` |
| `io_fromCsrTrigger_tdataVec_2_matchType` | input | `[1:0]` |
| `io_fromCsrTrigger_tdataVec_2_select` | input | `1` |
| `io_fromCsrTrigger_tdataVec_2_timing` | input | `1` |
| `io_fromCsrTrigger_tdataVec_2_action` | input | `[3:0]` |
| `io_fromCsrTrigger_tdataVec_2_chain` | input | `1` |
| `io_fromCsrTrigger_tdataVec_2_store` | input | `1` |
| `io_fromCsrTrigger_tdataVec_2_load` | input | `1` |
| `io_fromCsrTrigger_tdataVec_2_tdata2` | input | `[63:0]` |
| `io_fromCsrTrigger_tdataVec_3_matchType` | input | `[1:0]` |
| `io_fromCsrTrigger_tdataVec_3_select` | input | `1` |
| `io_fromCsrTrigger_tdataVec_3_timing` | input | `1` |
| `io_fromCsrTrigger_tdataVec_3_action` | input | `[3:0]` |
| `io_fromCsrTrigger_tdataVec_3_chain` | input | `1` |
| `io_fromCsrTrigger_tdataVec_3_store` | input | `1` |
| `io_fromCsrTrigger_tdataVec_3_load` | input | `1` |
| `io_fromCsrTrigger_tdataVec_3_tdata2` | input | `[63:0]` |
| `io_fromCsrTrigger_tEnableVec_0` | input | `1` |
| `io_fromCsrTrigger_tEnableVec_1` | input | `1` |
| `io_fromCsrTrigger_tEnableVec_2` | input | `1` |
| `io_fromCsrTrigger_tEnableVec_3` | input | `1` |
| `io_fromCsrTrigger_debugMode` | input | `1` |
| `io_fromCsrTrigger_triggerCanRaiseBpExp` | input | `1` |

## 独立复查与统一采样门控

本文件的正式条件在 `MemBlock.clock` 上升沿更新前采样；`MemBlock.reset==0` 且当前观察实例的 `reset==0`，参与表达式的端口没有 X/Z 时才记录。多实例分别采集，当前 IO 事件不解释为未记录的历史过程。

[本模块独立复查记录](../module_review_special.md)。当前有效/排除条目以正式 catalog 和最终汇总为准；复查记录中的数量保留各轮核验时点。
