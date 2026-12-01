# 向量与预取八模块独立静态复查

复查人：module_infrastructure。日期：2026-11-29。版本：V2，分支 `mem_ut_uvm_v2`。

本轮完整复查 `confirmed_scope.md` 指定的八份模块文档和 `special_catalog.json`，以 Scala 解释功能，以当前生成 Verilog 模块头、赋值与 `MemBlock.sv` 实例连接约束真实接口。结论：发现项均已直接修正；八模块静态独立 review 通过，无已知未修正项。未运行仿真，不代表条件已命中或功能正确。

## 专用名词

- 当前 IO 条件：同一时钟沿更新前的真实模块端口组合，不保存过去请求，不引用内部寄存器。
- EEW：访存数据或索引元素宽度；索引访问的数据宽度还取决于 SEW。
- 合并申请握手：申请入口的 `valid && ready`；redirect 可阻止实际建立合并项，因此不把握手直接叫条目分配完成。
- TriggerAction：0 为断点异常、1 为进入调试模式、15 为无动作。
- excluded：记录不能纳入当前正向动态覆盖分母的场景及原因。

## 逐模块结论

| 模块 | 总条目 / active | 核查内容与结论 |
|---|---:|---|
| VLSplitImp | 79 / 79 | 连续、固定步长、无序/有序索引、整寄存器、掩码与 FOF 编码对照 package.scala；模式/EEW、VL/SEW/LMUL、掩码、起点、部分重放、合并申请、实际片段输出和背压逐条核对。两真实实例无错误跨实例配对。把 MID/MAX、ZERO/POS/NEG、ONE/TWO/MULTI 事件名称改成直接中文数值关系。 |
| VSSplitImp | 73 / 70 | 逐项核对地址与数据独立通道，SQ flag/value 相等条件成立。发现整寄存器 store EEW=16/32/64 三个目标在当前合法指令不可达，已保留为 excluded；其余分类静态通过。 |
| VLMergeBufferImp | 114 / 114 | 两申请、三片段结果、两写回通道完整；同项反馈比较 mBIndex；异常、触发动作、字节掩码、拼接偏移、vma/vta/vstart 都有对应有效门控。修正申请握手不等同 redirect 后实际分配；动作=15 的名称改为“无动作”。低余量门限 <=6 与 Scala 一致。 |
| VSMergeBufferImp | 32 / 32 | 每实例一申请一片段反馈一路写回，两个实例各自独立。hit 是地址执行反馈，不证明最终内存写入，也不保证无异常；已收紧“成功/正常完成”名称。partial replay mask 的多 bit 判定只用当前 mask 的组合表达式。低余量门限 <=3 正确。 |
| VSegmentUnit | 86 / 85 | nf/地址模式/读写/EEW、翻译、PBMT、缓存接收与背压、Sbuffer、异常与写回接口完整。分段输入分类补上 nf!=0，使名称与条件完全一致。delayed denied/corrupt 仅作为当前输入置位事件，不与本拍 s2 resp_valid 相与，也不声称属于当前分段事务。无有效标志的 PMP 响应同事务分类保持 excluded。 |
| VfofBuffer | 37 / 37 | 两输入、两反馈、一个修正 VL 输出。双输入 FOF 具有 ROB flag/value 相等条件；同指令双反馈及长短比较也含完整 ROB 比较。输出没有 ready；零/非零 VL 不把 data==VL 正确结果并入覆盖条件。单上下文与不同 ROB 反馈边界说明成立。 |
| SMSPrefetcher | 49 / 47 | 三训练输入、AGT/PHT 组合、使能、翻译 miss/故障/PBMT、L2 发布、淘汰通知核对。补真实 io_act_stride 的 0/1/30/63 配置输入分类（逐三 lane），名称明确是活动表跨度输入，不声称学得历史步长。显式登记当前 SMS L1 请求恒无效且已裁剪的 excluded 项；PMP 响应同事务分类保持 excluded。 |
| L1Prefetcher | 59 / 58 | 三路流式训练与三路 stride_train 分别核对；训练元数据 0/1/2/3/4 和 L1 来源 2/3 正确；L1 有 ready，L2/L3 无 ready。L2 来源 11/12 与 MemReqSource 顺序吻合。pf_ctrl 只控制发布的说明正确；PMP 裸位不与当前翻译响应混配。清理与本预取模块无关的向量术语模板。 |

合计 529 条，其中 active 522、excluded 7。没有为了达到数量增加全维交叉；新增的活动表跨度分类针对真实未覆盖控制输入。

## 发现、修正与依据

### SPREV-01：整寄存器 store 的 EEW=1/2/3 不可达

原条目 `VSSP-MODE-WHOLE-E1/E2/E3` 被标为 active。当前 `VS1R_V`、`VS2R_V`、`VS4R_V`、`VS8R_V` 指令的 WIDTH 固定为 `000`，DecodeUnit 直接把 WIDTH 传给 veew，因此不能把该三值列为合法正向目标。已改为 excluded，保留条件和证据。

证据：`rocket-chip/src/main/scala/rocket/Instructions.scala:729-732`；`src/main/scala/xiangshan/backend/decode/DecodeUnit.scala:1051`；`src/main/scala/xiangshan/backend/decode/VecDecoder.scala:816-819`。

### SPREV-02：申请握手不证明建立了合并项

原 VLMerge 双入口说明称“同拍建立两个独立合并工作项”。实际 ready/resp.valid 由 freeCount 产生，而条目建立还要求 `!cancelEnq`。已把相关名称与边界统一写成申请握手及索引回送事件，明确 redirect 可取消实际建立；保留原当前 IO 条件，不扩成内部状态。

证据：`src/main/scala/xiangshan/mem/vector/VMergeBuffer.scala:143-171`；当前 `VLMergeBufferImp.sv`、`VSMergeBufferImp.sv` 中的实际 fromSplit 端口。

### SPREV-03：trigger=15 是无动作

各文已经把 0/1/15 展开，条件正确，但名字仍有“带触发器动作：无动作”的矛盾。已改成“无触发器动作的结果/反馈”。0=断点与 1=debug 分类保留。

证据：`src/main/scala/xiangshan/Bundle.scala:755-766`；VMergeBuffer 对断点/debug 的分类使用 `TriggerAction.isExp/isDmode`。

### SPREV-04：写片段 hit 不能命名为无异常正常完成

已把 `VSM-04` 改为写片段反馈报告 hit=1，`VSM-08` 改为向发射侧反馈 hit=1。原条件未排除异常，因此不能称“正常无异常”；更不能声称已写入 Cache/主存。

证据：`src/main/scala/xiangshan/mem/pipeline/StoreUnit.scala:524-526,674-687`；`src/main/scala/xiangshan/mem/vector/VMergeBuffer.scala:394`。

### SPREV-05：分段名称需具备 nf 非零

连续、固定步长、索引、掩码/起点与模式宽度分类名称为“分段”，旧条件只检查模式。已在这些输入分类加入当前 `io_in_bits_uop_vpu_nf != 0`，和“字段数大于 1”的定义一致。现有 NF=1..7 目标保持独立。

证据：`src/main/scala/xiangshan/mem/vector/VSegmentUnit.scala` 的分段工作上下文；`package.scala:93-145` 的地址模式编码；实际 `VSegmentUnit.sv` 的 nf 输入为 3 位。

### SPREV-06：真实 SMS 控制输入缺少跨度分类

`io_act_stride` 是生成模块保留的 6 位控制输入，经活动表使用，原清单未覆盖。现补最小、邻近最小、默认 30 与最大 63 的配置输入分类，按训练三 lane 分别展开。没有把这些输入叫 stride predictor 训练完成或历史模式已学习。

证据：`src/main/scala/xiangshan/mem/prefetch/SMSPrefetcher.scala:1226,1279-1281`；`src/main/scala/xiangshan/mem/MemBlock.scala:459` 默认 30；`build/rtl/MemBlock.sv:19783`。

### SPREV-07：明确 SMS 无 L1 发布的生成裁剪

补 `SMS-EX-L1`，condition 为 excluded 占位 `1'b0`，正文与 manifest 同时说明 L1 valid 恒假且端口被裁剪，不进入动态正向分母。

证据：`src/main/scala/xiangshan/mem/prefetch/SMSPrefetcher.scala:1333-1339`；`build/rtl/SMSPrefetcher.sv` 模块头无 L1 请求端口。

## 复核方法与结果

已逐项核对全部 529 条 condition 的真实端口、方向、位宽及位选范围；全部实例路径都属于 `MemBlock.sv` 的对应一级类型。每条 ID 唯一，八份 Markdown 与 manifest 的条目完全对应。正式 active condition 没有 prev、内部寄存器、FSM 或模板 i/k，没有把缺失 ready 当真实信号。

Scala/RTL 语义专项覆盖：向量操作枚举、TriggerAction、PBMT、预取源编码；FOF 同 ROB 关系；VSegment 延迟错误窗口；PMP 无 resp_valid 的排除；SMS L1 恒无效；流式/步长训练独立有效门控；申请和实际分配区分。`git diff --check` 无格式问题。

当前是静态源码与接口复查，未实现 covergroup、未运行编译或仿真，不能声称 522 个 active 条件已动态命中。后续实现覆盖时必须按当前清单的实际实例和采样语义采集，独立检查预期行为。
