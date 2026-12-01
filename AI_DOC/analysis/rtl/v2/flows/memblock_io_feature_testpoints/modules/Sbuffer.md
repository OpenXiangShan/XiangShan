# Sbuffer IO层面功能特性

版本：V2；日期：2026-11-29；本次静态核验工作树HEAD为 `15101253e2874df71a3e8590d930a901d778a4d4`，不将其冒充为RTL生成时提交。

## 职责与分析边界

暂存已提交store的有效字节，向DCache排出缓存行写请求；在完成前服务load转发查询，处理重试与排空。

- Scala主要来源：`src/main/scala/xiangshan/mem/sbuffer/Sbuffer.scala:190`。
- Verilog准则：`build/rtl/Sbuffer.sv`；SHA-256：`e86b176b3607af6e4fd969b1978097a2ccf1c69c64b69910e3f8f6f55e820ca2`。
- 实际实例：`MemBlock.inner_sbuffer`。
- 端口与父级接线：`../rtl_inventory.json`、`../rtl_bindings.json`。

## 条件与采样约定

所有正式条件仅组合本模块当前IO，在MemBlock时钟沿观察更新前端口，仅在顶层MemBlock reset及当前观察模块自身reset均为0时采集，并排除未知值。`valid && ready`只在真实ready存在时表示接收，无ready通道只以valid表示出现。各行是独立场景，属于同一功能的一组属性可共享仓，但不同lane或合法编码均已展开成独立条目。数据正确、顺序正确和异常优先级属于预期检查，不作为条件命中门控。

转发响应等跨拍、无响应有效位的场景不使用历史状态或内部寄存器补充条件，也不将本拍请求配旧响应。不能由当前IO组合证明的原拆分已收紧为查询输入或有明确valid的后级报告。

## 按接口功能分组的特性与完整条件

### 入口、结果与属性分类

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|SB-01_01_0_0_0|接收一个store片段或抑制写入片段|`io_in_0_valid && io_in_0_ready`|只将 vecValid=1 的有效字节写入。|vecValid=0表示此片段不实际写字节；也可由标量异常导致，不能统称无效向量。StoreQueue.scala:1261、1321–1333；Sbuffer.scala:471–481。|
|SB-01_01_1_0_0|接收一个store片段或抑制写入片段|`io_in_1_valid && io_in_1_ready`|只将 vecValid=1 的有效字节写入。|vecValid=0表示此片段不实际写字节；也可由标量异常导致，不能统称无效向量。StoreQueue.scala:1261、1321–1333；Sbuffer.scala:471–481。|
|SB-02|两路 store 同拍进入|`io_in_0_valid && io_in_0_ready && io_in_1_valid && io_in_1_ready`|数据和掩码顺序正确。|进一步按 `io_in_0_bits_addr[47:6] == io_in_1_bits_addr[47:6]` 分同/不同行；这是输入地址关系，不声称内部一定合并。|
|SB-03_01_0_0_0|store 输入受背压|`io_in_0_valid && !io_in_0_ready`|上游保持请求，未接收数据不得丢失。|索引已按实际端口逐项展开。|
|SB-03_01_1_0_0|store 输入受背压|`io_in_1_valid && !io_in_1_ready`|上游保持请求，未接收数据不得丢失。|索引已按实际端口逐项展开。|
|SB-04_01_0_0_0|输入携带整行写标志|`io_in_0_valid && io_in_0_ready && io_in_0_bits_wline && io_in_0_bits_vecValid`|检查整行写字节语义。|索引已按实际端口逐项展开；条件已包含 vecValid，表示实际整行写操作。|
|SB-04_01_1_0_0|输入携带整行写标志|`io_in_1_valid && io_in_1_ready && io_in_1_bits_wline && io_in_1_bits_vecValid`|检查整行写字节语义。|索引已按实际端口逐项展开；条件已包含 vecValid，表示实际整行写操作。|
|SB-12|Sbuffer 自身空而 SQ 仍不空|`io_sbempty && !io_sqempty`|不能用 sbempty 代替所有 store 已排空。|直接区分两层存储缓冲空状态。|
|CLASS_Sbuffer_io_in_0_vecValid_0|store片段入口0：抑制实际字节写入|`io_in_0_valid && io_in_0_ready && io_in_0_bits_vecValid == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|vecValid表示该片段是否实际写字节，不是向量类型标志；标量异常也可能令它为0。|
|CLASS_Sbuffer_io_in_0_vecValid_1|store片段入口0：允许实际字节写入|`io_in_0_valid && io_in_0_ready && io_in_0_bits_vecValid == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|vecValid表示该片段是否实际写字节，不是向量类型标志；标量异常也可能令它为0。|
|CLASS_Sbuffer_io_in_0_wline_0|store片段入口0：未携带整行写标志|`io_in_0_valid && io_in_0_ready && io_in_0_bits_wline == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|wline表示整行写请求属性；若未同时要求vecValid=1，只统计标志，不宣称实际已写整行。|
|CLASS_Sbuffer_io_in_0_wline_1|store片段入口0：携带整行写标志|`io_in_0_valid && io_in_0_ready && io_in_0_bits_wline == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|wline表示整行写请求属性；若未同时要求vecValid=1，只统计标志，不宣称实际已写整行。|
|CLASS_Sbuffer_io_in_1_vecValid_0|store片段入口1：抑制实际字节写入|`io_in_1_valid && io_in_1_ready && io_in_1_bits_vecValid == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|vecValid表示该片段是否实际写字节，不是向量类型标志；标量异常也可能令它为0。|
|CLASS_Sbuffer_io_in_1_vecValid_1|store片段入口1：允许实际字节写入|`io_in_1_valid && io_in_1_ready && io_in_1_bits_vecValid == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|vecValid表示该片段是否实际写字节，不是向量类型标志；标量异常也可能令它为0。|
|CLASS_Sbuffer_io_in_1_wline_0|store片段入口1：未携带整行写标志|`io_in_1_valid && io_in_1_ready && io_in_1_bits_wline == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|wline表示整行写请求属性；若未同时要求vecValid=1，只统计标志，不宣称实际已写整行。|
|CLASS_Sbuffer_io_in_1_wline_1|store片段入口1：携带整行写标志|`io_in_1_valid && io_in_1_ready && io_in_1_bits_wline == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|wline表示整行写请求属性；若未同时要求vecValid=1，只统计标志，不宣称实际已写整行。|

### Cache与外部总线

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|SB-05_01_0_0_0|DCache接收store写请求|`io_dcache_req_valid && io_dcache_req_ready`|检查被置位字节的数据。|两个独立场景；记录 `io_dcache_req_bits_mask`、`io_dcache_req_bits_id`。|
|SB-05_02_0_0_0|DCache对store写请求背压|`io_dcache_req_valid && !io_dcache_req_ready`|检查被置位字节的数据。|两个独立场景；记录 `io_dcache_req_bits_mask`、`io_dcache_req_bits_id`。|
|SB-06_01_0_0_0|DCache返回store写完成|`io_dcache_main_pipe_hit_resp_valid`|命中清除和 replay 重发由独立时序检查验证。|两个独立响应事件，以各自 bits_id 关联先前请求。|

### 重放与提示

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|SB-06_02_0_0_0|DCache要求store写重试|`io_dcache_replay_resp_valid`|命中清除和 replay 重发由独立时序检查验证。|两个独立响应事件，以各自 bits_id 关联先前请求。|

### 依赖、顺序与转发查询

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|SB-07_01_0_0_0|发起 store 数据转发查询|`io_forward_0_valid`|按响应 mask 检查字节值。|只统计本拍查询。响应没有独立 valid且晚一拍，不把当前查询与旧 mask/invalid 拼接；响应关系只作独立协议检查。|
|SB-07_01_1_0_0|发起 store 数据转发查询|`io_forward_1_valid`|按响应 mask 检查字节值。|只统计本拍查询。响应没有独立 valid且晚一拍，不把当前查询与旧 mask/invalid 拼接；响应关系只作独立协议检查。|
|SB-07_01_2_0_0|发起 store 数据转发查询|`io_forward_2_valid`|按响应 mask 检查字节值。|只统计本拍查询。响应没有独立 valid且晚一拍，不把当前查询与旧 mask/invalid 拼接；响应关系只作独立协议检查。|
|SBUFFER_QUERY_OFFSET_L0_0|转发查询地址低4位为零|`io_forward_0_valid && io_forward_0_paddr[3:0] == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只定义查询地址类别，不声称字节转发已命中。|
|SBUFFER_QUERY_OFFSET_L0_1|转发查询地址低4位非零|`io_forward_0_valid && io_forward_0_paddr[3:0] != 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只定义查询地址类别，不声称字节转发已命中。|
|SBUFFER_QUERY_OFFSET_L1_0|转发查询地址低4位为零|`io_forward_1_valid && io_forward_1_paddr[3:0] == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只定义查询地址类别，不声称字节转发已命中。|
|SBUFFER_QUERY_OFFSET_L1_1|转发查询地址低4位非零|`io_forward_1_valid && io_forward_1_paddr[3:0] != 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只定义查询地址类别，不声称字节转发已命中。|
|SBUFFER_QUERY_OFFSET_L2_0|转发查询地址低4位为零|`io_forward_2_valid && io_forward_2_paddr[3:0] == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只定义查询地址类别，不声称字节转发已命中。|
|SBUFFER_QUERY_OFFSET_L2_1|转发查询地址低4位非零|`io_forward_2_valid && io_forward_2_paddr[3:0] != 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只定义查询地址类别，不声称字节转发已命中。|

### 提交、排出与排空

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|SB-10|缓冲满时仍出现 store 请求|`io_sbFull && (io_in_0_valid \|\| io_in_1_valid)`|接口接收逻辑独立检查。|满为已寄存输出；不能推导本拍 ready 必为 0，已有行合并可能仍有空间。|
|SB-11_01_0_0_0|store排空尚未完成|`io_flush_valid && !io_flush_empty`|应最终排空并按接口时序报告完成。|两个独立场景；empty 是包含 SQ 空条件的寄存输出。|
|SB-11_02_0_0_0|store排空请求观察到已空|`io_flush_valid && io_flush_empty`|应最终排空并按接口时序报告完成。|两个独立场景；empty 是包含 SQ 空条件的寄存输出。|

## 合法性、裁剪与排除项

转发响应晚一拍且无独立valid，只统计query输入；不把当前query与旧mask混在一起。不以同一cache line输入推断内部entry合并。store_prefetch、force_write、memSetPattenDetected已裁剪。

## 编码证据与端口核对

操作编码：`src/main/scala/xiangshan/package.scala:531–644`；Cache命令编码：`src/main/scala/xiangshan/cache/CacheConstants.scala:27–57`；重放原因：`src/main/scala/xiangshan/mem/lsqueue/LoadQueueReplay.scala:37–77`；异常编码：`src/main/scala/xiangshan/package.scala:825–848`。

异常位对应：3=断点，4=load地址未对齐，5=load访问故障，6=store地址未对齐，7=store访问故障，13=load页故障，15=store页故障，19=硬件错误，21=load客户机页故障，23=store客户机页故障。分类只使用该模块实际存在的位。CBO下游命令CLEAN=0、FLUSH=1、INVAL=2，依据StoreQueue.scala:844取fuOpType低两位。

<details><summary>本表引用的真实端口、方向和位宽</summary>

|端口|方向（相对本模块）|位宽|
|---|---|---|
|`io_dcache_main_pipe_hit_resp_valid`|输入|`1`|
|`io_dcache_replay_resp_valid`|输入|`1`|
|`io_dcache_req_ready`|输入|`1`|
|`io_dcache_req_valid`|输出|`1`|
|`io_flush_empty`|输出|`1`|
|`io_flush_valid`|输入|`1`|
|`io_forward_0_paddr`|输入|`[47:0]`|
|`io_forward_0_valid`|输入|`1`|
|`io_forward_1_paddr`|输入|`[47:0]`|
|`io_forward_1_valid`|输入|`1`|
|`io_forward_2_paddr`|输入|`[47:0]`|
|`io_forward_2_valid`|输入|`1`|
|`io_in_0_bits_addr`|输入|`[47:0]`|
|`io_in_0_bits_vecValid`|输入|`1`|
|`io_in_0_bits_wline`|输入|`1`|
|`io_in_0_ready`|输出|`1`|
|`io_in_0_valid`|输入|`1`|
|`io_in_1_bits_addr`|输入|`[47:0]`|
|`io_in_1_bits_vecValid`|输入|`1`|
|`io_in_1_bits_wline`|输入|`1`|
|`io_in_1_ready`|输出|`1`|
|`io_in_1_valid`|输入|`1`|
|`io_sbFull`|输出|`1`|
|`io_sbempty`|输出|`1`|
|`io_sqempty`|输入|`1`|

</details>

## 核验状态

已静态核对本表全部端口与当前生成RTL声明，正式条件无历史算子、内部寄存器、二级以下端口、模板索引或省略写法。所有lane与关键合法值在 `../scalar_catalog.json` 中逐条展开。本次没有仿真或覆盖模型实现；本模块独立静态review已完成，发现项与依据见 [公共队列组复查记录](../module_review_common_queues.md)。相关修正已合并到正式 `scalar_catalog.json`，并经过最终树独立复查。

## 本轮独立复查补充


`vecValid=0`表示当前片段不实际写字节，不能泛称向量空操作；标量异常也可产生此类片段。`wline=1`须与vecValid一起才能称为实际整行写。

两路有效写片段的地址关系按以下两个独立条件采集：

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|SB_TWO_VALID_SAME_LINE|两路有效写片段同拍被接收且地址属于同一缓存行|`io_in_0_valid && io_in_0_ready && io_in_0_bits_vecValid && io_in_1_valid && io_in_1_ready && io_in_1_bits_vecValid && io_in_0_bits_addr[47:6] == io_in_1_bits_addr[47:6]`|数据和掩码顺序正确。|当前64字节缓存行；只观察两个有效写片段的输入地址关系，不宣称内部已完成行合并。Sbuffer.scala:320–322、471–481。|
|SB_TWO_VALID_DIFFERENT_LINE|两路有效写片段同拍被接收且地址属于不同缓存行|`io_in_0_valid && io_in_0_ready && io_in_0_bits_vecValid && io_in_1_valid && io_in_1_ready && io_in_1_bits_vecValid && io_in_0_bits_addr[47:6] != io_in_1_bits_addr[47:6]`|数据和掩码顺序正确。|当前64字节缓存行；只观察两个有效写片段的输入地址关系，不宣称内部已完成行合并。Sbuffer.scala:320–322、471–481。|

## 独立复查与统一采样门控

本文件的正式条件在 `MemBlock.clock` 上升沿更新前采样；`MemBlock.reset==0` 且当前观察实例的 `reset==0`，参与表达式的端口没有 X/Z 时才记录。多实例分别采集，当前 IO 事件不解释为未记录的历史过程。

[本模块独立复查记录](../module_review_common_queues.md)。当前有效/排除条目以正式 catalog 和最终汇总为准；复查记录中的数量保留各轮核验时点。
