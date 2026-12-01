# Uncache IO层面功能特性

版本：V2；日期：2026-11-29；本次静态核验工作树HEAD为 `15101253e2874df71a3e8590d930a901d778a4d4`，不将其冒充为RTL生成时提交。

## 职责与分析边界

处理非缓存/设备访问，将LSQ请求转换为总线交易，关联ID并返回load/store结果，同时提供排空、休眠安全与转发查询入口。

- Scala主要来源：`src/main/scala/xiangshan/cache/dcache/Uncache.scala:191`。
- Verilog准则：`build/rtl/Uncache.sv`；SHA-256：`865353b66f1fcae6a9c1c4ec09bb2edde20a2b247425643e4558d669fca3c739`。
- 实际实例：`MemBlock.inner_uncache`。
- 端口与父级接线：`../rtl_inventory.json`、`../rtl_bindings.json`。

## 条件与采样约定

所有正式条件仅组合本模块当前IO，在MemBlock时钟沿观察更新前端口，仅在顶层MemBlock reset及当前观察模块自身reset均为0时采集，并排除未知值。`valid && ready`只在真实ready存在时表示接收，无ready通道只以valid表示出现。各行是独立场景，属于同一功能的一组属性可共享仓，但不同lane或合法编码均已展开成独立条目。数据正确、顺序正确和异常优先级属于预期检查，不作为条件命中门控。

转发响应等跨拍、无响应有效位的场景不使用历史状态或内部寄存器补充条件，也不将本拍请求配旧响应。不能由当前IO组合证明的原拆分已收紧为查询输入或有明确valid的后级报告。

## 按接口功能分组的特性与完整条件

### 入口、结果与属性分类

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|UNCACHE_01|非缓存读请求接收|`io_lsq_req_valid && io_lsq_req_ready && io_lsq_req_bits_cmd == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|LSQ 读操作被接收；M_XRD 编码为 0。|
|UNCACHE_02|非缓存写请求接收|`io_lsq_req_valid && io_lsq_req_ready && io_lsq_req_bits_cmd == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|LSQ 写操作被接收；M_XWR 编码为 1。|
|UNCACHE_03|NC 属性接收|`io_lsq_req_valid && io_lsq_req_ready && io_lsq_req_bits_nc`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|被接收请求属于 NC 页面。|
|UNCACHE_04|主存背衬属性请求被接收|`io_lsq_req_valid && io_lsq_req_ready && io_lsq_req_bits_memBackTypeMM`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|memBackTypeMM=1 表示 main-memory-backed，不是设备类型；设备属性为0，另列。|
|UNCACHE_05|请求入口背压|`io_lsq_req_valid && !io_lsq_req_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|请求出现但未被接收，不能据此声称内部队列已满。|
|UNCACHE_06|outstanding 模式接收|`io_enableOutstanding && io_lsq_req_valid && io_lsq_req_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|允许 outstanding 的配置下接收请求。|
|UNCACHE_08|请求映射 ID 发布|`io_lsq_idResp_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|发布 LSQ ID 到总线内部 ID 的映射；按 mid/sid/is2lq 分类。|
|UNCACHE_09|返回 load|`io_lsq_resp_valid && io_lsq_resp_ready && io_lsq_resp_bits_is2lq`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|LSQ 接收属于 load 的返回。|
|UNCACHE_10|返回 store|`io_lsq_resp_valid && io_lsq_resp_ready && !io_lsq_resp_bits_is2lq`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|LSQ 接收属于 store 的返回。|
|UNCACHE_11|错误返回|`io_lsq_resp_valid && io_lsq_resp_ready && (io_lsq_resp_bits_denied \|\| io_lsq_resp_bits_corrupt)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|LSQ 返回携带 denied 或 corrupt。|
|UNCACHE_12|返回背压|`io_lsq_resp_valid && !io_lsq_resp_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|LSQ 暂时不接收已有响应。|
|UNCACHE_18|非缓存store总线错误上报|`io_busError_ecc_error_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|store对应的D通道返回出现denied或corrupt时上报，不把普通load错误称为此异步store错误。Uncache.scala:477–479。|
|UNCACHE_MEMORY_DEVICE|设备背衬属性请求被接收|`io_lsq_req_valid && io_lsq_req_ready && !io_lsq_req_bits_memBackTypeMM`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||

### Cache与外部总线

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|UNCACHE_07|总线发送背压|`auto_client_out_a_valid && !auto_client_out_a_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|A 通道请求有效，但下游未接收。|
|UNCACHE_BUS_SEND|非缓存总线请求被接收|`auto_client_out_a_valid && auto_client_out_a_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|UNCACHE_BUS_RECV|非缓存总线返回出现|`auto_client_out_d_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|该实际接口无 D ready。|

### 提交、排出与排空

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|UNCACHE_15|排空请求|`io_flush_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|要求非缓存通路排空；empty 是另行检查的结果。|
|UNCACHE_16|排空请求期间接口报告已空|`io_flush_valid && io_flush_empty`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只是当前请求与empty同时成立，不要求捕获从非空到空的边沿。|
|UNCACHE_17|休眠安全确认|`io_wfi_wfiReq && io_wfi_wfiSafe`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|请求休眠并得到安全确认。|

### 依赖、顺序与转发查询

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|UNCACHE_QUERY_L0|load 发起非缓存缓冲转发查询|`io_forward_0_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只覆盖有效查询输入；无当前响应 valid，不采集历史 mask。|
|UNCACHE_QUERY_L1|load 发起非缓存缓冲转发查询|`io_forward_1_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只覆盖有效查询输入；无当前响应 valid，不采集历史 mask。|
|UNCACHE_QUERY_L2|load 发起非缓存缓冲转发查询|`io_forward_2_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只覆盖有效查询输入；无当前响应 valid，不采集历史 mask。|
|UNCACHE_QUERY_OFFSET_L0_0|转发查询地址低4位为零|`io_forward_0_valid && io_forward_0_paddr[3:0] == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只定义查询地址类别，不声称字节转发已命中。|
|UNCACHE_QUERY_OFFSET_L0_1|转发查询地址低4位非零|`io_forward_0_valid && io_forward_0_paddr[3:0] != 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只定义查询地址类别，不声称字节转发已命中。|
|UNCACHE_QUERY_OFFSET_L1_0|转发查询地址低4位为零|`io_forward_1_valid && io_forward_1_paddr[3:0] == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只定义查询地址类别，不声称字节转发已命中。|
|UNCACHE_QUERY_OFFSET_L1_1|转发查询地址低4位非零|`io_forward_1_valid && io_forward_1_paddr[3:0] != 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只定义查询地址类别，不声称字节转发已命中。|
|UNCACHE_QUERY_OFFSET_L2_0|转发查询地址低4位为零|`io_forward_2_valid && io_forward_2_paddr[3:0] == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只定义查询地址类别，不声称字节转发已命中。|
|UNCACHE_QUERY_OFFSET_L2_1|转发查询地址低4位非零|`io_forward_2_valid && io_forward_2_paddr[3:0] != 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只定义查询地址类别，不声称字节转发已命中。|

## 合法性、裁剪与排除项

memBackTypeMM=1是main-memory-backed，0才是设备背衬类别。转发mask/matchInvalid晚一拍且无响应valid，正式清单只观察查询输入；其时序与字节数据由独立检查器验证。

## 编码证据与端口核对

操作编码：`src/main/scala/xiangshan/package.scala:531–644`；Cache命令编码：`src/main/scala/xiangshan/cache/CacheConstants.scala:27–57`；重放原因：`src/main/scala/xiangshan/mem/lsqueue/LoadQueueReplay.scala:37–77`；异常编码：`src/main/scala/xiangshan/package.scala:825–848`。

异常位对应：3=断点，4=load地址未对齐，5=load访问故障，6=store地址未对齐，7=store访问故障，13=load页故障，15=store页故障，19=硬件错误，21=load客户机页故障，23=store客户机页故障。分类只使用该模块实际存在的位。CBO下游命令CLEAN=0、FLUSH=1、INVAL=2，依据StoreQueue.scala:844取fuOpType低两位。

<details><summary>本表引用的真实端口、方向和位宽</summary>

|端口|方向（相对本模块）|位宽|
|---|---|---|
|`auto_client_out_a_ready`|输入|`1`|
|`auto_client_out_a_valid`|输出|`1`|
|`auto_client_out_d_valid`|输入|`1`|
|`io_busError_ecc_error_valid`|输出|`1`|
|`io_enableOutstanding`|输入|`1`|
|`io_flush_empty`|输出|`1`|
|`io_flush_valid`|输入|`1`|
|`io_forward_0_paddr`|输入|`[47:0]`|
|`io_forward_0_valid`|输入|`1`|
|`io_forward_1_paddr`|输入|`[47:0]`|
|`io_forward_1_valid`|输入|`1`|
|`io_forward_2_paddr`|输入|`[47:0]`|
|`io_forward_2_valid`|输入|`1`|
|`io_lsq_idResp_valid`|输出|`1`|
|`io_lsq_req_bits_cmd`|输入|`[4:0]`|
|`io_lsq_req_bits_memBackTypeMM`|输入|`1`|
|`io_lsq_req_bits_nc`|输入|`1`|
|`io_lsq_req_ready`|输出|`1`|
|`io_lsq_req_valid`|输入|`1`|
|`io_lsq_resp_bits_corrupt`|输出|`1`|
|`io_lsq_resp_bits_denied`|输出|`1`|
|`io_lsq_resp_bits_is2lq`|输出|`1`|
|`io_lsq_resp_ready`|输入|`1`|
|`io_lsq_resp_valid`|输出|`1`|
|`io_wfi_wfiReq`|输入|`1`|
|`io_wfi_wfiSafe`|输出|`1`|

</details>

## 核验状态

已静态核对本表全部端口与当前生成RTL声明，正式条件无历史算子、内部寄存器、二级以下端口、模板索引或省略写法。所有lane与关键合法值在 `../scalar_catalog.json` 中逐条展开。本次没有仿真或覆盖模型实现；本模块独立静态review已完成，发现项与依据见 [公共队列组复查记录](../module_review_common_queues.md)。相关修正已合并到正式 `scalar_catalog.json`，并经过最终树独立复查。

## 本轮独立复查补充


异步busError只针对非缓存store的总线denied/corrupt上报；load响应错误在有效LSQ响应分类中观察。D通道ready为常量并被裁剪，不能补造握手信号。

## 独立复查与统一采样门控

本文件的正式条件在 `MemBlock.clock` 上升沿更新前采样；`MemBlock.reset==0` 且当前观察实例的 `reset==0`，参与表达式的端口没有 X/Z 时才记录。多实例分别采集，当前 IO 事件不解释为未记录的历史过程。

[本模块独立复查记录](../module_review_common_queues.md)。当前有效/排除条目以正式 catalog 和最终汇总为准；复查记录中的数量保留各轮核验时点。
