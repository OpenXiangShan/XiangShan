# StoreUnit IO层面功能特性

版本：V2；日期：2026-11-29；本次静态核验工作树HEAD为 `15101253e2874df71a3e8590d930a901d778a4d4`，不将其冒充为RTL生成时提交。

## 职责与分析边界

接受store地址工作，计算地址与字节掩码，提交SQ并发布异常、重试和拆分请求；它不承载独立store数据通路。

- Scala主要来源：`src/main/scala/xiangshan/mem/pipeline/StoreUnit.scala:37`。
- Verilog准则：`build/rtl/StoreUnit.sv`；SHA-256：`52f20731e7b069ecf3d1003c6a2aff5bbbc4ba03ea35fcf1cefa716e62bbf02c`。
- 实际实例：`MemBlock.inner_StoreUnit_0`、`MemBlock.inner_StoreUnit_1`。
- 端口与父级接线：`../rtl_inventory.json`、`../rtl_bindings.json`。

## 条件与采样约定

采集时顶层`MemBlock.reset`与当前观察模块自身`reset`必须同时为0；本地条件中的`!reset`只表示本模块复位，顶层门控由最终采集路径补齐。未知值不计入覆盖。

所有正式条件仅组合本模块当前IO，在MemBlock时钟沿观察更新前端口，本地条件已显式写出`!reset`。`valid && ready`只在真实ready存在时表示接收，无ready通道只以valid表示出现。各行是独立场景，属于同一功能的一组属性可共享仓，但不同lane或合法编码均已展开成独立条目。数据正确、顺序正确和异常优先级属于预期检查，不作为条件命中门控。

转发响应等跨拍、无响应有效位的场景不使用历史状态或内部寄存器补充条件，也不将本拍请求配旧响应。不能由当前IO组合证明的原拆分已收紧为查询输入或有明确valid的后级报告。

## 按接口功能分组的特性与完整条件

### 入口、结果与属性分类

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|STU-01|标量store、HSV或CBO地址入口被接收|`!reset && (io_stin_valid && io_stin_ready)`|地址、掩码和类型应正确进入 LSQ。|该入口同时承载普通store、虚拟机显式写和Cache块操作；具体操作已按STU_OP条目分别展开。|
|STU-04_01_0_0_0|标量store地址入口背压|`!reset && (io_stin_valid && !io_stin_ready)`|仲裁和握手符合接口协议。|三种情况各为独立测试点；竞争只表示两个来源同时出现。|
|STU-07_01_0_0_0|向SQ发布store地址|`!reset && (io_lsq_valid)`|SQ 地址、mask 与索引归属正确。|两个独立发布事件；地址提交按 `io_lsq_bits_miss`、`io_lsq_bits_nc` 分仓；掩码采集 `io_st_mask_out_bits_mask`。|
|STU-07_02_0_0_0|向SQ发布store字节掩码|`!reset && (io_st_mask_out_valid)`|SQ 地址、mask 与索引归属正确。|两个独立发布事件；地址提交按 `io_lsq_bits_miss`、`io_lsq_bits_nc` 分仓；掩码采集 `io_st_mask_out_bits_mask`。|
|STU-08_01_0_0_0|store地址反馈要求重新执行|`!reset && (io_feedback_slow_valid && io_feedback_slow_bits_hit == 0)`|检查重试的身份和原因；不据此检查Cache写入完成。|hit=0来自翻译miss或跨界重放；只表示执行反馈需重试。|
|STU-08_01_0_0_1|store地址反馈不要求本轮重试|`!reset && (io_feedback_slow_valid && io_feedback_slow_bits_hit == 1)`|检查该地址执行反馈和后续异常/提交关系。|hit=1表示翻译反馈命中且未要求跨界重放，仍可携带异常，不能称为无异常完成或已写入Cache。|
|STU-09|store执行结果发布|`!reset && (io_stout_valid)`|检查执行结果和异常类别。|按 `io_stout_bits_uop_exceptionVec_3`、`io_stout_bits_uop_exceptionVec_6`、`io_stout_bits_uop_exceptionVec_7`、`io_stout_bits_uop_exceptionVec_15`、`io_stout_bits_uop_exceptionVec_19`、`io_stout_bits_uop_exceptionVec_23` 分异常类别；无异常可单列。|
|STU_OP_000|字节写地址请求接收|`!reset && (io_stin_valid && io_stin_ready && io_stin_bits_uop_fuOpType == 9'd0)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|编码：src/main/scala/xiangshan/package.scala:574–605。|
|STU_OP_001|半字写地址请求接收|`!reset && (io_stin_valid && io_stin_ready && io_stin_bits_uop_fuOpType == 9'd1)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|编码：src/main/scala/xiangshan/package.scala:574–605。|
|STU_OP_002|字写地址请求接收|`!reset && (io_stin_valid && io_stin_ready && io_stin_bits_uop_fuOpType == 9'd2)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|编码：src/main/scala/xiangshan/package.scala:574–605。|
|STU_OP_003|双字写地址请求接收|`!reset && (io_stin_valid && io_stin_ready && io_stin_bits_uop_fuOpType == 9'd3)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|编码：src/main/scala/xiangshan/package.scala:574–605。|
|STU_OP_007|CBO.ZERO地址请求接收|`!reset && (io_stin_valid && io_stin_ready && io_stin_bits_uop_fuOpType == 9'd7)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|编码：src/main/scala/xiangshan/package.scala:574–605。|
|STU_OP_012|CBO.CLEAN地址请求接收|`!reset && (io_stin_valid && io_stin_ready && io_stin_bits_uop_fuOpType == 9'd12)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|编码：src/main/scala/xiangshan/package.scala:574–605。|
|STU_OP_013|CBO.FLUSH地址请求接收|`!reset && (io_stin_valid && io_stin_ready && io_stin_bits_uop_fuOpType == 9'd13)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|编码：src/main/scala/xiangshan/package.scala:574–605。|
|STU_OP_014|CBO.INVAL地址请求接收|`!reset && (io_stin_valid && io_stin_ready && io_stin_bits_uop_fuOpType == 9'd14)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|编码：src/main/scala/xiangshan/package.scala:574–605。|
|STU_OP_016|HSV.B地址请求接收|`!reset && (io_stin_valid && io_stin_ready && io_stin_bits_uop_fuOpType == 9'd16)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|编码：src/main/scala/xiangshan/package.scala:574–605。|
|STU_OP_017|HSV.H地址请求接收|`!reset && (io_stin_valid && io_stin_ready && io_stin_bits_uop_fuOpType == 9'd17)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|编码：src/main/scala/xiangshan/package.scala:574–605。|
|STU_OP_018|HSV.W地址请求接收|`!reset && (io_stin_valid && io_stin_ready && io_stin_bits_uop_fuOpType == 9'd18)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|编码：src/main/scala/xiangshan/package.scala:574–605。|
|STU_OP_019|HSV.D地址请求接收|`!reset && (io_stin_valid && io_stin_ready && io_stin_bits_uop_fuOpType == 9'd19)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|编码：src/main/scala/xiangshan/package.scala:574–605。|

### 向量交接（本地接口）

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|STU-02|接收向量 store 元素|`!reset && (io_vecstin_valid && io_vecstin_ready)`|只处理活动元素和有效字节。|采集 `io_vecstin_bits_mask` 及合法操作类型。|
|STU-04_02_0_0_0|标量与向量store地址请求同拍竞争|`!reset && (io_stin_valid && io_vecstin_valid)`|仲裁和握手符合接口协议。|三种情况各为独立测试点；竞争只表示两个来源同时出现。|
|STU-04_03_0_0_0|向量与拆分store地址请求同拍竞争|`!reset && (io_vecstin_valid && io_misalign_stin_valid)`|仲裁和握手符合接口协议。|三种情况各为独立测试点；竞争只表示两个来源同时出现。|
|STU-10|向量store元素反馈发布|`!reset && (io_vecstout_valid)`|正确反馈到向量合并侧。|以 `io_vecstout_bits_hit`、`io_vecstout_bits_hasException` 分类。|

### 跨界拆分与出队协调

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|STU-03|接收拆分 store 子请求|`!reset && (io_misalign_stin_valid && io_misalign_stin_ready)`|响应应回到 misalign 路径。|与普通入口分开建仓。|
|STU-11|跨界 store 交给拆分缓冲|`!reset && (io_misalign_enq_req_valid && io_misalign_enq_req_ready)`|撤销后不能继续执行旧请求。|表示请求接口被接收；`io_misalign_enq_revoke` 为后续撤销事件，须单列统计。|
|STU-12_01_0_0_0|拆分store子响应要求重试|`!reset && (io_misalign_stout_valid && io_misalign_stout_bits_need_rep)`|由拆分缓冲汇总处理。|三类各一仓，允许真实设计中的交叉。|
|STU-12_02_0_0_0|拆分store子响应报告MMIO|`!reset && (io_misalign_stout_valid && io_misalign_stout_bits_mmio)`|由拆分缓冲汇总处理。|三类各一仓，允许真实设计中的交叉。|
|STU-12_03_0_0_0|拆分store子响应报告非缓存属性|`!reset && (io_misalign_stout_valid && io_misalign_stout_bits_nc)`|由拆分缓冲汇总处理。|三类各一仓，允许真实设计中的交叉。|

### 翻译与权限

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|STU-05|发出 store 翻译请求|`!reset && (io_tlb_req_valid)`|翻译请求地址/类型正确。|按 `io_tlb_req_bits_frm_mabuf` 与 `io_tlb_req_bits_hyperinst` 分类。|
|STU-06_01_0_0_0|store 翻译 miss 或故障响应|`!reset && (io_tlb_resp_valid && io_tlb_resp_bits_miss)`|反馈或异常结果应与该请求一致。|miss 与各异常分别建仓；输入异常必须带 resp.valid。|
|STU-06_02_0_0_0|store 翻译 miss 或故障响应|`!reset && (io_tlb_resp_valid && (io_tlb_resp_bits_excp_0_gpf_st \|\| io_tlb_resp_bits_excp_0_pf_st \|\| io_tlb_resp_bits_excp_0_af_st))`|反馈或异常结果应与该请求一致。|miss 与各异常分别建仓；输入异常必须带 resp.valid。|

### 依赖、顺序与转发查询

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|STU-13|发布 store-load 冲突查询|`!reset && (io_stld_nuke_query_valid)`|冲突结果由对应 LSQ/LoadUnit 接口核对。|采集地址、mask 与 ROB 身份；不能仅凭 query.valid 声称已发现冲突。|

### 异常、重定向与取消

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|STOREUNIT_EXC_3|有效结果报告断点|`!reset && (io_stout_valid && io_stout_bits_uop_exceptionVec_3)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|异常位定义：src/main/scala/xiangshan/package.scala:825–848；类型名见文内异常表。|
|STOREUNIT_EXC_6|有效结果报告store地址未对齐|`!reset && (io_stout_valid && io_stout_bits_uop_exceptionVec_6)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|异常位定义：src/main/scala/xiangshan/package.scala:825–848；类型名见文内异常表。|
|STOREUNIT_EXC_7|有效结果报告store访问故障|`!reset && (io_stout_valid && io_stout_bits_uop_exceptionVec_7)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|异常位定义：src/main/scala/xiangshan/package.scala:825–848；类型名见文内异常表。|
|STOREUNIT_EXC_15|有效结果报告store页故障|`!reset && (io_stout_valid && io_stout_bits_uop_exceptionVec_15)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|异常位定义：src/main/scala/xiangshan/package.scala:825–848；类型名见文内异常表。|
|STOREUNIT_EXC_19|有效结果报告硬件错误|`!reset && (io_stout_valid && io_stout_bits_uop_exceptionVec_19)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|异常位定义：src/main/scala/xiangshan/package.scala:825–848；类型名见文内异常表。|
|STOREUNIT_EXC_23|有效结果报告store客户机页故障|`!reset && (io_stout_valid && io_stout_bits_uop_exceptionVec_23)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|异常位定义：src/main/scala/xiangshan/package.scala:825–848；类型名见文内异常表。|

## 独立复查补充分仓

以下条目补齐正文提及但此前未独立表达的类别。每个条件均只使用当前IO，不以覆盖命中代替正确性检查。

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|IOFAULT_StoreUnit_st_pf|翻译有效响应报告st页故障|`!reset && (io_tlb_resp_valid && io_tlb_resp_bits_excp_0_pf_st)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|仅统计当前有效翻译响应字段；最终指令异常归属与优先级由独立检查确认。|
|IOFAULT_StoreUnit_st_gpf|翻译有效响应报告st客户机页故障|`!reset && (io_tlb_resp_valid && io_tlb_resp_bits_excp_0_gpf_st)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|仅统计当前有效翻译响应字段；最终指令异常归属与优先级由独立检查确认。|
|IOFAULT_StoreUnit_st_af|翻译有效响应报告st访问故障|`!reset && (io_tlb_resp_valid && io_tlb_resp_bits_excp_0_af_st)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|仅统计当前有效翻译响应字段；最终指令异常归属与优先级由独立检查确认。|
|VECEXC_StoreUnit_io_vecstout_0|io_vecstout反馈：不报告异常|`!reset && (io_vecstout_valid && io_vecstout_bits_hasException == 1'b0)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|该反馈为Valid-only，按各自valid统计，不编造ready。|
|VECEXC_StoreUnit_io_vecstout_1|io_vecstout反馈：报告异常|`!reset && (io_vecstout_valid && io_vecstout_bits_hasException == 1'b1)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|该反馈为Valid-only，按各自valid统计，不编造ready。|

## 实例适用范围

拆分store子请求入口及它与向量入口的竞争仅实例0；实例1的misalign_stin.valid接0。其余条目适用两个StoreUnit。

## 合法性、裁剪与排除项

当前生成RTL没有io_dcache、prefetch_req、prefetch_train接口，也没有stout/vecstout.ready。lsq_replenish没有独立valid，本文不裸采payload。

## 编码证据与端口核对

操作编码：`src/main/scala/xiangshan/package.scala:531–644`；Cache命令编码：`src/main/scala/xiangshan/cache/CacheConstants.scala:27–57`；重放原因：`src/main/scala/xiangshan/mem/lsqueue/LoadQueueReplay.scala:37–77`；异常编码：`src/main/scala/xiangshan/package.scala:825–848`。

异常位对应：3=断点，4=load地址未对齐，5=load访问故障，6=store地址未对齐，7=store访问故障，13=load页故障，15=store页故障，19=硬件错误，21=load客户机页故障，23=store客户机页故障。分类只使用该模块实际存在的位。CBO下游命令CLEAN=0、FLUSH=1、INVAL=2，依据StoreQueue.scala:844取fuOpType低两位。

<details><summary>正式条件引用的真实端口、方向和位宽</summary>

|端口|方向（相对本模块）|位宽|
|---|---|---|
|`io_feedback_slow_bits_hit`|输出|`1`|
|`io_feedback_slow_valid`|输出|`1`|
|`io_lsq_valid`|输出|`1`|
|`io_misalign_enq_req_ready`|输入|`1`|
|`io_misalign_enq_req_valid`|输出|`1`|
|`io_misalign_stin_ready`|输出|`1`|
|`io_misalign_stin_valid`|输入|`1`|
|`io_misalign_stout_bits_mmio`|输出|`1`|
|`io_misalign_stout_bits_nc`|输出|`1`|
|`io_misalign_stout_bits_need_rep`|输出|`1`|
|`io_misalign_stout_valid`|输出|`1`|
|`io_st_mask_out_valid`|输出|`1`|
|`io_stin_bits_uop_fuOpType`|输入|`[8:0]`|
|`io_stin_ready`|输出|`1`|
|`io_stin_valid`|输入|`1`|
|`io_stld_nuke_query_valid`|输出|`1`|
|`io_stout_bits_uop_exceptionVec_15`|输出|`1`|
|`io_stout_bits_uop_exceptionVec_19`|输出|`1`|
|`io_stout_bits_uop_exceptionVec_23`|输出|`1`|
|`io_stout_bits_uop_exceptionVec_3`|输出|`1`|
|`io_stout_bits_uop_exceptionVec_6`|输出|`1`|
|`io_stout_bits_uop_exceptionVec_7`|输出|`1`|
|`io_stout_valid`|输出|`1`|
|`io_tlb_req_valid`|输出|`1`|
|`io_tlb_resp_bits_excp_0_af_st`|输入|`1`|
|`io_tlb_resp_bits_excp_0_gpf_st`|输入|`1`|
|`io_tlb_resp_bits_excp_0_pf_st`|输入|`1`|
|`io_tlb_resp_bits_miss`|输入|`1`|
|`io_tlb_resp_valid`|输入|`1`|
|`io_vecstin_ready`|输出|`1`|
|`io_vecstin_valid`|输入|`1`|
|`io_vecstout_bits_hasException`|输出|`1`|
|`io_vecstout_valid`|输出|`1`|
|`reset`|输入|`1`|

</details>

## 核验状态

已静态核对本表全部端口与当前生成RTL声明，正式条件无历史算子、内部寄存器、二级以下端口、模板索引或省略写法。所有lane与关键合法值在 `../scalar_catalog.json` 中逐条展开。本次没有仿真或覆盖模型实现；独立review状态由总任务另行登记，作者不自行宣称全任务完成。

## 独立复查与统一采样门控

本文件的正式条件在 `MemBlock.clock` 上升沿更新前采样；`MemBlock.reset==0` 且当前观察实例的 `reset==0`，参与表达式的端口没有 X/Z 时才记录。多实例分别采集，当前 IO 事件不解释为未记录的历史过程。

[本模块独立复查记录](../module_review_common_execution.md)。当前有效/排除条目以正式 catalog 和最终汇总为准；复查记录中的数量保留各轮核验时点。
