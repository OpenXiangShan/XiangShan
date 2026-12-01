# StoreMisalignBuffer IO层面功能特性

版本：V2；日期：2026-11-29；本次静态核验工作树HEAD为 `15101253e2874df71a3e8590d930a901d778a4d4`，不将其冒充为RTL生成时提交。

## 职责与分析边界

拆分跨界store地址工作，汇总子响应，与SQ协商跨页项的出队，并返回普通/向量执行反馈。

- Scala主要来源：`src/main/scala/xiangshan/mem/lsqueue/StoreMisalignBuffer.scala:41`。
- Verilog准则：`build/rtl/StoreMisalignBuffer.sv`；SHA-256：`b23d35190588c7d3212bf7967f4d4c9da9c5648e35ccc6bff1c04c093b48a6d1`。
- 实际实例：`MemBlock.inner_storeMisalignBuffer`。
- 端口与父级接线：`../rtl_inventory.json`、`../rtl_bindings.json`。

## 条件与采样约定

采集时顶层`MemBlock.reset`与当前观察模块自身`reset`必须同时为0；本地条件中的`!reset`只表示本模块复位，顶层门控由最终采集路径补齐。未知值不计入覆盖。

所有正式条件仅组合本模块当前IO，在MemBlock时钟沿观察更新前端口，本地条件已显式写出`!reset`。`valid && ready`只在真实ready存在时表示接收，无ready通道只以valid表示出现。各行是独立场景，属于同一功能的一组属性可共享仓，但不同lane或合法编码均已展开成独立条目。数据正确、顺序正确和异常优先级属于预期检查，不作为条件命中门控。

转发响应等跨拍、无响应有效位的场景不使用历史状态或内部寄存器补充条件，也不将本拍请求配旧响应。不能由当前IO组合证明的原拆分已收紧为查询输入或有明确valid的后级报告。

## 按接口功能分组的特性与完整条件

### 分配与地址／数据／掩码回填

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|SMA-01_01_0_0_0|接收普通或向量跨界 store|`!reset && (io_enq_0_req_valid && io_enq_0_req_ready)`|保存正确请求。|索引已按实际端口逐项展开；按相应 `io_enq_0_req_bits_isvec` 或端口 1 位分类。|
|SMA-01_01_1_0_0|接收普通或向量跨界 store|`!reset && (io_enq_1_req_valid && io_enq_1_req_ready)`|保存正确请求。|索引已按实际端口逐项展开；按相应 `io_enq_0_req_bits_isvec` 或端口 1 位分类。|
|SMA-02_01_0_0_0|跨界store入口背压|`!reset && (io_enq_0_req_valid && !io_enq_0_req_ready)`|按请求年龄仲裁；不把未获选一律当作满。|两类独立。|
|SMA-02_01_1_0_0|跨界store入口背压|`!reset && (io_enq_1_req_valid && !io_enq_1_req_ready)`|按请求年龄仲裁；不把未获选一律当作满。|两类独立。|
|SMA-02_02_0_0_0|两路跨界store同拍竞争|`!reset && (io_enq_0_req_valid && io_enq_1_req_valid)`|按请求年龄仲裁；不把未获选一律当作满。|两类独立。|
|SMA-03_01_0_0_0|跨界store移交撤销信号出现|`!reset && (io_enq_0_revoke)`|撤销匹配请求。|两个独立事件/状态；revoke 需要以此前接收端口记录关联；不能用当前另一笔 enq payload 解释。|
|SMA-03_01_1_0_0|跨界store移交撤销信号出现|`!reset && (io_enq_1_revoke)`|撤销匹配请求。|两个独立事件/状态；revoke 需要以此前接收端口记录关联；不能用当前另一笔 enq payload 解释。|
|CLASS_StoreMisalignBuffer_io_enq_0_req_isvec_0|接收跨界入口0请求：标量访问|`!reset && (io_enq_0_req_valid && io_enq_0_req_ready && io_enq_0_req_bits_isvec == 0)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本地IO属性分类；向量/预取的完整功能树在独立专题，公共通路只记录实际端口。|
|CLASS_StoreMisalignBuffer_io_enq_0_req_isvec_1|接收跨界入口0请求：向量访问|`!reset && (io_enq_0_req_valid && io_enq_0_req_ready && io_enq_0_req_bits_isvec == 1)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本地IO属性分类；向量/预取的完整功能树在独立专题，公共通路只记录实际端口。|
|CLASS_StoreMisalignBuffer_io_enq_1_req_isvec_0|接收跨界入口1请求：标量访问|`!reset && (io_enq_1_req_valid && io_enq_1_req_ready && io_enq_1_req_bits_isvec == 0)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本地IO属性分类；向量/预取的完整功能树在独立专题，公共通路只记录实际端口。|
|CLASS_StoreMisalignBuffer_io_enq_1_req_isvec_1|接收跨界入口1请求：向量访问|`!reset && (io_enq_1_req_valid && io_enq_1_req_ready && io_enq_1_req_bits_isvec == 1)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本地IO属性分类；向量/预取的完整功能树在独立专题，公共通路只记录实际端口。|

### 跨界拆分与出队协调

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|SMA-03_02_0_0_0|跨界store缓冲报告非空|`!reset && (!io_toVecSplit_empty)`|检查非空条目的生命周期，身份由相应IO交易记录核对。|empty由!req_valid直接导出；仅表示当前缓冲持有请求，不能由此推导撤销、跨页或等待ROB头。|
|SMA-04_01_0_0_0|发出非最终子store|`!reset && (io_splitStoreReq_valid && io_splitStoreReq_ready && io_splitStoreReq_bits_isFinalSplit == 0)`|地址拆分和 SQ 身份正确。|b=0、1；以 `io_splitStoreReq_bits_isvec` 区分普通/向量。|
|SMA-04_01_0_0_1|发出最终子store|`!reset && (io_splitStoreReq_valid && io_splitStoreReq_ready && io_splitStoreReq_bits_isFinalSplit == 1)`|地址拆分和 SQ 身份正确。|b=0、1；以 `io_splitStoreReq_bits_isvec` 区分普通/向量。|
|SMA-05|子 store 请求受背压|`!reset && (io_splitStoreReq_valid && !io_splitStoreReq_ready)`|请求保持正确。|当前请求事件。|
|SMA-06|子 store 响应要求重试|`!reset && (io_splitStoreResp_valid && io_splitStoreResp_bits_need_rep)`|只重试未完成访问。|need_rep=0 可另列为无重试响应。|
|SMA-07_01_0_0_0|子store报告MMIO属性|`!reset && (io_splitStoreResp_valid && io_splitStoreResp_bits_mmio)`|按支持边界形成异常/完成结果。|两个独立场景，不省略 resp.valid。|
|SMA-07_02_0_0_0|子store报告非缓存属性|`!reset && (io_splitStoreResp_valid && io_splitStoreResp_bits_nc)`|按支持边界形成异常/完成结果。|两个独立场景，不省略 resp.valid。|
|SMA-09|跨页 store 与 SQ 指针匹配|`!reset && (io_sqControl_toStoreQueue_crossPageWithHit)`|后续 SQ 两段数据出队次序正确。|输出已编码“当前有效跨页条目和 SQ 指针匹配”，直接采集该 IO 事件。|
|SMA-10|拆分store缓冲发出可出队阶段提示|`!reset && (io_sqControl_toStoreQueue_crossPageCanDeq)`|实际出队由 doDeq 观察。|仅观察本模块输出阶段提示。单独该信号不能证明跨页，跨页目标见crossPageWithHit组合。|
|SMA-11|向量跨页请求与 SQ 当前微操作一致|`!reset && (io_sqControl_toStoreQueue_withSamePtr)`|重复 SQ 指针下不串微操作。|该接口报告已包含同 ROB/uop、向量、跨页及可出队约束。|
|SMA-12|SQ 报告实际出队|`!reset && (io_sqControl_toStoreMisalignBuffer_doDeq)`|正确结束相应条目。|单独事件；如果目标是“跨页匹配且此拍出队”，使用 `io_sqControl_toStoreQueue_crossPageWithHit && io_sqControl_toStoreMisalignBuffer_doDeq` 另建交叉仓。|
|CLASS_StoreMisalignBuffer_io_splitStoreReq_isvec_0|接收拆分store子请求：标量访问|`!reset && (io_splitStoreReq_valid && io_splitStoreReq_ready && io_splitStoreReq_bits_isvec == 0)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本地IO属性分类；向量/预取的完整功能树在独立专题，公共通路只记录实际端口。|
|CLASS_StoreMisalignBuffer_io_splitStoreReq_isvec_1|接收拆分store子请求：向量访问|`!reset && (io_splitStoreReq_valid && io_splitStoreReq_ready && io_splitStoreReq_bits_isvec == 1)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本地IO属性分类；向量/预取的完整功能树在独立专题，公共通路只记录实际端口。|
|CLASS_StoreMisalignBuffer_io_splitStoreReq_is128bit_0|接收拆分store子请求：非128位访问|`!reset && (io_splitStoreReq_valid && io_splitStoreReq_ready && io_splitStoreReq_bits_is128bit == 0)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本地IO属性分类；向量/预取的完整功能树在独立专题，公共通路只记录实际端口。|
|CLASS_StoreMisalignBuffer_io_splitStoreReq_isFinalSplit_0|接收拆分store子请求：非最终子请求|`!reset && (io_splitStoreReq_valid && io_splitStoreReq_ready && io_splitStoreReq_bits_isFinalSplit == 0)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本地IO属性分类；向量/预取的完整功能树在独立专题，公共通路只记录实际端口。|
|CLASS_StoreMisalignBuffer_io_splitStoreReq_isFinalSplit_1|接收拆分store子请求：最终子请求|`!reset && (io_splitStoreReq_valid && io_splitStoreReq_ready && io_splitStoreReq_bits_isFinalSplit == 1)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本地IO属性分类；向量/预取的完整功能树在独立专题，公共通路只记录实际端口。|

### 异常、重定向与取消

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|SMA-08|子 store 响应报告异常|`!reset && (io_splitStoreResp_valid && (io_splitStoreResp_bits_uop_exceptionVec_3 \|\| io_splitStoreResp_bits_uop_exceptionVec_6 \|\| io_splitStoreResp_bits_uop_exceptionVec_7 \|\| io_splitStoreResp_bits_uop_exceptionVec_15 \|\| io_splitStoreResp_bits_uop_exceptionVec_19 \|\| io_splitStoreResp_bits_uop_exceptionVec_23))`|异常归属正确。|六种异常分仓；需要时以已接收子请求 ROB 匹配。|
|SMA-15|redirect 与未结束缓冲并发|`!reset && (io_redirect_valid && !io_toVecSplit_empty)`|按 ROB 年龄及 flush 自身语义检查。|仅表示两者并发；不声称当前条目一定被取消。|
|STOREMISALIGNBUFFER_EXC_3|有效结果报告断点|`!reset && (io_splitStoreResp_valid && io_splitStoreResp_bits_uop_exceptionVec_3)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|异常位定义：src/main/scala/xiangshan/package.scala:825–848；类型名见文内异常表。|
|STOREMISALIGNBUFFER_EXC_6|有效结果报告store地址未对齐|`!reset && (io_splitStoreResp_valid && io_splitStoreResp_bits_uop_exceptionVec_6)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|异常位定义：src/main/scala/xiangshan/package.scala:825–848；类型名见文内异常表。|
|STOREMISALIGNBUFFER_EXC_7|有效结果报告store访问故障|`!reset && (io_splitStoreResp_valid && io_splitStoreResp_bits_uop_exceptionVec_7)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|异常位定义：src/main/scala/xiangshan/package.scala:825–848；类型名见文内异常表。|
|STOREMISALIGNBUFFER_EXC_15|有效结果报告store页故障|`!reset && (io_splitStoreResp_valid && io_splitStoreResp_bits_uop_exceptionVec_15)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|异常位定义：src/main/scala/xiangshan/package.scala:825–848；类型名见文内异常表。|
|STOREMISALIGNBUFFER_EXC_19|有效结果报告硬件错误|`!reset && (io_splitStoreResp_valid && io_splitStoreResp_bits_uop_exceptionVec_19)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|异常位定义：src/main/scala/xiangshan/package.scala:825–848；类型名见文内异常表。|
|STOREMISALIGNBUFFER_EXC_23|有效结果报告store客户机页故障|`!reset && (io_splitStoreResp_valid && io_splitStoreResp_bits_uop_exceptionVec_23)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|异常位定义：src/main/scala/xiangshan/package.scala:825–848；类型名见文内异常表。|

### 入口、结果与属性分类

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|SMA-13_01_0_0_0|普通跨界store结果被接收|`!reset && (io_writeBack_valid && io_writeBack_ready)`|执行反馈、异常和身份正确。|两个独立场景。|
|SMA-13_02_0_0_0|普通跨界store结果背压|`!reset && (io_writeBack_valid && !io_writeBack_ready)`|执行反馈、异常和身份正确。|两个独立场景。|

### 向量交接（本地接口）

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|SMA-14_01_0_0_0|向量跨界 store 元素反馈|`!reset && (io_vecWriteBack_0_valid)`|向量合并侧收到正确元素结果。|索引已按实际端口逐项展开；按对应 hasException 分仓；当前无 ready。|
|SMA-14_01_1_0_0|向量跨界 store 元素反馈|`!reset && (io_vecWriteBack_1_valid)`|向量合并侧收到正确元素结果。|索引已按实际端口逐项展开；按对应 hasException 分仓；当前无 ready。|

## 独立复查补充分仓

以下条目补齐正文提及但此前未独立表达的类别。每个条件均只使用当前IO，不以覆盖命中代替正确性检查。

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|SMA_REPLAY_0|子store响应：不要求重试|`!reset && (io_splitStoreResp_valid && io_splitStoreResp_bits_need_rep == 1'b0)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|仅响应类别；异常、MMIO、非缓存属性独立统计。|
|VECEXC_StoreMisalignBuffer_io_vecWriteBack_0_0|io_vecWriteBack_0反馈：不报告异常|`!reset && (io_vecWriteBack_0_valid && io_vecWriteBack_0_bits_hasException == 1'b0)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|该反馈为Valid-only，按各自valid统计，不编造ready。|
|VECEXC_StoreMisalignBuffer_io_vecWriteBack_1_0|io_vecWriteBack_1反馈：不报告异常|`!reset && (io_vecWriteBack_1_valid && io_vecWriteBack_1_bits_hasException == 1'b0)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|该反馈为Valid-only，按各自valid统计，不编造ready。|
|SMA_REPLAY_1|子store响应：要求重试|`!reset && (io_splitStoreResp_valid && io_splitStoreResp_bits_need_rep == 1'b1)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|仅响应类别；异常、MMIO、非缓存属性独立统计。|
|VECEXC_StoreMisalignBuffer_io_vecWriteBack_0_1|io_vecWriteBack_0反馈：报告异常|`!reset && (io_vecWriteBack_0_valid && io_vecWriteBack_0_bits_hasException == 1'b1)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|该反馈为Valid-only，按各自valid统计，不编造ready。|
|VECEXC_StoreMisalignBuffer_io_vecWriteBack_1_1|io_vecWriteBack_1反馈：报告异常|`!reset && (io_vecWriteBack_1_valid && io_vecWriteBack_1_bits_hasException == 1'b1)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|该反馈为Valid-only，按各自valid统计，不编造ready。|
|SMA_CROSSPAGE_DEQ|匹配跨页store在本拍出队|`!reset && (io_sqControl_toStoreQueue_crossPageWithHit && io_sqControl_toStoreMisalignBuffer_doDeq)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|两个当前IO报告相与，明确限定实际匹配跨页条目。|

## 独立复查排除的目标

这些旧编号仅保留作排除记录，不计入正向覆盖分母。

|编号|原目标|排除原因|
|---|---|---|
|CLASS_StoreMisalignBuffer_io_splitStoreReq_is128bit_1|接收拆分store子请求：128位访问（排除）|`!reset && (io_splitStoreReq_valid && io_splitStoreReq_ready && io_splitStoreReq_bits_is128bit == 1)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|StoreMisalignBuffer拆分载荷由零值初始化，is128bit未设置；生成RTL两个is128bit寄存器只复位0并保持/清0，正常复位后恒0。；排除原因：StoreMisalignBuffer拆分载荷由零值初始化，is128bit未设置；生成RTL两个is128bit寄存器只复位0并保持/清0，正常复位后恒0。|

## 合法性、裁剪与排除项

overwriteExpBuf已裁剪，向量writeBack无ready。crossPageCanDeq不能独立证明跨页项，跨页出队目标额外要求crossPageWithHit。

## 编码证据与端口核对

操作编码：`src/main/scala/xiangshan/package.scala:531–644`；Cache命令编码：`src/main/scala/xiangshan/cache/CacheConstants.scala:27–57`；重放原因：`src/main/scala/xiangshan/mem/lsqueue/LoadQueueReplay.scala:37–77`；异常编码：`src/main/scala/xiangshan/package.scala:825–848`。

异常位对应：3=断点，4=load地址未对齐，5=load访问故障，6=store地址未对齐，7=store访问故障，13=load页故障，15=store页故障，19=硬件错误，21=load客户机页故障，23=store客户机页故障。分类只使用该模块实际存在的位。CBO下游命令CLEAN=0、FLUSH=1、INVAL=2，依据StoreQueue.scala:844取fuOpType低两位。

<details><summary>正式条件引用的真实端口、方向和位宽</summary>

|端口|方向（相对本模块）|位宽|
|---|---|---|
|`io_enq_0_req_bits_isvec`|输入|`1`|
|`io_enq_0_req_ready`|输出|`1`|
|`io_enq_0_req_valid`|输入|`1`|
|`io_enq_0_revoke`|输入|`1`|
|`io_enq_1_req_bits_isvec`|输入|`1`|
|`io_enq_1_req_ready`|输出|`1`|
|`io_enq_1_req_valid`|输入|`1`|
|`io_enq_1_revoke`|输入|`1`|
|`io_redirect_valid`|输入|`1`|
|`io_splitStoreReq_bits_is128bit`|输出|`1`|
|`io_splitStoreReq_bits_isFinalSplit`|输出|`1`|
|`io_splitStoreReq_bits_isvec`|输出|`1`|
|`io_splitStoreReq_ready`|输入|`1`|
|`io_splitStoreReq_valid`|输出|`1`|
|`io_splitStoreResp_bits_mmio`|输入|`1`|
|`io_splitStoreResp_bits_nc`|输入|`1`|
|`io_splitStoreResp_bits_need_rep`|输入|`1`|
|`io_splitStoreResp_bits_uop_exceptionVec_15`|输入|`1`|
|`io_splitStoreResp_bits_uop_exceptionVec_19`|输入|`1`|
|`io_splitStoreResp_bits_uop_exceptionVec_23`|输入|`1`|
|`io_splitStoreResp_bits_uop_exceptionVec_3`|输入|`1`|
|`io_splitStoreResp_bits_uop_exceptionVec_6`|输入|`1`|
|`io_splitStoreResp_bits_uop_exceptionVec_7`|输入|`1`|
|`io_splitStoreResp_valid`|输入|`1`|
|`io_sqControl_toStoreMisalignBuffer_doDeq`|输入|`1`|
|`io_sqControl_toStoreQueue_crossPageCanDeq`|输出|`1`|
|`io_sqControl_toStoreQueue_crossPageWithHit`|输出|`1`|
|`io_sqControl_toStoreQueue_withSamePtr`|输出|`1`|
|`io_toVecSplit_empty`|输出|`1`|
|`io_vecWriteBack_0_bits_hasException`|输出|`1`|
|`io_vecWriteBack_0_valid`|输出|`1`|
|`io_vecWriteBack_1_bits_hasException`|输出|`1`|
|`io_vecWriteBack_1_valid`|输出|`1`|
|`io_writeBack_ready`|输入|`1`|
|`io_writeBack_valid`|输出|`1`|
|`reset`|输入|`1`|

</details>

## 核验状态

已静态核对本表全部端口与当前生成RTL声明，正式条件无历史算子、内部寄存器、二级以下端口、模板索引或省略写法。所有lane与关键合法值在 `../scalar_catalog.json` 中逐条展开。本次没有仿真或覆盖模型实现；独立review状态由总任务另行登记，作者不自行宣称全任务完成。

## 独立复查与统一采样门控

本文件的正式条件在 `MemBlock.clock` 上升沿更新前采样；`MemBlock.reset==0` 且当前观察实例的 `reset==0`，参与表达式的端口没有 X/Z 时才记录。多实例分别采集，当前 IO 事件不解释为未记录的历史过程。

[本模块独立复查记录](../module_review_common_execution.md)。当前有效/排除条目以正式 catalog 和最终汇总为准；复查记录中的数量保留各轮核验时点。
