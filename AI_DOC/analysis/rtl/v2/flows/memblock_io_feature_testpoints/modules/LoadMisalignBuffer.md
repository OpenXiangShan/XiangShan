# LoadMisalignBuffer IO层面功能特性

版本：V2；日期：2026-11-29；本次静态核验工作树HEAD为 `15101253e2874df71a3e8590d930a901d778a4d4`，不将其冒充为RTL生成时提交。

## 职责与分析边界

把移交的跨界读拆成子请求，汇集子响应，经普通唤醒重试或向量结果路径返回数据及异常。

- Scala主要来源：`src/main/scala/xiangshan/mem/lsqueue/LoadMisalignBuffer.scala:39`。
- Verilog准则：`build/rtl/LoadMisalignBuffer.sv`；SHA-256：`e1cbf3cd9fb7db8fd33284153aed80f433a4f2928ddade7a276dcf3f4fb8088e`。
- 实际实例：`MemBlock.inner_loadMisalignBuffer`。
- 端口与父级接线：`../rtl_inventory.json`、`../rtl_bindings.json`。

## 条件与采样约定

采集时顶层`MemBlock.reset`与当前观察模块自身`reset`必须同时为0；本地条件中的`!reset`只表示本模块复位，顶层门控由最终采集路径补齐。未知值不计入覆盖。

所有正式条件仅组合本模块当前IO，在MemBlock时钟沿观察更新前端口，本地条件已显式写出`!reset`。`valid && ready`只在真实ready存在时表示接收，无ready通道只以valid表示出现。各行是独立场景，属于同一功能的一组属性可共享仓，但不同lane或合法编码均已展开成独立条目。数据正确、顺序正确和异常优先级属于预期检查，不作为条件命中门控。

转发响应等跨拍、无响应有效位的场景不使用历史状态或内部寄存器补充条件，也不将本拍请求配旧响应。不能由当前IO组合证明的原拆分已收紧为查询输入或有明确valid的后级报告。

## 按接口功能分组的特性与完整条件

### 分配与地址／数据／掩码回填

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|LMA-01_01_0_0_0|接收普通或向量跨界 load|`!reset && (io_enq_0_req_valid && io_enq_0_req_ready)`|选中请求和身份正确保存。|索引已按实际端口逐项展开；以 `io_enq_0_req_bits_isvec` 或对应端口位分普通/向量。|
|LMA-01_01_1_0_0|接收普通或向量跨界 load|`!reset && (io_enq_1_req_valid && io_enq_1_req_ready)`|选中请求和身份正确保存。|索引已按实际端口逐项展开；以 `io_enq_0_req_bits_isvec` 或对应端口位分普通/向量。|
|LMA-01_01_2_0_0|接收普通或向量跨界 load|`!reset && (io_enq_2_req_valid && io_enq_2_req_ready)`|选中请求和身份正确保存。|索引已按实际端口逐项展开；以 `io_enq_0_req_bits_isvec` 或对应端口位分普通/向量。|
|LMA-02_01_0_0_0|跨界load入口背压|`!reset && (io_enq_0_req_valid && !io_enq_0_req_ready)`|按仲裁/协议处理。|两类分别建仓；不将所有未获 ready 请求都解释为容量已满。|
|LMA-02_01_1_0_0|跨界load入口背压|`!reset && (io_enq_1_req_valid && !io_enq_1_req_ready)`|按仲裁/协议处理。|两类分别建仓；不将所有未获 ready 请求都解释为容量已满。|
|LMA-02_01_2_0_0|跨界load入口背压|`!reset && (io_enq_2_req_valid && !io_enq_2_req_ready)`|按仲裁/协议处理。|两类分别建仓；不将所有未获 ready 请求都解释为容量已满。|
|LMA-02_02_0_0_0|多路跨界load同拍竞争|`!reset && ((io_enq_0_req_valid && io_enq_1_req_valid) \|\| (io_enq_0_req_valid && io_enq_2_req_valid) \|\| (io_enq_1_req_valid && io_enq_2_req_valid))`|按仲裁/协议处理。|两类分别建仓；不将所有未获 ready 请求都解释为容量已满。|
|CLASS_LoadMisalignBuffer_io_enq_0_req_isvec_0|接收跨界入口0请求：标量访问|`!reset && (io_enq_0_req_valid && io_enq_0_req_ready && io_enq_0_req_bits_isvec == 0)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本地IO属性分类；向量/预取的完整功能树在独立专题，公共通路只记录实际端口。|
|CLASS_LoadMisalignBuffer_io_enq_0_req_isvec_1|接收跨界入口0请求：向量访问|`!reset && (io_enq_0_req_valid && io_enq_0_req_ready && io_enq_0_req_bits_isvec == 1)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本地IO属性分类；向量/预取的完整功能树在独立专题，公共通路只记录实际端口。|
|CLASS_LoadMisalignBuffer_io_enq_1_req_isvec_0|接收跨界入口1请求：标量访问|`!reset && (io_enq_1_req_valid && io_enq_1_req_ready && io_enq_1_req_bits_isvec == 0)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本地IO属性分类；向量/预取的完整功能树在独立专题，公共通路只记录实际端口。|
|CLASS_LoadMisalignBuffer_io_enq_1_req_isvec_1|接收跨界入口1请求：向量访问|`!reset && (io_enq_1_req_valid && io_enq_1_req_ready && io_enq_1_req_bits_isvec == 1)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本地IO属性分类；向量/预取的完整功能树在独立专题，公共通路只记录实际端口。|
|CLASS_LoadMisalignBuffer_io_enq_2_req_isvec_0|接收跨界入口2请求：标量访问|`!reset && (io_enq_2_req_valid && io_enq_2_req_ready && io_enq_2_req_bits_isvec == 0)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本地IO属性分类；向量/预取的完整功能树在独立专题，公共通路只记录实际端口。|
|CLASS_LoadMisalignBuffer_io_enq_2_req_isvec_1|接收跨界入口2请求：向量访问|`!reset && (io_enq_2_req_valid && io_enq_2_req_ready && io_enq_2_req_bits_isvec == 1)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本地IO属性分类；向量/预取的完整功能树在独立专题，公共通路只记录实际端口。|

### 跨界拆分与出队协调

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|LMA-03_01_0_0_0|发出非最终子load|`!reset && (io_splitLoadReq_valid && io_splitLoadReq_ready && io_splitLoadReq_bits_isFinalSplit == 0)`|子地址与 mask 覆盖原访问字节。|b=0、1；isFinalSplit=0 表示非最终子请求，可能还包含唤醒重发，不硬解释为第一次。|
|LMA-03_01_0_0_1|发出最终子load|`!reset && (io_splitLoadReq_valid && io_splitLoadReq_ready && io_splitLoadReq_bits_isFinalSplit == 1)`|子地址与 mask 覆盖原访问字节。|b=0、1；isFinalSplit=0 表示非最终子请求，可能还包含唤醒重发，不硬解释为第一次。|
|LMA-04|拆分子load被接收|`!reset && (io_splitLoadReq_valid && io_splitLoadReq_ready)`|按类别处理和返回。|分别按 `io_splitLoadReq_bits_isvec`、`io_splitLoadReq_bits_is128bit`、`io_splitLoadReq_bits_misalignNeedWakeUp` 建有意义分类，避免全交叉。|
|LMA-05|子 load 请求被背压|`!reset && (io_splitLoadReq_valid && !io_splitLoadReq_ready)`|请求保持正确。|仅请求出现，不能要求输出已经成功。|
|LMA-07_01_0_0_0|子load报告MMIO属性|`!reset && (io_splitLoadResp_valid && io_splitLoadResp_bits_mmio)`|按跨界访问支持边界生成结果/异常。|两个独立场景。|
|LMA-07_02_0_0_0|子load报告非缓存属性|`!reset && (io_splitLoadResp_valid && io_splitLoadResp_bits_nc)`|按跨界访问支持边界生成结果/异常。|两个独立场景。|
|CLASS_LoadMisalignBuffer_io_splitLoadReq_isvec_0|接收拆分load子请求：标量访问|`!reset && (io_splitLoadReq_valid && io_splitLoadReq_ready && io_splitLoadReq_bits_isvec == 0)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本地IO属性分类；向量/预取的完整功能树在独立专题，公共通路只记录实际端口。|
|CLASS_LoadMisalignBuffer_io_splitLoadReq_isvec_1|接收拆分load子请求：向量访问|`!reset && (io_splitLoadReq_valid && io_splitLoadReq_ready && io_splitLoadReq_bits_isvec == 1)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本地IO属性分类；向量/预取的完整功能树在独立专题，公共通路只记录实际端口。|
|CLASS_LoadMisalignBuffer_io_splitLoadReq_is128bit_0|接收拆分load子请求：非128位访问|`!reset && (io_splitLoadReq_valid && io_splitLoadReq_ready && io_splitLoadReq_bits_is128bit == 0)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本地IO属性分类；向量/预取的完整功能树在独立专题，公共通路只记录实际端口。|
|CLASS_LoadMisalignBuffer_io_splitLoadReq_isFinalSplit_0|接收拆分load子请求：非最终子请求|`!reset && (io_splitLoadReq_valid && io_splitLoadReq_ready && io_splitLoadReq_bits_isFinalSplit == 0)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本地IO属性分类；向量/预取的完整功能树在独立专题，公共通路只记录实际端口。|
|CLASS_LoadMisalignBuffer_io_splitLoadReq_isFinalSplit_1|接收拆分load子请求：最终子请求|`!reset && (io_splitLoadReq_valid && io_splitLoadReq_ready && io_splitLoadReq_bits_isFinalSplit == 1)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本地IO属性分类；向量/预取的完整功能树在独立专题，公共通路只记录实际端口。|
|CLASS_LoadMisalignBuffer_io_splitLoadReq_mmio_0|接收拆分load子请求：未标为MMIO|`!reset && (io_splitLoadReq_valid && io_splitLoadReq_ready && io_splitLoadReq_bits_mmio == 0)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本地IO属性分类；向量/预取的完整功能树在独立专题，公共通路只记录实际端口。|
|CLASS_LoadMisalignBuffer_io_splitLoadReq_nc_0|接收拆分load子请求：未标为非缓存|`!reset && (io_splitLoadReq_valid && io_splitLoadReq_ready && io_splitLoadReq_bits_nc == 0)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本地IO属性分类；向量/预取的完整功能树在独立专题，公共通路只记录实际端口。|

### 重放与提示

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|LMA-06|收到子 load 重试报告|`!reset && (io_splitLoadResp_valid && (io_splitLoadResp_bits_rep_info_cause_0 \|\| io_splitLoadResp_bits_rep_info_cause_1 \|\| io_splitLoadResp_bits_rep_info_cause_2 \|\| io_splitLoadResp_bits_rep_info_cause_3 \|\| io_splitLoadResp_bits_rep_info_cause_4 \|\| io_splitLoadResp_bits_rep_info_cause_5 \|\| io_splitLoadResp_bits_rep_info_cause_6 \|\| io_splitLoadResp_bits_rep_info_cause_7 \|\| io_splitLoadResp_bits_rep_info_cause_8 \|\| io_splitLoadResp_bits_rep_info_cause_9 \|\| io_splitLoadResp_bits_rep_info_cause_10))`|应重试尚未完成子访问。|每个 cause 位分别可分仓；所有位为 0 另列“无重试原因响应”。|

### 异常、重定向与取消

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|LMA-08|子 load 返回异常|`!reset && (io_splitLoadResp_valid && (io_splitLoadResp_bits_uop_exceptionVec_3 \|\| io_splitLoadResp_bits_uop_exceptionVec_4 \|\| io_splitLoadResp_bits_uop_exceptionVec_5 \|\| io_splitLoadResp_bits_uop_exceptionVec_13 \|\| io_splitLoadResp_bits_uop_exceptionVec_19 \|\| io_splitLoadResp_bits_uop_exceptionVec_21))`|异常数据和地址正确。|各异常分别建仓；若要归因于当前缓存条目，需由 IO 请求/响应的 ROB 身份记录进一步匹配。|
|LMA-11|有拆分请求时同时收到 redirect|`!reset && (io_redirect_valid && io_splitLoadReq_valid)`|取消关系由 ROB 顺序检查负责。|只定义接口并发；没有事务年龄比较不能命名为“当前请求被 flush”。|
|LOADMISALIGNBUFFER_EXC_3|有效结果报告断点|`!reset && (io_splitLoadResp_valid && io_splitLoadResp_bits_uop_exceptionVec_3)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|异常位定义：src/main/scala/xiangshan/package.scala:825–848；类型名见文内异常表。|
|LOADMISALIGNBUFFER_EXC_4|有效结果报告load地址未对齐|`!reset && (io_splitLoadResp_valid && io_splitLoadResp_bits_uop_exceptionVec_4)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|异常位定义：src/main/scala/xiangshan/package.scala:825–848；类型名见文内异常表。|
|LOADMISALIGNBUFFER_EXC_5|有效结果报告load访问故障|`!reset && (io_splitLoadResp_valid && io_splitLoadResp_bits_uop_exceptionVec_5)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|异常位定义：src/main/scala/xiangshan/package.scala:825–848；类型名见文内异常表。|
|LOADMISALIGNBUFFER_EXC_13|有效结果报告load页故障|`!reset && (io_splitLoadResp_valid && io_splitLoadResp_bits_uop_exceptionVec_13)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|异常位定义：src/main/scala/xiangshan/package.scala:825–848；类型名见文内异常表。|
|LOADMISALIGNBUFFER_EXC_19|有效结果报告硬件错误|`!reset && (io_splitLoadResp_valid && io_splitLoadResp_bits_uop_exceptionVec_19)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|异常位定义：src/main/scala/xiangshan/package.scala:825–848；类型名见文内异常表。|
|LOADMISALIGNBUFFER_EXC_21|有效结果报告load客户机页故障|`!reset && (io_splitLoadResp_valid && io_splitLoadResp_bits_uop_exceptionVec_21)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|异常位定义：src/main/scala/xiangshan/package.scala:825–848；类型名见文内异常表。|

### 入口、结果与属性分类

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|LMA-09_01_0_0_0|普通跨界load结果被接收|`!reset && (io_writeBack_valid && io_writeBack_ready)`|合并、扩展和异常正确。|两类分别建仓；普通成功 load 的部分合并结果可能经唤醒重发回到 LoadUnit，不能只统计本端 writeBack 作为全部完成。|
|LMA-09_02_0_0_0|普通跨界load结果背压|`!reset && (io_writeBack_valid && !io_writeBack_ready)`|合并、扩展和异常正确。|两类分别建仓；普通成功 load 的部分合并结果可能经唤醒重发回到 LoadUnit，不能只统计本端 writeBack 作为全部完成。|

### 向量交接（本地接口）

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|LMA-10|向量跨界load结果出现|`!reset && (io_vecWriteBack_valid)`|向量数据 mask 和元素身份正确。|按 `io_vecWriteBack_bits_hasException` 分类；当前无 vecWriteBack.ready，mmio/nc payload 也未保留。|

## 独立复查补充分仓

以下条目补齐正文提及但此前未独立表达的类别。每个条件均只使用当前IO，不以覆盖命中代替正确性检查。

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|LMA_REPLAY_CAUSE_0|子load报告重试：地址依赖尚未明确|`!reset && (io_splitLoadResp_valid && io_splitLoadResp_bits_rep_info_cause_0)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|每个接口原因位单独统计，不用内部状态反推根因。|
|LMA_REPLAY_CAUSE_1|子load报告重试：翻译缺失|`!reset && (io_splitLoadResp_valid && io_splitLoadResp_bits_rep_info_cause_1)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|每个接口原因位单独统计，不用内部状态反推根因。|
|LMA_REPLAY_CAUSE_2|子load报告重试：store转发数据未就绪|`!reset && (io_splitLoadResp_valid && io_splitLoadResp_bits_rep_info_cause_2)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|每个接口原因位单独统计，不用内部状态反推根因。|
|LMA_REPLAY_CAUSE_3|子load报告重试：Cache需重试|`!reset && (io_splitLoadResp_valid && io_splitLoadResp_bits_rep_info_cause_3)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|每个接口原因位单独统计，不用内部状态反推根因。|
|LMA_REPLAY_CAUSE_4|子load报告重试：Cache缺失|`!reset && (io_splitLoadResp_valid && io_splitLoadResp_bits_rep_info_cause_4)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|每个接口原因位单独统计，不用内部状态反推根因。|
|LMA_REPLAY_CAUSE_6|子load报告重试：bank冲突|`!reset && (io_splitLoadResp_valid && io_splitLoadResp_bits_rep_info_cause_6)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|每个接口原因位单独统计，不用内部状态反推根因。|
|LMA_REPLAY_CAUSE_7|子load报告重试：读读检查队列不能接收|`!reset && (io_splitLoadResp_valid && io_splitLoadResp_bits_rep_info_cause_7)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|每个接口原因位单独统计，不用内部状态反推根因。|
|LMA_REPLAY_CAUSE_8|子load报告重试：读写检查队列不能接收|`!reset && (io_splitLoadResp_valid && io_splitLoadResp_bits_rep_info_cause_8)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|每个接口原因位单独统计，不用内部状态反推根因。|
|LMA_REPLAY_CAUSE_9|子load报告重试：store/load冲突|`!reset && (io_splitLoadResp_valid && io_splitLoadResp_bits_rep_info_cause_9)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|每个接口原因位单独统计，不用内部状态反推根因。|
|LMA_WAKEUP_0|拆分load子请求：普通拆分|`!reset && (io_splitLoadReq_valid && io_splitLoadReq_ready && io_splitLoadReq_bits_misalignNeedWakeUp == 1'b0)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|misalignNeedWakeUp来自公开子请求IO；非最终标志本身不能区分第一次和唤醒重试。|
|VECEXC_LoadMisalignBuffer_io_vecWriteBack_0|io_vecWriteBack反馈：不报告异常|`!reset && (io_vecWriteBack_valid && io_vecWriteBack_bits_hasException == 1'b0)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|该反馈为Valid-only，按各自valid统计，不编造ready。|
|LMA_WAKEUP_1|拆分load子请求：唤醒重试|`!reset && (io_splitLoadReq_valid && io_splitLoadReq_ready && io_splitLoadReq_bits_misalignNeedWakeUp == 1'b1)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|misalignNeedWakeUp来自公开子请求IO；非最终标志本身不能区分第一次和唤醒重试。|
|VECEXC_LoadMisalignBuffer_io_vecWriteBack_1|io_vecWriteBack反馈：报告异常|`!reset && (io_vecWriteBack_valid && io_vecWriteBack_bits_hasException == 1'b1)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|该反馈为Valid-only，按各自valid统计，不编造ready。|

## 独立复查排除的目标

这些旧编号仅保留作排除记录，不计入正向覆盖分母。

|编号|原目标|排除原因|
|---|---|---|
|CLASS_LoadMisalignBuffer_io_splitLoadReq_is128bit_1|接收拆分load子请求：128位访问（排除）|`!reset && (io_splitLoadReq_valid && io_splitLoadReq_ready && io_splitLoadReq_bits_is128bit == 1)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|LoadMisalignBuffer拆分载荷由零值初始化，is128bit未被设置；生成RTL中对应两个寄存器只复位0并保持/清0，正常复位后该输出恒0，不是合法正向目标。；排除原因：LoadMisalignBuffer拆分载荷由零值初始化，is128bit未被设置；生成RTL中对应两个寄存器只复位0并保持/清0，正常复位后该输出恒0，不是合法正向目标。|
|CLASS_LoadMisalignBuffer_io_splitLoadReq_mmio_1|接收拆分load子请求：标为MMIO（排除）|`!reset && (io_splitLoadReq_valid && io_splitLoadReq_ready && io_splitLoadReq_bits_mmio == 1)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|LoadMisalignBuffer拆分载荷由零值初始化，mmio未被设置；生成RTL中对应两个寄存器只复位0并保持/清0，正常复位后该输出恒0，不是合法正向目标。；排除原因：LoadMisalignBuffer拆分载荷由零值初始化，mmio未被设置；生成RTL中对应两个寄存器只复位0并保持/清0，正常复位后该输出恒0，不是合法正向目标。|
|CLASS_LoadMisalignBuffer_io_splitLoadReq_nc_1|接收拆分load子请求：标为非缓存（排除）|`!reset && (io_splitLoadReq_valid && io_splitLoadReq_ready && io_splitLoadReq_bits_nc == 1)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|LoadMisalignBuffer拆分载荷由零值初始化，nc未被设置；生成RTL中对应两个寄存器只复位0并保持/清0，正常复位后该输出恒0，不是合法正向目标。；排除原因：LoadMisalignBuffer拆分载荷由零值初始化，nc未被设置；生成RTL中对应两个寄存器只复位0并保持/清0，正常复位后该输出恒0，不是合法正向目标。|
|LMA_REPLAY_CAUSE_5|子load报告重试：路预测失败（排除）|`!reset && (io_splitLoadResp_valid && io_splitLoadResp_bits_rep_info_cause_5)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|LoadUnit.sv:1891–1908的s3_mab_sel_rep_cause对应位恒0：拆分响应不携带路预测失败位5，也不携带本级移交缓冲失败位10；MemBlock将此响应直连LoadMisalignBuffer，故正向不可达。；排除原因：LoadUnit.sv:1891–1908的s3_mab_sel_rep_cause对应位恒0：拆分响应不携带路预测失败位5，也不携带本级移交缓冲失败位10；MemBlock将此响应直连LoadMisalignBuffer，故正向不可达。|
|LMA_REPLAY_CAUSE_10|子load报告重试：跨界缓冲不能接收（排除）|`!reset && (io_splitLoadResp_valid && io_splitLoadResp_bits_rep_info_cause_10)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|LoadUnit.sv:1891–1908的s3_mab_sel_rep_cause对应位恒0：拆分响应不携带路预测失败位5，也不携带本级移交缓冲失败位10；MemBlock将此响应直连LoadMisalignBuffer，故正向不可达。；排除原因：LoadUnit.sv:1891–1908的s3_mab_sel_rep_cause对应位恒0：拆分响应不携带路预测失败位5，也不携带本级移交缓冲失败位10；MemBlock将此响应直连LoadMisalignBuffer，故正向不可达。|

## 合法性、裁剪与排除项

loadMisalignFull、overwriteExpBuf、flushLdExpBuff、向量反馈mmio/nc及vecWriteBack.ready已裁剪。isFinalSplit=0只说明非最终请求，也可能包含唤醒重试，不能命名为第一次访问。

## 编码证据与端口核对

操作编码：`src/main/scala/xiangshan/package.scala:531–644`；Cache命令编码：`src/main/scala/xiangshan/cache/CacheConstants.scala:27–57`；重放原因：`src/main/scala/xiangshan/mem/lsqueue/LoadQueueReplay.scala:37–77`；异常编码：`src/main/scala/xiangshan/package.scala:825–848`。

异常位对应：3=断点，4=load地址未对齐，5=load访问故障，6=store地址未对齐，7=store访问故障，13=load页故障，15=store页故障，19=硬件错误，21=load客户机页故障，23=store客户机页故障。分类只使用该模块实际存在的位。CBO下游命令CLEAN=0、FLUSH=1、INVAL=2，依据StoreQueue.scala:844取fuOpType低两位。

<details><summary>正式条件引用的真实端口、方向和位宽</summary>

|端口|方向（相对本模块）|位宽|
|---|---|---|
|`io_enq_0_req_bits_isvec`|输入|`1`|
|`io_enq_0_req_ready`|输出|`1`|
|`io_enq_0_req_valid`|输入|`1`|
|`io_enq_1_req_bits_isvec`|输入|`1`|
|`io_enq_1_req_ready`|输出|`1`|
|`io_enq_1_req_valid`|输入|`1`|
|`io_enq_2_req_bits_isvec`|输入|`1`|
|`io_enq_2_req_ready`|输出|`1`|
|`io_enq_2_req_valid`|输入|`1`|
|`io_redirect_valid`|输入|`1`|
|`io_splitLoadReq_bits_is128bit`|输出|`1`|
|`io_splitLoadReq_bits_isFinalSplit`|输出|`1`|
|`io_splitLoadReq_bits_isvec`|输出|`1`|
|`io_splitLoadReq_bits_misalignNeedWakeUp`|输出|`1`|
|`io_splitLoadReq_bits_mmio`|输出|`1`|
|`io_splitLoadReq_bits_nc`|输出|`1`|
|`io_splitLoadReq_ready`|输入|`1`|
|`io_splitLoadReq_valid`|输出|`1`|
|`io_splitLoadResp_bits_mmio`|输入|`1`|
|`io_splitLoadResp_bits_nc`|输入|`1`|
|`io_splitLoadResp_bits_rep_info_cause_0`|输入|`1`|
|`io_splitLoadResp_bits_rep_info_cause_1`|输入|`1`|
|`io_splitLoadResp_bits_rep_info_cause_10`|输入|`1`|
|`io_splitLoadResp_bits_rep_info_cause_2`|输入|`1`|
|`io_splitLoadResp_bits_rep_info_cause_3`|输入|`1`|
|`io_splitLoadResp_bits_rep_info_cause_4`|输入|`1`|
|`io_splitLoadResp_bits_rep_info_cause_5`|输入|`1`|
|`io_splitLoadResp_bits_rep_info_cause_6`|输入|`1`|
|`io_splitLoadResp_bits_rep_info_cause_7`|输入|`1`|
|`io_splitLoadResp_bits_rep_info_cause_8`|输入|`1`|
|`io_splitLoadResp_bits_rep_info_cause_9`|输入|`1`|
|`io_splitLoadResp_bits_uop_exceptionVec_13`|输入|`1`|
|`io_splitLoadResp_bits_uop_exceptionVec_19`|输入|`1`|
|`io_splitLoadResp_bits_uop_exceptionVec_21`|输入|`1`|
|`io_splitLoadResp_bits_uop_exceptionVec_3`|输入|`1`|
|`io_splitLoadResp_bits_uop_exceptionVec_4`|输入|`1`|
|`io_splitLoadResp_bits_uop_exceptionVec_5`|输入|`1`|
|`io_splitLoadResp_valid`|输入|`1`|
|`io_vecWriteBack_bits_hasException`|输出|`1`|
|`io_vecWriteBack_valid`|输出|`1`|
|`io_writeBack_ready`|输入|`1`|
|`io_writeBack_valid`|输出|`1`|
|`reset`|输入|`1`|

</details>

## 核验状态

已静态核对本表全部端口与当前生成RTL声明，正式条件无历史算子、内部寄存器、二级以下端口、模板索引或省略写法。所有lane与关键合法值在 `../scalar_catalog.json` 中逐条展开。本次没有仿真或覆盖模型实现；独立review状态由总任务另行登记，作者不自行宣称全任务完成。

## 独立复查与统一采样门控

本文件的正式条件在 `MemBlock.clock` 上升沿更新前采样；`MemBlock.reset==0` 且当前观察实例的 `reset==0`，参与表达式的端口没有 X/Z 时才记录。多实例分别采集，当前 IO 事件不解释为未记录的历史过程。

[本模块独立复查记录](../module_review_common_execution.md)。当前有效/排除条目以正式 catalog 和最终汇总为准；复查记录中的数量保留各轮核验时点。
