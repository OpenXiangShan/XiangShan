# LoadUnit IO层面功能特性

版本：V2；日期：2026-11-29；本次静态核验工作树HEAD为 `15101253e2874df71a3e8590d930a901d778a4d4`，不将其冒充为RTL生成时提交。

## 职责与分析边界

接受标量、向量元素、队列重试和拆分读请求，进行地址翻译、Cache访问及store转发查询，发布数据、异常或重试原因。

- Scala主要来源：`src/main/scala/xiangshan/mem/pipeline/LoadUnit.scala:112`。
- Verilog准则：`build/rtl/LoadUnit.sv`；SHA-256：`b87c07e7f0bdb1d2cbaab23dd98b46246bef757f89b1f69e3f75e772b438d935`。
- 实际实例：`MemBlock.inner_LoadUnit_0`、`MemBlock.inner_LoadUnit_1`、`MemBlock.inner_LoadUnit_2`。
- 端口与父级接线：`../rtl_inventory.json`、`../rtl_bindings.json`。

## 条件与采样约定

采集时顶层`MemBlock.reset`与当前观察模块自身`reset`必须同时为0；本地条件中的`!reset`只表示本模块复位，顶层门控由最终采集路径补齐。未知值不计入覆盖。

所有正式条件仅组合本模块当前IO，在MemBlock时钟沿观察更新前端口，本地条件已显式写出`!reset`。`valid && ready`只在真实ready存在时表示接收，无ready通道只以valid表示出现。各行是独立场景，属于同一功能的一组属性可共享仓，但不同lane或合法编码均已展开成独立条目。数据正确、顺序正确和异常优先级属于预期检查，不作为条件命中门控。

转发响应等跨拍、无响应有效位的场景不使用历史状态或内部寄存器补充条件，也不将本拍请求配旧响应。不能由当前IO组合证明的原拆分已收紧为查询输入或有明确valid的后级报告。

## 按接口功能分组的特性与完整条件

### 入口、结果与属性分类

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|LDU-01|标量入口请求被接收|`!reset && (io_ldin_valid && io_ldin_ready)`|地址、扩展方式和写回应正确。|该入口也承载软件预取；下方独立操作编码条件区分类别，不把裸 fire 命名为普通 load。|
|LDU-02|接收软件预取|`!reset && (io_ldin_valid && io_ldin_ready && (io_ldin_bits_uop_fuOpType == 8 \|\| io_ldin_bits_uop_fuOpType == 9 \|\| io_ldin_bits_uop_fuOpType == 10))`|检查按操作类型路由。|取指/读/写预取分别建仓；取指预取输出独立见 LDU-16。|
|LDU-05_01_0_0_0|标量load入口背压|`!reset && (io_ldin_valid && !io_ldin_ready)`|仲裁应满足握手协议。|各为独立场景；不从竞争条件推导谁获胜。|
|LDU-12_01_0_0_0|向 LSQ 报告 MMIO、非缓存或已完整转发|`!reset && (io_lsq_ldin_valid && io_lsq_ldin_bits_mmio)`|按对应路径继续处理。|三类独立条件；不由当前翻译输入推导后级属性。|
|LDU-12_02_0_0_0|向 LSQ 报告 MMIO、非缓存或已完整转发|`!reset && (io_lsq_ldin_valid && io_lsq_ldin_bits_nc)`|按对应路径继续处理。|三类独立条件；不由当前翻译输入推导后级属性。|
|LDU-12_03_0_0_0|向 LSQ 报告 MMIO、非缓存或已完整转发|`!reset && (io_lsq_ldin_valid && io_lsq_ldin_bits_rep_info_full_fwd)`|按对应路径继续处理。|三类独立条件；不由当前翻译输入推导后级属性。|
|LDU-13_02_0_0_0|非缓存load返回数据入口被接收|`!reset && (io_lsq_nc_ldin_valid && io_lsq_nc_ldin_ready)`|返回数据、异常和身份正确。|仅nc_ldin入口握手；不声称是MMIO旧uncache入口或已完成新的Cache读。|
|LDU-14_01_0_0_0|标量load执行结果被接收|`!reset && (io_ldout_valid && io_ldout_ready)`|数据、符号扩展、异常和 ROB 身份正确。|两个独立场景；异常类别以 `io_ldout_bits_uop_exceptionVec_3`、`io_ldout_bits_uop_exceptionVec_4`、`io_ldout_bits_uop_exceptionVec_5`、`io_ldout_bits_uop_exceptionVec_13`、`io_ldout_bits_uop_exceptionVec_19`、`io_ldout_bits_uop_exceptionVec_21` 分类。|
|LDU-14_02_0_0_0|标量load执行结果受背压|`!reset && (io_ldout_valid && !io_ldout_ready)`|数据、符号扩展、异常和 ROB 身份正确。|实例1和2的ldout.ready在MemBlock接常量1，仅实例0可观察ready背压。|
|LDU-16_01_0_0_0|发布SMS预取训练|`!reset && (io_prefetch_train_valid)`|检查预取内容和路由。|四个独立接口事件；`io_prefetch_req_valid` 仅代表输入出现，没有 ready 不能称为接收。|
|LDU-16_02_0_0_0|发布L1预取训练|`!reset && (io_prefetch_train_l1_valid)`|检查预取内容和路由。|四个独立接口事件；`io_prefetch_req_valid` 仅代表输入出现，没有 ready 不能称为接收。|
|LDU-16_03_0_0_0|硬件预取输入出现|`!reset && (io_prefetch_req_valid)`|检查预取内容和路由。|四个独立接口事件；`io_prefetch_req_valid` 仅代表输入出现，没有 ready 不能称为接收。|
|LDU-16_04_0_0_0|发布取指预取请求|`!reset && (io_ifetchPrefetch_valid)`|检查预取内容和路由。|四个独立接口事件；`io_prefetch_req_valid` 仅代表输入出现，没有 ready 不能称为接收。|
|LDU_OP_000|字节有符号读请求接收|`!reset && (io_ldin_valid && io_ldin_ready && io_ldin_bits_uop_fuOpType == 9'd0)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|编码：src/main/scala/xiangshan/package.scala:531–575；向量和预取专题在最终树单独归类。|
|LDU_OP_001|半字有符号读请求接收|`!reset && (io_ldin_valid && io_ldin_ready && io_ldin_bits_uop_fuOpType == 9'd1)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|编码：src/main/scala/xiangshan/package.scala:531–575；向量和预取专题在最终树单独归类。|
|LDU_OP_002|字有符号读请求接收|`!reset && (io_ldin_valid && io_ldin_ready && io_ldin_bits_uop_fuOpType == 9'd2)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|编码：src/main/scala/xiangshan/package.scala:531–575；向量和预取专题在最终树单独归类。|
|LDU_OP_003|双字读请求接收|`!reset && (io_ldin_valid && io_ldin_ready && io_ldin_bits_uop_fuOpType == 9'd3)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|编码：src/main/scala/xiangshan/package.scala:531–575；向量和预取专题在最终树单独归类。|
|LDU_OP_004|字节无符号读请求接收|`!reset && (io_ldin_valid && io_ldin_ready && io_ldin_bits_uop_fuOpType == 9'd4)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|编码：src/main/scala/xiangshan/package.scala:531–575；向量和预取专题在最终树单独归类。|
|LDU_OP_005|半字无符号读请求接收|`!reset && (io_ldin_valid && io_ldin_ready && io_ldin_bits_uop_fuOpType == 9'd5)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|编码：src/main/scala/xiangshan/package.scala:531–575；向量和预取专题在最终树单独归类。|
|LDU_OP_006|字无符号读请求接收|`!reset && (io_ldin_valid && io_ldin_ready && io_ldin_bits_uop_fuOpType == 9'd6)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|编码：src/main/scala/xiangshan/package.scala:531–575；向量和预取专题在最终树单独归类。|
|LDU_OP_008|取指软件预取请求接收|`!reset && (io_ldin_valid && io_ldin_ready && io_ldin_bits_uop_fuOpType == 9'd8)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|编码：src/main/scala/xiangshan/package.scala:531–575；向量和预取专题在最终树单独归类。|
|LDU_OP_009|读软件预取请求接收|`!reset && (io_ldin_valid && io_ldin_ready && io_ldin_bits_uop_fuOpType == 9'd9)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|编码：src/main/scala/xiangshan/package.scala:531–575；向量和预取专题在最终树单独归类。|
|LDU_OP_010|写软件预取请求接收|`!reset && (io_ldin_valid && io_ldin_ready && io_ldin_bits_uop_fuOpType == 9'd10)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|编码：src/main/scala/xiangshan/package.scala:531–575；向量和预取专题在最终树单独归类。|
|LDU_OP_016|HLV.B请求接收|`!reset && (io_ldin_valid && io_ldin_ready && io_ldin_bits_uop_fuOpType == 9'd16)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|编码：src/main/scala/xiangshan/package.scala:531–575；向量和预取专题在最终树单独归类。|
|LDU_OP_017|HLV.H请求接收|`!reset && (io_ldin_valid && io_ldin_ready && io_ldin_bits_uop_fuOpType == 9'd17)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|编码：src/main/scala/xiangshan/package.scala:531–575；向量和预取专题在最终树单独归类。|
|LDU_OP_018|HLV.W请求接收|`!reset && (io_ldin_valid && io_ldin_ready && io_ldin_bits_uop_fuOpType == 9'd18)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|编码：src/main/scala/xiangshan/package.scala:531–575；向量和预取专题在最终树单独归类。|
|LDU_OP_019|HLV.D请求接收|`!reset && (io_ldin_valid && io_ldin_ready && io_ldin_bits_uop_fuOpType == 9'd19)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|编码：src/main/scala/xiangshan/package.scala:531–575；向量和预取专题在最终树单独归类。|
|LDU_OP_020|HLV.BU请求接收|`!reset && (io_ldin_valid && io_ldin_ready && io_ldin_bits_uop_fuOpType == 9'd20)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|编码：src/main/scala/xiangshan/package.scala:531–575；向量和预取专题在最终树单独归类。|
|LDU_OP_021|HLV.HU请求接收|`!reset && (io_ldin_valid && io_ldin_ready && io_ldin_bits_uop_fuOpType == 9'd21)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|编码：src/main/scala/xiangshan/package.scala:531–575；向量和预取专题在最终树单独归类。|
|LDU_OP_022|HLV.WU请求接收|`!reset && (io_ldin_valid && io_ldin_ready && io_ldin_bits_uop_fuOpType == 9'd22)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|编码：src/main/scala/xiangshan/package.scala:531–575；向量和预取专题在最终树单独归类。|
|LDU_OP_029|HLVX.HU请求接收|`!reset && (io_ldin_valid && io_ldin_ready && io_ldin_bits_uop_fuOpType == 9'd29)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|编码：src/main/scala/xiangshan/package.scala:531–575；向量和预取专题在最终树单独归类。|
|LDU_OP_030|HLVX.WU请求接收|`!reset && (io_ldin_valid && io_ldin_ready && io_ldin_bits_uop_fuOpType == 9'd30)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|编码：src/main/scala/xiangshan/package.scala:531–575；向量和预取专题在最终树单独归类。|
|CLASS_LoadUnit_io_lsq_ldin_isvec_0|向LSQ发布load报告：标量访问|`!reset && (io_lsq_ldin_valid && io_lsq_ldin_bits_isvec == 0)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本地IO属性分类；向量/预取的完整功能树在独立专题，公共通路只记录实际端口。|
|CLASS_LoadUnit_io_lsq_ldin_isvec_1|向LSQ发布load报告：向量访问|`!reset && (io_lsq_ldin_valid && io_lsq_ldin_bits_isvec == 1)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本地IO属性分类；向量/预取的完整功能树在独立专题，公共通路只记录实际端口。|
|CLASS_LoadUnit_io_lsq_ldin_is128bit_0|向LSQ发布load报告：非128位访问|`!reset && (io_lsq_ldin_valid && io_lsq_ldin_bits_is128bit == 0)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本地IO属性分类；向量/预取的完整功能树在独立专题，公共通路只记录实际端口。|
|CLASS_LoadUnit_io_lsq_ldin_is128bit_1|向LSQ发布load报告：128位访问|`!reset && (io_lsq_ldin_valid && io_lsq_ldin_bits_is128bit == 1)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本地IO属性分类；向量/预取的完整功能树在独立专题，公共通路只记录实际端口。|
|CLASS_LoadUnit_io_lsq_ldin_mmio_0|向LSQ发布load报告：未标为MMIO|`!reset && (io_lsq_ldin_valid && io_lsq_ldin_bits_mmio == 0)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本地IO属性分类；向量/预取的完整功能树在独立专题，公共通路只记录实际端口。|
|CLASS_LoadUnit_io_lsq_ldin_mmio_1|向LSQ发布load报告：标为MMIO|`!reset && (io_lsq_ldin_valid && io_lsq_ldin_bits_mmio == 1)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本地IO属性分类；向量/预取的完整功能树在独立专题，公共通路只记录实际端口。|
|CLASS_LoadUnit_io_lsq_ldin_nc_0|向LSQ发布load报告：未标为非缓存|`!reset && (io_lsq_ldin_valid && io_lsq_ldin_bits_nc == 0)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本地IO属性分类；向量/预取的完整功能树在独立专题，公共通路只记录实际端口。|
|CLASS_LoadUnit_io_lsq_ldin_nc_1|向LSQ发布load报告：标为非缓存|`!reset && (io_lsq_ldin_valid && io_lsq_ldin_bits_nc == 1)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本地IO属性分类；向量/预取的完整功能树在独立专题，公共通路只记录实际端口。|
|CLASS_LoadUnit_io_lsq_ldin_full_fwd_0|向LSQ发布load报告：未完整转发|`!reset && (io_lsq_ldin_valid && io_lsq_ldin_bits_rep_info_full_fwd == 0)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本地IO属性分类；向量/预取的完整功能树在独立专题，公共通路只记录实际端口。|
|CLASS_LoadUnit_io_lsq_ldin_full_fwd_1|向LSQ发布load报告：数据完整转发|`!reset && (io_lsq_ldin_valid && io_lsq_ldin_bits_rep_info_full_fwd == 1)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本地IO属性分类；向量/预取的完整功能树在独立专题，公共通路只记录实际端口。|

### 向量交接（本地接口）

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|LDU-03_01_0_0_0|向量load元素入口被接收|`!reset && (io_vecldin_valid && io_vecldin_ready)`|反馈与原入口身份匹配。|LoadUnit_2的vecldin.valid在MemBlock接为0，只有实例0和1是正向采集点。|
|LDU-05_03_0_0_0|标量与向量load请求同拍出现|`!reset && (io_ldin_valid && io_vecldin_valid)`|仲裁应满足握手协议。|各为独立场景；不从竞争条件推导谁获胜。|
|LDU-15_01_0_0_0|向量load元素反馈发布|`!reset && (io_vecldout_valid)`|合并与拆分路径正确接收。|两个独立事件；向量异常按 `io_vecldout_bits_hasException` 分仓。|

### 跨界拆分与出队协调

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|LDU-03_02_0_0_0|拆分load子请求被接收|`!reset && (io_misalign_ldin_valid && io_misalign_ldin_ready)`|反馈与原入口身份匹配。|MemBlock只将LoadMisalignBuffer子请求接入LoadUnit_1；实例0和2的该valid接0。|
|LDU-15_02_0_0_0|跨界load请求被缓冲接收|`!reset && (io_misalign_enq_req_valid && io_misalign_enq_req_ready)`|合并与拆分路径正确接收。|移交跨界缓冲的请求握手；与本拍vecldout不是同一事件，不使用vecldout异常位解释它。|

### 重放与提示

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|LDU-04|接收队列重放|`!reset && (io_replay_valid && io_replay_ready)`|重放不重复提交同一结果。|按 `io_replay_bits_isvec`、`io_replay_bits_forward_tlDchannel` 分类。|
|LDU-05_02_0_0_0|标量load与队列重放请求同拍出现|`!reset && (io_ldin_valid && io_replay_valid)`|仲裁应满足握手协议。|各为独立场景；不从竞争条件推导谁获胜。|
|LDU-11_01_0_0_0|向LSQ报告重放：地址依赖尚未明确|`!reset && (io_lsq_ldin_valid && io_lsq_ldin_bits_rep_info_cause_0)`|报告后是否正确重试由独立检查负责；原因位是接口报告，不能再把它当作内部根因全量统计。|k=0..10 各一仓：0地址依赖尚未明确、1翻译缺失、2store转发数据未就绪、3Cache需重试、4Cache缺失、5路预测失败、6bank冲突、7读读检查队列不能接收、8读写检查队列不能接收、9检测到store/load冲突、10跨界缓冲不能接收。|
|LDU-11_01_0_1_0|向LSQ报告重放：翻译缺失|`!reset && (io_lsq_ldin_valid && io_lsq_ldin_bits_rep_info_cause_1)`|报告后是否正确重试由独立检查负责；原因位是接口报告，不能再把它当作内部根因全量统计。|k=0..10 各一仓：0地址依赖尚未明确、1翻译缺失、2store转发数据未就绪、3Cache需重试、4Cache缺失、5路预测失败、6bank冲突、7读读检查队列不能接收、8读写检查队列不能接收、9检测到store/load冲突、10跨界缓冲不能接收。|
|LDU-11_01_0_2_0|向LSQ报告重放：store转发数据未就绪|`!reset && (io_lsq_ldin_valid && io_lsq_ldin_bits_rep_info_cause_2)`|报告后是否正确重试由独立检查负责；原因位是接口报告，不能再把它当作内部根因全量统计。|k=0..10 各一仓：0地址依赖尚未明确、1翻译缺失、2store转发数据未就绪、3Cache需重试、4Cache缺失、5路预测失败、6bank冲突、7读读检查队列不能接收、8读写检查队列不能接收、9检测到store/load冲突、10跨界缓冲不能接收。|
|LDU-11_01_0_3_0|向LSQ报告重放：Cache需重试|`!reset && (io_lsq_ldin_valid && io_lsq_ldin_bits_rep_info_cause_3)`|报告后是否正确重试由独立检查负责；原因位是接口报告，不能再把它当作内部根因全量统计。|k=0..10 各一仓：0地址依赖尚未明确、1翻译缺失、2store转发数据未就绪、3Cache需重试、4Cache缺失、5路预测失败、6bank冲突、7读读检查队列不能接收、8读写检查队列不能接收、9检测到store/load冲突、10跨界缓冲不能接收。|
|LDU-11_01_0_4_0|向LSQ报告重放：Cache缺失|`!reset && (io_lsq_ldin_valid && io_lsq_ldin_bits_rep_info_cause_4)`|报告后是否正确重试由独立检查负责；原因位是接口报告，不能再把它当作内部根因全量统计。|k=0..10 各一仓：0地址依赖尚未明确、1翻译缺失、2store转发数据未就绪、3Cache需重试、4Cache缺失、5路预测失败、6bank冲突、7读读检查队列不能接收、8读写检查队列不能接收、9检测到store/load冲突、10跨界缓冲不能接收。|
|LDU-11_01_0_6_0|向LSQ报告重放：bank冲突|`!reset && (io_lsq_ldin_valid && io_lsq_ldin_bits_rep_info_cause_6)`|报告后是否正确重试由独立检查负责；原因位是接口报告，不能再把它当作内部根因全量统计。|k=0..10 各一仓：0地址依赖尚未明确、1翻译缺失、2store转发数据未就绪、3Cache需重试、4Cache缺失、5路预测失败、6bank冲突、7读读检查队列不能接收、8读写检查队列不能接收、9检测到store/load冲突、10跨界缓冲不能接收。|
|LDU-11_01_0_7_0|向LSQ报告重放：读读检查队列不能接收|`!reset && (io_lsq_ldin_valid && io_lsq_ldin_bits_rep_info_cause_7)`|报告后是否正确重试由独立检查负责；原因位是接口报告，不能再把它当作内部根因全量统计。|k=0..10 各一仓：0地址依赖尚未明确、1翻译缺失、2store转发数据未就绪、3Cache需重试、4Cache缺失、5路预测失败、6bank冲突、7读读检查队列不能接收、8读写检查队列不能接收、9检测到store/load冲突、10跨界缓冲不能接收。|
|LDU-11_01_0_8_0|向LSQ报告重放：读写检查队列不能接收|`!reset && (io_lsq_ldin_valid && io_lsq_ldin_bits_rep_info_cause_8)`|报告后是否正确重试由独立检查负责；原因位是接口报告，不能再把它当作内部根因全量统计。|k=0..10 各一仓：0地址依赖尚未明确、1翻译缺失、2store转发数据未就绪、3Cache需重试、4Cache缺失、5路预测失败、6bank冲突、7读读检查队列不能接收、8读写检查队列不能接收、9检测到store/load冲突、10跨界缓冲不能接收。|
|LDU-11_01_0_9_0|向LSQ报告重放：store/load冲突|`!reset && (io_lsq_ldin_valid && io_lsq_ldin_bits_rep_info_cause_9)`|报告后是否正确重试由独立检查负责；原因位是接口报告，不能再把它当作内部根因全量统计。|k=0..10 各一仓：0地址依赖尚未明确、1翻译缺失、2store转发数据未就绪、3Cache需重试、4Cache缺失、5路预测失败、6bank冲突、7读读检查队列不能接收、8读写检查队列不能接收、9检测到store/load冲突、10跨界缓冲不能接收。|
|LDU-11_01_0_10_0|向LSQ报告重放：跨界缓冲不能接收|`!reset && (io_lsq_ldin_valid && io_lsq_ldin_bits_rep_info_cause_10)`|报告后是否正确重试由独立检查负责；原因位是接口报告，不能再把它当作内部根因全量统计。|k=0..10 各一仓：0地址依赖尚未明确、1翻译缺失、2store转发数据未就绪、3Cache需重试、4Cache缺失、5路预测失败、6bank冲突、7读读检查队列不能接收、8读写检查队列不能接收、9检测到store/load冲突、10跨界缓冲不能接收。|
|LDU-18_01_0_0_0|快速重试输入出现|`!reset && (io_fast_rep_in_valid)`|匹配 ROB/调度身份后再检查转送。|当前这两个路径无 ready，按 valid 各自采集；不得编造 fire。|
|LDU-18_02_0_0_0|快速重试输出出现|`!reset && (io_fast_rep_out_valid)`|匹配 ROB/调度身份后再检查转送。|当前这两个路径无 ready，按 valid 各自采集；不得编造 fire。|
|CLASS_LoadUnit_io_replay_isvec_0|接收队列重放：标量访问|`!reset && (io_replay_valid && io_replay_ready && io_replay_bits_isvec == 0)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本地IO属性分类；向量/预取的完整功能树在独立专题，公共通路只记录实际端口。|
|CLASS_LoadUnit_io_replay_isvec_1|接收队列重放：向量访问|`!reset && (io_replay_valid && io_replay_ready && io_replay_bits_isvec == 1)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本地IO属性分类；向量/预取的完整功能树在独立专题，公共通路只记录实际端口。|
|CLASS_LoadUnit_io_replay_is128bit_0|接收队列重放：非128位访问|`!reset && (io_replay_valid && io_replay_ready && io_replay_bits_is128bit == 0)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本地IO属性分类；向量/预取的完整功能树在独立专题，公共通路只记录实际端口。|
|CLASS_LoadUnit_io_replay_is128bit_1|接收队列重放：128位访问|`!reset && (io_replay_valid && io_replay_ready && io_replay_bits_is128bit == 1)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本地IO属性分类；向量/预取的完整功能树在独立专题，公共通路只记录实际端口。|

### 翻译与权限

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|LDU-06|发出 load 翻译请求|`!reset && (io_tlb_req_valid)`|翻译及无需翻译路径属性正确。|以 `io_tlb_req_bits_isPrefetch`、`io_tlb_req_bits_no_translate`、`io_tlb_req_bits_frm_mabuf`、`io_tlb_req_bits_hyperinst` 分类。|
|LDU-07_01_0_0_0|翻译返回 miss 或 load 故障|`!reset && (io_tlb_resp_valid && io_tlb_resp_bits_miss)`|结果异常或重试应匹配。|四类各一仓，输入故障使用 resp.valid。|
|LDU-07_02_0_0_0|翻译返回 miss 或 load 故障|`!reset && (io_tlb_resp_valid && (io_tlb_resp_bits_excp_0_gpf_ld \|\| io_tlb_resp_bits_excp_0_pf_ld \|\| io_tlb_resp_bits_excp_0_af_ld))`|结果异常或重试应匹配。|四类各一仓，输入故障使用 resp.valid。|

### Cache与外部总线

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|LDU-08|DCache 接收读或预取请求|`!reset && (io_dcache_req_valid && io_dcache_req_ready)`|Cache 地址和请求属性应正确。|按 `io_dcache_req_bits_cmd` 分类：读=0、读预取=2、写预取=3；同时记录 `io_dcache_is128Req`。|
|LDU-09|DCache 请求受背压|`!reset && (io_dcache_req_valid && !io_dcache_req_ready)`|请求重新推进时不能漏处理。|请求存在即可命中，不要求最终完成。|

### 依赖、顺序与转发查询

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|LDU-10_01_0_0_0|向SQ发起store转发查询|`!reset && (io_lsq_forward_valid)`|按有效字节检查数据选择。|只统计本拍查询。响应没有独立 valid且晚一拍，不把当前查询与旧 mask/invalid 拼接；响应关系只作独立协议检查。|
|LDU-10_02_0_0_0|向Sbuffer发起store转发查询|`!reset && (io_sbuffer_valid)`|按有效字节检查数据选择。|只统计本拍查询。响应没有独立 valid且晚一拍，不把当前查询与旧 mask/invalid 拼接；响应关系只作独立协议检查。|
|LDU-10_03_0_0_0|向UncacheBuffer发起store转发查询|`!reset && (io_ubuffer_valid)`|按有效字节检查数据选择。|只统计本拍查询。响应没有独立 valid且晚一拍，不把当前查询与旧 mask/invalid 拼接；响应关系只作独立协议检查。|
|LDU-17_01_0_0_0|store-load冲突检查查询被接收|`!reset && (io_lsq_stld_nuke_query_req_valid && io_lsq_stld_nuke_query_req_ready)`|冲突处理对应原查询。|三个独立场景。|
|LDU-17_02_0_0_0|load-load冲突检查查询被接收|`!reset && (io_lsq_ldld_nuke_query_req_valid && io_lsq_ldld_nuke_query_req_ready)`|冲突处理对应原查询。|三个独立场景。|
|LDU-17_03_0_0_0|load-load检查返回重新取指令标志|`!reset && (io_lsq_ldld_nuke_query_resp_valid && io_lsq_ldld_nuke_query_resp_bits_rep_frm_fetch)`|冲突处理对应原查询。|三个独立场景。|
|LDU-20|MSHR转发查询返回匹配结果|`!reset && (io_forward_mshr_forward_result_valid)`|转发数据与对应 miss 请求一致。|forward_result_valid只确认此前请求有效、MSHR在途且块地址匹配；数据所在beat是否到齐由forward_mshr另行报告，不能单独称数据可用。|

### 非缓存与缓存维护

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|

### 异常、重定向与取消

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|LDU-19_01_0_0_0|load第二级取消输出有效|`!reset && (io_ldCancel_ld2Cancel)`|被取消依赖者、回滚边界由检查器核对。|两个独立输出事件。|
|LDU-19_02_0_0_0|load回滚输出有效|`!reset && (io_rollback_valid)`|被取消依赖者、回滚边界由检查器核对。|两个独立输出事件。|
|LOADUNIT_EXC_3|有效结果报告断点|`!reset && (io_ldout_valid && io_ldout_ready && io_ldout_bits_uop_exceptionVec_3)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|异常位定义：src/main/scala/xiangshan/package.scala:825–848；类型名见文内异常表。|
|LOADUNIT_EXC_4|有效结果报告load地址未对齐|`!reset && (io_ldout_valid && io_ldout_ready && io_ldout_bits_uop_exceptionVec_4)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|异常位定义：src/main/scala/xiangshan/package.scala:825–848；类型名见文内异常表。|
|LOADUNIT_EXC_5|有效结果报告load访问故障|`!reset && (io_ldout_valid && io_ldout_ready && io_ldout_bits_uop_exceptionVec_5)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|异常位定义：src/main/scala/xiangshan/package.scala:825–848；类型名见文内异常表。|
|LOADUNIT_EXC_13|有效结果报告load页故障|`!reset && (io_ldout_valid && io_ldout_ready && io_ldout_bits_uop_exceptionVec_13)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|异常位定义：src/main/scala/xiangshan/package.scala:825–848；类型名见文内异常表。|
|LOADUNIT_EXC_19|有效结果报告硬件错误|`!reset && (io_ldout_valid && io_ldout_ready && io_ldout_bits_uop_exceptionVec_19)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|异常位定义：src/main/scala/xiangshan/package.scala:825–848；类型名见文内异常表。|
|LOADUNIT_EXC_21|有效结果报告load客户机页故障|`!reset && (io_ldout_valid && io_ldout_ready && io_ldout_bits_uop_exceptionVec_21)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|异常位定义：src/main/scala/xiangshan/package.scala:825–848；类型名见文内异常表。|

## 独立复查补充分仓

以下条目补齐正文提及但此前未独立表达的类别。每个条件均只使用当前IO，不以覆盖命中代替正确性检查。

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|IOFAULT_LoadUnit_ld_pf|翻译有效响应报告ld页故障|`!reset && (io_tlb_resp_valid && io_tlb_resp_bits_excp_0_pf_ld)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|仅统计当前有效翻译响应字段；最终指令异常归属与优先级由独立检查确认。|
|IOFAULT_LoadUnit_ld_gpf|翻译有效响应报告ld客户机页故障|`!reset && (io_tlb_resp_valid && io_tlb_resp_bits_excp_0_gpf_ld)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|仅统计当前有效翻译响应字段；最终指令异常归属与优先级由独立检查确认。|
|IOFAULT_LoadUnit_ld_af|翻译有效响应报告ld访问故障|`!reset && (io_tlb_resp_valid && io_tlb_resp_bits_excp_0_af_ld)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|仅统计当前有效翻译响应字段；最终指令异常归属与优先级由独立检查确认。|
|VECEXC_LoadUnit_io_vecldout_0|io_vecldout反馈：不报告异常|`!reset && (io_vecldout_valid && io_vecldout_bits_hasException == 1'b0)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|该反馈为Valid-only，按各自valid统计，不编造ready。|
|VECEXC_LoadUnit_io_vecldout_1|io_vecldout反馈：报告异常|`!reset && (io_vecldout_valid && io_vecldout_bits_hasException == 1'b1)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|该反馈为Valid-only，按各自valid统计，不编造ready。|
|ERR_LoadUnit_denied|MSHR匹配查询结果报告总线拒绝|`!reset && (io_forward_mshr_forward_result_valid && io_forward_mshr_denied)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|只记录本拍输入错误位；是否转换为架构异常还需错误使能和请求类型检查。|
|ERR_LoadUnit_corrupt|MSHR匹配查询结果报告数据损坏|`!reset && (io_forward_mshr_forward_result_valid && io_forward_mshr_corrupt)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|只记录本拍输入错误位；是否转换为架构异常还需错误使能和请求类型检查。|
|LDU_CACHE_CMD_0|DCache接收普通读请求|`!reset && (io_dcache_req_valid && io_dcache_req_ready && io_dcache_req_bits_cmd == 5'd0)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|分类只表示当前Cache命令，不证明命中或已经完成。|
|LDU_CACHE_CMD_2|DCache接收读预取请求|`!reset && (io_dcache_req_valid && io_dcache_req_ready && io_dcache_req_bits_cmd == 5'd2)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|分类只表示当前Cache命令，不证明命中或已经完成。|
|LDU_CACHE_CMD_3|DCache接收写预取请求|`!reset && (io_dcache_req_valid && io_dcache_req_ready && io_dcache_req_bits_cmd == 5'd3)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|分类只表示当前Cache命令，不证明命中或已经完成。|

## 实例适用范围

向量load入口及标量/向量并发仅实例0、1；拆分load子请求仅实例1；ldout背压仅实例0；三个实例旧uncache入口valid均接0，已排除。其余正式条目的精确适用实例见JSON的instances字段。

## 转发数据可用性补充

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|LDU_MSHR_DATA_READY|匹配MSHR已备好所需beat数据|`!reset && io_forward_mshr_forward_result_valid && io_forward_mshr_forward_mshr`|转发数据与对应 miss 请求一致。|匹配结果有效且所需beat已到；只确认本次转发输入可供使用，不声称LoadUnit必然选择该来源。|

## 独立复查排除的目标

这些旧编号仅保留作排除记录，不计入正向覆盖分母。

|编号|原目标|排除原因|
|---|---|---|
|LDU-11_01_0_5_0|向LSQ报告重放：路预测失败（排除）|`!reset && (io_lsq_ldin_valid && io_lsq_ldin_bits_rep_info_cause_5)`|报告后是否正确重试由独立检查负责；原因位是接口报告，不能再把它当作内部根因全量统计。|当前生成LoadUnit.sv:1891–1908的重放优先编码没有cause5分支，结果位5恒0；Scala路预测失败字段在当前生成配置被折叠，不能仅凭端口仍存在就建立正向目标。；排除原因：当前生成LoadUnit.sv:1891–1908的重放优先编码没有cause5分支，结果位5恒0；Scala路预测失败字段在当前生成配置被折叠，不能仅凭端口仍存在就建立正向目标。|
|LDU-13_01_0_0_0|接收 MMIO 或非缓存返回的重新执行请求（排除）|`!reset && (io_lsq_uncache_valid && io_lsq_uncache_ready)`|返回数据、异常和身份正确。|当前MemBlock内三个LoadUnit的io_lsq_uncache_valid均接1'h0；MMIO旧入口不构成本配置正向目标。非缓存返回使用独立nc_ldin入口，不混为此目标。；排除原因：当前MemBlock内三个LoadUnit的io_lsq_uncache_valid均接1'h0；MMIO旧入口不构成本配置正向目标。非缓存返回使用独立nc_ldin入口，不混为此目标。|

## 合法性、裁剪与排除项

DCache响应没有resp_valid，不用当前请求门控旧miss或bank-conflict。正式分类使用有效的io_lsq_ldin_bits_rep_info_cause报告。转发响应mask/invalid晚于query且无独立valid，只保留查询输入及有效full_fwd报告。fast_rep输入/输出、vecldout没有ready。

## 编码证据与端口核对

操作编码：`src/main/scala/xiangshan/package.scala:531–644`；Cache命令编码：`src/main/scala/xiangshan/cache/CacheConstants.scala:27–57`；重放原因：`src/main/scala/xiangshan/mem/lsqueue/LoadQueueReplay.scala:37–77`；异常编码：`src/main/scala/xiangshan/package.scala:825–848`。

异常位对应：3=断点，4=load地址未对齐，5=load访问故障，6=store地址未对齐，7=store访问故障，13=load页故障，15=store页故障，19=硬件错误，21=load客户机页故障，23=store客户机页故障。分类只使用该模块实际存在的位。CBO下游命令CLEAN=0、FLUSH=1、INVAL=2，依据StoreQueue.scala:844取fuOpType低两位。

<details><summary>正式条件引用的真实端口、方向和位宽</summary>

|端口|方向（相对本模块）|位宽|
|---|---|---|
|`io_dcache_req_bits_cmd`|输出|`[4:0]`|
|`io_dcache_req_ready`|输入|`1`|
|`io_dcache_req_valid`|输出|`1`|
|`io_fast_rep_in_valid`|输入|`1`|
|`io_fast_rep_out_valid`|输出|`1`|
|`io_forward_mshr_corrupt`|输入|`1`|
|`io_forward_mshr_denied`|输入|`1`|
|`io_forward_mshr_forward_mshr`|输入|`1`|
|`io_forward_mshr_forward_result_valid`|输入|`1`|
|`io_ifetchPrefetch_valid`|输出|`1`|
|`io_ldCancel_ld2Cancel`|输出|`1`|
|`io_ldin_bits_uop_fuOpType`|输入|`[8:0]`|
|`io_ldin_ready`|输出|`1`|
|`io_ldin_valid`|输入|`1`|
|`io_ldout_bits_uop_exceptionVec_13`|输出|`1`|
|`io_ldout_bits_uop_exceptionVec_19`|输出|`1`|
|`io_ldout_bits_uop_exceptionVec_21`|输出|`1`|
|`io_ldout_bits_uop_exceptionVec_3`|输出|`1`|
|`io_ldout_bits_uop_exceptionVec_4`|输出|`1`|
|`io_ldout_bits_uop_exceptionVec_5`|输出|`1`|
|`io_ldout_ready`|输入|`1`|
|`io_ldout_valid`|输出|`1`|
|`io_lsq_forward_valid`|输出|`1`|
|`io_lsq_ldin_bits_is128bit`|输出|`1`|
|`io_lsq_ldin_bits_isvec`|输出|`1`|
|`io_lsq_ldin_bits_mmio`|输出|`1`|
|`io_lsq_ldin_bits_nc`|输出|`1`|
|`io_lsq_ldin_bits_rep_info_cause_0`|输出|`1`|
|`io_lsq_ldin_bits_rep_info_cause_1`|输出|`1`|
|`io_lsq_ldin_bits_rep_info_cause_10`|输出|`1`|
|`io_lsq_ldin_bits_rep_info_cause_2`|输出|`1`|
|`io_lsq_ldin_bits_rep_info_cause_3`|输出|`1`|
|`io_lsq_ldin_bits_rep_info_cause_4`|输出|`1`|
|`io_lsq_ldin_bits_rep_info_cause_6`|输出|`1`|
|`io_lsq_ldin_bits_rep_info_cause_7`|输出|`1`|
|`io_lsq_ldin_bits_rep_info_cause_8`|输出|`1`|
|`io_lsq_ldin_bits_rep_info_cause_9`|输出|`1`|
|`io_lsq_ldin_bits_rep_info_full_fwd`|输出|`1`|
|`io_lsq_ldin_valid`|输出|`1`|
|`io_lsq_ldld_nuke_query_req_ready`|输入|`1`|
|`io_lsq_ldld_nuke_query_req_valid`|输出|`1`|
|`io_lsq_ldld_nuke_query_resp_bits_rep_frm_fetch`|输入|`1`|
|`io_lsq_ldld_nuke_query_resp_valid`|输入|`1`|
|`io_lsq_nc_ldin_ready`|输出|`1`|
|`io_lsq_nc_ldin_valid`|输入|`1`|
|`io_lsq_stld_nuke_query_req_ready`|输入|`1`|
|`io_lsq_stld_nuke_query_req_valid`|输出|`1`|
|`io_misalign_enq_req_ready`|输入|`1`|
|`io_misalign_enq_req_valid`|输出|`1`|
|`io_misalign_ldin_ready`|输出|`1`|
|`io_misalign_ldin_valid`|输入|`1`|
|`io_prefetch_req_valid`|输入|`1`|
|`io_prefetch_train_l1_valid`|输出|`1`|
|`io_prefetch_train_valid`|输出|`1`|
|`io_replay_bits_is128bit`|输入|`1`|
|`io_replay_bits_isvec`|输入|`1`|
|`io_replay_ready`|输出|`1`|
|`io_replay_valid`|输入|`1`|
|`io_rollback_valid`|输出|`1`|
|`io_sbuffer_valid`|输出|`1`|
|`io_tlb_req_valid`|输出|`1`|
|`io_tlb_resp_bits_excp_0_af_ld`|输入|`1`|
|`io_tlb_resp_bits_excp_0_gpf_ld`|输入|`1`|
|`io_tlb_resp_bits_excp_0_pf_ld`|输入|`1`|
|`io_tlb_resp_bits_miss`|输入|`1`|
|`io_tlb_resp_valid`|输入|`1`|
|`io_ubuffer_valid`|输出|`1`|
|`io_vecldin_ready`|输出|`1`|
|`io_vecldin_valid`|输入|`1`|
|`io_vecldout_bits_hasException`|输出|`1`|
|`io_vecldout_valid`|输出|`1`|
|`reset`|输入|`1`|

</details>

## 核验状态

已静态核对本表全部端口与当前生成RTL声明，正式条件无历史算子、内部寄存器、二级以下端口、模板索引或省略写法。所有lane与关键合法值在 `../scalar_catalog.json` 中逐条展开。本次没有仿真或覆盖模型实现；独立review状态由总任务另行登记，作者不自行宣称全任务完成。

## 独立复查与统一采样门控

本文件的正式条件在 `MemBlock.clock` 上升沿更新前采样；`MemBlock.reset==0` 且当前观察实例的 `reset==0`，参与表达式的端口没有 X/Z 时才记录。多实例分别采集，当前 IO 事件不解释为未记录的历史过程。

[本模块独立复查记录](../module_review_common_execution.md)。当前有效/排除条目以正式 catalog 和最终汇总为准；复查记录中的数量保留各轮核验时点。
