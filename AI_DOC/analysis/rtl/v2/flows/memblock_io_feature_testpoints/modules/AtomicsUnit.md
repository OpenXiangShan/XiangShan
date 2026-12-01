# AtomicsUnit IO层面功能特性

版本：V2；日期：2026-11-29；本次静态核验工作树HEAD为 `15101253e2874df71a3e8590d930a901d778a4d4`，不将其冒充为RTL生成时提交。

## 职责与分析边界

汇集LR/SC、AMO和比较交换的地址及数据，协调旧store排空和地址权限，再发出原子Cache请求、返回结果或异常。

- Scala主要来源：`src/main/scala/xiangshan/mem/pipeline/AtomicsUnit.scala:37`。
- Verilog准则：`build/rtl/AtomicsUnit.sv`；SHA-256：`9e54c69c4c777affdbb0e3099f0f38b545cb5ec67658e2025495a7fc81c8c07f`。
- 实际实例：`MemBlock.inner_atomicsUnit`。
- 端口与父级接线：`../rtl_inventory.json`、`../rtl_bindings.json`。

## 条件与采样约定

采集时顶层`MemBlock.reset`与当前观察模块自身`reset`必须同时为0；本地条件中的`!reset`只表示本模块复位，顶层门控由最终采集路径补齐。未知值不计入覆盖。

所有正式条件仅组合本模块当前IO，在MemBlock时钟沿观察更新前端口，本地条件已显式写出`!reset`。`valid && ready`只在真实ready存在时表示接收，无ready通道只以valid表示出现。各行是独立场景，属于同一功能的一组属性可共享仓，但不同lane或合法编码均已展开成独立条目。数据正确、顺序正确和异常优先级属于预期检查，不作为条件命中门控。

转发响应等跨拍、无响应有效位的场景不使用历史状态或内部寄存器补充条件，也不将本拍请求配旧响应。不能由当前IO组合证明的原拆分已收紧为查询输入或有明确valid的后级报告。

## 按接口功能分组的特性与完整条件

### 入口、结果与属性分类

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|AMO-01|原子地址微操作被接收|`!reset && (io_in_valid && io_in_ready)`|下游请求操作类别正确。|按 `io_in_bits_uop_fuOpType[5:0]` 分仓：LR={2,3}，SC={6,7}，交换={10,11}，加={14,15}，异或={18,19}，与={22,23}，或={26,27}，有符号 min={30,31}、max={34,35}，无符号 min={38,39}、max={42,43}，CAS={44,46,47}。这里只对合法编码建仓。 AMOCAS.Q可接收第二份地址微操作，不能每次fire都称一条新原子指令开始。|
|AMO-02|地址入口忙时收到新请求|`!reset && (io_in_valid && !io_in_ready)`|不能丢掉当前请求。|只声称观察到入口背压。|
|AMO-13_01_0_0_0|原子结果有效|`!reset && (io_out_valid)`|核对结果、ROB 身份与异常地址。|两个独立输出事件；输出异常按 `io_out_bits_uop_exceptionVec_3`、`io_out_bits_uop_exceptionVec_4`、`io_out_bits_uop_exceptionVec_5`、`io_out_bits_uop_exceptionVec_6`、`io_out_bits_uop_exceptionVec_7`、`io_out_bits_uop_exceptionVec_13`、`io_out_bits_uop_exceptionVec_15`、`io_out_bits_uop_exceptionVec_19`、`io_out_bits_uop_exceptionVec_21`、`io_out_bits_uop_exceptionVec_23` 分仓。|
|AMO_OP_002|LR.W地址微操作接收|`!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType[5:0] == 6'd2)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|低6位为操作，高3位用于微操作序号；src/main/scala/xiangshan/package.scala:606–640；AtomicsUnit.scala:150–153。|
|AMO_OP_003|LR.D地址微操作接收|`!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType[5:0] == 6'd3)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|低6位为操作，高3位用于微操作序号；src/main/scala/xiangshan/package.scala:606–640；AtomicsUnit.scala:150–153。|
|AMO_OP_006|SC.W地址微操作接收|`!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType[5:0] == 6'd6)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|低6位为操作，高3位用于微操作序号；src/main/scala/xiangshan/package.scala:606–640；AtomicsUnit.scala:150–153。|
|AMO_OP_007|SC.D地址微操作接收|`!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType[5:0] == 6'd7)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|低6位为操作，高3位用于微操作序号；src/main/scala/xiangshan/package.scala:606–640；AtomicsUnit.scala:150–153。|
|AMO_OP_010|AMOSWAP.W地址微操作接收|`!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType[5:0] == 6'd10)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|低6位为操作，高3位用于微操作序号；src/main/scala/xiangshan/package.scala:606–640；AtomicsUnit.scala:150–153。|
|AMO_OP_011|AMOSWAP.D地址微操作接收|`!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType[5:0] == 6'd11)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|低6位为操作，高3位用于微操作序号；src/main/scala/xiangshan/package.scala:606–640；AtomicsUnit.scala:150–153。|
|AMO_OP_014|AMOADD.W地址微操作接收|`!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType[5:0] == 6'd14)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|低6位为操作，高3位用于微操作序号；src/main/scala/xiangshan/package.scala:606–640；AtomicsUnit.scala:150–153。|
|AMO_OP_015|AMOADD.D地址微操作接收|`!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType[5:0] == 6'd15)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|低6位为操作，高3位用于微操作序号；src/main/scala/xiangshan/package.scala:606–640；AtomicsUnit.scala:150–153。|
|AMO_OP_018|AMOXOR.W地址微操作接收|`!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType[5:0] == 6'd18)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|低6位为操作，高3位用于微操作序号；src/main/scala/xiangshan/package.scala:606–640；AtomicsUnit.scala:150–153。|
|AMO_OP_019|AMOXOR.D地址微操作接收|`!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType[5:0] == 6'd19)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|低6位为操作，高3位用于微操作序号；src/main/scala/xiangshan/package.scala:606–640；AtomicsUnit.scala:150–153。|
|AMO_OP_022|AMOAND.W地址微操作接收|`!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType[5:0] == 6'd22)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|低6位为操作，高3位用于微操作序号；src/main/scala/xiangshan/package.scala:606–640；AtomicsUnit.scala:150–153。|
|AMO_OP_023|AMOAND.D地址微操作接收|`!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType[5:0] == 6'd23)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|低6位为操作，高3位用于微操作序号；src/main/scala/xiangshan/package.scala:606–640；AtomicsUnit.scala:150–153。|
|AMO_OP_026|AMOOR.W地址微操作接收|`!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType[5:0] == 6'd26)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|低6位为操作，高3位用于微操作序号；src/main/scala/xiangshan/package.scala:606–640；AtomicsUnit.scala:150–153。|
|AMO_OP_027|AMOOR.D地址微操作接收|`!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType[5:0] == 6'd27)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|低6位为操作，高3位用于微操作序号；src/main/scala/xiangshan/package.scala:606–640；AtomicsUnit.scala:150–153。|
|AMO_OP_030|AMOMIN.W地址微操作接收|`!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType[5:0] == 6'd30)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|低6位为操作，高3位用于微操作序号；src/main/scala/xiangshan/package.scala:606–640；AtomicsUnit.scala:150–153。|
|AMO_OP_031|AMOMIN.D地址微操作接收|`!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType[5:0] == 6'd31)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|低6位为操作，高3位用于微操作序号；src/main/scala/xiangshan/package.scala:606–640；AtomicsUnit.scala:150–153。|
|AMO_OP_034|AMOMAX.W地址微操作接收|`!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType[5:0] == 6'd34)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|低6位为操作，高3位用于微操作序号；src/main/scala/xiangshan/package.scala:606–640；AtomicsUnit.scala:150–153。|
|AMO_OP_035|AMOMAX.D地址微操作接收|`!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType[5:0] == 6'd35)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|低6位为操作，高3位用于微操作序号；src/main/scala/xiangshan/package.scala:606–640；AtomicsUnit.scala:150–153。|
|AMO_OP_038|AMOMINU.W地址微操作接收|`!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType[5:0] == 6'd38)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|低6位为操作，高3位用于微操作序号；src/main/scala/xiangshan/package.scala:606–640；AtomicsUnit.scala:150–153。|
|AMO_OP_039|AMOMINU.D地址微操作接收|`!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType[5:0] == 6'd39)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|低6位为操作，高3位用于微操作序号；src/main/scala/xiangshan/package.scala:606–640；AtomicsUnit.scala:150–153。|
|AMO_OP_042|AMOMAXU.W地址微操作接收|`!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType[5:0] == 6'd42)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|低6位为操作，高3位用于微操作序号；src/main/scala/xiangshan/package.scala:606–640；AtomicsUnit.scala:150–153。|
|AMO_OP_043|AMOMAXU.D地址微操作接收|`!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType[5:0] == 6'd43)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|低6位为操作，高3位用于微操作序号；src/main/scala/xiangshan/package.scala:606–640；AtomicsUnit.scala:150–153。|
|AMO_OP_044|AMOCAS.Q地址微操作接收|`!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType[5:0] == 6'd44)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|低6位为操作，高3位用于微操作序号；src/main/scala/xiangshan/package.scala:606–640；AtomicsUnit.scala:150–153。|
|AMO_OP_046|AMOCAS.W地址微操作接收|`!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType[5:0] == 6'd46)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|低6位为操作，高3位用于微操作序号；src/main/scala/xiangshan/package.scala:606–640；AtomicsUnit.scala:150–153。|
|AMO_OP_047|AMOCAS.D地址微操作接收|`!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType[5:0] == 6'd47)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|低6位为操作，高3位用于微操作序号；src/main/scala/xiangshan/package.scala:606–640；AtomicsUnit.scala:150–153。|

### 分配与地址／数据／掩码回填

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|AMO-03_01_0_0_0|原子store数据端口0输入出现|`!reset && (io_storeDataIn_0_valid)`|独立检查同一原子指令的数据归属和微操作完整性。|该Valid-only端口无ready；按本端口fuOpType[8:6]区分数据微操作序号，不由valid证明已与某地址匹配。|
|AMO-03_01_1_0_0|原子store数据端口1输入出现|`!reset && (io_storeDataIn_1_valid)`|独立检查同一原子指令的数据归属和微操作完整性。|该Valid-only端口无ready；按本端口fuOpType[8:6]区分数据微操作序号，不由valid证明已与某地址匹配。|

### 依赖、顺序与转发查询

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|AMO-04|原子单元请求排空旧store通路|`!reset && (io_flush_sbuffer_valid && !io_flush_sbuffer_empty)`|在满足原子排序之前不进行不合法访问。|empty为MemBlock内Sbuffer.empty与Uncache.empty的合取；valid已经包含!empty，只说明本拍请求排空。|

### 翻译与权限

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|AMO-06_01_0_0_0|原子翻译请求出现|`!reset && (io_dtlb_req_valid)`|miss 重试及最终地址由独立检查负责。|这是两个独立测试点，分别表示请求发出和 miss 响应到达，不能拼成同拍同事务。|
|AMO-06_02_0_0_0|原子翻译响应报告miss|`!reset && (io_dtlb_resp_valid && io_dtlb_resp_bits_miss)`|miss 重试及最终地址由独立检查负责。|这是两个独立测试点，分别表示请求发出和 miss 响应到达，不能拼成同拍同事务。|
|AMO-07|原子翻译响应带访问故障|`!reset && (io_dtlb_resp_valid && (io_dtlb_resp_bits_excp_0_gpf_ld \|\| io_dtlb_resp_bits_excp_0_gpf_st \|\| io_dtlb_resp_bits_excp_0_pf_ld \|\| io_dtlb_resp_bits_excp_0_pf_st \|\| io_dtlb_resp_bits_excp_0_af_ld \|\| io_dtlb_resp_bits_excp_0_af_st))`|应形成匹配的异常结果。|六种故障各建一仓。|

### Cache与外部总线

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|AMO-08|Cache 接收 LR、SC 或 AMO 请求|`!reset && (io_dcache_req_valid && io_dcache_req_ready)`|操作、地址、`io_dcache_req_bits_amo_mask`、`io_dcache_req_bits_amo_data`、`io_dcache_req_bits_amo_cmp` 应匹配请求。|以 `io_dcache_req_bits_cmd` 分仓：LR=6、SC=7、swap=4、add=8、xor=9、or=10、and=11、min=12、max=13、minu=14、maxu=15、CAS.Q=24、CAS.W=26、CAS.D=27。|
|AMO-09|原子 Cache 请求受背压|`!reset && (io_dcache_req_valid && !io_dcache_req_ready)`|握手前请求应保持合法。|请求存在即可命中。|
|AMO-12|原子 Cache 返回总线错误|`!reset && (io_dcache_resp_valid && (io_dcache_resp_bits_tl_error_tl_denied \|\| io_dcache_resp_bits_tl_error_tl_corrupt))`|异常和错误使能的关系由独立检查确认。|denied、corrupt 分仓。|
|ATOMICSUNIT_CACHECMD_4|原子Cache接收交换请求|`!reset && (io_dcache_req_valid && io_dcache_req_ready && io_dcache_req_bits_cmd == 4)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|cmd编码：src/main/scala/xiangshan/cache/CacheConstants.scala:27–57。|
|ATOMICSUNIT_CACHECMD_6|原子Cache接收LR请求|`!reset && (io_dcache_req_valid && io_dcache_req_ready && io_dcache_req_bits_cmd == 6)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|cmd编码：src/main/scala/xiangshan/cache/CacheConstants.scala:27–57。|
|ATOMICSUNIT_CACHECMD_7|原子Cache接收SC请求|`!reset && (io_dcache_req_valid && io_dcache_req_ready && io_dcache_req_bits_cmd == 7)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|cmd编码：src/main/scala/xiangshan/cache/CacheConstants.scala:27–57。|
|ATOMICSUNIT_CACHECMD_8|原子Cache接收加请求|`!reset && (io_dcache_req_valid && io_dcache_req_ready && io_dcache_req_bits_cmd == 8)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|cmd编码：src/main/scala/xiangshan/cache/CacheConstants.scala:27–57。|
|ATOMICSUNIT_CACHECMD_9|原子Cache接收异或请求|`!reset && (io_dcache_req_valid && io_dcache_req_ready && io_dcache_req_bits_cmd == 9)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|cmd编码：src/main/scala/xiangshan/cache/CacheConstants.scala:27–57。|
|ATOMICSUNIT_CACHECMD_10|原子Cache接收或请求|`!reset && (io_dcache_req_valid && io_dcache_req_ready && io_dcache_req_bits_cmd == 10)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|cmd编码：src/main/scala/xiangshan/cache/CacheConstants.scala:27–57。|
|ATOMICSUNIT_CACHECMD_11|原子Cache接收与请求|`!reset && (io_dcache_req_valid && io_dcache_req_ready && io_dcache_req_bits_cmd == 11)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|cmd编码：src/main/scala/xiangshan/cache/CacheConstants.scala:27–57。|
|ATOMICSUNIT_CACHECMD_12|原子Cache接收有符号最小值请求|`!reset && (io_dcache_req_valid && io_dcache_req_ready && io_dcache_req_bits_cmd == 12)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|cmd编码：src/main/scala/xiangshan/cache/CacheConstants.scala:27–57。|
|ATOMICSUNIT_CACHECMD_13|原子Cache接收有符号最大值请求|`!reset && (io_dcache_req_valid && io_dcache_req_ready && io_dcache_req_bits_cmd == 13)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|cmd编码：src/main/scala/xiangshan/cache/CacheConstants.scala:27–57。|
|ATOMICSUNIT_CACHECMD_14|原子Cache接收无符号最小值请求|`!reset && (io_dcache_req_valid && io_dcache_req_ready && io_dcache_req_bits_cmd == 14)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|cmd编码：src/main/scala/xiangshan/cache/CacheConstants.scala:27–57。|
|ATOMICSUNIT_CACHECMD_15|原子Cache接收无符号最大值请求|`!reset && (io_dcache_req_valid && io_dcache_req_ready && io_dcache_req_bits_cmd == 15)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|cmd编码：src/main/scala/xiangshan/cache/CacheConstants.scala:27–57。|
|ATOMICSUNIT_CACHECMD_24|原子Cache接收CAS.Q比较交换请求|`!reset && (io_dcache_req_valid && io_dcache_req_ready && io_dcache_req_bits_cmd == 24)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|cmd编码：src/main/scala/xiangshan/cache/CacheConstants.scala:27–57。|
|ATOMICSUNIT_CACHECMD_26|原子Cache接收CAS.W比较交换请求|`!reset && (io_dcache_req_valid && io_dcache_req_ready && io_dcache_req_bits_cmd == 26)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|cmd编码：src/main/scala/xiangshan/cache/CacheConstants.scala:27–57。|
|ATOMICSUNIT_CACHECMD_27|原子Cache接收CAS.D比较交换请求|`!reset && (io_dcache_req_valid && io_dcache_req_ready && io_dcache_req_bits_cmd == 27)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|cmd编码：src/main/scala/xiangshan/cache/CacheConstants.scala:27–57。|

### 重放与提示

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|AMO-10|Cache 要求原子重试|`!reset && (io_dcache_resp_valid && io_dcache_resp_bits_miss && io_dcache_resp_bits_replay)`|后续重发、去重由独立检查负责。|RTL仅在miss且replay时重新发Cache请求；非miss响应不能仅按replay位称为重试。|
|AMO-11|原子Cache返回可锁存结果响应|`!reset && (io_dcache_resp_valid && !io_dcache_resp_bits_miss)`|SC 结果需由数据语义另行核对。|AtomicsUnit在miss=0时锁存结果；miss=1且replay=0表示等待MissQueue处理，不能命名为普通结果响应。SC成功需独立检查结果数据。|

### 异常、重定向与取消

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|AMO-13_02_0_0_0|原子异常地址信息发布|`!reset && (io_exceptionInfo_valid)`|核对结果、ROB 身份与异常地址。|两个独立输出事件；输出异常按 `io_out_bits_uop_exceptionVec_3`、`io_out_bits_uop_exceptionVec_4`、`io_out_bits_uop_exceptionVec_5`、`io_out_bits_uop_exceptionVec_6`、`io_out_bits_uop_exceptionVec_7`、`io_out_bits_uop_exceptionVec_13`、`io_out_bits_uop_exceptionVec_15`、`io_out_bits_uop_exceptionVec_19`、`io_out_bits_uop_exceptionVec_21`、`io_out_bits_uop_exceptionVec_23` 分仓。|
|ATOMICSUNIT_EXC_3|有效结果报告断点|`!reset && (io_out_valid && io_out_bits_uop_exceptionVec_3)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|异常位定义：src/main/scala/xiangshan/package.scala:825–848；类型名见文内异常表。|
|ATOMICSUNIT_EXC_4|有效结果报告load地址未对齐|`!reset && (io_out_valid && io_out_bits_uop_exceptionVec_4)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|异常位定义：src/main/scala/xiangshan/package.scala:825–848；类型名见文内异常表。|
|ATOMICSUNIT_EXC_5|有效结果报告load访问故障|`!reset && (io_out_valid && io_out_bits_uop_exceptionVec_5)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|异常位定义：src/main/scala/xiangshan/package.scala:825–848；类型名见文内异常表。|
|ATOMICSUNIT_EXC_6|有效结果报告store地址未对齐|`!reset && (io_out_valid && io_out_bits_uop_exceptionVec_6)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|异常位定义：src/main/scala/xiangshan/package.scala:825–848；类型名见文内异常表。|
|ATOMICSUNIT_EXC_7|有效结果报告store访问故障|`!reset && (io_out_valid && io_out_bits_uop_exceptionVec_7)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|异常位定义：src/main/scala/xiangshan/package.scala:825–848；类型名见文内异常表。|
|ATOMICSUNIT_EXC_13|有效结果报告load页故障|`!reset && (io_out_valid && io_out_bits_uop_exceptionVec_13)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|异常位定义：src/main/scala/xiangshan/package.scala:825–848；类型名见文内异常表。|
|ATOMICSUNIT_EXC_15|有效结果报告store页故障|`!reset && (io_out_valid && io_out_bits_uop_exceptionVec_15)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|异常位定义：src/main/scala/xiangshan/package.scala:825–848；类型名见文内异常表。|
|ATOMICSUNIT_EXC_19|有效结果报告硬件错误|`!reset && (io_out_valid && io_out_bits_uop_exceptionVec_19)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|异常位定义：src/main/scala/xiangshan/package.scala:825–848；类型名见文内异常表。|
|ATOMICSUNIT_EXC_21|有效结果报告load客户机页故障|`!reset && (io_out_valid && io_out_bits_uop_exceptionVec_21)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|异常位定义：src/main/scala/xiangshan/package.scala:825–848；类型名见文内异常表。|
|ATOMICSUNIT_EXC_23|有效结果报告store客户机页故障|`!reset && (io_out_valid && io_out_bits_uop_exceptionVec_23)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|异常位定义：src/main/scala/xiangshan/package.scala:825–848；类型名见文内异常表。|

## 独立复查补充分仓

以下条目补齐正文提及但此前未独立表达的类别。每个条件均只使用当前IO，不以覆盖命中代替正确性检查。

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|AMO_RSP_WAIT_MISS|原子Cache缺失已进入等待处理|`!reset && (io_dcache_resp_valid && io_dcache_resp_bits_miss && !io_dcache_resp_bits_replay)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|只描述本拍miss且无replay的响应，不证明后续已经返回。|
|AMO_STORE_PATH_EMPTY|旧store通路报告已空|`!reset && (io_flush_sbuffer_empty)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|这是当前状态输入，不带之前曾请求排空或发生空闲转移的历史含义。|
|IOFAULT_AtomicsUnit_ld_pf|翻译有效响应报告ld页故障|`!reset && (io_dtlb_resp_valid && io_dtlb_resp_bits_excp_0_pf_ld)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|仅统计当前有效翻译响应字段；最终指令异常归属与优先级由独立检查确认。|
|IOFAULT_AtomicsUnit_ld_gpf|翻译有效响应报告ld客户机页故障|`!reset && (io_dtlb_resp_valid && io_dtlb_resp_bits_excp_0_gpf_ld)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|仅统计当前有效翻译响应字段；最终指令异常归属与优先级由独立检查确认。|
|IOFAULT_AtomicsUnit_ld_af|翻译有效响应报告ld访问故障|`!reset && (io_dtlb_resp_valid && io_dtlb_resp_bits_excp_0_af_ld)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|仅统计当前有效翻译响应字段；最终指令异常归属与优先级由独立检查确认。|
|IOFAULT_AtomicsUnit_st_pf|翻译有效响应报告st页故障|`!reset && (io_dtlb_resp_valid && io_dtlb_resp_bits_excp_0_pf_st)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|仅统计当前有效翻译响应字段；最终指令异常归属与优先级由独立检查确认。|
|IOFAULT_AtomicsUnit_st_gpf|翻译有效响应报告st客户机页故障|`!reset && (io_dtlb_resp_valid && io_dtlb_resp_bits_excp_0_gpf_st)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|仅统计当前有效翻译响应字段；最终指令异常归属与优先级由独立检查确认。|
|IOFAULT_AtomicsUnit_st_af|翻译有效响应报告st访问故障|`!reset && (io_dtlb_resp_valid && io_dtlb_resp_bits_excp_0_af_st)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|仅统计当前有效翻译响应字段；最终指令异常归属与优先级由独立检查确认。|
|AMO_DATA_UOP_0_0|原子数据端口0出现序号0微操作|`!reset && (io_storeDataIn_0_valid && io_storeDataIn_0_bits_uop_fuOpType[8:6] == 3'd0)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|普通LR/SC/AMO使用序号0；CAS.W/D使用0、1；CAS.Q使用0、1、2、3。具体指令与数据归属单独检查。|
|AMO_DATA_UOP_0_1|原子数据端口0出现序号1微操作|`!reset && (io_storeDataIn_0_valid && io_storeDataIn_0_bits_uop_fuOpType[8:6] == 3'd1)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|普通LR/SC/AMO使用序号0；CAS.W/D使用0、1；CAS.Q使用0、1、2、3。具体指令与数据归属单独检查。|
|AMO_DATA_UOP_0_2|原子数据端口0出现序号2微操作|`!reset && (io_storeDataIn_0_valid && io_storeDataIn_0_bits_uop_fuOpType[8:6] == 3'd2)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|普通LR/SC/AMO使用序号0；CAS.W/D使用0、1；CAS.Q使用0、1、2、3。具体指令与数据归属单独检查。|
|AMO_DATA_UOP_0_3|原子数据端口0出现序号3微操作|`!reset && (io_storeDataIn_0_valid && io_storeDataIn_0_bits_uop_fuOpType[8:6] == 3'd3)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|普通LR/SC/AMO使用序号0；CAS.W/D使用0、1；CAS.Q使用0、1、2、3。具体指令与数据归属单独检查。|
|AMO_DATA_UOP_1_0|原子数据端口1出现序号0微操作|`!reset && (io_storeDataIn_1_valid && io_storeDataIn_1_bits_uop_fuOpType[8:6] == 3'd0)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|普通LR/SC/AMO使用序号0；CAS.W/D使用0、1；CAS.Q使用0、1、2、3。具体指令与数据归属单独检查。|
|AMO_DATA_UOP_1_1|原子数据端口1出现序号1微操作|`!reset && (io_storeDataIn_1_valid && io_storeDataIn_1_bits_uop_fuOpType[8:6] == 3'd1)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|普通LR/SC/AMO使用序号0；CAS.W/D使用0、1；CAS.Q使用0、1、2、3。具体指令与数据归属单独检查。|
|AMO_DATA_UOP_1_2|原子数据端口1出现序号2微操作|`!reset && (io_storeDataIn_1_valid && io_storeDataIn_1_bits_uop_fuOpType[8:6] == 3'd2)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|普通LR/SC/AMO使用序号0；CAS.W/D使用0、1；CAS.Q使用0、1、2、3。具体指令与数据归属单独检查。|
|AMO_DATA_UOP_1_3|原子数据端口1出现序号3微操作|`!reset && (io_storeDataIn_1_valid && io_storeDataIn_1_bits_uop_fuOpType[8:6] == 3'd3)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|普通LR/SC/AMO使用序号0；CAS.W/D使用0、1；CAS.Q使用0、1、2、3。具体指令与数据归属单独检查。|
|AMOCASQ_ADDR_UOP_0|AMOCAS.Q地址微操作序号0被接收|`!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType[5:0] == 6'd44 && io_in_bits_uop_fuOpType[8:6] == 3'd0)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|AMOCAS.Q需两份地址微操作分别携带两个写回目的；本条件不声称两份均已到达。|
|AMOCASQ_ADDR_UOP_2|AMOCAS.Q地址微操作序号2被接收|`!reset && (io_in_valid && io_in_ready && io_in_bits_uop_fuOpType[5:0] == 6'd44 && io_in_bits_uop_fuOpType[8:6] == 3'd2)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|AMOCAS.Q需两份地址微操作分别携带两个写回目的；本条件不声称两份均已到达。|
|ERR_AtomicsUnit_tl_denied|原子Cache响应报告总线拒绝|`!reset && (io_dcache_resp_valid && io_dcache_resp_bits_tl_error_tl_denied)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|只记录本拍输入错误位；是否转换为架构异常还需错误使能和请求类型检查。|
|ERR_AtomicsUnit_tl_corrupt|原子Cache响应报告数据损坏|`!reset && (io_dcache_resp_valid && io_dcache_resp_bits_tl_error_tl_corrupt)`|数据、身份、异常及后续协议行为由独立正确性检查确认。|只记录本拍输入错误位；是否转换为架构异常还需错误使能和请求类型检查。|

## 独立复查排除的目标

这些旧编号仅保留作排除记录，不计入正向覆盖分母。

|编号|原目标|排除原因|
|---|---|---|
|AMO-05|排空请求观察到已空（排除）|`!reset && (io_flush_sbuffer_valid && io_flush_sbuffer_empty)`|后续推进由独立时序检查确认。|AtomicsUnit.sv:877–879将flush_sbuffer.valid定义为!empty与当前请求阶段的合取，valid && empty永远为0。改以独立empty输入状态观察“旧store通路已空”，不冒充已记录的一次排空完成。；排除原因：AtomicsUnit.sv:877–879将flush_sbuffer.valid定义为!empty与当前请求阶段的合取，valid && empty永远为0。改以独立empty输入状态观察“旧store通路已空”，不冒充已记录的一次排空完成。|

## 合法性、裁剪与排除项

out.ready被裁剪，以out.valid记录结果。Cache replay不等价于SC失败，SC成功/失败由返回数据和已接收指令语义检查。

## 编码证据与端口核对

操作编码：`src/main/scala/xiangshan/package.scala:531–644`；Cache命令编码：`src/main/scala/xiangshan/cache/CacheConstants.scala:27–57`；重放原因：`src/main/scala/xiangshan/mem/lsqueue/LoadQueueReplay.scala:37–77`；异常编码：`src/main/scala/xiangshan/package.scala:825–848`。

异常位对应：3=断点，4=load地址未对齐，5=load访问故障，6=store地址未对齐，7=store访问故障，13=load页故障，15=store页故障，19=硬件错误，21=load客户机页故障，23=store客户机页故障。分类只使用该模块实际存在的位。CBO下游命令CLEAN=0、FLUSH=1、INVAL=2，依据StoreQueue.scala:844取fuOpType低两位。

<details><summary>正式条件引用的真实端口、方向和位宽</summary>

|端口|方向（相对本模块）|位宽|
|---|---|---|
|`io_dcache_req_bits_cmd`|输出|`[4:0]`|
|`io_dcache_req_ready`|输入|`1`|
|`io_dcache_req_valid`|输出|`1`|
|`io_dcache_resp_bits_miss`|输入|`1`|
|`io_dcache_resp_bits_replay`|输入|`1`|
|`io_dcache_resp_bits_tl_error_tl_corrupt`|输入|`1`|
|`io_dcache_resp_bits_tl_error_tl_denied`|输入|`1`|
|`io_dcache_resp_valid`|输入|`1`|
|`io_dtlb_req_valid`|输出|`1`|
|`io_dtlb_resp_bits_excp_0_af_ld`|输入|`1`|
|`io_dtlb_resp_bits_excp_0_af_st`|输入|`1`|
|`io_dtlb_resp_bits_excp_0_gpf_ld`|输入|`1`|
|`io_dtlb_resp_bits_excp_0_gpf_st`|输入|`1`|
|`io_dtlb_resp_bits_excp_0_pf_ld`|输入|`1`|
|`io_dtlb_resp_bits_excp_0_pf_st`|输入|`1`|
|`io_dtlb_resp_bits_miss`|输入|`1`|
|`io_dtlb_resp_valid`|输入|`1`|
|`io_exceptionInfo_valid`|输出|`1`|
|`io_flush_sbuffer_empty`|输入|`1`|
|`io_flush_sbuffer_valid`|输出|`1`|
|`io_in_bits_uop_fuOpType`|输入|`[8:0]`|
|`io_in_ready`|输出|`1`|
|`io_in_valid`|输入|`1`|
|`io_out_bits_uop_exceptionVec_13`|输出|`1`|
|`io_out_bits_uop_exceptionVec_15`|输出|`1`|
|`io_out_bits_uop_exceptionVec_19`|输出|`1`|
|`io_out_bits_uop_exceptionVec_21`|输出|`1`|
|`io_out_bits_uop_exceptionVec_23`|输出|`1`|
|`io_out_bits_uop_exceptionVec_3`|输出|`1`|
|`io_out_bits_uop_exceptionVec_4`|输出|`1`|
|`io_out_bits_uop_exceptionVec_5`|输出|`1`|
|`io_out_bits_uop_exceptionVec_6`|输出|`1`|
|`io_out_bits_uop_exceptionVec_7`|输出|`1`|
|`io_out_valid`|输出|`1`|
|`io_storeDataIn_0_bits_uop_fuOpType`|输入|`[8:0]`|
|`io_storeDataIn_0_valid`|输入|`1`|
|`io_storeDataIn_1_bits_uop_fuOpType`|输入|`[8:0]`|
|`io_storeDataIn_1_valid`|输入|`1`|
|`reset`|输入|`1`|

</details>

## 核验状态

已静态核对本表全部端口与当前生成RTL声明，正式条件无历史算子、内部寄存器、二级以下端口、模板索引或省略写法。所有lane与关键合法值在 `../scalar_catalog.json` 中逐条展开。本次没有仿真或覆盖模型实现；独立review状态由总任务另行登记，作者不自行宣称全任务完成。

## 完整性复查补充：有效输出动作字段

当前结果携带的动作字段由有效结果门控，不与本拍CSR配置拼成因果。顶层和本模块reset均退出后采集。

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|AMO_TRIGGER_OUT_0|原子单元有效写回报告断点动作|`!reset && (io_out_valid && io_out_bits_uop_trigger == 4'd0)`|原子写回事务、触发动作、异常及不应执行的内存副作用由独立检查核对。|输出为Valid-only，无ready。仅表示当前有效写回携带动作；不由当拍CSR配置推断触发原因，也不表示AMOCAS双写回已经全部完成。 采集还要求顶层MemBlock.reset为0；本地!reset为AtomicsUnit自身复位，二者均退出后才统计。|
|AMO_TRIGGER_OUT_1|原子单元有效写回报告调试动作|`!reset && (io_out_valid && io_out_bits_uop_trigger == 4'd1)`|原子写回事务、触发动作、异常及不应执行的内存副作用由独立检查核对。|输出为Valid-only，无ready。仅表示当前有效写回携带动作；不由当拍CSR配置推断触发原因，也不表示AMOCAS双写回已经全部完成。 采集还要求顶层MemBlock.reset为0；本地!reset为AtomicsUnit自身复位，二者均退出后才统计。|

## 独立复查与统一采样门控

本文件的正式条件在 `MemBlock.clock` 上升沿更新前采样；`MemBlock.reset==0` 且当前观察实例的 `reset==0`，参与表达式的端口没有 X/Z 时才记录。多实例分别采集，当前 IO 事件不解释为未记录的历史过程。

[本模块独立复查记录](../module_review_common_execution.md)。当前有效/排除条目以正式 catalog 和最终汇总为准；复查记录中的数量保留各轮核验时点。
