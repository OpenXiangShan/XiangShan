# LoadQueue IO层面功能特性

版本：V2；日期：2026-11-29；本次静态核验工作树HEAD为 `15101253e2874df71a3e8590d930a901d778a4d4`，不将其冒充为RTL生成时提交。

## 职责与分析边界

维护load分配与执行报告，接收store地址/数据发布及SQ就绪信息，处理读写/读读顺序查询，向LoadUnit发出重试及非缓存数据。

- Scala主要来源：`src/main/scala/xiangshan/mem/lsqueue/LoadQueue.scala:154`。
- Verilog准则：`build/rtl/LoadQueue.sv`；SHA-256：`42df973ab1319e93e4c38d8793150301accf15185fcae87e6b6850a5a4c624dd`。
- 实际实例：`MemBlock.inner_lsq.loadQueue`。
- 父模块接线：`build/rtl/LsqWrapper.sv:1904`；完整本模块端口与接线见 `../scalar_new_module_ports.json`。

## 条件与采样约定

所有正式条件仅组合本模块当前IO，在MemBlock时钟沿观察更新前端口，仅在顶层MemBlock reset及当前观察模块自身reset均为0时采集，并排除未知值。`valid && ready`只在真实ready存在时表示接收，无ready通道只以valid表示出现。各行是独立场景，属于同一功能的一组属性可共享仓，但不同lane或合法编码均已展开成独立条目。数据正确、顺序正确和异常优先级属于预期检查，不作为条件命中门控。

转发响应等跨拍、无响应有效位的场景不使用历史状态或内部寄存器补充条件，也不将本拍请求配旧响应。不能由当前IO组合证明的原拆分已收紧为查询输入或有明确valid的后级报告。

## 按接口功能分组的特性与完整条件

### 分配与地址／数据／掩码回填

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|LQ_ALLOC_0|分配入口 0 请求出现|`io_enq_req_0_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|上级 LsqWrapper 已按 needAlloc 门控；本模块实际无 canAccept/needAlloc/resp 端口，按 valid 记录。|
|LQ_ALLOC_1|分配入口 1 请求出现|`io_enq_req_1_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|上级 LsqWrapper 已按 needAlloc 门控；本模块实际无 canAccept/needAlloc/resp 端口，按 valid 记录。|
|LQ_ALLOC_2|分配入口 2 请求出现|`io_enq_req_2_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|上级 LsqWrapper 已按 needAlloc 门控；本模块实际无 canAccept/needAlloc/resp 端口，按 valid 记录。|
|LQ_ALLOC_3|分配入口 3 请求出现|`io_enq_req_3_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|上级 LsqWrapper 已按 needAlloc 门控；本模块实际无 canAccept/needAlloc/resp 端口，按 valid 记录。|
|LQ_ALLOC_4|分配入口 4 请求出现|`io_enq_req_4_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|上级 LsqWrapper 已按 needAlloc 门控；本模块实际无 canAccept/needAlloc/resp 端口，按 valid 记录。|
|LQ_ALLOC_5|分配入口 5 请求出现|`io_enq_req_5_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|上级 LsqWrapper 已按 needAlloc 门控；本模块实际无 canAccept/needAlloc/resp 端口，按 valid 记录。|
|LQ_STORE_io_sta_storeAddrIn_0|接收store 地址发布 0|`io_sta_storeAddrIn_0_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本拍store地址或数据发布有效；没有与特定load的ROB年龄比较，不能仅凭valid声称它相对某load更老，也不表示已提交。|
|LQ_STORE_io_std_storeDataIn_0|接收store 数据发布 0|`io_std_storeDataIn_0_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本拍store地址或数据发布有效；没有与特定load的ROB年龄比较，不能仅凭valid声称它相对某load更老，也不表示已提交。|
|LQ_STORE_io_sta_storeAddrIn_1|接收store 地址发布 1|`io_sta_storeAddrIn_1_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本拍store地址或数据发布有效；没有与特定load的ROB年龄比较，不能仅凭valid声称它相对某load更老，也不表示已提交。|
|LQ_STORE_io_std_storeDataIn_1|接收store 数据发布 1|`io_std_storeDataIn_1_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本拍store地址或数据发布有效；没有与特定load的ROB年龄比较，不能仅凭valid声称它相对某load更老，也不表示已提交。|

### 向量交接（本地接口）

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|LQ_VEC_FB_0|接收向量微操作完成反馈 0|`io_vecFeedback_0_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只是本地反馈入口；向量功能在独立专题展开。|
|LQ_VEC_FB_0_F0|向量反馈口0未要求清理相关队列项|`io_vecFeedback_0_valid && io_vecFeedback_0_bits_feedback_0 == 1'b0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|feedback[0]=FLUSH，表示清理/异常反馈；不能称为Cache命中或把它等同提交标志。VecBundle.scala:171–180、229。|
|LQ_VEC_FB_0_F1|向量反馈口0要求清理相关队列项|`io_vecFeedback_0_valid && io_vecFeedback_0_bits_feedback_0 == 1'b1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|feedback[0]=FLUSH，表示清理/异常反馈；不能称为Cache命中或把它等同提交标志。VecBundle.scala:171–180、229。|
|LQ_VEC_FB_1|接收向量微操作完成反馈 1|`io_vecFeedback_1_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只是本地反馈入口；向量功能在独立专题展开。|
|LQ_VEC_FB_1_F0|向量反馈口1未要求清理相关队列项|`io_vecFeedback_1_valid && io_vecFeedback_1_bits_feedback_0 == 1'b0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|feedback[0]=FLUSH，表示清理/异常反馈；不能称为Cache命中或把它等同提交标志。VecBundle.scala:171–180、229。|
|LQ_VEC_FB_1_F1|向量反馈口1要求清理相关队列项|`io_vecFeedback_1_valid && io_vecFeedback_1_bits_feedback_0 == 1'b1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|feedback[0]=FLUSH，表示清理/异常反馈；不能称为Cache命中或把它等同提交标志。VecBundle.scala:171–180、229。|

### 提交、排出与排空

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|LQ_EMPTY|队列报告已空|`io_lqEmpty`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_DEQ_1|收到1项出队数量报告|`io_lqDeq == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本拍观察的是寄存后的出队计数报告；不与当前队首属性拼接为同一批出队。LoadQueue计数最多8，StoreQueue最多2。|
|LQ_DEQ_2|收到2项出队数量报告|`io_lqDeq == 2`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本拍观察的是寄存后的出队计数报告；不与当前队首属性拼接为同一批出队。LoadQueue计数最多8，StoreQueue最多2。|
|LQ_DEQ_3|收到3项出队数量报告|`io_lqDeq == 3`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本拍观察的是寄存后的出队计数报告；不与当前队首属性拼接为同一批出队。LoadQueue计数最多8，StoreQueue最多2。|
|LQ_DEQ_4|收到4项出队数量报告|`io_lqDeq == 4`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本拍观察的是寄存后的出队计数报告；不与当前队首属性拼接为同一批出队。LoadQueue计数最多8，StoreQueue最多2。|
|LQ_DEQ_5|收到5项出队数量报告|`io_lqDeq == 5`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本拍观察的是寄存后的出队计数报告；不与当前队首属性拼接为同一批出队。LoadQueue计数最多8，StoreQueue最多2。|
|LQ_DEQ_6|收到6项出队数量报告|`io_lqDeq == 6`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本拍观察的是寄存后的出队计数报告；不与当前队首属性拼接为同一批出队。LoadQueue计数最多8，StoreQueue最多2。|
|LQ_DEQ_7|收到7项出队数量报告|`io_lqDeq == 7`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本拍观察的是寄存后的出队计数报告；不与当前队首属性拼接为同一批出队。LoadQueue计数最多8，StoreQueue最多2。|
|LQ_DEQ_8|收到8项出队数量报告|`io_lqDeq == 8`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本拍观察的是寄存后的出队计数报告；不与当前队首属性拼接为同一批出队。LoadQueue计数最多8，StoreQueue最多2。|
|LQ_SQ_EMPTY_EXEC|SQ 已空时收到 load 报告|`io_sq_sqEmpty && (io_ldu_ldin_0_valid \|\| io_ldu_ldin_1_valid \|\| io_ldu_ldin_2_valid)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只定义同拍状态与输入组合，不称之为解除某条历史依赖。|

### 异常、重定向与取消

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|LQ_CANCEL|队列报告取消若干项|`io_lqCancelCnt != 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|取消数量输出有自身语义，不与本拍 redirect 强拼成同事务。|
|LQ_RAW_ROLLBACK_0|报告 store-load 回滚 0|`io_nuke_rollback_0_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_RAW_ROLLBACK_1|报告 store-load 回滚 1|`io_nuke_rollback_1_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_NACK_ROLLBACK|报告非缓存冲突回滚|`io_nack_rollback_0_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_REDIRECT|收到重定向|`io_redirect_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||

### 入口、结果与属性分类

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|LQ_EXEC_0|接收 load 执行报告 0|`io_ldu_ldin_0_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_ATTR_0_mmio|load 执行报告 0 标记PBMT MMIO|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_mmio`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_ATTR_0_nc|load 执行报告 0 标记NC|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_nc`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_ATTR_0_rep_info_full_fwd|load 执行报告 0 报告完整store转发|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_rep_info_full_fwd`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_EXEC_1|接收 load 执行报告 1|`io_ldu_ldin_1_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_ATTR_1_mmio|load 执行报告 1 标记PBMT MMIO|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_mmio`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_ATTR_1_nc|load 执行报告 1 标记NC|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_nc`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_ATTR_1_rep_info_full_fwd|load 执行报告 1 报告完整store转发|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_rep_info_full_fwd`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_EXEC_2|接收 load 执行报告 2|`io_ldu_ldin_2_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_ATTR_2_mmio|load 执行报告 2 标记PBMT MMIO|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_mmio`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_ATTR_2_nc|load 执行报告 2 标记NC|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_nc`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_ATTR_2_rep_info_full_fwd|load 执行报告 2 报告完整store转发|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_rep_info_full_fwd`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_RELEASE|收到 Cache 行释放通知|`io_release_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_REFILL|收到 D 通道唤醒事件|`io_tl_d_channel_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_MMIO_WB|MMIO load结果被接收|`io_ldout_2_valid && io_ldout_2_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_MMIO_BLOCK|MMIO load结果被背压|`io_ldout_2_valid && !io_ldout_2_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|CLASS_LoadQueue_io_ldu_ldin_0_isvec_0|load执行报告口0：标量|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_isvec == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只区分本地有效事件来自标量还是向量；不将公共队列的属性分类代替向量专题。|
|CLASS_LoadQueue_io_ldu_ldin_0_isvec_1|load执行报告口0：向量|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_isvec == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只区分本地有效事件来自标量还是向量；不将公共队列的属性分类代替向量专题。|
|CLASS_LoadQueue_io_ldu_ldin_0_is128bit_0|load执行报告口0：未携带128位访问标志|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_is128bit == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|is128bit是128位访问通路标志，也可来自标量未对齐访问，不等同整条指令的数据宽度。|
|CLASS_LoadQueue_io_ldu_ldin_0_is128bit_1|load执行报告口0：携带128位访问标志|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_is128bit == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|is128bit是128位访问通路标志，也可来自标量未对齐访问，不等同整条指令的数据宽度。|
|CLASS_LoadQueue_io_ldu_ldin_0_mmio_0|load执行报告口0：未标记PBMT MMIO|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_mmio == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|这里的mmio是执行报告中的属性标志；mmio=0不保证最终PMA判定为可缓存，仍可存在PMA MMIO或NC。|
|CLASS_LoadQueue_io_ldu_ldin_0_mmio_1|load执行报告口0：标记PBMT MMIO|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_mmio == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|这里的mmio是执行报告中的属性标志；mmio=0不保证最终PMA判定为可缓存，仍可存在PMA MMIO或NC。|
|CLASS_LoadQueue_io_ldu_ldin_0_nc_0|load执行报告口0：未标记NC|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_nc == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|nc=0只表示未标记NC，仍可能是MMIO或缓存访问；不把它称为已经可缓存。|
|CLASS_LoadQueue_io_ldu_ldin_0_nc_1|load执行报告口0：标记NC|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_nc == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|nc=0只表示未标记NC，仍可能是MMIO或缓存访问；不把它称为已经可缓存。|
|CLASS_LoadQueue_io_ldu_ldin_0_full_fwd_0|load执行报告口0：未报告完整store转发|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_rep_info_full_fwd == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只记录有效执行报告中的完整store转发标志，不凭此认定数据值正确或load已完成。|
|CLASS_LoadQueue_io_ldu_ldin_0_full_fwd_1|load执行报告口0：报告完整store转发|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_rep_info_full_fwd == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只记录有效执行报告中的完整store转发标志，不凭此认定数据值正确或load已完成。|
|CLASS_LoadQueue_io_ldu_ldin_1_isvec_0|load执行报告口1：标量|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_isvec == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只区分本地有效事件来自标量还是向量；不将公共队列的属性分类代替向量专题。|
|CLASS_LoadQueue_io_ldu_ldin_1_isvec_1|load执行报告口1：向量|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_isvec == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只区分本地有效事件来自标量还是向量；不将公共队列的属性分类代替向量专题。|
|CLASS_LoadQueue_io_ldu_ldin_1_is128bit_0|load执行报告口1：未携带128位访问标志|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_is128bit == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|is128bit是128位访问通路标志，也可来自标量未对齐访问，不等同整条指令的数据宽度。|
|CLASS_LoadQueue_io_ldu_ldin_1_is128bit_1|load执行报告口1：携带128位访问标志|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_is128bit == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|is128bit是128位访问通路标志，也可来自标量未对齐访问，不等同整条指令的数据宽度。|
|CLASS_LoadQueue_io_ldu_ldin_1_mmio_0|load执行报告口1：未标记PBMT MMIO|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_mmio == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|这里的mmio是执行报告中的属性标志；mmio=0不保证最终PMA判定为可缓存，仍可存在PMA MMIO或NC。|
|CLASS_LoadQueue_io_ldu_ldin_1_mmio_1|load执行报告口1：标记PBMT MMIO|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_mmio == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|这里的mmio是执行报告中的属性标志；mmio=0不保证最终PMA判定为可缓存，仍可存在PMA MMIO或NC。|
|CLASS_LoadQueue_io_ldu_ldin_1_nc_0|load执行报告口1：未标记NC|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_nc == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|nc=0只表示未标记NC，仍可能是MMIO或缓存访问；不把它称为已经可缓存。|
|CLASS_LoadQueue_io_ldu_ldin_1_nc_1|load执行报告口1：标记NC|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_nc == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|nc=0只表示未标记NC，仍可能是MMIO或缓存访问；不把它称为已经可缓存。|
|CLASS_LoadQueue_io_ldu_ldin_1_full_fwd_0|load执行报告口1：未报告完整store转发|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_rep_info_full_fwd == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只记录有效执行报告中的完整store转发标志，不凭此认定数据值正确或load已完成。|
|CLASS_LoadQueue_io_ldu_ldin_1_full_fwd_1|load执行报告口1：报告完整store转发|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_rep_info_full_fwd == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只记录有效执行报告中的完整store转发标志，不凭此认定数据值正确或load已完成。|
|CLASS_LoadQueue_io_ldu_ldin_2_isvec_0|load执行报告口2：标量|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_isvec == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只区分本地有效事件来自标量还是向量；不将公共队列的属性分类代替向量专题。|
|CLASS_LoadQueue_io_ldu_ldin_2_isvec_1|load执行报告口2：向量|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_isvec == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只区分本地有效事件来自标量还是向量；不将公共队列的属性分类代替向量专题。|
|CLASS_LoadQueue_io_ldu_ldin_2_is128bit_0|load执行报告口2：未携带128位访问标志|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_is128bit == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|is128bit是128位访问通路标志，也可来自标量未对齐访问，不等同整条指令的数据宽度。|
|CLASS_LoadQueue_io_ldu_ldin_2_is128bit_1|load执行报告口2：携带128位访问标志|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_is128bit == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|is128bit是128位访问通路标志，也可来自标量未对齐访问，不等同整条指令的数据宽度。|
|CLASS_LoadQueue_io_ldu_ldin_2_mmio_0|load执行报告口2：未标记PBMT MMIO|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_mmio == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|这里的mmio是执行报告中的属性标志；mmio=0不保证最终PMA判定为可缓存，仍可存在PMA MMIO或NC。|
|CLASS_LoadQueue_io_ldu_ldin_2_mmio_1|load执行报告口2：标记PBMT MMIO|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_mmio == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|这里的mmio是执行报告中的属性标志；mmio=0不保证最终PMA判定为可缓存，仍可存在PMA MMIO或NC。|
|CLASS_LoadQueue_io_ldu_ldin_2_nc_0|load执行报告口2：未标记NC|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_nc == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|nc=0只表示未标记NC，仍可能是MMIO或缓存访问；不把它称为已经可缓存。|
|CLASS_LoadQueue_io_ldu_ldin_2_nc_1|load执行报告口2：标记NC|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_nc == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|nc=0只表示未标记NC，仍可能是MMIO或缓存访问；不把它称为已经可缓存。|
|CLASS_LoadQueue_io_ldu_ldin_2_full_fwd_0|load执行报告口2：未报告完整store转发|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_rep_info_full_fwd == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只记录有效执行报告中的完整store转发标志，不凭此认定数据值正确或load已完成。|
|CLASS_LoadQueue_io_ldu_ldin_2_full_fwd_1|load执行报告口2：报告完整store转发|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_rep_info_full_fwd == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只记录有效执行报告中的完整store转发标志，不凭此认定数据值正确或load已完成。|

### 重放与提示

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|LQ_CAUSE_0_0|load报告口0携带重放原因：较老store地址尚未就绪|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_rep_info_cause_0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LQ_CAUSE_0_1|load报告口0携带重放原因：地址翻译未命中|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_rep_info_cause_1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LQ_CAUSE_0_2|load报告口0携带重放原因：store转发数据尚未就绪|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_rep_info_cause_2`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LQ_CAUSE_0_3|load报告口0携带重放原因：Cache请求需要重试|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_rep_info_cause_3`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LQ_CAUSE_0_4|load报告口0携带重放原因：Cache数据缺失|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_rep_info_cause_4`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LQ_CAUSE_0_5|load报告口0携带重放原因：Cache路预测失败（排除）|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_rep_info_cause_5`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|上游LoadUnit.sv:1870-1889的s3_lrq_sel_rep_cause无位5选择分支；1915及4439使ldin.cause_5恒0。MemBlock按lane直连LsqWrapper，再直连LoadQueue，本配置合法复位后无此有效报告。|
|LQ_CAUSE_0_6|load报告口0携带重放原因：Cache存储体冲突|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_rep_info_cause_6`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LQ_CAUSE_0_7|load报告口0携带重放原因：读读顺序队列拒绝|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_rep_info_cause_7`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LQ_CAUSE_0_8|load报告口0携带重放原因：读写顺序队列拒绝|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_rep_info_cause_8`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LQ_CAUSE_0_9|load报告口0携带重放原因：store与load次序冲突|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_rep_info_cause_9`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LQ_CAUSE_0_10|load报告口0携带重放原因：未对齐缓冲暂时不能接收|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_rep_info_cause_10`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LQ_replay_SEND_0|replay 出口 0 被接收|`io_replay_0_valid && io_replay_0_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_replay_BLOCK_0|replay 出口 0 被背压|`io_replay_0_valid && !io_replay_0_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_CAUSE_1_0|load报告口1携带重放原因：较老store地址尚未就绪|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_rep_info_cause_0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LQ_CAUSE_1_1|load报告口1携带重放原因：地址翻译未命中|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_rep_info_cause_1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LQ_CAUSE_1_2|load报告口1携带重放原因：store转发数据尚未就绪|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_rep_info_cause_2`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LQ_CAUSE_1_3|load报告口1携带重放原因：Cache请求需要重试|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_rep_info_cause_3`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LQ_CAUSE_1_4|load报告口1携带重放原因：Cache数据缺失|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_rep_info_cause_4`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LQ_CAUSE_1_5|load报告口1携带重放原因：Cache路预测失败（排除）|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_rep_info_cause_5`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|上游LoadUnit.sv:1870-1889的s3_lrq_sel_rep_cause无位5选择分支；1915及4439使ldin.cause_5恒0。MemBlock按lane直连LsqWrapper，再直连LoadQueue，本配置合法复位后无此有效报告。|
|LQ_CAUSE_1_6|load报告口1携带重放原因：Cache存储体冲突|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_rep_info_cause_6`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LQ_CAUSE_1_7|load报告口1携带重放原因：读读顺序队列拒绝|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_rep_info_cause_7`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LQ_CAUSE_1_8|load报告口1携带重放原因：读写顺序队列拒绝|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_rep_info_cause_8`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LQ_CAUSE_1_9|load报告口1携带重放原因：store与load次序冲突|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_rep_info_cause_9`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LQ_CAUSE_1_10|load报告口1携带重放原因：未对齐缓冲暂时不能接收|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_rep_info_cause_10`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LQ_replay_SEND_1|replay 出口 1 被接收|`io_replay_1_valid && io_replay_1_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_replay_BLOCK_1|replay 出口 1 被背压|`io_replay_1_valid && !io_replay_1_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_CAUSE_2_0|load报告口2携带重放原因：较老store地址尚未就绪|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_rep_info_cause_0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LQ_CAUSE_2_1|load报告口2携带重放原因：地址翻译未命中|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_rep_info_cause_1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LQ_CAUSE_2_2|load报告口2携带重放原因：store转发数据尚未就绪|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_rep_info_cause_2`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LQ_CAUSE_2_3|load报告口2携带重放原因：Cache请求需要重试|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_rep_info_cause_3`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LQ_CAUSE_2_4|load报告口2携带重放原因：Cache数据缺失|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_rep_info_cause_4`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LQ_CAUSE_2_5|load报告口2携带重放原因：Cache路预测失败（排除）|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_rep_info_cause_5`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|上游LoadUnit.sv:1870-1889的s3_lrq_sel_rep_cause无位5选择分支；1915及4439使ldin.cause_5恒0。MemBlock按lane直连LsqWrapper，再直连LoadQueue，本配置合法复位后无此有效报告。|
|LQ_CAUSE_2_6|load报告口2携带重放原因：Cache存储体冲突|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_rep_info_cause_6`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LQ_CAUSE_2_7|load报告口2携带重放原因：读读顺序队列拒绝|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_rep_info_cause_7`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LQ_CAUSE_2_8|load报告口2携带重放原因：读写顺序队列拒绝|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_rep_info_cause_8`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LQ_CAUSE_2_9|load报告口2携带重放原因：store与load次序冲突|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_rep_info_cause_9`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LQ_CAUSE_2_10|load报告口2携带重放原因：未对齐缓冲暂时不能接收|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_rep_info_cause_10`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LQ_replay_SEND_2|replay 出口 2 被接收|`io_replay_2_valid && io_replay_2_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_replay_BLOCK_2|replay 出口 2 被背压|`io_replay_2_valid && !io_replay_2_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_L2HINT|收到 L2 提示|`io_l2_hint_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_TLBHINT|收到翻译重试提示|`io_tlb_hint_resp_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_TLBHINT_ALL|收到全部翻译重试提示|`io_tlb_hint_resp_valid && io_tlb_hint_resp_bits_replay_all`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|CLASS_LoadQueue_io_replay_0_isvec_0|load重放口0：标量|`io_replay_0_valid && io_replay_0_ready && io_replay_0_bits_isvec == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只区分本地有效事件来自标量还是向量；不将公共队列的属性分类代替向量专题。|
|CLASS_LoadQueue_io_replay_0_isvec_1|load重放口0：向量|`io_replay_0_valid && io_replay_0_ready && io_replay_0_bits_isvec == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只区分本地有效事件来自标量还是向量；不将公共队列的属性分类代替向量专题。|
|CLASS_LoadQueue_io_replay_0_is128bit_0|load重放口0：未携带128位访问标志|`io_replay_0_valid && io_replay_0_ready && io_replay_0_bits_is128bit == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|is128bit是128位访问通路标志，也可来自标量未对齐访问，不等同整条指令的数据宽度。|
|CLASS_LoadQueue_io_replay_0_is128bit_1|load重放口0：携带128位访问标志|`io_replay_0_valid && io_replay_0_ready && io_replay_0_bits_is128bit == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|is128bit是128位访问通路标志，也可来自标量未对齐访问，不等同整条指令的数据宽度。|
|CLASS_LoadQueue_io_replay_1_isvec_0|load重放口1：标量|`io_replay_1_valid && io_replay_1_ready && io_replay_1_bits_isvec == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只区分本地有效事件来自标量还是向量；不将公共队列的属性分类代替向量专题。|
|CLASS_LoadQueue_io_replay_1_isvec_1|load重放口1：向量|`io_replay_1_valid && io_replay_1_ready && io_replay_1_bits_isvec == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只区分本地有效事件来自标量还是向量；不将公共队列的属性分类代替向量专题。|
|CLASS_LoadQueue_io_replay_1_is128bit_0|load重放口1：未携带128位访问标志|`io_replay_1_valid && io_replay_1_ready && io_replay_1_bits_is128bit == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|is128bit是128位访问通路标志，也可来自标量未对齐访问，不等同整条指令的数据宽度。|
|CLASS_LoadQueue_io_replay_1_is128bit_1|load重放口1：携带128位访问标志|`io_replay_1_valid && io_replay_1_ready && io_replay_1_bits_is128bit == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|is128bit是128位访问通路标志，也可来自标量未对齐访问，不等同整条指令的数据宽度。|
|CLASS_LoadQueue_io_replay_2_isvec_0|load重放口2：标量|`io_replay_2_valid && io_replay_2_ready && io_replay_2_bits_isvec == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只区分本地有效事件来自标量还是向量；不将公共队列的属性分类代替向量专题。|
|CLASS_LoadQueue_io_replay_2_isvec_1|load重放口2：向量|`io_replay_2_valid && io_replay_2_ready && io_replay_2_bits_isvec == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只区分本地有效事件来自标量还是向量；不将公共队列的属性分类代替向量专题。|
|CLASS_LoadQueue_io_replay_2_is128bit_0|load重放口2：未携带128位访问标志|`io_replay_2_valid && io_replay_2_ready && io_replay_2_bits_is128bit == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|is128bit是128位访问通路标志，也可来自标量未对齐访问，不等同整条指令的数据宽度。|
|CLASS_LoadQueue_io_replay_2_is128bit_1|load重放口2：携带128位访问标志|`io_replay_2_valid && io_replay_2_ready && io_replay_2_bits_is128bit == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|is128bit是128位访问通路标志，也可来自标量未对齐访问，不等同整条指令的数据宽度。|

### 依赖、顺序与转发查询

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|LQ_stld_QUERY_0|stld 顺序查询 0 被接收|`io_ldu_stld_nuke_query_0_req_valid && io_ldu_stld_nuke_query_0_req_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_stld_BLOCK_0|stld 顺序查询 0 被背压|`io_ldu_stld_nuke_query_0_req_valid && !io_ldu_stld_nuke_query_0_req_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_ldld_QUERY_0|ldld 顺序查询 0 被接收|`io_ldu_ldld_nuke_query_0_req_valid && io_ldu_ldld_nuke_query_0_req_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_ldld_BLOCK_0|ldld 顺序查询 0 被背压|`io_ldu_ldld_nuke_query_0_req_valid && !io_ldu_ldld_nuke_query_0_req_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_RAR_REPORT_0|读读查询 0 返回重取指令标志|`io_ldu_ldld_nuke_query_0_resp_valid && io_ldu_ldld_nuke_query_0_resp_bits_rep_frm_fetch`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_stld_QUERY_1|stld 顺序查询 1 被接收|`io_ldu_stld_nuke_query_1_req_valid && io_ldu_stld_nuke_query_1_req_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_stld_BLOCK_1|stld 顺序查询 1 被背压|`io_ldu_stld_nuke_query_1_req_valid && !io_ldu_stld_nuke_query_1_req_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_ldld_QUERY_1|ldld 顺序查询 1 被接收|`io_ldu_ldld_nuke_query_1_req_valid && io_ldu_ldld_nuke_query_1_req_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_ldld_BLOCK_1|ldld 顺序查询 1 被背压|`io_ldu_ldld_nuke_query_1_req_valid && !io_ldu_ldld_nuke_query_1_req_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_RAR_REPORT_1|读读查询 1 返回重取指令标志|`io_ldu_ldld_nuke_query_1_resp_valid && io_ldu_ldld_nuke_query_1_resp_bits_rep_frm_fetch`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_stld_QUERY_2|stld 顺序查询 2 被接收|`io_ldu_stld_nuke_query_2_req_valid && io_ldu_stld_nuke_query_2_req_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_stld_BLOCK_2|stld 顺序查询 2 被背压|`io_ldu_stld_nuke_query_2_req_valid && !io_ldu_stld_nuke_query_2_req_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_ldld_QUERY_2|ldld 顺序查询 2 被接收|`io_ldu_ldld_nuke_query_2_req_valid && io_ldu_ldld_nuke_query_2_req_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_ldld_BLOCK_2|ldld 顺序查询 2 被背压|`io_ldu_ldld_nuke_query_2_req_valid && !io_ldu_ldld_nuke_query_2_req_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_RAR_REPORT_2|读读查询 2 返回重取指令标志|`io_ldu_ldld_nuke_query_2_resp_valid && io_ldu_ldld_nuke_query_2_resp_bits_rep_frm_fetch`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||

### 非缓存与缓存维护

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|LQ_ncOut_SEND_0|ncOut 出口 0 被接收|`io_ncOut_0_valid && io_ncOut_0_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_ncOut_BLOCK_0|ncOut 出口 0 被背压|`io_ncOut_0_valid && !io_ncOut_0_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_ncOut_SEND_1|ncOut 出口 1 被接收|`io_ncOut_1_valid && io_ncOut_1_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_ncOut_BLOCK_1|ncOut 出口 1 被背压|`io_ncOut_1_valid && !io_ncOut_1_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_ncOut_SEND_2|ncOut 出口 2 被接收|`io_ncOut_2_valid && io_ncOut_2_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_ncOut_BLOCK_2|ncOut 出口 2 被背压|`io_ncOut_2_valid && !io_ncOut_2_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_UC_REQ_1|非缓存请求被接收|`io_uncache_req_valid && io_uncache_req_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_UC_REQ_0|非缓存请求被背压|`io_uncache_req_valid && !io_uncache_req_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_UC_NC0|接收nc属性为0的非缓存请求|`io_uncache_req_valid && io_uncache_req_ready && io_uncache_req_bits_nc == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_UC_NC1|接收nc属性为1的非缓存请求|`io_uncache_req_valid && io_uncache_req_ready && io_uncache_req_bits_nc == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_UC_ID|收到非缓存ID映射|`io_uncache_idResp_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_UC_RESP|收到非缓存响应|`io_uncache_resp_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_UC_denied|非缓存响应带denied|`io_uncache_resp_valid && io_uncache_resp_bits_denied`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|LQ_UC_corrupt|非缓存响应带corrupt|`io_uncache_resp_valid && io_uncache_resp_bits_corrupt`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|CLASS_LoadQueue_io_ncOut_0_isvec_0|非缓存load返回口0：标量|`io_ncOut_0_valid && io_ncOut_0_ready && io_ncOut_0_bits_isvec == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只区分本地有效事件来自标量还是向量；不将公共队列的属性分类代替向量专题。|
|CLASS_LoadQueue_io_ncOut_0_isvec_1|非缓存load返回口0：向量（排除）|`io_ncOut_0_valid && io_ncOut_0_ready && io_ncOut_0_bits_isvec == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|LoadUnit.scala:1229向量uncache置访问故障、1350标量PBMT-NC未对齐置异常，LoadQueueUncache.scala:362–365排除异常后才建项。is128bit由向量128位或未对齐通路置位（LoadUnit.scala:606、731–734）。；排除原因：当前合法MemBlock流程不支持向量非缓存load；标量NC未对齐访问报告异常，不会建立ncOut返回。当前ncOut可到达的isvec/is128bit均为0；保留实际端口但不计正向分母。|
|CLASS_LoadQueue_io_ncOut_0_is128bit_0|非缓存load返回口0：未携带128位访问标志|`io_ncOut_0_valid && io_ncOut_0_ready && io_ncOut_0_bits_is128bit == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|is128bit是128位访问通路标志，也可来自标量未对齐访问，不等同整条指令的数据宽度。|
|CLASS_LoadQueue_io_ncOut_0_is128bit_1|非缓存load返回口0：携带128位访问标志（排除）|`io_ncOut_0_valid && io_ncOut_0_ready && io_ncOut_0_bits_is128bit == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|LoadUnit.scala:1229向量uncache置访问故障、1350标量PBMT-NC未对齐置异常，LoadQueueUncache.scala:362–365排除异常后才建项。is128bit由向量128位或未对齐通路置位（LoadUnit.scala:606、731–734）。；排除原因：当前合法MemBlock流程不支持向量非缓存load；标量NC未对齐访问报告异常，不会建立ncOut返回。当前ncOut可到达的isvec/is128bit均为0；保留实际端口但不计正向分母。|
|CLASS_LoadQueue_io_ncOut_1_isvec_0|非缓存load返回口1：标量|`io_ncOut_1_valid && io_ncOut_1_ready && io_ncOut_1_bits_isvec == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只区分本地有效事件来自标量还是向量；不将公共队列的属性分类代替向量专题。|
|CLASS_LoadQueue_io_ncOut_1_isvec_1|非缓存load返回口1：向量（排除）|`io_ncOut_1_valid && io_ncOut_1_ready && io_ncOut_1_bits_isvec == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|LoadUnit.scala:1229向量uncache置访问故障、1350标量PBMT-NC未对齐置异常，LoadQueueUncache.scala:362–365排除异常后才建项。is128bit由向量128位或未对齐通路置位（LoadUnit.scala:606、731–734）。；排除原因：当前合法MemBlock流程不支持向量非缓存load；标量NC未对齐访问报告异常，不会建立ncOut返回。当前ncOut可到达的isvec/is128bit均为0；保留实际端口但不计正向分母。|
|CLASS_LoadQueue_io_ncOut_1_is128bit_0|非缓存load返回口1：未携带128位访问标志|`io_ncOut_1_valid && io_ncOut_1_ready && io_ncOut_1_bits_is128bit == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|is128bit是128位访问通路标志，也可来自标量未对齐访问，不等同整条指令的数据宽度。|
|CLASS_LoadQueue_io_ncOut_1_is128bit_1|非缓存load返回口1：携带128位访问标志（排除）|`io_ncOut_1_valid && io_ncOut_1_ready && io_ncOut_1_bits_is128bit == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|LoadUnit.scala:1229向量uncache置访问故障、1350标量PBMT-NC未对齐置异常，LoadQueueUncache.scala:362–365排除异常后才建项。is128bit由向量128位或未对齐通路置位（LoadUnit.scala:606、731–734）。；排除原因：当前合法MemBlock流程不支持向量非缓存load；标量NC未对齐访问报告异常，不会建立ncOut返回。当前ncOut可到达的isvec/is128bit均为0；保留实际端口但不计正向分母。|
|CLASS_LoadQueue_io_ncOut_2_isvec_0|非缓存load返回口2：标量|`io_ncOut_2_valid && io_ncOut_2_ready && io_ncOut_2_bits_isvec == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只区分本地有效事件来自标量还是向量；不将公共队列的属性分类代替向量专题。|
|CLASS_LoadQueue_io_ncOut_2_isvec_1|非缓存load返回口2：向量（排除）|`io_ncOut_2_valid && io_ncOut_2_ready && io_ncOut_2_bits_isvec == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|LoadUnit.scala:1229向量uncache置访问故障、1350标量PBMT-NC未对齐置异常，LoadQueueUncache.scala:362–365排除异常后才建项。is128bit由向量128位或未对齐通路置位（LoadUnit.scala:606、731–734）。；排除原因：当前合法MemBlock流程不支持向量非缓存load；标量NC未对齐访问报告异常，不会建立ncOut返回。当前ncOut可到达的isvec/is128bit均为0；保留实际端口但不计正向分母。|
|CLASS_LoadQueue_io_ncOut_2_is128bit_0|非缓存load返回口2：未携带128位访问标志|`io_ncOut_2_valid && io_ncOut_2_ready && io_ncOut_2_bits_is128bit == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|is128bit是128位访问通路标志，也可来自标量未对齐访问，不等同整条指令的数据宽度。|
|CLASS_LoadQueue_io_ncOut_2_is128bit_1|非缓存load返回口2：携带128位访问标志（排除）|`io_ncOut_2_valid && io_ncOut_2_ready && io_ncOut_2_bits_is128bit == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|LoadUnit.scala:1229向量uncache置访问故障、1350标量PBMT-NC未对齐置异常，LoadQueueUncache.scala:362–365排除异常后才建项。is128bit由向量128位或未对齐通路置位（LoadUnit.scala:606、731–734）。；排除原因：当前合法MemBlock流程不支持向量非缓存load；标量NC未对齐访问报告异常，不会建立ncOut返回。当前ncOut可到达的isvec/is128bit均为0；保留实际端口但不计正向分母。|
|CLASS_LoadQueue_io_uncache_req_nc_0|Uncache请求：未标记NC|`io_uncache_req_valid && io_uncache_req_ready && io_uncache_req_bits_nc == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|nc=0只表示未标记NC，仍可能是MMIO或缓存访问；不把它称为已经可缓存。|
|CLASS_LoadQueue_io_uncache_req_nc_1|Uncache请求：标记NC|`io_uncache_req_valid && io_uncache_req_ready && io_uncache_req_bits_nc == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|nc=0只表示未标记NC，仍可能是MMIO或缓存访问；不把它称为已经可缓存。|

## 合法性、裁剪与排除项

这是用户明确增加的二级边界例外，只观察LoadQueue自身端口，不展开其内部RAR/RAW/replay队列。enq.needAlloc/canAccept/resp、ldin.ready、lqFull/lq_rep_full及loadMisalignFull被裁剪。仅保留ldout_2；无ROB lcommit输入。exceptionAddr没有有效位，不按裸地址生成异常命中仓。

## 编码证据与端口核对

操作编码：`src/main/scala/xiangshan/package.scala:531–644`；Cache命令编码：`src/main/scala/xiangshan/cache/CacheConstants.scala:27–57`；重放原因：`src/main/scala/xiangshan/mem/lsqueue/LoadQueueReplay.scala:37–77`；异常编码：`src/main/scala/xiangshan/package.scala:825–848`。

异常位对应：3=断点，4=load地址未对齐，5=load访问故障，6=store地址未对齐，7=store访问故障，13=load页故障，15=store页故障，19=硬件错误，21=load客户机页故障，23=store客户机页故障。分类只使用该模块实际存在的位。CBO下游命令CLEAN=0、FLUSH=1、INVAL=2，依据StoreQueue.scala:844取fuOpType低两位。

<details><summary>本表引用的真实端口、方向和位宽</summary>

|端口|方向（相对本模块）|位宽|
|---|---|---|
|`io_enq_req_0_valid`|输入|`1`|
|`io_enq_req_1_valid`|输入|`1`|
|`io_enq_req_2_valid`|输入|`1`|
|`io_enq_req_3_valid`|输入|`1`|
|`io_enq_req_4_valid`|输入|`1`|
|`io_enq_req_5_valid`|输入|`1`|
|`io_l2_hint_valid`|输入|`1`|
|`io_ldout_2_ready`|输入|`1`|
|`io_ldout_2_valid`|输出|`1`|
|`io_ldu_ldin_0_bits_is128bit`|输入|`1`|
|`io_ldu_ldin_0_bits_isvec`|输入|`1`|
|`io_ldu_ldin_0_bits_mmio`|输入|`1`|
|`io_ldu_ldin_0_bits_nc`|输入|`1`|
|`io_ldu_ldin_0_bits_rep_info_cause_0`|输入|`1`|
|`io_ldu_ldin_0_bits_rep_info_cause_1`|输入|`1`|
|`io_ldu_ldin_0_bits_rep_info_cause_10`|输入|`1`|
|`io_ldu_ldin_0_bits_rep_info_cause_2`|输入|`1`|
|`io_ldu_ldin_0_bits_rep_info_cause_3`|输入|`1`|
|`io_ldu_ldin_0_bits_rep_info_cause_4`|输入|`1`|
|`io_ldu_ldin_0_bits_rep_info_cause_5`|输入|`1`|
|`io_ldu_ldin_0_bits_rep_info_cause_6`|输入|`1`|
|`io_ldu_ldin_0_bits_rep_info_cause_7`|输入|`1`|
|`io_ldu_ldin_0_bits_rep_info_cause_8`|输入|`1`|
|`io_ldu_ldin_0_bits_rep_info_cause_9`|输入|`1`|
|`io_ldu_ldin_0_bits_rep_info_full_fwd`|输入|`1`|
|`io_ldu_ldin_0_valid`|输入|`1`|
|`io_ldu_ldin_1_bits_is128bit`|输入|`1`|
|`io_ldu_ldin_1_bits_isvec`|输入|`1`|
|`io_ldu_ldin_1_bits_mmio`|输入|`1`|
|`io_ldu_ldin_1_bits_nc`|输入|`1`|
|`io_ldu_ldin_1_bits_rep_info_cause_0`|输入|`1`|
|`io_ldu_ldin_1_bits_rep_info_cause_1`|输入|`1`|
|`io_ldu_ldin_1_bits_rep_info_cause_10`|输入|`1`|
|`io_ldu_ldin_1_bits_rep_info_cause_2`|输入|`1`|
|`io_ldu_ldin_1_bits_rep_info_cause_3`|输入|`1`|
|`io_ldu_ldin_1_bits_rep_info_cause_4`|输入|`1`|
|`io_ldu_ldin_1_bits_rep_info_cause_5`|输入|`1`|
|`io_ldu_ldin_1_bits_rep_info_cause_6`|输入|`1`|
|`io_ldu_ldin_1_bits_rep_info_cause_7`|输入|`1`|
|`io_ldu_ldin_1_bits_rep_info_cause_8`|输入|`1`|
|`io_ldu_ldin_1_bits_rep_info_cause_9`|输入|`1`|
|`io_ldu_ldin_1_bits_rep_info_full_fwd`|输入|`1`|
|`io_ldu_ldin_1_valid`|输入|`1`|
|`io_ldu_ldin_2_bits_is128bit`|输入|`1`|
|`io_ldu_ldin_2_bits_isvec`|输入|`1`|
|`io_ldu_ldin_2_bits_mmio`|输入|`1`|
|`io_ldu_ldin_2_bits_nc`|输入|`1`|
|`io_ldu_ldin_2_bits_rep_info_cause_0`|输入|`1`|
|`io_ldu_ldin_2_bits_rep_info_cause_1`|输入|`1`|
|`io_ldu_ldin_2_bits_rep_info_cause_10`|输入|`1`|
|`io_ldu_ldin_2_bits_rep_info_cause_2`|输入|`1`|
|`io_ldu_ldin_2_bits_rep_info_cause_3`|输入|`1`|
|`io_ldu_ldin_2_bits_rep_info_cause_4`|输入|`1`|
|`io_ldu_ldin_2_bits_rep_info_cause_5`|输入|`1`|
|`io_ldu_ldin_2_bits_rep_info_cause_6`|输入|`1`|
|`io_ldu_ldin_2_bits_rep_info_cause_7`|输入|`1`|
|`io_ldu_ldin_2_bits_rep_info_cause_8`|输入|`1`|
|`io_ldu_ldin_2_bits_rep_info_cause_9`|输入|`1`|
|`io_ldu_ldin_2_bits_rep_info_full_fwd`|输入|`1`|
|`io_ldu_ldin_2_valid`|输入|`1`|
|`io_ldu_ldld_nuke_query_0_req_ready`|输出|`1`|
|`io_ldu_ldld_nuke_query_0_req_valid`|输入|`1`|
|`io_ldu_ldld_nuke_query_0_resp_bits_rep_frm_fetch`|输出|`1`|
|`io_ldu_ldld_nuke_query_0_resp_valid`|输出|`1`|
|`io_ldu_ldld_nuke_query_1_req_ready`|输出|`1`|
|`io_ldu_ldld_nuke_query_1_req_valid`|输入|`1`|
|`io_ldu_ldld_nuke_query_1_resp_bits_rep_frm_fetch`|输出|`1`|
|`io_ldu_ldld_nuke_query_1_resp_valid`|输出|`1`|
|`io_ldu_ldld_nuke_query_2_req_ready`|输出|`1`|
|`io_ldu_ldld_nuke_query_2_req_valid`|输入|`1`|
|`io_ldu_ldld_nuke_query_2_resp_bits_rep_frm_fetch`|输出|`1`|
|`io_ldu_ldld_nuke_query_2_resp_valid`|输出|`1`|
|`io_ldu_stld_nuke_query_0_req_ready`|输出|`1`|
|`io_ldu_stld_nuke_query_0_req_valid`|输入|`1`|
|`io_ldu_stld_nuke_query_1_req_ready`|输出|`1`|
|`io_ldu_stld_nuke_query_1_req_valid`|输入|`1`|
|`io_ldu_stld_nuke_query_2_req_ready`|输出|`1`|
|`io_ldu_stld_nuke_query_2_req_valid`|输入|`1`|
|`io_lqCancelCnt`|输出|`[6:0]`|
|`io_lqDeq`|输出|`[3:0]`|
|`io_lqEmpty`|输出|`1`|
|`io_nack_rollback_0_valid`|输出|`1`|
|`io_ncOut_0_bits_is128bit`|输出|`1`|
|`io_ncOut_0_bits_isvec`|输出|`1`|
|`io_ncOut_0_ready`|输入|`1`|
|`io_ncOut_0_valid`|输出|`1`|
|`io_ncOut_1_bits_is128bit`|输出|`1`|
|`io_ncOut_1_bits_isvec`|输出|`1`|
|`io_ncOut_1_ready`|输入|`1`|
|`io_ncOut_1_valid`|输出|`1`|
|`io_ncOut_2_bits_is128bit`|输出|`1`|
|`io_ncOut_2_bits_isvec`|输出|`1`|
|`io_ncOut_2_ready`|输入|`1`|
|`io_ncOut_2_valid`|输出|`1`|
|`io_nuke_rollback_0_valid`|输出|`1`|
|`io_nuke_rollback_1_valid`|输出|`1`|
|`io_redirect_valid`|输入|`1`|
|`io_release_valid`|输入|`1`|
|`io_replay_0_bits_is128bit`|输出|`1`|
|`io_replay_0_bits_isvec`|输出|`1`|
|`io_replay_0_ready`|输入|`1`|
|`io_replay_0_valid`|输出|`1`|
|`io_replay_1_bits_is128bit`|输出|`1`|
|`io_replay_1_bits_isvec`|输出|`1`|
|`io_replay_1_ready`|输入|`1`|
|`io_replay_1_valid`|输出|`1`|
|`io_replay_2_bits_is128bit`|输出|`1`|
|`io_replay_2_bits_isvec`|输出|`1`|
|`io_replay_2_ready`|输入|`1`|
|`io_replay_2_valid`|输出|`1`|
|`io_sq_sqEmpty`|输入|`1`|
|`io_sta_storeAddrIn_0_valid`|输入|`1`|
|`io_sta_storeAddrIn_1_valid`|输入|`1`|
|`io_std_storeDataIn_0_valid`|输入|`1`|
|`io_std_storeDataIn_1_valid`|输入|`1`|
|`io_tl_d_channel_valid`|输入|`1`|
|`io_tlb_hint_resp_bits_replay_all`|输入|`1`|
|`io_tlb_hint_resp_valid`|输入|`1`|
|`io_uncache_idResp_valid`|输入|`1`|
|`io_uncache_req_bits_nc`|输出|`1`|
|`io_uncache_req_ready`|输入|`1`|
|`io_uncache_req_valid`|输出|`1`|
|`io_uncache_resp_bits_corrupt`|输入|`1`|
|`io_uncache_resp_bits_denied`|输入|`1`|
|`io_uncache_resp_valid`|输入|`1`|
|`io_vecFeedback_0_bits_feedback_0`|输入|`1`|
|`io_vecFeedback_0_valid`|输入|`1`|
|`io_vecFeedback_1_bits_feedback_0`|输入|`1`|
|`io_vecFeedback_1_valid`|输入|`1`|

</details>

## 核验状态

已静态核对本表全部端口与当前生成RTL声明，正式条件无历史算子、内部寄存器、二级以下端口、模板索引或省略写法。所有lane与关键合法值在 `../scalar_catalog.json` 中逐条展开。本次没有仿真或覆盖模型实现；本模块独立静态review已完成，发现项与依据见 [公共队列组复查记录](../module_review_common_queues.md)。相关修正已合并到正式 `scalar_catalog.json`，并经过最终树独立复查。

## 本轮独立复查补充

向量反馈中的 `feedback_0` 是FLUSH清理标志，不是Cache命中。StoreQueue实际还保留 `feedback_1` 提交标志；LoadQueue没有该端口。出队数量是寄存后的报告，禁止与当前队首属性强行拼成同一批事务。

当前合法配置不支持向量非缓存load返回，也不支持标量NC未对齐返回；对应 `ncOut` 的isvec=1、is128bit=1分类保留为排除项。有效执行报告本身仍可能携带这些属性，不能连带排除ldin或replay分类。

## 独立复查与统一采样门控

本文件的正式条件在 `MemBlock.clock` 上升沿更新前采样；`MemBlock.reset==0` 且当前观察实例的 `reset==0`，参与表达式的端口没有 X/Z 时才记录。多实例分别采集，当前 IO 事件不解释为未记录的历史过程。

[本模块独立复查记录](../module_review_common_queues.md)。当前有效/排除条目以正式 catalog 和最终汇总为准；复查记录中的数量保留各轮核验时点。
