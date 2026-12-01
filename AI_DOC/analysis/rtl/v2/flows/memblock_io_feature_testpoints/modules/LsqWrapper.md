# LsqWrapper IO层面功能特性

版本：V2；日期：2026-11-29；本次静态核验工作树HEAD为 `15101253e2874df71a3e8590d930a901d778a4d4`，不将其冒充为RTL生成时提交。

## 职责与分析边界

汇集load/store队列外部接口，包括分配、执行回填、依赖查询、顺序检查、重放、已提交store排出及非缓存交互。

- Scala主要来源：`src/main/scala/xiangshan/mem/lsqueue/LSQWrapper.scala:67`。
- Verilog准则：`build/rtl/LsqWrapper.sv`；SHA-256：`3ff28de5b021e0d28c336704c5a03b77f3f583ab2af79ab657b6a04886fbb60e`。
- 实际实例：`MemBlock.inner_lsq`。
- 端口与父级接线：`../rtl_inventory.json`、`../rtl_bindings.json`。

## 条件与采样约定

所有正式条件仅组合本模块当前IO，在MemBlock时钟沿观察更新前端口，仅在顶层MemBlock reset及当前观察模块自身reset均为0时采集，并排除未知值。`valid && ready`只在真实ready存在时表示接收，无ready通道只以valid表示出现。各行是独立场景，属于同一功能的一组属性可共享仓，但不同lane或合法编码均已展开成独立条目。数据正确、顺序正确和异常优先级属于预期检查，不作为条件命中门控。

转发响应等跨拍、无响应有效位的场景不使用历史状态或内部寄存器补充条件，也不将本拍请求配旧响应。不能由当前IO组合证明的原拆分已收紧为查询输入或有明确valid的后级报告。

## 按接口功能分组的特性与完整条件

### 分配与地址／数据／掩码回填

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|LSQ-01_01_0_0_0|分配入口0提出load队列项申请|`io_enq_req_0_valid && io_enq_needAlloc_0[0]`|分配的 LQ/SQ 索引与原指令一致。|needAlloc[0]选择LQ、needAlloc[1]选择SQ；只记录有效分配申请，redirect可能取消申请，不能直接称为完成分配。当前RTL没有enq.canAccept端口。|
|LSQ-01_01_1_0_0|分配入口1提出load队列项申请|`io_enq_req_1_valid && io_enq_needAlloc_1[0]`|分配的 LQ/SQ 索引与原指令一致。|needAlloc[0]选择LQ、needAlloc[1]选择SQ；只记录有效分配申请，redirect可能取消申请，不能直接称为完成分配。当前RTL没有enq.canAccept端口。|
|LSQ-01_01_2_0_0|分配入口2提出load队列项申请|`io_enq_req_2_valid && io_enq_needAlloc_2[0]`|分配的 LQ/SQ 索引与原指令一致。|needAlloc[0]选择LQ、needAlloc[1]选择SQ；只记录有效分配申请，redirect可能取消申请，不能直接称为完成分配。当前RTL没有enq.canAccept端口。|
|LSQ-01_01_3_0_0|分配入口3提出load队列项申请|`io_enq_req_3_valid && io_enq_needAlloc_3[0]`|分配的 LQ/SQ 索引与原指令一致。|needAlloc[0]选择LQ、needAlloc[1]选择SQ；只记录有效分配申请，redirect可能取消申请，不能直接称为完成分配。当前RTL没有enq.canAccept端口。|
|LSQ-01_01_4_0_0|分配入口4提出load队列项申请|`io_enq_req_4_valid && io_enq_needAlloc_4[0]`|分配的 LQ/SQ 索引与原指令一致。|needAlloc[0]选择LQ、needAlloc[1]选择SQ；只记录有效分配申请，redirect可能取消申请，不能直接称为完成分配。当前RTL没有enq.canAccept端口。|
|LSQ-01_01_5_0_0|分配入口5提出load队列项申请|`io_enq_req_5_valid && io_enq_needAlloc_5[0]`|分配的 LQ/SQ 索引与原指令一致。|needAlloc[0]选择LQ、needAlloc[1]选择SQ；只记录有效分配申请，redirect可能取消申请，不能直接称为完成分配。当前RTL没有enq.canAccept端口。|
|LSQ-01_02_0_0_0|分配入口0提出store队列项申请|`io_enq_req_0_valid && io_enq_needAlloc_0[1]`|分配的 LQ/SQ 索引与原指令一致。|needAlloc[0]选择LQ、needAlloc[1]选择SQ；只记录有效分配申请，redirect可能取消申请，不能直接称为完成分配。当前RTL没有enq.canAccept端口。|
|LSQ-01_02_1_0_0|分配入口1提出store队列项申请|`io_enq_req_1_valid && io_enq_needAlloc_1[1]`|分配的 LQ/SQ 索引与原指令一致。|needAlloc[0]选择LQ、needAlloc[1]选择SQ；只记录有效分配申请，redirect可能取消申请，不能直接称为完成分配。当前RTL没有enq.canAccept端口。|
|LSQ-01_02_2_0_0|分配入口2提出store队列项申请|`io_enq_req_2_valid && io_enq_needAlloc_2[1]`|分配的 LQ/SQ 索引与原指令一致。|needAlloc[0]选择LQ、needAlloc[1]选择SQ；只记录有效分配申请，redirect可能取消申请，不能直接称为完成分配。当前RTL没有enq.canAccept端口。|
|LSQ-01_02_3_0_0|分配入口3提出store队列项申请|`io_enq_req_3_valid && io_enq_needAlloc_3[1]`|分配的 LQ/SQ 索引与原指令一致。|needAlloc[0]选择LQ、needAlloc[1]选择SQ；只记录有效分配申请，redirect可能取消申请，不能直接称为完成分配。当前RTL没有enq.canAccept端口。|
|LSQ-01_02_4_0_0|分配入口4提出store队列项申请|`io_enq_req_4_valid && io_enq_needAlloc_4[1]`|分配的 LQ/SQ 索引与原指令一致。|needAlloc[0]选择LQ、needAlloc[1]选择SQ；只记录有效分配申请，redirect可能取消申请，不能直接称为完成分配。当前RTL没有enq.canAccept端口。|
|LSQ-01_02_5_0_0|分配入口5提出store队列项申请|`io_enq_req_5_valid && io_enq_needAlloc_5[1]`|分配的 LQ/SQ 索引与原指令一致。|needAlloc[0]选择LQ、needAlloc[1]选择SQ；只记录有效分配申请，redirect可能取消申请，不能直接称为完成分配。当前RTL没有enq.canAccept端口。|
|LSQ-02|同拍至少两路提出队列分配申请|`(io_enq_req_0_valid && (\|io_enq_needAlloc_0) && io_enq_req_1_valid && (\|io_enq_needAlloc_1)) \|\| (io_enq_req_0_valid && (\|io_enq_needAlloc_0) && io_enq_req_2_valid && (\|io_enq_needAlloc_2)) \|\| (io_enq_req_0_valid && (\|io_enq_needAlloc_0) && io_enq_req_3_valid && (\|io_enq_needAlloc_3)) \|\| (io_enq_req_0_valid && (\|io_enq_needAlloc_0) && io_enq_req_4_valid && (\|io_enq_needAlloc_4)) \|\| (io_enq_req_0_valid && (\|io_enq_needAlloc_0) && io_enq_req_5_valid && (\|io_enq_needAlloc_5)) \|\| (io_enq_req_1_valid && (\|io_enq_needAlloc_1) && io_enq_req_2_valid && (\|io_enq_needAlloc_2)) \|\| (io_enq_req_1_valid && (\|io_enq_needAlloc_1) && io_enq_req_3_valid && (\|io_enq_needAlloc_3)) \|\| (io_enq_req_1_valid && (\|io_enq_needAlloc_1) && io_enq_req_4_valid && (\|io_enq_needAlloc_4)) \|\| (io_enq_req_1_valid && (\|io_enq_needAlloc_1) && io_enq_req_5_valid && (\|io_enq_needAlloc_5)) \|\| (io_enq_req_2_valid && (\|io_enq_needAlloc_2) && io_enq_req_3_valid && (\|io_enq_needAlloc_3)) \|\| (io_enq_req_2_valid && (\|io_enq_needAlloc_2) && io_enq_req_4_valid && (\|io_enq_needAlloc_4)) \|\| (io_enq_req_2_valid && (\|io_enq_needAlloc_2) && io_enq_req_5_valid && (\|io_enq_needAlloc_5)) \|\| (io_enq_req_3_valid && (\|io_enq_needAlloc_3) && io_enq_req_4_valid && (\|io_enq_needAlloc_4)) \|\| (io_enq_req_3_valid && (\|io_enq_needAlloc_3) && io_enq_req_5_valid && (\|io_enq_needAlloc_5)) \|\| (io_enq_req_4_valid && (\|io_enq_needAlloc_4) && io_enq_req_5_valid && (\|io_enq_needAlloc_5))`|多槽分配无冲突。|每路valid与自身needAlloc非零同时成立；不声称redirect下仍完成实际分配。|
|LSQ-05_01_0_0_0|接收store地址回填口0报告|`io_sta_storeAddrIn_0_valid`|store 分离通路按 SQ 身份归并。|索引已按实际端口逐项展开，三个独立事件；各自 payload 用自己的 valid。|
|LSQ-05_01_1_0_0|接收store地址回填口1报告|`io_sta_storeAddrIn_1_valid`|store 分离通路按 SQ 身份归并。|索引已按实际端口逐项展开，三个独立事件；各自 payload 用自己的 valid。|
|LSQ-05_02_0_0_0|接收store字节掩码回填口0报告|`io_sta_storeMaskIn_0_valid`|store 分离通路按 SQ 身份归并。|索引已按实际端口逐项展开，三个独立事件；各自 payload 用自己的 valid。|
|LSQ-05_02_1_0_0|接收store字节掩码回填口1报告|`io_sta_storeMaskIn_1_valid`|store 分离通路按 SQ 身份归并。|索引已按实际端口逐项展开，三个独立事件；各自 payload 用自己的 valid。|
|LSQ-05_03_0_0_0|接收store数据回填口0报告|`io_std_storeDataIn_0_valid`|store 分离通路按 SQ 身份归并。|索引已按实际端口逐项展开，三个独立事件；各自 payload 用自己的 valid。|
|LSQ-05_03_1_0_0|接收store数据回填口1报告|`io_std_storeDataIn_1_valid`|store 分离通路按 SQ 身份归并。|索引已按实际端口逐项展开，三个独立事件；各自 payload 用自己的 valid。|

### 入口、结果与属性分类

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|LSQ-03_01_0_0_0|接收 load 执行报告|`io_ldu_ldin_0_valid`|数据/原因归属正确。|索引已按实际端口逐项展开；当前没有 ldin.ready；按 `io_ldu_ldin_0_bits_mmio`、`io_ldu_ldin_0_bits_nc` 或对应端口分类。|
|LSQ-03_01_1_0_0|接收 load 执行报告|`io_ldu_ldin_1_valid`|数据/原因归属正确。|索引已按实际端口逐项展开；当前没有 ldin.ready；按 `io_ldu_ldin_0_bits_mmio`、`io_ldu_ldin_0_bits_nc` 或对应端口分类。|
|LSQ-03_01_2_0_0|接收 load 执行报告|`io_ldu_ldin_2_valid`|数据/原因归属正确。|索引已按实际端口逐项展开；当前没有 ldin.ready；按 `io_ldu_ldin_0_bits_mmio`、`io_ldu_ldin_0_bits_nc` 或对应端口分类。|
|LSQ-10_01_0_0_0|store片段被Sbuffer接收|`io_sbuffer_0_valid && io_sbuffer_0_ready`|顺序、有效 mask 与数据正确。|包含标量或向量片段；vecValid=0时不实际写字节，wline为整行写标志。|
|LSQ-10_01_1_0_0|store片段被Sbuffer接收|`io_sbuffer_1_valid && io_sbuffer_1_ready`|顺序、有效 mask 与数据正确。|包含标量或向量片段；vecValid=0时不实际写字节，wline为整行写标志。|
|LSQ-11_01_0_0_0|Sbuffer 阻塞 store 出队|`io_sbuffer_0_valid && !io_sbuffer_0_ready`|保留未接收请求。|索引已按实际端口逐项展开。|
|LSQ-11_01_1_0_0|Sbuffer 阻塞 store 出队|`io_sbuffer_1_valid && !io_sbuffer_1_ready`|保留未接收请求。|索引已按实际端口逐项展开。|
|LSQ-16_03_0_0_0|MMIO load结果被接收|`io_ldout_2_valid && io_ldout_2_ready`|与请求、异常匹配。|三种独立结果；当前只保留 ldout_2，不能编造 ldout_0/1。|
|CLASS_LsqWrapper_io_ldu_ldin_0_isvec_0|load执行报告口0：标量|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_isvec == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只区分本地有效事件来自标量还是向量；不将公共队列的属性分类代替向量专题。|
|CLASS_LsqWrapper_io_ldu_ldin_0_isvec_1|load执行报告口0：向量|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_isvec == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只区分本地有效事件来自标量还是向量；不将公共队列的属性分类代替向量专题。|
|CLASS_LsqWrapper_io_ldu_ldin_0_is128bit_0|load执行报告口0：未携带128位访问标志|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_is128bit == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|is128bit是128位访问通路标志，也可来自标量未对齐访问，不等同整条指令的数据宽度。|
|CLASS_LsqWrapper_io_ldu_ldin_0_is128bit_1|load执行报告口0：携带128位访问标志|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_is128bit == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|is128bit是128位访问通路标志，也可来自标量未对齐访问，不等同整条指令的数据宽度。|
|CLASS_LsqWrapper_io_ldu_ldin_0_mmio_0|load执行报告口0：未标记PBMT MMIO|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_mmio == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|这里的mmio是执行报告中的属性标志；mmio=0不保证最终PMA判定为可缓存，仍可存在PMA MMIO或NC。|
|CLASS_LsqWrapper_io_ldu_ldin_0_mmio_1|load执行报告口0：标记PBMT MMIO|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_mmio == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|这里的mmio是执行报告中的属性标志；mmio=0不保证最终PMA判定为可缓存，仍可存在PMA MMIO或NC。|
|CLASS_LsqWrapper_io_ldu_ldin_0_nc_0|load执行报告口0：未标记NC|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_nc == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|nc=0只表示未标记NC，仍可能是MMIO或缓存访问；不把它称为已经可缓存。|
|CLASS_LsqWrapper_io_ldu_ldin_0_nc_1|load执行报告口0：标记NC|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_nc == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|nc=0只表示未标记NC，仍可能是MMIO或缓存访问；不把它称为已经可缓存。|
|CLASS_LsqWrapper_io_ldu_ldin_0_full_fwd_0|load执行报告口0：未报告完整store转发|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_rep_info_full_fwd == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只记录有效执行报告中的完整store转发标志，不凭此认定数据值正确或load已完成。|
|CLASS_LsqWrapper_io_ldu_ldin_0_full_fwd_1|load执行报告口0：报告完整store转发|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_rep_info_full_fwd == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只记录有效执行报告中的完整store转发标志，不凭此认定数据值正确或load已完成。|
|CLASS_LsqWrapper_io_ldu_ldin_1_isvec_0|load执行报告口1：标量|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_isvec == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只区分本地有效事件来自标量还是向量；不将公共队列的属性分类代替向量专题。|
|CLASS_LsqWrapper_io_ldu_ldin_1_isvec_1|load执行报告口1：向量|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_isvec == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只区分本地有效事件来自标量还是向量；不将公共队列的属性分类代替向量专题。|
|CLASS_LsqWrapper_io_ldu_ldin_1_is128bit_0|load执行报告口1：未携带128位访问标志|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_is128bit == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|is128bit是128位访问通路标志，也可来自标量未对齐访问，不等同整条指令的数据宽度。|
|CLASS_LsqWrapper_io_ldu_ldin_1_is128bit_1|load执行报告口1：携带128位访问标志|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_is128bit == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|is128bit是128位访问通路标志，也可来自标量未对齐访问，不等同整条指令的数据宽度。|
|CLASS_LsqWrapper_io_ldu_ldin_1_mmio_0|load执行报告口1：未标记PBMT MMIO|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_mmio == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|这里的mmio是执行报告中的属性标志；mmio=0不保证最终PMA判定为可缓存，仍可存在PMA MMIO或NC。|
|CLASS_LsqWrapper_io_ldu_ldin_1_mmio_1|load执行报告口1：标记PBMT MMIO|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_mmio == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|这里的mmio是执行报告中的属性标志；mmio=0不保证最终PMA判定为可缓存，仍可存在PMA MMIO或NC。|
|CLASS_LsqWrapper_io_ldu_ldin_1_nc_0|load执行报告口1：未标记NC|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_nc == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|nc=0只表示未标记NC，仍可能是MMIO或缓存访问；不把它称为已经可缓存。|
|CLASS_LsqWrapper_io_ldu_ldin_1_nc_1|load执行报告口1：标记NC|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_nc == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|nc=0只表示未标记NC，仍可能是MMIO或缓存访问；不把它称为已经可缓存。|
|CLASS_LsqWrapper_io_ldu_ldin_1_full_fwd_0|load执行报告口1：未报告完整store转发|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_rep_info_full_fwd == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只记录有效执行报告中的完整store转发标志，不凭此认定数据值正确或load已完成。|
|CLASS_LsqWrapper_io_ldu_ldin_1_full_fwd_1|load执行报告口1：报告完整store转发|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_rep_info_full_fwd == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只记录有效执行报告中的完整store转发标志，不凭此认定数据值正确或load已完成。|
|CLASS_LsqWrapper_io_ldu_ldin_2_isvec_0|load执行报告口2：标量|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_isvec == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只区分本地有效事件来自标量还是向量；不将公共队列的属性分类代替向量专题。|
|CLASS_LsqWrapper_io_ldu_ldin_2_isvec_1|load执行报告口2：向量|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_isvec == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只区分本地有效事件来自标量还是向量；不将公共队列的属性分类代替向量专题。|
|CLASS_LsqWrapper_io_ldu_ldin_2_is128bit_0|load执行报告口2：未携带128位访问标志|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_is128bit == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|is128bit是128位访问通路标志，也可来自标量未对齐访问，不等同整条指令的数据宽度。|
|CLASS_LsqWrapper_io_ldu_ldin_2_is128bit_1|load执行报告口2：携带128位访问标志|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_is128bit == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|is128bit是128位访问通路标志，也可来自标量未对齐访问，不等同整条指令的数据宽度。|
|CLASS_LsqWrapper_io_ldu_ldin_2_mmio_0|load执行报告口2：未标记PBMT MMIO|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_mmio == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|这里的mmio是执行报告中的属性标志；mmio=0不保证最终PMA判定为可缓存，仍可存在PMA MMIO或NC。|
|CLASS_LsqWrapper_io_ldu_ldin_2_mmio_1|load执行报告口2：标记PBMT MMIO|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_mmio == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|这里的mmio是执行报告中的属性标志；mmio=0不保证最终PMA判定为可缓存，仍可存在PMA MMIO或NC。|
|CLASS_LsqWrapper_io_ldu_ldin_2_nc_0|load执行报告口2：未标记NC|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_nc == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|nc=0只表示未标记NC，仍可能是MMIO或缓存访问；不把它称为已经可缓存。|
|CLASS_LsqWrapper_io_ldu_ldin_2_nc_1|load执行报告口2：标记NC|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_nc == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|nc=0只表示未标记NC，仍可能是MMIO或缓存访问；不把它称为已经可缓存。|
|CLASS_LsqWrapper_io_ldu_ldin_2_full_fwd_0|load执行报告口2：未报告完整store转发|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_rep_info_full_fwd == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只记录有效执行报告中的完整store转发标志，不凭此认定数据值正确或load已完成。|
|CLASS_LsqWrapper_io_ldu_ldin_2_full_fwd_1|load执行报告口2：报告完整store转发|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_rep_info_full_fwd == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只记录有效执行报告中的完整store转发标志，不凭此认定数据值正确或load已完成。|
|CLASS_LsqWrapper_io_sbuffer_0_vecValid_0|Sbuffer片段出口0：抑制实际字节写入|`io_sbuffer_0_valid && io_sbuffer_0_ready && io_sbuffer_0_bits_vecValid == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|vecValid表示该片段是否实际写字节，不是向量类型标志；标量异常也可能令它为0。|
|CLASS_LsqWrapper_io_sbuffer_0_vecValid_1|Sbuffer片段出口0：允许实际字节写入|`io_sbuffer_0_valid && io_sbuffer_0_ready && io_sbuffer_0_bits_vecValid == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|vecValid表示该片段是否实际写字节，不是向量类型标志；标量异常也可能令它为0。|
|CLASS_LsqWrapper_io_sbuffer_0_wline_0|Sbuffer片段出口0：未携带整行写标志|`io_sbuffer_0_valid && io_sbuffer_0_ready && io_sbuffer_0_bits_wline == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|wline表示整行写请求属性；若未同时要求vecValid=1，只统计标志，不宣称实际已写整行。|
|CLASS_LsqWrapper_io_sbuffer_0_wline_1|Sbuffer片段出口0：携带整行写标志|`io_sbuffer_0_valid && io_sbuffer_0_ready && io_sbuffer_0_bits_wline == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|wline表示整行写请求属性；若未同时要求vecValid=1，只统计标志，不宣称实际已写整行。|
|CLASS_LsqWrapper_io_sbuffer_1_vecValid_0|Sbuffer片段出口1：抑制实际字节写入|`io_sbuffer_1_valid && io_sbuffer_1_ready && io_sbuffer_1_bits_vecValid == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|vecValid表示该片段是否实际写字节，不是向量类型标志；标量异常也可能令它为0。|
|CLASS_LsqWrapper_io_sbuffer_1_vecValid_1|Sbuffer片段出口1：允许实际字节写入|`io_sbuffer_1_valid && io_sbuffer_1_ready && io_sbuffer_1_bits_vecValid == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|vecValid表示该片段是否实际写字节，不是向量类型标志；标量异常也可能令它为0。|
|CLASS_LsqWrapper_io_sbuffer_1_wline_0|Sbuffer片段出口1：未携带整行写标志|`io_sbuffer_1_valid && io_sbuffer_1_ready && io_sbuffer_1_bits_wline == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|wline表示整行写请求属性；若未同时要求vecValid=1，只统计标志，不宣称实际已写整行。|
|CLASS_LsqWrapper_io_sbuffer_1_wline_1|Sbuffer片段出口1：携带整行写标志|`io_sbuffer_1_valid && io_sbuffer_1_ready && io_sbuffer_1_bits_wline == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|wline表示整行写请求属性；若未同时要求vecValid=1，只统计标志，不宣称实际已写整行。|

### 重放与提示

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|LSQ-04_01_0_0_0|load报告口0携带重放原因：较老store地址尚未就绪|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_rep_info_cause_0`|后续重放输出独立检查。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LSQ-04_01_0_1_0|load报告口0携带重放原因：地址翻译未命中|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_rep_info_cause_1`|后续重放输出独立检查。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LSQ-04_01_0_2_0|load报告口0携带重放原因：store转发数据尚未就绪|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_rep_info_cause_2`|后续重放输出独立检查。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LSQ-04_01_0_3_0|load报告口0携带重放原因：Cache请求需要重试|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_rep_info_cause_3`|后续重放输出独立检查。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LSQ-04_01_0_4_0|load报告口0携带重放原因：Cache数据缺失|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_rep_info_cause_4`|后续重放输出独立检查。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LSQ-04_01_0_5_0|load报告口0携带重放原因：Cache路预测失败（排除）|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_rep_info_cause_5`|后续重放输出独立检查。|上游LoadUnit.sv:1870-1889的s3_lrq_sel_rep_cause无位5选择分支；1915及4439使ldin.cause_5恒0。MemBlock按lane直连LsqWrapper，再直连LoadQueue，本配置合法复位后无此有效报告。|
|LSQ-04_01_0_6_0|load报告口0携带重放原因：Cache存储体冲突|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_rep_info_cause_6`|后续重放输出独立检查。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LSQ-04_01_0_7_0|load报告口0携带重放原因：读读顺序队列拒绝|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_rep_info_cause_7`|后续重放输出独立检查。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LSQ-04_01_0_8_0|load报告口0携带重放原因：读写顺序队列拒绝|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_rep_info_cause_8`|后续重放输出独立检查。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LSQ-04_01_0_9_0|load报告口0携带重放原因：store与load次序冲突|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_rep_info_cause_9`|后续重放输出独立检查。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LSQ-04_01_0_10_0|load报告口0携带重放原因：未对齐缓冲暂时不能接收|`io_ldu_ldin_0_valid && io_ldu_ldin_0_bits_rep_info_cause_10`|后续重放输出独立检查。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LSQ-04_01_1_0_0|load报告口1携带重放原因：较老store地址尚未就绪|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_rep_info_cause_0`|后续重放输出独立检查。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LSQ-04_01_1_1_0|load报告口1携带重放原因：地址翻译未命中|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_rep_info_cause_1`|后续重放输出独立检查。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LSQ-04_01_1_2_0|load报告口1携带重放原因：store转发数据尚未就绪|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_rep_info_cause_2`|后续重放输出独立检查。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LSQ-04_01_1_3_0|load报告口1携带重放原因：Cache请求需要重试|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_rep_info_cause_3`|后续重放输出独立检查。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LSQ-04_01_1_4_0|load报告口1携带重放原因：Cache数据缺失|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_rep_info_cause_4`|后续重放输出独立检查。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LSQ-04_01_1_5_0|load报告口1携带重放原因：Cache路预测失败（排除）|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_rep_info_cause_5`|后续重放输出独立检查。|上游LoadUnit.sv:1870-1889的s3_lrq_sel_rep_cause无位5选择分支；1915及4439使ldin.cause_5恒0。MemBlock按lane直连LsqWrapper，再直连LoadQueue，本配置合法复位后无此有效报告。|
|LSQ-04_01_1_6_0|load报告口1携带重放原因：Cache存储体冲突|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_rep_info_cause_6`|后续重放输出独立检查。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LSQ-04_01_1_7_0|load报告口1携带重放原因：读读顺序队列拒绝|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_rep_info_cause_7`|后续重放输出独立检查。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LSQ-04_01_1_8_0|load报告口1携带重放原因：读写顺序队列拒绝|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_rep_info_cause_8`|后续重放输出独立检查。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LSQ-04_01_1_9_0|load报告口1携带重放原因：store与load次序冲突|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_rep_info_cause_9`|后续重放输出独立检查。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LSQ-04_01_1_10_0|load报告口1携带重放原因：未对齐缓冲暂时不能接收|`io_ldu_ldin_1_valid && io_ldu_ldin_1_bits_rep_info_cause_10`|后续重放输出独立检查。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LSQ-04_01_2_0_0|load报告口2携带重放原因：较老store地址尚未就绪|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_rep_info_cause_0`|后续重放输出独立检查。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LSQ-04_01_2_1_0|load报告口2携带重放原因：地址翻译未命中|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_rep_info_cause_1`|后续重放输出独立检查。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LSQ-04_01_2_2_0|load报告口2携带重放原因：store转发数据尚未就绪|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_rep_info_cause_2`|后续重放输出独立检查。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LSQ-04_01_2_3_0|load报告口2携带重放原因：Cache请求需要重试|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_rep_info_cause_3`|后续重放输出独立检查。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LSQ-04_01_2_4_0|load报告口2携带重放原因：Cache数据缺失|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_rep_info_cause_4`|后续重放输出独立检查。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LSQ-04_01_2_5_0|load报告口2携带重放原因：Cache路预测失败（排除）|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_rep_info_cause_5`|后续重放输出独立检查。|上游LoadUnit.sv:1870-1889的s3_lrq_sel_rep_cause无位5选择分支；1915及4439使ldin.cause_5恒0。MemBlock按lane直连LsqWrapper，再直连LoadQueue，本配置合法复位后无此有效报告。|
|LSQ-04_01_2_6_0|load报告口2携带重放原因：Cache存储体冲突|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_rep_info_cause_6`|后续重放输出独立检查。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LSQ-04_01_2_7_0|load报告口2携带重放原因：读读顺序队列拒绝|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_rep_info_cause_7`|后续重放输出独立检查。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LSQ-04_01_2_8_0|load报告口2携带重放原因：读写顺序队列拒绝|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_rep_info_cause_8`|后续重放输出独立检查。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LSQ-04_01_2_9_0|load报告口2携带重放原因：store与load次序冲突|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_rep_info_cause_9`|后续重放输出独立检查。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LSQ-04_01_2_10_0|load报告口2携带重放原因：未对齐缓冲暂时不能接收|`io_ldu_ldin_2_valid && io_ldu_ldin_2_bits_rep_info_cause_10`|后续重放输出独立检查。|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|LSQ-15_02_0_0_0|load重放请求被LoadUnit接收|`io_replay_0_valid && io_replay_0_ready`|身份和重复执行处理正确。|索引已按实际端口逐项展开；两类独立；重放可按 isvec 分类。|
|LSQ-15_02_1_0_0|load重放请求被LoadUnit接收|`io_replay_1_valid && io_replay_1_ready`|身份和重复执行处理正确。|索引已按实际端口逐项展开；两类独立；重放可按 isvec 分类。|
|LSQ-15_02_2_0_0|load重放请求被LoadUnit接收|`io_replay_2_valid && io_replay_2_ready`|身份和重复执行处理正确。|索引已按实际端口逐项展开；两类独立；重放可按 isvec 分类。|
|CLASS_LsqWrapper_io_replay_0_isvec_0|load重放口0：标量|`io_replay_0_valid && io_replay_0_ready && io_replay_0_bits_isvec == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只区分本地有效事件来自标量还是向量；不将公共队列的属性分类代替向量专题。|
|CLASS_LsqWrapper_io_replay_0_isvec_1|load重放口0：向量|`io_replay_0_valid && io_replay_0_ready && io_replay_0_bits_isvec == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只区分本地有效事件来自标量还是向量；不将公共队列的属性分类代替向量专题。|
|CLASS_LsqWrapper_io_replay_0_is128bit_0|load重放口0：未携带128位访问标志|`io_replay_0_valid && io_replay_0_ready && io_replay_0_bits_is128bit == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|is128bit是128位访问通路标志，也可来自标量未对齐访问，不等同整条指令的数据宽度。|
|CLASS_LsqWrapper_io_replay_0_is128bit_1|load重放口0：携带128位访问标志|`io_replay_0_valid && io_replay_0_ready && io_replay_0_bits_is128bit == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|is128bit是128位访问通路标志，也可来自标量未对齐访问，不等同整条指令的数据宽度。|
|CLASS_LsqWrapper_io_replay_1_isvec_0|load重放口1：标量|`io_replay_1_valid && io_replay_1_ready && io_replay_1_bits_isvec == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只区分本地有效事件来自标量还是向量；不将公共队列的属性分类代替向量专题。|
|CLASS_LsqWrapper_io_replay_1_isvec_1|load重放口1：向量|`io_replay_1_valid && io_replay_1_ready && io_replay_1_bits_isvec == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只区分本地有效事件来自标量还是向量；不将公共队列的属性分类代替向量专题。|
|CLASS_LsqWrapper_io_replay_1_is128bit_0|load重放口1：未携带128位访问标志|`io_replay_1_valid && io_replay_1_ready && io_replay_1_bits_is128bit == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|is128bit是128位访问通路标志，也可来自标量未对齐访问，不等同整条指令的数据宽度。|
|CLASS_LsqWrapper_io_replay_1_is128bit_1|load重放口1：携带128位访问标志|`io_replay_1_valid && io_replay_1_ready && io_replay_1_bits_is128bit == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|is128bit是128位访问通路标志，也可来自标量未对齐访问，不等同整条指令的数据宽度。|
|CLASS_LsqWrapper_io_replay_2_isvec_0|load重放口2：标量|`io_replay_2_valid && io_replay_2_ready && io_replay_2_bits_isvec == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只区分本地有效事件来自标量还是向量；不将公共队列的属性分类代替向量专题。|
|CLASS_LsqWrapper_io_replay_2_isvec_1|load重放口2：向量|`io_replay_2_valid && io_replay_2_ready && io_replay_2_bits_isvec == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只区分本地有效事件来自标量还是向量；不将公共队列的属性分类代替向量专题。|
|CLASS_LsqWrapper_io_replay_2_is128bit_0|load重放口2：未携带128位访问标志|`io_replay_2_valid && io_replay_2_ready && io_replay_2_bits_is128bit == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|is128bit是128位访问通路标志，也可来自标量未对齐访问，不等同整条指令的数据宽度。|
|CLASS_LsqWrapper_io_replay_2_is128bit_1|load重放口2：携带128位访问标志|`io_replay_2_valid && io_replay_2_ready && io_replay_2_bits_is128bit == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|is128bit是128位访问通路标志，也可来自标量未对齐访问，不等同整条指令的数据宽度。|

### 依赖、顺序与转发查询

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|LSQ-06_01_0_0_0|发起 store 数据转发查询|`io_forward_0_valid`|正确转发较老 store 的相应字节。|只统计本拍查询。响应没有独立 valid且晚一拍，不把当前查询与旧 mask/invalid 拼接；响应关系只作独立协议检查。|
|LSQ-06_01_1_0_0|发起 store 数据转发查询|`io_forward_1_valid`|正确转发较老 store 的相应字节。|只统计本拍查询。响应没有独立 valid且晚一拍，不把当前查询与旧 mask/invalid 拼接；响应关系只作独立协议检查。|
|LSQ-06_01_2_0_0|发起 store 数据转发查询|`io_forward_2_valid`|正确转发较老 store 的相应字节。|只统计本拍查询。响应没有独立 valid且晚一拍，不把当前查询与旧 mask/invalid 拼接；响应关系只作独立协议检查。|
|LSQ-08_01_0_0_0|store与load顺序查询被接收|`io_ldu_stld_nuke_query_0_req_valid && io_ldu_stld_nuke_query_0_req_ready`|顺序检查与身份正确对应。|索引已按实际端口逐项展开，两个查询接口分别计。|
|LSQ-08_01_1_0_0|store与load顺序查询被接收|`io_ldu_stld_nuke_query_1_req_valid && io_ldu_stld_nuke_query_1_req_ready`|顺序检查与身份正确对应。|索引已按实际端口逐项展开，两个查询接口分别计。|
|LSQ-08_01_2_0_0|store与load顺序查询被接收|`io_ldu_stld_nuke_query_2_req_valid && io_ldu_stld_nuke_query_2_req_ready`|顺序检查与身份正确对应。|索引已按实际端口逐项展开，两个查询接口分别计。|
|LSQ-08_02_0_0_0|load与load顺序查询被接收|`io_ldu_ldld_nuke_query_0_req_valid && io_ldu_ldld_nuke_query_0_req_ready`|顺序检查与身份正确对应。|索引已按实际端口逐项展开，两个查询接口分别计。|
|LSQ-08_02_1_0_0|load与load顺序查询被接收|`io_ldu_ldld_nuke_query_1_req_valid && io_ldu_ldld_nuke_query_1_req_ready`|顺序检查与身份正确对应。|索引已按实际端口逐项展开，两个查询接口分别计。|
|LSQ-08_02_2_0_0|load与load顺序查询被接收|`io_ldu_ldld_nuke_query_2_req_valid && io_ldu_ldld_nuke_query_2_req_ready`|顺序检查与身份正确对应。|索引已按实际端口逐项展开，两个查询接口分别计。|
|LSQ-09_02_0_0_0|读读查询响应要求重新取指令|`io_ldu_ldld_nuke_query_0_resp_valid && io_ldu_ldld_nuke_query_0_resp_bits_rep_frm_fetch`|回滚边界正确。|回滚 索引已按实际端口逐项展开；读读响应 索引已按实际端口逐项展开；两个类别独立。|
|LSQ-09_02_1_0_0|读读查询响应要求重新取指令|`io_ldu_ldld_nuke_query_1_resp_valid && io_ldu_ldld_nuke_query_1_resp_bits_rep_frm_fetch`|回滚边界正确。|回滚 索引已按实际端口逐项展开；读读响应 索引已按实际端口逐项展开；两个类别独立。|
|LSQ-09_02_2_0_0|读读查询响应要求重新取指令|`io_ldu_ldld_nuke_query_2_resp_valid && io_ldu_ldld_nuke_query_2_resp_bits_rep_frm_fetch`|回滚边界正确。|回滚 索引已按实际端口逐项展开；读读响应 索引已按实际端口逐项展开；两个类别独立。|
|LSQWRAPPER_QUERY_OFFSET_L0_0|转发查询地址低4位为零|`io_forward_0_valid && io_forward_0_paddr[3:0] == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只定义查询地址类别，不声称字节转发已命中。|
|LSQWRAPPER_QUERY_OFFSET_L0_1|转发查询地址低4位非零|`io_forward_0_valid && io_forward_0_paddr[3:0] != 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只定义查询地址类别，不声称字节转发已命中。|
|LSQWRAPPER_QUERY_OFFSET_L1_0|转发查询地址低4位为零|`io_forward_1_valid && io_forward_1_paddr[3:0] == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只定义查询地址类别，不声称字节转发已命中。|
|LSQWRAPPER_QUERY_OFFSET_L1_1|转发查询地址低4位非零|`io_forward_1_valid && io_forward_1_paddr[3:0] != 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只定义查询地址类别，不声称字节转发已命中。|
|LSQWRAPPER_QUERY_OFFSET_L2_0|转发查询地址低4位为零|`io_forward_2_valid && io_forward_2_paddr[3:0] == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只定义查询地址类别，不声称字节转发已命中。|
|LSQWRAPPER_QUERY_OFFSET_L2_1|转发查询地址低4位非零|`io_forward_2_valid && io_forward_2_paddr[3:0] != 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只定义查询地址类别，不声称字节转发已命中。|

### 异常、重定向与取消

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|LSQ-09_01_0_0_0|发布store与load顺序回滚|`io_nuke_rollback_0_valid`|回滚边界正确。|回滚 索引已按实际端口逐项展开；读读响应 索引已按实际端口逐项展开；两个类别独立。|
|LSQ-09_01_1_0_0|发布store与load顺序回滚|`io_nuke_rollback_1_valid`|回滚边界正确。|回滚 索引已按实际端口逐项展开；读读响应 索引已按实际端口逐项展开；两个类别独立。|
|LSQ-20_01_0_0_0|收到分支/异常重定向|`io_brqRedirect_valid`|取消数量和存留事务正确。|四个独立事件/报告。若要求同一次 redirect 的取消数量，需用 ROB 和约定延迟记录关联，不能直接同拍相与。|
|LSQ-20_02_0_0_0|收到延后重定向|`io_flushAfterRedirect_valid`|取消数量和存留事务正确。|四个独立事件/报告。若要求同一次 redirect 的取消数量，需用 ROB 和约定延迟记录关联，不能直接同拍相与。|
|LSQ-20_03_0_0_0|报告非零store取消数量|`io_sqCancelCnt != 0`|取消数量和存留事务正确。|四个独立事件/报告。若要求同一次 redirect 的取消数量，需用 ROB 和约定延迟记录关联，不能直接同拍相与。|
|LSQ-20_04_0_0_0|报告非零load取消数量|`io_lqCancelCnt != 0`|取消数量和存留事务正确。|四个独立事件/报告。若要求同一次 redirect 的取消数量，需用 ROB 和约定延迟记录关联，不能直接同拍相与。|

### 非缓存与缓存维护

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|LSQ-12|发出 MMIO 或非缓存请求|`io_uncache_req_valid && io_uncache_req_ready`|按协议排序并关联 ID。|按 `io_uncache_req_bits_nc`、`io_uncache_req_bits_memBackTypeMM`、`io_uncache_req_bits_cmd` 分类别；按 mask/address 检查访问粒度。|
|LSQ-13_01_0_0_0|Uncache请求受背压|`io_uncache_req_valid && !io_uncache_req_ready`|未接收请求保留；ID 不串事务。|两个独立事件。|
|LSQ-13_02_0_0_0|收到Uncache请求ID映射|`io_uncache_idResp_valid`|未接收请求保留；ID 不串事务。|两个独立事件。|
|LSQ-14|收到 Uncache 返回|`io_uncache_resp_valid`|响应 ID、方向和异常正确。|按 `io_uncache_resp_bits_nc`、`io_uncache_resp_bits_is2lq`、`io_uncache_resp_bits_denied`、`io_uncache_resp_bits_corrupt` 分类。|
|LSQ-15_01_0_0_0|非缓存load数据片段交给LoadUnit|`io_ncOut_0_valid && io_ncOut_0_ready`|身份和重复执行处理正确。|索引已按实际端口逐项展开；两类独立；重放可按 isvec 分类。|
|LSQ-15_01_1_0_0|非缓存load数据片段交给LoadUnit|`io_ncOut_1_valid && io_ncOut_1_ready`|身份和重复执行处理正确。|索引已按实际端口逐项展开；两类独立；重放可按 isvec 分类。|
|LSQ-15_01_2_0_0|非缓存load数据片段交给LoadUnit|`io_ncOut_2_valid && io_ncOut_2_ready`|身份和重复执行处理正确。|索引已按实际端口逐项展开；两类独立；重放可按 isvec 分类。|
|LSQ-16_01_0_0_0|MMIO store结果被接收|`io_mmioStout_valid && io_mmioStout_ready`|与请求、异常匹配。|三种独立结果；当前只保留 ldout_2，不能编造 ldout_0/1。|
|LSQ-16_02_0_0_0|CBO.ZERO结果被接收|`io_cboZeroStout_valid && io_cboZeroStout_ready`|与请求、异常匹配。|三种独立结果；当前只保留 ldout_2，不能编造 ldout_0/1。|
|LSQ-17_01_0_0_0|发出的缓存维护请求被接收|`io_cmoOpReq_valid && io_cmoOpReq_ready`|维护操作和异常语义正确。|两个事件；请求按 `io_cmoOpReq_bits_opcode` 分仓，响应按 `io_cmoOpResp_bits_denied`、`io_cmoOpResp_bits_corrupt` 分仓。|
|LSQ-17_02_0_0_0|收到缓存维护响应|`io_cmoOpResp_valid && io_cmoOpResp_ready`|维护操作和异常语义正确。|两个事件；请求按 `io_cmoOpReq_bits_opcode` 分仓，响应按 `io_cmoOpResp_bits_denied`、`io_cmoOpResp_bits_corrupt` 分仓。|
|LSQWRAPPER_CMO_0|缓存维护请求被接收：清洁，仅回写脏数据|`io_cmoOpReq_valid && io_cmoOpReq_ready && io_cmoOpReq_bits_opcode == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|CLEAN=0、FLUSH=1、INVAL=2；StoreQueue.scala:844 取 fuOpType[1:0]，对应 package.scala:590–594。|
|LSQWRAPPER_CMO_1|缓存维护请求被接收：刷新，回写并失效|`io_cmoOpReq_valid && io_cmoOpReq_ready && io_cmoOpReq_bits_opcode == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|CLEAN=0、FLUSH=1、INVAL=2；StoreQueue.scala:844 取 fuOpType[1:0]，对应 package.scala:590–594。|
|LSQWRAPPER_CMO_2|缓存维护请求被接收：失效，撤销缓存副本|`io_cmoOpReq_valid && io_cmoOpReq_ready && io_cmoOpReq_bits_opcode == 2`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|CLEAN=0、FLUSH=1、INVAL=2；StoreQueue.scala:844 取 fuOpType[1:0]，对应 package.scala:590–594。|
|CLASS_LsqWrapper_io_ncOut_0_isvec_0|非缓存load返回口0：标量|`io_ncOut_0_valid && io_ncOut_0_ready && io_ncOut_0_bits_isvec == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只区分本地有效事件来自标量还是向量；不将公共队列的属性分类代替向量专题。|
|CLASS_LsqWrapper_io_ncOut_0_isvec_1|非缓存load返回口0：向量（排除）|`io_ncOut_0_valid && io_ncOut_0_ready && io_ncOut_0_bits_isvec == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|LoadUnit.scala:1229向量uncache置访问故障、1350标量PBMT-NC未对齐置异常，LoadQueueUncache.scala:362–365排除异常后才建项。is128bit由向量128位或未对齐通路置位（LoadUnit.scala:606、731–734）。；排除原因：当前合法MemBlock流程不支持向量非缓存load；标量NC未对齐访问报告异常，不会建立ncOut返回。当前ncOut可到达的isvec/is128bit均为0；保留实际端口但不计正向分母。|
|CLASS_LsqWrapper_io_ncOut_0_is128bit_0|非缓存load返回口0：未携带128位访问标志|`io_ncOut_0_valid && io_ncOut_0_ready && io_ncOut_0_bits_is128bit == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|is128bit是128位访问通路标志，也可来自标量未对齐访问，不等同整条指令的数据宽度。|
|CLASS_LsqWrapper_io_ncOut_0_is128bit_1|非缓存load返回口0：携带128位访问标志（排除）|`io_ncOut_0_valid && io_ncOut_0_ready && io_ncOut_0_bits_is128bit == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|LoadUnit.scala:1229向量uncache置访问故障、1350标量PBMT-NC未对齐置异常，LoadQueueUncache.scala:362–365排除异常后才建项。is128bit由向量128位或未对齐通路置位（LoadUnit.scala:606、731–734）。；排除原因：当前合法MemBlock流程不支持向量非缓存load；标量NC未对齐访问报告异常，不会建立ncOut返回。当前ncOut可到达的isvec/is128bit均为0；保留实际端口但不计正向分母。|
|CLASS_LsqWrapper_io_ncOut_1_isvec_0|非缓存load返回口1：标量|`io_ncOut_1_valid && io_ncOut_1_ready && io_ncOut_1_bits_isvec == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只区分本地有效事件来自标量还是向量；不将公共队列的属性分类代替向量专题。|
|CLASS_LsqWrapper_io_ncOut_1_isvec_1|非缓存load返回口1：向量（排除）|`io_ncOut_1_valid && io_ncOut_1_ready && io_ncOut_1_bits_isvec == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|LoadUnit.scala:1229向量uncache置访问故障、1350标量PBMT-NC未对齐置异常，LoadQueueUncache.scala:362–365排除异常后才建项。is128bit由向量128位或未对齐通路置位（LoadUnit.scala:606、731–734）。；排除原因：当前合法MemBlock流程不支持向量非缓存load；标量NC未对齐访问报告异常，不会建立ncOut返回。当前ncOut可到达的isvec/is128bit均为0；保留实际端口但不计正向分母。|
|CLASS_LsqWrapper_io_ncOut_1_is128bit_0|非缓存load返回口1：未携带128位访问标志|`io_ncOut_1_valid && io_ncOut_1_ready && io_ncOut_1_bits_is128bit == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|is128bit是128位访问通路标志，也可来自标量未对齐访问，不等同整条指令的数据宽度。|
|CLASS_LsqWrapper_io_ncOut_1_is128bit_1|非缓存load返回口1：携带128位访问标志（排除）|`io_ncOut_1_valid && io_ncOut_1_ready && io_ncOut_1_bits_is128bit == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|LoadUnit.scala:1229向量uncache置访问故障、1350标量PBMT-NC未对齐置异常，LoadQueueUncache.scala:362–365排除异常后才建项。is128bit由向量128位或未对齐通路置位（LoadUnit.scala:606、731–734）。；排除原因：当前合法MemBlock流程不支持向量非缓存load；标量NC未对齐访问报告异常，不会建立ncOut返回。当前ncOut可到达的isvec/is128bit均为0；保留实际端口但不计正向分母。|
|CLASS_LsqWrapper_io_ncOut_2_isvec_0|非缓存load返回口2：标量|`io_ncOut_2_valid && io_ncOut_2_ready && io_ncOut_2_bits_isvec == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只区分本地有效事件来自标量还是向量；不将公共队列的属性分类代替向量专题。|
|CLASS_LsqWrapper_io_ncOut_2_isvec_1|非缓存load返回口2：向量（排除）|`io_ncOut_2_valid && io_ncOut_2_ready && io_ncOut_2_bits_isvec == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|LoadUnit.scala:1229向量uncache置访问故障、1350标量PBMT-NC未对齐置异常，LoadQueueUncache.scala:362–365排除异常后才建项。is128bit由向量128位或未对齐通路置位（LoadUnit.scala:606、731–734）。；排除原因：当前合法MemBlock流程不支持向量非缓存load；标量NC未对齐访问报告异常，不会建立ncOut返回。当前ncOut可到达的isvec/is128bit均为0；保留实际端口但不计正向分母。|
|CLASS_LsqWrapper_io_ncOut_2_is128bit_0|非缓存load返回口2：未携带128位访问标志|`io_ncOut_2_valid && io_ncOut_2_ready && io_ncOut_2_bits_is128bit == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|is128bit是128位访问通路标志，也可来自标量未对齐访问，不等同整条指令的数据宽度。|
|CLASS_LsqWrapper_io_ncOut_2_is128bit_1|非缓存load返回口2：携带128位访问标志（排除）|`io_ncOut_2_valid && io_ncOut_2_ready && io_ncOut_2_bits_is128bit == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|LoadUnit.scala:1229向量uncache置访问故障、1350标量PBMT-NC未对齐置异常，LoadQueueUncache.scala:362–365排除异常后才建项。is128bit由向量128位或未对齐通路置位（LoadUnit.scala:606、731–734）。；排除原因：当前合法MemBlock流程不支持向量非缓存load；标量NC未对齐访问报告异常，不会建立ncOut返回。当前ncOut可到达的isvec/is128bit均为0；保留实际端口但不计正向分母。|
|CLASS_LsqWrapper_io_uncache_req_nc_0|Uncache请求：未标记NC|`io_uncache_req_valid && io_uncache_req_ready && io_uncache_req_bits_nc == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|nc=0只表示未标记NC，仍可能是MMIO或缓存访问；不把它称为已经可缓存。|
|CLASS_LsqWrapper_io_uncache_req_nc_1|Uncache请求：标记NC|`io_uncache_req_valid && io_uncache_req_ready && io_uncache_req_bits_nc == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|nc=0只表示未标记NC，仍可能是MMIO或缓存访问；不把它称为已经可缓存。|

### 提交、排出与排空

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|LSQ-18_01_0_0_0|请求store排空时尚未报告空|`io_flushSbuffer_valid && !io_flushSbuffer_empty`|维护/排序推进正确。|两个独立条件。|
|LSQ-18_02_0_0_0|请求store排空时已报告空|`io_flushSbuffer_valid && io_flushSbuffer_empty`|维护/排序推进正确。|两个独立条件。|
|LSQ-21_01_0_0_0|load队列报告空|`io_lqEmpty`|空状态与真实未完成项一致。|三个可直接观察的状态目标。|
|LSQ-21_02_0_0_0|store队列报告空|`io_sqEmpty`|空状态与真实未完成项一致。|三个可直接观察的状态目标。|
|LSQ-21_03_0_0_0|load与store队列同时报告空|`io_lqEmpty && io_sqEmpty`|空状态与真实未完成项一致。|三个可直接观察的状态目标。|

### 跨界拆分与出队协调

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|LSQ-22|跨页 store 协调出队|`io_maControl_toStoreQueue_crossPageWithHit && io_maControl_toStoreMisalignBuffer_doDeq`|两个地址片段及数据顺序正确。|同拍匹配跨页条目且报告实际出队；对应 StoreMisalignBuffer 边界。|

## 合法性、裁剪与排除项

只以本wrapper端口为条件。enq.canAccept/lqCanAccept/sqCanAccept/lqFull/lq_rep_full已裁剪；入口valid已经是交给wrapper的请求。SQ admission报告满同时收到新分配仅保留为排除项，不能单凭此组合断言协议非法。

|编号|被排除的组合|不计入正向覆盖分母的原因|
|---|---|---|
|LSQ-19_01_0_0_0|排除：SQ admission报告满时仍出现分配申请（排除）|`io_sqFull && io_enq_req_0_valid && io_enq_needAlloc_0[1]`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|sqFull代表不足以接收下一批的admission门槛，不等于全部物理项占满；遇到redirect取消还需另查合法性，不据此单拍断言非法。；排除原因：不属于正向功能目标；sqFull为下一批分配admission门槛，若要判定协议非法还须核对redirect取消等完整协议条件。|
|LSQ-19_01_1_0_0|排除：SQ admission报告满时仍出现分配申请（排除）|`io_sqFull && io_enq_req_1_valid && io_enq_needAlloc_1[1]`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|sqFull代表不足以接收下一批的admission门槛，不等于全部物理项占满；遇到redirect取消还需另查合法性，不据此单拍断言非法。；排除原因：不属于正向功能目标；sqFull为下一批分配admission门槛，若要判定协议非法还须核对redirect取消等完整协议条件。|
|LSQ-19_01_2_0_0|排除：SQ admission报告满时仍出现分配申请（排除）|`io_sqFull && io_enq_req_2_valid && io_enq_needAlloc_2[1]`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|sqFull代表不足以接收下一批的admission门槛，不等于全部物理项占满；遇到redirect取消还需另查合法性，不据此单拍断言非法。；排除原因：不属于正向功能目标；sqFull为下一批分配admission门槛，若要判定协议非法还须核对redirect取消等完整协议条件。|
|LSQ-19_01_3_0_0|排除：SQ admission报告满时仍出现分配申请（排除）|`io_sqFull && io_enq_req_3_valid && io_enq_needAlloc_3[1]`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|sqFull代表不足以接收下一批的admission门槛，不等于全部物理项占满；遇到redirect取消还需另查合法性，不据此单拍断言非法。；排除原因：不属于正向功能目标；sqFull为下一批分配admission门槛，若要判定协议非法还须核对redirect取消等完整协议条件。|
|LSQ-19_01_4_0_0|排除：SQ admission报告满时仍出现分配申请（排除）|`io_sqFull && io_enq_req_4_valid && io_enq_needAlloc_4[1]`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|sqFull代表不足以接收下一批的admission门槛，不等于全部物理项占满；遇到redirect取消还需另查合法性，不据此单拍断言非法。；排除原因：不属于正向功能目标；sqFull为下一批分配admission门槛，若要判定协议非法还须核对redirect取消等完整协议条件。|
|LSQ-19_01_5_0_0|排除：SQ admission报告满时仍出现分配申请（排除）|`io_sqFull && io_enq_req_5_valid && io_enq_needAlloc_5[1]`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|sqFull代表不足以接收下一批的admission门槛，不等于全部物理项占满；遇到redirect取消还需另查合法性，不据此单拍断言非法。；排除原因：不属于正向功能目标；sqFull为下一批分配admission门槛，若要判定协议非法还须核对redirect取消等完整协议条件。|

## 编码证据与端口核对

操作编码：`src/main/scala/xiangshan/package.scala:531–644`；Cache命令编码：`src/main/scala/xiangshan/cache/CacheConstants.scala:27–57`；重放原因：`src/main/scala/xiangshan/mem/lsqueue/LoadQueueReplay.scala:37–77`；异常编码：`src/main/scala/xiangshan/package.scala:825–848`。

异常位对应：3=断点，4=load地址未对齐，5=load访问故障，6=store地址未对齐，7=store访问故障，13=load页故障，15=store页故障，19=硬件错误，21=load客户机页故障，23=store客户机页故障。分类只使用该模块实际存在的位。CBO下游命令CLEAN=0、FLUSH=1、INVAL=2，依据StoreQueue.scala:844取fuOpType低两位。

<details><summary>本表引用的真实端口、方向和位宽</summary>

|端口|方向（相对本模块）|位宽|
|---|---|---|
|`io_brqRedirect_valid`|输入|`1`|
|`io_cboZeroStout_ready`|输入|`1`|
|`io_cboZeroStout_valid`|输出|`1`|
|`io_cmoOpReq_bits_opcode`|输出|`[2:0]`|
|`io_cmoOpReq_ready`|输入|`1`|
|`io_cmoOpReq_valid`|输出|`1`|
|`io_cmoOpResp_ready`|输出|`1`|
|`io_cmoOpResp_valid`|输入|`1`|
|`io_enq_needAlloc_0`|输入|`[1:0]`|
|`io_enq_needAlloc_1`|输入|`[1:0]`|
|`io_enq_needAlloc_2`|输入|`[1:0]`|
|`io_enq_needAlloc_3`|输入|`[1:0]`|
|`io_enq_needAlloc_4`|输入|`[1:0]`|
|`io_enq_needAlloc_5`|输入|`[1:0]`|
|`io_enq_req_0_valid`|输入|`1`|
|`io_enq_req_1_valid`|输入|`1`|
|`io_enq_req_2_valid`|输入|`1`|
|`io_enq_req_3_valid`|输入|`1`|
|`io_enq_req_4_valid`|输入|`1`|
|`io_enq_req_5_valid`|输入|`1`|
|`io_flushAfterRedirect_valid`|输入|`1`|
|`io_flushSbuffer_empty`|输入|`1`|
|`io_flushSbuffer_valid`|输出|`1`|
|`io_forward_0_paddr`|输入|`[47:0]`|
|`io_forward_0_valid`|输入|`1`|
|`io_forward_1_paddr`|输入|`[47:0]`|
|`io_forward_1_valid`|输入|`1`|
|`io_forward_2_paddr`|输入|`[47:0]`|
|`io_forward_2_valid`|输入|`1`|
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
|`io_lqEmpty`|输出|`1`|
|`io_maControl_toStoreMisalignBuffer_doDeq`|输出|`1`|
|`io_maControl_toStoreQueue_crossPageWithHit`|输入|`1`|
|`io_mmioStout_ready`|输入|`1`|
|`io_mmioStout_valid`|输出|`1`|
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
|`io_sbuffer_0_bits_vecValid`|输出|`1`|
|`io_sbuffer_0_bits_wline`|输出|`1`|
|`io_sbuffer_0_ready`|输入|`1`|
|`io_sbuffer_0_valid`|输出|`1`|
|`io_sbuffer_1_bits_vecValid`|输出|`1`|
|`io_sbuffer_1_bits_wline`|输出|`1`|
|`io_sbuffer_1_ready`|输入|`1`|
|`io_sbuffer_1_valid`|输出|`1`|
|`io_sqCancelCnt`|输出|`[5:0]`|
|`io_sqEmpty`|输出|`1`|
|`io_sqFull`|输出|`1`|
|`io_sta_storeAddrIn_0_valid`|输入|`1`|
|`io_sta_storeAddrIn_1_valid`|输入|`1`|
|`io_sta_storeMaskIn_0_valid`|输入|`1`|
|`io_sta_storeMaskIn_1_valid`|输入|`1`|
|`io_std_storeDataIn_0_valid`|输入|`1`|
|`io_std_storeDataIn_1_valid`|输入|`1`|
|`io_uncache_idResp_valid`|输入|`1`|
|`io_uncache_req_bits_nc`|输出|`1`|
|`io_uncache_req_ready`|输入|`1`|
|`io_uncache_req_valid`|输出|`1`|
|`io_uncache_resp_valid`|输入|`1`|

</details>

## 核验状态

已静态核对本表全部端口与当前生成RTL声明，正式条件无历史算子、内部寄存器、二级以下端口、模板索引或省略写法。所有lane与关键合法值在 `../scalar_catalog.json` 中逐条展开。本次没有仿真或覆盖模型实现；本模块独立静态review已完成，发现项与依据见 [公共队列组复查记录](../module_review_common_queues.md)。相关修正已合并到正式 `scalar_catalog.json`，并经过最终树独立复查。

## 本轮独立复查补充


当前合法配置不支持向量非缓存load返回，也不支持标量NC未对齐返回；对应 `ncOut` 的isvec=1、is128bit=1分类保留为排除项。有效执行报告本身仍可能携带这些属性，不能连带排除ldin或replay分类。

## 独立复查与统一采样门控

本文件的正式条件在 `MemBlock.clock` 上升沿更新前采样；`MemBlock.reset==0` 且当前观察实例的 `reset==0`，参与表达式的端口没有 X/Z 时才记录。多实例分别采集，当前 IO 事件不解释为未记录的历史过程。

[本模块独立复查记录](../module_review_common_queues.md)。当前有效/排除条目以正式 catalog 和最终汇总为准；复查记录中的数量保留各轮核验时点。
