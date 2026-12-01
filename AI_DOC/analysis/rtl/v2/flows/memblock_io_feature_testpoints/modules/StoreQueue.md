# StoreQueue IO层面功能特性

版本：V2；日期：2026-11-29；本次静态核验工作树HEAD为 `15101253e2874df71a3e8590d930a901d778a4d4`，不将其冒充为RTL生成时提交。

## 职责与分析边界

维护store分配，将独立到达的地址、数据和字节掩码归回SQ项；接收ROB提交，依序送Sbuffer或非缓存/维护通路，并服务load转发查询。

- Scala主要来源：`src/main/scala/xiangshan/mem/lsqueue/StoreQueue.scala:151`。
- Verilog准则：`build/rtl/StoreQueue.sv`；SHA-256：`6f0d67c9422a70d268260b79ce3bc5ff40dc5b0748c7570e1f25d37b60cd1490`。
- 实际实例：`MemBlock.inner_lsq.storeQueue`。
- 父模块接线：`build/rtl/LsqWrapper.sv:3580`；完整本模块端口与接线见 `../scalar_new_module_ports.json`。

## 条件与采样约定

所有正式条件仅组合本模块当前IO，在MemBlock时钟沿观察更新前端口，仅在顶层MemBlock reset及当前观察模块自身reset均为0时采集，并排除未知值。`valid && ready`只在真实ready存在时表示接收，无ready通道只以valid表示出现。各行是独立场景，属于同一功能的一组属性可共享仓，但不同lane或合法编码均已展开成独立条目。数据正确、顺序正确和异常优先级属于预期检查，不作为条件命中门控。

转发响应等跨拍、无响应有效位的场景不使用历史状态或内部寄存器补充条件，也不将本拍请求配旧响应。不能由当前IO组合证明的原拆分已收紧为查询输入或有明确valid的后级报告。

## 按接口功能分组的特性与完整条件

### 分配与地址／数据／掩码回填

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|SQ_ALLOC_0|分配入口 0 请求出现|`io_enq_req_0_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|上级 LsqWrapper 已按 needAlloc 门控；本模块实际无 canAccept/needAlloc/resp 端口，按 valid 记录。|
|SQ_ALLOC_1|分配入口 1 请求出现|`io_enq_req_1_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|上级 LsqWrapper 已按 needAlloc 门控；本模块实际无 canAccept/needAlloc/resp 端口，按 valid 记录。|
|SQ_ALLOC_2|分配入口 2 请求出现|`io_enq_req_2_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|上级 LsqWrapper 已按 needAlloc 门控；本模块实际无 canAccept/needAlloc/resp 端口，按 valid 记录。|
|SQ_ALLOC_3|分配入口 3 请求出现|`io_enq_req_3_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|上级 LsqWrapper 已按 needAlloc 门控；本模块实际无 canAccept/needAlloc/resp 端口，按 valid 记录。|
|SQ_ALLOC_4|分配入口 4 请求出现|`io_enq_req_4_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|上级 LsqWrapper 已按 needAlloc 门控；本模块实际无 canAccept/needAlloc/resp 端口，按 valid 记录。|
|SQ_ALLOC_5|分配入口 5 请求出现|`io_enq_req_5_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|上级 LsqWrapper 已按 needAlloc 门控；本模块实际无 canAccept/needAlloc/resp 端口，按 valid 记录。|
|SQ_FILL_storeAddrIn_0|store 地址回填端口 0 有效|`io_storeAddrIn_0_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|SQ_FILL_storeDataIn_0|store 数据回填端口 0 有效|`io_storeDataIn_0_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|SQ_FILL_storeMaskIn_0|store 字节掩码回填端口 0 有效|`io_storeMaskIn_0_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|SQ_ADDR_DATA_0|地址和数据回填端口 0 同拍出现|`io_storeAddrIn_0_valid && io_storeDataIn_0_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|数据接口未保留完整相同事务身份，不能宣称两者一定属于同一store。|
|SQ_FILL_storeAddrIn_1|store 地址回填端口 1 有效|`io_storeAddrIn_1_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|SQ_FILL_storeDataIn_1|store 数据回填端口 1 有效|`io_storeDataIn_1_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|SQ_FILL_storeMaskIn_1|store 字节掩码回填端口 1 有效|`io_storeMaskIn_1_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|SQ_ADDR_DATA_1|地址和数据回填端口 1 同拍出现|`io_storeAddrIn_1_valid && io_storeDataIn_1_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|数据接口未保留完整相同事务身份，不能宣称两者一定属于同一store。|

### 向量交接（本地接口）

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|SQ_VEC_FB_0|接收向量微操作完成反馈 0|`io_vecFeedback_0_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只是本地反馈入口；向量功能在独立专题展开。|
|SQ_VEC_FB_0_F0|向量反馈口0未要求清理相关队列项|`io_vecFeedback_0_valid && io_vecFeedback_0_bits_feedback_0 == 1'b0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|feedback[0]=FLUSH，表示清理/异常反馈；不能称为Cache命中或把它等同提交标志。VecBundle.scala:171–180、229。|
|SQ_VEC_FB_0_F1|向量反馈口0要求清理相关队列项|`io_vecFeedback_0_valid && io_vecFeedback_0_bits_feedback_0 == 1'b1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|feedback[0]=FLUSH，表示清理/异常反馈；不能称为Cache命中或把它等同提交标志。VecBundle.scala:171–180、229。|
|SQ_VEC_FB_1|接收向量微操作完成反馈 1|`io_vecFeedback_1_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只是本地反馈入口；向量功能在独立专题展开。|
|SQ_VEC_FB_1_F0|向量反馈口1未要求清理相关队列项|`io_vecFeedback_1_valid && io_vecFeedback_1_bits_feedback_0 == 1'b0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|feedback[0]=FLUSH，表示清理/异常反馈；不能称为Cache命中或把它等同提交标志。VecBundle.scala:171–180、229。|
|SQ_VEC_FB_1_F1|向量反馈口1要求清理相关队列项|`io_vecFeedback_1_valid && io_vecFeedback_1_bits_feedback_0 == 1'b1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|feedback[0]=FLUSH，表示清理/异常反馈；不能称为Cache命中或把它等同提交标志。VecBundle.scala:171–180、229。|

### 提交、排出与排空

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|SQ_EMPTY|队列报告已空|`io_sqEmpty`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|SQ_DEQ_1|收到1项出队数量报告|`io_sqDeq == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本拍观察的是寄存后的出队计数报告；不与当前队首属性拼接为同一批出队。LoadQueue计数最多8，StoreQueue最多2。|
|SQ_DEQ_2|收到2项出队数量报告|`io_sqDeq == 2`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|本拍观察的是寄存后的出队计数报告；不与当前队首属性拼接为同一批出队。LoadQueue计数最多8，StoreQueue最多2。|
|SQ_COMMIT_1|ROB通知提交 1 个标量store|`io_rob_scommit == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|当前配置CommitWidth=8；这是ROB提交输入，不是Cache写完成报告，向量提交另走反馈。|
|SQ_COMMIT_2|ROB通知提交 2 个标量store|`io_rob_scommit == 2`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|当前配置CommitWidth=8；这是ROB提交输入，不是Cache写完成报告，向量提交另走反馈。|
|SQ_COMMIT_3|ROB通知提交 3 个标量store|`io_rob_scommit == 3`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|当前配置CommitWidth=8；这是ROB提交输入，不是Cache写完成报告，向量提交另走反馈。|
|SQ_COMMIT_4|ROB通知提交 4 个标量store|`io_rob_scommit == 4`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|当前配置CommitWidth=8；这是ROB提交输入，不是Cache写完成报告，向量提交另走反馈。|
|SQ_COMMIT_5|ROB通知提交 5 个标量store|`io_rob_scommit == 5`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|当前配置CommitWidth=8；这是ROB提交输入，不是Cache写完成报告，向量提交另走反馈。|
|SQ_COMMIT_6|ROB通知提交 6 个标量store|`io_rob_scommit == 6`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|当前配置CommitWidth=8；这是ROB提交输入，不是Cache写完成报告，向量提交另走反馈。|
|SQ_COMMIT_7|ROB通知提交 7 个标量store|`io_rob_scommit == 7`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|当前配置CommitWidth=8；这是ROB提交输入，不是Cache写完成报告，向量提交另走反馈。|
|SQ_COMMIT_8|ROB通知提交 8 个标量store|`io_rob_scommit == 8`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|当前配置CommitWidth=8；这是ROB提交输入，不是Cache写完成报告，向量提交另走反馈。|
|SQ_FULL|store队列报告不能接收下一批分配|`io_sqFull`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|sqFull=!allowEnqueue；allowEnqueue以validCount<=StoreQueueSize-LSQStEnqWidth为界，不代表物理表项全占满。StoreQueue.scala:293、1562。|
|SQ_DEQ_VEC|排除：用当前队首向量标志标记已报告出队批次（排除）|`io_sqDeq != 0 && io_sqDeqIsVec`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|StoreQueue.scala:340–353将计数寄存，1184直接取当前deqPtr的isVec。保留原ID追踪排除，不能将同拍共现改称为同批向量出队。；排除原因：io_sqDeq是寄存后的出队数量，io_sqDeqIsVec反映当前已推进队首；当前两端口不能证明同批出队事务属于向量。|
|SQ_FORCE|发出加快Sbuffer排出提示|`io_force_write`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只是对Sbuffer的控制提示，不证明本拍已写Cache。|
|SQ_FLUSH_REQ|发出Sbuffer排空请求|`io_flushSbuffer_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|SQ_FLUSH_WAIT|Sbuffer排空请求尚未完成|`io_flushSbuffer_valid && !io_flushSbuffer_empty`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|SQ_WFI|请求休眠且store通路报告安全|`io_wfi_wfiReq && io_wfi_wfiSafe`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||

### 异常、重定向与取消

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|SQ_CANCEL|队列报告取消若干项|`io_sqCancelCnt != 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|取消数量输出有自身语义，不与本拍 redirect 强拼成同事务。|
|SQ_BR_REDIRECT|收到队列重定向|`io_brqRedirect_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|SQ_EXC_REDIRECT|收到异常地址重定向|`io_exceptionRedirect_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||

### 入口、结果与属性分类

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|SQ_sbuffer_SEND_0|提交 store 出口 0 被 Sbuffer 接收|`io_sbuffer_0_valid && io_sbuffer_0_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|SQ_sbuffer_BLOCK_0|提交 store 出口 0 被 Sbuffer 背压|`io_sbuffer_0_valid && !io_sbuffer_0_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|SQ_sbuffer_vecValid_0|送往Sbuffer的片段允许实际写字节|`io_sbuffer_0_valid && io_sbuffer_0_ready && io_sbuffer_0_bits_vecValid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|SQ_sbuffer_wline_0|送往Sbuffer的片段携带整行写标志|`io_sbuffer_0_valid && io_sbuffer_0_ready && io_sbuffer_0_bits_wline`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|单独wline分类不保证实际写字节；需同时vecValid=1才是有效整行写。|
|SQ_sbuffer_SEND_1|提交 store 出口 1 被 Sbuffer 接收|`io_sbuffer_1_valid && io_sbuffer_1_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|SQ_sbuffer_BLOCK_1|提交 store 出口 1 被 Sbuffer 背压|`io_sbuffer_1_valid && !io_sbuffer_1_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|SQ_sbuffer_vecValid_1|送往Sbuffer的片段允许实际写字节|`io_sbuffer_1_valid && io_sbuffer_1_ready && io_sbuffer_1_bits_vecValid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|SQ_sbuffer_wline_1|送往Sbuffer的片段携带整行写标志|`io_sbuffer_1_valid && io_sbuffer_1_ready && io_sbuffer_1_bits_wline`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|单独wline分类不保证实际写字节；需同时vecValid=1才是有效整行写。|
|CLASS_StoreQueue_io_sbuffer_0_vecValid_0|Sbuffer片段出口0：抑制实际字节写入|`io_sbuffer_0_valid && io_sbuffer_0_ready && io_sbuffer_0_bits_vecValid == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|vecValid表示该片段是否实际写字节，不是向量类型标志；标量异常也可能令它为0。|
|CLASS_StoreQueue_io_sbuffer_0_vecValid_1|Sbuffer片段出口0：允许实际字节写入|`io_sbuffer_0_valid && io_sbuffer_0_ready && io_sbuffer_0_bits_vecValid == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|vecValid表示该片段是否实际写字节，不是向量类型标志；标量异常也可能令它为0。|
|CLASS_StoreQueue_io_sbuffer_0_wline_0|Sbuffer片段出口0：未携带整行写标志|`io_sbuffer_0_valid && io_sbuffer_0_ready && io_sbuffer_0_bits_wline == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|wline表示整行写请求属性；若未同时要求vecValid=1，只统计标志，不宣称实际已写整行。|
|CLASS_StoreQueue_io_sbuffer_0_wline_1|Sbuffer片段出口0：携带整行写标志|`io_sbuffer_0_valid && io_sbuffer_0_ready && io_sbuffer_0_bits_wline == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|wline表示整行写请求属性；若未同时要求vecValid=1，只统计标志，不宣称实际已写整行。|
|CLASS_StoreQueue_io_sbuffer_1_vecValid_0|Sbuffer片段出口1：抑制实际字节写入|`io_sbuffer_1_valid && io_sbuffer_1_ready && io_sbuffer_1_bits_vecValid == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|vecValid表示该片段是否实际写字节，不是向量类型标志；标量异常也可能令它为0。|
|CLASS_StoreQueue_io_sbuffer_1_vecValid_1|Sbuffer片段出口1：允许实际字节写入|`io_sbuffer_1_valid && io_sbuffer_1_ready && io_sbuffer_1_bits_vecValid == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|vecValid表示该片段是否实际写字节，不是向量类型标志；标量异常也可能令它为0。|
|CLASS_StoreQueue_io_sbuffer_1_wline_0|Sbuffer片段出口1：未携带整行写标志|`io_sbuffer_1_valid && io_sbuffer_1_ready && io_sbuffer_1_bits_wline == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|wline表示整行写请求属性；若未同时要求vecValid=1，只统计标志，不宣称实际已写整行。|
|CLASS_StoreQueue_io_sbuffer_1_wline_1|Sbuffer片段出口1：携带整行写标志|`io_sbuffer_1_valid && io_sbuffer_1_ready && io_sbuffer_1_bits_wline == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|wline表示整行写请求属性；若未同时要求vecValid=1，只统计标志，不宣称实际已写整行。|

### 依赖、顺序与转发查询

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|SQ_FORWARD_0|load 转发查询 0 有效|`io_forward_0_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|转发响应无valid且晚一拍，不能用本拍query配旧mask。|
|SQ_FORWARD_1|load 转发查询 1 有效|`io_forward_1_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|转发响应无valid且晚一拍，不能用本拍query配旧mask。|
|SQ_FORWARD_2|load 转发查询 2 有效|`io_forward_2_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|转发响应无valid且晚一拍，不能用本拍query配旧mask。|

### 跨界拆分与出队协调

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|SQ_MA_MATCH|跨页store与当前SQ指针匹配|`io_maControl_toStoreQueue_crossPageWithHit`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|SQ_MA_ALLOW|跨页store匹配且未对齐缓冲允许取走|`io_maControl_toStoreQueue_crossPageWithHit && io_maControl_toStoreQueue_crossPageCanDeq`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|crossPageCanDeq表示未对齐缓冲已就绪，实际SQ出队还受DataBuffer握手限制；实际报告见SQ_MA_DEQ。|
|SQ_MA_DEQ|跨页store匹配且报告出队|`io_maControl_toStoreQueue_crossPageWithHit && io_maControl_toStoreMisalignBuffer_doDeq`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|SQ_MA_SAME_UOP|跨页向量store报告与SQ当前读指针同微操作|`io_maControl_toStoreQueue_withSamePtr`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|withSamePtr已在StoreMisalignBuffer内部包含sameUop、ROB匹配、跨页及就绪状态语义；只采集当前IO报告，不下钻其内部状态。见StoreMisalignBuffer.scala:231。|

### 非缓存与缓存维护

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|SQ_UC_REQ_1|非缓存请求被接收|`io_uncache_req_valid && io_uncache_req_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|SQ_UC_REQ_0|非缓存请求被背压|`io_uncache_req_valid && !io_uncache_req_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|SQ_UC_NC0|接收nc属性为0的非缓存请求|`io_uncache_req_valid && io_uncache_req_ready && io_uncache_req_bits_nc == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|SQ_UC_NC1|接收nc属性为1的非缓存请求|`io_uncache_req_valid && io_uncache_req_ready && io_uncache_req_bits_nc == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|SQ_UC_ID|收到非缓存ID映射|`io_uncache_idResp_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|SQ_UC_RESP|收到非缓存响应|`io_uncache_resp_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|SQ_UC_denied|非缓存响应带denied|`io_uncache_resp_valid && io_uncache_resp_bits_denied`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|SQ_UC_corrupt|非缓存响应带corrupt|`io_uncache_resp_valid && io_uncache_resp_bits_corrupt`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|SQ_mmioStout_1|mmioStout接口握手|`io_mmioStout_valid && io_mmioStout_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|SQ_mmioStout_0|mmioStout接口背压|`io_mmioStout_valid && !io_mmioStout_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|SQ_cboZeroStout_1|cboZeroStout接口握手|`io_cboZeroStout_valid && io_cboZeroStout_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|SQ_cboZeroStout_0|cboZeroStout接口背压|`io_cboZeroStout_valid && !io_cboZeroStout_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|SQ_cmoOpReq_1|cmoOpReq接口握手|`io_cmoOpReq_valid && io_cmoOpReq_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|SQ_cmoOpReq_0|cmoOpReq接口背压|`io_cmoOpReq_valid && !io_cmoOpReq_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|SQ_cmoOpResp_1|cmoOpResp接口握手|`io_cmoOpResp_valid && io_cmoOpResp_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|SQ_cmoOpResp_0|cmoOpResp接口背压|`io_cmoOpResp_valid && !io_cmoOpResp_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。||
|STOREQUEUE_CMO_0|缓存维护请求被接收：清洁，仅回写脏数据|`io_cmoOpReq_valid && io_cmoOpReq_ready && io_cmoOpReq_bits_opcode == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|CLEAN=0、FLUSH=1、INVAL=2；StoreQueue.scala:844 取 fuOpType[1:0]，对应 package.scala:590–594。|
|STOREQUEUE_CMO_1|缓存维护请求被接收：刷新，回写并失效|`io_cmoOpReq_valid && io_cmoOpReq_ready && io_cmoOpReq_bits_opcode == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|CLEAN=0、FLUSH=1、INVAL=2；StoreQueue.scala:844 取 fuOpType[1:0]，对应 package.scala:590–594。|
|STOREQUEUE_CMO_2|缓存维护请求被接收：失效，撤销缓存副本|`io_cmoOpReq_valid && io_cmoOpReq_ready && io_cmoOpReq_bits_opcode == 2`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|CLEAN=0、FLUSH=1、INVAL=2；StoreQueue.scala:844 取 fuOpType[1:0]，对应 package.scala:590–594。|
|CLASS_StoreQueue_io_uncache_req_nc_0|Uncache请求：未标记NC|`io_uncache_req_valid && io_uncache_req_ready && io_uncache_req_bits_nc == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|nc=0只表示未标记NC，仍可能是MMIO或缓存访问；不把它称为已经可缓存。|
|CLASS_StoreQueue_io_uncache_req_nc_1|Uncache请求：标记NC|`io_uncache_req_valid && io_uncache_req_ready && io_uncache_req_bits_nc == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|nc=0只表示未标记NC，仍可能是MMIO或缓存访问；不把它称为已经可缓存。|

## 合法性、裁剪与排除项

这是用户明确增加的二级边界例外，只观察StoreQueue自身端口。enq.needAlloc/canAccept/resp已裁剪；分配valid已由上级门控。storeAddrInRe没有独立valid，exceptionAddr无有效位，不能裸采。转发mask/invalid晚一拍且无resp.valid，只统计query输入。uncache.req.cmd因恒为写而被裁剪。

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
|`io_enq_req_0_valid`|输入|`1`|
|`io_enq_req_1_valid`|输入|`1`|
|`io_enq_req_2_valid`|输入|`1`|
|`io_enq_req_3_valid`|输入|`1`|
|`io_enq_req_4_valid`|输入|`1`|
|`io_enq_req_5_valid`|输入|`1`|
|`io_exceptionRedirect_valid`|输入|`1`|
|`io_flushSbuffer_empty`|输入|`1`|
|`io_flushSbuffer_valid`|输出|`1`|
|`io_force_write`|输出|`1`|
|`io_forward_0_valid`|输入|`1`|
|`io_forward_1_valid`|输入|`1`|
|`io_forward_2_valid`|输入|`1`|
|`io_maControl_toStoreMisalignBuffer_doDeq`|输出|`1`|
|`io_maControl_toStoreQueue_crossPageCanDeq`|输入|`1`|
|`io_maControl_toStoreQueue_crossPageWithHit`|输入|`1`|
|`io_maControl_toStoreQueue_withSamePtr`|输入|`1`|
|`io_mmioStout_ready`|输入|`1`|
|`io_mmioStout_valid`|输出|`1`|
|`io_rob_scommit`|输入|`[3:0]`|
|`io_sbuffer_0_bits_vecValid`|输出|`1`|
|`io_sbuffer_0_bits_wline`|输出|`1`|
|`io_sbuffer_0_ready`|输入|`1`|
|`io_sbuffer_0_valid`|输出|`1`|
|`io_sbuffer_1_bits_vecValid`|输出|`1`|
|`io_sbuffer_1_bits_wline`|输出|`1`|
|`io_sbuffer_1_ready`|输入|`1`|
|`io_sbuffer_1_valid`|输出|`1`|
|`io_sqCancelCnt`|输出|`[5:0]`|
|`io_sqDeq`|输出|`[1:0]`|
|`io_sqDeqIsVec`|输出|`1`|
|`io_sqEmpty`|输出|`1`|
|`io_sqFull`|输出|`1`|
|`io_storeAddrIn_0_valid`|输入|`1`|
|`io_storeAddrIn_1_valid`|输入|`1`|
|`io_storeDataIn_0_valid`|输入|`1`|
|`io_storeDataIn_1_valid`|输入|`1`|
|`io_storeMaskIn_0_valid`|输入|`1`|
|`io_storeMaskIn_1_valid`|输入|`1`|
|`io_uncache_idResp_valid`|输入|`1`|
|`io_uncache_req_bits_nc`|输出|`1`|
|`io_uncache_req_ready`|输入|`1`|
|`io_uncache_req_valid`|输出|`1`|
|`io_uncache_resp_bits_corrupt`|输入|`1`|
|`io_uncache_resp_bits_denied`|输入|`1`|
|`io_uncache_resp_valid`|输入|`1`|
|`io_vecFeedback_0_bits_feedback_0`|输入|`1`|
|`io_vecFeedback_0_bits_feedback_1`|输入|`1`|
|`io_vecFeedback_0_valid`|输入|`1`|
|`io_vecFeedback_1_bits_feedback_0`|输入|`1`|
|`io_vecFeedback_1_bits_feedback_1`|输入|`1`|
|`io_vecFeedback_1_valid`|输入|`1`|
|`io_wfi_wfiReq`|输入|`1`|
|`io_wfi_wfiSafe`|输出|`1`|

</details>

## 核验状态

已静态核对本表全部端口与当前生成RTL声明，正式条件无历史算子、内部寄存器、二级以下端口、模板索引或省略写法。所有lane与关键合法值在 `../scalar_catalog.json` 中逐条展开。本次没有仿真或覆盖模型实现；本模块独立静态review已完成，发现项与依据见 [公共队列组复查记录](../module_review_common_queues.md)。相关修正已合并到正式 `scalar_catalog.json`，并经过最终树独立复查。

## 本轮独立复查补充

向量反馈中的 `feedback_0` 是FLUSH清理标志，不是Cache命中。StoreQueue实际还保留 `feedback_1` 提交标志；LoadQueue没有该端口。出队数量是寄存后的报告，禁止与当前队首属性强行拼成同一批事务。

`vecValid`表示是否允许实际写字节，标量异常也可能令它为0。`sqFull`表示admission门槛不足，不是物理项全部占满。`SQ_DEQ_VEC`因无法证明同一批出队事务属于向量而列为排除项。

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|SQ_VEC_FB_0_COMMIT0|向量反馈口0未报告微操作提交|`io_vecFeedback_0_valid && io_vecFeedback_0_bits_feedback_1 == 1'b0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|feedback[1]=COMMIT，表示merge buffer提交一个微操作；与FLUSH bit0分别分类，不新增全交叉。LoadQueue实际无bit1端口，不向LoadQueue补造。|
|SQ_VEC_FB_0_COMMIT1|向量反馈口0报告微操作提交|`io_vecFeedback_0_valid && io_vecFeedback_0_bits_feedback_1 == 1'b1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|feedback[1]=COMMIT，表示merge buffer提交一个微操作；与FLUSH bit0分别分类，不新增全交叉。LoadQueue实际无bit1端口，不向LoadQueue补造。|
|SQ_VEC_FB_1_COMMIT0|向量反馈口1未报告微操作提交|`io_vecFeedback_1_valid && io_vecFeedback_1_bits_feedback_1 == 1'b0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|feedback[1]=COMMIT，表示merge buffer提交一个微操作；与FLUSH bit0分别分类，不新增全交叉。LoadQueue实际无bit1端口，不向LoadQueue补造。|
|SQ_VEC_FB_1_COMMIT1|向量反馈口1报告微操作提交|`io_vecFeedback_1_valid && io_vecFeedback_1_bits_feedback_1 == 1'b1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|feedback[1]=COMMIT，表示merge buffer提交一个微操作；与FLUSH bit0分别分类，不新增全交叉。LoadQueue实际无bit1端口，不向LoadQueue补造。|

## 独立复查与统一采样门控

本文件的正式条件在 `MemBlock.clock` 上升沿更新前采样；`MemBlock.reset==0` 且当前观察实例的 `reset==0`，参与表达式的端口没有 X/Z 时才记录。多实例分别采集，当前 IO 事件不解释为未记录的历史过程。

[本模块独立复查记录](../module_review_common_queues.md)。当前有效/排除条目以正式 catalog 和最终汇总为准；复查记录中的数量保留各轮核验时点。
