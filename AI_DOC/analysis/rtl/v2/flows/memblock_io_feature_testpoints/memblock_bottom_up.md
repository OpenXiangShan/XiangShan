# 从内部模块IO自底向上汇总MemBlock特性

版本：V2；日期：2026-11-29；方向：自底向上。本文只从已复查24模块的IO职责、当前生成Verilog与真实接线归纳，没有读取另一分析视角。基于主agent确认的冻结目录，已完成独立静态复查，结论见review_bottom_up.md。

## 术语与观察边界

- IO指模块外部端口，当前IO组合只观察同一采样沿的端口值。valid表示当前事件出现；只有真实ready存在时，valid且ready才表示接收。
- condition是场景命中条件；数据、权限、顺序和副作用正确性是独立预期检查，不能用检查成功作为场景门控。
- lane表示一条实际物理通道。本文实例示例只展开真实第一个实例，源目录列出其余适用实例；不得任意推广到被裁剪或接常量的实例。
- ROB是后端指令次序标识；SQ/LQ分别是store/load队列。NC表示非缓存属性，MMIO表示设备访问属性，PBMT是页表内存类型；三者不能互相替代。
- PMP是物理访问保护，PMA是物理区域属性。FOF是首故障向量读，后续元素故障可缩短有效长度VL。

观察范围为16个公共模块、6个向量模块、2个预取模块。TLB三种RTL变体合为一个家族，LQ/SQ是唯一额外展开的二级观察边界。不展开L2TLBWrapper、PTWRepeaterNB、互连桥接、寄存流水、复位、性能、MBIST及其他二级以下模块；为说明延迟可引用接线事实，但它们不成为新增condition观察边界。

所有采集均要求MemBlock顶层reset和条件涉及的每个实际模块自身reset为0；组合MemExeUnit无reset，仅用顶层门控。下面展开条件已带这些门控，重复的本地!reset不影响含义。多时钟域或未知值不能作为命中。

## 24模块如何贡献顶层能力

|模块|从IO抽象出的贡献|
|---|---|
|[LoadUnit](modules/LoadUnit.md)|接收普通读地址与共享向量/重试/拆分工作；发出翻译、Cache与store转发查询，发布数据结果、重放原因和预取训练。|
|[StoreUnit](modules/StoreUnit.md)|执行store地址与字节掩码工作，把地址发布到SQ；返回发射反馈和异常，向跨界路径与向量合并路径发布报告。|
|[MemExeUnit](modules/MemExeUnit.md)|组合转送独立store数据及SQ身份，本模块没有内部缓冲；与地址完成是不同的接口事件。|
|[LoadMisalignBuffer](modules/LoadMisalignBuffer.md)|接收跨界读移交，发出子请求并收集子响应，再给普通或向量结果边界。|
|[StoreMisalignBuffer](modules/StoreMisalignBuffer.md)|接收跨界写地址移交，收集子响应并向SQ报告跨页匹配/就绪，与SQ实际出队信号交接。|
|[AtomicsUnit](modules/AtomicsUnit.md)|汇集LR/SC、AMO和AMOCAS地址数据，协调排序排空，再经翻译和Cache原子接口发布结果。|
|[LsqWrapper](modules/LsqWrapper.md)|把后端分配和执行报告路由到LQ/SQ，汇集重放、顺序回滚、Sbuffer排出、Uncache和CMO接口。|
|[LoadQueue](modules/LoadQueue.md)|保存读队列分配与完成关系，接收store发布，发起重放、处理顺序查询及非缓存数据返回；本次显式允许的二级观察边界。|
|[StoreQueue](modules/StoreQueue.md)|归并独立地址/数据/掩码及提交信息，排出store片段，服务load转发并协调跨页与非缓存/维护访问；本次显式允许的二级边界。|
|[Sbuffer](modules/Sbuffer.md)|接受可写或抑制写入的片段，暂存有效字节并向Cache发写请求，提供转发查询和排空状态。|
|[DCacheWrapper](modules/DCacheWrapper.md)|共享普通读、store、原子与维护入口；连接一致性总线，报告缺失、重试、前递、释放及错误。|
|[Uncache](modules/Uncache.md)|将NC/设备读写转换为总线访问，发布ID映射与响应，并给出排空、休眠安全及store错误。|
|[TLBNonBlock](modules/TLBNonBlock.md)|以实际load变体为代表，在同一族文档核对store/prefetch差异；向外给翻译结果、PBMT、故障及页表请求。|
|[PTWNewFilter](modules/PTWNewFilter.md)|合并8路页表查询，向共享L2TLB请求口发送工作，按组返回与提供重试提示；不展开被排除的L2TLBWrapper。|
|[PMP](modules/PMP.md)|接收CSR配置写，发布32项PMP与32项PMA配置；配置输入出现不等于某个访问被拒绝。|
|[PMPChecker_12](modules/PMPChecker_12.md)|用当前命令、物理地址、权限与配置检查输入定义场景；响应晚一拍且无resp_valid，不能与当前输入拼接。|
|[VLSplitImp](modules/VLSplitImp.md)|按向量读模式、宽度、掩码和起点，输出活动读片段并申请合并资源。|
|[VSSplitImp](modules/VSSplitImp.md)|按向量写配置输出地址与数据工作，申请写合并资源并协调反馈。|
|[VLMergeBufferImp](modules/VLMergeBufferImp.md)|接收读片段数据与异常，按布局汇集并向后端、队列和FOF路径报告。|
|[VSMergeBufferImp](modules/VSMergeBufferImp.md)|汇总写片段反馈，报告需要部分重试或完成的微操作及异常。|
|[VSegmentUnit](modules/VSegmentUnit.md)|把每元素多个字段的向量分段工作转成共享翻译、Cache读或Sbuffer写访问，并发布结果。|
|[VfofBuffer](modules/VfofBuffer.md)|收集同一FOF指令的长度反馈，为末尾长度修正微操作给出最终VL。|
|[SMSPrefetcher](modules/SMSPrefetcher.md)|利用读训练、淘汰与策略输入生成空间模式候选，翻译后发布L2预取；当前不产生有效L1请求。|
|[L1Prefetcher](modules/L1Prefetcher.md)|接收流式/步长训练，经候选翻译向L1请求与L2/L3地址发布边界提供预取。|

## 从模块交接形成的一级特性

一级按外部可理解的功能组织，二级按子功能，三级按当前接口场景组，四级是具体场景。最多使用四级，不为凑满五级添加空层。全部有效叶子的ID和路径见 [bottom_up_mapping.json](bottom_up_mapping.json)；该文件通过source_id引用原目录的精确condition、实际实例与证据，排除项另列且不进入有效树。

|一级特性|有效叶子数|二级子特性|
|---|---|---|
|请求接入与队列资源|56|共享队列接入与资源报告；load队列资源报告；store队列资源报告；队列分配申请；队列释放与提交报告|
|读访问与数据供给|113|读工作执行与返回；缺失数据与MSHR供数；读执行报告属性；Cache读取服务；后端读工作与结果|
|store提交与缓存写出|113|独立store数据通路；store地址工作与反馈；已提交store片段缓冲与写出；store地址数据归并与排出；缓存写出与重试；store地址数据归并与提交排出；后端写工作与反馈；store缓冲与Cache交接|
|地址翻译与物理访问保护|838|store地址翻译交接；读地址翻译交接；显式虚拟化访存命令；翻译请求与地址语义；翻译响应与访问属性；缺失后共享服务请求；地址空间上下文与失效；页表补充返回；共享页表查询与广播；保护与区域属性配置；物理地址检查输入|
|访存依赖与重新执行|198|store与load顺序关系；读依赖检查与重新发射；读重新发射与供数报告；store供数与转发查询；load依赖检查与重新发射；store供数与顺序关系；load重新发射；load重新发射与供数报告；等待数据与翻译唤醒；store供数与转发报告|
|跨界与未对齐访问|91|跨界移交与子结果；跨界子访问处理；跨界移交与清理；跨页store与SQ协调；跨界访问异常；跨界子访问属性|
|原子访存|102|原子工作与结果交接；原子排序前置要求；原子地址与权限；Cache原子访问；原子操作种类；原子异常与错误；地址数据微操作关联|
|向量访存|489|复用公共访存执行通路；向量跨界与跨页协调；向量完成与队列回馈；向量读配置与片段生成；向量写配置与片段生成；向量读结果汇集；向量写完成汇集；多字段分段访存；首故障长度修正；复用公共翻译通路；后端向量交接；拆分与结果汇集边界交接|
|预取|155|软件预取提示；训练与预取发布交接；空间访问模式预取；流式与步长预取；预取地址翻译共享服务|
|缓存一致性与维护|43|缓存维护访问；对外缓存一致性交互；缓存维护地址工作；缓存维护往返交接|
|非缓存与设备访问|111|load非缓存访问；非缓存共享接口；设备访问结果；非缓存请求到总线及返回；共享执行报告的内存属性；store非缓存访问；设备访问与后端协作|
|异常调试与全局清理|83|重定向与回滚清理；store通路排空；排空、休眠与错误；普通读异常与调试；普通store异常与调试；重定向及store通路清理；异常与调试动作|

### 请求接入与队列资源

LsqWrapper先把六个分配槽按needAlloc[0]/[1]送往LQ/SQ，队列再报告空、admission门槛和释放数量。由这些IO只能确认申请和资源报告；无法只用valid断定redirect过滤之后一定完成分配。这里将申请、资源、数量分别成场景，不与本拍取消计数强拼同一指令。

以下四例是独立场景，不要求四者同拍成立。路径最后一级采用具体接口事件，来源ID保留可追溯性：

|来源ID与完整功能路径|真实层次IO组合|
|---|---|
|`TOP_ALLOC_0_0`：请求接入与队列资源 → 队列分配申请 → 后端六槽LQ/SQ选择 → 分配槽0出现读队列分配请求|`!MemBlock.reset && (MemBlock.io_ooo_to_mem_enqLsq_req_0_valid && MemBlock.io_ooo_to_mem_enqLsq_needAlloc_0[0])`|
|`LQ_DEQ_1`：请求接入与队列资源 → load队列资源报告 → 分配申请、空状态及释放数量 → 收到1项出队数量报告|`!MemBlock.reset && !MemBlock.inner_lsq.loadQueue.reset && (MemBlock.inner_lsq.loadQueue.io_lqDeq == 1)`|
|`SQ_FULL`：请求接入与队列资源 → store队列资源报告 → 申请、容量门槛与数量 → store队列报告不能接收下一批分配|`!MemBlock.reset && !MemBlock.inner_lsq.storeQueue.reset && (MemBlock.inner_lsq.storeQueue.io_sqFull)`|
|`LSQ-21_03_0_0_0`：请求接入与队列资源 → 共享队列接入与资源报告 → LQ/SQ分配申请及空状态 → load与store队列同时报告空|`!MemBlock.reset && !MemBlock.inner_lsq.reset && (MemBlock.inner_lsq.io_lqEmpty && MemBlock.inner_lsq.io_sqEmpty)`|

### 读访问与数据供给

LoadUnit与DCacheWrapper构成读访问服务边界：执行口提出请求，Cache返回缺失或提供所需数据，MemBlock再向后端发布写回和寄存器唤醒。Cache请求和响应隔着流水级，不合成“同一条读从进入到完成”的单拍条件；MSHR匹配与数据就绪也分开。共享Cache口没有类型限定时仍可包含向量片段或预取，只有明确标量入口或isvec=0条件称标量。

以下四例是独立场景，不要求四者同拍成立。路径最后一级采用具体接口事件，来源ID保留可追溯性：

|来源ID与完整功能路径|真实层次IO组合|
|---|---|
|`LDU-01`：读访问与数据供给 → 读工作执行与返回 → 入口竞争、Cache请求与普通结果 → 标量入口请求被接收|`!MemBlock.reset && !MemBlock.inner_LoadUnit_0.reset && (!MemBlock.inner_LoadUnit_0.reset && (MemBlock.inner_LoadUnit_0.io_ldin_valid && MemBlock.inner_LoadUnit_0.io_ldin_ready))`|
|`DCACHEWRAPPER_04_L0`：读访问与数据供给 → Cache读取服务 → 接收、背压、缺失与流水控制 → 读取缺失返回|`!MemBlock.reset && !MemBlock.inner_dcache.reset && (MemBlock.inner_dcache.io_lsu_load_0_resp_valid && MemBlock.inner_dcache.io_lsu_load_0_resp_bits_miss)`|
|`LDU_MSHR_DATA_READY`：读访问与数据供给 → 缺失数据与MSHR供数 → 有效匹配、所需数据及错误 → 匹配MSHR已备好所需beat数据|`!MemBlock.reset && !MemBlock.inner_LoadUnit_0.reset && (!MemBlock.inner_LoadUnit_0.reset && MemBlock.inner_LoadUnit_0.io_forward_mshr_forward_result_valid && MemBlock.inner_LoadUnit_0.io_forward_mshr_forward_mshr)`|
|`TOP_LD_WAKEUP_0`：读访问与数据供给 → 后端读工作与结果 → 操作种类、写回及寄存器唤醒 → 读唤醒口0发布目标寄存器|`!MemBlock.reset && (!MemBlock.reset && (MemBlock.io_mem_to_ooo_wakeup_0_valid))`|

### store提交与缓存写出

StoreUnit负责地址/掩码，MemExeUnit负责数据，它们独立发布到SQ；StoreQueue根据提交与片段属性把工作排给Sbuffer，Sbuffer再经真实直连写请求口交给Cache。地址和数据同拍有效只说明并发，除非有完整身份比较不能说属于同一store。vecValid控制是否实际写字节，既可用于向量无效片段，也可抑制标量异常写入。

以下四例是独立场景，不要求四者同拍成立。路径最后一级采用具体接口事件，来源ID保留可追溯性：

|来源ID与完整功能路径|真实层次IO组合|
|---|---|
|`STD-01`：store提交与缓存写出 → 独立store数据通路 → 数据接收、组合输出及SQ身份 → 接收一份 store 数据|`!MemBlock.reset && (MemBlock.inner_stdExeUnits_0.io_in_valid && MemBlock.inner_stdExeUnits_0.io_in_ready)`|
|`SQ_COMMIT_1`：store提交与缓存写出 → store地址数据归并与提交排出 → 回填、同拍输入、标量提交及有效片段 → ROB通知提交 1 个标量store|`!MemBlock.reset && !MemBlock.inner_lsq.storeQueue.reset && (MemBlock.inner_lsq.storeQueue.io_rob_scommit == 1)`|
|`SB_TWO_VALID_SAME_LINE`：store提交与缓存写出 → 已提交store片段缓冲与写出 → 实际写入许可、行关系、背压及Cache响应 → 两路有效写片段同拍被接收且地址属于同一缓存行|`!MemBlock.reset && !MemBlock.inner_sbuffer.reset && (MemBlock.inner_sbuffer.io_in_0_valid && MemBlock.inner_sbuffer.io_in_0_ready && MemBlock.inner_sbuffer.io_in_0_bits_vecValid && MemBlock.inner_sbuffer.io_in_1_valid && MemBlock.inner_sbuffer.io_in_1_ready && MemBlock.inner_sbuffer.io_in_1_bits_vecValid && MemBlock.inner_sbuffer.io_in_0_bits_addr[47:6] == MemBlock.inner_sbuffer.io_in_1_bits_addr[47:6])`|
|`X_SB_DCACHE_ACCEPT`：store提交与缓存写出 → store缓冲与Cache交接 → 入口背压或写请求握手 → Sbuffer与DCache存储接口同拍握手|`!MemBlock.reset && !MemBlock.inner_dcache.reset && !MemBlock.inner_sbuffer.reset && ((MemBlock.inner_sbuffer.io_dcache_req_valid && MemBlock.inner_sbuffer.io_dcache_req_ready) && (MemBlock.inner_dcache.io_lsu_store_req_valid && MemBlock.inner_dcache.io_lsu_store_req_ready))`|

### 地址翻译与物理访问保护

执行单元先提出翻译工作，TLBNonBlock返回物理地址、PBMT与故障；缺失走PTWNewFilter共享请求/广播返回。PMP配置层和PMPChecker输入层提供物理保护/区域属性边界。它们形成共享能力，不能全部命名为标量。预取专属标记、L1预取器独占的load TLB通道3以及SMS对应PTW input6归预取。prefetch命名变体的lane1实际来自外部l2_tlb_req，允许非预取命令；对应PTW input7、input6/7地址关系和组6返回仅证明共享组事件，仍留本公共翻译分支。TLB大小编码4已核实为16字节向量片段，归向量。SFENCE/权限输入只说明当前配置输入与请求共现，不宣称延迟后的有效CSR上下文。

以下四例是独立场景，不要求四者同拍成立。路径最后一级采用具体接口事件，来源ID保留可追溯性：

|来源ID与完整功能路径|真实层次IO组合|
|---|---|
|`TLB-L0-REQ`：地址翻译与物理访问保护 → 翻译请求与地址语义 → 访问命令、地址检查、大小与取消输入 → load 变体通道 0 出现翻译请求|`!MemBlock.reset && !MemBlock.inner_dtlb_ld_tlb_ld.reset && (!MemBlock.inner_dtlb_ld_tlb_ld.reset && (MemBlock.inner_dtlb_ld_tlb_ld.io_requestor_0_req_valid))`|
|`PTWF-BACKPRESSURE`：地址翻译与物理访问保护 → 共享页表查询与广播 → 多路请求、地址关系与共享出口 → 共享页表请求遇到背压|`!MemBlock.reset && !MemBlock.inner_dtlbRepeater.reset && (!MemBlock.inner_dtlbRepeater.reset && (MemBlock.inner_dtlbRepeater.io_ptw_req_0_valid && !MemBlock.inner_dtlbRepeater.io_ptw_req_0_ready))`|
|`PMP-PMP-ADDR0`：地址翻译与物理访问保护 → 保护与区域属性配置 → PMP配置写入 → 写 pmpaddr0 地址配置输入|`!MemBlock.reset && !MemBlock.inner_pmp.reset && (!MemBlock.inner_pmp.reset && (MemBlock.inner_pmp.io_distribute_csr_w_valid && MemBlock.inner_pmp.io_distribute_csr_w_bits_addr == 12'h3b0))`|
|`PMPC-CMD0`：地址翻译与物理访问保护 → 物理地址检查输入 → 命令、模式与区域配置 → 读检查请求出现|`!MemBlock.reset && !MemBlock.inner_pmp_checkers_0.reset && (!MemBlock.inner_pmp_checkers_0.reset && (MemBlock.inner_pmp_checkers_0.io_req_valid && MemBlock.inner_pmp_checkers_0.io_req_bits_cmd == 3'd0))`|

### 访存依赖与重新执行

load分别查询SQ、Sbuffer与Uncache供数，执行报告可带完整转发或选中的重放原因；LQ处理读读/读写顺序查询，并把重放出口直接交给LoadUnit。供数查询无响应valid时仅统计当前查询，不能把当前查询配旧mask；完整转发报告只说明请求字节掩码被覆盖，不证明数值正确，也不反推具体供数方。

以下四例是独立场景，不要求四者同拍成立。路径最后一级采用具体接口事件，来源ID保留可追溯性：

|来源ID与完整功能路径|真实层次IO组合|
|---|---|
|`LDU-10_01_0_0_0`：访存依赖与重新执行 → 读依赖检查与重新发射 → 转发、顺序检查或重试 → 向SQ发起store转发查询|`!MemBlock.reset && !MemBlock.inner_LoadUnit_0.reset && (!MemBlock.inner_LoadUnit_0.reset && (MemBlock.inner_LoadUnit_0.io_lsq_forward_valid))`|
|`LQ_CAUSE_0_2`：访存依赖与重新执行 → load依赖检查与重新发射 → 重放原因、顺序查询、store发布及唤醒提示 → load报告口0携带重放原因：store转发数据尚未就绪|`!MemBlock.reset && !MemBlock.inner_lsq.loadQueue.reset && (MemBlock.inner_lsq.loadQueue.io_ldu_ldin_0_valid && MemBlock.inner_lsq.loadQueue.io_ldu_ldin_0_bits_rep_info_cause_2)`|
|`X_LD_REPLAY_INPUT_0`：访存依赖与重新执行 → load重新发射 → 队列与执行口真实直连 → LoadUnit0接收LSQ重放通道0|`!MemBlock.reset && !MemBlock.inner_LoadUnit_0.reset && !MemBlock.inner_lsq.reset && ((MemBlock.inner_lsq.io_replay_0_valid && MemBlock.inner_lsq.io_replay_0_ready) && (MemBlock.inner_LoadUnit_0.io_replay_valid && MemBlock.inner_LoadUnit_0.io_replay_ready))`|
|`LQ_RAR_REPORT_0`：访存依赖与重新执行 → load依赖检查与重新发射 → 重放原因、顺序查询、store发布及唤醒提示 → 读读查询 0 返回重取指令标志|`!MemBlock.reset && !MemBlock.inner_lsq.loadQueue.reset && (MemBlock.inner_lsq.loadQueue.io_ldu_ldld_nuke_query_0_resp_valid && MemBlock.inner_lsq.loadQueue.io_ldu_ldld_nuke_query_0_resp_bits_rep_frm_fetch)`|

### 跨界与未对齐访问

公共跨界边界包含移交、子请求、子响应和普通结果；store还通过crossPageWithHit/crossPageCanDeq/doDeq与SQ协调。这里按当前接口阶段拆开，不用内部状态推断“第一半已成功后第二半故障”。同一缓冲中的明确向量接口和isvec=1条件归向量分支，共享未限定入口仍保留共享含义。

以下四例是独立场景，不要求四者同拍成立。路径最后一级采用具体接口事件，来源ID保留可追溯性：

|来源ID与完整功能路径|真实层次IO组合|
|---|---|
|`LMA-04`：跨界与未对齐访问 → 跨界移交与子结果 → 入口、子请求及普通结果 → 拆分子load被接收|`!MemBlock.reset && !MemBlock.inner_loadMisalignBuffer.reset && (!MemBlock.inner_loadMisalignBuffer.reset && (MemBlock.inner_loadMisalignBuffer.io_splitLoadReq_valid && MemBlock.inner_loadMisalignBuffer.io_splitLoadReq_ready))`|
|`LMA_REPLAY_CAUSE_2`：跨界与未对齐访问 → 跨界子访问处理 → 子响应与重试原因 → 子load报告重试：store转发数据未就绪|`!MemBlock.reset && !MemBlock.inner_loadMisalignBuffer.reset && (!MemBlock.inner_loadMisalignBuffer.reset && (MemBlock.inner_loadMisalignBuffer.io_splitLoadResp_valid && MemBlock.inner_loadMisalignBuffer.io_splitLoadResp_bits_rep_info_cause_2))`|
|`SMA_CROSSPAGE_DEQ`：跨界与未对齐访问 → 跨页store与SQ协调 → 匹配、就绪与实际出队报告 → 匹配跨页store在本拍出队|`!MemBlock.reset && !MemBlock.inner_storeMisalignBuffer.reset && (!MemBlock.inner_storeMisalignBuffer.reset && (MemBlock.inner_storeMisalignBuffer.io_sqControl_toStoreQueue_crossPageWithHit && MemBlock.inner_storeMisalignBuffer.io_sqControl_toStoreMisalignBuffer_doDeq))`|
|`SQ_MA_ALLOW`：跨界与未对齐访问 → 跨页store与SQ协调 → 匹配、就绪与实际出队报告 → 跨页store匹配且未对齐缓冲允许取走|`!MemBlock.reset && !MemBlock.inner_lsq.storeQueue.reset && (MemBlock.inner_lsq.storeQueue.io_maControl_toStoreQueue_crossPageWithHit && MemBlock.inner_lsq.storeQueue.io_maControl_toStoreQueue_crossPageCanDeq)`|

### 原子访存

AtomicsUnit把地址与数据序号组合成LR/SC、AMO或比较交换工作，先请求旧store通路排空，再访问翻译与Cache原子口，最终给后端结果/触发动作。每一步按自身IO有效窗口计分。当前原子flush.valid本身表示等待非空，valid与empty同时为1的旧跨模块目标不可达，已在排除清单；排空结束不能从这个错误组合观察。LR/SC成功与AMOCAS数据比较正确性需要独立事务检查。

以下四例是独立场景，不要求四者同拍成立。路径最后一级采用具体接口事件，来源ID保留可追溯性：

|来源ID与完整功能路径|真实层次IO组合|
|---|---|
|`AMO_OP_002`：原子访存 → 原子操作种类 → LR、SC、AMO与比较交换 → LR.W地址微操作接收|`!MemBlock.reset && !MemBlock.inner_atomicsUnit.reset && (!MemBlock.inner_atomicsUnit.reset && (MemBlock.inner_atomicsUnit.io_in_valid && MemBlock.inner_atomicsUnit.io_in_ready && MemBlock.inner_atomicsUnit.io_in_bits_uop_fuOpType[5:0] == 6'd2))`|
|`AMOCASQ_ADDR_UOP_0`：原子访存 → 地址数据微操作关联 → AMOCAS序号与数据入口 → AMOCAS.Q地址微操作序号0被接收|`!MemBlock.reset && !MemBlock.inner_atomicsUnit.reset && (!MemBlock.inner_atomicsUnit.reset && (MemBlock.inner_atomicsUnit.io_in_valid && MemBlock.inner_atomicsUnit.io_in_ready && MemBlock.inner_atomicsUnit.io_in_bits_uop_fuOpType[5:0] == 6'd44 && MemBlock.inner_atomicsUnit.io_in_bits_uop_fuOpType[8:6] == 3'd0))`|
|`AMO-04`：原子访存 → 原子排序前置要求 → 旧store与非缓存通路排空 → 原子单元请求排空旧store通路|`!MemBlock.reset && !MemBlock.inner_atomicsUnit.reset && (!MemBlock.inner_atomicsUnit.reset && (MemBlock.inner_atomicsUnit.io_flush_sbuffer_valid && !MemBlock.inner_atomicsUnit.io_flush_sbuffer_empty))`|
|`AMO_TRIGGER_OUT_0`：原子访存 → 原子异常与错误 → 翻译或Cache结果报告 → 原子单元有效写回报告断点动作|`!MemBlock.reset && !MemBlock.inner_atomicsUnit.reset && (!MemBlock.inner_atomicsUnit.reset && (MemBlock.inner_atomicsUnit.io_out_valid && MemBlock.inner_atomicsUnit.io_out_bits_uop_trigger == 4'd0))`|

### 向量访存

由六个向量专属模块组成完整工作面：拆分器按连续/步长/索引、EEW、VL和掩码产生片段；合并器申请接口与拆分器直接交接，再收集公共执行通路返回；分段操作另外借用共享翻译/Cache/Sbuffer；FOF按同ROB长度反馈修正VL。公共模块的向量专属口、isvec=1和队列向量反馈也回收到这一分支。合并接口握手不证明redirect过滤后实际建项，hit反馈也不等于最终内存写成功。

以下四例是独立场景，不要求四者同拍成立。路径最后一级采用具体接口事件，来源ID保留可追溯性：

|来源ID与完整功能路径|真实层次IO组合|
|---|---|
|`VLSP-01`：向量访存 → 向量读配置与片段生成 → 拆分入口与反馈 → 接收连续地址向量读|`!MemBlock.reset && !MemBlock.inner_vlSplit_0.reset && (!MemBlock.inner_vlSplit_0.reset && (MemBlock.inner_vlSplit_0.io_in_valid && MemBlock.inner_vlSplit_0.io_in_ready && MemBlock.inner_vlSplit_0.io_in_bits_uop_fuOpType == 9'h080))`|
|`X_VLSplitImp_MERGE`：向量访存 → 拆分与结果汇集边界交接 → 真实直连合并申请 → 向量读拆分与合并申请同拍交接|`!MemBlock.reset && !MemBlock.inner_vlMergeBuffer.reset && !MemBlock.inner_vlSplit_0.reset && ((MemBlock.inner_vlSplit_0.io_toMergeBuffer_req_valid && MemBlock.inner_vlSplit_0.io_toMergeBuffer_req_ready) && (MemBlock.inner_vlMergeBuffer.io_fromSplit_0_req_valid && MemBlock.inner_vlMergeBuffer.io_fromSplit_0_req_ready))`|
|`VSM-04`：向量访存 → 向量写完成汇集 → 合并申请与结果反馈 → 写片段反馈报告 hit=1|`!MemBlock.reset && !MemBlock.inner_vsMergeBuffer_0.reset && (!MemBlock.inner_vsMergeBuffer_0.reset && (MemBlock.inner_vsMergeBuffer_0.io_fromPipeline_0_valid && MemBlock.inner_vsMergeBuffer_0.io_fromPipeline_0_bits_hit))`|
|`VFOF-REL-EQ`：向量访存 → 首故障长度修正 → 反馈长度关系 → 同 ROB 两份长度反馈：两者相等|`!MemBlock.reset && !MemBlock.inner_vfofBuffer.reset && (!MemBlock.inner_vfofBuffer.reset && (MemBlock.inner_vfofBuffer.io_mergeUopWriteback_0_valid && MemBlock.inner_vfofBuffer.io_mergeUopWriteback_1_valid && MemBlock.inner_vfofBuffer.io_mergeUopWriteback_0_bits_robidx_flag == MemBlock.inner_vfofBuffer.io_mergeUopWriteback_1_bits_robidx_flag && MemBlock.inner_vfofBuffer.io_mergeUopWriteback_0_bits_robidx_value == MemBlock.inner_vfofBuffer.io_mergeUopWriteback_1_bits_robidx_value && MemBlock.inner_vfofBuffer.io_mergeUopWriteback_0_bits_vl == MemBlock.inner_vfofBuffer.io_mergeUopWriteback_1_bits_vl))`|

### 预取

LoadUnit的软件预取指令与硬件预取训练形成两类入口；SMS学习空间模式，L1Prefetcher接流式/步长训练，候选地址需翻译后发布。L1请求到LoadUnit之间有深度1寄存，两个端点同时valid不代表同一候选在本拍交接，已排除错误跨点条件。训练使能、跨度和来源是输入配置/元数据，不命名为算法已学得某种模式；SMS的L1输出恒无效不纳入正向目标。

以下四例是独立场景，不要求四者同拍成立。路径最后一级采用具体接口事件，来源ID保留可追溯性：

|来源ID与完整功能路径|真实层次IO组合|
|---|---|
|`LDU-02`：预取 → 软件预取提示 → 后端入口操作分类 → 接收软件预取|`!MemBlock.reset && !MemBlock.inner_LoadUnit_0.reset && (!MemBlock.inner_LoadUnit_0.reset && (MemBlock.inner_LoadUnit_0.io_ldin_valid && MemBlock.inner_LoadUnit_0.io_ldin_ready && (MemBlock.inner_LoadUnit_0.io_ldin_bits_uop_fuOpType == 8 \|\| MemBlock.inner_LoadUnit_0.io_ldin_bits_uop_fuOpType == 9 \|\| MemBlock.inner_LoadUnit_0.io_ldin_bits_uop_fuOpType == 10)))`|
|`SMS-L2`：预取 → 空间访问模式预取 → L2候选地址发布 → 发布 L2 预取地址|`!MemBlock.reset && !MemBlock.inner_prefetcherOpt.reset && (!MemBlock.inner_prefetcherOpt.reset && (MemBlock.inner_prefetcherOpt.io_l2_req_valid))`|
|`L1PF-L1-RDY0`：预取 → 流式与步长预取 → L1请求及L2/L3发布 → L1 请求受背压|`!MemBlock.reset && !MemBlock.inner_l1PrefetcherOpt.reset && (!MemBlock.inner_l1PrefetcherOpt.reset && (MemBlock.inner_l1PrefetcherOpt.io_l1_req_valid && MemBlock.inner_l1PrefetcherOpt.io_l1_req_ready == 0))`|
|`TOP_IFETCHPF_0`：预取 → 训练与预取发布交接 → 训练、硬件请求及取指提示 → 读通路0发出取指预取提示|`!MemBlock.reset && (MemBlock.io_ifetchPrefetch_0_valid)`|

### 缓存一致性与维护

CBO地址工作经SQ/LSQ进入Cache维护口，命令与响应同网直连，故可组合双方当前IO；外侧A/B/C/D/E握手分别表示请求、探测、释放/应答、返回和Grant确认。共享Cache口的读、写与原子业务仍分别归其功能分支，本分支集中在缓存副本、一致性和维护。只观察D错误不能倒推出它属于哪条更早请求。

以下四例是独立场景，不要求四者同拍成立。路径最后一级采用具体接口事件，来源ID保留可追溯性：

|来源ID与完整功能路径|真实层次IO组合|
|---|---|
|`TOP_TL_A`：缓存一致性与维护 → 对外缓存一致性交互 → 请求、探测、释放、返回与确认 → DCache对外请求通道握手|`!MemBlock.reset && (MemBlock.auto_inner_dcache_client_out_a_valid && MemBlock.auto_inner_dcache_client_out_a_ready)`|
|`TOP_TL_B`：缓存一致性与维护 → 对外缓存一致性交互 → 请求、探测、释放、返回与确认 → DCache对外探测通道握手|`!MemBlock.reset && (MemBlock.auto_inner_dcache_client_out_b_valid && MemBlock.auto_inner_dcache_client_out_b_ready)`|
|`X_CMO_ACCEPT`：缓存一致性与维护 → 缓存维护往返交接 → 当前请求或错误响应直连 → LSQ与DCache缓存维护接口同拍握手|`!MemBlock.reset && !MemBlock.inner_dcache.reset && !MemBlock.inner_lsq.reset && ((MemBlock.inner_lsq.io_cmoOpReq_valid && MemBlock.inner_lsq.io_cmoOpReq_ready) && (MemBlock.inner_dcache.io_cmoOpReq_valid && MemBlock.inner_dcache.io_cmoOpReq_ready))`|
|`X_CMO_ERROR`：缓存一致性与维护 → 缓存维护往返交接 → 当前请求或错误响应直连 → 缓存维护错误响应在LSQ和DCache接口交接|`!MemBlock.reset && !MemBlock.inner_dcache.reset && !MemBlock.inner_lsq.reset && ((MemBlock.inner_lsq.io_cmoOpResp_valid && MemBlock.inner_lsq.io_cmoOpResp_ready) && (MemBlock.inner_dcache.io_cmoOpResp_valid && MemBlock.inner_dcache.io_cmoOpResp_ready) && (MemBlock.inner_dcache.io_cmoOpResp_bits_denied \|\| MemBlock.inner_dcache.io_cmoOpResp_bits_corrupt))`|

### 非缓存与设备访问

执行报告中的MMIO/NC属性经队列进入Uncache；ROB给设备访问执行许可，Uncache给ID映射、总线事件和LSQ响应。MemBlock在请求/响应两侧使用寄存边界，不能把LSQ与Uncache的当前valid强拼同一事务。memBackTypeMM=1是主存背衬，0是设备背衬；它与NC和PBMT MMIO不是同一分类。当前合法生成配置不能产生向量或128位NC返回，对应属性点保留排除。

以下四例是独立场景，不要求四者同拍成立。路径最后一级采用具体接口事件，来源ID保留可追溯性：

|来源ID与完整功能路径|真实层次IO组合|
|---|---|
|`UNCACHE_01`：非缓存与设备访问 → 非缓存请求到总线及返回 → 入口属性、ID映射、总线与LSQ响应 → 非缓存读请求接收|`!MemBlock.reset && !MemBlock.inner_uncache.reset && (MemBlock.inner_uncache.io_lsq_req_valid && MemBlock.inner_uncache.io_lsq_req_ready && MemBlock.inner_uncache.io_lsq_req_bits_cmd == 0)`|
|`UNCACHE_08`：非缓存与设备访问 → 非缓存请求到总线及返回 → 入口属性、ID映射、总线与LSQ响应 → 请求映射 ID 发布|`!MemBlock.reset && !MemBlock.inner_uncache.reset && (MemBlock.inner_uncache.io_lsq_idResp_valid)`|
|`UNCACHE_11`：非缓存与设备访问 → 非缓存请求到总线及返回 → 入口属性、ID映射、总线与LSQ响应 → 错误返回|`!MemBlock.reset && !MemBlock.inner_uncache.reset && (MemBlock.inner_uncache.io_lsq_resp_valid && MemBlock.inner_uncache.io_lsq_resp_ready && (MemBlock.inner_uncache.io_lsq_resp_bits_denied \|\| MemBlock.inner_uncache.io_lsq_resp_bits_corrupt))`|
|`TOP_ROB_pendingMMIOld`：非缓存与设备访问 → 设备访问与后端协作 → 等待通知与执行许可 → ROB输入MMIO load执行许可|`!MemBlock.reset && (!MemBlock.reset && (MemBlock.io_ooo_to_mem_lsqio_pendingMMIOld))`|

### 异常调试与全局清理

普通读写异常与触发动作、redirect输入、回滚/取消报告、store通路排空和WFI安全在这里汇总。具有明确原子或向量归属的异常留在其专题，避免重复归属。共享Sbuffer与Uncache的排空请求同网且empty有真实组合，能直接判断同一排空窗口两侧是否空；顶层sbIsEmpty还含寄存延迟，不能与当前本地状态假装同一结果。

以下四例是独立场景，不要求四者同拍成立。路径最后一级采用具体接口事件，来源ID保留可追溯性：

|来源ID与完整功能路径|真实层次IO组合|
|---|---|
|`TOP_REDIRECT`：异常调试与全局清理 → 重定向与回滚清理 → 输入、取消计数及回滚报告 → 顶层接收重定向输入|`!MemBlock.reset && (MemBlock.io_redirect_valid)`|
|`TOP_TRIGGER_CFG_ACTION_1`：异常调试与全局清理 → 异常与调试动作 → 触发配置及有效写回异常 → 写入访存触发器配置：调试动作|`!MemBlock.reset && (!MemBlock.reset && (MemBlock.io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_valid && MemBlock.io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_action == 4'd1))`|
|`X_DRAIN_BOTH_EMPTY`：异常调试与全局清理 → store通路排空 → Sbuffer与Uncache共享排空窗口 → 排空窗口内写缓冲和非缓存均空|`!MemBlock.reset && !MemBlock.inner_sbuffer.reset && !MemBlock.inner_uncache.reset && ((MemBlock.inner_sbuffer.io_flush_valid && MemBlock.inner_uncache.io_flush_valid) && (MemBlock.inner_sbuffer.io_flush_empty && MemBlock.inner_uncache.io_flush_empty))`|
|`TOP_WFI_wfiSafe`：异常调试与全局清理 → 排空、休眠与错误 → 共享状态及有效错误报告 → 顶层报告休眠安全|`!MemBlock.reset && (MemBlock.io_wfi_wfiSafe)`|

## 真实交接与寄存边界

|接口关系|可观察的当前组合|不能从当前组合推断的内容|
|---|---|---|
|LSQ replay_i到LoadUnit_i replay|valid/ready同网，X_LD_REPLAY_INPUT_0/1/2可确认本拍接收|哪次历史重放原因已解除、是否首次重试。|
|LoadUnit ldin报告到LSQ ldin_i|有效报告与full_fwd同网，可观察X_LD_FORWARD_REPORT_i|数据数值正确或具体哪一缓冲供数。|
|Sbuffer写请求到DCache store请求|请求valid/ready及payload直连，X_SB_DCACHE_ACCEPT成立就是该边界本拍交接|此前SQ何时提交、Cache何时最终写完成。|
|LSQ CMO与DCache CMO|当前请求、响应及错误位直连，可采X_CMO_ACCEPT/ERROR|更早普通store已经全部完成，除非另有明确排空报告。|
|向量split到merge申请|两个读split分别接共享读merge的fromSplit_0/1；两个写split各接对应写merge的fromSplit_0|申请握手后被redirect筛除的条目仍实际分配。|
|LSQ到共享Sbuffer入口|ready共享；valid由普通SQ或segment写竞争形成|仅凭两端valid不能把当前Sbuffer payload归属于普通SQ。|
|L1预取器到LoadUnit|两端之间含深度1寄存，分别采各自当前事件|不能用同拍双valid证明同一候选交接。|
|LSQ与Uncache|MemBlock请求与响应侧均有真实寄存边界|不能用当前两端请求或返回认定同一事务；ID与跨拍检查另做。|
|StoreQueue数量与队首类型|sqDeq为寄存报告，sqDeqIsVec为当前已推进队首类型|不能把它们相与后称同一批向量出队；SQ_DEQ_VEC已排除。|
|Sbuffer/Uncache排空|flush.valid来自共享寄存请求，当前empty可组合|顶层迟拍sbIsEmpty不能被当作本地同拍empty；原子valid且empty旧条件恒不成立。|
|PMPChecker请求与结果|正式场景保留命令/物理地址/权限配置输入|结果晚一拍且无resp_valid，不能配本拍请求解释允许/拒绝原因。|

接线证据来自 [模块间独立复查](module_review_cross.md)、[rtl_bindings.json](rtl_bindings.json)、[lsq_expanded_inventory.json](lsq_expanded_inventory.json) 与各模块文档。主要Scala定位为MemBlock.scala:1003、1222–1223、1534–1540、1615/1636、1777、1785/1791–1792；实际连接以当前MemBlock.sv为准。

## 当前组合范围与正确性检查边界

把“同一指令先发生A、后来发生B、期间未flush”的历史目标改写成当前IO共现并不能证明原目标。本文按可见边界阶段重新分解：请求、接收、响应、重试报告、异常、写回、排空状态分别独立计分；只在真实直连接口或有完整当前ID比较时才组合。后续checker可按事务身份验证数据、先后关系、异常优先级及副作用，当前静态分析不实现这些checker。

所有条件的发生不等于正确性通过。例如Cache miss仓命中不要求后续refill成功；重放仓不要求之后读回正确；向量hit报告不要求没有异常；首项TOR/NAPOT范围与配置位组合不冒称最终PMP拒绝；写CSR lock位不冒称内部锁已生效。分母仅包含当前生成配置可达且当前IO能界定的正式条件。

排除原因和原始ID完整保存在mapping的excluded列表，覆盖：常量绑死、配置裁剪、不支持操作、缺少当前有效标志、延迟归属不足和非正向协议审查目标。排除不是RTL端口不存在的同义词，也不是错误已动态重现。

## 本方向静态自查

本次源目录共2449条记录，其中2392个active ID均在mapping恰好出现一次，57个excluded ID只进入独立排除列表；12个一级特性，每条path均为4级，低于最多5级要求。24个正式模块均对至少一个一级功能有贡献。目录SHA-256保存在mapping source_manifest中，便于主agent核对整合后基线。

人工分类复查重点：软件预取、预取翻译通道、公共模块向量专属口、isvec=1和向量反馈进入各自专题；is128bit和vecValid没有单凭名称归向量；TLB共性与共享页表事件保留共享翻译能力；混合向量/标量的公共通路不被假装全部标量。异常位在叶子名转换为断点、读写未对齐、访问/页/客户机页故障和硬件错误，原始编码仍由source_id追溯。

本方向已完成独立静态review，详见review_bottom_up.md；未做动态仿真、覆盖模型实现或实际命中统计。

## 独立复查后的分类边界

load TLB通道3独占L1预取器，17条原在公共翻译的事件已归预取（原有isPrefetch条件仍在预取），三个SIZE4条件归向量片段。PTW input7来自外部l2_tlb_req，组6返回和input6/7地址关系混合SMS与外部请求，8条原按prefetch组名归类的事件已改回公共翻译。正式分支不把端口命名当事务类型，也不把128位或vecValid当向量身份。

104个异常叶子原本已将编码正确翻成中文，本轮增加source_name保留源目录原名，并注明中文显示名的逐编码对应关系；没有改变条件或凭显示名新增行为。mapping仍对2392个active ID各列一次，57个excluded单列。全部48个正文例子按源condition展开真实路径且含复位门控，正确性预期由各模块文档独立给出。
