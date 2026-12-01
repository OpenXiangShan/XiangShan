# 从MemBlock顶层职责向下分解的IO特性与测试点

日期：2026-11-29；版本：V2，分支`mem_ut_uvm_v2`。本文件独立从顶层职责推导，没有读取另一方向分析结果。当前工作树核验HEAD及产物SHA-256见[总入口](README.md)，不能将工作树HEAD等同RTL生成HEAD。

## 术语、范围与采样

|术语|本文含义|
|---|---|
|IO condition|当前时刻一个或多个允许观察边界的真实端口布尔组合。|
|接收/背压|存在ready时分别为valid与ready、valid与非ready；Valid-only只统计有效事件。|
|微操作/片段|微操作是一份后端执行工作；片段是其中一次访存请求，不能混同整条指令。|
|LQ/SQ/Sbuffer|load队列、store队列、已提交store缓冲。提交不等于已经写入内存。|
|TLB/PTW/PMP/PMA/PBMT|地址翻译缓存、页表服务、物理保护、物理属性和页表内存属性。|
|HLV/HLVX/HSV|Hypervisor显式读、带执行权限语义的读、显式写。|
|LR/SC/AMO/AMOCAS|保留读、条件写、原子读改写、原子比较交换；保留历史与CAS收齐由独立正确性检查。|
|CMO/CBO|缓存维护操作/缓存块操作；ZERO走写零通路，不把它和所有维护命令混合。|
|VL/vstart/EEW/SEW/LMUL/FOF|向量有效长度、起始元素、访存/数据宽度、寄存器组倍率、首故障长度语义。|
|完整前递|本次load所需字节mask被覆盖，不表示固定16字节都来自store。|

本次范围为[确认范围](confirmed_scope.md)中的24份模块。TLB三变体合为一个家族；LoadQueue/StoreQueue是唯一允许的二级例外。未纳入的互连/桥接、流水、FrontendBridge、PTWRepeaterNB、L2TLBWrapper、性能和MBIST不扩展分析。

条件统一在时钟上升沿读取更新前IO；顶层`MemBlock.reset`及所有参与模块的本地`reset`必须为0，未知值不计。下方典型叶子已完整展开路径和复位门控。没有历史寄存器、内部FSM或`prev`；跨拍过程拆成请求、交接、响应或报告事件，命中不证明完整历史已经发生。

## 从顶层推导的功能树

顶层职责分为12个一级特性。以下“功能分支”是分解维度；只有后续表格及源catalog中的完整condition行是采集叶子。正文典型叶子为4级，完整合并时仍不能超过5级。功能树按职责组织，不按24个模块逐一列为顶层特性。

### 1. 请求接收与队列生命周期

接纳后端访存工作，管理LQ/SQ申请、提交、释放及资源压力报告。

顶层观察：enqLsq、issueLda/Sta/Std、scommit、lq/sqDeq与CancelCnt。

内部落脚：LsqWrapper、LoadQueue、StoreQueue分配/提交/释放IO；Sbuffer满及实际入口ready。

功能分支：队列分配申请与多路并发；store提交通知；队列释放、空与取消数量；入口背压与队列容量报告。

边界：分配口没有ready，valid与needAlloc只表示申请；生成RTL没有lsqCanAccept，不编造接纳许可。

本次清单主归属：115条active，涉及Sbuffer（18）、LsqWrapper（28）、LoadQueue（17）、StoreQueue（36）、MemBlock（16）。完整ID及典型功能交叉引用见`top_down_mapping.json`。

|二级职责|三级场景|四级叶子及来源ID|命中精确含义|
|---|---|---|---|
|分配申请|读队列申请|分配槽0出现读队列分配请求（`TOP_ALLOC_0_0`）|这是边界分配请求事件；顶层没有enqLsq ready，不把它称作在所有redirect场景下均成功分配。|
|分配申请|写队列申请|分配槽5出现写队列分配请求（`TOP_ALLOC_5_1`）|这是边界分配请求事件；顶层没有enqLsq ready，不把它称作在所有redirect场景下均成功分配。|
|分配申请|多路并发|同拍至少两路提出队列分配申请（`LSQ-02`）|每路valid与自身needAlloc非零同时成立；不声称redirect下仍完成实际分配。|
|store提交|ROB通知|ROB通知提交 2 个标量store（`SQ_COMMIT_2`）|当前配置CommitWidth=8；这是ROB提交输入，不是Cache写完成报告，向量提交另走反馈。|
|容量报告|下一批分配受限|store队列报告不能接收下一批分配（`SQ_FULL`）|sqFull=!allowEnqueue；allowEnqueue以validCount<=StoreQueueSize-LSQStEnqWidth为界，不代表物理表项全占满。StoreQueue.scala:293、1562。|
|释放报告|load条目释放|收到2项出队数量报告（`LQ_DEQ_2`）|本拍观察的是寄存后的出队计数报告；不与当前队首属性拼接为同一批出队。LoadQueue计数最多8，StoreQueue最多2。|
|入口流控|标量请求背压|标量读发射口0受背压（`TOP_LD_STALL_0`）|当前IO组合，按MemBlock时钟上升沿观察更新前值，reset期间不采集。|

### 2. 标量读写与结果交付

执行普通及Hypervisor标量读写，将地址、数据和结果交给相应通路。

顶层观察：issueLda/Sta/Std、writebackLda/Sta/Std、wakeup与staIqFeedback。

内部落脚：LoadUnit.ldin/ldout、StoreUnit.stin/stout/lsq、MemExeUnit.in/out及LSQ执行报告。

功能分支：普通load的宽度与符号类别；HLV、HLVX和HSV显式访问；store地址与独立store数据；执行反馈、提前唤醒与有效写回。

边界：裸Lda入口含软件预取，裸Sta入口含原子/维护；只在操作编码条件足够时声称具体类别。裸LSQ执行报告、128位属性及独立store数据是共享通路观察，不能因本节主归属而声称它们排除向量、原子或预取。

本次清单主归属：137条active，涉及MemExeUnit（8）、StoreUnit（15）、LoadUnit（23）、LsqWrapper（18）、LoadQueue（16）、StoreQueue（8）、MemBlock（49）。完整ID及典型功能交叉引用见`top_down_mapping.json`。

|二级职责|三级场景|四级叶子及来源ID|命中精确含义|
|---|---|---|---|
|普通load|有符号字节|字节有符号读请求接收（`LDU_OP_000`）|编码：src/main/scala/xiangshan/package.scala:531–575；向量和预取专题在最终树单独归类。|
|普通load|无符号字|字无符号读请求接收（`LDU_OP_006`）|编码：src/main/scala/xiangshan/package.scala:531–575；向量和预取专题在最终树单独归类。|
|Hypervisor访问|HLV.D|HLV.D请求接收（`LDU_OP_019`）|编码：src/main/scala/xiangshan/package.scala:531–575；向量和预取专题在最终树单独归类。|
|Hypervisor访问|HLVX.WU|HLVX.WU请求接收（`LDU_OP_030`）|编码：src/main/scala/xiangshan/package.scala:531–575；向量和预取专题在最终树单独归类。|
|Hypervisor访问|HSV.D|HSV.D地址请求接收（`STU_OP_019`）|编码：src/main/scala/xiangshan/package.scala:574–605。|
|store地址与数据|独立数据接收|接收一份 store 数据（`STD-01`）|接收事件；按 `io_in_bits_uop_fuOpType` 分类，合法取值由发射端决定。|
|store地址与数据|地址发布|向SQ发布store地址（`STU-07_01_0_0_0`）|两个独立发布事件；地址提交按 `io_lsq_bits_miss`、`io_lsq_bits_nc` 分仓；掩码采集 `io_st_mask_out_bits_mask`。|
|执行报告|提前唤醒|读唤醒口0发布目标寄存器（`TOP_LD_WAKEUP_0`）|Valid-only提前唤醒报告，不等于load最终成功或数据写回。|
|执行报告|反馈hit=1|store发射反馈口0报告hit=1（`TOP_ST_FEEDBACK_0_1`）|hit=1表示此反馈不要求本轮重试，不代表整条store、提交或写内存完整成功。顶层在普通store与原子反馈间选择，条件不区分来源。Valid-only，没有ready。|
|执行报告|读写回有效|读写回口0发布有效结果（`TOP_LD_WB_0`）|当前IO组合，按MemBlock时钟上升沿观察更新前值，reset期间不采集。|

### 3. 地址翻译与访问保护

把虚拟地址及权限环境转换成可用地址属性，向页表服务请求补充并检查物理访问许可。

顶层观察：tlbCsr、sfence、CSR分发及最终页/访问故障报告。

内部落脚：TLBNonBlock家族、PTWNewFilter、PMP、PMPChecker_12；共享接口不能单凭lane推断普通标量事务。

功能分支：翻译命令、地址与访问大小；普通、VS、G和两阶段页表请求；翻译缺失、PBMT和故障报告；CSR权限、指针屏蔽及失效输入；PMP/PMA配置与物理范围检查。

边界：TLB三生成变体为一个家族；主清单以load代表，不把不存在的ready、size、异常或控制端口复制到其他变体。配置输入不等于内部已采用配置。

本次清单主归属：833条active，涉及StoreUnit（6）、LoadUnit（6）、LoadQueue（2）、AtomicsUnit（6）、TLBNonBlock（201）、PTWNewFilter（92）、PMP（280）、PMPChecker_12（233）、MemBlock（7）。完整ID及典型功能交叉引用见`top_down_mapping.json`。

|二级职责|三级场景|四级叶子及来源ID|命中精确含义|
|---|---|---|---|
|翻译请求|显式Hypervisor属性|通道 0 带 hypervisor 显式访问属性（`TLB-L0-HYPERINST`）|只描述本拍输入属性；不把它等同于后续内部处理结果。|
|页表补充|两阶段翻译|通道 0 发出VS 与 G 两阶段页表请求（`TLB-L0-PTW3`）|s2xlate 是实际页表请求输出分类，可证明真实阶段请求；不靠当前 CSR 输入推断已延迟的上下文。|
|页表补充|同VPN同阶段并发|通道 0/1 同拍请求相同 VPN 与阶段（`PTWF-PAIR0-1-SAME`）|只覆盖输入地址/阶段相同，不能推断内部已合并，也不证明 ASID/VMID 之外的历史关系。|
|属性响应|非缓存主存|通道 0 非 miss 响应报告NC 非缓存（`TLB-L0-PBMT1`）|PBMT=3 保留，不作为合法正向目标。|
|权限环境|MXR输入|mxr=1 输入配置与请求并发（`TLB-PRIV-MXR1`）|mxr=1 输入配置与请求并发|
|指针屏蔽|屏蔽高16位输入|mseccfg 指针屏蔽输入为屏蔽高 16 位时请求出现（`TLB-PMM-MSECCFG3`）|本拍输入配置条件；实际有效地址由模式与屏蔽规则检查，不将寄存器选择条件省略后声称实际屏蔽已生效。|
|地址空间失效|全部地址空间|地址空间失效输入：所有地址、所有ASID/VMID（`TOP_SFENCE_11`）|rs1/rs2是“源寄存器为x0”的布尔标志，不是寄存器编号或源值：1表示x0，0表示非x0。rs1=1选择所有地址，rs1=0使用addr；rs2=1选择全部ID，rs2=0使用id。ID是ASID或VMID，随SFENCE/HFENCE类型解释。依据Fence.scala:67–77。顶层输入比内部sfence早两拍，本条件不声称内部本拍失效。|
|保护配置|锁定位写入|写 pmp 第 0 项配置且输入 L=1（`PMP-PMP-CFG0-LOCK1`）|8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。|
|保护请求|首项TOR范围与读属性|地址命中首项 pmp TOR 范围，配置 r=0（`PMPC-PMP0-TOR-R0`）|地址命中首项几何范围，并满足 debug 区域额外匹配门控；首项没有更低编号优先项。4 KiB 粒度下 compare_addr={addr[45:10],12'b0}，NAPOT 用 mask 忽略区域低位。本行只覆盖匹配输入及配置字段，不等于最终拒绝：M 模式解锁绕过、PMP/PMA 合并及命令读写属性仍参与最终结果。|

### 4. 访存依赖、转发与重放

在load与store之间查询数据和次序依赖，报告需重新执行的工作并送回执行入口。

顶层观察：memoryViolation、L2 hint和取消/重试相关输出。

内部落脚：LoadUnit、LsqWrapper、LoadQueue、StoreQueue、Sbuffer、Uncache、DCacheWrapper的查询、结果valid、replay和hint。

功能分支：SQ、Sbuffer和Uncache转发查询；有效完整前递报告；读写与读读顺序查询、回滚报告；重放原因与重放请求交接；Cache/翻译唤醒提示。

边界：查询valid不能与无valid旧响应相配；full_fwd是本load所需mask已覆盖，不表示固定16字节全转发。回滚报告不反推全部历史冲突。

本次清单主归属：229条active，涉及StoreUnit（1）、LoadUnit（31）、Sbuffer（10）、LoadMisalignBuffer（10）、LsqWrapper（68）、DCacheWrapper（15）、Uncache（9）、LoadQueue（75）、StoreQueue（3）、MemBlock（7）。完整ID及典型功能交叉引用见`top_down_mapping.json`。

|二级职责|三级场景|四级叶子及来源ID|命中精确含义|
|---|---|---|---|
|转发查询|SQ查询|load 转发查询 0 有效（`SQ_FORWARD_0`）|转发响应无valid且晚一拍，不能用本拍query配旧mask。|
|转发查询|Uncache查询|load 发起非缓存缓冲转发查询（`UNCACHE_QUERY_L0`）|只覆盖有效查询输入；无当前响应 valid，不采集历史 mask。|
|转发报告|所需字节完整转发|LoadUnit0向LSQ报告完整前递（`X_LD_FORWARD_REPORT_0`）|同拍后级有效报告直连；不以query当前mask替代，且不区分SQ/Sbuffer/Uncache是哪方供数。 full_fwd是本次请求所需字节均被转发掩码覆盖且SQ数据不无效的接口报告；不证明数据数值正确。|
|次序检查|store-load查询|stld 顺序查询 0 被接收（`LQ_stld_QUERY_0`）|stld 顺序查询 0 被接收|
|次序检查|读读重取标志|读读查询 0 返回重取指令标志（`LQ_RAR_REPORT_0`）|读读查询 0 返回重取指令标志|
|重试原因|store数据尚未就绪|load报告口0携带重放原因：store转发数据尚未就绪（`LQ_CAUSE_0_2`）|有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。|
|重放交接|LSQ交给LoadUnit|LoadUnit0接收LSQ重放通道0（`X_LD_REPLAY_INPUT_0`）|MemBlock连接逐lane重放；事件为当前握手，不据此推断某个历史重放原因已解除。|
|回滚报告|非缓存冲突回滚|报告非缓存冲突回滚（`LQ_NACK_ROLLBACK`）|报告非缓存冲突回滚|

### 5. 跨界访问拆分与汇合

处理一份访问跨越内部数据边界时的移交、子请求及结果汇合。

顶层观察：对应标量写回和地址非对齐异常报告。

内部落脚：LoadMisalignBuffer、StoreMisalignBuffer、LoadUnit/StoreUnit拆分接口及StoreQueue.maControl。

功能分支：共享及明确标量跨界请求移交与背压；非最终/最终子请求；子请求重试与属性/异常报告；结果写回与SQ跨页出队协调。

边界：两个最终/非最终叶子是独立当前事件，不证明历史上恰好拆成两份。向量专用跨界接口归向量访存；共享子响应只说明共享处理阶段。

本次清单主归属：61条active，涉及StoreUnit（4）、LoadUnit（2）、LoadMisalignBuffer（24）、StoreMisalignBuffer（27）、LsqWrapper（1）、StoreQueue（3）。完整ID及典型功能交叉引用见`top_down_mapping.json`。

|二级职责|三级场景|四级叶子及来源ID|命中精确含义|
|---|---|---|---|
|标量移交|标量跨界load|接收跨界入口0请求：标量访问（`CLASS_LoadMisalignBuffer_io_enq_0_req_isvec_0`）|本地IO属性分类；向量/预取的完整功能树在独立专题，公共通路只记录实际端口。|
|子请求|非最终load|发出非最终子load（`LMA-03_01_0_0_0`）|b=0、1；isFinalSplit=0 表示非最终子请求，可能还包含唤醒重发，不硬解释为第一次。|
|子请求|最终load|发出最终子load（`LMA-03_01_0_0_1`）|b=0、1；isFinalSplit=0 表示非最终子请求，可能还包含唤醒重发，不硬解释为第一次。|
|子响应|store重试|子store响应：不要求重试（`SMA_REPLAY_0`）|仅响应类别；异常、MMIO、非缓存属性独立统计。|
|跨页协调|SQ指针匹配|跨页store与当前SQ指针匹配（`SQ_MA_MATCH`）|跨页store与当前SQ指针匹配|
|结果交付|普通load结果|普通跨界load结果被接收（`LMA-09_01_0_0_0`）|两类分别建仓；普通成功 load 的部分合并结果可能经唤醒重发回到 LoadUnit，不能只统计本端 writeBack 作为全部完成。|

### 6. 原子访存

执行LR/SC、AMO及比较交换，协调地址、数据、翻译、旧store排空及原子结果。

顶层观察：issueSta/Std、读写回口0及共享store发射反馈；原子结果走读写回口0，写地址写回口1直连StoreUnit_1，不能把两个出口混同。

内部落脚：AtomicsUnit真实IO；DCache原子端口；flush_sbuffer.empty是输入汇总，不读内部state。

功能分支：LR/SC与AMO操作类别；AMOCAS地址和数据微操作序号；原子翻译、权限与排空请求；原子Cache请求、缺失/重试/错误响应；有效原子结果与异常动作。

边界：当前微操作事件不能证明CAS数据已经收齐、LR/SC保留历史或原子序列隔离正确；这些为独立检查。

本次清单主归属：80条active，涉及AtomicsUnit（80）。完整ID及典型功能交叉引用见`top_down_mapping.json`。

|二级职责|三级场景|四级叶子及来源ID|命中精确含义|
|---|---|---|---|
|操作类别|LR.W|LR.W地址微操作接收（`AMO_OP_002`）|低6位为操作，高3位用于微操作序号；src/main/scala/xiangshan/package.scala:606–640；AtomicsUnit.scala:150–153。|
|操作类别|AMOCAS.Q|AMOCAS.Q地址微操作接收（`AMO_OP_044`）|低6位为操作，高3位用于微操作序号；src/main/scala/xiangshan/package.scala:606–640；AtomicsUnit.scala:150–153。|
|多微操作|第二地址序号|AMOCAS.Q地址微操作序号2被接收（`AMOCASQ_ADDR_UOP_2`）|AMOCAS.Q需两份地址微操作分别携带两个写回目的；本条件不声称两份均已到达。|
|多微操作|数据序号3|原子数据端口1出现序号3微操作（`AMO_DATA_UOP_1_3`）|普通LR/SC/AMO使用序号0；CAS.W/D使用0、1；CAS.Q使用0、1、2、3。具体指令与数据归属单独检查。|
|排空协调|请求排空旧store|原子单元请求排空旧store通路（`AMO-04`）|empty为MemBlock内Sbuffer.empty与Uncache.empty的合取；valid已经包含!empty，只说明本拍请求排空。|
|Cache响应|缺失等待|原子Cache缺失已进入等待处理（`AMO_RSP_WAIT_MISS`）|只描述本拍miss且无replay的响应，不证明后续已经返回。|
|结果交付|有效原子结果|原子结果有效（`AMO-13_01_0_0_0`）|两个独立输出事件；输出异常按 `io_out_bits_uop_exceptionVec_3`、`io_out_bits_uop_exceptionVec_4`、`io_out_bits_uop_exceptionVec_5`、`io_out_bits_uop_exceptionVec_6`、`io_out_bits_uop_exceptionVec_7`、`io_out_bits_uop_exceptionVec_13`、`io_out_bits_uop_exceptionVec_15`、`io_out_bits_uop_exceptionVec_19`、`io_out_bits_uop_exceptionVec_21`、`io_out_bits_uop_exceptionVec_23` 分仓。|
|结果交付|原子调试动作|原子单元有效写回报告调试动作（`AMO_TRIGGER_OUT_1`）|输出为Valid-only，无ready。仅表示当前有效写回携带动作；不由当拍CSR配置推断触发原因，也不表示AMOCAS双写回已经全部完成。 采集还要求顶层MemBlock.reset为0；本地!reset为AtomicsUnit自身复位，二者均退出后才统计。|

### 7. 缓存访问与一致性交互

通过数据Cache服务读写请求，报告缺失、重试、前递，并与外部一致性通道交互。

顶层观察：DCache client A/B/C/D/E及dcache错误。

内部落脚：DCacheWrapper的load/store/forward/release；Sbuffer→DCache可由真实直连接口证明交接。

功能分支：读请求、响应、bank冲突与取消；已提交store进入Cache及响应；缺失数据前递、释放和错误报告；一致性A/B/C/D/E通道及背压。

边界：Cache请求不等于命中，响应miss=0不自动代表架构load完成；共享Cache接口不靠128位属性单独判定向量身份。

本次清单主归属：59条active，涉及LoadUnit（3）、Sbuffer（3）、DCacheWrapper（41）、MemBlock（12）。完整ID及典型功能交叉引用见`top_down_mapping.json`。

|二级职责|三级场景|四级叶子及来源ID|命中精确含义|
|---|---|---|---|
|读Cache|请求接收|读取请求接收（`DCACHEWRAPPER_01_L0`）|一次 load 请求已进入缓存接口。|
|读Cache|bank冲突报告|读取 bank 冲突报告（`DCACHEWRAPPER_05_L0`）|对外报告本拍对应流水级发生 bank 冲突。|
|写Cache|直接交接|Sbuffer与DCache存储接口同拍握手（`X_SB_DCACHE_ACCEPT`）|MemBlock.scala:1777直连双方存储接口，valid与ready均同一接线，可直接证明一次边界交接。|
|缺失与释放|D通道前递|缺失数据直接前递（`DCACHEWRAPPER_20_L0`）|对外提供 D 通道返回数据前递。|
|缺失与释放|缓存行释放|缓存行释放通知（`DCACHEWRAPPER_22`）|对外发布已释放缓存行地址。|
|一致性总线|探测接收|DCache对外探测通道握手（`TOP_TL_B`）|当前IO组合，按MemBlock时钟上升沿观察更新前值，reset期间不采集。|
|一致性总线|D返回背压|DCache对外返回通道背压（`TOP_TL_D_STALL`）|当前IO组合，按MemBlock时钟上升沿观察更新前值，reset期间不采集。|

### 8. 缓存维护

区分写零和Cache清洁、刷新、失效操作，观察维护请求与响应交接。

顶层观察：写地址发射入口及维护相关写回。

内部落脚：StoreUnit操作编码、StoreQueue.cboZeroStout/cmoOpReq、LsqWrapper.cmo和DCacheWrapper.cmo。

功能分支：CBO.ZERO地址入口及清零结果通道；CBO.CLEAN、FLUSH、INVAL入口类别；SQ/LSQ到DCache维护命令；有效维护响应与denied/corrupt。

边界：CBO.ZERO主要通过写通路，不等同于全部cmoOpReq；入口指令和后级请求不要求同拍。

本次清单主归属：26条active，涉及LsqWrapper（6）、DCacheWrapper（5）、StoreUnit（4）、StoreQueue（9）、MemBlock（2）。完整ID及典型功能交叉引用见`top_down_mapping.json`。

|二级职责|三级场景|四级叶子及来源ID|命中精确含义|
|---|---|---|---|
|维护操作入口|CBO.ZERO|CBO.ZERO地址请求接收（`STU_OP_007`）|编码：src/main/scala/xiangshan/package.scala:574–605。|
|维护操作入口|CBO.FLUSH|CBO.FLUSH地址请求接收（`STU_OP_013`）|编码：src/main/scala/xiangshan/package.scala:574–605。|
|维护结果|清零结果|cboZeroStout接口握手（`SQ_cboZeroStout_1`）|cboZeroStout接口握手|
|维护命令|清洁命令|缓存维护请求被接收：清洁，仅回写脏数据（`STOREQUEUE_CMO_0`）|CLEAN=0、FLUSH=1、INVAL=2；StoreQueue.scala:844 取 fuOpType[1:0]，对应 package.scala:590–594。|
|模块交接|维护请求|LSQ与DCache缓存维护接口同拍握手（`X_CMO_ACCEPT`）|MemBlock.scala:1222维护请求直连，不读CMO内部状态。|
|模块交接|维护错误响应|缓存维护错误响应在LSQ和DCache接口交接（`X_CMO_ERROR`）|同拍响应接口直连；错误位属于当前响应。|

### 9. 非缓存访问与存储排空

处理设备与非缓存主存请求，跟踪对外交易接口，并报告store排空和休眠安全。

顶层观察：MMIO等待通知、pendingMMIOld/pendingst、flushSb、sbIsEmpty、wfi及uncache错误。

内部落脚：LQ/SQ/LSQ非缓存接口、Uncache总线和flush、Sbuffer.flush、DCache.wfi。

功能分支：MMIO/NC属性、ROB许可与等待通知；非缓存读写请求、ID映射与返回；非缓存总线请求/返回、错误与背压；后端/原子排空请求、等待与空报告；休眠请求、安全确认及L2排空指示。

边界：许可、请求、ID返回与数据返回可跨拍；不把同拍输入组合当同事务。sbIsEmpty为寄存汇总报告，不等价于当前每个内部empty。

本次清单主归属：137条active，涉及StoreUnit（1）、LoadUnit（7）、Sbuffer（3）、LoadMisalignBuffer（2）、StoreMisalignBuffer（1）、LsqWrapper（31）、DCacheWrapper（2）、Uncache（19）、LoadQueue（42）、StoreQueue（15）、MemBlock（14）。完整ID及典型功能交叉引用见`top_down_mapping.json`。

|二级职责|三级场景|四级叶子及来源ID|命中精确含义|
|---|---|---|---|
|ROB许可|MMIO load许可|ROB输入MMIO load执行许可（`TOP_ROB_pendingMMIOld`）|只采当前许可输入电平；许可与pendingPtr共同指示待执行事务，内部存在寄存，不能与当前Uncache请求拼成同事务。|
|访问属性|NC请求|NC 属性接收（`UNCACHE_03`）|被接收请求属于 NC 页面。|
|访问属性|设备背衬属性|设备背衬属性请求被接收（`UNCACHE_MEMORY_DEVICE`）|设备背衬属性请求被接收|
|请求与ID|非缓存ID发布|请求映射 ID 发布（`UNCACHE_08`）|发布 LSQ ID 到总线内部 ID 的映射；按 mid/sid/is2lq 分类。|
|结果返回|load响应|返回 load（`UNCACHE_09`）|LSQ 接收属于 load 的返回。|
|总线交易|总线请求|非缓存总线请求被接收（`UNCACHE_BUS_SEND`）|非缓存总线请求被接收|
|排空|两路同拍均空|排空窗口内写缓冲和非缓存均空（`X_DRAIN_BOTH_EMPTY`）|这是当前排空窗口状态，不用顶层有延迟的sbIsEmpty混配。|
|排空|顶层空报告|顶层发布store通路排空报告（`TOP_SB_EMPTY`）|该输出是RegNext(sbuffer.flush.empty && uncache.flush.empty)，包含Sbuffer所检查的SQ空条件；是寄存报告，不与当前内部empty直接拼成同拍事实。依据MemBlock.scala:1785–1786。|
|休眠|安全报告|顶层报告休眠安全（`TOP_WFI_wfiSafe`）|当前IO组合，按MemBlock时钟上升沿观察更新前值，reset期间不采集。|

### 10. 异常、重定向与调试

向后端报告异常及访存回滚，接收取消/重定向并接收触发器配置。

顶层观察：redirect、异常写回、trigger动作/配置、debugMode、memoryViolation及cancel报告。

内部落脚：普通LoadUnit/StoreUnit结果与控制IO；原子/跨界/向量专有报告由各专题保留并在此解释统一异常语义。

功能分支：有效load/store异常报告；触发器动作与配置写入；调试模式环境输入；重定向级别、取消及事件并发。

边界：配置写与结果动作不能同拍推断因果；redirect顶层输入先寄存，内部观察是另一边界事件。向量异常保留在向量专题。

本次清单主归属：71条active，涉及LoadUnit（7）、LoadMisalignBuffer（8）、StoreMisalignBuffer（8）、LsqWrapper（4）、StoreUnit（6）、LoadQueue（1）、StoreQueue（2）、MemBlock（35）。完整ID及典型功能交叉引用见`top_down_mapping.json`。

|二级职责|三级场景|四级叶子及来源ID|命中精确含义|
|---|---|---|---|
|有效异常|load页故障|读写回口0报告读页故障（`TOP_LD_EX_0_13`）|当前IO组合，按MemBlock时钟上升沿观察更新前值，reset期间不采集。|
|有效异常|store访问故障|有效结果报告store访问故障（`STOREUNIT_EXC_7`）|异常位定义：src/main/scala/xiangshan/package.scala:825–848；类型名见文内异常表。|
|触发器配置|调试动作写入|写入访存触发器配置：调试动作（`TOP_TRIGGER_CFG_ACTION_1`）|Valid-only配置入口；只证明本拍输入动作字段，顶层CSR延迟与内部配置寄存使其不能和当前访存结果建立因果。|
|动作报告|store断点编码|写地址写回口1携带断点动作编码0（`TOP_ST_TRIGGER_1_0`）|本口由StoreUnit_1.stout直连，不包含原子结果或口0的其他store写回复用。只统计有效载荷动作编码；与当前配置写入没有同拍因果关系。Valid-only，没有ready。|
|环境配置|debug模式电平|访存触发器debugMode输入为1（`TOP_TRIGGER_DEBUG_MODE_1`）|配置电平，不表示进入或退出调试模式事件；不与当前请求硬拼成采用该配置的同事务。|
|重定向|包含目标自身|收到包含目标自身的flush级别重定向（`TOP_REDIRECT_LEVEL_1`）|level=1清除目标自身及之后指令；Scala package.scala:179–185。|
|取消报告|LQ取消计数|顶层报告LQ取消计数非零（`TOP_CANCEL_lq`）|计数报告事件；不能与当前redirect直接认作同次取消。|

### 11. 向量访存

把向量读写的模式、元素配置和掩码转换为访存片段，完成合并、分段、首故障长度修正及队列交接。

顶层观察：issueVldu、向量writeback及向量发射反馈。

内部落脚：六个向量模块，加LoadUnit/StoreUnit、跨界缓冲、LSQ/LQ/SQ真实向量专用IO与TLB SIZE4。

功能分支：连续、步长、索引、整寄存器与掩码模式；EEW/SEW/LMUL、VL、vstart和掩码；拆分片段、合并项申请与限流；公共流水线/跨界缓冲/LQ/SQ的向量交接；片段合并、部分重放、异常和写回策略；分段访存与FOF长度修正。

边界：真正isvec=1或专用向量端口才能识别向量工作；vecValid只控制实际字节写入，绝不当作isvec。16字节TLB仓按已核验来源解释。

本次清单主归属：489条active，涉及StoreUnit（6）、LoadUnit（7）、LoadMisalignBuffer（7）、StoreMisalignBuffer（10）、LoadQueue（12）、StoreQueue（11）、LsqWrapper（6）、TLBNonBlock（3）、VLSplitImp（79）、VSSplitImp（70）、VLMergeBufferImp（114）、VSMergeBufferImp（32）、VSegmentUnit（85）、VfofBuffer（37）、MemBlock（10）。完整ID及典型功能交叉引用见`top_down_mapping.json`。

|二级职责|三级场景|四级叶子及来源ID|命中精确含义|
|---|---|---|---|
|向量模式|无序索引读|接收无序索引向量读（`VLSP-03`）|用索引向量决定每个元素地址，允许流水线并行处理。|
|向量模式|固定步长写|接收固定步长向量写（`VSSP-02`）|按 io_in_bits_src_1 的零、正、负步长分类。|
|元素控制|带部分掩码|接收带元素掩码的读（`VLSP-08`）|输入同时含打开和关闭的元素。条件不保证当前微操作对应的局部片段非空。|
|元素控制|零VL|接收零 VL 存储（`VSSP-24`）|普通向量操作与整寄存器操作需按 fuOpType 分开分类。|
|拆分与合并申请|读合并项交接|向量读拆分与合并申请同拍交接（`X_VLSplitImp_MERGE`）|从真实直接接线采集，0通道；同类型其他通道由模块清单独立覆盖。 本条件只证明直接相连的请求接口同时交接；合并器仍会按redirect取消判定筛除请求，不声称一定新分配条目。|
|拆分与合并申请|写lane1合并项交接|向量写拆分与合并申请同拍交接（拆分口1）（`X_VSSplitImp_MERGE_L1`）|真实拆分口1合并申请及对应合并端口直连；load对应merge.fromSplit_1，store对应另一个merge实例的fromSplit_0。 本条件只证明直接相连的请求接口同时交接；合并器仍会按redirect取消判定筛除请求，不声称一定新分配条目。|
|公共路径交接|LoadUnit向量重放入口|接收队列重放：向量访问（`CLASS_LoadUnit_io_replay_isvec_1`）|本地IO属性分类；向量/预取的完整功能树在独立专题，公共通路只记录实际端口。|
|公共路径交接|向量跨界store|接收跨界入口0请求：向量访问（`CLASS_StoreMisalignBuffer_io_enq_0_req_isvec_1`）|本地IO属性分类；向量/预取的完整功能树在独立专题，公共通路只记录实际端口。|
|公共路径交接|16字节翻译请求|通道 0 输入 16 字节向量访问大小编码 4（`TLB-L0-SIZE4`）|LoadUnit.scala:396 对向量访问使用 alignedType；连续地址向量片段 alignedType=4，是实际可达 16 字节大小。|
|队列完成|LQ向量清理反馈|向量反馈口0要求清理相关队列项（`LQ_VEC_FB_0_F1`）|feedback[0]=FLUSH，表示清理/异常反馈；不能称为Cache命中或把它等同提交标志。VecBundle.scala:171–180、229。|
|队列完成|SQ向量提交反馈|向量反馈口0报告微操作提交（`SQ_VEC_FB_0_COMMIT1`）|feedback[1]=COMMIT，表示merge buffer提交一个微操作；与FLUSH bit0分别分类，不新增全交叉。LoadQueue实际无bit1端口，不向LoadQueue补造。|
|合并与重放|写片段部分重放|部分重放反馈（`VSM-09`）|仅重试未完成片段，vecReplayMbIdx 指向继续保留的合并工作项。|
|合并与写回|保留尾部策略|向量读结果要求尾部保留策略（通道 0）（`VLM-24-L0`）|vta=0 表示尾部保留，vta=1 可无关；策略正确性由数据检查验证。|
|分段访存|分段读缓存|分段读请求被缓存接收（`VSEG-14`）|按 io_rdcache_is128Req=0/1 分类跨 16 字节拆分形式。|
|首故障长度|两反馈同ROB不同长度|两份反馈的长度不同（`VFOF-11`）|明确比较同一 ROB 指令的两份长度信息，覆盖选择较短有效长度的输入竞争。|
|异常调试|向量元素调试动作|收到带触发器动作的元素结果：进入调试模式（`VLM-11-L0-A1`）|TriggerAction 0=断点异常、1=调试模式、15=无动作；trace 2/3/4 在当前生成路径无来源，不进正向分母。|

### 12. 预取

接收软件/硬件预取意图与访存训练，在当前使能环境下经翻译过滤发布各级预取。

顶层观察：软件预取发射、ifetchPrefetch、L2/L3预取输出。

内部落脚：SMSPrefetcher、L1Prefetcher、LoadUnit预取/训练口、TLB预取属性和load家族lane3。

功能分支：软件取指/读/写预取与LoadUnit接收；训练输入、全局/局部使能和模式；预取翻译缺失、权限与PBMT属性；L1请求/背压、来源和置信度；L2/L3地址发布、取指提示及淘汰通知。

边界：训练输入不证明历史模式已学习；SMS跨度只是配置输入；L1Prefetcher到LoadUnit之间有流水，禁止用同拍valid证明同事务。

本次清单主归属：155条active，涉及LoadUnit（10）、TLBNonBlock（21）、PTWNewFilter（5）、SMSPrefetcher（47）、L1Prefetcher（58）、MemBlock（14）。完整ID及典型功能交叉引用见`top_down_mapping.json`。

|二级职责|三级场景|四级叶子及来源ID|命中精确含义|
|---|---|---|---|
|软件预取|读预取入口|标量入口0接收软件读预取（`TOP_SWPF_0_9`）|软件预取编码依据src/main/scala/xiangshan/package.scala:561-563。|
|训练与使能|SMS模式输入|训练时 AGT=1、PHT=1（通道 0）（`SMS-MODE-L0-A1P1`）|AGT 是活动区域生成表，PHT 是访问图案历史表；仅控制输入分类，不用内部命中作特性。|
|训练与使能|步长训练开启|步长训练输入（通道 0），使能=1（`L1PF-STRIDE-L0-EN1`）|PC 与地址只能在该通道 valid 下解释。|
|公共路径交接|LoadUnit硬件预取输入|硬件预取输入出现（`LDU-16_03_0_0_0`）|四个独立接口事件；`io_prefetch_req_valid` 仅代表输入出现，没有 ready 不能称为接收。|
|公共路径交接|专用TLB lane3请求|load 变体通道 3 出现翻译请求（`TLB-L3-REQ`）|load 变体 lane 3 来自 L1Prefetcher，不是外部 l2_tlb_req。此生成类型没有 req_ready，valid 只表示边界请求出现。|
|翻译过滤|IO属性响应|收到非 miss PBMT=2（`SMS-PBMT-2`）|0 默认 PMA、1 非缓存主存、2 IO，3 保留排除。|
|各级发布|L1真实接收|L1 请求被接收（`L1PF-L1-RDY1`）|背压与接收分别统计。|
|各级发布|L2地址发布|发布 L2 预取地址（`SMS-L2`）|Valid-only 输出；不称下游已接收。|
|各级发布|L3地址发布|发布L3预取地址（`TOP_L3PF`）|当前IO组合，按MemBlock时钟上升沿观察更新前值，reset期间不采集。|
|取指提示|软件取指提示|读通路0发出取指预取提示（`TOP_IFETCHPF_0`）|当前IO组合，按MemBlock时钟上升沿观察更新前值，reset期间不采集。|

## 典型叶子的完整采集条件与独立预期检查

每条条件保留其当前真实IO定义。多个实例共用同类型catalog时，此处选首个实际实例示范；全部实例、lane和合法编码均保留在源catalog及模块文档，不能据此缩减覆盖分母。跨模块条件已按review确认的直连接线展开；没有把不同流水阶段请求强制同拍关联。

### 请求接收与队列生命周期

**分配申请 → 读队列申请 → 分配槽0出现读队列分配请求**（`TOP_ALLOC_0_0`）

```systemverilog
!MemBlock.reset && (MemBlock.io_ooo_to_mem_enqLsq_req_0_valid && MemBlock.io_ooo_to_mem_enqLsq_needAlloc_0[0])
```

命中含义：这是边界分配请求事件；顶层没有enqLsq ready，不把它称作在所有redirect场景下均成功分配。

独立预期检查：对应接口的结果、数据与事务归属由独立检查核对。

依据：src/main/scala/xiangshan/mem/MemBlock.scala:304；build/rtl/MemBlock.sv:372。

**分配申请 → 写队列申请 → 分配槽5出现写队列分配请求**（`TOP_ALLOC_5_1`）

```systemverilog
!MemBlock.reset && (MemBlock.io_ooo_to_mem_enqLsq_req_5_valid && MemBlock.io_ooo_to_mem_enqLsq_needAlloc_5[1])
```

命中含义：这是边界分配请求事件；顶层没有enqLsq ready，不把它称作在所有redirect场景下均成功分配。

独立预期检查：对应接口的结果、数据与事务归属由独立检查核对。

依据：src/main/scala/xiangshan/mem/MemBlock.scala:304；build/rtl/MemBlock.sv:377。

**分配申请 → 多路并发 → 同拍至少两路提出队列分配申请**（`LSQ-02`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_lsq.reset && ((MemBlock.inner_lsq.io_enq_req_0_valid && (|MemBlock.inner_lsq.io_enq_needAlloc_0) && MemBlock.inner_lsq.io_enq_req_1_valid && (|MemBlock.inner_lsq.io_enq_needAlloc_1)) || (MemBlock.inner_lsq.io_enq_req_0_valid && (|MemBlock.inner_lsq.io_enq_needAlloc_0) && MemBlock.inner_lsq.io_enq_req_2_valid && (|MemBlock.inner_lsq.io_enq_needAlloc_2)) || (MemBlock.inner_lsq.io_enq_req_0_valid && (|MemBlock.inner_lsq.io_enq_needAlloc_0) && MemBlock.inner_lsq.io_enq_req_3_valid && (|MemBlock.inner_lsq.io_enq_needAlloc_3)) || (MemBlock.inner_lsq.io_enq_req_0_valid && (|MemBlock.inner_lsq.io_enq_needAlloc_0) && MemBlock.inner_lsq.io_enq_req_4_valid && (|MemBlock.inner_lsq.io_enq_needAlloc_4)) || (MemBlock.inner_lsq.io_enq_req_0_valid && (|MemBlock.inner_lsq.io_enq_needAlloc_0) && MemBlock.inner_lsq.io_enq_req_5_valid && (|MemBlock.inner_lsq.io_enq_needAlloc_5)) || (MemBlock.inner_lsq.io_enq_req_1_valid && (|MemBlock.inner_lsq.io_enq_needAlloc_1) && MemBlock.inner_lsq.io_enq_req_2_valid && (|MemBlock.inner_lsq.io_enq_needAlloc_2)) || (MemBlock.inner_lsq.io_enq_req_1_valid && (|MemBlock.inner_lsq.io_enq_needAlloc_1) && MemBlock.inner_lsq.io_enq_req_3_valid && (|MemBlock.inner_lsq.io_enq_needAlloc_3)) || (MemBlock.inner_lsq.io_enq_req_1_valid && (|MemBlock.inner_lsq.io_enq_needAlloc_1) && MemBlock.inner_lsq.io_enq_req_4_valid && (|MemBlock.inner_lsq.io_enq_needAlloc_4)) || (MemBlock.inner_lsq.io_enq_req_1_valid && (|MemBlock.inner_lsq.io_enq_needAlloc_1) && MemBlock.inner_lsq.io_enq_req_5_valid && (|MemBlock.inner_lsq.io_enq_needAlloc_5)) || (MemBlock.inner_lsq.io_enq_req_2_valid && (|MemBlock.inner_lsq.io_enq_needAlloc_2) && MemBlock.inner_lsq.io_enq_req_3_valid && (|MemBlock.inner_lsq.io_enq_needAlloc_3)) || (MemBlock.inner_lsq.io_enq_req_2_valid && (|MemBlock.inner_lsq.io_enq_needAlloc_2) && MemBlock.inner_lsq.io_enq_req_4_valid && (|MemBlock.inner_lsq.io_enq_needAlloc_4)) || (MemBlock.inner_lsq.io_enq_req_2_valid && (|MemBlock.inner_lsq.io_enq_needAlloc_2) && MemBlock.inner_lsq.io_enq_req_5_valid && (|MemBlock.inner_lsq.io_enq_needAlloc_5)) || (MemBlock.inner_lsq.io_enq_req_3_valid && (|MemBlock.inner_lsq.io_enq_needAlloc_3) && MemBlock.inner_lsq.io_enq_req_4_valid && (|MemBlock.inner_lsq.io_enq_needAlloc_4)) || (MemBlock.inner_lsq.io_enq_req_3_valid && (|MemBlock.inner_lsq.io_enq_needAlloc_3) && MemBlock.inner_lsq.io_enq_req_5_valid && (|MemBlock.inner_lsq.io_enq_needAlloc_5)) || (MemBlock.inner_lsq.io_enq_req_4_valid && (|MemBlock.inner_lsq.io_enq_needAlloc_4) && MemBlock.inner_lsq.io_enq_req_5_valid && (|MemBlock.inner_lsq.io_enq_needAlloc_5)))
```

命中含义：每路valid与自身needAlloc非零同时成立；不声称redirect下仍完成实际分配。

独立预期检查：多槽分配无冲突。

依据：src/main/scala/xiangshan/mem/lsqueue/LSQWrapper.scala:67；build/rtl/LsqWrapper.sv:131。

**store提交 → ROB通知 → ROB通知提交 2 个标量store**（`SQ_COMMIT_2`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_lsq.storeQueue.reset && (MemBlock.inner_lsq.storeQueue.io_rob_scommit == 2)
```

命中含义：当前配置CommitWidth=8；这是ROB提交输入，不是Cache写完成报告，向量提交另走反馈。

独立预期检查：对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。

依据：src/main/scala/xiangshan/mem/lsqueue/StoreQueue.scala:151；build/rtl/StoreQueue.sv:681。

**容量报告 → 下一批分配受限 → store队列报告不能接收下一批分配**（`SQ_FULL`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_lsq.storeQueue.reset && (MemBlock.inner_lsq.storeQueue.io_sqFull)
```

命中含义：sqFull=!allowEnqueue；allowEnqueue以validCount<=StoreQueueSize-LSQStEnqWidth为界，不代表物理表项全占满。StoreQueue.scala:293、1562。

独立预期检查：对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。

依据：src/main/scala/xiangshan/mem/lsqueue/StoreQueue.scala:151；build/rtl/StoreQueue.sv:836。

**释放报告 → load条目释放 → 收到2项出队数量报告**（`LQ_DEQ_2`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_lsq.loadQueue.reset && (MemBlock.inner_lsq.loadQueue.io_lqDeq == 2)
```

命中含义：本拍观察的是寄存后的出队计数报告；不与当前队首属性拼接为同一批出队。LoadQueue计数最多8，StoreQueue最多2。

独立预期检查：对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。

依据：src/main/scala/xiangshan/mem/lsqueue/LoadQueue.scala:154；build/rtl/LoadQueue.sv:911。

**入口流控 → 标量请求背压 → 标量读发射口0受背压**（`TOP_LD_STALL_0`）

```systemverilog
!MemBlock.reset && (MemBlock.io_ooo_to_mem_issueLda_0_valid && !MemBlock.io_ooo_to_mem_issueLda_0_ready)
```

命中含义：当前IO组合，按MemBlock时钟上升沿观察更新前值，reset期间不采集。

独立预期检查：对应接口的结果、数据与事务归属由独立检查核对。

依据：src/main/scala/xiangshan/mem/MemBlock.scala:304；build/rtl/MemBlock.sv:655。

### 标量读写与结果交付

**普通load → 有符号字节 → 字节有符号读请求接收**（`LDU_OP_000`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_LoadUnit_0.reset && (!MemBlock.inner_LoadUnit_0.reset && (MemBlock.inner_LoadUnit_0.io_ldin_valid && MemBlock.inner_LoadUnit_0.io_ldin_ready && MemBlock.inner_LoadUnit_0.io_ldin_bits_uop_fuOpType == 9'd0))
```

命中含义：编码：src/main/scala/xiangshan/package.scala:531–575；向量和预取专题在最终树单独归类。

独立预期检查：对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。

依据：src/main/scala/xiangshan/mem/pipeline/LoadUnit.scala:112；build/rtl/LoadUnit.sv:67。

**普通load → 无符号字 → 字无符号读请求接收**（`LDU_OP_006`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_LoadUnit_0.reset && (!MemBlock.inner_LoadUnit_0.reset && (MemBlock.inner_LoadUnit_0.io_ldin_valid && MemBlock.inner_LoadUnit_0.io_ldin_ready && MemBlock.inner_LoadUnit_0.io_ldin_bits_uop_fuOpType == 9'd6))
```

命中含义：编码：src/main/scala/xiangshan/package.scala:531–575；向量和预取专题在最终树单独归类。

独立预期检查：对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。

依据：src/main/scala/xiangshan/mem/pipeline/LoadUnit.scala:112；build/rtl/LoadUnit.sv:67。

**Hypervisor访问 → HLV.D → HLV.D请求接收**（`LDU_OP_019`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_LoadUnit_0.reset && (!MemBlock.inner_LoadUnit_0.reset && (MemBlock.inner_LoadUnit_0.io_ldin_valid && MemBlock.inner_LoadUnit_0.io_ldin_ready && MemBlock.inner_LoadUnit_0.io_ldin_bits_uop_fuOpType == 9'd19))
```

命中含义：编码：src/main/scala/xiangshan/package.scala:531–575；向量和预取专题在最终树单独归类。

独立预期检查：对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。

依据：src/main/scala/xiangshan/mem/pipeline/LoadUnit.scala:112；build/rtl/LoadUnit.sv:67。

**Hypervisor访问 → HLVX.WU → HLVX.WU请求接收**（`LDU_OP_030`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_LoadUnit_0.reset && (!MemBlock.inner_LoadUnit_0.reset && (MemBlock.inner_LoadUnit_0.io_ldin_valid && MemBlock.inner_LoadUnit_0.io_ldin_ready && MemBlock.inner_LoadUnit_0.io_ldin_bits_uop_fuOpType == 9'd30))
```

命中含义：编码：src/main/scala/xiangshan/package.scala:531–575；向量和预取专题在最终树单独归类。

独立预期检查：对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。

依据：src/main/scala/xiangshan/mem/pipeline/LoadUnit.scala:112；build/rtl/LoadUnit.sv:67。

**Hypervisor访问 → HSV.D → HSV.D地址请求接收**（`STU_OP_019`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_StoreUnit_0.reset && (!MemBlock.inner_StoreUnit_0.reset && (MemBlock.inner_StoreUnit_0.io_stin_valid && MemBlock.inner_StoreUnit_0.io_stin_ready && MemBlock.inner_StoreUnit_0.io_stin_bits_uop_fuOpType == 9'd19))
```

命中含义：编码：src/main/scala/xiangshan/package.scala:574–605。

独立预期检查：对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。

依据：src/main/scala/xiangshan/mem/pipeline/StoreUnit.scala:37；build/rtl/StoreUnit.sv:66。

**store地址与数据 → 独立数据接收 → 接收一份 store 数据**（`STD-01`）

```systemverilog
!MemBlock.reset && (MemBlock.inner_stdExeUnits_0.io_in_valid && MemBlock.inner_stdExeUnits_0.io_in_ready)
```

命中含义：接收事件；按 `io_in_bits_uop_fuOpType` 分类，合法取值由发射端决定。

独立预期检查：数据与对应 SQ 身份应一起送出。

依据：src/main/scala/xiangshan/backend/exu/ExeUnit.scala:439；build/rtl/MemExeUnit.sv:59。

**store地址与数据 → 地址发布 → 向SQ发布store地址**（`STU-07_01_0_0_0`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_StoreUnit_0.reset && (!MemBlock.inner_StoreUnit_0.reset && (MemBlock.inner_StoreUnit_0.io_lsq_valid))
```

命中含义：两个独立发布事件；地址提交按 `io_lsq_bits_miss`、`io_lsq_bits_nc` 分仓；掩码采集 `io_st_mask_out_bits_mask`。

独立预期检查：SQ 地址、mask 与索引归属正确。

依据：src/main/scala/xiangshan/mem/pipeline/StoreUnit.scala:37；build/rtl/StoreUnit.sv:159。

**执行报告 → 提前唤醒 → 读唤醒口0发布目标寄存器**（`TOP_LD_WAKEUP_0`）

```systemverilog
!MemBlock.reset && (!MemBlock.reset && (MemBlock.io_mem_to_ooo_wakeup_0_valid))
```

命中含义：Valid-only提前唤醒报告，不等于load最终成功或数据写回。

独立预期检查：唤醒目标、后续重试及最终写回由独立检查核对。

依据：src/main/scala/xiangshan/mem/MemBlock.scala:185,875；src/main/scala/xiangshan/mem/pipeline/LoadUnit.scala:879–886；build/rtl/MemBlock.sv:1042–1056,11801–11808。

**执行报告 → 反馈hit=1 → store发射反馈口0报告hit=1**（`TOP_ST_FEEDBACK_0_1`）

```systemverilog
!MemBlock.reset && (!MemBlock.reset && (MemBlock.io_mem_to_ooo_staIqFeedback_0_feedbackSlow_valid && MemBlock.io_mem_to_ooo_staIqFeedback_0_feedbackSlow_bits_hit == 1'b1))
```

命中含义：hit=1表示此反馈不要求本轮重试，不代表整条store、提交或写内存完整成功。顶层在普通store与原子反馈间选择，条件不区分来源。Valid-only，没有ready。

独立预期检查：反馈事务、hit/重试决策及后续执行正确性由独立检查核对。

依据：src/main/scala/xiangshan/mem/MemBlock.scala:1265,1861–1865；src/main/scala/xiangshan/mem/pipeline/AtomicsUnit.scala:445–446；build/rtl/MemBlock.sv:31245–31268；build/rtl/StoreUnit.sv:976,1417。

**执行报告 → 读写回有效 → 读写回口0发布有效结果**（`TOP_LD_WB_0`）

```systemverilog
!MemBlock.reset && (MemBlock.io_mem_to_ooo_writebackLda_0_valid)
```

命中含义：当前IO组合，按MemBlock时钟上升沿观察更新前值，reset期间不采集。

独立预期检查：对应接口的结果、数据与事务归属由独立检查核对。

依据：src/main/scala/xiangshan/mem/MemBlock.scala:304；build/rtl/MemBlock.sv:833。

### 地址翻译与访问保护

**翻译请求 → 显式Hypervisor属性 → 通道 0 带 hypervisor 显式访问属性**（`TLB-L0-HYPERINST`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_dtlb_ld_tlb_ld.reset && (!MemBlock.inner_dtlb_ld_tlb_ld.reset && (MemBlock.inner_dtlb_ld_tlb_ld.io_requestor_0_req_valid && MemBlock.inner_dtlb_ld_tlb_ld.io_requestor_0_req_bits_hyperinst))
```

命中含义：只描述本拍输入属性；不把它等同于后续内部处理结果。

独立预期检查：协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。

依据：src/main/scala/xiangshan/cache/mmu/TLB.scala:48-100,431-459,555-603,804; src/main/scala/xiangshan/cache/mmu/MMUBundle.scala:416-433; src/main/scala/xiangshan/cache/mmu/MMUConst.scala:141-158; build/rtl/TLBNonBlock.sv:58。

**页表补充 → 两阶段翻译 → 通道 0 发出VS 与 G 两阶段页表请求**（`TLB-L0-PTW3`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_dtlb_ld_tlb_ld.reset && (!MemBlock.inner_dtlb_ld_tlb_ld.reset && (MemBlock.inner_dtlb_ld_tlb_ld.io_ptw_req_0_valid && MemBlock.inner_dtlb_ld_tlb_ld.io_ptw_req_0_bits_s2xlate == 2'd3))
```

命中含义：s2xlate 是实际页表请求输出分类，可证明真实阶段请求；不靠当前 CSR 输入推断已延迟的上下文。

独立预期检查：协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。

依据：src/main/scala/xiangshan/cache/mmu/TLB.scala:48-100,431-459,555-603,804; src/main/scala/xiangshan/cache/mmu/MMUBundle.scala:416-433; src/main/scala/xiangshan/cache/mmu/MMUConst.scala:141-158; build/rtl/TLBNonBlock.sv:58。

**页表补充 → 同VPN同阶段并发 → 通道 0/1 同拍请求相同 VPN 与阶段**（`PTWF-PAIR0-1-SAME`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_dtlbRepeater.reset && (!MemBlock.inner_dtlbRepeater.reset && (MemBlock.inner_dtlbRepeater.io_tlb_req_0_valid && MemBlock.inner_dtlbRepeater.io_tlb_req_1_valid && MemBlock.inner_dtlbRepeater.io_tlb_req_0_bits_vpn == MemBlock.inner_dtlbRepeater.io_tlb_req_1_bits_vpn && MemBlock.inner_dtlbRepeater.io_tlb_req_0_bits_s2xlate == MemBlock.inner_dtlbRepeater.io_tlb_req_1_bits_s2xlate))
```

命中含义：只覆盖输入地址/阶段相同，不能推断内部已合并，也不证明 ASID/VMID 之外的历史关系。

独立预期检查：协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。

依据：src/main/scala/xiangshan/cache/mmu/Repeater.scala:338-440; src/main/scala/xiangshan/mem/MemBlock.scala:694-794; build/rtl/PTWNewFilter.sv:58。

**属性响应 → 非缓存主存 → 通道 0 非 miss 响应报告NC 非缓存**（`TLB-L0-PBMT1`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_dtlb_ld_tlb_ld.reset && (!MemBlock.inner_dtlb_ld_tlb_ld.reset && (MemBlock.inner_dtlb_ld_tlb_ld.io_requestor_0_resp_valid && !MemBlock.inner_dtlb_ld_tlb_ld.io_requestor_0_resp_bits_miss && MemBlock.inner_dtlb_ld_tlb_ld.io_requestor_0_resp_bits_pbmt_0 == 2'd1))
```

命中含义：PBMT=3 保留，不作为合法正向目标。

独立预期检查：协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。

依据：src/main/scala/xiangshan/cache/mmu/TLB.scala:48-100,431-459,555-603,804; src/main/scala/xiangshan/cache/mmu/MMUBundle.scala:416-433; src/main/scala/xiangshan/cache/mmu/MMUConst.scala:141-158; build/rtl/TLBNonBlock.sv:58。

**权限环境 → MXR输入 → mxr=1 输入配置与请求并发**（`TLB-PRIV-MXR1`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_dtlb_ld_tlb_ld.reset && (!MemBlock.inner_dtlb_ld_tlb_ld.reset && (MemBlock.inner_dtlb_ld_tlb_ld.io_requestor_0_req_valid && MemBlock.inner_dtlb_ld_tlb_ld.io_csr_priv_mxr == 1'b1))
```

命中含义：mxr=1 输入配置与请求并发

独立预期检查：协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。

依据：src/main/scala/xiangshan/cache/mmu/TLB.scala:48-100,431-459,555-603,804; src/main/scala/xiangshan/cache/mmu/MMUBundle.scala:416-433; src/main/scala/xiangshan/cache/mmu/MMUConst.scala:141-158; build/rtl/TLBNonBlock.sv:58。

**指针屏蔽 → 屏蔽高16位输入 → mseccfg 指针屏蔽输入为屏蔽高 16 位时请求出现**（`TLB-PMM-MSECCFG3`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_dtlb_ld_tlb_ld.reset && (!MemBlock.inner_dtlb_ld_tlb_ld.reset && (MemBlock.inner_dtlb_ld_tlb_ld.io_requestor_0_req_valid && MemBlock.inner_dtlb_ld_tlb_ld.io_csr_pmm_mseccfg == 2'd3))
```

命中含义：本拍输入配置条件；实际有效地址由模式与屏蔽规则检查，不将寄存器选择条件省略后声称实际屏蔽已生效。

独立预期检查：协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。

依据：src/main/scala/xiangshan/cache/mmu/TLB.scala:48-100,431-459,555-603,804; src/main/scala/xiangshan/cache/mmu/MMUBundle.scala:416-433; src/main/scala/xiangshan/cache/mmu/MMUConst.scala:141-158; build/rtl/TLBNonBlock.sv:58。

**地址空间失效 → 全部地址空间 → 地址空间失效输入：所有地址、所有ASID/VMID**（`TOP_SFENCE_11`）

```systemverilog
!MemBlock.reset && (MemBlock.io_ooo_to_mem_sfence_valid && MemBlock.io_ooo_to_mem_sfence_bits_rs1 == 1'b1 && MemBlock.io_ooo_to_mem_sfence_bits_rs2 == 1'b1)
```

命中含义：rs1/rs2是“源寄存器为x0”的布尔标志，不是寄存器编号或源值：1表示x0，0表示非x0。rs1=1选择所有地址，rs1=0使用addr；rs2=1选择全部ID，rs2=0使用id。ID是ASID或VMID，随SFENCE/HFENCE类型解释。依据Fence.scala:67–77。顶层输入比内部sfence早两拍，本条件不声称内部本拍失效。

独立预期检查：对应接口的结果、数据与事务归属由独立检查核对。

依据：src/main/scala/xiangshan/mem/MemBlock.scala:304；build/rtl/MemBlock.sv:265；src/main/scala/xiangshan/backend/fu/Fence.scala:67。

**保护配置 → 锁定位写入 → 写 pmp 第 0 项配置且输入 L=1**（`PMP-PMP-CFG0-LOCK1`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_pmp.reset && (!MemBlock.inner_pmp.reset && (MemBlock.inner_pmp.io_distribute_csr_w_valid && MemBlock.inner_pmp.io_distribute_csr_w_bits_addr == 12'h3a0 && MemBlock.inner_pmp.io_distribute_csr_w_bits_data[7] == 1'b1))
```

命中含义：8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。

独立预期检查：协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。

依据：src/main/scala/xiangshan/backend/fu/PMP.scala:42-109,296-366; src/main/scala/xiangshan/backend/fu/util/CSRConst.scala:34-35; build/rtl/PMP.sv:58。

**保护请求 → 首项TOR范围与读属性 → 地址命中首项 pmp TOR 范围，配置 r=0**（`PMPC-PMP0-TOR-R0`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_pmp_checkers_0.reset && (!MemBlock.inner_pmp_checkers_0.reset && (MemBlock.inner_pmp_checkers_0.io_req_valid && (MemBlock.inner_pmp_checkers_0.io_req_bits_addr < 48'h38020000 || MemBlock.inner_pmp_checkers_0.io_req_bits_addr > 48'h38020fff || MemBlock.inner_pmp_checkers_0.io_check_env_debug) && (MemBlock.inner_pmp_checkers_0.io_check_env_pmp_0_cfg_a == 1 && MemBlock.inner_pmp_checkers_0.io_req_bits_addr < {MemBlock.inner_pmp_checkers_0.io_check_env_pmp_0_addr[45:10],12'b0}) && MemBlock.inner_pmp_checkers_0.io_check_env_pmp_0_cfg_r == 1'b0))
```

命中含义：地址命中首项几何范围，并满足 debug 区域额外匹配门控；首项没有更低编号优先项。4 KiB 粒度下 compare_addr={addr[45:10],12'b0}，NAPOT 用 mask 忽略区域低位。本行只覆盖匹配输入及配置字段，不等于最终拒绝：M 模式解锁绕过、PMP/PMA 合并及命令读写属性仍参与最终结果。

独立预期检查：协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。

依据：src/main/scala/xiangshan/backend/fu/PMP.scala:193-246,405-461,563-624; src/main/scala/xiangshan/backend/fu/PMA.scala:212-219; build/rtl/PMPChecker_12.sv:58。

### 访存依赖、转发与重放

**转发查询 → SQ查询 → load 转发查询 0 有效**（`SQ_FORWARD_0`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_lsq.storeQueue.reset && (MemBlock.inner_lsq.storeQueue.io_forward_0_valid)
```

命中含义：转发响应无valid且晚一拍，不能用本拍query配旧mask。

独立预期检查：对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。

依据：src/main/scala/xiangshan/mem/lsqueue/StoreQueue.scala:151；build/rtl/StoreQueue.sv:537。

**转发查询 → Uncache查询 → load 发起非缓存缓冲转发查询**（`UNCACHE_QUERY_L0`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_uncache.reset && (MemBlock.inner_uncache.io_forward_0_valid)
```

命中含义：只覆盖有效查询输入；无当前响应 valid，不采集历史 mask。

独立预期检查：对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。

依据：src/main/scala/xiangshan/cache/dcache/Uncache.scala:191；build/rtl/Uncache.sv:102。

**转发报告 → 所需字节完整转发 → LoadUnit0向LSQ报告完整前递**（`X_LD_FORWARD_REPORT_0`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_LoadUnit_0.reset && !MemBlock.inner_lsq.reset && ((MemBlock.inner_LoadUnit_0.io_lsq_ldin_valid && MemBlock.inner_LoadUnit_0.io_lsq_ldin_bits_rep_info_full_fwd) && (MemBlock.inner_lsq.io_ldu_ldin_0_valid && MemBlock.inner_lsq.io_ldu_ldin_0_bits_rep_info_full_fwd))
```

命中含义：同拍后级有效报告直连；不以query当前mask替代，且不区分SQ/Sbuffer/Uncache是哪方供数。 full_fwd是本次请求所需字节均被转发掩码覆盖且SQ数据不无效的接口报告；不证明数据数值正确。

独立预期检查：数据来源与byte覆盖正确性需要独立时序检查。

依据：src/main/scala/xiangshan/mem/pipeline/LoadUnit.scala:1401；build/rtl/MemBlock.sv:10677。

**次序检查 → store-load查询 → stld 顺序查询 0 被接收**（`LQ_stld_QUERY_0`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_lsq.loadQueue.reset && (MemBlock.inner_lsq.loadQueue.io_ldu_stld_nuke_query_0_req_valid && MemBlock.inner_lsq.loadQueue.io_ldu_stld_nuke_query_0_req_ready)
```

命中含义：stld 顺序查询 0 被接收

独立预期检查：对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。

依据：src/main/scala/xiangshan/mem/lsqueue/LoadQueue.scala:154；build/rtl/LoadQueue.sv:143。

**次序检查 → 读读重取标志 → 读读查询 0 返回重取指令标志**（`LQ_RAR_REPORT_0`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_lsq.loadQueue.reset && (MemBlock.inner_lsq.loadQueue.io_ldu_ldld_nuke_query_0_resp_valid && MemBlock.inner_lsq.loadQueue.io_ldu_ldld_nuke_query_0_resp_bits_rep_frm_fetch)
```

命中含义：读读查询 0 返回重取指令标志

独立预期检查：对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。

依据：src/main/scala/xiangshan/mem/lsqueue/LoadQueue.scala:154；build/rtl/LoadQueue.sv:194。

**重试原因 → store数据尚未就绪 → load报告口0携带重放原因：store转发数据尚未就绪**（`LQ_CAUSE_0_2`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_lsq.loadQueue.reset && (MemBlock.inner_lsq.loadQueue.io_ldu_ldin_0_valid && MemBlock.inner_lsq.loadQueue.io_ldu_ldin_0_bits_rep_info_cause_2)
```

命中含义：有效执行报告中的所选重放原因；不是本拍已完成重放。原因编码见LoadQueueReplay.scala:37–77，实际赋值见LoadUnit.scala:1439–1448、1625–1641。

独立预期检查：对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。

依据：src/main/scala/xiangshan/mem/lsqueue/LoadQueue.scala:154；build/rtl/LoadQueue.sv:221。

**重放交接 → LSQ交给LoadUnit → LoadUnit0接收LSQ重放通道0**（`X_LD_REPLAY_INPUT_0`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_LoadUnit_0.reset && !MemBlock.inner_lsq.reset && ((MemBlock.inner_lsq.io_replay_0_valid && MemBlock.inner_lsq.io_replay_0_ready) && (MemBlock.inner_LoadUnit_0.io_replay_valid && MemBlock.inner_LoadUnit_0.io_replay_ready))
```

命中含义：MemBlock连接逐lane重放；事件为当前握手，不据此推断某个历史重放原因已解除。

独立预期检查：匹配重放payload和队列身份。

依据：src/main/scala/xiangshan/mem/MemBlock.scala:1003；build/rtl/MemBlock.sv:10677。

**回滚报告 → 非缓存冲突回滚 → 报告非缓存冲突回滚**（`LQ_NACK_ROLLBACK`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_lsq.loadQueue.reset && (MemBlock.inner_lsq.loadQueue.io_nack_rollback_0_valid)
```

命中含义：报告非缓存冲突回滚

独立预期检查：对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。

依据：src/main/scala/xiangshan/mem/lsqueue/LoadQueue.scala:154；build/rtl/LoadQueue.sv:869。

### 跨界访问拆分与汇合

**标量移交 → 标量跨界load → 接收跨界入口0请求：标量访问**（`CLASS_LoadMisalignBuffer_io_enq_0_req_isvec_0`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_loadMisalignBuffer.reset && (!MemBlock.inner_loadMisalignBuffer.reset && (MemBlock.inner_loadMisalignBuffer.io_enq_0_req_valid && MemBlock.inner_loadMisalignBuffer.io_enq_0_req_ready && MemBlock.inner_loadMisalignBuffer.io_enq_0_req_bits_isvec == 0))
```

命中含义：本地IO属性分类；向量/预取的完整功能树在独立专题，公共通路只记录实际端口。

独立预期检查：对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。

依据：src/main/scala/xiangshan/mem/lsqueue/LoadMisalignBuffer.scala:39；build/rtl/LoadMisalignBuffer.sv:65。

**子请求 → 非最终load → 发出非最终子load**（`LMA-03_01_0_0_0`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_loadMisalignBuffer.reset && (!MemBlock.inner_loadMisalignBuffer.reset && (MemBlock.inner_loadMisalignBuffer.io_splitLoadReq_valid && MemBlock.inner_loadMisalignBuffer.io_splitLoadReq_ready && MemBlock.inner_loadMisalignBuffer.io_splitLoadReq_bits_isFinalSplit == 0))
```

命中含义：b=0、1；isFinalSplit=0 表示非最终子请求，可能还包含唤醒重发，不硬解释为第一次。

独立预期检查：子地址与 mask 覆盖原访问字节。

依据：src/main/scala/xiangshan/mem/lsqueue/LoadMisalignBuffer.scala:39；build/rtl/LoadMisalignBuffer.sv:191。

**子请求 → 最终load → 发出最终子load**（`LMA-03_01_0_0_1`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_loadMisalignBuffer.reset && (!MemBlock.inner_loadMisalignBuffer.reset && (MemBlock.inner_loadMisalignBuffer.io_splitLoadReq_valid && MemBlock.inner_loadMisalignBuffer.io_splitLoadReq_ready && MemBlock.inner_loadMisalignBuffer.io_splitLoadReq_bits_isFinalSplit == 1))
```

命中含义：b=0、1；isFinalSplit=0 表示非最终子请求，可能还包含唤醒重发，不硬解释为第一次。

独立预期检查：子地址与 mask 覆盖原访问字节。

依据：src/main/scala/xiangshan/mem/lsqueue/LoadMisalignBuffer.scala:39；build/rtl/LoadMisalignBuffer.sv:191。

**子响应 → store重试 → 子store响应：不要求重试**（`SMA_REPLAY_0`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_storeMisalignBuffer.reset && (!MemBlock.inner_storeMisalignBuffer.reset && (MemBlock.inner_storeMisalignBuffer.io_splitStoreResp_valid && MemBlock.inner_storeMisalignBuffer.io_splitStoreResp_bits_need_rep == 1'b0))
```

命中含义：仅响应类别；异常、MMIO、非缓存属性独立统计。

独立预期检查：数据、身份、异常及后续协议行为由独立正确性检查确认。

依据：src/main/scala/xiangshan/mem/lsqueue/StoreMisalignBuffer.scala:542–569。

**跨页协调 → SQ指针匹配 → 跨页store与当前SQ指针匹配**（`SQ_MA_MATCH`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_lsq.storeQueue.reset && (MemBlock.inner_lsq.storeQueue.io_maControl_toStoreQueue_crossPageWithHit)
```

命中含义：跨页store与当前SQ指针匹配

独立预期检查：对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。

依据：src/main/scala/xiangshan/mem/lsqueue/StoreQueue.scala:151；build/rtl/StoreQueue.sv:841。

**结果交付 → 普通load结果 → 普通跨界load结果被接收**（`LMA-09_01_0_0_0`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_loadMisalignBuffer.reset && (!MemBlock.inner_loadMisalignBuffer.reset && (MemBlock.inner_loadMisalignBuffer.io_writeBack_valid && MemBlock.inner_loadMisalignBuffer.io_writeBack_ready))
```

命中含义：两类分别建仓；普通成功 load 的部分合并结果可能经唤醒重发回到 LoadUnit，不能只统计本端 writeBack 作为全部完成。

独立预期检查：合并、扩展和异常正确。

依据：src/main/scala/xiangshan/mem/lsqueue/LoadMisalignBuffer.scala:39；build/rtl/LoadMisalignBuffer.sv:270。

### 原子访存

**操作类别 → LR.W → LR.W地址微操作接收**（`AMO_OP_002`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_atomicsUnit.reset && (!MemBlock.inner_atomicsUnit.reset && (MemBlock.inner_atomicsUnit.io_in_valid && MemBlock.inner_atomicsUnit.io_in_ready && MemBlock.inner_atomicsUnit.io_in_bits_uop_fuOpType[5:0] == 6'd2))
```

命中含义：低6位为操作，高3位用于微操作序号；src/main/scala/xiangshan/package.scala:606–640；AtomicsUnit.scala:150–153。

独立预期检查：对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。

依据：src/main/scala/xiangshan/mem/pipeline/AtomicsUnit.scala:37；build/rtl/AtomicsUnit.sv:62。

**操作类别 → AMOCAS.Q → AMOCAS.Q地址微操作接收**（`AMO_OP_044`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_atomicsUnit.reset && (!MemBlock.inner_atomicsUnit.reset && (MemBlock.inner_atomicsUnit.io_in_valid && MemBlock.inner_atomicsUnit.io_in_ready && MemBlock.inner_atomicsUnit.io_in_bits_uop_fuOpType[5:0] == 6'd44))
```

命中含义：低6位为操作，高3位用于微操作序号；src/main/scala/xiangshan/package.scala:606–640；AtomicsUnit.scala:150–153。

独立预期检查：对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。

依据：src/main/scala/xiangshan/mem/pipeline/AtomicsUnit.scala:37；build/rtl/AtomicsUnit.sv:62。

**多微操作 → 第二地址序号 → AMOCAS.Q地址微操作序号2被接收**（`AMOCASQ_ADDR_UOP_2`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_atomicsUnit.reset && (!MemBlock.inner_atomicsUnit.reset && (MemBlock.inner_atomicsUnit.io_in_valid && MemBlock.inner_atomicsUnit.io_in_ready && MemBlock.inner_atomicsUnit.io_in_bits_uop_fuOpType[5:0] == 6'd44 && MemBlock.inner_atomicsUnit.io_in_bits_uop_fuOpType[8:6] == 3'd2))
```

命中含义：AMOCAS.Q需两份地址微操作分别携带两个写回目的；本条件不声称两份均已到达。

独立预期检查：数据、身份、异常及后续协议行为由独立正确性检查确认。

依据：src/main/scala/xiangshan/mem/pipeline/AtomicsUnit.scala:84–99；src/main/scala/xiangshan/mem/pipeline/AtomicsUnit.scala:147–156。

**多微操作 → 数据序号3 → 原子数据端口1出现序号3微操作**（`AMO_DATA_UOP_1_3`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_atomicsUnit.reset && (!MemBlock.inner_atomicsUnit.reset && (MemBlock.inner_atomicsUnit.io_storeDataIn_1_valid && MemBlock.inner_atomicsUnit.io_storeDataIn_1_bits_uop_fuOpType[8:6] == 3'd3))
```

命中含义：普通LR/SC/AMO使用序号0；CAS.W/D使用0、1；CAS.Q使用0、1、2、3。具体指令与数据归属单独检查。

独立预期检查：数据、身份、异常及后续协议行为由独立正确性检查确认。

依据：src/main/scala/xiangshan/mem/pipeline/AtomicsUnit.scala:84–99；src/main/scala/xiangshan/mem/pipeline/AtomicsUnit.scala:119–166。

**排空协调 → 请求排空旧store → 原子单元请求排空旧store通路**（`AMO-04`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_atomicsUnit.reset && (!MemBlock.inner_atomicsUnit.reset && (MemBlock.inner_atomicsUnit.io_flush_sbuffer_valid && !MemBlock.inner_atomicsUnit.io_flush_sbuffer_empty))
```

命中含义：empty为MemBlock内Sbuffer.empty与Uncache.empty的合取；valid已经包含!empty，只说明本拍请求排空。

独立预期检查：在满足原子排序之前不进行不合法访问。

依据：src/main/scala/xiangshan/mem/pipeline/AtomicsUnit.scala:37；build/rtl/AtomicsUnit.sv:135。

**Cache响应 → 缺失等待 → 原子Cache缺失已进入等待处理**（`AMO_RSP_WAIT_MISS`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_atomicsUnit.reset && (!MemBlock.inner_atomicsUnit.reset && (MemBlock.inner_atomicsUnit.io_dcache_resp_valid && MemBlock.inner_atomicsUnit.io_dcache_resp_bits_miss && !MemBlock.inner_atomicsUnit.io_dcache_resp_bits_replay))
```

命中含义：只描述本拍miss且无replay的响应，不证明后续已经返回。

独立预期检查：数据、身份、异常及后续协议行为由独立正确性检查确认。

依据：src/main/scala/xiangshan/mem/pipeline/AtomicsUnit.scala:348–367；build/rtl/AtomicsUnit.sv:426–434。

**结果交付 → 有效原子结果 → 原子结果有效**（`AMO-13_01_0_0_0`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_atomicsUnit.reset && (!MemBlock.inner_atomicsUnit.reset && (MemBlock.inner_atomicsUnit.io_out_valid))
```

命中含义：两个独立输出事件；输出异常按 `io_out_bits_uop_exceptionVec_3`、`io_out_bits_uop_exceptionVec_4`、`io_out_bits_uop_exceptionVec_5`、`io_out_bits_uop_exceptionVec_6`、`io_out_bits_uop_exceptionVec_7`、`io_out_bits_uop_exceptionVec_13`、`io_out_bits_uop_exceptionVec_15`、`io_out_bits_uop_exceptionVec_19`、`io_out_bits_uop_exceptionVec_21`、`io_out_bits_uop_exceptionVec_23` 分仓。

独立预期检查：核对结果、ROB 身份与异常地址。

依据：src/main/scala/xiangshan/mem/pipeline/AtomicsUnit.scala:37；build/rtl/AtomicsUnit.sv:78。

**结果交付 → 原子调试动作 → 原子单元有效写回报告调试动作**（`AMO_TRIGGER_OUT_1`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_atomicsUnit.reset && (!MemBlock.inner_atomicsUnit.reset && (MemBlock.inner_atomicsUnit.io_out_valid && MemBlock.inner_atomicsUnit.io_out_bits_uop_trigger == 4'd1))
```

命中含义：输出为Valid-only，无ready。仅表示当前有效写回携带动作；不由当拍CSR配置推断触发原因，也不表示AMOCAS双写回已经全部完成。 采集还要求顶层MemBlock.reset为0；本地!reset为AtomicsUnit自身复位，二者均退出后才统计。

独立预期检查：原子写回事务、触发动作、异常及不应执行的内存副作用由独立检查核对。

依据：src/main/scala/xiangshan/mem/pipeline/AtomicsUnit.scala:182–234,264–275,479–486；src/main/scala/xiangshan/Bundle.scala:755–762；build/rtl/AtomicsUnit.sv:78–89,507,846。

### 缓存访问与一致性交互

**读Cache → 请求接收 → 读取请求接收**（`DCACHEWRAPPER_01_L0`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_dcache.reset && (MemBlock.inner_dcache.io_lsu_load_0_req_valid && MemBlock.inner_dcache.io_lsu_load_0_req_ready)
```

命中含义：一次 load 请求已进入缓存接口。

独立预期检查：对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。

依据：src/main/scala/xiangshan/cache/dcache/DCacheWrapper.scala:1782；build/rtl/DCacheWrapper.sv:117。

**读Cache → bank冲突报告 → 读取 bank 冲突报告**（`DCACHEWRAPPER_05_L0`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_dcache.reset && (MemBlock.inner_dcache.io_lsu_load_0_resp_valid && MemBlock.inner_dcache.io_lsu_load_0_s2_bank_conflict)
```

命中含义：对外报告本拍对应流水级发生 bank 冲突。

独立预期检查：对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。

依据：src/main/scala/xiangshan/cache/dcache/DCacheWrapper.scala:1782；build/rtl/DCacheWrapper.sv:125。

**写Cache → 直接交接 → Sbuffer与DCache存储接口同拍握手**（`X_SB_DCACHE_ACCEPT`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_dcache.reset && !MemBlock.inner_sbuffer.reset && ((MemBlock.inner_sbuffer.io_dcache_req_valid && MemBlock.inner_sbuffer.io_dcache_req_ready) && (MemBlock.inner_dcache.io_lsu_store_req_valid && MemBlock.inner_dcache.io_lsu_store_req_ready))
```

命中含义：MemBlock.scala:1777直连双方存储接口，valid与ready均同一接线，可直接证明一次边界交接。

独立预期检查：检查地址、数据、mask、ID在边界一致。

依据：src/main/scala/xiangshan/mem/MemBlock.scala:1777；build/rtl/MemBlock.sv:22986。

**缺失与释放 → D通道前递 → 缺失数据直接前递**（`DCACHEWRAPPER_20_L0`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_dcache.reset && (MemBlock.inner_dcache.io_lsu_forward_D_0_valid)
```

命中含义：对外提供 D 通道返回数据前递。

独立预期检查：对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。

依据：src/main/scala/xiangshan/cache/dcache/DCacheWrapper.scala:1782；build/rtl/DCacheWrapper.sv:223。

**缺失与释放 → 缓存行释放 → 缓存行释放通知**（`DCACHEWRAPPER_22`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_dcache.reset && (MemBlock.inner_dcache.io_lsu_release_valid)
```

命中含义：对外发布已释放缓存行地址。

独立预期检查：对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。

依据：src/main/scala/xiangshan/cache/dcache/DCacheWrapper.scala:1782；build/rtl/DCacheWrapper.sv:221。

**一致性总线 → 探测接收 → DCache对外探测通道握手**（`TOP_TL_B`）

```systemverilog
!MemBlock.reset && (MemBlock.auto_inner_dcache_client_out_b_valid && MemBlock.auto_inner_dcache_client_out_b_ready)
```

命中含义：当前IO组合，按MemBlock时钟上升沿观察更新前值，reset期间不采集。

独立预期检查：对应接口的结果、数据与事务归属由独立检查核对。

依据：src/main/scala/xiangshan/mem/MemBlock.scala:304；build/rtl/MemBlock.sv:218。

**一致性总线 → D返回背压 → DCache对外返回通道背压**（`TOP_TL_D_STALL`）

```systemverilog
!MemBlock.reset && (MemBlock.auto_inner_dcache_client_out_d_valid && !MemBlock.auto_inner_dcache_client_out_d_ready)
```

命中含义：当前IO组合，按MemBlock时钟上升沿观察更新前值，reset期间不采集。

独立预期检查：对应接口的结果、数据与事务归属由独立检查核对。

依据：src/main/scala/xiangshan/mem/MemBlock.scala:304；build/rtl/MemBlock.sv:242。

### 缓存维护

**维护操作入口 → CBO.ZERO → CBO.ZERO地址请求接收**（`STU_OP_007`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_StoreUnit_0.reset && (!MemBlock.inner_StoreUnit_0.reset && (MemBlock.inner_StoreUnit_0.io_stin_valid && MemBlock.inner_StoreUnit_0.io_stin_ready && MemBlock.inner_StoreUnit_0.io_stin_bits_uop_fuOpType == 9'd7))
```

命中含义：编码：src/main/scala/xiangshan/package.scala:574–605。

独立预期检查：对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。

依据：src/main/scala/xiangshan/mem/pipeline/StoreUnit.scala:37；build/rtl/StoreUnit.sv:66。

**维护操作入口 → CBO.FLUSH → CBO.FLUSH地址请求接收**（`STU_OP_013`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_StoreUnit_0.reset && (!MemBlock.inner_StoreUnit_0.reset && (MemBlock.inner_StoreUnit_0.io_stin_valid && MemBlock.inner_StoreUnit_0.io_stin_ready && MemBlock.inner_StoreUnit_0.io_stin_bits_uop_fuOpType == 9'd13))
```

命中含义：编码：src/main/scala/xiangshan/package.scala:574–605。

独立预期检查：对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。

依据：src/main/scala/xiangshan/mem/pipeline/StoreUnit.scala:37；build/rtl/StoreUnit.sv:66。

**维护结果 → 清零结果 → cboZeroStout接口握手**（`SQ_cboZeroStout_1`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_lsq.storeQueue.reset && (MemBlock.inner_lsq.storeQueue.io_cboZeroStout_valid && MemBlock.inner_lsq.storeQueue.io_cboZeroStout_ready)
```

命中含义：cboZeroStout接口握手

独立预期检查：对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。

依据：src/main/scala/xiangshan/mem/lsqueue/StoreQueue.scala:151；build/rtl/StoreQueue.sv:490。

**维护命令 → 清洁命令 → 缓存维护请求被接收：清洁，仅回写脏数据**（`STOREQUEUE_CMO_0`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_lsq.storeQueue.reset && (MemBlock.inner_lsq.storeQueue.io_cmoOpReq_valid && MemBlock.inner_lsq.storeQueue.io_cmoOpReq_ready && MemBlock.inner_lsq.storeQueue.io_cmoOpReq_bits_opcode == 0)
```

命中含义：CLEAN=0、FLUSH=1、INVAL=2；StoreQueue.scala:844 取 fuOpType[1:0]，对应 package.scala:590–594。

独立预期检查：对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。

依据：src/main/scala/xiangshan/mem/lsqueue/StoreQueue.scala:151；build/rtl/StoreQueue.sv:482。

**模块交接 → 维护请求 → LSQ与DCache缓存维护接口同拍握手**（`X_CMO_ACCEPT`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_dcache.reset && !MemBlock.inner_lsq.reset && ((MemBlock.inner_lsq.io_cmoOpReq_valid && MemBlock.inner_lsq.io_cmoOpReq_ready) && (MemBlock.inner_dcache.io_cmoOpReq_valid && MemBlock.inner_dcache.io_cmoOpReq_ready))
```

命中含义：MemBlock.scala:1222维护请求直连，不读CMO内部状态。

独立预期检查：维护命令、地址与返回状态由独立检查确认。

依据：src/main/scala/xiangshan/mem/MemBlock.scala:1222；build/rtl/MemBlock.sv:20208；build/rtl/MemBlock.sv:8439。

**模块交接 → 维护错误响应 → 缓存维护错误响应在LSQ和DCache接口交接**（`X_CMO_ERROR`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_dcache.reset && !MemBlock.inner_lsq.reset && ((MemBlock.inner_lsq.io_cmoOpResp_valid && MemBlock.inner_lsq.io_cmoOpResp_ready) && (MemBlock.inner_dcache.io_cmoOpResp_valid && MemBlock.inner_dcache.io_cmoOpResp_ready) && (MemBlock.inner_dcache.io_cmoOpResp_bits_denied || MemBlock.inner_dcache.io_cmoOpResp_bits_corrupt))
```

命中含义：同拍响应接口直连；错误位属于当前响应。

独立预期检查：检查LSQ异常处理及身份，错误被正确处理不作为命中门控。

依据：src/main/scala/xiangshan/mem/MemBlock.scala:1223；build/rtl/MemBlock.sv:20208。

### 非缓存访问与存储排空

**ROB许可 → MMIO load许可 → ROB输入MMIO load执行许可**（`TOP_ROB_pendingMMIOld`）

```systemverilog
!MemBlock.reset && (!MemBlock.reset && (MemBlock.io_ooo_to_mem_lsqio_pendingMMIOld))
```

命中含义：只采当前许可输入电平；许可与pendingPtr共同指示待执行事务，内部存在寄存，不能与当前Uncache请求拼成同事务。

独立预期检查：对应许可所指向的ROB事务、执行次序和非缓存请求归属由独立检查核对。

依据：src/main/scala/xiangshan/mem/MemBlock.scala:100–105,1424–1429；src/main/scala/xiangshan/mem/lsqueue/LoadQueueUncache.scala:122–126；src/main/scala/xiangshan/mem/lsqueue/StoreQueue.scala:851；build/rtl/MemBlock.sv:307–310,22612–22615。

**访问属性 → NC请求 → NC 属性接收**（`UNCACHE_03`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_uncache.reset && (MemBlock.inner_uncache.io_lsq_req_valid && MemBlock.inner_uncache.io_lsq_req_ready && MemBlock.inner_uncache.io_lsq_req_bits_nc)
```

命中含义：被接收请求属于 NC 页面。

独立预期检查：对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。

依据：src/main/scala/xiangshan/cache/dcache/Uncache.scala:191；build/rtl/Uncache.sv:77。

**访问属性 → 设备背衬属性 → 设备背衬属性请求被接收**（`UNCACHE_MEMORY_DEVICE`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_uncache.reset && (MemBlock.inner_uncache.io_lsq_req_valid && MemBlock.inner_uncache.io_lsq_req_ready && !MemBlock.inner_uncache.io_lsq_req_bits_memBackTypeMM)
```

命中含义：设备背衬属性请求被接收

独立预期检查：对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。

依据：src/main/scala/xiangshan/cache/dcache/Uncache.scala:191；build/rtl/Uncache.sv:77。

**请求与ID → 非缓存ID发布 → 请求映射 ID 发布**（`UNCACHE_08`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_uncache.reset && (MemBlock.inner_uncache.io_lsq_idResp_valid)
```

命中含义：发布 LSQ ID 到总线内部 ID 的映射；按 mid/sid/is2lq 分类。

独立预期检查：对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。

依据：src/main/scala/xiangshan/cache/dcache/Uncache.scala:191；build/rtl/Uncache.sv:87。

**结果返回 → load响应 → 返回 load**（`UNCACHE_09`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_uncache.reset && (MemBlock.inner_uncache.io_lsq_resp_valid && MemBlock.inner_uncache.io_lsq_resp_ready && MemBlock.inner_uncache.io_lsq_resp_bits_is2lq)
```

命中含义：LSQ 接收属于 load 的返回。

独立预期检查：对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。

依据：src/main/scala/xiangshan/cache/dcache/Uncache.scala:191；build/rtl/Uncache.sv:92。

**总线交易 → 总线请求 → 非缓存总线请求被接收**（`UNCACHE_BUS_SEND`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_uncache.reset && (MemBlock.inner_uncache.auto_client_out_a_valid && MemBlock.inner_uncache.auto_client_out_a_ready)
```

命中含义：非缓存总线请求被接收

独立预期检查：对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。

依据：src/main/scala/xiangshan/cache/dcache/Uncache.scala:191；build/rtl/Uncache.sv:61。

**排空 → 两路同拍均空 → 排空窗口内写缓冲和非缓存均空**（`X_DRAIN_BOTH_EMPTY`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_sbuffer.reset && !MemBlock.inner_uncache.reset && ((MemBlock.inner_sbuffer.io_flush_valid && MemBlock.inner_uncache.io_flush_valid) && (MemBlock.inner_sbuffer.io_flush_empty && MemBlock.inner_uncache.io_flush_empty))
```

命中含义：这是当前排空窗口状态，不用顶层有延迟的sbIsEmpty混配。

独立预期检查：独立检查顶层空报告的寄存延迟。

依据：src/main/scala/xiangshan/mem/MemBlock.scala:1791；build/rtl/MemBlock.sv:6802。

**排空 → 顶层空报告 → 顶层发布store通路排空报告**（`TOP_SB_EMPTY`）

```systemverilog
!MemBlock.reset && (MemBlock.io_mem_to_ooo_sbIsEmpty)
```

命中含义：该输出是RegNext(sbuffer.flush.empty && uncache.flush.empty)，包含Sbuffer所检查的SQ空条件；是寄存报告，不与当前内部empty直接拼成同拍事实。依据MemBlock.scala:1785–1786。

独立预期检查：对应接口的结果、数据与事务归属由独立检查核对。

依据：src/main/scala/xiangshan/mem/MemBlock.scala:304；build/rtl/MemBlock.sv:821。

**休眠 → 安全报告 → 顶层报告休眠安全**（`TOP_WFI_wfiSafe`）

```systemverilog
!MemBlock.reset && (MemBlock.io_wfi_wfiSafe)
```

命中含义：当前IO组合，按MemBlock时钟上升沿观察更新前值，reset期间不采集。

独立预期检查：对应接口的结果、数据与事务归属由独立检查核对。

依据：src/main/scala/xiangshan/mem/MemBlock.scala:304；build/rtl/MemBlock.sv:1353。

### 异常、重定向与调试

**有效异常 → load页故障 → 读写回口0报告读页故障**（`TOP_LD_EX_0_13`）

```systemverilog
!MemBlock.reset && (MemBlock.io_mem_to_ooo_writebackLda_0_valid && MemBlock.io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_13)
```

命中含义：当前IO组合，按MemBlock时钟上升沿观察更新前值，reset期间不采集。

独立预期检查：对应接口的结果、数据与事务归属由独立检查核对。

依据：src/main/scala/xiangshan/mem/MemBlock.scala:304；build/rtl/MemBlock.sv:833。

**有效异常 → store访问故障 → 有效结果报告store访问故障**（`STOREUNIT_EXC_7`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_StoreUnit_0.reset && (!MemBlock.inner_StoreUnit_0.reset && (MemBlock.inner_StoreUnit_0.io_stout_valid && MemBlock.inner_StoreUnit_0.io_stout_bits_uop_exceptionVec_7))
```

命中含义：异常位定义：src/main/scala/xiangshan/package.scala:825–848；类型名见文内异常表。

独立预期检查：对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。

依据：src/main/scala/xiangshan/mem/pipeline/StoreUnit.scala:37；build/rtl/StoreUnit.sv:236。

**触发器配置 → 调试动作写入 → 写入访存触发器配置：调试动作**（`TOP_TRIGGER_CFG_ACTION_1`）

```systemverilog
!MemBlock.reset && (!MemBlock.reset && (MemBlock.io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_valid && MemBlock.io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_action == 4'd1))
```

命中含义：Valid-only配置入口；只证明本拍输入动作字段，顶层CSR延迟与内部配置寄存使其不能和当前访存结果建立因果。

独立预期检查：配置写入和后续实际触发行为须由独立检查核对。

依据：src/main/scala/xiangshan/mem/MemBlock.scala:830–838；src/main/scala/xiangshan/Bundle.scala:755–762；build/rtl/MemBlock.sv:356–370,10561–10570,7211–7215。

**动作报告 → store断点编码 → 写地址写回口1携带断点动作编码0**（`TOP_ST_TRIGGER_1_0`）

```systemverilog
!MemBlock.reset && (!MemBlock.reset && (MemBlock.io_mem_to_ooo_writebackSta_1_valid && MemBlock.io_mem_to_ooo_writebackSta_1_bits_uop_trigger == 4'd0))
```

命中含义：本口由StoreUnit_1.stout直连，不包含原子结果或口0的其他store写回复用。只统计有效载荷动作编码；与当前配置写入没有同拍因果关系。Valid-only，没有ready。

独立预期检查：对应有效写回的动作、异常与事务归属由独立检查核对。

依据：src/main/scala/xiangshan/mem/pipeline/StoreUnit.scala:354–355,402；src/main/scala/xiangshan/Bundle.scala:755–762；build/rtl/MemBlock.sv:926–933；build/rtl/MemBlock.sv:16227–16241。

**环境配置 → debug模式电平 → 访存触发器debugMode输入为1**（`TOP_TRIGGER_DEBUG_MODE_1`）

```systemverilog
!MemBlock.reset && (!MemBlock.reset && (MemBlock.io_ooo_to_mem_csrCtrl_mem_trigger_debugMode == 1'b1))
```

命中含义：配置电平，不表示进入或退出调试模式事件；不与当前请求硬拼成采用该配置的同事务。

独立预期检查：调试环境下的触发器抑制及结果行为由独立检查核对。

依据：src/main/scala/xiangshan/mem/MemBlock.scala:838；src/main/scala/xiangshan/mem/pipeline/AtomicsUnit.scala:191,207–224；build/rtl/MemBlock.sv:369,10587–10588。

**重定向 → 包含目标自身 → 收到包含目标自身的flush级别重定向**（`TOP_REDIRECT_LEVEL_1`）

```systemverilog
!MemBlock.reset && (MemBlock.io_redirect_valid && MemBlock.io_redirect_bits_level == 1'b1)
```

命中含义：level=1清除目标自身及之后指令；Scala package.scala:179–185。

独立预期检查：对应接口的结果、数据与事务归属由独立检查核对。

依据：src/main/scala/xiangshan/mem/MemBlock.scala:304；build/rtl/MemBlock.sv:257。

**取消报告 → LQ取消计数 → 顶层报告LQ取消计数非零**（`TOP_CANCEL_lq`）

```systemverilog
!MemBlock.reset && (MemBlock.io_mem_to_ooo_lqCancelCnt != 0)
```

命中含义：计数报告事件；不能与当前redirect直接认作同次取消。

独立预期检查：对应接口的结果、数据与事务归属由独立检查核对。

依据：src/main/scala/xiangshan/mem/MemBlock.scala:304；build/rtl/MemBlock.sv:807。

### 向量访存

**向量模式 → 无序索引读 → 接收无序索引向量读**（`VLSP-03`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_vlSplit_0.reset && (!MemBlock.inner_vlSplit_0.reset && (MemBlock.inner_vlSplit_0.io_in_valid && MemBlock.inner_vlSplit_0.io_in_ready && MemBlock.inner_vlSplit_0.io_in_bits_uop_fuOpType == 9'h0a0))
```

命中含义：用索引向量决定每个元素地址，允许流水线并行处理。

独立预期检查：检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。

依据：src/main/scala/xiangshan/mem/vector/VSplit.scala:589；build/rtl/VLSplitImp.sv:58。

**向量模式 → 固定步长写 → 接收固定步长向量写**（`VSSP-02`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_vsSplit_0.reset && (!MemBlock.inner_vsSplit_0.reset && (MemBlock.inner_vsSplit_0.io_in_valid && MemBlock.inner_vsSplit_0.io_in_ready && MemBlock.inner_vsSplit_0.io_in_bits_uop_fuOpType == 9'h140))
```

命中含义：按 io_in_bits_src_1 的零、正、负步长分类。

独立预期检查：检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。

依据：src/main/scala/xiangshan/mem/vector/VSplit.scala:612；build/rtl/VSSplitImp.sv:58。

**元素控制 → 带部分掩码 → 接收带元素掩码的读**（`VLSP-08`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_vlSplit_0.reset && (!MemBlock.inner_vlSplit_0.reset && (MemBlock.inner_vlSplit_0.io_in_valid && MemBlock.inner_vlSplit_0.io_in_ready && !MemBlock.inner_vlSplit_0.io_in_bits_uop_vpu_vm && MemBlock.inner_vlSplit_0.io_in_bits_src_3 != 0 && MemBlock.inner_vlSplit_0.io_in_bits_src_3 != 128'hffffffffffffffffffffffffffffffff))
```

命中含义：输入同时含打开和关闭的元素。条件不保证当前微操作对应的局部片段非空。

独立预期检查：检查地址、元素位置、mask 和合并项归属符合输入；取消与顺序由独立检查负责。

依据：src/main/scala/xiangshan/mem/vector/VSplit.scala:589；build/rtl/VLSplitImp.sv:58。

**元素控制 → 零VL → 接收零 VL 存储**（`VSSP-24`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_vsSplit_0.reset && (!MemBlock.inner_vsSplit_0.reset && (MemBlock.inner_vsSplit_0.io_in_valid && MemBlock.inner_vsSplit_0.io_in_ready && MemBlock.inner_vsSplit_0.io_in_bits_src_4[7:0] == 0))
```

命中含义：普通向量操作与整寄存器操作需按 fuOpType 分开分类。

独立预期检查：检查地址、数据、mask 与 SQ 索引对应；重放不重复完成，取消关系正确。

依据：src/main/scala/xiangshan/mem/vector/VSplit.scala:612；build/rtl/VSSplitImp.sv:58。

**拆分与合并申请 → 读合并项交接 → 向量读拆分与合并申请同拍交接**（`X_VLSplitImp_MERGE`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_vlMergeBuffer.reset && !MemBlock.inner_vlSplit_0.reset && ((MemBlock.inner_vlSplit_0.io_toMergeBuffer_req_valid && MemBlock.inner_vlSplit_0.io_toMergeBuffer_req_ready) && (MemBlock.inner_vlMergeBuffer.io_fromSplit_0_req_valid && MemBlock.inner_vlMergeBuffer.io_fromSplit_0_req_ready))
```

命中含义：从真实直接接线采集，0通道；同类型其他通道由模块清单独立覆盖。 本条件只证明直接相连的请求接口同时交接；合并器仍会按redirect取消判定筛除请求，不声称一定新分配条目。

独立预期检查：检查flowNum、mask与合并项响应归属。

依据：src/main/scala/xiangshan/mem/MemBlock.scala:1636；build/rtl/MemBlock.sv:16498；src/main/scala/xiangshan/mem/vector/VMergeBuffer.scala:141–145。

**拆分与合并申请 → 写lane1合并项交接 → 向量写拆分与合并申请同拍交接（拆分口1）**（`X_VSSplitImp_MERGE_L1`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_vsMergeBuffer_1.reset && !MemBlock.inner_vsSplit_1.reset && ((MemBlock.inner_vsSplit_1.io_toMergeBuffer_req_valid && MemBlock.inner_vsSplit_1.io_toMergeBuffer_req_ready) && (MemBlock.inner_vsMergeBuffer_1.io_fromSplit_0_req_valid && MemBlock.inner_vsMergeBuffer_1.io_fromSplit_0_req_ready))
```

命中含义：真实拆分口1合并申请及对应合并端口直连；load对应merge.fromSplit_1，store对应另一个merge实例的fromSplit_0。 本条件只证明直接相连的请求接口同时交接；合并器仍会按redirect取消判定筛除请求，不声称一定新分配条目。

独立预期检查：检查flowNum、mask与合并项响应归属。

依据：src/main/scala/xiangshan/mem/MemBlock.scala:1615；build/rtl/MemBlock.sv:17136；src/main/scala/xiangshan/mem/vector/VMergeBuffer.scala:141–145。

**公共路径交接 → LoadUnit向量重放入口 → 接收队列重放：向量访问**（`CLASS_LoadUnit_io_replay_isvec_1`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_LoadUnit_0.reset && (!MemBlock.inner_LoadUnit_0.reset && (MemBlock.inner_LoadUnit_0.io_replay_valid && MemBlock.inner_LoadUnit_0.io_replay_ready && MemBlock.inner_LoadUnit_0.io_replay_bits_isvec == 1))
```

命中含义：本地IO属性分类；向量/预取的完整功能树在独立专题，公共通路只记录实际端口。

独立预期检查：对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。

依据：src/main/scala/xiangshan/mem/pipeline/LoadUnit.scala:112；build/rtl/LoadUnit.sv:714。

**公共路径交接 → 向量跨界store → 接收跨界入口0请求：向量访问**（`CLASS_StoreMisalignBuffer_io_enq_0_req_isvec_1`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_storeMisalignBuffer.reset && (!MemBlock.inner_storeMisalignBuffer.reset && (MemBlock.inner_storeMisalignBuffer.io_enq_0_req_valid && MemBlock.inner_storeMisalignBuffer.io_enq_0_req_ready && MemBlock.inner_storeMisalignBuffer.io_enq_0_req_bits_isvec == 1))
```

命中含义：本地IO属性分类；向量/预取的完整功能树在独立专题，公共通路只记录实际端口。

独立预期检查：对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。

依据：src/main/scala/xiangshan/mem/lsqueue/StoreMisalignBuffer.scala:41；build/rtl/StoreMisalignBuffer.sv:65。

**公共路径交接 → 16字节翻译请求 → 通道 0 输入 16 字节向量访问大小编码 4**（`TLB-L0-SIZE4`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_dtlb_ld_tlb_ld.reset && (!MemBlock.inner_dtlb_ld_tlb_ld.reset && (MemBlock.inner_dtlb_ld_tlb_ld.io_requestor_0_req_valid && MemBlock.inner_dtlb_ld_tlb_ld.io_requestor_0_req_bits_size == 3'd4))
```

命中含义：LoadUnit.scala:396 对向量访问使用 alignedType；连续地址向量片段 alignedType=4，是实际可达 16 字节大小。

独立预期检查：协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。

依据：src/main/scala/xiangshan/cache/mmu/TLB.scala:48-100,431-459,555-603,804; src/main/scala/xiangshan/cache/mmu/MMUBundle.scala:416-433; src/main/scala/xiangshan/cache/mmu/MMUConst.scala:141-158; build/rtl/TLBNonBlock.sv:58。

**队列完成 → LQ向量清理反馈 → 向量反馈口0要求清理相关队列项**（`LQ_VEC_FB_0_F1`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_lsq.loadQueue.reset && (MemBlock.inner_lsq.loadQueue.io_vecFeedback_0_valid && MemBlock.inner_lsq.loadQueue.io_vecFeedback_0_bits_feedback_0 == 1'b1)
```

命中含义：feedback[0]=FLUSH，表示清理/异常反馈；不能称为Cache命中或把它等同提交标志。VecBundle.scala:171–180、229。

独立预期检查：对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。

依据：src/main/scala/xiangshan/mem/lsqueue/LoadQueue.scala:154；build/rtl/LoadQueue.sv:65。

**队列完成 → SQ向量提交反馈 → 向量反馈口0报告微操作提交**（`SQ_VEC_FB_0_COMMIT1`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_lsq.storeQueue.reset && (MemBlock.inner_lsq.storeQueue.io_vecFeedback_0_valid && MemBlock.inner_lsq.storeQueue.io_vecFeedback_0_bits_feedback_1 == 1'b1)
```

命中含义：feedback[1]=COMMIT，表示merge buffer提交一个微操作；与FLUSH bit0分别分类，不新增全交叉。LoadQueue实际无bit1端口，不向LoadQueue补造。

独立预期检查：对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。

依据：src/main/scala/xiangshan/mem/vector/VecBundle.scala:171–180；src/main/scala/xiangshan/mem/lsqueue/StoreQueue.scala:1473–1484；build/rtl/StoreQueue.sv:293–310。

**合并与重放 → 写片段部分重放 → 部分重放反馈**（`VSM-09`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_vsMergeBuffer_0.reset && (!MemBlock.inner_vsMergeBuffer_0.reset && (MemBlock.inner_vsMergeBuffer_0.io_feedback_0_valid && !MemBlock.inner_vsMergeBuffer_0.io_feedback_0_bits_hit && MemBlock.inner_vsMergeBuffer_0.io_feedback_0_bits_isVecPartReplay && MemBlock.inner_vsMergeBuffer_0.io_feedback_0_bits_vecReplayMask != 0))
```

命中含义：仅重试未完成片段，vecReplayMbIdx 指向继续保留的合并工作项。

独立预期检查：检查片段完成归并、异常归属和部分重放掩码正确，不重复完成。

依据：src/main/scala/xiangshan/mem/vector/VMergeBuffer.scala:64,499；build/rtl/VSMergeBufferImp.sv:58。

**合并与写回 → 保留尾部策略 → 向量读结果要求尾部保留策略（通道 0）**（`VLM-24-L0`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_vlMergeBuffer.reset && (!MemBlock.inner_vlMergeBuffer.reset && (MemBlock.inner_vlMergeBuffer.io_uopWriteback_0_valid && MemBlock.inner_vlMergeBuffer.io_uopWriteback_0_ready && !MemBlock.inner_vlMergeBuffer.io_uopWriteback_0_bits_uop_vpu_vta))
```

命中含义：vta=0 表示尾部保留，vta=1 可无关；策略正确性由数据检查验证。

独立预期检查：检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。

依据：src/main/scala/xiangshan/mem/vector/VMergeBuffer.scala:64,422；build/rtl/VLMergeBufferImp.sv:58。

**分段访存 → 分段读缓存 → 分段读请求被缓存接收**（`VSEG-14`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_vSegmentUnit.reset && (!MemBlock.inner_vSegmentUnit.reset && (MemBlock.inner_vSegmentUnit.io_rdcache_req_valid && MemBlock.inner_vSegmentUnit.io_rdcache_req_ready))
```

命中含义：按 io_rdcache_is128Req=0/1 分类跨 16 字节拆分形式。

独立预期检查：检查字段地址、翻译、数据、mask、异常与恢复位置正确，顺序约束满足。

依据：src/main/scala/xiangshan/mem/vector/VSegmentUnit.scala:71；build/rtl/VSegmentUnit.sv:58。

**首故障长度 → 两反馈同ROB不同长度 → 两份反馈的长度不同**（`VFOF-11`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_vfofBuffer.reset && (!MemBlock.inner_vfofBuffer.reset && (MemBlock.inner_vfofBuffer.io_mergeUopWriteback_0_valid && MemBlock.inner_vfofBuffer.io_mergeUopWriteback_1_valid && MemBlock.inner_vfofBuffer.io_mergeUopWriteback_0_bits_robidx_flag == MemBlock.inner_vfofBuffer.io_mergeUopWriteback_1_bits_robidx_flag && MemBlock.inner_vfofBuffer.io_mergeUopWriteback_0_bits_robidx_value == MemBlock.inner_vfofBuffer.io_mergeUopWriteback_1_bits_robidx_value && MemBlock.inner_vfofBuffer.io_mergeUopWriteback_0_bits_vl != MemBlock.inner_vfofBuffer.io_mergeUopWriteback_1_bits_vl))
```

命中含义：明确比较同一 ROB 指令的两份长度信息，覆盖选择较短有效长度的输入竞争。

独立预期检查：检查只使用当前 FOF 指令的反馈，最终 data 与 VL 正确且取消后无旧结果。

依据：src/main/scala/xiangshan/mem/vector/VfofBuffer.scala:38；build/rtl/VfofBuffer.sv:58。

**异常调试 → 向量元素调试动作 → 收到带触发器动作的元素结果：进入调试模式**（`VLM-11-L0-A1`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_vlMergeBuffer.reset && (!MemBlock.inner_vlMergeBuffer.reset && (MemBlock.inner_vlMergeBuffer.io_fromPipeline_0_valid && MemBlock.inner_vlMergeBuffer.io_fromPipeline_0_bits_trigger == 4'd1))
```

命中含义：TriggerAction 0=断点异常、1=调试模式、15=无动作；trace 2/3/4 在当前生成路径无来源，不进正向分母。

独立预期检查：检查有效字节拼接、旧数据保留、最早异常与 VL 汇总正确，完成归属一致。

依据：src/main/scala/xiangshan/Bundle.scala:755-766；build/rtl/VLMergeBufferImp.sv:58。

### 预取

**软件预取 → 读预取入口 → 标量入口0接收软件读预取**（`TOP_SWPF_0_9`）

```systemverilog
!MemBlock.reset && (MemBlock.io_ooo_to_mem_issueLda_0_valid && MemBlock.io_ooo_to_mem_issueLda_0_ready && MemBlock.io_ooo_to_mem_issueLda_0_bits_uop_fuOpType == 9'd9)
```

命中含义：软件预取编码依据src/main/scala/xiangshan/package.scala:561-563。

独立预期检查：对应接口的结果、数据与事务归属由独立检查核对。

依据：src/main/scala/xiangshan/mem/MemBlock.scala:304；build/rtl/MemBlock.sv:655。

**训练与使能 → SMS模式输入 → 训练时 AGT=1、PHT=1（通道 0）**（`SMS-MODE-L0-A1P1`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_prefetcherOpt.reset && (!MemBlock.inner_prefetcherOpt.reset && (MemBlock.inner_prefetcherOpt.io_enable && MemBlock.inner_prefetcherOpt.io_ld_in_0_valid && MemBlock.inner_prefetcherOpt.io_agt_en == 1 && MemBlock.inner_prefetcherOpt.io_pht_en == 1))
```

命中含义：AGT 是活动区域生成表，PHT 是访问图案历史表；仅控制输入分类，不用内部命中作特性。

独立预期检查：检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。

依据：src/main/scala/xiangshan/mem/prefetch/SMSPrefetcher.scala:1219；build/rtl/SMSPrefetcher.sv:58。

**训练与使能 → 步长训练开启 → 步长训练输入（通道 0），使能=1**（`L1PF-STRIDE-L0-EN1`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_l1PrefetcherOpt.reset && (!MemBlock.inner_l1PrefetcherOpt.reset && (MemBlock.inner_l1PrefetcherOpt.stride_train_0_valid && MemBlock.inner_l1PrefetcherOpt.io_enable == 1))
```

命中含义：PC 与地址只能在该通道 valid 下解释。

独立预期检查：检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。

依据：src/main/scala/xiangshan/mem/prefetch/L1PrefetchComponent.scala:846；build/rtl/L1Prefetcher.sv:58。

**公共路径交接 → LoadUnit硬件预取输入 → 硬件预取输入出现**（`LDU-16_03_0_0_0`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_LoadUnit_0.reset && (!MemBlock.inner_LoadUnit_0.reset && (MemBlock.inner_LoadUnit_0.io_prefetch_req_valid))
```

命中含义：四个独立接口事件；`io_prefetch_req_valid` 仅代表输入出现，没有 ready 不能称为接收。

独立预期检查：检查预取内容和路由。

依据：src/main/scala/xiangshan/mem/pipeline/LoadUnit.scala:112；build/rtl/LoadUnit.sv:687。

**公共路径交接 → 专用TLB lane3请求 → load 变体通道 3 出现翻译请求**（`TLB-L3-REQ`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_dtlb_ld_tlb_ld.reset && (!MemBlock.inner_dtlb_ld_tlb_ld.reset && (MemBlock.inner_dtlb_ld_tlb_ld.io_requestor_3_req_valid))
```

命中含义：load 变体 lane 3 来自 L1Prefetcher，不是外部 l2_tlb_req。此生成类型没有 req_ready，valid 只表示边界请求出现。

独立预期检查：协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。

依据：src/main/scala/xiangshan/cache/mmu/TLB.scala:48-100,431-459,555-603,804; src/main/scala/xiangshan/cache/mmu/MMUBundle.scala:416-433; src/main/scala/xiangshan/cache/mmu/MMUConst.scala:141-158; build/rtl/TLBNonBlock.sv:58。

**翻译过滤 → IO属性响应 → 收到非 miss PBMT=2**（`SMS-PBMT-2`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_prefetcherOpt.reset && (!MemBlock.inner_prefetcherOpt.reset && (MemBlock.inner_prefetcherOpt.io_tlb_req_resp_valid && !MemBlock.inner_prefetcherOpt.io_tlb_req_resp_bits_miss && MemBlock.inner_prefetcherOpt.io_tlb_req_resp_bits_pbmt_0 == 2))
```

命中含义：0 默认 PMA、1 非缓存主存、2 IO，3 保留排除。

独立预期检查：检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。

依据：src/main/scala/xiangshan/cache/mmu/MMUBundle.scala:435-445；build/rtl/SMSPrefetcher.sv:58。

**各级发布 → L1真实接收 → L1 请求被接收**（`L1PF-L1-RDY1`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_l1PrefetcherOpt.reset && (!MemBlock.inner_l1PrefetcherOpt.reset && (MemBlock.inner_l1PrefetcherOpt.io_l1_req_valid && MemBlock.inner_l1PrefetcherOpt.io_l1_req_ready == 1))
```

命中含义：背压与接收分别统计。

独立预期检查：检查来源、地址、置信度与各级发布符合策略；禁用与背压协议正确。

依据：src/main/scala/xiangshan/mem/prefetch/L1PrefetchComponent.scala:846；build/rtl/L1Prefetcher.sv:58。

**各级发布 → L2地址发布 → 发布 L2 预取地址**（`SMS-L2`）

```systemverilog
!MemBlock.reset && !MemBlock.inner_prefetcherOpt.reset && (!MemBlock.inner_prefetcherOpt.reset && (MemBlock.inner_prefetcherOpt.io_l2_req_valid))
```

命中含义：Valid-only 输出；不称下游已接收。

独立预期检查：检查发布地址合法、权限与属性过滤正确；禁用策略由独立检查验证。

依据：src/main/scala/xiangshan/mem/prefetch/SMSPrefetcher.scala:1219；build/rtl/SMSPrefetcher.sv:58。

**各级发布 → L3地址发布 → 发布L3预取地址**（`TOP_L3PF`）

```systemverilog
!MemBlock.reset && (MemBlock.auto_inner_l3_pf_sender_out_addr_valid)
```

命中含义：当前IO组合，按MemBlock时钟上升沿观察更新前值，reset期间不采集。

独立预期检查：对应接口的结果、数据与事务归属由独立检查核对。

依据：src/main/scala/xiangshan/mem/MemBlock.scala:304；build/rtl/MemBlock.sv:199。

**取指提示 → 软件取指提示 → 读通路0发出取指预取提示**（`TOP_IFETCHPF_0`）

```systemverilog
!MemBlock.reset && (MemBlock.io_ifetchPrefetch_0_valid)
```

命中含义：当前IO组合，按MemBlock时钟上升沿观察更新前值，reset期间不采集。

独立预期检查：对应接口的结果、数据与事务归属由独立检查核对。

依据：src/main/scala/xiangshan/mem/MemBlock.scala:304；build/rtl/MemBlock.sv:1118。

## 跨模块串联怎样保持正确含义

- 标量读入口、TLB请求、Cache响应和最终写回解释同一条功能通路，但它们可能属于不同周期、不同事务。因此分别命中，事务关联与结果正确性由独立检查，不写成所有valid同拍相与。
- LSQ replay与对应LoadUnit replay、Sbuffer与DCache store、LSQ与DCache CMO、向量split与merge申请存在真实直连，可直接以双方握手组合说明一次边界交接，见本文件对应X_叶子。一个接口的错误响应只在该响应valid门控下分类。
- Sbuffer入口0可能由LSQ和分段向量共享。“LSQ请求与共享Sbuffer入口同拍背压”仅说明两侧背压；不能声称共享输入payload一定属于LSQ。
- 原子排空、后端排空和分段向量排空由各自请求事件说明。原子empty是输入汇总；如果模块清单因条件冗余重拆为本地IO条件，则沿用重拆结果，不恢复已排除的代理交叉。
- L1Prefetcher到LoadUnit经过流水，两个valid同拍不证明同一预取传递。仅统计各自独立请求/接收条件，旧`X_L1PF_LOAD_REQUEST`为excluded，不纳入正向覆盖。

## 共享模块中向量与预取的归属

|共享接口组|归属及可识别依据|不能推断的内容|
|---|---|---|
|LoadUnit/StoreUnit的vecldin、vecldout、vecstin、vecstout|向量访存专用端口；isvec=1的LSQ报告/重放也归向量。|裸普通ldin或Cache请求不额外排除所有预取/共享来源。|
|跨界缓冲的isvec=1入口、split子请求和vecWriteBack|向量专题；共享非最终/最终、子响应属性仍属于跨界公共处理阶段。|本拍子响应没有向量标记时不以过去入口强行分类。|
|LQ/SQ的vecFeedback及提交/清理位|向量专题，标记完成、提交或清理意图。|一次反馈不证明全部向量元素及内存写已经完成。|
|TLB SIZE4及load变体lane3|SIZE4是已核验向量16字节访问；lane3实际由L1Prefetcher连接，归预取。|不把其他共享TLB lane都当普通标量，也不复制裁剪端口到变体。|
|LoadUnit预取训练、硬件预取输入、软件预取编码|预取专题；SMS/L1各自使能、训练、翻译和发布条件全部保留。|训练不证明预测历史；禁用时训练出现不等于违规发布。|
|Sbuffer/StoreQueue/LSQ的vecValid|公共写片段行为：允许或抑制实际字节写入。|vecValid不是向量身份，不能据它把标量store搬到向量分支。|
|PMPChecker共享实例与TLB/PTW共享配置|地址翻译/保护公共特性，同时支撑向量和预取的功能解释。|无事务归属位的公共配置不能用一个同拍请求证明已服务某特定来源。|

## 完整性与静态审查

`top_down_mapping.json`给每条active源记录保留唯一主归属，features还允许对同一真实条件作功能引用；典型叶子并不代替完整清单。所有源ID来自本目录五个正式catalog，未从名字猜造ID；excluded目标不计分母。源码条件是否已实现为覆盖模型、仿真是否命中、结果是否正确均不在本静态分析结论内。

|源清单|active条目数|
|---|---|
|`scalar_catalog.json`|869|
|`translation_catalog.json`|835|
|`special_catalog.json`|522|
|`top_catalog.json`|150|
|`cross_catalog.json`|16|

合计2392条active均有职责归属；典型叶子103条，最大深度4，12个一级特性均有可直接采集的示例。已完成独立静态复查，结论与动态验证边界见review_top_down.md。

## 独立复查后的归属修正

明确读/写预取Cache命令归预取；不凭toVecSplit接口名把共享缓冲非空及redirect并发归向量。NC/MMIO报告、转发/快速重试/回滚和取消数量按实际功能分别归入非缓存、依赖重放或异常分支。裸store/CBO共同入口保留共享入口语义，不单独算缓存维护。全部当前IO条件保持源catalog表达式，只展开真实路径并补顶层/局部复位门控；典型示例与唯一主归属允许交叉引用，计数仅按primary_ownership一次计算。详见review_top_down.md。

PTW input6来自SMS，5个明确input6条件主归预取；input7及组6返回还服务外部l2_tlb_req，不能按prefetch组名判为预取，仍属共享翻译。证据为MemBlock.sv:23897–23946及PTWNewFilter父层接线。
