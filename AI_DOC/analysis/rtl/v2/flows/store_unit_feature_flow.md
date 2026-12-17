# V2 StoreUnit 功能与端到端 Flow

## 版本元数据

| 项目 | 内容 |
|---|---|
| RTL 版本 | V2 |
| 分支 | `mem_ut_uvm_v2` |
| 核验 commit | `e5fa191370e29cb9f86c4867018a776d1541a20c` |
| 权威源码 | `src/main/scala/xiangshan/mem/pipeline/StoreUnit.scala`、`MemBlock.scala`、`StoreQueue.scala`、`StoreMisalignBuffer.scala`、DCache `storepipe/StorePipe.scala` |
| RTL 对照 | 当前 `build/rtl/StoreUnit.sv`；生成 commit 未经本轮证明，不与 HEAD 自动视为等价 |
| 最后核验日期 | 2026-10-22 |

## Flow 范围与基本结论

`class StoreUnit` 是地址执行流水线，完成地址、mask、DTLB、trigger、PMP/PMA/PBMT、异常、依赖检查 sideband、反馈和结果出口。真正的数据写入由 SQ/STD 数据路径和 SBuffer 承担。

- 普通标量地址入口：`MemBlock.issueSta -> StoreUnit.stin`。
- 向量 flow 入口：`VSSplit -> StoreUnit.vecstin`。
- MAB child 入口：`StoreMisalignBuffer.splitStoreReq -> StoreUnit_0.misalign_stin`。
- 可配置入口：`SBuffer.store_prefetch -> StoreUnit.prefetch_req`。
- S1 出口：`lsq -> StoreQueue.storeAddrIn`，以及即时 `stld_nuke_query`。
- S2 出口：`lsq_replenish -> StoreQueue.storeAddrInRe`、STA 慢反馈、MAB child response。
- 最终普通出口：标量 `stout` 或向量 `vecstout`；后者先到 VSMergeBuffer。

MAB、StoreQueue、DTLB、PMP checker、StorePipe 和 SBuffer 都是外部模块。StoreUnit 的 S0/S1/S2/S3 主要是一个类中的组合逻辑和寄存器；显式子模块实例为 `MemTrigger`。不能把功能分段误当作模块层级。

## 主流程图

```mermaid
flowchart TD
    A[四入口选择：MAB > vector > scalar > prefetch] --> B[S0 地址 / mask / 对齐 / replay资格]
    B --> C[DTLB请求；可选 M_PFW tag/meta探测]
    C --> D[S1 翻译结果、trigger、SQ地址与nuke]
    D --> E{请求类型与结果}
    E -->|普通标量 TLB miss| F[S1 kill；C2 slow feedback要求重发]
    E -->|可接收跨16B parent| G[MAB保存parent；拆分child重入STA0]
    E -->|继续流水| H[S2 PMP/PMA、实际uncache、异常、replenish]
    G --> I[child S2 response：need_rep或属性/异常]
    I --> J[MAB retry / parent WB / cross-page block]
    H --> K{最终结果归属}
    K -->|正常scalar/vector或普通异常| L[S3 + R额外寄存级；stout / vecstout]
    K -->|普通MMIO/CBO| M[SQ特殊状态机；不是普通S3完成]
    K -->|MAB child| I
    L --> N[SQ commit/drain；DataBuffer -> SBuffer -> DCache MainPipe]
```

图中的地址执行、异常报告、提交授权和实际内存写入是不同完成点。

## 主流程文字伪代码

```text
1. S0 选择 MAB、vector、scalar、prefetch；标量地址为 src(0)+sext(imm[11:0])。
2. 计算自然对齐、跨16B、同16B未对齐、访问大小、mask和commit-boundary replay条件。
3. tlb.req.valid=s0_valid；普通store推进不等待DCache ready。M_PFW不携带最终store数据写入。
4. s0_fire后锁存S1。S1使用DTLB结果形成paddr/PBMT/fault，调用MemTrigger。
5. S1向SQ送地址包，向load发即时nuke query；同一地址包也经LSQWrapper进入LQ RAW检查。
6. 普通标量TLB miss在S1 kill，但慢反馈另行延迟一拍发出；vector和MAB child使用各自返回路径。
7. S1尝试MAB admission；该admission没有直接排除TLB miss、NC/MMIO或trigger。
8. S2结合PMP/PMA与翻译结果确定实际属性、AF/SAM与hasException；必要时撤销前拍MAB入队。
9. S2向SQ补充属性，向STA IQ发slow feedback，或向MAB发child need_rep/结果。
10. 符合S3 admission的请求进入S3，再经过R个额外寄存级，输出scalar stout或vector vecstout。
11. MMIO/CBO与MAB parent的最终写回由MemBlock的特殊仲裁接入。正常cacheable数据仍须经SQ/SBuffer。
```

## S0：输入、地址、mask 与握手

源码：`StoreUnit.scala:90-284`。

优先级是 `MAB > vector > scalar > prefetch`。MAB child 在 S0 以普通非预取流进入，`s0_out.isvec` 不直接等同于它保存的 parent vector 类型；后面另外传播 `s1_frm_mab_vec`，避免把 child 当普通 vector 重复产生效果。

```scala
val s0_use_flow_ma  = s0_ma_st_valid
val s0_use_flow_vec = s0_vec_valid && !s0_ma_st_valid
val s0_use_flow_rs  = s0_iss_valid && !s0_vec_valid && !s0_ma_st_valid
val s0_fire = s0_valid && !s0_kill && s1_ready
```

以下 sideband 不能统称为 `s0_fire`：

- `tlb.req.valid := s0_valid`。
- `st_mask_out.valid := s0_use_flow_rs || s0_use_flow_vec`。
- scalar/vector/MAB ready 受所选输入与 `s1_ready` 限制；prefetch 另要求 DCache ready。

对齐分类：

| 类型 | S0 行为 | 后续 |
|---|---|---|
| 自然对齐 | 普通 mask | 普通 SQ 地址路径 |
| 未对齐但不跨16B | `misalignWith16Byte=1`，`is128bit=1` | SQ shift，不做 MAB 双 child |
| 未对齐且跨16B | base mask，检查 commit 边界 | parent replay 或 MAB |
| 跨4KB | 同属跨16B | MAB 等ROB队头，再翻译两个 child并保留高页PAddr |

例如 `SD@0x100D`：parent base mask `0xFF`，SQ 执行 `0xFF<<13=0x001FE000`，低/高 lane mask 为 `0xE000/0x001F`，覆盖 3+5 字节。MAB 的翻译拆分与 SQ 的实际数据拆分分别发生。

### S0 mask的来源选择、helper与消费边界（2026-10-22补充）

本节核验同一V2 commit `e5fa191370e29cb9f86c4867018a776d1541a20c`，不改变实现。

`StoreUnit.scala:200-213`是来源选择树：MAB child沿用子mask；标量内部再选CBO全窗口图样或普通标量helper；vector沿用split mask；剩余分支给全1。有效S0候选在前三种均未选中时为硬件prefetch；全空闲时只是无效payload默认值。

默认`VLEN=128`，`Fill(VLEN/8,1.U(1.W))`复制16个1bit，得`0xffff`。它表示16B窗口，不是64B line的64位byte-enable。`genVWmask128(addr,sizeEncode)`先用LookupTree选择`1/3/f/ff/ffff/ffff`，对应`000/001/010/011/100/111`，再左移`addr(3,0)`。LookupTree在utility实现为对每个key作等值比较后Mux1H选择；List/配对在生成时组织，不是运行时循环。`.asUInt`不截位，动态移位可增宽，最后接LsPipelineBundle.mask才受16位字段约束。

CBO为何不能无条件走普通helper：clean/flush/inval/zero在本版本低3位为`100/101/110/111`，其中101/110不在helper长度表中，且块操作范围不能按普通起始byte偏移缩小。外层CBO分支给完整窗口图样，同时`wlineflag`与S1 CacheLine nuke、SQ CAM lineflag表达块级语义。`SQAddrModule`的匹配为`linehit && (hit128bit || lineflag)`；真正走SBuffer的有效zero用wline覆盖各word/byte；clean/flush/inval走独立CMO流程。因此不能只凭0xffff宣称写整条line。

硬件prefetch的全1只能确证为共享包默认图样，源码未写明“必须使用全1”的唯一设计理由。`st_mask_out.valid`只允许scalar/vector，`io.lsq.valid`、nuke和S3接纳明确排除HWPrefetch；早期DCacheStoreRequestIO只有cmd/vaddr/instrtype，没有mask/data。因此该全1不经上述关键出口授权真实字节写，也不能推出改成任意值都已证明等价。

跨16B parent在255行改存genBasemask，当前helper只用size不使用addr。SD@0x100d先存0xff，SQ在32位暂存中移13位为0x001fe000，再分低0xe000、高0x001f，保留3+5B。mask移13bit，data移13×8=104bit；两者单位不同。SQ data由STD/向量路径独立输入，普通标量经genVWdata按大小复制数据，不能拿S0的共享data字段代替真实写入链。

相关源码：`StoreUnit.scala:91-126,159-160,200-213,255,277-279,329-337,414,602`；`VecCommon.scala:721-745`；`MemCommon.scala:57-76`；`utility/LookupTree.scala:23-32`；`StoreQueue.scala:598-647,1239-1259`；`StoreQueueData.scala:74-82`；`Sbuffer.scala:147-156`；`StorePipe.scala:26-30`。

## S1：翻译、Trigger、SQ与依赖检查

源码：`StoreUnit.scala:290-438`。

- `s1_tlb_hit = !resp.miss && resp.valid && s1_valid`。
- `s1_kill = needFlush || (s1_tlb_miss && !s1_isvec && !s1_frm_mabuf)`。
- 普通 scalar miss 被kill；MAB child保留到S2返回`need_rep`。
- `io.lsq`发送S1地址/异常，`miss`字段此时表示TLB miss。
- `stld_nuke_query`发给执行中的load路径；SQ地址包经LSQWrapper另送LQ RAW查表。
- nuke匹配粒度为CBO CacheLine、128-bit QuadWord或Normal。
- `issue`广播给后端store-set/LFST与依赖唤醒；不是最终WB。

`MemTrigger`用虚拟地址、byte mask、vector stride和CBO line类型匹配。`TriggerAction.None=15`、`BreakpointExp=0`、`DebugMode=1`。不能使用`trigger!=0`判断有无触发。

MAB admission：

```scala
val s1_toMisalignBufferValid = s1_valid && !s1_in.isHWPrefetch &&
  !s1_frm_mabuf && !s1_isCbo && s1_in.isMisalign &&
  !s1_in.misalignWith16Byte && GatedValidRegNext(io.csrCtrl.hd_misalign_st_enable)
io.misalign_enq.req.valid := s1_toMisalignBufferValid && !s1_misalignNeedReplay
```

此条件不直接排除TLB miss、NC/MMIO或trigger。`s1_mis_align`是更严格的实际处理资格；S2通过`revoke`撤销异常或延迟TLB miss。两组条件不可合并。

## S2：实际属性、异常与三类返回

源码：`StoreUnit.scala:443-554`。

PMP/PMA只在物理地址有效时可信。源码的`actually_*`要求`s2_tlb_hit && !s2_un_access_exception`，再判断PMA或PBMT。

| 场景 | 行为 |
|---|---|
| PMP `st` | 形成store access fault；`st=1`不是许可 |
| 非zero CBO且PMP `ld` | 读权限拒绝，但报告store exception |
| 对齐scalar MMIO | ordinary scalar出口被kill；SQ pending/Uncache特殊流程 |
| 对齐scalar NC | 可正常STA写回；commit后SQ NC FSM |
| vector实际NC/MMIO | `storeAccessFault`；没有正常vector Uncache写 |
| scalar NC非对齐/MAB回流 | SAM，受其他异常优先条件限制 |
| 实际MMIO非对齐/MAB回流 | SAF条件 |
| redirect | 流水项取消，与IQ replay分开 |

`io.dcache.s1_kill/s2_kill`取消Cache intent；StoreUnit自身的`s1_kill/s2_kill`控制流水，条件不同。

S2 replenish没有独立valid。SQ以`RegNext(storeAddrIn.fire && !miss) && storeAddrInRe.updateAddrValid`关联前拍请求，然后保存pending、mmio、hasException等字段。

三类恢复对象：

1. 原始STA IQ replay：`feedbackSlow.hit=delayed(!s1_tlb_miss) && !s2_misalignNeedReplay`。
2. MAB child retry：`misalign_stout.need_rep`只来自child TLB miss，MAB重送同child。
3. SBuffer line retry：晚期DCache MainPipe资源/权限失败，重送line，不返回STA IQ。

TLB hit后MAB ready不足或commit资格不足仍可重发。没有固定第三次成功协议。

## S3与时序

源码：`StoreUnit.scala:592-697`，`Parameters.scala:786-791`。

`s3_valid`要求非MMIO/CBO或异常允许、非预取、misalign允许、非MAB child。最终普通scalar走`stout`；vector flow走`vecstout -> VSMergeBuffer`，合并后才产生向量后端WB/LSQ feedback。

`R=RAWTotalDelayCycles`。`sx(0)`直接接S3；只有`1..R`是额外寄存器。正常S0 C0、S1 C1、S2 C2、S3 C3、末级C(3+R)。当前生成RTL只保留`sx_valid_1_r`，即R=1，正常末级valid在C4。慢反馈和MAB child response在C2；StorePipe的Cache miss response也与S2对齐。

该时序以输入选择、TLB hit、无异常且ready满足为前提，不包含IQ等待、ROB提交或Cache/总线延迟。若以握手边沿计时，须先对齐C0组合周期定义。

源码ready链使用`stout.ready`，不独立使用`vecstout.ready`反压；当前MemBlock把scalar ready固定true。最终valid本身也没有统一重复加入`!needFlush`门控，需结合寄存器更新和消费者协议解释redirect同拍。

## MAB与最终写回仲裁

MAB有单parent保存槽，状态为`idle/split/req/resp/wb/block`。正常非跨页处理写回后释放；正常跨页先等ROB队头，再翻译两页，parent写回后进入block，保持高页PAddr直到SQ doDeq。

MAB parent最终WB直达MemBlock仲裁，不回灌StoreUnit。STA0优先级为：普通StoreUnit_0结果优先；其空闲时接经过otherStoutConnect的SQ MMIO/CBO结果；MAB还需两个StoreUnit的vector输出都无效。

当前仍可看到MAB enqueue复制`s1_in`，而trigger结果在`s1_out`；scalar MAB WB复制`req.uop`。这与已有[MAB trigger元数据传播分析](store_misalign_trigger_metadata_propagation.md)描述的源码链一致，不应声称parent无触发动作已自动正确传播。

## StoreQueue、SBuffer与特殊操作边界

- STA S0写mask、S1写地址、S2补属性；STD独立写data，按sqIdx汇合。
- SQ内部有SQDataModule、paddr/vaddr SQAddrModule、DataBuffer、StoreExceptionBuffer。
- `allocated/addrvalid/datavalid/committed/completed`表示不同生命周期点。
- 正常cacheable在SQ内部顺序授权与地址/数据条件满足后经DataBuffer/SBuffer；SQ `committed`不等同于该指令ROB `commitValid/scommit`同拍发生。异常drain可握手但`vecValid=0`抑制真正写入。
- 当前SQ读指针按DataBuffer payload的sqPtr匹配，两个lane同一parent只计一个entry；不要把历史NC双计数缺陷当作本HEAD事实。
- CMO response error由当前`cmoOpResp.fire`分支捕获；不要沿用更早stale-error实现结论。
- AMO/LR/SC在MemBlock路由到AtomicsUnit，普通STA输入被屏蔽。
- Fence的主要后续行为是SBuffer/Uncache drain，不在StoreUnit内部完成。
- 预取开关为elaboration配置。当前默认AtIssue/AtCommit/SMS/SPB均false；生成StoreUnit端口也没有Cache探测和prefetch接口。

## 异常、回滚与状态表

| 状态/信号 | 生产条件 | 结束或消费 |
|---|---|---|
| S1 valid | s0_fire | S1 fire或kill |
| S2 valid | s1_fire | S2 fire或kill |
| S3 valid | S2 fire且S3 admission | S3 fire或redirect |
| MAB req_valid | admission被接收 | revoke、redirect、最终WB或cross-page doDeq |
| SQ addrvalid | S1有效地址；S2异常补充 | entry重用/取消 |
| SQ datavalid | STD数据写入后延迟置位 | entry重用/生命周期完成 |
| SQ completed | SBuffer交接或Uncache/异常完成 | 连续队头deq |

MemBlock寄存顶层redirect为rawRedirect。向量异常时SQ/MAB使用调整后的flushAfterRedirect，ExceptionBuffer等保留原始redirect，分别处理清理和异常地址记录。

## 逐行阅读补充：发射、写回、提交与连接优先级

核验范围：本节基于同一 `e5fa191370e29cb9f86c4867018a776d1541a20c`，日期2026-10-21。

1. `IssueQueue.EntryBundles.Status.canIssue`检查源就绪、未issued、未blocked，外层再结合有效项、资源与选择形成发射。Backend `792-832`行把读数/转发结果封装为`MemExuInput`；`MemBlock.issueSta -> StoreUnit.stin`才是标量输入。StoreUnit `io.issue`是S1输出通知，经`MemBlock.stIn`到LFST和依赖唤醒，不能解释为输入。
2. 普通请求从S0组合处理开始，`s0_fire=s0_valid && !s0_kill && s1_ready`推进到S1。`tlb.req.valid=s0_valid`、`st_mask_out.valid=选中scalar/vector`和输入`Decoupled.fire`不能统一替换成`s0_fire`。
3. 普通STA和STD分别向后端回报。ROB `RobBundles.scala:99`要求`uopNum=0 && stdWritebacked`；`Rob.scala:1033-1059`更新这些状态，`:781-853`再形成commit与pending侧带。`pendingst/pendingPtr`不等于已commit。
4. SQ `StoreQueue.scala:1147-1183`按`allocated && robIdx不晚于延迟pendingPtr && !needCancel && S2资格`等条件推进`committed/cmtPtrExt`。vector另需merge，MMIO另需FSM约束。它不是逐项等待ROB `scommit`，普通项可在自身ROB正常退休前得到SQ顺序授权；故数据写出总流程不能把SQ committed与ROB commit画成同一事件。
5. `s1_out.uop.exceptionVec(storeAddrMisaligned)`在391-396行有条件赋值，404行又无条件连接，后者决定S1最终值；S2的501行还会覆盖该位。组合读取并不是Scala逐行执行前值快照。`s2_out.af`与`s2_exception`同样读取最终连接形成的异常线。
6. `sx(0)`直连S3，只有`1..RAWTotalDelayCycles`新增寄存器。649行的`s3_valid(i)`在该生成分支i恒0，是取Bool的bit0，不能当作另一个valid向量。
7. `XSPerfAccumulate("s1_tlb_miss", s1_fire && s1_tlb_miss)`对普通scalar miss不会计数，因为该请求同时被s1_kill阻止fire；不能用该项代表所有普通STA miss。`debug_ls.s1_isTlbFirstMiss`是另一观察来源。
8. `s1_s2_valid`在StoreUnit中产生，源码注释将其用于vsMergeBuffer非对齐协作；本commit的MemBlock中未找到消费该输出的连接，不能把注释用途当作已证实的实际边。

接口基线：29个StoreUnit顶层端口；`MisalignBufferEnqIO.req`实际类型为`Decoupled[LqWriteBundle]`，继承`LsPipelineBundle`并带共享load附加字段；返回`misalign_stout`才是`Valid[SqWriteBundle]`，后者增添`need_rep`。当前标量`MemExuInput(false)`与向量反馈`VecPipelineFeedbackIO(true)`存在不同可选字段，必须按构造参数展开。

PMP/PMA配置来源、32条默认区域反转、4KB粒度及CSR写副本见[物理保护/属性Flow](memory_pmp_pma_permission_flow.md)。ROB/SQ顺序语义与既有[ROB Flow](rob_compress_and_backend_instruction_flow.md)、[SQ Flow](storequeue_feature_flow.md)一致，本次仅补充StoreUnit阅读所需的准确生产者和行号。

## 当前RTL对照与待确认项

`build/rtl/MemBlock.sv:15220,15784`实例化两个StoreUnit；`StoreUnit.sv:383-480`为输入与mask，`:531-647`为S1/S2 kill和异常，`:1286-1489`为端口赋值。

HEAD `StoreUnit.scala:542-545`包含`CBO.zero && (NC || MMIO)`补充pending标记；现有RTL `StoreUnit.sv:1396`仍是`(s2_mmio | s2_isCbo_noZero) & ~s2_exception`。本轮未重生成或等价验证，这个分支不能声明一致。

- 未确认现有生成RTL的生成commit；已把它作为单独工作区快照而非HEAD证据。
- V3未核验，不将V2公式外推。
- 本轮是静态分析，未执行RTL仿真、综合或等价检查。

## 关联Agent与Flow

- [StoreQueue特性Flow](storequeue_feature_flow.md)：SQ完整生命周期；注意其旧提交下的缺陷章节需按各自元数据阅读。
- [Store TLB Replay/Retry](store_tlb_hit_replay_and_retry_flow.md)：STA、MAB child、SBuffer分层。
- [Memory trigger](memory_trigger_flow.md)：动作编码与后端异常。
- [LSQ enqueue/redirect](lsq_enqueue_redirect_flow.md)：SQ身份分配与回滚。
- [ROB后端信息Flow](rob_compress_and_backend_instruction_flow.md)：writeback、commit、exception。
- [V3索引](../../v3/index.md)：另一版本入口；本轮未比较V3。

## 源码证据

- `src/main/scala/xiangshan/mem/pipeline/StoreUnit.scala:37-80,90-284,290-438,443-554,557-697,705-738`。
- `src/main/scala/xiangshan/mem/MemBlock.scala:401-444,1259-1408,1610-1629,1686-1715,1755-1829`。
- `src/main/scala/xiangshan/mem/lsqueue/LSQWrapper.scala:187-239`。
- `src/main/scala/xiangshan/mem/lsqueue/StoreQueue.scala:151-353,511-645,829-1183,1198-1359`。
- `src/main/scala/xiangshan/mem/lsqueue/StoreMisalignBuffer.scala:130-347,532-645`。
- `src/main/scala/xiangshan/cache/dcache/storepipe/StorePipe.scala:26-196`。
- `src/main/scala/xiangshan/mem/lsqueue/LoadQueueRAW.scala:289-362`。
- `src/main/scala/xiangshan/mem/sbuffer/Sbuffer.scala:389-421,637-758`。
- `src/main/scala/xiangshan/backend/fu/NewCSR/Debug.scala:217-326`。
- `src/main/scala/xiangshan/Bundle.scala:755-767`。

## 知识修订记录

| 日期 | commit | 旧结论 | 当前结论 | 修订原因 | 范围 |
|---|---|---|---|---|---|
| 2026-10-20 | `e5fa191370e29cb9f86c4867018a776d1541a20c` | 首次建立，无旧长期综合StoreUnit文档。 | 按入口、S0-S3、RAW延迟、SQ/MAB和特殊出口建立综合Flow；区分参数裁剪、当前源码和生成RTL。 | 用户明确要求结合Chisel/RTL系统学习StoreUnit。 | V2 StoreUnit及直接关联模块。 |
| 2026-10-21 | `e5fa191370e29cb9f86c4867018a776d1541a20c` | 原综合Flow未展开逐行语法、输入issue与输出issue、最后连接及PMA配置来源。 | 补充29端口类型边界、发射到写回/提交生产链、SQ内部授权与ROB退休分离、异常连接优先级及性能计数边界；交叉链接PMP/PMA配置专题。 | 用户要求初学者逐行阅读手册，按真实源码复核。 | V2 StoreUnit与相邻接口。 |
| 2026-10-22 | `e5fa191370e29cb9f86c4867018a776d1541a20c` | 原S0说明仅列mask来源和跨界例子，未解释嵌套helper、全1图样与消费端。 | 补充Fill、genVWmask128→LookupTree→Mux1H、CBO专用编码与wline/CAM链、prefetch出口门控、移位宽度及parent base mask重建；不把全1称作唯一设计要求。 | 用户要求深挖跟读13及其他复杂表达式。 | V2 StoreUnit mask与直接消费关系。 |
