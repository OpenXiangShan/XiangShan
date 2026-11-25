# V2 公共翻译上下文与RM控制解耦流程

本文描述当前实现，覆盖ROB提交通知、公共CSR/页表只读参考计算、后台实际证据消费，以及CHECK_STORE实际内存快照。DTLB/L2TLB运输链见[responder流程](tlb_l2tlb_responder_flow.md)，CSR发布链见[CSR同步流程](csr_runtime_sync_flow.md)。

## 1. 术语与抽象功能说明

| 英文术语 | 当前流程中的中文含义 | 代码对象或落点 | 示例 |
|---|---|---|---|
| `UID` | 主表逻辑指令编号，用于关联执行身份和检查结果，不是期望页查询键 | `memblock_uid_t` | UID10和UID11可查同一VPN映射 |
| `ROB commit` | 框架批准的顺序提交事实，先于退休回收 | `status.rob_commit` | UID10先提交，UID11才能提交 |
| `commit event` | 同步零时间单向通知，携带执行身份和可选实际快照 | `memblock_commit_event_t` | 回调没有ready/ack |
| `shared context` | monitor发布并同步到公共mirror的当前CSR | `mmu_csr_state` | 提交回调局部复制，不长期按UID保存 |
| `canonical entry` | responder公共原始映射及基础故障的唯一存储 | `tlb_entry_by_key` | 同页多个UID查询相同原始表项 |
| `commit reference` | 提交当场算好的参考结果，包含完整访问和可选首页终止候选 | `rm_commit_reference`、`commit_reference_by_uid` | 长期保存PA、异常和PMM结论，不保存CSR/PTE |
| `actual evidence` | 独立采集的DUT写回、总线、split和错误事实 | observer缓存、路径事实表 | 尚未归并只延后比较 |
| `prefix` | 跨页访问仅消费首页的前缀候选 | `prefix_item`、`split_prefix_bytes` | 首页实际D错误可能先于后页翻译故障 |
| `token` | 每次DTLB request fire建立的独立运输实例 | `memblock_l2tlb_pending_req` | 仍保留运输CSR/PTE副本 |
| `owner / epoch` | 控制动作身份与执行、reset代次，用于拒绝串号或旧事实 | `control_owner`、`dynamic_epoch`、`reset_epoch` | 旧实例快照不能交给新实例 |
| `sample / watermark` | 全局采样号与实际生产者已完成归并的采样水位 | `dut_sample_seq`、两路history水位 | 两路水位均等于S才可固定S边界 |
| `checkpoint` | CHECK_STORE完整实际边界的不可变稀疏内存快照 | `memblock_store_checkpoint` | 后续写不能污染旧标记比较 |
| `overlay / batch` | 已归并实际写效果、尚未自然归并的一批写效果 | `write_overlay_*`、两路`write_batch` | 捕获时两路batch必须为空 |
| `corrupt` | 实际字节已观察到的数据损坏事实 | `corrupt_by_line` | 稳定非零可捕获，交由比较报错 |
| `PBMT` | 页表内存类型及使能产生的确定性派生故障 | `eval_pbmt_fault_overlay()` | 不把派生PF/GPF写回原始表 |
| `PMM` | 指针高位掩码及独立架构地址参考 | `pmm_reference_result` | 保留MATCH/MISMATCH/MISSING |
| `C0/C4` | 原fence观察与失效生效边界 | 原adapter/responder生命周期 | 不以RM完成延长C4 |
| `CHECK_STORE` | 只占ROB的检查标记，完成原flush后固定实际Store边界 | `main_view.check_store` | 控制只等实际完整性，不等RM比较 |
| `fixture / fromHwPrefetch` | 局部专项人工驱动边界与当前硬件预取来源输入；不属于RM控制 | DTLB defaults及请求helper | local返回来源0；live返回保留原responder |
| `size / lastVa / prepf` | 访问宽度编码、完整地址末字节及地址格式预故障 | DTLB请求输入及预检查 | size0为1字节，cross size2为4字节；未知值可传播到PF |

## 2. 提交参考与后台比较调用图

```mermaid
flowchart TD
    A[lsq_commit_handler批准rob_commit] --> B[common_data_transaction::publish_commit_event]
    B --> C[memblock_rm_commit_observer::on_commit]
    C --> D[memblock_rm::observer_on_commit]
    D --> E[observer_ensure_program_initialized]
    E --> F[read_shared_mmu_context_for_rm]
    F --> G[observer_capture_reference_candidate]
    G --> H[resolve_shared_tlb_entry_for_rm]
    H --> I[find_existing_l2tlb_entry_by_req_with_snapshot]
    I --> J[commit_reference_by_uid]
    K[observer_poll_process] --> L[observer_service_path_facts]
    L --> M[observer_process_current_commit]
    J --> M
    M --> N[observer_select_commit_reference]
    N --> O{实际证据完整}
    O -->|否| K
    O -->|是| P[原ROB、数据、异常比较]
    P --> Q[推进current_uid并删除派生结果]
```

### 函数调用Flow图整体文字伪代码

```text
提交handler设置rob_commit，然后在取消WAITING候选、退休或故障收尾之前发布同步通知。
公共发布函数复制ROB和执行代次；若是CHECK_STORE，同时交付已完成的实际快照。
观察者在同一函数调用栈内读取当前公共CSR并查询公共映射，计算完整与首页前缀参考。
返回前只把派生结果存入commit_reference_by_uid；局部CSR/PTE随函数结束丢弃。
后台每1ns先归并实际路径事实，再处理原顺序消费者当前UID。
消费者依据实际证据选择已算候选；证据尚未齐时等待，不重新查询变化后的CSR/PTE。
原比较完成并推进current_uid后删除该UID派生结果；CHECK_STORE额外保留实际快照到最终Store比较完成。
控制service从不查询RM游标、待比较数量或比较完成状态。
```

## 3. 提交发布：`publish_commit_event()`

源码：`seq/base_seq_help/common_data_transaction.sv`。调用点：`lsq_commit_handler.sv`的普通、控制、故障三个直接提交入口，以及`apply_sampled_backend_cycle()`对应三条路径。

抽象功能描述：在已经批准ROB提交、身份尚未回收的边界，把提交事实交给唯一观察者。它不接收RM控制反馈；CHECK_STORE交付后释放生产侧引用。

真实逻辑摘要：

```systemverilog
commit_observer.on_commit(event_item);
if (event_item.checkpoint!=null) begin
    store_checkpoint_source.release_delivered(status_v.control_owner);
    status_v.store_checkpoint=null;
    event_item.checkpoint=null;
end
```

文字伪代码：

```text
检查UID、观察者绑定和rob_commit已成立，否则fatal，不发布伪提交。
复制UID、ROB key、dynamic/reset/issue代次、replay序号、提交sample及提交种类。
CHECK_STORE必须携带complete快照，且种类为CONTROL，否则fatal。
调用on_commit同步交付；它立即让RM生成参考，不等待时间或后台比较。
若有快照，调用source.release_delivered释放生产侧句柄，再清status和局部事件句柄。
此后RM长期持有快照，控制和source均不以其比较状态决定放行。
```

## 4. 提交计算：`observer_on_commit()`

源码：`env/src/memblock_rm/memblock_rm.sv`。

抽象功能描述：把本次顺序提交转成与未来CSR变化无关的参考结果。由提交观察接口同步调用，拥有待比较派生表，不拥有控制许可或页表生成权。

真实逻辑摘要：

```systemverilog
reference.full_valid=observer_capture_reference_candidate(
    reference.main_view,reference.status_view,context_v,0,reference.full_item);
if (reference.full_item!=null && reference.full_item.split_prefix_bytes!=0) begin
    reference.prefix_valid=observer_capture_reference_candidate(
        reference.main_view,reference.status_view,context_v,1,reference.prefix_item);
end
```

文字伪代码：

```text
调用observer_ensure_program_initialized初始化主表视图和运行身份；共享初始化不清先到的提交结果。
若同UID已有结果，核对ROB及代次；身份冲突报告错误，否则避免重复捕获。
读取主表和状态，核对已提交及ROB/reset/issue/replay身份；不一致存失败结果。
若为CHECK_STORE，核对快照complete、UID、ROB、owner和执行/reset代次。
暂存模型错误状态，避免参考探算改变后台比较错误计数。
非控制指令调用read_shared_mmu_context_for_rm取当前公共CSR；缺失记录参考错误。
调用observer_capture_reference_candidate计算完整参考；有跨页前缀时再计算首页候选。
保存候选成功或失败及错误原因，恢复模型临时错误状态，将结果放入待比较表。
```

### 4.1 公共CSR与页查询

源码：`seq/base_seq_help/memblock_rm_readonly_api.sv`、`common_data_transaction.sv`。

抽象功能描述：`read_shared_mmu_context_for_rm()`复制monitor发布的当前CSR；`resolve_shared_tlb_entry_for_rm()`以完整VPN和该局部上下文只读查公共映射并重算请求地址。它们不接受UID期望页查询，不随机建表。

真实逻辑摘要：

```systemverilog
if (!data.find_existing_l2tlb_entry_by_req_with_snapshot(request_vpn,
    context_view.s2xlate,csr,page_context.request_key,page_context.entry_key,
    lookup_result,entry) || entry==null) begin
    page_context.valid=0;return 0;
end
```

文字伪代码：

```text
CSR入口拒绝reset中或无有效monitor snapshot的查询；按raw序号幂等同步公共mirror后复制字段。
页查询清输出，以完整VPN更新局部请求地址，按该上下文建立局部查找CSR。
公共find_existing先精确查key，再沿已有范围索引查大页/NAPOT；未命中直接失败。
命中后复制本次计算需要的entry，调用derive_tlb_request_fields重算本VPN的PPN和GPA。
输出局部页视图给参考计算；不保存每UID CSR/PTE历史，不将miss当成DUT实际地址。
```

### 4.2 `observer_capture_reference_candidate()`与PBMT/PMM

抽象功能描述：从主表操作数、执行身份和提交上下文计算一次访问的地址、权限、异常及内存属性。`prefix_only`选择只消费首页的候选；输出是派生参考项。

真实逻辑摘要：

```systemverilog
if (!ro.resolve_shared_tlb_entry_for_rm(item.request_vaddr[63:12],
                                     shared_context, entry, page_context)) begin
    ls_model.set_error(RM_LS_ERR_TLB_ENTRY_NOT_READY,
                       $sformatf("uid %0d first VPN completed UID translation unavailable",item.uid));
    return 1'b0;
end
```

文字伪代码：

```text
识别普通Load/Store、HLV/HLVX/HSV、AMO及CMO；特殊访存地址使用src_0。
从实际身份接口只取地址几何和执行身份，CSR/PTE仍来自本次公共查询。
计算PMM选择及架构地址，按访问字节遍历，切换VPN时只读查询公共页。
计算S1/S2权限、基础故障与PBMT确定性派生故障，再重建PA及原PMA/PMP结果。
保留原异常优先级、非对齐、跨页和cacheable/uncache语义；前缀模式只证明首页已消费范围。
observer_check_pmm_arch_reference用同一提交上下文独立查询masked地址映射，记录MATCH/MISMATCH/MISSING。
仅保存计算结果；公共基础PF/GPF建表随机一次，PBMT派生故障不写回canonical。
```

`observer_check_pmm_arch_reference()`的抽象功能是独立证明only-S2架构masked地址与实现地址的语义关系。它只在存在地址语义差异时运行，按被证明实际消费的字节范围查询masked页；参考不足保留MISSING，已证明则比较PA、权限和属性得到MATCH或MISMATCH。它不以DUT实际PA建立期望页映射。

主访问最多两页；独立PMM参考另最多两页，不影响实际token后页桶。PMA/PMP和实际路径事实仍可按UID关联，取消UID期望页查询不等于删除所有UID记录。responder token运输副本及response C−2处理继续保留。

## 5. 后台选择：`observer_select_commit_reference()`

源码：`env/src/memblock_rm/memblock_rm.sv`。

抽象功能描述：只从提交时已算候选中选择符合独立实际证据的一项，并合并实际总线错误。它可以延后比较，但不能重新读取公共CSR/PTE或反馈控制等待。

真实逻辑摘要：

```systemverilog
prefix_terminated=observer_try_apply_first_split_data_error(
    item,item.split_prefix_bytes,deferred);
if (deferred) return 0;
if (prefix_terminated) return 1;
```

文字伪代码：

```text
候选缺失或已记录确定参考错误时返回失败，由原比较错误处理接收。
有首页候选时，复制候选并用同执行写回与独立D.fire错误历史证明首页是否已先终止。
实际证据未齐设置deferred；已证明首页错误则返回前缀项，未发生则继续完整候选。
完整候选有效后复制；AMO的被动STD或pdest事实未齐同样deferred，不误判缺失。
后页翻译异常需要先确认对应写回和split生产水位；未齐继续等待。
若实际后页NC/MMIO需要运输provenance，则检查token、generation与sample；未证明继续等待。
证据齐后返回最终派生项，交原ROB、数据、异常比较。
```

`observer_poll_process()`保持每1ns先`observer_service_path_facts()`再`observer_process_current_commit()`。比较按原顺序游标推进，原256poll等机制保留；较老UID“已提交但未比较”不等于“未提交”。

## 6. CHECK_STORE实际边界调用图

```mermaid
flowchart TD
    A[service_check_store_control] --> B[原flushSb及SB empty]
    B --> C[L2 ASSERT及新鲜done-high]
    C --> D[RELEASE及新鲜done-low]
    D --> E[memblock_shared_store_checkpoint_source::try_capture]
    E --> F{双水位同sample且结构排空}
    F -->|否| A
    F -->|是| G[复制data/valid/corrupt三张实际稀疏表]
    G --> H[status.store_checkpoint / CONTROL_COMMIT_READY]
    H --> I[publish_commit_event]
    I --> J[RM持有checkpoint / source释放引用]
    J --> K[observer_check_final_store]
    K --> L[observer_read_checkpoint_byte]
    L --> M[只读本边界并释放RM引用]
```

### 函数调用Flow图整体文字伪代码

```text
控制service按原owner协议等待flushSb完成、SB empty、L2 done-high及release后的done-low。
在WAIT_L2_FLUSH_IDLE，先完成新鲜done-low和生命周期precheck，再请求实际source固定当前sample。
source只读实际生产者水位和结构；未齐返回false，控制保持原状态等待下一轮。
齐备则复制实际稀疏表，置complete；控制保存快照并进入原CONTROL_COMMIT_READY。
ROB提交通知同步交付快照，source/status随后解除引用，屏障按原提交路径释放。
后台到达该标记后先完成原提交比较，再用本标记快照比较历史Store/SC最终效果。
比较完成释放RM快照；后续写不会更改旧快照。
```

### 6.1 `service_check_store_control()`

源码：`seq/base_seq_help/memblock_control_barrier_service.sv`。

抽象功能描述：推进既有检查标记控制协议，在协议完成后等待实际生产边界完整，再允许原控制提交。它仅依赖实际source，不持有RM对象。

真实逻辑摘要：

```systemverilog
if (!data.store_checkpoint_source.try_capture(status.control_owner,
        memblock_sync_pkg::peek_current_dut_global_sample(), checkpoint)) return;
status.store_checkpoint = checkpoint;
status.control_state = MEMBLOCK_CONTROL_STATE_CONTROL_COMMIT_READY;
```

文字伪代码：在WAIT_L2_FLUSH_IDLE先确认更新且为low的done观察，完成原生命周期预检查；source缺失fatal，捕获未齐返回并保留当前状态；捕获成功保存快照、进入COMMIT_READY并登记原审计事件。这里不检查RM进度。

### 6.2 `memblock_shared_store_checkpoint_source::try_capture()`

源码：`seq/base_seq_help/mem_base_sequence.sv`。

抽象功能描述：把已完成的实际Store边界转为不可变数据对象。只读生产者状态，不推进生产batch，不修改内存，也不等待消费者。

真实逻辑摘要：

```systemverilog
if (mem_access_base_sequence::dcache_history_reset_epoch != reset_epoch ||
    mem_access_base_sequence::uncache_history_reset_epoch != reset_epoch ||
    mem_access_base_sequence::dcache_history_sample_watermark != boundary_sample ||
    mem_access_base_sequence::uncache_history_sample_watermark != boundary_sample) return 0;
```

文字伪代码：

```text
若缓存快照已存在，要求同一owner并复用；串owner则fatal。
拒绝无效owner、0 sample或0 reset代次。
两路生产者必须同当前reset代次，且各自已完成归并水位严格等于本次sample。
DCache aggregate必须已发布、owner与observer有效，resident和pending writeback均为0。
不完整fragment、C assembly以及DCache/Uncache两路写batch必须都为空。
逐键复制已归并data、valid和corrupt表，填入UID/ROB/owner/代次/sample/drain身份并置complete。
允许稳定corrupt；损坏事实交比较报告，不能作为永远等待条件。
```

`release_delivered()`在同owner事件交付后清source引用；`has_pending()`用于结束审计，不得变成RM控制闸门。`reset_runtime()`仅清旧运行引用，不扩大原控制admission后reset/redirect不支持边界。

### 6.3 `observer_check_final_store()`与`observer_read_checkpoint_byte()`

源码：`env/src/memblock_rm/memblock_rm.sv`。

抽象功能描述：按已冻结的实际检查边界比较历史提交Store和SC效果。保留原期望Store模型；实际字节只来自该标记快照，不受年轻写污染。

真实逻辑摘要：

```systemverilog
if (observer_check_store_checkpoint==null ||
    !observer_check_store_checkpoint.read_byte(pa,value,valid_byte,corrupt)) return 0;
```

文字伪代码：先核对快照complete、UID、ROB、owner与执行/reset身份；按原Store和SC义务遍历需要的实际字节。read_byte只从快照data/valid/corrupt稀疏表取值，拒绝超48bit PA；缺失不能转查live或backing。普通Store缺required byte仍失败；SC无写双absent语义保留。比较结束清pending和RM句柄。

## 7. 端到端行为总结

```text
普通访存：ROB提交 -> 同步公共CSR+VPN参考计算 -> 后台实际证据 -> 原比较 -> 删除派生结果。
跨页先错：首页候选 -> 独立写回与D错误证明 -> 选首页终止；证据迟到则deferred。
CSR/fence：旧访存顺序提交且参考已算 -> 原排空 -> 动态CSR观察或C0/C4 -> 放行年轻访问。
CHECK_STORE：原flush闭环 -> 双生产者实际完整边界 -> 不可变快照 -> 原提交/放行 -> 后台最终比较。
参考缺失：只读查询miss -> 保存确定参考错误 -> 后台报告；不随机补表，不使用DUT PA当期望。
```

端到端文字伪代码：UID10、UID11按顺序提交时，各自在自己的提交通知中立即完成参考计算。UID10实际证据迟到时，后台可以仍停在UID10；UID12若是控制动作，只要原框架排空条件成立便可改变CSR或执行fence，因为前面提交项已不依赖公共旧CSR/PTE。CHECK_STORE允许后台延后消费，但必须先固定实际完整边界；快照的不可变性保证年轻Store不能改变旧标记结果。真实token与UID运输记录继续独立完成，取消每UID期望快照不取消运输生命周期。

## 软件人工提交拓扑边界

`env::connect_phase()`将其创建的真实提交观察者交给RM保存身份。`observer_process_current_commit()`先服务已有异常地址，再通过只读API核对当前公共提交口是否仍绑定同一对象；人工fake sink绑定时不初始化或消费其小程序。poll的实际path归并及全部终场审计继续执行，已有未消费参考/快照不能被重绑隐藏。真实绑定下缺同步事件仍严格报错，不向框架控制提供任何ready/ack。


## 真实dispatch公共入口初始化

`service_real_dispatch_flow()`抽象职责：在开放真实访存前统一建立观察绑定、后端控制帧及运输worker合同，覆盖通用建表和覆盖body的PBMT/manual入口。

内部文字伪代码：取得service时钟；核验提交observer与实际checkpoint source；核验LSQ/redirect worker开关；执行scheduler拓扑检查；开启既有backend_cycle_mode；然后启动原flushSb worker并进入原negedge服务循环。入口检查与mode设置均无时序，不读RM消费状态；generic body只负责建表与调用公共service。运行reset继续沿原路径，不增加第二初始化owner或新等待。


## DTLB 专项输入适配边界（执行补充第11项）

本轮实际编译RTL目录是`/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/RTL/XiangShan/build/rtl`，依据compile log中的`Parsing design file`确定；当前worktree旧`build/rtl`链接不能作为本轮接口权威。原102 seed6112424在初始化force旧名时失败，尚未进入请求交叉矩阵。

抽象职责：局部DTLB专项仍由原初始化块和请求helper驱动输入并核验真实响应；本次只把输入路径更新为权威声明，补足局部人工返回的来源基线。它不参与上文ROB提交、公共CSR查表、RM后台比较或控制放行。

12文件共54处请求来源由`isPrefetch`同义改为`fromHwPrefetch`，包含0101/0102真实顶层查询口。七份局部defaults三组各补返回来源0，共21处；live defaults保持原responder所有权，不force返回来源；`pfRefresh_enable`保持已有顶层确定值1。原时序、检查、计数、force失败fatal及cleanup release继续执行。逐文件连续源码和中文伪代码见implementation review第11.12章；旧`real102_retest_1`消除旧名后暴露size缺口，补齐后`real102_retest_2`完整原seed已PASS；共享专项和正式回归单独验收。


## DTLB 请求 size 基线（执行补充第12项）

独立原seed波形确认：局部fixture漏驱动size，上游producer未运行使size=xxx；checkfullva请求的lastVa未知，传播为prepf和有效PF输出X。异常采集保留真实四态，修复位置是请求输入基线。

抽象职责：八份既有defaults为已接管的LD四口、Store两口、PF第0口指定单字节访问大小；`cross_probe()`为有能力的两次页内查询指定四字节片段。PF第1口没有size，不添加驱动；live返回继续由原responder拥有。

内部文字伪代码：原初始化在每个真实请求cmd后写size=0，共56条；cross发请求前在原非PF1分支覆盖size=2，共1条，再设置原fullva/checkfullva及ROB。请求valid、时钟、页表返回、全部权限/PBMT/PA/共同fullva/ROB检查和48/48/24/8规模保持；新增size路径由原drive登记及cleanup释放。不影响自然来源0101/0102的size，不改变真实consumer的16字节交易或RM/控制链。第11.13章实现review给出逐文件连续源码与中文伪代码；102修后原seed6112424已完整重新编译并PASS，48请求/48返回/24矩阵/8初始化，UVM0/unknown0；不能扩展为全部共享场景百seed完成。


## 最新验收边界（2026-11-25）

2026-11-25最终v4验收：同一最新源码编译产物的107独立场景/217检查自测、原seed1682102589的10000主表项以及17项原参数专项全部实际PASS（19/19）；controller rc=0、summary/results PASS、UVM_ERROR/FATAL=0、remote_unknown_jobs=0。原102在real102_retest_2完整重编译通过48/48/24/8。独立final_static_audit_v4为PASS，覆盖33源文件、97连续说明块。

本次仅完成实现与19项专项验收；正式208组×100名额=20800次尚未完成，原seed只计040组1次，剩余20799次仍须按原manifest恢复。不得把本状态标成整个正式campaign的COMPLETE；8个既定RTL关联排除项保持。
