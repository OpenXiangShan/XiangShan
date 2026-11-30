# 036 精确取消目标保存实现独立审阅

## 1. 术语与抽象功能说明

| 术语 | 当前中文含义 | 代码对象及示例 |
|---|---|---|
| record | 一次redirect的有界取消生命周期 | cancel_record_q，最多5条 |
| target | 必须精确保存的R+3取消输出采样 | compare_snapshot_sample_seq |
| captured | 已保存target实际数，仍可能等待软件数 | target_snapshot_valid=1、observed_valid=0 |
| finalized | 晚到出队及真实Uncache保护结束，软件数已固定 | software_count_finalized |
| observed | 保存的实际数与最终软件数比较通过 | observed_valid；只在检查通过后置1 |
| held baseline | 每个非target采样必须保持的计数 | cancel_held_lq_count/sq_count |
| software apply | 按软件期望回退软件LSQ资源一次 | apply_pending_lsq_cancels |
| fault SQ candidate | 故障Store的SQ可能取消或正常出队的未决归属 | SQ_CANDIDATE、resolve_fault_sq_candidate_from_snapshot |
| owner window | redirect删除映射后保留旧身份接收晚到出队的窗口 | redirect_deleted_owner_window_active |
| shadow | 现有LSQ分配指针与准入时序模型 | shadow_restore_consumed |

## 2. 静态结论与范围

**FAILURE036_TARGET_CAPTURE_IMPLEMENTATION_STATIC_REVIEW_PASS**。

当前两个生产文件未发现必须修正的功能问题，满足最小修复方向。先前soft捕获ID问题已修正，完整静态结论见第11章。该标记只证明生产代码静态审阅通过，**不代表软件专项、编译、原seed1197866210或剩余回归已通过**。本轮只读，未改生产、运行EDA或登记结果。新增软件专项已补审，原ID问题按第11章解除。

绑定生产文件：

- common_data_transaction.sv SHA256 `355418b1899da7a29a4695fd342dfa2824f4f7c69eaf0282de890739be554a77`。
- memblock_dispatch_types.sv SHA256 `b907963273941f1fd6dbe0d6cc1221584817b0d1be9c0e56f622f79e64560c98`。
- 两文件完整git diff SHA256 `0baab2d88d046237e632e92c1d0f65535b5b6cb89e2d1803ce13394f5e6a3f05`。
- 正式plan当前SHA256 `d338b01e99f7ec49b2853e7d414ad400171ab022d7dc8610dcc6cf7fd2e49a54`。

本review覆盖完整两个生产diff：新增字段、诊断打印、helper替换、service两阶段及deadline。对未变的pending/cleanup、fault SQ解析、软件apply、owner窗口和shadow调用链做一致性核查，不将其扩大为本次新增功能。

## 3. 目标状态和只读查询

功能目的：让“已收到精确证据”与“软件期望已稳定并比较通过”各自表示真实进度，等待Uncache时无需保存每拍历史。

修改前observed_valid承担唯一完成进度，两个observed计数字段只在比较通过时写。修改后target_snapshot_valid单独表示保存证据；原计数字段在target到达时写并冻结；observed_valid仍只表示通过。request_redirect_flush通过record默认全零初始化覆盖新bit，record删除/reset原路径销毁它，没有额外跨record复用。

源码位置：mem_ut/ver/ut/memblock/seq/base_seq_help/memblock_dispatch_types.sv，memblock_cancel_reconcile_t。抽象功能描述：这些状态由公共data维护，表示单次redirect的证据到达与比较结果，供对账和收尾共同读取，不驱动DUT。

```systemverilog
    bit                         software_applied;
    // 中文注释：精确目标采样已由 service_cancel_reconcile 保存；创建时为0，
    // 仅在实际 sample 等于 compare_snapshot_sample_seq 时置1，随record回收清除。
    // 允许软件数继续等待晚到出队；不能据此释放仍依赖 observed_valid 的屏障。
    bit                         target_snapshot_valid;
    // 中文注释：保存的目标已与最终软件数比较通过；不同于仅收到目标采样。
    bit                         observed_valid;
    bit                         shadow_restore_consumed;
    longint unsigned            shadow_restore_sample_seq;
    // 中文注释：目标采样到达时写入实际取消数，此后保持；最终比较只读。
    int unsigned                observed_cancel_lq_count;
    int unsigned                observed_cancel_sq_count;

```
中文伪代码：创建record时所有字段清零。精确target到达由service设置target_snapshot_valid并保存两个实际数，之后held样本不再覆盖；软件数固定后比较成功才置observed_valid。shadow由原模型独立确认恢复。cleanup仍读取observed_valid等原条件，不能仅因target已保存就回收record或解除屏障。

源码位置：mem_ut/ver/ut/memblock/seq/base_seq_help/common_data_transaction.sv，find_oldest_snapshot_pending_record_index。抽象功能描述：service查询下一条还缺精确证据的已锚定record，只返回有界队列索引，不改变状态。

```systemverilog
    function int find_oldest_snapshot_pending_record_index();
        foreach (cancel_record_q[idx]) begin
            if (cancel_record_q[idx].valid &&
                cancel_record_q[idx].redirect_anchor_valid &&
                !cancel_record_q[idx].target_snapshot_valid) begin
                return idx;
            end
        end
        return -1;
    endfunction:find_oldest_snapshot_pending_record_index
```
中文伪代码：按record队列顺序读取，遇valid、已有真实anchor且target尚未保存者就返回其位置；没有则返回-1。旧find_oldest_observation_pending_record_index只在service内两处使用，已完整替换且全仓搜索无残留调用。新的查询不再把captured但等待finalized的旧record当成周期快照队首的依赖。

## 4. service两阶段完整关键实现

修改前：精确target等软件数固定才pop，合法长Uncache等待期间持续积压。修改后：按sample先保存/校验全部实际事实，再按record顺序比较稳定期望；最后维持目标deadline和旧清理。

源码位置：mem_ut/ver/ut/memblock/seq/base_seq_help/common_data_transaction.sv，service_cancel_reconcile。抽象功能描述：主service每轮唯一调用，持续消费真实取消采样，并在软件期望稳定后完成一次对账，不改变软件资源回退及旧owner生命周期。

```systemverilog
    function void service_cancel_reconcile();
        bind_redirect_anchors_to_cancel_records();
        foreach (cancel_record_q[idx]) begin
            if (cancel_record_q[idx].valid &&
                cancel_record_q[idx].redirect_drive_done_valid &&
                !cancel_record_q[idx].redirect_anchor_valid &&
                memblock_sync_pkg::get_dispatch_service_cycle() >
                    cancel_record_q[idx].anchor_deadline_service_cycle) begin
                `uvm_fatal("LSQ_CANCEL_RECONCILE",
                           $sformatf("redirect record=%0d missed monitor anchor deadline=%0d current=%0d",
                                     cancel_record_q[idx].cancel_record_id,
                                     cancel_record_q[idx].anchor_deadline_service_cycle,
                                     memblock_sync_pkg::get_dispatch_service_cycle()))
            end
            if (cancel_record_q[idx].valid &&
                cancel_record_q[idx].redirect_anchor_valid &&
                !cancel_record_q[idx].shadow_restore_consumed &&
                latest_drained_cancel_sample_seq >
                    cancel_record_q[idx].dut_cancel_update_sample_seq + 1) begin
                `uvm_fatal("LSQ_CANCEL_RECONCILE",
                           $sformatf("cancel record=%0d missed shadow restore sample=%0d watermark=%0d",
                                     cancel_record_q[idx].cancel_record_id,
                                     cancel_record_q[idx].dut_cancel_update_sample_seq + 1,
                                     latest_drained_cancel_sample_seq))
            end
        end

        while (cancel_snapshot_history_q.size() != 0) begin
            memblock_sync_pkg::dispatch_raw_cancel_snapshot_t snapshot;
            int record_idx;

            snapshot = cancel_snapshot_history_q[0];
            record_idx = find_oldest_snapshot_pending_record_index();
            if (record_idx < 0) begin
                // 中文注释：只要仍有 record，队首 snapshot 就可能属于尚未到达的
                // redirect anchor；仅在存在未锚定 record 时保留。已 observed 的 pinned
                // fault record 不能阻止后续周期性 baseline snapshot 被消费。
                if (find_oldest_unanchored_cancel_record_index() >= 0) begin
                    break;
                end
                check_cancel_baseline_snapshot(snapshot);
                void'(cancel_snapshot_history_q.pop_front());
                continue;
            end
            if (snapshot.sample_seq <
                cancel_record_q[record_idx].compare_snapshot_sample_seq) begin
                check_cancel_baseline_snapshot(snapshot);
                void'(cancel_snapshot_history_q.pop_front());
                continue;
            end
            if (snapshot.sample_seq >
                cancel_record_q[record_idx].compare_snapshot_sample_seq) begin
                `uvm_fatal("LSQ_CANCEL_RECONCILE",
                           $sformatf("missing exact cancel target snapshot record=%0d target=%0d next=%0d",
                                     cancel_record_q[record_idx].cancel_record_id,
                                     cancel_record_q[record_idx].compare_snapshot_sample_seq,
                                     snapshot.sample_seq))
            end
            // 中文注释：先保存唯一精确目标，让后续 held 采样持续受检；
            // 合法的 Uncache 长等待只延后软件比较，不保留每拍历史。
            cancel_record_q[record_idx].observed_cancel_lq_count = snapshot.lq_cancel_count;
            cancel_record_q[record_idx].observed_cancel_sq_count = snapshot.sq_cancel_count;
            cancel_record_q[record_idx].target_snapshot_valid = 1'b1;
            cancel_held_baseline_valid = 1'b1;
            cancel_held_lq_count = snapshot.lq_cancel_count;
            cancel_held_sq_count = snapshot.sq_cancel_count;
            void'(cancel_snapshot_history_q.pop_front());
        end

        // 中文注释：最多扫描编译上限5条record，按原记录顺序比较一次。
        // 局部snapshot仅适配既有fault SQ helper，不重新发布monitor采样。
        foreach (cancel_record_q[record_idx]) begin
            memblock_sync_pkg::dispatch_raw_cancel_snapshot_t snapshot;

            if (!cancel_record_q[record_idx].valid ||
                !cancel_record_q[record_idx].redirect_anchor_valid ||
                cancel_record_q[record_idx].observed_valid) begin
                continue;
            end
            if (!cancel_record_q[record_idx].target_snapshot_valid ||
                !cancel_record_q[record_idx].software_count_finalized) begin
                break;
            end
            snapshot = memblock_sync_pkg::make_empty_raw_cancel_snapshot();
            snapshot.valid = 1'b1;
            snapshot.complete = 1'b1;
            snapshot.sample_seq = cancel_record_q[record_idx].compare_snapshot_sample_seq;
            snapshot.lq_cancel_count = cancel_record_q[record_idx].observed_cancel_lq_count;
            snapshot.sq_cancel_count = cancel_record_q[record_idx].observed_cancel_sq_count;
            resolve_fault_sq_candidate_from_snapshot(record_idx, snapshot);
            if (snapshot.lq_cancel_count !=
                    cancel_record_q[record_idx].software_cancel_lq_count ||
                snapshot.sq_cancel_count !=
                    cancel_record_q[record_idx].software_cancel_sq_count) begin
                `uvm_fatal("LSQ_CANCEL_RECONCILE",
                           $sformatf("cancel mismatch record=%0d epoch=%0d software=%0d/%0d dut=%0d/%0d",
                                     cancel_record_q[record_idx].cancel_record_id,
                                     cancel_record_q[record_idx].redirect_epoch,
                                     cancel_record_q[record_idx].software_cancel_lq_count,
                                     cancel_record_q[record_idx].software_cancel_sq_count,
                                     snapshot.lq_cancel_count,
                                     snapshot.sq_cancel_count))
            end
            cancel_record_q[record_idx].observed_valid = 1'b1;
            cancel_reconcile_match_count++;
            if (snapshot.lq_cancel_count != 0) begin
                cancel_reconcile_lq_nonzero_match_count++;
            end
            if (snapshot.sq_cancel_count != 0) begin
                cancel_reconcile_sq_nonzero_match_count++;
            end
            // 不回写 held baseline：较晚目标可能已先捕获，迟比较不能令其回退。
        end

        foreach (cancel_record_q[record_idx]) begin
            if (cancel_record_q[record_idx].valid &&
                cancel_record_q[record_idx].redirect_anchor_valid &&
                !cancel_record_q[record_idx].target_snapshot_valid &&
                latest_drained_cancel_sample_seq >
                    cancel_record_q[record_idx].deadline_sample_seq) begin
                `uvm_fatal("LSQ_CANCEL_RECONCILE",
                           $sformatf("cancel target deadline expired record=%0d deadline=%0d watermark=%0d",
                                     cancel_record_q[record_idx].cancel_record_id,
                                     cancel_record_q[record_idx].deadline_sample_seq,
                                     latest_drained_cancel_sample_seq))
            end
        end
        cleanup_completed_cancel_records();
    endfunction:service_cancel_reconcile
```
中文伪代码：本函数承担周期实际事实处理和最终比较的分阶段推进。先通过bind_redirect_anchors_to_cancel_records把真实monitor输入按FIFO绑定既有记录，随后逐记录检查原anchor到达期限和shadow恢复期限。读取本地快照队首，查询最早缺target的已锚定记录；没有该记录但还有未锚定记录时保留队列等待，否则调用check_cancel_baseline_snapshot检查当前取消水平未发生非法改变，再弹出快照。有目标记录时，早于target的采样仍经baseline检查并弹出，晚于target立即报告漏精确目标；恰好target则保存实际LQ/SQ数、置captured、更新后续held基准、弹出并继续处理，不等待finalized。

中文伪代码：接着按最多5条record顺序处理比较。跳过无效、无anchor或已比较记录；最早候选尚未captured或软件数未固定时只停止这个比较循环。对可比较记录，调用make_empty_raw_cancel_snapshot把局部适配对象完整清零，再填保存的真实target sample、实际LQ/SQ数和有效标志；该对象不发布raw queue。调用resolve_fault_sq_candidate_from_snapshot处理原故障SQ归属，其可能给最终软件SQ数补上故障项或确认正常出队。接着逐项比较实际与最终软件数，任一不等原fatal；相等才置observed并更新一次总匹配及非零侧统计。此阶段不再改baseline、不写捕获数、不pop周期历史。

中文伪代码：最后遍历所有已锚定但缺target的record；latest_drained水位超过其原deadline就fatal，与软件finalized无关。调用cleanup_completed_cancel_records按旧software_applied、observed、shadow及fault/owner约束回收完成队首，并由原聚合helper检查pending守恒。anchor绑定、baseline检查和cleanup均沿用原正式入口，没有新增采样或绕过检查。

### 4.1 子函数和调用链核对

| 调用者/对象 | 抽象职责 | 本轮影响及结论 |
|---|---|---|
| 主service_monitor_once | 统一收集事实、处理deq与窗口、再唯一reconcile | 调用排序未改；late deq仍先于finalize |
| bind_redirect_anchors_to_cancel_records | 真实anchor按FIFO绑定并推导R+3/deadline | 未改；严格sample顺序保证多record目标顺序 |
| check_cancel_baseline_snapshot | 非target采样必须等于最近目标水平 | 未改；captured后仍逐拍调用，非法跳变不会丢失 |
| resolve_fault_sq_candidate_from_snapshot | 软件数固定后区分故障SQ取消/正常deq | 未改；当前只读取snapshot.sq_cancel_count |
| cleanup_completed_cancel_records | 仅回收所有必要阶段完成的队首 | 未改；captured不能提前清记录 |
| has_pending_cancel_reconcile | 比较或shadow未完成时仍pending | 未改；仍以observed_valid决定，不用captured |
| apply_pending_lsq_cancels | 按软件取消数回退一次资源 | 未改；候选SQ未决时已有专门gate |
| owner窗口service | 在晚到deq/Uncache保护结束后固定软件数 | 未改；不增容量、不清mask、不缩短延迟 |

关键子函数的本次语义依赖如下。baseline helper首次要求0/0，之后任一非目标改变立即fatal；target允许更新held值，并不意味着其软件数已通过，最终必比较。fault SQ helper只在finalized后调用：候选实际SQ=普通数+1时按原逻辑加软件故障项及pending、解除映射并置待apply；等于普通数时进入等正常deq路径；其他差值拒绝。已正常SQ_DEQED分支只接受实际等于普通数，不重复增加取消。原fault_sq_candidate_snapshot_pending在候选未解析时阻止apply，因此捕获本身不会让未决故障资源提前回退。普通记录软件apply可继续早于observed，未新增全部依赖compare的gate。

cleanup要求软件已应用、观察比较通过且shadow恢复已消费，还要等待fault资源与owner窗口释放；新target bit不参与放宽。所有末尾清理只发生在两阶段遍历结束后，foreach期间不会自行移除record，索引稳定。被pin旧记录仍可在capture阶段跳过，让后续target推进；软件比较按record顺序停止，仍不阻止周期baseline消费。

## 5. 正确性、读取者及成本

独立rg搜索所有observed计数字段：生产读者仅诊断与本service局部适配，写者仅精确target捕获点；无需修改其他消费者。observed_valid写点仍唯一且在相等检查之后。diagnostic新增captured独立列，字段及格式参数一一对应，属于可观测性修改，无时序副作用。

多record例子：A target103保存2/1等待finalized，B target106保存0/0。104/105必须等2/1，107以后必须等0/0；A在更晚才比较时只读A的2/1，不会把全局基准回退。零target依靠新bit区分已保存，重复service跳过observed记录，统计不会重复。

deadline覆盖所有缺target记录，即使软件等待也不能无限容忍漏样。已有add_cancel_snapshot完整性、范围、sample严格递增和原14容量检查未改；原raw运输与最大5record也未改。每拍只扫描小有界record，周期队列正常即时消费，无主表全扫或新长期快照存储。实际responder暂停或不完整采样仍由现有transport/shadow/anchor合同检查，不借此修复伪造DUT事实。

## 6. Plan对齐检查与待验证项

对应plan：AI_DOC/plan/test_framework/plan/undo/memblock_cancel_target_capture_formal_plan_20261126.md。生产状态、两阶段顺序、唯一捕获、初始化局部适配、最终不改held、全部缺目标deadline及不变项逐项一致。

### 实现与Plan不一致项

未发现这两个生产文件与Plan的功能不一致。software专项及动态验收尚未完成，不能记作Plan全部完成。正式plan已补全文术语与末章差异说明；具体软件入口在本review按实际源码逐项展开。

### Plan未说明但Coding落实的细节

未发现额外生产功能；captured诊断列和中文注释是Plan已允许的观测同步，未改变控制逻辑。

后续必须完成：新增077软件子场景和独立CSV核验；fresh compile原seed1197866210原参数专项；原036其他原seed邻接；全部真实summary/results、日志及source/simv绑定；另行恢复计划独立审核。本报告未执行任何一项仿真，不能挪用静态标记为动态PASS。

## 7. 非本次修改的逻辑分析

已执行git status和git diff --check -- mem_ut AI_DOC，格式检查通过。本次功能源码diff为两个生产文件及一个soft专项文件，均已完整覆盖；soft专项补审见第8至11章。Buglist及basic CSV是主端缺陷/回归记录；正式plan为本实现依据；redirect_flow和旧W44 plan同步说明本次两阶段行为；新增soft CSV记录七项待执行场景。三个旧未跟踪公共上下文plan/review属于既有文档整理，未修改。无RTL、RM翻译或编译参数修改。

## 8. 完整软件专项审查及历史问题闭环

新增软件源码SHA256为`eaab9aa7fe7312414acfce09a0e8bea42aba35978cd3add5cdc30743f912b419`。独立比较HEAD原body，去掉七个新调用后与旧body逐字相等，原35场景顺序和gate保持。七行独立soft CSV可解析、名称唯一，实际入口及PASS标记对应。生产源SHA保持前文冻结值。这里仍只做静态检查，不采用作者自检替代正式编译和动态结果。

**已闭环审查项：**初版catcher误固定LSQ_CANCEL_RECONCILE，无法捕获真实ID为LSQ_CANCEL的held错误。现主端已显式传expected_id：held用LSQ_CANCEL，missing/mismatch用LSQ_CANCEL_RECONCILE。仍同时匹配severity、ID、完整message，局部只安装一次，生产报告未改。静态阻塞解除；最终复核时主端已重新冻结新source，新源仍须fresh compile和动态验证。

### 8.1 新软件调用顺序与职责

原body完成原35项中的前34项后，依次执行延迟100拍、多record、missing、held、mismatch、fault取消、fault出队，最后执行原global_stop_raw_drain。每个新增场景调用reset_cancel_target_fixture恢复公共data与LSQ/handler；测试helper仅位于soft类，不进入公共生产service或真实DUT驱动。

| 对象 | 输入与抽象职责 | 输出及边界 |
|---|---|---|
| fixture | 七项软件场景的隔离状态 | 人工record/sample不发布monitor，不推进真实DUT水位 |
| catcher | 单次负例的指定severity/ID/完整原因 | 未匹配继续THROW；捕获后场景reset |
| soft CSV | 七项可独立判定场景清单 | 当前待执行，不能记动态PASS |

### 8.2 reset_cancel_target_fixture

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq/soft_test/soft_test_memblock_pending_mmio_directed_sequence.sv`。

抽象功能描述：各子场景开始/结束时重建公共data及LSQ/handler的隔离状态，不更改真实DUT捕获gate。

```systemverilog
task soft_test_memblock_pending_mmio_directed_sequence::reset_cancel_target_fixture();
    reset_directed_owner_state();
    build_store_table();
endtask:reset_cancel_target_fixture
```
中文伪代码：本入口承担场景隔离。先调用reset_directed_owner_state重置LSQ模型、commit handler运行态、adapter CBO上下文及原Uncache生命周期；再调用build_store_table经原manual import重建两Store并重置公共data。返回后人工record、history、统计和fault状态不从上一负例残留。相邻构造helper只在soft类使用。

### 8.3 add_cancel_target_record

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq/soft_test/soft_test_memblock_pending_mmio_directed_sequence.sv`。

抽象功能描述：由软件场景构造已anchor、shadow已完成而软件数未固定的一条小有界record，保持pending聚合一致。

```systemverilog
function void soft_test_memblock_pending_mmio_directed_sequence::add_cancel_target_record(
    input int unsigned record_id, input longint unsigned target_sample,
    input int unsigned lq_count, input int unsigned sq_count);
    memblock_cancel_reconcile_t record;

    record = '{default:'0};
    record.valid = 1'b1;
    record.redirect_epoch = record_id;
    record.cancel_record_id = record_id;
    record.redirect_anchor_valid = 1'b1;
    record.redirect_sample_seq = target_sample - MEMBLOCK_CANCEL_SNAPSHOT_OBSERVE_LATENCY;
    record.dut_cancel_update_sample_seq = target_sample - 1;
    record.compare_snapshot_sample_seq = target_sample;
    record.deadline_sample_seq = target_sample + 1;
    record.active_scan_done = 1'b1;
    record.shadow_restore_consumed = 1'b1;
    record.shadow_restore_sample_seq = target_sample;
    record.software_cancel_lq_count = lq_count;
    record.software_cancel_sq_count = sq_count;
    data.cancel_record_q.push_back(record);
    data.pending_lq_cancel_count += lq_count;
    data.pending_sq_cancel_count += sq_count;
    data.check_cancel_record_capacity();
    data.check_cancel_pending_aggregate();
endfunction:add_cancel_target_record
```
中文伪代码：先全零初始化record，再设置有效身份、人工R/target/deadline及已完成active scan/shadow条件，写软件LQ/SQ期望。将record入队，同时把相同软件数累加pending，随后调用原record容量检查及pending聚合守恒检查；这些检查只验证构造一致性。captured、observed、finalized、applied保留零。

### 8.4 add_cancel_target_sample

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq/soft_test/soft_test_memblock_pending_mmio_directed_sequence.sv`。

抽象功能描述：由软件场景把逻辑采样送入正式add_cancel_snapshot以执行真实捕获算法，不发布DUT事实。

```systemverilog
function void soft_test_memblock_pending_mmio_directed_sequence::add_cancel_target_sample(
    input longint unsigned sample_seq,
    input int unsigned lq_count, input int unsigned sq_count);
    memblock_sync_pkg::dispatch_raw_cancel_snapshot_t snapshot;

    snapshot = memblock_sync_pkg::make_empty_raw_cancel_snapshot();
    snapshot.valid = 1'b1;
    snapshot.complete = 1'b1;
    snapshot.sample_seq = sample_seq;
    snapshot.lq_cancel_count = lq_count;
    snapshot.sq_cancel_count = sq_count;
    data.add_cancel_snapshot(snapshot);
endfunction:add_cancel_target_sample
```
中文伪代码：调用既有empty helper初始化完整结构，填有效、完整、sample及实际LQ/SQ数，再交正式add_cancel_snapshot；该入口执行sample完整性、范围、递增和历史容量检查并入队。调用者随后显式service，不能把此人工数当真实monitor水位。

### 8.5 expect_cancel_target_fatal

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq/soft_test/soft_test_memblock_pending_mmio_directed_sequence.sv`。

抽象功能描述：单次包围正式service，验证所需负向分支确实报告指定错误，其他错误必须正常抛出。

```systemverilog
function void soft_test_memblock_pending_mmio_directed_sequence::expect_cancel_target_fatal(
    input string report_id, input string message_text);
    memblock_cancel_target_expected_fatal_catcher catcher;

    catcher = new(report_id, message_text);
    uvm_report_cb::add(null, catcher);
    data.service_cancel_reconcile();
    uvm_report_cb::delete(null, catcher);
    if (catcher.caught_count != 1) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("cancel target expected exactly one fatal, caught=%0d reason=%s",
                             catcher.caught_count, message_text))
    end
endfunction:expect_cancel_target_fatal
```
中文伪代码：按report_id及完整message建立catcher，局部注册后只调用一次service_cancel_reconcile，随即卸载。捕获数必须恰为1，否则报fixture fatal；外部场景随后reset清理caught fatal之后可能继续执行的中间状态。当前修订明确接收report_id和完整message，其他错误仍抛出。

### 8.6 run_cancel_target_delayed_compare_scenario

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq/soft_test/soft_test_memblock_pending_mmio_directed_sequence.sv`。

抽象功能描述：验证目标已捕获后长达100sample等待不会积压，finalized后仅记账一次。

```systemverilog
task soft_test_memblock_pending_mmio_directed_sequence::run_cancel_target_delayed_compare_scenario();
    reset_cancel_target_fixture();
    add_cancel_target_record(1, 10, 2, 1);
    for (longint unsigned sample_seq = 10; sample_seq <= 110; sample_seq++) begin
        add_cancel_target_sample(sample_seq, 2, 1);
        data.service_cancel_reconcile();
        if (data.cancel_snapshot_history_q.size() != 0 ||
            !data.cancel_record_q[0].target_snapshot_valid ||
            data.cancel_record_q[0].observed_valid ||
            !data.has_pending_cancel_reconcile() ||
            data.cancel_reconcile_match_count != 0) begin
            `uvm_fatal(get_type_name(), "delayed cancel target accumulated or compared too early")
        end
    end
    data.cancel_record_q[0].software_count_finalized = 1'b1;
    data.service_cancel_reconcile();
    data.service_cancel_reconcile();
    if (!data.cancel_record_q[0].observed_valid ||
        data.cancel_reconcile_match_count != 1 ||
        data.cancel_reconcile_lq_nonzero_match_count != 1 ||
        data.cancel_reconcile_sq_nonzero_match_count != 1) begin
        `uvm_fatal(get_type_name(), "delayed cancel target did not compare exactly once")
    end
    `uvm_info("CANCEL_TARGET_SOFT", "cancel_target_delayed_100_samples PASS", UVM_LOW)
    reset_cancel_target_fixture();
endtask:run_cancel_target_delayed_compare_scenario
```
中文伪代码：重置fixture并建target10、软件2/1记录。sample10至110每次正式add与service后检查history空、captured真、observed假、pending仍真且匹配数零。将finalized置真，再连续两次service，核对observed和三类匹配数恰1；输出独立标记后reset。本场景没有调用资源apply，不声称真实资源已经释放；故障两场景另测正式apply及cleanup。

### 8.7 run_cancel_target_multi_record_scenario

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq/soft_test/soft_test_memblock_pending_mmio_directed_sequence.sv`。

抽象功能描述：验证后目标可先保存、前记录延迟比较不会回退全局held基准，同时比较保留FIFO顺序。

```systemverilog
task soft_test_memblock_pending_mmio_directed_sequence::run_cancel_target_multi_record_scenario();
    reset_cancel_target_fixture();
    add_cancel_target_record(1, 10, 2, 1);
    add_cancel_target_record(2, 12, 0, 0);
    add_cancel_target_sample(10, 2, 1);
    data.service_cancel_reconcile();
    add_cancel_target_sample(11, 2, 1);
    data.service_cancel_reconcile();
    data.cancel_record_q[1].software_count_finalized = 1'b1;
    add_cancel_target_sample(12, 0, 0);
    data.service_cancel_reconcile();
    if (!data.cancel_record_q[0].target_snapshot_valid ||
        !data.cancel_record_q[1].target_snapshot_valid ||
        data.cancel_record_q[0].observed_valid || data.cancel_record_q[1].observed_valid ||
        data.cancel_held_lq_count != 0 || data.cancel_held_sq_count != 0) begin
        `uvm_fatal(get_type_name(), "multi-record capture or FIFO compare order changed")
    end
    data.cancel_record_q[0].software_count_finalized = 1'b1;
    data.service_cancel_reconcile();
    add_cancel_target_sample(13, 0, 0);
    data.service_cancel_reconcile();
    if (!data.cancel_record_q[0].observed_valid || !data.cancel_record_q[1].observed_valid ||
        data.cancel_snapshot_history_q.size() != 0 || data.cancel_reconcile_match_count != 2 ||
        data.cancel_reconcile_lq_nonzero_match_count != 1 ||
        data.cancel_reconcile_sq_nonzero_match_count != 1 ||
        data.cancel_held_lq_count != 0 || data.cancel_held_sq_count != 0) begin
        `uvm_fatal(get_type_name(), "late compare overwrote newer held baseline or repeated statistics")
    end
    `uvm_info("CANCEL_TARGET_SOFT", "cancel_target_multi_record PASS", UVM_LOW)
    reset_cancel_target_fixture();
endtask:run_cancel_target_multi_record_scenario
```
中文伪代码：重置后建A target10软件2/1、B target12软件0/0。10与11每次add/service，B先finalized再送12的0/0；两target都须captured而都尚未observed，全局held为0/0。A finalized后service按序比较，再送13的0/0检查基准未退、history空、匹配总数2且非零侧各1；最后标记并reset。

### 8.8 run_cancel_target_missing_scenario

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq/soft_test/soft_test_memblock_pending_mmio_directed_sequence.sv`。

抽象功能描述：验证软件数未固定也不能容忍漏掉精确target。

```systemverilog
task soft_test_memblock_pending_mmio_directed_sequence::run_cancel_target_missing_scenario();
    reset_cancel_target_fixture();
    add_cancel_target_record(1, 10, 0, 0);
    add_cancel_target_sample(11, 0, 0);
    expect_cancel_target_fatal("LSQ_CANCEL_RECONCILE", "missing exact cancel target snapshot record=1 target=10 next=11");
    reset_cancel_target_fixture();
    `uvm_info("CANCEL_TARGET_SOFT", "cancel_target_missing_exact PASS", UVM_LOW)
endtask:run_cancel_target_missing_scenario
```
中文伪代码：重置建target10零记录，仅送sample11，再一次service预期missing exact target完整原因。catcher检查一次后立刻reset，输出本子场景标记。未使用较晚值替代目标。

### 8.9 run_cancel_target_held_change_scenario

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq/soft_test/soft_test_memblock_pending_mmio_directed_sequence.sv`。

抽象功能描述：验证保存目标后仍逐sample拒绝非target计数跳变。

```systemverilog
task soft_test_memblock_pending_mmio_directed_sequence::run_cancel_target_held_change_scenario();
    reset_cancel_target_fixture();
    add_cancel_target_record(1, 10, 1, 1);
    add_cancel_target_sample(10, 1, 1);
    data.service_cancel_reconcile();
    add_cancel_target_sample(11, 1, 0);
    expect_cancel_target_fatal("LSQ_CANCEL",
        "cancel held level changed outside target sample=11 baseline=1/1 observed=1/0");
    reset_cancel_target_fixture();
    `uvm_info("CANCEL_TARGET_SOFT", "cancel_target_held_change_rejected PASS", UVM_LOW)
endtask:run_cancel_target_held_change_scenario
```
中文伪代码：重置建目标1/1并送target10，经service保存；再送11的1/0，单次service应通过正式baseline检查报告held changed。catcher现在显式传LSQ_CANCEL，精确捕获一次即reset并输出标记。

### 8.10 run_cancel_target_mismatch_scenario

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq/soft_test/soft_test_memblock_pending_mmio_directed_sequence.sv`。

抽象功能描述：验证保存实际数不等于通过；最终软件期望不同仍报告原mismatch。

```systemverilog
task soft_test_memblock_pending_mmio_directed_sequence::run_cancel_target_mismatch_scenario();
    reset_cancel_target_fixture();
    add_cancel_target_record(1, 10, 0, 0);
    add_cancel_target_sample(10, 1, 0);
    data.service_cancel_reconcile();
    data.cancel_record_q[0].software_count_finalized = 1'b1;
    expect_cancel_target_fatal("LSQ_CANCEL_RECONCILE", "cancel mismatch record=1 epoch=1 software=0/0 dut=1/0");
    reset_cancel_target_fixture();
    `uvm_info("CANCEL_TARGET_SOFT", "cancel_target_final_mismatch PASS", UVM_LOW)
endtask:run_cancel_target_mismatch_scenario
```
中文伪代码：重置建软件0/0，送target10实际1/0并service保存；随后finalized，再一次service预期software0/0与dut1/0不匹配完整原因，捕获一次后reset并标记。该分支不得提前置observed或静默用实际数改软件数。

### 8.11 run_cancel_target_fault_sq_cancel_scenario

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq/soft_test/soft_test_memblock_pending_mmio_directed_sequence.sv`。

抽象功能描述：利用正式SQ分配和取消apply入口验证故障尾SQ实际+1归属，captured本身不释放候选或资源。

```systemverilog
task soft_test_memblock_pending_mmio_directed_sequence::run_cancel_target_fault_sq_cancel_scenario();
    memblock_lsqenq_dispatch_base_sequence enq;
    int unsigned allocated_free;

    reset_cancel_target_fixture();
    admit_lsq_and_route_issue();
    add_cancel_target_record(1, 10, 0, 0);
    // 取消从SQ尾回退，选UID1尾项；另一子场景的正常deq使用UID0队首。
    data.arm_fault_redirect_resource_candidate(1, 1, 1);
    enq = memblock_lsqenq_dispatch_base_sequence::type_id::create("cancel_target_fault_cancel_enq");
    allocated_free = lsq_ctrl.sq_free_count;
    add_cancel_target_sample(10, 0, 1);
    data.service_cancel_reconcile();
    enq.apply_pending_lsq_cancels();
    data.cancel_record_q[0].software_count_finalized = 1'b1;
    enq.apply_pending_lsq_cancels();
    if (data.cancel_record_q[0].software_applied ||
        data.cancel_record_q[0].observed_valid ||
        !data.get_status(1).active_sq_mapped ||
        lsq_ctrl.sq_free_count != allocated_free ||
        !data.fault_sq_candidate_snapshot_pending(1) ||
        !data.has_pending_cancel_reconcile() ||
        data.fault_redirect_resource_terminal_ready(1)) begin
        `uvm_fatal(get_type_name(), "fault SQ capture released apply/candidate gate before attribution")
    end
    data.service_cancel_reconcile();
    if (!data.cancel_record_q[0].observed_valid ||
        data.cancel_record_q[0].software_cancel_sq_count != 1 ||
        data.pending_sq_cancel_count != 1 || data.get_status(1).active_sq_mapped ||
        data.fault_redirect_resource.disposition !=
            MEMBLOCK_FAULT_LSQ_DISPOSITION_CANCEL_APPLIED_WAIT_RECORD_APPLY ||
        data.fault_redirect_resource_terminal_ready(1) ||
        lsq_ctrl.sq_free_count != allocated_free) begin
        `uvm_fatal(get_type_name(), "saved fault SQ target did not attribute exactly one cancel")
    end
    enq.apply_pending_lsq_cancels();
    data.service_cancel_reconcile();
    if (!data.cancel_record_q[0].software_applied ||
        data.pending_sq_cancel_count != 0 ||
        lsq_ctrl.sq_free_count != allocated_free + 1 ||
        !data.fault_redirect_resource_terminal_ready(1) ||
        data.cancel_reconcile_match_count != 1) begin
        `uvm_fatal(get_type_name(), "fault SQ attributed cancel did not apply exactly once")
    end
    data.complete_fault_redirect_resource(1);
    data.service_cancel_reconcile();
    if (data.cancel_record_q.size() != 0) begin
        `uvm_fatal(get_type_name(), "fault SQ cancel record survived resource completion")
    end
    `uvm_info("CANCEL_TARGET_SOFT", "cancel_target_fault_sq_cancel PASS", UVM_LOW)
    reset_cancel_target_fixture();
endtask:run_cancel_target_fault_sq_cancel_scenario
```
中文伪代码：重建并正式admit两Store，建零软件record并对尾UID1 arm候选。送target实际0/1保存；分别在未finalized及刚finalized尚未resolve前尝试正式apply，核对mapped、free、candidate、pending及terminal条件保持。service通过原fault helper归属一次取消，软件SQ/pending变1、映射解除、disposition待apply，资源free仍未增加；正式apply回退尾一项并清pending、置applied和terminal-ready，再service确认统计1。complete_fault_redirect_resource正式清资源后再service，record必须被cleanup回收；输出标记并reset。

### 8.12 run_cancel_target_fault_sq_deq_scenario

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq/soft_test/soft_test_memblock_pending_mmio_directed_sequence.sv`。

抽象功能描述：利用正式队首deq入口验证故障SQ已正常回收时不再添加取消项或重复释放。

```systemverilog
task soft_test_memblock_pending_mmio_directed_sequence::run_cancel_target_fault_sq_deq_scenario();
    memblock_lsqenq_dispatch_base_sequence enq;
    int unsigned allocated_free;

    reset_cancel_target_fixture();
    admit_lsq_and_route_issue();
    add_cancel_target_record(1, 10, 0, 0);
    data.arm_fault_redirect_resource_candidate(0, 1, 1);
    allocated_free = lsq_ctrl.sq_free_count;
    commit_handler.apply_dut_sq_deq_count_only(1);
    if (data.get_status(0).active_sq_mapped ||
        data.fault_redirect_resource.disposition != MEMBLOCK_FAULT_LSQ_DISPOSITION_SQ_DEQED ||
        lsq_ctrl.sq_free_count != allocated_free + 1) begin
        `uvm_fatal(get_type_name(), "fault SQ deq fixture did not use the normal release path")
    end
    add_cancel_target_sample(10, 0, 0);
    data.service_cancel_reconcile();
    data.cancel_record_q[0].software_count_finalized = 1'b1;
    data.service_cancel_reconcile();
    enq = memblock_lsqenq_dispatch_base_sequence::type_id::create("cancel_target_fault_deq_enq");
    enq.apply_pending_lsq_cancels();
    if (!data.cancel_record_q[0].observed_valid || !data.cancel_record_q[0].software_applied ||
        data.cancel_record_q[0].software_cancel_sq_count != 0 ||
        data.pending_sq_cancel_count != 0 || lsq_ctrl.sq_free_count != allocated_free + 1 ||
        data.fault_redirect_resource.disposition != MEMBLOCK_FAULT_LSQ_DISPOSITION_SQ_DEQED ||
        data.cancel_reconcile_match_count != 1) begin
        `uvm_fatal(get_type_name(), "fault SQ deq target caused duplicate cancel or wrong disposition")
    end
    data.complete_fault_redirect_resource(0);
    data.service_cancel_reconcile();
    if (data.cancel_record_q.size() != 0) begin
        `uvm_fatal(get_type_name(), "fault SQ deq record survived resource completion")
    end
    `uvm_info("CANCEL_TARGET_SOFT", "cancel_target_fault_sq_deq PASS", UVM_LOW)
    reset_cancel_target_fixture();
endtask:run_cancel_target_fault_sq_deq_scenario
```
中文伪代码：重建并admit两Store，建零record对UID0 arm候选。正式apply_dut_sq_deq_count_only释放队首并置SQ_DEQED，free增加1、映射解除；送target0/0保存，finalized后service走已deq归属并比较，正式零数apply不能再释放。核对observed/applied、软件/pending零、free只增1、disposition仍SQ_DEQED且统计1；complete资源后service需cleanup队列为空，再标记并reset。

### 8.13 新catcher判定

源码位置：同soft文件，memblock_cancel_target_expected_fatal_catcher::catch。抽象功能描述：UVM报告回调只识别本次预期负例，向框架返回捕获或继续抛出，不修改生产报告。

```systemverilog
    virtual function action_e catch();
        if (get_severity() == UVM_FATAL &&
            get_id() == expected_id &&
            get_message() == expected_message) begin
            caught_count++;
            return CAUGHT;
        end
        return THROW;
    endfunction:catch
```
中文伪代码：构造函数保存调用者给定的expected_id及完整expected_message，helper把两个参数传入；只有FATAL、ID相等及完整消息相等才增加caught_count并返回CAUGHT，否则THROW。held与另两个负例分别显式使用真实生产ID，生产错误报告未改。

## 9. 正式plan、flow与完整性复核

正式plan已补充captured等术语及最后“与初步plan差异说明”；功能顺序与生产实现一致。redirect_flow新增目标保存阶段、软件数固定后比较、不得迟比较回写held及缺目标独立deadline，和真实源相符；取消apply仍使用软件数，raw搬运前后两次但最终reconcile唯一。旧历史W44方案应保留历史性质说明，不能当成此次已完成验收。文档修改不涉及RTL知识库。

### 实现与 Plan 不一致项（追加soft）

初版held负例ID遗漏已修正为显式参数，源码及伪代码见对应负例和8.13。当前实现与Plan一致，无剩余功能不一致；动态仍待实际执行。

### Plan 未说明但 Coding 落实的细节（追加soft）

为复用正式apply及deq，fault取消选两Store尾UID1、fault正常deq选头UID0，使软件指针与资源身份一致。该场景构造是必要fixture工程细节，未制造真实DUT事件；源和伪代码见对应两节。负例fatal被捕获后正式函数可能继续执行，因此每个负例马上reset；这与计划隔离要求一致，不新增生产恢复行为。

## 10. 当前git status归类与剩余验证

三个有逻辑变更源码均已覆盖：common_data_transaction、memblock_dispatch_types及soft pending-MMIO。新增soft CSV七项已独立核对。Buglist和basic CSV为缺陷/回归计账；flow及W44历史plan注记为本实现文档同步；三个旧未跟踪公共上下文文档保持原样。没有RTL、真实激励参数、容量或filelist修改。本报告是允许写入review文档的独立工作，不改生产冻结源。catcher修正已核对；尚需主端对新源fresh compile、077动态、原seed及其他邻接及恢复计划终审；结果不提前预判。

## 11. ID修正后完整静态结论

**FAILURE036_CAPTURE_IMPLEMENTATION_REVIEW_PASS**。

独立核对新catcher的声明、定义、构造函数和三个显式ID调用一致，保持精确匹配及一次捕获检查，未改变生产报告。生产两文件未变；七soft场景及原35场景、CSV/flow已覆盖，当前完整实现未发现静态blocker。

本标记绑定当前完整700项生产编译输入SHA256：`6db9435d8d263bf8c1ec97a59e19abd73c5f4bb74ddabc8e328a1104233074e6`。soft源码SHA256：`eaab9aa7fe7312414acfce09a0e8bea42aba35978cd3add5cdc30743f912b419`。两生产文件SHA沿用第2章，未变化。

最终复核时主端failure036_capture_final_source.json已更新为本章新source，重新计算700项编译输入与该冻结值一致；fresh compile及动态结果仍由主端另行核验。旧源及旧未完成结果已按主端说明保留superseded记录，不能证明新源。当前只读计算摘要，未替主端更改冻结文件或执行EDA。077、原seed及邻接动态由另一独立审计处理；此标记不代表动态PASS。历史阻塞报告保留，以本章静态解除为准。
