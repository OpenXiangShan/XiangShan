# Redirect 与 LSQ Cancel Reconcile Flow

本文描述当前 V2 memblock 测试框架从 DUT `memoryViolation` 产生 redirect，到真实驱动
`io_redirect_*`、清理旧动态实例、回退软件 LSQ reservation，并把软件 cancel 数量与 DUT
`lqCancelCnt/sqCancelCnt` 逐 redirect epoch 对账的完整调用链。

权威源码：

- `mem_ut/ver/ut/memblock/seq/base_seq_help/dispatch_monitor_event_adapter.sv`
- `mem_ut/ver/ut/memblock/seq/base_seq_help/dispatch_monitor_batch_handler.sv`
- `mem_ut/ver/ut/memblock/seq/base_seq_help/exception_redirect_replay_handler.sv`
- `mem_ut/ver/ut/memblock/seq/base_seq_help/common_data_transaction.sv`
- `mem_ut/ver/ut/memblock/seq/base_seq/memblock_redirect_dispatch_base_sequence.sv`
- `mem_ut/ver/ut/memblock/seq/base_seq/memblock_lsqenq_dispatch_base_sequence.sv`
- `mem_ut/ver/ut/memblock/agent/redirect_agent_agent/src/redirect_agent_agent_monitor.sv`
- `mem_ut/ver/ut/memblock/agent/io_mem_to_ooo_ctrl_agent_agent/src/io_mem_to_ooo_ctrl_agent_agent_monitor.sv`
- `mem_ut/ver/ut/memblock/common/memblock_common/src/memblock_sync_pkg.sv`

IQ feedback/replay 的专项边界见
[`iq_feedback_replay_v2_flow.md`](iq_feedback_replay_v2_flow.md)。

## 1. Flow 边界与术语

### 1.1 术语与抽象功能说明

| 英文术语 | 当前 flow 中的中文含义 | 代码对象/状态落点 | 示例 |
|---|---|---|---|
| `semantic batch` | 同一采样拍的 writeback、IQ feedback 和 memoryViolation 统一仲裁集合 | `collect_monitor_event_batch()`、`dispatch_monitor_batch_handler` | redirect-first 决定同批 normal event 是否允许落状态 |
| `redirect epoch` | 每次 `request_redirect_flush()` 递增的恢复代次 | `memblock_sync_pkg::dispatch_flush_epoch` | 被 flush uid 的 software cancel 归入该 epoch |
| `reservation token` | 某 uid 一次真实 LSQ launch 的动态实例凭证 | `lsq_reservation_launch_epoch`、`lsq_reservation_sample_seq` | redirect scan 只统计已成为 `DUT_VISIBLE` 的 mapping |
| `DUT sample sequence` | 多个 monitor/sequence 对同一仿真采样时刻共享的单调序号 | `wait_for_l2tlb_sample_anchor($time, sample_seq)` | reservation、redirect anchor 和 cancel snapshot 使用同一时序坐标 |
| `redirect anchor` | `io_redirect_*` 真正被 monitor 采样到的 payload 和 sample 序号 | `dispatch_raw_redirect_anchor_t`、`raw_redirect_anchor_q` | 只锚定时序，不形成第二个 recovery event |
| `cancel snapshot` | ctrl monitor 每个 sample 保存的 `lqCancelCnt/sqCancelCnt` 电平 | `dispatch_raw_cancel_snapshot_t`、`raw_cancel_snapshot_q` | 两个 count 都为 0 时也必须保存 |
| `cancel record` | 一个 redirect epoch 的 software cancel、资源回退和 DUT observed 对账生命周期 | `memblock_lsq_cancel_record_t`、`cancel_record_q` | `software_applied` 与 `observed_valid` 都成立后才删除 |
| `active mapping` | 当前动态实例拥有的 ROB/LQ/SQ key 到 uid 映射 | `uid_by_active_rob`、`uid_by_lq`、`uid_by_sq` | redirect scan 在清 map 前登记 software cancel |
| `observed cancel` | DUT 在目标 sample 输出的 cancel 数量 | `observed_cancel_lq_count/sq_count` | 只核对，不再次调用 `cancel_lq/cancel_sq` |
| `target captured` | 精确目标已经保存，软件取消数仍可等待晚到出队 | `target_snapshot_valid` | 已保存目标后继续逐拍检查 held，`observed_valid` 仍须等最终比较通过 |
| `later-split owner` | 跨页 Load 后续拆分请求的 UID/动态代次/翻译 token 记录 | `later_split_tlb_record_by_uid` | redirect 后旧 response 仍持有原对象句柄，必须显式标记取消 |
| `deleted owner window` | redirect删除前保存的LSQ位置及旧实例身份的临时窗口 | `redirect_deleted_*_owner_by_key` | 晚到deq扣减本记录暂定取消量 |
| `redirect intent / accepted ack` | 待公共仲裁的请求及其批准通知；通知不等于真实输入 | `submit_redirect_intent()`、accepted map | UID0定向请求只提交一次，并消费自己的通知 |
| `backend frame` | LSQ控制和redirect的共同运输单元 | `memblock_backend_cycle_scheduler` | 双worker就绪后才建立记录并批准 |
| `deferred FIFO` | 等待完整LQ/SQ联合应用的ctrl事实队列 | `deferred_raw_ctrl_q` | 旧store等待STD时保留，不要求它阻塞无关取消记录 |
| `RAR / NACK` | Load-after-Load 恢复与 Uncache 拒绝后重试；完整来源保存在 `rollback_subtype` | `MEMBLOCK_ROLLBACK_SUBTYPE_UNCACHE_NACK` | 同一 Load 先请求 RAR，后因槽不足请求 NACK |
| `flushAfter / flushSelf` | 仅冲刷年轻项与包含自身的冲刷；按公共 helper 的有效范围判断 | `rob_order_util::rob_need_flush()` | After 不能覆盖同 ROB 的 Self；VLS 的有效范围也由该 helper 处理 |
| `dynamic epoch` | UID 当前这一次执行的身份；不同于 redirect 恢复批次 | `status.dynamic_epoch`、event 中冻结的同名字段 | 重发后旧代 NACK 不能作用于新代 |
| `reserved / published` | 已选但可撤销的恢复事件，与 release 的 `committed` 最终发布状态 | `backend_reserved_redirect`、`backend_release_by_id` | 未发布帧可取消重建；最终发布后不得原位改范围 |
| `internal intent / waiter / retire` | 无外部等待者的 memory violation 请求，及其生命周期回收 | `retire_redirect_intent()` | 旧内部请求直接回收，不留下无人消费的 canceled 通知 |
| `worker / ready / finished` | 两个 agent 的运输执行者、就绪和结束回执 | release 的双侧位域 | canceled 后双方 finished 才释放旧帧 |
| `boost` | 已获准 NACK 的一次性 Uncache 重发优先级 | `apply_uncache_retry_boost()` | 等待和取消的候选不能提前提权 |
| `UID / ROB key / VLS / legacy` | 主表编号、完整硬件重排序标识、向量访存及旧互斥运输模式 | event 的 UID/ROB、`is_vls_exception`、`backend_cycle_mode` | 相同 ROB value 但 flag 不同不是同 key；legacy 不与 backend 争抢端口 |

本 flow 的 recovery 来源仍是 DUT output `memoryViolation`。redirect agent monitor 采样的是测试框架
已经驱动到 DUT input 的 `io_redirect_*`，它只产生独立 timing anchor，不能再次进入
`exception_event_q`。

### 1.2 职责边界

- `dispatch_monitor_batch_handler`：拥有同一 semantic batch 的 redirect-first 仲裁。
- `exception_redirect_replay_handler`：拥有 active redirect 的建立与推进。
- `common_data_transaction::cancel_record_q`：逐 epoch 保存 cancel 生命周期事实。
- `memblock_lsqenq_dispatch_base_sequence::apply_pending_lsq_cancels()`：唯一执行软件
  LSQ pointer/free-count 回退。
- `service_lsq_timing_reconcile()`：每个 dispatch service tick 唯一调用一次，只比较 software count 与 DUT observed count，不释放资源，不修改
  pass/fail/terminal。

## 2. 函数调用 Flow 图

```mermaid
flowchart TD
    A[memblock_main_dispatch_auto_build_main_table_base_sequence::service_monitor_once] --> B[drain_lsq_timing_sidebands]
    B --> B1[pop_raw_cancel_snapshot / pop_raw_redirect_anchor]
    B1 --> B2[add_cancel_snapshot / add_redirect_anchor]
    B2 --> B3[first drain complete]
    A --> C[collect_monitor_event_batch]
    C --> D[collect_ctrl_redirect_events_batch]
    D --> E[pop_raw_ctrl into deferred_ctrl]
    E --> F[convert_raw_memory_violation]
    F --> G[dispatch_monitor_batch_handler::process_monitor_event_batch]
    G --> H[select_oldest_redirect]
    H --> H1[redirect_event_is_older: ROB年龄 / 同ROB有效范围 / 同self NACK来源]
    H1 --> I[push_feedback_event -> exception_event_q]
    G --> J[apply_raw_ctrl_deq after semantic batch]
    J --> AA2[deferred_ctrl_blocks_deleted_owner_window after full-raw apply]
    AA2 --> AA3[service_redirect_deleted_owner_window at expiry]
    AA3 --> SF[finalize_pending_store_faults]
    SF --> K[exception_redirect_replay_task]
    K --> L[process_pending_events]
    L --> M[service_ptw_wait_replay and advance_active_redirect]
    M --> N{active redirect remains after advance?}
    N -->|yes| V{drive done and cancel_redirect_scan_ready?}
    N -->|no| N1[memory_violation_event_is_current and control reset filter]
    N1 --> O[select oldest queued redirect]
    V -->|no| L0[second drain_lsq_timing_sidebands]
    V -->|yes| W[apply_redirect_flush]
    W --> X[apply_redirect_flush_range]
    X --> Z[commit_uid_for_redirect_reissue]
    Z --> Y[commit_capture_redirect_deleted_owner_for_redirect_range and commit_note_lsq_cancel_for_redirect_range]
    X --> AA0{saved deleted owners?}
    AA0 -->|no| AA[finalize software count]
    AA0 -->|yes| AA1[open deleted-owner window]
    AA1 --> AA3
    AA3 -->|no related deferred deq| AA
    AA --> AB[apply_pending_lsq_cancels once]
    Y --> AF[rollback admission and reissue]
    AF --> O
    O --> O1{oldest redirect found?}
    O1 -->|no| L0
    O1 -->|yes| O2{backend_cycle_mode?}
    O2 -->|yes| O3[backend_reserved_redirect]
    O3 -->|same main service later stage| O4[build_cycle_frame -> service_frame_publish]
    O4 --> O5{committed / current eligibility?}
    O5 -->|already committed| O6[keep frame immutable; late event waits]
    O5 -->|invalid unpublished| O7[cancel; wait both finished; rebuild]
    O7 -. next service after completion .-> O4
    O6 --> L0
    O5 -->|eligible and both ready| P[request_redirect_flush]
    O2 -->|legacy| P
    P --> P1[create per-epoch cancel_record]
    P1 --> Q0{backend_cycle_mode?}
    Q0 -->|yes| Q1[approve common frame -> two workers drive]
    Q0 -->|legacy| Q[push_redirect_drive -> pending_redirect_drive_q]
    Q --> L0
    Q1 --> L0
    Q1 --> U1
    Q -. background responder .-> R[memblock_redirect_dispatch_base_sequence::body]
    R --> S[try_pop_redirect_drive]
    S --> T[drive_redirect_payload]
    T --> U[mark_redirect_drive_done]
    T --> U1[redirect monitor pushes raw_redirect_anchor]
    U1 -. same or later service tick .-> B1
    L0 --> L1[service_lsq_timing_reconcile once per service tick]
    L1 --> AC[compare exact target snapshot]
    AB --> AD{software_applied and observed_valid}
    AC --> AD
    AD --> AE0{deleted-owner window and fault resource references cleared?}
    AE0 -->|yes| AE[cleanup_completed_cancel_records]
```

### 2.1 函数调用 Flow 图整体文字伪代码

```text
1. 每个DUT sample的时序事实采集：
   ctrl monitor始终保存lqCancelCnt/sqCancelCnt和sample_seq，零值也进入raw_cancel_snapshot_q；
   redirect monitor仅在io_redirect_valid被采样时保存payload和sample_seq到raw_redirect_anchor_q；
   两条sideband不进入semantic raw ctrl batch，也不直接修改状态表。

2. memoryViolation语义仲裁：
   collect_ctrl_redirect_events_batch从raw_ctrl_q取出完整ctrl raw并暂存在deferred_ctrl；
   convert_raw_memory_violation把有效memoryViolation转换为redirect wb_event；
   process_monitor_event_batch先归一化并拒绝冻结旧实例，再选同批最老redirect；同ROB优先包含自身，同强范围且同动态memory violation保留完整NACK；被覆盖的normal pass/fault/replay直接drop；
   selected redirect经push_feedback_event进入exception_event_q；
   semantic batch结束后才按FIFO应用deferred_ctrl中的LQ/SQ deq；
   随后只读查询当前窗口关联出队并service窗口、finalize pending store fault，再进入exception处理；
   exception处理之后第二次drain timing并执行一次reconcile。

3. 建立active redirect与record：
   process_pending_events等待已有active和deleted-owner window收口，检查reserved及队列的reset和当前动态身份；
   失效内部memory violation直接retire，显式control保留原canceled通知；未到eligible_seq的请求回队；
   再以相同ROB/有效范围/来源规则选择完整事件；After不能丢弃同ROB的Self；
   backend模式先保存backend_reserved_redirect，不在此时创建active owner；
   scheduler构建frame，最终检查实例、reset、reserved有效且intent_id一致，双worker ready后才批准；
   未发布帧资格失效则取消并等待双worker finished后重建，已committed帧保持不变；
   最终批准时request_redirect_flush冻结issue/route并创建唯一cancel record，由共同帧驱动；
   仅互斥legacy路径直接push_redirect_drive；未被当前redirect覆盖的recovery event仍回队等待。

4. 真实drive与sample锚定：
   backend路径的两个worker根据共同frame发布LSQ与redirect投影；legacy才从pending_redirect_drive_q取payload；
   drive完成不代表LSQ侧时序已经到达；backend还须等真实样本应用后开放恢复扫描；
   redirect monitor发布真实sample anchor；adapter把anchor绑定到最老未锚定record，计算LSQ cutoff和DUT cancel比较拍。

5. flush scan与software cancel：
   advance_active_redirect同时要求redirect_drive_done_for和cancel_redirect_scan_ready；
   apply_redirect_flush_range只扫描active uid窗口；
   每个命中uid由commit_uid_for_redirect_reissue先保存旧LSQ owner，再由commit_note_lsq_cancel_for_redirect_range累加本record的software count；
   scan结束后若保存了deleted owner则开启临时窗口，否则立即finalize software count；回滚admission高水位并清全局freeze；
   下一service在完整raw出队尝试后，只读按FIFO连续位置判断与本窗口的关联；严格跨过窗口到期且没有相关延迟deq、真实Uncache及其最后D后的保护依赖才固定软件数；
   LSQ enqueue sequence按record顺序只执行一次cancel_lq/cancel_sq并置software_applied。

6. DUT对账与收敛：
   service_monitor_once完成semantic/recovery处理后，只调用一次service_lsq_timing_reconcile；
   该入口调用service_cancel_reconcile，先保存record定义的精确target snapshot并置target_snapshot_valid；
   立即推进held基准，后续周期快照持续检查并消费，不因Uncache等待而积压；
   软件数固定后，保存的target count必须等于同一record的software count，否则fatal；
   observed count只置observed_valid，不二次回退资源；
   software_applied和observed_valid都成立、且deleted-owner window及fault resource均不再引用该record后，才从FIFO头删除；
   global stop必须继续等待record、anchor、snapshot和raw timing sideband全部收敛。
```

## 3. Monitor 采集与 semantic batch

### 3.1 ctrl monitor 的 semantic raw 与 cancel snapshot

源码位置：`io_mem_to_ooo_ctrl_agent_agent_monitor.sv`

抽象功能描述：ctrl monitor 同时产生两类不同用途的数据：有事件时产生 semantic `raw_ctrl`，每拍产生
独立 cancel snapshot。前者进入 redirect/deq 仲裁，后者只服务 cancel 时序对账。

真实逻辑摘要：

```systemverilog
cancel_snapshot.lq_cancel_count = io_mem_to_ooo_lqCancelCnt;
cancel_snapshot.sq_cancel_count = io_mem_to_ooo_sqCancelCnt;
memblock_sync_pkg::wait_for_l2tlb_sample_anchor($time, sample_seq);
cancel_snapshot.sample_seq = sample_seq;
cancel_snapshot.cycle = $time;
memblock_sync_pkg::push_raw_cancel_snapshot(cancel_snapshot);

if (io_mem_to_ooo_lqDeq != '0 || io_mem_to_ooo_sqDeq != '0 ||
    io_mem_to_ooo_memoryViolation_valid || dispatch_flushsb_waiting_empty ||
    any_mmio_valid) begin
    raw_ctrl = memblock_sync_pkg::make_empty_raw_ctrl();
    // 同一full raw填deq、pointer capability、MMIO、memoryViolation和sbIsEmpty。
end
```

文字伪代码：

```text
每个post-reset monitor sample先检查cancel count没有超过物理LQ/SQ容量；
无论count是否为0，都附带统一sample_seq写入raw_cancel_snapshot_q；
只有deq、MMIO、memoryViolation或flushSb等待条件有效时才生成raw_ctrl；
MMIO load lane数使用MEMBLOCK_DUT_MMIO_LOAD_PORT_NUM，raw同时保存value-only ROB、采样flush epoch和sq_deq_ptr_valid；
cancel snapshot不塞入raw_ctrl，避免semantic batch是否为空影响cancel held level采集。
```

### 3.2 `collect_ctrl_redirect_events_batch()` / `process_monitor_event_batch()`

源码位置：

- `dispatch_monitor_event_adapter.sv`
- `dispatch_monitor_batch_handler.sv`

抽象功能描述：adapter把memoryViolation转换为统一 redirect event，但延迟同一 raw 中的deq状态应用；
batch handler以redirect-first顺序决定同拍事件是否有效。

真实逻辑摘要：

```systemverilog
while (memblock_sync_pkg::pop_raw_ctrl(raw_ctrl)) begin
    deferred_ctrl.push_back(raw_ctrl);
    if (convert_raw_memory_violation(raw_ctrl, wb_event)) begin
        events.push_back(wb_event);
    end
end

if (select_oldest_redirect(normalized_events, selected_redirect_event)) begin
    data.push_feedback_event(selected_redirect_event);
    foreach (normalized_events[idx]) begin
        if (event_covered_by_redirect(normalized_events[idx], selected_redirect)) continue;
        // 未覆盖redirect入recovery queue，未覆盖normal event继续其原处理路径。
    end
end
```

文字伪代码：

```text
adapter先把完整raw_ctrl保存在deferred_ctrl，不在owner反查前释放LQ/SQ mapping；
memoryViolation valid时构造source=MEMORY_VIOLATION、target=NONE的redirect event；
batch handler规范化所有event，并按ROB顺序选择最老redirect；
同批被覆盖的pass/fault/replay不落状态；未覆盖event继续处理；
selected redirect进入exception_event_q；
batch handler返回后，调用者才按deferred_ctrl FIFO执行apply_raw_ctrl_deq；
apply_raw_ctrl_deq先原子归一化MMIO tag，再把同一个完整raw交给唯一lsq_commit_handler singleton；
handler执行SQ pointer capability检查和LQ/SQ联合preflight，V2 count-only分支不另建deq owner。
```

## 4. `process_pending_events()` 与 record 创建

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq_help/exception_redirect_replay_handler.sv`。

抽象功能描述：该入口在当前单飞恢复收口后，从恢复队列及已有预约中选择下一条合法恢复事件。backend 模式下它只提供待发布候选；active owner 和 cancel record 由周期帧最终批准阶段建立。

真实逻辑摘要：

```systemverilog
service_ptw_wait_replay();
advance_active_redirect();
if (data.active_redirect.valid) return;
if (data.redirect_deleted_owner_window_pending()) return;
// 检查原reserved，逐项检查队列；过期内部请求直接retire。
if (select_oldest_redirect(events, redirect_event)) begin
    redirect = redirect_from_event(redirect_event);
    // 保留原Store fault准备资格及redirect序列使能门槛。
    if (memblock_sync_pkg::backend_cycle_mode) begin
        data.backend_redirect_reserved = 1;
        data.backend_reserved_redirect = redirect_event;
        requeue_events_not_flushed_by_redirect(events, redirect);
        return;
    end
    // 仅互斥legacy路径直接建立owner和驱动队列。
    void'(data.apply_uncache_retry_boost(redirect_event));
    data.request_redirect_flush(redirect);
    data.push_redirect_drive(redirect);
end
```

文字伪代码：

```text
先服务PTW等待和已有active恢复；active或旧owner窗口仍存在则返回，队列继续保留。
检查backend预约及依次取出的队列请求：
  reset不符或当前冻结memory violation身份失效，丢弃；失效预约还清reserved位。
  内部memory violation直接retire_redirect_intent，清其通知或队列残留；
  显式control调用原取消通知，保留外部waiter消费合同。
  尚未到control_eligible_seq的事件保存到future_events，随后放回队列。
对当前可执行事件选择完整最老redirect，保留原Store fault及redirect使能门槛。
backend模式只保存获选事件到backend_reserved_redirect，并按真实覆盖关系回填剩余事件；
  不创建active owner、不发accepted、不提前提权。
legacy模式才在最终接受时提权、建立active和record、放入pending_redirect_drive_q。
若无redirect，按原路径处理replay和fault；所有恢复仍保持单飞。
```

### 4.1 `memory_violation_event_is_current()` 与归一化

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq_help/common_data_transaction.sv:6671`。

抽象功能描述：该只读 helper 在归一化、恢复入口和最终发布检查中判断冻结事件是否仍属于当前执行。它不分配资源、不更新 owner，也不替代调用者的 reset 检查。

真实逻辑摘要：

```systemverilog
if (wb_event.source != MEMBLOCK_WB_EVENT_SOURCE_MEMORY_VIOLATION ||
    !wb_event.has_dynamic_epoch) return 1'b1;
// 缺UID/ROB、非法UID或空status先返回false。
return status.active && !status.terminal_done && !status.flushed &&
       !status.redirect_pending &&
       status.get_rob_key() == wb_event.rob_key &&
       wb_event.redirect.rob_key == wb_event.rob_key &&
       status.dynamic_epoch == wb_event.dynamic_epoch &&
       lookup_active_uid_by_rob(wb_event.rob_key, rob_uid) && rob_uid == wb_event.uid;
```

文字伪代码：先为非 memory violation 或未冻结动态代次的旧兼容事件返回 true，保留 soft、control、fault 和 CBO 合同。对冻结 memory violation，先要求 UID、完整 ROB 和状态存在，再要求当前有效实例和完整 ROB 的 active map 都归属同一 UID、同一代次。`normalize_feedback_event()` 在原身份补齐末尾调用该判断，失败时产生空事件；恢复入口和最终发布前再次检查，防止等待期间实例已更换。查询只使用单个 UID 状态和 ROB map，常态为 O(1)。

### 4.2 两处 `redirect_event_is_older()`

源码位置：`dispatch_monitor_batch_handler.sv:91`、`exception_redirect_replay_handler.sv:80`，均在 `seq/base_seq_help` 下。

抽象功能描述：两个比较器分别服务同批事件和恢复队列，采用相同规则选出可以完整完成最老动态实例恢复的事件。

真实逻辑摘要：

```systemverilog
cand_self = rob_order_util::rob_need_flush(cand_redirect.rob_key, cand_redirect);
best_self = rob_order_util::rob_need_flush(best_redirect.rob_key, best_redirect);
if (cand_self != best_self) return cand_self;
// 双方self、同UID/dynamic且均为MEMORY_VIOLATION时，NACK来源优先。
if (cand_nack != best_nack) return cand_nack;
// 同ROB其余情况保持port优先；不同完整ROB使用原环形年龄规则。
```

文字伪代码：先拒绝非 redirect 比较输入，再取完整 payload。完整 ROB 不同则按原环形年龄选老项；相同才用 `rob_need_flush()` 计算是否覆盖自身，包含自身者优先。双方都包含自身且为同 UID、同动态代次的 memory violation 时，`UNCACHE_NACK` 优先，其余按原 `port_id` 打平。公共范围 helper 解释 VLS 的有效范围，不能直接把原始 level 当成范围；`select_oldest_redirect()` 保存获胜的完整事件，保留原 subtype 和 intent id，使后续既有 boost 能识别真实 NACK。

### 4.3 `requeue_events_not_flushed_by_redirect()`

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq_help/exception_redirect_replay_handler.sv:213`。

抽象功能描述：在本次恢复范围已选定后，该函数保留尚未被处理的完整事件，供后续单飞恢复继续消费，避免同 key 去重丢失更强恢复要求。

真实逻辑摘要：

```systemverilog
if (wb_item.has_rob &&
    wb_item.rob_key.flag == redirect.rob_key.flag &&
    wb_item.rob_key.value == redirect.rob_key.value &&
    (rob_order_util::rob_need_flush(redirect.rob_key, redirect) ||
     !rob_order_util::rob_need_flush(wb_item.rob_key, wb_item.redirect))) continue;
// 其余真正被范围覆盖的事件仍丢弃，否则push_front完整wb_item。
```

文字伪代码：从输入尾部向前遍历，使 `push_front` 保持原相对顺序。对同完整 ROB，只在选中的范围覆盖自身，或待回填者也不覆盖自身时去重；因此 After 后面的 Self 保留。其它 redirect 和普通 feedback 继续按 `rob_need_flush()` 判断是否真正被覆盖，未覆盖者回到 `exception_event_q`。迟到 NACK 可在原 RAR 发布后保留，不会修改原帧。

### 4.4 最终资格与共同帧发布

源码位置：`seq/base_seq_help/lsq_commit_handler.sv:1111`、`seq/base_seq_help/memblock_backend_cycle_scheduler.sv:285`。

抽象功能描述：`check_backend_cycle_commit_eligibility()` 为未发布帧确认当前恢复资格；`service_frame_publish()` 决定取消还是批准双侧共同输出。发布后沿原合同等待真实采样和恢复，不重新仲裁已批准内容。

真实逻辑摘要：

```systemverilog
// eligibility：除原身份和reset检查外，冻结memory violation必须仍持有同一个预约。
if (memblock_sync_pkg::backend_cycle_mode && frame.has_redirect &&
    frame.redirect_event.source == MEMBLOCK_WB_EVENT_SOURCE_MEMORY_VIOLATION &&
    frame.redirect_event.has_dynamic_epoch &&
    (!data.backend_redirect_reserved ||
     data.backend_reserved_redirect.redirect_intent_id !=
         frame.redirect_event.redirect_intent_id)) return 0;
// publisher：先处理旧取消，再保持已发布帧不变。
if (release_state.committed) return;
// 重选或资格无效，置canceled；原流程等双worker finished后释放旧帧。
```

文字伪代码：先核 frame 的运输 reset；存在 redirect 时再核当前冻结实例和 control reset。已冻结 memory violation 帧还要求唯一 reserved 位有效且 intent id 一致，防止 reserved 被清除后旧帧副本继续获准。原 fault/control 和 normal 提交列表资格保持不变。

publisher 对已 canceled 帧等待两侧 `finished` 后回收；对已 committed 帧直接返回。未发布时若 reserved 换成新 id，或资格检查失败，则仅取消运输并等双 worker 结束后重建，不创建 active owner。资格成立且双 ready、公共采样边界一致时，才对完整 NACK 事件施加原一次性 boost、调用 `request_redirect_flush()` 建立唯一 active/cancel record，并批准共同帧；实际样本应用后才允许原恢复扫描。`request_redirect_flush()` 递增恢复 epoch、设置原 freeze，并创建有界 FIFO record；它在取消候选阶段不执行。

### 4.5 本次新增场景的验证边界

2026-11-30 的 18 项 `check_redirect_scope()` soft 场景已登记在 `AI_DOC/seq/redirect_scope_soft_framework_testcases_20261130.csv`，均**待执行**。发布后迟到 NACK 场景只验证留队和已批准帧不变，完整真实驱动、旧 owner 窗口收口和重发仍待原 seed `318778389`、`935327340` 的 10000 请求专项；不能将静态审查或受控 ABORTED 诊断计作 PASS。

## 5. redirect drive、anchor 与时序边界

### 5.1 `memblock_redirect_dispatch_base_sequence::body()`

抽象功能描述：该 responder 在 backend 模式消费共同帧中的 redirect 投影，在互斥 legacy 模式才消费 pending redirect payload；它负责真实驱动 DUT 并在无在途工作时自然结束。以下原 pending 队列片段仅描述 legacy 分支，backend 的资格与批准见第 4.4 节。

真实逻辑摘要：

```systemverilog
if (dispatch_real_smoke_active && data.is_global_stop_requested() &&
    !data.has_pending_redirect_drive() && !data.active_redirect.valid) begin
    drive_idle_once("redirect_real_smoke_stop_idle_tr");
    break;
end
if (data.try_pop_redirect_drive(payload)) begin
    drive_redirect_payload(payload);
end else begin
    drive_idle_once(...);
end
```

文字伪代码：

```text
try_pop_redirect_drive从FIFO取payload并置redirect_drive_inflight；
drive_redirect_payload构造xaction并通过start_item/finish_item驱动io_redirect_*；
mark_redirect_drive_done校验payload属于active record，清inflight并记录drive-done与anchor deadline；
没有payload时发idle，active redirect超出drive_timeout仍未drive则fatal；
global stop且无redirect生命周期时，再发一拍idle并break，不依赖phase强杀线程。
```

### 5.2 redirect monitor 与 `bind_redirect_anchors_to_cancel_records()`

抽象功能描述：monitor只发布DUT真实采样事实；绑定函数把该事实按FIFO和payload关联到框架record，
并从anchor sample推导LSQ scan和cancel compare的目标拍。

真实逻辑摘要：

```systemverilog
if (io_redirect_valid === 1'b1) begin
    anchor.valid = 1'b1;
    anchor.level = io_redirect_bits_level;
    anchor.rob_flag = io_redirect_bits_robIdx_flag;
    anchor.rob_value = io_redirect_bits_robIdx_value;
    memblock_sync_pkg::wait_for_l2tlb_sample_anchor($time, sample_seq);
    anchor.sample_seq = sample_seq;
    memblock_sync_pkg::push_raw_redirect_anchor(anchor);
end

record.redirect_sample_seq = anchor.sample_seq;
record.redirect_lsq_sample_seq = anchor.sample_seq + MEMBLOCK_DUT_REDIRECT_TO_LSQ_LATENCY;
record.compare_snapshot_sample_seq = anchor.sample_seq + MEMBLOCK_CANCEL_SNAPSHOT_OBSERVE_LATENCY;
```

文字伪代码：

```text
monitor只在valid真实采样时发布anchor，不调用recovery handler；
drain_lsq_timing_sidebands把raw anchor搬到redirect_anchor_history_q；
bind函数取最老未anchor record，要求level和ROB flag/value与anchor完全一致；
绑定后计算redirect_lsq_sample_seq、DUT cancel update拍、compare snapshot拍和deadline；
迟到、乱序、无record或payload不一致均fatal，不能让旧anchor重新锚定新request。
```

## 6. `advance_active_redirect()` 与 software cancel

### 6.1 `cancel_redirect_scan_ready()` / `apply_redirect_flush_range()`

抽象功能描述：该阶段在真实redirect LSQ边界到达后扫描受限active window，确定本epoch需要取消的
LQ/SQ element并清理旧动态实例；它产生software count，不消费DUT observed count。

真实逻辑摘要：

```systemverilog
if (data.redirect_drive_done_for(redirect) &&
    data.cancel_redirect_scan_ready(redirect)) begin
    data.apply_redirect_flush(redirect);
end

for (memblock_uid_t uid = begin_uid; uid < end_uid; uid++) begin
    if (rob_order_util::rob_need_flush(status.get_rob_key(), redirect)) begin
        commit_uid_for_redirect_reissue(uid);
    end
end
cancel_record_q[record_idx].active_scan_done = 1'b1;
if (start_deleted_owner_window)
    commit_start_redirect_deleted_owner_window(record_idx);
else
    cancel_record_q[record_idx].software_count_finalized = 1'b1;
active_cancel_record_id_valid = 1'b0;
```

文字伪代码：

```text
advance_active_redirect要求drive done和cancel_redirect_scan_ready同时成立；
scan-ready要求record已有anchor，最新DUT sample和已drain cancel snapshot watermark都不早于redirect LSQ cutoff；
freeze timeout只warning并继续等待，由统一no-progress/UVM timeout最终兜底；
apply_redirect_flush_range扫描terminal_done_uid到max_enqueued_uid形成的active window，不做历史全表扫描；
全量预检成功后，每个ROB命中uid调用commit_uid_for_redirect_reissue；
scan结束后，有保存的deleted owner则开启窗口等待相关晚deq，否则把software count标为finalized；
清active record id并回滚最老flushed admission边界；
apply_redirect_flush最后清PTW wait replay、drive queue和global freeze状态。
```

### 6.1.1 延迟出队依赖与窗口收尾

抽象功能描述：`lsq_commit_handler::deferred_ctrl_blocks_deleted_owner_window()`在窗口到期、取消数尚未冻结时，判断已采集但未应用的出队是否还会影响本记录；它只读，不代替正式出队。
源码位置：`mem_ut/ver/ut/memblock/seq/base_seq_help/lsq_commit_handler.sv`。

```systemverilog
if (data.lookup_redirect_deleted_sq_owner(sq_head, owner) ||
    !data.lookup_active_uid_by_sq(sq_head, uid)) return 1'b1;
status = data.get_status(uid);
if (!status.active || !status.active_sq_mapped ||
    status.sqIdx_flag != sq_head.flag || status.sqIdx_value != sq_head.value)
    return 1'b1;
sq_head = lsq_ctrl_model::advance_sq_key(sq_head, 1);
```

中文伪代码：查询先排除无窗口、空FIFO、未到期及已冻结状态；从唯一LSQ模型读取局部出队head和已分配容量，按FIFO顺序解释每条raw。
LQ用出队后指针回退count，核对局部head；V2 SQ只用局部head与count。逐entry查询当前窗口record/epoch的deleted owner，命中即仍相关；没有唯一有效live owner或完整位置不匹配也保守阻塞。每步仅推进局部head，零deq不推进但继续看后续raw。
`lookup_redirect_deleted_*_owner()`不消费临时身份；`lookup_active_uid_by_*()`按完整物理位置定位当前UID；`advance_*_key()`单步处理回绕。累计count超过当前分配容量或指针能力不符均不能证明无关。
查询不调用STD屏障来判断相关性：无关store可以继续等待真实WB，但不因此阻塞年轻取消记录。真实FIFO、head/free、owner和计数保持不变。

抽象功能描述：`common_data_transaction::service_redirect_deleted_owner_window()`管理窗口到期、软件数冻结和应用后的owner清理，不拥有LSQ出队或资源回退。
源码位置：`mem_ut/ver/ut/memblock/seq/base_seq_help/common_data_transaction.sv`。

```systemverilog
if (!cancel_record_q[record_idx].software_count_finalized &&
    current_sample >= redirect_deleted_owner_expire_sample) begin
    if (deferred_deq_blocks) return;
    cancel_record_q[record_idx].software_count_finalized = 1'b1;
    check_cancel_pending_aggregate();
end
```

中文伪代码：service在本拍完整raw消费后传入只读依赖结论；到期时相关或不确定则等待，无关则冻结软件数并核对pending守恒。
相关晚deq仍先经`preflight_redirect_deleted_deq()`验证完整身份，再由`commit_redirect_deleted_deq()`从record/pending同量扣减并消费对应owner。
之后enqueue只应用剩余取消量，窗口必须等software_applied才删除owner；reconcile仍严格核对精确目标snapshot，不扩大深度、不丢事实、不复制DUT数修正软件期望。

### 6.2 当前取消记账及兼容入口

抽象功能描述：`note_lsq_cancel_for_uid()`必须在mapping释放前保存该动态实例的cancel事实；
`prepare_uid_for_redirect_reissue()`随后清旧map、issue项和执行状态，为同uid新动态实例重新admission做准备。
双 real-WB 前的 pending 草稿由普通 reissue 删除；正式 fault 且尚未 `rob_commit` 时走方案 A，重置前统一删除发射项。

真实逻辑摘要：

```systemverilog
if (status.active_lq_mapped || status.active_sq_mapped) begin
    if (status.lsq_reservation_state != MEMBLOCK_LSQ_RESERVATION_DUT_VISIBLE ||
        !status.lsq_reservation_sample_valid) fatal;
    if (status.lsq_reservation_sample_seq >
        cancel_record_q[record_idx].redirect_lsq_sample_seq) fatal;
end
if (status.active_lq_mapped)
    cancel_record_q[record_idx].software_cancel_lq_count += main_tr.numLsElem;
if (status.active_sq_mapped)
    cancel_record_q[record_idx].software_cancel_sq_count += main_tr.numLsElem;
status.lsq_reservation_state = MEMBLOCK_LSQ_RESERVATION_CANCEL_ACCOUNTED;

// 上述为计数条件摘要；当前提交入口的真实顺序如下。
commit_capture_redirect_deleted_owner_for_redirect_range(uid, record_idx);
commit_note_lsq_cancel_for_redirect_range(uid, record_idx);
cancel_later_split_tlb_record_for_uid(uid, old_dynamic_epoch, "redirect_reissue");
// 随后由当前分支的commit helper释放旧映射并重置实例状态。
```

文字伪代码：

```text
用当前redirect epoch定位唯一record，并防止同一uid在同一epoch重复计数；
无LQ/SQ mapping的uid只记录已accounted，不增加count；
有mapping时要求scalar numLsElem=1、reservation为DUT_VISIBLE且sample_seq不晚于本次cutoff；
按active_lq_mapped/active_sq_mapped分别累加本record的software count；
当前主路径先保存deleted owner并由commit_note_lsq_cancel_for_redirect_range登记，再经提交阶段helper释放active ROB/LQ/SQ map；
清queued/dispatched/writeback/pass/fault/commit/deq等旧实例状态；
设置redirect_pending/flushed并递增dynamic_epoch，等待同uid重新admission。
```

### 6.2.1 当前提交阶段的 later-split 取消（2026-10-29）

抽象功能描述：`common_data_transaction::commit_uid_for_redirect_reissue()` 在 redirect 全量只读预检查
成功后，统一提交旧实例的资源与翻译记录取消，再推进动态代次。当前主路径由
`apply_redirect_flush_range()` 调用该 helper；`prepare_uid_for_redirect_reissue()` 同样委托它提交。
`note_lsq_cancel_for_uid()`及`prepare_uid_for_redirect_reissue()`为兼容入口，不代表当前全量预检后的生产scan逐项提交链；具体顺序以此处和当前源码为准。

源码：`mem_ut/ver/ut/memblock/seq/base_seq_help/common_data_transaction.sv`，
`commit_uid_for_redirect_reissue()`，在旧 epoch 保存后和状态代次递增前：

```systemverilog
cancel_later_split_tlb_record_for_uid(uid, old_dynamic_epoch, "redirect_reissue");
commit_cancel_waiting_uid_tlb_record_for_redirect_range(uid);
```

中文伪代码：本段在已经通过全部 redirect 检查的提交阶段，先按 UID 和旧动态代次取消后续拆分翻译
记录，再取消普通等待翻译记录。later-split helper 无记录、代次不匹配、已取消时直接返回；匹配时只把
记录改为已取消并打印 INFO，不产生新的 fatal。后续状态重置才增加 `dynamic_epoch`。旧 response
保留的句柄据此进入 `complete_later_split_l2_response()` 的 canceled-stale 分支；新代次当前记录和
payload 不被覆盖。前置检查失败时不会进入本段，所以记录必须保持原 state/token/epoch。

### 6.3 `apply_pending_lsq_cancels()`

抽象功能描述：该函数按record FIFO把已经finalize的软件count应用到软件LSQ模型，每个record只执行
一次；它不读取record中的observed count。

```systemverilog
foreach (data.cancel_record_q[idx]) begin
    if (!data.cancel_record_q[idx].valid ||
        data.cancel_record_q[idx].software_applied) continue;
    if (!data.cancel_record_q[idx].software_count_finalized) break;
    if (data.cancel_record_q[idx].software_cancel_lq_count != 0)
        lsq_ctrl.cancel_lq(data.cancel_record_q[idx].software_cancel_lq_count);
    if (data.cancel_record_q[idx].software_cancel_sq_count != 0)
        lsq_ctrl.cancel_sq(data.cancel_record_q[idx].software_cancel_sq_count);
    data.mark_cancel_record_applied(data.cancel_record_q[idx].redirect_epoch);
end
```

文字伪代码：

```text
保持redirect epoch顺序，不能越过尚未finalize的老record；
调用cancel_lq/cancel_sq回退enqueue pointer并恢复free count；
把record置software_applied，下一拍不会重复执行；
observed_cancel_lq/sq_count不参与资源回退，避免DUT snapshot导致二次恢复free count。
```

## 7. `drain_lsq_timing_sidebands()` / `service_lsq_timing_reconcile()` 与逐 epoch 对账

源码位置：

- `dispatch_monitor_event_adapter.sv`
- `common_data_transaction.sv`

抽象功能描述：`drain_lsq_timing_sidebands()`只搬运两条raw timing sideband；
`service_lsq_timing_reconcile()`是每个dispatch service tick的唯一对账入口，调用
`service_cancel_reconcile()`在record指定的精确target sample保存DUT计数，软件数固定后再与之比较。

顺序约束是：先创建record，再取得redirect anchor；sample cutoff到达后才能scan，相关旧owner依赖结束后才能finalize software
count；精确target到达即保存并继续检查held，只有software count finalized后才允许最终比较target snapshot。`software_applied`和`observed_valid`
在finalize之后可以先后独立完成，源码不要求二者同拍；cleanup要求二者成立且deleted-owner window与fault resource都不再引用该record。无论observed
先到还是software apply先到，observed路径都不能调用资源回退API。

### 7.1 精确目标保存与延迟比较

2026-11-26 更新：`service_cancel_reconcile()` 将精确目标保存与软件数比较分开。抽象功能描述：该函数由主service唯一对账入口调用，持续接收实际采样，待相关软件取消数固定后完成比较；不驱动DUT、不拥有资源回退。

源码位置：`seq/base_seq_help/common_data_transaction.sv`，`service_cancel_reconcile()` 的目标捕获分支。

```systemverilog
cancel_record_q[record_idx].observed_cancel_lq_count = snapshot.lq_cancel_count;
cancel_record_q[record_idx].observed_cancel_sq_count = snapshot.sq_cancel_count;
cancel_record_q[record_idx].target_snapshot_valid = 1'b1;
cancel_held_baseline_valid = 1'b1;
cancel_held_lq_count = snapshot.lq_cancel_count;
cancel_held_sq_count = snapshot.sq_cancel_count;
void'(cancel_snapshot_history_q.pop_front());
```
中文伪代码：本分支承担保存精确事实的职责；只有队首sample恰好等于该record的目标sample才进入。先保存真实LQ/SQ数，标记目标已有证据，再把真实目标作为后续held基准，最后移除已经保存的队首。不读取软件finalized状态，不解析故障SQ候选，不提前宣布比较成功。前置查找只查询最多5条已锚定但尚缺目标的record，目标之前的sample仍检查旧held水平，越过目标则立即报漏采错误。

源码位置：同函数最终比较阶段。

```systemverilog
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
```
中文伪代码：本阶段按record先后顺序处理尚未比较成功的记录，缺少目标或软件数未固定时暂停本阶段，但不阻塞前面的实际采样消费。已有目标且软件数固定时，空快照helper初始化局部适配对象，再填入已保存的实际目标信息。该对象只供原故障SQ helper使用，不重新发布采样；helper区分故障SQ取消或正常出队，并更新原pending计数及故障处置。随后原计数相等检查必须通过才置observed_valid并增加一次统计；不回写held基准，防止旧记录迟比较覆盖较晚目标的基准。

主service仍在semantic batch前后各搬运一次时序事实，仅在最后调用一次正式对账。anchor和shadow deadline保持；目标deadline检查每条已锚定但缺目标的记录，不依赖软件finalized。`has_pending_cancel_reconcile()`仍依据observed_valid，只有保存证据不能释放屏障。cleanup仍要求软件应用、实际比较和shadow恢复完成，且fault/owner引用结束。

例子：目标sample100已保存实际2/1，Uncache等待100拍时，101..200每拍必须仍为2/1，历史队列被持续消费；等待结束软件数确定2/1才比较通过。如果另一个记录已在sample106保存0/0，旧记录的迟比较不得把全局held基准改回2/1。

## 8. Reissue、global stop 与真实 cancel vseq

### 8.1 Reissue

redirect flush不会直接把uid塞回issue queue。`rollback_max_enqueued_uid()`使LSQ admission从最老
flushed uid重新开始；新launch创建新的`lsq_reservation_launch_epoch`，后续route/issue/writeback按
原主流程推进。旧event因dynamic epoch、replay sequence和active map失效而被过滤。

### 8.2 Global stop 收敛

`common_data_transaction::request_global_stop_if_done()`先要求以下公共完成条件：

- `terminal_done_uid >= main_trans_num`。
- `cancel_record_q`为空，没有待应用software cancel。
- cancel一致性镜像计数为0。
- redirect anchor history和cancel snapshot history为空。
- `raw_cancel_snapshot_q/raw_redirect_anchor_q`两条timing sideband raw queue为空。

满足这些条件后，函数先置 `global_stop_prepare_requested`，而不是同拍置
`global_stop_requested`。prepare 期间主 issue route、周期 FlushSb 与新的随机 DCache Probe 暂停，
但已经进入 DUT 或 responder 的 A/B/C/D/E、Probe、response 和 GrantAck 继续自然排空；DCache/SBuffer
任一观察到真实进展都会重新起算 1us quiet window。只有窗口连续静默、且两个 responder 都已经跨过该
quiet deadline 采样后，才提交 `global_stop_requested`。

因此 transaction terminal 不会绕过迟到的 cancel record/raw sideband，也不会截断 stop 前尚未握手的
memory 尾请求。global stop 后 responder 只允许已冻结的 pre-stop A snapshot 继续完成一次严格 payload
一致的握手；无历史 snapshot 的新 A.valid 仍是协议错误。两个 responder 发布 terminal idle 后，主 service
额外执行一个 monitor service 边界并审计 shared memory drain；scenario 最后调用 `end_test_check()` 检查
raw/status 后才关闭 monitor capture，防止测试在未对账时静默结束。

### 8.3 `memblock_dispatch_real_cancel_reconcile_vseq`

该directed vseq建立三笔真实transaction：uid0为redirect anchor，uid1 load和uid2 store为年轻victim。
它等待uid1/uid2 reservation都达到`DUT_VISIBLE`且尚未issue/writeback/deq，然后向公共
`submit_redirect_intent()`提交UID0的flushAfter请求，并等待、消费自己的批准通知。
后端scheduler双边批准时才调用`request_redirect_flush()`建立记录并运输真实输入；定向端不再向旧
`pending_redirect_drive_q`投递。批准通知不充当真实anchor；场景原有非零LQ和非零SQ reconcile及
最终排空检查继续证明真实驱动完成。取消通知或256拍未批准仍立即报错。

父、子vseq均通过`uvm_do_on`在virtual sequencer对应agent sequencer上启动；DCache、SBuffer和redirect
responder在global stop且各自无inflight后发送安全idle并自然返回。cancel vseq等待
`background_responders_done`，不使用`disable fork`截断response。

## 9. 端到端行为总结

```text
memoryViolation redirect（backend主路径）：
  ctrl raw memoryViolation
  -> convert_raw_memory_violation
  -> semantic batch redirect-first
  -> exception_event_q
  -> 当前实例/reset过滤 -> 年龄/同ROB范围/NACK来源仲裁
  -> backend_reserved_redirect
  -> frame最终资格与reserved intent一致检查 -> 双worker ready
  -> 最终批准时request_redirect_flush + per-epoch cancel record
  -> 共同frame的LSQ/redirect真实drive（legacy才经pending_redirect_drive_q）
  -> monitor redirect anchor
  -> cancel_redirect_scan_ready
  -> active-window flush scan
  -> saved deleted-owner window (if needed)
  -> full-raw attempt then dependency query/window expiry service
  -> software cancel finalized/applied (remaining count only)
  -> exact DUT cancel snapshot compare
  -> clear deleted-owner window/fault resource references then record cleanup
  -> uid re-admission/reissue

同批被redirect覆盖的normal event：
  normalized event
  -> event_covered_by_redirect
  -> drop
  -> 不写pass/fault/replay状态

逐epochcancel：
  DUT-visible reservation mapping
  -> commit_capture_redirect_deleted_owner_for_redirect_range
  -> commit_note_lsq_cancel_for_redirect_range
  -> record.software_cancel_*
  -> apply_pending_lsq_cancels一次
  -> record.software_applied
  -> service_lsq_timing_reconcile唯一调用service_cancel_reconcile比较observed snapshot
  -> record.observed_valid
  -> 两条进度完成且deleted-owner window/fault resource引用解除后pop record

真实cancel场景退出：
  all uid terminal
  -> cancel record/history/raw timing sideband全部drain
  -> request_global_stop_if_done
  -> responder无inflight后安全idle并自然退出
  -> cancel vseq等待background_responders_done后返回
```

端到端文字伪代码：

```text
memoryViolation在归一化中拒绝冻结旧实例，再参与同拍redirect-first仲裁，防止旧动态实例的pass/fault/replay抢先落表。两层仲裁对同完整ROB优先包含自身，再为同一次self恢复保留完整NACK来源。恢复入口过滤等待期间失效的动态代次和reset，After未覆盖的Self完整留队。

backend获选项先预约，最终资格要求当前reserved仍有效且intent id一致。旧未发布帧失效或重选后取消并等双worker结束，已committed帧保持不变；只有最终批准才建立active record并共同驱动。monitor anchor把record与真实DUT采样拍绑定，backend实际样本应用及LSQ cutoff均到达后才扫描active mapping，每个mapping释放前仍须有有效reservation sample事实。

软件scan结果既是资源回退量，也是DUT cancel期望值。LSQ sequence只按software count回退一次；
DUT observed count只在精确target sample对账，不会再次改变pointer/free count。record必须等软件应用和
DUT观察两条独立进度都结束、且deleted-owner window与fault resource不再引用该record才能删除。

最后，即使所有uid已经terminal，公共stop仍等待cancel record、anchor、snapshot及raw timing queue清空。
这样真实cancel vseq可以让所有responder在无inflight边界自然退出，而不是依赖phase结束强制杀线程。
```
