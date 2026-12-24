`ifndef MEMBLOCK_VECTOR_RUNTIME__SV
`define MEMBLOCK_VECTOR_RUNTIME__SV

// 中文注释：这些是调用方已经确认的接口事实，不是发给 DUT 的命令。
// 原始 monitor 的身份恢复、同拍优先级和 queue append 由后续 adapter/scheduler 完成。
typedef enum int unsigned {
    MEMBLOCK_VEC_ENQUEUE,       // 一个 data-uop 的整个 range 已采样确认。
    MEMBLOCK_VEC_ROUTE,         // vuopIdx 对应成员的初始 issue item 已建立。
    MEMBLOCK_VEC_ISSUE,         // 一个 data-uop 实际 valid && ready。
    MEMBLOCK_VEC_WRITEBACK,     // 一个 data-uop 的正常最终写回。
    MEMBLOCK_VEC_STORE_REPLAY,  // 已核实store反馈，先迁移状态，再由同一原子处理回原队列。
    MEMBLOCK_VEC_FAULT,         // 任一真实DATA异常返回；不取消同宏其它成员。
    MEMBLOCK_VEC_CANCEL,        // 恢复方已取消此动态实例的执行任务。
    MEMBLOCK_VEC_RELEASE,       // 一个 range 中的 entry 已实际 deq/cancel。
    MEMBLOCK_VEC_TAIL_ISSUE,    // FOF 专用 tail 实际发送。
    MEMBLOCK_VEC_TAIL_WRITEBACK // FOF 专用 tail 实际写回。
} memblock_vec_runtime_event_kind_e;

typedef enum int unsigned {
    MEMBLOCK_VEC_APPLIED,       // 已完成一次状态迁移。
    MEMBLOCK_VEC_DUPLICATE,     // 幂等的重复通知，没有再次计数。
    MEMBLOCK_VEC_STALE,         // 已取消或旧代际事件，没有修改状态。
    MEMBLOCK_VEC_INVALID        // 身份或协议错误，公共入口报告 UVM_ERROR。
} memblock_vec_update_result_e;

// 中文注释：DATA使用成员下标，TAIL只按UID/epoch定位，不参与DATA数组计数。
// route只生成DATA；scheduler从活动FOF的独立tail状态构造TAIL候选。
typedef enum bit { MEMBLOCK_VEC_ISSUE_DATA, MEMBLOCK_VEC_ISSUE_TAIL } memblock_vec_issue_kind_e;
// 轻量成员身份：payload仍从宏静态表和成员分配记录读取。
typedef struct {
    memblock_uid_t uid;
    int unsigned dynamic_epoch, vuopIdx;
    memblock_vec_issue_kind_e kind;
    // 中文注释：route初发为0；重发由已确认反馈的本地轮次冻结，仅去重，不充当硬件序号。
    int unsigned replay_seq;
} memblock_vec_issue_item_t;
typedef struct {
    memblock_uid_t uid;
    int unsigned dynamic_epoch, vuopIdx, offset;
} memblock_vec_entry_owner_t;

// 中文注释：epoch 必须由在途记录/owner 解析，不能直接贴当前 status 的值。
// enqueue 使用 lq/sq 起点；release 使用 offset/count；replay 使用 mask/mb_idx。
// tail 使用独立 kind，完全不通过 vuopIdx 寻址普通 uop 数组。
typedef struct {
    memblock_vec_runtime_event_kind_e kind;
    memblock_uid_t uid;
    int unsigned dynamic_epoch, vuopIdx;
    memblock_lq_key_t lq_start;
    memblock_sq_key_t sq_start;
    int unsigned offset, count;
    bit [MEMBLOCK_DUT_MAX_LS_ELEM-1:0] replay_mask;
    int unsigned replay_mb_idx;
    bit [MEMBLOCK_DUT_VLEN-1:0] wb_data;
    bit [23:0] exception_vec;
    bit [7:0] final_vl;
} memblock_vec_runtime_event_t;

typedef struct {
    // range_confirmed 仅在 sample 后发布 ENQUEUE 时置位，实际 owner/容量仍由公共 LSQ 管理。
    // released_mask 按 entry 去重；它不表示内部 memory-flow 的执行状态。
    bit range_confirmed, initial_routed;
    // 真实VLMergeBuffer→LQ汇总证据，内部monitor采集后adapter置位，初始化清零。
    bit fof_merge_seen;
    longint unsigned fof_merge_sample;
    bit [7:0] fof_merge_vl;
    bit [23:0] fof_merge_exception;
    // launch/sample 分配记录与执行确认共用成员槽位，pending 引用不再占一份资源。
    bit allocation_valid, allocation_sampled;
    // 真实 launch 绑定的 DUT 采样拍，供被动 SQ 探针独立核验。
    longint unsigned allocation_target_sample, allocation_sample_seq;
    memblock_lq_key_t lq_start;
    memblock_sq_key_t sq_start;
    bit [MEMBLOCK_DUT_MAX_LS_ELEM-1:0] released_mask;
    // pending 由 route/replay 入队置位，fire 清零；accepted 表示一轮 live outstanding。
    bit issue_pending, issue_accepted;
    // 中文注释：选中并保留发送槽时绑定lane、置send_reserved；真实fire或撤销保留时清reserved。
    // lane_valid跨背压及store重发保留，旧实例取消后失效；初始route不选择lane。
    bit send_reserved, send_lane_valid;
    int unsigned send_lane;
    // 中文注释：真实fire历史独立于当前outstanding；取消也保留，供后续迟到事件保护使用。
    int unsigned fire_count, last_fire_lane;
    longint unsigned last_fire_sample_seq;
    // 成功feedback只记录尝试事实，不完成DATA；真实ISSUE后清零，handler唯一置位。
    bit feedback_success_seen;
    memblock_sync_pkg::dispatch_raw_iq_feedback_t feedback_snapshot;
    bit replay_pending;
    bit [MEMBLOCK_DUT_MAX_LS_ELEM-1:0] replay_mask;
    int unsigned replay_mb_idx, replay_seq;
    // writeback/正常完成与异常/取消分别记录，不用 terminal 推断正常完成。
    bit written_back, terminal, success, fault, canceled;
    bit [MEMBLOCK_DUT_VLEN-1:0] wb_data;
    bit [23:0] exception_vec;
    // 原始最终WB快照由真实handler写入；initialize/reset清零，用于后续检查与诊断。
    memblock_sync_pkg::dispatch_raw_vec_wb_t wb_snapshot;
} memblock_vec_uop_runtime_t;

// 仅诊断的正式Merge分配凭据；adapter成功绑定后镜像，不复用LSQ allocation字段。
typedef struct {
    bit valid;
    memblock_uid_t uid;
    int unsigned dynamic_epoch;
    memblock_sync_pkg::dispatch_raw_vec_flow_t allocation;
} memblock_vec_load_allocation_binding_t;
// 诊断访问的MISS与完成共用归一键；首次ALLOC预算限制联合集合，epoch初始化才清失效标记。
typedef struct {
    bit completed,has_miss,bound;
    // 中文注释：本逻辑访问首次MSHR接受已被哪些lane用于诊断清龄；local/global核验后共用置位。
    // 首次建键清零，只有initialize删除依赖map才重置；Replay/物理换代/held切换不清。
    bit [1:0] local_mshr_progress_consumed;
    // 中文注释：该epoch逻辑访问是否已领取内部A进展；宏诊断置位，首次建键清零。
    // 新MISS、物理MSHR/Merge重分配均不清；仅initialize删除整个访问map才重置。
    bit internal_a_progress_consumed;
    // 每逻辑访问每lane的内部A诊断额度；仅首次建键或epoch删除map重置。
    bit [1:0] lane_internal_a_progress_consumed;
    // 最老宏首次MSHR的独立诊断额度；只首次建键清零，重复反馈/物理换代不清。
    bit macro_mshr_progress_consumed;
    bit [2:0] completed_aligned;
    longint unsigned first_wait_sample;
    memblock_sync_pkg::dispatch_raw_vec_flow_t miss;
    memblock_vector_external_response_t response;
} memblock_vector_external_dependency_t;
typedef struct packed {
    longint unsigned diagnostic_version,execution_version,provider_version,validity_version,raw_version;
    int unsigned epoch,enqueued,routed,written_back,fault,released,replay;
    bit initial_route_done,canceled;
} memblock_vector_external_cache_key_t;
// 抽象职责：保存一条宏指令当前动态实例的成员状态，执行局部、幂等的迁移。
// 不分配 LSQ、不维护另一张 ROB map、不改公共 epoch、不驱动 DUT，也不实现 RM。
class memblock_vector_runtime extends uvm_object;
    `uvm_object_utils(memblock_vector_runtime)

    // 只读身份/形状快照：initialize 从最终主表及公共 status 读取，运行中不随机。
    memblock_uid_t uid;
    memblock_rob_key_t rob_key;
    int unsigned dynamic_epoch, data_uop_num, range_size;
    // activation时冻结全局恢复代际，用于识别在新实例之前采集的旧raw。
    int unsigned activation_flush_epoch;
    bit is_store, is_fof, is_ordered;
    memblock_vec_uop_runtime_t uop[];
    // 计数只由一次成功迁移更新；取消单独计数，不冒充正常写回。
    int unsigned enqueued_count, written_back_count, outstanding_count;
    int unsigned replay_pending_count, fault_count, released_count;
    // 中文注释：仅诊断的load内部完成证据；adapter首次ALLOC设置固定预算，重发不补。
    // 去重集合容量至多31×DATA数；initialize清空，watchdog只读总计数，不影响WB/资源事实。
    int unsigned completed_load_flow_count;
    int unsigned load_flow_budget[],load_flow_completed[];
    bit load_flow_budget_valid[];
    bit completed_load_flow_keys[string];
    // per-lane只认可当前Merge同代的真实完成；ALLO/FLOW正式消费唯一写，initialize清理。
    memblock_vec_load_allocation_binding_t load_flow_allocation[];
    memblock_sync_pkg::dispatch_raw_vec_flow_t last_completed_load_flow[];
    // 每DATA最后一个正式handled MISS的归一键，只索引原依赖map；initialize清空。
    // 查询仍须确认唯一未完成且未失效，旧键或其它DATA不能据此领取等待许可。
    string last_handled_miss_key[];
    // 仅诊断状态：联合不同访问数≤31×DATA；真实MISS/FLOW更新，initialize清理。
    memblock_vector_external_dependency_t external_dependencies[string];
    // 中文注释：本执行实例已领取MAB内部A进展的逻辑元素(DATA:elem:inside)。
    // 宏诊断完整核验后置位；initialize清空，分片/MSHR/ALLOC重建不清，容量至多31×DATA。
    // 仅防止重复清龄，不表示FLOW/WB或资源释放。
    bit mab_internal_a_consumed[string];
    int unsigned external_key_count[],external_completed_count[];
    bit external_diagnostic_invalid[];
    // 每DATA最多31份真实元素输入凭据；adapter核验ALLOC后唯一登记，initialize清理。
    // 新ALLOC只撤旧分配凭据，不能解除同动态实例的诊断poison。
    memblock_sync_pkg::dispatch_raw_vec_flow_t load_request_receipts[string];
    int unsigned load_request_receipt_count[];
    // 每个 DATA 的真实新分配仅可消费一次请求齐套事件，独立于 FLOW 水位。
    bit local_request_progress_seen[];
    longint unsigned external_diagnostic_version,external_execution_version;
    bit external_cache_valid,external_cache_result;
    memblock_vector_external_cache_key_t external_cache_key;
    // 每个初始成员只由 ROUTE 成功迁移累计一次，重复/重发不递增；initialize 清零。
    int unsigned routed_count;
    bit initial_route_done, canceled;
    // 中文注释：tail身份在initialize即准备，pending只表示已核实LQ进度后的发送资格。
    // 它不占DATA槽/range；描述准备不置pending，WB不自动替代LQ门槛。
    bit fof_tail_prepared, fof_tail_reserved, fof_tail_lane_valid;
    int unsigned fof_tail_lane;
    memblock_lq_key_t fof_tail_order_key;
    bit fof_tail_order_key_valid;
    bit fof_tail_pending, fof_tail_issued, fof_tail_written_back, fof_tail_canceled;
    // 中文注释：tail真实接收历史独立保存，取消不清除；每个动态实例至多接受一次。
    bit fof_tail_fire_seen;
    longint unsigned fof_tail_fire_sample;
    bit [7:0] fof_final_vl;
    memblock_sync_pkg::dispatch_raw_vec_wb_t fof_tail_wb_snapshot;

    function new(string name="memblock_vector_runtime");
        super.new(name);
    endfunction

    // 抽象职责：只初始化向量状态；公共 active owner 由 common_data 原子建立。
    function void initialize(input main_control_transaction tr,
                             input int unsigned epoch);
        uid = tr.uid;
        rob_key = tr.get_rob_key();
        dynamic_epoch = epoch;
        activation_flush_epoch=memblock_sync_pkg::dispatch_flush_epoch;
        fof_tail_wb_snapshot='{default:'0};
        data_uop_num = tr.vec_table.layout.data_uop_num;
        range_size = tr.vec_table.layout.data_uop_numLsElem;
        is_store = tr.op_class == MEMBLOCK_OP_CLASS_V_STORE;
        is_fof = tr.vec_table.static_cfg.v_form == MEMBLOCK_VEC_FORM_FOF;
        is_ordered = tr.vec_table.static_cfg.v_mode == MEMBLOCK_VEC_MODE_INDEXED_ORDERED;
        uop = new[data_uop_num];
        foreach (uop[i]) uop[i] = '{default:'0};
        completed_load_flow_count=0; completed_load_flow_keys.delete();
        load_flow_budget=new[data_uop_num];load_flow_completed=new[data_uop_num];
        load_flow_budget_valid=new[data_uop_num];
        load_flow_allocation=new[data_uop_num];last_completed_load_flow=new[data_uop_num];
        last_handled_miss_key=new[data_uop_num];
        foreach(load_flow_allocation[i]) begin
            load_flow_allocation[i].valid=0;load_flow_allocation[i].uid=0;
            load_flow_allocation[i].dynamic_epoch=0;load_flow_allocation[i].allocation='{default:'0};
            last_completed_load_flow[i]='{default:'0};
        end
        external_dependencies.delete();mab_internal_a_consumed.delete();external_key_count=new[data_uop_num];
        external_completed_count=new[data_uop_num];external_diagnostic_invalid=new[data_uop_num];
        load_request_receipts.delete();load_request_receipt_count=new[data_uop_num];
        local_request_progress_seen=new[data_uop_num];
        external_diagnostic_version=0;external_execution_version=0;external_cache_valid=0;
        external_cache_result=0;external_cache_key='0;
        enqueued_count=0; written_back_count=0; outstanding_count=0;
        replay_pending_count=0; fault_count=0; released_count=0;
        initial_route_done=0; routed_count=0; canceled=0;
        fof_tail_prepared=is_fof; fof_tail_reserved=0; fof_tail_lane_valid=0;
        fof_tail_lane=0; fof_tail_order_key='{default:'0}; fof_tail_order_key_valid=0;
        fof_tail_pending=0; fof_tail_issued=0;
        fof_tail_fire_seen=0; fof_tail_fire_sample=0;
        fof_tail_written_back=0; fof_tail_canceled=0; fof_final_vl=0;
    endfunction

    // 抽象职责：诊断身份失去唯一性时立即撤缓存；只有新动态实例initialize才解除。
    function void poison_load_request_diagnostic(input int unsigned idx);
        if(idx>=data_uop_num) return;
        if(!external_diagnostic_invalid[idx]) begin
            external_diagnostic_invalid[idx]=1;external_diagnostic_version++;
        end
        external_cache_valid=0;
    endfunction

    // 抽象职责：定位同DATA元素的唯一真实输入；其余payload随后逐项校验。
    function string load_request_key(input memblock_sync_pkg::dispatch_raw_vec_flow_t raw);
        return $sformatf("%0d:%0h:%0h",raw.uop_idx,raw.elem_idx,raw.elem_inside);
    endfunction

    // 抽象职责：真实新ALLOC仅清同DATA旧分配的有界凭据，不清epoch级失效。
    function void clear_load_request_receipts(input int unsigned idx);
        foreach(load_request_receipts[key])
            if(load_request_receipts[key].uop_idx==idx) load_request_receipts.delete(key);
        if(idx<data_uop_num) load_request_receipt_count[idx]=0;
        if(idx<local_request_progress_seen.size()) local_request_progress_seen[idx]=0;
        // 分配凭据已变化，旧缓存也必须失效，不能在新receipt到来前复用旧允许结论。
        external_diagnostic_version++;external_cache_valid=0;
    endfunction

    // 抽象职责：保存已由adapter核验归属的真实输入fire，不制造完成或刷新年龄。
    function void register_load_request_receipt(input memblock_sync_pkg::dispatch_raw_vec_flow_t raw);
        string key;
        int unsigned idx;
        idx=raw.uop_idx;
        if(idx>=data_uop_num) return;
        if(external_diagnostic_invalid[idx]) return;
        key=load_request_key(raw);
        if(!raw.request_receipt || raw.allocation || raw.external_miss || raw.invalid_observation ||
           !load_flow_budget_valid[idx] || raw.sample_seq<=raw.allocation_sample ||
           load_request_receipt_count[idx]>=load_flow_budget[idx] ||
           load_request_receipt_count[idx]>=31 || load_request_receipts.exists(key)) begin
            poison_load_request_diagnostic(idx);return;
        end
        load_request_receipts[key]=raw;load_request_receipt_count[idx]++;
    endfunction

    // 抽象职责：把真实MISS/FLOW关联到同代唯一实际请求地址，保留原反馈字段。
    // 普通口严格保留offset；只有真实MAB生命周期证明才接受硬件固定返回offset0。
    function bit bind_load_request_address(ref memblock_sync_pkg::dispatch_raw_vec_flow_t raw);
        memblock_sync_pkg::dispatch_raw_vec_flow_t receipt;
        string key;
        int unsigned idx;
        idx=raw.uop_idx;
        if(idx>=data_uop_num) return 0;
        key=load_request_key(raw);
        if(external_diagnostic_invalid[idx] || !load_request_receipts.exists(key)) begin
            poison_load_request_diagnostic(idx);return 0;
        end
        receipt=load_request_receipts[key];
        if(receipt.observation_version!=raw.observation_version || receipt.slot!=raw.slot ||
           receipt.generation!=raw.generation || receipt.allocation_sample!=raw.allocation_sample ||
           receipt.rob_flag!=raw.rob_flag || receipt.rob_value!=raw.rob_value ||
           receipt.uop_idx!=raw.uop_idx || receipt.pdest!=raw.pdest ||
           receipt.sample_seq<=raw.allocation_sample || receipt.sample_seq>=raw.sample_seq ||
           receipt.mask!=raw.mask || receipt.aligned_type!=raw.aligned_type ||
           (!raw.from_mab && receipt.reg_offset!=raw.reg_offset) ||
           (raw.from_mab && (raw.external_miss || !raw.mab_identity_valid ||
              raw.mab_incarnation==0 || raw.reg_offset!=0 || raw.vaddr!=receipt.vaddr))) begin
            poison_load_request_diagnostic(idx);return 0;
        end
        raw.feedback_vaddr=raw.vaddr;raw.feedback_reg_offset=raw.reg_offset;
        raw.vaddr=receipt.vaddr;raw.reg_offset=receipt.reg_offset;raw.request_sample=receipt.sample_seq;
        return 1;
    endfunction

    // 抽象职责：只记录访问依赖及归一完成关系，不更新原FLOW/WB/资源事实和年龄。
    function void observe_external_dependency(input memblock_sync_pkg::dispatch_raw_vec_flow_t raw);
        memblock_vector_external_dependency_t dependency;
        string key;
        int unsigned idx;
        idx=raw.uop_idx;
        if(idx>=data_uop_num || !load_flow_budget_valid[idx]) return;
        key=$sformatf("%0d:%0h:%0h:%0h:%0h:%0h",idx,raw.vaddr,raw.elem_idx,
                      raw.elem_inside,raw.mask,raw.reg_offset);
        if(!external_dependencies.exists(key)) begin
            if(external_key_count[idx]>=load_flow_budget[idx]) begin
                external_diagnostic_invalid[idx]=1;external_diagnostic_version++;return;
            end
            dependency.completed=0;dependency.has_miss=0;dependency.bound=0;
            dependency.completed_aligned=0;dependency.first_wait_sample=0;
            dependency.local_mshr_progress_consumed=0;dependency.internal_a_progress_consumed=0;
            dependency.macro_mshr_progress_consumed=0;dependency.lane_internal_a_progress_consumed=0;
            dependency.miss='{default:'0};dependency.response='0;
            external_dependencies[key]=dependency;external_key_count[idx]++;external_diagnostic_version++;
        end
        dependency=external_dependencies[key];
        if(raw.external_miss) begin
            if(dependency.completed) return;
            if(!raw.handled_by_mshr) return;
            if(!dependency.has_miss || dependency.miss.mshr_generation!=raw.mshr_generation ||
               dependency.miss.mshr_allocation_sample!=raw.mshr_allocation_sample ||
               dependency.miss.mshr_id!=raw.mshr_id || dependency.miss.generation!=raw.generation ||
               dependency.miss.miss_paddr[47:6]!=raw.miss_paddr[47:6]) begin
                external_diagnostic_version++;
                dependency.miss=raw;
            end
            dependency.has_miss=1;
            last_handled_miss_key[idx]=key;
            if(dependency.first_wait_sample==0) dependency.first_wait_sample=raw.sample_seq;
        end else begin
            if(dependency.completed && dependency.completed_aligned!=raw.aligned_type) begin
                external_diagnostic_invalid[idx]=1;external_diagnostic_version++;
            end
            if(!dependency.completed) begin
                dependency.completed=1;dependency.completed_aligned=raw.aligned_type;
                external_completed_count[idx]++;external_diagnostic_version++;
            end
            dependency.has_miss=0;
        end
        external_dependencies[key]=dependency;
    endfunction

    function bit enq_done();
        return !canceled && enqueued_count == data_uop_num;
    endfunction

    function bit execution_done();
        return !canceled && fault_count == 0 && enq_done() && initial_route_done &&
               written_back_count == data_uop_num && outstanding_count == 0 &&
               replay_pending_count == 0 && (!is_fof || fof_tail_written_back);
    endfunction

    // 抽象职责：非FOF宏自身异常恢复须收齐全部DATA最终正常/异常返回；取消、hit和replay不计完成。
    function bit data_results_done();
        return !canceled && enq_done() && initial_route_done &&
               written_back_count + fault_count == data_uop_num &&
               outstanding_count == 0 && replay_pending_count == 0;
    endfunction

    // 已 launch 的待采样占用也必须收尾；人工状态事件仍可单独验证已确认范围。
    function bit resources_released();
        int unsigned owned_members;
        owned_members=0;
        foreach (uop[i])
            if (uop[i].allocation_valid || uop[i].range_confirmed) owned_members++;
        return released_count == owned_members * range_size;
    endfunction

    // 抽象职责：判断局部成员资格；FOF的真实LQ进度由公共发送入口额外检查，不用前序WB替代。
    function bit can_issue(input int unsigned idx);
        if (idx >= data_uop_num || canceled) return 0;
        if (!uop[idx].range_confirmed || !uop[idx].initial_routed || !uop[idx].issue_pending ||
            uop[idx].issue_accepted || uop[idx].terminal) return 0;
        // ordered-store 初发按已接受历史推进；WB/replay会清accepted，不能据此重新锁住后继。
        // ordered-load 的全局LQ head由scheduler/发送保留入口补查，不在runtime复制指针。
        if (is_ordered && is_store && idx != 0 && uop[idx-1].fire_count == 0) return 0;
        return 1;
    endfunction

    // 抽象职责：只在合法迁移上改变成员与计数；INVALID 返回前不留部分修改。
    // 公共身份、active、恢复门控由 common_data::apply_vector_runtime_event 先校验。
    function memblock_vec_update_result_e apply(input memblock_vec_runtime_event_t ev);
        int unsigned idx, added;
        bit [MEMBLOCK_DUT_MAX_LS_ELEM-1:0] mask_bits;
        idx = ev.vuopIdx;
        if (ev.uid != uid || ev.dynamic_epoch != dynamic_epoch) return MEMBLOCK_VEC_INVALID;
        if (canceled && !(ev.kind inside {MEMBLOCK_VEC_RELEASE,MEMBLOCK_VEC_CANCEL}))
            return MEMBLOCK_VEC_STALE;
        case (ev.kind)
            MEMBLOCK_VEC_ENQUEUE: begin
                if (idx >= data_uop_num) return MEMBLOCK_VEC_INVALID;
                if ((is_store && ev.sq_start.value >= `MEMBLOCK_DUT_SQ_SIZE) ||
                    (!is_store && ev.lq_start.value >= `MEMBLOCK_DUT_LQ_SIZE)) return MEMBLOCK_VEC_INVALID;
                if (uop[idx].range_confirmed || uop[idx].allocation_valid) begin
                    if (uop[idx].sq_start != ev.sq_start ||
                        uop[idx].lq_start != ev.lq_start) return MEMBLOCK_VEC_INVALID;
                end
                if (uop[idx].range_confirmed) begin
                    return MEMBLOCK_VEC_DUPLICATE;
                end
                uop[idx].range_confirmed=1;
                uop[idx].sq_start=ev.sq_start;
                uop[idx].lq_start=ev.lq_start;
                enqueued_count++;
            end
            MEMBLOCK_VEC_ROUTE: begin
                if (idx >= data_uop_num || !uop[idx].range_confirmed)
                    return MEMBLOCK_VEC_INVALID;
                if (uop[idx].initial_routed) return MEMBLOCK_VEC_DUPLICATE;
                if (uop[idx].terminal) return MEMBLOCK_VEC_INVALID;
                uop[idx].initial_routed=1;
                uop[idx].issue_pending=1;
                routed_count++;
                initial_route_done=(routed_count == data_uop_num);
            end
            MEMBLOCK_VEC_ISSUE: begin
                if (!can_issue(idx)) return MEMBLOCK_VEC_INVALID;
                uop[idx].issue_pending=0;
                uop[idx].issue_accepted=1;
                uop[idx].feedback_success_seen=0;
                outstanding_count++;
                if (uop[idx].replay_pending) begin
                    uop[idx].replay_pending=0;
                    replay_pending_count--;
                end
            end
            MEMBLOCK_VEC_WRITEBACK: begin
                if (idx >= data_uop_num || !uop[idx].issue_accepted ||
                    uop[idx].terminal || ev.exception_vec != 0) return MEMBLOCK_VEC_INVALID;
                uop[idx].issue_accepted=0;
                uop[idx].written_back=1;
                uop[idx].terminal=1;
                uop[idx].success=1;
                uop[idx].wb_data=ev.wb_data;
                outstanding_count--;
                written_back_count++;
                // TODO(VEC_CH8_FOF_TIMING)：tail资格由真实LQ进度入口开放，不能由WB数量猜测。
            end
            MEMBLOCK_VEC_STORE_REPLAY: begin
                if (idx >= data_uop_num || !is_store || !uop[idx].issue_accepted ||
                    uop[idx].terminal || uop[idx].replay_pending ||
                    ev.replay_mask == 0 || (ev.replay_mask >> range_size) != 0)
                    return MEMBLOCK_VEC_INVALID;
                uop[idx].issue_accepted=0;
                uop[idx].issue_pending=1;
                uop[idx].replay_pending=1;
                uop[idx].replay_mask=ev.replay_mask;
                uop[idx].replay_mb_idx=ev.replay_mb_idx;
                uop[idx].replay_seq++;
                outstanding_count--;
                replay_pending_count++;
            end
            MEMBLOCK_VEC_FAULT: begin
                // 只结束本DATA的一次真实异常返回；宏不能正常成功，但其它成员资格不受广播kill。
                if (idx >= data_uop_num || !uop[idx].issue_accepted ||
                    uop[idx].terminal || ev.exception_vec == 0)
                    return MEMBLOCK_VEC_INVALID;
                uop[idx].issue_accepted=0;
                uop[idx].fault=1; uop[idx].terminal=1;
                uop[idx].exception_vec=ev.exception_vec;
                uop[idx].wb_data=ev.wb_data;
                outstanding_count--; fault_count++;
            end
            MEMBLOCK_VEC_CANCEL: begin
                if (canceled) return MEMBLOCK_VEC_DUPLICATE;
                foreach (uop[i]) begin
                    uop[i].issue_pending=0; uop[i].issue_accepted=0;
                    uop[i].replay_pending=0; uop[i].replay_mask=0;
                    uop[i].replay_mb_idx=0;
                    uop[i].canceled=1; uop[i].terminal=1;
                    uop[i].success=0;
                    uop[i].send_reserved=0; uop[i].send_lane_valid=0;
                end
                outstanding_count=0; replay_pending_count=0;
                fof_tail_pending=0; fof_tail_reserved=0; fof_tail_lane_valid=0;
                if (is_fof) fof_tail_canceled=1;
                canceled=1;
            end
            MEMBLOCK_VEC_RELEASE: begin
                if (idx >= data_uop_num || (!uop[idx].range_confirmed && !uop[idx].allocation_valid) || ev.count == 0 ||
                    ev.offset >= range_size || ev.count > range_size-ev.offset)
                    return MEMBLOCK_VEC_INVALID;
                mask_bits='0;
                for (int unsigned i=ev.offset; i<ev.offset+ev.count; i++) mask_bits[i]=1;
                // 整段重复允许幂等；新旧 entry 混合的重复 batch 是协议错误。
                if ((uop[idx].released_mask & mask_bits) == mask_bits) return MEMBLOCK_VEC_DUPLICATE;
                if ((uop[idx].released_mask & mask_bits) != 0) return MEMBLOCK_VEC_INVALID;
                added=$countones(mask_bits);
                uop[idx].released_mask |= mask_bits;
                released_count+=added;
            end
            MEMBLOCK_VEC_TAIL_ISSUE: begin
                if (!is_fof || !fof_tail_pending || fof_tail_issued || fof_tail_canceled ||
                    !fof_tail_prepared || !fof_tail_order_key_valid ||
                    !enq_done() || !initial_route_done || fault_count != 0)
                    return MEMBLOCK_VEC_INVALID;
                fof_tail_pending=0; fof_tail_issued=1;
            end
            MEMBLOCK_VEC_TAIL_WRITEBACK: begin
                if (!is_fof || !fof_tail_issued || fof_tail_written_back ||
                    fof_tail_canceled || ev.exception_vec != 0) return MEMBLOCK_VEC_INVALID;
                fof_tail_written_back=1;
                fof_final_vl=ev.final_vl;
            end
            default: return MEMBLOCK_VEC_INVALID;
        endcase
        return MEMBLOCK_VEC_APPLIED;
    endfunction
endclass
`endif
