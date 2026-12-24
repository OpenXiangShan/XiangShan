//=========================================================
//File name    : dispatch_monitor_event_adapter.sv
//Author       : OpenAI_Codex
//Module name  : dispatch_monitor_event_adapter
//Discribution : raw monitor fact adapter for dispatch framework
//Date         : 2026-05-19
//=========================================================
`ifndef DISPATCH_MONITOR_EVENT_ADAPTER__SV
`define DISPATCH_MONITOR_EVENT_ADAPTER__SV

class dispatch_monitor_event_adapter extends uvm_object;

    typedef struct {
        memblock_uid_t            uid;
        memblock_mmio_kind_e      kind;
        int unsigned              first_port_order;
    } memblock_mmio_tag_stage_t;

    typedef struct {
        bit                valid;
        memblock_uid_t     uid;
        int unsigned       dynamic_epoch;
        memblock_rob_key_t rob_key;
        memblock_sq_key_t  sq_key;
        int unsigned       issue_epoch;
        int unsigned       replay_seq;
        int unsigned       instance_flush_epoch;
        int unsigned       fault_flush_epoch;
        bit [8:0]          fu_op_type;
    } memblock_cbo_fault_late_sta_context_t;

    common_data_transaction data;
    lsq_commit_handler      monitor_commit_handler;
    memblock_vector_writeback_handler vector_wb_converter;

    // 仅诊断的物理槽→捕获分配身份绑定；版本切换清空，FLOW必须引用同一ALLOC。
    typedef struct {
        bit valid;
        memblock_uid_t uid;
        int unsigned dynamic_epoch;
        memblock_sync_pkg::dispatch_raw_vec_flow_t allocation;
    } vector_flow_binding_t;
    vector_flow_binding_t vector_flow_binding[16];
    longint unsigned vector_flow_observed_version;
    longint unsigned adapter_reset_serviced_epoch;
    // 每个 dispatch service sample 只允许一次 destructive raw-fence service。
    // C4 pending work 的唯一真源在 common_data_transaction，adapter 不再维护镜像队列。
    longint unsigned last_l2tlb_sfence_service_sample_seq;
    // 中文注释：StoreQueue 的 CBO storeMmio 是 level sideband。首拍完成唯一
    // active owner、STA/STD dispatch 和 behavior 校验后，连续同 ROB value 的后续
    // sample 可在 owner retire 后继续消费；低电平、值变化或 sample 不连续时清除。
    bit cbo_store_mmio_level_valid;
    bit [MEMBLOCK_ROB_VALUE_W-1:0] cbo_store_mmio_level_rob_value;
    longint unsigned cbo_store_mmio_level_last_sample_seq;
    memblock_uid_t cbo_store_mmio_level_uid;
    int unsigned cbo_store_mmio_level_dynamic_epoch;
    int unsigned cbo_store_mmio_level_first_flush_epoch;
    // 中文注释：首个已完整归属的 CBO STA0 fault raw 冻结旧动态实例身份。
    // owner terminal 后只允许同完整 ROB key 的 normal STA0 尾拍命中；任何 live
    // owner 均优先，防止 ROB 复用后的新实例被旧 context 吞掉。
    memblock_cbo_fault_late_sta_context_t
        cbo_fault_late_sta_context_by_rob[memblock_rob_map_key_t];

    `uvm_object_utils(dispatch_monitor_event_adapter)

    function new(string name = "dispatch_monitor_event_adapter");
        super.new(name);
        data = common_data_transaction::get();
        monitor_commit_handler = null;
        vector_wb_converter=memblock_vector_writeback_handler::type_id::create("vector_wb_converter");
        adapter_reset_serviced_epoch = 0;
        last_l2tlb_sfence_service_sample_seq = 0;
        reset_cbo_store_mmio_level_context();
        reset_cbo_fault_late_sta_context();
    endfunction:new

    function void bind_commit_handler(input lsq_commit_handler handler);
        monitor_commit_handler = handler;
    endfunction:bind_commit_handler

    // 中文注释：清除 CBO storeMmio 连续 level 的已验证 owner context。
    // 生产路径在 sideband 拉低时调用；soft directed 场景也显式调用以隔离场景。
    function void reset_cbo_store_mmio_level_context();
        cbo_store_mmio_level_valid = 1'b0;
        cbo_store_mmio_level_rob_value = '0;
        cbo_store_mmio_level_last_sample_seq = 0;
        cbo_store_mmio_level_uid = 0;
        cbo_store_mmio_level_dynamic_epoch = 0;
        cbo_store_mmio_level_first_flush_epoch = 0;
    endfunction:reset_cbo_store_mmio_level_context

    // 中文注释：soft directed 场景和 runtime reset 均可显式清除旧 CBO fault 身份。
    function void reset_cbo_fault_late_sta_context();
        cbo_fault_late_sta_context_by_rob.delete();
    endfunction:reset_cbo_fault_late_sta_context

    function int unsigned cbo_fault_late_sta_context_count();
        return cbo_fault_late_sta_context_by_rob.num();
    endfunction:cbo_fault_late_sta_context_count

    // 中文注释：只复用首拍已验证为 CBO 的连续 level。相同 sample 允许 deferred
    // raw 重试，下一 sample 允许 owner 已 retire；任何 identity/gap 变化都回到 resolver。
    function bit consume_held_cbo_store_mmio_level(
        input memblock_sync_pkg::dispatch_raw_ctrl_t raw
    );
        if (!cbo_store_mmio_level_valid) begin
            return 1'b0;
        end
        if (raw.store_mmio_rob_value != cbo_store_mmio_level_rob_value ||
            (raw.mmio_sample_seq != cbo_store_mmio_level_last_sample_seq &&
             raw.mmio_sample_seq != cbo_store_mmio_level_last_sample_seq + 1)) begin
            reset_cbo_store_mmio_level_context();
            return 1'b0;
        end
        cbo_store_mmio_level_last_sample_seq = raw.mmio_sample_seq;
        `uvm_info("MMIO_RAW",
                  $sformatf({"consume held CBO storeMmio uid=%0d dynamic_epoch=%0d ",
                             "ROB value=%0d first/current flush epoch=%0d/%0d sample=%0d"},
                            cbo_store_mmio_level_uid,
                            cbo_store_mmio_level_dynamic_epoch,
                            raw.store_mmio_rob_value,
                            cbo_store_mmio_level_first_flush_epoch,
                            raw.mmio_flush_epoch,
                            raw.mmio_sample_seq),
                  UVM_LOW)
        return 1'b1;
    endfunction:consume_held_cbo_store_mmio_level

    function void reset_l2tlb_sfence_state();
        // Runtime reset owns the epoch boundary. The adapter only clears its
        // package FIFO and common-data live-entry work; CSR context/history and
        // response-owner state remain owned by their direct writers.
        ensure_handles();
        last_l2tlb_sfence_service_sample_seq = 0;
        reset_cbo_fault_late_sta_context();
        if (memblock_sync_pkg::l2tlb_reset_active() &&
            memblock_sync_pkg::get_l2tlb_current_reset_epoch() != 0) begin
            longint unsigned reset_epoch;
            reset_epoch = memblock_sync_pkg::get_l2tlb_current_reset_epoch();
            data.assert_nonphysical_reset_safe_for_atomic("L2TLB/runtime reset");
            if (adapter_reset_serviced_epoch != reset_epoch) begin
                if (data.vector_terminal_required) data.notify_vector_rm(VECTOR_RM_RESET);
                memblock_sync_pkg::reset_l2tlb_adapter_runtime_state(reset_epoch);
                data.clear_dispatch_l2tlb_live_entries();
                data.clear_l2tlb_ppn_history();
                data.reset_pma_pmp_csr_replay_for_runtime_epoch();
                adapter_reset_serviced_epoch = reset_epoch;
                if ((memblock_sync_pkg::l2tlb_runtime_reset_required_ack_mask &
                     memblock_sync_pkg::MEMBLOCK_L2TLB_RESET_ACK_ADAPTER) != '0) begin
                    memblock_sync_pkg::acknowledge_l2tlb_runtime_reset(
                        memblock_sync_pkg::MEMBLOCK_L2TLB_RESET_ACK_ADAPTER,
                        reset_epoch,
                        "dispatch_monitor_event_adapter");
                end
            end
        end
    endfunction:reset_l2tlb_sfence_state

    function void ensure_handles();
        if (data == null) begin
            data = common_data_transaction::get();
        end
        if (monitor_commit_handler == null) begin
            // LSQ commit/deq/head lifecycle 只能有一个 owner；adapter fallback 也必须
            // 绑定 singleton，禁止创建第二个带独立 cursor/pointer 的 handler。
            monitor_commit_handler = lsq_commit_handler::get();
        end
    endfunction:ensure_handles

    function memblock_wb_event_t make_wb_event_base();
        ensure_handles();
        return data.make_empty_wb_event();
    endfunction:make_wb_event_base

    function bit raw_rob_to_key(input bit valid,
                                input bit flag,
                                input bit [MEMBLOCK_ROB_VALUE_W-1:0] value,
                                output memblock_rob_key_t key);
        key.flag  = flag;
        key.value = value;
        return valid;
    endfunction:raw_rob_to_key

    function bit raw_lq_to_key(input bit valid,
                               input bit flag,
                               input bit [MEMBLOCK_LQ_VALUE_W-1:0] value,
                               output memblock_lq_key_t key);
        key.flag  = flag;
        key.value = value;
        return valid;
    endfunction:raw_lq_to_key

    function bit raw_sq_to_key(input bit valid,
                               input bit flag,
                               input bit [MEMBLOCK_SQ_VALUE_W-1:0] value,
                               output memblock_sq_key_t key);
        key.flag  = flag;
        key.value = value;
        return valid;
    endfunction:raw_sq_to_key

    function bit event_has_active_uid(input memblock_wb_event_t wb_event);
        memblock_uid_t uid;

        ensure_handles();
        return data.resolve_uid_for_event(wb_event, uid);
    endfunction:event_has_active_uid

    function bit attach_atomic_final_wb_snapshot(
        ref memblock_wb_event_t wb_event,
        input memblock_rob_key_t raw_rob_key,
        input int unsigned sample_flush_epoch
    );
        memblock_uid_t uid;
        status_transaction status;

        ensure_handles();
        if (!data.lookup_active_uid_by_rob(raw_rob_key, uid) ||
            !data.is_atomic_uid(uid)) begin
            return 1'b0;
        end
        status = data.get_status(uid);
        if (!data.active_atomic_barrier_valid ||
            data.active_atomic_barrier_uid != uid ||
            !status.active || status.terminal_done || status.flushed ||
            status.issue_killed || status.redirect_pending ||
            !status.atomic_sta_fired_mask[0] ||
            !status.atomic_sta_issue_epoch_valid[0] ||
            sample_flush_epoch < status.sta_instance_flush_epoch) begin
            `uvm_fatal("ATOMIC_WB_ATTACH",
                       $sformatf("invalid atomic LDA0 owner uid=%0d barrier=%0d/%0d active/terminal/flushed/killed/redirect=%0d/%0d/%0d/%0d/%0d sta0=%0d epoch_valid=%0d sample/instance=%0d/%0d",
                                 uid, data.active_atomic_barrier_valid,
                                 data.active_atomic_barrier_uid,
                                 status.active, status.terminal_done,
                                 status.flushed, status.issue_killed,
                                 status.redirect_pending,
                                 status.atomic_sta_fired_mask[0],
                                 status.atomic_sta_issue_epoch_valid[0],
                                 sample_flush_epoch,
                                 status.sta_instance_flush_epoch))
        end
        wb_event.source = MEMBLOCK_WB_EVENT_SOURCE_ATOMIC_WB;
        wb_event.target = MEMBLOCK_ISSUE_TARGET_STA;
        wb_event.uid = uid;
        wb_event.has_uid = 1'b1;
        wb_event.rob_key = status.get_rob_key();
        wb_event.has_rob = 1'b1;
        wb_event.has_lq = 1'b0;
        wb_event.has_sq = 1'b0;
        wb_event.issue_epoch = status.atomic_sta_issue_epoch_by_slot[0];
        wb_event.has_issue_epoch = 1'b1;
        wb_event.replay_seq = status.replay_seq;
        wb_event.has_replay_seq = 1'b1;
        wb_event.dynamic_epoch = status.dynamic_epoch;
        wb_event.has_dynamic_epoch = 1'b1;
        wb_event.uop_index = 0;
        return 1'b1;
    endfunction:attach_atomic_final_wb_snapshot

    function bit attach_atomic_sta_feedback_snapshot(
        ref memblock_wb_event_t wb_event,
        input memblock_sync_pkg::dispatch_raw_iq_feedback_t raw
    );
        memblock_uid_t uid;
        status_transaction status;
        int unsigned slot;
        int unsigned issue_epoch;

        ensure_handles();
        if (!data.active_atomic_barrier_valid) begin
            return 1'b0;
        end
        uid = data.active_atomic_barrier_uid;
        status = data.get_status(uid);
        if (!data.is_atomic_uid(uid) || !status.active ||
            status.terminal_done || status.flushed || status.issue_killed ||
            status.redirect_pending ||
            !data.peek_next_atomic_feedback(uid, slot, issue_epoch)) begin
            return 1'b0;
        end
        // 原子慢反馈按真实握手的 STA 通道认领；其他通道反馈保留普通 SQ 处理。
        if (raw.port_id != status.atomic_sta_issue_pipe_index) begin
            return 1'b0;
        end
        if (!raw.hit) begin
            `uvm_fatal("ATOMIC_FEEDBACK_ATTACH",
                       $sformatf("atomic STA feedback must hit uid=%0d slot=%0d pipe=%0d",
                                 uid, slot, raw.port_id))
        end
        wb_event.valid = 1'b1;
        wb_event.source = MEMBLOCK_WB_EVENT_SOURCE_STA_FEEDBACK;
        wb_event.target = MEMBLOCK_ISSUE_TARGET_STA;
        wb_event.port_id = raw.port_id;
        wb_event.uid = uid;
        wb_event.has_uid = 1'b1;
        wb_event.rob_key = status.get_rob_key();
        wb_event.has_rob = 1'b1;
        wb_event.has_lq = 1'b0;
        wb_event.has_sq = 1'b0;
        wb_event.issue_epoch = issue_epoch;
        wb_event.has_issue_epoch = 1'b1;
        wb_event.replay_seq = status.replay_seq;
        wb_event.has_replay_seq = 1'b1;
        wb_event.dynamic_epoch = status.dynamic_epoch;
        wb_event.has_dynamic_epoch = 1'b1;
        wb_event.uop_index = slot;
        wb_event.iq_feedback_valid = 1'b1;
        wb_event.iq_feedback_hit = 1'b1;
        wb_event.iq_feedback_failed = 1'b0;
        wb_event.iq_feedback_flush_state = raw.flush_state;
        wb_event.cycle = raw.cycle;
        return 1'b1;
    endfunction:attach_atomic_sta_feedback_snapshot

    // 中文注释：唯一的 current issue snapshot owner。int-WB 先使用 ROB 精确 key 和
    // STD value-only 双 flag 分支；后续 IQ 只能扩展本函数，不能另建同名 API 或第二套 map owner。
    // 中文注释：把一个 active ROB 候选的当前 status/key 快照复制到 event。
    // strict_candidate=0 仅供 value-only 分支筛选候选；真正选中后仍必须以 strict=1 再校验。
    function bit fill_current_issue_snapshot(
        ref memblock_wb_event_t wb_event,
        input memblock_uid_t uid,
        input memblock_rob_key_t rob_key,
        input bit sample_flush_epoch_valid,
        input int unsigned sample_flush_epoch,
        input bit strict_candidate
    );
        status_transaction       status;
        main_control_transaction main_tr;
        memblock_rob_key_t       canonical_rob_key;
        memblock_lq_key_t        lq_key;
        memblock_sq_key_t        sq_key;
        memblock_uid_t            mapped_uid;
        int unsigned              target_epoch;
        int unsigned              active_instance_flush_epoch;

        status = data.get_status(uid);
        if (!status.active || status.terminal_done || status.flushed ||
            status.issue_killed || status.redirect_pending) begin
            if (strict_candidate) begin
                `uvm_fatal("INT_WB_ATTACH",
                           $sformatf("ROB candidate is not current: uid=%0d active=%0d terminal=%0d flushed=%0d killed=%0d redirect_pending=%0d",
                                     uid, status.active, status.terminal_done, status.flushed,
                                     status.issue_killed, status.redirect_pending))
            end
            return 1'b0;
        end
        if (!data.target_dispatched(status, wb_event.target)) begin
            if (strict_candidate) begin
                `uvm_fatal("INT_WB_ATTACH",
                           $sformatf("writeback target was not dispatched: uid=%0d target=%0d",
                                     uid, wb_event.target))
            end
            return 1'b0;
        end

        if (sample_flush_epoch_valid) begin
            if (sample_flush_epoch > memblock_sync_pkg::dispatch_flush_epoch) begin
                `uvm_fatal("INT_WB_ATTACH",
                           $sformatf("raw sample flush epoch is from the future: sample=%0d current=%0d",
                                     sample_flush_epoch, memblock_sync_pkg::dispatch_flush_epoch))
            end
            if (!status.get_target_instance_flush_epoch(wb_event.target,
                                                        active_instance_flush_epoch)) begin
                if (strict_candidate) begin
                    `uvm_fatal("INT_WB_ATTACH",
                               $sformatf("uid=%0d target=%0d has no active instance flush epoch",
                                         uid, wb_event.target))
                end
                return 1'b0;
            end
            // raw epoch 不能早于该 target 最近一次真实 issue；不能只比较当前全局 epoch，
            // 因为未被 redirect 杀死的老指令可能在年轻指令 redirect 后才写回。
            if (sample_flush_epoch < active_instance_flush_epoch) begin
                if (strict_candidate) begin
                    `uvm_fatal("INT_WB_ATTACH",
                               $sformatf("raw sample epoch is older than current target instance: uid=%0d target=%0d sample=%0d instance=%0d",
                                         uid, wb_event.target, sample_flush_epoch,
                                         active_instance_flush_epoch))
                end
                return 1'b0;
            end
        end

        canonical_rob_key = status.get_rob_key();
        if (canonical_rob_key.flag != rob_key.flag || canonical_rob_key.value != rob_key.value) begin
            `uvm_fatal("INT_WB_ATTACH",
                       $sformatf("ROB key owner mismatch uid=%0d raw=%0d/%0d status=%0d/%0d",
                                 uid, rob_key.flag, rob_key.value,
                                 canonical_rob_key.flag, canonical_rob_key.value))
        end

        main_tr = data.get_main_transaction(uid);
        if (wb_event.source == MEMBLOCK_WB_EVENT_SOURCE_LOAD_WB &&
            wb_event.target == MEMBLOCK_ISSUE_TARGET_LOAD &&
            wb_event.port_id == 0 &&
            main_tr.op_class == MEMBLOCK_OP_CLASS_AMO) begin
            `uvm_fatal("INT_WB_LDA0_AMO",
                       $sformatf("LDA0 is owned by unsupported AMO uid=%0d; do not enter LOAD/LQ lifecycle", uid))
        end

        target_epoch = status.get_target_issue_epoch(wb_event.target);
        if (target_epoch == 0) begin
            if (strict_candidate) begin
                `uvm_fatal("INT_WB_ATTACH",
                           $sformatf("current issue snapshot has no issue_epoch: uid=%0d target=%0d",
                                     uid, wb_event.target))
            end
            return 1'b0;
        end

        case (wb_event.target)
            MEMBLOCK_ISSUE_TARGET_LOAD: begin
                lq_key.flag = status.lqIdx_flag;
                lq_key.value = status.lqIdx_value;
                if (!data.is_valid_lq_key(lq_key)) begin
                    `uvm_fatal("INT_WB_ATTACH", $sformatf("LOAD uid=%0d has incomplete LQ key", uid))
                end
                if (status.active_lq_mapped) begin
                    if (!data.lookup_active_uid_by_lq(lq_key, mapped_uid) || mapped_uid != uid) begin
                        `uvm_fatal("INT_WB_ATTACH", $sformatf("LOAD LQ owner mismatch uid=%0d", uid))
                    end
                end else begin
                    // 中文注释：真实 lqDeq 会先释放可复用的物理 LQ owner map；后到的
                    // scalar Load WB 已由 ROB、issue epoch 和 flush provenance 唯一归属当前 UID，
                    // 此处只复用 status 保留的历史 LQ identity，不能再按可能复用的 live map 反查。
                    if (!status.lsq_deq) begin
                        if (strict_candidate) begin
                            `uvm_fatal("INT_WB_ATTACH",
                                       $sformatf("LOAD uid=%0d lost active LQ mapping before lqDeq", uid))
                        end
                        return 1'b0;
                    end
                end
                wb_event.lq_key = lq_key;
                wb_event.has_lq = 1'b1;
            end
            MEMBLOCK_ISSUE_TARGET_STA,
            MEMBLOCK_ISSUE_TARGET_STD: begin
                sq_key.flag = status.sqIdx_flag;
                sq_key.value = status.sqIdx_value;
                if (!data.is_valid_sq_key(sq_key)) begin
                    `uvm_fatal("INT_WB_ATTACH", $sformatf("STORE uid=%0d has incomplete SQ key", uid))
                end
                if (status.active_sq_mapped) begin
                    if (!data.lookup_active_uid_by_sq(sq_key, mapped_uid) || mapped_uid != uid) begin
                        `uvm_fatal("INT_WB_ATTACH", $sformatf("STORE SQ owner mismatch uid=%0d", uid))
                    end
                end else begin
                    // 中文注释：真实 sqDeq 可以先释放并复用物理 SQ owner map。STA/STD
                    // raw 已由完整 ROB、target issue epoch 和 flush provenance 归属当前 UID
                    // 时，只复用 status 保留的历史 SQ identity；未观察到 deq 仍严格拒绝。
                    if (!status.lsq_deq) begin
                        if (strict_candidate) begin
                            `uvm_fatal("INT_WB_ATTACH",
                                       $sformatf("STORE uid=%0d lost active SQ mapping before sqDeq", uid))
                        end
                        return 1'b0;
                    end
                end
                wb_event.sq_key = sq_key;
                wb_event.has_sq = 1'b1;
            end
            default: `uvm_fatal("INT_WB_ATTACH", $sformatf("unsupported snapshot target=%0d", wb_event.target))
        endcase

        wb_event.uid = uid;
        wb_event.has_uid = 1'b1;
        wb_event.rob_key = canonical_rob_key;
        wb_event.has_rob = 1'b1;
        wb_event.issue_epoch = target_epoch;
        wb_event.has_issue_epoch = 1'b1;
        wb_event.replay_seq = status.replay_seq;
        wb_event.has_replay_seq = 1'b1;
        wb_event.dynamic_epoch = status.dynamic_epoch;
        wb_event.has_dynamic_epoch = 1'b1;
        return 1'b1;
    endfunction:fill_current_issue_snapshot

    function void attach_current_issue_snapshot(
        ref memblock_wb_event_t wb_event,
        input bit rob_value_only_without_flag = 1'b0,
        input bit sample_flush_epoch_valid = 1'b0,
        input int unsigned sample_flush_epoch = 0
    );
        memblock_uid_t uid;
        memblock_rob_key_t rob_key;
        memblock_wb_event_t candidate;

        ensure_handles();
        if (!wb_event.valid) begin
            `uvm_fatal("INT_WB_ATTACH", "attach_current_issue_snapshot requires valid event")
        end
        if (sample_flush_epoch_valid && sample_flush_epoch > memblock_sync_pkg::dispatch_flush_epoch) begin
            `uvm_fatal("INT_WB_ATTACH", "snapshot attach received a future sample epoch")
        end

        // 中文注释：V2 STA IQ feedback 只携带 SQ。先用当前 active SQ mapping
        // 反查 owner，再复用公共 ROB/target snapshot 检查补齐 event 身份。
        if (wb_event.source == MEMBLOCK_WB_EVENT_SOURCE_STA_FEEDBACK &&
            wb_event.target == MEMBLOCK_ISSUE_TARGET_STA &&
            wb_event.has_sq && !wb_event.has_rob && !wb_event.has_lq) begin
            memblock_uid_t iq_uid;
            status_transaction iq_status;
            memblock_sq_key_t canonical_sq;
            memblock_wb_event_t iq_candidate;

            if (!data.is_valid_sq_key(wb_event.sq_key)) begin
                `uvm_fatal("IQ_FEEDBACK_ATTACH",
                           $sformatf("STA IQ raw SQ key is incomplete=%0d/%0d",
                                     wb_event.sq_key.flag, wb_event.sq_key.value))
            end
            if (!data.lookup_active_uid_by_sq(wb_event.sq_key, iq_uid)) begin
                `uvm_fatal("IQ_FEEDBACK_ATTACH",
                           $sformatf("no active uid for STA IQ SQ key=%0d/%0d",
                                     wb_event.sq_key.flag, wb_event.sq_key.value))
            end
            iq_status = data.get_status(iq_uid);
            canonical_sq.flag  = iq_status.sqIdx_flag;
            canonical_sq.value = iq_status.sqIdx_value;
            if (!iq_status.active_sq_mapped ||
                !iq_status.sta_dispatched ||
                canonical_sq.flag != wb_event.sq_key.flag ||
                canonical_sq.value != wb_event.sq_key.value) begin
                `uvm_fatal("IQ_FEEDBACK_ATTACH",
                           $sformatf("STA IQ SQ owner mismatch uid=%0d raw=%0d/%0d status=%0d/%0d mapped=%0d",
                                     iq_uid,
                                     wb_event.sq_key.flag, wb_event.sq_key.value,
                                     canonical_sq.flag, canonical_sq.value,
                                     iq_status.active_sq_mapped))
            end
            iq_candidate = wb_event;
            iq_candidate.uid = iq_uid;
            iq_candidate.has_uid = 1'b1;
            iq_candidate.rob_key = iq_status.get_rob_key();
            iq_candidate.has_rob = 1'b1;
            if (!fill_current_issue_snapshot(iq_candidate,
                                             iq_uid,
                                             iq_candidate.rob_key,
                                             1'b0,
                                             0,
                                             1'b1)) begin
                `uvm_fatal("IQ_FEEDBACK_ATTACH", "STA IQ current snapshot validation failed")
            end
            wb_event = iq_candidate;
            return;
        end

        if (rob_value_only_without_flag) begin
            if (wb_event.has_rob) begin
                `uvm_fatal("INT_WB_ATTACH", "STD value-only event must not claim a ROB flag")
            end
            begin : attach_value_only_candidates
                memblock_uid_t uid0;
                memblock_uid_t uid1;
                memblock_wb_event_t candidate0;
                memblock_wb_event_t candidate1;
                bit hit0;
                bit hit1;

                hit0 = probe_std_candidate(wb_event, 1'b0, wb_event.rob_key.value,
                                           sample_flush_epoch_valid, sample_flush_epoch,
                                           uid0, candidate0);
                hit1 = probe_std_candidate(wb_event, 1'b1, wb_event.rob_key.value,
                                           sample_flush_epoch_valid, sample_flush_epoch,
                                           uid1, candidate1);
                if (hit0 && hit1) begin
                    `uvm_fatal("INT_WB_STD_KEY", "STD value-only attach has two valid candidates")
                end
                if (!hit0 && !hit1) begin
                    `uvm_fatal("INT_WB_STD_KEY", "STD value-only attach has no valid candidate")
                end
                wb_event = hit0 ? candidate0 : candidate1;
            end
            return;
        end

        if (!wb_event.has_rob) begin
            `uvm_fatal("INT_WB_ATTACH", "ROB snapshot attach requires a complete raw ROB key")
        end
        rob_key = wb_event.rob_key;
        if (!data.lookup_active_uid_by_rob(rob_key, uid)) begin
            `uvm_fatal("INT_WB_ATTACH",
                       $sformatf("no active uid for ROB key=%0d/%0d", rob_key.flag, rob_key.value))
        end
        candidate = wb_event;
        if (!fill_current_issue_snapshot(candidate, uid, rob_key,
                                         sample_flush_epoch_valid, sample_flush_epoch, 1'b1)) begin
            `uvm_fatal("INT_WB_ATTACH", "ROB candidate failed current snapshot validation")
        end
        wb_event = candidate;
    endfunction:attach_current_issue_snapshot

    // 中文注释：terminal UID 仍保留 active SQ map 到 fault retire 前。该 helper 仅消费
    // 已由 SQ 和 terminal status 双重证明的迟到 STA IQ feedback；无 owner、SQ 不一致和
    // 非 terminal 情况一律返回 0，继续走严格 current attach。
    function bit try_drop_terminal_sta_iq_feedback(
        input memblock_wb_event_t wb_event
    );
        memblock_uid_t     uid;
        status_transaction status;
        memblock_sq_key_t  canonical_sq;

        ensure_handles();
        if (!wb_event.valid ||
            wb_event.source != MEMBLOCK_WB_EVENT_SOURCE_STA_FEEDBACK ||
            wb_event.target != MEMBLOCK_ISSUE_TARGET_STA ||
            !wb_event.has_sq || wb_event.has_rob || wb_event.has_lq) begin
            return 1'b0;
        end
        if (!data.lookup_active_uid_by_sq(wb_event.sq_key, uid)) begin
            return 1'b0;
        end
        status = data.get_status(uid);
        canonical_sq.flag = status.sqIdx_flag;
        canonical_sq.value = status.sqIdx_value;
        if (!status.active_sq_mapped || canonical_sq != wb_event.sq_key ||
            !(status.fault || status.exception_pending || status.terminal_done)) begin
            return 1'b0;
        end
        `uvm_info("STA_IQ_TERMINAL_DROP",
                  $sformatf("consume terminal STA IQ feedback uid=%0d sq=%0d/%0d fault=%0d exception_pending=%0d terminal_done=%0d sta_dispatched=%0d",
                            uid, wb_event.sq_key.flag, wb_event.sq_key.value,
                            status.fault, status.exception_pending,
                            status.terminal_done, status.sta_dispatched),
                  UVM_LOW)
        return 1'b1;
    endfunction:try_drop_terminal_sta_iq_feedback

    // 中文注释：fault raw 的 current-first 非 fatal probe。预期的 replay/redirect 状态
    // 仅返回 0；坏 key、owner 不一致和 future sample 仍由 fill helper 保持 fatal。
    function bit try_attach_current_issue_snapshot(
        ref memblock_wb_event_t wb_event,
        input bit sample_flush_epoch_valid = 1'b0,
        input int unsigned sample_flush_epoch = 0
    );
        memblock_uid_t      uid;
        memblock_wb_event_t candidate;

        ensure_handles();
        if (!wb_event.valid || !wb_event.has_rob) begin
            return 1'b0;
        end
        if (sample_flush_epoch_valid &&
            sample_flush_epoch > memblock_sync_pkg::dispatch_flush_epoch) begin
            `uvm_fatal("INT_WB_ATTACH", "current snapshot probe received a future sample epoch")
        end
        if (!data.lookup_active_uid_by_rob(wb_event.rob_key, uid)) begin
            return 1'b0;
        end
        candidate = wb_event;
        if (!fill_current_issue_snapshot(candidate, uid, candidate.rob_key,
                                         sample_flush_epoch_valid,
                                         sample_flush_epoch, 1'b0)) begin
            return 1'b0;
        end
        wb_event = candidate;
        return 1'b1;
    endfunction:try_attach_current_issue_snapshot

    // 中文注释：已进入 fault 的 active UID 收到重复 STA fault raw 时，只补全 event
    // 让 writeback handler 幂等 drop；不读取 tombstone，也不改变已有 exception。
    function bit try_attach_existing_sta_fault_snapshot(
        ref memblock_wb_event_t wb_event,
        input int unsigned sample_flush_epoch
    );
        memblock_uid_t      uid;
        memblock_sq_key_t   sq_key;
        memblock_uid_t      mapped_uid;
        status_transaction  status;
        int unsigned        target_flush_epoch;

        ensure_handles();
        if (!wb_event.valid || !wb_event.has_exception || !wb_event.has_rob) begin
            return 1'b0;
        end
        if (sample_flush_epoch > memblock_sync_pkg::dispatch_flush_epoch) begin
            `uvm_fatal("INT_WB_ATTACH", "terminal STA fault sample epoch is from the future")
        end
        if (!data.lookup_active_uid_by_rob(wb_event.rob_key, uid)) begin
            return 1'b0;
        end
        status = data.get_status(uid);
        if (!status.active || !(status.fault || status.exception_pending ||
                                status.terminal_done) ||
            !status.active_sq_mapped || status.get_rob_key() != wb_event.rob_key ||
            status.sta_issue_epoch == 0 ||
            !status.get_target_instance_flush_epoch(MEMBLOCK_ISSUE_TARGET_STA,
                                                    target_flush_epoch) ||
            sample_flush_epoch < target_flush_epoch) begin
            return 1'b0;
        end
        sq_key.flag = status.sqIdx_flag;
        sq_key.value = status.sqIdx_value;
        if (!data.is_valid_sq_key(sq_key) ||
            !data.lookup_active_uid_by_sq(sq_key, mapped_uid) || mapped_uid != uid) begin
            `uvm_fatal("INT_WB_ATTACH",
                       $sformatf("terminal STA fault SQ owner mismatch uid=%0d", uid))
        end
        wb_event.uid = uid;
        wb_event.has_uid = 1'b1;
        wb_event.sq_key = sq_key;
        wb_event.has_sq = 1'b1;
        wb_event.issue_epoch = status.sta_issue_epoch;
        wb_event.has_issue_epoch = 1'b1;
        wb_event.replay_seq = status.replay_seq;
        wb_event.has_replay_seq = 1'b1;
        wb_event.dynamic_epoch = status.dynamic_epoch;
        wb_event.has_dynamic_epoch = 1'b1;
        return 1'b1;
    endfunction:try_attach_existing_sta_fault_snapshot

    // 中文注释：current STA snapshot 已因 replay 清除时，fault raw 才能从同 UID
    // tombstone history 恢复旧身份。normal raw 从不调用本 helper。
    function bit attach_sta_late_fault_snapshot(
        ref memblock_wb_event_t wb_event,
        input int unsigned sample_flush_epoch
    );
        memblock_uid_t                    uid;
        memblock_sta_late_fault_tombstone_t tombstone;

        ensure_handles();
        if (!wb_event.valid || !wb_event.has_exception || !wb_event.has_rob) begin
            return 1'b0;
        end
        if (sample_flush_epoch > memblock_sync_pkg::dispatch_flush_epoch) begin
            `uvm_fatal("INT_WB_ATTACH", "late STA fault sample epoch is from the future")
        end
        if (!data.lookup_active_uid_by_rob(wb_event.rob_key, uid) ||
            !data.read_sta_late_fault_tombstone(uid, wb_event.rob_key,
                                                sample_flush_epoch, tombstone)) begin
            return 1'b0;
        end
        wb_event.uid = uid;
        wb_event.has_uid = 1'b1;
        wb_event.rob_key = tombstone.rob_key;
        wb_event.has_rob = 1'b1;
        wb_event.sq_key = tombstone.sq_key;
        wb_event.has_sq = 1'b1;
        wb_event.issue_epoch = tombstone.issue_epoch;
        wb_event.has_issue_epoch = 1'b1;
        wb_event.replay_seq = tombstone.replay_seq;
        wb_event.has_replay_seq = 1'b1;
        wb_event.dynamic_epoch = tombstone.dynamic_epoch;
        wb_event.has_dynamic_epoch = 1'b1;
        `uvm_info("STA_LATE_TOMBSTONE",
                  $sformatf("attach late fault uid=%0d issue_epoch=%0d replay_seq=%0d flush_epoch=%0d",
                            uid, tombstone.issue_epoch, tombstone.replay_seq,
                            tombstone.target_flush_epoch),
                  UVM_LOW)
        return 1'b1;
    endfunction:attach_sta_late_fault_snapshot

    // 中文注释：对一个可能的 STD ROB flag 做一次有限候选检查。
    // active ROB 命中后先按 STD target/status/SQ owner/实例 epoch 过滤，再参与唯一性判断；
    // 因而另一 flag 命中一个非 STD uid 时不会误触发“双候选” fatal。
    function bit probe_std_candidate(
        input memblock_wb_event_t template_event,
        input bit rob_flag,
        input bit [MEMBLOCK_ROB_VALUE_W-1:0] rob_value,
        input bit sample_flush_epoch_valid,
        input int unsigned sample_flush_epoch,
        output memblock_uid_t uid,
        output memblock_wb_event_t candidate
    );
        memblock_rob_key_t rob_key;

        uid = 0;
        candidate = template_event;
        rob_key.flag = rob_flag;
        rob_key.value = rob_value;
        candidate.rob_key = rob_key;
        candidate.has_rob = 1'b0;
        if (!data.lookup_active_uid_by_rob(rob_key, uid)) begin
            return 1'b0;
        end
        // STD value-only raw 只能归属于尚未消费本次真实 STD writeback 的 owner。
        // std_writeback 可能先于 std_fault 在 fault barrier 中间态置位，因此不能只依赖
        // target_entry_done() 的 pass/fault 判断。
        begin
            status_transaction status;

            status = data.get_status(uid);
            if (status.std_writeback || status.std_pass || status.std_fault) begin
                return 1'b0;
            end
        end
        return fill_current_issue_snapshot(candidate, uid, rob_key,
                                           sample_flush_epoch_valid,
                                           sample_flush_epoch,
                                           1'b0);
    endfunction:probe_std_candidate

    // 中文注释：value-only STD 无法只凭端口恢复 ROB flag。发生零候选 fatal 时，
    // 该 helper 只读取两个完整 key 的当前 owner/status，输出可复现诊断；不改变
    // active map、status 或 raw queue，避免诊断本身掩盖真实无主写回。
    function string describe_std_value_only_candidates(
        input memblock_sync_pkg::dispatch_raw_int_wb_t raw
    );
        string detail;

        detail = "";
        for (int unsigned flag_idx = 0; flag_idx < 2; flag_idx++) begin
            memblock_rob_key_t rob_key;
            memblock_uid_t uid;

            rob_key.flag = flag_idx[0];
            rob_key.value = raw.rob_value;
            if (data.lookup_active_uid_by_rob(rob_key, uid)) begin
                status_transaction status;
                int unsigned std_instance_flush_epoch;
                bit std_instance_flush_epoch_valid;

                status = data.get_status(uid);
                std_instance_flush_epoch_valid = status.get_target_instance_flush_epoch(
                    MEMBLOCK_ISSUE_TARGET_STD,
                    std_instance_flush_epoch
                );
                detail = {detail,
                          $sformatf(" flag=%0d uid=%0d active=%0d enq=%0d std_dispatched=%0d std_wb=%0d fault=%0d terminal=%0d flushed=%0d redirect=%0d killed=%0d std_issue_epoch=%0d std_instance_epoch_valid=%0d std_instance_epoch=%0d",
                                    rob_key.flag,
                                    uid,
                                    status.active,
                                    status.enq,
                                    status.std_dispatched,
                                    status.std_writeback,
                                    status.fault,
                                    status.terminal_done,
                                    status.flushed,
                                    status.redirect_pending,
                                    status.issue_killed,
                                    status.std_issue_epoch,
                                    std_instance_flush_epoch_valid,
                                    std_instance_flush_epoch)};
            end else begin
                detail = {detail, $sformatf(" flag=%0d no_active_owner", rob_key.flag)};
            end
        end
        return detail;
    endfunction:describe_std_value_only_candidates

    // STD raw只携带ROB value。active redirect期间，若两个可能flag下存在的
    // active owner全部属于被flush范围，则该raw无需先恢复完整key即可判定为迟到事件。
    function bit std_raw_covered_by_active_redirect(
        input memblock_sync_pkg::dispatch_raw_int_wb_t raw
    );
        bit active_owner_seen;
        bit uncovered_owner_seen;

        if (!data.active_redirect.valid) begin
            return 1'b0;
        end
        active_owner_seen = 1'b0;
        uncovered_owner_seen = 1'b0;
        for (int unsigned flag_idx = 0; flag_idx < 2; flag_idx++) begin
            memblock_rob_key_t rob_key;
            memblock_uid_t uid;

            rob_key.flag = flag_idx[0];
            rob_key.value = raw.rob_value;
            if (!data.lookup_active_uid_by_rob(rob_key, uid)) begin
                continue;
            end
            active_owner_seen = 1'b1;
            if (!rob_order_util::rob_need_flush(rob_key, data.active_redirect)) begin
                uncovered_owner_seen = 1'b1;
            end
        end
        return active_owner_seen && !uncovered_owner_seen;
    endfunction:std_raw_covered_by_active_redirect

    function bit std_raw_owned_by_fault(
        input memblock_sync_pkg::dispatch_raw_int_wb_t raw
    );
        for (int unsigned flag_idx = 0; flag_idx < 2; flag_idx++) begin
            memblock_rob_key_t rob_key;
            memblock_uid_t uid;

            rob_key.flag = flag_idx[0];
            rob_key.value = raw.rob_value;
            if (data.lookup_active_uid_by_rob(rob_key, uid)) begin
                status_transaction status;
                status = data.get_status(uid);
                if (status.fault || status.exception_pending || status.issue_killed ||
                    status.flushed || status.redirect_pending) begin
                    `uvm_info("DISP_MON_ADAPT",
                              $sformatf("drop stale STD raw owned by fault uid=%0d rob=%0d/%0d port=%0d",
                                        uid, rob_key.flag, rob_key.value, raw.port_id), UVM_LOW)
                    return 1'b1;
                end
            end
        end
        return 1'b0;
    endfunction:std_raw_owned_by_fault

    // 抽象职责：normal STD owner 不存在时，确认 value-only raw 是否属于已删除
    // fault STD 的短时流水线残留。先 probe 两个 active ROB flag，保证 live owner
    // 永远优先；tombstone 仅消费 raw，不回写 status 或 LSQ 资源。
    function bit try_drop_std_raw_by_tombstone(
        input memblock_sync_pkg::dispatch_raw_int_wb_t raw,
        input memblock_wb_event_t template_event
    );
        memblock_wb_event_t                   candidate0;
        memblock_wb_event_t                   candidate1;
        memblock_std_late_raw_tombstone_t     tombstone0;
        memblock_std_late_raw_tombstone_t     tombstone1;
        memblock_uid_t                        uid0;
        memblock_uid_t                        uid1;
        memblock_rob_key_t                    rob_key0;
        memblock_rob_key_t                    rob_key1;
        bit                                   live0;
        bit                                   live1;
        bit                                   tombstone_hit0;
        bit                                   tombstone_hit1;

        live0 = probe_std_candidate(template_event, 1'b0, raw.rob_value,
                                    1'b1, raw.sample_flush_epoch,
                                    uid0, candidate0);
        live1 = probe_std_candidate(template_event, 1'b1, raw.rob_value,
                                    1'b1, raw.sample_flush_epoch,
                                    uid1, candidate1);
        if (live0 || live1) begin
            return 1'b0;
        end
        rob_key0.flag = 1'b0;
        rob_key0.value = raw.rob_value;
        rob_key1.flag = 1'b1;
        rob_key1.value = raw.rob_value;
        tombstone_hit0 = data.read_std_late_raw_tombstone(rob_key0, tombstone0);
        tombstone_hit1 = data.read_std_late_raw_tombstone(rob_key1, tombstone1);
        if (tombstone_hit0 && tombstone_hit1) begin
            `uvm_fatal("INT_WB_STD_KEY",
                       $sformatf("STD ROB value=%0d has two late tombstone candidates uid0=%0d uid1=%0d",
                                 raw.rob_value, tombstone0.uid, tombstone1.uid))
        end
        if (!tombstone_hit0 && !tombstone_hit1) begin
            return 1'b0;
        end
        if (tombstone_hit0) begin
            `uvm_info("DISP_MON_ADAPT",
                      $sformatf("drop late STD raw tombstone uid=%0d dynamic_epoch=%0d rob=%0d/%0d redirect_epoch=%0d port=%0d",
                                tombstone0.uid, tombstone0.dynamic_epoch,
                                rob_key0.flag, rob_key0.value,
                                tombstone0.redirect_epoch, raw.port_id),
                      UVM_LOW)
        end else begin
            `uvm_info("DISP_MON_ADAPT",
                      $sformatf("drop late STD raw tombstone uid=%0d dynamic_epoch=%0d rob=%0d/%0d redirect_epoch=%0d port=%0d",
                                tombstone1.uid, tombstone1.dynamic_epoch,
                                rob_key1.flag, rob_key1.value,
                                tombstone1.redirect_epoch, raw.port_id),
                      UVM_LOW)
        end
        return 1'b1;
    endfunction:try_drop_std_raw_by_tombstone

    function void resolve_std_uid_by_rob_value_only(
        input memblock_sync_pkg::dispatch_raw_int_wb_t raw,
        ref memblock_wb_event_t wb_event
    );
        wb_event.rob_key.flag = 1'b0;
        wb_event.rob_key.value = raw.rob_value;
        wb_event.has_rob = 1'b0;
        begin : resolve_candidates
            memblock_uid_t uid0;
            memblock_uid_t uid1;
            memblock_wb_event_t candidate0;
            memblock_wb_event_t candidate1;
            bit hit0;
            bit hit1;

            hit0 = probe_std_candidate(wb_event, 1'b0, raw.rob_value,
                                       1'b1, raw.sample_flush_epoch,
                                       uid0, candidate0);
            hit1 = probe_std_candidate(wb_event, 1'b1, raw.rob_value,
                                       1'b1, raw.sample_flush_epoch,
                                       uid1, candidate1);
            if (hit0 && hit1) begin
                `uvm_fatal("INT_WB_STD_KEY",
                           $sformatf("STD ROB value=%0d has two valid active STD flag candidates uid0=%0d uid1=%0d",
                                     raw.rob_value, uid0, uid1))
            end
            if (!hit0 && !hit1) begin
                `uvm_fatal("INT_WB_STD_KEY",
                           $sformatf("STD ROB value=%0d has zero valid active STD flag candidates raw_epoch=%0d current_epoch=%0d active_redirect=%0d cancel_records=%0d:%s",
                                     raw.rob_value,
                                     raw.sample_flush_epoch,
                                     memblock_sync_pkg::dispatch_flush_epoch,
                                     data.active_redirect.valid,
                                     data.cancel_record_q.size(),
                                     describe_std_value_only_candidates(raw)))
            end
            if (hit0) begin
                wb_event = candidate0;
            end else begin
                wb_event = candidate1;
            end
        end
    endfunction:resolve_std_uid_by_rob_value_only

    function void check_raw_int_wb_capability(input memblock_sync_pkg::dispatch_raw_int_wb_t raw);
        bit [23:0] allowed_exception_mask;
        bit        trigger_check_en;

        allowed_exception_mask = 24'b0;
        trigger_check_en = seq_csr_common::get_trigger_check_en();
        if (raw.source_kind == memblock_sync_pkg::MEMBLOCK_INT_WB_SOURCE_INVALID) begin
            `uvm_fatal("INT_WB_CAP", "valid raw event has INVALID source_kind")
        end
        case (raw.source_kind)
            memblock_sync_pkg::MEMBLOCK_INT_WB_SOURCE_SCALAR_LDA: begin
                if (raw.port_id > 2 || !raw.rob_valid || raw.rob_value_only_without_flag ||
                    raw.lq_valid || raw.sq_valid || !raw.key_needs_state_lookup ||
                    !raw.replay_inst_valid || !raw.flush_pipe_valid ||
                    (trigger_check_en && !raw.trigger_valid)) begin
                    `uvm_fatal("INT_WB_CAP", $sformatf("invalid SCALAR_LDA raw capability lane=%0d", raw.port_id))
                end
                if (raw.port_id == 0) begin
                    // 中文注释：f2145ad6的新V2 LDA0实际导出全部24位异常；
                    // 仅更新物理端口能力，保留其余lane限制和下游异常正确性检查。
                    allowed_exception_mask = 24'hFFFFFF;
                end else begin
                    allowed_exception_mask = 24'h282038;
                end
            end
            memblock_sync_pkg::MEMBLOCK_INT_WB_SOURCE_STA: begin
                if (raw.port_id > 1 || !raw.rob_valid || raw.rob_value_only_without_flag ||
                    raw.lq_valid || raw.sq_valid || !raw.key_needs_state_lookup ||
                    raw.replay_inst_valid || (trigger_check_en && !raw.trigger_valid) ||
                    raw.flush_pipe_valid != (raw.port_id == 0) ||
                    raw.replay_inst || (!raw.flush_pipe_valid && raw.flush_pipe)) begin
                    `uvm_fatal("INT_WB_CAP", $sformatf("invalid STA raw capability lane=%0d", raw.port_id))
                end
                if (raw.port_id == 0) begin
                    allowed_exception_mask = 24'hffffff;
                end else begin
                    allowed_exception_mask = 24'h8880C8;
                end
            end
            memblock_sync_pkg::MEMBLOCK_INT_WB_SOURCE_STD: begin
                if (raw.port_id > 1 || raw.rob_valid || !raw.rob_value_only_without_flag ||
                    raw.lq_valid || raw.sq_valid || !raw.key_needs_state_lookup ||
                    raw.replay_inst_valid || raw.flush_pipe_valid ||
                    (trigger_check_en && (raw.trigger_valid || raw.trigger != 4'hf)) ||
                    raw.replay_inst || raw.flush_pipe ||
                    raw.exception_vec != 24'b0) begin
                    `uvm_fatal("INT_WB_CAP", $sformatf("invalid STD value-only raw capability lane=%0d", raw.port_id))
                end
            end
            default: `uvm_fatal("INT_WB_CAP", $sformatf("unsupported source_kind=%0d", raw.source_kind))
        endcase
        if ((raw.exception_vec & ~allowed_exception_mask) != 24'b0) begin
            `uvm_fatal("INT_WB_CAP",
                       $sformatf("raw exceptionVec contains bits absent from V2 source/lane kind=%0d lane=%0d value=0x%0h mask=0x%0h",
                                 raw.source_kind, raw.port_id, raw.exception_vec,
                                 allowed_exception_mask))
        end
    endfunction:check_raw_int_wb_capability

    function void check_raw_int_wb_metadata(input memblock_sync_pkg::dispatch_raw_int_wb_t raw);
        if (raw.source_kind == memblock_sync_pkg::MEMBLOCK_INT_WB_SOURCE_SCALAR_LDA) begin
            if (raw.replay_inst) begin
                `uvm_fatal("INT_WB_SCALAR_LDA_REPLAY_INST_INVARIANT", "SCALAR_LDA replayInst must be zero in current V2 profile")
            end
            if (raw.flush_pipe) begin
                `uvm_fatal("INT_WB_SCALAR_LDA_FLUSH_PIPE_INVARIANT", "SCALAR_LDA flushPipe must be zero in current V2 profile")
            end
        end
        if (!seq_csr_common::get_trigger_check_en()) begin
            return;
        end
        if (!raw.trigger_valid) begin
            if (raw.trigger != 4'hf) begin
                `uvm_fatal("INT_WB_METADATA", "absent trigger metadata must keep TriggerAction.None")
            end
            return;
        end
        case (raw.trigger)
            4'hf: ;
            4'h0: begin
                if (!raw.exception_vec[3] &&
                    !(raw.source_kind == memblock_sync_pkg::MEMBLOCK_INT_WB_SOURCE_STA && raw.port_id == 0)) begin
                    `uvm_fatal("INT_WB_TRIGGER", "BreakpointExp trigger requires exceptionVec[breakPoint]")
                end
            end
            4'h1, 4'h2, 4'h3, 4'h4: begin
                `uvm_fatal("INT_WB_TRIGGER_UNSUPPORTED", $sformatf("unsupported trigger action=0x%0h", raw.trigger))
            end
            default: `uvm_fatal("INT_WB_TRIGGER", $sformatf("unknown trigger action=0x%0h", raw.trigger))
        endcase
    endfunction:check_raw_int_wb_metadata

    function void check_attached_int_wb_metadata(
        input memblock_sync_pkg::dispatch_raw_int_wb_t raw,
        input memblock_wb_event_t wb_event
    );
        main_control_transaction main_tr;
        status_transaction       status;

        if (raw.source_kind == memblock_sync_pkg::MEMBLOCK_INT_WB_SOURCE_STA && raw.port_id == 0) begin
            main_tr = data.get_main_transaction(wb_event.uid);
            status = data.get_status(wb_event.uid);
            if (main_tr.op_class == MEMBLOCK_OP_CLASS_CBO) begin
                if (!wb_event.has_uid || !wb_event.has_rob || !wb_event.has_sq ||
                    !wb_event.has_issue_epoch || !wb_event.has_replay_seq ||
                    !wb_event.has_dynamic_epoch ||
                    wb_event.dynamic_epoch != status.dynamic_epoch ||
                    wb_event.rob_key != status.get_rob_key() ||
                    wb_event.sq_key.flag != status.sqIdx_flag ||
                    wb_event.sq_key.value != status.sqIdx_value ||
                    !raw.flush_pipe_valid) begin
                    `uvm_fatal("INT_WB_STA0_CBO_IDENTITY",
                               $sformatf("CBO STA0 owner snapshot mismatch uid=%0d epoch=%0d/%0d rob=%0d/%0d sq=%0d/%0d",
                                         wb_event.uid, wb_event.dynamic_epoch,
                                         status.dynamic_epoch,
                                         wb_event.rob_key.flag, wb_event.rob_key.value,
                                         wb_event.sq_key.flag, wb_event.sq_key.value))
                end
                if (!wb_event.has_exception) begin
                    case (main_tr.fuOpType)
                        MEMBLOCK_LSUOP_CBO_ZERO: begin
                            if (raw.flush_pipe) begin
                                `uvm_fatal("INT_WB_STA0_CBO_ZERO",
                                           "successful CBO.ZERO STA0 writeback must keep flushPipe=0")
                            end
                        end
                        MEMBLOCK_LSUOP_CBO_CLEAN,
                        MEMBLOCK_LSUOP_CBO_FLUSH,
                        MEMBLOCK_LSUOP_CBO_INVAL: begin
                            if (!raw.flush_pipe) begin
                                `uvm_fatal("INT_WB_STA0_CBO_NONZERO",
                                           "successful non-zero CBO STA0 writeback must set flushPipe=1")
                            end
                        end
                        default: begin
                            `uvm_fatal("INT_WB_STA0_CBO_FUOP",
                                       $sformatf("uid=%0d has unsupported CBO fuOpType=0x%0h",
                                                 wb_event.uid, main_tr.fuOpType))
                        end
                    endcase
                end
            end else if (raw.flush_pipe) begin
                `uvm_fatal("INT_WB_STA0_FLUSH_PIPE", "STA0 flushPipe is only legal for CBO/CMO producer")
            end
            // 中文注释：PBMT IO 可以由主存背衬，SQ Uncache 最终写回的两个
            // debug 位均可为0。仅当前实例的真实 monitor MMIO 请求事实可补充
            // 来源；人工 DIRECTED 标记不放宽，标记生命周期由公共状态维护。
            // 此处检查合法请求来源；唯一写回、总线与最终效果仍由独立 RM 检查。
            if (seq_csr_common::get_trigger_check_en() &&
                raw.trigger == 4'h0 && !raw.exception_vec[3] &&
                main_tr.op_class != MEMBLOCK_OP_CLASS_CBO &&
                !raw.debug_is_mmio && !raw.debug_is_ncio &&
                !(data.uid_is_mmio_store(wb_event.uid) &&
                  status.mmio_tag_source == MEMBLOCK_MMIO_TAG_MONITOR)) begin
                `uvm_fatal("INT_WB_STA0_TRIGGER_PROVENANCE",
                    $sformatf("STA0 trigger=0 without breakpoint needs uncache/CBO provenance uid=%0d epoch=%0d rob=%0d/%0d sq=%0d/%0d class=%0d fuOp=0x%0h va=0x%0h exception=0x%0h mmio=%0b ncio=%0b",
                        wb_event.uid, status.dynamic_epoch, wb_event.rob_key.flag, wb_event.rob_key.value,
                        wb_event.sq_key.flag, wb_event.sq_key.value, main_tr.op_class, main_tr.fuOpType,
                        main_tr.vaddr, raw.exception_vec, raw.debug_is_mmio, raw.debug_is_ncio))
            end
        end
    endfunction:check_attached_int_wb_metadata

    // 中文注释：把 STA0 的真实 flushPipe 事实投影成 semantic event。non-zero
    // CBO 只在 modeled ROB head 完成时产生 flushAfter；fault 继续走既有
    // scalar-store exception redirect，不在这里建立第二个 redirect owner。
    function void apply_cbo_flush_pipe_semantics(
        input memblock_sync_pkg::dispatch_raw_int_wb_t raw,
        ref memblock_wb_event_t wb_event
    );
        main_control_transaction main_tr;
        memblock_op_behavior_t   behavior;
        memblock_uid_t           head_uid;

        head_uid = 0;
        wb_event.flush_pipe_valid = raw.flush_pipe_valid;
        wb_event.flush_pipe = raw.flush_pipe;
        if (raw.source_kind != memblock_sync_pkg::MEMBLOCK_INT_WB_SOURCE_STA ||
            raw.port_id != 0) begin
            return;
        end
        main_tr = data.get_main_transaction(wb_event.uid);
        if (main_tr.op_class != MEMBLOCK_OP_CLASS_CBO || wb_event.has_exception) begin
            return;
        end
        behavior = lsq_ctrl_model::derive_op_behavior(main_tr);
        if (behavior.kind != MEMBLOCK_OP_BEHAVIOR_CBO || !behavior.is_cbo ||
            behavior.is_atomic ||
            !memblock_op_behavior_util::is_scalar_rob_store_commit(behavior)) begin
            `uvm_fatal("INT_WB_STA0_CBO_BEHAVIOR",
                       $sformatf("uid=%0d has invalid CBO completion behavior kind=%0d",
                                 wb_event.uid, behavior.kind))
        end
        case (main_tr.fuOpType)
            MEMBLOCK_LSUOP_CBO_ZERO: begin
                return;
            end
            MEMBLOCK_LSUOP_CBO_CLEAN,
            MEMBLOCK_LSUOP_CBO_FLUSH,
            MEMBLOCK_LSUOP_CBO_INVAL: begin
                if (!monitor_commit_handler.resolve_sideband_head_uid(head_uid) ||
                    head_uid != wb_event.uid ||
                    monitor_commit_handler.modeled_rob_deq_ptr != wb_event.rob_key ||
                    monitor_commit_handler.head_pending_ptr_blocked(head_uid)) begin
                    `uvm_fatal("INT_WB_STA0_CBO_HEAD",
                               $sformatf("non-zero CBO completion is not modeled ROB head uid=%0d resolved=%0d rob=%0d/%0d",
                                         wb_event.uid, head_uid,
                                         wb_event.rob_key.flag, wb_event.rob_key.value))
                end
                wb_event.completion_before_redirect = 1'b1;
                wb_event.redirect_valid = 1'b1;
                wb_event.redirect.valid = 1'b1;
                wb_event.redirect.rob_key = wb_event.rob_key;
                wb_event.redirect.flush_itself = 1'b0;
                wb_event.redirect.level = 1'b1;
                wb_event.redirect.is_vls_exception = 1'b0;
            end
            default: begin
                `uvm_fatal("INT_WB_STA0_CBO_FUOP",
                           $sformatf("uid=%0d has unsupported CBO fuOpType=0x%0h",
                                     wb_event.uid, main_tr.fuOpType))
            end
        endcase
    endfunction:apply_cbo_flush_pipe_semantics

    // 中文注释：任何携带完整 ROB key 的 raw 都先观察 live owner。若该 key 已被
    // 新 UID 或新 dynamic epoch 复用，旧 CBO fault context 立即失效；本 helper
    // 不消费 raw，后续仍按原 source/target 路径处理 live owner。
    function void invalidate_cbo_fault_late_sta_on_live_reuse(
        input memblock_rob_key_t rob_key
    );
        memblock_rob_map_key_t                rob_map_key;
        memblock_cbo_fault_late_sta_context_t ctx;
        memblock_uid_t                        live_uid;
        status_transaction                    status;

        rob_map_key = rob_order_util::rob_to_map_key(rob_key);
        if (!cbo_fault_late_sta_context_by_rob.exists(rob_map_key) ||
            !data.lookup_active_uid_by_rob(rob_key, live_uid)) begin
            return;
        end
        ctx = cbo_fault_late_sta_context_by_rob[rob_map_key];
        status = data.get_status(live_uid);
        if (!ctx.valid || live_uid != ctx.uid ||
            status.dynamic_epoch != ctx.dynamic_epoch) begin
            cbo_fault_late_sta_context_by_rob.delete(rob_map_key);
        end
    endfunction:invalidate_cbo_fault_late_sta_on_live_reuse

    // 抽象职责：在 fault STA0 仍有 live owner 时冻结完整 CBO 动态身份，供 owner
    // terminal 删除后确认紧随其后的 normal STA0 pipeline 尾拍。这里只记录身份，
    // 不修改 fault、writeback、redirect 或 LSQ 生命周期。
    function void capture_cbo_fault_late_sta_context(
        input memblock_sync_pkg::dispatch_raw_int_wb_t raw,
        input memblock_wb_event_t wb_event
    );
        main_control_transaction              main_tr;
        memblock_op_behavior_t                behavior;
        status_transaction                    status;
        int unsigned                          instance_flush_epoch;
        memblock_rob_map_key_t                rob_map_key;
        memblock_cbo_fault_late_sta_context_t ctx;

        if (raw.source_kind != memblock_sync_pkg::MEMBLOCK_INT_WB_SOURCE_STA ||
            !(raw.port_id inside {0,1}) || raw.exception_vec == 24'b0 ||
            !wb_event.has_uid || !wb_event.has_rob || !wb_event.has_sq ||
            !wb_event.has_issue_epoch || !wb_event.has_replay_seq ||
            !wb_event.has_dynamic_epoch) begin
            return;
        end
        main_tr = data.get_main_transaction(wb_event.uid);
        if (main_tr.op_class != MEMBLOCK_OP_CLASS_CBO) begin
            return;
        end
        behavior = lsq_ctrl_model::derive_op_behavior(main_tr);
        status = data.get_status(wb_event.uid);
        rob_map_key = rob_order_util::rob_to_map_key(wb_event.rob_key);
        if (cbo_fault_late_sta_context_by_rob.exists(rob_map_key)) begin
            ctx = cbo_fault_late_sta_context_by_rob[rob_map_key];
            if (!ctx.valid) begin
                `uvm_fatal("INT_WB_STA0_CBO_LATE_CAPTURE",
                           "CBO fault STA context map contains an invalid entry")
            end
            if (ctx.uid == wb_event.uid &&
                ctx.dynamic_epoch == wb_event.dynamic_epoch &&
                ctx.rob_key == wb_event.rob_key &&
                ctx.sq_key == wb_event.sq_key &&
                ctx.issue_epoch == wb_event.issue_epoch &&
                ctx.replay_seq == wb_event.replay_seq) begin
                if (!status.active || status.get_rob_key() != wb_event.rob_key ||
                    status.dynamic_epoch != wb_event.dynamic_epoch ||
                    raw.sample_flush_epoch < ctx.instance_flush_epoch ||
                    raw.sample_flush_epoch > memblock_sync_pkg::dispatch_flush_epoch) begin
                    `uvm_fatal("INT_WB_STA0_CBO_LATE_CAPTURE",
                               "duplicate CBO fault STA0 lost its active provenance")
                end
                ctx.fault_flush_epoch = raw.sample_flush_epoch;
                cbo_fault_late_sta_context_by_rob[rob_map_key] = ctx;
                return;
            end
        end
        if (!status.active || !status.sta_dispatched ||
            behavior.kind != MEMBLOCK_OP_BEHAVIOR_CBO || !behavior.is_cbo ||
            behavior.is_atomic ||
            !memblock_op_behavior_util::is_scalar_rob_store_commit(behavior) ||
            status.get_rob_key() != wb_event.rob_key ||
            status.dynamic_epoch != wb_event.dynamic_epoch ||
            status.sta_issue_epoch != wb_event.issue_epoch ||
            status.replay_seq != wb_event.replay_seq ||
            !status.get_target_instance_flush_epoch(MEMBLOCK_ISSUE_TARGET_STA,
                                                    instance_flush_epoch) ||
            raw.sample_flush_epoch < instance_flush_epoch ||
            raw.sample_flush_epoch > memblock_sync_pkg::dispatch_flush_epoch) begin
            `uvm_fatal("INT_WB_STA0_CBO_LATE_CAPTURE",
                       $sformatf("invalid CBO fault STA0 capture uid=%0d rob=%0d/%0d epoch=%0d issue=%0d replay=%0d raw_flush=%0d",
                                 wb_event.uid, wb_event.rob_key.flag,
                                 wb_event.rob_key.value, wb_event.dynamic_epoch,
                                 wb_event.issue_epoch, wb_event.replay_seq,
                                 raw.sample_flush_epoch))
        end
        if (cbo_fault_late_sta_context_by_rob.exists(rob_map_key)) begin
            // 当前 fault raw 已由 live owner 完整 attach；同 key 的旧 dynamic
            // identity 至此失效，由新 owner context 原子替换。
            cbo_fault_late_sta_context_by_rob.delete(rob_map_key);
        end
        ctx = '{default:'0};
        ctx.valid = 1'b1;
        ctx.uid = wb_event.uid;
        ctx.dynamic_epoch = wb_event.dynamic_epoch;
        ctx.rob_key = wb_event.rob_key;
        ctx.sq_key = wb_event.sq_key;
        ctx.issue_epoch = wb_event.issue_epoch;
        ctx.replay_seq = wb_event.replay_seq;
        ctx.instance_flush_epoch = instance_flush_epoch;
        ctx.fault_flush_epoch = raw.sample_flush_epoch;
        ctx.fu_op_type = main_tr.fuOpType;
        cbo_fault_late_sta_context_by_rob[rob_map_key] = ctx;
        `uvm_info("INT_WB_STA0_CBO_LATE_CAPTURE",
                  $sformatf("capture uid=%0d dynamic_epoch=%0d rob=%0d/%0d sq=%0d/%0d issue=%0d replay=%0d flush=%0d/%0d contexts=%0d",
                            wb_event.uid, wb_event.dynamic_epoch,
                            wb_event.rob_key.flag, wb_event.rob_key.value,
                            wb_event.sq_key.flag, wb_event.sq_key.value,
                            wb_event.issue_epoch, wb_event.replay_seq,
                            instance_flush_epoch, raw.sample_flush_epoch,
                            cbo_fault_late_sta_context_by_rob.num()),
                  UVM_LOW)
    endfunction:capture_cbo_fault_late_sta_context

    // 抽象职责：live ROB owner 查询始终优先。仅当完整 key 当前无 owner，且旧 UID
    // 已完成同一 dynamic epoch 的 CBO STA fault terminal 时，消费 normal STA0 尾拍。
    // 命中后调用者直接返回，不生成 semantic event、WB 或第二次 redirect。
    function bit try_consume_cbo_fault_late_normal_sta(
        input memblock_sync_pkg::dispatch_raw_int_wb_t raw,
        input memblock_rob_key_t raw_rob_key
    );
        memblock_uid_t                         live_uid;
        main_control_transaction               main_tr;
        status_transaction                     status;
        int unsigned                           instance_flush_epoch;
        memblock_rob_map_key_t                 rob_map_key;
        memblock_cbo_fault_late_sta_context_t  ctx;

        if (raw.source_kind != memblock_sync_pkg::MEMBLOCK_INT_WB_SOURCE_STA ||
            raw.port_id != 0 || raw.exception_vec != 24'b0 ||
            !raw.rob_valid || raw.rob_value_only_without_flag) begin
            return 1'b0;
        end
        rob_map_key = rob_order_util::rob_to_map_key(raw_rob_key);
        if (data.lookup_active_uid_by_rob(raw_rob_key, live_uid)) begin
            if (cbo_fault_late_sta_context_by_rob.exists(rob_map_key)) begin
                ctx = cbo_fault_late_sta_context_by_rob[rob_map_key];
                status = data.get_status(live_uid);
                if (!ctx.valid || live_uid != ctx.uid ||
                    status.dynamic_epoch != ctx.dynamic_epoch) begin
                    cbo_fault_late_sta_context_by_rob.delete(rob_map_key);
                end
            end
            return 1'b0;
        end
        if (!cbo_fault_late_sta_context_by_rob.exists(rob_map_key)) begin
            return 1'b0;
        end
        ctx = cbo_fault_late_sta_context_by_rob[rob_map_key];
        if (!ctx.valid || ctx.rob_key != raw_rob_key ||
            raw.sample_flush_epoch < ctx.fault_flush_epoch ||
            raw.sample_flush_epoch != memblock_sync_pkg::dispatch_flush_epoch) begin
            return 1'b0;
        end
        status = data.get_status(ctx.uid);
        main_tr = data.get_main_transaction(ctx.uid);
        if (status.active || !status.terminal_done || !status.fault ||
            !status.sta_fault || !status.sta_writeback ||
            status.dynamic_epoch != ctx.dynamic_epoch ||
            status.get_rob_key() != ctx.rob_key ||
            status.sqIdx_flag != ctx.sq_key.flag ||
            status.sqIdx_value != ctx.sq_key.value ||
            status.sta_issue_epoch != ctx.issue_epoch ||
            status.replay_seq != ctx.replay_seq ||
            !status.get_target_instance_flush_epoch(MEMBLOCK_ISSUE_TARGET_STA,
                                                    instance_flush_epoch) ||
            instance_flush_epoch != ctx.instance_flush_epoch ||
            main_tr.op_class != MEMBLOCK_OP_CLASS_CBO ||
            main_tr.fuOpType != ctx.fu_op_type ||
            status.exception_vec == 24'b0) begin
            `uvm_fatal("INT_WB_STA0_CBO_LATE_IDENTITY",
                       $sformatf("CBO late STA context no longer proves terminal owner uid=%0d rob=%0d/%0d",
                                 ctx.uid,
                                 raw_rob_key.flag, raw_rob_key.value))
        end
        `uvm_info("INT_WB_STA0_CBO_LATE_DROP",
                  $sformatf("consume late normal STA0 uid=%0d dynamic_epoch=%0d rob=%0d/%0d issue=%0d replay=%0d raw_flush=%0d",
                            ctx.uid,
                            ctx.dynamic_epoch,
                            raw_rob_key.flag, raw_rob_key.value,
                            ctx.issue_epoch,
                            ctx.replay_seq,
                            raw.sample_flush_epoch),
                  UVM_LOW)
        cbo_fault_late_sta_context_by_rob.delete(rob_map_key);
        return 1'b1;
    endfunction:try_consume_cbo_fault_late_normal_sta

    function bit normalize_v2_int_wb_key(
        input memblock_sync_pkg::dispatch_raw_int_wb_t raw,
        ref memblock_wb_event_t wb_event
    );
        memblock_rob_key_t raw_rob_key;

        raw_rob_key.flag = raw.rob_flag;
        raw_rob_key.value = raw.rob_value;
        case (raw.source_kind)
            memblock_sync_pkg::MEMBLOCK_INT_WB_SOURCE_SCALAR_LDA: begin
                if (!((wb_event.source == MEMBLOCK_WB_EVENT_SOURCE_LOAD_WB &&
                       wb_event.target == MEMBLOCK_ISSUE_TARGET_LOAD &&
                       wb_event.has_lq) ||
                      (wb_event.source == MEMBLOCK_WB_EVENT_SOURCE_ATOMIC_WB &&
                       wb_event.target == MEMBLOCK_ISSUE_TARGET_STA &&
                       !wb_event.has_lq && !wb_event.has_sq)) ||
                    !raw.rob_valid || raw.rob_value_only_without_flag ||
                    !wb_event.has_uid || !wb_event.has_rob ||
                    !wb_event.has_issue_epoch || !wb_event.has_replay_seq ||
                    wb_event.rob_key.flag != raw_rob_key.flag ||
                    wb_event.rob_key.value != raw_rob_key.value) begin
                    `uvm_fatal("INT_WB_KEY", "SCALAR_LDA key normalization failed")
                end
            end
            memblock_sync_pkg::MEMBLOCK_INT_WB_SOURCE_STA: begin
                if (wb_event.source != MEMBLOCK_WB_EVENT_SOURCE_STORE_WB ||
                    wb_event.target != MEMBLOCK_ISSUE_TARGET_STA ||
                    !raw.rob_valid || raw.rob_value_only_without_flag ||
                    !wb_event.has_uid || !wb_event.has_rob || !wb_event.has_sq ||
                    !wb_event.has_issue_epoch || !wb_event.has_replay_seq ||
                    wb_event.rob_key.flag != raw_rob_key.flag ||
                    wb_event.rob_key.value != raw_rob_key.value) begin
                    `uvm_fatal("INT_WB_KEY", "STA key normalization failed")
                end
            end
            memblock_sync_pkg::MEMBLOCK_INT_WB_SOURCE_STD: begin
                if (wb_event.source != MEMBLOCK_WB_EVENT_SOURCE_STORE_WB ||
                    wb_event.target != MEMBLOCK_ISSUE_TARGET_STD ||
                    !raw.rob_value_only_without_flag || !wb_event.has_uid ||
                    !wb_event.has_rob || !wb_event.has_sq ||
                    !wb_event.has_issue_epoch || !wb_event.has_replay_seq ||
                    wb_event.rob_key.value != raw.rob_value) begin
                    `uvm_fatal("INT_WB_STD_KEY_NORMALIZE_FAILED", "STD value-only key normalization failed")
                end
            end
            default: `uvm_fatal("INT_WB_KEY", "unsupported V2 raw source during normalization")
        endcase
        wb_event.real_wb_valid = 1'b1;
        return 1'b1;
    endfunction:normalize_v2_int_wb_key

    function bit convert_raw_int_wb(input memblock_sync_pkg::dispatch_raw_int_wb_t raw,
                                    output memblock_wb_event_t wb_event);
        wb_event = make_wb_event_base();
        if (!raw.valid) begin
            return 1'b0;
        end
        ensure_handles();
        check_raw_int_wb_capability(raw);
        check_raw_int_wb_metadata(raw);
        wb_event.valid = 1'b1;
        wb_event.port_id = raw.port_id;
        wb_event.exception_vec = raw.exception_vec;
        wb_event.has_exception = raw.exception_vec != 24'b0;
        if (raw.rob_valid && !raw.rob_value_only_without_flag) begin
            memblock_rob_key_t complete_rob_key;

            complete_rob_key.flag = raw.rob_flag;
            complete_rob_key.value = raw.rob_value;
            invalidate_cbo_fault_late_sta_on_live_reuse(complete_rob_key);
        end
        case (raw.source_kind)
            memblock_sync_pkg::MEMBLOCK_INT_WB_SOURCE_SCALAR_LDA: begin
                wb_event.has_rob = raw_rob_to_key(raw.rob_valid, raw.rob_flag, raw.rob_value, wb_event.rob_key);
                if (raw.port_id == 0 &&
                    attach_atomic_final_wb_snapshot(wb_event, wb_event.rob_key,
                                                    raw.sample_flush_epoch)) begin
                end else begin
                    wb_event.source = MEMBLOCK_WB_EVENT_SOURCE_LOAD_WB;
                    wb_event.target = MEMBLOCK_ISSUE_TARGET_LOAD;
                    attach_current_issue_snapshot(wb_event, 1'b0, 1'b1,
                                                  raw.sample_flush_epoch);
                end
            end
            memblock_sync_pkg::MEMBLOCK_INT_WB_SOURCE_STA: begin
                bit sta_fault_attached;

                wb_event.source = MEMBLOCK_WB_EVENT_SOURCE_STORE_WB;
                wb_event.target = MEMBLOCK_ISSUE_TARGET_STA;
                wb_event.has_rob = raw_rob_to_key(raw.rob_valid, raw.rob_flag, raw.rob_value, wb_event.rob_key);
                if (!wb_event.has_exception &&
                    try_consume_cbo_fault_late_normal_sta(raw, wb_event.rob_key)) begin
                    return 1'b0;
                end
                sta_fault_attached = 1'b0;
                if (wb_event.has_exception) begin
                    sta_fault_attached = try_attach_existing_sta_fault_snapshot(
                        wb_event, raw.sample_flush_epoch
                    );
                    if (!sta_fault_attached) begin
                        sta_fault_attached = try_attach_current_issue_snapshot(
                            wb_event, 1'b1, raw.sample_flush_epoch
                        );
                    end
                    if (!sta_fault_attached) begin
                        sta_fault_attached = attach_sta_late_fault_snapshot(
                            wb_event, raw.sample_flush_epoch
                        );
                    end
                end
                if (!sta_fault_attached) begin
                    attach_current_issue_snapshot(wb_event, 1'b0, 1'b1, raw.sample_flush_epoch);
                end
            end
            memblock_sync_pkg::MEMBLOCK_INT_WB_SOURCE_STD: begin
                wb_event.source = MEMBLOCK_WB_EVENT_SOURCE_STORE_WB;
                wb_event.target = MEMBLOCK_ISSUE_TARGET_STD;
                if (std_raw_covered_by_active_redirect(raw)) begin
                    `uvm_info("DISP_MON_ADAPT",
                              $sformatf("drop STD raw covered by active redirect rob_value=%0d port=%0d",
                                        raw.rob_value, raw.port_id),
                              UVM_LOW)
                    return 1'b0;
                end
                if (std_raw_owned_by_fault(raw)) begin
                    return 1'b0;
                end
                if (try_drop_std_raw_by_tombstone(raw, wb_event)) begin
                    return 1'b0;
                end
                resolve_std_uid_by_rob_value_only(raw, wb_event);
            end
            default: `uvm_fatal("DISP_MON_ADAPT", "invalid V2 int-WB source kind")
        endcase
        check_attached_int_wb_metadata(raw, wb_event);
        capture_cbo_fault_late_sta_context(raw, wb_event);
        apply_cbo_flush_pipe_semantics(raw, wb_event);
        wb_event.cycle = raw.cycle;
        if (!normalize_v2_int_wb_key(raw, wb_event)) begin
            `uvm_fatal("INT_WB_KEY", "V2 int-WB normalization returned failure")
        end
        return 1'b1;
    endfunction:convert_raw_int_wb

    function bit convert_raw_iq_feedback(input memblock_sync_pkg::dispatch_raw_iq_feedback_t raw,
                                         output memblock_wb_event_t wb_event);
        wb_event = make_wb_event_base();
        if (!raw.valid) begin
            return 1'b0;
        end
        if (raw.vector_feedback) return vector_wb_converter.convert_feedback(raw,wb_event);
        if (!raw.is_sta && !raw.is_std) begin
            `uvm_fatal("DISP_MON_ADAPT", "IQ feedback has no supported scalar target")
        end
        if (raw.is_std) begin
            `uvm_fatal("DISP_MON_ADAPT",
                       $sformatf("STD IQ feedback cannot complete strict V2 STD real-WB target: port=%0d hit=%0d",
                                 raw.port_id, raw.hit))
        end
        if (raw.is_sta && attach_atomic_sta_feedback_snapshot(wb_event, raw)) begin
            return 1'b1;
        end
        if (!raw.sq_valid || raw.rob_valid || raw.lq_valid) begin
            `uvm_fatal("DISP_MON_ADAPT",
                       $sformatf("STA IQ feedback must be SQ-only: sq_valid=%0d rob_valid=%0d lq_valid=%0d",
                                 raw.sq_valid, raw.rob_valid, raw.lq_valid))
        end

        wb_event.valid         = 1'b1;
        wb_event.port_id       = raw.port_id;
        wb_event.target         = MEMBLOCK_ISSUE_TARGET_STA;
        wb_event.source         = MEMBLOCK_WB_EVENT_SOURCE_STA_FEEDBACK;
        wb_event.has_rob       = raw_rob_to_key(raw.rob_valid, raw.rob_flag, raw.rob_value, wb_event.rob_key);
        wb_event.has_lq         = 1'b0;
        wb_event.has_sq         = raw_sq_to_key(raw.sq_valid, raw.sq_flag, raw.sq_value, wb_event.sq_key);
        if (try_drop_terminal_sta_iq_feedback(wb_event)) begin
            return 1'b0;
        end
        attach_current_issue_snapshot(wb_event);
        if (!wb_event.has_uid || !wb_event.has_rob || !wb_event.has_sq ||
            !wb_event.has_issue_epoch || !wb_event.has_replay_seq) begin
            `uvm_fatal("DISP_MON_ADAPT", "STA IQ feedback snapshot is incomplete")
        end
        // 中文注释：IQ feedback 是 IssueQueue response，不是真实 ROB/RF writeback。
        // hit/finalSuccess 只写 iq_feedback_*；STA miss 额外生成 replay；STD 在入口直接 fatal。
        wb_event.iq_feedback_valid       = 1'b1;
        wb_event.iq_feedback_hit         = raw.hit;
        wb_event.iq_feedback_failed      = !raw.hit;
        wb_event.iq_feedback_flush_state = raw.flush_state;
        wb_event.replay_valid            = raw.is_sta && !raw.hit;
        wb_event.ptw_back_replay         = raw.is_sta && !raw.hit && raw.flush_state;
        wb_event.cycle         = raw.cycle;

        return 1'b1;
    endfunction:convert_raw_iq_feedback

    function bit convert_raw_memory_violation(input memblock_sync_pkg::dispatch_raw_ctrl_t raw,
                                             output memblock_wb_event_t wb_event);
        int selected_idx;
        int selected_count;
        bit lu_fetch_reason;
        int lu_reason_count;
        memblock_uid_t owner_uid;
        status_transaction owner_status;

        wb_event = make_wb_event_base();
        if (!raw.memory_violation_valid) begin
            return 1'b0;
        end
        wb_event.valid                  = 1'b1;
        wb_event.source                 = MEMBLOCK_WB_EVENT_SOURCE_MEMORY_VIOLATION;
        wb_event.target                 = MEMBLOCK_ISSUE_TARGET_NONE;
        wb_event.redirect_valid         = 1'b1;
        wb_event.redirect.valid         = 1'b1;
        wb_event.redirect.flush_itself  = raw.memory_violation_level;
        wb_event.redirect.level         = raw.memory_violation_level;
        wb_event.redirect.is_vls_exception = 1'b0;
        wb_event.has_rob                = raw_rob_to_key(raw.memory_violation_rob_valid,
                                                         raw.memory_violation_rob_flag,
                                                         raw.memory_violation_rob_value,
                                                         wb_event.rob_key);
        wb_event.redirect.rob_key       = wb_event.rob_key;
        // 中文注释：raw ctrl 只提供 ROB；在转换边界冻结当前 active owner 的
        // dynamic identity，selected 阶段还会再次复核，避免直接读取新实例状态。
        if (wb_event.has_rob &&
            data.lookup_active_uid_by_rob(wb_event.rob_key, owner_uid)) begin
            owner_status = data.get_status(owner_uid);
            wb_event.uid = owner_uid;
            wb_event.has_uid = 1'b1;
            wb_event.dynamic_epoch = owner_status.dynamic_epoch;
            wb_event.has_dynamic_epoch = 1'b1;
        end
        wb_event.rollback_diag_valid    = raw.rollback_diag_valid;
        wb_event.rollback_diag_complete = raw.rollback_diag_complete;
        if (!raw.rollback_diag_valid || !raw.rollback_diag_complete) begin
            wb_event.rollback_subtype = MEMBLOCK_ROLLBACK_SUBTYPE_INCOMPLETE;
        end else begin
            selected_idx = -1;
            selected_count = 0;
            for (int idx = 0; idx < 6; idx++) begin
                if (raw.rollback_winner_known[idx] &&
                    raw.rollback_winner[idx]) begin
                    selected_idx = idx;
                    selected_count++;
                end
            end
            if (selected_count != 1 || selected_idx < 0) begin
                `uvm_fatal("ROLLBACK_XMR",
                           $sformatf("memoryViolation winner is not unique candidate_known=0x%0h candidates=0x%0h winner_known=0x%0h winners=0x%0h",
                                     raw.rollback_candidate_known,
                                     raw.rollback_candidate_valid,
                                     raw.rollback_winner_known,
                                     raw.rollback_winner))
            end
            if (!raw.rollback_candidate_known[selected_idx] ||
                !raw.rollback_candidate_valid[selected_idx]) begin
                `uvm_fatal("ROLLBACK_XMR",
                           $sformatf("selected rollback input lacks valid provenance input=%0d candidate_known=0x%0h candidates=0x%0h",
                                     selected_idx,
                                     raw.rollback_candidate_known,
                                     raw.rollback_candidate_valid))
            end
            if (raw.rollback_candidate_rob_flag[selected_idx] !=
                    raw.memory_violation_rob_flag ||
                raw.rollback_candidate_rob_value[selected_idx] !=
                    raw.memory_violation_rob_value ||
                raw.rollback_candidate_level[selected_idx] !=
                    raw.memory_violation_level) begin
                `uvm_fatal("ROLLBACK_XMR",
                           $sformatf("selected rollback input/output mismatch input=%0d rob=%0d/%0d level=%0d output=%0d/%0d level=%0d",
                                     selected_idx,
                                     raw.rollback_candidate_rob_flag[selected_idx],
                                     raw.rollback_candidate_rob_value[selected_idx],
                                     raw.rollback_candidate_level[selected_idx],
                                     raw.memory_violation_rob_flag,
                                     raw.memory_violation_rob_value,
                                     raw.memory_violation_level))
            end
            wb_event.rollback_selected_input = selected_idx;
            case (selected_idx)
                0, 1, 2: begin
                    if (!raw.rollback_lu_reason_known[selected_idx]) begin
                        `uvm_fatal("ROLLBACK_XMR",
                                   $sformatf("selected LoadUnit rollback reason is not observable lane=%0d",
                                             selected_idx))
                    end
                    lu_fetch_reason = raw.rollback_lu_ldld_resp_valid[selected_idx] &&
                                      raw.rollback_lu_rep_frm_fetch[selected_idx] &&
                                      raw.rollback_lu_ldld_rep_inst[selected_idx];
                    lu_reason_count = raw.rollback_lu_vp_match_fail[selected_idx] +
                                      raw.rollback_lu_frm_mis_flush[selected_idx] +
                                      lu_fetch_reason;
                    if (lu_reason_count == 0) begin
                        `uvm_fatal("ROLLBACK_XMR",
                                   $sformatf("selected LoadUnit rollback has no sampled reason lane=%0d",
                                             selected_idx))
                    end
                    if (lu_reason_count > 1) begin
                        wb_event.rollback_subtype = MEMBLOCK_ROLLBACK_SUBTYPE_LOAD_MIXED;
                    end else if (raw.rollback_lu_vp_match_fail[selected_idx]) begin
                        wb_event.rollback_subtype = MEMBLOCK_ROLLBACK_SUBTYPE_LOAD_VP_MATCH;
                    end else if (raw.rollback_lu_frm_mis_flush[selected_idx]) begin
                        wb_event.rollback_subtype = MEMBLOCK_ROLLBACK_SUBTYPE_LOAD_FRM_MISALIGN;
                    end else begin
                        wb_event.rollback_subtype = MEMBLOCK_ROLLBACK_SUBTYPE_LOAD_LDLD_FETCH;
                    end
                end
                3: begin
                    if (raw.rollback_uncache_known != 3'b111) begin
                        `uvm_fatal("ROLLBACK_XMR",
                                   $sformatf("selected uncache rollback resource state is incomplete known=0x%0h",
                                             raw.rollback_uncache_known))
                    end
                    wb_event.rollback_subtype = MEMBLOCK_ROLLBACK_SUBTYPE_UNCACHE_NACK;
                end
                4: wb_event.rollback_subtype = MEMBLOCK_ROLLBACK_SUBTYPE_RAW_NUKE_0;
                5: wb_event.rollback_subtype = MEMBLOCK_ROLLBACK_SUBTYPE_RAW_NUKE_1;
                default: wb_event.rollback_subtype = MEMBLOCK_ROLLBACK_SUBTYPE_INCOMPLETE;
            endcase
            `uvm_info("ROLLBACK_PROVENANCE",
                      $sformatf("selected input=%0d subtype=%0d rob=%0d/%0d level=%0d candidate_known=0x%0h candidates=0x%0h winner_known=0x%0h winner=0x%0h lu_reason_known=0x%0h lu_vp=0x%0h lu_frm=0x%0h lu_ldld=%0h/%0h/%0h uncache_known=0x%0h uncache_free=0x%0h raw_store_known=0x%0h raw_store_payload_known=0x%0h raw_store_valid=0x%0h raw0_rob=%0d/%0d paddr=0x%0h mask=0x%0h raw1_rob=%0d/%0d paddr=0x%0h mask=0x%0h",
                                selected_idx, wb_event.rollback_subtype,
                                raw.memory_violation_rob_flag,
                                raw.memory_violation_rob_value,
                                raw.memory_violation_level,
                                raw.rollback_candidate_known,
                                raw.rollback_candidate_valid,
                                raw.rollback_winner_known,
                                raw.rollback_winner,
                                raw.rollback_lu_reason_known,
                                raw.rollback_lu_vp_match_fail,
                                raw.rollback_lu_frm_mis_flush,
                                raw.rollback_lu_ldld_resp_valid,
                                raw.rollback_lu_rep_frm_fetch,
                                raw.rollback_lu_ldld_rep_inst,
                                raw.rollback_uncache_known,
                                raw.rollback_uncache_can_allocate,
                                raw.rollback_raw_store_known,
                                raw.rollback_raw_store_payload_known,
                                raw.rollback_raw_store_valid,
                                raw.rollback_raw_store_rob_flag[0],
                                raw.rollback_raw_store_rob_value[0],
                                raw.rollback_raw_store_paddr[0],
                                raw.rollback_raw_store_mask[0],
                                raw.rollback_raw_store_rob_flag[1],
                                raw.rollback_raw_store_rob_value[1],
                                raw.rollback_raw_store_paddr[1],
                                raw.rollback_raw_store_mask[1]),
                      UVM_LOW)
        end
        wb_event.cycle                  = raw.cycle;
        return 1'b1;
    endfunction:convert_raw_memory_violation

    // 中文注释：把同一 ctrl raw 的 value-only MMIO facts 先全部归一化、去重和
    // dry-run 预检，再按首 port 顺序原子提交。任何冲突都发生在 status 写入前。
    function void apply_raw_ctrl_mmio_tags(
        input memblock_sync_pkg::dispatch_raw_ctrl_t raw
    );
        memblock_mmio_tag_stage_t staged_tags[$];
        int unsigned port_order;

        ensure_handles();
        if (!raw.store_mmio_valid) begin
            reset_cbo_store_mmio_level_context();
        end
        if (raw.load_mmio_valid == '0 && !raw.store_mmio_valid) begin
            return;
        end
        // 必须在第一次 active-map probe 前拒绝 future raw。
        if (raw.mmio_flush_epoch > memblock_sync_pkg::dispatch_flush_epoch) begin
            `uvm_fatal("MMIO_RAW",
                       $sformatf("future ctrl raw epoch=%0d current=%0d cycle=%0d",
                                 raw.mmio_flush_epoch,
                                 memblock_sync_pkg::dispatch_flush_epoch,
                                 raw.cycle))
        end

        port_order = 0;
        foreach (raw.load_mmio_valid[port]) begin
            if (raw.load_mmio_valid[port]) begin
                memblock_uid_t uid;
                string stale_reason;
                memblock_mmio_resolve_result_e result;
                int existing_idx;

                result = data.resolve_mmio_uid_by_rob_value(
                    raw.load_mmio_rob_value[port],
                    MEMBLOCK_MMIO_KIND_LOAD,
                    raw.mmio_flush_epoch,
                    raw.mmio_sample_seq,
                    raw.cycle,
                    uid,
                    stale_reason);
                if (result == MEMBLOCK_MMIO_RESOLVE_STALE_DROP) begin
                    `uvm_info("MMIO_RAW",
                              $sformatf("drop stale loadMmio port=%0d ROB value=%0d epoch=%0d sample=%0d reason=%s",
                                        port, raw.load_mmio_rob_value[port],
                                        raw.mmio_flush_epoch, raw.mmio_sample_seq,
                                        stale_reason),
                              UVM_LOW)
                end else begin
                    existing_idx = -1;
                    foreach (staged_tags[idx]) begin
                        if (staged_tags[idx].uid == uid) begin
                            existing_idx = idx;
                            break;
                        end
                    end
                    if (existing_idx >= 0 &&
                        staged_tags[existing_idx].kind != MEMBLOCK_MMIO_KIND_LOAD) begin
                        `uvm_fatal("MMIO_RAW",
                                   $sformatf("same raw assigns load/store MMIO kinds to uid=%0d",
                                             uid))
                    end
                    if (existing_idx < 0) begin
                        memblock_mmio_tag_stage_t stage;

                        stage.uid = uid;
                        stage.kind = MEMBLOCK_MMIO_KIND_LOAD;
                        stage.first_port_order = port_order;
                        staged_tags.push_back(stage);
                    end
                end
            end
            port_order++;
        end

        if (raw.store_mmio_valid) begin
            memblock_uid_t uid;
            string stale_reason;
            memblock_mmio_resolve_result_e result;
            memblock_op_behavior_t behavior;
            status_transaction status;
            int existing_idx;

            if (!consume_held_cbo_store_mmio_level(raw)) begin
                result = data.resolve_mmio_uid_by_rob_value(
                    raw.store_mmio_rob_value,
                    MEMBLOCK_MMIO_KIND_STORE,
                    raw.mmio_flush_epoch,
                    raw.mmio_sample_seq,
                    raw.cycle,
                    uid,
                    stale_reason);
                if (result == MEMBLOCK_MMIO_RESOLVE_STALE_DROP) begin
                    `uvm_info("MMIO_RAW",
                              $sformatf("drop stale storeMmio ROB value=%0d epoch=%0d reason=%s",
                                        raw.store_mmio_rob_value,
                                        raw.mmio_flush_epoch, stale_reason),
                              UVM_LOW)
                end else begin
                    behavior = memblock_op_behavior_util::derive_op_behavior(
                        data.get_main_transaction(uid));
                    // 中文注释：non-zero CBO 的 StoreQueue 状态机会复用 storeMmio
                    // sideband。首拍 resolver 已完成唯一 owner/provenance 校验；
                    // 记录连续 level context，但不写 ordinary store canonical tag。
                    if (behavior.kind == MEMBLOCK_OP_BEHAVIOR_CBO) begin
                        status = data.get_status(uid);
                        cbo_store_mmio_level_valid = 1'b1;
                        cbo_store_mmio_level_rob_value = raw.store_mmio_rob_value;
                        cbo_store_mmio_level_last_sample_seq = raw.mmio_sample_seq;
                        cbo_store_mmio_level_uid = uid;
                        cbo_store_mmio_level_dynamic_epoch = status.dynamic_epoch;
                        cbo_store_mmio_level_first_flush_epoch = raw.mmio_flush_epoch;
                        `uvm_info("MMIO_RAW",
                                  $sformatf({"consume first CBO storeMmio uid=%0d ",
                                             "ROB value=%0d epoch=%0d sample=%0d ",
                                             "without canonical MMIO tag"},
                                            uid, raw.store_mmio_rob_value,
                                            raw.mmio_flush_epoch, raw.mmio_sample_seq),
                                  UVM_LOW)
                    end else begin
                        existing_idx = -1;
                        foreach (staged_tags[idx]) begin
                            if (staged_tags[idx].uid == uid) begin
                                existing_idx = idx;
                                break;
                            end
                        end
                        if (existing_idx >= 0 &&
                            staged_tags[existing_idx].kind != MEMBLOCK_MMIO_KIND_STORE) begin
                            `uvm_fatal("MMIO_RAW",
                                       $sformatf("same raw assigns load/store MMIO kinds to uid=%0d",
                                                 uid))
                        end
                        if (existing_idx < 0) begin
                            memblock_mmio_tag_stage_t stage;

                            stage.uid = uid;
                            stage.kind = MEMBLOCK_MMIO_KIND_STORE;
                            stage.first_port_order = port_order;
                            staged_tags.push_back(stage);
                        end
                    end
                end
            end
        end

        foreach (staged_tags[idx]) begin
            data.set_uid_mmio_tag(staged_tags[idx].uid,
                                  staged_tags[idx].kind,
                                  MEMBLOCK_MMIO_TAG_MONITOR,
                                  1'b0);
        end
        foreach (staged_tags[idx]) begin
            data.set_uid_mmio_tag(staged_tags[idx].uid,
                                  staged_tags[idx].kind,
                                  MEMBLOCK_MMIO_TAG_MONITOR,
                                  1'b1);
        end
    endfunction:apply_raw_ctrl_mmio_tags

    function bit apply_raw_ctrl_deq(input memblock_sync_pkg::dispatch_raw_ctrl_t raw);
        ensure_handles();
        // MMIO normalization 必须先于 full-raw deq；后者可能删除 active ROB/LQ/SQ map。
        apply_raw_ctrl_mmio_tags(raw);
        return monitor_commit_handler.apply_raw_ctrl_deq(raw);
    endfunction:apply_raw_ctrl_deq

    // 将本轮已经转换过 semantic event 的 full raw 转入持久 FIFO，并按队首
    // 成功语义消费。resync mismatch 只阻塞队首，不丢弃当前 raw 或后续 raw。
    function void apply_deferred_ctrl_updates_batch(
        ref memblock_sync_pkg::dispatch_raw_ctrl_t deferred_ctrl[$]);
        memblock_sync_pkg::dispatch_raw_ctrl_t raw;
        memblock_sync_pkg::dispatch_raw_ctrl_t applied_raw;

        ensure_handles();
        foreach (deferred_ctrl[idx]) begin
            memblock_sync_pkg::push_deferred_raw_ctrl(deferred_ctrl[idx]);
        end
        deferred_ctrl.delete();

        while (memblock_sync_pkg::peek_deferred_raw_ctrl(raw)) begin
            if (!apply_raw_ctrl_deq(raw)) begin
                break;
            end
            if (!memblock_sync_pkg::pop_deferred_raw_ctrl(applied_raw)) begin
                `uvm_fatal("DISP_MON_BATCH", "deferred ctrl apply succeeded but queue pop failed")
            end
        end
    endfunction:apply_deferred_ctrl_updates_batch

    function void drain_csr_events();
        memblock_sync_pkg::dispatch_raw_csr_t raw_csr;
        int unsigned raw_csr_seq;

        ensure_handles();
        if (memblock_sync_pkg::get_latest_raw_csr(raw_csr, raw_csr_seq)) begin
            data.apply_raw_csr_runtime(raw_csr, raw_csr_seq);
        end
    endfunction:drain_csr_events

    function void drain_l2tlb_sfence_events(input longint unsigned current_sample_seq);
        memblock_sync_pkg::dispatch_raw_sfence_t raw_sfence;
        memblock_sync_pkg::dispatch_raw_sfence_t consumed_sfence;
        memblock_sfence_payload_t payload;
        longint unsigned current_reset_epoch;

        ensure_handles();
        if (current_sample_seq == 0) begin
            return;
        end
        if (memblock_sync_pkg::csr_history_published_seq < current_sample_seq ||
            memblock_sync_pkg::lifecycle_event_published_seq < current_sample_seq) begin
            return;
        end
        if (memblock_sync_pkg::csr_history_published_seq > current_sample_seq ||
            memblock_sync_pkg::lifecycle_event_published_seq > current_sample_seq) begin
            `uvm_fatal("DISP_RAW_SFENCE",
                       $sformatf("raw-fence service watermark mismatch current=%0d csr=%0d lifecycle=%0d",
                                 current_sample_seq,
                                 memblock_sync_pkg::csr_history_published_seq,
                                 memblock_sync_pkg::lifecycle_event_published_seq))
        end
        if (!memblock_sync_pkg::dispatch_l2tlb_lookup_active) begin
            if (memblock_sync_pkg::raw_sfence_q.size() != 0) begin
                `uvm_fatal("DISP_RAW_SFENCE",
                           $sformatf("no-dispatch topology retained raw fence count=%0d",
                                     memblock_sync_pkg::raw_sfence_q.size()))
            end
            return;
        end
        current_reset_epoch = memblock_sync_pkg::get_l2tlb_current_reset_epoch();
        while (memblock_sync_pkg::peek_raw_sfence(raw_sfence)) begin
            if (raw_sfence.sample_seq == 0 ||
                raw_sfence.sample_seq > current_sample_seq) begin
                `uvm_fatal("DISP_RAW_SFENCE",
                           $sformatf("invalid raw fence sample=%0d current=%0d reset=%0d/%0d",
                                     raw_sfence.sample_seq, current_sample_seq,
                                     raw_sfence.reset_epoch, current_reset_epoch))
            end
            if (raw_sfence.reset_epoch < current_reset_epoch) begin
                if (!memblock_sync_pkg::pop_raw_sfence(consumed_sfence)) begin
                    `uvm_fatal("DISP_RAW_SFENCE", "stale raw fence peek/pop lost queue head")
                end
                `uvm_info("DISP_RAW_SFENCE",
                          $sformatf("drop stale raw fence sample=%0d epoch=%0d current_epoch=%0d",
                                    consumed_sfence.sample_seq,
                                    consumed_sfence.reset_epoch,
                                    current_reset_epoch), UVM_LOW)
                continue;
            end
            if (raw_sfence.reset_epoch > current_reset_epoch) begin
                `uvm_fatal("DISP_RAW_SFENCE",
                           $sformatf("future raw fence epoch=%0d current=%0d sample=%0d",
                                     raw_sfence.reset_epoch, current_reset_epoch,
                                     raw_sfence.sample_seq))
            end
            if (raw_sfence.lifecycle_event_seq ==
                    memblock_sync_pkg::MEMBLOCK_L2TLB_EVENT_SEQ_NONE ||
                raw_sfence.lifecycle_event_seq >
                    memblock_sync_pkg::last_allocated_l2tlb_event_seq) begin
                `uvm_fatal("DISP_RAW_SFENCE",
                           $sformatf("invalid raw fence event provenance sample=%0d event_seq=%0d last_event=%0d",
                                     raw_sfence.sample_seq,
                                     raw_sfence.lifecycle_event_seq,
                                     memblock_sync_pkg::last_allocated_l2tlb_event_seq))
            end
            if (!raw_sfence.context_valid) begin
                if (raw_sfence.sample_seq == current_sample_seq) begin
                    return;
                end
                `uvm_fatal("DISP_RAW_SFENCE",
                           $sformatf("raw fence missed same-sample CSR context raw_sample=%0d current=%0d hv=%0d hg=%0d addr=0x%0h id=0x%0h",
                                     raw_sfence.sample_seq, current_sample_seq,
                                     raw_sfence.hv, raw_sfence.hg,
                                     raw_sfence.addr, raw_sfence.id))
            end
            if (raw_sfence.context_reset_epoch != raw_sfence.reset_epoch ||
                raw_sfence.csr_sample_seq != raw_sfence.sample_seq) begin
                `uvm_fatal("DISP_RAW_SFENCE",
                           $sformatf("raw fence context provenance mismatch sample=%0d csr_sample=%0d raw_epoch=%0d context_epoch=%0d",
                                     raw_sfence.sample_seq, raw_sfence.csr_sample_seq,
                                     raw_sfence.reset_epoch,
                                     raw_sfence.context_reset_epoch))
            end
            payload = data.decode_raw_sfence(raw_sfence);
            `uvm_info("DISP_RAW_SFENCE",
                      $sformatf("sample=%0d event=%0d hv=%0b hg=%0b flushPipe=%0b ignore_addr=%0b ignore_id=%0b addr=0x%0h id=0x%0h",
                                payload.sample_seq, payload.lifecycle_event_seq,
                                payload.hv, payload.hg, payload.flushPipe,
                                payload.ignore_addr, payload.ignore_id, payload.addr, payload.id), UVM_HIGH)
            if (!data.schedule_sfence_invalidate(payload,
                                                  raw_sfence.sample_seq,
                                                  raw_sfence.reset_epoch,
                                                  raw_sfence.lifecycle_event_seq)) begin
                `uvm_fatal("DISP_RAW_SFENCE", "raw fence schedule returned failure")
            end
            if (!memblock_sync_pkg::pop_raw_sfence(consumed_sfence) ||
                consumed_sfence.sample_seq != raw_sfence.sample_seq ||
                consumed_sfence.reset_epoch != raw_sfence.reset_epoch ||
                consumed_sfence.lifecycle_event_seq != raw_sfence.lifecycle_event_seq) begin
                `uvm_fatal("DISP_RAW_SFENCE", "scheduled raw fence did not pop the peeked queue head")
            end
        end
    endfunction:drain_l2tlb_sfence_events

    function void apply_due_l2tlb_sfence_events(input longint unsigned current_sample_seq);
        ensure_handles();
        void'(data.apply_due_sfence_invalidate(
            current_sample_seq,
            memblock_sync_pkg::get_l2tlb_current_reset_epoch()));
    endfunction:apply_due_l2tlb_sfence_events

    function void service_l2tlb_sfence_events();
        longint unsigned current_sample_seq;

        ensure_handles();
        if (memblock_sync_pkg::reset_backend_done !== 1'b1 ||
            memblock_sync_pkg::l2tlb_reset_active()) begin
            reset_l2tlb_sfence_state();
            return;
        end
        current_sample_seq = memblock_sync_pkg::peek_current_dut_global_sample();
        if (current_sample_seq == 0 ||
            memblock_sync_pkg::csr_history_published_seq < current_sample_seq ||
            memblock_sync_pkg::lifecycle_event_published_seq < current_sample_seq) begin
            return;
        end
        if (memblock_sync_pkg::csr_history_published_seq > current_sample_seq ||
            memblock_sync_pkg::lifecycle_event_published_seq > current_sample_seq) begin
            `uvm_fatal("DISP_RAW_SFENCE",
                       $sformatf("service watermark mismatch current=%0d csr=%0d lifecycle=%0d",
                                 current_sample_seq,
                                 memblock_sync_pkg::csr_history_published_seq,
                                 memblock_sync_pkg::lifecycle_event_published_seq))
        end
        if (last_l2tlb_sfence_service_sample_seq == current_sample_seq) begin
            `uvm_fatal("DISP_RAW_SFENCE",
                       $sformatf("duplicate raw-fence service sample=%0d", current_sample_seq))
        end
        if (last_l2tlb_sfence_service_sample_seq > current_sample_seq) begin
            `uvm_fatal("DISP_RAW_SFENCE",
                       $sformatf("raw-fence service sample regressed previous=%0d current=%0d",
                                 last_l2tlb_sfence_service_sample_seq,
                                 current_sample_seq))
        end
        last_l2tlb_sfence_service_sample_seq = current_sample_seq;
        drain_l2tlb_sfence_events(current_sample_seq);
        apply_due_l2tlb_sfence_events(current_sample_seq);
        publish_l2tlb_adapter_drain_proof(current_sample_seq);
    endfunction:service_l2tlb_sfence_events

    function void publish_l2tlb_adapter_drain_proof(
        input longint unsigned current_sample_seq);
        // Abstract function: publish that this adapter has no scheduled SFENCE
        // work left at the current sample.  It does not touch response ownership.
        if (!memblock_sync_pkg::dispatch_l2tlb_lookup_active ||
            !memblock_sync_pkg::l2tlb_release_admission_close_requested ||
            memblock_sync_pkg::l2tlb_reset_active() ||
            current_sample_seq == 0 ||
            !memblock_sync_pkg::l2tlb_sample_ready(current_sample_seq)) begin
            return;
        end
        if (data.has_pending_sfence_invalidate() ||
            memblock_sync_pkg::raw_sfence_q.size() != 0) begin
            return;
        end
        memblock_sync_pkg::mark_l2tlb_adapter_drain_done(
            memblock_sync_pkg::get_l2tlb_current_reset_epoch(),
            memblock_sync_pkg::l2tlb_release_admission_close_generation);
    endfunction:publish_l2tlb_adapter_drain_proof

    function void drain_lsq_timing_sidebands();
        memblock_sync_pkg::dispatch_raw_cancel_snapshot_t cancel_snapshot;
        memblock_sync_pkg::dispatch_raw_redirect_anchor_t redirect_anchor;

        ensure_handles();
        // 中文伪代码：collector 只保存采样事实，可在同一 service tick 前后各
        // 调用一次；reconcile 由独立入口在 exception/redirect 处理后只执行一次。
        while (memblock_sync_pkg::pop_raw_cancel_snapshot(cancel_snapshot)) begin
            data.add_cancel_snapshot(cancel_snapshot);
        end
        while (memblock_sync_pkg::pop_raw_redirect_anchor(redirect_anchor)) begin
            data.add_redirect_anchor(redirect_anchor);
        end
    endfunction:drain_lsq_timing_sidebands

    // 中文注释：每个 dispatch service tick 的唯一 reconcile 调用入口。
    // 对账不调用 release/cancel，也不写 pass/fail/terminal。
    function void service_lsq_timing_reconcile();
        ensure_handles();
        data.service_cancel_reconcile();
        service_vector_flow_progress();
        service_vector_fof_events();
    endfunction:service_lsq_timing_reconcile

    task check_raw_sample_cycle(input longint unsigned raw_cycle,
                                ref longint unsigned sample_cycle,
                                ref bit sample_cycle_valid,
                                input string source_name);
        if (!sample_cycle_valid) begin
            sample_cycle = raw_cycle;
            sample_cycle_valid = 1'b1;
        end else if (sample_cycle != raw_cycle) begin
            `uvm_fatal("DISP_MON_BATCH",
                       $sformatf("mixed monitor sample cycle source=%s expected=%0d actual=%0d",
                                 source_name, sample_cycle, raw_cycle))
        end
    endtask:check_raw_sample_cycle

    // 抽象职责：将有分配凭据的内部load完成转换为有限诊断进展，不写WB/资源/提交。
    function void apply_vector_flow_progress_raw(input memblock_sync_pkg::dispatch_raw_vec_flow_t raw);
        memblock_uid_t uid;
        memblock_rob_key_t rob;
        memblock_vector_runtime rt;
        main_control_transaction tr;
        vector_flow_binding_t binding;
        string key;
        if(vector_flow_observed_version!=memblock_sync_pkg::vector_flow_observation_version) begin
            foreach(vector_flow_binding[i]) vector_flow_binding[i].valid=0;
            vector_flow_observed_version=memblock_sync_pkg::vector_flow_observation_version;
        end
        if(raw.observation_version!=vector_flow_observed_version || raw.slot>=16) return;
        rob='{flag:raw.rob_flag,value:raw.rob_value};
        if(raw.allocation) vector_flow_binding[raw.slot].valid=0;
        if(!data.lookup_active_uid_by_rob(rob,uid) || !data.vector_runtime_is_live(uid)) return;
        rt=data.vec_runtime_table[uid];tr=data.get_main_transaction(uid);
        if(rt.is_store || raw.uop_idx>=rt.data_uop_num ||
           raw.sample_flush_epoch<rt.activation_flush_epoch ||
           raw.pdest!=tr.vec_table.uop[raw.uop_idx].pdest ||
           rt.uop[raw.uop_idx].fire_count==0 ||
           raw.allocation_sample<rt.uop[raw.uop_idx].last_fire_sample_seq) return;
        // 同冻结组已知ALLOC被未知身份覆盖：只撤该活跃实例的诊断，不要求先建立被撤ALLOC的binding。
        if(raw.invalid_observation && raw.invalid_allocation) begin
            if(raw.sample_seq==raw.allocation_sample && raw.generation!=0 && raw.flow_budget<=31)
                rt.poison_load_request_diagnostic(raw.uop_idx);
            return;
        end
        if(raw.allocation) begin
            if(raw.sample_seq!=raw.allocation_sample || raw.generation==0 || raw.flow_budget>31) return;
            rt.clear_load_request_receipts(raw.uop_idx);
            binding.valid=1;binding.uid=uid;binding.dynamic_epoch=rt.dynamic_epoch;binding.allocation=raw;
            vector_flow_binding[raw.slot]=binding;
            rt.load_flow_allocation[raw.uop_idx].valid=1;
            rt.load_flow_allocation[raw.uop_idx].uid=binding.uid;
            rt.load_flow_allocation[raw.uop_idx].dynamic_epoch=binding.dynamic_epoch;
            rt.load_flow_allocation[raw.uop_idx].allocation=raw;
            if(!rt.load_flow_budget_valid[raw.uop_idx]) begin
                rt.load_flow_budget_valid[raw.uop_idx]=1;
                rt.load_flow_budget[raw.uop_idx]=raw.flow_budget;
            end
            return;
        end
        binding=vector_flow_binding[raw.slot];
        if(!binding.valid || binding.uid!=uid || binding.dynamic_epoch!=rt.dynamic_epoch ||
           binding.allocation.generation!=raw.generation ||
           binding.allocation.allocation_sample!=raw.allocation_sample ||
           binding.allocation.rob_flag!=raw.rob_flag || binding.allocation.rob_value!=raw.rob_value ||
           binding.allocation.uop_idx!=raw.uop_idx || binding.allocation.pdest!=raw.pdest ||
           raw.sample_seq<=raw.allocation_sample || !rt.load_flow_budget_valid[raw.uop_idx]) return;
        // 撤资格和真实输入凭据均不算FLOW；失效必须同步撤诊断缓存。
        if(raw.invalid_observation) begin rt.poison_load_request_diagnostic(raw.uop_idx);return;end
        if(raw.request_receipt) begin rt.register_load_request_receipt(raw);return;end
        // 真实请求是完整VA的唯一权威，禁止用反馈残值或静态主表地址补造身份。
        if(raw.external_miss && !raw.handled_by_mshr) return;
        if(!rt.bind_load_request_address(raw)) return;
        // 在原WB/预算提前返回之前核验联合键域，超预算新键必须使本epoch持续失效。
        rt.observe_external_dependency(raw);
        if(raw.external_miss) return;
        if(rt.uop[raw.uop_idx].written_back || rt.uop[raw.uop_idx].fault ||
           rt.load_flow_completed[raw.uop_idx]>=rt.load_flow_budget[raw.uop_idx]) return;
        key=$sformatf("%0d:%0h:%0h:%0h:%0h:%0h:%0h",raw.uop_idx,raw.vaddr,
            raw.elem_idx,raw.elem_inside,raw.mask,raw.reg_offset,raw.aligned_type);
        if(rt.completed_load_flow_keys.exists(key)) return;
        rt.completed_load_flow_keys[key]=1;
        rt.load_flow_completed[raw.uop_idx]++;rt.completed_load_flow_count++;
        rt.last_completed_load_flow[raw.uop_idx]=raw;
        if(rt.external_completed_count[raw.uop_idx]!=rt.load_flow_completed[raw.uop_idx]) begin
            rt.external_diagnostic_invalid[raw.uop_idx]=1;rt.external_diagnostic_version++;
        end
        `uvm_info("VEC_FLOW_PROGRESS",$sformatf("uid=%0d epoch=%0d uop=%0d slot=%0d generation=%0d elem=%0d count=%0d budget=%0d",
            uid,rt.dynamic_epoch,raw.uop_idx,raw.slot,raw.generation,raw.elem_idx,
            rt.completed_load_flow_count,rt.load_flow_budget[raw.uop_idx]),UVM_HIGH)
    endfunction

    // 抽象职责：按FIFO排空观测队列；单事件身份及去重由正式共用入口负责。
    function void service_vector_flow_progress();
        while(memblock_sync_pkg::raw_vec_flow_q.size()!=0) begin
            memblock_sync_pkg::dispatch_raw_vec_flow_t raw;
            raw=memblock_sync_pkg::raw_vec_flow_q.pop_front();
            apply_vector_flow_progress_raw(raw);
        end
    endfunction

    // 抽象职责：消费真实内部汇总，再以已结算LQ head开放唯一FOF的tail；不按WB数猜汇总。
    function void service_vector_fof_events();
        memblock_sync_pkg::dispatch_raw_vec_merge_t raw;
        memblock_vector_runtime rt;
        memblock_uid_t uid;
        memblock_rob_key_t rob;
        bit merged;
        while(memblock_sync_pkg::raw_vec_merge_q.size()!=0) begin
            raw=memblock_sync_pkg::raw_vec_merge_q.pop_front();
            rob='{flag:raw.rob_flag,value:raw.rob_value};
            if(!data.lookup_active_uid_by_rob(rob,uid)) begin
                if(data.vector_old_raw_protected(rob,raw.sample_seq,raw.sample_flush_epoch)) continue;
                `uvm_fatal("VEC_MERGE_OWNER","merge event has no protected active ROB owner")
            end
            if(!data.vec_runtime_table.exists(uid)) continue;
            rt=data.vec_runtime_table[uid];
            if(!rt.is_fof) continue;
            if(raw.sample_flush_epoch<rt.activation_flush_epoch || rt.canceled ||
               (data.active_redirect.valid && rob_order_util::rob_need_flush(rob,data.active_redirect))) continue;
            if(raw.uop_idx>=rt.data_uop_num || rt.uop[raw.uop_idx].fof_merge_seen ||
               rt.uop[raw.uop_idx].fire_count==0 || raw.sample_seq<rt.uop[raw.uop_idx].last_fire_sample_seq)
                `uvm_fatal("VEC_MERGE_EVENT","duplicate or unaccepted FOF merge result")
            rt.uop[raw.uop_idx].fof_merge_seen=1;
            rt.uop[raw.uop_idx].fof_merge_sample=raw.sample_seq;
            rt.uop[raw.uop_idx].fof_merge_vl=raw.vl;
            rt.uop[raw.uop_idx].fof_merge_exception=raw.exception_vec;
            `uvm_info("VEC_FOF_MERGE",$sformatf("uid=%0d uop=%0d vl=%0d exception=0x%0h sample=%0d",uid,raw.uop_idx,raw.vl,raw.exception_vec,raw.sample_seq),UVM_LOW)
        end
        if(!data.vector_fof_owner_valid) return;
        uid=data.vector_fof_uid; rt=data.vec_runtime_table[uid]; merged=1;
        foreach(rt.uop[i])
            if(!rt.uop[i].fof_merge_seen || rt.uop[i].fof_merge_sample>=memblock_sync_pkg::peek_current_dut_global_sample()) merged=0;
        void'(data.refresh_vector_tail_eligibility(uid,lsq_ctrl_model::get().lq_deq_ptr,1,merged));
    endfunction

    task collect_writeback_events_batch(ref memblock_wb_event_t events[$],
                                        ref longint unsigned sample_cycle,
                                        ref bit sample_cycle_valid);
        memblock_sync_pkg::dispatch_raw_int_wb_t raw_int_wb;
        memblock_sync_pkg::dispatch_raw_vec_wb_t raw_vec_wb;
        memblock_sync_pkg::dispatch_raw_iq_feedback_t raw_iq;
        memblock_wb_event_t wb_event;

        // 中文注释：IQ hit 是 STA real-WB 的语义前置事件。各 raw queue 内仍保持 FIFO，
        // 这里只固定同一采样 batch 的跨队列顺序，再交给 batch handler 做 redirect-first。
        while (memblock_sync_pkg::pop_raw_iq_feedback(raw_iq)) begin
            check_raw_sample_cycle(raw_iq.cycle, sample_cycle, sample_cycle_valid, "iq_feedback");
            if (convert_raw_iq_feedback(raw_iq, wb_event)) begin
                events.push_back(wb_event);
            end
        end
        while (memblock_sync_pkg::pop_raw_int_wb(raw_int_wb)) begin
            check_raw_sample_cycle(raw_int_wb.cycle, sample_cycle, sample_cycle_valid, "int_wb");
            if (convert_raw_int_wb(raw_int_wb, wb_event)) begin
                events.push_back(wb_event);
            end
        end
        while (memblock_sync_pkg::pop_raw_vec_wb(raw_vec_wb)) begin
            check_raw_sample_cycle(raw_vec_wb.cycle,sample_cycle,sample_cycle_valid,"vector_wb");
            if(vector_wb_converter.convert(raw_vec_wb,wb_event)) events.push_back(wb_event);
        end
    endtask:collect_writeback_events_batch

    task collect_ctrl_redirect_events_batch(ref memblock_wb_event_t events[$],
                                            ref memblock_sync_pkg::dispatch_raw_ctrl_t deferred_ctrl[$],
                                            ref longint unsigned sample_cycle,
                                            ref bit sample_cycle_valid);
        memblock_sync_pkg::dispatch_raw_ctrl_t raw_ctrl;
        memblock_wb_event_t wb_event;

        while (memblock_sync_pkg::pop_raw_ctrl(raw_ctrl)) begin
            check_raw_sample_cycle(raw_ctrl.cycle, sample_cycle, sample_cycle_valid, "ctrl");
            deferred_ctrl.push_back(raw_ctrl);
            if (convert_raw_memory_violation(raw_ctrl, wb_event)) begin
                events.push_back(wb_event);
            end
        end
    endtask:collect_ctrl_redirect_events_batch

endclass:dispatch_monitor_event_adapter

`endif
