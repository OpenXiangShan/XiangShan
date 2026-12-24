//=========================================================
//File name    : soft_test_memblock_pending_mmio_directed_sequence.sv
//Author       : OpenAI_Codex
//Module name  : soft_test_memblock_pending_mmio_directed_sequence
//Discribution : software-only pending-MMIO owner-contract checks
//Date         : 2026-07-22
//=========================================================
`ifndef SOFT_TEST_MEMBLOCK_PENDING_MMIO_DIRECTED_SEQUENCE__SV
`define SOFT_TEST_MEMBLOCK_PENDING_MMIO_DIRECTED_SEQUENCE__SV

// 中文注释：生产enqueue类在同package稍后定义，专项复用其正式cancel应用入口。
typedef class memblock_lsqenq_dispatch_base_sequence;

// 中文注释：仅在 ambiguous/new-owner directed 场景的单次 resolver 调用期间
// 捕获预期 MMIO_RESOLVE fatal；ID相同但消息原因不同的 fatal 仍继续抛出。
class memblock_pending_mmio_expected_fatal_catcher extends uvm_report_catcher;
    int unsigned caught_count;
    string expected_message_pattern;

    function new(
        string name = "memblock_pending_mmio_expected_fatal_catcher",
        string message_pattern = "*cannot prove LOAD MMIO stale ownership*"
    );
        super.new(name);
        caught_count = 0;
        expected_message_pattern = message_pattern;
    endfunction:new

    virtual function action_e catch();
        if (get_severity() == UVM_FATAL &&
            get_id() == "MMIO_RESOLVE" &&
            uvm_pkg::uvm_is_match(expected_message_pattern, get_message())) begin
            caught_count++;
            return CAUGHT;
        end
        return THROW;
    endfunction:catch
endclass:memblock_pending_mmio_expected_fatal_catcher

class memblock_pending_mmio_rob_expected_fatal_catcher extends uvm_report_catcher;
    int unsigned caught_count;

    function new(string name = "memblock_pending_mmio_rob_expected_fatal_catcher");
        super.new(name);
        caught_count = 0;
    endfunction:new

    virtual function action_e catch();
        if (get_severity() == UVM_FATAL &&
            get_id() == "ROB_ADMISSION_WINDOW") begin
            caught_count++;
            return CAUGHT;
        end
        return THROW;
    endfunction:catch
endclass:memblock_pending_mmio_rob_expected_fatal_catcher

class memblock_pending_mmio_int_wb_expected_fatal_catcher extends uvm_report_catcher;
    int unsigned caught_count;
    string expected_message_pattern;

    function new(
        string name = "memblock_pending_mmio_int_wb_expected_fatal_catcher",
        string message_pattern = "*lost active SQ mapping before sqDeq*"
    );
        super.new(name);
        caught_count = 0;
        expected_message_pattern = message_pattern;
    endfunction:new

    virtual function action_e catch();
        if (get_severity() == UVM_FATAL &&
            get_id() == "INT_WB_ATTACH" &&
            uvm_pkg::uvm_is_match(expected_message_pattern, get_message())) begin
            caught_count++;
            return CAUGHT;
        end
        return THROW;
    endfunction:catch
endclass:memblock_pending_mmio_int_wb_expected_fatal_catcher

// 中文注释：仅用于取消目标算法负例；单次调用期间精确匹配报告ID和完整原因，
// 不降级其他fatal，移除catcher后必须恰好捕获一次并重建隔离fixture。
class memblock_cancel_target_expected_fatal_catcher extends uvm_report_catcher;
    int unsigned caught_count;
    string expected_id;
    string expected_message;

    function new(string report_id, string message_text);
        super.new("cancel_target_expected_fatal");
        caught_count = 0;
        expected_id = report_id;
        expected_message = message_text;
    endfunction:new

    virtual function action_e catch();
        if (get_severity() == UVM_FATAL &&
            get_id() == expected_id &&
            get_message() == expected_message) begin
            caught_count++;
            return CAUGHT;
        end
        return THROW;
    endfunction:catch
endclass:memblock_cancel_target_expected_fatal_catcher

class soft_test_memblock_pending_mmio_directed_sequence extends
    soft_test_memblock_dispatch_smoke_sequence;

    `uvm_object_utils(soft_test_memblock_pending_mmio_directed_sequence)
    localparam int unsigned MEMBLOCK_LOAD_MMIO_TEST_MAX_SAMPLE_OFFSET = 2;

    extern function new(
        string name = "soft_test_memblock_pending_mmio_directed_sequence"
    );
    extern virtual task body();
    extern virtual task ensure_directed_helpers();
    extern virtual task reset_directed_owner_state();
    extern virtual task wait_for_dut_sample_watermark(
        input longint unsigned target_sample_seq,
        input string scenario_name
    );
    extern virtual task run_inactive_head_pointer_scenario();
    extern virtual task run_directed_tag_scenario();
    extern virtual task run_monitor_raw_scenario();
    extern virtual task run_cbo_store_mmio_consume_scenario();
    extern virtual task run_cbo_fault_late_sta_scenario();
    extern virtual task run_cbo_fault_observed_redirect_coverage_scenario();
    extern virtual task run_store_post_sqdeq_wb_attach_scenario();
    extern virtual task run_uncache_redirect_window_guard_scenario();
    extern virtual task run_incompatible_store_mmio_fatal_scenario();
    extern virtual task run_uncache_retry_boost_scenario();
    extern virtual task run_queued_uncache_retry_acceptance_scenario();
    extern virtual task run_queued_cbo_completion_scenario();
    extern virtual task run_rollback_xmr_path_scenario();
    extern virtual task run_rollback_subtype_decode_scenario();
    extern virtual task run_rollback_cross_sample_cache_scenario();
    extern virtual task run_cancel_window_deferred_dependency_scenario(
        input bit wrap_keys, input bit related_deq);
    extern virtual task run_stale_load_overlap_scenario(input bit one_cycle_late);
    extern virtual task run_surviving_load_overlap_scenario(input bit one_cycle_late);
    extern virtual task run_mixed_wrap_overlap_fatal_scenario(input bit one_cycle_late);
    extern virtual task run_new_owner_r_overlap_fatal_scenario();
    extern virtual task run_incompatible_r_overlap_fatal_scenario();
    extern virtual task run_deleted_load_stale_scenario(input int unsigned sample_offset);
    extern virtual task run_r2_active_survivor_current_scenario();
    extern virtual task run_r2_survivor_with_deleted_history_fatal_scenario();
    extern virtual task run_r3_deleted_load_fatal_scenario();
    extern virtual task run_r2_no_history_fatal_scenario();
    extern virtual task run_new_owner_overlap_fatal_scenario();
    extern virtual task run_r2_wrap_ambiguity_fatal_scenario();
    extern virtual task run_r2_non_load_fatal_scenario();
    extern virtual task run_fault_head_suppress_scenario();
    extern virtual task run_commit_batch_redirect_survivor_scenario();
    extern virtual task run_commit_batch_redirect_mixed_cancel_scenario();
    extern virtual task run_global_stop_raw_drain_scenario();
    extern virtual task run_cancel_target_delayed_compare_scenario();
    extern virtual task run_cancel_target_multi_record_scenario();
    extern virtual task run_cancel_target_missing_scenario();
    extern virtual task run_cancel_target_held_change_scenario();
    extern virtual task run_cancel_target_mismatch_scenario();
    extern virtual task run_cancel_target_fault_sq_cancel_scenario();
    extern virtual task run_cancel_target_fault_sq_deq_scenario();
    extern virtual task run_cancel_cleanup_pinned_records_scenario();
    extern virtual task reset_cancel_target_fixture();
    extern virtual function void add_cancel_target_record(
        input int unsigned record_id, input longint unsigned target_sample,
        input int unsigned lq_count, input int unsigned sq_count);
    extern virtual function void add_cancel_target_sample(
        input longint unsigned sample_seq,
        input int unsigned lq_count, input int unsigned sq_count);
    extern virtual function void expect_cancel_target_fatal(
        input string report_id, input string message_text);

    extern virtual task build_load_store_table();
    extern virtual task build_load_table(input int unsigned load_count);
    extern virtual task build_store_table();
    extern virtual task build_cbo_table();
    extern virtual task build_two_cbo_fault_table();
    extern virtual task build_cbo_rob_reuse_table();
    extern virtual task activate_directed_store_issue(
        input memblock_uid_t uid,
        input int unsigned dynamic_epoch
    );
    extern virtual function memblock_sync_pkg::dispatch_raw_int_wb_t make_sta0_raw(
        input memblock_uid_t uid,
        input bit [23:0] exception_vec
    );
    extern virtual task run_rob_wrap_admission_fatal_scenario(input string scenario_name);
    extern virtual task establish_redirect_anchor(
        input memblock_redirect_payload_t redirect,
        input string scenario_name,
        output longint unsigned anchor_sample_seq
    );
    extern virtual task prepare_redirect_deleted_owner_window(
        input memblock_uid_t victim_uids[$],
        input memblock_redirect_payload_t redirect,
        input string scenario_name,
        output longint unsigned anchor_sample_seq
    );
    extern virtual task apply_load_mmio_raw(
        input bit [MEMBLOCK_ROB_VALUE_W-1:0] rob_value,
        input longint unsigned sample_seq,
        input string scenario_name,
        input bit expect_fatal = 1'b0,
        input string expected_fatal_pattern = ""
    );
    extern virtual task apply_store_mmio_raw(
        input bit [MEMBLOCK_ROB_VALUE_W-1:0] rob_value,
        input longint unsigned sample_seq,
        input string scenario_name,
        input bit expect_fatal = 1'b0,
        input string expected_fatal_pattern = ""
    );
    extern virtual task check_load_head_sideband(input memblock_uid_t expected_uid,
                                                 input string scenario_name);
    extern virtual function memblock_wb_event_t make_uncache_nack_event(
        input memblock_uid_t uid,
        input memblock_rollback_subtype_e subtype = MEMBLOCK_ROLLBACK_SUBTYPE_UNCACHE_NACK,
        input bit flush_itself = 1'b1,
        input bit has_dynamic_epoch = 1'b1
    );

endclass:soft_test_memblock_pending_mmio_directed_sequence

function soft_test_memblock_pending_mmio_directed_sequence::new(
    string name = "soft_test_memblock_pending_mmio_directed_sequence"
);
    super.new(name);
endfunction:new

task soft_test_memblock_pending_mmio_directed_sequence::body();
    ensure_directed_helpers();
    bind_soft_commit_observer();
    run_inactive_head_pointer_scenario();
    run_directed_tag_scenario();
    run_monitor_raw_scenario();
    run_cbo_store_mmio_consume_scenario();
    run_queued_cbo_completion_scenario();
    run_cbo_fault_late_sta_scenario();
    run_cbo_fault_observed_redirect_coverage_scenario();
    run_store_post_sqdeq_wb_attach_scenario();
    run_uncache_redirect_window_guard_scenario();
    run_incompatible_store_mmio_fatal_scenario();
    run_uncache_retry_boost_scenario();
    run_rollback_xmr_path_scenario();
    run_rollback_subtype_decode_scenario();
    run_rollback_cross_sample_cache_scenario();
    run_stale_load_overlap_scenario(1'b0);
    run_stale_load_overlap_scenario(1'b1);
    run_surviving_load_overlap_scenario(1'b0);
    run_surviving_load_overlap_scenario(1'b1);
    run_mixed_wrap_overlap_fatal_scenario(1'b0);
    run_mixed_wrap_overlap_fatal_scenario(1'b1);
    run_new_owner_r_overlap_fatal_scenario();
    run_incompatible_r_overlap_fatal_scenario();
    run_deleted_load_stale_scenario(0);
    run_deleted_load_stale_scenario(1);
    run_deleted_load_stale_scenario(2);
    run_r2_active_survivor_current_scenario();
    run_r2_survivor_with_deleted_history_fatal_scenario();
    run_r3_deleted_load_fatal_scenario();
    run_r2_no_history_fatal_scenario();
    run_new_owner_overlap_fatal_scenario();
    run_r2_wrap_ambiguity_fatal_scenario();
    run_r2_non_load_fatal_scenario();
    run_fault_head_suppress_scenario();
    run_commit_batch_redirect_survivor_scenario();
    run_commit_batch_redirect_mixed_cancel_scenario();
    run_cancel_target_delayed_compare_scenario();
    run_cancel_target_multi_record_scenario();
    run_cancel_target_missing_scenario();
    run_cancel_target_held_change_scenario();
    run_cancel_target_mismatch_scenario();
    run_cancel_target_fault_sq_cancel_scenario();
    run_cancel_target_fault_sq_deq_scenario();
    run_cancel_cleanup_pinned_records_scenario();
    run_global_stop_raw_drain_scenario();
    `uvm_info(get_type_name(), "pending-MMIO directed owner-contract checks completed", UVM_LOW)
endtask:body

// 中文注释：uvm_do_on 可能跳过继承的 pre_body，本 helper 按 base sequence
// 的现有构造合同幂等补齐 handle 与 bind；不调用 pre_body，也不 reset 公共状态。
task soft_test_memblock_pending_mmio_directed_sequence::ensure_directed_helpers();
    seq_csr_common::init();
    data = common_data_transaction::get();
    if (lsq_ctrl == null) begin
        lsq_ctrl = lsq_ctrl_model::get();
    end
    if (issue_sched == null) begin
        issue_sched = issue_queue_scheduler::type_id::create("issue_sched");
    end
    if (field_assigner == null) begin
        field_assigner = issue_field_assigner::type_id::create("field_assigner");
    end
    if (writeback_handler == null) begin
        writeback_handler = writeback_status_handler::type_id::create("writeback_handler");
    end
    if (monitor_batch_handler == null) begin
        monitor_batch_handler = dispatch_monitor_batch_handler::type_id::create(
            "monitor_batch_handler");
    end
    if (exception_handler == null) begin
        exception_handler = exception_redirect_replay_handler::type_id::create(
            "exception_handler");
    end
    monitor_commit_handler = lsq_commit_handler::get();
    if (monitor_adapter == null) begin
        monitor_adapter = dispatch_monitor_event_adapter::type_id::create("monitor_adapter");
    end

    if (data == null || lsq_ctrl == null || issue_sched == null ||
        field_assigner == null || writeback_handler == null ||
        monitor_batch_handler == null || exception_handler == null ||
        monitor_commit_handler == null || monitor_adapter == null) begin
        `uvm_fatal(get_type_name(), "failed to initialize pending-MMIO directed helpers")
    end
    monitor_batch_handler.bind_writeback_handler(writeback_handler);
    monitor_commit_handler.bind_lsq_ctrl(lsq_ctrl);
    monitor_adapter.bind_commit_handler(monitor_commit_handler);
    // directed 场景与 monitor adapter 必须观察同一个 commit/deq/head owner。
    commit_handler = monitor_commit_handler;
endtask:ensure_directed_helpers

// 中文注释：仅验证本Bug的依赖与资源守恒合同。窗口和owner均由生产
// admission/reservation/redirect入口创建；人工raw只在本软件专项中注入。
task soft_test_memblock_pending_mmio_directed_sequence::run_cancel_window_deferred_dependency_scenario(
    input bit wrap_keys, input bit related_deq
);
    memblock_issue_q_item_t fired_items[$];
    memblock_uid_t victim_uids[$];
    memblock_redirect_payload_t redirect;
    memblock_sync_pkg::dispatch_raw_ctrl_t raw;
    memblock_sync_pkg::dispatch_raw_ctrl_t saved_raw;
    memblock_sync_pkg::dispatch_raw_ctrl_t empty_raw;
    memblock_sync_pkg::dispatch_raw_ctrl_t pending[$];
    memblock_lq_key_t lq_head;
    memblock_sq_key_t sq_head;
    memblock_lq_key_t lq_tail;
    memblock_sq_key_t sq_tail;
    memblock_lq_key_t lq_next;
    memblock_lsqenq_dispatch_base_sequence enq;
    status_transaction status;
    longint unsigned anchor_sample;
    int record_idx;
    int unsigned expected_cancel;

    ensure_directed_helpers();
    reset_directed_owner_state();
    clear_manual_main_table();
    for (int unsigned uid = 0; uid < 6; uid++) begin
        set_manual_main_transaction(uid,
            make_directed_transaction($sformatf("cancel_dependency_%0d", uid),
                (uid % 2 == 0) ? MEMBLOCK_OP_CLASS_STORE : MEMBLOCK_OP_CLASS_INT_LOAD,
                uid, 64'h0000_0000_8400_1000 + uid * 64'h1000));
    end
    import_manual_main_table();
    if (wrap_keys) begin
        lsq_ctrl.lq_enq_ptr = '{flag:1'b0, value:MEMBLOCK_LQ_SIZE-1};
        lsq_ctrl.lq_deq_ptr = lsq_ctrl.lq_enq_ptr;
        lsq_ctrl.sq_enq_ptr = '{flag:1'b0, value:MEMBLOCK_SQ_SIZE-1};
        lsq_ctrl.sq_deq_ptr = lsq_ctrl.sq_enq_ptr;
    end
    admit_lsq_and_route_issue();
    fire_all_issue_items(fired_items);
    if (commit_handler.deferred_ctrl_blocks_deleted_owner_window()) begin
        `uvm_fatal(get_type_name(), "empty/no-window dependency unexpectedly blocked")
    end
    for (int unsigned uid = 2; uid < 6; uid++) victim_uids.push_back(uid);
    redirect = '{default:'0};
    redirect.valid = 1'b1;
    redirect.flush_itself = 1'b1;
    redirect.level = 1'b1;
    redirect.rob_key = data.get_status(2).get_rob_key();
    prepare_redirect_deleted_owner_window(victim_uids, redirect,
        "cancel-deferred-dependency", anchor_sample);
    record_idx = data.find_cancel_record_index_by_id(data.redirect_deleted_owner_record_id);
    if (record_idx < 0 ||
        data.cancel_record_q[record_idx].software_cancel_lq_count != 2 ||
        data.cancel_record_q[record_idx].software_cancel_sq_count != 2) begin
        `uvm_fatal(get_type_name(), "production redirect did not preserve two victims per queue")
    end
    status = data.get_status(0);
    data.set_status_field(0, MEMBLOCK_STATUS_STA_WRITEBACK, 1'b1);
    data.set_status_field(0, MEMBLOCK_STATUS_STA_FAULT, 1'b1);
    if (!data.capture_pending_store_fault(0, MEMBLOCK_ISSUE_TARGET_STA,
            status.sta_issue_epoch, status.replay_seq, 24'h8000, $time)) begin
        `uvm_fatal(get_type_name(), "failed to establish old store real-WB barrier")
    end
    lq_head = lsq_ctrl.lq_deq_ptr;
    sq_head = lsq_ctrl.sq_deq_ptr;
    lq_tail = lsq_ctrl.lq_enq_ptr;
    sq_tail = lsq_ctrl.sq_enq_ptr;
    raw = memblock_sync_pkg::make_empty_raw_ctrl();
    raw.valid = 1'b1;
    raw.lq_deq = 1;
    raw.sq_deq = 1;
    lq_next = lsq_ctrl_model::advance_lq_key(lq_head, 1);
    raw.lq_deq_ptr_flag = lq_next.flag;
    raw.lq_deq_ptr_value = lq_next.value;
    raw.cycle = $time;
    memblock_sync_pkg::push_deferred_raw_ctrl(raw);
    data.service_redirect_deleted_owner_window(
        data.redirect_deleted_owner_expire_sample - 1,
        commit_handler.deferred_ctrl_blocks_deleted_owner_window());
    if (data.cancel_record_q[record_idx].software_count_finalized) begin
        `uvm_fatal(get_type_name(), "owner window finalized before expiry")
    end
    wait_for_dut_sample_watermark(data.redirect_deleted_owner_expire_sample + 1,
        "cancel-dependency-expire");
    if (commit_handler.deferred_ctrl_blocks_deleted_owner_window()) begin
        `uvm_fatal(get_type_name(), "unrelated live old store blocked cancel finalization")
    end
    saved_raw = raw;
    // 负向只改变注入事实；查询不得修改真实资源、FIFO或取消数。
    memblock_sync_pkg::deferred_raw_ctrl_q[0].lq_deq_ptr_flag = ~raw.lq_deq_ptr_flag;
    if (!commit_handler.deferred_ctrl_blocks_deleted_owner_window()) begin
        `uvm_fatal(get_type_name(), "discontinuous LQ pointer was accepted as unrelated")
    end
    memblock_sync_pkg::deferred_raw_ctrl_q[0] = saved_raw;
    memblock_sync_pkg::deferred_raw_ctrl_q[0].lq_deq = 4;
    if (!commit_handler.deferred_ctrl_blocks_deleted_owner_window()) begin
        `uvm_fatal(get_type_name(), "over-capacity LQ count was accepted as unrelated")
    end
    memblock_sync_pkg::deferred_raw_ctrl_q[0] = saved_raw;
    if (!MEMBLOCK_DUT_HAS_SQ_DEQ_PTR) begin
        memblock_sync_pkg::deferred_raw_ctrl_q[0].sq_deq_ptr_valid = 1'b1;
        if (!commit_handler.deferred_ctrl_blocks_deleted_owner_window()) begin
            `uvm_fatal(get_type_name(), "V2 unexpected SQ pointer was accepted")
        end
        memblock_sync_pkg::deferred_raw_ctrl_q[0] = saved_raw;
    end
    empty_raw = memblock_sync_pkg::make_empty_raw_ctrl();
    empty_raw.valid = 1'b1;
    memblock_sync_pkg::push_deferred_raw_ctrl(empty_raw);
    raw = empty_raw;
    raw.sq_deq = 1;
    memblock_sync_pkg::push_deferred_raw_ctrl(raw);
    if (!commit_handler.deferred_ctrl_blocks_deleted_owner_window() ||
        memblock_sync_pkg::deferred_raw_ctrl_q.size() != 3) begin
        `uvm_fatal(get_type_name(), "zero-deq raw hid a later related SQ dequeue")
    end
    void'(memblock_sync_pkg::deferred_raw_ctrl_q.pop_back());
    raw = empty_raw;
    raw.lq_deq = 1;
    lq_next = lsq_ctrl_model::advance_lq_key(lq_head, 2);
    raw.lq_deq_ptr_flag = lq_next.flag;
    raw.lq_deq_ptr_value = lq_next.value;
    memblock_sync_pkg::push_deferred_raw_ctrl(raw);
    if (!commit_handler.deferred_ctrl_blocks_deleted_owner_window()) begin
        `uvm_fatal(get_type_name(), "zero-deq raw hid a later related LQ dequeue")
    end
    void'(memblock_sync_pkg::deferred_raw_ctrl_q.pop_back());
    void'(memblock_sync_pkg::deferred_raw_ctrl_q.pop_back());
    raw = saved_raw;
    if (related_deq) begin
        raw.lq_deq = 2;
        raw.sq_deq = 2;
        lq_next = lsq_ctrl_model::advance_lq_key(lq_head, 2);
        raw.lq_deq_ptr_flag = lq_next.flag;
        raw.lq_deq_ptr_value = lq_next.value;
        memblock_sync_pkg::deferred_raw_ctrl_q[0] = raw;
    end
    if (commit_handler.deferred_ctrl_blocks_deleted_owner_window() != related_deq) begin
        `uvm_fatal(get_type_name(), "mixed raw dependency did not match deleted-owner overlap")
    end
    data.service_redirect_deleted_owner_window(
        memblock_sync_pkg::peek_current_dut_global_sample(),
        commit_handler.deferred_ctrl_blocks_deleted_owner_window());
    if (data.cancel_record_q[record_idx].software_count_finalized == related_deq) begin
        `uvm_fatal(get_type_name(), "window finalization ignored related-deq dependency")
    end
    monitor_adapter.apply_deferred_ctrl_updates_batch(pending);
    if (lsq_ctrl.lq_deq_ptr != lq_head || lsq_ctrl.sq_deq_ptr != sq_head ||
        lsq_ctrl.lq_free_count != MEMBLOCK_LQ_SIZE - 3 ||
        lsq_ctrl.sq_free_count != MEMBLOCK_SQ_SIZE - 3 ||
        lsq_ctrl.lq_enq_ptr != lq_tail || lsq_ctrl.sq_enq_ptr != sq_tail ||
        memblock_sync_pkg::deferred_raw_ctrl_q.size() != 1 ||
        memblock_sync_pkg::deferred_raw_ctrl_q[0] != raw ||
        data.pending_lq_cancel_count != 2 || data.pending_sq_cancel_count != 2 ||
        data.redirect_deleted_lq_owner_by_key.num() != 2 ||
        data.redirect_deleted_sq_owner_by_key.num() != 2) begin
        `uvm_fatal(get_type_name(), "blocked full raw partially released or dependency query mutated state")
    end
    if (related_deq) begin
        data.set_status_field(0, MEMBLOCK_STATUS_STD_WRITEBACK, 1'b1);
        monitor_adapter.apply_deferred_ctrl_updates_batch(pending);
        if (memblock_sync_pkg::deferred_raw_ctrl_q.size() != 0 ||
            data.pending_lq_cancel_count != 1 || data.pending_sq_cancel_count != 1 ||
            data.cancel_record_q[record_idx].software_cancel_lq_count != 1 ||
            data.cancel_record_q[record_idx].software_cancel_sq_count != 1 ||
            data.redirect_deleted_lq_owner_by_key.num() != 1 ||
            data.redirect_deleted_sq_owner_by_key.num() != 1) begin
            `uvm_fatal(get_type_name(), "related late-deq did not subtract exactly one deleted owner per queue")
        end
        data.service_redirect_deleted_owner_window(
            memblock_sync_pkg::peek_current_dut_global_sample(),
            commit_handler.deferred_ctrl_blocks_deleted_owner_window());
    end
    expected_cancel = related_deq ? 1 : 2;
    lq_head = lsq_ctrl.lq_deq_ptr;
    sq_head = lsq_ctrl.sq_deq_ptr;
    enq = memblock_lsqenq_dispatch_base_sequence::type_id::create("cancel_dependency_enq");
    enq.apply_pending_lsq_cancels();
    enq.apply_pending_lsq_cancels();
    if (!data.cancel_record_q[record_idx].software_applied ||
        lsq_ctrl.lq_deq_ptr != lq_head || lsq_ctrl.sq_deq_ptr != sq_head ||
        lsq_ctrl.lq_enq_ptr != lsq_ctrl_model::rewind_lq_key(lq_tail, expected_cancel) ||
        lsq_ctrl.sq_enq_ptr != lsq_ctrl_model::rewind_sq_key(sq_tail, expected_cancel) ||
        lsq_ctrl.lq_free_count != MEMBLOCK_LQ_SIZE - (related_deq ? 0 : 1) ||
        lsq_ctrl.sq_free_count != MEMBLOCK_SQ_SIZE - (related_deq ? 0 : 1) ||
        data.pending_lq_cancel_count != 0 || data.pending_sq_cancel_count != 0) begin
        `uvm_fatal(get_type_name(), "cancel did not apply only the remaining tail/free amount exactly once")
    end
    if (!related_deq) begin
        data.set_status_field(0, MEMBLOCK_STATUS_STD_WRITEBACK, 1'b1);
        monitor_adapter.apply_deferred_ctrl_updates_batch(pending);
    end
    monitor_adapter.apply_deferred_ctrl_updates_batch(pending);
    if (memblock_sync_pkg::deferred_raw_ctrl_q.size() != 0 ||
        lsq_ctrl.lq_free_count != MEMBLOCK_LQ_SIZE ||
        lsq_ctrl.sq_free_count != MEMBLOCK_SQ_SIZE) begin
        `uvm_fatal(get_type_name(), "old store dequeue after cancel leaked or double-released capacity")
    end
    data.service_redirect_deleted_owner_window(
        memblock_sync_pkg::peek_current_dut_global_sample(),
        commit_handler.deferred_ctrl_blocks_deleted_owner_window());
    if (data.redirect_deleted_owner_window_active ||
        data.redirect_deleted_lq_owner_by_key.num() != 0 ||
        data.redirect_deleted_sq_owner_by_key.num() != 0) begin
        `uvm_fatal(get_type_name(), "applied cancel left deleted-owner state behind")
    end
    `uvm_info("CANCEL_DEPENDENCY_TEST",
        $sformatf("cancel dependency contract completed wrap=%0d related=%0d", wrap_keys, related_deq), UVM_LOW)
endtask:run_cancel_window_deferred_dependency_scenario

task soft_test_memblock_pending_mmio_directed_sequence::run_rollback_xmr_path_scenario();
    string paths[$];
    uvm_hdl_data_t value;

    for (int idx = 0; idx < 3; idx++) begin
        paths.push_back($sformatf(
            "top_tb.U_MEMBLOCK._inner_LoadUnit_%0d_io_rollback_valid", idx));
        paths.push_back($sformatf(
            "top_tb.U_MEMBLOCK.inner_LoadUnit_%0d.s3_vp_match_fail", idx));
        paths.push_back($sformatf(
            "top_tb.U_MEMBLOCK.inner_LoadUnit_%0d.s3_frm_mis_flush", idx));
        paths.push_back($sformatf(
            "top_tb.U_MEMBLOCK.inner_LoadUnit_%0d.s3_ldld_rep_inst_last_REG", idx));
    end
    paths.push_back("top_tb.U_MEMBLOCK._inner_lsq_io_nack_rollback_0_valid");
    paths.push_back("top_tb.U_MEMBLOCK._inner_lsq_io_nuke_rollback_0_valid");
    paths.push_back("top_tb.U_MEMBLOCK._inner_lsq_io_nuke_rollback_1_valid");
    paths.push_back(
        "top_tb.U_MEMBLOCK.inner_lsq.loadQueue.uncacheBuffer._freeList_io_canAllocate_0");
    paths.push_back(
        "top_tb.U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_storeIn_0_valid");
    paths.push_back(
        "top_tb.U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_storeIn_1_valid");
    foreach (paths[idx]) begin
        value = '0;
        if (!uvm_hdl_read(paths[idx], value)) begin
            `uvm_fatal(get_type_name(),
                       $sformatf("rollback diagnostic XMR path is unreadable: %s",
                                 paths[idx]))
        end
    end
endtask:run_rollback_xmr_path_scenario

task soft_test_memblock_pending_mmio_directed_sequence::run_rollback_subtype_decode_scenario();
    memblock_sync_pkg::dispatch_raw_ctrl_t raw;
    memblock_wb_event_t wb_event;
    memblock_rollback_subtype_e expected[6];

    expected[0] = MEMBLOCK_ROLLBACK_SUBTYPE_LOAD_VP_MATCH;
    expected[1] = MEMBLOCK_ROLLBACK_SUBTYPE_LOAD_FRM_MISALIGN;
    expected[2] = MEMBLOCK_ROLLBACK_SUBTYPE_LOAD_LDLD_FETCH;
    expected[3] = MEMBLOCK_ROLLBACK_SUBTYPE_UNCACHE_NACK;
    expected[4] = MEMBLOCK_ROLLBACK_SUBTYPE_RAW_NUKE_0;
    expected[5] = MEMBLOCK_ROLLBACK_SUBTYPE_RAW_NUKE_1;
    for (int idx = 0; idx < 6; idx++) begin
        raw = memblock_sync_pkg::make_empty_raw_ctrl();
        raw.valid = 1'b1;
        raw.memory_violation_valid = 1'b1;
        raw.memory_violation_rob_valid = 1'b1;
        raw.memory_violation_rob_flag = 1'b1;
        raw.memory_violation_rob_value = 8'h52 + idx;
        raw.memory_violation_level = idx == 2 ? 1'b0 : 1'b1;
        raw.rollback_diag_valid = 1'b1;
        raw.rollback_diag_complete = 1'b1;
        // Only the selected input is required to be observable.  The zero
        // known masks on the other five lanes model legal inactive X bundles.
        raw.rollback_candidate_known[idx] = 1'b1;
        raw.rollback_candidate_valid[idx] = 1'b1;
        raw.rollback_candidate_rob_flag[idx] = 1'b1;
        raw.rollback_candidate_rob_value[idx] = 8'h52 + idx;
        raw.rollback_candidate_level[idx] = raw.memory_violation_level;
        raw.rollback_winner_known[idx] = 1'b1;
        raw.rollback_winner[idx] = 1'b1;
        case (idx)
            0: begin
                raw.rollback_lu_reason_known[0] = 1'b1;
                raw.rollback_lu_vp_match_fail[0] = 1'b1;
            end
            1: begin
                raw.rollback_lu_reason_known[1] = 1'b1;
                raw.rollback_lu_frm_mis_flush[1] = 1'b1;
            end
            2: begin
                raw.rollback_lu_reason_known[2] = 1'b1;
                raw.rollback_lu_ldld_resp_valid[2] = 1'b1;
                raw.rollback_lu_rep_frm_fetch[2] = 1'b1;
                raw.rollback_lu_ldld_rep_inst[2] = 1'b1;
            end
            3: raw.rollback_uncache_known = '1;
            default: begin end
        endcase
        if (!monitor_adapter.convert_raw_memory_violation(raw, wb_event) ||
            !wb_event.rollback_diag_valid || !wb_event.rollback_diag_complete ||
            wb_event.rollback_selected_input != idx ||
            wb_event.rollback_subtype != expected[idx]) begin
            `uvm_fatal(get_type_name(),
                       $sformatf("rollback subtype directed mismatch input=%0d got=%0d selected=%0d",
                                 idx, wb_event.rollback_subtype,
                                 wb_event.rollback_selected_input))
        end
    end
endtask:run_rollback_subtype_decode_scenario

task soft_test_memblock_pending_mmio_directed_sequence::run_rollback_cross_sample_cache_scenario();
    memblock_sync_pkg::dispatch_raw_ctrl_t input_snapshot;
    memblock_sync_pkg::dispatch_raw_ctrl_t repeated_snapshot;
    memblock_sync_pkg::dispatch_raw_ctrl_t resolved_snapshot;
    longint unsigned input_sample_seq;
    bit conflicting;

    memblock_sync_pkg::clear_rollback_provenance_cache();
    input_snapshot = memblock_sync_pkg::make_empty_raw_ctrl();
    input_snapshot.memory_violation_valid = 1'b1;
    input_snapshot.memory_violation_rob_valid = 1'b1;
    input_snapshot.memory_violation_rob_flag = 1'b1;
    input_snapshot.memory_violation_rob_value = 8'h7e;
    input_snapshot.memory_violation_level = 1'b1;
    input_snapshot.rollback_diag_valid = 1'b1;
    input_snapshot.rollback_diag_complete = 1'b1;
    // 中文注释：复刻原seed同ROB1/126的RAW-nuke0到RAW-nuke1跨拍来源变化。
    input_snapshot.rollback_candidate_known = '1;
    input_snapshot.rollback_candidate_valid[4] = 1'b1;
    input_snapshot.rollback_candidate_rob_flag[4] = 1'b1;
    input_snapshot.rollback_candidate_rob_value[4] = 8'h7e;
    input_snapshot.rollback_candidate_level[4] = 1'b1;
    input_snapshot.rollback_winner_known = 6'h37;
    input_snapshot.rollback_winner[4] = 1'b1;
    input_snapshot.rollback_raw_store_known = '1;
    memblock_sync_pkg::cache_rollback_input_provenance(input_snapshot, 100);

    if (!memblock_sync_pkg::resolve_rollback_output_provenance(
            1'b1, 8'h7e, 1'b1, 100,
            resolved_snapshot, input_sample_seq, conflicting) ||
        conflicting || input_sample_seq != 100 ||
        !memblock_sync_pkg::rollback_provenance_payload_equal(resolved_snapshot, input_snapshot)) begin
        `uvm_fatal(get_type_name(),
                   "same-sample rollback provenance did not copy the complete snapshot")
    end
    if (memblock_sync_pkg::resolve_rollback_output_provenance(
            1'b1, 8'h7e, 1'b1, 102,
            resolved_snapshot, input_sample_seq, conflicting) ||
        conflicting || input_sample_seq != 0 || resolved_snapshot.memory_violation_valid ||
        resolved_snapshot.rollback_diag_valid || resolved_snapshot.rollback_winner != '0 ||
        resolved_snapshot.rollback_candidate_valid != '0) begin
        `uvm_fatal(get_type_name(),
                   "missing current sample borrowed historical rollback provenance")
    end

    repeated_snapshot = input_snapshot;
    repeated_snapshot.rollback_candidate_valid = 6'b10_0000;
    repeated_snapshot.rollback_candidate_rob_flag = 6'b10_0000;
    repeated_snapshot.rollback_candidate_rob_value = '0;
    repeated_snapshot.rollback_candidate_rob_value[5] = 8'h7e;
    repeated_snapshot.rollback_candidate_level = 6'b10_0000;
    repeated_snapshot.rollback_winner = 6'b10_0000;
    memblock_sync_pkg::cache_rollback_input_provenance(repeated_snapshot, 102);
    if (!memblock_sync_pkg::resolve_rollback_output_provenance(
            1'b1, 8'h7e, 1'b1, 102,
            resolved_snapshot, input_sample_seq, conflicting) ||
        conflicting || input_sample_seq != 102 ||
        !memblock_sync_pkg::rollback_provenance_payload_equal(resolved_snapshot, repeated_snapshot)) begin
        `uvm_fatal(get_type_name(),
                   "cross-sample winner4 to winner5 change falsely conflicted")
    end
    // 中文注释：完整ROB flag/value和level仍参与本拍身份，错误身份必须失败且无旧值泄漏。
    for (int idx = 0; idx < 3; idx++) begin
        if (memblock_sync_pkg::resolve_rollback_output_provenance(
                idx == 0 ? 1'b0 : 1'b1,
                idx == 1 ? 8'h7f : 8'h7e,
                idx == 2 ? 1'b0 : 1'b1, 102,
                resolved_snapshot, input_sample_seq, conflicting) ||
            conflicting || input_sample_seq != 0 || resolved_snapshot.memory_violation_valid ||
            resolved_snapshot.rollback_diag_valid || resolved_snapshot.rollback_winner != '0) begin
            `uvm_fatal(get_type_name(), "rollback provenance ignored current ROB/level identity")
        end
    end
    // 中文注释：另一拍增加未获选候选合法；同一拍的重复证明才要求完整一致。
    repeated_snapshot.rollback_candidate_known[1] = 1'b1;
    repeated_snapshot.rollback_candidate_valid[1] = 1'b1;
    repeated_snapshot.rollback_candidate_rob_flag[1] = 1'b1;
    repeated_snapshot.rollback_candidate_rob_value[1] = 8'h7f;
    repeated_snapshot.rollback_candidate_level[1] = 1'b1;
    memblock_sync_pkg::cache_rollback_input_provenance(repeated_snapshot, 104);
    memblock_sync_pkg::cache_rollback_input_provenance(repeated_snapshot, 104);
    if (!memblock_sync_pkg::resolve_rollback_output_provenance(
            1'b1, 8'h7e, 1'b1, 104,
            resolved_snapshot, input_sample_seq, conflicting) || conflicting || input_sample_seq != 104 ||
        !memblock_sync_pkg::rollback_provenance_payload_equal(resolved_snapshot, repeated_snapshot)) begin
        `uvm_fatal(get_type_name(), "same-sample identical proof or cross-sample nonwinner change failed")
    end
    repeated_snapshot.rollback_candidate_rob_value[1] = 8'h80;
    memblock_sync_pkg::cache_rollback_input_provenance(repeated_snapshot, 104);
    if (memblock_sync_pkg::resolve_rollback_output_provenance(
            1'b1, 8'h7e, 1'b1, 104,
            resolved_snapshot, input_sample_seq, conflicting) ||
        !conflicting || input_sample_seq != 0 || resolved_snapshot.memory_violation_valid ||
        resolved_snapshot.rollback_diag_valid || resolved_snapshot.rollback_winner != '0) begin
        `uvm_fatal(get_type_name(),
                   "same-sample rollback proof conflict was not rejected atomically")
    end

    memblock_sync_pkg::clear_rollback_provenance_cache();
    memblock_sync_pkg::cache_rollback_input_provenance(input_snapshot, 108);
    if (memblock_sync_pkg::resolve_rollback_output_provenance(
            1'b1, 8'h7e, 1'b1, 107,
            resolved_snapshot, input_sample_seq, conflicting) || conflicting || input_sample_seq != 0 ||
        resolved_snapshot.memory_violation_valid || resolved_snapshot.rollback_diag_valid) begin
        `uvm_fatal(get_type_name(), "future rollback proof was used for an earlier output")
    end
    memblock_sync_pkg::clear_rollback_provenance_cache();
    if (memblock_sync_pkg::resolve_rollback_output_provenance(
            1'b1, 8'h7e, 1'b1, 108,
            resolved_snapshot, input_sample_seq, conflicting) || conflicting || input_sample_seq != 0 ||
        resolved_snapshot.memory_violation_valid || resolved_snapshot.rollback_diag_valid) begin
        `uvm_fatal(get_type_name(), "reset-cleared rollback provenance remained visible")
    end
    memblock_sync_pkg::cache_rollback_input_provenance(input_snapshot, 100);
    if (memblock_sync_pkg::resolve_rollback_output_provenance(
            1'b1, 8'h7e, 1'b1, 105,
            resolved_snapshot, input_sample_seq, conflicting) || conflicting || input_sample_seq != 0 ||
        memblock_sync_pkg::rollback_provenance_cache.size() != 0) begin
        `uvm_fatal(get_type_name(),
                   "expired rollback provenance remained visible")
    end
    memblock_sync_pkg::clear_rollback_provenance_cache();
    `uvm_info("ROLLBACK_SAME_SAMPLE_DIRECTED",
              "winner4 to winner5 isolation, current identity, strict same-sample conflicts and reset checks PASS", UVM_LOW)
endtask:run_rollback_cross_sample_cache_scenario

// 中文注释：每个 directed 场景只通过 LSQ/data owner 的公开 reset/bind API
// 建立独立 runtime；不直接写 status、active map、modeled head 或 LSQ pointer。
task soft_test_memblock_pending_mmio_directed_sequence::reset_directed_owner_state();
    if (data == null || lsq_ctrl == null || monitor_adapter == null) begin
        `uvm_fatal(get_type_name(),
                   "pending-MMIO directed test requires initialized data/LSQ/adapter owners")
    end
    lsq_ctrl.reset();
    if (commit_handler == null) begin
        commit_handler = lsq_commit_handler::get();
    end
    if (commit_handler == null) begin
        `uvm_fatal(get_type_name(), "LSQ sideband owner is unavailable; directed test is disabled")
    end
    commit_handler.reset_lsqcommit_runtime_state();
    commit_handler.bind_lsq_ctrl(lsq_ctrl);
    monitor_adapter.reset_cbo_store_mmio_level_context();
    monitor_adapter.reset_cbo_fault_late_sta_context();
    memblock_sync_pkg::reset_sbuffer_uncache_lifecycle();
endtask:reset_directed_owner_state

// 中文注释：directed sequence只等待 ctrl monitor/cancel snapshot owner推进的真实
// DUT sample watermark；本 helper只读取CSR monitor发布的global sample。
task soft_test_memblock_pending_mmio_directed_sequence::wait_for_dut_sample_watermark(
    input longint unsigned target_sample_seq,
    input string scenario_name
);
    if (target_sample_seq == 0) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("%s requested zero DUT sample watermark", scenario_name))
    end
    while (memblock_sync_pkg::peek_current_dut_global_sample() < target_sample_seq) begin
        @(memblock_sync_pkg::dut_sample_seq);
    end
endtask:wait_for_dut_sample_watermark

task soft_test_memblock_pending_mmio_directed_sequence::build_load_store_table();
    clear_manual_main_table();
    set_manual_main_transaction(
        0,
        make_directed_transaction("pending_mmio_directed_load",
                                  MEMBLOCK_OP_CLASS_INT_LOAD,
                                  0,
                                  64'h0000_0000_8100_1000));
    set_manual_main_transaction(
        1,
        make_directed_transaction("pending_mmio_directed_store",
                                  MEMBLOCK_OP_CLASS_STORE,
                                  1,
                                  64'h0000_0000_8100_2000));
    import_manual_main_table();
endtask:build_load_store_table

task soft_test_memblock_pending_mmio_directed_sequence::build_load_table(
    input int unsigned load_count
);
    if (load_count == 0 || load_count > 2) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("directed load table supports one or two entries, got %0d",
                             load_count))
    end
    clear_manual_main_table();
    for (int unsigned idx = 0; idx < load_count; idx++) begin
        set_manual_main_transaction(
            idx,
            make_directed_transaction($sformatf("pending_mmio_load_%0d", idx),
                                      MEMBLOCK_OP_CLASS_INT_LOAD,
                                      idx,
                                      64'h0000_0000_8200_1000 + (idx * 64'h1000)));
    end
    import_manual_main_table();
endtask:build_load_table

task soft_test_memblock_pending_mmio_directed_sequence::build_store_table();
    clear_manual_main_table();
    set_manual_main_transaction(
        0,
        make_directed_transaction("pending_mmio_store_0",
                                  MEMBLOCK_OP_CLASS_STORE,
                                  0,
                                  64'h0000_0000_8300_1000));
    set_manual_main_transaction(
        1,
        make_directed_transaction("pending_mmio_store_1",
                                  MEMBLOCK_OP_CLASS_STORE,
                                  1,
                                  64'h0000_0000_8300_2000));
    import_manual_main_table();
endtask:build_store_table

task soft_test_memblock_pending_mmio_directed_sequence::build_cbo_table();
    main_control_transaction cbo_tr;

    clear_manual_main_table();
    cbo_tr = make_directed_transaction("pending_mmio_cbo_clean",
                                       MEMBLOCK_OP_CLASS_STORE,
                                       0,
                                       64'h0000_0000_8400_1000);
    cbo_tr.op_class = MEMBLOCK_OP_CLASS_CBO;
    apply_op_class_template(cbo_tr, MEMBLOCK_LSUOP_CBO_CLEAN);
    cbo_tr.update_vaddr();
    set_manual_main_transaction(0, cbo_tr);
    import_manual_main_table();
endtask:build_cbo_table

task soft_test_memblock_pending_mmio_directed_sequence::build_two_cbo_fault_table();
    main_control_transaction cbo_tr;

    clear_manual_main_table();
    for (int unsigned uid = 0; uid < 2; uid++) begin
        cbo_tr = make_directed_transaction(
            $sformatf("pending_mmio_cbo_fault_%0d", uid),
            MEMBLOCK_OP_CLASS_STORE,
            uid,
            64'h0000_0000_8480_1000 + (uid * 64'h1000));
        cbo_tr.op_class = MEMBLOCK_OP_CLASS_CBO;
        apply_op_class_template(cbo_tr, MEMBLOCK_LSUOP_CBO_CLEAN);
        cbo_tr.sqIdx_flag = 1'b0;
        cbo_tr.sqIdx_value = uid[MEMBLOCK_SQ_VALUE_W-1:0];
        cbo_tr.update_vaddr();
        set_manual_main_transaction(uid, cbo_tr);
    end
    import_manual_main_table();
endtask:build_two_cbo_fault_table

task soft_test_memblock_pending_mmio_directed_sequence::build_cbo_rob_reuse_table();
    main_control_transaction main_tr;
    memblock_rob_key_t base_rob_key;
    memblock_rob_key_t rob_key;

    clear_manual_main_table();
    base_rob_key = '{flag:1'b0, value:'0};
    for (int unsigned uid = 0; uid <= 2 * MEMBLOCK_ROB_SIZE; uid++) begin
        main_tr = make_directed_transaction(
            $sformatf("pending_mmio_cbo_reuse_%0d", uid),
            MEMBLOCK_OP_CLASS_STORE,
            uid % MEMBLOCK_ROB_SIZE,
            64'h0000_0000_8500_0000 + (uid * 64'h40));
        rob_key = rob_order_util::rob_advance(base_rob_key, uid);
        main_tr.robIdx_flag = rob_key.flag;
        main_tr.robIdx_value = rob_key.value;
        if (uid == 0) begin
            main_tr.op_class = MEMBLOCK_OP_CLASS_CBO;
            apply_op_class_template(main_tr, MEMBLOCK_LSUOP_CBO_CLEAN);
            main_tr.update_vaddr();
        end
        set_manual_main_transaction(uid, main_tr);
    end
    import_manual_main_table();
endtask:build_cbo_rob_reuse_table

// 中文注释：本专项只构造 adapter 所需的 active ROB/SQ 与 STA/STD issue identity；
// 不驱动 DUT，也不伪造 writeback/terminal 结果。
task soft_test_memblock_pending_mmio_directed_sequence::activate_directed_store_issue(
    input memblock_uid_t uid,
    input int unsigned dynamic_epoch
);
    status_transaction status;

    data.activate_uid(uid, 1'b0, 1'b1);
    status = data.get_status(uid);
    status.dynamic_epoch = dynamic_epoch;
    data.set_status_field(uid, MEMBLOCK_STATUS_STA_DISPATCHED, 1'b1);
    data.set_status_field(uid, MEMBLOCK_STATUS_STD_DISPATCHED, 1'b1);
    status.set_target_issue_epoch(MEMBLOCK_ISSUE_TARGET_STA,
                                  data.alloc_issue_epoch());
    status.set_target_instance_flush_epoch(MEMBLOCK_ISSUE_TARGET_STA,
                                           memblock_sync_pkg::dispatch_flush_epoch);
    status.set_target_issue_epoch(MEMBLOCK_ISSUE_TARGET_STD,
                                  data.alloc_issue_epoch());
    status.set_target_instance_flush_epoch(MEMBLOCK_ISSUE_TARGET_STD,
                                           memblock_sync_pkg::dispatch_flush_epoch);
endtask:activate_directed_store_issue

function memblock_sync_pkg::dispatch_raw_int_wb_t
soft_test_memblock_pending_mmio_directed_sequence::make_sta0_raw(
    input memblock_uid_t uid,
    input bit [23:0] exception_vec
);
    memblock_sync_pkg::dispatch_raw_int_wb_t raw;
    status_transaction status;

    status = data.get_status(uid);
    raw = memblock_sync_pkg::make_empty_raw_int_wb();
    raw.valid = 1'b1;
    raw.source_kind = memblock_sync_pkg::MEMBLOCK_INT_WB_SOURCE_STA;
    raw.port_id = 0;
    raw.sample_flush_epoch = memblock_sync_pkg::dispatch_flush_epoch;
    raw.key_needs_state_lookup = 1'b1;
    raw.rob_valid = 1'b1;
    raw.rob_flag = status.robIdx_flag;
    raw.rob_value = status.robIdx_value;
    raw.flush_pipe_valid = 1'b1;
    raw.flush_pipe = 1'b0;
    raw.trigger_valid = 1'b1;
    raw.trigger = 4'hf;
    raw.exception_vec = exception_vec;
    raw.cycle = $time;
    return raw;
endfunction:make_sta0_raw

task soft_test_memblock_pending_mmio_directed_sequence::run_rob_wrap_admission_fatal_scenario(
    input string scenario_name
);
    memblock_pending_mmio_rob_expected_fatal_catcher catcher;
    memblock_uid_t candidate_uid;

    // 两个相邻 UID 不能伪造为同一 value 的 flag0/flag1 pair；该 pair
    // 在合法连续 ROB 序列中相隔 MEMBLOCK_ROB_SIZE。用完整 161-entry
    // 主表验证真实 invariant：距离160时上游 admission 被阻塞，不能建立 owner。
    build_random_main_table(MEMBLOCK_ROB_SIZE + 1);
    for (int unsigned uid = 0; uid < MEMBLOCK_ROB_SIZE; uid++) begin
        data.mark_uid_enqueued(uid);
    end
    candidate_uid = MEMBLOCK_ROB_SIZE;
    if (data.rob_admission_window_has_room(candidate_uid, scenario_name)) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("%s admitted distance=%0d candidate", scenario_name,
                             MEMBLOCK_ROB_SIZE))
    end

    catcher = new({scenario_name, "_catcher"});
    uvm_report_cb::add(null, catcher);
    data.activate_uid(candidate_uid, 1'b0, 1'b0);
    uvm_report_cb::delete(null, catcher);
    if (catcher.caught_count != 1 || data.uid_by_active_rob.num() != 0) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("%s expected ROB admission fatal/no owner, caught=%0d active=%0d",
                             scenario_name, catcher.caught_count,
                             data.uid_by_active_rob.num()))
    end
endtask:run_rob_wrap_admission_fatal_scenario

// 中文注释：使用与真实 responder/monitor相同的公开入口建立 redirect record、
// drive completion和monitor anchor；不直接写cancel record或anchor历史队列。
task soft_test_memblock_pending_mmio_directed_sequence::establish_redirect_anchor(
    input memblock_redirect_payload_t redirect,
    input string scenario_name,
    output longint unsigned anchor_sample_seq
);
    memblock_redirect_payload_t driven_redirect;
    memblock_sync_pkg::dispatch_raw_redirect_anchor_t anchor;

    data.request_redirect_flush(redirect);
    data.push_redirect_drive(redirect);
    if (!data.try_pop_redirect_drive(driven_redirect) ||
        !data.redirect_payload_equal(driven_redirect, redirect)) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("%s failed to acquire redirect drive", scenario_name))
    end
    data.mark_redirect_drive_done(driven_redirect);

    wait_for_dut_sample_watermark(1, {scenario_name, "-anchor"});
    anchor_sample_seq = memblock_sync_pkg::peek_current_dut_global_sample();
    anchor = memblock_sync_pkg::make_empty_raw_redirect_anchor();
    anchor.valid = 1'b1;
    anchor.level = redirect.level;
    anchor.is_vls_exception = redirect.is_vls_exception;
    anchor.effective_level = memblock_redirect_effective_level(redirect);
    anchor.rob_flag = redirect.rob_key.flag;
    anchor.rob_value = redirect.rob_key.value;
    anchor.sample_seq = anchor_sample_seq;
    anchor.cycle = $time;
    memblock_sync_pkg::push_raw_redirect_anchor(anchor);
    monitor_adapter.drain_lsq_timing_sidebands();
    monitor_adapter.service_lsq_timing_reconcile();
endtask:establish_redirect_anchor

// 中文注释：先通过reservation token公开API证明victim已对DUT可见，再等到R+1
// cancel watermark并调用正式redirect flush。deleted-owner窗口只能由生产代码创建。
task soft_test_memblock_pending_mmio_directed_sequence::prepare_redirect_deleted_owner_window(
    input memblock_uid_t victim_uids[$],
    input memblock_redirect_payload_t redirect,
    input string scenario_name,
    output longint unsigned anchor_sample_seq
);
    longint unsigned reservation_sample_seq;
    longint unsigned redirect_lsq_sample_seq;

    if (victim_uids.size() == 0) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("%s requires at least one redirect victim", scenario_name))
    end
    wait_for_dut_sample_watermark(1, {scenario_name, "-reservation"});
    reservation_sample_seq = memblock_sync_pkg::peek_current_dut_global_sample();
    foreach (victim_uids[idx]) begin
        int unsigned launch_epoch;

        launch_epoch = data.begin_lsq_reservation_launch(victim_uids[idx]);
        data.mark_lsq_reservation_sampled(victim_uids[idx], launch_epoch,
                                          reservation_sample_seq);
    end

    establish_redirect_anchor(redirect, scenario_name, anchor_sample_seq);
    redirect_lsq_sample_seq = anchor_sample_seq + 1;
    while (data.latest_drained_cancel_sample_seq < redirect_lsq_sample_seq) begin
        wait_for_dut_sample_watermark(redirect_lsq_sample_seq,
                                      {scenario_name, "-cancel-watermark"});
        monitor_adapter.drain_lsq_timing_sidebands();
        monitor_adapter.service_lsq_timing_reconcile();
        if (data.latest_drained_cancel_sample_seq < redirect_lsq_sample_seq) begin
            @(memblock_sync_pkg::dut_sample_seq);
        end
    end
    if (!data.cancel_redirect_scan_ready(redirect)) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("%s redirect scan was not ready at R+1", scenario_name))
    end
    if (!data.apply_redirect_flush(redirect)) begin
        `uvm_fatal(get_type_name(), "directed redirect flush preparation failed")
        return;
    end
    if (!data.redirect_deleted_owner_window_pending()) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("%s did not create redirect-deleted owner window",
                             scenario_name))
    end
endtask:prepare_redirect_deleted_owner_window

task soft_test_memblock_pending_mmio_directed_sequence::apply_load_mmio_raw(
    input bit [MEMBLOCK_ROB_VALUE_W-1:0] rob_value,
    input longint unsigned sample_seq,
    input string scenario_name,
    input bit expect_fatal = 1'b0,
    input string expected_fatal_pattern = ""
);
    memblock_sync_pkg::dispatch_raw_ctrl_t raw;
    memblock_pending_mmio_expected_fatal_catcher catcher;

    wait_for_dut_sample_watermark(sample_seq, scenario_name);
    raw = memblock_sync_pkg::make_empty_raw_ctrl();
    raw.valid = 1'b1;
    raw.load_mmio_valid[0] = 1'b1;
    raw.load_mmio_rob_value[0] = rob_value;
    raw.mmio_flush_epoch = memblock_sync_pkg::dispatch_flush_epoch;
    raw.mmio_sample_seq = sample_seq;
    raw.cycle = $time;

    if (!expect_fatal) begin
        monitor_adapter.apply_raw_ctrl_mmio_tags(raw);
        return;
    end
    catcher = new({scenario_name, "_catcher"}, expected_fatal_pattern);
    uvm_report_cb::add(null, catcher);
    monitor_adapter.apply_raw_ctrl_mmio_tags(raw);
    uvm_report_cb::delete(null, catcher);
    if (catcher.caught_count != 1) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("%s expected one MMIO_RESOLVE fatal, got %0d",
                             scenario_name, catcher.caught_count))
    end
endtask:apply_load_mmio_raw

task soft_test_memblock_pending_mmio_directed_sequence::apply_store_mmio_raw(
    input bit [MEMBLOCK_ROB_VALUE_W-1:0] rob_value,
    input longint unsigned sample_seq,
    input string scenario_name,
    input bit expect_fatal = 1'b0,
    input string expected_fatal_pattern = ""
);
    memblock_sync_pkg::dispatch_raw_ctrl_t raw;
    memblock_pending_mmio_expected_fatal_catcher catcher;

    wait_for_dut_sample_watermark(sample_seq, scenario_name);
    raw = memblock_sync_pkg::make_empty_raw_ctrl();
    raw.valid = 1'b1;
    raw.store_mmio_valid = 1'b1;
    raw.store_mmio_rob_value = rob_value;
    raw.mmio_flush_epoch = memblock_sync_pkg::dispatch_flush_epoch;
    raw.mmio_sample_seq = sample_seq;
    raw.cycle = $time;

    if (!expect_fatal) begin
        monitor_adapter.apply_raw_ctrl_mmio_tags(raw);
        return;
    end
    catcher = new({scenario_name, "_catcher"}, expected_fatal_pattern);
    uvm_report_cb::add(null, catcher);
    monitor_adapter.apply_raw_ctrl_mmio_tags(raw);
    uvm_report_cb::delete(null, catcher);
    if (catcher.caught_count != 1) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("%s expected one MMIO_RESOLVE fatal, got %0d",
                             scenario_name, catcher.caught_count))
    end
endtask:apply_store_mmio_raw

task soft_test_memblock_pending_mmio_directed_sequence::check_load_head_sideband(
    input memblock_uid_t expected_uid,
    input string scenario_name
);
    lsqcommit_agent_agent_xaction tr;
    memblock_uid_t commit_uids[$];
    bit has_commit;
    bit has_fault_head;
    memblock_uid_t fault_uid;
    memblock_rob_key_t expected_key;

    expected_key = data.get_status(expected_uid).get_rob_key();
    commit_handler.build_lsqcommit_xaction(tr, commit_uids, has_commit,
                                           has_fault_head, fault_uid);
    if (has_fault_head || !tr.io_ooo_to_mem_lsqio_pendingMMIOld ||
        tr.io_ooo_to_mem_lsqio_pendingst ||
        tr.io_ooo_to_mem_lsqio_pendingPtr_flag != expected_key.flag ||
        tr.io_ooo_to_mem_lsqio_pendingPtr_value != expected_key.value) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("%s sideband mismatch uid=%0d pendingPtr=%0d/%0d expected=%0d/%0d pendingMMIOld=%0d pendingst=%0d fault=%0d",
                             scenario_name, expected_uid,
                             tr.io_ooo_to_mem_lsqio_pendingPtr_flag,
                             tr.io_ooo_to_mem_lsqio_pendingPtr_value,
                             expected_key.flag, expected_key.value,
                             tr.io_ooo_to_mem_lsqio_pendingMMIOld,
                             tr.io_ooo_to_mem_lsqio_pendingst,
                             has_fault_head))
    end
endtask:check_load_head_sideband

task soft_test_memblock_pending_mmio_directed_sequence::run_inactive_head_pointer_scenario();
    lsqcommit_agent_agent_xaction tr;
    memblock_uid_t commit_uids[$];
    memblock_rob_key_t expected_key;
    bit has_commit;
    bit has_fault_head;
    memblock_uid_t fault_uid;

    reset_directed_owner_state();
    build_load_table(2);
    expected_key = data.get_status(0).get_rob_key();
    commit_handler.build_lsqcommit_xaction(tr, commit_uids, has_commit,
                                           has_fault_head, fault_uid);
    if (has_commit || has_fault_head || commit_uids.size() != 0 ||
        tr.io_ooo_to_mem_lsqio_pendingPtr_flag != expected_key.flag ||
        tr.io_ooo_to_mem_lsqio_pendingPtr_value != expected_key.value ||
        tr.io_ooo_to_mem_lsqio_pendingst ||
        tr.io_ooo_to_mem_lsqio_pendingMMIOld ||
        tr.io_ooo_to_mem_lsqio_scommit != '0) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("inactive modeled head mismatch pendingPtr=%0d/%0d expected=%0d/%0d pendingst/mmio/scommit=%0d/%0d/%0d",
                             tr.io_ooo_to_mem_lsqio_pendingPtr_flag,
                             tr.io_ooo_to_mem_lsqio_pendingPtr_value,
                             expected_key.flag,
                             expected_key.value,
                             tr.io_ooo_to_mem_lsqio_pendingst,
                             tr.io_ooo_to_mem_lsqio_pendingMMIOld,
                             tr.io_ooo_to_mem_lsqio_scommit))
    end
endtask:run_inactive_head_pointer_scenario

task soft_test_memblock_pending_mmio_directed_sequence::run_directed_tag_scenario();
    memblock_issue_q_item_t fired_items[$];

    reset_directed_owner_state();
    build_load_store_table();
    admit_lsq_and_route_issue();
    fire_all_issue_items(fired_items);
    data.set_uid_mmio_tag(0, MEMBLOCK_MMIO_KIND_LOAD,
                          MEMBLOCK_MMIO_TAG_DIRECTED);
    data.set_uid_mmio_tag(1, MEMBLOCK_MMIO_KIND_STORE,
                          MEMBLOCK_MMIO_TAG_DIRECTED);
    if (!data.uid_is_mmio_load(0) || data.uid_is_mmio_store(0) ||
        !data.uid_is_mmio_store(1) || data.uid_is_mmio_load(1)) begin
        `uvm_fatal(get_type_name(), "directed canonical load/store MMIO queries disagree")
    end
    check_load_head_sideband(0, "directed-tag");
endtask:run_directed_tag_scenario

task soft_test_memblock_pending_mmio_directed_sequence::run_monitor_raw_scenario();
    memblock_issue_q_item_t fired_items[$];
    memblock_sync_pkg::dispatch_raw_ctrl_t raw;

    reset_directed_owner_state();
    build_load_table(2);
    admit_lsq_and_route_issue();
    fire_all_issue_items(fired_items);

    raw = memblock_sync_pkg::make_empty_raw_ctrl();
    raw.valid = 1'b1;
    raw.load_mmio_valid[0] = 1'b1;
    raw.load_mmio_rob_value[0] = data.get_status(0).robIdx_value;
    raw.mmio_flush_epoch = memblock_sync_pkg::dispatch_flush_epoch;
    wait_for_dut_sample_watermark(1, "monitor-raw");
    raw.mmio_sample_seq = memblock_sync_pkg::peek_current_dut_global_sample();
    raw.cycle = $time;
    monitor_adapter.apply_raw_ctrl_mmio_tags(raw);
    if (!data.uid_is_mmio_load(0) ||
        data.get_status(0).mmio_tag_source != MEMBLOCK_MMIO_TAG_MONITOR) begin
        `uvm_fatal(get_type_name(), "monitor-like raw did not produce canonical load MMIO tag")
    end
    check_load_head_sideband(0, "monitor-raw");
endtask:run_monitor_raw_scenario

// 中文注释：non-zero CBO 经过 StoreQueue CMO/MMIO 状态机会产生 level storeMmio。
// 首拍完成 owner 校验；owner 正式 retire 后的连续高电平仍被消费。拉低结束
// context 后，同 ROB value 的 load 新 owner 必须重新走 resolver 并触发不兼容 fatal。
task soft_test_memblock_pending_mmio_directed_sequence::run_cbo_store_mmio_consume_scenario();
    memblock_issue_q_item_t fired_items[$];
    memblock_sync_pkg::dispatch_raw_ctrl_t raw;
    status_transaction status;
    bit [MEMBLOCK_ROB_VALUE_W-1:0] rob_value;
    longint unsigned sample_seq;

    reset_directed_owner_state();
    build_cbo_table();
    admit_lsq_and_route_issue();
    fire_all_issue_items(fired_items);
    sample_seq = memblock_sync_pkg::peek_current_dut_global_sample();
    if (sample_seq == 0) begin
        wait_for_dut_sample_watermark(1, "cbo-store-mmio-consume");
        sample_seq = memblock_sync_pkg::peek_current_dut_global_sample();
    end
    rob_value = data.get_status(0).robIdx_value;
    apply_store_mmio_raw(rob_value,
                         sample_seq,
                         "cbo-store-mmio-consume");
    status = data.get_status(0);
    if (status.mmio_tag_valid || status.is_mmio_load || status.is_mmio_store ||
        status.mmio_tag_source != MEMBLOCK_MMIO_TAG_NONE) begin
        `uvm_fatal(get_type_name(),
                   "CBO storeMmio sideband incorrectly created canonical MMIO tag")
    end

    data.set_status_field(0, MEMBLOCK_STATUS_STA_WRITEBACK, 1'b1);
    data.set_status_field(0, MEMBLOCK_STATUS_STD_WRITEBACK, 1'b1);
    data.set_status_field(0, MEMBLOCK_STATUS_STA_PASS, 1'b1);
    data.set_status_field(0, MEMBLOCK_STATUS_STD_PASS, 1'b1);
    data.set_status_field(0, MEMBLOCK_STATUS_WRITEBACK, 1'b1);
    data.set_status_field(0, MEMBLOCK_STATUS_PASS, 1'b1);
    data.set_status_field(0, MEMBLOCK_STATUS_ROB_COMMIT, 1'b1);
    data.release_uid_sq_mapping(0);
    data.try_retire_committed_uid(0);
    if (data.get_status(0).active || !data.get_status(0).terminal_done ||
        data.uid_by_active_rob.num() != 0) begin
        `uvm_fatal(get_type_name(),
                   "CBO owner did not formally retire before held-level sample")
    end

    apply_store_mmio_raw(rob_value,
                         sample_seq + 1,
                         "cbo-store-mmio-held-after-retire");
    status = data.get_status(0);
    if (status.mmio_tag_valid || status.is_mmio_load || status.is_mmio_store ||
        status.mmio_tag_source != MEMBLOCK_MMIO_TAG_NONE) begin
        `uvm_fatal(get_type_name(),
                   "held CBO storeMmio after retire created canonical MMIO tag")
    end

    wait_for_dut_sample_watermark(sample_seq + 2, "cbo-store-mmio-deassert");
    raw = memblock_sync_pkg::make_empty_raw_ctrl();
    raw.valid = 1'b1;
    raw.mmio_flush_epoch = memblock_sync_pkg::dispatch_flush_epoch;
    raw.mmio_sample_seq = sample_seq + 2;
    raw.cycle = $time;
    monitor_adapter.apply_raw_ctrl_mmio_tags(raw);

    lsq_ctrl.reset();
    commit_handler.reset_lsqcommit_runtime_state();
    build_load_table(1);
    admit_lsq_and_route_issue();
    fire_all_issue_items(fired_items);
    if (data.get_status(0).robIdx_value != rob_value) begin
        `uvm_fatal(get_type_name(),
                   "deassert test failed to reuse the original ROB value")
    end
    apply_store_mmio_raw(rob_value,
                         sample_seq + 3,
                         "cbo-store-mmio-deassert-new-load",
                         1'b1,
                         "*STORE raw ROB=*maps to incompatible uid=*");
    if (data.get_status(0).mmio_tag_valid) begin
        `uvm_fatal(get_type_name(),
                   "deasserted CBO context hid incompatible load or wrote MMIO tag")
    end
endtask:run_cbo_store_mmio_consume_scenario

// 抽象职责：构造 fault CBO 双 real-WB 并显式完成 pending fault 屏障，随后验证
// terminal owner 的迟到 STA 消费、多 context 共存和完整 ROB key 复用优先级。
task soft_test_memblock_pending_mmio_directed_sequence::run_cbo_fault_late_sta_scenario();
    memblock_sync_pkg::dispatch_raw_int_wb_t raw;
    memblock_wb_event_t wb_event;
    status_transaction status;
    memblock_rob_key_t old_rob_key;
    memblock_uid_t reuse_uid;
    int unsigned exception_q_size;
    longint unsigned terminal_event_cycle;
    bit redirect_valid;
    bit converted;

    reset_directed_owner_state();
    build_cbo_table();
    activate_directed_store_issue(0, 1);
    status = data.get_status(0);
    old_rob_key = status.get_rob_key();
    raw = make_sta0_raw(0, 24'h000080);
    converted = monitor_adapter.convert_raw_int_wb(raw, wb_event);
    if (!converted || monitor_adapter.cbo_fault_late_sta_context_count() != 1 ||
        wb_event.uid != 0 || wb_event.dynamic_epoch != status.dynamic_epoch) begin
        `uvm_fatal(get_type_name(),
                   "CBO fault STA0 did not establish the adapter late context")
    end
    if (!writeback_handler.handle_real_writeback_event(wb_event) ||
        !data.mark_target_normal_pass(0, MEMBLOCK_ISSUE_TARGET_STD,
                                      status.std_issue_epoch,
                                      status.replay_seq, $time) ||
        !data.finalize_pending_store_fault(0) ||
        !status.fault || !status.sta_fault || !status.sta_writeback ||
        !status.std_writeback) begin
        `uvm_fatal(get_type_name(),
                   "CBO fault owner did not complete the dual real-WB barrier")
    end
    data.release_uid_sq_mapping(0);
    data.set_status_field(0, MEMBLOCK_STATUS_ROB_COMMIT, 1'b1);
    data.consume_fault_retire(0);
    if (status.active || !status.terminal_done ||
        data.lookup_active_uid_by_rob(old_rob_key, reuse_uid)) begin
        `uvm_fatal(get_type_name(),
                   "CBO fault owner did not formally retire before late STA0")
    end

    exception_q_size = data.exception_event_q.size();
    terminal_event_cycle = status.last_event_cycle;
    redirect_valid = data.active_redirect.valid;
    repeat (8) begin
        memblock_sync_pkg::tick_dispatch_service_cycle();
    end
    raw = make_sta0_raw(0, 24'b0);
    raw.cycle = $time + 1;
    converted = monitor_adapter.convert_raw_int_wb(raw, wb_event);
    if (converted || monitor_adapter.cbo_fault_late_sta_context_count() != 0 ||
        data.exception_event_q.size() != exception_q_size ||
        data.active_redirect.valid != redirect_valid ||
        status.last_event_cycle != terminal_event_cycle || status.active ||
        !status.terminal_done || !status.fault) begin
        `uvm_fatal(get_type_name(),
                   "late normal CBO STA0 was not consumed without WB/redirect mutation")
    end

    reset_directed_owner_state();
    build_cbo_rob_reuse_table();
    activate_directed_store_issue(0, 3);
    status = data.get_status(0);
    old_rob_key = status.get_rob_key();
    raw = make_sta0_raw(0, 24'h000080);
    if (!monitor_adapter.convert_raw_int_wb(raw, wb_event) ||
        !writeback_handler.handle_real_writeback_event(wb_event) ||
        !data.mark_target_normal_pass(0, MEMBLOCK_ISSUE_TARGET_STD,
                                      status.std_issue_epoch,
                                      status.replay_seq, $time) ||
        !data.finalize_pending_store_fault(0)) begin
        `uvm_fatal(get_type_name(), "failed to prepare CBO ROB-reuse tombstone")
    end
    data.release_uid_sq_mapping(0);
    data.set_status_field(0, MEMBLOCK_STATUS_ROB_COMMIT, 1'b1);
    data.consume_fault_retire(0);
    for (memblock_uid_t uid = 1; uid < 2 * MEMBLOCK_ROB_SIZE; uid++) begin
        data.set_status_field(uid, MEMBLOCK_STATUS_TERMINAL_DONE, 1'b1);
    end
    reuse_uid = 2 * MEMBLOCK_ROB_SIZE;
    data.publish_rob_commit_frontier(reuse_uid, "cbo-fault-late-sta-reuse");
    if (data.get_main_transaction(reuse_uid).get_rob_key() != old_rob_key) begin
        `uvm_fatal(get_type_name(), "directed table did not reuse the full ROB key")
    end
    activate_directed_store_issue(reuse_uid, 9);
    raw = make_sta0_raw(reuse_uid, 24'b0);
    converted = monitor_adapter.convert_raw_int_wb(raw, wb_event);
    if (!converted || wb_event.uid != reuse_uid ||
        wb_event.dynamic_epoch != 9 ||
        monitor_adapter.cbo_fault_late_sta_context_count() != 0) begin
        `uvm_fatal(get_type_name(),
                   "new live ROB owner was swallowed by old CBO late STA context")
    end

    reset_directed_owner_state();
    build_two_cbo_fault_table();
    activate_directed_store_issue(0, 11);
    activate_directed_store_issue(1, 12);
    raw = make_sta0_raw(0, 24'h000080);
    if (!monitor_adapter.convert_raw_int_wb(raw, wb_event)) begin
        `uvm_fatal(get_type_name(), "first CBO fault context capture failed")
    end
    raw = make_sta0_raw(1, 24'h000080);
    if (!monitor_adapter.convert_raw_int_wb(raw, wb_event) ||
        monitor_adapter.cbo_fault_late_sta_context_count() != 2) begin
        `uvm_fatal(get_type_name(),
                   "different-key CBO fault contexts did not coexist independently")
    end
endtask:run_cbo_fault_late_sta_scenario

// 抽象职责：先显式完成 fault CBO 双 real-WB 屏障和 terminal retire，确认 fault
// event 已消费且未来可用 redirect intent 保留，再按 record ID 验证 observed
// redirect 覆盖、owner window 收敛及已完成 cancel record 清理。
task soft_test_memblock_pending_mmio_directed_sequence::
    run_cbo_fault_observed_redirect_coverage_scenario();
    memblock_issue_q_item_t fired_items[$];
    memblock_uid_t victim_uids[$];
    memblock_redirect_payload_t redirect;
    memblock_sync_pkg::dispatch_raw_int_wb_t raw;
    memblock_sync_pkg::dispatch_raw_cancel_snapshot_t snapshot;
    memblock_wb_event_t wb_event;
    memblock_wb_event_t pending_redirect_intent;
    main_control_transaction main_tr;
    memblock_op_behavior_t behavior;
    status_transaction fault_status;
    status_transaction reissue_status;
    memblock_rob_map_key_t fault_rob_map_key;
    memblock_rob_key_t saved_reissue_rob_key;
    memblock_sq_key_t sq_deq_head;
    memblock_lsqenq_dispatch_base_sequence enq;
    longint unsigned anchor_sample;
    int record_idx;
    int unsigned cancel_record_id;
    int unsigned reissue_old_epoch;
    bit saved_real_smoke_active;

    reset_directed_owner_state();
    clear_manual_main_table();
    main_tr = make_directed_transaction(
        "cbo_fault_observed_redirect_owner", MEMBLOCK_OP_CLASS_STORE,
        0, 64'h0000_0000_8490_1000);
    main_tr.op_class = MEMBLOCK_OP_CLASS_CBO;
    apply_op_class_template(main_tr, MEMBLOCK_LSUOP_CBO_CLEAN);
    main_tr.update_vaddr();
    set_manual_main_transaction(0, main_tr);
    set_manual_main_transaction(
        1, make_directed_transaction(
               "cbo_fault_observed_redirect_reissue",
               MEMBLOCK_OP_CLASS_INT_LOAD, 1,
               64'h0000_0000_8490_2000));
    import_manual_main_table();
    admit_lsq_and_route_issue();
    fire_all_issue_items(fired_items);

    fault_status = data.get_status(0);
    reissue_status = data.get_status(1);
    reissue_old_epoch = reissue_status.dynamic_epoch;
    saved_real_smoke_active = memblock_sync_pkg::dispatch_real_smoke_active;
    memblock_sync_pkg::dispatch_real_smoke_active = 1'b1;
    raw = make_sta0_raw(0, 24'h000080);
    if (!monitor_adapter.convert_raw_int_wb(raw, wb_event) ||
        !writeback_handler.handle_real_writeback_event(wb_event) ||
        !data.mark_target_normal_pass(0, MEMBLOCK_ISSUE_TARGET_STD,
                                      fault_status.std_issue_epoch,
                                      fault_status.replay_seq, $time) ||
        !data.finalize_pending_store_fault(0)) begin
        `uvm_fatal(get_type_name(),
                   "failed to establish committed fault CBO before observed redirect")
    end
    sq_deq_head = lsq_ctrl.sq_deq_ptr;
    commit_handler.apply_dut_sq_deq(1, sq_deq_head, 1'b0);
    if (!fault_status.lsq_deq || fault_status.active_sq_mapped ||
        !commit_handler.mark_fault_rob_commit_uid(0) ||
        !fault_status.terminal_done || fault_status.active ||
        data.fault_redirect_resource.valid) begin
        `uvm_fatal(get_type_name(),
                   "fault CBO did not reach terminal post-SQ-deq state before redirect")
    end
    exception_handler.process_pending_events();
    if (data.exception_event_q.size() != 1 ||
        !exception_handler.queue_has_redirect()) begin
        `uvm_fatal(get_type_name(),
                   "fault event was not consumed while preserving one future redirect intent")
    end
    pending_redirect_intent = data.exception_event_q[0];
    if (!data.feedback_event_is_redirect(pending_redirect_intent) ||
        data.feedback_event_has_fault(pending_redirect_intent) ||
        pending_redirect_intent.source != MEMBLOCK_WB_EVENT_SOURCE_REDIRECT ||
        !pending_redirect_intent.has_uid || pending_redirect_intent.uid != 0 ||
        !pending_redirect_intent.has_dynamic_epoch ||
        pending_redirect_intent.dynamic_epoch != fault_status.dynamic_epoch ||
        !pending_redirect_intent.has_rob ||
        pending_redirect_intent.rob_key != fault_status.get_rob_key() ||
        pending_redirect_intent.redirect.rob_key != fault_status.get_rob_key() ||
        !pending_redirect_intent.redirect.flush_itself ||
        !pending_redirect_intent.redirect.level ||
        !pending_redirect_intent.has_control_seq ||
        pending_redirect_intent.control_reset_epoch !=
            memblock_sync_pkg::get_l2tlb_current_reset_epoch() ||
        pending_redirect_intent.control_eligible_seq <=
            memblock_sync_pkg::get_dispatch_service_cycle() ||
        pending_redirect_intent.redirect_intent_id !=
            commit_handler.fault_head_redirect_intent_id) begin
        `uvm_fatal(get_type_name(),
                   "preserved CBO redirect intent identity or future eligibility mismatch")
    end
    if (commit_handler.request_fault_head_redirect() ||
        !commit_handler.fault_head_redirect_intent_pending ||
        commit_handler.fault_head_redirect_intent_id == 0) begin
        `uvm_fatal(get_type_name(),
                   "terminal fault CBO redirect intent was not queued")
    end

    victim_uids.push_back(1);
    redirect = '{default:'0};
    redirect.valid = 1'b1;
    redirect.flush_itself = 1'b1;
    redirect.level = 1'b1;
    redirect.rob_key = fault_status.get_rob_key();
    prepare_redirect_deleted_owner_window(
        victim_uids, redirect, "cbo-fault-observed-redirect", anchor_sample);
    if (!data.fault_cbo_applied_redirect_covers_owner(
            0, fault_status.dynamic_epoch, fault_status.get_rob_key()) ||
        reissue_status.dynamic_epoch != reissue_old_epoch + 1 ||
        reissue_status.active || !reissue_status.redirect_pending ||
        !reissue_status.flushed || reissue_status.terminal_done) begin
        `uvm_fatal(get_type_name(),
                   "observed redirect did not cover terminal fault identity and reset UID+1 for reissue")
    end

    // A reused complete ROB key with a live owner must block historical coverage.
    fault_rob_map_key = rob_order_util::rob_to_map_key(fault_status.get_rob_key());
    saved_reissue_rob_key = reissue_status.get_rob_key();
    reissue_status.robIdx_flag = fault_status.robIdx_flag;
    reissue_status.robIdx_value = fault_status.robIdx_value;
    reissue_status.active = 1'b1;
    data.uid_by_active_rob[fault_rob_map_key] = 1;
    if (data.fault_cbo_applied_redirect_covers_owner(
            0, fault_status.dynamic_epoch, fault_status.get_rob_key())) begin
        `uvm_fatal(get_type_name(),
                   "historical fault redirect coverage overrode a reused live ROB owner")
    end
    data.uid_by_active_rob.delete(fault_rob_map_key);
    reissue_status.active = 1'b0;
    reissue_status.robIdx_flag = saved_reissue_rob_key.flag;
    reissue_status.robIdx_value = saved_reissue_rob_key.value;

    void'(commit_handler.sync_modeled_head_after_fault_terminal());
    if (commit_handler.fault_head_redirect_intent_pending ||
        commit_handler.fault_head_waiting ||
        !commit_handler.latched_is_store_exception ||
        commit_handler.commit_cursor_uid != 1 ||
        data.active_redirect.valid || data.has_pending_redirect_drive() ||
        data.exception_event_q.size() != 0) begin
        `uvm_fatal(get_type_name(),
                   "applied redirect did not retire fault intent or preserve Store exception category")
    end

    record_idx = data.find_cancel_record_index_by_id(
        data.redirect_deleted_owner_record_id);
    if (record_idx < 0 ||
        data.cancel_record_q[record_idx].software_count_finalized ||
        data.cancel_record_q[record_idx].software_applied) begin
        `uvm_fatal(get_type_name(),
                   "fault redirect record was not held open by the owner window")
    end
    cancel_record_id = data.cancel_record_q[record_idx].cancel_record_id;
    wait_for_dut_sample_watermark(
        data.redirect_deleted_owner_expire_sample + 1,
        "cbo-fault-observed-redirect-expire");
    data.service_redirect_deleted_owner_window(
        memblock_sync_pkg::peek_current_dut_global_sample(), 1'b0);
    if (!data.cancel_record_q[record_idx].software_count_finalized ||
        data.cancel_record_q[record_idx].software_applied) begin
        `uvm_fatal(get_type_name(),
                   "owner window did not finalize its real cancel count at expiry")
    end

    snapshot = memblock_sync_pkg::make_empty_raw_cancel_snapshot();
    snapshot.valid = 1'b1;
    snapshot.complete = 1'b1;
    snapshot.lq_cancel_count =
        data.cancel_record_q[record_idx].software_cancel_lq_count;
    snapshot.sq_cancel_count =
        data.cancel_record_q[record_idx].software_cancel_sq_count;
    snapshot.control_reset_epoch =
        memblock_sync_pkg::get_l2tlb_current_reset_epoch();
    snapshot.sample_seq =
        data.cancel_record_q[record_idx].compare_snapshot_sample_seq;
    snapshot.cycle = $time;
    data.add_cancel_snapshot(snapshot);
    data.mark_cancel_shadow_restore_consumed(
        data.cancel_record_q[record_idx].cancel_record_id,
        data.cancel_record_q[record_idx].redirect_epoch,
        data.cancel_record_q[record_idx].dut_cancel_update_sample_seq + 1);
    data.service_cancel_reconcile();
    if (!data.cancel_record_q[record_idx].observed_valid ||
        data.fault_redirect_resource.valid) begin
        `uvm_fatal(get_type_name(),
                   "real cancel snapshot did not reconcile terminal CBO redirect")
    end

    enq = memblock_lsqenq_dispatch_base_sequence::type_id::create(
        "cbo_fault_observed_redirect_enq");
    enq.apply_pending_lsq_cancels();
    data.service_redirect_deleted_owner_window(
        memblock_sync_pkg::peek_current_dut_global_sample(), 1'b0);
    if (data.redirect_deleted_owner_window_pending() ||
        data.redirect_deleted_owner_record_id != 0 ||
        data.find_cancel_record_index_by_id(cancel_record_id) >= 0 ||
        data.has_pending_lsq_cancel_apply()) begin
        `uvm_fatal(get_type_name(),
                   "applied cancel did not close the owner window and clean its record")
    end

    if (!fault_status.terminal_done || fault_status.active ||
        !fault_status.lsq_deq ||
        data.fault_redirect_resource.valid) begin
        `uvm_fatal(get_type_name(),
                   "covered terminal fault CBO identity changed during window convergence")
    end
    data.service_cancel_reconcile();

    main_tr = data.get_main_transaction(1);
    behavior = derive_op_behavior(main_tr);
    lsq_ctrl.commit_allocate(1, behavior, main_tr);
    prepare_issue_route_for_uid(1);
    route_all_issue_queues();
    if (!reissue_status.active ||
        reissue_status.dynamic_epoch != reissue_old_epoch + 1 ||
        reissue_status.redirect_pending || reissue_status.flushed ||
        reissue_status.terminal_done ||
        data.dispatch_progress.rob_commit_frontier_uid != 1) begin
        `uvm_fatal(get_type_name(),
                   "UID+1 did not reissue after covered fault redirect convergence")
    end
    memblock_sync_pkg::dispatch_real_smoke_active = saved_real_smoke_active;
endtask:run_cbo_fault_observed_redirect_coverage_scenario

// 中文注释：CBO redirect 后的年轻 STORE 可先观察到真实 sqDeq，再收到同一
// active ROB 动态实例的 STA/STD real-WB。正例验证历史 SQ key attach 和公共
// event resolver；负例证明未观察到 deq 时不能绕过 active SQ owner map。
task soft_test_memblock_pending_mmio_directed_sequence::
    run_store_post_sqdeq_wb_attach_scenario();
    memblock_pending_mmio_int_wb_expected_fatal_catcher catcher;
    memblock_sync_pkg::dispatch_raw_int_wb_t raw;
    memblock_wb_event_t wb_event;
    memblock_wb_event_t normalized_event;
    status_transaction status;
    memblock_sq_key_t historical_sq_key;
    bit attached;

    reset_directed_owner_state();
    build_store_table();
    activate_directed_store_issue(0, 21);
    status = data.get_status(0);
    historical_sq_key.flag = status.sqIdx_flag;
    historical_sq_key.value = status.sqIdx_value;
    data.release_uid_sq_mapping(0);
    if (!status.active || status.active_sq_mapped || !status.lsq_deq) begin
        `uvm_fatal(get_type_name(),
                   "post-sqDeq STORE did not retain an active ROB with historical SQ identity")
    end

    raw = make_sta0_raw(0, 24'b0);
    if (!monitor_adapter.convert_raw_int_wb(raw, wb_event) ||
        wb_event.target != MEMBLOCK_ISSUE_TARGET_STA ||
        !wb_event.has_sq || wb_event.sq_key != historical_sq_key ||
        wb_event.issue_epoch != status.sta_issue_epoch ||
        wb_event.dynamic_epoch != status.dynamic_epoch ||
        !data.normalize_feedback_event(wb_event, normalized_event) ||
        normalized_event.uid != 0 || normalized_event.sq_key != historical_sq_key) begin
        `uvm_fatal(get_type_name(),
                   "post-sqDeq STA real-WB did not attach through historical SQ identity")
    end

    raw = memblock_sync_pkg::make_empty_raw_int_wb();
    raw.valid = 1'b1;
    raw.source_kind = memblock_sync_pkg::MEMBLOCK_INT_WB_SOURCE_STD;
    raw.port_id = 0;
    raw.sample_flush_epoch = memblock_sync_pkg::dispatch_flush_epoch;
    raw.key_needs_state_lookup = 1'b1;
    raw.rob_value_only_without_flag = 1'b1;
    raw.rob_value = status.robIdx_value;
    raw.trigger = 4'hf;
    raw.cycle = $time + 1;
    if (!monitor_adapter.convert_raw_int_wb(raw, wb_event) ||
        wb_event.target != MEMBLOCK_ISSUE_TARGET_STD ||
        !wb_event.has_sq || wb_event.sq_key != historical_sq_key ||
        wb_event.issue_epoch != status.std_issue_epoch ||
        wb_event.dynamic_epoch != status.dynamic_epoch ||
        !data.normalize_feedback_event(wb_event, normalized_event) ||
        normalized_event.uid != 0 || normalized_event.sq_key != historical_sq_key) begin
        `uvm_fatal(get_type_name(),
                   "post-sqDeq STD real-WB did not attach through historical SQ identity")
    end

    reset_directed_owner_state();
    build_store_table();
    activate_directed_store_issue(0, 22);
    status = data.get_status(0);
    data.release_uid_sq_mapping(0);
    data.set_status_field(0, MEMBLOCK_STATUS_LSQ_DEQ, 1'b0);
    wb_event = data.make_empty_wb_event();
    wb_event.valid = 1'b1;
    wb_event.source = MEMBLOCK_WB_EVENT_SOURCE_STORE_WB;
    wb_event.target = MEMBLOCK_ISSUE_TARGET_STA;
    wb_event.port_id = 0;
    catcher = new("store_without_sqdeq_catcher");
    uvm_report_cb::add(null, catcher);
    attached = monitor_adapter.fill_current_issue_snapshot(
        wb_event,
        0,
        status.get_rob_key(),
        1'b1,
        memblock_sync_pkg::dispatch_flush_epoch,
        1'b1
    );
    uvm_report_cb::delete(null, catcher);
    if (catcher.caught_count != 1 || attached) begin
        `uvm_fatal(get_type_name(),
                   "STORE without sqDeq did not retain strict active SQ mapping rejection")
    end
endtask:run_store_post_sqdeq_wb_attach_scenario

// 抽象职责：验证 redirect 删除旧 SQ owner 后，SBuffer Uncache 尾响应及其
// StoreQueue completion 吸收保护期会延长同一个 owner window。场景只调用生产
// 发布/查询和正式 cancel 应用入口；保护期用局部逻辑 sample 验证，不等待真实
// monitor 时钟，也不直接改 mask、record、snapshot 或 admission gate。
task soft_test_memblock_pending_mmio_directed_sequence::
    run_uncache_redirect_window_guard_scenario();
    memblock_uid_t victim_uids[$];
    memblock_redirect_payload_t redirect;
    memblock_lsqenq_dispatch_base_sequence enq;
    main_control_transaction cbo_tr;
    main_control_transaction main_tr;
    memblock_op_behavior_t behavior;
    bit [15:0] outstanding_mask;
    longint unsigned last_a_sample;
    longint unsigned last_d_sample;
    longint unsigned last_drain_sample;
    longint unsigned anchor_sample;
    longint unsigned a_sample;
    longint unsigned d_sample;
    // 中文注释：仅作为本软件场景的生命周期函数输入，不推进 DUT 全局采样计数。
    longint unsigned logical_sample;
    int unsigned post_drain_hold_samples;
    int record_idx;

    reset_directed_owner_state();
    clear_manual_main_table();
    cbo_tr = make_directed_transaction(
        "uncache_window_guard_cbo", MEMBLOCK_OP_CLASS_STORE,
        0, 64'h0000_0000_8498_1000);
    cbo_tr.op_class = MEMBLOCK_OP_CLASS_CBO;
    apply_op_class_template(cbo_tr, MEMBLOCK_LSUOP_CBO_CLEAN);
    cbo_tr.update_vaddr();
    set_manual_main_transaction(0, cbo_tr);
    set_manual_main_transaction(
        1, make_directed_transaction(
               "uncache_window_guard_younger_store",
               MEMBLOCK_OP_CLASS_STORE, 1,
               64'h0000_0000_8498_2000));
    import_manual_main_table();
    for (memblock_uid_t uid = 0; uid < data.main_trans_num; uid++) begin
        main_tr = data.get_main_transaction(uid);
        behavior = derive_op_behavior(main_tr);
        lsq_ctrl.commit_allocate(uid, behavior, main_tr);
    end
    data.set_status_field(0, MEMBLOCK_STATUS_STA_WRITEBACK, 1'b1);
    data.set_status_field(0, MEMBLOCK_STATUS_STA_PASS, 1'b1);
    wait_for_dut_sample_watermark(1, "uncache-window-a-accept");
    a_sample = memblock_sync_pkg::peek_current_dut_global_sample();
    memblock_sync_pkg::publish_sbuffer_uncache_a_accept(4'h3, a_sample);
    memblock_sync_pkg::get_sbuffer_uncache_lifecycle(
        outstanding_mask, last_a_sample, last_d_sample, last_drain_sample);
    if (outstanding_mask != 16'h0008 || last_a_sample != a_sample ||
        last_d_sample != 0 || last_drain_sample != 0) begin
        `uvm_fatal(get_type_name(),
                   "Uncache A accept was not published with exact lifecycle provenance")
    end
    victim_uids.push_back(1);
    redirect = '{default:'0};
    redirect.valid = 1'b1;
    redirect.flush_itself = 1'b0;
    redirect.level = 1'b0;
    redirect.rob_key = data.get_status(0).get_rob_key();
    prepare_redirect_deleted_owner_window(
        victim_uids, redirect, "uncache-window-guard", anchor_sample);
    record_idx = data.find_cancel_record_index_by_id(
        data.redirect_deleted_owner_record_id);
    enq = memblock_lsqenq_dispatch_base_sequence::type_id::create(
        "uncache_window_guard_enq");
    if (record_idx < 0 ||
        data.cancel_record_q[record_idx].software_count_finalized ||
        !enq.lsq_allocating_admission_blocked()) begin
        `uvm_fatal(get_type_name(),
                   "redirect owner window did not freeze LSQ allocating admission")
    end
    post_drain_hold_samples =
        data.redirect_deleted_owner_expire_sample -
        data.cancel_record_q[record_idx].redirect_sample_seq;
    if (post_drain_hold_samples == 0) begin
        `uvm_fatal(get_type_name(),
                   "redirect owner window exposed a zero post-drain hold")
    end

    // 原始 expiry sample 本身不能 finalize，给同 sample responder activity 留出
    // 完整发布边界，避免 service 与 A/D producer 的调度顺序决定结果。
    data.service_redirect_deleted_owner_window(
        data.redirect_deleted_owner_expire_sample, 1'b0);
    if (data.cancel_record_q[record_idx].software_count_finalized) begin
        `uvm_fatal(get_type_name(),
                   "redirect owner window finalized on its expiry boundary")
    end

    // 跨越基础 hold sample 后 outstanding 仍无超时；窗口和 admission 必须继续冻结。
    logical_sample = data.redirect_deleted_owner_expire_sample + 8;
    data.service_redirect_deleted_owner_window(logical_sample, 1'b0);
    if (data.cancel_record_q[record_idx].software_count_finalized ||
        !data.redirect_deleted_owner_window_pending() ||
        !enq.lsq_allocating_admission_blocked()) begin
        `uvm_fatal(get_type_name(),
                   "Uncache outstanding did not retain redirect window/admission freeze")
    end

    d_sample = logical_sample;
    memblock_sync_pkg::publish_sbuffer_uncache_d_complete(4'h3, d_sample);
    memblock_sync_pkg::get_sbuffer_uncache_lifecycle(
        outstanding_mask, last_a_sample, last_d_sample, last_drain_sample);
    if (outstanding_mask != '0 || last_a_sample != a_sample ||
        last_d_sample != d_sample || last_drain_sample != d_sample) begin
        `uvm_fatal(get_type_name(),
                   "Uncache D drain was not published with exact lifecycle provenance")
    end
    data.service_redirect_deleted_owner_window(d_sample, 1'b0);
    if (data.cancel_record_q[record_idx].software_count_finalized ||
        !data.redirect_deleted_owner_window_pending() ||
        !enq.lsq_allocating_admission_blocked()) begin
        `uvm_fatal(get_type_name(),
                   "Uncache D drain sample prematurely released redirect window")
    end

    logical_sample = d_sample + post_drain_hold_samples;
    data.service_redirect_deleted_owner_window(logical_sample, 1'b0);
    if (data.cancel_record_q[record_idx].software_count_finalized ||
        !data.redirect_deleted_owner_window_pending() ||
        !enq.lsq_allocating_admission_blocked()) begin
        `uvm_fatal(get_type_name(),
                   "Uncache post-drain hold boundary prematurely released redirect window")
    end

    logical_sample = d_sample + post_drain_hold_samples + 1;
    data.service_redirect_deleted_owner_window(logical_sample, 1'b0);
    if (!data.cancel_record_q[record_idx].software_count_finalized ||
        !data.redirect_deleted_owner_window_pending()) begin
        `uvm_fatal(get_type_name(),
                   "post-drain sample did not finalize cancel count while retaining unapplied window")
    end
    enq.apply_pending_lsq_cancels();
    data.service_redirect_deleted_owner_window(logical_sample, 1'b0);
    if (data.redirect_deleted_owner_window_pending()) begin
        `uvm_fatal(get_type_name(),
                   "applied cancel did not release Uncache-protected owner window")
    end
endtask:run_uncache_redirect_window_guard_scenario

// 中文注释：只放宽合法 CBO owner；load/prefetch等其它 behavior 收到 storeMmio
// 仍必须由 resolver 拒绝，避免 value-only raw 被错误归属。
task soft_test_memblock_pending_mmio_directed_sequence::
    run_incompatible_store_mmio_fatal_scenario();
    memblock_issue_q_item_t fired_items[$];
    longint unsigned sample_seq;

    reset_directed_owner_state();
    build_load_table(1);
    admit_lsq_and_route_issue();
    fire_all_issue_items(fired_items);
    sample_seq = memblock_sync_pkg::peek_current_dut_global_sample();
    if (sample_seq == 0) begin
        wait_for_dut_sample_watermark(1, "incompatible-store-mmio");
        sample_seq = memblock_sync_pkg::peek_current_dut_global_sample();
    end
    apply_store_mmio_raw(data.get_status(0).robIdx_value,
                         sample_seq,
                         "incompatible-store-mmio",
                         1'b1,
                         "*STORE raw ROB=*maps to incompatible uid=*");
    if (data.get_status(0).mmio_tag_valid) begin
        `uvm_fatal(get_type_name(),
                   "incompatible storeMmio fatal path incorrectly wrote canonical tag")
    end
endtask:run_incompatible_store_mmio_fatal_scenario

function memblock_wb_event_t
soft_test_memblock_pending_mmio_directed_sequence::make_uncache_nack_event(
    input memblock_uid_t uid,
    input memblock_rollback_subtype_e subtype = MEMBLOCK_ROLLBACK_SUBTYPE_UNCACHE_NACK,
    input bit flush_itself = 1'b1,
    input bit has_dynamic_epoch = 1'b1
);
    memblock_wb_event_t wb_event;
    status_transaction status;

    wb_event = data.make_empty_wb_event();
    status = data.get_status(uid);
    wb_event.valid = 1'b1;
    wb_event.source = MEMBLOCK_WB_EVENT_SOURCE_MEMORY_VIOLATION;
    wb_event.uid = uid;
    wb_event.has_uid = 1'b1;
    wb_event.rob_key = status.get_rob_key();
    wb_event.has_rob = 1'b1;
    wb_event.redirect.valid = 1'b1;
    wb_event.redirect_valid = 1'b1;
    wb_event.redirect.rob_key = wb_event.rob_key;
    wb_event.redirect.flush_itself = flush_itself;
    wb_event.redirect.level = flush_itself;
    wb_event.rollback_diag_valid = 1'b1;
    wb_event.rollback_diag_complete = 1'b1;
    wb_event.rollback_selected_input = 3;
    wb_event.rollback_subtype = subtype;
    wb_event.has_dynamic_epoch = has_dynamic_epoch;
    wb_event.dynamic_epoch = status.dynamic_epoch;
    return wb_event;
endfunction:make_uncache_nack_event

// 抽象职责：隔离验证更老NACK在年轻active恢复期间排队后，最终legacy接受仍能提权。
// 人工active只模拟前一恢复的仲裁占用；清除该fixture表示此前恢复已完成，
// 不替代真实redirect的scan/cancel时序验证，也不直接调用提权helper。
task soft_test_memblock_pending_mmio_directed_sequence::run_queued_uncache_retry_acceptance_scenario();
    memblock_wb_event_t events[$];
    memblock_wb_event_t older_nack;
    memblock_redirect_payload_t younger_redirect;
    status_transaction older_status;
    bit saved_backend_mode;

    saved_backend_mode = memblock_sync_pkg::backend_cycle_mode;
    reset_directed_owner_state();
    build_load_table(2);
    admit_lsq_and_route_issue();
    memblock_sync_pkg::backend_cycle_mode = 1'b0;
    older_status = data.get_status(0);
    younger_redirect = '{default:'0};
    younger_redirect.valid = 1'b1;
    younger_redirect.flush_itself = 1'b1;
    younger_redirect.level = 1'b1;
    younger_redirect.rob_key = data.get_status(1).get_rob_key();
    data.active_redirect = younger_redirect;
    older_nack = make_uncache_nack_event(0);
    events.push_back(older_nack);
    monitor_batch_handler.process_monitor_event_batch(events);
    if (data.exception_event_q.size() != 1 || older_status.uncache_retry_boost ||
        older_status.uncache_retry_count != 0 ||
        data.active_redirect.rob_key != younger_redirect.rob_key) begin
        `uvm_fatal(get_type_name(), "older NACK was lost or armed during younger active redirect")
    end
    exception_handler.process_pending_events();
    if (older_status.uncache_retry_boost || data.exception_event_q.size() != 1) begin
        `uvm_fatal(get_type_name(), "active younger redirect did not retain older unarmed NACK")
    end
    data.active_redirect = '{default:'0};
    memblock_sync_pkg::tick_dispatch_service_cycle();
    exception_handler.process_pending_events();
    if (!data.active_redirect.valid ||
        data.active_redirect.rob_key != older_status.get_rob_key() ||
        !older_status.uncache_retry_boost || older_status.uncache_retry_count != 1 ||
        !older_status.uncache_retry_identity_valid ||
        older_status.uncache_retry_rob_key != older_status.get_rob_key() ||
        older_status.uncache_retry_dynamic_epoch != older_status.dynamic_epoch ||
        data.get_status(1).uncache_retry_boost) begin
        `uvm_fatal(get_type_name(), "queued older NACK final acceptance missed its retry identity")
    end
    exception_handler.process_pending_events();
    if (older_status.uncache_retry_count != 1) begin
        `uvm_fatal(get_type_name(), "active accepted NACK re-armed on repeated service")
    end
    reset_directed_owner_state();
    build_load_table(2);
    memblock_sync_pkg::backend_cycle_mode = saved_backend_mode;
    `uvm_info(get_type_name(), "queued older NACK final legacy acceptance checks completed", UVM_LOW)
endtask:run_queued_uncache_retry_acceptance_scenario

// 两条 CBO 的软件夹具复用生产 monitor、batch 和 recovery handler。
// 人工 active 仅表示较年轻恢复暂占单飞槽，不模拟 DUT 的冲刷握手。
task soft_test_memblock_pending_mmio_directed_sequence::run_queued_cbo_completion_scenario();
    memblock_issue_q_item_t fired_items[$];
    memblock_wb_event_t events[$], completion;
    memblock_sync_pkg::dispatch_raw_int_wb_t raw;
    memblock_redirect_payload_t younger_redirect;
    status_transaction older_status;
    bit saved_backend_mode;

    saved_backend_mode = memblock_sync_pkg::backend_cycle_mode;
    reset_directed_owner_state();
    build_two_cbo_fault_table();
    admit_lsq_and_route_issue();
    fire_all_issue_items(fired_items);
    memblock_sync_pkg::backend_cycle_mode = 1'b0;
    older_status = data.get_status(0);
    if (!data.mark_issue_feedback_success(0, MEMBLOCK_ISSUE_TARGET_STA,
                                          older_status.sta_issue_epoch,
                                          older_status.replay_seq, $time)) begin
        `uvm_fatal(get_type_name(), "CBO fixture could not record STA IQ success")
    end

    younger_redirect = '{default:'0};
    younger_redirect.valid = 1'b1;
    younger_redirect.flush_itself = 1'b1;
    younger_redirect.level = 1'b1;
    younger_redirect.rob_key = data.get_status(1).get_rob_key();
    data.active_redirect = younger_redirect;

    raw = make_sta0_raw(0, '0);
    raw.flush_pipe = 1'b1;
    if (!monitor_adapter.convert_raw_int_wb(raw, completion) ||
        !completion.completion_before_redirect) begin
        `uvm_fatal(get_type_name(), "CBO fixture did not obtain STA0 flushAfter")
    end
    events.push_back(completion);
    monitor_batch_handler.process_monitor_event_batch(events);
    if (!older_status.sta_writeback || !older_status.sta_pass ||
        data.exception_event_q.size() != 1 ||
        data.active_redirect.rob_key != younger_redirect.rob_key) begin
        `uvm_fatal("CBO_DEFERRED_WB", "surviving CBO STA0 writeback must be recorded before redirect acceptance")
    end
    // 重复提交同一事件不能再登记写回，也不能增加第二个恢复意图。
    monitor_batch_handler.process_monitor_event_batch(events);
    if (data.exception_event_q.size() != 1) begin
        `uvm_fatal("CBO_DEFERRED_WB", "duplicate CBO writeback added another redirect intent")
    end
    data.active_redirect = '{default:'0};
    memblock_sync_pkg::tick_dispatch_service_cycle();
    exception_handler.process_pending_events();
    if (!data.active_redirect.valid || data.active_redirect.flush_itself ||
        data.active_redirect.rob_key != older_status.get_rob_key() ||
        !older_status.sta_writeback) begin
        `uvm_fatal("CBO_DEFERRED_WB", "queued CBO flushAfter did not preserve its written-back owner")
    end
    reset_directed_owner_state();
    build_load_table(2);
    memblock_sync_pkg::backend_cycle_mode = saved_backend_mode;
    `uvm_info("CBO_DEFERRED_WB", "surviving CBO completion and deferred redirect checks passed", UVM_NONE)
endtask:run_queued_cbo_completion_scenario

task soft_test_memblock_pending_mmio_directed_sequence::run_uncache_retry_boost_scenario();
    memblock_wb_event_t wb_evt;
    memblock_wb_event_t events[$];
    memblock_issue_q_item_t load_items[$];
    memblock_issue_q_item_t sta_items[$];
    memblock_issue_q_item_t std_items[$];
    memblock_issue_q_item_t uid0_item;
    memblock_issue_q_item_t uid1_item;
    memblock_op_behavior_t uid0_behavior;
    memblock_op_behavior_t uid1_behavior;
    memblock_rob_key_t old_rob_key;
    int unsigned old_dynamic_epoch;
    status_transaction status;
    bit saved_backend_mode;

    // 中文注释：显式选择legacy最终接受拓扑，结束时恢复调用者模式；
    // 不依赖import/reset默认关闭backend mode的实现细节。
    saved_backend_mode = memblock_sync_pkg::backend_cycle_mode;
    run_queued_uncache_retry_acceptance_scenario();

    // 最终接受正向路径：只允许 subtype=UNCACHE_NACK 且 flush_itself=1 置位。
    reset_directed_owner_state();
    build_load_table(2);
    admit_lsq_and_route_issue();
    memblock_sync_pkg::backend_cycle_mode = 1'b0;

    // uid1虽然是UNCACHE_NACK，但同batch更老的uid0才是最终winner，因此不能提前置位。
    wb_evt = make_uncache_nack_event(0, MEMBLOCK_ROLLBACK_SUBTYPE_LOAD_VP_MATCH);
    events.push_back(wb_evt);
    wb_evt = make_uncache_nack_event(1);
    events.push_back(wb_evt);
    monitor_batch_handler.process_monitor_event_batch(events);
    if (data.get_status(0).uncache_retry_boost ||
        data.get_status(1).uncache_retry_boost) begin
        `uvm_fatal(get_type_name(), "non-selected UNCACHE_NACK incorrectly set retry boost")
    end
    events.delete();
    data.clear_feedback_events();

    wb_evt = make_uncache_nack_event(0);
    events.push_back(wb_evt);
    monitor_batch_handler.process_monitor_event_batch(events);
    status = data.get_status(0);
    if (status.uncache_retry_boost || status.uncache_retry_count != 0) begin
        `uvm_fatal(get_type_name(), "batch candidate armed retry boost before final acceptance")
    end
    // 中文注释：软件fixture仅推进意图到期的service拍，调用真实legacy最终接受入口；
    // 不调用boost helper替代最终接受，不声称本测试已驱动实际DUT redirect。
    memblock_sync_pkg::tick_dispatch_service_cycle();
    exception_handler.process_pending_events();
    if (!data.active_redirect.valid ||
        data.active_redirect.rob_key != status.get_rob_key()) begin
        `uvm_fatal(get_type_name(), "legacy final acceptance did not establish redirect owner")
    end
    exception_handler.process_pending_events();
    if (!status.uncache_retry_boost || status.uncache_retry_count != 1 ||
        !status.uncache_retry_identity_valid ||
        status.uncache_retry_dynamic_epoch != status.dynamic_epoch) begin
        `uvm_fatal(get_type_name(), "accepted UNCACHE_NACK did not arm exactly one retry identity")
    end
    // 中文注释：最终接受已经建立active/freeze/cancel owner；清feedback不能清理它。
    // 后续helper生命周期检查使用独立主表fixture，通过正式table reset整体收尾，
    // 不直接清生产恢复状态，也不伪称已完成真实DUT redirect/cancel握手。
    reset_directed_owner_state();
    build_load_table(2);
    admit_lsq_and_route_issue();
    memblock_sync_pkg::backend_cycle_mode = 1'b0;
    if (data.active_redirect.valid || data.flush_in_progress ||
        data.issue_freeze_ack || data.active_cancel_record_id_valid ||
        data.cancel_record_q.size() != 0 ||
        memblock_sync_pkg::dispatch_flush_in_progress) begin
        `uvm_fatal(get_type_name(), "accepted retry fixture reset left recovery ownership active")
    end
    // 下面仅测试原helper反例与状态继承合同，独立建立其既有输入状态；
    // 前面的最终接受链已单独验证，不能用此调用代替该链验证。
    status = data.get_status(0);
    wb_evt = make_uncache_nack_event(0);
    if (!data.apply_uncache_retry_boost(wb_evt)) begin
        `uvm_fatal(get_type_name(), "failed to establish isolated retry helper lifecycle fixture")
    end

    wb_evt = make_uncache_nack_event(1, MEMBLOCK_ROLLBACK_SUBTYPE_LOAD_VP_MATCH);
    if (data.apply_uncache_retry_boost(wb_evt) || data.get_status(1).uncache_retry_boost) begin
        `uvm_fatal(get_type_name(), "non-UNCACHE subtype incorrectly set retry boost")
    end
    wb_evt = make_uncache_nack_event(1, MEMBLOCK_ROLLBACK_SUBTYPE_UNCACHE_NACK, 1'b0);
    if (data.apply_uncache_retry_boost(wb_evt) || data.get_status(1).uncache_retry_boost) begin
        `uvm_fatal(get_type_name(), "flush_itself=0 incorrectly set retry boost")
    end
    wb_evt = make_uncache_nack_event(1, MEMBLOCK_ROLLBACK_SUBTYPE_UNCACHE_NACK, 1'b1, 1'b0);
    if (data.apply_uncache_retry_boost(wb_evt) || data.get_status(1).uncache_retry_boost) begin
        `uvm_fatal(get_type_name(), "missing dynamic identity incorrectly set retry boost")
    end
    wb_evt = make_uncache_nack_event(1, MEMBLOCK_ROLLBACK_SUBTYPE_RAW_NUKE_0);
    if (data.apply_uncache_retry_boost(wb_evt) || data.get_status(1).uncache_retry_boost) begin
        `uvm_fatal(get_type_name(), "RAW nuke incorrectly set retry boost")
    end
    wb_evt = make_uncache_nack_event(1);
    wb_evt.redirect.is_vls_exception = 1'b1;
    if (data.apply_uncache_retry_boost(wb_evt) || data.get_status(1).uncache_retry_boost) begin
        `uvm_fatal(get_type_name(), "exception redirect incorrectly set retry boost")
    end
    wb_evt = make_uncache_nack_event(1);
    wb_evt.source = MEMBLOCK_WB_EVENT_SOURCE_STA_FEEDBACK;
    wb_evt.replay_valid = 1'b1;
    if (data.apply_uncache_retry_boost(wb_evt) || data.get_status(1).uncache_retry_boost) begin
        `uvm_fatal(get_type_name(), "ordinary replay incorrectly set retry boost")
    end
    wb_evt = make_uncache_nack_event(1);
    wb_evt.source = MEMBLOCK_WB_EVENT_SOURCE_STORE_WB;
    if (data.apply_uncache_retry_boost(wb_evt) || data.get_status(1).uncache_retry_boost) begin
        `uvm_fatal(get_type_name(), "flushAfter-class event incorrectly set retry boost")
    end
    wb_evt = make_uncache_nack_event(1);
    wb_evt.dynamic_epoch++;
    if (data.apply_uncache_retry_boost(wb_evt) || data.get_status(1).uncache_retry_boost) begin
        `uvm_fatal(get_type_name(), "stale dynamic identity incorrectly set retry boost")
    end

    // clear_uid_dispatch_result 不能吞掉跨 redirect 生命周期所需的 boost；紧邻 E+1
    // 只允许同 UID/ROB/旧 epoch 继承，terminal 则必须清零。
    old_rob_key = status.get_rob_key();
    old_dynamic_epoch = status.dynamic_epoch;
    void'(data.clear_uid_dispatch_result(0));
    if (!status.uncache_retry_boost || status.uncache_retry_count != 1) begin
        `uvm_fatal(get_type_name(), "dispatch-result clear dropped uncache retry boost")
    end
    status.dynamic_epoch = old_dynamic_epoch + 1;
    data.inherit_uncache_retry_boost_for_reissue(0, old_rob_key,
                                                old_dynamic_epoch,
                                                status.dynamic_epoch);
    if (!status.uncache_retry_boost ||
        status.uncache_retry_dynamic_epoch != old_dynamic_epoch + 1) begin
        `uvm_fatal(get_type_name(), "valid adjacent redirect reissue did not inherit boost")
    end
    data.set_status_field(0, MEMBLOCK_STATUS_TERMINAL_DONE, 1'b1);
    if (status.uncache_retry_boost || status.uncache_retry_count != 0) begin
        `uvm_fatal(get_type_name(), "terminal status did not clear retry boost")
    end

    // reset_all_tables经正式directed reset入口重建status，不能继承上个场景的boost。
    wb_evt = make_uncache_nack_event(1);
    void'(data.apply_uncache_retry_boost(wb_evt));
    reset_directed_owner_state();
    build_load_table(2);
    status = data.get_status(1);
    if (status.uncache_retry_boost || status.uncache_retry_count != 0 ||
        status.uncache_retry_identity_valid || status.uncache_retry_has_dynamic_epoch) begin
        `uvm_fatal(get_type_name(), "table reset leaked uncache retry boost state")
    end

    // scheduler snapshot：boosted item 优先于高 send_pri 普通 item；两个 boosted item
    // 只允许全局最老者取得本拍唯一 token。成功 fire 消费 token，未 fire 保留；
    // 后续 subtype5 可以显式重新挂起。
    data.get_main_transaction(0).send_pri = 1;
    data.get_main_transaction(1).send_pri = 100;
    data.get_main_transaction(0).delay = 50;
    data.get_main_transaction(1).delay = 50;
    admit_lsq_and_route_issue();
    data.remove_uid_from_issue_queues(0);
    data.remove_uid_from_issue_queues(1);

    // 普通请求仍按send_pri比较，年轻高priority的uid1优先。
    uid0_behavior = derive_op_behavior(data.get_main_transaction(0));
    uid1_behavior = derive_op_behavior(data.get_main_transaction(1));
    uid0_item = issue_sched.make_issue_item(0, MEMBLOCK_ISSUE_TARGET_LOAD,
                                            uid0_behavior);
    uid1_item = issue_sched.make_issue_item(1, MEMBLOCK_ISSUE_TARGET_LOAD,
                                            uid1_behavior);
    if (uid0_item.ready_cycle != 50 || uid1_item.ready_cycle != 50) begin
        `uvm_fatal(get_type_name(), "ordinary issue item did not preserve randomized delay")
    end
    if (!issue_sched.item_is_better(uid1_item, uid0_item, 1'b1) ||
        issue_sched.item_is_better(uid0_item, uid1_item, 1'b1)) begin
        `uvm_fatal(get_type_name(), "ordinary item priority ordering changed by boost support")
    end

    wb_evt = make_uncache_nack_event(0);
    void'(data.apply_uncache_retry_boost(wb_evt));
    issue_sched.route_uid(0);
    issue_sched.route_uid(1);
    if (data.load_issue_q.size() != 2 ||
        data.load_issue_q[0].uid != 0 || data.load_issue_q[0].ready_cycle != 0 ||
        data.load_issue_q[1].uid != 1 || data.load_issue_q[1].ready_cycle != 50) begin
        `uvm_fatal(get_type_name(),
                   "retry boost did not bypass only the boosted reissue delay")
    end
    // uid0是低send_pri boost，uid1是高send_pri普通项；global预筛选必须选uid0。
    issue_sched.select_issue_candidates(load_items, sta_items, std_items);
    if (load_items.size() == 0 || load_items[0].uid != 0 ||
        !load_items[0].uncache_retry_boost) begin
        `uvm_fatal(get_type_name(), "low-priority boosted item did not beat normal high-priority item")
    end
    if (!data.get_status(0).uncache_retry_boost) begin
        `uvm_fatal(get_type_name(), "non-fired retry winner lost its live token")
    end

    // 重新冻结uid1为boost；无论每拍pipeline数量是多少，只能选择较老uid0。
    data.remove_uid_from_issue_queues(1);
    wb_evt = make_uncache_nack_event(1);
    void'(data.apply_uncache_retry_boost(wb_evt));
    issue_sched.route_uid(1);
    issue_sched.select_issue_candidates(load_items, sta_items, std_items);
    if (load_items.size() + sta_items.size() + std_items.size() != 1 ||
        load_items.size() != 1 || load_items[0].uid != 0 ||
        !load_items[0].uncache_retry_boost) begin
        `uvm_fatal(get_type_name(), "multiple boosted items did not produce one oldest global winner")
    end
    if (!issue_sched.mark_issue_fire(load_items[0])) begin
        `uvm_fatal(get_type_name(), "oldest boosted winner did not fire")
    end
    status = data.get_status(0);
    if (status.uncache_retry_boost || status.uncache_retry_identity_valid ||
        status.uncache_retry_has_dynamic_epoch || status.uncache_retry_count != 1) begin
        `uvm_fatal(get_type_name(), "successful boosted fire did not consume only the live token")
    end

    // uid0 token被消费后，下一最老的uid1立即取得唯一winner token。
    issue_sched.select_issue_candidates(load_items, sta_items, std_items);
    if (load_items.size() + sta_items.size() + std_items.size() != 1 ||
        load_items.size() != 1 || load_items[0].uid != 1 ||
        !data.get_status(1).uncache_retry_boost) begin
        `uvm_fatal(get_type_name(), "next-oldest retry token did not take ownership after winner fire")
    end

    // 同一动态实例再次返回subtype5时重新挂起，累计计数不能因token消费清零。
    wb_evt = make_uncache_nack_event(0);
    if (!data.apply_uncache_retry_boost(wb_evt)) begin
        `uvm_fatal(get_type_name(), "subsequent subtype5 did not re-arm consumed retry token")
    end
    status = data.get_status(0);
    if (!status.uncache_retry_boost || status.uncache_retry_count != 2) begin
        `uvm_fatal(get_type_name(), "re-armed retry token lost cumulative retry count")
    end
    data.clear_uncache_retry_boost(0, "directed cleanup");
    data.clear_uncache_retry_boost(1, "directed cleanup");
    memblock_sync_pkg::backend_cycle_mode = saved_backend_mode;
    `uvm_info(get_type_name(), "uncache retry boost directed checks completed", UVM_LOW)
endtask:run_uncache_retry_boost_scenario

// 中文注释：模拟 LoadQueueUncache loadMmio 在 redirect sample R 或 R+1 到达。
// 旧 active owner 的完整 ROB key 被 redirect 覆盖时，adapter必须只丢该 port且不写 tag。
task soft_test_memblock_pending_mmio_directed_sequence::run_stale_load_overlap_scenario(
    input bit one_cycle_late
);
    memblock_issue_q_item_t fired_items[$];
    memblock_redirect_payload_t redirect;
    memblock_sync_pkg::dispatch_raw_redirect_anchor_t anchor;
    memblock_sync_pkg::dispatch_raw_ctrl_t raw;
    memblock_rob_key_t owner_key;

    reset_directed_owner_state();
    build_load_table(2);
    admit_lsq_and_route_issue();
    fire_all_issue_items(fired_items);
    owner_key = data.get_status(1).get_rob_key();

    redirect = '{default:'0};
    redirect.valid = 1'b1;
    redirect.flush_itself = 1'b1;
    redirect.level = 1'b1;
    redirect.is_vls_exception = 1'b0;
    redirect.rob_key = owner_key;
    data.request_redirect_flush(redirect);

    anchor = memblock_sync_pkg::make_empty_raw_redirect_anchor();
    anchor.valid = 1'b1;
    anchor.level = redirect.level;
    anchor.is_vls_exception = redirect.is_vls_exception;
    anchor.effective_level = memblock_redirect_effective_level(redirect);
    anchor.rob_flag = redirect.rob_key.flag;
    anchor.rob_value = redirect.rob_key.value;
    wait_for_dut_sample_watermark(1, "stale-load-overlap-anchor");
    anchor.sample_seq = memblock_sync_pkg::peek_current_dut_global_sample();
    anchor.cycle = $time;
    memblock_sync_pkg::push_raw_redirect_anchor(anchor);
    monitor_adapter.drain_lsq_timing_sidebands();

    raw = memblock_sync_pkg::make_empty_raw_ctrl();
    raw.valid = 1'b1;
    raw.load_mmio_valid[0] = 1'b1;
    raw.load_mmio_rob_value[0] = owner_key.value;
    raw.mmio_flush_epoch = memblock_sync_pkg::dispatch_flush_epoch;
    raw.mmio_sample_seq = one_cycle_late ? anchor.sample_seq + 1 : anchor.sample_seq;
    wait_for_dut_sample_watermark(raw.mmio_sample_seq,
                                  one_cycle_late ? "stale-load-overlap-R+1" :
                                                   "stale-load-overlap-R");
    raw.cycle = $time;
    monitor_adapter.apply_raw_ctrl_mmio_tags(raw);
    if (data.get_status(1).mmio_tag_valid) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("stale loadMmio overlap offset=%0d incorrectly tagged old uid",
                             one_cycle_late))
    end
endtask:run_stale_load_overlap_scenario

// redirect边界位于更年轻的uid1，uid0在R/R+1仍是唯一active survivor。
// resolver必须把raw归给uid0并写monitor tag，不能按overlap一律stale-drop/fatal。
task soft_test_memblock_pending_mmio_directed_sequence::run_surviving_load_overlap_scenario(
    input bit one_cycle_late
);
    memblock_issue_q_item_t fired_items[$];
    memblock_redirect_payload_t redirect;
    memblock_rob_key_t survivor_key;
    memblock_rob_key_t redirect_key;
    longint unsigned anchor_sample_seq;

    reset_directed_owner_state();
    build_load_table(2);
    admit_lsq_and_route_issue();
    fire_all_issue_items(fired_items);
    survivor_key = data.get_status(0).get_rob_key();
    redirect_key = data.get_status(1).get_rob_key();
    redirect = '{default:'0};
    redirect.valid = 1'b1;
    redirect.flush_itself = 1'b1;
    redirect.level = 1'b1;
    redirect.rob_key = redirect_key;
    if (rob_order_util::rob_need_flush(survivor_key, redirect) ||
        !rob_order_util::rob_need_flush(redirect_key, redirect)) begin
        `uvm_fatal(get_type_name(), "surviving overlap setup has invalid ROB ordering")
    end
    establish_redirect_anchor(
        redirect,
        one_cycle_late ? "surviving-load-overlap-R+1" :
                         "surviving-load-overlap-R",
        anchor_sample_seq);
    apply_load_mmio_raw(
        survivor_key.value,
        anchor_sample_seq + (one_cycle_late ? 1 : 0),
        one_cycle_late ? "surviving-load-overlap-R+1" :
                         "surviving-load-overlap-R");
    if (!data.uid_is_mmio_load(0) || data.get_status(1).mmio_tag_valid ||
        data.get_status(0).mmio_tag_source != MEMBLOCK_MMIO_TAG_MONITOR) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("surviving load overlap offset=%0d did not tag only uid0",
                             one_cycle_late))
    end
endtask:run_surviving_load_overlap_scenario

// 同一value同时命中flag0/flag1 active owner，其中一个covered、一个uncovered。
// 即使存在唯一survivor分类也必须因active候选混合而fatal。
task soft_test_memblock_pending_mmio_directed_sequence::run_mixed_wrap_overlap_fatal_scenario(
    input bit one_cycle_late
);
    reset_directed_owner_state();
    run_rob_wrap_admission_fatal_scenario(
        one_cycle_late ? "mixed-wrap-overlap-R+1" : "mixed-wrap-overlap-R");
endtask:run_mixed_wrap_overlap_fatal_scenario

task soft_test_memblock_pending_mmio_directed_sequence::run_new_owner_r_overlap_fatal_scenario();
    main_control_transaction main_tr;
    memblock_op_behavior_t behavior;
    memblock_issue_q_item_t fired_items[$];
    memblock_redirect_payload_t redirect;
    memblock_rob_key_t owner_key;
    longint unsigned anchor_sample_seq;

    reset_directed_owner_state();
    build_load_table(2);
    main_tr = data.get_main_transaction(0);
    behavior = derive_op_behavior(main_tr);
    owner_key = data.get_status(0).get_rob_key();
    redirect = '{default:'0};
    redirect.valid = 1'b1;
    redirect.flush_itself = 1'b1;
    redirect.level = 1'b1;
    redirect.rob_key = owner_key;
    establish_redirect_anchor(redirect, "new-owner-overlap-R", anchor_sample_seq);
    lsq_ctrl.commit_allocate(0, behavior, main_tr);
    // redirect freeze期间生产issue scheduler必须保持冻结；本negative case只通过
    // 公共status API建立resolver所需的“新epoch内已dispatch Load”事实。
    data.set_status_field(0, MEMBLOCK_STATUS_LOAD_DISPATCHED, 1'b1);
    apply_load_mmio_raw(owner_key.value, anchor_sample_seq,
                        "new-owner-overlap-R", 1'b1,
                        "*cannot prove LOAD MMIO stale ownership*");
    if (data.get_status(0).mmio_tag_valid) begin
        `uvm_fatal(get_type_name(), "new owner R-overlap fatal path wrote an MMIO tag")
    end
endtask:run_new_owner_r_overlap_fatal_scenario

task soft_test_memblock_pending_mmio_directed_sequence::run_incompatible_r_overlap_fatal_scenario();
    memblock_issue_q_item_t fired_items[$];
    memblock_redirect_payload_t redirect;
    memblock_rob_key_t store_key;
    longint unsigned anchor_sample_seq;

    reset_directed_owner_state();
    build_store_table();
    admit_lsq_and_route_issue();
    fire_all_issue_items(fired_items);
    store_key = data.get_status(0).get_rob_key();
    redirect = '{default:'0};
    redirect.valid = 1'b1;
    redirect.flush_itself = 1'b1;
    redirect.level = 1'b1;
    redirect.rob_key = data.get_status(1).get_rob_key();
    if (rob_order_util::rob_need_flush(store_key, redirect)) begin
        `uvm_fatal(get_type_name(), "incompatible overlap setup did not preserve store owner")
    end
    establish_redirect_anchor(redirect, "incompatible-overlap-R", anchor_sample_seq);
    apply_load_mmio_raw(store_key.value, anchor_sample_seq,
                        "incompatible-overlap-R", 1'b1,
                        "*cannot prove LOAD MMIO stale ownership*");
    if (data.get_status(0).mmio_tag_valid) begin
        `uvm_fatal(get_type_name(), "incompatible R-overlap fatal path wrote an MMIO tag")
    end
endtask:run_incompatible_r_overlap_fatal_scenario

// 精确R+2仍存在唯一redirect前、未被覆盖的active scalar Load时，ROB admission
// 与双flag active probe已经排除同value旧producer，resolver必须归为CURRENT。
task soft_test_memblock_pending_mmio_directed_sequence::run_r2_active_survivor_current_scenario();
    memblock_issue_q_item_t fired_items[$];
    memblock_redirect_payload_t redirect;
    memblock_rob_key_t survivor_key;
    longint unsigned anchor_sample_seq;

    reset_directed_owner_state();
    build_load_table(2);
    admit_lsq_and_route_issue();
    fire_all_issue_items(fired_items);
    survivor_key = data.get_status(0).get_rob_key();
    redirect = '{default:'0};
    redirect.valid = 1'b1;
    redirect.flush_itself = 1'b1;
    redirect.level = 1'b1;
    redirect.rob_key = data.get_status(1).get_rob_key();
    establish_redirect_anchor(redirect, "r2-active-survivor-current", anchor_sample_seq);
    apply_load_mmio_raw(survivor_key.value, anchor_sample_seq + 2,
                        "r2-active-survivor-current");
    if (!data.uid_is_mmio_load(0) || data.get_status(1).mmio_tag_valid ||
        data.get_status(0).mmio_tag_source != MEMBLOCK_MMIO_TAG_MONITOR) begin
        `uvm_fatal(get_type_name(),
                   "R+2 active survivor did not tag only the surviving uid")
    end
endtask:run_r2_active_survivor_current_scenario

// 同一ROB value的flag1 owner被redirect删除，而flag0 owner继续active存活。
// R+2 raw同时存在current survivor与covered deleted producer两种可能来源，
// value-only接口无法区分，必须保持fatal，不能仅凭唯一active owner写CURRENT tag。
task soft_test_memblock_pending_mmio_directed_sequence::run_r2_survivor_with_deleted_history_fatal_scenario();
    memblock_issue_q_item_t fired_items[$];
    memblock_uid_t victim_uids[$];
    memblock_redirect_payload_t redirect;
    memblock_rob_key_t survivor_key;
    memblock_rob_key_t victim_key;
    longint unsigned anchor_sample_seq;

    reset_directed_owner_state();
    run_rob_wrap_admission_fatal_scenario("r2-survivor-with-deleted-history-fatal");
endtask:run_r2_survivor_with_deleted_history_fatal_scenario

// 中文注释：真实redirect flush先删除active owner后，R/R+1/R+2的旧loadMmio都必须由
// status与redirect-deleted LQ owner联合唯一证明，并只丢raw、不写MMIO tag。
task soft_test_memblock_pending_mmio_directed_sequence::run_deleted_load_stale_scenario(
    input int unsigned sample_offset
);
    memblock_issue_q_item_t fired_items[$];
    memblock_uid_t victim_uids[$];
    memblock_redirect_payload_t redirect;
    memblock_rob_key_t owner_key;
    longint unsigned anchor_sample_seq;
    string scenario_name;

    if (sample_offset > MEMBLOCK_LOAD_MMIO_TEST_MAX_SAMPLE_OFFSET) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("deleted-load stale scenario offset=%0d exceeds overlap window",
                             sample_offset))
    end
    scenario_name = $sformatf("r%0d-deleted-load-stale", sample_offset);

    reset_directed_owner_state();
    build_load_table(2);
    admit_lsq_and_route_issue();
    fire_all_issue_items(fired_items);
    owner_key = data.get_status(1).get_rob_key();
    victim_uids.push_back(1);

    redirect = '{default:'0};
    redirect.valid = 1'b1;
    redirect.flush_itself = 1'b1;
    redirect.level = 1'b1;
    redirect.rob_key = owner_key;
    prepare_redirect_deleted_owner_window(victim_uids, redirect,
                                          scenario_name,
                                          anchor_sample_seq);
    if (data.get_status(1).active || !data.get_status(1).flushed ||
        !data.get_status(1).issue_killed ||
        !data.get_status(1).redirect_pending) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("R+%0d stale scenario did not preserve inactive flushed/killed history",
                             sample_offset))
    end
    apply_load_mmio_raw(owner_key.value, anchor_sample_seq + sample_offset,
                        scenario_name);
    if (data.get_status(1).mmio_tag_valid) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("R+%0d stale loadMmio incorrectly tagged deleted uid",
                             sample_offset))
    end
endtask:run_deleted_load_stale_scenario

task soft_test_memblock_pending_mmio_directed_sequence::run_r3_deleted_load_fatal_scenario();
    memblock_issue_q_item_t fired_items[$];
    memblock_uid_t victim_uids[$];
    memblock_redirect_payload_t redirect;
    memblock_rob_key_t owner_key;
    longint unsigned anchor_sample_seq;

    reset_directed_owner_state();
    build_load_table(2);
    admit_lsq_and_route_issue();
    fire_all_issue_items(fired_items);
    owner_key = data.get_status(1).get_rob_key();
    victim_uids.push_back(1);
    redirect = '{default:'0};
    redirect.valid = 1'b1;
    redirect.flush_itself = 1'b1;
    redirect.level = 1'b1;
    redirect.rob_key = owner_key;
    prepare_redirect_deleted_owner_window(victim_uids, redirect,
                                          "r3-deleted-load-fatal",
                                          anchor_sample_seq);
    apply_load_mmio_raw(owner_key.value, anchor_sample_seq + 3,
                        "r3-deleted-load-fatal", 1'b1,
                        "*cannot prove MMIO raw ownership*");
    if (data.get_status(1).mmio_tag_valid) begin
        `uvm_fatal(get_type_name(), "R+3 loadMmio fatal path wrote an MMIO tag")
    end
endtask:run_r3_deleted_load_fatal_scenario

task soft_test_memblock_pending_mmio_directed_sequence::run_r2_no_history_fatal_scenario();
    memblock_redirect_payload_t redirect;
    memblock_rob_key_t owner_key;
    longint unsigned anchor_sample_seq;

    reset_directed_owner_state();
    build_load_table(2);
    owner_key = data.get_status(1).get_rob_key();
    redirect = '{default:'0};
    redirect.valid = 1'b1;
    redirect.flush_itself = 1'b1;
    redirect.level = 1'b1;
    redirect.rob_key = owner_key;
    establish_redirect_anchor(redirect, "r2-no-history-fatal", anchor_sample_seq);
    apply_load_mmio_raw(owner_key.value, anchor_sample_seq + 2,
                        "r2-no-history-fatal", 1'b1,
                        "*cannot prove LOAD MMIO stale ownership in redirect overlap*");
endtask:run_r2_no_history_fatal_scenario

// 中文注释：overlap 只能命中 redirect epoch 内新建实例时，旧 owner 已无法唯一证明；
// resolver必须 fatal，不能把迟到 loadMmio 静默写到新实例。
task soft_test_memblock_pending_mmio_directed_sequence::run_new_owner_overlap_fatal_scenario();
    main_control_transaction main_tr;
    memblock_op_behavior_t behavior;
    memblock_issue_q_item_t fired_items[$];
    memblock_uid_t victim_uids[$];
    memblock_redirect_payload_t redirect;
    memblock_rob_key_t owner_key;
    longint unsigned anchor_sample_seq;

    reset_directed_owner_state();
    build_load_table(2);
    admit_lsq_and_route_issue();
    fire_all_issue_items(fired_items);
    main_tr = data.get_main_transaction(1);
    behavior = derive_op_behavior(main_tr);
    owner_key = data.get_status(1).get_rob_key();
    victim_uids.push_back(1);

    redirect = '{default:'0};
    redirect.valid = 1'b1;
    redirect.flush_itself = 1'b1;
    redirect.level = 1'b1;
    redirect.is_vls_exception = 1'b0;
    redirect.rob_key = owner_key;
    prepare_redirect_deleted_owner_window(victim_uids, redirect,
                                          "r2-new-owner-fatal",
                                          anchor_sample_seq);

    // redirect完成后用正式admission/issue API建立同ROB key的新动态实例。
    lsq_ctrl.commit_allocate(1, behavior, main_tr);
    prepare_issue_route_for_uid(1);
    route_all_issue_queues();
    fire_all_issue_items(fired_items);
    apply_load_mmio_raw(owner_key.value, anchor_sample_seq + 2,
                        "r2-new-owner-fatal", 1'b1,
                        "*cannot prove LOAD MMIO stale ownership*");
    if (data.get_status(1).mmio_tag_valid) begin
        `uvm_fatal(get_type_name(),
                   "R+2 new-owner fatal path incorrectly tagged the new instance")
    end
endtask:run_new_owner_overlap_fatal_scenario

task soft_test_memblock_pending_mmio_directed_sequence::run_r2_wrap_ambiguity_fatal_scenario();
    reset_directed_owner_state();
    run_rob_wrap_admission_fatal_scenario("r2-wrap-ambiguity-fatal");
endtask:run_r2_wrap_ambiguity_fatal_scenario

task soft_test_memblock_pending_mmio_directed_sequence::run_r2_non_load_fatal_scenario();
    memblock_issue_q_item_t fired_items[$];
    memblock_uid_t victim_uids[$];
    memblock_redirect_payload_t redirect;
    memblock_rob_key_t owner_key;
    longint unsigned anchor_sample_seq;

    reset_directed_owner_state();
    build_store_table();
    admit_lsq_and_route_issue();
    fire_all_issue_items(fired_items);
    owner_key = data.get_status(1).get_rob_key();
    victim_uids.push_back(1);
    redirect = '{default:'0};
    redirect.valid = 1'b1;
    redirect.flush_itself = 1'b1;
    redirect.level = 1'b1;
    redirect.rob_key = owner_key;
    prepare_redirect_deleted_owner_window(victim_uids, redirect,
                                          "r2-non-load-fatal",
                                          anchor_sample_seq);
    apply_load_mmio_raw(owner_key.value, anchor_sample_seq + 2,
                        "r2-non-load-fatal", 1'b1,
                        "*cannot prove LOAD MMIO stale ownership in redirect overlap*");
endtask:run_r2_non_load_fatal_scenario

task soft_test_memblock_pending_mmio_directed_sequence::run_fault_head_suppress_scenario();
    memblock_issue_q_item_t fired_items[$];
    lsqcommit_agent_agent_xaction tr;
    memblock_uid_t commit_uids[$];
    memblock_lq_key_t lq_deq_head;
    bit has_commit;
    bit has_fault_head;
    memblock_uid_t fault_uid;

    reset_directed_owner_state();
    build_load_table(2);
    admit_lsq_and_route_issue();
    fire_all_issue_items(fired_items);
    data.set_uid_mmio_tag(0, MEMBLOCK_MMIO_KIND_LOAD,
                          MEMBLOCK_MMIO_TAG_DIRECTED);
    data.set_uid_mmio_tag(1, MEMBLOCK_MMIO_KIND_LOAD,
                          MEMBLOCK_MMIO_TAG_DIRECTED);

    foreach (fired_items[idx]) begin
        memblock_wb_event_t wb_event;

        wb_event = make_pass_wb_event(fired_items[idx]);
        if (fired_items[idx].uid == 0 &&
            fired_items[idx].target == MEMBLOCK_ISSUE_TARGET_LOAD) begin
            wb_event.has_exception = 1'b1;
            wb_event.exception_vec = 24'h1;
        end
        submit_writeback_event(wb_event);
    end

    commit_handler.build_lsqcommit_xaction(tr, commit_uids, has_commit,
                                           has_fault_head, fault_uid);
    if (has_commit || !has_fault_head || fault_uid != 0 ||
        tr.io_ooo_to_mem_lsqio_pendingMMIOld ||
        tr.io_ooo_to_mem_lsqio_pendingst ||
        tr.io_ooo_to_mem_lsqio_scommit != '0) begin
        `uvm_fatal(get_type_name(),
                   "fault-head owner did not suppress pendingMMIOld/pendingst/scommit")
    end

    commit_handler.mark_fault_rob_commit_uid(fault_uid);
    lq_deq_head = lsq_ctrl.lq_deq_ptr;
    commit_handler.apply_dut_lq_deq(1, lq_deq_head, 1'b0);
    check_load_head_sideband(1, "post-fault-rebase");

    commit_handler.build_lsqcommit_xaction(tr, commit_uids, has_commit,
                                           has_fault_head, fault_uid);
    if (!has_commit || has_fault_head || commit_uids.size() != 1 ||
        commit_uids[0] != 1) begin
        `uvm_fatal(get_type_name(), "post-fault head did not enter normal commit owner flow")
    end
    commit_handler.mark_rob_commit_batch(commit_uids);
    lq_deq_head = lsq_ctrl.lq_deq_ptr;
    commit_handler.apply_dut_lq_deq(1, lq_deq_head, 1'b0);
    if (!data.get_status(0).terminal_done ||
        !data.get_status(1).terminal_done ||
        data.uid_by_active_rob.num() != 0 ||
        data.uid_by_lq.num() != 0) begin
        `uvm_fatal(get_type_name(), "fault/rebase directed scenario did not drain owner state")
    end
endtask:run_fault_head_suppress_scenario

task soft_test_memblock_pending_mmio_directed_sequence::run_commit_batch_redirect_survivor_scenario();
    memblock_issue_q_item_t fired_items[$];
    memblock_wb_event_t wb_event;
    lsqcommit_agent_agent_xaction tr;
    memblock_uid_t commit_uids[$];
    memblock_redirect_payload_t redirect;
    bit has_commit;
    bit has_fault_head;
    memblock_uid_t fault_uid;

    reset_directed_owner_state();
    build_load_table(2);
    admit_lsq_and_route_issue();
    fire_all_issue_items(fired_items);
    foreach (fired_items[idx]) begin
        if (fired_items[idx].uid == 0) begin
            wb_event = make_pass_wb_event(fired_items[idx]);
            submit_writeback_event(wb_event);
        end
    end
    commit_handler.build_lsqcommit_xaction(tr, commit_uids, has_commit,
                                           has_fault_head, fault_uid);
    if (!has_commit || has_fault_head || commit_uids.size() != 1 ||
        commit_uids[0] != 0) begin
        `uvm_fatal(get_type_name(),
                   "redirect survivor scenario did not select uid0 normal head")
    end
    redirect = '{default:'0};
    redirect.valid = 1'b1;
    redirect.rob_key = data.get_status(1).get_rob_key();
    redirect.flush_itself = 1'b1;
    redirect.level = 1'b1;
    data.request_redirect_flush(redirect);
    if (!commit_handler.mark_rob_commit_batch(commit_uids) ||
        !data.get_status(0).rob_commit ||
        commit_handler.commit_cursor_uid != 1 ||
        data.dispatch_progress.rob_commit_frontier_uid != 1) begin
        `uvm_fatal(get_type_name(),
                   "older normal head did not commit atomically during younger redirect")
    end
endtask:run_commit_batch_redirect_survivor_scenario

task soft_test_memblock_pending_mmio_directed_sequence::run_commit_batch_redirect_mixed_cancel_scenario();
    memblock_issue_q_item_t fired_items[$];
    memblock_wb_event_t wb_event;
    lsqcommit_agent_agent_xaction tr;
    memblock_uid_t commit_uids[$];
    memblock_redirect_payload_t redirect;
    bit has_commit;
    bit has_fault_head;
    memblock_uid_t fault_uid;

    reset_directed_owner_state();
    build_load_table(2);
    admit_lsq_and_route_issue();
    fire_all_issue_items(fired_items);
    foreach (fired_items[idx]) begin
        wb_event = make_pass_wb_event(fired_items[idx]);
        submit_writeback_event(wb_event);
    end
    commit_handler.build_lsqcommit_xaction(tr, commit_uids, has_commit,
                                           has_fault_head, fault_uid);
    if (!has_commit || has_fault_head || commit_uids.size() != 2) begin
        `uvm_fatal(get_type_name(),
                   "redirect mixed scenario did not select two-entry batch")
    end
    redirect = '{default:'0};
    redirect.valid = 1'b1;
    redirect.rob_key = data.get_status(1).get_rob_key();
    redirect.flush_itself = 1'b1;
    redirect.level = 1'b1;
    data.request_redirect_flush(redirect);
    if (commit_handler.mark_rob_commit_batch(commit_uids) ||
        data.get_status(0).rob_commit || data.get_status(1).rob_commit ||
        commit_handler.commit_cursor_uid != 0 ||
        data.dispatch_progress.rob_commit_frontier_uid != 0) begin
        `uvm_fatal(get_type_name(),
                   "mixed survivor/covered batch was not canceled with zero side effects")
    end
endtask:run_commit_batch_redirect_mixed_cancel_scenario

task soft_test_memblock_pending_mmio_directed_sequence::run_global_stop_raw_drain_scenario();
    memblock_issue_q_item_t fired_items[$];
    memblock_sync_pkg::dispatch_raw_ctrl_t raw;
    memblock_sync_pkg::dispatch_raw_ctrl_t popped_raw;
    memblock_wb_event_t wb_event;
    lsqcommit_agent_agent_xaction tr;
    memblock_uid_t commit_uids[$];
    memblock_lq_key_t lq_deq_head;
    bit has_commit;
    bit has_fault_head;
    memblock_uid_t fault_uid;

    reset_directed_owner_state();
    build_load_table(2);
    admit_lsq_and_route_issue();
    fire_all_issue_items(fired_items);
    if (fired_items.size() != 2) begin
        `uvm_fatal(get_type_name(), "global-stop directed scenario expected two fired loads")
    end
    foreach (fired_items[idx]) begin
        if (fired_items[idx].target != MEMBLOCK_ISSUE_TARGET_LOAD) begin
            `uvm_fatal(get_type_name(),
                       "global-stop directed scenario got a non-load issue item")
        end
        wb_event = make_pass_wb_event(fired_items[idx]);
        submit_writeback_event(wb_event);
    end
    commit_handler.build_lsqcommit_xaction(tr, commit_uids, has_commit,
                                           has_fault_head, fault_uid);
    if (!has_commit || has_fault_head || commit_uids.size() != 2 ||
        commit_uids[0] != 0 || commit_uids[1] != 1) begin
        `uvm_fatal(get_type_name(),
                   "global-stop directed scenario did not select both commits")
    end
    commit_handler.mark_rob_commit_batch(commit_uids);
    lq_deq_head = lsq_ctrl.lq_deq_ptr;
    commit_handler.apply_dut_lq_deq(2, lq_deq_head, 1'b0);
    if (!data.transaction_done() || !data.runtime_drain_complete()) begin
        `uvm_fatal(get_type_name(), "global-stop directed scenario did not reach drained terminal state")
    end

    raw = memblock_sync_pkg::make_empty_raw_ctrl();
    raw.valid = 1'b1;
    raw.cycle = $time;
    memblock_sync_pkg::push_raw_ctrl(raw);
    data.request_global_stop_if_done();
    if (data.is_global_stop_requested() || data.runtime_drain_complete()) begin
        `uvm_fatal(get_type_name(), "global stop ignored a pending raw monitor item")
    end
    if (!memblock_sync_pkg::pop_raw_ctrl(popped_raw) || !popped_raw.valid) begin
        `uvm_fatal(get_type_name(), "failed to drain directed raw monitor item")
    end
    data.request_global_stop_if_done();
    if (!data.is_global_stop_requested() || !data.runtime_drain_complete()) begin
        `uvm_fatal(get_type_name(), "global stop was not requested after runtime drain completed")
    end
endtask:run_global_stop_raw_drain_scenario


// 抽象职责：重建仅用于取消算法的软件fixture，维持既有两条Store主表规模。
// 下列人工sample/record只送入data正式算法，不发布monitor事实或推进DUT sample。
// 每个子场景及预期fatal之后都通过本入口清掉人工状态，原35个场景保持原序列。
task soft_test_memblock_pending_mmio_directed_sequence::reset_cancel_target_fixture();
    reset_directed_owner_state();
    build_store_table();
endtask:reset_cancel_target_fixture

// 抽象职责：按软件场景构造已锚定、已恢复shadow但软件数尚未固定的隔离record；容量负例可临时构造第六条，精确检查后立即重置。
// pending总数与record同步建立；该helper不进入公共data，也不伪称真实redirect。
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

// 抽象职责：把局部逻辑采样送入生产add入口；调用者显式执行同一生产reconcile。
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

// 抽象职责：仅包围一次生产对账调用捕获完整预期原因；错误ID/原因不同仍抛出。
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

// 抽象职责：目标后继续100个逻辑sample走正式add/service，验证等待与周期消费解耦。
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

// 抽象职责：隔离构造两个有序record，验证新target可先捕获、旧record迟比较不回退baseline。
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

// 抽象职责：跳过exact target必须由生产missing检查拒绝，不能等待软件finalize后放行。
task soft_test_memblock_pending_mmio_directed_sequence::run_cancel_target_missing_scenario();
    reset_cancel_target_fixture();
    add_cancel_target_record(1, 10, 0, 0);
    add_cancel_target_sample(11, 0, 0);
    expect_cancel_target_fatal("LSQ_CANCEL_RECONCILE", "missing exact cancel target snapshot record=1 target=10 next=11");
    reset_cancel_target_fixture();
    `uvm_info("CANCEL_TARGET_SOFT", "cancel_target_missing_exact PASS", UVM_LOW)
endtask:run_cancel_target_missing_scenario

// 抽象职责：保存目标不允许吞掉后续非target的held跳变；只捕获本次完整预期原因。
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

// 抽象职责：捕获仅保存实际数；finalized后软件预期不同仍须报原cancel mismatch。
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

// 抽象职责：复用正式SQ分配和apply入口验证fault候选+1归属，单纯capture不释放资源。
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

// 抽象职责：fault SQ已走正式deq时，保存的普通数不添加候选，资源不重复取消。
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


// 抽象职责：在既有取消target软件suite中直接调用正式cleanup，验证必要引用保护、
// 独立完成记录回收及容量拒绝。人工fixture不驱动DUT；每个场景重置原两条Store主表。
task soft_test_memblock_pending_mmio_directed_sequence::run_cancel_cleanup_pinned_records_scenario();
    memblock_cancel_target_expected_fatal_catcher catcher;

    // 故障队首保留期间反复完成超过容量两倍的年轻记录；队列应一直只剩旧记录。
    reset_cancel_target_fixture();
    add_cancel_target_record(1, 10, 0, 0);
    data.cancel_record_q[0].software_count_finalized = 1'b1;
    data.cancel_record_q[0].software_applied = 1'b1;
    data.cancel_record_q[0].observed_valid = 1'b1;
    data.cancel_record_q[0].target_snapshot_valid = 1'b1;
    data.fault_redirect_resource.valid = 1'b1;
    data.fault_redirect_resource.cancel_record_id = 1;
    data.fault_redirect_resource.uid = 0;
    data.fault_redirect_resource.disposition = MEMBLOCK_FAULT_LSQ_DISPOSITION_WAIT_SQ_DEQ;
    for (int unsigned record_id = 2;
         record_id <= 2 * MEMBLOCK_CANCEL_RECORD_MAX_DEPTH + 2; record_id++) begin
        add_cancel_target_record(record_id, 10 + record_id, 0, 0);
        data.cancel_record_q[1].software_count_finalized = 1'b1;
        data.cancel_record_q[1].software_applied = 1'b1;
        data.cancel_record_q[1].observed_valid = 1'b1;
        data.cancel_record_q[1].target_snapshot_valid = 1'b1;
        data.cleanup_completed_cancel_records();
        if (data.cancel_record_q.size() != 1 ||
            data.cancel_record_q[0].cancel_record_id != 1 ||
            data.cancel_record_q[0].redirect_epoch != 1 ||
            !data.fault_redirect_resource.valid ||
            data.fault_redirect_resource.cancel_record_id != 1 ||
            data.fault_redirect_resource.disposition != MEMBLOCK_FAULT_LSQ_DISPOSITION_WAIT_SQ_DEQ ||
            data.pending_lq_cancel_count != 0 || data.pending_sq_cancel_count != 0) begin
            `uvm_fatal(get_type_name(), "cancel cleanup lost pinned fault head or retained completed younger record")
        end
    end
    `uvm_info("CANCEL_CLEANUP_SOFT", "cancel_cleanup_pinned_head_many_younger PASS", UVM_LOW)

    // 五条中隔项缺少apply/compare/shadow；只删除完整的中间两条，剩余身份保持有序。
    reset_cancel_target_fixture();
    for (int unsigned idx = 0; idx < 5; idx++) begin
        add_cancel_target_record(10 + idx, 20 + idx, 0, idx == 0 ? 1 : 0);
        data.cancel_record_q[idx].software_count_finalized = 1'b1;
        data.cancel_record_q[idx].software_applied = idx != 0;
        data.cancel_record_q[idx].observed_valid = idx != 2;
        data.cancel_record_q[idx].target_snapshot_valid = 1'b1;
        data.cancel_record_q[idx].shadow_restore_consumed = idx != 4;
    end
    data.cleanup_completed_cancel_records();
    if (data.cancel_record_q.size() != 3 ||
        data.cancel_record_q[0].cancel_record_id != 10 ||
        data.cancel_record_q[1].cancel_record_id != 12 ||
        data.cancel_record_q[2].cancel_record_id != 14 ||
        data.cancel_record_q[0].software_applied ||
        data.cancel_record_q[1].observed_valid ||
        data.cancel_record_q[2].shadow_restore_consumed ||
        data.pending_lq_cancel_count != 0 || data.pending_sq_cancel_count != 1) begin
        `uvm_fatal(get_type_name(), "cancel cleanup removed incomplete record or changed survivor order/aggregate")
    end
    foreach (data.cancel_record_q[idx]) begin
        if (data.cancel_record_q[idx].redirect_epoch != data.cancel_record_q[idx].cancel_record_id) begin
            `uvm_fatal(get_type_name(), "cancel cleanup changed surviving record epoch")
        end
        data.cancel_record_q[idx].software_applied = 1'b1;
        data.cancel_record_q[idx].observed_valid = 1'b1;
        data.cancel_record_q[idx].shadow_restore_consumed = 1'b1;
    end
    data.pending_sq_cancel_count = 0;
    data.cleanup_completed_cancel_records();
    if (data.cancel_record_q.size() != 0) begin
        `uvm_fatal(get_type_name(), "cancel cleanup retained newly completed unpinned records")
    end
    `uvm_info("CANCEL_CLEANUP_SOFT", "cancel_cleanup_completion_bits_order_aggregate PASS", UVM_LOW)

    // 两种引用保护彼此独立；清除其中一种后，只能删除它对应的完整记录。
    reset_cancel_target_fixture();
    for (int unsigned idx = 0; idx < 3; idx++) begin
        add_cancel_target_record(20 + idx, 30 + idx, 0, 0);
        data.cancel_record_q[idx].software_count_finalized = 1'b1;
        data.cancel_record_q[idx].software_applied = 1'b1;
        data.cancel_record_q[idx].observed_valid = 1'b1;
        data.cancel_record_q[idx].target_snapshot_valid = 1'b1;
    end
    data.fault_redirect_resource.valid = 1'b1;
    data.fault_redirect_resource.cancel_record_id = 20;
    data.redirect_deleted_owner_window_active = 1'b1;
    data.redirect_deleted_owner_record_id = 21;
    data.cleanup_completed_cancel_records();
    if (data.cancel_record_q.size() != 2 ||
        data.cancel_record_q[0].cancel_record_id != 20 ||
        data.cancel_record_q[1].cancel_record_id != 21) begin
        `uvm_fatal(get_type_name(), "cancel cleanup did not preserve both independent pins")
    end
    data.fault_redirect_resource = '{default:'0};
    data.cleanup_completed_cancel_records();
    if (data.cancel_record_q.size() != 1 ||
        data.cancel_record_q[0].cancel_record_id != 21 ||
        !data.redirect_deleted_owner_window_active) begin
        `uvm_fatal(get_type_name(), "cancel cleanup fault unpin released active owner window")
    end
    data.redirect_deleted_owner_window_active = 1'b0;
    data.redirect_deleted_owner_record_id = 0;
    data.cleanup_completed_cancel_records();
    if (data.cancel_record_q.size() != 0) begin
        `uvm_fatal(get_type_name(), "cancel cleanup retained record after both pins were released")
    end
    `uvm_info("CANCEL_CLEANUP_SOFT", "cancel_cleanup_independent_pins_and_release PASS", UVM_LOW)

    // 五条真实未完成状态全部保留；第六条仅为负向容量检查，精确捕获后立即重置。
    reset_cancel_target_fixture();
    for (int unsigned idx = 0; idx < MEMBLOCK_CANCEL_RECORD_MAX_DEPTH; idx++) begin
        add_cancel_target_record(30 + idx, 40 + idx, 0, 1);
    end
    data.cleanup_completed_cancel_records();
    if (data.cancel_record_q.size() != MEMBLOCK_CANCEL_RECORD_MAX_DEPTH ||
        data.pending_sq_cancel_count != MEMBLOCK_CANCEL_RECORD_MAX_DEPTH) begin
        `uvm_fatal(get_type_name(), "cancel cleanup reclaimed unfinished full queue")
    end
    foreach (data.cancel_record_q[idx]) begin
        if (data.cancel_record_q[idx].cancel_record_id != 30 + idx ||
            data.cancel_record_q[idx].software_applied) begin
            `uvm_fatal(get_type_name(), "cancel cleanup changed unfinished queue identities")
        end
    end
    catcher = new("LSQ_CANCEL", $sformatf("cancel record depth=%0d exceeds compile bound=%0d",
                  MEMBLOCK_CANCEL_RECORD_MAX_DEPTH + 1, MEMBLOCK_CANCEL_RECORD_MAX_DEPTH));
    uvm_report_cb::add(null, catcher);
    add_cancel_target_record(30 + MEMBLOCK_CANCEL_RECORD_MAX_DEPTH,
                             40 + MEMBLOCK_CANCEL_RECORD_MAX_DEPTH, 0, 1);
    uvm_report_cb::delete(null, catcher);
    if (catcher.caught_count != 1 ||
        data.cancel_record_q.size() != MEMBLOCK_CANCEL_RECORD_MAX_DEPTH + 1) begin
        `uvm_fatal(get_type_name(), "cancel record original capacity guard did not reject overflow exactly once")
    end
    reset_cancel_target_fixture();
    `uvm_info("CANCEL_CLEANUP_SOFT", "cancel_cleanup_unfinished_full_capacity_guard PASS", UVM_LOW)
endtask:run_cancel_cleanup_pinned_records_scenario

`endif
