//=========================================================
//File name    : memblock_main_dispatch_auto_build_main_table_base_sequence.sv
//Author       : OpenAI_Codex
//Module name  : memblock_main_dispatch_auto_build_main_table_base_sequence
//Discribution : real DUT dispatch end-to-end smoke orchestration
//Date         : 2026-05-19
//=========================================================
`ifndef MEMBLOCK_MAIN_DISPATCH_AUTO_BUILD_MAIN_TABLE_BASE_SEQUENCE__SV
`define MEMBLOCK_MAIN_DISPATCH_AUTO_BUILD_MAIN_TABLE_BASE_SEQUENCE__SV

class memblock_main_dispatch_auto_build_main_table_base_sequence extends memblock_dispatch_base_sequence;

    virtual lintsissue_agent_agent_interface service_vif;
    // 两个 responder 都交付 terminal idle 后，主 service 仍至少运行一个完整的
    // monitor service 边界，避免同拍的收尾 raw sample 在 capture 关闭前漏消费。
    bit            memory_responder_final_settle_pending;
    longint unsigned memory_responder_final_settle_service_cycle;

    `uvm_object_utils(memblock_main_dispatch_auto_build_main_table_base_sequence)

    extern function new(string name = "memblock_main_dispatch_auto_build_main_table_base_sequence");
    extern virtual task body();
    extern virtual function void ensure_service_vif();
    extern virtual task service_real_dispatch_flow();
    extern virtual task service_monitor_once();
    extern virtual function bit memory_responders_ready_for_final_audit();
    extern virtual function bit all_transactions_terminal_done();
    extern virtual function void report_unfinished_status();
    extern virtual function void report_main_transaction(input memblock_uid_t uid);
    extern virtual function void report_hdl_bit(input string path);
    extern virtual function void report_hdl_value(input string path);

endclass:memblock_main_dispatch_auto_build_main_table_base_sequence

function memblock_main_dispatch_auto_build_main_table_base_sequence::new(string name = "memblock_main_dispatch_auto_build_main_table_base_sequence");
    super.new(name);
    service_vif = null;
    memory_responder_final_settle_pending = 1'b0;
    memory_responder_final_settle_service_cycle = 0;
endfunction:new

// 抽象职责：确认 DCache 与 SBuffer responder 都已完成 terminal idle，并在其后的
// 一个完整 monitor service 边界检查共享写回暂存。该函数只读/报告共享队列，不清理
// 任何残留；调用者据返回值决定是否可以结束主 dispatch service。
function bit memblock_main_dispatch_auto_build_main_table_base_sequence::memory_responders_ready_for_final_audit();
    if (memblock_sync_pkg::dcache_responder_done !== 1'b1 ||
        memblock_sync_pkg::sbuffer_responder_done !== 1'b1) begin
        memory_responder_final_settle_pending = 1'b0;
        memory_responder_final_settle_service_cycle = 0;
        return 1'b0;
    end
    if (!memory_responder_final_settle_pending) begin
        memory_responder_final_settle_pending = 1'b1;
        memory_responder_final_settle_service_cycle =
            memblock_sync_pkg::get_dispatch_service_cycle();
        return 1'b0;
    end
    if (memblock_sync_pkg::get_dispatch_service_cycle() <=
        memory_responder_final_settle_service_cycle) begin
        return 1'b0;
    end
    void'(mem_access_base_sequence::audit_shared_memory_drain_state(
        "both memory responders completed and monitor settled"));
    return 1'b1;
endfunction:memory_responders_ready_for_final_audit

task memblock_main_dispatch_auto_build_main_table_base_sequence::body();
    memblock_sync_pkg::memblock_control_worker_topology_mode_e topology_mode;

    topology_mode = memblock_sync_pkg::get_control_worker_topology_mode();
    if (topology_mode != memblock_sync_pkg::MEMBLOCK_CONTROL_TOPOLOGY_DISABLED &&
        topology_mode != memblock_sync_pkg::MEMBLOCK_CONTROL_TOPOLOGY_AUTO_MAIN_TABLE) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("generic auto main sequence is incompatible with topology mode=%0d",
                             topology_mode))
    end
    build_main_table();
    `uvm_info(get_type_name(),
              $sformatf("real dispatch smoke main table ready: main_trans_num=%0d",
                        data.main_trans_num),
              UVM_LOW)
    service_real_dispatch_flow();
    `uvm_info(get_type_name(), "real dispatch smoke core service completed; final audit is owned by scenario lifecycle", UVM_LOW)
endtask:body

function void memblock_main_dispatch_auto_build_main_table_base_sequence::ensure_service_vif();
    if (service_vif != null) begin
        return;
    end
    if (!uvm_config_db#(virtual lintsissue_agent_agent_interface)::get(null, get_full_name(), "vif", service_vif) &&
        !uvm_config_db#(virtual lintsissue_agent_agent_interface)::get(null, "uvm_test_top.env.u_lintsissue_agent_agent*", "vif", service_vif)) begin
        `uvm_fatal(get_type_name(), "failed to get lintsissue service clock vif")
    end
endfunction:ensure_service_vif

task memblock_main_dispatch_auto_build_main_table_base_sequence::service_real_dispatch_flow();
    memblock_flushsb_base_sequence flushsb_seq;
    int unsigned l2tlb_owner_claim_wait_cycles;

    ensure_service_vif();
    // 中文注释：缺观察连接是启动配置错误，不建立运行期RM ready门禁。
    if (data.commit_observer == null || data.store_checkpoint_source == null)
        `uvm_fatal("COMMIT_OBSERVER_BIND", "real dispatch requires commit observer and actual checkpoint source before admission")
    if (!seq_csr_common::get_lsqcommit_seq_en() || !seq_csr_common::get_redirect_seq_en()) begin
        `uvm_fatal("BACKEND_FRAME", "real dispatch requires LSQ commit and redirect transport workers")
    end
    memblock_backend_cycle_scheduler::get().check_topology();
    memblock_sync_pkg::backend_cycle_mode = 1;
    flushsb_seq = memblock_flushsb_base_sequence::type_id::create("flushsb_seq");
    l2tlb_owner_claim_wait_cycles = 0;
    fork
        flushsb_seq.start(null);
    join_none
    forever begin
        @(negedge service_vif.clk);
        if (service_vif.rst_n !== 1'b1 ||
            memblock_sync_pkg::reset_backend_done !== 1'b1) begin
            // prepare 的 time stamp 只属于当前 reset epoch；若不清除，reset 后的
            // 首次 terminal/drain 会把 reset 前已经经过的 1us 错当作静默窗口。
            memblock_backend_cycle_scheduler::get().reset_runtime();
            data.reset_global_stop_prepare();
            if (data.vector_terminal_required) data.notify_vector_rm(VECTOR_RM_RESET);
            if (data.is_vector_terminal_drain_active())
                data.invalidate_vector_terminal_drain("physical backend reset");
            data.reset_active_atomic_after_physical_reset("MemBlock/backend reset");
            if (monitor_commit_handler != null) begin
                monitor_commit_handler.reset_lsqcommit_runtime_state();
            end
            memory_responder_final_settle_pending = 1'b0;
            memory_responder_final_settle_service_cycle = 0;
            if (control_barrier_service != null) begin
                control_barrier_service.begin_control_runtime_reset("physical reset");
            end
            continue;
        end
        service_monitor_once();
        // prepare 阶段不再构造新的 testcase issue route；仅让已经进入 DUT 或
        // memory responder 的尾部流量继续收敛。若公共 runtime work 又出现，
        // common_data 会撤销 prepare，下一轮自动恢复正常 route。
        if (!data.is_global_stop_requested() &&
            !data.is_global_stop_prepare_requested()) begin
            route_all_issue_queues();
        end
        void'(all_transactions_terminal_done());
        if (data.is_global_stop_requested() &&
            !data.flushsb_request_pending()) begin
            if (!memblock_sync_pkg::l2tlb_testcase_lifecycle_initialized) begin
                `uvm_fatal(get_type_name(),
                           "global stop reached before L2TLB testcase topology initialization")
            end
            if (!memblock_sync_pkg::l2tlb_responder_enabled()) begin
                if (memblock_sync_pkg::l2tlb_dispatch_active() ||
                    memblock_sync_pkg::l2tlb_testcase_needs_response ||
                    memblock_sync_pkg::l2tlb_lifecycle_owner_claimed ||
                    memblock_sync_pkg::l2tlb_owner_claimed_once ||
                    memblock_sync_pkg::l2tlb_release_granted) begin
                    `uvm_fatal(get_type_name(),
                               "disabled L2TLB responder has dispatch/response or owner/release state")
                end
                if (memory_responders_ready_for_final_audit()) begin
                    break;
                end
                // disabled responder topology 不得继续走下方 enabled-only contract；
                // 等待 DCache/SBuffer terminal settle 时仍保留主 monitor service。
                continue;
            end
            if (!memblock_sync_pkg::l2tlb_dispatch_active() ||
                !memblock_sync_pkg::l2tlb_testcase_needs_response) begin
                `uvm_fatal(get_type_name(),
                           "enabled L2TLB responder has an incompatible dispatch/response topology")
            end
            // Abstract responsibility: only the enabled response topology may
            // receive the parent's one-way release grant.  A disabled/no-owner
            // testcase must never manufacture a grant while reaching stop.
            if (memblock_sync_pkg::l2tlb_lifecycle_owner_claimed) begin
                void'(memblock_sync_pkg::grant_l2tlb_final_release());
            end
            if (!memblock_sync_pkg::l2tlb_lifecycle_owner_claimed &&
                !memblock_sync_pkg::l2tlb_owner_claimed_once) begin
                // An explicit vseq crosses main_table_ready asynchronously.
                // Keep the parent service alive until that responder claims;
                // otherwise a fast terminal table can strand the only owner.
                l2tlb_owner_claim_wait_cycles++;
                if (l2tlb_owner_claim_wait_cycles > 256) begin
                    `uvm_fatal(get_type_name(),
                               "global stop waited too long for enabled L2TLB lifecycle owner claim")
                end
            end
            else if (!memblock_sync_pkg::l2tlb_lifecycle_owner_claimed &&
                     memblock_sync_pkg::l2tlb_owner_claimed_once &&
                     memory_responders_ready_for_final_audit()) begin
                break;
            end
        end
    end
endtask:service_real_dispatch_flow

task memblock_main_dispatch_auto_build_main_table_base_sequence::service_monitor_once();
    memblock_sync_pkg::dispatch_raw_cancel_snapshot_t ctrl_snapshot;
    lsq_ctrl_model lsq_shadow;

    memblock_sync_pkg::tick_dispatch_service_cycle();
    // L2TLB adapter reset and C4-aware raw-fence service are part of the
    // dispatch service owner.  Run this first so a live reset does not let
    // later batch handlers consume stale raw state.
    collect_runtime_context_events();
    if (monitor_adapter == null) begin
        monitor_adapter = dispatch_monitor_event_adapter::type_id::create("monitor_adapter");
    end
    monitor_adapter.service_l2tlb_sfence_events();
    if (memblock_sync_pkg::reset_backend_done !== 1'b1 ||
        memblock_sync_pkg::l2tlb_reset_active()) begin
        memblock_backend_cycle_scheduler::get().reset_runtime();
        // 中文注释：L2TLB runtime reset 也会在此 early-return 前穿过 control
        // reset gate。若任一 UID 已 admission，service 会按首版约束直接 fatal；
        // 否则由下一 epoch 的 driver/monitor handshake 重建可消费 baseline。
        if (control_barrier_service != null) begin
            control_barrier_service.begin_control_runtime_reset("L2TLB runtime reset");
        end
        return;
    end
    // 中文注释：本轮 raw int writeback、IQ feedback 和 memoryViolation 先收集成同一个 batch。
    // batch handler 先做 normalize 和 redirect-first 仲裁，只有未被 redirect 覆盖的 event 才能落状态。
    if (monitor_adapter == null) begin
        monitor_adapter = dispatch_monitor_event_adapter::type_id::create("monitor_adapter");
    end
    monitor_adapter.drain_lsq_timing_sidebands();
    lsq_shadow = lsq_ctrl_model::get();
    if (!data.get_latest_ctrl_sample_snapshot(ctrl_snapshot)) begin
        // 初始化或新 reset epoch 的首个 ctrl monitor sample 尚未发布时，
        // LSQ shadow 还没有 baseline，所有 admission 都会保持关闭。等待下一拍
        // 即可；一旦 snapshot 发布，add_cancel_snapshot 仍严格要求 valid+complete。
        return;
    end
    lsq_shadow.advance_driver_bound_admission_sample(
        ctrl_snapshot, data.redirect_sampled_at(ctrl_snapshot.sample_seq));
    collect_monitor_event_batch();
    // 中文注释：本拍 raw deq 必须先获得旧 owner 匹配机会；窗口到期、
    // provisional cancel finalize 和第二 redirect 放行只能发生在其后。
    data.service_redirect_deleted_owner_window(
        memblock_sync_pkg::peek_current_dut_global_sample(),
        monitor_commit_handler.deferred_ctrl_blocks_deleted_owner_window());
    // 中文注释：STA/STD real-WB 都已由本拍 batch 记录后，才把 pending store fault
    // 正式提升为 UID 级异常，随后 exception handler 才能看到 fault candidate。
    data.finalize_pending_store_faults();
    memblock_backend_cycle_scheduler::get().prepare_fault_candidate();
    exception_redirect_replay_task();
    memblock_backend_cycle_scheduler::get().service_frame_publish();
    // redirect scan 可能在 exception handler 中刚刚 finalize software count；
    // 再 drain 一次可收集处理期间到达的 sideband；同一 service tick 只在此处
    // 执行一次 reconcile，避免一拍两次推进 deadline/record 生命周期。
    monitor_adapter.drain_lsq_timing_sidebands();
    monitor_adapter.service_lsq_timing_reconcile();
    if (control_barrier_service != null) begin
        control_barrier_service.service_once();
    end
endtask:service_monitor_once

function bit memblock_main_dispatch_auto_build_main_table_base_sequence::all_transactions_terminal_done();
    if (data == null || data.main_trans_num == 0) begin
        return 1'b0;
    end
    // 10万笔场景下不能每拍全表扫描；terminal_done前缀跨过所有已终态uid，
    // 因此由顶层单点检查 terminal_done 前缀。active control topology 必须先请求
    // 两个 worker shutdown；runtime_drain_complete() 收到 exited ack 后才允许 stop。
    if (control_barrier_service != null) begin
        control_barrier_service.service_control_worker_shutdown();
    end
    data.request_global_stop_if_done();
    return data.is_global_stop_requested();
endfunction:all_transactions_terminal_done

function void memblock_main_dispatch_auto_build_main_table_base_sequence::report_unfinished_status();
    if (data == null || data.main_trans_num == 0) begin
        `uvm_info(get_type_name(), "real dispatch smoke timeout before main table was built", UVM_LOW)
        return;
    end
    for (int unsigned uid = 0; uid < data.main_trans_num; uid++) begin
        status_transaction status;

        status = data.get_status(uid);
        if (!status.terminal_done ||
            status.active ||
            status.exception_pending || status.replay_pending ||
            status.redirect_pending || status.flushed ||
            !status.enq || !status.issue_ready ||
            !status.writeback || !status.rob_commit || !status.lsq_deq) begin
            `uvm_info(get_type_name(),
                      $sformatf("unfinished uid=%0d terminal_done=%0d active=%0d enq=%0d issue_ready=%0d tlb=%0d queued_l/s/a=%0d/%0d/%0d disp_l/s/a=%0d/%0d/%0d wb=%0d pass=%0d fault=%0d exception_vec=0x%0h rob_commit=%0d lsq_deq=%0d success=%0d pending exc/replay/redirect=%0d/%0d/%0d flushed=%0d",
                                uid,
                                status.terminal_done,
                                status.active,
                                status.enq,
                                status.issue_ready,
                                status.tlb_mapped,
                                status.queued_load,
                                status.queued_sta,
                                status.queued_std,
                                status.load_dispatched,
                                status.sta_dispatched,
                                status.std_dispatched,
                                status.writeback,
                                status.pass,
                                status.fault,
                                status.exception_vec,
                                status.rob_commit,
                                status.lsq_deq,
                                status.success,
                                status.exception_pending,
                                status.replay_pending,
                                status.redirect_pending,
                                status.flushed),
                      UVM_LOW)
            report_main_transaction(uid);
        end
    end
    `uvm_info(get_type_name(),
              $sformatf("queue/map summary load_q=%0d sta_q=%0d std_q=%0d active_rob=%0d lq=%0d sq=%0d flush=%0d redirect=%0d freeze_ack=%0d",
                        data.load_issue_q.size(),
                        data.sta_issue_q.size(),
                        data.std_issue_q.size(),
                        data.uid_by_active_rob.num(),
                        data.uid_by_lq.num(),
                        data.uid_by_sq.num(),
                        data.flush_in_progress,
                        data.active_redirect.valid,
                        data.issue_freeze_ack),
              UVM_LOW)
    report_hdl_bit("top_tb.U_MEMBLOCK.io_ooo_to_mem_issueLda_0_valid");
    report_hdl_bit("top_tb.U_MEMBLOCK.io_ooo_to_mem_issueLda_0_ready");
    report_hdl_value("top_tb.U_MEMBLOCK.io_ooo_to_mem_issueLda_0_bits_uop_fuOpType");
    report_hdl_value("top_tb.U_MEMBLOCK.io_ooo_to_mem_issueLda_0_bits_src_0");
    report_hdl_value("top_tb.U_MEMBLOCK.io_ooo_to_mem_issueLda_0_bits_uop_imm");
    report_hdl_value("top_tb.U_MEMBLOCK.io_ooo_to_mem_issueLda_0_bits_uop_robIdx_value");
    report_hdl_value("top_tb.U_MEMBLOCK.io_ooo_to_mem_issueLda_0_bits_uop_lqIdx_value");
    report_hdl_value("top_tb.U_MEMBLOCK.io_ooo_to_mem_issueLda_0_bits_uop_sqIdx_value");
    report_hdl_bit("top_tb.U_MEMBLOCK.io_ooo_to_mem_issueLda_1_ready");
    report_hdl_bit("top_tb.U_MEMBLOCK.io_ooo_to_mem_issueLda_2_ready");
    report_hdl_bit("top_tb.U_MEMBLOCK._inner_LoadUnit_0_io_tlb_req_valid");
    report_hdl_value("top_tb.U_MEMBLOCK._inner_LoadUnit_0_io_tlb_req_bits_vaddr");
    report_hdl_bit("top_tb.U_MEMBLOCK._inner_LoadUnit_0_io_dcache_req_valid");
    report_hdl_value("top_tb.U_MEMBLOCK._inner_LoadUnit_0_io_dcache_req_bits_vaddr");
    report_hdl_bit("top_tb.U_MEMBLOCK._inner_LoadUnit_0_io_lqWrite_valid");
    report_hdl_bit("top_tb.U_MEMBLOCK._inner_LoadUnit_0_io_ldout_toRob_valid");
    report_hdl_bit("top_tb.U_MEMBLOCK._inner_LoadUnit_0_io_ldout_toIntRf_valid");
    report_hdl_bit("top_tb.U_MEMBLOCK._inner_dcache_io_lsu_load_0_req_ready");
    report_hdl_bit("top_tb.U_MEMBLOCK._inner_dcache_io_lsu_load_1_req_ready");
    report_hdl_bit("top_tb.U_MEMBLOCK._inner_dcache_io_lsu_load_2_req_ready");
    report_hdl_bit("top_tb.U_MEMBLOCK._inner_dtlb_ld_tlb_ld_io_ptw_req_0_valid");
    report_hdl_bit("top_tb.U_MEMBLOCK._inner_dtlbRepeater_io_ptw_req_0_valid");
    report_hdl_bit("top_tb.U_MEMBLOCK.auto_inner_dcache_client_out_a_ready");
    report_hdl_bit("top_tb.U_MEMBLOCK.auto_inner_dcache_client_out_a_valid");
    report_hdl_bit("top_tb.U_MEMBLOCK._inner_ptw_io_tlb_1_req_0_ready");
    report_hdl_bit("top_tb.U_MEMBLOCK._inner_ptw_io_tlb_1_resp_valid");
    report_hdl_bit("top_tb.U_MEMBLOCK._inner_dtlb_ld_tlb_ld_io_requestor_0_resp_valid");
    report_hdl_bit("top_tb.U_MEMBLOCK._inner_dtlb_ld_tlb_ld_io_requestor_0_resp_bits_miss");
    report_hdl_bit("top_tb.U_MEMBLOCK.inner_vSegmentFlag");
endfunction:report_unfinished_status

function void memblock_main_dispatch_auto_build_main_table_base_sequence::report_main_transaction(input memblock_uid_t uid);
    main_control_transaction tr;

    if (data == null || !data.is_valid_uid(uid) || data.main_table_by_uid[uid] == null) begin
        `uvm_info(get_type_name(),
                  $sformatf("main transaction uid=%0d unavailable", uid),
                  UVM_LOW)
        return;
    end

    tr = data.main_table_by_uid[uid];
    `uvm_info(get_type_name(),
              $sformatf("main uid=%0d op_class=%0d fuType=0x%0h fuOpType=0x%0h src_0=0x%0h imm=0x%0h vaddr=0x%0h rob=%0d:%0d lq=%0d:%0d sq=%0d:%0d send_pri=%0d",
                        uid,
                        tr.op_class,
                        tr.fuType,
                        tr.fuOpType,
                        tr.src_0,
                        tr.imm,
                        tr.vaddr,
                        tr.robIdx_flag,
                        tr.robIdx_value,
                        tr.lqIdx_flag,
                        tr.lqIdx_value,
                        tr.sqIdx_flag,
                        tr.sqIdx_value,
                        tr.send_pri),
              UVM_LOW)
endfunction:report_main_transaction

function void memblock_main_dispatch_auto_build_main_table_base_sequence::report_hdl_bit(input string path);
    uvm_hdl_data_t value;

    if (uvm_hdl_read(path, value)) begin
        `uvm_info(get_type_name(),
                  $sformatf("hdl %s=%0b", path, value[0]),
                  UVM_LOW)
    end else begin
        `uvm_info(get_type_name(),
                  $sformatf("hdl %s unreadable", path),
                  UVM_LOW)
    end
endfunction:report_hdl_bit

function void memblock_main_dispatch_auto_build_main_table_base_sequence::report_hdl_value(input string path);
    uvm_hdl_data_t value;

    if (uvm_hdl_read(path, value)) begin
        `uvm_info(get_type_name(),
                  $sformatf("hdl %s=0x%0h", path, value),
                  UVM_LOW)
    end else begin
        `uvm_info(get_type_name(),
                  $sformatf("hdl %s unreadable", path),
                  UVM_LOW)
    end
endfunction:report_hdl_value

`endif
