// 独立的首版向量 admission 分支；复用原 sequence/driver/pending-sample 边界。
// 抽象职责：按 slot0 发一个静态 data-uop，launch 登记分配，下一采样边界再路由。
task memblock_lsqenq_dispatch_base_sequence::send_vector_lsqenq_cycle(
    input int unsigned cycle_idx, inout bit has_progress);
    memblock_uid_t uid;
    main_control_transaction main_tr;
    memblock_op_behavior_t b;
    lsqenq_agent_agent_xaction tr;
    memblock_lq_key_t lk;
    memblock_sq_key_t sk;
    int unsigned idx;
    if (pending_sample_valid) begin
        send_idle_lsqenq_boundary(cycle_idx,"vector member sample boundary",has_progress);
        return;
    end
    uid=data.get_next_new_admit_uid(); main_tr=data.get_main_transaction(uid);
    idx=data.get_status(uid).active ? data.vec_runtime_table[uid].enqueued_count : 0;
    // 未被 redirect 覆盖的记录可能在公共 freeze 中已经完成采样但未发布。
    // 解除恢复门控后用原 sample 补发确认，不能重新 launch 或重复扣账。
    if (data.get_status(uid).active && idx < data.vec_runtime_table[uid].data_uop_num &&
        data.vec_runtime_table[uid].uop[idx].allocation_valid &&
        data.vec_runtime_table[uid].uop[idx].allocation_sampled &&
        !admission_blocked_by_flush() && data.vector_runtime_is_live(uid)) begin
        data.sample_vector_allocation(uid,data.vec_runtime_table[uid].dynamic_epoch,idx,
            data.vec_runtime_table[uid].uop[idx].allocation_sample_seq,1);
        has_progress=1;
        send_idle_lsqenq_boundary(cycle_idx,"resume vector sample publication",has_progress);
        return;
    end
    if (lsq_allocating_admission_blocked() || data.control_barrier_blocks_admission(uid) ||
        seq_csr_common::get_enq_per_cycle() == 0 ||
        data.get_status(uid).terminal_done || data.get_status(uid).enq ||
        !lsq_ctrl.can_allocate_vector_member(uid,idx)) begin
        send_idle_lsqenq_boundary(cycle_idx,"vector member admission blocked",has_progress);
        return;
    end
    b=lsq_ctrl_model::derive_vector_behavior(main_tr);
    // 与主线共享真实 D/R/Q 和 source-offer 时序；每次只放一个成员，标量不走此分支。
    if (!lsq_ctrl.shadow_baseline_valid || lsq_ctrl.shadow_source_offer_valid) begin
        send_idle_lsqenq_boundary(cycle_idx,"vector shadow not ready",has_progress);
        return;
    end
    if (!lsq_ctrl.rtl_q_has_valid()) begin
        if (lsq_ctrl.rtl_pipe_empty()) begin
            memblock_uid_t staged_uids[$];
            memblock_op_behavior_t staged_behaviors[$];
            staged_uids.push_back(uid); staged_behaviors.push_back(b);
            if (!lsq_ctrl.stage_dispatch_bundle(staged_uids,staged_behaviors))
                `uvm_fatal("VEC_LSQ", "failed to stage vector member in shared D/R/Q")
        end
        send_idle_lsqenq_boundary(cycle_idx,"vector member D/R/Q advance",has_progress);
        return;
    end
    if (!lsq_ctrl.shadow_q_valid[0] || lsq_ctrl.shadow_q_uid[0]!=uid ||
        lsq_ctrl.shadow_q_is_atomic[0])
        `uvm_fatal("VEC_LSQ", "vector member lost shared Q lane0 identity")
    for (int lane=1;lane<MEMBLOCK_DUT_LSQ_ENQ_SLOT_NUM;lane++)
        if (lsq_ctrl.shadow_q_valid[lane])
            `uvm_fatal("VEC_LSQ", "vector member cannot share Q bundle with another request")
    if (!lsq_ctrl.rtl_admission_ready() || lsq_ctrl.shadow_iq_recompute_hold ||
        (b.uses_lq && lsq_ctrl.shadow_lq_credit<=lsq_ctrl.shadow_conserve_flow_total[0]) ||
        (b.uses_sq && lsq_ctrl.shadow_sq_credit<=lsq_ctrl.shadow_conserve_flow_total[0])) begin
        // 中文注释：只在显式DEBUG开启时格式化，直接记录实际OR分支及当前shadow；不参与admission决定。
        if(uvm_report_enabled(UVM_DEBUG,UVM_INFO,"VEC_PARTIAL_WAIT_EVIDENCE")) begin
            bit diagnostic_runtime_valid;
            int unsigned diagnostic_epoch,diagnostic_enqueued,diagnostic_routed;
            diagnostic_runtime_valid=data.vec_runtime_table.exists(uid) && data.vec_runtime_table[uid]!=null;
            diagnostic_epoch=0;diagnostic_enqueued=0;diagnostic_routed=0;
            if(diagnostic_runtime_valid) begin
                diagnostic_epoch=data.vec_runtime_table[uid].dynamic_epoch;
                diagnostic_enqueued=data.vec_runtime_table[uid].enqueued_count;
                diagnostic_routed=data.vec_runtime_table[uid].routed_count;
            end
        `uvm_info("VEC_PARTIAL_WAIT_EVIDENCE",$sformatf("LSQ_CREDIT uid=%0d epoch=%0d idx=%0d need=%0d sample=%0d shadow_sample=%0d reset=%0d/%0d baseline=%0b ready=%0b iqhold=%0b reasons=%0b/%0b/%0b/%0b credit=%0d/%0d free=%0d/%0d conserve=%p enq=%p shadow_enq=%p head=%p sq_enq=%p shadow_sq_enq=%p pending_sample=%0b runtime_valid=%0b enqueued=%0d routed=%0d Dvalid=%p Rvalid=%p Qvalid=%p Duid=%p Ruid=%p Quid=%p Dload=%p Rload=%p Qload=%p Dstore=%p Rstore=%p Qstore=%p Datomic=%p Ratomic=%p Qatomic=%p source_valid=%0b source_alloc_nonzero=%0b source_fire=%0h source_target=%0d source_alloc=%0d/%0d",
            uid,diagnostic_epoch,idx,b.num_ls_elem,
            memblock_sync_pkg::peek_current_dut_global_sample(),lsq_ctrl.shadow_last_sample_seq,
            memblock_sync_pkg::control_reset_epoch,lsq_ctrl.shadow_control_reset_epoch,
            lsq_ctrl.shadow_baseline_valid,lsq_ctrl.rtl_admission_ready(),lsq_ctrl.shadow_iq_recompute_hold,
            !lsq_ctrl.rtl_admission_ready(),lsq_ctrl.shadow_iq_recompute_hold,
            (b.uses_lq && lsq_ctrl.shadow_lq_credit<=lsq_ctrl.shadow_conserve_flow_total[0]),
            (b.uses_sq && lsq_ctrl.shadow_sq_credit<=lsq_ctrl.shadow_conserve_flow_total[0]),
            lsq_ctrl.shadow_lq_credit,lsq_ctrl.shadow_sq_credit,lsq_ctrl.lq_free_count,lsq_ctrl.sq_free_count,
            lsq_ctrl.shadow_conserve_flow_total,lsq_ctrl.lq_enq_ptr,lsq_ctrl.shadow_lq_enq_ptr,lsq_ctrl.lq_deq_ptr,
            lsq_ctrl.sq_enq_ptr,lsq_ctrl.shadow_sq_enq_ptr,pending_sample_valid,diagnostic_runtime_valid,
            diagnostic_enqueued,diagnostic_routed,
            lsq_ctrl.shadow_d_valid,lsq_ctrl.shadow_r_valid,lsq_ctrl.shadow_q_valid,
            lsq_ctrl.shadow_d_uid,lsq_ctrl.shadow_r_uid,lsq_ctrl.shadow_q_uid,
            lsq_ctrl.shadow_d_is_load,lsq_ctrl.shadow_r_is_load,lsq_ctrl.shadow_q_is_load,
            lsq_ctrl.shadow_d_is_store,lsq_ctrl.shadow_r_is_store,lsq_ctrl.shadow_q_is_store,
            lsq_ctrl.shadow_d_is_atomic,lsq_ctrl.shadow_r_is_atomic,lsq_ctrl.shadow_q_is_atomic,
            lsq_ctrl.shadow_source_offer_valid,lsq_ctrl.shadow_source_need_alloc_nonzero,
            lsq_ctrl.shadow_source_fire_mask,lsq_ctrl.shadow_source_target_sample_seq,
            lsq_ctrl.shadow_source_lq_alloc,lsq_ctrl.shadow_source_sq_alloc),UVM_DEBUG)
        end
        send_idle_lsqenq_boundary(cycle_idx,"vector member registered credit",has_progress);
        return;
    end
    lsq_ctrl.preview_allocate(b,lk,sk);
    if (lk!=lsq_ctrl.shadow_lq_enq_ptr || sk!=lsq_ctrl.shadow_sq_enq_ptr)
        `uvm_fatal("VEC_LSQ", "vector software and source pointers diverged before launch")
    tr=lsqenq_agent_agent_xaction::type_id::create($sformatf("vector_lsqenq_%0d",cycle_idx));
    clear_lsqenq_xaction(tr);
    tr.memblock_dispatch_wait_can_accept=0; tr.memblock_dispatch_ready_timeout=0;
    tr.memblock_dispatch_aborted_by_redirect=0; tr.memblock_dispatch_request_launched=0;
    tr.memblock_dispatch_flush_epoch=memblock_sync_pkg::dispatch_flush_epoch;
    tr.pre_pkt_gap=0; tr.post_pkt_gap=0;
    assign_lsqenq_slot(tr,0,main_tr,b,lk,sk);
    configure_source_offer_metadata(tr, 'd1, 1,
        b.uses_lq ? b.num_ls_elem : 0, b.uses_sq ? b.num_ls_elem : 0,
        "vector member launch");
    start_item(tr); finish_item(tr);
    if (!tr.memblock_dispatch_request_launched) begin
        if (!tr.memblock_dispatch_aborted_by_redirect)
            `uvm_fatal("VEC_LSQ", "vector request returned without launch or redirect abort")
        return;
    end
    if (tr.memblock_dispatch_aborted_by_redirect)
        `uvm_fatal("VEC_LSQ", "vector request cannot launch and abort simultaneously")
    if (!tr.memblock_source_offer_published || tr.memblock_source_offer_target_sample_seq==0 ||
        tr.memblock_source_offer_dut_sample_seq!=tr.memblock_source_offer_target_sample_seq+1)
        `uvm_fatal("VEC_LSQ", "vector launch lacks exact driver source/DUT sample binding")
    lsq_ctrl.commit_vector_launch(uid,idx,lk,sk,tr.memblock_source_offer_dut_sample_seq);
    vector_sample_item.uid=uid;
    vector_sample_item.dynamic_epoch=data.get_status(uid).dynamic_epoch;
    vector_sample_item.vuopIdx=idx;
    vector_sample_pending=1; pending_sample_valid=1;
    pending_sample_flush_epoch=tr.memblock_dispatch_flush_epoch;
    pending_sample_launch_cycle=memblock_sync_pkg::get_dispatch_service_cycle();
    pending_sample_target_sample_seq=tr.memblock_source_offer_dut_sample_seq;
    pending_sample_control_reset_epoch=memblock_sync_pkg::control_reset_epoch;
    pending_sample_shadow_generation=lsq_ctrl.shadow_baseline_generation;
    publish_sequence_local_state();
    has_progress=1;
endtask
