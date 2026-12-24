`ifndef MEMBLOCK_VECTOR_RM_REDIRECT_COMPARE_VSEQ_SV
`define MEMBLOCK_VECTOR_RM_REDIRECT_COMPARE_VSEQ_SV

class memblock_vector_rm_redirect_compare_main extends memblock_main_dispatch_auto_build_main_table_base_sequence;
    `uvm_object_utils(memblock_vector_rm_redirect_compare_main)
    function new(string name="memblock_vector_rm_redirect_compare_main"); super.new(name); endfunction

    virtual task build_main_table();
        main_control_transaction tr;
        ensure_dispatch_runtime_helpers();
        clear_manual_main_table();
        tr=main_control_transaction::type_id::create("redirect_rm_vector_load");
        tr.uid=0;
        tr.robIdx_value=MEMBLOCK_ROB_VALUE_W'(0);
        tr.op_class=MEMBLOCK_OP_CLASS_V_LOAD;
        tr.src_0=64'h8000_4000;
        tr.imm=0;
        tr.update_vaddr();
        tr.vec_table=memblock_vector_table::type_id::create("redirect_rm_vector_table");
        tr.vec_table.static_cfg.v_form=MEMBLOCK_VEC_FORM_NORMAL;
        tr.vec_table.static_cfg.v_mode=MEMBLOCK_VEC_MODE_UNIT_STRIDE;
        tr.vec_table.static_cfg.vsew=2;
        tr.vec_table.static_cfg.veew=2;
        tr.vec_table.static_cfg.vlmul=0;
        tr.vec_table.static_cfg.vl=4;
        tr.vec_table.static_cfg.vm=1;
        tr.vec_table.static_cfg.src_mask='1;
        if (!memblock_vector_table::derive_shape(tr.vec_table.static_cfg,
            tr.vec_table.static_cfg.v_form,tr.vec_table.static_cfg.v_mode,tr.vec_table.layout))
            `uvm_fatal("VEC_RM_REDIRECT", "redirect Load shape is invalid")
        memblock_vector_static_builder::build_uops(tr,seq_csr_common::get_vector_gen_cfg());
        foreach (tr.vec_table.uop[i]) tr.vec_table.uop[i].src2=128'h5a5a_5a5a_5a5a_5a5a_5a5a_5a5a_5a5a_5a5a;
        set_manual_main_transaction(0,tr);
        import_manual_main_table();
        check_main_table_control_policy("memblock_vector_rm_redirect_compare");
        if (memblock_sync_pkg::uses_control_barrier_topology())
            control_barrier_service.initialize_control_runtime_bootstrap();
    endtask
endclass

class memblock_vector_rm_redirect_compare_vseq extends memblock_vector_rm_result_stage_vseq;
    `uvm_object_utils(memblock_vector_rm_redirect_compare_vseq)
    common_data_transaction data;
    virtual vecissue_agent_agent_interface vec_vif;
    int unsigned redirect_cancel_baseline;
    bit dispatch_complete;

    function new(string name="memblock_vector_rm_redirect_compare_vseq"); super.new(name); endfunction

    virtual function bit uses_production_comparison(); return 1; endfunction

    virtual function void prepare_memory_stage(input memblock_vector_rm rm);
        rm.enable_comparison();
    endfunction

    virtual task start_main_dispatch_sequence();
        memblock_vector_rm_redirect_compare_main main_seq;
        `uvm_do_on(main_seq,p_sequencer)
    endtask

    virtual task body();
        memblock_vector_rm rm;
        memblock_vector_rm::progress_view_t progress;
        memblock_vector_rm::result_progress_t result_progress;
        memblock_vector_rm::task_view_t item;
        memblock_redirect_payload_t redirect;
        int unsigned redirect_intent_id;
        int unsigned cycles;
        bit redirected;

        require_virtual_sqr();
        data=common_data_transaction::get();
        require_stage($cast(rm,uvm_top.find("uvm_test_top.env.vector_rm")),"production vector RM missing");
        dispatch_complete=0;
        fork
            begin : run_formal_dispatch
                super.body();
                dispatch_complete=1;
                `uvm_info("VEC_RM_REDIRECT_DISPATCH_COMPLETE", "formal dispatch and RM body returned", UVM_NONE)
            end
        join_none

        if (!uvm_config_db#(virtual vecissue_agent_agent_interface)::get(null,
            "uvm_test_top.env.u_vecissue_agent_agent*","vif",vec_vif))
            `uvm_fatal("VEC_RM_REDIRECT", "missing vector issue interface")
        wait(data.main_table_ready);
        if (data.main_trans_num!=1) `uvm_fatal("VEC_RM_REDIRECT", "directed table must contain one macro")
        cycles=0;
        do begin
            @(negedge vec_vif.clk);
            cycles++;
            redirected=data.vec_runtime_table.exists(0) && data.vec_runtime_table[0].uop[0].fire_count!=0;
            if (cycles>2000) `uvm_fatal("VEC_RM_REDIRECT", "old epoch never reached a real vector fire")
        end while(!redirected);
        if (data.get_status(0).dynamic_epoch!=0 || data.get_status(0).rob_commit ||
            data.get_status(0).terminal_done)
            `uvm_fatal("VEC_RM_REDIRECT", "old epoch committed before directed cancellation")
        redirect_cancel_baseline=data.cancel_reconcile_match_count;
        redirect='0;
        redirect.valid=1;
        redirect.rob_key=data.get_status(0).get_rob_key();
        redirect.level=1;
        redirect.flush_itself=1;
        if (!data.submit_redirect_intent(0,redirect,redirect_intent_id) || redirect_intent_id==0)
            `uvm_fatal("VEC_RM_REDIRECT", "could not publish redirect through backend intent protocol")
        `uvm_info("VEC_RM_REDIRECT_REQUEST",$sformatf("uid=0 epoch=%0d intent=%0d self-flush at real fire",
            data.get_status(0).dynamic_epoch,redirect_intent_id),UVM_NONE)
        cycles=0;
        do begin
            #1ns;
            cycles++;
            redirected=data.get_status(0).dynamic_epoch==1 &&
                data.cancel_reconcile_match_count>redirect_cancel_baseline;
            if (cycles>20000) `uvm_fatal("VEC_RM_REDIRECT", $sformatf(
                "redirect did not cancel/reenter UID0: epoch=%0d cancel_matches=%0d baseline=%0d active=%0b backend_reserved=%0b frame=%0b",
                data.get_status(0).dynamic_epoch,data.cancel_reconcile_match_count,
                redirect_cancel_baseline,data.active_redirect.valid,data.backend_redirect_reserved,
                data.backend_frame!=null))
        end while(!redirected);
        `uvm_info("VEC_RM_REDIRECT_REENTERED",$sformatf("uid=0 epoch=%0d cancel_matches=%0d",
            data.get_status(0).dynamic_epoch,data.cancel_reconcile_match_count),UVM_NONE)
        if (!data.consume_redirect_intent_accepted(redirect_intent_id))
            `uvm_fatal("VEC_RM_REDIRECT", "accepted backend redirect intent was not owned by this test")
        cycles=0;
        while(!dispatch_complete) begin
            #1ns;
            cycles++;
            if (cycles>100000) begin
                progress=rm.read_progress();
                result_progress=rm.read_result_progress();
                `uvm_fatal("VEC_RM_REDIRECT", $sformatf(
                    "dispatch/RM did not finish: epoch=%0d active/commit/terminal=%0b/%0b/%0b tx_done=%0b drain=%0b frame=%0b vector_runtime/context=%0d/%0d rob/lq/sq=%0d/%0d/%0d issue=%0d/%0d/%0d cancel/intent=%0d/%0d event=%0d rm_commit/terminal/retained/errors=%0d/%0d/%0d/%0d result_consumed=%0d",
                    data.get_status(0).dynamic_epoch,data.get_status(0).active,data.get_status(0).rob_commit,
                    data.get_status(0).terminal_done,data.transaction_done(),data.runtime_drain_complete(),
                    data.backend_frame!=null,data.vec_runtime_table.num(),data.vector_access_context_by_instance.num(),
                    data.uid_by_active_rob.num(),data.uid_by_lq.num(),data.uid_by_sq.num(),
                    data.load_issue_q.size(),data.sta_issue_q.size(),data.std_issue_q.size(),
                    data.cancel_record_q.size(),data.accepted_redirect_intent_by_id.num(),data.exception_event_q.size(),
                    progress.commit_count,progress.terminal_count,progress.retained_count,progress.lifecycle_error_count,
                    result_progress.consumed))
            end
        end

        require_stage(data.get_status(0).dynamic_epoch==1 && data.get_status(0).terminal_done &&
            data.get_status(0).rob_commit,"reentered epoch did not reach formal commit and terminal");
        progress=rm.read_progress();
        require_stage(progress.canceled_count>=1 && progress.reentered_count==1 && progress.commit_count==1 &&
            progress.terminal_count==1 && progress.lifecycle_error_count==0,
            "RM lifecycle counts include a stale/duplicate epoch or an error");
        require_stage(rm.read_task(0,item) && item.instance.dynamic_epoch==1 && item.terminal && item.released,
            "formal RM comparison did not consume only the reentered instance");
        result_progress=rm.read_result_progress();
        require_stage(result_progress.loads==1 && result_progress.stores==0 && result_progress.consumed==1,
            "redirected macro was not compared exactly once as a Load");
        `uvm_info("VEC_RM_REDIRECT_COMPARE_PASS",$sformatf(
            "uid=0 epoch=%0d canceled=%0d reentered=%0d committed=%0d terminal=%0d compared=%0d",
            item.instance.dynamic_epoch,progress.canceled_count,progress.reentered_count,
            progress.commit_count,progress.terminal_count,result_progress.consumed),UVM_NONE)
    endtask
endclass

`endif
