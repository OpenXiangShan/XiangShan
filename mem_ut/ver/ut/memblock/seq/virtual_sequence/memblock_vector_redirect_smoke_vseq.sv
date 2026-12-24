`ifndef MEMBLOCK_VECTOR_REDIRECT_SMOKE_VSEQ__SV
`define MEMBLOCK_VECTOR_REDIRECT_SMOKE_VSEQ__SV
// 真实普通redirect→取消记录→原UID重入；不提交ROB，不执行VLS异常专用恢复。
class memblock_vector_redirect_smoke_vseq extends memblock_vector_writeback_smoke_vseq;
    `uvm_object_utils(memblock_vector_redirect_smoke_vseq)
    exception_redirect_replay_handler recovery;
    memblock_redirect_dispatch_base_sequence redirect_seq;
    bit redirect_requested,redirect_done;
    bit wb_epoch_seen[bit [95:0]];
    function new(string name="memblock_vector_redirect_smoke_vseq");super.new(name);endfunction
    virtual function bit include_current();return 0;endfunction
    virtual function bit trigger_ready();
        return data.vec_runtime_table.exists(1) && data.vec_runtime_table[1].uop[0].fire_count!=0;
    endfunction
    virtual function void sample_wb(input bit valid,input memblock_rob_key_t rob,
        input int unsigned idx,input bit [23:0] exceptions,input bit tail_role=0);
        memblock_uid_t uid;
        bit [95:0] key;
        if(!valid) return;
        if(!data.lookup_active_uid_by_rob(rob,uid)) begin
            if(data.vector_old_raw_protected(rob,memblock_sync_pkg::peek_current_dut_global_sample(),memblock_sync_pkg::dispatch_flush_epoch)) return;
            `uvm_fatal("VEC_REDIRECT_SMOKE","physical WB lacks active or protected owner")
        end
        if(data.vec_runtime_table[uid].canceled) return;
        key={uid,data.vec_runtime_table[uid].dynamic_epoch,idx};
        if(tail_role || wb_epoch_seen.exists(key) || exceptions!=0)
            `uvm_fatal("VEC_REDIRECT_SMOKE","unexpected role, duplicate current WB or exception")
        wb_epoch_seen[key]=1;wb_count++;
    endfunction
    virtual task service_execution_events();
        super.service_execution_events();
        // 复用正式主循环的旧owner窗口服务，不能只采集取消快照而无人推进结算阶段。
        data.service_redirect_deleted_owner_window(memblock_sync_pkg::peek_current_dut_global_sample(),
            resource_handler.deferred_ctrl_blocks_deleted_owner_window());
        if(recovery!=null) recovery.advance_active_redirect();
    endtask
    virtual task body();
        memblock_dispatch_base_sequence builder;
        memblock_lsqenq_dispatch_base_sequence enq_seq;
        memblock_vector_issue_dispatch_base_sequence issue_seq;
        memblock_redirect_payload_t redirect;
        int unsigned cycles;
        bit done;
        seq_csr_common::init();require_agent_sqr("LSQ",p_sequencer.lsqenq_sqr);
        require_agent_sqr("vector",p_sequencer.vecissue_sqr);require_agent_sqr("redirect",p_sequencer.redirect_sqr);
        if(!seq_csr_common::get_redirect_seq_en()) `uvm_fatal("VEC_REDIRECT_SMOKE","enable real redirect worker")
        builder=memblock_dispatch_base_sequence::type_id::create("redirect_vector_builder");
        builder.ensure_dispatch_runtime_helpers();data=common_data_transaction::get();
        builder.build_random_main_table(seq_csr_common::get_main_trans_num(),1);builder.init_status_for_main_table(1);
        if(data.main_trans_num!=2) `uvm_fatal("VEC_REDIRECT_SMOKE","ordinary redirect test requires two macros")
        foreach(data.main_table_by_uid[uid]) begin
            main_control_transaction tr;
            tr=data.get_main_transaction(uid);
            if(!lsq_ctrl_model::is_vector_main(tr) || tr.vec_table.static_cfg.v_form==MEMBLOCK_VEC_FORM_FOF ||
               tr.vec_table.static_cfg.v_mode==MEMBLOCK_VEC_MODE_INDEXED_ORDERED)
                `uvm_fatal("VEC_REDIRECT_SMOKE","ordinary recovery fixture uses non-FOF unordered macros")
            target_uops+=tr.vec_table.layout.data_uop_num;
        end
        data.check_main_table_complete();
        if(!uvm_config_db#(virtual vecissue_agent_agent_interface)::get(null,"uvm_test_top.env.u_vecissue_agent_agent*","vif",vec_vif))
            `uvm_fatal("VEC_REDIRECT_SMOKE","missing real issue observation interface")
        recovery=exception_redirect_replay_handler::type_id::create("ordinary_vector_recovery");
        prepare_execution();
        enq_seq=memblock_lsqenq_dispatch_base_sequence::type_id::create("ordinary_redirect_enq");
        issue_seq=memblock_vector_issue_dispatch_base_sequence::type_id::create("ordinary_redirect_issue");
        redirect_seq=memblock_redirect_dispatch_base_sequence::type_id::create("ordinary_redirect_driver");
        fork
            enq_seq.start(p_sequencer.lsqenq_sqr);
            issue_seq.start(p_sequencer.vecissue_sqr);
            begin redirect_seq.start(p_sequencer.redirect_sqr);redirect_done=1;end
        join_none
        cycles=0;
        do begin
            @(negedge vec_vif.clk);cycles++;
            done=trigger_ready();
            if(cycles>1000) `uvm_fatal("VEC_REDIRECT_SMOKE","no selected UID1 real allocation/fire boundary to overlap with redirect")
        end while(!done);
        redirect='{default:'0};redirect.valid=1;redirect.rob_key=data.get_status(0).get_rob_key();
        redirect.level=include_current();redirect.flush_itself=include_current();
        data.request_redirect_flush(redirect);data.push_redirect_drive(redirect);redirect_requested=1;
        `uvm_info("VEC_REDIRECT_REQUEST",$sformatf("ordinary level=%0d at real UID1 allocation/execution boundary",redirect.level),UVM_LOW)
        cycles=0;
        do begin
            @(negedge vec_vif.clk);cycles++;done=1;
            if(data.active_redirect.valid || data.has_pending_redirect_drive() || data.cancel_reconcile_pending() ||
               data.redirect_deleted_owner_window_pending() || data.vector_protected_rob.num()!=0) done=0;
            foreach(data.main_table_by_uid[uid]) begin
                if(!data.vec_runtime_table.exists(uid) || !data.get_status(uid).active) done=0;
                else if(!data.vec_runtime_table[uid].execution_done() ||
                        (!data.vec_runtime_table[uid].is_store && !data.vec_runtime_table[uid].resources_released()) ||
                        data.get_status(uid).dynamic_epoch!=((uid==1 || include_current()) ? 1:0)) done=0;
            end
            if(cycles>5000) `uvm_fatal("VEC_REDIRECT_SMOKE","ordinary vector recovery/reissue did not converge")
        end while(!done);
        foreach(data.vec_runtime_table[uid])
            if(data.get_status(uid).rob_commit || data.get_status(uid).terminal_done || data.get_status(uid).pass)
                `uvm_fatal("VEC_REDIRECT_SMOKE","ordinary redirect fabricated commit/check/terminal")
        enq_seq.kill();issue_seq.kill();
        // 使用原服务显式收尾；这里只验真实恢复重入，不宣称第十章最终回收完成。
        super.finish_execution();
        wait(redirect_done);wait fork;
        `uvm_info("VEC_REDIRECT_RUNTIME_PASS",$sformatf("ordinary level=%0d reissued correct epochs; cancel_matches=%0d",include_current(),data.cancel_reconcile_match_count),UVM_LOW)
    endtask
endclass
class memblock_vector_redirect_self_smoke_vseq extends memblock_vector_redirect_smoke_vseq;
    `uvm_object_utils(memblock_vector_redirect_self_smoke_vseq)
    function new(string name="memblock_vector_redirect_self_smoke_vseq");super.new(name);endfunction
    virtual function bit include_current();return 1;endfunction
endclass
// 部分入队真实边界：UID1首个DATA已launch登记、尚待下一采样确认时请求普通redirect。
class memblock_vector_redirect_partial_smoke_vseq extends memblock_vector_redirect_smoke_vseq;
    `uvm_object_utils(memblock_vector_redirect_partial_smoke_vseq)
    function new(string name="memblock_vector_redirect_partial_smoke_vseq");super.new(name);endfunction
    virtual function bit trigger_ready();
        return data.vec_runtime_table.exists(1) && data.vec_runtime_table[1].uop[0].allocation_valid &&
               !data.vec_runtime_table[1].uop[0].allocation_sampled;
    endfunction
endclass
`endif
