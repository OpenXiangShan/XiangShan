`ifndef MEMBLOCK_VECTOR_RM_CLOSEOUT_VSEQ_SV
`define MEMBLOCK_VECTOR_RM_CLOSEOUT_VSEQ_SV

class memblock_vector_rm_closeout_main extends memblock_vector_actual_directed_main;
    `uvm_object_utils(memblock_vector_rm_closeout_main)
    bit redirect_case;

    function new(string name="memblock_vector_rm_closeout_main"); super.new(name); endfunction

    virtual task build_main_table();
        main_control_transaction tr;
        ensure_dispatch_runtime_helpers();
        clear_manual_main_table();
        if (redirect_case) begin
            set_manual_main_transaction(0,make_vector(0,0,1,64'h8000_4000,8'h33,
                MEMBLOCK_VEC_FORM_NORMAL,8,3'd1));
            set_manual_main_transaction(1,make_vector(1,1,1,64'h8000_8000,8'h72,
                MEMBLOCK_VEC_FORM_NORMAL,4,3'd0));
        end else begin
            // 先访问暖线。后续 indexed LOAD 的 DATA0 读冷线，DATA1 读同一暖线并包含重复索引。
            set_manual_main_transaction(0,make_vector(0,0,1,64'h8000_4200,8'h33,
                MEMBLOCK_VEC_FORM_NORMAL,4,3'd0));
            tr=make_vector(1,0,1,64'h8000_4000,8'h66,MEMBLOCK_VEC_FORM_NORMAL,8,3'd1,
                MEMBLOCK_VEC_MODE_INDEXED_UNORDERED);
            tr.vec_table.uop[0].indexedSrc1={32'h10c,32'h108,32'h104,32'h100};
            tr.vec_table.uop[1].indexedSrc1={32'h204,32'h200,32'h204,32'h200};
            set_manual_main_transaction(1,tr);
            // 三个不同的冷页，正负步长给每个元素不同地址；零步长同址写相同值。
            for (int uid=2; uid<=4; uid++) begin
                tr=make_vector(memblock_uid_t'(uid),1,1,
                    64'h8000_4040+64'(uid)*64'h2000,8'(8'h50+uid),
                    MEMBLOCK_VEC_FORM_NORMAL,4,3'd0,MEMBLOCK_VEC_MODE_STRIDED);
                tr.vec_table.static_cfg.stride=uid==2 ? 64'sd8 : uid==3 ? -64'sd8 : 64'sd0;
                set_manual_main_transaction(memblock_uid_t'(uid),tr);
            end
        end
        import_manual_main_table();
        check_main_table_control_policy("memblock_vector_rm_closeout");
        if (memblock_sync_pkg::uses_control_barrier_topology())
            control_barrier_service.initialize_control_runtime_bootstrap();
    endtask
endclass

// 专项只在正式比较消费证据时读取一次快照；仍由父类唯一负责比较、释放和推进。
class memblock_vector_rm_closeout_observer extends memblock_vector_rm;
    `uvm_component_utils(memblock_vector_rm_closeout_observer)
    typedef struct packed {
        bit valid, normal, multiple_data;
        int unsigned epoch, replay_count, fires, store_bytes;
        longint unsigned data0_wb, data1_wb;
    } observed_t;
    observed_t evidence[memblock_uid_t];

    function new(string name,uvm_component parent); super.new(name,parent); endfunction

    virtual function bit release_retained(input memblock_rm_readonly_api::vector_instance_view_t instance);
        actual_result_t actual;
        comparison_progress_t compared;
        observed_t item;
        if (evidence.exists(instance.uid) || !read_actual_result(instance,actual) ||
            actual.path_capture_lost)
            `uvm_fatal("VEC_RM_CLOSEOUT","duplicate comparison or missing actual evidence")
        compared=read_comparison_progress();
        if (compared.checked != evidence.num()+1)
            `uvm_fatal("VEC_RM_CLOSEOUT","release did not follow exactly one formal comparison")
        item='0;
        item.valid=1;
        item.normal=actual.terminal.success && !actual.terminal.fault && !actual.terminal.canceled;
        item.epoch=instance.dynamic_epoch;
        foreach (actual.terminal.uops[u]) begin
            if (!actual.terminal.uops[u].wb_snapshot.valid ||
                actual.terminal.uops[u].wb_snapshot.exception_vec!=0 ||
                actual.terminal.uops[u].fire_count!=actual.terminal.uops[u].replay_seq+1)
                `uvm_fatal("VEC_RM_CLOSEOUT","DATA proof lacks final WB or matching real ISSUE/REPLAY count")
            item.replay_count+=actual.terminal.uops[u].replay_seq;
            item.fires+=actual.terminal.uops[u].fire_count;
        end
        if (actual.terminal.uops.size()==2) begin
            item.multiple_data=1;
            item.data0_wb=actual.terminal.uops[0].wb_snapshot.sample_seq;
            item.data1_wb=actual.terminal.uops[1].wb_snapshot.sample_seq;
        end
        foreach (actual.events[i])
            if (actual.events[i].raw.kind==cmo_path_agent_dec::CMO_PATH_SQ_SBUFFER &&
                actual.events[i].raw.qual[1]===1'b1)
                item.store_bytes+=$countones(actual.events[i].raw.mask);
        evidence[instance.uid]=item;
        return super.release_retained(instance);
    endfunction
endclass

class memblock_vector_rm_closeout_vseq extends memblock_vector_rm_result_stage_vseq;
    `uvm_object_utils(memblock_vector_rm_closeout_vseq)
    function new(string name="memblock_vector_rm_closeout_vseq"); super.new(name); endfunction
    virtual function bit is_redirect_case(); return 0; endfunction
    virtual function bit uses_production_comparison(); return 1; endfunction

    virtual task start_main_dispatch_sequence();
        memblock_vector_rm_closeout_main main_seq;
        main_seq=memblock_vector_rm_closeout_main::type_id::create("closeout_main");
        main_seq.redirect_case=is_redirect_case();
        main_seq.start(p_sequencer,this);
    endtask

    virtual task body();
        common_data_transaction data;
        memblock_vector_rm_closeout_observer rm;
        memblock_vector_rm::comparison_progress_t compared;
        memblock_vector_rm::progress_view_t progress;
        int unsigned replays, fires;
        require_virtual_sqr();
        data=common_data_transaction::get();
        require_stage($cast(rm,uvm_top.find("uvm_test_top.env.vector_rm")),"closeout RM observer missing");
        fork
            super.body();
            if (is_redirect_case()) exercise_flush_after(data);
        join
        progress=rm.read_progress();
        compared=rm.read_comparison_progress();
        require_stage(compared.checked==rm.evidence.num() && compared.checked==data.main_trans_num &&
            compared.failed==0 && compared.incomplete==0 && compared.faults==0 &&
            progress.commit_count==compared.checked && progress.terminal_count==compared.checked &&
            progress.retained_count==0 && progress.lifecycle_error_count==0,
            "formal compare/terminal/consumption counts do not match");
        foreach (rm.evidence[uid])
            require_stage(rm.evidence[uid].normal,"compared instance was not a true normal terminal");
        if (is_redirect_case()) begin
            require_stage(compared.loads==1 && compared.stores==1 &&
                progress.canceled_count==1 && progress.reentered_count==1 &&
                rm.evidence[0].epoch==0 && rm.evidence[1].epoch==1 && rm.evidence[1].store_bytes==16,
                "flush-after did not retain the target or younger Store did not write exactly once");
            `uvm_info("VEC_RM_FLUSH_AFTER_PASS","target_uid=0 epoch=0 younger_store_uid=1 epoch=1 canceled=1 compared=2 new_store_bytes=16",UVM_NONE)
        end else begin
            require_stage(compared.loads==2 && compared.stores==3 &&
                progress.canceled_count==0 && progress.reentered_count==0,
                "ordinary replay must not cancel or reenter");
            for (int uid=2; uid<=4; uid++) begin
                require_stage(rm.evidence[uid].epoch==0 && rm.evidence[uid].store_bytes==16,
                    $sformatf("stride Store uid=%0d epoch or actual byte count is wrong",uid));
                replays+=rm.evidence[uid].replay_count;
                fires+=rm.evidence[uid].fires;
            end
            require_stage(replays!=0 && fires==3+replays,"no real ordinary Store replay reached comparison");
            require_stage(rm.evidence[1].multiple_data && rm.evidence[1].data1_wb!=0 &&
                rm.evidence[1].data1_wb<rm.evidence[1].data0_wb,
                $sformatf("did not hit reverse DATA WB: DATA0=%0d DATA1=%0d",
                    rm.evidence[1].data0_wb,rm.evidence[1].data1_wb));
            `uvm_info("VEC_RM_REPLAY_ORDER_PASS",$sformatf(
                "store_replays=%0d store_fires=%0d epoch=0 compared=5 indexed_uid=1 DATA0_WB=%0d DATA1_WB=%0d stride=8/-8/0 repeated_index=1",
                replays,fires,rm.evidence[1].data0_wb,rm.evidence[1].data1_wb),UVM_NONE)
        end
    endtask

    task exercise_flush_after(input common_data_transaction data);
        virtual vecissue_agent_agent_interface vif;
        memblock_redirect_payload_t redirect;
        int unsigned intent_id, cancel_baseline;
        require_stage(uvm_config_db#(virtual vecissue_agent_agent_interface)::get(null,
            "uvm_test_top.env.u_vecissue_agent_agent*","vif",vif),"missing clock for directed redirect");
        wait(data.main_table_ready);
        do @(negedge vif.clk);
        while (!data.vec_runtime_table.exists(1) || data.vec_runtime_table[1].uop[0].fire_count==0);
        require_stage(data.get_status(0).active && !data.get_status(0).rob_commit &&
            !data.get_status(1).rob_commit && data.get_status(1).dynamic_epoch==0,
            "redirect trigger must overlap the original uncommitted target and younger Store");
        cancel_baseline=data.cancel_reconcile_match_count;
        redirect='0;
        redirect.valid=1;
        redirect.rob_key=data.get_status(0).get_rob_key();
        require_stage(data.submit_redirect_intent(0,redirect,intent_id) && intent_id!=0,
            "could not submit real flush-after through the backend");
        `uvm_info("VEC_RM_FLUSH_AFTER_REQUEST","target_uid=0 younger_store_uid=1 epoch=0 at real Store fire",UVM_NONE)
        do @(negedge vif.clk);
        while (data.get_status(1).dynamic_epoch!=1 ||
               data.cancel_reconcile_match_count<=cancel_baseline);
        require_stage(data.get_status(0).dynamic_epoch==0 &&
            data.consume_redirect_intent_accepted(intent_id),"flush-after did not have the expected real scope");
    endtask
endclass

class memblock_vector_rm_flush_after_vseq extends memblock_vector_rm_closeout_vseq;
    `uvm_object_utils(memblock_vector_rm_flush_after_vseq)
    function new(string name="memblock_vector_rm_flush_after_vseq"); super.new(name); endfunction
    virtual function bit is_redirect_case(); return 1; endfunction
endclass

`endif
