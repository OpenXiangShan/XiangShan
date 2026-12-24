`ifndef MEMBLOCK_VECTOR_WRITEBACK_SMOKE_VSEQ__SV
`define MEMBLOCK_VECTOR_WRITEBACK_SMOKE_VSEQ__SV
// 抽象职责：复用真实输入与翻译/Cache服务场景，启用正式monitor→adapter→handler→runtime链。
// 验收终点是DATA状态和真实LQ资源释放，不标ROB提交/最终终态，也不运行RM。
class memblock_vector_writeback_smoke_vseq extends memblock_vector_service_smoke_vseq;
    `uvm_object_utils(memblock_vector_writeback_smoke_vseq)
    dispatch_monitor_batch_handler semantic_batch;
    lsq_commit_handler resource_handler;
    function new(string name="memblock_vector_writeback_smoke_vseq"); super.new(name); endfunction
    virtual function bit supports_ordered_multi(); return 1; endfunction
    virtual function bit supports_fof(); return 1; endfunction
    virtual function bit allows_replay_observation(); return 1; endfunction
    virtual function bit allows_store_execution(); return 1; endfunction

    // 真实DATA已发完后继续运行worker，等待FOF独立TAIL或store真实replay，不伪造提交授权。
    virtual task finish_issue_roles();
        int unsigned cycles;
        bit done;
        do begin
            @(negedge vec_vif.clk); done=1; cycles++;
            foreach(data.vec_runtime_table[uid]) begin
                memblock_vector_runtime rt;
                rt=data.vec_runtime_table[uid];
                if(rt.outstanding_count!=0 || rt.written_back_count+rt.fault_count!=rt.data_uop_num ||
                   rt.replay_pending_count!=0 || (rt.is_fof && rt.fault_count==0 && !rt.fof_tail_written_back)) done=0;
            end
            if(cycles>5000) `uvm_fatal("VEC_WB_SMOKE","real DATA/TAIL/feedback execution did not converge")
        end while(!done);
    endtask

    virtual function void audit_accepted_member(input memblock_vector_runtime rt,input int unsigned idx);
        if(!rt.uop[idx].allocation_sampled || rt.uop[idx].fire_count!=1 ||
           (!rt.uop[idx].issue_accepted && !rt.uop[idx].written_back && !rt.uop[idx].fault))
            `uvm_fatal("VEC_WB_SMOKE","accepted member lost its real execution history")
    endfunction

    virtual task service_execution_events();
        memblock_wb_event_t events[$];
        memblock_sync_pkg::dispatch_raw_ctrl_t controls[$];
        longint unsigned cycle;
        bit cycle_valid;
        if(semantic_batch==null) begin
            semantic_batch=dispatch_monitor_batch_handler::type_id::create("real_vector_semantic_batch");
            resource_handler=lsq_commit_handler::get();
            resource_handler.bind_lsq_ctrl(lsq_ctrl_model::get());
            adapter.bind_commit_handler(resource_handler);
        end
        adapter.drain_lsq_timing_sidebands();
        adapter.collect_writeback_events_batch(events,cycle,cycle_valid);
        adapter.collect_ctrl_redirect_events_batch(events,controls,cycle,cycle_valid);
        semantic_batch.process_monitor_event_batch(events);
        adapter.apply_deferred_ctrl_updates_batch(controls);
    endtask

    virtual task finish_execution();
        int unsigned cycles;
        bit settled;
        // 只读取生产状态等待真实WB及deq，绝不通过构造事件补齐成员或容量。
        do begin
            @(negedge vec_vif.clk); settled=1; cycles++;
            foreach(data.vec_runtime_table[uid]) begin
                memblock_vector_runtime rt;
                rt=data.vec_runtime_table[uid];
                if(rt.outstanding_count!=0 || rt.written_back_count+rt.fault_count!=rt.data_uop_num ||
                   (!rt.is_store && !rt.resources_released())) settled=0;
            end
            if(cycles>5000) `uvm_fatal("VEC_WB_SMOKE","real WB/runtime/LQ release did not converge")
        end while(!settled);
        foreach(data.vec_runtime_table[uid]) begin
            memblock_vector_runtime rt;
            status_transaction status;
            rt=data.vec_runtime_table[uid]; status=data.get_status(uid);
            foreach(rt.uop[i]) begin
                if(!rt.uop[i].wb_snapshot.valid || !rt.uop[i].terminal ||
                   rt.uop[i].wb_snapshot.exception_vec!=rt.uop[i].exception_vec)
                    `uvm_fatal("VEC_WB_SMOKE","member state does not retain its actual WB payload")
            end
            if((!rt.is_store && !status.lsq_deq) || status.rob_commit || status.terminal_done || status.pass ||
               status.issue_killed || status.fault!=(rt.fault_count!=0))
                `uvm_fatal("VEC_WB_SMOKE","execution/exception/resource state crossed the unreviewed retirement boundary")
            if(rt.is_fof && rt.fault_count==0 &&
               (!rt.fof_tail_written_back || !rt.fof_tail_fire_seen || !tail_seen.exists(uid) ||
                rt.fof_final_vl!=rt.fof_tail_wb_snapshot.vl))
                `uvm_fatal("VEC_WB_SMOKE","FOF did not retain actual independent tail result")
            if(rt.is_store)
                `uvm_info("VEC_STORE_BOUNDARY","store execution/feedback only; SQ drain/head authorization awaits chapter 10",UVM_LOW)
            `uvm_info("VEC_WB_RUNTIME",$sformatf("uid=%0d DATA=%0d WB=%0d faults=%0d released=%0d expected=%0d execution_done=%0d pass=%0d rob_commit=%0d terminal=%0d",
                uid,rt.data_uop_num,rt.written_back_count,rt.fault_count,rt.released_count,
                rt.data_uop_num*rt.range_size,rt.execution_done(),status.pass,status.rob_commit,status.terminal_done),UVM_LOW)
        end
        if(lsq_ctrl_model::get().lq_free_count!=MEMBLOCK_LQ_SIZE || data.vec_range_owner_by_lq.num()!=0)
            `uvm_fatal("VEC_WB_SMOKE","true LQ dequeue left occupied entries")
        super.finish_execution();
        `uvm_info("VEC_WB_RUNTIME_PASS","real WB and LQ events reached production state; ROB/RM/final retirement not claimed",UVM_LOW)
    endtask
endclass
`endif
