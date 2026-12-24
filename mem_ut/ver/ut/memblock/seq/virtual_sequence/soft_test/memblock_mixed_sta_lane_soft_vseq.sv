`ifndef MEMBLOCK_MIXED_STA_LANE_SOFT_VSEQ__SV
`define MEMBLOCK_MIXED_STA_LANE_SOFT_VSEQ__SV
// 抽象职责：只在独立软件场景构造候选并验证生产映射，不驱动DUT或模拟其接受。
class soft_test_mixed_sta_lane_sequence extends soft_test_memblock_dispatch_smoke_sequence;
    `uvm_object_utils(soft_test_mixed_sta_lane_sequence)
    int unsigned checks;
    function new(string name="soft_test_mixed_sta_lane_sequence");super.new(name);endfunction
    function void require(input bit condition,input string message);
        checks++;
        if(!condition) `uvm_fatal("MIXED_STA_SOFT",message)
    endfunction
    virtual task build_directed_main_table();
        clear_manual_main_table();
        set_manual_main_transaction(0,make_directed_transaction("lane_store0",MEMBLOCK_OP_CLASS_STORE,0,64'h80001000));
        set_manual_main_transaction(1,make_directed_transaction("lane_store1",MEMBLOCK_OP_CLASS_STORE,1,64'h80002000));
        import_manual_main_table();
    endtask
    // 抽象职责：人工服务时钟只在无时间推进函数内暂借，检查迁移不续期后恢复。
    function void guard_checks(input memblock_issue_q_item_t candidate);
        memblock_mixed_issue_dispatch_base_sequence policy;
        mixed_issue_wait_expected_fatal catcher;
        lintsissue_agent_agent_xaction sample;
        memblock_issue_q_item_t members[$];
        int unsigned pipes[$];
        longint unsigned saved_cycle;
        bit [MEMBLOCK_DUT_SCALAR_ISSUE_MASK_W-1:0] mask;
        saved_cycle=memblock_sync_pkg::get_dispatch_service_cycle();
        require(seq_csr_common::get_dispatch_ready_timeout()==5000,"original guard threshold required");
        policy=new("guard_mapping_policy");policy.ensure_helpers();
        sample=new();sample.memblock_dispatch_flush_epoch=memblock_sync_pkg::dispatch_flush_epoch;
        members.push_back(candidate);mask='0;
        policy.choose_issue_pipes(members,pipes);members[0].issue_pipe_index=pipes[0];
        policy.observe_issue_result(sample,members,mask);
        for(int i=0;i<4999;i++) begin
            memblock_sync_pkg::tick_dispatch_service_cycle();
            policy.choose_issue_pipes(members,pipes);members[0].issue_pipe_index=pipes[0];
            policy.observe_issue_result(sample,members,mask);
        end
        policy.check_wait_timeouts();
        catcher=new("mapping_timeout_catcher");
        catcher.expected=$sformatf("uid=%0d target=%0d rob=%0b/%0d dynamic=%0d replay=%0d uop=%0d pipe=* waited=5000 limit=5000 terminal_prefix=*",
            candidate.uid,candidate.target,candidate.rob_key.flag,candidate.rob_key.value,
            candidate.dynamic_epoch,candidate.replay_seq,candidate.uop_index);
        catcher.armed=1;uvm_report_cb::add(null,catcher);
        memblock_sync_pkg::tick_dispatch_service_cycle();policy.check_wait_timeouts();
        require(!catcher.armed && catcher.caught==1,"mapping refreshed 5000-cycle wait age");
        uvm_report_cb::delete(null,catcher);
        // 中文注释：软件回调仅验证observer的mask身份处理，不冒充真实DUT fire。
        policy=new("guard_fire_policy");policy.ensure_helpers();
        policy.choose_issue_pipes(members,pipes);members[0].issue_pipe_index=pipes[0];
        policy.observe_issue_result(sample,members,'0);
        repeat(4999) memblock_sync_pkg::tick_dispatch_service_cycle();
        policy.choose_issue_pipes(members,pipes);members[0].issue_pipe_index=pipes[0];
        mask='0;mask[policy.port_idx_for_item(members[0])]=1;
        policy.observe_issue_result(sample,members,mask);
        memblock_sync_pkg::tick_dispatch_service_cycle();policy.check_wait_timeouts();
        memblock_sync_pkg::dispatch_service_cycle=saved_cycle;
        `uvm_info("MIXED_STA_SOFT","migration_guard_boundary software_only=1 PASS",UVM_NONE)
    endfunction
    // 软件构造同一动态实例的跨拍呈现，检查每次交接的端口和身份。
    function void continuation_checks(input memblock_issue_q_item_t a, b);
        memblock_mixed_issue_dispatch_base_sequence policy;
        lintsissue_agent_agent_xaction tr;
        memblock_issue_q_item_t items[$], frozen[$], empty[$];
        bit [MEMBLOCK_DUT_SCALAR_ISSUE_MASK_W-1:0] mask;
        main_control_transaction main_b;
        status_transaction sb;
        memblock_op_class_e saved_class;
        bit [8:0] saved_op;
        sb = data.get_status(b.uid);
        main_b = data.get_main_transaction(b.uid);
        saved_class = main_b.op_class;
        saved_op = main_b.fuOpType;
        main_b.op_class = MEMBLOCK_OP_CLASS_CBO;
        main_b.fuOpType = MEMBLOCK_LSUOP_CBO_ZERO;
        policy = new("continuation_policy");
        policy.ensure_helpers();
        items.push_back(a);
        items.push_back(b);
        tr = new();
        policy.configure_issue_policy(tr);
        tr.memblock_dispatch_flush_epoch = memblock_sync_pkg::dispatch_flush_epoch;
        policy.assign_sta_candidates(tr, items, frozen);
        require(frozen.size() == 2 && tr.memblock_sta_persistent == 2'b11, "store/CBO.ZERO ownership");
        mask[policy.port_idx_for_item(frozen[0])] = 1;
        policy.observe_issue_result(tr, frozen, mask);
        frozen.delete();
        tr = new();
        policy.configure_issue_policy(tr);
        tr.memblock_dispatch_flush_epoch = memblock_sync_pkg::dispatch_flush_epoch;
        policy.assign_sta_candidates(tr, empty, frozen);
        require(frozen.size() == 1 && frozen[0].uid == b.uid &&
                frozen[0].issue_pipe_index == 1 && tr.memblock_sta_persistent == 2'b10,
                "partial fire lost pending CBO.ZERO");
        policy.observe_issue_result(tr, frozen, '0);
        frozen.delete();
        sb.replay_seq++;
        b.replay_seq = sb.replay_seq;
        items.delete();
        items.push_back(b);
        tr = new();
        policy.configure_issue_policy(tr);
        tr.memblock_dispatch_flush_epoch = memblock_sync_pkg::dispatch_flush_epoch;
        policy.assign_sta_candidates(tr, items, frozen);
        require(tr.memblock_sta_release == 2'b10 && frozen.size() == 1 &&
                frozen[0].issue_pipe_index == 1 && frozen[0].replay_seq == b.replay_seq,
                "replay did not replace only the old identity");
        policy.observe_issue_result(tr, frozen, '0);
        frozen.delete();
        data.issue_freeze_ack = 1;
        tr = new();
        policy.configure_issue_policy(tr);
        require(tr.memblock_sta_release == 2'b10 && tr.memblock_sta_persistent == 0, "freeze release");
        data.issue_freeze_ack = 0;
        tr = new();
        policy.configure_issue_policy(tr);
        tr.memblock_dispatch_flush_epoch = memblock_sync_pkg::dispatch_flush_epoch;
        policy.assign_sta_candidates(tr, items, frozen);
        require(frozen.size() == 1 && frozen[0].issue_pipe_index == 1, "survivor binding");
        policy.observe_issue_result(tr, frozen, '0);
        frozen.delete();
        sb.terminal_done = 1;
        data.active_atomic_barrier_valid = 1;
        tr = new();
        policy.configure_issue_policy(tr);
        policy.assign_sta_candidates(tr, empty, frozen);
        require(tr.memblock_sta_release == 2'b10 && frozen.size() == 0, "terminal before atomic barrier");
        data.active_atomic_barrier_valid = 0;
        sb.terminal_done = 0;
        sb.replay_seq--;
        b.replay_seq = sb.replay_seq;
        main_b.op_class = saved_class;
        main_b.fuOpType = saved_op;

        items.delete();
        items.push_back(a);
        tr = new();
        policy.configure_issue_policy(tr);
        tr.memblock_dispatch_flush_epoch = memblock_sync_pkg::dispatch_flush_epoch;
        policy.assign_sta_candidates(tr, items, frozen);
        require(frozen.size() == 1 && frozen[0].issue_pipe_index == 0, "store original lane");
        policy.observe_issue_result(tr, frozen, '0);
        frozen.delete();
        tr = new();
        policy.configure_issue_policy(tr);
        tr.memblock_dispatch_flush_epoch = memblock_sync_pkg::dispatch_flush_epoch;
        policy.assign_sta_candidates(tr, items, frozen);
        require(frozen.size() == 1 && frozen[0].issue_pipe_index == 0, "duplicate pending store");
        policy.observe_issue_result(tr, frozen, '0);
        frozen.delete();
        b.uncache_retry_boost = 1;
        b.uncache_retry_identity_valid = 1;
        b.uncache_retry_has_dynamic_epoch = 1;
        b.uncache_retry_dynamic_epoch = b.dynamic_epoch;
        sb.uncache_retry_boost = 1;
        sb.uncache_retry_identity_valid = 1;
        sb.uncache_retry_has_dynamic_epoch = 1;
        sb.uncache_retry_dynamic_epoch = b.dynamic_epoch;
        sb.uncache_retry_rob_key = b.rob_key;
        items.delete();
        items.push_back(b);
        tr = new();
        policy.configure_issue_policy(tr);
        tr.memblock_dispatch_flush_epoch = memblock_sync_pkg::dispatch_flush_epoch;
        policy.assign_issue_candidates(tr, empty, items, empty, frozen);
        require(frozen.size() == 1 && frozen[0].uid == a.uid, "exclusive boost overlapped held STA");
        policy.observe_issue_result(tr, frozen, mask);
        frozen.delete();
        tr = new();
        policy.configure_issue_policy(tr);
        policy.assign_issue_candidates(tr, empty, items, empty, frozen);
        require(frozen.size() == 1 && frozen[0].uid == b.uid, "exclusive boost did not resume");
        sb.uncache_retry_boost = 0;
        sb.uncache_retry_identity_valid = 0;
        sb.uncache_retry_has_dynamic_epoch = 0;
        sb.uncache_retry_dynamic_epoch = 0;
        sb.uncache_retry_rob_key = '{default:'0};
        `uvm_info("MIXED_STA_SOFT", "continuation_checks software_only=1 PASS", UVM_NONE)
    endfunction
    // 非 ZERO CBO 沿用调度选路。同一次呈现跨拍独占原端口，握手后才可重新选路。
    function void nonzero_cbo_continuation_checks(input memblock_issue_q_item_t a, b);
        memblock_mixed_issue_dispatch_base_sequence policy;
        lintsissue_agent_agent_xaction tr;
        main_control_transaction main_b;
        status_transaction status_b;
        memblock_op_class_e saved_class;
        bit [8:0] saved_op, opcodes[$];
        memblock_issue_q_item_t items[$], presented[$];
        bit [MEMBLOCK_DUT_SCALAR_ISSUE_MASK_W-1:0] mask;
        main_b = data.get_main_transaction(b.uid);
        status_b = data.get_status(b.uid);
        saved_class = main_b.op_class;
        saved_op = main_b.fuOpType;
        main_b.op_class = MEMBLOCK_OP_CLASS_CBO;
        opcodes = {MEMBLOCK_LSUOP_CBO_CLEAN, MEMBLOCK_LSUOP_CBO_FLUSH, MEMBLOCK_LSUOP_CBO_INVAL};
        foreach (opcodes[i]) begin
            main_b.fuOpType = opcodes[i];
            policy = new("nonzero_cbo_policy");
            policy.ensure_helpers();
            items = {a, b};
            presented.delete();
            tr = new();
            policy.configure_issue_policy(tr);
            tr.memblock_dispatch_flush_epoch = memblock_sync_pkg::dispatch_flush_epoch;
            policy.assign_sta_candidates(tr, items, presented);
            require(presented.size() == 2 && presented[1].uid == b.uid &&
                    presented[1].issue_pipe_index == 1 && tr.memblock_sta_persistent == 2'b11,
                    "CBO initial lane or persistence changed");
            mask = '0;
            mask[policy.port_idx_for_item(presented[0])] = 1;
            policy.observe_issue_result(tr, presented, mask);

            items = {b};
            presented.delete();
            tr = new();
            policy.configure_issue_policy(tr);
            tr.memblock_dispatch_flush_epoch = memblock_sync_pkg::dispatch_flush_epoch;
            policy.assign_sta_candidates(tr, items, presented);
            require(presented.size() == 1 && presented[0].uid == b.uid &&
                    presented[0].issue_pipe_index == 1 && tr.memblock_sta_persistent == 2'b10,
                    "CBO was duplicated or migrated when candidate order changed");
            mask = '0;
            mask[policy.port_idx_for_item(presented[0])] = 1;
            policy.observe_issue_result(tr, presented, mask);

            status_b.replay_seq++;
            b.replay_seq = status_b.replay_seq;
            items = {b};
            presented.delete();
            tr = new();
            policy.configure_issue_policy(tr);
            tr.memblock_dispatch_flush_epoch = memblock_sync_pkg::dispatch_flush_epoch;
            policy.assign_sta_candidates(tr, items, presented);
            require(presented.size() == 1 && presented[0].issue_pipe_index == 0 &&
                    tr.memblock_sta_persistent == 2'b01, "new CBO replay acquired a sticky lane");
            status_b.replay_seq--;
            b.replay_seq = status_b.replay_seq;
        end
        main_b.op_class = saved_class;
        main_b.fuOpType = saved_op;
        `uvm_info("MIXED_STA_SOFT", "nonzero_cbo_continuation_checks software_only=1 PASS", UVM_NONE)
    endfunction

    virtual task body();
        memblock_issue_dispatch_base_sequence original;
        memblock_mixed_issue_dispatch_base_sequence policy;
        memblock_issue_q_item_t items[$],frozen[$];
        memblock_issue_q_item_t a,b;
        int unsigned pipes[$];
        int unsigned saved_limit;
        main_control_transaction main_tr;
        memblock_op_class_e saved_class;
        bit [MEMBLOCK_INTERNAL_FUTYPE_W-1:0] saved_type;
        bit [8:0] saved_op;
        lintsissue_agent_agent_xaction payload;
        seq_csr_common::init();ensure_dispatch_runtime_helpers();
        build_directed_main_table();admit_lsq_and_route_issue();
        require(data.sta_issue_q.size()==2,"two ordinary STA fixture missing");
        a=data.sta_issue_q[0];b=data.sta_issue_q[1];
        saved_limit=seq_csr_common::sta_pip_num_limit;seq_csr_common::sta_pip_num_limit=2;
        original=new();original.ensure_helpers();policy=new();policy.ensure_helpers();
        items.push_back(a);original.choose_issue_pipes(items,pipes);
        require(pipes.size()==1 && pipes[0]==0,"base single identity");
        items.push_back(b);original.choose_issue_pipes(items,pipes);
        require(pipes.size()==2 && pipes[0]==0 && pipes[1]==1,"base pair identity");
        items.pop_back();
        for(int i=0;i<4;i++) begin
            policy.choose_issue_pipes(items,pipes);
            require(pipes.size()==1 && pipes[0]==(i%2),"single STA must alternate0,1,0,1");
        end
        items.push_back(b);policy.choose_issue_pipes(items,pipes);
        require(pipes[0]==0 && pipes[1]==1,"pair initial identity");
        policy.choose_issue_pipes(items,pipes);
        require(pipes[0]==1 && pipes[1]==0,"pair swap must be collision free");
        items.delete();policy.choose_issue_pipes(items,pipes);require(pipes.size()==0,"empty mapping");
        items.push_back(a);
        items[0].target=MEMBLOCK_ISSUE_TARGET_LOAD;policy.choose_issue_pipes(items,pipes);require(pipes[0]==0,"LOAD mapping changed");
        items[0].target=MEMBLOCK_ISSUE_TARGET_STD;policy.choose_issue_pipes(items,pipes);require(pipes[0]==0,"STD mapping changed");
        items[0]=a;seq_csr_common::sta_pip_num_limit=1;
        repeat(2) begin policy.choose_issue_pipes(items,pipes);require(pipes[0]==0,"limit1 changed");end
        seq_csr_common::sta_pip_num_limit=2;
        main_tr=data.get_main_transaction(b.uid);saved_class=main_tr.op_class;saved_type=main_tr.fuType;saved_op=main_tr.fuOpType;
        main_tr.op_class=MEMBLOCK_OP_CLASS_CBO;main_tr.fuType=MEMBLOCK_FUTYPE_STU;main_tr.fuOpType=MEMBLOCK_LSUOP_CBO_CLEAN;
        items.push_back(b);policy.choose_issue_pipes(items,pipes);require(pipes[0]==0 && pipes[1]==1,"ordinary+CBO batch moved");
        items.delete();items.push_back(b);policy.choose_issue_pipes(items,pipes);require(pipes[0]==0,"CBO moved");
        main_tr.op_class=MEMBLOCK_OP_CLASS_AMO;main_tr.fuType=MEMBLOCK_FUTYPE_MOU;main_tr.fuOpType=MEMBLOCK_LSUOP_AMOADD_D;
        items[0].issue_pipe_index=1;policy.choose_issue_pipes(items,pipes);require(pipes[0]==1,"atomic held pipe changed");
        main_tr.op_class=saved_class;main_tr.fuType=saved_type;main_tr.fuOpType=saved_op;
        items.delete();items.push_back(a);policy.choose_issue_pipes(items,pipes);require(pipes[0]==0,"bypass advanced offset");
        payload=new();frozen.delete();policy.assign_issue_items(payload,items,frozen);
        require(frozen.size()==1 && frozen[0].issue_pipe_index==1,"frozen mapping mismatch");
        require(payload.io_ooo_to_mem_issueSta_1_valid && !payload.io_ooo_to_mem_issueSta_0_valid,"payload mapping mismatch");
        require(frozen[0].uid==a.uid && frozen[0].rob_key==a.rob_key && frozen[0].replay_seq==a.replay_seq &&
                frozen[0].dynamic_epoch==a.dynamic_epoch && frozen[0].uop_index==a.uop_index,"mapping changed logical identity");
        continuation_checks(a, b);
        nonzero_cbo_continuation_checks(a, b);
        guard_checks(a);seq_csr_common::sta_pip_num_limit=saved_limit;
        `uvm_info("MIXED_STA_SOFT",$sformatf("checks=%0d expected_fatals=1 software_only=1 PASS",checks),UVM_NONE)
    endtask
endclass
class memblock_mixed_sta_lane_soft_vseq extends virtual_base_sequence;
    `uvm_object_utils(memblock_mixed_sta_lane_soft_vseq)
    function new(string name="memblock_mixed_sta_lane_soft_vseq");super.new(name);endfunction
    virtual task body();
        soft_test_mixed_sta_lane_sequence seq;
        require_virtual_sqr();
        `uvm_do_on(seq,p_sequencer)
    endtask
endclass
`endif
