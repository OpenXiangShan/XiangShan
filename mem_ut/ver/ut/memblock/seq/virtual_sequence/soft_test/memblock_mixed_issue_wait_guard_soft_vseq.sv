`ifndef MEMBLOCK_MIXED_ISSUE_WAIT_GUARD_SOFT_VSEQ__SV
`define MEMBLOCK_MIXED_ISSUE_WAIT_GUARD_SOFT_VSEQ__SV
// 抽象职责：仅软件负例捕获预期身份、拍数和阈值完全匹配的专用fatal。
class mixed_issue_wait_expected_fatal extends uvm_report_catcher;
    bit armed;
    string expected;
    int unsigned caught;
    bit cancel_armed;
    int unsigned cancel_caught;
    function new(string name="mixed_issue_wait_expected_fatal");super.new(name);endfunction
    virtual function action_e catch();
        if(armed && get_severity()==UVM_FATAL && get_id()=="MIXED_ISSUE_READY_TIMEOUT" &&
           uvm_is_match(expected,get_message())) begin
            armed=0;caught++;return CAUGHT;
        end
        if(cancel_armed && get_severity()==UVM_FATAL && get_id()=="ATOMIC_STD_CANCEL" &&
           get_message()=="invalid never-asserted STD cancellation proof or frozen owner") begin
            cancel_armed=0;cancel_caught++;return CAUGHT;
        end
        return THROW;
    endfunction
endclass

// 抽象职责：使用生产guard及人工service tick验证等待合同，不向DUT发任何请求。
class soft_test_mixed_issue_wait_guard_sequence extends soft_test_memblock_dispatch_smoke_sequence;
    `uvm_object_utils(soft_test_mixed_issue_wait_guard_sequence)
    memblock_mixed_issue_dispatch_base_sequence policy;
    mixed_issue_wait_expected_fatal catcher;
    lintsissue_agent_agent_xaction tr;
    memblock_issue_q_item_t item,other;
    int unsigned checks;
    function new(string name="soft_test_mixed_issue_wait_guard_sequence");super.new(name);endfunction
    function void require(input bit condition,input string message);
        checks++;
        if(!condition) `uvm_fatal("MIXED_WAIT_SOFT",message)
    endfunction
    task fixture();
        ensure_dispatch_runtime_helpers();
        memblock_sync_pkg::dispatch_flush_in_progress=0;
        build_directed_main_table();
        admit_lsq_and_route_issue();
        policy=new("software_guard_policy");policy.ensure_helpers();
        tr=new("software_sample");
        tr.memblock_dispatch_flush_epoch=memblock_sync_pkg::dispatch_flush_epoch;
        item=data.sta_issue_q[0];other=data.load_issue_q[0];
        require(seq_csr_common::get_dispatch_ready_timeout()==5000,"soft fixture requires original 5000-cycle threshold");
    endtask
    function void observed(input memblock_issue_q_item_t candidate,input bit fired=0);
        memblock_issue_q_item_t members[$];
        bit [MEMBLOCK_DUT_SCALAR_ISSUE_MASK_W-1:0] mask;
        members.push_back(candidate);mask='0;
        if(fired) mask[policy.port_idx_for_item(candidate)]=1'b1;
        policy.observe_issue_result(tr,members,mask);
    endfunction
    task tick(input int unsigned count);
        repeat(count) begin
            memblock_sync_pkg::tick_dispatch_service_cycle();
            #2ps;
        end
    endtask
    // 抽象职责：只在软件夹具布置原生产取消API需要的冻结身份，不直接置取消结果mask。
    task atomic_cancel_fixture();
        status_transaction status;
        fixture();
        item=data.std_issue_q[0];other=data.load_issue_q[0];
        data.get_main_transaction(item.uid).op_class=MEMBLOCK_OP_CLASS_AMO;
        data.get_main_transaction(item.uid).fuType=MEMBLOCK_FUTYPE_MOU;
        data.get_main_transaction(item.uid).fuOpType=MEMBLOCK_LSUOP_AMOADD_D;
        status=data.get_status(item.uid);
        status.active_instance_flush_epoch_valid=1;
        status.active_instance_flush_epoch=memblock_sync_pkg::dispatch_flush_epoch;
        status.atomic_required_std_mask=4'b0001;
        data.active_atomic_barrier_valid=1;data.active_atomic_barrier_uid=item.uid;
        data.hold_atomic_issue_piece(item);
        memblock_sync_pkg::publish_atomic_issue_owner_snapshot(item.uid,item.dynamic_epoch,
            status.active_instance_flush_epoch,4'b0001,4'b0001,item.rob_key.flag,item.rob_key.value);
        memblock_sync_pkg::atomic_std_fault_observed=1;
    endtask
    function void expect_timeout();
        catcher.expected=$sformatf("uid=%0d target=%0d rob=%0b/%0d dynamic=%0d replay=%0d uop=%0d pipe=* waited=5000 limit=5000 terminal_prefix=*",
            item.uid,item.target,item.rob_key.flag,item.rob_key.value,
            item.dynamic_epoch,item.replay_seq,item.uop_index);
        catcher.armed=1;
    endfunction
    function void checked_timeout(input int unsigned before_count,input string scenario);
        require(!catcher.armed && catcher.caught==before_count+1,scenario);
        `uvm_info("MIXED_WAIT_SOFT",{scenario," PASS"},UVM_NONE)
    endfunction
    virtual task body();
        int unsigned n;
        bit saved_nonblocking;
        int unsigned saved_timeout;
        memblock_issue_dispatch_base_sequence original;
        seq_csr_common::init();catcher=new();uvm_report_cb::add(null,catcher);
        fixture();original=new();original.configure_issue_policy(tr);
        saved_nonblocking=tr.memblock_dispatch_nonblocking_issue;
        require(saved_nonblocking==seq_csr_common::get_dispatch_issue_nonblocking_en(),"base policy default changed");
        policy.configure_issue_policy(tr);require(tr.memblock_dispatch_nonblocking_issue,"mixed policy not installed");

        observed(item);tick(4999);policy.check_wait_timeouts();
        n=catcher.caught;expect_timeout();tick(1);policy.check_wait_timeouts();
        checked_timeout(n,"pending reaches exact 5000 boundary");

        fixture();observed(item);tick(2500);item.issue_pipe_index=1;observed(item);
        observed(other,1);tick(2499);policy.check_wait_timeouts();
        n=catcher.caught;expect_timeout();tick(1);policy.check_wait_timeouts();
        checked_timeout(n,"pipe migration and unrelated fire preserve age");

        fixture();observed(item);tick(4999);item.issue_pipe_index=1;
        tick(1);observed(item,1);policy.check_wait_timeouts();
        require(!catcher.armed,"own boundary fire left timeout armed");
        `uvm_info("MIXED_WAIT_SOFT","own fire on another pipe at boundary PASS",UVM_NONE)

        fixture();observed(item);tick(2500);
        tr.memblock_dispatch_aborted_by_redirect=1;
        memblock_sync_pkg::dispatch_flush_epoch++;
        observed(other);tick(2499);policy.check_wait_timeouts();
        n=catcher.caught;expect_timeout();tick(1);policy.check_wait_timeouts();
        checked_timeout(n,"unrelated redirect preserves older age");

        fixture();observed(item);tick(2500);data.sta_issue_q.delete();
        data.get_status(item.uid).issue_ready=0;
        tick(2499);policy.check_wait_timeouts();n=catcher.caught;expect_timeout();
        tick(1);policy.check_wait_timeouts();checked_timeout(n,"live missing queue and temporary not-ready retain guard");

        fixture();observed(item);tick(4999);data.get_status(item.uid).dynamic_epoch++;
        tick(1);policy.check_wait_timeouts();
        fixture();observed(item);tick(4999);data.get_status(item.uid).flushed=1;
        tick(1);policy.check_wait_timeouts();
        `uvm_info("MIXED_WAIT_SOFT","dynamic replacement and actual flush clear old identity PASS",UVM_NONE)

        fixture();observed(item);tick(4999);
        memblock_sync_pkg::l2tlb_current_reset_epoch++;
        tick(1);policy.check_wait_timeouts();
        `uvm_info("MIXED_WAIT_SOFT","physical reset clears old epoch without underflow PASS",UVM_NONE)

        atomic_cancel_fixture();observed(item);observed(other);tick(4999);
        catcher.cancel_armed=1;n=catcher.cancel_caught;
        data.cancel_atomic_unasserted_std(item,
            data.get_status(item.uid).active_instance_flush_epoch+1,1,
            memblock_sync_pkg::get_dispatch_service_cycle());
        require(!catcher.cancel_armed && catcher.cancel_caught==n+1,"wrong cancellation identity did not fatal");
        require(data.get_status(item.uid).atomic_std_canceled_mask==0,"wrong cancellation changed state");
        tick(1);
        data.cancel_atomic_unasserted_std(item,
            data.get_status(item.uid).active_instance_flush_epoch,1,
            memblock_sync_pkg::get_dispatch_service_cycle());
        require(data.get_status(item.uid).atomic_std_canceled_mask==1,"valid cancellation did not settle");
        tr.memblock_atomic_std_cancelled_never_asserted=1;observed(item);
        // 另一个普通请求仍保持其5000拍年龄，合法atomic取消不能清掉它。
        item=other;n=catcher.caught;expect_timeout();policy.check_wait_timeouts();
        checked_timeout(n,"validated cancellation clears only its identity; wrong identity fatal retained");

        fixture();observed(item);tick(5000);
        saved_timeout=seq_csr_common::dispatch_ready_timeout;
        seq_csr_common::dispatch_ready_timeout=0;policy.check_wait_timeouts();
        seq_csr_common::dispatch_ready_timeout=saved_timeout;
        observed(item,1);policy.check_wait_timeouts();
        `uvm_info("MIXED_WAIT_SOFT","timeout0 contract and restoring threshold PASS",UVM_NONE)

        fixture();observed(item);tick(4999);
        memblock_sync_pkg::dispatch_service_cycle=0;policy.check_wait_timeouts();
        `uvm_info("MIXED_WAIT_SOFT","service counter rollback has no unsigned underflow PASS",UVM_NONE)

        fixture();observed(item);n=catcher.caught;expect_timeout();
        fork : software_watchdog_check
            policy.watch_wait_timeouts();
            begin
                tick(5000);
            end
        join_any
        disable software_watchdog_check;
        checked_timeout(n,"watchdog catches stall with no observer callbacks");
        uvm_report_cb::delete(null,catcher);
        `uvm_info("MIXED_WAIT_SOFT",$sformatf("checks=%0d expected_fatals=%0d software_only=1 PASS",checks,catcher.caught),UVM_NONE)
    endtask
endclass
class memblock_mixed_issue_wait_guard_soft_vseq extends virtual_base_sequence;
    `uvm_object_utils(memblock_mixed_issue_wait_guard_soft_vseq)
    function new(string name="memblock_mixed_issue_wait_guard_soft_vseq");super.new(name);endfunction
    virtual task body();
        soft_test_mixed_issue_wait_guard_sequence seq;
        require_virtual_sqr();
        `uvm_do_on(seq,p_sequencer)
    endtask
endclass
`endif
