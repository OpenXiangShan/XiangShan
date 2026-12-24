`ifndef MEMBLOCK_VECTOR_ISSUE_PROGRESS_SOFT_VSEQ__SV
`define MEMBLOCK_VECTOR_ISSUE_PROGRESS_SOFT_VSEQ__SV
// 仅软件负向检查捕获此事务明确预期的进展错误；不进入真实DUT回归的checker配置。
class memblock_vector_progress_expected_error extends uvm_report_catcher;
    int unsigned count;
    function new(string name="memblock_vector_progress_expected_error"); super.new(name); endfunction
    virtual function action_e catch();
        if (get_severity()==UVM_ERROR && get_id()=="VEC_ISSUE" &&
            uvm_is_match("vector issue and oldest macro made no progress*",get_message())) begin
            count++;
            return CAUGHT;
        end
        return THROW;
    endfunction
endclass

// 抽象职责：用隔离的软件状态验证watchdog边界，不发DUT请求，不冒充真实WB/deq验收。
// 六拍仅为本软件测试的快速计数阈值；正式原seed仍保持6000samples。
class memblock_vector_issue_progress_soft_vseq extends virtual_base_sequence;
    `uvm_object_utils(memblock_vector_issue_progress_soft_vseq)
    common_data_transaction data;
    memblock_vector_dispatch_xaction tr;
    memblock_vector_runtime oldest, younger;
    memblock_vector_progress_expected_error catcher;
    function new(string name="memblock_vector_issue_progress_soft_vseq"); super.new(name); endfunction
    function void require(input bit condition,input string message);
        if (!condition) `uvm_fatal("VEC_PROGRESS_SOFT",message)
    endfunction
    function void fixture();
        memblock_vec_issue_item_t candidate;
        data.reset_all_tables(3);
        oldest=new("oldest_fixture"); oldest.uid=0; oldest.data_uop_num=64;
        younger=new("younger_fixture"); younger.uid=1; younger.data_uop_num=64;
        data.vec_runtime_table[0]=oldest; data.vec_runtime_table[1]=younger;
        candidate='{default:'0}; candidate.uid=2; candidate.kind=MEMBLOCK_VEC_ISSUE_DATA;
        data.vector_unordered_issue_q.push_back(candidate);
        tr=memblock_vector_dispatch_xaction::type_id::create("watchdog_fixture");
        tr.warn_cycles=6;
        catcher.count=0;
    endfunction
    virtual task body();
        memblock_vec_issue_item_t candidate;
        seq_csr_common::init();
        data=common_data_transaction::get();
        catcher=new();
        uvm_report_cb::add(null,catcher);

        fixture();
        for(int unsigned sample=0;sample<64;sample++) begin
            if(sample%4==3) oldest.released_count++;
            tr.dispatch_sample_complete();
            require(tr.idle_count<6,"oldest resource release failed to reset watchdog");
        end
        require(catcher.count==0,"legal oldest resource progress reported as stalled");
        `uvm_info("VEC_PROGRESS_SOFT","oldest resource release across multiple windows PASS",UVM_LOW)

        fixture();
        repeat(5) tr.dispatch_sample_complete();
        oldest.written_back_count++;
        tr.dispatch_sample_complete(); require(tr.idle_count==0,"normal final WB not counted");
        repeat(5) tr.dispatch_sample_complete();
        oldest.fault_count++;
        tr.dispatch_sample_complete(); require(tr.idle_count==0,"fault final WB not counted");
        require(catcher.count==0,"oldest final result progress reported as stalled");
        `uvm_info("VEC_PROGRESS_SOFT","oldest normal and fault final results PASS",UVM_LOW)

        fixture();
        for(int unsigned sample=0;sample<6;sample++) begin
            younger.released_count++; younger.written_back_count++;
            tr.dispatch_sample_complete();
            require(catcher.count==(sample==5 ? 1 : 0),"younger-activity check fired before/after exact threshold");
        end
        require(catcher.count==1 && tr.idle_count==6,"younger activity masked stalled oldest macro");
        `uvm_info("VEC_PROGRESS_SOFT","unrelated younger activity retains exact threshold PASS",UVM_LOW)

        fixture();
        for(int unsigned sample=0;sample<6;sample++) begin
            oldest.dynamic_epoch++;
            oldest.released_count++;
            tr.dispatch_sample_complete();
            require(catcher.count==(sample==5 ? 1 : 0),"epoch-change check fired before/after exact threshold");
        end
        require(catcher.count==1 && tr.idle_count==6,"epoch changes granted extra watchdog time");
        `uvm_info("VEC_PROGRESS_SOFT","epoch changes retain exact threshold PASS",UVM_LOW)

        fixture();
        repeat(5) tr.dispatch_sample_complete();
        data.dispatch_progress.terminal_done_uid=1; data.vec_runtime_table.delete(0);
        tr.dispatch_sample_complete(); require(tr.idle_count==0,"terminal prefix advance not counted");
        for(int unsigned sample=0;sample<6;sample++) begin
            tr.dispatch_sample_complete();
            require(catcher.count==(sample==5 ? 1 : 0),"prefix check fired before/after exact threshold");
        end
        require(catcher.count==1 && tr.idle_count==6,"prefix advance was reused without new progress");
        `uvm_info("VEC_PROGRESS_SOFT","retired runtime deletion and prefix advance PASS",UVM_LOW)

        fixture();
        tr.dispatch_sample_complete(); // 先建立非空队列的有效基线，再验证空拍必须刷新。
        candidate=data.vector_unordered_issue_q.pop_front();
        oldest.released_count++;
        tr.dispatch_sample_complete(); require(tr.idle_count==0,"empty queue did not clear watchdog");
        data.vector_unordered_issue_q.push_back(candidate);
        for(int unsigned sample=0;sample<6;sample++) begin
            tr.dispatch_sample_complete();
            require(catcher.count==(sample==5 ? 1 : 0),"empty-queue check fired before/after exact threshold");
        end
        require(catcher.count==1 && tr.idle_count==6,"empty-queue progress was consumed twice");
        `uvm_info("VEC_PROGRESS_SOFT","empty queue refreshes baseline without stale reuse PASS",UVM_LOW)

        fixture();
        tr.dispatch_sample_complete(); // 原有runtime基线先有效，再验证缺失拍确实将它失效。
        data.vec_runtime_table.delete(0);
        repeat(4) tr.dispatch_sample_complete();
        require(catcher.count==0 && tr.idle_count==5,"missing-runtime check fired before exact threshold");
        oldest.released_count=10; data.vec_runtime_table[0]=oldest;
        tr.dispatch_sample_complete();
        require(catcher.count==1 && tr.idle_count==6,"new runtime baseline granted extra time");
        `uvm_info("VEC_PROGRESS_SOFT","runtime disappearance and appearance retain threshold PASS",UVM_LOW)

        // 正式6000阈值：旧flow未变不得续期，新的最老flow才重置一次。
        fixture();tr.warn_cycles=6000;
        repeat(5999) tr.dispatch_sample_complete();
        require(catcher.count==0 && tr.idle_count==5999,"flow fixture fired before 6000 samples");
        oldest.completed_load_flow_count++;
        tr.dispatch_sample_complete();
        require(catcher.count==0 && tr.idle_count==0,"oldest unique flow failed to renew watchdog");
        repeat(5999) tr.dispatch_sample_complete();
        require(catcher.count==0 && tr.idle_count==5999,"old flow reused or threshold fired early");
        tr.dispatch_sample_complete();
        require(catcher.count==1 && tr.idle_count==6000,"flow watchdog did not fire at exact 6000");
        `uvm_info("VEC_PROGRESS_SOFT","oldest flow renewal and exact 6000 boundary PASS",UVM_LOW)

        fixture();tr.warn_cycles=6000;
        for(int unsigned sample=0;sample<6000;sample++) begin
            younger.completed_load_flow_count++;
            tr.dispatch_sample_complete();
            require(catcher.count==(sample==5999 ? 1 : 0),"younger flow masked exact 6000 boundary");
        end
        require(tr.idle_count==6000,"younger flow reset oldest watchdog");
        `uvm_info("VEC_PROGRESS_SOFT","younger flow cannot renew oldest watchdog PASS",UVM_LOW)

        fixture();tr.warn_cycles=6000;
        for(int unsigned sample=0;sample<6000;sample++) begin
            oldest.dynamic_epoch++;oldest.completed_load_flow_count++;
            tr.dispatch_sample_complete();
            require(catcher.count==(sample==5999 ? 1 : 0),"new epoch flow granted extra watchdog time");
        end
        require(tr.idle_count==6000,"flow epoch change reset watchdog");
        `uvm_info("VEC_PROGRESS_SOFT","new flow epoch retains exact 6000 boundary PASS",UVM_LOW)

        uvm_report_cb::delete(null,catcher);
        data.reset_all_tables(3);
        `uvm_info("VEC_PROGRESS_SOFT_PASS","10 positive/negative watchdog boundary groups PASS; software-only",UVM_LOW)
    endtask
endclass
`endif
