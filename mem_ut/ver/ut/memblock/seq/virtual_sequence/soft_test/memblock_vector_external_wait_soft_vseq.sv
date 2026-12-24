`ifndef MEMBLOCK_VECTOR_EXTERNAL_WAIT_SOFT_VSEQ__SV
`define MEMBLOCK_VECTOR_EXTERNAL_WAIT_SOFT_VSEQ__SV
// 人工MISS/A/MSHR/响应凭据仅为正式诊断API软件自测，不代表DUT完成或覆盖。
class soft_test_vector_external_wait_sequence extends soft_test_vector_issue_sequence;
    `uvm_object_utils(soft_test_vector_external_wait_sequence)
    dispatch_monitor_event_adapter adapter;
    memblock_vector_external_snapshot_provider provider;
    memblock_vector_runtime rt;
    memblock_sync_pkg::dispatch_raw_vec_flow_t allocation,miss;
    memblock_vector_external_response_t responses[16];
    memblock_vector_dispatch_xaction watchdog;
    memblock_vector_progress_expected_error progress_catcher;
    function new(string name="soft_test_vector_external_wait_sequence");super.new(name);endfunction
    function void publish_responses();
        provider.publish(this,responses,memblock_sync_pkg::peek_current_dut_global_sample(),
            memblock_sync_pkg::vector_flow_observation_version,
            mem_access_base_sequence::l2_response_reset_epoch,
            mem_access_base_sequence::dcache_owner_generation,0);
    endfunction
    function void fixture(input int unsigned members=1);
        main_control_transaction tr;
        memblock_vec_issue_item_t item;
        memblock_sync_pkg::vector_merge_validity_t merge;
        reset_fixture();tr=install(0,MEMBLOCK_VEC_FORM_NORMAL,0,members==2?1:0,members==2?8:4);
        data.main_table_ready=0;route_members(0);rt=data.vec_runtime_table[0];
        require(rt.data_uop_num==members,"external fixture DATA shape mismatch");
        foreach(rt.uop[i]) begin
            item=data.vector_unordered_issue_q[0];
            require(data.reserve_vector_issue(item,0,ctrl.lq_deq_ptr,1),"external fixture reservation");
            accept_item(item,0,10);
        end
        adapter=dispatch_monitor_event_adapter::type_id::create("external_adapter");
        provider=new();data.vector_external_provider=provider;
        foreach(responses[i]) responses[i]='0;
        responses[3].valid=1;responses[3].phase=MEMBLOCK_EXTERNAL_QUEUED;responses[3].source=3;
        responses[3].line_addr=48'h80001000;responses[3].accept_sample=14;
        responses[3].token=1126;responses[3].source_generation=2;
        responses[3].reset_epoch=mem_access_base_sequence::l2_response_reset_epoch;
        responses[3].owner_generation=mem_access_base_sequence::dcache_owner_generation;
        publish_responses();
        memblock_sync_pkg::vector_external_capture_valid=1;
        memblock_sync_pkg::vector_external_capture_sample=memblock_sync_pkg::peek_current_dut_global_sample();
        memblock_sync_pkg::vector_mshr_validity[3]='{valid:1,line_addr:48'h80001000,generation:3,allocation_sample:11};
        memblock_sync_pkg::vector_external_a[3]='{valid:1,source:3,line_addr:48'h80001000,
            accept_sample:14,mshr_generation:3,mshr_allocation_sample:11,
            raw_version:memblock_sync_pkg::vector_flow_observation_version};
        foreach(rt.uop[i]) begin
            allocation='{default:'0};allocation.allocation=1;allocation.slot=4+i;allocation.generation=1;
            allocation.allocation_sample=11;allocation.sample_seq=11;allocation.flow_budget=2;
            allocation.rob_flag=0;allocation.rob_value=0;allocation.uop_idx=7'(i);
            allocation.pdest=tr.vec_table.uop[i].pdest;
            allocation.sample_flush_epoch=rt.activation_flush_epoch;
            allocation.observation_version=memblock_sync_pkg::vector_flow_observation_version;
            adapter.apply_vector_flow_progress_raw(allocation);
            merge='0;merge.valid=1;merge.pdest=allocation.pdest;merge.uop_idx=7'(i);
            merge.generation=1;merge.allocation_sample=11;
            memblock_sync_pkg::vector_merge_validity[4+i]=merge;
            miss=allocation;miss.allocation=0;miss.external_miss=1;miss.handled_by_mshr=1;
            miss.mshr_id=3;miss.mshr_generation=3;miss.mshr_allocation_sample=11;
            miss.miss_paddr=48'h80001000;miss.mask=15;miss.sample_seq=15;
            for(int unsigned access_idx=0;access_idx<2;access_idx++) begin
                memblock_sync_pkg::dispatch_raw_vec_flow_t request;
                // 独立构造先前真实输入，保留原MISS/完成/拒绝用例的检查逻辑。
                request=allocation;request.allocation=0;request.request_receipt=1;request.sample_seq=12;
                request.vaddr=64'h80001000+i*128+access_idx*8;request.elem_idx=8'(access_idx);request.mask=15;
                adapter.apply_vector_flow_progress_raw(request);
                miss.vaddr=64'h80001000+i*128+access_idx*8;miss.elem_idx=8'(access_idx);
                adapter.apply_vector_flow_progress_raw(miss);
            end
        end
        memblock_sync_pkg::vector_external_validity_version++;
        item='{default:'0};item.uid=7;data.vector_unordered_issue_q.push_back(item);
        watchdog=memblock_vector_dispatch_xaction::type_id::create("external_watchdog");watchdog.warn_cycles=6000;
    endfunction
    function bit expected();
        rt.external_cache_valid=0;
        return data.vector_oldest_external_wait_expected();
    endfunction
    function void complete_current_access();
        memblock_sync_pkg::dispatch_raw_vec_flow_t completed;
        completed=miss;completed.external_miss=0;
        adapter.apply_vector_flow_progress_raw(completed);
    endfunction
    // 抽象职责：人工建立history/queue对照，检查生产快照过滤A/C同source同行及currentD阶段。
    function void check_snapshot_filter();
        dcache_mem__access_base_sequence model;
        dcache_mem__access_base_sequence::dcache_response_record_t record;
        mem_access_base_sequence::l2_response_history_t history,saved_history;
        memblock_vector_external_response_t observed;
        bit had_history;
        longint unsigned saved_token;
        fixture();model=new("external_snapshot_fixture");
        // 本组publisher为真实model方法，不能复用已绑定软件sequence的provider。
        provider=new();data.vector_external_provider=provider;
        had_history=mem_access_base_sequence::l2_response_history_by_token.exists(1126);
        if(had_history) saved_history=mem_access_base_sequence::l2_response_history_by_token[1126];
        saved_token=mem_access_base_sequence::l2_active_response_token[0][3];
        record='{default:'0};record.kind=dcache_mem__access_base_sequence::DCACHE_PENDING_D_GRANT_DATA;
        record.source=3;record.line_addr=48'h80001000;record.response_token=1126;
        history='0;history.valid=1;history.token=1126;history.source=3;history.line_addr=record.line_addr;
        history.kind=2;history.opcode=6;history.accept_sample=14;history.source_generation=2;
        history.reset_epoch=mem_access_base_sequence::l2_response_reset_epoch;history.is_release=1;
        mem_access_base_sequence::l2_response_history_by_token[1126]=history;
        mem_access_base_sequence::l2_active_response_token[0][3]=1126;model.dcache_rsp_q.push_back(record);
        model.publish_vector_external_snapshot(data,memblock_sync_pkg::peek_current_dut_global_sample(),0);
        require(!provider.read_source(3,observed),"C same-source/same-line polluted A response snapshot");
        history.is_release=0;mem_access_base_sequence::l2_response_history_by_token[1126]=history;
        model.publish_vector_external_snapshot(data,memblock_sync_pkg::peek_current_dut_global_sample(),0);
        require(provider.read_source(3,observed) && observed.phase==MEMBLOCK_EXTERNAL_QUEUED && expected(),
                "genuine A GrantData queue record not published");
        model.dcache_rsp_q.delete();model.current_d_valid=1;model.current_d_record=record;
        model.publish_vector_external_snapshot(data,memblock_sync_pkg::peek_current_dut_global_sample(),0);
        require(provider.read_source(3,observed) && observed.phase==MEMBLOCK_EXTERNAL_DRIVEN && !expected(),
                "newly selected currentD retained QUEUED eligibility");
        mem_access_base_sequence::l2_active_response_token[0][3]=saved_token;
        if(had_history) mem_access_base_sequence::l2_response_history_by_token[1126]=saved_history;
        else mem_access_base_sequence::l2_response_history_by_token.delete(1126);
    endfunction
    virtual task body();
        longint unsigned saved_owner;
        string access_key;
        memblock_vector_external_dependency_t dependency;
        seq_csr_common::init();data=common_data_transaction::get();ctrl=lsq_ctrl_model::get();
        saved_owner=mem_access_base_sequence::dcache_owner_generation;
        mem_access_base_sequence::dcache_owner_generation=100;
        fixture();require(expected(),"fully proven external wait rejected");
        watchdog.idle_count=5999;repeat(50) begin
            watchdog.dispatch_sample_complete();watchdog.dispatch_finish_sample_diagnostic();
        end
        require(watchdog.idle_count==5999,"external wait reset or advanced local age");
        responses[3].phase=MEMBLOCK_EXTERNAL_DRIVEN;publish_responses();
        require(!data.vector_oldest_external_wait_expected(),"DRIVEN retained cached external eligibility");
        progress_catcher=new();uvm_report_cb::add(null,progress_catcher);
        watchdog.dispatch_sample_complete();watchdog.dispatch_finish_sample_diagnostic();
        require(progress_catcher.count==1 && watchdog.idle_count==6000,"local return lost exact 6000 boundary");
        uvm_report_cb::delete(null,progress_catcher);
        fixture();memblock_sync_pkg::vector_external_a[3].valid=0;
        require(!expected(),"MISS without accepted A suspended watchdog");
        memblock_sync_pkg::vector_external_a[3].valid=1;
        memblock_sync_pkg::vector_external_a[3].accept_sample=20;
        responses[3].accept_sample=20;publish_responses();
        require(expected(),"A accepted after MISS did not establish exact dependency");
        fixture();repeat(10) adapter.apply_vector_flow_progress_raw(miss);
        require(rt.external_dependencies.num()==2 && rt.external_key_count[0]==2 &&
                rt.completed_load_flow_count==0 && expected(),"duplicate MISS expanded budget or counted progress");
        // 满联合集合后的新MISS/FLOW永久失效，本epoch重分配不能恢复。
        for(int unsigned kind=0;kind<2;kind++) begin
            memblock_sync_pkg::dispatch_raw_vec_flow_t extra_request;
            fixture();extra_request=allocation;extra_request.allocation=0;extra_request.request_receipt=1;
            extra_request.sample_seq=12;extra_request.vaddr=64'h80001200;extra_request.elem_idx=2;extra_request.mask=15;
            adapter.apply_vector_flow_progress_raw(extra_request);
            miss.vaddr+=256;miss.elem_idx=2;miss.external_miss=(kind==0);
            adapter.apply_vector_flow_progress_raw(miss);
            require(rt.external_diagnostic_invalid[0] && rt.external_dependencies.num()==2 && !expected(),
                    "over-budget new diagnostic key did not persistently invalidate epoch");
            allocation.generation++;allocation.allocation_sample++;allocation.sample_seq++;
            adapter.apply_vector_flow_progress_raw(allocation);
            require(rt.external_diagnostic_invalid[0],"reallocation cleared diagnostic invalid flag");
        end
        // 原联合依赖集合溢出仍直接验证原生产runtime入口，避免先被新增receipt容量拒绝遮蔽。
        for(int unsigned kind=0;kind<2;kind++) begin
            memblock_sync_pkg::dispatch_raw_vec_flow_t extra_flow;
            fixture();extra_flow=miss;extra_flow.elem_idx=2;extra_flow.vaddr=64'h80001200;
            extra_flow.external_miss=(kind==0);rt.observe_external_dependency(extra_flow);
            require(rt.external_diagnostic_invalid[0] && rt.external_dependencies.num()==2 && !expected(),
                "original dependency union over-budget branch no longer rejected");
        end
        fixture();complete_current_access();adapter.apply_vector_flow_progress_raw(miss);
        require(rt.external_completed_count[0]==1 && rt.load_flow_completed[0]==1 && expected(),
                "completed access reopened by later MISS");
        miss.external_miss=0;miss.aligned_type=1;adapter.apply_vector_flow_progress_raw(miss);
        require(rt.external_diagnostic_invalid[0] && !expected(),"FLOW normalized-key collision accepted");
        // 独立命中原runtime completed_aligned冲突分支，避免被新receipt门禁遮蔽。
        fixture();complete_current_access();miss.external_miss=0;miss.aligned_type=1;
        rt.observe_external_dependency(miss);
        require(rt.external_diagnostic_invalid[0] && !expected(),"original completed_aligned collision branch escaped");
        fixture();miss.external_miss=0;adapter.apply_vector_flow_progress_raw(miss);
        miss.vaddr-=8;miss.elem_idx=0;adapter.apply_vector_flow_progress_raw(miss);
        require(!expected(),"zero remaining flow but no WB suspended watchdog");
        fixture(2);
        miss.external_miss=0;adapter.apply_vector_flow_progress_raw(miss);
        miss.vaddr-=8;miss.elem_idx=0;adapter.apply_vector_flow_progress_raw(miss);
        require(rt.load_flow_completed[1]==2 && rt.load_flow_completed[0]==0 && !expected(),
                "DATA flow complete without WB hidden by another DATA external wait");
        // 各类错误身份/独立工作在有限成员窗口内逐项拒绝，不改真实执行状态。
        for(int unsigned scenario=0;scenario<22;scenario++) begin
            fixture();
            case(scenario)
                0:memblock_sync_pkg::vector_external_a[3].accept_sample++;
                1:memblock_sync_pkg::vector_external_a[3].mshr_generation++;
                2:memblock_sync_pkg::vector_mshr_validity[3].generation++;
                3:memblock_sync_pkg::vector_mshr_validity[3].valid=0;
                4:memblock_sync_pkg::vector_merge_validity[4].valid=0;
                5:memblock_sync_pkg::vector_merge_validity[4].generation++;
                6:responses[3].source=4;
                7:responses[3].line_addr+=64;
                8:responses[3].accept_sample++;
                9:responses[3].phase=MEMBLOCK_EXTERNAL_DRIVEN;
                10:responses[3].valid=0;
                11:rt.is_fof=1;
                12:rt.is_store=1;
                13:rt.fault_count=1;
                14:rt.replay_pending_count=1;
                15:rt.uop[0].fire_count=0;
                16:rt.initial_route_done=0;
                17:rt.uop[0].written_back=1;
                18:rt.uop[0].replay_pending=1;
                19:rt.uop[0].send_reserved=1;
                20:rt.external_completed_count[0]=1;
                21:rt.external_key_count[0]=1;
            endcase
            publish_responses();
            require(!expected(),$sformatf("external negative scenario %0d accepted",scenario));
        end
        fixture();require(expected(),"binding fixture not eligible");
        responses[3].token++;responses[3].source_generation++;publish_responses();
        require(!data.vector_oldest_external_wait_expected(),"bound token/source reused silently");
        fixture();require(expected(),"silent validity fixture not eligible");
        memblock_sync_pkg::invalidate_vector_external_observation();
        require(!data.vector_oldest_external_wait_expected(),"no-new-raw silent invalidation retained cache");
        fixture();require(expected(),"backpressure fixture not eligible");
        provider.publish(this,responses,memblock_sync_pkg::peek_current_dut_global_sample(),
            memblock_sync_pkg::vector_flow_observation_version,mem_access_base_sequence::l2_response_reset_epoch,
            mem_access_base_sequence::dcache_owner_generation,1);
        require(!data.vector_oldest_external_wait_expected(),"actual D backpressure allowed external wait");
        fixture();provider.invalidate(this);require(!expected(),"stopped publisher retained eligibility");
        fixture();provider.sample-=2;require(!expected(),"stale publisher retained eligibility");
        fixture();memblock_sync_pkg::clear_raw_monitor_queues();require(!expected(),"raw clear retained eligibility");
        // 缓存先允许后注入凭据poison，provider/执行/物理版本不变也必须立即拒绝。
        begin
            memblock_sync_pkg::dispatch_raw_vec_flow_t poisoned;
            longint unsigned diagnostic_version;
            fixture();require(data.vector_oldest_external_wait_expected() && rt.external_cache_valid,
                "receipt cache fixture not eligible");
            diagnostic_version=rt.external_diagnostic_version;
            poisoned=miss;poisoned.external_miss=0;poisoned.invalid_observation=1;
            adapter.apply_vector_flow_progress_raw(poisoned);
            require(rt.external_diagnostic_invalid[0] && !rt.external_cache_valid &&
                rt.external_diagnostic_version>diagnostic_version && !data.vector_oldest_external_wait_expected(),
                "receipt poison retained prior cached wait permission");
            allocation.generation++;allocation.sample_seq++;allocation.allocation_sample=allocation.sample_seq;
            adapter.apply_vector_flow_progress_raw(allocation);
            require(rt.external_diagnostic_invalid[0] && !data.vector_oldest_external_wait_expected(),
                "new ALLOC cleared epoch receipt poison");
        end
        // 新ALLOC本身清除旧缓存，尚未登记新输入时不得沿旧binding返回允许。
        fixture();require(data.vector_oldest_external_wait_expected() && rt.external_cache_valid,
            "new ALLOC cache fixture not eligible");
        allocation.generation++;allocation.sample_seq++;allocation.allocation_sample=allocation.sample_seq;
        adapter.apply_vector_flow_progress_raw(allocation);
        // 实际新ALLOC也同步更换硬件Merge观察代次；不能只改软件binding保留旧物理快照。
        memblock_sync_pkg::vector_merge_validity[allocation.slot].generation=allocation.generation;
        memblock_sync_pkg::vector_merge_validity[allocation.slot].allocation_sample=allocation.allocation_sample;
        memblock_sync_pkg::vector_external_validity_version++;
        require(!rt.external_cache_valid && rt.load_request_receipts.num()==0 &&
            !data.vector_oldest_external_wait_expected(),"new ALLOC retained allowed cache without new receipt");
        check_snapshot_filter();
        data.reset_all_tables(1);mem_access_base_sequence::dcache_owner_generation=saved_owner;
        `uvm_info("VEC_EXTERNAL_SOFT_PASS",$sformatf("%0d assertions PASS; software-only",checks),UVM_LOW)
    endtask
endclass
class memblock_vector_external_wait_soft_vseq extends virtual_base_sequence;
    `uvm_object_utils(memblock_vector_external_wait_soft_vseq)
    function new(string name="memblock_vector_external_wait_soft_vseq");super.new(name);endfunction
    virtual task body();
        soft_test_vector_external_wait_sequence seq;
        seq=soft_test_vector_external_wait_sequence::type_id::create("external_soft");seq.start(null);
    endtask
endclass
// 独立软件负向：目标永久QUEUED，背景source不断变化；原30000000ns全局timer必须真实FAIL。
class soft_test_vector_external_timeout_sequence extends soft_test_vector_external_wait_sequence;
    `uvm_object_utils(soft_test_vector_external_timeout_sequence)
    function new(string name="soft_test_vector_external_timeout_sequence");super.new(name);endfunction
    function void consume_idle_samples();
        memblock_sync_pkg::dispatch_raw_cancel_snapshot_t cancel_raw;
        memblock_sync_pkg::dispatch_raw_ctrl_t ctrl_raw;
        while(memblock_sync_pkg::pop_raw_cancel_snapshot(cancel_raw))
            require(cancel_raw.lq_deq_count==0 && cancel_raw.sq_deq_count==0 &&
                    cancel_raw.lq_cancel_count==0 && cancel_raw.sq_cancel_count==0,
                    "negative timeout fixture received real DUT event");
        while(memblock_sync_pkg::pop_raw_ctrl(ctrl_raw))
            require(ctrl_raw.lq_deq==0 && ctrl_raw.sq_deq==0 && !ctrl_raw.memory_violation_valid,
                    "negative timeout fixture received semantic ctrl event");
    endfunction
    virtual task body();
        memblock_sync_pkg::vector_merge_validity_t merge;
        longint unsigned activity_token;
        seq_csr_common::init();data=common_data_transaction::get();ctrl=lsq_ctrl_model::get();
        mem_access_base_sequence::dcache_owner_generation=100;
        activity_token=2000;fixture();watchdog.idle_count=5999;merge=memblock_sync_pkg::vector_merge_validity[4];
        `uvm_info("VEC_EXTERNAL_EXPECT_TIMEOUT","software-only negative: never return; original PH_TIMEOUT must FAIL, no catcher",UVM_LOW)
        forever begin
            // 软件观察producer持续发布同一代凭据；与真实DUT及RTL覆盖无关。
            memblock_sync_pkg::vector_merge_validity[4]=merge;
            memblock_sync_pkg::vector_mshr_validity[3]='{valid:1,line_addr:48'h80001000,generation:3,allocation_sample:11};
            memblock_sync_pkg::vector_external_a[3]='{valid:1,source:3,line_addr:48'h80001000,
                accept_sample:14,mshr_generation:3,mshr_allocation_sample:11,
                raw_version:memblock_sync_pkg::vector_flow_observation_version};
            memblock_sync_pkg::vector_external_capture_valid=1;
            memblock_sync_pkg::vector_external_capture_sample=memblock_sync_pkg::peek_current_dut_global_sample();
            responses[4]=responses[3];responses[4].source=4;responses[4].line_addr+=64;
            responses[4].token=++activity_token;responses[4].source_generation=activity_token;
            responses[4].accept_sample=memblock_sync_pkg::peek_current_dut_global_sample();
            publish_responses();watchdog.dispatch_sample_complete();watchdog.dispatch_finish_sample_diagnostic();
            if(watchdog.idle_count!=5999) `uvm_fatal("VEC_EXTERNAL_NEGATIVE","background traffic changed held local age")
            #5ns;consume_idle_samples();
        end
    endtask
endclass
class memblock_vector_external_timeout_negative_vseq extends virtual_base_sequence;
    `uvm_object_utils(memblock_vector_external_timeout_negative_vseq)
    function new(string name="memblock_vector_external_timeout_negative_vseq");super.new(name);endfunction
    virtual task body();
        soft_test_vector_external_timeout_sequence seq;
        seq=soft_test_vector_external_timeout_sequence::type_id::create("external_timeout_negative");seq.start(null);
    endtask
endclass
`endif
