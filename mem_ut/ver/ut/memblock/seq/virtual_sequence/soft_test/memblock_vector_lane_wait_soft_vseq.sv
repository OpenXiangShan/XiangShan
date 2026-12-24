`ifndef MEMBLOCK_VECTOR_LANE_WAIT_SOFT_VSEQ__SV
`define MEMBLOCK_VECTOR_LANE_WAIT_SOFT_VSEQ__SV
// 抽象职责：沿用实际observer/adapter/driver的软件夹具，核验有序等待许可及严格拒绝边界。
// 人工MISS和provider仅为软件合同验证；真实DUT验收仍分别运行两个原始1000宏场景。
class soft_test_vector_lane_wait_sequence extends soft_test_vector_lane_ready_sequence;
    `uvm_object_utils(soft_test_vector_lane_wait_sequence)
    memblock_vector_external_snapshot_provider provider;
    memblock_vector_external_response_t records[16];
    memblock_vector_runtime rt;
    memblock_sync_pkg::dispatch_raw_vec_flow_t miss;
    function new(string name="soft_test_vector_lane_wait_sequence");super.new(name);endfunction
    function void response_snapshot(input bit blocked=0);
        provider.publish(this,records,tick,memblock_sync_pkg::vector_flow_observation_version,
            mem_access_base_sequence::l2_response_reset_epoch,
            mem_access_base_sequence::dcache_owner_generation,blocked);
    endfunction
    function void wait_fixture();
        lane_fixture();rt=data.vec_runtime_table[0];rt.is_ordered=1;
        provider=new();data.vector_external_provider=provider;
        foreach(records[i]) records[i]='0;
        mon.captured_ordered_wait='0;mon.captured_ordered_wait[0]=mon.decode_lane_ordered_wait(3,2);
        mon.mshr_owner[3]='{valid:1,line_addr:48'h80001000,generation:3,allocation_sample:11};
        publish_group(15);
        memblock_sync_pkg::vector_external_a[3]='{valid:1,source:3,line_addr:48'h80001000,
            accept_sample:14,mshr_generation:3,mshr_allocation_sample:11,
            raw_version:memblock_sync_pkg::vector_flow_observation_version};
        records[3]='0;records[3].valid=1;records[3].phase=MEMBLOCK_EXTERNAL_QUEUED;
        records[3].source=3;records[3].line_addr=48'h80001000;records[3].accept_sample=14;
        records[3].token=1126;records[3].source_generation=2;
        records[3].reset_epoch=mem_access_base_sequence::l2_response_reset_epoch;
        records[3].owner_generation=mem_access_base_sequence::dcache_owner_generation;
        response_snapshot();
        miss=flow;miss.external_miss=1;miss.handled_by_mshr=1;miss.mshr_id=3;
        miss.mshr_generation=3;miss.mshr_allocation_sample=11;miss.miss_paddr=48'h80001000;
        send_raw(miss);
        require(rt.external_key_count[0]==1 && rt.external_completed_count[0]==0 &&
            rt.load_flow_budget[0]==8 && rt.load_flow_completed[0]==0,"single ordered MISS fixture");
    endfunction
    // 抽象职责：只在软件夹具建立兄弟DATA真实FAULT，当前held通过正式预留仍可发送。
    // 保留uid0 blocker及原uid1，不重建它们；所有执行状态只由正式事件入口推进。
    function void sibling_fault_held_fixture();
        main_control_transaction tr;
        memblock_vec_issue_item_t item;
        memblock_vec_runtime_event_t ev;
        memblock_vector_runtime sibling;
        wait_fixture();
        tr=install(2,MEMBLOCK_VEC_FORM_NORMAL,0,1,8);route_members(2);
        sibling=data.vec_runtime_table[2];
        require(sibling.dynamic_epoch==0 && sibling.data_uop_num==2,"sibling fixture requires fresh two-DATA load");
        item='{uid:2,dynamic_epoch:0,vuopIdx:0,kind:MEMBLOCK_VEC_ISSUE_DATA,replay_seq:0};
        require(data.reserve_vector_issue(item,0,ctrl.lq_deq_ptr,1),"sibling DATA0 reservation");
        accept_item(item,0,10);ev=event_for(MEMBLOCK_VEC_FAULT,2,0);ev.exception_vec=24'h20;
        require(data.apply_vector_runtime_event(ev)==MEMBLOCK_VEC_APPLIED,"formal sibling FAULT rejected");
        item.vuopIdx=1;
        require(data.reserve_vector_issue(item,0,ctrl.lq_deq_ptr,1),"held DATA1 reservation");
        held.item_by_lane[0]=item;held.occupied[0]=1;
        sample.held_rob_flag=sibling.rob_key.flag;sample.held_rob_value=sibling.rob_key.value;
        sample.held_uop_idx=1;mon.decode_lane_blocker(sample,0,captured[0]);
        publish_group(15);memblock_sync_pkg::dut_sample_seq=15;response_snapshot();
        require(sibling.fault_count==1 && data.get_status(2).fault && data.get_status(2).exception_pending &&
            sibling.uop[0].fault && !sibling.uop[1].fault && data.vector_can_issue(2,0,1),
            "formal macro fault incorrectly canceled current held member");
        // 先用原合法响应建立绑定，再允许负例破坏token，不能把首见新token当作换代。
        age=4999;settle();
        require(age==4999 && rt.external_dependencies[rt.last_handled_miss_key[0]].bound &&
            rt.external_dependencies[rt.last_handled_miss_key[0]].response.token==1126,
            "sibling fixture must bind original healthy token before mutation");
    endfunction
    task test_sibling_fault_local_wait();
        memblock_vector_runtime sibling;
        process diagnostic_process;
        string randstate;
        int unsigned count_before,wb_before,released_before;
        sibling_fault_held_fixture();sibling=data.vec_runtime_table[2];
        count_before=rt.completed_load_flow_count;wb_before=rt.written_back_count;released_before=rt.released_count;
        require(held.lane_held_sibling_fault_can_wait(0),"eligible held sibling exception denied");
        age=4999;
        for(int unsigned i=0;i<7000;i++) begin
            memblock_sync_pkg::dut_sample_seq=16+i;publish_group(16+i);response_snapshot();
            diagnostic_process=process::self();randstate=diagnostic_process.get_randstate();settle();
            require(age==4999 && diagnostic_process.get_randstate()==randstate,
                "sibling exception WAIT reset/incremented age or consumed RNG");
        end
        require(rt.completed_load_flow_count==count_before && rt.written_back_count==wb_before &&
            rt.released_count==released_before && sibling.fault_count==1 && sibling.uop[0].fault &&
            sibling.uop[1].fire_count==0 && sibling.uop[1].issue_pending && sibling.uop[1].send_reserved,
            "sibling exception WAIT manufactured execution/resource progress");
        require(!held.dispatch_lane_blocker_external_wait(0,tick),"consumed local qualification reused");
        // 正式blocked FLOW仍由原local progress清龄，兄弟fault不冒充FLOW。
        flow=miss;flow.external_miss=0;flow.sample_seq=tick+1;send_raw(flow);
        memblock_sync_pkg::dut_sample_seq=tick+1;publish_group(tick+1);response_snapshot();settle();
        require(age==0 && held.lane_blocker_renewals[0]==1,"real blocked FLOW renewal lost with sibling fault");
        for(int unsigned mode=0;mode<43;mode++) begin
            sibling_fault_held_fixture();sibling=data.vec_runtime_table[2];
            case(mode)
                0:sibling.uop[1].fault=1;
                1:sibling.uop[1].terminal=1;
                2:sibling.uop[1].written_back=1;
                3:sibling.uop[1].canceled=1;
                4:sibling.uop[1].replay_pending=1;
                5:sibling.uop[1].issue_pending=0;
                6:sibling.uop[1].issue_accepted=1;
                7:sibling.uop[1].send_reserved=0;
                8:sibling.uop[1].send_lane_valid=0;
                9:sibling.uop[1].send_lane=1;
                10:sibling.uop[1].replay_seq++;
                11:held.item_by_lane[0].dynamic_epoch++;
                12:sibling.is_store=1;
                13:sibling.is_fof=1;
                14:sibling.is_ordered=1;
                15:sibling.replay_pending_count=1;
                16:data.get_status(2).fault=0;
                17:data.get_status(2).exception_pending=0;
                18:sibling.fault_count=0;
                19:data.active_redirect.valid=1;
                20:data.flush_in_progress=1;
                21:data.global_stop_prepare_requested=1;
                22:data.global_stop_requested=1;
                23:data.redirect_deleted_owner_window_active=1;
                24:sibling.uop[1].range_confirmed=0;
                25:sibling.uop[1].initial_routed=0;
                26:data.get_status(2).replay_pending=1;
                27:data.get_status(2).rob_commit=1;
                28:data.get_status(2).issue_killed=1;
                29:data.get_status(2).flushed=1;
                30:data.get_status(2).redirect_pending=1;
                31:data.get_status(2).active=0;
                32:held.item_by_lane[0].kind=MEMBLOCK_VEC_ISSUE_TAIL;
                33:records[3].phase=MEMBLOCK_EXTERNAL_DRIVEN;
                34:records[3].phase=MEMBLOCK_EXTERNAL_UNKNOWN;
                35:records[3].token++;
                36:memblock_sync_pkg::vector_mshr_validity[3].generation++;
                37:memblock_sync_pkg::vector_external_a[3].valid=0;
                38:rt.fault_count=1;
                39:rt.uop[0].fault=1;
                40:memblock_sync_pkg::vector_lane_ordered_wait[0]=0;
                41:memblock_sync_pkg::vector_external_capture_valid=0;
                42:held.item_by_lane[0].vuopIdx=2;
            endcase
            response_snapshot();expect_boundary($sformatf("invalid held sibling gate%0d bypassed5000",mode));
        end
        `uvm_info("VEC_SIBLING_FAULT_WAIT_SOFT_PASS","formal sibling FAULT, 7000 current samples, member rejection and unchanged5000 complete",UVM_LOW)
    endtask
    // 抽象职责：先建立真实lane基线，再经原adapter接收更晚的首次handled MISS。
    // 人工输入只限软件专项；A/provider目标source均无记录，不能借QUEUED保龄通过。
    function void first_mshr_fixture(input bit consume_raw=1);
        lane_fixture();rt=data.vec_runtime_table[0];rt.is_ordered=1;
        require(data.reserve_vector_issue(held.item_by_lane[0],0,ctrl.lq_deq_ptr,1),
            "first MSHR held reservation");
        provider=new();data.vector_external_provider=provider;
        foreach(records[i]) records[i]='0;
        mon.captured_ordered_wait='0;mon.captured_ordered_wait[0]=1;
        memblock_sync_pkg::dut_sample_seq=15;publish_group(15);response_snapshot();
        age=100;settle();require(age==101 && held.lane_progress_baseline[0].established_sample==15,
            "first MSHR baseline gave progress");
        mon.mshr_owner[3]='{valid:1,line_addr:48'h80001000,generation:3,allocation_sample:16};
        memblock_sync_pkg::dut_sample_seq=17;publish_group(17);response_snapshot();
        miss=flow;miss.sample_seq=17;miss.external_miss=1;miss.handled_by_mshr=1;
        miss.mshr_id=3;miss.mshr_generation=3;miss.mshr_allocation_sample=16;
        miss.miss_paddr=48'h80001000;send_raw(miss,consume_raw);
        require(!memblock_sync_pkg::vector_external_a[3].valid && !records[3].valid,
            "pre-A fixture unexpectedly QUEUED");
    endfunction
    task test_first_mshr_progress();
        memblock_vector_external_dependency_t dependency;
        memblock_sync_pkg::dispatch_raw_vec_flow_t changed;
        memblock_vec_issue_item_t saved;
        process diagnostic_process;
        string key,request_key,randstate;
        int unsigned caught_before;
        first_mshr_fixture();key=rt.last_handled_miss_key[0];
        require(rt.external_dependencies[key].first_wait_sample==17 &&
            rt.external_dependencies[key].miss.request_sample==11,"first MSHR formal receipt not bound");
        diagnostic_process=process::self();randstate=diagnostic_process.get_randstate();
        age=4999;settle();
        require(age==0 && rt.external_dependencies[key].local_mshr_progress_consumed==2'b01 &&
            rt.completed_load_flow_count==0 && rt.written_back_count==0 && rt.released_count==0 &&
            diagnostic_process.get_randstate()==randstate,"first MSHR stage not isolated from execution/RNG");
        settle();require(age==1,"same first MSHR sample renewed twice");
        repeat(5) send_raw(miss);
        age=4999;expect_boundary("duplicate handled MISS renewed stage");
        require(rt.external_dependencies[key].local_mshr_progress_consumed==1,"duplicate MISS lost consumed bit");
        // 跨MSHR代次的正式MISS必须保留额度；未消费时也不能冒充首次接受。
        for(int unsigned used=0;used<2;used++) begin
            first_mshr_fixture();key=rt.last_handled_miss_key[0];
            if(used) settle();
            changed=miss;changed.sample_seq=18;changed.mshr_generation=4;changed.mshr_allocation_sample=18;
            mon.mshr_owner[3]='{valid:1,line_addr:48'h80001000,generation:4,allocation_sample:18};
            memblock_sync_pkg::dut_sample_seq=18;publish_group(18);response_snapshot();send_raw(changed);
            require(rt.external_dependencies[key].first_wait_sample==17 &&
                rt.external_dependencies[key].local_mshr_progress_consumed==used,"MSHR replacement restored budget");
            expect_boundary("MSHR replacement counted as first acceptance");
        end
        first_mshr_fixture();settle();key=rt.last_handled_miss_key[0];
        mon.captured_ordered_wait[0]=0;publish_group(18);memblock_sync_pkg::dut_sample_seq=18;response_snapshot();
        expect_boundary("qualification loss gave progress");
        mon.captured_ordered_wait[0]=1;publish_group(19);memblock_sync_pkg::dut_sample_seq=19;response_snapshot();
        expect_boundary("qualification restored consumed stage");
        // held身份往返和replay号变化只重建baseline，不能清同访问额度。
        first_mshr_fixture();settle();key=rt.last_handled_miss_key[0];saved=held.item_by_lane[0];
        held.item_by_lane[0].replay_seq++;data.vec_runtime_table[1].uop[0].replay_seq++;
        publish_group(18);memblock_sync_pkg::dut_sample_seq=18;response_snapshot();
        expect_boundary("new held replay claimed prior stage");
        held.item_by_lane[0]=saved;data.vec_runtime_table[1].uop[0].replay_seq=0;
        publish_group(19);memblock_sync_pkg::dut_sample_seq=19;response_snapshot();
        expect_boundary("restored held claimed prior stage");
        require(rt.external_dependencies[key].local_mshr_progress_consumed==1,"held change cleared epoch-level bit");
        first_mshr_fixture(0);expect_boundary("unconsumed raw counted as stage");
        adapter.service_vector_flow_progress();age=4999;settle();require(age==0,"later adapter consumption lost stage");
        // 每次构造未消费的新阶段，然后只破坏一项必要门槛，仍在原5000失败。
        for(int unsigned mode=0;mode<45;mode++) begin
            first_mshr_fixture();key=rt.last_handled_miss_key[0];dependency=rt.external_dependencies[key];
            request_key=rt.load_request_key(dependency.miss);
            case(mode)
                0:dependency.local_mshr_progress_consumed[0]=1;
                1:held.lane_progress_baseline[0].established_sample=17;
                2:held.lane_progress_baseline[0].established_sample=18;
                3:begin dependency.first_wait_sample=18;dependency.miss.sample_seq=18;end
                4:dependency.completed=1;
                5:dependency.has_miss=0;
                6:dependency.miss.handled_by_mshr=0;
                7:dependency.miss.request_sample++;
                8:dependency.miss.generation++;
                9:dependency.miss.observation_version++;
                10:dependency.miss.sample_flush_epoch++;
                11:dependency.miss.mshr_id=16;
                12:memblock_sync_pkg::vector_mshr_validity[3].valid=0;
                13:memblock_sync_pkg::vector_mshr_validity[3].generation++;
                14:memblock_sync_pkg::vector_mshr_validity[3].allocation_sample++;
                15:memblock_sync_pkg::vector_mshr_validity[3].line_addr+=64;
                16:rt.load_request_receipts.delete(request_key);
                17:rt.load_request_receipts[request_key].vaddr++;
                18:rt.load_request_receipts[request_key].sample_seq++;
                19:rt.external_diagnostic_invalid[0]=1;
                20:rt.fault_count=1;
                21:rt.replay_pending_count=1;
                22:rt.is_ordered=0;
                23:rt.is_fof=1;
                24:rt.external_key_count[0]++;
                25:data.active_redirect.valid=1;
                26:data.flush_in_progress=1;
                27:data.global_stop_prepare_requested=1;
                28:data.global_stop_requested=1;
                29:data.redirect_deleted_owner_window_active=1;
                30:data.vec_runtime_table[1].uop[0].send_reserved=0;
                31:data.vec_runtime_table[1].uop[0].send_lane=1;
                32:data.vec_runtime_table[1].uop[0].issue_accepted=1;
                33:data.vec_runtime_table[1].uop[0].fault=1;
                34:data.vec_runtime_table[1].uop[0].replay_pending=1;
                35:held.item_by_lane[0].dynamic_epoch++;
                36:begin
                    mon.captured_ordered_wait[0]=0;mon.revoke_changed_lane_blockers(captured);
                    require(!memblock_sync_pkg::vector_lane_ordered_wait[0],"software stop exit must publish revocation");
                end
                37:memblock_sync_pkg::vector_external_capture_valid=0;
                38:provider.invalidate(this);
                39:response_snapshot(1);
                40:memblock_sync_pkg::dut_sample_seq=18;
                41:rt.load_flow_allocation[0].dynamic_epoch++;
                42:rt.uop[0].last_fire_lane=1;
                43:rt.uop[0].written_back=1;
                44:rt.load_request_receipts[request_key].mask^=1;
            endcase
            rt.external_dependencies[key]=dependency;
            expect_boundary($sformatf("invalid first MSHR stage mode%0d",mode));
        end
        first_mshr_fixture();require(!held.dispatch_lane_blocker_progress(1,1,tick),"lane0 stage credited lane1");
        require(!held.lane_local_first_mshr_progress(0,0,tick),"nonpending stage allowed");
        require(!held.lane_local_first_mshr_progress(2,1,tick),"out-of-range lane stage allowed");
        age=4999;settle(0);require(age==0,"nonpending age semantics changed");
        first_mshr_fixture();settle();held.memblock_dispatch_ready_timeout=0;
        age=4999;settle();require(age==5000,"zero timeout semantics changed after stage");
        // 真正无后续推进时仍在清龄后的第5000拍失败，不能成为永久pre-A豁免。
        first_mshr_fixture();settle();caught_before=errors.caught;errors.expected++;
        repeat(5000) settle();
        require(age==5000 && errors.caught==caught_before+1 && errors.expected==0,
            "pre-A stage disabled original5000 no-progress boundary");
        `uvm_info("VEC_LOCAL_FIRST_MSHR_SOFT_PASS","first formal acceptance once; duplicate/replacement/held and strict negative cases; original5000 preserved",UVM_LOW)
    endtask
    virtual task body();
        uvm_component component;
        memblock_sync_pkg::dispatch_raw_vec_flow_t changed;
        memblock_vector_external_dependency_t dependency;
        string key,old_key;
        longint unsigned saved_owner;
        int unsigned holds_before;
        bit unused_progress;
        seq_csr_common::init();data=common_data_transaction::get();ctrl=lsq_ctrl_model::get();
        // 软件入口未启动真实DCache owner，人工代际只限本专项，结束恢复原值。
        saved_owner=mem_access_base_sequence::dcache_owner_generation;
        mem_access_base_sequence::dcache_owner_generation=100;
        scheduler=memblock_vector_issue_scheduler::type_id::create("lane_wait_scheduler");
        component=uvm_root::get().find("uvm_test_top.env.u_vector_merge_observer.mon");
        require($cast(mon,component) && !mon.cfg.capture_enabled,"actual passive monitor required");
        component=uvm_root::get().find("uvm_test_top.env.u_vecissue_agent_agent.drv");
        require($cast(drv,component),"actual driver required");
        errors=new();uvm_report_cb::add(null,errors);

        wait_fixture();age=4999;settle();
        require(age==4999 && held.lane_external_wait_holds[0]==1 && held.lane_blocker_renewals[0]==0,
            "exact QUEUED must hold age, not grant progress or a new window");
        key=rt.last_handled_miss_key[0];dependency=rt.external_dependencies[key];
        require(dependency.bound && dependency.response.token==1126,"diagnostic response binding missing");
        repeat(5) begin settle();require(age==4999,"repeated wait changed age");end
        require(rt.completed_load_flow_count==0 && rt.written_back_count==0 && rt.released_count==0,
            "external wait manufactured execution/resource progress");
        // 许可必须由本次同步progress核验产生，不能单独调用或跨lane/sample领取。
        require(!held.dispatch_lane_blocker_external_wait(0,tick),"consumed qualification reused");
        unused_progress=held.dispatch_lane_blocker_progress(0,1,tick);
        require(!held.dispatch_lane_blocker_external_wait(1,tick),"cross lane qualification reused");
        require(!held.dispatch_lane_blocker_external_wait(0,tick+1),"cross sample qualification reused");

        wait_fixture();age=100;settle();key=rt.last_handled_miss_key[0];
        repeat(5) send_raw(miss);
        require(rt.external_dependencies.num()==1 && rt.last_handled_miss_key[0]==key,
            "repeated handled MISS expanded index/map");
        settle();require(age==100,"duplicate MISS counted as progress");
        changed=miss;changed.external_miss=0;changed.sample_seq=16;
        send_raw(changed);mon.captured_ordered_wait[0]=0;publish_group(16);response_snapshot();
        age=4999;settle();require(age==0 && held.lane_blocker_renewals[0]==1,
            "stop to send changed identity and lost real FLOW renewal");
        expect_boundary("completed key permitted external wait");
        changed=miss;changed.sample_seq=17;send_raw(changed);
        require(rt.last_handled_miss_key[0]==key && !rt.external_dependencies[key].has_miss,
            "completed MISS reopened last-key dependency");

        wait_fixture();age=30;settle();key=rt.last_handled_miss_key[0];
        records[3].token++;response_snapshot();expect_boundary("bound dependency switched token");
        require(rt.external_dependencies[key].response.token==1126,"bound token overwritten");
        wait_fixture();age=30;settle();records[3].source_generation++;
        response_snapshot();expect_boundary("bound source generation switched");

        // 每项从完整合法基线出发，只破坏一个必要条件，仍恰在5000触发原fatal。
        for(int unsigned mode=0;mode<38;mode++) begin
            wait_fixture();
            case(mode)
                0: records[3].valid=0;
                1: records[3].phase=MEMBLOCK_EXTERNAL_DRIVEN;
                2: records[3].phase=MEMBLOCK_EXTERNAL_UNKNOWN;
                3: records[3].source=4;
                4: records[3].line_addr+=64;
                5: records[3].accept_sample++;
                6: records[3].token=0;
                7: records[3].source_generation=0;
                8: records[3].reset_epoch++;
                9: records[3].owner_generation++;
                10: memblock_sync_pkg::vector_mshr_validity[3].generation++;
                11: memblock_sync_pkg::vector_mshr_validity[3].allocation_sample++;
                12: memblock_sync_pkg::vector_mshr_validity[3].line_addr+=64;
                13: memblock_sync_pkg::vector_mshr_validity[3].valid=0;
                14: memblock_sync_pkg::vector_external_a[3].mshr_generation++;
                15: memblock_sync_pkg::vector_external_a[3].source=4;
                16: memblock_sync_pkg::vector_external_a[3].valid=0;
                17: memblock_sync_pkg::vector_external_a[3].accept_sample=10;
                18: rt.is_ordered=0;
                19: rt.is_fof=1;
                20: rt.is_store=1;
                21: data.vec_runtime_table[1].is_fof=1;
                22: data.vec_runtime_table[1].is_store=1;
                23: rt.fault_count=1;
                24: rt.replay_pending_count=1;
                25: rt.external_diagnostic_invalid[0]=1;
                26: rt.external_completed_count[0]=1;
                27: rt.last_handled_miss_key[0]="missing";
                28: memblock_sync_pkg::vector_lane_ordered_wait[0]=0;
                29: data.active_redirect.valid=1;
                30: data.flush_in_progress=1;
                31: held.item_by_lane[0].kind=MEMBLOCK_VEC_ISSUE_TAIL;
                32: rt.uop[0].fire_count=0;
                33: rt.uop[0].last_fire_lane=1;
                34: rt.load_flow_allocation[0].dynamic_epoch++;
                35: held.item_by_lane[0].dynamic_epoch++;
                36: memblock_sync_pkg::vector_external_capture_valid=0;
                37: tick=20;
            endcase
            response_snapshot();expect_boundary($sformatf("invalid ordered wait mode%0d",mode));
        end
        wait_fixture();response_snapshot(1);expect_boundary("actual D backpressure permitted WAIT");
        wait_fixture();provider.invalidate(this);expect_boundary("invalid provider permitted WAIT");
        wait_fixture();changed=miss;changed.vaddr+=8;changed.elem_idx++;send_raw(changed);
        require(rt.external_key_count[0]==2,"two outstanding fixture missing second access");
        expect_boundary("multiple unfinished accesses permitted WAIT");
        old_key=rt.last_handled_miss_key[0];changed.external_miss=0;changed.sample_seq=16;
        send_raw(changed);publish_group(16);response_snapshot();settle(); // 唯一真实FLOW可清龄。
        require(rt.external_key_count[0]-rt.external_completed_count[0]==1 &&
                rt.last_handled_miss_key[0]==old_key,"completed-last-key fixture");
        expect_boundary("completed last index substituted a different unresolved access");
        wait_fixture();changed=miss;changed.handled_by_mshr=0;changed.vaddr+=8;send_raw(changed);
        require(rt.external_key_count[0]==1,"unhandled MISS changed formal index");
        key=rt.last_handled_miss_key[0];dependency=rt.external_dependencies[key];
        dependency.miss.uop_idx=1;rt.external_dependencies[key]=dependency;
        expect_boundary("different DATA dependency permitted WAIT");
        wait_fixture();key=rt.last_handled_miss_key[0];dependency=rt.external_dependencies[key];
        dependency.miss.generation++;rt.external_dependencies[key]=dependency;
        expect_boundary("old Merge generation permitted WAIT");

        // 新许可不能在anchor前置位；撤销必须在anchor前生效，且不破坏FLOW身份。
        wait_fixture();settle();mon.captured_ordered_wait[0]=0;
        mon.revoke_changed_lane_blockers(captured);
        require(memblock_sync_pkg::vector_lane_blocker[0].valid &&
            !memblock_sync_pkg::vector_lane_ordered_wait[0],"stop exit revoked FLOW or retained WAIT");
        expect_boundary("pre-anchor stop exit retained wait");
        mon.captured_ordered_wait[0]=1;mon.revoke_changed_lane_blockers(captured);
        require(!memblock_sync_pkg::vector_lane_ordered_wait[0],"new wait granted before anchor");
        publish_group(15);response_snapshot();age=4999;settle();require(age==4999,"anchor did not publish wait");
        mon.revoke_lane_blockers_for_allocation(4);
        require(!memblock_sync_pkg::vector_lane_ordered_wait[0],"ALLOC retained old wait permit");
        expect_boundary("new ALLOC retained old wait");
        wait_fixture();mon.begin_flow_observation(0);
        require(!memblock_sync_pkg::vector_lane_ordered_wait[0],"capture stop retained permit");
        expect_boundary("capture stop retained wait");
        wait_fixture();memblock_sync_pkg::clear_raw_monitor_queues();
        require(!memblock_sync_pkg::vector_lane_ordered_wait[0],"raw clear retained permit");
        expect_boundary("raw clear retained wait");

        require(!mon.decode_lane_ordered_wait(3'bx11,2),"unknown type granted wait");
        require(!mon.decode_lane_ordered_wait(3,2'bz0),"unknown stop granted wait");
        require(!mon.decode_lane_ordered_wait(2,2) && !mon.decode_lane_ordered_wait(3,1),
            "unordered or send state granted wait");
        wait_fixture();settle();mon.captured_ordered_wait[0]=mon.decode_lane_ordered_wait(3'bxxx,2'bxx);
        mon.revoke_changed_lane_blockers(captured);changed=flow;changed.sample_seq=16;
        send_raw(changed);publish_group(16);response_snapshot();age=4999;settle();
        require(age==0,"unknown new control broke existing real FLOW renewal");

        wait_fixture();held.memblock_dispatch_ready_timeout=0;records[3].valid=0;response_snapshot();
        age=4999;settle();require(age==5000,"zero timeout disabled semantics changed");
        settle(0);require(age==0 && !held.lane_blocker_qualified[0],"nonpending kept qualification");
        test_sibling_fault_local_wait();
        test_first_mshr_progress();
        uvm_report_cb::delete(null,errors);mon.begin_flow_observation(0);reset_fixture();
        mem_access_base_sequence::dcache_owner_generation=saved_owner;
        `uvm_info("VEC_LANE_WAIT_SOFT_PASS",$sformatf("%0d assertions PASS; expected_boundary_fatals=%0d; software-only",checks,errors.caught),UVM_LOW)
    endtask
endclass
class memblock_vector_lane_wait_soft_vseq extends virtual_base_sequence;
    `uvm_object_utils(memblock_vector_lane_wait_soft_vseq)
    function new(string name="memblock_vector_lane_wait_soft_vseq");super.new(name);endfunction
    virtual task body();
        soft_test_vector_lane_wait_sequence seq;
        seq=soft_test_vector_lane_wait_sequence::type_id::create("lane_wait_soft");seq.start(null);
    endtask
endclass
`endif
