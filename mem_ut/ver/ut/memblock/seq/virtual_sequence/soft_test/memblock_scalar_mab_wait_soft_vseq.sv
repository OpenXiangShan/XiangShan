`ifndef MEMBLOCK_SCALAR_MAB_WAIT_SOFT_VSEQ__SV
`define MEMBLOCK_SCALAR_MAB_WAIT_SOFT_VSEQ__SV
// 软件fixture通过正式年龄/消费入口验证同sample合同，不驱动RTL、不冒充真实MAB结果。
class soft_test_scalar_mab_wait_sequence extends soft_test_vector_issue_sequence;
    `uvm_object_utils(soft_test_scalar_mab_wait_sequence)
    memblock_vector_external_snapshot_provider provider;
    memblock_vector_external_response_t responses[16];
    memblock_vector_dispatch_xaction watchdog;
    memblock_vector_progress_expected_error errors;
    status_transaction status;
    longint unsigned sample_seq;
    function new(string name="soft_test_scalar_mab_wait_sequence");super.new(name);endfunction
    function void publish_provider(input bit blocked=0);
        provider.publish(this,responses,sample_seq,memblock_sync_pkg::vector_flow_observation_version,
            mem_access_base_sequence::l2_response_reset_epoch,
            mem_access_base_sequence::dcache_owner_generation,blocked);
    endfunction
    function void fixture(input memblock_uid_t owner_uid=0);
        main_control_transaction tr;
        memblock_vec_issue_item_t queued;
        memblock_sync_pkg::vector_scalar_mab_observation_t raw;
        data.reset_all_tables(owner_uid+1);ctrl.reset();
        tr=main_control_transaction::type_id::create("scalar_mab_fixture");
        tr.op_class=MEMBLOCK_OP_CLASS_INT_LOAD;apply_op_class_template(tr,MEMBLOCK_LSUOP_LD);
        require(owner_uid<=1,"MAB software fixture only supports head or immediate younger owner");
        tr.robIdx_flag=0;tr.robIdx_value=owner_uid;tr.lqIdx_value=owner_uid;
        tr.imm=0;tr.src_0=64'h8000101e;tr.vaddr=tr.src_0;
        data.set_main_transaction(owner_uid,tr);void'(data.init_status_for_uid(owner_uid));complete_fixture_main_table();
        if(owner_uid==1) begin
            status_transaction older;
            data.activate_uid(0,1,0);older=data.get_status(0);older.enq=1;older.load_dispatched=1;
        end
        data.activate_uid(owner_uid,1,0);data.main_table_ready=0;
        status=data.get_status(owner_uid);status.enq=1;status.load_dispatched=1;
        sample_seq=memblock_sync_pkg::peek_current_dut_global_sample();
        require(sample_seq>5,"MAB software fixture needs sampled startup");
        status.first_split_access='{default:'0};
        status.first_split_access.valid=1;status.first_split_access.uid=owner_uid;
        status.first_split_access.rob_key='{flag:0,value:8'(owner_uid)};
        status.first_split_access.dynamic_epoch=status.dynamic_epoch;
        status.first_split_access.reset_epoch=memblock_sync_pkg::get_l2tlb_current_reset_epoch();
        status.first_split_access.original_vaddr=tr.vaddr;status.first_split_access.request_vaddr=tr.vaddr;
        status.first_split_access.response_vaddr=tr.vaddr;
        status.first_split_access.request_sample_seq=sample_seq-4;
        status.first_split_access.data_sample_seq=sample_seq-1;
        status.first_split_access.response_sample_seq=sample_seq;status.first_split_access.response_need_replay=1;
        // 真实MISS的原RM正常取数eligibility可为0；不能要求它为1。
        status.first_split_access.data_cache_eligible=0;
        provider=new();data.vector_external_provider=provider;
        foreach(responses[i]) responses[i]='0;
        responses[3].valid=1;responses[3].phase=MEMBLOCK_EXTERNAL_QUEUED;responses[3].source=3;
        responses[3].line_addr=48'h80001000;responses[3].accept_sample=sample_seq-2;
        responses[3].token=1126;responses[3].source_generation=2;
        responses[3].reset_epoch=mem_access_base_sequence::l2_response_reset_epoch;
        responses[3].owner_generation=mem_access_base_sequence::dcache_owner_generation;
        publish_provider();
        memblock_sync_pkg::vector_mshr_validity[3]='{valid:1,line_addr:48'h80001000,generation:3,allocation_sample:sample_seq-3};
        memblock_sync_pkg::vector_external_a[3]='{valid:1,source:3,line_addr:48'h80001000,
            accept_sample:sample_seq-2,mshr_generation:3,mshr_allocation_sample:sample_seq-3,
            raw_version:memblock_sync_pkg::vector_flow_observation_version};
        raw='0;raw.valid=1;raw.has_miss=1;raw.state=3;raw.rob_value=owner_uid;
        raw.original_vaddr=tr.vaddr;raw.miss_vaddr=tr.vaddr;
        raw.paddr=48'h8000101e;raw.mshr_id=3;raw.mshr_generation=3;raw.mshr_allocation_sample=sample_seq-3;
        raw.sample_seq=sample_seq;raw.raw_version=memblock_sync_pkg::vector_flow_observation_version;
        raw.reset_epoch=memblock_sync_pkg::get_l2tlb_current_reset_epoch();
        memblock_sync_pkg::vector_scalar_mab=raw;
        memblock_sync_pkg::vector_external_capture_valid=1;memblock_sync_pkg::vector_external_capture_sample=sample_seq;
        data.split_observed_sample_seq=sample_seq;data.split_observed_reset_epoch=raw.reset_epoch;
        queued='{default:'0};queued.uid=7;data.vector_unordered_issue_q.push_back(queued);
        watchdog=memblock_vector_dispatch_xaction::type_id::create("scalar_mab_watchdog");
        watchdog.warn_cycles=6000;watchdog.idle_count=5999;errors.count=0;
    endfunction
    task finish_sample();
        realtime before_time;
        before_time=$realtime;
        watchdog.dispatch_sample_complete();
        require(watchdog.scalar_diagnostic_pending && watchdog.idle_count==5999,
                "diagnostic was aged before original drive stage");
        // 软件标记代表原drive已完成；真实driver调用顺序另由源码及原seed波形验收。
        watchdog.dispatch_finish_sample_diagnostic();
        require($realtime==before_time && !watchdog.scalar_diagnostic_pending,
                "diagnostic crossed physical time or did not settle");
    endtask
    task check_producer_order(input int unsigned order,input int unsigned nba_rounds=1,
        input memblock_external_phase_e final_phase=MEMBLOCK_EXTERNAL_QUEUED,input bit final_blocked=0);
        bit producer_entered,software_drive_done;
        realtime before_time;
        memblock_first_split_access_context_t saved_context;
        memblock_sync_pkg::vector_scalar_mab_observation_t saved_observation;
        fixture();before_time=$realtime;producer_entered=0;software_drive_done=0;
        saved_context=status.first_split_access;saved_observation=memblock_sync_pkg::vector_scalar_mab;
        case(order)
            1:begin status.first_split_access.valid=0;data.split_observed_sample_seq=sample_seq-1;end
            2:begin memblock_sync_pkg::vector_scalar_mab='0;memblock_sync_pkg::vector_external_capture_sample=sample_seq-1;end
            3:begin provider.sample=sample_seq-1;responses[3].phase=final_phase;end
        endcase
        watchdog.dispatch_sample_complete();
        require(watchdog.scalar_diagnostic_pending,"MAB diagnostic did not wait until post-drive hook");
        fork
            begin
                producer_entered=1;
                repeat(nba_rounds) uvm_wait_for_nba_region();
                require(software_drive_done,"producer resumed before simulated original drive");
                case(order)
                    1:begin status.first_split_access=saved_context;data.split_observed_sample_seq=sample_seq;end
                    2:begin memblock_sync_pkg::vector_scalar_mab=saved_observation;
                        memblock_sync_pkg::vector_external_capture_sample=sample_seq;end
                    3:publish_provider(final_blocked);
                endcase
            end
            begin
                wait(producer_entered);software_drive_done=1;
                watchdog.dispatch_finish_sample_diagnostic();
            end
        join
        require($realtime==before_time && watchdog.scalar_diagnostic_wait_rounds>0 &&
                watchdog.scalar_diagnostic_wait_rounds<=32,"NBA barrier time or round bound failed");
        if(final_phase==MEMBLOCK_EXTERNAL_QUEUED && !final_blocked) begin
            require(watchdog.idle_count==5999 && watchdog.scalar_diagnostic_holds==1 &&
                    errors.count==0 && data.scalar_mab_consumed_count==1,
                    $sformatf("producer order=%0d NBA=%0d did not settle exactly once",order,nba_rounds));
            watchdog.dispatch_finish_sample_diagnostic();
            require(watchdog.scalar_diagnostic_holds==1 && watchdog.idle_count==5999 &&
                    !data.consume_vector_scalar_mab_external_wait_sample(sample_seq),"same MISS consumed twice");
        end else require(watchdog.idle_count==6000 && errors.count==1 &&
                         data.scalar_mab_consumed_count==0,"old QUEUED bypassed current DRIVEN/backpressure");
    endtask
    // 发布者在32轮预算关闭之后再经一轮NBA发布，不能在同sample补领已经结算的年龄。
    task check_late_publisher();
        realtime before_time;
        fixture();before_time=$realtime;provider.sample=sample_seq-1;
        watchdog.dispatch_sample_complete();
        fork
            begin
                wait(watchdog.scalar_diagnostic_wait_rounds>=32 || !watchdog.scalar_diagnostic_pending);
                require(watchdog.scalar_diagnostic_wait_rounds==32,"late-publisher fixture did not reach original 32-round cap");
                wait(!watchdog.scalar_diagnostic_pending);
                uvm_wait_for_nba_region();publish_provider();
            end
            watchdog.dispatch_finish_sample_diagnostic();
        join
        require($realtime==before_time && watchdog.scalar_diagnostic_wait_rounds==32 &&
                watchdog.idle_count==6000 && errors.count==1 && data.scalar_mab_consumed_count==0,
                "publisher beyond 32 NBA rounds did not fail closed");
        watchdog.dispatch_finish_sample_diagnostic();
        require(watchdog.idle_count==6000 && data.scalar_mab_consumed_count==0,"late publisher claimed a second settlement");
    endtask
    // 正式采集函数共享的logic输入解码路径；不写VIF或DUT。
    function void check_capture_decode();
        vector_merge_observer_pkg::vector_merge_observer_monitor mon;
        vector_merge_observer_pkg::vector_merge_observer_monitor::scalar_mab_sample_t sample,baseline;
        memblock_sync_pkg::vector_scalar_mab_observation_t decoded;
        memblock_sync_pkg::vector_mshr_validity_t saved_mshr;
        uvm_component component;
        component=uvm_root::get().find("uvm_test_top.env.u_vector_merge_observer.mon");
        require($cast(mon,component),"software decoder real observer missing");
        require(!mon.cfg.capture_enabled,"software decoder fixture requires idle real observer");
        saved_mshr=mon.mshr_owner[3];
        baseline='0;baseline.mab_req_valid=1;baseline.mab_state=3;
        baseline.mab_trigger=4'hf; // 与真实标量MAB无动作编码一致，不能靠清零默认值。
        baseline.mab_original_vaddr=64'h8000101e;baseline.mab_response_vaddr=64'h8000101e;
        baseline.mab_response_valid=1;baseline.mab_handled=1;baseline.mab_causes=11'h10;
        baseline.mab_mshr=3;baseline.mab_paddr=48'h8000101e;
        mon.mshr_owner[3]='{valid:1,line_addr:48'h80001000,generation:3,allocation_sample:10};
        mon.decode_scalar_mab_observation(baseline,0,decoded);
        require(decoded.valid && decoded.has_miss && decoded.mshr_generation==3,"actual decoder rejected handled MISS");
        for(int unsigned scenario=0;scenario<31;scenario++) begin
            sample=baseline;
            mon.mshr_owner[3]='{valid:1,line_addr:48'h80001000,generation:3,allocation_sample:10};
            case(scenario)
                0:sample.mab_handled=0;
                1:sample.mab_causes=0;
                2:sample.mab_causes=11'h18;
                3:sample.mab_exceptions=8;
                4:sample.mab_wakeup=1;
                5:sample.mab_response_valid=0;
                6:sample.mab_response_nc=1;
                7:sample.mab_response_mmio=1;
                8:sample.mab_response_rob_value=1;
                9:sample.mab_cur_ptr=1;
                10:sample.mab_state=2;
                11:sample.mab_isvec=1;
                12:sample.mab_req_valid=0;
                13:mon.mshr_owner[3].valid=0;
                14:mon.mshr_owner[3].line_addr+=64;
                15:sample.mab_paddr='x;
                16:sample.mab_response_rob_value='z;
                17:sample.mab_req_valid='x;
                18:sample.mab_handled='x;
                19:sample.mab_wakeup='z;
                20:sample.mab_original_vaddr='x;
                22:sample.mab_causes='x;
                23:sample.mab_exceptions='z;
                24:sample.mab_mshr='x;
                25:sample.mab_rob_flag='x;
                26:sample.mab_uncache=1;
                27:sample.mab_exception=1;
                28:sample.mab_mshr=4;
                29:sample.mab_trigger=1;
                30:sample.mab_trigger='x;
            endcase
            mon.decode_scalar_mab_observation(sample,scenario==21,decoded);
            require(!decoded.has_miss,$sformatf("capture decode scenario %0d accepted",scenario));
        end
        for(int unsigned action=0;action<15;action++) begin
            sample=baseline;sample.mab_trigger=4'(action);
            mon.decode_scalar_mab_observation(sample,0,decoded);
            require(!decoded.has_miss,$sformatf("non-None trigger action %0d accepted",action));
        end
        sample=baseline;sample.mab_trigger='z;
        mon.decode_scalar_mab_observation(sample,0,decoded);
        require(!decoded.has_miss,"unknown trigger Z accepted");
        mon.mshr_owner[3]=saved_mshr;
    endfunction
    // 普通Replay软件夹具只人工构造observer输入，不驱动DUT。
    vector_merge_observer_pkg::vector_merge_observer_monitor replay_mon;
    vector_merge_observer_pkg::vector_merge_observer_monitor::scalar_cache_miss_sample_t replay_miss_input;
    vector_merge_observer_pkg::vector_merge_observer_monitor::scalar_replay_sample_t replay_inputs[72];
    memblock_sync_pkg::vector_scalar_replay_observation_t replay_misses[3];
    function void replay_fixture(input int unsigned slot=31);
        uvm_component component;
        fixture();
        data.main_table_by_uid[0].src_0=64'h80001018;data.main_table_by_uid[0].vaddr=64'h80001018;
        status.first_split_access.valid=0;
        status.load_issue_epoch=99;status.load_instance_flush_epoch_valid=1;
        status.load_instance_flush_epoch=memblock_sync_pkg::dispatch_flush_epoch;
        memblock_sync_pkg::vector_scalar_mab.valid=0;memblock_sync_pkg::vector_scalar_mab.has_miss=0;
        component=uvm_root::get().find("uvm_test_top.env.u_vector_merge_observer.mon");
        require($cast(replay_mon,component) && !replay_mon.cfg.capture_enabled,"Replay requires inactive real observer");
        replay_mon.observed_version=memblock_sync_pkg::vector_flow_observation_version;
        foreach(replay_mon.scalar_replay_trace[i]) begin replay_mon.scalar_replay_trace[i]='0;replay_mon.scalar_replay_locked[i]=0;end
        replay_mon.mshr_owner[3]=memblock_sync_pkg::vector_mshr_validity[3];
        replay_miss_input='0;replay_miss_input.valid=1;replay_miss_input.handled=1;
        replay_miss_input.causes=11'h10;replay_miss_input.trigger=4'hf;
        replay_miss_input.mshr=3;replay_miss_input.paddr=48'h80001018;
        foreach(replay_misses[i]) replay_misses[i]='0;
        replay_mon.decode_scalar_cache_miss(replay_miss_input,0,replay_misses[0]);
        require(replay_misses[0].valid,"real scalar MISS decoder did not resolve existing owner");
        foreach(replay_inputs[i]) replay_inputs[i]='0;
        replay_inputs[slot].allocated=1;replay_inputs[slot].blocking=1;
        replay_inputs[slot].mshr=3;replay_inputs[slot].causes=11'h10;
        replay_mon.publish_scalar_replay_observation(sample_seq,replay_misses,replay_inputs,0,0);
        replay_mon.cfg.scalar_owner_reader.note_publication(sample_seq);
        require(memblock_sync_pkg::vector_scalar_replay[0].valid && memblock_sync_pkg::vector_scalar_replay[0].replay_matched && data.scalar_replay_binding[0].valid &&
                !data.scalar_replay_binding[0].poisoned,"Replay fixture did not seal current response");
        foreach(replay_misses[i]) replay_misses[i]='0;
    endfunction
    // 抽象职责：复用正式Replay夹具，通过provider发布入口构造目标MSHR位于FIFO头或acquire-pending的pre-A状态。
    function void replay_pre_a_fixture(input bit target_at_head=1);
        memblock_sync_pkg::vector_pre_a_hardware_t hw;
        memblock_vector_a_admission_t previous,current;
        memblock_vector_pre_a_root_t root;
        memblock_vector_service_window_t window;
        replay_fixture();
        memblock_sync_pkg::vector_external_a[3]='0;
        responses[3]='0;
        data.scalar_replay_binding[0]='0;
        publish_provider();
        hw='0;hw.valid=1;hw.sample_seq=sample_seq;
        hw.raw_version=memblock_sync_pkg::vector_flow_observation_version;
        hw.internal_valid=1;hw.internal_ready=0;hw.internal_opcode=6;
        hw.internal_source=3;hw.internal_size=6;hw.internal_param=1;hw.internal_alias=0;
        hw.internal_address=48'h80001000;
        hw.external_valid=1;hw.external_ready=0;hw.fifo_full=1;
        hw.external_opcode=3'd6;hw.external_size=6;hw.external_param=0;hw.external_alias=2;
        if(target_at_head) begin
            hw.external_source=3;hw.external_address=48'h80001000;hw.acquire_pending=16'h0010;
        end else begin
            hw.external_source=4;hw.external_address=48'h80002000;hw.acquire_pending=16'h0008;
        end
        memblock_sync_pkg::vector_pre_a_hardware=hw;
        previous='0;previous.valid=1;previous.capacity_only=1;
        previous.sample_seq=sample_seq-1;previous.raw_version=hw.raw_version;
        previous.reset_epoch=mem_access_base_sequence::l2_response_reset_epoch;
        previous.owner_generation=mem_access_base_sequence::dcache_owner_generation;
        previous.drive_cycle=100;previous.opcode=4'd6;
        previous.source=hw.external_source;previous.address=hw.external_address;
        previous.alias_bits=hw.external_alias;previous.param=hw.external_param;
        previous.size=hw.external_size;
        previous.pool_count=MEMBLOCK_DUT_DCACHE_A_MAX_OUTSTANDING;
        previous.pool_limit=MEMBLOCK_DUT_DCACHE_A_MAX_OUTSTANDING;
        current=previous;current.sample_seq=sample_seq;current.drive_cycle=101;
        root='0;root.complete=1;root.valid=1;root.sample_seq=sample_seq;
        root.raw_version=hw.raw_version;root.reset_epoch=previous.reset_epoch;
        root.owner_generation=previous.owner_generation;
        root.previous=previous;root.current=current;
        root.eligible_now_count=1;root.service_cycle=101;root.due_cycle=121;
        window='0;window.valid=1;window.sample_seq=sample_seq;
        window.raw_version=root.raw_version;window.reset_epoch=root.reset_epoch;
        window.owner_generation=root.owner_generation;
        window.service_cycle=101;window.due_cycle=121;
        provider.publish_service_window(this,window);
        provider.publish_pre_a_root(this,root);
        memblock_sync_pkg::vector_scalar_lq_head_valid=1;
        memblock_sync_pkg::vector_scalar_lq_head_flag=0;
        memblock_sync_pkg::vector_scalar_lq_head_value=0;
        memblock_sync_pkg::record_normal_wait_freeze();
        require(!data.scalar_replay_binding[0].valid && !data.scalar_replay_binding[0].poisoned &&
            data.scalar_replay_binding[0].incarnation==memblock_sync_pkg::vector_scalar_replay[0].incarnation &&
            data.scalar_replay_binding[0].raw_version==memblock_sync_pkg::vector_scalar_replay[0].raw_version &&
            data.scalar_replay_binding[0].owner==memblock_sync_pkg::vector_scalar_replay[0].owner,
            "Replay pre-A fixture did not keep clean unsealed binding");
    endfunction
    function void republish_replay();
        replay_mon.publish_scalar_replay_observation(sample_seq,replay_misses,replay_inputs,0,0);
        replay_mon.cfg.scalar_owner_reader.note_publication(sample_seq);
    endfunction
    // 只构造尚未登记Replay的真实MISS输入；与正式双producer使用相同发布入口。
    function void provisional_replay_fixture(input bit provider_ready=1);
        replay_fixture();
        data.scalar_replay_binding[0]='0;
        replay_mon.scalar_replay_trace[0]='0;replay_mon.scalar_replay_locked[0]=0;
        foreach(replay_inputs[i]) replay_inputs[i]='0;
        replay_mon.decode_scalar_cache_miss(replay_miss_input,0,replay_misses[0]);
        if(!provider_ready) provider.sample=sample_seq-1;
        republish_replay();
        require(memblock_sync_pkg::vector_scalar_replay[0].valid &&
                !memblock_sync_pkg::vector_scalar_replay[0].replay_matched,
                "provisional MISS was lost or received premature Replay permission");
        foreach(replay_misses[i]) replay_misses[i]='0;
    endfunction
    // 软件中推进逻辑sample，不推进物理时间；各测试结束恢复全局sample。
    function void next_replay_sample(input int unsigned delta=1);
        memblock_sync_pkg::dut_sample_seq+=delta;
        sample_seq=memblock_sync_pkg::peek_current_dut_global_sample();
        memblock_sync_pkg::vector_scalar_mab.sample_seq=sample_seq;
        memblock_sync_pkg::vector_external_capture_sample=sample_seq;
        data.split_observed_sample_seq=sample_seq;
    endfunction
    function void replay_registration_boundary_checks();
        longint unsigned saved_sample,original_token;
        process current_process;
        string saved_rng;
        memblock_vector_scalar_cache_owner_reader reader;
        memblock_lq_key_t lq_key;
        vector_merge_observer_pkg::vector_merge_observer_monitor::scalar_replay_sample_t entry;
        replay_fixture();entry=replay_inputs[31];
        provisional_replay_fixture();original_token=responses[3].token;
        require(data.scalar_replay_binding[0].valid &&
                data.scalar_replay_binding[0].response.token==original_token &&
                !data.consume_vector_scalar_replay_external_wait_sample(sample_seq),
                "provisional response was not sealed independently of Replay permission");
        saved_sample=memblock_sync_pkg::dut_sample_seq;
        data.dispatch_progress.terminal_done_uid=1;next_replay_sample();
        responses[3].token++;publish_provider();replay_inputs[31]=entry;republish_replay();
        require(memblock_sync_pkg::vector_scalar_replay[0].replay_matched &&
                data.scalar_replay_binding[0].poisoned &&
                data.scalar_replay_binding[0].response.token==original_token,
                "registration gap replaced the first response of a non-oldest MISS");
        data.dispatch_progress.terminal_done_uid=0;responses[3].token=original_token;publish_provider();
        require(!data.consume_vector_scalar_replay_external_wait_sample(sample_seq),
                "restoring the original response revived a poisoned registration gap");
        memblock_sync_pkg::dut_sample_seq=saved_sample;
        for(int unsigned skip_sample=0;skip_sample<2;skip_sample++) begin
            provisional_replay_fixture();saved_sample=memblock_sync_pkg::dut_sample_seq;
            if(!skip_sample) begin next_replay_sample();republish_replay();publish_provider();end
            next_replay_sample(skip_sample?2:1);replay_inputs[31]=entry;republish_replay();publish_provider();
            require(!replay_mon.scalar_replay_trace[0].valid &&
                    !memblock_sync_pkg::vector_scalar_replay[0].valid &&
                    !data.consume_vector_scalar_replay_external_wait_sample(sample_seq),
                    $sformatf("late first Replay registration accepted at S+2 skip=%0d",skip_sample));
            memblock_sync_pkg::dut_sample_seq=saved_sample;
        end
        provisional_replay_fixture();saved_sample=memblock_sync_pkg::dut_sample_seq;
        next_replay_sample();replay_inputs[31]=entry;republish_replay();publish_provider();
        require(memblock_sync_pkg::vector_scalar_replay[0].replay_matched &&
                data.scalar_replay_binding[0].valid && !data.scalar_replay_binding[0].poisoned &&
                data.consume_vector_scalar_replay_external_wait_sample(sample_seq),
                "unchanged response failed valid S+1 registration");
        memblock_sync_pkg::dut_sample_seq=saved_sample;
        for(int unsigned provider_first=0;provider_first<2;provider_first++) begin
            provisional_replay_fixture(0);
            require(!data.scalar_replay_binding[0].valid,"stale provider sealed provisional response");
            if(provider_first) begin
                memblock_sync_pkg::vector_external_capture_sample=sample_seq-1;
                publish_provider();
                require(!data.scalar_replay_binding[0].valid,"stale observer sealed provisional response");
                memblock_sync_pkg::vector_external_capture_sample=sample_seq;
                replay_mon.cfg.scalar_owner_reader.note_publication(sample_seq);
            end else publish_provider();
            require(data.scalar_replay_binding[0].valid && !data.scalar_replay_binding[0].poisoned,
                    $sformatf("second producer failed provisional binding order=%0d",provider_first));
        end
        for(int unsigned domain=0;domain<2;domain++) begin
            provisional_replay_fixture(0);
            if(domain==0) responses[3].reset_epoch++;else responses[3].owner_generation++;
            publish_provider();
            require(!data.scalar_replay_binding[0].valid,
                    $sformatf("response with stale reset/owner sealed first binding domain=%0d",domain));
        end
        // 实际生产reader构造与env相同地保存恢复parent RNG；源码review另查env调用点。
        current_process=process::self();saved_rng=current_process.get_randstate();
        reader=new();current_process.set_randstate(saved_rng);
        require(current_process.get_randstate()==saved_rng && reader!=null && !replay_mon.cfg.capture_enabled,
                "reader construction did not preserve parent RNG with capture disabled");
        replay_fixture(0);
        require(memblock_sync_pkg::vector_scalar_replay[0].replay_slot==0 &&
                data.consume_vector_scalar_replay_external_wait_sample(sample_seq),"Replay slot0 positive failed");
        replay_fixture(71);
        require(memblock_sync_pkg::vector_scalar_replay[0].replay_slot==71 &&
                data.consume_vector_scalar_replay_external_wait_sample(sample_seq),"Replay slot71 positive failed");
        replay_fixture(71);lq_key='{flag:0,value:0};
        data.uid_by_lq.delete(rob_order_util::lq_to_map_key(lq_key));
        lq_key='{flag:1,value:71};data.uid_by_lq[rob_order_util::lq_to_map_key(lq_key)]=0;
        status.lqIdx_flag=1;status.lqIdx_value=71;
        data.main_table_by_uid[0].lqIdx_flag=1;data.main_table_by_uid[0].lqIdx_value=71;
        replay_miss_input.lq_flag=1;replay_miss_input.lq_value=71;
        replay_inputs[71].lq_flag=1;replay_inputs[71].lq_value=71;
        replay_mon.scalar_replay_trace[0]='0;replay_mon.scalar_replay_locked[0]=0;
        replay_mon.decode_scalar_cache_miss(replay_miss_input,0,replay_misses[0]);
        replay_mon.publish_scalar_replay_observation(sample_seq,replay_misses,replay_inputs,1,71);
        replay_mon.cfg.scalar_owner_reader.note_publication(sample_seq);
        require(memblock_sync_pkg::vector_scalar_replay[71].valid &&
                memblock_sync_pkg::vector_scalar_replay[71].replay_matched &&
                memblock_sync_pkg::vector_scalar_replay[71].lq_flag &&
                data.consume_vector_scalar_replay_external_wait_sample(sample_seq),"wrapped LQ1:71 positive failed");
        `uvm_info("SCALAR_REPLAY_REGISTRATION_SOFT_PASS","provisional binding/registration deadline/producer order/domain/RNG/boundary slots PASS; software-only",UVM_LOW)
    endfunction
    function void replay_decode_checks();
        vector_merge_observer_pkg::vector_merge_observer_monitor::scalar_cache_miss_sample_t input_value;
        memblock_sync_pkg::vector_scalar_replay_observation_t decoded;
        memblock_sync_pkg::vector_scalar_cache_owner_t owner;
        replay_fixture();
        for(int unsigned scenario=0;scenario<30;scenario++) begin
            input_value=replay_miss_input;
            case(scenario)
                0:input_value.valid=0;
                1:input_value.isvec=1;
                2:input_value.handled=0;
                3:input_value.causes=11'h18;
                4:input_value.causes=0;
                5:input_value.exceptions=8;
                6:input_value.trigger=0;
                7:input_value.nc=1;
                8:input_value.mmio=1;
                9:input_value.rob_flag=1;
                10:input_value.rob_value=1;
                11:input_value.lq_flag=1;
                12:input_value.lq_value=1;
                13:input_value.lq_value=127;
                14:input_value.mshr=4;
                15:input_value.paddr+=64;
                16:input_value.valid='x;
                17:input_value.isvec='z;
                18:input_value.causes='x;
                19:input_value.exceptions='z;
                20:input_value.trigger='x;
                21:input_value.nc='z;
                22:input_value.mmio='x;
                23:input_value.rob_value='z;
                24:input_value.lq_flag='x;
                25:input_value.lq_value='z;
                26:input_value.mshr='x;
                27:input_value.paddr='z;
                28:input_value.handled='x;
                29:input_value.valid=1;
            endcase
            replay_mon.decode_scalar_cache_miss(input_value,scenario==29,decoded);
            require(!decoded.valid,$sformatf("Replay MISS decoder negative %0d accepted",scenario));
        end
        for(int unsigned scenario=0;scenario<13;scenario++) begin
            replay_fixture();
            case(scenario)
                0:begin status.active=0;data.uid_by_active_rob.delete(rob_order_util::rob_to_map_key(status.get_rob_key()));end
                1:status.enq=0;
                2:status.active_lq_mapped=0;
                3:status.load_dispatched=0;
                4:status.load_issue_epoch=0;
                5:status.load_instance_flush_epoch_valid=0;
                6:status.active_instance_flush_epoch_valid=0;
                7:status.fault=1;
                8:status.replay_pending=1;
                9:status.redirect_pending=1;
                10:status.writeback=1;
                11:status.rob_commit=1;
                12:status.issue_killed=1;
            endcase
            require(!replay_mon.cfg.scalar_owner_reader.read_owner(0,0,0,0,
                memblock_sync_pkg::dispatch_flush_epoch,owner),$sformatf("Replay owner negative %0d accepted",scenario));
        end
    endfunction
    task replay_wait_checks();
        longint unsigned saved_sample;
        process current_process;
        string saved_rng;
        realtime original_time;
        memblock_sync_pkg::vector_scalar_replay_observation_t saved_trace;
        vector_merge_observer_pkg::vector_merge_observer_monitor::scalar_replay_sample_t saved_entry;
        replay_registration_boundary_checks();
        replay_fixture();finish_sample();
        require(watchdog.idle_count==5999 && watchdog.scalar_diagnostic_holds==1 && errors.count==0,
                "ordinary scalar Replay did not hold original 6000 boundary");
        require(!data.consume_vector_scalar_replay_external_wait_sample(sample_seq),"Replay sample consumed twice");
        for(int unsigned scenario=0;scenario<38;scenario++) begin
            replay_fixture();
            case(scenario)
                0:memblock_sync_pkg::vector_scalar_replay[0].valid=0;
                1:memblock_sync_pkg::vector_scalar_replay[0].owner.uid=1;
                2:memblock_sync_pkg::vector_scalar_replay[0].owner.dynamic_epoch++;
                3:memblock_sync_pkg::vector_scalar_replay[0].owner.issue_epoch++;
                4:memblock_sync_pkg::vector_scalar_replay[0].raw_version++;
                5:memblock_sync_pkg::vector_scalar_replay[0].reset_epoch++;
                6:memblock_sync_pkg::vector_scalar_replay[0].incarnation++;
                7:memblock_sync_pkg::vector_scalar_replay[0].sample_seq--;
                8:memblock_sync_pkg::vector_scalar_replay[0].miss_sample=sample_seq+1;
                9:memblock_sync_pkg::vector_scalar_lq_head_valid=0;
                10:memblock_sync_pkg::vector_scalar_lq_head_flag=1;
                11:memblock_sync_pkg::vector_scalar_lq_head_value=1;
                12:memblock_sync_pkg::vector_scalar_replay_sample--;
                13:data.scalar_replay_binding[0].valid=0;
                14:data.scalar_replay_binding[0].poisoned=1;
                15:data.scalar_replay_binding[0].incarnation++;
                16:memblock_sync_pkg::vector_mshr_validity[3].valid=0;
                17:memblock_sync_pkg::vector_mshr_validity[3].generation++;
                18:memblock_sync_pkg::vector_mshr_validity[3].allocation_sample++;
                19:memblock_sync_pkg::vector_mshr_validity[3].line_addr+=64;
                20:memblock_sync_pkg::vector_external_a[3].valid=0;
                21:memblock_sync_pkg::vector_external_a[3].mshr_generation++;
                22:memblock_sync_pkg::vector_external_a[3].accept_sample++;
                23:memblock_sync_pkg::vector_diag_mshr_revoked[3]=1;
                24:responses[3].token++;
                25:responses[3].source_generation++;
                26:responses[3].owner_generation++;
                27:responses[3].reset_epoch++;
                28:responses[3].phase=MEMBLOCK_EXTERNAL_DRIVEN;
                29:responses[3].phase=MEMBLOCK_EXTERNAL_UNKNOWN;
                30:responses[3].valid=0;
                31:responses[3].line_addr+=64;
                32:status.fault=1;
                33:status.replay_pending=1;
                34:status.dynamic_epoch++;
                35:status.load_issue_epoch++;
                36:memblock_sync_pkg::vector_scalar_mab.valid=1;
                37:memblock_sync_pkg::vector_scalar_replay[0].replay_slot=127;
            endcase
            // producer数据未变的负例直接走consumer，不能意外重建人为删除的binding。
            if(scenario inside {[24:31]}) publish_provider();
            finish_sample();
            require(watchdog.idle_count==6000 && errors.count==1 && data.scalar_mab_consumed_count==0,
                    $sformatf("Replay consume negative %0d bypassed original boundary",scenario));
        end
        // 锁槽身份/条件变化或未知必须撤trace，随后恢复旧值也不能复活。
        for(int unsigned scenario=0;scenario<16;scenario++) begin
            replay_fixture();saved_entry=replay_inputs[31];
            case(scenario)
                0:replay_inputs[31].allocated=0;
                1:replay_inputs[31].scheduled=1;
                2:replay_inputs[31].blocking=0;
                3:replay_inputs[31].causes=11'h18;
                4:replay_inputs[31].mshr=19;
                5:replay_inputs[31].rob_flag=1;
                6:replay_inputs[31].lq_flag=1;
                7:replay_inputs[31].isvec=1;
                8:replay_inputs[31].allocated='x;
                9:replay_inputs[31].scheduled='z;
                10:replay_inputs[31].blocking='x;
                11:replay_inputs[31].causes='z;
                12:replay_inputs[31].mshr='x;
                13:replay_inputs[31].rob_value='z;
                14:replay_inputs[31].lq_value='x;
                15:replay_inputs[31].canceled=1;
            endcase
            republish_replay();require(!replay_mon.scalar_replay_trace[0].valid,
                $sformatf("Replay locked discontinuity %0d survived",scenario));
            replay_inputs[31]=saved_entry;republish_replay();
            require(!memblock_sync_pkg::vector_scalar_replay[0].valid,"Replay revived without new MISS");
        end
        replay_fixture();replay_inputs[32]=replay_inputs[31];republish_replay();
        require(!replay_mon.scalar_replay_trace[0].valid,"duplicate Replay owner did not revoke trace");
        replay_fixture();replay_inputs[32]=replay_inputs[31];replay_inputs[31]='0;republish_replay();
        require(!replay_mon.scalar_replay_trace[0].valid,"same owner silently changed locked slot");
        replay_fixture();saved_trace=memblock_sync_pkg::vector_scalar_replay[0];
        data.scalar_replay_binding[0]='0; // 无首次响应封存时consumer绝不能冷绑定。
        require(!data.consume_vector_scalar_replay_external_wait_sample(sample_seq),"consumer cold-bound Replay response");
        replay_mon.cfg.scalar_owner_reader.note_publication(sample_seq);
        require(data.scalar_replay_binding[0].valid,"post-publication notification failed");
        data.dispatch_progress.terminal_done_uid=1;responses[3].token++;publish_provider();
        require(data.scalar_replay_binding[0].poisoned,"young trace token mutation was ignored");
        responses[3].token--;data.dispatch_progress.terminal_done_uid=0;publish_provider();
        require(!data.consume_vector_scalar_replay_external_wait_sample(sample_seq),"poisoned young trace rebound at head");
        // 首次Replay注册允许差一拍，但这拍不得提前获得许可。
        replay_fixture();saved_entry=replay_inputs[31];
        replay_mon.scalar_replay_trace[0]='0;replay_mon.scalar_replay_locked[0]=0;
        replay_inputs[31]='0;replay_mon.decode_scalar_cache_miss(replay_miss_input,0,replay_misses[0]);
        republish_replay();require(replay_mon.scalar_replay_trace[0].valid &&
            memblock_sync_pkg::vector_scalar_replay[0].valid && !memblock_sync_pkg::vector_scalar_replay[0].replay_matched,
            "provisional MISS either lost or granted early");
        saved_sample=memblock_sync_pkg::dut_sample_seq;memblock_sync_pkg::dut_sample_seq++;
        sample_seq=memblock_sync_pkg::peek_current_dut_global_sample();
        foreach(replay_misses[i]) replay_misses[i]='0;
        replay_inputs[31]=saved_entry;republish_replay();
        require(memblock_sync_pkg::vector_scalar_replay[0].replay_matched,"registered Replay did not lock next sample");
        memblock_sync_pkg::dut_sample_seq=saved_sample;
        // 持续7000个不同sample，年龄不清零，原进展计数与随机状态保持。
        replay_fixture();saved_sample=memblock_sync_pkg::dut_sample_seq;
        current_process=process::self();saved_rng=current_process.get_randstate();original_time=$realtime;
        for(int unsigned i=0;i<7000;i++) begin
            memblock_sync_pkg::dut_sample_seq++;sample_seq=memblock_sync_pkg::peek_current_dut_global_sample();
            memblock_sync_pkg::vector_scalar_mab.sample_seq=sample_seq;
            memblock_sync_pkg::vector_external_capture_sample=sample_seq;data.split_observed_sample_seq=sample_seq;
            republish_replay();publish_provider();
            watchdog.dispatch_sample_complete();watchdog.dispatch_finish_sample_diagnostic();
            require(watchdog.idle_count==5999 && watchdog.scalar_diagnostic_holds==i+1 && errors.count==0,
                    "continuous Replay QUEUED changed original age");
        end
        require(saved_rng==current_process.get_randstate() && $realtime==original_time &&
                data.scalar_mab_consumed_count==7000,"Replay diagnostic changed RNG/time or duplicated consumption");
        responses[3].phase=MEMBLOCK_EXTERNAL_DRIVEN;
        memblock_sync_pkg::dut_sample_seq++;sample_seq=memblock_sync_pkg::peek_current_dut_global_sample();
        memblock_sync_pkg::vector_scalar_mab.sample_seq=sample_seq;
        memblock_sync_pkg::vector_external_capture_sample=sample_seq;data.split_observed_sample_seq=sample_seq;
        republish_replay();publish_provider();watchdog.dispatch_sample_complete();watchdog.dispatch_finish_sample_diagnostic();
        require(watchdog.idle_count==6000 && errors.count==1,"Replay D-driven wait did not resume original exact boundary");
        memblock_sync_pkg::dut_sample_seq=saved_sample;
        `uvm_info("SCALAR_REPLAY_CACHE_SOFT_PASS","ordinary scalar Replay decoder/owner/continuous wait/binding negative cases PASS; software-only",UVM_LOW)
    endtask
    // 标量MAB新合同软件夹具：仅输入正式observe/publish，不直接设置预期valid/poison。
    vector_merge_observer_pkg::vector_merge_observer_monitor lifecycle_mon;
    vector_merge_observer_pkg::vector_merge_observer_monitor::vector_mab_sample_t lifecycle_sample;
    vector_merge_observer_pkg::vector_merge_observer_monitor::vector_mab_owner_sample_t lifecycle_admission[3];
    function void lifecycle_publish(input bit provider_first=0,input bit blocked=0);
        if(provider_first) publish_provider(blocked);
        lifecycle_mon.publish_scalar_mab_lifecycle(sample_seq);
        memblock_sync_pkg::vector_scalar_mab.sample_seq=sample_seq;
        data.split_observed_sample_seq=sample_seq;
        data.split_observed_reset_epoch=memblock_sync_pkg::get_l2tlb_current_reset_epoch();
        lifecycle_mon.finish_external_publication(sample_seq);
        lifecycle_mon.cfg.scalar_owner_reader.note_publication(sample_seq);
        if(!provider_first) publish_provider(blocked);
    endfunction
    function void lifecycle_step(input bit provider_first=0,input bit blocked=0,
        input bit redirect_unknown=0,input bit [2:0] canceled=0,input int unsigned delta=1);
        memblock_sync_pkg::dut_sample_seq+=delta;
        sample_seq=memblock_sync_pkg::peek_current_dut_global_sample();
        lifecycle_mon.observe_scalar_mab_lifecycle(lifecycle_sample,lifecycle_admission,canceled,redirect_unknown);
        lifecycle_publish(provider_first,blocked);
    endfunction
    function void lifecycle_fixture(input bit with_miss=1,input bit provider_first=0,
        input memblock_uid_t owner_uid=0);
        uvm_component component;
        fixture(owner_uid);
        status.load_issue_epoch=99;status.load_instance_flush_epoch_valid=1;
        status.load_instance_flush_epoch=memblock_sync_pkg::dispatch_flush_epoch;
        component=uvm_root::get().find("uvm_test_top.env.u_vector_merge_observer.mon");
        require($cast(lifecycle_mon,component) && !lifecycle_mon.cfg.capture_enabled,
                "persistent MAB fixture requires inactive real observer");
        lifecycle_mon.invalidate_scalar_mab_lifecycle();
        lifecycle_mon.observed_version=memblock_sync_pkg::vector_flow_observation_version;
        lifecycle_mon.normal_merge_publish_clear=0;lifecycle_mon.normal_mshr_publish_clear=0;
        lifecycle_mon.mshr_owner[3]=memblock_sync_pkg::vector_mshr_validity[3];
        lifecycle_sample='0;foreach(lifecycle_admission[i]) lifecycle_admission[i]='0;
        lifecycle_admission[0].valid=1;lifecycle_admission[0].ready=1;
        lifecycle_admission[0].rob_value=owner_uid;
        lifecycle_admission[0].pdest=7;lifecycle_admission[0].hw_uop_idx=0;
        lifecycle_admission[0].vaddr=50'h8000101e;lifecycle_admission[0].fullva=64'h8000101e;
        // scalar无意义的vector槽字段可以未知，不能改变标量身份判定。
        lifecycle_admission[0].slot='x;lifecycle_admission[0].elem_idx='x;
        lifecycle_mon.observe_scalar_mab_lifecycle(lifecycle_sample,lifecycle_admission);
        lifecycle_publish(provider_first);
        require(memblock_sync_pkg::vector_scalar_mab_tracking &&
                memblock_sync_pkg::vector_scalar_mab_lifecycle.tracked &&
                !memblock_sync_pkg::vector_scalar_mab_lifecycle.poisoned,
                "real admission failed to establish strict scalar owner");
        lifecycle_sample.owner=lifecycle_admission[0];
        foreach(lifecycle_admission[i]) lifecycle_admission[i]='0;
        lifecycle_sample.state=0;lifecycle_step(provider_first);
        require(!data.consume_vector_scalar_mab_external_wait_sample(sample_seq),"initial state0 granted MISS wait");
        lifecycle_sample.state=1;lifecycle_step(provider_first);
        require(!memblock_sync_pkg::vector_scalar_mab_lifecycle.poisoned &&
                !data.consume_vector_scalar_mab_external_wait_sample(sample_seq),"initial state1 lost owner or granted wait");
        if(!with_miss) return;
        lifecycle_sample.state=2;lifecycle_sample.request_valid=1;lifecycle_sample.request_ready=1;
        lifecycle_sample.request_rob_flag=lifecycle_sample.owner.rob_flag;
        lifecycle_sample.request_rob_value=lifecycle_sample.owner.rob_value;
        lifecycle_sample.request_pdest=7;lifecycle_sample.request_vaddr=50'h8000101e;
        lifecycle_sample.request_fullva=64'h8000101e;lifecycle_sample.request_mask=16'hc000;
        lifecycle_step(provider_first);
        lifecycle_sample.request_valid=0;lifecycle_sample.state=3;lifecycle_sample.response_valid=1;
        lifecycle_sample.response_rob_flag=lifecycle_sample.owner.rob_flag;
        lifecycle_sample.response_rob_value=lifecycle_sample.owner.rob_value;
        lifecycle_sample.response_pdest=7;lifecycle_sample.response_vaddr=50'h8000101e;
        lifecycle_sample.response_fullva=64'h8000101e;lifecycle_sample.response_from_mab=1;
        lifecycle_sample.causes=11'h10;lifecycle_sample.handled=1;lifecycle_sample.trigger=4'hf;
        lifecycle_sample.mshr=3;lifecycle_sample.paddr=48'h8000101e;
        lifecycle_step(provider_first);lifecycle_sample.response_valid=0;
        require(data.scalar_mab_binding.valid && !data.scalar_mab_binding.poisoned &&
                memblock_sync_pkg::vector_scalar_mab_lifecycle.has_miss,
                "formal MISS did not seal first QUEUED transport");
    endfunction
    // 复用正式observe/publish，按RTL同拍顺序构造请求/响应/新MSHR；不直接写预期结果。
    function void lifecycle_issue_request(input bit [49:0] vaddr,input bit [15:0] mask);
        lifecycle_sample.state=2;
        lifecycle_sample.request_valid=1;lifecycle_sample.request_ready=1;
        lifecycle_sample.request_rob_flag=lifecycle_sample.owner.rob_flag;
        lifecycle_sample.request_rob_value=lifecycle_sample.owner.rob_value;
        lifecycle_sample.request_pdest=lifecycle_sample.owner.pdest;
        lifecycle_sample.request_hw_uop=lifecycle_sample.owner.hw_uop_idx;
        lifecycle_sample.request_vaddr=vaddr;
        lifecycle_sample.request_fullva=lifecycle_sample.owner.fullva;
        lifecycle_sample.request_mask=mask;
        lifecycle_sample.response_valid=0;
        lifecycle_step();
        lifecycle_sample.request_valid=0;
    endfunction
    function void lifecycle_apply_response(input bit [49:0] vaddr,input bit [10:0] causes,
        input bit handled,input bit [3:0] mshr,input bit [47:0] paddr);
        lifecycle_sample.state=3;
        lifecycle_sample.request_valid=0;
        lifecycle_sample.response_valid=1;
        lifecycle_sample.response_rob_flag=lifecycle_sample.owner.rob_flag;
        lifecycle_sample.response_rob_value=lifecycle_sample.owner.rob_value;
        lifecycle_sample.response_pdest=lifecycle_sample.owner.pdest;
        lifecycle_sample.response_hw_uop=lifecycle_sample.owner.hw_uop_idx;
        lifecycle_sample.response_vaddr=vaddr;
        lifecycle_sample.response_fullva={14'b0,vaddr};
        lifecycle_sample.response_from_mab=1;
        lifecycle_sample.response_wakeup_selected=0;
        lifecycle_sample.response_nc=0;lifecycle_sample.response_mmio=0;
        lifecycle_sample.response_wakeup=0;
        lifecycle_sample.causes=causes;lifecycle_sample.handled=handled;
        lifecycle_sample.exceptions=0;lifecycle_sample.trigger=4'hf;
        lifecycle_sample.mshr=mshr;lifecycle_sample.paddr=paddr;
        lifecycle_step();
        lifecycle_sample.response_valid=0;
    endfunction
    function void lifecycle_install_mshr(input int unsigned slot,input bit [47:0] line,
        input longint unsigned generation,input longint unsigned allocation_sample,
        input longint unsigned accept_sample,input longint unsigned token);
        responses[slot]='0;
        responses[slot].valid=1;responses[slot].phase=MEMBLOCK_EXTERNAL_QUEUED;
        responses[slot].source=4'(slot);responses[slot].line_addr=line;
        responses[slot].accept_sample=accept_sample;responses[slot].token=token;
        responses[slot].source_generation=2;
        responses[slot].reset_epoch=mem_access_base_sequence::l2_response_reset_epoch;
        responses[slot].owner_generation=mem_access_base_sequence::dcache_owner_generation;
        memblock_sync_pkg::vector_mshr_validity[slot]='{valid:1,line_addr:line,
            generation:generation,allocation_sample:allocation_sample};
        memblock_sync_pkg::vector_external_a[slot]='{valid:1,source:4'(slot),line_addr:line,
            accept_sample:accept_sample,mshr_generation:generation,
            mshr_allocation_sample:allocation_sample,
            raw_version:memblock_sync_pkg::vector_flow_observation_version};
        lifecycle_mon.mshr_owner[slot]=memblock_sync_pkg::vector_mshr_validity[slot];
        memblock_sync_pkg::vector_diag_mshr_revoked[slot]=0;
        publish_provider();
    endfunction
    // 每个拒绝场景用真实观察/发布触发撤销；恢复旧值后不得在原占用复活或fallback。
    task lifecycle_negative(input int unsigned scenario);
        vector_merge_observer_pkg::vector_merge_observer_monitor::vector_mab_sample_t saved;
        memblock_vector_external_response_t saved_response;
        memblock_sync_pkg::vector_mshr_validity_t saved_mshr;
        memblock_sync_pkg::vector_external_a_t saved_a;
        int unsigned issue_epoch;
        longint unsigned saved_reset,saved_transport,saved_raw;
        lifecycle_fixture();saved=lifecycle_sample;saved_response=responses[3];
        saved_mshr=lifecycle_mon.mshr_owner[3];saved_a=memblock_sync_pkg::vector_external_a[3];
        issue_epoch=status.load_issue_epoch;saved_reset=memblock_sync_pkg::get_l2tlb_current_reset_epoch();
        saved_transport=mem_access_base_sequence::l2_response_reset_epoch;
        saved_raw=memblock_sync_pkg::vector_flow_observation_version;
        case(scenario)
            0:lifecycle_sample.cur_ptr=1;
            1:lifecycle_sample.owner.valid=0;
            2:lifecycle_sample.owner.isvec=1;
            3:lifecycle_sample.owner.rob_value=1;
            4:lifecycle_sample.owner.pdest=8;
            5:lifecycle_sample.owner.fullva+=8;
            6:lifecycle_sample.state=0;
            7:lifecycle_sample.state=1;
            8:lifecycle_sample.state=4;
            9:lifecycle_sample.state=5;
            10:lifecycle_sample.state=6;
            11:lifecycle_sample.state=7;
            12:lifecycle_sample.owner.rob_flag='x;
            13:lifecycle_sample.cur_ptr='x;
            14:lifecycle_sample.uncache=1;
            15:lifecycle_sample.exception=1;
            16:lifecycle_sample.response_valid='x;
            17:status.load_issue_epoch++;
            18:status.fault=1;
            19:lifecycle_mon.mshr_owner[3].generation++;
            20:lifecycle_mon.mshr_owner[3].valid=0;
            21:responses[3].token++;
            22:responses[3].phase=MEMBLOCK_EXTERNAL_DRIVEN;
            23:responses[3].valid=0;
            24:responses[3].owner_generation++;
            25:memblock_sync_pkg::vector_external_a[3].valid=0;
            26:memblock_sync_pkg::vector_external_a[3].accept_sample++;
            27:memblock_sync_pkg::vector_diag_mshr_revoked[3]=1;
            28:mem_access_base_sequence::l2_response_reset_epoch++;
            29:lifecycle_mon.invalidate_scalar_mab_lifecycle();
            30:memblock_sync_pkg::vector_flow_observation_version++;
            31:begin lifecycle_sample.state=2;lifecycle_sample.request_valid=1;
                lifecycle_sample.request_ready='x;end
            32:begin lifecycle_sample.state=2;lifecycle_sample.request_valid=1;
                lifecycle_sample.request_ready=1;lifecycle_step();end // 下一次fire与未返回请求重叠。
            36:memblock_sync_pkg::l2tlb_current_reset_epoch++;
            37:lifecycle_sample.owner.valid='x;
            38:lifecycle_sample.response_valid='z;
            39:begin lifecycle_admission[0]=lifecycle_sample.owner;
                lifecycle_admission[0].ready=1;lifecycle_admission[1]=lifecycle_admission[0];end
            40:begin lifecycle_admission[0]=lifecycle_sample.owner;
                lifecycle_admission[0].ready='x;end
            41:begin lifecycle_sample.state=2;lifecycle_sample.request_valid=1;
                lifecycle_sample.request_ready=1;lifecycle_sample.request_pdest=8;end
            42:begin lifecycle_sample.state=2;lifecycle_sample.request_valid=1;
                lifecycle_sample.request_ready=1;lifecycle_sample.request_mask=0;end
        endcase
        lifecycle_step(scenario%2,scenario==33,scenario==34,0,scenario==35?2:1);
        require(!data.consume_vector_scalar_mab_external_wait_sample(sample_seq),
                $sformatf("persistent negative %0d granted wait",scenario));
        lifecycle_sample=saved;foreach(lifecycle_admission[i]) lifecycle_admission[i]='0;
        responses[3]=saved_response;status.load_issue_epoch=issue_epoch;status.fault=0;
        memblock_sync_pkg::l2tlb_current_reset_epoch=saved_reset;
        lifecycle_mon.mshr_owner[3]=saved_mshr;memblock_sync_pkg::vector_external_a[3]=saved_a;
        memblock_sync_pkg::vector_diag_mshr_revoked[3]=0;
        mem_access_base_sequence::l2_response_reset_epoch=saved_transport;
        memblock_sync_pkg::vector_flow_observation_version=saved_raw;
        lifecycle_step();
        require(!data.consume_vector_scalar_mab_external_wait_sample(sample_seq),
                $sformatf("persistent negative %0d resurrected old binding",scenario));
        require(memblock_sync_pkg::vector_scalar_mab_tracking,"invalid context reopened transient fallback");
    endtask
    task lifecycle_response_checks();
        vector_merge_observer_pkg::vector_merge_observer_monitor::vector_mab_sample_t saved;
        memblock_sync_pkg::vector_mshr_validity_t saved_mshr;
        // 真实请求后首个有效返回的各独立拒绝原因；valid0的未知payload已由长HOLD覆盖。
        for(int unsigned scenario=0;scenario<26;scenario++) begin
            lifecycle_fixture(0);
            memblock_sync_pkg::vector_diag_mshr_revoked[3]=0;
            saved_mshr=lifecycle_mon.mshr_owner[3];
            lifecycle_sample.state=2;lifecycle_sample.request_valid=1;lifecycle_sample.request_ready=1;
            lifecycle_sample.request_pdest=7;lifecycle_sample.request_vaddr=50'h8000101e;
            lifecycle_sample.request_fullva=64'h8000101e;lifecycle_sample.request_mask=16'hc000;
            lifecycle_step();lifecycle_sample.request_valid=0;lifecycle_sample.state=3;
            lifecycle_sample.response_valid=1;lifecycle_sample.response_pdest=7;
            lifecycle_sample.response_vaddr=50'h8000101e;lifecycle_sample.response_fullva=64'h8000101e;
            lifecycle_sample.response_from_mab=1;lifecycle_sample.causes=11'h10;
            lifecycle_sample.handled=1;lifecycle_sample.trigger=4'hf;
            lifecycle_sample.mshr=3;lifecycle_sample.paddr=48'h8000101e;saved=lifecycle_sample;
            case(scenario)
                0:begin lifecycle_sample.causes=0;lifecycle_sample.handled='x;end
                1:lifecycle_sample.causes=11'h8;
                2:lifecycle_sample.causes=11'h18;
                3:lifecycle_sample.handled=0;
                4:lifecycle_sample.response_from_mab=0;
                5:lifecycle_sample.response_wakeup_selected=1;
                6:lifecycle_sample.response_pdest=8;
                7:lifecycle_sample.response_vaddr+=8;
                8:lifecycle_sample.response_fullva+=8;
                9:lifecycle_sample.trigger=0;
                10:lifecycle_sample.exceptions=1;
                11:lifecycle_sample.response_nc=1;
                12:lifecycle_sample.response_mmio=1;
                13:lifecycle_sample.response_wakeup=1;
                14:lifecycle_sample.mshr='x;
                15:lifecycle_sample.response_hw_uop=1;
                16:lifecycle_sample.response_hw_uop='x;
                17:lifecycle_sample.paddr+=64;
                18:lifecycle_mon.mshr_owner[3].generation=0;
                19:lifecycle_mon.mshr_owner[3].allocation_sample=0;
                20:begin lifecycle_sample.causes=11'h10;lifecycle_sample.handled=0;end
                21:begin lifecycle_sample.causes=11'h40;lifecycle_sample.handled=1;end
                22:begin lifecycle_sample.causes=11'h44;lifecycle_sample.handled=0;end
                23:begin lifecycle_sample.causes='x;lifecycle_sample.handled=0;end
                24:begin lifecycle_sample.causes=11'h400;lifecycle_sample.handled=1;end
                25:begin lifecycle_sample.causes=11'h10;lifecycle_sample.handled='x;end
            endcase
            lifecycle_step();
            require(!data.consume_vector_scalar_mab_external_wait_sample(sample_seq),
                    $sformatf("invalid/finished response %0d granted wait",scenario));
            lifecycle_mon.mshr_owner[3]=saved_mshr;
            lifecycle_sample=saved;lifecycle_step();
            require(!data.consume_vector_scalar_mab_external_wait_sample(sample_seq) &&
                    memblock_sync_pkg::vector_scalar_mab_lifecycle.poisoned,
                    $sformatf("invalid/finished response %0d resurrected after MISS",scenario));
        end
    endtask
    task lifecycle_high_segment_checks();
        longint unsigned base_sample;
        // 低段无replay完成（cause=0,handled=1）-> 高分片MISS -> QUEUED等待 -> 高分片无replay完成 -> 1->0回绕。
        lifecycle_fixture(0);
        memblock_sync_pkg::vector_diag_mshr_revoked[3]=0;
        lifecycle_issue_request(50'h8000101e,16'hc000);
        lifecycle_apply_response(50'h8000101e,11'd0,1,0,0);
        require(!memblock_sync_pkg::vector_scalar_mab_lifecycle.has_miss &&
                memblock_sync_pkg::vector_scalar_mab_lifecycle.request_seen &&
                !memblock_sync_pkg::vector_scalar_mab_lifecycle.poisoned,
                "low hit did not complete low segment");
        lifecycle_sample.cur_ptr=1;
        lifecycle_issue_request(50'h80001020,16'h0001);
        require(memblock_sync_pkg::vector_scalar_mab_lifecycle.cur_ptr==1 &&
                !memblock_sync_pkg::vector_scalar_mab_lifecycle.poisoned &&
                memblock_sync_pkg::vector_scalar_mab_lifecycle.pending &&
                !data.scalar_mab_binding.valid && !data.scalar_mab_binding.poisoned,
                "high segment transition did not reset binding and issue request");
        lifecycle_apply_response(50'h80001020,11'h10,1,3,48'h80001020);
        require(memblock_sync_pkg::vector_scalar_mab_lifecycle.has_miss &&
                memblock_sync_pkg::vector_scalar_mab_lifecycle.cur_ptr==1 &&
                data.scalar_mab_binding.valid && data.scalar_mab_binding.cur_ptr==1 &&
                data.scalar_mab_binding.response.source==3 &&
                data.scalar_mab_lifecycle_external_wait_expected(0,sample_seq) &&
                data.consume_vector_scalar_mab_external_wait_sample(sample_seq),
                "high segment MISS did not establish QUEUED wait");
        lifecycle_issue_request(50'h80001020,16'h0001);
        lifecycle_apply_response(50'h80001020,11'd0,1,0,0);
        require(!memblock_sync_pkg::vector_scalar_mab_lifecycle.has_miss &&
                !memblock_sync_pkg::vector_scalar_mab_lifecycle.pending &&
                !memblock_sync_pkg::vector_scalar_mab_lifecycle.poisoned &&
                !data.scalar_mab_binding.valid && !data.scalar_mab_binding.poisoned,
                "high no-replay completion did not clear MISS and binding");
        lifecycle_sample.cur_ptr=0;lifecycle_sample.state=4;
        lifecycle_sample.request_valid=1;lifecycle_sample.request_ready=1;
        lifecycle_sample.response_valid=0;
        lifecycle_step();lifecycle_sample.request_valid=0;
        require(memblock_sync_pkg::vector_scalar_mab_lifecycle.cur_ptr==0 &&
                !memblock_sync_pkg::vector_scalar_mab_lifecycle.poisoned &&
                !memblock_sync_pkg::vector_scalar_mab_lifecycle.has_miss &&
                !memblock_sync_pkg::vector_scalar_mab_lifecycle.pending &&
                !memblock_sync_pkg::vector_scalar_mab_lifecycle.request_seen &&
                !data.consume_vector_scalar_mab_external_wait_sample(sample_seq),
                "high hit completion wrap was not accepted cleanly");
        lifecycle_sample.state=5;lifecycle_sample.request_valid=0;
        lifecycle_sample.response_valid=1;lifecycle_sample.response_wakeup_selected=1;
        lifecycle_sample.response_from_mab=1;
        lifecycle_step();
        lifecycle_sample.response_valid=0;lifecycle_sample.response_wakeup_selected=0;
        require(!memblock_sync_pkg::vector_scalar_mab_lifecycle.poisoned &&
                !data.consume_vector_scalar_mab_external_wait_sample(sample_seq),
                "completion wakeup response poisoned scalar MAB lifecycle");
        // 低段MISS -> 低段hit -> 高分片MISS，binding切换后允许新MSHR与重复同MSHR。
        lifecycle_fixture(1);
        memblock_sync_pkg::vector_diag_mshr_revoked[3]=0;
        require(memblock_sync_pkg::vector_scalar_mab_lifecycle.has_miss &&
                data.scalar_mab_binding.valid && data.scalar_mab_binding.cur_ptr==0,
                "low MISS fixture did not seal low binding");
        lifecycle_issue_request(50'h8000101e,16'hc000);
        lifecycle_apply_response(50'h8000101e,11'd0,0,0,0);
        require(!memblock_sync_pkg::vector_scalar_mab_lifecycle.has_miss &&
                !memblock_sync_pkg::vector_scalar_mab_lifecycle.pending &&
                !memblock_sync_pkg::vector_scalar_mab_lifecycle.poisoned &&
                !data.scalar_mab_binding.valid && !data.scalar_mab_binding.poisoned,
                "low MISS->hit did not clear low binding");
        base_sample=sample_seq;
        lifecycle_install_mshr(4,48'h80001000,5,base_sample-3,base_sample-2,2222);
        lifecycle_sample.cur_ptr=1;
        lifecycle_issue_request(50'h80001020,16'h0001);
        require(memblock_sync_pkg::vector_scalar_mab_lifecycle.cur_ptr==1 &&
                !memblock_sync_pkg::vector_scalar_mab_lifecycle.poisoned &&
                !data.scalar_mab_binding.valid && !data.scalar_mab_binding.poisoned,
                "high segment switch did not clear low binding");
        lifecycle_apply_response(50'h80001020,11'h10,1,4,48'h80001020);
        require(memblock_sync_pkg::vector_scalar_mab_lifecycle.has_miss &&
                data.scalar_mab_binding.valid && data.scalar_mab_binding.cur_ptr==1 &&
                data.scalar_mab_binding.response.source==4 &&
                data.scalar_mab_binding.response.token==2222 &&
                data.scalar_mab_lifecycle_external_wait_expected(0,sample_seq),
                "low MISS->hit->high MISS did not reseal new MSHR binding");
        lifecycle_issue_request(50'h80001020,16'h0001);
        lifecycle_apply_response(50'h80001020,11'h10,1,4,48'h80001020);
        require(memblock_sync_pkg::vector_scalar_mab_lifecycle.has_miss &&
                !memblock_sync_pkg::vector_scalar_mab_lifecycle.poisoned &&
                data.scalar_mab_binding.valid && data.scalar_mab_binding.response.source==4,
                "repeated high segment MISS with same MSHR was rejected");
        lifecycle_issue_request(50'h80001020,16'h0001);
        lifecycle_apply_response(50'h80001020,11'd0,1,0,0);
        require(!memblock_sync_pkg::vector_scalar_mab_lifecycle.has_miss &&
                !memblock_sync_pkg::vector_scalar_mab_lifecycle.pending &&
                !memblock_sync_pkg::vector_scalar_mab_lifecycle.poisoned &&
                !data.scalar_mab_binding.valid && !data.scalar_mab_binding.poisoned,
                "high MISS->no-replay completion did not clear high binding");
        lifecycle_sample.cur_ptr=0;lifecycle_sample.state=4;
        lifecycle_sample.request_valid=1;lifecycle_sample.request_ready=1;
        lifecycle_sample.response_valid=0;
        lifecycle_step();lifecycle_sample.request_valid=0;
        require(memblock_sync_pkg::vector_scalar_mab_lifecycle.cur_ptr==0 &&
                !memblock_sync_pkg::vector_scalar_mab_lifecycle.poisoned &&
                !memblock_sync_pkg::vector_scalar_mab_lifecycle.has_miss &&
                !memblock_sync_pkg::vector_scalar_mab_lifecycle.pending &&
                !memblock_sync_pkg::vector_scalar_mab_lifecycle.request_seen,
                "high MISS->hit completion wrap was not accepted cleanly");
        // 瞬态replay：has_miss=0时只清pending、不授予等待；has_miss=1时保留MSHR和等待证明。
        lifecycle_fixture(0);
        memblock_sync_pkg::vector_diag_mshr_revoked[3]=0;
        lifecycle_issue_request(50'h8000101e,16'hc000);
        lifecycle_apply_response(50'h8000101e,11'h040,0,0,0);
        require(!memblock_sync_pkg::vector_scalar_mab_lifecycle.poisoned &&
                !memblock_sync_pkg::vector_scalar_mab_lifecycle.pending &&
                !memblock_sync_pkg::vector_scalar_mab_lifecycle.has_miss &&
                memblock_sync_pkg::vector_scalar_mab_lifecycle.request_seen &&
                !data.consume_vector_scalar_mab_external_wait_sample(sample_seq),
                "C_BC transient replay without MISS poisoned or granted wait");
        lifecycle_issue_request(50'h8000101e,16'hc000);
        lifecycle_apply_response(50'h8000101e,11'h004,0,0,0);
        require(!memblock_sync_pkg::vector_scalar_mab_lifecycle.poisoned &&
                !memblock_sync_pkg::vector_scalar_mab_lifecycle.pending &&
                !memblock_sync_pkg::vector_scalar_mab_lifecycle.has_miss &&
                memblock_sync_pkg::vector_scalar_mab_lifecycle.request_seen,
                "C_FF transient replay without MISS poisoned");
        lifecycle_issue_request(50'h8000101e,16'hc000);
        lifecycle_apply_response(50'h8000101e,11'h008,0,0,0);
        require(!memblock_sync_pkg::vector_scalar_mab_lifecycle.poisoned &&
                !memblock_sync_pkg::vector_scalar_mab_lifecycle.pending &&
                !memblock_sync_pkg::vector_scalar_mab_lifecycle.has_miss &&
                memblock_sync_pkg::vector_scalar_mab_lifecycle.request_seen,
                "C_DR transient replay without MISS poisoned");
        lifecycle_issue_request(50'h8000101e,16'hc000);
        lifecycle_apply_response(50'h8000101e,11'd0,0,0,0);
        require(!memblock_sync_pkg::vector_scalar_mab_lifecycle.has_miss &&
                !memblock_sync_pkg::vector_scalar_mab_lifecycle.poisoned,
                "low segment retry after transient replays did not complete");
        lifecycle_sample.cur_ptr=1;
        lifecycle_issue_request(50'h80001020,16'h0001);
        lifecycle_apply_response(50'h80001020,11'h10,1,3,48'h80001020);
        require(memblock_sync_pkg::vector_scalar_mab_lifecycle.has_miss &&
                data.scalar_mab_lifecycle_external_wait_expected(0,sample_seq),
                "high segment MISS after low transient replays did not establish wait");
        lifecycle_issue_request(50'h80001020,16'h0001);
        lifecycle_apply_response(50'h80001020,11'h040,0,0,0);
        require(memblock_sync_pkg::vector_scalar_mab_lifecycle.has_miss &&
                !memblock_sync_pkg::vector_scalar_mab_lifecycle.pending &&
                !memblock_sync_pkg::vector_scalar_mab_lifecycle.poisoned &&
                data.scalar_mab_binding.valid &&
                data.scalar_mab_lifecycle_external_wait_expected(0,sample_seq),
                "transient replay during high MISS lost MSHR wait proof");
        lifecycle_issue_request(50'h80001020,16'h0001);
        lifecycle_apply_response(50'h80001020,11'd0,1,0,0);
        require(!memblock_sync_pkg::vector_scalar_mab_lifecycle.has_miss &&
                !memblock_sync_pkg::vector_scalar_mab_lifecycle.pending &&
                !memblock_sync_pkg::vector_scalar_mab_lifecycle.poisoned &&
                !data.scalar_mab_binding.valid && !data.scalar_mab_binding.poisoned,
                "high segment did not complete after transient replay");
        lifecycle_sample.cur_ptr=0;lifecycle_sample.state=4;
        lifecycle_sample.request_valid=1;lifecycle_sample.request_ready=1;
        lifecycle_sample.response_valid=0;
        lifecycle_step();lifecycle_sample.request_valid=0;
        require(memblock_sync_pkg::vector_scalar_mab_lifecycle.cur_ptr==0 &&
                !memblock_sync_pkg::vector_scalar_mab_lifecycle.poisoned &&
                !memblock_sync_pkg::vector_scalar_mab_lifecycle.has_miss &&
                !memblock_sync_pkg::vector_scalar_mab_lifecycle.pending &&
                !memblock_sync_pkg::vector_scalar_mab_lifecycle.request_seen,
                "transient replay completion wrap was not accepted cleanly");
        // PA与VA不同line但PA匹配MSHR时必须通过；不能把翻译后的PA与VA直接比较。
        lifecycle_fixture(0);
        memblock_sync_pkg::vector_diag_mshr_revoked[3]=0;
        lifecycle_install_mshr(3,48'h90002000,3,sample_seq-3,sample_seq-2,1126);
        lifecycle_issue_request(50'h8000101e,16'hc000);
        lifecycle_apply_response(50'h8000101e,11'd0,0,0,0);
        lifecycle_sample.cur_ptr=1;
        lifecycle_issue_request(50'h80001020,16'h0001);
        lifecycle_apply_response(50'h80001020,11'h10,1,3,48'h90002020);
        require(memblock_sync_pkg::vector_scalar_mab_lifecycle.has_miss &&
                data.scalar_mab_binding.valid &&
                data.scalar_mab_lifecycle_external_wait_expected(0,sample_seq),
                "translated PA/VA different lines were incorrectly rejected");
        // 合法0->1分片切换可清除上一分片的binding poison，旧MSHR/token不复活。
        lifecycle_fixture(1);
        memblock_sync_pkg::vector_diag_mshr_revoked[3]=0;
        responses[3].token++;
        lifecycle_sample.state=3;lifecycle_sample.response_valid=0;
        lifecycle_step();
        require(data.scalar_mab_binding.poisoned,
                "provider token change did not poison low binding");
        lifecycle_issue_request(50'h8000101e,16'hc000);
        lifecycle_apply_response(50'h8000101e,11'd0,0,0,0);
        lifecycle_sample.cur_ptr=1;
        lifecycle_issue_request(50'h80001020,16'h0001);
        require(memblock_sync_pkg::vector_scalar_mab_lifecycle.cur_ptr==1 &&
                !memblock_sync_pkg::vector_scalar_mab_lifecycle.poisoned &&
                !data.scalar_mab_binding.valid && !data.scalar_mab_binding.poisoned,
                "legal segment switch did not clear old segment binding poison");
    endtask
    task lifecycle_high_segment_negative_checks();
        // 0->1必须满足低段完成、无pending/has_miss且已有request_seen。
        lifecycle_fixture(0);
        memblock_sync_pkg::vector_diag_mshr_revoked[3]=0;
        lifecycle_issue_request(50'h8000101e,16'hc000);
        lifecycle_sample.cur_ptr=1;lifecycle_sample.state=2;
        lifecycle_sample.request_valid=0;lifecycle_sample.response_valid=0;
        lifecycle_step();
        require(memblock_sync_pkg::vector_scalar_mab_lifecycle.poisoned,
                "0->1 with pending low request was accepted");
        lifecycle_fixture(1);
        memblock_sync_pkg::vector_diag_mshr_revoked[3]=0;
        lifecycle_sample.cur_ptr=1;lifecycle_sample.state=3;
        lifecycle_sample.request_valid=0;lifecycle_sample.response_valid=0;
        lifecycle_step();
        require(memblock_sync_pkg::vector_scalar_mab_lifecycle.poisoned,
                "0->1 with unresolved low MISS was accepted");
        lifecycle_fixture(0);
        memblock_sync_pkg::vector_diag_mshr_revoked[3]=0;
        lifecycle_sample.cur_ptr=1;lifecycle_sample.state=2;
        lifecycle_sample.request_valid=0;lifecycle_sample.response_valid=0;
        lifecycle_step();
        require(memblock_sync_pkg::vector_scalar_mab_lifecycle.poisoned,
                "0->1 without request_seen was accepted");
        // pending/has_miss只能存在于state 2/3；request fire只有state2/4合法。
        lifecycle_fixture(0);
        memblock_sync_pkg::vector_diag_mshr_revoked[3]=0;
        lifecycle_issue_request(50'h8000101e,16'hc000);
        lifecycle_sample.state=4;lifecycle_sample.cur_ptr=0;
        lifecycle_sample.request_valid=0;lifecycle_sample.response_valid=0;
        lifecycle_step();
        require(memblock_sync_pkg::vector_scalar_mab_lifecycle.poisoned,
                "pending request in state4 was accepted");
        lifecycle_fixture(0);
        memblock_sync_pkg::vector_diag_mshr_revoked[3]=0;
        lifecycle_sample.state=5;lifecycle_sample.cur_ptr=0;
        lifecycle_sample.request_valid=1;lifecycle_sample.request_ready=1;
        lifecycle_sample.response_valid=0;
        lifecycle_step();
        require(memblock_sync_pkg::vector_scalar_mab_lifecycle.poisoned,
                "request fire in state5 was accepted");
        // 1->0必须处于高分片完成态且不能带pending/has_miss。
        lifecycle_fixture(0);
        memblock_sync_pkg::vector_diag_mshr_revoked[3]=0;
        lifecycle_issue_request(50'h8000101e,16'hc000);
        lifecycle_apply_response(50'h8000101e,11'd0,0,0,0);
        lifecycle_sample.cur_ptr=1;
        lifecycle_issue_request(50'h80001020,16'h0001);
        lifecycle_sample.cur_ptr=0;lifecycle_sample.state=2;
        lifecycle_sample.request_valid=0;lifecycle_sample.response_valid=0;
        lifecycle_step();
        require(memblock_sync_pkg::vector_scalar_mab_lifecycle.poisoned,
                "1->0 in state2 was accepted");
        lifecycle_fixture(0);
        memblock_sync_pkg::vector_diag_mshr_revoked[3]=0;
        lifecycle_issue_request(50'h8000101e,16'hc000);
        lifecycle_apply_response(50'h8000101e,11'd0,0,0,0);
        lifecycle_sample.cur_ptr=1;
        lifecycle_issue_request(50'h80001020,16'h0001);
        lifecycle_apply_response(50'h80001020,11'h10,1,3,48'h80001020);
        lifecycle_sample.cur_ptr=0;lifecycle_sample.state=4;
        lifecycle_sample.request_valid=0;lifecycle_sample.response_valid=0;
        lifecycle_step();
        require(memblock_sync_pkg::vector_scalar_mab_lifecycle.poisoned,
                "1->0 with unresolved high MISS was accepted");
        // 同一高分片重复MISS不得更换MSHR/generation/paddr。
        lifecycle_fixture(0);
        memblock_sync_pkg::vector_diag_mshr_revoked[3]=0;
        lifecycle_issue_request(50'h8000101e,16'hc000);
        lifecycle_apply_response(50'h8000101e,11'd0,0,0,0);
        lifecycle_sample.cur_ptr=1;
        lifecycle_issue_request(50'h80001020,16'h0001);
        lifecycle_apply_response(50'h80001020,11'h10,1,3,48'h80001020);
        lifecycle_install_mshr(4,48'h80001000,5,sample_seq-3,sample_seq-2,2222);
        lifecycle_issue_request(50'h80001020,16'h0001);
        lifecycle_apply_response(50'h80001020,11'h10,1,4,48'h80001020);
        require(memblock_sync_pkg::vector_scalar_mab_lifecycle.poisoned,
                "high segment MISS changed MSHR without poison");
        lifecycle_fixture(0);
        memblock_sync_pkg::vector_diag_mshr_revoked[3]=0;
        lifecycle_issue_request(50'h8000101e,16'hc000);
        lifecycle_apply_response(50'h8000101e,11'd0,0,0,0);
        lifecycle_sample.cur_ptr=1;
        lifecycle_issue_request(50'h80001020,16'h0001);
        lifecycle_apply_response(50'h80001020,11'h10,1,3,48'h80001020);
        lifecycle_issue_request(50'h80001020,16'h0001);
        lifecycle_apply_response(50'h80001020,11'h10,1,3,48'h80001060);
        require(memblock_sync_pkg::vector_scalar_mab_lifecycle.poisoned,
                "high segment MISS changed paddr line without poison");
        lifecycle_fixture(0);
        memblock_sync_pkg::vector_diag_mshr_revoked[3]=0;
        lifecycle_issue_request(50'h8000101e,16'hc000);
        lifecycle_apply_response(50'h8000101e,11'd0,0,0,0);
        lifecycle_sample.cur_ptr=1;
        lifecycle_issue_request(50'h80001020,16'h0001);
        lifecycle_apply_response(50'h80001020,11'h10,1,3,48'h80001020);
        lifecycle_issue_request(50'h80001020,16'h0001);
        lifecycle_mon.mshr_owner[3].generation++;
        lifecycle_apply_response(50'h80001020,11'h10,1,3,48'h80001020);
        require(memblock_sync_pkg::vector_scalar_mab_lifecycle.poisoned,
                "high segment MISS changed MSHR generation without poison");
        // 低段MISS在hit前MSHR释放/失效必须poison；非法cur_ptr不得清除旧binding poison。
        lifecycle_fixture(1);
        memblock_sync_pkg::vector_diag_mshr_revoked[3]=0;
        lifecycle_mon.mshr_owner[3].valid=0;
        lifecycle_sample.state=3;lifecycle_sample.request_valid=0;
        lifecycle_sample.response_valid=0;
        lifecycle_step();
        require(memblock_sync_pkg::vector_scalar_mab_lifecycle.poisoned,
                "low MISS survived MSHR invalidation before hit");
        lifecycle_fixture(1);
        memblock_sync_pkg::vector_diag_mshr_revoked[3]=0;
        responses[3].token++;
        lifecycle_sample.state=3;lifecycle_sample.response_valid=0;
        lifecycle_step();
        require(data.scalar_mab_binding.poisoned,
                "provider token change did not poison binding");
        lifecycle_sample.cur_ptr=1;lifecycle_sample.state=3;
        lifecycle_sample.request_valid=0;lifecycle_sample.response_valid=0;
        lifecycle_step();
        require(memblock_sync_pkg::vector_scalar_mab_lifecycle.poisoned &&
                data.scalar_mab_binding.poisoned,
                "illegal cur_ptr transition cleared binding poison");
    endtask
    task lifecycle_pre_a_checks();
        memblock_sync_pkg::vector_external_a_t saved_a;
        lifecycle_fixture(0);saved_a=memblock_sync_pkg::vector_external_a[3];
        memblock_sync_pkg::vector_external_a[3]='0;responses[3].valid=0;
        lifecycle_sample.state=2;lifecycle_sample.request_valid=1;lifecycle_sample.request_ready=1;
        lifecycle_sample.request_pdest=7;lifecycle_sample.request_vaddr=50'h8000101e;
        lifecycle_sample.request_fullva=64'h8000101e;lifecycle_sample.request_mask=16'hc000;
        lifecycle_step();lifecycle_sample.request_valid=0;lifecycle_sample.state=3;
        lifecycle_sample.response_valid=1;lifecycle_sample.response_pdest=7;
        lifecycle_sample.response_vaddr=50'h8000101e;lifecycle_sample.response_fullva=64'h8000101e;
        lifecycle_sample.response_from_mab=1;lifecycle_sample.causes=11'h10;
        lifecycle_sample.handled=1;lifecycle_sample.trigger=4'hf;lifecycle_sample.mshr=3;
        lifecycle_sample.paddr=48'h8000101e;lifecycle_step();lifecycle_sample.response_valid=0;
        require(!data.scalar_mab_binding.valid && !data.scalar_mab_binding.poisoned &&
                !data.consume_vector_scalar_mab_external_wait_sample(sample_seq),"preA granted wait or poisoned future A");
        saved_a.accept_sample=sample_seq+1;memblock_sync_pkg::vector_external_a[3]=saved_a;
        responses[3].valid=1;responses[3].accept_sample=saved_a.accept_sample;lifecycle_step(1);
        require(data.consume_vector_scalar_mab_external_wait_sample(sample_seq),"first real A did not establish wait");
    endtask
    // 抽象职责：head0仍有效时首次封存真实年轻owner1，检查到head前后的消费及撤销。
    task lifecycle_young_owner_checks();
        longint unsigned transport_reset;
        lifecycle_fixture(1,0,1);
        require(data.get_status(0).active && data.get_status(1).active &&
                data.dispatch_progress.terminal_done_uid==0 && data.scalar_mab_binding.valid &&
                data.scalar_mab_binding.owner.uid==1 &&
                !data.consume_vector_scalar_mab_external_wait_sample(sample_seq),
                "young UID1 was not first sealed behind active head UID0");
        data.dispatch_progress.terminal_done_uid=1;lifecycle_step(1);
        require(data.consume_vector_scalar_mab_external_wait_sample(sample_seq),
                "previously sealed young UID1 could not consume at head");
        for(int unsigned scenario=0;scenario<3;scenario++) begin
            lifecycle_fixture(1,scenario%2,1);
            transport_reset=mem_access_base_sequence::l2_response_reset_epoch;
            require(data.scalar_mab_binding.valid && data.scalar_mab_binding.owner.uid==1 &&
                    data.dispatch_progress.terminal_done_uid==0,
                    "young revocation fixture was not sealed before head advancement");
            case(scenario)
                0:responses[3].phase=MEMBLOCK_EXTERNAL_DRIVEN;
                2:mem_access_base_sequence::l2_response_reset_epoch++;
            endcase
            lifecycle_step(1,scenario==1);
            require(!data.consume_vector_scalar_mab_external_wait_sample(sample_seq),
                    "young revoked owner consumed behind older head");
            responses[3].phase=MEMBLOCK_EXTERNAL_QUEUED;
            mem_access_base_sequence::l2_response_reset_epoch=transport_reset;
            lifecycle_step();data.dispatch_progress.terminal_done_uid=1;lifecycle_step(1);
            require(!data.consume_vector_scalar_mab_external_wait_sample(sample_seq) &&
                    data.scalar_mab_binding.poisoned,
                    $sformatf("young revoked transport %0d rebound at head",scenario));
        end
    endtask
    // 抽象职责：制造当前sample完整旧合同正例，让错误fallback必然被断言捕获。
    // 仅软件输入；新生命周期的valid/poison保持正式observe/invalidate产生的结果。
    task lifecycle_no_fallback_checks();
        memblock_sync_pkg::vector_scalar_mab_observation_t raw;
        for(int unsigned scenario=0;scenario<2;scenario++) begin
            lifecycle_fixture();raw=memblock_sync_pkg::vector_scalar_mab;
            if(scenario==0) begin
                responses[3].phase=MEMBLOCK_EXTERNAL_DRIVEN;lifecycle_step(1);
                responses[3].phase=MEMBLOCK_EXTERNAL_QUEUED;lifecycle_step();
            end else begin
                lifecycle_mon.invalidate_scalar_mab_lifecycle();lifecycle_step();
            end
            raw.sample_seq=sample_seq;memblock_sync_pkg::vector_scalar_mab=raw;
            status.first_split_access.request_sample_seq=sample_seq-3;
            status.first_split_access.data_sample_seq=sample_seq-1;
            status.first_split_access.response_sample_seq=sample_seq;
            require(memblock_sync_pkg::vector_scalar_mab_tracking && data.scalar_mab_consumed_count==0 &&
                    !data.consume_vector_scalar_mab_external_wait_sample(sample_seq) &&
                    data.scalar_mab_consumed_count==0,
                    $sformatf("strict context %0d fell back to complete current transient proof",scenario));
            require(data.consume_vector_scalar_mab_transient_external_wait_sample(sample_seq) &&
                    data.scalar_mab_consumed_count==1,
                    $sformatf("fallback test %0d lacked an independently positive old contract",scenario));
        end
    endtask
    task lifecycle_checks();
        longint unsigned saved_sample,saved_transport;
        realtime before_time;
        process current_process;
        string saved_rng;
        memblock_sync_pkg::vector_scalar_cache_owner_t owner;
        memblock_lq_key_t lq;
        saved_sample=memblock_sync_pkg::dut_sample_seq;
        saved_transport=mem_access_base_sequence::l2_response_reset_epoch;
        // 运输reset与split reset刻意不同；各自current就必须通过，不能跨域比较计数值。
        mem_access_base_sequence::l2_response_reset_epoch=memblock_sync_pkg::get_l2tlb_current_reset_epoch()+7;
        lifecycle_fixture();before_time=$realtime;current_process=process::self();saved_rng=current_process.get_randstate();
        for(int unsigned i=0;i<7000;i++) begin
            lifecycle_sample.state=i%2?2:3;
            lifecycle_sample.response_valid=0;lifecycle_sample.causes='x;lifecycle_sample.mshr='x;
            lifecycle_step(i%2);
            watchdog.dispatch_sample_complete();watchdog.dispatch_finish_sample_diagnostic();
            require(watchdog.idle_count==5999 && errors.count==0 &&
                    watchdog.scalar_diagnostic_holds==i+1,"persistent lowpart gaps incorrectly aged");
            require(!data.consume_vector_scalar_mab_external_wait_sample(sample_seq),"persistent sample consumed twice");
        end
        require($realtime==before_time && saved_rng==current_process.get_randstate() &&
                data.scalar_mab_consumed_count==7000,"persistent wait changed time/RNG or count");
        responses[3].phase=MEMBLOCK_EXTERNAL_DRIVEN;lifecycle_step();
        watchdog.dispatch_sample_complete();watchdog.dispatch_finish_sample_diagnostic();
        require(watchdog.idle_count==6000 && errors.count==1,"DRIVEN did not restore original 6000 boundary");
        for(int unsigned scenario=0;scenario<43;scenario++) lifecycle_negative(scenario);
        lifecycle_response_checks();
        lifecycle_high_segment_checks();lifecycle_high_segment_negative_checks();
        lifecycle_pre_a_checks();
        lifecycle_young_owner_checks();lifecycle_no_fallback_checks();
        // LQ解除映射后仅MAB合同仍可读；原Replay查询必须拒绝。
        lifecycle_fixture();lq='{flag:status.lqIdx_flag,value:status.lqIdx_value};
        data.release_uid_lq_mapping(0);lifecycle_step();
        require(data.consume_vector_scalar_mab_external_wait_sample(sample_seq) &&
                !data.probe_vector_scalar_cache_owner(0,0,lq.flag,lq.value,
                  memblock_sync_pkg::dispatch_flush_epoch,owner),"MAB reader changed original Replay/LQ contract");
        // 物理holder不能冷建：停采后恢复完全相同的低段MISS仍无新admission。
        lifecycle_mon.invalidate_scalar_mab_lifecycle();lifecycle_step();
        require(!data.consume_vector_scalar_mab_external_wait_sample(sample_seq),"holder cold-bound without admission");
        lifecycle_fixture();lifecycle_step(1);
        require(data.consume_vector_scalar_mab_external_wait_sample(sample_seq),"new admission did not rebuild valid lifetime");
        memblock_sync_pkg::dut_sample_seq=saved_sample;
        mem_access_base_sequence::l2_response_reset_epoch=saved_transport;
        `uvm_info("SCALAR_MAB_LIFECYCLE_SOFT_PASS","persistent lowpart, split/transport domains, 7000 gaps and revocation cases PASS; software-only",UVM_LOW)
    endtask
    // 抽象职责：直接核验标量 Replay pre-A 只读证明、双形态目标可见性和 QUEUED-only consume 合同。
    task replay_pre_a_checks();
        memblock_lq_key_t lq;
        int unsigned consumed_before;
        lq='{flag:0,value:0};
        memblock_sync_pkg::vector_scalar_mab_tracking=0;
        replay_pre_a_fixture(1);
        consumed_before=data.scalar_mab_consumed_count;
        require(data.scalar_lq_head_external_wait_expected(0,lq,0,0,sample_seq) &&
                data.scalar_replay_pre_a_wait_expected(0,sample_seq),
                "Replay pre-A FIFO-head proof rejected");
        require(!data.scalar_replay_external_wait_expected(0,sample_seq) &&
                !data.consume_vector_scalar_replay_external_wait_sample(sample_seq) &&
                data.scalar_mab_consumed_count==consumed_before,
                "Replay pre-A leaked QUEUED or macro consume contract");
        replay_pre_a_fixture(0);
        require(data.scalar_lq_head_external_wait_expected(0,lq,0,0,sample_seq) &&
                data.scalar_replay_pre_a_wait_expected(0,sample_seq),
                "Replay pre-A acquire-pending proof rejected");
        for(int unsigned scenario=0;scenario<29;scenario++) begin
            replay_pre_a_fixture(scenario==28 ? 0 : 1);
            case(scenario)
                0:memblock_sync_pkg::vector_pre_a_hardware.valid=0;
                1:memblock_sync_pkg::vector_pre_a_hardware.sample_seq=sample_seq-1;
                2:memblock_sync_pkg::vector_pre_a_hardware.internal_ready=1;
                3:memblock_sync_pkg::vector_pre_a_hardware.fifo_full=0;
                4:memblock_sync_pkg::vector_pre_a_hardware.external_valid=0;
                5:memblock_sync_pkg::vector_pre_a_hardware.external_ready=1;
                6:memblock_sync_pkg::vector_pre_a_hardware.external_source=4;
                7:memblock_sync_pkg::vector_pre_a_hardware.external_address+=64;
                8:memblock_sync_pkg::vector_pre_a_hardware.acquire_pending='0;
                9:provider.pre_a_root.valid=0;
                10:provider.pre_a_root.complete=0;
                11:provider.pre_a_root.sample_seq=sample_seq-1;
                12:provider.pre_a_root.service_cycle++;
                13:provider.pre_a_root.previous.pool_count--;
                14:provider.pre_a_root.current.capacity_only=0;
                15:begin
                    provider.pre_a_root.previous.opcode=4'b1110;
                    provider.pre_a_root.current.opcode=4'b1110;
                end
                16:provider.pre_a_root.eligible_now_count=0;
                17:provider.pre_a_root.due_cycle=provider.pre_a_root.service_cycle;
                18:memblock_sync_pkg::vector_external_a[3].valid=1;
                19:provider.snapshot[3].valid=1;
                20:data.scalar_replay_binding[0].valid=1;
                21:data.scalar_replay_binding[0].poisoned=1;
                22:memblock_sync_pkg::vector_scalar_replay[0].replay_matched=0;
                23:memblock_sync_pkg::vector_mshr_validity[3].valid=0;
                24:memblock_sync_pkg::vector_diag_mshr_revoked[3]=1;
                25:begin
                    memblock_sync_pkg::vector_scalar_mab.valid=1;
                    memblock_sync_pkg::vector_scalar_mab.rob_flag=0;
                    memblock_sync_pkg::vector_scalar_mab.rob_value=0;
                end
                26:data.global_stop_prepare_requested=1;
                27:data.flush_in_progress=1;
                28:memblock_sync_pkg::vector_pre_a_hardware.acquire_pending[3]=0;
            endcase
            consumed_before=data.scalar_mab_consumed_count;
            require(!data.scalar_lq_head_external_wait_expected(0,lq,0,0,sample_seq) &&
                    !data.scalar_replay_pre_a_wait_expected(0,sample_seq) &&
                    !data.consume_vector_scalar_replay_external_wait_sample(sample_seq) &&
                    data.scalar_mab_consumed_count==consumed_before,
                    $sformatf("Replay pre-A negative %0d accepted or consumed",scenario));
        end
        `uvm_info("SCALAR_REPLAY_PRE_A_SOFT_PASS",
            "FIFO-head/acquire-pending positives, hardware/root/owner/binding negatives and QUEUED-only consume PASS; software-only",UVM_LOW)
    endtask
    // 抽象职责：直接核验只读标量 LQ head 证明对 transient MAB、lifecycle MAB 与 Replay 的
    // 正例及关键拒绝边界；不写 consumed 状态，原 consume 入口仍保持每 sample 一次。
    task scalar_lq_head_proof_checks();
        memblock_lq_key_t lq;
        int unsigned consumed_before;
        lq='{flag:0,value:0};
        memblock_sync_pkg::vector_scalar_mab_tracking=0;
        fixture();
        memblock_sync_pkg::vector_scalar_lq_head_valid=1;
        memblock_sync_pkg::vector_scalar_lq_head_flag=0;
        memblock_sync_pkg::vector_scalar_lq_head_value=0;
        consumed_before=data.scalar_mab_consumed_count;
        require(data.scalar_lq_head_external_wait_expected(0,lq,0,0,sample_seq),
                "transient MAB scalar LQ head proof rejected");
        require(data.scalar_mab_consumed_count==consumed_before,
                "transient MAB read-only proof consumed macro quota");
        require(data.consume_vector_scalar_mab_external_wait_sample(sample_seq) &&
                data.scalar_mab_consumed_count==consumed_before+1,
                "transient MAB original consume contract changed");
        require(!data.consume_vector_scalar_mab_external_wait_sample(sample_seq),
                "transient MAB consumed twice in one sample");
        // transient MAB 的 split 水位必须与当前/上一拍 capture 对齐。
        fixture();memblock_sync_pkg::vector_scalar_mab_tracking=0;
        memblock_sync_pkg::vector_scalar_lq_head_valid=1;
        memblock_sync_pkg::vector_scalar_lq_head_flag=0;
        memblock_sync_pkg::vector_scalar_lq_head_value=0;
        data.split_observed_sample_seq=sample_seq-2;
        require(!data.scalar_lq_head_external_wait_expected(0,lq,0,0,sample_seq),
                "transient MAB stale split watermark accepted");
        fixture();memblock_sync_pkg::vector_scalar_mab_tracking=0;
        memblock_sync_pkg::vector_scalar_lq_head_valid=1;
        memblock_sync_pkg::vector_scalar_lq_head_flag=0;
        memblock_sync_pkg::vector_scalar_lq_head_value=0;
        data.split_observed_reset_epoch++;
        require(!data.scalar_lq_head_external_wait_expected(0,lq,0,0,sample_seq),
                "transient MAB split reset epoch mismatch accepted");

        lifecycle_fixture();
        memblock_sync_pkg::vector_scalar_lq_head_valid=1;
        memblock_sync_pkg::vector_scalar_lq_head_flag=0;
        memblock_sync_pkg::vector_scalar_lq_head_value=0;
        consumed_before=data.scalar_mab_consumed_count;
        require(data.scalar_lq_head_external_wait_expected(0,lq,0,0,sample_seq),
                "lifecycle MAB scalar LQ head proof rejected");
        require(data.scalar_mab_consumed_count==consumed_before,
                "lifecycle MAB read-only proof consumed macro quota");
        require(data.consume_vector_scalar_mab_external_wait_sample(sample_seq) &&
                data.scalar_mab_consumed_count==consumed_before+1,
                "lifecycle MAB original consume contract changed");
        require(!data.scalar_lq_head_external_wait_expected(0,lq,1,0,sample_seq),
                "lifecycle MAB mismatched head ROB accepted");
        data.global_stop_prepare_requested=1;
        require(!data.scalar_lq_head_external_wait_expected(0,lq,0,0,sample_seq),
                "lifecycle MAB global stop accepted");
        data.global_stop_prepare_requested=0;

        memblock_sync_pkg::vector_scalar_mab_tracking=0;
        replay_fixture();
        consumed_before=data.scalar_mab_consumed_count;
        require(data.scalar_lq_head_external_wait_expected(0,lq,0,0,sample_seq),
                "Replay scalar LQ head proof rejected");
        require(data.scalar_mab_consumed_count==consumed_before,
                "Replay read-only proof consumed macro quota");
        require(data.consume_vector_scalar_replay_external_wait_sample(sample_seq) &&
                data.scalar_mab_consumed_count==consumed_before+1,
                "Replay original consume contract changed");
        require(data.scalar_lq_head_external_wait_expected(0,lq,0,0,sample_seq),
                "Replay read-only proof changed after macro consume");
        require(!data.consume_vector_scalar_replay_external_wait_sample(sample_seq),
                "Replay original consume did not dedup same sample");
        data.dispatch_progress.terminal_done_uid=1;
        require(!data.scalar_lq_head_external_wait_expected(0,lq,0,0,sample_seq),
                "Replay proof accepted uid before terminal cursor");
        data.dispatch_progress.terminal_done_uid=0;
        memblock_sync_pkg::vector_scalar_mab.valid=1;
        memblock_sync_pkg::vector_scalar_mab.rob_flag=0;
        memblock_sync_pkg::vector_scalar_mab.rob_value=0;
        require(!data.scalar_lq_head_external_wait_expected(0,lq,0,0,sample_seq),
                "Replay proof accepted same-ROB MAB conflict");
        memblock_sync_pkg::vector_scalar_mab_tracking=0;
        replay_pre_a_fixture(1);
        consumed_before=data.scalar_mab_consumed_count;
        require(data.scalar_lq_head_external_wait_expected(0,lq,0,0,sample_seq) &&
                data.scalar_replay_pre_a_wait_expected(0,sample_seq) &&
                !data.scalar_replay_external_wait_expected(0,sample_seq) &&
                !data.consume_vector_scalar_replay_external_wait_sample(sample_seq) &&
                data.scalar_mab_consumed_count==consumed_before,
                "Replay pre-A scalar LQ head proof leaked QUEUED/consume contract");
        `uvm_info("SCALAR_LQ_HEAD_PROOF_SOFT_PASS",
            "read-only transient/lifecycle/Replay QUEUED+pre-A proof, split/stop/cursor/conflict boundaries and consume contract PASS; software-only",UVM_LOW)
    endtask
    virtual task body();
        longint unsigned saved_owner;
        seq_csr_common::init();data=common_data_transaction::get();ctrl=lsq_ctrl_model::get();
        saved_owner=mem_access_base_sequence::dcache_owner_generation;
        mem_access_base_sequence::dcache_owner_generation=100;
        errors=new();uvm_report_cb::add(null,errors);
        fixture();finish_sample();require(watchdog.idle_count==5999 && watchdog.scalar_diagnostic_holds==1,
                "eligible MISS with RM eligibility0 rejected");
        for(int unsigned order=1;order<=3;order++) check_producer_order(order);
        check_producer_order(1,31);
        check_producer_order(3,32);
        check_late_publisher();
        check_producer_order(3,1,MEMBLOCK_EXTERNAL_DRIVEN);
        check_producer_order(3,1,MEMBLOCK_EXTERNAL_QUEUED,1);
        check_capture_decode();
        // 任一生产者不发布都必须有界UNKNOWN，仍在同sample精确6000报错。
        for(int unsigned missing=0;missing<3;missing++) begin
            fixture();
            case(missing)
                0:data.split_observed_sample_seq=sample_seq-1;
                1:memblock_sync_pkg::vector_external_capture_sample=sample_seq-1;
                2:provider.sample=sample_seq-1;
            endcase
            finish_sample();
            require(errors.count==1 && watchdog.idle_count==6000 && watchdog.scalar_diagnostic_holds==0,
                    "missing publisher did not retain original exact 6000 failure");
        end
        for(int unsigned scenario=0;scenario<25;scenario++) begin
            fixture();
            case(scenario)
                0:status.first_split_access.valid=0;
                1:status.first_split_access.dynamic_epoch++;
                2:status.first_split_access.reset_epoch++;
                3:status.first_split_access.rob_key.value++;
                4:status.first_split_access.response_sample_seq--;
                5:status.first_split_access.data_sample_seq=sample_seq;
                6:status.first_split_access.original_vaddr+=8;
                7:status.first_split_access.response_vaddr+=8;
                8:status.first_split_access.response_need_replay=0;
                9:status.first_split_access.response_nc=1;
                10:status.first_split_access.response_mmio=1;
                11:memblock_sync_pkg::vector_scalar_mab.cur_ptr=1;
                12:memblock_sync_pkg::vector_scalar_mab.state=2;
                13:memblock_sync_pkg::vector_scalar_mab.has_miss=0;
                14:memblock_sync_pkg::vector_scalar_mab.uncache=1;
                15:memblock_sync_pkg::vector_scalar_mab.exception=1;
                16:memblock_sync_pkg::vector_scalar_mab.mshr_generation++;
                17:memblock_sync_pkg::vector_scalar_mab.raw_version++;
                18:memblock_sync_pkg::vector_external_a[3].accept_sample++;
                19:responses[3].line_addr+=64;
                20:responses[3].phase=MEMBLOCK_EXTERNAL_DRIVEN;
                21:responses[3].source=4;
                22:status.fault=1;
                23:status.replay_pending=1;
                24:status.rob_commit=1;
            endcase
            publish_provider();finish_sample();
            require(errors.count==1 && watchdog.idle_count==6000 && data.scalar_mab_consumed_count==0,
                    $sformatf("MAB negative scenario %0d retained false eligibility",scenario));
        end
        fixture();publish_provider(1);finish_sample();
        require(errors.count==1 && watchdog.idle_count==6000,"same-sample D backpressure was ignored");
        replay_decode_checks();replay_wait_checks();lifecycle_checks();replay_pre_a_checks();scalar_lq_head_proof_checks();
        uvm_report_cb::delete(null,errors);data.reset_all_tables(1);
        mem_access_base_sequence::dcache_owner_generation=saved_owner;
        `uvm_info("SCALAR_MAB_SOFT_PASS",$sformatf("%0d assertions PASS; software-only, original local thresholds",checks),UVM_LOW)
    endtask
endclass
class memblock_scalar_mab_wait_soft_vseq extends virtual_base_sequence;
    `uvm_object_utils(memblock_scalar_mab_wait_soft_vseq)
    function new(string name="memblock_scalar_mab_wait_soft_vseq");super.new(name);endfunction
    virtual task body();
        soft_test_scalar_mab_wait_sequence seq;
        seq=soft_test_scalar_mab_wait_sequence::type_id::create("scalar_mab_soft");seq.start(null);
    endtask
endclass
`endif
