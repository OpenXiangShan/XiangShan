`ifndef MEMBLOCK_VECTOR_ORDERED_MACRO_WAIT_SOFT_VSEQ__SV
`define MEMBLOCK_VECTOR_ORDERED_MACRO_WAIT_SOFT_VSEQ__SV
// 仅捕获软件专项明确请求的一次诊断合同错误，不安装到真实DUT回归。
class vector_partial_expected_fatal extends uvm_report_catcher;
    string expected_id;
    int unsigned expected,caught;
    function new(string name="vector_partial_expected_fatal");super.new(name);endfunction
    virtual function action_e catch();
        if(expected!=0 && get_severity()==UVM_FATAL && get_id()==expected_id) begin
            expected--;caught++;return CAUGHT;
        end
        return THROW;
    endfunction
endclass
// 人工事件只用于软件合同自测；通过正式账本、observer和adapter构造不同DATA布局的head场景。
class soft_test_vector_ordered_macro_wait_sequence extends soft_test_vector_lane_wait_sequence;
    `uvm_object_utils(soft_test_vector_ordered_macro_wait_sequence)
    memblock_vector_dispatch_xaction watchdog;
    memblock_vector_progress_expected_error progress_errors;
    // 只供软件夹具输入真实pressure decoder；不驱动DUT或增加正式执行事实。
    vector_merge_observer_pkg::vector_merge_observer_monitor::lane_pressure_sample_t pressure_sample;
    memblock_sync_pkg::vector_lane_merge_pressure_t pressure_capture[2];
    memblock_sync_pkg::vector_lane_internal_merge_pressure_t internal_pressure_capture[2];
    // 软件MAB输入保存四态；所有人工请求/返回只交正式observer入口，真实DUT不使用这些字段。
    vector_merge_observer_pkg::vector_merge_observer_monitor::vector_mab_sample_t mab_sample;
    vector_merge_observer_pkg::vector_merge_observer_monitor::vector_mab_owner_sample_t mab_admissions[3];
    vector_merge_observer_pkg::vector_merge_observer_monitor::vector_ordered_element_sample_t mab_elements[2];
    // 软件复用正式内部decoder，构造真实空held/pipeline场景，不直接伪造公开valid。
    vector_merge_observer_pkg::vector_merge_observer_monitor::ordered_internal_sample_t internal_sample;
    int unsigned partial_fixture_count;
    // forward-store 软件夹具复用正式 monitor/provider 入口；不驱动 DUT。
    memblock_sync_pkg::vector_forward_store_wait_t forward_fw;
    bit [15:0] forward_rank_valid;
    bit [15:0][4:0] forward_ranks;
    vector_merge_observer_pkg::vector_merge_observer_monitor::forward_store_raw_sample_t forward_raw;
    vector_merge_observer_pkg::vector_merge_observer_monitor::scalar_replay_sample_t forward_replays[72];
    vector_merge_observer_pkg::vector_merge_observer_monitor::scalar_replay_block_sq_sample_t forward_block_sqs[72];
    function new(string name="soft_test_vector_ordered_macro_wait_sequence");super.new(name);endfunction

    // 抽象职责：通过正式软件入口建立store0仅等SQ释放、load1为LQ头、load2保持在lane的状态。
    // 人工端口输入只用于本软件场景，不驱动DUT、不更改真实回归激励或资源事实。
    function void global_lq_owner_fixture(input int unsigned lane=0,input bit wrapped=0,
        input bit pre_a_suffix=0,input bit ordered_head=0);
        main_control_transaction store_tr,head_tr,young_tr;
        memblock_vector_runtime store_rt;
        memblock_vec_issue_item_t item;
        memblock_vector_writeback_handler handler;
        memblock_sync_pkg::dispatch_raw_iq_feedback_t feedback_raw;
        memblock_sync_pkg::dispatch_raw_vec_wb_t wb_raw;
        memblock_wb_event_t event_item;
        memblock_sync_pkg::dispatch_raw_vec_flow_t raw;
        memblock_uid_t commit_uids[$];
        lsq_commit_handler commits;
        memblock_lq_key_t unused_lq;
        memblock_sq_key_t first_sq;
        reset_fixture();memblock_sync_pkg::dut_sample_seq=10;
        memblock_sync_pkg::vector_diag_merge_revoked='0;memblock_sync_pkg::vector_diag_mshr_revoked='0;
        require(lane<2,"physical LQ fixture lane");
        store_tr=install(0,MEMBLOCK_VEC_FORM_NORMAL,1,1,8);route_members(0);
        store_rt=data.vec_runtime_table[0];
        require(store_rt.data_uop_num==2 && store_rt.range_size>1,"older store needs natural multi-entry layout");
        handler=memblock_vector_writeback_handler::type_id::create("physical_head_store_results");
        for(int unsigned i=0;i<store_rt.data_uop_num;i++) begin
            item=data.vector_unordered_issue_q[0];
            require(item.uid==0 && data.reserve_vector_issue(item,lane,ctrl.lq_deq_ptr,1),"older store reserve");
            accept_item(item,lane,10);
            feedback_raw=memblock_sync_pkg::make_empty_raw_iq_feedback();
            feedback_raw.valid=1;feedback_raw.vector_feedback=1;feedback_raw.hit=1;feedback_raw.sq_valid=1;
            feedback_raw.port_id=lane;feedback_raw.sq_flag=store_rt.uop[i].sq_start.flag;
            feedback_raw.sq_value=store_rt.uop[i].sq_start.value;feedback_raw.sample_seq=11;
            feedback_raw.sample_flush_epoch=store_rt.activation_flush_epoch;
            require(handler.convert_feedback(feedback_raw,event_item) && handler.handle_feedback(event_item),
                "older store success feedback missing");
            wb_raw='{default:'0};wb_raw.valid=1;wb_raw.port_id=lane;wb_raw.sample_seq=12;
            wb_raw.sample_flush_epoch=store_rt.activation_flush_epoch;wb_raw.trigger=4'hf;
            wb_raw.rob_flag=store_rt.rob_key.flag;wb_raw.rob_value=store_rt.rob_key.value;
            wb_raw.vuop_idx=7'(i);wb_raw.pdest=store_tr.vec_table.uop[i].pdest;
            require(handler.convert(wb_raw,event_item) && handler.handle(event_item),"older store final WB missing");
            require(store_rt.uop[i].feedback_success_seen,"older store feedback not preserved");
        end
        require(data.main_table_ready && store_rt.execution_done() && data.vector_normal_commit_ready(0) &&
            store_rt.fault_count==0,"older store not ready for modeled commit");
        commits=lsq_commit_handler::type_id::create("physical_head_store_commit");
        commits.bind_lsq_ctrl(ctrl);commit_uids.push_back(0);
        require(commits.mark_rob_commit_batch(commit_uids),"older store modeled commit rejected");
        unused_lq=store_rt.uop[0].lq_start;first_sq=store_rt.uop[0].sq_start;
        ctrl.settle_vector_entry(1,unused_lq,first_sq);ctrl.release_sq(1);
        require(store_rt.released_count==1 && !store_rt.resources_released() &&
            data.vec_range_owner_by_sq.num()==store_rt.data_uop_num*store_rt.range_size-1 &&
            data.get_status(0).rob_commit && data.get_status(0).active &&
            !data.get_status(0).terminal_done && data.dispatch_progress.terminal_done_uid==0,
            "older store must wait only for remaining SQ resources");
        if(wrapped) begin
            ctrl.lq_enq_ptr='{flag:0,value:(`MEMBLOCK_DUT_LQ_SIZE-2)};ctrl.lq_deq_ptr=ctrl.lq_enq_ptr;
        end
        head_tr=install(1,MEMBLOCK_VEC_FORM_NORMAL,0,ordered_head ? 2 : (pre_a_suffix ? 1 : 0),
            (ordered_head || pre_a_suffix) ? 8 : 4,0,
            ordered_head ? MEMBLOCK_VEC_MODE_INDEXED_ORDERED : MEMBLOCK_VEC_MODE_STRIDED);
        route_members(1);rt=data.vec_runtime_table[1];
        require(rt.data_uop_num==(ordered_head ? 4 : (pre_a_suffix ? 2 : 1)) &&
            !rt.is_store && rt.is_ordered==ordered_head && !rt.is_fof,
            "physical head requires natural ordinary-load layout");
        for(int unsigned i=0;i<(ordered_head ? 1 : rt.data_uop_num);i++) begin
            item=ordered_head ? data.vector_ordered_issue_q[0] : data.vector_unordered_issue_q[0];
            require(item.uid==1 && data.reserve_vector_issue(item,lane,ctrl.lq_deq_ptr,1),"physical head reserve");
            accept_item(item,lane,10);
        end
        adapter=dispatch_monitor_event_adapter::type_id::create("physical_head_adapter");
        require(mon.begin_flow_observation(1),"physical head observer begin");
        foreach(mon.slot_valid[i]) mon.slot_valid[i]=0;
        foreach(mon.mshr_owner[i]) begin mon.mshr_owner[i]='0;mon.mshr_generation[i]=0;end
        mon.new_mshr_mask='0;mon.captured_ordered_wait='0;captured[0]='0;captured[1]='0;
        mon.mshr_generation[3]=3;mon.mshr_generation[5]=9;
        mon.mshr_owner[3]='{valid:1,line_addr:48'h80001000,generation:3,allocation_sample:11};
        mon.mshr_owner[5]='{valid:1,line_addr:48'h80001040,generation:9,allocation_sample:11};
        for(int unsigned i=0;i<(ordered_head ? 1 : rt.data_uop_num);i++) begin
            raw='{default:'0};raw.allocation=1;raw.rob_value=1;raw.slot=4'(4+i);raw.generation=1;
            raw.allocation_sample=10;raw.sample_seq=10;raw.uop_idx=7'(i);raw.flow_budget=2;
            raw.pdest=head_tr.vec_table.uop[i].pdest;raw.sample_flush_epoch=rt.activation_flush_epoch;
            raw.observation_version=memblock_sync_pkg::vector_flow_observation_version;send_raw(raw);
            for(int unsigned j=0;j<2;j++)
                given_request(raw,64'h80001000+64'(i*64+j*8),8'(i*2+j),0,15);
            for(int unsigned j=0;j<2;j++) begin
                raw.allocation=0;raw.external_miss=1;raw.handled_by_mshr=1;raw.sample_seq=15;
                raw.vaddr=64'h80001000+64'(i*64+j*8);raw.elem_idx=8'(i*2+j);raw.elem_inside=0;raw.mask=15;
                raw.miss_paddr=48'(raw.vaddr);raw.mshr_id=i==0 ? 3 : 5;
                raw.mshr_generation=i==0 ? 3 : 9;raw.mshr_allocation_sample=11;send_raw(raw);
            end
        end
        young_tr=install(2,MEMBLOCK_VEC_FORM_NORMAL,0,1,8);route_members(2);data.main_table_ready=0;
        item=data.vector_unordered_issue_q[0];
        require(item.uid==2 && item.vuopIdx==0 && data.reserve_vector_issue(item,lane,ctrl.lq_deq_ptr,1),
            "physical head younger reservation");
        watchdog=memblock_vector_dispatch_xaction::type_id::create("physical_lq_watchdog");
        watchdog.scheduler=scheduler;watchdog.warn_cycles=6000;watchdog.memblock_dispatch_ready_timeout=5000;
        watchdog.item_by_lane[lane]=item;watchdog.occupied[lane]=1;held=watchdog;
        progress_errors.count=0;errors.expected=0;
        provider=new();data.vector_external_provider=provider;foreach(records[i]) records[i]='0;
        memblock_sync_pkg::dut_sample_seq=15;publish_group(15);
        memblock_sync_pkg::vector_external_a[3]='{valid:1,source:3,line_addr:48'h80001000,
            accept_sample:14,mshr_generation:3,mshr_allocation_sample:11,
            raw_version:memblock_sync_pkg::vector_flow_observation_version};
        memblock_sync_pkg::vector_external_a[5]='0;
        records[3].valid=1;records[3].phase=MEMBLOCK_EXTERNAL_QUEUED;records[3].source=3;
        records[3].line_addr=48'h80001000;records[3].accept_sample=14;records[3].token=1126;
        records[3].source_generation=2;records[3].reset_epoch=mem_access_base_sequence::l2_response_reset_epoch;
        records[3].owner_generation=mem_access_base_sequence::dcache_owner_generation;
        pressure_sample='0;pressure_sample.pipe_ready=1;pressure_sample.threshold_valid=1;
        pressure_sample.head_rob_value=1;pressure_sample.held_valid=1;pressure_sample.held_rob_value=2;
        pressure_sample.held_fuop=young_tr.fuOpType;pressure_capture[0]='0;pressure_capture[1]='0;
        mon.decode_lane_merge_pressure(pressure_sample,0,pressure_capture[lane]);
        require(pressure_capture[lane].valid,"physical head real pressure decode");
        global_head_progress_publish(15);
        require(data.dispatch_progress.terminal_done_uid==0 &&
            data.vec_range_owner_by_lq[rob_order_util::lq_to_map_key(ctrl.lq_deq_ptr)].uid==1,
            "physical LQ owner must differ from terminal prefix");
        void'(watchdog.observe_oldest_macro_progress());
    endfunction
    // 抽象职责：有序物理头沿正式observer/adapter建立全局因果链；只验证诊断进展。
    task ordered_global_progress_fixture(input int unsigned lane,input bit first_mshr);
        memblock_sync_pkg::dispatch_raw_vec_flow_t raw;
        string key;
        global_lq_owner_fixture(lane,0,0,1);
        foreach(records[i]) records[i]='0;
        memblock_sync_pkg::vector_external_a[3]='0;response_snapshot();
        require(!watchdog.dispatch_lane_blocker_progress(lane,1,15) &&
            watchdog.lane_global_progress_baseline[lane].valid,
            "ordered global first sight must establish baseline only");
        if(first_mshr) begin
            key=rt.last_handled_miss_key[0];raw=rt.external_dependencies[key].miss;
            rt.external_dependencies.delete(key);rt.external_key_count[0]--;
            raw.sample_seq=17;send_raw(raw);
        end else global_lq_owner_flow(17);
        global_head_progress_publish(17);
    endtask
    // 两lane分别核实新MSHR/FLOW一次计功，重复/坏身份和无进展仍命中原5000。
    task test_ordered_global_progress();
        string key;
        int unsigned caught_before;
        string rejects[10]='{"pressure","owner_epoch","owner_offset","head_uop",
            "merge_generation","mshr_revoked","historical","wrong_mode","unfired","consumed"};
        for(int unsigned lane=0;lane<2;lane++) begin
            for(int unsigned stage=0;stage<2;stage++) begin
                ordered_global_progress_fixture(lane,stage==0);
                age=4999;settle(1,lane);require(age==0,"ordered global real stage not recognized");
                settle(1,lane);require(age==1,"ordered global stage counted twice");
                caught_before=errors.caught;age=4999;errors.expected=1;settle(1,lane);
                require(age==5000 && errors.expected==0 && errors.caught==caught_before+1,
                    "ordered global repeat bypassed5000");
                `uvm_info("VEC_ORDERED_GLOBAL_PROGRESS_CASE",$sformatf("once_lane%0d_stage%0d PASS; software-only",lane,stage),UVM_LOW)
            end
            for(int unsigned mode=0;mode<10;mode++) begin
                memblock_lq_map_key_t owner_key;
                ordered_global_progress_fixture(lane,1);key=rt.last_handled_miss_key[0];
                owner_key=rob_order_util::lq_to_map_key(ctrl.lq_deq_ptr);
                case(mode)
                    0:memblock_sync_pkg::vector_lane_merge_pressure[lane].valid=0;
                    1:data.vec_range_owner_by_lq[owner_key].dynamic_epoch++;
                    2:data.vec_range_owner_by_lq[owner_key].offset=1;
                    3:memblock_sync_pkg::vector_lane_merge_pressure[lane].head_uop_idx=1;
                    4:memblock_sync_pkg::vector_merge_validity[4].generation++;
                    5:memblock_sync_pkg::vector_diag_mshr_revoked[3]=1;
                    6:begin
                        rt.external_dependencies[key].first_wait_sample=15;
                        rt.external_dependencies[key].miss.sample_seq=15;
                    end
                    7:data.get_main_transaction(1).vec_table.static_cfg.v_mode=MEMBLOCK_VEC_MODE_STRIDED;
                    8:rt.uop[0].fire_count=0;
                    9:rt.external_dependencies[key].local_mshr_progress_consumed[lane]=1;
                endcase
                age=4999;errors.expected=1;caught_before=errors.caught;settle(1,lane);
                require(age==5000 && errors.expected==0 && errors.caught==caught_before+1,
                    $sformatf("ordered global invalid %s bypassed5000",rejects[mode]));
                `uvm_info("VEC_ORDERED_GLOBAL_PROGRESS_CASE",$sformatf("reject_lane%0d_%s PASS; software-only",lane,rejects[mode]),UVM_LOW)
            end
        end
    endtask
    // 抽象职责：真实软件observer/adapter建立有序物理头，逐拍走driver，验证WAIT只保持已有年龄。
    // 人工输入仅限软件自测；不改变真实DUT激励或正式执行事实。
    task test_global_ordered_head_wait();
        memblock_lq_map_key_t owner_key;
        longint unsigned macro_holds;
        process caller;
        string saved_rng;
        string reject_names[65]='{"missing_owner",
            "owner_store",
            "owner_young",
            "owner_epoch",
            "owner_uop",
            "owner_offset",
            "pressure_head_rob",
            "pressure_head_uop",
            "pressure_invalid",
            "pressure_sample",
            "pressure_version",
            "not_occupied",
            "held_epoch",
            "held_replay",
            "allocation_invalid",
            "allocation_epoch",
            "merge_invalid",
            "merge_generation",
            "mshr_generation",
            "a_invalid",
            "a_source",
            "a_generation",
            "response_driven",
            "response_unknown",
            "response_invalid",
            "response_token",
            "provider_unhealthy",
            "freeze_invalid",
            "capture_invalid",
            "flush",
            "redirect",
            "stop_prepare",
            "deleted_owner_window",
            "head_fault",
            "head_committed",
            "owner_before_prefix",
            "lq_pointer_changed",
            "head_reserved",
            "head_diagnostic_invalid",
            "response_reset",
            "response_owner_generation",
            "merge_allocation_sample",
            "mshr_allocation_sample",
            "held_wrong_lane",
            "allocation_pdest",
            "head_range_unconfirmed",
            "head_not_all_routed",
            "head_fof","head_store","data_count_zero","data_count_nine","uop_array",
            "budget_array","budget_valid_array","completed_array","key_count_array",
            "external_completed_array","diagnostic_array","allocation_array","vec_uop_array",
            "vec_table_null","incomplete_miss_set","head_fof_nonordered","last_miss_key_array","stop_requested"};
        for(int unsigned lane=0;lane<2;lane++) begin
            global_lq_owner_fixture(lane,0,0,1);
            macro_holds=watchdog.ordered_macro_wait_holds;
            require(!watchdog.ordered_oldest_external_wait_expected(),"ordered macro default borrowed physical head");
            require(watchdog.lane_global_merge_external_wait(lane,15),"ordered pressure QUEUED rejected");
            age=4999;caller=process::self();saved_rng=caller.get_randstate();
            for(int unsigned i=0;i<7000;i++) begin
                global_head_progress_publish(16+i);settle(1,lane);
                require(age==4999 && watchdog.ordered_macro_wait_holds==macro_holds &&
                    data.dispatch_progress.terminal_done_uid==0 && rt.written_back_count==0 &&
                    rt.completed_load_flow_count==0 && rt.released_count==0,
                    "ordered WAIT changed age/macro statistics/execution/resources");
            end
            require(caller.get_randstate()==saved_rng,"ordered WAIT changed RNG");
            `uvm_info("VEC_GLOBAL_ORDERED_CASE",$sformatf("case=queued_lane%0d PASS; software-only",lane),UVM_LOW)
            global_lq_owner_fixture(lane,0,0,1);
            memblock_sync_pkg::vector_external_a[3]='0;records[3].valid=0;
            age=3000;
            for(int unsigned i=0;i<100;i++) begin
                global_head_progress_publish(16+i);settle(1,lane);
                require(age==3001+i,"ordered pre-A borrowed WAIT");
            end
            memblock_sync_pkg::vector_external_a[3]='{valid:1,source:3,line_addr:48'h80001000,
                accept_sample:115,mshr_generation:3,mshr_allocation_sample:11,
                raw_version:memblock_sync_pkg::vector_flow_observation_version};
            records[3].valid=1;records[3].accept_sample=115;
            global_head_progress_publish(116);settle(1,lane);
            require(age==3100,"ordered QUEUED failed to retain accumulated pre-A age");
            `uvm_info("VEC_GLOBAL_ORDERED_CASE",$sformatf("case=pre_a_to_queued_lane%0d PASS; software-only",lane),UVM_LOW)
        end
        for(int unsigned mode=0;mode<65;mode++) begin
            global_lq_owner_fixture(mode%2,0,0,1);
            require(watchdog.lane_global_merge_external_wait(mode%2,15),"ordered negative needs valid baseline");
            owner_key=rob_order_util::lq_to_map_key(ctrl.lq_deq_ptr);
            case(mode)
                0:data.vec_range_owner_by_lq.delete(owner_key);
                1:data.vec_range_owner_by_lq[owner_key].uid=0;
                2:data.vec_range_owner_by_lq[owner_key].uid=2;
                3:data.vec_range_owner_by_lq[owner_key].dynamic_epoch++;
                4:data.vec_range_owner_by_lq[owner_key].vuopIdx++;
                5:data.vec_range_owner_by_lq[owner_key].offset++;
                6:memblock_sync_pkg::vector_lane_merge_pressure[mode%2].head_rob_value++;
                7:memblock_sync_pkg::vector_lane_merge_pressure[mode%2].head_uop_idx++;
                8:memblock_sync_pkg::vector_lane_merge_pressure[mode%2].valid=0;
                9:memblock_sync_pkg::vector_lane_merge_pressure[mode%2].sample_seq--;
                10:memblock_sync_pkg::vector_lane_merge_pressure[mode%2].raw_version++;
                11:watchdog.occupied[mode%2]=0;
                12:watchdog.item_by_lane[mode%2].dynamic_epoch++;
                13:watchdog.item_by_lane[mode%2].replay_seq++;
                14:rt.load_flow_allocation[0].valid=0;
                15:rt.load_flow_allocation[0].dynamic_epoch++;
                16:memblock_sync_pkg::vector_merge_validity[4].valid=0;
                17:memblock_sync_pkg::vector_merge_validity[4].generation++;
                18:memblock_sync_pkg::vector_mshr_validity[3].generation++;
                19:memblock_sync_pkg::vector_external_a[3].valid=0;
                20:memblock_sync_pkg::vector_external_a[3].source=4;
                21:memblock_sync_pkg::vector_external_a[3].mshr_generation++;
                22:records[3].phase=MEMBLOCK_EXTERNAL_DRIVEN;
                23:records[3].phase=MEMBLOCK_EXTERNAL_UNKNOWN;
                24:records[3].valid=0;
                25:records[3].token++;
                26:provider.invalidate(this);
                27:memblock_sync_pkg::vector_diag_freeze_valid=0;
                28:memblock_sync_pkg::vector_external_capture_valid=0;
                29:data.flush_in_progress=1;
                30:data.active_redirect.valid=1;
                31:data.global_stop_prepare_requested=1;
                32:data.redirect_deleted_owner_window_active=1;
                33:rt.fault_count=1;
                34:data.get_status(1).rob_commit=1;
                35:data.dispatch_progress.terminal_done_uid=2;
                36:ctrl.lq_deq_ptr.value++;
                37:rt.uop[0].send_reserved=1;
                38:rt.external_diagnostic_invalid[0]=1;
                39:records[3].reset_epoch++;
                40:records[3].owner_generation++;
                41:memblock_sync_pkg::vector_merge_validity[4].allocation_sample++;
                42:memblock_sync_pkg::vector_mshr_validity[3].allocation_sample++;
                43:data.vec_runtime_table[2].uop[0].send_lane=1-mode%2;
                44:rt.load_flow_allocation[0].allocation.pdest++;
                45:rt.uop[0].range_confirmed=0;
                46:rt.routed_count--;
                47:rt.is_fof=1;
                48:rt.is_store=1;
                49:rt.data_uop_num=0;
                50:rt.data_uop_num=9;
                51:rt.uop.delete();
                52:rt.load_flow_budget.delete();
                53:rt.load_flow_budget_valid.delete();
                54:rt.load_flow_completed.delete();
                55:rt.external_key_count.delete();
                56:rt.external_completed_count.delete();
                57:rt.external_diagnostic_invalid.delete();
                58:rt.load_flow_allocation.delete();
                59:data.get_main_transaction(1).vec_table.uop.delete();
                60:data.get_main_transaction(1).vec_table=null;
                61:rt.external_key_count[0]=1;
                62:begin rt.is_ordered=0;rt.is_fof=1;end
                63:rt.last_handled_miss_key.delete();
                64:data.global_stop_requested=1;
            endcase
            if(mode!=26) response_snapshot();
            require(!watchdog.lane_global_merge_external_wait(mode%2,15),
                $sformatf("ordered invalid %s retained WAIT",reject_names[mode]));
            // 损坏数组仅测试证明入口；其它负例继续走原driver的5000边界。
            if(mode<49 || (mode>60 && mode!=63))
                global_sibling_fault_boundary(mode%2,$sformatf("ordered invalid %s bypassed5000",reject_names[mode]));
            `uvm_info("VEC_GLOBAL_ORDERED_CASE",$sformatf("case=reject_%s PASS; software-only",reject_names[mode]),UVM_LOW)
        end
        macro_fixture(0,1);macro_holds=watchdog.ordered_macro_wait_holds;
        require(watchdog.ordered_oldest_external_wait_expected() &&
            watchdog.ordered_macro_wait_holds==macro_holds+1,"default ordered macro statistics changed");
        macro_holds=watchdog.ordered_macro_wait_holds;
        require(watchdog.ordered_oldest_external_wait_expected(1) &&
            watchdog.ordered_macro_wait_holds==macro_holds,"physical ordered proof polluted macro statistics");
        `uvm_info("VEC_GLOBAL_ORDERED_CASE","case=macro_default_statistics PASS; software-only",UVM_LOW)
    endtask
    // 抽象职责：只向软件adapter提供先前独立请求中的一笔head FLOW，验证一次性进展结算。
    function void global_lq_owner_flow(input longint unsigned at_sample);
        memblock_sync_pkg::dispatch_raw_vec_flow_t raw;
        raw=rt.load_flow_allocation[0].allocation;raw.allocation=0;raw.sample_seq=at_sample;
        raw.vaddr=64'h80001000;raw.elem_idx=0;raw.elem_inside=0;raw.mask=15;
        send_raw(raw);
    endfunction
    function void global_lq_owner_case(input string case_name);
        `uvm_info("VEC_GLOBAL_LQ_OWNER_CASE",$sformatf("case=%s PASS; software-only",case_name),UVM_LOW)
    endfunction
    // 抽象职责：两域分离、真实driver计龄、非prefix成员证明和严格撤资格，不代替原DUT验收。
    task test_global_lq_owner_wait();
        process caller;
        string saved_rng;
        memblock_uid_t selected;
        memblock_lq_map_key_t owner_key;
        memblock_vec_issue_item_t other_item;
        string reject_names[47]='{"missing_owner",
            "owner_store",
            "owner_young",
            "owner_epoch",
            "owner_uop",
            "owner_offset",
            "pressure_head_rob",
            "pressure_head_uop",
            "pressure_invalid",
            "pressure_sample",
            "pressure_version",
            "not_occupied",
            "held_epoch",
            "held_replay",
            "allocation_invalid",
            "allocation_epoch",
            "merge_invalid",
            "merge_generation",
            "mshr_generation",
            "a_invalid",
            "a_source",
            "a_generation",
            "response_driven",
            "response_unknown",
            "response_invalid",
            "response_token",
            "provider_unhealthy",
            "freeze_invalid",
            "capture_invalid",
            "flush",
            "redirect",
            "stop_prepare",
            "deleted_owner_window",
            "head_fault",
            "head_committed",
            "owner_before_prefix",
            "lq_pointer_changed",
            "head_reserved",
            "head_diagnostic_invalid",
            "response_reset",
            "response_owner_generation",
            "merge_revoked",
            "mshr_revoked",
            "held_wrong_lane",
            "allocation_pdest",
            "head_range_unconfirmed",
            "head_not_all_routed"};
        for(int unsigned lane=0;lane<2;lane++) begin
            for(int unsigned wrapped=0;wrapped<2;wrapped++) begin
                global_lq_owner_fixture(lane,wrapped);
                require(!watchdog.normal_lq_head_external_wait_expected() &&
                    !watchdog.normal_head_member_external_wait_expected() &&
                    !watchdog.normal_head_mab_external_wait_expected() &&
                    !watchdog.normal_head_serial_mab_external_wait_expected(),"macro defaults borrowed younger LQ head");
                require(watchdog.normal_lq_head_external_wait_expected(1) &&
                    watchdog.normal_head_member_external_wait_expected(1),"physical ordinary head rejected");
                age=4999;caller=process::self();saved_rng=caller.get_randstate();
                for(int unsigned i=0;i<7000;i++) begin
                    global_head_progress_publish(16+i);settle(1,lane);
                    require(age==4999 && data.dispatch_progress.terminal_done_uid==0 &&
                        data.vec_runtime_table[0].released_count==1 &&
                        data.vec_runtime_table[0].written_back_count==data.vec_runtime_table[0].data_uop_num &&
                        rt.completed_load_flow_count==0 && rt.written_back_count==0 && rt.released_count==0,
                        "physical WAIT changed age/results/resources/prefix");
                end
                require(caller.get_randstate()==saved_rng,"physical WAIT changed caller RNG");
                global_lq_owner_case($sformatf("wait_lane%0d_wrap%0d",lane,wrapped));
            end
            global_lq_owner_fixture(lane,0,1);
            require(rt.external_key_count[1]==2 && rt.load_flow_budget[1]==2 &&
                rt.load_flow_allocation[1].valid && rt.uop[1].fire_count==1 &&
                !memblock_sync_pkg::vector_external_a[5].valid && !records[5].valid,
                "nonprefix member suffix must be fully allocated but pre-A");
            require(!watchdog.normal_lq_head_external_wait_expected(1) &&
                watchdog.normal_head_member_external_wait_expected(1),"nonprefix head-member branch not reached");
            age=4999;settle(1,lane);require(age==4999,"nonprefix member WAIT did not hold age");
            global_lq_owner_case($sformatf("member_lane%0d",lane));
            global_lq_owner_fixture(lane);
            memblock_sync_pkg::vector_external_a[3]='0;records[3].valid=0;records[3].phase=MEMBLOCK_EXTERNAL_UNKNOWN;
            age=3000;
            for(int unsigned i=0;i<100;i++) begin
                global_head_progress_publish(16+i);settle(1,lane);
                require(age==3001+i,"pre-A phase borrowed queued permission");
            end
            memblock_sync_pkg::vector_external_a[3]='{valid:1,source:3,line_addr:48'h80001000,
                accept_sample:115,mshr_generation:3,mshr_allocation_sample:11,
                raw_version:memblock_sync_pkg::vector_flow_observation_version};
            records[3].valid=1;records[3].phase=MEMBLOCK_EXTERNAL_QUEUED;records[3].accept_sample=115;
            global_head_progress_publish(116);settle(1,lane);require(age==3100,"new QUEUED reset/failed to hold age");
            global_lq_owner_case($sformatf("pre_a_to_queued_lane%0d",lane));
            global_lq_owner_fixture(lane);age=200;
            global_head_progress_publish(15);settle(1,lane);require(age==200,"baseline alone renewed age");
            global_lq_owner_flow(16);global_head_progress_publish(16);settle(1,lane);
            require(age==0 && rt.load_flow_completed[0]==1,"actual nonprefix head FLOW did not clear lane age");
            age=4999;settle(1,lane);require(age==4999,"same FLOW renewed twice");
            require(!watchdog.observe_oldest_macro_progress() && data.dispatch_progress.terminal_done_uid==0,
                "younger physical head FLOW renewed older store macro");
            global_lq_owner_case($sformatf("flow_once_lane%0d",lane));
        end
        for(int unsigned mode=0;mode<47;mode++) begin
            global_lq_owner_fixture(mode%2,mode%2);
            require(watchdog.lane_global_merge_external_wait(mode%2,15),"negative requires exact physical WAIT baseline");
            owner_key=rob_order_util::lq_to_map_key(ctrl.lq_deq_ptr);
            case(mode)
                0:data.vec_range_owner_by_lq.delete(owner_key);
                1:data.vec_range_owner_by_lq[owner_key].uid=0;
                2:data.vec_range_owner_by_lq[owner_key].uid=2;
                3:data.vec_range_owner_by_lq[owner_key].dynamic_epoch++;
                4:data.vec_range_owner_by_lq[owner_key].vuopIdx++;
                5:data.vec_range_owner_by_lq[owner_key].offset++;
                6:memblock_sync_pkg::vector_lane_merge_pressure[mode%2].head_rob_value++;
                7:memblock_sync_pkg::vector_lane_merge_pressure[mode%2].head_uop_idx++;
                8:memblock_sync_pkg::vector_lane_merge_pressure[mode%2].valid=0;
                9:memblock_sync_pkg::vector_lane_merge_pressure[mode%2].sample_seq--;
                10:memblock_sync_pkg::vector_lane_merge_pressure[mode%2].raw_version++;
                11:watchdog.occupied[mode%2]=0;
                12:watchdog.item_by_lane[mode%2].dynamic_epoch++;
                13:watchdog.item_by_lane[mode%2].replay_seq++;
                14:rt.load_flow_allocation[0].valid=0;
                15:rt.load_flow_allocation[0].dynamic_epoch++;
                16:memblock_sync_pkg::vector_merge_validity[4].valid=0;
                17:memblock_sync_pkg::vector_merge_validity[4].generation++;
                18:memblock_sync_pkg::vector_mshr_validity[3].generation++;
                19:memblock_sync_pkg::vector_external_a[3].valid=0;
                20:memblock_sync_pkg::vector_external_a[3].source=4;
                21:memblock_sync_pkg::vector_external_a[3].mshr_generation++;
                22:records[3].phase=MEMBLOCK_EXTERNAL_DRIVEN;
                23:records[3].phase=MEMBLOCK_EXTERNAL_UNKNOWN;
                24:records[3].valid=0;
                25:records[3].token++;
                26:provider.invalidate(this);
                27:memblock_sync_pkg::vector_diag_freeze_valid=0;
                28:memblock_sync_pkg::vector_external_capture_valid=0;
                29:data.flush_in_progress=1;
                30:data.active_redirect.valid=1;
                31:data.global_stop_prepare_requested=1;
                32:data.redirect_deleted_owner_window_active=1;
                33:rt.fault_count=1;
                34:data.get_status(1).rob_commit=1;
                35:data.dispatch_progress.terminal_done_uid=2;
                36:ctrl.lq_deq_ptr.value++;
                37:rt.uop[0].send_reserved=1;
                38:rt.external_diagnostic_invalid[0]=1;
                39:records[3].reset_epoch++;
                40:records[3].owner_generation++;
                41:memblock_sync_pkg::vector_diag_merge_revoked[4]=1;
                42:memblock_sync_pkg::vector_diag_mshr_revoked[3]=1;
                43:data.vec_runtime_table[2].uop[0].send_lane=1-mode%2;
                44:rt.load_flow_allocation[0].allocation.pdest++;
                45:rt.uop[0].range_confirmed=0;
                46:rt.routed_count--;
            endcase
            if(mode!=26) response_snapshot();
            global_sibling_fault_boundary(mode%2,$sformatf("physical rejection %s bypassed5000",reject_names[mode]));
            global_lq_owner_case({"reject_",reject_names[mode]});
        end
        global_lq_owner_fixture();
        require(!watchdog.dispatch_lane_blocker_progress(0,1,15) && watchdog.lane_global_progress_baseline[0].valid,
            "offset restore needs a valid initial baseline");
        owner_key=rob_order_util::lq_to_map_key(ctrl.lq_deq_ptr);
        data.vec_range_owner_by_lq[owner_key].offset=1;
        global_lq_owner_flow(16);global_head_progress_publish(16);
        global_sibling_fault_boundary(0,"offset-only corruption bypassed5000");
        require(!watchdog.lane_global_progress_baseline[0].valid,"offset mismatch retained FLOW baseline");
        data.vec_range_owner_by_lq[owner_key].offset=0;global_head_progress_publish(17);age=4999;settle();
        require(age==4999,"restored owner claimed old FLOW");
        global_head_progress_publish(18);settle();require(age==4999,"restored old FLOW claimed on next sample");
        global_lq_owner_case("offset_restore_no_old_flow");
        global_lq_owner_fixture();other_item=watchdog.item_by_lane[0];other_item.vuopIdx=1;
        require(data.reserve_vector_issue(other_item,1,ctrl.lq_deq_ptr,1),"second physical lane reservation");
        watchdog.item_by_lane[1]=other_item;watchdog.occupied[1]=1;
        pressure_sample.held_uop_idx=1;mon.decode_lane_merge_pressure(pressure_sample,0,pressure_capture[1]);
        global_head_progress_publish(15);memblock_sync_pkg::vector_lane_merge_pressure[0].valid=0;
        global_sibling_fault_boundary(0,"other valid lane hid rejected lane5000");
        age=4999;settle(1,1);require(age==4999,"invalid peer destroyed exact lane WAIT");
        global_lq_owner_case("two_lane_independence");
        normal_mixed_mab_fixture();require(watchdog.normal_head_mab_external_wait_expected(1),
            "existing mixed MAB physical target mode changed proof");global_lq_owner_case("mab_physical_mode");
        normal_serial_mab_fixture();require(watchdog.normal_head_serial_mab_external_wait_expected(1),
            "existing serial MAB physical target mode changed proof");global_lq_owner_case("serial_mab_physical_mode");
        global_lq_owner_fixture();watchdog.scheduler=null;
        require(watchdog.normal_wait_target_uid(0,selected) && selected==0 &&
            !watchdog.normal_wait_target_uid(1,selected),"default selector acquired physical prerequisites");
        global_lq_owner_case("selector_default_no_lq");
        `uvm_info("VEC_GLOBAL_LQ_OWNER_SOFT_PASS","physical LQ/prefix separation, driver boundary, FLOW, owner/response and RNG scenarios PASS; software-only",UVM_LOW)
    endtask
    // 抽象职责：构造标量 LQ head 被全局 Merge threshold 引用、向量 held 被挡住的软件夹具。
    // kind 0 为 Replay，kind 1 为 MAB lifecycle，kind 2 为 MAB transient；只走正式身份与发布入口。
    function void scalar_head_merge_fixture(input int unsigned lane,input int unsigned kind=0,
        input longint unsigned at_sample=15);
        main_control_transaction scalar_tr,vec_tr;
        memblock_vec_issue_item_t item;
        status_transaction status;
        memblock_sync_pkg::vector_scalar_replay_observation_t replay;
        memblock_sync_pkg::vector_scalar_mab_lifecycle_t lifecycle;
        memblock_sync_pkg::vector_scalar_mab_observation_t raw;
        memblock_sync_pkg::vector_scalar_cache_owner_t owner;
        memblock_sync_pkg::vector_external_a_t accepted_a;
        memblock_vector_external_response_t response;
        reset_fixture();
        memblock_sync_pkg::dut_sample_seq=at_sample;
        memblock_sync_pkg::vector_diag_merge_revoked='0;
        memblock_sync_pkg::vector_diag_mshr_revoked='0;
        foreach(memblock_sync_pkg::vector_lane_merge_pressure[i]) memblock_sync_pkg::vector_lane_merge_pressure[i]='0;
        foreach(memblock_sync_pkg::vector_lane_blocker[i]) memblock_sync_pkg::vector_lane_blocker[i]='0;
        foreach(memblock_sync_pkg::vector_scalar_replay[i]) memblock_sync_pkg::vector_scalar_replay[i]='0;
        memblock_sync_pkg::vector_scalar_replay_sample=0;
        memblock_sync_pkg::vector_scalar_lq_head_valid=0;
        memblock_sync_pkg::vector_scalar_mab='0;
        memblock_sync_pkg::vector_scalar_mab_tracking=0;
        memblock_sync_pkg::vector_scalar_mab_lifecycle='0;
        data.scalar_replay_binding[0]='0;data.scalar_mab_binding='0;
        foreach(records[i]) records[i]='0;
        foreach(mon.slot_valid[i]) mon.slot_valid[i]=0;
        foreach(mon.mshr_owner[i]) begin mon.mshr_owner[i]='0;mon.mshr_generation[i]=0;end
        mon.new_mshr_mask='0;mon.captured_ordered_wait='0;
        foreach(mon.captured_ordered_internal_wait[i]) mon.captured_ordered_internal_wait[i]='0;
        mon.normal_merge_publish_clear='0;mon.normal_mshr_publish_clear='0;
        mon.normal_merge_allocation_unknown=0;mon.request_group_revoked='0;
        // 标量 UID0 占据 LQ 0/0 与 ROB 0/0，向量 UID1 从 LQ 0/1 开始。
        scalar_tr=main_control_transaction::type_id::create("scalar_head_merge_scalar");
        scalar_tr.op_class=MEMBLOCK_OP_CLASS_INT_LOAD;
        apply_op_class_template(scalar_tr,MEMBLOCK_LSUOP_LD);
        scalar_tr.robIdx_flag=0;scalar_tr.robIdx_value=0;
        scalar_tr.lqIdx_flag=0;scalar_tr.lqIdx_value=0;
        scalar_tr.imm=0;scalar_tr.src_0=64'h80001000;scalar_tr.vaddr=64'h80001000;
        data.set_main_transaction(0,scalar_tr);void'(data.init_status_for_uid(0));
        complete_fixture_main_table();
        data.activate_uid(0,1,0);
        status=data.get_status(0);
        data.set_status_field(0,MEMBLOCK_STATUS_ENQ,1);
        status.load_dispatched=1;status.load_issue_epoch=99;
        status.load_instance_flush_epoch_valid=1;
        status.load_instance_flush_epoch=memblock_sync_pkg::dispatch_flush_epoch;
        status.active_instance_flush_epoch_valid=1;
        status.active_instance_flush_epoch=memblock_sync_pkg::dispatch_flush_epoch;
        ctrl.lq_deq_ptr='{flag:0,value:0};ctrl.lq_enq_ptr='{flag:0,value:1};
        vec_tr=install(1,MEMBLOCK_VEC_FORM_NORMAL,0,0,4);
        route_members(1);data.main_table_ready=0;rt=data.vec_runtime_table[1];
        item=data.vector_unordered_issue_q[$];
        require(item.uid==1 && data.reserve_vector_issue(item,lane,ctrl.lq_deq_ptr,1),
            "scalar head held vector reserve failed");
        watchdog=memblock_vector_dispatch_xaction::type_id::create("scalar_head_merge_watchdog");
        watchdog.scheduler=scheduler;watchdog.warn_cycles=6000;
        watchdog.memblock_dispatch_ready_timeout=5000;
        watchdog.item_by_lane[lane]=item;watchdog.occupied[lane]=1;held=watchdog;
        progress_errors.count=0;errors.expected=0;
        provider=new();data.vector_external_provider=provider;
        // 真实 global pressure decoder：split/pipeline 为空，threshold 指向标量 head。
        pressure_sample='0;
        pressure_sample.buffer_allocated=0;pressure_sample.pipe_ready=1;pressure_sample.pipe_valid=0;
        pressure_sample.threshold_valid=1;pressure_sample.head_rob_flag=0;pressure_sample.head_rob_value=0;
        pressure_sample.head_uop_idx=0;pressure_sample.held_valid=1;pressure_sample.held_ready=0;
        pressure_sample.held_rob_flag=rt.rob_key.flag;pressure_sample.held_rob_value=rt.rob_key.value;
        pressure_sample.held_uop_idx=item.vuopIdx;pressure_sample.held_fuop=vec_tr.fuOpType;
        pressure_capture[0]='0;pressure_capture[1]='0;
        mon.observed_version=memblock_sync_pkg::vector_flow_observation_version;
        mon.decode_lane_merge_pressure(pressure_sample,0,pressure_capture[lane]);
        require(pressure_capture[lane].valid,"scalar head real pressure decode failed");
        captured[0]='0;captured[1]='0;
        mon.mshr_owner[3]='{valid:1,line_addr:48'h80001000,generation:3,allocation_sample:at_sample-3};
        mon.mshr_generation[3]=3;
        publish_group(at_sample);
        accepted_a='{valid:1,source:3,line_addr:48'h80001000,accept_sample:at_sample-2,
            mshr_generation:3,mshr_allocation_sample:at_sample-3,
            raw_version:memblock_sync_pkg::vector_flow_observation_version};
        memblock_sync_pkg::vector_external_a[3]=accepted_a;
        response='0;response.valid=1;response.phase=MEMBLOCK_EXTERNAL_QUEUED;response.source=3;
        response.line_addr=48'h80001000;response.accept_sample=at_sample-2;response.token=1126;
        response.source_generation=2;
        response.reset_epoch=mem_access_base_sequence::l2_response_reset_epoch;
        response.owner_generation=mem_access_base_sequence::dcache_owner_generation;
        records[3]=response;
        memblock_sync_pkg::vector_scalar_lq_head_valid=1;
        memblock_sync_pkg::vector_scalar_lq_head_flag=0;
        memblock_sync_pkg::vector_scalar_lq_head_value=0;
        memblock_sync_pkg::vector_scalar_mab.sample_seq=at_sample;
        memblock_sync_pkg::vector_scalar_mab.raw_version=memblock_sync_pkg::vector_flow_observation_version;
        memblock_sync_pkg::vector_scalar_mab.reset_epoch=memblock_sync_pkg::get_l2tlb_current_reset_epoch();
        data.split_observed_sample_seq=at_sample;
        data.split_observed_reset_epoch=memblock_sync_pkg::get_l2tlb_current_reset_epoch();
        owner='0;owner.valid=1;owner.uid=0;owner.dynamic_epoch=status.dynamic_epoch;
        owner.issue_epoch=status.load_issue_epoch;
        owner.instance_flush_epoch=status.load_instance_flush_epoch;
        owner.activation_flush_epoch=status.active_instance_flush_epoch;
        if(kind==0) begin
            memblock_sync_pkg::vector_scalar_mab_tracking=1;
            memblock_sync_pkg::vector_scalar_mab_lifecycle.tracked=1;
            memblock_sync_pkg::vector_scalar_mab_lifecycle.poisoned=1;
            replay='0;replay.valid=1;replay.replay_matched=1;replay.rob_flag=0;replay.rob_value=0;
            replay.lq_flag=0;replay.lq_value=0;replay.replay_slot=37;replay.mshr_id=3;
            replay.paddr=48'h80001000;replay.owner=owner;
            replay.sample_flush_epoch=memblock_sync_pkg::dispatch_flush_epoch;
            replay.incarnation=1;replay.miss_sample=at_sample-2;replay.mshr_generation=3;
            replay.mshr_allocation_sample=at_sample-3;replay.sample_seq=at_sample;
            replay.raw_version=memblock_sync_pkg::vector_flow_observation_version;
            replay.reset_epoch=memblock_sync_pkg::get_l2tlb_current_reset_epoch();
            memblock_sync_pkg::vector_scalar_replay[0]=replay;
            memblock_sync_pkg::vector_scalar_replay_sample=at_sample;
        end else if(kind==1) begin
            memblock_sync_pkg::vector_scalar_mab_tracking=1;
            lifecycle='0;lifecycle.tracked=1;lifecycle.has_miss=1;
            lifecycle.cur_ptr=0;lifecycle.request_seen=1;
            lifecycle.rob_flag=0;lifecycle.rob_value=0;
            lifecycle.original_address=50'h80001000;lifecycle.original_vaddr=64'h80001000;
            lifecycle.request_vaddr=50'h80001000;lifecycle.request_fullva=64'h80001000;
            lifecycle.request_mask=16'hc000;
            lifecycle.owner=owner;lifecycle.sample_flush_epoch=memblock_sync_pkg::dispatch_flush_epoch;
            lifecycle.incarnation=1;
            lifecycle.raw_version=memblock_sync_pkg::vector_flow_observation_version;
            lifecycle.reset_epoch=memblock_sync_pkg::get_l2tlb_current_reset_epoch();
            lifecycle.sample_seq=at_sample;lifecycle.admission_sample=at_sample-4;
            lifecycle.request_sample=at_sample-3;lifecycle.first_miss_sample=at_sample-1;
            lifecycle.mshr_id=3;lifecycle.paddr=48'h80001000;lifecycle.mshr_generation=3;
            lifecycle.mshr_allocation_sample=at_sample-3;
            memblock_sync_pkg::vector_scalar_mab_lifecycle=lifecycle;
        end else begin
            raw='0;raw.valid=1;raw.has_miss=1;raw.rob_flag=0;raw.rob_value=0;
            raw.state=3;raw.original_vaddr=64'h80001000;raw.miss_vaddr=64'h80001000;
            raw.paddr=48'h80001000;raw.mshr_id=3;raw.mshr_generation=3;
            raw.mshr_allocation_sample=at_sample-3;raw.sample_seq=at_sample;
            raw.raw_version=memblock_sync_pkg::vector_flow_observation_version;
            raw.reset_epoch=memblock_sync_pkg::get_l2tlb_current_reset_epoch();
            memblock_sync_pkg::vector_scalar_mab=raw;
            status.first_split_access='{default:'0};
            status.first_split_access.valid=1;status.first_split_access.uid=0;
            status.first_split_access.dynamic_epoch=status.dynamic_epoch;
            status.first_split_access.rob_key='{flag:0,value:0};
            status.first_split_access.reset_epoch=raw.reset_epoch;
            status.first_split_access.original_vaddr=raw.original_vaddr;
            status.first_split_access.request_vaddr=raw.miss_vaddr;
            status.first_split_access.response_vaddr=raw.miss_vaddr;
            status.first_split_access.request_sample_seq=at_sample-4;
            status.first_split_access.data_sample_seq=at_sample-1;
            status.first_split_access.response_sample_seq=at_sample;
            status.first_split_access.response_need_replay=1;
            status.first_split_access.data_cache_eligible=0;
        end
        response_snapshot();
        if(kind==0) require(data.scalar_replay_binding[0].valid && !data.scalar_replay_binding[0].poisoned,
            "scalar Replay fixture did not seal first response");
        if(kind==1) require(data.scalar_mab_binding.valid && !data.scalar_mab_binding.poisoned,
            "scalar MAB lifecycle fixture did not seal first response");
        mon.publish_lane_merge_pressure(pressure_capture,at_sample);
        memblock_sync_pkg::record_normal_wait_freeze();
        require(watchdog.lane_global_merge_external_wait(lane,at_sample),
            "scalar head merge fixture baseline rejected");
    endfunction
    // 抽象职责：在标量 LQ head 与全局 Merge pressure 夹具上，通过正式 observer/provider 发布入口
    // 构造目标 MSHR 仍处于 acquire-pending 或外部 A FIFO 头部的 pre-A 容量等待状态。
    function void scalar_head_merge_pre_a_fixture(input int unsigned lane,
        input bit target_at_head=1,input longint unsigned at_sample=15);
        memblock_sync_pkg::vector_pre_a_hardware_t hw;
        memblock_vector_a_admission_t previous,current;
        memblock_vector_pre_a_root_t root;
        memblock_vector_service_window_t window;
        memblock_lq_key_t head_lq;
        scalar_head_merge_fixture(lane,0,at_sample);
        head_lq=ctrl.lq_deq_ptr;
        memblock_sync_pkg::vector_external_a[3]='0;
        records[3]='0;
        data.scalar_replay_binding[0]='0;
        response_snapshot();
        hw='0;hw.valid=1;hw.sample_seq=at_sample;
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
        previous.sample_seq=at_sample-1;previous.raw_version=hw.raw_version;
        previous.reset_epoch=mem_access_base_sequence::l2_response_reset_epoch;
        previous.owner_generation=mem_access_base_sequence::dcache_owner_generation;
        previous.drive_cycle=100;previous.opcode=4'd6;
        previous.source=hw.external_source;previous.address=hw.external_address;
        previous.alias_bits=hw.external_alias;previous.param=hw.external_param;
        previous.size=hw.external_size;
        previous.pool_count=MEMBLOCK_DUT_DCACHE_A_MAX_OUTSTANDING;
        previous.pool_limit=MEMBLOCK_DUT_DCACHE_A_MAX_OUTSTANDING;
        current=previous;current.sample_seq=at_sample;current.drive_cycle=101;
        root='0;root.complete=1;root.valid=1;root.sample_seq=at_sample;
        root.raw_version=hw.raw_version;root.reset_epoch=previous.reset_epoch;
        root.owner_generation=previous.owner_generation;
        root.previous=previous;root.current=current;
        root.eligible_now_count=1;root.service_cycle=101;root.due_cycle=121;
        window='0;window.valid=1;window.sample_seq=at_sample;
        window.raw_version=root.raw_version;window.reset_epoch=root.reset_epoch;
        window.owner_generation=root.owner_generation;
        window.service_cycle=101;window.due_cycle=121;
        provider.publish_service_window(this,window);
        provider.publish_pre_a_root(this,root);
        memblock_sync_pkg::record_normal_wait_freeze();
        require(data.scalar_replay_binding[0].incarnation==memblock_sync_pkg::vector_scalar_replay[0].incarnation &&
            data.scalar_replay_binding[0].raw_version==memblock_sync_pkg::vector_scalar_replay[0].raw_version &&
            data.scalar_replay_binding[0].owner==memblock_sync_pkg::vector_scalar_replay[0].owner &&
            !data.scalar_replay_binding[0].valid && !data.scalar_replay_binding[0].poisoned,
            "scalar Replay pre-A fixture binding not clean");
        require(data.scalar_lq_head_external_wait_expected(0,head_lq,0,0,at_sample),
            "scalar Replay pre-A fixture baseline rejected");
    endfunction
    // 抽象职责：确认拒绝场景仍按原 5000 拍边界递增 lane age 并触发原 fatal。
    task scalar_head_merge_reject_boundary(input int unsigned lane,input longint unsigned at_sample,
        input string message);
        int unsigned caught_before;
        caught_before=errors.caught;age=4999;errors.expected=1;
        drv.settle_dispatch_lane_wait(watchdog,lane,1,at_sample,age,0);
        require(age==5000 && errors.expected==0 && errors.caught==caught_before+1,
            $sformatf("%s did not retain original 5000 boundary age=%0d expected=%0d caught=%0d",
                message,age,errors.expected,errors.caught));
    endtask
    task test_scalar_head_capacity_wait();
        memblock_sync_pkg::vector_capacity_pipe_sample_t pipes[3];
        memblock_sync_pkg::vector_scalar_capacity_s2_t details[3];
        vector_merge_observer_pkg::vector_merge_observer_monitor::scalar_replay_sample_t replays[72];
        memblock_sync_pkg::vector_scalar_capacity_reject_t reject;
        memblock_vector_service_window_t window;
        for(int unsigned lane=0;lane<2;lane++) begin
            for(int unsigned mode=0;mode<=17;mode++) begin
                scalar_head_merge_fixture(lane,0,15);
                memblock_sync_pkg::vector_scalar_replay[0]='0;
                foreach(pipes[i]) begin pipes[i]='0;details[i]='0;end
                foreach(replays[i]) replays[i]='0;
                foreach(mon.mshr_owner[i]) begin
                    if(i==3) continue;
                    mon.mshr_owner[i]='{valid:1,generation:1,allocation_sample:12,
                        line_addr:48'h90010000+48'(i)*64};
                end
                pipes[1].valid=1;pipes[1].fire=1;pipes[1].cache_valid=1;
                pipes[1].real_miss=1;pipes[1].no_mshr=1;pipes[1].paddr=48'h80020000;
                details[1].is_replay=1;details[1].slot=37;details[1].trigger_action=4'hf;
                replays[37].allocated=1;replays[37].scheduled=1;replays[37].causes=11'h008;
                case(mode)
                    1:pipes[1].ready=1;
                    2:details[1].slot=38;
                    3:replays[38]=replays[37];
                    4:begin replays[38]=replays[37];replays[38].isvec=1'bx;end
                    5:begin pipes[2]=pipes[1];details[2]=details[1];end
                    6:details[1].uncached=1;
                    7:replays[37].causes=11'h010;
                    8:details[1].lq_flag=1;
                    9:pipes[1].no_mshr=1'bx;
                    10:mon.mshr_owner[4].line_addr=pipes[1].paddr;
                    default: ;
                endcase
                mon.observe_capacity_resources(mode==11 ? 16'hfffe : 16'hffff,16'b0);
                reject=mon.decode_scalar_capacity_reject(pipes,details,replays,0,0,mode!=12);
                require(reject.valid==(mode==0 || mode==10 || mode>=13),
                    $sformatf("scalar capacity source decoder mode=%0d",mode));
                publish_group(15);
                mon.publish_capacity_observation(15);
                mon.publish_scalar_capacity_reject(reject,15);
                memblock_sync_pkg::record_normal_wait_freeze();
                window='{valid:1,sample_seq:15,raw_version:memblock_sync_pkg::vector_flow_observation_version,
                    reset_epoch:mem_access_base_sequence::l2_response_reset_epoch,
                    owner_generation:mem_access_base_sequence::dcache_owner_generation,
                    service_cycle:101,due_cycle:121};
                if(mode==13) window.due_cycle=window.service_cycle;
                provider.publish_service_window(this,window);
                if(mode==14) memblock_sync_pkg::vector_scalar_capacity_reject.sample_seq--;
                if(mode==15) begin
                    status_transaction owner_status;
                    owner_status=data.get_status(0);owner_status.load_issue_epoch++;
                end
                if(mode==16) begin
                    void'(mon.begin_flow_observation(1));
                    memblock_sync_pkg::record_normal_wait_freeze();
                end
                if(mode==17) memblock_sync_pkg::vector_scalar_capacity_reject.flush_epoch++;
                if(mode==0) begin
                    age=4999;
                    require(watchdog.dispatch_lane_blocker_external_wait(lane,15),"scalar capacity wait rejected");
                    settle(1,lane);
                    require(age==4999 && !data.get_status(0).writeback && rt.written_back_count==0 &&
                        rt.released_count==0,"scalar capacity wait altered age or completion");
                end else
                    scalar_head_merge_reject_boundary(lane,15,$sformatf("scalar capacity negative %0d",mode));
            end
        end
        `uvm_info("VEC_SCALAR_HEAD_CAPACITY_CASE","both lanes: real decoder, one-sample hold and 17 timeout boundary cases PASS",UVM_NONE)
    endtask
    // 抽象职责：验证标量 LQ head 经只读 Replay/MAB 证明保持 lane age，并覆盖 capture/provider、
    // split 水位、LQ/ROB/UID、stop/cursor、MAB/Replay 冲突及原消费去重边界。
    task test_scalar_lq_head_merge_wait();
        int unsigned lane,mode;
        longint unsigned at_sample;
        status_transaction status;
        memblock_lq_key_t head_lq;
        memblock_lq_map_key_t head_key;
        at_sample=15;head_lq='{flag:0,value:0};head_key=rob_order_util::lq_to_map_key(head_lq);
        for(lane=0;lane<2;lane++) begin
            // Replay 正例（tracking=1 且无关 lifecycle poisoned，复现原失败形态）。
            scalar_head_merge_fixture(lane,0,at_sample);
            age=4999;data.scalar_mab_consumed_count=0;
            require(watchdog.dispatch_lane_blocker_external_wait(lane,at_sample),
                "Replay scalar head lane external wait rejected");
            require(!watchdog.lane_global_merge_external_wait(lane,at_sample,1),
                "internal ordered mode accepted scalar head dispatch");
            settle(1,lane);require(age==4999 && data.scalar_mab_consumed_count==0,
                "Replay scalar head WAIT changed age or consumed macro quota");
            require(data.consume_vector_scalar_replay_external_wait_sample(at_sample) &&
                data.scalar_mab_consumed_count==1,"Replay scalar head macro consume failed");
            require(data.scalar_lq_head_external_wait_expected(0,head_lq,0,0,at_sample) &&
                !data.consume_vector_scalar_replay_external_wait_sample(at_sample),
                "Replay read-only proof/consume dedup contract changed");
            // capture/provider 落后一拍仍可保持当前 lane age。
            scalar_head_merge_fixture(lane,0,at_sample);
            memblock_sync_pkg::dut_sample_seq=at_sample+1;
            memblock_sync_pkg::record_normal_wait_freeze();
            require(watchdog.lane_global_merge_external_wait(lane,at_sample+1),
                "Replay lag-one capture/provider rejected");
            memblock_sync_pkg::dut_sample_seq=at_sample;
            // Replay pre-A 正例：目标位于外部 A FIFO 头部，只保持 lane age，不消费宏级额度。
            data.scalar_mab_consumed_count=0;
            scalar_head_merge_pre_a_fixture(lane,1,at_sample);
            age=4999;
            require(watchdog.dispatch_lane_blocker_external_wait(lane,at_sample),
                "Replay pre-A FIFO-head lane external wait rejected");
            require(!watchdog.lane_global_merge_external_wait(lane,at_sample,1),
                "internal ordered mode accepted Replay pre-A scalar head");
            settle(1,lane);
            require(age==4999 && data.scalar_mab_consumed_count==0,
                "Replay pre-A WAIT changed age or consumed macro quota");
            require(data.scalar_lq_head_external_wait_expected(0,head_lq,0,0,at_sample) &&
                data.scalar_replay_pre_a_wait_expected(0,at_sample) &&
                !data.scalar_replay_external_wait_expected(0,at_sample) &&
                !data.consume_vector_scalar_replay_external_wait_sample(at_sample) &&
                data.scalar_mab_consumed_count==0,
                "Replay pre-A leaked QUEUED or macro consume contract");
            // Replay pre-A 落后一拍 capture/provider 仍可保持当前 lane age。
            scalar_head_merge_pre_a_fixture(lane,1,at_sample);
            memblock_sync_pkg::dut_sample_seq=at_sample+1;
            memblock_sync_pkg::record_normal_wait_freeze();
            require(watchdog.lane_global_merge_external_wait(lane,at_sample+1),
                "Replay pre-A lag-one capture/provider rejected");
            memblock_sync_pkg::dut_sample_seq=at_sample;
            // Replay pre-A 正例：目标仍在 acquire-pending 位图，外部头属于其它 MSHR。
            data.scalar_mab_consumed_count=0;
            scalar_head_merge_pre_a_fixture(lane,0,at_sample);
            age=4999;
            require(watchdog.lane_global_merge_external_wait(lane,at_sample),
                "Replay pre-A acquire-pending lane external wait rejected");
            settle(1,lane);
            require(age==4999 && data.scalar_mab_consumed_count==0,
                "Replay pre-A acquire-pending WAIT changed age or consumed quota");
            // MAB lifecycle 正例。
            scalar_head_merge_fixture(lane,1,at_sample);
            age=4999;data.scalar_mab_consumed_count=0;
            require(watchdog.dispatch_lane_blocker_external_wait(lane,at_sample),
                "MAB lifecycle scalar head lane external wait rejected");
            settle(1,lane);require(age==4999 && data.scalar_mab_consumed_count==0,
                "MAB lifecycle WAIT changed age or consumed macro quota");
            require(data.consume_vector_scalar_mab_external_wait_sample(at_sample) &&
                data.scalar_mab_consumed_count==1,"MAB lifecycle macro consume failed");
            require(data.scalar_lq_head_external_wait_expected(0,head_lq,0,0,at_sample) &&
                !data.consume_vector_scalar_mab_external_wait_sample(at_sample),
                "MAB lifecycle read-only proof/consume dedup contract changed");
            // MAB transient 正例及 capture 落后一拍正例。
            scalar_head_merge_fixture(lane,2,at_sample);
            age=4999;data.scalar_mab_consumed_count=0;
            require(watchdog.dispatch_lane_blocker_external_wait(lane,at_sample),
                "MAB transient scalar head lane external wait rejected");
            settle(1,lane);require(age==4999 && data.scalar_mab_consumed_count==0,
                "MAB transient WAIT changed age or consumed macro quota");
            require(data.consume_vector_scalar_mab_external_wait_sample(at_sample) &&
                data.scalar_mab_consumed_count==1,"MAB transient macro consume failed");
            scalar_head_merge_fixture(lane,2,at_sample);
            memblock_sync_pkg::dut_sample_seq=at_sample+1;
            memblock_sync_pkg::record_normal_wait_freeze();
            require(watchdog.lane_global_merge_external_wait(lane,at_sample+1),
                "MAB transient lag-one capture rejected");
            memblock_sync_pkg::dut_sample_seq=at_sample;
            `uvm_info("VEC_SCALAR_HEAD_MERGE_POSITIVE",
                $sformatf("lane%0d Replay/lifecycle/transient/lag-one and consume separation PASS; software-only",lane),UVM_LOW)

            // Replay 负例矩阵：每一项破坏一条独立合同，仍必须走原 5000 拍 fatal。
            for(mode=0;mode<72;mode++) begin
                scalar_head_merge_fixture(lane,0,at_sample);
                status=data.get_status(0);
                case(mode)
                    0:memblock_sync_pkg::vector_lane_merge_pressure[lane].valid=0;
                    1:memblock_sync_pkg::vector_lane_merge_pressure[lane].sample_seq--;
                    2:memblock_sync_pkg::vector_lane_merge_pressure[lane].raw_version++;
                    3:memblock_sync_pkg::vector_lane_merge_pressure[lane].head_rob_value=2;
                    4:memblock_sync_pkg::vector_lane_merge_pressure[lane].head_uop_idx=1;
                    5:memblock_sync_pkg::vector_lane_merge_pressure[lane].held_rob_value++;
                    6:memblock_sync_pkg::vector_lane_merge_pressure[lane].held_uop_idx++;
                    7:memblock_sync_pkg::vector_lane_merge_pressure[lane].held_fuop++;
                    8:watchdog.item_by_lane[lane].vuopIdx++;
                    9:rt.uop[watchdog.item_by_lane[lane].vuopIdx].send_lane=1-lane;
                    10:rt.uop[watchdog.item_by_lane[lane].vuopIdx].send_reserved=0;
                    11:ctrl.lq_deq_ptr.value++;
                    12:memblock_sync_pkg::vector_scalar_lq_head_value++;
                    13:status.lqIdx_value++;
                    14:status.robIdx_value=1;
                    15:data.uid_by_lq.delete(head_key);
                    16:status.enq=0;
                    17:status.load_dispatched=0;
                    18:status.active_lq_mapped=0;
                    19:status.writeback=1;
                    20:status.rob_commit=1;
                    21:status.fault=1;
                    22:status.exception_pending=1;
                    23:status.replay_pending=1;
                    24:status.redirect_pending=1;
                    25:status.flushed=1;
                    26:status.issue_killed=1;
                    27:status.terminal_done=1;
                    28:data.dispatch_progress.terminal_done_uid=1;
                    29:data.global_stop_prepare_requested=1;
                    30:data.global_stop_requested=1;
                    31:data.flush_in_progress=1;
                    32:data.active_redirect.valid=1;
                    33:data.redirect_deleted_owner_window_active=1;
                    34:memblock_sync_pkg::vector_diag_freeze_valid=0;
                    35:memblock_sync_pkg::vector_external_capture_valid=0;
                    36:memblock_sync_pkg::vector_external_capture_sample=at_sample-2;
                    37:provider.sample=at_sample-2;
                    38:begin records[3].phase=MEMBLOCK_EXTERNAL_DRIVEN;response_snapshot();end
                    39:begin records[3].phase=MEMBLOCK_EXTERNAL_UNKNOWN;response_snapshot();end
                    40:begin records[3].token++;response_snapshot();end
                    41:memblock_sync_pkg::vector_scalar_replay[0].valid=0;
                    42:memblock_sync_pkg::vector_scalar_replay[0].replay_matched=0;
                    43:memblock_sync_pkg::vector_scalar_replay[0].owner.uid=1;
                    44:memblock_sync_pkg::vector_scalar_replay[0].sample_seq=at_sample-1;
                    45:memblock_sync_pkg::vector_scalar_replay[0].raw_version++;
                    46:memblock_sync_pkg::vector_scalar_replay[0].reset_epoch++;
                    47:memblock_sync_pkg::vector_scalar_replay[0].mshr_id=4;
                    48:memblock_sync_pkg::vector_scalar_replay[0].paddr+=64;
                    49:data.scalar_replay_binding[0].valid=0;
                    50:data.scalar_replay_binding[0].poisoned=1;
                    51:data.scalar_replay_binding[0].incarnation++;
                    52:data.scalar_replay_binding[0].raw_version++;
                    53:data.scalar_replay_binding[0].owner.uid=1;
                    54:memblock_sync_pkg::vector_mshr_validity[3].valid=0;
                    55:memblock_sync_pkg::vector_mshr_validity[3].generation++;
                    56:memblock_sync_pkg::vector_mshr_validity[3].allocation_sample++;
                    57:memblock_sync_pkg::vector_mshr_validity[3].line_addr+=64;
                    58:memblock_sync_pkg::vector_diag_mshr_revoked[3]=1;
                    59:memblock_sync_pkg::vector_external_a[3].valid=0;
                    60:memblock_sync_pkg::vector_external_a[3].source=4;
                    61:memblock_sync_pkg::vector_external_a[3].raw_version++;
                    62:memblock_sync_pkg::vector_external_a[3].mshr_generation++;
                    63:memblock_sync_pkg::vector_external_a[3].mshr_allocation_sample++;
                    64:memblock_sync_pkg::vector_external_a[3].line_addr+=64;
                    65:memblock_sync_pkg::vector_external_a[3].accept_sample++;
                    66:begin memblock_sync_pkg::vector_scalar_mab.valid=1;
                        memblock_sync_pkg::vector_scalar_mab.rob_flag=0;
                        memblock_sync_pkg::vector_scalar_mab.rob_value=0;end
                    67:data.vec_range_owner_by_lq[head_key].uid=1;
                    68:data.vec_runtime_table[0]=data.vec_runtime_table[1];
                    69:data.main_table_by_uid[0].op_class=MEMBLOCK_OP_CLASS_STORE;
                    70:provider.invalidate(this);
                    71:status.load_issue_epoch=0;
                endcase
                require(!watchdog.lane_global_merge_external_wait(lane,at_sample),
                    $sformatf("scalar head Replay negative lane%0d mode%0d accepted",lane,mode));
                require(!watchdog.lane_global_merge_external_wait(lane,at_sample,1),
                    $sformatf("scalar head internal ordered mode%0d accepted scalar",mode));
                scalar_head_merge_reject_boundary(lane,at_sample,
                    $sformatf("scalar head Replay negative lane%0d mode%0d",lane,mode));
            end
            // Replay pre-A 负例矩阵：逐项破坏硬件、root、MSHR/A/provider、binding、trace 与集成门槛。
            for(mode=0;mode<71;mode++) begin
                scalar_head_merge_pre_a_fixture(lane,mode==66 ? 0 : 1,at_sample);
                status=data.get_status(0);
                case(mode)
                    0:memblock_sync_pkg::vector_pre_a_hardware.valid=0;
                    1:memblock_sync_pkg::vector_pre_a_hardware.sample_seq=at_sample-1;
                    2:memblock_sync_pkg::vector_pre_a_hardware.raw_version++;
                    3:memblock_sync_pkg::vector_pre_a_hardware.internal_ready=1;
                    4:memblock_sync_pkg::vector_pre_a_hardware.fifo_full=0;
                    5:memblock_sync_pkg::vector_pre_a_hardware.external_valid=0;
                    6:memblock_sync_pkg::vector_pre_a_hardware.external_ready=1;
                    7:memblock_sync_pkg::vector_pre_a_hardware.external_source=4;
                    8:memblock_sync_pkg::vector_pre_a_hardware.external_address+=64;
                    9:memblock_sync_pkg::vector_pre_a_hardware.acquire_pending='0;
                    10:begin
                        memblock_sync_pkg::vector_pre_a_hardware.acquire_pending=16'h0010;
                        memblock_sync_pkg::vector_pre_a_hardware.external_source=4;
                        memblock_sync_pkg::vector_pre_a_hardware.external_address=48'h80002000;
                    end
                    11:provider.invalidate(this);
                    12:provider.pre_a_root.valid=0;
                    13:provider.pre_a_root.complete=0;
                    14:provider.pre_a_root.sample_seq=at_sample-1;
                    15:provider.pre_a_root.raw_version++;
                    16:provider.pre_a_root.previous.valid=0;
                    17:provider.pre_a_root.current.valid=0;
                    18:provider.pre_a_root.previous.capacity_only=0;
                    19:provider.pre_a_root.current.capacity_only=0;
                    20:provider.pre_a_root.previous.sample_seq=at_sample-2;
                    21:provider.pre_a_root.current.sample_seq=at_sample-1;
                    22:provider.pre_a_root.service_cycle=102;
                    23:provider.pre_a_root.previous.drive_cycle=99;
                    24:provider.pre_a_root.current.drive_cycle=102;
                    25:provider.pre_a_root.previous.pool_count--;
                    26:provider.pre_a_root.current.pool_count--;
                    27:provider.pre_a_root.previous.pool_limit--;
                    28:provider.pre_a_root.current.pool_limit--;
                    29:begin
                        provider.pre_a_root.previous.opcode=4'b1110;
                        provider.pre_a_root.current.opcode=4'b1110;
                    end
                    30:begin
                        provider.pre_a_root.previous.opcode=4'd5;
                        provider.pre_a_root.current.opcode=4'd5;
                    end
                    31:provider.pre_a_root.current.opcode=4'd7;
                    32:provider.pre_a_root.current.source=4;
                    33:provider.pre_a_root.current.address+=64;
                    34:provider.pre_a_root.current.alias_bits++;
                    35:provider.pre_a_root.current.size++;
                    36:provider.pre_a_root.current.param++;
                    37:provider.pre_a_root.eligible_now_count=0;
                    38:provider.pre_a_root.due_cycle=provider.pre_a_root.service_cycle;
                    39:provider.pre_a_root.due_cycle=provider.pre_a_root.service_cycle+1001;
                    40:begin
                        memblock_sync_pkg::vector_external_a[3].valid=1;
                        memblock_sync_pkg::vector_external_a[3].source=3;
                    end
                    41:begin
                        provider.snapshot[3].valid=1;
                        provider.snapshot[3].phase=MEMBLOCK_EXTERNAL_QUEUED;
                        provider.snapshot[3].source=3;
                        provider.snapshot[3].line_addr=48'h80001000;
                    end
                    42:memblock_sync_pkg::vector_scalar_replay[0].valid=0;
                    43:memblock_sync_pkg::vector_scalar_replay[0].replay_matched=0;
                    44:memblock_sync_pkg::vector_scalar_replay[0].owner.uid=1;
                    45:memblock_sync_pkg::vector_scalar_replay[0].sample_seq=at_sample-1;
                    46:memblock_sync_pkg::vector_scalar_replay[0].raw_version++;
                    47:memblock_sync_pkg::vector_scalar_replay[0].mshr_id=4;
                    48:memblock_sync_pkg::vector_scalar_replay[0].paddr+=64;
                    49:memblock_sync_pkg::vector_mshr_validity[3].valid=0;
                    50:memblock_sync_pkg::vector_mshr_validity[3].generation++;
                    51:memblock_sync_pkg::vector_mshr_validity[3].allocation_sample++;
                    52:memblock_sync_pkg::vector_mshr_validity[3].line_addr+=64;
                    53:memblock_sync_pkg::vector_diag_mshr_revoked[3]=1;
                    54:data.scalar_replay_binding[0].valid=1;
                    55:data.scalar_replay_binding[0].poisoned=1;
                    56:data.scalar_replay_binding[0].incarnation++;
                    57:data.scalar_replay_binding[0].raw_version++;
                    58:data.scalar_replay_binding[0].owner.uid=1;
                    59:begin
                        memblock_sync_pkg::vector_scalar_mab.valid=1;
                        memblock_sync_pkg::vector_scalar_mab.rob_flag=0;
                        memblock_sync_pkg::vector_scalar_mab.rob_value=0;
                    end
                    60:memblock_sync_pkg::vector_lane_merge_pressure[lane].valid=0;
                    61:memblock_sync_pkg::vector_external_capture_valid=0;
                    62:memblock_sync_pkg::vector_diag_freeze_valid=0;
                    63:data.global_stop_prepare_requested=1;
                    64:data.flush_in_progress=1;
                    65:provider.sample=at_sample-2;
                    66:memblock_sync_pkg::vector_pre_a_hardware.acquire_pending[3]=0;
                    67:provider.pre_a_root.previous.raw_version++;
                    68:provider.pre_a_root.current.reset_epoch++;
                    69:provider.pre_a_root.previous.owner_generation++;
                    70:provider.pre_a_root.previous.source=4;
                endcase
                require(!watchdog.lane_global_merge_external_wait(lane,at_sample),
                    $sformatf("scalar head Replay pre-A negative lane%0d mode%0d accepted",lane,mode));
                scalar_head_merge_reject_boundary(lane,at_sample,
                    $sformatf("scalar head Replay pre-A negative lane%0d mode%0d",lane,mode));
            end
            // MAB lifecycle/transient 关键负例。
            for(mode=0;mode<14;mode++) begin
                scalar_head_merge_fixture(lane,mode<7 ? 1 : 2,at_sample);
                status=data.get_status(0);
                case(mode)
                    0:memblock_sync_pkg::vector_scalar_mab_lifecycle.poisoned=1;
                    1:memblock_sync_pkg::vector_scalar_mab_lifecycle.owner.uid=1;
                    2:memblock_sync_pkg::vector_scalar_mab_lifecycle.raw_version++;
                    3:memblock_sync_pkg::vector_scalar_mab_lifecycle.sample_seq=at_sample-1;
                    4:data.scalar_mab_binding.poisoned=1;
                    5:data.scalar_mab_binding.response.token++;
                    6:memblock_sync_pkg::vector_diag_mshr_revoked[3]=1;
                    7:data.split_observed_sample_seq=at_sample-2;
                    8:data.split_observed_reset_epoch++;
                    9:memblock_sync_pkg::vector_scalar_mab.state=2;
                    10:memblock_sync_pkg::vector_scalar_mab.has_miss=0;
                    11:status.first_split_access.response_sample_seq=at_sample-1;
                    12:status.first_split_access.response_need_replay=0;
                    13:begin records[3].phase=MEMBLOCK_EXTERNAL_DRIVEN;response_snapshot();end
                endcase
                require(!watchdog.lane_global_merge_external_wait(lane,at_sample),
                    $sformatf("scalar head MAB negative lane%0d mode%0d accepted",lane,mode));
                scalar_head_merge_reject_boundary(lane,at_sample,
                    $sformatf("scalar head MAB negative lane%0d mode%0d",lane,mode));
            end
            `uvm_info("VEC_SCALAR_HEAD_MERGE_CASE",
                $sformatf("lane%0d 157 rejection boundaries PASS; software-only",lane),UVM_LOW)
        end
    endtask
    // 抽象职责：核验responder/driver两侧同拍producer等待的延迟发布正例与固定上界超时负例；
    // 所有等待只经过同时间步NBA/#0，不推进物理时间、不放宽原5000 fatal。
    task dispatch_wait_producer_checks();
        time before_time;
        realtime before_realtime;
        longint unsigned before_sample;
        bit published;
        memblock_sync_pkg::vector_pre_a_hardware_t saved_hw;
        memblock_vector_pre_a_root_t saved_root;
        // responder硬件等待：延迟发布正例。
        scalar_head_merge_pre_a_fixture(0,1,15);
        before_sample=memblock_sync_pkg::peek_current_dut_global_sample();
        saved_hw=memblock_sync_pkg::vector_pre_a_hardware;
        memblock_sync_pkg::vector_pre_a_hardware.sample_seq=0;
        before_time=$time;before_realtime=$realtime;published=0;
        fork
            begin
                repeat(3) begin uvm_wait_for_nba_region();#0; end
                memblock_sync_pkg::vector_pre_a_hardware=saved_hw;
                published=1;
            end
        join_none
        data.wait_vector_pre_a_hardware(before_sample);
        require(published,"hardware wait returned before delayed publication");
        require($time==before_time && $realtime==before_realtime &&
                memblock_sync_pkg::peek_current_dut_global_sample()==before_sample,
                "hardware wait changed time or sample");
        // driver producer等待：延迟发布正例。
        scalar_head_merge_pre_a_fixture(0,1,15);
        before_sample=memblock_sync_pkg::peek_current_dut_global_sample();
        saved_hw=memblock_sync_pkg::vector_pre_a_hardware;
        saved_root=provider.pre_a_root;
        memblock_sync_pkg::vector_external_capture_valid=0;
        memblock_sync_pkg::vector_pre_a_hardware.sample_seq=0;
        provider.pre_a_root.complete=0;
        before_time=$time;before_realtime=$realtime;published=0;
        fork
            begin
                repeat(3) begin uvm_wait_for_nba_region();#0; end
                memblock_sync_pkg::vector_external_capture_valid=1;
                memblock_sync_pkg::vector_external_capture_sample=before_sample;
                memblock_sync_pkg::vector_pre_a_hardware=saved_hw;
                provider.pre_a_root=saved_root;
                published=1;
            end
        join_none
        watchdog.dispatch_wait_producers(before_sample);
        require(published,"producer wait returned before delayed publication");
        require($time==before_time && $realtime==before_realtime &&
                memblock_sync_pkg::peek_current_dut_global_sample()==before_sample,
                "producer wait changed time or sample");
        // driver producer等待：固定上界超时负例，随后仍按原5000拍失败。
        scalar_head_merge_pre_a_fixture(0,1,15);
        before_sample=memblock_sync_pkg::peek_current_dut_global_sample();
        memblock_sync_pkg::vector_external_capture_valid=0;
        memblock_sync_pkg::vector_pre_a_hardware.sample_seq=0;
        provider.pre_a_root.complete=0;
        before_time=$time;before_realtime=$realtime;
        watchdog.dispatch_wait_producers(before_sample);
        require($time==before_time && $realtime==before_realtime &&
                memblock_sync_pkg::peek_current_dut_global_sample()==before_sample,
                "producer wait timeout changed time or sample");
        require(!watchdog.lane_global_merge_external_wait(0,before_sample),
                "producer wait timeout granted pre-A HOLD");
        scalar_head_merge_reject_boundary(0,before_sample,"producer wait timeout");
        // responder硬件等待：固定上界超时负例，硬件保持过期，publisher原检查必然发布无效root。
        scalar_head_merge_pre_a_fixture(0,1,15);
        before_sample=memblock_sync_pkg::peek_current_dut_global_sample();
        memblock_sync_pkg::vector_pre_a_hardware.sample_seq=0;
        before_time=$time;before_realtime=$realtime;
        data.wait_vector_pre_a_hardware(before_sample);
        require($time==before_time && $realtime==before_realtime &&
                memblock_sync_pkg::peek_current_dut_global_sample()==before_sample,
                "hardware wait timeout changed time or sample");
        require(memblock_sync_pkg::vector_pre_a_hardware.sample_seq!=before_sample &&
                !(memblock_sync_pkg::vector_pre_a_hardware.valid &&
                  memblock_sync_pkg::vector_pre_a_hardware.sample_seq==before_sample),
                "hardware wait timeout fabricated current hardware sample");
        `uvm_info("VEC_PRE_A_SYNC_CASE","delayed publication and bounded timeout contracts PASS; software-only",UVM_LOW)
    endtask
    // 抽象职责：仅发布本软件夹具的一拍人工控制和来源，保留诊断n/影子n-1边界。
    function void partial_capacity_publish(input longint unsigned at_sample,
        input int unsigned cancel_level=0,input int unsigned sq_cancel_level=0,
        input bit source_fire=0);
        memblock_sync_pkg::dispatch_raw_cancel_snapshot_t control;
        memblock_sync_pkg::dispatch_lsq_source_offer_t offer;
        require(memblock_sync_pkg::raw_cancel_snapshot_q.size()==0 &&
            memblock_sync_pkg::lsq_source_offer_q.size()==0 &&
            data.cancel_snapshot_history_q.size()==0 && data.cancel_record_q.size()==0,
            "capacity input must not overwrite unconsumed artificial records");
        require(ctrl.shadow_last_sample_seq+1==at_sample &&
            data.latest_drained_cancel_sample_seq+1==at_sample,"capacity publication continuity");
        memblock_sync_pkg::dut_sample_seq=at_sample;
        control='{default:'0};control.valid=1;control.complete=1;control.backend_done=1;
        control.sample_seq=at_sample;control.control_reset_epoch=memblock_sync_pkg::control_reset_epoch;
        control.lq_cancel_count=cancel_level;control.sq_cancel_count=sq_cancel_level;
        offer='{default:'0};offer.valid=1;offer.launch_sample_seq=at_sample;
        offer.target_sample_seq=at_sample;offer.dut_sample_seq=at_sample+1;
        offer.control_reset_epoch=control.control_reset_epoch;
        if(source_fire) begin offer.fire_mask=1;offer.need_alloc_nonzero=1;offer.lq_alloc=16;end
        memblock_sync_pkg::raw_cancel_snapshot_q.push_back(control);
        memblock_sync_pkg::lsq_source_offer_q.push_back(offer);
    endfunction
    // 抽象职责：诊断读取后单次消费人工输入，经正式状态机推进，再有界回收无引用历史。
    // 仅用于软件测试，不运行完整cancel恢复；不直接写水位、credit、owner或流水valid。
    function void partial_capacity_consume(input longint unsigned at_sample);
        memblock_sync_pkg::dispatch_raw_cancel_snapshot_t control,drained;
        memblock_sync_pkg::dispatch_lsq_source_offer_t offer;
        require(memblock_sync_pkg::raw_cancel_snapshot_q.size()==1 &&
            memblock_sync_pkg::lsq_source_offer_q.size()==1 &&
            data.cancel_snapshot_history_q.size()==0 && data.cancel_record_q.size()==0,
            "capacity single-consumer input contract");
        control=memblock_sync_pkg::raw_cancel_snapshot_q.pop_front();
        offer=memblock_sync_pkg::lsq_source_offer_q.pop_front();
        require(control.sample_seq==at_sample && offer.target_sample_seq==at_sample &&
            offer.launch_sample_seq==at_sample && offer.dut_sample_seq==at_sample+1,
            "capacity consume must match published sample");
        ctrl.note_source_offer(offer.fire_mask,offer.need_alloc_nonzero,offer.lq_alloc,offer.sq_alloc,at_sample);
        ctrl.advance_rtl_admission_sample(control,0);
        data.add_cancel_snapshot(control);
        require(data.cancel_snapshot_history_q.size()==1,"capacity artificial history not bounded");
        drained=data.cancel_snapshot_history_q.pop_front();
        require(drained==control && data.latest_drained_cancel_sample_seq==at_sample &&
            data.latest_ctrl_sample_valid && data.latest_ctrl_sample_snapshot==control &&
            ctrl.shadow_last_sample_seq==at_sample && !ctrl.shadow_source_offer_valid &&
            memblock_sync_pkg::raw_cancel_snapshot_q.size()==0 &&
            memblock_sync_pkg::lsq_source_offer_q.size()==0 && data.cancel_snapshot_history_q.size()==0,
            "capacity input consumption failed exact-once/watermark contract");
    endfunction
    // 抽象职责：从独立E8访问与生产入队状态机建立DATA8/P4/F16/free8，不借用旧Q0夹具。
    function void partial_capacity_fixture(input int unsigned lane=0,input int unsigned head_value=0,
        input int unsigned cancel_level=0,input int unsigned sq_cancel_level=0);
        main_control_transaction tr;
        memblock_vec_access_t access;
        memblock_vec_issue_item_t item;
        memblock_op_behavior_t behavior,behaviors[$];
        memblock_uid_t uids[$];
        memblock_lq_key_t expected;
        memblock_vec_entry_owner_t owner;
        memblock_lq_map_key_t owner_key;
        memblock_sync_pkg::dispatch_raw_cancel_snapshot_t control;
        memblock_sync_pkg::dispatch_lsq_source_offer_t offer;
        memblock_vector_external_dependency_t dependency;
        string key;
        bit baseline_ok;
        reset_fixture();require(lane<2 && head_value<MEMBLOCK_LQ_SIZE,"capacity geometry bounds");
        // 软件前项可能遗留当前输入；新独立夹具明确清理人工容器，不作为跨拍推进方式。
        memblock_sync_pkg::raw_cancel_snapshot_q.delete();memblock_sync_pkg::lsq_source_offer_q.delete();
        memblock_sync_pkg::vector_diag_merge_revoked='0;memblock_sync_pkg::vector_diag_mshr_revoked='0;
        tr=directed_vector(0,MEMBLOCK_VEC_FORM_NORMAL,MEMBLOCK_VEC_MODE_INDEXED_ORDERED,
            0,0,3,128,64'h8000100e);
        foreach(tr.vec_table.uop[i])
            for(int unsigned j=0;j<16;j++) tr.vec_table.uop[i].indexedSrc1[j*8+:8]=8'(i*16+j);
        tr.vec_table.derive_vector_layout();tr.update_vaddr();
        require(tr.vec_table.access_count()==128 && tr.vec_table.layout.data_uop_num==8 &&
            tr.vec_table.layout.data_uop_numLsElem==16,"capacity independent static DATA/F geometry");
        for(int unsigned e=0;e<128;e++)
            require(tr.vec_table.get_access(e,1,access) && access.width_bytes==1 &&
                access.offset==e && access.element_idx==e && access.vuopIdx==e/16 && access.index_slot==e%16 &&
                tr.src_0+access.offset==64'h8000100e+e,"capacity independent indexed access formula");
        tr.robIdx_flag=0;tr.robIdx_value=0;
        data.set_main_transaction(0,tr);void'(data.init_vector_status_for_uid(0));
        complete_fixture_main_table();require(data.activate_vector_uid(0),"capacity activation");
        rt=data.vec_runtime_table[0];behavior=lsq_ctrl_model::derive_vector_behavior(tr);
        require(rt.data_uop_num==8 && rt.range_size==16 && behavior.uses_lq && !behavior.uses_sq &&
            behavior.num_ls_elem==16 && ctrl.lq_free_count==72 && ctrl.shadow_lq_credit==72 &&
            data.vec_range_owner_by_lq.num()==0 && data.uid_by_lq.num()==0 &&
            data.redirect_deleted_lq_owner_by_key.num()==0,"capacity initial independent resource shape");
        // 只在干净空账本设绕回几何；结束时不补写指针或额度。
        if(head_value!=0) begin
            ctrl.lq_enq_ptr='{flag:0,value:head_value};ctrl.lq_deq_ptr=ctrl.lq_enq_ptr;
            ctrl.shadow_lq_enq_ptr=ctrl.lq_enq_ptr;
        end
        partial_capacity_publish(1,cancel_level,sq_cancel_level);partial_capacity_consume(1);
        uids.push_back(0);behaviors.push_back(behavior);
        for(int unsigned i=0;i<4;i++) begin
            int unsigned k;
            k=1+5*i;
            require(ctrl.rtl_pipe_empty() && ctrl.stage_dispatch_bundle(uids,behaviors),"capacity D capture");
            for(int unsigned step=1;step<=3;step++) begin
                partial_capacity_publish(k+step,cancel_level,sq_cancel_level);
                partial_capacity_consume(k+step);
                if(step==1) require(ctrl.shadow_r_valid[0] && !ctrl.shadow_d_valid[0],"capacity D to R");
                if(step==2) require(ctrl.shadow_q_valid[0] && !ctrl.shadow_r_valid[0] &&
                    ctrl.shadow_iq_recompute_hold,"capacity R to Q with registered hold");
            end
            require(ctrl.rtl_admission_ready() && !ctrl.shadow_iq_recompute_hold &&
                ctrl.shadow_conserve_flow_total[0]==16 && ctrl.can_allocate(behavior),"capacity legal Q launch");
            ctrl.commit_vector_launch(0,i,ctrl.lq_enq_ptr,ctrl.sq_enq_ptr);
            partial_capacity_publish(k+4,cancel_level,sq_cancel_level,1);partial_capacity_consume(k+4);
            partial_capacity_publish(k+5,cancel_level,sq_cancel_level);partial_capacity_consume(k+5);
            data.sample_vector_allocation(0,rt.dynamic_epoch,i,k+5,1);
            require(ctrl.lq_free_count==72-16*(i+1) && ctrl.shadow_lq_credit==72-16*(i+1) &&
                ctrl.lq_enq_ptr==ctrl.shadow_lq_enq_ptr && ctrl.sq_enq_ptr==ctrl.shadow_sq_enq_ptr &&
                ctrl.rtl_pipe_empty() && ctrl.rtl_admission_ready() && !ctrl.shadow_iq_recompute_hold &&
                ctrl.shadow_conserve_flow_total[0]==0 && rt.uop[i].allocation_sample_seq==k+5 &&
                rt.enqueued_count==i+1 && rt.routed_count==i+1,"capacity natural per-member accounting");
        end
        require(!ctrl.can_allocate(behavior) && !ctrl.can_allocate_vector_member(0,4) &&
            data.vec_range_owner_by_lq.num()==64 && !rt.initial_route_done,"capacity genuine F16 block at free8");
        expected=ctrl.lq_deq_ptr;
        for(int unsigned i=0;i<4;i++) begin
            require(rt.uop[i].lq_start==expected,"capacity prefix starts");
            for(int unsigned j=0;j<16;j++) begin
                owner_key=rob_order_util::lq_to_map_key(ctrl.advance_lq_key(expected,j));
                require(data.vec_range_owner_by_lq.exists(owner_key),"capacity independent continuous owner key");
                owner=data.vec_range_owner_by_lq[owner_key];
                require(owner.uid==0 && owner.dynamic_epoch==rt.dynamic_epoch && owner.vuopIdx==i && owner.offset==j,
                    "capacity independent continuous owner identity");
            end
            expected=ctrl.advance_lq_key(expected,16);
        end
        require(expected==ctrl.lq_enq_ptr,"capacity exact owner set endpoint");
        item=data.vector_ordered_issue_q[0];
        require(data.reserve_vector_issue(item,lane,ctrl.lq_deq_ptr,1),"capacity only DATA0 reservation");
        accept_item(item,lane,22);data.main_table_ready=0;
        adapter=dispatch_monitor_event_adapter::type_id::create("capacity_adapter");
        require(mon.begin_flow_observation(1),"capacity observer begin");
        foreach(mon.slot_valid[i]) mon.slot_valid[i]=0;
        foreach(mon.mshr_owner[i]) begin mon.mshr_owner[i]='0;mon.mshr_generation[i]=0;end
        mon.new_mshr_mask='0;mon.captured_ordered_wait='0;captured[0]='0;captured[1]='0;
        mon.captured_ordered_internal_wait[0]='0;mon.captured_ordered_internal_wait[1]='0;
        for(int unsigned s=22;s<=26;s++) begin
            partial_capacity_publish(s,cancel_level,sq_cancel_level);partial_capacity_consume(s);
        end
        allocation='{default:'0};allocation.allocation=1;allocation.slot=4;allocation.generation=1;
        allocation.allocation_sample=23;allocation.sample_seq=23;allocation.flow_budget=16;
        allocation.pdest=tr.vec_table.uop[0].pdest;
        allocation.sample_flush_epoch=rt.activation_flush_epoch;
        allocation.observation_version=memblock_sync_pkg::vector_flow_observation_version;send_raw(allocation);
        given_request(allocation,64'h8000100e,0,0,16'h4000,4'he,0);
        mon.mshr_owner[3]='{valid:1,line_addr:48'h80001000,generation:3,allocation_sample:25};
        mon.mshr_generation[3]=3;
        internal_sample='0;internal_sample.allocated=1;internal_sample.buffer_ready=0;
        internal_sample.pdest=allocation.pdest;internal_sample.slot=4;internal_sample.inst_type=3;
        internal_sample.stop_state=2;
        mon.decode_ordered_internal_wait(internal_sample,0,mon.captured_ordered_internal_wait[lane]);
        require(mon.captured_ordered_internal_wait[lane].valid,"capacity real internal decoder");
        miss=allocation;miss.allocation=0;miss.external_miss=1;miss.handled_by_mshr=1;
        miss.mshr_id=3;miss.mshr_generation=3;miss.mshr_allocation_sample=25;
        miss.miss_paddr=48'h8000100e;miss.sample_seq=25;miss.mask=16'h4000;miss.vaddr=64'h8000100e;
        miss.reg_offset=4'he;send_raw(miss);
        provider=new();data.vector_external_provider=provider;foreach(records[i]) records[i]='0;
        records[3].valid=1;records[3].phase=MEMBLOCK_EXTERNAL_QUEUED;records[3].source=3;
        records[3].line_addr=48'h80001000;records[3].accept_sample=26;records[3].token=1126;
        records[3].source_generation=2;records[3].reset_epoch=mem_access_base_sequence::l2_response_reset_epoch;
        records[3].owner_generation=mem_access_base_sequence::dcache_owner_generation;
        publish_group(26);
        memblock_sync_pkg::vector_external_a[3]='{valid:1,source:3,line_addr:48'h80001000,
            accept_sample:26,mshr_generation:3,mshr_allocation_sample:25,
            raw_version:memblock_sync_pkg::vector_flow_observation_version};
        partial_capacity_publish(27,cancel_level,sq_cancel_level);
        publish_group(27);response_snapshot();memblock_sync_pkg::record_normal_wait_freeze();
        watchdog=memblock_vector_dispatch_xaction::type_id::create("capacity_watchdog");
        watchdog.scheduler=scheduler;watchdog.warn_cycles=6000;progress_errors.count=0;
        require(rt.outstanding_count==1 && rt.written_back_count==0 && rt.released_count==0 &&
            rt.load_flow_budget_valid[0] && rt.load_flow_budget[0]==16 && rt.external_key_count[0]==1 &&
            rt.completed_load_flow_count==0 && rt.uop[0].last_fire_sample_seq==22,
            "capacity independent execution budget and sole outstanding request");
        require(watchdog.ordered_partial_diagnostic_candidate() &&
            watchdog.ordered_partial_sample_settled(27,control,offer),"capacity independent publication boundary");
        key=rt.last_handled_miss_key[0];dependency=rt.external_dependencies[key];
        baseline_ok=watchdog.ordered_partial_oldest_external_wait_expected(27,control,offer);
        if(!baseline_ok) watchdog.dump_macro_wait_evidence("capacity_soft_fixture_failure");
        require(baseline_ok,"capacity each mutation must start from valid independent baseline");
        rt.external_dependencies[key]=dependency; // 软件还原首次unbound输入，不制造进展。
    endfunction
    // 抽象职责：验证容量等待、精确响应失效和拒绝边界，保持原6000计龄及既有Q0负例。
    task test_partial_capacity_wait();
        memblock_sync_pkg::dispatch_raw_cancel_snapshot_t control;
        memblock_sync_pkg::dispatch_lsq_source_offer_t offer;
        memblock_vec_entry_owner_t owner;
        memblock_lq_key_t alias_key;
        memblock_lq_map_key_t owner_key,alias_map;
        memblock_vector_external_dependency_t dependency;
        process caller;
        string saved_rng,key;
        bit saved_enq_rand;
        int unsigned saved_zero,saved_middle,saved_max;
        saved_enq_rand=seq_csr_common::enq_per_cycle_rand_en;
        saved_zero=seq_csr_common::enq_per_cycle_zero_weight;
        saved_middle=seq_csr_common::enq_per_cycle_effective_middle_weight;
        saved_max=seq_csr_common::enq_per_cycle_max_weight;
        seq_csr_common::enq_per_cycle_rand_en=1;seq_csr_common::enq_per_cycle_zero_weight=1;
        seq_csr_common::enq_per_cycle_effective_middle_weight=98;seq_csr_common::enq_per_cycle_max_weight=1;
        for(int unsigned lane=0;lane<2;lane++)
        for(int unsigned wrapped=0;wrapped<2;wrapped++)
        for(int unsigned level=0;level<3;level++) begin
            partial_capacity_fixture(lane,wrapped ? 37 : 0,level==0 ? 0 : (level==1 ? 16 : 56),level==2 ? 34 : 0);
            watchdog.observe_oldest_macro_progress();watchdog.idle_count=5999;
            caller=process::self();saved_rng=caller.get_randstate();
            watchdog.dispatch_sample_complete();watchdog.dispatch_finish_sample_diagnostic();
            watchdog.dispatch_finish_sample_diagnostic();
            require(caller.get_randstate()==saved_rng && watchdog.idle_count==5999 &&
                watchdog.partial_diagnostic_holds==1 && progress_errors.count==0 && rt.enqueued_count==4 &&
                rt.uop[0].fire_count==1 && rt.written_back_count==0 && rt.completed_load_flow_count==0 &&
                rt.released_count==0 && data.vec_range_owner_by_lq.num()==64 && ctrl.lq_free_count==8,
                "capacity HOLD changed execution/owner/RNG or repeated finish");
            `uvm_info("VEC_PARTIAL_CAPACITY_CASE",$sformatf("capacity_queued_lane%0d_wrap%0d_level%0d PASS; software-only",lane,wrapped,level),UVM_LOW)
        end
        // 每轮真实消费同拍输入后发布下一拍，长HOLD不积累人工队列或补写水位。
        for(int unsigned i=0;i<7000;i++) begin
            partial_capacity_consume(27+i);partial_capacity_publish(28+i,56,34);
            publish_group(28+i);response_snapshot();memblock_sync_pkg::record_normal_wait_freeze();
            watchdog.dispatch_sample_complete();watchdog.dispatch_finish_sample_diagnostic();
            require(watchdog.idle_count==5999 && progress_errors.count==0 && ctrl.shadow_lq_credit==8 &&
                ctrl.rtl_pipe_empty() && rt.completed_load_flow_count==0 && rt.released_count==0 &&
                data.vec_range_owner_by_lq.num()==64,"capacity sustained HOLD changed age/resources");
        end
        require(caller.get_randstate()==saved_rng,"capacity sustained HOLD changed RNG");
        `uvm_info("VEC_PARTIAL_CAPACITY_CASE","capacity_sustained_7000 PASS; software-only",UVM_LOW)
        records[3].phase=MEMBLOCK_EXTERNAL_DRIVEN;response_snapshot();partial_boundary("capacity DRIVEN bypassed6000");
        `uvm_info("VEC_PARTIAL_CAPACITY_CASE","capacity_driven PASS; software-only",UVM_LOW)
        for(int unsigned mode=0;mode<76+3*MEMBLOCK_DUT_LSQ_ENQ_SLOT_NUM;mode++) begin
            partial_capacity_fixture(mode%2,mode%2 ? 37 : 0);key=rt.last_handled_miss_key[0];
            dependency=rt.external_dependencies[key];
            owner_key=rob_order_util::lq_to_map_key(ctrl.lq_deq_ptr);owner=data.vec_range_owner_by_lq[owner_key];
            alias_key=ctrl.lq_deq_ptr;alias_key.flag=~alias_key.flag;alias_map=rob_order_util::lq_to_map_key(alias_key);
            case(mode)
                0:ctrl.lq_free_count++;
                1:ctrl.shadow_lq_credit++;
                2:ctrl.shadow_iq_recompute_hold=1;
                3:ctrl.shadow_can_accept=0;
                4:ctrl.shadow_t1_redirect=1;
                5:ctrl.shadow_t2_redirect=1;
                6:ctrl.shadow_t3_update=1;
                7:ctrl.shadow_lq_enq_ptr.value++;
                8:ctrl.shadow_sq_enq_ptr.value++;
                9:ctrl.shadow_source_offer_valid=1;
                10:ctrl.shadow_last_sample_seq--;
                11:ctrl.shadow_control_reset_epoch++;
                12:memblock_sync_pkg::raw_cancel_snapshot_q[$].lq_deq_count=1;
                13:memblock_sync_pkg::raw_cancel_snapshot_q[$].sq_deq_count=1;
                14:memblock_sync_pkg::raw_cancel_snapshot_q[$].lq_cancel_count++;
                15:memblock_sync_pkg::raw_cancel_snapshot_q[$].sq_cancel_count++;
                16:memblock_sync_pkg::lsq_source_offer_q[$].fire_mask=1;
                17:memblock_sync_pkg::lsq_source_offer_q[$].need_alloc_nonzero=1;
                18:memblock_sync_pkg::lsq_source_offer_q[$].lq_alloc=16;
                19:memblock_sync_pkg::lsq_source_offer_q[$].sq_alloc=1;
                20:memblock_sync_pkg::raw_cancel_snapshot_q[$].backend_done=0;
                21:memblock_sync_pkg::raw_cancel_snapshot_q[$].control_reset_epoch++;
                22:data.vec_range_owner_by_lq[alias_map]=owner;
                23:begin data.vec_range_owner_by_lq.delete(owner_key);data.vec_range_owner_by_lq[alias_map]=owner;end
                24:data.uid_by_lq[alias_map]=0;
                25:data.redirect_deleted_lq_owner_by_key[alias_map]='{default:'0};
                26:data.vec_range_owner_by_lq[owner_key].uid=1;
                27:data.vec_range_owner_by_lq[owner_key].dynamic_epoch++;
                28:data.vec_range_owner_by_lq[owner_key].vuopIdx++;
                29:data.vec_range_owner_by_lq[owner_key].offset++;
                30:rt.uop[1].fire_count=1;
                31:rt.uop[1].send_reserved=1;
                32:rt.uop[1].issue_pending=0;
                33:rt.uop[4].allocation_valid=1;
                34:rt.uop[7].written_back=1;
                35:rt.load_flow_budget_valid[4]=1;
                36:rt.external_key_count[7]=1;
                37:rt.routed_count--;
                38:rt.load_flow_budget_valid[0]=0;
                39:rt.load_flow_budget[0]=0;
                40:rt.external_dependencies.delete();
                41:begin dependency.miss.uop_idx=1;rt.external_dependencies[key]=dependency;end
                42:rt.external_dependencies["extra"]=dependency;
                43:rt.last_handled_miss_key[0]="unknown";
                44:rt.external_diagnostic_invalid[0]=1;
                45:memblock_sync_pkg::vector_ordered_internal_wait[mode%2].valid=0;
                46:memblock_sync_pkg::vector_ordered_internal_wait[mode%2].generation++;
                47:rt.load_flow_allocation[0].dynamic_epoch++;
                48:rt.load_flow_allocation[0].allocation.pdest++;
                49:memblock_sync_pkg::vector_merge_validity[4].valid=0;
                50:memblock_sync_pkg::vector_mshr_validity[3].generation++;
                51:memblock_sync_pkg::vector_diag_merge_revoked[4]=1;
                52:memblock_sync_pkg::vector_diag_mshr_revoked[3]=1;
                53:memblock_sync_pkg::vector_external_a[3].source=4;
                54:memblock_sync_pkg::vector_external_a[3].mshr_allocation_sample++;
                55:records[3].phase=MEMBLOCK_EXTERNAL_UNKNOWN;
                56:records[3].valid=0;
                57:records[3].token=0;
                58:records[3].reset_epoch++;
                59:records[3].owner_generation++;
                60:provider.invalidate(this);
                61:rt.uop=new[7](rt.uop);
                62:rt.load_flow_budget_valid=new[7](rt.load_flow_budget_valid);
                63:rt.load_flow_budget=new[7](rt.load_flow_budget);
                64:rt.load_flow_completed=new[7](rt.load_flow_completed);
                65:rt.load_flow_allocation=new[7](rt.load_flow_allocation);
                66:rt.last_completed_load_flow=new[7](rt.last_completed_load_flow);
                67:rt.external_key_count=new[7](rt.external_key_count);
                68:rt.external_completed_count=new[7](rt.external_completed_count);
                69:rt.external_diagnostic_invalid=new[7](rt.external_diagnostic_invalid);
                70:rt.last_handled_miss_key=new[7](rt.last_handled_miss_key);
                71:data.get_main_transaction(0).vec_table.uop=new[7](data.get_main_transaction(0).vec_table.uop);
                72:ctrl.lq_deq_ptr.value=MEMBLOCK_LQ_SIZE;
                73:ctrl.lq_enq_ptr.value=MEMBLOCK_LQ_SIZE;
                74:memblock_sync_pkg::vector_diag_freeze_valid=0;
                75:begin
                    // 真空隙的反flag键既不在64项前缀，也不在未来16项，独立保护新deleted全集检查。
                    alias_key=ctrl.lq_enq_ptr;alias_key.flag=~alias_key.flag;
                    alias_map=rob_order_util::lq_to_map_key(alias_key);
                    require(!data.redirect_deleted_owner_window_active &&
                        !data.vec_range_owner_by_lq.exists(alias_map),"capacity deleted gap starts outside owner set");
                    for(int unsigned j=0;j<64;j++)
                        require(alias_key!=ctrl.advance_lq_key(ctrl.lq_deq_ptr,j),"capacity gap alias overlaps prefix");
                    for(int unsigned j=0;j<16;j++)
                        require(alias_key!=ctrl.advance_lq_key(ctrl.lq_enq_ptr,j),"capacity gap alias overlaps future keys");
                    data.redirect_deleted_lq_owner_by_key[alias_map]='{default:'0};
                end
                default:begin
                    int unsigned stage_idx,slot_idx;
                    stage_idx=(mode-76)/MEMBLOCK_DUT_LSQ_ENQ_SLOT_NUM;
                    slot_idx=(mode-76)%MEMBLOCK_DUT_LSQ_ENQ_SLOT_NUM;
                    case(stage_idx)
                        0:ctrl.shadow_d_valid[slot_idx]=1;
                        1:ctrl.shadow_r_valid[slot_idx]=1;
                        2:ctrl.shadow_q_valid[slot_idx]=1;
                    endcase
                end
            endcase
            if(mode!=60) response_snapshot();
            require(!watchdog.ordered_partial_oldest_external_wait_expected(27,
                memblock_sync_pkg::raw_cancel_snapshot_q[$],memblock_sync_pkg::lsq_source_offer_q[$]),
                $sformatf("capacity invalid mode%0d gained HOLD",mode));
            partial_boundary($sformatf("capacity invalid mode%0d bypassed6000",mode));
            `uvm_info("VEC_PARTIAL_CAPACITY_CASE",$sformatf("capacity_reject_%0d PASS; software-only",mode),UVM_LOW)
        end
        seq_csr_common::enq_per_cycle_rand_en=saved_enq_rand;
        seq_csr_common::enq_per_cycle_zero_weight=saved_zero;
        seq_csr_common::enq_per_cycle_effective_middle_weight=saved_middle;
        seq_csr_common::enq_per_cycle_max_weight=saved_max;
        `uvm_info("VEC_PARTIAL_CAPACITY_SOFT_PASS","natural F16/free8 admission, continuous HOLD, exact-once inputs and rejection boundaries PASS; software-only",UVM_LOW)
    endtask
    // 抽象职责：逐拍人工发布n/n-1证据；只用于软件合同，不伪造真实DUT进展。
    function void partial_snapshot(input longint unsigned at_sample,input int unsigned cancel_level=16,
                                   input int unsigned sq_cancel_level=0);
        memblock_sync_pkg::dispatch_raw_cancel_snapshot_t control;
        memblock_sync_pkg::dispatch_lsq_source_offer_t offer;
        memblock_sync_pkg::dut_sample_seq=at_sample;
        control='{default:'0};control.valid=1;control.complete=1;control.backend_done=1;
        control.sample_seq=at_sample-1;control.control_reset_epoch=memblock_sync_pkg::control_reset_epoch;
        control.lq_cancel_count=cancel_level;
        control.sq_cancel_count=sq_cancel_level;
        // 模拟原service已drain上一拍；清人工历史防止7000拍专项堆积，不加生产helper。
        data.cancel_snapshot_history_q.delete();
        if(data.latest_drained_cancel_sample_seq!=at_sample-1) data.add_cancel_snapshot(control);
        control.sample_seq=at_sample;
        memblock_sync_pkg::raw_cancel_snapshot_q.delete();
        memblock_sync_pkg::raw_cancel_snapshot_q.push_back(control);
        offer='{default:'0};offer.valid=1;offer.launch_sample_seq=at_sample;
        offer.target_sample_seq=at_sample;offer.dut_sample_seq=at_sample+1;
        offer.control_reset_epoch=memblock_sync_pkg::control_reset_epoch;
        memblock_sync_pkg::lsq_source_offer_q.delete();memblock_sync_pkg::lsq_source_offer_q.push_back(offer);
        ctrl.shadow_last_sample_seq=at_sample-1;
        ctrl.shadow_control_reset_epoch=memblock_sync_pkg::control_reset_epoch;
        publish_group(at_sample);response_snapshot();memblock_sync_pkg::record_normal_wait_freeze();
    endfunction
    // 抽象职责：用E16/M8真实静态布局和正式launch/sample/route建立P/8连续前缀。
    function void partial_fixture(input int unsigned prefix=7,input int unsigned head_value=37,
                                  input int unsigned cancel_level=16,input int unsigned sq_cancel_level=0,
                                  input int unsigned element_width=1);
        main_control_transaction tr;
        memblock_vec_issue_item_t item;
        memblock_sync_pkg::dispatch_raw_cancel_snapshot_t baseline_control;
        memblock_sync_pkg::dispatch_lsq_source_offer_t baseline_offer;
        memblock_vector_external_dependency_t baseline_dependency;
        string baseline_key;
        bit baseline_ok;
        partial_fixture_count++;
        reset_fixture();
        // 软件独立负例会直接污染撤资格位；新人工观测代必须显式重新建立干净边沿。
        memblock_sync_pkg::vector_diag_merge_revoked='0;memblock_sync_pkg::vector_diag_mshr_revoked='0;
        tr=directed_vector(0,MEMBLOCK_VEC_FORM_NORMAL,MEMBLOCK_VEC_MODE_INDEXED_ORDERED,
            element_width,element_width,3,element_width==0 ? 128 : 64,
            seq_csr_common::get_main_vaddr_base()+4096,2);
        tr.robIdx_flag=0;tr.robIdx_value=0;
        data.set_main_transaction(0,tr);void'(data.init_vector_status_for_uid(0));
        complete_fixture_main_table();require(data.activate_vector_uid(0),"partial activation");
        rt=data.vec_runtime_table[0];
        require(rt.data_uop_num==8 && rt.range_size==(element_width==0 ? 16 : 8),
            "partial requires actual M8 geometry, no synthetic credit");
        ctrl.lq_enq_ptr='{flag:0,value:head_value};ctrl.lq_deq_ptr=ctrl.lq_enq_ptr;
        for(int unsigned i=0;i<prefix;i++) begin
            ctrl.commit_vector_launch(0,i,ctrl.lq_enq_ptr,ctrl.sq_enq_ptr);
            data.sample_vector_allocation(0,rt.dynamic_epoch,i,i+1,1);
            require(data.route_vector_member(0,rt.dynamic_epoch,i),"partial prefix route");
        end
        require(rt.enqueued_count==prefix && rt.routed_count==prefix && !rt.initial_route_done,
            "partial constructed without full-route mutation");
        item=data.vector_ordered_issue_q[0];
        require(data.reserve_vector_issue(item,0,ctrl.lq_deq_ptr,1),"partial head reservation");
        accept_item(item,0,10);data.main_table_ready=0;
        adapter=dispatch_monitor_event_adapter::type_id::create("partial_adapter");
        require(mon.begin_flow_observation(1),"partial observer begin");
        foreach(mon.slot_valid[i]) mon.slot_valid[i]=0;mon.new_mshr_mask='0;
        allocation='{default:'0};allocation.allocation=1;allocation.slot=4;allocation.generation=1;
        allocation.allocation_sample=10;allocation.sample_seq=10;allocation.flow_budget=8;
        allocation.pdest=tr.vec_table.uop[0].pdest;
        allocation.sample_flush_epoch=rt.activation_flush_epoch;
        allocation.observation_version=memblock_sync_pkg::vector_flow_observation_version;send_raw(allocation);
        given_request(allocation,64'h80001000,0,0,15);
        sample='0;sample.allocated=1;sample.pipe_valid=0;sample.pipe_ready=1;sample.buffer_ready=0;
        sample.pdest=allocation.pdest;sample.slot=4;
        sample.held_valid=0;sample.held_ready=1;
        captured[1]='0;mon.decode_lane_blocker(sample,0,captured[0]);mon.captured_ordered_wait=1;
        internal_sample='0;internal_sample.allocated=1;internal_sample.buffer_ready=0;
        internal_sample.rob_flag=sample.rob_flag;internal_sample.rob_value=sample.rob_value;
        internal_sample.pdest=sample.pdest;internal_sample.uop_idx=sample.uop_idx;
        internal_sample.slot=sample.slot;internal_sample.inst_type=3;internal_sample.stop_state=2;
        mon.decode_ordered_internal_wait(internal_sample,0,mon.captured_ordered_internal_wait[0]);
        mon.captured_ordered_internal_wait[1]='0;
        require(!captured[0].valid && mon.captured_ordered_internal_wait[0].valid,
            "real empty held/pipeline must distinguish old blocker from internal stop2");
        mon.mshr_owner[3]='{valid:1,line_addr:48'h80001000,generation:3,allocation_sample:11};
        publish_group(15);
        memblock_sync_pkg::vector_external_a[3]='{valid:1,source:3,line_addr:48'h80001000,
            accept_sample:14,mshr_generation:3,mshr_allocation_sample:11,
            raw_version:memblock_sync_pkg::vector_flow_observation_version};
        provider=new();data.vector_external_provider=provider;
        foreach(records[i]) records[i]='0;
        records[3].valid=1;records[3].phase=MEMBLOCK_EXTERNAL_QUEUED;records[3].source=3;
        records[3].line_addr=48'h80001000;records[3].accept_sample=14;records[3].token=1126;
        records[3].source_generation=2;records[3].reset_epoch=mem_access_base_sequence::l2_response_reset_epoch;
        records[3].owner_generation=mem_access_base_sequence::dcache_owner_generation;
        miss=allocation;miss.allocation=0;miss.external_miss=1;miss.handled_by_mshr=1;
        miss.mshr_id=3;miss.mshr_generation=3;miss.mshr_allocation_sample=11;
        miss.miss_paddr=48'h80001000;miss.sample_seq=15;miss.mask=15;miss.vaddr=64'h80001000;
        send_raw(miss);
        ctrl.shadow_baseline_valid=1;ctrl.shadow_can_accept=1;ctrl.shadow_iq_recompute_hold=0;
        ctrl.shadow_lq_credit=ctrl.lq_free_count;ctrl.shadow_sq_credit=ctrl.sq_free_count;
        ctrl.shadow_lq_enq_ptr=ctrl.lq_enq_ptr;ctrl.shadow_sq_enq_ptr=ctrl.sq_enq_ptr;
        ctrl.shadow_q_valid[0]=1;ctrl.shadow_q_uid[0]=0;ctrl.shadow_q_is_load[0]=1;
        // 原shadow reset只清valid/atomic，类型payload在valid=0时允许保持；人工置valid要补全类型。
        ctrl.shadow_q_is_store[0]=0;ctrl.shadow_q_is_atomic[0]=0;
        ctrl.shadow_conserve_flow_total[0]=16;
        partial_snapshot(15,cancel_level,sq_cancel_level);
        watchdog=memblock_vector_dispatch_xaction::type_id::create("partial_watchdog");
        watchdog.scheduler=scheduler;watchdog.warn_cycles=6000;progress_errors.count=0;
        require(watchdog.ordered_partial_diagnostic_candidate(),"partial candidate rejected");
        require(!watchdog.ordered_oldest_external_wait_expected(),"old full-route proof accepted partial");
        if(prefix==7) begin
            require(watchdog.ordered_partial_sample_settled(15,baseline_control,baseline_offer),"partial fixture settled");
            baseline_key=rt.last_handled_miss_key[0];baseline_dependency=rt.external_dependencies[baseline_key];
            baseline_ok=watchdog.ordered_partial_oldest_external_wait_expected(15,baseline_control,baseline_offer);
            if(!baseline_ok) begin
                watchdog.dump_macro_wait_evidence("partial_soft_fixture_failure");
                `uvm_info("PARTIAL_SOFT_FIXTURE",$sformatf("fixture=%0d free=%0d credit=%0d head=%p enq=%p current=%p previous=%p source=%p masks=%h/%h outstanding=%0d suffix=%p",
                    partial_fixture_count,ctrl.lq_free_count,ctrl.shadow_lq_credit,ctrl.lq_deq_ptr,ctrl.lq_enq_ptr,
                    baseline_control,data.latest_ctrl_sample_snapshot,baseline_offer,
                    memblock_sync_pkg::vector_diag_merge_revoked,memblock_sync_pkg::vector_diag_mshr_revoked,
                    rt.outstanding_count,rt.uop[7]),UVM_LOW)
            end
            require(baseline_ok,$sformatf("each partial negative must start from qualifying baseline fixture=%0d",partial_fixture_count));
            // 只还原人工夹具的预绑定输入，使首次消费仍覆盖真实unbound→bound路径。
            rt.external_dependencies[baseline_key]=baseline_dependency;
        end
    endfunction
    task partial_boundary(input string message);
        int unsigned before_count;
        watchdog.observe_oldest_macro_progress();watchdog.idle_count=5999;
        before_count=progress_errors.count;
        watchdog.dispatch_sample_complete();watchdog.dispatch_finish_sample_diagnostic();
        require(watchdog.idle_count==6000 && progress_errors.count==before_count+1,message);
        watchdog.dispatch_finish_sample_diagnostic();
        require(watchdog.idle_count==6000 && progress_errors.count==before_count+1,"partial duplicate finish counted twice");
    endtask
    // 抽象职责：检验部分入队正反例、真实原计龄边界和同拍producer顺序；不计正式回归轮次。
    task test_partial_wait();
        memblock_sync_pkg::dispatch_raw_cancel_snapshot_t control;
        memblock_sync_pkg::dispatch_lsq_source_offer_t offer;
        memblock_vector_external_dependency_t dependency;
        memblock_sync_pkg::dispatch_raw_vec_flow_t completed_flow;
        memblock_lq_map_key_t owner_key;
        vector_partial_expected_fatal fatal_errors;
        string key;
        process diagnostic_process;
        string diagnostic_randstate;
        bit saved_enq_rand,config_allowed;
        int unsigned saved_enq_fixed,saved_enq_zero,saved_enq_middle,saved_enq_max;
        int unsigned before_count;
        // 软件独立夹具模拟真实回归的随机入队配置；最后恢复，不改标量默认和实际采样逻辑。
        saved_enq_rand=seq_csr_common::enq_per_cycle_rand_en;saved_enq_fixed=seq_csr_common::enq_per_cycle;
        saved_enq_zero=seq_csr_common::enq_per_cycle_zero_weight;
        saved_enq_middle=seq_csr_common::enq_per_cycle_effective_middle_weight;
        saved_enq_max=seq_csr_common::enq_per_cycle_max_weight;
        seq_csr_common::enq_per_cycle_rand_en=1;
        seq_csr_common::enq_per_cycle_zero_weight=1;
        seq_csr_common::enq_per_cycle_effective_middle_weight=98;
        seq_csr_common::enq_per_cycle_max_weight=1;
        for(int unsigned cancel_mode=0;cancel_mode<3;cancel_mode++) begin
            partial_fixture(7,37,cancel_mode ? 16 : 0,cancel_mode==2 ? 16 : 0);
            require(watchdog.ordered_partial_sample_settled(15,control,offer),"partial publication rejected");
            require(watchdog.ordered_partial_oldest_external_wait_expected(15,control,offer),"partial full proof rejected");
            watchdog.observe_oldest_macro_progress();watchdog.idle_count=5999;
            diagnostic_process=process::self();diagnostic_randstate=diagnostic_process.get_randstate();
            watchdog.dispatch_sample_complete();
            require(watchdog.partial_diagnostic_pending && !watchdog.scalar_diagnostic_pending &&
                watchdog.idle_count==5999,"partial drive-before-diagnostic registration");
            watchdog.dispatch_finish_sample_diagnostic();
            require(diagnostic_process.get_randstate()==diagnostic_randstate,
                "partial successful diagnostic changed caller random state");
            require(watchdog.idle_count==5999 && watchdog.partial_diagnostic_holds==1 &&
                !watchdog.partial_diagnostic_pending && progress_errors.count==0,"held cancel legal WAIT changed age");
        end
        // 每一步递增sample，并重新发布全部只读producer，不能反复使用同一拍充当7000拍。
        for(int unsigned i=0;i<7000;i++) begin
            partial_snapshot(16+i,16);watchdog.dispatch_sample_complete();
            watchdog.dispatch_finish_sample_diagnostic();
            require(watchdog.idle_count==5999 && progress_errors.count==0 &&
                !watchdog.partial_diagnostic_pending,"partial continuous wait changed age");
        end
        require(rt.written_back_count==0 && rt.released_count==0 && rt.completed_load_flow_count==0 &&
            rt.enqueued_count==7 && rt.uop[7].allocation_valid==0,"partial WAIT invented progress");
        records[3].phase=MEMBLOCK_EXTERNAL_DRIVEN;response_snapshot();partial_boundary("partial DRIVEN bypassed6000");
        partial_fixture();watchdog.observe_oldest_macro_progress();watchdog.idle_count=0;
        memblock_sync_pkg::lsq_source_offer_q[$].fire_mask=1;
        diagnostic_process=process::self();diagnostic_randstate=diagnostic_process.get_randstate();
        watchdog.dispatch_sample_complete();watchdog.dispatch_finish_sample_diagnostic();
        require(watchdog.idle_count==1 && diagnostic_process.get_randstate()==diagnostic_randstate,
            "partial rejected diagnostic changed caller random state");
        // 每项只破坏一条独立证据；原6000仍报错，finish重入不能重复加龄。
        for(int unsigned mode=0;mode<84;mode++) begin
            partial_fixture();key=rt.last_handled_miss_key[0];dependency=rt.external_dependencies[key];
            owner_key=rob_order_util::lq_to_map_key(ctrl.lq_deq_ptr);
            case(mode)
                0:data.latest_ctrl_sample_valid=0;
                1:data.latest_ctrl_sample_snapshot.sample_seq--;
                2:data.latest_ctrl_sample_snapshot.control_reset_epoch++;
                3:memblock_sync_pkg::raw_cancel_snapshot_q[$].lq_cancel_count++;
                4:memblock_sync_pkg::raw_cancel_snapshot_q[$].sq_cancel_count++;
                5:memblock_sync_pkg::raw_cancel_snapshot_q[$].lq_deq_count=1;
                6:memblock_sync_pkg::raw_cancel_snapshot_q[$].sq_deq_count=1;
                7:memblock_sync_pkg::raw_cancel_snapshot_q.delete();
                8:memblock_sync_pkg::raw_cancel_snapshot_q[$].sample_seq--;
                9:memblock_sync_pkg::raw_cancel_snapshot_q[$].sample_seq++;
                10:memblock_sync_pkg::raw_cancel_snapshot_q[$].control_reset_epoch++;
                11:memblock_sync_pkg::raw_cancel_snapshot_q[$].backend_done=0;
                12:memblock_sync_pkg::raw_cancel_snapshot_q[$].complete=0;
                13:memblock_sync_pkg::lsq_source_offer_q.delete();
                14:memblock_sync_pkg::lsq_source_offer_q[$].launch_sample_seq--;
                15:memblock_sync_pkg::lsq_source_offer_q[$].target_sample_seq++;
                16:memblock_sync_pkg::lsq_source_offer_q[$].dut_sample_seq--;
                17:memblock_sync_pkg::lsq_source_offer_q[$].control_reset_epoch++;
                18:memblock_sync_pkg::lsq_source_offer_q[$].need_alloc_nonzero=1;
                19:memblock_sync_pkg::lsq_source_offer_q[$].fire_mask=1;
                20:memblock_sync_pkg::lsq_source_offer_q[$].lq_alloc=8;
                21:memblock_sync_pkg::lsq_source_offer_q[$].sq_alloc=8;
                22:ctrl.shadow_last_sample_seq--;
                23:ctrl.shadow_control_reset_epoch++;
                24:ctrl.shadow_baseline_valid=0;
                25:ctrl.shadow_can_accept=0;
                26:ctrl.shadow_iq_recompute_hold=1;
                27:ctrl.shadow_source_offer_valid=1;
                28:ctrl.shadow_lq_enq_ptr.value++;
                29:ctrl.shadow_sq_enq_ptr.value++;
                30:ctrl.shadow_q_uid[0]=1;
                31:ctrl.shadow_q_is_load[0]=0;
                32:ctrl.shadow_q_is_store[0]=1;
                33:ctrl.shadow_q_is_atomic[0]=1;
                34:ctrl.shadow_q_valid[1]=1;
                35:ctrl.shadow_d_valid[0]=1;
                36:ctrl.shadow_r_valid[0]=1;
                37:ctrl.shadow_conserve_flow_total[0]=15;
                38:ctrl.shadow_lq_credit=17;
                39:ctrl.shadow_lq_credit=7;
                40:ctrl.lq_free_count++;
                41:ctrl.shadow_t1_redirect=1;
                42:ctrl.shadow_t2_redirect=1;
                43:ctrl.shadow_t3_update=1;
                44:data.flush_in_progress=1;
                45:data.active_redirect.valid=1;
                46:data.redirect_deleted_owner_window_active=1;
                47:data.lsq_sequence_pending_sample=1;
                48:data.lsq_sequence_atomic_token_pending=1;
                49:rt.uop[7].allocation_valid=1;
                50:rt.uop[7].allocation_sampled=1;
                51:rt.uop[7].initial_routed=1;
                52:rt.uop[7].fire_count=1;
                53:rt.uop[7].written_back=1;
                54:rt.uop[7].released_mask=1;
                55:rt.load_flow_budget_valid[7]=1;
                56:rt.external_key_count[7]=1;
                57:rt.uop[0].written_back=1;
                58:rt.uop[0].released_mask=1;
                59:rt.uop[1].fire_count=1;
                60:rt.uop[1].send_reserved=1;
                61:rt.uop[1].issue_pending=0;
                62:rt.routed_count--;
                63:data.vec_range_owner_by_lq[owner_key].offset++;
                64:data.vec_range_owner_by_lq[owner_key].dynamic_epoch++;
                65:data.vec_range_owner_by_lq[owner_key].vuopIdx++;
                66:ctrl.lq_deq_ptr.value++;
                67:rt.external_dependencies.delete();
                68:begin dependency.miss.uop_idx=1;rt.external_dependencies[key]=dependency;end
                69:begin rt.external_dependencies["extra"]=dependency;end
                70:rt.last_handled_miss_key[0]="unknown";
                71:rt.external_completed_count[0]=1;
                72:rt.external_diagnostic_invalid[0]=1;
                73:memblock_sync_pkg::vector_ordered_internal_wait[0].valid=0;
                74:memblock_sync_pkg::vector_ordered_internal_wait[0].generation++;
                75:memblock_sync_pkg::vector_merge_validity[4].valid=0;
                76:memblock_sync_pkg::vector_mshr_validity[3].generation++;
                77:memblock_sync_pkg::vector_diag_merge_revoked[4]=1;
                78:memblock_sync_pkg::vector_diag_mshr_revoked[3]=1;
                79:records[3].phase=MEMBLOCK_EXTERNAL_UNKNOWN;
                80:records[3].token=0;
                81:provider.invalidate(this);
                82:memblock_sync_pkg::vector_external_capture_valid=0;
                83:data.vector_external_provider=null;
            endcase
            if(!(mode inside {81,83})) response_snapshot();
            partial_boundary($sformatf("partial invalid mode%0d bypassed6000",mode));
        end
        partial_fixture(6);partial_boundary("short prefix free>16 gained partial proof");
        partial_fixture(7,0);
        require(watchdog.ordered_partial_sample_settled(15,control,offer) &&
            watchdog.ordered_partial_oldest_external_wait_expected(15,control,offer),
            "partial nonwrapping continuous prefix rejected");
        // 实际E8/M8、4×16已占64/free8，下一range16被前置容量挡住，不能借保守16诊断通过。
        partial_fixture(4,37,16,0,0);partial_boundary("range16 real capacity block gained partial proof");
        partial_fixture();response_snapshot(1);partial_boundary("partial unhealthy provider bypassed6000");
        partial_fixture();require(watchdog.ordered_partial_sample_settled(15,control,offer),"partial bind snapshot");
        require(watchdog.ordered_partial_oldest_external_wait_expected(15,control,offer),"partial binding failed");
        records[3].token++;response_snapshot();partial_boundary("partial bound token switched");
        // 全量入队后退出partial，交回原full-route证明；新证明不能覆盖其它类型。
        partial_fixture();ctrl.commit_vector_launch(0,7,ctrl.lq_enq_ptr,ctrl.sq_enq_ptr);
        data.sample_vector_allocation(0,rt.dynamic_epoch,7,12,1);require(data.route_vector_member(0,0,7),"partial full-route handoff");
        require(!watchdog.ordered_partial_diagnostic_candidate(),"full-route remained partial candidate");
        // 无held时只要求退出partial；另提供旧held合同输入，验证原充分证明仍可独立使用。
        sample.pipe_valid=1;sample.pipe_ready=0;sample.held_valid=1;sample.held_ready=0;
        mon.decode_lane_blocker(sample,0,captured[0]);publish_group(15);response_snapshot();
        require(watchdog.ordered_oldest_external_wait_expected(),"partial did not hand back to full-route");
        partial_fixture();completed_flow=miss;completed_flow.external_miss=0;completed_flow.sample_seq=16;
        watchdog.observe_oldest_macro_progress();watchdog.idle_count=5999;
        send_raw(completed_flow);partial_snapshot(16);watchdog.dispatch_sample_complete();
        require(watchdog.idle_count==0 && !watchdog.partial_diagnostic_pending,"real FLOW failed to clear old age");
        // 第0/31/32轮发布，以及第33轮仍未发布的拒绝；同时变换producer到达顺序。
        for(int unsigned producer_kind=0;producer_kind<6;producer_kind++)
        for(int unsigned mode=0;mode<4;mode++) begin
            int unsigned rounds;
            partial_fixture();watchdog.observe_oldest_macro_progress();watchdog.idle_count=5999;
            watchdog.dispatch_sample_complete();
            rounds=mode==0 ? 0 : (mode==1 ? 31 : (mode==2 ? 32 : 33));
            control=memblock_sync_pkg::raw_cancel_snapshot_q[$];offer=memblock_sync_pkg::lsq_source_offer_q[$];
            case(producer_kind)
                0:memblock_sync_pkg::raw_cancel_snapshot_q.delete();
                1:memblock_sync_pkg::lsq_source_offer_q.delete();
                2:provider.invalidate(this);
                3:memblock_sync_pkg::vector_external_capture_valid=0;
                4:memblock_sync_pkg::vector_diag_freeze_valid=0;
                5:begin memblock_sync_pkg::raw_cancel_snapshot_q.delete();memblock_sync_pkg::lsq_source_offer_q.delete();end
            endcase
            before_count=progress_errors.count;
            fork
                begin
                    // producer在NBA后同轮Active中完整发布；不把第二份留到诊断#0之后。
                    repeat(rounds) uvm_wait_for_nba_region();
                    case(producer_kind)
                        0:memblock_sync_pkg::raw_cancel_snapshot_q.push_back(control);
                        1:memblock_sync_pkg::lsq_source_offer_q.push_back(offer);
                        2:response_snapshot();
                        3:publish_group(15);
                        4:memblock_sync_pkg::record_normal_wait_freeze();
                        5:begin
                            if(mode%2) begin
                                memblock_sync_pkg::lsq_source_offer_q.push_back(offer);
                                memblock_sync_pkg::raw_cancel_snapshot_q.push_back(control);
                            end else begin
                                memblock_sync_pkg::raw_cancel_snapshot_q.push_back(control);
                                memblock_sync_pkg::lsq_source_offer_q.push_back(offer);
                            end
                        end
                    endcase
                end
                begin
                    process finish_process;
                    string finish_randstate;
                    int unsigned errors_before_finish;
                    finish_process=process::self();finish_randstate=finish_process.get_randstate();
                    errors_before_finish=progress_errors.count;
                    watchdog.dispatch_finish_sample_diagnostic();
                    // 父级fork本来会消耗父随机态；只测真实调用本身，错误报告不是正常驱动路径。
                    if(progress_errors.count==errors_before_finish)
                        require(finish_process.get_randstate()==finish_randstate,
                            "partial deferred producer wait changed caller random state");
                end
            join
            if(mode<3) require(watchdog.idle_count==5999 && progress_errors.count==before_count,
                $sformatf("partial producer%0d round%0d rejected",producer_kind,rounds));
            else require(watchdog.idle_count==6000 && progress_errors.count==before_count+1,
                "partial producer beyond32 bypassed6000");
        end
        partial_fixture();watchdog.observe_oldest_macro_progress();watchdog.dispatch_sample_complete();
        fatal_errors=new();uvm_report_cb::add(null,fatal_errors);
        fatal_errors.expected_id="VEC_MAB_DIAGNOSTIC";fatal_errors.expected=1;
        watchdog.dispatch_sample_complete();require(fatal_errors.expected==0,"partial pending reentry missed");
        watchdog.scalar_diagnostic_pending=1;fatal_errors.expected_id="VEC_PARTIAL_DIAGNOSTIC";fatal_errors.expected=1;
        watchdog.dispatch_finish_sample_diagnostic();require(fatal_errors.expected==0,"partial/scalar overlap missed");
        watchdog.scalar_diagnostic_pending=0;uvm_report_cb::delete(null,fatal_errors);
        // 新宏诊断不会授予另一条lane等待资格，原5000边界必须独立有效。
        partial_fixture();held=watchdog;held.memblock_dispatch_ready_timeout=5000;
        held.occupied[1]=1;held.item_by_lane[1]='{uid:0,dynamic_epoch:0,vuopIdx:1,kind:MEMBLOCK_VEC_ISSUE_DATA,replay_seq:0};
        tick=15;expect_boundary("partial macro hid other lane5000");
        test_ordered_internal_wait_receipt();
        test_normal_head_member_wait();
        test_global_head_flow_progress();
        test_normal_mixed_mab_wait();
        test_normal_serial_mab_wait();
        for(int unsigned mode=0;mode<6;mode++) begin
            partial_fixture();
            seq_csr_common::enq_per_cycle_rand_en=(mode>=2);
            seq_csr_common::enq_per_cycle=mode==1 ? 0 : 4;
            seq_csr_common::enq_per_cycle_zero_weight=mode==5 ? 1 : 0;
            seq_csr_common::enq_per_cycle_effective_middle_weight=(mode==2 || mode==4) ? 98 : 0;
            seq_csr_common::enq_per_cycle_max_weight=(mode==2 || mode==3) ? 1 : 0;
            config_allowed=!(mode inside {1,5});
            diagnostic_process=process::self();diagnostic_randstate=diagnostic_process.get_randstate();
            require(seq_csr_common::enq_config_allows_nonzero()==config_allowed &&
                diagnostic_process.get_randstate()==diagnostic_randstate,
                $sformatf("pure enqueue config mode%0d changed RNG or meaning",mode));
            if(config_allowed) begin
                watchdog.observe_oldest_macro_progress();watchdog.idle_count=5999;
                watchdog.dispatch_sample_complete();watchdog.dispatch_finish_sample_diagnostic();
                require(watchdog.idle_count==5999 && diagnostic_process.get_randstate()==diagnostic_randstate,
                    $sformatf("enqueue config mode%0d changed diagnostic RNG/age",mode));
            end else partial_boundary($sformatf("enqueue config mode%0d disabled admission bypassed6000",mode));
            // 下一夹具先从有效配置开始，避免将上一个纯ZERO负例带进阳性基线。
            seq_csr_common::enq_per_cycle_rand_en=1;seq_csr_common::enq_per_cycle=4;
            seq_csr_common::enq_per_cycle_zero_weight=1;
            seq_csr_common::enq_per_cycle_effective_middle_weight=98;seq_csr_common::enq_per_cycle_max_weight=1;
        end
        seq_csr_common::enq_per_cycle_rand_en=saved_enq_rand;seq_csr_common::enq_per_cycle=saved_enq_fixed;
        seq_csr_common::enq_per_cycle_zero_weight=saved_enq_zero;
        seq_csr_common::enq_per_cycle_effective_middle_weight=saved_enq_middle;
        seq_csr_common::enq_per_cycle_max_weight=saved_enq_max;
    endtask
    // 在真实RAND_EN1配置内，用正式decoder/publisher/revoker检查空入口内部等待合同。
    task test_ordered_internal_wait_receipt();
        vector_merge_observer_pkg::vector_merge_observer_monitor::ordered_internal_sample_t probe;
        memblock_sync_pkg::vector_ordered_internal_wait_t receipt;
        memblock_sync_pkg::dispatch_raw_cancel_snapshot_t control;
        memblock_sync_pkg::dispatch_lsq_source_offer_t offer;
        process diagnostic_process;
        string diagnostic_randstate;
        bit canceled;
        require(seq_csr_common::enq_per_cycle_rand_en,"internal suite must retain real RAND_EN1");
        partial_fixture();
        require(!memblock_sync_pkg::vector_lane_blocker[0].valid &&
            !memblock_sync_pkg::vector_lane_ordered_wait[0] &&
            memblock_sync_pkg::vector_ordered_internal_wait[0].valid,
            "empty upstream/pipeline incorrectly required held blocker");
        watchdog.observe_oldest_macro_progress();watchdog.idle_count=5999;
        diagnostic_process=process::self();diagnostic_randstate=diagnostic_process.get_randstate();
        watchdog.dispatch_sample_complete();watchdog.dispatch_finish_sample_diagnostic();
        require(watchdog.idle_count==5999 && progress_errors.count==0 &&
            diagnostic_process.get_randstate()==diagnostic_randstate,
            "empty upstream internal WAIT changed age or RNG");
        // 旧held合同有效时，两类摘要并存，旧decoder不因新凭据改变结果。
        partial_fixture();sample.pipe_valid=1;sample.pipe_ready=0;sample.held_valid=1;sample.held_ready=0;
        mon.decode_lane_blocker(sample,0,captured[0]);publish_group(15);response_snapshot();
        require(memblock_sync_pkg::vector_lane_blocker[0].valid &&
            memblock_sync_pkg::vector_ordered_internal_wait[0].valid,
            "independent receipt changed legacy held decoder");
        for(int unsigned mode=0;mode<23;mode++) begin
            partial_fixture();probe=internal_sample;canceled=0;
            case(mode)
                0:probe.allocated='x;
                1:probe.buffer_ready='x;
                2:probe.rob_flag='x;
                3:probe.rob_value='x;
                4:probe.pdest='x;
                5:probe.uop_idx='x;
                6:probe.slot='x;
                7:probe.inst_type='x;
                8:probe.stop_state='x;
                9:probe.allocated=0;
                10:probe.buffer_ready=1;
                11:probe.inst_type=1;
                12:probe.stop_state=0;
                13:probe.stop_state=1;
                14:probe.stop_state=3;
                15:canceled=1;
                16:mon.slot_valid[4]=0;
                17:mon.slot_owner[4].rob_flag^=1;
                18:mon.slot_owner[4].rob_value++;
                19:mon.slot_owner[4].pdest++;
                20:mon.slot_owner[4].uop_idx++;
                21:mon.slot_owner[4].observation_version++;
                22:probe.slot=5;
            endcase
            mon.decode_ordered_internal_wait(probe,canceled,receipt);
            require(!receipt.valid,$sformatf("internal decoder invalid mode%0d accepted",mode));
            mon.captured_ordered_internal_wait[0]=receipt;
            mon.revoke_changed_ordered_internal_wait(mon.captured_ordered_internal_wait);
            require(!memblock_sync_pkg::vector_ordered_internal_wait[0].valid,
                "internal invalid freeze retained old public receipt before anchor");
            partial_boundary($sformatf("internal decoder invalid mode%0d bypassed6000",mode));
        end
        for(int unsigned mode=0;mode<11;mode++) begin
            partial_fixture();
            case(mode)
                0:memblock_sync_pkg::vector_ordered_internal_wait[0].sample_seq--;
                1:memblock_sync_pkg::vector_ordered_internal_wait[0].sample_seq++;
                2:memblock_sync_pkg::vector_ordered_internal_wait[0].raw_version++;
                3:memblock_sync_pkg::vector_ordered_internal_wait[0].rob_flag^=1;
                4:memblock_sync_pkg::vector_ordered_internal_wait[0].rob_value++;
                5:memblock_sync_pkg::vector_ordered_internal_wait[0].uop_idx++;
                6:memblock_sync_pkg::vector_ordered_internal_wait[0].pdest++;
                7:memblock_sync_pkg::vector_ordered_internal_wait[0].slot=5;
                8:memblock_sync_pkg::vector_ordered_internal_wait[0].generation++;
                9:memblock_sync_pkg::vector_ordered_internal_wait[0].allocation_sample++;
                10:memblock_sync_pkg::vector_ordered_internal_wait[0].valid=0;
            endcase
            partial_boundary($sformatf("internal receipt invalid mode%0d bypassed6000",mode));
        end
        partial_fixture();mon.slot_owner[4].generation++;
        mon.decode_ordered_internal_wait(internal_sample,0,mon.captured_ordered_internal_wait[0]);
        require(mon.captured_ordered_internal_wait[0].valid,"new frozen owner failed decoder");
        mon.revoke_changed_ordered_internal_wait(mon.captured_ordered_internal_wait);
        require(!memblock_sync_pkg::vector_ordered_internal_wait[0].valid,
            "changed valid owner retained old public receipt before anchor");
        mon.publish_ordered_internal_wait(mon.captured_ordered_internal_wait,15);
        require(!memblock_sync_pkg::vector_ordered_internal_wait[0].valid,
            "new frozen owner borrowed unmatched formal Merge generation");
        partial_boundary("changed internal owner bypassed6000");
        partial_fixture();mon.revoke_lane_blockers_for_allocation(4);
        require(!memblock_sync_pkg::vector_ordered_internal_wait[0].valid,
            "new allocation failed immediate internal receipt revocation");
        partial_boundary("new allocation retained partial receipt");
        partial_fixture();memblock_sync_pkg::vector_merge_validity[4].generation++;
        mon.publish_ordered_internal_wait(mon.captured_ordered_internal_wait,15);
        require(!memblock_sync_pkg::vector_ordered_internal_wait[0].valid,
            "freeze-to-publish owner change retained internal receipt");
        partial_boundary("publish owner mismatch bypassed6000");
        partial_fixture();memblock_sync_pkg::vector_flow_observation_version++;
        memblock_sync_pkg::invalidate_vector_external_observation();
        mon.publish_ordered_internal_wait(mon.captured_ordered_internal_wait,15);
        require(!memblock_sync_pkg::vector_ordered_internal_wait[0].valid,
            "raw clear resurrected frozen internal receipt");
        require(mon.begin_flow_observation(1),"internal raw restart rejected");
        mon.decode_ordered_internal_wait(internal_sample,0,receipt);
        require(!receipt.valid,"raw restart reconstructed owner without formal ALLOC");
        partial_fixture();require(!mon.begin_flow_observation(0),"stop capture failed");
        require(!memblock_sync_pkg::vector_ordered_internal_wait[0].valid &&
            !mon.captured_ordered_internal_wait[0].valid,"stop capture retained internal receipt");
        require(mon.begin_flow_observation(1),"internal capture resume rejected");
        mon.decode_ordered_internal_wait(internal_sample,0,receipt);
        require(!receipt.valid,"capture resume reconstructed owner without formal ALLOC");
        partial_fixture();
        require(watchdog.ordered_partial_sample_settled(15,control,offer) &&
            watchdog.ordered_partial_oldest_external_wait_expected(15,control,offer),
            "fresh formal allocation failed internal receipt recovery");
        partial_fixture();memblock_sync_pkg::vector_external_capture_sample=14;
        require(!watchdog.ordered_partial_sample_settled(15,control,offer),
            "previous-sample capture falsely completed current internal publication");
        partial_boundary("previous-sample internal publication bypassed6000");
    endtask
    // 只用于新head合同：真实M8八DATA布局，最后一DATA为tail，前缀通过正式FLOW/WB/deq完成。
    // 当前head前的成员已完整释放；后继跨下一cacheline的MISS保留pre-A，不冒充QUEUED。
    task normal_head_member_fixture(input bit wrapped=0,input int unsigned head_idx=0,
        input int hit_member=-1,input int unsigned held_lane=0);
        main_control_transaction tr,other;
        memblock_vec_issue_item_t item;
        memblock_vec_runtime_event_t ev;
        memblock_sync_pkg::dispatch_raw_vec_flow_t raw;
        bit [63:0] address_base;
        reset_fixture();
        if(wrapped) begin
            ctrl.lq_enq_ptr='{flag:0,value:(`MEMBLOCK_DUT_LQ_SIZE-4)};
            ctrl.lq_deq_ptr=ctrl.lq_enq_ptr;
        end
        address_base=seq_csr_common::get_main_vaddr_base()+4096;
        tr=directed_vector(0,MEMBLOCK_VEC_FORM_NORMAL,MEMBLOCK_VEC_MODE_UNIT_STRIDE,
            2,2,3,28,address_base+6,4);
        tr.robIdx_flag=0;tr.robIdx_value=0;data.set_main_transaction(0,tr);
        void'(data.init_vector_status_for_uid(0));complete_fixture_main_table();
        require(data.activate_vector_uid(0),"normal head activation");route_members(0);
        rt=data.vec_runtime_table[0];
        require(rt.data_uop_num==8 && !rt.is_ordered && !rt.is_fof && head_idx<7,
            "normal head requires real eight-DATA layout");
        for(int unsigned i=0;i<rt.data_uop_num;i++) begin
            item=data.vector_unordered_issue_q[0];
            require(data.reserve_vector_issue(item,0,ctrl.lq_deq_ptr,1),"normal head DATA reservation");
            accept_item(item,0,10);
        end
        adapter=dispatch_monitor_event_adapter::type_id::create("normal_head_adapter");
        require(mon.begin_flow_observation(1),"normal head capture begin");
        foreach(mon.slot_valid[i]) mon.slot_valid[i]=0;
        mon.new_mshr_mask='0;mon.captured_ordered_wait='0;captured[0]='0;captured[1]='0;
        mon.mshr_owner[3]='{valid:1,line_addr:48'h80001000,generation:3,allocation_sample:11};
        mon.mshr_owner[5]='{valid:1,line_addr:48'h80001040,generation:9,allocation_sample:11};
        for(int unsigned i=0;i<rt.data_uop_num;i++) begin
            raw='{default:'0};raw.allocation=1;raw.slot=4+i;raw.generation=1;
            raw.allocation_sample=10;raw.sample_seq=10;raw.uop_idx=7'(i);
            raw.flow_budget=i==7 ? 0 : 2;raw.pdest=tr.vec_table.uop[i].pdest;
            raw.sample_flush_epoch=rt.activation_flush_epoch;
            raw.observation_version=memblock_sync_pkg::vector_flow_observation_version;send_raw(raw);
            if(i!=7) for(int unsigned input_idx=0;input_idx<2;input_idx++)
                given_request(raw,address_base+i*16+input_idx*16,8'(i*2+input_idx),8'(input_idx),
                    input_idx==0 ? 16'hffc0 : 16'h003f,6);
            if(i!=7) for(int unsigned j=0;j<2;j++) begin
                raw.allocation=0;raw.sample_seq=15;raw.vaddr=address_base+i*16+j*16;
                raw.mask=j==0 ? 16'hffc0 : 16'h003f;raw.reg_offset=6;
                raw.elem_idx=8'(i*2+j);raw.elem_inside=8'(j);
                raw.miss_paddr=raw.vaddr[47:0];
                raw.mshr_id=(raw.vaddr[47:6]==(48'h80001000>>6)) ? 3 : 5;
                raw.mshr_generation=raw.mshr_id==3 ? 3 : 9;raw.mshr_allocation_sample=11;
                raw.external_miss=!(i<head_idx || (int'(i)==hit_member && j==0));
                raw.handled_by_mshr=raw.external_miss;send_raw(raw);
                if(i==head_idx && j==1) miss=raw;
            end
            if(i<head_idx || i==7) begin
                ev=event_for(MEMBLOCK_VEC_WRITEBACK,0,i);ev.lq_start=rt.uop[i].lq_start;
                require(data.apply_vector_runtime_event(ev)==MEMBLOCK_VEC_APPLIED,"normal head prefix/tail WB");
            end
        end
        for(int unsigned i=0;i<head_idx;i++) begin
            for(int unsigned offset=0;offset<rt.range_size;offset++)
                ctrl.settle_vector_entry(0,ctrl.advance_lq_key(rt.uop[i].lq_start,offset),'0);
            ctrl.release_lq(rt.range_size);
        end
        other=install(1);route_members(1);data.main_table_ready=0;
        item=data.vector_unordered_issue_q[0];
        require(item.uid==1 && data.reserve_vector_issue(item,held_lane,ctrl.lq_deq_ptr,1),"normal head held reservation");
        watchdog=memblock_vector_dispatch_xaction::type_id::create("normal_head_watchdog");
        watchdog.scheduler=scheduler;watchdog.warn_cycles=6000;
        watchdog.item_by_lane[held_lane]=item;watchdog.occupied[held_lane]=1;
        watchdog.memblock_dispatch_ready_timeout=5000;held=watchdog;progress_errors.count=0;errors.expected=0;
        memblock_sync_pkg::dut_sample_seq=15;publish_group(15);
        memblock_sync_pkg::vector_external_a[3]='{valid:1,source:3,line_addr:48'h80001000,
            accept_sample:14,mshr_generation:3,mshr_allocation_sample:11,
            raw_version:memblock_sync_pkg::vector_flow_observation_version};
        memblock_sync_pkg::vector_external_a[5]='0;
        pressure_sample='0;pressure_sample.pipe_ready=1;pressure_sample.threshold_valid=1;
        pressure_sample.head_uop_idx=7'(head_idx);pressure_sample.held_valid=1;
        pressure_sample.held_rob_value=1;pressure_sample.held_fuop=other.fuOpType;
        pressure_capture[0]='0;pressure_capture[1]='0;
        mon.decode_lane_merge_pressure(pressure_sample,0,pressure_capture[held_lane]);
        require(pressure_capture[held_lane].valid,"normal head real threshold pressure");
        mon.publish_lane_merge_pressure(pressure_capture,15);memblock_sync_pkg::record_normal_wait_freeze();
        provider=new();data.vector_external_provider=provider;foreach(records[i]) records[i]='0;
        records[3].valid=1;records[3].phase=MEMBLOCK_EXTERNAL_QUEUED;
        records[3].source=3;records[3].line_addr=48'h80001000;records[3].accept_sample=14;
        records[3].token=1126;records[3].source_generation=2;
        records[3].reset_epoch=mem_access_base_sequence::l2_response_reset_epoch;
        records[3].owner_generation=mem_access_base_sequence::dcache_owner_generation;
        response_snapshot();
        require(!watchdog.normal_lq_head_external_wait_expected(),"old full-macro proof hid pre-A suffix");
        require(watchdog.normal_head_member_external_wait_expected()==(head_idx<3),
            "head-only QUEUED/pre-A qualification differs from actual head");
        begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end
    endtask
    // 抽象职责：软件夹具保持真实global threshold链，但不给外部QUEUED等待证明。
    // 构造仍走正式分配/发射/observer/adapter入口，诊断不能借用其它lane或响应活动。
    task global_head_progress_fixture(input int unsigned lane=0,input bit wrapped=0);
        // 人工负例会污染诊断位，新夹具必须显式清除，不依赖上一场景收尾。
        memblock_sync_pkg::vector_diag_merge_revoked='0;memblock_sync_pkg::vector_diag_mshr_revoked='0;
        normal_head_member_fixture(wrapped,0,-1,lane);
        foreach(records[i]) records[i]='0;
        response_snapshot();memblock_sync_pkg::vector_external_a[3]='0;
        require(rt.load_flow_completed[0]==0 && !watchdog.lane_global_merge_external_wait(lane,15),
            "global fixture requires no completed FLOW or external WAIT");
        require(!watchdog.dispatch_lane_blocker_external_wait(lane,15) &&
            !data.flush_in_progress && !data.active_redirect.valid &&
            !data.is_global_stop_prepare_requested() && !data.is_global_stop_requested() &&
            !data.redirect_deleted_owner_window_active,"global fixture retained old WAIT/recovery state");
    endtask
    function void global_head_progress_publish(input longint unsigned at_sample);
        memblock_sync_pkg::dut_sample_seq=at_sample;publish_group(at_sample);response_snapshot();
        mon.publish_lane_merge_pressure(pressure_capture,at_sample);memblock_sync_pkg::record_normal_wait_freeze();
    endfunction
    // 人工反馈的访问字段独立给定，与normal_head_member_fixture给出的输入请求一致。
    function void global_head_progress_flow(input longint unsigned at_sample,input int unsigned idx=0,
        input int unsigned element=0,input bit consume=1);
        memblock_sync_pkg::dispatch_raw_vec_flow_t raw;
        raw=rt.load_flow_allocation[idx].allocation;raw.allocation=0;raw.sample_seq=at_sample;
        raw.vaddr=seq_csr_common::get_main_vaddr_base()+4096+idx*16+element*16;
        raw.elem_idx=8'(idx*2+element);raw.elem_inside=8'(element);
        raw.mask=element==0 ? 16'hffc0 : 16'h003f;raw.reg_offset=6;
        send_raw(raw,consume);
    endfunction
    // 抽象职责：通过正式FLOW和真实driver计龄，验证新来源只归功于同代head的新完成。
    task test_global_head_flow_progress();
        memblock_vec_issue_item_t item;
        main_control_transaction other;
        memblock_lq_map_key_t owner_key;
        memblock_sync_pkg::dispatch_raw_vec_flow_t raw;
        bit progress;
        process diagnostic_process;
        string diagnostic_randstate;
        int unsigned completed_before,wb_before,released_before;
        for(int unsigned lane=0;lane<2;lane++) begin
            global_head_progress_fixture(lane,lane==1);
            require(!watchdog.dispatch_lane_blocker_progress(lane,1,15) &&
                watchdog.lane_global_progress_baseline[lane].valid,
                "first no-FLOW global observation must only establish baseline");
            global_head_progress_flow(16);global_head_progress_publish(16);
            completed_before=rt.completed_load_flow_count;wb_before=rt.written_back_count;released_before=rt.released_count;
            diagnostic_process=process::self();diagnostic_randstate=diagnostic_process.get_randstate();
            age=4999;settle(1,lane);
            require(age==0 && watchdog.lane_global_blocker_renewals[lane]==1 &&
                !watchdog.lane_progress_baseline[lane].valid && !watchdog.lane_blocker_qualified[lane],
                "global head FLOW must renew once and still invalidate old local qualification");
            require(diagnostic_process.get_randstate()==diagnostic_randstate &&
                rt.completed_load_flow_count==completed_before && rt.written_back_count==wb_before &&
                rt.released_count==released_before,"diagnostic changed RNG or execution/resource facts");
            settle(1,lane);require(age==1,"global completion reused on duplicate query");
            global_head_progress_flow(16);global_head_progress_publish(17);settle(1,lane);
            require(age==2,"duplicate formal FLOW renewed global age");
            global_head_progress_flow(18,0,1);global_head_progress_publish(18);age=4999;settle(1,lane);
            require(age==0 && rt.load_flow_completed[0]==rt.load_flow_budget[0] &&
                watchdog.lane_global_blocker_renewals[lane]==2,"last FLOW at full budget was lost");
            // 原5000阈值继续生效，完成预算不能无限保持年龄。
            age=4999;errors.expected=1;settle(1,lane);
            require(age==5000 && errors.expected==0,"completed head bypassed unchanged5000 boundary");
        end
        global_head_progress_fixture();progress=watchdog.dispatch_lane_blocker_progress(0,1,15);
        global_head_progress_flow(16,0,0,0);global_head_progress_publish(16);
        require(!watchdog.dispatch_lane_blocker_progress(0,1,16),"unconsumed raw counted as head progress");
        require(watchdog.lane_global_progress_baseline[0].established_sample==15,
            "query advanced fixed global baseline sample");
        adapter.service_vector_flow_progress();global_head_progress_publish(17);
        require(watchdog.dispatch_lane_blocker_progress(0,1,17) &&
            !watchdog.dispatch_lane_blocker_progress(0,1,17),"late-settled FLOW must be claimable once");
        global_head_progress_fixture();progress=watchdog.dispatch_lane_blocker_progress(0,1,15);
        global_head_progress_flow(15);global_head_progress_publish(16);
        require(!watchdog.dispatch_lane_blocker_progress(0,1,16),"old same-sample completion renewed head age");
        global_head_progress_fixture();global_head_progress_flow(16);global_head_progress_publish(16);
        require(!watchdog.dispatch_lane_blocker_progress(0,1,16) &&
            !watchdog.dispatch_lane_blocker_progress(0,1,16),"first sight claimed earlier head FLOW");
        global_head_progress_fixture();progress=watchdog.dispatch_lane_blocker_progress(0,1,15);
        global_head_progress_flow(16,1);global_head_progress_publish(16);
        age=4999;settle();
        require(age==0,"same pressure owner sibling DATA FLOW must renew shared-capacity age");
        settle();require(age==1,"sibling DATA FLOW reused on duplicate query");
        global_head_progress_publish(17);settle();require(age==2,"sibling old FLOW reused next sample");
        age=4999;errors.expected=1;settle();
        require(age==5000 && errors.expected==0,"sibling completion bypassed original5000 boundary");
        global_head_progress_fixture();progress=watchdog.dispatch_lane_blocker_progress(0,1,15);
        raw=miss;raw.sample_seq=16;send_raw(raw);global_head_progress_publish(16);
        expect_boundary("handled MISS/replay request counted as completion");
        global_head_progress_fixture();progress=watchdog.dispatch_lane_blocker_progress(0,1,15);
        global_head_progress_flow(16);global_head_progress_publish(16);
        memblock_sync_pkg::vector_lane_merge_pressure[0].valid=0;
        require(!watchdog.dispatch_lane_blocker_progress(0,1,16),"invalid pressure retained progress");
        global_head_progress_publish(17);
        expect_boundary("restored pressure borrowed completion from invalid window");
        // 同一head可分别解除两个入口的因果等待，但每lane至多一次。
        global_head_progress_fixture();other=install(2);route_members(2);data.main_table_ready=0;
        item=data.vector_unordered_issue_q[$];
        require(item.uid==2 && item.vuopIdx==0 && data.vec_runtime_table[2].data_uop_num==1 &&
            data.reserve_vector_issue(item,1,ctrl.lq_deq_ptr,1),"second global held reservation");
        watchdog.item_by_lane[1]=item;watchdog.occupied[1]=1;
        pressure_sample.held_rob_value=2;pressure_sample.held_fuop=other.fuOpType;
        mon.decode_lane_merge_pressure(pressure_sample,0,pressure_capture[1]);global_head_progress_publish(15);
        for(int unsigned lane=0;lane<2;lane++)
            require(!watchdog.dispatch_lane_blocker_progress(lane,1,15),"dual first observation renewed");
        global_head_progress_flow(16);global_head_progress_publish(16);
        for(int unsigned lane=0;lane<2;lane++)
            require(watchdog.dispatch_lane_blocker_progress(lane,1,16) &&
                !watchdog.dispatch_lane_blocker_progress(lane,1,16),"same head dual lane progress lost/doubled");
        // 每个拒绝场景从有效阻塞链和一笔正式新FLOW出发，只破坏该场景的一项资格。
        for(int unsigned mode=0;mode<68;mode++) begin
            global_head_progress_fixture();progress=watchdog.dispatch_lane_blocker_progress(0,1,15);
            require(watchdog.lane_global_progress_baseline[0].valid,"negative requires valid baseline");
            global_head_progress_flow(16);global_head_progress_publish(16);
            owner_key=rob_order_util::lq_to_map_key(ctrl.lq_deq_ptr);
            case(mode)
                0:watchdog.occupied[0]=0;
                1:watchdog.item_by_lane[0].kind=MEMBLOCK_VEC_ISSUE_TAIL;
                2:watchdog.item_by_lane[0].dynamic_epoch++;
                3:watchdog.item_by_lane[0].replay_seq++;
                4:data.vec_runtime_table[1].is_store=1;
                5:data.vec_runtime_table[1].is_ordered=1;
                6:data.vec_runtime_table[1].is_fof=1;
                7:data.vec_runtime_table[1].uop[0].send_reserved=0;
                8:data.vec_runtime_table[1].uop[0].send_lane_valid=0;
                9:data.vec_runtime_table[1].uop[0].send_lane=1;
                10:data.vec_runtime_table[1].uop[0].written_back=1;
                11:data.vec_runtime_table[1].uop[0].terminal=1;
                12:data.vec_runtime_table[1].fault_count=1;
                13:data.vec_runtime_table[1].replay_pending_count=1;
                14:memblock_sync_pkg::vector_lane_merge_pressure[0].valid=0;
                15:memblock_sync_pkg::vector_lane_merge_pressure[0].sample_seq=14;
                16:memblock_sync_pkg::vector_lane_merge_pressure[0].raw_version++;
                17:memblock_sync_pkg::vector_lane_merge_pressure[0].held_rob_value++;
                18:memblock_sync_pkg::vector_lane_merge_pressure[0].held_uop_idx++;
                19:memblock_sync_pkg::vector_lane_merge_pressure[0].held_fuop++;
                20:memblock_sync_pkg::vector_lane_merge_pressure[0].head_rob_value++;
                21:memblock_sync_pkg::vector_lane_merge_pressure[0].head_uop_idx++;
                22:data.dispatch_progress.terminal_done_uid=1;
                23:rt.is_store=1;
                24:rt.is_ordered=1;
                25:rt.is_fof=1;
                26:rt.fault_count=1;
                27:rt.replay_pending_count=1;
                28:rt.initial_route_done=0;
                29:rt.enqueued_count--;
                30:rt.routed_count--;
                31:data.vec_range_owner_by_lq[owner_key].dynamic_epoch++;
                32:data.vec_range_owner_by_lq[owner_key].vuopIdx++;
                33:ctrl.lq_deq_ptr.value++;
                34:rt.uop[0].fire_count=0;
                35:rt.uop[0].issue_pending=1;
                36:rt.uop[0].send_reserved=1;
                37:rt.uop[0].written_back=1;
                38:rt.uop[0].terminal=1;
                39:rt.load_flow_allocation[0].valid=0;
                40:rt.load_flow_allocation[0].dynamic_epoch++;
                41:rt.load_flow_allocation[0].allocation.generation++;
                42:rt.load_flow_allocation[0].allocation.pdest++;
                43:rt.load_flow_allocation[0].allocation.observation_version++;
                44:memblock_sync_pkg::vector_merge_validity[4].valid=0;
                45:memblock_sync_pkg::vector_merge_validity[4].generation++;
                46:memblock_sync_pkg::vector_merge_validity[4].allocation_sample++;
                47:memblock_sync_pkg::vector_diag_merge_revoked[4]=1;
                48:rt.load_flow_budget_valid[0]=0;
                49:rt.load_flow_budget[0]=0;
                50:rt.external_diagnostic_invalid[0]=1;
                51:rt.last_completed_load_flow[0].allocation=1;
                52:rt.last_completed_load_flow[0].external_miss=1;
                53:rt.last_completed_load_flow[0].request_receipt=1;
                54:rt.last_completed_load_flow[0].invalid_observation=1;
                55:rt.last_completed_load_flow[0].generation++;
                56:rt.last_completed_load_flow[0].slot++;
                57:rt.last_completed_load_flow[0].sample_seq=15;
                58:rt.last_completed_load_flow[0].sample_seq=17;
                59:data.active_redirect.valid=1;
                60:data.flush_in_progress=1;
                61:data.global_stop_prepare_requested=1;
                62:data.global_stop_requested=1;
                63:data.redirect_deleted_owner_window_active=1;
                64:memblock_sync_pkg::vector_external_capture_valid=0;
                65:memblock_sync_pkg::vector_diag_freeze_valid=0;
                66:begin rt.dynamic_epoch++;data.get_status(0).dynamic_epoch++;end
                67:begin watchdog.item_by_lane[0].replay_seq++;data.vec_runtime_table[1].uop[0].replay_seq++;end
            endcase
            require(!watchdog.dispatch_lane_blocker_external_wait(0,16),
                $sformatf("invalid global proof%0d unexpectedly granted old WAIT",mode));
            expect_boundary($sformatf("invalid global head proof%0d bypassed5000",mode));
        end
        // 不匹配增量必须被消费；下一拍改回lastFLOW来源不能补领同一计数。
        global_head_progress_fixture();progress=watchdog.dispatch_lane_blocker_progress(0,1,15);
        global_head_progress_flow(16);global_head_progress_publish(16);raw=rt.last_completed_load_flow[0];
        rt.last_completed_load_flow[0].request_receipt=1;
        require(!watchdog.dispatch_lane_blocker_progress(0,1,16),"foreign event counted as progress");
        rt.last_completed_load_flow[0]=raw;global_head_progress_publish(17);
        expect_boundary("foreign event increment claimed after source restored");
        // 共享容量新增合同：每个兄弟DATA独立身份/去重；人工事件仍走正式adapter。
        for(int unsigned lane=0;lane<2;lane++) begin
            global_head_progress_fixture(lane,lane==1);
            progress=watchdog.dispatch_lane_blocker_progress(lane,1,15);
            global_head_progress_flow(16,1,0,0);global_head_progress_publish(16);
            require(!watchdog.dispatch_lane_blocker_progress(lane,1,16),"unsettled sibling raw renewed age");
            adapter.service_vector_flow_progress();global_head_progress_publish(17);
            age=4999;settle(1,lane);require(age==0,"late sibling FLOW lost");
            settle(1,lane);require(age==1,"late sibling FLOW doubled");
            global_head_progress_flow(18,1,1);global_head_progress_publish(18);
            settle(1,lane);require(age==0,"sibling final budget FLOW lost");
            `uvm_info("VEC_GLOBAL_MEMBER_CASE",$sformatf("late_and_last_lane%0d PASS; software-only",lane),UVM_LOW)
            for(int unsigned mode=0;mode<15;mode++) begin
                global_head_progress_fixture(lane,lane==1);
                progress=watchdog.dispatch_lane_blocker_progress(lane,1,15);
                global_head_progress_flow(16,1);global_head_progress_publish(16);
                case(mode)
                    0:rt.load_flow_allocation[1].dynamic_epoch++;
                    1:rt.load_flow_allocation[1].allocation.generation++;
                    2:rt.load_flow_allocation[1].allocation.pdest++;
                    3:rt.load_flow_allocation[1].allocation.observation_version++;
                    4:memblock_sync_pkg::vector_merge_validity[5].generation++;
                    5:memblock_sync_pkg::vector_diag_merge_revoked[5]=1;
                    6:rt.external_diagnostic_invalid[1]=1;
                    7:rt.last_completed_load_flow[1].external_miss=1;
                    8:rt.last_completed_load_flow[1].request_receipt=1;
                    9:rt.last_completed_load_flow[1].sample_seq=15;
                    10:rt.last_completed_load_flow[1].slot++;
                    11:watchdog.item_by_lane[lane].replay_seq++;
                    12:memblock_sync_pkg::vector_lane_merge_pressure[lane].head_rob_value++;
                    13:rt.load_flow_allocation[1].uid++;
                    14:rt.uop[1].fire_count=0;
                endcase
                age=4999;errors.expected=1;settle(1,lane);
                require(age==5000 && errors.expected==0,$sformatf("invalid sibling%0d bypassed5000",mode));
                `uvm_info("VEC_GLOBAL_MEMBER_CASE",$sformatf("reject_lane%0d_mode%0d PASS; software-only",lane,mode),UVM_LOW)
            end
            global_head_progress_fixture(lane,lane==1);
            global_head_progress_flow(16,1);global_head_progress_publish(16);
            require(!watchdog.dispatch_lane_blocker_progress(lane,1,16),"sibling first sight borrowed old FLOW");
            global_head_progress_publish(17);
            require(!watchdog.dispatch_lane_blocker_progress(lane,1,17),"sibling old FLOW borrowed next sample");
            `uvm_info("VEC_GLOBAL_MEMBER_CASE",$sformatf("first_sight_lane%0d PASS; software-only",lane),UVM_LOW)
        end
        `uvm_info("VEC_GLOBAL_MEMBER_SOFT_PASS","shared capacity sibling strict FLOW/dedup/identity/late/first sight/original5000 PASS; software-only",UVM_NONE)
        `uvm_info("VEC_GLOBAL_HEAD_PROGRESS_SOFT_PASS","global head FLOW contract and unchanged5000 boundaries complete",UVM_LOW)
    endtask
    // 软件输入：仅替换选中旧访问，让正式adapter记录基线后的首次handled MISS。
    // 其它旧依赖保留，验证它们不能遮住当前新访问；不驱动真实DUT。
    function void global_mshr_input(input int unsigned idx=0,input int unsigned element=0,
        input longint unsigned at_sample=17,input bit consume=1);
        memblock_sync_pkg::dispatch_raw_vec_flow_t raw;
        string key;
        raw=rt.load_flow_allocation[idx].allocation;raw.allocation=0;raw.sample_seq=at_sample;
        raw.vaddr=seq_csr_common::get_main_vaddr_base()+4096+idx*16+element*16;
        raw.elem_idx=8'(idx*2+element);raw.elem_inside=8'(element);
        raw.mask=element==0 ? 16'hffc0 : 16'h003f;raw.reg_offset=6;
        raw.external_miss=1;raw.handled_by_mshr=1;raw.mshr_id=3;
        raw.mshr_generation=3;raw.mshr_allocation_sample=11;raw.miss_paddr=raw.vaddr[47:0];
        key=$sformatf("%0d:%0h:%0h:%0h:%0h:%0h",idx,raw.vaddr,raw.elem_idx,
            raw.elem_inside,raw.mask,raw.reg_offset);
        if(rt.external_dependencies.exists(key)) begin
            rt.external_dependencies.delete(key);rt.external_key_count[idx]--;
        end
        send_raw(raw,consume);miss=raw;
    endfunction
    task global_mshr_fixture(input int unsigned lane=0,input int unsigned idx=0,
        input bit consume=1);
        global_head_progress_fixture(lane,lane==1);
        require(!watchdog.dispatch_lane_blocker_progress(lane,1,15),"global MSHR first baseline progress");
        global_mshr_input(idx,0,17,consume);global_head_progress_publish(17);
    endtask
    // 抽象职责：真实driver计龄验证首次MSHR阶段有限计功；人工事件不算真实DUT验收。
    task test_global_first_mshr_progress();
        memblock_vector_external_dependency_t dep;
        memblock_sync_pkg::dispatch_raw_vec_flow_t raw;
        string key,request_key,renamed,saved_rng;
        process caller;
        int unsigned before_completed,before_wb,before_released,renewals,before_caught;
        string rejects[37]='{"consumed","historical","future","completed","no_miss","unhandled",
            "request_sample","allocation_generation","raw","flush","wrong_source","mshr_invalid",
            "mshr_generation","mshr_allocation","mshr_line","missing_receipt","receipt_va",
            "receipt_sample","diagnostic_invalid","owner_fault","owner_replay","owner_ordered",
            "owner_fof","redirect","flush_active","stop_prepare","stop","deleted_window",
            "held_lane","held_epoch","merge_generation","merge_revoked","mshr_revoked",
            "logical_key","member_unfired","provider_unhealthy","capture_invalid"};
        for(int unsigned lane=0;lane<2;lane++) begin
            for(int unsigned member=0;member<2;member++) begin
                global_mshr_fixture(lane,member);key=rt.last_handled_miss_key[member];
                before_completed=rt.completed_load_flow_count;before_wb=rt.written_back_count;
                before_released=rt.released_count;caller=process::self();saved_rng=caller.get_randstate();
                age=4999;renewals=watchdog.lane_global_blocker_renewals[lane];settle(1,lane);
                require(age==0 && rt.external_dependencies[key].local_mshr_progress_consumed[lane] &&
                    !rt.external_dependencies[key].local_mshr_progress_consumed[1-lane] &&
                    watchdog.lane_global_blocker_renewals[lane]==renewals+1,
                    "global first MSHR missing or wrong lane consumption");
                settle(1,lane);require(age==1,"global first MSHR counted twice");
                require(!watchdog.dispatch_lane_blocker_external_wait(lane,17) &&
                    rt.completed_load_flow_count==before_completed && rt.written_back_count==before_wb &&
                    rt.released_count==before_released && caller.get_randstate()==saved_rng,
                    "global MSHR changed execution/RNG or granted pre-A WAIT");
                before_caught=errors.caught;age=4999;errors.expected=1;settle(1,lane);
                require(age==5000 && errors.expected==0 && errors.caught==before_caught+1,
                    $sformatf("global first MSHR lane%0d repeat bypassed original5000",lane));
                `uvm_info("VEC_GLOBAL_MSHR_CASE",$sformatf("once_lane%0d_member%0d PASS; software-only",lane,member),UVM_LOW)
            end
        end
        for(int unsigned mode=0;mode<37;mode++) begin
            global_mshr_fixture();key=rt.last_handled_miss_key[0];dep=rt.external_dependencies[key];
            request_key=rt.load_request_key(dep.miss);
            case(mode)
                0:dep.local_mshr_progress_consumed[0]=1;
                1:begin dep.first_wait_sample=14;dep.miss.sample_seq=14;end
                2:begin dep.first_wait_sample=18;dep.miss.sample_seq=18;end
                3:dep.completed=1;
                4:dep.has_miss=0;
                5:dep.miss.handled_by_mshr=0;
                6:dep.miss.request_sample++;
                7:dep.miss.generation++;
                8:dep.miss.observation_version++;
                9:dep.miss.sample_flush_epoch++;
                10:begin
                    dep.miss.mshr_id=0;
                    require(dep.miss.mshr_id==0 && !memblock_sync_pkg::vector_mshr_validity[0].valid,
                        "wrong source fixture must select representable invalid source0");
                end
                11:memblock_sync_pkg::vector_mshr_validity[3].valid=0;
                12:memblock_sync_pkg::vector_mshr_validity[3].generation++;
                13:memblock_sync_pkg::vector_mshr_validity[3].allocation_sample++;
                14:memblock_sync_pkg::vector_mshr_validity[3].line_addr+=64;
                15:rt.load_request_receipts.delete(request_key);
                16:rt.load_request_receipts[request_key].vaddr++;
                17:rt.load_request_receipts[request_key].sample_seq++;
                18:rt.external_diagnostic_invalid[0]=1;
                19:rt.fault_count=1;
                20:rt.replay_pending_count=1;
                21:rt.is_ordered=1;
                22:rt.is_fof=1;
                23:data.active_redirect.valid=1;
                24:data.flush_in_progress=1;
                25:data.global_stop_prepare_requested=1;
                26:data.global_stop_requested=1;
                27:data.redirect_deleted_owner_window_active=1;
                28:data.vec_runtime_table[1].uop[0].send_lane=1;
                29:watchdog.item_by_lane[0].dynamic_epoch++;
                30:memblock_sync_pkg::vector_merge_validity[4].generation++;
                31:memblock_sync_pkg::vector_diag_merge_revoked[4]=1;
                32:memblock_sync_pkg::vector_diag_mshr_revoked[3]=1;
                33:dep.miss.vaddr++;
                34:rt.uop[0].fire_count=0;
                35:provider.invalidate(this);
                36:memblock_sync_pkg::vector_external_capture_valid=0;
            endcase
            rt.external_dependencies[key]=dep;
            expect_boundary($sformatf("global MSHR invalid %s bypassed5000",rejects[mode]));
            require(rt.external_dependencies[key].local_mshr_progress_consumed==dep.local_mshr_progress_consumed,
                "rejected global MSHR wrote consumption");
            `uvm_info("VEC_GLOBAL_MSHR_CASE",$sformatf("reject_%s PASS; software-only",rejects[mode]),UVM_LOW)
        end
        // 多个首次事件每调用只消费一笔，旧键/失效候选不能阻断后方合法事件。
        global_mshr_fixture(0,1);global_mshr_input(0,0,17);global_head_progress_publish(17);
        age=4999;settle();require(age==0,"first of two stages missing");
        settle();require(age==0,"second of two stages missing");
        settle();require(age==1,"two finite stages became repeated progress");
        `uvm_info("VEC_GLOBAL_MSHR_CASE","two_stages PASS; software-only",UVM_LOW)
        for(int unsigned invalid=0;invalid<3;invalid++) begin
            global_mshr_fixture(0,1);global_mshr_input(2,0,17);global_head_progress_publish(17);
            key=rt.last_handled_miss_key[1];
            if(invalid==0) begin
                rt.external_dependencies[key].first_wait_sample=14;
                rt.external_dependencies[key].miss.sample_seq=14;
            end
            else if(invalid==1) rt.external_diagnostic_invalid[1]=1;
            else rt.external_dependencies[key].miss.mshr_generation++;
            age=4999;settle();require(age==0,"old/invalid first key hid valid sibling event");
            require(!rt.external_dependencies[key].local_mshr_progress_consumed[0],
                "invalid key was consumed before valid sibling");
            `uvm_info("VEC_GLOBAL_MSHR_CASE",$sformatf("mixed_%0d PASS; software-only",invalid),UVM_LOW)
        end
        global_mshr_fixture(0,1,0);expect_boundary("unsettled MSHR raw counted as progress");
        adapter.service_vector_flow_progress();global_head_progress_publish(18);
        age=4999;settle();require(age==0,"late adapter MSHR settlement lost");
        `uvm_info("VEC_GLOBAL_MSHR_CASE","late_adapter PASS; software-only",UVM_LOW)
        global_head_progress_fixture();global_mshr_input();global_head_progress_publish(17);
        age=4999;expect_boundary("first sight borrowed historical MSHR");
        global_head_progress_publish(18);expect_boundary("history borrowed after first sight");
        `uvm_info("VEC_GLOBAL_MSHR_CASE","first_sight PASS; software-only",UVM_LOW)
        global_mshr_fixture();settle();key=rt.last_handled_miss_key[0];raw=miss;
        raw.sample_seq=18;raw.mshr_generation=4;raw.mshr_allocation_sample=18;
        mon.mshr_owner[3].generation=4;mon.mshr_owner[3].allocation_sample=18;
        send_raw(raw);global_head_progress_publish(18);
        require(rt.external_dependencies[key].first_wait_sample==17 &&
            rt.external_dependencies[key].local_mshr_progress_consumed[0],"replacement reset stage consumption");
        expect_boundary("replacement MSHR granted same logical stage");
        `uvm_info("VEC_GLOBAL_MSHR_CASE","replacement PASS; software-only",UVM_LOW)
        // 两种因果路径各自通过正式decoder建立基线；同一runtime访问共用消费位。
        for(int unsigned first_global=0;first_global<2;first_global++) begin
            global_head_progress_fixture();
            require(!watchdog.dispatch_lane_blocker_progress(0,1,15),"cross path global baseline");
            sample='0;sample.allocated=1;sample.pipe_valid=1;sample.buffer_ready=0;
            sample.rob_value=rt.rob_key.value;sample.rob_flag=rt.rob_key.flag;
            sample.pdest=rt.load_flow_allocation[0].allocation.pdest;
            sample.slot=4;sample.uop_idx=0;sample.held_valid=1;sample.held_rob_value=1;
            mon.decode_lane_blocker(sample,0,captured[0]);mon.captured_ordered_wait[0]=1;
            require(captured[0].valid,"cross path local decoder");
            global_head_progress_publish(15);
            require(!watchdog.lane_local_blocker_progress(0,1,15),"cross path local baseline");
            global_mshr_input();global_head_progress_publish(17);key=rt.last_handled_miss_key[0];
            // local合同只允许一个未完成MISS；移除本软件夹具的第二个旧依赖，原预算仍为2。
            renamed="";
            foreach(rt.external_dependencies[other_key])
                if(rt.external_dependencies[other_key].miss.uop_idx==0 && other_key!=key) renamed=other_key;
            require(renamed!="","cross path second fixture dependency");
            rt.external_dependencies.delete(renamed);rt.external_key_count[0]--;
            if(first_global) begin
                age=4999;settle();require(age==0,"global path failed first consumption");
                rt.is_ordered=1;
                require(!watchdog.lane_local_blocker_progress(0,1,17) &&
                    !watchdog.lane_local_first_mshr_progress(0,1,17),"local reclaimed global stage");
            end else begin
                rt.is_ordered=1;
                require(!watchdog.lane_local_blocker_progress(0,1,17) &&
                    watchdog.lane_local_first_mshr_progress(0,1,17),"local path failed first consumption");
                rt.is_ordered=0;age=4999;expect_boundary("global reclaimed local stage");
            end
            require(rt.external_dependencies[key].local_mshr_progress_consumed==1,
                "path switch changed shared stage ownership");
            `uvm_info("VEC_GLOBAL_MSHR_CASE",$sformatf("cross_path_first_global%0d PASS; software-only",first_global),UVM_LOW)
        end
        `uvm_info("VEC_GLOBAL_MSHR_SOFT_PASS","finite first handled MISS global causal progress and original5000 PASS; software-only",UVM_LOW)
    endtask
    // 真实RAND_EN1内验证局部head因果、两层超时、完整账本与无先MISS的命中FLOW。
    task test_normal_head_member_wait();
        memblock_vector_external_dependency_t dependency;
        memblock_lq_map_key_t owner_key;
        memblock_sync_pkg::dispatch_raw_vec_flow_t raw;
        process diagnostic_process;
        string key,diagnostic_randstate;
        int unsigned keys_before,completed_before,WB_before,released_before;
        require(seq_csr_common::enq_per_cycle_rand_en,"normal head suite requires real RAND_EN1");
        normal_head_member_fixture();age=4999;watchdog.idle_count=5999;
        keys_before=rt.external_dependencies.num();completed_before=rt.completed_load_flow_count;
        WB_before=rt.written_back_count;released_before=rt.released_count;
        for(int unsigned i=0;i<7000;i++) begin
            memblock_sync_pkg::dut_sample_seq=16+i;publish_group(16+i);response_snapshot();
            mon.publish_lane_merge_pressure(pressure_capture,tick);memblock_sync_pkg::record_normal_wait_freeze();
            diagnostic_process=process::self();diagnostic_randstate=diagnostic_process.get_randstate();
            settle();begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end
            require(age==4999 && watchdog.idle_count==5999 && progress_errors.count==0 && errors.expected==0,
                "current exact head wait failed original timer boundaries");
            require(diagnostic_process.get_randstate()==diagnostic_randstate,"normal head WAIT changed RNG");
        end
        require(rt.external_dependencies.num()==keys_before && rt.completed_load_flow_count==completed_before &&
            rt.written_back_count==WB_before && rt.released_count==released_before,
            "head-only WAIT invented execution/resource progress");
        normal_head_member_fixture(1,1,1);
        require(watchdog.normal_head_member_external_wait_expected(),"nonzero head direct-hit FLOW lost identity");
        normal_head_member_fixture(0,0,2);
        require(watchdog.normal_head_member_external_wait_expected(),"suffix direct-hit FLOW lost identity");
        normal_head_member_fixture(1,4);
        require(!watchdog.normal_head_member_external_wait_expected(),"new pre-A head inherited former queued head");
        age=4999;expect_boundary("pre-A head bypassed5000");macro_boundary("pre-A head bypassed6000");
        for(int unsigned mode=0;mode<43;mode++) begin
            normal_head_member_fixture();key=rt.last_handled_miss_key[0];dependency=rt.external_dependencies[key];
            owner_key=rob_order_util::lq_to_map_key(rt.uop[1].lq_start);
            case(mode)
                0:rt.uop[1].fire_count=0;
                1:rt.uop[1].issue_pending=1;
                2:rt.uop[1].send_reserved=1;
                3:rt.uop[1].fault=1;
                4:rt.uop[1].replay_pending=1;
                5:rt.uop[1].canceled=1;
                6:rt.uop[1].range_confirmed=0;
                7:rt.uop[1].initial_routed=0;
                8:rt.uop[1].released_mask=1;
                9:data.vec_range_owner_by_lq[owner_key].offset++;
                10:data.vec_range_owner_by_lq[owner_key].dynamic_epoch++;
                11:rt.load_flow_allocation[1].valid=0;
                12:rt.load_flow_allocation[1].uid=1;
                13:rt.load_flow_allocation[1].dynamic_epoch++;
                14:rt.load_flow_allocation[1].allocation.allocation=0;
                15:rt.load_flow_allocation[1].allocation.uop_idx=0;
                16:rt.load_flow_allocation[1].allocation.observation_version++;
                17:rt.load_flow_allocation[1].allocation.generation++;
                18:memblock_sync_pkg::vector_merge_validity[5].valid=0;
                19:memblock_sync_pkg::vector_diag_merge_revoked[5]=1;
                20:rt.load_flow_budget_valid[1]=0;
                21:rt.load_flow_budget[1]=0;
                22:rt.external_key_count[1]--;
                23:rt.external_completed_count[1]++;
                24:rt.external_diagnostic_invalid[1]=1;
                25:rt.external_dependencies.delete(rt.last_handled_miss_key[1]);
                26:rt.external_dependencies["extra"]=dependency;
                27:begin dependency.miss.uop_idx=1;rt.external_dependencies[key]=dependency;end
                28:records[3].phase=MEMBLOCK_EXTERNAL_DRIVEN;
                29:records[3].phase=MEMBLOCK_EXTERNAL_UNKNOWN;
                30:records[3].token++;
                31:memblock_sync_pkg::vector_external_a[3].valid=0;
                32:memblock_sync_pkg::vector_mshr_validity[3].generation++;
                33:memblock_sync_pkg::vector_diag_mshr_revoked[3]=1;
                34:memblock_sync_pkg::vector_merge_validity[4].generation++;
                35:ctrl.lq_deq_ptr.value++;
                36:rt.uop[7].success=0;
                37:data.flush_in_progress=1;
                38:data.active_redirect.valid=1;
                39:data.redirect_deleted_owner_window_active=1;
                40:data.get_status(0).fault=1;
                41:memblock_sync_pkg::vector_external_capture_valid=0;
                42:memblock_sync_pkg::vector_diag_freeze_valid=0;
            endcase
            response_snapshot();
            require(!watchdog.normal_head_member_external_wait_expected(),$sformatf("invalid head gate%0d accepted",mode));
            age=4999;expect_boundary($sformatf("invalid head gate%0d bypassed5000",mode));
            macro_boundary($sformatf("invalid head gate%0d bypassed6000",mode));
        end
        for(int unsigned mode=0;mode<4;mode++) begin
            normal_head_member_fixture();
            case(mode)
                0:pressure_sample.threshold_valid=0;
                1:pressure_sample.buffer_allocated=1;
                2:pressure_sample.pipe_valid=1;
                3:pressure_sample.held_rob_value=0;
            endcase
            mon.decode_lane_merge_pressure(pressure_sample,0,pressure_capture[0]);
            mon.publish_lane_merge_pressure(pressure_capture,15);
            require(watchdog.normal_head_member_external_wait_expected(),"lane-only invalid pressure hid head evidence");
            age=4999;expect_boundary($sformatf("invalid local pressure%0d bypassed5000",mode));
        end
        normal_head_member_fixture(0,1,1);raw=miss;raw.external_miss=0;send_raw(raw);
        memblock_sync_pkg::dut_sample_seq=16;publish_group(16);response_snapshot();mon.publish_lane_merge_pressure(pressure_capture,16);
        memblock_sync_pkg::record_normal_wait_freeze();
        require(!watchdog.normal_head_member_external_wait_expected(),"completed head budget retained wait proof");
        watchdog.idle_count=5999;begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end
        require(watchdog.idle_count==0,"actual head FLOW failed to clear macro age");
    endtask
    // 抽象职责：用独立固定地址重建多cross16形态，正式API只建立真实格式的分配和观测。
    // kind0复刻SEW64/indexEEW16，1为stride16，2为SEW16/indexEEW64，3加mask，4为单DATA。
    task normal_serial_mab_fixture(input int unsigned kind=0,input int unsigned head_idx=0,
        input bit wrapped=0,input int unsigned fire_lane=1,input bit high_va=0,
        input bit wrong_elem1_request=0);
        main_control_transaction tr,other;
        memblock_vec_issue_item_t item;
        memblock_vec_runtime_event_t ev;
        memblock_sync_pkg::dispatch_raw_vec_flow_t raw;
        bit [63:0] base,addresses[16],offsets[8];
        int unsigned width,vl,element,budget,head_element,element_position,fields;
        bit proof_ok;
        reset_fixture();memblock_sync_pkg::dut_sample_seq=10;
        memblock_sync_pkg::vector_diag_merge_revoked='0;memblock_sync_pkg::vector_diag_mshr_revoked='0;
        if(wrapped) begin
            ctrl.lq_enq_ptr='{flag:0,value:(`MEMBLOCK_DUT_LQ_SIZE-4)};ctrl.lq_deq_ptr=ctrl.lq_enq_ptr;
        end
        width=kind==2 ? 2 : 8;vl=kind==4 ? 2 : 8;
        base=seq_csr_common::get_main_vaddr_base()+4096+(kind==2 ? 15 : (kind==1 ? 14 : 6));
        if(high_va) base|=64'hffff_ffc0_0000_0000;
        offsets=kind==2 ? '{64'hce0,64'h4c0,64'hfa0,64'hac0,64'h120,64'hdd2,64'h4d0,64'hae2} :
                          '{64'hce8,64'h4c8,64'hfa8,64'hac8,64'h128,64'hdd0,64'h4d8,64'hae0};
        tr=directed_vector(0,MEMBLOCK_VEC_FORM_NORMAL,
            kind==1 ? MEMBLOCK_VEC_MODE_STRIDED : MEMBLOCK_VEC_MODE_INDEXED_UNORDERED,
            kind==2 ? 1 : 3,kind==2 || kind==1 ? 3 : 1,kind==4 ? 0 : (kind==2 ? 1 : 3),vl,base,16);
        fields=kind==2 ? 2 : 8;
        foreach(tr.vec_table.uop[i]) begin
            tr.vec_table.uop[i].indexedSrc1='0;
            if(kind!=1) for(int unsigned j=0;j<fields;j++) begin
                if(kind==2) tr.vec_table.uop[i].indexedSrc1[j*64+:64]=offsets[(i*2+j)%8];
                else tr.vec_table.uop[i].indexedSrc1[j*16+:16]=16'(offsets[(i*2+j%2)%8]);
            end
        end
        if(kind==3) begin
            tr.vec_table.static_cfg.vm=0;tr.vec_table.static_cfg.src_mask='1;
            tr.vec_table.static_cfg.src_mask[3]=0;tr.vec_table.static_cfg.src_mask[6]=0;
        end
        tr.vec_table.derive_vector_layout();tr.update_vaddr();tr.robIdx_flag=0;tr.robIdx_value=0;
        data.set_main_transaction(0,tr);void'(data.init_vector_status_for_uid(0));complete_fixture_main_table();
        require(data.activate_vector_uid(0),"serial MAB activation");route_members(0);rt=data.vec_runtime_table[0];
        require(rt.data_uop_num==(kind==4 ? 1 : 8) && rt.range_size==2 && head_idx*2<vl,
            "serial fixture requires actual two-element DATA geometry");
        for(int unsigned e=0;e<16;e++) addresses[e]=kind==1 ? base+e*16 : base+offsets[e%8];
        head_element=head_idx*2;
        require(kind!=3 || tr.vec_table.static_cfg.src_mask[head_element],"serial head must be active");
        for(int unsigned i=0;i<rt.data_uop_num;i++) begin
            item=data.vector_unordered_issue_q[0];
            require(data.reserve_vector_issue(item,fire_lane,ctrl.lq_deq_ptr,1),"serial MAB reserve");
            accept_item(item,fire_lane,10);
        end
        adapter=dispatch_monitor_event_adapter::type_id::create("serial_mab_adapter");
        require(mon.begin_flow_observation(1),"serial MAB observer begin");
        foreach(mon.slot_valid[i]) mon.slot_valid[i]=0;mon.new_mshr_mask='0;
        foreach(mon.mshr_owner[i]) begin mon.mshr_owner[i]='0;mon.mshr_generation[i]=0;end
        mon.mshr_owner[3]='{valid:1,line_addr:48'(addresses[head_element]&~64'h3f),generation:3,allocation_sample:11};
        mon.mshr_owner[7]='{valid:1,line_addr:48'(addresses[7]&~64'h3f),generation:9,allocation_sample:11};
        mon.mshr_generation[3]=3;mon.mshr_generation[7]=9;
        for(int unsigned i=0;i<rt.data_uop_num;i++) begin
            budget=0;
            for(int unsigned j=0;j<2;j++) begin
                element=i*2+j;
                if(element<vl && (tr.vec_table.static_cfg.vm || tr.vec_table.static_cfg.src_mask[element])) budget++;
            end
            raw='{default:'0};raw.allocation=1;raw.slot=4+i;raw.generation=1;
            raw.allocation_sample=10;raw.sample_seq=10;raw.uop_idx=7'(i);raw.flow_budget=budget;
            raw.pdest=tr.vec_table.uop[i].pdest;raw.sample_flush_epoch=rt.activation_flush_epoch;
            raw.observation_version=memblock_sync_pkg::vector_flow_observation_version;send_raw(raw);
            if(i==head_idx) allocation=raw;
            for(int unsigned input_idx=0;input_idx<2;input_idx++) begin
                int unsigned input_element;
                input_element=i*2+input_idx;
                if(input_element<vl && (tr.vec_table.static_cfg.vm || tr.vec_table.static_cfg.src_mask[input_element]))
                    given_request(raw,(wrong_elem1_request && input_element==1) ? tr.src_0+64'h4c9 : addresses[input_element],
                        8'(input_element),8'(kind==2 ? input_element%8 : input_idx),
                        16'(((16'h1<<width)-1)<<addresses[input_element][3:0]),4'(base[3:0]),3'(kind==2 ? 1 : 3));
            end
            for(int unsigned j=0;j<2;j++) begin
                element=i*2+j;
                if(element>=vl || (!tr.vec_table.static_cfg.vm && !tr.vec_table.static_cfg.src_mask[element])) continue;
                // 独立常数定义的普通访问只有5/7；其它缺项不能被人工补成已入MAB。
                if(i>=head_idx && (kind==1 || !(element inside {5,7}))) continue;
                // 普通MISS/FLOW保留64位fullva，不能与MAB子请求的50位返回格式混淆。
                raw.allocation=0;raw.sample_seq=15;raw.vaddr=addresses[element];
                element_position=kind==2 ? element%8 : j;raw.elem_idx=8'(element);raw.elem_inside=8'(element_position);
                raw.mask=16'(((16'h1<<width)-1)<<addresses[element][3:0]);
                raw.reg_offset=4'(base[3:0]);raw.aligned_type=3'(kind==2 ? 1 : 3);
                raw.miss_paddr=48'(addresses[element]);raw.mshr_id=7;
                raw.mshr_generation=9;raw.mshr_allocation_sample=11;
                raw.external_miss=i>=head_idx && element==7;raw.handled_by_mshr=raw.external_miss;
                send_raw(raw);
                if(raw.external_miss) miss=raw;
            end
            if(i<head_idx || budget==0) begin
                ev=event_for(MEMBLOCK_VEC_WRITEBACK,0,i);ev.lq_start=rt.uop[i].lq_start;
                require(data.apply_vector_runtime_event(ev)==MEMBLOCK_VEC_APPLIED,"serial prefix/zero-budget WB");
            end
        end
        for(int unsigned i=0;i<head_idx;i++) begin
            for(int unsigned offset=0;offset<rt.range_size;offset++)
                ctrl.settle_vector_entry(0,ctrl.advance_lq_key(rt.uop[i].lq_start,offset),'0);
            ctrl.release_lq(rt.range_size);
        end
        other=install(1);route_members(1);data.main_table_ready=0;item=data.vector_unordered_issue_q[0];
        require(item.uid==1 && data.reserve_vector_issue(item,0,ctrl.lq_deq_ptr,1),"serial younger reservation");
        watchdog=memblock_vector_dispatch_xaction::type_id::create("serial_mab_watchdog");
        watchdog.scheduler=scheduler;watchdog.warn_cycles=6000;watchdog.memblock_dispatch_ready_timeout=5000;
        watchdog.item_by_lane[0]=item;watchdog.occupied[0]=1;held=watchdog;
        progress_errors.count=0;errors.expected=0;
        provider=new();data.vector_external_provider=provider;foreach(records[i]) records[i]='0;
        captured[0]='0;captured[1]='0;mon.captured_ordered_wait='0;publish_group(15);
        foreach(records[i]) if(i==3 || i==7) begin
            memblock_sync_pkg::vector_external_a[i]='{valid:1,source:4'(i),line_addr:mon.mshr_owner[i].line_addr,
                accept_sample:14,mshr_generation:mon.mshr_owner[i].generation,mshr_allocation_sample:11,
                raw_version:memblock_sync_pkg::vector_flow_observation_version};
            records[i].valid=1;records[i].phase=MEMBLOCK_EXTERNAL_QUEUED;records[i].source=4'(i);
            records[i].line_addr=mon.mshr_owner[i].line_addr;records[i].accept_sample=14;
            records[i].token=i==3 ? 1126 : 1127;records[i].source_generation=2;
            records[i].reset_epoch=mem_access_base_sequence::l2_response_reset_epoch;
            records[i].owner_generation=mem_access_base_sequence::dcache_owner_generation;
        end
        pressure_sample='0;pressure_sample.pipe_ready=1;pressure_sample.threshold_valid=1;
        pressure_sample.head_uop_idx=7'(head_idx);pressure_sample.held_valid=1;
        pressure_sample.held_rob_value=1;pressure_sample.held_fuop=other.fuOpType;pressure_capture[1]='0;
        mon.decode_lane_merge_pressure(pressure_sample,0,pressure_capture[0]);
        require(pressure_capture[0].valid,"serial real global pressure decoder");
        mab_sample='0;foreach(mab_admissions[i]) mab_admissions[i]='0;foreach(mab_elements[i]) mab_elements[i]='0;
        mab_admissions[0].valid=1;mab_admissions[0].ready=1;mab_admissions[0].isvec=1;
        mab_admissions[0].slot=4'(allocation.slot);mab_admissions[0].pdest=allocation.pdest;
        mab_admissions[0].hw_uop_idx=7'(head_idx);mab_admissions[0].elem_idx=8'(head_element);
        mab_admissions[0].elem_inside=8'(kind==2 ? head_element%8 : 0);
        mab_admissions[0].vaddr=50'(addresses[head_element]);mab_admissions[0].fullva=addresses[head_element];
        mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(12);
        mab_sample.owner=mab_admissions[0];mab_sample.owner.ready=0;mab_admissions[0]='0;
        mab_sample.state=2;mab_sample.request_valid=1;mab_sample.request_ready=1;
        mab_sample.request_pdest=allocation.pdest;mab_sample.request_hw_uop=7'(head_idx);
        mab_sample.request_vaddr=50'(addresses[head_element]);mab_sample.request_fullva=addresses[head_element];
        mab_sample.request_mask=kind==2 ? 16'h8000 : 16'hc000;
        mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(13);
        mab_sample.state=3;mab_sample.request_valid=0;mab_sample.request_ready=0;
        mab_sample.response_valid=1;mab_sample.response_from_mab=1;mab_sample.response_pdest=allocation.pdest;
        mab_sample.response_hw_uop=7'(head_idx);mab_sample.response_vaddr=mab_sample.request_vaddr;
        // MAB响应公开的是50位VA零扩展，原始64位地址只在owner/request_fullva保留。
        mab_sample.response_fullva={14'b0,mab_sample.request_vaddr};mab_sample.causes=11'h10;
        mab_sample.handled=1;mab_sample.trigger=4'hf;mab_sample.mshr=3;mab_sample.paddr=48'(addresses[head_element]);
        mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(15);
        mon.publish_lane_merge_pressure(pressure_capture,15);memblock_sync_pkg::record_normal_wait_freeze();
        require(rt.load_flow_budget[head_idx]==2,"serial fixture head budget must represent two real elements");
        proof_ok=watchdog.normal_head_serial_mab_external_wait_expected();
        if(!proof_ok) watchdog.dump_macro_wait_evidence("serial_fixture_rejected");
        require(proof_ok,"serial fixture complete proof rejected");
        begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end
    endtask

    // 抽象职责：只在旧充分证明均不能解释的串行夹具中验证原ready/宏边界，绝不改生产阈值。
    task serial_mab_boundary(input string message);
        require(!watchdog.normal_head_serial_mab_external_wait_expected(),message);
        age=4999;expect_boundary(message);
        // 人工变异fault_count等会正确触发一次真实进展；先结算该基线，再测试稳定等待边界。
        // 仅修改软件夹具，既不屏蔽新资格拒绝，也不改变生产计数或原6000阈值。
        void'(watchdog.observe_oldest_macro_progress());
        macro_boundary(message);
    endtask

    task test_normal_serial_mab_wait();
        main_control_transaction tr;
        status_transaction status;
        memblock_vector_external_dependency_t dep;
        memblock_sync_pkg::dispatch_raw_vec_flow_t raw;
        memblock_lq_map_key_t owner_key;
        process diagnostic_process;
        string key,other_key,random_before;
        int unsigned keys_before,flows_before,wb_before,released_before;
        longint unsigned part_before;
        bit old_qualified;
        normal_serial_mab_fixture();
        require(rt.load_flow_budget[0]==2 && rt.external_key_count[0]==0 &&
            rt.external_key_count[1]==0 && rt.external_key_count[2]==1 && rt.external_completed_count[2]==1 &&
            rt.external_key_count[3]==1 && rt.external_completed_count[3]==0 && rt.written_back_count==4,
            "serial fixture differs from independent original eight-element shape");
        require(!watchdog.normal_head_mab_external_wait_expected(),"old single-MAB proof unexpectedly accepted serial shape");
        keys_before=rt.external_dependencies.num();flows_before=rt.completed_load_flow_count;
        wb_before=rt.written_back_count;released_before=rt.released_count;
        part_before=memblock_sync_pkg::vector_mab.part_generation;age=4999;watchdog.idle_count=5999;
        for(int unsigned i=0;i<7000;i++) begin
            mab_sample.state=2;mab_sample.request_valid=1;mab_sample.request_ready=1;mab_sample.response_valid=0;
            mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(16+i*2);
            mab_sample.state=3;mab_sample.request_valid=0;mab_sample.request_ready=0;mab_sample.response_valid=1;
            mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(17+i*2);
            mon.publish_lane_merge_pressure(pressure_capture,tick);memblock_sync_pkg::record_normal_wait_freeze();
            diagnostic_process=process::self();random_before=diagnostic_process.get_randstate();
            settle();begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end
            require(age==4999 && watchdog.idle_count==5999 && errors.expected==0 && progress_errors.count==0,
                "serial repeated MISS changed original timer ages");
            require(diagnostic_process.get_randstate()==random_before,"serial diagnostics consumed RNG");
        end
        require(rt.external_dependencies.num()==keys_before && rt.completed_load_flow_count==flows_before &&
            rt.written_back_count==wb_before && rt.released_count==released_before &&
            memblock_sync_pkg::vector_mab.part_generation==part_before,"serial diagnostics manufactured progress");
        normal_serial_mab_fixture(0,0,0,0);
        normal_serial_mab_fixture(1);normal_serial_mab_fixture(2,1);
        normal_serial_mab_fixture(3);normal_serial_mab_fixture(4);
        normal_serial_mab_fixture(0,1);normal_serial_mab_fixture(0,2,1);normal_serial_mab_fixture(0,3);
        require(rt.external_dependencies[mixed_first_key(3)].bound,"head ordinary MISS was not bound to its own response");
        records[7].phase=MEMBLOCK_EXTERNAL_UNKNOWN;response_snapshot();
        serial_mab_boundary("head ordinary UNKNOWN borrowed queued MAB");
        normal_serial_mab_fixture();records[7].valid=0;
        memblock_sync_pkg::vector_external_a[7].valid=0;response_snapshot();
        require(watchdog.normal_head_serial_mab_external_wait_expected() &&
            !rt.external_dependencies[mixed_first_key(3)].bound,"nonhead pre-A denied head or acquired a foreign binding");
        // 公开VA仅50位，完整VA的高位必须在MAB归属处独立核对。
        normal_serial_mab_fixture(0,0,0,1,1);
        require(memblock_sync_pkg::vector_mab.owner.fullva[63:50]!=0 &&
            watchdog.normal_head_serial_mab_external_wait_expected(),"nonzero fullva high bits rejected");
        memblock_sync_pkg::vector_mab.owner.fullva^=64'h4000_0000_0000_0000;
        serial_mab_boundary("wrong fullva high bits borrowed matching public low50 VA");
        normal_serial_mab_fixture(0,0,0,1,1);key=mixed_first_key(2);
        dep=rt.external_dependencies[key];rt.external_dependencies.delete(key);tr=data.get_main_transaction(0);
        other_key=$sformatf("2:%0h:5:1:3fc0:6",(tr.src_0+64'hdd0)^64'h4000_0000_0000_0000);
        rt.external_dependencies[other_key]=dep;
        serial_mab_boundary("ordinary key high bits mismatch borrowed matching low50 VA");

        for(int unsigned mode=0;mode<92;mode++) begin
            normal_serial_mab_fixture();tr=data.get_main_transaction(0);status=data.get_status(0);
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
                14: memblock_sync_pkg::vector_external_a[3].valid=0;
                15: memblock_sync_pkg::vector_external_a[3].source=4;
                16: memblock_sync_pkg::vector_external_a[3].mshr_generation++;
                17: memblock_sync_pkg::vector_external_a[3].line_addr+=64;
                18: memblock_sync_pkg::vector_external_a[3].accept_sample=10;
                19: rt.load_flow_allocation[0].dynamic_epoch++;
                20: rt.load_flow_allocation[1].valid=0;
                21: rt.uop[0].fire_count=0;
                22: rt.uop[1].fire_count=0;
                23: rt.uop[1].issue_pending=1;
                24: rt.uop[1].send_reserved=1;
                25: rt.uop[1].range_confirmed=0;
                26: rt.load_flow_budget[0]++;
                27: rt.load_flow_budget[1]++;
                28: rt.external_key_count[0]++;
                29: rt.external_completed_count[0]++;
                30: rt.external_diagnostic_invalid[2]=1;
                31: memblock_sync_pkg::vector_diag_merge_revoked[4]=1;
                32: memblock_sync_pkg::vector_diag_mshr_revoked[3]=1;
                33: memblock_sync_pkg::vector_merge_validity[4].generation++;
                34: memblock_sync_pkg::vector_mab.poisoned=1;
                35: memblock_sync_pkg::vector_mab.owner.rob_value++;
                36: memblock_sync_pkg::vector_mab.owner.uop_idx=1;
                37: memblock_sync_pkg::vector_mab.owner.fullva++;
                38: memblock_sync_pkg::vector_mab.owner.elem_idx=1;
                39: memblock_sync_pkg::vector_mab.owner.elem_inside=1;
                40: memblock_sync_pkg::vector_mab_binding.poisoned=1;
                41: data.active_redirect.valid=1;
                42: data.flush_in_progress=1;
                43: tr.vec_table.static_cfg.v_mode=MEMBLOCK_VEC_MODE_UNIT_STRIDE;
                44: rt.is_ordered=1;
                45: rt.is_fof=1;
                46: rt.is_store=1;
                47: begin tr.vec_table.static_cfg.vm=0;tr.vec_table.static_cfg.src_mask[0]=0;end
                48: tr.vec_table.layout.data_uop_numLsElem++;
                49: ctrl.lq_deq_ptr=ctrl.advance_lq_key(ctrl.lq_deq_ptr,1);
                50: rt.load_flow_budget_valid[1]=0;
                51: status.fault=1;
                52: rt.replay_pending_count=1;
                53: rt.fault_count=1;
                54: rt.initial_route_done=0;
                55: rt.enqueued_count--;
                56: rt.routed_count--;
                57: memblock_sync_pkg::vector_mab.owner.slot++;
                58: memblock_sync_pkg::vector_mab.owner.merge_generation++;
                59: memblock_sync_pkg::vector_mab.owner.allocation_sample++;
                60: memblock_sync_pkg::vector_mab.request_fullva++;
                61: memblock_sync_pkg::vector_mab.request_mask=0;
                62: memblock_sync_pkg::vector_mab.request_seen=0;
                63: memblock_sync_pkg::vector_mab.part_generation=0;
                64: memblock_sync_pkg::vector_mab.first_request_sample=memblock_sync_pkg::vector_mab.owner.allocation_sample-1;
                65: memblock_sync_pkg::vector_mab.first_miss_sample=12;
                66: memblock_sync_pkg::vector_mab.miss_sample=tick+1;
                67: memblock_sync_pkg::vector_mab.owner.raw_version++;
                68: memblock_sync_pkg::vector_mab.owner.reset_epoch++;
                69: memblock_sync_pkg::vector_mab.owner.pdest++;
                70: rt.uop[1].released_mask=1;
                71: begin
                    owner_key=rob_order_util::lq_to_map_key(rt.uop[1].lq_start);
                    data.vec_range_owner_by_lq[owner_key].offset++;
                end
                72: begin end // provider需在公共publish之后撤销，避免夹具把自身负例覆盖。
                73: memblock_sync_pkg::vector_external_capture_valid=0;
                74: memblock_sync_pkg::dut_sample_seq=tick+2;
                75: memblock_sync_pkg::vector_mab.has_miss=0;
                76: records[3].source_generation++;
                77: records[3].token++;
                78: rt.canceled=1;
                79: rt.uop[0].canceled=1;
                80: rt.uop[0].fault=1;
                81: rt.uop[0].replay_pending=1;
                82: status.active=0;
                83: status.rob_commit=1;
                84: status.redirect_pending=1;
                85: status.exception_pending=1;
                86: status.replay_pending=1;
                87: rt.uop[4].written_back=0;
                88: rt.range_size++;
                89: tr.vec_table.static_cfg.vsew=2;
                90: tr.vec_table.static_cfg.veew=3;
                91: tr.vec_table.static_cfg.v_form=MEMBLOCK_VEC_FORM_WHOLE_REGISTER;
            endcase
            response_snapshot();if(mode==72) provider.invalidate(this);
            serial_mab_boundary($sformatf("invalid serial MAB gate%0d",mode));
        end

        normal_serial_mab_fixture();key=mixed_first_key(2);rt.external_dependencies.delete(key);
        rt.external_key_count[2]=0;rt.external_completed_count[2]=0;rt.load_flow_completed[2]=0;
        rt.completed_load_flow_count=0;rt.completed_load_flow_keys.delete();
        serial_mab_boundary("missing ordinary completed element misclassified as cross16");
        normal_serial_mab_fixture();key=mixed_first_key(3);rt.external_dependencies.delete(key);rt.external_key_count[3]=0;
        serial_mab_boundary("missing ordinary MISS misclassified as cross16");
        // 正确实际请求＋污染反馈仍是同一访问；不能再把反馈VA当请求身份。
        normal_serial_mab_fixture();raw=allocation;raw.allocation=0;raw.sample_seq=16;
        raw.vaddr=data.get_main_transaction(0).src_0+64'h4c9;raw.elem_idx=1;raw.elem_inside=1;
        raw.mask=16'hc000;raw.reg_offset=6;raw.aligned_type=3;send_raw(raw);
        require(watchdog.normal_head_serial_mab_external_wait_expected(),
            "correct request with polluted feedback VA rejected by static identity check");
        // 独立构造实际输入地址错误，其规范键须继续被原静态VA门槛拒绝。
        normal_serial_mab_fixture(0,0,0,1,0,1);raw=allocation;raw.allocation=0;raw.sample_seq=16;
        raw.vaddr=data.get_main_transaction(0).src_0+64'h4c9;raw.elem_idx=1;raw.elem_inside=1;
        raw.mask=16'hc000;raw.reg_offset=6;raw.aligned_type=3;send_raw(raw);
        serial_mab_boundary("ordinary actual request with wrong static address accepted");
        normal_serial_mab_fixture();key=mixed_first_key(2);dep=rt.external_dependencies[key];
        rt.external_dependencies.delete(key);other_key="2:80000000:5:1:3fc0:6";rt.external_dependencies[other_key]=dep;
        serial_mab_boundary("completed key with wrong static address accepted");
        normal_serial_mab_fixture();key=mixed_first_key(3);dep=rt.external_dependencies[key];
        dep.has_miss=0;rt.external_dependencies[key]=dep;
        serial_mab_boundary("uncompleted ordinary key without MISS accepted");

        normal_serial_mab_fixture(0,3);records[7].phase=MEMBLOCK_EXTERNAL_DRIVEN;response_snapshot();
        serial_mab_boundary("head ordinary DRIVEN borrowed MAB QUEUED");
        normal_serial_mab_fixture();pressure_capture[0].valid=0;
        mon.publish_lane_merge_pressure(pressure_capture,tick);memblock_sync_pkg::record_normal_wait_freeze();
        require(watchdog.normal_head_serial_mab_external_wait_expected(),"pressure must not gate macro proof");
        expect_boundary("macro proof granted lane without real Merge pressure");

        // 已有6+1预算别名可满足旧normal证明；只要求新证明拒绝，不能误伤旧合法路径。
        normal_mixed_mab_fixture();require(watchdog.normal_head_mab_external_wait_expected() &&
            watchdog.normal_head_serial_mab_external_wait_expected(),"old single-MAB composition changed");
        rt.load_flow_budget[0]=6;old_qualified=watchdog.normal_lq_head_external_wait_expected();
        require(old_qualified && !watchdog.normal_head_serial_mab_external_wait_expected() &&
            watchdog.normal_lq_head_external_wait_expected()==old_qualified,"serial proof changed old budget-alias semantics");

        normal_serial_mab_fixture();records[3].token++;response_snapshot();
        require(!watchdog.normal_head_serial_mab_external_wait_expected() && memblock_sync_pkg::vector_mab_binding.poisoned,
            "serial token switch did not poison current part");
        records[3].token--;response_snapshot();serial_mab_boundary("serial old token restored poisoned qualification");

        // 用真实E16跨16B的低/高单字节part检查生命周期，不猜E64高分片mask。
        normal_serial_mab_fixture(2,1);part_before=memblock_sync_pkg::vector_mab.part_generation;
        mab_sample.state=2;mab_sample.cur_ptr=1;mab_sample.request_valid=1;mab_sample.request_ready=1;
        mab_sample.response_valid=0;mab_sample.request_vaddr=(mab_sample.owner.vaddr&~50'hf)+16;
        mab_sample.request_mask=1;mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(16);
        mon.publish_lane_merge_pressure(pressure_capture,tick);memblock_sync_pkg::record_normal_wait_freeze();
        require(memblock_sync_pkg::vector_mab.part_generation>part_before &&
            !memblock_sync_pkg::vector_mab_binding.valid && !watchdog.normal_head_serial_mab_external_wait_expected(),
            "serial new part borrowed old binding before own MISS");
        mab_sample.state=3;mab_sample.request_valid=0;mab_sample.request_ready=0;mab_sample.response_valid=1;
        mab_sample.response_vaddr=mab_sample.request_vaddr;mab_sample.paddr=48'(mab_sample.request_vaddr);
        mab_sample.response_fullva={14'b0,mab_sample.request_vaddr};
        mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(17);
        mon.publish_lane_merge_pressure(pressure_capture,tick);memblock_sync_pkg::record_normal_wait_freeze();
        require(watchdog.normal_head_serial_mab_external_wait_expected() &&
            memblock_sync_pkg::vector_mab_binding.part_generation==memblock_sync_pkg::vector_mab.part_generation,
            "serial high part could not bind its own valid preexisting line response");
        normal_serial_mab_fixture();void'(mon.begin_flow_observation(0));
        require(!memblock_sync_pkg::vector_mab_binding.valid,"capture stop retained serial binding");
        serial_mab_boundary("capture stop retained serial qualification");
        normal_serial_mab_fixture();memblock_sync_pkg::vector_flow_observation_version++;
        memblock_sync_pkg::invalidate_vector_external_observation();
        serial_mab_boundary("raw clear retained serial qualification");
        `uvm_info("VEC_SERIAL_MAB_SOFT_PASS","serial-MAB positive, ownership, budget, timer, RNG and lifecycle scenarios PASS; software-only",UVM_LOW)
    endtask

    task normal_mixed_mab_fixture(input bit multi=0,input bit wrapped=0,
        input int unsigned head_idx=0,input int unsigned fire_lane=1,input int unsigned hits=0);
        main_control_transaction tr,other;
        memblock_vec_issue_item_t item;
        memblock_vec_runtime_event_t ev;
        memblock_vec_access_t access;
        memblock_sync_pkg::dispatch_raw_vec_flow_t raw;
        bit [63:0] base,address;
        int unsigned budget,element,per_uop;
        reset_fixture();memblock_sync_pkg::dut_sample_seq=10;
        if(wrapped) begin
            ctrl.lq_enq_ptr='{flag:0,value:(`MEMBLOCK_DUT_LQ_SIZE-4)};ctrl.lq_deq_ptr=ctrl.lq_enq_ptr;
        end
        base=seq_csr_common::get_main_vaddr_base()+4096;
        tr=directed_vector(0,MEMBLOCK_VEC_FORM_NORMAL,
            multi ? MEMBLOCK_VEC_MODE_INDEXED_UNORDERED : MEMBLOCK_VEC_MODE_STRIDED,
            1,1,multi ? 3 : 0,multi ? 63 : 7,multi ? base : base+57,2);
        if(multi) begin
            tr.vec_table.static_cfg.vm=0;tr.vec_table.static_cfg.src_mask='1;
            tr.vec_table.static_cfg.src_mask[head_idx*8+7]=0;
            foreach(tr.vec_table.uop[i]) for(int unsigned j=0;j<8;j++)
                tr.vec_table.uop[i].indexedSrc1[j*16+:16]=16'(i==head_idx ? 57+j*2 : 256+i*16+j*2);
            tr.vec_table.derive_vector_layout();tr.update_vaddr();
        end
        tr.robIdx_flag=0;tr.robIdx_value=0;data.set_main_transaction(0,tr);
        void'(data.init_vector_status_for_uid(0));complete_fixture_main_table();
        require(data.activate_vector_uid(0),"mixed MAB activation");route_members(0);rt=data.vec_runtime_table[0];
        require(rt.data_uop_num==(multi ? 8 : 1) && head_idx<rt.data_uop_num,"mixed MAB static shape");
        per_uop=rt.range_size;
        for(int unsigned i=0;i<rt.data_uop_num;i++) begin
            item=data.vector_unordered_issue_q[0];
            require(data.reserve_vector_issue(item,fire_lane,ctrl.lq_deq_ptr,1),"mixed MAB reserve");
            accept_item(item,fire_lane,10);
        end
        adapter=dispatch_monitor_event_adapter::type_id::create("mixed_mab_adapter");
        require(mon.begin_flow_observation(1),"mixed MAB capture begin");
        foreach(mon.slot_valid[i]) mon.slot_valid[i]=0;mon.new_mshr_mask='0;
        captured[0]='0;captured[1]='0;mon.captured_ordered_wait='0;
        mon.mshr_owner[3]='{valid:1,line_addr:48'h80001000,generation:3,allocation_sample:11};
        mon.mshr_owner[5]='{valid:1,line_addr:48'h80001040,generation:9,allocation_sample:11};
        mon.mshr_owner[7]='{valid:1,line_addr:48'h80001100,generation:11,allocation_sample:11};
        mon.mshr_owner[9]='{valid:1,line_addr:48'h80001140,generation:13,allocation_sample:11};
        mon.mshr_generation[3]=3;mon.mshr_generation[5]=9;
        mon.mshr_generation[7]=11;mon.mshr_generation[9]=13;
        for(int unsigned i=0;i<rt.data_uop_num;i++) begin
            budget=0;
            for(int unsigned j=0;j<per_uop;j++)
                if(tr.vec_table.get_access(i*per_uop+j,1,access)) budget++;
            raw='{default:'0};raw.allocation=1;raw.slot=4+i;raw.generation=1;
            raw.allocation_sample=10;raw.sample_seq=10;raw.uop_idx=7'(i);raw.flow_budget=budget;
            raw.pdest=tr.vec_table.uop[i].pdest;raw.sample_flush_epoch=rt.activation_flush_epoch;
            raw.observation_version=memblock_sync_pkg::vector_flow_observation_version;send_raw(raw);
            if(i==head_idx) allocation=raw;
            for(int unsigned input_idx=0;input_idx<per_uop;input_idx++) begin
                memblock_vec_access_t input_access;
                bit [63:0] input_address;
                if(tr.vec_table.get_access(i*per_uop+input_idx,1,input_access)) begin
                    input_address=tr.src_0+input_access.offset;
                    given_request(raw,input_address,8'(i*per_uop+input_idx),8'(input_idx),
                        16'(3 << input_address[3:0]));
                end
            end
            for(int unsigned j=0;j<per_uop;j++) begin
                element=i*per_uop+j;
                if(!tr.vec_table.get_access(element,1,access) || (i==head_idx && j==3)) continue;
                address=tr.src_0+access.offset;
                raw.allocation=0;raw.sample_seq=15;raw.vaddr=address;
                raw.elem_idx=8'(element);raw.elem_inside=8'(j);raw.mask=16'(3 << address[3:0]);raw.reg_offset=0;
                raw.miss_paddr=address[47:0];
                if(address[47:6]==(48'h80001000>>6)) raw.mshr_id=3;
                else if(address[47:6]==(48'h80001040>>6)) raw.mshr_id=5;
                else if(address[47:6]==(48'h80001100>>6)) raw.mshr_id=7;
                else raw.mshr_id=9;
                raw.mshr_generation=mon.mshr_owner[raw.mshr_id].generation;raw.mshr_allocation_sample=11;
                raw.external_miss=!(i<head_idx || (i==head_idx && (hits==2 || (hits==1 && j==0))));
                raw.handled_by_mshr=raw.external_miss;send_raw(raw);
                if(i==head_idx && j==6) miss=raw;
            end
            if(i<head_idx || budget==0) begin
                ev=event_for(MEMBLOCK_VEC_WRITEBACK,0,i);ev.lq_start=rt.uop[i].lq_start;
                require(data.apply_vector_runtime_event(ev)==MEMBLOCK_VEC_APPLIED,"mixed prefix/tail WB");
            end
        end
        for(int unsigned i=0;i<head_idx;i++) begin
            for(int unsigned offset=0;offset<rt.range_size;offset++)
                ctrl.settle_vector_entry(0,ctrl.advance_lq_key(rt.uop[i].lq_start,offset),'0);
            ctrl.release_lq(rt.range_size);
        end
        other=install(1);route_members(1);data.main_table_ready=0;
        item=data.vector_unordered_issue_q[0];
        require(item.uid==1 && data.reserve_vector_issue(item,0,ctrl.lq_deq_ptr,1),"mixed younger held");
        watchdog=memblock_vector_dispatch_xaction::type_id::create("mixed_mab_watchdog");
        watchdog.scheduler=scheduler;watchdog.warn_cycles=6000;watchdog.memblock_dispatch_ready_timeout=5000;
        watchdog.item_by_lane[0]=item;watchdog.occupied[0]=1;held=watchdog;
        progress_errors.count=0;errors.expected=0;
        provider=new();data.vector_external_provider=provider;foreach(records[i]) records[i]='0;
        publish_group(15);
        foreach(records[i]) if(i==3 || i==5) begin
            memblock_sync_pkg::vector_external_a[i]='{valid:1,source:4'(i),line_addr:mon.mshr_owner[i].line_addr,
                accept_sample:14,mshr_generation:mon.mshr_owner[i].generation,mshr_allocation_sample:11,
                raw_version:memblock_sync_pkg::vector_flow_observation_version};
            records[i].valid=1;records[i].phase=MEMBLOCK_EXTERNAL_QUEUED;records[i].source=4'(i);
            records[i].line_addr=mon.mshr_owner[i].line_addr;records[i].accept_sample=14;
            records[i].token=i==3 ? 1126 : 1127;records[i].source_generation=2;
            records[i].reset_epoch=mem_access_base_sequence::l2_response_reset_epoch;
            records[i].owner_generation=mem_access_base_sequence::dcache_owner_generation;
        end
        pressure_sample='0;pressure_sample.pipe_ready=1;pressure_sample.threshold_valid=1;
        pressure_sample.head_uop_idx=7'(head_idx);pressure_sample.held_valid=1;
        pressure_sample.held_rob_value=1;pressure_sample.held_fuop=other.fuOpType;
        pressure_capture[1]='0;mon.decode_lane_merge_pressure(pressure_sample,0,pressure_capture[0]);
        require(pressure_capture[0].valid,"mixed real pressure decoder");
        mab_sample='0;foreach(mab_admissions[i]) mab_admissions[i]='0;foreach(mab_elements[i]) mab_elements[i]='0;
        mab_admissions[0]='0;mab_admissions[0].valid=1;mab_admissions[0].ready=1;mab_admissions[0].isvec=1;
        mab_admissions[0].slot=4'(allocation.slot);mab_admissions[0].pdest=allocation.pdest;
        mab_admissions[0].hw_uop_idx=7'(head_idx);mab_admissions[0].elem_idx=8'(head_idx*per_uop+3);
        mab_admissions[0].elem_inside=3;mab_admissions[0].vaddr=50'h8000103f;
        mab_admissions[0].fullva=64'h8000103f;
        mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(12);
        mab_sample.owner=mab_admissions[0];mab_sample.owner.ready=0;mab_admissions[0]='0;
        mab_sample.state=2;mab_sample.request_valid=1;mab_sample.request_ready=1;
        mab_sample.request_pdest=allocation.pdest;mab_sample.request_hw_uop=7'(head_idx);
        mab_sample.request_vaddr=50'h8000103f;mab_sample.request_fullva=64'h8000103f;mab_sample.request_mask=16'h8000;
        mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(13);
        mab_sample.state=3;mab_sample.request_valid=0;mab_sample.request_ready=0;
        mab_sample.response_valid=1;mab_sample.response_from_mab=1;
        mab_sample.response_pdest=allocation.pdest;mab_sample.response_hw_uop=7'(head_idx);
        mab_sample.response_vaddr=50'h8000103f;mab_sample.response_fullva=64'h8000103f;
        mab_sample.causes=11'h10;mab_sample.handled=1;mab_sample.trigger=4'hf;
        mab_sample.mshr=3;mab_sample.paddr=48'h8000103f;
        mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(15);
        mon.publish_lane_merge_pressure(pressure_capture,15);memblock_sync_pkg::record_normal_wait_freeze();
        require(rt.load_flow_budget[head_idx]==7 && rt.external_key_count[head_idx]==6,
            $sformatf("mixed budget not six regular plus one MAB multi=%0b head=%0d range=%0d budget=%0d keys=%0d",
                multi,head_idx,rt.range_size,rt.load_flow_budget[head_idx],rt.external_key_count[head_idx]));
        require(!watchdog.normal_lq_head_external_wait_expected() &&
            !watchdog.normal_head_member_external_wait_expected() &&
            !watchdog.ordered_mab_oldest_external_wait_expected(),"old proofs unexpectedly covered mixed MAB");
        require(watchdog.normal_head_mab_external_wait_expected(),"mixed MAB complete proof rejected");
        require(!memblock_sync_pkg::vector_ordered_element[fire_lane].valid,"normal MAB borrowed ordered receipt");
        begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end
    endtask
    // 抽象职责：沿生产part切换撤销旧响应，再输入高片自己的真实地址和队列身份。
    task normal_mixed_mab_high_part(input bit older_a=0,input bit reuse_current=0);
        if(!reuse_current) normal_mixed_mab_fixture(0,0,0,1,older_a ? 0 : 2);
        mab_sample.state=2;mab_sample.cur_ptr=1;mab_sample.response_valid=0;
        mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(16);
        mon.publish_lane_merge_pressure(pressure_capture,16);memblock_sync_pkg::record_normal_wait_freeze();
        require(!watchdog.normal_head_mab_external_wait_expected() && !memblock_sync_pkg::vector_mab_binding.valid,
            "mixed part switch retained low response binding");
        age=100;watchdog.idle_count=100;settle();begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end
        require(age==101 && watchdog.idle_count==101,"mixed unproved part switch counted progress");
        if(!older_a) begin
            // 普通访问都已hit完成，撤掉原high-line MSHR后才建立新source，避免同line双活MSHR夹具。
            mon.mshr_owner[5].valid=0;records[5].valid=0;
            mon.mshr_owner[4]='{valid:1,line_addr:48'h80001040,generation:5,allocation_sample:17};
            mon.mshr_generation[4]=5;
        end
        mab_sample.request_valid=1;mab_sample.request_ready=1;
        mab_sample.request_vaddr=50'h80001040;mab_sample.request_mask=1;
        mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(17);
        if(!older_a) begin
            memblock_sync_pkg::vector_external_a[4]='{valid:1,source:4,line_addr:48'h80001040,accept_sample:17,
                mshr_generation:5,mshr_allocation_sample:17,raw_version:memblock_sync_pkg::vector_flow_observation_version};
            records[4]=records[3];records[4].source=4;records[4].line_addr=48'h80001040;
            records[4].accept_sample=17;records[4].token=2226;records[4].source_generation=3;
        end
        mab_sample.state=3;mab_sample.request_valid=0;mab_sample.request_ready=0;
        mab_sample.response_valid=1;mab_sample.response_vaddr=50'h80001040;mab_sample.response_fullva=64'h80001040;
        mab_sample.mshr=older_a ? 5 : 4;mab_sample.paddr=48'h80001040;
        mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(18);
        mon.publish_lane_merge_pressure(pressure_capture,18);memblock_sync_pkg::record_normal_wait_freeze();
        require(mab_sample.request_fullva==64'h8000103f && watchdog.normal_head_mab_external_wait_expected(),
            "mixed high part confused request fullva or inherited low source");
        age=4999;watchdog.idle_count=5999;settle();begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end
        require(age==4999 && watchdog.idle_count==5999 &&
            memblock_sync_pkg::vector_mab_binding.source==(older_a ? 5 : 4),"mixed high part invalid WAIT");
    endtask
    // 抽象职责：同一有效基线逐项破坏证据，必须仍在原5000/6000报严格预期错误。
    task mixed_mab_boundary(input string message);
        require(!watchdog.normal_head_mab_external_wait_expected(),message);
        age=4999;expect_boundary(message);macro_boundary(message);
    endtask
    function string mixed_first_key(input int unsigned idx=0);
        foreach(rt.external_dependencies[key])
            if(key.len()>1 && key.getc(0)==8'h30+idx) return key;
        `uvm_fatal("VEC_RUNTIME_TEST","mixed fixture has no requested ordinary key")
        return "";
    endfunction
    // 抽象职责：正常/去重/严格拒绝/生命周期均在真实RAND_EN1内执行；软件事件不计真实DUT轮次。
    task test_normal_mixed_mab_wait();
        memblock_vector_external_dependency_t dep;
        memblock_sync_pkg::dispatch_raw_vec_flow_t raw;
        memblock_lq_map_key_t owner_key;
        process diagnostic_process;
        string key,changed_key,random_before;
        int unsigned keys_before,completed_before,wb_before,released_before;
        longint unsigned part_before;
        require(seq_csr_common::enq_per_cycle_rand_en,"mixed suite requires real RAND_EN1");
        normal_mixed_mab_fixture();age=4999;watchdog.idle_count=5999;
        keys_before=rt.external_dependencies.num();completed_before=rt.completed_load_flow_count;
        wb_before=rt.written_back_count;released_before=rt.released_count;
        part_before=memblock_sync_pkg::vector_mab.part_generation;
        for(int unsigned i=0;i<7000;i++) begin
            mab_sample.state=2;mab_sample.request_valid=1;mab_sample.request_ready=1;mab_sample.response_valid=0;
            mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(16+i*2);
            mab_sample.state=3;mab_sample.request_valid=0;mab_sample.request_ready=0;mab_sample.response_valid=1;
            mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(17+i*2);
            mon.publish_lane_merge_pressure(pressure_capture,tick);memblock_sync_pkg::record_normal_wait_freeze();
            diagnostic_process=process::self();random_before=diagnostic_process.get_randstate();
            settle();begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end
            require(age==4999 && watchdog.idle_count==5999 && errors.expected==0 && progress_errors.count==0,
                "mixed repeated MISS failed old timer boundaries");
            require(diagnostic_process.get_randstate()==random_before,"mixed WAIT changed caller RNG");
        end
        require(rt.external_dependencies.num()==keys_before && rt.completed_load_flow_count==completed_before &&
            rt.written_back_count==wb_before && rt.released_count==released_before &&
            memblock_sync_pkg::vector_mab.part_generation==part_before,"mixed repeated MISS manufactured progress");
        normal_mixed_mab_fixture(0,0,0,0);require(watchdog.normal_head_mab_external_wait_expected(),"mixed original fire lane0 rejected");
        normal_mixed_mab_fixture(1,1,1,1);require(watchdog.normal_head_mab_external_wait_expected(),"mixed eight DATA wrapped prefix rejected");
        normal_mixed_mab_fixture(1,0,1,0,1);require(watchdog.normal_head_mab_external_wait_expected(),"mixed nonzero head direct hit rejected");
        normal_mixed_mab_fixture(0,0,0,1,2);require(rt.load_flow_completed[0]==6 &&
            watchdog.normal_head_mab_external_wait_expected(),"mixed sole remaining MAB rejected");
        for(int unsigned mode=0;mode<72;mode++) begin
            normal_mixed_mab_fixture();key=mixed_first_key();dep=rt.external_dependencies[key];
            owner_key=rob_order_util::lq_to_map_key(rt.uop[0].lq_start);
            case(mode)
                0:memblock_sync_pkg::vector_mab.valid=0;
                1:memblock_sync_pkg::vector_mab.poisoned=1;
                2:memblock_sync_pkg::vector_mab.has_miss=0;
                3:memblock_sync_pkg::vector_mab.request_seen=0;
                4:memblock_sync_pkg::vector_mab.part_generation=0;
                5:memblock_sync_pkg::vector_mab.owner.valid=0;
                6:memblock_sync_pkg::vector_mab.owner.rob_flag^=1;
                7:memblock_sync_pkg::vector_mab.owner.rob_value++;
                8:memblock_sync_pkg::vector_mab.owner.uop_idx++;
                9:memblock_sync_pkg::vector_mab.owner.pdest++;
                10:memblock_sync_pkg::vector_mab.owner.slot=5;
                11:memblock_sync_pkg::vector_mab.owner.merge_generation++;
                12:memblock_sync_pkg::vector_mab.owner.allocation_sample++;
                13:memblock_sync_pkg::vector_mab.owner.raw_version++;
                14:memblock_sync_pkg::vector_mab.owner.reset_epoch++;
                15:memblock_sync_pkg::vector_mab.owner.incarnation=0;
                16:memblock_sync_pkg::vector_mab.request_mask=0;
                17:memblock_sync_pkg::vector_mab.sample_seq--;
                18:memblock_sync_pkg::vector_mab.first_request_sample=0;
                19:memblock_sync_pkg::vector_mab.first_request_sample=memblock_sync_pkg::vector_mab.owner.allocation_sample-1;
                20:memblock_sync_pkg::vector_mab.request_sample=16;
                21:memblock_sync_pkg::vector_mab.first_miss_sample=12;
                22:memblock_sync_pkg::vector_mab.miss_sample=16;
                23:memblock_sync_pkg::vector_mab.request_fullva++;
                24:memblock_sync_pkg::vector_mab.mshr_id=4;
                25:memblock_sync_pkg::vector_mab.mshr_generation++;
                26:memblock_sync_pkg::vector_mab.mshr_allocation_sample++;
                27:memblock_sync_pkg::vector_mab.miss_paddr+=64;
                28:records[3].phase=MEMBLOCK_EXTERNAL_DRIVEN;
                29:records[3].phase=MEMBLOCK_EXTERNAL_UNKNOWN;
                30:records[3].valid=0;
                31:memblock_sync_pkg::vector_external_a[3].valid=0;
                32:memblock_sync_pkg::vector_external_a[3].accept_sample=10;
                33:memblock_sync_pkg::vector_mshr_validity[3].generation++;
                34:memblock_sync_pkg::vector_mshr_validity[3].valid=0;
                35:memblock_sync_pkg::vector_diag_merge_revoked[4]=1;
                36:memblock_sync_pkg::vector_diag_mshr_revoked[3]=1;
                37:rt.load_flow_budget_valid[0]=0;
                38:rt.load_flow_budget[0]=8;
                39:rt.external_key_count[0]=5;
                40:rt.external_completed_count[0]=1;
                41:rt.external_diagnostic_invalid[0]=1;
                42:rt.load_flow_allocation[0].valid=0;
                43:rt.load_flow_allocation[0].uid=1;
                44:rt.load_flow_allocation[0].dynamic_epoch++;
                45:rt.load_flow_allocation[0].allocation.generation++;
                46:memblock_sync_pkg::vector_merge_validity[4].generation++;
                47:data.vec_range_owner_by_lq[owner_key].offset++;
                48:rt.external_dependencies.delete(key);
                49:begin rt.external_dependencies.delete(key);rt.external_dependencies["junk"]=dep;end
                50:begin dep.miss.pdest++;rt.external_dependencies[key]=dep;end
                51:begin dep.has_miss=0;rt.external_dependencies[key]=dep;end
                52:memblock_sync_pkg::vector_external_capture_valid=0;
                53:memblock_sync_pkg::vector_diag_freeze_valid=0;
                54:data.flush_in_progress=1;
                55:data.active_redirect.valid=1;
                56:data.get_status(0).fault=1;
                57:rt.uop[0].issue_pending=1;
                58:rt.uop[0].send_reserved=1;
                59:rt.uop[0].fire_count=0;
                60:rt.uop[0].last_fire_sample_seq=12;
                61:rt.uop[0].written_back=1;
                62:data.vec_range_owner_by_lq[owner_key].dynamic_epoch++;
                63:begin end
                64:records[3].token++;
                65:records[3].source_generation++;
                66:records[3].reset_epoch++;
                67:records[3].owner_generation++;
                68:records[5].phase=MEMBLOCK_EXTERNAL_DRIVEN;
                69:records[5].token++;
                70:memblock_sync_pkg::vector_mshr_validity[5].generation++;
                71:memblock_sync_pkg::vector_external_a[3].source=4;
            endcase
            response_snapshot(mode==63);mixed_mab_boundary($sformatf("invalid mixed gate%0d bypassed old timers",mode));
        end
        // 人工预算6会别名到旧normal完整六键合同；只验新分支拒绝，不改变旧充分证明。
        normal_mixed_mab_fixture();rt.load_flow_budget[0]=6;
        require(!watchdog.normal_head_mab_external_wait_expected(),"mixed new branch accepted budget alias");
        require(watchdog.normal_lq_head_external_wait_expected(),"mixed work changed old normal qualification");
        // 完整六字段键与MAB元素重复，不因MISS或无先MISS的完成hit而漏去重。
        for(int unsigned completed=0;completed<2;completed++) begin
            normal_mixed_mab_fixture(0,0,0,1,completed ? 2 : 0);key=mixed_first_key();dep=rt.external_dependencies[key];
            rt.external_dependencies.delete(key);
            changed_key="0:8000103f:3:3:8000:0";
            if(!completed) begin
                dep.miss.vaddr=64'h8000103f;dep.miss.elem_idx=3;dep.miss.elem_inside=3;
                dep.miss.mask=16'h8000;dep.miss.mshr_id=3;dep.miss.mshr_generation=3;
                dep.miss.miss_paddr=48'h8000103f;dep.bound=0;dep.response='0;
            end
            rt.external_dependencies[changed_key]=dep;
            mixed_mab_boundary("MAB same element counted twice as ordinary key");
        end
        for(int unsigned mode=0;mode<3;mode++) begin
            normal_mixed_mab_fixture(0,0,0,1,2);key=mixed_first_key();dep=rt.external_dependencies[key];
            rt.external_dependencies.delete(key);
            changed_key=mode==0 ? {key,"z"} : (mode==1 ? "0:80001039:100:0:600:0" : {"0",key});
            rt.external_dependencies[changed_key]=dep;mixed_mab_boundary("noncanonical completed key bypassed wait");
        end
        for(int unsigned mode=0;mode<6;mode++) begin
            normal_mixed_mab_fixture(1,1,1);key=mixed_first_key(2);
            case(mode)
                0:rt.uop[2].fire_count=0;
                1:rt.uop[2].issue_pending=1;
                2:rt.load_flow_allocation[2].valid=0;
                3:rt.external_key_count[2]--;
                4:rt.uop[0].released_mask=0;
                5:rt.external_dependencies.delete(key);
            endcase
            mixed_mab_boundary($sformatf("mixed successor/prefix gate%0d bypassed timers",mode));
        end
        for(int unsigned mode=0;mode<4;mode++) begin
            normal_mixed_mab_fixture();
            case(mode)
                0:pressure_sample.threshold_valid=0;
                1:pressure_sample.buffer_allocated=1;
                2:pressure_sample.pipe_valid=1;
                3:pressure_sample.held_rob_value=0;
            endcase
            mon.decode_lane_merge_pressure(pressure_sample,0,pressure_capture[0]);
            mon.publish_lane_merge_pressure(pressure_capture,15);
            require(watchdog.normal_head_mab_external_wait_expected(),"invalid lane pressure destroyed head proof");
            age=4999;expect_boundary("mixed lane borrowed invalid local pressure");
        end
        normal_mixed_mab_high_part();normal_mixed_mab_high_part(1);
        normal_mixed_mab_fixture(0,0,0,1,2);records[3].token++;response_snapshot();
        mixed_mab_boundary("mixed MAB response token changed");
        require(memblock_sync_pkg::vector_mab_binding.poisoned,"mixed token conflict failed sticky poison");
        records[3].token--;response_snapshot();mixed_mab_boundary("restored old token cleared poison");
        normal_mixed_mab_high_part(1,1);require(!memblock_sync_pkg::vector_mab_binding.poisoned,
            "formal new part failed poison recovery");
        normal_mixed_mab_fixture();mon.note_normal_merge_allocation(4,1);memblock_sync_pkg::record_normal_wait_freeze();
        mixed_mab_boundary("new ALLOC borrowed mixed old owner");
        normal_mixed_mab_fixture();require(!mon.begin_flow_observation(0),"mixed stop capture");
        require(!memblock_sync_pkg::vector_mab_binding.valid && !memblock_sync_pkg::vector_mab.valid,
            "stop capture retained mixed MAB binding");mixed_mab_boundary("mixed stopped capture bypassed timers");
        require(mon.begin_flow_observation(1),"mixed capture resume");
        require(!watchdog.normal_head_mab_external_wait_expected(),"capture resume reconstructed absent formal allocation");
        normal_mixed_mab_fixture();memblock_sync_pkg::vector_flow_observation_version++;
        memblock_sync_pkg::invalidate_vector_external_observation();mixed_mab_boundary("raw clear retained mixed proof");
        normal_mixed_mab_fixture();mab_sample.owner.valid=0;
        mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(16);
        mon.publish_lane_merge_pressure(pressure_capture,16);memblock_sync_pkg::record_normal_wait_freeze();
        require(!watchdog.normal_head_mab_external_wait_expected(),"MAB exit retained mixed wait");
        normal_mixed_mab_fixture();raw=miss;raw.external_miss=0;raw.sample_seq=16;send_raw(raw);
        publish_mab_group(16);mon.publish_lane_merge_pressure(pressure_capture,16);memblock_sync_pkg::record_normal_wait_freeze();
        watchdog.idle_count=5999;begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end
        require(watchdog.idle_count==0,"real mixed ordinary FLOW failed original progress clear");
        `uvm_info("VEC_NORMAL_MIXED_MAB_SOFT","mixed ordinary/MAB ownership, exact responses, old timers and RNG PASS;software only",UVM_LOW)
    endtask
    function void macro_fixture(input int unsigned current=0,input int unsigned budget=8,input bit fof=0,input bit mab=0,
        input int unsigned lane=0,input int unsigned fault_prefix_count=0);
        main_control_transaction tr,other;
        memblock_vec_issue_item_t item;
        memblock_vec_runtime_event_t ev;
        reset_fixture();tr=install(0,fof ? MEMBLOCK_VEC_FORM_FOF : MEMBLOCK_VEC_FORM_NORMAL,
            0,2,8,0,MEMBLOCK_VEC_MODE_INDEXED_ORDERED);
        route_members(0);rt=data.vec_runtime_table[0];
        require(rt.data_uop_num==4 && (fof ? rt.is_fof : rt.is_ordered),"four head-gated DATA required");
        for(int unsigned i=0;i<=current;i++) begin
            item=data.vector_ordered_issue_q[0];
            require(data.reserve_vector_issue(item,lane,ctrl.lq_deq_ptr,1),"ordered reservation");
            accept_item(item,lane,10);
            if(i<current) begin
                ev=event_for(i<fault_prefix_count ? MEMBLOCK_VEC_FAULT : MEMBLOCK_VEC_WRITEBACK,0,i);
                require(data.apply_vector_runtime_event(ev)==MEMBLOCK_VEC_APPLIED,"prefix result");
                if(i<fault_prefix_count) begin
                    // 仅软件输入的WB采样凭据；执行及异常汇总由上面的正式FAULT API产生。
                    rt.uop[i].wb_snapshot='{default:'0};
                    rt.uop[i].wb_snapshot.valid=1;rt.uop[i].wb_snapshot.vec_wen=1;
                    rt.uop[i].wb_snapshot.rob_flag=rt.rob_key.flag;
                    rt.uop[i].wb_snapshot.rob_value=rt.rob_key.value;
                    rt.uop[i].wb_snapshot.vuop_idx=7'(i);
                    rt.uop[i].wb_snapshot.pdest=tr.vec_table.uop[i].pdest;
                    rt.uop[i].wb_snapshot.exception_vec=ev.exception_vec;
                    rt.uop[i].wb_snapshot.data=ev.wb_data;
                    rt.uop[i].wb_snapshot.trigger=4'hf;
                    rt.uop[i].wb_snapshot.sample_seq=11;
                    rt.uop[i].wb_snapshot.sample_flush_epoch=rt.activation_flush_epoch;
                end
                // 只限软件夹具的人工前缀merge凭据，真实路径仍由adapter观察。
                if(fof) rt.uop[i].fof_merge_seen=1;
                for(int unsigned offset=0;offset<rt.range_size;offset++)
                    ctrl.settle_vector_entry(0,ctrl.advance_lq_key(rt.uop[i].lq_start,offset),'0);
                ctrl.release_lq(rt.range_size);
            end
        end
        other=install(1);route_members(1);data.main_table_ready=0;
        adapter=dispatch_monitor_event_adapter::type_id::create("ordered_macro_adapter");
        require(mon.begin_flow_observation(1),"macro capture begin");
        foreach(mon.slot_valid[i]) mon.slot_valid[i]=0;
        mon.new_mshr_mask='0;
        allocation='{default:'0};allocation.allocation=1;allocation.slot=4;allocation.generation=1;
        allocation.allocation_sample=10;allocation.sample_seq=10;allocation.flow_budget=5'(budget);
        allocation.uop_idx=7'(current);allocation.pdest=tr.vec_table.uop[current].pdest;
        allocation.sample_flush_epoch=rt.activation_flush_epoch;
        allocation.observation_version=memblock_sync_pkg::vector_flow_observation_version;
        send_raw(allocation);
        if(!mab) begin
            given_request(allocation,64'h80001000,0,0,15);
            if(budget==2) given_request(allocation,64'h80001008,1,0,15);
        end
        sample='0;sample.allocated=1;sample.pipe_valid=1;sample.pipe_ready=0;sample.buffer_ready=0;
        sample.pdest=allocation.pdest;sample.uop_idx=allocation.uop_idx;sample.slot=4;
        sample.held_valid=1;sample.held_ready=0;sample.held_rob_value=1;
        foreach(captured[i]) captured[i]='0;
        mon.decode_lane_blocker(sample,0,captured[lane]);
        mon.captured_ordered_wait=2'b1<<lane;
        mon.mshr_owner[3]='{valid:1,line_addr:48'h80001000,generation:3,allocation_sample:11};
        publish_group(15);
        memblock_sync_pkg::vector_external_a[3]='{valid:1,source:3,line_addr:48'h80001000,
            accept_sample:14,mshr_generation:3,mshr_allocation_sample:11,
            raw_version:memblock_sync_pkg::vector_flow_observation_version};
        provider=new();data.vector_external_provider=provider;
        foreach(records[i]) records[i]='0;
        records[3].valid=1;records[3].phase=MEMBLOCK_EXTERNAL_QUEUED;
        records[3].source=3;records[3].line_addr=48'h80001000;records[3].accept_sample=14;
        records[3].token=1126;records[3].source_generation=2;
        records[3].reset_epoch=mem_access_base_sequence::l2_response_reset_epoch;
        records[3].owner_generation=mem_access_base_sequence::dcache_owner_generation;
        response_snapshot();
        miss=allocation;miss.allocation=0;miss.external_miss=1;miss.handled_by_mshr=1;
        miss.mshr_id=3;miss.mshr_generation=3;miss.mshr_allocation_sample=11;
        miss.miss_paddr=48'h80001000;miss.sample_seq=15;miss.mask=15;
        miss.vaddr=64'h80001000;
        if(!mab) begin
            send_raw(miss);
            if(budget==2) begin miss.vaddr+=8;miss.elem_idx++;send_raw(miss);end
        end
        watchdog=memblock_vector_dispatch_xaction::type_id::create("ordered_macro_watchdog");
        watchdog.scheduler=scheduler;
        watchdog.warn_cycles=6000;progress_errors.count=0;
        require(fof ? data.vector_fof_lq_ready(0,current,ctrl.lq_deq_ptr,1) :
            data.vector_ordered_lq_ready(0,current,ctrl.lq_deq_ptr,1),"current not real owner of head");
        for(int unsigned i=current+1;i<rt.data_uop_num;i++)
            require(!(fof ? data.vector_fof_lq_ready(0,i,ctrl.lq_deq_ptr,1) :
                data.vector_ordered_lq_ready(0,i,ctrl.lq_deq_ptr,1)) && rt.uop[i].issue_pending,
                "successor not blocked by original head gate");
    endfunction
    // 抽象职责：在真实observer/adapter依赖夹具上核验FOF DATA等待，不借用ordered资格。
    task test_fof_wait();
        string key;
        memblock_vector_external_dependency_t dep;
        memblock_sync_pkg::dispatch_raw_vec_flow_t completed;
        memblock_lq_map_key_t owner_key;
        macro_fixture(0,2,1);
        require(!rt.is_ordered && data.vector_fof_owner_valid &&
            watchdog.fof_oldest_external_wait_expected(),"FOF complete shared-source WAIT rejected");
        watchdog.idle_count=5999;repeat(20) begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end
        require(watchdog.idle_count==5999 && progress_errors.count==0 &&
            rt.written_back_count==0 && rt.released_count==0 && rt.completed_load_flow_count==0,
            "FOF WAIT changed age or manufactured progress");
        key=rt.last_handled_miss_key[0];require(rt.external_dependencies[key].bound,"FOF MISS not bound");
        records[3].source_generation++;response_snapshot();macro_boundary("FOF bound generation changed");
        macro_fixture(1,2,1);
        require(watchdog.fof_oldest_external_wait_expected(),"FOF released merged prefix rejected");
        rt.uop[0].fof_merge_seen=0;macro_boundary("FOF prefix missing merge bypassed6000");
        // 每个负例从完整健康QUEUED基线出发；独立破坏一个门槛并验证原6000边界。
        for(int unsigned mode=0;mode<53;mode++) begin
            macro_fixture(0,2,1);key=rt.last_handled_miss_key[0];dep=rt.external_dependencies[key];
            owner_key=rob_order_util::lq_to_map_key(ctrl.lq_deq_ptr);
            case(mode)
                0:rt.uop[0].fof_merge_seen=1;
                1:data.vector_fof_owner_valid=0;
                2:data.vector_fof_uid=1;
                3:data.vector_fof_epoch++;
                4:data.vector_fof_reservation_valid=1;
                5:rt.fof_tail_prepared=0;
                6:rt.fof_tail_pending=1;
                7:rt.fof_tail_reserved=1;
                8:rt.fof_tail_issued=1;
                9:rt.fof_tail_written_back=1;
                10:rt.fof_tail_canceled=1;
                11:rt.fof_tail_fire_seen=1;
                12:rt.fof_tail_order_key_valid=1;
                13:data.vec_range_owner_by_lq[owner_key].uid=1;
                14:data.vec_range_owner_by_lq[owner_key].dynamic_epoch++;
                15:data.vec_range_owner_by_lq[owner_key].vuopIdx++;
                16:ctrl.lq_deq_ptr.value++;
                17:rt.uop[1].fire_count=1;
                18:rt.uop[1].issue_pending=0;
                19:rt.uop[1].send_reserved=1;
                20:rt.uop[1].written_back=1;
                21:rt.uop[1].released_mask=1;
                22:rt.uop[0].fire_count=0;
                23:rt.uop[0].send_reserved=1;
                24:rt.uop[0].issue_pending=1;
                25:rt.uop[0].released_mask=1;
                26:rt.load_flow_budget[0]=3;
                27:rt.load_flow_budget_valid[0]=0;
                28:rt.external_completed_count[0]=1;
                29:rt.external_diagnostic_invalid[0]=1;
                30:records[3].phase=MEMBLOCK_EXTERNAL_DRIVEN;
                31:records[3].phase=MEMBLOCK_EXTERNAL_UNKNOWN;
                32:records[3].token=0;
                33:records[3].reset_epoch++;
                34:records[3].owner_generation++;
                35:records[3].accept_sample++;
                36:records[3].valid=0;
                37:memblock_sync_pkg::vector_mshr_validity[3].generation++;
                38:memblock_sync_pkg::vector_merge_validity[4].valid=0;
                39:memblock_sync_pkg::vector_external_a[3].source=4;
                40:memblock_sync_pkg::vector_external_capture_valid=0;
                41:memblock_sync_pkg::vector_external_capture_sample=10;
                42:begin dep.miss.generation++;rt.external_dependencies[key]=dep;end
                43:begin dep.miss.sample_seq=20;rt.external_dependencies[key]=dep;end
                44:rt.fault_count=1;
                45:rt.replay_pending_count=1;
                46:rt.enqueued_count--;
                47:rt.uop[1].range_confirmed=0;
                48:data.flush_in_progress=1;
                49:data.active_redirect.valid=1;
                50:watchdog.scheduler=null;
                51:rt.is_fof=0;
                52:rt.is_store=1;
            endcase
            response_snapshot();
            require(!watchdog.fof_oldest_external_wait_expected(),$sformatf("FOF invalid mode%0d",mode));
            macro_boundary($sformatf("FOF invalid mode%0d bypassed6000",mode));
        end
        macro_fixture(0,2,1);response_snapshot(1);macro_boundary("FOF D backpressure bypassed6000");
        macro_fixture(0,2,1);provider.invalidate(this);macro_boundary("FOF provider invalid bypassed6000");
        macro_fixture(0,2,1);
        completed=miss;completed.external_miss=0;completed.sample_seq=16;send_raw(completed);
        memblock_sync_pkg::dut_sample_seq=16;publish_group(16);response_snapshot();
        require(watchdog.fof_oldest_external_wait_expected(),"FOF remaining one MISS rejected");
        begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end watchdog.idle_count=5999;
        begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end require(watchdog.idle_count==5999,"FOF MISS reset age");
        completed.vaddr-=8;completed.elem_idx=0;send_raw(completed);
        require(!watchdog.fof_oldest_external_wait_expected(),"FOF completed budget retained WAIT");
        begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end require(watchdog.idle_count==0,"FOF real FLOW did not reset age");
        macro_boundary("FOF merge/WB/tail phase bypassed6000");
        memblock_sync_pkg::dut_sample_seq=15;
        `uvm_info("VEC_FOF_MACRO_WAIT_SOFT","shared source, prefix, 53 invalid gates and original timeout boundaries PASS",UVM_LOW)
    endtask
    // 抽象职责：建立真实格式的FOF未获MSHR容量拒绝夹具；可选附带年轻held以核验lane入口。
    // 人工输入只进入正式observer/adapter/decoder，不驱动DUT或修改随机/资源事实。
    function void fof_capacity_fixture(input bit with_held=0,input int unsigned held_lane=0);
        main_control_transaction tr,tr1;
        memblock_vec_issue_item_t item;
        memblock_sync_pkg::vector_capacity_pipe_sample_t pipe_sample;
        memblock_sync_pkg::vector_external_a_t empty_a;
        memblock_vector_service_window_t window;
        reset_fixture();
        mon.invalidate_slots();
        captured[0]='0;captured[1]='0;pressure_capture[0]='0;pressure_capture[1]='0;
        tr=install(0,MEMBLOCK_VEC_FORM_FOF,0,2,8,0,MEMBLOCK_VEC_MODE_UNIT_STRIDE);
        route_members(0);rt=data.vec_runtime_table[0];
        require(rt.data_uop_num==4 && rt.is_fof && !rt.is_ordered && !rt.is_store,
            "FOF capacity fixture requires FOF macro");
        item=data.vector_ordered_issue_q[0];
        require(item.uid==0 && item.vuopIdx==0 &&
            data.reserve_vector_issue(item,0,ctrl.lq_deq_ptr,1),"FOF capacity head reserve");
        accept_item(item,0,10);
        if(with_held) begin
            tr1=install(1,MEMBLOCK_VEC_FORM_NORMAL,0,1,4);
            route_members(1);data.main_table_ready=0;
            item=data.vector_unordered_issue_q[$];
            require(item.uid==1 && data.reserve_vector_issue(item,held_lane,ctrl.lq_deq_ptr,1),
                "FOF capacity held reserve");
        end
        watchdog=memblock_vector_dispatch_xaction::type_id::create("fof_capacity_watchdog");
        watchdog.scheduler=scheduler;watchdog.warn_cycles=6000;progress_errors.count=0;
        if(with_held) begin
            watchdog.item_by_lane[held_lane]=item;watchdog.occupied[held_lane]=1;
            watchdog.memblock_dispatch_ready_timeout=5000;held=watchdog;
        end
        adapter=dispatch_monitor_event_adapter::type_id::create("fof_capacity_adapter");
        require(mon.begin_flow_observation(1),"FOF capacity capture begin");
        foreach(mon.slot_valid[i]) mon.slot_valid[i]=0;
        mon.new_mshr_mask='0;
        allocation='{default:'0};allocation.allocation=1;allocation.slot=4;allocation.generation=1;
        allocation.allocation_sample=10;allocation.sample_seq=10;allocation.flow_budget=1;
        allocation.uop_idx=0;allocation.pdest=tr.vec_table.uop[0].pdest;
        allocation.sample_flush_epoch=rt.activation_flush_epoch;
        allocation.observation_version=memblock_sync_pkg::vector_flow_observation_version;
        send_raw(allocation);
        given_request(allocation,64'h80001000,0,0,16'h00ff,0,4);
        require(rt.load_request_receipt_count[0]==1 && rt.load_flow_budget[0]==1 &&
            rt.external_key_count[0]==0 && rt.external_completed_count[0]==0 &&
            rt.load_flow_completed[0]==0 && rt.external_dependencies.num()==0,
            "FOF capacity fixture initial ledger");
        foreach(records[i]) records[i]='0;
        provider=new();data.vector_external_provider=provider;
        empty_a='0;
        for(int unsigned i=0;i<16;i++) mon.observe_external_mshr(i,0,0,0,0,0,0);
        for(int unsigned i=0;i<16;i++)
            mon.observe_external_mshr(i,0,1,0,1,48'h80008000+48'(i)*64,48'h80008000+48'(i)*64);
        mon.publish_external_dependencies(14,empty_a);
        for(int unsigned i=0;i<16;i++) mon.new_mshr_mask[i]=0;
        memblock_sync_pkg::vector_external_a[3]='{valid:1,source:3,line_addr:48'h800080c0,
            accept_sample:15,mshr_generation:mon.mshr_owner[3].generation,mshr_allocation_sample:14,
            raw_version:memblock_sync_pkg::vector_flow_observation_version};
        records[3]='{valid:1,phase:MEMBLOCK_EXTERNAL_QUEUED,source:3,line_addr:48'h800080c0,
            accept_sample:15,token:2200,source_generation:1,
            reset_epoch:mem_access_base_sequence::l2_response_reset_epoch,
            owner_generation:mem_access_base_sequence::dcache_owner_generation};
        mon.observe_capacity_resources(16'hffff,16'b0);
        pipe_sample='0;pipe_sample.valid=1;pipe_sample.fire=1;pipe_sample.isvec=1;pipe_sample.is_fof=1;
        pipe_sample.rob_flag=allocation.rob_flag;pipe_sample.rob_value=allocation.rob_value;
        pipe_sample.pdest=allocation.pdest;pipe_sample.slot=4;pipe_sample.elem=0;pipe_sample.inside_idx=0;
        pipe_sample.vaddr=64'h80001000;pipe_sample.paddr=48'h80001000;
        pipe_sample.mask=16'h00ff;pipe_sample.offset=0;pipe_sample.aligned_type=4;
        pipe_sample.cache_valid=1;pipe_sample.real_miss=1;pipe_sample.no_mshr=1;
        mon.observe_capacity_reject(pipe_sample);
        memblock_sync_pkg::dut_sample_seq=16;
        publish_group(16);
        mon.publish_capacity_observation(16);mon.finish_external_publication(16);
        memblock_sync_pkg::record_normal_wait_freeze();
        response_snapshot();
        window='{valid:1,sample_seq:16,raw_version:memblock_sync_pkg::vector_flow_observation_version,
            reset_epoch:mem_access_base_sequence::l2_response_reset_epoch,
            owner_generation:mem_access_base_sequence::dcache_owner_generation,service_cycle:80,due_cycle:1080};
        provider.publish_service_window(this,window);
        require(memblock_sync_pkg::vector_capacity_reject[4].valid &&
            memblock_sync_pkg::vector_capacity_reject[4].is_fof &&
            memblock_sync_pkg::vector_capacity_full && memblock_sync_pkg::vector_capacity_sample==16 &&
            memblock_sync_pkg::vector_external_capture_sample==16,
            "FOF capacity reject not published");
        if(with_held) begin
            pressure_sample='0;pressure_sample.pipe_ready=1;pressure_sample.threshold_valid=1;
            pressure_sample.head_rob_flag=rt.rob_key.flag;pressure_sample.head_rob_value=rt.rob_key.value;
            pressure_sample.head_uop_idx=0;
            pressure_sample.held_valid=1;pressure_sample.held_ready=0;
            pressure_sample.held_rob_flag=tr1.robIdx_flag;pressure_sample.held_rob_value=tr1.robIdx_value;
            pressure_sample.held_uop_idx=item.vuopIdx;pressure_sample.held_fuop=tr1.fuOpType;
            foreach(pressure_capture[i]) pressure_capture[i]='0;
            mon.decode_lane_merge_pressure(pressure_sample,0,pressure_capture[held_lane]);
            require(pressure_capture[held_lane].valid,"FOF capacity lane pressure decode");
            mon.publish_lane_merge_pressure(pressure_capture,16);
            memblock_sync_pkg::record_normal_wait_freeze();
            void'(watchdog.dispatch_lane_blocker_progress(held_lane,1,16));
            age=4999;
        end
    endfunction
    // 每拍刷新同代资源/服务窗口，不制造请求、FLOW或进展；用于验证FOF lane年龄保持。
    function void fof_capacity_publish_tick(input longint unsigned at_sample);
        memblock_sync_pkg::vector_external_a_t empty_a;
        memblock_vector_service_window_t window;
        empty_a='0;
        memblock_sync_pkg::dut_sample_seq=at_sample;
        mon.observe_capacity_resources(16'hffff,16'b0);
        mon.publish_external_dependencies(at_sample,empty_a);
        mon.publish_lane_merge_pressure(pressure_capture,at_sample);
        mon.publish_capacity_observation(at_sample);
        mon.finish_external_publication(at_sample);
        memblock_sync_pkg::record_normal_wait_freeze();
        tick=at_sample;
        response_snapshot();
        window='{valid:1,sample_seq:at_sample,raw_version:memblock_sync_pkg::vector_flow_observation_version,
            reset_epoch:mem_access_base_sequence::l2_response_reset_epoch,
            owner_generation:mem_access_base_sequence::dcache_owner_generation,
            service_cycle:at_sample+64,due_cycle:at_sample+65+(at_sample%999)};
        provider.publish_service_window(this,window);
    endfunction
    // 抽象职责：核验FOF未获MSHR容量等待的lane/macro正例、隔离、生命周期和逐项负例。
    task test_fof_capacity_wait();
        memblock_vector_service_window_t saved_window;
        memblock_sync_pkg::dispatch_raw_vec_flow_t pending[$];
        vector_merge_observer_pkg::vector_merge_observer_monitor::load_request_sample_t request_sample;
        vector_merge_observer_pkg::vector_merge_observer_monitor::load_feedback_sample_t feedback_sample;
        vector_merge_observer_pkg::vector_merge_observer_monitor::load_allocation_sample_t alloc_sample;
        memblock_lq_map_key_t owner_key;
        string logical_key,completion_key;
        logical_key=$sformatf("%0d:%0h:%0h:%0h:%0h:%0h",0,64'h80001000,0,0,16'h00ff,0);
        completion_key=$sformatf("%0d:%0h:%0h:%0h:%0h:%0h:%0h",0,64'h80001000,0,0,16'h00ff,0,4);
        // 正例1：宏入口保持原年龄，不制造完成/释放。
        fof_capacity_fixture();
        require(watchdog.fof_oldest_external_wait_expected(),"FOF capacity wait rejected");
        watchdog.idle_count=5999;
        repeat(20) begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end
        require(watchdog.idle_count==5999 && progress_errors.count==0 &&
            rt.load_flow_completed[0]==0 && rt.external_key_count[0]==0 &&
            rt.completed_load_flow_count==0 && rt.written_back_count==0 && rt.released_count==0,
            "FOF capacity WAIT changed age or manufactured progress");
        // 正例2：lane入口及逐拍重新发布保持原年龄。
        for(int unsigned lane=0;lane<2;lane++) begin
            fof_capacity_fixture(1,lane);
            require(watchdog.lane_global_merge_external_wait(lane,16),"FOF capacity lane wait rejected");
            age=4999;
            for(int unsigned t=17;t<37;t++) begin
                fof_capacity_publish_tick(t);
                settle(1,lane);
                require(age==4999,"FOF capacity lane wait changed age");
            end
            require(rt.load_flow_completed[0]==0 && rt.external_key_count[0]==0 &&
                rt.completed_load_flow_count==0 && rt.written_back_count==0 && rt.released_count==0,
                "FOF capacity lane wait manufactured progress");
        end
        // 普通非FOF拒绝在没有ordered element时仍保留发布；类型隔离由各等待helper执行。
        fof_capacity_fixture();
        mon.capacity_current[4].is_fof=0;
        mon.publish_capacity_observation(16);
        require(memblock_sync_pkg::vector_capacity_reject[4].valid &&
            !memblock_sync_pkg::vector_capacity_reject[4].is_fof,
            "ordinary capacity reject without ordered element was not preserved");
        require(!watchdog.lane_capacity_external_wait(0,16,rt,0),
            "ordered capacity helper accepted FOF runtime");
        // 互斥：FOF helper拒绝is_fof=0，ordered helper拒绝is_fof=1，普通helper拒绝FOF runtime。
        fof_capacity_fixture();
        memblock_sync_pkg::vector_capacity_reject[4].is_fof=0;
        require(!watchdog.fof_capacity_external_wait(rt,0,16),"FOF helper accepted non-FOF reject");
        require(!watchdog.fof_oldest_external_wait_expected(),"FOF external proof accepted non-FOF reject");
        require(!watchdog.normal_capacity_external_wait(rt,0,16),"normal helper accepted FOF runtime");
        macro_boundary("non-FOF reject bypassed6000");
        capacity_wait_fixture(0,0);
        require(held.lane_capacity_external_wait(0,16,rt,0),"ordered capacity baseline rejected");
        memblock_sync_pkg::vector_capacity_reject[4].is_fof=1;
        require(!held.lane_capacity_external_wait(0,16,rt,0),"ordered capacity accepted FOF reject");
        memblock_sync_pkg::vector_capacity_reject[4].is_fof=0;rt.is_fof=1;
        require(!held.lane_capacity_external_wait(0,16,rt,0),"ordered capacity accepted FOF runtime");
        rt.is_fof=0;rt.is_store=1;
        require(!held.lane_capacity_external_wait(0,16,rt,0),"ordered capacity accepted store runtime");
        rt.is_store=0;rt.is_ordered=0;
        require(!held.lane_capacity_external_wait(0,16,rt,0),"ordered capacity accepted normal runtime");
        rt.is_ordered=1;
        require(held.lane_capacity_external_wait(0,16,rt,0),"ordered capacity baseline restore failed");
        memblock_sync_pkg::vector_capacity_reject[4].is_fof=1;
        expect_boundary("ordered capacity borrowed FOF reject");
        // 生命周期：新request receipt清除容量拒绝。
        fof_capacity_fixture();
        pending.delete();
        request_sample='0;request_sample.valid=1;request_sample.ready=1;
        request_sample.rob_flag=allocation.rob_flag;request_sample.rob_value=allocation.rob_value;
        request_sample.pdest=allocation.pdest;request_sample.slot=4;
        request_sample.vaddr=64'h80001000;request_sample.elem_idx=0;request_sample.elem_inside=0;
        request_sample.mask=16'h00ff;request_sample.reg_offset=0;request_sample.aligned_type=4;
        mon.decode_load_request_receipt(request_sample,pending);
        require(!memblock_sync_pkg::vector_capacity_reject[4].valid && !mon.capacity_current[4].valid,
            "new request receipt did not clear FOF capacity reject");
        require(!watchdog.fof_oldest_external_wait_expected(),"new request receipt retained FOF capacity wait");
        // 生命周期：FLOW清除容量拒绝。
        fof_capacity_fixture();
        pending.delete();
        feedback_sample='0;feedback_sample.valid=1;feedback_sample.external_miss=0;feedback_sample.isvec=1;
        feedback_sample.rob_flag=allocation.rob_flag;feedback_sample.rob_value=allocation.rob_value;
        feedback_sample.slot=4;feedback_sample.elem_idx=0;feedback_sample.elem_inside=0;
        feedback_sample.vaddr=64'h80001000;feedback_sample.paddr=48'h80001000;
        feedback_sample.mask=16'h00ff;feedback_sample.reg_offset=0;feedback_sample.aligned_type=4;
        mon.decode_load_feedback(feedback_sample,pending);
        require(!memblock_sync_pkg::vector_capacity_reject[4].valid && !mon.capacity_current[4].valid,
            "FLOW did not clear FOF capacity reject");
        require(!watchdog.fof_oldest_external_wait_expected(),"FLOW retained FOF capacity wait");
        // 生命周期：MISS清除容量拒绝。
        fof_capacity_fixture();
        pending.delete();
        feedback_sample='0;feedback_sample.valid=1;feedback_sample.external_miss=1;feedback_sample.isvec=1;
        feedback_sample.handled=1;feedback_sample.cause=1;
        feedback_sample.rob_flag=allocation.rob_flag;feedback_sample.rob_value=allocation.rob_value;
        feedback_sample.slot=4;feedback_sample.mshr=3;feedback_sample.elem_idx=0;feedback_sample.elem_inside=0;
        feedback_sample.vaddr=64'h800080c0;feedback_sample.paddr=48'h800080c0;
        feedback_sample.mask=16'h00ff;feedback_sample.reg_offset=0;feedback_sample.aligned_type=4;
        mon.decode_load_feedback(feedback_sample,pending);
        require(!memblock_sync_pkg::vector_capacity_reject[4].valid && !mon.capacity_current[4].valid,
            "MISS did not clear FOF capacity reject");
        require(!watchdog.fof_oldest_external_wait_expected(),"MISS retained FOF capacity wait");
        // 生命周期：新ALLOC清除容量拒绝。
        fof_capacity_fixture();
        pending.delete();
        alloc_sample='0;alloc_sample.valid=1;alloc_sample.ready=1;alloc_sample.response_valid=1;
        alloc_sample.slot=4;alloc_sample.rob_flag=allocation.rob_flag;alloc_sample.rob_value=allocation.rob_value;
        alloc_sample.pdest=allocation.pdest;alloc_sample.uop_idx=0;alloc_sample.budget=1;
        mon.decode_load_allocation(alloc_sample,pending);
        require(!memblock_sync_pkg::vector_capacity_reject[4].valid && !mon.capacity_current[4].valid,
            "new ALLOC did not clear FOF capacity reject");
        require(!watchdog.fof_oldest_external_wait_expected(),"new ALLOC retained FOF capacity wait");
        // 生命周期：stop、reset、raw version变化均清除。
        fof_capacity_fixture();mon.begin_flow_observation(0);
        require(!memblock_sync_pkg::vector_capacity_reject[4].valid && !watchdog.fof_oldest_external_wait_expected(),
            "stop did not clear FOF capacity wait");
        fof_capacity_fixture();memblock_sync_pkg::invalidate_vector_external_observation();
        require(!memblock_sync_pkg::vector_capacity_reject[4].valid && !watchdog.fof_oldest_external_wait_expected(),
            "external reset did not clear FOF capacity wait");
        fof_capacity_fixture();memblock_sync_pkg::vector_flow_observation_version++;mon.begin_flow_observation(1);
        require(!memblock_sync_pkg::vector_capacity_reject[4].valid && !watchdog.fof_oldest_external_wait_expected(),
            "raw version change did not clear FOF capacity wait");
        // 分派边界：external_key_count==budget仍走原QUEUED路径，不借容量路径。
        fof_capacity_fixture();rt.external_key_count[0]=rt.load_flow_budget[0];
        require(!watchdog.fof_oldest_external_wait_expected(),"capacity path accepted external_key_count==budget without MISS");
        macro_boundary("external_key_count==budget bypassed6000");
        // 分派边界：位于completed与budget之间不接受。
        fof_capacity_fixture();rt.load_flow_budget[0]=2;rt.external_key_count[0]=1;
        require(!watchdog.fof_oldest_external_wait_expected(),"between dispatch counts accepted");
        macro_boundary("between dispatch counts bypassed6000");
        // 宏负例矩阵：逐项破坏FOF容量证明的必要条件。
        for(int unsigned mode=0;mode<86;mode++) begin
            fof_capacity_fixture();
            owner_key=rob_order_util::lq_to_map_key(ctrl.lq_deq_ptr);
            case(mode)
                0:memblock_sync_pkg::vector_capacity_full=0;
                1:memblock_sync_pkg::vector_capacity_sample=15;
                2:memblock_sync_pkg::vector_capacity_waiting_grant=0;
                3:memblock_sync_pkg::vector_capacity_reject[4].valid=0;
                4:memblock_sync_pkg::vector_capacity_reject[4].is_fof=0;
                5:memblock_sync_pkg::vector_capacity_reject[4].slot=5;
                6:memblock_sync_pkg::vector_capacity_reject[4].generation++;
                7:memblock_sync_pkg::vector_capacity_reject[4].allocation_sample++;
                8:memblock_sync_pkg::vector_capacity_reject[4].rob_value++;
                9:memblock_sync_pkg::vector_capacity_reject[4].pdest++;
                10:memblock_sync_pkg::vector_capacity_reject[4].uop_idx=1;
                11:memblock_sync_pkg::vector_capacity_reject[4].elem=1;
                12:memblock_sync_pkg::vector_capacity_reject[4].inside_idx=1;
                13:memblock_sync_pkg::vector_capacity_reject[4].vaddr++;
                14:memblock_sync_pkg::vector_capacity_reject[4].mask=0;
                15:memblock_sync_pkg::vector_capacity_reject[4].offset=1;
                16:memblock_sync_pkg::vector_capacity_reject[4].aligned_type=3;
                17:memblock_sync_pkg::vector_capacity_reject[4].reject_sample=allocation.allocation_sample;
                18:memblock_sync_pkg::vector_capacity_reject[4].reject_sample=17;
                19:memblock_sync_pkg::vector_capacity_reject[4].sample_seq=15;
                20:memblock_sync_pkg::vector_capacity_reject[4].raw_version++;
                21:memblock_sync_pkg::vector_capacity_reject[4].flush_epoch++;
                22:memblock_sync_pkg::vector_capacity_reject[4].paddr=48'h80008000;
                23:rt.load_request_receipts.delete();
                24:rt.load_request_receipts["0:0:0"].vaddr++;
                25:rt.load_request_receipts["0:0:0"].mask++;
                26:rt.load_request_receipts["0:0:0"].reg_offset=1;
                27:rt.load_request_receipts["0:0:0"].aligned_type=3;
                28:rt.load_request_receipts["0:0:0"].request_receipt=0;
                29:rt.load_request_receipts["0:0:0"].external_miss=1;
                30:rt.load_request_receipts["0:0:0"].from_mab=1;
                31:rt.load_request_receipts["0:0:0"].sample_seq=9;
                32:rt.load_request_receipts["0:0:0"].sample_seq=16;
                33:rt.load_request_receipts["0:0:0"].generation++;
                34:rt.load_request_receipts["0:0:0"].slot=5;
                35:rt.load_request_receipts["0:0:0"].rob_value++;
                36:rt.load_request_receipts["0:0:0"].pdest++;
                37:rt.load_request_receipts["0:0:0"].uop_idx=1;
                38:rt.load_request_receipts["0:0:0"].elem_idx=1;
                39:rt.external_dependencies[logical_key]='{default:'0};
                40:rt.completed_load_flow_keys[completion_key]=1;
                41:rt.load_flow_budget[0]=2;
                42:rt.load_flow_completed[0]=1;
                43:rt.load_request_receipt_count[0]=0;
                44:rt.external_key_count[0]=1;
                45:rt.external_completed_count[0]=1;
                46:rt.external_diagnostic_invalid[0]=1;
                47:rt.is_fof=0;
                48:rt.is_store=1;
                49:rt.canceled=1;
                50:rt.fault_count=1;
                51:rt.replay_pending_count=1;
                52:rt.uop[0].fire_count=0;
                53:rt.uop[0].written_back=1;
                54:rt.uop[0].terminal=1;
                55:rt.uop[0].fault=1;
                56:rt.uop[0].canceled=1;
                57:rt.uop[0].replay_pending=1;
                58:rt.load_flow_budget_valid[0]=0;
                59:rt.load_flow_allocation[0].valid=0;
                60:rt.load_flow_allocation[0].allocation.generation++;
                61:rt.load_flow_allocation[0].allocation.flow_budget=2;
                62:rt.load_flow_allocation[0].allocation.allocation_sample=9;
                63:rt.load_flow_allocation[0].allocation.observation_version++;
                64:rt.load_flow_allocation[0].allocation.sample_flush_epoch++;
                65:rt.load_flow_allocation[0].allocation.pdest++;
                66:rt.load_flow_allocation[0].allocation.rob_value++;
                67:rt.load_flow_allocation[0].allocation.uop_idx=1;
                68:memblock_sync_pkg::vector_merge_validity[4].valid=0;
                69:memblock_sync_pkg::vector_diag_merge_revoked[4]=1;
                70:memblock_sync_pkg::vector_mshr_validity[3].valid=0;
                71:memblock_sync_pkg::vector_diag_mshr_revoked[3]=1;
                72:memblock_sync_pkg::vector_mshr_validity[3].generation=0;
                73:memblock_sync_pkg::vector_mshr_validity[3].allocation_sample=17;
                74:memblock_sync_pkg::vector_mshr_validity[3].line_addr=48'h80001000;
                75:memblock_sync_pkg::vector_mshr_validity[5].valid=0;
                76:memblock_sync_pkg::vector_external_a[3].valid=0;
                77:memblock_sync_pkg::vector_external_a[3].source=4;
                78:memblock_sync_pkg::vector_external_a[3].raw_version++;
                79:memblock_sync_pkg::vector_external_a[3].mshr_generation++;
                80:memblock_sync_pkg::vector_external_a[3].mshr_allocation_sample++;
                81:memblock_sync_pkg::vector_external_a[3].line_addr+=64;
                82:memblock_sync_pkg::vector_external_a[3].accept_sample=13;
                83:memblock_sync_pkg::vector_external_a[3].accept_sample=17;
                84:memblock_sync_pkg::vector_capacity_waiting_grant[3]=0;
                85:begin saved_window=provider.service_window;records[3].phase=MEMBLOCK_EXTERNAL_DRIVEN;
                    response_snapshot();provider.publish_service_window(this,saved_window);end
            endcase
            require(!watchdog.fof_oldest_external_wait_expected(),$sformatf("FOF capacity invalid mode%0d",mode));
            macro_boundary($sformatf("FOF capacity invalid mode%0d bypassed6000",mode));
        end
        // 额外响应/window负例，避免与phase负例共享同一case编号范围。
        for(int unsigned mode=0;mode<10;mode++) begin
            fof_capacity_fixture();
            case(mode)
                0:begin saved_window=provider.service_window;records[3].token=0;
                    response_snapshot();provider.publish_service_window(this,saved_window);end
                1:begin saved_window=provider.service_window;records[3].source_generation=0;
                    response_snapshot();provider.publish_service_window(this,saved_window);end
                2:begin saved_window=provider.service_window;records[3].owner_generation++;
                    response_snapshot();provider.publish_service_window(this,saved_window);end
                3:provider.service_window.valid=0;
                4:provider.service_window.due_cycle=provider.service_window.service_cycle;
                5:provider.service_window.due_cycle=provider.service_window.service_cycle+1001;
                6:provider.service_window.sample_seq=15;
                7:provider.service_window.raw_version++;
                8:provider.invalidate(this);
                9:begin saved_window=provider.service_window;records[3].accept_sample=14;
                    response_snapshot();provider.publish_service_window(this,saved_window);end
            endcase
            require(!watchdog.fof_oldest_external_wait_expected(),$sformatf("FOF capacity window/response invalid mode%0d",mode));
            macro_boundary($sformatf("FOF capacity window/response mode%0d bypassed6000",mode));
        end
        // lane负例矩阵：覆盖pressure/held/owner/capacity/MSHR/provider/window门槛。
        for(int unsigned mode=0;mode<18;mode++) begin
            fof_capacity_fixture(1,mode%2);
            owner_key=rob_order_util::lq_to_map_key(ctrl.lq_deq_ptr);
            case(mode)
                0:memblock_sync_pkg::vector_lane_merge_pressure[mode%2].valid=0;
                1:memblock_sync_pkg::vector_lane_merge_pressure[mode%2].head_rob_value++;
                2:memblock_sync_pkg::vector_lane_merge_pressure[mode%2].held_rob_value++;
                3:memblock_sync_pkg::vector_lane_merge_pressure[mode%2].held_uop_idx++;
                4:watchdog.item_by_lane[mode%2].dynamic_epoch++;
                5:data.vec_range_owner_by_lq[owner_key].vuopIdx++;
                6:data.vec_range_owner_by_lq[owner_key].offset++;
                7:ctrl.lq_deq_ptr.value++;
                8:memblock_sync_pkg::vector_capacity_full=0;
                9:memblock_sync_pkg::vector_capacity_reject[4].is_fof=0;
                10:memblock_sync_pkg::vector_mshr_validity[3].valid=0;
                11:provider.service_window.due_cycle=provider.service_window.service_cycle;
                12:begin saved_window=provider.service_window;records[3].phase=MEMBLOCK_EXTERNAL_DRIVEN;
                    response_snapshot();provider.publish_service_window(this,saved_window);end
                13:data.flush_in_progress=1;
                14:memblock_sync_pkg::vector_external_capture_valid=0;
                15:memblock_sync_pkg::vector_diag_merge_revoked[4]=1;
                16:rt.load_flow_allocation[0].allocation.allocation_sample=9;
                17:rt.is_fof=0;
            endcase
            require(!watchdog.lane_global_merge_external_wait(mode%2,16),$sformatf("FOF lane capacity reject mode%0d",mode));
            expect_boundary($sformatf("FOF lane capacity mode%0d bypassed5000",mode));
        end
        memblock_sync_pkg::dut_sample_seq=15;
        `uvm_info("VEC_FOF_CAPACITY_WAIT_SOFT","FOF capacity positive, isolation, lifecycle, dispatch and negative matrix PASS; software-only",UVM_LOW)
    endtask
    // 抽象职责：建立普通向量load未获MSHR的容量拒绝夹具；可选附带年轻held以核验lane入口。
    // 人工输入只进入正式observer/adapter/decoder，不驱动DUT或修改随机/资源事实。
    function void normal_capacity_fixture(input bit with_held=0,input int unsigned held_lane=0);
        main_control_transaction tr,tr1;
        memblock_vec_issue_item_t item;
        memblock_vec_runtime_event_t ev;
        memblock_sync_pkg::dispatch_raw_vec_flow_t raw;
        memblock_sync_pkg::vector_capacity_pipe_sample_t pipe_sample;
        memblock_sync_pkg::vector_external_a_t empty_a;
        memblock_vector_service_window_t window;
        reset_fixture();
        mon.invalidate_slots();
        captured[0]='0;captured[1]='0;pressure_capture[0]='0;pressure_capture[1]='0;
        tr=install(0,MEMBLOCK_VEC_FORM_NORMAL,0,2,8,0,MEMBLOCK_VEC_MODE_UNIT_STRIDE);
        route_members(0);rt=data.vec_runtime_table[0];
        require(rt.data_uop_num==4 && !rt.is_ordered && !rt.is_fof && !rt.is_store,
            "normal capacity fixture requires ordinary four-DATA load");
        for(int unsigned i=0;i<rt.data_uop_num;i++) begin
            item=data.vector_unordered_issue_q[0];
            require(item.uid==0 && item.vuopIdx==i &&
                data.reserve_vector_issue(item,0,ctrl.lq_deq_ptr,1),"normal capacity reserve");
            accept_item(item,0,10);
        end
        watchdog=memblock_vector_dispatch_xaction::type_id::create("normal_capacity_watchdog");
        watchdog.scheduler=scheduler;watchdog.warn_cycles=6000;progress_errors.count=0;
        adapter=dispatch_monitor_event_adapter::type_id::create("normal_capacity_adapter");
        require(mon.begin_flow_observation(1),"normal capacity capture begin");
        foreach(mon.slot_valid[i]) mon.slot_valid[i]=0;
        mon.new_mshr_mask='0;
        for(int unsigned i=0;i<rt.data_uop_num;i++) begin
            raw='{default:'0};raw.allocation=1;raw.slot=4'(4+i);raw.generation=1;
            raw.allocation_sample=10;raw.sample_seq=10;raw.uop_idx=7'(i);
            raw.flow_budget=(i==1)?1:0;raw.pdest=tr.vec_table.uop[i].pdest;
            raw.rob_flag=rt.rob_key.flag;raw.rob_value=rt.rob_key.value;
            raw.sample_flush_epoch=rt.activation_flush_epoch;
            raw.observation_version=memblock_sync_pkg::vector_flow_observation_version;
            send_raw(raw);
            if(i==1) allocation=raw;
            else begin
                ev=event_for(MEMBLOCK_VEC_WRITEBACK,0,i);ev.lq_start=rt.uop[i].lq_start;
                require(data.apply_vector_runtime_event(ev)==MEMBLOCK_VEC_APPLIED,
                    "normal capacity sibling WB");
            end
        end
        for(int unsigned offset=0;offset<rt.range_size;offset++)
            ctrl.settle_vector_entry(0,ctrl.advance_lq_key(rt.uop[0].lq_start,offset),'0);
        ctrl.release_lq(rt.range_size);
        given_request(allocation,64'h80001080,8'd3,8'd1,16'h00ff,0,3);
        require(rt.load_request_receipt_count[1]==1 && rt.load_flow_budget[1]==1 &&
            rt.external_key_count[1]==0 && rt.external_completed_count[1]==0 &&
            rt.load_flow_completed[1]==0 && rt.external_dependencies.num()==0,
            "normal capacity fixture initial ledger");
        foreach(records[i]) records[i]='0;
        provider=new();data.vector_external_provider=provider;
        empty_a='0;
        for(int unsigned i=0;i<16;i++) mon.observe_external_mshr(i,0,0,0,0,0,0);
        for(int unsigned i=0;i<16;i++)
            mon.observe_external_mshr(i,0,1,0,1,48'h80008000+48'(i)*64,48'h80008000+48'(i)*64);
        mon.publish_external_dependencies(14,empty_a);
        for(int unsigned i=0;i<16;i++) mon.new_mshr_mask[i]=0;
        memblock_sync_pkg::vector_external_a[3]='{valid:1,source:3,line_addr:48'h800080c0,
            accept_sample:15,mshr_generation:mon.mshr_owner[3].generation,mshr_allocation_sample:14,
            raw_version:memblock_sync_pkg::vector_flow_observation_version};
        records[3]='{valid:1,phase:MEMBLOCK_EXTERNAL_QUEUED,source:3,line_addr:48'h800080c0,
            accept_sample:15,token:2200,source_generation:1,
            reset_epoch:mem_access_base_sequence::l2_response_reset_epoch,
            owner_generation:mem_access_base_sequence::dcache_owner_generation};
        mon.observe_capacity_resources(16'hffff,16'b0);
        pipe_sample='0;pipe_sample.valid=1;pipe_sample.fire=1;pipe_sample.isvec=1;pipe_sample.is_fof=0;
        pipe_sample.rob_flag=allocation.rob_flag;pipe_sample.rob_value=allocation.rob_value;
        pipe_sample.pdest=allocation.pdest;pipe_sample.slot=allocation.slot;
        pipe_sample.elem=8'd3;pipe_sample.inside_idx=8'd1;
        pipe_sample.vaddr=64'h80001080;pipe_sample.paddr=48'h80001080;
        pipe_sample.mask=16'h00ff;pipe_sample.offset=0;pipe_sample.aligned_type=3;
        pipe_sample.cache_valid=1;pipe_sample.real_miss=1;pipe_sample.no_mshr=1;
        mon.observe_capacity_reject(pipe_sample);
        memblock_sync_pkg::dut_sample_seq=16;
        publish_group(16);
        mon.publish_capacity_observation(16);mon.finish_external_publication(16);
        memblock_sync_pkg::record_normal_wait_freeze();
        response_snapshot();
        window='{valid:1,sample_seq:16,raw_version:memblock_sync_pkg::vector_flow_observation_version,
            reset_epoch:mem_access_base_sequence::l2_response_reset_epoch,
            owner_generation:mem_access_base_sequence::dcache_owner_generation,service_cycle:80,due_cycle:1080};
        provider.publish_service_window(this,window);
        require(memblock_sync_pkg::vector_capacity_reject[allocation.slot].valid &&
            !memblock_sync_pkg::vector_capacity_reject[allocation.slot].is_fof &&
            memblock_sync_pkg::vector_capacity_full && memblock_sync_pkg::vector_capacity_sample==16 &&
            memblock_sync_pkg::vector_external_capture_sample==16,
            "normal capacity reject not published");
        tr1=install(1,MEMBLOCK_VEC_FORM_NORMAL,0,1,4);route_members(1);data.main_table_ready=0;
        item=data.vector_unordered_issue_q[$];
        require(item.uid==1 && data.reserve_vector_issue(item,held_lane,ctrl.lq_deq_ptr,1),
            "normal capacity held reserve");
        if(with_held) begin
            watchdog.item_by_lane[held_lane]=item;watchdog.occupied[held_lane]=1;
            watchdog.memblock_dispatch_ready_timeout=5000;held=watchdog;
            pressure_sample='0;pressure_sample.pipe_ready=1;pressure_sample.threshold_valid=1;
            pressure_sample.head_rob_flag=rt.rob_key.flag;pressure_sample.head_rob_value=rt.rob_key.value;
            pressure_sample.head_uop_idx=1;
            pressure_sample.held_valid=1;pressure_sample.held_ready=0;
            pressure_sample.held_rob_flag=tr1.robIdx_flag;pressure_sample.held_rob_value=tr1.robIdx_value;
            pressure_sample.held_uop_idx=item.vuopIdx;pressure_sample.held_fuop=tr1.fuOpType;
            foreach(pressure_capture[i]) pressure_capture[i]='0;
            mon.decode_lane_merge_pressure(pressure_sample,0,pressure_capture[held_lane]);
            require(pressure_capture[held_lane].valid,"normal capacity lane pressure decode");
            mon.publish_lane_merge_pressure(pressure_capture,16);
            memblock_sync_pkg::record_normal_wait_freeze();
            void'(watchdog.dispatch_lane_blocker_progress(held_lane,1,16));
            age=4999;
        end
    endfunction
    // 每拍刷新同代资源/服务窗口，不制造请求、FLOW或进展；用于验证普通容量lane年龄保持。
    function void normal_capacity_publish_tick(input longint unsigned at_sample);
        memblock_sync_pkg::vector_external_a_t empty_a;
        memblock_vector_service_window_t window;
        empty_a='0;
        memblock_sync_pkg::dut_sample_seq=at_sample;
        mon.observe_capacity_resources(16'hffff,16'b0);
        mon.publish_external_dependencies(at_sample,empty_a);
        mon.publish_lane_merge_pressure(pressure_capture,at_sample);
        mon.publish_capacity_observation(at_sample);
        mon.finish_external_publication(at_sample);
        memblock_sync_pkg::record_normal_wait_freeze();
        tick=at_sample;
        response_snapshot();
        window='{valid:1,sample_seq:at_sample,raw_version:memblock_sync_pkg::vector_flow_observation_version,
            reset_epoch:mem_access_base_sequence::l2_response_reset_epoch,
            owner_generation:mem_access_base_sequence::dcache_owner_generation,
            service_cycle:at_sample+64,due_cycle:at_sample+65+(at_sample%999)};
        provider.publish_service_window(this,window);
    endfunction
    // 抽象职责：核验普通向量load未获MSHR容量等待的正例、隔离、生命周期、分派和逐项负例。
    task test_normal_capacity_wait();
        memblock_sync_pkg::dispatch_raw_vec_flow_t key_raw;
        memblock_sync_pkg::dispatch_raw_vec_flow_t pending[$];
        memblock_vector_external_dependency_t dep;
        vector_merge_observer_pkg::vector_merge_observer_monitor::load_request_sample_t request_sample;
        vector_merge_observer_pkg::vector_merge_observer_monitor::load_feedback_sample_t feedback_sample;
        vector_merge_observer_pkg::vector_merge_observer_monitor::load_allocation_sample_t alloc_sample;
        memblock_vector_service_window_t saved_window;
        string request_key,logical_key,completion_key;
        int unsigned before_caught;
        // 正例1：宏入口与两个normal helper保持原年龄，不制造完成/释放。
        normal_capacity_fixture();
        key_raw='{default:'0};key_raw.uop_idx=7'(1);key_raw.elem_idx=8'd3;key_raw.elem_inside=8'd1;
        request_key=rt.load_request_key(key_raw);
        logical_key=$sformatf("%0d:%0h:%0h:%0h:%0h:%0h",1,64'h80001080,8'd3,8'd1,16'h00ff,0);
        completion_key=$sformatf("%0d:%0h:%0h:%0h:%0h:%0h:%0h",1,64'h80001080,8'd3,8'd1,16'h00ff,0,8'd3);
        require(rt.load_request_receipts.exists(request_key),"normal capacity request key missing");
        require(watchdog.normal_capacity_external_wait(rt,1,16),"normal capacity proof rejected");
        require(watchdog.normal_lq_head_external_wait_expected(),"normal lq head capacity wait rejected");
        require(watchdog.normal_head_member_external_wait_expected(),"normal head member capacity wait rejected");
        watchdog.idle_count=5999;
        repeat(20) begin watchdog.dispatch_sample_complete();watchdog.dispatch_finish_sample_diagnostic();end
        require(watchdog.idle_count==5999 && progress_errors.count==0 &&
            rt.load_flow_completed[1]==0 && rt.external_key_count[1]==0 &&
            rt.completed_load_flow_count==0 && rt.written_back_count==3 &&
            rt.released_count==rt.range_size,
            "normal capacity WAIT changed age or manufactured progress");
        // 正例2：lane入口及逐拍重新发布保持原年龄。
        for(int unsigned lane=0;lane<2;lane++) begin
            normal_capacity_fixture(1,lane);
            require(watchdog.lane_global_merge_external_wait(lane,16),"normal capacity lane wait rejected");
            age=4999;
            for(int unsigned t=17;t<37;t++) begin
                normal_capacity_publish_tick(t);
                settle(1,lane);
                require(age==4999,"normal capacity lane wait changed age");
            end
            require(rt.load_flow_completed[1]==0 && rt.external_key_count[1]==0 &&
                rt.completed_load_flow_count==0 && rt.written_back_count==3 &&
                rt.released_count==rt.range_size,
                "normal capacity lane wait manufactured progress");
        end
        // 类型隔离：普通helper拒绝FOF reject/ordered/FOF/store，FOF helper拒绝普通runtime。
        normal_capacity_fixture();
        memblock_sync_pkg::vector_capacity_reject[allocation.slot].is_fof=1;
        require(!watchdog.normal_capacity_external_wait(rt,1,16) &&
            !watchdog.normal_lq_head_external_wait_expected() &&
            !watchdog.normal_head_member_external_wait_expected(),
            "normal helper accepted FOF reject");
        macro_boundary("normal capacity accepted FOF reject");
        normal_capacity_fixture();rt.is_ordered=1;
        require(!watchdog.normal_capacity_external_wait(rt,1,16),"normal helper accepted ordered runtime");
        macro_boundary("normal capacity accepted ordered runtime");
        normal_capacity_fixture();rt.is_fof=1;
        require(!watchdog.normal_capacity_external_wait(rt,1,16),"normal helper accepted FOF runtime");
        macro_boundary("normal capacity accepted FOF runtime");
        normal_capacity_fixture();rt.is_store=1;
        require(!watchdog.normal_capacity_external_wait(rt,1,16),"normal helper accepted store runtime");
        macro_boundary("normal capacity accepted store runtime");
        normal_capacity_fixture();
        require(!watchdog.fof_capacity_external_wait(rt,1,16) &&
            !watchdog.fof_oldest_external_wait_expected(),
            "FOF helper accepted normal capacity runtime");
        // MAB隔离：活跃观察、binding、blocked waiter与blocked holder均拒绝；无关MAB不误伤。
        normal_capacity_fixture();
        memblock_sync_pkg::vector_mab.valid=1;
        memblock_sync_pkg::vector_mab.owner.valid=1;
        memblock_sync_pkg::vector_mab.owner.slot=allocation.slot;
        memblock_sync_pkg::vector_mab.owner.rob_flag=allocation.rob_flag;
        memblock_sync_pkg::vector_mab.owner.rob_value=allocation.rob_value;
        memblock_sync_pkg::vector_mab.owner.uop_idx=1;
        memblock_sync_pkg::vector_mab.owner.pdest=allocation.pdest;
        memblock_sync_pkg::vector_mab.owner.merge_generation=allocation.generation;
        memblock_sync_pkg::vector_mab.owner.allocation_sample=allocation.allocation_sample;
        require(!watchdog.normal_capacity_external_wait(rt,1,16),"normal helper accepted active MAB");
        macro_boundary("normal capacity bypassed active MAB");
        normal_capacity_fixture();
        memblock_sync_pkg::vector_mab.valid=0;
        memblock_sync_pkg::vector_mab_binding.valid=1;
        memblock_sync_pkg::vector_mab.owner.valid=1;
        memblock_sync_pkg::vector_mab.owner.slot=allocation.slot;
        memblock_sync_pkg::vector_mab.owner.rob_flag=allocation.rob_flag;
        memblock_sync_pkg::vector_mab.owner.rob_value=allocation.rob_value;
        memblock_sync_pkg::vector_mab.owner.uop_idx=1;
        memblock_sync_pkg::vector_mab.owner.pdest=allocation.pdest;
        memblock_sync_pkg::vector_mab.owner.merge_generation=allocation.generation;
        memblock_sync_pkg::vector_mab.owner.allocation_sample=allocation.allocation_sample;
        require(!watchdog.normal_capacity_external_wait(rt,1,16),"normal helper accepted MAB binding");
        macro_boundary("normal capacity bypassed MAB binding");
        normal_capacity_fixture();
        memblock_sync_pkg::vector_mab_blocked_request[0].valid=1;
        memblock_sync_pkg::vector_mab_blocked_request[0].waiter.valid=1;
        memblock_sync_pkg::vector_mab_blocked_request[0].waiter.slot=allocation.slot;
        memblock_sync_pkg::vector_mab_blocked_request[0].waiter.rob_flag=allocation.rob_flag;
        memblock_sync_pkg::vector_mab_blocked_request[0].waiter.rob_value=allocation.rob_value;
        memblock_sync_pkg::vector_mab_blocked_request[0].waiter.uop_idx=1;
        memblock_sync_pkg::vector_mab_blocked_request[0].waiter.pdest=allocation.pdest;
        memblock_sync_pkg::vector_mab_blocked_request[0].waiter.merge_generation=allocation.generation;
        memblock_sync_pkg::vector_mab_blocked_request[0].waiter.allocation_sample=allocation.allocation_sample;
        require(!watchdog.normal_capacity_external_wait(rt,1,16),"normal helper accepted MAB blocked waiter");
        macro_boundary("normal capacity bypassed MAB blocked waiter");
        normal_capacity_fixture();
        memblock_sync_pkg::vector_mab_blocked_request[6].valid=1;
        memblock_sync_pkg::vector_mab_blocked_request[6].waiter.valid=1;
        memblock_sync_pkg::vector_mab_blocked_request[6].waiter.slot=6;
        memblock_sync_pkg::vector_mab_blocked_request[6].waiter.rob_value=8'd99;
        memblock_sync_pkg::vector_mab_blocked_request[6].waiter.uop_idx=0;
        memblock_sync_pkg::vector_mab_blocked_request[6].holder.valid=1;
        memblock_sync_pkg::vector_mab_blocked_request[6].holder.slot=allocation.slot;
        memblock_sync_pkg::vector_mab_blocked_request[6].holder.rob_flag=allocation.rob_flag;
        memblock_sync_pkg::vector_mab_blocked_request[6].holder.rob_value=allocation.rob_value;
        memblock_sync_pkg::vector_mab_blocked_request[6].holder.uop_idx=1;
        memblock_sync_pkg::vector_mab_blocked_request[6].holder.pdest=allocation.pdest;
        memblock_sync_pkg::vector_mab_blocked_request[6].holder.merge_generation=allocation.generation;
        memblock_sync_pkg::vector_mab_blocked_request[6].holder.allocation_sample=allocation.allocation_sample;
        require(!watchdog.normal_capacity_external_wait(rt,1,16),"normal helper accepted MAB blocked holder");
        macro_boundary("normal capacity bypassed MAB blocked holder");
        normal_capacity_fixture();
        memblock_sync_pkg::vector_mab.valid=1;
        memblock_sync_pkg::vector_mab.owner.valid=1;
        memblock_sync_pkg::vector_mab.owner.slot=6;
        memblock_sync_pkg::vector_mab.owner.rob_flag=1;
        memblock_sync_pkg::vector_mab.owner.rob_value=8'd99;
        memblock_sync_pkg::vector_mab.owner.uop_idx=0;
        memblock_sync_pkg::vector_mab.owner.pdest=8'hff;
        memblock_sync_pkg::vector_mab.owner.merge_generation=9;
        memblock_sync_pkg::vector_mab.owner.allocation_sample=9;
        require(watchdog.normal_capacity_external_wait(rt,1,16),"normal helper rejected unrelated MAB");
        // 生命周期清除：新receipt、FLOW、MISS、新ALLOC、stop、reset和raw版本变化。
        normal_capacity_fixture();pending.delete();
        request_sample='0;request_sample.valid=1;request_sample.ready=1;
        request_sample.rob_flag=allocation.rob_flag;request_sample.rob_value=allocation.rob_value;
        request_sample.pdest=allocation.pdest;request_sample.slot=allocation.slot;
        request_sample.vaddr=64'h80001088;request_sample.elem_idx=8'd2;request_sample.elem_inside=0;
        request_sample.mask=16'h00ff;request_sample.reg_offset=0;request_sample.aligned_type=3;
        mon.decode_load_request_receipt(request_sample,pending);
        require(!memblock_sync_pkg::vector_capacity_reject[allocation.slot].valid &&
            !watchdog.normal_capacity_external_wait(rt,1,16),
            "new request receipt did not clear normal capacity reject");
        normal_capacity_fixture();pending.delete();
        feedback_sample='0;feedback_sample.valid=1;feedback_sample.external_miss=0;feedback_sample.isvec=1;
        feedback_sample.rob_flag=allocation.rob_flag;feedback_sample.rob_value=allocation.rob_value;
        feedback_sample.slot=allocation.slot;feedback_sample.elem_idx=8'd3;feedback_sample.elem_inside=8'd1;
        feedback_sample.vaddr=64'h80001080;feedback_sample.paddr=48'h80001080;
        feedback_sample.mask=16'h00ff;feedback_sample.reg_offset=0;feedback_sample.aligned_type=3;
        mon.decode_load_feedback(feedback_sample,pending);
        require(!memblock_sync_pkg::vector_capacity_reject[allocation.slot].valid &&
            !watchdog.normal_capacity_external_wait(rt,1,16),
            "FLOW did not clear normal capacity reject");
        normal_capacity_fixture();pending.delete();
        feedback_sample='0;feedback_sample.valid=1;feedback_sample.external_miss=1;feedback_sample.isvec=1;
        feedback_sample.handled=1;feedback_sample.cause=1;
        feedback_sample.rob_flag=allocation.rob_flag;feedback_sample.rob_value=allocation.rob_value;
        feedback_sample.slot=allocation.slot;feedback_sample.mshr=3;feedback_sample.elem_idx=8'd3;
        feedback_sample.elem_inside=8'd1;feedback_sample.vaddr=64'h80001080;
        feedback_sample.paddr=48'h800080c0;feedback_sample.mask=16'h00ff;
        feedback_sample.reg_offset=0;feedback_sample.aligned_type=3;
        mon.decode_load_feedback(feedback_sample,pending);
        require(!memblock_sync_pkg::vector_capacity_reject[allocation.slot].valid &&
            !watchdog.normal_capacity_external_wait(rt,1,16),
            "MISS did not clear normal capacity reject");
        normal_capacity_fixture();pending.delete();
        alloc_sample='0;alloc_sample.valid=1;alloc_sample.ready=1;alloc_sample.response_valid=1;
        alloc_sample.slot=allocation.slot;alloc_sample.rob_flag=allocation.rob_flag;
        alloc_sample.rob_value=allocation.rob_value;alloc_sample.pdest=allocation.pdest;
        alloc_sample.uop_idx=1;alloc_sample.budget=1;
        mon.decode_load_allocation(alloc_sample,pending);
        require(!memblock_sync_pkg::vector_capacity_reject[allocation.slot].valid &&
            !watchdog.normal_capacity_external_wait(rt,1,16),
            "new ALLOC did not clear normal capacity reject");
        normal_capacity_fixture();mon.begin_flow_observation(0);
        require(!memblock_sync_pkg::vector_capacity_reject[allocation.slot].valid &&
            !watchdog.normal_capacity_external_wait(rt,1,16),
            "stop did not clear normal capacity reject");
        normal_capacity_fixture();memblock_sync_pkg::invalidate_vector_external_observation();
        require(!memblock_sync_pkg::vector_capacity_reject[allocation.slot].valid &&
            !watchdog.normal_capacity_external_wait(rt,1,16),
            "reset did not clear normal capacity reject");
        normal_capacity_fixture();memblock_sync_pkg::vector_flow_observation_version++;
        mon.begin_flow_observation(1);
        require(!memblock_sync_pkg::vector_capacity_reject[allocation.slot].valid &&
            !watchdog.normal_capacity_external_wait(rt,1,16),
            "raw version change did not clear normal capacity reject");
        // 分派边界：budget路径、中间值和完成计数不一致均拒绝容量路径。
        normal_capacity_fixture();rt.external_key_count[1]=1;
        require(!watchdog.normal_capacity_external_wait(rt,1,16) &&
            !watchdog.normal_lq_head_external_wait_expected() &&
            !watchdog.normal_head_member_external_wait_expected(),
            "normal capacity accepted budget dispatch");
        macro_boundary("normal capacity accepted budget dispatch");
        normal_capacity_fixture();rt.load_flow_budget[1]=2;rt.external_key_count[1]=1;
        require(!watchdog.normal_capacity_external_wait(rt,1,16),"normal capacity accepted between dispatch");
        macro_boundary("normal capacity accepted between dispatch");
        normal_capacity_fixture();rt.load_flow_budget[1]=2;rt.load_flow_completed[1]=1;
        rt.external_key_count[1]=1;rt.external_completed_count[1]=1;
        require(!watchdog.normal_capacity_external_wait(rt,1,16),"normal capacity accepted missing receipt budget");
        macro_boundary("normal capacity accepted missing receipt budget");
        normal_capacity_fixture();rt.external_completed_count[1]=1;
        require(!watchdog.normal_capacity_external_wait(rt,1,16),"normal capacity accepted inconsistent completed count");
        macro_boundary("normal capacity accepted inconsistent completed count");
        // 宏级负例矩阵：逐项破坏runtime、allocation、Merge、reject、receipt、依赖、有界性和MAB隔离。
        for(int unsigned mode=0;mode<93;mode++) begin
            normal_capacity_fixture();
            case(mode)
                0:rt.is_ordered=1;
                1:rt.is_fof=1;
                2:rt.is_store=1;
                3:rt.canceled=1;
                4:rt.fault_count=1;
                5:rt.replay_pending_count=1;
                6:rt.uop[1].range_confirmed=0;
                7:rt.uop[1].initial_routed=0;
                8:rt.uop[1].fire_count=0;
                9:rt.uop[1].issue_pending=1;
                10:rt.uop[1].send_reserved=1;
                11:rt.uop[1].written_back=1;
                12:rt.uop[1].terminal=1;
                13:rt.uop[1].fault=1;
                14:rt.uop[1].canceled=1;
                15:rt.uop[1].replay_pending=1;
                16:rt.load_flow_budget_valid[1]=0;
                17:rt.load_flow_budget[1]=0;
                18:rt.load_flow_budget[1]=2;
                19:rt.load_flow_budget[1]=32;
                20:rt.load_flow_completed[1]=1;
                21:rt.load_request_receipt_count[1]=0;
                22:rt.external_key_count[1]=1;
                23:rt.external_completed_count[1]=1;
                24:rt.external_diagnostic_invalid[1]=1;
                25:rt.load_flow_allocation[1].valid=0;
                26:rt.load_flow_allocation[1].allocation.invalid_observation=1;
                27:rt.load_flow_allocation[1].allocation.invalid_allocation=1;
                28:rt.load_flow_allocation[1].allocation.slot=16;
                29:rt.load_flow_allocation[1].allocation.uop_idx=0;
                30:rt.load_flow_allocation[1].allocation.rob_value++;
                31:rt.load_flow_allocation[1].allocation.pdest++;
                32:rt.load_flow_allocation[1].allocation.flow_budget=2;
                33:rt.load_flow_allocation[1].allocation.observation_version++;
                34:rt.load_flow_allocation[1].allocation.sample_flush_epoch++;
                35:rt.load_flow_allocation[1].allocation.allocation_sample=9;
                36:memblock_sync_pkg::vector_diag_merge_revoked[allocation.slot]=1;
                37:memblock_sync_pkg::vector_merge_validity[allocation.slot].valid=0;
                38:memblock_sync_pkg::vector_merge_validity[allocation.slot].rob_value++;
                39:memblock_sync_pkg::vector_merge_validity[allocation.slot].uop_idx=0;
                40:memblock_sync_pkg::vector_merge_validity[allocation.slot].pdest++;
                41:memblock_sync_pkg::vector_merge_validity[allocation.slot].generation++;
                42:memblock_sync_pkg::vector_merge_validity[allocation.slot].allocation_sample++;
                43:memblock_sync_pkg::vector_capacity_reject[allocation.slot].valid=0;
                44:memblock_sync_pkg::vector_capacity_reject[allocation.slot].is_fof=1;
                45:memblock_sync_pkg::vector_capacity_reject[allocation.slot].slot=6;
                46:memblock_sync_pkg::vector_capacity_reject[allocation.slot].generation++;
                47:memblock_sync_pkg::vector_capacity_reject[allocation.slot].allocation_sample++;
                48:memblock_sync_pkg::vector_capacity_reject[allocation.slot].rob_value++;
                49:memblock_sync_pkg::vector_capacity_reject[allocation.slot].pdest++;
                50:memblock_sync_pkg::vector_capacity_reject[allocation.slot].uop_idx=0;
                51:memblock_sync_pkg::vector_capacity_reject[allocation.slot].elem=2;
                52:memblock_sync_pkg::vector_capacity_reject[allocation.slot].inside_idx=0;
                53:memblock_sync_pkg::vector_capacity_reject[allocation.slot].vaddr++;
                54:memblock_sync_pkg::vector_capacity_reject[allocation.slot].mask=0;
                55:memblock_sync_pkg::vector_capacity_reject[allocation.slot].offset=1;
                56:memblock_sync_pkg::vector_capacity_reject[allocation.slot].aligned_type=2;
                57:memblock_sync_pkg::vector_capacity_reject[allocation.slot].reject_sample=allocation.allocation_sample;
                58:memblock_sync_pkg::vector_capacity_reject[allocation.slot].reject_sample=17;
                59:memblock_sync_pkg::vector_capacity_reject[allocation.slot].sample_seq=15;
                60:memblock_sync_pkg::vector_capacity_reject[allocation.slot].raw_version++;
                61:memblock_sync_pkg::vector_capacity_reject[allocation.slot].flush_epoch++;
                62:memblock_sync_pkg::vector_capacity_reject[allocation.slot].paddr=48'h800080c0;
                63:rt.load_request_receipts.delete();
                64:rt.load_request_receipts[request_key].request_receipt=0;
                65:rt.load_request_receipts[request_key].allocation=1;
                66:rt.load_request_receipts[request_key].external_miss=1;
                67:rt.load_request_receipts[request_key].from_mab=1;
                68:rt.load_request_receipts[request_key].invalid_observation=1;
                69:rt.load_request_receipts[request_key].invalid_allocation=1;
                70:rt.load_request_receipts[request_key].slot=6;
                71:rt.load_request_receipts[request_key].generation++;
                72:rt.load_request_receipts[request_key].allocation_sample=9;
                73:rt.load_request_receipts[request_key].rob_value++;
                74:rt.load_request_receipts[request_key].pdest++;
                75:rt.load_request_receipts[request_key].uop_idx=0;
                76:rt.load_request_receipts[request_key].observation_version++;
                77:rt.load_request_receipts[request_key].sample_flush_epoch++;
                78:rt.load_request_receipts[request_key].sample_seq=10;
                79:rt.load_request_receipts[request_key].sample_seq=16;
                80:rt.load_request_receipts[request_key].vaddr++;
                81:rt.load_request_receipts[request_key].mask++;
                82:rt.load_request_receipts[request_key].aligned_type=2;
                83:rt.external_dependencies[logical_key]='{default:'0};
                84:rt.completed_load_flow_keys[completion_key]=1;
                85:begin dep='{default:'0};dep.completed=0;dep.miss.uop_idx=1;rt.external_dependencies["1:80001000:0:0:ff:0"]=dep;end
                86:for(int unsigned j=0;j<125;j++) rt.load_request_receipts[$sformatf("dummy_req_%0d",j)]='{default:'0};
                87:for(int unsigned j=0;j<125;j++) rt.external_dependencies[$sformatf("dummy_dep_%0d",j)]='{default:'0};
                88:for(int unsigned j=0;j<125;j++) rt.completed_load_flow_keys[$sformatf("dummy_done_%0d",j)]=1;
                89:begin
                    memblock_sync_pkg::vector_mab.valid=1;
                    memblock_sync_pkg::vector_mab.owner.valid=1;
                    memblock_sync_pkg::vector_mab.owner.slot=allocation.slot;
                    memblock_sync_pkg::vector_mab.owner.rob_flag=allocation.rob_flag;
                    memblock_sync_pkg::vector_mab.owner.rob_value=allocation.rob_value;
                    memblock_sync_pkg::vector_mab.owner.uop_idx=1;
                    memblock_sync_pkg::vector_mab.owner.pdest=allocation.pdest;
                    memblock_sync_pkg::vector_mab.owner.merge_generation=allocation.generation;
                    memblock_sync_pkg::vector_mab.owner.allocation_sample=allocation.allocation_sample;
                end
                90:begin
                    memblock_sync_pkg::vector_mab.valid=0;
                    memblock_sync_pkg::vector_mab_binding.valid=1;
                    memblock_sync_pkg::vector_mab.owner.valid=1;
                    memblock_sync_pkg::vector_mab.owner.slot=allocation.slot;
                    memblock_sync_pkg::vector_mab.owner.rob_flag=allocation.rob_flag;
                    memblock_sync_pkg::vector_mab.owner.rob_value=allocation.rob_value;
                    memblock_sync_pkg::vector_mab.owner.uop_idx=1;
                    memblock_sync_pkg::vector_mab.owner.pdest=allocation.pdest;
                    memblock_sync_pkg::vector_mab.owner.merge_generation=allocation.generation;
                    memblock_sync_pkg::vector_mab.owner.allocation_sample=allocation.allocation_sample;
                end
                91:begin
                    memblock_sync_pkg::vector_mab_blocked_request[0].valid=1;
                    memblock_sync_pkg::vector_mab_blocked_request[0].waiter.valid=1;
                    memblock_sync_pkg::vector_mab_blocked_request[0].waiter.slot=allocation.slot;
                    memblock_sync_pkg::vector_mab_blocked_request[0].waiter.rob_flag=allocation.rob_flag;
                    memblock_sync_pkg::vector_mab_blocked_request[0].waiter.rob_value=allocation.rob_value;
                    memblock_sync_pkg::vector_mab_blocked_request[0].waiter.uop_idx=1;
                    memblock_sync_pkg::vector_mab_blocked_request[0].waiter.pdest=allocation.pdest;
                    memblock_sync_pkg::vector_mab_blocked_request[0].waiter.merge_generation=allocation.generation;
                    memblock_sync_pkg::vector_mab_blocked_request[0].waiter.allocation_sample=allocation.allocation_sample;
                end
                92:begin
                    memblock_sync_pkg::vector_mab_blocked_request[6].valid=1;
                    memblock_sync_pkg::vector_mab_blocked_request[6].waiter.valid=1;
                    memblock_sync_pkg::vector_mab_blocked_request[6].waiter.slot=6;
                    memblock_sync_pkg::vector_mab_blocked_request[6].waiter.rob_value=8'd99;
                    memblock_sync_pkg::vector_mab_blocked_request[6].waiter.uop_idx=0;
                    memblock_sync_pkg::vector_mab_blocked_request[6].holder.valid=1;
                    memblock_sync_pkg::vector_mab_blocked_request[6].holder.slot=allocation.slot;
                    memblock_sync_pkg::vector_mab_blocked_request[6].holder.rob_flag=allocation.rob_flag;
                    memblock_sync_pkg::vector_mab_blocked_request[6].holder.rob_value=allocation.rob_value;
                    memblock_sync_pkg::vector_mab_blocked_request[6].holder.uop_idx=1;
                    memblock_sync_pkg::vector_mab_blocked_request[6].holder.pdest=allocation.pdest;
                    memblock_sync_pkg::vector_mab_blocked_request[6].holder.merge_generation=allocation.generation;
                    memblock_sync_pkg::vector_mab_blocked_request[6].holder.allocation_sample=allocation.allocation_sample;
                end
            endcase
            require(!watchdog.normal_capacity_external_wait(rt,1,16),
                $sformatf("normal capacity invalid mode%0d accepted",mode));
            require(!watchdog.normal_lq_head_external_wait_expected() &&
                !watchdog.normal_head_member_external_wait_expected(),
                $sformatf("normal wrapper invalid mode%0d accepted",mode));
            macro_boundary($sformatf("normal capacity invalid mode%0d bypassed6000",mode));
        end
        // 响应、MSHR、A与service window负例矩阵。
        for(int unsigned mode=0;mode<25;mode++) begin
            normal_capacity_fixture();saved_window=provider.service_window;
            case(mode)
                0:begin records[3].token=0;response_snapshot();provider.publish_service_window(this,saved_window);end
                1:begin records[3].source_generation=0;response_snapshot();provider.publish_service_window(this,saved_window);end
                2:begin records[3].owner_generation++;response_snapshot();provider.publish_service_window(this,saved_window);end
                3:provider.service_window.valid=0;
                4:provider.service_window.due_cycle=provider.service_window.service_cycle;
                5:provider.service_window.due_cycle=provider.service_window.service_cycle+1001;
                6:provider.service_window.sample_seq=15;
                7:provider.service_window.raw_version++;
                8:provider.invalidate(this);
                9:begin records[3].accept_sample=14;response_snapshot();provider.publish_service_window(this,saved_window);end
                10:memblock_sync_pkg::vector_mshr_validity[3].valid=0;
                11:memblock_sync_pkg::vector_diag_mshr_revoked[3]=1;
                12:memblock_sync_pkg::vector_mshr_validity[3].generation=0;
                13:memblock_sync_pkg::vector_mshr_validity[3].allocation_sample=0;
                14:memblock_sync_pkg::vector_mshr_validity[3].allocation_sample=17;
                15:memblock_sync_pkg::vector_mshr_validity[3].line_addr=48'h80001080;
                16:memblock_sync_pkg::vector_external_a[3].valid=0;
                17:memblock_sync_pkg::vector_external_a[3].source=4;
                18:memblock_sync_pkg::vector_external_a[3].raw_version++;
                19:memblock_sync_pkg::vector_external_a[3].mshr_generation++;
                20:memblock_sync_pkg::vector_external_a[3].mshr_allocation_sample++;
                21:memblock_sync_pkg::vector_external_a[3].line_addr+=64;
                22:memblock_sync_pkg::vector_external_a[3].accept_sample=13;
                23:memblock_sync_pkg::vector_external_a[3].accept_sample=17;
                24:memblock_sync_pkg::vector_capacity_waiting_grant[3]=0;
            endcase
            require(!watchdog.normal_capacity_external_wait(rt,1,16),
                $sformatf("normal capacity response/window invalid mode%0d accepted",mode));
            require(!watchdog.normal_lq_head_external_wait_expected() &&
                !watchdog.normal_head_member_external_wait_expected(),
                $sformatf("normal wrapper response/window invalid mode%0d accepted",mode));
            macro_boundary($sformatf("normal capacity response/window mode%0d bypassed6000",mode));
        end
        // lane负例矩阵：覆盖pressure、类型、容量、MSHR、provider、stop/flush/MAB与外部证明门槛。
        for(int unsigned lane=0;lane<2;lane++) for(int unsigned mode=0;mode<20;mode++) begin
            normal_capacity_fixture(1,lane);
            case(mode)
                0:begin pressure_capture[lane].valid=0;mon.publish_lane_merge_pressure(pressure_capture,16);memblock_sync_pkg::record_normal_wait_freeze();end
                1:rt.is_ordered=1;
                2:rt.is_fof=1;
                3:rt.is_store=1;
                4:memblock_sync_pkg::vector_capacity_reject[allocation.slot].is_fof=1;
                5:memblock_sync_pkg::vector_capacity_reject[allocation.slot].valid=0;
                6:memblock_sync_pkg::vector_capacity_full=0;
                7:memblock_sync_pkg::vector_capacity_sample=15;
                8:memblock_sync_pkg::vector_mshr_validity[3].valid=0;
                9:memblock_sync_pkg::vector_diag_mshr_revoked[3]=1;
                10:memblock_sync_pkg::vector_external_a[3].valid=0;
                11:provider.invalidate(this);
                12:provider.service_window.due_cycle=provider.service_window.service_cycle;
                13:data.flush_in_progress=1;
                14:data.active_redirect.valid=1;
                15:data.global_stop_prepare_requested=1;
                16:rt.uop[1].fire_count=0;
                17:rt.external_key_count[1]=1;
                18:begin
                    memblock_sync_pkg::vector_mab.valid=1;
                    memblock_sync_pkg::vector_mab.owner.valid=1;
                    memblock_sync_pkg::vector_mab.owner.slot=allocation.slot;
                    memblock_sync_pkg::vector_mab.owner.rob_flag=allocation.rob_flag;
                    memblock_sync_pkg::vector_mab.owner.rob_value=allocation.rob_value;
                    memblock_sync_pkg::vector_mab.owner.uop_idx=1;
                    memblock_sync_pkg::vector_mab.owner.pdest=allocation.pdest;
                    memblock_sync_pkg::vector_mab.owner.merge_generation=allocation.generation;
                    memblock_sync_pkg::vector_mab.owner.allocation_sample=allocation.allocation_sample;
                end
                19:begin
                    memblock_sync_pkg::vector_mab_blocked_request[6].valid=1;
                    memblock_sync_pkg::vector_mab_blocked_request[6].waiter.valid=1;
                    memblock_sync_pkg::vector_mab_blocked_request[6].waiter.slot=6;
                    memblock_sync_pkg::vector_mab_blocked_request[6].waiter.rob_value=8'd99;
                    memblock_sync_pkg::vector_mab_blocked_request[6].waiter.uop_idx=0;
                    memblock_sync_pkg::vector_mab_blocked_request[6].holder.valid=1;
                    memblock_sync_pkg::vector_mab_blocked_request[6].holder.slot=allocation.slot;
                    memblock_sync_pkg::vector_mab_blocked_request[6].holder.rob_flag=allocation.rob_flag;
                    memblock_sync_pkg::vector_mab_blocked_request[6].holder.rob_value=allocation.rob_value;
                    memblock_sync_pkg::vector_mab_blocked_request[6].holder.uop_idx=1;
                    memblock_sync_pkg::vector_mab_blocked_request[6].holder.pdest=allocation.pdest;
                    memblock_sync_pkg::vector_mab_blocked_request[6].holder.merge_generation=allocation.generation;
                    memblock_sync_pkg::vector_mab_blocked_request[6].holder.allocation_sample=allocation.allocation_sample;
                end
            endcase
            require(!watchdog.lane_global_merge_external_wait(lane,16),
                $sformatf("normal capacity lane invalid mode%0d lane%0d accepted",mode,lane));
            capacity_boundary($sformatf("normal capacity lane mode%0d",mode),lane);
        end
        memblock_sync_pkg::dut_sample_seq=15;errors.expected=0;
        `uvm_info("VEC_NORMAL_CAPACITY_WAIT_SOFT","normal capacity positive, isolation, lifecycle, dispatch and negative matrix PASS; software-only",UVM_LOW)
    endtask
    task macro_boundary(input string message);
        int unsigned before_count;
        before_count=progress_errors.count;watchdog.idle_count=5999;
        begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end
        // 和真实driver保持同样的驱动后hook合同；只等待本sample，不能直接检查未结算年龄。
        watchdog.dispatch_finish_sample_diagnostic();
        require(watchdog.idle_count==6000 && progress_errors.count==before_count+1,message);
    endtask
    // 抽象职责：建立普通load全部DATA已发、head前释放、head后WB顺序等待的正式软件账本。
    // head DATA1有两个真实格式MISS共用source；只有人工输入属于夹具，生产检查不作替代。
    task normal_pressure_fixture(input bit wrapped=0,input bit multi_pending=0,
        input longint unsigned merge_generation=1,input longint unsigned mshr_generation=3,
        input longint unsigned a_sample=14);
        main_control_transaction tr,other;
        memblock_vec_issue_item_t item;
        memblock_vec_runtime_event_t ev;
        memblock_sync_pkg::dispatch_raw_vec_flow_t raw;
        reset_fixture();
        if(wrapped) begin
            ctrl.lq_enq_ptr='{flag:0,value:(`MEMBLOCK_DUT_LQ_SIZE-4)};
            ctrl.lq_deq_ptr=ctrl.lq_enq_ptr;
        end
        tr=install(0,MEMBLOCK_VEC_FORM_NORMAL,0,2,8);
        route_members(0);rt=data.vec_runtime_table[0];
        require(rt.data_uop_num==4 && !rt.is_ordered && !rt.is_fof,"normal four-DATA fixture");
        for(int unsigned i=0;i<rt.data_uop_num;i++) begin
            item=data.vector_unordered_issue_q[0];
            require(data.reserve_vector_issue(item,0,ctrl.lq_deq_ptr,1),"normal DATA reservation");
            accept_item(item,0,10);
        end
        adapter=dispatch_monitor_event_adapter::type_id::create("normal_pressure_adapter");
        require(mon.begin_flow_observation(1),"normal capture begin");
        foreach(mon.slot_valid[i]) mon.slot_valid[i]=0;
        mon.new_mshr_mask='0;mon.captured_ordered_wait='0;
        captured[0]='0;captured[1]='0;
        for(int unsigned i=0;i<rt.data_uop_num;i++) begin
            raw='{default:'0};raw.allocation=1;raw.slot=4'(4+i);raw.generation=merge_generation;
            raw.allocation_sample=10;raw.sample_seq=10;raw.uop_idx=7'(i);
            raw.flow_budget=(i==1 || (multi_pending && i==2)) ? 2 : 0;
            raw.pdest=tr.vec_table.uop[i].pdest;
            raw.sample_flush_epoch=rt.activation_flush_epoch;
            raw.observation_version=memblock_sync_pkg::vector_flow_observation_version;
            send_raw(raw);
            if(raw.flow_budget!=0) begin
                given_request(raw,64'h80001000+64'(i*32),0,0,15);
                given_request(raw,64'h80001008+64'(i*32),1,0,15);
                raw.allocation=0;raw.external_miss=1;raw.handled_by_mshr=1;
                raw.mshr_id=3;raw.mshr_generation=mshr_generation;raw.mshr_allocation_sample=11;
                raw.miss_paddr=48'h80001000;raw.sample_seq=15;raw.mask=15;
                raw.vaddr=64'h80001000+64'(i*32);send_raw(raw);
                raw.elem_idx++;raw.vaddr+=8;send_raw(raw);
                if(i==1) miss=raw;
            end else begin
                ev=event_for(MEMBLOCK_VEC_WRITEBACK,0,i);ev.lq_start=rt.uop[i].lq_start;
                require(data.apply_vector_runtime_event(ev)==MEMBLOCK_VEC_APPLIED,"normal zero-budget WB");
            end
        end
        for(int unsigned offset=0;offset<rt.range_size;offset++)
            ctrl.settle_vector_entry(0,ctrl.advance_lq_key(rt.uop[0].lq_start,offset),'0);
        ctrl.release_lq(rt.range_size);
        other=install(1);route_members(1);data.main_table_ready=0;
        item=data.vector_unordered_issue_q[0];
        require(item.uid==1 && data.reserve_vector_issue(item,0,ctrl.lq_deq_ptr,1),"normal held reservation");
        watchdog=memblock_vector_dispatch_xaction::type_id::create("normal_pressure_watchdog");
        watchdog.scheduler=scheduler;watchdog.warn_cycles=6000;
        watchdog.item_by_lane[0]=item;watchdog.occupied[0]=1;
        watchdog.memblock_dispatch_ready_timeout=5000;held=watchdog;progress_errors.count=0;errors.expected=0;
        mon.mshr_generation[3]=mshr_generation;
        mon.mshr_owner[3]='{valid:1,line_addr:48'h80001000,generation:mshr_generation,allocation_sample:11};
        publish_group(15);
        memblock_sync_pkg::vector_external_a[3]='{valid:1,source:3,line_addr:48'h80001000,
            accept_sample:a_sample,mshr_generation:mshr_generation,mshr_allocation_sample:11,
            raw_version:memblock_sync_pkg::vector_flow_observation_version};
        pressure_sample='0;pressure_sample.pipe_ready=1;pressure_sample.threshold_valid=1;
        pressure_sample.head_uop_idx=1;pressure_sample.held_valid=1;pressure_sample.held_rob_value=1;
        pressure_sample.held_fuop=other.fuOpType;
        pressure_capture[1]='0;mon.decode_lane_merge_pressure(pressure_sample,0,pressure_capture[0]);
        require(pressure_capture[0].valid,"normal pressure decoder");
        mon.publish_lane_merge_pressure(pressure_capture,15);
        memblock_sync_pkg::record_normal_wait_freeze();
        provider=new();data.vector_external_provider=provider;
        foreach(records[i]) records[i]='0;
        records[3].valid=1;records[3].phase=MEMBLOCK_EXTERNAL_QUEUED;
        records[3].source=3;records[3].line_addr=48'h80001000;records[3].accept_sample=a_sample;
        records[3].token=1126;records[3].source_generation=2;
        records[3].reset_epoch=mem_access_base_sequence::l2_response_reset_epoch;
        records[3].owner_generation=mem_access_base_sequence::dcache_owner_generation;
        response_snapshot();
        require(watchdog.normal_lq_head_external_wait_expected(),"normal exact shared-source WAIT");
        begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end  // 对齐既有真实进展基线；绑定不提供新进展。
    endtask
    // 抽象职责：逐项撤销宏级证明或lane压力证明，验证既有driver5000/宏6000边界仍有效。
    task test_normal_pressure();
        string key;
        memblock_lq_map_key_t owner_key;
        memblock_vector_external_dependency_t dep;
        normal_pressure_fixture();age=4999;watchdog.idle_count=5999;
        repeat(20) begin settle();begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end end
        require(age==4999 && watchdog.idle_count==5999 && held.lane_blocker_renewals[0]==0 &&
            progress_errors.count==0 && rt.completed_load_flow_count==0 && rt.written_back_count==3 &&
            rt.released_count==rt.range_size,"normal WAIT changed age or execution/resource facts");
        key=rt.last_handled_miss_key[1];
        require(rt.external_dependencies[key].bound,"normal MISS response binding");
        records[3].token++;response_snapshot();expect_boundary("normal bound token changed");
        macro_boundary("normal bound token bypassed6000");
        normal_pressure_fixture(1,1);age=4999;settle();
        require(age==4999 && watchdog.normal_lq_head_external_wait_expected(),"wrapped multiple-DATA source sharing");
        for(int unsigned mode=0;mode<40;mode++) begin
            normal_pressure_fixture();key=rt.last_handled_miss_key[1];dep=rt.external_dependencies[key];
            owner_key=rob_order_util::lq_to_map_key(ctrl.lq_deq_ptr);
            case(mode)
                0:rt.uop[0].released_mask=0;
                1:rt.uop[2].released_mask=1;
                2:rt.uop[2].success=0;
                3:rt.uop[2].written_back=0;
                4:rt.uop[1].fire_count=0;
                5:rt.uop[1].issue_pending=1;
                6:rt.uop[1].send_reserved=1;
                7:rt.uop[1].terminal=1;
                8:rt.load_flow_budget[1]=3;
                9:rt.load_flow_budget_valid[1]=0;
                10:rt.external_completed_count[1]=1;
                11:rt.external_diagnostic_invalid[1]=1;
                12:rt.is_ordered=1;
                13:rt.is_fof=1;
                14:rt.is_store=1;
                15:rt.fault_count=1;
                16:rt.replay_pending_count=1;
                17:data.active_redirect.valid=1;
                18:data.flush_in_progress=1;
                19:rt.enqueued_count--;
                20:rt.uop[3].range_confirmed=0;
                21:rt.uop[3].lq_start.value++;
                22:data.vec_range_owner_by_lq[owner_key].uid=1;
                23:data.vec_range_owner_by_lq[owner_key].dynamic_epoch++;
                24:data.vec_range_owner_by_lq[owner_key].vuopIdx=2;
                25:ctrl.lq_deq_ptr.value++;
                26:records[3].phase=MEMBLOCK_EXTERNAL_DRIVEN;
                27:records[3].phase=MEMBLOCK_EXTERNAL_UNKNOWN;
                28:records[3].valid=0;
                29:records[3].reset_epoch++;
                30:records[3].owner_generation++;
                31:memblock_sync_pkg::vector_mshr_validity[3].generation++;
                32:memblock_sync_pkg::vector_merge_validity[5].valid=0;
                33:memblock_sync_pkg::vector_external_a[3].source=4;
                34:memblock_sync_pkg::vector_diag_merge_revoked[5]=1;
                35:memblock_sync_pkg::vector_diag_mshr_revoked[3]=1;
                36:memblock_sync_pkg::vector_diag_freeze_valid=0;
                37:begin dep.miss.generation++;rt.external_dependencies[key]=dep;end
                38:begin dep.miss.sample_seq=20;rt.external_dependencies[key]=dep;end
                39:memblock_sync_pkg::vector_external_capture_valid=0;
            endcase
            response_snapshot();
            require(!watchdog.normal_lq_head_external_wait_expected(),$sformatf("normal invalid mode%0d",mode));
            // fault计数首次增加属于既有真实结果进展；先让正式入口结算该拍，再测无后续进展的边界。
            begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end
            expect_boundary($sformatf("normal invalid mode%0d bypassed5000",mode));
            macro_boundary($sformatf("normal invalid mode%0d bypassed6000",mode));
        end
        for(int unsigned mode=0;mode<15;mode++) begin
            normal_pressure_fixture();
            case(mode)
                0:pressure_sample.buffer_allocated=1;
                1:pressure_sample.pipe_ready=0;
                2:pressure_sample.pipe_valid=1;
                3:pressure_sample.threshold_valid=0;
                4:pressure_sample.held_ready=1;
                5:pressure_sample.held_valid=0;
                6:pressure_sample.head_rob_value=1;
                7:pressure_sample.head_uop_idx=2;
                8:pressure_sample.held_rob_value=2;
                9:pressure_sample.held_uop_idx=1;
                10:pressure_sample.held_fuop++;
                11:pressure_sample.pipe_ready=1'bx;
                12:pressure_sample.threshold_valid=1'bz;
                13:held.item_by_lane[0].dynamic_epoch++;
                14:rt=data.vec_runtime_table[1];
            endcase
            if(mode==14) rt.uop[0].send_reserved=0;
            mon.decode_lane_merge_pressure(pressure_sample,0,pressure_capture[0]);
            mon.revoke_changed_lane_merge_pressure(pressure_capture);
            mon.publish_lane_merge_pressure(pressure_capture,15);
            expect_boundary($sformatf("pressure/held invalid mode%0d bypassed5000",mode));
        end
        test_normal_publication_lifecycle();
        `uvm_info("VEC_NORMAL_PRESSURE_SOFT","normal global pressure, wrapped range, shared source and strict timeout gates PASS",UVM_LOW)
    endtask
    // 抽象职责：用真实四态采样helper产生撤资格，验证发布生命周期及非head逐键核验。
    task test_normal_publication_lifecycle();
        memblock_sync_pkg::dispatch_raw_vec_flow_t raw;
        memblock_vector_external_dependency_t dep;
        memblock_lq_map_key_t owner_key;
        main_control_transaction other;
        memblock_vec_issue_item_t item;
        string chosen;
        bit found;
        for(int unsigned mode=0;mode<3;mode++) begin
            normal_pressure_fixture();raw=mon.slot_owner[5];
            case(mode)
                0:mon.observe_external_merge_slot(5,0,raw.rob_flag,raw.rob_value,raw.pdest,raw.uop_idx,0);
                1:mon.observe_external_mshr(3,0,0,0,0,48'h80001000,48'h80001000);
                2:mon.observe_external_mshr(3,0,0,0,1,48'h80001000,48'hxxxxxxxxxxxx);
            endcase
            memblock_sync_pkg::record_normal_wait_freeze();
            expect_boundary($sformatf("silent/unknown resource invalidation%0d bypassed5000",mode));
            macro_boundary($sformatf("silent/unknown resource invalidation%0d bypassed6000",mode));
        end
        normal_pressure_fixture();raw=mon.slot_owner[5];
        mon.note_normal_merge_allocation(5,1);memblock_sync_pkg::record_normal_wait_freeze();
        expect_boundary("pre-anchor NEW ALLOC bypassed5000");macro_boundary("pre-anchor NEW ALLOC bypassed6000");
        raw.generation++;raw.sample_seq=15;raw.allocation_sample=15;send_raw(raw);
        publish_group(15);response_snapshot();
        require(!memblock_sync_pkg::vector_diag_merge_revoked[5] &&
            rt.load_flow_allocation[1].allocation.generation==raw.generation,
            "complete formal ALLOC publication did not consume revoke/update binding");
        expect_boundary("old MISS survived published new Merge generation");
        macro_boundary("old MISS survived published new Merge generation6000");
        normal_pressure_fixture();mon.note_normal_merge_allocation(5,0);mon.note_normal_merge_allocation(6,1);
        publish_group(15);response_snapshot();
        require(memblock_sync_pkg::vector_diag_merge_revoked[5] &&
            memblock_sync_pkg::vector_diag_merge_revoked[6],"unknown allocation cleared same-group revoke");
        expect_boundary("unknown allocation permitted pressure WAIT");
        normal_pressure_fixture();mon.observe_external_mshr(3,0,1,0,1,48'h80001000,48'h80001000);
        memblock_sync_pkg::record_normal_wait_freeze();
        require(memblock_sync_pkg::vector_diag_mshr_revoked[3] && mon.mshr_owner[3].generation==4,
            "real new MSHR decoder failed to revoke same-source/line old generation");
        expect_boundary("pre-anchor MSHR reuse bypassed5000");macro_boundary("pre-anchor MSHR reuse bypassed6000");
        publish_group(15);
        memblock_sync_pkg::vector_external_a[3]='{valid:1,source:3,line_addr:48'h80001000,
            accept_sample:15,mshr_generation:4,mshr_allocation_sample:15,
            raw_version:memblock_sync_pkg::vector_flow_observation_version};
        records[3].accept_sample=15;records[3].source_generation++;records[3].token++;response_snapshot();
        require(!memblock_sync_pkg::vector_diag_mshr_revoked[3] &&
            memblock_sync_pkg::vector_external_a[3].valid,"new MSHR/A group incomplete");
        expect_boundary("old MISS survived healthy new MSHR/A/provider group");
        macro_boundary("old MISS survived healthy new MSHR/A/provider group6000");
        normal_pressure_fixture(0,0,2,4,15);age=4999;settle();
        require(age==4999 && watchdog.normal_lq_head_external_wait_expected(),"healthy matching new generations rejected");
        for(int unsigned mode=0;mode<2;mode++) begin
            normal_pressure_fixture(0,1);found=0;
            foreach(rt.external_dependencies[key]) begin
                if(rt.external_dependencies[key].miss.uop_idx==(mode ? 1 : 2) &&
                   (mode==0 || key!=rt.last_handled_miss_key[1])) begin chosen=key;found=1;break;end
            end
            require(found,"nonhead/nonlast dependency fixture missing");
            dep=rt.external_dependencies[chosen];dep.miss.pdest++;rt.external_dependencies[chosen]=dep;
            expect_boundary("nonhead/nonlast shared-source key bypassed5000");
            macro_boundary("nonhead/nonlast shared-source key bypassed6000");
        end
        normal_pressure_fixture();
        owner_key=rob_order_util::lq_to_map_key(ctrl.advance_lq_key(rt.uop[2].lq_start,1));
        data.vec_range_owner_by_lq.delete(owner_key);
        expect_boundary("nonhead range owner missing bypassed5000");macro_boundary("nonhead owner missing bypassed6000");
        normal_pressure_fixture();other=install(2);route_members(2);data.main_table_ready=0;
        item=data.vector_unordered_issue_q[$];
        require(item.uid==2 && data.reserve_vector_issue(item,1,ctrl.lq_deq_ptr,1),"lane1 real reservation");
        held.item_by_lane[1]=item;held.occupied[1]=1;pressure_capture[1]=pressure_capture[0];
        pressure_capture[1].held_rob_value=2;pressure_capture[1].held_fuop=other.fuOpType;
        mon.publish_lane_merge_pressure(pressure_capture,15);
        age=4999;settle(1,1);require(age==4999,"legal lane1 pressure rejected");
        pressure_capture[0].valid=0;mon.revoke_changed_lane_merge_pressure(pressure_capture);
        expect_boundary("lane0 revoke bypassed5000");
        age=4999;settle(1,1);require(age==4999,"lane0 revoke changed lane1 qualifier");
        normal_pressure_fixture();raw=miss;raw.external_miss=0;raw.sample_seq=16;send_raw(raw);
        raw.elem_idx=0;raw.vaddr-=8;send_raw(raw);
        memblock_sync_pkg::dut_sample_seq=16;publish_group(16);response_snapshot();
        require(!watchdog.normal_lq_head_external_wait_expected(),"completed head budget retained WAIT");
        begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end require(watchdog.idle_count==0,"real completed FLOW failed to clear age");
        expect_boundary("completed head budget bypassed5000");macro_boundary("completed head budget bypassed6000");
        memblock_sync_pkg::dut_sample_seq=15;
        normal_pressure_fixture();rt.uop[1].written_back=1;
        require(!watchdog.normal_lq_head_external_wait_expected(),"WB head retained WAIT");
        expect_boundary("WB head bypassed5000");macro_boundary("WB head bypassed6000");
    endtask
    // 抽象职责：保留原normal head，正式构造兄弟DATA1异常而健康DATA0仍等待的年轻宏。
    // 所有人工事件只用于软件合同；不改变旧默认夹具，不给真实DUT制造FLOW/WB。
    task global_sibling_fault_fixture(input int unsigned lane=0,input bit progress_only=0);
        main_control_transaction tr;
        memblock_vec_issue_item_t item;
        memblock_vec_runtime_event_t ev;
        memblock_vector_runtime sibling;
        require(lane<2,"global sibling fixture lane");
        memblock_sync_pkg::dut_sample_seq=15;normal_pressure_fixture();
        data.release_vector_send_reservation(watchdog.item_by_lane[0]);
        watchdog.occupied[0]=0;data.fixture_clear_vector_driver_pending_lane(0);
        tr=install(2,MEMBLOCK_VEC_FORM_NORMAL,0,1,8);route_members(2);data.main_table_ready=0;
        sibling=data.vec_runtime_table[2];
        require(sibling.data_uop_num==2 && sibling.dynamic_epoch==0,"global sibling needs real two-DATA layout");
        item='{uid:2,dynamic_epoch:0,vuopIdx:1,kind:MEMBLOCK_VEC_ISSUE_DATA,replay_seq:0};
        require(data.reserve_vector_issue(item,1-lane,ctrl.lq_deq_ptr,1),"global sibling DATA1 reserve");
        accept_item(item,1-lane,10);ev=event_for(MEMBLOCK_VEC_FAULT,2,1);ev.exception_vec=24'h20;
        require(data.apply_vector_runtime_event(ev)==MEMBLOCK_VEC_APPLIED,"global sibling formal FAULT");
        item.vuopIdx=0;
        require(data.reserve_vector_issue(item,lane,ctrl.lq_deq_ptr,1),"global sibling healthy DATA0 reserve");
        watchdog.install_lane_item(item,lane);held=watchdog;
        pressure_sample.held_rob_flag=sibling.rob_key.flag;pressure_sample.held_rob_value=sibling.rob_key.value;
        pressure_sample.held_uop_idx=0;pressure_sample.held_fuop=tr.fuOpType;
        pressure_capture[0]='0;pressure_capture[1]='0;
        mon.decode_lane_merge_pressure(pressure_sample,0,pressure_capture[lane]);
        require(pressure_capture[lane].valid && sibling.fault_count==1 && sibling.uop[1].fault &&
            !sibling.uop[0].fault && data.vector_can_issue(2,0,0) &&
            watchdog.lane_held_sibling_fault_can_wait(lane),"global sibling held not formally eligible");
        if(progress_only) begin
            foreach(records[i]) records[i]='0;
            memblock_sync_pkg::vector_external_a[3]='0;
        end
        global_head_progress_publish(15);
        require(watchdog.normal_lq_head_external_wait_expected()==!progress_only,
            "global sibling fixture head response phase");
    endtask
    // 抽象职责：经真实driver检查严格5000边界，捕获器只接收本软件子场景明确期待的一次错误。
    function void global_sibling_fault_boundary(input int unsigned lane,input string message);
        int unsigned caught_before;
        caught_before=errors.caught;age=4999;errors.expected=1;settle(1,lane);
        require(age==5000 && errors.expected==0 && errors.caught==caught_before+1,message);
    endfunction
    // 抽象职责：两lane真实兄弟FAULT的全局WAIT/FLOW进展及拒绝边界，保持原执行事实和RNG。
    task test_global_sibling_fault_wait();
        memblock_vector_runtime sibling;
        status_transaction sibling_status;
        memblock_sync_pkg::dispatch_raw_vec_flow_t completed;
        memblock_lq_map_key_t head_key;
        process diagnostic_process;
        string randstate;
        int unsigned flows_before,wb_before,released_before,renewals_before;
        for(int unsigned lane=0;lane<2;lane++) begin
            global_sibling_fault_fixture(lane);sibling=data.vec_runtime_table[2];
            flows_before=rt.completed_load_flow_count;wb_before=rt.written_back_count;released_before=rt.released_count;
            age=4999;watchdog.idle_count=5999;diagnostic_process=process::self();randstate=diagnostic_process.get_randstate();
            for(int unsigned retry=0;retry<7000;retry++) begin
                global_head_progress_publish(16+retry);settle(1,lane);begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end
                require(age==4999 && watchdog.idle_count==5999 && progress_errors.count==0 &&
                    randstate==diagnostic_process.get_randstate(),"global sibling WAIT changed age/RNG");
            end
            require(rt.completed_load_flow_count==flows_before && rt.written_back_count==wb_before &&
                rt.released_count==released_before && sibling.fault_count==1 && sibling.uop[1].fault &&
                sibling.uop[0].fire_count==0 && sibling.uop[0].issue_pending && sibling.uop[0].send_reserved &&
                !sibling.uop[0].fault,"global sibling WAIT manufactured progress/canceled held");
            global_sibling_fault_fixture(lane,1);
            require(!watchdog.dispatch_lane_blocker_progress(lane,1,15) &&
                watchdog.lane_global_progress_baseline[lane].valid,"global sibling first sight must only establish baseline");
            renewals_before=watchdog.lane_global_blocker_renewals[lane];
            completed=miss;completed.external_miss=0;completed.handled_by_mshr=0;completed.sample_seq=16;
            send_raw(completed);global_head_progress_publish(16);age=4999;settle(1,lane);
            require(age==0 && watchdog.lane_global_blocker_renewals[lane]==renewals_before+1 &&
                rt.load_flow_completed[1]==1,"global sibling actual head FLOW did not renew once");
            settle(1,lane);require(age==1,"global sibling duplicate query renewed head FLOW");
            send_raw(completed);global_head_progress_publish(17);settle(1,lane);
            require(age==2 && watchdog.lane_global_blocker_renewals[lane]==renewals_before+1,
                "global sibling duplicate FLOW renewed age");
            // 不合法例外必须撤基线；恢复后不能领取失效窗口中已经到达的完成。
            global_sibling_fault_fixture(lane,1);sibling_status=data.get_status(2);
            require(!watchdog.dispatch_lane_blocker_progress(lane,1,15) &&
                watchdog.lane_global_progress_baseline[lane].valid,"global sibling restore baseline");
            sibling_status.fault=0;completed=miss;completed.external_miss=0;completed.handled_by_mshr=0;completed.sample_seq=16;
            send_raw(completed);global_head_progress_publish(16);
            require(!watchdog.dispatch_lane_blocker_progress(lane,1,16) &&
                !watchdog.lane_global_progress_baseline[lane].valid,"invalid sibling exception retained global baseline");
            sibling_status.fault=1;global_head_progress_publish(17);
            global_sibling_fault_boundary(lane,"restored sibling exception borrowed old FLOW");
        end
        for(int unsigned mode=0;mode<41;mode++) begin
            global_sibling_fault_fixture(1);sibling=data.vec_runtime_table[2];sibling_status=data.get_status(2);
            head_key=rob_order_util::lq_to_map_key(ctrl.lq_deq_ptr);
            case(mode)
                0:sibling.fault_count=0;
                1:sibling_status.fault=0;
                2:sibling_status.exception_pending=0;
                3:sibling.uop[0].fault=1;
                4:sibling.uop[0].terminal=1;
                5:sibling.uop[0].written_back=1;
                6:sibling.uop[0].canceled=1;
                7:sibling.uop[0].replay_pending=1;
                8:sibling.uop[0].issue_pending=0;
                9:sibling.uop[0].issue_accepted=1;
                10:sibling.uop[0].send_reserved=0;
                11:sibling.uop[0].send_lane_valid=0;
                12:sibling.uop[0].send_lane=0;
                13:sibling.dynamic_epoch++;
                14:sibling_status.dynamic_epoch++;
                15:watchdog.item_by_lane[1].replay_seq++;
                16:sibling.is_store=1;
                17:sibling.is_ordered=1;
                18:sibling.is_fof=1;
                19:sibling.replay_pending_count++;
                20:sibling_status.active=0;
                21:sibling_status.rob_commit=1;
                22:sibling_status.terminal_done=1;
                23:sibling.canceled=1;
                24:data.active_redirect.valid=1;
                25:data.flush_in_progress=1;
                26:memblock_sync_pkg::vector_lane_merge_pressure[1].valid=0;
                27:memblock_sync_pkg::vector_lane_merge_pressure[1].held_rob_value++;
                28:memblock_sync_pkg::vector_lane_merge_pressure[1].head_rob_value++;
                29:data.vec_range_owner_by_lq[head_key].uid=1;
                30:rt.fault_count=1;
                31:rt.external_diagnostic_invalid[1]=1;
                32:records[3].phase=MEMBLOCK_EXTERNAL_DRIVEN;
                33:records[3].phase=MEMBLOCK_EXTERNAL_UNKNOWN;
                34:records[3].token++;
                35:records[3].source_generation++;
                36:memblock_sync_pkg::vector_mshr_validity[3].generation++;
                37:memblock_sync_pkg::vector_merge_validity[5].generation++;
                38:memblock_sync_pkg::vector_external_a[3].valid=0;
                39:memblock_sync_pkg::vector_diag_freeze_valid=0;
                40:memblock_sync_pkg::vector_lane_merge_pressure[1].head_uop_idx=0;
            endcase
            response_snapshot();
            require(!watchdog.lane_global_merge_external_wait(1,tick),$sformatf("global sibling reject mode%0d",mode));
            global_sibling_fault_boundary(1,$sformatf("global sibling mode%0d bypassed5000",mode));
        end
        global_sibling_fault_fixture(1);response_snapshot(1);
        global_sibling_fault_boundary(1,"global sibling real D backpressure bypassed5000");
        global_sibling_fault_fixture(1);provider.invalidate(this);
        global_sibling_fault_boundary(1,"global sibling unhealthy provider bypassed5000");
        memblock_sync_pkg::dut_sample_seq=15;
        `uvm_info("VEC_GLOBAL_SIBLING_FAULT_SOFT_PASS","49 scenarios: two-lane7000 WAIT, formal FLOW once, baseline restore,41 rejects and original5000/RNG PASS; software only",UVM_LOW)
    endtask
    // 抽象职责：按真实observer冻结/发布顺序输入软件MAB事实，不向RTL驱动任何端口。
    function void publish_mab_group(input longint unsigned at_sample);
        memblock_sync_pkg::vector_external_a_t empty_a;
        empty_a='0;memblock_sync_pkg::record_normal_wait_freeze();
        mon.publish_external_dependencies(at_sample,empty_a);mon.publish_lane_blockers(captured,at_sample);
        mon.publish_vector_mab(at_sample);mon.finish_external_publication(at_sample);
        tick=at_sample;memblock_sync_pkg::dut_sample_seq=at_sample;response_snapshot();
    endfunction
    // 抽象职责：从4 DATA有序head正式账本构造唯一MAB admission、一次真实格式子请求和handled MISS。
    task ordered_mab_fixture(input logic [10:0] first_cause=11'h10,input bit bind_first=1,
        input int unsigned budget=2,input bit completed_prefix=0,
        input int unsigned current_data=0,input int unsigned lane=0,input int unsigned fault_prefix_count=0);
        memblock_vec_issue_item_t item;
        memblock_sync_pkg::dispatch_raw_vec_flow_t completed;
        macro_fixture(current_data,budget,0,1,lane,fault_prefix_count);
        if(completed_prefix) begin
            require(budget==2,"last MAB fixture requires one completed plus one pending flow");
            given_request(allocation,64'h80001000,0,0,16'h000f);
            completed=allocation;completed.allocation=0;completed.sample_seq=12;
            completed.vaddr=64'h80001000;completed.mask=16'h000f;send_raw(completed);
        end
        item=data.vector_unordered_issue_q[0];
        require(item.uid==1 && data.reserve_vector_issue(item,lane,ctrl.lq_deq_ptr,1),"MAB held reservation");
        watchdog.item_by_lane[lane]=item;watchdog.occupied[lane]=1;
        watchdog.memblock_dispatch_ready_timeout=5000;held=watchdog;errors.expected=0;
        mab_sample='0;
        foreach(mab_admissions[i]) mab_admissions[i]='0;
        foreach(mab_elements[i]) mab_elements[i]='0;
        mab_elements[lane].valid=1;mab_elements[lane].ready=1;mab_elements[lane].inst_type=3;
        mab_elements[lane].slot=4;mab_elements[lane].pdest=allocation.pdest;
        mab_elements[lane].hw_uop_idx=7;mab_elements[lane].elem_idx=8'(completed_prefix);
        mab_elements[lane].vaddr=64'h8000103c;mab_elements[lane].mask=16'hf000;
        mon.observe_vector_ordered_element(mab_elements);publish_mab_group(12);
        mab_admissions[0].valid=1;mab_admissions[0].ready=1;mab_admissions[0].isvec=1;
        mab_admissions[0].slot=4;mab_admissions[0].pdest=allocation.pdest;
        mab_admissions[0].hw_uop_idx=7;mab_admissions[0].elem_idx=8'(completed_prefix);
        mab_admissions[0].vaddr=50'h8000103c;
        mab_admissions[0].fullva=64'h8000103c;
        mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(13);
        mab_sample.owner=mab_admissions[0];mab_sample.owner.ready=0;
        mab_admissions[0]='0;
        mab_sample.state=2;mab_sample.request_valid=1;mab_sample.request_ready=1;
        mab_sample.request_pdest=allocation.pdest;mab_sample.request_hw_uop=7;
        mab_sample.request_vaddr=50'h8000103c;mab_sample.request_fullva=64'h8000103c;
        mab_sample.request_mask=16'hf000;
        mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(14);
        mab_sample.state=3;mab_sample.request_valid=0;mab_sample.request_ready=0;
        mab_sample.response_valid=1;mab_sample.response_from_mab=1;
        mab_sample.response_pdest=allocation.pdest;mab_sample.response_hw_uop=7;
        mab_sample.response_vaddr=50'h8000103c;mab_sample.response_fullva=64'h8000103c;
        mab_sample.causes=first_cause;mab_sample.handled=1;mab_sample.trigger=4'hf;
        mab_sample.mshr=3;mab_sample.paddr=48'h8000103c;
        mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(15);
        require(rt.load_flow_budget[current_data]==budget && rt.external_key_count[current_data]==int'(completed_prefix) &&
            rt.external_completed_count[current_data]==int'(completed_prefix) && rt.load_flow_completed[current_data]==int'(completed_prefix),
            "MAB fixture changed formal budget/completed prefix");
        if(first_cause==11'h10 && bind_first)
            require(watchdog.ordered_mab_oldest_external_wait_expected(),"low-part MAB QUEUED proof rejected");
        else if(first_cause!=11'h10)
            require(!watchdog.ordered_mab_oldest_external_wait_expected(),"nonMISS response granted WAIT");
        else require(memblock_sync_pkg::vector_mab.has_miss && !memblock_sync_pkg::vector_mab_binding.valid,
            "unbound first MISS fixture unexpectedly consumed proof");
        if(bind_first) begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end
        else void'(watchdog.observe_oldest_macro_progress());
    endtask
    // 抽象职责：验证高part必须用自己的实际vaddr/MSHR/A/provider重建证明，不能继承低part绑定。
    task ordered_mab_high_part(input bit older_a=0);
        mab_sample.state=2;mab_sample.cur_ptr=1;mab_sample.response_valid=0;
        mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(16);
        require(!watchdog.ordered_mab_oldest_external_wait_expected() &&
            !memblock_sync_pkg::vector_mab_binding.valid,"part switch retained low-part permit/binding");
        age=100;watchdog.idle_count=100;settle();begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end
        require(age==101 && watchdog.idle_count==101,"unproven part transition cleared or held age");
        mab_sample.request_valid=1;mab_sample.request_ready=1;
        mab_sample.request_vaddr=50'h80001040;mab_sample.request_mask=16'h000f;
        mon.mshr_owner[4]='{valid:1,line_addr:48'h80001040,generation:5,allocation_sample:11};
        mon.mshr_generation[4]=5;
        // 先发布真实MSHR新代，再输入该代A；否则发布MSHR会按正式生命周期撤掉过早设置的A。
        mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(17);
        memblock_sync_pkg::vector_external_a[4]='{valid:1,source:4,line_addr:48'h80001040,
            accept_sample:(older_a ? 14 : 17),mshr_generation:5,mshr_allocation_sample:11,
            raw_version:memblock_sync_pkg::vector_flow_observation_version};
        records[4]=records[3];records[4].source=4;records[4].line_addr=48'h80001040;
        records[4].accept_sample=(older_a ? 14 : 17);records[4].token=2226;records[4].source_generation=3;
        mab_sample.state=3;mab_sample.request_valid=0;mab_sample.request_ready=0;
        mab_sample.response_valid=1;mab_sample.response_vaddr=50'h80001040;
        mab_sample.response_fullva=64'h80001040;mab_sample.mshr=4;mab_sample.paddr=48'h80001040;
        mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(18);
        require(mab_sample.request_fullva==64'h8000103c &&
            watchdog.ordered_mab_oldest_external_wait_expected(),"high part own address/source proof rejected");
        age=4999;watchdog.idle_count=5999;settle();begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end
        require(age==4999 && watchdog.idle_count==5999 &&
            memblock_sync_pkg::vector_mab_binding.source==4,"high-part WAIT changed age/inherited low binding");
    endtask
    // 抽象职责：用真实计龄入口验证MAB等待/撤资格和持续poison，保留原普通计数与标量隔离。
    task test_ordered_mab_wait();
        longint unsigned incarnation,part;
        memblock_lq_map_key_t key;
        memblock_sync_pkg::dispatch_raw_vec_flow_t changed;
        ordered_mab_fixture();age=4999;watchdog.idle_count=5999;
        incarnation=memblock_sync_pkg::vector_mab.owner.incarnation;
        part=memblock_sync_pkg::vector_mab.part_generation;
        for(int unsigned retry=0;retry<1262;retry++) begin
            mab_sample.state=2;mab_sample.response_valid=0;
            mab_sample.request_valid=1;mab_sample.request_ready=1;
            mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(16+retry*2);
            settle();begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end
            mab_sample.state=3;mab_sample.request_valid=0;mab_sample.request_ready=0;mab_sample.response_valid=1;
            mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(17+retry*2);
            settle();begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end
        end
        require(age==4999 && watchdog.idle_count==5999 && rt.external_key_count[0]==0 &&
            rt.load_flow_completed[0]==0 && rt.written_back_count==0 && rt.released_count==0 &&
            memblock_sync_pkg::vector_mab.owner.incarnation==incarnation &&
            memblock_sync_pkg::vector_mab.part_generation==part,"MAB retry changed context/age/execution facts");
        ordered_mab_fixture();ordered_mab_high_part();
        // 合并到已存在MSHR时，A可以早于当前part首次请求，精确物理代次仍必须一致。
        ordered_mab_fixture();ordered_mab_high_part(1);
        require(watchdog.ordered_mab_oldest_external_wait_expected(),"earlier same-generation A coalescing rejected");
        // 高part迟到的低part返回不能因elem零占位或相同ROB而误接纳。
        mab_sample.state=2;mab_sample.response_valid=0;mab_sample.request_valid=1;mab_sample.request_ready=1;
        mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(19);
        mab_sample.state=3;mab_sample.request_valid=0;mab_sample.request_ready=0;mab_sample.response_valid=1;
        mab_sample.response_vaddr=50'h8000103c;mab_sample.response_fullva=64'h8000103c;
        mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(20);
        expect_boundary("late low response qualified high part");macro_boundary("late low response bypassed6000");
        for(int unsigned mode=0;mode<42;mode++) begin
            ordered_mab_fixture();
            key=rob_order_util::lq_to_map_key(ctrl.lq_deq_ptr);
            case(mode)
                0:records[3].phase=MEMBLOCK_EXTERNAL_DRIVEN;
                1:records[3].phase=MEMBLOCK_EXTERNAL_UNKNOWN;
                2:records[3].valid=0;
                3:records[3].token++;
                4:records[3].source_generation++;
                5:records[3].reset_epoch++;
                6:records[3].owner_generation++;
                7:memblock_sync_pkg::vector_mshr_validity[3].generation++;
                8:memblock_sync_pkg::vector_external_a[3].source=4;
                9:memblock_sync_pkg::vector_external_a[3].valid=0;
                10:memblock_sync_pkg::vector_diag_mshr_revoked[3]=1;
                11:memblock_sync_pkg::vector_diag_merge_revoked[4]=1;
                12:memblock_sync_pkg::vector_diag_freeze_valid=0;
                13:memblock_sync_pkg::vector_mab.owner.merge_generation++;
                14:memblock_sync_pkg::vector_mab.owner.elem_idx++;
                15:memblock_sync_pkg::vector_mab.owner.hw_uop_idx++;
                16:memblock_sync_pkg::vector_mab.owner.reset_epoch++;
                17:memblock_sync_pkg::vector_mab.owner.raw_version++;
                18:memblock_sync_pkg::vector_mab.first_request_sample=20;
                19:memblock_sync_pkg::vector_mab.request_seen=0;
                20:memblock_sync_pkg::vector_mab.has_miss=0;
                21:memblock_sync_pkg::vector_mab.poisoned=1;
                22:begin memblock_sync_pkg::vector_ordered_element[0].valid=0;memblock_sync_pkg::vector_ordered_element_by_slot[0][4].valid=0;end
                23:begin memblock_sync_pkg::vector_ordered_element[0].elem_inside++;memblock_sync_pkg::vector_ordered_element_by_slot[0][4].elem_inside++;end
                24:memblock_sync_pkg::vector_lane_ordered_wait[0]=0;
                25:rt.load_flow_budget[0]=0;
                26:rt.load_flow_budget_valid[0]=0;
                27:rt.external_key_count[0]=1;
                28:rt.external_diagnostic_invalid[0]=1;
                29:rt.uop[0].last_fire_lane=1;
                30:rt.uop[1].fire_count=1;
                31:rt.uop[1].send_reserved=1;
                32:rt.uop[1].issue_pending=0;
                33:rt.is_fof=1;
                34:rt.is_store=1;
                35:rt.is_ordered=0;
                36:rt.fault_count++;
                37:rt.replay_pending_count++;
                38:data.active_redirect.valid=1;
                39:data.flush_in_progress=1;
                40:data.vec_range_owner_by_lq[key].uid=1;
                41:rt.uop[0].replay_seq++;
            endcase
            response_snapshot();
            require(!watchdog.ordered_mab_oldest_external_wait_expected(),$sformatf("MAB reject mode%0d",mode));
            // 首次真实结果增加沿原路径清龄，之后的无进展拍才验证精确6000边界。
            begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end
            if(mode>=30 && mode<=32) begin
                age=4999;settle();require(age==4999,"macro-only successor mutation changed current lane causal proof");
            end else expect_boundary($sformatf("MAB reject mode%0d bypassed5000",mode));
            macro_boundary($sformatf("MAB reject mode%0d bypassed6000",mode));
        end
        ordered_mab_fixture();records[3].token++;response_snapshot();
        require(!watchdog.ordered_mab_oldest_external_wait_expected() &&
            memblock_sync_pkg::vector_mab_binding.poisoned,"binding conflict did not persistently poison context");
        records[3].token--;publish_mab_group(15);
        require(memblock_sync_pkg::vector_mab_binding.poisoned &&
            !watchdog.ordered_mab_oldest_external_wait_expected(),"same-context publication revived conflicted binding");
        expect_boundary("restored token revived poisoned context");macro_boundary("poisoned context bypassed6000");
        for(int unsigned mode=0;mode<12;mode++) begin
            ordered_mab_fixture();
            // 从合法低part出发，先产生下一真实请求，再独立破坏返回字段。
            mab_sample.state=2;mab_sample.response_valid=0;mab_sample.request_valid=1;mab_sample.request_ready=1;
            mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(16);
            mab_sample.state=3;mab_sample.request_valid=0;mab_sample.request_ready=0;mab_sample.response_valid=1;
            case(mode)
                0:mab_sample.response_from_mab=0;
                1:mab_sample.response_wakeup_selected=1;
                2:mab_sample.response_rob_value=1;
                3:mab_sample.response_pdest++;
                4:mab_sample.response_hw_uop++;
                5:mab_sample.response_vaddr++;
                6:mab_sample.response_fullva++;
                7:mab_sample.causes=0;
                8:mab_sample.handled=0;
                9:mab_sample.exceptions=1;
                10:mab_sample.trigger=0;
                11:mab_sample.response_valid=1'bx;
            endcase
            mon.observe_vector_mab(mab_sample,mab_admissions);
            memblock_sync_pkg::record_normal_wait_freeze();
            require(!memblock_sync_pkg::vector_mab.valid,"invalid response retained pre-anchor MAB permit");
            expect_boundary("invalid MAB response before anchor bypassed5000");
            publish_mab_group(17);macro_boundary("invalid MAB response after anchor bypassed6000");
        end
        ordered_mab_fixture();mon.observe_external_mshr(3,0,1,0,1,48'h80001000,48'h80001000);
        memblock_sync_pkg::record_normal_wait_freeze();expect_boundary("MAB pre-anchor same-source MSHR reuse");
        publish_mab_group(16);macro_boundary("MAB old MISS survived new MSHR publication");
        ordered_mab_fixture();mon.note_normal_merge_allocation(4,1);
        memblock_sync_pkg::record_normal_wait_freeze();expect_boundary("MAB pre-anchor Merge NEW ALLOC");
        test_mab_review_boundaries();test_mab_lifecycle_and_admission();
        ordered_mab_fixture();mon.begin_flow_observation(0);expect_boundary("MAB capture stop retained permit");
        ordered_mab_fixture();memblock_sync_pkg::clear_raw_monitor_queues();expect_boundary("MAB raw reset retained permit");
        memblock_sync_pkg::dut_sample_seq=15;
        `uvm_info("VEC_ORDERED_MAB_SOFT","two parts,1262 retries,exact bindings and strict timeout gates PASS;software only",UVM_LOW)
    endtask
    // 抽象职责：软件模拟split自然释放及driver无held；保留真实格式MAB/响应与执行账本。
    function void release_ordered_mab_split(input bit clear_held=1);
        sample.allocated=0;sample.pipe_valid=0;sample.pipe_ready=1;sample.buffer_ready=1;
        sample.held_valid=0;sample.held_ready=1;
        mon.decode_lane_blocker(sample,0,captured[0]);mon.captured_ordered_wait=0;
        if(clear_held) begin
            data.release_vector_send_reservation(watchdog.item_by_lane[0]);
            watchdog.occupied[0]=0;data.fixture_clear_vector_driver_pending_lane(0);
        end
        publish_mab_group(tick);
        require(!memblock_sync_pkg::vector_lane_blocker[0].valid &&
            !memblock_sync_pkg::vector_lane_ordered_wait[0],"released split retained blocker permit");
    endfunction
    // 抽象职责：验证最后flow的宏级等待与原lane背压资格分域，不以MAB排队替代完成。
    task test_ordered_last_flow_mab_wait();
        string rng_before;
        process current_process;
        memblock_lq_map_key_t owner_key;
        longint unsigned saved_token;
        for(int unsigned prefix=0;prefix<2;prefix++) begin
            ordered_mab_fixture(11'h10,1,prefix+1,bit'(prefix));release_ordered_mab_split();
            watchdog.idle_count=5999;current_process=process::self();rng_before=current_process.get_randstate();
            repeat(25) begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end
            require(watchdog.idle_count==5999 && progress_errors.count==0 &&
                rt.load_flow_completed[0]==prefix && rt.completed_load_flow_count==prefix &&
                rt.written_back_count==0 && rt.released_count==0 && !watchdog.occupied[0] &&
                rng_before==current_process.get_randstate(),"empty split last MAB changed age/results/RNG");
        end
        // 宏级单flow许可不能被lane入口借用；年轻held仍必须按原5000报告。
        ordered_mab_fixture(11'h10,1,1);release_ordered_mab_split(0);
        require(watchdog.ordered_mab_oldest_external_wait_expected(),"single MAB macro proof missing");
        expect_boundary("single MAB without blocker bypassed lane5000");
        watchdog.idle_count=5999;begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end
        require(watchdog.idle_count==5999,"lane failure invalidated independent macro proof");
        ordered_mab_fixture();release_ordered_mab_split();
        require(!watchdog.ordered_mab_oldest_external_wait_expected(),"multiple pending flows borrowed unique MAB proof");
        macro_boundary("multiple pending flows without split bypassed6000");
        // 复用原part切换源码测试，但保留held供其原lane检查；宏级检查随后释放split重验。
        for(int unsigned earlier=0;earlier<2;earlier++) begin
            ordered_mab_fixture(11'h10,1,1);ordered_mab_high_part(bit'(earlier));
            release_ordered_mab_split();watchdog.idle_count=5999;begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end
            require(watchdog.idle_count==5999 && memblock_sync_pkg::vector_mab_binding.source==4,
                "last high part without split rejected own response");
        end
        for(int unsigned mode=0;mode<40;mode++) begin
            ordered_mab_fixture(11'h10,1,1);release_ordered_mab_split();
            owner_key=rob_order_util::lq_to_map_key(ctrl.lq_deq_ptr);
            case(mode)
                0:records[3].phase=MEMBLOCK_EXTERNAL_DRIVEN;
                1:records[3].phase=MEMBLOCK_EXTERNAL_UNKNOWN;
                2:records[3].valid=0;
                3:records[3].token++;
                4:records[3].source_generation++;
                5:records[3].reset_epoch++;
                6:records[3].owner_generation++;
                7:memblock_sync_pkg::vector_mshr_validity[3].generation++;
                8:memblock_sync_pkg::vector_external_a[3].valid=0;
                9:memblock_sync_pkg::vector_diag_mshr_revoked[3]=1;
                10:memblock_sync_pkg::vector_diag_merge_revoked[4]=1;
                11:memblock_sync_pkg::vector_diag_freeze_valid=0;
                12:memblock_sync_pkg::vector_mab.owner.merge_generation++;
                13:memblock_sync_pkg::vector_mab.owner.elem_idx++;
                14:memblock_sync_pkg::vector_mab.owner.hw_uop_idx++;
                15:memblock_sync_pkg::vector_mab.owner.reset_epoch++;
                16:memblock_sync_pkg::vector_mab.owner.raw_version++;
                17:memblock_sync_pkg::vector_mab.request_seen=0;
                18:memblock_sync_pkg::vector_mab.has_miss=0;
                19:memblock_sync_pkg::vector_mab.poisoned=1;
                20:begin memblock_sync_pkg::vector_ordered_element[0].valid=0;memblock_sync_pkg::vector_ordered_element_by_slot[0][4].valid=0;end
                21:begin memblock_sync_pkg::vector_ordered_element[0].elem_inside++;memblock_sync_pkg::vector_ordered_element_by_slot[0][4].elem_inside++;end
                22:rt.load_flow_budget_valid[0]=0;
                23:rt.external_key_count[0]=1;
                24:rt.external_completed_count[0]=1;
                25:rt.uop[0].last_fire_lane=1;
                26:rt.uop[1].fire_count=1;
                27:rt.uop[1].send_reserved=1;
                28:rt.uop[1].issue_pending=0;
                29:rt.is_fof=1;
                30:rt.is_store=1;
                31:rt.fault_count++;
                32:rt.replay_pending_count++;
                33:data.active_redirect.valid=1;
                34:data.flush_in_progress=1;
                35:data.vec_range_owner_by_lq[owner_key].uid=1;
                36:rt.uop[0].replay_seq++;
                37:records[3].accept_sample++;
                38:memblock_sync_pkg::vector_merge_validity[4].valid=0;
                39:memblock_sync_pkg::vector_external_a[3].line_addr+=64;
            endcase
            response_snapshot();
            require(!watchdog.ordered_mab_oldest_external_wait_expected(),$sformatf("last MAB reject mode%0d",mode));
            begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end macro_boundary($sformatf("last MAB reject mode%0d bypassed6000",mode));
        end
        ordered_mab_fixture(11'h10,1,1);release_ordered_mab_split();response_snapshot(1);
        macro_boundary("last MAB real D backpressure bypassed6000");
        ordered_mab_fixture(11'h10,1,1);release_ordered_mab_split();provider.invalidate(this);
        macro_boundary("last MAB unhealthy provider bypassed6000");
        ordered_mab_fixture(11'h10,1,1);release_ordered_mab_split();
        saved_token=records[3].token;records[3].token++;response_snapshot();
        require(!watchdog.ordered_mab_oldest_external_wait_expected() &&
            memblock_sync_pkg::vector_mab_binding.poisoned,"last MAB token conflict did not poison");
        records[3].token=saved_token;publish_mab_group(tick);
        macro_boundary("last MAB restored token revived poisoned binding");
        memblock_sync_pkg::dut_sample_seq=15;
        `uvm_info("VEC_ORDERED_LAST_MAB_SOFT_PASS","49 scenarios: empty split last FLOW, exact binding, parts, RNG and original lane5000/macro6000 PASS; software only",UVM_LOW)
    endtask
    // 抽象职责：软件正式解除年轻held，保留当前有序split/MAB和独立内部stop2。
    // 前缀仍经原WB/资源接口构造；两lane均使用实际reserve/fire和decoder，不改生产状态。
    task ordered_internal_mab_fixture(input int unsigned lane=0,input int unsigned current_data=0);
        ordered_mab_fixture(11'h10,0,2,0,current_data,lane);
        data.release_vector_send_reservation(watchdog.item_by_lane[lane]);
        watchdog.occupied[lane]=0;data.fixture_clear_vector_driver_pending_lane(lane);
        sample.allocated=1;sample.pipe_valid=0;sample.pipe_ready=1;sample.buffer_ready=0;
        sample.held_valid=0;sample.held_ready=1;
        foreach(captured[i]) captured[i]='0;
        mon.decode_lane_blocker(sample,0,captured[lane]);mon.captured_ordered_wait=0;
        internal_sample='0;internal_sample.allocated=1;internal_sample.buffer_ready=0;
        internal_sample.rob_flag=allocation.rob_flag;internal_sample.rob_value=allocation.rob_value;
        internal_sample.uop_idx=allocation.uop_idx;internal_sample.pdest=allocation.pdest;
        internal_sample.slot=allocation.slot;internal_sample.inst_type=3;internal_sample.stop_state=2;
        foreach(mon.captured_ordered_internal_wait[i]) mon.captured_ordered_internal_wait[i]='0;
        mon.decode_ordered_internal_wait(internal_sample,0,mon.captured_ordered_internal_wait[lane]);
        // 原publisher已同时发布内部stop2；不能另写公开valid或重复加publisher。
        publish_mab_group(15);
        require(!memblock_sync_pkg::vector_lane_blocker[lane].valid &&
            !memblock_sync_pkg::vector_lane_ordered_wait[lane] &&
            memblock_sync_pkg::vector_ordered_internal_wait[lane].valid && !watchdog.occupied[lane],
            "internal MAB requires real empty held/blocker and independent stop2");
        require(rt.load_flow_budget[current_data]==2 && rt.load_flow_completed[current_data]==0 &&
            rt.external_key_count[current_data]==0 && rt.external_completed_count[current_data]==0 &&
            rt.uop[current_data].last_fire_lane==lane && rt.written_back_count==current_data &&
            rt.released_count==current_data*rt.range_size,
            "internal MAB must keep formal two-flow budget and released DATA prefix");
        require(watchdog.ordered_mab_oldest_external_wait_expected(),"internal MAB macro proof rejected");
        void'(watchdog.observe_oldest_macro_progress());
    endtask
    // 抽象职责：两lane/非零前缀持续等待、两part及撤资格边界，只验证软件合同。
    task test_ordered_internal_mab_wait();
        process diagnostic_process;
        string randstate;
        memblock_lq_map_key_t owner_key;
        longint unsigned saved_token;
        for(int unsigned lane=0;lane<2;lane++) begin
            for(int unsigned current_data=0;current_data<2;current_data++) begin
                ordered_internal_mab_fixture(lane,current_data);
                watchdog.idle_count=5999;diagnostic_process=process::self();
                randstate=diagnostic_process.get_randstate();
                for(int unsigned step=0;step<7000;step++) begin
                    publish_mab_group(16+step);begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end
                    require(watchdog.idle_count==5999 && progress_errors.count==0,
                        "internal MAB legal WAIT bypassed complete macro settlement");
                end
                require(randstate==diagnostic_process.get_randstate() &&
                    rt.load_flow_completed[current_data]==0 && rt.external_key_count[current_data]==0 &&
                    rt.completed_load_flow_count==0 && rt.written_back_count==current_data &&
                    rt.released_count==current_data*rt.range_size && !rt.uop[current_data].written_back &&
                    !rt.uop[current_data].fault && !watchdog.occupied[lane],
                    "internal MAB WAIT changed RNG or manufactured execution/resource progress");
                require(!watchdog.ordered_mab_part_queued(rt,current_data,lane,tick),
                    "lane default caller borrowed independent macro internal permission");
            end
            for(int unsigned earlier=0;earlier<2;earlier++) begin
                ordered_internal_mab_fixture(lane,1);
                mab_sample.state=2;mab_sample.cur_ptr=1;mab_sample.response_valid=0;
                mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(16);
                require(!watchdog.ordered_mab_oldest_external_wait_expected() &&
                    !memblock_sync_pkg::vector_mab_binding.valid,"internal MAB part inherited low binding");
                watchdog.idle_count=100;begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end
                require(watchdog.idle_count==101,"unproven internal MAB new part held or reset age");
                mab_sample.request_valid=1;mab_sample.request_ready=1;
                mab_sample.request_vaddr=50'h80001040;mab_sample.request_mask=16'h000f;
                mon.mshr_owner[4]='{valid:1,line_addr:48'h80001040,generation:5,allocation_sample:11};
                mon.mshr_generation[4]=5;
                mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(17);
                memblock_sync_pkg::vector_external_a[4]='{valid:1,source:4,line_addr:48'h80001040,
                    accept_sample:(earlier ? 14 : 17),mshr_generation:5,mshr_allocation_sample:11,
                    raw_version:memblock_sync_pkg::vector_flow_observation_version};
                records[4]=records[3];records[4].source=4;records[4].line_addr=48'h80001040;
                records[4].accept_sample=(earlier ? 14 : 17);records[4].token=2226;records[4].source_generation=3;
                mab_sample.state=3;mab_sample.request_valid=0;mab_sample.request_ready=0;
                mab_sample.response_valid=1;mab_sample.response_vaddr=50'h80001040;
                mab_sample.response_fullva=64'h80001040;mab_sample.mshr=4;mab_sample.paddr=48'h80001040;
                mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(18);
                require(watchdog.ordered_mab_oldest_external_wait_expected() &&
                    memblock_sync_pkg::vector_mab_binding.source==4,"internal high part lost exact own response");
                watchdog.idle_count=5999;begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end
                require(watchdog.idle_count==5999 && rt.load_flow_completed[1]==0 &&
                    rt.written_back_count==1 && rt.released_count==rt.range_size,
                    "internal high-part WAIT changed execution or age");
            end
        end
        for(int unsigned mode=0;mode<41;mode++) begin
            ordered_internal_mab_fixture(1,1);owner_key=rob_order_util::lq_to_map_key(ctrl.lq_deq_ptr);
            case(mode)
                0:memblock_sync_pkg::vector_ordered_internal_wait[1].valid=0;
                1:memblock_sync_pkg::vector_ordered_internal_wait[1].sample_seq--;
                2:memblock_sync_pkg::vector_ordered_internal_wait[1].sample_seq++;
                3:memblock_sync_pkg::vector_ordered_internal_wait[1].raw_version++;
                4:memblock_sync_pkg::vector_ordered_internal_wait[1].rob_flag^=1;
                5:memblock_sync_pkg::vector_ordered_internal_wait[1].rob_value++;
                6:memblock_sync_pkg::vector_ordered_internal_wait[1].uop_idx++;
                7:memblock_sync_pkg::vector_ordered_internal_wait[1].pdest++;
                8:memblock_sync_pkg::vector_ordered_internal_wait[1].slot=5;
                9:memblock_sync_pkg::vector_ordered_internal_wait[1].generation++;
                10:memblock_sync_pkg::vector_ordered_internal_wait[1].allocation_sample++;
                11:rt.uop[1].last_fire_lane=0;
                12:memblock_sync_pkg::vector_diag_freeze_valid=0;
                13:memblock_sync_pkg::vector_mab.owner.merge_generation++;
                14:begin memblock_sync_pkg::vector_ordered_element[1].valid=0;memblock_sync_pkg::vector_ordered_element_by_slot[1][4].valid=0;end
                15:records[3].phase=MEMBLOCK_EXTERNAL_DRIVEN;
                16:records[3].phase=MEMBLOCK_EXTERNAL_UNKNOWN;
                17:records[3].token++;
                18:records[3].owner_generation++;
                19:records[3].reset_epoch++;
                20:memblock_sync_pkg::vector_mshr_validity[3].generation++;
                21:memblock_sync_pkg::vector_external_a[3].valid=0;
                22:data.active_redirect.valid=1;
                23:data.flush_in_progress=1;
                24:data.vec_range_owner_by_lq[owner_key].uid=1;
                25:rt.uop[0].released_mask=0;
                26:rt.uop[2].fire_count=1;
                27:rt.uop[2].send_reserved=1;
                28:rt.uop[1].fault=1;
                29:rt.replay_pending_count=1;
                30:data.status_by_uid[0].exception_pending=1;
                31:rt.load_flow_allocation[1].dynamic_epoch++;
                32:rt.load_flow_budget_valid[1]=0;
                33:rt.load_flow_budget[1]=32;
                34:rt.external_key_count[1]=1;
                35:memblock_sync_pkg::vector_mab.has_miss=0;
                36:memblock_sync_pkg::vector_mab.poisoned=1;
                37:memblock_sync_pkg::vector_merge_validity[4].valid=0;
                38:rt.is_fof=1;
                39:rt.is_store=1;
                40:records[3].valid=0;
            endcase
            response_snapshot();
            require(!watchdog.ordered_mab_oldest_external_wait_expected(),$sformatf("internal MAB reject mode%0d",mode));
            macro_boundary($sformatf("internal MAB reject mode%0d bypassed6000",mode));
        end
        for(int unsigned mode=0;mode<3;mode++) begin
            ordered_internal_mab_fixture(0,1);
            if(mode==0) internal_sample.stop_state=1;
            if(mode==1) internal_sample.inst_type=0;
            mon.decode_ordered_internal_wait(internal_sample,mode==2,mon.captured_ordered_internal_wait[0]);
            mon.revoke_changed_ordered_internal_wait(mon.captured_ordered_internal_wait);
            require(!memblock_sync_pkg::vector_ordered_internal_wait[0].valid,
                "internal MAB revoker waited for anchor publication");
            macro_boundary("internal MAB pre-publication revoke bypassed6000");
            publish_mab_group(16);
            macro_boundary("internal MAB invalid publisher revived permission");
        end
        ordered_internal_mab_fixture(0,1);response_snapshot(1);
        macro_boundary("internal MAB real D backpressure bypassed6000");
        ordered_internal_mab_fixture(0,1);provider.invalidate(this);
        macro_boundary("internal MAB unhealthy provider bypassed6000");
        ordered_internal_mab_fixture(1,1);saved_token=records[3].token;
        records[3].token++;response_snapshot();
        require(!watchdog.ordered_mab_oldest_external_wait_expected() &&
            memblock_sync_pkg::vector_mab_binding.poisoned,"internal MAB token conflict did not poison");
        records[3].token=saved_token;publish_mab_group(16);
        macro_boundary("internal MAB restored token revived poisoned binding");
        memblock_sync_pkg::dut_sample_seq=15;
        `uvm_info("VEC_ORDERED_INTERNAL_MAB_SOFT_PASS","55 scenarios: two-lane/prefix7000 WAIT, parts,41 rejects,revoker/provider/poison and original6000/RNG PASS; software only",UVM_LOW)
    endtask
    // 抽象职责：独立核验review指出的持续拒绝、首次非MISS重试及held资格三个边界。
    task test_mab_review_boundaries();
        longint unsigned part;
        memblock_vector_runtime younger;
        status_transaction younger_status;
        for(int unsigned mode=0;mode<4;mode++) begin
            ordered_mab_fixture();part=memblock_sync_pkg::vector_mab.part_generation;
            require(memblock_sync_pkg::vector_mab_binding.valid &&
                !memblock_sync_pkg::vector_mab_binding.poisoned,"healthy initial binding required");
            case(mode)
                0:mab_sample.state=3'bxxx;
                1:mab_sample.cur_ptr=1'bx;
                2:mab_sample.owner.elem_idx=8'bxxxxxxxx;
                3:mab_sample.owner.vaddr++;
            endcase
            mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(16);
            mab_sample.state=2;mab_sample.cur_ptr=0;mab_sample.owner.elem_idx=0;
            mab_sample.owner.vaddr=50'h8000103c;mab_sample.response_valid=0;
            mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(17);
            require(memblock_sync_pkg::vector_mab.part_generation==part &&
                memblock_sync_pkg::vector_mab.poisoned && memblock_sync_pkg::vector_mab_binding.valid &&
                !memblock_sync_pkg::vector_mab_binding.poisoned &&
                !watchdog.ordered_mab_oldest_external_wait_expected(),"unknown/mismatch rebuilt same context and cleared private poison");
            expect_boundary("unknown/mismatch recovery revived binding5000");macro_boundary("unknown/mismatch recovery revived binding6000");
        end
        ordered_mab_fixture(11'h20);
        require(!memblock_sync_pkg::vector_mab.has_miss && !memblock_sync_pkg::vector_mab.poisoned &&
            !memblock_sync_pkg::vector_mab_binding.valid,"first legitimate nonMISS retry was permanently poisoned");
        mab_sample.state=2;mab_sample.response_valid=0;mab_sample.request_valid=1;mab_sample.request_ready=1;
        mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(16);
        mab_sample.state=3;mab_sample.request_valid=0;mab_sample.request_ready=0;mab_sample.response_valid=1;
        mab_sample.causes=11'h10;mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(17);
        require(watchdog.ordered_mab_oldest_external_wait_expected(),"handled MISS after first nonMISS retry rejected");
        age=4999;settle();require(age==4999,"retry to MISS failed actual driver WAIT");
        for(int unsigned mode=0;mode<18;mode++) begin
            ordered_mab_fixture();younger=data.vec_runtime_table[1];younger_status=data.get_status(1);
            case(mode)
                0:younger.is_fof=1;
                1:younger.is_store=1;
                2:younger.fault_count++;
                3:younger.replay_pending_count++;
                4:younger.canceled=1;
                5:younger_status.exception_pending=1;
                6:younger_status.fault=1;
                7:younger_status.replay_pending=1;
                8:younger_status.active=0;
                9:younger_status.rob_commit=1;
                10:younger.uop[0].send_reserved=0;
                11:younger.uop[0].send_lane_valid=0;
                12:younger.uop[0].send_lane=1;
                13:younger.uop[0].replay_seq++;
                14:younger.uop[0].written_back=1;
                15:younger.uop[0].fault=1;
                16:younger.uop[0].replay_pending=1;
                17:younger.uop[0].issue_pending=0;
            endcase
            require(watchdog.ordered_mab_oldest_external_wait_expected(),"held-only failure revoked independent oldest macro proof");
            expect_boundary($sformatf("held MAB gate%0d bypassed5000",mode));
        end
        for(int unsigned mode=0;mode<11;mode++) begin
            ordered_mab_fixture();mab_sample.state=2;mab_sample.response_valid=0;
            mab_sample.request_valid=1;mab_sample.request_ready=1;
            case(mode)
                0:mab_sample.request_ready=0;
                1:mab_sample.request_valid=0;
                2:mab_sample.request_rob_value++;
                3:mab_sample.request_hw_uop++;
                4:mab_sample.request_fullva++;
                5:mab_sample.request_mask^=1;
                6:mab_sample.request_vaddr++;
                7:mab_sample.request_ready=1'bx;
                8:mab_sample.owner.pdest++;
                9:mon.invalidate_vector_mab();
                10:mab_sample.uncache=1;
            endcase
            mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(16);
            mab_sample.state=3;mab_sample.request_valid=0;mab_sample.request_ready=0;mab_sample.response_valid=1;
            mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(17);
            expect_boundary($sformatf("request/admission gate%0d bypassed5000",mode));
            macro_boundary($sformatf("request/admission gate%0d bypassed6000",mode));
        end
        ordered_mab_fixture();mab_sample.state=2;mab_sample.response_valid=0;
        mab_sample.request_valid=1;mab_sample.request_ready=1;
        mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(16);
        mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(17);
        require(memblock_sync_pkg::vector_mab.poisoned,"second request with existing pending was accepted");
        expect_boundary("multiple pending requests bypassed5000");macro_boundary("multiple pending requests bypassed6000");
    endtask
    // 抽象职责：独立验证持续拒绝真实来源、正常生命周期恢复，以及三路admission合同。
    task test_mab_lifecycle_and_admission();
        longint unsigned part,incarnation;
        vector_merge_observer_pkg::vector_merge_observer_monitor::vector_mab_owner_sample_t original;
        for(int unsigned phase=0;phase<2;phase++) begin
            ordered_mab_fixture();part=memblock_sync_pkg::vector_mab.part_generation;
            mab_sample.cur_ptr=1'bx;mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(16);
            mab_sample.cur_ptr=0;mab_sample.state=phase ? 4 : 1;mab_sample.response_valid=0;
            mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(17);
            mab_sample.state=2;mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(18);
            require(memblock_sync_pkg::vector_mab.poisoned &&
                memblock_sync_pkg::vector_mab.part_generation==part,"state1/4 cleared same-part poison");
            expect_boundary("state1/4 recovery bypassed5000");macro_boundary("state1/4 recovery bypassed6000");
        end
        // 真实新admission才允许重新建立context；其前的未知不能提供此边界。
        ordered_mab_fixture();part=memblock_sync_pkg::vector_mab.part_generation;
        incarnation=memblock_sync_pkg::vector_mab.owner.incarnation;
        mab_sample.cur_ptr=1'bx;mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(16);
        mab_sample.cur_ptr=0;original=mab_sample.owner;
        mab_sample.owner.valid=0;mab_sample.state=0;mab_sample.response_valid=0;
        mab_admissions[0]=original;mab_admissions[0].ready=1;
        mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(17);
        mab_sample.owner=original;mab_admissions[0]='0;
        mab_sample.state=2;mab_sample.request_valid=1;mab_sample.request_ready=1;
        mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(18);
        mab_sample.state=3;mab_sample.request_valid=0;mab_sample.request_ready=0;mab_sample.response_valid=1;
        mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(19);
        require(memblock_sync_pkg::vector_mab.part_generation>part &&
            memblock_sync_pkg::vector_mab.owner.incarnation>incarnation &&
            !memblock_sync_pkg::vector_mab.poisoned && watchdog.ordered_mab_oldest_external_wait_expected(),
            "real new admission failed to establish independent healthy context");
        mon.begin_flow_observation(0);ordered_mab_fixture();
        require(watchdog.ordered_mab_oldest_external_wait_expected(),"reset/capture restart with real admission failed");
        // 尚未消费/绑定的首次MISS同样必须保留身份，不能经一次非MISS后偷偷换MSHR/source。
        for(int unsigned mode=0;mode<2;mode++) begin
            ordered_mab_fixture(11'h10,0);part=memblock_sync_pkg::vector_mab.part_generation;
            require(!memblock_sync_pkg::vector_mab_binding.valid && memblock_sync_pkg::vector_mab.first_miss_sample==15,
                "first handled MISS was already bound or unrecorded");
            mab_sample.state=2;mab_sample.response_valid=0;mab_sample.request_valid=1;mab_sample.request_ready=1;
            mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(16);
            mab_sample.state=3;mab_sample.request_valid=0;mab_sample.request_ready=0;mab_sample.response_valid=1;
            mab_sample.causes=11'h20;mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(17);
            require(!memblock_sync_pkg::vector_mab.has_miss && !memblock_sync_pkg::vector_mab.poisoned &&
                !memblock_sync_pkg::vector_mab_binding.valid,"nonMISS retry itself poisoned/bound unconsumed first MISS");
            mab_sample.state=2;mab_sample.response_valid=0;mab_sample.request_valid=1;mab_sample.request_ready=1;
            if(mode==0) begin
                mon.mshr_owner[4]='{valid:1,line_addr:48'h80001000,generation:5,allocation_sample:18};
                mon.mshr_generation[4]=5;
            end else begin
                mon.mshr_generation[3]=3;
                mon.observe_external_mshr(3,0,1,0,1,48'h80001000,48'h80001000);
            end
            mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(18);
            memblock_sync_pkg::vector_external_a[mode ? 3 : 4]='{valid:1,source:(mode ? 3 : 4),
                line_addr:48'h80001000,accept_sample:18,mshr_generation:(mode ? 4 : 5),
                mshr_allocation_sample:18,raw_version:memblock_sync_pkg::vector_flow_observation_version};
            records[mode ? 3 : 4]=records[3];records[mode ? 3 : 4].source=mode ? 3 : 4;
            records[mode ? 3 : 4].accept_sample=18;records[mode ? 3 : 4].token=3333;
            records[mode ? 3 : 4].source_generation++;
            mab_sample.state=3;mab_sample.request_valid=0;mab_sample.request_ready=0;mab_sample.response_valid=1;
            mab_sample.causes=11'h10;mab_sample.mshr=mode ? 3 : 4;
            mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(19);
            require(memblock_sync_pkg::vector_mab.poisoned &&
                memblock_sync_pkg::vector_mab.part_generation==part && !memblock_sync_pkg::vector_mab_binding.valid,
                "unbound first MISS changed source/MSHR through nonMISS retry");
            expect_boundary("unbound identity switch bypassed5000");macro_boundary("unbound identity switch bypassed6000");
        end
        for(int unsigned lane=0;lane<3;lane++) begin
            for(int unsigned mode=0;mode<5;mode++) begin
                ordered_mab_fixture();original=mab_sample.owner;
                incarnation=memblock_sync_pkg::vector_mab.owner.incarnation;
                mab_sample.owner.valid=0;mab_sample.state=0;mab_sample.response_valid=0;
                mab_admissions[lane]=original;mab_admissions[lane].ready=1;
                case(mode)
                    0:mab_admissions[lane].ready=0;
                    1:mab_admissions[lane].valid=0;
                    2:mab_admissions[lane].valid=1'bx;
                    3:mab_admissions[lane].ready=1'bz;
                    4:mab_admissions[(lane+1)%3]=mab_admissions[lane];
                endcase
                mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(16);
                require(!mon.vector_mab_admitted.valid &&
                    (mode==4 || mon.vector_mab_incarnation==incarnation),
                    "invalid admission created owner/incarnation before any request or MISS");
                foreach(mab_admissions[i]) mab_admissions[i]='0;
                mab_sample.owner=original;mab_sample.state=2;
                mab_sample.request_valid=1;mab_sample.request_ready=1;
                mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(17);
                require(!mon.vector_mab_current.valid && !mon.vector_mab_current.pending,
                    "invalid admission created request context/pending before any response");
                require(!memblock_sync_pkg::vector_mab.has_miss &&
                    !watchdog.ordered_mab_oldest_external_wait_expected(),"nonfire/unknown/multiple admission created new proof");
                expect_boundary("invalid three-way admission bypassed5000");macro_boundary("invalid three-way admission bypassed6000");
            end
            ordered_mab_fixture();part=memblock_sync_pkg::vector_mab.part_generation;
            incarnation=memblock_sync_pkg::vector_mab.owner.incarnation;
            mab_admissions[lane]=mab_sample.owner;mab_admissions[lane].ready=1;
            mab_admissions[lane].rob_value=1; // 年轻取消请求不应覆盖仍有效的老MAB归属。
            mab_sample.state=2;mab_sample.response_valid=0;
            mon.observe_vector_mab(mab_sample,mab_admissions,3'(1<<lane));publish_mab_group(16);
            require(memblock_sync_pkg::vector_mab.part_generation==part &&
                memblock_sync_pkg::vector_mab.owner.incarnation==incarnation &&
                watchdog.ordered_mab_oldest_external_wait_expected(),"redirect-canceled admission changed older valid context");
        end
    endtask
    // 抽象职责：跨真实时钟验证anchor不能替代observer本边沿冻结完成，不使用人为改时间。
    task test_normal_freeze_edge(input longint unsigned actual_sample);
        normal_pressure_fixture();
        // 旧专项只在同一时间片使用人工sample15；进入真实时钟前恢复公共producer的单调编号。
        memblock_sync_pkg::dut_sample_seq=actual_sample;
        @(negedge mon.vif.clk);
        // observer本拍尚未运行，保留完整旧组，仅推进公共anchor。
        tick=memblock_sync_pkg::peek_current_dut_global_sample()+1;
        memblock_sync_pkg::dut_sample_seq=tick;
        publish_group(tick);mon.publish_lane_merge_pressure(pressure_capture,tick);response_snapshot();
        require(!memblock_sync_pkg::normal_wait_freeze_current(),"old freeze watermark crossed real clock edge");
        expect_boundary("new anchor without observer freeze bypassed5000");
        macro_boundary("new anchor without observer freeze bypassed6000");
        memblock_sync_pkg::record_normal_wait_freeze();
        require(watchdog.normal_lq_head_external_wait_expected(),"fixture failed independently of freeze watermark");
    endtask
    // 软件独立8 DATA完整入队夹具：mask-off前缀正式零预算WB/释放，当前仅3个有效元素。
    function void full_route_internal_fixture(input int unsigned current=1,input int unsigned lane=0,
                                               input int unsigned head_value=52);
        main_control_transaction tr,other;
        memblock_vec_issue_item_t item;
        memblock_vec_runtime_event_t ev;
        memblock_sync_pkg::dispatch_raw_vec_flow_t prefix_allocation;
        memblock_vec_access_t static_access;
        reset_fixture();memblock_sync_pkg::dut_sample_seq=15;
        memblock_sync_pkg::vector_diag_merge_revoked='0;memblock_sync_pkg::vector_diag_mshr_revoked='0;
        tr=directed_vector(0,MEMBLOCK_VEC_FORM_NORMAL,MEMBLOCK_VEC_MODE_INDEXED_ORDERED,
            2,2,3,32,64'h80001000,4);
        tr.vec_table.static_cfg.vm=0;tr.vec_table.static_cfg.src_mask='1;
        for(int unsigned i=0;i<current*4;i++) tr.vec_table.static_cfg.src_mask[i]=0;
        tr.vec_table.static_cfg.src_mask[current*4+3]=0;
        foreach(tr.vec_table.uop[i]) tr.vec_table.uop[i].indexedSrc1=128'h0000000c000000080000000400000000;
        tr.vec_table.derive_vector_layout();tr.robIdx_flag=0;tr.robIdx_value=0;
        for(int unsigned element=0;element<32;element++) begin
            require(tr.vec_table.get_access(element,0,static_access) &&
                static_access.offset==longint'(element%4)*4 && static_access.vuopIdx==element/4 &&
                static_access.width_bytes==4,"full internal static index/address fixture");
            require(tr.vec_table.get_access(element,1,static_access)==
                (element>=current*4 && element!=current*4+3),"full internal static effective mask fixture");
        end
        data.set_main_transaction(0,tr);void'(data.init_vector_status_for_uid(0));
        complete_fixture_main_table();require(data.activate_vector_uid(0),"full internal activation");
        rt=data.vec_runtime_table[0];
        require(rt.data_uop_num==8 && rt.range_size==4,"full internal requires actual E32/M8 geometry");
        ctrl.lq_enq_ptr='{flag:0,value:head_value};ctrl.lq_deq_ptr=ctrl.lq_enq_ptr;
        route_members(0);adapter=dispatch_monitor_event_adapter::type_id::create("full_internal_adapter");
        require(mon.begin_flow_observation(1),"full internal observer begin");
        foreach(mon.slot_valid[i]) mon.slot_valid[i]=0;mon.new_mshr_mask='0;
        for(int unsigned i=0;i<=current;i++) begin
            item=data.vector_ordered_issue_q[0];
            require(data.reserve_vector_issue(item,lane,ctrl.lq_deq_ptr,1),"full internal ordered reservation");
            accept_item(item,lane,10);
            if(i<current) begin
                prefix_allocation='{default:'0};prefix_allocation.allocation=1;
                prefix_allocation.slot=8+i;prefix_allocation.generation=1;
                prefix_allocation.allocation_sample=10;prefix_allocation.sample_seq=10;
                prefix_allocation.uop_idx=7'(i);prefix_allocation.pdest=tr.vec_table.uop[i].pdest;
                prefix_allocation.sample_flush_epoch=rt.activation_flush_epoch;
                prefix_allocation.observation_version=memblock_sync_pkg::vector_flow_observation_version;
                send_raw(prefix_allocation);ev=event_for(MEMBLOCK_VEC_WRITEBACK,0,i);
                require(data.apply_vector_runtime_event(ev)==MEMBLOCK_VEC_APPLIED,"full internal zero-budget prefix WB");
                for(int unsigned offset=0;offset<rt.range_size;offset++)
                    ctrl.settle_vector_entry(0,ctrl.advance_lq_key(rt.uop[i].lq_start,offset),'0);
                ctrl.release_lq(rt.range_size);
            end
        end
        other=install(1);route_members(1);data.main_table_ready=0;
        allocation='{default:'0};allocation.allocation=1;allocation.slot=4;allocation.generation=1;
        allocation.allocation_sample=10;allocation.sample_seq=10;allocation.flow_budget=3;
        allocation.uop_idx=7'(current);allocation.pdest=tr.vec_table.uop[current].pdest;
        allocation.sample_flush_epoch=rt.activation_flush_epoch;
        allocation.observation_version=memblock_sync_pkg::vector_flow_observation_version;send_raw(allocation);
        given_request(allocation,64'h80001000,8'(current*4),0,15);
        given_request(allocation,64'h80001004,8'(current*4+1),1,16'hf0);
        captured[0]='0;captured[1]='0;mon.captured_ordered_wait='0;
        mon.captured_ordered_internal_wait[0]='0;mon.captured_ordered_internal_wait[1]='0;
        internal_sample='0;internal_sample.allocated=1;internal_sample.buffer_ready=0;
        internal_sample.rob_flag=allocation.rob_flag;internal_sample.rob_value=allocation.rob_value;
        internal_sample.pdest=allocation.pdest;internal_sample.uop_idx=allocation.uop_idx;
        internal_sample.slot=allocation.slot;internal_sample.inst_type=3;internal_sample.stop_state=2;
        mon.decode_ordered_internal_wait(internal_sample,0,mon.captured_ordered_internal_wait[lane]);
        mon.mshr_owner[3]='{valid:1,line_addr:48'h80001000,generation:3,allocation_sample:11};
        publish_group(15);
        memblock_sync_pkg::vector_external_a[3]='{valid:1,source:3,line_addr:48'h80001000,
            accept_sample:14,mshr_generation:3,mshr_allocation_sample:11,
            raw_version:memblock_sync_pkg::vector_flow_observation_version};
        provider=new();data.vector_external_provider=provider;foreach(records[i]) records[i]='0;
        records[3].valid=1;records[3].phase=MEMBLOCK_EXTERNAL_QUEUED;records[3].source=3;
        records[3].line_addr=48'h80001000;records[3].accept_sample=14;records[3].token=1126;
        records[3].source_generation=2;records[3].reset_epoch=mem_access_base_sequence::l2_response_reset_epoch;
        records[3].owner_generation=mem_access_base_sequence::dcache_owner_generation;response_snapshot();
        miss=allocation;miss.allocation=0;miss.external_miss=1;miss.handled_by_mshr=1;
        miss.mshr_id=3;miss.mshr_generation=3;miss.mshr_allocation_sample=11;
        miss.miss_paddr=48'h80001000;miss.sample_seq=15;miss.mask=15;
        miss.vaddr=64'h80001000;miss.elem_idx=8'(current*4);send_raw(miss);
        memblock_sync_pkg::record_normal_wait_freeze();
        watchdog=memblock_vector_dispatch_xaction::type_id::create("full_internal_watchdog");
        watchdog.scheduler=scheduler;watchdog.warn_cycles=6000;progress_errors.count=0;
        require(!memblock_sync_pkg::vector_lane_blocker[lane].valid &&
            !memblock_sync_pkg::vector_lane_ordered_wait[lane] &&
            memblock_sync_pkg::vector_ordered_internal_wait[lane].valid,"full internal must be independent of held");
        require(rt.initial_route_done && rt.enqueued_count==8 && rt.routed_count==8 &&
            rt.written_back_count==current && rt.released_count==current*4 &&
            rt.external_key_count[current]==1 && rt.load_flow_budget[current]==3,
            "full internal route/prefix/budget fixture");
        require(watchdog.ordered_oldest_external_wait_expected(),"full internal sufficient proof rejected");
        void'(watchdog.observe_oldest_macro_progress());watchdog.idle_count=5999;
    endfunction
    task full_route_internal_boundary(input string message);
        require(!watchdog.ordered_oldest_external_wait_expected(),message);
        // 人工变异先结算软件基线，不能将新fault等合法增量误判为稳定等待。
        void'(watchdog.observe_oldest_macro_progress());macro_boundary(message);
    endtask
    task test_full_route_internal_wait();
        memblock_sync_pkg::dispatch_raw_vec_flow_t changed;
        memblock_vector_external_dependency_t dep;
        memblock_lq_map_key_t owner_key;
        status_transaction changed_status;
        string key,randstate;
        process caller_process;
        int unsigned idx;
        for(int unsigned lane=0;lane<2;lane++) begin
            for(int unsigned point=0;point<3;point++) begin
                idx=point==2 ? 7 : point;full_route_internal_fixture(idx,lane);
                begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end require(watchdog.idle_count==5999,"full internal head/lane hold");
            end
            full_route_internal_fixture(0,lane,70);
            begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end require(watchdog.idle_count==5999,"full internal wrapping range hold");
        end
        full_route_internal_fixture();memblock_sync_pkg::dut_sample_seq=16;
        memblock_sync_pkg::record_normal_wait_freeze();
        require(watchdog.ordered_oldest_external_wait_expected(),"stable frozen S-1 receipt rejected");
        full_route_internal_fixture();caller_process=process::self();randstate=caller_process.get_randstate();
        for(int unsigned i=0;i<7000;i++) begin
            memblock_sync_pkg::dut_sample_seq=16+i;publish_group(16+i);response_snapshot();
            memblock_sync_pkg::record_normal_wait_freeze();begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end
            require(watchdog.idle_count==5999 && progress_errors.count==0,"full internal WAIT changed age");
            require(rt.written_back_count==1 && rt.released_count==4 && rt.completed_load_flow_count==0 &&
                rt.uop[2].fire_count==0,"full internal WAIT manufactured execution");
            require(caller_process.get_randstate()==randstate,"full internal WAIT changed RNG");
        end
        records[3].phase=MEMBLOCK_EXTERNAL_DRIVEN;response_snapshot();
        full_route_internal_boundary("full internal DRIVEN bypassed original6000");
        full_route_internal_fixture();changed=miss;changed.external_miss=0;changed.sample_seq=16;
        send_raw(changed);memblock_sync_pkg::dut_sample_seq=16;publish_group(16);response_snapshot();
        memblock_sync_pkg::record_normal_wait_freeze();begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end
        require(watchdog.idle_count==0 && rt.load_flow_completed[1]==1,"real internal FLOW failed original clear");
        full_route_internal_fixture();changed=miss;changed.external_miss=0;changed.sample_seq=16;send_raw(changed);
        changed=miss;changed.elem_idx++;changed.elem_inside=1;changed.vaddr+=4;changed.miss_paddr+=4;
        changed.mask=16'hf0;changed.sample_seq=16;send_raw(changed);
        memblock_sync_pkg::dut_sample_seq=16;publish_group(16);response_snapshot();memblock_sync_pkg::record_normal_wait_freeze();
        require(watchdog.ordered_oldest_external_wait_expected(),"completed key plus one internal MISS rejected");
        for(int unsigned mode=0;mode<78;mode++) begin
            full_route_internal_fixture();key=rt.last_handled_miss_key[1];dep=rt.external_dependencies[key];
            changed_status=data.get_status(0);
            owner_key=rob_order_util::lq_to_map_key(ctrl.lq_deq_ptr);
            case(mode)
                0:memblock_sync_pkg::vector_diag_freeze_valid=0;
                1:memblock_sync_pkg::vector_ordered_internal_wait[0].valid=0;
                2:memblock_sync_pkg::vector_ordered_internal_wait[0].sample_seq=16;
                3:memblock_sync_pkg::vector_ordered_internal_wait[0].sample_seq=13;
                4:memblock_sync_pkg::vector_ordered_internal_wait[0].raw_version++;
                5:memblock_sync_pkg::vector_ordered_internal_wait[0].rob_flag^=1;
                6:memblock_sync_pkg::vector_ordered_internal_wait[0].rob_value++;
                7:memblock_sync_pkg::vector_ordered_internal_wait[0].uop_idx++;
                8:memblock_sync_pkg::vector_ordered_internal_wait[0].pdest++;
                9:memblock_sync_pkg::vector_ordered_internal_wait[0].slot++;
                10:memblock_sync_pkg::vector_ordered_internal_wait[0].generation++;
                11:memblock_sync_pkg::vector_ordered_internal_wait[0].allocation_sample++;
                12:memblock_sync_pkg::vector_diag_merge_revoked[4]=1;
                13:memblock_sync_pkg::vector_diag_mshr_revoked[3]=1;
                14:rt.load_flow_allocation[1].valid=0;
                15:rt.load_flow_allocation[1].uid=1;
                16:rt.load_flow_allocation[1].dynamic_epoch++;
                17:begin dep.miss.generation++;rt.external_dependencies[key]=dep;end
                18:begin dep.miss.allocation_sample++;rt.external_dependencies[key]=dep;end
                19:begin dep.miss.slot++;rt.external_dependencies[key]=dep;end
                20:begin dep.completed=1;rt.external_dependencies[key]=dep;end
                21:begin dep.has_miss=0;rt.external_dependencies[key]=dep;end
                22:begin dep.miss.external_miss=0;rt.external_dependencies[key]=dep;end
                23:memblock_sync_pkg::vector_mshr_validity[3].generation++;
                24:memblock_sync_pkg::vector_external_a[3].accept_sample++;
                25:records[3].phase=MEMBLOCK_EXTERNAL_DRIVEN;
                26:records[3].phase=MEMBLOCK_EXTERNAL_UNKNOWN;
                27:records[3].token++;
                28:records[3].source_generation++;
                29:records[3].reset_epoch++;
                30:records[3].owner_generation++;
                31:memblock_sync_pkg::vector_mshr_validity[3].valid=0;
                32:memblock_sync_pkg::vector_merge_validity[4].valid=0;
                33:memblock_sync_pkg::vector_external_capture_valid=0;
                34:memblock_sync_pkg::vector_external_capture_sample=16;
                35:memblock_sync_pkg::vector_external_capture_sample=13;
                36:rt.replay_pending_count=1;
                37:rt.fault_count=1;
                38:data.flush_in_progress=1;
                39:data.active_redirect.valid=1;
                40:changed_status.redirect_pending=1;
                41:rt.uop[0].released_mask=0;
                42:rt.uop[2].fire_count=1;
                43:rt.uop[1].last_fire_lane=1;
                44:rt.last_handled_miss_key[1]="missing";
                45:begin changed=miss;changed.elem_idx++;changed.elem_inside=1;changed.vaddr+=4;
                    changed.miss_paddr+=4;changed.mask=16'hf0;send_raw(changed);end
                46:rt.load_flow_budget_valid[1]=0;
                47:rt.enqueued_count--;
                48:ctrl.lq_deq_ptr.value++;
                49:changed_status.active=0;
                50:provider.invalidate(this);
                51:memblock_sync_pkg::invalidate_vector_external_observation();
                52:rt.canceled=1;
                53:rt.uop[1].send_reserved=1;
                54:rt.uop[1].issue_pending=1;
                55:rt.external_diagnostic_invalid[1]=1;
                56:records[3].line_addr+=64;
                57:memblock_sync_pkg::vector_external_a[3].source=4;
                58:mon.revoke_lane_blockers_for_allocation(4);
                59:begin mon.captured_ordered_internal_wait[0].valid=0;
                    mon.revoke_changed_ordered_internal_wait(mon.captured_ordered_internal_wait);end
                60:begin dep.miss.observation_version++;rt.external_dependencies[key]=dep;end
                61:changed_status.exception_pending=1;
                62:begin dep.miss.sample_seq=16;rt.external_dependencies[key]=dep;end
                63:memblock_sync_pkg::vector_flow_observation_version++;
                64:data.vec_range_owner_by_lq[owner_key].dynamic_epoch++;
                65:rt.is_ordered=0;
                66:rt.is_store=1;
                67:rt.initial_route_done=0;
                68:rt.uop[1].released_mask=1;
                69:rt.uop[1].written_back=1;
                70:memblock_sync_pkg::vector_mshr_validity[3].allocation_sample++;
                71:memblock_sync_pkg::vector_external_a[3].raw_version++;
                72:records[3].accept_sample++;
                73:data.vector_external_provider=null;
                74:rt.uop[1].last_fire_sample_seq=12;
                75:begin dep.miss.handled_by_mshr=0;rt.external_dependencies[key]=dep;end
                76:begin dep.miss.miss_paddr+=64;rt.external_dependencies[key]=dep;end
                77:changed_status.rob_commit=1;
            endcase
            if(mode!=50) response_snapshot();
            full_route_internal_boundary($sformatf("full internal negative%0d bypassed original6000",mode));
        end
        `uvm_info("VEC_FULL_ROUTE_INTERNAL_SOFT_PASS","91 scenarios: full-route, released zero-budget prefix, current/S-1 receipt, RNG and original6000 PASS; software only",UVM_LOW)
    endtask
    // 抽象职责：独立固定输入构造head与holder不同DATA的共享MAB场景，所有事实经正式入口发布。
    // kind0=indexed，1/2=正负3 stride；软件人工输入不计DUT执行。年轻候选留队，两lane均无held。
    task same_macro_sibling_mab_fixture(input int unsigned kind=0,head_idx=0,
        input bit wrapped=0,input int unsigned fire_lane=0,input bit high_va=0,masked=0,record_rejection=1,retain_data1_miss=0,
        input int unsigned early_rejection_state=3);
        main_control_transaction tr,young;
        memblock_vec_issue_item_t item;
        memblock_vec_runtime_event_t ev;
        memblock_sync_pkg::dispatch_raw_vec_flow_t raw,early_alloc;
        bit [63:0] base,addresses[16],holder_address,offset_address;
        int unsigned budget,completed,holder_element,holder_idx;
        reset_fixture();memblock_sync_pkg::dut_sample_seq=10;
        memblock_sync_pkg::vector_diag_merge_revoked='0;memblock_sync_pkg::vector_diag_mshr_revoked='0;
        if(wrapped) begin
            ctrl.lq_enq_ptr='{flag:0,value:(`MEMBLOCK_DUT_LQ_SIZE-4)};ctrl.lq_deq_ptr=ctrl.lq_enq_ptr;
        end
        base=64'h8000100b;if(high_va) base|=64'hffff_ffc0_0000_0000;
        holder_idx=head_idx+2;
        holder_element=kind==1 ? 5 : holder_idx*2;
        tr=directed_vector(0,MEMBLOCK_VEC_FORM_NORMAL,
            kind==0 ? MEMBLOCK_VEC_MODE_INDEXED_UNORDERED : MEMBLOCK_VEC_MODE_STRIDED,
            3,kind==0 ? 1 : 3,3,kind==0 ? 8 : 16,base,kind==2 ? -3 : 3);
        // indexed独立给定每元素偏移3+16e：地址低14；stride正负3逐元素独立给定。
        foreach(tr.vec_table.uop[i]) begin
            tr.vec_table.uop[i].indexedSrc1='0;
            for(int unsigned j=0;j<8;j++)
                tr.vec_table.uop[i].indexedSrc1[j*16+:16]=16'(3+(i*2+j%2)*16);
        end
        if(masked) begin tr.vec_table.static_cfg.vm=0;tr.vec_table.static_cfg.src_mask='1;
            tr.vec_table.static_cfg.src_mask[7]=0;end
        tr.vec_table.derive_vector_layout();tr.update_vaddr();tr.robIdx_flag=0;tr.robIdx_value=0;
        data.set_main_transaction(0,tr);void'(data.init_vector_status_for_uid(0));complete_fixture_main_table();
        require(data.activate_vector_uid(0),"sibling activation");route_members(0);rt=data.vec_runtime_table[0];
        require(rt.data_uop_num==8 && rt.range_size==2 && holder_idx<4,"sibling natural8DATA/2entry geometry");
        for(int unsigned e=0;e<16;e++) begin
            case(kind)
                0:addresses[e]=base+3+e*16;
                1:addresses[e]=base+e*3;
                2:addresses[e]=base-e*3;
            endcase
        end
        holder_address=addresses[holder_element];
        require(holder_address[3:0]>8 && addresses[head_idx*2][3:0]>8,"sibling cross16 constants");
        for(int unsigned i=0;i<8;i++) begin
            item=data.vector_unordered_issue_q[0];
            require(data.reserve_vector_issue(item,fire_lane,ctrl.lq_deq_ptr,1),"sibling reserve");
            accept_item(item,fire_lane,10);
        end
        adapter=dispatch_monitor_event_adapter::type_id::create("sibling_mab_adapter");
        require(mon.begin_flow_observation(1),"sibling observer begin");
        foreach(mon.slot_valid[i]) mon.slot_valid[i]=0;mon.new_mshr_mask='0;
        foreach(mon.mshr_owner[i]) begin mon.mshr_owner[i]='0;mon.mshr_generation[i]=0;end
        mon.mshr_owner[3]='{valid:1,line_addr:48'(holder_address&~64'h3f),generation:3,allocation_sample:11};
        mon.mshr_generation[3]=3;
        // 偏移负例保留DATA1一笔实际普通MISS，保证该成员仍在待核验窗口，而非已WB成员。
        mon.mshr_owner[7]='{valid:1,line_addr:48'(addresses[2]&~64'h3f),generation:9,allocation_sample:11};
        mon.mshr_generation[7]=9;
        for(int unsigned i=0;i<8;i++) begin
            budget=0;completed=0;
            for(int unsigned j=0;j<2;j++)
                if(i*2+j<(kind==0 ? 8 : 16) && (!masked || i*2+j!=7)) budget++;
            raw='{default:'0};raw.allocation=1;raw.slot=4+i;raw.generation=1;
            raw.allocation_sample=10;raw.sample_seq=10;raw.uop_idx=7'(i);raw.flow_budget=budget;
            raw.pdest=tr.vec_table.uop[i].pdest;raw.sample_flush_epoch=rt.activation_flush_epoch;
            raw.observation_version=memblock_sync_pkg::vector_flow_observation_version;send_raw(raw);
            offset_address=kind==0 ? base : kind==1 ? base+i*6 : base-i*6;
            for(int unsigned j=0;j<2;j++) begin
                int unsigned e;e=i*2+j;
                if(e>=(kind==0 ? 8 : 16) || (masked && e==7)) continue;
                given_request(raw,addresses[e],8'(e),8'(kind==0 ? e%2 : j),
                    16'(32'hff<<addresses[e][3:0]),offset_address[3:0],3);
                if(i>=head_idx && addresses[e][3:0]>8) continue;
                raw.allocation=0;raw.sample_seq=15;raw.vaddr=addresses[e];raw.elem_idx=8'(e);
                raw.elem_inside=8'(kind==0 ? e%2 : j);raw.mask=16'(32'hff<<addresses[e][3:0]);
                raw.reg_offset=offset_address[3:0];raw.aligned_type=3;
                raw.external_miss=retain_data1_miss && i==1 && j==0;raw.handled_by_mshr=raw.external_miss;
                raw.miss_paddr=48'(addresses[e]);raw.mshr_id=7;raw.mshr_generation=9;raw.mshr_allocation_sample=11;
                send_raw(raw);
                if(!raw.external_miss) completed++;
                // 下个元素仍以原ALLOC结构传给given_request，不能继承FLOW标志。
                raw.allocation=1;raw.sample_seq=10;
            end
            if(i<head_idx || completed==budget) begin
                ev=event_for(MEMBLOCK_VEC_WRITEBACK,0,i);ev.lq_start=rt.uop[i].lq_start;
                require(data.apply_vector_runtime_event(ev)==MEMBLOCK_VEC_APPLIED,"sibling normal/zero-budget WB");
            end
        end
        for(int unsigned i=0;i<head_idx;i++) begin
            for(int unsigned j=0;j<2;j++) ctrl.settle_vector_entry(0,ctrl.advance_lq_key(rt.uop[i].lq_start,j),'0);
            ctrl.release_lq(2);
        end
        young=install(1);route_members(1);data.main_table_ready=0;
        watchdog=memblock_vector_dispatch_xaction::type_id::create("sibling_mab_watchdog");
        watchdog.scheduler=scheduler;watchdog.warn_cycles=6000;watchdog.memblock_dispatch_ready_timeout=5000;held=watchdog;
        require(data.vector_issue_queue_size()>0 && !watchdog.occupied[0] && !watchdog.occupied[1],
            "sibling must retain queued younger candidate with no held lanes");
        provider=new();data.vector_external_provider=provider;foreach(records[i]) records[i]='0;
        captured[0]='0;captured[1]='0;mon.captured_ordered_wait='0;publish_group(15);
        memblock_sync_pkg::vector_external_a[3]='{valid:1,source:3,line_addr:mon.mshr_owner[3].line_addr,
            accept_sample:14,mshr_generation:3,mshr_allocation_sample:11,
            raw_version:memblock_sync_pkg::vector_flow_observation_version};
        records[3].valid=1;records[3].phase=MEMBLOCK_EXTERNAL_QUEUED;records[3].source=3;
        records[3].line_addr=mon.mshr_owner[3].line_addr;records[3].accept_sample=14;records[3].token=1870;
        records[3].source_generation=2;records[3].reset_epoch=mem_access_base_sequence::l2_response_reset_epoch;
        records[3].owner_generation=mem_access_base_sequence::dcache_owner_generation;
        mab_sample='0;foreach(mab_admissions[i]) mab_admissions[i]='0;
        allocation=rt.load_flow_allocation[holder_idx].allocation;
        mab_admissions[0].valid=1;mab_admissions[0].ready=1;mab_admissions[0].isvec=1;
        mab_admissions[0].slot=4'(allocation.slot);mab_admissions[0].pdest=allocation.pdest;
        mab_admissions[0].hw_uop_idx=7'(holder_idx);mab_admissions[0].elem_idx=8'(holder_element);
        mab_admissions[0].elem_inside=8'(holder_element%2);
        mab_admissions[0].vaddr=50'(holder_address);mab_admissions[0].fullva=holder_address;
        mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(12);
        mab_sample.owner=mab_admissions[0];mab_sample.owner.ready=0;mab_admissions[0]='0;
        if(early_rejection_state<2) begin
            early_alloc=rt.load_flow_allocation[head_idx].allocation;
            mab_sample.state=3'(early_rejection_state);
            mab_admissions[1].valid=1;mab_admissions[1].ready=0;mab_admissions[1].isvec=1;
            mab_admissions[1].slot=4'(early_alloc.slot);mab_admissions[1].pdest=early_alloc.pdest;
            mab_admissions[1].hw_uop_idx=7'(head_idx);mab_admissions[1].elem_idx=8'(head_idx*2);
            mab_admissions[1].vaddr=50'(addresses[head_idx*2]);mab_admissions[1].fullva=addresses[head_idx*2];
            mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(13);
            require(!memblock_sync_pkg::vector_mab.owner.valid &&
                mon.vector_mab_blocked_current[4+head_idx].valid &&
                memblock_sync_pkg::vector_mab_blocked_request[4+head_idx].valid &&
                memblock_sync_pkg::vector_mab_blocked_request[4+head_idx].blocked_sample==13,
                "early admission/live holder witness must survive before first part");
            require(!watchdog.normal_head_serial_mab_external_wait_expected(0,1),
                "early witness alone must not grant pre-part wait");
            mab_admissions[1]='0;
        end
        mab_sample.state=2;mab_sample.request_valid=1;mab_sample.request_ready=1;
        mab_sample.request_pdest=allocation.pdest;mab_sample.request_hw_uop=7'(holder_idx);
        mab_sample.request_vaddr=50'(holder_address);mab_sample.request_fullva=holder_address;
        mab_sample.request_mask=16'(32'hff<<holder_address[3:0]);
        mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(early_rejection_state<2 ? 14 : 13);
        mab_sample.state=3;mab_sample.request_valid=0;mab_sample.request_ready=0;
        mab_sample.response_valid=1;mab_sample.response_from_mab=1;mab_sample.response_pdest=allocation.pdest;
        mab_sample.response_hw_uop=7'(holder_idx);mab_sample.response_vaddr=mab_sample.request_vaddr;
        mab_sample.response_fullva={14'b0,mab_sample.request_vaddr};mab_sample.causes=11'h10;
        mab_sample.handled=1;mab_sample.trigger=4'hf;mab_sample.mshr=3;mab_sample.paddr=48'(holder_address);
        allocation=rt.load_flow_allocation[head_idx].allocation;
        mab_admissions[1].valid=record_rejection && early_rejection_state>=2;mab_admissions[1].ready=0;mab_admissions[1].isvec=1;
        mab_admissions[1].slot=4'(allocation.slot);mab_admissions[1].pdest=allocation.pdest;
        mab_admissions[1].hw_uop_idx=7'(head_idx);mab_admissions[1].elem_idx=8'(head_idx*2);
        mab_admissions[1].elem_inside=0;mab_admissions[1].vaddr=50'(addresses[head_idx*2]);
        mab_admissions[1].fullva=addresses[head_idx*2];
        mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(15);
        mab_admissions[1]='0;mab_sample.response_valid=0;
        progress_errors.count=0;errors.expected=0;
        if(early_rejection_state<2) require(memblock_sync_pkg::vector_mab_blocked_request[4+head_idx].blocked_sample==13,
            "post-MISS publication replaced or lost the only early rejection");
        require(!watchdog.normal_lq_head_external_wait_expected() &&
            !watchdog.normal_head_member_external_wait_expected() && !watchdog.normal_head_mab_external_wait_expected() &&
            !watchdog.normal_head_serial_mab_external_wait_expected(),"sibling old proofs must reject baseline");
        if(record_rejection)
            require(watchdog.normal_head_serial_mab_external_wait_expected(0,1),"sibling complete baseline must qualify");
        else require(!mon.vector_mab_blocked_current[4+head_idx].valid &&
            !memblock_sync_pkg::vector_mab_blocked_request[4+head_idx].valid &&
            !watchdog.normal_head_serial_mab_external_wait_expected(0,1),"never-rejected receipt invented witness");
        begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end
    endtask
    // 抽象职责：从已证明健康的夹具单项破坏后，要求真正的宏结算入口仍命中原6000边界。
    task same_macro_sibling_boundary(input string message);
        require(!watchdog.normal_head_serial_mab_external_wait_expected(0,1),message);
        void'(watchdog.observe_oldest_macro_progress());macro_boundary(message);
    endtask
    int unsigned sibling_case_count; // 软件逐项场景数，仅marker统计，不进入生产运行。
    function void sibling_case(input string name);
        sibling_case_count++;
        `uvm_info("VEC_SIBLING_MAB_CASE_PASS",name,UVM_LOW)
    endfunction
    task test_same_macro_sibling_mab_wait();
        memblock_sync_pkg::dispatch_raw_vec_flow_t raw,key_raw,receipt;
        memblock_sync_pkg::vector_mab_blocked_request_t fact;
        memblock_sync_pkg::vector_mab_binding_t old_binding;
        memblock_vector_external_dependency_t dep;
        main_control_transaction tr;
        status_transaction st;
        process diagnostic_process;
        string request_key,random_before,key;
        int unsigned keys_before,flows_before,wb_before,released_before;
        longint unsigned blocked_before,part_before;
        sibling_case_count=0;
        same_macro_sibling_mab_fixture();
        keys_before=rt.external_dependencies.num();flows_before=rt.completed_load_flow_count;
        wb_before=rt.written_back_count;released_before=rt.released_count;
        blocked_before=memblock_sync_pkg::vector_mab_blocked_request[4].blocked_sample;
        watchdog.idle_count=5999;
        for(int unsigned i=0;i<7000;i++) begin
            mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(16+i);
            diagnostic_process=process::self();random_before=diagnostic_process.get_randstate();
            require(watchdog.normal_head_serial_mab_external_wait_expected(0,1),"sibling7000 replay gap lost proof");
            require(!watchdog.normal_head_serial_mab_external_wait_expected() &&
                !watchdog.lane_global_merge_external_wait(0,tick) && !watchdog.lane_global_merge_external_wait(1,tick),
                "sibling permission leaked to default or lane");
            begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end
            require(watchdog.idle_count==5999 && progress_errors.count==0 &&
                memblock_sync_pkg::vector_mab_blocked_request[4].blocked_sample==blocked_before,
                "sibling WAIT manufactured progress or lost original age");
            require(diagnostic_process.get_randstate()==random_before,"sibling diagnostic consumed RNG");
        end
        require(keys_before==rt.external_dependencies.num() && flows_before==rt.completed_load_flow_count &&
            wb_before==rt.written_back_count && released_before==rt.released_count,"sibling WAIT changed execution");
        sibling_case("indexed_7000_no_held_queue_nonempty_rng_default_lane_isolation");
        for(int unsigned kind=0;kind<3;kind++) for(int unsigned lane=0;lane<2;lane++) begin
            same_macro_sibling_mab_fixture(kind,0,lane!=0,lane,lane!=0,kind==0);
            if(kind!=0) begin
                key_raw='{default:'0};key_raw.uop_idx=1;key_raw.elem_idx=2;key_raw.elem_inside=0;
                receipt=rt.load_request_receipts[rt.load_request_key(key_raw)];
                require(receipt.reg_offset==(kind==1 ? 1 : 5),"independent +/-3 DATA1 reg_offset");
            end
            sibling_case($sformatf("geometry_kind%0d_lane%0d_wrap_highva_mask",kind,lane));
        end
        same_macro_sibling_mab_fixture(0,1,1,1);sibling_case("released_head1_prefix_holder3");
        // 每个负例重建并证明健康；只改一处，再用原结算入口捕获一次预期error。
        for(int unsigned mode=0;mode<83;mode++) begin
            same_macro_sibling_mab_fixture();tr=data.get_main_transaction(0);st=data.get_status(0);
            key_raw='{default:'0};key_raw.elem_idx=0;key_raw.elem_inside=0;
            request_key=rt.load_request_key(key_raw);receipt=rt.load_request_receipts[request_key];
            fact=memblock_sync_pkg::vector_mab_blocked_request[4];
            case(mode)
                0:rt.load_request_receipts.delete(request_key);
                1:begin receipt.generation++;rt.load_request_receipts[request_key]=receipt;end
                2:begin receipt.allocation_sample++;rt.load_request_receipts[request_key]=receipt;end
                3:begin receipt.rob_value++;rt.load_request_receipts[request_key]=receipt;end
                4:begin receipt.uop_idx++;rt.load_request_receipts[request_key]=receipt;end
                5:begin receipt.elem_idx++;rt.load_request_receipts[request_key]=receipt;end
                6:begin receipt.elem_inside++;rt.load_request_receipts[request_key]=receipt;end
                7:begin receipt.vaddr^=64'h100000000000;rt.load_request_receipts[request_key]=receipt;end
                8:begin receipt.mask^=1;rt.load_request_receipts[request_key]=receipt;end
                9:begin receipt.reg_offset++;rt.load_request_receipts[request_key]=receipt;end
                10:begin receipt.aligned_type++;rt.load_request_receipts[request_key]=receipt;end
                11:begin receipt.sample_seq=10;rt.load_request_receipts[request_key]=receipt;end
                12:begin receipt.sample_seq=16;rt.load_request_receipts[request_key]=receipt;end
                13:begin receipt.observation_version++;rt.load_request_receipts[request_key]=receipt;end
                14:begin receipt.sample_flush_epoch++;rt.load_request_receipts[request_key]=receipt;end
                15:begin receipt.request_receipt=0;rt.load_request_receipts[request_key]=receipt;end
                16:begin receipt.invalid_observation=1;rt.load_request_receipts[request_key]=receipt;end
                17:begin receipt.from_mab=1;rt.load_request_receipts[request_key]=receipt;end
                18:begin receipt.slot++;rt.load_request_receipts[request_key]=receipt;end
                19:begin receipt.pdest++;rt.load_request_receipts[request_key]=receipt;end
                20:begin mon.vector_mab_blocked_current[4]='0;mon.publish_vector_mab(15);end
                21:memblock_sync_pkg::vector_mab_blocked_request[4].valid=0;
                22:memblock_sync_pkg::vector_mab_blocked_request[4].sample_seq--;
                23:memblock_sync_pkg::vector_mab_blocked_request[4].holder.incarnation++;
                24:memblock_sync_pkg::vector_mab_blocked_request[4].waiter.merge_generation++;
                25:memblock_sync_pkg::vector_mab_blocked_request[4].waiter.allocation_sample++;
                26:memblock_sync_pkg::vector_mab_blocked_request[4].waiter.rob_value++;
                27:memblock_sync_pkg::vector_mab_blocked_request[4].waiter.uop_idx++;
                28:memblock_sync_pkg::vector_mab_blocked_request[4].waiter.elem_idx++;
                29:memblock_sync_pkg::vector_mab_blocked_request[4].waiter.elem_inside++;
                30:memblock_sync_pkg::vector_mab_blocked_request[4].waiter.fullva++;
                31:memblock_sync_pkg::vector_mab_blocked_request[4].waiter.vaddr++;
                32:memblock_sync_pkg::vector_mab_blocked_request[4].waiter.pdest++;
                33:memblock_sync_pkg::vector_mab_blocked_request[4].waiter.slot++;
                34:memblock_sync_pkg::vector_mab_blocked_request[4].waiter.incarnation++;
                35:memblock_sync_pkg::vector_mab_blocked_request[4].waiter.raw_version++;
                36:memblock_sync_pkg::vector_mab_blocked_request[4].waiter.reset_epoch++;
                37:memblock_sync_pkg::vector_mab_blocked_request[4].blocked_sample=10;
                38:memblock_sync_pkg::vector_mab_blocked_request[4].blocked_sample=16;
                39:memblock_sync_pkg::vector_mab_blocked_request[4].waiter.valid=0;
                40:memblock_sync_pkg::vector_mab.owner.rob_value++;
                41:memblock_sync_pkg::vector_mab.owner.pdest++;
                42:memblock_sync_pkg::vector_mab.owner.slot++;
                43:memblock_sync_pkg::vector_mab.owner.incarnation++;
                44:memblock_sync_pkg::vector_mab.owner.uop_idx=0;
                45:memblock_sync_pkg::vector_mab.owner.raw_version++;
                46:memblock_sync_pkg::vector_mab.owner.reset_epoch++;
                47:memblock_sync_pkg::vector_mab.part_generation++;
                48:memblock_sync_pkg::vector_mab.mshr_generation++;
                49:memblock_sync_pkg::vector_mab_binding.poisoned=1;
                50:records[3].phase=MEMBLOCK_EXTERNAL_DRIVEN;
                51:records[3].phase=MEMBLOCK_EXTERNAL_UNKNOWN;
                52:records[3].valid=0;
                53:records[3].token++;
                54:records[3].source_generation++;
                55:records[3].reset_epoch++;
                56:records[3].owner_generation++;
                57:memblock_sync_pkg::vector_external_a[3].valid=0;
                58:memblock_sync_pkg::vector_merge_validity[4].generation++;
                59:memblock_sync_pkg::vector_merge_validity[6].generation++;
                60:memblock_sync_pkg::vector_diag_merge_revoked[4]=1;
                61:memblock_sync_pkg::vector_diag_mshr_revoked[3]=1;
                62:rt.load_flow_allocation[0].uid=1;
                63:rt.load_flow_allocation[0].dynamic_epoch++;
                64:rt.uop[2].written_back=1;
                65:rt.uop[2].canceled=1;
                66:rt.uop[2].replay_pending=1;
                67:rt.load_flow_budget[0]++;
                68:rt.load_flow_completed[0]++;
                69:rt.external_diagnostic_invalid[2]=1;
                70:rt.fault_count=1;
                71:rt.replay_pending_count=1;
                72:data.flush_in_progress=1;
                73:data.active_redirect.valid=1;
                74:st.redirect_pending=1;
                75:st.active=0;
                76:st.rob_commit=1;
                77:memblock_sync_pkg::vector_external_capture_valid=0;
                78:memblock_sync_pkg::vector_external_capture_sample=13;
                79:provider.invalidate(this);
                80:rt.uop[0].released_mask=1;
                81:rt.uop[2].last_fire_sample_seq=16;
                82:rt.initial_route_done=0;
            endcase
            if(mode!=79) response_snapshot();
            same_macro_sibling_boundary($sformatf("sibling negative%0d bypassed6000",mode));
            sibling_case($sformatf("single_mutation_%0d_original6000",mode));
        end
        // 真实observer生命周期负例，而非仅手改public valid；下一空拍也不能复活。
        for(int unsigned mode=0;mode<13;mode++) begin
            same_macro_sibling_mab_fixture();
            case(mode)
                0:mab_sample.owner.valid=0;
                1:mab_sample.owner.valid=1'bx;
                2:mab_sample.exception=1;
                3:mab_sample.uncache=1;
                4:mab_sample.cur_ptr=1'bx;
                5:mon.slot_owner[4].generation++;
                6:mon.slot_valid[4]=0;
                7:mon.slot_owner[6].generation++;
                8:mon.request_group_revoked[4]=1;
                9:begin mab_admissions[0]=mab_sample.owner;mab_admissions[0].ready=1;end
                10:begin mab_admissions[1]=mab_sample.owner;mab_admissions[1].ready=1'bx;end
                11:begin mab_admissions[1]=mab_sample.owner;mab_admissions[1].valid=1'bx;end
                12:begin mon.begin_flow_observation(0);end
            endcase
            mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(16);
            require(!mon.vector_mab_blocked_current[4].valid &&
                !memblock_sync_pkg::vector_mab_blocked_request[4].valid,"observer retained invalid sibling witness");
            same_macro_sibling_boundary($sformatf("sibling lifecycle%0d bypassed6000",mode));
            sibling_case($sformatf("observer_lifecycle_%0d",mode));
        end
        // 独立验证receipt与QUEUED均完整，但从未出现任何head拒绝时不得发放许可。
        same_macro_sibling_mab_fixture(0,0,0,0,0,0,0);
        require(rt.load_request_receipts.num()==8 && memblock_sync_pkg::vector_mab.has_miss &&
            records[3].phase==MEMBLOCK_EXTERNAL_QUEUED,"never-rejected baseline lost real input/response chain");
        same_macro_sibling_boundary("never rejected receipt-only bypassed6000");
        sibling_case("never_rejected_receipts_queued_no_witness_original6000");
        for(int unsigned kind=1;kind<=2;kind++) begin
            same_macro_sibling_mab_fixture(kind,0,0,0,0,0,1,1);
            require(!rt.uop[1].written_back && rt.load_flow_completed[1]<rt.load_flow_budget[1],
                "signed-stride negative must target an unfinished DATA1");
            key_raw='{default:'0};key_raw.uop_idx=1;key_raw.elem_idx=2;key_raw.elem_inside=0;
            request_key=rt.load_request_key(key_raw);receipt=rt.load_request_receipts[request_key];
            require(receipt.reg_offset==(kind==1 ? 1 : 5),"signed-stride independent offset baseline");
            receipt.reg_offset++;rt.load_request_receipts[request_key]=receipt;
            same_macro_sibling_boundary("signed-stride DATA1 wrong offset bypassed6000");
            sibling_case($sformatf("signed_stride_%0d_data1_wrong_offset",kind));
        end
        same_macro_sibling_mab_fixture(0,0,0,0,1);
        key_raw='{default:'0};request_key=rt.load_request_key(key_raw);receipt=rt.load_request_receipts[request_key];
        raw=receipt;receipt.vaddr^=64'h0400_0000_0000_0000;
        require(receipt.vaddr[49:0]==raw.vaddr[49:0] && receipt.vaddr!=raw.vaddr,
            "high-bit negative must preserve all low50 address bits");
        rt.load_request_receipts[request_key]=receipt;
        same_macro_sibling_boundary("full64 receipt truncated to50 bypassed6000");
        sibling_case("receipt_only_bit58_wrong_low50_identical");
        // 真正的冻结后撤销：observe仍保留健康事实，随后走正式取消或新ALLOC，最后才发布。
        for(int unsigned mode=0;mode<4;mode++) begin
            memblock_sync_pkg::dispatch_raw_vec_flow_t pending[$],saved;
            memblock_sync_pkg::dispatch_raw_vec_merge_t merges[$];
            vector_merge_observer_pkg::vector_merge_observer_monitor::load_allocation_sample_t alloc_sample;
            int unsigned target_slot;
            same_macro_sibling_mab_fixture();target_slot=(mode%2==0) ? 4 : 6;
            mon.observe_vector_mab(mab_sample,mab_admissions);
            require(mon.vector_mab_blocked_current[4].valid,"pre-revoke observe must retain healthy witness");
            saved=mon.slot_owner[target_slot];alloc_sample='0;alloc_sample.valid=1;alloc_sample.ready=1;
            alloc_sample.response_valid=1;alloc_sample.slot=4'(target_slot);alloc_sample.rob_flag=saved.rob_flag;
            alloc_sample.rob_value=saved.rob_value;alloc_sample.pdest=saved.pdest;alloc_sample.uop_idx=saved.uop_idx;
            alloc_sample.budget=2;mon.slot_generation[target_slot]=saved.generation;
            if(mode<2) mon.revoke_load_request_observation(4'(target_slot),pending);
            else mon.decode_load_allocation(alloc_sample,pending);
            require(mon.vector_mab_blocked_current[4].valid,"must exercise publisher, not early observe clear");
            require(mon.publish_flow_observation(mon.observed_version,1,16,pending,merges),"post-freeze raw publish");
            publish_mab_group(16);
            require(!mon.vector_mab_blocked_current[4].valid &&
                !memblock_sync_pkg::vector_mab_blocked_request[4].valid,"publisher retained revoked/reused witness");
            same_macro_sibling_boundary("post-freeze revoke/reuse bypassed6000");
            // 下一sample恢复有效ALLOC输入；没有新拒绝，因此旧因果事实绝不能复活。
            require(mon.begin_flow_observation(1),"post-revoke next sample begin");pending.delete();merges.delete();
            mon.decode_load_allocation(alloc_sample,pending);
            require(mon.publish_flow_observation(mon.observed_version,1,17,pending,merges),"restored ALLOC publish");
            mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(17);
            require(!mon.vector_mab_blocked_current[4].valid &&
                !memblock_sync_pkg::vector_mab_blocked_request[4].valid,"old witness resurrected next empty sample");
            same_macro_sibling_boundary("next empty sample old witness bypassed6000");
            sibling_case($sformatf("post_freeze_waiter_holder_cancel_realloc_%0d_no_resurrection",mode));
        end
        same_macro_sibling_mab_fixture();
        raw=rt.load_flow_allocation[0].allocation;raw.allocation=0;raw.sample_seq=16;
        raw.vaddr=64'h8000100e;raw.elem_idx=0;raw.elem_inside=0;raw.mask=16'hc000;
        raw.reg_offset=11;raw.aligned_type=3;send_raw(raw);publish_mab_group(16);
        begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end require(watchdog.idle_count==0,"sibling real FLOW did not clear age");
        watchdog.idle_count=12;send_raw(raw);publish_mab_group(17);begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end
        require(watchdog.idle_count==13,"sibling completed witness or duplicate FLOW hid age");
        sibling_case("real_flow_once_completed_witness_duplicate_no_progress");
        same_macro_sibling_mab_fixture();
        old_binding=memblock_sync_pkg::vector_mab_binding;part_before=memblock_sync_pkg::vector_mab.part_generation;
        // 同占用高part需重新取得当前响应身份；旧part QUEUED不得沿用。
        mab_sample.cur_ptr=1;mab_sample.state=2;mab_sample.request_valid=1;mab_sample.request_ready=1;
        mab_sample.request_vaddr=50'h80001050;mab_sample.request_mask=16'h003f;
        mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(16);
        require(memblock_sync_pkg::vector_mab_blocked_request[4].valid &&
            !memblock_sync_pkg::vector_mab_binding.valid && memblock_sync_pkg::vector_mab.part_generation!=part_before,
            "sibling part switch lost causal identity or retained binding");
        same_macro_sibling_boundary("sibling high part pre-MISS bypassed6000");
        mab_sample.state=3;mab_sample.request_valid=0;mab_sample.request_ready=0;mab_sample.response_valid=1;
        mab_sample.response_vaddr=mab_sample.request_vaddr;mab_sample.response_fullva={14'b0,mab_sample.request_vaddr};
        mab_sample.paddr=48'h80001050;
        mon.mshr_owner[3].generation++;mon.mshr_owner[3].allocation_sample=16;mon.mshr_owner[3].line_addr=48'h80001040;
        mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(17);
        same_macro_sibling_boundary("sibling high part old A bypassed6000");
        // 新MSHR发布已经撤掉旧A，必须提供完整新A；不能只改旧结构的部分字段。
        memblock_sync_pkg::vector_external_a[3]='{valid:1,source:3,line_addr:48'h80001040,
            mshr_generation:mon.mshr_owner[3].generation,mshr_allocation_sample:16,accept_sample:18,
            raw_version:memblock_sync_pkg::vector_flow_observation_version};
        records[3].line_addr=48'h80001040;records[3].accept_sample=18;records[3].token++;
        publish_mab_group(18);require(watchdog.normal_head_serial_mab_external_wait_expected(0,1),
            "sibling high part new precise response rejected");
        require(memblock_sync_pkg::vector_mab_binding.token!=old_binding.token,"sibling high part reused old token");
        sibling_case("part_handoff_pre_a_reject_new_token_accept");
        for(int unsigned early=0;early<2;early++) begin
            same_macro_sibling_mab_fixture(0,0,0,0,0,0,1,0,early);
            require(watchdog.normal_head_serial_mab_external_wait_expected(0,1) &&
                memblock_sync_pkg::vector_mab_blocked_request[4].blocked_sample==13,
                "single early rejection must qualify only after exact QUEUED chain");
            watchdog.idle_count=5999;begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end
            require(watchdog.idle_count==5999,"single early rejection did not preserve original age");
            sibling_case($sformatf("only_early_state%0d_rejection_no_retry_then_precise_queued",early));
        end
        `uvm_info("VEC_SIBLING_MAB_SOFT_PASS",$sformatf("%0d scenarios: actual blocked evidence, original6000,7000 samples, signed stride,RNG,default isolation PASS; software only",sibling_case_count),UVM_LOW)
    endtask
    // 抽象职责：只供软件自测，通过正式ALLOC decoder构造无关槽的后续元素握手。
    function void receipt_other_accept(input int unsigned lane,input int unsigned inst_type,
        input int unsigned slot=8,input longint unsigned at_sample=21);
        vector_merge_observer_pkg::vector_merge_observer_monitor::load_allocation_sample_t alloc_sample;
        memblock_sync_pkg::dispatch_raw_vec_flow_t pending[$];
        memblock_sync_pkg::dispatch_raw_vec_merge_t pending_merge[$];
        alloc_sample='0;alloc_sample.valid=1;alloc_sample.ready=1;alloc_sample.response_valid=1;
        alloc_sample.rob_value=1;alloc_sample.pdest=25;alloc_sample.slot=4'(slot);alloc_sample.budget=1;
        mon.decode_load_allocation(alloc_sample,pending);
        require(mon.publish_flow_observation(mon.observed_version,1,at_sample,pending,pending_merge),
            "receipt unrelated formal allocation publication");
        foreach(mab_elements[i]) mab_elements[i]='0;
        mab_elements[lane].valid=1;mab_elements[lane].ready=1;mab_elements[lane].inst_type=3'(inst_type);
        mab_elements[lane].rob_value=1;mab_elements[lane].pdest=25;mab_elements[lane].slot=4'(slot);
        mab_elements[lane].vaddr=64'h90002000;mab_elements[lane].mask=16'h000f;
        mon.observe_vector_ordered_element(mab_elements);publish_mab_group(at_sample);
        foreach(mab_elements[i]) mab_elements[i]='0;
    endfunction
    // 抽象职责：保留正式执行账本，重放目标握手→无关握手→延后MAB admission的原始因果。
    // target_mode仅改变软件原始采样，不直接赋值新增私有/公共历史，不驱动真实DUT。
    task receipt_interleave_fixture(input int unsigned lane=0,input int unsigned other_type=2,
        input bit other_lane=0,input bit late_interleave=0,input int unsigned target_mode=0);
        vector_merge_observer_pkg::vector_merge_observer_monitor::vector_ordered_element_sample_t target;
        vector_merge_observer_pkg::vector_merge_observer_monitor::vector_mab_owner_sample_t admission;
        vector_merge_observer_pkg::vector_merge_observer_monitor::vector_mab_sample_t miss_sample;
        ordered_mab_fixture(11'h10,0,2,1,0,lane);
        target=mab_elements[lane];admission=mab_sample.owner;admission.ready=1;miss_sample=mab_sample;
        mon.invalidate_vector_mab();
        for(int unsigned i=0;i<2;i++) begin
            if(watchdog.occupied[i]) data.release_vector_send_reservation(watchdog.item_by_lane[i]);
            watchdog.occupied[i]=0;data.fixture_clear_vector_driver_pending_lane(i);captured[i]='0;
            mab_elements[i]='0;mab_admissions[i]='0;
        end
        mab_admissions[2]='0;mon.captured_ordered_wait=0;
        mab_elements[lane]=target;
        case(target_mode)
            1:mab_elements[lane].valid=0;
            2:mab_elements[lane].ready=0;
            3:mab_elements[lane].mask='x;
            4:mab_elements[lane].valid=1'bx;
            5:mab_elements[1-lane]=target;
        endcase
        mon.observe_vector_ordered_element(mab_elements);publish_mab_group(20);
        foreach(mab_elements[i]) mab_elements[i]='0;
        if(!late_interleave) receipt_other_accept(other_lane ? 1-lane : lane,other_type,8,21);
        mab_sample='0;mab_admissions[0]=admission;
        mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(22);
        mab_admissions[0]='0;mab_sample=miss_sample;mab_sample.state=2;
        mab_sample.response_valid=0;mab_sample.request_valid=1;mab_sample.request_ready=1;
        mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(23);
        if(late_interleave) receipt_other_accept(other_lane ? 1-lane : lane,other_type,8,23);
        mab_sample=miss_sample;mab_sample.request_valid=0;mab_sample.request_ready=0;
        mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(24);
        void'(watchdog.observe_oldest_macro_progress());
        require(rt.load_flow_completed[0]==1 && rt.load_flow_budget[0]==2 &&
            rt.written_back_count==0 && rt.released_count==0,"receipt fixture changed actual execution budget");
    endtask
    // 抽象职责：为每个独立软件合同输出稳定索引，真实DUT结果不使用该计数。
    int unsigned receipt_case_count;
    function void receipt_case(input string name);
        receipt_case_count++;
        `uvm_info("VEC_ORDERED_RECEIPT_CASE",$sformatf("case=%s",name),UVM_LOW)
    endfunction
    // 抽象职责：验证交错接受不丢事实、错误身份不可续龄以及撤销后不复活；仅软件人工端口采样。
    task test_ordered_receipt_retention();
        memblock_sync_pkg::vector_ordered_element_t saved;
        memblock_sync_pkg::vector_merge_validity_t merge;
        memblock_sync_pkg::dispatch_raw_vec_flow_t pending[$];
        status_transaction status;
        process current_process;
        string random_state;
        int unsigned before_count;
        longint unsigned fixed_sample;
        for(int unsigned lane=0;lane<2;lane++) begin
            for(int unsigned kind=2;kind<=3;kind++) begin
                for(int unsigned other=0;other<2;other++) begin
                    for(int unsigned late=0;late<2;late++) begin
                        receipt_interleave_fixture(lane,kind,bit'(other),bit'(late));
                        saved=memblock_sync_pkg::vector_ordered_element_by_slot[lane][4];
                        require(saved.valid && saved.sample_seq==20 && saved.slot==4 &&
                            saved.elem_idx==1 && saved.pdest==allocation.pdest,"interleaved receipt identity lost");
                        require(watchdog.ordered_mab_oldest_external_wait_expected(),"interleaved macro receipt rejected");
                        require(!watchdog.ordered_mab_part_queued(rt,0,lane,tick,0),
                            "new macro receipt bypassed original lane blocker");
                        watchdog.idle_count=5999;current_process=process::self();random_state=current_process.get_randstate();
                        before_count=progress_errors.count;
                        repeat(7000) begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end
                        require(watchdog.idle_count==5999 && progress_errors.count==before_count &&
                            rt.completed_load_flow_count==1 && rt.written_back_count==0 && rt.released_count==0 &&
                            current_process.get_randstate()==random_state,"receipt WAIT changed age/progress/RNG");
                        receipt_case($sformatf("lane%0d_type%0d_otherlane%0d_late%0d_wait7000",lane,kind,other,late));
                    end
                end
            end
        end
        for(int unsigned lane=0;lane<2;lane++) begin
            for(int unsigned mode=1;mode<=5;mode++) begin
                receipt_interleave_fixture(lane,2,0,0,mode);
                require(!memblock_sync_pkg::vector_ordered_element_by_slot[lane][4].valid &&
                    !watchdog.ordered_mab_oldest_external_wait_expected(),"unaccepted/unknown/collision receipt created proof");
                macro_boundary("unaccepted receipt bypassed6000");
                receipt_case($sformatf("lane%0d_missing_fire_mode%0d",lane,mode));
            end
        end
        for(int unsigned mode=0;mode<34;mode++) begin
            receipt_interleave_fixture(mode%2);
            require(watchdog.ordered_mab_oldest_external_wait_expected(),"receipt reject baseline must qualify");
            status=data.get_status(0);
            case(mode)
                0:memblock_sync_pkg::vector_ordered_element_by_slot[0][4].valid=0;
                1:memblock_sync_pkg::vector_ordered_element_by_slot[1][4].slot=5;
                2:memblock_sync_pkg::vector_ordered_element_by_slot[0][4].merge_generation++;
                3:memblock_sync_pkg::vector_ordered_element_by_slot[1][4].allocation_sample++;
                4:memblock_sync_pkg::vector_ordered_element_by_slot[0][4].rob_flag^=1;
                5:memblock_sync_pkg::vector_ordered_element_by_slot[1][4].rob_value++;
                6:memblock_sync_pkg::vector_ordered_element_by_slot[0][4].uop_idx++;
                7:memblock_sync_pkg::vector_ordered_element_by_slot[1][4].pdest++;
                8:memblock_sync_pkg::vector_ordered_element_by_slot[0][4].hw_uop_idx++;
                9:memblock_sync_pkg::vector_ordered_element_by_slot[1][4].elem_idx++;
                10:memblock_sync_pkg::vector_ordered_element_by_slot[0][4].elem_inside++;
                11:memblock_sync_pkg::vector_ordered_element_by_slot[1][4].vaddr^=64'h4;
                12:memblock_sync_pkg::vector_ordered_element_by_slot[0][4].sample_seq=26;
                13:memblock_sync_pkg::vector_ordered_element_by_slot[1][4].raw_version++;
                14:rt.dynamic_epoch++;
                15:rt.uop[0].last_fire_lane=0;
                16:rt.fault_count=1;
                17:rt.replay_pending_count=1;
                18:status.flushed=1;
                19:memblock_sync_pkg::vector_merge_validity[4].valid=0;
                20:memblock_sync_pkg::vector_diag_merge_revoked[4]=1;
                21:memblock_sync_pkg::vector_mab.owner.incarnation++;
                22:memblock_sync_pkg::vector_mab.part_generation++;
                23:records[3].token++;
                24:records[3].phase=MEMBLOCK_EXTERNAL_DRIVEN;
                25:records[3].phase=MEMBLOCK_EXTERNAL_UNKNOWN;
                26:records[3].valid=0;
                27:provider.invalidate(this);
                28:memblock_sync_pkg::vector_external_a[3].valid=0;
                29:memblock_sync_pkg::vector_external_a[3].accept_sample++;
                30:memblock_sync_pkg::vector_mshr_validity[3].generation++;
                31:data.flush_in_progress=1;
                32:data.active_redirect.valid=1;
                33:rt.uop[0].canceled=1;
            endcase
            if(mode!=27) response_snapshot();
            require(!watchdog.ordered_mab_oldest_external_wait_expected(),$sformatf("receipt reject mode%0d",mode));
            if(mode==16) begin
                // 异常结果计数增加是原有真实进展；先结算这一增量，再测后续静止的6000边界。
                watchdog.idle_count=5999;before_count=progress_errors.count;
                begin watchdog.dispatch_sample_complete(); watchdog.dispatch_finish_sample_diagnostic(); end
                require(watchdog.idle_count==0 && progress_errors.count==before_count,
                    "fault result increase must preserve original progress accounting");
            end
            macro_boundary($sformatf("wrong receipt/context/provider mode%0d bypassed6000",mode));
            receipt_case($sformatf("identity_provider_reject_%0d",mode));
        end
        for(int unsigned mode=0;mode<8;mode++) begin
            receipt_interleave_fixture(mode%2);saved=memblock_sync_pkg::vector_ordered_element_by_slot[mode%2][4];
            merge=memblock_sync_pkg::vector_merge_validity[4];
            mon.observe_vector_ordered_element(mab_elements);
            case(mode)
                0:memblock_sync_pkg::vector_merge_validity[4].valid=0;
                1:memblock_sync_pkg::vector_merge_validity[4].generation++;
                2:memblock_sync_pkg::vector_merge_validity[4].allocation_sample++;
                3:memblock_sync_pkg::vector_merge_validity[4].rob_value++;
                4:memblock_sync_pkg::vector_diag_merge_revoked[4]=1;
                5:mon.observe_external_merge_slot(4,1,0,0,allocation.pdest,0,1);
                6:mon.revoke_lane_blockers_for_allocation(4);
                7:mon.revoke_load_request_observation(4,pending);
            endcase
            mon.publish_vector_ordered_receipt_history(tick);
            require(!memblock_sync_pkg::vector_ordered_element_by_slot[mode%2][4].valid &&
                !mon.vector_element_by_slot_current[mode%2][4].valid,"post-observe revoke retained private/public receipt");
            memblock_sync_pkg::vector_merge_validity[4]=merge;memblock_sync_pkg::vector_diag_merge_revoked[4]=0;
            publish_mab_group(25);
            require(!memblock_sync_pkg::vector_ordered_element_by_slot[mode%2][4].valid &&
                !watchdog.ordered_mab_oldest_external_wait_expected(),"revoked receipt resurrected on empty publication");
            macro_boundary("post-freeze receipt revoke bypassed6000");
            receipt_case($sformatf("post_observe_revoke_no_resurrection_%0d",mode));
        end
        for(int unsigned mode=0;mode<5;mode++) begin
            receipt_interleave_fixture(mode%2);fixed_sample=memblock_sync_pkg::vector_ordered_element_by_slot[mode%2][4].sample_seq;
            case(mode)
                0:begin
                    mab_elements[mode%2].valid=1;mab_elements[mode%2].ready=1;mab_elements[mode%2].slot=4;
                    mab_elements[mode%2].inst_type=3;mab_elements[mode%2].pdest=allocation.pdest;
                    mab_elements[mode%2].hw_uop_idx=7;mab_elements[mode%2].vaddr=64'h80001040;
                    mab_elements[mode%2].mask=16'h000f;
                    mab_elements[mode%2].elem_idx=2;mon.observe_vector_ordered_element(mab_elements);
                    publish_mab_group(25);
                end
                1:begin memblock_sync_pkg::clear_raw_monitor_queues();void'(mon.begin_flow_observation(1));end
                2:void'(mon.begin_flow_observation(0));
                3:mon.invalidate_slots();
                4:receipt_other_accept(mode%2,2,4,25);
            endcase
            require(!watchdog.ordered_mab_oldest_external_wait_expected(),"new element/reset/reuse retained old permit");
            if(mode==0) require(memblock_sync_pkg::vector_ordered_element_by_slot[0][4].valid &&
                memblock_sync_pkg::vector_ordered_element_by_slot[0][4].elem_idx==2 &&
                memblock_sync_pkg::vector_ordered_element_by_slot[0][4].sample_seq>fixed_sample,
                "same-slot new element was not replaced through actual handshake");
            receipt_case($sformatf("replacement_reset_stop_%0d",mode));
        end
        receipt_interleave_fixture();
        foreach(mab_elements[i]) mab_elements[i]='x;
        mab_elements[0].valid=0;mab_elements[1].valid=0;
        mon.observe_vector_ordered_element(mab_elements);publish_mab_group(25);
        require(watchdog.ordered_mab_oldest_external_wait_expected() &&
            memblock_sync_pkg::vector_ordered_element_by_slot[0][4].sample_seq==20,
            "inactive unknown payload fabricated/revoked handshake or refreshed first sample");
        receipt_case("inactive_unknown_payload_preserves_first_accept");
        receipt_interleave_fixture();
        require(watchdog.ordered_mab_oldest_external_wait_expected(),"interleaved low part not bound");
        mab_sample.state=2;mab_sample.cur_ptr=1;mab_sample.response_valid=0;
        mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(25);
        require(!watchdog.ordered_mab_oldest_external_wait_expected() &&
            !memblock_sync_pkg::vector_mab_binding.valid,"interleaved new part borrowed old binding");
        mon.observe_external_mshr(4,0,1,0,0,48'h80001040,48'h0);
        publish_mab_group(26);
        // 真实capture每拍清该一次性标记；人工推进下一采样也不能把同次分配重复登记到27/28。
        mon.new_mshr_mask='0;
        mab_sample.request_valid=1;mab_sample.request_ready=1;
        mab_sample.request_vaddr=50'h80001040;mab_sample.request_mask=16'h000f;
        mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(27);
        memblock_sync_pkg::vector_external_a[4]='{valid:1,source:4,line_addr:48'h80001040,
            accept_sample:27,mshr_generation:mon.mshr_owner[4].generation,
            mshr_allocation_sample:mon.mshr_owner[4].allocation_sample,
            raw_version:memblock_sync_pkg::vector_flow_observation_version};
        records[4]=records[3];records[4].source=4;records[4].line_addr=48'h80001040;
        records[4].accept_sample=27;records[4].token=2226;records[4].source_generation=4;
        mab_sample.state=3;mab_sample.request_valid=0;mab_sample.request_ready=0;
        mab_sample.response_valid=1;mab_sample.response_vaddr=50'h80001040;
        mab_sample.response_fullva=64'h80001040;mab_sample.mshr=4;mab_sample.paddr=48'h80001040;
        mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(28);
        require(watchdog.ordered_mab_oldest_external_wait_expected() &&
            memblock_sync_pkg::vector_mab_binding.source==4 &&
            memblock_sync_pkg::vector_ordered_element_by_slot[0][4].sample_seq==20,
            "interleaved high part failed own exact binding/retained original handshake");
        receipt_case("interleaved_receipt_low_high_part_exact_binding");
        `uvm_info("VEC_ORDERED_RECEIPT_SOFT_PASS",$sformatf("cases=%0d real-observer interleaving, fixed history lifecycle, old timeout and RNG contracts PASS; software only",receipt_case_count),UVM_LOW)
    endtask
    // 抽象职责：仅软件人工输入正式ALLOC/请求/MISS，建立一DATA两flow共享MSHR的普通load。
    // 不驱动DUT；新watchdog在sample15建立基线，sample16才可能领取内部真实接受凭据。
    function void internal_a_fixture(input bit two_data=0,input bit zero_budget_first=0,
        input bit distinct_second_source=0);
        main_control_transaction tr,young;
        memblock_vec_issue_item_t item;
        memblock_sync_pkg::dispatch_raw_vec_flow_t raw;
        reset_fixture();tr=install(0,MEMBLOCK_VEC_FORM_NORMAL,0,two_data ? 1 : 0,two_data ? 8 : 4);
        route_members(0);rt=data.vec_runtime_table[0];
        require(rt.data_uop_num==(two_data ? 2 : 1),"internal A natural DATA layout");
        for(int unsigned idx=0;idx<rt.data_uop_num;idx++) begin
            item=data.vector_unordered_issue_q[0];
            require(data.reserve_vector_issue(item,0,ctrl.lq_deq_ptr,1),"internal A DATA reservation");
            accept_item(item,0,10);
        end
        young=install(1);route_members(1);data.main_table_ready=0;
        adapter=dispatch_monitor_event_adapter::type_id::create("internal_a_adapter");
        require(mon.begin_flow_observation(1),"internal A fixture capture");
        foreach(mon.slot_valid[i]) mon.slot_valid[i]=0;
        foreach(mon.mshr_owner[i]) mon.mshr_owner[i]='0;
        mon.new_mshr_mask='0;mon.captured_ordered_wait='0;captured[0]='0;captured[1]='0;
        memblock_sync_pkg::invalidate_vector_external_observation();
        memblock_sync_pkg::vector_diag_merge_revoked='0;memblock_sync_pkg::vector_diag_mshr_revoked='0;
        mon.mshr_owner[3]='{valid:1,line_addr:48'h80001000,generation:3,allocation_sample:11};
        if(distinct_second_source)
            mon.mshr_owner[5]='{valid:1,line_addr:48'h80001040,generation:9,allocation_sample:11};
        for(int unsigned idx=0;idx<rt.data_uop_num;idx++) begin
            raw='{default:'0};raw.allocation=1;raw.slot=4'(4+idx);raw.generation=1;
            raw.allocation_sample=11;raw.sample_seq=11;raw.flow_budget=(zero_budget_first && idx==0) ? 0 : 2;
            raw.rob_flag=0;raw.rob_value=0;raw.uop_idx=7'(idx);raw.pdest=tr.vec_table.uop[idx].pdest;
            raw.sample_flush_epoch=rt.activation_flush_epoch;
            raw.observation_version=memblock_sync_pkg::vector_flow_observation_version;
            send_raw(raw);
            if(idx==0) allocation=raw;
            if(raw.flow_budget==0) continue;
            for(int unsigned i=0;i<2;i++)
                given_request(raw,64'h80001000+idx*16+i*8,8'(idx*2+i),0,16'h000f);
            for(int unsigned i=0;i<2;i++) begin
                miss=raw;miss.allocation=0;miss.sample_seq=14;miss.vaddr=64'h80001000+idx*16+i*8;
                miss.elem_idx=8'(idx*2+i);miss.mask=16'h000f;
                miss.external_miss=1;miss.handled_by_mshr=1;miss.mshr_id=3;
                miss.mshr_generation=3;miss.mshr_allocation_sample=11;
                miss.miss_paddr=48'h80001000+idx*16+i*8;
                if(distinct_second_source && i==1) begin
                    miss.mshr_id=5;miss.mshr_generation=9;miss.miss_paddr=48'h80001048;
                end
                send_raw(miss);
            end
        end
        watchdog=memblock_vector_dispatch_xaction::type_id::create("internal_a_watchdog");
        watchdog.scheduler=scheduler;watchdog.warn_cycles=6000;
        provider=new();data.vector_external_provider=provider;foreach(records[i]) records[i]='0;
        memblock_sync_pkg::dut_sample_seq=15;publish_group(15);response_snapshot(1);
        memblock_sync_pkg::record_normal_wait_freeze();progress_errors.count=0;
        require(watchdog.oldest_internal_a_candidate() &&
            rt.external_key_count[rt.data_uop_num-1]==2 && rt.load_flow_completed[rt.data_uop_num-1]==0,
            "internal A formal macro fixture");
        watchdog.dispatch_sample_complete();
        require(!watchdog.internal_diagnostic_pending,"baseline publication unexpectedly pending");
    endfunction
    // 软件人工事件：独立原请求仍由internal_a_fixture给定，仅将选中访问改为基线后的首次MISS。
    // 删除只是重新构造软件输入，不属于生产恢复策略；真实生命周期由下面重复反馈测试核验。
    function void macro_mshr_input(input int unsigned idx=0,input int unsigned element=0,
        input longint unsigned at_sample=17,input bit consume=1);
        memblock_sync_pkg::dispatch_raw_vec_flow_t raw;
        string key;
        raw=rt.load_flow_allocation[idx].allocation;raw.allocation=0;raw.sample_seq=at_sample;
        raw.vaddr=64'h80001000+idx*16+element*8;raw.elem_idx=8'(idx*2+element);raw.mask=16'h000f;
        raw.external_miss=1;raw.handled_by_mshr=1;raw.mshr_id=3;
        raw.mshr_generation=3;raw.mshr_allocation_sample=11;raw.miss_paddr=raw.vaddr[47:0];
        key=$sformatf("%0d:%0h:%0h:%0h:%0h:%0h",idx,raw.vaddr,raw.elem_idx,raw.elem_inside,raw.mask,raw.reg_offset);
        if(rt.external_dependencies.exists(key)) begin
            rt.external_dependencies.delete(key);rt.external_key_count[idx]--;
        end
        send_raw(raw,consume);miss=raw;
    endfunction
    function void macro_mshr_publish(input longint unsigned at_sample=17);
        memblock_sync_pkg::dut_sample_seq=at_sample;publish_group(at_sample);response_snapshot();
        memblock_sync_pkg::record_normal_wait_freeze();
    endfunction
    function void macro_mshr_fixture(input bit two_data=0);
        internal_a_fixture(two_data);macro_mshr_input();macro_mshr_publish();
        require(watchdog.internal_progress_established_sample==15 &&
            !memblock_sync_pkg::vector_internal_a[3].valid && !memblock_sync_pkg::vector_external_a[3].valid,
            "macro MSHR fixture has no internal/external A");
    endfunction
    task test_macro_first_mshr_progress();
        memblock_vector_external_dependency_t dep;
        memblock_sync_pkg::dispatch_raw_vec_flow_t raw,request;
        memblock_vec_uop_runtime_t saved_uops[];
        memblock_vec_load_allocation_binding_t saved_allocations[];
        process caller;
        string saved_rng,key,other,request_key;
        time before_time;
        realtime before_realtime;
        int unsigned count,before_errors;
        bit rng_unchanged;
        string rejects[37]='{"consumed","historical","future","completed","no_miss","unhandled",
            "request_at_alloc","request_at_miss","allocation_before_fire","mshr_after_miss",
            "allocation_generation","raw","flush","mshr_invalid","mshr_generation","mshr_line",
            "missing_receipt","receipt_va","receipt_sample","diagnostic_invalid","owner_fault",
            "owner_replay","owner_ordered","owner_fof","redirect","flush_active","stop_prepare",
            "stop","deleted_window","merge_generation","merge_revoked","mshr_revoked","logical_key",
            "member_unfired","provider_unhealthy","capture_invalid","status_epoch"};
        for(int unsigned late=0;late<2;late++) begin
            macro_mshr_fixture();key=rt.last_handled_miss_key[0];watchdog.idle_count=5999;
            before_time=$time;before_realtime=$realtime;caller=process::self();saved_rng=caller.get_randstate();
            if(!late) begin
                watchdog.dispatch_sample_complete();watchdog.dispatch_finish_sample_diagnostic();
                rng_unchanged=caller.get_randstate()==saved_rng;
            end else begin
                memblock_sync_pkg::vector_external_capture_valid=0;watchdog.dispatch_sample_complete();
                require(watchdog.internal_diagnostic_pending && watchdog.idle_count==5999,"macro aged before publication");
                fork
                    begin
                        caller=process::self();saved_rng=caller.get_randstate();watchdog.dispatch_finish_sample_diagnostic();
                        rng_unchanged=caller.get_randstate()==saved_rng;
                    end
                    begin uvm_wait_for_nba_region();#0;macro_mshr_publish();end
                join
            end
            require(watchdog.idle_count==0 && rt.external_dependencies[key].macro_mshr_progress_consumed &&
                rt.external_dependencies[key].local_mshr_progress_consumed==0 &&
                !rt.external_dependencies[key].internal_a_progress_consumed &&
                rt.completed_load_flow_count==0 && rt.written_back_count==0 && rt.released_count==0 &&
                $time==before_time && $realtime==before_realtime && rng_unchanged,"macro first MSHR settlement/time/RNG/execution");
            require(!watchdog.normal_lq_head_external_wait_expected() &&
                !data.vector_oldest_external_wait_expected(),"macro MSHR granted WAIT");
            macro_boundary("macro duplicate bypassed original6000");
            `uvm_info("VEC_MACRO_MSHR_CASE",$sformatf("settlement_%0d PASS; software-only",late),UVM_LOW)
        end
        // MSHR分配与MISS同拍、ALLOC与fire同拍均是合法因果边界。
        for(int unsigned boundary=0;boundary<2;boundary++) begin
            macro_mshr_fixture();key=rt.last_handled_miss_key[0];
            if(boundary==0) begin
                rt.external_dependencies[key].miss.mshr_allocation_sample=17;
                memblock_sync_pkg::vector_mshr_validity[3].allocation_sample=17;
            end else rt.uop[0].last_fire_sample_seq=11;
            watchdog.idle_count=5999;watchdog.dispatch_sample_complete();watchdog.dispatch_finish_sample_diagnostic();
            require(watchdog.idle_count==0 && rt.external_dependencies[key].macro_mshr_progress_consumed,"legal causal equality refused");
            `uvm_info("VEC_MACRO_MSHR_CASE",$sformatf("causal_equal_%0d PASS; software-only",boundary),UVM_LOW)
        end
        for(int unsigned mode=0;mode<37;mode++) begin
            macro_mshr_fixture();key=rt.last_handled_miss_key[0];dep=rt.external_dependencies[key];
            request_key=rt.load_request_key(dep.miss);
            case(mode)
                0:dep.macro_mshr_progress_consumed=1;
                1:begin dep.first_wait_sample=15;dep.miss.sample_seq=15;end
                2:begin dep.first_wait_sample=18;dep.miss.sample_seq=18;end
                3:dep.completed=1;
                4:dep.has_miss=0;
                5:dep.miss.handled_by_mshr=0;
                6:dep.miss.request_sample=11;
                7:dep.miss.request_sample=17;
                8:rt.uop[0].last_fire_sample_seq=12;
                9:begin dep.miss.mshr_allocation_sample=18;memblock_sync_pkg::vector_mshr_validity[3].allocation_sample=18;end
                10:dep.miss.generation++;
                11:dep.miss.observation_version++;
                12:dep.miss.sample_flush_epoch++;
                13:memblock_sync_pkg::vector_mshr_validity[3].valid=0;
                14:memblock_sync_pkg::vector_mshr_validity[3].generation++;
                15:memblock_sync_pkg::vector_mshr_validity[3].line_addr+=64;
                16:rt.load_request_receipts.delete(request_key);
                17:rt.load_request_receipts[request_key].vaddr++;
                18:rt.load_request_receipts[request_key].sample_seq++;
                19:rt.external_diagnostic_invalid[0]=1;
                20:rt.fault_count=1;
                21:rt.replay_pending_count=1;
                22:rt.is_ordered=1;
                23:rt.is_fof=1;
                24:data.active_redirect.valid=1;
                25:data.flush_in_progress=1;
                26:data.global_stop_prepare_requested=1;
                27:data.global_stop_requested=1;
                28:data.redirect_deleted_owner_window_active=1;
                29:memblock_sync_pkg::vector_merge_validity[4].generation++;
                30:memblock_sync_pkg::vector_diag_merge_revoked[4]=1;
                31:memblock_sync_pkg::vector_diag_mshr_revoked[3]=1;
                32:dep.miss.vaddr++;
                33:rt.uop[0].fire_count=0;
                34:provider.invalidate(this);
                35:memblock_sync_pkg::vector_external_capture_valid=0;
                36:data.get_status(0).dynamic_epoch++;
            endcase
            rt.external_dependencies[key]=dep;
            require(!watchdog.oldest_macro_first_mshr_progress() &&
                rt.external_dependencies[key].macro_mshr_progress_consumed==dep.macro_mshr_progress_consumed,
                $sformatf("invalid macro MSHR consumed %s",rejects[mode]));
            // 人工故障等状态属于已设置的负例前提，先吸收原结果基线，不能将其新进展误作超时绕过。
            void'(watchdog.observe_oldest_macro_progress());
            macro_boundary($sformatf("invalid macro MSHR bypassed6000 %s",rejects[mode]));
            `uvm_info("VEC_MACRO_MSHR_CASE",$sformatf("reject_%s PASS; software-only",rejects[mode]),UVM_LOW)
        end
        for(int unsigned bad_array=0;bad_array<2;bad_array++) begin
            macro_mshr_fixture();key=rt.last_handled_miss_key[0];
            saved_uops=rt.uop;saved_allocations=rt.load_flow_allocation;
            if(bad_array==0) rt.uop=new[0];else rt.load_flow_allocation=new[0];
            require(!watchdog.oldest_macro_first_mshr_progress() &&
                !rt.external_dependencies[key].macro_mshr_progress_consumed,"array preflight failed");
            rt.uop=saved_uops;rt.load_flow_allocation=saved_allocations;
            rt.external_dependencies[key].macro_mshr_progress_consumed=1;
            macro_boundary("array rejection changed original boundary");
            `uvm_info("VEC_MACRO_MSHR_CASE",$sformatf("array_preflight_%0d PASS; software-only",bad_array),UVM_LOW)
        end
        // 老键和坏成员不阻断后面的合法新访问；缺其它键不给WAIT但允许有限计功。
        for(int unsigned mixed=0;mixed<3;mixed++) begin
            macro_mshr_fixture(1);macro_mshr_input(1);macro_mshr_publish();
            other=rt.last_handled_miss_key[1];key=rt.last_handled_miss_key[0];
            if(mixed==0) rt.external_dependencies[key].miss.mshr_generation++;
            if(mixed==1) begin
                rt.external_dependencies.delete(key);rt.external_key_count[0]--;
            end
            if(mixed==2) begin
                key="";foreach(rt.external_dependencies[k])
                    if(k!=other && rt.external_dependencies[k].miss.uop_idx==1) key=k;
                require(key!="","missing same member fixture key");rt.external_dependencies.delete(key);rt.external_key_count[1]--;
            end
            require(watchdog.oldest_macro_first_mshr_progress() &&
                rt.external_dependencies[other].macro_mshr_progress_consumed,"mixed/partial keys hid new stage");
            require(!watchdog.oldest_macro_first_mshr_progress(),"mixed event rewarded twice");
            `uvm_info("VEC_MACRO_MSHR_CASE",$sformatf("mixed_%0d PASS; software-only",mixed),UVM_LOW)
        end
        macro_mshr_fixture();macro_mshr_input(0,1);macro_mshr_publish();
        require(watchdog.oldest_macro_first_mshr_progress(),"multi-stage missing");count=0;
        foreach(rt.external_dependencies[k]) if(rt.external_dependencies[k].macro_mshr_progress_consumed) count++;
        require(count==2 && !watchdog.oldest_macro_first_mshr_progress(),"same observation stages split into later rewards");
        `uvm_info("VEC_MACRO_MSHR_CASE","all_keys_atomic PASS; software-only",UVM_LOW)
        for(int unsigned lane=0;lane<2;lane++) begin
            global_mshr_fixture(lane);key=rt.last_handled_miss_key[0];
            require(watchdog.dispatch_lane_blocker_progress(lane,1,17) &&
                !rt.external_dependencies[key].macro_mshr_progress_consumed,"lane consumed macro quota");
            require(watchdog.oldest_macro_first_mshr_progress() &&
                rt.external_dependencies[key].local_mshr_progress_consumed[lane],"lane blocked macro progress");
            `uvm_info("VEC_MACRO_MSHR_CASE",$sformatf("lane_independent_%0d PASS; software-only",lane),UVM_LOW)
        end
        macro_mshr_fixture();key=rt.last_handled_miss_key[0];
        require(watchdog.oldest_macro_first_mshr_progress(),"pre internal A stage");
        internal_a_publish(18);watchdog.idle_count=5999;watchdog.dispatch_sample_complete();
        require(watchdog.idle_count==0 && rt.external_dependencies[key].internal_a_progress_consumed &&
            rt.external_dependencies[key].macro_mshr_progress_consumed,"macro suppressed internal A");
        `uvm_info("VEC_MACRO_MSHR_CASE","internal_a_independent PASS; software-only",UVM_LOW)
        // 同一次真实结算中，两种新进展都必须消费；不能因短路求值遗漏MSHR额度。
        macro_mshr_fixture();key=rt.last_handled_miss_key[0];internal_a_publish(18);
        watchdog.idle_count=5999;watchdog.dispatch_sample_complete();watchdog.dispatch_finish_sample_diagnostic();
        require(watchdog.idle_count==0 && rt.external_dependencies[key].internal_a_progress_consumed &&
            rt.external_dependencies[key].macro_mshr_progress_consumed,"simultaneous internal A/MSHR missed consumption");
        macro_mshr_publish(19);
        macro_boundary("simultaneous stages re-awarded age without new event");
        require(rt.external_dependencies[key].internal_a_progress_consumed &&
            rt.external_dependencies[key].macro_mshr_progress_consumed,"simultaneous stages lost quota");
        `uvm_info("VEC_MACRO_MSHR_CASE","simultaneous_internal_a_mshr PASS; software-only",UVM_LOW)
        macro_mshr_fixture();key=rt.last_handled_miss_key[0];
        require(watchdog.oldest_macro_first_mshr_progress(),"initial replacement stage");raw=miss;
        raw.sample_seq=18;raw.mshr_generation=4;raw.mshr_allocation_sample=18;
        mon.mshr_owner[3].generation=4;mon.mshr_owner[3].allocation_sample=18;
        send_raw(raw);macro_mshr_publish(18);
        require(rt.external_dependencies[key].first_wait_sample==17 &&
            rt.external_dependencies[key].macro_mshr_progress_consumed,"replacement reset macro quota");
        macro_boundary("replacement re-awarded macro stage");
        `uvm_info("VEC_MACRO_MSHR_CASE","replacement PASS; software-only",UVM_LOW)
        for(int unsigned rebuild=0;rebuild<3;rebuild++) begin
            macro_mshr_fixture();key=rt.last_handled_miss_key[0];
            if(rebuild==0) watchdog.internal_progress_baseline_valid=0;
            if(rebuild==1) watchdog.internal_progress_uid=1;
            if(rebuild==2) watchdog.internal_progress_epoch++;
            macro_boundary("first/rebuilt identity borrowed old MSHR");
            require(!rt.external_dependencies[key].macro_mshr_progress_consumed &&
                watchdog.internal_progress_established_sample==17,"baseline rebuild consumed history");
            macro_mshr_publish(18);macro_boundary("old event reappeared after rebuilt baseline");
            `uvm_info("VEC_MACRO_MSHR_CASE",$sformatf("rebuild_%0d PASS; software-only",rebuild),UVM_LOW)
        end
        `uvm_info("VEC_MACRO_MSHR_SOFT_PASS","finite macro first MSHR, independent quota, strict identity and original6000 PASS; software-only",UVM_NONE)
    endtask
    // 抽象职责：人工握手仍通过生产四态decoder/publisher；不直接填公开内部receipt。
    function void internal_a_publish(input longint unsigned at_sample,input bit handshake=1);
        vector_merge_observer_pkg::vector_merge_observer_monitor::internal_a_sample_t stimulus;
        memblock_sync_pkg::vector_external_a_t decoded;
        stimulus='{valid:1,ready:handshake,opcode:6,source:3,address:48'h80001000};
        mon.decode_internal_a_receipt(stimulus,decoded);
        memblock_sync_pkg::dut_sample_seq=at_sample;publish_group(at_sample);
        mon.publish_internal_a_receipt(decoded,at_sample);memblock_sync_pkg::record_normal_wait_freeze();
    endfunction
    function bit internal_a_any_consumed();
        foreach(rt.external_dependencies[key])
            if(rt.external_dependencies[key].internal_a_progress_consumed) return 1;
        return 0;
    endfunction
    // 抽象职责：验证真实进展计龄而非无条件等待，覆盖发布先后、完整身份和一次性消费边界。
    task test_internal_a_progress();
        vector_merge_observer_pkg::vector_merge_observer_monitor::internal_a_sample_t stimulus,bad;
        memblock_sync_pkg::vector_external_a_t receipt,decoded;
        memblock_vector_external_dependency_t dependency;
        memblock_sync_pkg::dispatch_raw_vec_flow_t completed;
        process self_process;
        string randstate,first_key,last_key;
        time before_time;
        realtime before_realtime;
        int unsigned caught_before,consumed;
        bit rng_unchanged;
        for(int unsigned boundary=5998;boundary<=5999;boundary++) begin
            for(int unsigned late=0;late<2;late++) begin
                internal_a_fixture();watchdog.idle_count=boundary;
                self_process=process::self();randstate=self_process.get_randstate();
                before_time=$time;before_realtime=$realtime;
                if(!late) begin
                    internal_a_publish(16);watchdog.dispatch_sample_complete();
                    watchdog.dispatch_finish_sample_diagnostic();
                    rng_unchanged=self_process.get_randstate()==randstate;
                end else begin
                    memblock_sync_pkg::dut_sample_seq=16;
                    memblock_sync_pkg::vector_external_capture_valid=0;
                    watchdog.dispatch_sample_complete();
                    require(watchdog.internal_diagnostic_pending && watchdog.idle_count==boundary,
                        "unpublished internal A aged before same-sample finish");
                    fork
                        begin
                            // fork自身会消费父线程随机态，只核验实际调用线程的诊断方法。
                            self_process=process::self();randstate=self_process.get_randstate();
                            watchdog.dispatch_finish_sample_diagnostic();
                            rng_unchanged=self_process.get_randstate()==randstate;
                        end
                        begin uvm_wait_for_nba_region();#0;internal_a_publish(16);end
                    join
                end
                require(watchdog.idle_count==0 && progress_errors.count==0 &&
                    !watchdog.internal_diagnostic_pending && rng_unchanged &&
                    $time==before_time && $realtime==before_realtime,
                    "internal A same-sample progress/6000/RNG/time contract");
                consumed=0;
                foreach(rt.external_dependencies[key])
                    if(rt.external_dependencies[key].internal_a_progress_consumed) consumed++;
                require(consumed==2 && rt.load_flow_completed[0]==0 && rt.written_back_count==0 &&
                    rt.released_count==0,"shared internal A fabricated progress or missed atomic dedup");
                watchdog.idle_count=5998;internal_a_publish(17);watchdog.dispatch_sample_complete();
                require(watchdog.idle_count==5999 &&
                    memblock_sync_pkg::vector_internal_a[3].accept_sample==16,
                    "duplicate internal A publication refreshed first receipt/age");
                internal_a_publish(18,0);watchdog.dispatch_sample_complete();
                require(watchdog.idle_count==6000 && progress_errors.count==1,
                    "no new internal A failed original exact6000");
            end
        end
        stimulus='{valid:1,ready:1,opcode:6,source:3,address:48'h80001000};
        for(int unsigned mode=0;mode<10;mode++) begin
            internal_a_fixture();bad=stimulus;
            case(mode)
                0:bad.valid=0;1:bad.ready=0;2:bad.valid='x;3:bad.ready='x;
                4:bad.opcode=7;5:bad.opcode='x;6:bad.source=16;
                7:bad.source='x;8:bad.address=48'h80001040;9:bad.address='x;
            endcase
            mon.decode_internal_a_receipt(bad,decoded);
            require(!decoded.valid,$sformatf("internal A bad four-state input %0d",mode));
        end
        // 完整集合验证必须先于任何消费；末键坏了也不能奖励前面的合法键。
        for(int unsigned mode=0;mode<25;mode++) begin
            internal_a_fixture();internal_a_publish(16);receipt=memblock_sync_pkg::vector_internal_a[3];
            first_key="";last_key="";
            foreach(rt.external_dependencies[key]) begin if(first_key=="") first_key=key;last_key=key;end
            dependency=rt.external_dependencies[last_key];
            case(mode)
                0:receipt.mshr_generation++;
                1:receipt.mshr_allocation_sample++;
                2:receipt.raw_version++;
                3:receipt.source=4;
                4:receipt.line_addr+=64;
                5:receipt.accept_sample=15;
                6:receipt.accept_sample=17;
                7:begin receipt.accept_sample=14;watchdog.internal_progress_settled_sample=13;end
                8:begin dependency.miss.sample_seq=16;rt.external_dependencies[last_key]=dependency;end
                9:begin dependency.has_miss=0;rt.external_dependencies[last_key]=dependency;end
                10:rt.load_request_receipts.delete(rt.load_request_key(dependency.miss));
                11:rt.external_key_count[0]++;
                12:rt.load_flow_budget_valid[0]=0;
                13:rt.load_flow_allocation[0].dynamic_epoch++;
                14:memblock_sync_pkg::vector_merge_validity[4].generation++;
                15:memblock_sync_pkg::vector_mshr_validity[3].generation++;
                16:memblock_sync_pkg::vector_diag_mshr_revoked[3]=1;
                17:memblock_sync_pkg::vector_diag_merge_revoked[4]=1;
                18:rt.uop[0].fire_count=0;
                19:rt.fault_count=1;
                20:rt.replay_pending_count=1;
                21:data.flush_in_progress=1;
                22:memblock_sync_pkg::vector_external_capture_valid=0;
                23:rt.is_ordered=1;
                24:rt.is_fof=1;
            endcase
            memblock_sync_pkg::vector_internal_a[3]=receipt;
            if(mode==22) require(!memblock_sync_pkg::vector_lane_capture_current(16),
                "disabled capture not visible through canonical package getter");
            require(!watchdog.oldest_macro_internal_a_progress(watchdog.internal_progress_settled_sample) &&
                !internal_a_any_consumed(),$sformatf("internal A invalid identity/atomic mode%0d",mode));
        end
        internal_a_fixture();internal_a_publish(16);
        // provider无效/D背压不否定内部真实接受；此处不授予外部WAIT。
        provider.invalidate(this);watchdog.idle_count=5999;watchdog.dispatch_sample_complete();
        require(watchdog.idle_count==0 && internal_a_any_consumed(),"internal A incorrectly depends on D/provider");
        internal_a_fixture();internal_a_publish(16);
        completed=miss;completed.external_miss=0;completed.sample_seq=16;send_raw(completed);
        watchdog.dispatch_sample_complete();require(watchdog.idle_count==0 && internal_a_any_consumed(),
            "same-sample FLOW did not consume remaining shared internal A");
        watchdog.idle_count=5998;internal_a_publish(17,0);watchdog.dispatch_sample_complete();
        require(watchdog.idle_count==5999,"same-sample FLOW/internal A renewed next sample twice");
        for(int unsigned mode=0;mode<4;mode++) begin
            internal_a_fixture();internal_a_publish(16);receipt=memblock_sync_pkg::vector_internal_a[3];
            case(mode)
                0:begin mon.mshr_owner[3].generation++;publish_group(17);end
                1:begin mon.mshr_owner[3].valid=0;publish_group(17);end
                2:memblock_sync_pkg::clear_raw_monitor_queues();
                3:void'(mon.begin_flow_observation(0));
            endcase
            require(!memblock_sync_pkg::vector_internal_a[3].valid,"reuse/reset/stop retained internal A");
            mon.publish_internal_a_receipt(receipt,17);
            require(!memblock_sync_pkg::vector_internal_a[3].valid,"reuse/reset/stop resurrected internal A");
        end
        internal_a_fixture();memblock_sync_pkg::dut_sample_seq=16;
        memblock_sync_pkg::vector_external_capture_valid=0;watchdog.idle_count=5999;
        watchdog.dispatch_sample_complete();caught_before=progress_errors.count;
        watchdog.dispatch_finish_sample_diagnostic();
        require(watchdog.idle_count==6000 && progress_errors.count==caught_before+1 &&
            !watchdog.internal_diagnostic_pending,"missing publication incorrectly holds6000");
        // 多DATA：前项FLOW已齐或零预算但尚未WB，不能吞掉后项真实内部进展。
        for(int unsigned mode=0;mode<3;mode++) begin
            internal_a_fixture(1,mode==1);
            if(mode!=1) begin
                for(int unsigned i=0;i<2;i++) begin
                    completed=rt.load_flow_allocation[0].allocation;completed.allocation=0;
                    completed.sample_seq=15;completed.vaddr=64'h80001000+i*8;
                    completed.elem_idx=8'(i);completed.mask=16'h000f;send_raw(completed);
                end
                require(rt.load_flow_completed[0]==2 && !rt.uop[0].written_back,
                    "multiDATA completed FLOW fixture accidentally WB");
            end
            // 先固化前项FLOW基线，下一sample只有内部A可清龄。
            watchdog.dispatch_sample_complete();internal_a_publish(16);watchdog.idle_count=5999;
            if(mode==2) begin
                last_key="";foreach(rt.external_dependencies[key]) last_key=key;
                dependency=rt.external_dependencies[last_key];dependency.miss.request_sample++;
                rt.external_dependencies[last_key]=dependency;
            end
            watchdog.dispatch_sample_complete();watchdog.dispatch_finish_sample_diagnostic();
            if(mode==2) require(watchdog.idle_count==6000 && progress_errors.count==1 &&
                !internal_a_any_consumed(),"multiDATA bad last key partially consumed internal A");
            else require(watchdog.idle_count==0 && progress_errors.count==0 &&
                internal_a_any_consumed() && rt.written_back_count==0,
                "multiDATA complete/zero FLOW member blocked sibling internal A");
        end
        internal_a_fixture(0,0,1);internal_a_publish(16);watchdog.idle_count=5999;
        watchdog.dispatch_sample_complete();consumed=0;
        foreach(rt.external_dependencies[key])
            if(rt.external_dependencies[key].internal_a_progress_consumed) consumed++;
        require(watchdog.idle_count==0 && progress_errors.count==0 && consumed==1 &&
            !memblock_sync_pkg::vector_internal_a[5].valid,
            "unrelated MSHR without receipt blocked target event or was consumed");
        `uvm_info("VEC_INTERNAL_A_SOFT_PASS","same-sample timing, strict identity, shared dedup, reset and original6000 PASS; software only",UVM_LOW)
    endtask
    // 抽象职责：人工正式ALLOC及MAB请求/反馈走真实observer，复现内部A到来时瞬态MISS已撤下。
    // 仅软件合同自测，不驱动DUT；mixed保留一笔普通MISS以验证全集合与原子消费。
    task mab_internal_a_fixture(input bit mixed=0);
        main_control_transaction tr,young;
        memblock_vec_issue_item_t item;
        memblock_sync_pkg::dispatch_raw_vec_flow_t raw;
        reset_fixture();tr=install(0,MEMBLOCK_VEC_FORM_NORMAL,0,0,mixed ? 2 : 1);
        route_members(0);rt=data.vec_runtime_table[0];
        item=data.vector_unordered_issue_q[0];
        require(data.reserve_vector_issue(item,0,ctrl.lq_deq_ptr,1),"MAB internal DATA reserve");
        accept_item(item,0,10);young=install(1);route_members(1);data.main_table_ready=0;
        adapter=dispatch_monitor_event_adapter::type_id::create("mab_internal_adapter");
        require(mon.begin_flow_observation(1),"MAB internal observer begin");
        foreach(mon.slot_valid[i]) mon.slot_valid[i]=0;
        foreach(mon.mshr_owner[i]) mon.mshr_owner[i]='0;
        mon.new_mshr_mask='0;mon.captured_ordered_wait='0;captured[0]='0;captured[1]='0;
        memblock_sync_pkg::invalidate_vector_external_observation();
        memblock_sync_pkg::vector_diag_merge_revoked='0;memblock_sync_pkg::vector_diag_mshr_revoked='0;
        mon.mshr_owner[3]='{valid:1,line_addr:48'h80001000,generation:3,allocation_sample:11};
        raw='{default:'0};raw.allocation=1;raw.slot=4;raw.generation=1;
        raw.allocation_sample=11;raw.sample_seq=11;raw.flow_budget=mixed ? 2 : 1;
        raw.pdest=tr.vec_table.uop[0].pdest;raw.sample_flush_epoch=rt.activation_flush_epoch;
        raw.observation_version=memblock_sync_pkg::vector_flow_observation_version;
        send_raw(raw);allocation=raw;
        if(mixed) begin
            given_request(raw,64'h80001008,1,1,16'h0f00);
            miss=raw;miss.allocation=0;miss.sample_seq=13;miss.vaddr=64'h80001008;
            miss.elem_idx=1;miss.elem_inside=1;miss.mask=16'h0f00;
            miss.external_miss=1;miss.handled_by_mshr=1;miss.mshr_id=3;
            miss.mshr_generation=3;miss.mshr_allocation_sample=11;miss.miss_paddr=48'h80001008;
            send_raw(miss);
        end
        provider=new();data.vector_external_provider=provider;foreach(records[i]) records[i]='0;
        mab_sample='0;foreach(mab_admissions[i]) mab_admissions[i]='0;
        mab_admissions[0].valid=1;mab_admissions[0].ready=1;mab_admissions[0].isvec=1;
        mab_admissions[0].slot=4;mab_admissions[0].pdest=allocation.pdest;
        mab_admissions[0].vaddr=50'h8000100f;mab_admissions[0].fullva=64'h8000100f;
        mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(11);
        mab_sample.owner=mab_admissions[0];mab_sample.owner.ready=0;mab_admissions[0]='0;
        mab_sample.state=2;mab_sample.request_valid=1;mab_sample.request_ready=1;
        mab_sample.request_pdest=allocation.pdest;mab_sample.request_vaddr=50'h8000100f;
        mab_sample.request_fullva=64'h8000100f;mab_sample.request_mask=16'h8000;
        mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(12);
        mab_sample.state=3;mab_sample.request_valid=0;mab_sample.request_ready=0;
        mab_sample.response_valid=1;mab_sample.response_from_mab=1;
        mab_sample.response_pdest=allocation.pdest;mab_sample.response_vaddr=50'h8000100f;
        mab_sample.response_fullva=64'h8000100f;mab_sample.causes=11'h10;
        mab_sample.handled=1;mab_sample.trigger=4'hf;mab_sample.mshr=3;mab_sample.paddr=48'h8000100f;
        mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(13);
        mab_sample.state=2;mab_sample.response_valid=0;mab_sample.request_valid=1;mab_sample.request_ready=1;
        mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(14);
        mab_sample.state=3;mab_sample.request_valid=0;mab_sample.request_ready=0;
        mab_sample.response_valid=1;mab_sample.causes=0;
        mon.observe_vector_mab(mab_sample,mab_admissions);publish_mab_group(15);
        memblock_sync_pkg::record_normal_wait_freeze();
        watchdog=memblock_vector_dispatch_xaction::type_id::create("mab_internal_watchdog");
        watchdog.scheduler=scheduler;watchdog.warn_cycles=6000;progress_errors.count=0;
        require(watchdog.oldest_internal_a_candidate() && memblock_sync_pkg::vector_mab.valid &&
            !memblock_sync_pkg::vector_mab.has_miss && !memblock_sync_pkg::vector_mab.pending &&
            memblock_sync_pkg::vector_mab.first_miss_sample==13 &&
            memblock_sync_pkg::vector_mab.request_sample==14 && rt.external_key_count[0]==int'(mixed),
            "MAB internal persistent nonMISS fixture failed");
        watchdog.dispatch_sample_complete();watchdog.dispatch_finish_sample_diagnostic();
    endtask
    // 抽象职责：只经生产内部A decoder/publisher输入人工握手；保留MAB同代历史。
    function void mab_internal_a_publish(input longint unsigned at_sample,input bit handshake=1);
        vector_merge_observer_pkg::vector_merge_observer_monitor::internal_a_sample_t stimulus;
        memblock_sync_pkg::vector_external_a_t decoded;
        stimulus='{valid:1,ready:handshake,opcode:6,source:3,address:48'h80001000};
        mon.decode_internal_a_receipt(stimulus,decoded);
        publish_mab_group(at_sample);mon.publish_internal_a_receipt(decoded,at_sample);
        memblock_sync_pkg::record_normal_wait_freeze();
    endfunction
    task mab_internal_case(input string name);
        `uvm_info("VEC_MAB_INTERNAL_CASE",$sformatf("case=%s PASS; software-only",name),UVM_LOW)
    endtask
    // 抽象职责：完整计龄、严格身份、集合原子性和持久去重合同自测，不替代原P4真实运行。
    task test_mab_internal_a_progress();
        memblock_sync_pkg::vector_external_a_t receipt;
        memblock_vector_external_dependency_t dep;
        memblock_sync_pkg::dispatch_raw_vec_flow_t saved_alloc;
        status_transaction status;
        process self_process;
        string state,key;
        int unsigned idx,before_errors;
        time before_time;
        realtime before_realtime;
        bit rng_ok;
        for(int unsigned boundary=5998;boundary<=5999;boundary++) begin
            for(int unsigned late=0;late<2;late++) begin
                mab_internal_a_fixture();watchdog.idle_count=boundary;
                self_process=process::self();state=self_process.get_randstate();
                before_time=$time;before_realtime=$realtime;rng_ok=0;
                if(!late) begin
                    mab_internal_a_publish(16);watchdog.dispatch_sample_complete();
                    watchdog.dispatch_finish_sample_diagnostic();rng_ok=self_process.get_randstate()==state;
                end else begin
                    memblock_sync_pkg::dut_sample_seq=16;memblock_sync_pkg::vector_external_capture_valid=0;
                    watchdog.dispatch_sample_complete();
                    require(watchdog.internal_diagnostic_pending && watchdog.idle_count==boundary,"MAB late publication aged early");
                    fork
                        begin
                            self_process=process::self();state=self_process.get_randstate();
                            watchdog.dispatch_finish_sample_diagnostic();rng_ok=self_process.get_randstate()==state;
                        end
                        begin uvm_wait_for_nba_region();#0;mab_internal_a_publish(16);end
                    join
                end
                require(watchdog.idle_count==0 && progress_errors.count==0 && rt.mab_internal_a_consumed.num()==1 &&
                    rt.written_back_count==0 && rt.completed_load_flow_count==0 && rt.released_count==0 &&
                    !memblock_sync_pkg::vector_external_a[3].valid && rng_ok &&
                    $time==before_time && $realtime==before_realtime,"MAB real internal A boundary/state/time/RNG");
                mab_internal_case($sformatf("boundary%0d_late%0d",boundary,late));
                watchdog.idle_count=5998;mab_internal_a_publish(17);watchdog.dispatch_sample_complete();
                watchdog.dispatch_finish_sample_diagnostic();
                require(watchdog.idle_count==5999,"duplicate MAB A refreshed age");
                mab_internal_a_publish(18,0);watchdog.dispatch_sample_complete();watchdog.dispatch_finish_sample_diagnostic();
                require(watchdog.idle_count==6000 && progress_errors.count==1,"MAB original6000 suppressed after repeat");
                mab_internal_case($sformatf("repeat_original6000_%0d_%0d",boundary,late));
            end
        end
        // 所有负例直接验证无消费；可继续结算的路径再验证精确6000。
        for(int unsigned mode=0;mode<46;mode++) begin
            mab_internal_a_fixture();mab_internal_a_publish(16);receipt=memblock_sync_pkg::vector_internal_a[3];
            status=data.get_status(0);
            case(mode)
                0:memblock_sync_pkg::vector_mab.valid=0;
                1:memblock_sync_pkg::vector_mab.poisoned=1;
                2:memblock_sync_pkg::vector_mab.request_seen=0;
                3:memblock_sync_pkg::vector_mab.owner.valid=0;
                4:memblock_sync_pkg::vector_mab.owner.rob_value++;
                5:memblock_sync_pkg::vector_mab.owner.pdest++;
                6:memblock_sync_pkg::vector_mab.owner.uop_idx=1;
                7:memblock_sync_pkg::vector_mab.owner.merge_generation++;
                8:memblock_sync_pkg::vector_mab.owner.allocation_sample++;
                9:memblock_sync_pkg::vector_mab.owner.incarnation=0;
                10:memblock_sync_pkg::vector_mab.part_generation=0;
                11:memblock_sync_pkg::vector_mab.owner.raw_version++;
                12:memblock_sync_pkg::vector_mab.owner.reset_epoch++;
                13:memblock_sync_pkg::vector_mab.sample_seq=15;
                14:memblock_sync_pkg::vector_mab.first_request_sample=0;
                15:memblock_sync_pkg::vector_mab.first_miss_sample=11;
                16:memblock_sync_pkg::vector_mab.miss_sample=17;
                17:memblock_sync_pkg::vector_mab.request_sample=17;
                18:memblock_sync_pkg::vector_mab.request_fullva++;
                19:memblock_sync_pkg::vector_mab.request_mask=0;
                20:memblock_sync_pkg::vector_mab.mshr_generation++;
                21:memblock_sync_pkg::vector_mab.mshr_allocation_sample++;
                22:memblock_sync_pkg::vector_mab.miss_paddr+=64;
                23:memblock_sync_pkg::vector_mshr_validity[3].valid=0;
                24:memblock_sync_pkg::vector_diag_mshr_revoked[3]=1;
                25:memblock_sync_pkg::vector_diag_merge_revoked[4]=1;
                26:memblock_sync_pkg::vector_merge_validity[4].generation++;
                27:rt.load_flow_allocation[0].dynamic_epoch++;
                28:rt.external_key_count[0]=1;
                29:rt.load_flow_budget_valid[0]=0;
                30:rt.uop[0].fire_count=0;
                31:receipt.mshr_generation++;
                32:receipt.source=4;
                33:receipt.line_addr+=64;
                34:receipt.accept_sample=15;
                35:receipt.accept_sample=17;
                36:begin receipt.accept_sample=13;watchdog.internal_progress_settled_sample=12;end
                37:data.flush_in_progress=1;
                38:data.active_redirect.valid=1;
                39:rt.is_fof=1;
                40:rt.is_ordered=1;
                41:rt.replay_pending_count=1;
                42:data.global_stop_prepare_requested=1;
                43:memblock_sync_pkg::vector_external_capture_valid=0;
                44:status.redirect_pending=1;
                45:rt.external_diagnostic_invalid[0]=1;
            endcase
            memblock_sync_pkg::vector_internal_a[3]=receipt;
            require(!watchdog.oldest_macro_internal_a_progress(watchdog.internal_progress_settled_sample) &&
                rt.mab_internal_a_consumed.num()==0 && !internal_a_any_consumed(),
                $sformatf("MAB invalid identity mode%0d consumed",mode));
            watchdog.idle_count=5999;before_errors=progress_errors.count;
            watchdog.dispatch_sample_complete();watchdog.dispatch_finish_sample_diagnostic();
            require(watchdog.idle_count==6000 && progress_errors.count==before_errors+1,
                $sformatf("MAB invalid mode%0d bypassed6000",mode));
            mab_internal_case($sformatf("reject_%0d",mode));
        end
        mab_internal_a_fixture(1);mab_internal_a_publish(16);watchdog.idle_count=5999;
        watchdog.dispatch_sample_complete();watchdog.dispatch_finish_sample_diagnostic();
        require(watchdog.idle_count==0 && internal_a_any_consumed() && rt.mab_internal_a_consumed.num()==1,
            "ordinary/MAB shared internal A not atomic");mab_internal_case("shared_atomic");
        mab_internal_a_fixture(1);mab_internal_a_publish(16);
        foreach(rt.external_dependencies[k]) begin dep=rt.external_dependencies[k];dep.miss.request_sample++;
            rt.external_dependencies[k]=dep;end
        require(!watchdog.oldest_macro_internal_a_progress(15) && !internal_a_any_consumed() &&
            rt.mab_internal_a_consumed.num()==0,"bad ordinary suffix partially consumed MAB");
        mab_internal_case("invalid_suffix_zero_commit");
        mab_internal_a_fixture(1);mab_internal_a_publish(16);
        for(int unsigned i=0;i<31;i++) rt.mab_internal_a_consumed[$sformatf("old%0d",i)]=1;
        require(!watchdog.oldest_macro_internal_a_progress(15) && !internal_a_any_consumed() &&
            rt.mab_internal_a_consumed.num()==31,"MAB capacity wrote partial state");
        mab_internal_case("capacity_atomic_reject");
        mab_internal_a_fixture(1);mab_internal_a_publish(16);
        foreach(rt.external_dependencies[k]) begin dep=rt.external_dependencies[k];rt.external_dependencies.delete(k);break;end
        // 软件负例同时维护request与MISS，拒绝只能归因于与MAB重复覆盖。
        saved_alloc=rt.load_request_receipts[rt.load_request_key(dep.miss)];
        rt.load_request_receipts.delete(rt.load_request_key(dep.miss));
        dep.miss.elem_idx=0;dep.miss.elem_inside=0;
        saved_alloc.elem_idx=0;saved_alloc.elem_inside=0;
        rt.load_request_receipts[rt.load_request_key(dep.miss)]=saved_alloc;
        rt.external_dependencies["0:80001008:0:0:f00:0"]=dep;
        require(!watchdog.oldest_macro_internal_a_progress(15) && !internal_a_any_consumed() &&
            rt.mab_internal_a_consumed.num()==0,"MAB duplicate ordinary element accepted");
        // 只移开MAB元素重合条件后，同一request/MISS必须可接受，避免其它失败造成伪通过。
        memblock_sync_pkg::vector_mab.owner.elem_idx=2;
        require(watchdog.oldest_macro_internal_a_progress(15) && internal_a_any_consumed() &&
            rt.mab_internal_a_consumed.num()==1,"duplicate negative failed isolated positive control");
        mab_internal_case("duplicate_element_reject");
        mab_internal_a_fixture();mab_internal_a_publish(16);watchdog.dispatch_sample_complete();
        watchdog.dispatch_finish_sample_diagnostic();
        // 物理分片/owner/MSHR变化仍是原逻辑元素，不恢复已消费资格。
        memblock_sync_pkg::vector_mab.owner.incarnation++;
        memblock_sync_pkg::vector_mab.part_generation++;memblock_sync_pkg::vector_mab.cur_ptr=1;
        mon.mshr_owner[3].generation++;mon.mshr_owner[3].allocation_sample=17;
        mon.vector_mab_current.owner=memblock_sync_pkg::vector_mab.owner;
        mon.vector_mab_current.part_generation=memblock_sync_pkg::vector_mab.part_generation;
        mon.vector_mab_current.cur_ptr=1;mon.vector_mab_current.mshr_generation=mon.mshr_owner[3].generation;
        mon.vector_mab_current.mshr_allocation_sample=17;mon.vector_mab_current.first_request_sample=17;
        mon.vector_mab_current.request_sample=17;mon.vector_mab_current.first_miss_sample=18;
        mon.vector_mab_current.miss_sample=18;
        mab_internal_a_publish(19);watchdog.idle_count=5999;before_errors=progress_errors.count;
        require(watchdog.oldest_macro_mab_dependency(rt,19,idx,key) && key=="0:0:0",
            "rebuilt MAB lost qualification before dedup check");
        receipt=memblock_sync_pkg::vector_internal_a[3];
        require(receipt.valid && receipt.source==3 && receipt.mshr_generation==mon.mshr_owner[3].generation &&
            receipt.mshr_allocation_sample==17 && receipt.line_addr==48'h80001000 &&
            receipt.raw_version==memblock_sync_pkg::vector_mab.owner.raw_version &&
            receipt.accept_sample==19 && receipt.accept_sample>watchdog.internal_progress_settled_sample &&
            receipt.accept_sample>memblock_sync_pkg::vector_mab.first_miss_sample,
            "rebuilt MAB receipt not fresh or not same generation");
        watchdog.dispatch_sample_complete();watchdog.dispatch_finish_sample_diagnostic();
        require(watchdog.idle_count==6000 && progress_errors.count==before_errors+1 &&
            rt.mab_internal_a_consumed.num()==1,"MAB physical rebuild renewed logical element");
        mab_internal_case("physical_rebuild_no_renewal");
        // 软件诊断状态重建：不同逻辑元素仍可领取，旧消费键保持，不能锁死整个runtime。
        mon.vector_mab_current.owner.elem_idx=1;mon.mshr_owner[3].generation++;
        mon.mshr_owner[3].allocation_sample=20;
        mon.vector_mab_current.mshr_generation=mon.mshr_owner[3].generation;
        mon.vector_mab_current.mshr_allocation_sample=20;
        mon.vector_mab_current.first_request_sample=20;mon.vector_mab_current.request_sample=20;
        mon.vector_mab_current.first_miss_sample=21;mon.vector_mab_current.miss_sample=21;
        mab_internal_a_publish(22);watchdog.idle_count=5999;before_errors=progress_errors.count;
        require(watchdog.oldest_macro_mab_dependency(rt,22,idx,key) && key=="0:1:0" &&
            rt.mab_internal_a_consumed.exists("0:0:0") && !rt.mab_internal_a_consumed.exists(key) &&
            memblock_sync_pkg::vector_internal_a[3].valid &&
            memblock_sync_pkg::vector_internal_a[3].accept_sample==22,
            "different logical MAB element qualification failed");
        watchdog.dispatch_sample_complete();watchdog.dispatch_finish_sample_diagnostic();
        require(watchdog.idle_count==0 && progress_errors.count==before_errors &&
            rt.mab_internal_a_consumed.num()==2 && rt.mab_internal_a_consumed.exists("0:1:0"),
            "different logical MAB element could not claim progress");
        mab_internal_case("different_element_progress");
        // 同一runtime初始化清消费，不把旧执行实例资格带到新实例。
        rt.initialize(data.get_main_transaction(0),data.get_status(0).dynamic_epoch);
        require(rt.mab_internal_a_consumed.num()==0,"runtime initialize retained MAB consumption");
        mab_internal_case("runtime_reset_clears");
        `uvm_info("VEC_MAB_INTERNAL_SOFT_PASS","strict MAB internal A/nonMISS timing, atomic consumption and original6000 PASS; software-only",UVM_LOW)
    endtask
    // 软件独立lane1入口：实际预留及接受都指定lane1，不篡改last_fire_lane。
    function void capacity_lane_fixture(input int unsigned lane);
        main_control_transaction tr;
        memblock_vec_issue_item_t item;
        if(lane==0) begin lane_fixture();return;end
        reset_fixture();tr=install(0);route_members(0);item=data.vector_unordered_issue_q[0];
        require(data.reserve_vector_issue(item,1,ctrl.lq_deq_ptr,1),"capacity lane1 owner reserve");
        accept_item(item,1,10);adapter=dispatch_monitor_event_adapter::type_id::create("capacity_lane1_adapter");
        allocation='{default:'0};allocation.allocation=1;allocation.slot=4;allocation.generation=1;
        allocation.allocation_sample=10;allocation.sample_seq=10;allocation.flow_budget=8;
        allocation.pdest=tr.vec_table.uop[0].pdest;
        allocation.sample_flush_epoch=data.vec_runtime_table[0].activation_flush_epoch;
        allocation.observation_version=memblock_sync_pkg::vector_flow_observation_version;
        flow=allocation;flow.allocation=0;flow.sample_seq=12;flow.mask=15;flow.vaddr=64'h80001000;
        tr=install(1);route_members(1);item=data.vector_unordered_issue_q[$];
        require(item.uid==1 && data.reserve_vector_issue(item,1,ctrl.lq_deq_ptr,1),"capacity lane1 held reserve");
        held=memblock_vector_dispatch_xaction::type_id::create("capacity_held_lane1");
        held.item_by_lane[1]=item;held.occupied[1]=1;held.memblock_dispatch_ready_timeout=5000;
        require(mon.begin_flow_observation(1),"capacity lane1 capture");
        foreach(mon.slot_valid[i]) mon.slot_valid[i]=0;
        send_raw(allocation);given_request(allocation,64'h80001000,0,0,15);
        given_request(allocation,64'h80001008,1,0,15);
        sample='0;sample.allocated=1;sample.pipe_valid=1;sample.buffer_ready=0;
        sample.rob_flag=allocation.rob_flag;sample.rob_value=allocation.rob_value;
        sample.pdest=allocation.pdest;sample.uop_idx=0;sample.slot=4;
        sample.held_valid=1;sample.held_rob_value=1;captured[0]='0;
        mon.decode_lane_blocker(sample,0,captured[1]);publish_group(11);age=0;errors.expected=0;
    endfunction
    // 抽象职责：人工同边沿输入真实decoder，构造keys0及第二元素容量等待，不伪造DUT执行。
    function void capacity_wait_fixture(input bit second_element=0,input int unsigned lane=0);
        memblock_sync_pkg::vector_capacity_pipe_sample_t pipe_sample;
        memblock_sync_pkg::vector_external_a_t empty_a;
        memblock_sync_pkg::dispatch_raw_vec_flow_t done;
        vector_merge_observer_pkg::vector_merge_observer_monitor::vector_ordered_element_sample_t elements[2];
        vector_merge_observer_pkg::vector_merge_observer_monitor::ordered_internal_sample_t inside_sample;
        memblock_vector_service_window_t window;
        capacity_lane_fixture(lane);rt=data.vec_runtime_table[0];rt.is_ordered=1;
        provider=new();data.vector_external_provider=provider;
        foreach(records[i]) records[i]='0;
        if(second_element) begin
            done=flow;done.sample_seq=12;send_raw(done);
            require(rt.external_key_count[0]==1 && rt.external_completed_count[0]==1,
                "capacity second-element fixture requires completed first element");
        end
        mon.captured_ordered_wait='0;mon.captured_ordered_wait[lane]=1;
        foreach(elements[i]) elements[i]='0;
        elements[lane].valid=1;elements[lane].ready=1;elements[lane].inst_type=3;
        elements[lane].rob_flag=allocation.rob_flag;elements[lane].rob_value=allocation.rob_value;
        elements[lane].pdest=allocation.pdest;elements[lane].slot=4;
        elements[lane].elem_idx=second_element?1:0;elements[lane].elem_inside=0;
        elements[lane].vaddr=second_element?64'h80001008:64'h80001000;elements[lane].mask=15;
        mon.observe_vector_ordered_element(elements);
        empty_a='0;mon.publish_external_dependencies(13,empty_a);
        mon.publish_vector_ordered_receipt_history(13);
        inside_sample='0;inside_sample.allocated=1;inside_sample.buffer_ready=0;
        inside_sample.inst_type=3;inside_sample.stop_state=2;inside_sample.slot=4;
        inside_sample.rob_flag=allocation.rob_flag;inside_sample.rob_value=allocation.rob_value;
        inside_sample.pdest=allocation.pdest;inside_sample.uop_idx=0;
        mon.decode_ordered_internal_wait(inside_sample,0,mon.captured_ordered_internal_wait[lane]);
        mon.captured_ordered_internal_wait[1-lane]='0;
        for(int unsigned i=0;i<16;i++)
            mon.observe_external_mshr(i,0,1,0,1,48'h80008000+48'(i)*64,48'h80008000+48'(i)*64);
        mon.publish_external_dependencies(14,empty_a);
        for(int unsigned i=0;i<16;i++) mon.new_mshr_mask[i]=0;
        memblock_sync_pkg::vector_external_a[3]='{valid:1,source:3,line_addr:48'h800080c0,
            accept_sample:15,mshr_generation:mon.mshr_owner[3].generation,mshr_allocation_sample:14,
            raw_version:memblock_sync_pkg::vector_flow_observation_version};
        records[3]='{valid:1,phase:MEMBLOCK_EXTERNAL_QUEUED,source:3,line_addr:48'h800080c0,
            accept_sample:15,token:2200,source_generation:1,
            reset_epoch:mem_access_base_sequence::l2_response_reset_epoch,
            owner_generation:mem_access_base_sequence::dcache_owner_generation};
        mon.observe_capacity_resources(16'hffff,16'b0);
        pipe_sample='0;pipe_sample.valid=1;pipe_sample.fire=1;pipe_sample.isvec=1;
        pipe_sample.rob_flag=allocation.rob_flag;pipe_sample.rob_value=allocation.rob_value;
        pipe_sample.pdest=allocation.pdest;pipe_sample.slot=4;pipe_sample.elem=second_element?1:0;
        pipe_sample.inside_idx=0;pipe_sample.vaddr=elements[lane].vaddr;pipe_sample.paddr=48'(elements[lane].vaddr);
        pipe_sample.mask=15;pipe_sample.offset=0;pipe_sample.aligned_type=0;
        pipe_sample.cache_valid=1;pipe_sample.real_miss=1;pipe_sample.no_mshr=1;
        mon.observe_capacity_reject(pipe_sample);
        memblock_sync_pkg::dut_sample_seq=16;publish_group(16);
        mon.publish_vector_ordered_receipt_history(16);
        mon.publish_ordered_internal_wait(mon.captured_ordered_internal_wait,16);
        mon.publish_capacity_observation(16);mon.finish_external_publication(16);
        memblock_sync_pkg::record_normal_wait_freeze();response_snapshot();
        window='{valid:1,sample_seq:16,raw_version:memblock_sync_pkg::vector_flow_observation_version,
            reset_epoch:mem_access_base_sequence::l2_response_reset_epoch,
            owner_generation:mem_access_base_sequence::dcache_owner_generation,service_cycle:80,due_cycle:1080};
        provider.publish_service_window(this,window);
        require(mon.capacity_current[4].valid && memblock_sync_pkg::vector_capacity_full,
            "capacity decoder rejected legal software input");
    endfunction
    // 软件每拍重新发布当前资源和timer值；不重复制造请求/拒绝/进展。
    function void capacity_publish_tick(input longint unsigned at_sample);
        memblock_vector_service_window_t window;
        memblock_sync_pkg::dut_sample_seq=at_sample;
        mon.observe_capacity_resources(16'hffff,16'b0);
        publish_group(at_sample);mon.publish_vector_ordered_receipt_history(at_sample);
        mon.publish_ordered_internal_wait(mon.captured_ordered_internal_wait,at_sample);
        mon.publish_capacity_observation(at_sample);mon.finish_external_publication(at_sample);
        memblock_sync_pkg::record_normal_wait_freeze();response_snapshot();
        window='{valid:1,sample_seq:at_sample,raw_version:memblock_sync_pkg::vector_flow_observation_version,
            reset_epoch:mem_access_base_sequence::l2_response_reset_epoch,
            owner_generation:mem_access_base_sequence::dcache_owner_generation,
            service_cycle:at_sample+64,due_cycle:at_sample+65+(at_sample%999)};
        provider.publish_service_window(this,window);
    endfunction
    function void capacity_boundary(input string message,input int unsigned lane=0);
        int unsigned before_count;
        before_count=errors.caught;age=4999;errors.expected=1;settle(1,lane);
        require(age==5000 && errors.expected==0 && errors.caught==before_count+1,
            $sformatf("%s lane%0d age%0d caught%0d/%0d",message,lane,age,errors.caught,before_count));
    endfunction
    // 抽象职责：模拟真实S+1冻结后driver先醒/发布后再醒两种交错，软件输入不驱动DUT。
    task test_capacity_freeze_interleave();
        memblock_sync_pkg::vector_capacity_pipe_sample_t s2,bad;
        memblock_sync_pkg::dispatch_raw_vec_flow_t pending[$];
        vector_merge_observer_pkg::vector_merge_observer_monitor::load_request_sample_t request;
        vector_merge_observer_pkg::vector_merge_observer_monitor::load_feedback_sample_t feedback;
        vector_merge_observer_pkg::vector_merge_observer_monitor::load_allocation_sample_t new_alloc;
        memblock_sync_pkg::vector_capacity_reject_t rejected;
        logic [15:0] occupied,grants;
        process self_process;
        string rng;
        bit expected_hold;
        // 每个输入从独立合法夹具开始；same-s2字段由已知夹具输入给定。
        for(int unsigned lane=0;lane<2;lane++)
            for(int unsigned second=0;second<2;second++)
                for(int unsigned order=0;order<2;order++) begin
                    capacity_wait_fixture(second!=0,lane);age=4999;settle(1,lane);
                    rejected=memblock_sync_pkg::vector_capacity_reject[4];
                    s2='0;s2.valid=1;s2.fire=1;s2.isvec=1;s2.slot=4;
                    s2.rob_flag=allocation.rob_flag;s2.rob_value=allocation.rob_value;s2.pdest=allocation.pdest;
                    s2.elem=8'(second);s2.vaddr=second?64'h80001008:64'h80001000;
                    s2.paddr=48'(s2.vaddr);s2.mask=15;s2.cache_valid=1;s2.real_miss=1;s2.no_mshr=1;
                    require(mon.begin_flow_observation(1),"capacity interleave begin");
                    mon.observe_capacity_resources(16'hffff,0);mon.observe_capacity_reject(s2);
                    memblock_sync_pkg::dut_sample_seq=17;tick=17;memblock_sync_pkg::record_normal_wait_freeze();
                    require(memblock_sync_pkg::vector_capacity_is_full() &&
                        memblock_sync_pkg::vector_capacity_sample==16 &&
                        memblock_sync_pkg::vector_capacity_reject[4]==rejected,
                        "same identity freeze destroyed complete old publication");
                    self_process=process::self();rng=self_process.get_randstate();
                    if(order==0) begin
                        settle(1,lane);require(age==4999,"driver-before-publisher did not HOLD original age");
                    end
                    capacity_publish_tick(17);settle(1,lane);
                    require(age==4999 && rng==self_process.get_randstate() &&
                        memblock_sync_pkg::vector_capacity_reject[4].reject_sample==rejected.reject_sample,
                        "interleave changed age/RNG/first rejection time");
                    // 同一未使用payload无新事实，不能撤旧资格。
                    require(mon.begin_flow_observation(1),"capacity inactive interleave begin");
                    mon.observe_capacity_resources(16'hffff,0);bad='x;bad.valid=0;
                    mon.observe_capacity_reject(bad);bad.valid=1;bad.fire=0;mon.observe_capacity_reject(bad);
                    memblock_sync_pkg::dut_sample_seq=18;tick=18;memblock_sync_pkg::record_normal_wait_freeze();
                    settle(1,lane);require(age==4999,"inactive payload revoked complete evidence");
                    `uvm_info("VEC_CAPACITY_WAIT_CASE",$sformatf("freeze_positive_lane%0d_second%0d_order%0d PASS; software-only",lane,second,order),UVM_LOW)
                end
        for(int unsigned mode=0;mode<18;mode++) begin
            capacity_wait_fixture();age=4999;settle();pending.delete();
            require(mon.begin_flow_observation(1),"capacity negative interleave begin");
            s2='0;s2.valid=1;s2.fire=1;s2.isvec=1;s2.slot=4;
            s2.rob_flag=allocation.rob_flag;s2.rob_value=allocation.rob_value;s2.pdest=allocation.pdest;
            s2.vaddr=64'h80001000;s2.paddr=48'h80001000;s2.mask=15;
            s2.cache_valid=1;s2.real_miss=1;s2.no_mshr=1;
            occupied=16'hffff;grants=0;
            case(mode)
                0:occupied[7]=0;
                1:occupied[7]=1'bx;
                2:grants[3]=1;
                3:grants[3]=1'bx;
            endcase
            mon.observe_capacity_resources(occupied,grants);
            case(mode)
                4:mon.observe_external_mshr(3,0,1,0,1,48'h80009000,48'h80009000);
                5:begin s2.elem=1;s2.vaddr+=8;s2.paddr+=8;end
                6:begin
                    request='0;request.valid=1;request.ready=1;request.slot=4;request.pdest=allocation.pdest;
                    request.rob_flag=allocation.rob_flag;request.rob_value=allocation.rob_value;
                    request.vaddr=64'h80001008;request.elem_idx=1;request.mask=15;
                    mon.decode_load_request_receipt(request,pending);
                end
                7:begin
                    feedback='0;feedback.valid=1;feedback.slot=4;feedback.vaddr=64'h80001000;feedback.mask=15;
                    mon.decode_load_feedback(feedback,pending);
                end
                8:begin
                    new_alloc='0;new_alloc.valid=1;new_alloc.ready=1;new_alloc.response_valid=1;
                    new_alloc.slot=4;new_alloc.pdest=allocation.pdest;new_alloc.budget=8;
                    new_alloc.rob_flag=allocation.rob_flag;new_alloc.rob_value=allocation.rob_value;
                    mon.decode_load_allocation(new_alloc,pending);
                end
                9:begin
                    mon.captured_ordered_internal_wait[0]='0;
                    mon.revoke_changed_ordered_internal_wait(mon.captured_ordered_internal_wait);
                end
                10:memblock_sync_pkg::vector_flow_observation_version++;
                11:mon.invalidate_external_slots();
                12:begin bad=s2;bad.paddr='x;mon.observe_capacity_reject(bad);end
                14:begin
                    // 已被正式生命周期撤销的旧资格不能靠新reject提前重新授予。
                    mon.capacity_current[4]='0;memblock_sync_pkg::vector_capacity_reject[4]='0;
                end
                15:s2.cancel=1;
                16:require(!mon.begin_flow_observation(0),"disabled capture should reject");
                17:begin bad=s2;bad.no_mshr=0;mon.observe_capacity_reject(bad);end
            endcase
            mon.observe_capacity_reject(s2);
            if(mode==13) begin bad=s2;bad.paddr='x;mon.observe_capacity_reject(bad);end
            memblock_sync_pkg::dut_sample_seq=17;tick=17;memblock_sync_pkg::record_normal_wait_freeze();
            require(!held.dispatch_lane_blocker_progress(0,1,tick),"freeze-only diagnosis fabricated progress");
            expected_hold=held.dispatch_lane_blocker_external_wait(0,tick);
            require(!expected_hold,$sformatf("negative freeze mode%0d accepted old publication",mode));
            capacity_boundary($sformatf("freeze negative mode%0d must keep original5000",mode));
            if(mode==12 || mode==13) begin
                mon.publish_capacity_observation(17);
                require(!mon.capacity_current[4].valid && !memblock_sync_pkg::vector_capacity_reject[4].valid,
                    "unknown candidate revived at same-group publication");
            end
            `uvm_info("VEC_CAPACITY_WAIT_CASE",$sformatf("freeze_negative_%0d PASS; software-only",mode),UVM_LOW)
        end
    endtask
    // 抽象职责：验证真实采集顺序及provider生命周期，人工事件不代表DUT完成。
    task test_capacity_lifecycle();
        memblock_sync_pkg::vector_capacity_pipe_sample_t old_s2;
        memblock_sync_pkg::dispatch_raw_vec_flow_t pending[$],raw;
        memblock_sync_pkg::dispatch_raw_vec_merge_t merges[$];
        vector_merge_observer_pkg::vector_merge_observer_monitor::load_request_sample_t request;
        vector_merge_observer_pkg::vector_merge_observer_monitor::load_feedback_sample_t feedback;
        vector_merge_observer_pkg::vector_merge_observer_monitor::load_allocation_sample_t new_alloc;
        memblock_vector_service_window_t window;
        int unsigned before_flow;
        logic [15:0] occupied;
        // 同边沿先采receipt/FLOW/ALLOC，再见旧s2；最终原访问绝不能获得容量HOLD。
        for(int unsigned mode=0;mode<3;mode++) begin
            capacity_wait_fixture();age=4999;settle();before_flow=rt.completed_load_flow_count;
            old_s2='0;old_s2.valid=1;old_s2.fire=1;old_s2.isvec=1;
            old_s2.rob_flag=allocation.rob_flag;old_s2.rob_value=allocation.rob_value;
            old_s2.pdest=allocation.pdest;old_s2.slot=4;old_s2.vaddr=64'h80001000;
            old_s2.paddr=48'h80001000;old_s2.mask=15;old_s2.cache_valid=1;
            old_s2.real_miss=1;old_s2.no_mshr=1;pending.delete();merges.delete();
            require(mon.begin_flow_observation(1),"same-edge capacity capture");
            case(mode)
                0:begin
                    request='0;request.valid=1;request.ready=1;request.slot=4;request.pdest=allocation.pdest;
                    request.rob_flag=allocation.rob_flag;request.rob_value=allocation.rob_value;
                    request.vaddr=64'h80001000;request.mask=15;
                    mon.decode_load_request_receipt(request,pending);
                end
                1:begin
                    feedback='0;feedback.valid=1;feedback.slot=4;feedback.vaddr=64'h80001000;feedback.mask=15;
                    mon.decode_load_feedback(feedback,pending);
                end
                2:begin
                    new_alloc='0;new_alloc.valid=1;new_alloc.ready=1;new_alloc.response_valid=1;
                    new_alloc.slot=4;new_alloc.pdest=allocation.pdest;new_alloc.budget=8;
                    new_alloc.rob_flag=allocation.rob_flag;new_alloc.rob_value=allocation.rob_value;
                    mon.decode_load_allocation(new_alloc,pending);
                end
            endcase
            mon.observe_capacity_resources(16'hffff,16'b0);mon.observe_capacity_reject(old_s2);
            require(mon.publish_flow_observation(mon.observed_version,1,17,pending,merges),"same-edge publish");
            adapter.service_vector_flow_progress();capacity_publish_tick(17);
            require(held.dispatch_lane_blocker_progress(0,1,tick)==(mode==1),
                "same-edge progress must match the single formal FLOW");
            require(!held.dispatch_lane_blocker_external_wait(0,tick),"old same-edge s2 granted capacity HOLD");
            require(rt.completed_load_flow_count==before_flow+(mode==1),"decoder fabricated/lost formal FLOW");
            // FLOW可按原规则清龄一次；下一拍无新进展须恢复严格边界。
            age=10;settle();capacity_publish_tick(18);capacity_boundary("same-edge revoked capacity");
            `uvm_info("VEC_CAPACITY_WAIT_CASE",$sformatf("same_edge_%0d PASS; software-only",mode),UVM_LOW)
        end
        for(int unsigned mode=0;mode<15;mode++) begin
            capacity_wait_fixture();window=provider.service_window;
            case(mode)
                0:begin occupied=16'hffff;occupied[7]=1'bx;
                    mon.observe_capacity_resources(occupied,0);mon.publish_capacity_observation(tick);end
                1:begin mon.observe_capacity_resources(16'hff7f,0);mon.publish_capacity_observation(tick);end
                2:begin window.service_cycle=80;window.due_cycle=81;provider.publish_service_window(this,window);
                    memblock_sync_pkg::dut_sample_seq=17;publish_group(17);
                    mon.publish_vector_ordered_receipt_history(17);
                    mon.publish_ordered_internal_wait(mon.captured_ordered_internal_wait,17);
                    mon.publish_capacity_observation(17);mon.finish_external_publication(17);
                    memblock_sync_pkg::record_normal_wait_freeze();end
                3:response_snapshot();
                4:provider.invalidate(this);
                5:begin window.sample_seq--;provider.publish_service_window(this,window);end
                6:begin window.reset_epoch++;provider.publish_service_window(this,window);end
                7:data.global_stop_requested=1;
                8:data.global_stop_prepare_requested=1;
                9:data.flush_in_progress=1;
                10:begin response_snapshot(1);provider.publish_service_window(this,window);end
                11:memblock_sync_pkg::vector_external_a[3].accept_sample++;
                12:begin records[3].token=0;response_snapshot();provider.publish_service_window(this,window);end
                13:begin records[3].source_generation=0;response_snapshot();provider.publish_service_window(this,window);end
                14:begin
                    window.owner_generation++;provider.publish_service_window(this,window);
                end
            endcase
            capacity_boundary($sformatf("capacity lifecycle mode%0d",mode));
            `uvm_info("VEC_CAPACITY_WAIT_CASE",$sformatf("lifecycle_%0d PASS; software-only",mode),UVM_LOW)
        end
        capacity_wait_fixture(0,1);
        mon.captured_ordered_internal_wait[0]=mon.captured_ordered_internal_wait[1];
        mon.captured_ordered_internal_wait[1]='0;capacity_publish_tick(17);
        capacity_boundary("wrong lane stop2",1);
        `uvm_info("VEC_CAPACITY_WAIT_CASE","wrong_lane_internal PASS; software-only",UVM_LOW)
    endtask
    // 抽象职责：经原driver保持/严格报错边界验证容量HOLD，所有负例从独立合法输入开始。
    task test_mshr_capacity_external_wait();
        memblock_vector_service_window_t window;
        memblock_sync_pkg::vector_capacity_pipe_sample_t bad;
        process diagnostic_process;
        string randstate;
        bit probe_progress,probe_capacity,probe_global,probe_mab,probe_wait;
        string cases[18]='{"free_slot","unknown_full","target_epoch","reject_element","old_merge",
            "request_missing","witness_old_generation","witness_received_grant","witness_driven",
            "no_witness","timer_expired","window_old_raw","missing_internal","same_line",
            "response_wrong_token_domain","revoke","old_capture","target_completed"};
        for(int unsigned lane=0;lane<2;lane++) for(int unsigned second=0;second<2;second++) begin
            capacity_wait_fixture(second!=0,lane);age=4999;settle(1,lane);
            require(age==4999,"capacity HOLD failed or cleared age");
            require(rt.external_key_count[0]==second && rt.external_completed_count[0]==second,
                "capacity HOLD fabricated MISS/FLOW");
            for(int unsigned repeat_idx=0;repeat_idx<5100;repeat_idx++) begin
                capacity_publish_tick(17+repeat_idx);
                diagnostic_process=process::self();randstate=diagnostic_process.get_randstate();
                settle(1,lane);require(age==4999 && randstate==diagnostic_process.get_randstate(),
                    "advancing capacity HOLD changed age or RNG");
            end
            capacity_publish_tick(tick+1);
            mon.observe_capacity_resources(16'hff7f,16'b0);
            mon.publish_capacity_observation(tick);
            require(!memblock_sync_pkg::vector_capacity_full &&
                !held.lane_capacity_external_wait(lane,tick,rt,0),"empty-slot decoder still permits capacity HOLD");
            require(!held.lane_global_merge_external_wait(lane,tick) &&
                !held.lane_ordered_mab_external_wait(lane,tick),"capacity fixture leaked other WAIT path");
            capacity_boundary("empty slot must restore original5000",lane);
            `uvm_info("VEC_CAPACITY_WAIT_CASE",$sformatf("positive_lane%0d_second%0d PASS; software-only",lane,second),UVM_LOW)
        end
        for(int unsigned mode=0;mode<18;mode++) begin
            capacity_wait_fixture();
            case(mode)
                0:memblock_sync_pkg::vector_mshr_validity[7].valid=0;
                1:memblock_sync_pkg::vector_capacity_full=0;
                2:held.item_by_lane[0].dynamic_epoch++;
                3:memblock_sync_pkg::vector_capacity_reject[4].elem++;
                4:memblock_sync_pkg::vector_capacity_reject[4].generation++;
                5:rt.load_request_receipts.delete();
                6:memblock_sync_pkg::vector_external_a[3].mshr_generation++;
                7:memblock_sync_pkg::vector_capacity_waiting_grant[3]=0;
                8:begin records[3].phase=MEMBLOCK_EXTERNAL_DRIVEN;response_snapshot();end
                9:begin records[3].valid=0;response_snapshot();end
                10:begin provider.service_window.due_cycle=provider.service_window.service_cycle;end
                11:provider.service_window.raw_version++;
                12:memblock_sync_pkg::vector_ordered_internal_wait[0].valid=0;
                13:memblock_sync_pkg::vector_mshr_validity[7].line_addr=48'h80001000;
                14:begin records[3].reset_epoch++;response_snapshot();end
                15:memblock_sync_pkg::vector_diag_mshr_revoked[3]=1;
                16:memblock_sync_pkg::vector_capacity_sample=1;
                17:begin rt.load_flow_completed[0]=8;rt.external_completed_count[0]=8;end
            endcase
            // 重发响应摘要会清旧timer；这些负例仍提供合法当前timer，隔离被测条件。
            if(mode==8 || mode==9 || mode==14) begin
                window='{valid:1,sample_seq:tick,raw_version:memblock_sync_pkg::vector_flow_observation_version,
                    reset_epoch:mem_access_base_sequence::l2_response_reset_epoch,
                    owner_generation:mem_access_base_sequence::dcache_owner_generation,service_cycle:80,due_cycle:1080};
                provider.publish_service_window(this,window);
            end
            // 软件负例先拆开读取各分支；下方driver仍重新建立并消费本拍资格。
            probe_progress=held.dispatch_lane_blocker_progress(0,1,tick);
            probe_capacity=held.lane_capacity_external_wait(0,tick,rt,0);
            probe_global=held.lane_global_merge_external_wait(0,tick);
            probe_mab=held.lane_ordered_mab_external_wait(0,tick);
            probe_wait=held.dispatch_lane_blocker_external_wait(0,tick);
            `uvm_info("VEC_CAPACITY_PROBE",$sformatf("case=%s tick=%0d full=%0b progress=%0b capacity=%0b global=%0b mab=%0b wait=%0b age=%0d",cases[mode],tick,memblock_sync_pkg::vector_capacity_full,probe_progress,probe_capacity,probe_global,probe_mab,probe_wait,age),UVM_LOW)
            require(!probe_wait,"invalid capacity input retained WAIT");
            expect_boundary({"capacity negative ",cases[mode]});
            `uvm_info("VEC_CAPACITY_WAIT_CASE",$sformatf("%s PASS; software-only",cases[mode]),UVM_LOW)
        end
        for(int unsigned unrelated=0;unrelated<3;unrelated++) begin
            capacity_wait_fixture();bad='x;
            case(unrelated)
                0:bad.valid=0;
                1:begin bad.valid=1;bad.fire=0;end
                2:begin bad.valid=1;bad.isvec=0;end
            endcase
            mon.observe_capacity_reject(bad);age=4999;settle();
            require(age==4999 && mon.capacity_current[4].valid,
                "unrelated inactive/scalar unknown payload revoked capacity");
        end
        capacity_wait_fixture();bad='x;bad.valid=1;
        mon.observe_capacity_reject(bad);
        require(!mon.capacity_current[4].valid && !memblock_sync_pkg::vector_capacity_reject[4].valid,
            "unknown s2 retained capacity receipt");expect_boundary("unknown s2 bypassed5000");
        `uvm_info("VEC_CAPACITY_WAIT_CASE","unknown_s2 PASS; software-only",UVM_LOW)
    endtask
    function void capacity_macro_fixture(input int unsigned current=0,input bit second_element=0,
        input int unsigned lane=0);
        memblock_sync_pkg::vector_capacity_pipe_sample_t pipe_sample;
        memblock_sync_pkg::vector_external_a_t empty_a;
        memblock_sync_pkg::dispatch_raw_vec_flow_t done;
        vector_merge_observer_pkg::vector_merge_observer_monitor::vector_ordered_element_sample_t elements[2];
        vector_merge_observer_pkg::vector_merge_observer_monitor::ordered_internal_sample_t inside_sample;
        memblock_vector_service_window_t window;
        // 原宏夹具的mab=1仅关闭人工普通MISS生成；这里独立提供真实格式的普通请求输入。
        macro_fixture(current,2,0,1,lane);rt=data.vec_runtime_table[0];
        given_request(allocation,64'h80001000,0,0,15);
        given_request(allocation,64'h80001008,1,0,15);
        flow=allocation;flow.allocation=0;flow.sample_seq=12;flow.mask=15;flow.vaddr=64'h80001000;
        provider=new();data.vector_external_provider=provider;
        foreach(records[i]) records[i]='0;
        if(second_element) begin
            done=flow;done.sample_seq=12;send_raw(done);
            require(rt.external_key_count[current]==1 && rt.external_completed_count[current]==1,
                "capacity second-element fixture requires completed first element");
        end
        mon.captured_ordered_wait='0;foreach(captured[i]) captured[i]='0;
        foreach(elements[i]) elements[i]='0;
        elements[lane].valid=1;elements[lane].ready=1;elements[lane].inst_type=3;
        elements[lane].rob_flag=allocation.rob_flag;elements[lane].rob_value=allocation.rob_value;
        elements[lane].pdest=allocation.pdest;elements[lane].slot=4;
        elements[lane].elem_idx=second_element?1:0;elements[lane].elem_inside=0;
        elements[lane].vaddr=second_element?64'h80001008:64'h80001000;elements[lane].mask=15;
        mon.observe_vector_ordered_element(elements);
        empty_a='0;mon.publish_external_dependencies(13,empty_a);
        mon.publish_vector_ordered_receipt_history(13);
        inside_sample='0;inside_sample.allocated=1;inside_sample.buffer_ready=0;
        inside_sample.inst_type=3;inside_sample.stop_state=2;inside_sample.slot=4;
        inside_sample.rob_flag=allocation.rob_flag;inside_sample.rob_value=allocation.rob_value;
        inside_sample.pdest=allocation.pdest;inside_sample.uop_idx=7'(current);
        mon.decode_ordered_internal_wait(inside_sample,0,mon.captured_ordered_internal_wait[lane]);
        mon.captured_ordered_internal_wait[1-lane]='0;
        for(int unsigned i=0;i<16;i++) mon.observe_external_mshr(i,0,0,0,0,0,0);
        for(int unsigned i=0;i<16;i++)
            mon.observe_external_mshr(i,0,1,0,1,48'h80008000+48'(i)*64,48'h80008000+48'(i)*64);
        mon.publish_external_dependencies(14,empty_a);
        for(int unsigned i=0;i<16;i++) mon.new_mshr_mask[i]=0;
        memblock_sync_pkg::vector_external_a[3]='{valid:1,source:3,line_addr:48'h800080c0,
            accept_sample:15,mshr_generation:mon.mshr_owner[3].generation,mshr_allocation_sample:14,
            raw_version:memblock_sync_pkg::vector_flow_observation_version};
        records[3]='{valid:1,phase:MEMBLOCK_EXTERNAL_QUEUED,source:3,line_addr:48'h800080c0,
            accept_sample:15,token:2200,source_generation:1,
            reset_epoch:mem_access_base_sequence::l2_response_reset_epoch,
            owner_generation:mem_access_base_sequence::dcache_owner_generation};
        mon.observe_capacity_resources(16'hffff,16'b0);
        pipe_sample='0;pipe_sample.valid=1;pipe_sample.fire=1;pipe_sample.isvec=1;
        pipe_sample.rob_flag=allocation.rob_flag;pipe_sample.rob_value=allocation.rob_value;
        pipe_sample.pdest=allocation.pdest;pipe_sample.slot=4;pipe_sample.elem=second_element?1:0;
        pipe_sample.inside_idx=0;pipe_sample.vaddr=elements[lane].vaddr;pipe_sample.paddr=48'(elements[lane].vaddr);
        pipe_sample.mask=15;pipe_sample.offset=0;pipe_sample.aligned_type=0;
        pipe_sample.cache_valid=1;pipe_sample.real_miss=1;pipe_sample.no_mshr=1;
        mon.observe_capacity_reject(pipe_sample);
        memblock_sync_pkg::dut_sample_seq=16;publish_group(16);
        mon.publish_vector_ordered_receipt_history(16);
        mon.publish_ordered_internal_wait(mon.captured_ordered_internal_wait,16);
        mon.publish_capacity_observation(16);mon.finish_external_publication(16);
        memblock_sync_pkg::record_normal_wait_freeze();response_snapshot();
        window='{valid:1,sample_seq:16,raw_version:memblock_sync_pkg::vector_flow_observation_version,
            reset_epoch:mem_access_base_sequence::l2_response_reset_epoch,
            owner_generation:mem_access_base_sequence::dcache_owner_generation,service_cycle:80,due_cycle:1080};
        provider.publish_service_window(this,window);
        require(mon.capacity_current[4].valid && memblock_sync_pkg::vector_capacity_full,
            "capacity decoder rejected legal software input");
        void'(watchdog.observe_oldest_macro_progress());watchdog.idle_count=5999;
    endfunction
    // 人工事件软件专项：通过真实宏结算核容量HOLD，不能据此声称DUT执行通过。
    task test_macro_capacity_wait();
        process self_process;
        string rng;
        int unsigned before_errors;
        main_control_transaction tr;
        memblock_lq_map_key_t owner_key;
        for(int unsigned lane=0;lane<2;lane++)
            for(int unsigned current=0;current<2;current++)
                for(int unsigned second=0;second<2;second++) begin
                    capacity_macro_fixture(current,second!=0,lane);
                    require(!watchdog.occupied[0] && !watchdog.occupied[1] &&
                        !memblock_sync_pkg::vector_lane_blocker[lane].valid,
                        "macro capacity positive unexpectedly needs held");
                    require(watchdog.ordered_oldest_external_wait_expected() &&
                        watchdog.ordered_oldest_external_wait_expected(1),
                        "same exact stop2 capacity must prove default and physical owner");
                    require(!watchdog.lane_capacity_external_wait(lane,tick,rt,current),
                        "lane default accepted absent blocker");
                    for(int unsigned at_sample=17;at_sample<6020;at_sample++) begin
                        capacity_publish_tick(at_sample);
                        self_process=process::self();rng=self_process.get_randstate();
                        watchdog.dispatch_sample_complete();watchdog.dispatch_finish_sample_diagnostic();
                        require(watchdog.idle_count==5999 && progress_errors.count==0 &&
                            rng==self_process.get_randstate(),"macro capacity HOLD changed age/errors/RNG");
                    end
                    require(rt.external_key_count[current]==second && rt.external_completed_count[current]==second &&
                        rt.written_back_count==current && rt.released_count==current*rt.range_size,
                        "macro capacity manufactured MISS/WB/resource progress");
                    mon.observe_capacity_resources(16'hff7f,0);
                    require(!watchdog.ordered_oldest_external_wait_expected(),"empty capacity retained macro HOLD");
                    macro_boundary("capacity revoked did not restore original6000");
                    `uvm_info("VEC_MACRO_CAPACITY_CASE",$sformatf("positive_lane%0d_data%0d_second%0d PASS; software-only",lane,current,second),UVM_LOW)
                end
        for(int unsigned mode=0;mode<35;mode++) begin
            capacity_macro_fixture(mode==3 || mode==4 ? 1 : 0);
            tr=data.get_main_transaction(0);owner_key=rob_order_util::lq_to_map_key(ctrl.lq_deq_ptr);
            case(mode)
                0:data.dispatch_progress.terminal_done_uid=1;
                1:ctrl.lq_deq_ptr.value++;
                2:data.vec_range_owner_by_lq[owner_key].dynamic_epoch++;
                3:rt.uop[0].written_back=0;
                4:rt.uop[0].released_mask=0;
                5:rt.uop[1].fire_count=1;
                6:rt.uop[0].fire_count=0;
                7:rt.uop[0].send_reserved=1;
                8:rt.load_flow_allocation[0].allocation.rob_value++;
                9:rt.load_flow_allocation[0].allocation.pdest++;
                10:rt.load_flow_allocation[0].allocation.flow_budget++;
                11:rt.fault_count=1;
                12:data.get_status(0).redirect_pending=1;
                13:data.global_stop_prepare_requested=1;
                14:data.global_stop_requested=1;
                15:data.flush_in_progress=1;
                16:memblock_sync_pkg::vector_capacity_full=0;
                17:rt.load_request_receipts.delete();
                18:memblock_sync_pkg::vector_capacity_reject[4].generation++;
                19:memblock_sync_pkg::vector_ordered_internal_wait[0].valid=0;
                20:provider.service_window.valid=0;
                21:memblock_sync_pkg::vector_ordered_element_by_slot[0][4].elem_idx++;
                22:records[3].phase=MEMBLOCK_EXTERNAL_DRIVEN;
                23:memblock_sync_pkg::vector_mshr_validity[3].generation++;
                24:rt.load_flow_budget_valid[0]=0;
                25:begin rt.load_flow_completed[0]=2;rt.external_completed_count[0]=2;end
                26:rt.external_diagnostic_invalid[0]=1;
                27:rt.load_flow_allocation[0].dynamic_epoch++;
                28:rt.external_key_count[0]=1;
                29:rt.load_flow_allocation=new[1](rt.load_flow_allocation);
                30:tr.vec_table=null;
                31:rt.load_flow_budget_valid=new[1](rt.load_flow_budget_valid);
                32:memblock_sync_pkg::vector_diag_freeze_valid=0;
                33:data.get_status(0).exception_pending=1;
                34:memblock_sync_pkg::vector_external_a[3].valid=0;
            endcase
            if(mode==22) begin
                // 更新响应摘要会清窗口，重新发布原合法窗口以隔离DRIVEN条件。
                begin memblock_vector_service_window_t saved; saved=provider.service_window;
                    response_snapshot();provider.publish_service_window(this,saved);end
            end
            require(!watchdog.ordered_oldest_external_wait_expected(),
                $sformatf("macro capacity invalid mode%0d retained HOLD",mode));
            // 人工损坏数组/主表只核新入口安全拒绝；原其它诊断不承诺处理非法软件对象。
            if(mode!=29 && mode!=30 && mode!=31) begin
                void'(watchdog.observe_oldest_macro_progress());
                before_errors=progress_errors.count;
                macro_boundary($sformatf("macro capacity invalid mode%0d bypassed6000",mode));
                require(progress_errors.count==before_errors+1,"macro capacity error count mismatch");
            end
            `uvm_info("VEC_MACRO_CAPACITY_CASE",$sformatf("reject_%0d PASS; software-only",mode),UVM_LOW)
        end
    endtask
    // 软件输入独立给定两元素地址/宽度，走原observer/adapter；只模拟新末元素阶段。
    function void tail_capacity_fixture(input int unsigned lane=0);
        main_control_transaction tr;
        memblock_sync_pkg::dispatch_raw_vec_flow_t done;
        memblock_sync_pkg::vector_capacity_pipe_sample_t reject_input;
        vector_merge_observer_pkg::vector_merge_observer_monitor::vector_ordered_element_sample_t elements[2];
        capacity_macro_fixture(0,0,lane);tr=data.get_main_transaction(0);
        tr.src_0=64'h80001000;tr.vec_table.static_cfg.vl=2;
        tr.vec_table.uop[0].indexedSrc1='0;
        tr.vec_table.uop[0].indexedSrc1[32+:32]=8;
        rt.clear_load_request_receipts(0);
        given_request(allocation,64'h80001000,0,0,16'h000f,0,2);
        given_request(allocation,64'h80001008,1,1,16'h0f00,0,2);
        done=allocation;done.allocation=0;done.sample_seq=12;done.vaddr=64'h80001000;
        done.mask=15;done.aligned_type=2;send_raw(done);
        foreach(elements[i]) elements[i]='0;
        elements[lane].valid=1;elements[lane].ready=1;elements[lane].inst_type=3;
        elements[lane].rob_flag=allocation.rob_flag;elements[lane].rob_value=allocation.rob_value;
        elements[lane].slot=4;elements[lane].pdest=allocation.pdest;
        elements[lane].elem_idx=1;elements[lane].elem_inside=1;
        elements[lane].vaddr=64'h80001008;elements[lane].mask=16'h0f00;
        mon.observe_vector_ordered_element(elements);
        mon.captured_ordered_internal_wait[lane]='0;captured[lane]='0;
        mon.captured_ordered_wait='0;
        reject_input='0;reject_input.valid=1;reject_input.fire=1;reject_input.isvec=1;
        reject_input.rob_flag=allocation.rob_flag;reject_input.rob_value=allocation.rob_value;
        reject_input.slot=4;reject_input.pdest=allocation.pdest;reject_input.elem=1;reject_input.inside_idx=1;
        reject_input.vaddr=64'h80001008;reject_input.paddr=48'h80001008;
        reject_input.mask=16'h0f00;reject_input.aligned_type=2;
        reject_input.cache_valid=1;reject_input.real_miss=1;reject_input.no_mshr=1;
        mon.observe_capacity_reject(reject_input);capacity_publish_tick(17);
        require(rt.load_flow_budget[0]==2 && rt.load_flow_completed[0]==1,"tail independent completion budget");
    endfunction
    task test_tail_capacity_and_handoff();
        main_control_transaction tr;
        memblock_vec_issue_item_t item;
        memblock_sync_pkg::dispatch_raw_vec_flow_t done;
        string key;
        for(int unsigned lane=0;lane<2;lane++) begin
            tail_capacity_fixture(lane);
            require(watchdog.ordered_oldest_external_wait_expected(),"tail full proof rejected");
            require(watchdog.ordered_oldest_external_wait_expected(1),"physical owner tail proof rejected");
            void'(watchdog.observe_oldest_macro_progress());watchdog.idle_count=5999;
            for(int unsigned t=18;t<6021;t++) begin
                capacity_publish_tick(t);watchdog.dispatch_sample_complete();
                require(watchdog.idle_count==5999,"tail HOLD reset/incremented macro age");
            end
            require(rt.load_flow_completed[0]==1 && rt.written_back_count==0 && rt.released_count==0,
                "tail HOLD changed execution/resource facts");
            `uvm_info("VEC_TAIL_HANDOFF_CASE",$sformatf("tail_positive_lane%0d PASS; software-only",lane),UVM_LOW)
        end
        for(int unsigned mode=0;mode<16;mode++) begin
            tail_capacity_fixture(mode%2);tr=data.get_main_transaction(0);
            case(mode)
                0:memblock_sync_pkg::vector_capacity_reject[4].elem=0;
                1:rt.external_dependencies.delete();
                2:begin tr.vec_table.static_cfg.vm=0;tr.vec_table.static_cfg.src_mask[0]=0;end
                3:tr.vec_table.uop[0].indexedSrc1[32+:32]=16;
                4:rt.load_request_receipts.delete();
                5:memblock_sync_pkg::vector_capacity_reject[4].inside_idx=0;
                6:memblock_sync_pkg::vector_ordered_element_by_slot[mode%2][4].valid=0;
                7:rt.load_flow_allocation[0].allocation.generation++;
                8:mon.observe_capacity_resources(16'hfffe,0);
                9:records[3].phase=MEMBLOCK_EXTERNAL_DRIVEN;
                10:provider.service_window.valid=0;
                11:rt.load_flow_budget[0]=3;
                12:tr.vec_table.static_cfg.vstart=1;
                13:rt.load_flow_completed[0]=0;
                14:data.flush_in_progress=1;
                15:memblock_sync_pkg::vector_flow_observation_version++;
            endcase
            if(mode==9) begin
                begin memblock_vector_service_window_t saved; saved=provider.service_window;
                    response_snapshot();provider.publish_service_window(this,saved);end
            end
            require(!watchdog.ordered_oldest_external_wait_expected(),$sformatf("tail negative%0d accepted",mode));
            `uvm_info("VEC_TAIL_HANDOFF_CASE",$sformatf("tail_reject_%0d PASS; software-only",mode),UVM_LOW)
        end
        for(int unsigned lane=0;lane<2;lane++) for(int unsigned mode=0;mode<7;mode++) begin
            capacity_macro_fixture(0,0,lane);
            tr=data.get_main_transaction(1);item=data.vector_unordered_issue_q[$];
            require(item.uid==1 && data.reserve_vector_issue(item,lane,ctrl.lq_deq_ptr,1),"handoff held reserve");
            watchdog.item_by_lane[lane]=item;watchdog.occupied[lane]=1;watchdog.memblock_dispatch_ready_timeout=5000;
            mon.decode_lane_blocker(sample,0,captured[lane]);
            mon.captured_ordered_wait=2'b1<<lane;capacity_publish_tick(16);
            require(!watchdog.dispatch_lane_blocker_progress(lane,1,16),"handoff first baseline rewarded");
            require(watchdog.lane_progress_baseline[lane].valid,"handoff baseline not established");
            done=flow;done.sample_seq=17;send_raw(done);
            captured[lane]='0;mon.captured_ordered_wait='0;mon.captured_ordered_internal_wait[lane]='0;
            capacity_publish_tick(17);
            case(mode)
                1:watchdog.item_by_lane[lane].replay_seq++;
                2:rt.load_flow_allocation[0].dynamic_epoch++;
                3:rt.load_flow_allocation[0].allocation.generation++;
                4:rt.last_completed_load_flow[0].sample_seq=15;
                5:data.flush_in_progress=1;
                6:ctrl.lq_deq_ptr.value++;
            endcase
            age=4998;drv.settle_dispatch_lane_wait(watchdog,lane,1,17,age,0);
            require(age==(mode==0?0:4999),$sformatf("handoff mode%0d lane%0d age%0d",mode,lane,age));
            require(!watchdog.dispatch_lane_blocker_progress(lane,1,17),"handoff repeated FLOW reclaimed");
            `uvm_info("VEC_TAIL_HANDOFF_CASE",$sformatf("handoff_lane%0d_mode%0d PASS; software-only",lane,mode),UVM_LOW)
        end
    endtask
    // 抽象职责：用正式保留/decoder路径切换，检查同一逻辑键消费额度不会因新held或物理MSHR换代复活。
    // 两个控制变体最终提供同样的新鲜合法内部A；只允许未消费过该逻辑键的变体获得进展。
    task test_global_internal_a_path_events();
        memblock_vec_issue_item_t old_item,new_item;
        memblock_sync_pkg::dispatch_raw_vec_flow_t raw;
        string keys[$],key;
        int unsigned count3,count5,renewals;
        bit expected,progress;
        for(int unsigned consumed=0;consumed<2;consumed++) begin
            global_head_progress_fixture();
            require(!watchdog.dispatch_lane_blocker_progress(0,1,15),"path initial global baseline");
            global_internal_a_publish(18);
            if(consumed) require(watchdog.dispatch_lane_blocker_progress(0,1,18),"path initial A not consumed");
            keys.delete();
            foreach(rt.external_dependencies[k]) if(rt.external_dependencies[k].has_miss &&
                rt.external_dependencies[k].miss.mshr_id==3) keys.push_back(k);
            require(keys.size()>=2,"path needs shared source3 keys");
            // 保留旧owner/runtime，释放旧held，再正式reserve另一年轻宏。
            old_item=watchdog.item_by_lane[0];data.release_vector_send_reservation(old_item);
            watchdog.occupied[0]=0;void'(install(2));route_members(2);data.main_table_ready=0;
            new_item=data.vector_unordered_issue_q[$];
            require(new_item.uid==2 && data.reserve_vector_issue(new_item,0,ctrl.lq_deq_ptr,1),"path replacement reservation");
            watchdog.item_by_lane[0]=new_item;watchdog.occupied[0]=1;
            // 同lane split buffer的正式local阻塞输入；global阈值来源明确撤销。
            pressure_capture[0]='0;sample='0;sample.allocated=1;sample.pipe_valid=1;
            sample.rob_flag=rt.rob_key.flag;sample.rob_value=rt.rob_key.value;
            sample.pdest=rt.load_flow_allocation[0].allocation.pdest;sample.slot=4;sample.uop_idx=0;
            sample.held_valid=1;sample.held_rob_value=2;
            mon.decode_lane_blocker(sample,0,captured[0]);mon.captured_ordered_wait[0]=1;
            require(captured[0].valid,"path local decoder rejected input");
            global_head_progress_publish(19);
            require(!watchdog.dispatch_lane_blocker_progress(0,1,19) &&
                watchdog.lane_progress_baseline[0].valid && !watchdog.lane_global_progress_baseline[0].valid,
                "path local transition did not establish local-only baseline");
            foreach(keys[i]) require(rt.external_dependencies[keys[i]].lane_internal_a_progress_consumed[0]==consumed,
                "local transition cleared/created internal A quota");
            // 回到global，只有新held基线，无额外进展。
            captured[0]='0;mon.captured_ordered_wait[0]=0;
            pressure_sample.held_rob_value=2;pressure_sample.held_uop_idx=new_item.vuopIdx;
            pressure_sample.held_fuop=data.get_main_transaction(2).fuOpType;
            mon.decode_lane_merge_pressure(pressure_sample,0,pressure_capture[0]);
            require(pressure_capture[0].valid,"path global return decoder");
            global_head_progress_publish(20);
            require(!watchdog.dispatch_lane_blocker_progress(0,1,20) &&
                watchdog.lane_global_progress_baseline[0].valid && !watchdog.lane_progress_baseline[0].valid,
                "path global return borrowed historical receipt");
            // 正式observer新MSHR分配，全部共享MISS经adapter刷新而保留逻辑键额度。
            mon.mshr_generation[3]=mon.mshr_owner[3].generation;
            mon.observe_external_mshr(3,0,1,0,1,48'h80001000,48'h80001000);
            global_head_progress_publish(21);
            foreach(keys[i]) begin
                raw=rt.external_dependencies[keys[i]].miss;raw.sample_seq=21;
                raw.mshr_generation=mon.mshr_owner[3].generation;raw.mshr_allocation_sample=21;
                send_raw(raw);
            end
            global_head_progress_publish(21);
            // 新一轮采集先清瞬时分配标志；同代allocation_sample保持21。
            mon.new_mshr_mask='0;
            global_internal_a_publish(22);
            require(memblock_sync_pkg::vector_internal_a[3].valid &&
                memblock_sync_pkg::vector_internal_a[3].accept_sample==22 &&
                memblock_sync_pkg::vector_internal_a[3].mshr_allocation_sample==21,
                "path fresh physical receipt absent");
            foreach(keys[i]) require(rt.external_dependencies[keys[i]].lane_internal_a_progress_consumed[0]==consumed,
                "path physical refresh cleared/created quota");
            renewals=watchdog.lane_global_blocker_renewals[0];progress=watchdog.dispatch_lane_blocker_progress(0,1,22);
            require(progress==!consumed && watchdog.lane_global_blocker_renewals[0]==renewals+int'(!consumed),
                "path fresh A either revived consumed quota or blocked valid control");
            foreach(keys[i]) require(rt.external_dependencies[keys[i]].lane_internal_a_progress_consumed[0],
                "path valid shared quota not persistent/atomic");
            require(!watchdog.dispatch_lane_blocker_progress(0,1,22),"path receipt reused");
            `uvm_info("VEC_GLOBAL_INTERNAL_A_CONTRACT_CASE",$sformatf("path_consumed%0d PASS; software-only",consumed),UVM_LOW)
        end
        // 一个owner内两组独立物理握手：坏组不得阻挡好组，合法组只能在原fresh<=1窗口消费。
        for(int unsigned mode=0;mode<4;mode++) begin
            global_head_progress_fixture();
            require(!watchdog.dispatch_lane_blocker_progress(0,1,15),"events initial baseline");
            global_internal_a_publish(18);global_internal_a_publish(18,1,5,48'h80001040);
            require(memblock_sync_pkg::vector_internal_a[3].valid && memblock_sync_pkg::vector_internal_a[5].valid,
                "two physical events not published");
            if(mode==0) begin
                key=rt.last_handled_miss_key[0];
                rt.load_request_receipts.delete(rt.load_request_key(rt.external_dependencies[key].miss));
            end
            age=4999;renewals=watchdog.lane_global_blocker_renewals[0];settle(1,0);
            require(age==0 && watchdog.lane_global_blocker_renewals[0]==renewals+1,"independent first event lost");
            count3=0;count5=0;
            foreach(rt.external_dependencies[k]) if(rt.external_dependencies[k].lane_internal_a_progress_consumed[0]) begin
                if(rt.external_dependencies[k].miss.mshr_id==3) count3++;
                if(rt.external_dependencies[k].miss.mshr_id==5) count5++;
            end
            require((count3>0) != (count5>0),"one driver query consumed two distinct physical events");
            if(mode==0) require(count3==0 && count5>0,"bad group blocked good group or partially committed");
            if(mode>=2) global_head_progress_publish(mode==2 ? 19 : 20);
            expected=(mode!=0 && mode!=3);age=4999;
            if(!expected) errors.expected=1;
            settle(1,0);
            require(age==(expected ? 0 : 5000) && errors.expected==0,
                "event second fresh/expired/shared-invalid boundary wrong");
            foreach(rt.external_dependencies[k]) if(rt.external_dependencies[k].has_miss &&
                (rt.external_dependencies[k].miss.mshr_id==3 || rt.external_dependencies[k].miss.mshr_id==5)) begin
                if(expected) require(rt.external_dependencies[k].lane_internal_a_progress_consumed[0],"good event key missed atomic consumption");
                else require(rt.external_dependencies[k].lane_internal_a_progress_consumed[0]==
                    (rt.external_dependencies[k].miss.mshr_id==3 ? count3>0 : count5>0),"bad/expired event acquired delayed credit");
            end
            require(!watchdog.dispatch_lane_blocker_progress(0,1,tick),"events left repeated credit");
            `uvm_info("VEC_GLOBAL_INTERNAL_A_CONTRACT_CASE",$sformatf("events_mode%0d PASS; software-only",mode),UVM_LOW)
        end
    endtask
    // 软件输入独立构造head发出lane和年轻held lane；只交正式decoder与driver结算。
    function void global_stop2_capacity_fixture(input int unsigned head_lane,input int unsigned held_lane);
        main_control_transaction tr;
        memblock_vec_issue_item_t item;
        capacity_macro_fixture(0,0,head_lane);
        tr=data.get_main_transaction(1);item=data.vector_unordered_issue_q[$];
        require(item.uid==1 && data.reserve_vector_issue(item,held_lane,ctrl.lq_deq_ptr,1),"global capacity reservation");
        watchdog.item_by_lane[held_lane]=item;watchdog.occupied[held_lane]=1;
        watchdog.memblock_dispatch_ready_timeout=5000;held=watchdog;
        pressure_sample='0;pressure_sample.pipe_ready=1;pressure_sample.threshold_valid=1;
        pressure_sample.head_rob_flag=rt.rob_key.flag;pressure_sample.head_rob_value=rt.rob_key.value;
        pressure_sample.held_valid=1;pressure_sample.held_rob_value=1;
        pressure_sample.held_uop_idx=item.vuopIdx;pressure_sample.held_fuop=tr.fuOpType;
        foreach(pressure_capture[i]) pressure_capture[i]='0;
        mon.decode_lane_merge_pressure(pressure_sample,0,pressure_capture[held_lane]);
        require(pressure_capture[held_lane].valid,"global capacity decoder");
        mon.publish_lane_merge_pressure(pressure_capture,tick);
        require(rt.load_flow_budget[0]==2 && rt.load_flow_completed[0]==0 &&
            rt.external_key_count[0]==0 && !memblock_sync_pkg::vector_lane_blocker[held_lane].valid,
            "global capacity non-tail input");
        void'(watchdog.dispatch_lane_blocker_progress(held_lane,1,tick));age=4999;
    endfunction
    // 抽象职责：构造同lane occupied ordered stop2、空pipeline/skid与younger held软件夹具，
    // 只走正式decoder；不驱动DUT，也不把软件PASS当作真实RTL完成证据。
    function void internal_stop2_pressure_fixture(input int unsigned lane,input bit with_miss=0);
        main_control_transaction tr;
        memblock_vec_issue_item_t item;
        if(with_miss) begin
            memblock_sync_pkg::vector_diag_mshr_revoked='0;
            macro_fixture(0,2,0,0,lane);
            foreach(records[i]) records[i]='0;
            foreach(captured[i]) captured[i]='0;
            mon.captured_ordered_wait='0;
            memblock_sync_pkg::vector_external_a[3]='0;
            memblock_sync_pkg::vector_internal_a[3]='0;
            require(rt.external_key_count[0]==2 && rt.external_dependencies.num()==2,
                "stop2 requires two formal MISS keys on the same MSHR");
        end else capacity_macro_fixture(0,0,lane);
        tr=data.get_main_transaction(1);item=data.vector_unordered_issue_q[$];
        require(item.uid==1 && data.reserve_vector_issue(item,lane,ctrl.lq_deq_ptr,1),
            "internal ordered pressure reservation");
        watchdog.item_by_lane[lane]=item;watchdog.occupied[lane]=1;
        watchdog.memblock_dispatch_ready_timeout=5000;held=watchdog;
        require(mon.slot_valid[4] && mon.slot_owner[4].rob_flag==rt.rob_key.flag &&
            mon.slot_owner[4].rob_value==rt.rob_key.value &&
            mon.slot_owner[4].uop_idx==0 &&
            mon.slot_owner[4].pdest==rt.load_flow_allocation[0].allocation.pdest,
            "internal pressure fixture owner mismatch");
        memblock_sync_pkg::vector_diag_merge_revoked='0;
        memblock_sync_pkg::vector_lane_merge_pressure[0]='0;
        memblock_sync_pkg::vector_lane_merge_pressure[1]='0;
        memblock_sync_pkg::vector_lane_internal_merge_pressure[0]='0;
        memblock_sync_pkg::vector_lane_internal_merge_pressure[1]='0;
        foreach(pressure_capture[i]) pressure_capture[i]='0;
        foreach(internal_pressure_capture[i]) internal_pressure_capture[i]='0;
        pressure_sample='0;
        pressure_sample.buffer_allocated=1;pressure_sample.buffer_ready=0;
        pressure_sample.buffer_rob_flag=rt.rob_key.flag;
        pressure_sample.buffer_rob_value=rt.rob_key.value;
        pressure_sample.buffer_pdest=rt.load_flow_allocation[0].allocation.pdest;
        pressure_sample.buffer_uop_idx=0;pressure_sample.buffer_slot=4;
        pressure_sample.buffer_inst_type=3;pressure_sample.buffer_stop_state=2;
        pressure_sample.pipe_ready=1;pressure_sample.pipe_valid=0;
        pressure_sample.skid_empty=1;pressure_sample.skid_input_valid=0;
        pressure_sample.threshold_valid=1;
        pressure_sample.head_rob_flag=rt.rob_key.flag;
        pressure_sample.head_rob_value=rt.rob_key.value;
        pressure_sample.head_uop_idx=0;
        pressure_sample.held_valid=1;pressure_sample.held_ready=0;
        pressure_sample.held_rob_flag=0;pressure_sample.held_rob_value=1;
        pressure_sample.held_uop_idx=item.vuopIdx;pressure_sample.held_fuop=tr.fuOpType;
        mon.decode_lane_merge_pressure(pressure_sample,0,pressure_capture[lane]);
        require(!pressure_capture[lane].valid,
            "occupied split accepted global pressure in internal fixture");
        mon.decode_lane_internal_merge_pressure(pressure_sample,0,0,internal_pressure_capture[lane]);
        require(internal_pressure_capture[lane].valid,
            "strict internal ordered pressure rejected legal fixture");
    endfunction
    // 抽象职责：构造同lane ordered stop2、skid满且被splitBuffer挡住、pipeline空的软件夹具，
    // 只走正式decoder；不驱动DUT，也不把软件PASS当作真实RTL完成证据。
    function void internal_stop2_skid_blocked_fixture(input int unsigned lane);
        main_control_transaction tr;
        memblock_vec_issue_item_t item;
        capacity_macro_fixture(0,0,lane);
        rt=data.vec_runtime_table[0];
        tr=install(2,MEMBLOCK_VEC_FORM_NORMAL,0,1,8);
        route_members(2);data.main_table_ready=0;
        item=data.vector_unordered_issue_q[$];
        require(item.uid==2 && data.reserve_vector_issue(item,lane,ctrl.lq_deq_ptr,1),
            "skid blocked ordered pressure reservation");
        watchdog.item_by_lane[lane]=item;watchdog.occupied[lane]=1;
        watchdog.memblock_dispatch_ready_timeout=5000;held=watchdog;
        require(mon.slot_valid[4] && mon.slot_owner[4].rob_flag==rt.rob_key.flag &&
            mon.slot_owner[4].rob_value==rt.rob_key.value &&
            mon.slot_owner[4].uop_idx==0 &&
            mon.slot_owner[4].pdest==rt.load_flow_allocation[0].allocation.pdest,
            "skid blocked pressure fixture owner mismatch");
        memblock_sync_pkg::vector_diag_merge_revoked='0;
        memblock_sync_pkg::vector_lane_merge_pressure[0]='0;
        memblock_sync_pkg::vector_lane_merge_pressure[1]='0;
        memblock_sync_pkg::vector_lane_internal_merge_pressure[0]='0;
        memblock_sync_pkg::vector_lane_internal_merge_pressure[1]='0;
        foreach(pressure_capture[i]) pressure_capture[i]='0;
        foreach(internal_pressure_capture[i]) internal_pressure_capture[i]='0;
        pressure_sample='0;
        pressure_sample.buffer_allocated=1;pressure_sample.buffer_ready=0;
        pressure_sample.buffer_rob_flag=rt.rob_key.flag;
        pressure_sample.buffer_rob_value=rt.rob_key.value;
        pressure_sample.buffer_pdest=rt.load_flow_allocation[0].allocation.pdest;
        pressure_sample.buffer_uop_idx=0;pressure_sample.buffer_slot=4;
        pressure_sample.buffer_inst_type=3;pressure_sample.buffer_stop_state=2;
        pressure_sample.pipe_ready=1;pressure_sample.pipe_valid=0;
        pressure_sample.skid_empty=0;pressure_sample.skid_input_valid=0;
        pressure_sample.skid_rob_flag=0;pressure_sample.skid_rob_value=1;
        pressure_sample.skid_uop_idx=0;
        pressure_sample.threshold_valid=1;
        pressure_sample.head_rob_flag=rt.rob_key.flag;
        pressure_sample.head_rob_value=rt.rob_key.value;
        pressure_sample.head_uop_idx=0;
        pressure_sample.held_valid=1;pressure_sample.held_ready=0;
        pressure_sample.held_rob_flag=0;pressure_sample.held_rob_value=2;
        pressure_sample.held_uop_idx=item.vuopIdx;pressure_sample.held_fuop=tr.fuOpType;
        mon.decode_lane_merge_pressure(pressure_sample,0,pressure_capture[lane]);
        require(!pressure_capture[lane].valid,
            "occupied split accepted global pressure in skid fixture");
        mon.decode_lane_internal_merge_pressure(pressure_sample,0,0,internal_pressure_capture[lane]);
        require(internal_pressure_capture[lane].valid &&
            internal_pressure_capture[lane].skid_blocked,
            "strict internal ordered pressure rejected skid fixture");
    endfunction
    // 抽象职责：正式decoder/publisher输入内部握手，保持global pressure与当前冻结样本。
    function void global_internal_a_publish(input longint unsigned at_sample=18,input bit handshake=1,
        input bit [5:0] source=3,input bit [47:0] address=48'h80001000);
        vector_merge_observer_pkg::vector_merge_observer_monitor::internal_a_sample_t stimulus;
        memblock_sync_pkg::vector_external_a_t decoded;
        stimulus='{valid:1,ready:handshake,opcode:6,source:source,address:address};
        mon.decode_internal_a_receipt(stimulus,decoded);
        global_head_progress_publish(at_sample);mon.publish_internal_a_receipt(decoded,at_sample);
        memblock_sync_pkg::record_normal_wait_freeze();
    endfunction
    // 软件夹具：保留正式observer/adapter/driver入口，只留下local合同允许的一个未完成访问。
    task local_internal_a_fixture(input int unsigned lane=0);
        string key,remove_keys[$];
        global_head_progress_fixture(lane,lane==1);
        key=rt.last_handled_miss_key[0];
        foreach(rt.external_dependencies[k]) if(k!=key && rt.external_dependencies[k].has_miss &&
            rt.external_dependencies[k].miss.mshr_id==3) remove_keys.push_back(k);
        foreach(remove_keys[i]) begin
            rt.external_key_count[rt.external_dependencies[remove_keys[i]].miss.uop_idx]--;
            rt.external_dependencies.delete(remove_keys[i]);
        end
        rt.is_ordered=1;
        // 此夹具模拟owner由指定lane接受；其余分配/request/MISS仍由正式入口建立。
        rt.uop[0].last_fire_lane=lane;
        foreach(pressure_capture[i]) pressure_capture[i]='0;
        sample='0;sample.allocated=1;sample.pipe_valid=1;sample.buffer_ready=0;
        sample.rob_value=rt.rob_key.value;sample.rob_flag=rt.rob_key.flag;
        sample.pdest=rt.load_flow_allocation[0].allocation.pdest;
        sample.slot=4;sample.uop_idx=0;sample.held_valid=1;sample.held_rob_value=1;
        mon.decode_lane_blocker(sample,0,captured[lane]);mon.captured_ordered_wait[lane]=1;
        require(captured[lane].valid,"local A decoder");
        global_head_progress_publish(16);
        require(!watchdog.dispatch_lane_blocker_progress(lane,1,16) &&
            watchdog.lane_progress_baseline[lane].valid && watchdog.lane_blocker_qualified[lane],
            "local A baseline must not progress");
        require(rt.external_dependencies[key].miss.sample_seq==15 &&
            rt.external_key_count[0]-rt.external_completed_count[0]==1,"local A historical single MISS");
        global_internal_a_publish(18);
    endtask
    // 抽象职责：检验新local内部A诊断合同；不计真实RTL通过信用。
    task test_local_internal_a_progress();
        string key,other_key,request_key,rng;
        memblock_vector_external_dependency_t dep,other_dep;
        memblock_sync_pkg::vector_external_a_t receipt;
        process caller;
        int unsigned completed,wb,released,before_caught;
        for(int unsigned lane=0;lane<2;lane++) begin
            local_internal_a_fixture(lane);key=rt.last_handled_miss_key[0];
            dep=rt.external_dependencies[key];dep.internal_a_progress_consumed=1;
            rt.external_dependencies[key]=dep;
            caller=process::self();rng=caller.get_randstate();completed=rt.completed_load_flow_count;
            wb=rt.written_back_count;released=rt.released_count;
            age=4999;settle(1,lane);
            require(age==0 && rt.external_dependencies[key].lane_internal_a_progress_consumed[lane] &&
                !rt.external_dependencies[key].lane_internal_a_progress_consumed[1-lane] &&
                rt.external_dependencies[key].internal_a_progress_consumed,"local A once/lane/macro quota");
            require(!watchdog.dispatch_lane_blocker_progress(lane,1,18),"local A duplicate progress");
            settle(1,lane);require(age==1,"local A repeated HOLD");
            require(rt.completed_load_flow_count==completed && rt.written_back_count==wb &&
                rt.released_count==released && caller.get_randstate()==rng &&
                !watchdog.dispatch_lane_blocker_external_wait(lane,18),"local A execution/RNG/WAIT side effect");
            age=4999;errors.expected=1;before_caught=errors.caught;settle(1,lane);
            require(age==5000 && errors.expected==0 && errors.caught==before_caught+1,"local A original5000");
            `uvm_info("VEC_LOCAL_INTERNAL_A_CASE",$sformatf("once_lane%0d PASS; software-only",lane),UVM_LOW)
        end
        for(int unsigned mode=0;mode<26;mode++) begin
            local_internal_a_fixture();key=rt.last_handled_miss_key[0];dep=rt.external_dependencies[key];
            receipt=memblock_sync_pkg::vector_internal_a[3];request_key=rt.load_request_key(dep.miss);
            case(mode)
                0:receipt.valid=0;
                1:receipt.source=5;
                2:receipt.line_addr+=64;
                3:receipt.mshr_generation++;
                4:receipt.mshr_allocation_sample++;
                5:receipt.raw_version++;
                6:receipt.accept_sample=16;
                7:receipt.accept_sample=19;
                8:global_head_progress_publish(20);
                9:dep.lane_internal_a_progress_consumed[0]=1;
                10:rt.load_request_receipts.delete(request_key);
                11:rt.load_request_receipts[request_key].vaddr++;
                12:dep.miss.generation++;
                13:memblock_sync_pkg::vector_mshr_validity[3].generation++;
                14:memblock_sync_pkg::vector_merge_validity[4].generation++;
                15:rt.dynamic_epoch++;
                16:data.flush_in_progress=1;
                17:rt.canceled=1;
                18:dep.miss.sample_seq=19;
                19:dep.miss.from_mab=1;
                20:rt.load_request_receipts[request_key].invalid_allocation=1;
                21:begin
                    // 首次见到A的同拍新建基线，不能借历史握手。
                    watchdog.lane_progress_baseline[0].valid=0;
                end
                22,23:begin
                    // 同物理事件的别名归其它DATA；坏raw/receipt也必须拒绝整组，不能隐藏。
                    other_dep=dep;other_dep.miss.uop_idx=1;other_dep.miss.vaddr+=16;
                    if(mode==23) begin other_dep.miss.observation_version++;other_dep.miss.request_sample++;end
                    other_key="local_a_shared_alias";rt.external_dependencies[other_key]=other_dep;
                    rt.external_key_count[1]++;
                end
                24:memblock_sync_pkg::vector_diag_mshr_revoked[3]=1;
                25:receipt.accept_sample=15;
            endcase
            rt.external_dependencies[key]=dep;memblock_sync_pkg::vector_internal_a[3]=receipt;
            expect_boundary($sformatf("local A rejected mode%0d bypassed5000",mode));
            require(rt.external_dependencies[key].lane_internal_a_progress_consumed==dep.lane_internal_a_progress_consumed,
                "local A rejection wrote quota");
            if(mode==22 || mode==23) require(rt.external_dependencies[other_key].lane_internal_a_progress_consumed==0,
                "local A shared alias partially consumed");
            `uvm_info("VEC_LOCAL_INTERNAL_A_CASE",$sformatf("reject_mode%0d PASS; software-only",mode),UVM_LOW)
        end
        // 同lane两个入口共用消费位；切换不能重复领取仍新鲜的同一A。
        for(int unsigned first_global=0;first_global<2;first_global++) begin
            local_internal_a_fixture();key=rt.last_handled_miss_key[0];
            rt.is_ordered=0;
            mon.decode_lane_merge_pressure(pressure_sample,0,pressure_capture[0]);
            global_head_progress_publish(16);
            require(!watchdog.lane_global_merge_blocker_progress(0,1,16),"local A cross global baseline");
            global_internal_a_publish(18);
            // 正式parent每拍先刷新local资格；直接分支测试也须执行同一维护调用。
            require(!watchdog.lane_local_blocker_progress(0,1,18),"cross local qualification refresh");
            if(first_global) begin
                require(watchdog.lane_global_internal_a_progress(0,18),"global first A control");
                rt.is_ordered=1;
                require(!watchdog.lane_local_internal_a_progress(0,1,18),"local reclaimed global A");
            end else begin
                rt.is_ordered=1;
                require(watchdog.lane_local_internal_a_progress(0,1,18),"local first A control");
                rt.is_ordered=0;
                require(!watchdog.lane_global_internal_a_progress(0,18),"global reclaimed local A");
            end
            require(rt.external_dependencies[key].lane_internal_a_progress_consumed==1,"cross A lane quota");
            `uvm_info("VEC_LOCAL_INTERNAL_A_CASE",$sformatf("cross_first_global%0d PASS; software-only",first_global),UVM_LOW)
        end
    endtask
    task test_global_internal_a_progress();
        memblock_vector_external_dependency_t dep;
        memblock_sync_pkg::vector_external_a_t receipt;
        string key,request_key,rng;
        process caller;
        int unsigned completed,wb,renewals;
        // 两lane、普通头与已验证成员、有序严格头；共享同一握手的所有键只能一次计功。
        for(int unsigned lane=0;lane<2;lane++) for(int unsigned variant=0;variant<3;variant++) begin
            if(variant==2) ordered_global_progress_fixture(lane,1);
            else global_mshr_fixture(lane,variant);
            void'(watchdog.dispatch_lane_blocker_progress(lane,1,17));
            global_internal_a_publish();key=rt.last_handled_miss_key[variant==1 ? 1 : 0];
            dep=rt.external_dependencies[key];dep.internal_a_progress_consumed=1;
            rt.external_dependencies[key]=dep;
            caller=process::self();rng=caller.get_randstate();completed=rt.load_flow_completed[0];wb=rt.written_back_count;
            renewals=watchdog.lane_global_blocker_renewals[lane];age=4999;settle(1,lane);
            require(age==0 && watchdog.lane_global_blocker_renewals[lane]==renewals+1,
                "global internal A real driver failed to clear4999");
            require(rt.external_dependencies[key].lane_internal_a_progress_consumed[lane] &&
                rt.external_dependencies[key].internal_a_progress_consumed &&
                rt.load_flow_completed[0]==completed && rt.written_back_count==wb && caller.get_randstate()==rng,
                "internal A changed execution/RNG/macro allowance");
            require(!watchdog.dispatch_lane_blocker_progress(lane,1,18),"same shared A renewed twice");
            settle(1,lane);require(age==1,"old A held age or renewed");
            age=4999;errors.expected=1;settle(1,lane);
            require(age==5000 && errors.expected==0,"internal A bypassed original5000 boundary");
            `uvm_info("VEC_GLOBAL_INTERNAL_A_CASE",$sformatf("once_lane%0d_variant%0d PASS; software-only",lane,variant),UVM_LOW)
        end
        // MISS可早于基线；只能接受之后的新内部握手，不受首次MSHR阶段门槛影响。
        for(int unsigned variant=0;variant<2;variant++) begin
            global_head_progress_fixture();
            require(!watchdog.dispatch_lane_blocker_progress(0,1,15),"first sight progressed");
            global_internal_a_publish(variant==1 ? 19 : 18);
            if(variant==1) global_head_progress_publish(20);
            age=4999;settle(1,0);require(age==0,"prebaseline MISS or previous-sample A rejected");
            `uvm_info("VEC_GLOBAL_INTERNAL_A_CASE",$sformatf("historical_miss_variant%0d PASS; software-only",variant),UVM_LOW)
        end
        // 每个负例单独破坏凭据；MSHR旧阶段先消费以隔离本次诊断。
        for(int unsigned mode=0;mode<23;mode++) begin
            global_mshr_fixture();void'(watchdog.dispatch_lane_blocker_progress(0,1,17));
            global_internal_a_publish(18,mode!=0);key=rt.last_handled_miss_key[0];
            dep=rt.external_dependencies[key];request_key=rt.load_request_key(dep.miss);
            receipt=memblock_sync_pkg::vector_internal_a[3];
            case(mode)
                0:begin end
                1:receipt.source=5;
                2:receipt.line_addr+=64;
                3:receipt.mshr_generation++;
                4:receipt.mshr_allocation_sample++;
                5:receipt.raw_version++;
                6:receipt.accept_sample=17;
                7:receipt.accept_sample=19;
                8:receipt.accept_sample=15;
                9:global_head_progress_publish(20);
                10:dep.lane_internal_a_progress_consumed[0]=1;
                11:rt.load_request_receipts.delete(request_key);
                12:rt.load_request_receipts[request_key].vaddr++;
                13:dep.miss.generation++;
                14:memblock_sync_pkg::vector_diag_mshr_revoked[3]=1;
                15:memblock_sync_pkg::vector_merge_validity[4].generation++;
                16:memblock_sync_pkg::vector_lane_merge_pressure[0].valid=0;
                17:data.flush_in_progress=1;
                18:rt.external_diagnostic_invalid[0]=1;
                19:dep.miss.sample_seq=19;
                20:dep.miss.sample_seq=0;
                21:begin
                    // 同一真实事件的另一个共享key坏request，不准先提交好key。
                    foreach(rt.external_dependencies[k]) if(k!=key && rt.external_dependencies[k].has_miss &&
                        rt.external_dependencies[k].miss.mshr_id==3) begin
                        rt.load_request_receipts.delete(rt.load_request_key(rt.external_dependencies[k].miss));break;
                    end
                end
                22:begin
                    foreach(rt.external_dependencies[k]) if(k!=key && rt.external_dependencies[k].has_miss &&
                        rt.external_dependencies[k].miss.mshr_id==3) begin
                        rt.external_dependencies[k].lane_internal_a_progress_consumed[0]=1;break;
                    end
                end
            endcase
            rt.external_dependencies[key]=dep;memblock_sync_pkg::vector_internal_a[3]=receipt;
            age=4999;errors.expected=1;settle(1,0);
            require(age==5000 && errors.expected==0 &&
                rt.external_dependencies[key].lane_internal_a_progress_consumed[0]==dep.lane_internal_a_progress_consumed[0],
                $sformatf("invalid internal A mode%0d bypass or partial commit",mode));
            `uvm_info("VEC_GLOBAL_INTERNAL_A_CASE",$sformatf("reject_mode%0d PASS; software-only",mode),UVM_LOW)
        end
        `uvm_info("VEC_GLOBAL_INTERNAL_A_SOFT_PASS","global internal A finite progress strict shared identity and original5000 PASS; software-only",UVM_NONE)
    endtask
    // 抽象职责：验证跨键原子消费、跨lane额度、原宏额度及实例持久边界。
    task test_global_internal_a_state_contract();
        memblock_vec_issue_item_t item;
        memblock_sync_pkg::vector_external_a_t saved;
        memblock_sync_pkg::dispatch_raw_vec_flow_t raw;
        memblock_vector_external_dependency_t dep;
        string keys[$],key,request_key;
        bit [1:0] bits_before[string];
        bit macro_before[string];
        int unsigned count,renewals;
        for(int unsigned order=0;order<2;order++) begin
            global_head_progress_fixture(0);
            require(!watchdog.dispatch_lane_blocker_progress(0,1,15),"dual lane baseline0");
            void'(install(2));route_members(2);data.main_table_ready=0;
            item=data.vector_unordered_issue_q[$];
            require(item.uid==2 && item.vuopIdx==0 && data.reserve_vector_issue(item,1,ctrl.lq_deq_ptr,1),
                "dual lane real second reservation");
            watchdog.item_by_lane[1]=item;watchdog.occupied[1]=1;
            pressure_sample.held_uop_idx=item.vuopIdx;
            pressure_sample.held_rob_value=2;pressure_sample.held_fuop=data.get_main_transaction(2).fuOpType;
            mon.decode_lane_merge_pressure(pressure_sample,0,pressure_capture[1]);
            global_head_progress_publish(16);
            require(!watchdog.dispatch_lane_blocker_progress(1,1,16),"dual lane baseline1");
            global_internal_a_publish(18);keys.delete();macro_before.delete();
            foreach(rt.external_dependencies[k]) if(rt.external_dependencies[k].has_miss &&
                rt.external_dependencies[k].miss.mshr_id==3) begin
                keys.push_back(k);macro_before[k]=rt.external_dependencies[k].internal_a_progress_consumed;
            end
            require(keys.size()>=2,"shared event fixture lacks keys");
            if(order==1) require(watchdog.oldest_macro_internal_a_progress(15),"macro first real A stage");
            age=4999;settle(1,0);require(age==0,"dual lane first progress");
            foreach(keys[i]) require(rt.external_dependencies[keys[i]].lane_internal_a_progress_consumed==2'b01 &&
                rt.external_dependencies[keys[i]].internal_a_progress_consumed==(order==1 ? 1 : macro_before[keys[i]]),
                "partial shared submit or lane/macro quota coupling");
            age=4999;settle(1,1);require(age==0,"dual lane second progress");
            foreach(keys[i]) require(rt.external_dependencies[keys[i]].lane_internal_a_progress_consumed==2'b11 &&
                rt.external_dependencies[keys[i]].internal_a_progress_consumed==(order==1 ? 1 : macro_before[keys[i]]),
                "second lane missing shared commit or changed macro quota");
            if(order==0) require(watchdog.oldest_macro_internal_a_progress(15),"lane consumption blocked macro");
            require(!watchdog.dispatch_lane_blocker_progress(0,1,18) &&
                !watchdog.dispatch_lane_blocker_progress(1,1,18),"dual lane repeated A");
            // 正式重复MISS输入及物理换代不重置实例内消费位。
            raw=rt.external_dependencies[keys[0]].miss;raw.sample_seq=19;raw.mshr_generation++;
            mon.mshr_owner[3].generation=raw.mshr_generation;mon.mshr_generation[3]=raw.mshr_generation;
            raw.mshr_allocation_sample=19;mon.mshr_owner[3].allocation_sample=19;
            send_raw(raw);global_head_progress_publish(19);
            foreach(keys[i]) require(rt.external_dependencies[keys[i]].lane_internal_a_progress_consumed==2'b11,
                "physical MISS rebuild cleared quota");
            global_internal_a_publish(20);
            require(!watchdog.dispatch_lane_blocker_progress(0,1,20),"physical rebuild revived quota");
            rt.initialize(data.get_main_transaction(0),rt.dynamic_epoch+1);
            require(rt.external_dependencies.num()==0,"new epoch retained consumed dependency map");
            `uvm_info("VEC_GLOBAL_INTERNAL_A_STATE_CASE",$sformatf("dual_lane_macro_order%0d PASS; software-only",order),UVM_LOW)
        end
        // FLOW、MSHR与内部A本拍同时满足，各消费额度，但只产生一次driver清龄。
        global_mshr_fixture();global_head_progress_flow(18,0,1);global_internal_a_publish(18);
        renewals=watchdog.lane_global_blocker_renewals[0];key=rt.last_handled_miss_key[0];age=4999;settle(1,0);
        require(age==0 && watchdog.lane_global_blocker_renewals[0]==renewals+1 &&
            rt.external_dependencies[key].local_mshr_progress_consumed[0] &&
            rt.external_dependencies[key].lane_internal_a_progress_consumed[0] && rt.load_flow_completed[0]==1,
            "simultaneous stages short circuited or renewed multiple times");
        require(!watchdog.dispatch_lane_blocker_progress(0,1,18),"simultaneous stage left deferred credit");
        `uvm_info("VEC_GLOBAL_INTERNAL_A_STATE_CASE","simultaneous PASS; software-only",UVM_LOW)
        // 首见/重建不能领取已有A；后续仍无新握手时计龄。
        global_head_progress_fixture();global_internal_a_publish(18);
        require(!watchdog.dispatch_lane_blocker_progress(0,1,18),"first sight borrowed internal A");
        global_head_progress_publish(19);require(!watchdog.dispatch_lane_blocker_progress(0,1,19),"first sight A revived next sample");
        `uvm_info("VEC_GLOBAL_INTERNAL_A_STATE_CASE","first_sight PASS; software-only",UVM_LOW)
        // 坏共享key不能造成非选中key半提交。
        global_mshr_fixture();void'(watchdog.dispatch_lane_blocker_progress(0,1,17));global_internal_a_publish();
        key=rt.last_handled_miss_key[0];bits_before.delete();
        foreach(rt.external_dependencies[k]) bits_before[k]=rt.external_dependencies[k].lane_internal_a_progress_consumed;
        rt.load_request_receipts.delete(rt.load_request_key(rt.external_dependencies[key].miss));
        require(!watchdog.dispatch_lane_blocker_progress(0,1,18),"bad shared request still progressed");
        foreach(bits_before[k]) require(rt.external_dependencies[k].lane_internal_a_progress_consumed==bits_before[k],
            "bad shared event partially committed another key");
        `uvm_info("VEC_GLOBAL_INTERNAL_A_STATE_CASE","shared_atomic_reject PASS; software-only",UVM_LOW)
    endtask
    task test_global_stop2_capacity_wait();
        process self_process;
        string rng;
        memblock_lq_map_key_t owner_key;
        memblock_vector_service_window_t saved_window;
        for(int unsigned head_lane=0;head_lane<2;head_lane++)
            for(int unsigned held_lane=0;held_lane<2;held_lane++) begin
                if(head_lane==held_lane) continue; // global空split与本lane occupied stop2不能同拍共存。
                global_stop2_capacity_fixture(head_lane,held_lane);
                require(watchdog.lane_global_merge_external_wait(held_lane,tick),"non-tail global capacity rejected");
                for(int unsigned t=17;t<6020;t++) begin
                    capacity_publish_tick(t);mon.publish_lane_merge_pressure(pressure_capture,t);
                    self_process=process::self();rng=self_process.get_randstate();settle(1,held_lane);
                    require(age==4999 && rng==self_process.get_randstate(),"global capacity changed age/RNG");
                end
                require(rt.load_flow_completed[0]==0 && rt.external_key_count[0]==0 &&
                    rt.written_back_count==0 && rt.released_count==0,"global capacity manufactured progress");
                `uvm_info("VEC_GLOBAL_STOP2_CAPACITY_CASE",$sformatf("positive_head%0d_held%0d PASS; software-only",head_lane,held_lane),UVM_LOW)
            end
        // 同lane统一allocated输入：stop2占用时global pressure必须被正式decoder拒绝。
        for(int unsigned lane=0;lane<2;lane++) begin
            capacity_macro_fixture(0,0,lane);
            pressure_sample='0;pressure_sample.buffer_allocated=1;
            pressure_sample.pipe_ready=1;pressure_sample.threshold_valid=1;
            pressure_sample.held_valid=1;pressure_sample.held_rob_value=1;
            mon.decode_lane_merge_pressure(pressure_sample,0,pressure_capture[lane]);
            require(!pressure_capture[lane].valid && mon.captured_ordered_internal_wait[lane].valid,
                "same occupied split cannot publish global pressure");
            `uvm_info("VEC_GLOBAL_STOP2_CAPACITY_CASE",$sformatf("same_lane%0d_decode_reject PASS; software-only",lane),UVM_LOW)
        end
        for(int unsigned mode=0;mode<15;mode++) begin
            global_stop2_capacity_fixture(mode%2,1-mode%2);
            owner_key=rob_order_util::lq_to_map_key(ctrl.lq_deq_ptr);
            case(mode)
                0:memblock_sync_pkg::vector_lane_merge_pressure[1-mode%2].valid=0;
                1:memblock_sync_pkg::vector_lane_merge_pressure[1-mode%2].head_rob_value++;
                2:data.vec_range_owner_by_lq[owner_key].dynamic_epoch++;
                3:memblock_sync_pkg::vector_ordered_internal_wait[mode%2].valid=0;
                4:rt.load_request_receipts.delete();
                5:memblock_sync_pkg::vector_mshr_validity[7].valid=0;
                6:memblock_sync_pkg::vector_external_a[3].valid=0;
                7:records[3].phase=MEMBLOCK_EXTERNAL_DRIVEN;
                8:provider.service_window.due_cycle=provider.service_window.service_cycle;
                9:memblock_sync_pkg::vector_capacity_full=0;
                10:memblock_sync_pkg::vector_capacity_reject[4].generation++;
                11:watchdog.item_by_lane[1-mode%2].dynamic_epoch++;
                12:data.vec_range_owner_by_lq[owner_key].offset++;
                13:rt.uop[0].fire_count=0;
                14:memblock_sync_pkg::vector_diag_mshr_revoked[3]=1;
            endcase
            if(mode==7) begin saved_window=provider.service_window;
                response_snapshot();provider.publish_service_window(this,saved_window);end
            require(!watchdog.lane_global_merge_external_wait(1-mode%2,tick),$sformatf("bad global capacity%0d",mode));
            capacity_boundary($sformatf("global capacity reject%0d",mode),1-mode%2);
            `uvm_info("VEC_GLOBAL_STOP2_CAPACITY_CASE",$sformatf("reject_%0d PASS; software-only",mode),UVM_LOW)
        end
    endtask
    // 核对已解码的满 skid 原始身份，避免默认零值掩盖字段漏传。
    function void check_decoded_skid(input int unsigned lane);
        require(internal_pressure_capture[lane].valid &&
            internal_pressure_capture[lane].skid_blocked &&
            internal_pressure_capture[lane].skid_rob_flag===pressure_sample.skid_rob_flag &&
            internal_pressure_capture[lane].skid_rob_value===pressure_sample.skid_rob_value &&
            internal_pressure_capture[lane].skid_uop_idx===pressure_sample.skid_uop_idx,
            $sformatf("decoded skid identity mismatch on lane %0d",lane));
    endfunction

    // 抽象职责：验证同lane occupied ordered stop2的内部外部等待通道；正例保持age，
    // decoder、发布重验、槽撤销与外部QUEUED门槛破坏后均恢复原5000拍超时边界。
    // 使用真实解码与 driver 结算，检查共享握手的逐通道额度及原超时边界。
    task test_stop2_internal_a_progress();
        memblock_vector_external_dependency_t dep;
        string key,rng;
        process caller;
        for(int unsigned lane=0;lane<2;lane++) begin
            for(int unsigned mode=0;mode<15;mode++) begin
                internal_stop2_pressure_fixture(lane,1);
                global_head_progress_publish(16);
                mon.publish_lane_internal_merge_pressure(internal_pressure_capture,16);
                require(!watchdog.dispatch_lane_blocker_progress(lane,1,16) &&
                    watchdog.lane_stop2_baseline[lane].valid,"stop2 first sight");
                key=rt.last_handled_miss_key[0];
                if(mode==2) void'(watchdog.dispatch_lane_blocker_progress(lane,0,16));
                if(mode==3) begin
                    global_head_progress_publish(17);
                    require(!watchdog.dispatch_lane_blocker_progress(lane,1,17) &&
                        !watchdog.lane_stop2_baseline[lane].valid,"stop2 empty sample");
                end
                if(mode==1) begin
                    global_head_progress_publish(17);
                    mon.publish_lane_internal_merge_pressure(internal_pressure_capture,17);
                    require(!watchdog.dispatch_lane_blocker_progress(lane,1,17),"stop2 before receipt");
                    // 第 17 拍结算后发布握手，第 18 拍读取上一拍的发布记录。
                    global_internal_a_publish(17);
                    global_head_progress_publish(18);
                    require(memblock_sync_pkg::vector_latest_internal_a_sample==17 &&
                        memblock_sync_pkg::vector_internal_a[3].accept_sample==17,"stop2 previous receipt");
                end else global_internal_a_publish((mode==3 || mode==4) ? 18 : 17,mode!=5);
                mon.publish_lane_internal_merge_pressure(internal_pressure_capture,tick);
                case(mode)
                    6:memblock_sync_pkg::vector_internal_a[3].mshr_generation++;
                    7:memblock_sync_pkg::vector_diag_mshr_revoked[3]=1;
                    8:memblock_sync_pkg::vector_diag_merge_revoked[4]=1;
                    9:memblock_sync_pkg::vector_internal_a[3].accept_sample=15;
                    10:rt.load_request_receipts.delete(rt.load_request_key(rt.external_dependencies[key].miss));
                    11:watchdog.lane_stop2_baseline[lane].held.replay_seq++;
                    12:watchdog.lane_stop2_baseline[lane].head_lq.flag^=1;
                    13:watchdog.lane_stop2_baseline[lane].pressure.skid_blocked^=1;
                    14:begin
                        dep=rt.external_dependencies[key];
                        dep.lane_internal_a_progress_consumed[lane]=1;
                        rt.external_dependencies[key]=dep;
                    end
                    default:begin end
                endcase
                caller=process::self();rng=caller.get_randstate();
                age=4999;
                if(mode<2) begin
                    settle(1,lane);
                    require(age==0,"stop2 handshake must clear 4999");
                    require(!watchdog.dispatch_lane_blocker_progress(lane,1,tick),"stop2 duplicate");
                    foreach(rt.external_dependencies[k])
                        require(rt.external_dependencies[k].lane_internal_a_progress_consumed==(2'b01<<lane),
                            "stop2 shared quota");
                    age=4999;
                end
                errors.expected=1;settle(1,lane);
                require(age==5000 && errors.expected==0,"stop2 original timeout boundary");
                if(mode>=2) foreach(rt.external_dependencies[k])
                    require(rt.external_dependencies[k].lane_internal_a_progress_consumed[lane]==(mode==14 && k==key),
                        "stop2 invalid receipt partially consumed");
                require(caller.get_randstate()==rng && rt.load_flow_completed[0]==0 &&
                    rt.written_back_count==0 && rt.released_count==0,"stop2 changed execution or RNG");
                `uvm_info("VEC_STOP2_A_CASE",$sformatf("lane=%0d mode=%0d PASS; software-only",lane,mode),UVM_LOW)
            end
        end
    endtask
    task test_internal_ordered_merge_wait();
        process self_process;
        string rng;
        memblock_vector_service_window_t saved_window;
        memblock_sync_pkg::dispatch_raw_vec_flow_t pending[$];
        for(int unsigned lane=0;lane<2;lane++) begin
            internal_stop2_pressure_fixture(lane);
            mon.publish_lane_internal_merge_pressure(internal_pressure_capture,tick);
            require(watchdog.lane_global_merge_external_wait(lane,tick,1),
                "strict internal ordered pressure QUEUED rejected");
            require(!watchdog.lane_global_merge_external_wait(lane,tick),
                "internal ordered pressure leaked into global path");
            age=4999;
            for(int unsigned at_sample=17;at_sample<6020;at_sample++) begin
                capacity_publish_tick(at_sample);
                mon.publish_lane_internal_merge_pressure(internal_pressure_capture,at_sample);
                self_process=process::self();rng=self_process.get_randstate();
                settle(1,lane);
                require(age==4999 && rng==self_process.get_randstate(),
                    "internal ordered wait changed age/RNG");
            end
            require(rt.load_flow_completed[0]==0 && rt.external_key_count[0]==0 &&
                rt.written_back_count==0 && rt.released_count==0,
                "internal ordered wait manufactured progress");
            `uvm_info("VEC_INTERNAL_ORDERED_MERGE_WAIT_CASE",
                $sformatf("positive_lane%0d PASS; software-only",lane),UVM_LOW)
        end
        for(int unsigned lane=0;lane<2;lane++) begin
            internal_stop2_skid_blocked_fixture(lane);
            check_decoded_skid(lane);
            mon.publish_lane_internal_merge_pressure(internal_pressure_capture,tick);
            require(memblock_sync_pkg::vector_lane_internal_merge_pressure[lane].valid &&
                memblock_sync_pkg::vector_lane_internal_merge_pressure[lane].skid_blocked,
                "skid blocked internal ordered pressure not published");
            require(watchdog.lane_global_merge_external_wait(lane,tick,1),
                "skid blocked internal ordered pressure QUEUED rejected");
            require(!watchdog.lane_global_merge_external_wait(lane,tick),
                "skid blocked internal pressure leaked into global path");
            age=4999;
            for(int unsigned at_sample=17;at_sample<6020;at_sample++) begin
                capacity_publish_tick(at_sample);
                mon.publish_lane_internal_merge_pressure(internal_pressure_capture,at_sample);
                self_process=process::self();rng=self_process.get_randstate();
                settle(1,lane);
                require(age==4999 && rng==self_process.get_randstate(),
                    "skid blocked ordered wait changed age/RNG");
            end
            require(rt.load_flow_completed[0]==0 && rt.external_key_count[0]==0 &&
                rt.written_back_count==0 && rt.released_count==0,
                "skid blocked ordered wait manufactured progress");
            `uvm_info("VEC_INTERNAL_ORDERED_MERGE_WAIT_CASE",
                $sformatf("skid_blocked_lane%0d PASS; software-only",lane),UVM_LOW)
        end
        for(int unsigned lane=0;lane<2;lane++) begin
            internal_stop2_skid_blocked_fixture(lane);
            // 仅核对 decoder 原样传输，consumer 环序由下方同头和更年轻正例验证。
            pressure_sample.skid_rob_flag=1;
            pressure_sample.skid_uop_idx=3;
            mon.decode_lane_internal_merge_pressure(pressure_sample,0,0,internal_pressure_capture[lane]);
            check_decoded_skid(lane);
            pressure_sample.skid_rob_flag=pressure_sample.head_rob_flag;
            pressure_sample.skid_rob_value=pressure_sample.head_rob_value;
            pressure_sample.skid_uop_idx=pressure_sample.head_uop_idx;
            mon.decode_lane_internal_merge_pressure(pressure_sample,0,0,internal_pressure_capture[lane]);
            check_decoded_skid(lane);
            mon.publish_lane_internal_merge_pressure(internal_pressure_capture,tick);
            require(watchdog.lane_global_merge_external_wait(lane,tick,1),
                "same-uop skid part rejected by consumer");
            age=4999;settle(1,lane);
            require(age==4999,"same-uop skid part did not hold age");
            `uvm_info("VEC_INTERNAL_ORDERED_MERGE_WAIT_CASE",
                $sformatf("skid_blocked_same_uop_lane%0d PASS; software-only",lane),UVM_LOW)
        end
        for(int unsigned lane=0;lane<2;lane++) begin
            for(int unsigned skid=0;skid<2;skid++) begin
                for(int unsigned mode=0;mode<27;mode++) begin
                    if(skid) internal_stop2_skid_blocked_fixture(lane);
                    else internal_stop2_pressure_fixture(lane);
                    case(mode)
                        0:pressure_sample.buffer_ready=1;
                        1:pressure_sample.pipe_valid=1;
                        2:pressure_sample.pipe_ready=0;
                        3:begin pressure_sample.skid_empty=0;pressure_sample.skid_input_valid=1;end
                        4:pressure_sample.skid_input_valid=1;
                        5:pressure_sample.threshold_valid=0;
                        6:pressure_sample.held_valid=0;
                        7:pressure_sample.held_ready=1;
                        8:pressure_sample.buffer_inst_type=2;
                        9:pressure_sample.buffer_stop_state=1;
                        10:pressure_sample.buffer_rob_value++;
                        11:pressure_sample.buffer_uop_idx=1;
                        12:begin
                            pressure_sample.held_rob_flag=pressure_sample.head_rob_flag;
                            pressure_sample.held_rob_value=pressure_sample.head_rob_value;
                            pressure_sample.held_uop_idx=pressure_sample.head_uop_idx;
                        end
                        13:pressure_sample.buffer_slot=0;
                        14:mon.slot_valid[4]=0;
                        15:mon.slot_owner[4].observation_version++;
                        16:mon.slot_owner[4].rob_value++;
                        17:mon.slot_owner[4].uop_idx++;
                        18:mon.slot_owner[4].pdest++;
                        19:pressure_sample.buffer_allocated=0;
                        20:pressure_sample.buffer_allocated=1'bx;
                        21:pressure_sample.skid_empty=1'bx;
                        22:pressure_sample.buffer_pdest='x;
                        23:pressure_sample.buffer_rob_flag=1'bz;
                        24:pressure_sample.pipe_ready=1'bz;
                        25:mon.slot_owner[4].generation=0;
                        26:mon.slot_owner[4].allocation_sample=0;
                    endcase
                    mon.decode_lane_internal_merge_pressure(pressure_sample,0,0,internal_pressure_capture[lane]);
                    require(!internal_pressure_capture[lane].valid,
                        $sformatf("internal decoder mode%0d skid=%0d accepted broken evidence",mode,skid));
                    mon.publish_lane_internal_merge_pressure(internal_pressure_capture,tick);
                    capacity_boundary($sformatf("internal decoder mode%0d skid=%0d",mode,skid),lane);
                    `uvm_info("VEC_INTERNAL_ORDERED_MERGE_WAIT_CASE",
                        $sformatf("reject_lane%0d_mode%0d skid=%0d PASS; software-only",lane,mode,skid),UVM_LOW)
                end
            end
            for(int unsigned mode=0;mode<8;mode++) begin
                internal_stop2_skid_blocked_fixture(lane);
                case(mode)
                    0:pressure_sample.buffer_ready=1;
                    1:pressure_sample.skid_input_valid=1;
                    2:pressure_sample.skid_empty=1'bx;
                    3:pressure_sample.skid_rob_value='x;
                    4:pressure_sample.skid_uop_idx='x;
                    5:pressure_sample.skid_rob_value=`MEMBLOCK_DUT_ROB_SIZE;
                    6:begin
                        pressure_sample.buffer_rob_value=`MEMBLOCK_DUT_ROB_SIZE;
                        pressure_sample.head_rob_value=`MEMBLOCK_DUT_ROB_SIZE;
                    end
                    7:pressure_sample.skid_input_valid=1'bx;
                endcase
                mon.decode_lane_internal_merge_pressure(pressure_sample,0,0,internal_pressure_capture[lane]);
                require(!internal_pressure_capture[lane].valid,
                    $sformatf("skid decoder mode%0d accepted broken evidence",mode));
                mon.publish_lane_internal_merge_pressure(internal_pressure_capture,tick);
                capacity_boundary($sformatf("skid decoder mode%0d",mode),lane);
                `uvm_info("VEC_INTERNAL_ORDERED_MERGE_WAIT_CASE",
                    $sformatf("skid_reject_lane%0d_mode%0d PASS; software-only",lane,mode),UVM_LOW)
            end
            internal_stop2_skid_blocked_fixture(lane);
            mon.decode_lane_internal_merge_pressure(pressure_sample,0,1,internal_pressure_capture[lane]);
            require(!internal_pressure_capture[lane].valid,
                "skid decoder accepted canceled skid");
            mon.publish_lane_internal_merge_pressure(internal_pressure_capture,tick);
            capacity_boundary("skid decoder canceled",lane);
            for(int unsigned skid=0;skid<2;skid++) begin
                if(skid) internal_stop2_skid_blocked_fixture(lane);
                else internal_stop2_pressure_fixture(lane);
                mon.decode_lane_internal_merge_pressure(pressure_sample,1,0,internal_pressure_capture[lane]);
                require(!internal_pressure_capture[lane].valid,
                    "internal decoder accepted canceled splitBuffer");
                mon.publish_lane_internal_merge_pressure(internal_pressure_capture,tick);
                capacity_boundary("internal decoder canceled",lane);
            end
            // 两种 skid 状态分别验证发布撤销与外部依赖，逐项破坏当前有效证明。
            for(int unsigned skid=0;skid<2;skid++) begin
                for(int unsigned mode=0;mode<9;mode++) begin
                    if(skid) internal_stop2_skid_blocked_fixture(lane);
                    else internal_stop2_pressure_fixture(lane);
                    case(mode)
                        0:memblock_sync_pkg::vector_merge_validity[4].valid=0;
                        1:memblock_sync_pkg::vector_merge_validity[4].rob_value++;
                        2:memblock_sync_pkg::vector_merge_validity[4].uop_idx++;
                        3:memblock_sync_pkg::vector_merge_validity[4].pdest++;
                        4:memblock_sync_pkg::vector_merge_validity[4].generation++;
                        5:memblock_sync_pkg::vector_merge_validity[4].allocation_sample++;
                        6:memblock_sync_pkg::vector_diag_merge_revoked[4]=1;
                        7:mon.request_group_revoked[4]=1;
                        8:mon.normal_merge_allocation_unknown=1;
                    endcase
                    mon.publish_lane_internal_merge_pressure(internal_pressure_capture,tick);
                    require(!memblock_sync_pkg::vector_lane_internal_merge_pressure[lane].valid,
                        $sformatf("internal publish revalidation mode%0d accepted stale owner",mode));
                    capacity_boundary($sformatf("internal publish mode%0d",mode),lane);
                end
                if(skid) internal_stop2_skid_blocked_fixture(lane);
                else internal_stop2_pressure_fixture(lane);
                mon.publish_lane_internal_merge_pressure(internal_pressure_capture,tick);
                require(memblock_sync_pkg::vector_lane_internal_merge_pressure[lane].valid,
                    "internal publish baseline failed");
                mon.revoke_lane_blockers_for_allocation(4);
                require(!memblock_sync_pkg::vector_lane_internal_merge_pressure[lane].valid,
                    "new ALLOC did not revoke internal ordered pressure");
                if(skid) internal_stop2_skid_blocked_fixture(lane);
                else internal_stop2_pressure_fixture(lane);
                mon.publish_lane_internal_merge_pressure(internal_pressure_capture,tick);
                mon.revoke_lane_internal_merge_pressure_for_slot(4'bx);
                require(!memblock_sync_pkg::vector_lane_internal_merge_pressure[0].valid &&
                    !memblock_sync_pkg::vector_lane_internal_merge_pressure[1].valid,
                    "unknown slot revocation did not clear both lanes");
                if(skid) internal_stop2_skid_blocked_fixture(lane);
                else internal_stop2_pressure_fixture(lane);
                mon.publish_lane_internal_merge_pressure(internal_pressure_capture,tick);
                pending.delete();
                mon.revoke_load_request_observation(4'bx,pending);
                require(!memblock_sync_pkg::vector_lane_internal_merge_pressure[0].valid &&
                    !memblock_sync_pkg::vector_lane_internal_merge_pressure[1].valid,
                    "unknown request observation did not clear internal pressure");
                if(skid) internal_stop2_skid_blocked_fixture(lane);
                else internal_stop2_pressure_fixture(lane);
                mon.publish_lane_internal_merge_pressure(internal_pressure_capture,tick);
                require(memblock_sync_pkg::vector_lane_internal_merge_pressure[lane].valid &&
                    memblock_sync_pkg::vector_lane_internal_merge_pressure[lane].skid_blocked==skid,
                    "invalidation needs live internal pressure");
                memblock_sync_pkg::invalidate_vector_external_observation();
                require(!memblock_sync_pkg::vector_lane_internal_merge_pressure[0].valid &&
                    !memblock_sync_pkg::vector_lane_internal_merge_pressure[1].valid,
                    "public observation invalidation retained internal pressure");
                require(mon.begin_flow_observation(1),"internal pressure observation restart failed");
                for(int unsigned mode=0;mode<33;mode++) begin
                    if(skid) internal_stop2_skid_blocked_fixture(lane);
                    else internal_stop2_pressure_fixture(lane);
                    mon.publish_lane_internal_merge_pressure(internal_pressure_capture,tick);
                    require(watchdog.lane_global_merge_external_wait(lane,tick,1),
                        "internal external negative needs valid baseline");
                    case(mode)
                        0:memblock_sync_pkg::vector_lane_internal_merge_pressure[lane].valid=0;
                        1:memblock_sync_pkg::vector_lane_internal_merge_pressure[lane].sample_seq--;
                        2:memblock_sync_pkg::vector_lane_internal_merge_pressure[lane].raw_version++;
                        3:memblock_sync_pkg::vector_lane_internal_merge_pressure[lane].head_rob_value++;
                        4:memblock_sync_pkg::vector_lane_internal_merge_pressure[lane].head_uop_idx++;
                        5:memblock_sync_pkg::vector_lane_internal_merge_pressure[lane].held_rob_value++;
                        6:memblock_sync_pkg::vector_lane_internal_merge_pressure[lane].held_uop_idx++;
                        7:memblock_sync_pkg::vector_lane_internal_merge_pressure[lane].held_fuop++;
                        8:memblock_sync_pkg::vector_lane_internal_merge_pressure[lane].slot=3;
                        9:memblock_sync_pkg::vector_lane_internal_merge_pressure[lane].generation++;
                        10:memblock_sync_pkg::vector_lane_internal_merge_pressure[lane].allocation_sample++;
                        11:memblock_sync_pkg::vector_lane_internal_merge_pressure[lane].pdest++;
                        12:rt.is_ordered=0;
                        13:data.global_stop_prepare_requested=1;
                        14:data.flush_in_progress=1;
                        15:data.active_redirect.valid=1;
                        16:data.get_status(watchdog.item_by_lane[lane].uid).replay_pending=1;
                        17:provider.invalidate(this);
                        18:memblock_sync_pkg::vector_merge_validity[4].valid=0;
                        19:memblock_sync_pkg::vector_capacity_full=0;
                        20:begin
                            saved_window=provider.service_window;
                            records[3].phase=MEMBLOCK_EXTERNAL_DRIVEN;
                            response_snapshot();
                            provider.publish_service_window(this,saved_window);
                        end
                        21:memblock_sync_pkg::vector_diag_freeze_valid=0;
                        22:memblock_sync_pkg::vector_mshr_validity[3].valid=0;
                        23:memblock_sync_pkg::vector_external_a[3].valid=0;
                        24:memblock_sync_pkg::vector_external_a[3].mshr_generation++;
                        25:memblock_sync_pkg::vector_merge_validity[4].generation++;
                        26,27,28,29,30,31,32:begin
                            saved_window=provider.service_window;
                            case(mode)
                                26:records[3].phase=MEMBLOCK_EXTERNAL_UNKNOWN;
                                27:records[3].token=0;
                                28:records[3].source_generation=0;
                                29:records[3].reset_epoch++;
                                30:records[3].owner_generation++;
                                31:records[3].line_addr+=64;
                                32:records[3].accept_sample++;
                            endcase
                            response_snapshot();
                            provider.publish_service_window(this,saved_window);
                        end
                    endcase
                    self_process=process::self();rng=self_process.get_randstate();
                    require(!watchdog.lane_global_merge_external_wait(lane,tick,1),
                        $sformatf("internal external mode%0d accepted broken proof",mode));
                    capacity_boundary($sformatf("internal external mode%0d",mode),lane);
                    require(rng==self_process.get_randstate() && rt.load_flow_completed[0]==0 &&
                        rt.external_key_count[0]==0 && rt.written_back_count==0 && rt.released_count==0,
                        "broken proof changed RNG or execution state");
                    `uvm_info("VEC_INTERNAL_ORDERED_MERGE_WAIT_CASE",
                        $sformatf("external_reject_lane%0d_mode%0d skid=%0d PASS; software-only",lane,mode,skid),UVM_LOW)
                end
            end
        end
        for(int unsigned lane=0;lane<2;lane++) begin
            for(int unsigned mode=0;mode<3;mode++) begin
                internal_stop2_skid_blocked_fixture(lane);
                mon.publish_lane_internal_merge_pressure(internal_pressure_capture,tick);
                require(watchdog.lane_global_merge_external_wait(lane,tick,1),
                    "skid consumer negative needs valid baseline");
                case(mode)
                    0:memblock_sync_pkg::vector_lane_internal_merge_pressure[lane].skid_rob_value=MEMBLOCK_ROB_SIZE;
                    1:begin
                        memblock_sync_pkg::vector_lane_internal_merge_pressure[lane].skid_rob_flag=1;
                        memblock_sync_pkg::vector_lane_internal_merge_pressure[lane].skid_rob_value=MEMBLOCK_ROB_SIZE-1;
                    end
                    2:begin
                        memblock_sync_pkg::vector_lane_internal_merge_pressure[lane].skid_rob_flag=0;
                        memblock_sync_pkg::vector_lane_internal_merge_pressure[lane].skid_rob_value=0;
                        memblock_sync_pkg::vector_lane_internal_merge_pressure[lane].skid_uop_idx=1;
                    end
                endcase
                require(!watchdog.lane_global_merge_external_wait(lane,tick,1),
                    $sformatf("skid consumer mode%0d accepted broken proof",mode));
                capacity_boundary($sformatf("skid consumer mode%0d",mode),lane);
                `uvm_info("VEC_INTERNAL_ORDERED_MERGE_WAIT_CASE",
                    $sformatf("skid_external_reject_lane%0d_mode%0d PASS; software-only",lane,mode),UVM_LOW)
            end
        end
    endtask
    // 抽象职责：人工异常前缀经过正式状态/释放API后，仅用精确QUEUED证明保持宏年龄。
    // 每项独立破坏一条已批准合同；软件输入不向真实DUT制造任何结果。
    task test_ordered_fault_prefix_wait();
        int unsigned idx,wb_before,release_before,flow_before;
        memblock_lq_map_key_t owner_key;
        process self_process;
        string randstate;
        for(int unsigned path=0;path<2;path++) begin
            memblock_sync_pkg::dut_sample_seq=15;
            if(path) ordered_mab_fixture(11'h10,1,2,0,1,0,1);
            else macro_fixture(1,2,0,0,0,1);
            require(watchdog.ordered_fault_prefix_head(rt,idx) && idx==1,"fault prefix head rejected");
            require(path ? watchdog.ordered_mab_oldest_external_wait_expected() :
                watchdog.ordered_oldest_external_wait_expected(),"fault prefix exact QUEUED rejected");
            require(!watchdog.ordered_oldest_external_wait_expected(1),"fault prefix leaked into lane owner mode");
            watchdog.dispatch_sample_complete();watchdog.dispatch_finish_sample_diagnostic();
            wb_before=rt.written_back_count;release_before=rt.released_count;flow_before=rt.completed_load_flow_count;
            watchdog.idle_count=5999;self_process=process::self();randstate=self_process.get_randstate();
            repeat(32) begin watchdog.dispatch_sample_complete();watchdog.dispatch_finish_sample_diagnostic();end
            require(watchdog.idle_count==5999 && progress_errors.count==0 &&
                self_process.get_randstate()==randstate && rt.written_back_count==wb_before &&
                rt.released_count==release_before && rt.completed_load_flow_count==flow_before,
                "fault prefix WAIT modified age/RNG/execution");
            records[3].phase=MEMBLOCK_EXTERNAL_DRIVEN;response_snapshot();
            macro_boundary("fault prefix DRIVEN bypassed6000");
            `uvm_info("VEC_FAULT_PREFIX_CASE",$sformatf("path%0d positive/RNG/DRIVEN PASS",path),UVM_LOW)
        end
        memblock_sync_pkg::dut_sample_seq=15;macro_fixture(2,2,0,0,0,1);
        require(watchdog.ordered_fault_prefix_head(rt,idx) && idx==2 &&
            watchdog.ordered_oldest_external_wait_expected(),"mixed success/fault prefix rejected");
        `uvm_info("VEC_FAULT_PREFIX_CASE","mixed_prefix PASS",UVM_LOW)
        // 每次从未绑定健康夹具开始；坏前缀不得留下响应绑定。
        for(int unsigned mode=0;mode<36;mode++) begin
            memblock_sync_pkg::dut_sample_seq=15;macro_fixture(1,2,0,0,0,1);
            owner_key=rob_order_util::lq_to_map_key(rt.uop[1].lq_start);
            case(mode)
                0:rt.uop[0].released_mask=0;
                1:rt.uop[0].released_mask|=(1<<rt.range_size);
                2:rt.uop[0].wb_snapshot.valid=0;
                3:rt.uop[0].wb_snapshot.rob_value++;
                4:rt.uop[0].wb_snapshot.pdest++;
                5:rt.uop[0].wb_snapshot.vuop_idx++;
                6:rt.uop[0].wb_snapshot.exception_vec=0;
                7:rt.uop[0].wb_snapshot.flush_pipe=1;
                8:rt.uop[0].wb_snapshot.replay_inst=1;
                9:rt.uop[0].wb_snapshot.vl_wen=1;
                10:rt.uop[0].wb_snapshot.vec_wen=0;
                11:rt.uop[0].wb_snapshot.trigger=1;
                12:rt.uop[0].wb_snapshot.sample_seq=10;
                13:rt.uop[0].wb_snapshot.sample_seq=16;
                14:rt.uop[0].wb_snapshot.sample_flush_epoch=memblock_sync_pkg::dispatch_flush_epoch+1;
                15:rt.fault_count++;
                16:rt.written_back_count++;
                17:rt.released_count++;
                18:rt.outstanding_count++;
                19:data.get_status(0).exception_vec=0;
                20:data.get_status(0).exception_pending=0;
                21:rt.uop[0].success=1;
                22:rt.uop[0].issue_accepted=1;
                23:rt.uop[1].fault=1;
                24:rt.uop[1].released_mask=1;
                25:data.vec_range_owner_by_lq[owner_key].offset++;
                26:data.vec_range_owner_by_lq[owner_key].uid++;
                27:rt.uop[2].fire_count=1;
                28:rt.uop[2].issue_pending=0;
                29:rt.uop[2].released_mask=1;
                30:rt.uop[2].lq_start.value++;
                31:rt.replay_pending_count=1;
                32:data.flush_in_progress=1;
                33:data.active_redirect.valid=1;
                34:records[3].phase=MEMBLOCK_EXTERNAL_UNKNOWN;
                35:records[3].valid=0;
            endcase
            response_snapshot();
            require(!watchdog.ordered_oldest_external_wait_expected(),$sformatf("fault prefix invalid%0d accepted",mode));
            foreach(rt.external_dependencies[k]) require(!rt.external_dependencies[k].bound,"bad prefix bound response");
            // 同步基线不应制造任何实际进展；首个检查只验证拒绝，边界在稳定基线后核验。
            watchdog.dispatch_sample_complete();watchdog.dispatch_finish_sample_diagnostic();
            progress_errors.count=0;macro_boundary($sformatf("fault prefix invalid%0d bypassed6000",mode));
            `uvm_info("VEC_FAULT_PREFIX_CASE",$sformatf("invalid%0d PASS",mode),UVM_LOW)
        end
        memblock_sync_pkg::dut_sample_seq=15;macro_fixture(1,2,0,0,0,1);
        // 软件水位输入同步构造为非零，确保下界断言确实执行，不能靠if跳过。
        rt.activation_flush_epoch=2;
        memblock_sync_pkg::dispatch_flush_epoch=rt.activation_flush_epoch+2;
        rt.uop[0].wb_snapshot.sample_flush_epoch=rt.activation_flush_epoch+1;
        require(watchdog.ordered_fault_prefix_head(rt,idx),"intermediate flush watermark rejected");
        rt.uop[0].wb_snapshot.sample_flush_epoch=rt.activation_flush_epoch-1;
        require(rt.activation_flush_epoch>0 && !watchdog.ordered_fault_prefix_head(rt,idx),"old flush watermark accepted");
        `uvm_info("VEC_FAULT_PREFIX_CASE","flush_watermark PASS",UVM_LOW)
        // 抽象职责：在未绑定MAB上直接核验坏前缀拒绝及宏/非宏调用域，不制造响应绑定。
        for(int unsigned mode=0;mode<2;mode++) begin
            memblock_sync_pkg::dut_sample_seq=15;
            ordered_mab_fixture(11'h10,0,2,0,1,0,1);
            require(!memblock_sync_pkg::vector_mab_binding.valid &&
                !memblock_sync_pkg::vector_mab_binding.poisoned,"MAB negative fixture already bound");
            if(mode==0) rt.uop[0].wb_snapshot.valid=0;
            else rt.uop[0].released_mask=0;
            require(!watchdog.ordered_mab_oldest_external_wait_expected(),"bad MAB fault prefix accepted outer");
            require(!memblock_sync_pkg::vector_mab_binding.valid &&
                !memblock_sync_pkg::vector_mab_binding.poisoned,"bad MAB outer changed binding");
            require(!watchdog.ordered_mab_part_queued(rt,1,0,tick,1),"bad MAB fault prefix accepted direct");
            require(!memblock_sync_pkg::vector_mab_binding.valid &&
                !memblock_sync_pkg::vector_mab_binding.poisoned,"bad MAB direct changed binding");
            `uvm_info("VEC_FAULT_PREFIX_CASE",$sformatf("mab_unbound_invalid%0d PASS",mode),UVM_LOW)
        end
        memblock_sync_pkg::dut_sample_seq=15;
        ordered_mab_fixture(11'h10,0,2,0,1,0,1);
        require(!watchdog.ordered_mab_part_queued(rt,1,0,tick,0),"nonmacro MAB accepted fault prefix");
        require(!memblock_sync_pkg::vector_mab_binding.valid &&
            !memblock_sync_pkg::vector_mab_binding.poisoned,"nonmacro MAB changed binding");
        require(!watchdog.ordered_mab_part_queued(rt,2,0,tick,1),"wrong MAB current DATA accepted");
        require(!memblock_sync_pkg::vector_mab_binding.valid &&
            !memblock_sync_pkg::vector_mab_binding.poisoned,"wrong MAB DATA changed binding");
        require(watchdog.ordered_mab_part_queued(rt,1,0,tick,1) &&
            memblock_sync_pkg::vector_mab_binding.valid && !memblock_sync_pkg::vector_mab_binding.poisoned,
            "legal direct macro MAB rejected or did not bind");
        `uvm_info("VEC_FAULT_PREFIX_CASE","mab_macro_scope PASS",UVM_LOW)

    endtask

    // 抽象职责：通过正式宏/MISS夹具与provider公开发布API核验pre-A HOLD及关键撤销边界。
    task setup_ordered_pre_a_capacity(output string key);
        memblock_sync_pkg::vector_pre_a_hardware_t hw;
        memblock_vector_a_admission_t previous,current;
        memblock_vector_pre_a_root_t root;
        memblock_vector_service_window_t window;
        macro_fixture(0,1);
        key=rt.last_handled_miss_key[0];
        require(key!="" && rt.external_dependencies.exists(key),"pre-A formal MISS missing");
        require(memblock_sync_pkg::vector_mshr_validity[3].valid &&
            memblock_sync_pkg::vector_mshr_validity[3].generation==3,"pre-A MSHR not current");
        memblock_sync_pkg::vector_external_a[3]='0;
        memblock_sync_pkg::vector_internal_a[3]='0;
        records[3].valid=0;response_snapshot();
        memblock_sync_pkg::record_normal_wait_freeze();
        hw='0;hw.valid=1;hw.internal_valid=1;hw.internal_ready=0;
        hw.internal_opcode=6;hw.internal_source=3;hw.internal_size=6;
        hw.internal_address=48'h80001000;hw.external_valid=1;hw.external_ready=0;
        hw.external_opcode=3'd6;hw.external_source=8;hw.external_size=6;hw.external_alias=1;
        hw.external_address=48'h80002040;hw.fifo_full=1;hw.acquire_pending=16'h0008;
        hw.sample_seq=tick;hw.raw_version=memblock_sync_pkg::vector_flow_observation_version;
        memblock_sync_pkg::vector_pre_a_hardware=hw;
        previous='0;previous.valid=1;previous.capacity_only=1;
        previous.sample_seq=tick-1;previous.raw_version=hw.raw_version;
        previous.reset_epoch=mem_access_base_sequence::l2_response_reset_epoch;
        previous.owner_generation=mem_access_base_sequence::dcache_owner_generation;
        previous.drive_cycle=100;previous.opcode=6;previous.source=8;previous.alias_bits=1;
        previous.address=48'h80002040;previous.size=6;
        previous.pool_count=MEMBLOCK_DUT_DCACHE_A_MAX_OUTSTANDING;
        previous.pool_limit=MEMBLOCK_DUT_DCACHE_A_MAX_OUTSTANDING;
        current=previous;current.sample_seq=tick;current.drive_cycle=101;
        root='0;root.complete=1;root.valid=1;root.sample_seq=tick;
        root.raw_version=hw.raw_version;root.reset_epoch=previous.reset_epoch;
        root.owner_generation=previous.owner_generation;root.previous=previous;root.current=current;
        root.eligible_now_count=1;root.service_cycle=101;root.due_cycle=121;
        window='{valid:1,sample_seq:tick,raw_version:root.raw_version,
            reset_epoch:root.reset_epoch,owner_generation:root.owner_generation,
            service_cycle:101,due_cycle:121};
        provider.publish_service_window(this,window);
        provider.publish_pre_a_root(this,root);
    endtask
    task test_ordered_pre_a_capacity_wait();
        memblock_sync_pkg::vector_pre_a_hardware_t hw;
        memblock_vector_pre_a_root_t root;
        memblock_vector_external_dependency_t dependency;
        string key;
        setup_ordered_pre_a_capacity(key);
        key=rt.last_handled_miss_key[0];dependency=rt.external_dependencies[key];
        require(!dependency.bound && watchdog.ordered_dependency_pre_a_wait(rt,0,key,tick),
            "ordered_dependency_pre_a_wait rejected valid root");
        require(provider.pre_a_root.current.source!=dependency.miss.mshr_id,
            "pre-A contract fixture must separate waiting MSHR from shared FIFO head");
        require(!watchdog.ordered_oldest_external_wait_expected(),
            "default ordered proof unexpectedly accepted unqueued response");
        require(watchdog.ordered_oldest_external_wait_expected(0,1),
            "opt-in ordered proof rejected valid pre-A root");
        watchdog.warn_cycles=0;watchdog.idle_count=5999;
        watchdog.dispatch_sample_complete();
        require(watchdog.ordered_pre_a_pending,"pre-A candidate was not deferred to same-sample finish");
        watchdog.dispatch_finish_sample_diagnostic();
        require(watchdog.idle_count==5999 && !watchdog.ordered_pre_a_pending,
            "valid pre-A capacity root failed to retain exactly one sample age");
        require(!rt.external_dependencies[key].bound && rt.external_dependencies[key].response=='0,
            "pre-A WAIT borrowed or bound a sibling response token");
        setup_ordered_pre_a_capacity(key);root=provider.pre_a_root;
        root.current.pool_count--;provider.publish_pre_a_root(this,root);
        require(!watchdog.ordered_oldest_external_wait_expected(0,1),
            "non-full responder pool retained pre-A HOLD");
        setup_ordered_pre_a_capacity(key);hw=memblock_sync_pkg::vector_pre_a_hardware;
        hw.fifo_full=0;memblock_sync_pkg::vector_pre_a_hardware=hw;
        require(!watchdog.ordered_oldest_external_wait_expected(0,1),
            "non-full shared A FIFO retained pre-A HOLD");
        setup_ordered_pre_a_capacity(key);hw=memblock_sync_pkg::vector_pre_a_hardware;hw.internal_ready=1;
        memblock_sync_pkg::vector_pre_a_hardware=hw;watchdog.idle_count=5999;
        require(!watchdog.ordered_oldest_external_wait_expected(0,1),
            "ready arbitration loss incorrectly retained pre-A WAIT");
        watchdog.dispatch_sample_complete();watchdog.dispatch_finish_sample_diagnostic();
        require(watchdog.idle_count==6000,"invalidated pre-A evidence did not use original age increment");
        `uvm_info("VEC_ORDERED_PRE_A_CASE","shared-capacity positive, no-token rule and ready1 negative PASS; software-only",UVM_LOW)
    endtask
    // 抽象职责：构造真实本地ordered blocker、年轻held、正式MISS和严格acquire-pending pre-A
    // 快照；只交正式observer/provider入口，不驱动DUT，不声称真实执行结果。
    function void local_ordered_pre_a_fixture(input int unsigned lane,input bit internal_valid=1,
        input bit target_at_head=0,input longint unsigned at_sample=15);
        main_control_transaction other;
        memblock_vec_issue_item_t item;
        memblock_sync_pkg::vector_pre_a_hardware_t hw;
        memblock_vector_a_admission_t previous,current;
        memblock_vector_pre_a_root_t root;
        memblock_vector_service_window_t window;
        memblock_sync_pkg::vector_diag_merge_revoked='0;
        memblock_sync_pkg::vector_diag_mshr_revoked='0;
        memblock_sync_pkg::vector_lane_merge_pressure[0]='0;
        memblock_sync_pkg::vector_lane_merge_pressure[1]='0;
        memblock_sync_pkg::vector_lane_internal_merge_pressure[0]='0;
        memblock_sync_pkg::vector_lane_internal_merge_pressure[1]='0;
        macro_fixture(0,1,0,0,lane);
        rt=data.vec_runtime_table[0];
        other=data.get_main_transaction(1);
        item=data.vector_unordered_issue_q[$];
        require(item.uid==1 && data.reserve_vector_issue(item,lane,ctrl.lq_deq_ptr,1),
            "local ordered pre-A held reservation failed");
        watchdog.item_by_lane[lane]=item;watchdog.occupied[lane]=1;
        watchdog.memblock_dispatch_ready_timeout=5000;held=watchdog;
        require(!watchdog.dispatch_lane_blocker_progress(lane,1,at_sample) &&
            watchdog.lane_blocker_qualified[lane] &&
            watchdog.lane_progress_baseline[lane].valid,
            "local ordered pre-A blocker qualification failed");
        memblock_sync_pkg::vector_external_a[3]='0;
        memblock_sync_pkg::vector_internal_a[3]='0;
        records[3]='0;
        response_snapshot();
        hw='0;hw.valid=1;hw.internal_valid=internal_valid;hw.internal_ready=0;
        hw.internal_opcode=6;hw.internal_source=3;hw.internal_size=6;
        hw.internal_address=48'h80001000;
        hw.external_valid=1;hw.external_ready=0;hw.fifo_full=1;
        hw.external_opcode=3'd6;hw.external_size=6;hw.external_param=0;hw.external_alias=1;
        if(target_at_head) begin
            hw.external_source=3;hw.external_address=48'h80001000;
            hw.acquire_pending=16'h0010;
        end else begin
            hw.external_source=8;hw.external_address=48'h80002040;
            hw.acquire_pending=16'h0008;
        end
        hw.sample_seq=at_sample;
        hw.raw_version=memblock_sync_pkg::vector_flow_observation_version;
        previous='0;previous.valid=1;previous.capacity_only=1;
        previous.sample_seq=at_sample-1;previous.raw_version=hw.raw_version;
        previous.reset_epoch=mem_access_base_sequence::l2_response_reset_epoch;
        previous.owner_generation=mem_access_base_sequence::dcache_owner_generation;
        previous.drive_cycle=100;previous.opcode=6;previous.source=hw.external_source;
        previous.alias_bits=hw.external_alias;previous.param=hw.external_param;
        previous.address=hw.external_address;previous.size=hw.external_size;
        previous.pool_count=MEMBLOCK_DUT_DCACHE_A_MAX_OUTSTANDING;
        previous.pool_limit=MEMBLOCK_DUT_DCACHE_A_MAX_OUTSTANDING;
        current=previous;current.sample_seq=at_sample;current.drive_cycle=101;
        root='0;root.complete=1;root.valid=1;root.sample_seq=at_sample;
        root.raw_version=hw.raw_version;root.reset_epoch=previous.reset_epoch;
        root.owner_generation=previous.owner_generation;root.previous=previous;root.current=current;
        root.eligible_now_count=1;root.service_cycle=101;root.due_cycle=121;
        window='{valid:1,sample_seq:at_sample,raw_version:root.raw_version,
            reset_epoch:root.reset_epoch,owner_generation:root.owner_generation,
            service_cycle:101,due_cycle:121};
        memblock_sync_pkg::vector_pre_a_hardware=hw;
        provider.publish_service_window(this,window);
        provider.publish_pre_a_root(this,root);
        memblock_sync_pkg::record_normal_wait_freeze();
    endfunction
    // 抽象职责：验证本地ordered blocker的严格pre-A正例、单次资格消费、宏级兼容、
    // FIFO-head拒绝、QUEUED保持及逐项负例；只覆盖软件合同，不代替真实DUT验收。
    task test_local_ordered_blocker_pre_a_wait();
        process self_process;
        string rng,dep_key,req_key;
        memblock_lq_map_key_t lq_key;
        main_control_transaction tr;
        memblock_vector_external_dependency_t dep_before;
        int unsigned flows_before,wb_before,released_before;
        for(int unsigned lane=0;lane<2;lane++) begin
            local_ordered_pre_a_fixture(lane,1,0);
            dep_key=rt.last_handled_miss_key[0];
            dep_before=rt.external_dependencies[dep_key];
            flows_before=rt.completed_load_flow_count;wb_before=rt.written_back_count;
            released_before=rt.released_count;
            require(watchdog.dispatch_lane_blocker_external_wait(lane,tick),
                "local ordered blocker pre-A positive rejected");
            require(!watchdog.lane_blocker_qualified[lane] &&
                rt.external_dependencies[dep_key].bound==dep_before.bound &&
                rt.external_dependencies[dep_key].response==dep_before.response,
                "local pre-A consumed qualification twice or bound response");
            require(!watchdog.dispatch_lane_blocker_external_wait(lane,tick),
                "consumed local blocker qualification granted twice");
            require(rt.completed_load_flow_count==flows_before && rt.written_back_count==wb_before &&
                rt.released_count==released_before,"local pre-A manufactured progress");
            local_ordered_pre_a_fixture(lane,1,0);
            age=4999;self_process=process::self();rng=self_process.get_randstate();
            settle(1,lane);
            require(age==4999 && rng==self_process.get_randstate(),
                "local ordered pre-A did not hold lane age or changed RNG");
            local_ordered_pre_a_fixture(lane,0,0);
            dep_key=rt.last_handled_miss_key[0];
            require(watchdog.ordered_dependency_pre_a_wait(rt,0,dep_key,tick),
                "shared helper changed macro internal_valid=0 contract");
            require(!watchdog.dispatch_lane_blocker_external_wait(lane,tick),
                "local ordered pre-A accepted internal_valid=0");
            capacity_boundary("local ordered pre-A internal_valid0",lane);
            local_ordered_pre_a_fixture(lane,1,1);
            require(!watchdog.dispatch_lane_blocker_external_wait(lane,tick),
                "local ordered pre-A accepted FIFO-head target");
            capacity_boundary("local ordered pre-A FIFO head",lane);
            // 原QUEUED路径保持：macro_fixture提供已接受A与provider QUEUED。
            macro_fixture(0,1,0,0,lane);rt=data.vec_runtime_table[0];
            tr=data.get_main_transaction(1);
            begin
                memblock_vec_issue_item_t item;
                item=data.vector_unordered_issue_q[$];
                require(item.uid==1 && data.reserve_vector_issue(item,lane,ctrl.lq_deq_ptr,1),
                    "local ordered QUEUED held reservation failed");
                watchdog.item_by_lane[lane]=item;watchdog.occupied[lane]=1;held=watchdog;
                require(!watchdog.dispatch_lane_blocker_progress(lane,1,tick) &&
                    watchdog.lane_blocker_qualified[lane],
                    "local ordered QUEUED blocker qualification failed");
                require(watchdog.dispatch_lane_blocker_external_wait(lane,tick),
                    "local ordered QUEUED path regressed");
            end
            `uvm_info("VEC_LOCAL_ORDERED_PRE_A_CASE",
                $sformatf("positive_lane%0d PASS; software-only",lane),UVM_LOW)
        end
        // 严格helper逐项负例：原路径身份链保持合法，只破坏一个helper条件。
        for(int unsigned mode=0;mode<71;mode++) begin
            local_ordered_pre_a_fixture(mode%2,1,0);
            dep_key=rt.last_handled_miss_key[0];
            req_key=rt.load_request_key(rt.external_dependencies[dep_key].miss);
            case(mode)
                0:memblock_sync_pkg::vector_pre_a_hardware.valid=0;
                1:memblock_sync_pkg::vector_pre_a_hardware.sample_seq--;
                2:memblock_sync_pkg::vector_pre_a_hardware.raw_version++;
                3:memblock_sync_pkg::vector_pre_a_hardware.internal_ready=1;
                4:memblock_sync_pkg::vector_pre_a_hardware.fifo_full=0;
                5:memblock_sync_pkg::vector_pre_a_hardware.external_valid=0;
                6:memblock_sync_pkg::vector_pre_a_hardware.external_ready=1;
                7:memblock_sync_pkg::vector_pre_a_hardware.external_opcode=7;
                8:memblock_sync_pkg::vector_pre_a_hardware.external_source=9;
                9:memblock_sync_pkg::vector_pre_a_hardware.external_address+=64;
                10:memblock_sync_pkg::vector_pre_a_hardware.external_alias++;
                11:memblock_sync_pkg::vector_pre_a_hardware.external_param++;
                12:memblock_sync_pkg::vector_pre_a_hardware.external_size++;
                13:memblock_sync_pkg::vector_pre_a_hardware.acquire_pending[3]=0;
                14:memblock_sync_pkg::vector_pre_a_hardware.acquire_pending='0;
                15:memblock_sync_pkg::vector_pre_a_hardware.acquire_pending=16'bx;
                16:provider.pre_a_root.complete=0;
                17:provider.pre_a_root.valid=0;
                18:provider.pre_a_root.sample_seq--;
                19:provider.pre_a_root.raw_version++;
                20:provider.pre_a_root.reset_epoch++;
                21:provider.pre_a_root.owner_generation++;
                22:provider.pre_a_root.previous.valid=0;
                23:provider.pre_a_root.current.valid=0;
                24:provider.pre_a_root.previous.capacity_only=0;
                25:provider.pre_a_root.current.capacity_only=0;
                26:provider.pre_a_root.previous.sample_seq--;
                27:provider.pre_a_root.current.sample_seq--;
                28:provider.pre_a_root.previous.drive_cycle--;
                29:provider.pre_a_root.current.drive_cycle--;
                30:provider.pre_a_root.previous.raw_version++;
                31:provider.pre_a_root.current.raw_version++;
                32:provider.pre_a_root.previous.reset_epoch++;
                33:provider.pre_a_root.current.owner_generation++;
                34:provider.pre_a_root.previous.pool_count--;
                35:provider.pre_a_root.current.pool_count--;
                36:provider.pre_a_root.previous.pool_limit--;
                37:provider.pre_a_root.current.pool_limit--;
                38:provider.pre_a_root.previous.opcode=7;
                39:begin provider.pre_a_root.previous.opcode=4'he;
                    provider.pre_a_root.current.opcode=4'he;end
                40:provider.pre_a_root.previous.source=9;
                41:provider.pre_a_root.current.source=9;
                42:provider.pre_a_root.previous.address+=64;
                43:provider.pre_a_root.current.address+=64;
                44:provider.pre_a_root.previous.alias_bits++;
                45:provider.pre_a_root.current.param++;
                46:provider.pre_a_root.current.size++;
                47:begin memblock_sync_pkg::vector_pre_a_hardware.external_source=3;
                    memblock_sync_pkg::vector_pre_a_hardware.external_address=48'h80001000;
                    provider.pre_a_root.previous.source=3;provider.pre_a_root.current.source=3;
                    provider.pre_a_root.previous.address=48'h80001000;
                    provider.pre_a_root.current.address=48'h80001000;end
                48:provider.pre_a_root.eligible_now_count=0;
                49:provider.pre_a_root.due_cycle=provider.pre_a_root.service_cycle;
                50:provider.pre_a_root.due_cycle=provider.pre_a_root.service_cycle+1001;
                51:memblock_sync_pkg::vector_external_a[3].valid=1;
                52:memblock_sync_pkg::vector_internal_a[3].valid=1;
                53:begin records[3].valid=1;records[3].phase=MEMBLOCK_EXTERNAL_QUEUED;
                    records[3].source=3;records[3].line_addr=48'h80001000;
                    response_snapshot();end
                54:memblock_sync_pkg::vector_mshr_validity[3].valid=0;
                55:memblock_sync_pkg::vector_mshr_validity[3].generation=0;
                56:memblock_sync_pkg::vector_mshr_validity[3].generation++;
                57:memblock_sync_pkg::vector_mshr_validity[3].allocation_sample=0;
                58:memblock_sync_pkg::vector_mshr_validity[3].allocation_sample++;
                59:memblock_sync_pkg::vector_mshr_validity[3].line_addr+=64;
                60:memblock_sync_pkg::vector_diag_mshr_revoked[3]=1;
                61:memblock_sync_pkg::vector_merge_validity[4].valid=0;
                62:memblock_sync_pkg::vector_merge_validity[4].generation++;
                63:memblock_sync_pkg::vector_diag_merge_revoked[4]=1;
                64:rt.load_flow_allocation[0].valid=0;
                65:rt.load_flow_allocation[0].uid=1;
                66:rt.load_flow_allocation[0].dynamic_epoch++;
                67:rt.load_flow_allocation[0].allocation.invalid_observation=1;
                68:rt.load_flow_allocation[0].allocation.invalid_allocation=1;
                69:rt.load_flow_allocation[0].allocation.request_receipt=1;
                70:rt.load_flow_allocation[0].allocation.external_miss=1;
            endcase
            require(!watchdog.ordered_dependency_pre_a_wait(rt,0,dep_key,tick),
                $sformatf("strict pre-A helper accepted negative mode%0d",mode));
            if(mode inside {0,10,20,30,40,50,60,70}) begin
                require(!watchdog.dispatch_lane_blocker_external_wait(mode%2,tick),
                    $sformatf("local pre-A accepted helper negative mode%0d",mode));
                capacity_boundary($sformatf("local pre-A helper negative%0d",mode),mode%2);
            end
        end
        for(int unsigned mode=0;mode<40;mode++) begin
            local_ordered_pre_a_fixture(mode%2,1,0);
            dep_key=rt.last_handled_miss_key[0];
            req_key=rt.load_request_key(rt.external_dependencies[dep_key].miss);
            lq_key=rob_order_util::lq_to_map_key(ctrl.lq_deq_ptr);
            tr=data.get_main_transaction(0);
            case(mode)
                0:rt.load_flow_allocation[0].allocation.flow_budget=5;
                1:rt.load_flow_allocation[0].allocation.sample_flush_epoch++;
                2:rt.load_flow_allocation[0].allocation.allocation_sample=rt.uop[0].last_fire_sample_seq-1;
                3:rt.load_flow_allocation[0].allocation.pdest++;
                4:rt.load_flow_allocation[0].allocation.slot=5;
                5:rt.load_flow_allocation[0].allocation.generation++;
                6:rt.load_flow_allocation[0].allocation.allocation_sample++;
                7:rt.load_flow_allocation[0].allocation.rob_value++;
                8:rt.load_flow_allocation[0].allocation.observation_version++;
                9:rt.load_request_receipts.delete(req_key);
                10:rt.load_request_receipts[req_key].request_receipt=0;
                11:rt.load_request_receipts[req_key].allocation=1;
                12:rt.load_request_receipts[req_key].external_miss=1;
                13:rt.load_request_receipts[req_key].from_mab=1;
                14:rt.load_request_receipts[req_key].invalid_observation=1;
                15:rt.load_request_receipts[req_key].invalid_allocation=1;
                16:rt.load_request_receipts[req_key].observation_version++;
                17:rt.load_request_receipts[req_key].slot++;
                18:rt.load_request_receipts[req_key].generation++;
                19:rt.load_request_receipts[req_key].allocation_sample++;
                20:rt.load_request_receipts[req_key].rob_value++;
                21:rt.load_request_receipts[req_key].uop_idx=1;
                22:rt.load_request_receipts[req_key].pdest++;
                23:rt.load_request_receipts[req_key].sample_flush_epoch++;
                24:rt.load_request_receipts[req_key].sample_seq++;
                25:rt.load_request_receipts[req_key].vaddr+=8;
                26:rt.load_request_receipts[req_key].elem_idx++;
                27:rt.load_request_receipts[req_key].elem_inside++;
                28:rt.load_request_receipts[req_key].mask++;
                29:rt.load_request_receipts[req_key].reg_offset++;
                30:rt.load_request_receipts[req_key].aligned_type++;
                31:rt.external_dependencies[dep_key].miss.allocation=1;
                32:rt.external_dependencies[dep_key].miss.request_receipt=1;
                33:rt.external_dependencies[dep_key].miss.invalid_observation=1;
                34:rt.external_dependencies[dep_key].miss.invalid_allocation=1;
                35:rt.external_dependencies[dep_key].miss.from_mab=1;
                36:rt.external_dependencies[dep_key].miss.mshr_generation=0;
                37:rt.external_dependencies[dep_key].miss.mshr_allocation_sample=0;
                38:rt.external_dependencies[dep_key].miss.request_sample=rt.external_dependencies[dep_key].miss.allocation_sample;
                39:rt.external_dependencies[dep_key].miss.sample_seq=rt.external_dependencies[dep_key].miss.request_sample;
            endcase
            require(!watchdog.ordered_dependency_pre_a_wait(rt,0,dep_key,tick),
                $sformatf("strict pre-A helper accepted allocation/receipt mode%0d",mode));
            if(mode inside {0,9,20,31,39}) begin
                require(!watchdog.dispatch_lane_blocker_external_wait(mode%2,tick),
                    $sformatf("local pre-A accepted allocation/receipt mode%0d",mode));
                capacity_boundary($sformatf("local pre-A allocation/receipt%0d",mode),mode%2);
            end
        end
        // 本地身份链、物理LQ头、lane侧internal_valid、QUEUED和恢复门槛负例。
        for(int unsigned mode=0;mode<29;mode++) begin
            local_ordered_pre_a_fixture(mode%2,1,0);
            dep_key=rt.last_handled_miss_key[0];
            req_key=rt.load_request_key(rt.external_dependencies[dep_key].miss);
            lq_key=rob_order_util::lq_to_map_key(ctrl.lq_deq_ptr);
            tr=data.get_main_transaction(0);
            case(mode)
                0:memblock_sync_pkg::vector_pre_a_hardware.internal_valid=0;
                1:memblock_sync_pkg::vector_pre_a_hardware.internal_valid=1'bx;
                2:watchdog.lane_blocker_qualified[mode%2]=0;
                3:watchdog.lane_blocker_qualified_sample[mode%2]=tick-1;
                4:memblock_sync_pkg::vector_lane_blocker[mode%2].valid=0;
                5:watchdog.item_by_lane[mode%2].dynamic_epoch++;
                6:watchdog.item_by_lane[mode%2].vuopIdx++;
                7:rt.uop[0].written_back=1;
                8:rt.uop[0].fault=1;
                9:rt.uop[0].canceled=1;
                10:rt.uop[0].replay_pending=1;
                11:rt.is_store=1;
                12:rt.is_fof=1;
                13:rt.is_ordered=0;
                14:ctrl.lq_deq_ptr.value++;
                15:data.vec_range_owner_by_lq[lq_key].uid=1;
                16:rt.external_key_count[0]=rt.external_completed_count[0];
                17:rt.external_key_count[0]=rt.external_completed_count[0]+2;
                18:rt.last_handled_miss_key[0]="";
                19:rt.external_dependencies.delete(dep_key);
                20:rt.external_dependencies[dep_key].completed=1;
                21:rt.external_dependencies[dep_key].has_miss=0;
                22:rt.external_dependencies[dep_key].miss.external_miss=0;
                23:rt.external_dependencies[dep_key].miss.handled_by_mshr=0;
                24:rt.external_dependencies[dep_key].miss.slot=5;
                25:rt.external_dependencies[dep_key].miss.generation++;
                26:rt.external_dependencies[dep_key].miss.allocation_sample++;
                27:rt.external_dependencies[dep_key].miss.rob_value++;
                28:rt.external_dependencies[dep_key].miss.uop_idx=1;
            endcase
            require(!watchdog.dispatch_lane_blocker_external_wait(mode%2,tick),
                $sformatf("local ordered pre-A accepted local negative mode%0d",mode));
            if(mode inside {0,1,14,20,28})
                capacity_boundary($sformatf("local ordered negative%0d",mode),mode%2);
        end
        `uvm_info("VEC_LOCAL_ORDERED_PRE_A_CASE","strict pre-A positive, compatibility, isolation and negative matrix PASS; software-only",UVM_LOW)
    endtask

    // 抽象职责：构造 forward-store 等待证明的软件夹具；只使用正式 monitor/provider 入口。
    function void forward_store_fixture(input int unsigned lane=0);
        int unsigned active[10];
        int unsigned m,k,s,block_idx,deq_idx;
        bit [47:0] line;
        memblock_lq_key_t head_lq;
        memblock_rob_key_t head_rob,block_rob;
        global_lq_owner_fixture(lane);
        head_lq=ctrl.lq_deq_ptr;head_rob=rt.rob_key;
        block_rob='{flag:head_rob.flag,value:head_rob.value};
        if(head_rob.value==0) begin
            block_rob.flag=~head_rob.flag;block_rob.value=MEMBLOCK_ROB_SIZE-1;
        end else block_rob.value=head_rob.value-1;
        require(rob_order_util::rob_is_after(head_rob,block_rob),
            "forward fixture block ROB must be older than head");
        active[0]=0;active[1]=5;active[2]=6;active[3]=7;active[4]=8;
        active[5]=9;active[6]=10;active[7]=11;active[8]=12;active[9]=13;
        foreach(mon.mshr_owner[i]) begin
            mon.mshr_owner[i]='0;mon.mshr_generation[i]=0;mon.mshr_cmd_current[i]='0;
        end
        mon.new_mshr_mask='0;
        foreach(records[i]) records[i]='0;
        forward_rank_valid='0;forward_ranks='0;
        forward_raw='0;
        forward_raw.head_flag=head_lq.flag;forward_raw.head_value=head_lq.value;
        forward_raw.sb_full=1'b1;
        block_idx=42;deq_idx=37;
        forward_raw.sq_allocated[block_idx]=1'b1;
        forward_raw.sq_committed[block_idx]=1'b1;
        forward_raw.sq_addrvalid[block_idx]=1'b1;
        forward_raw.sq_datavalid[block_idx]=1'b1;
        forward_raw.sq_unaligned[block_idx]=1'b1;
        forward_raw.sq_uop_rob_flag[block_idx]=block_rob.flag;
        forward_raw.sq_uop_rob_value[block_idx]=block_rob.value;
        forward_raw.sq_allocated[deq_idx]=1'b1;
        forward_raw.sq_committed[deq_idx]=1'b1;
        forward_raw.sq_addrvalid[deq_idx]=1'b1;
        forward_raw.sq_datavalid[deq_idx]=1'b1;
        forward_raw.sq_isvec[deq_idx]=1'b1;
        forward_raw.sq_vec_mb_commit[deq_idx]=1'b1;
        forward_raw.sq_st_data_ready_vec[deq_idx]=1'b1;
        forward_raw.sq_st_data_ready_vec_reg[deq_idx]=1'b1;
        forward_raw.sq_deq_flag=1'b1;forward_raw.sq_deq_value=7'd37;
        forward_raw.sq_enq_flag=1'b0;forward_raw.sq_enq_value=7'd8;
        forward_raw.sq_data_ready_flag=1'b1;forward_raw.sq_data_ready_value=7'd41;
        forward_raw.sb_valid=16'hffff;
        for(k=0;k<10;k++) begin
            m=active[k];
            line=48'h80000000+(48'(m)<<6);
            mon.mshr_generation[m]=64'(m+1);
            mon.mshr_owner[m]='{valid:1'b1,line_addr:line,
                generation:64'(m+1),allocation_sample:64'd11};
            mon.mshr_cmd_current[m]=5'h01;
            forward_raw.sb_inflight[k]=1'b1;
            forward_raw.sb_ptag[k]=line[47:6];
            forward_raw.mshr_occupied[m]=1'b1;
            forward_raw.mshr_valid[m]=1'b1;
            forward_raw.mshr_grantfirst[m]=1'b0;
            forward_raw.mshr_cmd[m]=5'h01;
            forward_raw.mshr_line_addr[m]=line;
            forward_raw.mshr_generation[m]=64'(m+1);
            forward_raw.mshr_allocation_sample[m]=64'd11;
            records[m].valid=1'b1;records[m].phase=MEMBLOCK_EXTERNAL_QUEUED;
            records[m].source=4'(m);records[m].line_addr=line;records[m].accept_sample=12;
            records[m].token=64'(1000+m);records[m].source_generation=1;
            records[m].reset_epoch=mem_access_base_sequence::l2_response_reset_epoch;
            records[m].owner_generation=mem_access_base_sequence::dcache_owner_generation;
            forward_rank_valid[m]=1'b1;forward_ranks[m]=5'(k);
        end
        for(s=10;s<16;s++) begin
            forward_raw.sb_sameblock[s]=1'b1;
            forward_raw.sb_ptag[s]=forward_raw.sb_ptag[s-10];
        end
        foreach(forward_replays[i]) forward_replays[i]='0;
        foreach(forward_block_sqs[i]) forward_block_sqs[i]='0;
        forward_replays[61].allocated=1'b1;
        forward_replays[61].isvec=1'b1;
        forward_replays[61].scheduled=1'b0;
        forward_replays[61].blocking=1'b1;
        forward_replays[61].causes=11'h004;
        forward_replays[61].canceled=1'b0;
        forward_replays[61].rob_flag=head_rob.flag;
        forward_replays[61].rob_value=head_rob.value;
        forward_replays[61].lq_flag=head_lq.flag;
        forward_replays[61].lq_value=head_lq.value;
        forward_block_sqs[61].flag=1'b1;
        forward_block_sqs[61].value=7'd42;
        mon.observed_version=memblock_sync_pkg::vector_flow_observation_version;
        forward_fw=mon.decode_forward_store_wait(forward_raw,forward_replays,forward_block_sqs);
        require(forward_fw.valid && forward_fw.sb_all_blocked && forward_fw.sb_all_mshr_matched &&
            forward_fw.inflight_mshr_mask==16'h3fe1,
            "forward fixture decode did not produce complete blocking chain");
        forward_store_publish_tick(15);
        require(memblock_sync_pkg::vector_forward_store_wait.valid,
            "forward fixture snapshot not published");
    endfunction

    // 抽象职责：在软件 sample 上发布同代 MSHR/A/provider/rank/window 与 forward 快照。
    function void forward_store_publish_tick(input longint unsigned at_sample);
        memblock_vector_service_window_t window;
        memblock_sync_pkg::vector_external_a_t a;
        memblock_sync_pkg::dut_sample_seq=at_sample;tick=at_sample;
        publish_group(at_sample);
        memblock_sync_pkg::vector_diag_mshr_revoked='0;
        for(int unsigned i=0;i<16;i++) memblock_sync_pkg::vector_external_a[i]='0;
        for(int unsigned m=0;m<16;m++)
            if(forward_fw.inflight_mshr_mask[m]) begin
                a='0;a.valid=1'b1;a.source=4'(m);a.line_addr=forward_fw.mshr_line_addr[m];
                a.accept_sample=12;a.mshr_generation=forward_fw.mshr_generation[m];
                a.mshr_allocation_sample=forward_fw.mshr_allocation_sample[m];
                a.raw_version=memblock_sync_pkg::vector_flow_observation_version;
                memblock_sync_pkg::vector_external_a[m]=a;
            end
        provider.publish(this,records,at_sample,memblock_sync_pkg::vector_flow_observation_version,
            mem_access_base_sequence::l2_response_reset_epoch,
            mem_access_base_sequence::dcache_owner_generation,1'b0);
        provider.publish_queue_ranks(this,forward_rank_valid,forward_ranks,at_sample,
            memblock_sync_pkg::vector_flow_observation_version,
            mem_access_base_sequence::l2_response_reset_epoch,
            mem_access_base_sequence::dcache_owner_generation);
        window='0;window.valid=1'b1;window.sample_seq=at_sample;
        window.raw_version=memblock_sync_pkg::vector_flow_observation_version;
        window.reset_epoch=mem_access_base_sequence::l2_response_reset_epoch;
        window.owner_generation=mem_access_base_sequence::dcache_owner_generation;
        window.service_cycle=100;window.due_cycle=120;
        provider.publish_service_window(this,window);
        mon.publish_lane_merge_pressure(pressure_capture,at_sample);
        mon.publish_forward_store_wait(forward_fw,at_sample,mon.observed_version);
        memblock_sync_pkg::record_normal_wait_freeze();
    endfunction

    // 走生产解码、发布和 driver，逐拍核对前驱出队与同一阻塞项的距离。
    function void publish_sq_tick(input longint unsigned at_sample,input bit flag,
        input int unsigned value,input logic [1:0] count);
        memblock_sync_pkg::vector_forward_sq_t sq;
        memblock_sync_pkg::vector_forward_store_wait_t owner;
        forward_raw.sq_deq_flag=flag;forward_raw.sq_deq_value=7'(value);
        forward_raw.sq_deq_count=count;
        sq='0;
        if(mon.forward_store_capture_needed(forward_raw.sb_full,forward_raw.sq_unaligned)) begin
            owner=mon.decode_forward_sq_owner(forward_raw,forward_replays,forward_block_sqs);
            sq=mon.decode_forward_sq_progress(owner,forward_raw.sq_deq_count);
        end
        forward_store_publish_tick(at_sample);
        mon.publish_forward_sq(sq,at_sample,mon.observed_version);
        memblock_sync_pkg::record_normal_wait_freeze();
    endfunction

    task test_forward_sq_progress();
        int unsigned old_flow,old_wb,old_release;
        require(mon.forward_store_capture_needed(1'b1,'0) &&
                !mon.forward_store_capture_needed(1'b0,'0),
                "forward capture gate with aligned SQ");
        for(int unsigned lane=0;lane<2;lane++) begin
            for(int unsigned scenario=0;scenario<44;scenario++) begin
                int unsigned mode;
                bit cross16;
                // 两种非对齐形态共用同一组出队、回绕、停滞和身份变化检查。
                mode=scenario%22;
                cross16=(scenario<22);
                forward_store_fixture(lane);
                forward_fw='0;
                forward_raw.sb_full=0;
                forward_raw.sq_cross16[42]=cross16;
                forward_raw.sq_data_ready_value=42;
                forward_raw.sq_enq_flag=1;forward_raw.sq_enq_value=49;
                age=4997;
                publish_sq_tick(15,0,55,mode==2 ? 0 : 2);
                settle(1,lane);
                require(age==4998 && watchdog.lane_sq_previous[lane].valid,
                    "first SQ observation must only establish baseline");
                old_flow=rt.completed_load_flow_count;old_wb=rt.written_back_count;
                old_release=rt.released_count;
                case(mode)
                    3:forward_raw.sq_has_exception[42]=1;
                    4:forward_raw.sq_isvec[42]=1;
                    5:forward_raw.sq_mmio[42]=1;
                    6:forward_raw.sq_nc[42]=1;
                    7:forward_raw.sq_cross16[42]=!cross16;
                    8:forward_raw.sq_committed[42]=0;
                    9:forward_raw.sq_data_ready_value=41;
                    10:forward_replays[61].canceled=1;
                    11:begin
                        forward_replays[60]=forward_replays[61];forward_block_sqs[60]=forward_block_sqs[61];
                        forward_replays[61]='0;
                    end
                    12:forward_raw.sq_wait_store_s2[42]=1;
                    13:forward_raw.sq_completed[42]=1;
                    14:forward_raw.sq_enq_value=40;
                    15:forward_raw.sq_datavalid[42]='x;
                    21:begin
                        forward_raw.sq_unaligned[42]=0;
                        forward_raw.sq_unaligned[37]=1; // 旁项打开采样，目标仍须被拒绝。
                    end
                    20:begin
                        forward_replays[60]=forward_replays[61];
                        forward_block_sqs[60]=forward_block_sqs[61];
                        forward_replays[60].blocking=1'bx;
                    end
                endcase
                case(mode)
                    1:publish_sq_tick(16,1,0,0);
                    16:publish_sq_tick(17,1,1,0);
                    17:publish_sq_tick(16,1,42,0);
                    18:publish_sq_tick(16,0,54,0);
                    19:publish_sq_tick(16,1,1,'x);
                    default:publish_sq_tick(16,1,1,0);
                endcase
                settle(1,lane);
                require(age==(mode==0 ? 0 : 4999),$sformatf("SQ step lane=%0d cross16=%0b mode=%0d age=%0d",lane,cross16,mode,age));
                require(old_flow==rt.completed_load_flow_count && old_wb==rt.written_back_count &&
                    old_release==rt.released_count,"SQ observation changed execution state");
                if(mode==0) begin
                    settle(1,lane);require(age==1,"duplicate SQ sample renewed");
                    publish_sq_tick(17,1,1,1);settle(1,lane);
                    require(age==2,"SQ count without pointer transition renewed");
                    publish_sq_tick(18,1,2,0);settle(1,lane);
                    require(age==0,"single predecessor dequeue rejected");
                    publish_sq_tick(19,1,2,0);
                    scalar_head_merge_reject_boundary(lane,19,"stalled SQ");
                end
                if(mode==20)
                    require(!watchdog.lane_sq_previous[lane].valid,
                        "ambiguous second replay retained SQ baseline");
                if(mode==8) begin
                    forward_raw.sq_committed[42]=1;
                    publish_sq_tick(17,1,2,0);
                    scalar_head_merge_reject_boundary(lane,17,"SQ proof gap");
                end
            end
        end
        memblock_sync_pkg::vector_forward_sq='0;
        `uvm_info("VEC_FORWARD_SQ_SOFT_PASS","both lanes, wrap, strict identity and original5000 PASS",UVM_NONE)
    endtask

    // 抽象职责：验证 forward-store 只读证明的正例、边界、无关 MSHR 干扰和关键拒绝矩阵。
    task test_forward_store_wait();
        int unsigned lane;
        int unsigned before_wb,before_flow,before_rel;
        longint unsigned budget,boundary_sample;
        memblock_sync_pkg::vector_forward_store_wait_t saved_fw;
        memblock_sync_pkg::vector_forward_store_wait_t tmp_fw;
        vector_merge_observer_pkg::vector_merge_observer_monitor::forward_store_raw_sample_t saved_raw;
        vector_merge_observer_pkg::vector_merge_observer_monitor::scalar_replay_sample_t saved_replay;
        for(lane=0;lane<2;lane++) begin
            forward_store_fixture(lane);
            require(!watchdog.lane_global_merge_external_wait(lane,15),
                "forward fixture unexpectedly satisfied legacy proof");
            age=4999;
            before_wb=rt.written_back_count;before_flow=rt.completed_load_flow_count;
            before_rel=rt.released_count;
            require(watchdog.lane_global_merge_forward_store_wait(lane,15),
                $sformatf("forward-store positive rejected lane%0d",lane));
            settle(1,lane);
            require(age==4999 && rt.written_back_count==before_wb &&
                rt.completed_load_flow_count==before_flow && rt.released_count==before_rel,
                "forward-store WAIT changed lane age or execution/resource facts");
            forward_store_publish_tick(16);settle(1,lane);
            require(age==4999 && watchdog.lane_forward_store_baseline[lane].valid &&
                watchdog.lane_forward_store_baseline[lane].no_progress_samples==1,
                "forward-store repeated tick did not accumulate bounded hold");
            // 无关 MSHR 变化不得重置目标阻塞链预算。
            mon.mshr_owner[1]='{valid:1'b1,line_addr:48'h80000800,
                generation:64'd77,allocation_sample:64'd11};
            mon.mshr_generation[1]=77;mon.mshr_cmd_current[1]=5'h01;
            forward_store_publish_tick(17);settle(1,lane);
            require(age==4999 && watchdog.lane_forward_store_baseline[lane].valid &&
                watchdog.lane_forward_store_baseline[lane].no_progress_samples==2,
                "unrelated MSHR change reset forward-store no-progress budget");
            budget=(watchdog.lane_forward_store_baseline[lane].max_rank+1)*1000+2000;
            boundary_sample=17+(budget-watchdog.lane_forward_store_baseline[lane].no_progress_samples);
            forward_store_publish_tick(boundary_sample);
            require(watchdog.lane_global_merge_forward_store_wait(lane,boundary_sample),
                "forward-store budget boundary rejected");
            // 同链到期后连续计龄，年轻 SQ 入队与 provider 短暂失效都不能重新发放预算。
            age=4995;
            for(int unsigned step=1;step<=5;step++) begin
                if(step==3) forward_fw.sq_enq_value++;
                forward_store_publish_tick(boundary_sample+step);
                if(step==4) provider.invalidate(this);
                if(step==5) capacity_boundary("forward-store expired chain",lane);
                else settle(1,lane);
                require(age==4995+step && watchdog.lane_forward_store_baseline[lane].valid &&
                    watchdog.lane_forward_store_baseline[lane].no_progress_samples==budget+1,
                    $sformatf("forward-store expired chain renewed lane%0d step%0d",lane,step));
            end
            void'(watchdog.dispatch_lane_blocker_progress(lane,0,15));
            require(!watchdog.lane_forward_store_baseline[lane].valid &&
                watchdog.lane_forward_store_wait_holds[lane]==0,
                "pending=0 settlement retained forward-store baseline");
            // 一次大跨度和首次获得有效 rank 前的空窗也必须有界。
            for(int unsigned missing=0;missing<2;missing++) begin
                forward_store_fixture(lane);
                if(missing) provider.invalidate(this);
                require(watchdog.lane_global_merge_forward_store_wait(lane,15)==!missing,
                    "forward-store initial provider state mismatch");
                forward_store_publish_tick(64'h1_0000_0010);
                if(missing) provider.invalidate(this);
                require(!watchdog.lane_global_merge_forward_store_wait(lane,tick),
                    "forward-store large sample gap accepted");
                forward_store_publish_tick(64'h1_0000_0011);
                capacity_boundary("forward-store large gap recovery",lane);
                require(watchdog.lane_forward_store_baseline[lane].no_progress_samples==budget+1,
                    "forward-store gap counter wrapped or renewed");
            end
            forward_store_fixture(lane);
            require(watchdog.lane_global_merge_forward_store_wait(lane,15),"rank baseline rejected");
            forward_ranks[13]=10;
            forward_store_publish_tick(16);
            require(!watchdog.lane_global_merge_forward_store_wait(lane,16),"rank regression accepted");
            forward_ranks[13]=9;forward_ranks[5]=0;forward_ranks[0]=1;
            forward_store_publish_tick(17);
            require(!watchdog.lane_global_merge_forward_store_wait(lane,17),"rank swap accepted");
            forward_ranks[5]=1;forward_ranks[0]=0;
            forward_store_publish_tick(18);
            require(watchdog.lane_global_merge_forward_store_wait(lane,18) &&
                watchdog.lane_forward_store_baseline[lane].no_progress_samples==3,
                "rank restoration renewed original budget");
            // 先让一个无关的响应排在所有目标前面，再让它出队。
            forward_store_fixture(lane);
            foreach(forward_rank_valid[m]) if(forward_rank_valid[m]) forward_ranks[m]++;
            forward_store_publish_tick(15);
            require(watchdog.lane_global_merge_forward_store_wait(lane,15),"rank prefix rejected");
            foreach(forward_rank_valid[m]) if(forward_rank_valid[m]) forward_ranks[m]--;
            forward_store_publish_tick(16);
            require(watchdog.lane_global_merge_forward_store_wait(lane,16) &&
                watchdog.lane_forward_store_baseline[lane].no_progress_samples==0 &&
                watchdog.lane_forward_store_baseline[lane].max_rank==9,
                "FIFO advance failed to renew forward-store budget");
        end
        // 负例：decoder 的 canceled、重复/互斥、X/Z 与 SBuffer 缺链。
        forward_store_fixture(0);
        saved_fw=forward_fw;saved_raw=forward_raw;saved_replay=forward_replays[61];
        forward_replays[61].canceled=1'b1;
        tmp_fw=mon.decode_forward_store_wait(forward_raw,forward_replays,forward_block_sqs);
        require(!tmp_fw.valid,"canceled Replay accepted");
        forward_replays[61]=saved_replay;
        forward_replays[59]=saved_replay;
        tmp_fw=mon.decode_forward_store_wait(forward_raw,forward_replays,forward_block_sqs);
        require(!tmp_fw.valid,"multiple matching Replay slots accepted");
        forward_replays[59]='0;
        forward_raw.sb_sameblock[0]=1'b1;
        tmp_fw=mon.decode_forward_store_wait(forward_raw,forward_replays,forward_block_sqs);
        require(!tmp_fw.valid,"inflight/sameblock overlap accepted");
        forward_raw=saved_raw;
        forward_raw.sb_ptag[0]=42'h123456789;
        tmp_fw=mon.decode_forward_store_wait(forward_raw,forward_replays,forward_block_sqs);
        require(!tmp_fw.sb_all_mshr_matched,"missing SBuffer/MSHR match accepted");
        forward_raw=saved_raw;
        forward_raw.sq_deq_value='x;
        tmp_fw=mon.decode_forward_store_wait(forward_raw,forward_replays,forward_block_sqs);
        require(!tmp_fw.valid,"SQ X/Z accepted");
        forward_raw=saved_raw;
        // 负例：driver 对 block/deq/SQ/SBuffer/MSHR/provider 门控的拒绝。
        forward_fw=saved_fw;forward_fw.block_unaligned=1'b0;
        forward_store_publish_tick(15);
        require(!watchdog.lane_global_merge_forward_store_wait(0,15),"block gate bypassed");
        forward_store_fixture(0);forward_fw.deq_st_data_ready=1'b0;
        forward_store_publish_tick(15);
        require(!watchdog.lane_global_merge_forward_store_wait(0,15),"deq ready gate bypassed");
        forward_store_fixture(0);forward_fw.sq_data_ready_flag=1'b0;forward_fw.sq_data_ready_value=7'd0;
        forward_store_publish_tick(15);
        require(!watchdog.lane_global_merge_forward_store_wait(0,15),"dataReady outside active window accepted");
        forward_store_fixture(0);forward_fw.mshr_generation[0]++;
        forward_store_publish_tick(15);
        require(!watchdog.lane_global_merge_forward_store_wait(0,15),"stale MSHR generation accepted");
        forward_store_fixture(0);records[0].phase=MEMBLOCK_EXTERNAL_DRIVEN;
        forward_store_publish_tick(15);
        require(!watchdog.lane_global_merge_forward_store_wait(0,15),"DRIVEN provider accepted as QUEUED");
        forward_store_fixture(0);records[0].token=0;
        forward_store_publish_tick(15);
        require(!watchdog.lane_global_merge_forward_store_wait(0,15),"zero provider token accepted");
        forward_store_fixture(0);forward_fw.sb_all_mshr_matched=1'b0;
        forward_store_publish_tick(15);
        require(!watchdog.lane_global_merge_forward_store_wait(0,15),"unmatched SBuffer accepted");
        forward_store_fixture(0);forward_fw.block_mmio=1'b1;
        forward_store_publish_tick(15);
        require(!watchdog.lane_global_merge_forward_store_wait(0,15),"MMIO block accepted");
        forward_store_fixture(0);forward_fw.deq_has_exception=1'b1;
        forward_store_publish_tick(15);
        require(!watchdog.lane_global_merge_forward_store_wait(0,15),"exception deq accepted");
        memblock_sync_pkg::vector_forward_store_wait='0;
        `uvm_info("VEC_FORWARD_STORE_WAIT_CASE","positive, bounded hold, unrelated MSHR and negative matrix PASS; software-only",UVM_LOW)
    endtask

    virtual task body();
        uvm_component component;
        longint unsigned saved_owner,saved_sample;
        string key;
        memblock_vector_external_dependency_t dep;
        memblock_sync_pkg::dispatch_raw_vec_flow_t completed;
        memblock_lq_map_key_t owner_key;
        seq_csr_common::init();data=common_data_transaction::get();ctrl=lsq_ctrl_model::get();
        scheduler=memblock_vector_issue_scheduler::type_id::create("ordered_macro_scheduler");
        component=uvm_root::get().find("uvm_test_top.env.u_vector_merge_observer.mon");
        require($cast(mon,component) && !mon.cfg.capture_enabled,"passive actual observer required");
        saved_owner=mem_access_base_sequence::dcache_owner_generation;
        saved_sample=memblock_sync_pkg::dut_sample_seq;
        // 无真实采样producer的软件入口，用人工sample验证未来/过期凭据，结束恢复。
        mem_access_base_sequence::dcache_owner_generation=100;memblock_sync_pkg::dut_sample_seq=15;
        progress_errors=new();uvm_report_cb::add(null,progress_errors);
        component=uvm_root::get().find("uvm_test_top.env.u_vecissue_agent_agent.drv");
        require($cast(drv,component),"actual driver required for pressure boundary checks");
        errors=new();uvm_report_cb::add(null,errors);
        macro_fixture();require(watchdog.ordered_oldest_external_wait_expected(),"single stop2 MISS rejected");
        watchdog.idle_count=5999;repeat(20) watchdog.dispatch_sample_complete();
        require(watchdog.idle_count==5999 && progress_errors.count==0,"legal WAIT changed age/reported error");
        require(rt.written_back_count==0 && rt.released_count==0 && rt.completed_load_flow_count==0,
            "WAIT manufactured progress");
        key=rt.last_handled_miss_key[0];require(rt.external_dependencies[key].bound,"MISS not bound");
        records[3].token++;response_snapshot();macro_boundary("bound token changed");
        macro_fixture(1);require(watchdog.ordered_oldest_external_wait_expected(),"released normal prefix rejected");
        macro_fixture(0,1);captured[0]='0;mon.captured_ordered_wait=0;publish_group(15);response_snapshot();
        require(watchdog.ordered_oldest_external_wait_expected(),"all MISS with empty splitBuffer rejected");
        macro_fixture(0,2);captured[0]='0;mon.captured_ordered_wait=0;publish_group(15);response_snapshot();
        require(watchdog.ordered_oldest_external_wait_expected(),"two QUEUED dependencies rejected");
        completed=miss;completed.external_miss=0;completed.sample_seq=16;send_raw(completed);
        memblock_sync_pkg::dut_sample_seq=16;publish_group(16);response_snapshot();
        require(watchdog.ordered_oldest_external_wait_expected(),"last remaining FLOW with released split rejected");
        // 原FLOW增加只清一次，随后保持年龄；全部完成后不再有外部等待资格。
        watchdog.dispatch_sample_complete();watchdog.idle_count=5999;
        watchdog.dispatch_sample_complete();require(watchdog.idle_count==5999,"remaining MISS renewed age");
        completed.vaddr-=8;completed.elem_idx=0;send_raw(completed);
        require(!watchdog.ordered_oldest_external_wait_expected(),"completed budget retained WAIT");
        watchdog.dispatch_sample_complete();require(watchdog.idle_count==0,"real FLOW did not reset age");
        macro_boundary("no remaining MISS hid exact6000");
        memblock_sync_pkg::dut_sample_seq=15;
        for(int unsigned mode=0;mode<45;mode++) begin
            macro_fixture();
            key=rt.last_handled_miss_key[0];dep=rt.external_dependencies[key];
            owner_key=rob_order_util::lq_to_map_key(ctrl.lq_deq_ptr);
            case(mode)
                0:rt.uop[1].fire_count=1;
                1:rt.uop[1].send_reserved=1;
                2:rt.uop[1].issue_pending=0;
                3:rt.uop[1].terminal=1;
                4:rt.uop[1].released_mask=1;
                5:rt.uop[0].fire_count=0;
                6:rt.uop[0].issue_pending=1;
                7:rt.uop[0].send_reserved=1;
                8:ctrl.lq_deq_ptr.value++;
                9:data.vec_range_owner_by_lq[owner_key].uid=1;
                10:data.vec_range_owner_by_lq[owner_key].dynamic_epoch++;
                11:data.vec_range_owner_by_lq[owner_key].vuopIdx++;
                12:memblock_sync_pkg::vector_lane_ordered_wait=0;
                13:memblock_sync_pkg::vector_lane_blocker[0].valid=0;
                14:memblock_sync_pkg::vector_lane_blocker[0].raw_version++;
                15:memblock_sync_pkg::vector_lane_blocker[0].generation++;
                16:rt.uop[0].last_fire_lane=1;
                17:rt.load_flow_allocation[0].dynamic_epoch++;
                18:rt.load_flow_allocation[0].valid=0;
                19:memblock_sync_pkg::vector_merge_validity[4].valid=0;
                20:memblock_sync_pkg::vector_mshr_validity[3].generation++;
                21:memblock_sync_pkg::vector_external_a[3].source=4;
                22:records[3].phase=MEMBLOCK_EXTERNAL_DRIVEN;
                23:records[3].phase=MEMBLOCK_EXTERNAL_UNKNOWN;
                24:records[3].token=0;
                25:records[3].reset_epoch++;
                26:records[3].owner_generation++;
                27:records[3].accept_sample++;
                28:rt.fault_count=1;
                29:rt.replay_pending_count=1;
                30:rt.is_ordered=0;
                31:rt.is_fof=1;
                32:rt.is_store=1;
                33:data.flush_in_progress=1;
                34:data.active_redirect.valid=1;
                35:rt.external_diagnostic_invalid[0]=1;
                36:rt.external_completed_count[0]=1;
                37:rt.last_handled_miss_key[0]="missing";
                38:memblock_sync_pkg::vector_external_capture_valid=0;
                39:memblock_sync_pkg::vector_external_capture_sample=10;
                40:begin dep.miss.sample_seq=20;rt.external_dependencies[key]=dep;end
                41:begin dep.miss.generation++;rt.external_dependencies[key]=dep;end
                42:rt.enqueued_count--;
                43:rt.uop[1].range_confirmed=0;
                44:rt.load_flow_budget_valid[0]=0;
            endcase
            response_snapshot();require(!watchdog.ordered_oldest_external_wait_expected(),$sformatf("invalid mode%0d",mode));
            macro_boundary($sformatf("invalid mode%0d bypassed6000",mode));
        end
        macro_fixture(1);rt.uop[0].released_mask=0;
        macro_boundary("normal WB without prefix release bypassed6000");
        macro_fixture();response_snapshot(1);macro_boundary("D backpressure bypassed6000");
        macro_fixture();provider.invalidate(this);macro_boundary("provider invalid bypassed6000");
        macro_fixture();memblock_sync_pkg::clear_raw_monitor_queues();macro_boundary("raw reset bypassed6000");
        macro_fixture();watchdog.warn_cycles=0;records[3].valid=0;response_snapshot();
        watchdog.idle_count=5999;watchdog.dispatch_sample_complete();
        require(watchdog.idle_count==6000 && progress_errors.count==0,"zero threshold semantics changed");
        test_fof_wait();test_fof_capacity_wait();test_normal_capacity_wait();
        test_normal_pressure();test_same_macro_sibling_mab_wait();test_global_lq_owner_wait();test_scalar_lq_head_merge_wait();test_scalar_head_capacity_wait();dispatch_wait_producer_checks();test_global_ordered_head_wait();test_ordered_global_progress();test_global_sibling_fault_wait();test_ordered_mab_wait();test_ordered_last_flow_mab_wait();test_ordered_internal_mab_wait();test_full_route_internal_wait();test_partial_wait();test_normal_freeze_edge(saved_sample);
        test_ordered_receipt_retention();
        test_internal_a_progress();test_mab_internal_a_progress();test_global_first_mshr_progress();test_macro_first_mshr_progress();test_partial_capacity_wait();test_mshr_capacity_external_wait();test_capacity_lifecycle();test_capacity_freeze_interleave();test_macro_capacity_wait();test_tail_capacity_and_handoff();test_global_stop2_capacity_wait();test_internal_ordered_merge_wait();test_stop2_internal_a_progress();test_global_internal_a_progress();test_global_internal_a_state_contract();test_global_internal_a_path_events();test_local_internal_a_progress();test_ordered_fault_prefix_wait();test_ordered_pre_a_capacity_wait();test_local_ordered_blocker_pre_a_wait();test_forward_store_wait();test_forward_sq_progress();
        uvm_report_cb::delete(null,errors);
        uvm_report_cb::delete(null,progress_errors);mon.begin_flow_observation(0);reset_fixture();
        mem_access_base_sequence::dcache_owner_generation=saved_owner;
        // 跨真实时钟后的公共编号只能保持单调，不能恢复成更老的saved_sample。
        if(memblock_sync_pkg::dut_sample_seq<saved_sample) memblock_sync_pkg::dut_sample_seq=saved_sample;
        `uvm_info("VEC_ORDERED_MACRO_WAIT_SOFT_PASS",$sformatf("%0d assertions PASS; software-only",checks),UVM_LOW)
    endtask
endclass
class memblock_vector_ordered_macro_wait_soft_vseq extends virtual_base_sequence;
    `uvm_object_utils(memblock_vector_ordered_macro_wait_soft_vseq)
    function new(string name="memblock_vector_ordered_macro_wait_soft_vseq");super.new(name);endfunction
    virtual task body();
        soft_test_vector_ordered_macro_wait_sequence seq;
        seq=soft_test_vector_ordered_macro_wait_sequence::type_id::create("ordered_macro_wait_soft");seq.start(null);
    endtask
endclass
`endif
