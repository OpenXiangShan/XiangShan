`ifndef MEMBLOCK_VECTOR_TERMINAL_DRAIN_SOFT_VSEQ__SV
`define MEMBLOCK_VECTOR_TERMINAL_DRAIN_SOFT_VSEQ__SV
// 仅软件负向fixture捕获预期mid-tail reset；真实DUT回归不注册此catcher。
class vector_terminal_expected_reset extends uvm_report_catcher;
    int unsigned expected,caught;
    function new(string name="vector_terminal_expected_reset");super.new(name);endfunction
    virtual function action_e catch();
        if(expected>0 && get_severity()==UVM_ERROR && get_id()=="VEC_TERMINAL_RESET" &&
           uvm_is_match("vector terminal drain invalidated:*",get_message())) begin
            expected--;caught++;return CAUGHT;
        end
        return THROW;
    endfunction
endclass

// 抽象职责：人工建立末尾状态并消费正式flush/snapshot入口，不发送RTL激励、不冒充WB/deq。
class soft_test_vector_terminal_drain_sequence extends soft_test_vector_issue_sequence;
    `uvm_object_utils(soft_test_vector_terminal_drain_sequence)
    dcache_mem__access_base_sequence model;
    memblock_vector_terminal_shared_memory_reader reader;
    vector_terminal_expected_reset reset_catcher;
    memblock_flushsb_req_t req;
    function new(string name="soft_test_vector_terminal_drain_sequence");super.new(name);endfunction
    // 只消费无DUT请求的软件fixture期间的背景空采样；不清raw版本、不改生产队列限制。
    // 出现真实deq/cancel/rollback即失败，不能丢掉真实事件冒充测试通过。
    function void consume_idle_monitor_records();
        memblock_sync_pkg::dispatch_raw_cancel_snapshot_t cancel_raw;
        memblock_sync_pkg::dispatch_raw_ctrl_t ctrl_raw;
        while(memblock_sync_pkg::pop_raw_cancel_snapshot(cancel_raw))
            require(cancel_raw.lq_deq_count==0 && cancel_raw.sq_deq_count==0 &&
                    cancel_raw.lq_cancel_count==0 && cancel_raw.sq_cancel_count==0,
                    "unexpected DUT activity in software terminal fixture");
        while(memblock_sync_pkg::pop_raw_ctrl(ctrl_raw))
            require(ctrl_raw.lq_deq==0 && ctrl_raw.sq_deq==0 && !ctrl_raw.memory_violation_valid &&
                    ctrl_raw.load_mmio_valid==0 && !ctrl_raw.store_mmio_valid,
                    "unexpected semantic ctrl event in software terminal fixture");
    endfunction
    task elapse(input int unsigned nanoseconds);
        repeat(nanoseconds) begin #1ns;consume_idle_monitor_records();end
    endtask
    function void fixture(input bit vector_mode=1);
        data.reset_all_tables(1);
        // 人工终态只用于软件fixture；main_table_ready保持0，避免启动无关真实建表服务。
        data.dispatch_progress.terminal_done_uid=1;
        data.vector_terminal_required=vector_mode;
        memblock_sync_pkg::dispatch_real_smoke_active=1;
        reader=new();data.vector_terminal_memory_reader=reader;
        model=new("software_terminal_model");
        require(data.runtime_drain_complete(),"terminal software fixture not drained");
    endfunction
    function void begin_tail();
        data.request_global_stop_if_done();
        require(data.vector_terminal_started && data.vector_terminal_flush_enqueued &&
                data.flushsb_req_q.size()==1 && !data.is_global_stop_requested(),"one final flush not enqueued");
        repeat(4) data.request_global_stop_if_done();
        require(data.flushsb_req_q.size()==1,"final flush enqueued more than once");
        data.reset_global_stop_prepare();
        require(data.is_vector_terminal_drain_active(),"prepare reset reopened autonomous Probe admission");
    endfunction
    function void attach_and_send(input bit monitor_first=0);
        memblock_sync_pkg::memblock_control_level_observation_t observation;
        memblock_sync_pkg::dispatch_raw_ctrl_t raw;
        require(data.try_pop_flushsb_request(req),"final flush consumer could not pop");
        if(monitor_first)
            memblock_sync_pkg::publish_control_sb_is_empty_observation(1,
                memblock_sync_pkg::peek_current_dut_global_sample());
        data.mark_flushsb_request_attached_to_lsqcommit_xaction(req,1);
        raw=memblock_sync_pkg::make_empty_raw_ctrl();raw.sb_is_empty=1;raw.cycle=$time;
        raw.sb_is_empty_observation_seq='1;
        data.update_sb_is_empty(raw);
        require(!data.vector_terminal_flush_done,"attach/old high completed final flush");
        data.mark_flushsb_request_driver_sendover(req,1);
        if(!monitor_first)
            memblock_sync_pkg::publish_control_sb_is_empty_observation(1,
                memblock_sync_pkg::peek_current_dut_global_sample());
        void'(memblock_sync_pkg::get_latest_control_sb_is_empty_observation(observation));
        raw.cycle=$time;raw.sb_is_empty_observation_seq=observation.observation_seq+1;
        data.update_sb_is_empty(raw);
        require(!data.vector_terminal_flush_done && data.flushsb_waiting_empty,
                "same-edge pre-drive high completed final flush");
    endfunction
    task complete_flush();
        memblock_sync_pkg::dispatch_raw_ctrl_t raw;
        elapse(5);
        raw=memblock_sync_pkg::make_empty_raw_ctrl();raw.sb_is_empty=1;raw.cycle=$time;
        raw.sb_is_empty_observation_seq=data.active_flushsb_req.sb_is_empty_observation_seq_at_sendover+1;
        data.update_sb_is_empty(raw);
        require(data.vector_terminal_flush_done && !data.flushsb_request_pending(),
                "strictly later empty observation did not complete final flush");
    endtask
    task mature_quiet();
        data.request_global_stop_if_done();
        require(data.is_global_stop_prepare_requested() && !data.is_global_stop_requested(),"prepare did not start after final flush");
        elapse(1005);
        data.note_global_stop_prepare_responder_sample(1);
        data.note_global_stop_prepare_responder_sample(0);
        memblock_sync_pkg::publish_control_sb_is_empty_observation(1,
            memblock_sync_pkg::peek_current_dut_global_sample());
        require(data.vector_terminal_map_check_requested(),"final audit candidate did not mature");
    endtask
    function void publish_idle(input bit channel_fire=0);
        model.publish_vector_terminal_snapshot(data,memblock_sync_pkg::peek_current_dut_global_sample(),
                                               0,0,0,0,channel_fire);
    endfunction
    function void check_protocol_owners();
        dcache_mem__access_base_sequence::dcache_response_record_t response_record;
        dcache_mem__access_base_sequence::dcache_grant_ack_record_t grant_record;
        dcache_mem__access_base_sequence::dcache_hint_record_t hint_record;
        dcache_mem__access_base_sequence::dcache_probe_record_t probe_record;
        for(int unsigned scenario=0;scenario<19;scenario++) begin
            model.clear_runtime_state(1);
            response_record='{default:'0};grant_record='{default:'0};
            hint_record='{default:'0};probe_record='{default:'0};
            case(scenario)
                0:model.current_d_valid=1;
                1:model.dcache_rsp_timer_active=1;
                2:model.dcache_rsp_q.push_back(response_record);
                3:model.grant_ack_wait_q.push_back(grant_record);
                4:model.dcache_hint_q.push_back(hint_record);
                5:model.probe_b_hold_valid=1;
                6:model.probe_record_q.push_back(probe_record);
                7:model.c_assembly_owner=dcache_mem__access_base_sequence::DCACHE_C_OWNER_RELEASE;
                8:model.c_assembly_response_reserved=1;
                9:model.cbo_context_valid=1;
                10:model.cbo_response_reserved=1;
                11:model.pending_cbo_probe_valid=1;
                12:model.deferred_response_reservation_count=1;
                13:model.grant_sink_reserved[0]=1;
                14:model.a_accept_armed=1;
                15:model.c_accept_armed=1;
                16:model.pre_stop_a_snapshot_valid=1;
                17:model.l2_flush_state=dcache_mem__access_base_sequence::DCACHE_L2_FLUSH_DRAIN;
                18:model.l2_flush_snapshot_line_q.push_back(0);
            endcase
            require(!model.vector_terminal_protocol_idle(0,0,0,0),$sformatf("protocol owner scenario %0d bypassed terminal gate",scenario));
        end
        model.clear_runtime_state(1);
        require(!model.vector_terminal_protocol_idle(1,0,0,0),"A.valid not gated");
        require(!model.vector_terminal_protocol_idle(0,1,0,0),"C.valid not gated");
        require(!model.vector_terminal_protocol_idle(0,0,1,0),"E.valid not gated");
        require(!model.vector_terminal_protocol_idle(0,0,0,1),"L2 flush not gated");
        require(model.vector_terminal_protocol_idle(0,0,0,0),"empty model rejected");
    endfunction
    virtual task body();
        dcache_mem__access_base_sequence::dcache_cached_line_record_t line_record;
        mem_access_base_sequence::shared_mem_write_event_t write_event;
        main_control_transaction tr;
        bit saved_real_smoke;
        bit saved_control_active;
        int unsigned saved_control_epoch;
        seq_csr_common::init();data=common_data_transaction::get();ctrl=lsq_ctrl_model::get();
        saved_real_smoke=memblock_sync_pkg::dispatch_real_smoke_active;
        reset_catcher=new();uvm_report_cb::add(null,reset_catcher);
        require(!memblock_sync_pkg::control_runtime_handshake_active(),"run topology0 fixture with default cfg");
        reset_fixture();tr=install(0);
        require(data.vector_terminal_required,"successful vector activation did not latch terminal requirement");
        data.main_table_ready=0;data.vec_runtime_table.delete();data.uid_by_active_rob.delete();
        require(data.vector_terminal_required,"runtime deletion erased terminal requirement");

        fixture();check_protocol_owners();
        for(int unsigned order=0;order<2;order++) begin
            fixture();begin_tail();attach_and_send(order);complete_flush();
            require(data.vector_terminal_flush_done,"freshness order case did not complete");
        end
        // 旧标量普通flush不受新增严格边沿分支影响。
        fixture(0);
        data.push_flushsb_request();require(data.try_pop_flushsb_request(req),"ordinary flush pop failed");
        data.mark_flushsb_request_attached_to_lsqcommit_xaction(req,1);
        data.mark_flushsb_request_driver_sendover(req,1);
        begin
            memblock_sync_pkg::dispatch_raw_ctrl_t raw;
            raw=memblock_sync_pkg::make_empty_raw_ctrl();raw.sb_is_empty=1;raw.cycle=$time;
            raw.sb_is_empty_observation_seq=data.active_flushsb_req.sb_is_empty_observation_seq_at_sendover+1;
            data.update_sb_is_empty(raw);
            require(!data.flushsb_request_pending(),"ordinary flush semantics changed");
        end
        data.request_global_stop_if_done();elapse(1005);
        data.note_global_stop_prepare_responder_sample(1);data.note_global_stop_prepare_responder_sample(0);
        data.request_global_stop_if_done();
        require(data.is_global_stop_requested() && !data.vector_terminal_started && data.flushsb_req_q.size()==0,
                "scalar completion gained a vector tail flush");

        fixture();begin_tail();attach_and_send();complete_flush();
        publish_idle();require(model.vector_terminal_map_scan_count==0,"map scanned before quiet maturity");
        mature_quiet();
        line_record='{deferred_acquire:null,default:'0};line_record.line_addr=48'h80000000;line_record.alias_valid=1;
        line_record.lifecycle_state=dcache_mem__access_base_sequence::DCACHE_LINE_ACTIVE;
        model.cached_line_by_addr[48'h80000000]=line_record;
        publish_idle();require(data.vector_terminal_snapshot_ready,"ACTIVE resident cache line blocked tail completion");
        repeat(10) begin elapse(5);publish_idle();end
        require(model.vector_terminal_map_scan_count==1,"stable ready map scanned on every sample");
        memblock_sync_pkg::publish_control_sb_is_empty_observation(1,memblock_sync_pkg::peek_current_dut_global_sample());
        data.vector_terminal_snapshot_sample--;
        require(!data.vector_terminal_can_commit_stop(),"old DCache sample authorized stop");publish_idle();
        write_event='{default:'0};mem_access_base_sequence::uncache_write_batch.push_back(write_event);
        require(!data.vector_terminal_can_commit_stop(),"same-sample late Uncache writer bypassed stop gate");
        mem_access_base_sequence::uncache_write_batch.delete();
        data.request_global_stop_if_done();require(data.is_global_stop_requested(),"fully drained vector did not stop");

        fixture();begin_tail();attach_and_send();complete_flush();mature_quiet();
        line_record.alias_valid=0;model.cached_line_by_addr[48'h80000000]=line_record;
        publish_idle();repeat(10) begin elapse(5);publish_idle();end
        require(!data.vector_terminal_snapshot_ready && model.vector_terminal_map_scan_count==1,
                "stable failed map was ignored or repeatedly scanned");

        // 真实活动使末尾audit缓存失效；必须重新跨过原quiet窗口再扫描。
        data.note_global_stop_prepare_activity();
        publish_idle(1);
        require(!model.vector_terminal_map_cached && model.vector_terminal_map_scan_count==1,
                "channel activity did not invalidate audit or scanned before quiet");
        line_record.alias_valid=1;model.cached_line_by_addr[48'h80000000]=line_record;
        repeat(10) begin elapse(5);publish_idle();end
        require(model.vector_terminal_map_scan_count==1,"audit rescanned within renewed quiet window");
        elapse(1005);
        data.note_global_stop_prepare_responder_sample(1);data.note_global_stop_prepare_responder_sample(0);
        publish_idle();
        require(data.vector_terminal_snapshot_ready && model.vector_terminal_map_scan_count==2,
                "renewed quiet window did not recheck corrected map");
        repeat(10) begin elapse(5);publish_idle();end
        require(model.vector_terminal_map_scan_count==2,"renewed stable map rescanned every sample");

        for(int unsigned stage=0;stage<3;stage++) begin
            fixture();begin_tail();
            if(stage>0) attach_and_send();
            if(stage>1) complete_flush();
            reset_catcher.expected=1;data.invalidate_vector_terminal_drain("software physical reset");
            require(reset_catcher.expected==0 && data.vector_terminal_invalid && data.vector_terminal_started &&
                    !data.vector_terminal_flush_done && !data.vector_terminal_snapshot_valid,
                    "topology0 mid-tail reset reused completion or reopened Probe");
            require(!data.vector_terminal_can_commit_stop(),"invalid tail authorized stop");
        end
        fixture();begin_tail();attach_and_send();complete_flush();
        memblock_sync_pkg::clear_raw_monitor_queues();reset_catcher.expected=1;
        require(!data.vector_terminal_can_commit_stop() && reset_catcher.expected==0 && data.vector_terminal_invalid,
                "raw version changed without invalidating tail intent");
        // 仅软件fixture瞬时构造active control身份；无时钟等待，随后恢复原拓扑字段。
        fixture();
        saved_control_active=memblock_sync_pkg::control_worker_topology_active;
        saved_control_epoch=memblock_sync_pkg::control_reset_epoch;
        memblock_sync_pkg::control_worker_topology_active=1;
        memblock_sync_pkg::control_reset_epoch=(saved_control_epoch==0)?1:saved_control_epoch;
        begin_tail();
        require(data.vector_terminal_identity.control_active &&
                data.vector_terminal_identity.control_epoch==memblock_sync_pkg::control_reset_epoch,
                "active control epoch was not captured");
        memblock_sync_pkg::control_reset_epoch++;
        reset_catcher.expected=1;
        require(!data.check_vector_terminal_identity() && reset_catcher.expected==0 && data.vector_terminal_invalid,
                "active control epoch change reused old tail request");
        memblock_sync_pkg::control_worker_topology_active=saved_control_active;
        memblock_sync_pkg::control_reset_epoch=saved_control_epoch;
        require(reset_catcher.caught==5,"expected reset classifications missing");
        uvm_report_cb::delete(null,reset_catcher);
        data.reset_all_tables(1);memblock_sync_pkg::dispatch_real_smoke_active=saved_real_smoke;
        `uvm_info("VEC_TERMINAL_SOFT_PASS",$sformatf("%0d assertions PASS; software-only; 5 expected reset errors",checks),UVM_LOW)
    endtask
endclass
class memblock_vector_terminal_drain_soft_vseq extends virtual_base_sequence;
    `uvm_object_utils(memblock_vector_terminal_drain_soft_vseq)
    function new(string name="memblock_vector_terminal_drain_soft_vseq");super.new(name);endfunction
    virtual task body();
        soft_test_vector_terminal_drain_sequence seq;
        seq=soft_test_vector_terminal_drain_sequence::type_id::create("terminal_soft");seq.start(null);
    endtask
endclass
`endif
