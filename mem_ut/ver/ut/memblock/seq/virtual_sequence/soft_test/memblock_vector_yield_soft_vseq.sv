`ifndef MEMBLOCK_VECTOR_YIELD_SOFT_VSEQ__SV
`define MEMBLOCK_VECTOR_YIELD_SOFT_VSEQ__SV
// 软件负向检查仅捕获本用例明确预期的同步交接失效；真实DUT用例不安装此catcher。
class memblock_vector_yield_expected_fatal extends uvm_report_catcher;
    int unsigned count;
    function new(string name="memblock_vector_yield_expected_fatal"); super.new(name); endfunction
    virtual function action_e catch();
        if(get_severity()==UVM_FATAL && get_id()=="VEC_ISSUE_YIELD_HANDOFF") begin
            count++; return CAUGHT;
        end
        return THROW;
    endfunction
endclass

// 只在软件fixture里构造反馈、设置资源及调用回调；不作为真实DUT握手/WB证据。
class soft_test_vector_yield_sequence extends soft_test_vector_issue_sequence;
    `uvm_object_utils(soft_test_vector_yield_sequence)
    memblock_vector_dispatch_xaction stream;
    memblock_vec_issue_item_t older, held, target;
    function new(string name="soft_test_vector_yield_sequence"); super.new(name); endfunction

    // 抽象职责：建立旧store真实反馈handler重入队、年轻load占住指定lane的隔离软件前提。
    function void fixture(input bit partial_replay=0);
        main_control_transaction tr;
        memblock_vector_runtime rt;
        memblock_vector_writeback_handler handler;
        memblock_sync_pkg::dispatch_raw_iq_feedback_t raw;
        memblock_wb_event_t feedback;
        reset_fixture();
        tr=install(0,MEMBLOCK_VEC_FORM_NORMAL,1); tr=install(1);
        route_members(0); route_members(1);
        older=data.vector_unordered_issue_q[0]; held=data.vector_unordered_issue_q[1];
        if(partial_replay) begin
            require(data.reserve_vector_issue(older,0,ctrl.lq_deq_ptr,1),"old store initial reservation");
            accept_item(older,0,10);
            rt=data.vec_runtime_table[0];
            handler=memblock_vector_writeback_handler::type_id::create("yield_feedback");
            raw=memblock_sync_pkg::make_empty_raw_iq_feedback();
            raw.valid=1;raw.vector_feedback=1;raw.sq_valid=1;
            raw.sq_flag=rt.uop[0].sq_start.flag;raw.sq_value=rt.uop[0].sq_start.value;
            raw.sample_seq=11;raw.sample_flush_epoch=rt.activation_flush_epoch;
            raw.is_vec_part_replay=1;raw.vec_replay_mask=5;raw.vec_replay_mb_idx=2;
            require(handler.convert_feedback(raw,feedback) && handler.handle_feedback(feedback),"old store replay handler");
            older=data.vector_unordered_issue_q[data.vector_unordered_issue_q.size()-1];
            require(older.uid==0 && older.replay_seq==1,"replay queue identity");
        end
        stream=memblock_vector_dispatch_xaction::type_id::create("yield_stream");
        memblock_vector_issue_payload::clear(stream); stream.scheduler=scheduler; stream.warn_cycles=6000;
        require(data.reserve_vector_issue(held,0,ctrl.lq_deq_ptr,1),"young load reservation");
        stream.install_lane_item(held,0);
        // 仅限制普通refill的另一lane，便于隔离本次交接的状态变更；fixture-only owner不进入生产恢复。
        data.fixture_install_vector_driver_pending_lane(1,held);
    endfunction

    // 抽象职责：软件夹具用正式资源结算建立可发TAIL，验证年轻DATA让位及独立TAIL记账。
    function void test_tail_yield();
        main_control_transaction tr;
        memblock_vector_runtime rt;
        memblock_vec_issue_item_t tail,young,old_data,found;
        int unsigned qsize;
        reset_fixture();tr=install(0,MEMBLOCK_VEC_FORM_FOF);tr=install(1);tr=install(2);
        route_members(0);route_members(1);route_members(2);
        rt=data.vec_runtime_table[0];
        tail='{uid:0,dynamic_epoch:0,vuopIdx:0,kind:MEMBLOCK_VEC_ISSUE_TAIL,replay_seq:0};
        young=data.vector_unordered_issue_q[0];
        require(!scheduler.find_older_eligible(young,0,0,young,found) || found.kind!=MEMBLOCK_VEC_ISSUE_TAIL,
                "uncompleted FOF manufactured eligible TAIL");
        old_data=tail;old_data.kind=MEMBLOCK_VEC_ISSUE_DATA;
        require(data.reserve_vector_issue(old_data,0,ctrl.lq_deq_ptr,1),"FOF DATA fixture reservation");
        accept_item(old_data,0,10);
        require(data.apply_vector_runtime_event(event_for(MEMBLOCK_VEC_WRITEBACK,0))==MEMBLOCK_VEC_APPLIED,
                "FOF DATA fixture WB");
        for(int unsigned offset=0;offset<rt.range_size;offset++)
            ctrl.settle_vector_entry(0,ctrl.advance_lq_key(rt.uop[0].lq_start,offset),'0);
        ctrl.release_lq(rt.range_size);
        require(data.refresh_vector_tail_eligibility(0,ctrl.lq_deq_ptr,1,1),"released tail fixture not eligible");
        require(scheduler.older_yield_candidate(tail,young),"strictly older owner TAIL rejected");
        require(!scheduler.older_yield_candidate(young,tail),"held TAIL protection lost");
        old_data=tail;old_data.kind=MEMBLOCK_VEC_ISSUE_DATA;
        require(!scheduler.older_yield_candidate(tail,old_data),"same macro TAIL preempted DATA");
        old_data=tail;old_data.dynamic_epoch++;
        require(!scheduler.older_yield_candidate(old_data,young),"stale TAIL became older candidate");
        data.vector_fof_owner_valid=0;
        require(!scheduler.older_yield_candidate(tail,young),"nonowner TAIL became older candidate");
        data.vector_fof_owner_valid=1;
        require(scheduler.find_older_eligible(young,0,0,young,found) && data.vector_same_issue_item(found,tail),
                "eligible TAIL missing from yield search");
        require(!scheduler.find_older_eligible(young,1,1,tail,found),"excluded TAIL selected twice");
        // 跨类型候选择老两个方向，不能把已held TAIL保护误用为候选保护。
        require(scheduler.strict_macro_older(tail,young) && !scheduler.strict_macro_older(young,tail),
                "cross-kind macro age direction wrong");
        stream=memblock_vector_dispatch_xaction::type_id::create("tail_yield_stream");
        memblock_vector_issue_payload::clear(stream);stream.scheduler=scheduler;stream.warn_cycles=6000;
        require(data.reserve_vector_issue(young,0,ctrl.lq_deq_ptr,1),"young lane0 fixture");
        stream.install_lane_item(young,0);
        young=data.vector_unordered_issue_q[1];
        require(data.reserve_vector_issue(young,1,ctrl.lq_deq_ptr,1),"young lane1 fixture");
        stream.install_lane_item(young,1);qsize=data.vector_issue_queue_size();
        require(stream.dispatch_lane_yield(0),"older TAIL could not reclaim pending lane");
        require(!stream.dispatch_lane_yield(1),"two lanes froze same TAIL");
        stream.memblock_dispatch_yielded_mask[0]=1;stream.dispatch_sample_complete();
        require(data.vector_issue_queue_size()==qsize && data.vec_runtime_table[1].uop[0].fire_count==0 &&
                !data.vec_runtime_table[1].uop[0].send_reserved && stream.idle_count==1,
                "TAIL yield fabricated DATA fire or progress");
        stream.dispatch_refill();
        require(stream.item_by_lane[0].kind==MEMBLOCK_VEC_ISSUE_TAIL && rt.fof_tail_reserved &&
                stream.item_by_lane[1].uid==2,"TAIL handoff changed other lane");
        require(!stream.dispatch_lane_yield(0),"installed TAIL was withdrawn");
        stream.memblock_dispatch_fired_mask[0]=1;stream.memblock_dispatch_fire_sample[0]=20;
        stream.dispatch_sample_complete();
        require(rt.fof_tail_issued && rt.fof_tail_fire_seen && rt.fof_tail_fire_sample==20 &&
                rt.written_back_count==1 && data.vector_issue_queue_size()==qsize,
                "TAIL fire used DATA candidate or completion count");
        `uvm_info("VEC_TAIL_YIELD_SOFT","owner, age, eligibility, dedup and real fire boundaries PASS",UVM_LOW)
    endfunction

    virtual task body();
        vecissue_agent_agent_xaction generic;
        memblock_vector_yield_expected_fatal fatal_catcher;
        memblock_vec_issue_item_t alternate;
        main_control_transaction tr;
        int unsigned queue_size;
        seq_csr_common::init(); data=common_data_transaction::get();
        ctrl=lsq_ctrl_model::get();scheduler=memblock_vector_issue_scheduler::type_id::create("yield_scheduler");

        test_tail_yield();
        fixture(1); queue_size=data.vector_issue_queue_size();
        require(stream.dispatch_lane_yield(0),"bound old partial replay must displace young load");
        stream.memblock_dispatch_yielded_mask[0]=1; stream.dispatch_sample_complete();
        require(data.vector_issue_queue_size()==queue_size && !data.vec_runtime_table[1].uop[0].send_reserved &&
                data.vec_runtime_table[1].uop[0].fire_count==0 && stream.idle_count==1,
                "yield fabricated fire/replay/progress or consumed young candidate");
        stream.dispatch_refill();
        require(stream.occupied[0] && stream.item_by_lane[0].uid==0 &&
                stream.item_by_lane[0].replay_seq==1 && data.vec_runtime_table[0].uop[0].send_reserved &&
                data.vec_runtime_table[0].uop[0].send_lane==0 && data.vec_runtime_table[0].uop[0].replay_mask==5,
                "forced replay target lost identity/lane/mask");
        stream.memblock_dispatch_fired_mask[0]=1;stream.memblock_dispatch_fire_sample[0]=12;
        stream.dispatch_sample_complete();
        require(data.vector_issue_queue_size()==1 && data.vec_runtime_table[0].uop[0].fire_count==2 &&
                data.vec_runtime_table[1].uop[0].fire_count==0,"real fire consumed wrong candidate");
        `uvm_info("VEC_YIELD_SOFT","partial replay handoff and real fire PASS",UVM_LOW)

        fixture();
        require(!scheduler.find_older_eligible(older,0,0,held,target),"younger or same candidate accepted as older");
        alternate=older;alternate.dynamic_epoch++;
        require(!scheduler.older_data(alternate,held),"stale epoch accepted");
        data.vec_runtime_table[0].uop[0].send_lane_valid=1;data.vec_runtime_table[0].uop[0].send_lane=1;
        require(!stream.dispatch_lane_yield(0),"wrong-lane replay displaced request");
        stream.item_by_lane[0].kind=MEMBLOCK_VEC_ISSUE_TAIL;
        require(!stream.dispatch_lane_yield(0),"TAIL was withdrawn");
        generic=vecissue_agent_agent_xaction::type_id::create("generic");
        require(!generic.dispatch_lane_yield(0),"generic agent default changed");
        `uvm_info("VEC_YIELD_SOFT","identity lane TAIL and generic boundaries PASS",UVM_LOW)

        fixture();data.global_stop_prepare_requested=1;
        require(!stream.dispatch_lane_yield(0),"stop prepare opened yield");data.global_stop_prepare_requested=0;
        data.global_stop_requested=1;require(!stream.dispatch_lane_yield(0),"stop opened yield");data.global_stop_requested=0;
        data.flush_in_progress=1;require(!stream.dispatch_lane_yield(0),"flush opened yield");data.flush_in_progress=0;
        require(stream.dispatch_lane_yield(0),"cleared admission gate stayed blocked");
        // 第二lane面对同一候选时必须按完整身份去重。
        stream.occupied[1]=1;stream.item_by_lane[1]=held;
        require(!stream.dispatch_lane_yield(1),"two lanes froze same old target");
        `uvm_info("VEC_YIELD_SOFT","admission and frozen-target dedup PASS",UVM_LOW)

        fixture();
        // 环形ROB跨界比较，只修改软件runtime；不向DUT伪造ROB事件。
        data.vec_runtime_table[0].rob_key.flag=0;data.vec_runtime_table[0].rob_key.value=`MEMBLOCK_DUT_ROB_SIZE-1;
        data.vec_runtime_table[1].rob_key.flag=1;data.vec_runtime_table[1].rob_key.value=0;
        // live资格同时校验状态表和活动ROB映射；软件fixture必须成套迁移身份。
        data.uid_by_active_rob.delete();
        for(int unsigned uid=0;uid<2;uid++) begin
            data.get_status(uid).robIdx_flag=data.vec_runtime_table[uid].rob_key.flag;
            data.get_status(uid).robIdx_value=data.vec_runtime_table[uid].rob_key.value;
            data.uid_by_active_rob[rob_order_util::rob_to_map_key(data.vec_runtime_table[uid].rob_key)]=uid;
        end
        require(scheduler.older_data(older,held) && !scheduler.older_data(held,older),"ROB wrap reversed age");
        reset_fixture();tr=install(0,MEMBLOCK_VEC_FORM_NORMAL,0,1);route_members(0);
        older=data.vector_unordered_issue_q[0];held=data.vector_unordered_issue_q[1];
        require(scheduler.older_data(older,held) && !scheduler.older_data(held,older),"same macro DATA age reversed");
        `uvm_info("VEC_YIELD_SOFT","ROB wrap and same-macro DATA order PASS",UVM_LOW)

        reset_fixture();
        tr=install(0,MEMBLOCK_VEC_FORM_NORMAL,0,1,4,0,MEMBLOCK_VEC_MODE_INDEXED_ORDERED);
        tr=install(1);route_members(0);route_members(1);
        held=data.vector_unordered_issue_q[0];
        older=data.vector_ordered_issue_q[1];
        require(!scheduler.eligible(older,0),"ordered successor ignored unreleased LQ head");
        require(data.reserve_vector_issue(data.vector_ordered_issue_q[0],1,ctrl.lq_deq_ptr,1),
                "ordered head reservation fixture");
        require(!scheduler.find_older_eligible(held,0,0,older,target),"blocked ordered successor became yield target");
        reset_fixture();tr=install(0,MEMBLOCK_VEC_FORM_FOF);tr=install(1);
        route_members(0);route_members(1);
        held=data.vector_unordered_issue_q[data.vector_unordered_issue_q.size()-1];
        ctrl.lq_deq_ptr=ctrl.advance_lq_key(ctrl.lq_deq_ptr,1);
        require(!scheduler.find_older_eligible(held,0,0,older,target),"FOF without matching LQ head became target");
        `uvm_info("VEC_YIELD_SOFT","ordered and FOF head gates PASS",UVM_LOW)

        fixture();stream.memblock_dispatch_canceled_mask[0]=1;stream.dispatch_sample_complete();
        require(data.vector_issue_queue_size()==1 && !data.vec_runtime_table[1].uop[0].send_reserved,
                "cancellation failed to delete candidate");
        fixture();require(stream.dispatch_lane_yield(0),"invalid target fixture");
        stream.memblock_dispatch_yielded_mask[0]=1;stream.dispatch_sample_complete();
        // 丢失目标是同步交接合同错误，必须fatal，不能随机选取其他候选掩盖错误。
        data.vec_runtime_table[0].dynamic_epoch++;
        fatal_catcher=new();uvm_report_cb::add(null,fatal_catcher);
        stream.dispatch_refill();uvm_report_cb::delete(null,fatal_catcher);
        require(fatal_catcher.count>0,"invalid frozen target silently fell back");
        `uvm_info("VEC_YIELD_SOFT","cancel deletion and invalid-target fatal PASS",UVM_LOW)
        reset_fixture();
        `uvm_info("VEC_YIELD_SOFT_PASS",$sformatf("%0d assertions PASS; software-only",checks),UVM_LOW)
    endtask
endclass

class memblock_vector_yield_soft_vseq extends virtual_base_sequence;
    `uvm_object_utils(memblock_vector_yield_soft_vseq)
    function new(string name="memblock_vector_yield_soft_vseq");super.new(name);endfunction
    virtual task body();
        soft_test_vector_yield_sequence seq;
        seq=soft_test_vector_yield_sequence::type_id::create("yield_soft");seq.start(null);
    endtask
endclass
`endif
