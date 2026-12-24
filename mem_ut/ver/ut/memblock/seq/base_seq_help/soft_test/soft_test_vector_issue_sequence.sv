`ifndef SOFT_TEST_VECTOR_ISSUE_SEQUENCE__SV
`define SOFT_TEST_VECTOR_ISSUE_SEQUENCE__SV
// 仅本软件测试显式武装一次对应fatal；其他ID及未武装报告仍原样失败。
class soft_test_vector_feedback_expected_fatal extends uvm_report_catcher;
    string expected_id;
    bit armed;
    int unsigned caught;
    function new(string name="soft_test_vector_feedback_expected_fatal"); super.new(name); endfunction
    virtual function action_e catch();
        if (armed && get_severity()==UVM_FATAL && get_id()==expected_id) begin
            armed=0; caught++;
            return CAUGHT;
        end
        return THROW;
    endfunction
endclass

// 抽象职责：调用正式scheduler/payload/fire入口验证第六章，不驱动DUT、不伪装真实反馈。
// 人工LQ进度、WB/replay事件仅用于软件专项；不作为RTL或第八章协议通过依据。
class soft_test_vector_issue_sequence extends soft_test_vector_runtime_sequence;
    `uvm_object_utils(soft_test_vector_issue_sequence)
    memblock_vector_issue_scheduler scheduler;
    lsq_ctrl_model ctrl;
    function new(string name="soft_test_vector_issue_sequence"); super.new(name); endfunction

    function void reset_fixture();
        data.reset_all_tables(8); ctrl.reset();
    endfunction

    function void route_members(input memblock_uid_t uid);
        // context专项直接复用此fixture而不执行body，账本句柄也必须在使用入口绑定。
        if(ctrl==null) ctrl=lsq_ctrl_model::get();
        foreach(data.vec_runtime_table[uid].uop[i]) begin
            // 人工调用正式资源账本建立归属，才能验证ordered-load的head资格。
            ctrl.commit_vector_launch(uid,i,ctrl.lq_enq_ptr,ctrl.sq_enq_ptr);
            data.sample_vector_allocation(uid,data.get_status(uid).dynamic_epoch,i,1,1);
            require(data.route_vector_member(uid,0,i),"member routing failed");
            require(data.route_vector_member(uid,0,i),"duplicate routing failed");
        end
    endfunction

    function void accept_item(input memblock_vec_issue_item_t item, input int unsigned lane,
                              input longint unsigned sample_seq);
        require(data.mark_vector_issue_fire(item,lane,sample_seq)==MEMBLOCK_VEC_APPLIED,
                "reserved item did not become an actual issue");
        require(data.mark_vector_issue_fire(item,lane,sample_seq)==MEMBLOCK_VEC_DUPLICATE,
                "same fire was counted twice");
    endfunction

    // 抽象职责：验证跨池共同仲裁、跳过同UID被阻塞成员、发送保留以及逐路记账。
    function void test_pool_selection();
        main_control_transaction tr;
        memblock_vec_issue_item_t items[$], more[$];
        int unsigned lanes[$], more_lanes[$];
        int ordered_slot;
        memblock_rob_key_t pending_rob_key;
        reset_fixture();
        tr=install(0,MEMBLOCK_VEC_FORM_NORMAL,0,1,4,0,MEMBLOCK_VEC_MODE_INDEXED_ORDERED);
        tr=install(1); route_members(0); route_members(1);
        require(data.vector_ordered_issue_q.size()==2 && data.vector_unordered_issue_q.size()==1,
                "semantic pool classification or initial-route dedup failed");
        require(!data.vec_runtime_table[0].uop[0].send_lane_valid,
                "initial route bound a physical lane");
        scheduler.select_batch(items,lanes);
        require(items.size()==2 && lanes[0]!=lanes[1],"two pools did not share two distinct lanes");
        require(items[0].uid!=items[1].uid,"blocked ordered successor was selected");
        ordered_slot=items[0].uid==0 ? 0 : 1;
        require(items[ordered_slot].vuopIdx==0 && data.vector_issue_queue_size()==3 &&
                !data.vec_runtime_table[0].uop[0].issue_accepted,
                "reservation consumed a candidate or fabricated fire");
        scheduler.select_batch(more,more_lanes);
        require(more.size()==0,"reserved items were selected again");
        accept_item(items[ordered_slot],lanes[ordered_slot],1);
        require(data.vector_issue_queue_size()==2 && data.vec_runtime_table[0].outstanding_count==1 &&
                data.vec_runtime_table[1].outstanding_count==0,
                "first lane accounting waited for the other lane");
        scheduler.select_batch(more,more_lanes);
        require(more.size()==0,"ordered successor bypassed the unreleased LQ head");
        // 异常WB也不应锁死后继；必须先等真实资源结算推进head。这里只人工模拟该结算。
        emit(event_for(MEMBLOCK_VEC_FAULT,0,0));
        scheduler.select_batch(more,more_lanes);
        require(more.size()==0,"fault WB alone advanced ordered LQ eligibility");
        for(int unsigned offset=0;offset<data.vec_runtime_table[0].range_size;offset++)
            ctrl.settle_vector_entry(0,ctrl.advance_lq_key(data.vec_runtime_table[0].uop[0].lq_start,offset),'0);
        ctrl.release_lq(data.vec_runtime_table[0].range_size);
        // 当前批次的另一lane仍被占用；独立补充不在首版实现范围。
        data.install_vector_driver_pending_lane(lanes[1-ordered_slot],items[1-ordered_slot]);
        pending_rob_key=data.vector_driver_pending_owner[lanes[1-ordered_slot]].rob_key;
        scheduler.select_batch(more,more_lanes);
        require(more.size()==1 && more[0].uid==0 && more[0].vuopIdx==1 &&
                more_lanes[0]==lanes[ordered_slot],"ordered eligibility or free-lane matching failed");
        accept_item(items[1-ordered_slot],lanes[1-ordered_slot],2);
        data.clear_vector_driver_pending_lane(lanes[1-ordered_slot],items[1-ordered_slot],
                                              pending_rob_key);
        accept_item(more[0],more_lanes[0],3);
    endfunction

    // 抽象职责：ordered-store不等待前项正常WB或SQ出队，异常也允许后继继续执行。
    function void test_ordered_store_forward_progress();
        main_control_transaction tr;
        memblock_vec_issue_item_t items[$];
        int unsigned lanes[$];
        reset_fixture();
        tr=install(0,MEMBLOCK_VEC_FORM_NORMAL,1,1,4,0,MEMBLOCK_VEC_MODE_INDEXED_ORDERED);
        route_members(0);
        scheduler.select_batch(items,lanes);
        require(items.size()==1 && items[0].vuopIdx==0,"ordered store initial order lost");
        accept_item(items[0],lanes[0],1);
        emit(event_for(MEMBLOCK_VEC_FAULT,0,0));
        require(!data.vector_fault_commit_ready(0),"ordered fault redirected before remaining DATA result");
        scheduler.select_batch(items,lanes);
        require(items.size()==1 && items[0].vuopIdx==1 &&
                data.vec_runtime_table[0].released_count==0,
                "ordered store successor waited for normal WB or SQ release");
        accept_item(items[0],lanes[0],2);
        emit(event_for(MEMBLOCK_VEC_WRITEBACK,0,1));
        require(data.vector_fault_commit_ready(0),"all final DATA results did not open fault recovery");
    endfunction

    // 软件专项：普通store的fault、IQ成功反馈、部分重发都不能提前结束宏级结果收集。
    // 三类非ordered寻址复用正式候选/反馈入口，最终WB齐备才允许自身fault redirect。
    function void test_unordered_store_fault_results();
        memblock_vec_mode_e modes[3]='{MEMBLOCK_VEC_MODE_UNIT_STRIDE,
            MEMBLOCK_VEC_MODE_STRIDED,MEMBLOCK_VEC_MODE_INDEXED_UNORDERED};
        foreach(modes[m]) begin
            main_control_transaction tr;
            memblock_vector_runtime rt;
            memblock_vec_issue_item_t items[$];
            memblock_vector_writeback_handler handler;
            memblock_sync_pkg::dispatch_raw_iq_feedback_t raw;
            memblock_wb_event_t feedback;
            int unsigned lanes[$], retry_idx, other_idx;
            reset_fixture();
            tr=install(0,MEMBLOCK_VEC_FORM_NORMAL,1,1,4,0,modes[m]);
            rt=data.vec_runtime_table[0]; route_members(0);
            scheduler.select_batch(items,lanes);
            require(items.size()==2,"unordered store fixture needs two DATA");
            retry_idx=items[0].vuopIdx; other_idx=items[1].vuopIdx;
            foreach(items[i]) accept_item(items[i],lanes[i],1);
            emit(event_for(MEMBLOCK_VEC_FAULT,0,other_idx));
            require(!data.vector_fault_commit_ready(0),"unordered fault redirected with outstanding DATA");
            handler=memblock_vector_writeback_handler::type_id::create("unordered_fault_feedback");
            raw=memblock_sync_pkg::make_empty_raw_iq_feedback();
            raw.valid=1; raw.vector_feedback=1; raw.sq_valid=1;
            raw.sq_flag=rt.uop[retry_idx].sq_start.flag;
            raw.sq_value=rt.uop[retry_idx].sq_start.value;
            raw.sample_seq=2; raw.sample_flush_epoch=rt.activation_flush_epoch;
            raw.is_vec_part_replay=1; raw.vec_replay_mask=1; raw.vec_replay_mb_idx=2;
            require(handler.convert_feedback(raw,feedback) && handler.handle_feedback(feedback),
                    "remaining store feedback did not return DATA to original issue pool");
            require(!data.vector_fault_commit_ready(0),"unordered fault ignored pending replay");
            scheduler.select_batch(items,lanes);
            require(items.size()==1 && items[0].vuopIdx==retry_idx,
                    "fault prevented remaining unordered store replay");
            accept_item(items[0],lanes[0],3);
            require(!data.vector_fault_commit_ready(0),"replay fire replaced final DATA result");
            emit(event_for(MEMBLOCK_VEC_WRITEBACK,0,retry_idx));
            require(data.vector_fault_commit_ready(0) && rt.released_count==0 &&
                    !data.get_status(0).rob_commit,
                    "all final store results must open recovery without fabricating release/commit");
        end
    endfunction

    // 软件专项：部分入队load在真实资源结算后异常terminal，应越过其admission前缀。
    // 未入队DATA保持未入队，不补ENQUEUE/WB或额外资源释放事件。
    function void test_partial_fault_terminal_admission();
        main_control_transaction tr;
        memblock_vector_runtime rt;
        memblock_vec_issue_item_t items[$];
        int unsigned lanes[$];
        reset_fixture(); tr=install(0,MEMBLOCK_VEC_FORM_NORMAL,0,2,8);
        rt=data.vec_runtime_table[0];
        ctrl.commit_vector_launch(0,0,ctrl.lq_enq_ptr,ctrl.sq_enq_ptr);
        data.sample_vector_allocation(0,0,0,1,1);
        scheduler.select_batch(items,lanes);
        require(items.size()==1,"partial load fixture must issue exactly one admitted DATA");
        accept_item(items[0],lanes[0],2);
        emit(event_for(MEMBLOCK_VEC_FAULT));
        emit(event_for(MEMBLOCK_VEC_CANCEL));
        for(int unsigned i=0;i<rt.range_size;i++)
            ctrl.settle_vector_entry(0,ctrl.advance_lq_key(rt.uop[0].lq_start,i),'0);
        ctrl.release_lq(rt.range_size);
        data.get_status(0).rob_commit=1;
        data.try_retire_committed_uid(0);
        require(data.get_status(0).terminal_done && !data.get_status(0).enq &&
                !data.vec_runtime_table.exists(0) && data.get_next_new_admit_uid()==1 &&
                ctrl.lq_free_count==MEMBLOCK_LQ_SIZE,
                "partial fault terminal left admission cursor on a dead UID or fabricated enqueue");
    endfunction

    // 软件专项：同裸ROB value的后续静态向量不参与旧标量MMIO归属证明。
    // 人工构造redirect-deleted证据，仅检查正式查询/诊断函数；不向DUT伪造raw或资源事件。
    function void test_deleted_scalar_mmio_vector_alias();
        for(int unsigned store=0;store<2;store++) begin
            main_control_transaction scalar, vector_tr;
            status_transaction status;
            memblock_lsq_cancel_record_t record;
            memblock_redirect_deleted_owner_t old;
            memblock_redirect_payload_t redirect;
            memblock_lq_key_t lq_key;
            memblock_uid_t matched_uid;
            memblock_rob_key_t matched_key;
            int unsigned matched_count;
            string detail;
            reset_fixture();
            scalar=main_control_transaction::type_id::create("mmio_scalar_history");
            scalar.op_class=MEMBLOCK_OP_CLASS_INT_LOAD;
            scalar.robIdx_flag=0; scalar.robIdx_value=0;
            apply_op_class_template(scalar,MEMBLOCK_LSUOP_LD);
            data.set_main_transaction(0,scalar);
            void'(data.init_status_for_uid(0));
            vector_tr=directed_vector(1,MEMBLOCK_VEC_FORM_NORMAL,MEMBLOCK_VEC_MODE_UNIT_STRIDE,
                                      2,2,0,4,seq_csr_common::get_main_vaddr_base()+4096);
            if(store) memblock_vector_static_builder::set_direction(vector_tr,0);
            vector_tr.robIdx_flag=1; vector_tr.robIdx_value=0;
            data.set_main_transaction(1,vector_tr);
            void'(data.init_vector_status_for_uid(1));
            complete_fixture_main_table();
            status=data.get_status(0);
            status.flushed=1; status.issue_killed=1; status.redirect_pending=1;
            status.load_issue_epoch=1; status.dynamic_epoch=1;
            lq_key='{flag:0,value:0};
            status.lqIdx_flag=lq_key.flag; status.lqIdx_value=lq_key.value;
            redirect='{default:'0}; redirect.valid=1; redirect.flush_itself=1;
            redirect.level=1; redirect.rob_key=scalar.get_rob_key();
            record='{default:'0}; record.valid=1; record.cancel_record_id=1;
            record.redirect_epoch=1; record.redirect=redirect;
            record.redirect_anchor_valid=1; record.active_scan_done=1;
            data.cancel_record_q.push_back(record);
            data.redirect_deleted_owner_window_active=1;
            data.redirect_deleted_owner_epoch=1; data.redirect_deleted_owner_record_id=1;
            old='{default:'0}; old.valid=1; old.uid=0;
            old.redirect_epoch=1; old.cancel_record_id=1;
            data.redirect_deleted_lq_owner_by_key[rob_order_util::lq_to_map_key(lq_key)]=old;
            require(data.find_unique_redirect_deleted_load_mmio_owner(0,redirect,1,1,
                        matched_uid,matched_key,matched_count,detail) && matched_count==1 &&
                    matched_uid==0 && matched_key==scalar.get_rob_key(),
                    "static vector ROB alias broke unique deleted scalar MMIO lookup");
            // 真实无owner证据时仍返回未证明；不能把向量skip实现成无条件STALE_DROP。
            data.redirect_deleted_lq_owner_by_key.delete();
            require(!data.find_unique_redirect_deleted_load_mmio_owner(0,redirect,1,1,
                        matched_uid,matched_key,matched_count,detail) && matched_count==0,
                    "vector alias fabricated a deleted scalar MMIO owner");
            data.dump_mmio_resolve_failure_context(0,MEMBLOCK_MMIO_KIND_LOAD,1,1,1);
            require(!data.get_status(1).active && !data.get_status(1).enq &&
                    !data.get_status(1).mmio_tag_valid && !status.mmio_tag_valid,
                    "MMIO lookup or diagnostic changed scalar/vector runtime state");
        end
    endfunction

    // 软件专项：自身fault恢复保留active身份用于资源收尾，不能让重复allocation sample恢复执行。
    // 这里只模拟恢复后的公共保留状态，采样仍调用正式API；不释放或伪造DUT资源。
    function void test_canceled_fault_allocation_sample();
        main_control_transaction tr;
        memblock_vector_runtime rt;
        status_transaction status;
        int unsigned enqueued, routed, allocated;
        reset_fixture(); tr=install(0,MEMBLOCK_VEC_FORM_NORMAL,0,1,4);
        rt=data.vec_runtime_table[0];
        ctrl.commit_vector_launch(0,0,ctrl.lq_enq_ptr,ctrl.sq_enq_ptr);
        require(data.vector_runtime_is_live(0),"fresh vector instance is unexpectedly blocked");
        emit(event_for(MEMBLOCK_VEC_CANCEL));
        status=data.get_status(0);
        status.issue_killed=0; status.redirect_pending=0; status.flushed=0;
        enqueued=rt.enqueued_count; routed=rt.routed_count; allocated=ctrl.lq_free_count;
        require(status.active && rt.canceled && !data.vector_runtime_is_live(0),
                "retained fault ROB owner was treated as executable after cancellation");
        data.sample_vector_allocation(0,rt.dynamic_epoch,0,3,1);
        require(rt.uop[0].allocation_sampled && rt.uop[0].allocation_sample_seq==3 &&
                rt.enqueued_count==enqueued && rt.routed_count==routed &&
                data.vector_issue_queue_size()==0 && ctrl.lq_free_count==allocated,
                "canceled allocation sample fabricated enqueue/route or changed resource accounting");
        data.sample_vector_allocation(0,rt.dynamic_epoch,0,4,1);
        require(rt.uop[0].allocation_sample_seq==3 && status.active && !status.enq &&
                !data.vector_can_issue(0,rt.dynamic_epoch,0),
                "repeated canceled allocation sample changed provenance or enabled execution");
    endfunction

    // 软件fixture：年轻redirect与较老宏最后一次资源释放交叠，旧宏不能依赖未来事件补做retire。
    function void test_uncovered_vector_retire_during_redirect();
        main_control_transaction tr;
        memblock_vec_issue_item_t item;
        memblock_redirect_payload_t redirect;
        memblock_vector_runtime rt;
        reset_fixture(); tr=install(0); tr=install(1);
        route_members(0); route_members(1);
        rt=data.vec_runtime_table[0];
        item='{kind:MEMBLOCK_VEC_ISSUE_DATA,default:'0}; item.uid=0;
        require(data.reserve_vector_issue(item,0,ctrl.lq_deq_ptr,1),"older macro reservation failed");
        accept_item(item,0,1);
        emit(event_for(MEMBLOCK_VEC_WRITEBACK,0,0));
        data.get_status(0).rob_commit=1;
        redirect='{default:'0};redirect.valid=1;redirect.flush_itself=1;
        redirect.rob_key=data.get_status(1).get_rob_key();
        data.active_redirect=redirect;data.flush_in_progress=1;
        for(int unsigned offset=0;offset<rt.range_size;offset++)
            ctrl.settle_vector_entry(0,ctrl.advance_lq_key(rt.uop[0].lq_start,offset),'0);
        ctrl.release_lq(rt.range_size);
        data.try_retire_committed_uid(0);
        require(data.get_status(0).terminal_done && !data.get_status(0).active &&
                !data.vec_runtime_table.exists(0),"younger redirect stranded an uncovered committed macro");
        require(data.get_status(1).active && data.vec_runtime_table.exists(1),
                "older retirement changed the younger instance");
    endfunction

    // 抽象职责：两路payload使用同一静态真源；ready永远不是框架驱动字段。
    function void test_payload_and_replay_binding();
        main_control_transaction tr;
        vecissue_agent_agent_xaction pkt;
        memblock_vector_runtime rt;
        memblock_vec_issue_item_t items[$], replay_item;
        int unsigned lanes[$];
        int unsigned replay_lane;
        memblock_vec_runtime_event_t ev;
        reset_fixture(); tr=install(0,MEMBLOCK_VEC_FORM_NORMAL,1);
        rt=data.vec_runtime_table[0]; route_members(0);
        pkt=vecissue_agent_agent_xaction::type_id::create("vector_payload_test");
        memblock_vector_issue_payload::clear(pkt);
        memblock_vector_issue_payload::build(pkt,tr,rt,0,0);
        memblock_vector_issue_payload::build(pkt,tr,rt,0,1);
        require(pkt.io_ooo_to_mem_issueVldu_0_valid && pkt.io_ooo_to_mem_issueVldu_1_valid &&
                pkt.io_ooo_to_mem_issueVldu_0_bits_src_0=={64'b0,tr.src_0} &&
                pkt.io_ooo_to_mem_issueVldu_1_bits_src_0==pkt.io_ooo_to_mem_issueVldu_0_bits_src_0 &&
                pkt.io_ooo_to_mem_issueVldu_0_bits_src_1=={64'b0,64'(tr.vec_table.static_cfg.stride)} &&
                pkt.io_ooo_to_mem_issueVldu_1_bits_src_2==tr.vec_table.uop[0].src2 &&
                pkt.io_ooo_to_mem_issueVldu_0_bits_flowNum==rt.range_size &&
                pkt.io_ooo_to_mem_issueVldu_1_bits_uop_fuOpType==tr.fuOpType,
                "lane payload differs from static member or allocation snapshot");
        scheduler.select_batch(items,lanes); require(items.size()==1,"store candidate missing");
        replay_item=items[0]; accept_item(replay_item,lanes[0],10);
        ev=event_for(MEMBLOCK_VEC_STORE_REPLAY); emit(ev);
        // TODO(VEC_STORE_REPLAY_CH8)：仅fixture人工模拟已解析反馈及同操作回原队列。
        // 生产入口不接raw反馈，不能将此专项视为真实store replay已接通。
        replay_item.replay_seq=rt.uop[0].replay_seq;
        data.vector_unordered_issue_q.push_back(replay_item);
        replay_lane=lanes[0];
        data.fixture_install_vector_driver_pending_lane(replay_lane,replay_item);
        scheduler.select_batch(items,lanes);
        require(items.size()==0,"store replay migrated from its original lane");
        data.fixture_clear_vector_driver_pending_lane(replay_lane);
        scheduler.select_batch(items,lanes);
        require(items.size()==1 && lanes[0]==rt.uop[0].send_lane,"store replay lost original lane");
        memblock_vector_issue_payload::clear(pkt);
        memblock_vector_issue_payload::build(pkt,tr,rt,0,lanes[0]);
        require((lanes[0]==0 && pkt.io_ooo_to_mem_issueVldu_0_bits_isVecPartReplay &&
                 pkt.io_ooo_to_mem_issueVldu_0_bits_vecReplayMask==ev.replay_mask) ||
                (lanes[0]==1 && pkt.io_ooo_to_mem_issueVldu_1_bits_isVecPartReplay &&
                 pkt.io_ooo_to_mem_issueVldu_1_bits_vecReplayMask==ev.replay_mask),
                "replay payload did not preserve the confirmed flow mask");
        accept_item(items[0],lanes[0],11);
        require(rt.uop[0].fire_count==2 && rt.outstanding_count==1 && rt.replay_pending_count==0,
                "replay fire counting is not attempt-specific");
        require(data.mark_vector_issue_fire(replay_item,lanes[0],12)==MEMBLOCK_VEC_DUPLICATE &&
                rt.uop[0].fire_count==2,"late duplicate fire incremented history");
    endfunction

    // 抽象职责：FOF单活动归属、真实进度入口和独立TAIL身份的软件核验。
    function void test_fof_candidates();
        main_control_transaction tr;
        memblock_vec_issue_item_t items[$];
        int unsigned lanes[$];
        memblock_vector_runtime rt;
        memblock_lq_key_t end_key;
        vecissue_agent_agent_xaction pkt;
        // 三种水位：恰好末端、越过末端、范围跨回绕；均只在软件fixture人工结算。
        for (int scenario=0;scenario<3;scenario++) begin
            reset_fixture();
            if (scenario==2) begin
                ctrl.lq_enq_ptr='{flag:0,value:`MEMBLOCK_DUT_LQ_SIZE-1};
                ctrl.lq_deq_ptr=ctrl.lq_enq_ptr;
            end
            tr=install(0,MEMBLOCK_VEC_FORM_FOF); tr=install(1,MEMBLOCK_VEC_FORM_FOF);
            route_members(0); route_members(1);
            scheduler.select_batch(items,lanes);
            require(items.size()==1,"one batch started two FOF macros");
            rt=data.vec_runtime_table[items[0].uid];
            accept_item(items[0],lanes[0],20);
            require(data.vector_fof_owner_valid,"FOF accepted without a macro owner");
            scheduler.select_batch(items,lanes);
            require(items.size()==0,"another FOF bypassed the active owner");
            emit(event_for(MEMBLOCK_VEC_WRITEBACK,rt.uid));
            require(rt.fof_tail_prepared && !rt.fof_tail_pending,"normal WB opened tail prematurely");
            end_key=ctrl.advance_lq_key(rt.uop[0].lq_start,rt.range_size);
            require(!data.refresh_vector_tail_eligibility(rt.uid,end_key,1,0),"missing merge confirmation ignored");
            require(!data.refresh_vector_tail_eligibility(rt.uid,end_key,1,1),
                    "head equality opened tail before real resource settlement");
            // 通过正式资源结算API逐位释放，普通WB和人工head都不能替代该事实。
            for (int unsigned offset=0;offset<rt.range_size;offset++) begin
                ctrl.settle_vector_entry(0,ctrl.advance_lq_key(rt.uop[0].lq_start,offset),'0);
                if (offset+1<rt.range_size)
                    require(!data.refresh_vector_tail_eligibility(rt.uid,end_key,1,1),
                            "partial resource release opened tail");
            end
            ctrl.release_lq(rt.range_size);
            require(rt.resources_released(),"FOF resources did not settle exactly once");
            require(!data.refresh_vector_tail_eligibility(rt.uid,end_key,1,0),
                    "full release bypassed missing merge evidence");
            require(!data.refresh_vector_tail_eligibility(rt.uid,end_key,0,1),
                    "invalid head sample opened tail");
            if (scenario!=0) ctrl.lq_deq_ptr=ctrl.advance_lq_key(end_key,2);
            require(data.refresh_vector_tail_eligibility(rt.uid,ctrl.lq_deq_ptr,1,1),
                    "settled FOF tail lost eligibility when head skipped endpoint");
            require(rt.fof_tail_order_key==end_key,"tail endpoint metadata changed with global head");
            if (scenario!=0)
                ctrl.lq_deq_ptr=ctrl.advance_lq_key(ctrl.lq_deq_ptr,`MEMBLOCK_DUT_LQ_SIZE+1);
            // 刷新后公共head再次前进甚至回绕，保留入口仍须依据本宏释放证据。
            scheduler.select_batch(items,lanes);
            require(items.size()==1 && items[0].kind==MEMBLOCK_VEC_ISSUE_TAIL,
                    "tail was not selected as an independent role");
            pkt=vecissue_agent_agent_xaction::type_id::create("tail_payload_test");
            memblock_vector_issue_payload::clear(pkt);
            memblock_vector_issue_payload::build(pkt,data.get_main_transaction(rt.uid),rt,999,lanes[0],1);
            require((lanes[0]==0 && pkt.io_ooo_to_mem_issueVldu_0_bits_uop_vlWen &&
                     !pkt.io_ooo_to_mem_issueVldu_0_bits_uop_vecWen && pkt.io_ooo_to_mem_issueVldu_0_bits_flowNum==0) ||
                    (lanes[0]==1 && pkt.io_ooo_to_mem_issueVldu_1_bits_uop_vlWen &&
                     !pkt.io_ooo_to_mem_issueVldu_1_bits_uop_vecWen && pkt.io_ooo_to_mem_issueVldu_1_bits_flowNum==0),
                    "tail borrowed ordinary DATA shape");
            accept_item(items[0],lanes[0],21);
            require(rt.written_back_count==1 && rt.outstanding_count==0 && rt.fof_tail_issued,
                    "tail changed DATA completion counts");
            emit(event_for(MEMBLOCK_VEC_TAIL_WRITEBACK,rt.uid));
            require(!data.vector_fof_owner_valid,"tail WB did not release FOF owner");
        end
    endfunction

    // 抽象职责：复用标量ROB覆盖规则，仅清命中实例；真实fire历史及资源归属不随取消消失。
    function void test_redirect_coverage();
        main_control_transaction tr;
        memblock_redirect_payload_t redirect;
        memblock_vec_issue_item_t items[$];
        int unsigned lanes[$];
        reset_fixture(); tr=install(0); tr=install(1); route_members(0); route_members(1);
        scheduler.select_batch(items,lanes);
        redirect='{default:'0}; redirect.valid=1; redirect.rob_key=data.get_status(0).get_rob_key();
        data.cancel_vector_sends_by_redirect(redirect);
        require(!data.vec_runtime_table[0].canceled && data.vec_runtime_table[1].canceled &&
                data.vector_unordered_issue_q.size()==1,"flush-after canceled the wrong UID");
        foreach(items[i]) begin
            if (items[i].uid!=1) continue;
            require(data.mark_vector_issue_fire(items[i],lanes[i],30)==MEMBLOCK_VEC_STALE &&
                    data.vec_runtime_table[1].uop[0].fire_count==1 &&
                    data.vec_runtime_table[1].outstanding_count==0,
                    "covered real fire lost history or revived an old outstanding");
        end
        redirect.flush_itself=1; data.cancel_vector_sends_by_redirect(redirect);
        require(data.vec_runtime_table[0].canceled && data.vector_issue_queue_size()==0,
                "flush-itself left target sends live");
    endfunction

    // 软件fixture调用正式feedback转换/handler，核验partial replay与原lane/资源保持；不计RTL覆盖。
    function void test_real_feedback_handler_semantics();
        main_control_transaction tr;
        memblock_vector_runtime rt;
        memblock_vector_writeback_handler handler;
        lsq_commit_handler resources;
        memblock_sync_pkg::dispatch_raw_iq_feedback_t raw;
        memblock_sync_pkg::dispatch_raw_vec_wb_t wb_raw;
        memblock_sync_pkg::dispatch_raw_ctrl_t ctrl_raw;
        memblock_wb_event_t event_item;
        memblock_vec_issue_item_t items[$];
        int unsigned lanes[$], replay_idx, other_idx, original_lane;
        int unsigned allocated;
        memblock_sq_key_t sq;
        reset_fixture(); tr=install(0,MEMBLOCK_VEC_FORM_NORMAL,1,1,4);
        rt=data.vec_runtime_table[0]; handler=memblock_vector_writeback_handler::type_id::create("feedback_soft_handler");
        resources=lsq_commit_handler::get(); resources.bind_lsq_ctrl(ctrl);
        foreach(rt.uop[i]) begin
            ctrl.commit_vector_launch(0,i,ctrl.lq_enq_ptr,ctrl.sq_enq_ptr);
            data.sample_vector_allocation(0,rt.dynamic_epoch,i,1,1);
        end
        allocated=rt.data_uop_num*rt.range_size;
        // install已通过正式主表完整性检查，资源handler继续使用同一准入前提。
        scheduler.select_batch(items,lanes);
        require(items.size()==2,"software feedback fixture needs two DATA");
        replay_idx=items[0].vuopIdx; other_idx=items[1].vuopIdx; original_lane=lanes[0];
        foreach(items[i]) accept_item(items[i],lanes[i],2);
        raw=memblock_sync_pkg::make_empty_raw_iq_feedback();
        raw.valid=1;raw.vector_feedback=1;raw.sq_valid=1;
        raw.sq_flag=rt.uop[replay_idx].sq_start.flag;raw.sq_value=rt.uop[replay_idx].sq_start.value;
        raw.sample_seq=3;raw.sample_flush_epoch=rt.activation_flush_epoch;
        raw.is_vec_part_replay=1;raw.vec_replay_mask=5;raw.vec_replay_mb_idx=2;
        require(handler.convert_feedback(raw,event_item) && handler.handle_feedback(event_item),"partial raw feedback did not route");
        require(rt.uop[replay_idx].replay_pending && rt.outstanding_count==1 &&
                data.vector_issue_queue_size()==1 && ctrl.sq_free_count==MEMBLOCK_SQ_SIZE-allocated &&
                data.vec_range_owner_by_sq.num()==allocated,"partial feedback lost queue or changed LSQ allocation");
        scheduler.select_batch(items,lanes);
        require(items.size()==1 && items[0].vuopIdx==replay_idx && lanes[0]==original_lane,
                "production replay handler did not preserve original lane");
        accept_item(items[0],lanes[0],4);
        raw.hit=1;raw.sample_seq=5;
        require(handler.convert_feedback(raw,event_item) && handler.handle_feedback(event_item) &&
                !rt.uop[replay_idx].written_back && rt.uop[replay_idx].feedback_success_seen,
                "success feedback fabricated final DATA WB");
        wb_raw='{default:'0};wb_raw.valid=1;wb_raw.sample_seq=6;wb_raw.sample_flush_epoch=rt.activation_flush_epoch;
        wb_raw.rob_flag=rt.rob_key.flag;wb_raw.rob_value=rt.rob_key.value;wb_raw.trigger=4'hf;
        wb_raw.vuop_idx=replay_idx;wb_raw.pdest=tr.vec_table.uop[replay_idx].pdest;
        require(handler.convert(wb_raw,event_item) && handler.handle(event_item),"store final WB did not reach DATA");
        wb_raw.vuop_idx=other_idx;wb_raw.pdest=tr.vec_table.uop[other_idx].pdest;
        require(handler.convert(wb_raw,event_item) && handler.handle(event_item),"other store DATA lost WB");
        raw.sq_flag=rt.uop[other_idx].sq_start.flag;raw.sq_value=rt.uop[other_idx].sq_start.value;raw.sample_seq=7;
        require(handler.convert_feedback(raw,event_item) && handler.handle_feedback(event_item),"success after WB was rejected");
        require(rt.execution_done() && !data.get_status(0).pass && !data.get_status(0).rob_commit,
                "store execution crossed check/commit boundary");
        // 多个相同UID的SQ物理entry由真实事件handler逐批释放，冻结起点不依赖消费时重算。
        for(int unsigned offset=0;offset<allocated;offset+=2) begin
            ctrl_raw=memblock_sync_pkg::make_empty_raw_ctrl();ctrl_raw.valid=1;ctrl_raw.sq_deq=2;
            sq=ctrl.sq_deq_ptr;ctrl_raw.sq_capture_start_valid=1;
            ctrl_raw.sq_capture_start_flag=sq.flag;ctrl_raw.sq_capture_start_value=sq.value;
            ctrl_raw.deq_sample_seq=8+offset;
            require(resources.apply_raw_ctrl_deq(ctrl_raw),"same UID multi-entry SQ deq preflight failed");
        end
        require(rt.resources_released() && ctrl.sq_free_count==MEMBLOCK_SQ_SIZE &&
                data.get_status(0).active && !data.get_status(0).terminal_done,
                "SQ release duplicated capacity or prematurely retired vector");
    endfunction

    // 抽象职责：验证新增向量捕获元数据不改变原标量SQ出队语义；也检查存在其它向量的混合场景。
    function void test_scalar_sq_capture_isolation();
        main_control_transaction tr, unrelated_vector;
        lsq_commit_handler resources;
        memblock_sync_pkg::dispatch_raw_ctrl_t raw;
        for(int unsigned mixed=0;mixed<2;mixed++) begin
            reset_fixture();
            if(mixed!=0) unrelated_vector=install(1);
            tr=main_control_transaction::type_id::create("scalar_sq_isolation");
            tr.uid=0;tr.robIdx_flag=0;tr.robIdx_value=0;tr.op_class=MEMBLOCK_OP_CLASS_STORE;
            apply_op_class_template(tr,MEMBLOCK_LSUOP_SD);
            data.set_main_transaction(0,tr);void'(data.init_status_for_uid(0));
            complete_fixture_main_table();
            ctrl.commit_allocate(0,lsq_ctrl_model::derive_op_behavior(tr),tr);
            resources=lsq_commit_handler::get();resources.bind_lsq_ctrl(ctrl);
            raw=memblock_sync_pkg::make_empty_raw_ctrl();raw.valid=1;raw.sq_deq=1;
            // 人工放入与标量head不同的向量捕获元数据，标量旧路径应完全不读取它。
            raw.sq_capture_start_valid=1;raw.sq_capture_start_value=7;
            require(resources.apply_raw_ctrl_deq(raw),"vector capture metadata changed legacy scalar SQ handling");
            require(ctrl.sq_free_count==MEMBLOCK_SQ_SIZE && ctrl.sq_deq_ptr.value==1 &&
                    !data.get_status(0).active_sq_mapped && !data.get_status(0).rob_commit,
                    "scalar SQ release no longer follows original mapping/capacity semantics");
        end
    endfunction

    // 软件fixture只验证已确认普通redirect的局部取消与旧资源结算；不代替真实驱动/采样。
    function void test_vector_cancel_protection_semantics();
        main_control_transaction tr;
        memblock_vector_runtime rt;
        memblock_redirect_payload_t redirect;
        memblock_lsq_cancel_record_t record;
        memblock_sync_pkg::dispatch_raw_vec_wb_t wb_raw;
        memblock_wb_event_t event_item;
        memblock_vector_writeback_handler handler;
        memblock_vec_issue_item_t items[$];
        int unsigned lanes[$];
        memblock_rob_key_t rob;
        memblock_vec_entry_owner_t first_owner;
        int unsigned occupied,first_count;
        reset_fixture(); tr=install(0,MEMBLOCK_VEC_FORM_NORMAL,0,1,4);rt=data.vec_runtime_table[0];
        foreach(rt.uop[i]) begin
            ctrl.commit_vector_launch(0,i,ctrl.lq_enq_ptr,ctrl.sq_enq_ptr);
            data.sample_vector_allocation(0,rt.dynamic_epoch,i,1,1);
        end
        occupied=rt.range_size*rt.data_uop_num;
        scheduler.select_batch(items,lanes);foreach(items[i]) accept_item(items[i],lanes[i],2);
        // 先释放一个已实际分配的位置，再按剩余量取消，不能退回原始整宏大小。
        first_owner=data.vec_range_owner_by_lq[rob_order_util::lq_to_map_key(ctrl.lq_deq_ptr)];
        ctrl.release_lq(1);ctrl.settle_vector_entry(0,lsq_ctrl_model::rewind_lq_key(ctrl.lq_deq_ptr,1),'{default:'0});
        redirect='{default:'0};redirect.valid=1;redirect.level=1;redirect.flush_itself=1;redirect.rob_key=rt.rob_key;
        data.request_redirect_flush(redirect);
        // 只在本软件fixture构造边界记录，不调用正式恢复主循环伪装RTL事实。
        record=data.cancel_record_q[0];record.redirect_anchor_valid=1;record.redirect_lsq_sample_seq=4;
        record.compare_snapshot_sample_seq=6;data.cancel_record_q[0]=record;
        data.prepare_vector_redirect_reissue(0,redirect);
        require(data.pending_lq_cancel_count==occupied-1 && rt.released_count==1 &&
                data.get_status(0).dynamic_epoch==1 && !data.get_status(0).active &&
                data.vector_protected_rob.num()==1,"ordinary cancel did not preserve exact old allocation");
        handler=memblock_vector_writeback_handler::type_id::create("protected_soft_handler");
        wb_raw='{default:'0};wb_raw.valid=1;wb_raw.rob_flag=rt.rob_key.flag;wb_raw.rob_value=rt.rob_key.value;
        wb_raw.sample_seq=5;wb_raw.sample_flush_epoch=record.redirect_epoch;
        require(!handler.convert(wb_raw,event_item),"protected old WB was attached to new dynamic epoch");
        data.settle_vector_cancel_record(record.cancel_record_id);
        require(rt.resources_released() && ctrl.lq_free_count==MEMBLOCK_LQ_SIZE-occupied+1,
                "runtime cancel settlement changed unique resource capacity");
        // fixture只核验语义，容量归还由原公共cancel调用，随后统一reset清理。
    endfunction

    // 软件夹具：一笔4-flow store，经正式分配/路由/接受入口建立反馈归属。
    function void feedback_identity_fixture(output memblock_vector_runtime rt,
        output memblock_vector_writeback_handler handler,
        output memblock_sync_pkg::dispatch_raw_iq_feedback_t raw, input bit accepted=1);
        main_control_transaction tr;
        memblock_vec_issue_item_t item;
        reset_fixture(); tr=install(0,MEMBLOCK_VEC_FORM_NORMAL,1);
        rt=data.vec_runtime_table[0]; route_members(0);
        require(rt.data_uop_num==1 && rt.range_size==4,"feedback fixture requires one four-flow DATA");
        item=data.vector_unordered_issue_q[0];
        if (accepted) begin
            require(data.reserve_vector_issue(item,1,ctrl.lq_deq_ptr,1),"feedback fixture reserve");
            accept_item(item,1,10);
        end
        handler=memblock_vector_writeback_handler::type_id::create("feedback_identity_handler");
        raw=memblock_sync_pkg::make_empty_raw_iq_feedback();
        raw.valid=1; raw.vector_feedback=1; raw.sq_valid=1; raw.port_id=1;
        raw.sq_flag=rt.uop[0].sq_start.flag; raw.sq_value=rt.uop[0].sq_start.value;
        raw.sample_seq=12; raw.sample_flush_epoch=rt.activation_flush_epoch;
        raw.is_vec_part_replay=1; raw.vec_replay_mask=14; raw.vec_replay_mb_idx=12;
    endfunction

    // 软件夹具只人工发布一笔出队事实，实际账本结算仍由正式资源handler完成。
    function void feedback_identity_release_one(input longint unsigned sample_seq);
        memblock_sync_pkg::dispatch_raw_ctrl_t raw;
        lsq_commit_handler resources;
        resources=lsq_commit_handler::get(); resources.bind_lsq_ctrl(ctrl);
        raw=memblock_sync_pkg::make_empty_raw_ctrl(); raw.valid=1; raw.sq_deq=1;
        raw.sq_capture_start_valid=1; raw.sq_capture_start_flag=ctrl.sq_deq_ptr.flag;
        raw.sq_capture_start_value=ctrl.sq_deq_ptr.value; raw.deq_sample_seq=sample_seq;
        require(resources.apply_raw_ctrl_deq(raw),"feedback fixture SQ deq rejected");
    endfunction

    // 软件正反例：真实资源owner可消失，但DATA反馈身份必须持续到退役/取消交接。
    function void test_store_feedback_identity_lifetime();
        memblock_vector_runtime rt;
        memblock_vector_writeback_handler handler;
        memblock_sync_pkg::dispatch_raw_iq_feedback_t raw, bad;
        memblock_sync_pkg::dispatch_raw_vec_wb_t wb_raw;
        memblock_wb_event_t ev;
        memblock_vec_issue_item_t item;
        memblock_vec_entry_owner_t owner;
        memblock_sq_map_key_t key;
        memblock_redirect_payload_t redirect;
        memblock_lsq_cancel_record_t record;
        soft_test_vector_feedback_expected_fatal expected;
        int unsigned before_count;
        expected=new(); uvm_report_cb::add(null,expected);

        feedback_identity_fixture(rt,handler,raw); key=rob_order_util::sq_to_map_key(rt.uop[0].sq_start);
        feedback_identity_release_one(11);
        require(!data.vec_range_owner_by_sq.exists(key) && data.vector_store_feedback_owner_by_sq.exists(key) &&
                rt.released_count==1 && ctrl.sq_free_count==MEMBLOCK_SQ_SIZE-3,"base release lost identity or capacity");
        require(handler.convert_feedback(raw,ev) && ev.uid==0 && ev.dynamic_epoch==0 &&
                handler.handle_feedback(ev) && rt.uop[0].replay_seq==1 &&
                data.vector_issue_queue_size()==1 && rt.released_count==1,"released base partial replay failed");
        `uvm_info("VEC_FB_IDENTITY_SOFT","base_release_partial PASS",UVM_LOW)
        item=data.vector_unordered_issue_q[0];
        require(data.reserve_vector_issue(item,1,ctrl.lq_deq_ptr,1),"released base replay reservation");
        accept_item(item,1,13); raw.sample_seq=14; raw.vec_replay_mask=12;
        require(handler.convert_feedback(raw,ev) && handler.handle_feedback(ev) &&
                rt.uop[0].replay_seq==2 && rt.uop[0].send_lane==1 &&
                data.vector_issue_queue_size()==1 && ctrl.sq_free_count==MEMBLOCK_SQ_SIZE-3,
                "repeated partial replay changed identity/lane/allocation");
        `uvm_info("VEC_FB_IDENTITY_SOFT","repeat_partial_after_release PASS",UVM_LOW)
        item=data.vector_unordered_issue_q[0];
        require(data.reserve_vector_issue(item,1,ctrl.lq_deq_ptr,1),"final replay reservation");
        accept_item(item,1,15);
        for (int unsigned i=1;i<4;i++) feedback_identity_release_one(15+i);
        emit(event_for(MEMBLOCK_VEC_WRITEBACK)); data.get_status(0).rob_commit=1;
        data.try_retire_committed_uid(0);
        require(rt.resources_released() && data.vec_range_owner_by_sq.num()==0 &&
                data.vector_store_feedback_owner_by_sq.exists(key) && !data.get_status(0).terminal_done,
                "full release/WB prematurely discarded required hit identity");
        raw.hit=1; raw.sample_seq=20;
        require(handler.convert_feedback(raw,ev) && handler.handle_feedback(ev) &&
                data.get_status(0).terminal_done && data.get_status(0).success && !data.get_status(0).pass &&
                !data.vec_runtime_table.exists(0) && data.vector_store_feedback_owner_by_sq.num()==0 &&
                ctrl.sq_free_count==MEMBLOCK_SQ_SIZE,"WB then late hit did not retire exactly once");
        `uvm_info("VEC_FB_IDENTITY_SOFT","all_release_wb_then_hit PASS",UVM_LOW)

        feedback_identity_fixture(rt,handler,raw); raw.hit=1;
        require(handler.convert_feedback(raw,ev) && handler.handle_feedback(ev) &&
                !rt.uop[0].written_back && rt.uop[0].feedback_success_seen,"hit fabricated WB");
        before_count=expected.caught; expected.expected_id="VEC_FB_EVENT"; expected.armed=1;
        void'(handler.handle_feedback(ev));
        require(!expected.armed && expected.caught==before_count+1,"duplicate hit was silently accepted");
        `uvm_info("VEC_FB_IDENTITY_SOFT","duplicate_hit PASS",UVM_LOW)
        key=rob_order_util::sq_to_map_key(rt.uop[0].sq_start);
        require(data.vector_store_feedback_owner_by_sq.exists(key),"hit alone discarded feedback identity");
        wb_raw='{default:'0}; wb_raw.valid=1; wb_raw.sample_seq=13;
        wb_raw.sample_flush_epoch=rt.activation_flush_epoch;
        wb_raw.rob_flag=rt.rob_key.flag; wb_raw.rob_value=rt.rob_key.value;
        wb_raw.pdest=data.get_main_transaction(0).vec_table.uop[0].pdest; wb_raw.trigger=4'hf;
        require(handler.convert(wb_raw,ev) && handler.handle(ev) &&
                !data.vector_store_feedback_owner_by_sq.exists(key) &&
                data.vec_range_owner_by_sq.num()==4 && ctrl.sq_free_count==MEMBLOCK_SQ_SIZE-4 &&
                rt.released_count==0,"hit then WB must release only feedback identity, not SQ capacity");
        `uvm_info("VEC_FB_IDENTITY_SOFT","hit_before_wb PASS",UVM_LOW)

        for (int unsigned scenario=0;scenario<6;scenario++) begin
            feedback_identity_fixture(rt,handler,raw,scenario!=3);
            key=rob_order_util::sq_to_map_key(rt.uop[0].sq_start);
            bad=raw; owner=data.vector_store_feedback_owner_by_sq[key];
            expected.expected_id="VEC_FB_OWNER";
            case (scenario)
                0: bad.sq_value=MEMBLOCK_SQ_SIZE-1;
                1: bad.sq_value=rt.uop[0].sq_start.value+1;
                2: bad.sq_flag=~bad.sq_flag;
                3: expected.expected_id="VEC_FB_SAMPLE";
                4: begin bad.sample_seq=9; expected.expected_id="VEC_FB_SAMPLE"; end
                5: begin owner.dynamic_epoch++; data.vector_store_feedback_owner_by_sq[key]=owner; end
            endcase
            before_count=expected.caught; expected.armed=1;
            require(!handler.convert_feedback(bad,ev),"invalid feedback yielded a valid event");
            require(!expected.armed && expected.caught==before_count+1 && rt.released_count==0,
                    "invalid feedback bypassed exact identity/acceptance check");
            case (scenario)
                0: `uvm_info("VEC_FB_IDENTITY_SOFT","unknown_key PASS",UVM_LOW)
                1: `uvm_info("VEC_FB_IDENTITY_SOFT","interior_key PASS",UVM_LOW)
                2: `uvm_info("VEC_FB_IDENTITY_SOFT","wrong_flag PASS",UVM_LOW)
                3: `uvm_info("VEC_FB_IDENTITY_SOFT","no_fire PASS",UVM_LOW)
                4: `uvm_info("VEC_FB_IDENTITY_SOFT","old_sample PASS",UVM_LOW)
                5: `uvm_info("VEC_FB_IDENTITY_SOFT","wrong_epoch PASS",UVM_LOW)
            endcase
        end

        // 软件人工冻结取消边界；保护迁移和反馈分类调用生产入口。
        feedback_identity_fixture(rt,handler,raw); feedback_identity_release_one(11);
        key=rob_order_util::sq_to_map_key(rt.uop[0].sq_start);
        redirect='{default:'0}; redirect.valid=1; redirect.level=1; redirect.flush_itself=1;
        redirect.rob_key=rt.rob_key; data.request_redirect_flush(redirect);
        record=data.cancel_record_q[0]; record.redirect_anchor_valid=1;
        record.redirect_lsq_sample_seq=20; record.compare_snapshot_sample_seq=30;
        data.cancel_record_q[0]=record; data.prepare_vector_redirect_reissue(0,redirect);
        raw.sample_seq=25; raw.sample_flush_epoch=record.redirect_epoch;
        require(!data.vector_store_feedback_owner_by_sq.exists(key) && data.vector_protected_sq.exists(key) &&
                data.pending_sq_cancel_count==3 && !handler.convert_feedback(raw,ev),
                "ordinary cancel did not protect released base and remove active identity");
        `uvm_info("VEC_FB_IDENTITY_SOFT","ordinary_cancel_released_base PASS",UVM_LOW)

        // 同键新epoch重用：软件夹具明确提供已结算及producer已排空事实，不作为DUT恢复证据。
        feedback_identity_fixture(rt,handler,raw);
        key=rob_order_util::sq_to_map_key(rt.uop[0].sq_start);
        redirect='{default:'0}; redirect.valid=1; redirect.level=1; redirect.flush_itself=1;
        redirect.rob_key=rt.rob_key; data.request_redirect_flush(redirect);
        record=data.cancel_record_q[0]; record.redirect_anchor_valid=1;
        record.redirect_lsq_sample_seq=20; record.compare_snapshot_sample_seq=30;
        data.cancel_record_q[0]=record; data.prepare_vector_redirect_reissue(0,redirect);
        data.settle_vector_cancel_record(record.cancel_record_id); ctrl.cancel_sq(4);
        record=data.cancel_record_q[0]; record.software_count_finalized=1;
        record.software_applied=1; record.observed_valid=1; data.cancel_record_q[0]=record;
        data.pending_sq_cancel_count=0;
        data.redirect_deleted_owner_window_active=1;
        data.redirect_deleted_owner_record_id=record.cancel_record_id;
        memblock_sync_pkg::vector_wb_capture_sample=30;
        memblock_sync_pkg::vector_feedback_capture_sample=30;
        memblock_sync_pkg::vector_merge_capture_sample=30;
        data.service_redirect_deleted_owner_window(40,0);
        require(data.vector_protected_sq.num()==0 && data.vector_store_feedback_owner_by_sq.num()==0,
                "drained cancel retained base identity/protection");
        data.active_redirect='{default:'0}; data.flush_in_progress=0; data.issue_freeze_ack=0;
        memblock_sync_pkg::dispatch_flush_in_progress=0; data.active_cancel_record_id_valid=0;
        // 公共恢复还会回退顺序admission前缀；新epoch夹具也必须建立该前提。
        require(data.rollback_max_enqueued_uid(0),"canceled admission prefix rollback failed");
        require(data.activate_vector_uid(0),"drained canceled store could not reactivate");
        rt=data.vec_runtime_table[0];
        ctrl.commit_vector_launch(0,0,ctrl.lq_enq_ptr,ctrl.sq_enq_ptr);
        data.sample_vector_allocation(0,rt.dynamic_epoch,0,41,1);
        require(data.route_vector_member(0,rt.dynamic_epoch,0),"reissued epoch member routing failed");
        require(rt.dynamic_epoch==1 && data.vector_store_feedback_owner_by_sq.exists(key) &&
                data.vector_store_feedback_owner_by_sq[key].dynamic_epoch==1,
                "same full key rebound to old epoch");
        `uvm_info("VEC_FB_IDENTITY_SOFT","new_epoch_reuse PASS",UVM_LOW)

        feedback_identity_fixture(rt,handler,raw); feedback_identity_release_one(11);
        key=rob_order_util::sq_to_map_key(rt.uop[0].sq_start);
        emit(event_for(MEMBLOCK_VEC_FAULT)); data.get_status(0).rob_commit=1;
        redirect='{default:'0}; redirect.valid=1; redirect.level=1; redirect.flush_itself=1;
        redirect.is_vls_exception=1; redirect.rob_key=rt.rob_key;
        data.request_redirect_flush(redirect);
        record=data.cancel_record_q[0]; record.redirect_anchor_valid=1;
        record.redirect_lsq_sample_seq=20; record.compare_snapshot_sample_seq=30;
        data.cancel_record_q[0]=record; data.preserve_vector_fault_during_redirect(0,redirect);
        raw.sample_seq=30; raw.sample_flush_epoch=record.redirect_epoch;
        require(rt.canceled && data.vector_store_feedback_owner_by_sq.exists(key) &&
                !handler.convert_feedback(raw,ev),"fault head released base lost strict protected classification");
        `uvm_info("VEC_FB_IDENTITY_SOFT","fault_head_released_base_protected PASS",UVM_LOW)
        before_count=expected.caught; expected.expected_id="VEC_OLD_RAW"; expected.armed=1;
        raw.sample_seq=31; require(!handler.convert_feedback(raw,ev),"over-bound old raw became valid");
        require(!expected.armed && expected.caught==before_count+1,"new map swallowed protected sample overrun");
        `uvm_info("VEC_FB_IDENTITY_SOFT","fault_head_released_base_overrun PASS",UVM_LOW)
        data.vector_protected_sq.delete(key); raw.sample_seq=30;
        before_count=expected.caught; expected.expected_id="VEC_FB_OWNER"; expected.armed=1;
        require(!handler.convert_feedback(raw,ev),"missing protected old raw became valid");
        require(!expected.armed && expected.caught==before_count+1,"missing old protection was swallowed");
        `uvm_info("VEC_FB_IDENTITY_SOFT","fault_head_released_base_missing_protection PASS",UVM_LOW)

        reset_fixture(); require(data.vector_store_feedback_owner_by_sq.num()==0 && data.runtime_drain_complete(),
                                "reset retained feedback identity or other work");
        owner='{default:'0}; data.vector_store_feedback_owner_by_sq[0]=owner;
        require(!data.runtime_drain_complete(),"drain ignored residual feedback identity");
        reset_fixture(); require(data.vector_store_feedback_owner_by_sq.num()==0 && data.runtime_drain_complete(),
                                "new testcase did not clear residual feedback identity");
        `uvm_info("VEC_FB_IDENTITY_SOFT","reset_drain PASS",UVM_LOW)
        uvm_report_cb::delete(null,expected);
    endfunction

    // 抽象职责：核验redirect scan与保护窗口只等待绑定到当前redirect/cancel record的真实pending owner；
    // 覆盖真实CANCEL中间态、runtime删除、post-flush younger owner、TAIL、allocation sample和负例。
    function void test_redirect_scan_ready_pending_scope();
        main_control_transaction tr;
        memblock_vector_runtime rt;
        memblock_vec_issue_item_t item0, item1, item2, tail_item, bad_item;
        memblock_redirect_payload_t redirect;
        memblock_rob_key_t rob_key0, rob_key1, rob_key2, correct_rob, wrong_rob;
        soft_test_vector_feedback_expected_fatal expected;
        int unsigned before_count;
        int record_idx;
        longint unsigned saved_wb_capture, saved_fb_capture, saved_merge_capture;

        expected=new(); uvm_report_cb::add(null,expected);

        // 1. 真实CANCEL中间态、runtime删除、uncovered older lane和late fire。
        reset_fixture();
        tr=install(0); tr=install(1); route_members(0); route_members(1);
        redirect='{default:'0}; redirect.valid=1; redirect.level=1; redirect.flush_itself=1;
        redirect.rob_key=data.get_status(1).get_rob_key();
        item0='{kind:MEMBLOCK_VEC_ISSUE_DATA,uid:0,dynamic_epoch:0,vuopIdx:0,replay_seq:0};
        item1='{kind:MEMBLOCK_VEC_ISSUE_DATA,uid:1,dynamic_epoch:0,vuopIdx:0,replay_seq:0};
        require(data.reserve_vector_issue(item0,0,ctrl.lq_deq_ptr,1),"older DATA reservation failed");
        data.install_vector_driver_pending_lane(0,item0);
        require(data.reserve_vector_issue(item1,1,ctrl.lq_deq_ptr,1),"covered DATA reservation failed");
        data.install_vector_driver_pending_lane(1,item1);
        rob_key0=data.vector_driver_pending_owner[0].rob_key;
        rob_key1=data.vector_driver_pending_owner[1].rob_key;
        data.request_redirect_flush(redirect);
        record_idx=data.find_cancel_record_index_by_id(data.active_cancel_record_id);
        require(record_idx>=0,"redirect request did not create cancel record");
        require(data.vector_driver_pending_owner[1].cancel_record_id==
                    data.cancel_record_q[record_idx].cancel_record_id &&
                data.vector_driver_pending_owner[1].redirect_epoch==
                    data.cancel_record_q[record_idx].redirect_epoch,
                "covered pending owner was not bound to cancel record");
        require(data.vector_driver_pending_owner[0].cancel_record_id==0,
                "uncovered older owner was incorrectly bound");
        require(!data.vec_runtime_table[1].uop[0].send_reserved &&
                data.vector_driver_pending_mask[1] &&
                data.vector_driver_pending_owner[1].valid,
                "real CANCEL did not clear runtime reservation while retaining owner");
        require(!data.vector_redirect_scan_ready(redirect),
                "covered pending owner did not block redirect scan");
        data.vec_runtime_table.delete(1);
        require(!data.vector_redirect_scan_ready(redirect),
                "covered pending owner lost barrier after runtime deletion");
        data.clear_vector_driver_pending_lane(1,item1,rob_key1);
        require(data.vector_redirect_scan_ready(redirect),
                "uncovered older pending lane blocked redirect scan");
        require(data.vector_runtime_is_live(0) && !data.vec_runtime_table[0].canceled &&
                data.vector_driver_pending_mask[0] &&
                data.vector_driver_pending_owner[0].valid,
                "uncovered older lane lost live/pending state");
        require(data.mark_vector_issue_fire(item0,0,30)==MEMBLOCK_VEC_APPLIED,
                "uncovered older lane late fire was rejected");
        data.clear_vector_driver_pending_lane(0,item0,rob_key0);
        `uvm_info("VEC_REDIRECT_SCAN_SOFT","cancel intermediate and uncovered older lane PASS",UVM_LOW)

        // 2. 保护窗口按cancel record绑定排空，post-flush younger owner不得阻塞旧窗口。
        reset_fixture();
        tr=install(0); tr=install(1); route_members(0); route_members(1);
        redirect='{default:'0}; redirect.valid=1; redirect.level=1; redirect.flush_itself=1;
        redirect.rob_key=data.get_status(1).get_rob_key();
        item0='{kind:MEMBLOCK_VEC_ISSUE_DATA,uid:0,dynamic_epoch:0,vuopIdx:0,replay_seq:0};
        item1='{kind:MEMBLOCK_VEC_ISSUE_DATA,uid:1,dynamic_epoch:0,vuopIdx:0,replay_seq:0};
        require(data.reserve_vector_issue(item0,0,ctrl.lq_deq_ptr,1),"protection older reservation failed");
        data.install_vector_driver_pending_lane(0,item0);
        require(data.reserve_vector_issue(item1,1,ctrl.lq_deq_ptr,1),"protection covered reservation failed");
        data.install_vector_driver_pending_lane(1,item1);
        rob_key0=data.vector_driver_pending_owner[0].rob_key;
        rob_key1=data.vector_driver_pending_owner[1].rob_key;
        data.request_redirect_flush(redirect);
        record_idx=data.find_cancel_record_index_by_id(data.active_cancel_record_id);
        require(record_idx>=0,"protection test lacks cancel record");
        data.cancel_record_q[record_idx].compare_snapshot_sample_seq=10;
        saved_wb_capture=memblock_sync_pkg::vector_wb_capture_sample;
        saved_fb_capture=memblock_sync_pkg::vector_feedback_capture_sample;
        saved_merge_capture=memblock_sync_pkg::vector_merge_capture_sample;
        memblock_sync_pkg::raw_vec_wb_q.delete();
        memblock_sync_pkg::raw_iq_feedback_q.delete();
        memblock_sync_pkg::raw_vec_merge_q.delete();
        memblock_sync_pkg::raw_vec_flow_q.delete();
        memblock_sync_pkg::raw_ctrl_q.delete();
        memblock_sync_pkg::deferred_raw_ctrl_q.delete();
        memblock_sync_pkg::vector_wb_capture_sample=10;
        memblock_sync_pkg::vector_feedback_capture_sample=10;
        memblock_sync_pkg::vector_merge_capture_sample=10;
        require(!data.vector_protection_producers_drained(record_idx),
                "covered bound owner did not block protection drain");
        data.clear_vector_driver_pending_lane(1,item1,rob_key1);
        require(data.vector_protection_producers_drained(record_idx),
                "uncovered older pending lane blocked protection drain");
        // 模拟flush完成：清除active状态后安装未绑定旧record的younger owner。
        data.active_redirect='{default:'0};
        data.active_cancel_record_id_valid=0;
        data.active_cancel_record_id=0;
        data.flush_in_progress=0;
        data.issue_freeze_ack=0;
        memblock_sync_pkg::dispatch_flush_in_progress=0;
        tr=install(2); route_members(2);
        item2='{kind:MEMBLOCK_VEC_ISSUE_DATA,uid:2,dynamic_epoch:0,vuopIdx:0,replay_seq:0};
        require(data.reserve_vector_issue(item2,1,ctrl.lq_deq_ptr,1),"post-flush younger reservation failed");
        data.install_vector_driver_pending_lane(1,item2);
        rob_key2=data.vector_driver_pending_owner[1].rob_key;
        require(data.vector_driver_pending_owner[1].cancel_record_id==0,
                "post-flush younger owner was bound to old cancel record");
        require(data.vector_protection_producers_drained(record_idx),
                "post-flush younger owner blocked old protection window");
        data.clear_vector_driver_pending_lane(1,item2,rob_key2);
        data.clear_vector_driver_pending_lane(0,item0,rob_key0);
        memblock_sync_pkg::vector_wb_capture_sample=saved_wb_capture;
        memblock_sync_pkg::vector_feedback_capture_sample=saved_fb_capture;
        memblock_sync_pkg::vector_merge_capture_sample=saved_merge_capture;
        `uvm_info("VEC_REDIRECT_SCAN_SOFT","cancel record binding and younger isolation PASS",UVM_LOW)

        // 3. TAIL覆盖：covered TAIL阻塞、uncovered older TAIL不阻塞、非规范字段拒绝。
        reset_fixture();
        tr=install(0,MEMBLOCK_VEC_FORM_FOF); route_members(0);
        redirect='{default:'0}; redirect.valid=1; redirect.level=1; redirect.flush_itself=1;
        redirect.rob_key=data.get_status(0).get_rob_key();
        rt=data.vec_runtime_table[0];
        rt.fof_tail_reserved=1; rt.fof_tail_lane_valid=1; rt.fof_tail_lane=0;
        tail_item='{kind:MEMBLOCK_VEC_ISSUE_TAIL,uid:0,dynamic_epoch:0,vuopIdx:0,replay_seq:0};
        data.install_vector_driver_pending_lane(0,tail_item);
        data.request_redirect_flush(redirect);
        record_idx=data.find_cancel_record_index_by_id(data.active_cancel_record_id);
        require(record_idx>=0 && data.vector_driver_pending_owner[0].cancel_record_id==
                    data.cancel_record_q[record_idx].cancel_record_id,
                "covered TAIL owner was not bound");
        require(!rt.fof_tail_reserved && data.vector_driver_pending_mask[0],
                "TAIL CANCEL did not clear runtime reservation while retaining owner");
        require(!data.vector_redirect_scan_ready(redirect),
                "covered pending TAIL did not block redirect scan");
        data.clear_vector_driver_pending_lane(0,tail_item,
            data.vector_driver_pending_owner[0].rob_key);
        require(data.vector_redirect_scan_ready(redirect),
                "cleared covered TAIL still blocked redirect scan");
        reset_fixture();
        tr=install(0,MEMBLOCK_VEC_FORM_FOF); tr=install(1); route_members(0); route_members(1);
        redirect.rob_key=data.get_status(1).get_rob_key();
        rt=data.vec_runtime_table[0];
        rt.fof_tail_reserved=1; rt.fof_tail_lane_valid=1; rt.fof_tail_lane=0;
        tail_item='{kind:MEMBLOCK_VEC_ISSUE_TAIL,uid:0,dynamic_epoch:0,vuopIdx:0,replay_seq:0};
        data.install_vector_driver_pending_lane(0,tail_item);
        require(data.vector_redirect_scan_ready(redirect),
                "uncovered older TAIL blocked younger redirect scan");
        require(!rt.canceled,"uncovered older TAIL was canceled");
        data.clear_vector_driver_pending_lane(0,tail_item,
            data.vector_driver_pending_owner[0].rob_key);
        reset_fixture();
        tr=install(0,MEMBLOCK_VEC_FORM_FOF); route_members(0);
        rt=data.vec_runtime_table[0];
        rt.fof_tail_reserved=1; rt.fof_tail_lane_valid=1; rt.fof_tail_lane=0;
        tail_item='{kind:MEMBLOCK_VEC_ISSUE_TAIL,uid:0,dynamic_epoch:0,vuopIdx:1,replay_seq:0};
        before_count=expected.caught; expected.expected_id="VEC_ISSUE"; expected.armed=1;
        data.install_vector_driver_pending_lane(0,tail_item);
        require(!expected.armed && expected.caught==before_count+1,
                "non-canonical TAIL was accepted");
        `uvm_info("VEC_REDIRECT_SCAN_SOFT","covered/uncovered TAIL and canonical negative PASS",UVM_LOW)

        // 4. allocation sample门控与runtime reservation屏障。
        reset_fixture();
        tr=install(0); route_members(0);
        tr=install(1); route_members(1);
        redirect='{default:'0}; redirect.valid=1; redirect.level=1; redirect.flush_itself=1;
        redirect.rob_key=data.get_status(1).get_rob_key();
        data.vec_runtime_table[1].uop[0].allocation_sampled=0;
        require(!data.vector_redirect_scan_ready(redirect),
                "unsampled covered allocation did not block scan");
        data.vec_runtime_table[1].uop[0].allocation_sampled=1;
        require(data.vector_redirect_scan_ready(redirect),
                "sampled covered allocation still blocked scan");
        item1='{kind:MEMBLOCK_VEC_ISSUE_DATA,uid:1,dynamic_epoch:0,vuopIdx:0,replay_seq:0};
        require(data.reserve_vector_issue(item1,0,ctrl.lq_deq_ptr,1),
                "reservation-only barrier fixture failed");
        require(!data.vector_redirect_scan_ready(redirect),
                "covered runtime reservation without owner did not block scan");
        data.release_vector_send_reservation(item1);
        `uvm_info("VEC_REDIRECT_SCAN_SOFT","allocation sample and reservation barrier PASS",UVM_LOW)

        // 5. fixture-only owner不进入生产scan/protection/clear。
        reset_fixture();
        tr=install(0); route_members(0);
        tr=install(1); route_members(1);
        redirect='{default:'0}; redirect.valid=1; redirect.level=1; redirect.flush_itself=1;
        redirect.rob_key=data.get_status(1).get_rob_key();
        item1='{kind:MEMBLOCK_VEC_ISSUE_DATA,uid:1,dynamic_epoch:0,vuopIdx:0,replay_seq:0};
        data.fixture_install_vector_driver_pending_lane(1,item1);
        require(data.vector_redirect_scan_ready(redirect),
                "fixture-only covered owner blocked production scan");
        before_count=expected.caught; expected.expected_id="VEC_ISSUE"; expected.armed=1;
        data.clear_vector_driver_pending_lane(1,item1,data.vector_driver_pending_owner[1].rob_key);
        require(!expected.armed && expected.caught==before_count+1,
                "production clear accepted fixture-only owner");
        require(data.vector_driver_pending_mask[1] &&
                data.vector_driver_pending_owner[1].fixture_only,
                "rejected production clear changed fixture-only state");
        data.fixture_clear_vector_driver_pending_lane(1);
        data.fixture_install_vector_driver_pending_lane(1,item1);
        data.request_redirect_flush(redirect);
        record_idx=data.find_cancel_record_index_by_id(data.active_cancel_record_id);
        require(record_idx>=0 && data.vector_driver_pending_lanes_drained_for_cancel_record(record_idx),
                "fixture-only owner blocked production protection drain");
        data.fixture_clear_vector_driver_pending_lane(1);
        `uvm_info("VEC_REDIRECT_SCAN_SOFT","fixture-only isolation PASS",UVM_LOW)

        // 6. mask/owner、runtime/status、clear身份和active绑定的负例矩阵。
        reset_fixture();
        tr=install(0); route_members(0);
        tr=install(1); route_members(1);
        redirect='{default:'0}; redirect.valid=1; redirect.level=1; redirect.flush_itself=1;
        redirect.rob_key=data.get_status(1).get_rob_key();
        // 负例：故意直接写 mask 制造 mask=1/owner=0 的损坏状态，由 scan 立即拒绝。
        data.vector_driver_pending_mask[0]=1;
        before_count=expected.caught; expected.expected_id="VEC_CANCEL"; expected.armed=1;
        require(!data.vector_redirect_scan_ready(redirect),
                "mask without owner was not rejected");
        require(!expected.armed && expected.caught==before_count+1,
                "mask without owner did not raise VEC_CANCEL");
        reset_fixture();
        tr=install(0); route_members(0);
        tr=install(1); route_members(1);
        redirect.rob_key=data.get_status(1).get_rob_key();
        data.vector_driver_pending_owner[0]='{default:'0};
        data.vector_driver_pending_owner[0].valid=1;
        data.vector_driver_pending_owner[0].uid=1;
        data.vector_driver_pending_owner[0].kind=MEMBLOCK_VEC_ISSUE_DATA;
        data.vector_driver_pending_owner[0].rob_key=redirect.rob_key;
        before_count=expected.caught; expected.expected_id="VEC_CANCEL"; expected.armed=1;
        require(!data.vector_redirect_scan_ready(redirect),
                "owner without mask was not rejected");
        require(!expected.armed && expected.caught==before_count+1,
                "owner without mask did not raise VEC_CANCEL");
        reset_fixture();
        tr=install(0); route_members(0);
        tr=install(1); route_members(1);
        redirect.rob_key=data.get_status(1).get_rob_key();
        item1='{kind:MEMBLOCK_VEC_ISSUE_DATA,uid:1,dynamic_epoch:0,vuopIdx:0,replay_seq:0};
        require(data.reserve_vector_issue(item1,0,ctrl.lq_deq_ptr,1),"negative reservation failed");
        data.install_vector_driver_pending_lane(0,item1);
        correct_rob=data.vector_driver_pending_owner[0].rob_key;
        data.get_status(1).dynamic_epoch=1;
        before_count=expected.caught; expected.expected_id="VEC_CANCEL"; expected.armed=1;
        require(!data.vector_redirect_scan_ready(redirect),
                "status epoch mismatch was not rejected");
        require(!expected.armed && expected.caught==before_count+1,
                "status epoch mismatch did not raise VEC_CANCEL");
        reset_fixture();
        tr=install(0); route_members(0);
        tr=install(1); route_members(1);
        redirect.rob_key=data.get_status(1).get_rob_key();
        item1='{kind:MEMBLOCK_VEC_ISSUE_DATA,uid:1,dynamic_epoch:0,vuopIdx:0,replay_seq:0};
        require(data.reserve_vector_issue(item1,0,ctrl.lq_deq_ptr,1),"replay mismatch reservation failed");
        data.install_vector_driver_pending_lane(0,item1);
        data.vec_runtime_table[1].uop[0].replay_seq=1;
        before_count=expected.caught; expected.expected_id="VEC_CANCEL"; expected.armed=1;
        require(!data.vector_redirect_scan_ready(redirect),
                "runtime replay mismatch was not rejected");
        require(!expected.armed && expected.caught==before_count+1,
                "runtime replay mismatch did not raise VEC_CANCEL");
        reset_fixture();
        tr=install(0); route_members(0);
        tr=install(1); route_members(1);
        redirect.rob_key=data.get_status(1).get_rob_key();
        item1='{kind:MEMBLOCK_VEC_ISSUE_DATA,uid:1,dynamic_epoch:0,vuopIdx:0,replay_seq:0};
        require(data.reserve_vector_issue(item1,0,ctrl.lq_deq_ptr,1),"clear negative reservation failed");
        data.install_vector_driver_pending_lane(0,item1);
        correct_rob=data.vector_driver_pending_owner[0].rob_key;
        before_count=expected.caught; expected.expected_id="VEC_ISSUE"; expected.armed=1;
        data.install_vector_driver_pending_lane(0,item1);
        require(!expected.armed && expected.caught==before_count+1,
                "duplicate install was not rejected");
        wrong_rob=correct_rob; wrong_rob.value=wrong_rob.value+1'b1;
        before_count=expected.caught; expected.expected_id="VEC_ISSUE"; expected.armed=1;
        data.clear_vector_driver_pending_lane(0,item1,wrong_rob);
        require(!expected.armed && expected.caught==before_count+1,
                "wrong rob_key clear was not rejected");
        bad_item=item1; bad_item.replay_seq=item1.replay_seq+1;
        before_count=expected.caught; expected.expected_id="VEC_ISSUE"; expected.armed=1;
        data.clear_vector_driver_pending_lane(0,bad_item,correct_rob);
        require(!expected.armed && expected.caught==before_count+1,
                "wrong item clear was not rejected");
        require(data.vector_driver_pending_mask[0] &&
                data.vector_driver_pending_owner[0].valid,
                "rejected clear modified pending state");
        data.clear_vector_driver_pending_lane(0,item1,correct_rob);
        require(!data.vector_driver_pending_mask[0] &&
                !data.vector_driver_pending_owner[0].valid,
                "valid clear did not clear pending state");
        before_count=expected.caught; expected.expected_id="VEC_ISSUE"; expected.armed=1;
        data.clear_vector_driver_pending_lane(0,item1,correct_rob);
        require(!expected.armed && expected.caught==before_count+1,
                "duplicate clear was not rejected");
        reset_fixture();
        tr=install(0); route_members(0);
        tr=install(1); route_members(1);
        redirect.rob_key=data.get_status(1).get_rob_key();
        item1='{kind:MEMBLOCK_VEC_ISSUE_DATA,uid:1,dynamic_epoch:0,vuopIdx:0,replay_seq:0};
        require(data.reserve_vector_issue(item1,0,ctrl.lq_deq_ptr,1),"unbound covered reservation failed");
        data.install_vector_driver_pending_lane(0,item1);
        data.request_redirect_flush(redirect);
        data.vector_driver_pending_owner[0].cancel_record_id=0;
        data.vector_driver_pending_owner[0].redirect_epoch=0;
        before_count=expected.caught; expected.expected_id="VEC_CANCEL"; expected.armed=1;
        require(!data.vector_redirect_scan_ready(redirect),
                "unbound covered owner was not rejected");
        require(!expected.armed && expected.caught==before_count+1,
                "unbound covered owner did not raise VEC_CANCEL");
        `uvm_info("VEC_REDIRECT_SCAN_SOFT","identity and binding negative matrix PASS",UVM_LOW)

        // 7. VLS与flush-after覆盖：covered阻塞、uncovered older放行。
        reset_fixture();
        tr=install(0); tr=install(1); route_members(0); route_members(1);
        redirect='{default:'0}; redirect.valid=1; redirect.level=0; redirect.flush_itself=0;
        redirect.rob_key=data.get_status(0).get_rob_key();
        item0='{kind:MEMBLOCK_VEC_ISSUE_DATA,uid:0,dynamic_epoch:0,vuopIdx:0,replay_seq:0};
        item1='{kind:MEMBLOCK_VEC_ISSUE_DATA,uid:1,dynamic_epoch:0,vuopIdx:0,replay_seq:0};
        require(data.reserve_vector_issue(item0,0,ctrl.lq_deq_ptr,1),"flush-after older reserve failed");
        data.install_vector_driver_pending_lane(0,item0);
        require(data.reserve_vector_issue(item1,1,ctrl.lq_deq_ptr,1),"flush-after younger reserve failed");
        data.install_vector_driver_pending_lane(1,item1);
        data.cancel_vector_sends_by_redirect(redirect);
        require(!data.vector_redirect_scan_ready(redirect),
                "flush-after covered younger owner did not block scan");
        data.clear_vector_driver_pending_lane(1,item1,
            data.vector_driver_pending_owner[1].rob_key);
        require(data.vector_redirect_scan_ready(redirect),
                "flush-after uncovered older owner blocked scan");
        data.clear_vector_driver_pending_lane(0,item0,
            data.vector_driver_pending_owner[0].rob_key);
        reset_fixture();
        tr=install(0); tr=install(1); route_members(0); route_members(1);
        redirect='{default:'0}; redirect.valid=1; redirect.level=1; redirect.flush_itself=0;
        redirect.is_vls_exception=1; redirect.rob_key=data.get_status(0).get_rob_key();
        item0='{kind:MEMBLOCK_VEC_ISSUE_DATA,uid:0,dynamic_epoch:0,vuopIdx:0,replay_seq:0};
        item1='{kind:MEMBLOCK_VEC_ISSUE_DATA,uid:1,dynamic_epoch:0,vuopIdx:0,replay_seq:0};
        require(data.reserve_vector_issue(item0,0,ctrl.lq_deq_ptr,1),"VLS target reserve failed");
        data.install_vector_driver_pending_lane(0,item0);
        require(data.reserve_vector_issue(item1,1,ctrl.lq_deq_ptr,1),"VLS younger reserve failed");
        data.install_vector_driver_pending_lane(1,item1);
        data.cancel_vector_sends_by_redirect(redirect);
        require(!data.vector_redirect_scan_ready(redirect),
                "VLS covered target owner did not block scan");
        data.clear_vector_driver_pending_lane(0,item0,
            data.vector_driver_pending_owner[0].rob_key);
        require(!data.vector_redirect_scan_ready(redirect),
                "VLS covered younger owner did not block scan");
        data.clear_vector_driver_pending_lane(1,item1,
            data.vector_driver_pending_owner[1].rob_key);
        require(data.vector_redirect_scan_ready(redirect),
                "cleared VLS covered owners still blocked scan");
        `uvm_info("VEC_REDIRECT_SCAN_SOFT","VLS and flush-after coverage PASS",UVM_LOW)

        reset_fixture();
        uvm_report_cb::delete(null,expected);
        `uvm_info("VEC_REDIRECT_SCAN_SOFT_PASS",
                  "pending owner scope, binding, protection drain, fixture isolation and negative matrix PASS; software only",
                  UVM_LOW)
    endfunction

    virtual task body();
        seq_csr_common::init(); data=common_data_transaction::get(); ctrl=lsq_ctrl_model::get();
        scheduler=memblock_vector_issue_scheduler::type_id::create("vector_issue_test_scheduler");
        catcher=new(); uvm_report_cb::add(null,catcher);
        test_pool_selection(); test_ordered_store_forward_progress(); test_unordered_store_fault_results(); test_partial_fault_terminal_admission(); test_deleted_scalar_mmio_vector_alias(); test_canceled_fault_allocation_sample(); test_payload_and_replay_binding(); test_fof_candidates(); test_redirect_coverage();
        test_real_feedback_handler_semantics(); test_vector_cancel_protection_semantics();
        test_store_feedback_identity_lifetime();
        test_scalar_sq_capture_isolation(); test_uncovered_vector_retire_during_redirect();
        test_redirect_scan_ready_pending_scope();
        reset_fixture(); uvm_report_cb::delete(null,catcher);
        `uvm_info("VEC_ISSUE_TEST",$sformatf("chapter 6 software checks passed: checks=%0d; no RTL issue/WB exercised",checks),UVM_LOW)
    endtask
endclass
`endif
