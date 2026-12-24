`ifndef SOFT_TEST_VECTOR_RUNTIME_SEQUENCE__SV
`define SOFT_TEST_VECTOR_RUNTIME_SEQUENCE__SV

// 中文注释：仅拦截本专项显式预期的 VEC_RUNTIME 协议错误；其它报告保持原严重级别。
class soft_test_vector_runtime_catcher extends uvm_report_catcher;
    int unsigned expected_errors, caught_errors;
    function new(string name="soft_test_vector_runtime_catcher"); super.new(name); endfunction
    virtual function action_e catch();
        if (get_id() == "VEC_RUNTIME" && get_severity() == UVM_ERROR && expected_errors != 0) begin
            expected_errors--; caught_errors++;
            return CAUGHT;
        end
        return THROW;
    endfunction
endclass

// 抽象职责：人工提交已确认事件，验证第四章状态表，不模拟 DUT 内部 flow 或公共 LSQ 分配器。
// directed_vector 继承第三章软件 fixture；人工 epoch/commit 变化只留在本软件 sequence。
class soft_test_vector_runtime_sequence extends soft_test_vector_static_sequence;
    `uvm_object_utils(soft_test_vector_runtime_sequence)
    soft_test_vector_runtime_catcher catcher;
    int unsigned checks;
    function new(string name="soft_test_vector_runtime_sequence"); super.new(name); endfunction

    function void require(input bit condition, input string message);
        checks++;
        if (!condition) `uvm_fatal("VEC_RUNTIME_TEST",message)
    endfunction

    // 抽象职责：软件fixture预留若干UID时，也必须建立完整主表/状态表后才能激活。
    // 未参与当前检查的UID是未激活的普通load，只补齐静态元数据；不制造入队/提交事实。
    // 就绪位仅由正式完整性检查发布，ROB准入检查保持启用，helper不进入真实DUT路径。
    function void complete_fixture_main_table();
        for(memblock_uid_t uid=0;uid<data.main_trans_num;uid++) begin
            if(data.main_table_by_uid[uid]==null) begin
                main_control_transaction spare;
                spare=main_control_transaction::type_id::create($sformatf("fixture_inactive_%0d",uid));
                spare.op_class=MEMBLOCK_OP_CLASS_INT_LOAD;
                spare.robIdx_flag=0; spare.robIdx_value=uid;
                apply_op_class_template(spare,MEMBLOCK_LSUOP_LD);
                data.set_main_transaction(uid,spare);
            end
            if(data.status_by_uid[uid]==null) void'(data.init_status_for_uid(uid));
        end
        while(data.next_uid<data.main_trans_num) void'(data.alloc_uid());
        data.check_main_table_complete();
    endfunction

    function main_control_transaction install(input memblock_uid_t uid,
        input memblock_vec_form_e form=MEMBLOCK_VEC_FORM_NORMAL,
        input bit store=0, input int lmul=0, input int vl=4, input bit mask_off=0,
        input memblock_vec_mode_e mode=MEMBLOCK_VEC_MODE_STRIDED);
        main_control_transaction tr;
        tr=directed_vector(uid,form,(form == MEMBLOCK_VEC_FORM_NORMAL ? mode : MEMBLOCK_VEC_MODE_UNIT_STRIDE),2,2,lmul,vl,
                           seq_csr_common::get_main_vaddr_base()+4096,4);
        if (form != MEMBLOCK_VEC_FORM_NORMAL) begin
            tr.vec_table.static_cfg.v_mode=MEMBLOCK_VEC_MODE_UNIT_STRIDE;
            tr.vec_table.derive_vector_layout();
            memblock_vector_static_builder::build_uops(tr,seq_csr_common::get_vector_gen_cfg());
        end
        if (store) memblock_vector_static_builder::set_direction(tr,0);
        if (mask_off) begin
            tr.vec_table.static_cfg.vm=0; tr.vec_table.static_cfg.src_mask=0;
        end
        tr.robIdx_flag=0; tr.robIdx_value=uid;
        data.set_main_transaction(uid,tr);
        void'(data.init_vector_status_for_uid(uid));
        complete_fixture_main_table();
        require(data.activate_vector_uid(uid),"vector activation failed");
        return tr;
    endfunction

    function memblock_vec_runtime_event_t event_for(input memblock_vec_runtime_event_kind_e kind,
        input memblock_uid_t uid=0, input int unsigned idx=0);
        memblock_vec_runtime_event_t ev;
        ev='{default:'0};
        ev.kind=kind; ev.uid=uid; ev.vuopIdx=idx;
        ev.dynamic_epoch=data.get_status(uid).dynamic_epoch;
        if (data.vec_runtime_table.exists(uid)) begin
            ev.count=data.vec_runtime_table[uid].range_size;
            ev.lq_start.value=(idx*ev.count)%`MEMBLOCK_DUT_LQ_SIZE;
            ev.sq_start.value=(idx*ev.count)%`MEMBLOCK_DUT_SQ_SIZE;
        end
        ev.replay_mask=1; ev.replay_mb_idx=3;
        if (kind==MEMBLOCK_VEC_FAULT) ev.exception_vec=24'h2000;
        ev.wb_data=MEMBLOCK_DUT_VLEN'(64'h12345678+idx);
        return ev;
    endfunction

    function void emit(input memblock_vec_runtime_event_t ev,
        input memblock_vec_update_result_e expected=MEMBLOCK_VEC_APPLIED);
        memblock_vec_update_result_e actual;
        if (expected == MEMBLOCK_VEC_INVALID) catcher.expected_errors++;
        actual=data.apply_vector_runtime_event(ev);
        // 软件fixture直接发ISSUE，不经过真实driver入口；仅在合法人工ISSUE后补本fixture的接受历史。
        if (ev.kind==MEMBLOCK_VEC_ISSUE && actual==MEMBLOCK_VEC_APPLIED)
            data.vec_runtime_table[ev.uid].uop[ev.vuopIdx].fire_count++;
        require(actual == expected,$sformatf("kind=%0d uid=%0d idx=%0d expected=%0d actual=%0d",
                ev.kind,ev.uid,ev.vuopIdx,expected,actual));
        require(catcher.expected_errors == 0,"expected protocol error was not reported");
    endfunction

    function void enqueue_and_route(input memblock_uid_t uid=0);
        for (int unsigned i=0;i<data.vec_runtime_table[uid].data_uop_num;i++) begin
            emit(event_for(MEMBLOCK_VEC_ENQUEUE,uid,i));
            emit(event_for(MEMBLOCK_VEC_ROUTE,uid,i));
        end
    endfunction

    function void complete_uop(input memblock_uid_t uid, input int unsigned idx);
        emit(event_for(MEMBLOCK_VEC_ISSUE,uid,idx));
        emit(event_for(MEMBLOCK_VEC_WRITEBACK,uid,idx));
    endfunction

    function void test_normal();
        main_control_transaction tr, scalar;
        memblock_vector_runtime rt;
        memblock_vec_runtime_event_t ev;
        data.reset_all_tables(8);
        tr=install(0,MEMBLOCK_VEC_FORM_NORMAL,0,2,8);
        rt=data.vec_runtime_table[0];
        scalar=main_control_transaction::type_id::create("scalar_isolation");
        scalar.op_class=MEMBLOCK_OP_CLASS_INT_LOAD; scalar.robIdx_value=5;
        apply_op_class_template(scalar,MEMBLOCK_LSUOP_LD);
        data.set_main_transaction(5,scalar); void'(data.init_status_for_uid(5));
        require(rt.uop.size()==4 && rt.range_size==4,"runtime shape differs from final static layout");
        require(data.uid_by_active_rob.num()==1 && data.uid_by_lq.num()==0 && data.uid_by_sq.num()==0,
                "activation created duplicate ROB or premature LSQ owners");
        emit(event_for(MEMBLOCK_VEC_ENQUEUE));
        emit(event_for(MEMBLOCK_VEC_ISSUE),MEMBLOCK_VEC_INVALID);
        emit(event_for(MEMBLOCK_VEC_ROUTE));
        require(data.vector_can_issue(0,0,0) && !data.get_status(0).enq &&
                !rt.initial_route_done && data.get_active_scan_end_uid()==1,
                "confirmed member did not open before whole macro admission");
        for (int unsigned i=1;i<4;i++) begin
            emit(event_for(MEMBLOCK_VEC_ROUTE,0,i),MEMBLOCK_VEC_INVALID);
            emit(event_for(MEMBLOCK_VEC_ENQUEUE,0,i));
            emit(event_for(MEMBLOCK_VEC_ROUTE,0,i));
        end
        emit(event_for(MEMBLOCK_VEC_ENQUEUE),MEMBLOCK_VEC_DUPLICATE);
        ev=event_for(MEMBLOCK_VEC_ENQUEUE); ev.lq_start.value=1;
        emit(ev,MEMBLOCK_VEC_INVALID);
        emit(event_for(MEMBLOCK_VEC_ROUTE),MEMBLOCK_VEC_DUPLICATE);
        require(data.dispatch_progress.max_enqueued_uid_valid &&
                data.dispatch_progress.max_enqueued_uid==0 && data.vector_can_issue(0,0,3),
                "public admission progress or issue eligibility not synchronized");
        data.get_status(0).issue_killed=1;
        require(!data.vector_can_issue(0,0,3),"public issue kill was ignored");
        data.get_status(0).issue_killed=0;
        data.active_redirect='{default:'0};
        data.active_redirect.valid=1; data.active_redirect.flush_itself=1;
        data.active_redirect.rob_key=tr.get_rob_key();
        require(!data.vector_can_issue(0,0,3),"covering redirect did not block issue");
        emit(event_for(MEMBLOCK_VEC_ISSUE,0,3),MEMBLOCK_VEC_STALE);
        require(!rt.uop[3].issue_accepted && rt.uop[3].issue_pending,"blocked fire changed pending state");
        data.active_redirect.valid=0;
        // 静态 lastUop 最先写回，宏指令仍不能完成。
        complete_uop(0,3);
        require(!data.vector_execution_done(0) && rt.written_back_count==1,"lastUop prematurely completed macro");
        emit(event_for(MEMBLOCK_VEC_WRITEBACK,0,3),MEMBLOCK_VEC_INVALID);
        emit(event_for(MEMBLOCK_VEC_ISSUE,0,0));
        emit(event_for(MEMBLOCK_VEC_STORE_REPLAY,0,0),MEMBLOCK_VEC_INVALID);
        emit(event_for(MEMBLOCK_VEC_ISSUE,0,1));
        emit(event_for(MEMBLOCK_VEC_WRITEBACK,0,1));
        emit(event_for(MEMBLOCK_VEC_WRITEBACK,0,0));
        complete_uop(0,2);
        require(data.vector_execution_done(0) && data.get_status(0).writeback && !data.vector_retire_ready(0),
                "execution completion confused with commit or release");
        ev=event_for(MEMBLOCK_VEC_RELEASE); ev.count=2;
        emit(ev); emit(ev,MEMBLOCK_VEC_DUPLICATE);
        ev.offset=1; emit(ev,MEMBLOCK_VEC_INVALID);
        require(rt.released_count==2,"overlapping release changed counters");
        ev.offset=2; emit(ev);
        for (int unsigned i=1;i<3;i++) emit(event_for(MEMBLOCK_VEC_RELEASE,0,i));
        data.set_status_field(0,MEMBLOCK_STATUS_ROB_COMMIT,1);
        require(!data.vector_retire_ready(0),"commit bypassed remaining range");
        emit(event_for(MEMBLOCK_VEC_RELEASE,0,3));
        require(data.vector_retire_ready(0) && !data.get_status(0).terminal_done,
                "retire query must not fabricate final retirement");
        ev=event_for(MEMBLOCK_VEC_WRITEBACK,5);
        emit(ev,MEMBLOCK_VEC_INVALID);
        require(!data.get_status(5).active && !data.get_status(5).writeback && !data.vec_runtime_table.exists(5),
                "vector path mutated scalar state");
    endfunction

    function void test_replay_cancel();
        main_control_transaction tr;
        memblock_vector_runtime rt;
        memblock_vec_runtime_event_t ev, old_event;
        status_transaction status;
        data.reset_all_tables(8);
        tr=install(0,MEMBLOCK_VEC_FORM_NORMAL,1,1,4);
        rt=data.vec_runtime_table[0];
        enqueue_and_route();
        emit(event_for(MEMBLOCK_VEC_ISSUE));
        emit(event_for(MEMBLOCK_VEC_STORE_REPLAY));
        require(rt.replay_pending_count==1 && rt.outstanding_count==0 && rt.written_back_count==0 &&
                rt.uop[0].replay_mb_idx==3,"store replay lost pending identity or counted completion");
        emit(event_for(MEMBLOCK_VEC_STORE_REPLAY),MEMBLOCK_VEC_INVALID);
        emit(event_for(MEMBLOCK_VEC_WRITEBACK),MEMBLOCK_VEC_INVALID);
        emit(event_for(MEMBLOCK_VEC_ISSUE));
        ev=event_for(MEMBLOCK_VEC_STORE_REPLAY); ev.replay_mask=2; ev.replay_mb_idx=4;
        emit(ev);
        require(rt.uop[0].replay_seq==2 && rt.uop[0].replay_mask==2 && rt.uop[0].replay_mb_idx==4,
                "second replay did not preserve actual mask/index");
        emit(event_for(MEMBLOCK_VEC_ISSUE));
        emit(event_for(MEMBLOCK_VEC_WRITEBACK));
        emit(event_for(MEMBLOCK_VEC_ISSUE,0,1));
        emit(event_for(MEMBLOCK_VEC_STORE_REPLAY,0,1));
        old_event=event_for(MEMBLOCK_VEC_WRITEBACK,0,1);
        emit(event_for(MEMBLOCK_VEC_CANCEL));
        emit(event_for(MEMBLOCK_VEC_CANCEL),MEMBLOCK_VEC_DUPLICATE);
        emit(old_event,MEMBLOCK_VEC_STALE);
        emit(event_for(MEMBLOCK_VEC_ISSUE,0,1),MEMBLOCK_VEC_STALE);
        require(rt.canceled && rt.replay_pending_count==0 && rt.outstanding_count==0 &&
                !rt.resources_released() && !data.vector_execution_done(0),"cancel fabricated resource release or success");
        for (int unsigned i=0;i<rt.data_uop_num;i++) emit(event_for(MEMBLOCK_VEC_RELEASE,0,i));
        // 软件模拟公共 recovery 已完成 owner/epoch 更新；生产实现仍由第八章统一负责。
        status=data.get_status(0);
        data.uid_by_active_rob.delete(rob_order_util::rob_to_map_key(status.get_rob_key()));
        status.reset(0); status.snapshot_from_main(tr); status.dynamic_epoch=1;
        require(data.activate_vector_uid(0),"clean recovered instance could not reactivate");
        require(data.vec_runtime_table[0] != rt && data.vec_runtime_table[0].written_back_count==0 &&
                !data.vec_runtime_table[0].initial_route_done,"new instance inherited old mutable state");
        emit(old_event,MEMBLOCK_VEC_STALE);
        ev=event_for(MEMBLOCK_VEC_WRITEBACK); ev.dynamic_epoch=2;
        emit(ev,MEMBLOCK_VEC_INVALID);
    endfunction

    function void test_fof_zero_fault();
        main_control_transaction tr;
        memblock_vector_runtime rt;
        memblock_vec_runtime_event_t ev;
        data.reset_all_tables(8);
        tr=install(0,MEMBLOCK_VEC_FORM_FOF,0,1,4);
        rt=data.vec_runtime_table[0];
        enqueue_and_route();
        require(rt.fof_tail_prepared && !rt.fof_tail_pending,"tail preparation opened issue eligibility");
        emit(event_for(MEMBLOCK_VEC_TAIL_ISSUE),MEMBLOCK_VEC_INVALID);
        complete_uop(0,0); complete_uop(0,1);
        require(!rt.fof_tail_pending,"DATA WB must not replace LQ completion gate");
        begin
            memblock_lq_key_t head;
            head='{default:'0}; head.value=4;
            require(!data.refresh_vector_tail_eligibility(0,head,1,0),"tail ignored merge confirmation");
            require(!data.refresh_vector_tail_eligibility(0,head,1,1),"head snapshot bypassed resource settlement");
            foreach(rt.uop[i]) emit(event_for(MEMBLOCK_VEC_RELEASE,0,i));
            require(data.refresh_vector_tail_eligibility(0,head,1,1),"settled LQ resources did not open tail");
        end
        require(rt.fof_tail_pending && !data.vector_execution_done(0) && rt.uop.size()==2,
                "FOF data completion skipped true tail or changed D");
        ev=event_for(MEMBLOCK_VEC_TAIL_ISSUE); ev.vuopIdx=999; emit(ev);
        ev.kind=MEMBLOCK_VEC_TAIL_WRITEBACK; ev.final_vl=3; emit(ev);
        require(data.vector_execution_done(0) && rt.fof_final_vl==3 && rt.written_back_count==2,
                "tail was counted as a data-uop");
        emit(ev,MEMBLOCK_VEC_INVALID);
        tr=install(1,MEMBLOCK_VEC_FORM_NORMAL,0,0,0);
        rt=data.vec_runtime_table[1];
        require(!data.vector_execution_done(1),"VL=0 falsely completed without issue");
        enqueue_and_route(1); complete_uop(1,0);
        require(data.vector_execution_done(1),"VL=0 did not complete by normal writeback");
        tr=install(2,MEMBLOCK_VEC_FORM_NORMAL,0,0,4,1);
        enqueue_and_route(2); complete_uop(2,0);
        require(data.vector_execution_done(2),"all mask-off uop did not follow normal lifecycle");
        tr=install(3);
        enqueue_and_route(3); emit(event_for(MEMBLOCK_VEC_ISSUE,3));
        ev=event_for(MEMBLOCK_VEC_FAULT,3); ev.exception_vec=24'h2000; emit(ev);
        require(data.get_status(3).exception_pending && data.get_status(3).fault &&
                !data.vector_execution_done(3) && !data.vec_runtime_table[3].resources_released(),
                "fault fabricated normal completion or released resources");
        emit(event_for(MEMBLOCK_VEC_WRITEBACK,3),MEMBLOCK_VEC_INVALID);
        emit(event_for(MEMBLOCK_VEC_RELEASE,3));
        require(!data.vector_retire_ready(3),"fault entered normal retirement");
        tr=install(4,MEMBLOCK_VEC_FORM_FOF,0,0,4);
        enqueue_and_route(4); emit(event_for(MEMBLOCK_VEC_ISSUE,4));
        ev=event_for(MEMBLOCK_VEC_FAULT,4); ev.exception_vec=1; emit(ev);
        require(!data.get_status(4).issue_killed,"FOF DATA fault broadcast a premature issue kill");
        emit(event_for(MEMBLOCK_VEC_CANCEL,4));
        require(data.vec_runtime_table[4].fof_tail_canceled,"cancel did not cancel FOF tail");
        emit(event_for(MEMBLOCK_VEC_TAIL_WRITEBACK,4),MEMBLOCK_VEC_STALE);
    endfunction

    // 软件事件专项：真实handler使用同一转换/状态代码，但本函数的raw是明确的软件fixture。
    // 验证异常DATA返回后，未发出的其它成员仍能发射；不宣称硬件时序已验证。
    function void test_vector_wb_semantics();
        main_control_transaction tr;
        memblock_vector_runtime rt;
        memblock_vector_writeback_handler handler;
        memblock_sync_pkg::dispatch_raw_vec_wb_t raw;
        memblock_wb_event_t wb;
        memblock_vec_runtime_event_t ev;
        data.reset_all_tables(8);
        tr=install(0,MEMBLOCK_VEC_FORM_NORMAL,0,1,4);
        rt=data.vec_runtime_table[0]; enqueue_and_route(0);
        handler=memblock_vector_writeback_handler::type_id::create("soft_vector_wb_handler");
        emit(event_for(MEMBLOCK_VEC_ISSUE,0,0));
        rt.uop[0].fire_count=1; rt.uop[0].last_fire_sample_seq=1;
        raw='{default:'0}; raw.valid=1; raw.sample_seq=2;
        raw.sample_flush_epoch=memblock_sync_pkg::dispatch_flush_epoch;
        raw.rob_value=tr.robIdx_value; raw.rob_flag=tr.robIdx_flag;
        raw.vuop_idx=0; raw.pdest=tr.vec_table.uop[0].pdest;
        raw.vec_wen=1; raw.trigger=4'hf; raw.exception_vec=24'h2000;
        raw.data=128'h1234; raw.vstart=2; raw.vl=4;
        require(handler.convert(raw,wb) && handler.handle(wb),"fault raw WB did not reach DATA runtime");
        require(rt.uop[0].fault && rt.uop[0].wb_snapshot.vstart==2 &&
                !data.get_status(0).issue_killed && data.vector_can_issue(0,rt.dynamic_epoch,1),
                "DATA0 fault blocked a still-eligible DATA1 or lost exception metadata");
        emit(event_for(MEMBLOCK_VEC_ISSUE,0,1));
        rt.uop[1].fire_count=1; rt.uop[1].last_fire_sample_seq=3;
        raw.sample_seq=4; raw.vuop_idx=1; raw.pdest=tr.vec_table.uop[1].pdest;
        raw.exception_vec=0; raw.data=128'h5678;
        require(handler.convert(raw,wb) && handler.handle(wb),"normal DATA after another DATA fault was lost");
        require(rt.uop[1].written_back && rt.outstanding_count==0 && rt.fault_count==1 &&
                !data.get_status(0).pass && !data.vector_execution_done(0),
                "fault macro became a normal successful result");
        // 新活动实例不能消费在其activation之前采集的raw；这是采样证据，不猜硬件epoch。
        rt.activation_flush_epoch=raw.sample_flush_epoch+1;
        require(!handler.convert(raw,wb),"captured old-flush WB was relabeled as current epoch");
        rt.activation_flush_epoch=raw.sample_flush_epoch;
    endfunction

    function void test_partial_cancel();
        main_control_transaction tr;
        memblock_vector_runtime rt;
        memblock_vec_runtime_event_t ev;
        status_transaction status;
        data.reset_all_tables(8);
        tr=install(0,MEMBLOCK_VEC_FORM_NORMAL,0,1,4);
        rt=data.vec_runtime_table[0];
        emit(event_for(MEMBLOCK_VEC_ENQUEUE));
        require(!rt.enq_done() && !data.get_status(0).enq && !rt.initial_route_done,
                "partial admission opened macro route");
        emit(event_for(MEMBLOCK_VEC_CANCEL));
        emit(event_for(MEMBLOCK_VEC_ENQUEUE,0,1),MEMBLOCK_VEC_STALE);
        require(!rt.resources_released(),"partial cancel lost confirmed range");
        // 公共 epoch 可先更新，但旧资源未完成时不能建立新运行项。
        status=data.get_status(0);
        catcher.expected_errors++;
        require(!data.activate_vector_uid(0),"activation accepted uncleared public recovery flags");
        require(catcher.expected_errors==0,"activation rejection did not report protocol error");
        ev=event_for(MEMBLOCK_VEC_RELEASE);
        data.uid_by_active_rob.delete(rob_order_util::rob_to_map_key(status.get_rob_key()));
        status.reset(0); status.snapshot_from_main(tr); status.dynamic_epoch=1;
        catcher.expected_errors++;
        require(!data.activate_vector_uid(0),"activation replaced an old runtime with unreleased resources");
        require(catcher.expected_errors==0,"unreleased resource rejection did not report protocol error");
        emit(ev);
        require(rt.resources_released() && rt.enqueued_count==1 && rt.released_count==rt.range_size &&
                !status.lsq_deq && !status.enq && status.dynamic_epoch==1,
                "old range release lost resources or modified public new instance");
        require(data.activate_vector_uid(0),"partial-cancel instance did not rebuild after recovery");
        require(data.vec_runtime_table[0].enqueued_count==0 && !data.vec_runtime_table[0].canceled,
                "partial-cancel resource state leaked into new epoch");
        ev=event_for(MEMBLOCK_VEC_ENQUEUE); ev.dynamic_epoch=0; emit(ev,MEMBLOCK_VEC_STALE);
        ev.uid=100; emit(ev,MEMBLOCK_VEC_INVALID);
    endfunction

    // 抽象职责：只在软件专项注入真实释放事实，验证资源周转；不假冒 raw monitor。
    function void release_member_entries(input memblock_uid_t uid, input int unsigned idx);
        lsq_ctrl_model ctrl;
        memblock_vector_runtime rt;
        memblock_lq_key_t lk;
        memblock_sq_key_t sk;
        ctrl=lsq_ctrl_model::get(); rt=data.vec_runtime_table[uid];
        for (int unsigned i=0;i<rt.range_size;i++) begin
            lk=lsq_ctrl_model::advance_lq_key(rt.uop[idx].lq_start,i);
            sk=lsq_ctrl_model::advance_sq_key(rt.uop[idx].sq_start,i);
            if (rt.is_store) require(sk==ctrl.sq_deq_ptr,"software release not at SQ head");
            else require(lk==ctrl.lq_deq_ptr,"software release not at LQ head");
            ctrl.settle_vector_entry(rt.is_store,lk,sk);
            if (rt.is_store) ctrl.release_sq(1); else ctrl.release_lq(1);
        end
    endfunction

    // 抽象职责：消费已经建立的真实向量候选，注入 fire/WB，供 allocator 软件闭环。
    // 本函数不实现第六章的 DUT 发射时序；物理接口接通后由正式 issue sequence 替代。
    function void consume_vector_candidate(input memblock_uid_t uid);
        memblock_vec_issue_item_t item;
        memblock_vector_runtime rt;
        memblock_vector_writeback_handler feedback_handler;
        memblock_sync_pkg::dispatch_raw_iq_feedback_t raw;
        memblock_wb_event_t feedback;
        require(data.vector_unordered_issue_q.size()!=0,"missing confirmed vector issue item");
        item=data.vector_unordered_issue_q.pop_front();
        require(item.uid==uid && data.vector_can_issue(uid,item.dynamic_epoch,item.vuopIdx),
                "issue candidate lost identity or member eligibility");
        complete_uop(uid,item.vuopIdx);
        rt=data.vec_runtime_table[uid];
        if (rt.is_store) begin
            // allocator软件闭环原来只注入ISSUE/WB；补当前DATA的人工hit，验证完整键可周转。
            // 仍经生产converter/handler，不把此人工输入当DUT反馈或实际发射时序。
            raw=memblock_sync_pkg::make_empty_raw_iq_feedback();
            raw.valid=1; raw.vector_feedback=1; raw.hit=1; raw.sq_valid=1;
            raw.sq_flag=rt.uop[item.vuopIdx].sq_start.flag;
            raw.sq_value=rt.uop[item.vuopIdx].sq_start.value;
            raw.sample_seq=1000+item.vuopIdx; raw.sample_flush_epoch=rt.activation_flush_epoch;
            feedback_handler=memblock_vector_writeback_handler::type_id::create("allocator_feedback_handler");
            require(feedback_handler.convert_feedback(raw,feedback) && feedback_handler.handle_feedback(feedback),
                    "completed allocator store did not consume success feedback");
        end
        release_member_entries(uid,item.vuopIdx);
    endfunction

    function void test_streaming_allocation(input bit store, input bit cancel_on_wrap=0);
        main_control_transaction tr;
        memblock_vector_runtime rt;
        lsq_ctrl_model ctrl;
        memblock_lq_key_t lk, initial_main_lq;
        memblock_sq_key_t sk, initial_main_sq;
        memblock_vec_runtime_event_t ev;
        int unsigned capacity, stalls;
        memblock_sq_map_key_t reused_key;
        memblock_redirect_payload_t redirect;
        memblock_lsq_cancel_record_t record;
        data.reset_all_tables(8); ctrl=lsq_ctrl_model::get(); ctrl.reset();
        tr=directed_vector(0,MEMBLOCK_VEC_FORM_NORMAL,MEMBLOCK_VEC_MODE_STRIDED,
             0,0,3,128,seq_csr_common::get_main_vaddr_base()+4096,1);
        if (store) memblock_vector_static_builder::set_direction(tr,0);
        tr.robIdx_value=0; tr.robIdx_flag=0;
        initial_main_lq=tr.get_lq_key(); initial_main_sq=tr.get_sq_key();
        data.set_main_transaction(0,tr); void'(data.init_vector_status_for_uid(0));
        complete_fixture_main_table();
        capacity=store ? MEMBLOCK_SQ_SIZE : MEMBLOCK_LQ_SIZE;
        require(tr.vec_table.layout.data_uop_num*tr.vec_table.layout.data_uop_numLsElem>capacity,
                "large macro fixture does not exceed LSQ capacity");
        for (int unsigned idx=0;idx<tr.vec_table.layout.data_uop_num;idx++) begin
            if (!ctrl.can_allocate_vector_member(0,idx)) begin
                stalls++;
                consume_vector_candidate(0);
            end
            require(ctrl.can_allocate_vector_member(0,idx),"released capacity did not unblock next member");
            lk=ctrl.lq_enq_ptr; sk=ctrl.sq_enq_ptr;
            ctrl.commit_vector_launch(0,idx,lk,sk);
            rt=data.vec_runtime_table[0];
            require(!rt.uop[idx].range_confirmed && !rt.uop[idx].initial_routed &&
                    rt.uop[idx].allocation_valid && !rt.uop[idx].allocation_sampled,
                    "launch prematurely confirmed or routed a member");
            require(!ctrl.can_allocate_vector_member(0,idx),"pending member allocated twice");
            require(rt.uop[idx].lq_start==lk && rt.uop[idx].sq_start==sk,
                    "allocation did not retain both pointer snapshots");
            require(!data.get_status(0).enq && data.get_active_scan_end_uid()==1,
                    "partial macro missing from active window or enqueued prematurely");
            require(data.uid_by_active_rob.num()==1 && data.uid_by_lq.num()==0 && data.uid_by_sq.num()==0,
                    "member allocation duplicated ROB or scalar owner");
            data.sample_vector_allocation(0,0,idx,100+idx,1);
            data.sample_vector_allocation(0,0,idx,100+idx,1);
            require(data.vector_can_issue(0,0,idx),"sampled member cannot issue before whole macro");
            require(rt.enqueued_count==idx+1 && rt.routed_count==idx+1,
                    "duplicate sample changed progress or routing");
            require(ctrl.lq_free_count+data.vec_range_owner_by_lq.num()==MEMBLOCK_LQ_SIZE &&
                    ctrl.sq_free_count+data.vec_range_owner_by_sq.num()==MEMBLOCK_SQ_SIZE,
                    "vector allocation resource conservation failed");
            require(tr.get_lq_key()==initial_main_lq && tr.get_sq_key()==initial_main_sq,
                    "runtime allocation overwrote static macro pointer fields");
            if (store && idx==rt.data_uop_num-1) begin
                reused_key=rob_order_util::sq_to_map_key(rt.uop[idx].sq_start);
                require(rt.uop[idx].sq_start==rt.uop[0].sq_start && rt.uop[0].terminal &&
                        rt.uop[0].feedback_success_seen && !rt.uop[idx].terminal &&
                        data.vector_store_feedback_owner_by_sq[reused_key].vuopIdx==idx,
                        "128-flow store did not reuse complete base key with current DATA owner");
                if (cancel_on_wrap) begin
                    // 人工冻结取消采样边界；正式保护交接和身份清理由生产API完成。
                    redirect='{default:'0}; redirect.valid=1; redirect.level=1;
                    redirect.flush_itself=1; redirect.rob_key=rt.rob_key;
                    data.request_redirect_flush(redirect);
                    record=data.cancel_record_q[0]; record.redirect_anchor_valid=1;
                    record.redirect_lsq_sample_seq=1000; record.compare_snapshot_sample_seq=1002;
                    data.cancel_record_q[0]=record;
                    data.prepare_vector_redirect_reissue(0,redirect);
                    require(data.vector_store_feedback_owner_by_sq.num()==0 &&
                            data.pending_sq_cancel_count==rt.enqueued_count*rt.range_size-rt.released_count &&
                            data.vector_protected_sq[reused_key].vuop_idx==idx,
                            "redirect cleanup deleted rebound owner early or lost exact cancel/protected identity");
                    `uvm_info("VEC_FB_IDENTITY_SOFT","rebound_base_redirect_cleanup PASS",UVM_LOW)
                    return;
                end
            end
        end
        require(stalls!=0 && data.get_status(0).enq && rt.enq_done(),
                "large macro did not stall and complete incremental admission");
        while (data.vector_unordered_issue_q.size()!=0) consume_vector_candidate(0);
        require(data.vector_execution_done(0) && rt.resources_released() &&
                ctrl.lq_free_count==MEMBLOCK_LQ_SIZE && ctrl.sq_free_count==MEMBLOCK_SQ_SIZE &&
                data.vec_range_owner_by_lq.num()==0 && data.vec_range_owner_by_sq.num()==0,
                "large macro failed execution/resource convergence");
        if (store) begin
            require(data.vector_store_feedback_owner_by_sq.num()==0,
                    "completed 128-flow store retained DATA feedback identity");
            `uvm_info("VEC_FB_IDENTITY_SOFT","single_macro_full_sq_key_wrap PASS",UVM_LOW)
        end
    endfunction

    function void test_pending_redirect_and_wrap();
        main_control_transaction tr;
        memblock_vector_runtime rt;
        lsq_ctrl_model ctrl;
        memblock_lq_key_t lk;
        memblock_sq_key_t sk;
        int unsigned free_after_launch;
        data.reset_all_tables(8); ctrl=lsq_ctrl_model::get(); ctrl.reset();
        tr=install(0,MEMBLOCK_VEC_FORM_NORMAL,0,1,4); rt=data.vec_runtime_table[0];
        ctrl.lq_enq_ptr.value=MEMBLOCK_LQ_SIZE-2; ctrl.lq_deq_ptr=ctrl.lq_enq_ptr;
        lk=ctrl.lq_enq_ptr; sk=ctrl.sq_enq_ptr;
        // 软件模拟 driver 已 launch、入账前同拍观察到 redirect：必须登记事实而非漏账。
        data.active_redirect='{default:'0}; data.active_redirect.valid=1;
        data.active_redirect.flush_itself=1; data.active_redirect.rob_key=tr.get_rob_key();
        require(!ctrl.can_allocate_vector_member(0,0),"redirect did not block a new candidate");
        ctrl.commit_vector_launch(0,0,lk,sk);
        free_after_launch=ctrl.lq_free_count;
        require(ctrl.lq_enq_ptr.flag && ctrl.lq_enq_ptr.value==2,
                "range wrap lost flag/value");
        require(!rt.resources_released() && data.vec_range_owner_by_lq.num()==4,
                "pending allocation not included in resource ownership");
        data.cancel_vector_issue_work(0,0);
        data.sample_vector_allocation(0,0,0,200,0);
        require(rt.uop[0].allocation_sampled && rt.enqueued_count==0 &&
                ctrl.lq_free_count==free_after_launch && data.vec_range_owner_by_lq.num()==4 &&
                data.vector_unordered_issue_q.size()==0 && !rt.resources_released(),
                "redirect discarded pending sample, routed stale work or returned resources early");
        release_member_entries(0,0);
        require(rt.resources_released() && ctrl.lq_free_count==MEMBLOCK_LQ_SIZE &&
                data.vec_range_owner_by_lq.num()==0,"canceled pending allocation failed resource settlement");
        // 未被覆盖但在公共 freeze 期间采样的记录，恢复解除后才能补发确认/路由。
        data.reset_all_tables(8); ctrl.reset(); tr=install(0);
        rt=data.vec_runtime_table[0]; lk=ctrl.lq_enq_ptr; sk=ctrl.sq_enq_ptr;
        ctrl.commit_vector_launch(0,0,lk,sk);
        data.sample_vector_allocation(0,0,0,201,0);
        require(rt.uop[0].allocation_sampled && !rt.uop[0].range_confirmed,
                "blocked sample published issue eligibility");
        data.sample_vector_allocation(0,0,0,201,1);
        require(data.vector_unordered_issue_q.size()==1 && rt.uop[0].allocation_sample_seq==201,
                "resuming sample publication lost original time or duplicated allocation");
        data.reset_all_tables(8); ctrl.reset();
    endfunction

    // 抽象职责：直接验证正式入队 sequence 的 payload 和 sample 分支，不另写镜像算法。
    function void test_admission_sequence_boundary();
        memblock_lsqenq_dispatch_base_sequence admission;
        lsqenq_agent_agent_xaction pkt;
        main_control_transaction tr;
        lsq_ctrl_model ctrl;
        memblock_op_behavior_t behavior;
        memblock_lq_key_t lk;
        memblock_sq_key_t sk;
        bit progressed;
        memblock_sync_pkg::dispatch_raw_cancel_snapshot_t snapshot;
        memblock_uid_t staged_uids[$];
        memblock_op_behavior_t staged_behaviors[$];
        data.reset_all_tables(8); ctrl=lsq_ctrl_model::get(); ctrl.reset();
        tr=install(0,MEMBLOCK_VEC_FORM_NORMAL,0,1,4);
        admission=memblock_lsqenq_dispatch_base_sequence::type_id::create("vector_admission_probe");
        admission.ensure_helpers();
        pkt=lsqenq_agent_agent_xaction::type_id::create("vector_enq_payload_probe");
        behavior=lsq_ctrl_model::derive_vector_behavior(tr);
        lk=ctrl.lq_enq_ptr; sk=ctrl.sq_enq_ptr;
        admission.clear_lsqenq_xaction(pkt);
        admission.assign_lsqenq_slot(pkt,0,tr,behavior,lk,sk);
        require(pkt.io_ooo_to_mem_enqLsq_req_0_valid &&
                pkt.io_ooo_to_mem_enqLsq_needAlloc_0==1 &&
                pkt.io_ooo_to_mem_enqLsq_req_0_bits_uopIdx==0 &&
                !pkt.io_ooo_to_mem_enqLsq_req_0_bits_lastUop &&
                pkt.io_ooo_to_mem_enqLsq_req_0_bits_numLsElem==4 &&
                !pkt.io_ooo_to_mem_enqLsq_req_1_valid,
                "vector slot0 payload does not represent first static member");
        // 软件专项也按新协议准备D/R/Q、source edge与下一拍DUT采样绑定；不伪造真实端口事件。
        snapshot=memblock_sync_pkg::make_empty_raw_cancel_snapshot();
        snapshot.valid=1; snapshot.complete=1; snapshot.backend_done=1;
        snapshot.control_reset_epoch=memblock_sync_pkg::control_reset_epoch;
        snapshot.sample_seq=1;
        ctrl.advance_rtl_admission_sample(snapshot,0);
        staged_uids.push_back(0); staged_behaviors.push_back(behavior);
        require(ctrl.stage_dispatch_bundle(staged_uids,staged_behaviors),"fixture did not stage vector D");
        repeat(3) begin
            snapshot.sample_seq++;
            ctrl.advance_rtl_admission_sample(snapshot,0);
        end
        require(ctrl.rtl_admission_ready() && !ctrl.shadow_iq_recompute_hold,
                "fixture did not advance vector through D/R/Q");
        ctrl.commit_vector_launch(0,0,lk,sk);
        ctrl.note_source_offer('d1,1,behavior.num_ls_elem,0,snapshot.sample_seq+1);
        snapshot.sample_seq++;
        ctrl.advance_rtl_admission_sample(snapshot,0);
        admission.pending_sample_valid=1; admission.vector_sample_pending=1;
        admission.vector_sample_item='{uid:0,dynamic_epoch:0,vuopIdx:0,kind:MEMBLOCK_VEC_ISSUE_DATA,replay_seq:0};
        admission.pending_sample_flush_epoch=memblock_sync_pkg::dispatch_flush_epoch;
        admission.pending_sample_target_sample_seq=snapshot.sample_seq+1;
        admission.pending_sample_control_reset_epoch=memblock_sync_pkg::control_reset_epoch;
        admission.pending_sample_shadow_generation=ctrl.shadow_baseline_generation;
        snapshot.sample_seq++;
        ctrl.advance_rtl_admission_sample(snapshot,0);
        admission.complete_v2_pending_sample(progressed);
        require(progressed && !admission.pending_sample_valid && !admission.vector_sample_pending &&
                data.vector_unordered_issue_q.size()==1 && data.vec_runtime_table[0].enqueued_count==1 &&
                !data.get_status(0).enq,"sequence sample did not publish exactly one member");
        admission.clear_lsqenq_xaction(pkt);
        admission.assign_lsqenq_slot(pkt,0,tr,behavior,ctrl.lq_enq_ptr,ctrl.sq_enq_ptr);
        require(pkt.io_ooo_to_mem_enqLsq_req_0_bits_uopIdx==1 &&
                pkt.io_ooo_to_mem_enqLsq_req_0_bits_lastUop,
                "vector continuation payload lost member index or lastUop");
        data.reset_all_tables(8); ctrl.reset();
    endfunction

    virtual task body();
        main_control_transaction tr;
        memblock_vector_runtime rt;
        memblock_vec_runtime_event_t ev;
        int unsigned order[$], vectors, replays;
        seq_csr_common::init(); data=common_data_transaction::get();
        catcher=new(); uvm_report_cb::add(null,catcher);
        test_normal(); test_replay_cancel(); test_fof_zero_fault(); test_partial_cancel();
        test_streaming_allocation(0); test_streaming_allocation(1); test_streaming_allocation(1,1);
        test_pending_redirect_and_wrap();
        test_admission_sequence_boundary(); test_vector_wb_semantics();
        // 混合主表上逐 UID 验证，乱序普通写回；无需为测试创建物理 LSQ owner。
        build_random_main_table(128,1);
        init_status_for_main_table(1);
        require(!data.main_table_ready && data.vec_runtime_table.num()==0,
                "status initialization activated runtime or published dispatch ready");
        data.check_main_table_complete();
        foreach (data.main_table_by_uid[uid]) begin
            tr=data.main_table_by_uid[uid];
            if (!is_vector_ls_main_tr(tr)) begin
                // 软件专项只为跨 UID 顺序检查模拟标量入队事实，不执行标量访问。
                data.set_status_field(uid,MEMBLOCK_STATUS_ENQ,1);
                continue;
            end
            require(data.activate_vector_uid(uid),"random macro activation failed");
            rt=data.vec_runtime_table[uid]; vectors++;
            enqueue_and_route(uid);
            order.delete();
            for (int unsigned i=0;i<rt.data_uop_num;i++) order.push_back(i);
            if (!rt.is_fof && !rt.is_ordered) order.shuffle();
            foreach (order[j]) begin
                emit(event_for(MEMBLOCK_VEC_ISSUE,uid,order[j]));
                if (rt.is_store && j%2==0) begin
                    emit(event_for(MEMBLOCK_VEC_STORE_REPLAY,uid,order[j]));
                    emit(event_for(MEMBLOCK_VEC_ISSUE,uid,order[j])); replays++;
                end
                emit(event_for(MEMBLOCK_VEC_WRITEBACK,uid,order[j]));
                // FOF必须在tail前人工结算DATA资源；奇偶差异只用于普通宏提交/释放顺序。
                if (uid%2==0 || rt.is_fof) emit(event_for(MEMBLOCK_VEC_RELEASE,uid,order[j]));
            end
            if (rt.is_fof) begin
                memblock_lq_key_t head;
                // 软件专项人工提供LQ快照，不将普通WB冒充真实deq观测。
                head=lsq_ctrl_model::get().advance_lq_key(rt.uop[rt.data_uop_num-1].lq_start,rt.range_size);
                require(data.refresh_vector_tail_eligibility(uid,head,1,1),"software LQ completion did not arm tail");
                emit(event_for(MEMBLOCK_VEC_TAIL_ISSUE,uid));
                ev=event_for(MEMBLOCK_VEC_TAIL_WRITEBACK,uid); ev.final_vl=tr.vec_table.static_cfg.vl; emit(ev);
            end
            require(data.vector_execution_done(uid),"random macro did not reach execution completion");
            if (uid%2!=0 && !rt.is_fof)
                foreach (order[j]) emit(event_for(MEMBLOCK_VEC_RELEASE,uid,order[j]));
            require(!data.vector_retire_ready(uid),"release without commit allowed retirement");
            data.set_status_field(uid,MEMBLOCK_STATUS_ROB_COMMIT,1);
            require(data.vector_retire_ready(uid),"completed committed random macro failed readiness");
        end
        require(vectors!=0 && replays!=0,"random test did not exercise vectors and store replay; use tc_vector_static cfg");
        data.reset_all_tables(8);
        require(data.vec_runtime_table.num()==0 && data.uid_by_active_rob.num()==0,"reset leaked runtime or owner");
        uvm_report_cb::delete(null,catcher);
        `uvm_info("VEC_RUNTIME_TEST",$sformatf("chapter 4 state checks passed: checks=%0d vectors=%0d replays=%0d expected_protocol_errors=%0d",
                  checks,vectors,replays,catcher.caught_errors),UVM_LOW)
    endtask
endclass
`endif
