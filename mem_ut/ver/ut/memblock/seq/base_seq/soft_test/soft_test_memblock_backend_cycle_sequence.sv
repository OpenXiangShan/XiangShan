`ifndef SOFT_TEST_MEMBLOCK_BACKEND_CYCLE_SEQUENCE__SV
`define SOFT_TEST_MEMBLOCK_BACKEND_CYCLE_SEQUENCE__SV
// 抽象职责：通过生产建帧、最终资格和精确样本消费入口，检查后端发布单元的
// rollback范围、幂等记账、fault身份及地址生命周期；不替代真实DUT时序专项。
// 仅在局部负向自测调用期间捕获精确顺序错误，生产检查继续保留。
class memblock_backend_iq_order_expected_catcher extends uvm_report_catcher;
    int unsigned caught_count;
    virtual function action_e catch();
        if (get_severity() == UVM_FATAL && get_id() == "WB_STATUS_STA_ORDER") begin
            caught_count++;
            return CAUGHT;
        end
        return THROW;
    endfunction
endclass
class soft_test_memblock_backend_cycle_sequence extends soft_test_memblock_dispatch_smoke_sequence;
    `uvm_object_utils(soft_test_memblock_backend_cycle_sequence)
    function new(string name="soft_test_memblock_backend_cycle_sequence");
        super.new(name);
    endfunction
    // 抽象职责：用人工事件验证同批冲刷只保留当前IQ成功事实，
    // 不授予完成资格；覆盖身份拒绝、兼容模式、active过滤及原严格顺序反例。
    task check_covered_iq_fact();
        dispatch_monitor_batch_handler batch;
        writeback_status_handler writer;
        memblock_backend_iq_order_expected_catcher catcher;
        memblock_issue_q_item_t fired[$];
        memblock_wb_event_t events[$];
        memblock_wb_event_t iq, redirect_event, wb;
        status_transaction status;
        bit saved_real_wb;
        int unsigned pending_count;
        batch = new("covered_iq_batch");
        writer = new("covered_iq_writer");
        batch.bind_writeback_handler(writer);
        saved_real_wb = seq_csr_common::sta_real_wb_pass_en;
        for (int scenario=0; scenario<15; scenario++) begin
            seq_csr_common::sta_real_wb_pass_en = scenario != 9;
            data.reset_all_tables(2);
            lsq_ctrl.reset();
            commit_handler.reset_lsqcommit_runtime_state();
            build_directed_main_table();
            admit_lsq_and_route_issue();
            fire_all_issue_items(fired);
            status = data.get_status(1);
            iq = data.make_empty_wb_event();
            iq.valid = 1; iq.has_uid = 1; iq.uid = 1;
            iq.has_rob = 1; iq.rob_key = status.get_rob_key();
            iq.source = MEMBLOCK_WB_EVENT_SOURCE_STA_FEEDBACK;
            iq.target = MEMBLOCK_ISSUE_TARGET_STA;
            iq.has_issue_epoch = 1; iq.issue_epoch = status.sta_issue_epoch;
            iq.has_replay_seq = 1; iq.replay_seq = status.replay_seq;
            iq.iq_feedback_valid = 1; iq.iq_feedback_hit = 1;
            redirect_event = data.make_empty_wb_event();
            redirect_event.valid = 1; redirect_event.has_uid = 1; redirect_event.uid = 0;
            redirect_event.has_rob = 1; redirect_event.rob_key = data.get_status(0).get_rob_key();
            redirect_event.source = MEMBLOCK_WB_EVENT_SOURCE_MEMORY_VIOLATION;
            redirect_event.redirect_valid = 1; redirect_event.redirect.valid = 1;
            redirect_event.redirect.rob_key = redirect_event.rob_key;
            redirect_event.redirect.flush_itself = 1; redirect_event.redirect.level = 1;
            case (scenario)
                1: iq.issue_epoch++;
                2: iq.replay_seq++;
                3: begin iq.iq_feedback_hit=0; iq.iq_feedback_failed=1; end
                4: iq.replay_valid=1;
                5: iq.has_exception=1;
                6: iq.real_wb_valid=1;
                7: iq.source=MEMBLOCK_WB_EVENT_SOURCE_STD_FEEDBACK;
                8: iq.target=MEMBLOCK_ISSUE_TARGET_LOAD;
                10: data.active_redirect=redirect_event.redirect;
                11: status.active=0;
                12: status.issue_killed=1;
                13: status.fault=1;
                14: status.terminal_done=1;
            endcase
            events.delete(); events.push_back(redirect_event); events.push_back(iq);
            batch.process_monitor_event_batch(events);
            if (status.sta_issue_feedback_success != (scenario==0) ||
                status.sta_writeback || status.sta_pass || status.writeback ||
                status.pass || status.rob_commit || status.replay_pending)
                `uvm_fatal("BACKEND_IQ_FACT", $sformatf("covered IQ fact scenario=%0d changed completion or identity",scenario))
            if (scenario==10) begin
                foreach (fired[idx]) if (fired[idx].target==MEMBLOCK_ISSUE_TARGET_STA) wb=make_pass_wb_event(fired[idx]);
                events.delete(); events.push_back(wb);
                batch.process_monitor_event_batch(events);
                if (status.sta_writeback || status.sta_pass)
                    `uvm_fatal("BACKEND_IQ_FACT", "active redirect allowed covered WB")
            end
            if (scenario==0) begin
                // 同一事实重复记录幂等；pending意图尚未active，后批WB仍走原handler。
                pending_count=data.exception_event_q.size();
                events.delete(); events.push_back(iq);
                batch.process_monitor_event_batch(events);
                if (data.exception_event_q.size()!=pending_count)
                    `uvm_fatal("BACKEND_IQ_FACT", "IQ success created recovery work")
                foreach (fired[idx]) if (fired[idx].target==MEMBLOCK_ISSUE_TARGET_STA) wb=make_pass_wb_event(fired[idx]);
                events.delete(); events.push_back(wb);
                batch.process_monitor_event_batch(events);
                if (!status.sta_writeback || !status.sta_pass || status.rob_commit)
                    `uvm_fatal("BACKEND_IQ_FACT", "current WB did not use original completion path")
                void'(data.clear_uid_dispatch_result(1));
                if (status.sta_issue_feedback_success)
                    `uvm_fatal("BACKEND_IQ_FACT", "flush result cleanup retained IQ fact")
            end
        end
        // 无IQ的正常WB必须仍命中原fatal；捕获范围只包围这一次人工调用。
        data.reset_all_tables(2); lsq_ctrl.reset(); commit_handler.reset_lsqcommit_runtime_state();
        build_directed_main_table(); admit_lsq_and_route_issue(); fire_all_issue_items(fired);
        seq_csr_common::sta_real_wb_pass_en=1;
        foreach (fired[idx]) if (fired[idx].target==MEMBLOCK_ISSUE_TARGET_STA) wb=make_pass_wb_event(fired[idx]);
        catcher=new();
        uvm_report_cb::add(null,catcher);
        void'(writer.handle_real_writeback_event(wb));
        uvm_report_cb::delete(null,catcher);
        if (catcher.caught_count!=1)
            `uvm_fatal("BACKEND_IQ_FACT", "missing IQ no longer triggers strict STA_ORDER")
        // 原replay清理必须撤销成功事实，防止下次发射沿用旧IQ。
        status=data.get_status(1);
        void'(data.mark_issue_feedback_success(1,MEMBLOCK_ISSUE_TARGET_STA,
            status.sta_issue_epoch,status.replay_seq,$time));
        void'(data.mark_replay_pending(1,MEMBLOCK_ISSUE_TARGET_STA,
            status.sta_issue_epoch,status.replay_seq,$time));
        if (status.sta_issue_feedback_success || !status.replay_pending)
            `uvm_fatal("BACKEND_IQ_FACT", "replay cleanup retained IQ fact")
        data.reset_all_tables(2); lsq_ctrl.reset(); commit_handler.reset_lsqcommit_runtime_state();
        seq_csr_common::sta_real_wb_pass_en=saved_real_wb;
        `uvm_info("BACKEND_IQ_FACT", "covered IQ fact 15 boundaries and strict missing-IQ negative PASS", UVM_LOW)
    endtask
    // 抽象职责：以人工软件运输fixture验证真实最终publish入口的提权时机与一次性；
    // 不启动agent worker，不驱动DUT，也不直接调用提权helper代替生产发布链。
    task check_uncache_retry_publish();
        memblock_backend_cycle_scheduler scheduler;
        exception_redirect_replay_handler recovery;
        memblock_backend_cycle_frame_t frame;
        memblock_sync_pkg::backend_cycle_release_t release_state;
        memblock_wb_event_t nack;
        status_transaction status;
        longint unsigned sample_seq;
        bit saved_backend_mode;

        scheduler = memblock_backend_cycle_scheduler::get();
        recovery = new("uncache_retry_publish_recovery");
        saved_backend_mode = memblock_sync_pkg::backend_cycle_mode;
        // scenario0取消、scenario1真实NACK发布、scenario2普通VP发布。
        for (int scenario = 0; scenario < 3; scenario++) begin
            scheduler.reset_runtime();
            lsq_ctrl.reset();
            commit_handler.reset_lsqcommit_runtime_state();
            build_directed_main_table();
            admit_lsq_and_route_issue();
            memblock_sync_pkg::backend_cycle_mode = 1'b1;
            status = data.get_status(0);
            nack = data.make_empty_wb_event();
            nack.valid = 1'b1;
            nack.has_uid = 1'b1;
            nack.uid = 0;
            nack.has_rob = 1'b1;
            nack.rob_key = status.get_rob_key();
            nack.has_dynamic_epoch = 1'b1;
            nack.dynamic_epoch = status.dynamic_epoch;
            nack.source = MEMBLOCK_WB_EVENT_SOURCE_MEMORY_VIOLATION;
            nack.rollback_subtype = scenario == 2 ?
                MEMBLOCK_ROLLBACK_SUBTYPE_LOAD_VP_MATCH : MEMBLOCK_ROLLBACK_SUBTYPE_UNCACHE_NACK;
            nack.redirect_valid = 1'b1;
            nack.redirect.valid = 1'b1;
            nack.redirect.flush_itself = 1'b1;
            nack.redirect.level = 1'b1;
            nack.redirect.rob_key = nack.rob_key;
            data.push_feedback_event(nack);
            memblock_sync_pkg::tick_dispatch_service_cycle();
            recovery.process_pending_events();
            if (!data.backend_redirect_reserved || data.active_redirect.valid ||
                status.uncache_retry_boost || status.uncache_retry_count != 0)
                `uvm_fatal("BACKEND_RETRY_ACCEPT", "reservation armed retry boost before final publish")
            // 正式建帧与prepare；两路ready由该soft fixture通过公开ack接口模拟。
            scheduler.service_frame_publish();
            frame = data.backend_frame;
            if (frame == null || !frame.has_redirect || status.uncache_retry_boost)
                `uvm_fatal("BACKEND_RETRY_ACCEPT", "prepared redirect frame changed retry state")
            scheduler.service_frame_publish();
            if (status.uncache_retry_boost || status.uncache_retry_count != 0 || data.active_redirect.valid)
                `uvm_fatal("BACKEND_RETRY_ACCEPT", "zero-ready frame armed retry boost")
            memblock_sync_pkg::acknowledge_backend_ready(frame.transport.frame_id, 0);
            scheduler.service_frame_publish();
            if (status.uncache_retry_boost || status.uncache_retry_count != 0 || data.active_redirect.valid)
                `uvm_fatal("BACKEND_RETRY_ACCEPT", "one-ready frame armed retry boost")
            if (scenario == 0) begin
                // 中文注释：只构造取消运输状态，模拟候选被更老事件替换；
                // 取消和finished清理都必须没有任何发射优先级副作用。
                memblock_sync_pkg::backend_release_by_id[frame.transport.frame_id].canceled = 1'b1;
                memblock_sync_pkg::acknowledge_backend_ready(frame.transport.frame_id, 1);
                scheduler.service_frame_publish();
                if (status.uncache_retry_boost || status.uncache_retry_count != 0 || data.active_redirect.valid)
                    `uvm_fatal("BACKEND_RETRY_ACCEPT", "canceled ready frame armed retry boost")
                memblock_sync_pkg::backend_release_by_id[frame.transport.frame_id].finished = 2'b11;
                scheduler.service_frame_publish();
                if (data.backend_frame != null || status.uncache_retry_boost || status.uncache_retry_count != 0)
                    `uvm_fatal("BACKEND_RETRY_ACCEPT", "canceled transport cleanup armed retry boost")
            end else begin
                memblock_sync_pkg::acknowledge_backend_ready(frame.transport.frame_id, 1);
                // 中文注释：两worker/monitor的当前共同采样仅是软件fixture，
                // 使用真实global sample值，不伪造过去的物理驱动或DUT完成事实。
                sample_seq = memblock_sync_pkg::peek_current_dut_global_sample();
                memblock_sync_pkg::backend_lsq_worker_online = 1'b1;
                memblock_sync_pkg::backend_redirect_worker_online = 1'b1;
                memblock_sync_pkg::backend_lsq_watermark = sample_seq;
                memblock_sync_pkg::backend_redirect_watermark = sample_seq;
                memblock_sync_pkg::backend_lsq_sample_time = $time;
                memblock_sync_pkg::backend_redirect_sample_time = $time;
                scheduler.service_frame_publish();
                release_state = memblock_sync_pkg::get_backend_release(frame.transport.frame_id);
                if (!release_state.committed || !frame.approved || !data.active_redirect.valid ||
                    data.active_redirect.rob_key != status.get_rob_key() ||
                    status.uncache_retry_boost != (scenario == 1) ||
                    status.uncache_retry_count != (scenario == 1 ? 1 : 0))
                    `uvm_fatal("BACKEND_RETRY_ACCEPT", "final publish missed NACK boost or armed ordinary VP")
                if (scenario == 1 && (!status.uncache_retry_identity_valid ||
                    status.uncache_retry_rob_key != status.get_rob_key() ||
                    status.uncache_retry_dynamic_epoch != status.dynamic_epoch))
                    `uvm_fatal("BACKEND_RETRY_ACCEPT", "published retry boost lost full owner identity")
                repeat (3) scheduler.service_frame_publish();
                if (status.uncache_retry_count != (scenario == 1 ? 1 : 0))
                    `uvm_fatal("BACKEND_RETRY_ACCEPT", "committed frame re-armed retry boost")
            end
        end
        scheduler.reset_runtime();
        lsq_ctrl.reset();
        commit_handler.reset_lsqcommit_runtime_state();
        data.reset_all_tables(1);
        if (data.active_redirect.valid || data.flush_in_progress || data.issue_freeze_ack ||
            data.active_cancel_record_id_valid || data.cancel_record_q.size() != 0 ||
            data.backend_frame != null || data.backend_redirect_reserved ||
            data.backend_lsq_transport_q.size() != 0 || data.backend_redirect_transport_q.size() != 0 ||
            memblock_sync_pkg::backend_release_by_id.num() != 0 ||
            memblock_sync_pkg::backend_lsq_worker_online || memblock_sync_pkg::backend_redirect_worker_online ||
            memblock_sync_pkg::backend_lsq_watermark != 0 || memblock_sync_pkg::backend_redirect_watermark != 0 ||
            memblock_sync_pkg::backend_lsq_sample_time != 0 || memblock_sync_pkg::backend_redirect_sample_time != 0)
            `uvm_fatal("BACKEND_RETRY_ACCEPT", "publish fixture reset left owner or worker state active")
        memblock_sync_pkg::backend_cycle_mode = saved_backend_mode;
        `uvm_info("BACKEND_RETRY_ACCEPT", "prepared/ready/cancel/final/committed/VP retry checks PASS", UVM_LOW)
    endtask
    // 抽象职责：仅为本 software fixture 构造带冻结动态身份的恢复事件，
    // 真实 DUT 仍由 monitor adapter 采集；不向公共框架增加测试专用 API。
    function memblock_wb_event_t make_scope_event(
        input memblock_uid_t uid,
        input bit flush_self,
        input memblock_rollback_subtype_e subtype);
        memblock_wb_event_t event_item;
        status_transaction status;
        status = data.get_status(uid);
        event_item = data.make_empty_wb_event();
        event_item.valid = 1;
        event_item.source = MEMBLOCK_WB_EVENT_SOURCE_MEMORY_VIOLATION;
        event_item.has_uid = 1; event_item.uid = uid;
        event_item.has_rob = 1; event_item.rob_key = status.get_rob_key();
        event_item.has_dynamic_epoch = 1; event_item.dynamic_epoch = status.dynamic_epoch;
        event_item.redirect_valid = 1; event_item.redirect.valid = 1;
        event_item.redirect.rob_key = event_item.rob_key;
        event_item.redirect.flush_itself = flush_self;
        event_item.redirect.level = flush_self;
        event_item.rollback_subtype = subtype;
        return event_item;
    endfunction

    // 抽象职责：用当前小型活动表和生产 batch/recovery/运输入口，检查恢复范围、
    // NACK 来源、旧身份拒绝及帧取消边界；人工运输 ack 仅供 soft 自测，不冒充 DUT 驱动。
    task check_redirect_scope();
        dispatch_monitor_batch_handler batch;
        exception_redirect_replay_handler recovery;
        memblock_backend_cycle_scheduler scheduler;
        memblock_wb_event_t rar, nack, vp, selected, normalized, events[$];
        memblock_backend_cycle_frame_t frame;
        memblock_sync_pkg::backend_cycle_projection_t published_head;
        memblock_sync_pkg::backend_cycle_release_t release_state;
        status_transaction status;
        bit saved_backend_mode;
        int unsigned old_intent;
        longint unsigned sample_seq;

        batch = new("scope_batch");
        recovery = new("scope_recovery");
        scheduler = memblock_backend_cycle_scheduler::get();
        saved_backend_mode = memblock_sync_pkg::backend_cycle_mode;
        for (int scenario = 0; scenario < 18; scenario++) begin
            scheduler.reset_runtime();
            lsq_ctrl.reset();
            commit_handler.reset_lsqcommit_runtime_state();
            build_directed_main_table();
            admit_lsq_and_route_issue();
            memblock_sync_pkg::backend_cycle_mode = 1;
            status = data.get_status(0);
            rar = make_scope_event(0, 0, MEMBLOCK_ROLLBACK_SUBTYPE_LOAD_LDLD_FETCH);
            nack = make_scope_event(0, 1, MEMBLOCK_ROLLBACK_SUBTYPE_UNCACHE_NACK);
            vp = make_scope_event(0, 1, MEMBLOCK_ROLLBACK_SUBTYPE_LOAD_VP_MATCH);
            events.delete();
            case (scenario)
                0, 1, 4, 5, 7, 13, 14, 15: begin
                    // 同 batch 两顺序、同强范围来源、不同 ROB oldest、VLS 与重复。
                    if (scenario == 4 || scenario == 5) rar = vp;
                    if (scenario == 7) nack = make_scope_event(1, 1, MEMBLOCK_ROLLBACK_SUBTYPE_UNCACHE_NACK);
                    if (scenario == 13) begin
                        rar.redirect.flush_itself = 1;
                        rar.redirect.level = 1;
                        rar.redirect.is_vls_exception = 1;
                    end
                    if (scenario == 14) nack = rar;
                    if (scenario == 15) rar = nack;
                    if (scenario == 1 || scenario == 5) begin
                        events.push_back(nack); events.push_back(rar);
                    end else begin
                        events.push_back(rar); events.push_back(nack);
                    end
                    batch.process_monitor_event_batch(events);
                    if (data.exception_event_q.size() != 1)
                        `uvm_fatal("REDIRECT_SCOPE", $sformatf("same-batch scope count scenario=%0d", scenario))
                    memblock_sync_pkg::tick_dispatch_service_cycle();
                    recovery.process_pending_events();
                    selected = data.backend_reserved_redirect;
                    if (!data.backend_redirect_reserved || selected.uid != 0 ||
                        (scenario != 7 && scenario != 14 &&
                         selected.rollback_subtype != MEMBLOCK_ROLLBACK_SUBTYPE_UNCACHE_NACK) ||
                        ((scenario == 7 || scenario == 14) &&
                         selected.rollback_subtype != MEMBLOCK_ROLLBACK_SUBTYPE_LOAD_LDLD_FETCH))
                        `uvm_fatal("REDIRECT_SCOPE", $sformatf("same-batch winner scenario=%0d", scenario))
                end
                2, 3: begin
                    // 未发布 reservation 可重选，必须依新 intent_id 取消旧运输单元。
                    data.push_feedback_event(scenario == 2 ? rar : nack);
                    memblock_sync_pkg::tick_dispatch_service_cycle();
                    recovery.process_pending_events();
                    old_intent = data.backend_reserved_redirect.redirect_intent_id;
                    scheduler.service_frame_publish();
                    frame = data.backend_frame;
                    if (frame == null || frame.approved)
                        `uvm_fatal("REDIRECT_SCOPE", "scope fixture did not prepare an uncommitted frame")
                    data.push_feedback_event(scenario == 2 ? nack : rar);
                    memblock_sync_pkg::tick_dispatch_service_cycle();
                    recovery.process_pending_events();
                    if (data.backend_reserved_redirect.rollback_subtype != MEMBLOCK_ROLLBACK_SUBTYPE_UNCACHE_NACK)
                        `uvm_fatal("REDIRECT_SCOPE", "reservation lost NACK provenance")
                    scheduler.service_frame_publish();
                    release_state = memblock_sync_pkg::get_backend_release(frame.transport.frame_id);
                    if (scenario == 2) begin
                        if (data.backend_reserved_redirect.redirect_intent_id == old_intent ||
                            !release_state.canceled || frame.approved || status.uncache_retry_boost)
                            `uvm_fatal("REDIRECT_SCOPE", "stronger reservation failed to cancel old frame")
                        memblock_sync_pkg::backend_release_by_id[frame.transport.frame_id].finished = 2'b11;
                        scheduler.service_frame_publish();
                        if (data.backend_frame != null)
                            `uvm_fatal("REDIRECT_SCOPE", "canceled frame was not drained before rebuild")
                        scheduler.service_frame_publish();
                        if (data.backend_frame == null ||
                            data.backend_frame.redirect_event.rollback_subtype != MEMBLOCK_ROLLBACK_SUBTYPE_UNCACHE_NACK)
                            `uvm_fatal("REDIRECT_SCOPE", "rebuilt frame lost selected NACK")
                    end else if (release_state.canceled ||
                                 data.backend_reserved_redirect.redirect_intent_id != old_intent) begin
                        `uvm_fatal("REDIRECT_SCOPE", "weaker request changed reserved strong frame")
                    end
                end
                6: begin
                    // 先沿生产 publish 批准 RAR；迟到 NACK 只能留队，不能修改已批准帧。
                    data.push_feedback_event(rar);
                    memblock_sync_pkg::tick_dispatch_service_cycle();
                    recovery.process_pending_events();
                    scheduler.service_frame_publish();
                    frame = data.backend_frame;
                    memblock_sync_pkg::acknowledge_backend_ready(frame.transport.frame_id, 0);
                    memblock_sync_pkg::acknowledge_backend_ready(frame.transport.frame_id, 1);
                    sample_seq = memblock_sync_pkg::peek_current_dut_global_sample();
                    memblock_sync_pkg::backend_lsq_worker_online = 1;
                    memblock_sync_pkg::backend_redirect_worker_online = 1;
                    memblock_sync_pkg::backend_lsq_watermark = sample_seq;
                    memblock_sync_pkg::backend_redirect_watermark = sample_seq;
                    memblock_sync_pkg::backend_lsq_sample_time = $time;
                    memblock_sync_pkg::backend_redirect_sample_time = $time;
                    scheduler.service_frame_publish();
                    if (!frame.approved || !data.active_redirect.valid)
                        `uvm_fatal("REDIRECT_SCOPE", "RAR fixture failed final publication")
                    published_head = frame.transport.head;
                    events.push_back(nack);
                    batch.process_monitor_event_batch(events);
                    memblock_sync_pkg::tick_dispatch_service_cycle();
                    recovery.process_pending_events();
                    scheduler.service_frame_publish();
                    if (data.exception_event_q.size() != 1 ||
                        data.exception_event_q[0].rollback_subtype != MEMBLOCK_ROLLBACK_SUBTYPE_UNCACHE_NACK ||
                        data.backend_redirect_reserved || frame.transport.head !== published_head ||
                        frame.redirect_event.redirect.flush_itself || status.uncache_retry_boost)
                        `uvm_fatal("REDIRECT_SCOPE", "late NACK changed committed RAR or was lost")
                    // 此处只验证 active 单飞的保存边界；真实驱动/扫描/deleted-owner收口由原seed专项验证。
                end
                8, 9, 10, 11: begin
                    // 旧 queue/reservation 的动态代次与 reset 域都必须拒绝，旧frame沿原协议取消。
                    data.push_feedback_event(nack);
                    memblock_sync_pkg::tick_dispatch_service_cycle();
                    if (scenario == 10 || scenario == 11) begin
                        recovery.process_pending_events();
                        old_intent = data.backend_reserved_redirect.redirect_intent_id;
                        scheduler.service_frame_publish();
                        frame = data.backend_frame;
                    end else old_intent = data.exception_event_q[0].redirect_intent_id;
                    if (scenario == 8 || scenario == 10) status.dynamic_epoch++;
                    else if (scenario == 9) data.exception_event_q[0].control_reset_epoch++;
                    else data.backend_reserved_redirect.control_reset_epoch++;
                    recovery.process_pending_events();
                    if (data.backend_redirect_reserved || data.exception_event_q.size() != 0 ||
                        data.canceled_redirect_intent_by_id.exists(old_intent) ||
                        data.accepted_redirect_intent_by_id.exists(old_intent) ||
                        data.active_redirect.valid || status.uncache_retry_boost)
                        `uvm_fatal("REDIRECT_SCOPE", $sformatf("stale candidate survived scenario=%0d", scenario))
                    if (scenario == 10 || scenario == 11) begin
                        if (commit_handler.check_backend_cycle_commit_eligibility(frame))
                            `uvm_fatal("REDIRECT_SCOPE", "stale frame passed final eligibility")
                        scheduler.service_frame_publish();
                        release_state = memblock_sync_pkg::get_backend_release(frame.transport.frame_id);
                        if (!release_state.canceled || frame.approved || status.uncache_retry_boost)
                            `uvm_fatal("REDIRECT_SCOPE", "stale frame was published instead of canceled")
                    end
                end
                12: begin
                    status.dynamic_epoch++;
                    if (data.normalize_feedback_event(nack, normalized))
                        `uvm_fatal("REDIRECT_SCOPE", "normalize admitted stale frozen memory violation")
                    // 非 memory violation、缺 dynamic 的旧 soft 路径必须仍沿原合同。
                    nack.has_dynamic_epoch = 0;
                    if (!data.memory_violation_event_is_current(nack))
                        `uvm_fatal("REDIRECT_SCOPE", "legacy soft identity contract changed")
                    nack.has_dynamic_epoch = 1;
                    nack.source = MEMBLOCK_WB_EVENT_SOURCE_REDIRECT;
                    if (!data.memory_violation_event_is_current(nack))
                        `uvm_fatal("REDIRECT_SCOPE", "control/fault source was filtered by memory-only guard")
                end
                16: begin
                    // 同value不同flag不是同ROB；直接调用两处生产比较器检验原环形oldest。
                    vp.rob_key.flag = ~rar.rob_key.flag;
                    vp.redirect.rob_key = vp.rob_key;
                    if (batch.redirect_event_is_older(vp, rar) !=
                            rob_order_util::rob_is_after(rar.rob_key, vp.rob_key) ||
                        recovery.redirect_event_is_older(vp, rar) !=
                            rob_order_util::rob_is_after(rar.rob_key, vp.rob_key))
                        `uvm_fatal("REDIRECT_SCOPE", "full ROB flag was ignored by scope comparison")
                end
                17: begin
                    // 直接回填验证范围关系，不能仅依更强winner碰巧避免旧去重分支。
                    events.push_back(nack);
                    recovery.requeue_events_not_flushed_by_redirect(events, rar.redirect);
                    if (data.exception_event_q.size() != 1 ||
                        data.exception_event_q[0].rollback_subtype != MEMBLOCK_ROLLBACK_SUBTYPE_UNCACHE_NACK)
                        `uvm_fatal("REDIRECT_SCOPE", "After requeue swallowed same-ROB Self")
                    data.exception_event_q.delete();
                    events.delete(); events.push_back(rar);
                    recovery.requeue_events_not_flushed_by_redirect(events, nack.redirect);
                    if (data.exception_event_q.size() != 0)
                        `uvm_fatal("REDIRECT_SCOPE", "Self did not cover same-ROB After")
                end
            endcase
            `uvm_info("REDIRECT_SCOPE", $sformatf("redirect scope boundary scenario=%0d PASS", scenario), UVM_LOW)
        end
        scheduler.reset_runtime();
        lsq_ctrl.reset();
        commit_handler.reset_lsqcommit_runtime_state();
        data.reset_all_tables(1);
        memblock_sync_pkg::backend_cycle_mode = saved_backend_mode;
        `uvm_info("REDIRECT_SCOPE", "redirect scope 18 boundaries PASS", UVM_LOW)
    endtask

    virtual task body();
        memblock_backend_cycle_scheduler scheduler;
        memblock_backend_cycle_frame_t normal_frame, rollback_frame, fault_frame;
        memblock_issue_q_item_t fired_items[$];
        memblock_sync_pkg::backend_fault_address_raw_t raw;
        status_transaction status;
        int unsigned saved_replay;
        longint unsigned sample_seq;
        ensure_dispatch_runtime_helpers();
        bind_soft_commit_observer();
        scheduler = memblock_backend_cycle_scheduler::get();
        commit_handler = lsq_commit_handler::get();
        commit_handler.bind_lsq_ctrl(lsq_ctrl);
        commit_handler.reset_lsqcommit_runtime_state();
        lsq_ctrl.reset();
        check_covered_iq_fact();
        check_uncache_retry_publish();
        check_redirect_scope();
        build_directed_main_table();
        admit_lsq_and_route_issue();
        fire_all_issue_items(fired_items);
        // synthetic setup: STA IQ-hit precedes the real-WB helper, matching its public contract.
        data.get_status(1).sta_issue_feedback_success = 1;
        inject_writeback_events(fired_items);
        normal_frame = scheduler.build_cycle_frame();
        if (normal_frame == null || normal_frame.commit_uids.size() != 2)
            `uvm_fatal("BACKEND_SELFTEST", "normal frozen batch must contain Load and Store")
        data.get_status(0).replay_seq++;
        if (commit_handler.check_backend_cycle_commit_eligibility(normal_frame))
            `uvm_fatal("BACKEND_SELFTEST", "stale normal replay identity was accepted")
        data.get_status(0).replay_seq--;
        scheduler.reserved_older_decision = normal_frame;
        data.backend_redirect_reserved = 1;
        data.backend_reserved_redirect = '{default:'0};
        data.backend_reserved_redirect.uid = 1;
        data.backend_reserved_redirect.source = MEMBLOCK_WB_EVENT_SOURCE_MEMORY_VIOLATION;
        data.backend_reserved_redirect.redirect.valid = 1;
        data.backend_reserved_redirect.redirect.rob_key = data.get_status(1).get_rob_key();
        data.backend_reserved_redirect.redirect.level = 1;
        data.backend_reserved_redirect.redirect.flush_itself = 1;
        rollback_frame = scheduler.build_cycle_frame();
        if (rollback_frame == null || !rollback_frame.rollback || rollback_frame.has_fault ||
            !rollback_frame.transport.has_tail || rollback_frame.commit_uids.size() != 1 ||
            rollback_frame.commit_uids[0] != 0 || rollback_frame.transport.head.scommit != 0 ||
            rollback_frame.transport.tail.pending_st || rollback_frame.transport.tail.pending_mmio ||
            rollback_frame.transport.tail.scommit != 0 || rollback_frame.transport.tail.redirect_valid)
            `uvm_fatal("BACKEND_SELFTEST", "rollback must preserve only older prefix and preload blocking tail")
        if (!commit_handler.check_backend_cycle_commit_eligibility(rollback_frame))
            `uvm_fatal("BACKEND_SELFTEST", "legal older prefix failed final preflight")
        rollback_frame.approved = 1;
        commit_handler.apply_sampled_backend_cycle(rollback_frame);
        commit_handler.apply_sampled_backend_cycle(rollback_frame);
        if (!data.get_status(0).rob_commit || data.get_status(1).rob_commit ||
            commit_handler.commit_cursor_uid != 1 || commit_handler.fault_head_waiting)
            `uvm_fatal("BACKEND_SELFTEST", "rollback application must commit older UID once without fault token")
        `uvm_info("BACKEND_SELFTEST", "rollback older prefix / tail / idempotent apply PASS", UVM_LOW)

        // 重建单独fault实例，使用生产最终资格函数拒绝同dynamic内已变化的replay。
        data.backend_redirect_reserved = 0;
        commit_handler.reset_lsqcommit_runtime_state();
        lsq_ctrl.reset();
        build_directed_main_table();
        admit_lsq_and_route_issue();
        fire_all_issue_items(fired_items);
        // synthetic setup: STA IQ-hit precedes the real-WB helper, matching its public contract.
        data.get_status(1).sta_issue_feedback_success = 1;
        inject_writeback_events(fired_items);
        status = data.get_status(0);
        status.fault = 1; status.exception_pending = 1;
        status.load_fault = 1; status.load_pass = 0; status.pass = 0;
        status.exception_vec = 24'h2000;
        fault_frame = new();
        fault_frame.has_fault = 1; fault_frame.uid = 0;
        fault_frame.rob_key = status.get_rob_key();
        fault_frame.dynamic_epoch = status.dynamic_epoch;
        fault_frame.issue_epoch = status.load_issue_epoch;
        fault_frame.replay_seq = status.replay_seq;
        fault_frame.exception_vec = status.exception_vec;
        fault_frame.transport.reset_epoch = memblock_sync_pkg::get_l2tlb_current_reset_epoch();
        if (!commit_handler.check_backend_cycle_commit_eligibility(fault_frame))
            `uvm_fatal("BACKEND_SELFTEST", "current fault instance failed preflight")
        saved_replay = status.replay_seq;
        status.replay_seq++;
        if (commit_handler.check_backend_cycle_commit_eligibility(fault_frame))
            `uvm_fatal("BACKEND_SELFTEST", "stale fault replay identity was accepted")
        status.replay_seq = saved_replay;
        status.load_issue_epoch++;
        if (commit_handler.check_backend_cycle_commit_eligibility(fault_frame))
            `uvm_fatal("BACKEND_SELFTEST", "stale fault issue identity was accepted")
        status.load_issue_epoch--;
        `uvm_info("BACKEND_SELFTEST", "fault issue/replay final identity PASS", UVM_LOW)

        // 在不等待真实时钟的同一次调用内构造邻拍毒值；生产消费者只能取target。
        sample_seq = memblock_sync_pkg::peek_current_dut_global_sample()+10;
        fault_frame.input_sample = sample_seq;
        fault_frame.target_sample = sample_seq+2;
        fault_frame.address_required = 1;
        fault_frame.address_source = memblock_backend_cycle_frame_t::ADDRESS_LSQ;
        fault_frame.address_status = memblock_backend_cycle_frame_t::WAITING;
        data.backend_fault_address_by_uid[0] = fault_frame;
        data.backend_address_wait_q.push_back(0);
        raw = '{default:'0};
        raw.reset_epoch = fault_frame.transport.reset_epoch;
        raw.sample_seq = sample_seq+1;
        raw.vaddr = 64'hbad; raw.gpaddr = 64'hbad;
        memblock_sync_pkg::publish_backend_fault_address(raw);
        data.service_backend_fault_address_samples();
        if (fault_frame.address_captured)
            `uvm_fatal("BACKEND_SELFTEST", "fault address consumed before exact target sample")
        raw.sample_seq = sample_seq+2;
        raw.vaddr = 0; raw.gpaddr = 64'h81234000; raw.is_for_vs_non_leaf = 1;
        memblock_sync_pkg::publish_backend_fault_address(raw);
        raw.sample_seq = sample_seq+3; raw.vaddr = 64'hbad; raw.gpaddr = 64'hbad;
        memblock_sync_pkg::publish_backend_fault_address(raw);
        data.service_backend_fault_address_samples();
        if (!fault_frame.address_captured || fault_frame.address.vaddr !== 64'd0 ||
            fault_frame.address.gpaddr !== 64'h81234000 || !fault_frame.address.is_for_vs_non_leaf ||
            data.backend_address_wait_q.size() != 0)
            `uvm_fatal("BACKEND_SELFTEST", "exact S+2 address association failed")
        `uvm_info("BACKEND_SELFTEST", "exact S+2 / zero VA / non-leaf attribution PASS", UVM_LOW)
        fault_frame.address_captured = 0;
        fault_frame.address_status = memblock_backend_cycle_frame_t::WAITING;
        data.backend_address_wait_q.push_back(0);
        scheduler.reset_runtime();
        if (fault_frame.address_status != memblock_backend_cycle_frame_t::CANCELLED_RESET ||
            data.backend_address_wait_q.size() != 0 || data.backend_frame != null ||
            memblock_sync_pkg::backend_release_by_id.num() != 0)
            `uvm_fatal("BACKEND_SELFTEST", "reset did not cancel old address/transport lifecycle")
        data.reset_all_tables(1);
        memblock_sync_pkg::dispatch_monitor_capture_en = 0;
        `uvm_info("BACKEND_SELFTEST", "backend cycle production helper selftest PASS", UVM_LOW)
    endtask
endclass
`endif
