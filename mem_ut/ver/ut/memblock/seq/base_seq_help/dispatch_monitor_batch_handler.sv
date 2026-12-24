//=========================================================
//File name    : dispatch_monitor_batch_handler.sv
//Author       : OpenAI_Codex
//Module name  : dispatch_monitor_batch_handler
//Discribution : monitor semantic event batch redirect-first arbiter
//Date         : 2026-06-10
//=========================================================
`ifndef DISPATCH_MONITOR_BATCH_HANDLER__SV
`define DISPATCH_MONITOR_BATCH_HANDLER__SV

class dispatch_monitor_batch_handler extends uvm_object;

    common_data_transaction data;
    writeback_status_handler writeback_handler;
    memblock_vector_writeback_handler vector_writeback_handler;

    `uvm_object_utils(dispatch_monitor_batch_handler)

    function new(string name = "dispatch_monitor_batch_handler");
        super.new(name);
        data = common_data_transaction::get();
        writeback_handler = null;
        vector_writeback_handler=memblock_vector_writeback_handler::type_id::create("vector_writeback_handler");
    endfunction:new

    function void bind_writeback_handler(input writeback_status_handler handler);
        writeback_handler = handler;
    endfunction:bind_writeback_handler

    function void ensure_handles();
        if (data == null) begin
            data = common_data_transaction::get();
        end
        if (writeback_handler == null) begin
            writeback_handler = writeback_status_handler::type_id::create("batch_writeback_handler");
        end
    endfunction:ensure_handles

    function bit event_is_redirect(input memblock_wb_event_t wb_event);
        if (wb_event.redirect_valid !== wb_event.redirect.valid) begin
            `uvm_fatal("DISP_MON_BATCH",
                       $sformatf("redirect valid mismatch: redirect_valid=%0b redirect.valid=%0b source=%0d",
                                 wb_event.redirect_valid,
                                 wb_event.redirect.valid,
                                 wb_event.source))
        end
        return (wb_event.redirect.valid === 1'b1);
    endfunction:event_is_redirect

    function bit event_is_replay(input memblock_wb_event_t wb_event);
        return wb_event.replay_valid;
    endfunction:event_is_replay

    function bit event_has_fault(input memblock_wb_event_t wb_event);
        return wb_event.has_exception || wb_event.exception_vec != '0;
    endfunction:event_has_fault

    function bit store_fault_redirect_must_wait(input memblock_wb_event_t wb_event);
        status_transaction status;

        // 中文注释：普通 scalar store 的 sideband redirect 必须等待 ROB commit
        // 和 terminal。只有已标记 completion-before-redirect 的 non-zero CBO
        // flushAfter 可先固化 STA0 completion；其合法性由 owner completion 检查。
        if (!event_is_redirect(wb_event) ||
            !data.is_valid_uid(wb_event.uid) ||
            !data.is_scalar_store_uid(wb_event.uid)) begin
            return 1'b0;
        end
        if (wb_event.completion_before_redirect) begin
            return 1'b0;
        end
        status = data.get_status(wb_event.uid);
        return status.active && !status.rob_commit && !status.terminal_done;
    endfunction:store_fault_redirect_must_wait

    function bit batch_has_fault_for_uid(input memblock_wb_event_t events[$],
                                         input memblock_uid_t uid);
        foreach (events[idx]) begin
            if (events[idx].uid == uid && event_has_fault(events[idx])) begin
                return 1'b1;
            end
        end
        return 1'b0;
    endfunction:batch_has_fault_for_uid

    function memblock_redirect_payload_t redirect_from_event(input memblock_wb_event_t wb_event);
        if (!event_is_redirect(wb_event)) begin
            `uvm_fatal("DISP_MON_BATCH", "redirect_from_event requires redirect event")
        end
        return wb_event.redirect;
    endfunction:redirect_from_event

    function bit redirect_event_is_older(input memblock_wb_event_t candidate,
                                         input memblock_wb_event_t best);
        memblock_redirect_payload_t cand_redirect;
        memblock_redirect_payload_t best_redirect;

        if (!event_is_redirect(candidate) || !event_is_redirect(best)) begin
            return 1'b0;
        end
        cand_redirect = redirect_from_event(candidate);
        best_redirect = redirect_from_event(best);
        if (cand_redirect.rob_key.flag == best_redirect.rob_key.flag &&
            cand_redirect.rob_key.value == best_redirect.rob_key.value) begin
            bit cand_self, best_self;
            bit cand_nack, best_nack;
            // 中文注释：同 ROB 的 After/Self 不是重复恢复，先完成更大的冲刷范围。
            cand_self = rob_order_util::rob_need_flush(cand_redirect.rob_key, cand_redirect);
            best_self = rob_order_util::rob_need_flush(best_redirect.rob_key, best_redirect);
            if (cand_self != best_self) return cand_self;
            // 同强范围保留真实 NACK 来源，最终 accept 才能复用已有一次性提权。
            if (cand_self &&
                candidate.source == MEMBLOCK_WB_EVENT_SOURCE_MEMORY_VIOLATION &&
                best.source == MEMBLOCK_WB_EVENT_SOURCE_MEMORY_VIOLATION &&
                candidate.has_uid && best.has_uid && candidate.uid == best.uid &&
                candidate.has_dynamic_epoch && best.has_dynamic_epoch &&
                candidate.dynamic_epoch == best.dynamic_epoch) begin
                cand_nack = candidate.rollback_subtype == MEMBLOCK_ROLLBACK_SUBTYPE_UNCACHE_NACK;
                best_nack = best.rollback_subtype == MEMBLOCK_ROLLBACK_SUBTYPE_UNCACHE_NACK;
                if (cand_nack != best_nack) return cand_nack;
            end
            return candidate.port_id < best.port_id;
        end
        return rob_order_util::rob_is_after(best_redirect.rob_key, cand_redirect.rob_key);
    endfunction:redirect_event_is_older

    function bit select_oldest_redirect(input memblock_wb_event_t events[$],
                                        output memblock_wb_event_t selected);
        bit found;

        ensure_handles();
        found = 1'b0;
        selected = data.make_empty_wb_event();
        foreach (events[idx]) begin
            if (!event_is_redirect(events[idx])) begin
                continue;
            end
            if (!found) begin
                selected = events[idx];
                found = 1'b1;
            end else if (redirect_event_is_older(events[idx], selected)) begin
                selected = events[idx];
            end
        end
        return found;
    endfunction:select_oldest_redirect

    function bit event_covered_by_redirect(input memblock_wb_event_t wb_event,
                                           input memblock_redirect_payload_t redirect);
        if (!wb_event.valid || !wb_event.has_rob) begin
            return 1'b0;
        end
        if (wb_event.vector_ls) return rob_order_util::vector_need_flush(wb_event.rob_key,redirect);
        return rob_order_util::rob_need_flush(wb_event.rob_key, redirect);
    endfunction:event_covered_by_redirect

    function bit same_redirect_event(input memblock_wb_event_t lhs,
                                     input memblock_wb_event_t rhs);
        if (!event_is_redirect(lhs) || !event_is_redirect(rhs)) begin
            return 1'b0;
        end
        return lhs.source == rhs.source &&
               lhs.port_id == rhs.port_id &&
               lhs.rob_key.flag == rhs.rob_key.flag &&
               lhs.rob_key.value == rhs.rob_key.value &&
               lhs.redirect.flush_itself == rhs.redirect.flush_itself &&
               lhs.redirect.level == rhs.redirect.level &&
               lhs.redirect.is_vls_exception == rhs.redirect.is_vls_exception;
    endfunction:same_redirect_event

    function bit normalize_event_batch(input memblock_wb_event_t events[$],
                                       ref memblock_wb_event_t normalized_events[$]);
        memblock_wb_event_t normalized_event;

        ensure_handles();
        normalized_events.delete();
        foreach (events[idx]) begin
            if (!events[idx].valid) begin
                continue;
            end
            // vector转换已冻结实例身份，必须在scalar normalization之前分域。
            if(events[idx].vector_ls) begin
                if(!(events[idx].source inside {MEMBLOCK_WB_EVENT_SOURCE_VECTOR_WB,MEMBLOCK_WB_EVENT_SOURCE_VECTOR_FEEDBACK}) || !events[idx].has_dynamic_epoch)
                    `uvm_fatal("DISP_MON_BATCH","unconverted vector event cannot enter semantic batch")
                normalized_events.push_back(events[idx]);
                continue;
            end
            if (!data.normalize_feedback_event(events[idx], normalized_event)) begin
                `uvm_warning("DISP_MON_BATCH",
                             $sformatf("drop monitor event source=%0d target=%0d rob_valid=%0d rob=%0d/%0d because uid/rob_key cannot be resolved",
                                       events[idx].source,
                                       events[idx].target,
                                       events[idx].has_rob,
                                       events[idx].rob_key.flag,
                                       events[idx].rob_key.value))
                continue;
            end
            normalized_events.push_back(normalized_event);
        end
        return normalized_events.size() != 0;
    endfunction:normalize_event_batch

    function bit process_allowed_non_redirect_event(input memblock_wb_event_t wb_event);
        if (event_is_redirect(wb_event)) begin
            `uvm_fatal("DISP_MON_BATCH", "process_allowed_non_redirect_event got redirect event")
        end
        if(wb_event.vector_ls) begin
            if(wb_event.source==MEMBLOCK_WB_EVENT_SOURCE_VECTOR_FEEDBACK)
                return vector_writeback_handler.handle_feedback(wb_event);
            return vector_writeback_handler.handle(wb_event);
        end
        case (wb_event.source)
            MEMBLOCK_WB_EVENT_SOURCE_LOAD_WB,
            MEMBLOCK_WB_EVENT_SOURCE_STORE_WB: begin
                return writeback_handler.handle_real_writeback_event(wb_event);
            end
            MEMBLOCK_WB_EVENT_SOURCE_ATOMIC_WB: begin
                return writeback_handler.handle_atomic_final_writeback_event(wb_event);
            end
            MEMBLOCK_WB_EVENT_SOURCE_STA_FEEDBACK,
            MEMBLOCK_WB_EVENT_SOURCE_STD_FEEDBACK: begin
                return writeback_handler.handle_issue_feedback_event(wb_event);
            end
            default: begin
                if (event_is_replay(wb_event) || event_has_fault(wb_event)) begin
                    data.push_feedback_event(wb_event);
                    return 1'b1;
                end
            end
        endcase
        `uvm_info("DISP_MON_BATCH",
                  $sformatf("drop unclassified allowed monitor event source=%0d target=%0d uid=%0d",
                            wb_event.source,
                            wb_event.target,
                            wb_event.uid),
                  UVM_HIGH)
        return 1'b0;
    endfunction:process_allowed_non_redirect_event

    // 中文注释：non-zero CBO 的 STA0 writeback 同时携带 owner completion 和
    // flushAfter。先清除副本中的 redirect 并固化 STA target，成功后才允许公共
    // recovery 接收原事件，保证 redirect 不会跳过被保留 owner 的真实完成。
    function bit process_redirect_owner_completion(
        input memblock_wb_event_t redirect_event
    );
        memblock_wb_event_t      completion_event;
        main_control_transaction main_tr;
        status_transaction       status;

        if (!redirect_event.completion_before_redirect) begin
            return 1'b1;
        end
        main_tr = data.get_main_transaction(redirect_event.uid);
        if (!event_is_redirect(redirect_event) ||
            redirect_event.source != MEMBLOCK_WB_EVENT_SOURCE_STORE_WB ||
            redirect_event.target != MEMBLOCK_ISSUE_TARGET_STA ||
            redirect_event.port_id != 0 || !redirect_event.real_wb_valid ||
            event_has_fault(redirect_event) || event_is_replay(redirect_event) ||
            !redirect_event.flush_pipe_valid || !redirect_event.flush_pipe ||
            main_tr.op_class != MEMBLOCK_OP_CLASS_CBO ||
            main_tr.fuOpType == MEMBLOCK_LSUOP_CBO_ZERO) begin
            `uvm_fatal("CBO_COMPLETION_BEFORE_REDIRECT",
                       $sformatf("invalid CBO completion-before-redirect uid=%0d source=%0d target=%0d port=%0d",
                                 redirect_event.uid, redirect_event.source,
                                 redirect_event.target, redirect_event.port_id))
        end
        completion_event = redirect_event;
        completion_event.redirect_valid = 1'b0;
        completion_event.redirect = '{default:'0};
        completion_event.completion_before_redirect = 1'b0;
        if (!writeback_handler.handle_real_writeback_event(completion_event)) begin
            return 1'b0;
        end
        status = data.get_status(redirect_event.uid);
        if (!status.sta_writeback || !status.sta_pass ||
            status.get_rob_key() != redirect_event.rob_key) begin
            `uvm_fatal("CBO_COMPLETION_BEFORE_REDIRECT",
                       $sformatf("CBO owner completion was not frozen uid=%0d sta_wb/pass=%0d/%0d",
                                 redirect_event.uid,
                                 status.sta_writeback, status.sta_pass))
        end
        return 1'b1;
    endfunction:process_redirect_owner_completion

    task process_monitor_event_batch(input memblock_wb_event_t events[$]);
        memblock_wb_event_t normalized_events[$];
        memblock_wb_event_t selected_redirect_event;
        memblock_redirect_payload_t selected_redirect;

        ensure_handles();
        if (!normalize_event_batch(events, normalized_events)) begin
            return;
        end

        // 中文注释：active_redirect 是跨 service batch / redirect drive 层的保护。
        // 当前已有 redirect 尚未 drive/apply flush 时，batch handler 只过滤其覆盖的旧动态实例结果；
        // 不在 writeback handler 中再次参与 pass/fault/replay 仲裁。
        if (data.active_redirect.valid) begin
            foreach (normalized_events[idx]) begin
                if (event_covered_by_redirect(normalized_events[idx], data.active_redirect)) begin
                    `uvm_info("DISP_MON_BATCH",
                              $sformatf("drop event covered by active redirect uid=%0d source=%0d rob=%0d/%0d",
                                        normalized_events[idx].uid,
                                        normalized_events[idx].source,
                                        normalized_events[idx].rob_key.flag,
                                        normalized_events[idx].rob_key.value),
                              UVM_LOW)
                    continue;
                end
                if (event_is_redirect(normalized_events[idx])) begin
                    // 已发生且未被冲刷的 CBO STA0 写回必须先落表，恢复意图仍按原次序等待。
                    if (!process_redirect_owner_completion(normalized_events[idx])) begin
                        continue;
                    end
                    data.push_feedback_event(normalized_events[idx]);
                end else begin
                    void'(process_allowed_non_redirect_event(normalized_events[idx]));
                end
            end
            return;
        end

        if (select_oldest_redirect(normalized_events, selected_redirect_event)) begin
            bit defer_store_fault_redirect;

            selected_redirect = redirect_from_event(selected_redirect_event);
            if (selected_redirect_event.source ==
                    MEMBLOCK_WB_EVENT_SOURCE_MEMORY_VIOLATION) begin
                status_transaction selected_status;
                selected_status = data.get_status(selected_redirect_event.uid);
                `uvm_info("ROLLBACK_SELECTED",
                          $sformatf("uid=%0d dynamic_epoch=%0d subtype=%0d input=%0d diag=%0d/%0d rob=%0d/%0d level=%0d frontier_uid=%0d terminal_uid=%0d max_enqueued=%0d/%0d",
                                    selected_redirect_event.uid,
                                    selected_status.dynamic_epoch,
                                    selected_redirect_event.rollback_subtype,
                                    selected_redirect_event.rollback_selected_input,
                                    selected_redirect_event.rollback_diag_valid,
                                    selected_redirect_event.rollback_diag_complete,
                                    selected_redirect.rob_key.flag,
                                    selected_redirect.rob_key.value,
                                    selected_redirect.level,
                                    data.dispatch_progress.rob_commit_frontier_uid,
                                    data.dispatch_progress.terminal_done_uid,
                                    data.dispatch_progress.max_enqueued_uid_valid,
                                    data.dispatch_progress.max_enqueued_uid),
                          UVM_LOW)
            end
            defer_store_fault_redirect =
                store_fault_redirect_must_wait(selected_redirect_event) ||
                batch_has_fault_for_uid(normalized_events, selected_redirect_event.uid);
            if (!process_redirect_owner_completion(selected_redirect_event)) begin
                `uvm_warning("DISP_MON_BATCH",
                             $sformatf("drop stale redirect owner completion uid=%0d",
                                       selected_redirect_event.uid))
                return;
            end
            if (!defer_store_fault_redirect) begin
                data.push_feedback_event(selected_redirect_event);
            end else begin
                `uvm_info("DISP_MON_BATCH",
                          $sformatf("defer store fault redirect uid=%0d until fault commit/terminal",
                                    selected_redirect_event.uid), UVM_LOW)
                // 中文注释：同 batch fault raw 先落入 pending/fault 状态，再保留
                // sideband redirect；下一拍 recovery handler 才能看到 fault token。
                foreach (normalized_events[fault_idx]) begin
                    if (normalized_events[fault_idx].uid == selected_redirect_event.uid &&
                        event_has_fault(normalized_events[fault_idx])) begin
                        void'(process_allowed_non_redirect_event(normalized_events[fault_idx]));
                    end
                end
                data.push_feedback_event(selected_redirect_event);
            end
            foreach (normalized_events[idx]) begin
                if (same_redirect_event(normalized_events[idx], selected_redirect_event)) begin
                    continue;
                end
                if (defer_store_fault_redirect &&
                    normalized_events[idx].uid == selected_redirect_event.uid &&
                    event_has_fault(normalized_events[idx])) begin
                    void'(process_allowed_non_redirect_event(normalized_events[idx]));
                    continue;
                end
                if (event_covered_by_redirect(normalized_events[idx], selected_redirect)) begin
                    // 中文注释：待发布redirect不能抹掉已发生的当前STA IQ成功事实。
                    // 仅保存供后到真实WB检查顺序的标记；仍执行下面的drop，
                    // 不进入兼容完成/replay入口，不提前建立redirect owner。
                    if (normalized_events[idx].source == MEMBLOCK_WB_EVENT_SOURCE_STA_FEEDBACK &&
                        normalized_events[idx].target == MEMBLOCK_ISSUE_TARGET_STA &&
                        normalized_events[idx].iq_feedback_valid &&
                        normalized_events[idx].iq_feedback_hit &&
                        !normalized_events[idx].iq_feedback_failed &&
                        !event_is_replay(normalized_events[idx]) &&
                        !event_has_fault(normalized_events[idx]) &&
                        !normalized_events[idx].real_wb_valid &&
                        writeback_handler.target_real_wb_pass_enabled(MEMBLOCK_ISSUE_TARGET_STA)) begin
                        void'(data.mark_issue_feedback_success(
                            normalized_events[idx].uid, MEMBLOCK_ISSUE_TARGET_STA,
                            normalized_events[idx].issue_epoch,
                            normalized_events[idx].replay_seq, normalized_events[idx].cycle));
                    end
                    `uvm_info("DISP_MON_BATCH",
                              $sformatf("drop same-batch event covered by oldest redirect uid=%0d source=%0d rob=%0d/%0d",
                                        normalized_events[idx].uid,
                                        normalized_events[idx].source,
                                        normalized_events[idx].rob_key.flag,
                                        normalized_events[idx].rob_key.value),
                              UVM_LOW)
                    continue;
                end
                if (event_is_redirect(normalized_events[idx])) begin
                    if (!process_redirect_owner_completion(normalized_events[idx])) begin
                        continue;
                    end
                    `uvm_info("DISP_MON_BATCH",
                              $sformatf("defer same-batch redirect not covered by selected redirect uid=%0d rob=%0d/%0d",
                                        normalized_events[idx].uid,
                                        normalized_events[idx].rob_key.flag,
                                        normalized_events[idx].rob_key.value),
                              UVM_LOW)
                    data.push_feedback_event(normalized_events[idx]);
                end else begin
                    void'(process_allowed_non_redirect_event(normalized_events[idx]));
                end
            end
            return;
        end

        foreach (normalized_events[idx]) begin
            void'(process_allowed_non_redirect_event(normalized_events[idx]));
        end
    endtask:process_monitor_event_batch

endclass:dispatch_monitor_batch_handler

`endif
