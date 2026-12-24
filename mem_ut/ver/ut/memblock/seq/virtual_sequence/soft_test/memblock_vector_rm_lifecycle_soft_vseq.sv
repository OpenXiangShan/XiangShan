`ifndef MEMBLOCK_VECTOR_RM_LIFECYCLE_SOFT_VSEQ__SV
`define MEMBLOCK_VECTOR_RM_LIFECYCLE_SOFT_VSEQ__SV

// 人工提交只隔离公共标量回调；向量仍经过正式发布入口。
class soft_vector_rm_fixture_commit_sink extends memblock_commit_observer;
    virtual function void on_commit(input memblock_commit_event_t event_item);
    endfunction
endclass

// 软件专项：人工执行/资源事实经生产入口触发通知；不代表真实DUT执行或数据比较。
class memblock_vector_rm_lifecycle_soft_vseq extends memblock_vector_rm_context_soft_vseq;
    `uvm_object_utils(memblock_vector_rm_lifecycle_soft_vseq)

    function new(string name = "memblock_vector_rm_lifecycle_soft_vseq");
        super.new(name);
    endfunction

    // 人工回收每个已分配entry，经原ctrl同步runtime释放事实，不直接篡改released_count。
    function void release_fixture_ranges(input memblock_uid_t uid);
        memblock_vector_runtime rt = data.vec_runtime_table[uid];
        foreach (rt.uop[i]) begin
            if (!rt.uop[i].allocation_valid) continue;
            for (int unsigned j = 0; j < rt.range_size; j++) begin
                if (rt.uop[i].released_mask[j]) continue;
                if (rt.is_store) ctrl.settle_vector_entry(1, '0, ctrl.advance_sq_key(rt.uop[i].sq_start, j));
                else ctrl.settle_vector_entry(0, ctrl.advance_lq_key(rt.uop[i].lq_start, j), '0);
            end
        end
        if (rt.is_store) ctrl.release_sq(rt.enqueued_count * rt.range_size);
        else ctrl.release_lq(rt.enqueued_count * rt.range_size);
    endfunction

    // 软件模拟最终WB/异常和公共commit事实；真正留存由try_retire中的生产通知完成。
    function void finish_fixture(input memblock_uid_t uid, input bit fault = 0);
        memblock_vec_runtime_event_t ev;
        memblock_vector_runtime rt = data.vec_runtime_table[uid];
        memblock_commit_observer saved_observer;
        soft_vector_rm_fixture_commit_sink sink;
        uvm_component scalar_fixture = uvm_top.find("uvm_test_top.env.rm");
        require(scalar_fixture != null && scalar_fixture.get_type_name() == "memblock_rm_static_fixture",
                "synthetic commit requires isolated software fixture");
        foreach (rt.uop[i]) begin
            ev = '{uid:uid, dynamic_epoch:rt.dynamic_epoch, vuopIdx:i, default:'0};
            if (!rt.uop[i].issue_accepted) begin
                ev.kind = MEMBLOCK_VEC_ISSUE;
                require(data.apply_vector_runtime_event(ev) == MEMBLOCK_VEC_APPLIED, "synthetic issue rejected");
            end
            ev.kind = fault && i == 0 ? MEMBLOCK_VEC_FAULT : MEMBLOCK_VEC_WRITEBACK;
            ev.wb_data = 64'h1122334400000000 + uid * 16 + i;
            ev.exception_vec = fault && i == 0 ? 24'h2000 : 0;
            require(data.apply_vector_runtime_event(ev) == MEMBLOCK_VEC_APPLIED, "synthetic final WB rejected");
            if (rt.is_store) rt.uop[i].feedback_success_seen = 1; // 人工输入，非DUT反馈覆盖。
        end
        if (fault) begin
            ev.kind = MEMBLOCK_VEC_CANCEL;
            require(data.apply_vector_runtime_event(ev) == MEMBLOCK_VEC_APPLIED, "fault-head cancel rejected");
        end
        data.get_status(uid).rob_commit = 1;
        saved_observer = data.commit_observer;
        require(saved_observer != null, "software commit has no observer to restore");
        sink = new();
        data.bind_commit_observer(sink);
        data.publish_commit_event(uid, fault ? MEMBLOCK_COMMIT_FAULT : MEMBLOCK_COMMIT_NORMAL);
        data.bind_commit_observer(saved_observer);
        release_fixture_ranges(uid);
        data.try_retire_vector_uid(uid);
        require(!data.vec_runtime_table.exists(uid) && data.get_status(uid).terminal_done,
                "retention delayed production runtime retirement");
    endfunction

    // 精确捕获结束残留，验证失败归类本身，不屏蔽其它报告。
    function void expect_residual();
        soft_test_vector_rm_input_catcher catcher;
        memblock_vector_rm::progress_view_t p = rm.read_progress();
        string message;
        message = $sformatf("unfinished vector inputs: reset=0 loss=0 retained=%0d discovered=%0d/%0d; RM=NOT_RUN",
            p.retained_count, p.next_uid, p.main_count);
        catcher = new("VEC_RM_RESIDUAL", message);
        uvm_report_cb::add(null, catcher);
        require(!rm.audit_input_completion(), "unfinished input audit returned clean");
        uvm_report_cb::delete(null, catcher);
        require(catcher.caught_count == 1, "residual report was not exact");
    endfunction

    virtual task body();
        main_control_transaction tr;
        memblock_vector_runtime old_runtime;
        memblock_vector_rm::task_view_t item, saved;
        memblock_vector_rm::progress_view_t p, before_p;
        memblock_rm_readonly_api::vector_retained_view_t retained, again;
        memblock_rm_readonly_api::vector_instance_view_t instance, old_instance;
        memblock_vec_runtime_event_t ev;
        uvm_component scalar_rm;
        require_virtual_sqr();
        scalar_rm = uvm_top.find("uvm_test_top.env.rm");
        require(scalar_rm != null && scalar_rm.get_type_name() == "memblock_rm_static_fixture",
                "software lifecycle test requires isolated scalar fixture topology");
        require($cast(rm, uvm_top.find("uvm_test_top.env.vector_rm")), "production vector RM missing");
        seq_csr_common::init();
        data = common_data_transaction::get();
        api = memblock_rm_readonly_api::get();
        fixture = soft_test_vector_static_sequence::type_id::create("static_fixture");
        issue_fixture = soft_test_vector_issue_sequence::type_id::create("issue_fixture");
        issue_fixture.ensure_dispatch_runtime_helpers();
        issue_fixture.scheduler = memblock_vector_issue_scheduler::type_id::create("lifecycle_scheduler");
        ctrl = lsq_ctrl_model::get();

        // 正常load/store均在后台来不及发现时终结，仍完整捕获且不等待RM。
        for (int store = 0; store < 2; store++) begin
            data.reset_all_tables(1); ctrl.reset();
            tr = install_vector(0, store);
            data.check_main_table_complete();
            require(data.activate_vector_uid(0), "retire-before-discovery activation failed");
            fire_vector(0, 100 + store);
            old_runtime = data.vec_runtime_table[0];
            finish_fixture(0);
            require(rm.read_task(0, item) && item.terminal && !item.released && item.context_input.valid,
                    "terminal before discovery lost input");
            instance = item.instance;
            require(rm.read_retained(instance, retained) && retained.valid && retained.success && !retained.fault &&
                    retained.uops.size() == tr.vec_table.uop.size() && retained.context_input.first_fire_sample == 100 + store,
                    "normal retirement input/result snapshot incomplete");
            require(data.vector_access_context_by_instance.num() == 0 && !data.get_status(0).pass,
                    "snapshot pinned framework context or fabricated RM pass");
            // 改返回值和原runtime，保存的两层动态数组都不能共享内部存储。
            retained.uops[0].wb_data = '1;
            retained.static_input.data_uops[0].src2 = '1;
            old_runtime.uop[0].wb_data = '1;
            require(rm.read_retained(instance, again) && again.uops[0].wb_data == 64'h1122334400000000 &&
                    again.static_input.data_uops[0].src2 == tr.vec_table.uop[0].src2,
                    "retained value aliases caller or retired runtime");
            rm.service_tasks();
            p = rm.read_progress();
            require(p.task_count == 1 && p.terminal_count == 1 && p.ready_count == 1 && p.next_uid == 1,
                    "late discovery duplicated terminal task");
            expect_residual();
            old_instance = instance; old_instance.dynamic_epoch++;
            require(!rm.read_retained(old_instance, retained) && !retained.valid &&
                    !rm.release_retained(old_instance), "wrong instance read or released another terminal");
            require(rm.release_retained(instance) && !rm.release_retained(instance) &&
                    !rm.read_retained(instance, retained) && rm.audit_input_completion(),
                    "retained release not exact/idempotent or audit remained dirty");
        end

        // 自身异常：CANCEL撤销动态输入，但同代最终fault terminal仍必须留存。
        data.reset_all_tables(1); ctrl.reset();
        tr = install_vector(0);
        data.check_main_table_complete();
        require(data.activate_vector_uid(0), "fault activation failed");
        fire_vector(0, 200);
        wait_for_context(0, memblock_rm_readonly_api::VECTOR_DYNAMIC_READY);
        finish_fixture(0, 1);
        require(rm.read_task(0, item) && item.canceled && item.terminal && rm.read_retained(item.instance, retained) &&
                retained.fault && !retained.success && retained.exception_vec == 24'h2000 &&
                retained.uops[0].fault && retained.uops[0].exception_vec == 24'h2000,
                "fault-head cancellation swallowed exception terminal");
        require(rm.release_retained(item.instance), "fault snapshot release failed");

        // 普通store replay不改变实例和已准备输入；最终WB后才能形成terminal材料。
        data.reset_all_tables(1); ctrl.reset();
        tr = install_vector(0, 1);
        data.check_main_table_complete();
        require(data.activate_vector_uid(0), "replay activation failed");
        fire_vector(0, 300);
        wait_for_context(0, memblock_rm_readonly_api::VECTOR_DYNAMIC_READY);
        require(rm.read_task(0, saved), "replay task missing");
        ev = '{kind:MEMBLOCK_VEC_STORE_REPLAY, uid:0, dynamic_epoch:0, vuopIdx:0, replay_mask:1, default:'0};
        require(data.apply_vector_runtime_event(ev) == MEMBLOCK_VEC_APPLIED, "replay event failed");
        #2ns;
        require(rm.read_task(0, item) && item.instance == saved.instance && item.context_input == saved.context_input &&
                !item.canceled && !item.terminal && !rm.read_retained(item.instance, retained),
                "ordinary replay invalidated inputs or created premature terminal");
        fire_vector(0, 310);
        finish_fixture(0);
        require(rm.read_task(0, item) && rm.read_retained(item.instance, retained) &&
                retained.context_input.first_fire_sample == 300 && retained.uops[0].replay_seq == 1 &&
                retained.uops[0].fire_count == 2, "replay lost original context or attempt facts");
        require(rm.release_retained(item.instance), "replay release failed");

        // READY后取消，旧动态输入立即失效；软件构造公共恢复结果，再通过正式activate重入。
        data.reset_all_tables(1); ctrl.reset();
        tr = install_vector(0);
        data.check_main_table_complete();
        require(data.activate_vector_uid(0), "cancel activation failed");
        fire_vector(0, 400);
        wait_for_context(0, memblock_rm_readonly_api::VECTOR_DYNAMIC_READY);
        require(rm.read_task(0, saved), "cancel task missing");
        old_instance = saved.instance;
        ev = '{kind:MEMBLOCK_VEC_CANCEL, uid:0, dynamic_epoch:0, default:'0};
        require(data.apply_vector_runtime_event(ev) == MEMBLOCK_VEC_APPLIED, "cancel event failed");
        require(rm.read_task(0, item) && item.canceled && !item.context_input.valid &&
                item.context_state == memblock_rm_readonly_api::VECTOR_DYNAMIC_STALE, "READY survived cancellation");
        release_fixture_ranges(0);
        data.retire_active_uid(0);
        data.clear_uid_dispatch_result(0);
        require(data.rollback_max_enqueued_uid(0), "software recovery did not reopen LSQ admission");
        data.get_status(0).dynamic_epoch++;
        data.get_status(0).redirect_pending = 1;
        data.get_status(0).flushed = 1;
        require(data.activate_vector_uid(0), "formal reentry activation failed");
        data.mmu_csr_state.satp_asid = 16'h4321;
        // 新通知已钉住epoch1；迟到epoch0不能在轮询前取消新任务。
        rm.observe_lifecycle(VECTOR_RM_CANCEL, old_instance.table_generation, 0, 0, old_instance.rob_key);
        require(rm.read_task(0, item) && !item.canceled && item.instance.dynamic_epoch == 1,
                "late cancellation touched reentered instance");
        fire_vector(0, 410);
        wait_for_context(0, memblock_rm_readonly_api::VECTOR_DYNAMIC_READY);
        require(rm.read_task(0, item) && item.context_input.first_fire_sample == 410 &&
                item.context_input.csr.satp_asid == 16'h4321 && !rm.read_retained(old_instance, retained),
                "reentry reused old dynamic inputs");
        finish_fixture(0);
        require(rm.read_task(0, item) && rm.release_retained(item.instance), "reentered snapshot release failed");
        p = rm.read_progress();
        require(p.canceled_count == 1 && p.reentered_count == 1 && p.late_count == 1 &&
                p.terminal_count == 1 && p.retained_count == 0, "lifecycle counts duplicated");

        // 等待首发/未激活到结束不能假装输入完成；reset清副本并锁定同批旧runtime。
        data.reset_all_tables(1); ctrl.reset();
        tr = install_vector(0);
        data.check_main_table_complete();
        wait_for_discovery(1, 1);
        expect_residual();
        require(data.activate_vector_uid(0), "reset scene activation failed");
        fire_vector(0, 500);
        finish_fixture(0);
        require(rm.read_task(0, saved) && rm.read_retained(saved.instance, retained), "reset snapshot missing");
        data.notify_vector_rm(VECTOR_RM_RESET);
        data.notify_vector_rm(VECTOR_RM_RESET);
        rm.service_tasks();
        require(!rm.read_task(0, item) && !rm.read_retained(saved.instance, retained), "reset retained old input");
        data.reset_all_tables(1); ctrl.reset();
        tr = install_vector(0, 1);
        data.check_main_table_complete();
        wait_for_discovery(1, 1);
        require(rm.read_task(0, item) && item.kind == memblock_vector_rm::VECTOR_TASK_STORE &&
                !item.instance.valid && !rm.read_retained(saved.instance, retained), "new table reused old inputs");
        data.reset_all_tables(1); // 清理软件半成品，不将它当真实执行通过。
        `uvm_info("VEC_RM_LIFECYCLE_PASS", $sformatf("checks=%0d; software lifecycle/input only; prediction/check NOT_RUN", checks), UVM_LOW)
    endtask
endclass
`endif
