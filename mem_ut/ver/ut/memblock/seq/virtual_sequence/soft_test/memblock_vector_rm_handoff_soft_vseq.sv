`ifndef MEMBLOCK_VECTOR_RM_HANDOFF_SOFT_VSEQ__SV
`define MEMBLOCK_VECTOR_RM_HANDOFF_SOFT_VSEQ__SV

// 软件专项只验证计划发布/实例资格；人工事件不计入真实RTL覆盖。
class memblock_vector_rm_handoff_soft_vseq extends memblock_vector_rm_lifecycle_soft_vseq;
    `uvm_object_utils(memblock_vector_rm_handoff_soft_vseq)
    int unsigned cases;

    function new(string name = "memblock_vector_rm_handoff_soft_vseq"); super.new(name); endfunction

    // 人工Load不构造页表；首发仍冻结正常的Bare上下文，权限检查保持开启。
    function void use_bare_fixture();
        data.mmu_csr_state.priv_dmode = 3;
        data.mmu_csr_state.priv_virt = 0;
        data.mmu_csr_state.satp_mode = 0;
    endfunction

    task expect_handoff(input string label,
        input memblock_rm_readonly_api::vector_instance_view_t instance,
        input memblock_rm_readonly_api::vector_dynamic_result_e expected);
        memblock_vector_rm::access_plan_t plan;
        memblock_rm_readonly_api::vector_context_view_t context_input;
        memblock_rm_readonly_api::vector_dynamic_result_e result;
        string reason;
        result = rm.read_ready_plan(instance, plan, context_input, reason);
        require(result == expected, $sformatf("%s expected=%0d actual=%0d reason=%s", label, expected, result, reason));
        if (expected == memblock_rm_readonly_api::VECTOR_DYNAMIC_READY)
            require(plan.positions.size() != 0 && plan.uid == instance.uid &&
                    context_input.valid && context_input.instance == instance && reason == "",
                    {label, ": READY without matching complete output"});
        else require(plan.positions.size() == 0 && !context_input.valid && reason != "",
                     {label, ": failed query leaked usable output"});
        cases++;
        `uvm_info("VEC_RM_HANDOFF_CASE", $sformatf("case=%s PASS", label), UVM_NONE)
    endtask

    virtual task body();
        main_control_transaction tr;
        memblock_vector_rm::task_view_t item;
        memblock_vector_rm::progress_view_t p;
        memblock_vector_rm::access_plan_t plan, again;
        memblock_rm_readonly_api::vector_context_view_t context_input, again_context;
        memblock_rm_readonly_api::vector_instance_view_t instance, old_instance, wrong;
        memblock_vec_runtime_event_t ev;
        uvm_component scalar_rm;
        soft_test_vector_rm_input_catcher catcher;
        memblock_rm_readonly_api::vector_dynamic_result_e query_result;
        string reason;
        require_virtual_sqr();
        scalar_rm = uvm_top.find("uvm_test_top.env.rm");
        require(scalar_rm != null && scalar_rm.get_type_name() == "memblock_rm_static_fixture",
                "software tables require isolated scalar fixture");
        require($cast(rm, uvm_top.find("uvm_test_top.env.vector_rm")), "production vector RM missing");
        seq_csr_common::init();
        data = common_data_transaction::get();
        api = memblock_rm_readonly_api::get();
        fixture = soft_test_vector_static_sequence::type_id::create("handoff_fixture");
        issue_fixture = soft_test_vector_issue_sequence::type_id::create("handoff_issue_fixture");
        issue_fixture.ensure_dispatch_runtime_helpers();
        issue_fixture.scheduler = memblock_vector_issue_scheduler::type_id::create("handoff_scheduler");
        ctrl = lsq_ctrl_model::get();

        data.reset_all_tables(1); ctrl.reset();
        tr = install_vector(0);
        data.check_main_table_complete();
        wait_for_discovery(1, 1);
        p = rm.read_progress();
        require(rm.read_task(0, item) && item.access_plan_state == memblock_vector_rm::VECTOR_PLAN_READY &&
                !item.instance.valid && p.plan_ready_count == 1,
                "static publication waited for execution");
        instance = '{valid:1, table_generation:item.table_generation, uid:0, dynamic_epoch:0,
                     rob_key:'{flag:1, value:0}};
        expect_handoff("static_ready_before_binding", instance, memblock_rm_readonly_api::VECTOR_DYNAMIC_WAIT);
        require(data.activate_vector_uid(0), "activation failed");
        rm.service_tasks();
        require(rm.read_task(0, item) && !item.instance.valid, "activation prematurely bound RM context");
        require(api.read_vector_instance_for_rm(0, item.table_generation, instance, reason) ==
                memblock_rm_readonly_api::VECTOR_DYNAMIC_READY, "fixture runtime identity unavailable");
        expect_handoff("active_before_first_fire", instance, memblock_rm_readonly_api::VECTOR_DYNAMIC_WAIT);
        use_bare_fixture();
        fire_vector(0, 700);
        rm.service_tasks();
        expect_handoff("first_fire_still_waits_commit", instance, memblock_rm_readonly_api::VECTOR_DYNAMIC_WAIT);

        old_instance = instance;
        ev = '{kind:MEMBLOCK_VEC_CANCEL, uid:0, dynamic_epoch:0, default:'0};
        require(data.apply_vector_runtime_event(ev) == MEMBLOCK_VEC_APPLIED, "cancellation failed");
        expect_handoff("canceled_instance", old_instance, memblock_rm_readonly_api::VECTOR_DYNAMIC_STALE);
        release_fixture_ranges(0);
        data.retire_active_uid(0);
        data.clear_uid_dispatch_result(0);
        require(data.rollback_max_enqueued_uid(0), "recovery did not reopen admission");
        data.get_status(0).dynamic_epoch++;
        data.get_status(0).redirect_pending = 1;
        data.get_status(0).flushed = 1;
        require(data.activate_vector_uid(0), "reentry failed");
        require(rm.read_task(0, item) && item.instance.dynamic_epoch == 1, "reentry identity not updated");
        instance = item.instance;
        expect_handoff("old_epoch_after_reentry", old_instance, memblock_rm_readonly_api::VECTOR_DYNAMIC_STALE);
        expect_handoff("new_epoch_before_context", instance, memblock_rm_readonly_api::VECTOR_DYNAMIC_WAIT);
        rm.observe_lifecycle(VECTOR_RM_CANCEL, old_instance.table_generation, 0, 0, old_instance.rob_key);
        use_bare_fixture();
        fire_vector(0, 710);
        rm.service_tasks();
        expect_handoff("new_epoch_waits_commit", instance, memblock_rm_readonly_api::VECTOR_DYNAMIC_WAIT);
        p = rm.read_progress();
        require(p.plan_started_count == 1 && p.plan_ready_count == 1 && p.reentered_count == 1 && p.late_count == 1,
                "reentry rebuilt static geometry or late cancellation touched new instance");
        finish_fixture(0);
        expect_handoff("retained_after_framework_recycle", instance, memblock_rm_readonly_api::VECTOR_DYNAMIC_READY);
        require(rm.read_ready_plan(instance, plan, context_input, reason) == memblock_rm_readonly_api::VECTOR_DYNAMIC_READY,
                "committed copy query failed");
        plan.positions[0].vaddr = '1;
        context_input.csr.satp_asid = '1;
        require(rm.read_ready_plan(instance, again, again_context, reason) == memblock_rm_readonly_api::VECTOR_DYNAMIC_READY &&
                again.positions[0].vaddr != plan.positions[0].vaddr && again_context.csr.satp_asid != context_input.csr.satp_asid,
                "plan or context output aliases RM storage");
        cases++;
        `uvm_info("VEC_RM_HANDOFF_CASE", "case=copy_isolation PASS", UVM_NONE)
        wrong = instance; wrong.rob_key.flag = !wrong.rob_key.flag;
        expect_handoff("wrong_rob_wrap", wrong, memblock_rm_readonly_api::VECTOR_DYNAMIC_ERROR);
        wrong = instance; wrong.dynamic_epoch++;
        expect_handoff("future_epoch", wrong, memblock_rm_readonly_api::VECTOR_DYNAMIC_ERROR);
        require(rm.release_retained(instance), "release failed");
        expect_handoff("released_instance", instance, memblock_rm_readonly_api::VECTOR_DYNAMIC_STALE);
        require(rm.audit_input_completion(), "completed handoff left residue");

        data.reset_all_tables(1); ctrl.reset();
        tr = install_vector(0);
        data.check_main_table_complete();
        require(data.activate_vector_uid(0), "early terminal activation failed");
        use_bare_fixture();
        fire_vector(0, 720);
        finish_fixture(0);
        require(rm.read_task(0, item) && item.terminal, "early terminal missing");
        instance = item.instance;
        expect_handoff("commit_builds_before_plan_service", instance, memblock_rm_readonly_api::VECTOR_DYNAMIC_READY);
        rm.service_tasks();
        expect_handoff("plan_from_retained_input", instance, memblock_rm_readonly_api::VECTOR_DYNAMIC_READY);
        require(rm.release_retained(instance), "early terminal release failed");

        data.reset_all_tables(1); ctrl.reset();
        tr = install_vector(0);
        data.check_main_table_complete();
        require(data.activate_vector_uid(0), "fault activation failed");
        use_bare_fixture();
        fire_vector(0, 730);
        finish_fixture(0, 1);
        require(rm.read_task(0, item) && item.canceled && item.terminal, "fault terminal not captured");
        expect_handoff("fault_terminal_retained", item.instance, memblock_rm_readonly_api::VECTOR_DYNAMIC_READY);
        require(rm.release_retained(item.instance), "fault terminal release failed");

        // 无实际访问仍发布完整目的策略，不生成虚构VA；在本软件场景不模拟执行。
        for (int zero_vl = 0; zero_vl <= 1; zero_vl++) begin
            data.reset_all_tables(1); ctrl.reset();
            tr = install_vector(0);
            tr.vec_table.static_cfg.vm = 0;
            tr.vec_table.static_cfg.src_mask = '0;
            if (zero_vl) tr.vec_table.static_cfg.vl = 0;
            data.check_main_table_complete();
            wait_for_discovery(1, 1);
            require(rm.read_task(0, item) && item.access_plan_state == memblock_vector_rm::VECTOR_PLAN_READY &&
                    item.access_plan.positions.size() != 0 && item.access_plan.active_access_count == 0,
                    "zero-access plan failed publication");
            foreach (item.access_plan.positions[i])
                require(!item.access_plan.positions[i].va_valid && !item.access_plan.positions[i].needs_memory &&
                        item.access_plan.positions[i].result_valid, "zero-access plan fabricated VA");
            cases++;
            `uvm_info("VEC_RM_HANDOFF_CASE", $sformatf("case=%s PASS", zero_vl ? "zero_vl_ready" : "all_masked_ready"), UVM_NONE)
        end
        old_instance = instance;
        expect_handoff("previous_table_identity", old_instance, memblock_rm_readonly_api::VECTOR_DYNAMIC_STALE);
        data.notify_vector_rm(VECTOR_RM_RESET);
        wrong = '{valid:1, table_generation:data.vector_rm_table_generation, uid:0, default:'0};
        expect_handoff("reset_blocks_same_table", wrong, memblock_rm_readonly_api::VECTOR_DYNAMIC_STALE);
        data.reset_all_tables(1); ctrl.reset();
        tr = install_vector(0, 1);
        data.check_main_table_complete();
        require(data.activate_vector_uid(0), "Store activation failed");
        use_bare_fixture();
        fire_vector(0, 740);
        rm.service_tasks();
        require(api.read_vector_instance_for_rm(0, data.vector_rm_table_generation, instance, reason) ==
                memblock_rm_readonly_api::VECTOR_DYNAMIC_READY, "Store identity missing");
        expect_handoff("store_waits_commit", instance, memblock_rm_readonly_api::VECTOR_DYNAMIC_WAIT);
        // Store replay保持输入、实例和静态写访问计划。
        ev = '{kind:MEMBLOCK_VEC_STORE_REPLAY, uid:0, dynamic_epoch:0, vuopIdx:0, replay_mask:1, default:'0};
        require(data.apply_vector_runtime_event(ev) == MEMBLOCK_VEC_APPLIED, "Store replay failed");
        rm.service_tasks();
        require(rm.read_task(0, item) && !item.instance.valid && !item.canceled &&
                item.access_plan_state == memblock_vector_rm::VECTOR_PLAN_READY &&
                item.access_plan.kind == memblock_vector_rm::VECTOR_TASK_STORE, "replay changed task identity");
        require(api.read_vector_instance_for_rm(0, data.vector_rm_table_generation, wrong, reason) ==
                memblock_rm_readonly_api::VECTOR_DYNAMIC_READY && wrong == instance, "replay changed runtime identity");
        fire_vector(0, 750);
        finish_fixture(0);
        expect_handoff("store_ready_after_commit", instance, memblock_rm_readonly_api::VECTOR_DYNAMIC_READY);
        require(rm.read_ready_plan(instance, plan, context_input, reason) == memblock_rm_readonly_api::VECTOR_DYNAMIC_READY &&
                plan.kind == memblock_vector_rm::VECTOR_TASK_STORE && plan.positions[0].write_data_valid,
                "committed Store write plan missing");
        plan.positions[0].write_data = ~plan.positions[0].write_data;
        require(rm.read_ready_plan(instance, again, again_context, reason) == memblock_rm_readonly_api::VECTOR_DYNAMIC_READY &&
                again.positions[0].write_data != plan.positions[0].write_data, "Store plan copy aliases storage");
        require(rm.release_retained(instance) && rm.audit_input_completion(), "Store input release/audit failed");
        cases++;
        `uvm_info("VEC_RM_HANDOFF_CASE", "case=ordinary_store_replay PASS", UVM_NONE)

        // 尚未绑定实例也必须返回确定的错误，而不是无限WAIT；只捕获人工损坏的精确报告。
        data.reset_all_tables(1); ctrl.reset();
        tr = install_vector(0); tr.vec_table = null;
        data.check_main_table_complete();
        catcher = new("VEC_RM_INPUT", "published vector table is missing uid=0");
        uvm_report_cb::add(null, catcher);
        rm.service_tasks();
        uvm_report_cb::delete(null, catcher);
        require(catcher.caught_count == 1, "static failure report not observed");
        wrong = '{valid:1, table_generation:data.vector_rm_table_generation, uid:0, default:'0};
        expect_handoff("unbound_static_error_not_wait", wrong, memblock_rm_readonly_api::VECTOR_DYNAMIC_ERROR);

        data.reset_all_tables(1); ctrl.reset();
        tr = install_vector(0);
        data.check_main_table_complete();
        require(data.activate_vector_uid(0), "binding failure activation failed");
        data.vec_runtime_table[0].rob_key.flag = !data.vec_runtime_table[0].rob_key.flag;
        catcher = new("VEC_RM_CONTEXT", "vector runtime/status/ROB identity mismatch uid=0 epoch=0");
        uvm_report_cb::add(null, catcher);
        query_result = api.read_vector_instance_for_rm(0, data.vector_rm_table_generation, wrong, reason);
        uvm_report_cb::delete(null, catcher);
        require(catcher.caught_count == 1 && query_result == memblock_rm_readonly_api::VECTOR_DYNAMIC_ERROR &&
                !wrong.valid && reason == "vector runtime/status/ROB identity mismatch uid=0 epoch=0",
                "explicit identity query did not reject malformed runtime");
        cases++;
        `uvm_info("VEC_RM_HANDOFF_CASE", "case=malformed_runtime_identity_error PASS", UVM_NONE)
        data.reset_all_tables(1); add_scalar(0); data.check_main_table_complete();
        wait_for_discovery(1, 0);
        `uvm_info("VEC_RM_HANDOFF_PASS", $sformatf("cases=%0d checks=%0d PASS; software handoff only; architecture_compare=NOT_RUN", cases, checks), UVM_NONE)
    endtask
endclass
`endif
