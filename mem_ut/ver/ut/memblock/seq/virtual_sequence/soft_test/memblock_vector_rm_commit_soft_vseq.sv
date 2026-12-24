`ifndef MEMBLOCK_VECTOR_RM_COMMIT_SOFT_VSEQ__SV
`define MEMBLOCK_VECTOR_RM_COMMIT_SOFT_VSEQ__SV

// 仅软件fixture接收人工提交，避免把人工事实送入标量生产比较；退出时恢复原观察者。
class soft_vector_rm_commit_sink extends memblock_commit_observer;
    virtual function void on_commit(input memblock_commit_event_t event_item);
    endfunction
endclass

class memblock_vector_rm_commit_soft_vseq extends memblock_vector_rm_lifecycle_soft_vseq;
    `uvm_object_utils(memblock_vector_rm_commit_soft_vseq)
    function new(string name = "memblock_vector_rm_commit_soft_vseq"); super.new(name); endfunction

    // 软件准备DATA结果；不驱动RTL，不作为真实WB覆盖证据。
    function void complete_data(input bit fault);
        memblock_vec_runtime_event_t ev;
        memblock_vector_runtime rt = data.vec_runtime_table[0];
        foreach (rt.uop[i]) begin
            ev = '{uid:0, dynamic_epoch:rt.dynamic_epoch, vuopIdx:i, default:'0};
            if (!rt.uop[i].issue_accepted) begin
                ev.kind = MEMBLOCK_VEC_ISSUE;
                require(data.apply_vector_runtime_event(ev) == MEMBLOCK_VEC_APPLIED, "software issue failed");
            end
            ev.kind = fault && i == 0 ? MEMBLOCK_VEC_FAULT : MEMBLOCK_VEC_WRITEBACK;
            ev.exception_vec = fault && i == 0 ? (rt.is_store ? 24'h8000 : 24'h2000) : 0;
            require(data.apply_vector_runtime_event(ev) == MEMBLOCK_VEC_APPLIED, "software WB failed");
            if (rt.is_store) rt.uop[i].feedback_success_seen = 1; // 软件fixture，不计真实反馈覆盖。
        end
    endfunction

    virtual task body();
        main_control_transaction tr;
        memblock_commit_observer saved_observer;
        soft_vector_rm_commit_sink sink;
        memblock_vector_rm::task_view_t item;
        memblock_vector_rm::progress_view_t before_p, after_p;
        memblock_vector_rm::address_candidate_t candidate, again;
        memblock_vector_rm::access_plan_t store_plan;
        memblock_vector_rm_store_plan_checker store_checker;
        memblock_rm_readonly_api::vector_context_view_t context_view;
        memblock_rm_readonly_api::vector_instance_view_t instance, queried;
        memblock_rm_readonly_api::vector_instance_view_t old_instance;
        memblock_rm_readonly_api::vector_retained_view_t retained;
        memblock_commit_event_t commit_event;
        memblock_vec_runtime_event_t ev;
        soft_test_vector_rm_input_catcher catcher;
        memblock_vec_form_e store_form;
        memblock_vec_mode_e store_mode;
        longint unsigned store_first_fire;
        int unsigned before_store_checks;
        string reason;
        require_virtual_sqr();
        require($cast(rm, uvm_top.find("uvm_test_top.env.vector_rm")), "production vector RM missing");
        seq_csr_common::init();
        require(!seq_csr_common::get_pma_pmp_model_en(), "software commit fixture requires permission model disabled");
        data = common_data_transaction::get();
        api = memblock_rm_readonly_api::get();
        fixture = soft_test_vector_static_sequence::type_id::create("commit_static_fixture");
        issue_fixture = soft_test_vector_issue_sequence::type_id::create("commit_issue_fixture");
        issue_fixture.ensure_dispatch_runtime_helpers();
        issue_fixture.scheduler = memblock_vector_issue_scheduler::type_id::create("commit_scheduler");
        ctrl = lsq_ctrl_model::get();
        store_checker = new();
        saved_observer = data.commit_observer;
        sink = new();
        data.bind_commit_observer(sink);

        for (int scenario = 0; scenario < 5; scenario++) begin
            data.reset_all_tables(1); ctrl.reset();
            tr = install_vector(0, 0, MEMBLOCK_VEC_FORM_NORMAL,
                scenario == 4 ? MEMBLOCK_VEC_MODE_STRIDED : MEMBLOCK_VEC_MODE_UNIT_STRIDE);
            if (scenario == 3) begin
                tr.vec_table.static_cfg.vm = 0;
                tr.vec_table.static_cfg.src_mask = 0;
            end
            if (scenario == 4) begin
                // 首个32位元素从页末字节开始；两页的权限范围必须各归各页。
                tr.src_0[11:0] = 12'hfff;
                tr.update_vaddr();
            end
            data.check_main_table_complete();
            require(data.activate_vector_uid(0), "activation failed");
            // M-mode Bare便于独立检查；保留非零PMM字段，验证冻结值完整交付。
            data.mmu_csr_state.priv_dmode = 3;
            data.mmu_csr_state.priv_virt = 0;
            data.mmu_csr_state.satp_mode = 0;
            data.mmu_csr_state.pmm_mseccfg = 3;
            data.mmu_csr_state.pmm_menvcfg = 2;
            data.mmu_csr_state.pmm_henvcfg = 3;
            data.mmu_csr_state.pmm_hstatus = 2;
            data.mmu_csr_state.pmm_senvcfg = 3;
            fire_vector(0, 100 + scenario * 10);
            rm.service_tasks();
            require(rm.read_task(0, item) && !item.context_input.valid && !item.committed &&
                item.access_plan_state == memblock_vector_rm::VECTOR_PLAN_READY,
                "RM polled dynamic inputs before simulated commit");
            complete_data(scenario inside {1,2});
            if (scenario == 1) begin
                ev = '{kind:MEMBLOCK_VEC_CANCEL, uid:0, dynamic_epoch:0, default:'0};
                require(data.apply_vector_runtime_event(ev) == MEMBLOCK_VEC_APPLIED, "pre-commit cancel failed");
                require(api.read_vector_instance_for_rm(0, data.vector_rm_table_generation, queried, reason) ==
                    memblock_rm_readonly_api::VECTOR_DYNAMIC_STALE, "ordinary query admitted canceled instance");
                catcher = new("VEC_RM_CONTEXT", "terminal context query requires a real terminal fact");
                uvm_report_cb::add(null, catcher);
                require(api.read_vector_instance_for_rm(0, data.vector_rm_table_generation, queried, reason, 0, 0, 1) ==
                    memblock_rm_readonly_api::VECTOR_DYNAMIC_ERROR, "terminal query admitted nonterminal instance");
                uvm_report_cb::delete(null, catcher);
                require(catcher.caught_count == 1, "terminal guard error not observed");
            end
            data.mmu_csr_state.pmm_mseccfg = 0;
            data.mmu_csr_state.pmm_menvcfg = 0;
            data.get_status(0).rob_commit = 1;
            data.publish_commit_event(0, scenario inside {1,2} ? MEMBLOCK_COMMIT_FAULT : MEMBLOCK_COMMIT_NORMAL);
            require(rm.read_task(0, item) && item.committed && !item.terminal &&
                item.address_state == memblock_vector_rm::VECTOR_ADDRESS_READY &&
                rm.read_address_candidate(item.instance, candidate), "commit did not synchronously compute candidate");
            instance = item.instance;
            require(item.context_input.csr.pmm_mseccfg == 3 && item.context_input.csr.pmm_menvcfg == 2 &&
                item.context_input.csr.pmm_henvcfg == 3 && item.context_input.csr.pmm_hstatus == 2 &&
                item.context_input.csr.pmm_senvcfg == 3, "commit used latest/partial CSR instead of frozen values");
            require(!candidate.has_local_fault && candidate.mapped_pages == 0 &&
                candidate.fault_commit == (scenario inside {1,2}), "actual fault metadata contaminated expected exception");
            if (scenario == 3) require(candidate.evaluated_bytes == 0 && candidate.permission_queries == 0,
                "masked positions unnecessarily queried translation/permission material");
            else foreach (candidate.positions[i]) begin
                foreach (candidate.positions[i].bytes_by_offset[b])
                    require(candidate.positions[i].bytes_by_offset[b].pa_valid &&
                        candidate.positions[i].bytes_by_offset[b].paddr ==
                        item.access_plan.positions[i].vaddr + 64'(b), "Bare PA is not independently expected identity");
            end
            before_p = rm.read_progress();
            data.publish_commit_event(0, scenario inside {1,2} ? MEMBLOCK_COMMIT_FAULT : MEMBLOCK_COMMIT_NORMAL);
            after_p = rm.read_progress();
            require(after_p.commit_count == before_p.commit_count &&
                after_p.address_ready_count == before_p.address_ready_count, "duplicate commit recalculated candidate");
            if (scenario == 2) begin
                ev = '{kind:MEMBLOCK_VEC_CANCEL, uid:0, dynamic_epoch:0, default:'0};
                require(data.apply_vector_runtime_event(ev) == MEMBLOCK_VEC_APPLIED &&
                    rm.read_address_candidate(instance, again), "post-commit cancel lost own fault candidate");
            end
            commit_event = data.vector_rm_commit_capture_event;
            catcher = new("VEC_RM_CONTEXT", "vector commit query is outside its matching synchronous notification");
            uvm_report_cb::add(null, catcher);
            require(api.read_vector_commit_for_rm(instance.table_generation, commit_event, context_view, reason) ==
                memblock_rm_readonly_api::VECTOR_DYNAMIC_ERROR && !context_view.valid,
                "commit-only permission leaked outside callback");
            uvm_report_cb::delete(null, catcher);
            require(catcher.caught_count == 1, "commit scope guard error not observed");
            release_fixture_ranges(0);
            data.try_retire_vector_uid(0);
            require(!data.vec_runtime_table.exists(0) && rm.read_retained(instance, retained) &&
                rm.read_address_candidate(instance, again), "cleanup lost captured inputs or delayed retirement");
            if (scenario != 3) begin
                if (scenario == 4) begin
                    require(candidate.positions[0].bytes_by_offset[0].permission_size == 1 &&
                        candidate.positions[0].bytes_by_offset[0].permission_base == tr.src_0[47:0],
                        "cross-page low-byte permission range is wrong");
                    for (int b = 1; b < 4; b++)
                        require(candidate.positions[0].bytes_by_offset[b].permission_size == 4 &&
                            candidate.positions[0].bytes_by_offset[b].permission_base == tr.src_0[47:0] + 1,
                            "cross-page high-byte permission range borrowed the first page");
                end
                again.positions[0].bytes_by_offset[0].paddr = '1;
                require(rm.read_address_candidate(instance, candidate) &&
                    candidate.positions[0].bytes_by_offset[0].paddr != '1, "address output aliases internal storage");
            end
            require(rm.release_retained(instance) && !rm.read_address_candidate(instance, again),
                "explicit release retained old address candidate");
            rm.service_tasks();
            require(rm.audit_input_completion(), "completed software case failed final input audit");
            `uvm_info("VEC_RM_COMMIT_CASE", $sformatf("scenario=%0d checks=%0d PASS; software only", scenario, checks), UVM_NONE)
        end
        // 普通取消不授予提交读取权；公共恢复后新epoch才能重新形成候选。
        data.reset_all_tables(1); ctrl.reset();
        tr = install_vector(0);
        data.check_main_table_complete();
        require(data.activate_vector_uid(0), "cancel/reentry activation failed");
        data.mmu_csr_state.priv_dmode = 3;
        data.mmu_csr_state.priv_virt = 0;
        data.mmu_csr_state.satp_mode = 0;
        fire_vector(0, 200);
        ev = '{kind:MEMBLOCK_VEC_CANCEL, uid:0, dynamic_epoch:0, default:'0};
        require(data.apply_vector_runtime_event(ev) == MEMBLOCK_VEC_APPLIED &&
            rm.read_task(0, item) && item.canceled && !item.committed, "ordinary cancellation was retained as commit");
        old_instance = item.instance;
        require(!rm.read_address_candidate(old_instance, candidate), "ordinary cancellation fabricated a candidate");
        release_fixture_ranges(0);
        data.retire_active_uid(0);
        data.clear_uid_dispatch_result(0);
        require(data.rollback_max_enqueued_uid(0), "software recovery did not reopen admission");
        data.get_status(0).dynamic_epoch++;
        data.get_status(0).redirect_pending = 1;
        data.get_status(0).flushed = 1;
        require(data.activate_vector_uid(0), "new epoch activation failed");
        fire_vector(0, 210);
        complete_data(0);
        data.get_status(0).rob_commit = 1;
        data.publish_commit_event(0, MEMBLOCK_COMMIT_NORMAL);
        require(rm.read_task(0, item) && item.instance.dynamic_epoch == 1 &&
            rm.read_address_candidate(item.instance, candidate) && !rm.read_address_candidate(old_instance, again),
            "reentry borrowed old epoch material or lost new candidate");
        instance = item.instance;
        rm.observe_lifecycle(VECTOR_RM_CANCEL, old_instance.table_generation, 0, 0, old_instance.rob_key);
        require(rm.read_address_candidate(instance, candidate), "late old cancel deleted new candidate");
        release_fixture_ranges(0);
        data.try_retire_vector_uid(0);
        require(rm.release_retained(instance), "reentry terminal release failed");
        rm.service_tasks();
        require(rm.audit_input_completion(), "reentry audit failed");
        `uvm_info("VEC_RM_COMMIT_CASE", "scenario=ordinary_cancel_reentry PASS; software only", UVM_NONE)

        // reset使候选立刻失效，不能在同批次借旧runtime重算。
        data.reset_all_tables(1); ctrl.reset();
        tr = install_vector(0);
        data.check_main_table_complete();
        require(data.activate_vector_uid(0), "reset scene activation failed");
        data.mmu_csr_state.priv_dmode = 3;
        data.mmu_csr_state.priv_virt = 0;
        data.mmu_csr_state.satp_mode = 0;
        fire_vector(0, 220);
        complete_data(0);
        data.get_status(0).rob_commit = 1;
        data.publish_commit_event(0, MEMBLOCK_COMMIT_NORMAL);
        require(rm.read_task(0, item) && rm.read_address_candidate(item.instance, candidate), "pre-reset candidate missing");
        instance = item.instance;
        release_fixture_ranges(0);
        data.try_retire_vector_uid(0);
        data.notify_vector_rm(VECTOR_RM_RESET);
        require(!rm.read_address_candidate(instance, candidate), "reset left old candidate readable");
        data.reset_all_tables(1); add_scalar(0); data.check_main_table_complete();
        wait_for_discovery(1, 0);
        require(rm.audit_input_completion(), "new table did not clear reset gate");
        `uvm_info("VEC_RM_COMMIT_CASE", "scenario=reset_and_table_generation PASS; software only", UVM_NONE)
        // Store原始输入/冻结上下文专项；不建立Store计划、PA或参考写入效果。
        for (int scenario = 0; scenario < 8; scenario++) begin
            data.reset_all_tables(1); ctrl.reset();
            store_form = scenario == 4 ? MEMBLOCK_VEC_FORM_WHOLE_REGISTER : MEMBLOCK_VEC_FORM_NORMAL;
            store_mode = MEMBLOCK_VEC_MODE_UNIT_STRIDE;
            case (scenario)
                1: store_mode = MEMBLOCK_VEC_MODE_STRIDED;
                2: store_mode = MEMBLOCK_VEC_MODE_INDEXED_UNORDERED;
                3, 7: store_mode = MEMBLOCK_VEC_MODE_INDEXED_ORDERED;
            endcase
            tr = install_vector(0, 1, store_form, store_mode);
            foreach (tr.vec_table.uop[i]) begin
                tr.vec_table.uop[i].src2 = MEMBLOCK_DUT_VLEN'(128'hfedcba98765432100123456789abcdef ^ i);
                tr.vec_table.uop[i].indexedSrc1 = MEMBLOCK_DUT_VLEN'(128'h00100020003000400050006000700080 + i);
            end
            data.check_main_table_complete();
            rm.service_tasks();
            require(rm.read_task(0, item) && item.kind == memblock_vector_rm::VECTOR_TASK_STORE &&
                item.input_state == memblock_rm_readonly_api::VECTOR_INPUT_READY &&
                !item.context_input.valid && !item.committed, "Store static input requires execution to become ready");
            require(data.activate_vector_uid(0), "Store input activation failed");
            data.mmu_csr_state.priv_dmode = 3;
            data.mmu_csr_state.priv_virt = 0;
            data.mmu_csr_state.satp_mode = 0;
            data.mmu_csr_state.satp_asid = 16'h1234;
            data.mmu_csr_state.hd_misalign_st_enable = 1;
            store_first_fire = 300 + scenario * 20;
            fire_vector(0, store_first_fire);
            if (scenario == 5) begin
                ev = '{kind:MEMBLOCK_VEC_STORE_REPLAY, uid:0, dynamic_epoch:0, vuopIdx:0,
                    replay_mask:1, default:'0};
                require(data.apply_vector_runtime_event(ev) == MEMBLOCK_VEC_APPLIED, "Store input replay failed");
                data.mmu_csr_state.satp_asid = 16'h5678;
                data.mmu_csr_state.hd_misalign_st_enable = 0;
                fire_vector(0, store_first_fire + 1);
            end
            if (scenario == 6) begin
                require(api.read_vector_instance_for_rm(0, data.vector_rm_table_generation, old_instance, reason) ==
                    memblock_rm_readonly_api::VECTOR_DYNAMIC_READY, "Store old identity missing");
                ev = '{kind:MEMBLOCK_VEC_CANCEL, uid:0, dynamic_epoch:0, default:'0};
                require(data.apply_vector_runtime_event(ev) == MEMBLOCK_VEC_APPLIED, "Store input cancel failed");
                release_fixture_ranges(0);
                data.retire_active_uid(0);
                data.clear_uid_dispatch_result(0);
                require(data.rollback_max_enqueued_uid(0), "Store input recovery did not reopen admission");
                data.get_status(0).dynamic_epoch++;
                data.get_status(0).redirect_pending = 1;
                data.get_status(0).flushed = 1;
                require(data.activate_vector_uid(0), "Store input reentry failed");
                data.mmu_csr_state.satp_asid = 16'h4321;
                data.mmu_csr_state.hd_misalign_st_enable = 0;
                store_first_fire += 2;
                fire_vector(0, store_first_fire);
                require(api.read_vector_context_for_rm(old_instance, context_view, reason) ==
                    memblock_rm_readonly_api::VECTOR_DYNAMIC_STALE, "Store reentry admitted old frozen context");
                require(rm.read_ready_plan(old_instance, store_plan, context_view, reason) ==
                    memblock_rm_readonly_api::VECTOR_DYNAMIC_STALE && store_plan.positions.size() == 0,
                    "Store reentry admitted an old plan instance");
            end
            // scenario0完全不服务后台，验证提交回调本身可发现/补建Store静态计划。
            if (scenario != 0) rm.service_tasks();
            require(!rm.read_task(0, item) || (!item.committed && !item.context_input.valid),
                "Store polled dynamic input before simulated commit");
            complete_data(scenario == 7);
            if (scenario == 7) begin
                ev = '{kind:MEMBLOCK_VEC_CANCEL, uid:0, dynamic_epoch:0, default:'0};
                require(data.apply_vector_runtime_event(ev) == MEMBLOCK_VEC_APPLIED, "Store own-fault cancel failed");
            end
            data.mmu_csr_state.satp_asid = 16'hffff;
            data.mmu_csr_state.hd_misalign_st_enable = 1;
            data.get_status(0).rob_commit = 1;
            data.publish_commit_event(0, scenario == 7 ? MEMBLOCK_COMMIT_FAULT : MEMBLOCK_COMMIT_NORMAL);
            require(rm.read_task(0, item) && item.committed && !item.terminal &&
                item.fault_committed == (scenario == 7) &&
                item.context_state == memblock_rm_readonly_api::VECTOR_DYNAMIC_READY &&
                item.context_input.instance == item.instance &&
                item.context_input.first_fire_sample == store_first_fire &&
                item.context_input.csr.satp_asid == (scenario == 6 ? 16'h4321 : 16'h1234) &&
                item.context_input.csr.hd_misalign_st_enable == (scenario != 6),
                "Store commit did not capture its own first-fire input before retirement");
            instance = item.instance;
            context_view = item.context_input;
            require(item.access_plan_state == memblock_vector_rm::VECTOR_PLAN_READY &&
                item.access_plan.kind == memblock_vector_rm::VECTOR_TASK_STORE &&
                item.address_state == memblock_vector_rm::VECTOR_ADDRESS_READY &&
                rm.read_address_candidate(instance, candidate) && candidate.instance == instance &&
                candidate.missing_suffix_bytes == 0 && !candidate.has_local_fault,
                "Bare Store commit did not create an independent address candidate");
            require(rm.read_ready_plan(instance, store_plan, context_view, reason) ==
                memblock_rm_readonly_api::VECTOR_DYNAMIC_READY && context_view == item.context_input,
                "Store commit did not expose the matching static plan/frozen input");
            before_store_checks = store_checker.checks;
            store_checker.check_plan(item, store_plan, item.static_input);
            checks += store_checker.checks - before_store_checks;
            require(item.static_input.cfg == tr.vec_table.static_cfg, "Store macro input changed at commit");
            foreach (tr.vec_table.uop[i])
                require(item.static_input.data_uops[i] == tr.vec_table.uop[i], "Store DATA input changed at commit");
            before_p = rm.read_progress();
            data.publish_commit_event(0, scenario == 7 ? MEMBLOCK_COMMIT_FAULT : MEMBLOCK_COMMIT_NORMAL);
            after_p = rm.read_progress();
            require(after_p.commit_count == before_p.commit_count &&
                after_p.context_ready_count == before_p.context_ready_count &&
                before_p.plan_started_count == 1 && before_p.plan_ready_count == 1 &&
                after_p.plan_started_count == 1 && after_p.plan_ready_count == 1,
                "Store replay/reentry/duplicate commit rebuilt its static plan");
            release_fixture_ranges(0);
            data.try_retire_vector_uid(0);
            require(!data.vec_runtime_table.exists(0) && rm.read_retained(instance, retained) &&
                retained.context_input == context_view && retained.instance == instance,
                "Store cleanup lost captured material or delayed runtime retirement");
            foreach (tr.vec_table.uop[i])
                require(retained.static_input.data_uops[i] == tr.vec_table.uop[i], "Store retained DATA input changed");
            if (scenario == 5) require(retained.uops[0].fire_count == 2 && retained.uops[0].replay_seq == 1 &&
                instance.dynamic_epoch == 0, "Store replay changed its execution identity");
            if (scenario == 6) require(instance.dynamic_epoch == 1 && !rm.read_retained(old_instance, retained),
                "Store cancellation/reentry reused old retained material");
            require(rm.release_retained(instance), "Store input release failed");
            require(rm.read_ready_plan(instance, store_plan, context_view, reason) ==
                memblock_rm_readonly_api::VECTOR_DYNAMIC_STALE && store_plan.positions.size() == 0 &&
                !context_view.valid, "released Store plan remained usable");
            rm.service_tasks();
            require(rm.audit_input_completion(), "Store input case left unfinished materials");
            `uvm_info("VEC_RM_STORE_INPUT_CASE", $sformatf("scenario=%0d checks=%0d PASS; software only; Store effect/compare NOT_RUN",
                scenario, checks), UVM_NONE)
        end
        data.bind_commit_observer(saved_observer);
        `uvm_info("VEC_RM_COMMIT_PASS", $sformatf("checks=%0d PASS; software lifecycle only; architecture_compare=NOT_RUN", checks), UVM_NONE)
    endtask
endclass
`endif
