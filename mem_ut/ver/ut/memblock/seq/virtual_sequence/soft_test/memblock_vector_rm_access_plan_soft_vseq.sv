`ifndef MEMBLOCK_VECTOR_RM_ACCESS_PLAN_SOFT_VSEQ__SV
`define MEMBLOCK_VECTOR_RM_ACCESS_PLAN_SOFT_VSEQ__SV

// 验收9.5.2第一部分的结构与接入；兼容后续分类/映射，不算DUT参考比较覆盖。
// 复用既有软件fixture，实际被测对象仍为env.vector_rm生产组件。
class memblock_vector_rm_access_plan_soft_vseq extends memblock_vector_rm_lifecycle_soft_vseq;
    `uvm_object_utils(memblock_vector_rm_access_plan_soft_vseq)

    function new(string name = "memblock_vector_rm_access_plan_soft_vseq");
        super.new(name);
    endfunction

    virtual task body();
        memblock_vector_rm::task_view_t item, again;
        memblock_vector_rm::progress_view_t p, saved_p;
        soft_test_vector_rm_input_catcher catcher;
        main_control_transaction tr;
        uvm_component scalar_rm;
        memblock_uid_t uid;
        longint unsigned old_generation;
        require_virtual_sqr();
        scalar_rm = uvm_top.find("uvm_test_top.env.rm");
        require(scalar_rm != null && scalar_rm.get_type_name() == "memblock_rm_static_fixture",
                "artificial tables require the existing isolated scalar fixture testcase");
        require($cast(rm, uvm_top.find("uvm_test_top.env.vector_rm")), "production vector RM missing");
        seq_csr_common::init();
        data = common_data_transaction::get();
        fixture = soft_test_vector_static_sequence::type_id::create("plan_fixture");
        issue_fixture = soft_test_vector_issue_sequence::type_id::create("plan_issue_fixture");
        issue_fixture.ensure_dispatch_runtime_helpers();
        issue_fixture.scheduler = memblock_vector_issue_scheduler::type_id::create("plan_scheduler");
        ctrl = lsq_ctrl_model::get();

        // 七种Load、五种Store及标量都纳入；计划不得等动态实例/首发才启动。
        data.reset_all_tables(13);
        uid = 0;
        for (int store = 0; store <= 1; store++) begin
            for (int form = int'(MEMBLOCK_VEC_FORM_NORMAL); form <= int'(MEMBLOCK_VEC_FORM_FOF); form++) begin
                if (store && form inside {int'(MEMBLOCK_VEC_FORM_MASK_LOAD), int'(MEMBLOCK_VEC_FORM_FOF)}) continue;
                for (int mode = 0; mode < 4; mode++) begin
                    if (form != int'(MEMBLOCK_VEC_FORM_NORMAL) && mode != 0) continue;
                    tr = add_vector(uid++, store, memblock_vec_form_e'(form), memblock_vec_mode_e'(mode));
                end
            end
        end
        add_scalar(uid++);
        #2ns;
        p = rm.read_progress();
        require(p.plan_started_count == 0 && !rm.read_task(0, item),
                "unpublished table started a plan");
        data.check_main_table_complete();
        wait_for_discovery(13, 12);
        p = rm.read_progress();
        require(p.plan_started_count == 12 && p.plan_pending_count == 0 &&
                p.context_ready_count == 0 && p.bound_count == 0, "plan startup depended on execution context");
        for (int i = 0; i < 12; i++) begin
            require(rm.read_task(i, item), "matrix task missing");
            require(item.access_plan_state == memblock_vector_rm::VECTOR_PLAN_READY &&
                    !item.access_plan_queued && item.access_plan_reason != "", "complete plan was not published READY");
            require(item.access_plan.uid == i && item.access_plan.table_generation == p.table_generation &&
                    item.access_plan.form == item.static_input.cfg.v_form &&
                    item.access_plan.mode == item.static_input.cfg.v_mode &&
                    item.access_plan.input_vl == item.static_input.cfg.vl &&
                    item.access_plan.data_uop_num == item.static_input.data_uop_num &&
                    item.access_plan.lsq_flow_reservation == item.static_input.lsq_flow_reservation &&
                    item.access_plan.fof == (item.static_input.cfg.v_form == MEMBLOCK_VEC_FORM_FOF) &&
                    item.access_plan.ordered == (item.static_input.cfg.v_mode == MEMBLOCK_VEC_MODE_INDEXED_ORDERED),
                    "plan header changed published static input");
            require(item.access_plan.positions.size() > 0 && !item.instance.valid &&
                    item.access_plan.positions[0].va_valid && item.access_plan.kind == item.kind &&
                    item.access_plan.positions[0].result_valid == (item.kind == memblock_vector_rm::VECTOR_TASK_LOAD) &&
                    item.access_plan.positions[0].write_data_valid == (item.kind == memblock_vector_rm::VECTOR_TASK_STORE),
                    "planning skipped classification or address mapping");
            require(!data.get_status(i).terminal_done && !data.get_status(i).pass &&
                    !data.vec_runtime_table.exists(i), "plan startup changed framework execution state");
        end
        require(!rm.read_task(12, item), "scalar entered vector planning");

        // read_task只给值；调用方造一个位置并修改头部不能污染RM或原主表。
        require(rm.read_task(0, item), "copy test task missing");
        item.access_plan.uid = 999;
        item.access_plan.positions = new[1];
        item.access_plan.positions[0].vaddr = '1;
        item.access_plan.positions[0].va_valid = 1;
        require(rm.read_task(0, again) && again.access_plan.uid == 0 &&
                again.access_plan.positions.size() == 8 && again.access_plan.positions[0].va_valid &&
                data.get_main_transaction(0).uid == 0,
                "plan query returned writable internal storage");
        saved_p = rm.read_progress();
        #3ns;
        p = rm.read_progress();
        require(p.plan_started_count == saved_p.plan_started_count && p.plan_pending_count == 0,
                "unchanged READY plans were repeatedly queued");

        // 保持原有64项批次边界，UID0不执行也不阻塞UID131。
        data.reset_all_tables(132);
        for (int i = 0; i < 132; i++) tr = add_vector(i);
        data.check_main_table_complete();
        rm.service_tasks();
        p = rm.read_progress();
        require(p.next_uid == 64 && p.plan_started_count == 64 && p.plan_pending_count == 0,
                "first plan batch exceeded or missed 64 tasks");
        rm.service_tasks();
        p = rm.read_progress();
        require(p.plan_started_count == 128, "second plan batch not independent");
        wait_for_discovery(132, 132);
        require(rm.read_task(131, item) && item.access_plan_state == memblock_vector_rm::VECTOR_PLAN_READY &&
                !data.get_status(0).terminal_done, "later UID planning waited for earlier completion");

        // 已发布坏输入保留ERROR，不制造零访问READY，也不阻塞下一UID。
        data.reset_all_tables(2);
        tr = add_vector(0);
        tr.vec_table = null;
        tr = add_vector(1);
        data.check_main_table_complete();
        catcher = new("VEC_RM_INPUT", "published vector table is missing uid=0");
        uvm_report_cb::add(null, catcher);
        rm.service_tasks();
        uvm_report_cb::delete(null, catcher);
        require(catcher.caught_count == 1 && rm.read_task(0, item) &&
                item.access_plan_state == memblock_vector_rm::VECTOR_PLAN_ERROR &&
                !item.access_plan_queued && item.access_plan.positions.size() == 0 &&
                rm.read_task(1, again) && again.access_plan_state == memblock_vector_rm::VECTOR_PLAN_READY,
                "bad input became a valid plan or blocked the next UID");

        // retire早于轮询时仍可启动；显式消费后清计划，不重建已释放材料。
        for (int release_first = 0; release_first <= 1; release_first++) begin
            data.reset_all_tables(1); ctrl.reset();
            tr = install_vector(0);
            data.check_main_table_complete();
            require(data.activate_vector_uid(0), "early retirement activation failed");
            data.mmu_csr_state.priv_dmode = 3;
            data.mmu_csr_state.priv_virt = 0;
            data.mmu_csr_state.satp_mode = 0;
            fire_vector(0, 600 + release_first);
            finish_fixture(0);
            saved_p = rm.read_progress();
            require(rm.read_task(0, item) && item.terminal && item.committed &&
                    item.access_plan_state == memblock_vector_rm::VECTOR_PLAN_READY &&
                    saved_p.plan_started_count == 1 && saved_p.plan_ready_count == 1,
                    "commit did not synchronously publish the retained static plan");
            if (release_first) require(rm.release_retained(item.instance), "early release failed");
            rm.service_tasks();
            require(rm.read_task(0, again) && !again.access_plan_queued &&
                    again.access_plan_state == (release_first ? memblock_vector_rm::VECTOR_PLAN_RELEASED :
                                                                memblock_vector_rm::VECTOR_PLAN_READY),
                    "retained plan was lost or released plan restarted");
            if (!release_first) require(rm.release_retained(again.instance), "release after plan startup failed");
            require(rm.read_task(0, again) && again.access_plan_state == memblock_vector_rm::VECTOR_PLAN_RELEASED &&
                    again.access_plan.positions.size() == 0, "released plan kept semantic storage");
            rm.service_tasks();
            p = rm.read_progress();
            require(p.plan_started_count == saved_p.plan_started_count &&
                    p.plan_ready_count == saved_p.plan_ready_count,
                    "service or release rebuilt an already published plan");
        end

        // 同UID新表不继承旧计划；未发布表清空队列/计数，纯标量结束不留人工任务。
        p = rm.read_progress();
        old_generation = p.table_generation;
        data.reset_all_tables(1);
        tr = add_vector(0, 0, MEMBLOCK_VEC_FORM_FOF);
        data.check_main_table_complete();
        wait_for_discovery(1, 1);
        require(rm.read_task(0, item) && item.access_plan.table_generation > old_generation &&
                item.access_plan.fof && item.access_plan_state == memblock_vector_rm::VECTOR_PLAN_READY,
                "same UID reused the previous table plan");
        data.reset_all_tables(1);
        #2ns;
        p = rm.read_progress();
        require(p.plan_started_count == 0 && p.plan_pending_count == 0 && !rm.read_task(0, item),
                "table reset left an old plan or queue entry");
        add_scalar(0);
        data.check_main_table_complete();
        wait_for_discovery(1, 0);
        p = rm.read_progress();
        require(p.plan_started_count == 0, "scalar-only table started a Load plan");
        `uvm_info("VEC_RM_PLAN_TEST", $sformatf("part1 checks=%0d PASS; address/data checking NOT_RUN", checks), UVM_LOW)
    endtask
endclass

`endif
