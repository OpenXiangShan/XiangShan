`ifndef MEMBLOCK_VECTOR_RM_CONTEXT_SOFT_VSEQ__SV
`define MEMBLOCK_VECTOR_RM_CONTEXT_SOFT_VSEQ__SV

// 抽象职责：直接验证生产vector_rm的实例绑定/上下文准备；人工fire仅为软件输入，不驱动DUT。
// 复用发现专项的建表及断言helper，使用相同的标量软件fixture隔离，不修改标量生产逻辑。
class memblock_vector_rm_context_soft_vseq extends memblock_vector_rm_discovery_soft_vseq;
    `uvm_object_utils(memblock_vector_rm_context_soft_vseq)
    soft_test_vector_issue_sequence issue_fixture;
    memblock_rm_readonly_api api;
    lsq_ctrl_model ctrl;

    function new(string name = "memblock_vector_rm_context_soft_vseq");
        super.new(name);
    endfunction

    // 抽象职责：只在软件fixture补齐建表期身份；真实激活仍由公共activate入口完成。
    function main_control_transaction install_vector(
        input memblock_uid_t uid,
        input bit store = 0,
        input memblock_vec_form_e form = MEMBLOCK_VEC_FORM_NORMAL,
        input memblock_vec_mode_e mode = MEMBLOCK_VEC_MODE_UNIT_STRIDE
    );
        main_control_transaction tr;
        tr = add_vector(uid, store, form, mode);
        tr.robIdx_flag = 1;
        tr.robIdx_value = uid;
        void'(data.init_vector_status_for_uid(uid));
        return tr;
    endfunction

    // 抽象职责：等待真实后台完成指定阶段，不能由测试代替生产prepare函数。
    task wait_for_context(input memblock_uid_t uid,
        input memblock_rm_readonly_api::vector_dynamic_result_e state);
        memblock_vector_rm::task_view_t item;
        repeat (16) begin
            #1ns;
            if (rm.read_task(uid, item) && item.table_generation == data.vector_rm_table_generation &&
                item.input_state == memblock_rm_readonly_api::VECTOR_INPUT_READY && item.context_state == state)
                return;
        end
        `uvm_fatal("VEC_RM_CONTEXT_TEST", $sformatf("context preparation timeout uid=%0d state=%0d", uid, state))
    endtask

    // 抽象职责：人工选择本宏DATA0，通过正式资格/发送保留/fire入口准备上下文；不驱动DUT。
    function void fire_vector(input memblock_uid_t uid, input longint unsigned sample);
        memblock_vec_issue_item_t item;
        if (!data.vec_runtime_table[uid].initial_route_done) begin
            foreach (data.vec_runtime_table[uid].uop[i]) begin
                ctrl.commit_vector_launch(uid, i, ctrl.lq_enq_ptr, ctrl.sq_enq_ptr);
                data.sample_vector_allocation(uid, data.get_status(uid).dynamic_epoch, i, 1, 1);
                require(data.route_vector_member(uid, data.get_status(uid).dynamic_epoch, i),
                        "software member routing failed");
            end
        end
        item = '{kind:MEMBLOCK_VEC_ISSUE_DATA, default:'0};
        item.uid = uid;
        item.dynamic_epoch = data.get_status(uid).dynamic_epoch;
        item.replay_seq = data.vec_runtime_table[uid].uop[0].replay_seq;
        for (int unsigned lane = 0; lane < 2; lane++) begin
            if (!issue_fixture.scheduler.eligible(item, lane)) continue;
            require(data.reserve_vector_issue(item, lane, ctrl.lq_deq_ptr, 1),
                    "software target could not reserve an eligible lane");
            issue_fixture.accept_item(item, lane, sample);
            return;
        end
        require(0, "software target DATA0 has no eligible lane");
    endfunction

    function void expect_instance_error(input memblock_uid_t uid, input string message);
        soft_test_vector_rm_input_catcher catcher;
        memblock_rm_readonly_api::vector_instance_view_t view;
        memblock_rm_readonly_api::vector_dynamic_result_e result;
        string reason;
        catcher = new("VEC_RM_CONTEXT", message);
        uvm_report_cb::add(null, catcher);
        result = api.read_vector_instance_for_rm(uid, data.vector_rm_table_generation, view, reason);
        uvm_report_cb::delete(null, catcher);
        require(catcher.caught_count == 1 && result == memblock_rm_readonly_api::VECTOR_DYNAMIC_ERROR &&
                reason == message && view == '0, "instance input error was not precisely classified");
    endfunction

    // 抽象职责：同步负例只捕获精确的一次预期报告，不能压制后台/标量的其它错误。
    function void expect_context_error(
        input memblock_rm_readonly_api::vector_instance_view_t instance,
        input string message
    );
        soft_test_vector_rm_input_catcher catcher;
        memblock_rm_readonly_api::vector_context_view_t view;
        memblock_rm_readonly_api::vector_dynamic_result_e result;
        string reason;
        catcher = new("VEC_RM_CONTEXT", message);
        uvm_report_cb::add(null, catcher);
        result = api.read_vector_context_for_rm(instance, view, reason);
        uvm_report_cb::delete(null, catcher);
        require(catcher.caught_count == 1 && result == memblock_rm_readonly_api::VECTOR_DYNAMIC_ERROR &&
                reason == message && view == '0, "dynamic input error was not precisely classified");
    endfunction

    virtual task body();
        memblock_vector_rm::task_view_t item, saved;
        memblock_vector_rm::progress_view_t progress, before_progress;
        memblock_rm_readonly_api::vector_instance_view_t instance, old_instance;
        memblock_rm_readonly_api::vector_context_view_t view;
        memblock_rm_readonly_api::vector_dynamic_result_e result;
        memblock_rm_readonly_api::vector_csr_view_t expected_csr;
        memblock_vector_access_context ctx;
        common_data_transaction saved_owner;
        main_control_transaction tr;
        mmu_csr_runtime_state csr, saved_csr;
        pma_pmp_uid_context_t first_permission;
        status_transaction saved_status;
        memblock_vector_runtime saved_runtime;
        uvm_component scalar_rm;
        soft_test_vector_rm_input_catcher catcher;
        string reason;
        int unsigned matrix_cases, mode_number;
        bit [63:0] context_key;
        longint unsigned pmp_generation, pma_generation, next_access_seq;
        int unsigned permission_records;
        require_virtual_sqr();
        scalar_rm = uvm_top.find("uvm_test_top.env.rm");
        require(scalar_rm != null && scalar_rm.get_type_name() == "memblock_rm_static_fixture",
                "use soft_test_tc_vector_rm_discovery for this software-only fixture");
        require($cast(rm, uvm_top.find("uvm_test_top.env.vector_rm")), "real vector RM is missing");
        seq_csr_common::init();
        data = common_data_transaction::get();
        api = memblock_rm_readonly_api::get();
        fixture = soft_test_vector_static_sequence::type_id::create("static_fixture");
        issue_fixture = soft_test_vector_issue_sequence::type_id::create("issue_fixture");
        issue_fixture.ensure_dispatch_runtime_helpers();
        issue_fixture.scheduler = memblock_vector_issue_scheduler::type_id::create("context_scheduler");
        ctrl = lsq_ctrl_model::get();

        saved_owner = common_data_transaction::m_inst;
        common_data_transaction::m_inst = null;
        result = api.read_vector_instance_for_rm(0, 0, instance, reason);
        require(result == memblock_rm_readonly_api::VECTOR_DYNAMIC_WAIT && instance == '0 &&
                common_data_transaction::m_inst == null, "instance query created a missing owner");
        common_data_transaction::m_inst = saved_owner;

        // 先准备静态输入，再分别观察未激活、已激活未首发和首发后；UID0不阻塞UID1。
        data.reset_all_tables(2); ctrl.reset();
        tr = install_vector(0, 0, MEMBLOCK_VEC_FORM_NORMAL, MEMBLOCK_VEC_MODE_INDEXED_ORDERED);
        tr = install_vector(1, 1);
        data.check_main_table_complete();
        wait_for_discovery(2, 2);
        require(rm.read_task(0, item) && !item.instance.valid &&
                item.context_state == memblock_rm_readonly_api::VECTOR_DYNAMIC_WAIT &&
                data.vec_runtime_table.num() == 0 && data.vector_access_context_by_instance.num() == 0,
                "static preparation activated a runtime or fabricated context");
        require(data.activate_vector_uid(1), "software activation failed");
        #2ns;
        require(rm.read_task(1, item) && item.instance.valid && item.instance.rob_key.flag &&
                item.instance.rob_key.value == 1 && item.context_state == memblock_rm_readonly_api::VECTOR_DYNAMIC_WAIT &&
                item.context_reason == "waiting for first DATA fire context", "activation did not bind before fire");
        // LSQ仍按宏序准入；先让UID0入队但不接受其DATA，再接受UID1。
        require(data.activate_vector_uid(0), "older software activation failed");
        issue_fixture.route_members(0);
        fire_vector(1, 10);
        wait_for_context(1, memblock_rm_readonly_api::VECTOR_DYNAMIC_READY);
        require(rm.read_task(0, item) && item.instance.valid &&
                item.context_state == memblock_rm_readonly_api::VECTOR_DYNAMIC_WAIT &&
                !item.context_input.valid, "unfired UID0 unexpectedly acquired a context");
        progress = rm.read_progress();
        require(progress.bound_count == 2 && progress.context_ready_count == 1 &&
                progress.context_pending_count == 1, "waiting UID0 blocked UID1 context preparation");

        // Load七类/Store五类均走同一输入服务；四种翻译路径只验证配置传递，不声称翻译已计算。
        matrix_cases = 0;
        for (int store = 0; store <= 1; store++) begin
            for (int form = int'(MEMBLOCK_VEC_FORM_NORMAL); form <= int'(MEMBLOCK_VEC_FORM_FOF); form++) begin
                if (store && form inside {int'(MEMBLOCK_VEC_FORM_MASK_LOAD), int'(MEMBLOCK_VEC_FORM_FOF)}) continue;
                for (int mode = 0; mode < 4; mode++) begin
                    if (form != int'(MEMBLOCK_VEC_FORM_NORMAL) && mode != 0) continue;
                    data.reset_all_tables(1); ctrl.reset();
                    tr = install_vector(0, store, memblock_vec_form_e'(form), memblock_vec_mode_e'(mode));
                    data.check_main_table_complete();
                    require(data.activate_vector_uid(0), "matrix activation failed");
                    mode_number = matrix_cases % 4;
                    csr = data.mmu_csr_state;
                    csr.satp_mode = 8; csr.satp_asid = 7; csr.satp_ppn = 44'h12345;
                    csr.vsatp_mode = mode_number == 2 ? 0 : 8;
                    csr.vsatp_asid = 9; csr.vsatp_ppn = 44'h23456;
                    csr.hgatp_mode = mode_number == 1 ? 0 : 8;
                    csr.hgatp_vmid = 11; csr.hgatp_ppn = 44'h34567;
                    csr.priv_virt = mode_number != 0; csr.priv_spvp = 1;
                    csr.priv_imode = 3; csr.priv_dmode = 1;
                    csr.priv_mxr = 1; csr.priv_sum = 0; csr.priv_vmxr = 0; csr.priv_vsum = 1;
                    csr.m_pbmt_en = 1; csr.h_pbmt_en = 0;
                    csr.hd_misalign_ld_enable = 0; csr.hd_misalign_st_enable = 1;
                    csr.priv_debug = 0; csr.update_seq = 21;
                    expected_csr = '{satp_mode:8, satp_asid:7, satp_ppn:44'h12345,
                        vsatp_mode:(mode_number == 2 ? 0 : 8), vsatp_asid:9, vsatp_ppn:44'h23456,
                        hgatp_mode:(mode_number == 1 ? 0 : 8), hgatp_vmid:11, hgatp_ppn:44'h34567,
                        priv_virt:(mode_number != 0), priv_spvp:1, priv_imode:3, priv_dmode:1,
                        priv_mxr:1, priv_sum:0, priv_vmxr:0, priv_vsum:1, m_pbmt_en:1, h_pbmt_en:0,
                        hd_misalign_ld_enable:0, hd_misalign_st_enable:1, priv_debug:0, update_seq:21,
                        pmm_mseccfg:csr.pmm_mseccfg, pmm_menvcfg:csr.pmm_menvcfg,
                        pmm_henvcfg:csr.pmm_henvcfg, pmm_hstatus:csr.pmm_hstatus,
                        pmm_senvcfg:csr.pmm_senvcfg};
                    fire_vector(0, 100 + matrix_cases * 10);
                    first_permission = data.vector_access_context_by_instance[{32'd0, 32'd0}].permission_context;
                    if (seq_csr_common::get_pma_pmp_model_en()) begin
                        data.pma_pmp_model.apply_csr_write(12'h3b0, 64'h24000000, 500);
                        data.pma_pmp_model.apply_csr_write(12'h7c8, 64'h24000000, 501);
                        require(data.pma_pmp_model.pmp_generation > first_permission.pmp_generation &&
                                data.pma_pmp_model.pma_generation > first_permission.pma_generation,
                                "software permission update did not create distinguishable history");
                    end
                    pmp_generation = data.pma_pmp_model.pmp_generation;
                    pma_generation = data.pma_pmp_model.pma_generation;
                    next_access_seq = data.pma_pmp_model.next_access_seq;
                    permission_records = data.pma_pmp_model.uid_context_by_access_key.num();
                    // 软件故意改live镜像，验证RM查询首发历史而不是最新配置；不是并发CSR DUT验收。
                    csr.satp_asid = 99; csr.vsatp_asid = 98; csr.hgatp_vmid = 97; csr.update_seq = 22;
                    wait_for_context(0, memblock_rm_readonly_api::VECTOR_DYNAMIC_READY);
                    require(rm.read_task(0, item) && item.context_input.valid &&
                            item.context_input.csr == expected_csr && item.context_input.s2xlate == mode_number &&
                            item.context_input.first_fire_sample == 100 + matrix_cases * 10 &&
                            item.context_input.instance == item.instance, "matrix context lost fields or read latest CSR");
                    require(item.context_input.permission_model_enabled == seq_csr_common::get_pma_pmp_model_en(),
                            "permission model policy was not recorded");
                    if (seq_csr_common::get_pma_pmp_model_en())
                        require(item.context_input.permission == first_permission && item.context_input.permission.valid &&
                                item.context_input.permission.uid == 0 &&
                                item.context_input.permission.dynamic_epoch == 0 &&
                                item.context_input.permission.csr_update_seq == 21,
                                "permission context did not match frozen CSR/instance");
                    require(data.pma_pmp_model.pmp_generation == pmp_generation &&
                            data.pma_pmp_model.pma_generation == pma_generation &&
                            data.pma_pmp_model.next_access_seq == next_access_seq &&
                            data.pma_pmp_model.uid_context_by_access_key.num() == permission_records,
                            "readonly query created permission context or advanced history");
                    require(data.tlb_entry_by_key.num() == 0 && data.uid_tlb_record_by_uid.num() == 0,
                            "context preparation created a page mapping or scalar TLB record");
                    matrix_cases++;
                end
            end
        end
        require(matrix_cases == 12, "all supported Load/Store forms were not covered");

        // 当前保留最后一组已READY记录。修改返回副本不得污染RM/框架，查询不产生新权限版本。
        require(rm.read_task(0, saved), "saved task is missing");
        item = saved; item.instance.rob_key.flag = !item.instance.rob_key.flag;
        item.context_input.csr.satp_asid = 123;
        item.context_input.permission.pmp_generation++;
        require(rm.read_task(0, item) && item.context_input == saved.context_input && item.instance == saved.instance,
                "caller mutated RM-owned dynamic input");
        require(api.read_vector_context_for_rm(saved.instance, view, reason) == memblock_rm_readonly_api::VECTOR_DYNAMIC_READY &&
                view == saved.context_input, "query changed stored context or returned a different value");
        before_progress = rm.read_progress();
        #3ns;
        progress = rm.read_progress();
        require(progress == before_progress, "READY task was prepared/counted repeatedly");

        // 同一UID/epoch只翻转ROB flag，必须识别为错误而非同一个ROB。
        data.vec_runtime_table[0].rob_key.flag = !data.vec_runtime_table[0].rob_key.flag;
        expect_context_error(saved.instance, "vector runtime/status/ROB identity mismatch uid=0 epoch=0");
        data.vec_runtime_table[0].rob_key = saved.instance.rob_key;
        context_key = {saved.instance.uid, saved.instance.dynamic_epoch};
        ctx = data.vector_access_context_by_instance[context_key];
        ctx.rob_key.flag = !ctx.rob_key.flag;
        expect_context_error(saved.instance, "vector context identity/sample mismatch uid=0 epoch=0");
        ctx.rob_key = saved.instance.rob_key;
        saved_csr = ctx.csr_snapshot;
        ctx.csr_snapshot = null;
        expect_context_error(saved.instance, "vector context/CSR snapshot is missing uid=0 epoch=0");
        ctx.csr_snapshot = saved_csr;
        ctx.s2xlate = 0;
        expect_context_error(saved.instance, "vector translation context mismatch uid=0 epoch=0");
        ctx.s2xlate = saved.context_input.s2xlate;
        if (seq_csr_common::get_pma_pmp_model_en()) begin
            ctx.permission_context.dynamic_epoch++;
            expect_context_error(saved.instance, "vector permission context mismatch uid=0 epoch=0");
            ctx.permission_context.dynamic_epoch--;
        end
        ctx.active = 0;
        result = api.read_vector_context_for_rm(saved.instance, view, reason);
        require(result == memblock_rm_readonly_api::VECTOR_DYNAMIC_STALE && view == '0,
                "closed historical context was treated as current");
        ctx.active = 1;
        data.get_status(0).dynamic_epoch++;
        result = api.read_vector_context_for_rm(saved.instance, view, reason);
        require(result == memblock_rm_readonly_api::VECTOR_DYNAMIC_STALE && view == '0,
                "old epoch was rebound to current status");
        saved_runtime = data.vec_runtime_table[0];
        data.vec_runtime_table.delete(0);
        result = api.read_vector_context_for_rm(saved.instance, view, reason);
        require(result == memblock_rm_readonly_api::VECTOR_DYNAMIC_STALE && view == '0,
                "old epoch with removed runtime was misclassified as WAIT/ERROR");
        data.vec_runtime_table[0] = null;
        result = api.read_vector_context_for_rm(saved.instance, view, reason);
        require(result == memblock_rm_readonly_api::VECTOR_DYNAMIC_STALE && view == '0,
                "old epoch with null runtime was misclassified as ERROR");
        data.vec_runtime_table[0] = saved_runtime;
        data.get_status(0).dynamic_epoch--;
        instance = saved.instance;
        instance.dynamic_epoch++;
        expect_context_error(instance, "bound vector epoch is ahead of status uid=0 epoch=1");
        data.vec_runtime_table[0].canceled = 1;
        result = api.read_vector_context_for_rm(saved.instance, view, reason);
        require(result == memblock_rm_readonly_api::VECTOR_DYNAMIC_STALE, "canceled instance was treated as current");
        old_instance = saved.instance;

        // 不经过redirect，首次激活即使用非零epoch，验证本部分不假定epoch恒为0。
        data.reset_all_tables(1); ctrl.reset();
        tr = install_vector(0);
        data.get_status(0).dynamic_epoch = 7;
        data.check_main_table_complete();
        require(data.activate_vector_uid(0), "nonzero epoch activation failed");
        fire_vector(0, 290);
        wait_for_context(0, memblock_rm_readonly_api::VECTOR_DYNAMIC_READY);
        require(rm.read_task(0, item) && item.instance.dynamic_epoch == 7 &&
                item.context_input.instance.dynamic_epoch == 7 &&
                (!seq_csr_common::get_pma_pmp_model_en() || item.context_input.permission.dynamic_epoch == 7),
                "nonzero epoch was lost in dynamic views");
        saved_status = data.status_by_uid[0];
        data.status_by_uid[0] = null;
        expect_instance_error(0, "published vector main/status entry is missing uid=0");
        data.status_by_uid[0] = saved_status;
        saved_runtime = data.vec_runtime_table[0];
        data.vec_runtime_table[0] = null;
        expect_instance_error(0, "vector runtime entry is null uid=0");
        data.vec_runtime_table.delete(0);
        expect_instance_error(0, "vector runtime unavailable after activation or retirement uid=0");
        data.vec_runtime_table[0] = saved_runtime;

        // 缺已首发材料必须在后台留ERROR，不伪装WAIT，也不妨碍下一UID绑定。
        data.reset_all_tables(2); ctrl.reset();
        tr = install_vector(0); tr = install_vector(1);
        data.check_main_table_complete();
        require(data.activate_vector_uid(0) && data.activate_vector_uid(1), "negative scene activation failed");
        fire_vector(0, 300);
        data.vector_access_context_by_instance.delete({32'd0, 32'd0});
        catcher = new("VEC_RM_CONTEXT", "issued vector context is missing uid=0 epoch=0");
        uvm_report_cb::add(null, catcher);
        rm.service_tasks();
        uvm_report_cb::delete(null, catcher);
        require(catcher.caught_count == 1 && rm.read_task(0, item) &&
                item.context_state == memblock_rm_readonly_api::VECTOR_DYNAMIC_ERROR, "missing context did not fail");
        require(rm.read_task(1, item) && item.instance.valid &&
                item.context_state == memblock_rm_readonly_api::VECTOR_DYNAMIC_WAIT,
                "input error blocked next UID binding");
        before_progress = rm.read_progress();
        #2ns;
        progress = rm.read_progress();
        require(progress == before_progress && progress.context_error_count == 1, "ERROR retried or was not counted");
        result = api.read_vector_context_for_rm(old_instance, view, reason);
        require(result == memblock_rm_readonly_api::VECTOR_DYNAMIC_STALE && view == '0,
                "old main table generation matched a rebuilt UID");

        // 132项跨越64项预算，混合已绑定未首发/未激活/已首发任务；不全表反复扫描。
        data.reset_all_tables(132); ctrl.reset();
        for (memblock_uid_t uid = 0; uid < 132; uid++)
            tr = install_vector(uid, uid == 1, MEMBLOCK_VEC_FORM_NORMAL,
                                uid == 0 ? MEMBLOCK_VEC_MODE_INDEXED_ORDERED : MEMBLOCK_VEC_MODE_UNIT_STRIDE);
        data.check_main_table_complete();
        for (memblock_uid_t uid = 0; uid <= 64; uid++)
            require(data.activate_vector_uid(uid), "budget scene activation failed");
        require(data.activate_vector_uid(131), "late UID activation failed");
        issue_fixture.route_members(0);
        fire_vector(1, 400);
        rm.service_tasks();
        progress = rm.read_progress();
        require(progress.next_uid == 64 && progress.bound_count == 64 && progress.context_ready_count == 1 &&
                progress.context_pending_count == 63, "dynamic service exceeded first 64-item budget");
        rm.service_tasks();
        progress = rm.read_progress();
        require(progress.next_uid == 128 && progress.bound_count == 65 && progress.context_pending_count == 127,
                "dynamic WAIT queue did not rotate with a fixed attempt budget");
        repeat (8) #1ns;
        require(rm.read_task(131, item) && item.instance.valid &&
                item.context_state == memblock_rm_readonly_api::VECTOR_DYNAMIC_WAIT,
                "waiting earlier UIDs blocked late UID binding");
        fire_vector(0, 410);
        wait_for_context(0, memblock_rm_readonly_api::VECTOR_DYNAMIC_READY);
        progress = rm.read_progress();
        require(progress.bound_count == 66 && progress.context_ready_count == 2 && progress.context_pending_count == 130,
                "WAIT recovery duplicated bindings or failed to become READY");

        data.reset_all_tables(1);
        #2ns;
        progress = rm.read_progress();
        require(progress.bound_count == 0 && progress.context_ready_count == 0 &&
                progress.context_pending_count == 0 && !rm.read_task(0, item), "table rebuild retained dynamic tasks");
        `uvm_info("VEC_RM_CONTEXT_PASS", $sformatf("checks=%0d matrix=%0d permission_model=%0d; software only, prediction/check NOT_RUN",
            checks, matrix_cases, seq_csr_common::get_pma_pmp_model_en()), UVM_LOW)
    endtask
endclass
`endif
