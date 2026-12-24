`ifndef MEMBLOCK_VECTOR_RM_STORE_PLAN_SOFT_VSEQ__SV
`define MEMBLOCK_VECTOR_RM_STORE_PLAN_SOFT_VSEQ__SV

// 仅在同步软件负例中捕获一条精确配置fatal，其余报告仍正常抛出。
class soft_vector_stride_cfg_catcher extends uvm_report_catcher;
    string expected_message;
    int unsigned caught_count;
    function new(input string message);
        super.new("stride_cfg_catcher");
        expected_message = message;
    endfunction
    virtual function action_e catch();
        if (get_severity() == UVM_FATAL && get_id() == "VEC_CFG" &&
            get_message() == expected_message && caught_count == 0) begin
            caught_count++;
            return CAUGHT;
        end
        return THROW;
    endfunction
endclass

// 人工静态输入验证Store计划边界；真实RTL覆盖由stage_vseq单独提供。
class memblock_vector_rm_store_plan_soft_vseq extends memblock_vector_rm_positions_soft_vseq;
    `uvm_object_utils(memblock_vector_rm_store_plan_soft_vseq)
    memblock_vector_rm_store_plan_checker oracle;

    function new(string name = "memblock_vector_rm_store_plan_soft_vseq"); super.new(name); endfunction

    // 无等待点，检查后立即恢复原公共配置，不影响后台RM或后面的计划专项。
    function void check_stride_config(input string label, input memblock_vector_gen_cfg_t cfg,
        input string expected_error = "");
        memblock_vector_gen_cfg_t saved = seq_csr_common::get_vector_gen_cfg();
        soft_vector_stride_cfg_catcher catcher;
        if (expected_error != "") begin
            catcher = new(expected_error);
            uvm_report_cb::add(null, catcher);
        end
        seq_csr_common::vector_gen_cfg = cfg;
        seq_csr_common::check_vector_gen_cfg();
        seq_csr_common::vector_gen_cfg = saved;
        if (catcher != null) begin
            uvm_report_cb::delete(null, catcher);
            require(catcher.caught_count == 1, {label, ": expected exact config rejection missing"});
        end else require(1, {label, ": legal config accepted"});
        cases++;
        `uvm_info("VEC_RM_STORE_PLAN_CASE", $sformatf("case=%s PASS; software_only=1", label), UVM_NONE)
    endfunction

    function void check_stride_configs();
        memblock_vector_gen_cfg_t cfg;
        string direction;
        for (int store = 0; store <= 1; store++) begin
            cfg = seq_csr_common::get_vector_gen_cfg();
            cfg.op_class_vec_load_wt = !store;
            cfg.op_class_vec_store_wt = store;
            cfg.vec_form_normal_wt = 1;
            cfg.vec_form_whole_register_wt = 0;
            cfg.vec_form_mask_load_wt = 0;
            cfg.vec_form_fof_wt = 0;
            cfg.vec_mode_strided_wt = 1;
            cfg.vec_mode_unit_stride_wt = 0;
            cfg.vec_mode_indexed_ordered_wt = 0;
            cfg.vec_mode_indexed_unordered_wt = 0;
            cfg.vec_stride_zero_wt = 1;
            cfg.vec_stride_pos_wt = 0;
            cfg.vec_stride_neg_wt = 0;
            cfg.vec_stride_aligned_wt = 0;
            cfg.vec_stride_unaligned_wt = 0;
            direction = store ? "store" : "load";
            check_stride_config({direction, "_zero_only_no_alignment"}, cfg);
            cfg.vec_stride_zero_wt = 0;
            check_stride_config({direction, "_all_sign_zero_rejected"}, cfg,
                "stride zero/positive/negative weights are all zero");
            cfg.vec_stride_zero_wt = 1;
            cfg.vec_stride_pos_wt = 1;
            check_stride_config({direction, "_mixed_no_alignment_rejected"}, cfg,
                "nonzero stride alignment weights are all zero");
            cfg.vec_stride_aligned_wt = 1;
            check_stride_config({direction, "_mixed_valid"}, cfg);
            cfg.vec_stride_zero_wt = 0;
            check_stride_config({direction, "_positive_valid"}, cfg);
            cfg.vec_stride_pos_wt = 0;
            cfg.vec_stride_neg_wt = 1;
            check_stride_config({direction, "_negative_valid"}, cfg);
        end
    endfunction

    function main_control_transaction make_store(input memblock_vec_mode_e mode = MEMBLOCK_VEC_MODE_UNIT_STRIDE,
        input int sew = 2, eew = 2, lmul = 1, vl = 6, input bit whole = 0, input int nf = 0);
        main_control_transaction tr;
        tr = make_load(whole ? MEMBLOCK_VEC_FORM_WHOLE_REGISTER : MEMBLOCK_VEC_FORM_NORMAL,
            mode, sew, eew, lmul, vl, nf);
        memblock_vector_static_builder::set_direction(tr, 0);
        // 各DATA/源字节值互异，避免取错寄存器或低字节仍恰好相等。
        foreach (tr.vec_table.uop[u])
            for (int b = 0; b < MEMBLOCK_DUT_VLEN/8; b++)
                tr.vec_table.uop[u].src2[8*b +: 8] = 8'(u*32+b);
        return tr;
    endfunction

    task expect_store(input string label);
        memblock_vector_rm::task_view_t item, again;
        memblock_vector_rm::progress_view_t before_p, after_p;
        int unsigned before_checks;
        data.check_main_table_complete();
        wait_for_discovery(1, 1);
        require(rm.read_task(0, item) && item.access_plan_state == memblock_vector_rm::VECTOR_PLAN_READY &&
            !item.instance.valid && !data.vec_runtime_table.exists(0) && !data.get_status(0).pass,
            {label, ": Store static plan waited for execution or changed framework state"});
        before_checks = oracle.checks;
        oracle.check_plan(item, item.access_plan, item.static_input);
        item.access_plan.positions[0].write_data = ~item.access_plan.positions[0].write_data;
        require(rm.read_task(0, again) && again.access_plan.positions[0].write_data !=
            item.access_plan.positions[0].write_data, {label, ": Store plan storage aliases caller"});
        before_p = rm.read_progress();
        rm.service_tasks();
        after_p = rm.read_progress();
        require(before_p.plan_ready_count == 1 && before_p.plan_error_count == 0 &&
            after_p.plan_ready_count == 1 && after_p.plan_started_count == 1,
            {label, ": Store static plan was repeated or not published"});
        cases++;
        `uvm_info("VEC_RM_STORE_PLAN_CASE", $sformatf("case=%s checks=%0d PASS; software_only=1", label,
            oracle.checks-before_checks+3), UVM_NONE)
    endtask

    virtual task body();
        main_control_transaction tr;
        memblock_vector_rm::task_view_t item;
        soft_test_vector_rm_input_catcher catcher;
        uvm_component scalar_rm;
        require_virtual_sqr();
        scalar_rm = uvm_top.find("uvm_test_top.env.rm");
        require(scalar_rm != null && scalar_rm.get_type_name() == "memblock_rm_static_fixture",
            "software Store plans require isolated scalar fixture");
        require($cast(rm, uvm_top.find("uvm_test_top.env.vector_rm")), "production vector RM missing");
        seq_csr_common::init();
        check_stride_configs();
        data = common_data_transaction::get();
        fixture = soft_test_vector_static_sequence::type_id::create("store_plan_fixture");
        oracle = new();

        for (int mode = 0; mode < 4; mode++) begin
            tr = make_store(memblock_vec_mode_e'(mode));
            expect_store($sformatf("normal_mode_%0d", mode));
        end
        tr = make_store(MEMBLOCK_VEC_MODE_UNIT_STRIDE, 0, 0, 0, 0, 1, 1);
        expect_store("whole_ignores_zero_vl");
        for (int ordered = 0; ordered < 2; ordered++) begin
            tr = make_store(ordered ? MEMBLOCK_VEC_MODE_INDEXED_ORDERED : MEMBLOCK_VEC_MODE_INDEXED_UNORDERED,
                0, 1, 0, 16);
            expect_store(ordered ? "index_wider_ordered" : "index_wider_unordered");
            require(rm.read_task(0, item) && item.access_plan.positions[8].source_data_uop == 1 &&
                item.access_plan.positions[8].write_source_byte == 8 &&
                item.access_plan.positions[8].write_data == 40, "element8 must use DATA1 src2 byte8");
        end
        tr = make_store(MEMBLOCK_VEC_MODE_INDEXED_ORDERED, 3, 0, 2, 8);
        expect_store("data_wider_shared_index");
        tr = make_store(MEMBLOCK_VEC_MODE_STRIDED, 2, 2, 6, 1);
        expect_store("fractional_negative_stride");
        tr = make_store(MEMBLOCK_VEC_MODE_STRIDED);
        tr.vec_table.static_cfg.stride = 0;
        expect_store("zero_stride_preserves_overlaps");
        tr = make_store();
        tr.vec_table.static_cfg.vm = 0;
        tr.vec_table.static_cfg.src_mask = 128'h2d;
        tr.vec_table.static_cfg.vma = 1; tr.vec_table.static_cfg.vta = 1;
        expect_store("mask_tail_ignore_agnostic");
        tr = make_store(MEMBLOCK_VEC_MODE_INDEXED_ORDERED, 2, 2, 1, 0);
        expect_store("zero_vl");
        tr = make_store();
        tr.vec_table.static_cfg.vm = 0; tr.vec_table.static_cfg.src_mask = 0;
        expect_store("all_mask_off");
        tr = make_store();
        foreach (tr.vec_table.uop[u]) tr.vec_table.uop[u].src2 = 0;
        expect_store("valid_zero_write_data");
        tr = make_store(MEMBLOCK_VEC_MODE_UNIT_STRIDE, 0, 0, 0, 0, 1, 7);
        expect_store("whole_eight_registers");
        tr = make_store(MEMBLOCK_VEC_MODE_INDEXED_UNORDERED, 0, 0, 0, 2);
        tr.vec_table.uop[0].indexedSrc1 = 128'h80ff;
        expect_store("unsigned_index");

        tr = make_store(); tr.vec_table = null;
        catcher = new("VEC_RM_INPUT", "published vector table is missing uid=0");
        uvm_report_cb::add(null, catcher);
        data.check_main_table_complete(); rm.service_tasks();
        uvm_report_cb::delete(null, catcher);
        require(catcher.caught_count == 1 && rm.read_task(0, item) &&
            item.access_plan_state == memblock_vector_rm::VECTOR_PLAN_ERROR, "bad Store input became an empty READY plan");
        cases++;
        `uvm_info("VEC_RM_STORE_PLAN_CASE", "case=missing_store_input PASS; software_only=1", UVM_NONE)

        tr = make_store(MEMBLOCK_VEC_MODE_INDEXED_UNORDERED, 0, 3, 0, 1);
        tr.vec_table.uop[0].indexedSrc1 = 128'h8000000000000000;
        catcher = new("VEC_RM_PLAN", "uid=0 cannot map logical position=0 to published DATA/index input");
        uvm_report_cb::add(null, catcher);
        data.check_main_table_complete(); rm.service_tasks();
        uvm_report_cb::delete(null, catcher);
        require(catcher.caught_count == 1 && rm.read_task(0, item) &&
            item.access_plan_state == memblock_vector_rm::VECTOR_PLAN_ERROR, "invalid Store index became a successful plan");
        cases++;
        `uvm_info("VEC_RM_STORE_PLAN_CASE", "case=reject_index_bit63 PASS; software_only=1", UVM_NONE)
        data.reset_all_tables(1); add_scalar(0); data.check_main_table_complete();
        wait_for_discovery(1, 0);
        `uvm_info("VEC_RM_STORE_PLAN_PASS", $sformatf("cases=%0d checks=%0d write_bytes=%0d PASS; Store_address/effect/compare=NOT_RUN",
            cases, checks+oracle.checks, oracle.write_bytes), UVM_NONE)
    endtask
endclass
`endif
