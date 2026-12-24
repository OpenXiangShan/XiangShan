`ifndef MEMBLOCK_VECTOR_RM_POSITIONS_SOFT_VSEQ__SV
`define MEMBLOCK_VECTOR_RM_POSITIONS_SOFT_VSEQ__SV

// 只验收逻辑范围/分类；预期字串来自手算，不调用被测算法或get_access生成oracle。
class memblock_vector_rm_positions_soft_vseq extends memblock_vector_rm_discovery_soft_vseq;
    `uvm_object_utils(memblock_vector_rm_positions_soft_vseq)
    int unsigned cases;

    function new(string name = "memblock_vector_rm_positions_soft_vseq");
        super.new(name);
    endfunction

    // 软件专用建表：沿用已有builder生成输入，不向生产RM增加测试入口。
    function main_control_transaction make_load(
        input memblock_vec_form_e form = MEMBLOCK_VEC_FORM_NORMAL,
        input memblock_vec_mode_e mode = MEMBLOCK_VEC_MODE_UNIT_STRIDE,
        input int sew = 2, eew = 2, lmul = 1, vl = 6, nf = 0,
        input bit vm = 1, vma = 0, vta = 0,
        input bit [MEMBLOCK_DUT_VLEN-1:0] mask = '1
    );
        main_control_transaction tr;
        memblock_vec_layout_t shape;
        data.reset_all_tables(1);
        tr = fixture.directed_vector(0, form, mode, sew, eew, lmul, vl,
                                     seq_csr_common::get_main_vaddr_base() + 4096, -8);
        tr.vec_table.static_cfg.nf = 3'(nf);
        tr.vec_table.static_cfg.vm = vm;
        tr.vec_table.static_cfg.vma = vma;
        tr.vec_table.static_cfg.vta = vta;
        tr.vec_table.static_cfg.src_mask = mask;
        if (nf != 0) begin
            require(memblock_vector_table::derive_shape(tr.vec_table.static_cfg, form, mode, shape),
                    "invalid whole-register fixture");
            tr.vec_table.layout = shape;
            memblock_vector_static_builder::build_uops(tr, seq_csr_common::get_vector_gen_cfg());
        end
        data.set_main_transaction(0, tr);
        void'(data.alloc_uid());
        return tr;
    endfunction

    // A/F/M/T/N为有效/FOF候选/mask-off/tail/无body；D/K/O/N为内存/旧值/旧值或1/不更新。
    task expect_positions(input string label, classes, policies, input int unsigned width,
                          input bit mask_byte = 0);
        memblock_vector_rm::task_view_t item, again;
        memblock_vector_rm::access_position_t pos;
        memblock_vector_rm::position_kind_e expected_kind;
        memblock_vector_rm::position_result_e expected_policy;
        int unsigned active, candidate;
        data.check_main_table_complete();
        wait_for_discovery(1, 1);
        require(rm.read_task(0, item) && item.access_plan_state == memblock_vector_rm::VECTOR_PLAN_READY,
                {label, ": complete classified/mapped plan was not published"});
        require(item.access_plan.positions.size() == classes.len() && classes.len() == policies.len(),
                {label, ": wrong complete logical range"});
        active = 0;
        candidate = 0;
        for (int i = 0; i < classes.len(); i++) begin
            pos = item.access_plan.positions[i];
            case (classes.getc(i))
                "A": begin expected_kind = memblock_vector_rm::VECTOR_POSITION_ACTIVE; active++; end
                "F": begin expected_kind = memblock_vector_rm::VECTOR_POSITION_FOF_CANDIDATE; candidate++; end
                "M": expected_kind = memblock_vector_rm::VECTOR_POSITION_MASK_OFF;
                "T": expected_kind = memblock_vector_rm::VECTOR_POSITION_TAIL;
                "N": expected_kind = memblock_vector_rm::VECTOR_POSITION_NO_BODY;
                default: `uvm_fatal("VEC_RM_POSITIONS_TEST", "invalid expected class")
            endcase
            case (policies.getc(i))
                "D": expected_policy = memblock_vector_rm::VECTOR_RESULT_MEMORY;
                "K": expected_policy = memblock_vector_rm::VECTOR_RESULT_KEEP_OLD;
                "O": expected_policy = memblock_vector_rm::VECTOR_RESULT_OLD_OR_ONES;
                "N": expected_policy = memblock_vector_rm::VECTOR_RESULT_NO_UPDATE;
                default: `uvm_fatal("VEC_RM_POSITIONS_TEST", "invalid expected policy")
            endcase
            require(pos.position_idx == i && pos.kind == expected_kind && pos.result_policy == expected_policy &&
                    pos.width_bytes == width && pos.coord == (mask_byte ? memblock_vector_rm::VECTOR_COORD_MASK_BYTE :
                                                                         memblock_vector_rm::VECTOR_COORD_ELEMENT) &&
                    pos.needs_memory == (classes.getc(i) inside {"A", "F"}),
                    $sformatf("%s: wrong position %0d", label, i));
            // 第三部分接入后仍独立验收分类；inactive不得因映射阶段产生访存。
            require(pos.result_valid && pos.va_valid == pos.needs_memory &&
                    pos.source_valid == (classes.getc(i) inside {"A", "F", "M"}),
                    {label, ": mapping changed classification or fabricated inactive VA"});
        end
        require(item.access_plan.active_access_count == active && item.access_plan.candidate_access_count == candidate &&
                !item.instance.valid && !data.vec_runtime_table.exists(0) && !data.get_status(0).pass,
                {label, ": counts or independent lifecycle changed"});
        // 修改已有数组元素而非只替换数组，验证值隔离；后续服务不得重复构建。
        item.access_plan.positions[0].kind = memblock_vector_rm::VECTOR_POSITION_UNCLASSIFIED;
        require(rm.read_task(0, again) &&
                again.access_plan.positions[0].kind != memblock_vector_rm::VECTOR_POSITION_UNCLASSIFIED,
                {label, ": query exposed mutable positions"});
        cases++;
        `uvm_info("VEC_RM_POSITIONS_TEST", $sformatf("case=%s PASS positions=%0d active=%0d candidate=%0d",
                  label, classes.len(), active, candidate), UVM_LOW)
    endtask

    // 负例在发布前损坏输入；精确拦截一次预期报告，后续服务必须保留失败而不重试。
    task expect_rejected(input string label, reason, input bit unsupported = 1);
        soft_test_vector_rm_input_catcher catcher;
        memblock_vector_rm::task_view_t item;
        catcher = new("VEC_RM_PLAN", {"uid=0 ", reason});
        uvm_report_cb::add(null, catcher);
        data.check_main_table_complete();
        rm.service_tasks();
        uvm_report_cb::delete(null, catcher);
        require(catcher.caught_count == 1 && rm.read_task(0, item) &&
                item.access_plan_state == (unsupported ? memblock_vector_rm::VECTOR_PLAN_UNSUPPORTED :
                                                        memblock_vector_rm::VECTOR_PLAN_ERROR) &&
                item.access_plan.positions.size() == 0 && item.access_plan_reason == reason,
                {label, ": bad input became an empty successful plan"});
        #2ns;
        require(rm.read_task(0, item) && item.access_plan_reason == reason && !item.access_plan_queued,
                {label, ": rejected input retried"});
        cases++;
        `uvm_info("VEC_RM_POSITIONS_TEST", $sformatf("case=%s PASS rejected", label), UVM_LOW)
    endtask

    virtual task body();
        main_control_transaction tr;
        uvm_component scalar_rm;
        memblock_vector_rm::task_view_t item;
        require_virtual_sqr();
        scalar_rm = uvm_top.find("uvm_test_top.env.rm");
        require(scalar_rm != null && scalar_rm.get_type_name() == "memblock_rm_static_fixture",
                "artificial tables require isolated scalar fixture");
        require($cast(rm, uvm_top.find("uvm_test_top.env.vector_rm")), "production vector RM missing");
        seq_csr_common::init();
        data = common_data_transaction::get();
        fixture = soft_test_vector_static_sequence::type_id::create("positions_fixture");

        // 四种普通寻址：同样的全局位置，mask洞不能压紧；独立验证vma/vta四组合。
        for (int mode = 0; mode < 4; mode++) begin
            tr = make_load(MEMBLOCK_VEC_FORM_NORMAL, memblock_vec_mode_e'(mode), 2, 2, 1, 6, 0, 0, 0, 0, 128'h2d);
            expect_positions($sformatf("normal_mode%0d", mode), "AMAAMATT", "DKDDKDKK", 4);
        end
        for (int ma = 0; ma <= 1; ma++) begin
            for (int ta = 0; ta <= 1; ta++) begin
                tr = make_load(MEMBLOCK_VEC_FORM_NORMAL, MEMBLOCK_VEC_MODE_UNIT_STRIDE, 2, 2, 1, 6, 0, 0, ma, ta, 128'h2d);
                expect_positions($sformatf("policy_ma%0d_ta%0d", ma, ta), "AMAAMATT",
                                 {"D", ma ? "O" : "K", "DD", ma ? "O" : "K", "D", ta ? "OO" : "KK"}, 4);
            end
        end
        tr = make_load(MEMBLOCK_VEC_FORM_NORMAL, MEMBLOCK_VEC_MODE_UNIT_STRIDE, 2, 2, 1, 6, 0, 1, 1, 1, '0);
        expect_positions("vm_ignores_mask", "AAAAAATT", "DDDDDDOO", 4);
        tr = make_load(MEMBLOCK_VEC_FORM_NORMAL, MEMBLOCK_VEC_MODE_UNIT_STRIDE, 2, 2, 1, 6, 0, 0, 1, 1, '0);
        expect_positions("all_mask_off", "MMMMMMTT", "OOOOOOOO", 4);
        tr = make_load(MEMBLOCK_VEC_FORM_NORMAL, MEMBLOCK_VEC_MODE_UNIT_STRIDE, 2, 2, 1, 0, 0, 0, 1, 1, '0);
        expect_positions("vl_zero", "NNNNNNNN", "NNNNNNNN", 4);

        tr = make_load(MEMBLOCK_VEC_FORM_NORMAL, MEMBLOCK_VEC_MODE_UNIT_STRIDE, 2, 2, 6, 1);
        expect_positions("fractional_tail", "ATTT", "DKKK", 4);
        tr = make_load(MEMBLOCK_VEC_FORM_NORMAL, MEMBLOCK_VEC_MODE_STRIDED, 2, 2, 6, 1, 0, 1, 0, 1);
        expect_positions("fractional_agnostic", "ATTT", "DOOO", 4);
        tr = make_load(MEMBLOCK_VEC_FORM_NORMAL, MEMBLOCK_VEC_MODE_UNIT_STRIDE, 2, 2, 6, 0, 0, 1, 1, 1);
        expect_positions("fractional_zero", "NNNN", "NNNN", 4);
        tr = make_load(MEMBLOCK_VEC_FORM_NORMAL, MEMBLOCK_VEC_MODE_UNIT_STRIDE, 2, 1, 0, 2);
        expect_positions("unit_eew_not_sew", "AATTTTTT", "DDKKKKKK", 2);
        tr = make_load(MEMBLOCK_VEC_FORM_NORMAL, MEMBLOCK_VEC_MODE_INDEXED_UNORDERED, 0, 3, 0, 4);
        expect_positions("index_wider", "AAAATTTTTTTTTTTT", "DDDDKKKKKKKKKKKK", 1);
        tr = make_load(MEMBLOCK_VEC_FORM_NORMAL, MEMBLOCK_VEC_MODE_INDEXED_ORDERED, 3, 0, 2, 8);
        expect_positions("data_wider", "AAAAAAAA", "DDDDDDDD", 8);
        require(rm.read_task(0, item) && item.access_plan.ordered, "ordered obligation lost");
        tr = make_load(MEMBLOCK_VEC_FORM_NORMAL, MEMBLOCK_VEC_MODE_UNIT_STRIDE, 0, 0, 3, 128);
        expect_positions("maximum_range", {128{"A"}}, {128{"D"}}, 1);

        // whole即使VL为0、mask全关也传输完整寄存器；只测当前合法NF。
        for (int n = 0; n < 4; n++) begin
            tr = make_load(MEMBLOCK_VEC_FORM_WHOLE_REGISTER, MEMBLOCK_VEC_MODE_UNIT_STRIDE,
                           2, 2, 0, 0, (1 << n) - 1, 0, 1, 1, '0);
            case (n)
                0: expect_positions("whole_1reg", "AAAA", "DDDD", 4);
                1: expect_positions("whole_2reg", "AAAAAAAA", "DDDDDDDD", 4);
                2: expect_positions("whole_4reg", {16{"A"}}, {16{"D"}}, 4);
                3: expect_positions("whole_8reg", {32{"A"}}, {32{"D"}}, 4);
            endcase
        end
        tr = make_load(MEMBLOCK_VEC_FORM_MASK_LOAD, MEMBLOCK_VEC_MODE_UNIT_STRIDE, 0, 0, 0, 10);
        expect_positions("mask_partial_byte", "AATTTTTTTTTTTTTT", "DDOOOOOOOOOOOOOO", 1, 1);
        tr = make_load(MEMBLOCK_VEC_FORM_MASK_LOAD, MEMBLOCK_VEC_MODE_UNIT_STRIDE, 0, 0, 0, 0, 0, 0, 1, 1, '0);
        expect_positions("mask_zero", {16{"N"}}, {16{"N"}}, 1, 1);
        tr = make_load(MEMBLOCK_VEC_FORM_MASK_LOAD, MEMBLOCK_VEC_MODE_UNIT_STRIDE, 0, 0, 3, 128);
        expect_positions("mask_full_register", {16{"A"}}, {16{"D"}}, 1, 1);
        tr = make_load(MEMBLOCK_VEC_FORM_MASK_LOAD, MEMBLOCK_VEC_MODE_UNIT_STRIDE, 0, 0, 0, 8, 0, 0, 0, 0, '0);
        expect_positions("mask_ignores_vm", "ATTTTTTTTTTTTTTT", "DOOOOOOOOOOOOOOO", 1, 1);

        tr = make_load(MEMBLOCK_VEC_FORM_FOF, MEMBLOCK_VEC_MODE_UNIT_STRIDE, 2, 2, 1, 6, 0, 0, 0, 0, 128'h2c);
        expect_positions("fof_masked_element0", "MMFFMFTT", "KKDDKDKK", 4);
        tr = make_load(MEMBLOCK_VEC_FORM_FOF, MEMBLOCK_VEC_MODE_UNIT_STRIDE, 2, 2, 1, 6);
        expect_positions("fof_cross_data", "FFFFFFTT", "DDDDDDKK", 4);
        tr = make_load(MEMBLOCK_VEC_FORM_FOF, MEMBLOCK_VEC_MODE_UNIT_STRIDE, 2, 2, 1, 6, 0, 0, 1, 0, '0);
        expect_positions("fof_all_off", "MMMMMMTT", "OOOOOOKK", 4);
        tr = make_load(MEMBLOCK_VEC_FORM_FOF, MEMBLOCK_VEC_MODE_UNIT_STRIDE, 2, 2, 1, 0, 0, 1, 1, 1);
        expect_positions("fof_zero", "NNNNNNNN", "NNNNNNNN", 4);

        tr = make_load(); tr.vec_table.static_cfg.vstart = 1;
        expect_rejected("reject_vstart", "nonzero input vstart is not supported");
        tr = make_load(); tr.vec_table.static_cfg.vtypeIllegal = 1;
        expect_rejected("reject_vtype", "illegal VTYPE is not supported");
        tr = make_load(); tr.vec_table.static_cfg.nf = 1;
        expect_rejected("reject_segment", "segment or invalid whole-register count is not supported");
        tr = make_load(); tr.vec_table.static_cfg.v_form = MEMBLOCK_VEC_FORM_FOF;
        tr.vec_table.static_cfg.v_mode = MEMBLOCK_VEC_MODE_STRIDED;
        expect_rejected("reject_special_mode", "special Load form requires unit stride");
        tr = make_load(); tr.vec_table.static_cfg.v_form = MEMBLOCK_VEC_FORM_MASK_LOAD;
        expect_rejected("reject_mask_eew", "mask Load requires byte EEW");
        tr = make_load(); tr.vec_table.static_cfg.v_form = memblock_vec_form_e'(99);
        expect_rejected("reject_form", "vector Load form is not supported");
        tr = make_load(); tr.vec_table.static_cfg.v_mode = memblock_vec_mode_e'(99);
        expect_rejected("reject_mode", "vector Load addressing mode is not supported");
        tr = make_load(); tr.vec_table.static_cfg.vl = 9;
        expect_rejected("reject_vl", "invalid logical range or VL exceeds published capacity", 0);
        tr = make_load(); tr.vec_table.layout.vlmax = 129;
        expect_rejected("reject_range", "invalid logical range or VL exceeds published capacity", 0);

        data.reset_all_tables(1);
        add_scalar(0);
        data.check_main_table_complete();
        wait_for_discovery(1, 0);
        `uvm_info("VEC_RM_POSITIONS_TEST", $sformatf("part2 cases=%0d checks=%0d PASS; address/data checking NOT_RUN", cases, checks), UVM_LOW)
    endtask
endclass
`endif
