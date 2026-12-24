`ifndef SOFT_TEST_VECTOR_RM_INPUT_SEQUENCE__SV
`define SOFT_TEST_VECTOR_RM_INPUT_SEQUENCE__SV

// 中文注释：负例只在一次同步查询内拦截指定ID/正文的单个预期错误，其余报告照常抛出。
class soft_test_vector_rm_input_catcher extends uvm_report_catcher;
    string expected_id, expected_message;
    int unsigned caught_count;
    function new(string id, string message);
        super.new("vector_rm_input_catcher");
        expected_id = id;
        expected_message = message;
        caught_count = 0;
    endfunction
    virtual function action_e catch();
        if (get_severity() == UVM_ERROR && get_id() == expected_id &&
            get_message() == expected_message && caught_count == 0) begin
            caught_count++;
            return CAUGHT;
        end
        return THROW;
    endfunction
endclass

// 抽象职责：复用第三章fixture构造已发布静态表，核对向量只读查询，不模拟RTL执行。
class soft_test_vector_rm_input_sequence extends soft_test_vector_static_sequence;
    `uvm_object_utils(soft_test_vector_rm_input_sequence)
    // 中文注释：API是被测服务；checks仅累计本软件专项断言，不作为向量功能覆盖率。
    memblock_rm_readonly_api api;
    int unsigned checks;

    function new(string name = "soft_test_vector_rm_input_sequence");
        super.new(name);
        checks = 0;
    endfunction

    function void require(input bit condition, input string message);
        checks++;
        if (!condition) `uvm_fatal("VEC_RM_INPUT_TEST", message)
    endfunction

    // 仅软件fixture可构造/发布表；被测API本身不得执行这些动作。
    function main_control_transaction publish_vector(
        input memblock_vec_form_e form = MEMBLOCK_VEC_FORM_NORMAL,
        input memblock_vec_mode_e mode = MEMBLOCK_VEC_MODE_UNIT_STRIDE,
        input bit store = 0,
        input int sew = 2, eew = 2, lmul = 1, vl = 6, nf = 0,
        input longint signed stride = -8
    );
        main_control_transaction tr;
        data.reset_all_tables(1);
        tr = directed_vector(0, form, mode, sew, eew, lmul, vl,
                             seq_csr_common::get_main_vaddr_base() + 4096, stride);
        tr.vec_table.static_cfg.nf = 3'(nf);
        memblock_vector_static_builder::set_direction(tr, !store);
        // 模拟建表结束前基地址复用：查询必须读取最终src_0。
        tr.src_0 += 16;
        tr.update_vaddr();
        foreach (tr.vec_table.uop[i]) begin
            tr.vec_table.uop[i].src2 = MEMBLOCK_DUT_VLEN'(128'h1020304050607080 + i);
            tr.vec_table.uop[i].indexedSrc1 = MEMBLOCK_DUT_VLEN'(128'h0010002000300040 + i * 8);
        end
        data.set_main_transaction(0, tr);
        void'(data.alloc_uid());
        data.check_main_table_complete();
        return tr;
    endfunction

    function void check_copy(input main_control_transaction tr, input string label);
        memblock_rm_readonly_api::vector_static_view_t view, again;
        memblock_rm_readonly_api::main_transaction_view_t before_main, after_main;
        memblock_rm_readonly_api::status_view_t before_status, after_status;
        memblock_rm_readonly_api::vector_input_result_e result;
        string reason;

        require(api.read_main_transaction_for_rm(0, before_main), "fixture main query failed");
        require(api.read_status_for_rm(0, before_status), "fixture status query failed");
        result = api.read_vector_static_for_rm(0, view, reason);
        require(result == memblock_rm_readonly_api::VECTOR_INPUT_READY && reason == "",
                $sformatf("%s not ready: %s", label, reason));
        require(view.uid == tr.uid && view.op_class == int'(tr.op_class) &&
                view.fu_type == tr.fuType && view.fu_op_type == tr.fuOpType &&
                view.base_addr == tr.src_0 && view.cfg === tr.vec_table.static_cfg,
                $sformatf("%s macro input differs", label));
        require(view.lmul_x8 == tr.vec_table.layout.lmul_x8 &&
                view.emul_x8 == tr.vec_table.layout.emul_x8 && view.vlmax == tr.vec_table.layout.vlmax &&
                view.data_uop_num == tr.vec_table.layout.data_uop_num &&
                view.lsq_flow_reservation == tr.vec_table.layout.data_uop_numLsElem &&
                view.data_uops.size() == tr.vec_table.uop.size(),
                $sformatf("%s public parameters differ", label));
        foreach (view.data_uops[i])
            require(view.data_uops[i] === tr.vec_table.uop[i],
                    $sformatf("%s DATA%0d operands/tags differ", label, i));

        // 同一调用者修改/缩短返回数组，不得改变原表，也不得污染下一次返回值。
        view.base_addr = 0;
        view.cfg.src_mask = ~view.cfg.src_mask;
        view.cfg.stride = 123;
        view.emul_x8 = 0;
        view.data_uops[0].src2 = '1;
        view.data_uops[0].indexedSrc1 = '1;
        view.data_uops[0].pdest = 0;
        require(api.read_vector_static_for_rm(0, again, reason) == memblock_rm_readonly_api::VECTOR_INPUT_READY,
                "second query failed after caller modified its copy");
        require(again.base_addr == tr.src_0 && again.cfg === tr.vec_table.static_cfg &&
                again.emul_x8 == tr.vec_table.layout.emul_x8 &&
                again.data_uops[0] === tr.vec_table.uop[0], "query value isolation failed");
        view.data_uops = new[0];
        require(tr.vec_table.uop.size() == again.data_uops.size(), "caller resized source DATA array");

        // 原表后来改变，也不得追溯改变已经返回的输入副本；改动仅限软件fixture。
        tr.vec_table.uop[0].src2 = ~tr.vec_table.uop[0].src2;
        require(again.data_uops[0].src2 !== tr.vec_table.uop[0].src2, "source changed saved DATA copy");
        tr.vec_table.uop[0].src2 = ~tr.vec_table.uop[0].src2;
        require(api.read_main_transaction_for_rm(0, after_main), "post-query main read failed");
        require(api.read_status_for_rm(0, after_status), "post-query status read failed");
        require(before_main === after_main && before_status === after_status &&
                data.uid_by_active_rob.num() == 0 && data.vec_runtime_table.num() == 0 &&
                data.vector_access_context_by_instance.num() == 0,
                "static query changed execution state or created runtime/context");
        `uvm_info("VEC_RM_INPUT_TEST", $sformatf("%s PASS uid=%0d base=0x%0h D=%0d F=%0d",
                  label, again.uid, again.base_addr, again.data_uop_num, again.lsq_flow_reservation), UVM_LOW)
    endfunction

    function void expect_error(input memblock_uid_t uid, input string id, input string message);
        soft_test_vector_rm_input_catcher catcher;
        memblock_rm_readonly_api::vector_static_view_t view;
        memblock_rm_readonly_api::vector_input_result_e result;
        string reason;
        view.base_addr = '1;
        view.data_uops = new[2];
        catcher = new(id, message);
        uvm_report_cb::add(null, catcher);
        result = api.read_vector_static_for_rm(uid, view, reason);
        uvm_report_cb::delete(null, catcher);
        require(result == memblock_rm_readonly_api::VECTOR_INPUT_ERROR && reason != "" &&
                catcher.caught_count == 1 && view.base_addr == 0 && view.data_uops.size() == 0,
                $sformatf("error classification/output clearing failed: %s", message));
        `uvm_info("VEC_RM_INPUT_TEST", $sformatf("negative PASS: %s", message), UVM_LOW)
    endfunction

    virtual task body();
        main_control_transaction tr;
        common_data_transaction saved_owner;
        memblock_vector_table saved_vec;
        memblock_rm_readonly_api::vector_static_view_t view;
        memblock_rm_readonly_api::vector_input_result_e result;
        string reason;
        seq_csr_common::init();
        data = common_data_transaction::get();
        api = memblock_rm_readonly_api::get();

        // owner未创建和主表未发布是正常等待，查询不得主动get()/建表，也不报告错误。
        saved_owner = common_data_transaction::m_inst;
        common_data_transaction::m_inst = null;
        result = api.read_vector_static_for_rm(0, view, reason);
        require(result == memblock_rm_readonly_api::VECTOR_INPUT_WAIT &&
                common_data_transaction::m_inst == null && view.data_uops.size() == 0,
                "missing owner was not passive WAIT");
        common_data_transaction::m_inst = saved_owner;
        data.reset_all_tables(1);
        result = api.read_vector_static_for_rm(0, view, reason);
        require(result == memblock_rm_readonly_api::VECTOR_INPUT_WAIT && !data.main_table_ready,
                "unpublished table was not WAIT");

        // 现有合法形式/寻址/方向共12组：Load 7组，Store 5组；不制造mask-store/FOF-store。
        for (int store = 0; store <= 1; store++) begin
            for (int form = int'(MEMBLOCK_VEC_FORM_NORMAL); form <= int'(MEMBLOCK_VEC_FORM_FOF); form++) begin
                if (store && form inside {int'(MEMBLOCK_VEC_FORM_MASK_LOAD), int'(MEMBLOCK_VEC_FORM_FOF)}) continue;
                for (int mode = 0; mode < 4; mode++) begin
                    if (form != int'(MEMBLOCK_VEC_FORM_NORMAL) && mode != 0) continue;
                    tr = publish_vector(memblock_vec_form_e'(form), memblock_vec_mode_e'(mode), store,
                                        form == int'(MEMBLOCK_VEC_FORM_MASK_LOAD) ? 0 : 2,
                                        form == int'(MEMBLOCK_VEC_FORM_MASK_LOAD) ? 0 : 2);
                    check_copy(tr, $sformatf("matrix_store%0d_form%0d_mode%0d", store, form, mode));
                end
            end
        end
        tr = publish_vector(MEMBLOCK_VEC_FORM_NORMAL, MEMBLOCK_VEC_MODE_STRIDED, 0, 1, 1, 7, 4);
        check_copy(tr, "fractional_negative_stride");
        tr = publish_vector(MEMBLOCK_VEC_FORM_NORMAL, MEMBLOCK_VEC_MODE_STRIDED, 1, 2, 2, 1, 6, 0, 0);
        check_copy(tr, "store_zero_stride");
        tr = publish_vector(MEMBLOCK_VEC_FORM_NORMAL, MEMBLOCK_VEC_MODE_INDEXED_UNORDERED, 0, 0, 3, 0, 4);
        check_copy(tr, "index_wider_than_data");
        tr = publish_vector(MEMBLOCK_VEC_FORM_NORMAL, MEMBLOCK_VEC_MODE_INDEXED_ORDERED, 0, 3, 0, 2, 8);
        check_copy(tr, "data_wider_than_index");
        tr = publish_vector(MEMBLOCK_VEC_FORM_NORMAL, MEMBLOCK_VEC_MODE_INDEXED_UNORDERED, 1, 0, 3, 0, 4);
        check_copy(tr, "store_index_wider_than_data");
        tr = publish_vector(MEMBLOCK_VEC_FORM_NORMAL, MEMBLOCK_VEC_MODE_INDEXED_ORDERED, 1, 3, 0, 2, 8);
        check_copy(tr, "store_data_wider_than_index");
        tr = publish_vector(MEMBLOCK_VEC_FORM_NORMAL, MEMBLOCK_VEC_MODE_STRIDED, 1, 1, 1, 7, 4);
        check_copy(tr, "store_fractional_negative_stride");
        tr = publish_vector(MEMBLOCK_VEC_FORM_NORMAL, MEMBLOCK_VEC_MODE_UNIT_STRIDE, 1, 2, 2, 1, 0);
        check_copy(tr, "store_vl0");
        tr = publish_vector(MEMBLOCK_VEC_FORM_NORMAL, MEMBLOCK_VEC_MODE_UNIT_STRIDE, 1);
        tr.vec_table.static_cfg.vm = 0;
        tr.vec_table.static_cfg.src_mask = 0;
        check_copy(tr, "store_all_mask_off");
        tr = publish_vector(MEMBLOCK_VEC_FORM_WHOLE_REGISTER, MEMBLOCK_VEC_MODE_UNIT_STRIDE, 0, 2, 2, 0, 0, 3);
        check_copy(tr, "whole_nf3_vl0");
        tr = publish_vector(MEMBLOCK_VEC_FORM_NORMAL, MEMBLOCK_VEC_MODE_UNIT_STRIDE, 0, 2, 2, 1, 0);
        check_copy(tr, "normal_vl0");
        tr = publish_vector();
        tr.vec_table.static_cfg.vm = 0;
        tr.vec_table.static_cfg.vma = 1;
        tr.vec_table.static_cfg.vta = 1;
        tr.vec_table.static_cfg.src_mask = 0;
        check_copy(tr, "masked_off_policies");

        tr.op_class = MEMBLOCK_OP_CLASS_INT_LOAD;
        result = api.read_vector_static_for_rm(0, view, reason);
        require(result == memblock_rm_readonly_api::VECTOR_INPUT_NOT_VECTOR && view.data_uops.size() == 0,
                "scalar entry was taken by vector RM");
        tr.op_class = MEMBLOCK_OP_CLASS_V_LOAD;
        expect_error(1, "RM_READONLY_API", "main_transaction query miss: uid=1 is outside the initialized table");
        saved_vec = tr.vec_table;
        tr.vec_table = null;
        expect_error(0, "VEC_RM_INPUT", "published vector table is missing uid=0");
        tr.vec_table = saved_vec;
        tr.vec_table.uop[0].vuopIdx = 1;
        expect_error(0, "VEC_RM_INPUT", "DATA identity mismatch uid=0 index=0");
        tr.vec_table.uop[0].vuopIdx = 0;
        tr.vec_table.layout.data_uop_num++;
        expect_error(0, "VEC_RM_INPUT", "incomplete vector static structure uid=0");
        tr.vec_table.layout.data_uop_num--;
        tr.uid = 1;
        expect_error(0, "VEC_RM_INPUT", "main entry identity mismatch uid=0 entry_uid=1");
        tr.uid = 0;
        data.main_table_by_uid[0] = null;
        expect_error(0, "RM_READONLY_API", "main_transaction query miss: uid=0 has no table entry");
        data.main_table_by_uid[0] = tr;
        check_copy(tr, "restored_after_negative");
        data.reset_all_tables(1); // 本专项只读静态输入，结束前撤销人工未执行主表。
        `uvm_info("VEC_RM_INPUT_TEST", $sformatf("static input checks=%0d PASS; prediction/checking NOT_RUN", checks), UVM_LOW)
    endtask
endclass

`endif
