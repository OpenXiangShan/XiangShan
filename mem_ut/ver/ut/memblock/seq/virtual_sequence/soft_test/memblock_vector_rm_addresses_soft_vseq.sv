`ifndef MEMBLOCK_VECTOR_RM_ADDRESSES_SOFT_VSEQ__SV
`define MEMBLOCK_VECTOR_RM_ADDRESSES_SOFT_VSEQ__SV

// 只验收第三部分静态映射；地址期望为明确的定向输入/手算值，不调用get_access作oracle。
class memblock_vector_rm_addresses_soft_vseq extends memblock_vector_rm_positions_soft_vseq;
    `uvm_object_utils(memblock_vector_rm_addresses_soft_vseq)

    function new(string name = "memblock_vector_rm_addresses_soft_vseq");
        super.new(name);
    endfunction

    // owners逐位置写来源DATA，'-'表示没有唯一来源；offsets覆盖body含mask-off。
    task expect_map(input string label, owners, input bit signed [127:0] offsets[$],
                    input bit indexed = 0, input string slots = "", input int unsigned index_bytes = 0);
        memblock_vector_rm::task_view_t item, again;
        memblock_vector_rm::access_position_t pos;
        bit [63:0] expected_va;
        int owner, result_offset;
        data.check_main_table_complete();
        wait_for_discovery(1, 1);
        require(rm.read_task(0, item) && item.access_plan_state == memblock_vector_rm::VECTOR_PLAN_READY,
                {label, ": complete mapped plan was not published READY"});
        require(item.access_plan.positions.size() == owners.len() && !item.instance.valid,
                {label, ": wrong range or static mapping waited for execution"});
        foreach (item.access_plan.positions[i]) begin
            pos = item.access_plan.positions[i];
            result_offset = i * pos.width_bytes;
            require(pos.result_valid && pos.result_reg == result_offset / 16 &&
                    pos.result_byte == result_offset % 16, {label, ": wrong logical result geometry"});
            if (owners.getc(i) == "-") begin
                require(!pos.source_valid && !pos.index_valid && !pos.va_valid &&
                        pos.contributing_data_uops == 0, {label, ": fabricated tail/no-body source"});
                continue;
            end
            owner = int'(owners.getc(i)) - 48;
            require(pos.source_valid && pos.source_data_uop == owner &&
                    pos.contributing_data_uops == (8'b1 << owner), {label, ": wrong DATA source"});
            require(pos.index_valid == indexed, {label, ": wrong index validity"});
            if (indexed)
                require(pos.index_slot == int'(slots.getc(i)) - 48 && pos.index_width_bytes == index_bytes &&
                        pos.index_value == 64'(offsets[i]), {label, ": wrong index extraction/zero extension"});
            if (pos.needs_memory) begin
                expected_va = item.static_input.base_addr + 64'(offsets[i]);
                require(pos.va_valid && pos.vaddr == expected_va && pos.byte_offset == offsets[i],
                        $sformatf("%s: wrong VA/offset at position %0d", label, i));
            end else
                require(!pos.va_valid && pos.byte_offset == 0, {label, ": mask-off generated an address"});
        end
        require(!data.get_status(0).pass && !data.vec_runtime_table.exists(0),
                {label, ": mapping altered execution or reported RM PASS"});
        item.access_plan.positions[0].vaddr = ~item.access_plan.positions[0].vaddr;
        require(rm.read_task(0, again) && again.access_plan.positions[0].vaddr != item.access_plan.positions[0].vaddr,
                {label, ": returned address storage is not isolated"});
        cases++;
        `uvm_info("VEC_RM_ADDRESSES_TEST", $sformatf("case=%s PASS", label), UVM_LOW)
    endtask

    virtual task body();
        main_control_transaction tr;
        memblock_vector_rm::task_view_t item;
        soft_test_vector_rm_input_catcher catcher;
        uvm_component scalar_rm;
        require_virtual_sqr();
        scalar_rm = uvm_top.find("uvm_test_top.env.rm");
        require(scalar_rm != null && scalar_rm.get_type_name() == "memblock_rm_static_fixture",
                "artificial tables require isolated scalar fixture");
        require($cast(rm, uvm_top.find("uvm_test_top.env.vector_rm")), "production vector RM missing");
        seq_csr_common::init();
        data = common_data_transaction::get();
        fixture = soft_test_vector_static_sequence::type_id::create("addresses_fixture");

        tr = make_load();
        expect_map("unit_cross_data", "000011--", '{0,4,8,12,16,20});
        tr = make_load(MEMBLOCK_VEC_FORM_NORMAL, MEMBLOCK_VEC_MODE_UNIT_STRIDE, 2, 1, 1, 6);
        expect_map("unit_eew_not_sew", "000000--", '{0,2,4,6,8,10});
        tr = make_load(MEMBLOCK_VEC_FORM_NORMAL, MEMBLOCK_VEC_MODE_UNIT_STRIDE, 3, 3, 1, 4);
        expect_map("unit_64bit", "0011", '{0,8,16,24});
        tr = make_load(MEMBLOCK_VEC_FORM_NORMAL, MEMBLOCK_VEC_MODE_STRIDED, 2, 2, 1, 6);
        expect_map("stride_negative", "000011--", '{0,-8,-16,-24,-32,-40});
        tr = make_load(MEMBLOCK_VEC_FORM_NORMAL, MEMBLOCK_VEC_MODE_STRIDED, 2, 2, 1, 6);
        tr.vec_table.static_cfg.stride = 0;
        expect_map("stride_zero", "000011--", '{0,0,0,0,0,0});
        tr = make_load(MEMBLOCK_VEC_FORM_NORMAL, MEMBLOCK_VEC_MODE_STRIDED, 2, 2, 1, 6);
        tr.vec_table.static_cfg.stride = 12;
        expect_map("stride_positive", "000011--", '{0,12,24,36,48,60});

        // index比数据宽：8个DATA、每个2元素，但结果仍在同一个逻辑目标寄存器。
        for (int ordered = 0; ordered < 2; ordered++) begin
            tr = make_load(MEMBLOCK_VEC_FORM_NORMAL,
                          ordered ? MEMBLOCK_VEC_MODE_INDEXED_ORDERED : MEMBLOCK_VEC_MODE_INDEXED_UNORDERED,
                          0, 3, 0, 4);
            tr.vec_table.uop[0].indexedSrc1 = {64'd24,64'd9};
            tr.vec_table.uop[1].indexedSrc1 = {64'd9,64'd3};
            expect_map(ordered ? "index_wider_ordered" : "index_wider_unordered",
                       "0011------------", '{9,24,3,9}, 1, "0101", 8);
        end
        // 数据比index宽：DATA0/1共用完整index寄存器，但DATA1从槽2而非槽0取值。
        tr = make_load(MEMBLOCK_VEC_FORM_NORMAL, MEMBLOCK_VEC_MODE_INDEXED_ORDERED, 3, 0, 2, 8);
        foreach (tr.vec_table.uop[i]) tr.vec_table.uop[i].indexedSrc1 = 128'h0807060504030201;
        expect_map("data_wider_shared_index", "00112233", '{1,2,3,4,5,6,7,8}, 1, "01234567", 1);
        tr = make_load(MEMBLOCK_VEC_FORM_NORMAL, MEMBLOCK_VEC_MODE_INDEXED_UNORDERED, 0, 0, 0, 2);
        tr.vec_table.uop[0].indexedSrc1 = 128'h80ff;
        expect_map("index_8bit_unsigned", "00--------------", '{255,128}, 1, "01", 1);
        tr = make_load(MEMBLOCK_VEC_FORM_NORMAL, MEMBLOCK_VEC_MODE_INDEXED_UNORDERED, 1, 1, 0, 4);
        tr.vec_table.uop[0].indexedSrc1 = {64'b0,16'hffff,16'h8000,16'h0003,16'hfff0};
        expect_map("index_16bit_unsigned", "0000----", '{65520,3,32768,65535}, 1, "0123", 2);
        tr = make_load(MEMBLOCK_VEC_FORM_NORMAL, MEMBLOCK_VEC_MODE_INDEXED_ORDERED, 2, 2, 0, 4);
        tr.vec_table.uop[0].indexedSrc1 = {32'd0,32'h80000000,32'd7,32'hfffffff0};
        expect_map("index_32bit_unsigned", "0000", '{64'hfffffff0,7,64'h80000000,0}, 1, "0123", 4);
        tr = make_load(MEMBLOCK_VEC_FORM_NORMAL, MEMBLOCK_VEC_MODE_INDEXED_ORDERED, 3, 3, 0, 2);
        tr.vec_table.uop[0].indexedSrc1 = {64'h7fffffffffffffff,64'd1};
        expect_map("index_64bit_supported_limit", "00", '{1,64'h7fffffffffffffff}, 1, "01", 8);

        tr = make_load(MEMBLOCK_VEC_FORM_NORMAL, MEMBLOCK_VEC_MODE_UNIT_STRIDE, 2, 2, 1, 6, 0, 0, 0, 0, 128'h2d);
        expect_map("mask_holes_not_compacted", "000011--", '{0,4,8,12,16,20});
        tr = make_load(MEMBLOCK_VEC_FORM_NORMAL, MEMBLOCK_VEC_MODE_INDEXED_ORDERED, 2, 2, 0, 4, 0, 0, 1, 1, '0);
        tr.vec_table.uop[0].indexedSrc1 = {32'd12,32'd8,32'd4,32'd0};
        expect_map("all_masked_index", "0000", '{0,4,8,12}, 1, "0123", 4);
        tr = make_load(MEMBLOCK_VEC_FORM_NORMAL, MEMBLOCK_VEC_MODE_STRIDED, 2, 2, 6, 1);
        expect_map("fractional_tail_no_owner", "0---", '{0});
        tr = make_load(MEMBLOCK_VEC_FORM_NORMAL, MEMBLOCK_VEC_MODE_UNIT_STRIDE, 2, 2, 6, 0);
        expect_map("zero_vl_no_owner", "----", '{});
        tr = make_load(MEMBLOCK_VEC_FORM_MASK_LOAD, MEMBLOCK_VEC_MODE_UNIT_STRIDE, 0, 0, 0, 10);
        expect_map("mask_byte_addresses", "00--------------", '{0,1});
        tr = make_load(MEMBLOCK_VEC_FORM_WHOLE_REGISTER, MEMBLOCK_VEC_MODE_UNIT_STRIDE, 2, 2, 0, 0, 1);
        expect_map("whole_ignores_vl", "00001111", '{0,4,8,12,16,20,24,28});
        tr = make_load(MEMBLOCK_VEC_FORM_FOF, MEMBLOCK_VEC_MODE_UNIT_STRIDE, 2, 2, 1, 6, 0, 0, 0, 0, 128'h2c);
        expect_map("fof_global_candidates", "000011--", '{0,4,8,12,16,20});

        // 以下是软件注入的算术边界，不宣称构建器guard或真实DUT已覆盖。
        tr = make_load(); tr.src_0 = 64'h0000008000000000;
        expect_map("preserve_noncanonical_va", "000011--", '{0,4,8,12,16,20});
        tr = make_load(); tr.src_0 = 64'hfffffffffffffff8;
        expect_map("rv64_address_wrap", "000011--", '{0,4,8,12,16,20});
        tr = make_load(MEMBLOCK_VEC_FORM_NORMAL, MEMBLOCK_VEC_MODE_STRIDED, 2, 2, 0, 3);
        tr.vec_table.static_cfg.stride = 64'sh8000000000000000;
        expect_map("wide_negative_stride", "000-", '{0,64'sh8000000000000000,128'shffffffffffffffff0000000000000000});
        require(rm.read_task(0, item) && item.access_plan.positions[2].byte_offset ==
                128'shffffffffffffffff0000000000000000, "stride product truncated before 128bit expansion");

        tr = make_load(MEMBLOCK_VEC_FORM_NORMAL, MEMBLOCK_VEC_MODE_INDEXED_UNORDERED, 0, 3, 0, 1);
        tr.vec_table.uop[0].indexedSrc1 = 128'h8000000000000000;
        catcher = new("VEC_RM_PLAN", "uid=0 cannot map logical position=0 to published DATA/index input");
        uvm_report_cb::add(null, catcher);
        data.check_main_table_complete();
        rm.service_tasks();
        uvm_report_cb::delete(null, catcher);
        require(catcher.caught_count == 1 && rm.read_task(0, item) &&
                item.access_plan_state == memblock_vector_rm::VECTOR_PLAN_ERROR &&
                item.access_plan.positions.size() == 16, "unsupported helper input became empty successful plan");
        #2ns;
        require(rm.read_task(0, item) && !item.access_plan_queued &&
                item.access_plan_state == memblock_vector_rm::VECTOR_PLAN_ERROR, "failed mapping retried");
        cases++;
        `uvm_info("VEC_RM_ADDRESSES_TEST", "case=reject_index_bit63 PASS", UVM_LOW)

        data.reset_all_tables(1); add_scalar(0); data.check_main_table_complete();
        wait_for_discovery(1, 0);
        `uvm_info("VEC_RM_ADDRESSES_TEST", $sformatf("part3 cases=%0d checks=%0d PASS; reference comparison NOT_RUN", cases, checks), UVM_LOW)
    endtask
endclass
`endif
