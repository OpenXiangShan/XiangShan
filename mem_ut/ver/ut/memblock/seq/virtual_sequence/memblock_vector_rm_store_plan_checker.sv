`ifndef MEMBLOCK_VECTOR_RM_STORE_PLAN_CHECKER__SV
`define MEMBLOCK_VECTOR_RM_STORE_PLAN_CHECKER__SV

// 测试侧独立oracle，供真实RTL阶段与软件边界共用；不调用生产计划/helper或更新RM。
class memblock_vector_rm_store_plan_checker;
    int unsigned checks, write_bytes;

    function void require(input bit condition, input string message);
        checks++;
        if (!condition) `uvm_fatal("VEC_RM_STORE_PLAN", message)
    endfunction

    function void check_plan(input memblock_vector_rm::task_view_t item,
        input memblock_vector_rm::access_plan_t plan,
        input memblock_rm_readonly_api::vector_static_view_t src);
        memblock_vector_rm::access_position_t pos;
        memblock_vector_rm::position_kind_e kind;
        memblock_vec_static_cfg_t cfg;
        int unsigned reg_bytes, width, body_count, total, active, owner, per_data, slot, source_byte;
        bit whole, indexed, writes;
        bit [63:0] index_value, value, va;
        bit signed [127:0] offset, element_wide, stride_wide;
        cfg = src.cfg;
        reg_bytes = MEMBLOCK_DUT_VLEN / 8;
        whole = cfg.v_form == MEMBLOCK_VEC_FORM_WHOLE_REGISTER;
        indexed = cfg.v_mode inside {MEMBLOCK_VEC_MODE_INDEXED_ORDERED, MEMBLOCK_VEC_MODE_INDEXED_UNORDERED};
        width = 1 << (indexed ? cfg.vsew : cfg.veew);
        body_count = whole ? (int'(cfg.nf)+1) * reg_bytes / width : int'(cfg.vl);
        total = whole ? body_count : (src.vlmax > reg_bytes/width ? src.vlmax : reg_bytes/width);
        require(item.kind == memblock_vector_rm::VECTOR_TASK_STORE &&
            plan.kind == item.kind && plan.uid == item.uid && plan.table_generation == item.table_generation &&
            plan.form == cfg.v_form && plan.mode == cfg.v_mode && plan.input_vl == cfg.vl &&
            plan.data_uop_num == src.data_uop_num && plan.lsq_flow_reservation == src.lsq_flow_reservation &&
            plan.positions.size() == total && !plan.fof &&
            plan.ordered == (cfg.v_mode == MEMBLOCK_VEC_MODE_INDEXED_ORDERED), "Store plan header/range mismatch");
        active = 0;
        foreach (plan.positions[i]) begin
            pos = plan.positions[i];
            if (!whole && cfg.vl == 0) kind = memblock_vector_rm::VECTOR_POSITION_NO_BODY;
            else if (i >= body_count) kind = memblock_vector_rm::VECTOR_POSITION_TAIL;
            else if (!whole && !cfg.vm && !cfg.src_mask[i]) kind = memblock_vector_rm::VECTOR_POSITION_MASK_OFF;
            else kind = memblock_vector_rm::VECTOR_POSITION_ACTIVE;
            writes = kind == memblock_vector_rm::VECTOR_POSITION_ACTIVE;
            require(pos.position_idx == i && pos.coord == memblock_vector_rm::VECTOR_COORD_ELEMENT &&
                pos.kind == kind && pos.width_bytes == width && pos.needs_memory == writes &&
                pos.va_valid == writes && pos.source_valid == writes && pos.write_data_valid == writes &&
                pos.index_valid == (indexed && writes) && !pos.result_valid &&
                pos.result_reg == 0 && pos.result_byte == 0 &&
                pos.result_policy == (writes ? memblock_vector_rm::VECTOR_RESULT_STORE_WRITE :
                                               memblock_vector_rm::VECTOR_RESULT_STORE_SKIP),
                $sformatf("uid=%0d position=%0d wrong Store classification/validity", item.uid, i));
            if (!writes) begin
                require(pos.write_source_byte == 0 && pos.write_data == 0 && pos.vaddr == 0 &&
                    pos.byte_offset == 0 && pos.contributing_data_uops == 0 && pos.source_data_uop == 0 &&
                    pos.index_value == 0, "inactive Store position fabricated an address/write/source");
                continue;
            end
            active++;
            per_data = (indexed || cfg.v_mode == MEMBLOCK_VEC_MODE_STRIDED) ?
                src.lsq_flow_reservation : reg_bytes / width;
            owner = i / per_data;
            // 源坐标按数据寄存器内元素定位，不能按DATA内的index元素数重新从0开始。
            source_byte = (i - (i / (reg_bytes / width)) * (reg_bytes / width)) * width;
            require(owner < src.data_uops.size() && pos.source_data_uop == owner &&
                pos.write_source_byte == source_byte && pos.contributing_data_uops == (8'b1 << owner),
                "wrong Store DATA/source byte");
            value = 0;
            for (int b = 0; b < width; b++) begin
                value[8*b +: 8] = src.data_uops[owner].src2[8*(source_byte+b) +: 8];
                require(pos.write_data[8*b +: 8] == value[8*b +: 8], "Store write byte differs from original operand");
                write_bytes++;
            end
            require(pos.write_data == value, "Store write value has wrong high bytes");
            index_value = 0;
            if (indexed) begin
                slot = i % (reg_bytes / (1 << cfg.veew));
                for (int b = 0; b < (1 << cfg.veew); b++)
                    index_value[8*b +: 8] = src.data_uops[owner].indexedSrc1[8*(slot*(1 << cfg.veew)+b) +: 8];
                require(pos.index_slot == slot && pos.index_width_bytes == (1 << cfg.veew) &&
                    pos.index_value == index_value, "Store index width/slot/value mismatch");
            end
            element_wide = i;
            stride_wide = $signed(cfg.stride);
            offset = indexed ? $signed({64'b0,index_value}) :
                cfg.v_mode == MEMBLOCK_VEC_MODE_STRIDED ? element_wide * stride_wide : element_wide * width;
            va = src.base_addr + offset[63:0];
            require(pos.vaddr == va && pos.byte_offset == offset, "Store VA/offset mismatch");
        end
        require(plan.active_access_count == active && plan.candidate_access_count == 0,
            "Store plan active/candidate count mismatch");
    endfunction
endclass
`endif
