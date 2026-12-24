`ifndef MEMBLOCK_VECTOR_TABLE__SV
`define MEMBLOCK_VECTOR_TABLE__SV
// 抽象职责：保存一条向量宏指令的静态输入和拆分结果，并提供无运行期副作用的
// layout/元素地址计算。它没有 UID、ROB owner 或 LSQ 指针；身份由外层主表提供。
class memblock_vector_table extends uvm_object;
    // 中文注释：形式/模式与共享 VTYPE 同属静态配置，构建结束后保持稳定。
    memblock_vec_static_cfg_t static_cfg;
    memblock_vec_layout_t layout;
    memblock_vec_uop_t uop[];
    // 中文注释：保留已抽取的基地址对齐类别，复用时不能静默改变该类别。
    bit base_aligned;
    `uvm_object_utils(memblock_vector_table)

    function new(string name="memblock_vector_table");
        super.new(name);
        static_cfg = '0;
        layout = '{default:0};
        base_aligned = 1;
    endfunction

    function bit is_indexed();
        return static_cfg.v_mode == MEMBLOCK_VEC_MODE_INDEXED_UNORDERED ||
               static_cfg.v_mode == MEMBLOCK_VEC_MODE_INDEXED_ORDERED;
    endfunction

    static function int unsigned decode_lmul_x8(input bit [2:0] encoding);
        case (encoding)
            0: return 8;
            1: return 16;
            2: return 32;
            3: return 64;
            5: return 1;
            6: return 2;
            7: return 4;
            default: return 0;
        endcase
    endfunction

    // 抽象职责：唯一的纯形状推导，用于候选过滤与最终 layout 派生。
    // 返回 0 代表组合无效；不 randomize、不修补输入、不写主表。
    static function bit derive_shape(input memblock_vec_static_cfg_t cfg,
                                     input memblock_vec_form_e form,
                                     input memblock_vec_mode_e mode,
                                     output memblock_vec_layout_t result);
        int unsigned l, e, sew_b, eew_b, data_bytes;
        result = '{default:0};
        l = decode_lmul_x8(cfg.vlmul);
        sew_b = 1 << cfg.vsew;
        eew_b = 1 << cfg.veew;
        if (l == 0 || (l * eew_b) % sew_b != 0) return 0;
        e = l * eew_b / sew_b;
        if (e < 1 || e > 64 || cfg.vtypeIllegal ||
            (cfg.vstart != 0 && (form != MEMBLOCK_VEC_FORM_NORMAL || cfg.vstart >= MEMBLOCK_DUT_VLEN))) return 0;
        result.lmul_x8 = l;
        result.emul_x8 = e;
        result.vlmax = MEMBLOCK_DUT_VLEN * l / (64 * sew_b);
        if (result.vlmax == 0 || result.vlmax > 255) return 0;
        if (form == MEMBLOCK_VEC_FORM_NONE) return 0;
        if (form != MEMBLOCK_VEC_FORM_NORMAL && mode != MEMBLOCK_VEC_MODE_UNIT_STRIDE) return 0;
        if (form != MEMBLOCK_VEC_FORM_WHOLE_REGISTER && cfg.nf != 0) return 0;
        if (form == MEMBLOCK_VEC_FORM_WHOLE_REGISTER &&
            !(cfg.nf inside {0,1,3,7})) return 0;
        if (form == MEMBLOCK_VEC_FORM_MASK_LOAD && cfg.veew != 0) return 0;
        result.data_uop_num = (e < 8) ? 1 : e / 8;
        result.data_uop_numLsElem = 2;
        if (form == MEMBLOCK_VEC_FORM_WHOLE_REGISTER) result.data_uop_num = int'(cfg.nf) + 1;
        else if (form == MEMBLOCK_VEC_FORM_MASK_LOAD) result.data_uop_num = 1;
        else if (mode == MEMBLOCK_VEC_MODE_STRIDED) begin
            data_bytes = (e < 8) ? MEMBLOCK_DUT_VLEN * e / 64 : MEMBLOCK_DUT_VLEN / 8;
            result.data_uop_numLsElem = data_bytes / eew_b;
        end else if (mode == MEMBLOCK_VEC_MODE_INDEXED_UNORDERED ||
                     mode == MEMBLOCK_VEC_MODE_INDEXED_ORDERED) begin
            result.data_uop_num = ((e > l ? e : l) < 8) ? 1 : (e > l ? e : l) / 8;
            data_bytes = ((e > l ? e : l) < 8) ?
                         MEMBLOCK_DUT_VLEN * (e > l ? e : l) / 64 : MEMBLOCK_DUT_VLEN / 8;
            result.data_uop_numLsElem = data_bytes / ((e > l) ? eew_b : sew_b);
        end
        return result.data_uop_num inside {[1:8]} &&
               result.data_uop_numLsElem inside {[1:MEMBLOCK_DUT_MAX_LS_ELEM]};
    endfunction

    function int unsigned access_count();
        case (static_cfg.v_form)
            MEMBLOCK_VEC_FORM_WHOLE_REGISTER:
                return (int'(static_cfg.nf)+1) * (MEMBLOCK_DUT_VLEN/8) / (1 << static_cfg.veew);
            MEMBLOCK_VEC_FORM_MASK_LOAD: return (int'(static_cfg.vl)+7)/8;
            default: return int'(static_cfg.vl);
        endcase
    endfunction

    // 抽象职责：按元素坐标回读 uop 的 index 分片并计算完整相对偏移。
    // effective_only=0 用于保守范围（含 mask-off），=1 用于有效地址配对；不生成 flow。
    function bit get_access(input int unsigned element, input bit effective_only,
                            output memblock_vec_access_t access);
        int unsigned eew_b, sew_b, per_uop, fields;
        bit [63:0] index_value, index_mask;
        access = '{default:0};
        if (element >= access_count()) return 0;
        eew_b = 1 << static_cfg.veew;
        sew_b = 1 << static_cfg.vsew;
        if (effective_only && static_cfg.v_form != MEMBLOCK_VEC_FORM_MASK_LOAD &&
            static_cfg.v_form != MEMBLOCK_VEC_FORM_WHOLE_REGISTER &&
            (element < static_cfg.vstart || (!static_cfg.vm && !static_cfg.src_mask[element]))) return 0;
        access.element_idx = element;
        access.width_bytes = is_indexed() ? sew_b : eew_b;
        if (static_cfg.v_form == MEMBLOCK_VEC_FORM_MASK_LOAD) access.width_bytes = 1;
        if (is_indexed() || static_cfg.v_mode == MEMBLOCK_VEC_MODE_STRIDED)
            per_uop = layout.data_uop_numLsElem;
        else per_uop = (MEMBLOCK_DUT_VLEN/8) / access.width_bytes;
        access.vuopIdx = element / per_uop;
        if (access.vuopIdx >= uop.size()) return 0;
        if (is_indexed()) begin
            fields = MEMBLOCK_DUT_VLEN / (8 * eew_b);
            access.index_slot = element % fields;
            index_mask = (eew_b == 8) ? '1 : (64'd1 << (8*eew_b))-1;
            index_value = 64'(uop[access.vuopIdx].indexedSrc1 >> (access.index_slot*8*eew_b)) & index_mask;
            // 当前合法 index 受 guard 限制，拒绝无法由有符号地址中间值表示的手工输入。
            if (index_value[63]) return 0;
            access.offset = longint'(index_value);
        end else if (static_cfg.v_mode == MEMBLOCK_VEC_MODE_STRIDED)
            access.offset = longint'(element) * static_cfg.stride;
        else access.offset = longint'(element) * access.width_bytes;
        return 1;
    endfunction

    // 抽象职责：统一刷新宏级 layout 与保守相对地址跨度；index 必须已在 uop[] 固定。
    function void derive_vector_layout();
        memblock_vec_layout_t shape;
        memblock_vec_access_t access;
        longint signed hi;
        if (!derive_shape(static_cfg, static_cfg.v_form, static_cfg.v_mode, shape))
            `uvm_fatal("VEC_LAYOUT", "illegal static shape reached derive_vector_layout")
        layout = shape;
        for (int unsigned i=0; i<access_count(); i++) begin
            if (!get_access(i, 0, access))
                `uvm_fatal("VEC_LAYOUT", $sformatf("cannot map element=%0d to data-uop", i))
            hi = access.offset + access.width_bytes - 1;
            if (!layout.addr_span_valid || access.offset < layout.addr_offset_lo)
                layout.addr_offset_lo = access.offset;
            if (!layout.addr_span_valid || hi > layout.addr_offset_hi) layout.addr_offset_hi = hi;
            layout.addr_span_valid = 1;
        end
    endfunction

    // 抽象职责：地址回填前检查基地址、对齐类别、完整保守跨度及 64-bit 溢出。
    // 使用 128-bit 有符号中间值，避免负 stride 和反推基址在无符号算术中回绕。
    function bit check_base(input bit [63:0] base, input bit [63:0] main_lo,
                             input bit [63:0] main_hi);
        bit signed [127:0] lo, hi;
        if (base < main_lo || base > main_hi || ((base % 16 == 0) != base_aligned)) return 0;
        if (!layout.addr_span_valid) return 1;
        lo = $signed({64'b0,base}) + layout.addr_offset_lo;
        hi = $signed({64'b0,base}) + layout.addr_offset_hi;
        return lo >= $signed({64'b0,main_lo}) && hi <= $signed({64'b0,main_hi});
    endfunction

    function bit check_structure(input bit is_load, input memblock_uid_t uid);
        if (uop.size() != layout.data_uop_num || static_cfg.vtypeIllegal) return 0;
        if (layout.data_uop_num == 0 || layout.data_uop_num > 8 ||
            layout.data_uop_numLsElem == 0 || layout.data_uop_numLsElem > MEMBLOCK_DUT_MAX_LS_ELEM) return 0;
        for (int i=0; i<uop.size(); i++) begin
            if (uop[i].vuopIdx != i || uop[i].isVleff != (static_cfg.v_form == MEMBLOCK_VEC_FORM_FOF) ||
                uop[i].lastUop != (static_cfg.v_form != MEMBLOCK_VEC_FORM_FOF && i == uop.size()-1) ||
                uop[i].vecWen != is_load || uop[i].v0Wen || uop[i].vlWen ||
                uop[i].pdest != (is_load ? 1 + ((uid % 16)*8 + i) % 128 : 0)) return 0;
        end
        return 1;
    endfunction

    function bit [MEMBLOCK_DUT_VLEN-1:0] src_vl_payload();
        return MEMBLOCK_DUT_VLEN'(static_cfg.vl);
    endfunction
endclass
`endif
