`ifndef MEMBLOCK_VECTOR_STATIC_BUILDER__SV
`define MEMBLOCK_VECTOR_STATIC_BUILDER__SV
// 抽象职责：供 dispatch base seq 调用的构建期纯 helper。消费公共配置，生成一条
// 宏指令的静态字段、data-uop 和合法基础地址；不建立 runtime/status/LSQ owner。
class memblock_vector_static_builder;
    typedef struct packed {
        memblock_vec_form_e form;
        memblock_vec_mode_e mode;
    } form_candidate_t;
    typedef bit [63:0] weight_t;

    // 抽象职责：按 64-bit 权重均匀抽样，明确拒绝全零及乘加溢出；不隐式改变概率。
    static function int pick(input weight_t weights[$]);
        weight_t total, draw, upto;
        total = 0;
        foreach (weights[i]) begin
            if (weights[i] > ('1 - total)) `uvm_fatal("VEC_CFG", "weight sum overflows 64 bits")
            total += weights[i];
        end
        if (total == 0) `uvm_fatal("VEC_CFG", "legal candidate weights are all zero")
        // rejection sampling 避免取模偏差；只拒绝 64-bit 随机域不足一个完整周期的尾部。
        do draw = {$urandom(),$urandom()}; while (draw < ((64'd0-total) % total));
        draw %= total;
        upto = 0;
        foreach (weights[i]) begin
            upto += weights[i];
            if (draw < upto) return i;
        end
        return -1;
    endfunction

    static function weight_t product(input weight_t a, input weight_t b);
        if (b != 0 && a > (64'hffffffffffffffff/b))
            `uvm_fatal("VEC_CFG", "candidate weight product overflows 64 bits")
        return a*b;
    endfunction

    static function bit [63:0] uniform64(input bit [63:0] lo, input bit [63:0] hi);
        weight_t n, draw;
        if (hi < lo) `uvm_fatal("VEC_CFG", "empty integer interval")
        n = hi-lo+1;
        do draw = {$urandom(),$urandom()}; while (n != 0 && draw < ((64'd0-n) % n));
        return n == 0 ? draw : lo + draw % n;
    endfunction

    static function bit [MEMBLOCK_DUT_VLEN-1:0] random_source();
        return {$urandom(),$urandom(),$urandom(),$urandom()};
    endfunction

    static function bit [8:0] opcode(input main_control_transaction tr);
        bit [8:0] op;
        op = tr.op_class == MEMBLOCK_OP_CLASS_V_LOAD ? 9'b01_00_00000 : 9'b10_00_00000;
        op[6:5] = 2'(tr.vec_table.static_cfg.v_mode);
        case (tr.vec_table.static_cfg.v_form)
            MEMBLOCK_VEC_FORM_WHOLE_REGISTER: op[4:0] = 5'b01000;
            MEMBLOCK_VEC_FORM_MASK_LOAD: op[4:0] = 5'b01011;
            MEMBLOCK_VEC_FORM_FOF: op[4:0] = 5'b10000;
            default: op[4:0] = '0;
        endcase
        return op;
    endfunction

    // 抽象职责：保持已选 load/store 方向，在合法 form/mode 联合池中选择宏形式。
    static function void choose_form(input main_control_transaction tr,
                                     input memblock_vector_gen_cfg_t cfg);
        form_candidate_t candidates[$], candidate;
        weight_t weights[$], fw[4], mw[4], w;
        fw = '{cfg.vec_form_normal_wt,cfg.vec_form_whole_register_wt,
               cfg.vec_form_mask_load_wt,cfg.vec_form_fof_wt};
        mw = '{cfg.vec_mode_unit_stride_wt,cfg.vec_mode_indexed_unordered_wt,
               cfg.vec_mode_strided_wt,cfg.vec_mode_indexed_ordered_wt};
        for (int f=0; f<4; f++) for (int m=0; m<4; m++) begin
            if (f != 0 && m != 0) continue;
            if (tr.op_class == MEMBLOCK_OP_CLASS_V_STORE && f == 3) continue;
            if (tr.op_class == MEMBLOCK_OP_CLASS_V_STORE && f == 2) fw[2] = cfg.vec_form_mask_store_wt;
            w = product(fw[f],mw[m]);
            if (w == 0) continue;
            candidate.form = memblock_vec_form_e'(f+1);
            candidate.mode = memblock_vec_mode_e'(m);
            candidates.push_back(candidate); weights.push_back(w);
        end
        if (candidates.size() == 0) `uvm_fatal("VEC_CFG", "no legal form/mode for selected vector direction")
        candidate = candidates[pick(weights)];
        tr.vec_table.static_cfg.v_form = candidate.form;
        tr.vec_table.static_cfg.v_mode = candidate.mode;
    endfunction

    // 抽象职责：按宏形式预筛 VTYPE 候选，统一复用 shape 公式，再按三元组乘积权重选择。
    static function void choose_vtype(input memblock_vector_table vec,
                                      input memblock_vector_gen_cfg_t cfg,
                                      input bit is_load);
        memblock_vec_static_cfg_t candidates[$], candidate;
        memblock_vec_layout_t shape;
        weight_t weights[$], sw[4], ew[4], lw[8], w;
        sw = '{cfg.vec_vsew_e8_wt,cfg.vec_vsew_e16_wt,cfg.vec_vsew_e32_wt,cfg.vec_vsew_e64_wt};
        ew = '{cfg.vec_veew_e8_wt,cfg.vec_veew_e16_wt,cfg.vec_veew_e32_wt,cfg.vec_veew_e64_wt};
        lw = '{cfg.vec_vlmul_m1_wt,cfg.vec_vlmul_m2_wt,cfg.vec_vlmul_m4_wt,cfg.vec_vlmul_m8_wt,
               0,cfg.vec_vlmul_mf8_wt,cfg.vec_vlmul_mf4_wt,cfg.vec_vlmul_mf2_wt};
        for (int s=0;s<4;s++) for (int e=0;e<4;e++) for (int l=0;l<8;l++) begin
            w = product(product(sw[s],ew[e]),lw[l]);
            if (w == 0) continue;
            // whole-register store 的 ISA 形式为 vs{1,2,4,8}r.v，EEW 固定为 8。
            if (!is_load && vec.static_cfg.v_form == MEMBLOCK_VEC_FORM_WHOLE_REGISTER && e != 0) continue;
            candidate = vec.static_cfg;
            candidate.vsew = 2'(s); candidate.veew = 2'(e); candidate.vlmul = 3'(l);
            if (!memblock_vector_table::derive_shape(candidate,vec.static_cfg.v_form,vec.static_cfg.v_mode,shape)) continue;
            if (vec.is_indexed() && cfg.vec_addr_guard_bytes < (1 << s)) continue;
            candidates.push_back(candidate); weights.push_back(w);
        end
        if (candidates.size() == 0) `uvm_fatal("VEC_CFG", "no legal VTYPE for selected macro form")
        vec.static_cfg = candidates[pick(weights)];
        if (!memblock_vector_table::derive_shape(vec.static_cfg,vec.static_cfg.v_form,vec.static_cfg.v_mode,shape))
            `uvm_fatal("VEC_CFG", "selected VTYPE lost its shape")
        vec.layout = shape;
    endfunction

    static function void generate_mask(input memblock_vector_table vec,
                                       input memblock_vector_gen_cfg_t cfg);
        weight_t weights[$];
        int pattern, density;
        vec.static_cfg.src_mask = '1;
        vec.static_cfg.vm = 1;
        if (vec.static_cfg.v_form != MEMBLOCK_VEC_FORM_NORMAL && vec.static_cfg.v_form != MEMBLOCK_VEC_FORM_FOF) return;
        weights = '{cfg.vec_vm_unmasked_wt,cfg.vec_vm_masked_wt};
        vec.static_cfg.vm = (pick(weights) == 0);
        if (vec.static_cfg.vm) return;
        weights = '{cfg.vec_mask_all_on_wt,cfg.vec_mask_all_off_wt,cfg.vec_mask_dense_wt,
                    cfg.vec_mask_sparse_wt,cfg.vec_mask_random_wt};
        pattern = pick(weights);
        if (pattern == 0) return;
        if (pattern == 1) begin vec.static_cfg.src_mask = '0; return; end
        density = pattern == 2 ? 75 : pattern == 3 ? 25 : 50;
        for (int i=0;i<vec.static_cfg.vl;i++) vec.static_cfg.src_mask[i] = ($urandom_range(99) < density);
    endfunction

    // 抽象职责：在 guard 和倍数范围交集中选择 stride。用余数族计数直接抽样，
    // 不遍历可能很大的倍数区间；非对齐池为空时按需求使用对齐池。
    static function void generate_stride(input memblock_vector_table vec,
                                         input memblock_vector_gen_cfg_t cfg);
        weight_t weights[$], counts[$], available;
        longint unsigned low, high, cap, k_lo, k_hi, aligned_n, unaligned_n;
        longint unsigned residue_counts[8], magnitude;
        int eew_b, sign_kind, alignment, residue;
        eew_b = 1 << vec.static_cfg.veew;
        weights = '{cfg.vec_stride_zero_wt,cfg.vec_stride_pos_wt,cfg.vec_stride_neg_wt};
        sign_kind = pick(weights);
        if (sign_kind == 0) begin vec.static_cfg.stride = 0; return; end
        low = longint'(cfg.vec_stride_min_eew_mult)*eew_b;
        high = longint'(cfg.vec_stride_max_eew_mult)*eew_b;
        cap = high;
        if (vec.static_cfg.vl > 0) begin
            if (cfg.vec_addr_guard_bytes < eew_b-1) `uvm_fatal("VEC_CFG", "stride guard too small")
            if (vec.static_cfg.vl > 1)
                cap = (longint'(cfg.vec_addr_guard_bytes)-eew_b+1)/(vec.static_cfg.vl-1);
        end
        if (high > cap) high = cap;
        aligned_n = high >= low ? high/eew_b - (low+eew_b-1)/eew_b + 1 : 0;
        unaligned_n = 0;
        for (int r=1;r<eew_b;r++) begin
            residue_counts[r] = 0;
            if (high < low+r) continue;
            k_lo = cfg.vec_stride_min_eew_mult;
            k_hi = (high-r)/eew_b;
            if (k_hi >= cfg.vec_stride_max_eew_mult) k_hi = cfg.vec_stride_max_eew_mult-1;
            if (k_hi >= k_lo) residue_counts[r] = k_hi-k_lo+1;
            unaligned_n += residue_counts[r];
        end
        if (aligned_n == 0 && unaligned_n == 0) `uvm_fatal("VEC_CFG", "no stride candidate within guard")
        weights = '{cfg.vec_stride_aligned_wt,cfg.vec_stride_unaligned_wt};
        alignment = pick(weights);
        if (alignment == 1 && unaligned_n == 0) alignment = 0;
        else if (alignment == 0 && aligned_n == 0) alignment = 1;
        if (alignment == 0) magnitude = uniform64((low+eew_b-1)/eew_b,high/eew_b)*eew_b;
        else begin
            for (int r=1;r<eew_b;r++) counts.push_back(residue_counts[r]);
            residue = pick(counts)+1;
            k_hi = (high-residue)/eew_b;
            if (k_hi >= cfg.vec_stride_max_eew_mult) k_hi = cfg.vec_stride_max_eew_mult-1;
            magnitude = uniform64(cfg.vec_stride_min_eew_mult,k_hi)*eew_b+residue;
        end
        vec.static_cfg.stride = sign_kind == 1 ? longint'(magnitude) : -longint'(magnitude);
    endfunction

    // 抽象职责：读取 layout 连续展开 D 个 data-uop，index 先生成寄存器分片再分配，
    // 数据侧主导时共享相同 index 寄存器分片，元素坐标仍由全局序号确定。
    static function void build_uops(input main_control_transaction tr,
                                    input memblock_vector_gen_cfg_t cfg);
        memblock_vector_table vec;
        bit [MEMBLOCK_DUT_VLEN-1:0] index_regs[8];
        bit [63:0] max_index, field_max, value;
        int index_bits, fields, step, first_element, reg_idx;
        vec = tr.vec_table;
        vec.uop = new[vec.layout.data_uop_num];
        if (vec.is_indexed()) begin
            index_bits = 8 << vec.static_cfg.veew;
            fields = MEMBLOCK_DUT_VLEN/index_bits;
            field_max = index_bits == 64 ? '1 : (64'd1 << index_bits)-1;
            max_index = longint'(cfg.vec_addr_guard_bytes) - (1 << vec.static_cfg.vsew) + 1;
            if (max_index > field_max) max_index = field_max;
            step = cfg.vec_index_aligned_wt ? (1 << vec.static_cfg.vsew) : 1;
            for (int r=0;r<8;r++) begin
                index_regs[r] = '0;
                for (int j=0;j<fields;j++) begin
                    value = uniform64(0,max_index/step)*step;
                    // 有序重复地址 [8,0,8,4]，以及非对齐部分重叠 [0,1,0,1]。
                    if (cfg.vec_index_profile == 1) begin
                        if (max_index < 8) `uvm_fatal("VEC_CFG","index profile exceeds guard")
                        case ((r*fields+j)%4)
                            0,2: value = 8;
                            1: value = 0;
                            3: value = 4;
                        endcase
                    end else if (cfg.vec_index_profile == 2) begin
                        if (max_index < 1) `uvm_fatal("VEC_CFG","index profile exceeds guard")
                        value = (r*fields+j)%2;
                    end
                    index_regs[r] |= MEMBLOCK_DUT_VLEN'(value) << (j*index_bits);
                end
            end
        end
        foreach (vec.uop[i]) begin
            vec.uop[i] = '0;
            vec.uop[i].vuopIdx = MEMBLOCK_DUT_UOP_IDX_W'(i);
            vec.uop[i].lastUop = vec.static_cfg.v_form != MEMBLOCK_VEC_FORM_FOF && i == vec.uop.size()-1;
            vec.uop[i].isVleff = vec.static_cfg.v_form == MEMBLOCK_VEC_FORM_FOF;
            vec.uop[i].src2 = random_source();
            if (vec.is_indexed()) begin
                first_element = i*vec.layout.data_uop_numLsElem;
                reg_idx = first_element/fields;
                vec.uop[i].indexedSrc1 = index_regs[reg_idx];
            end
            if (cfg.vec_uop_send_pri_en && vec.static_cfg.v_mode != MEMBLOCK_VEC_MODE_INDEXED_ORDERED)
                vec.uop[i].uop_send_pri = $urandom_range(100);
        end
        set_direction(tr,tr.op_class == MEMBLOCK_OP_CLASS_V_LOAD);
    endfunction

    // 抽象职责：空参考时仅改变当前向量方向；FOF/mask 先去特殊属性，再直接构造目标方向。
    // 重新派生 layout/标签，不随机 stride/index 或源数据，始终保持当前为向量。
    static function void set_direction(input main_control_transaction tr, input bit make_load);
        memblock_vector_table vec;
        memblock_vec_layout_t converted_shape;
        memblock_vector_gen_cfg_t gen;
        gen = seq_csr_common::get_vector_gen_cfg();
        vec = tr.vec_table;
        if (!make_load && (vec.static_cfg.v_form == MEMBLOCK_VEC_FORM_FOF ||
            (vec.static_cfg.v_form == MEMBLOCK_VEC_FORM_MASK_LOAD &&
             gen.vec_form_mask_store_wt == 0))) begin
            vec.static_cfg.v_form = MEMBLOCK_VEC_FORM_NORMAL;
            vec.static_cfg.v_mode = MEMBLOCK_VEC_MODE_UNIT_STRIDE;
        end
        if (!make_load && vec.static_cfg.v_form == MEMBLOCK_VEC_FORM_WHOLE_REGISTER)
            vec.static_cfg.veew = 0;
        tr.op_class = make_load ? MEMBLOCK_OP_CLASS_V_LOAD : MEMBLOCK_OP_CLASS_V_STORE;
        tr.fuType = make_load ? MEMBLOCK_FUTYPE_VLDU : MEMBLOCK_FUTYPE_VSTU;
        tr.lsq_flow = make_load ? MEMBLOCK_LSQ_FLOW_LOAD : MEMBLOCK_LSQ_FLOW_STORE;
        tr.fuOpType = opcode(tr);
        if (!memblock_vector_table::derive_shape(vec.static_cfg,vec.static_cfg.v_form,vec.static_cfg.v_mode,converted_shape)) begin
            // whole store 固定 EEW=8 后，极小 fractional LMUL 的原 VTYPE 可能超出
            // 框架 EMUL 域；沿用同一形式/NF，在目标方向合法池内重新选择 VTYPE。
            if (!make_load && vec.static_cfg.v_form == MEMBLOCK_VEC_FORM_WHOLE_REGISTER) begin
                choose_vtype(vec,seq_csr_common::get_vector_gen_cfg(),0);
                converted_shape = vec.layout;
            end else
                `uvm_fatal("VEC_CFG", "direction conversion has no legal shape")
        end
        if (vec.uop.size() != converted_shape.data_uop_num) begin
            vec.layout = converted_shape;
            build_uops(tr,seq_csr_common::get_vector_gen_cfg());
            return;
        end
        if (!make_load) begin vec.static_cfg.vma = 0; vec.static_cfg.vta = 0; end
        foreach (vec.uop[i]) begin
            vec.uop[i].lastUop = vec.static_cfg.v_form != MEMBLOCK_VEC_FORM_FOF && i == vec.uop.size()-1;
            vec.uop[i].isVleff = vec.static_cfg.v_form == MEMBLOCK_VEC_FORM_FOF;
            vec.uop[i].vecWen = make_load;
            vec.uop[i].v0Wen = 0; vec.uop[i].vlWen = 0;
            vec.uop[i].pdest = make_load ? 8'(1+((tr.uid%16)*8+i)%128) : 0;
        end
        vec.derive_vector_layout();
        tr.numLsElem = memblock_num_ls_elem_t'(vec.layout.data_uop_numLsElem);
    endfunction

    static function void generate_base(input main_control_transaction tr);
        bit [63:0] lo, hi, base;
        memblock_vector_gen_cfg_t cfg;
        cfg = seq_csr_common::get_vector_gen_cfg();
        lo = seq_csr_common::get_main_vaddr_base() + cfg.vec_addr_guard_bytes;
        hi = seq_csr_common::get_main_vaddr_base() + seq_csr_common::get_main_vaddr_range()-1-cfg.vec_addr_guard_bytes;
        if (tr.vec_table.base_aligned) base = uniform64((lo+15)/16,hi/16)*16;
        else begin
            // 非对齐池只拒绝 1/16 的整数，不改变其余地址的均匀分布。
            do base = uniform64(lo,hi); while (base%16 == 0);
        end
        if (!tr.vec_table.check_base(base,seq_csr_common::get_main_vaddr_base(),
            seq_csr_common::get_main_vaddr_base()+seq_csr_common::get_main_vaddr_range()-1))
            `uvm_fatal("VEC_CFG", "generated vector address exceeds MAIN; check guard/static span")
        tr.src_0 = base; tr.imm = 0; tr.update_vaddr();
    endfunction

    static function void build(input main_control_transaction tr);
        memblock_vector_gen_cfg_t cfg;
        weight_t weights[$];
        int nf_values[4];
        cfg = seq_csr_common::get_vector_gen_cfg();
        tr.vec_table = memblock_vector_table::type_id::create("vec_table");
        choose_form(tr,cfg);
        if (tr.vec_table.static_cfg.v_form == MEMBLOCK_VEC_FORM_WHOLE_REGISTER) begin
            weights = '{cfg.vec_whole_nf_1reg_wt,cfg.vec_whole_nf_2reg_wt,
                        cfg.vec_whole_nf_4reg_wt,cfg.vec_whole_nf_8reg_wt};
            nf_values = '{0,1,3,7};
            tr.vec_table.static_cfg.nf = 3'(nf_values[pick(weights)]);
        end
        choose_vtype(tr.vec_table,cfg,tr.op_class == MEMBLOCK_OP_CLASS_V_LOAD);
        if (tr.vec_table.static_cfg.v_form != MEMBLOCK_VEC_FORM_WHOLE_REGISTER)
            tr.vec_table.static_cfg.vl = 8'($urandom_range(tr.vec_table.layout.vlmax));
        // 定向配置仅改变向量静态输入，不另取随机数。保留实际 vl 与起点供 RM 独立核验。
        if (cfg.vec_vstart_profile > 3 || cfg.vec_index_profile > 2 || cfg.vec_vl_profile > 2)
            `uvm_fatal("VEC_CFG","invalid vector profile")
        if (tr.vec_table.static_cfg.v_form != MEMBLOCK_VEC_FORM_WHOLE_REGISTER) begin
            if (cfg.vec_vl_profile == 1) tr.vec_table.static_cfg.vl = 8'(tr.vec_table.layout.vlmax);
            if (cfg.vec_vl_profile == 2) begin
                int unsigned edges[8];
                edges = '{0,1,7,8,9,15,16,17};
                if (tr.vec_table.layout.vlmax < 17) `uvm_fatal("VEC_CFG","VL boundary profile requires VLMAX >= 17")
                tr.vec_table.static_cfg.vl = 8'(edges[tr.uid%8]);
            end
        end
        if (tr.vec_table.static_cfg.v_form == MEMBLOCK_VEC_FORM_NORMAL) begin
            case (cfg.vec_vstart_profile)
                1: tr.vec_table.static_cfg.vstart = tr.vec_table.static_cfg.vl / 2;
                2: tr.vec_table.static_cfg.vstart = tr.vec_table.static_cfg.vl;
                3: tr.vec_table.static_cfg.vstart = tr.vec_table.static_cfg.vl + 1;
                default: ;
            endcase
        end
        generate_mask(tr.vec_table,cfg);
        if (tr.op_class == MEMBLOCK_OP_CLASS_V_LOAD &&
            (tr.vec_table.static_cfg.v_form == MEMBLOCK_VEC_FORM_NORMAL || tr.vec_table.static_cfg.v_form == MEMBLOCK_VEC_FORM_FOF)) begin
            weights = '{cfg.vec_vma_undisturbed_wt,cfg.vec_vma_agnostic_wt};
            tr.vec_table.static_cfg.vma = 1'(pick(weights));
            weights = '{cfg.vec_vta_undisturbed_wt,cfg.vec_vta_agnostic_wt};
            tr.vec_table.static_cfg.vta = 1'(pick(weights));
        end
        if (tr.vec_table.static_cfg.v_mode == MEMBLOCK_VEC_MODE_STRIDED) generate_stride(tr.vec_table,cfg);
        weights = '{cfg.vec_base_aligned_wt,cfg.vec_base_unaligned_wt};
        tr.vec_table.base_aligned = (pick(weights) == 0);
        build_uops(tr,cfg);
        tr.boundary_profile = MEMBLOCK_BOUNDARY_PROFILE_UNKNOWN;
        tr.boundary_size_bytes = 0;
        generate_base(tr);
    endfunction
endclass
`endif
