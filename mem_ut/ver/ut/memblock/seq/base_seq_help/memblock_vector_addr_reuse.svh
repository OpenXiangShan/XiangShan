// 本文件只包含 dispatch base seq 的向量地址扩展实现，避免复制标量建表总控。
// 抽象职责：仅处理当前为向量的关系抽样、空参考方向回退和成功后参考消费。
// 当前标量返回 0，继续由原 apply_addr_reuse_window 执行原四项抽签。
function bit memblock_dispatch_base_sequence::try_mixed_addr_reuse(
    input main_control_transaction tr, input memblock_uid_t cur_uid,
    ref memblock_uid_t recent_load_uid_q[$], ref memblock_uid_t recent_store_uid_q[$]);
    memblock_addr_reuse_kind_e kind;
    memblock_vector_static_builder::weight_t weights[$];
    main_control_transaction ref_tr;
    memblock_uid_t ref_uid;
    bit make_load, ref_load, got_ref, success, consume;
    if (!is_vector_ls_main_tr(tr)) return 0;
    if (rand_weighted2(seq_csr_common::get_addr_reuse_en_1_wt(),
                      seq_csr_common::get_addr_reuse_en_0_wt()) != 0) return 1;
    make_load = tr.op_class == MEMBLOCK_OP_CLASS_V_LOAD;
    if (make_load) weights = '{seq_csr_common::get_addr_reuse_load_after_store_wt(),
                              seq_csr_common::get_addr_reuse_load_after_load_wt()};
    else weights = '{seq_csr_common::get_addr_reuse_store_after_store_wt(),
                     seq_csr_common::get_addr_reuse_store_after_load_wt()};
    ref_load = memblock_vector_static_builder::pick(weights) == 1;
    if (make_load) kind = ref_load ? MEMBLOCK_ADDR_REUSE_LOAD_AFTER_LOAD : MEMBLOCK_ADDR_REUSE_LOAD_AFTER_STORE;
    else kind = ref_load ? MEMBLOCK_ADDR_REUSE_STORE_AFTER_LOAD : MEMBLOCK_ADDR_REUSE_STORE_AFTER_STORE;
    tr.addr_reuse_record.attempted = 1;
    tr.addr_reuse_record.kind = kind;
    if (ref_load) got_ref = random_pick_recent_uid(recent_load_uid_q,ref_uid,0);
    else got_ref = random_pick_recent_uid(recent_store_uid_q,ref_uid,0);
    if (!got_ref) begin
        memblock_vector_static_builder::set_direction(tr,ref_load);
        memblock_vector_static_builder::generate_base(tr);
        tr.addr_reuse_record.reason = "empty_reference_queue";
        return 1;
    end
    ref_tr = data.get_main_transaction(ref_uid);
    apply_mixed_addr_reuse(tr,ref_tr,kind,success);
    consume = success && (kind == MEMBLOCK_ADDR_REUSE_LOAD_AFTER_LOAD ||
                          kind == MEMBLOCK_ADDR_REUSE_STORE_AFTER_STORE);
    if (consume) begin
        if (ref_load) begin
            foreach (recent_load_uid_q[i]) if (recent_load_uid_q[i] == ref_uid) begin
                recent_load_uid_q.delete(i); break;
            end
        end else begin
            foreach (recent_store_uid_q[i]) if (recent_store_uid_q[i] == ref_uid) begin
                recent_store_uid_q.delete(i); break;
            end
        end
    end
    return 1;
endfunction

// 抽象职责：在已抽中的一个旧 UID 内完成有效地址配对。向量/向量采用两段抽样，
// 不构造旧×新笛卡尔积；只枚举当前宏的至多 128 个访问位置，不扫描历史主表。
function void memblock_dispatch_base_sequence::apply_mixed_addr_reuse(
    input main_control_transaction tr, input main_control_transaction ref_tr,
    input memblock_addr_reuse_kind_e kind, output bit success);
    memblock_vec_access_t old_access, cur_access, old_candidates[$], cur_candidates[$];
    bit [63:0] targets[$], bases[$], target, base, main_lo, main_hi;
    bit signed [127:0] calculated;
    int chosen, size_bytes;
    bit cur_vec, old_vec, make_load;
    memblock_vec_reuse_record_t record;
    success = 0;
    cur_vec = is_vector_ls_main_tr(tr);
    old_vec = is_vector_ls_main_tr(ref_tr);
    main_lo = seq_csr_common::get_main_vaddr_base();
    main_hi = main_lo+seq_csr_common::get_main_vaddr_range()-1;
    make_load = kind == MEMBLOCK_ADDR_REUSE_LOAD_AFTER_LOAD || kind == MEMBLOCK_ADDR_REUSE_LOAD_AFTER_STORE;
    record = '{kind:MEMBLOCK_ADDR_REUSE_LOAD_AFTER_STORE,reason:"",default:0};
    record.attempted = 1; record.ref_valid = 1;
    record.ref_uid = ref_tr.uid; record.kind = kind;
    if (!cur_vec) begin
        // 保留当前标量访问宽度；只按关系改变方向，不继承向量 EEW 或 data-uop 位宽。
        // prefetch 的 64B 是提示范围，不是普通数据指令宽度；沿用标量关系的
        // 目标模板生成，再使用该合法 load/store 的宽度，不能构造 64B 标量 store。
        if (tr.op_class == MEMBLOCK_OP_CLASS_PREFETCH) begin
            tr.op_class = make_load ? MEMBLOCK_OP_CLASS_INT_LOAD : MEMBLOCK_OP_CLASS_STORE;
            apply_minimal_op_template(tr);
        end
        size_bytes = derive_size_bytes(tr.op_class,tr.fuOpType);
        if (size_bytes == 0) `uvm_fatal("VEC_REUSE", "current scalar has no access width")
        tr.op_class = make_load ? MEMBLOCK_OP_CLASS_INT_LOAD : MEMBLOCK_OP_CLASS_STORE;
        apply_op_class_template(tr,choose_fuop_by_op_class_and_size(tr.op_class,size_bytes,"scalar/vector reuse"));
    end
    if (old_vec) begin
        for (int unsigned i=0;i<ref_tr.vec_table.access_count();i++) begin
            if (!ref_tr.vec_table.get_access(i,1,old_access)) continue;
            calculated = $signed({64'b0,ref_tr.src_0}) + old_access.offset;
            if (calculated < $signed({64'b0,main_lo}) || calculated > $signed({64'b0,main_hi})) continue;
            target = calculated[63:0];
            if (!cur_vec) begin
                calculated = $signed({64'b0,target}) + size_bytes-1;
                if (calculated > $signed({64'b0,main_hi})) continue;
                if (seq_csr_common::get_boundary_profile_gen_en() &&
                    (!boundary_profile_supported_for_fuop(tr.op_class,tr.fuOpType,
                         classify_boundary_profile(target,size_bytes),size_bytes) ||
                     (tr.op_class == MEMBLOCK_OP_CLASS_STORE &&
                      classify_boundary_profile(target,size_bytes) == MEMBLOCK_BOUNDARY_PROFILE_CROSS_8B_WITHIN_16B &&
                      !seq_csr_common::get_store_cross_8b_within_16b_en()))) continue;
            end
            targets.push_back(target); old_candidates.push_back(old_access);
        end
    end else if (ref_tr.op_class != MEMBLOCK_OP_CLASS_PREFETCH) begin
        targets.push_back(ref_tr.src_0+main_control_transaction::sign_extend_imm12(ref_tr.imm));
        old_candidates.push_back('{default:0});
    end
    record.reason = "no_effective_reference";
    if (targets.size() != 0) begin
        chosen = $urandom_range(targets.size()-1);
        target = targets[chosen];
        record.target_vaddr = target;
        record.ref_element = old_candidates[chosen].element_idx;
        if (!cur_vec) begin
            tr.src_0 = target; tr.imm = 0; tr.update_vaddr(); success = 1;
        end else begin
            for (int unsigned i=0;i<tr.vec_table.access_count();i++) begin
                if (!tr.vec_table.get_access(i,1,cur_access)) continue;
                calculated = $signed({64'b0,target}) - cur_access.offset;
                if (calculated < 0 || calculated > $signed({64'b0,64'hffffffffffffffff})) continue;
                base = calculated[63:0];
                if (!tr.vec_table.check_base(base,main_lo,main_hi)) continue;
                bases.push_back(base); cur_candidates.push_back(cur_access);
            end
            if (bases.size() != 0) begin
                chosen = $urandom_range(bases.size()-1);
                tr.src_0 = bases[chosen]; tr.imm = 0; tr.update_vaddr();
                record.cur_element = cur_candidates[chosen].element_idx;
                success = 1;
            end
            record.reason = "no_legal_current_pair";
        end
    end
    if (success) begin
        record.success = 1; record.reason = "paired_effective_access";
        validate_main_table_entry(tr,"mixed address reuse");
    end else if (!cur_vec) begin
        apply_legal_addr_template(tr);
        if (seq_csr_common::get_boundary_profile_gen_en()) begin
            tr.boundary_profile = MEMBLOCK_BOUNDARY_PROFILE_ALIGNED;
            tr.boundary_size_bytes = size_bytes;
            apply_boundary_addr_template(tr,tr.boundary_profile,size_bytes);
        end
    end else if (old_vec) begin
        // 放弃当前未发布候选，沿用同一 UID/ROB 重建一次向量；新候选不再次尝试复用。
        // 重建函数的合法候选池无解时直接报配置错误，不通过无限重试掩盖约束错误。
        memblock_vector_static_builder::build(tr);
        record.reason = {record.reason,";current_candidate_regenerated"};
    end
    // 当前向量/旧标量失败保留基础地址；其余失败均不消费参考 UID。
    tr.addr_reuse_record = record;
endfunction
