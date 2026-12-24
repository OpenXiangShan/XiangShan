`ifndef MEMBLOCK_VECTOR_RM_STAGE_VSEQ__SV
`define MEMBLOCK_VECTOR_RM_STAGE_VSEQ__SV

// 真实RTL阶段验收：沿用正式发射/反馈/收尾，独立核验9.5.2计划后再显式消费留存。
// 在tc_pkg包含以使用已定义的env类型；不改变被测RM，不做完整Load/Store架构比较。
class memblock_vector_rm_stage_vseq extends memblock_dispatch_real_smoke_vseq;
    `uvm_object_utils(memblock_vector_rm_stage_vseq)
    int unsigned checks;
    int unsigned cross16_bytes;
    // 本次真实终态按方向/形式/模式累计；零权重或建表成功不能代替实际命中。
    int unsigned type_count[2][5][4];

    function new(string name = "memblock_vector_rm_stage_vseq"); super.new(name); endfunction

    // 各阶段消费者扩展自己的独立验收，原第一至第三节入口不自动冒充取数检查。
    virtual function void prepare_memory_stage(input memblock_vector_rm rm); endfunction
    virtual function bit uses_production_comparison(); return 0; endfunction
    virtual function void check_scalar_memory(input memblock_vector_rm rm,
        input main_control_transaction tr); endfunction
    virtual task check_memory_stage(input memblock_vector_rm rm,
        input memblock_vector_rm::task_view_t item); endtask
    virtual function void audit_memory_stage(input memblock_vector_rm rm); endfunction

    function void require_stage(input bit condition, input string message);
        checks++;
        if (!condition) `uvm_fatal("VEC_RM_STAGE", message)
    endfunction

    // 测试侧oracle不调用生产get_access/build/map/publish；按输入字节和架构位置独立核验。
    function void check_load_plan(input memblock_vector_rm::task_view_t item,
                                  input memblock_vector_rm::access_plan_t plan,
                                  input memblock_rm_readonly_api::vector_static_view_t input_view);
        memblock_vec_static_cfg_t cfg;
        memblock_vector_rm::access_position_t pos;
        memblock_vector_rm::position_kind_e kind;
        memblock_vector_rm::position_result_e policy;
        int unsigned width, total, body_count, bytes_per_reg, active, candidate, owner, slot, per_data;
        bit whole, mask_load, indexed, body;
        bit [63:0] index_value, expected_va;
        bit signed [127:0] offset, index_wide, stride_wide;
        cfg = input_view.cfg;
        bytes_per_reg = MEMBLOCK_DUT_VLEN / 8;
        whole = cfg.v_form == MEMBLOCK_VEC_FORM_WHOLE_REGISTER;
        mask_load = cfg.v_form == MEMBLOCK_VEC_FORM_MASK_LOAD;
        indexed = cfg.v_mode inside {MEMBLOCK_VEC_MODE_INDEXED_ORDERED, MEMBLOCK_VEC_MODE_INDEXED_UNORDERED};
        width = mask_load ? 1 : 1 << (indexed ? cfg.vsew : cfg.veew);
        body_count = whole ? (int'(cfg.nf) + 1) * bytes_per_reg / width :
                     mask_load ? (int'(cfg.vl) + 7) / 8 : int'(cfg.vl);
        total = whole ? body_count : mask_load ? bytes_per_reg :
                (input_view.vlmax > bytes_per_reg / width ? input_view.vlmax : bytes_per_reg / width);
        require_stage(plan.uid == item.uid && plan.table_generation == item.table_generation &&
                      plan.kind == memblock_vector_rm::VECTOR_TASK_LOAD &&
                      plan.form == cfg.v_form && plan.mode == cfg.v_mode && plan.input_vl == cfg.vl &&
                      plan.data_uop_num == input_view.data_uop_num &&
                      plan.lsq_flow_reservation == input_view.lsq_flow_reservation &&
                      plan.ordered == (cfg.v_mode == MEMBLOCK_VEC_MODE_INDEXED_ORDERED) &&
                      plan.fof == (cfg.v_form == MEMBLOCK_VEC_FORM_FOF) && plan.positions.size() == total,
                      $sformatf("uid=%0d wrong published plan header/range", item.uid));
        active = 0;
        candidate = 0;
        for (int unsigned i = 0; i < total; i++) begin
            pos = plan.positions[i];
            if (!whole && cfg.vl == 0) begin
                kind = memblock_vector_rm::VECTOR_POSITION_NO_BODY;
                policy = memblock_vector_rm::VECTOR_RESULT_NO_UPDATE;
            end else if (i >= body_count) begin
                kind = memblock_vector_rm::VECTOR_POSITION_TAIL;
                policy = (mask_load || cfg.vta) ? memblock_vector_rm::VECTOR_RESULT_OLD_OR_ONES :
                                                memblock_vector_rm::VECTOR_RESULT_KEEP_OLD;
            end else if (!whole && !mask_load && !cfg.vm && !cfg.src_mask[i]) begin
                kind = memblock_vector_rm::VECTOR_POSITION_MASK_OFF;
                policy = cfg.vma ? memblock_vector_rm::VECTOR_RESULT_OLD_OR_ONES :
                                   memblock_vector_rm::VECTOR_RESULT_KEEP_OLD;
            end else begin
                kind = cfg.v_form == MEMBLOCK_VEC_FORM_FOF ? memblock_vector_rm::VECTOR_POSITION_FOF_CANDIDATE :
                                                           memblock_vector_rm::VECTOR_POSITION_ACTIVE;
                policy = memblock_vector_rm::VECTOR_RESULT_MEMORY;
            end
            body = kind inside {memblock_vector_rm::VECTOR_POSITION_ACTIVE,
                                memblock_vector_rm::VECTOR_POSITION_FOF_CANDIDATE,
                                memblock_vector_rm::VECTOR_POSITION_MASK_OFF};
            if (kind == memblock_vector_rm::VECTOR_POSITION_ACTIVE) active++;
            if (kind == memblock_vector_rm::VECTOR_POSITION_FOF_CANDIDATE) candidate++;
            require_stage(pos.position_idx == i && pos.width_bytes == width && pos.kind == kind &&
                          pos.result_policy == policy && pos.coord == (mask_load ? memblock_vector_rm::VECTOR_COORD_MASK_BYTE :
                                                                                 memblock_vector_rm::VECTOR_COORD_ELEMENT) &&
                          pos.needs_memory == (policy == memblock_vector_rm::VECTOR_RESULT_MEMORY) &&
                          pos.result_valid && pos.result_reg == (i * width) / bytes_per_reg &&
                          pos.result_byte == (i * width) % bytes_per_reg &&
                          pos.va_valid == pos.needs_memory && pos.source_valid == body &&
                          pos.index_valid == (indexed && body),
                          $sformatf("uid=%0d position=%0d wrong class/result/validity", item.uid, i));
            require_stage(!pos.write_data_valid && pos.write_source_byte == 0 && pos.write_data == 0,
                          "Load plan fabricated Store write data");
            if (!body) begin
                require_stage(pos.contributing_data_uops == 0 && pos.vaddr == 0 && pos.byte_offset == 0,
                              "inactive position fabricated memory/source");
                continue;
            end
            per_data = (indexed || cfg.v_mode == MEMBLOCK_VEC_MODE_STRIDED) ?
                       input_view.lsq_flow_reservation : bytes_per_reg / width;
            owner = i / per_data;
            require_stage(owner < input_view.data_uops.size() && pos.source_data_uop == owner &&
                          pos.contributing_data_uops == (8'b1 << owner), "wrong source DATA or contribution bit");
            index_value = 0;
            if (indexed) begin
                slot = i % (bytes_per_reg / (1 << cfg.veew));
                // 用逐字节拼装而非生产helper的移位/掩码表达，检查零扩展及分片来源。
                for (int b = 0; b < (1 << cfg.veew); b++)
                    index_value[b * 8 +: 8] = input_view.data_uops[owner].indexedSrc1[(slot * (1 << cfg.veew) + b) * 8 +: 8];
                require_stage(pos.index_slot == slot && pos.index_width_bytes == (1 << cfg.veew) &&
                              pos.index_value == index_value, "wrong index slot/value/width");
            end
            if (!pos.needs_memory) begin
                require_stage(pos.vaddr == 0 && pos.byte_offset == 0, "mask-off position has an address");
                continue;
            end
            index_wide = i;
            stride_wide = $signed(cfg.stride);
            offset = indexed ? $signed({64'b0, index_value}) :
                     cfg.v_mode == MEMBLOCK_VEC_MODE_STRIDED ? index_wide * stride_wide : index_wide * width;
            expected_va = input_view.base_addr + offset[63:0];
            require_stage(pos.vaddr == expected_va && pos.byte_offset == offset,
                          $sformatf("uid=%0d position=%0d incorrect VA/offset", item.uid, i));
        end
        require_stage(plan.active_access_count == active && plan.candidate_access_count == candidate,
                      "wrong active/candidate counts");
    endfunction

    // 独立核验PA：从原始PTE的PPN和页级别拼接，不使用生产翻译返回的resolved PPN。
    function void check_addresses(input memblock_vector_rm rm,
        input memblock_vector_rm::task_view_t item,
        input memblock_vector_rm::access_plan_t plan,
        input memblock_rm_readonly_api::vector_retained_view_t retained);
        memblock_vector_rm::address_candidate_t candidate;
        memblock_vector_rm::address_byte_t actual_byte;
        memblock_rm_readonly_api ro;
        memblock_rm_readonly_api::tlb_entry_view_t entry;
        memblock_rm_readonly_api::tlb_request_context_view_t ctx, page_ctx;
        bit [63:0] expected_va, expected_pa;
        bit [43:0] ppn;
        bit [23:0] expected_exception;
        int unsigned ppn_bits, evaluated, missing, af_bit, pf_bit;
        bit fault_seen, bare, store;
        ro = memblock_rm_readonly_api::get();
        require_stage(item.committed && item.address_state == memblock_vector_rm::VECTOR_ADDRESS_READY &&
            rm.read_address_candidate(item.instance, candidate), "vector has no commit-captured address candidate");
        store = item.kind == memblock_vector_rm::VECTOR_TASK_STORE;
        af_bit = store ? 7 : 5;
        pf_bit = store ? 15 : 13;
        require_stage(candidate.instance == item.instance && candidate.commit_sample == item.commit_sample &&
            candidate.reset_epoch == item.reset_epoch && candidate.fault_commit == retained.fault &&
            candidate.positions.size() == plan.positions.size(), "address candidate identity/geometry mismatch");
        ctx = '0;
        ctx.valid = 1; ctx.s2xlate = retained.context_input.s2xlate;
        ctx.satp_mode = retained.context_input.csr.satp_mode;
        ctx.satp_asid = retained.context_input.csr.satp_asid;
        ctx.satp_ppn = retained.context_input.csr.satp_ppn;
        ctx.vsatp_mode = retained.context_input.csr.vsatp_mode;
        ctx.vsatp_asid = retained.context_input.csr.vsatp_asid;
        ctx.vsatp_ppn = retained.context_input.csr.vsatp_ppn;
        ctx.hgatp_mode = retained.context_input.csr.hgatp_mode;
        ctx.hgatp_vmid = retained.context_input.csr.hgatp_vmid;
        ctx.hgatp_ppn = retained.context_input.csr.hgatp_ppn;
        ctx.priv_virt = retained.context_input.csr.priv_virt;
        ctx.priv_dmode = retained.context_input.csr.priv_dmode;
        ctx.m_pbmt_en = retained.context_input.csr.m_pbmt_en;
        ctx.h_pbmt_en = retained.context_input.csr.h_pbmt_en;
        bare = ctx.priv_dmode == 3 || (!ctx.priv_virt && ctx.satp_mode == 0) ||
            (ctx.priv_virt && ctx.vsatp_mode == 0 && ctx.hgatp_mode == 0);
        // 本矩阵使用无指针掩码、普通S1/Bare；其它控制组合留软件专项或独立配置。
        require_stage(!ctx.priv_virt && retained.context_input.csr.pmm_mseccfg == 0 &&
            retained.context_input.csr.pmm_menvcfg == 0 && retained.context_input.csr.pmm_senvcfg == 0,
            "address stage oracle requires host context without pointer masking");
        evaluated = 0; missing = 0; fault_seen = 0;
        foreach (plan.positions[i]) begin
            require_stage(candidate.positions[i].position_idx == i &&
                candidate.positions[i].needs_memory == plan.positions[i].needs_memory &&
                candidate.positions[i].skipped_after_fault == (!store && fault_seen && plan.positions[i].needs_memory),
                "address position lost its activity/prefix attribution");
            if (!plan.positions[i].needs_memory || (!store && fault_seen)) begin
                require_stage(candidate.positions[i].bytes_by_offset.size() == 0,
                    "inactive/reference-excluded position fabricated PA bytes");
                continue;
            end
            require_stage(candidate.positions[i].bytes_by_offset.size() == plan.positions[i].width_bytes,
                "address byte geometry differs from access plan");
            foreach (candidate.positions[i].bytes_by_offset[b]) begin
                actual_byte = candidate.positions[i].bytes_by_offset[b];
                if (!store && fault_seen) begin
                    require_stage(!actual_byte.evaluated && !actual_byte.pa_valid,
                        "unevaluated suffix fabricated a successful translation");
                    continue;
                end
                expected_va = plan.positions[i].vaddr + 64'(b);
                expected_exception = '0;
                if (bare) expected_pa = {16'b0, expected_va[47:0]};
                else begin
                    if (!ro.resolve_shared_tlb_entry_for_rm({14'b0,expected_va[49:12]}, ctx, entry, page_ctx)) begin
                        require_stage(store && fault_seen && actual_byte.reference_missing &&
                            !actual_byte.evaluated && !actual_byte.pa_valid && actual_byte.exception_vec == 0,
                            "missing required mapping or unmarked Store suffix");
                        missing++;
                        continue;
                    end
                    expected_exception[af_bit] = entry.pma_af || entry.fault_effective_s1_af;
                    expected_exception[pf_bit] = !expected_exception[af_bit] && (entry.fault_effective_s1_pf ||
                        (store && (!entry.s1_pte_v || !entry.s1_pte_r || !entry.s1_pte_w ||
                                   !entry.s1_pte_a || !entry.s1_pte_d)));
                    ppn = {entry.s1_entry_ppn_raw, entry.s1_ppn_low[expected_va[14:12]]};
                    ppn_bits = entry.s1_level == 0 ? (entry.s1_pte_n ? 4 : 0) : 9 * int'(entry.s1_level);
                    for (int k = 0; k < ppn_bits; k++) ppn[k] = expected_va[12+k];
                    expected_pa = {16'b0, ppn[35:0], expected_va[11:0]};
                end
                require_stage(actual_byte.evaluated && !actual_byte.reference_missing && actual_byte.vaddr == expected_va &&
                    actual_byte.effective_vaddr == expected_va && actual_byte.exception_vec == expected_exception,
                    $sformatf("uid=%0d position=%0d byte=%0d wrong address/expected exception", item.uid, i, b));
                require_stage(actual_byte.pa_valid == (expected_exception == 0) &&
                    (!actual_byte.pa_valid || actual_byte.paddr == expected_pa),
                    $sformatf("uid=%0d position=%0d byte=%0d wrong independently reconstructed PA", item.uid, i, b));
                if (actual_byte.pa_valid && plan.mode != MEMBLOCK_VEC_MODE_UNIT_STRIDE &&
                    int'(plan.positions[i].vaddr[3:0]) + plan.positions[i].width_bytes > 16) begin
                    cross16_bytes++;
                    require_stage(actual_byte.permission_base <= expected_pa &&
                        actual_byte.permission_base + actual_byte.permission_size > expected_pa &&
                        actual_byte.permission_base[47:12] == expected_pa[47:12] &&
                        actual_byte.permission_size <= plan.positions[i].width_bytes &&
                        (actual_byte.permission_base & (48'(actual_byte.permission_size) - 1)) == 0,
                        "cross-boundary permission range does not cover its own physical bytes");
                end
                evaluated++;
                fault_seen |= expected_exception != 0;
            end
        end
        require_stage(candidate.evaluated_bytes == evaluated && candidate.missing_suffix_bytes == missing &&
            candidate.has_local_fault == fault_seen,
            "address candidate counters disagree with independently checked bytes");
    endfunction

    virtual task body();
        memblock_vector_rm rm;
        memblock_vector_rm::task_view_t item;
        memblock_vector_rm::access_plan_t plan;
        memblock_rm_readonly_api::vector_context_view_t context_input;
        memblock_rm_readonly_api::vector_retained_view_t retained;
        memblock_rm_readonly_api::vector_static_view_t static_view;
        memblock_vector_rm::progress_view_t progress;
        memblock_vector_rm_store_plan_checker store_checker;
        common_data_transaction data;
        main_control_transaction tr;
        memblock_vector_gen_cfg_t generation_cfg;
        uvm_component scalar_rm;
        string reason;
        int unsigned vector_count, scalar_count, load_count, store_count, allocated, fired, before_checks, before_store_checks;
        int unsigned zero_stride_count, zero_access_store_count;
        require_virtual_sqr();
        store_checker = new();
        require_stage($cast(rm, uvm_top.find("uvm_test_top.env.vector_rm")), "production vector RM missing");
        prepare_memory_stage(rm);
        scalar_rm = uvm_top.find("uvm_test_top.env.rm");
        require_stage(scalar_rm != null && scalar_rm.get_type_name() == "memblock_vector_port_rm",
                      "use vector lifecycle topology with scalar RM explicitly disabled");
        if (uses_production_comparison()) begin
            super.body();
            return;
        end
        // 激励和阶段消费并行；按UID等待本条真实终态，不在结束时堆积全部历史。
        fork
        super.body();
        begin
        data = common_data_transaction::get();
        while (!data.main_table_ready) #1ns;
        generation_cfg = seq_csr_common::get_vector_gen_cfg();
        rm.service_tasks();
        vector_count = 0; scalar_count = 0; load_count = 0; store_count = 0;
        for (memblock_uid_t uid = 0; uid < data.main_trans_num; uid++) begin
            while (!data.get_status(uid).terminal_done) #1ns;
            rm.service_tasks();
            tr = data.get_main_transaction(uid);
            if (!(tr.op_class inside {MEMBLOCK_OP_CLASS_V_LOAD, MEMBLOCK_OP_CLASS_V_STORE})) begin
                scalar_count++;
                check_scalar_memory(rm, tr);
                require_stage(!rm.read_task(uid, item) && data.get_status(uid).terminal_done,
                              "scalar instruction entered vector RM or did not complete");
                `uvm_info("VEC_RM_STAGE_SCALAR", $sformatf("uid=%0d op_class=%0d fuOp=0x%0h terminal=1 scalar_compare=NOT_RUN",
                    uid, tr.op_class, tr.fuOpType), UVM_NONE)
                continue;
            end
            before_checks = checks;
            vector_count++;
            if (tr.vec_table.static_cfg.v_form == MEMBLOCK_VEC_FORM_NORMAL &&
                tr.vec_table.static_cfg.v_mode == MEMBLOCK_VEC_MODE_STRIDED) begin
                if (generation_cfg.vec_stride_zero_wt != 0 && generation_cfg.vec_stride_pos_wt == 0 &&
                    generation_cfg.vec_stride_neg_wt == 0)
                    require_stage(tr.vec_table.static_cfg.stride == 0, "zero-only configuration generated nonzero stride");
                if (tr.vec_table.static_cfg.stride == 0) zero_stride_count++;
            end
            require_stage(rm.read_task(uid, item) && item.terminal && !item.released &&
                          rm.read_retained(item.instance, retained), $sformatf("uid=%0d missing terminal material", uid));
            require_stage(retained.valid && retained.context_input.valid && item.uid == uid &&
                          retained.instance == item.instance && item.instance.uid == uid &&
                          item.kind == (tr.op_class == MEMBLOCK_OP_CLASS_V_LOAD ? memblock_vector_rm::VECTOR_TASK_LOAD :
                                                                                memblock_vector_rm::VECTOR_TASK_STORE) &&
                          !data.vec_runtime_table.exists(uid) && !data.get_status(uid).pass,
                          "task direction/retained identity mismatches real instruction or RM changed framework PASS");
            // 计算输入与终态副本都直接对照原始主表，避免计划和错误缓存同源而自洽通过。
            for (int copy_idx = 0; copy_idx < 2; copy_idx++) begin
                if (copy_idx == 0) static_view = item.static_input;
                else static_view = retained.static_input;
                require_stage(static_view.uid == uid && static_view.op_class == tr.op_class &&
                              static_view.fu_type == tr.fuType && static_view.fu_op_type == tr.fuOpType &&
                              static_view.base_addr == tr.src_0 && static_view.cfg == tr.vec_table.static_cfg &&
                              static_view.lmul_x8 == tr.vec_table.layout.lmul_x8 &&
                              static_view.emul_x8 == tr.vec_table.layout.emul_x8 &&
                              static_view.vlmax == tr.vec_table.layout.vlmax &&
                              static_view.data_uop_num == tr.vec_table.layout.data_uop_num &&
                              static_view.lsq_flow_reservation == tr.vec_table.layout.data_uop_numLsElem &&
                              static_view.data_uops.size() == tr.vec_table.uop.size(),
                              "static snapshot differs from original main-table input");
                foreach (static_view.data_uops[i])
                    require_stage(static_view.data_uops[i] == tr.vec_table.uop[i], "DATA snapshot differs from original input");
            end
            allocated = 0; fired = 0;
            foreach (retained.uops[i]) begin
                if (retained.uops[i].allocation_valid) allocated++;
                if (retained.uops[i].fire_count != 0) fired++;
                if (!retained.fault)
                    require_stage(retained.uops[i].written_back && retained.uops[i].fire_count != 0,
                                  "normal DATA lacks actual fire/WB");
            end
            require_stage(fired != 0 && retained.released_count == allocated * retained.static_input.lsq_flow_reservation &&
                          (retained.fault || (retained.success && !retained.canceled &&
                           retained.written_back_count == retained.static_input.data_uop_num)),
                          "missing actual issue/resource/final-state evidence");
            if (item.kind == memblock_vector_rm::VECTOR_TASK_LOAD) begin
                load_count++;
                require_stage(rm.read_ready_plan(item.instance, plan, context_input, reason) ==
                              memblock_rm_readonly_api::VECTOR_DYNAMIC_READY && reason == "" &&
                              context_input == retained.context_input, {"Load plan not eligible: ", reason});
                check_load_plan(item, plan, retained.static_input);
                check_addresses(rm, item, plan, retained);
                if (plan.fof && !retained.fault)
                    require_stage(retained.fof_tail_written_back, "FOF terminal lacks actual independent tail WB");
            end else begin
                store_count++;
                require_stage(item.access_plan_state == memblock_vector_rm::VECTOR_PLAN_READY &&
                    rm.read_ready_plan(item.instance, plan, context_input, reason) ==
                    memblock_rm_readonly_api::VECTOR_DYNAMIC_READY && reason == "" &&
                    context_input == retained.context_input, {"Store plan not eligible: ", reason});
                before_store_checks = store_checker.checks;
                store_checker.check_plan(item, plan, retained.static_input);
                if (plan.active_access_count == 0) zero_access_store_count++;
                checks += store_checker.checks - before_store_checks;
                plan.positions[0].write_data = ~plan.positions[0].write_data;
                require_stage(rm.read_ready_plan(item.instance, plan, context_input, reason) ==
                    memblock_rm_readonly_api::VECTOR_DYNAMIC_READY &&
                    plan.positions[0].write_data == item.access_plan.positions[0].write_data,
                    "Store plan query returned writable storage");
                require_stage(item.committed && item.fault_committed == retained.fault &&
                              item.context_state == memblock_rm_readonly_api::VECTOR_DYNAMIC_READY &&
                              item.context_input == retained.context_input &&
                              item.context_input.instance == item.instance &&
                              item.context_input.first_fire_sample <= item.commit_sample,
                              "Store lost its commit identity or frozen input");
                check_addresses(rm, item, plan, retained);
                // 修改调用方副本不能污染生产任务；不借实际写入值生成Store期望。
                static_view = item.static_input;
                item.static_input.data_uops[0].src2 = ~item.static_input.data_uops[0].src2;
                item.static_input.data_uops[0].indexedSrc1 = ~item.static_input.data_uops[0].indexedSrc1;
                item.context_input.csr.hd_misalign_st_enable = ~item.context_input.csr.hd_misalign_st_enable;
                require_stage(rm.read_task(uid, item) &&
                              item.static_input.data_uops[0] == static_view.data_uops[0] &&
                              item.context_input == retained.context_input,
                              "Store input query returned writable internal storage");
            end
            require_stage(int'(retained.static_input.cfg.v_form) < 5 && int'(retained.static_input.cfg.v_mode) < 4,
                          "unexpected form/mode outside acceptance matrix");
            type_count[tr.op_class == MEMBLOCK_OP_CLASS_V_STORE][int'(retained.static_input.cfg.v_form)]
                      [int'(retained.static_input.cfg.v_mode)]++;
            check_memory_stage(rm, item);
            require_stage(rm.release_retained(item.instance), "exact-instance consumption failed");
            require_stage(rm.read_ready_plan(item.instance, plan, context_input, reason) ==
                          memblock_rm_readonly_api::VECTOR_DYNAMIC_STALE && plan.positions.size() == 0 &&
                          !context_input.valid, "released vector plan remained consumable");
            `uvm_info("VEC_RM_STAGE_UID", $sformatf("uid=%0d direction=%s form=%0d mode=%0d DATA=%0d fired=%0d WB=%0d fault=%0d checks=%0d stage=PASS architecture_compare=NOT_RUN",
                uid, item.kind == memblock_vector_rm::VECTOR_TASK_LOAD ? "Load" : "Store",
                retained.static_input.cfg.v_form, retained.static_input.cfg.v_mode, retained.uops.size(),
                fired, retained.written_back_count, retained.fault, checks - before_checks), UVM_NONE)
        end
        progress = rm.read_progress();
        rm.service_tasks();
        audit_memory_stage(rm);
        require_stage(vector_count != 0 && progress.plan_ready_count == vector_count && progress.plan_error_count == 0 &&
                      progress.commit_count == vector_count && progress.address_ready_count == vector_count &&
                      progress.address_error_count == 0 &&
                      progress.task_count == vector_count && progress.scalar_count == scalar_count &&
                      progress.retained_count == 0 && rm.audit_input_completion(), "stage counts or final audit mismatch");
        foreach (type_count[d, f, m]) begin
            if (type_count[d][f][m] == 0) continue;
            `uvm_info("VEC_RM_STAGE_TYPE", $sformatf("direction=%0d form=%0d mode=%0d real_terminal=%0d",
                d, f, m, type_count[d][f][m]), UVM_NONE)
        end
        `uvm_info("VEC_RM_STAGE_PASS", $sformatf("vector=%0d Load=%0d Store=%0d scalar=%0d checks=%0d cross16_bytes=%0d store_write_bytes=%0d zero_stride=%0d zero_access_store=%0d stage=PASS scalar_compare=NOT_RUN architecture_compare=NOT_RUN",
            vector_count, load_count, store_count, scalar_count, checks, cross16_bytes, store_checker.write_bytes,
            zero_stride_count, zero_access_store_count), UVM_NONE)
        end
        join
    endtask
endclass
`endif
