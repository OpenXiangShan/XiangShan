`ifndef MEMBLOCK_VECTOR_RM_MEMORY_STAGE_VSEQ_SV
`define MEMBLOCK_VECTOR_RM_MEMORY_STAGE_VSEQ_SV

// 测试侧字节oracle从原始输入和软件初始块建立；从不读取生产参考写入表。
class memblock_vector_rm_memory_stage_vseq extends memblock_vector_rm_stage_vseq;
    `uvm_object_utils(memblock_vector_rm_memory_stage_vseq)
    byte unsigned expected_writes[bit [47:0]];
    memblock_uid_t expected_uid[bit [47:0]];
    int unsigned expected_position[bit [47:0]];
    int unsigned memory_checks, load_bytes, store_bytes, forwarded_bytes, error_bytes;
    int unsigned denied_bytes, corrupt_bytes, scalar_forwarded_bytes;

    function new(string name = "memblock_vector_rm_memory_stage_vseq"); super.new(name); endfunction

    virtual function void prepare_memory_stage(input memblock_vector_rm rm);
        rm.enable_memory_stage();
    endfunction

    function void require_memory(input bit condition, input string message);
        memory_checks++;
        require_stage(condition, message);
    endfunction

    // 当前真实类型矩阵固定host、无PMM/CSR切换；从原始PPN重建标量Store oracle。
    virtual function void check_scalar_memory(input memblock_vector_rm rm,
        input main_control_transaction tr);
        memblock_rm_readonly_api ro;
        memblock_rm_readonly_api::tlb_request_context_view_t ctx, page_ctx;
        memblock_rm_readonly_api::tlb_entry_view_t entry;
        bit [63:0] va, pa;
        bit [43:0] ppn;
        bit [63:0] input_data;
        int unsigned bits_count;
        if (tr.op_class != MEMBLOCK_OP_CLASS_STORE || common_data_transaction::get().get_status(tr.uid).fault) return;
        ro = memblock_rm_readonly_api::get();
        require_memory(ro.read_shared_mmu_context_for_rm(0, ctx) && !ctx.priv_virt,
            "scalar Store memory oracle requires host translation context");
        require_memory(!memblock_op_behavior_util::is_guest_memory(tr.fuType, tr.fuOpType),
            "memory-stage scalar oracle does not model HSV translation");
        input_data = tr.std_data_override_valid[0] ? tr.std_data_override[0] : tr.src_0;
        for (int b = 0; b < (1 << tr.fuOpType[1:0]); b++) begin
            va = tr.src_0 + {{52{tr.imm[11]}}, tr.imm[11:0]} + 64'(b);
            pa = va;
            if (ctx.priv_dmode != 3 && ctx.satp_mode != 0) begin
                require_memory(ro.resolve_shared_tlb_entry_for_rm(va[63:12], ctx, entry, page_ctx),
                    "scalar Store oracle page unavailable");
                ppn = {entry.s1_entry_ppn_raw[40:0], entry.s1_ppn_low[va[14:12]]};
                bits_count = (3 - int'(entry.s1_level)) * 9;
                for (int k = 0; k < bits_count; k++) ppn[k] = va[k+12];
                pa = {16'b0, ppn[35:0], va[11:0]};
            end
            expected_writes[pa[47:0]] = input_data[b*8 +: 8];
            expected_uid[pa[47:0]] = tr.uid;
            expected_position[pa[47:0]] = 0;
        end
    endfunction

    virtual task check_memory_stage(input memblock_vector_rm rm,
        input memblock_vector_rm::task_view_t item);
        memblock_vector_rm::memory_candidate_t candidate, copy_candidate;
        memblock_vector_rm::address_candidate_t address;
        memblock_vector_rm::memory_progress_t before_p, after_p;
        memblock_vector_rm::memory_byte_t value;
        common_data_transaction data;
        main_control_transaction tr;
        bit [47:0] pa;
        byte unsigned expected;
        int unsigned valid_bytes, write_count, old_store_count, initial_count, source_byte;
        bit allowed, stopped, unit_stride, found;
        int unsigned fault_pos, fault_byte;
        data = common_data_transaction::get(); tr = data.get_main_transaction(item.uid);
        for (int retry = 0; retry < 256; retry++) begin
            rm.service_tasks();
            if (rm.read_memory_candidate(item.instance, candidate)) break;
            #1ns;
        end
        require_memory(rm.read_memory_candidate(item.instance, candidate), "memory stage failed to produce current UID candidate");
        require_memory(rm.read_address_candidate(item.instance, address), "memory stage address disappeared");
        require_memory(candidate.valid && candidate.instance == item.instance &&
            candidate.reset_epoch == item.reset_epoch && candidate.is_store == (item.kind == memblock_vector_rm::VECTOR_TASK_STORE) &&
            candidate.memory_generation == mem_access_base_sequence::shared_mem_generation &&
            candidate.positions.size() == item.access_plan.positions.size(), "memory candidate identity/geometry mismatch");
        found = 0; fault_pos = 0; fault_byte = 0;
        foreach (address.positions[i]) foreach (address.positions[i].bytes_by_offset[b])
            if (!found && address.positions[i].bytes_by_offset[b].exception_vec != 0) begin
                found = 1; fault_pos = i; fault_byte = b;
            end
        stopped = 0; valid_bytes = 0; write_count = 0; old_store_count = 0; initial_count = 0;
        unit_stride = tr.vec_table.static_cfg.v_mode == MEMBLOCK_VEC_MODE_UNIT_STRIDE;
        foreach (candidate.positions[i]) begin
            require_memory(candidate.positions[i].position_idx == i &&
                candidate.positions[i].bytes_by_offset.size() ==
                (item.access_plan.positions[i].needs_memory ? item.access_plan.positions[i].width_bytes : 0),
                "memory candidate activity does not match independently checked plan");
            foreach (candidate.positions[i].bytes_by_offset[b]) begin
                value = candidate.positions[i].bytes_by_offset[b];
                allowed = !found || i < fault_pos || (i == fault_pos && unit_stride && b < fault_byte);
                if (!allowed || stopped) begin
                    require_memory(!value.valid, "fault/masked suffix fabricated normal memory data"); continue;
                end
                pa = address.positions[i].bytes_by_offset[b].paddr[47:0];
                require_memory(value.paddr == pa, "memory byte used the wrong captured physical address");
                if (candidate.is_store) begin
                    source_byte = (i * item.access_plan.positions[i].width_bytes) % (MEMBLOCK_DUT_VLEN/8);
                    expected = tr.vec_table.uop[item.access_plan.positions[i].source_data_uop].src2[(source_byte+b)*8 +: 8];
                    require_memory(value.valid && value.value == expected && !value.denied && !value.corrupt,
                        "Store reference write differs from raw input operand");
                    expected_writes[pa] = expected; expected_uid[pa] = item.uid; expected_position[pa] = i;
                    write_count++; store_bytes++;
                end else if (value.denied || value.corrupt) begin
                    require_memory(!value.valid && candidate.fault, "data-path error became normal reference data");
                    require_memory((seq_csr_common::get_l2_grantdata_denied_wt() != 100 || value.denied) &&
                        (seq_csr_common::get_l2_grantdata_corrupt_wt() != 100 || value.corrupt),
                        "independent 100-percent injection disagrees with error material");
                    if (value.denied) denied_bytes++;
                    if (value.corrupt) corrupt_bytes++;
                    error_bytes++; stopped = 1;
                end else begin
                    if (expected_writes.exists(pa)) begin
                        expected = expected_writes[pa]; old_store_count++; forwarded_bytes++;
                        require_memory(value.from_store && value.producer_uid == expected_uid[pa] &&
                            value.producer_table_generation == item.instance.table_generation &&
                            value.producer_position == expected_position[pa], "Load reference Store source/age mismatch");
                        if (data.get_main_transaction(value.producer_uid).op_class == MEMBLOCK_OP_CLASS_STORE)
                            scalar_forwarded_bytes++;
                    end else begin
                        require_memory(mem_access_base_sequence::main_mem.exists(pa[47:10]), "test oracle backing absent");
                        expected = mem_access_base_sequence::main_mem[pa[47:10]][pa[9:0]*8 +: 8];
                        initial_count++;
                        require_memory(!value.from_store, "Load fabricated prior Store producer");
                    end
                    require_memory(value.valid && value.value == expected, "Load byte differs from independent ordered memory oracle");
                    valid_bytes++; load_bytes++;
                end
            end
        end
        require_memory(candidate.write_bytes == write_count && candidate.data_bytes == valid_bytes &&
            candidate.store_source_bytes == old_store_count && candidate.backing_source_bytes == initial_count,
            "memory byte/source counters mismatch");
        before_p = rm.read_memory_progress();
        rm.service_tasks(); rm.service_tasks(); after_p = rm.read_memory_progress();
        require_memory(before_p == after_p && before_p.next_uid == item.uid,
            "READY consumer was bypassed or repeated service applied effects twice");
        copy_candidate = candidate;
        if (candidate.positions.size() != 0 && candidate.positions[0].bytes_by_offset.size() != 0)
            candidate.positions[0].bytes_by_offset[0].value = ~candidate.positions[0].bytes_by_offset[0].value;
        require_memory(rm.read_memory_candidate(item.instance, candidate) &&
            candidate.positions.size() == copy_candidate.positions.size(), "memory candidate query lost its value copy");
        foreach (candidate.positions[i]) foreach (candidate.positions[i].bytes_by_offset[b])
            require_memory(candidate.positions[i].bytes_by_offset[b] == copy_candidate.positions[i].bytes_by_offset[b],
                "caller modified production memory candidate");
    endtask

    virtual function void audit_memory_stage(input memblock_vector_rm rm);
        memblock_vector_rm::memory_progress_t p;
        p = rm.read_memory_progress();
        require_memory(p.errors == 0 && p.next_uid == common_data_transaction::get().main_trans_num &&
            p.captured == p.consumed && p.ready != 0, "memory ordered-prefix final audit failed");
        if (seq_csr_common::get_l2_grantdata_denied_wt() == 100)
            require_memory(denied_bytes != 0, "denied injection did not reach reference byte material");
        if (seq_csr_common::get_l2_grantdata_corrupt_wt() == 100)
            require_memory(corrupt_bytes != 0, "corrupt injection did not reach reference byte material");
        if (seq_csr_common::get_addr_reuse_en_1_wt() == 100 &&
            seq_csr_common::get_addr_reuse_en_0_wt() == 0 &&
            seq_csr_common::get_addr_reuse_load_after_store_wt() != 0)
            begin
                require_memory(forwarded_bytes != 0, "RAW dependency configuration produced no prior-Store source bytes");
                if (p.scalar_stores != 0)
                    require_memory(scalar_forwarded_bytes != 0, "mixed RAW configuration did not consume older scalar Store bytes");
            end
        `uvm_info("VEC_RM_MEMORY_STAGE_PASS", $sformatf("ready=%0d consumed=%0d scalar_store=%0d checks=%0d load_bytes=%0d write_bytes=%0d from_store=%0d error_bytes=%0d denied=%0d corrupt=%0d from_scalar_store=%0d stage=PASS architecture_compare=NOT_RUN",
            p.ready, p.consumed, p.scalar_stores, memory_checks, load_bytes, store_bytes, forwarded_bytes, error_bytes,
            denied_bytes, corrupt_bytes, scalar_forwarded_bytes), UVM_NONE)
    endfunction
endclass
`endif
