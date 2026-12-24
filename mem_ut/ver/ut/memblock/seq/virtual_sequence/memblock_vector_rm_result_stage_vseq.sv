`ifndef MEMBLOCK_VECTOR_RM_RESULT_STAGE_VSEQ_SV
`define MEMBLOCK_VECTOR_RM_RESULT_STAGE_VSEQ_SV

class memblock_vector_rm_result_stage_vseq extends memblock_vector_rm_memory_stage_vseq;
    `uvm_object_utils(memblock_vector_rm_result_stage_vseq)
    localparam int REG_BYTES = MEMBLOCK_DUT_VLEN/8;
    int unsigned result_checks, exact_bytes, conditional_bytes, final_store_bytes, suppressed_bytes;
    int unsigned checked_loads, checked_stores;
    bit check_actual_stage;
    int unsigned actual_wb_count, actual_tail_count, actual_store_writes, actual_load_samples;

    function new(string name = "memblock_vector_rm_result_stage_vseq"); super.new(name); endfunction

    virtual function void prepare_memory_stage(input memblock_vector_rm rm);
        check_actual_stage = $test$plusargs("vec_rm_actual_stage");
        if (uses_production_comparison()) rm.enable_comparison();
        else if (check_actual_stage) rm.enable_actual_stage();
        else rm.enable_result_stage();
    endfunction

    virtual function bit uses_production_comparison();
        return $test$plusargs("vec_rm_compare_stage");
    endfunction

    // Verify provenance and retention here, not agreement with section 5.
    function void check_actual(input memblock_vector_rm rm, input memblock_vector_rm::task_view_t item);
        memblock_vector_rm::actual_result_t actual, reread;
        memblock_vector_rm::actual_path_t event_item;
        memblock_rm_readonly_api::vector_instance_view_t stale;
        longint unsigned last_sample;
        require_result(rm.read_actual_result(item.instance, actual) && actual.terminal.valid &&
            actual.terminal.instance == item.instance && actual.commit_sample == item.commit_sample,
            "actual instance or terminal snapshot missing");
        stale = item.instance;
        stale.dynamic_epoch++;
        require_result(!rm.read_actual_result(stale, reread), "actual evidence escaped its epoch");
        foreach (actual.terminal.uops[u]) begin
            if (!actual.terminal.uops[u].wb_snapshot.valid) continue;
            require_result(actual.terminal.uops[u].wb_snapshot.vuop_idx == u &&
                {actual.terminal.uops[u].wb_snapshot.rob_flag, actual.terminal.uops[u].wb_snapshot.rob_value} ==
                item.instance.rob_key && actual.terminal.uops[u].wb_snapshot.vmask_valid,
                "real DATA writeback lost identity or mask");
            actual_wb_count++;
        end
        if (actual.terminal.fof_tail_written_back) begin
            require_result(actual.terminal.fof_tail_wb_snapshot.valid &&
                actual.terminal.fof_tail_wb_snapshot.vl_wen &&
                !actual.terminal.fof_tail_wb_snapshot.vec_wen &&
                !actual.terminal.fof_tail_wb_snapshot.v0_wen &&
                actual.terminal.fof_tail_wb_snapshot.vl == actual.terminal.fof_final_vl,
                "FOF TAIL did not retain the original writeback");
            actual_tail_count++;
        end
        foreach (actual.events[i]) begin
            event_item = actual.events[i];
            require_result(event_item.raw.valid && event_item.sample != 0 &&
                event_item.sample >= last_sample && event_item.reset_epoch == item.reset_epoch,
                "path event lost ordering or reset provenance");
            last_sample = event_item.sample;
            if (event_item.raw.kind == cmo_path_agent_dec::CMO_PATH_SQ_SBUFFER) begin
                require_result(item.kind == memblock_vector_rm::VECTOR_TASK_STORE &&
                    event_item.has_data_index && event_item.data_index < actual.terminal.uops.size() &&
                    lsq_ctrl_model::advance_sq_key(actual.terminal.uops[event_item.data_index].sq_start,
                        event_item.sq_offset) == event_item.sq,
                    "SQ transfer lost its DATA/entry identity");
                if (event_item.raw.qual[1] === 1'b1 && event_item.raw.mask != 0) actual_store_writes++;
            end else if (event_item.raw.kind inside {
                cmo_path_agent_dec::CMO_PATH_LOAD_S2, cmo_path_agent_dec::CMO_PATH_LOAD_S3}) begin
                require_result(item.kind == memblock_vector_rm::VECTOR_TASK_LOAD &&
                    event_item.has_data_index && event_item.raw.rob == item.instance.rob_key,
                    "load path sample lost its identity");
                actual_load_samples++;
            end
        end
        if (actual.events.size() != 0) begin
            event_item = actual.events[0];
            actual.events.delete();
            require_result(rm.read_actual_result(item.instance, reread) && reread.events.size() != 0 &&
                reread.events[0] === event_item, "actual events not returned by value");
        end
    endfunction

    function void require_result(input bit ok, input string reason);
        result_checks++;
        require_stage(ok, reason);
    endfunction

    // 第四节fixture已独立核对字节内容。这里从原始配置和源操作数重建每个DATA的投影。
    function void check_load_result(input main_control_transaction tr,
        input memblock_vector_rm::memory_candidate_t memory,
        input memblock_vector_rm::result_expectation_t result);
        memblock_vector_rm::load_data_expectation_t wb;
        memblock_vector_rm::load_position_expectation_t position;
        bit [MEMBLOCK_DUT_VLEN-1:0] expected_data;
        bit [REG_BYTES-1:0] expected_mask, fixed_mask, conditional_mask;
        bit [7:0] old_sources;
        bit indexed, whole, packed_mask, active, is_tail, agnostic, body_empty;
        int unsigned width, slots, per_data, limit, register_id, element, owner, byte_lane;
        memblock_vec_static_cfg_t cfg;
        cfg = tr.vec_table.static_cfg;
        indexed = tr.vec_table.is_indexed();
        whole = cfg.v_form == MEMBLOCK_VEC_FORM_WHOLE_REGISTER;
        packed_mask = cfg.v_form == MEMBLOCK_VEC_FORM_MASK_LOAD;
        width = 1 << (indexed ? cfg.vsew : cfg.veew);
        slots = REG_BYTES/width;
        per_data = cfg.v_mode == MEMBLOCK_VEC_MODE_UNIT_STRIDE ? slots : tr.vec_table.layout.data_uop_numLsElem;
        limit = whole ? slots*tr.vec_table.uop.size() : packed_mask ? (int'(cfg.vl)+7)/8 : int'(cfg.vl);
        require_result(result.load_positions.size() == memory.positions.size() &&
            result.load_data.size() == tr.vec_table.uop.size() &&
            result.store_bytes.size() == 0 && result.store_final.size() == 0, "Load expectation has wrong geometry");
        foreach (result.load_data[u]) begin
            wb = result.load_data[u];
            register_id = (u*per_data*width)/REG_BYTES;
            expected_data = tr.vec_table.uop[u].src2;
            expected_mask = 0; fixed_mask = '1; conditional_mask = 0;
            for (int k = 0; k < slots; k++) begin
                element = register_id*slots + k;
                owner = element/per_data;
                active = element < limit && (whole || packed_mask || cfg.vm || cfg.src_mask[element]);
                if (!active) continue;
                expected_mask[k] = 1;
                if (owner != u) continue;
                for (int b = 0; b < width; b++) begin
                    byte_lane = k*width+b;
                    if (memory.fault && element >= memory.fault_position) begin
                        fixed_mask[byte_lane] = 0;
                    end else begin
                        expected_data[byte_lane*8 +: 8] = memory.positions[element].bytes_by_offset[b].value;
                        if (result.is_fof && !result.trap && element != 0) begin
                            fixed_mask[byte_lane] = 0;
                            conditional_mask[byte_lane] = 1;
                        end
                    end
                end
            end
            require_result(wb.vuop_idx == u && wb.result_reg == register_id && wb.wb_vl == limit &&
                wb.pdest == tr.vec_table.uop[u].pdest && wb.vec_wen == tr.vec_table.uop[u].vecWen &&
                wb.v0_wen == tr.vec_table.uop[u].v0Wen && wb.vl_wen == tr.vec_table.uop[u].vlWen &&
                wb.old_data == tr.vec_table.uop[u].src2, "Load WB metadata or preserved old operand mismatch");
            require_result(wb.data == expected_data && wb.wb_element_mask == expected_mask &&
                wb.fixed_bytes == fixed_mask && wb.fof_prefix_bytes == conditional_mask,
                $sformatf("uid=%0d DATA=%0d Load raw expectation mismatch", tr.uid, u));
            exact_bytes += $countones(fixed_mask);
            conditional_bytes += $countones(conditional_mask);
        end
        foreach (result.load_positions[i]) begin
            position = result.load_positions[i];
            old_sources = 0;
            foreach (tr.vec_table.uop[u]) if ((u*per_data)/slots == i/slots) old_sources[u] = 1;
            require_result(position.result_reg == i/slots && position.result_byte == (i%slots)*width &&
                position.width_bytes == width && position.old_data_sources == old_sources,
                "Load logical position or old DATA source mismatch");
            body_empty = !whole && cfg.vl == 0;
            is_tail = i >= limit;
            active = !is_tail && (whole || packed_mask || cfg.vm || cfg.src_mask[i]);
            agnostic = is_tail ? (packed_mask || cfg.vta) : cfg.vma;
            if (body_empty)
                require_result(position.policy == memblock_vector_rm::VECTOR_RESULT_NO_UPDATE, "VL0 changed result policy");
            else if (active)
                require_result(position.policy == memblock_vector_rm::VECTOR_RESULT_MEMORY &&
                    position.source_valid && position.source_data == i/per_data, "active position lost DATA or memory value");
            else
                require_result(position.policy == (agnostic ? memblock_vector_rm::VECTOR_RESULT_OLD_OR_ONES :
                    memblock_vector_rm::VECTOR_RESULT_KEEP_OLD), "inactive position policy mismatch");
        end
    endfunction

    function void check_store_result(input memblock_vector_rm::task_view_t item,
        input memblock_vector_rm::memory_candidate_t memory,
        input memblock_vector_rm::result_expectation_t result);
        memblock_vector_rm::store_byte_expectation_t record_byte, winners[bit [47:0]];
        bit verified[bit [47:0]];
        int unsigned offset, writes, width;
        width = item.access_plan.positions[0].width_bytes;
        require_result(result.store_bytes.size() == memory.positions.size()*width &&
            result.load_data.size() == 0 && result.load_positions.size() == 0, "Store expectation has wrong geometry");
        foreach (result.store_bytes[j]) begin
            record_byte = result.store_bytes[j];
            offset = j % width;
            require_result(record_byte.position == j/width && record_byte.byte_offset == offset,
                "Store source byte coordinate mismatch");
            if (memory.positions[j/width].bytes_by_offset.size() == 0) begin
                require_result(!record_byte.pa_known && record_byte.policy inside {
                    memblock_vector_rm::STORE_MASK_OFF, memblock_vector_rm::STORE_TAIL,
                    memblock_vector_rm::STORE_NO_BODY}, "inactive Store fabricated a write or physical address");
                suppressed_bytes++;
            end else if (memory.positions[j/width].bytes_by_offset[offset].valid) begin
                require_result(record_byte.policy == memblock_vector_rm::STORE_EXPECT_WRITE &&
                    record_byte.source_valid && record_byte.source_data == item.access_plan.positions[j/width].source_data_uop &&
                    record_byte.pa_known && record_byte.pa == memory.positions[j/width].bytes_by_offset[offset].paddr &&
                    record_byte.value == memory.positions[j/width].bytes_by_offset[offset].value, "Store write mismatches fixed byte");
                winners[record_byte.pa] = record_byte;
                writes++;
            end else begin
                require_result(record_byte.policy == memblock_vector_rm::STORE_FAULT_SUPPRESSED &&
                    memory.fault, "missing Store fault suppression");
                suppressed_bytes++;
            end
        end
        require_result(writes == memory.write_bytes && winners.num() == result.store_final.size(), "Store final PA count mismatch");
        foreach (result.store_final[k]) begin
            record_byte = result.store_final[k];
            require_result(winners.exists(record_byte.pa) && !verified.exists(record_byte.pa) &&
                winners[record_byte.pa] == record_byte, "Store final PA lost latest writer or was duplicated");
            verified[record_byte.pa] = 1;
            final_store_bytes++;
        end
    endfunction

    virtual task check_memory_stage(input memblock_vector_rm rm, input memblock_vector_rm::task_view_t item);
        memblock_vector_rm::memory_candidate_t memory;
        memblock_vector_rm::result_expectation_t result, copy_result;
        memblock_vector_rm::result_progress_t before_p, after_p;
        memblock_rm_readonly_api::vector_instance_view_t stale;
        main_control_transaction tr;
        bit trap, fof;
        int unsigned min_vl, max_vl;
        super.check_memory_stage(rm, item);
        if (check_actual_stage) check_actual(rm, item);
        tr = common_data_transaction::get().get_main_transaction(item.uid);
        require_result(rm.read_memory_candidate(item.instance, memory) &&
            rm.read_result_expectation(item.instance, result) && result.valid &&
            result.instance == item.instance && result.reset_epoch == item.reset_epoch &&
            result.memory_generation == memory.memory_generation && result.is_store == memory.is_store &&
            result.data_count == tr.vec_table.uop.size(), "result missing or associated with the wrong UID");
        fof = tr.vec_table.static_cfg.v_form == MEMBLOCK_VEC_FORM_FOF;
        trap = memory.fault && (!fof || memory.fault_position == 0);
        require_result(result.is_fof == fof && result.local_fault == memory.fault &&
            result.local_exception == memory.expected_exception && result.fault_position == memory.fault_position &&
            result.trap == trap && result.trap_exception == (trap ? memory.expected_exception : 0) &&
            result.expected_vstart == (trap ? memory.fault_position : 0), "result exception contract mismatch");
        if (fof) begin
            min_vl = trap ? int'(tr.vec_table.static_cfg.vl) : int'(tr.vec_table.static_cfg.vl != 0);
            max_vl = memory.fault && !trap ? memory.fault_position : int'(tr.vec_table.static_cfg.vl);
            require_result(result.tail_expected == !trap && result.min_final_vl == min_vl &&
                result.max_final_vl == max_vl, "FOF VL or TAIL constraint mismatch");
        end
        if (memory.is_store) begin
            check_store_result(item, memory, result);
            checked_stores++;
        end else begin
            check_load_result(tr, memory, result);
            checked_loads++;
        end
        before_p = rm.read_result_progress();
        stale = item.instance; stale.dynamic_epoch++;
        require_result(!rm.read_result_expectation(stale, copy_result) &&
            !copy_result.valid, "wrong epoch obtained a result");
        if (memory.is_store) result.store_bytes[0].value ^= 8'hff;
        else result.load_data[0].data ^= '1;
        rm.service_tasks();
        after_p = rm.read_result_progress();
        require_result(after_p == before_p && rm.read_result_expectation(item.instance, copy_result),
            "result changed when serviced twice or could not be re-read");
        if (memory.is_store)
            require_result(copy_result.store_bytes[0] != result.store_bytes[0], "Store result was returned by reference");
        else
            require_result(copy_result.load_data[0] != result.load_data[0], "Load result was returned by reference");
    endtask

    virtual function void audit_memory_stage(input memblock_vector_rm rm);
        memblock_vector_rm::result_progress_t p;
        super.audit_memory_stage(rm);
        p = rm.read_result_progress();
        require_result(p.loads == checked_loads && p.stores == checked_stores &&
            p.consumed == checked_loads + checked_stores && p.consumed != 0,
            "result READY/consumed counts disagree with real RTL terminal instructions");
        if (check_actual_stage) begin
            require_result(actual_wb_count != 0, "no real vector writeback evidence reached the RM");
            `uvm_info("VEC_RM_ACTUAL_STAGE", $sformatf(
                "DATA_WB=%0d FOF_TAIL=%0d store_writes=%0d load_samples=%0d architecture_compare=NOT_RUN",
                actual_wb_count, actual_tail_count, actual_store_writes, actual_load_samples), UVM_NONE)
        end
        `uvm_info("VEC_RM_RESULT_STAGE_PASS", $sformatf("load=%0d store=%0d consumed=%0d checks=%0d fixed_wb_bytes=%0d fof_dependent_bytes=%0d final_store_bytes=%0d suppressed_store_bytes=%0d architecture_compare=NOT_RUN",
            p.loads, p.stores, p.consumed, result_checks, exact_bytes, conditional_bytes,
            final_store_bytes, suppressed_bytes), UVM_NONE)
    endfunction
endclass
`endif
