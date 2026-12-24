// 第五节只从固定参考候选合成结果。查询方拿到值副本，最终比较由后续阶段执行。
function void enable_result_stage();
    if (progress.commit_count != 0) begin
        memory_failure(0, "result consumer enabled after the first commit");
        return;
    end
    if (!memory_stage_enabled) enable_memory_stage();
    result_stage_enabled = 1;
endfunction

local function void clear_result();
    result_expectation_t empty_result;
    current_result = empty_result;
endfunction

function result_progress_t read_result_progress();
    return result_progress;
endfunction

function bit read_result_expectation(input memblock_rm_readonly_api::vector_instance_view_t instance,
    output result_expectation_t view);
    result_expectation_t empty_result;
    view = empty_result;
    if (!result_stage_enabled || !instance.valid || !current_result.valid ||
        current_result.instance != instance || memory_progress.next_uid != instance.uid ||
        current_result.memory_generation != mem_access_base_sequence::shared_mem_generation ||
        current_result.reset_epoch != memblock_sync_pkg::get_l2tlb_current_reset_epoch()) return 0;
    view = current_result;
    return 1;
endfunction

// FOF成功路径的VL区间与异常分支由参考材料决定，不能从实际TAIL倒推。
static function bit result_accepts_fof_control(input result_expectation_t result,
    input bit trap, input bit [23:0] exception_vec, input int unsigned final_vl,
    input bit tail_seen);
    return result.valid && result.is_fof && trap == result.trap &&
        exception_vec == result.trap_exception && tail_seen == result.tail_expected &&
        final_vl >= result.min_final_vl && final_vl <= result.max_final_vl;
endfunction

// 从静态目的几何映射 DATA。宽index共享目的寄存器，但各DATA的src2是独立输入。
local static function bit build_load_result(input task_view_t item,
    input memory_candidate_t memory, ref result_expectation_t result, output string reason);
    access_position_t pos;
    load_position_expectation_t logical_pos;
    load_data_expectation_t wb;
    int unsigned width, per_data, elements_per_reg, effective_lanes, first_pos, owner, lane;
    bit indexed, shared_dest;
    width = item.access_plan.positions[0].width_bytes;
    if (!(width inside {1,2,4,8})) begin reason = "invalid Load result width"; return 0; end
    elements_per_reg = RESULT_BYTES / width;
    indexed = item.access_plan.mode inside {MEMBLOCK_VEC_MODE_INDEXED_ORDERED, MEMBLOCK_VEC_MODE_INDEXED_UNORDERED};
    per_data = item.access_plan.mode == MEMBLOCK_VEC_MODE_UNIT_STRIDE ?
        elements_per_reg : item.access_plan.lsq_flow_reservation;
    if (per_data == 0 || per_data > elements_per_reg) begin
        reason = "invalid Load DATA geometry"; return 0;
    end
    shared_dest = indexed && item.static_input.emul_x8 > item.static_input.lmul_x8;
    result.load_data = new[result.data_count];
    result.load_positions = new[item.access_plan.positions.size()];
    for (int unsigned u = 0; u < result.data_count; u++) begin
        wb = '0;
        wb.vuop_idx = item.static_input.data_uops[u].vuopIdx;
        wb.pdest = item.static_input.data_uops[u].pdest;
        wb.vec_wen = item.static_input.data_uops[u].vecWen;
        wb.v0_wen = item.static_input.data_uops[u].v0Wen;
        wb.vl_wen = item.static_input.data_uops[u].vlWen;
        wb.result_reg = (u * per_data) / elements_per_reg;
        wb.wb_vl = result.initial_vl;
        case (item.access_plan.form)
            MEMBLOCK_VEC_FORM_WHOLE_REGISTER: wb.wb_vl = item.access_plan.positions.size();
            MEMBLOCK_VEC_FORM_MASK_LOAD: wb.wb_vl = (result.initial_vl+7) / 8;
            default: ;
        endcase
        wb.old_data = item.static_input.data_uops[u].src2;
        wb.data = wb.old_data;
        wb.fixed_bytes = '1;
        // 共享目的时，接口保留从该目的寄存器首元素开始的完整 mask 窗口；
        // 高位可覆盖下一个目的寄存器的元素，不改变本 DATA 的数据归属。
        first_pos = shared_dest ? wb.result_reg * elements_per_reg : u * per_data;
        effective_lanes = shared_dest ? $bits(wb.wb_element_mask) : per_data;
        for (int unsigned e = 0; e < effective_lanes; e++)
            if (first_pos+e < item.access_plan.positions.size() &&
                item.access_plan.positions[first_pos+e].needs_memory)
                wb.wb_element_mask[e] = 1;
        result.load_data[u] = wb;
    end
    foreach (item.access_plan.positions[i]) begin
        pos = item.access_plan.positions[i];
        if (!pos.result_valid || pos.position_idx != i || pos.width_bytes != width ||
            pos.result_reg != i / elements_per_reg || pos.result_byte != (i % elements_per_reg)*width ||
            memory.positions[i].position_idx != i ||
            memory.positions[i].bytes_by_offset.size() != (pos.needs_memory ? width : 0)) begin
            reason = $sformatf("inconsistent Load position=%0d", i); return 0;
        end
        logical_pos = '0;
        logical_pos.result_reg = pos.result_reg;
        logical_pos.result_byte = pos.result_byte;
        logical_pos.width_bytes = width;
        logical_pos.policy = pos.result_policy;
        logical_pos.source_valid = pos.source_valid;
        logical_pos.source_data = pos.source_data_uop;
        logical_pos.fault_region = memory.fault && i >= memory.fault_position;
        logical_pos.fof_vl_dependent = result.is_fof && !result.trap && i < result.initial_vl;
        for (int unsigned u = 0; u < result.data_count; u++)
            if (result.load_data[u].result_reg == pos.result_reg) logical_pos.old_data_sources[u] = 1;
        result.load_positions[i] = logical_pos;
        if (!pos.needs_memory) continue;
        owner = pos.source_data_uop;
        if (!pos.source_valid || owner >= result.data_count || owner != i / per_data ||
            result.load_data[owner].result_reg != pos.result_reg) begin
            reason = $sformatf("missing Load DATA projection at position=%0d", i); return 0;
        end
        for (int unsigned b = 0; b < width; b++) begin
            lane = pos.result_byte+b;
            if (logical_pos.fault_region) begin
                // 故障位置及随后有效位置的raw data没有完整的参考值，保留比较范围缺口。
                result.load_data[owner].fixed_bytes[lane] = 0;
                continue;
            end
            if (!memory.positions[i].bytes_by_offset[b].valid) begin
                reason = $sformatf("missing Load value at position=%0d byte=%0d", i, b); return 0;
            end
            result.load_data[owner].data[lane*8 +: 8] = memory.positions[i].bytes_by_offset[b].value;
            if (logical_pos.fof_vl_dependent && i >= result.min_final_vl) begin
                result.load_data[owner].fixed_bytes[lane] = 0;
                result.load_data[owner].fof_prefix_bytes[lane] = 1;
            end
        end
    end
    return 1;
endfunction

// 保留全部写入来源和抑制原因，再按PA固定本宏的最终字节。未知PA依靠来源约束。
local static function bit build_store_result(input task_view_t item,
    input address_candidate_t address, input memory_candidate_t memory,
    ref result_expectation_t result, output string reason);
    store_byte_expectation_t by_pa[bit [47:0]];
    store_byte_expectation_t entry;
    access_position_t pos;
    address_byte_t addr;
    int unsigned write_count, per_data, owner, width, next_record;
    width = item.access_plan.positions[0].width_bytes;
    if (!(width inside {1,2,4,8})) begin reason = "invalid Store width"; return 0; end
    per_data = item.access_plan.mode == MEMBLOCK_VEC_MODE_UNIT_STRIDE ?
        RESULT_BYTES / width : item.access_plan.lsq_flow_reservation;
    if (per_data == 0) begin reason = "invalid Store DATA geometry"; return 0; end
    result.store_bytes = new[item.access_plan.positions.size()*width];
    write_count = 0; next_record = 0;
    foreach (item.access_plan.positions[i]) begin
        pos = item.access_plan.positions[i];
        if (pos.position_idx != i || pos.width_bytes != width || memory.positions[i].position_idx != i ||
            memory.positions[i].bytes_by_offset.size() != (pos.needs_memory ? width : 0)) begin
            reason = $sformatf("inconsistent Store position=%0d", i); return 0;
        end
        owner = pos.source_valid ? pos.source_data_uop : i / per_data;
        for (int unsigned b = 0; b < width; b++) begin
            entry = '0;
            entry.position = i; entry.byte_offset = b;
            entry.source_valid = owner < result.data_count;
            if (entry.source_valid) entry.source_data = owner;
            if (!pos.needs_memory) begin
                case (pos.kind)
                    VECTOR_POSITION_MASK_OFF: entry.policy = STORE_MASK_OFF;
                    VECTOR_POSITION_TAIL:     entry.policy = STORE_TAIL;
                    VECTOR_POSITION_NO_BODY:  entry.policy = STORE_NO_BODY;
                    default: begin reason = "invalid inactive Store policy"; return 0; end
                endcase
            end else if (memory.positions[i].bytes_by_offset[b].valid) begin
                if (!pos.source_valid || !entry.source_valid || owner != i/per_data) begin
                    reason = "Store write has no matching DATA source"; return 0;
                end
                entry.policy = STORE_EXPECT_WRITE;
                entry.pa_known = 1;
                entry.pa = memory.positions[i].bytes_by_offset[b].paddr;
                entry.value = memory.positions[i].bytes_by_offset[b].value;
                by_pa[entry.pa] = entry;
                write_count++;
            end else begin
                if (!memory.fault || i < memory.fault_position) begin
                    reason = "Store write absent before reference fault boundary"; return 0;
                end
                entry.policy = STORE_FAULT_SUPPRESSED;
                if (b < address.positions[i].bytes_by_offset.size()) begin
                    addr = address.positions[i].bytes_by_offset[b];
                    entry.pa_known = addr.evaluated && addr.pa_valid;
                    if (entry.pa_known) entry.pa = addr.paddr[47:0];
                end
            end
            result.store_bytes[next_record++] = entry;
        end
    end
    if (write_count != memory.write_bytes) begin reason = "Store byte count mismatch"; return 0; end
    result.store_final = new[by_pa.num()];
    next_record = 0;
    foreach (by_pa[pa]) result.store_final[next_record++] = by_pa[pa];
    return 1;
endfunction

// Pure函数便于软件专项注入独立材料。生产入口只调用于当前有效且终态的UID。
static function bit build_result_expectation(input task_view_t item,
    input address_candidate_t address, input memory_candidate_t memory,
    output result_expectation_t result, output string reason);
    result_expectation_t pending_result, empty_result;
    result = empty_result;
    reason = "";
    if (!memory.valid || !address.valid || !item.instance.valid ||
        memory.instance != item.instance || address.instance != item.instance ||
        memory.reset_epoch != item.reset_epoch || address.reset_epoch != item.reset_epoch ||
        memory.is_store != (item.kind == VECTOR_TASK_STORE) ||
        item.access_plan_state != VECTOR_PLAN_READY ||
        item.access_plan.positions.size() == 0 ||
        item.access_plan.positions.size() != memory.positions.size() ||
        item.access_plan.positions.size() != address.positions.size() ||
        !(item.access_plan.data_uop_num inside {[1:8]}) ||
        item.access_plan.data_uop_num != item.static_input.data_uops.size()) begin
        reason = "inconsistent result input identity or layout"; return 0;
    end
    if (memory.fault != memory.fault_position_valid || memory.fault != (memory.expected_exception != 0) ||
        (memory.fault && memory.fault_position >= memory.positions.size())) begin
        reason = "invalid reference exception boundary"; return 0;
    end
    pending_result.instance = item.instance;
    pending_result.reset_epoch = memory.reset_epoch;
    pending_result.memory_generation = memory.memory_generation;
    pending_result.data_count = item.access_plan.data_uop_num;
    pending_result.is_store = memory.is_store;
    pending_result.is_fof = item.access_plan.fof;
    pending_result.initial_vl = item.access_plan.input_vl;
    pending_result.local_fault = memory.fault;
    pending_result.fault_position = memory.fault_position;
    pending_result.local_exception = memory.expected_exception;
    pending_result.trap = memory.fault && (!pending_result.is_fof || memory.fault_position == 0);
    pending_result.trap_exception = pending_result.trap ? memory.expected_exception : 0;
    pending_result.expected_vstart = pending_result.trap ? memory.fault_position : 0;
    if (pending_result.is_fof) begin
        pending_result.tail_expected = !pending_result.trap;
        pending_result.min_final_vl = pending_result.trap ? pending_result.initial_vl :
            int'(pending_result.initial_vl != 0);
        pending_result.max_final_vl = memory.fault && !pending_result.trap ?
            memory.fault_position : pending_result.initial_vl;
    end
    if (pending_result.is_store) begin
        if (!build_store_result(item, address, memory, pending_result, reason)) return 0;
    end else if (!build_load_result(item, memory, pending_result, reason)) return 0;
    pending_result.valid = 1;
    result = pending_result;
    return 1;
endfunction
