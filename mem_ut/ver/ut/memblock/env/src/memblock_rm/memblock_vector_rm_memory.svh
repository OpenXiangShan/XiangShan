// 包含于独立向量RM内；按程序序固定字节，不改变框架提交/回收，也不宣告最终比较PASS。

function void enable_memory_stage();
    if (progress.commit_count != 0 || memory_commits.num() != 0) begin
        memory_failure(0, "memory consumer must attach before the first commit");
        return;
    end
    memory_stage_enabled = 1;
    reference_memory.synchronize(mem_access_base_sequence::shared_mem_generation);
endfunction

function memory_progress_t read_memory_progress(); return memory_progress; endfunction

// 高频路径只消费已到达的有限采样队列；无数据时O(1)，不扫描指令表。
function void service_memory_paths();
    cmo_path_agent_xaction batch;
    while (memory_path_fifo != null && memory_path_fifo.try_get(batch)) begin
        if (memory_stage_enabled) memory_errors.consume(batch);
    end
endfunction

local function void memory_failure(input memblock_uid_t uid, input string reason);
    memory_commit_t entry;
    if (memory_commits.exists(uid)) begin
        entry = memory_commits[uid];
        if (entry.state == VECTOR_MEMORY_ERROR) return;
        if (scalar_peer!=null && entry.state==VECTOR_MEMORY_WAIT && entry.main_input.valid &&
            entry.main_input.op_class inside {MEMBLOCK_OP_CLASS_V_LOAD,MEMBLOCK_OP_CLASS_V_STORE}) begin
            memblock_rm_readonly_api::vector_instance_view_t inst;
            rm_vector_writes_t no_writes;
            inst='{valid:1,table_generation:progress.table_generation,uid:uid,
                dynamic_epoch:entry.event_item.dynamic_epoch,rob_key:entry.event_item.rob_key};
            scalar_peer.publish_vector_reference(inst,entry.event_item.reset_epoch,entry.memory_generation,
                entry.event_item.commit_sample,entry.main_input.op_class==MEMBLOCK_OP_CLASS_V_STORE,0,no_writes);
        end
        entry.state = VECTOR_MEMORY_ERROR; entry.reason = reason;
        memory_commits[uid] = entry;
    end
    material_loss = 1;
    memory_progress.errors++;
    `uvm_error("VEC_RM_MEMORY", $sformatf("uid=%0d %s", uid, reason))
endfunction

// 所有提交只同步捕获材料，绝不在回调里等待前一UID；标量写入使用独立只读桥。
local function void capture_memory_commit(input longint unsigned generation,
    input memblock_commit_event_t ev);
    memory_commit_t entry;
    memblock_rm_readonly_api::status_view_t status;
    memblock_rm_readonly_api::tlb_request_context_view_t frozen;
    task_view_t scalar;
    access_position_t pos;
    string reason;
    if (memory_commits.exists(ev.uid)) begin
        if (memory_commits[ev.uid].event_item.dynamic_epoch != ev.dynamic_epoch ||
            memory_commits[ev.uid].event_item.rob_key != ev.rob_key)
            memory_failure(ev.uid, "commit identity changed before memory consumption");
        return;
    end
    if (ev.uid < memory_progress.next_uid) begin
        memory_failure(ev.uid, "already consumed UID committed twice"); return;
    end
    if (memory_commits.num() >= RETAINED_LIMIT) begin
        memory_failure(ev.uid, "memory capture capacity exhausted"); return;
    end
    entry.event_item = ev;
    entry.memory_generation = mem_access_base_sequence::shared_mem_generation;
    entry.event_item.checkpoint = null; // 此阶段不保存DUT写入快照，更不用它生成期望。
    entry.state = VECTOR_MEMORY_WAIT;
    if (!readonly_api.read_memory_commit_for_rm(generation, ev, entry.main_input, status, frozen)) begin
        memory_commits[ev.uid] = entry;
        memory_failure(ev.uid, "commit input is outside the valid capture window"); return;
    end
    memory_commits[ev.uid] = entry;
    memory_progress.captured++;
    if (entry.main_input.op_class != MEMBLOCK_OP_CLASS_STORE) return;
    if (memblock_op_behavior_util::is_guest_memory(entry.main_input.fu_type, entry.main_input.fu_op_type)) begin
        memory_failure(ev.uid, entry.main_input.atomic_std_valid_mask[0] ?
            "HSV reference effects are not modeled" : "HSV lacks a frozen STD operand");
        return;
    end
    scalar.uid = ev.uid; scalar.kind = VECTOR_TASK_STORE;
    scalar.instance = '{valid:1, table_generation:generation, uid:ev.uid,
        dynamic_epoch:ev.dynamic_epoch, rob_key:ev.rob_key};
    scalar.reset_epoch = ev.reset_epoch; scalar.commit_sample = ev.commit_sample;
    scalar.fault_committed = ev.kind == MEMBLOCK_COMMIT_FAULT;
    scalar.static_input.cfg.v_mode = MEMBLOCK_VEC_MODE_STRIDED;
    scalar.access_plan.kind = VECTOR_TASK_STORE;
    pos.position_idx = 0; pos.needs_memory = 1; pos.va_valid = 1;
    pos.vaddr = entry.main_input.src_0 + {{52{entry.main_input.imm[11]}}, entry.main_input.imm[11:0]};
    pos.width_bytes = 1 << entry.main_input.fu_op_type[1:0];
    pos.write_data_valid = 1;
    pos.write_data = entry.main_input.atomic_std_valid_mask[0] ?
        entry.main_input.atomic_std_data_flat[63:0] : entry.main_input.src_0;
    entry.scalar_store_data = pos.write_data;
    scalar.access_plan.positions = new[1]; scalar.access_plan.positions[0] = pos;
    if (!pos.write_data_valid || !build_address_candidate(scalar, entry.scalar_address, reason, 1, frozen)) begin
        memory_failure(ev.uid, {"scalar Store reference input unavailable: ", reason}); return;
    end
    memory_commits[ev.uid] = entry;
endfunction

// 找最老参考异常；缺失后缀不能成为无写依据，只有独立已知故障才能裁剪它。
local function bit memory_fault_boundary(input address_candidate_t address,
    output bit found, output int unsigned position, output int unsigned byte_offset,
    output bit [23:0] exception_vec, output string reason, input bit mab_prefix_proven = 0);
    found = 0; position = 0; byte_offset = 0; exception_vec = 0; reason = "";
    foreach (address.positions[i]) begin
        if (!address.positions[i].needs_memory) continue;
        foreach (address.positions[i].bytes_by_offset[b]) begin
            if (mab_prefix_proven && address.pending_mab_suffix &&
                i == address.pending_position && b == address.pending_byte) return 1;
            if (address.positions[i].bytes_by_offset[b].exception_vec != 0) begin
                found = 1; position = i; byte_offset = b;
                exception_vec = address.positions[i].bytes_by_offset[b].exception_vec;
                return 1;
            end
            if (!address.positions[i].bytes_by_offset[b].evaluated ||
                !address.positions[i].bytes_by_offset[b].pa_valid) begin
                reason = "required address is missing before the independent fault boundary";
                return 0;
            end
        end
        if (address.positions[i].bytes_by_offset.size() != address.positions[i].width_bytes) begin
            reason = "address range is incomplete before the independent fault boundary";
            return 0;
        end
    end
    return 1;
endfunction

local function bit prove_mab_prefix_fault(input task_view_t item, input address_candidate_t address);
    address_position_t pos;
    address_byte_t addr;
    vector_memory_error_observer::error_byte_t first, evidence;
    pos = address.positions[address.pending_position];
    for (int b = 0; b < address.pending_byte; b++) begin
        addr = pos.bytes_by_offset[b];
        if (!addr.evaluated || !addr.pa_valid || addr.exception_vec != 0 ||
            !memory_errors.read_byte(item.instance, pos.source_data_uop, addr.paddr[47:0],
                item.commit_sample, evidence) ||
            !evidence.first_mab_split || !(evidence.denied || evidence.corrupt) ||
            evidence.va_block != addr.effective_vaddr[31:4]) return 0;
        if (b == 0) first = evidence;
        else if (evidence != first) return 0;
    end
    return address.pending_byte != 0;
endfunction

// Store的实际fault/vstart只作交叉检查；绝不把它直接拿来裁剪参考写入。
local function bit validate_store_boundary(input task_view_t item,
    input memblock_rm_readonly_api::vector_retained_view_t retained,
    input memory_candidate_t candidate, output string reason);
    bit actual_fault;
    int unsigned oldest;
    bit [23:0] actual_exception;
    actual_fault = 0; oldest = '1; actual_exception = 0; reason = "";
    foreach (retained.uops[i]) begin
        if (!retained.uops[i].terminal || !(retained.uops[i].written_back || retained.uops[i].fault)) begin
            reason = "Store DATA lacks a returned final result"; return 0;
        end
        if (retained.uops[i].exception_vec == 0) continue;
        if (!retained.uops[i].wb_snapshot.valid) begin
            reason = "faulting Store DATA lacks its raw vstart snapshot"; return 0;
        end
        if (!actual_fault || int'(retained.uops[i].wb_snapshot.vstart) < oldest) begin
            oldest = retained.uops[i].wb_snapshot.vstart;
            actual_exception = retained.uops[i].exception_vec;
            actual_fault = 1;
        end
    end
    if (candidate.fault != actual_fault || candidate.fault != retained.fault ||
        (candidate.fault && (oldest != candidate.fault_position || actual_exception != candidate.expected_exception))) begin
        reason = $sformatf("Store boundary mismatch expected fault=%0d element=%0d exception=%h actual fault=%0d element=%0d exception=%h",
            candidate.fault, candidate.fault_position, candidate.expected_exception, actual_fault, oldest, actual_exception);
        return 0;
    end
    return 1;
endfunction

// 首先完整建立候选；材料缺失或边界不一致时不留下半条Store的参考写入。
local function bit build_memory_candidate(input task_view_t item, input address_candidate_t address,
    input memblock_rm_readonly_api::vector_retained_view_t retained,
    output memory_candidate_t candidate, output string reason);
    memory_candidate_t empty_candidate;
    memory_position_t position;
    memory_byte_t byte_result;
    address_byte_t addr;
    vector_reference_memory::written_byte_t producer;
    vector_memory_error_observer::error_byte_t error_material;
    bit found, from_store, stopped, mab_prefix_proven;
    int unsigned fault_pos, fault_byte;
    bit [23:0] exception_vec;
    byte unsigned value;
    candidate = empty_candidate;
    reason = "";
    if (!address.valid || address.instance != item.instance || address.reset_epoch != item.reset_epoch ||
        address.positions.size() != item.access_plan.positions.size()) begin
        reason = "memory plan/address execution identity mismatch"; return 0;
    end
    mab_prefix_proven = 0;
    if (address.pending_mab_suffix) begin
        mab_prefix_proven = item.kind == VECTOR_TASK_LOAD && prove_mab_prefix_fault(item, address);
        if (!mab_prefix_proven) begin
            reason = $sformatf("required reference mapping missing position=%0d byte=%0d VA=0x%0h; no independent first-split fault",
                address.pending_position, address.pending_byte, address.pending_va);
            return 0;
        end
    end
    if (!memory_fault_boundary(address, found, fault_pos, fault_byte, exception_vec, reason, mab_prefix_proven)) return 0;
    candidate.instance = item.instance; candidate.reset_epoch = item.reset_epoch;
    candidate.memory_generation = reference_memory.generation();
    candidate.is_store = item.kind == VECTOR_TASK_STORE;
    candidate.fault = found; candidate.fault_position_valid = found;
    candidate.fault_position = fault_pos; candidate.expected_exception = exception_vec;
    candidate.positions = new[item.access_plan.positions.size()];
    if (candidate.is_store && !validate_store_boundary(item, retained, candidate, reason)) return 0;
    stopped = 0;
    foreach (item.access_plan.positions[i]) begin
        position.position_idx = i;
        position.bytes_by_offset = new[item.access_plan.positions[i].needs_memory ? item.access_plan.positions[i].width_bytes : 0];
        foreach (position.bytes_by_offset[b]) begin
            byte_result = '0;
            position.bytes_by_offset[b] = byte_result;
            // strided/indexed单元素fault不写；unit-stride先前16B片段允许已生效的字节前缀。
            if (found && (i > fault_pos || (i == fault_pos &&
                (item.static_input.cfg.v_mode != MEMBLOCK_VEC_MODE_UNIT_STRIDE || b >= fault_byte)))) continue;
            if (stopped) continue;
            if (b >= address.positions[i].bytes_by_offset.size()) begin
                reason = "normal memory byte has no captured address"; return 0;
            end
            addr = address.positions[i].bytes_by_offset[b];
            if (!addr.evaluated || !addr.pa_valid || addr.exception_vec != 0) begin
                reason = "normal memory byte has an invalid address/permission"; return 0;
            end
            byte_result.paddr = addr.paddr[47:0];
            if (candidate.is_store) begin
                if (!item.access_plan.positions[i].write_data_valid) begin
                    reason = "Store has no frozen input byte"; return 0;
                end
                byte_result.value = item.access_plan.positions[i].write_data[b*8 +: 8];
                byte_result.valid = 1; candidate.write_bytes++;
            end else begin
                if (!memory_errors.read_byte(item.instance, item.access_plan.positions[i].source_data_uop,
                    byte_result.paddr, item.commit_sample, error_material)) begin
                    reason = $sformatf("missing independent data-error material DATA=%0d position=%0d byte=%0d PA=%h",
                        item.access_plan.positions[i].source_data_uop, i, b, byte_result.paddr);
                    return 0;
                end
                byte_result.denied = error_material.denied;
                byte_result.corrupt = error_material.corrupt;
                if (error_material.denied || error_material.corrupt) begin
                    if (!candidate.fault || i < candidate.fault_position) begin
                        candidate.fault = 1; candidate.fault_position_valid = 1; candidate.fault_position = i;
                        candidate.expected_exception = 0;
                        candidate.expected_exception[5] = error_material.denied;
                        candidate.expected_exception[19] = error_material.corrupt;
                    end
                    stopped = 1;
                end else begin
                    if (!reference_memory.read_byte(byte_result.paddr, value, from_store, producer)) begin
                        reason = $sformatf("required initialized backing absent PA=%h", byte_result.paddr); return 0;
                    end
                    byte_result.valid = 1; byte_result.value = value; byte_result.from_store = from_store;
                    byte_result.producer_uid = producer.uid; byte_result.producer_position = producer.position;
                    byte_result.producer_table_generation = producer.table_generation;
                    candidate.data_bytes++;
                    if (from_store) candidate.store_source_bytes++; else candidate.backing_source_bytes++;
                end
            end
            position.bytes_by_offset[b] = byte_result;
        end
        candidate.positions[i] = position;
    end
    candidate.valid = 1;
    return 1;
endfunction

// 参考写入严格沿元素号/字节递增；不读取实际SQ或SBuffer的值与执行时间。
local function void apply_reference_writes(input memory_candidate_t candidate);
    foreach (candidate.positions[i])
        foreach (candidate.positions[i].bytes_by_offset[b])
            if (candidate.positions[i].bytes_by_offset[b].valid)
                reference_memory.write_byte(candidate.positions[i].bytes_by_offset[b].paddr,
                    candidate.positions[i].bytes_by_offset[b].value, candidate.instance.table_generation,
                    candidate.instance.uid, i);
endfunction

// 在应用第一个字节前核对全部参考地址、属性和冻结操作数。
local function bit apply_scalar_uncache(const ref memory_commit_t entry,
    const ref memblock_rm::dual_uncache_effect_t effect);
    address_position_t pos;
    address_byte_t address;
    bit found;
    int unsigned position, offset;
    bit [23:0] exception_vec;
    string reason;
    if (!entry.scalar_address.valid || entry.scalar_address.positions.size()!=1 ||
        !memory_fault_boundary(entry.scalar_address,found,position,offset,exception_vec,reason)) return 0;
    if (effect.pre_fault)
        return found && exception_vec==effect.expected_exception && !effect.writes &&
               !effect.rejected && effect.size==0;
    if (found || effect.rejected==effect.writes || (effect.rejected && effect.nc)) return 0;
    pos=entry.scalar_address.positions[0];
    if (effect.size==0 || effect.size>8 || pos.bytes_by_offset.size()!=effect.size) return 0;
    for (int b=0;b<effect.size;b++) begin
        address=pos.bytes_by_offset[b];
        if (!address.evaluated || !address.pa_valid || address.exception_vec!=0 ||
            !address.uncache || (address.pbmt==1)!=effect.nc || address.paddr!=effect.pa[b] ||
            entry.scalar_store_data[8*b+:8]!=effect.data[8*b+:8]) return 0;
    end
    if (effect.rejected) return 1;
    for (int b=0;b<effect.size;b++) begin
        reference_memory.write_byte(effect.pa[b],effect.data[8*b+:8],progress.table_generation,
                                    entry.event_item.uid,0);
        track_checkpoint_byte(effect.pa[b]);
    end
    return 1;
endfunction

// 先验证原子指令读到的旧值和真实写回，再一次应用已通过标量比较的参考字节。
local function bit apply_scalar_special(const ref memory_commit_t entry,
    const ref memblock_rm::dual_special_effect_t effect);
    vector_reference_memory::written_byte_t producer;
    int unsigned vector_sources;
    bit from_store;
    byte unsigned value;
    bit [47:0] pa;
    vector_sources = 0;
    if (effect.read_size>16) return 0;
    for (int b=0; b<effect.read_size; b++) begin
        pa = effect.base_pa+b;
        if (!reference_memory.read_byte(pa,value,from_store,producer) ||
            value!=effect.old_value[b*8+:8] || value!=effect.actual_old[b*8+:8]) return 0;
        if (from_store && producer.table_generation==progress.table_generation) begin
            if (producer.uid>=entry.event_item.uid) return 0;
            if (scalar_peer.is_dual_vector_writer(producer.uid)) vector_sources++;
        end
    end
    for (int b=0; b<64; b++) begin
        if (!effect.write_mask[b]) continue;
        pa = effect.base_pa+b;
        value = effect.op_class==MEMBLOCK_OP_CLASS_CBO ? 0 : effect.data[b*8+:8];
        reference_memory.write_byte(pa,value,progress.table_generation,entry.event_item.uid,0);
        if (compare_enabled) track_checkpoint_byte(pa);
    end
    scalar_peer.finish_dual_special(entry.event_item.uid,vector_sources);
    return 1;
endfunction

// 只检查当前程序序前缀；后UID捕获独立进行，READY后必须等待消费者确认再推进。
function void service_memory();
    memory_commit_t entry;
    task_view_t item;
    address_candidate_t address;
    memory_candidate_t candidate;
    result_expectation_t expectation;
    memblock_rm_readonly_api::vector_retained_view_t retained;
    memblock_rm_readonly_api::status_view_t status;
    string reason;
    memblock_uid_t uid;
    if (!memory_stage_enabled || reset_blocked) return;
    service_memory_paths();
    if (!mem_access_base_sequence::is_shared_memory_lifecycle_initialized()) return;
    reference_memory.synchronize(mem_access_base_sequence::shared_mem_generation);
    repeat (SERVICE_BATCH_SIZE) begin
        uid = memory_progress.next_uid;
        if (!memory_commits.exists(uid)) return;
        entry = memory_commits[uid];
        if (entry.state != VECTOR_MEMORY_WAIT) return;
        if (entry.event_item.reset_epoch != memblock_sync_pkg::get_l2tlb_current_reset_epoch() ||
            entry.memory_generation != mem_access_base_sequence::shared_mem_generation) begin
            memory_failure(uid, "captured commit belongs to an old reset or physical-memory lifetime"); return;
        end
        if (entry.main_input.op_class inside {MEMBLOCK_OP_CLASS_V_LOAD, MEMBLOCK_OP_CLASS_V_STORE}) begin
            if (!tasks_by_uid.exists(uid) || !tasks_by_uid[uid].terminal) return;
            item = tasks_by_uid[uid];
            if (!read_address_candidate(item.instance, address) || !read_retained(item.instance, retained)) begin
                memory_failure(uid, "committed vector lost address or terminal material"); return;
            end
            if (item.kind == VECTOR_TASK_LOAD && memory_errors.watermark < item.commit_sample) return;
            if (!build_memory_candidate(item, address, retained, candidate, reason)) begin
                memory_failure(uid, reason); return;
            end
            if (result_stage_enabled && !build_result_expectation(item, address, candidate, expectation, reason)) begin
                memory_failure(uid, {"result expectation: ", reason}); return;
            end
            // 发布同一份参考计算的最终 PA 字节。实际比较仍由 service_comparison 独立完成。
            if (scalar_peer!=null) begin
                rm_vector_writes_t writes;
                if (!expectation.valid || expectation.instance!=item.instance ||
                    expectation.store_final.size()>expectation.data_count*RESULT_BYTES) begin
                    memory_failure(uid,"invalid or oversized vector reference result"); return;
                end
                foreach (expectation.store_final[i]) begin
                    store_byte_expectation_t winner;
                    winner=expectation.store_final[i];
                    if (!expectation.is_store || winner.policy!=STORE_EXPECT_WRITE ||
                        !winner.source_valid || !winner.pa_known || writes.exists(winner.pa)) begin
                        memory_failure(uid,"invalid or duplicate final Store byte"); return;
                    end
                    writes[winner.pa]=winner.value;
                end
                scalar_peer.publish_vector_reference(expectation.instance,expectation.reset_epoch,
                    expectation.memory_generation,item.commit_sample,expectation.is_store,1,writes);
            end
            if (candidate.is_store) apply_reference_writes(candidate);
            memory_by_uid[uid] = candidate;
            if (result_stage_enabled) begin
                current_result = expectation;
                if (expectation.is_store) result_progress.stores++;
                else result_progress.loads++;
            end
            entry.state = VECTOR_MEMORY_READY; entry.reason = "reference bytes/effects ready; final check NOT_RUN";
            memory_commits[uid] = entry;
            memory_progress.ready++;
            return;
        end
        if (!readonly_api.read_status_for_rm(uid, status) || !status.terminal_done) return;
        if (compare_enabled && entry.main_input.op_class == MEMBLOCK_OP_CLASS_CHECK_STORE &&
            !compare_checkpoint(entry.event_item)) return;
        if (entry.main_input.op_class == MEMBLOCK_OP_CLASS_STORE) begin
            bit found;
            int unsigned fault_pos, fault_byte;
            bit [23:0] exception_vec;
            bit [63:0] data;
            memblock_rm::dual_uncache_effect_t effect;
            bit routed;
            routed=0;
            if (scalar_peer!=null && !scalar_peer.read_dual_uncache(entry.event_item,
                progress.table_generation,routed,effect)) begin
                memory_failure(uid,"scalar Uncache commit identity mismatch"); return;
            end
            if (routed) begin
                if (!effect.ready) return;
                if (status.fault!=(effect.expected_exception!=0) ||
                    !apply_scalar_uncache(entry,effect)) begin
                    memory_failure(uid,"scalar Uncache reference geometry/data mismatch"); return;
                end
                scalar_peer.finish_dual_uncache(uid);
            end else begin
                if (!memory_fault_boundary(entry.scalar_address, found, fault_pos, fault_byte, exception_vec, reason) ||
                    found != status.fault || (found && exception_vec != status.exception_vec)) begin
                    memory_failure(uid, {"scalar Store boundary unavailable/mismatched: ", reason}); return;
                end
                if (!found) foreach (entry.scalar_address.positions[0].bytes_by_offset[b]) begin
                    if (entry.scalar_address.positions[0].bytes_by_offset[b].uncache) begin
                        memory_failure(uid,"scalar Uncache Store requires verified scalar effect"); return;
                    end
                end
                data = entry.scalar_store_data;
                if (!found) foreach (entry.scalar_address.positions[0].bytes_by_offset[b]) begin
                    reference_memory.write_byte(entry.scalar_address.positions[0].bytes_by_offset[b].paddr[47:0],
                        data[b*8 +: 8], progress.table_generation, uid, 0);
                    if (compare_enabled) track_checkpoint_byte(entry.scalar_address.positions[0].bytes_by_offset[b].paddr[47:0]);
                end
            end
            memory_progress.scalar_stores++;
        end else if (entry.main_input.op_class inside {MEMBLOCK_OP_CLASS_AMO, MEMBLOCK_OP_CLASS_CBO}) begin
            memblock_rm::dual_special_effect_t special;
            if (scalar_peer==null || !scalar_peer.read_dual_special(entry.event_item,progress.table_generation,
                entry.main_input.op_class,entry.main_input.fu_op_type,special)) begin
                memory_failure(uid,"AMO/CBO requires matching scalar commit evidence"); return;
            end
            if (!special.ready) return;
            if (special.fault!=status.fault || !apply_scalar_special(entry,special)) begin
                memory_failure(uid,"AMO/CBO terminal or old value mismatch"); return;
            end
            memory_progress.scalar_special++;
        end else memory_progress.scalar_skips++;
        memory_commits.delete(uid);
        memory_progress.next_uid++; memory_progress.consumed++;
    end
endfunction

function bit read_memory_candidate(input memblock_rm_readonly_api::vector_instance_view_t instance,
    output memory_candidate_t candidate);
    memory_candidate_t empty_candidate;
    candidate = empty_candidate;
    if (!memory_stage_enabled || !instance.valid || instance.uid != memory_progress.next_uid ||
        !memory_by_uid.exists(instance.uid) || memory_by_uid[instance.uid].instance != instance ||
        memory_by_uid[instance.uid].memory_generation != mem_access_base_sequence::shared_mem_generation ||
        memory_by_uid[instance.uid].reset_epoch != memblock_sync_pkg::get_l2tlb_current_reset_epoch()) return 0;
    candidate = memory_by_uid[instance.uid];
    return candidate.valid;
endfunction

// 由阶段独立验收或后续最终checker调用；本接口不替调用者宣称比较通过。
local function bit consume_memory_candidate(input memblock_rm_readonly_api::vector_instance_view_t instance);
    memory_candidate_t candidate;
    if (!read_memory_candidate(instance, candidate)) return 0;
    if (result_stage_enabled) begin
        if (!current_result.valid || current_result.instance != instance) return 0;
        clear_result();
        result_progress.consumed++;
    end
    memory_errors.release_instance(instance);
    memory_by_uid.delete(instance.uid); memory_commits.delete(instance.uid);
    memory_progress.next_uid++; memory_progress.consumed++;
    return 1;
endfunction
