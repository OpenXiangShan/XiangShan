// Observation only. The sequence and the reference-memory cursor do not gate sampling.
function void enable_actual_stage();
    if (progress.commit_count != 0)
        `uvm_fatal("VEC_RM_ACTUAL", "actual observation must be enabled before execution")
    enable_result_stage();
    actual_stage_enabled = 1;
endfunction

local function void actual_failure(input string reason);
    material_loss = 1;
    `uvm_error("VEC_RM_ACTUAL", reason)
endfunction

local function void clear_actual();
    actual_paths.delete();
    actual_path_loss.delete();
    actual_exceptions.delete();
    actual_checkpoints.delete();
    actual_checkpoint_generation = 0;
    actual_sample = 0;
endfunction

local function void discard_canceled_actual(input actual_instance_t instance);
    if (actual_paths.exists(instance)) begin
        foreach (actual_paths[instance][i]) begin
            actual_path_t e;
            e = actual_paths[instance][i];
            if ((e.raw.kind == CMO_PATH_SQ_SBUFFER && e.raw.qual[1] === 1'b1 &&
                 e.raw.mask != 0) || e.raw.kind == CMO_PATH_SQ_UNCACHE_REQUEST)
                actual_failure($sformatf("canceled uid=%0d epoch=%0d transferred a store write",
                    instance.uid, instance.dynamic_epoch));
        end
    end
    actual_paths.delete(instance);
    actual_path_loss.delete(instance);
    actual_exceptions.delete(instance);
endfunction

// Independent acquisition failure, not inferred from a difference with expected bytes.
protected function void mark_actual_path_loss(input actual_instance_t instance);
    if (instance.valid && instance.table_generation==progress.table_generation)
        actual_path_loss[instance]=1;
endfunction

local function void capture_actual_exception(input actual_instance_t instance);
    memblock_rm_readonly_api::backend_exception_address_view_t view;
    if (readonly_api.read_backend_exception_address_for_rm(
        instance.uid, instance.dynamic_epoch, instance.rob_key, view))
        actual_exceptions[instance] = view;
endfunction

// Existing CHECK_STORE barriers can supply a stable downstream checkpoint.
// Copy the producer's data, without borrowing a handle or initiating a drain.
local function void capture_actual_checkpoint(input memblock_commit_event_t ev);
    memblock_store_checkpoint snapshot;
    if (ev.checkpoint == null || !ev.checkpoint.complete) return;
    if (actual_checkpoints.exists(ev.uid) || actual_checkpoints.num() >= ACTUAL_CHECKPOINT_LIMIT) begin
        actual_failure($sformatf("duplicate or over-capacity checkpoint uid=%0d",ev.uid));
        return;
    end
    snapshot = new();
    snapshot.complete = ev.checkpoint.complete;
    snapshot.owner = ev.checkpoint.owner;
    snapshot.uid = ev.checkpoint.uid;
    snapshot.rob_key = ev.checkpoint.rob_key;
    snapshot.reset_epoch = ev.checkpoint.reset_epoch;
    snapshot.dynamic_epoch = ev.checkpoint.dynamic_epoch;
    snapshot.boundary_sample = ev.checkpoint.boundary_sample;
    snapshot.drain_epoch = ev.checkpoint.drain_epoch;
    snapshot.data_by_line = ev.checkpoint.data_by_line;
    snapshot.valid_by_line = ev.checkpoint.valid_by_line;
    snapshot.corrupt_by_line = ev.checkpoint.corrupt_by_line;
    actual_checkpoints[ev.uid] = snapshot;
    actual_checkpoint_generation = progress.table_generation;
endfunction

function bit read_actual_checkpoint_byte(input longint unsigned generation,
    input memblock_uid_t boundary_uid, input longint unsigned pa,
    output longint unsigned sample, output byte unsigned value, output bit valid, corrupt);
    sample=0; value=0; valid=0; corrupt=0;
    if (generation != actual_checkpoint_generation ||
        !actual_checkpoints.exists(boundary_uid)) return 0;
    sample = actual_checkpoints[boundary_uid].boundary_sample;
    return actual_checkpoints[boundary_uid].read_byte(pa, value, valid, corrupt);
endfunction

function bit release_actual_checkpoint(input longint unsigned generation,
    input memblock_uid_t boundary_uid, input longint unsigned sample);
    if (generation != actual_checkpoint_generation || !actual_checkpoints.exists(boundary_uid) ||
        sample != actual_checkpoints[boundary_uid].boundary_sample) return 0;
    actual_checkpoints.delete(boundary_uid);
    return 1;
endfunction

local static function bit load_pa_sample_is_qualified(input cmo_path_probe_t raw);
    return raw.kind == CMO_PATH_LOAD_S3 && !$isunknown(raw.qual[13:0]) &&
        raw.qual[0] && raw.qual[1] && raw.qual[2] && raw.qual[3] &&
        !raw.qual[7] && raw.qual[8] && raw.qual[9] && raw.qual[12] && !raw.qual[13] &&
        !$isunknown({raw.aux,raw.addr,raw.mask}) && raw.mask != 0;
endfunction

// 只读扩展保留 MAB 实际返回，包括各次重试。原子集比较仍使用原判据。
local static function bit element_split_return(input cmo_path_probe_t raw);
    return raw.kind == CMO_PATH_LOAD_S3 && raw.vec_access === 1'b1 &&
        raw.qual[7:6] === 2'b11 && raw.qual[13] === 1'b0;
endfunction

// A synchronous monitor subscriber binds SQ ownership before the next
// sequence service can reclaim it. A raw valid pulse alone is not a write.
virtual function void write_vector_actual(input cmo_path_agent_xaction batch);
    actual_instance_t instance;
    actual_path_t event_item;
    cmo_path_probe_t raw;
    bit known_nonvector;
    if (!actual_stage_enabled || reset_blocked || batch == null || batch.reset_active) return;
    if (batch.sample_seq == 0 || batch.sample_seq <= actual_sample) begin
        actual_failure("nonmonotonic path sample");
        return;
    end
    actual_sample = batch.sample_seq;
    foreach (batch.events[i]) begin
        raw = batch.events[i];
        instance = '0;
        event_item = '0;
        case (raw.kind)
            CMO_PATH_SQ_SBUFFER: begin
                if (!readonly_api.read_vector_sq_effect_owner(raw.sq, raw.state[6:0],
                    batch.sample_seq, instance, event_item.sq, event_item.data_index,
                    event_item.sq_offset, event_item.attempt, known_nonvector)) begin
                    if (!known_nonvector && raw.qual[1] !== 1'b0)
                        actual_failure($sformatf("unattributed SQ transfer sq=%0d head=%0h sample=%0d",
                            raw.sq, raw.state[6:0], batch.sample_seq));
                    continue;
                end
                event_item.has_data_index = 1;
                if ($isunknown(raw.qual[1]) ||
                    (raw.qual[1] === 1'b1 && $isunknown({raw.addr,raw.mask})))
                    actual_failure("vector SQ transfer has unknown write qualification");
            end
            CMO_PATH_SQ_UNCACHE_REQUEST: begin
                if (!readonly_api.read_vector_uncache_effect_owner(raw.rob, instance)) continue;
                // This interface has a macro ROB, but no independently proven DATA index.
            end
            CMO_PATH_LOAD_S2, CMO_PATH_LOAD_S3: begin
                // The formal checker only consumes qualified S3 records here.
                // The independent data-error observer still receives the full stream.
                if (compare_enabled && !load_pa_sample_is_qualified(raw) &&
                    !(memblock_sync_pkg::common_enabled && $test$plusargs("vec_element_trace=1") &&
                      element_split_return(raw))) continue;
                if (raw.kind == CMO_PATH_LOAD_S2 &&
                    !(raw.qual[2] && raw.qual[3] && raw.qual[5] && !raw.qual[6])) continue;
                if (raw.kind == CMO_PATH_LOAD_S3 &&
                    !(compare_enabled && memblock_sync_pkg::common_enabled &&
                      $test$plusargs("vec_element_trace=1") && element_split_return(raw)) &&
                    !(raw.qual[0] && raw.qual[1] && raw.qual[12] && !raw.qual[13])) continue;
                if (!readonly_api.read_vector_error_owner_for_rm(raw.rob, raw.lq, raw.op, instance)) continue;
                event_item.has_data_index = 1;
                event_item.data_index = int'(raw.op);
            end
            default: continue;
        endcase
        if (instance.table_generation != progress.table_generation) continue;
        if (retained_by_uid.exists(instance.uid) &&
            retained_by_uid[instance.uid].instance == instance) begin
            actual_failure($sformatf("path sample arrived after uid=%0d resource retirement", instance.uid));
            continue;
        end
        if ((!actual_paths.exists(instance) && actual_paths.num() >= RETAINED_LIMIT) ||
            (actual_paths.exists(instance) && actual_paths[instance].size() >= ACTUAL_EVENTS_PER_INSTANCE)) begin
            mark_actual_path_loss(instance);
            actual_failure($sformatf("actual path capacity exhausted uid=%0d instances=%0d events=%0d kind=%0d",
                instance.uid, actual_paths.num(),
                actual_paths.exists(instance) ? actual_paths[instance].size() : 0, raw.kind));
            continue;
        end
        event_item.sample = batch.sample_seq;
        event_item.reset_epoch = memblock_sync_pkg::get_l2tlb_current_reset_epoch();
        event_item.flush_epoch = memblock_sync_pkg::dispatch_flush_epoch;
        event_item.raw = raw;
        actual_paths[instance].push_back(event_item);
    end
endfunction

// Terminal WB and TAIL come from the existing runtime snapshot. Path entries
// are independent raw samples: S2/S3 entries are not a final address/order verdict.
function bit read_actual_result(input actual_instance_t instance, output actual_result_t result);
    actual_result_t empty_result;
    task_view_t item;
    result = empty_result;
    if (!actual_stage_enabled || !read_retained(instance, result.terminal)) return 0;
    item = tasks_by_uid[instance.uid];
    result.reset_epoch = item.reset_epoch;
    result.commit_sample = item.commit_sample;
    result.path_capture_lost = actual_path_loss.exists(instance);
    if (actual_paths.exists(instance)) result.events = actual_paths[instance];
    if (actual_exceptions.exists(instance))
        result.exception_address = actual_exceptions[instance];
    return 1;
endfunction

local function bit actual_ready_to_release(input actual_instance_t instance);
    actual_result_t result;
    if (!read_actual_result(instance, result)) return 0;
    return result.terminal.valid;
endfunction

local function bit audit_actual();
    return actual_paths.num() == 0 && actual_exceptions.num() == 0 && actual_path_loss.num()==0 &&
        actual_checkpoints.num()==0;
endfunction
