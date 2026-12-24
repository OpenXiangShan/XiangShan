// 在common_data_transaction内include；只向量真实拓扑启用，不修改普通flush语义。
function void reset_vector_terminal_drain();
    vector_external_provider=null;
    vector_terminal_required=0;vector_terminal_started=0;vector_terminal_invalid=0;
    vector_terminal_flush_enqueued=0;vector_terminal_flush_done=0;vector_terminal_sendover_valid=0;
    vector_terminal_flush_req_id=0;vector_terminal_sendover_time=0;
    vector_terminal_completion_observation=0;
    vector_terminal_identity='0;vector_terminal_snapshot_identity='0;
    vector_terminal_snapshot_valid=0;vector_terminal_snapshot_ready=0;
    vector_terminal_snapshot_sample=0;vector_terminal_memory_reader=null;
endfunction

function bit is_vector_terminal_drain_active();
    return vector_terminal_required && vector_terminal_started &&
           memblock_sync_pkg::dispatch_real_smoke_active;
endfunction

function memblock_vector_terminal_identity_t read_vector_terminal_identity();
    memblock_vector_terminal_identity_t identity;
    identity='0;
    identity.control_active=memblock_sync_pkg::control_runtime_handshake_active();
    if(identity.control_active)
        identity.control_epoch=memblock_sync_pkg::get_control_runtime_reset_epoch();
    identity.l2_epoch=memblock_sync_pkg::get_l2tlb_current_reset_epoch();
    identity.raw_version=memblock_sync_pkg::vector_flow_observation_version;
    return identity;
endfunction

// 抽象职责：明确拒绝本版不支持的mid-tail reset；不能把旧flush包装为新代完成。
function void invalidate_vector_terminal_drain(input string reason);
    if(!is_vector_terminal_drain_active()) return;
    vector_terminal_flush_done=0;vector_terminal_snapshot_valid=0;
    if(vector_terminal_invalid) return;
    vector_terminal_invalid=1;
    `uvm_error("VEC_TERMINAL_RESET",$sformatf("vector terminal drain invalidated: %s",reason))
endfunction

function bit check_vector_terminal_identity();
    if(vector_terminal_invalid) return 0;
    if(vector_terminal_identity!=read_vector_terminal_identity()) begin
        invalidate_vector_terminal_drain("request/reset/observation identity changed");
        return 0;
    end
    return 1;
endfunction

// 抽象职责：在公共runtime已排空后只入队一次末尾flush，通过原consumer实际发送。
function bit begin_vector_terminal_drain_if_needed();
    if(!vector_terminal_required || !memblock_sync_pkg::dispatch_real_smoke_active) return 1;
    if(!vector_terminal_started) begin
        vector_terminal_started=1;vector_terminal_identity=read_vector_terminal_identity();
        vector_terminal_flush_req_id=next_flushsb_req_id;
        vector_terminal_flush_enqueued=1;
        push_flushsb_request();
        `uvm_info("VEC_TERMINAL_DRAIN",$sformatf("tail drain started req_id=%0d",vector_terminal_flush_req_id),UVM_LOW)
        return 0;
    end
    return check_vector_terminal_identity() && vector_terminal_flush_done;
endfunction

function bit is_vector_terminal_flush_request(input int unsigned req_id);
    return is_vector_terminal_drain_active() && vector_terminal_flush_enqueued &&
           vector_terminal_flush_req_id==req_id;
endfunction

function void note_vector_terminal_sendover(input memblock_flushsb_req_t req);
    if(!is_vector_terminal_flush_request(req.req_id) || !check_vector_terminal_identity()) return;
    vector_terminal_sendover_time=$time;vector_terminal_sendover_valid=1;
endfunction

// 抽象职责：只对本次向量末尾flush加严格边沿边界；普通/owner请求仍沿原条件。
function bit vector_terminal_raw_can_complete(input memblock_sync_pkg::dispatch_raw_ctrl_t raw);
    if(!is_vector_terminal_flush_request(active_flushsb_req.req_id)) return 1;
    return check_vector_terminal_identity() && vector_terminal_sendover_valid &&
           raw.cycle>vector_terminal_sendover_time;
endfunction

function void note_vector_terminal_flush_complete(input memblock_flushsb_req_t req,
    input memblock_sync_pkg::dispatch_raw_ctrl_t raw);
    if(!is_vector_terminal_flush_request(req.req_id) || !check_vector_terminal_identity()) return;
    vector_terminal_flush_done=1;
    vector_terminal_completion_observation=raw.sb_is_empty_observation_seq;
    `uvm_info("VEC_TERMINAL_DRAIN",$sformatf("tail flush complete req_id=%0d observation=%0d sample_time=%0d",
        req.req_id,raw.sb_is_empty_observation_seq,raw.cycle),UVM_LOW)
endfunction

function bit vector_terminal_map_check_requested();
    if(!is_vector_terminal_drain_active() || !vector_terminal_flush_done ||
       !check_vector_terminal_identity() || !global_stop_prepare_requested) return 0;
    return ($time-global_stop_prepare_last_activity_time)>=MEMBLOCK_GLOBAL_STOP_PREPARE_QUIET_TIME &&
           global_stop_prepare_responder_samples_settled();
endfunction

// 抽象职责：接收responder本拍结算及arm后的只读摘要，过期/跨代摘要不能授权stop。
function void publish_vector_terminal_dcache_snapshot(input bit ready,
    input longint unsigned sample_seq);
    if(!is_vector_terminal_drain_active() || !check_vector_terminal_identity()) begin
        vector_terminal_snapshot_valid=0;return;
    end
    vector_terminal_snapshot_valid=(sample_seq!=0);
    vector_terminal_snapshot_ready=ready;vector_terminal_snapshot_sample=sample_seq;
    vector_terminal_snapshot_identity=read_vector_terminal_identity();
endfunction

function bit vector_terminal_can_commit_stop();
    memblock_sync_pkg::memblock_control_level_observation_t observation;
    longint unsigned current_sample;
    if(!vector_terminal_required || !memblock_sync_pkg::dispatch_real_smoke_active) return 1;
    if(!is_vector_terminal_drain_active() || !vector_terminal_flush_enqueued ||
       !vector_terminal_flush_done || !check_vector_terminal_identity()) return 0;
    current_sample=memblock_sync_pkg::peek_current_dut_global_sample();
    if(!memblock_sync_pkg::get_latest_control_sb_is_empty_observation(observation) ||
       !observation.level || observation.sample_seq!=current_sample ||
       observation.observation_seq<vector_terminal_completion_observation) return 0;
    if(!vector_terminal_snapshot_valid || !vector_terminal_snapshot_ready ||
       vector_terminal_snapshot_sample!=current_sample ||
       vector_terminal_snapshot_identity!=vector_terminal_identity ||
       vector_terminal_memory_reader==null) return 0;
    return vector_terminal_memory_reader.shared_batches_empty();
endfunction
