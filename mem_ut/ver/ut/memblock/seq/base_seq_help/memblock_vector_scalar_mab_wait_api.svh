// 混合向量watchdog读取既有标量来源，不更新标量执行状态或RM字段。
function void reset_vector_scalar_diagnostic();
    scalar_mab_consumed_valid=0;scalar_mab_consumed_uid=0;scalar_mab_consumed_epoch=0;
    scalar_mab_consumed_sample=0;scalar_mab_consumed_raw_version=0;scalar_mab_consumed_count=0;
    foreach(scalar_replay_binding[i]) scalar_replay_binding[i]='0;
    scalar_mab_binding='0;memblock_sync_pkg::vector_scalar_mab_tracking=0;
    memblock_sync_pkg::vector_scalar_mab_lifecycle='0;
endfunction

// 抽象职责：只按活动ROB及原VA识别MAB标量owner；LQ释放不改变本只读合同。
// 与Replay reader独立，不接触状态、资源、响应排期或随机状态。
function bit probe_vector_scalar_mab_owner(input bit rob_flag,input bit [7:0] rob_value,
    input bit [63:0] original_vaddr,input int unsigned sample_flush_epoch,
    output memblock_sync_pkg::vector_scalar_cache_owner_t owner);
    memblock_uid_t uid;
    memblock_rob_key_t rob;
    status_transaction status;
    owner='0;rob='{flag:rob_flag,value:rob_value};
    if(vector_external_provider==null || !lookup_active_uid_by_rob(rob,uid) ||
       uid>=main_table_by_uid.size() || main_table_by_uid[uid]==null || status_by_uid[uid]==null ||
       !(main_table_by_uid[uid].op_class inside {MEMBLOCK_OP_CLASS_INT_LOAD,MEMBLOCK_OP_CLASS_FP_LOAD}) ||
       main_table_by_uid[uid].vaddr!=original_vaddr) return 0;
    status=status_by_uid[uid];
    if(!status.active || !status.enq || !status.load_dispatched || status.writeback || status.load_writeback ||
       status.rob_commit || status.fault || status.exception_pending || status.replay_pending ||
       status.redirect_pending || status.flushed || status.issue_killed || status.terminal_done ||
       status.load_issue_epoch==0 || !status.load_instance_flush_epoch_valid ||
       !status.active_instance_flush_epoch_valid || sample_flush_epoch<status.load_instance_flush_epoch ||
       sample_flush_epoch<status.active_instance_flush_epoch || sample_flush_epoch>memblock_sync_pkg::dispatch_flush_epoch ||
       status.get_rob_key()!=rob) return 0;
    owner.valid=1;owner.uid=uid;owner.dynamic_epoch=status.dynamic_epoch;owner.issue_epoch=status.load_issue_epoch;
    owner.instance_flush_epoch=status.load_instance_flush_epoch;
    owner.activation_flush_epoch=status.active_instance_flush_epoch;return 1;
endfunction

// 抽象职责：后发布者维护当前标量分片首运输身份；先处理当前producer的明确撤销，
// 再等待联合水位。分片切换仅在lifecycle健康且已合法接受时重置。
function void observe_vector_scalar_mab_binding(input longint unsigned sample_seq);
    memblock_sync_pkg::vector_scalar_mab_lifecycle_t trace;
    memblock_sync_pkg::vector_scalar_cache_owner_t owner;
    memblock_sync_pkg::vector_mshr_validity_t mshr;
    memblock_sync_pkg::vector_external_a_t accepted_a;
    memblock_vector_external_response_t response;
    bit observer_current,provider_current,dependency_accepted;
    if(vector_external_provider==null || !memblock_sync_pkg::vector_scalar_mab_tracking || sample_seq==0 ||
       sample_seq!=memblock_sync_pkg::peek_current_dut_global_sample()) return;
    trace=memblock_sync_pkg::vector_scalar_mab_lifecycle;
    observer_current=memblock_sync_pkg::vector_external_capture_valid &&
        memblock_sync_pkg::vector_external_capture_sample==sample_seq && trace.sample_seq==sample_seq;
    provider_current=vector_external_provider.published_sample()==sample_seq;
    if(observer_current && (scalar_mab_binding.incarnation!=trace.incarnation ||
       scalar_mab_binding.raw_version!=trace.raw_version)) begin
        scalar_mab_binding='0;scalar_mab_binding.incarnation=trace.incarnation;
        scalar_mab_binding.raw_version=trace.raw_version;scalar_mab_binding.cur_ptr=trace.cur_ptr;
        scalar_mab_binding.owner=trace.owner;
    end
    if(observer_current && scalar_mab_binding.cur_ptr!=trace.cur_ptr) begin
        if(!trace.tracked || trace.poisoned ||
           trace.raw_version!=memblock_sync_pkg::vector_flow_observation_version ||
           trace.reset_epoch!=memblock_sync_pkg::get_l2tlb_current_reset_epoch() ||
           !probe_vector_scalar_mab_owner(trace.rob_flag,trace.rob_value,
             trace.original_vaddr,trace.sample_flush_epoch,owner) || owner!=trace.owner) begin
            scalar_mab_binding.poisoned=1;return;
        end
        scalar_mab_binding='0;scalar_mab_binding.incarnation=trace.incarnation;
        scalar_mab_binding.raw_version=trace.raw_version;scalar_mab_binding.cur_ptr=trace.cur_ptr;
        scalar_mab_binding.owner=trace.owner;
    end
    if(scalar_mab_binding.poisoned) return;
    if(observer_current && (!trace.tracked || trace.poisoned ||
       trace.raw_version!=memblock_sync_pkg::vector_flow_observation_version ||
       trace.reset_epoch!=memblock_sync_pkg::get_l2tlb_current_reset_epoch() ||
       !probe_vector_scalar_mab_owner(trace.rob_flag,trace.rob_value,trace.original_vaddr,
         trace.sample_flush_epoch,owner) || owner!=trace.owner ||
       (scalar_mab_binding.valid && scalar_mab_binding.owner!=trace.owner))) begin
        scalar_mab_binding.poisoned=1;return;
    end
    if(observer_current && !trace.has_miss && !trace.pending && scalar_mab_binding.valid) begin
        scalar_mab_binding='0;scalar_mab_binding.incarnation=trace.incarnation;
        scalar_mab_binding.raw_version=trace.raw_version;scalar_mab_binding.cur_ptr=trace.cur_ptr;
        scalar_mab_binding.owner=trace.owner;
    end
    if(scalar_mab_binding.valid &&
       (scalar_mab_binding.raw_version!=memblock_sync_pkg::vector_flow_observation_version ||
        !vector_external_provider.response_domain_current(scalar_mab_binding.response))) begin
        scalar_mab_binding.poisoned=1;return;
    end
    accepted_a=memblock_sync_pkg::vector_external_a[trace.mshr_id];
    dependency_accepted=trace.tracked && trace.has_miss && accepted_a.valid &&
        accepted_a.source==trace.mshr_id && accepted_a.raw_version==trace.raw_version &&
        accepted_a.mshr_generation==trace.mshr_generation &&
        accepted_a.mshr_allocation_sample==trace.mshr_allocation_sample &&
        accepted_a.line_addr[47:6]==trace.paddr[47:6];
    if(provider_current && (scalar_mab_binding.valid || dependency_accepted)) begin
        if(!vector_external_provider.healthy(sample_seq) ||
           !vector_external_provider.read_source(trace.mshr_id,response) ||
           response.phase!=MEMBLOCK_EXTERNAL_QUEUED || !vector_external_provider.response_domain_current(response) ||
           (scalar_mab_binding.valid && scalar_mab_binding.response!=response)) begin
            scalar_mab_binding.poisoned=1;return;
        end
    end
    if(scalar_mab_binding.valid && scalar_mab_binding.last_joint_sample+1<sample_seq) begin
        scalar_mab_binding.poisoned=1;return;
    end
    if(!observer_current || !provider_current || !trace.tracked || !trace.has_miss) return;
    mshr=memblock_sync_pkg::vector_mshr_validity[trace.mshr_id];
    if(!mshr.valid || mshr.generation!=trace.mshr_generation ||
       mshr.allocation_sample!=trace.mshr_allocation_sample || mshr.line_addr[47:6]!=trace.paddr[47:6] ||
       memblock_sync_pkg::vector_diag_mshr_revoked[trace.mshr_id]) begin
        scalar_mab_binding.poisoned=1;return;
    end
    if(!accepted_a.valid) begin
        if(scalar_mab_binding.valid) scalar_mab_binding.poisoned=1;
        return;
    end
    if(!dependency_accepted || accepted_a.accept_sample<mshr.allocation_sample ||
       accepted_a.accept_sample>sample_seq || !vector_external_provider.healthy(sample_seq) ||
       !vector_external_provider.read_source(trace.mshr_id,response) ||
       response.phase!=MEMBLOCK_EXTERNAL_QUEUED || response.source!=accepted_a.source ||
       response.line_addr!=accepted_a.line_addr || response.accept_sample!=accepted_a.accept_sample ||
       response.token==0 || response.source_generation==0 || response.owner_generation==0 ||
       !vector_external_provider.response_domain_current(response)) begin
        scalar_mab_binding.poisoned=1;return;
    end
    if(!scalar_mab_binding.valid) begin
        scalar_mab_binding.valid=1;scalar_mab_binding.response=response;
    end else if(scalar_mab_binding.response!=response) scalar_mab_binding.poisoned=1;
    scalar_mab_binding.last_joint_sample=sample_seq;
endfunction

// 抽象职责：只读证明指定 UID 的 MAB 当前分片 MISS 仍在等待同代、已封存的 QUEUED 响应；
// 不消费宏级 HOLD 额度，不修改执行、binding 或响应状态。
function bit scalar_mab_lifecycle_external_wait_expected(input memblock_uid_t uid,
    input longint unsigned sample_seq);
    memblock_sync_pkg::vector_scalar_mab_lifecycle_t trace;
    memblock_sync_pkg::vector_scalar_cache_owner_t owner;
    memblock_sync_pkg::vector_mshr_validity_t mshr;
    memblock_sync_pkg::vector_external_a_t accepted_a;
    memblock_vector_external_response_t response;
    longint unsigned capture_sample;
    if(vector_external_provider==null || sample_seq!=memblock_sync_pkg::peek_current_dut_global_sample() ||
       !memblock_sync_pkg::vector_lane_capture_current(sample_seq) ||
       !memblock_sync_pkg::vector_external_capture_valid ||
       !memblock_sync_pkg::vector_scalar_mab_tracking || !vector_external_provider.healthy(sample_seq) ||
       flush_in_progress || active_redirect.valid || has_pending_redirect_drive() ||
       vector_protected_rob.num()!=0 || vector_protected_sq.num()!=0 ||
       redirect_deleted_owner_window_active) return 0;
    capture_sample=memblock_sync_pkg::vector_external_capture_sample;
    trace=memblock_sync_pkg::vector_scalar_mab_lifecycle;
    if(!trace.tracked || trace.poisoned || !trace.has_miss || trace.sample_seq!=capture_sample ||
       trace.admission_sample==0 || trace.request_sample<=trace.admission_sample ||
       trace.first_miss_sample<=trace.admission_sample || trace.first_miss_sample>capture_sample ||
       !trace.request_seen || trace.request_vaddr==0 || trace.request_mask==0 ||
       trace.request_fullva!=trace.original_vaddr || trace.cur_ptr!=scalar_mab_binding.cur_ptr ||
       trace.mshr_generation==0 || trace.mshr_allocation_sample==0 ||
       trace.raw_version!=memblock_sync_pkg::vector_flow_observation_version ||
       trace.reset_epoch!=memblock_sync_pkg::get_l2tlb_current_reset_epoch() ||
       trace.owner.uid!=uid || !probe_vector_scalar_mab_owner(trace.rob_flag,trace.rob_value,
         trace.original_vaddr,trace.sample_flush_epoch,owner) || owner!=trace.owner ||
       !scalar_mab_binding.valid || scalar_mab_binding.poisoned ||
       scalar_mab_binding.incarnation!=trace.incarnation ||
       scalar_mab_binding.raw_version!=trace.raw_version ||
       scalar_mab_binding.owner!=trace.owner ||
       (scalar_mab_binding.last_joint_sample!=capture_sample &&
        scalar_mab_binding.last_joint_sample!=sample_seq)) return 0;
    mshr=memblock_sync_pkg::vector_mshr_validity[trace.mshr_id];
    accepted_a=memblock_sync_pkg::vector_external_a[trace.mshr_id];
    if(!mshr.valid || memblock_sync_pkg::vector_diag_mshr_revoked[trace.mshr_id] ||
       mshr.generation!=trace.mshr_generation || mshr.allocation_sample!=trace.mshr_allocation_sample ||
       mshr.line_addr[47:6]!=trace.paddr[47:6] || !accepted_a.valid ||
       accepted_a.source!=trace.mshr_id || accepted_a.raw_version!=trace.raw_version ||
       accepted_a.mshr_generation!=mshr.generation || accepted_a.mshr_allocation_sample!=mshr.allocation_sample ||
       accepted_a.line_addr!=mshr.line_addr || accepted_a.accept_sample<mshr.allocation_sample ||
       accepted_a.accept_sample>sample_seq || !vector_external_provider.read_source(trace.mshr_id,response) ||
       response!=scalar_mab_binding.response || response.phase!=MEMBLOCK_EXTERNAL_QUEUED ||
       response.accept_sample!=accepted_a.accept_sample || response.source!=accepted_a.source ||
       response.line_addr!=accepted_a.line_addr || !vector_external_provider.response_domain_current(response)) return 0;
    return 1;
endfunction

// 抽象职责：只在原finish消费当前最老标量分片的同代QUEUED等待，每sample最多一次HOLD。
function bit consume_vector_scalar_mab_lifecycle_wait(input longint unsigned sample_seq);
    memblock_sync_pkg::vector_scalar_mab_lifecycle_t trace;
    memblock_uid_t uid;
    if(!vector_scalar_diagnostic_candidate() || !vector_scalar_diagnostic_sample_settled(sample_seq) ||
       sample_seq!=memblock_sync_pkg::peek_current_dut_global_sample() ||
       !memblock_sync_pkg::vector_scalar_mab_tracking || !vector_external_provider.healthy(sample_seq) ||
       flush_in_progress || active_redirect.valid || has_pending_redirect_drive() ||
       vector_protected_rob.num()!=0 || vector_protected_sq.num()!=0 || redirect_deleted_owner_window_active) return 0;
    uid=dispatch_progress.terminal_done_uid;
    if(!scalar_mab_lifecycle_external_wait_expected(uid,sample_seq)) return 0;
    trace=memblock_sync_pkg::vector_scalar_mab_lifecycle;
    if(scalar_mab_consumed_valid && scalar_mab_consumed_uid==uid &&
       scalar_mab_consumed_epoch==trace.owner.dynamic_epoch &&
       scalar_mab_consumed_raw_version==trace.raw_version &&
       scalar_mab_consumed_sample==sample_seq) return 0;
    scalar_mab_consumed_valid=1;scalar_mab_consumed_uid=uid;
    scalar_mab_consumed_epoch=trace.owner.dynamic_epoch;
    scalar_mab_consumed_raw_version=trace.raw_version;scalar_mab_consumed_sample=sample_seq;
    scalar_mab_consumed_count++;return 1;
endfunction


// 严格域启动后永不回退，即使当前占用不存在、已poison或已完成分片。
function bit consume_vector_scalar_mab_external_wait_sample(input longint unsigned sample_seq);
    if(memblock_sync_pkg::vector_scalar_mab_tracking) return consume_vector_scalar_mab_lifecycle_wait(sample_seq);
    return consume_vector_scalar_mab_transient_external_wait_sample(sample_seq);
endfunction
function bit vector_scalar_diagnostic_candidate();
    memblock_uid_t uid;
    uid=dispatch_progress.terminal_done_uid;
    return vector_external_provider!=null && uid<main_trans_num &&
        uid<main_table_by_uid.size() && main_table_by_uid[uid]!=null &&
        main_table_by_uid[uid].op_class inside {MEMBLOCK_OP_CLASS_INT_LOAD,MEMBLOCK_OP_CLASS_FP_LOAD};
endfunction

// 抽象职责：在真实MISS发生时只读现有活跃映射，封存普通标量load的唯一动态归属。
function bit probe_vector_scalar_cache_owner(input bit rob_flag,input bit [7:0] rob_value,
    input bit lq_flag,input bit [6:0] lq_value,input int unsigned sample_flush_epoch,
    output memblock_sync_pkg::vector_scalar_cache_owner_t owner);
    memblock_uid_t uid,lq_uid;
    memblock_rob_key_t rob;
    memblock_lq_key_t lq;
    status_transaction status;
    owner='0;rob='{flag:rob_flag,value:rob_value};lq='{flag:lq_flag,value:lq_value};
    if(vector_external_provider==null || !lookup_active_uid_by_rob(rob,uid) ||
       !lookup_active_uid_by_lq(lq,lq_uid) || uid!=lq_uid || uid>=main_table_by_uid.size() ||
       main_table_by_uid[uid]==null || status_by_uid[uid]==null ||
       !(main_table_by_uid[uid].op_class inside {MEMBLOCK_OP_CLASS_INT_LOAD,MEMBLOCK_OP_CLASS_FP_LOAD})) return 0;
    status=status_by_uid[uid];
    if(!status.active || !status.enq || !status.active_lq_mapped || !status.load_dispatched ||
       status.writeback || status.load_writeback || status.rob_commit || status.fault ||
       status.exception_pending || status.replay_pending || status.redirect_pending || status.flushed ||
       status.issue_killed || status.terminal_done || status.load_issue_epoch==0 ||
       !status.load_instance_flush_epoch_valid || !status.active_instance_flush_epoch_valid ||
       sample_flush_epoch<status.load_instance_flush_epoch || sample_flush_epoch<status.active_instance_flush_epoch ||
       sample_flush_epoch>memblock_sync_pkg::dispatch_flush_epoch || status.get_rob_key()!=rob ||
       status.lqIdx_flag!=lq_flag || status.lqIdx_value!=lq_value) return 0;
    owner.valid=1;owner.uid=uid;owner.dynamic_epoch=status.dynamic_epoch;owner.issue_epoch=status.load_issue_epoch;
    owner.instance_flush_epoch=status.load_instance_flush_epoch;
    owner.activation_flush_epoch=status.active_instance_flush_epoch;
    return 1;
endfunction

// 抽象职责：双producer的后发布者封存全部当前trace的首个完整响应，完全独立于最老UID。
function void observe_vector_scalar_replay_bindings(input longint unsigned sample_seq);
    memblock_sync_pkg::vector_scalar_replay_observation_t trace;
    memblock_sync_pkg::vector_scalar_cache_owner_t owner;
    memblock_sync_pkg::vector_mshr_validity_t mshr;
    memblock_sync_pkg::vector_external_a_t accepted_a;
    memblock_vector_external_response_t response;
    vector_scalar_replay_binding_t binding;
    if(vector_external_provider==null || sample_seq==0 ||
       sample_seq!=memblock_sync_pkg::peek_current_dut_global_sample() ||
       vector_external_provider.published_sample()!=sample_seq ||
       !memblock_sync_pkg::vector_external_capture_valid ||
       memblock_sync_pkg::vector_external_capture_sample!=sample_seq ||
       memblock_sync_pkg::vector_scalar_replay_sample!=sample_seq) return;
    foreach(memblock_sync_pkg::vector_scalar_replay[i]) begin
        trace=memblock_sync_pkg::vector_scalar_replay[i];
        if(!trace.valid) continue;
        binding=scalar_replay_binding[i];
        if(binding.incarnation!=trace.incarnation || binding.raw_version!=trace.raw_version) begin
            binding='0;binding.incarnation=trace.incarnation;binding.raw_version=trace.raw_version;binding.owner=trace.owner;
        end
        if(binding.poisoned) continue;
        if(trace.sample_seq!=sample_seq || trace.raw_version!=memblock_sync_pkg::vector_flow_observation_version ||
           trace.reset_epoch!=memblock_sync_pkg::get_l2tlb_current_reset_epoch() ||
           trace.mshr_id>=16 || !vector_external_provider.healthy(sample_seq) ||
           !probe_vector_scalar_cache_owner(trace.rob_flag,trace.rob_value,trace.lq_flag,trace.lq_value,
               trace.sample_flush_epoch,owner) || owner!=trace.owner) begin
            binding.poisoned=1;scalar_replay_binding[i]=binding;continue;
        end
        mshr=memblock_sync_pkg::vector_mshr_validity[trace.mshr_id];
        accepted_a=memblock_sync_pkg::vector_external_a[trace.mshr_id];
        if(!mshr.valid || mshr.generation!=trace.mshr_generation ||
           mshr.allocation_sample!=trace.mshr_allocation_sample || mshr.line_addr[47:6]!=trace.paddr[47:6] ||
           memblock_sync_pkg::vector_diag_mshr_revoked[trace.mshr_id]) begin
            binding.poisoned=1;scalar_replay_binding[i]=binding;continue;
        end
        if(!accepted_a.valid || !vector_external_provider.read_source(trace.mshr_id,response)) begin
            if(binding.valid) binding.poisoned=1;
            scalar_replay_binding[i]=binding;continue;
        end
        if(accepted_a.source!=trace.mshr_id || accepted_a.line_addr!=mshr.line_addr ||
           accepted_a.mshr_generation!=mshr.generation || accepted_a.mshr_allocation_sample!=mshr.allocation_sample ||
           accepted_a.raw_version!=trace.raw_version || accepted_a.accept_sample<mshr.allocation_sample ||
           accepted_a.accept_sample>sample_seq || response.source!=accepted_a.source ||
           response.line_addr!=accepted_a.line_addr || response.accept_sample!=accepted_a.accept_sample ||
           response.token==0 || response.source_generation==0 || response.owner_generation==0 ||
           !vector_external_provider.response_domain_current(response)) begin
            // 当前A/响应未完整关联时不授资格；已有封存绝不能换另一身份。
            if(binding.valid) binding.poisoned=1;
            scalar_replay_binding[i]=binding;continue;
        end
        if(!binding.valid) begin binding.valid=1;binding.response=response;end
        else if(binding.response!=response) binding.poisoned=1;
        if(response.phase!=MEMBLOCK_EXTERNAL_QUEUED) binding.poisoned=1;
        scalar_replay_binding[i]=binding;
    end
endfunction

// 抽象职责：只读证明指定 UID 在物理 LQ head 位置上仍有已封存的 Replay QUEUED 等待；
// 不消费宏级 HOLD 额度，不修改执行、binding 或响应状态。
function bit scalar_replay_external_wait_expected(input memblock_uid_t uid,
    input longint unsigned sample_seq);
    status_transaction status;
    memblock_sync_pkg::vector_scalar_replay_observation_t trace;
    memblock_sync_pkg::vector_scalar_cache_owner_t owner;
    memblock_sync_pkg::vector_scalar_mab_observation_t mab;
    memblock_sync_pkg::vector_mshr_validity_t mshr;
    memblock_sync_pkg::vector_external_a_t accepted_a;
    memblock_vector_external_response_t response;
    vector_scalar_replay_binding_t binding;
    longint unsigned capture_sample;
    int unsigned idx;
    if(vector_external_provider==null || sample_seq!=memblock_sync_pkg::peek_current_dut_global_sample() ||
       !memblock_sync_pkg::vector_lane_capture_current(sample_seq) ||
       !memblock_sync_pkg::vector_external_capture_valid || !vector_external_provider.healthy(sample_seq) ||
       flush_in_progress || active_redirect.valid || has_pending_redirect_drive() ||
       vector_protected_rob.num()!=0 || vector_protected_sq.num()!=0 ||
       redirect_deleted_owner_window_active) return 0;
    capture_sample=memblock_sync_pkg::vector_external_capture_sample;
    if(uid>=main_trans_num || uid>=main_table_by_uid.size() || main_table_by_uid[uid]==null ||
       status_by_uid[uid]==null) return 0;
    status=get_status(uid);idx=status.lqIdx_value;
    if(idx>=`MEMBLOCK_DUT_LQ_SIZE || !memblock_sync_pkg::vector_scalar_lq_head_valid ||
       memblock_sync_pkg::vector_scalar_lq_head_flag!=status.lqIdx_flag ||
       memblock_sync_pkg::vector_scalar_lq_head_value!=status.lqIdx_value) return 0;
    trace=memblock_sync_pkg::vector_scalar_replay[idx];binding=scalar_replay_binding[idx];
    if(!trace.valid || !trace.replay_matched || !trace.owner.valid || trace.lq_value!=idx ||
       trace.replay_slot>=72 || trace.sample_seq!=capture_sample || trace.incarnation==0 ||
       trace.miss_sample==0 || trace.miss_sample>capture_sample ||
       trace.raw_version!=memblock_sync_pkg::vector_flow_observation_version ||
       trace.reset_epoch!=memblock_sync_pkg::get_l2tlb_current_reset_epoch() || trace.owner.uid!=uid ||
       !probe_vector_scalar_cache_owner(trace.rob_flag,trace.rob_value,trace.lq_flag,trace.lq_value,
           trace.sample_flush_epoch,owner) || owner!=trace.owner ||
       !binding.valid || binding.poisoned || binding.incarnation!=trace.incarnation ||
       binding.raw_version!=trace.raw_version || binding.owner!=trace.owner) return 0;
    mab=memblock_sync_pkg::vector_scalar_mab;
    if(mab.valid && mab.rob_flag==trace.rob_flag && mab.rob_value==trace.rob_value) return 0;
    mshr=memblock_sync_pkg::vector_mshr_validity[trace.mshr_id];
    accepted_a=memblock_sync_pkg::vector_external_a[trace.mshr_id];
    if(!mshr.valid || mshr.generation!=trace.mshr_generation || mshr.allocation_sample!=trace.mshr_allocation_sample ||
       mshr.line_addr[47:6]!=trace.paddr[47:6] || memblock_sync_pkg::vector_diag_mshr_revoked[trace.mshr_id] ||
       !accepted_a.valid || accepted_a.source!=trace.mshr_id || accepted_a.raw_version!=trace.raw_version ||
       accepted_a.mshr_generation!=mshr.generation || accepted_a.mshr_allocation_sample!=mshr.allocation_sample ||
       accepted_a.line_addr!=mshr.line_addr || accepted_a.accept_sample<mshr.allocation_sample ||
       accepted_a.accept_sample>sample_seq || !vector_external_provider.read_source(trace.mshr_id,response) ||
       response!=binding.response || response.source!=accepted_a.source ||
       response.line_addr!=accepted_a.line_addr || response.accept_sample!=accepted_a.accept_sample ||
       response.phase!=MEMBLOCK_EXTERNAL_QUEUED) return 0;
    return 1;
endfunction

// 抽象职责：只读证明指定标量Replay仍停在外部A接受前的共享容量等待；
// 只保持lane年龄，不消费宏级HOLD、不写binding、执行或响应状态。
function bit scalar_replay_pre_a_wait_expected(input memblock_uid_t uid,
    input longint unsigned sample_seq);
    status_transaction status;
    memblock_sync_pkg::vector_scalar_replay_observation_t trace;
    memblock_sync_pkg::vector_scalar_cache_owner_t owner;
    memblock_sync_pkg::vector_scalar_mab_observation_t mab;
    vector_scalar_replay_binding_t binding;
    memblock_sync_pkg::vector_mshr_validity_t mshr;
    memblock_sync_pkg::vector_external_a_t accepted_a;
    memblock_sync_pkg::vector_pre_a_hardware_t hw;
    memblock_vector_pre_a_root_t root;
    memblock_vector_external_response_t response;
    longint unsigned capture_sample;
    int unsigned idx;
    bit target_at_head;
    if(vector_external_provider==null || sample_seq!=memblock_sync_pkg::peek_current_dut_global_sample() ||
       !memblock_sync_pkg::vector_lane_capture_current(sample_seq) ||
       !memblock_sync_pkg::vector_external_capture_valid || !vector_external_provider.healthy(sample_seq) ||
       flush_in_progress || active_redirect.valid || has_pending_redirect_drive() ||
       vector_protected_rob.num()!=0 || vector_protected_sq.num()!=0 ||
       redirect_deleted_owner_window_active || is_global_stop_prepare_requested() ||
       is_global_stop_requested()) return 0;
    capture_sample=memblock_sync_pkg::vector_external_capture_sample;
    if(uid>=main_trans_num || uid>=main_table_by_uid.size() || main_table_by_uid[uid]==null ||
       status_by_uid[uid]==null) return 0;
    status=get_status(uid);idx=status.lqIdx_value;
    if(idx>=`MEMBLOCK_DUT_LQ_SIZE || !memblock_sync_pkg::vector_scalar_lq_head_valid ||
       memblock_sync_pkg::vector_scalar_lq_head_flag!=status.lqIdx_flag ||
       memblock_sync_pkg::vector_scalar_lq_head_value!=status.lqIdx_value) return 0;
    trace=memblock_sync_pkg::vector_scalar_replay[idx];binding=scalar_replay_binding[idx];
    if(!trace.valid || !trace.replay_matched || !trace.owner.valid || trace.lq_value!=idx ||
       trace.replay_slot>=72 || trace.sample_seq!=capture_sample || trace.incarnation==0 ||
       trace.miss_sample==0 || trace.miss_sample>capture_sample ||
       trace.raw_version!=memblock_sync_pkg::vector_flow_observation_version ||
       trace.reset_epoch!=memblock_sync_pkg::get_l2tlb_current_reset_epoch() || trace.owner.uid!=uid ||
       !probe_vector_scalar_cache_owner(trace.rob_flag,trace.rob_value,trace.lq_flag,trace.lq_value,
           trace.sample_flush_epoch,owner) || owner!=trace.owner) return 0;
    mab=memblock_sync_pkg::vector_scalar_mab;
    if(mab.valid && mab.rob_flag==trace.rob_flag && mab.rob_value==trace.rob_value) return 0;
    if(binding.valid || binding.poisoned || binding.incarnation!=trace.incarnation ||
       binding.raw_version!=trace.raw_version || binding.owner!=trace.owner) return 0;
    mshr=memblock_sync_pkg::vector_mshr_validity[trace.mshr_id];
    accepted_a=memblock_sync_pkg::vector_external_a[trace.mshr_id];
    if(!mshr.valid || memblock_sync_pkg::vector_diag_mshr_revoked[trace.mshr_id] ||
       mshr.generation!=trace.mshr_generation || mshr.allocation_sample!=trace.mshr_allocation_sample ||
       mshr.line_addr[47:6]!=trace.paddr[47:6] || accepted_a.valid ||
       vector_external_provider.read_source(trace.mshr_id,response)) return 0;
    hw=memblock_sync_pkg::vector_pre_a_hardware;
    if(!hw.valid || hw.sample_seq!=capture_sample || hw.raw_version!=trace.raw_version ||
       $isunknown(hw.acquire_pending) || hw.acquire_pending=='0 ||
       hw.internal_ready!==1'b0 || hw.fifo_full!==1'b1 ||
       hw.external_valid!==1'b1 || hw.external_ready!==1'b0) return 0;
    target_at_head=(hw.external_source==trace.mshr_id) && (hw.external_address==mshr.line_addr);
    if(!hw.acquire_pending[trace.mshr_id] && !target_at_head) return 0;
    if(!vector_external_provider.read_pre_a_root(root) || !root.complete || !root.valid ||
       root.sample_seq!=capture_sample || root.raw_version!=hw.raw_version ||
       root.raw_version!=trace.raw_version ||
       !root.previous.valid || !root.current.valid ||
       !root.previous.capacity_only || !root.current.capacity_only ||
       root.previous.sample_seq+1!=root.sample_seq || root.current.sample_seq!=root.sample_seq ||
       root.previous.drive_cycle+1!=root.service_cycle || root.current.drive_cycle!=root.service_cycle ||
       root.previous.drive_cycle+1!=root.current.drive_cycle ||
       root.previous.raw_version!=root.raw_version || root.current.raw_version!=root.raw_version ||
       root.previous.reset_epoch!=root.reset_epoch || root.current.reset_epoch!=root.reset_epoch ||
       root.previous.owner_generation!=root.owner_generation ||
       root.current.owner_generation!=root.owner_generation ||
       root.previous.pool_count!=root.previous.pool_limit ||
       root.current.pool_count!=root.current.pool_limit ||
       root.previous.pool_limit!=MEMBLOCK_DUT_DCACHE_A_MAX_OUTSTANDING ||
       root.current.pool_limit!=MEMBLOCK_DUT_DCACHE_A_MAX_OUTSTANDING ||
       root.previous.opcode!=root.current.opcode || !(root.current.opcode inside {4'd6,4'd7}) ||
       root.previous.source!=root.current.source || root.previous.address!=root.current.address ||
       root.previous.alias_bits!=root.current.alias_bits || root.previous.param!=root.current.param ||
       root.previous.size!=root.current.size ||
       root.current.source!=hw.external_source || root.current.address!=hw.external_address ||
       root.current.opcode!={1'b0,hw.external_opcode} || root.current.size!=hw.external_size ||
       root.current.param!=hw.external_param || root.current.alias_bits!=hw.external_alias ||
       root.eligible_now_count==0 || root.due_cycle<=root.service_cycle ||
       root.due_cycle-root.service_cycle>1000) return 0;
    if(target_at_head && (root.current.source!=trace.mshr_id ||
       root.current.address!=mshr.line_addr)) return 0;
    return 1;
endfunction

// 抽象职责：只消费已提前封存的当前最老标量Replay等待；不冷绑定，不修改执行状态。
function bit consume_vector_scalar_replay_external_wait_sample(input longint unsigned sample_seq);
    memblock_uid_t uid;
    status_transaction status;
    memblock_sync_pkg::vector_scalar_replay_observation_t trace;
    int unsigned idx;
    if(!vector_scalar_diagnostic_candidate() || !vector_scalar_diagnostic_sample_settled(sample_seq) ||
       sample_seq!=memblock_sync_pkg::peek_current_dut_global_sample() ||
       memblock_sync_pkg::vector_scalar_replay_sample!=sample_seq || !vector_external_provider.healthy(sample_seq) ||
       vector_external_provider.published_sample()!=sample_seq || flush_in_progress || active_redirect.valid ||
       has_pending_redirect_drive() || vector_protected_rob.num()!=0 || vector_protected_sq.num()!=0 ||
       redirect_deleted_owner_window_active) return 0;
    uid=dispatch_progress.terminal_done_uid;
    if(!scalar_replay_external_wait_expected(uid,sample_seq)) return 0;
    status=get_status(uid);idx=status.lqIdx_value;trace=memblock_sync_pkg::vector_scalar_replay[idx];
    if(scalar_mab_consumed_valid && scalar_mab_consumed_uid==uid &&
       scalar_mab_consumed_epoch==status.dynamic_epoch &&
       scalar_mab_consumed_raw_version==trace.raw_version &&
       scalar_mab_consumed_sample==sample_seq) return 0;
    scalar_mab_consumed_valid=1;scalar_mab_consumed_uid=uid;
    scalar_mab_consumed_epoch=status.dynamic_epoch;
    scalar_mab_consumed_raw_version=trace.raw_version;scalar_mab_consumed_sample=sample_seq;
    scalar_mab_consumed_count++;return 1;
endfunction

// 抽象职责：只读当前sample三个producer的完成水位，不把anchor本身当作发布完成。
function bit vector_scalar_diagnostic_sample_settled(input longint unsigned sample_seq);
    return vector_external_provider!=null &&
        vector_external_provider.published_sample()==sample_seq &&
        memblock_sync_pkg::vector_external_capture_valid &&
        memblock_sync_pkg::vector_external_capture_sample==sample_seq &&
        memblock_sync_pkg::vector_scalar_mab.sample_seq==sample_seq &&
        split_observed_sample_seq==sample_seq &&
        split_observed_reset_epoch==memblock_sync_pkg::get_l2tlb_current_reset_epoch();
endfunction
// 抽象职责：只读证明指定 UID 的瞬态 MAB 低段 MISS 仍有完整 QUEUED 响应；
// 不消费宏级 HOLD 额度，保持原有直接调用入口的独立合同。
function bit scalar_mab_transient_external_wait_expected(input memblock_uid_t uid,
    input longint unsigned sample_seq);
    memblock_uid_t resolved_uid;
    status_transaction status;
    memblock_first_split_access_context_t context_value;
    memblock_sync_pkg::vector_scalar_mab_observation_t raw;
    memblock_sync_pkg::vector_mshr_validity_t mshr;
    memblock_sync_pkg::vector_external_a_t accepted_a;
    memblock_vector_external_response_t response;
    memblock_rob_key_t rob;
    longint unsigned capture_sample;
    if(vector_external_provider==null || sample_seq!=memblock_sync_pkg::peek_current_dut_global_sample() ||
       !memblock_sync_pkg::vector_lane_capture_current(sample_seq) ||
       !memblock_sync_pkg::vector_external_capture_valid || !vector_external_provider.healthy(sample_seq) ||
       flush_in_progress || active_redirect.valid || has_pending_redirect_drive() ||
       vector_protected_rob.num()!=0 || vector_protected_sq.num()!=0 ||
       redirect_deleted_owner_window_active) return 0;
    capture_sample=memblock_sync_pkg::vector_external_capture_sample;
    if((split_observed_sample_seq!=capture_sample && split_observed_sample_seq!=sample_seq) ||
       split_observed_reset_epoch!=memblock_sync_pkg::get_l2tlb_current_reset_epoch()) return 0;
    if(uid>=main_trans_num || uid>=main_table_by_uid.size() || main_table_by_uid[uid]==null ||
       status_by_uid[uid]==null) return 0;
    status=get_status(uid);
    if(!status.active || !status.enq || !status.load_dispatched || status.writeback ||
       status.load_writeback || status.rob_commit || status.fault || status.exception_pending ||
       status.replay_pending || status.redirect_pending || status.flushed || status.issue_killed ||
       status.terminal_done) return 0;
    raw=memblock_sync_pkg::vector_scalar_mab;
    if(!raw.valid || !raw.has_miss || raw.isvec || raw.cur_ptr || raw.state!=3 || raw.uncache ||
       raw.exception || raw.raw_version!=memblock_sync_pkg::vector_flow_observation_version ||
       raw.reset_epoch!=memblock_sync_pkg::get_l2tlb_current_reset_epoch() ||
       raw.sample_seq!=capture_sample) return 0;
    rob='{flag:raw.rob_flag,value:raw.rob_value};
    if(!lookup_active_uid_by_rob(rob,resolved_uid) || resolved_uid!=uid) return 0;
    context_value=status.first_split_access;
    if(!context_value.valid || context_value.uid!=uid || context_value.dynamic_epoch!=status.dynamic_epoch ||
       context_value.reset_epoch!=raw.reset_epoch || context_value.rob_key!=rob ||
       context_value.original_vaddr!=raw.original_vaddr ||
       context_value.request_vaddr!=raw.miss_vaddr || context_value.response_vaddr!=raw.miss_vaddr ||
       context_value.request_sample_seq==0 || context_value.data_sample_seq<=context_value.request_sample_seq ||
       context_value.data_sample_seq>=context_value.response_sample_seq ||
       context_value.response_sample_seq!=capture_sample || !context_value.response_need_replay ||
       context_value.response_nc || context_value.response_mmio) return 0;
    mshr=memblock_sync_pkg::vector_mshr_validity[raw.mshr_id];
    accepted_a=memblock_sync_pkg::vector_external_a[raw.mshr_id];
    if(!mshr.valid || mshr.generation!=raw.mshr_generation ||
       mshr.allocation_sample!=raw.mshr_allocation_sample || mshr.line_addr[47:6]!=raw.paddr[47:6] ||
       !accepted_a.valid || accepted_a.source!=raw.mshr_id ||
       accepted_a.raw_version!=raw.raw_version || accepted_a.mshr_generation!=mshr.generation ||
       accepted_a.mshr_allocation_sample!=mshr.allocation_sample || accepted_a.line_addr!=mshr.line_addr ||
       accepted_a.accept_sample<mshr.allocation_sample) return 0;
    if(!vector_external_provider.read_source(raw.mshr_id,response) ||
       response.phase!=MEMBLOCK_EXTERNAL_QUEUED || response.source!=accepted_a.source ||
       response.line_addr!=accepted_a.line_addr || response.accept_sample!=accepted_a.accept_sample ||
       response.token==0 || response.source_generation==0 || response.owner_generation==0) return 0;
    return 1;
endfunction

// 抽象职责：同拍生产者完成后，消费一次真实低分片MISS的精确QUEUED证明；不清零年龄。
function bit consume_vector_scalar_mab_transient_external_wait_sample(input longint unsigned sample_seq);
    memblock_uid_t uid;
    status_transaction status;
    memblock_sync_pkg::vector_scalar_mab_observation_t raw;
    if(!vector_scalar_diagnostic_candidate() || !vector_scalar_diagnostic_sample_settled(sample_seq) ||
       sample_seq!=memblock_sync_pkg::peek_current_dut_global_sample() ||
       !vector_external_provider.healthy(sample_seq) || flush_in_progress || active_redirect.valid ||
       has_pending_redirect_drive() || vector_protected_rob.num()!=0 ||
       vector_protected_sq.num()!=0 || redirect_deleted_owner_window_active) return 0;
    uid=dispatch_progress.terminal_done_uid;
    if(!scalar_mab_transient_external_wait_expected(uid,sample_seq)) return 0;
    status=get_status(uid);raw=memblock_sync_pkg::vector_scalar_mab;
    if(scalar_mab_consumed_valid && scalar_mab_consumed_uid==uid &&
       scalar_mab_consumed_epoch==status.dynamic_epoch &&
       scalar_mab_consumed_raw_version==raw.raw_version &&
       scalar_mab_consumed_sample==sample_seq) return 0;
    scalar_mab_consumed_valid=1;scalar_mab_consumed_uid=uid;
    scalar_mab_consumed_epoch=status.dynamic_epoch;
    scalar_mab_consumed_raw_version=raw.raw_version;scalar_mab_consumed_sample=sample_seq;
    scalar_mab_consumed_count++;return 1;
endfunction

// 抽象职责：只读证明物理标量 LQ head 属于指定 UID 且仍在等待真实 QUEUED 响应；
// 供 lane 全局 Merge 诊断复用，不写 consumed 状态或任何执行、资源状态。
function bit scalar_lq_head_external_wait_expected(input memblock_uid_t uid,
    input memblock_lq_key_t head_lq,input bit head_rob_flag,input bit [7:0] head_rob_value,
    input longint unsigned sample_seq);
    memblock_uid_t lq_uid,rob_uid;
    memblock_rob_key_t head_rob,status_rob;
    status_transaction status;
    if(vector_external_provider==null || sample_seq!=memblock_sync_pkg::peek_current_dut_global_sample() ||
       !memblock_sync_pkg::vector_lane_capture_current(sample_seq) ||
       !memblock_sync_pkg::vector_external_capture_valid || !vector_external_provider.healthy(sample_seq) ||
       flush_in_progress || active_redirect.valid || has_pending_redirect_drive() ||
       vector_protected_rob.num()!=0 || vector_protected_sq.num()!=0 ||
       redirect_deleted_owner_window_active || is_global_stop_prepare_requested() ||
       is_global_stop_requested() || head_lq.value>=`MEMBLOCK_DUT_LQ_SIZE) return 0;
    if(!memblock_sync_pkg::vector_scalar_lq_head_valid ||
       memblock_sync_pkg::vector_scalar_lq_head_flag!=head_lq.flag ||
       memblock_sync_pkg::vector_scalar_lq_head_value!=head_lq.value) return 0;
    if(!lookup_active_uid_by_lq(head_lq,lq_uid) || lq_uid!=uid) return 0;
    if(uid<dispatch_progress.terminal_done_uid ||
       uid>=main_trans_num || uid>=main_table_by_uid.size() || main_table_by_uid[uid]==null ||
       status_by_uid[uid]==null) return 0;
    status=get_status(uid);head_rob='{flag:head_rob_flag,value:head_rob_value};
    status_rob=status.get_rob_key();
    if(status_rob!=head_rob || status.lqIdx_flag!=head_lq.flag || status.lqIdx_value!=head_lq.value)
        return 0;
    if(!status.active || !status.enq || !status.active_lq_mapped || !status.load_dispatched ||
       status.writeback || status.load_writeback || status.rob_commit || status.fault ||
       status.exception_pending || status.replay_pending || status.redirect_pending ||
       status.flushed || status.issue_killed || status.terminal_done) return 0;
    if(!(main_table_by_uid[uid].op_class inside {MEMBLOCK_OP_CLASS_INT_LOAD,MEMBLOCK_OP_CLASS_FP_LOAD}))
        return 0;
    if(!lookup_active_uid_by_rob(head_rob,rob_uid) || rob_uid!=uid) return 0;
    if(vec_runtime_table.exists(uid) ||
       vec_range_owner_by_lq.exists(rob_order_util::lq_to_map_key(head_lq))) return 0;
    if(memblock_sync_pkg::vector_scalar_mab_tracking) begin
        if(scalar_mab_lifecycle_external_wait_expected(uid,sample_seq)) return 1;
    end else begin
        if(scalar_mab_transient_external_wait_expected(uid,sample_seq)) return 1;
    end
    return scalar_replay_external_wait_expected(uid,sample_seq) ||
        scalar_replay_pre_a_wait_expected(uid,sample_seq);
endfunction
