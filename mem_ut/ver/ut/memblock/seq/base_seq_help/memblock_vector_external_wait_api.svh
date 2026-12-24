// 在common_data_transaction内include。只提供最老向量load诊断资格，不推进执行状态。
function bit vector_oldest_external_wait_expected();
    memblock_uid_t uid;
    memblock_vector_runtime rt;
    status_transaction status;
    memblock_vector_external_cache_key_t key;
    memblock_vector_external_dependency_t dependency;
    memblock_sync_pkg::vector_merge_validity_t merge;
    memblock_sync_pkg::vector_mshr_validity_t mshr;
    memblock_sync_pkg::vector_external_a_t accepted_a;
    memblock_vector_external_response_t response;
    longint unsigned sample_seq;
    int unsigned unfinished,remaining;
    bit [MEMBLOCK_DUT_MAX_LS_ELEM-1:0] full_release_mask;
    uid=dispatch_progress.terminal_done_uid;
    sample_seq=memblock_sync_pkg::peek_current_dut_global_sample();
    // 缓存外每拍检查健康/采样边界：无新raw的静默失效同样立即撤销资格。
    if(vector_external_provider==null || !vector_external_provider.healthy(sample_seq) ||
       !memblock_sync_pkg::vector_external_capture_valid ||
       memblock_sync_pkg::vector_external_capture_sample>sample_seq ||
       sample_seq-memblock_sync_pkg::vector_external_capture_sample>1 ||
       !vector_runtime_is_live(uid) || flush_in_progress || active_redirect.valid ||
       has_pending_redirect_drive() || vector_protected_rob.num()!=0 ||
       vector_protected_sq.num()!=0 || redirect_deleted_owner_window_active) return 0;
    rt=vec_runtime_table[uid];status=get_status(uid);
    if(rt.is_store || rt.is_fof || rt.canceled || rt.fault_count!=0 || rt.replay_pending_count!=0 ||
       !rt.initial_route_done || rt.routed_count!=rt.data_uop_num ||
       rt.enqueued_count!=rt.data_uop_num || status.rob_commit || status.redirect_pending ||
       status.flushed || status.issue_killed || !status.active || status.exception_pending || status.fault || status.replay_pending) return 0;
    key='0;key.diagnostic_version=rt.external_diagnostic_version;
    key.execution_version=rt.external_execution_version;
    key.provider_version=vector_external_provider.version();
    key.validity_version=memblock_sync_pkg::vector_external_validity_version;
    key.raw_version=memblock_sync_pkg::vector_flow_observation_version;
    key.epoch=rt.dynamic_epoch;key.enqueued=rt.enqueued_count;key.routed=rt.routed_count;
    key.written_back=rt.written_back_count;key.fault=rt.fault_count;
    key.released=rt.released_count;key.replay=rt.replay_pending_count;
    key.initial_route_done=rt.initial_route_done;key.canceled=rt.canceled;
    if(rt.external_cache_valid && key==rt.external_cache_key) return rt.external_cache_result;
    rt.external_cache_valid=1;rt.external_cache_key=key;rt.external_cache_result=0;
    unfinished=0;remaining=0;full_release_mask='0;
    for(int unsigned i=0;i<rt.range_size;i++) full_release_mask[i]=1;
    for(int unsigned i=0;i<rt.data_uop_num;i++) begin
        if(rt.uop[i].canceled || rt.uop[i].fault || rt.uop[i].replay_pending ||
           rt.uop[i].issue_pending || rt.uop[i].send_reserved || rt.uop[i].fire_count==0) return 0;
        if(rt.uop[i].written_back) begin
            if((rt.uop[i].released_mask & full_release_mask)!=full_release_mask) return 0;
            continue;
        end
        unfinished++;
        if(!rt.load_flow_budget_valid[i] || rt.external_diagnostic_invalid[i] ||
           rt.load_flow_completed[i]>=rt.load_flow_budget[i] ||
           rt.external_key_count[i]!=rt.load_flow_budget[i] ||
           rt.external_completed_count[i]!=rt.load_flow_completed[i]) return 0;
        remaining+=rt.load_flow_budget[i]-rt.load_flow_completed[i];
    end
    if(unfinished==0 || remaining==0) return 0;
    foreach(rt.external_dependencies[access_key]) begin
        dependency=rt.external_dependencies[access_key];
        if(dependency.completed) continue;
        if(!dependency.has_miss || !dependency.miss.handled_by_mshr ||
           dependency.miss.uop_idx>=rt.data_uop_num) return 0;
        if(rt.uop[dependency.miss.uop_idx].written_back) continue;
        if(dependency.miss.observation_version!=memblock_sync_pkg::vector_flow_observation_version ||
           dependency.miss.slot>=16 || dependency.miss.mshr_id>=16) return 0;
        merge=memblock_sync_pkg::vector_merge_validity[dependency.miss.slot];
        mshr=memblock_sync_pkg::vector_mshr_validity[dependency.miss.mshr_id];
        accepted_a=memblock_sync_pkg::vector_external_a[dependency.miss.mshr_id];
        if(!merge.valid || merge.rob_flag!=dependency.miss.rob_flag ||
           merge.rob_value!=dependency.miss.rob_value || merge.uop_idx!=dependency.miss.uop_idx ||
           merge.pdest!=dependency.miss.pdest || merge.generation!=dependency.miss.generation ||
           merge.allocation_sample!=dependency.miss.allocation_sample ||
           !mshr.valid || mshr.generation!=dependency.miss.mshr_generation ||
           mshr.allocation_sample!=dependency.miss.mshr_allocation_sample ||
           mshr.line_addr[47:6]!=dependency.miss.miss_paddr[47:6] ||
           !accepted_a.valid || accepted_a.raw_version!=memblock_sync_pkg::vector_flow_observation_version ||
           accepted_a.mshr_generation!=mshr.generation ||
           accepted_a.mshr_allocation_sample!=mshr.allocation_sample ||
           accepted_a.line_addr!=mshr.line_addr || accepted_a.accept_sample<mshr.allocation_sample) return 0;
        if(!vector_external_provider.read_source(dependency.miss.mshr_id,response) ||
           response.phase!=MEMBLOCK_EXTERNAL_QUEUED || response.source!=accepted_a.source ||
           response.line_addr!=accepted_a.line_addr || response.accept_sample!=accepted_a.accept_sample ||
           response.token==0 || response.source_generation==0 || response.owner_generation==0) return 0;
        if(dependency.bound && dependency.response!=response) return 0;
        if(!dependency.bound) begin
            dependency.bound=1;dependency.response=response;
            rt.external_dependencies[access_key]=dependency;
        end
    end
    rt.external_cache_result=1;return 1;
endfunction
