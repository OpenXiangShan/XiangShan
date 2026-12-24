`ifndef MEMBLOCK_VECTOR_LANE_WAIT_API__SVH
`define MEMBLOCK_VECTOR_LANE_WAIT_API__SVH
// 只由同一局部阻塞基线调用。普通跨步读的本通道末次元素接收是一次进展，
// 不产生完成流、写回或等待豁免。缺少身份或回执时保留原计龄。
function bit memblock_vector_dispatch_xaction::lane_local_request_progress(
    input int unsigned lane,idx,input longint unsigned sample_seq,
    input memblock_vector_runtime rt,held_rt);
    memblock_sync_pkg::dispatch_raw_vec_flow_t allocation,receipt;
    memblock_vec_issue_item_t held;
    memblock_vec_access_t access;
    main_control_transaction tr,held_tr;
    status_transaction status,held_status;
    int unsigned budget,element,offset,count,held_idx;
    longint unsigned latest;
    bit [MEMBLOCK_DUT_MAX_LS_ELEM-1:0] seen;
    bit [63:0] address;
    if(lane>=2 || rt==null || held_rt==null || rt==held_rt ||
       rt.is_store || rt.is_fof || rt.is_ordered || rt.canceled ||
       rt.data_uop_num==0 || rt.data_uop_num>8 || idx>=rt.data_uop_num ||
       rt.range_size==0 || rt.range_size>MEMBLOCK_DUT_MAX_LS_ELEM ||
       idx>=rt.local_request_progress_seen.size() || rt.local_request_progress_seen[idx] ||
       idx>=rt.load_request_receipt_count.size() || idx>=rt.external_diagnostic_invalid.size() ||
       rt.external_diagnostic_invalid[idx] || rt.load_flow_completed[idx]!=0) return 0;
    budget=rt.load_flow_budget[idx];
    if(budget==0 || budget>31 || rt.load_request_receipt_count[idx]!=budget ||
       rt.load_request_receipts.num()>31*rt.data_uop_num ||
       !memblock_sync_pkg::normal_wait_freeze_current() ||
       sample_seq!=memblock_sync_pkg::peek_current_dut_global_sample() ||
       data.flush_in_progress || data.active_redirect.valid || data.has_pending_redirect_drive() ||
       data.is_global_stop_prepare_requested() || data.is_global_stop_requested() ||
       data.vector_protected_rob.num()!=0 || data.vector_protected_sq.num()!=0 ||
       data.redirect_deleted_owner_window_active || memblock_sync_pkg::vector_lane_ordered_wait[lane]) return 0;
    held=item_by_lane[lane];held_idx=held.vuopIdx;
    if(held_rt.is_store || held_rt.is_fof || held_rt.is_ordered || held_rt.canceled ||
       held_idx>=held_rt.uop.size() || !held_rt.uop[held_idx].send_reserved ||
       !held_rt.uop[held_idx].send_lane_valid || held_rt.uop[held_idx].send_lane!=lane ||
       held_rt.uop[held_idx].replay_seq!=held.replay_seq || held_rt.uop[held_idx].written_back ||
       held_rt.uop[held_idx].terminal || held_rt.uop[held_idx].fault || held_rt.uop[held_idx].canceled ||
       held_rt.uop[held_idx].replay_pending || rt.uop[idx].replay_pending || rt.uop[idx].terminal ||
       rt.fault_count!=0 || held_rt.fault_count!=0 ||
       rt.replay_pending_count!=0 || held_rt.replay_pending_count!=0) return 0;
    tr=data.get_main_transaction(rt.uid);held_tr=data.get_main_transaction(held.uid);
    status=data.get_status(rt.uid);held_status=data.get_status(held.uid);
    if(tr==null || held_tr==null || status==null || held_status==null) return 0;
    if(tr.vec_table==null || tr.op_class!=MEMBLOCK_OP_CLASS_V_LOAD ||
       held_tr.op_class!=MEMBLOCK_OP_CLASS_V_LOAD || !status.active || !held_status.active ||
       status.dynamic_epoch!=rt.dynamic_epoch || held_status.dynamic_epoch!=held.dynamic_epoch ||
       status.rob_commit || status.terminal_done || status.redirect_pending || status.flushed ||
       status.issue_killed || status.exception_pending || status.fault || status.replay_pending ||
       held_status.rob_commit || held_status.terminal_done || held_status.redirect_pending || held_status.flushed ||
       held_status.issue_killed || held_status.exception_pending || held_status.fault || held_status.replay_pending) return 0;
    if(tr.vec_table.static_cfg.v_mode!=MEMBLOCK_VEC_MODE_STRIDED ||
       tr.vec_table.static_cfg.v_form!=MEMBLOCK_VEC_FORM_NORMAL ||
       tr.vec_table.layout.data_uop_numLsElem!=rt.range_size || tr.vec_table.uop.size()!=rt.data_uop_num) return 0;
    allocation=rt.load_flow_allocation[idx].allocation;
    if(allocation.invalid_allocation || allocation.invalid_observation || allocation.flow_budget!=budget ||
       allocation.sample_flush_epoch!=rt.activation_flush_epoch || allocation.slot>=16 ||
       memblock_sync_pkg::vector_diag_merge_revoked[allocation.slot]) return 0;
    seen='0;count=0;latest=0;
    foreach(rt.load_request_receipts[key]) begin
        receipt=rt.load_request_receipts[key];
        if(receipt.uop_idx!=idx) continue;
        element=int'(receipt.elem_idx);
        if(!receipt.request_lane_valid || receipt.request_lane!=lane || key!=rt.load_request_key(receipt) ||
           receipt.flow_budget!=budget || receipt.handled_by_mshr || receipt.mab_identity_valid ||
           element<idx*rt.range_size || element>=(idx+1)*rt.range_size) return 0;
        offset=element-idx*rt.range_size;
        if(seen[offset] || int'(receipt.elem_inside)!=offset ||
           !tr.vec_table.get_access(element,1,access) || access.vuopIdx!=idx) return 0;
        address=tr.src_0+64'(access.offset);
        if(int'(address[3:0])+access.width_bytes>16 ||
           !normal_mab_wait_request_valid(rt,idx,element,offset,address,access.width_bytes,sample_seq)) return 0;
        seen[offset]=1;count++;
        if(receipt.sample_seq>latest) latest=receipt.sample_seq;
    end
    if(count!=budget || latest<=lane_progress_baseline[lane].established_sample ||
       latest>sample_seq || sample_seq-latest>1) return 0;
    for(int unsigned pos=0;pos<rt.range_size;pos++)
        if(tr.vec_table.get_access(idx*rt.range_size+pos,1,access)!=seen[pos]) return 0;
    rt.local_request_progress_seen[idx]=1;
    return 1;
endfunction

// 抽象职责：仅识别当前ordered本地访问晚于lane基线的首次真实MSHR接受。
// 每逻辑访问每lane只发一次诊断进展；不赋予WAIT、不计FLOW/WB/deq，不修改响应排期。
function bit memblock_vector_dispatch_xaction::lane_local_first_mshr_progress(
    input int unsigned lane,input bit pending,input longint unsigned sample_seq);
    return lane_local_dependency_stage_progress(lane,pending,sample_seq,0);
endfunction
// 抽象职责：同一local阻塞链只认可一次新内部A握手，不改变执行、响应或WAIT。
function bit memblock_vector_dispatch_xaction::lane_local_internal_a_progress(
    input int unsigned lane,input bit pending,input longint unsigned sample_seq);
    return lane_local_dependency_stage_progress(lane,pending,sample_seq,1);
endfunction
function bit memblock_vector_dispatch_xaction::lane_local_dependency_stage_progress(
    input int unsigned lane,input bit pending,input longint unsigned sample_seq,input bit internal_a_stage);
    memblock_sync_pkg::vector_lane_blocker_t blocker;
    memblock_sync_pkg::dispatch_raw_vec_flow_t miss,receipt,allocation;
    memblock_sync_pkg::vector_mshr_validity_t mshr;
    memblock_vector_external_dependency_t dependency;
    memblock_vector_runtime rt,held_rt;
    memblock_vec_issue_item_t held;
    status_transaction status,held_status;
    string key,request_key,logical_key;
    memblock_sync_pkg::vector_external_a_t internal_receipt;
    memblock_vector_external_dependency_t other_dependency;
    memblock_vec_load_allocation_binding_t binding;
    memblock_sync_pkg::vector_merge_validity_t merge;
    int unsigned idx,held_idx;
    if(lane>=2 || !pending || sample_seq!=memblock_sync_pkg::peek_current_dut_global_sample()) return 0;
    if(!occupied[lane] || !lane_blocker_qualified[lane] ||
       lane_blocker_qualified_sample[lane]!=sample_seq || !lane_progress_baseline[lane].valid ||
       !memblock_sync_pkg::vector_lane_capture_current(sample_seq) ||
       !memblock_sync_pkg::vector_lane_ordered_wait[lane]) return 0;
    blocker=memblock_sync_pkg::vector_lane_blocker[lane];blocker.sample_seq=0;
    held=item_by_lane[lane];
    if(!blocker.valid || blocker!=lane_progress_baseline[lane].blocker ||
       held.kind!=MEMBLOCK_VEC_ISSUE_DATA ||
       !data.vector_same_issue_item(held,lane_progress_baseline[lane].held) ||
       !data.vector_runtime_is_live(lane_progress_baseline[lane].uid) ||
       !data.vector_runtime_is_live(held.uid) || dispatch_lane_canceled(lane) ||
       data.flush_in_progress || data.active_redirect.valid || data.has_pending_redirect_drive() ||
       data.is_global_stop_prepare_requested() || data.is_global_stop_requested() ||
       data.vector_protected_rob.num()!=0 || data.vector_protected_sq.num()!=0 ||
       data.redirect_deleted_owner_window_active || data.vector_external_provider==null ||
       !data.vector_external_provider.healthy(sample_seq)) return 0;
    rt=data.vec_runtime_table[lane_progress_baseline[lane].uid];held_rt=data.vec_runtime_table[held.uid];
    status=data.get_status(rt.uid);held_status=data.get_status(held.uid);
    idx=blocker.uop_idx;held_idx=held.vuopIdx;
    // 阶段1的有界诊断访问；阶段0原合同保持不变。
    if(internal_a_stage && (!memblock_sync_pkg::normal_wait_freeze_current() ||
       rt.data_uop_num==0 || rt.data_uop_num>8 || idx>=rt.data_uop_num ||
       rt.external_dependencies.num()>31*rt.data_uop_num ||
       rt.load_flow_allocation.size()<=idx || rt.load_flow_budget.size()<=idx ||
       rt.load_flow_budget_valid.size()<=idx || rt.load_flow_completed.size()<=idx ||
       rt.external_completed_count.size()<=idx || rt.external_key_count.size()<=idx ||
       rt.external_diagnostic_invalid.size()<=idx || rt.uop.size()<=idx ||
       held_rt.uop.size()<=held_idx)) return 0;
    if(rt.dynamic_epoch!=lane_progress_baseline[lane].epoch || held.dynamic_epoch!=held_rt.dynamic_epoch ||
       rt.is_store || rt.is_fof || !rt.is_ordered || rt.canceled || rt.fault_count!=0 ||
       rt.replay_pending_count!=0 || held_rt.is_store || held_rt.is_fof || held_rt.canceled ||
       held_rt.replay_pending_count!=0 || status.rob_commit || status.terminal_done ||
       status.redirect_pending || status.flushed || status.issue_killed || !status.active ||
       status.exception_pending || status.fault || status.replay_pending ||
       held_status.dynamic_epoch!=held.dynamic_epoch || held_status.rob_commit || held_status.terminal_done ||
       held_status.redirect_pending || held_status.flushed || held_status.issue_killed ||
       !held_status.active || held_status.replay_pending || idx>=rt.data_uop_num ||
       held_idx>=held_rt.data_uop_num || !rt.load_flow_budget_valid[idx] ||
       rt.load_flow_budget[idx]==0 || rt.load_flow_budget[idx]>31 || rt.external_diagnostic_invalid[idx] ||
       rt.load_flow_completed[idx]>=rt.load_flow_budget[idx] ||
       rt.external_completed_count[idx]!=rt.load_flow_completed[idx] ||
       rt.external_key_count[idx]<=rt.external_completed_count[idx] ||
       rt.external_key_count[idx]-rt.external_completed_count[idx]!=1 ||
       rt.uop[idx].written_back || rt.uop[idx].terminal || rt.uop[idx].fault ||
       rt.uop[idx].canceled || rt.uop[idx].replay_pending) return 0;
    if((held_rt.fault_count!=0 || held_status.exception_pending || held_status.fault) &&
       !lane_held_sibling_fault_can_wait(lane)) return 0;
    if(!held_rt.uop[held_idx].range_confirmed || !held_rt.uop[held_idx].initial_routed ||
       !held_rt.uop[held_idx].issue_pending || held_rt.uop[held_idx].issue_accepted ||
       held_rt.uop[held_idx].written_back || held_rt.uop[held_idx].terminal ||
       held_rt.uop[held_idx].fault || held_rt.uop[held_idx].canceled || held_rt.uop[held_idx].replay_pending ||
       !held_rt.uop[held_idx].send_reserved || !held_rt.uop[held_idx].send_lane_valid ||
       held_rt.uop[held_idx].send_lane!=lane || held_rt.uop[held_idx].replay_seq!=held.replay_seq ||
       !data.vector_can_issue(held.uid,held.dynamic_epoch,held_idx)) return 0;
    key=rt.last_handled_miss_key[idx];
    if(key=="" || !rt.external_dependencies.exists(key)) return 0;
    dependency=rt.external_dependencies[key];miss=dependency.miss;
    if((!internal_a_stage && (dependency.local_mshr_progress_consumed[lane] ||
       dependency.first_wait_sample==0 || dependency.first_wait_sample!=miss.sample_seq ||
       dependency.first_wait_sample<=lane_progress_baseline[lane].established_sample ||
       dependency.first_wait_sample>sample_seq)) ||
       (internal_a_stage && (dependency.lane_internal_a_progress_consumed[lane] ||
       miss.sample_seq==0 || miss.sample_seq>sample_seq)) ||
       dependency.completed || !dependency.has_miss || !miss.external_miss || !miss.handled_by_mshr ||
       miss.allocation || miss.request_receipt || miss.invalid_observation || miss.invalid_allocation ||
       miss.slot!=blocker.slot || miss.generation!=blocker.generation ||
       miss.allocation_sample!=blocker.allocation_sample || miss.rob_flag!=blocker.rob_flag ||
       miss.rob_value!=blocker.rob_value || miss.uop_idx!=idx || miss.pdest!=blocker.pdest ||
       miss.observation_version!=blocker.raw_version || miss.mshr_id>=16 ||
       miss.sample_seq<=miss.allocation_sample) return 0;
    allocation=rt.load_flow_allocation[idx].allocation;
    if(miss.sample_flush_epoch!=allocation.sample_flush_epoch ||
       miss.sample_flush_epoch<rt.activation_flush_epoch || miss.request_sample<=miss.allocation_sample ||
       miss.request_sample>=miss.sample_seq) return 0;
    request_key=rt.load_request_key(miss);
    if(!rt.load_request_receipts.exists(request_key)) return 0;
    receipt=rt.load_request_receipts[request_key];
    if(!receipt.request_receipt || receipt.allocation || receipt.external_miss || receipt.invalid_observation ||
       receipt.observation_version!=miss.observation_version || receipt.slot!=miss.slot ||
       receipt.generation!=miss.generation || receipt.allocation_sample!=miss.allocation_sample ||
       receipt.rob_flag!=miss.rob_flag || receipt.rob_value!=miss.rob_value || receipt.uop_idx!=idx ||
       receipt.pdest!=miss.pdest || receipt.sample_flush_epoch!=miss.sample_flush_epoch ||
       receipt.sample_seq!=miss.request_sample || receipt.vaddr!=miss.vaddr ||
       receipt.elem_idx!=miss.elem_idx || receipt.elem_inside!=miss.elem_inside || receipt.mask!=miss.mask ||
       receipt.reg_offset!=miss.reg_offset || receipt.aligned_type!=miss.aligned_type) return 0;
    mshr=memblock_sync_pkg::vector_mshr_validity[miss.mshr_id];
    if(!mshr.valid || mshr.generation!=miss.mshr_generation ||
       mshr.allocation_sample!=miss.mshr_allocation_sample || mshr.allocation_sample>miss.sample_seq ||
       mshr.line_addr[47:6]!=miss.miss_paddr[47:6] ||
       memblock_sync_pkg::vector_diag_mshr_revoked[miss.mshr_id]) return 0;
    if(internal_a_stage) begin
        binding=rt.load_flow_allocation[idx];merge=memblock_sync_pkg::vector_merge_validity[blocker.slot];
        logical_key=$sformatf("%0d:%0h:%0h:%0h:%0h:%0h",idx,miss.vaddr,miss.elem_idx,
            miss.elem_inside,miss.mask,miss.reg_offset);
        internal_receipt=memblock_sync_pkg::vector_internal_a[miss.mshr_id];
        if(logical_key!=key || miss.from_mab || receipt.from_mab || receipt.invalid_allocation ||
           !binding.valid || binding.uid!=rt.uid || binding.dynamic_epoch!=rt.dynamic_epoch ||
           !allocation.allocation || allocation.request_receipt || allocation.external_miss ||
           allocation.invalid_observation || allocation.invalid_allocation ||
           allocation.sample_flush_epoch!=rt.activation_flush_epoch ||
           allocation.observation_version!=blocker.raw_version || allocation.slot!=blocker.slot ||
           allocation.generation!=blocker.generation || allocation.allocation_sample!=blocker.allocation_sample ||
           allocation.rob_flag!=blocker.rob_flag || allocation.rob_value!=blocker.rob_value ||
           allocation.uop_idx!=idx || allocation.pdest!=blocker.pdest ||
           allocation.flow_budget!=rt.load_flow_budget[idx] ||
           !merge.valid || memblock_sync_pkg::vector_diag_merge_revoked[blocker.slot] ||
           merge.rob_flag!=blocker.rob_flag || merge.rob_value!=blocker.rob_value ||
           merge.uop_idx!=idx || merge.pdest!=blocker.pdest || merge.generation!=blocker.generation ||
           merge.allocation_sample!=blocker.allocation_sample ||
           !internal_receipt.valid || internal_receipt.source!=miss.mshr_id ||
           internal_receipt.line_addr!=mshr.line_addr ||
           internal_receipt.mshr_generation!=miss.mshr_generation ||
           internal_receipt.mshr_allocation_sample!=miss.mshr_allocation_sample ||
           internal_receipt.raw_version!=miss.observation_version ||
           internal_receipt.accept_sample<=lane_progress_baseline[lane].established_sample ||
           internal_receipt.accept_sample<=miss.sample_seq || internal_receipt.accept_sample>sample_seq ||
           sample_seq-internal_receipt.accept_sample>1) return 0;
        // local只处理单未完成键；同owner共享物理事件即拒绝，不能换键重复消费。
        // 候选完整通过后才扫描，最多8*31键；关联先看物理身份，坏raw/receipt不能隐藏别名。
        foreach(rt.external_dependencies[other_key]) begin
            if(other_key==key) continue;
            other_dependency=rt.external_dependencies[other_key];
            if(!other_dependency.completed && other_dependency.has_miss &&
               other_dependency.miss.mshr_id==miss.mshr_id &&
               other_dependency.miss.miss_paddr[47:6]==miss.miss_paddr[47:6] &&
               other_dependency.miss.mshr_generation==miss.mshr_generation &&
               other_dependency.miss.mshr_allocation_sample==miss.mshr_allocation_sample) return 0;
        end
        // local/global共用同lane额度；预检失败不能写入任何消费位。
        dependency.lane_internal_a_progress_consumed[lane]=1;rt.external_dependencies[key]=dependency;
        `uvm_info("VEC_LOCAL_INTERNAL_A_PROGRESS",$sformatf("lane=%0d held_uid=%0d held_uop=%0d blocker_uid=%0d epoch=%0d uop=%0d key=%s source=%0d generation=%0d accept_sample=%0d established_sample=%0d observed_sample=%0d",
            lane,held.uid,held.vuopIdx,rt.uid,rt.dynamic_epoch,idx,key,internal_receipt.source,
            internal_receipt.mshr_generation,internal_receipt.accept_sample,
            lane_progress_baseline[lane].established_sample,sample_seq),UVM_HIGH)
        return 1;
    end
    // 中文注释：消费位属于runtime的epoch级访问键；物理换代和held变更均不得清除。
    dependency.local_mshr_progress_consumed[lane]=1;rt.external_dependencies[key]=dependency;
    `uvm_info("VEC_LOCAL_MSHR_PROGRESS",$sformatf("lane=%0d held_uid=%0d held_uop=%0d blocker_uid=%0d epoch=%0d uop=%0d key=%s mshr=%0d generation=%0d first_sample=%0d established_sample=%0d observed_sample=%0d",
        lane,held.uid,held.vuopIdx,rt.uid,rt.dynamic_epoch,idx,key,miss.mshr_id,miss.mshr_generation,
        dependency.first_wait_sample,lane_progress_baseline[lane].established_sample,sample_seq),UVM_HIGH)
    return 1;
endfunction

// 抽象职责：严格global因果链内，逐个识别本owner正式访问的首次MSHR接受。
// 最多扫描8×31个既有键；候选失效只跳该键。共用local消费位，绝不授予pre-A WAIT。
// 抽象职责：两个有限阶段共享严格因果核验，不授WAIT或生成执行事实。
function bit memblock_vector_dispatch_xaction::lane_global_first_mshr_progress(
    input int unsigned lane,input longint unsigned sample_seq);
    return lane_global_dependency_stage_progress(lane,sample_seq,0);
endfunction
function bit memblock_vector_dispatch_xaction::lane_global_internal_a_progress(
    input int unsigned lane,input longint unsigned sample_seq);
    return lane_global_dependency_stage_progress(lane,sample_seq,1);
endfunction

function bit memblock_vector_dispatch_xaction::lane_global_dependency_stage_progress(
    input int unsigned lane,input longint unsigned sample_seq,input bit internal_a_stage,input bit stop2=0,input bit external_a_stage=0,input bit fof_internal=0);
    memblock_vector_runtime rt;
    main_control_transaction tr;
    status_transaction status;
    memblock_vector_external_dependency_t dep;
    memblock_sync_pkg::dispatch_raw_vec_flow_t alloc,miss,receipt;
    memblock_sync_pkg::vector_merge_validity_t merge;
    memblock_sync_pkg::vector_mshr_validity_t mshr;
    memblock_vec_load_allocation_binding_t binding;
    memblock_uid_t uid;
    longint unsigned established;
    int unsigned idx,head_idx;
    string request_key,logical_key,event_key,selected_event;
    string candidate_event[string];
    int unsigned rejected_event[string];
    memblock_sync_pkg::vector_external_a_t stage_receipt;
    memblock_vector_external_response_t queued;
    memblock_sync_pkg::vector_external_a_t candidate_receipt[string];
    bit related;
    if(external_a_stage && (!internal_a_stage || stop2)) return 0;

    if(lane>=2 || sample_seq!=memblock_sync_pkg::peek_current_dut_global_sample() ||
       !memblock_sync_pkg::normal_wait_freeze_current() ||
       !memblock_sync_pkg::vector_lane_capture_current(sample_seq) ||
       !occupied[lane] || data.vector_external_provider==null ||
       !data.vector_external_provider.healthy(sample_seq)) return 0;
    if(fof_internal) begin
        if(!internal_a_stage || stop2 || external_a_stage || !lane_fof_a_identity[lane].valid ||
           lane_fof_a_identity[lane].event_sample!=sample_seq ||
           !data.vector_same_issue_item(item_by_lane[lane],lane_fof_a_identity[lane].held)) return 0;
        uid=lane_fof_a_identity[lane].uid;
        head_idx=lane_fof_a_identity[lane].pressure.head_uop_idx;
        alloc=lane_fof_a_identity[lane].allocation;
        established=lane_fof_a_identity[lane].established_sample;
    end else if(stop2) begin
        if(!internal_a_stage || !lane_stop2_baseline[lane].valid ||
           lane_stop2_baseline[lane].last_sample!=sample_seq ||
           !data.vector_same_issue_item(item_by_lane[lane],lane_stop2_baseline[lane].held)) return 0;
        uid=lane_stop2_baseline[lane].uid;
        head_idx=lane_stop2_baseline[lane].pressure.head_uop_idx;
        alloc=lane_stop2_baseline[lane].allocation;
        established=lane_stop2_baseline[lane].established_sample;
    end else begin
        if(!lane_global_progress_baseline[lane].valid ||
           !data.vector_same_issue_item(item_by_lane[lane],lane_global_progress_baseline[lane].held)) return 0;
        uid=lane_global_progress_baseline[lane].uid;
        head_idx=lane_global_progress_baseline[lane].pressure.head_uop_idx;
    end
    if(!data.vector_runtime_is_live(uid)) return 0;
    rt=data.vec_runtime_table[uid];tr=data.get_main_transaction(uid);status=data.get_status(uid);
    if(external_a_stage && (rt.is_ordered || rt.is_fof || rt.is_store ||
       tr.op_class!=MEMBLOCK_OP_CLASS_V_LOAD)) return 0;
    if(stop2 && (!rt.is_ordered || rt.uop.size()<=head_idx || rt.uop[head_idx].last_fire_lane!=lane)) return 0;
    if(rt.dynamic_epoch!=(fof_internal ? lane_fof_a_identity[lane].epoch :
       (stop2 ? lane_stop2_baseline[lane].epoch : lane_global_progress_baseline[lane].epoch)) ||
       rt.canceled || rt.is_fof!=fof_internal || (fof_internal && rt.is_ordered) ||
       rt.is_store || rt.fault_count!=0 || rt.replay_pending_count!=0 ||
       !status.active || status.dynamic_epoch!=rt.dynamic_epoch || status.rob_commit || status.terminal_done ||
       status.redirect_pending || status.flushed || status.issue_killed || status.exception_pending ||
       status.fault || status.replay_pending || tr.vec_table==null ||
       rt.data_uop_num==0 || rt.data_uop_num>8 || rt.uop.size()<rt.data_uop_num ||
       tr.vec_table.uop.size()<rt.data_uop_num || rt.load_flow_allocation.size()<rt.data_uop_num ||
       rt.load_flow_budget.size()<rt.data_uop_num || rt.load_flow_budget_valid.size()<rt.data_uop_num ||
       rt.load_flow_completed.size()<rt.data_uop_num || rt.external_key_count.size()<rt.data_uop_num ||
       rt.external_completed_count.size()<rt.data_uop_num ||
       rt.external_diagnostic_invalid.size()<rt.data_uop_num ||
       rt.external_dependencies.num()>31*rt.data_uop_num) return 0;
    // 有序容量阻塞只归属当前LQ头DATA；后继尚未发射成员不能提供诊断进展。
    if(rt.is_ordered && (scheduler==null || scheduler.lsq==null ||
       tr.vec_table.static_cfg.v_form!=MEMBLOCK_VEC_FORM_NORMAL ||
       tr.vec_table.static_cfg.v_mode!=MEMBLOCK_VEC_MODE_INDEXED_ORDERED ||
       !data.vector_ordered_lq_ready(uid,head_idx,scheduler.lsq.lq_deq_ptr,1))) return 0;
    foreach(rt.external_dependencies[key]) begin
        dep=rt.external_dependencies[key];miss=dep.miss;idx=miss.uop_idx;
        if(fof_internal && (idx!=head_idx || key!=lane_fof_a_key[lane] ||
           miss!=lane_fof_a_miss[lane])) continue;
        related=0;event_key="";
        if(internal_a_stage) begin
            if(dep.completed || !dep.has_miss || miss.mshr_id>=16) continue;
            if(external_a_stage) stage_receipt=memblock_sync_pkg::vector_external_a[miss.mshr_id];
            else stage_receipt=memblock_sync_pkg::vector_internal_a[miss.mshr_id];
            if(!stage_receipt.valid || stage_receipt.source!=miss.mshr_id ||
               stage_receipt.line_addr[47:6]!=miss.miss_paddr[47:6] ||
               stage_receipt.mshr_generation!=miss.mshr_generation ||
               stage_receipt.mshr_allocation_sample!=miss.mshr_allocation_sample) continue;
            event_key=$sformatf("%0d:%0h:%0d:%0d:%0d:%0d",stage_receipt.source,
                stage_receipt.line_addr,stage_receipt.mshr_generation,
                stage_receipt.mshr_allocation_sample,stage_receipt.accept_sample,stage_receipt.raw_version);
            // 先登记关联失败；只有完整预检成功才撤该键的失败票，避免早continue遗漏共享坏键。
            if(!rejected_event.exists(event_key)) rejected_event[event_key]=0;
            rejected_event[event_key]++;related=1;
            if(external_a_stage) begin
                if(idx!=head_idx || lane_external_a_seen[lane][miss.mshr_id]==stage_receipt) continue;
            end else if(dep.lane_internal_a_progress_consumed[lane]) continue;
        end
        if(dep.completed || !dep.has_miss ||
           (!internal_a_stage && dep.local_mshr_progress_consumed[lane]) ||
           idx>=rt.data_uop_num || miss.from_mab) continue;
        if(rt.is_ordered && idx!=head_idx) continue;
        if(idx!=head_idx) begin
            if(!lane_global_member_baseline[lane][idx].valid) continue;
            alloc=lane_global_member_baseline[lane][idx].allocation;
            established=lane_global_member_baseline[lane][idx].established_sample;
        end else if(!stop2 && !fof_internal) begin
            alloc=lane_global_progress_baseline[lane].allocation;
            established=lane_global_progress_baseline[lane].established_sample;
        end
        binding=rt.load_flow_allocation[idx];
        if(!binding.valid || binding.uid!=uid || binding.dynamic_epoch!=rt.dynamic_epoch ||
           binding.allocation!=alloc || !alloc.allocation || alloc.request_receipt || alloc.external_miss ||
           alloc.invalid_observation || alloc.invalid_allocation || alloc.slot>=16 ||
           alloc.rob_flag!=rt.rob_key.flag || alloc.rob_value!=rt.rob_key.value || alloc.uop_idx!=idx ||
           alloc.pdest!=tr.vec_table.uop[idx].pdest ||
           alloc.sample_flush_epoch!=rt.activation_flush_epoch ||
           alloc.observation_version!=memblock_sync_pkg::vector_flow_observation_version ||
           alloc.allocation_sample<rt.uop[idx].last_fire_sample_seq || alloc.allocation_sample>sample_seq ||
           !rt.uop[idx].range_confirmed || !rt.uop[idx].initial_routed || rt.uop[idx].fire_count==0 ||
           rt.uop[idx].issue_pending || rt.uop[idx].send_reserved || rt.uop[idx].written_back ||
           rt.uop[idx].terminal || rt.uop[idx].fault || rt.uop[idx].replay_pending || rt.uop[idx].canceled ||
           !rt.load_flow_budget_valid[idx] || rt.load_flow_budget[idx]==0 || rt.load_flow_budget[idx]>31 ||
           alloc.flow_budget!=rt.load_flow_budget[idx] || rt.external_diagnostic_invalid[idx] ||
           rt.load_flow_completed[idx]>=rt.load_flow_budget[idx] ||
           rt.external_completed_count[idx]!=rt.load_flow_completed[idx] ||
           rt.external_completed_count[idx]>=rt.external_key_count[idx] ||
           rt.external_key_count[idx]>rt.load_flow_budget[idx]) continue;
        if((!internal_a_stage && (dep.first_wait_sample==0 || dep.first_wait_sample!=miss.sample_seq ||
           dep.first_wait_sample<=established || dep.first_wait_sample>sample_seq)) ||
           (internal_a_stage && (miss.sample_seq==0 || miss.sample_seq>sample_seq)) ||
           !miss.external_miss || !miss.handled_by_mshr || miss.allocation || miss.request_receipt ||
           miss.invalid_observation || miss.invalid_allocation || miss.mshr_id>=16 ||
           miss.rob_flag!=alloc.rob_flag || miss.rob_value!=alloc.rob_value || miss.uop_idx!=idx ||
           miss.pdest!=alloc.pdest || miss.slot!=alloc.slot || miss.generation!=alloc.generation ||
           miss.allocation_sample!=alloc.allocation_sample ||
           miss.sample_flush_epoch!=alloc.sample_flush_epoch || miss.observation_version!=alloc.observation_version ||
           miss.request_sample<=alloc.allocation_sample || miss.request_sample>=miss.sample_seq) continue;
        logical_key=$sformatf("%0d:%0h:%0h:%0h:%0h:%0h",idx,miss.vaddr,miss.elem_idx,
            miss.elem_inside,miss.mask,miss.reg_offset);
        if(logical_key!=key) continue;
        request_key=rt.load_request_key(miss);
        if(!rt.load_request_receipts.exists(request_key)) continue;
        receipt=rt.load_request_receipts[request_key];
        if(!receipt.request_receipt || receipt.allocation || receipt.external_miss ||
           receipt.invalid_observation || receipt.invalid_allocation || receipt.from_mab ||
           receipt.observation_version!=miss.observation_version || receipt.slot!=miss.slot ||
           receipt.generation!=miss.generation || receipt.allocation_sample!=miss.allocation_sample ||
           receipt.rob_flag!=miss.rob_flag || receipt.rob_value!=miss.rob_value || receipt.uop_idx!=idx ||
           receipt.pdest!=miss.pdest || receipt.sample_flush_epoch!=miss.sample_flush_epoch ||
           receipt.sample_seq!=miss.request_sample || receipt.vaddr!=miss.vaddr ||
           receipt.elem_idx!=miss.elem_idx || receipt.elem_inside!=miss.elem_inside || receipt.mask!=miss.mask ||
           receipt.reg_offset!=miss.reg_offset || receipt.aligned_type!=miss.aligned_type) continue;
        merge=memblock_sync_pkg::vector_merge_validity[alloc.slot];
        mshr=memblock_sync_pkg::vector_mshr_validity[miss.mshr_id];
        if(!merge.valid || memblock_sync_pkg::vector_diag_merge_revoked[alloc.slot] ||
           merge.rob_flag!=alloc.rob_flag || merge.rob_value!=alloc.rob_value ||
           merge.uop_idx!=idx || merge.pdest!=alloc.pdest || merge.generation!=alloc.generation ||
           merge.allocation_sample!=alloc.allocation_sample || !mshr.valid ||
           memblock_sync_pkg::vector_diag_mshr_revoked[miss.mshr_id] ||
           mshr.generation!=miss.mshr_generation || mshr.allocation_sample!=miss.mshr_allocation_sample ||
           mshr.allocation_sample>miss.sample_seq || mshr.line_addr[47:6]!=miss.miss_paddr[47:6]) continue;
        if(internal_a_stage) begin
            if(!related || stage_receipt.line_addr!=mshr.line_addr ||
               stage_receipt.raw_version!=miss.observation_version ||
               stage_receipt.accept_sample<=established || stage_receipt.accept_sample<=miss.sample_seq ||
               stage_receipt.accept_sample>sample_seq || sample_seq-stage_receipt.accept_sample>1) continue;
            // 单项握手只证明这里发生一次阶段进展。响应快照只读，不建立等待绑定。
            if(external_a_stage) begin
                if(data.vector_external_provider.published_sample()!=sample_seq ||
                   !data.vector_external_provider.read_source(miss.mshr_id,queued) ||
                   !queued.valid || queued.phase!=MEMBLOCK_EXTERNAL_QUEUED ||
                   queued.source!=stage_receipt.source || queued.line_addr!=stage_receipt.line_addr ||
                   queued.accept_sample!=stage_receipt.accept_sample || queued.token==0 ||
                   queued.source_generation==0 || queued.owner_generation==0 ||
                   queued.reset_epoch!=mem_access_base_sequence::l2_response_reset_epoch ||
                   queued.owner_generation!=mem_access_base_sequence::dcache_owner_generation ||
                   (dep.bound && dep.response!=queued)) continue;
                candidate_receipt[event_key]=stage_receipt;
            end
            candidate_event[key]=event_key;rejected_event[event_key]--;
            continue;
        end
        // 只在该候选全部核验后消费；local/global共用同一阶段额度，物理重建不得清除。
        dep.local_mshr_progress_consumed[lane]=1;rt.external_dependencies[key]=dep;
        `uvm_info("VEC_GLOBAL_MSHR_PROGRESS",$sformatf("lane=%0d held_uid=%0d held_uop=%0d owner_uid=%0d epoch=%0d member=%0d key=%s mshr=%0d generation=%0d first_sample=%0d established_sample=%0d observed_sample=%0d",
            lane,item_by_lane[lane].uid,item_by_lane[lane].vuopIdx,uid,rt.dynamic_epoch,idx,key,
            miss.mshr_id,miss.mshr_generation,dep.first_wait_sample,established,sample_seq),UVM_HIGH)
        return 1;
    end
    if(internal_a_stage) begin
        selected_event="";
        foreach(candidate_event[key]) begin
            event_key=candidate_event[key];
            if(rejected_event[event_key]==0) begin selected_event=event_key;break;end
        end
        if(selected_event=="") return 0;
        if(external_a_stage) begin
            if(!candidate_receipt.exists(selected_event)) return 0;
            stage_receipt=candidate_receipt[selected_event];
            lane_external_a_seen[lane][stage_receipt.source]=stage_receipt;
            return 1;
        end
        // 全部候选核验后一次提交同握手所有键；同拍/次拍重入不能换共享键再次清龄。
        foreach(candidate_event[key]) if(candidate_event[key]==selected_event) begin
            dep=rt.external_dependencies[key];dep.lane_internal_a_progress_consumed[lane]=1;
            rt.external_dependencies[key]=dep;
        end
        if(stop2) begin
            `uvm_info("VEC_STOP2_INTERNAL_A_PROGRESS",$sformatf("lane=%0d held_uid=%0d owner_uid=%0d epoch=%0d established=%0d event=%s observed_sample=%0d",
                lane,item_by_lane[lane].uid,uid,rt.dynamic_epoch,established,selected_event,sample_seq),UVM_NONE)
        end
        `uvm_info("VEC_GLOBAL_INTERNAL_A_PROGRESS",$sformatf("lane=%0d held_uid=%0d owner_uid=%0d epoch=%0d event=%s observed_sample=%0d",
            lane,item_by_lane[lane].uid,uid,rt.dynamic_epoch,selected_event,sample_seq),UVM_HIGH)
        return 1;
    end
    return 0;
endfunction

// 抽象职责：宏默认仍取终态游标；物理模式只读真实LQ归属，不授予WAIT或制造进展。
function bit memblock_vector_dispatch_xaction::normal_wait_target_uid(
    input bit use_lq_owner,output memblock_uid_t uid);
    memblock_lq_map_key_t key;
    uid=0;
    if(!use_lq_owner) begin uid=data.dispatch_progress.terminal_done_uid;return 1;end
    if(scheduler==null || scheduler.lsq==null) return 0;
    key=rob_order_util::lq_to_map_key(scheduler.lsq.lq_deq_ptr);
    if(!data.vec_range_owner_by_lq.exists(key)) return 0;
    uid=data.vec_range_owner_by_lq[key].uid;
    // 物理归属不能落回已终态前缀；epoch/uop/offset及完整依赖仍由原调用者核对。
    return uid>=data.dispatch_progress.terminal_done_uid;
endfunction

// 连续冻结拍中，已提交的非对齐标量依赖仍在队首之后，跨界属性必须一致。
// 只有前拍真实出队数、当前环指针、到同一目标的距离三者一致才消费一次。
function bit memblock_vector_dispatch_xaction::lane_forward_sq_progress(input int unsigned lane,
    input bit same,input memblock_vector_runtime head_rt,input memblock_sync_pkg::vector_forward_sq_t prior);
    memblock_sync_pkg::vector_forward_sq_t sq;
    memblock_sq_key_t target,deq,enq,previous_deq;
    memblock_rob_key_t store_rob;
    memblock_lq_key_t head_lq;
    int unsigned distance_now,distance_before;
    sq=memblock_sync_pkg::vector_forward_sq;
    if(!sq.valid || head_rt.is_ordered || sq.sample_seq!=memblock_sync_pkg::vector_external_capture_sample ||
       sq.raw_version!=memblock_sync_pkg::vector_flow_observation_version ||
       sq.replay_slot>=72 || sq.deq_count>2 || sq.block_rob_value>=MEMBLOCK_ROB_SIZE ||
       sq.block_sq_value>=MEMBLOCK_SQ_SIZE || sq.deq_value>=MEMBLOCK_SQ_SIZE ||
       sq.enq_value>=MEMBLOCK_SQ_SIZE) return 0;
    head_lq=scheduler.lsq.lq_deq_ptr;
    store_rob='{flag:sq.block_rob_flag,value:sq.block_rob_value};
    if(sq.lq_flag!=head_lq.flag || sq.lq_value!=head_lq.value ||
       sq.rob_flag!=head_rt.rob_key.flag || sq.rob_value!=head_rt.rob_key.value ||
       !rob_order_util::rob_is_after(head_rt.rob_key,store_rob)) return 0;
    target='{flag:sq.block_sq_flag,value:6'(sq.block_sq_value)};
    deq='{flag:sq.deq_flag,value:6'(sq.deq_value)};
    enq='{flag:sq.enq_flag,value:6'(sq.enq_value)};
    if(!sq_ptr_is_after(enq,deq) || !sq_ptr_is_after(target,deq) ||
       !sq_ptr_is_after(enq,target)) return 0;
    distance_now=(target.flag==deq.flag ? 0 : MEMBLOCK_SQ_SIZE)+target.value-deq.value;
    if(distance_now==0 || distance_now>=MEMBLOCK_SQ_SIZE || sq.deq_count>distance_now) return 0;
    if(head_rt.is_fof) lane_fof_sq_previous[lane]=sq;
    else lane_sq_previous[lane]=sq;
    if(!same || !prior.valid || prior.raw_version!=sq.raw_version ||
       sq.sample_seq<=prior.sample_seq || sq.sample_seq-prior.sample_seq!=1 ||
       prior.lq_flag!=sq.lq_flag || prior.lq_value!=sq.lq_value ||
       prior.replay_slot!=sq.replay_slot || prior.block_sq_flag!=sq.block_sq_flag ||
       prior.block_sq_value!=sq.block_sq_value || prior.block_rob_flag!=sq.block_rob_flag ||
       prior.block_rob_value!=sq.block_rob_value || prior.block_cross16!=sq.block_cross16 ||
       prior.deq_count==0) return 0;
    previous_deq='{flag:prior.deq_flag,value:6'(prior.deq_value)};
    distance_before=(target.flag==previous_deq.flag ? 0 : MEMBLOCK_SQ_SIZE)+target.value-previous_deq.value;
    if(lsq_ctrl_model::advance_sq_key(previous_deq,prior.deq_count)!=deq ||
       distance_before!=distance_now+prior.deq_count) return 0;
    if(!lane_sq_reported[lane]) begin
        lane_sq_reported[lane]=1;
        `uvm_info("VEC_FORWARD_SQ_PROGRESS",$sformatf("lane=%0d held=%0d head=%0d replay=%0d target=%0d/%0d deq=%0d/%0d->%0d/%0d count=%0d sample=%0d",
            lane,item_by_lane[lane].uid,head_rt.uid,sq.replay_slot,target.flag,target.value,
            previous_deq.flag,previous_deq.value,deq.flag,deq.value,prior.deq_count,sq.sample_seq),UVM_NONE)
    end
    return 1;
endfunction

// 抽象职责：真实全局阈值阻塞时，只认可同代真实LQ head DATA的新FLOW。
// 不证明外部WAIT，不改变执行/资源/响应排期；固定两lane、单DATA/槽及map访问均为O(1)。
// 旧分配仍归属同一个普通向量读时，全局冲刷代可在请求和完成之间推进。
// 只供已经通过全局物理头和分配身份检查的真实 FLOW 使用，不改变槽、等待或回执。
function bit memblock_vector_dispatch_xaction::normal_global_cross_flush_flow(
    input memblock_vector_runtime rt,
    input memblock_sync_pkg::dispatch_raw_vec_flow_t allocation,flow);
    memblock_sync_pkg::dispatch_raw_vec_flow_t receipt;
    string key;
    if(rt.is_ordered || rt.is_fof || rt.is_store || flow.from_mab ||
       allocation.sample_flush_epoch!=rt.activation_flush_epoch ||
       flow.sample_flush_epoch<=allocation.sample_flush_epoch ||
       flow.sample_flush_epoch!=memblock_sync_pkg::dispatch_flush_epoch) return 0;
    key=rt.load_request_key(flow);
    if(!rt.load_request_receipts.exists(key)) return 0;
    receipt=rt.load_request_receipts[key];
    return receipt.request_receipt && !receipt.allocation && !receipt.external_miss &&
        !receipt.invalid_observation && !receipt.invalid_allocation && !receipt.from_mab &&
        receipt.sample_flush_epoch>=allocation.sample_flush_epoch &&
        receipt.sample_flush_epoch<=flow.sample_flush_epoch &&
        receipt.observation_version==allocation.observation_version &&
        receipt.slot==allocation.slot && receipt.generation==allocation.generation &&
        receipt.allocation_sample==allocation.allocation_sample &&
        receipt.rob_flag==allocation.rob_flag && receipt.rob_value==allocation.rob_value &&
        receipt.uop_idx==allocation.uop_idx && receipt.pdest==allocation.pdest &&
        receipt.sample_seq>allocation.allocation_sample && receipt.sample_seq==flow.request_sample &&
        receipt.sample_seq<flow.sample_seq && receipt.vaddr==flow.vaddr &&
        receipt.elem_idx==flow.elem_idx && receipt.elem_inside==flow.elem_inside &&
        receipt.reg_offset==flow.reg_offset && receipt.mask==flow.mask &&
        receipt.aligned_type==flow.aligned_type;
endfunction

// 只识别同一阻塞写从未提交到已提交的相邻拍变化，不能用已提交电平续期。
function bit memblock_vector_dispatch_xaction::lane_forward_commit_progress(
    input int unsigned lane,input bit same,input memblock_vector_runtime rt,
    input longint unsigned sample_seq,input memblock_sync_pkg::vector_forward_store_wait_t prior);
    memblock_sync_pkg::vector_forward_store_wait_t fw;
    memblock_sync_pkg::vector_forward_sq_t sq,used;
    memblock_sq_key_t deq,enq,target;
    memblock_lq_key_t head;
    memblock_rob_key_t store_rob;
    lane_global_progress_baseline_t b;
    if(!same || rt.is_ordered || rt.is_fof || rt.is_store) return 0;
    fw=memblock_sync_pkg::vector_forward_store_wait;
    if(!fw.valid || fw.sample_seq!=sample_seq ||
       sample_seq!=memblock_sync_pkg::vector_external_capture_sample ||
       fw.raw_version!=memblock_sync_pkg::vector_flow_observation_version ||
       fw.replay_slot>=72 || !fw.block_allocated || !fw.block_addrvalid ||
       !fw.block_datavalid || fw.block_completed || !fw.block_unaligned || !fw.block_cross16 ||
       fw.block_isvec || fw.block_mmio || fw.block_nc || fw.block_has_exception ||
       fw.block_wait_store_s2 || fw.block_st_data_ready || fw.block_st_data_ready_reg ||
       fw.block_rob_value>=MEMBLOCK_ROB_SIZE || fw.block_sq_value>=MEMBLOCK_SQ_SIZE ||
       fw.sq_deq_value>=MEMBLOCK_SQ_SIZE || fw.sq_enq_value>=MEMBLOCK_SQ_SIZE ||
       fw.sq_data_ready_flag!=fw.block_sq_flag || fw.sq_data_ready_value!=fw.block_sq_value) return 0;
    head=scheduler.lsq.lq_deq_ptr;
    store_rob='{flag:fw.block_rob_flag,value:fw.block_rob_value};
    if(fw.lq_flag!=head.flag || fw.lq_value!=head.value ||
       fw.rob_flag!=rt.rob_key.flag || fw.rob_value!=rt.rob_key.value ||
       !rob_order_util::rob_is_after(rt.rob_key,store_rob)) return 0;
    deq='{flag:fw.sq_deq_flag,value:6'(fw.sq_deq_value)};
    enq='{flag:fw.sq_enq_flag,value:6'(fw.sq_enq_value)};
    target='{flag:fw.block_sq_flag,value:6'(fw.block_sq_value)};
    if(!sq_ptr_is_after(enq,deq) || !sq_ptr_is_after(target,deq) ||
       !sq_ptr_is_after(enq,target)) return 0;
    if(!fw.block_committed) begin
        lane_commit_prior[lane]=fw;
        return 0;
    end
    if(!prior.valid || prior.block_committed || prior.sample_seq+1!=sample_seq) return 0;
    // 只调整局部副本，完整比对两拍的其余字段，原始观测保持只读。
    prior.sample_seq=fw.sample_seq;
    prior.block_committed=fw.block_committed;
    if(prior!=fw) return 0;
    sq=memblock_sync_pkg::vector_forward_sq;
    if(!sq.valid || sq.sample_seq!=sample_seq || sq.raw_version!=fw.raw_version ||
       sq.lq_flag!=fw.lq_flag || sq.lq_value!=fw.lq_value || sq.replay_slot!=fw.replay_slot ||
       sq.rob_flag!=fw.rob_flag || sq.rob_value!=fw.rob_value || !sq.block_cross16 ||
       sq.block_rob_flag!=fw.block_rob_flag || sq.block_rob_value!=fw.block_rob_value ||
       sq.block_sq_flag!=fw.block_sq_flag || sq.block_sq_value!=fw.block_sq_value ||
       sq.deq_flag!=fw.sq_deq_flag || sq.deq_value!=fw.sq_deq_value ||
       sq.enq_flag!=fw.sq_enq_flag || sq.enq_value!=fw.sq_enq_value || sq.deq_count!=0) return 0;
    b=lane_commit_used[lane];used=lane_commit_target[lane];
    if(b.valid && b.uid==rt.uid && b.epoch==rt.dynamic_epoch &&
       data.vector_same_issue_item(b.held,item_by_lane[lane]) &&
       b.allocation==lane_global_progress_baseline[lane].allocation &&
       used.block_sq_flag==sq.block_sq_flag && used.block_sq_value==sq.block_sq_value &&
       used.block_rob_flag==sq.block_rob_flag && used.block_rob_value==sq.block_rob_value) return 0;
    lane_commit_used[lane]=lane_global_progress_baseline[lane];
    lane_commit_target[lane]=sq;
    if(lane_commit_reports[lane]<4) begin
        lane_commit_reports[lane]++;
        `uvm_info("VEC_FORWARD_COMMIT_PROGRESS",$sformatf("lane=%0d held=%0d head=%0d replay=%0d store_rob=%0d/%0d sq=%0d/%0d sample=%0d",
            lane,item_by_lane[lane].uid,rt.uid,sq.replay_slot,sq.block_rob_flag,sq.block_rob_value,
            sq.block_sq_flag,sq.block_sq_value,sample_seq),UVM_NONE)
    end
    return 1;
endfunction

function bit memblock_vector_dispatch_xaction::lane_global_merge_blocker_progress(
    input int unsigned lane,input bit pending,input longint unsigned sample_seq);
    memblock_sync_pkg::vector_lane_merge_pressure_t pressure,previous;
    memblock_sync_pkg::vector_merge_validity_t merge;
    memblock_sync_pkg::dispatch_raw_vec_flow_t allocation,flow;
    memblock_vec_load_allocation_binding_t binding;
    memblock_vec_issue_item_t held;
    memblock_vector_runtime held_rt,head_rt;
    main_control_transaction held_tr,head_tr;
    status_transaction held_status,head_status;
    memblock_uid_t uid;
    memblock_lq_map_key_t head_key;
    int unsigned idx,count,budget;
    bit same,progress,head_progress,mshr_progress,internal_a_progress,external_a_progress,sq_progress;
    memblock_sync_pkg::vector_forward_sq_t prior_sq,prior_fof_sq;
    memblock_sync_pkg::vector_forward_store_wait_t prior_commit;
    bit commit_progress;
    lane_global_progress_baseline_t prior_fof,prior_fof_a;
    string fof_key;
    memblock_uid_t fof_uid;
    int unsigned fof_idx;
    if(lane>=2) return 0;
    prior_fof_sq=lane_fof_sq_previous[lane];
    prior_fof=lane_fof_sq_identity[lane];
    prior_fof_a=lane_fof_a_identity[lane];
    lane_fof_a_identity[lane].valid=0;
    lane_fof_sq_previous[lane]='0;
    lane_fof_sq_identity[lane].valid=0;
    prior_commit=lane_commit_prior[lane];
    lane_commit_prior[lane].valid=0;
    prior_sq=lane_sq_previous[lane];
    lane_sq_previous[lane]='0;
    // 所有资格失败只撤诊断基线，不给driver清龄，也不授予原local WAIT资格。
    if(!pending || sample_seq!=memblock_sync_pkg::peek_current_dut_global_sample() ||
       !memblock_sync_pkg::normal_wait_freeze_current() || !occupied[lane] ||
       !memblock_sync_pkg::vector_lane_capture_current(sample_seq) ||
       data.flush_in_progress || data.active_redirect.valid || data.has_pending_redirect_drive() ||
       data.is_global_stop_prepare_requested() || data.is_global_stop_requested() ||
       data.vector_protected_rob.num()!=0 || data.vector_protected_sq.num()!=0 ||
       data.redirect_deleted_owner_window_active || scheduler==null || scheduler.lsq==null) begin
        lane_global_progress_baseline[lane].valid=0;return 0;
    end
    pressure=memblock_sync_pkg::vector_lane_merge_pressure[lane];held=item_by_lane[lane];
    if(!pressure.valid || pressure.sample_seq!=memblock_sync_pkg::vector_external_capture_sample ||
       pressure.raw_version!=memblock_sync_pkg::vector_flow_observation_version ||
       held.kind!=MEMBLOCK_VEC_ISSUE_DATA || !data.vector_runtime_is_live(held.uid) ||
       dispatch_lane_canceled(lane)) begin
        lane_global_progress_baseline[lane].valid=0;return 0;
    end
    held_rt=data.vec_runtime_table[held.uid];held_status=data.get_status(held.uid);
    held_tr=data.get_main_transaction(held.uid);
    if(held.dynamic_epoch!=held_rt.dynamic_epoch || held.vuopIdx>=held_rt.data_uop_num ||
       held_rt.is_store || held_rt.is_ordered || held_rt.is_fof ||
       held_rt.replay_pending_count!=0 || held_status.rob_commit ||
       held_status.replay_pending || held_tr.op_class!=MEMBLOCK_OP_CLASS_V_LOAD ||
       !held_rt.uop[held.vuopIdx].send_reserved || !held_rt.uop[held.vuopIdx].send_lane_valid ||
       held_rt.uop[held.vuopIdx].send_lane!=lane ||
       held_rt.uop[held.vuopIdx].replay_seq!=held.replay_seq ||
       held_rt.uop[held.vuopIdx].written_back || held_rt.uop[held.vuopIdx].terminal ||
       held_rt.uop[held.vuopIdx].fault || held_rt.uop[held.vuopIdx].replay_pending ||
       held_rt.uop[held.vuopIdx].canceled ||
       pressure.held_rob_flag!=held_rt.rob_key.flag || pressure.held_rob_value!=held_rt.rob_key.value ||
       pressure.held_uop_idx!=held.vuopIdx || pressure.held_fuop!=held_tr.fuOpType) begin
        lane_global_progress_baseline[lane].valid=0;return 0;
    end
    // 兄弟FAULT不取消当前健康成员；仍须通过原严格成员资格，不能把FAULT当head FLOW。
    if((held_rt.fault_count!=0 || held_status.exception_pending || held_status.fault) &&
       !lane_held_sibling_fault_can_wait(lane)) begin
        lane_global_progress_baseline[lane].valid=0;return 0;
    end
    if(!normal_wait_target_uid(1,uid) || !data.vector_runtime_is_live(uid)) begin
        lane_global_progress_baseline[lane].valid=0;return 0;
    end
    head_rt=data.vec_runtime_table[uid];head_status=data.get_status(uid);head_tr=data.get_main_transaction(uid);
    // 新增成员读取必须具有完整有限数组；损坏状态撤诊断资格，不以越界默认值证明进展。
    if(head_rt.data_uop_num==0 || head_rt.data_uop_num>8 ||
       head_rt.uop.size()<head_rt.data_uop_num ||
       head_rt.load_flow_allocation.size()<head_rt.data_uop_num ||
       head_rt.load_flow_completed.size()<head_rt.data_uop_num ||
       head_rt.load_flow_budget.size()<head_rt.data_uop_num ||
       head_rt.load_flow_budget_valid.size()<head_rt.data_uop_num ||
       head_rt.external_diagnostic_invalid.size()<head_rt.data_uop_num ||
       head_rt.last_completed_load_flow.size()<head_rt.data_uop_num ||
       head_tr.vec_table.uop.size()<head_rt.data_uop_num) begin
        lane_global_progress_baseline[lane].valid=0;
        for(int unsigned member=0;member<8;member++) lane_global_member_baseline[lane][member].valid=0;
        return 0;
    end
    idx=pressure.head_uop_idx;head_key=rob_order_util::lq_to_map_key(scheduler.lsq.lq_deq_ptr);
    if(head_rt.is_store || (head_rt.is_fof && head_rt.is_ordered) || head_rt.fault_count!=0 ||
       head_rt.replay_pending_count!=0 || head_status.rob_commit || head_status.exception_pending ||
       head_status.fault || head_status.replay_pending || head_tr.op_class!=MEMBLOCK_OP_CLASS_V_LOAD ||
       !head_rt.initial_route_done || head_rt.enqueued_count!=head_rt.data_uop_num ||
       head_rt.routed_count!=head_rt.data_uop_num || idx>=head_rt.data_uop_num ||
       pressure.head_rob_flag!=head_rt.rob_key.flag || pressure.head_rob_value!=head_rt.rob_key.value ||
       !rob_order_util::rob_is_after(held_rt.rob_key,head_rt.rob_key) ||
       !data.vec_range_owner_by_lq.exists(head_key) ||
       data.vec_range_owner_by_lq[head_key].uid!=uid ||
       data.vec_range_owner_by_lq[head_key].dynamic_epoch!=head_rt.dynamic_epoch ||
       data.vec_range_owner_by_lq[head_key].vuopIdx!=idx ||
       data.vec_range_owner_by_lq[head_key].offset!=0 ||
       head_rt.uop[idx].lq_start!=scheduler.lsq.lq_deq_ptr ||
       !head_rt.uop[idx].range_confirmed || !head_rt.uop[idx].initial_routed ||
       head_rt.uop[idx].fire_count==0 || head_rt.uop[idx].issue_pending || head_rt.uop[idx].send_reserved ||
       head_rt.uop[idx].written_back || head_rt.uop[idx].terminal || head_rt.uop[idx].fault ||
       head_rt.uop[idx].replay_pending || head_rt.uop[idx].canceled) begin
        lane_global_progress_baseline[lane].valid=0;return 0;
    end
    // 保留普通路径；有序仅允许真实主表形态和当前保序LQ头，不借其它DATA释放容量。
    if(head_rt.is_ordered &&
       (head_tr.vec_table.static_cfg.v_form!=MEMBLOCK_VEC_FORM_NORMAL ||
        head_tr.vec_table.static_cfg.v_mode!=MEMBLOCK_VEC_MODE_INDEXED_ORDERED ||
        !data.vector_ordered_lq_ready(uid,idx,scheduler.lsq.lq_deq_ptr,1))) begin
        lane_global_progress_baseline[lane].valid=0;return 0;
    end
    binding=head_rt.load_flow_allocation[idx];allocation=binding.allocation;
    count=head_rt.load_flow_completed[idx];budget=head_rt.load_flow_budget[idx];
    if(!binding.valid || binding.uid!=uid || binding.dynamic_epoch!=head_rt.dynamic_epoch ||
       !allocation.allocation || allocation.request_receipt || allocation.invalid_observation ||
       allocation.invalid_allocation || allocation.external_miss || allocation.slot>=16 ||
       allocation.rob_flag!=head_rt.rob_key.flag || allocation.rob_value!=head_rt.rob_key.value ||
       allocation.uop_idx!=idx || allocation.pdest!=head_tr.vec_table.uop[idx].pdest ||
       allocation.sample_flush_epoch!=head_rt.activation_flush_epoch ||
       allocation.observation_version!=pressure.raw_version ||
       allocation.allocation_sample<head_rt.uop[idx].last_fire_sample_seq ||
       allocation.allocation_sample>sample_seq || memblock_sync_pkg::vector_diag_merge_revoked[allocation.slot] ||
       !head_rt.load_flow_budget_valid[idx] || budget==0 || budget>31 ||
       allocation.flow_budget!=budget || count>budget || head_rt.external_diagnostic_invalid[idx]) begin
        lane_global_progress_baseline[lane].valid=0;return 0;
    end
    merge=memblock_sync_pkg::vector_merge_validity[allocation.slot];
    if(!merge.valid || merge.rob_flag!=allocation.rob_flag || merge.rob_value!=allocation.rob_value ||
       merge.uop_idx!=idx || merge.pdest!=allocation.pdest || merge.generation!=allocation.generation ||
       merge.allocation_sample!=allocation.allocation_sample) begin
        lane_global_progress_baseline[lane].valid=0;return 0;
    end
    // FOF 在公共持有者、物理队首和同代分配核对后独立返回。
    // 单元素 FOF 仅认可阻塞写入前的出队或同代 MISS 的首次内部 A 握手。
    if(head_rt.is_fof) begin
        lane_global_progress_baseline[lane].valid=0;
        if(budget!=1 || count!=0 || head_tr.vec_table.static_cfg.v_form!=MEMBLOCK_VEC_FORM_FOF ||
           !decode_fof_oldest_data(1,fof_uid,fof_idx) || fof_uid!=uid || fof_idx!=idx) return 0;
        pressure.sample_seq=0;
        if(head_rt.external_key_count[idx]==1) begin
            if(!fof_single_miss(head_rt,idx,fof_key)) return 0;
            same=prior_fof_a.valid && prior_fof_a.event_sample+1==sample_seq &&
                data.vector_same_issue_item(prior_fof_a.held,held) &&
                prior_fof_a.uid==uid && prior_fof_a.epoch==head_rt.dynamic_epoch &&
                prior_fof_a.pressure==pressure && prior_fof_a.allocation==allocation &&
                lane_fof_a_key[lane]==fof_key &&
                lane_fof_a_miss[lane]==head_rt.external_dependencies[fof_key].miss;
            lane_fof_a_identity[lane].valid=1;
            lane_fof_a_identity[lane].held=held;
            lane_fof_a_identity[lane].uid=uid;
            lane_fof_a_identity[lane].epoch=head_rt.dynamic_epoch;
            lane_fof_a_identity[lane].pressure=pressure;
            lane_fof_a_identity[lane].allocation=allocation;
            lane_fof_a_identity[lane].event_sample=sample_seq;
            lane_fof_a_identity[lane].established_sample=same ? prior_fof_a.established_sample : sample_seq;
            lane_fof_a_key[lane]=fof_key;
            lane_fof_a_miss[lane]=head_rt.external_dependencies[fof_key].miss;
            if(!same) return 0;
            return lane_global_dependency_stage_progress(lane,sample_seq,1,0,0,1);
        end
        if(!memblock_sync_pkg::vector_forward_sq.valid ||
           !fof_sq_single_receipt(head_rt,idx,allocation,sample_seq)) return 0;
        same=prior_fof.valid && data.vector_same_issue_item(prior_fof.held,held) &&
            prior_fof.uid==uid && prior_fof.epoch==head_rt.dynamic_epoch &&
            prior_fof.pressure==pressure && prior_fof.allocation==allocation;
        lane_fof_sq_identity[lane].valid=1;
        lane_fof_sq_identity[lane].held=held;
        lane_fof_sq_identity[lane].uid=uid;
        lane_fof_sq_identity[lane].epoch=head_rt.dynamic_epoch;
        lane_fof_sq_identity[lane].pressure=pressure;
        lane_fof_sq_identity[lane].allocation=allocation;
        return lane_forward_sq_progress(lane,same,head_rt,prior_fof_sq);
    end
    flow=head_rt.last_completed_load_flow[idx];previous=lane_global_progress_baseline[lane].pressure;
    previous.sample_seq=0;pressure.sample_seq=0;
    same=lane_global_progress_baseline[lane].valid &&
        data.vector_same_issue_item(lane_global_progress_baseline[lane].held,held) &&
        lane_global_progress_baseline[lane].uid==uid && lane_global_progress_baseline[lane].epoch==head_rt.dynamic_epoch &&
        previous==pressure && lane_global_progress_baseline[lane].allocation==allocation;
    // 没有FLOW也先建baseline；建立sample固定，不能随查询推进漏掉下一hook才结算的完成。
    progress=same && count>lane_global_progress_baseline[lane].completed &&
        !flow.allocation && !flow.external_miss && !flow.request_receipt &&
        !flow.invalid_observation && !flow.invalid_allocation &&
        flow.rob_flag==allocation.rob_flag && flow.rob_value==allocation.rob_value &&
        flow.uop_idx==idx && flow.pdest==allocation.pdest && flow.slot==allocation.slot &&
        flow.generation==allocation.generation && flow.allocation_sample==allocation.allocation_sample &&
        (flow.sample_flush_epoch==allocation.sample_flush_epoch ||
         normal_global_cross_flush_flow(head_rt,allocation,flow)) &&
        flow.observation_version==pressure.raw_version &&
        flow.sample_seq>lane_global_progress_baseline[lane].established_sample &&
        flow.sample_seq>lane_global_progress_baseline[lane].event_sample && flow.sample_seq<=sample_seq;
    head_progress=progress;
    // threshold来自共享freeCount；同一严格owner宏内其它占用槽的有限FLOW也推进容量释放。
    // 保留head原资格/基线；兄弟成员只读当前正式身份，最多8项，不能借其它UID或旧槽活动清龄。
    if(head_rt.data_uop_num<=8) for(int unsigned member=0;member<head_rt.data_uop_num;member++) begin
        memblock_vec_load_allocation_binding_t member_binding;
        memblock_sync_pkg::dispatch_raw_vec_flow_t member_alloc,member_flow;
        memblock_sync_pkg::vector_merge_validity_t member_merge;
        int unsigned member_count,member_budget;
        bit member_same,member_progress;
        if(head_rt.is_ordered) begin
            lane_global_member_baseline[lane][member].valid=0;continue;
        end
        if(!same) lane_global_member_baseline[lane][member].valid=0;
        if(member==idx) begin lane_global_member_baseline[lane][member].valid=0;continue;end
        if(!head_rt.uop[member].range_confirmed || !head_rt.uop[member].initial_routed ||
           head_rt.uop[member].fire_count==0 || head_rt.uop[member].issue_pending ||
           head_rt.uop[member].send_reserved || head_rt.uop[member].written_back ||
           head_rt.uop[member].terminal || head_rt.uop[member].fault ||
           head_rt.uop[member].replay_pending || head_rt.uop[member].canceled) begin
            lane_global_member_baseline[lane][member].valid=0;continue;
        end
        member_binding=head_rt.load_flow_allocation[member];member_alloc=member_binding.allocation;
        member_count=head_rt.load_flow_completed[member];member_budget=head_rt.load_flow_budget[member];
        if(!member_binding.valid || member_binding.uid!=uid ||
           member_binding.dynamic_epoch!=head_rt.dynamic_epoch || !member_alloc.allocation ||
           member_alloc.request_receipt || member_alloc.invalid_observation || member_alloc.invalid_allocation ||
           member_alloc.external_miss || member_alloc.slot>=16 ||
           member_alloc.rob_flag!=head_rt.rob_key.flag || member_alloc.rob_value!=head_rt.rob_key.value ||
           member_alloc.uop_idx!=member || member_alloc.pdest!=head_tr.vec_table.uop[member].pdest ||
           member_alloc.sample_flush_epoch!=head_rt.activation_flush_epoch ||
           member_alloc.observation_version!=pressure.raw_version ||
           member_alloc.allocation_sample<head_rt.uop[member].last_fire_sample_seq ||
           member_alloc.allocation_sample>sample_seq || memblock_sync_pkg::vector_diag_merge_revoked[member_alloc.slot] ||
           !head_rt.load_flow_budget_valid[member] || member_budget==0 || member_budget>31 ||
           member_alloc.flow_budget!=member_budget || member_count>member_budget ||
           head_rt.external_diagnostic_invalid[member]) begin
            lane_global_member_baseline[lane][member].valid=0;continue;
        end
        member_merge=memblock_sync_pkg::vector_merge_validity[member_alloc.slot];
        if(!member_merge.valid || member_merge.rob_flag!=member_alloc.rob_flag ||
           member_merge.rob_value!=member_alloc.rob_value || member_merge.uop_idx!=member ||
           member_merge.pdest!=member_alloc.pdest || member_merge.generation!=member_alloc.generation ||
           member_merge.allocation_sample!=member_alloc.allocation_sample) begin
            lane_global_member_baseline[lane][member].valid=0;continue;
        end
        member_flow=head_rt.last_completed_load_flow[member];
        member_same=lane_global_member_baseline[lane][member].valid &&
            lane_global_member_baseline[lane][member].allocation==member_alloc;
        member_progress=member_same && member_count>lane_global_member_baseline[lane][member].completed &&
            !member_flow.allocation && !member_flow.external_miss && !member_flow.request_receipt &&
            !member_flow.invalid_observation && !member_flow.invalid_allocation &&
            member_flow.rob_flag==member_alloc.rob_flag && member_flow.rob_value==member_alloc.rob_value &&
            member_flow.uop_idx==member && member_flow.pdest==member_alloc.pdest &&
            member_flow.slot==member_alloc.slot && member_flow.generation==member_alloc.generation &&
            member_flow.allocation_sample==member_alloc.allocation_sample &&
            (member_flow.sample_flush_epoch==member_alloc.sample_flush_epoch ||
             normal_global_cross_flush_flow(head_rt,member_alloc,member_flow)) &&
            member_flow.observation_version==pressure.raw_version &&
            member_flow.sample_seq>lane_global_member_baseline[lane][member].established_sample &&
            member_flow.sample_seq>lane_global_member_baseline[lane][member].event_sample &&
            member_flow.sample_seq<=sample_seq;
        if(!member_same) lane_global_member_baseline[lane][member].established_sample=sample_seq;
        lane_global_member_baseline[lane][member].valid=1;
        lane_global_member_baseline[lane][member].allocation=member_alloc;
        lane_global_member_baseline[lane][member].completed=member_count;
        lane_global_member_baseline[lane][member].event_sample=member_flow.sample_seq;
        if(member_progress) begin
            progress=1;
            `uvm_info("VEC_GLOBAL_MEMBER_PROGRESS",$sformatf("lane=%0d held_uid=%0d held_uop=%0d owner_uid=%0d head_uop=%0d member=%0d epoch=%0d slot=%0d generation=%0d count=%0d budget=%0d flow_sample=%0d observed_sample=%0d",
                lane,held.uid,held.vuopIdx,uid,idx,member,head_rt.dynamic_epoch,member_alloc.slot,
                member_alloc.generation,member_count,member_budget,member_flow.sample_seq,sample_seq),UVM_HIGH)
        end
    end
    if(!same) lane_global_progress_baseline[lane].established_sample=sample_seq;
    // 不匹配的增量也被消费，不能稍后换来源再次领取；身份变化本次只重建。
    lane_global_progress_baseline[lane].valid=1;lane_global_progress_baseline[lane].held=held;
    lane_global_progress_baseline[lane].uid=uid;lane_global_progress_baseline[lane].epoch=head_rt.dynamic_epoch;
    lane_global_progress_baseline[lane].pressure=pressure;lane_global_progress_baseline[lane].allocation=allocation;
    lane_global_progress_baseline[lane].completed=count;lane_global_progress_baseline[lane].event_sample=flow.sample_seq;
    // 原same使用更新前身份；首见只建基线。独立调用保证FLOW同时到来仍消费一次阶段。
    mshr_progress=0;internal_a_progress=0;external_a_progress=0;
    if(same) begin
        mshr_progress=lane_global_first_mshr_progress(lane,sample_seq);
        internal_a_progress=lane_global_internal_a_progress(lane,sample_seq);
        if(!head_rt.is_ordered && !head_rt.is_fof && head_rt.external_dependencies.num()!=0)
            external_a_progress=lane_global_dependency_stage_progress(lane,sample_seq,1,0,1);
    end
    sq_progress=lane_forward_sq_progress(lane,same,head_rt,prior_sq);
    commit_progress=lane_forward_commit_progress(lane,same,head_rt,sample_seq,prior_commit);
    progress=progress || commit_progress;
    progress=progress || mshr_progress || internal_a_progress || external_a_progress || sq_progress;
    if(progress) begin
        lane_global_blocker_renewals[lane]++;
        // 正式回归每个 lane 最多保留前四次跨冲刷队首进展证据。
        if(head_progress && flow.sample_flush_epoch!=allocation.sample_flush_epoch &&
           lane_cross_flush_head_reports[lane]<4) begin
            lane_cross_flush_head_reports[lane]++;
            `uvm_info("VEC_GLOBAL_CROSS_FLUSH_FLOW",$sformatf("lane=%0d held=%0d held_epoch=%0d head=%0d head_epoch=%0d head_uop=%0d alloc_flush=%0d flow_flush=%0d slot=%0d gen=%0d flow_sample=%0d sample=%0d",
                lane,held.uid,held.dynamic_epoch,uid,head_rt.dynamic_epoch,idx,
                allocation.sample_flush_epoch,flow.sample_flush_epoch,allocation.slot,
                allocation.generation,flow.sample_seq,sample_seq),UVM_NONE)
        end
        if(head_progress) `uvm_info("VEC_GLOBAL_HEAD_PROGRESS",$sformatf("lane=%0d held_uid=%0d held_uop=%0d head_uid=%0d head_uop=%0d epoch=%0d slot=%0d generation=%0d count=%0d budget=%0d flow_sample=%0d observed_sample=%0d",
            lane,held.uid,held.vuopIdx,uid,idx,head_rt.dynamic_epoch,allocation.slot,allocation.generation,
            count,budget,flow.sample_seq,sample_seq),UVM_HIGH)
    end
    return progress;
endfunction

// 抽象职责：正式向量item的外部等待判定；在mem_base_sequence定义后展开以读取响应代际。
// 首错时保存两条通道和物理头的同拍身份。只读取已有快照，保留原 fatal。
function void memblock_vector_dispatch_xaction::report_lane_timeout(
    input int unsigned failing_lane,input longint unsigned sample_seq);
    memblock_lq_key_t head;
    memblock_lq_map_key_t map_key;
    memblock_uid_t uid;
    memblock_vector_runtime v;
    memblock_vector_pre_a_root_t root;
    bit owner,has_root;
    if(data==null || scheduler==null || scheduler.lsq==null) return;
    head=scheduler.lsq.lq_deq_ptr;
    map_key=rob_order_util::lq_to_map_key(head);
    owner=data.vec_range_owner_by_lq.exists(map_key);
    if(owner) uid=data.vec_range_owner_by_lq[map_key].uid;
    else if(data.uid_by_lq.exists(map_key)) begin
        owner=1;
        uid=data.uid_by_lq[map_key];
    end
    has_root=0;
    if(data.vector_external_provider!=null)
        has_root=data.vector_external_provider.read_pre_a_root(root);
    $display("VEC_TIMEOUT_HEAD sample=%0d failed=%0d done=%0d lq=%b/%0d owner=%b uid=%0d root=%b/%b hw=%p",
        sample_seq,failing_lane,data.dispatch_progress.terminal_done_uid,head.flag,head.value,
        owner,uid,has_root,has_root && root.valid,memblock_sync_pkg::vector_pre_a_hardware);
    for(int unsigned i=0;i<2;i++)
        $display("VEC_TIMEOUT_LANE lane=%0d occupied=%b held=%p global=%p stop2=%p internal=%p blocker=%p",
            i,occupied[i],item_by_lane[i],memblock_sync_pkg::vector_lane_merge_pressure[i],
            memblock_sync_pkg::vector_lane_internal_merge_pressure[i],
            memblock_sync_pkg::vector_ordered_internal_wait[i],memblock_sync_pkg::vector_lane_blocker[i]);
    if(!owner || !data.vec_runtime_table.exists(uid)) return;
    v=data.vec_runtime_table[uid];
    if(v==null) return;
    $display("VEC_TIMEOUT_FLOW uid=%0d epoch=%0d ordered=%b fof=%b data=%0d budget=%p completed=%p receipts=%p keys=%0d",
        uid,v.dynamic_epoch,v.is_ordered,v.is_fof,v.data_uop_num,v.load_flow_budget,v.load_flow_completed,
        v.load_request_receipt_count,v.external_dependencies.num());
    foreach(v.external_dependencies[k]) begin
        if(v.external_dependencies[k].completed) continue;
        $display("VEC_TIMEOUT_DEP key=%s first_unfinished=%p",k,v.external_dependencies[k]);
        break;
    end
endfunction

function bit memblock_vector_dispatch_xaction::dispatch_lane_blocker_external_wait(input int unsigned lane,
        input longint unsigned sample_seq);
        memblock_sync_pkg::vector_lane_blocker_t blocker;
        memblock_vector_runtime rt,held_rt;
        status_transaction status,held_status;
        memblock_vector_external_dependency_t dependency;
        memblock_sync_pkg::dispatch_raw_vec_flow_t miss;
        memblock_sync_pkg::vector_mshr_validity_t mshr;
        memblock_sync_pkg::vector_external_a_t accepted_a;
        memblock_vector_external_response_t response;
        string key;
        int unsigned idx;
        // 仅显式开启DEBUG时，在driver结算ready年龄前复制当拍证据，不更新等待资格。
        if(lane==0 && uvm_report_enabled(UVM_DEBUG,UVM_INFO,"VEC_HEAD_WAIT_EVIDENCE")) begin
            `uvm_info("VEC_HEAD_WAIT_EVIDENCE",$sformatf("PRE_READY_CHECK sample=%0d uid=%0d",
                sample_seq,data.dispatch_progress.terminal_done_uid),UVM_DEBUG)
            dump_one_macro_wait_evidence(data.dispatch_progress.terminal_done_uid,"pre_ready_check");
        end
        // 中文注释：仅原P4新失败窗口低频补软件身份；只读且不调用诊断结算或随机入口。
        if(lane==0 && sample_seq>=1786300 && sample_seq%1000==0 && occupied[lane] &&
           uvm_report_enabled(UVM_HIGH,UVM_INFO,"VEC_HELD_LOCAL_WAIT_EVIDENCE")) begin
            memblock_vec_issue_item_t debug_item;
            memblock_uid_t debug_uid;
            memblock_rob_key_t debug_rob;
            memblock_rob_map_key_t debug_map;
            bit debug_lookup;
            debug_item=item_by_lane[lane];
            if(data.vec_runtime_table.exists(debug_item.uid) && data.vec_runtime_table[debug_item.uid]!=null) begin
                held_rt=data.vec_runtime_table[debug_item.uid];held_status=data.get_status(debug_item.uid);
                debug_rob=held_rt.rob_key;debug_map=rob_order_util::rob_to_map_key(debug_rob);
                debug_lookup=data.uid_by_active_rob.exists(debug_map);debug_uid=0;
                if(debug_lookup) debug_uid=data.uid_by_active_rob[debug_map];
                `uvm_info("VEC_HELD_LOCAL_WAIT_EVIDENCE",$sformatf("HELD sample=%0d item=%p runtime_uid=%0d runtime_epoch=%0d rob=%p map_valid=%0b map_uid=%0d live=%0b qualified=%0b qualified_sample=%0d store=%0b ordered=%0b fof=%0b fault_count=%0d replay_count=%0d active=%0b status_epoch=%0d commit=%0b terminal=%0b exception=%0b fault=%0b replay=%0b redirect_pending=%0b flushed=%0b killed=%0b flush=%0b redirect=%0b pending_redirect=%0b stop=%0b/%0b protected=%0d/%0d deleted=%0b blocker=%p baseline=%p",
                    sample_seq,debug_item,held_rt.uid,held_rt.dynamic_epoch,debug_rob,debug_lookup,debug_uid,
                    data.vector_runtime_is_live(debug_item.uid),lane_blocker_qualified[lane],
                    lane_blocker_qualified_sample[lane],held_rt.is_store,held_rt.is_ordered,held_rt.is_fof,
                    held_rt.fault_count,held_rt.replay_pending_count,held_status.active,held_status.dynamic_epoch,
                    held_status.rob_commit,held_status.terminal_done,held_status.exception_pending,held_status.fault,
                    held_status.replay_pending,held_status.redirect_pending,held_status.flushed,held_status.issue_killed,
                    data.flush_in_progress,data.active_redirect.valid,data.has_pending_redirect_drive(),
                    data.is_global_stop_prepare_requested(),data.is_global_stop_requested(),
                    data.vector_protected_rob.num(),data.vector_protected_sq.num(),
                    data.redirect_deleted_owner_window_active,memblock_sync_pkg::vector_lane_blocker[lane],
                    lane_progress_baseline[lane]),UVM_HIGH)
                if(debug_item.kind==MEMBLOCK_VEC_ISSUE_DATA && debug_item.vuopIdx<held_rt.data_uop_num)
                    `uvm_info("VEC_HELD_LOCAL_WAIT_EVIDENCE",$sformatf("DATA sample=%0d uid=%0d epoch=%0d uop=%0d current_can_issue=%0b runtime=%p",
                        sample_seq,debug_item.uid,debug_item.dynamic_epoch,debug_item.vuopIdx,
                        data.vector_can_issue(debug_item.uid,debug_item.dynamic_epoch,debug_item.vuopIdx),
                        held_rt.uop[debug_item.vuopIdx]),UVM_HIGH)
            end
        end
        // 中文注释：新lane1故障窗口只读补证；不消费qualified、不绑定WAIT、不更改响应排期。
        if(lane==1 && sample_seq>=2156500 && sample_seq%500==0 && occupied[lane] &&
           uvm_report_enabled(UVM_HIGH,UVM_INFO,"VEC_LANE1_LOCAL_WAIT_EVIDENCE")) begin
            memblock_vec_issue_item_t debug_item;
            memblock_sync_pkg::vector_lane_blocker_t debug_blocker;
            memblock_rob_key_t debug_rob;
            memblock_rob_map_key_t debug_map;
            memblock_uid_t debug_uid;
            bit debug_lookup;
            debug_item=item_by_lane[lane];debug_blocker=memblock_sync_pkg::vector_lane_blocker[lane];
            debug_rob='{flag:debug_blocker.rob_flag,value:debug_blocker.rob_value};
            debug_map={debug_rob.flag,debug_rob.value};
            debug_lookup=debug_rob.value<MEMBLOCK_ROB_SIZE && data.uid_by_active_rob.exists(debug_map);debug_uid=0;
            if(debug_lookup) debug_uid=data.uid_by_active_rob[debug_map];
            `uvm_info("VEC_LANE1_LOCAL_WAIT_EVIDENCE",$sformatf("lane=%0d sample=%0d item=%p qualified=%0b qualified_sample=%0d map_valid=%0b map_uid=%0d ordered_wait=%0b merge_revoked=%h mshr_revoked=%h blocker=%p baseline=%p pressure=%p",
                lane,sample_seq,debug_item,lane_blocker_qualified[lane],lane_blocker_qualified_sample[lane],
                debug_lookup,debug_uid,memblock_sync_pkg::vector_lane_ordered_wait[lane],
                memblock_sync_pkg::vector_diag_merge_revoked,memblock_sync_pkg::vector_diag_mshr_revoked,
                debug_blocker,lane_progress_baseline[lane],memblock_sync_pkg::vector_lane_merge_pressure[lane]),UVM_HIGH)
            // 中文注释：没有正式MISS键也输出16个原source快照，缺证据不补造依赖。
            for(int unsigned debug_source=0;debug_source<16;debug_source++) begin
                memblock_vector_external_response_t debug_response;
                bit debug_read;
                debug_response='0;debug_read=0;
                if(data.vector_external_provider!=null)
                    debug_read=data.vector_external_provider.read_source(debug_source,debug_response);
                `uvm_info("VEC_LANE1_LOCAL_WAIT_EVIDENCE",$sformatf("SOURCE lane=%0d sample=%0d source=%0d mshr=%p accepted_a=%p provider_read=%0b response=%p",
                    lane,sample_seq,debug_source,memblock_sync_pkg::vector_mshr_validity[debug_source],
                    memblock_sync_pkg::vector_external_a[debug_source],debug_read,debug_response),UVM_HIGH)
            end
            dump_one_macro_wait_evidence(debug_item.uid,"lane1_held_pre_wait");
            if(debug_lookup && debug_uid!=debug_item.uid)
                dump_one_macro_wait_evidence(debug_uid,"lane1_blocker_pre_wait");
        end
        if(lane_global_merge_external_wait(lane,sample_seq)) return 1;
        if(lane_global_merge_external_wait(lane,sample_seq,1)) return 1;
        if(lane_global_merge_forward_store_wait(lane,sample_seq)) return 1;
        if(lane_ordered_mab_external_wait(lane,sample_seq)) return 1;
        if(lane>=2) return 0;
        if(!lane_blocker_qualified[lane] || lane_blocker_qualified_sample[lane]!=sample_seq) return 0;
        lane_blocker_qualified[lane]=0;
        blocker=memblock_sync_pkg::vector_lane_blocker[lane];blocker.sample_seq=0;
        if(!memblock_sync_pkg::vector_lane_capture_current(sample_seq) ||
           !memblock_sync_pkg::vector_lane_ordered_wait[lane] || !blocker.valid ||
           blocker!=lane_progress_baseline[lane].blocker || !occupied[lane] ||
           !data.vector_same_issue_item(item_by_lane[lane],lane_progress_baseline[lane].held) ||
           !data.vector_runtime_is_live(lane_progress_baseline[lane].uid) ||
           !data.vector_runtime_is_live(item_by_lane[lane].uid) || dispatch_lane_canceled(lane) ||
           data.flush_in_progress || data.active_redirect.valid || data.has_pending_redirect_drive() ||
           data.vector_protected_rob.num()!=0 || data.vector_protected_sq.num()!=0 ||
           data.redirect_deleted_owner_window_active || data.vector_external_provider==null ||
           !data.vector_external_provider.healthy(sample_seq)) return 0;
        rt=data.vec_runtime_table[lane_progress_baseline[lane].uid];
        held_rt=data.vec_runtime_table[item_by_lane[lane].uid];idx=blocker.uop_idx;
        status=data.get_status(rt.uid);held_status=data.get_status(held_rt.uid);
        // 宏级兄弟异常不等于当前成员取消；例外仍须当前成员合法并通过下方全部真实响应链。
        if((held_rt.fault_count!=0 || held_status.exception_pending || held_status.fault) &&
           !lane_held_sibling_fault_can_wait(lane)) return 0;
        if(rt.dynamic_epoch!=lane_progress_baseline[lane].epoch ||
           held_rt.dynamic_epoch!=item_by_lane[lane].dynamic_epoch ||
           rt.is_store || rt.is_fof || !rt.is_ordered || rt.canceled || rt.fault_count!=0 ||
           rt.replay_pending_count!=0 || held_rt.is_store || held_rt.is_fof || held_rt.canceled ||
           held_rt.replay_pending_count!=0 ||
           status.rob_commit || status.redirect_pending || status.flushed || status.issue_killed ||
           !status.active || status.exception_pending || status.fault || status.replay_pending ||
           held_status.redirect_pending || held_status.flushed || held_status.issue_killed ||
           !held_status.active || held_status.replay_pending ||
           idx>=rt.data_uop_num || !rt.load_flow_budget_valid[idx] ||
           rt.external_diagnostic_invalid[idx] || rt.load_flow_completed[idx]>=rt.load_flow_budget[idx] ||
           rt.external_completed_count[idx]!=rt.load_flow_completed[idx] ||
           rt.uop[idx].written_back || rt.uop[idx].fault || rt.uop[idx].canceled ||
           rt.uop[idx].replay_pending) return 0;
        // 容量拒绝尚无handled MISS；先核该窄分支，原MISS数量门控继续仅约束原路径。
        if(lane_capacity_external_wait(lane,sample_seq,rt,idx)) return 1;
        if(rt.external_key_count[idx]<=rt.external_completed_count[idx] ||
           rt.external_key_count[idx]-rt.external_completed_count[idx]!=1) return 0;
        key=rt.last_handled_miss_key[idx];
        if(key=="" || !rt.external_dependencies.exists(key)) return 0;
        dependency=rt.external_dependencies[key];miss=dependency.miss;
        if(dependency.completed || !dependency.has_miss || !miss.external_miss || !miss.handled_by_mshr ||
           miss.slot!=blocker.slot || miss.generation!=blocker.generation ||
           miss.allocation_sample!=blocker.allocation_sample || miss.rob_flag!=blocker.rob_flag ||
           miss.rob_value!=blocker.rob_value || miss.uop_idx!=idx || miss.pdest!=blocker.pdest ||
           miss.observation_version!=blocker.raw_version || miss.mshr_id>=16 ||
           miss.sample_seq>sample_seq || miss.sample_seq<blocker.allocation_sample) return 0;
        // 本地ordered blocker仅在原身份链完整、目标确为物理LQ head且MissQueue正在提供
        // 被共享容量阻塞的内部A请求时，接受严格pre-A等待；不绑定响应、不清零年龄。
        if(scheduler!=null && scheduler.lsq!=null &&
           data.vector_ordered_lq_ready(rt.uid,idx,scheduler.lsq.lq_deq_ptr,1) &&
           memblock_sync_pkg::vector_pre_a_hardware.internal_valid===1'b1 &&
           ordered_dependency_pre_a_wait(rt,idx,key,sample_seq)) return 1;
        mshr=memblock_sync_pkg::vector_mshr_validity[miss.mshr_id];
        accepted_a=memblock_sync_pkg::vector_external_a[miss.mshr_id];
        if(!mshr.valid || mshr.generation!=miss.mshr_generation ||
           mshr.allocation_sample!=miss.mshr_allocation_sample ||
           mshr.line_addr[47:6]!=miss.miss_paddr[47:6] || !accepted_a.valid ||
           accepted_a.source!=miss.mshr_id || accepted_a.raw_version!=blocker.raw_version ||
           accepted_a.mshr_generation!=mshr.generation ||
           accepted_a.mshr_allocation_sample!=mshr.allocation_sample ||
           accepted_a.line_addr!=mshr.line_addr || accepted_a.accept_sample<mshr.allocation_sample ||
           accepted_a.accept_sample>sample_seq) return 0;
        if(!data.vector_external_provider.read_source(miss.mshr_id,response) ||
           response.phase!=MEMBLOCK_EXTERNAL_QUEUED || response.source!=accepted_a.source ||
           response.line_addr!=accepted_a.line_addr || response.accept_sample!=accepted_a.accept_sample ||
           response.token==0 || response.source_generation==0 || response.owner_generation==0 ||
           response.reset_epoch!=mem_access_base_sequence::l2_response_reset_epoch ||
           response.owner_generation!=mem_access_base_sequence::dcache_owner_generation) return 0;
        if(dependency.bound && dependency.response!=response) return 0;
        if(!dependency.bound) begin
            dependency.bound=1;dependency.response=response;rt.external_dependencies[key]=dependency;
        end
        lane_external_wait_holds[lane]++;
        if(lane_external_wait_holds[lane]==1 || lane_external_wait_holds[lane]%1000==0)
            `uvm_info("VEC_LANE_EXTERNAL_WAIT",$sformatf("lane=%0d held_uid=%0d blocker_uid=%0d uop=%0d slot=%0d mshr=%0d token=%0d holds=%0d sample=%0d",
                lane,item_by_lane[lane].uid,rt.uid,idx,blocker.slot,miss.mshr_id,response.token,
                lane_external_wait_holds[lane],sample_seq),UVM_HIGH)
        return 1;
    endfunction
// 抽象职责：按同组发布记录核验16项MSHR/外A/provider/有限服务窗口，只读返回是否存在容量证人。
function bit memblock_vector_dispatch_xaction::capacity_external_witness_ready(
    input bit [47:0] rejected_paddr,
    input longint unsigned raw_version,observation_sample,sample_seq);
    memblock_sync_pkg::vector_mshr_validity_t mshr;
    memblock_sync_pkg::vector_external_a_t accepted_a;
    memblock_vector_external_response_t response;
    memblock_vector_service_window_t window;
    bit witness;
    if(!data.vector_external_provider.read_service_window(window) || !window.valid ||
       window.sample_seq!=data.vector_external_provider.published_sample() || window.sample_seq>sample_seq ||
       sample_seq-window.sample_seq>1 || window.raw_version!=raw_version ||
       window.reset_epoch!=mem_access_base_sequence::l2_response_reset_epoch ||
       window.owner_generation!=mem_access_base_sequence::dcache_owner_generation ||
       window.due_cycle<=window.service_cycle || window.due_cycle-window.service_cycle>1000 ||
       sample_seq-window.sample_seq>=window.due_cycle-window.service_cycle) return 0;
    witness=0;
    for(int unsigned source=0;source<16;source++) begin
        mshr=memblock_sync_pkg::vector_mshr_validity[source];
        if(!mshr.valid || memblock_sync_pkg::vector_diag_mshr_revoked[source] ||
           mshr.generation==0 || mshr.allocation_sample==0 || mshr.allocation_sample>observation_sample ||
           mshr.line_addr[47:6]==rejected_paddr[47:6]) return 0;
        if(!memblock_sync_pkg::vector_capacity_waiting_grant[source]) continue;
        accepted_a=memblock_sync_pkg::vector_external_a[source];
        if(!accepted_a.valid || accepted_a.source!=source || accepted_a.raw_version!=raw_version ||
           accepted_a.mshr_generation!=mshr.generation || accepted_a.mshr_allocation_sample!=mshr.allocation_sample ||
           accepted_a.line_addr!=mshr.line_addr || accepted_a.accept_sample<mshr.allocation_sample ||
           accepted_a.accept_sample>observation_sample) continue;
        if(!data.vector_external_provider.read_source(source,response) || !response.valid ||
           response.phase!=MEMBLOCK_EXTERNAL_QUEUED || response.source!=accepted_a.source ||
           response.line_addr!=accepted_a.line_addr || response.accept_sample!=accepted_a.accept_sample ||
           response.token==0 || response.source_generation==0 || response.owner_generation==0 ||
           response.reset_epoch!=mem_access_base_sequence::l2_response_reset_epoch ||
           !data.vector_external_provider.response_domain_current(response)) continue;
        witness=1;
    end
    return witness;
endfunction
// 抽象职责：精确当前ordered访问因16项容量满而等待已接受的外响应，仅保持ready年龄。
// 不把全局timer绑定某token，不借旧元素完成；所有值来自同组被动发布，固定16项扫描。
function bit memblock_vector_dispatch_xaction::lane_capacity_external_wait(
    input int unsigned lane,input longint unsigned sample_seq,input memblock_vector_runtime rt,
    input int unsigned idx,input bit require_lane_blocker=1,input bit allow_tail_phase=0);
    memblock_sync_pkg::vector_lane_blocker_t blocker;
    memblock_sync_pkg::vector_ordered_internal_wait_t internal_wait;
    memblock_sync_pkg::vector_ordered_element_t element;
    memblock_sync_pkg::vector_capacity_reject_t rejected;
    memblock_sync_pkg::dispatch_raw_vec_flow_t allocation,receipt,request_key_raw;
    memblock_sync_pkg::vector_merge_validity_t merge;
    memblock_vec_load_allocation_binding_t binding;
    string key,logical_key;
    bit element_matches;
    main_control_transaction macro_tr;
    // 容量证明自身显式隔离ordered/FOF/store，不能依赖调用方或发布阶段代做类型判断。
    if(rt==null || !rt.is_ordered || rt.is_fof || rt.is_store) return 0;
    // 默认lane仍由原held/blocker链保护；宏仅在严格头选择后进入，显式补同等身份保护。
    if(!require_lane_blocker) begin
        if(rt.data_uop_num==0 || rt.data_uop_num>8 || idx>=rt.data_uop_num ||
           rt.uop.size()!=rt.data_uop_num || rt.load_flow_budget.size()!=rt.data_uop_num ||
           rt.load_flow_budget_valid.size()!=rt.data_uop_num || rt.load_flow_completed.size()!=rt.data_uop_num ||
           rt.external_key_count.size()!=rt.data_uop_num || rt.external_completed_count.size()!=rt.data_uop_num ||
           rt.external_diagnostic_invalid.size()!=rt.data_uop_num || rt.load_flow_allocation.size()!=rt.data_uop_num)
            return 0;
        macro_tr=data.get_main_transaction(rt.uid);
        if(macro_tr==null) return 0;
        if(macro_tr.vec_table==null) return 0;
        if(macro_tr.vec_table.uop.size()!=rt.data_uop_num) return 0;
        if(!rt.load_flow_budget_valid[idx] || rt.load_flow_budget[idx]==0 || rt.load_flow_budget[idx]>31 ||
           rt.external_diagnostic_invalid[idx] || rt.load_flow_completed[idx]>=rt.load_flow_budget[idx] ||
           rt.external_completed_count[idx]!=rt.load_flow_completed[idx]) return 0;
    end
    if(lane>=2 || rt==null || idx>=rt.data_uop_num ||
       sample_seq!=memblock_sync_pkg::peek_current_dut_global_sample() ||
       !memblock_sync_pkg::normal_wait_freeze_current() ||
       !memblock_sync_pkg::vector_lane_capture_current(sample_seq) ||
       !memblock_sync_pkg::vector_capacity_is_full() ||
       memblock_sync_pkg::vector_capacity_sample!=memblock_sync_pkg::vector_external_capture_sample ||
       data.is_global_stop_requested() || data.is_global_stop_prepare_requested() ||
       data.vector_external_provider==null || !data.vector_external_provider.healthy(sample_seq) ||
       idx>=rt.load_flow_allocation.size() || idx>=rt.external_key_count.size() ||
       rt.external_key_count[idx]!=rt.external_completed_count[idx]) return 0;
    blocker=memblock_sync_pkg::vector_lane_blocker[lane];binding=rt.load_flow_allocation[idx];
    allocation=binding.allocation;
    if(!binding.valid || binding.uid!=rt.uid || binding.dynamic_epoch!=rt.dynamic_epoch ||
       !allocation.allocation || allocation.slot>=16 || allocation.invalid_observation ||
       allocation.invalid_allocation || allocation.uop_idx!=idx ||
       (require_lane_blocker && (allocation.slot!=blocker.slot ||
        allocation.generation!=blocker.generation || allocation.allocation_sample!=blocker.allocation_sample ||
        allocation.rob_flag!=blocker.rob_flag || allocation.rob_value!=blocker.rob_value ||
        allocation.pdest!=blocker.pdest || allocation.observation_version!=blocker.raw_version)) ||
       allocation.sample_flush_epoch!=rt.activation_flush_epoch ||
       allocation.allocation_sample<rt.uop[idx].last_fire_sample_seq ||
       memblock_sync_pkg::vector_diag_merge_revoked[allocation.slot]) return 0;
    if(!require_lane_blocker && (allocation.rob_flag!=rt.rob_key.flag || allocation.rob_value!=rt.rob_key.value ||
       allocation.pdest!=macro_tr.vec_table.uop[idx].pdest || allocation.flow_budget!=rt.load_flow_budget[idx])) return 0;
    rejected=memblock_sync_pkg::vector_capacity_reject[allocation.slot];
    merge=memblock_sync_pkg::vector_merge_validity[allocation.slot];
    if(!rejected.valid || rejected.is_fof || !merge.valid || rejected.raw_version!=allocation.observation_version ||
       rejected.raw_version!=memblock_sync_pkg::vector_flow_observation_version ||
       rejected.slot!=allocation.slot || rejected.generation!=allocation.generation ||
       rejected.allocation_sample!=allocation.allocation_sample || rejected.rob_flag!=allocation.rob_flag ||
       rejected.rob_value!=allocation.rob_value || rejected.uop_idx!=idx || rejected.pdest!=allocation.pdest ||
       rejected.flush_epoch!=allocation.sample_flush_epoch ||
       rejected.sample_seq!=memblock_sync_pkg::vector_capacity_sample ||
       rejected.reject_sample<=allocation.allocation_sample || rejected.reject_sample>rejected.sample_seq ||
       merge.rob_flag!=allocation.rob_flag || merge.rob_value!=allocation.rob_value ||
       merge.pdest!=allocation.pdest || merge.uop_idx!=idx || merge.generation!=allocation.generation ||
       merge.allocation_sample!=allocation.allocation_sample) return 0;
    internal_wait=memblock_sync_pkg::vector_ordered_internal_wait[lane];
    if(!internal_wait.valid || internal_wait.sample_seq!=rejected.sample_seq ||
       internal_wait.raw_version!=rejected.raw_version || internal_wait.slot!=rejected.slot ||
       internal_wait.generation!=rejected.generation || internal_wait.allocation_sample!=rejected.allocation_sample ||
       internal_wait.rob_flag!=rejected.rob_flag || internal_wait.rob_value!=rejected.rob_value ||
       internal_wait.uop_idx!=idx || internal_wait.pdest!=rejected.pdest) begin
        // 最后有效元素真实发出后split可释放；仅显式严格头入口允许完整末元素证明替代stop2。
        if(!allow_tail_phase || require_lane_blocker ||
           !ordered_tail_capacity_target(rt,idx,rejected,sample_seq)) return 0;
    end
    element_matches=0;
    for(int unsigned source_lane=0;source_lane<2;source_lane++) begin
        element=memblock_sync_pkg::vector_ordered_element_by_slot[source_lane][rejected.slot];
        element_matches |= element.valid && element.raw_version==rejected.raw_version &&
            element.sample_seq<=rejected.reject_sample && element.sample_seq>allocation.allocation_sample &&
            element.slot==rejected.slot && element.merge_generation==rejected.generation &&
            element.allocation_sample==rejected.allocation_sample && element.rob_flag==rejected.rob_flag &&
            element.rob_value==rejected.rob_value && element.uop_idx==idx && element.pdest==rejected.pdest &&
            element.elem_idx==rejected.elem && element.elem_inside==rejected.inside_idx &&
            element.vaddr==rejected.vaddr && element.mask==rejected.mask;
    end
    if(!element_matches) return 0;
    request_key_raw='{default:'0};request_key_raw.uop_idx=7'(idx);
    request_key_raw.elem_idx=rejected.elem;request_key_raw.elem_inside=rejected.inside_idx;
    key=rt.load_request_key(request_key_raw);
    if(!rt.load_request_receipts.exists(key)) return 0;
    receipt=rt.load_request_receipts[key];
    if(!receipt.request_receipt || receipt.allocation || receipt.external_miss || receipt.from_mab ||
       receipt.invalid_observation || receipt.invalid_allocation || receipt.slot!=rejected.slot ||
       receipt.generation!=rejected.generation || receipt.allocation_sample!=rejected.allocation_sample ||
       receipt.rob_flag!=rejected.rob_flag || receipt.rob_value!=rejected.rob_value || receipt.uop_idx!=idx ||
       receipt.pdest!=rejected.pdest || receipt.observation_version!=rejected.raw_version ||
       receipt.sample_flush_epoch!=rejected.flush_epoch || receipt.sample_seq<=allocation.allocation_sample ||
       receipt.sample_seq>=rejected.reject_sample || receipt.vaddr!=rejected.vaddr ||
       receipt.elem_idx!=rejected.elem || receipt.elem_inside!=rejected.inside_idx ||
       receipt.mask!=rejected.mask || receipt.reg_offset!=rejected.offset ||
       receipt.aligned_type!=rejected.aligned_type) return 0;
    logical_key=$sformatf("%0d:%0h:%0h:%0h:%0h:%0h",idx,rejected.vaddr,rejected.elem,
        rejected.inside_idx,rejected.mask,rejected.offset);
    if(rt.external_dependencies.exists(logical_key)) return 0;
    return capacity_external_witness_ready(rejected.paddr,rejected.raw_version,rejected.sample_seq,sample_seq);
endfunction
// 抽象职责：从当前有序DATA静态有效布局和真实请求/完成凭据证明唯一末元素尚未完成。
// 最多16个静态元素与248条已有receipt；不建MISS、不绑定MSHR、不刷新年龄。
function bit memblock_vector_dispatch_xaction::ordered_tail_capacity_target(
    input memblock_vector_runtime rt,input int unsigned idx,
    input memblock_sync_pkg::vector_capacity_reject_t rejected,input longint unsigned sample_seq);
    main_control_transaction tr;
    memblock_vec_access_t access;
    memblock_sync_pkg::dispatch_raw_vec_flow_t receipt,allocation;
    bit [MEMBLOCK_DUT_MAX_LS_ELEM-1:0] active,seen;
    int unsigned count,last_element,offset,matched;
    string key;
    if(rt==null || !rt.is_ordered || rt.is_store || rt.is_fof || idx>=rt.data_uop_num ||
       rt.range_size==0 || rt.range_size>MEMBLOCK_DUT_MAX_LS_ELEM ||
       rt.load_flow_completed[idx]+1!=rt.load_flow_budget[idx] ||
       rt.load_request_receipts.num()>31*rt.data_uop_num ||
       rt.external_dependencies.num()>31*rt.data_uop_num) return 0;
    tr=data.get_main_transaction(rt.uid);
    if(tr==null) return 0;
    if(tr.vec_table==null) return 0;
    if(tr.vec_table.static_cfg.v_mode!=MEMBLOCK_VEC_MODE_INDEXED_ORDERED ||
       tr.vec_table.layout.data_uop_numLsElem!=rt.range_size) return 0;
    active='0;seen='0;count=0;last_element=0;matched=0;
    allocation=rt.load_flow_allocation[idx].allocation;
    for(int unsigned pos=0;pos<rt.range_size;pos++) begin
        int unsigned element;
        element=idx*rt.range_size+pos;
        if(!tr.vec_table.get_access(element,1,access)) continue;
        if(access.vuopIdx!=idx || !(access.width_bytes inside {1,2,4,8})) return 0;
        active[pos]=1;count++;last_element=element;
    end
    if(count==0 || count!=rt.load_flow_budget[idx] || rejected.elem!=last_element) return 0;
    foreach(rt.load_request_receipts[request_key]) begin
        receipt=rt.load_request_receipts[request_key];
        if(receipt.uop_idx!=idx) continue;
        if(receipt.elem_idx<idx*rt.range_size || receipt.elem_idx>=(idx+1)*rt.range_size) return 0;
        offset=int'(receipt.elem_idx)-idx*rt.range_size;
        if(!active[offset] || seen[offset] ||
           !tr.vec_table.get_access(int'(receipt.elem_idx),1,access) || access.vuopIdx!=idx) return 0;
        // 当前窄分支拒绝跨16B多FLOW访问；真实receipt核地址/宽度/offset及同代ALLOC全身份。
        if((int'((tr.src_0+64'(access.offset)) & 15)+access.width_bytes)>16 ||
           !normal_mab_wait_request_valid(rt,idx,int'(receipt.elem_idx),int'(receipt.elem_inside),
             tr.src_0+64'(access.offset),access.width_bytes,sample_seq)) return 0;
        seen[offset]=1;matched++;
        key=$sformatf("%0d:%0h:%0h:%0h:%0h:%0h",idx,receipt.vaddr,receipt.elem_idx,
            receipt.elem_inside,receipt.mask,receipt.reg_offset);
        if(receipt.elem_idx==last_element) begin
            if(rt.external_dependencies.exists(key)) return 0;
        end else begin
            if(!rt.external_dependencies.exists(key)) return 0;
            if(!rt.external_dependencies[key].completed ||
               rt.external_dependencies[key].completed_aligned!=receipt.aligned_type) return 0;
        end
    end
    return matched==count && seen==active;
endfunction

// 抽象职责：local阻塞身份撤销时，核实旧目标仍为物理有序头后领取尚未消费的真实FLOW。
// 仅更新原诊断水位；调用者立即撤valid，全局首见只建当前基线，因此不可重复领取。
function bit memblock_vector_dispatch_xaction::lane_local_handoff_progress(
    input int unsigned lane,input longint unsigned sample_seq);
    memblock_vector_runtime rt,held_rt;
    memblock_uid_t uid;
    memblock_lq_map_key_t head_key;
    memblock_sync_pkg::vector_lane_blocker_t old;
    memblock_sync_pkg::vector_merge_validity_t merge;
    memblock_sync_pkg::dispatch_raw_vec_flow_t allocation,flow;
    memblock_vec_load_allocation_binding_t binding;
    status_transaction status,held_status;
    main_control_transaction tr,held_tr;
    int unsigned idx;
    if(lane>=2 || !lane_progress_baseline[lane].valid || !occupied[lane] ||
       !data.vector_same_issue_item(lane_progress_baseline[lane].held,item_by_lane[lane]) ||
       !memblock_sync_pkg::normal_wait_freeze_current() ||
       sample_seq!=memblock_sync_pkg::peek_current_dut_global_sample() ||
       !memblock_sync_pkg::vector_lane_capture_current(sample_seq) ||
       data.flush_in_progress || data.active_redirect.valid || data.has_pending_redirect_drive() ||
       data.is_global_stop_prepare_requested() || data.is_global_stop_requested() ||
       data.vector_protected_rob.num()!=0 || data.vector_protected_sq.num()!=0 ||
       data.redirect_deleted_owner_window_active || scheduler==null || scheduler.lsq==null ||
       dispatch_lane_canceled(lane) || !data.vector_runtime_is_live(item_by_lane[lane].uid) ||
       !normal_wait_target_uid(1,uid) || uid!=lane_progress_baseline[lane].uid ||
       !data.vector_runtime_is_live(uid)) return 0;
    rt=data.vec_runtime_table[uid];old=lane_progress_baseline[lane].blocker;idx=old.uop_idx;
    held_rt=data.vec_runtime_table[item_by_lane[lane].uid];
    if(rt.data_uop_num==0 || rt.data_uop_num>8 || rt.uop.size()!=rt.data_uop_num ||
       rt.load_flow_allocation.size()!=rt.data_uop_num || rt.last_completed_load_flow.size()!=rt.data_uop_num ||
       rt.load_flow_completed.size()!=rt.data_uop_num || rt.load_flow_budget.size()!=rt.data_uop_num ||
       rt.load_flow_budget_valid.size()!=rt.data_uop_num || rt.external_completed_count.size()!=rt.data_uop_num ||
       rt.external_diagnostic_invalid.size()!=rt.data_uop_num ||
       held_rt.data_uop_num==0 || held_rt.data_uop_num>8 || held_rt.uop.size()!=held_rt.data_uop_num) return 0;
    held_status=data.get_status(item_by_lane[lane].uid);held_tr=data.get_main_transaction(item_by_lane[lane].uid);
    if(held_tr==null) return 0;
    if(held_tr.vec_table==null) return 0;
    if(held_tr.vec_table.uop.size()!=held_rt.data_uop_num ||
       held_status.dynamic_epoch!=held_rt.dynamic_epoch || held_status.rob_commit || held_status.replay_pending ||
       held_rt.replay_pending_count!=0 || held_tr.op_class!=MEMBLOCK_OP_CLASS_V_LOAD) return 0;
    if((held_rt.fault_count!=0 || held_status.fault || held_status.exception_pending) &&
       !lane_held_sibling_fault_can_wait(lane)) return 0;
    if(item_by_lane[lane].dynamic_epoch!=held_rt.dynamic_epoch ||
       item_by_lane[lane].vuopIdx>=held_rt.data_uop_num || held_rt.is_store ||
       !held_rt.uop[item_by_lane[lane].vuopIdx].issue_pending ||
       held_rt.uop[item_by_lane[lane].vuopIdx].issue_accepted ||
       held_rt.uop[item_by_lane[lane].vuopIdx].written_back || held_rt.uop[item_by_lane[lane].vuopIdx].terminal ||
       held_rt.uop[item_by_lane[lane].vuopIdx].fault || held_rt.uop[item_by_lane[lane].vuopIdx].canceled ||
       held_rt.uop[item_by_lane[lane].vuopIdx].replay_pending ||
       held_rt.uop[item_by_lane[lane].vuopIdx].replay_seq!=item_by_lane[lane].replay_seq ||
       !held_rt.uop[item_by_lane[lane].vuopIdx].send_reserved ||
       !held_rt.uop[item_by_lane[lane].vuopIdx].send_lane_valid ||
       held_rt.uop[item_by_lane[lane].vuopIdx].send_lane!=lane ||
       held_rt.rob_key.flag!=old.held_rob_flag || held_rt.rob_key.value!=old.held_rob_value ||
       item_by_lane[lane].vuopIdx!=old.held_uop_idx ||
       !rt.is_ordered || rt.is_store || rt.is_fof || rt.dynamic_epoch!=lane_progress_baseline[lane].epoch ||
       idx>=rt.data_uop_num || old.slot>=16 || old.raw_version!=memblock_sync_pkg::vector_flow_observation_version ||
       idx>=rt.load_flow_allocation.size() || idx>=rt.last_completed_load_flow.size() ||
       idx>=rt.load_flow_completed.size() || idx>=rt.external_diagnostic_invalid.size() ||
       rt.external_diagnostic_invalid[idx] || rt.uop[idx].written_back || rt.uop[idx].fault ||
       rt.uop[idx].canceled || rt.uop[idx].replay_pending || rt.fault_count!=0 || rt.replay_pending_count!=0)
        return 0;
    status=data.get_status(uid);tr=data.get_main_transaction(uid);
    if(status.dynamic_epoch!=rt.dynamic_epoch || !status.active || status.rob_commit ||
       status.terminal_done || status.fault || status.exception_pending || status.redirect_pending ||
       status.replay_pending || status.flushed || status.issue_killed || tr==null) return 0;
    if(tr.vec_table==null) return 0;
    if(tr.vec_table.uop.size()!=rt.data_uop_num || tr.op_class!=MEMBLOCK_OP_CLASS_V_LOAD ||
       !rt.load_flow_budget_valid[idx] || rt.load_flow_budget[idx]==0 || rt.load_flow_budget[idx]>31 ||
       rt.load_flow_completed[idx]>rt.load_flow_budget[idx] ||
       rt.external_completed_count[idx]!=rt.load_flow_completed[idx]) return 0;
    head_key=rob_order_util::lq_to_map_key(scheduler.lsq.lq_deq_ptr);
    if(!data.vec_range_owner_by_lq.exists(head_key) ||
       data.vec_range_owner_by_lq[head_key].uid!=uid ||
       data.vec_range_owner_by_lq[head_key].dynamic_epoch!=rt.dynamic_epoch ||
       data.vec_range_owner_by_lq[head_key].vuopIdx!=idx || data.vec_range_owner_by_lq[head_key].offset!=0 ||
       !data.vector_ordered_lq_ready(uid,idx,scheduler.lsq.lq_deq_ptr,1)) return 0;
    binding=rt.load_flow_allocation[idx];allocation=binding.allocation;
    merge=memblock_sync_pkg::vector_merge_validity[old.slot];flow=rt.last_completed_load_flow[idx];
    if(!binding.valid || binding.uid!=uid || binding.dynamic_epoch!=rt.dynamic_epoch ||
       !allocation.allocation || allocation.invalid_allocation || allocation.invalid_observation ||
       allocation.rob_flag!=rt.rob_key.flag || allocation.rob_value!=rt.rob_key.value ||
       allocation.pdest!=tr.vec_table.uop[idx].pdest || allocation.flow_budget!=rt.load_flow_budget[idx] ||
       allocation.slot!=old.slot || allocation.generation!=old.generation ||
       allocation.allocation_sample!=old.allocation_sample || allocation.rob_flag!=old.rob_flag ||
       allocation.rob_value!=old.rob_value || allocation.uop_idx!=idx || allocation.pdest!=old.pdest ||
       allocation.observation_version!=old.raw_version || allocation.sample_flush_epoch!=rt.activation_flush_epoch ||
       allocation.allocation_sample<rt.uop[idx].last_fire_sample_seq ||
       memblock_sync_pkg::vector_diag_merge_revoked[old.slot] || !merge.valid ||
       merge.rob_flag!=old.rob_flag || merge.rob_value!=old.rob_value || merge.uop_idx!=idx ||
       merge.pdest!=old.pdest || merge.generation!=old.generation || merge.allocation_sample!=old.allocation_sample ||
       flow.allocation || flow.external_miss || flow.request_receipt || flow.invalid_observation || flow.invalid_allocation ||
       flow.rob_flag!=allocation.rob_flag || flow.rob_value!=allocation.rob_value || flow.uop_idx!=idx ||
       flow.pdest!=allocation.pdest || flow.slot!=allocation.slot || flow.generation!=allocation.generation ||
       flow.allocation_sample!=allocation.allocation_sample || flow.sample_flush_epoch!=allocation.sample_flush_epoch ||
       flow.observation_version!=old.raw_version || flow.sample_seq>sample_seq ||
       flow.sample_seq<=lane_progress_baseline[lane].event_sample ||
       flow.sample_seq<=lane_progress_baseline[lane].established_sample ||
       rt.load_flow_completed[idx]<=lane_progress_baseline[lane].completed) return 0;
    lane_progress_baseline[lane].completed=rt.load_flow_completed[idx];
    lane_progress_baseline[lane].event_sample=flow.sample_seq;lane_blocker_renewals[lane]++;
    `uvm_info("VEC_LOCAL_HANDOFF_PROGRESS",$sformatf("lane=%0d held_uid=%0d owner_uid=%0d data=%0d count=%0d flow_sample=%0d sample=%0d",
        lane,item_by_lane[lane].uid,uid,idx,rt.load_flow_completed[idx],flow.sample_seq,sample_seq),UVM_HIGH)
    return 1;
endfunction

// 抽象职责：逐个核实当前DATA的正式MISS、物理分配及响应排队身份，只允许诊断绑定。
function bit memblock_vector_dispatch_xaction::ordered_dependency_queued(input memblock_vector_runtime rt,
    input int unsigned idx,input string key,input longint unsigned sample_seq,input bit read_only=0);
    memblock_vector_external_dependency_t dependency;
    memblock_sync_pkg::dispatch_raw_vec_flow_t miss,allocation;
    memblock_vec_load_allocation_binding_t binding;
    memblock_sync_pkg::vector_merge_validity_t merge;
    memblock_sync_pkg::vector_mshr_validity_t mshr;
    memblock_sync_pkg::vector_external_a_t accepted_a;
    memblock_vector_external_response_t response;
    if(!rt.external_dependencies.exists(key)) return 0;
    dependency=rt.external_dependencies[key];miss=dependency.miss;
    binding=rt.load_flow_allocation[idx];allocation=binding.allocation;
    if(dependency.completed || !dependency.has_miss || !miss.external_miss || !miss.handled_by_mshr ||
       miss.uop_idx!=idx || miss.slot>=16 || miss.mshr_id>=16 ||
       miss.rob_flag!=rt.rob_key.flag || miss.rob_value!=rt.rob_key.value ||
       miss.pdest!=data.get_main_transaction(rt.uid).vec_table.uop[idx].pdest ||
       miss.observation_version!=memblock_sync_pkg::vector_flow_observation_version ||
       !binding.valid || binding.uid!=rt.uid || binding.dynamic_epoch!=rt.dynamic_epoch ||
       !allocation.allocation || allocation.observation_version!=miss.observation_version ||
       allocation.slot!=miss.slot || allocation.generation!=miss.generation ||
       allocation.allocation_sample!=miss.allocation_sample ||
       allocation.rob_flag!=miss.rob_flag || allocation.rob_value!=miss.rob_value ||
       allocation.uop_idx!=idx || allocation.pdest!=miss.pdest ||
       allocation.allocation_sample<rt.uop[idx].last_fire_sample_seq ||
       miss.sample_seq<miss.allocation_sample || miss.sample_seq>sample_seq) return 0;
    merge=memblock_sync_pkg::vector_merge_validity[miss.slot];
    mshr=memblock_sync_pkg::vector_mshr_validity[miss.mshr_id];
    accepted_a=memblock_sync_pkg::vector_external_a[miss.mshr_id];
    if(!merge.valid || merge.rob_flag!=miss.rob_flag || merge.rob_value!=miss.rob_value ||
       merge.uop_idx!=idx || merge.pdest!=miss.pdest || merge.generation!=miss.generation ||
       merge.allocation_sample!=miss.allocation_sample ||
       !mshr.valid || mshr.generation!=miss.mshr_generation ||
       mshr.allocation_sample!=miss.mshr_allocation_sample || mshr.line_addr[47:6]!=miss.miss_paddr[47:6] ||
       !accepted_a.valid || accepted_a.source!=miss.mshr_id ||
       accepted_a.raw_version!=miss.observation_version || accepted_a.mshr_generation!=mshr.generation ||
       accepted_a.mshr_allocation_sample!=mshr.allocation_sample || accepted_a.line_addr!=mshr.line_addr ||
       accepted_a.accept_sample<mshr.allocation_sample || accepted_a.accept_sample>sample_seq) return 0;
    if(!data.vector_external_provider.read_source(miss.mshr_id,response) ||
       response.phase!=MEMBLOCK_EXTERNAL_QUEUED || response.source!=accepted_a.source ||
       response.line_addr!=accepted_a.line_addr || response.accept_sample!=accepted_a.accept_sample ||
       response.token==0 || response.source_generation==0 || response.owner_generation==0 ||
       response.reset_epoch!=mem_access_base_sequence::l2_response_reset_epoch ||
       response.owner_generation!=mem_access_base_sequence::dcache_owner_generation) return 0;
    if(dependency.bound && dependency.response!=response) return 0;
    if(read_only) return response.valid && data.vector_external_provider.response_domain_current(response);
    if(!dependency.bound) begin
        dependency.bound=1;dependency.response=response;rt.external_dependencies[key]=dependency;
    end
    return 1;
endfunction

// 抽象职责：证明一个真实有序MISS仍停在共享A入口，且本拍确由响应池满阻止接受。
// 只读目标MISS/MSHR/直接Decoupled payload及原DCache准入摘要；不绑定token、不消费进展。
function bit memblock_vector_dispatch_xaction::ordered_dependency_pre_a_wait(
    input memblock_vector_runtime rt,input int unsigned idx,input string key,
    input longint unsigned sample_seq);
    memblock_vector_external_dependency_t dependency;
    memblock_sync_pkg::dispatch_raw_vec_flow_t miss,allocation,receipt;
    memblock_vec_load_allocation_binding_t binding;
    memblock_sync_pkg::vector_merge_validity_t merge;
    memblock_sync_pkg::vector_mshr_validity_t mshr;
    memblock_sync_pkg::vector_external_a_t accepted_a,internal_a;
    memblock_sync_pkg::vector_pre_a_hardware_t hw;
    memblock_vector_pre_a_root_t root;
    memblock_vector_external_response_t response;
    main_control_transaction tr;
    string request_key,logical_key;
    if(rt==null || idx>=rt.data_uop_num || rt.data_uop_num==0 || rt.data_uop_num>8 ||
       rt.uop.size()!=rt.data_uop_num || rt.load_flow_allocation.size()!=rt.data_uop_num ||
       !rt.external_dependencies.exists(key) || rt.external_dependencies.num()>31*rt.data_uop_num ||
       rt.load_request_receipts.num()>31*rt.data_uop_num ||
       data.vector_external_provider==null ||
       sample_seq!=memblock_sync_pkg::peek_current_dut_global_sample() ||
       data.is_global_stop_prepare_requested() || data.is_global_stop_requested() ||
       data.flush_in_progress || data.active_redirect.valid || data.has_pending_redirect_drive() ||
       data.vector_protected_rob.num()!=0 || data.vector_protected_sq.num()!=0 ||
       data.redirect_deleted_owner_window_active || !memblock_sync_pkg::normal_wait_freeze_current() ||
       !memblock_sync_pkg::vector_lane_capture_current(sample_seq) ||
       !data.vector_external_provider.healthy(sample_seq)) return 0;
    dependency=rt.external_dependencies[key];miss=dependency.miss;
    binding=rt.load_flow_allocation[idx];allocation=binding.allocation;
    if(dependency.completed || dependency.bound || !dependency.has_miss ||
       miss.allocation || miss.request_receipt || miss.invalid_observation || miss.invalid_allocation ||
       miss.from_mab || !miss.external_miss || !miss.handled_by_mshr || miss.uop_idx!=idx ||
       miss.mshr_id>=16 || miss.slot>=16 ||
       miss.rob_flag!=rt.rob_key.flag || miss.rob_value!=rt.rob_key.value ||
       miss.observation_version!=memblock_sync_pkg::vector_flow_observation_version ||
       miss.mshr_generation==0 || miss.mshr_allocation_sample==0 ||
       miss.sample_seq<miss.allocation_sample || miss.sample_seq>sample_seq ||
       !binding.valid || binding.uid!=rt.uid || binding.dynamic_epoch!=rt.dynamic_epoch ||
       !allocation.allocation || allocation.request_receipt || allocation.external_miss ||
       allocation.invalid_observation || allocation.invalid_allocation ||
       allocation.slot!=miss.slot || allocation.generation!=miss.generation ||
       allocation.allocation_sample!=miss.allocation_sample || allocation.uop_idx!=idx ||
       allocation.rob_flag!=miss.rob_flag || allocation.rob_value!=miss.rob_value ||
       allocation.pdest!=miss.pdest ||
       allocation.observation_version!=miss.observation_version ||
       allocation.sample_flush_epoch!=rt.activation_flush_epoch ||
       miss.sample_flush_epoch!=allocation.sample_flush_epoch ||
       !rt.load_flow_budget_valid[idx] || allocation.flow_budget!=rt.load_flow_budget[idx] ||
       allocation.allocation_sample<rt.uop[idx].last_fire_sample_seq ||
       miss.request_sample<=miss.allocation_sample || miss.request_sample>=miss.sample_seq) return 0;
    tr=data.get_main_transaction(rt.uid);
    if(tr==null || tr.vec_table==null || tr.vec_table.uop.size()!=rt.data_uop_num ||
       miss.pdest!=tr.vec_table.uop[idx].pdest) return 0;
    request_key=rt.load_request_key(miss);
    if(!rt.load_request_receipts.exists(request_key)) return 0;
    receipt=rt.load_request_receipts[request_key];
    if(!receipt.request_receipt || receipt.allocation || receipt.external_miss ||
       receipt.from_mab || receipt.invalid_observation || receipt.invalid_allocation ||
       receipt.observation_version!=miss.observation_version || receipt.slot!=miss.slot ||
       receipt.generation!=miss.generation || receipt.allocation_sample!=miss.allocation_sample ||
       receipt.rob_flag!=miss.rob_flag || receipt.rob_value!=miss.rob_value ||
       receipt.uop_idx!=idx || receipt.pdest!=miss.pdest ||
       receipt.sample_flush_epoch!=miss.sample_flush_epoch ||
       receipt.sample_seq!=miss.request_sample ||
       receipt.vaddr!=miss.vaddr || receipt.elem_idx!=miss.elem_idx ||
       receipt.elem_inside!=miss.elem_inside || receipt.mask!=miss.mask ||
       receipt.reg_offset!=miss.reg_offset || receipt.aligned_type!=miss.aligned_type) return 0;
    logical_key=$sformatf("%0d:%0h:%0h:%0h:%0h:%0h",idx,miss.vaddr,miss.elem_idx,
        miss.elem_inside,miss.mask,miss.reg_offset);
    if(logical_key!=key) return 0;
    merge=memblock_sync_pkg::vector_merge_validity[miss.slot];
    mshr=memblock_sync_pkg::vector_mshr_validity[miss.mshr_id];
    accepted_a=memblock_sync_pkg::vector_external_a[miss.mshr_id];
    internal_a=memblock_sync_pkg::vector_internal_a[miss.mshr_id];
    if(!merge.valid || memblock_sync_pkg::vector_diag_merge_revoked[miss.slot] ||
       merge.rob_flag!=miss.rob_flag || merge.rob_value!=miss.rob_value ||
       merge.uop_idx!=idx || merge.pdest!=miss.pdest || merge.generation!=miss.generation ||
       merge.allocation_sample!=miss.allocation_sample ||
       !mshr.valid || memblock_sync_pkg::vector_diag_mshr_revoked[miss.mshr_id] ||
       mshr.generation!=miss.mshr_generation || mshr.allocation_sample!=miss.mshr_allocation_sample ||
       mshr.line_addr[47:6]!=miss.miss_paddr[47:6] ||
       accepted_a.valid || internal_a.valid ||
       data.vector_external_provider.read_source(miss.mshr_id,response)) return 0;
    hw=memblock_sync_pkg::vector_pre_a_hardware;
    if(!hw.valid || hw.sample_seq!=sample_seq ||
       hw.raw_version!=memblock_sync_pkg::vector_flow_observation_version ||
       hw.raw_version!=miss.observation_version ||
       $isunknown({hw.internal_valid,hw.internal_ready,hw.fifo_full,hw.external_valid,
          hw.external_ready,hw.external_opcode,hw.external_source,hw.external_size,
          hw.external_param,hw.external_alias,hw.external_address,hw.acquire_pending}) ||
       hw.internal_ready!==1'b0 || hw.fifo_full!==1'b1 ||
       hw.external_valid!==1'b1 || hw.external_ready!==1'b0 ||
       hw.acquire_pending=='0 || !hw.acquire_pending[miss.mshr_id]) return 0;
    if(!data.vector_external_provider.read_pre_a_root(root) || !root.complete || !root.valid ||
       root.sample_seq!=sample_seq || root.raw_version!=hw.raw_version ||
       root.reset_epoch!=mem_access_base_sequence::l2_response_reset_epoch ||
       root.owner_generation!=mem_access_base_sequence::dcache_owner_generation ||
       !root.previous.valid || !root.current.valid ||
       !root.previous.capacity_only || !root.current.capacity_only ||
       root.previous.sample_seq+1!=root.sample_seq || root.current.sample_seq!=root.sample_seq ||
       root.previous.drive_cycle+1!=root.service_cycle ||
       root.current.drive_cycle!=root.service_cycle ||
       root.previous.drive_cycle+1!=root.current.drive_cycle ||
       root.previous.raw_version!=root.raw_version || root.current.raw_version!=root.raw_version ||
       root.previous.reset_epoch!=root.reset_epoch || root.current.reset_epoch!=root.reset_epoch ||
       root.previous.owner_generation!=root.owner_generation ||
       root.current.owner_generation!=root.owner_generation ||
       root.previous.pool_count!=root.previous.pool_limit ||
       root.current.pool_count!=root.current.pool_limit ||
       root.previous.pool_limit!=MEMBLOCK_DUT_DCACHE_A_MAX_OUTSTANDING ||
       root.current.pool_limit!=MEMBLOCK_DUT_DCACHE_A_MAX_OUTSTANDING ||
       root.previous.opcode!=root.current.opcode ||
       root.previous.source!=root.current.source ||
       root.previous.address!=root.current.address ||
       root.previous.alias_bits!=root.current.alias_bits ||
       root.previous.param!=root.current.param ||
       root.previous.size!=root.current.size ||
       !(root.current.opcode inside {4'd6,4'd7}) ||
       root.current.opcode!={1'b0,hw.external_opcode} ||
       root.current.source!=hw.external_source ||
       root.current.address!=hw.external_address ||
       root.current.alias_bits!=hw.external_alias ||
       root.current.param!=hw.external_param ||
       root.current.size!=hw.external_size ||
       root.current.source==miss.mshr_id ||
       root.eligible_now_count==0 || root.due_cycle<=root.service_cycle ||
       root.due_cycle-root.service_cycle>1000) return 0;
    return 1;
endfunction
// 抽象职责：只读核实已真实结束并释放的异常前缀，选择唯一健康有序物理头。
// 只供宏WAIT解释累计fault；资格本身不授WAIT、不清龄、不写执行或响应绑定。
function bit memblock_vector_dispatch_xaction::ordered_fault_prefix_head(
    input memblock_vector_runtime rt,output int unsigned head_idx);
    status_transaction status;
    main_control_transaction tr;
    lsq_ctrl_model lsq;
    memblock_lq_key_t head;
    memblock_lq_map_key_t key;
    memblock_sync_pkg::dispatch_raw_vec_wb_t wb;
    bit [MEMBLOCK_DUT_MAX_LS_ELEM-1:0] full_mask;
    bit [23:0] exception_union;
    int unsigned chosen,prefix_count,success_count,faults;
    longint unsigned sample_seq;
    bit found;
    head_idx=0;
    if(rt==null || !data.vector_runtime_is_live(rt.uid) || !rt.is_ordered || rt.is_store || rt.is_fof ||
       rt.canceled || rt.fault_count==0 || rt.replay_pending_count!=0 ||
       rt.data_uop_num==0 || rt.data_uop_num>8 || rt.range_size==0 ||
       rt.range_size>MEMBLOCK_DUT_MAX_LS_ELEM || !rt.initial_route_done ||
       rt.enqueued_count!=rt.data_uop_num || rt.routed_count!=rt.data_uop_num ||
       data.flush_in_progress || data.active_redirect.valid || data.has_pending_redirect_drive() ||
       data.is_global_stop_prepare_requested() || data.is_global_stop_requested() ||
       data.vector_protected_rob.num()!=0 || data.vector_protected_sq.num()!=0 ||
       data.redirect_deleted_owner_window_active) return 0;
    status=data.get_status(rt.uid);tr=data.get_main_transaction(rt.uid);lsq=lsq_ctrl_model::get();
    if(status==null || tr==null || lsq==null) return 0;
    if(tr.vec_table==null) return 0;
    if(tr.op_class!=MEMBLOCK_OP_CLASS_V_LOAD ||
       tr.vec_table.static_cfg.v_form!=MEMBLOCK_VEC_FORM_NORMAL ||
       tr.vec_table.static_cfg.v_mode!=MEMBLOCK_VEC_MODE_INDEXED_ORDERED ||
       tr.vec_table.uop.size()!=rt.data_uop_num || rt.uop.size()!=rt.data_uop_num ||
       rt.load_flow_budget.size()!=rt.data_uop_num || rt.load_flow_budget_valid.size()!=rt.data_uop_num ||
       rt.load_flow_completed.size()!=rt.data_uop_num || rt.external_key_count.size()!=rt.data_uop_num ||
       rt.external_completed_count.size()!=rt.data_uop_num ||
       rt.external_diagnostic_invalid.size()!=rt.data_uop_num ||
       rt.load_flow_allocation.size()!=rt.data_uop_num ||
       rt.last_handled_miss_key.size()!=rt.data_uop_num ||
       status.dynamic_epoch!=rt.dynamic_epoch || status.get_rob_key()!=rt.rob_key || !status.active ||
       status.rob_commit || status.terminal_done || status.redirect_pending || status.flushed ||
       status.issue_killed || status.replay_pending || status.writeback ||
       !status.fault || !status.exception_pending) return 0;
    head=lsq.lq_deq_ptr;sample_seq=memblock_sync_pkg::peek_current_dut_global_sample();
    if(head.value>=`MEMBLOCK_DUT_LQ_SIZE) return 0;
    foreach(rt.uop[i]) if(rt.uop[i].lq_start.value>=`MEMBLOCK_DUT_LQ_SIZE) return 0;
    full_mask='0;for(int unsigned offset=0;offset<rt.range_size;offset++) full_mask[offset]=1;
    found=0;chosen=0;prefix_count=0;success_count=0;faults=0;exception_union='0;
    for(int unsigned i=0;i<rt.data_uop_num;i++) begin
        if(!rt.uop[i].range_confirmed || !rt.uop[i].initial_routed || rt.uop[i].canceled ||
           rt.uop[i].replay_pending ||
           rt.uop[i].lq_start!=lsq.advance_lq_key(rt.uop[0].lq_start,i*rt.range_size)) return 0;
        if(!found && (rt.uop[i].written_back || rt.uop[i].fault)) begin
            if(rt.uop[i].fire_count==0 || !rt.uop[i].terminal || rt.uop[i].issue_pending ||
               rt.uop[i].issue_accepted || rt.uop[i].send_reserved || rt.uop[i].released_mask!=full_mask) return 0;
            if(rt.uop[i].fault) begin
                wb=rt.uop[i].wb_snapshot;
                if(rt.uop[i].written_back || rt.uop[i].success || rt.uop[i].exception_vec==0 ||
                   !wb.valid || wb.rob_flag!=rt.rob_key.flag || wb.rob_value!=rt.rob_key.value ||
                   wb.vuop_idx!=i || wb.pdest!=tr.vec_table.uop[i].pdest ||
                   wb.exception_vec!=rt.uop[i].exception_vec || wb.vl_wen || !(wb.vec_wen || wb.v0_wen) ||
                   wb.flush_pipe || wb.replay_inst || !(wb.trigger inside {4'h0,4'hf}) ||
                   wb.sample_seq<=rt.uop[i].last_fire_sample_seq || wb.sample_seq>sample_seq ||
                   wb.sample_flush_epoch<rt.activation_flush_epoch ||
                   wb.sample_flush_epoch>memblock_sync_pkg::dispatch_flush_epoch) return 0;
                faults++;exception_union|=rt.uop[i].exception_vec;
            end else begin
                if(!rt.uop[i].success || rt.uop[i].exception_vec!=0) return 0;
                success_count++;
            end
            prefix_count++;continue;
        end
        if(rt.uop[i].terminal || rt.uop[i].written_back || rt.uop[i].fault || rt.uop[i].success ||
           rt.uop[i].exception_vec!=0 || rt.uop[i].released_mask!=0 || rt.uop[i].send_reserved) return 0;
        if(!found) begin
            if(rt.uop[i].fire_count==0 || !rt.uop[i].issue_accepted || rt.uop[i].issue_pending ||
               !data.vector_ordered_lq_ready(rt.uid,i,head,1)) return 0;
            found=1;chosen=i;
        end else if(rt.uop[i].fire_count!=0 || !rt.uop[i].issue_pending || rt.uop[i].issue_accepted ||
                    data.vector_ordered_lq_ready(rt.uid,i,head,1)) return 0;
        for(int unsigned offset=0;offset<rt.range_size;offset++) begin
            key=rob_order_util::lq_to_map_key(lsq.advance_lq_key(rt.uop[i].lq_start,offset));
            if(!data.vec_range_owner_by_lq.exists(key) || data.vec_range_owner_by_lq[key].uid!=rt.uid ||
               data.vec_range_owner_by_lq[key].dynamic_epoch!=rt.dynamic_epoch ||
               data.vec_range_owner_by_lq[key].vuopIdx!=i || data.vec_range_owner_by_lq[key].offset!=offset) return 0;
        end
    end
    if(!found || faults!=rt.fault_count || success_count!=rt.written_back_count ||
       rt.outstanding_count!=1 || rt.released_count!=prefix_count*rt.range_size ||
       exception_union!=status.exception_vec) return 0;
    head_idx=chosen;return 1;
endfunction

// 抽象职责：证明最老有序load仅剩当前head成员可执行，其全部可推进工作正等待实际QUEUED响应。
// 每拍只检查本宏有限DATA；完整MISS集合最多31×DATA，不扫描主表或发射候选池。
function bit memblock_vector_dispatch_xaction::ordered_oldest_external_wait_expected(
    input bit use_lq_owner=0,input bit allow_pre_a=0);
    memblock_uid_t uid;
    memblock_vector_runtime rt;
    status_transaction status;
    lsq_ctrl_model lsq;
    memblock_lq_key_t head;
    memblock_sync_pkg::vector_lane_blocker_t blocker;
    memblock_sync_pkg::vector_ordered_internal_wait_t internal_wait;
    memblock_sync_pkg::dispatch_raw_vec_flow_t allocation;
    memblock_vector_external_dependency_t dependency;
    bit [MEMBLOCK_DUT_MAX_LS_ELEM-1:0] full_release_mask;
    longint unsigned sample_seq;
    int unsigned idx,lane,remaining,checked;
    bit found,all_misses,held_wait_valid,fault_prefix;
    string last_key;
    // 默认宏诊断保持终态游标；lane只在完整pressure身份链之后选择物理LQ归属。
    if(!normal_wait_target_uid(use_lq_owner,uid)) return 0;
    sample_seq=memblock_sync_pkg::peek_current_dut_global_sample();
    if(!data.vector_runtime_is_live(uid) || data.flush_in_progress || data.active_redirect.valid ||
       data.has_pending_redirect_drive() || data.vector_protected_rob.num()!=0 ||
       data.vector_protected_sq.num()!=0 || data.redirect_deleted_owner_window_active ||
       data.vector_external_provider==null || !data.vector_external_provider.healthy(sample_seq) ||
       !memblock_sync_pkg::vector_lane_capture_current(sample_seq)) return 0;
    rt=data.vec_runtime_table[uid];status=data.get_status(uid);
    fault_prefix=0;
    if(rt.fault_count!=0 || status.exception_pending || status.fault) begin
        if(use_lq_owner || !ordered_fault_prefix_head(rt,idx)) return 0;
        fault_prefix=1;
    end
    if(!rt.is_ordered || rt.is_store || rt.is_fof || rt.canceled || (!fault_prefix && rt.fault_count!=0) ||
       rt.replay_pending_count!=0 || rt.data_uop_num==0 || rt.range_size==0 ||
       rt.range_size>MEMBLOCK_DUT_MAX_LS_ELEM || !rt.initial_route_done ||
       rt.enqueued_count!=rt.data_uop_num || rt.routed_count!=rt.data_uop_num ||
       status.rob_commit || status.redirect_pending || status.flushed || status.issue_killed ||
       !status.active || (!fault_prefix && (status.exception_pending || status.fault)) || status.replay_pending) return 0;
    // 新lane入口只允许完整有限的DATA布局；先检查长度，再由既有证明读取元素。
    // 不改变默认宏路径，也不建立新的执行/资源状态。
    if(use_lq_owner) begin
        // lane停止阶段不再授WAIT；默认宏诊断合同保持原样。
        if(data.is_global_stop_prepare_requested() || data.is_global_stop_requested()) return 0;
        if(rt.data_uop_num>8 || rt.uop.size()!=rt.data_uop_num ||
           rt.load_flow_budget.size()!=rt.data_uop_num ||
           rt.load_flow_budget_valid.size()!=rt.data_uop_num ||
           rt.load_flow_completed.size()!=rt.data_uop_num ||
           rt.external_key_count.size()!=rt.data_uop_num ||
           rt.external_completed_count.size()!=rt.data_uop_num ||
           rt.external_diagnostic_invalid.size()!=rt.data_uop_num ||
           rt.load_flow_allocation.size()!=rt.data_uop_num ||
           rt.last_handled_miss_key.size()!=rt.data_uop_num) return 0;
        if(data.get_main_transaction(uid).vec_table==null) return 0;
        if(data.get_main_transaction(uid).vec_table.uop.size()!=rt.data_uop_num) return 0;
    end
    // 新宏容量分支必须先保证所有索引有界；原use_lq_owner入口已有同样保护。
    if(!use_lq_owner) begin
        if(rt.data_uop_num>8 || rt.uop.size()!=rt.data_uop_num ||
           rt.load_flow_budget.size()!=rt.data_uop_num || rt.load_flow_budget_valid.size()!=rt.data_uop_num ||
           rt.load_flow_completed.size()!=rt.data_uop_num || rt.external_key_count.size()!=rt.data_uop_num ||
           rt.external_completed_count.size()!=rt.data_uop_num || rt.external_diagnostic_invalid.size()!=rt.data_uop_num ||
           rt.load_flow_allocation.size()!=rt.data_uop_num) return 0;
        if(data.get_main_transaction(uid)==null) return 0;
        if(data.get_main_transaction(uid).vec_table==null) return 0;
        if(data.get_main_transaction(uid).vec_table.uop.size()!=rt.data_uop_num) return 0;
    end
    lsq=lsq_ctrl_model::get();head=lsq.lq_deq_ptr;
    full_release_mask='0;
    for(int unsigned i=0;i<rt.range_size;i++) full_release_mask[i]=1;
    found=fault_prefix;if(!fault_prefix) idx=0;
    if(!fault_prefix) for(int unsigned i=0;i<rt.data_uop_num;i++) begin
        if(!rt.uop[i].range_confirmed || !rt.uop[i].initial_routed || rt.uop[i].canceled ||
           rt.uop[i].fault || rt.uop[i].replay_pending) return 0;
        if(!found && rt.uop[i].written_back) begin
            if(!rt.uop[i].success || rt.uop[i].fire_count==0 || rt.uop[i].issue_pending ||
               rt.uop[i].send_reserved ||
               (rt.uop[i].released_mask & full_release_mask)!=full_release_mask) return 0;
            continue;
        end
        if(!found) begin
            if(rt.uop[i].fire_count==0 || rt.uop[i].issue_pending || rt.uop[i].send_reserved ||
               rt.uop[i].terminal || rt.uop[i].released_mask!=0 ||
               !data.vector_ordered_lq_ready(uid,i,head,1)) return 0;
            idx=i;found=1;
        end else begin
            if(rt.uop[i].fire_count!=0 || !rt.uop[i].issue_pending || rt.uop[i].send_reserved ||
               rt.uop[i].terminal || rt.uop[i].written_back || rt.uop[i].released_mask!=0 ||
               data.vector_ordered_lq_ready(uid,i,head,1)) return 0;
        end
    end
    if(!found || !rt.load_flow_budget_valid[idx] || rt.load_flow_budget[idx]==0 ||
       rt.load_flow_budget[idx]>31 || rt.external_diagnostic_invalid[idx] ||
       rt.load_flow_completed[idx]>=rt.load_flow_budget[idx] ||
       rt.external_completed_count[idx]!=rt.load_flow_completed[idx] ||
       rt.external_key_count[idx]>rt.load_flow_budget[idx]) return 0;
    // 宏与严格物理头复用同一容量证明：真实stop2优先，缺失时才核完整末元素替代证明。
    // 使用当前DATA实际发出lane；global调用方已核年轻held与物理头压力链。
    if(lane_capacity_external_wait(rt.uop[idx].last_fire_lane,sample_seq,rt,idx,0,1)) return 1;
    if(rt.external_key_count[idx]<=rt.external_completed_count[idx]) return 0;
    remaining=rt.external_key_count[idx]-rt.external_completed_count[idx];
    all_misses=rt.external_key_count[idx]==rt.load_flow_budget[idx];
    if(all_misses) begin
        if(rt.external_dependencies.num()>31*rt.data_uop_num) return 0;
        checked=0;
        foreach(rt.external_dependencies[key]) begin
            dependency=rt.external_dependencies[key];
            if(dependency.completed || dependency.miss.uop_idx!=idx) continue;
            if(!ordered_dependency_queued(rt,idx,key,sample_seq) &&
               !(allow_pre_a && ordered_dependency_pre_a_wait(rt,idx,key,sample_seq))) return 0;
            checked++;
        end
        if(checked!=remaining) return 0;
    end else begin
        if(remaining!=1) return 0;
        lane=rt.uop[idx].last_fire_lane;
        if(lane>=2) return 0;
        blocker=memblock_sync_pkg::vector_lane_blocker[lane];
        allocation=rt.load_flow_allocation[idx].allocation;
        held_wait_valid=memblock_sync_pkg::vector_lane_ordered_wait[lane] && blocker.valid &&
           blocker.sample_seq==memblock_sync_pkg::vector_external_capture_sample &&
           blocker.raw_version==memblock_sync_pkg::vector_flow_observation_version &&
           blocker.slot==allocation.slot && blocker.generation==allocation.generation &&
           blocker.allocation_sample==allocation.allocation_sample && blocker.rob_flag==rt.rob_key.flag &&
           blocker.rob_value==rt.rob_key.value && blocker.uop_idx==idx && blocker.pdest==allocation.pdest;
        // 旧held充分条件保持；无外部held时，只借当前冻结确认仍有效的内部stop2身份。
        if(!held_wait_valid) begin
            internal_wait=memblock_sync_pkg::vector_ordered_internal_wait[lane];
            last_key=rt.last_handled_miss_key[idx];
            if(!memblock_sync_pkg::normal_wait_freeze_current() || !internal_wait.valid ||
               internal_wait.sample_seq!=memblock_sync_pkg::vector_external_capture_sample ||
               internal_wait.raw_version!=memblock_sync_pkg::vector_flow_observation_version ||
               internal_wait.slot>=16 || internal_wait.slot!=allocation.slot ||
               internal_wait.generation!=allocation.generation ||
               internal_wait.allocation_sample!=allocation.allocation_sample ||
               internal_wait.rob_flag!=rt.rob_key.flag || internal_wait.rob_value!=rt.rob_key.value ||
               internal_wait.uop_idx!=idx || internal_wait.pdest!=allocation.pdest ||
               last_key=="" || !rt.external_dependencies.exists(last_key)) return 0;
            dependency=rt.external_dependencies[last_key];
            if(dependency.miss.slot!=internal_wait.slot ||
               dependency.miss.generation!=internal_wait.generation ||
               dependency.miss.allocation_sample!=internal_wait.allocation_sample ||
               dependency.miss.mshr_id>=16 ||
               memblock_sync_pkg::vector_diag_merge_revoked[internal_wait.slot] ||
               memblock_sync_pkg::vector_diag_mshr_revoked[dependency.miss.mshr_id]) return 0;
        end
        last_key=rt.last_handled_miss_key[idx];
        if(last_key=="" || (!ordered_dependency_queued(rt,idx,last_key,sample_seq) &&
           !(allow_pre_a && ordered_dependency_pre_a_wait(rt,idx,last_key,sample_seq)))) return 0;
    end
    // 宏统计只由原宏调用更新，lane查询不能重复计数或重复打印。
    if(!use_lq_owner) begin
    ordered_macro_wait_holds++;
    if(ordered_macro_wait_holds==1 || ordered_macro_wait_holds%1000==0)
        `uvm_info("VEC_ORDERED_MACRO_EXTERNAL_WAIT",$sformatf("uid=%0d epoch=%0d uop=%0d head=%0d/%0d proof_all_misses=%0d remaining=%0d holds=%0d sample=%0d",
            uid,rt.dynamic_epoch,idx,head.flag,head.value,all_misses,remaining,ordered_macro_wait_holds,sample_seq),UVM_HIGH)
    end
    return 1;
endfunction
// 抽象职责：证明唯一FOF当前DATA的唯一未完成flow因16项MSHR满而在S2容量重试。
// 只读核验reject/receipt/MSHR/A/provider/window；不清龄、不完成、不释放资源。
function bit memblock_vector_dispatch_xaction::fof_capacity_external_wait(
    input memblock_vector_runtime rt,
    input int unsigned idx,
    input longint unsigned sample_seq);
    main_control_transaction tr;
    memblock_vec_load_allocation_binding_t binding;
    memblock_sync_pkg::dispatch_raw_vec_flow_t allocation,receipt,key_raw;
    memblock_sync_pkg::vector_merge_validity_t merge;
    memblock_sync_pkg::vector_capacity_reject_t rejected;
    string request_key,logical_key,completion_key;
    if(rt==null || !rt.is_fof || rt.is_store || rt.canceled || rt.fault_count!=0 ||
       rt.replay_pending_count!=0 || rt.data_uop_num==0 || rt.data_uop_num>8 ||
       idx>=rt.data_uop_num || rt.uop.size()!=rt.data_uop_num ||
       rt.load_flow_budget.size()!=rt.data_uop_num ||
       rt.load_flow_budget_valid.size()!=rt.data_uop_num ||
       rt.load_flow_completed.size()!=rt.data_uop_num ||
       rt.external_key_count.size()!=rt.data_uop_num ||
       rt.external_completed_count.size()!=rt.data_uop_num ||
       rt.external_diagnostic_invalid.size()!=rt.data_uop_num ||
       rt.load_flow_allocation.size()!=rt.data_uop_num ||
       rt.load_request_receipt_count.size()!=rt.data_uop_num ||
       rt.load_request_receipts.num()>31*rt.data_uop_num ||
       rt.external_dependencies.num()>31*rt.data_uop_num) return 0;
    if(rt.uop[idx].fire_count==0 || rt.uop[idx].written_back || rt.uop[idx].terminal ||
       rt.uop[idx].fault || rt.uop[idx].canceled || rt.uop[idx].replay_pending) return 0;
    if(!rt.load_flow_budget_valid[idx] || rt.load_flow_budget[idx]==0 ||
       rt.load_flow_budget[idx]>31 || rt.load_flow_completed[idx]>=rt.load_flow_budget[idx] ||
       rt.load_flow_budget[idx]-rt.load_flow_completed[idx]!=1 ||
       rt.load_request_receipt_count[idx]!=rt.load_flow_budget[idx] ||
       rt.external_key_count[idx]!=rt.load_flow_completed[idx] ||
       rt.external_completed_count[idx]!=rt.load_flow_completed[idx] ||
       rt.external_diagnostic_invalid[idx]) return 0;
    if(sample_seq!=memblock_sync_pkg::peek_current_dut_global_sample() ||
       !memblock_sync_pkg::normal_wait_freeze_current() ||
       !memblock_sync_pkg::vector_lane_capture_current(sample_seq) ||
       !memblock_sync_pkg::vector_capacity_is_full() ||
       memblock_sync_pkg::vector_capacity_sample!=memblock_sync_pkg::vector_external_capture_sample ||
       data.is_global_stop_requested() || data.is_global_stop_prepare_requested() ||
       data.flush_in_progress || data.active_redirect.valid || data.has_pending_redirect_drive() ||
       data.vector_protected_rob.num()!=0 || data.vector_protected_sq.num()!=0 ||
       data.redirect_deleted_owner_window_active ||
       data.vector_external_provider==null || !data.vector_external_provider.healthy(sample_seq)) return 0;
    tr=data.get_main_transaction(rt.uid);
    if(tr==null || tr.vec_table==null || tr.vec_table.uop.size()!=rt.data_uop_num) return 0;
    binding=rt.load_flow_allocation[idx];allocation=binding.allocation;
    if(!binding.valid || binding.uid!=rt.uid || binding.dynamic_epoch!=rt.dynamic_epoch ||
       !allocation.allocation || allocation.slot>=16 || allocation.uop_idx!=idx ||
       allocation.rob_flag!=rt.rob_key.flag || allocation.rob_value!=rt.rob_key.value ||
       allocation.pdest!=tr.vec_table.uop[idx].pdest ||
       allocation.flow_budget!=rt.load_flow_budget[idx] ||
       allocation.observation_version!=memblock_sync_pkg::vector_flow_observation_version ||
       allocation.sample_flush_epoch!=rt.activation_flush_epoch ||
       allocation.allocation_sample<rt.uop[idx].last_fire_sample_seq ||
       memblock_sync_pkg::vector_diag_merge_revoked[allocation.slot]) return 0;
    merge=memblock_sync_pkg::vector_merge_validity[allocation.slot];
    if(!merge.valid || merge.rob_flag!=allocation.rob_flag || merge.rob_value!=allocation.rob_value ||
       merge.uop_idx!=idx || merge.pdest!=allocation.pdest || merge.generation!=allocation.generation ||
       merge.allocation_sample!=allocation.allocation_sample) return 0;
    rejected=memblock_sync_pkg::vector_capacity_reject[allocation.slot];
    if(!rejected.valid || !rejected.is_fof ||
       rejected.raw_version!=allocation.observation_version ||
       rejected.raw_version!=memblock_sync_pkg::vector_flow_observation_version ||
       rejected.slot!=allocation.slot || rejected.generation!=allocation.generation ||
       rejected.allocation_sample!=allocation.allocation_sample ||
       rejected.rob_flag!=allocation.rob_flag || rejected.rob_value!=allocation.rob_value ||
       rejected.uop_idx!=idx || rejected.pdest!=allocation.pdest ||
       rejected.flush_epoch!=allocation.sample_flush_epoch ||
       rejected.sample_seq!=memblock_sync_pkg::vector_capacity_sample ||
       rejected.reject_sample<=allocation.allocation_sample ||
       rejected.reject_sample>rejected.sample_seq || rejected.mask==0) return 0;
    key_raw='{default:'0};key_raw.uop_idx=7'(idx);
    key_raw.elem_idx=rejected.elem;key_raw.elem_inside=rejected.inside_idx;
    request_key=rt.load_request_key(key_raw);
    if(!rt.load_request_receipts.exists(request_key)) return 0;
    receipt=rt.load_request_receipts[request_key];
    if(!receipt.request_receipt || receipt.allocation || receipt.external_miss || receipt.from_mab ||
       receipt.invalid_observation || receipt.invalid_allocation ||
       receipt.slot!=allocation.slot || receipt.generation!=allocation.generation ||
       receipt.allocation_sample!=allocation.allocation_sample ||
       receipt.rob_flag!=allocation.rob_flag || receipt.rob_value!=allocation.rob_value ||
       receipt.uop_idx!=idx || receipt.pdest!=allocation.pdest ||
       receipt.observation_version!=allocation.observation_version ||
       receipt.sample_flush_epoch!=allocation.sample_flush_epoch ||
       receipt.sample_seq<=allocation.allocation_sample || receipt.sample_seq>=rejected.reject_sample ||
       receipt.sample_seq<rt.uop[idx].last_fire_sample_seq ||
       receipt.elem_idx!=rejected.elem || receipt.elem_inside!=rejected.inside_idx ||
       receipt.vaddr!=rejected.vaddr || receipt.mask!=rejected.mask ||
       receipt.reg_offset!=rejected.offset || receipt.aligned_type!=rejected.aligned_type) return 0;
    logical_key=$sformatf("%0d:%0h:%0h:%0h:%0h:%0h",receipt.uop_idx,receipt.vaddr,
        receipt.elem_idx,receipt.elem_inside,receipt.mask,receipt.reg_offset);
    if(rt.external_dependencies.exists(logical_key)) return 0;
    completion_key=$sformatf("%0d:%0h:%0h:%0h:%0h:%0h:%0h",receipt.uop_idx,receipt.vaddr,
        receipt.elem_idx,receipt.elem_inside,receipt.mask,receipt.reg_offset,receipt.aligned_type);
    if(rt.completed_load_flow_keys.exists(completion_key)) return 0;
    return capacity_external_witness_ready(rejected.paddr,rejected.raw_version,rejected.sample_seq,sample_seq);
endfunction
// 抽象职责：证明普通向量load当前head的唯一未完成flow因16项MSHR满而在S2容量重试。
// 只读核验reject/receipt/Merge/MSHR/A/provider/window及MAB隔离；不清龄、不完成、不释放资源。
function bit memblock_vector_dispatch_xaction::normal_capacity_external_wait(
    input memblock_vector_runtime rt,
    input int unsigned idx,
    input longint unsigned sample_seq,input bit mixed=0);
    main_control_transaction tr;
    memblock_vec_load_allocation_binding_t binding;
    memblock_sync_pkg::dispatch_raw_vec_flow_t allocation,receipt,key_raw;
    memblock_sync_pkg::vector_merge_validity_t merge;
    memblock_sync_pkg::vector_capacity_reject_t rejected;
    memblock_sync_pkg::vector_mab_owner_t mab_owner;
    memblock_sync_pkg::vector_mab_blocked_request_t mab_blocked;
    string request_key,logical_key,completion_key,dep_key;
    memblock_sync_pkg::dispatch_raw_vec_flow_t queued_miss,queued_receipt;
    memblock_vec_access_t access;
    bit [63:0] addr;
    int unsigned pos;
    if(rt==null || rt.is_ordered || rt.is_fof || rt.is_store || rt.canceled ||
       rt.fault_count!=0 || rt.replay_pending_count!=0 || rt.data_uop_num==0 ||
       rt.data_uop_num>8 || idx>=rt.data_uop_num || rt.uop.size()!=rt.data_uop_num ||
       rt.load_flow_budget.size()!=rt.data_uop_num ||
       rt.load_flow_budget_valid.size()!=rt.data_uop_num ||
       rt.load_flow_completed.size()!=rt.data_uop_num ||
       rt.external_key_count.size()!=rt.data_uop_num ||
       rt.external_completed_count.size()!=rt.data_uop_num ||
       rt.external_diagnostic_invalid.size()!=rt.data_uop_num ||
       rt.load_flow_allocation.size()!=rt.data_uop_num ||
       rt.load_request_receipt_count.size()!=rt.data_uop_num ||
       rt.load_request_receipts.num()>31*rt.data_uop_num ||
       rt.external_dependencies.num()>31*rt.data_uop_num ||
       rt.completed_load_flow_keys.num()>31*rt.data_uop_num) return 0;
    if(!rt.uop[idx].range_confirmed || !rt.uop[idx].initial_routed ||
       rt.uop[idx].fire_count==0 || rt.uop[idx].issue_pending || rt.uop[idx].send_reserved ||
       rt.uop[idx].written_back || rt.uop[idx].terminal || rt.uop[idx].fault ||
       rt.uop[idx].canceled || rt.uop[idx].replay_pending) return 0;
    if(!rt.load_flow_budget_valid[idx] || rt.load_flow_budget[idx]==0 ||
       rt.load_flow_budget[idx]>31 || rt.load_flow_completed[idx]>=rt.load_flow_budget[idx] ||
       rt.load_flow_budget[idx]-rt.load_flow_completed[idx]!=(mixed ? 2 : 1) ||
       rt.load_request_receipt_count[idx]!=rt.load_flow_budget[idx] ||
       rt.external_key_count[idx]!=rt.load_flow_completed[idx]+(mixed ? 1 : 0) ||
       rt.external_completed_count[idx]!=rt.load_flow_completed[idx] ||
       rt.external_diagnostic_invalid[idx]) return 0;
    if(sample_seq!=memblock_sync_pkg::peek_current_dut_global_sample() ||
       !memblock_sync_pkg::normal_wait_freeze_current() ||
       !memblock_sync_pkg::vector_lane_capture_current(sample_seq) ||
       !memblock_sync_pkg::vector_capacity_is_full() ||
       memblock_sync_pkg::vector_capacity_sample!=memblock_sync_pkg::vector_external_capture_sample ||
       data.is_global_stop_requested() || data.is_global_stop_prepare_requested() ||
       data.flush_in_progress || data.active_redirect.valid || data.has_pending_redirect_drive() ||
       data.vector_protected_rob.num()!=0 || data.vector_protected_sq.num()!=0 ||
       data.redirect_deleted_owner_window_active ||
       data.vector_external_provider==null || !data.vector_external_provider.healthy(sample_seq)) return 0;
    tr=data.get_main_transaction(rt.uid);
    if(tr==null || tr.vec_table==null || tr.vec_table.uop.size()!=rt.data_uop_num ||
       tr.op_class!=MEMBLOCK_OP_CLASS_V_LOAD) return 0;
    binding=rt.load_flow_allocation[idx];allocation=binding.allocation;
    if(!binding.valid || binding.uid!=rt.uid || binding.dynamic_epoch!=rt.dynamic_epoch ||
       !allocation.allocation || allocation.invalid_observation || allocation.invalid_allocation ||
       allocation.slot>=16 || allocation.uop_idx!=idx ||
       allocation.rob_flag!=rt.rob_key.flag || allocation.rob_value!=rt.rob_key.value ||
       allocation.pdest!=tr.vec_table.uop[idx].pdest ||
       allocation.flow_budget!=rt.load_flow_budget[idx] ||
       allocation.observation_version!=memblock_sync_pkg::vector_flow_observation_version ||
       allocation.sample_flush_epoch!=rt.activation_flush_epoch ||
       allocation.allocation_sample<rt.uop[idx].last_fire_sample_seq ||
       memblock_sync_pkg::vector_diag_merge_revoked[allocation.slot]) return 0;
    // 普通容量证明不得绕过同一allocation/ROB/uop的活跃MAB等待；blocked-request需按waiter或holder双向匹配。
    mab_owner=memblock_sync_pkg::vector_mab.owner;
    if(mab_owner.valid &&
       (memblock_sync_pkg::vector_mab.valid || memblock_sync_pkg::vector_mab_binding.valid) &&
       mab_owner.merge_generation==allocation.generation &&
       mab_owner.allocation_sample==allocation.allocation_sample &&
       (mab_owner.slot==allocation.slot ||
        (mab_owner.rob_flag==allocation.rob_flag && mab_owner.rob_value==allocation.rob_value &&
         mab_owner.uop_idx==idx && mab_owner.pdest==allocation.pdest))) return 0;
    for(int unsigned mab_slot=0;mab_slot<16;mab_slot++) begin
        mab_blocked=memblock_sync_pkg::vector_mab_blocked_request[mab_slot];
        if(!mab_blocked.valid) continue;
        if(mab_blocked.waiter.valid &&
           mab_blocked.waiter.slot==allocation.slot &&
           mab_blocked.waiter.rob_flag==allocation.rob_flag &&
           mab_blocked.waiter.rob_value==allocation.rob_value &&
           mab_blocked.waiter.uop_idx==idx &&
           mab_blocked.waiter.pdest==allocation.pdest &&
           mab_blocked.waiter.merge_generation==allocation.generation &&
           mab_blocked.waiter.allocation_sample==allocation.allocation_sample) return 0;
        if(mab_blocked.holder.valid &&
           mab_blocked.holder.slot==allocation.slot &&
           mab_blocked.holder.rob_flag==allocation.rob_flag &&
           mab_blocked.holder.rob_value==allocation.rob_value &&
           mab_blocked.holder.uop_idx==idx &&
           mab_blocked.holder.pdest==allocation.pdest &&
           mab_blocked.holder.merge_generation==allocation.generation &&
           mab_blocked.holder.allocation_sample==allocation.allocation_sample) return 0;
    end
    merge=memblock_sync_pkg::vector_merge_validity[allocation.slot];
    if(!merge.valid || merge.rob_flag!=allocation.rob_flag || merge.rob_value!=allocation.rob_value ||
       merge.uop_idx!=idx || merge.pdest!=allocation.pdest || merge.generation!=allocation.generation ||
       merge.allocation_sample!=allocation.allocation_sample) return 0;
    rejected=memblock_sync_pkg::vector_capacity_reject[allocation.slot];
    if(!rejected.valid || rejected.is_fof ||
       rejected.raw_version!=allocation.observation_version ||
       rejected.raw_version!=memblock_sync_pkg::vector_flow_observation_version ||
       rejected.slot!=allocation.slot || rejected.generation!=allocation.generation ||
       rejected.allocation_sample!=allocation.allocation_sample ||
       rejected.rob_flag!=allocation.rob_flag || rejected.rob_value!=allocation.rob_value ||
       rejected.uop_idx!=idx || rejected.pdest!=allocation.pdest ||
       rejected.flush_epoch!=allocation.sample_flush_epoch ||
       rejected.sample_seq!=memblock_sync_pkg::vector_capacity_sample ||
       rejected.reject_sample<=allocation.allocation_sample ||
       rejected.reject_sample>rejected.sample_seq || rejected.mask==0) return 0;
    key_raw='{default:'0};key_raw.uop_idx=7'(idx);
    key_raw.elem_idx=rejected.elem;key_raw.elem_inside=rejected.inside_idx;
    request_key=rt.load_request_key(key_raw);
    if(!rt.load_request_receipts.exists(request_key)) return 0;
    receipt=rt.load_request_receipts[request_key];
    if(!receipt.request_receipt || receipt.allocation || receipt.external_miss || receipt.from_mab ||
       receipt.invalid_observation || receipt.invalid_allocation ||
       receipt.slot!=allocation.slot || receipt.generation!=allocation.generation ||
       receipt.allocation_sample!=allocation.allocation_sample ||
       receipt.rob_flag!=allocation.rob_flag || receipt.rob_value!=allocation.rob_value ||
       receipt.uop_idx!=idx || receipt.pdest!=allocation.pdest ||
       receipt.observation_version!=allocation.observation_version ||
       receipt.sample_flush_epoch!=allocation.sample_flush_epoch ||
       receipt.sample_seq<=allocation.allocation_sample || receipt.sample_seq>=rejected.reject_sample ||
       receipt.sample_seq<rt.uop[idx].last_fire_sample_seq ||
       receipt.elem_idx!=rejected.elem || receipt.elem_inside!=rejected.inside_idx ||
       receipt.vaddr!=rejected.vaddr || receipt.mask!=rejected.mask ||
       receipt.reg_offset!=rejected.offset || receipt.aligned_type!=rejected.aligned_type) return 0;
    logical_key=$sformatf("%0d:%0h:%0h:%0h:%0h:%0h",receipt.uop_idx,receipt.vaddr,
        receipt.elem_idx,receipt.elem_inside,receipt.mask,receipt.reg_offset);
    if(rt.external_dependencies.exists(logical_key)) return 0;
    completion_key=$sformatf("%0d:%0h:%0h:%0h:%0h:%0h:%0h",receipt.uop_idx,receipt.vaddr,
        receipt.elem_idx,receipt.elem_inside,receipt.mask,receipt.reg_offset,receipt.aligned_type);
    if(rt.completed_load_flow_keys.exists(completion_key)) return 0;
    // 唯一 DATA 的两个有效元素分别持有排队依赖和满载拒绝。只读，不建立绑定。
    if(mixed) begin
        if(!memblock_sync_pkg::vector_mixed_reject_live[allocation.slot] ||
           idx!=0 || rt.data_uop_num!=1 || rt.range_size!=2 || rt.load_flow_budget[idx]!=2 ||
           rt.load_flow_completed[idx]!=0 || rt.external_dependencies.num()!=1 ||
           rt.load_request_receipts.num()!=2 || rt.completed_load_flow_keys.num()!=0 ||
           tr.vec_table.static_cfg.v_mode!=MEMBLOCK_VEC_MODE_STRIDED ||
           tr.vec_table.static_cfg.v_form!=MEMBLOCK_VEC_FORM_NORMAL ||
           tr.vec_table.layout.data_uop_numLsElem!=2 || int'(rejected.elem)>1 ||
           rejected.inside_idx!=rejected.elem || allocation.sample_flush_epoch!=rt.activation_flush_epoch ||
           data.vector_external_provider.published_sample()!=sample_seq) return 0;
        for(pos=0;pos<2;pos++) begin
            if(!tr.vec_table.get_access(pos,1,access) || access.vuopIdx!=idx) return 0;
            addr=tr.src_0+64'(access.offset);
            if(int'(addr[3:0])+access.width_bytes>16 ||
               !normal_mab_wait_request_valid(rt,idx,pos,pos,addr,access.width_bytes,sample_seq)) return 0;
        end
        foreach(rt.external_dependencies[dep_key]) begin
            queued_miss=rt.external_dependencies[dep_key].miss;
            if(queued_miss.elem_idx>1 || queued_miss.elem_idx==rejected.elem ||
               queued_miss.elem_inside!=queued_miss.elem_idx || queued_miss.uop_idx!=idx ||
               queued_miss.from_mab || queued_miss.invalid_allocation || queued_miss.invalid_observation ||
               queued_miss.request_receipt || queued_miss.allocation || queued_miss.mshr_id>=16 ||
               queued_miss.sample_flush_epoch!=allocation.sample_flush_epoch ||
               queued_miss.miss_paddr[47:6]==rejected.paddr[47:6] ||
               memblock_sync_pkg::vector_diag_mshr_revoked[queued_miss.mshr_id]) return 0;
            request_key=rt.load_request_key(queued_miss);
            if(!rt.load_request_receipts.exists(request_key)) return 0;
            queued_receipt=rt.load_request_receipts[request_key];
            if(queued_receipt.vaddr!=queued_miss.vaddr || queued_receipt.mask!=queued_miss.mask ||
               queued_receipt.reg_offset!=queued_miss.reg_offset || queued_receipt.aligned_type!=queued_miss.aligned_type ||
               queued_receipt.sample_seq!=queued_miss.request_sample || queued_miss.request_sample>=queued_miss.sample_seq ||
               dep_key!=$sformatf("%0d:%0h:%0h:%0h:%0h:%0h",idx,queued_miss.vaddr,queued_miss.elem_idx,
                   queued_miss.elem_inside,queued_miss.mask,queued_miss.reg_offset) ||
               !ordered_dependency_queued(rt,idx,dep_key,sample_seq,1)) return 0;
        end
    end else foreach(rt.external_dependencies[dep_key]) begin
        if(!rt.external_dependencies[dep_key].completed &&
           rt.external_dependencies[dep_key].miss.uop_idx==idx) return 0;
    end
    return capacity_external_witness_ready(rejected.paddr,rejected.raw_version,rejected.sample_seq,sample_seq);
endfunction
// 仅核对当前 FOF DATA 的唯一真实回执。回执本身不产生进展。
function bit memblock_vector_dispatch_xaction::fof_sq_single_receipt(
    input memblock_vector_runtime rt,input int unsigned idx,
    input memblock_sync_pkg::dispatch_raw_vec_flow_t allocation,input longint unsigned sample_seq);
    memblock_sync_pkg::dispatch_raw_vec_flow_t receipt;
    bit found;
    if(rt.load_request_receipt_count[idx]!=1 || rt.external_key_count[idx]!=0 ||
       rt.load_request_receipts.num()>31*rt.data_uop_num) return 0;
    foreach(rt.external_dependencies[key])
        if(rt.external_dependencies[key].miss.uop_idx==idx) return 0;
    found=0;
    foreach(rt.load_request_receipts[key]) begin
        receipt=rt.load_request_receipts[key];
        if(receipt.uop_idx!=idx) continue;
        if(found || key!=rt.load_request_key(receipt) || !receipt.request_receipt ||
           receipt.allocation || receipt.invalid_observation || receipt.invalid_allocation ||
           receipt.external_miss || receipt.from_mab || !receipt.request_lane_valid ||
           receipt.mask==0 || receipt.flow_budget!=1 || receipt.slot!=allocation.slot ||
           receipt.generation!=allocation.generation || receipt.allocation_sample!=allocation.allocation_sample ||
           receipt.rob_flag!=allocation.rob_flag || receipt.rob_value!=allocation.rob_value ||
           receipt.pdest!=allocation.pdest || receipt.sample_flush_epoch!=allocation.sample_flush_epoch ||
           receipt.observation_version!=allocation.observation_version ||
           receipt.sample_seq<=allocation.allocation_sample || receipt.sample_seq>sample_seq) return 0;
        found=1;
    end
    return found;
endfunction

// 核对唯一 FOF 所有者、尾操作和顺序约束，返回物理头对应的未完成 DATA。
function bit memblock_vector_dispatch_xaction::decode_fof_oldest_data(input bit use_lq_owner,
    output memblock_uid_t uid,output int unsigned idx);
    memblock_vector_runtime rt;
    status_transaction status;
    memblock_lq_key_t head;
    memblock_lq_map_key_t owner_key;
    bit [MEMBLOCK_DUT_MAX_LS_ELEM-1:0] full_release_mask;
    longint unsigned sample_seq;
    bit found;
    if(!normal_wait_target_uid(use_lq_owner,uid)) return 0;
    sample_seq=memblock_sync_pkg::peek_current_dut_global_sample();
    if(!data.vector_runtime_is_live(uid) || data.flush_in_progress || data.active_redirect.valid ||
       data.has_pending_redirect_drive() || data.vector_protected_rob.num()!=0 ||
       data.vector_protected_sq.num()!=0 || data.redirect_deleted_owner_window_active ||
       data.vector_external_provider==null || !data.vector_external_provider.healthy(sample_seq) ||
       !memblock_sync_pkg::vector_lane_capture_current(sample_seq) ||
       scheduler==null || scheduler.lsq==null) return 0;
    rt=data.vec_runtime_table[uid];status=data.get_status(uid);
    if(use_lq_owner) begin
        if(data.is_global_stop_prepare_requested() || data.is_global_stop_requested() ||
           !memblock_sync_pkg::normal_wait_freeze_current()) return 0;
        if(rt.data_uop_num==0 || rt.data_uop_num>8 ||
           rt.uop.size()!=rt.data_uop_num ||
           rt.load_flow_budget.size()!=rt.data_uop_num ||
           rt.load_flow_budget_valid.size()!=rt.data_uop_num ||
           rt.load_flow_completed.size()!=rt.data_uop_num ||
           rt.external_key_count.size()!=rt.data_uop_num ||
           rt.external_completed_count.size()!=rt.data_uop_num ||
           rt.external_diagnostic_invalid.size()!=rt.data_uop_num ||
           rt.load_flow_allocation.size()!=rt.data_uop_num ||
           uid>=data.main_table_by_uid.size() || data.main_table_by_uid[uid]==null ||
           data.main_table_by_uid[uid].vec_table==null ||
           data.main_table_by_uid[uid].vec_table.uop.size()!=rt.data_uop_num) return 0;
    end
    if(!rt.is_fof || rt.is_store || rt.canceled || rt.fault_count!=0 || rt.replay_pending_count!=0 ||
       rt.data_uop_num==0 || rt.data_uop_num>8 || rt.range_size==0 ||
       rt.range_size>MEMBLOCK_DUT_MAX_LS_ELEM || !rt.initial_route_done ||
       rt.enqueued_count!=rt.data_uop_num || rt.routed_count!=rt.data_uop_num ||
       status.rob_commit || status.redirect_pending || status.flushed || status.issue_killed ||
       !status.active || status.exception_pending || status.fault || status.replay_pending ||
       !data.vector_fof_owner_valid || data.vector_fof_uid!=uid ||
       data.vector_fof_epoch!=rt.dynamic_epoch || data.vector_fof_reservation_valid ||
       !rt.fof_tail_prepared || rt.fof_tail_pending || rt.fof_tail_reserved || rt.fof_tail_issued ||
       rt.fof_tail_written_back || rt.fof_tail_canceled || rt.fof_tail_fire_seen ||
       rt.fof_tail_order_key_valid) return 0;
    head=scheduler.lsq.lq_deq_ptr;
    if(use_lq_owner && head.value>=MEMBLOCK_LQ_SIZE) return 0;
    owner_key=rob_order_util::lq_to_map_key(head);
    full_release_mask='0;
    for(int unsigned i=0;i<rt.range_size;i++) full_release_mask[i]=1;
    found=0;idx=0;
    for(int unsigned i=0;i<rt.data_uop_num;i++) begin
        if(use_lq_owner && rt.uop[i].lq_start.value>=MEMBLOCK_LQ_SIZE) return 0;
        if(!rt.uop[i].range_confirmed || !rt.uop[i].initial_routed || rt.uop[i].canceled ||
           rt.uop[i].fault || rt.uop[i].replay_pending) return 0;
        if(!found && rt.uop[i].written_back) begin
            if(!rt.uop[i].success || rt.uop[i].fire_count==0 || rt.uop[i].issue_pending ||
               rt.uop[i].send_reserved || !rt.uop[i].fof_merge_seen ||
               (rt.uop[i].released_mask & full_release_mask)!=full_release_mask) return 0;
            continue;
        end
        if(!found) begin
            if(rt.uop[i].fire_count==0 || rt.uop[i].issue_pending || rt.uop[i].send_reserved ||
               rt.uop[i].terminal || rt.uop[i].released_mask!=0 || rt.uop[i].fof_merge_seen ||
               !data.vector_fof_lq_ready(uid,i,head,1) ||
               !data.vec_range_owner_by_lq.exists(owner_key) ||
               data.vec_range_owner_by_lq[owner_key].uid!=uid ||
               data.vec_range_owner_by_lq[owner_key].dynamic_epoch!=rt.dynamic_epoch ||
               data.vec_range_owner_by_lq[owner_key].vuopIdx!=i) return 0;
            idx=i;found=1;
        end else begin
            if(rt.uop[i].fire_count!=0 || !rt.uop[i].issue_pending || rt.uop[i].send_reserved ||
               rt.uop[i].terminal || rt.uop[i].written_back || rt.uop[i].released_mask!=0 ||
               data.vector_fof_lq_ready(uid,i,head,1)) return 0;
        end
    end
    if(rt.load_flow_budget.size()!=rt.data_uop_num || rt.load_flow_budget_valid.size()!=rt.data_uop_num ||
       rt.load_flow_completed.size()!=rt.data_uop_num || rt.external_key_count.size()!=rt.data_uop_num ||
       rt.external_completed_count.size()!=rt.data_uop_num || rt.external_diagnostic_invalid.size()!=rt.data_uop_num ||
       rt.load_flow_allocation.size()!=rt.data_uop_num || rt.load_request_receipt_count.size()!=rt.data_uop_num) return 0;
    if(!found || !rt.load_flow_budget_valid[idx] || rt.load_flow_budget[idx]==0 ||
       rt.load_flow_budget[idx]>31 || rt.external_diagnostic_invalid[idx] ||
       rt.load_flow_completed[idx]>=rt.load_flow_budget[idx] ||
       rt.external_completed_count[idx]!=rt.load_flow_completed[idx] ||
       rt.external_dependencies.num()>31*rt.data_uop_num) return 0;
    return 1;
endfunction

// 仅对已经核对顺序资格的 FOF 头验证外部等待。
function bit memblock_vector_dispatch_xaction::fof_oldest_external_wait_expected(input bit use_lq_owner=0);
    memblock_uid_t uid;
    memblock_vector_runtime rt;
    memblock_vector_external_dependency_t dependency;
    int unsigned idx,checked;
    longint unsigned sample_seq;
    if(!decode_fof_oldest_data(use_lq_owner,uid,idx)) return 0;
    rt=data.vec_runtime_table[uid];
    sample_seq=memblock_sync_pkg::peek_current_dut_global_sample();
    if(rt.external_key_count[idx]==rt.load_flow_budget[idx]) begin
        checked=0;
        foreach(rt.external_dependencies[key]) begin
            dependency=rt.external_dependencies[key];
            if(dependency.completed || dependency.miss.uop_idx!=idx) continue;
            if(!ordered_dependency_queued(rt,idx,key,sample_seq)) return 0;
            checked++;
        end
        return checked>0 && checked==rt.load_flow_budget[idx]-rt.load_flow_completed[idx];
    end
    if(rt.external_key_count[idx]==rt.load_flow_completed[idx])
        return fof_capacity_external_wait(rt,idx,sample_seq);
    return 0;
endfunction

// 抽象职责：证明最老普通load的剩余执行全在等真实响应，后继WB仅等LQ顺序释放。
// 最多8 DATA、8×F归属和31×DATA依赖；不扫描主表，不完成或释放任何执行工作。
function bit memblock_vector_dispatch_xaction::normal_lq_head_external_wait_expected(input bit use_lq_owner=0,input bit pre_a_only=0,input bit mixed=0);
    memblock_uid_t uid;
    memblock_vector_runtime rt;
    status_transaction status;
    memblock_lq_key_t head,entry;
    memblock_lq_map_key_t owner_key;
    memblock_vector_external_dependency_t dependency;
    bit [MEMBLOCK_DUT_MAX_LS_ELEM-1:0] full_release_mask;
    longint unsigned sample_seq;
    int unsigned head_idx,idx,remaining,checked[8],capacity_idx;
    bit head_capacity_wait,seen_pre_a;
    memblock_sync_pkg::dispatch_raw_vec_flow_t first_miss;
    // 仅在同一整寄存器读横跨两条缓存线时使用。每拍重新取证，不继承上拍的等待许可。
    memblock_sync_pkg::dispatch_raw_vec_flow_t by_data[8],part,leader;
    main_control_transaction whole_tr;
    bit multiple_sources;
    bit [7:0] data_seen;
    bit [15:0] slots_seen;
    seen_pre_a=0;multiple_sources=0;data_seen='0;slots_seen='0;
    if(mixed && (!use_lq_owner || pre_a_only)) return 0;
    if(pre_a_only && (!use_lq_owner ||
       memblock_sync_pkg::vector_pre_a_hardware.internal_valid!==1'b1)) return 0;
    if(!normal_wait_target_uid(use_lq_owner,uid)) return 0;
    sample_seq=memblock_sync_pkg::peek_current_dut_global_sample();
    if(!memblock_sync_pkg::normal_wait_freeze_current() || !data.vector_runtime_is_live(uid) ||
       data.is_global_stop_prepare_requested() || data.is_global_stop_requested() ||
       data.flush_in_progress || data.active_redirect.valid || data.has_pending_redirect_drive() ||
       data.vector_protected_rob.num()!=0 || data.vector_protected_sq.num()!=0 ||
       data.redirect_deleted_owner_window_active || data.vector_external_provider==null ||
       !data.vector_external_provider.healthy(sample_seq) ||
       !memblock_sync_pkg::vector_lane_capture_current(sample_seq) ||
       scheduler==null || scheduler.lsq==null) return 0;
    rt=data.vec_runtime_table[uid];status=data.get_status(uid);
    if(rt.is_ordered || rt.is_fof || rt.is_store || rt.canceled || rt.fault_count!=0 ||
       rt.replay_pending_count!=0 || rt.data_uop_num==0 || rt.data_uop_num>8 || rt.range_size==0 ||
       rt.range_size>MEMBLOCK_DUT_MAX_LS_ELEM || !rt.initial_route_done ||
       rt.enqueued_count!=rt.data_uop_num || rt.routed_count!=rt.data_uop_num ||
       !status.active || status.rob_commit || status.redirect_pending || status.flushed ||
       status.issue_killed || status.exception_pending || status.fault || status.replay_pending ||
       data.get_main_transaction(uid).op_class!=MEMBLOCK_OP_CLASS_V_LOAD) return 0;
    head=scheduler.lsq.lq_deq_ptr;owner_key=rob_order_util::lq_to_map_key(head);
    if(!data.vec_range_owner_by_lq.exists(owner_key) ||
       data.vec_range_owner_by_lq[owner_key].uid!=uid ||
       data.vec_range_owner_by_lq[owner_key].dynamic_epoch!=rt.dynamic_epoch) return 0;
    head_idx=data.vec_range_owner_by_lq[owner_key].vuopIdx;
    if(head_idx>=rt.data_uop_num || rt.uop[head_idx].lq_start!=head ||
       rt.uop[head_idx].written_back) return 0;
    full_release_mask='0;remaining=0;head_capacity_wait=0;capacity_idx=0;
    for(int unsigned i=0;i<rt.range_size;i++) full_release_mask[i]=1;
    for(int unsigned i=0;i<8;i++) checked[i]=0;
    for(int unsigned i=0;i<rt.data_uop_num;i++) begin
        if(!rt.uop[i].range_confirmed || !rt.uop[i].initial_routed || rt.uop[i].fire_count==0 ||
           rt.uop[i].issue_pending || rt.uop[i].send_reserved || rt.uop[i].canceled ||
           rt.uop[i].fault || rt.uop[i].replay_pending ||
           rt.uop[i].lq_start!=scheduler.lsq.advance_lq_key(rt.uop[0].lq_start,i*rt.range_size)) return 0;
        if(i<head_idx) begin
            if(!rt.uop[i].written_back || !rt.uop[i].success ||
               rt.uop[i].released_mask!=full_release_mask) return 0;
            continue;
        end
        if(rt.uop[i].released_mask!=0) return 0;
        for(int unsigned offset=0;offset<rt.range_size;offset++) begin
            entry=scheduler.lsq.advance_lq_key(rt.uop[i].lq_start,offset);
            owner_key=rob_order_util::lq_to_map_key(entry);
            if(!data.vec_range_owner_by_lq.exists(owner_key) ||
               data.vec_range_owner_by_lq[owner_key].uid!=uid ||
               data.vec_range_owner_by_lq[owner_key].dynamic_epoch!=rt.dynamic_epoch ||
               data.vec_range_owner_by_lq[owner_key].vuopIdx!=i) return 0;
        end
        if(rt.uop[i].written_back) begin
            if(!rt.uop[i].success) return 0;
            continue;
        end
        if(rt.uop[i].terminal || !rt.load_flow_budget_valid[i] || rt.load_flow_budget[i]==0 ||
           rt.load_flow_budget[i]>31 || rt.external_diagnostic_invalid[i] ||
           rt.load_flow_completed[i]>=rt.load_flow_budget[i] ||
           rt.external_completed_count[i]!=rt.load_flow_completed[i]) return 0;
        if(mixed) begin
            if(i!=head_idx || rt.data_uop_num!=1) return 0;
            return normal_capacity_external_wait(rt,i,sample_seq,1);
        end
        if(i==head_idx && rt.external_key_count[i]==rt.load_flow_completed[i] &&
           rt.load_flow_budget[i]-rt.load_flow_completed[i]==1 &&
           normal_capacity_external_wait(rt,i,sample_seq)) begin
            head_capacity_wait=1;capacity_idx=i;
        end else begin
            if(rt.external_key_count[i]!=rt.load_flow_budget[i]) return 0;
            remaining+=rt.load_flow_budget[i]-rt.load_flow_completed[i];
        end
    end
    if((remaining==0 && !head_capacity_wait) || rt.external_dependencies.num()>31*rt.data_uop_num) return 0;
    if(pre_a_only && (head_capacity_wait || remaining==0)) return 0;
    foreach(rt.external_dependencies[key]) begin
        dependency=rt.external_dependencies[key];
        if(dependency.completed) continue;
        idx=dependency.miss.uop_idx;
        if(idx>=rt.data_uop_num) return 0;
        if(head_capacity_wait && idx==capacity_idx) return 0;
        if(rt.uop[idx].written_back) begin
            if(pre_a_only) return 0;
            continue;
        end
        if(dependency.miss.slot>=16 || dependency.miss.mshr_id>=16 ||
           memblock_sync_pkg::vector_diag_merge_revoked[dependency.miss.slot] ||
           memblock_sync_pkg::vector_diag_mshr_revoked[dependency.miss.mshr_id]) return 0;
        // 单独核验全部未结成员，不能混用已排队响应，也不建立新绑定。
        if(pre_a_only) begin
            if(!ordered_dependency_pre_a_wait(rt,idx,key,sample_seq)) return 0;
            if(seen_pre_a) begin
                if(first_miss.mshr_id!=dependency.miss.mshr_id) multiple_sources=1;
                else if(first_miss.mshr_generation!=dependency.miss.mshr_generation ||
                        first_miss.mshr_allocation_sample!=dependency.miss.mshr_allocation_sample ||
                        first_miss.miss_paddr[47:6]!=dependency.miss.miss_paddr[47:6]) return 0;
            end else first_miss=dependency.miss;
            by_data[idx]=dependency.miss;
            data_seen[idx]=1;
            seen_pre_a=1;
        end else if(!ordered_dependency_queued(rt,idx,key,sample_seq)) return 0;
        checked[idx]++;
    end
    for(int unsigned i=head_idx;i<rt.data_uop_num;i++)
        if(!rt.uop[i].written_back && (!head_capacity_wait || i!=capacity_idx) &&
           checked[i]!=rt.load_flow_budget[i]-rt.load_flow_completed[i]) return 0;
    if(pre_a_only && multiple_sources) begin
        // 上面逐键核验了真实请求、未绑定 MISS、当前 MSHR、连续两拍同一外部 A
        // 及有界响应排期。额外要求 8 个不同 DATA 各有且仅有一个完整的 16B 请求。
        whole_tr=data.get_main_transaction(uid);
        if(whole_tr.vec_table==null || rt.data_uop_num!=8 || head_idx!=0 ||
           whole_tr.vec_table.static_cfg.v_form!=MEMBLOCK_VEC_FORM_WHOLE_REGISTER ||
           whole_tr.vec_table.static_cfg.v_mode!=MEMBLOCK_VEC_MODE_UNIT_STRIDE ||
           whole_tr.vec_table.static_cfg.nf!=7 || whole_tr.vec_table.static_cfg.veew!=0 ||
           whole_tr.src_0[5:0]!=0 || whole_tr.src_0[11:0]>12'hf80 ||
           remaining!=8 || data_seen!=8'hff || rt.external_dependencies.num()!=8 ||
           rt.load_request_receipts.num()!=8 || by_data[0].miss_paddr[5:0]!=0 ||
           by_data[0].mshr_id==by_data[4].mshr_id) return 0;
        for(int unsigned j=0;j<8;j++) begin
            part=by_data[j];leader=by_data[j<4 ? 0 : 4];
            if(checked[j]!=1 || rt.load_flow_budget[j]!=1 || rt.load_flow_completed[j]!=0 ||
               part.slot>=16 || slots_seen[part.slot] || part.uop_idx!=j || part.flow_budget!=1 ||
               part.mask!=16'hffff || part.aligned_type!=4 || part.elem_idx!=16*j ||
               part.elem_inside!=0 || part.reg_offset!=0 || part.vaddr!=whole_tr.src_0+16*j ||
               part.miss_paddr!=by_data[0].miss_paddr+16*j ||
               part.mshr_id!=leader.mshr_id || part.mshr_generation!=leader.mshr_generation ||
               part.mshr_allocation_sample!=leader.mshr_allocation_sample) return 0;
            slots_seen[part.slot]=1;
        end
        if(!whole_two_line_wait_reported) begin
            whole_two_line_wait_reported=1;
            `uvm_info("VEC_WHOLE_TWO_LINE_WAIT",$sformatf("head_uid=%0d epoch=%0d sources=%0d/%0d sample=%0d",
                uid,rt.dynamic_epoch,by_data[0].mshr_id,by_data[4].mshr_id,sample_seq),UVM_NONE)
        end
    end
    return !pre_a_only || seen_pre_a;
endfunction

// 全成员都已真实进入RTL，当前LQ head仅等精确外部响应；后继pre-A不获独立豁免。
// 固定8 DATA及31×8访问键；只允许head首次封存响应，不完成/释放/重发任何工作。
function bit memblock_vector_dispatch_xaction::normal_head_member_external_wait_expected(input bit use_lq_owner=0);
    memblock_uid_t uid;
    memblock_vector_runtime rt;
    main_control_transaction tr;
    status_transaction status;
    memblock_lq_key_t head,entry;
    memblock_lq_map_key_t owner_key;
    memblock_vector_external_dependency_t dependency;
    memblock_vec_load_allocation_binding_t binding;
    memblock_sync_pkg::dispatch_raw_vec_flow_t allocation;
    memblock_sync_pkg::vector_merge_validity_t merge;
    bit [MEMBLOCK_DUT_MAX_LS_ELEM-1:0] full_release_mask;
    longint unsigned sample_seq;
    int unsigned head_idx,idx,checked,keys_seen[8],completed_seen[8],capacity_idx;
    bit head_capacity_wait;
    if(!normal_wait_target_uid(use_lq_owner,uid)) return 0;
    sample_seq=memblock_sync_pkg::peek_current_dut_global_sample();
    if(!memblock_sync_pkg::normal_wait_freeze_current() || !data.vector_runtime_is_live(uid) ||
       data.is_global_stop_prepare_requested() || data.is_global_stop_requested() ||
       data.flush_in_progress || data.active_redirect.valid || data.has_pending_redirect_drive() ||
       data.vector_protected_rob.num()!=0 || data.vector_protected_sq.num()!=0 ||
       data.redirect_deleted_owner_window_active || data.vector_external_provider==null ||
       !data.vector_external_provider.healthy(sample_seq) ||
       !memblock_sync_pkg::vector_lane_capture_current(sample_seq) ||
       scheduler==null || scheduler.lsq==null) return 0;
    rt=data.vec_runtime_table[uid];status=data.get_status(uid);tr=data.get_main_transaction(uid);
    if(rt.is_ordered || rt.is_fof || rt.is_store || rt.canceled || rt.fault_count!=0 ||
       rt.replay_pending_count!=0 || rt.data_uop_num==0 || rt.data_uop_num>8 || rt.range_size==0 ||
       rt.range_size>MEMBLOCK_DUT_MAX_LS_ELEM || !rt.initial_route_done ||
       rt.enqueued_count!=rt.data_uop_num || rt.routed_count!=rt.data_uop_num ||
       !status.active || status.rob_commit || status.redirect_pending || status.flushed ||
       status.issue_killed || status.exception_pending || status.fault || status.replay_pending ||
       tr.op_class!=MEMBLOCK_OP_CLASS_V_LOAD) return 0;
    head=scheduler.lsq.lq_deq_ptr;owner_key=rob_order_util::lq_to_map_key(head);
    if(!data.vec_range_owner_by_lq.exists(owner_key) ||
       data.vec_range_owner_by_lq[owner_key].uid!=uid ||
       data.vec_range_owner_by_lq[owner_key].dynamic_epoch!=rt.dynamic_epoch) return 0;
    head_idx=data.vec_range_owner_by_lq[owner_key].vuopIdx;
    if(head_idx>=rt.data_uop_num || rt.uop[head_idx].lq_start!=head ||
       rt.uop[head_idx].written_back) return 0;
    full_release_mask='0;checked=0;head_capacity_wait=0;capacity_idx=0;
    for(int unsigned i=0;i<rt.range_size;i++) full_release_mask[i]=1;
    for(int unsigned i=0;i<8;i++) begin keys_seen[i]=0;completed_seen[i]=0;end
    for(int unsigned i=0;i<rt.data_uop_num;i++) begin
        if(!rt.uop[i].range_confirmed || !rt.uop[i].initial_routed || rt.uop[i].fire_count==0 ||
           rt.uop[i].issue_pending || rt.uop[i].send_reserved || rt.uop[i].canceled ||
           rt.uop[i].fault || rt.uop[i].replay_pending ||
           rt.uop[i].lq_start!=scheduler.lsq.advance_lq_key(rt.uop[0].lq_start,i*rt.range_size)) return 0;
        if(i<head_idx) begin
            if(!rt.uop[i].written_back || !rt.uop[i].success ||
               rt.uop[i].released_mask!=full_release_mask) return 0;
            continue;
        end
        if(rt.uop[i].released_mask!=0) return 0;
        for(int unsigned offset=0;offset<rt.range_size;offset++) begin
            entry=scheduler.lsq.advance_lq_key(rt.uop[i].lq_start,offset);
            owner_key=rob_order_util::lq_to_map_key(entry);
            if(!data.vec_range_owner_by_lq.exists(owner_key) ||
               data.vec_range_owner_by_lq[owner_key].uid!=uid ||
               data.vec_range_owner_by_lq[owner_key].dynamic_epoch!=rt.dynamic_epoch ||
               data.vec_range_owner_by_lq[owner_key].vuopIdx!=i ||
               data.vec_range_owner_by_lq[owner_key].offset!=offset) return 0;
        end
        if(rt.uop[i].written_back) begin
            if(!rt.uop[i].success) return 0;
            continue;
        end
        if(rt.uop[i].terminal || !rt.load_flow_budget_valid[i] || rt.load_flow_budget[i]==0 ||
           rt.load_flow_budget[i]>31 || rt.external_diagnostic_invalid[i] ||
           rt.load_flow_completed[i]>=rt.load_flow_budget[i] ||
           rt.external_completed_count[i]!=rt.load_flow_completed[i]) return 0;
        if(i==head_idx && rt.external_key_count[i]==rt.load_flow_completed[i] &&
           rt.load_flow_budget[i]-rt.load_flow_completed[i]==1 &&
           normal_capacity_external_wait(rt,i,sample_seq)) begin
            head_capacity_wait=1;capacity_idx=i;
        end else if(rt.external_key_count[i]!=rt.load_flow_budget[i]) return 0;
        // 后继不要求A/QUEUED，但不能拿缺失、失代或伪造的ALLOC冒充已执行成员。
        binding=rt.load_flow_allocation[i];allocation=binding.allocation;
        if(!binding.valid || binding.uid!=uid || binding.dynamic_epoch!=rt.dynamic_epoch ||
           !allocation.allocation || allocation.slot>=16 || allocation.uop_idx!=i ||
           allocation.rob_flag!=rt.rob_key.flag || allocation.rob_value!=rt.rob_key.value ||
           allocation.pdest!=tr.vec_table.uop[i].pdest ||
           allocation.observation_version!=memblock_sync_pkg::vector_flow_observation_version ||
           allocation.allocation_sample<rt.uop[i].last_fire_sample_seq ||
           allocation.allocation_sample>sample_seq ||
           memblock_sync_pkg::vector_diag_merge_revoked[allocation.slot]) return 0;
        merge=memblock_sync_pkg::vector_merge_validity[allocation.slot];
        if(!merge.valid || merge.rob_flag!=allocation.rob_flag || merge.rob_value!=allocation.rob_value ||
           merge.uop_idx!=i || merge.pdest!=allocation.pdest || merge.generation!=allocation.generation ||
           merge.allocation_sample!=allocation.allocation_sample) return 0;
    end
    if(rt.external_dependencies.num()>31*rt.data_uop_num) return 0;
    foreach(rt.external_dependencies[key]) begin
        // 无先前MISS的命中FLOW，其miss字段合法为零；成员身份须取生产者canonical key前缀。
        // 本证明最多8 DATA，observe_external_dependency使用单个十进制下标加冒号生成key。
        if(key.len()<3 || key.getc(0)<8'h30 || key.getc(0)>8'h37 || key.getc(1)!=8'h3a) return 0;
        idx=key.getc(0)-8'h30;dependency=rt.external_dependencies[key];
        if(idx>=rt.data_uop_num) return 0;
        keys_seen[idx]++;
        if(dependency.completed) begin completed_seen[idx]++;continue;end
        if(dependency.has_miss && dependency.miss.uop_idx!=idx) return 0;
        if(rt.uop[idx].written_back) continue;
        // 全部未完成MISS仍须属于该成员的正式ALLOC；仅后继的MSHR/A/provider阶段不作QUEUED假设。
        allocation=rt.load_flow_allocation[idx].allocation;
        if(dependency.has_miss &&
           (dependency.miss.observation_version!=allocation.observation_version ||
            dependency.miss.rob_flag!=allocation.rob_flag || dependency.miss.rob_value!=allocation.rob_value ||
            dependency.miss.pdest!=allocation.pdest || dependency.miss.slot!=allocation.slot ||
            dependency.miss.generation!=allocation.generation ||
            dependency.miss.allocation_sample!=allocation.allocation_sample ||
            dependency.miss.sample_seq<allocation.allocation_sample || dependency.miss.sample_seq>sample_seq)) return 0;
        if(idx!=head_idx) continue;
        if(head_capacity_wait && idx==capacity_idx) return 0;
        if(dependency.miss.slot>=16 || dependency.miss.mshr_id>=16 ||
           memblock_sync_pkg::vector_diag_merge_revoked[dependency.miss.slot] ||
           memblock_sync_pkg::vector_diag_mshr_revoked[dependency.miss.mshr_id] ||
           !ordered_dependency_queued(rt,idx,key,sample_seq)) return 0;
        checked++;
    end
    for(int unsigned i=head_idx;i<rt.data_uop_num;i++)
        if(!rt.uop[i].written_back && (keys_seen[i]!=rt.external_key_count[i] ||
           completed_seen[i]!=rt.external_completed_count[i])) return 0;
    return head_capacity_wait || (checked>0 &&
        checked==rt.load_flow_budget[head_idx]-rt.load_flow_completed[head_idx]);
endfunction

// 抽象职责：普通向量head的唯一MAB part必须有当前正式分配和精确QUEUED响应。
// 请求fullva保持原始元素身份；实际part vaddr/响应地址由原observer验证，不借ordered/lane凭据。
function bit memblock_vector_dispatch_xaction::normal_mab_part_queued(
    input memblock_vector_runtime rt,input int unsigned idx,input longint unsigned sample_seq);
    memblock_sync_pkg::vector_mab_observation_t mab;
    memblock_sync_pkg::vector_mab_binding_t expected,bound;
    memblock_sync_pkg::vector_merge_validity_t merge;
    memblock_sync_pkg::vector_mshr_validity_t mshr;
    memblock_sync_pkg::vector_external_a_t accepted_a;
    memblock_sync_pkg::dispatch_raw_vec_flow_t allocation;
    memblock_vec_load_allocation_binding_t binding;
    memblock_vector_external_response_t response;
    status_transaction status;
    main_control_transaction tr;
    if(rt==null || idx>=rt.data_uop_num || sample_seq!=memblock_sync_pkg::peek_current_dut_global_sample() ||
       !memblock_sync_pkg::normal_wait_freeze_current() || !memblock_sync_pkg::vector_lane_capture_current(sample_seq) ||
       !data.vector_runtime_is_live(rt.uid) || data.flush_in_progress || data.active_redirect.valid ||
       data.has_pending_redirect_drive() || data.vector_protected_rob.num()!=0 || data.vector_protected_sq.num()!=0 ||
       data.redirect_deleted_owner_window_active || data.is_global_stop_requested() || data.is_global_stop_prepare_requested() ||
       data.vector_external_provider==null || !data.vector_external_provider.healthy(sample_seq) ||
       scheduler==null || scheduler.lsq==null) return 0;
    status=data.get_status(rt.uid);tr=data.get_main_transaction(rt.uid);
    if(rt.is_ordered || rt.is_store || rt.is_fof || rt.canceled || rt.fault_count!=0 || rt.replay_pending_count!=0 ||
       tr.op_class!=MEMBLOCK_OP_CLASS_V_LOAD ||
       !status.active || status.rob_commit || status.redirect_pending || status.flushed || status.issue_killed ||
       status.exception_pending || status.fault || status.replay_pending ||
       rt.uop[idx].fire_count==0 || rt.uop[idx].written_back ||
       rt.uop[idx].terminal || rt.uop[idx].fault || rt.uop[idx].canceled || rt.uop[idx].replay_pending ||
       rt.uop[idx].issue_pending || rt.uop[idx].send_reserved ||
       !rt.load_flow_budget_valid[idx] || rt.load_flow_budget[idx]==0 || rt.load_flow_budget[idx]>31 ||
       rt.load_flow_completed[idx]>=rt.load_flow_budget[idx] || rt.external_diagnostic_invalid[idx] ||
       rt.external_completed_count[idx]!=rt.load_flow_completed[idx]) return 0;
    mab=memblock_sync_pkg::vector_mab;
    if(!mab.valid || !mab.has_miss || mab.poisoned || !mab.request_seen || mab.part_generation==0 ||
       mab.owner.incarnation==0 || mab.request_mask==0 ||
       mab.sample_seq!=memblock_sync_pkg::vector_external_capture_sample || !mab.owner.valid ||
       mab.owner.raw_version!=memblock_sync_pkg::vector_flow_observation_version ||
       mab.owner.reset_epoch!=memblock_sync_pkg::get_l2tlb_current_reset_epoch() ||
       mab.owner.rob_flag!=rt.rob_key.flag || mab.owner.rob_value!=rt.rob_key.value || mab.owner.uop_idx!=idx ||
       mab.owner.pdest!=tr.vec_table.uop[idx].pdest ||
       memblock_sync_pkg::vector_diag_merge_revoked[mab.owner.slot] ||
       memblock_sync_pkg::vector_diag_mshr_revoked[mab.mshr_id]) return 0;
    binding=rt.load_flow_allocation[idx];allocation=binding.allocation;
    merge=memblock_sync_pkg::vector_merge_validity[mab.owner.slot];
    if(!binding.valid || binding.uid!=rt.uid || binding.dynamic_epoch!=rt.dynamic_epoch || !allocation.allocation ||
       allocation.rob_flag!=rt.rob_key.flag || allocation.rob_value!=rt.rob_key.value ||
       allocation.uop_idx!=idx || allocation.pdest!=mab.owner.pdest || allocation.slot!=mab.owner.slot ||
       allocation.generation!=mab.owner.merge_generation || allocation.allocation_sample!=mab.owner.allocation_sample ||
       allocation.observation_version!=mab.owner.raw_version || allocation.allocation_sample<rt.uop[idx].last_fire_sample_seq ||
       !merge.valid || merge.rob_flag!=mab.owner.rob_flag || merge.rob_value!=mab.owner.rob_value ||
       merge.uop_idx!=idx || merge.pdest!=mab.owner.pdest || merge.generation!=mab.owner.merge_generation ||
       merge.allocation_sample!=mab.owner.allocation_sample ||
       mab.first_request_sample==0 || mab.first_request_sample<allocation.allocation_sample ||
       mab.first_request_sample>mab.request_sample || mab.request_sample>sample_seq ||
       mab.first_miss_sample<mab.first_request_sample || mab.first_miss_sample>mab.miss_sample ||
       mab.miss_sample>sample_seq || mab.request_fullva!=mab.owner.fullva) return 0;
    mshr=memblock_sync_pkg::vector_mshr_validity[mab.mshr_id];accepted_a=memblock_sync_pkg::vector_external_a[mab.mshr_id];
    if(!mshr.valid || mshr.generation!=mab.mshr_generation || mshr.allocation_sample!=mab.mshr_allocation_sample ||
       mshr.line_addr[47:6]!=mab.miss_paddr[47:6] || !accepted_a.valid || accepted_a.source!=mab.mshr_id ||
       accepted_a.raw_version!=mab.owner.raw_version || accepted_a.line_addr!=mshr.line_addr ||
       accepted_a.mshr_generation!=mshr.generation || accepted_a.mshr_allocation_sample!=mshr.allocation_sample ||
       accepted_a.accept_sample<mshr.allocation_sample || mshr.allocation_sample>mab.first_miss_sample ||
       accepted_a.accept_sample>sample_seq ||
       !data.vector_external_provider.read_source(mab.mshr_id,response) || response.phase!=MEMBLOCK_EXTERNAL_QUEUED ||
       response.source!=accepted_a.source || response.line_addr!=accepted_a.line_addr ||
       response.accept_sample!=accepted_a.accept_sample || response.token==0 || response.source_generation==0 ||
       response.reset_epoch!=mem_access_base_sequence::l2_response_reset_epoch || response.owner_generation==0 ||
       response.owner_generation!=mem_access_base_sequence::dcache_owner_generation) return 0;
    expected='0;expected.valid=1;expected.uid=rt.uid;expected.dynamic_epoch=rt.dynamic_epoch;
    expected.replay_seq=rt.uop[idx].replay_seq;expected.incarnation=mab.owner.incarnation;
    expected.part_generation=mab.part_generation;expected.raw_version=mab.owner.raw_version;
    expected.source=mab.mshr_id;expected.line_addr=accepted_a.line_addr;
    expected.mshr_generation=mshr.generation;expected.mshr_allocation_sample=mshr.allocation_sample;
    expected.a_accept_sample=accepted_a.accept_sample;expected.token=response.token;
    expected.source_generation=response.source_generation;expected.reset_epoch=response.reset_epoch;
    expected.owner_generation=response.owner_generation;bound=memblock_sync_pkg::vector_mab_binding;
    if(bound.poisoned) return 0;
    if(bound.valid && bound!=expected) begin
        memblock_sync_pkg::vector_mab_binding.poisoned=1;return 0;
    end
    if(!bound.valid) memblock_sync_pkg::vector_mab_binding=expected;
    return 1;
endfunction

// 抽象职责：当前真实head的完整普通访问加一笔唯一MAB共同证明外部等待。
// 有界8 DATA/31×DATA键；只保持年龄和首次响应绑定，不造普通键/FLOW/WB/deq。
function bit memblock_vector_dispatch_xaction::normal_head_mab_external_wait_expected(input bit use_lq_owner=0);
    memblock_uid_t uid;
    memblock_vector_runtime rt;
    main_control_transaction tr;
    status_transaction status;
    memblock_lq_key_t head,entry;
    memblock_lq_map_key_t owner_key;
    memblock_vector_external_dependency_t dependency;
    memblock_vec_load_allocation_binding_t binding;
    memblock_sync_pkg::dispatch_raw_vec_flow_t allocation;
    memblock_sync_pkg::vector_merge_validity_t merge;
    memblock_sync_pkg::vector_mab_observation_t mab;
    bit [MEMBLOCK_DUT_MAX_LS_ELEM-1:0] full_release_mask;
    longint unsigned sample_seq;
    int unsigned head_idx,idx,checked,keys_seen[8],completed_seen[8];
    bit [63:0] key_vaddr;
    bit [7:0] key_elem,key_inside;
    bit [15:0] key_mask;
    bit [3:0] key_offset;
    if(!normal_wait_target_uid(use_lq_owner,uid)) return 0;
    sample_seq=memblock_sync_pkg::peek_current_dut_global_sample();
    if(!memblock_sync_pkg::normal_wait_freeze_current() || !data.vector_runtime_is_live(uid) ||
       data.is_global_stop_prepare_requested() || data.is_global_stop_requested() ||
       data.flush_in_progress || data.active_redirect.valid || data.has_pending_redirect_drive() ||
       data.vector_protected_rob.num()!=0 || data.vector_protected_sq.num()!=0 ||
       data.redirect_deleted_owner_window_active || data.vector_external_provider==null ||
       !data.vector_external_provider.healthy(sample_seq) ||
       !memblock_sync_pkg::vector_lane_capture_current(sample_seq) ||
       scheduler==null || scheduler.lsq==null) return 0;
    rt=data.vec_runtime_table[uid];status=data.get_status(uid);tr=data.get_main_transaction(uid);
    if(rt.is_ordered || rt.is_fof || rt.is_store || rt.canceled || rt.fault_count!=0 ||
       rt.replay_pending_count!=0 || rt.data_uop_num==0 || rt.data_uop_num>8 || rt.range_size==0 ||
       rt.range_size>MEMBLOCK_DUT_MAX_LS_ELEM || !rt.initial_route_done ||
       rt.enqueued_count!=rt.data_uop_num || rt.routed_count!=rt.data_uop_num ||
       !status.active || status.rob_commit || status.redirect_pending || status.flushed ||
       status.issue_killed || status.exception_pending || status.fault || status.replay_pending ||
       tr.op_class!=MEMBLOCK_OP_CLASS_V_LOAD) return 0;
    head=scheduler.lsq.lq_deq_ptr;owner_key=rob_order_util::lq_to_map_key(head);
    if(!data.vec_range_owner_by_lq.exists(owner_key) ||
       data.vec_range_owner_by_lq[owner_key].uid!=uid ||
       data.vec_range_owner_by_lq[owner_key].dynamic_epoch!=rt.dynamic_epoch) return 0;
    head_idx=data.vec_range_owner_by_lq[owner_key].vuopIdx;
    if(head_idx>=rt.data_uop_num || rt.uop[head_idx].lq_start!=head ||
       rt.uop[head_idx].written_back) return 0;
    mab=memblock_sync_pkg::vector_mab;
    if(!mab.valid || !mab.has_miss || mab.poisoned || !mab.owner.valid ||
       mab.owner.rob_flag!=rt.rob_key.flag || mab.owner.rob_value!=rt.rob_key.value ||
       mab.owner.uop_idx!=head_idx || mab.owner.pdest!=tr.vec_table.uop[head_idx].pdest) return 0;
    full_release_mask='0;checked=0;
    for(int unsigned i=0;i<rt.range_size;i++) full_release_mask[i]=1;
    for(int unsigned i=0;i<8;i++) begin keys_seen[i]=0;completed_seen[i]=0;end
    for(int unsigned i=0;i<rt.data_uop_num;i++) begin
        if(!rt.uop[i].range_confirmed || !rt.uop[i].initial_routed || rt.uop[i].fire_count==0 ||
           rt.uop[i].issue_pending || rt.uop[i].send_reserved || rt.uop[i].canceled ||
           rt.uop[i].fault || rt.uop[i].replay_pending ||
           rt.uop[i].lq_start!=scheduler.lsq.advance_lq_key(rt.uop[0].lq_start,i*rt.range_size)) return 0;
        if(i<head_idx) begin
            if(!rt.uop[i].written_back || !rt.uop[i].success ||
               rt.uop[i].released_mask!=full_release_mask) return 0;
            continue;
        end
        if(rt.uop[i].released_mask!=0) return 0;
        for(int unsigned offset=0;offset<rt.range_size;offset++) begin
            entry=scheduler.lsq.advance_lq_key(rt.uop[i].lq_start,offset);
            owner_key=rob_order_util::lq_to_map_key(entry);
            if(!data.vec_range_owner_by_lq.exists(owner_key) ||
               data.vec_range_owner_by_lq[owner_key].uid!=uid ||
               data.vec_range_owner_by_lq[owner_key].dynamic_epoch!=rt.dynamic_epoch ||
               data.vec_range_owner_by_lq[owner_key].vuopIdx!=i ||
               data.vec_range_owner_by_lq[owner_key].offset!=offset) return 0;
        end
        if(rt.uop[i].written_back) begin
            if(!rt.uop[i].success) return 0;
            continue;
        end
        if(rt.uop[i].terminal || !rt.load_flow_budget_valid[i] || rt.load_flow_budget[i]==0 ||
           rt.load_flow_budget[i]>31 || rt.external_diagnostic_invalid[i] ||
           rt.load_flow_completed[i]>=rt.load_flow_budget[i] ||
           rt.external_key_count[i]+(i==head_idx ? 1 : 0)!=rt.load_flow_budget[i] ||
           rt.external_completed_count[i]!=rt.load_flow_completed[i]) return 0;
        // 后继不要求A/QUEUED，但不能拿缺失、失代或伪造的ALLOC冒充已执行成员。
        binding=rt.load_flow_allocation[i];allocation=binding.allocation;
        if(!binding.valid || binding.uid!=uid || binding.dynamic_epoch!=rt.dynamic_epoch ||
           !allocation.allocation || allocation.slot>=16 || allocation.uop_idx!=i ||
           allocation.rob_flag!=rt.rob_key.flag || allocation.rob_value!=rt.rob_key.value ||
           allocation.pdest!=tr.vec_table.uop[i].pdest ||
           allocation.observation_version!=memblock_sync_pkg::vector_flow_observation_version ||
           allocation.allocation_sample<rt.uop[i].last_fire_sample_seq ||
           allocation.allocation_sample>sample_seq ||
           memblock_sync_pkg::vector_diag_merge_revoked[allocation.slot]) return 0;
        merge=memblock_sync_pkg::vector_merge_validity[allocation.slot];
        if(!merge.valid || merge.rob_flag!=allocation.rob_flag || merge.rob_value!=allocation.rob_value ||
           merge.uop_idx!=i || merge.pdest!=allocation.pdest || merge.generation!=allocation.generation ||
           merge.allocation_sample!=allocation.allocation_sample) return 0;
    end
    if(rt.external_dependencies.num()>31*rt.data_uop_num) return 0;
    foreach(rt.external_dependencies[key]) begin
        // 严格解析生产六字段键；命中FLOW没有先前MISS时miss可合法全零。
        if(key.len()<11 || key.len()>32 ||
           $sscanf(key,"%d:%h:%h:%h:%h:%h",idx,key_vaddr,key_elem,key_inside,key_mask,key_offset)!=6 ||
           key!=$sformatf("%0d:%0h:%0h:%0h:%0h:%0h",idx,key_vaddr,key_elem,key_inside,key_mask,key_offset)) return 0;
        dependency=rt.external_dependencies[key];
        if(idx>=rt.data_uop_num) return 0;
        // 一笔MAB元素不能同时算作普通访问；完成hit也必须按真实键排除重复。
        if(idx==head_idx && key_elem==mab.owner.elem_idx && key_inside==mab.owner.elem_inside) return 0;
        keys_seen[idx]++;
        if(dependency.completed) begin completed_seen[idx]++;continue;end
        if(dependency.has_miss && (dependency.miss.uop_idx!=idx ||
           key!=$sformatf("%0d:%0h:%0h:%0h:%0h:%0h",dependency.miss.uop_idx,dependency.miss.vaddr,
               dependency.miss.elem_idx,dependency.miss.elem_inside,dependency.miss.mask,dependency.miss.reg_offset))) return 0;
        if(rt.uop[idx].written_back) continue;
        // 全部未完成MISS仍须属于该成员的正式ALLOC；仅后继的MSHR/A/provider阶段不作QUEUED假设。
        allocation=rt.load_flow_allocation[idx].allocation;
        if(dependency.has_miss &&
           (dependency.miss.observation_version!=allocation.observation_version ||
            dependency.miss.rob_flag!=allocation.rob_flag || dependency.miss.rob_value!=allocation.rob_value ||
            dependency.miss.pdest!=allocation.pdest || dependency.miss.slot!=allocation.slot ||
            dependency.miss.generation!=allocation.generation ||
            dependency.miss.allocation_sample!=allocation.allocation_sample ||
            dependency.miss.sample_seq<allocation.allocation_sample || dependency.miss.sample_seq>sample_seq)) return 0;
        if(idx!=head_idx) continue;
        if(dependency.miss.slot>=16 || dependency.miss.mshr_id>=16 ||
           memblock_sync_pkg::vector_diag_merge_revoked[dependency.miss.slot] ||
           memblock_sync_pkg::vector_diag_mshr_revoked[dependency.miss.mshr_id] ||
           !ordered_dependency_queued(rt,idx,key,sample_seq)) return 0;
        checked++;
    end
    for(int unsigned i=head_idx;i<rt.data_uop_num;i++)
        if(!rt.uop[i].written_back && (keys_seen[i]!=rt.external_key_count[i] ||
           completed_seen[i]!=rt.external_completed_count[i])) return 0;
    if(checked+1!=rt.load_flow_budget[head_idx]-rt.load_flow_completed[head_idx]) return 0;
    return normal_mab_part_queued(rt,head_idx,sample_seq);
endfunction

// 抽象职责：只核验本代未完成DATA元素的真实请求凭据；不推断MAB admission、完成或进展。
function bit memblock_vector_dispatch_xaction::normal_mab_wait_request_valid(
    input memblock_vector_runtime rt,input int unsigned idx,element,inside_idx,
    input bit [63:0] address,input int unsigned width,input longint unsigned sample_seq);
    memblock_sync_pkg::dispatch_raw_vec_flow_t receipt,allocation,key_raw;
    memblock_vec_load_allocation_binding_t binding;
    main_control_transaction tr;
    string key;
    bit [63:0] offset_address;
    bit [15:0] expected_mask;
    bit [2:0] expected_size;
    if(rt==null || idx>=rt.data_uop_num || idx>=rt.load_flow_allocation.size() ||
       !(width inside {1,2,4,8}) || sample_seq!=memblock_sync_pkg::peek_current_dut_global_sample()) return 0;
    binding=rt.load_flow_allocation[idx];allocation=binding.allocation;
    if(!binding.valid || binding.uid!=rt.uid || binding.dynamic_epoch!=rt.dynamic_epoch ||
       !allocation.allocation || allocation.slot>=16) return 0;
    key_raw='{default:'0};key_raw.uop_idx=7'(idx);key_raw.elem_idx=8'(element);key_raw.elem_inside=8'(inside_idx);
    key=rt.load_request_key(key_raw);
    if(!rt.load_request_receipts.exists(key)) return 0;
    receipt=rt.load_request_receipts[key];tr=data.get_main_transaction(rt.uid);
    if(tr.vec_table==null) return 0;
    offset_address=tr.src_0;
    if(tr.vec_table.static_cfg.v_mode==MEMBLOCK_VEC_MODE_STRIDED)
        offset_address+=64'(idx)*64'(rt.range_size)*tr.vec_table.static_cfg.stride;
    expected_mask=16'(((32'h1<<width)-1)<<address[3:0]);
    case(width) 1:expected_size=0;2:expected_size=1;4:expected_size=2;8:expected_size=3;endcase
    return receipt.request_receipt && !receipt.allocation && !receipt.external_miss &&
        !receipt.invalid_observation && !receipt.invalid_allocation && !receipt.from_mab &&
        receipt.observation_version==allocation.observation_version &&
        receipt.observation_version==memblock_sync_pkg::vector_flow_observation_version &&
        receipt.rob_flag==rt.rob_key.flag && receipt.rob_value==rt.rob_key.value &&
        receipt.rob_flag==allocation.rob_flag && receipt.rob_value==allocation.rob_value &&
        receipt.uop_idx==idx && receipt.uop_idx==allocation.uop_idx &&
        receipt.pdest==allocation.pdest && receipt.pdest==tr.vec_table.uop[idx].pdest &&
        receipt.slot==allocation.slot && receipt.generation==allocation.generation &&
        receipt.allocation_sample==allocation.allocation_sample &&
        receipt.sample_flush_epoch==allocation.sample_flush_epoch && receipt.sample_flush_epoch>=rt.activation_flush_epoch &&
        allocation.allocation_sample<receipt.sample_seq && receipt.sample_seq<=sample_seq &&
        receipt.sample_seq>=rt.uop[idx].last_fire_sample_seq &&
        receipt.elem_idx==element && receipt.elem_inside==inside_idx && receipt.vaddr==address &&
        receipt.mask==expected_mask && receipt.reg_offset==offset_address[3:0] && receipt.aligned_type==expected_size;
endfunction

// 抽象职责：解释真实队头多元素串行共享MAB的外部等待，只保持原诊断年龄。
// 完整ordinary键与静态cross16缺项共同核对预算；只为head当前part绑定精确QUEUED。
function bit memblock_vector_dispatch_xaction::normal_head_serial_mab_external_wait_expected(input bit use_lq_owner=0,input bit allow_sibling=0);
    memblock_uid_t uid;
    memblock_vector_runtime rt;
    main_control_transaction tr;
    status_transaction status;
    memblock_lq_key_t head,entry;
    memblock_lq_map_key_t owner_key;
    memblock_vector_external_dependency_t dependency;
    memblock_vec_load_allocation_binding_t binding;
    memblock_sync_pkg::dispatch_raw_vec_flow_t allocation;
    memblock_sync_pkg::vector_merge_validity_t merge;
    memblock_sync_pkg::vector_mab_observation_t mab;
    memblock_sync_pkg::vector_mab_blocked_request_t witness;
    memblock_sync_pkg::dispatch_raw_vec_flow_t witness_receipt,key_raw;
    bit witness_missing;
    string request_key;
    bit [MEMBLOCK_DUT_MAX_LS_ELEM-1:0] full_release_mask;
    longint unsigned sample_seq;
    int unsigned head_idx,mab_idx,idx,checked,keys_seen[8],completed_seen[8];
    memblock_vec_layout_t shape;
    memblock_vec_access_t access;
    memblock_vector_external_response_t probe_response;
    bit [MEMBLOCK_DUT_MAX_LS_ELEM-1:0] valid_access[8],cross16_access[8],seen_access[8];
    bit [63:0] access_address,expected_address[8][MEMBLOCK_DUT_MAX_LS_ELEM];
    int unsigned expected_inside[8][MEMBLOCK_DUT_MAX_LS_ELEM];
    int unsigned active_count[8],missing_count[8],element,local_element,mab_local;
    bit [63:0] key_vaddr;
    bit [7:0] key_elem,key_inside;
    bit [15:0] key_mask;
    bit [3:0] key_offset;
    if(!normal_wait_target_uid(use_lq_owner,uid)) return 0;
    sample_seq=memblock_sync_pkg::peek_current_dut_global_sample();
    if(!memblock_sync_pkg::normal_wait_freeze_current() || !data.vector_runtime_is_live(uid) ||
       data.is_global_stop_prepare_requested() || data.is_global_stop_requested() ||
       data.flush_in_progress || data.active_redirect.valid || data.has_pending_redirect_drive() ||
       data.vector_protected_rob.num()!=0 || data.vector_protected_sq.num()!=0 ||
       data.redirect_deleted_owner_window_active || data.vector_external_provider==null ||
       !data.vector_external_provider.healthy(sample_seq) ||
       !memblock_sync_pkg::vector_lane_capture_current(sample_seq) ||
       scheduler==null || scheduler.lsq==null) return 0;
    rt=data.vec_runtime_table[uid];status=data.get_status(uid);tr=data.get_main_transaction(uid);
    if(rt.is_ordered || rt.is_fof || rt.is_store || rt.canceled || rt.fault_count!=0 ||
       rt.replay_pending_count!=0 || rt.data_uop_num==0 || rt.data_uop_num>8 || rt.range_size==0 ||
       rt.range_size>MEMBLOCK_DUT_MAX_LS_ELEM || !rt.initial_route_done ||
       rt.enqueued_count!=rt.data_uop_num || rt.routed_count!=rt.data_uop_num ||
       !status.active || status.rob_commit || status.redirect_pending || status.flushed ||
       status.issue_killed || status.exception_pending || status.fault || status.replay_pending ||
       tr.op_class!=MEMBLOCK_OP_CLASS_V_LOAD) return 0;
    // 仅逐元素拆分模式；unit-stride的预算是传输flow，不能按元素重解释。
    if(tr.vec_table==null || tr.vec_table.static_cfg.v_form!=MEMBLOCK_VEC_FORM_NORMAL ||
       !(tr.vec_table.static_cfg.v_mode inside {MEMBLOCK_VEC_MODE_STRIDED,MEMBLOCK_VEC_MODE_INDEXED_UNORDERED}) ||
       tr.vec_table.uop.size()!=rt.data_uop_num || rt.uop.size()!=rt.data_uop_num ||
       rt.load_flow_budget.size()!=rt.data_uop_num || rt.load_flow_budget_valid.size()!=rt.data_uop_num ||
       rt.load_flow_completed.size()!=rt.data_uop_num || rt.load_flow_allocation.size()!=rt.data_uop_num ||
       rt.external_key_count.size()!=rt.data_uop_num || rt.external_completed_count.size()!=rt.data_uop_num ||
       rt.external_diagnostic_invalid.size()!=rt.data_uop_num) return 0;
    if(!memblock_vector_table::derive_shape(tr.vec_table.static_cfg,tr.vec_table.static_cfg.v_form,
       tr.vec_table.static_cfg.v_mode,shape) || shape.data_uop_num!=rt.data_uop_num ||
       shape.data_uop_numLsElem!=rt.range_size ||
       tr.vec_table.layout.data_uop_num!=shape.data_uop_num ||
       tr.vec_table.layout.data_uop_numLsElem!=shape.data_uop_numLsElem ||
       tr.vec_table.layout.lmul_x8!=shape.lmul_x8 || tr.vec_table.layout.emul_x8!=shape.emul_x8 ||
       tr.vec_table.layout.vlmax!=shape.vlmax) return 0;
    head=scheduler.lsq.lq_deq_ptr;owner_key=rob_order_util::lq_to_map_key(head);
    if(!data.vec_range_owner_by_lq.exists(owner_key) ||
       data.vec_range_owner_by_lq[owner_key].uid!=uid ||
       data.vec_range_owner_by_lq[owner_key].dynamic_epoch!=rt.dynamic_epoch) return 0;
    head_idx=data.vec_range_owner_by_lq[owner_key].vuopIdx;
    if(head_idx>=rt.data_uop_num || rt.uop[head_idx].lq_start!=head ||
       rt.uop[head_idx].written_back) return 0;
    mab=memblock_sync_pkg::vector_mab;mab_idx=head_idx;witness_missing=0;
    if(allow_sibling) begin
        mab_idx=mab.owner.uop_idx;
        if(mab_idx<=head_idx || mab_idx>=rt.data_uop_num) return 0;
    end
    if(!mab.valid || !mab.has_miss || mab.poisoned || !mab.owner.valid ||
       mab.owner.rob_flag!=rt.rob_key.flag || mab.owner.rob_value!=rt.rob_key.value ||
       mab.owner.uop_idx!=mab_idx || mab.owner.pdest!=tr.vec_table.uop[mab_idx].pdest) return 0;
    // 只读快速拒绝不是资格或绑定；最终仍逐项核对正式part/MSHR/A/provider身份。
    if(!data.vector_external_provider.read_source(mab.mshr_id,probe_response) ||
       probe_response.phase!=MEMBLOCK_EXTERNAL_QUEUED) return 0;
    full_release_mask='0;checked=0;
    for(int unsigned i=0;i<rt.range_size;i++) full_release_mask[i]=1;
    for(int unsigned i=0;i<8;i++) begin
        keys_seen[i]=0;completed_seen[i]=0;active_count[i]=0;missing_count[i]=0;
        valid_access[i]='0;cross16_access[i]='0;seen_access[i]='0;
    end
    // 只分类固定输入：没有ordinary键的元素不因此被补成已入MAB或完成。
    for(int unsigned i=0;i<rt.data_uop_num;i++) begin
        for(int unsigned offset=0;offset<rt.range_size;offset++) begin
            element=i*rt.range_size+offset;
            if(!tr.vec_table.get_access(element,1,access)) continue;
            if(access.vuopIdx!=i || access.width_bytes==0 || access.width_bytes>8) return 0;
            access_address=tr.src_0+access.offset;
            valid_access[i][offset]=1;active_count[i]++;
            cross16_access[i][offset]=(int'(access_address[3:0])+access.width_bytes)>16;
            expected_address[i][offset]=access_address;
            expected_inside[i][offset]=tr.vec_table.is_indexed() ?
                element%((MEMBLOCK_DUT_VLEN/8)/access.width_bytes) : offset;
        end
    end
    if(mab.owner.elem_idx<mab_idx*rt.range_size ||
       mab.owner.elem_idx>=(mab_idx+1)*rt.range_size) return 0;
    mab_local=mab.owner.elem_idx-mab_idx*rt.range_size;
    if(!valid_access[mab_idx][mab_local] || !cross16_access[mab_idx][mab_local] ||
       mab.owner.elem_inside!=expected_inside[mab_idx][mab_local] ||
       mab.owner.fullva!=expected_address[mab_idx][mab_local] ||
       mab.owner.vaddr!=expected_address[mab_idx][mab_local][49:0]) return 0;
    for(int unsigned i=0;i<rt.data_uop_num;i++) begin
        if(!rt.uop[i].range_confirmed || !rt.uop[i].initial_routed || rt.uop[i].fire_count==0 ||
           rt.uop[i].issue_pending || rt.uop[i].send_reserved || rt.uop[i].canceled ||
           rt.uop[i].fault || rt.uop[i].replay_pending ||
           rt.uop[i].lq_start!=scheduler.lsq.advance_lq_key(rt.uop[0].lq_start,i*rt.range_size)) return 0;
        if(i<head_idx) begin
            if(!rt.uop[i].written_back || !rt.uop[i].success ||
               rt.uop[i].released_mask!=full_release_mask) return 0;
            continue;
        end
        if(rt.uop[i].released_mask!=0) return 0;
        for(int unsigned offset=0;offset<rt.range_size;offset++) begin
            entry=scheduler.lsq.advance_lq_key(rt.uop[i].lq_start,offset);
            owner_key=rob_order_util::lq_to_map_key(entry);
            if(!data.vec_range_owner_by_lq.exists(owner_key) ||
               data.vec_range_owner_by_lq[owner_key].uid!=uid ||
               data.vec_range_owner_by_lq[owner_key].dynamic_epoch!=rt.dynamic_epoch ||
               data.vec_range_owner_by_lq[owner_key].vuopIdx!=i ||
               data.vec_range_owner_by_lq[owner_key].offset!=offset) return 0;
        end
        if(rt.uop[i].written_back) begin
            if(!rt.uop[i].success) return 0;
            continue;
        end
        if(rt.uop[i].terminal || !rt.load_flow_budget_valid[i] || rt.load_flow_budget[i]==0 ||
           rt.load_flow_budget[i]>31 || rt.external_diagnostic_invalid[i] ||
           rt.load_flow_completed[i]>=rt.load_flow_budget[i] ||
           rt.load_flow_budget[i]!=active_count[i] || rt.external_key_count[i]>rt.load_flow_budget[i] ||
           rt.external_completed_count[i]!=rt.load_flow_completed[i]) return 0;
        // 后继可有静态cross16缺项或pre-A，但正式ALLOC及实际fire不能缺失、失代。
        binding=rt.load_flow_allocation[i];allocation=binding.allocation;
        if(!binding.valid || binding.uid!=uid || binding.dynamic_epoch!=rt.dynamic_epoch ||
           !allocation.allocation || allocation.slot>=16 || allocation.uop_idx!=i ||
           allocation.rob_flag!=rt.rob_key.flag || allocation.rob_value!=rt.rob_key.value ||
           allocation.pdest!=tr.vec_table.uop[i].pdest ||
           allocation.observation_version!=memblock_sync_pkg::vector_flow_observation_version ||
           allocation.allocation_sample<rt.uop[i].last_fire_sample_seq ||
           allocation.allocation_sample>sample_seq ||
           memblock_sync_pkg::vector_diag_merge_revoked[allocation.slot]) return 0;
        merge=memblock_sync_pkg::vector_merge_validity[allocation.slot];
        if(!merge.valid || merge.rob_flag!=allocation.rob_flag || merge.rob_value!=allocation.rob_value ||
           merge.uop_idx!=i || merge.pdest!=allocation.pdest || merge.generation!=allocation.generation ||
           merge.allocation_sample!=allocation.allocation_sample) return 0;
    end
    if(allow_sibling) begin
        allocation=rt.load_flow_allocation[head_idx].allocation;
        witness=memblock_sync_pkg::vector_mab_blocked_request[allocation.slot];
        if(!witness.valid || witness.sample_seq!=memblock_sync_pkg::vector_external_capture_sample ||
           witness.holder!=mab.owner || !witness.waiter.valid ||
           witness.waiter.incarnation!=mab.owner.incarnation ||
           witness.waiter.raw_version!=allocation.observation_version ||
           witness.waiter.reset_epoch!=mab.owner.reset_epoch ||
           witness.waiter.rob_flag!=allocation.rob_flag || witness.waiter.rob_value!=allocation.rob_value ||
           witness.waiter.uop_idx!=head_idx || witness.waiter.pdest!=allocation.pdest ||
           witness.waiter.slot!=allocation.slot || witness.waiter.merge_generation!=allocation.generation ||
           witness.waiter.allocation_sample!=allocation.allocation_sample || witness.blocked_sample==0 ||
           witness.blocked_sample<rt.uop[head_idx].last_fire_sample_seq || witness.blocked_sample>sample_seq) return 0;
        for(int unsigned i=head_idx;i<rt.data_uop_num;i++) begin
            if(rt.uop[i].written_back) continue;
            for(int unsigned offset=0;offset<rt.range_size;offset++) begin
                if(!valid_access[i][offset]) continue;
                element=i*rt.range_size+offset;
                if(!tr.vec_table.get_access(element,1,access) ||
                   !normal_mab_wait_request_valid(rt,i,element,expected_inside[i][offset],
                       expected_address[i][offset],access.width_bytes,sample_seq)) return 0;
            end
        end
        key_raw='{default:'0};key_raw.uop_idx=7'(mab_idx);key_raw.elem_idx=mab.owner.elem_idx;
        key_raw.elem_inside=mab.owner.elem_inside;request_key=rt.load_request_key(key_raw);
        witness_receipt=rt.load_request_receipts[request_key];
        if(witness_receipt.sample_seq>mab.first_request_sample) return 0;
    end
    if(rt.external_dependencies.num()>31*rt.data_uop_num) return 0;
    foreach(rt.external_dependencies[key]) begin
        // 严格解析生产六字段键；命中FLOW没有先前MISS时miss可合法全零。
        if(key.len()<11 || key.len()>32 ||
           $sscanf(key,"%d:%h:%h:%h:%h:%h",idx,key_vaddr,key_elem,key_inside,key_mask,key_offset)!=6 ||
           key!=$sformatf("%0d:%0h:%0h:%0h:%0h:%0h",idx,key_vaddr,key_elem,key_inside,key_mask,key_offset)) return 0;
        dependency=rt.external_dependencies[key];
        if(idx>=rt.data_uop_num) return 0;
        // 当前MAB元素必须尚无ordinary键；其它键则按静态元素逐个定位，拒绝重复。
        if(idx==mab_idx && key_elem==mab.owner.elem_idx && key_inside==mab.owner.elem_inside) return 0;
        if(key_elem<idx*rt.range_size || key_elem>=(idx+1)*rt.range_size) return 0;
        local_element=key_elem-idx*rt.range_size;
        if(!valid_access[idx][local_element] || seen_access[idx][local_element] ||
           key_inside!=expected_inside[idx][local_element] ||
           key_vaddr!=expected_address[idx][local_element]) return 0;
        seen_access[idx][local_element]=1;
        keys_seen[idx]++;
        if(dependency.completed) begin completed_seen[idx]++;continue;end
        if(dependency.has_miss && (dependency.miss.uop_idx!=idx ||
           key!=$sformatf("%0d:%0h:%0h:%0h:%0h:%0h",dependency.miss.uop_idx,dependency.miss.vaddr,
               dependency.miss.elem_idx,dependency.miss.elem_inside,dependency.miss.mask,dependency.miss.reg_offset))) return 0;
        if(rt.uop[idx].written_back) continue;
        if(!dependency.has_miss) return 0;
        // 全部未完成MISS仍须属于该成员的正式ALLOC；仅后继的MSHR/A/provider阶段不作QUEUED假设。
        allocation=rt.load_flow_allocation[idx].allocation;
        if(dependency.has_miss &&
           (dependency.miss.observation_version!=allocation.observation_version ||
            dependency.miss.rob_flag!=allocation.rob_flag || dependency.miss.rob_value!=allocation.rob_value ||
            dependency.miss.pdest!=allocation.pdest || dependency.miss.slot!=allocation.slot ||
            dependency.miss.generation!=allocation.generation ||
            dependency.miss.allocation_sample!=allocation.allocation_sample ||
            dependency.miss.sample_seq<allocation.allocation_sample || dependency.miss.sample_seq>sample_seq)) return 0;
        if(idx!=head_idx) continue;
        if(dependency.miss.slot>=16 || dependency.miss.mshr_id>=16 ||
           memblock_sync_pkg::vector_diag_merge_revoked[dependency.miss.slot] ||
           memblock_sync_pkg::vector_diag_mshr_revoked[dependency.miss.mshr_id] ||
           !ordered_dependency_queued(rt,idx,key,sample_seq)) return 0;
        checked++;
    end
    for(int unsigned i=head_idx;i<rt.data_uop_num;i++) begin
        if(rt.uop[i].written_back) continue;
        if(keys_seen[i]!=rt.external_key_count[i] || completed_seen[i]!=rt.external_completed_count[i]) return 0;
        for(int unsigned offset=0;offset<rt.range_size;offset++) begin
            if(!valid_access[i][offset] || seen_access[i][offset]) continue;
            // 丢失的普通访问不能借用MAB排队；只有静态cross16缺项才能被解释。
            if(!cross16_access[i][offset]) return 0;
            if(allow_sibling && i==head_idx && witness.waiter.elem_idx==i*rt.range_size+offset &&
               witness.waiter.elem_inside==expected_inside[i][offset] &&
               witness.waiter.fullva==expected_address[i][offset] &&
               witness.waiter.vaddr==expected_address[i][offset][49:0]) begin
                key_raw='{default:'0};key_raw.uop_idx=7'(i);key_raw.elem_idx=witness.waiter.elem_idx;
                key_raw.elem_inside=witness.waiter.elem_inside;request_key=rt.load_request_key(key_raw);
                witness_receipt=rt.load_request_receipts[request_key];
                if(witness_receipt.sample_seq>witness.blocked_sample) return 0;
                witness_missing=1;
            end
            missing_count[i]++;
        end
        if(keys_seen[i]+missing_count[i]!=rt.load_flow_budget[i]) return 0;
    end
    if(seen_access[mab_idx][mab_local] || (allow_sibling && !witness_missing) || missing_count[head_idx]==0 ||
       checked+missing_count[head_idx]!=rt.load_flow_budget[head_idx]-rt.load_flow_completed[head_idx]) return 0;
    return normal_mab_part_queued(rt,mab_idx,sample_seq);
endfunction

// 抽象职责：为普通 global Merge pressure 路径集中校验 lane/held/物理LQ head/ROB/LQ owner；
// 只填充只读上下文，不执行外部等待分派，也不修改任何执行或资源状态。
function bit memblock_vector_dispatch_xaction::decode_global_merge_normal_context(
    input int unsigned lane,input longint unsigned sample_seq,
    output memblock_global_merge_normal_ctx_t ctx);
    memblock_sync_pkg::vector_lane_merge_pressure_t pressure;
    memblock_vec_issue_item_t held;
    memblock_vector_runtime held_rt,head_rt;
    status_transaction held_status;
    main_control_transaction held_tr,head_tr;
    memblock_uid_t uid;
    memblock_lq_key_t head_lq;
    memblock_lq_map_key_t head_key;
    memblock_rob_key_t head_rob;
    bit held_rob_flag,head_rob_flag;
    bit [7:0] held_rob_value,head_rob_value;
    bit [6:0] held_uop_idx,head_uop_idx;
    bit [8:0] held_fuop;
    ctx='{default:'0};
    if(lane>=2 || sample_seq!=memblock_sync_pkg::peek_current_dut_global_sample() ||
       !memblock_sync_pkg::normal_wait_freeze_current() || !occupied[lane] ||
       !memblock_sync_pkg::vector_lane_capture_current(sample_seq) ||
       data.flush_in_progress || data.active_redirect.valid || data.has_pending_redirect_drive() ||
       data.vector_protected_rob.num()!=0 || data.vector_protected_sq.num()!=0 ||
       data.redirect_deleted_owner_window_active || data.is_global_stop_prepare_requested() ||
       data.is_global_stop_requested() || scheduler==null || scheduler.lsq==null)
        return 0;
    pressure=memblock_sync_pkg::vector_lane_merge_pressure[lane];
    if(!pressure.valid || pressure.sample_seq!=memblock_sync_pkg::vector_external_capture_sample ||
       pressure.raw_version!=memblock_sync_pkg::vector_flow_observation_version) return 0;
    held=item_by_lane[lane];
    if(held.kind!=MEMBLOCK_VEC_ISSUE_DATA || !data.vector_runtime_is_live(held.uid) ||
       dispatch_lane_canceled(lane)) return 0;
    held_rt=data.vec_runtime_table[held.uid];held_status=data.get_status(held.uid);
    held_tr=data.get_main_transaction(held.uid);
    if(held_rt.dynamic_epoch!=held.dynamic_epoch || held.vuopIdx>=held_rt.data_uop_num ||
       held_rt.is_store || held_rt.is_fof || held_rt.is_ordered ||
       held_rt.replay_pending_count!=0 || held_status.rob_commit || held_status.replay_pending ||
       held_tr==null || !held_rt.uop[held.vuopIdx].send_reserved ||
       !held_rt.uop[held.vuopIdx].send_lane_valid || held_rt.uop[held.vuopIdx].send_lane!=lane ||
       held_rt.uop[held.vuopIdx].replay_seq!=held.replay_seq ||
       held_rt.uop[held.vuopIdx].written_back || held_rt.uop[held.vuopIdx].terminal ||
       held_rt.uop[held.vuopIdx].fault || held_rt.uop[held.vuopIdx].canceled ||
       held_rt.uop[held.vuopIdx].replay_pending ||
       pressure.held_rob_flag!=held_rt.rob_key.flag || pressure.held_rob_value!=held_rt.rob_key.value ||
       pressure.held_uop_idx!=held.vuopIdx || pressure.held_fuop!=held_tr.fuOpType)
        return 0;
    if((held_rt.fault_count!=0 || held_status.exception_pending || held_status.fault) &&
       !lane_held_sibling_fault_can_wait(lane)) return 0;
    held_rob_flag=pressure.held_rob_flag;held_rob_value=pressure.held_rob_value;
    held_uop_idx=pressure.held_uop_idx;held_fuop=pressure.held_fuop;
    head_rob_flag=pressure.head_rob_flag;head_rob_value=pressure.head_rob_value;
    head_uop_idx=pressure.head_uop_idx;
    if(held_rt.rob_key.value>=MEMBLOCK_ROB_SIZE ||
       head_rob_value>=MEMBLOCK_ROB_SIZE || held_rob_value>=MEMBLOCK_ROB_SIZE) return 0;
    head_lq=scheduler.lsq.lq_deq_ptr;
    head_key=rob_order_util::lq_to_map_key(head_lq);
    head_rob='{flag:head_rob_flag,value:head_rob_value};
    ctx.pressure=pressure;ctx.held=held;ctx.head_lq=head_lq;ctx.head_key=head_key;
    ctx.head_rob=head_rob;ctx.head_uop_idx=head_uop_idx;ctx.held_fuop=held_fuop;
    if(!normal_wait_target_uid(1,uid)) begin
        if(head_uop_idx!=0 || data.vec_range_owner_by_lq.exists(head_key) ||
           !data.lookup_active_uid_by_lq(head_lq,uid) || data.vec_runtime_table.exists(uid) ||
           !rob_order_util::rob_is_after(held_rt.rob_key,head_rob)) return 0;
        ctx.scalar_head=1'b1;ctx.head_uid=uid;
        return 1;
    end
    if(!data.vector_runtime_is_live(uid)) return 0;
    head_rt=data.vec_runtime_table[uid];head_tr=data.get_main_transaction(uid);
    if(head_tr==null || head_rt.rob_key.value>=MEMBLOCK_ROB_SIZE ||
       head_rob_flag!=head_rt.rob_key.flag || head_rob_value!=head_rt.rob_key.value ||
       !rob_order_util::rob_is_after(held_rt.rob_key,head_rt.rob_key) ||
       !data.vec_range_owner_by_lq.exists(head_key) ||
       data.vec_range_owner_by_lq[head_key].uid!=uid ||
       data.vec_range_owner_by_lq[head_key].dynamic_epoch!=head_rt.dynamic_epoch ||
       data.vec_range_owner_by_lq[head_key].vuopIdx!=head_uop_idx ||
       data.vec_range_owner_by_lq[head_key].offset!=0 ||
       head_uop_idx>=head_rt.data_uop_num) return 0;
    ctx.scalar_head=0;ctx.head_uid=uid;
    return 1;
endfunction

// 抽象职责：只为本拍标量队首的真实容量拒绝保持向量 lane 年龄。
// 普通向量读受全局反压时，标量物理头首次取得新 MSHR 的进展由下一拍唯一重放确认。
// 连续三拍必须依次为无有效重放、新分配且尚未匹配、同代唯一匹配。只影响通道年龄。
function bit memblock_vector_dispatch_xaction::lane_scalar_head_miss_progress(
    input int unsigned lane,input bit pending,input longint unsigned sample_seq);
    memblock_global_merge_normal_ctx_t ctx;
    scalar_head_miss_history_t prior,cur;
    memblock_sync_pkg::vector_scalar_replay_observation_t trace,normalized;
    memblock_sync_pkg::vector_mshr_validity_t mshr;
    memblock_sync_pkg::vector_scalar_mab_observation_t mab;
    string key;
    bit same;
    int unsigned idx;
    if(lane>=2) return 0;
    prior=scalar_head_history[lane];
    scalar_head_history[lane].valid=0;
    if(!pending || !decode_global_merge_normal_context(lane,sample_seq,ctx) || !ctx.scalar_head ||
       ctx.head_uid<data.dispatch_progress.terminal_done_uid || data.vector_external_provider==null ||
       !data.vector_external_provider.healthy(sample_seq) ||
       !memblock_sync_pkg::vector_external_capture_valid ||
       memblock_sync_pkg::vector_external_capture_sample!=sample_seq ||
       memblock_sync_pkg::vector_scalar_replay_sample!=sample_seq ||
       !memblock_sync_pkg::vector_scalar_lq_head_valid ||
       memblock_sync_pkg::vector_scalar_lq_head_flag!=ctx.head_lq.flag ||
       memblock_sync_pkg::vector_scalar_lq_head_value!=ctx.head_lq.value) return 0;
    idx=ctx.head_lq.value;
    if(idx>=`MEMBLOCK_DUT_LQ_SIZE) return 0;
    cur.flush_epoch=memblock_sync_pkg::dispatch_flush_epoch;
    cur.reset_epoch=memblock_sync_pkg::get_l2tlb_current_reset_epoch();
    if(!data.probe_vector_scalar_cache_owner(ctx.head_rob.flag,ctx.head_rob.value,
       ctx.head_lq.flag,ctx.head_lq.value,cur.flush_epoch,cur.owner) ||
       !cur.owner.valid || cur.owner.uid!=ctx.head_uid) return 0;
    mab=memblock_sync_pkg::vector_scalar_mab;
    if(mab.valid && mab.rob_flag==ctx.head_rob.flag && mab.rob_value==ctx.head_rob.value) return 0;
    cur.valid=1;cur.sample_seq=sample_seq;cur.held=ctx.held;cur.head_lq=ctx.head_lq;
    cur.pressure=ctx.pressure;cur.pressure.sample_seq=0;
    same=prior.valid && prior.sample_seq<sample_seq && sample_seq-prior.sample_seq==1 &&
        data.vector_same_issue_item(prior.held,cur.held) && prior.head_lq==cur.head_lq &&
        prior.pressure==cur.pressure && prior.owner==cur.owner &&
        prior.flush_epoch==cur.flush_epoch && prior.reset_epoch==cur.reset_epoch;
    trace=memblock_sync_pkg::vector_scalar_replay[idx];
    cur.trace=trace;
    if(!trace.valid) begin
        scalar_head_history[lane]=cur;
        return 0;
    end
    if(!same || trace.owner!=cur.owner || trace.sample_seq!=sample_seq ||
       trace.incarnation==0 || trace.raw_version!=cur.pressure.raw_version ||
       trace.reset_epoch!=cur.reset_epoch || trace.sample_flush_epoch!=cur.flush_epoch ||
       trace.rob_flag!=ctx.head_rob.flag || trace.rob_value!=ctx.head_rob.value ||
       trace.lq_flag!=ctx.head_lq.flag || trace.lq_value!=idx ||
       trace.miss_sample!=trace.mshr_allocation_sample ||
       data.scalar_replay_binding[idx].poisoned ||
       data.scalar_replay_binding[idx].owner!=cur.owner ||
       data.scalar_replay_binding[idx].incarnation!=trace.incarnation ||
       data.scalar_replay_binding[idx].raw_version!=trace.raw_version) return 0;
    mshr=memblock_sync_pkg::vector_mshr_validity[trace.mshr_id];
    if(!mshr.valid || memblock_sync_pkg::vector_diag_mshr_revoked[trace.mshr_id] ||
       mshr.generation!=trace.mshr_generation || mshr.allocation_sample!=trace.miss_sample ||
       mshr.line_addr[47:6]!=trace.paddr[47:6]) return 0;
    if(!trace.replay_matched) begin
        if(!prior.trace.valid && trace.miss_sample==sample_seq)
            scalar_head_history[lane]=cur;
        return 0;
    end
    if(!prior.trace.valid || prior.trace.replay_matched || trace.replay_slot>=72 ||
       trace.miss_sample!=prior.sample_seq) return 0;
    // 只消去注册拍允许变化的字段，源、地址、代次和归属须逐位相同。
    normalized=trace;normalized.sample_seq=prior.trace.sample_seq;
    normalized.replay_matched=0;normalized.replay_slot=prior.trace.replay_slot;
    if(normalized!=prior.trace) return 0;
    key=$sformatf("%0d/%0d/%0d/%0d/%0d/%h",cur.held.uid,cur.held.dynamic_epoch,
        cur.held.vuopIdx,cur.held.kind,cur.held.replay_seq,cur.owner);
    if(scalar_head_miss_used[lane].exists(key)) return 0;
    scalar_head_miss_used[lane][key]=1;
    `uvm_info("VEC_SCALAR_HEAD_MISS_PROGRESS",$sformatf("lane=%0d held=%0d head=%0d source=%0d generation=%0d slot=%0d miss=%0d sample=%0d",
        lane,cur.held.uid,ctx.head_uid,trace.mshr_id,trace.mshr_generation,trace.replay_slot,
        trace.miss_sample,sample_seq),UVM_NONE)
    return 1;
endfunction

function bit memblock_vector_dispatch_xaction::scalar_head_capacity_external_wait(
    input memblock_global_merge_normal_ctx_t ctx,input longint unsigned sample_seq);
    memblock_sync_pkg::vector_scalar_capacity_reject_t reject;
    memblock_sync_pkg::vector_scalar_cache_owner_t owner;
    reject=memblock_sync_pkg::vector_scalar_capacity_reject;
    if(!reject.valid || !reject.owner.valid || reject.sample_seq!=sample_seq ||
       memblock_sync_pkg::vector_external_capture_sample!=sample_seq ||
       memblock_sync_pkg::vector_capacity_sample!=sample_seq ||
       data.vector_external_provider.published_sample()!=sample_seq ||
       !memblock_sync_pkg::vector_capacity_is_full() ||
       reject.raw_version!=ctx.pressure.raw_version ||
       reject.flush_epoch!=memblock_sync_pkg::dispatch_flush_epoch ||
       reject.reset_epoch!=memblock_sync_pkg::get_l2tlb_current_reset_epoch() ||
       reject.rob_flag!=ctx.head_rob.flag || reject.rob_value!=ctx.head_rob.value ||
       reject.lq_flag!=ctx.head_lq.flag || reject.lq_value!=ctx.head_lq.value ||
       reject.owner.uid!=ctx.head_uid || ctx.head_uid<data.dispatch_progress.terminal_done_uid) return 0;
    if(!data.probe_vector_scalar_cache_owner(reject.rob_flag,reject.rob_value,
        reject.lq_flag,reject.lq_value,reject.flush_epoch,owner) || owner!=reject.owner) return 0;
    if(!capacity_external_witness_ready(reject.paddr,reject.raw_version,sample_seq,sample_seq)) return 0;
    `uvm_info("VEC_SCALAR_HEAD_CAPACITY_WAIT",$sformatf("held_uid=%0d held_uop=%0d head_uid=%0d replay_slot=%0d pa=%h sample=%0d",
        ctx.held.uid,ctx.held.vuopIdx,ctx.head_uid,reject.replay_slot,reject.paddr,sample_seq),UVM_HIGH)
    return 1;
endfunction

// 抽象职责：为等待与进展提供同一条经核验的 stop2 阻塞链。
function bit memblock_vector_dispatch_xaction::decode_ordered_stop2(input int unsigned lane,
    input longint unsigned sample_seq,output lane_stop2_baseline_t snapshot);
    memblock_sync_pkg::vector_lane_internal_merge_pressure_t internal_pressure;
    memblock_sync_pkg::vector_merge_validity_t merge;
    memblock_sync_pkg::dispatch_raw_vec_flow_t allocation;
    memblock_vec_issue_item_t held;
    memblock_vector_runtime held_rt,head_rt;
    status_transaction held_status;
    memblock_uid_t uid;
    memblock_lq_key_t head_lq;
    memblock_lq_map_key_t head_key;
    memblock_rob_key_t head_rob,skid_rob;
    bit held_rob_flag,head_rob_flag;
    bit [7:0] held_rob_value,head_rob_value,pdest;
    bit [6:0] held_uop_idx,head_uop_idx;
    bit [8:0] held_fuop;
    bit [3:0] pressure_slot;
    longint unsigned pressure_generation,pressure_allocation_sample;
    if(lane>=2 || sample_seq!=memblock_sync_pkg::peek_current_dut_global_sample() ||
       !memblock_sync_pkg::normal_wait_freeze_current() || !occupied[lane] ||
       !memblock_sync_pkg::vector_lane_capture_current(sample_seq)) return 0;
    internal_pressure=memblock_sync_pkg::vector_lane_internal_merge_pressure[lane];
    if(!internal_pressure.valid ||
       internal_pressure.sample_seq!=memblock_sync_pkg::vector_external_capture_sample ||
       internal_pressure.raw_version!=memblock_sync_pkg::vector_flow_observation_version ||
       internal_pressure.slot>=16) return 0;
    merge=memblock_sync_pkg::vector_merge_validity[internal_pressure.slot];
    if(!merge.valid || memblock_sync_pkg::vector_diag_merge_revoked[internal_pressure.slot] ||
       merge.rob_flag!=internal_pressure.head_rob_flag ||
       merge.rob_value!=internal_pressure.head_rob_value ||
       merge.uop_idx!=internal_pressure.head_uop_idx ||
       merge.pdest!=internal_pressure.pdest ||
       merge.generation!=internal_pressure.generation ||
       merge.allocation_sample!=internal_pressure.allocation_sample ||
       data.flush_in_progress || data.active_redirect.valid || data.has_pending_redirect_drive() ||
       data.vector_protected_rob.num()!=0 || data.vector_protected_sq.num()!=0 ||
       data.redirect_deleted_owner_window_active ||
       data.is_global_stop_prepare_requested() || data.is_global_stop_requested() ||
       data.vector_external_provider==null || !data.vector_external_provider.healthy(sample_seq))
        return 0;
    held_rob_flag=internal_pressure.held_rob_flag;held_rob_value=internal_pressure.held_rob_value;
    held_uop_idx=internal_pressure.held_uop_idx;held_fuop=internal_pressure.held_fuop;
    head_rob_flag=internal_pressure.head_rob_flag;head_rob_value=internal_pressure.head_rob_value;
    head_uop_idx=internal_pressure.head_uop_idx;pdest=internal_pressure.pdest;
    pressure_slot=internal_pressure.slot;pressure_generation=internal_pressure.generation;
    pressure_allocation_sample=internal_pressure.allocation_sample;
    held=item_by_lane[lane];
    if(held.kind!=MEMBLOCK_VEC_ISSUE_DATA || !data.vector_runtime_is_live(held.uid) ||
       dispatch_lane_canceled(lane) || scheduler==null || scheduler.lsq==null) return 0;
    held_rt=data.vec_runtime_table[held.uid];held_status=data.get_status(held.uid);
    if(held_rt.dynamic_epoch!=held.dynamic_epoch || held.vuopIdx>=held_rt.data_uop_num ||
       held_rt.is_store || held_rt.is_fof || held_rt.is_ordered ||
       held_rt.replay_pending_count!=0 || held_status.rob_commit || held_status.replay_pending ||
       held_status.redirect_pending || held_status.flushed || held_status.issue_killed ||
       !held_status.active ||
       !held_rt.uop[held.vuopIdx].send_reserved || !held_rt.uop[held.vuopIdx].send_lane_valid ||
       held_rt.uop[held.vuopIdx].send_lane!=lane ||
       held_rt.uop[held.vuopIdx].replay_seq!=held.replay_seq ||
       held_rt.uop[held.vuopIdx].written_back || held_rt.uop[held.vuopIdx].terminal ||
       held_rt.uop[held.vuopIdx].fault || held_rt.uop[held.vuopIdx].canceled ||
       held_rt.uop[held.vuopIdx].replay_pending ||
       held_rob_flag!=held_rt.rob_key.flag || held_rob_value!=held_rt.rob_key.value ||
       held_uop_idx!=held.vuopIdx || held_fuop!=data.get_main_transaction(held.uid).fuOpType)
        return 0;
    if((held_rt.fault_count!=0 || held_status.exception_pending || held_status.fault) &&
       !lane_held_sibling_fault_can_wait(lane)) return 0;
    head_lq=scheduler.lsq.lq_deq_ptr;head_key=rob_order_util::lq_to_map_key(head_lq);
    head_rob='{flag:head_rob_flag,value:head_rob_value};
    if(internal_pressure.skid_blocked) begin
        if(internal_pressure.skid_rob_value>=MEMBLOCK_ROB_SIZE ||
           head_rob_value>=MEMBLOCK_ROB_SIZE) return 0;
        skid_rob='{flag:internal_pressure.skid_rob_flag,value:internal_pressure.skid_rob_value};
        if(skid_rob.flag==head_rob.flag && skid_rob.value==head_rob.value) begin
            if(internal_pressure.skid_uop_idx!=head_uop_idx) return 0;
        end else if(!rob_order_util::rob_is_after(skid_rob,head_rob)) return 0;
    end
    if(!normal_wait_target_uid(1,uid)) return 0;
    if(!data.vector_runtime_is_live(uid)) return 0;
    head_rt=data.vec_runtime_table[uid];
    if(head_rob_flag!=head_rt.rob_key.flag || head_rob_value!=head_rt.rob_key.value ||
       !rob_order_util::rob_is_after(held_rt.rob_key,head_rt.rob_key) ||
       !data.vec_range_owner_by_lq.exists(head_key) || data.vec_range_owner_by_lq[head_key].uid!=uid ||
       data.vec_range_owner_by_lq[head_key].dynamic_epoch!=head_rt.dynamic_epoch ||
       data.vec_range_owner_by_lq[head_key].vuopIdx!=head_uop_idx ||
       data.vec_range_owner_by_lq[head_key].offset!=0) return 0;
    if(!head_rt.is_ordered || head_rt.data_uop_num==0 || head_rt.data_uop_num>8 ||
       head_rt.load_flow_allocation.size()!=head_rt.data_uop_num ||
       head_uop_idx>=head_rt.data_uop_num) return 0;
    allocation=head_rt.load_flow_allocation[head_uop_idx].allocation;
    if(!allocation.allocation || allocation.slot!=pressure_slot ||
       allocation.generation!=pressure_generation ||
       allocation.allocation_sample!=pressure_allocation_sample ||
       allocation.rob_flag!=head_rob_flag || allocation.rob_value!=head_rob_value ||
       allocation.uop_idx!=head_uop_idx || allocation.pdest!=pdest ||
       allocation.observation_version!=internal_pressure.raw_version) return 0;
    internal_pressure.sample_seq=0;
    snapshot.valid=1;
    snapshot.held=held;
    snapshot.uid=uid;
    snapshot.epoch=head_rt.dynamic_epoch;
    snapshot.head_lq=head_lq;
    snapshot.pressure=internal_pressure;
    snapshot.allocation=allocation;
    snapshot.established_sample=sample_seq;
    snapshot.last_sample=sample_seq;
    return 1;
endfunction

// 抽象职责：仅连续同身份阻塞时，核验同一有序头的新内部 A 握手。
function bit memblock_vector_dispatch_xaction::lane_stop2_internal_a_progress(input int unsigned lane,
    input bit pending,input longint unsigned sample_seq);
    lane_stop2_baseline_t cur,prior;
    if(lane>=2) return 0;
    if(!pending || !memblock_sync_pkg::vector_lane_internal_merge_pressure[lane].valid ||
       !decode_ordered_stop2(lane,sample_seq,cur)) begin
        lane_stop2_baseline[lane].valid=0;
        return 0;
    end
    prior=lane_stop2_baseline[lane];
    lane_stop2_baseline[lane]=cur;
    if(!prior.valid || sample_seq<prior.last_sample || sample_seq-prior.last_sample>1 ||
       !data.vector_same_issue_item(cur.held,prior.held) || cur.head_lq!=prior.head_lq ||
       cur.uid!=prior.uid || cur.epoch!=prior.epoch || cur.pressure!=prior.pressure ||
       cur.allocation!=prior.allocation) return 0;
    lane_stop2_baseline[lane].established_sample=prior.established_sample;
    // 用发布水位过滤无新握手的拍次，逐键核验仍由依赖入口执行。
    if(sample_seq<=prior.established_sample ||
       memblock_sync_pkg::vector_latest_internal_a_sample<=prior.established_sample ||
       memblock_sync_pkg::vector_latest_internal_a_sample>sample_seq ||
       sample_seq-memblock_sync_pkg::vector_latest_internal_a_sample>1) return 0;
    return lane_global_dependency_stage_progress(lane,sample_seq,1,1);
endfunction
// 仅对全局 Merge 压力下的 FOF 队首核验握手前背压。已接收的 A 和缺失证据均不给等待资格。
function bit memblock_vector_dispatch_xaction::fof_head_pre_a_wait(
    input memblock_global_merge_normal_ctx_t ctx,input longint unsigned sample_seq);
    memblock_uid_t uid;
    int unsigned idx;
    memblock_vector_runtime rt;
    string miss_key;
    if(ctx.scalar_head || memblock_sync_pkg::vector_pre_a_hardware.internal_valid!==1'b1 ||
       !decode_fof_oldest_data(1,uid,idx) || uid!=ctx.head_uid || idx!=ctx.head_uop_idx) return 0;
    rt=data.vec_runtime_table[uid];
    if(rt.is_ordered || rt.rob_key!=ctx.head_rob || rt.uop[idx].lq_start!=ctx.head_lq ||
       data.main_table_by_uid[uid].vec_table.static_cfg.v_form!=MEMBLOCK_VEC_FORM_FOF ||
       !fof_single_miss(rt,idx,miss_key)) return 0;
    return ordered_dependency_pre_a_wait(rt,idx,miss_key,sample_seq);
endfunction

// 调用方已核对 FOF 所有者和 DATA 顺序。旧前缀不参与当前 DATA 的计数。
function bit memblock_vector_dispatch_xaction::fof_single_miss(input memblock_vector_runtime rt,
    input int unsigned idx,output string miss_key);
    bit found,receipt_found;
    if(rt.load_flow_budget[idx]!=1 || rt.load_flow_completed[idx]!=0 ||
       rt.load_request_receipt_count[idx]!=1 || rt.external_key_count[idx]!=1 ||
       rt.load_request_receipts.num()>31*rt.data_uop_num) return 0;
    receipt_found=0;
    foreach(rt.load_request_receipts[key]) begin
        if(rt.load_request_receipts[key].uop_idx!=idx) continue;
        if(receipt_found || key!=rt.load_request_key(rt.load_request_receipts[key]) ||
           !rt.load_request_receipts[key].request_lane_valid ||
           rt.load_request_receipts[key].flow_budget!=1) return 0;
        receipt_found=1;
    end
    if(!receipt_found) return 0;
    found=0;
    foreach(rt.external_dependencies[key]) begin
        if(rt.external_dependencies[key].miss.uop_idx!=idx) continue;
        if(found || rt.external_dependencies[key].completed || rt.external_dependencies[key].bound ||
           rt.external_dependencies[key].miss.flow_budget!=1) return 0;
        found=1;
        miss_key=key;
    end
    return found;
endfunction


// 抽象职责：把真实全局阈值原因或同lane内部ordered等待与物理load头的精确外部等待连接，
// 只保持本lane年龄；use_internal_ordered=1时只使用严格的internal ordered pressure通道。
// 仅查询已由通道解码确认的有序物理头。要求目标自身可发且受共享 A 入口阻塞。
// 先证明尚无 A 握手，随后复用完整物理头查询，不建立响应绑定、不消费进展。
function bit memblock_vector_dispatch_xaction::lane_ordered_single_pre_a(
    input int unsigned lane,input longint unsigned sample_seq,
    input memblock_vector_runtime rt,input bit stop2);
    memblock_sync_pkg::dispatch_raw_vec_flow_t miss,receipt;
    memblock_sync_pkg::vector_ordered_internal_wait_t iw;
    string key,request_key;
    if(lane>=2 || rt==null || !rt.is_ordered || rt.is_store || rt.is_fof ||
       rt.data_uop_num!=1 || rt.uop.size()!=1 || rt.uop[0].last_fire_lane>=2 ||
       rt.load_flow_budget.size()!=1 || rt.load_flow_budget[0]!=(stop2 ? 2 : 1) ||
       rt.load_flow_completed.size()!=1 || rt.load_flow_completed[0]!=0 ||
       rt.load_request_receipt_count.size()!=1 || rt.load_request_receipt_count[0]!=1 ||
       rt.external_key_count.size()!=1 || rt.external_key_count[0]!=1 ||
       rt.external_dependencies.num()!=1 || rt.load_request_receipts.num()!=1 ||
       rt.last_handled_miss_key.size()!=1 ||
       memblock_sync_pkg::vector_pre_a_hardware.internal_valid!==1'b1) return 0;
    key=rt.last_handled_miss_key[0];
    if(key=="" || !rt.external_dependencies.exists(key)) return 0;
    miss=rt.external_dependencies[key].miss;
    if(miss.mshr_id>=16 ||
       memblock_sync_pkg::vector_pre_a_hardware.acquire_valid[miss.mshr_id]!==1'b1) return 0;
    request_key=rt.load_request_key(miss);
    if(!rt.load_request_receipts.exists(request_key)) return 0;
    receipt=rt.load_request_receipts[request_key];
    if(!receipt.request_lane_valid || receipt.request_lane!=rt.uop[0].last_fire_lane) return 0;
    if(stop2) begin
        iw=memblock_sync_pkg::vector_ordered_internal_wait[lane];
        if(rt.uop[0].last_fire_lane!=lane || !iw.valid ||
           iw.sample_seq!=memblock_sync_pkg::vector_external_capture_sample ||
           iw.raw_version!=miss.observation_version || iw.slot!=miss.slot ||
           iw.generation!=miss.generation || iw.allocation_sample!=miss.allocation_sample ||
           iw.rob_flag!=miss.rob_flag || iw.rob_value!=miss.rob_value ||
           iw.uop_idx!=0 || iw.pdest!=miss.pdest) return 0;
    end
    if(!ordered_dependency_pre_a_wait(rt,0,key,sample_seq)) return 0;
    if(!ordered_oldest_external_wait_expected(1,1)) return 0;
    // 同一分配只记首次命中，批量仿真不输出逐拍信息。
    if(!ordered_wait_reported[lane][stop2] ||
       ordered_wait_last_alloc[lane][stop2]!=miss.allocation_sample) begin
        ordered_wait_reported[lane][stop2]=1;
        ordered_wait_last_alloc[lane][stop2]=miss.allocation_sample;
        `uvm_info("VEC_ORDERED_PRE_A_HOLD",$sformatf("lane=%0d stop2=%0d held=%0d uop=%0d head=%0d mshr=%0d gen=%0d sample=%0d",
            lane,stop2,item_by_lane[lane].uid,item_by_lane[lane].vuopIdx,rt.uid,miss.mshr_id,
            miss.mshr_generation,sample_seq),UVM_NONE)
    end
    return 1;
endfunction

function bit memblock_vector_dispatch_xaction::lane_global_merge_external_wait(
    input int unsigned lane,input longint unsigned sample_seq,input bit use_internal_ordered=0);
    memblock_global_merge_normal_ctx_t ctx;
    memblock_vector_runtime head_rt;
    lane_stop2_baseline_t snapshot;
    if(use_internal_ordered) begin
        if(!decode_ordered_stop2(lane,sample_seq,snapshot)) return 0;
        if(ordered_oldest_external_wait_expected(1)) return 1;
        return lane_ordered_single_pre_a(lane,sample_seq,data.vec_runtime_table[snapshot.uid],1);
    end
    if(!decode_global_merge_normal_context(lane,sample_seq,ctx) ||
       data.vector_external_provider==null || !data.vector_external_provider.healthy(sample_seq)) return 0;
    if(ctx.scalar_head) begin
        if(data.scalar_lq_head_external_wait_expected(ctx.head_uid,ctx.head_lq,
            ctx.head_rob.flag,ctx.head_rob.value,sample_seq)) return 1;
        return scalar_head_capacity_external_wait(ctx,sample_seq);
    end
    if(!data.vec_runtime_table.exists(ctx.head_uid)) return 0;
    head_rt=data.vec_runtime_table[ctx.head_uid];
    if(head_rt.is_ordered) begin
        if(ordered_oldest_external_wait_expected(1)) return 1;
        return lane_ordered_single_pre_a(lane,sample_seq,head_rt,0);
    end
    if(head_rt.is_fof) return fof_oldest_external_wait_expected(1) || fof_head_pre_a_wait(ctx,sample_seq);
    return normal_lq_head_external_wait_expected(1) || normal_head_member_external_wait_expected(1) ||
        normal_head_mab_external_wait_expected(1) || normal_head_serial_mab_external_wait_expected(1) ||
        normal_lq_head_external_wait_expected(1,1) || normal_lq_head_external_wait_expected(1,0,1);
endfunction

// 抽象职责：按 CircularQueuePtr.isAfter 语义比较 SQ 指针，越界值直接拒绝。
function bit memblock_vector_dispatch_xaction::sq_ptr_is_after(input memblock_sq_key_t a,
    input memblock_sq_key_t b);
    if(a.value>=MEMBLOCK_SQ_SIZE || b.value>=MEMBLOCK_SQ_SIZE) return 0;
    return (a.flag ^ b.flag) ^ (a.value > b.value);
endfunction

// 抽象职责：清除每 lane forward-store 诊断基线及保持计数；不触碰 lane age 或执行状态。
function void memblock_vector_dispatch_xaction::clear_forward_store_baseline(input int unsigned lane);
    if(lane>=2) return;
    lane_forward_store_baseline[lane]='{default:'0};
    lane_forward_store_wait_holds[lane]=0;
endfunction

// 抽象职责：比较完整目标阻塞链身份；无关 MSHR 的全局位图变化不参与比较。
function bit memblock_vector_dispatch_xaction::forward_store_baseline_matches(input int unsigned lane,
    input memblock_global_merge_normal_ctx_t ctx,
    input memblock_sync_pkg::vector_forward_store_wait_t fw,input int unsigned head_epoch);
    lane_forward_store_baseline_t b;
    memblock_sq_key_t block_sq,sq_deq,sq_data_ready;
    memblock_rob_key_t block_rob;
    if(lane>=2) return 0;
    b=lane_forward_store_baseline[lane];
    if(!b.valid || b.raw_version!=fw.raw_version ||
       b.head_uid!=ctx.head_uid || b.head_epoch!=head_epoch ||
       b.head_lq!=ctx.head_lq || b.head_key!=ctx.head_key ||
       b.head_rob!=ctx.head_rob || b.head_uop_idx!=ctx.head_uop_idx ||
       b.held_uid!=ctx.held.uid || b.held_epoch!=ctx.held.dynamic_epoch ||
       b.held_uop_idx!=ctx.held.vuopIdx || b.held_replay_seq!=ctx.held.replay_seq ||
       b.held_kind!=ctx.held.kind || b.held_fuop!=ctx.held_fuop ||
       b.replay_slot!=fw.replay_slot) return 0;
    block_sq='{flag:fw.block_sq_flag,value:6'(fw.block_sq_value)};
    sq_deq='{flag:fw.sq_deq_flag,value:6'(fw.sq_deq_value)};
    sq_data_ready='{flag:fw.sq_data_ready_flag,value:6'(fw.sq_data_ready_value)};
    block_rob='{flag:fw.block_rob_flag,value:fw.block_rob_value};
    // sq_enq 只界定当前合法区间，年轻 store 入队不能重置目标预算。
    if(b.block_sq!=block_sq || b.sq_deq!=sq_deq ||
       b.sq_data_ready!=sq_data_ready || b.block_rob!=block_rob ||
       b.block_allocated!=fw.block_allocated || b.block_committed!=fw.block_committed ||
       b.block_addrvalid!=fw.block_addrvalid || b.block_datavalid!=fw.block_datavalid ||
       b.block_completed!=fw.block_completed || b.block_unaligned!=fw.block_unaligned ||
       b.block_isvec!=fw.block_isvec || b.block_vec_mb_commit!=fw.block_vec_mb_commit ||
       b.block_mmio!=fw.block_mmio || b.block_nc!=fw.block_nc ||
       b.block_cross16!=fw.block_cross16 || b.block_has_exception!=fw.block_has_exception ||
       b.block_wait_store_s2!=fw.block_wait_store_s2 ||
       b.block_st_data_ready!=fw.block_st_data_ready ||
       b.block_st_data_ready_reg!=fw.block_st_data_ready_reg ||
       b.deq_allocated!=fw.deq_allocated || b.deq_committed!=fw.deq_committed ||
       b.deq_addrvalid!=fw.deq_addrvalid || b.deq_datavalid!=fw.deq_datavalid ||
       b.deq_completed!=fw.deq_completed || b.deq_unaligned!=fw.deq_unaligned ||
       b.deq_isvec!=fw.deq_isvec || b.deq_vec_mb_commit!=fw.deq_vec_mb_commit ||
       b.deq_mmio!=fw.deq_mmio || b.deq_nc!=fw.deq_nc ||
       b.deq_cross16!=fw.deq_cross16 || b.deq_has_exception!=fw.deq_has_exception ||
       b.deq_wait_store_s2!=fw.deq_wait_store_s2 ||
       b.deq_st_data_ready!=fw.deq_st_data_ready ||
       b.deq_st_data_ready_reg!=fw.deq_st_data_ready_reg ||
       b.sb_full!=fw.sb_full || b.sb_all_blocked!=fw.sb_all_blocked ||
       b.sb_all_mshr_matched!=fw.sb_all_mshr_matched ||
       b.inflight_mshr_mask!=fw.inflight_mshr_mask ||
       b.sb_valid_mask!=fw.sb_valid_mask || b.sb_inflight_mask!=fw.sb_inflight_mask ||
       b.sb_sameblock_mask!=fw.sb_sameblock_mask) return 0;
    for(int unsigned m=0;m<16;m++) begin
        if(!fw.inflight_mshr_mask[m]) continue;
        if(b.mshr_line_addr[m]!=fw.mshr_line_addr[m] ||
           b.mshr_generation[m]!=fw.mshr_generation[m] ||
           b.mshr_allocation_sample[m]!=fw.mshr_allocation_sample[m]) return 0;
    end
    for(int unsigned s=0;s<16;s++)
        if(fw.sb_valid_mask[s] && b.sb_ptag[s]!=fw.sb_ptag[s]) return 0;
    return 1;
endfunction

// 抽象职责：把完整目标阻塞链身份、rank 和 sample 写入每 lane 基线并清零无进展计数。
function void memblock_vector_dispatch_xaction::establish_forward_store_baseline(
    input int unsigned lane,input memblock_global_merge_normal_ctx_t ctx,
    input memblock_sync_pkg::vector_forward_store_wait_t fw,input int unsigned head_epoch,
    input bit [15:0][4:0] mshr_ranks,input int unsigned max_rank,input bit max_rank_valid,
    input longint unsigned sample_seq);
    lane_forward_store_baseline_t b;
    if(lane>=2) return;
    b='{default:'0};
    b.valid=1'b1;
    b.raw_version=fw.raw_version;
    b.head_uid=ctx.head_uid;b.head_epoch=head_epoch;
    b.head_lq=ctx.head_lq;b.head_key=ctx.head_key;b.head_rob=ctx.head_rob;
    b.head_uop_idx=ctx.head_uop_idx;
    b.held_uid=ctx.held.uid;b.held_epoch=ctx.held.dynamic_epoch;
    b.held_uop_idx=ctx.held.vuopIdx;b.held_replay_seq=ctx.held.replay_seq;
    b.held_kind=ctx.held.kind;b.held_fuop=ctx.held_fuop;
    b.replay_slot=fw.replay_slot;
    b.block_sq='{flag:fw.block_sq_flag,value:6'(fw.block_sq_value)};
    b.sq_deq='{flag:fw.sq_deq_flag,value:6'(fw.sq_deq_value)};
    b.sq_enq='{flag:fw.sq_enq_flag,value:6'(fw.sq_enq_value)};
    b.sq_data_ready='{flag:fw.sq_data_ready_flag,value:6'(fw.sq_data_ready_value)};
    b.block_rob='{flag:fw.block_rob_flag,value:fw.block_rob_value};
    b.block_allocated=fw.block_allocated;b.block_committed=fw.block_committed;
    b.block_addrvalid=fw.block_addrvalid;b.block_datavalid=fw.block_datavalid;
    b.block_completed=fw.block_completed;b.block_unaligned=fw.block_unaligned;
    b.block_isvec=fw.block_isvec;b.block_vec_mb_commit=fw.block_vec_mb_commit;
    b.block_mmio=fw.block_mmio;b.block_nc=fw.block_nc;b.block_cross16=fw.block_cross16;
    b.block_has_exception=fw.block_has_exception;
    b.block_wait_store_s2=fw.block_wait_store_s2;
    b.block_st_data_ready=fw.block_st_data_ready;
    b.block_st_data_ready_reg=fw.block_st_data_ready_reg;
    b.deq_allocated=fw.deq_allocated;b.deq_committed=fw.deq_committed;
    b.deq_addrvalid=fw.deq_addrvalid;b.deq_datavalid=fw.deq_datavalid;
    b.deq_completed=fw.deq_completed;b.deq_unaligned=fw.deq_unaligned;
    b.deq_isvec=fw.deq_isvec;b.deq_vec_mb_commit=fw.deq_vec_mb_commit;
    b.deq_mmio=fw.deq_mmio;b.deq_nc=fw.deq_nc;b.deq_cross16=fw.deq_cross16;
    b.deq_has_exception=fw.deq_has_exception;b.deq_wait_store_s2=fw.deq_wait_store_s2;
    b.deq_st_data_ready=fw.deq_st_data_ready;
    b.deq_st_data_ready_reg=fw.deq_st_data_ready_reg;
    b.sb_full=fw.sb_full;b.sb_all_blocked=fw.sb_all_blocked;
    b.sb_all_mshr_matched=fw.sb_all_mshr_matched;
    b.inflight_mshr_mask=fw.inflight_mshr_mask;
    b.sb_valid_mask=fw.sb_valid_mask;b.sb_inflight_mask=fw.sb_inflight_mask;
    b.sb_sameblock_mask=fw.sb_sameblock_mask;b.sb_ptag=fw.sb_ptag;
    b.mshr_line_addr=fw.mshr_line_addr;
    b.mshr_generation=fw.mshr_generation;
    b.mshr_allocation_sample=fw.mshr_allocation_sample;
    b.mshr_rank=max_rank_valid?mshr_ranks:'0;
    b.max_rank=max_rank_valid?max_rank:0;
    b.max_rank_valid=max_rank_valid;
    b.established_sample=sample_seq;b.last_sample=sample_seq;
    b.no_progress_samples=0;
    lane_forward_store_baseline[lane]=b;
    lane_forward_store_wait_holds[lane]=0;
endfunction

// 抽象职责：逐项核验所有实际阻塞 store MSHR 的当前同代身份、外 A、provider QUEUED、
// token/域代次、FIFO queue rank 与有限 service window；不修改任何执行或响应状态。
function bit memblock_vector_dispatch_xaction::forward_store_mshr_external_ready(
    input memblock_sync_pkg::vector_forward_store_wait_t fw,input longint unsigned sample_seq,
    output bit [15:0][4:0] mshr_ranks,output int unsigned max_rank);
    memblock_vector_service_window_t window;
    memblock_vector_external_response_t probe_response,response;
    memblock_sync_pkg::vector_mshr_validity_t mshr;
    memblock_sync_pkg::vector_external_a_t a;
    bit [15:0] seen_rank;
    bit [4:0] rank;
    mshr_ranks='0;max_rank=0;
    if(!fw.valid || fw.sample_seq!=sample_seq ||
       fw.raw_version!=memblock_sync_pkg::vector_flow_observation_version ||
       fw.inflight_mshr_mask==0 || data.vector_external_provider==null ||
       !data.vector_external_provider.healthy(sample_seq) ||
       data.vector_external_provider.published_sample()!=sample_seq ||
       seq_csr_common::get_l2_rsp_reorder_en()) begin
        return 0;
    end
    if(!data.vector_external_provider.read_service_window(window) || !window.valid ||
       window.sample_seq!=data.vector_external_provider.published_sample() ||
       window.sample_seq>sample_seq || sample_seq-window.sample_seq>1 ||
       window.raw_version!=fw.raw_version ||
       window.reset_epoch!=mem_access_base_sequence::l2_response_reset_epoch ||
       window.owner_generation!=mem_access_base_sequence::dcache_owner_generation ||
       window.due_cycle<=window.service_cycle ||
       window.due_cycle-window.service_cycle>1000 ||
       sample_seq-window.sample_seq>=window.due_cycle-window.service_cycle) begin
        return 0;
    end
    seen_rank='0;
    for(int unsigned source=0;source<16;source++) begin
        if(!data.vector_external_provider.read_source(source,probe_response)) continue;
        if(!probe_response.valid || probe_response.phase!=MEMBLOCK_EXTERNAL_QUEUED) continue;
        if(!data.vector_external_provider.read_queue_rank(source,rank) || rank>=16 ||
           seen_rank[rank]) begin
            return 0;
        end
        seen_rank[rank]=1'b1;
    end
    for(int unsigned source=0;source<16;source++) begin
        if(!fw.inflight_mshr_mask[source]) continue;
        if(!fw.mshr_valid_mask[source] || !fw.mshr_store_mask[source] ||
           !fw.mshr_waiting_grant_mask[source]) begin
            return 0;
        end
        mshr=memblock_sync_pkg::vector_mshr_validity[source];
        if(!mshr.valid || memblock_sync_pkg::vector_diag_mshr_revoked[source] ||
           mshr.line_addr!=fw.mshr_line_addr[source] ||
           mshr.generation!=fw.mshr_generation[source] ||
           mshr.allocation_sample!=fw.mshr_allocation_sample[source] ||
           mshr.generation==0 || mshr.allocation_sample==0 ||
           mshr.allocation_sample>sample_seq) begin
            return 0;
        end
        a=memblock_sync_pkg::vector_external_a[source];
        if(!a.valid || a.source!=4'(source) || a.raw_version!=fw.raw_version ||
           a.mshr_generation!=mshr.generation ||
           a.mshr_allocation_sample!=mshr.allocation_sample ||
           a.line_addr!=mshr.line_addr || a.accept_sample<mshr.allocation_sample ||
           a.accept_sample>sample_seq) begin
            return 0;
        end
        if(!data.vector_external_provider.read_source(source,response) ||
           !response.valid || response.phase!=MEMBLOCK_EXTERNAL_QUEUED ||
           response.source!=a.source || response.line_addr!=a.line_addr ||
           response.accept_sample!=a.accept_sample || response.token==0 ||
           response.source_generation==0 || response.owner_generation==0 ||
           response.reset_epoch!=mem_access_base_sequence::l2_response_reset_epoch ||
           !data.vector_external_provider.response_domain_current(response)) begin
            return 0;
        end
        if(!data.vector_external_provider.read_queue_rank(source,rank) || rank>=16) begin
            return 0;
        end
        mshr_ranks[source]=rank;
        if(rank>max_rank) max_rank=rank;
    end
    return 1;
endfunction

// 抽象职责：证明普通向量 head 被 C_FF Replay、非对齐 SQ entry、满 SBuffer 和真实外部 store MSHR
// 阻塞的完整只读等待链；有界保持，不制造 FLOW/WB/资源进展。
function bit memblock_vector_dispatch_xaction::lane_global_merge_forward_store_wait(
    input int unsigned lane,input longint unsigned sample_seq);
    memblock_vector_service_window_t window;
    memblock_vector_external_response_t response;
    memblock_global_merge_normal_ctx_t ctx;
    memblock_vector_runtime head_rt;
    main_control_transaction head_tr;
    status_transaction head_status;
    memblock_sync_pkg::vector_forward_store_wait_t fw;
    memblock_sq_key_t block_sq,sq_deq,sq_enq,sq_data_ready;
    memblock_rob_key_t block_rob;
    bit [15:0][4:0] mshr_ranks;
    bit [4:0] rank;
    bit external_ready,same,window_ok;
    bit ctx_ok;
    int unsigned max_rank,head_idx;
    longint unsigned delta,budget;
    ctx='{default:'0};
    ctx_ok=decode_global_merge_normal_context(lane,sample_seq,ctx);
    if(!ctx_ok || ctx.scalar_head) begin
        clear_forward_store_baseline(lane);return 0;
    end
    if(!data.vec_runtime_table.exists(ctx.head_uid)) begin
        clear_forward_store_baseline(lane);return 0;
    end
    head_rt=data.vec_runtime_table[ctx.head_uid];
    if(head_rt==null) begin
        clear_forward_store_baseline(lane);return 0;
    end
    head_tr=data.get_main_transaction(ctx.head_uid);
    head_status=data.get_status(ctx.head_uid);
    head_idx=ctx.head_uop_idx;
    if(head_tr==null || head_rt.uid!=ctx.head_uid || head_rt.is_store ||
       head_rt.is_ordered || head_rt.is_fof || head_rt.fault_count!=0 ||
       head_rt.replay_pending_count!=0 || head_status.rob_commit ||
       head_status.exception_pending || head_status.fault || head_status.replay_pending ||
       head_tr.op_class!=MEMBLOCK_OP_CLASS_V_LOAD || head_rt.rob_key.value>=MEMBLOCK_ROB_SIZE ||
       head_rt.data_uop_num==0 || head_rt.data_uop_num>8 ||
       head_rt.uop.size()<head_rt.data_uop_num || head_rt.range_size==0 ||
       !head_rt.initial_route_done || head_rt.enqueued_count!=head_rt.data_uop_num ||
       head_rt.routed_count!=head_rt.data_uop_num || head_idx>=head_rt.data_uop_num) begin
        clear_forward_store_baseline(lane);return 0;
    end
    if(head_rt.uop[head_idx].lq_start!=ctx.head_lq ||
       !head_rt.uop[head_idx].range_confirmed || !head_rt.uop[head_idx].initial_routed ||
       head_rt.uop[head_idx].fire_count==0 || head_rt.uop[head_idx].issue_pending ||
       head_rt.uop[head_idx].send_reserved || head_rt.uop[head_idx].written_back ||
       head_rt.uop[head_idx].terminal || head_rt.uop[head_idx].fault ||
       head_rt.uop[head_idx].replay_pending || head_rt.uop[head_idx].canceled) begin
        clear_forward_store_baseline(lane);return 0;
    end
    fw=memblock_sync_pkg::vector_forward_store_wait;
    if(!fw.valid) begin
        clear_forward_store_baseline(lane);return 0;
    end
    if(fw.sample_seq!=sample_seq ||
       fw.raw_version!=memblock_sync_pkg::vector_flow_observation_version)
        return 0;
    if(fw.lq_flag!=ctx.head_lq.flag || fw.lq_value!=ctx.head_lq.value ||
       fw.rob_flag!=head_rt.rob_key.flag || fw.rob_value!=head_rt.rob_key.value ||
       fw.replay_slot>=72 || fw.block_sq_value>=MEMBLOCK_SQ_SIZE ||
       fw.sq_deq_value>=MEMBLOCK_SQ_SIZE || fw.sq_enq_value>=MEMBLOCK_SQ_SIZE ||
       fw.sq_data_ready_value>=MEMBLOCK_SQ_SIZE) begin
        clear_forward_store_baseline(lane);return 0;
    end
    block_sq='{flag:fw.block_sq_flag,value:6'(fw.block_sq_value)};
    sq_deq='{flag:fw.sq_deq_flag,value:6'(fw.sq_deq_value)};
    sq_enq='{flag:fw.sq_enq_flag,value:6'(fw.sq_enq_value)};
    sq_data_ready='{flag:fw.sq_data_ready_flag,value:6'(fw.sq_data_ready_value)};
    block_rob='{flag:fw.block_rob_flag,value:fw.block_rob_value};
    if(sq_deq==sq_enq || !sq_ptr_is_after(sq_enq,sq_deq) ||
       block_sq==sq_deq || block_sq==sq_enq ||
       !sq_ptr_is_after(block_sq,sq_deq) || !sq_ptr_is_after(sq_enq,block_sq) ||
       (sq_data_ready!=sq_deq && !sq_ptr_is_after(sq_data_ready,sq_deq)) ||
       !sq_ptr_is_after(sq_enq,sq_data_ready) ||
       sq_ptr_is_after(sq_data_ready,block_sq)) begin
        clear_forward_store_baseline(lane);return 0;
    end
    if(!fw.block_allocated || !fw.block_committed || !fw.block_addrvalid ||
       !fw.block_datavalid || fw.block_completed || !fw.block_unaligned ||
       fw.block_cross16 || fw.block_mmio || fw.block_nc ||
       fw.block_has_exception || fw.block_wait_store_s2 ||
       fw.block_st_data_ready!=fw.block_st_data_ready_reg ||
       fw.block_st_data_ready || fw.block_st_data_ready_reg ||
       (fw.block_isvec && !fw.block_vec_mb_commit) ||
       fw.block_rob_value>=MEMBLOCK_ROB_SIZE ||
       !rob_order_util::rob_is_after(head_rt.rob_key,block_rob)) begin
        clear_forward_store_baseline(lane);return 0;
    end
    if(!fw.deq_allocated || !fw.deq_committed || !fw.deq_addrvalid ||
       !fw.deq_datavalid || fw.deq_completed || fw.deq_unaligned ||
       fw.deq_cross16 || fw.deq_mmio || fw.deq_nc || fw.deq_has_exception ||
       fw.deq_wait_store_s2 || fw.deq_st_data_ready!=fw.deq_st_data_ready_reg ||
       !fw.deq_st_data_ready || !fw.deq_st_data_ready_reg ||
       (fw.deq_isvec && !fw.deq_vec_mb_commit)) begin
        clear_forward_store_baseline(lane);return 0;
    end
    if(!fw.sb_full || fw.sb_valid_mask!=16'hffff || !fw.sb_all_blocked ||
       !fw.sb_all_mshr_matched || fw.inflight_mshr_mask==0 ||
       (fw.sb_inflight_mask & fw.sb_sameblock_mask)!=0 ||
       (fw.sb_inflight_mask | fw.sb_sameblock_mask)!=16'hffff) begin
        clear_forward_store_baseline(lane);return 0;
    end
    external_ready=forward_store_mshr_external_ready(fw,sample_seq,mshr_ranks,max_rank);
    same=forward_store_baseline_matches(lane,ctx,fw,head_rt.dynamic_epoch);
    if(!same) begin
        establish_forward_store_baseline(lane,ctx,fw,head_rt.dynamic_epoch,
            mshr_ranks,max_rank,external_ready,sample_seq);
        if(!external_ready) return 0;
    end else begin
        // 同链无进展时保留超限状态。首次有效 rank 前按 16 个 source 的上限饱和。
        if(sample_seq<lane_forward_store_baseline[lane].last_sample) return 0;
        delta=sample_seq-lane_forward_store_baseline[lane].last_sample;
        lane_forward_store_baseline[lane].last_sample=sample_seq;
        if(external_ready && !lane_forward_store_baseline[lane].max_rank_valid) begin
            lane_forward_store_baseline[lane].mshr_rank=mshr_ranks;
            lane_forward_store_baseline[lane].max_rank=max_rank;
            lane_forward_store_baseline[lane].max_rank_valid=1'b1;
        end
        budget=lane_forward_store_baseline[lane].max_rank_valid ?
            (lane_forward_store_baseline[lane].max_rank+1)*1000+2000 : 16*1000+2000;
        if(lane_forward_store_baseline[lane].no_progress_samples>budget ||
           delta>budget-lane_forward_store_baseline[lane].no_progress_samples)
            lane_forward_store_baseline[lane].no_progress_samples=budget+1;
        else
            lane_forward_store_baseline[lane].no_progress_samples+=delta;
        if(!external_ready) return 0;
        if(mshr_ranks!=lane_forward_store_baseline[lane].mshr_rank) begin
            // 同组 FIFO 目标只能向队首移动。回退或交换时保留前次可信排位与预算。
            for(int unsigned source=0;source<16;source++)
                if(fw.inflight_mshr_mask[source] &&
                   mshr_ranks[source]>lane_forward_store_baseline[lane].mshr_rank[source]) return 0;
            establish_forward_store_baseline(lane,ctx,fw,head_rt.dynamic_epoch,
                mshr_ranks,max_rank,1'b1,sample_seq);
        end else if(lane_forward_store_baseline[lane].no_progress_samples>budget) return 0;
    end
    if(uvm_report_enabled(UVM_HIGH,UVM_INFO,"VEC_FORWARD_STORE_WAIT") &&
       lane_forward_store_wait_holds[lane]==0) begin
        window_ok=data.vector_external_provider.read_service_window(window);
        if(window_ok)
            `uvm_info("VEC_FORWARD_STORE_WAIT",$sformatf(
                "lane=%0d head_rob=%0d/%0d block_sq=%0d/%0d deq=%0d/%0d max_rank=%0d mshr_mask=%h no_progress=%0d service=%0d due=%0d sample=%0d",
                lane,head_rt.rob_key.flag,head_rt.rob_key.value,block_sq.flag,block_sq.value,
                sq_deq.flag,sq_deq.value,lane_forward_store_baseline[lane].max_rank,
                fw.inflight_mshr_mask,lane_forward_store_baseline[lane].no_progress_samples,
                window.service_cycle,window.due_cycle,sample_seq),UVM_HIGH)
        for(int unsigned source=0;source<16;source++)
            if(fw.inflight_mshr_mask[source] &&
               data.vector_external_provider.read_source(source,response) &&
               data.vector_external_provider.read_queue_rank(source,rank))
                `uvm_info("VEC_FORWARD_STORE_WAIT",$sformatf(
                    "source=%0d phase=%0d token=%0d rank=%0d line=%0h generation=%0d allocation=%0d",
                    source,response.phase,response.token,rank,response.line_addr,
                    fw.mshr_generation[source],fw.mshr_allocation_sample[source]),UVM_HIGH)
    end
    lane_forward_store_wait_holds[lane]++;
    return 1;
endfunction

// 抽象职责：证明当前ordinary ordered元素的MAB子请求正在等同一真实QUEUED响应。
// 只核验一个物理context，不补普通MISS键、不改预算/FLOW/WB/deq，也不提供进展清龄。
function bit memblock_vector_dispatch_xaction::ordered_mab_part_queued(
    input memblock_vector_runtime rt,input int unsigned idx,input int unsigned lane,input longint unsigned sample_seq,input bit macro_wait=0);
    memblock_sync_pkg::vector_mab_observation_t mab;
    memblock_sync_pkg::vector_ordered_element_t receipt;
    memblock_sync_pkg::vector_mab_binding_t expected,bound;
    memblock_sync_pkg::vector_lane_blocker_t blocker;
    memblock_sync_pkg::vector_ordered_internal_wait_t internal_wait;
    memblock_sync_pkg::vector_merge_validity_t merge;
    memblock_sync_pkg::vector_mshr_validity_t mshr;
    memblock_sync_pkg::vector_external_a_t accepted_a;
    memblock_sync_pkg::dispatch_raw_vec_flow_t allocation;
    memblock_vec_load_allocation_binding_t binding;
    memblock_vector_external_response_t response;
    bit fault_prefix;
    int unsigned prefix_head;
    status_transaction status;
    main_control_transaction tr;
    if(rt==null || lane>=2 || idx>=rt.data_uop_num || sample_seq!=memblock_sync_pkg::peek_current_dut_global_sample() ||
       !memblock_sync_pkg::normal_wait_freeze_current() || !memblock_sync_pkg::vector_lane_capture_current(sample_seq) ||
       !data.vector_runtime_is_live(rt.uid) || data.flush_in_progress || data.active_redirect.valid ||
       data.has_pending_redirect_drive() || data.vector_protected_rob.num()!=0 || data.vector_protected_sq.num()!=0 ||
       data.redirect_deleted_owner_window_active || data.is_global_stop_requested() || data.is_global_stop_prepare_requested() ||
       data.vector_external_provider==null || !data.vector_external_provider.healthy(sample_seq) ||
       scheduler==null || scheduler.lsq==null) return 0;
    status=data.get_status(rt.uid);tr=data.get_main_transaction(rt.uid);
    if(tr==null) return 0;
    if(tr.vec_table==null) return 0;
    fault_prefix=0;
    if(rt.fault_count!=0 || status.exception_pending || status.fault) begin
        if(!macro_wait || !ordered_fault_prefix_head(rt,prefix_head) || prefix_head!=idx) return 0;
        fault_prefix=1;
    end
    if(!rt.is_ordered || rt.is_store || rt.is_fof || rt.canceled || (!fault_prefix && rt.fault_count!=0) || rt.replay_pending_count!=0 ||
       tr.op_class!=MEMBLOCK_OP_CLASS_V_LOAD || tr.vec_table.static_cfg.v_form!=MEMBLOCK_VEC_FORM_NORMAL ||
       tr.vec_table.static_cfg.v_mode!=MEMBLOCK_VEC_MODE_INDEXED_ORDERED ||
       !status.active || status.rob_commit || status.redirect_pending || status.flushed || status.issue_killed ||
       (!fault_prefix && (status.exception_pending || status.fault)) || status.replay_pending ||
       rt.uop[idx].fire_count==0 || rt.uop[idx].last_fire_lane!=lane || rt.uop[idx].written_back ||
       rt.uop[idx].terminal || rt.uop[idx].fault || rt.uop[idx].canceled || rt.uop[idx].replay_pending ||
       rt.uop[idx].issue_pending || rt.uop[idx].send_reserved ||
       !data.vector_ordered_lq_ready(rt.uid,idx,scheduler.lsq.lq_deq_ptr,1) ||
       !rt.load_flow_budget_valid[idx] || rt.load_flow_budget[idx]==0 || rt.load_flow_budget[idx]>31 ||
       rt.load_flow_completed[idx]>=rt.load_flow_budget[idx] || rt.external_diagnostic_invalid[idx] ||
       rt.external_completed_count[idx]!=rt.load_flow_completed[idx] ||
       rt.external_key_count[idx]!=rt.external_completed_count[idx]) return 0;
    mab=memblock_sync_pkg::vector_mab;
    // 宏按仍活着的正式Merge槽读取真实接受历史；lane保留原最后元素/阻塞语义。
    if(macro_wait) receipt=memblock_sync_pkg::vector_ordered_element_by_slot[lane][mab.owner.slot];
    else receipt=memblock_sync_pkg::vector_ordered_element[lane];
    if(!mab.valid || !mab.has_miss || mab.poisoned || !mab.request_seen || mab.part_generation==0 ||
       mab.sample_seq!=memblock_sync_pkg::vector_external_capture_sample || !mab.owner.valid ||
       mab.owner.raw_version!=memblock_sync_pkg::vector_flow_observation_version ||
       mab.owner.reset_epoch!=memblock_sync_pkg::get_l2tlb_current_reset_epoch() ||
       mab.owner.rob_flag!=rt.rob_key.flag || mab.owner.rob_value!=rt.rob_key.value || mab.owner.uop_idx!=idx ||
       mab.owner.pdest!=tr.vec_table.uop[idx].pdest ||
       memblock_sync_pkg::vector_diag_merge_revoked[mab.owner.slot] ||
       memblock_sync_pkg::vector_diag_mshr_revoked[mab.mshr_id]) return 0;
    binding=rt.load_flow_allocation[idx];allocation=binding.allocation;
    merge=memblock_sync_pkg::vector_merge_validity[mab.owner.slot];
    if(!binding.valid || binding.uid!=rt.uid || binding.dynamic_epoch!=rt.dynamic_epoch || !allocation.allocation ||
       allocation.rob_flag!=rt.rob_key.flag || allocation.rob_value!=rt.rob_key.value ||
       allocation.uop_idx!=idx || allocation.pdest!=mab.owner.pdest || allocation.slot!=mab.owner.slot ||
       allocation.generation!=mab.owner.merge_generation || allocation.allocation_sample!=mab.owner.allocation_sample ||
       allocation.observation_version!=mab.owner.raw_version || allocation.allocation_sample<rt.uop[idx].last_fire_sample_seq ||
       !merge.valid || merge.rob_flag!=mab.owner.rob_flag || merge.rob_value!=mab.owner.rob_value ||
       merge.uop_idx!=idx || merge.pdest!=mab.owner.pdest || merge.generation!=mab.owner.merge_generation ||
       merge.allocation_sample!=mab.owner.allocation_sample ||
       !receipt.valid || receipt.raw_version!=mab.owner.raw_version || receipt.slot!=mab.owner.slot ||
       receipt.merge_generation!=mab.owner.merge_generation || receipt.allocation_sample!=mab.owner.allocation_sample ||
       receipt.rob_flag!=mab.owner.rob_flag || receipt.rob_value!=mab.owner.rob_value || receipt.uop_idx!=idx ||
       receipt.hw_uop_idx!=mab.owner.hw_uop_idx || receipt.pdest!=mab.owner.pdest ||
       receipt.elem_idx!=mab.owner.elem_idx || receipt.elem_inside!=mab.owner.elem_inside ||
       receipt.vaddr[49:0]!=mab.owner.vaddr || receipt.sample_seq<allocation.allocation_sample ||
       receipt.sample_seq>mab.first_request_sample || mab.first_request_sample==0 ||
       mab.first_request_sample>mab.request_sample || mab.request_sample>sample_seq ||
       mab.first_miss_sample<mab.first_request_sample || mab.first_miss_sample>mab.miss_sample ||
       mab.miss_sample>sample_seq || mab.request_fullva!=mab.owner.fullva) return 0;
    // 宏级最后flow沿原例外；多剩余flow可由同代内部stop2证明，不依赖新held。
    // lane级仍须原blocker，内部凭据只代替宏阻塞原因，后续精确QUEUED和绑定不变。
    if(!macro_wait || rt.load_flow_budget[idx]-rt.load_flow_completed[idx]!=1) begin
        blocker=memblock_sync_pkg::vector_lane_blocker[lane];
        if(!memblock_sync_pkg::vector_lane_ordered_wait[lane] || !blocker.valid ||
           blocker.sample_seq!=memblock_sync_pkg::vector_external_capture_sample || blocker.raw_version!=mab.owner.raw_version ||
           blocker.slot!=mab.owner.slot || blocker.generation!=mab.owner.merge_generation ||
           blocker.allocation_sample!=mab.owner.allocation_sample || blocker.rob_flag!=mab.owner.rob_flag ||
           blocker.rob_value!=mab.owner.rob_value || blocker.uop_idx!=idx || blocker.pdest!=mab.owner.pdest) begin
            if(!macro_wait) return 0;
            internal_wait=memblock_sync_pkg::vector_ordered_internal_wait[lane];
            if(!internal_wait.valid ||
               internal_wait.sample_seq!=memblock_sync_pkg::vector_external_capture_sample ||
               internal_wait.raw_version!=mab.owner.raw_version ||
               internal_wait.slot!=mab.owner.slot || internal_wait.generation!=mab.owner.merge_generation ||
               internal_wait.allocation_sample!=mab.owner.allocation_sample ||
               internal_wait.rob_flag!=mab.owner.rob_flag || internal_wait.rob_value!=mab.owner.rob_value ||
               internal_wait.uop_idx!=idx || internal_wait.pdest!=mab.owner.pdest) return 0;
        end
    end
    mshr=memblock_sync_pkg::vector_mshr_validity[mab.mshr_id];accepted_a=memblock_sync_pkg::vector_external_a[mab.mshr_id];
    if(!mshr.valid || mshr.generation!=mab.mshr_generation || mshr.allocation_sample!=mab.mshr_allocation_sample ||
       mshr.line_addr[47:6]!=mab.miss_paddr[47:6] || !accepted_a.valid || accepted_a.source!=mab.mshr_id ||
       accepted_a.raw_version!=mab.owner.raw_version || accepted_a.line_addr!=mshr.line_addr ||
       accepted_a.mshr_generation!=mshr.generation || accepted_a.mshr_allocation_sample!=mshr.allocation_sample ||
       accepted_a.accept_sample<mshr.allocation_sample || mshr.allocation_sample>mab.first_miss_sample ||
       accepted_a.accept_sample>sample_seq ||
       !data.vector_external_provider.read_source(mab.mshr_id,response) || response.phase!=MEMBLOCK_EXTERNAL_QUEUED ||
       response.source!=accepted_a.source || response.line_addr!=accepted_a.line_addr ||
       response.accept_sample!=accepted_a.accept_sample || response.token==0 || response.source_generation==0 ||
       response.reset_epoch!=mem_access_base_sequence::l2_response_reset_epoch || response.owner_generation==0 ||
       response.owner_generation!=mem_access_base_sequence::dcache_owner_generation) return 0;
    expected='0;expected.valid=1;expected.uid=rt.uid;expected.dynamic_epoch=rt.dynamic_epoch;
    expected.replay_seq=rt.uop[idx].replay_seq;expected.incarnation=mab.owner.incarnation;
    expected.part_generation=mab.part_generation;expected.raw_version=mab.owner.raw_version;
    expected.source=mab.mshr_id;expected.line_addr=accepted_a.line_addr;
    expected.mshr_generation=mshr.generation;expected.mshr_allocation_sample=mshr.allocation_sample;
    expected.a_accept_sample=accepted_a.accept_sample;expected.token=response.token;
    expected.source_generation=response.source_generation;expected.reset_epoch=response.reset_epoch;
    expected.owner_generation=response.owner_generation;bound=memblock_sync_pkg::vector_mab_binding;
    if(bound.poisoned) return 0;
    if(bound.valid && bound!=expected) begin
        memblock_sync_pkg::vector_mab_binding.poisoned=1;return 0;
    end
    if(!bound.valid) memblock_sync_pkg::vector_mab_binding=expected;
    mab_wait_proofs++;
    if(mab_wait_proofs==1 || mab_wait_proofs%1000==0)
        `uvm_info("VEC_ORDERED_MAB_EXTERNAL_WAIT",$sformatf("uid=%0d epoch=%0d uop=%0d lane=%0d part=%0d context=%0d source=%0d token=%0d first_req=%0d last_miss=%0d sample=%0d proofs=%0d",
            rt.uid,rt.dynamic_epoch,idx,lane,mab.cur_ptr,mab.part_generation,mab.mshr_id,response.token,
            mab.first_request_sample,mab.miss_sample,sample_seq,mab_wait_proofs),UVM_HIGH)
    return 1;
endfunction
// 抽象职责：在同一次真实driver计龄调用内消费已有blocker资格，不创建第二份可独立换代的绑定。
function bit memblock_vector_dispatch_xaction::lane_ordered_mab_external_wait(
    input int unsigned lane,input longint unsigned sample_seq);
    memblock_sync_pkg::vector_lane_blocker_t blocker;
    memblock_vec_issue_item_t held;
    memblock_vector_runtime held_rt;
    status_transaction held_status;
    memblock_uid_t uid;
    if(lane>=2 || !occupied[lane] || !lane_blocker_qualified[lane] ||
       lane_blocker_qualified_sample[lane]!=sample_seq ||
       !data.vector_same_issue_item(item_by_lane[lane],lane_progress_baseline[lane].held) ||
       dispatch_lane_canceled(lane)) return 0;
    held=item_by_lane[lane];
    if(held.kind!=MEMBLOCK_VEC_ISSUE_DATA || !data.vector_runtime_is_live(held.uid)) return 0;
    held_rt=data.vec_runtime_table[held.uid];held_status=data.get_status(held.uid);
    if(held_rt.dynamic_epoch!=held.dynamic_epoch || held.vuopIdx>=held_rt.data_uop_num ||
       held_rt.is_store || held_rt.is_fof || held_rt.canceled || held_rt.fault_count!=0 ||
       held_rt.replay_pending_count!=0 || !held_status.active || held_status.rob_commit ||
       held_status.redirect_pending || held_status.flushed || held_status.issue_killed ||
       held_status.exception_pending || held_status.fault || held_status.replay_pending ||
       !held_rt.uop[held.vuopIdx].issue_pending || !held_rt.uop[held.vuopIdx].send_reserved ||
       !held_rt.uop[held.vuopIdx].send_lane_valid || held_rt.uop[held.vuopIdx].send_lane!=lane ||
       held_rt.uop[held.vuopIdx].replay_seq!=held.replay_seq || held_rt.uop[held.vuopIdx].written_back ||
       held_rt.uop[held.vuopIdx].terminal || held_rt.uop[held.vuopIdx].fault ||
       held_rt.uop[held.vuopIdx].canceled || held_rt.uop[held.vuopIdx].replay_pending) return 0;
    blocker=memblock_sync_pkg::vector_lane_blocker[lane];blocker.sample_seq=0;
    if(blocker!=lane_progress_baseline[lane].blocker) return 0;
    uid=lane_progress_baseline[lane].uid;
    if(!data.vector_runtime_is_live(uid) ||
       !ordered_mab_part_queued(data.vec_runtime_table[uid],blocker.uop_idx,lane,sample_seq)) return 0;
    lane_blocker_qualified[lane]=0;
    return 1;
endfunction

// 抽象职责：证明最老ordered宏仅当前head的MAB元素可推进；后继保持原未发顺序边界。
function bit memblock_vector_dispatch_xaction::ordered_mab_oldest_external_wait_expected();
    memblock_uid_t uid;
    memblock_vector_runtime rt;
    status_transaction status;
    lsq_ctrl_model lsq;
    memblock_lq_key_t head;
    memblock_sync_pkg::vector_lane_blocker_t blocker;
    memblock_sync_pkg::dispatch_raw_vec_flow_t allocation;
    memblock_vector_external_dependency_t dependency;
    bit [MEMBLOCK_DUT_MAX_LS_ELEM-1:0] full_release_mask;
    longint unsigned sample_seq;
    int unsigned idx,lane,remaining,checked;
    bit found,all_misses,fault_prefix;
    string last_key;
    uid=data.dispatch_progress.terminal_done_uid;
    sample_seq=memblock_sync_pkg::peek_current_dut_global_sample();
    if(!memblock_sync_pkg::normal_wait_freeze_current() || !data.vector_runtime_is_live(uid) || data.flush_in_progress || data.active_redirect.valid ||
       data.has_pending_redirect_drive() || data.vector_protected_rob.num()!=0 ||
       data.vector_protected_sq.num()!=0 || data.redirect_deleted_owner_window_active ||
       data.vector_external_provider==null || !data.vector_external_provider.healthy(sample_seq) ||
       !memblock_sync_pkg::vector_lane_capture_current(sample_seq)) return 0;
    rt=data.vec_runtime_table[uid];status=data.get_status(uid);
    fault_prefix=0;
    if(rt.fault_count!=0 || status.exception_pending || status.fault) begin
        if(!ordered_fault_prefix_head(rt,idx)) return 0;
        fault_prefix=1;
    end
    if(!rt.is_ordered || rt.is_store || rt.is_fof || rt.canceled || (!fault_prefix && rt.fault_count!=0) ||
       rt.replay_pending_count!=0 || rt.data_uop_num==0 || rt.data_uop_num>8 || rt.range_size==0 ||
       rt.range_size>MEMBLOCK_DUT_MAX_LS_ELEM || !rt.initial_route_done ||
       rt.enqueued_count!=rt.data_uop_num || rt.routed_count!=rt.data_uop_num ||
       status.rob_commit || status.redirect_pending || status.flushed || status.issue_killed ||
       !status.active || (!fault_prefix && (status.exception_pending || status.fault)) || status.replay_pending) return 0;
    lsq=lsq_ctrl_model::get();head=lsq.lq_deq_ptr;
    full_release_mask='0;
    for(int unsigned i=0;i<rt.range_size;i++) full_release_mask[i]=1;
    found=fault_prefix;if(!fault_prefix) idx=0;
    if(!fault_prefix) for(int unsigned i=0;i<rt.data_uop_num;i++) begin
        if(!rt.uop[i].range_confirmed || !rt.uop[i].initial_routed || rt.uop[i].canceled ||
           rt.uop[i].fault || rt.uop[i].replay_pending) return 0;
        if(rt.uop[i].lq_start!=lsq.advance_lq_key(rt.uop[0].lq_start,i*rt.range_size)) return 0;
        if(!rt.uop[i].written_back) begin
            for(int unsigned offset=0;offset<rt.range_size;offset++) begin
                memblock_lq_map_key_t key;
                key=rob_order_util::lq_to_map_key(lsq.advance_lq_key(rt.uop[i].lq_start,offset));
                if(!data.vec_range_owner_by_lq.exists(key) || data.vec_range_owner_by_lq[key].uid!=uid ||
                   data.vec_range_owner_by_lq[key].dynamic_epoch!=rt.dynamic_epoch ||
                   data.vec_range_owner_by_lq[key].vuopIdx!=i) return 0;
            end
        end
        if(!found && rt.uop[i].written_back) begin
            if(!rt.uop[i].success || rt.uop[i].fire_count==0 || rt.uop[i].issue_pending ||
               rt.uop[i].send_reserved ||
               (rt.uop[i].released_mask & full_release_mask)!=full_release_mask) return 0;
            continue;
        end
        if(!found) begin
            if(rt.uop[i].fire_count==0 || rt.uop[i].issue_pending || rt.uop[i].send_reserved ||
               rt.uop[i].terminal || rt.uop[i].released_mask!=0 ||
               !data.vector_ordered_lq_ready(uid,i,head,1)) return 0;
            idx=i;found=1;
        end else begin
            if(rt.uop[i].fire_count!=0 || !rt.uop[i].issue_pending || rt.uop[i].send_reserved ||
               rt.uop[i].terminal || rt.uop[i].written_back || rt.uop[i].released_mask!=0 ||
               data.vector_ordered_lq_ready(uid,i,head,1)) return 0;
        end
    end
    if(!found) return 0;
    lane=rt.uop[idx].last_fire_lane;
    return ordered_mab_part_queued(rt,idx,lane,sample_seq,1);
endfunction

// 抽象职责：原同步发送链上的低频只读补证，输出来源水位，不把快照当完成/等待许可。
function void memblock_vector_dispatch_xaction::dump_macro_wait_evidence(input string reason);
    dump_one_macro_wait_evidence(data.dispatch_progress.terminal_done_uid,reason);
    if(data.vector_fof_owner_valid && data.vector_fof_uid!=data.dispatch_progress.terminal_done_uid)
        dump_one_macro_wait_evidence(data.vector_fof_uid,reason);
endfunction

function void memblock_vector_dispatch_xaction::dump_one_macro_wait_evidence(
    input memblock_uid_t uid,input string reason);
    memblock_vector_runtime rt;
    status_transaction status;
    memblock_vector_external_dependency_t dependency;
    memblock_vector_external_response_t response;
    memblock_sync_pkg::vector_merge_validity_t merge;
    memblock_sync_pkg::vector_mshr_validity_t mshr;
    memblock_sync_pkg::vector_external_a_t accepted;
    bit read_valid,healthy;
    longint unsigned sample_seq,published;
    sample_seq=memblock_sync_pkg::peek_current_dut_global_sample();
    if(uid>=data.status_by_uid.size() || !data.vec_runtime_table.exists(uid)) begin
        `uvm_info("VEC_MACRO_WAIT_MISSING",$sformatf("reason=%s uid=%0d sample=%0d status_size=%0d runtime_exists=%0b",
            reason,uid,sample_seq,data.status_by_uid.size(),data.vec_runtime_table.exists(uid)),UVM_HIGH)
        // 只在原低频dump补齐标量head证据，不消费诊断资格、不修改标量context。
        if(uvm_report_enabled(UVM_HIGH,UVM_INFO,"VEC_MACRO_WAIT_SCALAR") &&
           uid<data.status_by_uid.size() && uid<data.main_table_by_uid.size()) begin
            if(data.status_by_uid[uid]!=null && data.main_table_by_uid[uid]!=null) begin
                if(data.main_table_by_uid[uid].op_class inside
                    {MEMBLOCK_OP_CLASS_INT_LOAD,MEMBLOCK_OP_CLASS_FP_LOAD}) begin
                    status=data.status_by_uid[uid];healthy=0;published=0;
                    if(data.vector_external_provider!=null) begin
                        healthy=data.vector_external_provider.healthy(sample_seq);
                        published=data.vector_external_provider.published_sample();
                    end
                    `uvm_info("VEC_MACRO_WAIT_SCALAR",$sformatf("reason=%s uid=%0d epoch=%0d sample=%0d op=%0d vaddr=%h fuop=%h rob=%0d/%0d lq=%0d/%0d active=%0b enq=%0b dispatched=%0b wb=%0b load_wb=%0b commit=%0b deq=%0b terminal=%0b fault=%0b exception=%0b replay=%0b redirect=%0b flushed=%0b killed=%0b capture=%0b/%0d provider=%0d healthy=%0b split_sample=%0d split_reset=%0d flush=%0b redirect_active=%0b stop=%0b/%0b context=%p mab=%p",
                        reason,uid,status.dynamic_epoch,sample_seq,data.main_table_by_uid[uid].op_class,
                        data.main_table_by_uid[uid].vaddr,data.main_table_by_uid[uid].fuOpType,
                        status.robIdx_flag,status.robIdx_value,status.lqIdx_flag,status.lqIdx_value,
                        status.active,status.enq,status.load_dispatched,status.writeback,status.load_writeback,
                        status.rob_commit,status.lsq_deq,status.terminal_done,status.fault,status.exception_pending,
                        status.replay_pending,status.redirect_pending,status.flushed,status.issue_killed,
                        memblock_sync_pkg::vector_external_capture_valid,memblock_sync_pkg::vector_external_capture_sample,
                        published,healthy,data.split_observed_sample_seq,data.split_observed_reset_epoch,
                        data.flush_in_progress,data.active_redirect.valid,data.is_global_stop_prepare_requested(),
                        data.is_global_stop_requested(),status.first_split_access,memblock_sync_pkg::vector_scalar_mab),UVM_HIGH)
                    if(scheduler!=null)
                        if(scheduler.lsq!=null)
                            `uvm_info("VEC_MACRO_WAIT_SCALAR",$sformatf("uid=%0d sample=%0d lq_head=%p",uid,sample_seq,scheduler.lsq.lq_deq_ptr),UVM_HIGH)
                    for(int unsigned source_id=0;source_id<16;source_id++) begin
                        mshr=memblock_sync_pkg::vector_mshr_validity[source_id];
                        accepted=memblock_sync_pkg::vector_external_a[source_id];response='0;read_valid=0;
                        if(data.vector_external_provider!=null)
                            read_valid=data.vector_external_provider.read_source(source_id,response);
                        `uvm_info("VEC_MACRO_WAIT_SCALAR_DEP",$sformatf("reason=%s uid=%0d epoch=%0d sample=%0d source=%0d mshr=%p accepted_a=%p provider_read=%0b response=%p",
                            reason,uid,status.dynamic_epoch,sample_seq,source_id,mshr,accepted,read_valid,response),UVM_HIGH)
                    end
                end
            end
        end
        return;
    end
    if(data.status_by_uid[uid]==null || data.vec_runtime_table[uid]==null) begin
        `uvm_info("VEC_MACRO_WAIT_MISSING",$sformatf("reason=%s uid=%0d sample=%0d status_null=%0b runtime_null=%0b",
            reason,uid,sample_seq,data.status_by_uid[uid]==null,data.vec_runtime_table[uid]==null),UVM_HIGH)
        return;
    end
    rt=data.vec_runtime_table[uid];status=data.status_by_uid[uid];
    healthy=0;published=0;
    if(data.vector_external_provider!=null) begin
        healthy=data.vector_external_provider.healthy(sample_seq);
        published=data.vector_external_provider.published_sample();
    end
    `uvm_info("VEC_MACRO_WAIT_EVIDENCE",$sformatf("reason=%s uid=%0d epoch=%0d live=%0b rob=%0d/%0d store=%0b fof=%0b ordered=%0b DATA=%0d route=%0d enq=%0d WB=%0d faults=%0d replay=%0d released=%0d canceled=%0b sample=%0d capture_valid=%0b capture=%0d provider_sample=%0d healthy=%0b raw=%0d reset=%0d owner=%0d pending_lanes=%0b fof_owner=%0b/%0d/%0d status_active=%0b rob_commit=%0b redirect_pending=%0b flushed=%0b killed=%0b exception=%0b fault=%0b replay=%0b tail_prepared=%0b pending=%0b reserved=%0b issued=%0b wb=%0b canceled=%0b key_valid=%0b key=%p fire=%0b/%0d flush=%0b redirect=%0b pending_redirect=%0b protected_rob=%0d protected_sq=%0d deleted=%0b",
        reason,uid,rt.dynamic_epoch,data.vector_runtime_is_live(uid),rt.rob_key.flag,rt.rob_key.value,
        rt.is_store,rt.is_fof,rt.is_ordered,rt.data_uop_num,rt.routed_count,rt.enqueued_count,
        rt.written_back_count,rt.fault_count,rt.replay_pending_count,rt.released_count,rt.canceled,
        sample_seq,memblock_sync_pkg::vector_external_capture_valid,memblock_sync_pkg::vector_external_capture_sample,published,healthy,
        memblock_sync_pkg::vector_flow_observation_version,mem_access_base_sequence::l2_response_reset_epoch,
        mem_access_base_sequence::dcache_owner_generation,data.vector_driver_pending_mask,
        data.vector_fof_owner_valid,data.vector_fof_uid,data.vector_fof_epoch,status.active,status.rob_commit,
        status.redirect_pending,status.flushed,status.issue_killed,status.exception_pending,status.fault,status.replay_pending,
        rt.fof_tail_prepared,rt.fof_tail_pending,rt.fof_tail_reserved,rt.fof_tail_issued,
        rt.fof_tail_written_back,rt.fof_tail_canceled,rt.fof_tail_order_key_valid,rt.fof_tail_order_key,
        rt.fof_tail_fire_seen,rt.fof_tail_fire_sample,data.flush_in_progress,data.active_redirect.valid,
        data.has_pending_redirect_drive(),data.vector_protected_rob.num(),data.vector_protected_sq.num(),
        data.redirect_deleted_owner_window_active),UVM_HIGH)
    if(scheduler!=null && scheduler.lsq!=null)
        `uvm_info("VEC_MACRO_WAIT_HEAD",$sformatf("uid=%0d sample=%0d lq_head=%p",uid,sample_seq,scheduler.lsq.lq_deq_ptr),UVM_HIGH)
    `uvm_info("VEC_MACRO_WAIT_MAB",$sformatf("uid=%0d sample=%0d freeze_current=%0b merge_revoked=%h mshr_revoked=%h mab=%p binding=%p element0=%p element1=%p internal0=%p internal1=%p",
        uid,sample_seq,memblock_sync_pkg::normal_wait_freeze_current(),memblock_sync_pkg::vector_diag_merge_revoked,
        memblock_sync_pkg::vector_diag_mshr_revoked,memblock_sync_pkg::vector_mab,
        memblock_sync_pkg::vector_mab_binding,memblock_sync_pkg::vector_ordered_element[0],
        memblock_sync_pkg::vector_ordered_element[1],memblock_sync_pkg::vector_ordered_internal_wait[0],
        memblock_sync_pkg::vector_ordered_internal_wait[1]),UVM_HIGH)
    // 抽象职责：回读当前MAB source的私有响应身份，只补取证，不绑定或改变等待资格。
    if(memblock_sync_pkg::vector_mab.valid && memblock_sync_pkg::vector_mab.has_miss &&
       memblock_sync_pkg::vector_mab.mshr_id<16) begin
        mshr='0;accepted='0;response='0;read_valid=0;
        mshr=memblock_sync_pkg::vector_mshr_validity[memblock_sync_pkg::vector_mab.mshr_id];
        accepted=memblock_sync_pkg::vector_external_a[memblock_sync_pkg::vector_mab.mshr_id];
        if(data.vector_external_provider!=null)
            read_valid=data.vector_external_provider.read_source(memblock_sync_pkg::vector_mab.mshr_id,response);
        `uvm_info("VEC_MACRO_WAIT_MAB_DEP",$sformatf("uid=%0d epoch=%0d sample=%0d mab_source=%0d mshr=%p accepted_a=%p provider_read=%0b response=%p",
            uid,rt.dynamic_epoch,sample_seq,memblock_sync_pkg::vector_mab.mshr_id,
            mshr,accepted,read_valid,response),UVM_HIGH)
    end
    // 物理最大8 DATA；损坏数组只报告，不截断后冒充完整凭据。
    if(rt.data_uop_num==0 || rt.data_uop_num>8 || rt.range_size>MEMBLOCK_DUT_MAX_LS_ELEM ||
       rt.uop.size()!=rt.data_uop_num || rt.load_flow_budget.size()!=rt.data_uop_num ||
       rt.load_flow_budget_valid.size()!=rt.data_uop_num || rt.load_flow_completed.size()!=rt.data_uop_num ||
       rt.external_key_count.size()!=rt.data_uop_num || rt.external_completed_count.size()!=rt.data_uop_num ||
       rt.external_diagnostic_invalid.size()!=rt.data_uop_num || rt.load_flow_allocation.size()!=rt.data_uop_num ||
       rt.external_dependencies.num()>31*rt.data_uop_num) begin
        `uvm_info("VEC_MACRO_WAIT_BOUNDS","incomplete evidence: runtime diagnostic bounds invalid",UVM_HIGH)
        return;
    end
    for(int unsigned idx=0;idx<rt.data_uop_num;idx++)
        `uvm_info("VEC_MACRO_WAIT_DATA",$sformatf("uid=%0d epoch=%0d idx=%0d sample=%0d runtime=%p allocation=%p budget_valid=%0b budget=%0d completed=%0d keys=%0d external_completed=%0d invalid=%0b",
            uid,rt.dynamic_epoch,idx,sample_seq,rt.uop[idx],rt.load_flow_allocation[idx],
            rt.load_flow_budget_valid[idx],rt.load_flow_budget[idx],rt.load_flow_completed[idx],
            rt.external_key_count[idx],rt.external_completed_count[idx],rt.external_diagnostic_invalid[idx]),UVM_HIGH)
    foreach(rt.external_dependencies[key]) begin
        dependency=rt.external_dependencies[key];
        if(dependency.completed) continue;
        if(dependency.miss.slot>=16 || dependency.miss.mshr_id>=16) begin
            `uvm_info("VEC_MACRO_WAIT_BOUNDS",$sformatf("reason=%s uid=%0d sample=%0d key=%s incomplete: slot=%0d mshr=%0d not read",
                reason,uid,sample_seq,key,dependency.miss.slot,dependency.miss.mshr_id),UVM_HIGH)
            return;
        end
        merge='0;mshr='0;accepted='0;response='0;read_valid=0;
        if(dependency.miss.slot<16) merge=memblock_sync_pkg::vector_merge_validity[dependency.miss.slot];
        if(dependency.miss.mshr_id<16) begin
            mshr=memblock_sync_pkg::vector_mshr_validity[dependency.miss.mshr_id];
            accepted=memblock_sync_pkg::vector_external_a[dependency.miss.mshr_id];
            if(data.vector_external_provider!=null)
                read_valid=data.vector_external_provider.read_source(dependency.miss.mshr_id,response);
        end
        `uvm_info("VEC_MACRO_WAIT_DEP",$sformatf("uid=%0d epoch=%0d sample=%0d key=%s dependency=%p merge=%p mshr=%p accepted_a=%p provider_read=%0b response=%p",
            uid,rt.dynamic_epoch,sample_seq,key,dependency,merge,mshr,accepted,read_valid,response),UVM_HIGH)
    end
endfunction
// 抽象职责：只辨认最老普通ordered load的部分初始入队，不授予等待资格或制造进展。
function bit memblock_vector_dispatch_xaction::ordered_partial_diagnostic_candidate();
    memblock_uid_t uid;
    memblock_vector_runtime rt;
    status_transaction status;
    uid=data.dispatch_progress.terminal_done_uid;
    if(!data.vector_runtime_is_live(uid)) return 0;
    rt=data.vec_runtime_table[uid];status=data.get_status(uid);
    return rt.is_ordered && !rt.is_store && !rt.is_fof && !rt.canceled &&
        rt.fault_count==0 && rt.replay_pending_count==0 && !rt.initial_route_done &&
        rt.enqueued_count>0 && rt.enqueued_count<rt.data_uop_num &&
        status.active && !status.enq && !status.rob_commit && !status.terminal_done &&
        !status.redirect_pending && !status.flushed && !status.issue_killed &&
        !status.exception_pending && !status.fault && !status.replay_pending &&
        data.get_main_transaction(uid).vec_table.static_cfg.v_form==MEMBLOCK_VEC_FORM_NORMAL &&
        data.get_main_transaction(uid).vec_table.static_cfg.v_mode==MEMBLOCK_VEC_MODE_INDEXED_ORDERED;
endfunction

// 抽象职责：仅挑选可能需要同sample延后结算的最老ordered load；完整许可留给finish重核。
function bit memblock_vector_dispatch_xaction::ordered_pre_a_diagnostic_candidate();
    memblock_uid_t uid;
    memblock_vector_runtime rt;
    status_transaction status;
    memblock_sync_pkg::vector_mshr_validity_t mshr;
    memblock_sync_pkg::vector_external_a_t accepted_a,internal_a;
    bit has_unfinished_handled_miss;
    uid=data.dispatch_progress.terminal_done_uid;
    if(!data.vector_runtime_is_live(uid) || data.flush_in_progress || data.active_redirect.valid ||
       data.has_pending_redirect_drive() || data.is_global_stop_prepare_requested() ||
       data.is_global_stop_requested() || data.vector_protected_rob.num()!=0 ||
       data.vector_protected_sq.num()!=0 || data.redirect_deleted_owner_window_active) return 0;
    rt=data.vec_runtime_table[uid];status=data.get_status(uid);
    has_unfinished_handled_miss=0;
    if(rt.external_dependencies.num()>31*rt.data_uop_num) return 0;
    foreach(rt.external_dependencies[key]) begin
        if(!rt.external_dependencies[key].completed && rt.external_dependencies[key].has_miss &&
           rt.external_dependencies[key].miss.external_miss &&
           rt.external_dependencies[key].miss.handled_by_mshr &&
           !rt.external_dependencies[key].miss.invalid_observation &&
           !rt.external_dependencies[key].miss.invalid_allocation &&
           rt.external_dependencies[key].miss.mshr_id<16) begin
            mshr=memblock_sync_pkg::vector_mshr_validity[rt.external_dependencies[key].miss.mshr_id];
            accepted_a=memblock_sync_pkg::vector_external_a[rt.external_dependencies[key].miss.mshr_id];
            internal_a=memblock_sync_pkg::vector_internal_a[rt.external_dependencies[key].miss.mshr_id];
            if(mshr.valid && mshr.generation==rt.external_dependencies[key].miss.mshr_generation &&
               mshr.allocation_sample==rt.external_dependencies[key].miss.mshr_allocation_sample &&
               !accepted_a.valid && !internal_a.valid) has_unfinished_handled_miss=1;
        end
    end
    return has_unfinished_handled_miss && rt.is_ordered && !rt.is_store && !rt.is_fof && !rt.canceled &&
       rt.fault_count==0 && rt.replay_pending_count==0 && rt.data_uop_num!=0 &&
       rt.initial_route_done && rt.enqueued_count==rt.data_uop_num && rt.routed_count==rt.data_uop_num &&
       status.active && !status.rob_commit && !status.terminal_done && !status.redirect_pending &&
       !status.flushed && !status.issue_killed && !status.exception_pending && !status.fault &&
       !status.replay_pending;
endfunction

// 抽象职责：在驱动后确认本边沿发布完成，复制两个FIFO末项；不消费、不等待未来时钟。
// 高频只读固定水位；shadow和上一已drain控制快照仍属于n-1，不能要求未来N[n]。
function bit memblock_vector_dispatch_xaction::ordered_partial_sample_settled(
    input longint unsigned sample_seq,
    output memblock_sync_pkg::dispatch_raw_cancel_snapshot_t ctrl_snapshot,
    output memblock_sync_pkg::dispatch_lsq_source_offer_t source_offer);
    ctrl_snapshot='{default:'0};source_offer='{default:'0};
    if(sample_seq<=1 || memblock_sync_pkg::peek_current_dut_global_sample()!=sample_seq ||
       scheduler==null || scheduler.lsq==null ||
       scheduler.lsq.shadow_last_sample_seq+1!=sample_seq ||
       memblock_sync_pkg::raw_cancel_snapshot_q.size()==0 ||
       memblock_sync_pkg::lsq_source_offer_q.size()==0 || data.vector_external_provider==null) return 0;
    ctrl_snapshot=memblock_sync_pkg::raw_cancel_snapshot_q[$];
    source_offer=memblock_sync_pkg::lsq_source_offer_q[$];
    return ctrl_snapshot.valid && ctrl_snapshot.complete && ctrl_snapshot.backend_done &&
        ctrl_snapshot.sample_seq==sample_seq &&
        ctrl_snapshot.control_reset_epoch==memblock_sync_pkg::control_reset_epoch &&
        source_offer.valid && source_offer.launch_sample_seq==sample_seq &&
        source_offer.target_sample_seq==sample_seq && source_offer.dut_sample_seq==sample_seq+1 &&
        source_offer.control_reset_epoch==memblock_sync_pkg::control_reset_epoch &&
        data.vector_external_provider.published_sample()==sample_seq &&
        memblock_sync_pkg::vector_lane_capture_current(sample_seq) &&
        memblock_sync_pkg::vector_external_capture_sample==sample_seq &&
        memblock_sync_pkg::normal_wait_freeze_current();
endfunction

// 抽象职责：证明7/8等部分入队窗口中只有DATA0能执行，且它只等精确QUEUED响应。
// 每拍最多8个DATA、8×MAX个owner和31×8个依赖；不改执行、资源、排期或原超时。
function bit memblock_vector_dispatch_xaction::ordered_partial_oldest_external_wait_expected(
    input longint unsigned sample_seq,
    input memblock_sync_pkg::dispatch_raw_cancel_snapshot_t ctrl_snapshot,
    input memblock_sync_pkg::dispatch_lsq_source_offer_t source_offer);
    memblock_uid_t uid;
    memblock_vector_runtime rt;
    main_control_transaction tr;
    lsq_ctrl_model lsq;
    memblock_op_behavior_t behavior;
    memblock_sync_pkg::dispatch_raw_cancel_snapshot_t previous;
    memblock_vec_uop_runtime_t blank_uop;
    memblock_vec_entry_owner_t owner;
    memblock_lq_key_t expected,key;
    memblock_lq_map_key_t map_key;
    memblock_vector_external_dependency_t dependency;
    memblock_sync_pkg::dispatch_raw_vec_flow_t allocation,miss;
    memblock_sync_pkg::vector_ordered_internal_wait_t internal_wait;
    int unsigned prefix,range_size,lane,seen,unfinished,completed;
    string last_key;
    bit capacity_wait;
    if(!ordered_partial_diagnostic_candidate() || sample_seq<=1 ||
       memblock_sync_pkg::peek_current_dut_global_sample()!=sample_seq ||
       data.is_global_stop_requested() || data.issue_blocked_by_global_flush() ||
       data.redirect_deleted_owner_window_pending() || data.vector_protected_rob.num()!=0 ||
       data.vector_protected_sq.num()!=0 || data.vector_external_provider==null ||
       !data.vector_external_provider.healthy(sample_seq) ||
       data.vector_external_provider.published_sample()!=sample_seq ||
       !memblock_sync_pkg::vector_lane_capture_current(sample_seq) ||
       !memblock_sync_pkg::normal_wait_freeze_current() || scheduler==null || scheduler.lsq==null) begin
        if(uvm_report_enabled(UVM_DEBUG,UVM_INFO,"VEC_PARTIAL_PROOF_EVIDENCE"))
            `uvm_info("VEC_PARTIAL_PROOF_EVIDENCE",$sformatf("PROOF_REJECT stage=1 sample=%0d",sample_seq),UVM_DEBUG)
        return 0;
    end
    uid=data.dispatch_progress.terminal_done_uid;rt=data.vec_runtime_table[uid];
    tr=data.get_main_transaction(uid);lsq=scheduler.lsq;
    prefix=rt.enqueued_count;range_size=rt.range_size;
    if(rt.data_uop_num==0 || rt.data_uop_num>8 || prefix>=rt.data_uop_num ||
       rt.uop.size()<rt.data_uop_num || tr.vec_table.uop.size()<rt.data_uop_num ||
       rt.load_flow_budget_valid.size()<rt.data_uop_num || rt.load_flow_budget.size()<rt.data_uop_num ||
       rt.load_flow_completed.size()<rt.data_uop_num || rt.load_flow_allocation.size()<rt.data_uop_num ||
       rt.last_completed_load_flow.size()<rt.data_uop_num || rt.external_key_count.size()<rt.data_uop_num ||
       rt.external_completed_count.size()<rt.data_uop_num ||
       rt.external_diagnostic_invalid.size()<rt.data_uop_num || rt.last_handled_miss_key.size()<rt.data_uop_num ||
       lsq.lq_deq_ptr.value>=MEMBLOCK_LQ_SIZE || lsq.lq_enq_ptr.value>=MEMBLOCK_LQ_SIZE || range_size==0 ||
       range_size>MEMBLOCK_DUT_MAX_LS_ELEM || rt.routed_count!=prefix ||
       data.get_next_new_admit_uid()!=uid || !seq_csr_common::enq_config_allows_nonzero() ||
       data.lsq_sequence_pending_sample || data.lsq_sequence_atomic_token_pending ||
       data.control_barrier_blocks_admission(uid) || rt.written_back_count!=0 ||
       rt.released_count!=0 || rt.outstanding_count!=1) begin
        if(uvm_report_enabled(UVM_DEBUG,UVM_INFO,"VEC_PARTIAL_PROOF_EVIDENCE"))
            `uvm_info("VEC_PARTIAL_PROOF_EVIDENCE",$sformatf("PROOF_REJECT stage=2 sample=%0d",sample_seq),UVM_DEBUG)
        return 0;
    end
    // 容量不足仅支持已证实的8个DATA、4项前缀、F16/free8形状；不按seed或UID特判。
    capacity_wait=rt.data_uop_num==8 && prefix==4 && range_size==16 && lsq.lq_free_count==8;
    behavior=lsq_ctrl_model::derive_vector_behavior(tr);
    if(!behavior.uses_lq || behavior.uses_sq || behavior.num_ls_elem!=range_size ||
       (!lsq.can_allocate(behavior) && !capacity_wait) || rt.uop[prefix].allocation_valid) begin
        if(uvm_report_enabled(UVM_DEBUG,UVM_INFO,"VEC_PARTIAL_PROOF_EVIDENCE"))
            `uvm_info("VEC_PARTIAL_PROOF_EVIDENCE",$sformatf("PROOF_REJECT stage=3 sample=%0d",sample_seq),UVM_DEBUG)
        return 0;
    end
    // 当前cancel是保持值；相同的非零值（实测16）不代表本拍又取消16项。
    if(!ctrl_snapshot.valid || !ctrl_snapshot.complete || !ctrl_snapshot.backend_done ||
       ctrl_snapshot.sample_seq!=sample_seq ||
       ctrl_snapshot.control_reset_epoch!=memblock_sync_pkg::control_reset_epoch ||
       ctrl_snapshot.lq_deq_count!=0 || ctrl_snapshot.sq_deq_count!=0 ||
       !data.get_latest_ctrl_sample_snapshot(previous) || !previous.valid ||
       !previous.complete || !previous.backend_done || previous.sample_seq+1!=sample_seq ||
       previous.control_reset_epoch!=ctrl_snapshot.control_reset_epoch ||
       previous.lq_cancel_count!=ctrl_snapshot.lq_cancel_count ||
       previous.sq_cancel_count!=ctrl_snapshot.sq_cancel_count ||
       !source_offer.valid || source_offer.launch_sample_seq!=sample_seq ||
       source_offer.target_sample_seq!=sample_seq || source_offer.dut_sample_seq!=sample_seq+1 ||
       source_offer.control_reset_epoch!=ctrl_snapshot.control_reset_epoch ||
       source_offer.need_alloc_nonzero || source_offer.fire_mask!=0 ||
       source_offer.lq_alloc!=0 || source_offer.sq_alloc!=0) begin
        if(uvm_report_enabled(UVM_DEBUG,UVM_INFO,"VEC_PARTIAL_PROOF_EVIDENCE"))
            `uvm_info("VEC_PARTIAL_PROOF_EVIDENCE",$sformatf("PROOF_REJECT stage=4 sample=%0d",sample_seq),UVM_DEBUG)
        return 0;
    end
    if(!lsq.shadow_baseline_valid || lsq.shadow_last_sample_seq+1!=sample_seq ||
       lsq.shadow_control_reset_epoch!=ctrl_snapshot.control_reset_epoch ||
       !lsq.rtl_admission_ready() || !lsq.rtl_redirect_pipeline_idle() ||
       lsq.shadow_iq_recompute_hold || lsq.shadow_source_offer_valid ||
       lsq.lq_enq_ptr!=lsq.shadow_lq_enq_ptr || lsq.sq_enq_ptr!=lsq.shadow_sq_enq_ptr ||
       lsq.lq_free_count!=lsq.shadow_lq_credit ||
       (capacity_wait ? (lsq.can_allocate(behavior) || lsq.shadow_lq_credit>=range_size ||
                         data.redirect_deleted_lq_owner_by_key.num()!=0) :
                        (!lsq.shadow_q_valid[0] || lsq.shadow_q_uid[0]!=uid ||
                         !lsq.shadow_q_is_load[0] || lsq.shadow_q_is_store[0] || lsq.shadow_q_is_atomic[0] ||
                         lsq.shadow_conserve_flow_total[0]!=16 || lsq.shadow_lq_credit>16 ||
                         lsq.shadow_lq_credit<range_size)) ||
       prefix*range_size>MEMBLOCK_LQ_SIZE ||
       lsq.lq_free_count!=MEMBLOCK_LQ_SIZE-prefix*range_size) begin
        if(uvm_report_enabled(UVM_DEBUG,UVM_INFO,"VEC_PARTIAL_PROOF_EVIDENCE"))
            `uvm_info("VEC_PARTIAL_PROOF_EVIDENCE",$sformatf("PROOF_REJECT stage=5 sample=%0d",sample_seq),UVM_DEBUG)
        return 0;
    end
    for(int unsigned i=0;i<MEMBLOCK_DUT_LSQ_ENQ_SLOT_NUM;i++)
        if(lsq.shadow_d_valid[i] || lsq.shadow_r_valid[i] || ((capacity_wait || i!=0) && lsq.shadow_q_valid[i])) begin
        if(uvm_report_enabled(UVM_DEBUG,UVM_INFO,"VEC_PARTIAL_PROOF_EVIDENCE"))
            `uvm_info("VEC_PARTIAL_PROOF_EVIDENCE",$sformatf("PROOF_REJECT stage=6 sample=%0d",sample_seq),UVM_DEBUG)
        return 0;
    end
    // 在任何集合遍历前先检查基数上界；所有owner必须恰为本宏连续未释放前缀。
    if(rt.external_dependencies.num()>31*rt.data_uop_num || data.uid_by_lq.num()!=0 ||
       data.vec_range_owner_by_lq.num()!=prefix*range_size) begin
        if(uvm_report_enabled(UVM_DEBUG,UVM_INFO,"VEC_PARTIAL_PROOF_EVIDENCE"))
            `uvm_info("VEC_PARTIAL_PROOF_EVIDENCE",$sformatf("PROOF_REJECT stage=7 sample=%0d",sample_seq),UVM_DEBUG)
        return 0;
    end
    expected=lsq.lq_deq_ptr;
    for(int unsigned i=0;i<prefix;i++) begin
        if(!rt.uop[i].allocation_valid || !rt.uop[i].allocation_sampled ||
           rt.uop[i].allocation_sample_seq==0 || rt.uop[i].allocation_sample_seq>sample_seq ||
           !rt.uop[i].range_confirmed || !rt.uop[i].initial_routed ||
           rt.uop[i].lq_start!=expected || rt.uop[i].released_mask!=0 ||
           rt.uop[i].send_reserved || rt.uop[i].written_back || rt.uop[i].terminal ||
           rt.uop[i].success || rt.uop[i].fault || rt.uop[i].canceled ||
           rt.uop[i].replay_pending || rt.uop[i].replay_seq!=0 || rt.uop[i].feedback_success_seen) begin
        if(uvm_report_enabled(UVM_DEBUG,UVM_INFO,"VEC_PARTIAL_PROOF_EVIDENCE"))
            `uvm_info("VEC_PARTIAL_PROOF_EVIDENCE",$sformatf("PROOF_REJECT stage=8 sample=%0d",sample_seq),UVM_DEBUG)
        return 0;
    end
        if(i==0) begin
            if(rt.uop[i].fire_count!=1 || !rt.uop[i].issue_accepted || rt.uop[i].issue_pending ||
               !data.vector_ordered_lq_ready(uid,i,lsq.lq_deq_ptr,1)) begin
        if(uvm_report_enabled(UVM_DEBUG,UVM_INFO,"VEC_PARTIAL_PROOF_EVIDENCE"))
            `uvm_info("VEC_PARTIAL_PROOF_EVIDENCE",$sformatf("PROOF_REJECT stage=9 sample=%0d",sample_seq),UVM_DEBUG)
        return 0;
    end
        end else if(rt.uop[i].fire_count!=0 || rt.uop[i].issue_accepted ||
                    !rt.uop[i].issue_pending || rt.uop[i].send_lane_valid ||
                    data.vector_ordered_lq_ready(uid,i,lsq.lq_deq_ptr,1)) begin
        if(uvm_report_enabled(UVM_DEBUG,UVM_INFO,"VEC_PARTIAL_PROOF_EVIDENCE"))
            `uvm_info("VEC_PARTIAL_PROOF_EVIDENCE",$sformatf("PROOF_REJECT stage=10 sample=%0d",sample_seq),UVM_DEBUG)
        return 0;
    end
        for(int unsigned offset=0;offset<range_size;offset++) begin
            key=lsq.advance_lq_key(expected,offset);map_key=rob_order_util::lq_to_map_key(key);
            if(!data.vec_range_owner_by_lq.exists(map_key) ||
               data.redirect_deleted_lq_owner_by_key.exists(map_key)) begin
        if(uvm_report_enabled(UVM_DEBUG,UVM_INFO,"VEC_PARTIAL_PROOF_EVIDENCE"))
            `uvm_info("VEC_PARTIAL_PROOF_EVIDENCE",$sformatf("PROOF_REJECT stage=11 sample=%0d",sample_seq),UVM_DEBUG)
        return 0;
    end
            owner=data.vec_range_owner_by_lq[map_key];
            if(owner.uid!=uid || owner.dynamic_epoch!=rt.dynamic_epoch ||
               owner.vuopIdx!=i || owner.offset!=offset) begin
        if(uvm_report_enabled(UVM_DEBUG,UVM_INFO,"VEC_PARTIAL_PROOF_EVIDENCE"))
            `uvm_info("VEC_PARTIAL_PROOF_EVIDENCE",$sformatf("PROOF_REJECT stage=12 sample=%0d",sample_seq),UVM_DEBUG)
        return 0;
    end
        end
        expected=lsq.advance_lq_key(expected,range_size);
    end
    if(expected!=lsq.lq_enq_ptr) begin
        if(uvm_report_enabled(UVM_DEBUG,UVM_INFO,"VEC_PARTIAL_PROOF_EVIDENCE"))
            `uvm_info("VEC_PARTIAL_PROOF_EVIDENCE",$sformatf("PROOF_REJECT stage=13 sample=%0d",sample_seq),UVM_DEBUG)
        return 0;
    end
    for(int unsigned offset=0;offset<range_size;offset++) begin
        map_key=rob_order_util::lq_to_map_key(lsq.advance_lq_key(expected,offset));
        if(data.uid_by_lq.exists(map_key) || data.vec_range_owner_by_lq.exists(map_key) ||
           data.redirect_deleted_lq_owner_by_key.exists(map_key)) begin
        if(uvm_report_enabled(UVM_DEBUG,UVM_INFO,"VEC_PARTIAL_PROOF_EVIDENCE"))
            `uvm_info("VEC_PARTIAL_PROOF_EVIDENCE",$sformatf("PROOF_REJECT stage=14 sample=%0d",sample_seq),UVM_DEBUG)
        return 0;
    end
    end
    blank_uop='{default:'0};
    for(int unsigned i=prefix;i<rt.data_uop_num;i++)
        if(rt.uop[i]!=blank_uop) begin
        if(uvm_report_enabled(UVM_DEBUG,UVM_INFO,"VEC_PARTIAL_PROOF_EVIDENCE"))
            `uvm_info("VEC_PARTIAL_PROOF_EVIDENCE",$sformatf("PROOF_REJECT stage=15 sample=%0d",sample_seq),UVM_DEBUG)
        return 0;
    end
    // 非head DATA没有任何FLOW、分配或依赖。唯一未完成MISS必须由真实集合证实。
    for(int unsigned i=1;i<rt.data_uop_num;i++)
        if(rt.load_flow_budget_valid[i] || rt.load_flow_budget[i]!=0 || rt.load_flow_completed[i]!=0 ||
           rt.load_flow_allocation[i].valid || rt.load_flow_allocation[i].allocation.allocation ||
           rt.external_key_count[i]!=0 || rt.external_completed_count[i]!=0 ||
           rt.external_diagnostic_invalid[i] || rt.last_handled_miss_key[i]!="" ||
           rt.last_completed_load_flow[i].sample_seq!=0) begin
        if(uvm_report_enabled(UVM_DEBUG,UVM_INFO,"VEC_PARTIAL_PROOF_EVIDENCE"))
            `uvm_info("VEC_PARTIAL_PROOF_EVIDENCE",$sformatf("PROOF_REJECT stage=16 sample=%0d",sample_seq),UVM_DEBUG)
        return 0;
    end
    if(!rt.load_flow_budget_valid[0] || rt.load_flow_budget[0]==0 || rt.load_flow_budget[0]>31 ||
       rt.external_diagnostic_invalid[0] || rt.load_flow_completed[0]>=rt.load_flow_budget[0] ||
       rt.external_completed_count[0]!=rt.load_flow_completed[0] ||
       rt.completed_load_flow_count!=rt.load_flow_completed[0] ||
       rt.external_key_count[0]>rt.load_flow_budget[0]) begin
        if(uvm_report_enabled(UVM_DEBUG,UVM_INFO,"VEC_PARTIAL_PROOF_EVIDENCE"))
            `uvm_info("VEC_PARTIAL_PROOF_EVIDENCE",$sformatf("PROOF_REJECT stage=17 sample=%0d",sample_seq),UVM_DEBUG)
        return 0;
    end
    seen=0;unfinished=0;completed=0;last_key="";
    foreach(rt.external_dependencies[dep_key]) begin
        dependency=rt.external_dependencies[dep_key];seen++;
        if(dependency.miss.uop_idx!=0) begin
        if(uvm_report_enabled(UVM_DEBUG,UVM_INFO,"VEC_PARTIAL_PROOF_EVIDENCE"))
            `uvm_info("VEC_PARTIAL_PROOF_EVIDENCE",$sformatf("PROOF_REJECT stage=18 sample=%0d",sample_seq),UVM_DEBUG)
        return 0;
    end
        if(dependency.completed) completed++;
        else begin
            unfinished++;last_key=dep_key;
            if(!dependency.has_miss || !dependency.miss.external_miss ||
               !dependency.miss.handled_by_mshr) begin
        if(uvm_report_enabled(UVM_DEBUG,UVM_INFO,"VEC_PARTIAL_PROOF_EVIDENCE"))
            `uvm_info("VEC_PARTIAL_PROOF_EVIDENCE",$sformatf("PROOF_REJECT stage=19 sample=%0d",sample_seq),UVM_DEBUG)
        return 0;
    end
        end
    end
    if(seen!=rt.external_key_count[0] || completed!=rt.external_completed_count[0] ||
       unfinished!=1 || last_key=="" || last_key!=rt.last_handled_miss_key[0]) begin
        if(uvm_report_enabled(UVM_DEBUG,UVM_INFO,"VEC_PARTIAL_PROOF_EVIDENCE"))
            `uvm_info("VEC_PARTIAL_PROOF_EVIDENCE",$sformatf("PROOF_REJECT stage=20 sample=%0d",sample_seq),UVM_DEBUG)
        return 0;
    end
    lane=rt.uop[0].last_fire_lane;
    if(lane>=2) begin
        if(uvm_report_enabled(UVM_DEBUG,UVM_INFO,"VEC_PARTIAL_PROOF_EVIDENCE"))
            `uvm_info("VEC_PARTIAL_PROOF_EVIDENCE",$sformatf("PROOF_REJECT stage=21 sample=%0d",sample_seq),UVM_DEBUG)
        return 0;
    end
    internal_wait=memblock_sync_pkg::vector_ordered_internal_wait[lane];
    allocation=rt.load_flow_allocation[0].allocation;miss=rt.external_dependencies[last_key].miss;
    if(!internal_wait.valid || internal_wait.sample_seq!=sample_seq ||
       internal_wait.raw_version!=memblock_sync_pkg::vector_flow_observation_version ||
       internal_wait.slot>=16 || miss.mshr_id>=16 || internal_wait.slot!=allocation.slot ||
       internal_wait.generation!=allocation.generation || internal_wait.allocation_sample!=allocation.allocation_sample ||
       internal_wait.rob_flag!=rt.rob_key.flag || internal_wait.rob_value!=rt.rob_key.value ||
       internal_wait.uop_idx!=0 || internal_wait.pdest!=allocation.pdest ||
       miss.slot!=internal_wait.slot || miss.generation!=internal_wait.generation ||
       miss.allocation_sample!=internal_wait.allocation_sample ||
       memblock_sync_pkg::vector_diag_merge_revoked[internal_wait.slot] ||
       memblock_sync_pkg::vector_diag_mshr_revoked[miss.mshr_id]) begin
        if(uvm_report_enabled(UVM_DEBUG,UVM_INFO,"VEC_PARTIAL_PROOF_EVIDENCE"))
            `uvm_info("VEC_PARTIAL_PROOF_EVIDENCE",$sformatf("PROOF_REJECT stage=22 sample=%0d",sample_seq),UVM_DEBUG)
        return 0;
    end
    // 原helper唯一允许的副作用是封存同一精确响应binding，不能增加完成或重置年龄。
    if(uvm_report_enabled(UVM_DEBUG,UVM_INFO,"VEC_PARTIAL_PROOF_EVIDENCE"))
        `uvm_info("VEC_PARTIAL_PROOF_EVIDENCE",$sformatf("FINAL_DEPENDENCY_CHECK sample=%0d uid=%0d key=%s",sample_seq,uid,last_key),UVM_DEBUG)
    return ordered_dependency_queued(rt,0,last_key,sample_seq);
endfunction
`endif
