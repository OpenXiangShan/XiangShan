// 抽象职责：在公共 redirect 的只读规划阶段核实整个向量实例的旧身份与剩余 range，
// 返回将要计入取消记录的 entry 数；异常当前宏的 SQ 保持 live，不计入 cancel。
function bit precheck_vector_redirect_range(input memblock_uid_t uid,
    input memblock_redirect_payload_t redirect, input bit fault_head,
    output int unsigned lq_count, output int unsigned sq_count);
    memblock_vector_runtime rt;
    status_transaction status;
    memblock_vec_entry_owner_t owner;
    memblock_lq_key_t lk;
    memblock_sq_key_t sk;
    memblock_rob_map_key_t rk;
    int record_idx;
    lq_count=0; sq_count=0;
    status=get_status(uid);
    record_idx=find_cancel_record_index_by_id(active_cancel_record_id);
    if (!redirect.valid || !vec_runtime_table.exists(uid) || !status.active ||
        status.terminal_done || status.active_lq_mapped || status.active_sq_mapped ||
        !active_cancel_record_id_valid || record_idx<0) begin
        `uvm_fatal("VEC_CANCEL", "vector redirect plan lacks active range identity")
        return 0;
    end
    rt=vec_runtime_table[uid]; rk=rob_order_util::rob_to_map_key(rt.rob_key);
    if (!rt.canceled || rt.dynamic_epoch!=status.dynamic_epoch ||
        rt.rob_key!=status.get_rob_key() || !uid_by_active_rob.exists(rk) ||
        uid_by_active_rob[rk]!=uid || vector_protected_rob.exists(rk) ||
        !status.active_instance_flush_epoch_valid ||
        status.active_instance_flush_epoch>=cancel_record_q[record_idx].redirect_epoch ||
        !cancel_record_q[record_idx].valid ||
        !cancel_record_q[record_idx].redirect_anchor_valid ||
        cancel_record_q[record_idx].software_count_finalized ||
        cancel_record_q[record_idx].software_applied ||
        !redirect_payload_equal(redirect,cancel_record_q[record_idx].redirect) ||
        cancel_record_q[record_idx].redirect_epoch!=memblock_sync_pkg::dispatch_flush_epoch ||
        status.lsq_cancel_accounted_epoch==cancel_record_q[record_idx].redirect_epoch ||
        redirect_deleted_owner_window_active || !vector_redirect_scan_ready(redirect) ||
        (fault_head && (!redirect.is_vls_exception || !status.rob_commit ||
                       rt.rob_key!=redirect.rob_key || !(status.fault || status.exception_pending)))) begin
        `uvm_fatal("VEC_CANCEL", "vector redirect plan has inconsistent instance or cancel lifecycle")
        return 0;
    end
    foreach (rt.uop[i]) begin
        if (!rt.uop[i].allocation_valid) continue;
        if (!rt.uop[i].allocation_sampled ||
            rt.uop[i].allocation_sample_seq>cancel_record_q[record_idx].redirect_lsq_sample_seq) begin
            `uvm_fatal("VEC_CANCEL", "vector redirect plan crosses allocation sample boundary")
            return 0;
        end
        lk=rt.uop[i].lq_start; sk=rt.uop[i].sq_start;
        for (int unsigned offset=0; offset<rt.range_size; offset++) begin
            if (!rt.uop[i].released_mask[offset]) begin
                if (rt.is_store) begin
                    if (!vec_range_owner_by_sq.exists(rob_order_util::sq_to_map_key(sk)) ||
                        redirect_deleted_sq_owner_by_key.exists(rob_order_util::sq_to_map_key(sk))) begin
                        `uvm_fatal("VEC_CANCEL", "vector redirect plan lost live SQ range owner")
                        return 0;
                    end
                    owner=vec_range_owner_by_sq[rob_order_util::sq_to_map_key(sk)];
                    if (!fault_head) sq_count++;
                end else begin
                    if (!vec_range_owner_by_lq.exists(rob_order_util::lq_to_map_key(lk)) ||
                        redirect_deleted_lq_owner_by_key.exists(rob_order_util::lq_to_map_key(lk))) begin
                        `uvm_fatal("VEC_CANCEL", "vector redirect plan lost live LQ range owner")
                        return 0;
                    end
                    owner=vec_range_owner_by_lq[rob_order_util::lq_to_map_key(lk)];
                    lq_count++;
                end
                if (owner.uid!=uid || owner.dynamic_epoch!=rt.dynamic_epoch ||
                    owner.vuopIdx!=i || owner.offset!=offset) begin
                    `uvm_fatal("VEC_CANCEL", "vector redirect plan range ownership mismatch")
                    return 0;
                end
            end
            if (lk.value==`MEMBLOCK_DUT_LQ_SIZE-1) begin lk.value=0; lk.flag=~lk.flag; end else lk.value++;
            if (sk.value==`MEMBLOCK_DUT_SQ_SIZE-1) begin sk.value=0; sk.flag=~sk.flag; end else sk.value++;
        end
    end
    return check_cancel_pending_aggregate_checked("precheck_vector_redirect_range");
endfunction

// 在唯一common_data_transaction类内include；普通redirect和VLS异常复用公共取消记录。
// 扫描仅限当前受保护实例与已分配成员，资源容量仍由公共cancel/deq唯一结算。

// 抽象职责：flush前按当前redirect和active cancel record检查真实pending owner；
// 被覆盖或绑定当前record的真实lane未结算时返回0，未覆盖更老lane与fixture-only owner忽略。
function bit vector_driver_pending_lanes_drained_for_redirect(
    input memblock_redirect_payload_t redirect,
    input int unsigned bound_record_id);
    int bound_record_idx;
    int unsigned bound_epoch;

    if (!redirect.valid) return 0;
    bound_epoch = 0;
    if (bound_record_id != 0) begin
        bound_record_idx = find_cancel_record_index_by_id(bound_record_id);
        if (bound_record_idx < 0 || !cancel_record_q[bound_record_idx].valid) begin
            `uvm_fatal("VEC_CANCEL",
                       $sformatf("redirect scan bound record=%0d is unavailable", bound_record_id))
            return 0;
        end
        bound_epoch = cancel_record_q[bound_record_idx].redirect_epoch;
    end

    for (int unsigned lane = 0; lane < 2; lane++) begin
        memblock_vector_driver_pending_owner_t owner;
        if (vector_driver_pending_mask[lane] != vector_driver_pending_owner[lane].valid) begin
            `uvm_fatal("VEC_CANCEL",
                       $sformatf("redirect scan lane=%0d mask/owner mismatch mask=%0b owner=%0b",
                                 lane, vector_driver_pending_mask[lane],
                                 vector_driver_pending_owner[lane].valid))
            return 0;
        end
        if (!vector_driver_pending_mask[lane]) continue;
        owner = vector_driver_pending_owner[lane];
        if (owner.fixture_only) continue;
        if (!validate_vector_driver_pending_owner(lane, owner)) return 0;
        if (rob_order_util::vector_need_flush(owner.rob_key, redirect)) begin
            if (bound_record_id != 0 &&
                (owner.cancel_record_id != bound_record_id ||
                 owner.redirect_epoch != bound_epoch)) begin
                `uvm_fatal("VEC_CANCEL",
                           $sformatf("covered pending lane=%0d is not bound to active cancel record=%0d epoch=%0d owner_bind=%0d/%0d",
                                     lane, bound_record_id, bound_epoch,
                                     owner.cancel_record_id, owner.redirect_epoch))
                return 0;
            end
            return 0;
        end
        if (bound_record_id != 0 && owner.cancel_record_id == bound_record_id) begin
            if (owner.redirect_epoch != bound_epoch) begin
                `uvm_fatal("VEC_CANCEL",
                           $sformatf("pending lane=%0d binding epoch=%0d differs from record epoch=%0d",
                                     lane, owner.redirect_epoch, bound_epoch))
                return 0;
            end
            return 0;
        end
    end
    return 1;
endfunction

// 抽象职责：flush后只按cancel record绑定身份判断旧producer pending owner是否排空；
// post-flush younger owner、未绑定owner和fixture-only owner不影响旧保护窗口。
function bit vector_driver_pending_lanes_drained_for_cancel_record(input int record_idx);
    memblock_lsq_cancel_record_t record;

    if (record_idx < 0 || record_idx >= cancel_record_q.size() ||
        !cancel_record_q[record_idx].valid) return 0;
    record = cancel_record_q[record_idx];
    if (record.cancel_record_id == 0) return 0;

    for (int unsigned lane = 0; lane < 2; lane++) begin
        memblock_vector_driver_pending_owner_t owner;
        if (vector_driver_pending_mask[lane] != vector_driver_pending_owner[lane].valid) begin
            `uvm_fatal("VEC_CANCEL",
                       $sformatf("protection drain lane=%0d mask/owner mismatch mask=%0b owner=%0b",
                                 lane, vector_driver_pending_mask[lane],
                                 vector_driver_pending_owner[lane].valid))
            return 0;
        end
        if (!vector_driver_pending_mask[lane]) continue;
        owner = vector_driver_pending_owner[lane];
        if (owner.fixture_only) continue;
        if (!validate_vector_driver_pending_owner(lane, owner)) return 0;
        if (owner.cancel_record_id == record.cancel_record_id) begin
            if (owner.redirect_epoch != record.redirect_epoch) begin
                `uvm_fatal("VEC_CANCEL",
                           $sformatf("protection drain lane=%0d binding epoch=%0d differs from record epoch=%0d",
                                     lane, owner.redirect_epoch, record.redirect_epoch))
                return 0;
            end
            return 0;
        end
    end
    return 1;
endfunction

// 抽象职责：确认普通redirect已覆盖的真实pending请求和covered runtime reservation全部
// 完成真实采样/撤销，且allocation sample稳定后，才允许旧owner迁移。
function bit vector_redirect_scan_ready(input memblock_redirect_payload_t redirect);
    int unsigned bound_record_id;

    bound_record_id = active_cancel_record_id_valid ? active_cancel_record_id : 0;
    if (!vector_driver_pending_lanes_drained_for_redirect(redirect, bound_record_id))
        return 0;
    for(memblock_uid_t uid=get_active_scan_begin_uid();uid<get_active_scan_end_uid();uid++) begin
        memblock_vector_runtime rt;
        if(!vec_runtime_table.exists(uid) || !get_status(uid).active) continue;
        rt=vec_runtime_table[uid];
        if(!rob_order_util::vector_need_flush(rt.rob_key,redirect)) continue;
        if(rt.fof_tail_reserved) return 0;
        foreach(rt.uop[i]) begin
            if(rt.uop[i].send_reserved) return 0;
            if(rt.uop[i].allocation_valid && !rt.uop[i].allocation_sampled) return 0;
        end
    end
    return 1;
endfunction

// 抽象职责：普通redirect扫描时冻结旧ROB/每个剩余entry，计入既有取消记录，不立即退容量。
function void prepare_vector_redirect_reissue(input memblock_uid_t uid,
                                              input memblock_redirect_payload_t redirect);
    memblock_vector_runtime rt;
    status_transaction status;
    memblock_redirect_deleted_owner_t old;
    memblock_lq_key_t lk;
    memblock_sq_key_t sk;
    int record_idx;
    rt=vec_runtime_table[uid]; status=get_status(uid);
    record_idx=find_cancel_record_index_by_id(active_cancel_record_id);
    if(record_idx<0 || !rt.canceled ||
       !cancel_record_q[record_idx].redirect_anchor_valid || !vector_redirect_scan_ready(redirect))
        `uvm_fatal("VEC_CANCEL","ordinary vector cancel lacks stable sampled redirect boundary")
    old='{default:'0}; old.valid=1; old.is_vector=1; old.uid=uid;
    old.old_dynamic_epoch=rt.dynamic_epoch;
    old.redirect_epoch=cancel_record_q[record_idx].redirect_epoch;
    old.cancel_record_id=active_cancel_record_id;
    if(vector_protected_rob.exists(rob_order_util::rob_to_map_key(rt.rob_key)))
        `uvm_fatal("VEC_CANCEL","old ROB protection overlaps another dynamic instance")
    // 整个实例即使已无剩余range，也保留结果身份直到所有真实producer越过排空边界。
    vector_protected_rob[rob_order_util::rob_to_map_key(rt.rob_key)]=old;
    foreach(rt.uop[i]) begin
        if(!rt.uop[i].allocation_valid) continue;
        if(!rt.uop[i].allocation_sampled ||
           rt.uop[i].allocation_sample_seq>cancel_record_q[record_idx].redirect_lsq_sample_seq)
            `uvm_fatal("VEC_CANCEL","vector allocation crosses frozen redirect LSQ boundary")
        lk=rt.uop[i].lq_start; sk=rt.uop[i].sq_start;
        for(int unsigned offset=0;offset<rt.range_size;offset++) begin
            old.vuop_idx=i; old.entry_offset=offset;
            if(rt.is_store) vector_protected_sq[rob_order_util::sq_to_map_key(sk)]=old;
            if(!rt.uop[i].released_mask[offset]) begin
                if(rt.is_store) begin
                    if(!vec_range_owner_by_sq.exists(rob_order_util::sq_to_map_key(sk)) ||
                       redirect_deleted_sq_owner_by_key.exists(rob_order_util::sq_to_map_key(sk)))
                        `uvm_fatal("VEC_CANCEL","SQ range owner lost or already protected")
                    redirect_deleted_sq_owner_by_key[rob_order_util::sq_to_map_key(sk)]=old;
                    vec_range_owner_by_sq.delete(rob_order_util::sq_to_map_key(sk));
                    cancel_record_q[record_idx].software_cancel_sq_count++; pending_sq_cancel_count++;
                end else begin
                    if(!vec_range_owner_by_lq.exists(rob_order_util::lq_to_map_key(lk)) ||
                       redirect_deleted_lq_owner_by_key.exists(rob_order_util::lq_to_map_key(lk)))
                        `uvm_fatal("VEC_CANCEL","LQ range owner lost or already protected")
                    redirect_deleted_lq_owner_by_key[rob_order_util::lq_to_map_key(lk)]=old;
                    vec_range_owner_by_lq.delete(rob_order_util::lq_to_map_key(lk));
                    cancel_record_q[record_idx].software_cancel_lq_count++; pending_lq_cancel_count++;
                end
            end
            if(lk.value==`MEMBLOCK_DUT_LQ_SIZE-1) begin lk.value=0;lk.flag=~lk.flag;end else lk.value++;
            if(sk.value==`MEMBLOCK_DUT_SQ_SIZE-1) begin sk.value=0;sk.flag=~sk.flag;end else sk.value++;
        end
    end
    // 全部range（包括已释放base）的旧保护已经建立，活动反馈身份才可交接删除。
    release_vector_store_feedback_identity(uid,rt.dynamic_epoch);
    status.lsq_cancel_accounted_epoch=old.redirect_epoch;
    status.lsq_reservation_state=MEMBLOCK_LSQ_RESERVATION_CANCEL_ACCOUNTED;
    cancel_waiting_uid_tlb_record_for_uid(uid,"vector_redirect");
    retire_active_uid(uid);
    clear_uid_dispatch_result(uid);
    status.redirect_pending=1; status.flushed=1; status.dynamic_epoch++;
    status.active=0; status.success=0; status.terminal_done=0;
    status.last_event_cycle=memblock_sync_pkg::get_dispatch_service_cycle();
endfunction

// 抽象职责：deq或已确认公共cancel结算旧分配的一个entry，不修改容量或当前新epoch状态。
function void settle_protected_vector_entry(input memblock_redirect_deleted_owner_t old);
    memblock_vec_runtime_event_t ev;
    if(!old.is_vector) return;
    ev='{kind:MEMBLOCK_VEC_RELEASE,default:'0};
    ev.uid=old.uid; ev.dynamic_epoch=old.old_dynamic_epoch;
    ev.vuopIdx=old.vuop_idx; ev.offset=old.entry_offset; ev.count=1;
    if(apply_vector_runtime_event(ev)!=MEMBLOCK_VEC_APPLIED)
        `uvm_fatal("VEC_CANCEL","protected vector entry was not settled exactly once")
endfunction

// 抽象职责：在原公共cancel已唯一退容量后，更新剩余旧向量成员的释放掩码，不再次退账。
function void settle_vector_cancel_record(input int unsigned record_id);
    foreach(redirect_deleted_lq_owner_by_key[key])
        if(redirect_deleted_lq_owner_by_key[key].is_vector &&
           redirect_deleted_lq_owner_by_key[key].cancel_record_id==record_id)
            settle_protected_vector_entry(redirect_deleted_lq_owner_by_key[key]);
    foreach(redirect_deleted_sq_owner_by_key[key])
        if(redirect_deleted_sq_owner_by_key[key].is_vector &&
           redirect_deleted_sq_owner_by_key[key].cancel_record_id==record_id)
            settle_protected_vector_entry(redirect_deleted_sq_owner_by_key[key]);
endfunction

// 抽象职责：使用原采样边界和已知V2寄存反馈路径判断当前cancel record旧producer排空，
// 不用新设固定等待拍数，也不被post-flush younger owner或未覆盖更老owner阻塞。
function bit vector_protection_producers_drained(input int record_idx);
    longint unsigned boundary;
    if (record_idx < 0 || record_idx >= cancel_record_q.size() ||
        !cancel_record_q[record_idx].valid) return 0;
    boundary=cancel_record_q[record_idx].compare_snapshot_sample_seq;
    // V2 store反馈为一拍寄存输出，WB在redirect覆盖时被抑制；既有LSQ观察点须已越过这些输出。
    return boundary!=0 &&
        memblock_sync_pkg::vector_wb_capture_sample>=boundary &&
        memblock_sync_pkg::vector_feedback_capture_sample>=boundary &&
        memblock_sync_pkg::vector_merge_capture_sample>=boundary &&
        memblock_sync_pkg::raw_vec_wb_q.size()==0 &&
        memblock_sync_pkg::raw_iq_feedback_q.size()==0 &&
        memblock_sync_pkg::raw_vec_merge_q.size()==0 &&
        memblock_sync_pkg::raw_vec_flow_q.size()==0 &&
        memblock_sync_pkg::raw_ctrl_q.size()==0 &&
        memblock_sync_pkg::deferred_raw_ctrl_q.size()==0 &&
        vector_driver_pending_lanes_drained_for_cancel_record(record_idx);
endfunction

// 抽象职责：只对有精确旧ROB证据的迟到结果分类；未受保护或超出真实排空界限者仍报错。
function bit vector_old_raw_protected(input memblock_rob_key_t rob,
    input longint unsigned sample_seq,input int unsigned flush_epoch);
    memblock_redirect_deleted_owner_t old;
    int record_idx;
    if(!vector_protected_rob.exists(rob_order_util::rob_to_map_key(rob))) return 0;
    old=vector_protected_rob[rob_order_util::rob_to_map_key(rob)];
    record_idx=find_cancel_record_index_by_id(old.cancel_record_id);
    if(record_idx<0 || sample_seq==0 || flush_epoch>old.redirect_epoch ||
       (cancel_record_q[record_idx].compare_snapshot_sample_seq!=0 &&
        sample_seq>cancel_record_q[record_idx].compare_snapshot_sample_seq))
        `uvm_fatal("VEC_OLD_RAW","old result exceeds protected cancellation provenance")
    return 1;
endfunction

// 抽象职责：自身VLS异常保留宏身份；LQ按原始flush取消剩余entry，SQ按flush-after保留并真实drain。
// 复用同一cancel record/保护表；不递增异常head epoch、不重发该宏、不手动归还SQ容量。
function void preserve_vector_fault_during_redirect(input memblock_uid_t uid,
                                                    input memblock_redirect_payload_t redirect);
    memblock_vector_runtime rt;
    status_transaction status;
    memblock_redirect_deleted_owner_t old;
    memblock_lq_key_t lk;
    memblock_sq_key_t sk;
    int record_idx;
    rt=vec_runtime_table[uid]; status=get_status(uid);
    record_idx=find_cancel_record_index_by_id(active_cancel_record_id);
    if (!redirect.is_vls_exception || record_idx<0 || !rt.canceled ||
        !cancel_record_q[record_idx].redirect_anchor_valid || !vector_redirect_scan_ready(redirect))
        `uvm_fatal("VEC_FAULT_RECOVERY","VLS fault head lacks sampled recovery boundary")
    old='{default:'0}; old.valid=1; old.is_vector=1; old.uid=uid;
    old.old_dynamic_epoch=rt.dynamic_epoch; old.redirect_epoch=cancel_record_q[record_idx].redirect_epoch;
    old.cancel_record_id=active_cancel_record_id;
    vector_protected_rob[rob_order_util::rob_to_map_key(rt.rob_key)]=old;
    foreach(rt.uop[i]) begin
        if (!rt.uop[i].allocation_valid) continue;
        if (!rt.uop[i].allocation_sampled)
            `uvm_fatal("VEC_FAULT_RECOVERY","VLS scan preceded allocation sample")
        lk=rt.uop[i].lq_start; sk=rt.uop[i].sq_start;
        for(int unsigned offset=0;offset<rt.range_size;offset++) begin
            old.vuop_idx=i; old.entry_offset=offset;
            if (rt.is_store) begin
                // 保留live SQ owner，迟到IQ feedback仍可按原range或保护恢复身份。
                vector_protected_sq[rob_order_util::sq_to_map_key(sk)]=old;
            end else if (!rt.uop[i].released_mask[offset]) begin
                if (!vec_range_owner_by_lq.exists(rob_order_util::lq_to_map_key(lk)))
                    `uvm_fatal("VEC_FAULT_RECOVERY","VLS LQ cancel lost live owner")
                redirect_deleted_lq_owner_by_key[rob_order_util::lq_to_map_key(lk)]=old;
                vec_range_owner_by_lq.delete(rob_order_util::lq_to_map_key(lk));
                cancel_record_q[record_idx].software_cancel_lq_count++; pending_lq_cancel_count++;
            end
            if(lk.value==`MEMBLOCK_DUT_LQ_SIZE-1) begin lk.value=0;lk.flag=~lk.flag;end else lk.value++;
            if(sk.value==`MEMBLOCK_DUT_SQ_SIZE-1) begin sk.value=0;sk.flag=~sk.flag;end else sk.value++;
        end
    end
    status.issue_killed=0; status.redirect_pending=0; status.flushed=0;
    status.lsq_cancel_accounted_epoch=old.redirect_epoch;
    status.lsq_reservation_state=MEMBLOCK_LSQ_RESERVATION_CANCEL_ACCOUNTED;
    cancel_waiting_uid_tlb_record_for_uid(uid,"vector_fault_redirect");
endfunction
