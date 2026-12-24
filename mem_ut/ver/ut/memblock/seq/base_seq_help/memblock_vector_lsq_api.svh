// 在 common_data_transaction 内 include；只保存向量成员归属，不复制物理容量。
// raw deq/cancel、迟到保护及公共redirect结算已在公共事件链接入。

// 抽象职责：检查一条向量宏是否已激活但尚未全部确认，供公共有限活动窗口使用。
function bit vector_partial_active(input memblock_uid_t uid);
    if (uid >= main_trans_num || !vec_runtime_table.exists(uid)) return 0;
    return get_status(uid).active && !get_status(uid).terminal_done &&
           !vec_runtime_table[uid].enq_done();
endfunction

// 抽象职责：sample后按语义归入有序/无序池，不预先绑定lane；初始通知幂等。
function bit route_vector_member(input memblock_uid_t uid, input int unsigned epoch,
                                 input int unsigned idx);
    memblock_vector_runtime rt;
    memblock_vec_runtime_event_t ev;
    memblock_vec_issue_item_t item;
    memblock_vec_update_result_e result;
    if (issue_blocked_by_global_flush() || !vector_runtime_is_live(uid)) return 0;
    rt=vec_runtime_table[uid];
    if (epoch != rt.dynamic_epoch || idx >= rt.data_uop_num) return 0;
    if (rt.uop[idx].initial_routed) return 1;
    ev='{kind:MEMBLOCK_VEC_ROUTE,default:'0};
    ev.uid=uid; ev.dynamic_epoch=epoch; ev.vuopIdx=idx;
    result=apply_vector_runtime_event(ev);
    if (result != MEMBLOCK_VEC_APPLIED) return 0;
    item='{kind:MEMBLOCK_VEC_ISSUE_DATA,default:'0}; item.uid=uid; item.dynamic_epoch=epoch; item.vuopIdx=idx;
    if (rt.is_fof || rt.is_ordered) vector_ordered_issue_q.push_back(item);
    else vector_unordered_issue_q.push_back(item);
    return 1;
endfunction

// 抽象职责：无论是否被 redirect 覆盖，都结算已 launch 记录的采样事实。
// 是否发布 ENQUEUE 和 route 由调用方恢复门控及实例有效性共同决定；不会退账。
function void sample_vector_allocation(input memblock_uid_t uid, input int unsigned epoch,
                                       input int unsigned idx, input longint unsigned sample_seq,
                                       input bit permit_route);
    memblock_vector_runtime rt;
    memblock_vec_runtime_event_t ev;
    memblock_vec_update_result_e result;
    if (!vec_runtime_table.exists(uid))
        `uvm_fatal("VEC_LSQ", "sample has no vector allocation instance")
    rt=vec_runtime_table[uid];
    if (rt.dynamic_epoch != epoch || idx >= rt.data_uop_num || !rt.uop[idx].allocation_valid)
        `uvm_fatal("VEC_LSQ", "sample allocation identity mismatch")
    if (!rt.uop[idx].allocation_sampled) begin
        rt.uop[idx].allocation_sampled=1;
        rt.uop[idx].allocation_sample_seq=sample_seq;
    end
    if (!permit_route || issue_blocked_by_global_flush() || !vector_runtime_is_live(uid)) return;
    ev='{kind:MEMBLOCK_VEC_ENQUEUE,default:'0};
    ev.uid=uid; ev.dynamic_epoch=epoch; ev.vuopIdx=idx;
    ev.lq_start=rt.uop[idx].lq_start; ev.sq_start=rt.uop[idx].sq_start;
    result=apply_vector_runtime_event(ev);
    if (!(result inside {MEMBLOCK_VEC_APPLIED,MEMBLOCK_VEC_DUPLICATE}))
        `uvm_fatal("VEC_LSQ", "sample could not publish vector enqueue fact")
    if (!route_vector_member(uid,epoch,idx))
        `uvm_fatal("VEC_LSQ", "sample could not route confirmed vector member")
endfunction

// 抽象职责：公共恢复方停止一个旧实例的队列任务，保留全部占用供后续统一结算。
// 不改 epoch、pointer/free count，不因取消自动释放 range。
function void cancel_vector_issue_work(input memblock_uid_t uid, input int unsigned epoch);
    memblock_vec_runtime_event_t ev;
    memblock_vec_update_result_e result;
    if (!vec_runtime_table.exists(uid) || vec_runtime_table[uid].dynamic_epoch != epoch)
        `uvm_fatal("VEC_LSQ", "cancel issue work has no matching vector instance")
    for (int i=vector_ordered_issue_q.size()-1; i>=0; i--)
        if (vector_ordered_issue_q[i].uid == uid && vector_ordered_issue_q[i].dynamic_epoch == epoch)
            vector_ordered_issue_q.delete(i);
    for (int i=vector_unordered_issue_q.size()-1; i>=0; i--)
        if (vector_unordered_issue_q[i].uid == uid && vector_unordered_issue_q[i].dynamic_epoch == epoch)
            vector_unordered_issue_q.delete(i);
    if ((vector_fof_owner_valid || vector_fof_reservation_valid) &&
        vector_fof_uid == uid && vector_fof_epoch == epoch) begin
        vector_fof_owner_valid=0; vector_fof_reservation_valid=0;
    end
    ev='{kind:MEMBLOCK_VEC_CANCEL,default:'0}; ev.uid=uid; ev.dynamic_epoch=epoch;
    result=apply_vector_runtime_event(ev);
    if (!(result inside {MEMBLOCK_VEC_APPLIED,MEMBLOCK_VEC_DUPLICATE}))
        `uvm_fatal("VEC_LSQ", "cancel issue work could not cancel runtime")
endfunction
