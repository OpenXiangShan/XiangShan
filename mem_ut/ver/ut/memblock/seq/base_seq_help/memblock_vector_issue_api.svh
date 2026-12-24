// 在common_data_transaction中include；只处理候选和发送保留，不拥有LSQ容量。
// 高频路径只扫描已分配候选池，成员窗口受LSQ容量限制，不扫描完整主表。
function int unsigned vector_issue_queue_size();
    return vector_ordered_issue_q.size()+vector_unordered_issue_q.size();
endfunction

function bit vector_same_issue_item(input memblock_vec_issue_item_t a, b);
    return a.uid == b.uid && a.dynamic_epoch == b.dynamic_epoch && a.kind == b.kind &&
           (a.kind == MEMBLOCK_VEC_ISSUE_TAIL ||
            (a.vuopIdx == b.vuopIdx && a.replay_seq == b.replay_seq));
endfunction

// 抽象职责：读取 pending owner 时校验身份快照及同代 runtime/status 一致性；
// 只读并负责 fatal，不修改 mask、owner、runtime 或资源状态。
function bit validate_vector_driver_pending_owner(input int unsigned lane,
    input memblock_vector_driver_pending_owner_t owner);
    memblock_vector_runtime rt;
    status_transaction status;
    int record_idx;

    if (!owner.valid || !is_valid_uid(owner.uid) ||
        !(owner.kind inside {MEMBLOCK_VEC_ISSUE_DATA, MEMBLOCK_VEC_ISSUE_TAIL}) ||
        owner.rob_key.value >= MEMBLOCK_ROB_SIZE ||
        (owner.kind == MEMBLOCK_VEC_ISSUE_TAIL &&
         (owner.vuopIdx != 0 || owner.replay_seq != 0)) ||
        (owner.fixture_only && owner.cancel_record_id != 0)) begin
        `uvm_fatal("VEC_CANCEL",
                   $sformatf("invalid pending lane=%0d owner valid=%0b fixture=%0b uid=%0d epoch=%0d kind=%0d uop=%0d replay=%0d rob=%0d/%0d bind=%0d/%0d",
                             lane, owner.valid, owner.fixture_only, owner.uid,
                             owner.dynamic_epoch, owner.kind, owner.vuopIdx,
                             owner.replay_seq, owner.rob_key.flag,
                             owner.rob_key.value, owner.cancel_record_id,
                             owner.redirect_epoch))
        return 0;
    end

    if (owner.cancel_record_id != 0) begin
        record_idx = find_cancel_record_index_by_id(owner.cancel_record_id);
        if (record_idx < 0 || !cancel_record_q[record_idx].valid ||
            cancel_record_q[record_idx].redirect_epoch != owner.redirect_epoch) begin
            `uvm_fatal("VEC_CANCEL",
                       $sformatf("pending lane=%0d has stale cancel binding record=%0d epoch=%0d",
                                 lane, owner.cancel_record_id, owner.redirect_epoch))
            return 0;
        end
    end

    if (vec_runtime_table.exists(owner.uid)) begin
        rt = vec_runtime_table[owner.uid];
        if (rt.dynamic_epoch == owner.dynamic_epoch) begin
            if (status_by_uid[owner.uid] == null) begin
                `uvm_fatal("VEC_CANCEL",
                           $sformatf("pending lane=%0d owner uid=%0d lacks status", lane, owner.uid))
                return 0;
            end
            status = get_status(owner.uid);
            if (rt.rob_key != owner.rob_key ||
                status.dynamic_epoch != owner.dynamic_epoch ||
                status.get_rob_key() != owner.rob_key ||
                (owner.kind == MEMBLOCK_VEC_ISSUE_DATA &&
                 (owner.vuopIdx >= rt.data_uop_num ||
                  owner.vuopIdx >= rt.uop.size() ||
                  rt.uop[owner.vuopIdx].replay_seq != owner.replay_seq)) ||
                (owner.kind == MEMBLOCK_VEC_ISSUE_TAIL && !rt.is_fof)) begin
                `uvm_fatal("VEC_CANCEL",
                           $sformatf("pending lane=%0d owner/runtime mismatch uid=%0d epoch=%0d kind=%0d uop=%0d replay=%0d rob=%0d/%0d",
                                     lane, owner.uid, owner.dynamic_epoch, owner.kind,
                                     owner.vuopIdx, owner.replay_seq,
                                     owner.rob_key.flag, owner.rob_key.value))
                return 0;
            end
        end
    end
    return 1;
endfunction

// 抽象职责：在redirect建立cancel record后，将当前被该redirect覆盖的真实pending owner
// 绑定到该record的id/epoch；只写绑定字段，不修改mask、runtime或fixture-only owner。
function void bind_vector_driver_pending_lanes_to_cancel_record(input int unsigned cancel_record_id);
    int record_idx;
    memblock_redirect_payload_t redirect;
    memblock_vector_driver_pending_owner_t owner;

    record_idx = find_cancel_record_index_by_id(cancel_record_id);
    if (record_idx < 0 || !cancel_record_q[record_idx].valid) begin
        `uvm_fatal("VEC_CANCEL",
                   $sformatf("cannot bind pending lanes to unknown cancel record=%0d", cancel_record_id))
        return;
    end
    redirect = cancel_record_q[record_idx].redirect;
    for (int unsigned lane = 0; lane < 2; lane++) begin
        if (vector_driver_pending_mask[lane] != vector_driver_pending_owner[lane].valid) begin
            `uvm_fatal("VEC_CANCEL",
                       $sformatf("pending lane=%0d mask/owner mismatch during bind mask=%0b owner=%0b",
                                 lane, vector_driver_pending_mask[lane],
                                 vector_driver_pending_owner[lane].valid))
            return;
        end
        if (!vector_driver_pending_mask[lane]) continue;
        owner = vector_driver_pending_owner[lane];
        if (!validate_vector_driver_pending_owner(lane, owner)) return;
        if (owner.fixture_only) continue;
        if (!rob_order_util::vector_need_flush(owner.rob_key, redirect)) continue;
        if (owner.cancel_record_id != 0 &&
            (owner.cancel_record_id != cancel_record_id ||
             owner.redirect_epoch != cancel_record_q[record_idx].redirect_epoch)) begin
            `uvm_fatal("VEC_CANCEL",
                       $sformatf("pending lane=%0d already bound to record=%0d epoch=%0d; cannot bind record=%0d epoch=%0d",
                                 lane, owner.cancel_record_id, owner.redirect_epoch,
                                 cancel_record_id, cancel_record_q[record_idx].redirect_epoch))
            return;
        end
        vector_driver_pending_owner[lane].cancel_record_id = cancel_record_id;
        vector_driver_pending_owner[lane].redirect_epoch =
            cancel_record_q[record_idx].redirect_epoch;
    end
endfunction

// 抽象职责：driver安装真实DATA/TAIL lane时建立mask与完整owner快照，并在active redirect
// 覆盖该请求时绑定当前cancel record；不产生真实ISSUE或资源结算。
function void install_vector_driver_pending_lane(input int unsigned lane,
    input memblock_vec_issue_item_t item);
    memblock_vector_runtime rt;
    status_transaction status;

    if (lane >= 2 || vector_driver_pending_mask[lane] ||
        vector_driver_pending_owner[lane].valid ||
        !(item.kind inside {MEMBLOCK_VEC_ISSUE_DATA, MEMBLOCK_VEC_ISSUE_TAIL}) ||
        !is_valid_uid(item.uid) || !vec_runtime_table.exists(item.uid)) begin
        `uvm_fatal("VEC_ISSUE",
                   $sformatf("cannot install pending lane=%0d uid=%0d kind=%0d mask=%0b owner=%0b",
                             lane, item.uid, item.kind,
                             (lane < 2) ? vector_driver_pending_mask[lane] : 1'b0,
                             (lane < 2) ? vector_driver_pending_owner[lane].valid : 1'b0))
        return;
    end
    rt = vec_runtime_table[item.uid];
    if (rt.dynamic_epoch != item.dynamic_epoch) begin
        `uvm_fatal("VEC_ISSUE",
                   $sformatf("pending lane=%0d uid=%0d epoch mismatch item=%0d runtime=%0d",
                             lane, item.uid, item.dynamic_epoch, rt.dynamic_epoch))
        return;
    end
    if (status_by_uid[item.uid] == null) begin
        `uvm_fatal("VEC_ISSUE", $sformatf("pending lane=%0d uid=%0d lacks status", lane, item.uid))
        return;
    end
    status = get_status(item.uid);
    if (status.dynamic_epoch != rt.dynamic_epoch ||
        status.get_rob_key() != rt.rob_key) begin
        `uvm_fatal("VEC_ISSUE",
                   $sformatf("pending lane=%0d uid=%0d runtime/status identity mismatch", lane, item.uid))
        return;
    end
    if (item.kind == MEMBLOCK_VEC_ISSUE_TAIL) begin
        if (item.vuopIdx != 0 || item.replay_seq != 0 || !rt.is_fof ||
            !rt.fof_tail_reserved || !rt.fof_tail_lane_valid ||
            rt.fof_tail_lane != lane) begin
            `uvm_fatal("VEC_ISSUE",
                       $sformatf("pending lane=%0d TAIL reservation mismatch uid=%0d uop=%0d replay=%0d",
                                 lane, item.uid, item.vuopIdx, item.replay_seq))
            return;
        end
    end else begin
        if (item.vuopIdx >= rt.data_uop_num || item.vuopIdx >= rt.uop.size() ||
            rt.uop[item.vuopIdx].replay_seq != item.replay_seq ||
            !rt.uop[item.vuopIdx].send_reserved ||
            !rt.uop[item.vuopIdx].send_lane_valid ||
            rt.uop[item.vuopIdx].send_lane != lane) begin
            `uvm_fatal("VEC_ISSUE",
                       $sformatf("pending lane=%0d DATA reservation mismatch uid=%0d uop=%0d replay=%0d",
                                 lane, item.uid, item.vuopIdx, item.replay_seq))
            return;
        end
    end

    vector_driver_pending_owner[lane] = '{default:'0};
    vector_driver_pending_owner[lane].valid = 1'b1;
    vector_driver_pending_owner[lane].fixture_only = 1'b0;
    vector_driver_pending_owner[lane].uid = item.uid;
    vector_driver_pending_owner[lane].dynamic_epoch = item.dynamic_epoch;
    vector_driver_pending_owner[lane].kind = item.kind;
    vector_driver_pending_owner[lane].vuopIdx =
        (item.kind == MEMBLOCK_VEC_ISSUE_DATA) ? item.vuopIdx : 0;
    vector_driver_pending_owner[lane].replay_seq =
        (item.kind == MEMBLOCK_VEC_ISSUE_DATA) ? item.replay_seq : 0;
    vector_driver_pending_owner[lane].rob_key = rt.rob_key;
    vector_driver_pending_mask[lane] = 1'b1;

    if (active_redirect.valid && active_cancel_record_id_valid &&
        rob_order_util::vector_need_flush(rt.rob_key, active_redirect))
        bind_vector_driver_pending_lanes_to_cancel_record(active_cancel_record_id);
endfunction

// 抽象职责：driver完成真实fire/cancel/yield时，核对完整lane身份后成对清除mask与owner；
// 不修改runtime或资源账本，身份不匹配即fatal并保持原状态。
function void clear_vector_driver_pending_lane(input int unsigned lane,
    input memblock_vec_issue_item_t item,
    input memblock_rob_key_t rob_key);
    memblock_vector_driver_pending_owner_t owner;

    if (lane >= 2 || !vector_driver_pending_mask[lane] ||
        !vector_driver_pending_owner[lane].valid) begin
        `uvm_fatal("VEC_ISSUE",
                   $sformatf("cannot clear pending lane=%0d mask=%0b owner=%0b",
                             lane,
                             (lane < 2) ? vector_driver_pending_mask[lane] : 1'b0,
                             (lane < 2) ? vector_driver_pending_owner[lane].valid : 1'b0))
        return;
    end
    owner = vector_driver_pending_owner[lane];
    if (owner.fixture_only ||
        owner.uid != item.uid ||
        owner.dynamic_epoch != item.dynamic_epoch ||
        owner.kind != item.kind ||
        owner.rob_key != rob_key ||
        (owner.kind == MEMBLOCK_VEC_ISSUE_DATA &&
         (owner.vuopIdx != item.vuopIdx || owner.replay_seq != item.replay_seq)) ||
        (owner.kind == MEMBLOCK_VEC_ISSUE_TAIL &&
         (owner.vuopIdx != 0 || owner.replay_seq != 0 ||
          item.vuopIdx != 0 || item.replay_seq != 0))) begin
        `uvm_fatal("VEC_ISSUE",
                   $sformatf("pending lane=%0d clear identity mismatch owner=%0d/%0d/%0d/%0d/%0d/%0d/%0d item=%0d/%0d/%0d/%0d/%0d/%0d/%0d",
                             lane, owner.uid, owner.dynamic_epoch, owner.kind,
                             owner.vuopIdx, owner.replay_seq, owner.rob_key.flag,
                             owner.rob_key.value, item.uid, item.dynamic_epoch,
                             item.kind, item.vuopIdx, item.replay_seq, rob_key.flag,
                             rob_key.value))
        return;
    end
    if (!validate_vector_driver_pending_owner(lane, owner)) return;

    vector_driver_pending_mask[lane] = 1'b0;
    vector_driver_pending_owner[lane] = '{default:'0};
endfunction

// 仅软件fixture使用：没有真实driver item时建立fixture-only lane占用；
// 生产scan/protection忽略该owner，生产clear拒绝清理它。
function void fixture_install_vector_driver_pending_lane(input int unsigned lane,
    input memblock_vec_issue_item_t item);
    memblock_vector_runtime rt;

    if (lane >= 2 || vector_driver_pending_mask[lane] ||
        vector_driver_pending_owner[lane].valid ||
        !(item.kind inside {MEMBLOCK_VEC_ISSUE_DATA, MEMBLOCK_VEC_ISSUE_TAIL}) ||
        !is_valid_uid(item.uid) || !vec_runtime_table.exists(item.uid)) begin
        `uvm_fatal("VEC_ISSUE",
                   $sformatf("cannot install fixture pending lane=%0d uid=%0d kind=%0d",
                             lane, item.uid, item.kind))
        return;
    end
    rt = vec_runtime_table[item.uid];
    if (rt.dynamic_epoch != item.dynamic_epoch) begin
        `uvm_fatal("VEC_ISSUE",
                   $sformatf("fixture pending lane=%0d uid=%0d epoch mismatch item=%0d runtime=%0d",
                             lane, item.uid, item.dynamic_epoch, rt.dynamic_epoch))
        return;
    end
    if (item.kind == MEMBLOCK_VEC_ISSUE_TAIL) begin
        if (item.vuopIdx != 0 || item.replay_seq != 0 || !rt.is_fof) begin
            `uvm_fatal("VEC_ISSUE",
                       $sformatf("fixture pending lane=%0d invalid TAIL uid=%0d", lane, item.uid))
            return;
        end
    end else begin
        if (item.vuopIdx >= rt.data_uop_num || item.vuopIdx >= rt.uop.size() ||
            rt.uop[item.vuopIdx].replay_seq != item.replay_seq) begin
            `uvm_fatal("VEC_ISSUE",
                       $sformatf("fixture pending lane=%0d invalid DATA uid=%0d uop=%0d",
                                 lane, item.uid, item.vuopIdx))
            return;
        end
    end

    vector_driver_pending_owner[lane] = '{default:'0};
    vector_driver_pending_owner[lane].valid = 1'b1;
    vector_driver_pending_owner[lane].fixture_only = 1'b1;
    vector_driver_pending_owner[lane].uid = item.uid;
    vector_driver_pending_owner[lane].dynamic_epoch = item.dynamic_epoch;
    vector_driver_pending_owner[lane].kind = item.kind;
    vector_driver_pending_owner[lane].vuopIdx =
        (item.kind == MEMBLOCK_VEC_ISSUE_DATA) ? item.vuopIdx : 0;
    vector_driver_pending_owner[lane].replay_seq =
        (item.kind == MEMBLOCK_VEC_ISSUE_DATA) ? item.replay_seq : 0;
    vector_driver_pending_owner[lane].rob_key = rt.rob_key;
    vector_driver_pending_mask[lane] = 1'b1;
endfunction

// 仅软件fixture使用：只清理成对一致的fixture-only lane占用，幂等处理空lane。
function void fixture_clear_vector_driver_pending_lane(input int unsigned lane);
    if (lane >= 2) begin
        `uvm_fatal("VEC_ISSUE", $sformatf("fixture clear got invalid lane=%0d", lane))
        return;
    end
    if (!vector_driver_pending_mask[lane] && !vector_driver_pending_owner[lane].valid) return;
    if (vector_driver_pending_mask[lane] != vector_driver_pending_owner[lane].valid) begin
        `uvm_fatal("VEC_ISSUE",
                   $sformatf("fixture pending lane=%0d mask/owner mismatch mask=%0b owner=%0b",
                             lane, vector_driver_pending_mask[lane],
                             vector_driver_pending_owner[lane].valid))
        return;
    end
    if (!vector_driver_pending_owner[lane].fixture_only) begin
        `uvm_fatal("VEC_ISSUE",
                   $sformatf("fixture clear cannot clear real pending lane=%0d", lane))
        return;
    end
    vector_driver_pending_mask[lane] = 1'b0;
    vector_driver_pending_owner[lane] = '{default:'0};
endfunction

// 抽象职责：消费某次DATA尝试的候选；TAIL不进DATA队列，不能误删DATA0。
function void vector_delete_issue_item(input memblock_vec_issue_item_t item);
    if (item.kind == MEMBLOCK_VEC_ISSUE_TAIL) return;
    for (int i=vector_ordered_issue_q.size()-1;i>=0;i--)
        if (vector_same_issue_item(vector_ordered_issue_q[i],item)) vector_ordered_issue_q.delete(i);
    for (int i=vector_unordered_issue_q.size()-1;i>=0;i--)
        if (vector_same_issue_item(vector_unordered_issue_q[i],item)) vector_unordered_issue_q.delete(i);
endfunction

// 抽象职责：对照公共LSQ账本中已由真实deq结算的head检查FOF DATA资格。
// 真实deq由公共adapter/lsq handler结算；普通WB或本地自增值不能冒充真实head。
function bit vector_fof_lq_ready(input memblock_uid_t uid, input int unsigned idx,
                               input memblock_lq_key_t head, input bit head_valid);
    memblock_vector_runtime rt;
    if (!head_valid || !vector_runtime_is_live(uid)) return 0;
    rt=vec_runtime_table[uid];
    if (!rt.is_fof || idx >= rt.data_uop_num) return 0;
    return rt.uop[idx].range_confirmed && rt.uop[idx].lq_start == head;
endfunction

// 抽象职责：ordered-load在组批/保留前按唯一公共LQ head过滤；不让非head占发送槽。
function bit vector_ordered_lq_ready(input memblock_uid_t uid, input int unsigned idx,
                                    input memblock_lq_key_t head, input bit head_valid);
    memblock_vector_runtime rt;
    memblock_lq_map_key_t key;
    if (!head_valid || !vector_runtime_is_live(uid)) return 0;
    rt=vec_runtime_table[uid];
    if (!rt.is_ordered || rt.is_store) return 1;
    if (idx >= rt.data_uop_num || !rt.uop[idx].range_confirmed || rt.uop[idx].lq_start != head) return 0;
    key=rob_order_util::lq_to_map_key(head);
    return vec_range_owner_by_lq.exists(key) && vec_range_owner_by_lq[key].uid == uid &&
           vec_range_owner_by_lq[key].dynamic_epoch == rt.dynamic_epoch &&
           vec_range_owner_by_lq[key].vuopIdx == idx;
endfunction

// 抽象职责：TAIL独立检查发送资格，不借用普通DATA槽；以本宏真实资源结算复核完成。
// 公共head可能一次跨过末端或继续前进，不能依赖恰好相等的瞬时位置。
function bit vector_tail_can_issue(input memblock_vec_issue_item_t item,
                                  input memblock_lq_key_t head, input bit head_valid);
    memblock_vector_runtime rt;
    if (item.kind != MEMBLOCK_VEC_ISSUE_TAIL || !head_valid ||
        issue_blocked_by_global_flush() || !vector_runtime_is_live(item.uid)) return 0;
    rt=vec_runtime_table[item.uid];
    return rt.dynamic_epoch == item.dynamic_epoch && rt.is_fof &&
           rt.fof_tail_prepared && rt.fof_tail_pending && !rt.fof_tail_reserved &&
           !rt.fof_tail_issued && !rt.fof_tail_canceled && rt.fof_tail_order_key_valid &&
           rt.resources_released() && rt.enq_done() && rt.initial_route_done &&
           rt.fault_count == 0;
endfunction

// 抽象职责：保留发送槽时复核身份及资源门控，并冻结lane；不产生ISSUE事实。
function bit reserve_vector_issue(input memblock_vec_issue_item_t item,
                                 input int unsigned lane, input memblock_lq_key_t head,
                                 input bit head_valid);
    memblock_vector_runtime rt;
    if (lane >= 2 || vector_driver_pending_mask[lane] ||
        vector_driver_pending_owner[lane].valid) return 0;
    if (item.kind == MEMBLOCK_VEC_ISSUE_TAIL) begin
        if (!vector_tail_can_issue(item,head,head_valid)) return 0;
    end else if (!vector_can_issue(item.uid,item.dynamic_epoch,item.vuopIdx)) return 0;
    rt=vec_runtime_table[item.uid];
    if (item.kind == MEMBLOCK_VEC_ISSUE_DATA && rt.is_ordered && !rt.is_store &&
        !vector_ordered_lq_ready(item.uid,item.vuopIdx,head,head_valid)) return 0;
    if (item.kind == MEMBLOCK_VEC_ISSUE_DATA &&
        (item.replay_seq != rt.uop[item.vuopIdx].replay_seq ||
         rt.uop[item.vuopIdx].send_reserved ||
         (rt.uop[item.vuopIdx].send_lane_valid && rt.uop[item.vuopIdx].send_lane != lane))) return 0;
    if (rt.is_fof) begin
        if (item.kind == MEMBLOCK_VEC_ISSUE_DATA &&
            !vector_fof_lq_ready(item.uid,item.vuopIdx,head,head_valid)) return 0;
        if ((vector_fof_owner_valid || vector_fof_reservation_valid) &&
            (vector_fof_uid != item.uid || vector_fof_epoch != item.dynamic_epoch)) return 0;
        if (vector_fof_reservation_valid) return 0;
        vector_fof_reservation_valid=1;
        vector_fof_uid=item.uid; vector_fof_epoch=item.dynamic_epoch;
    end
    if (item.kind == MEMBLOCK_VEC_ISSUE_TAIL) begin
        rt.fof_tail_reserved=1; rt.fof_tail_lane_valid=1; rt.fof_tail_lane=lane;
    end else begin
        rt.uop[item.vuopIdx].send_reserved=1;
        rt.uop[item.vuopIdx].send_lane_valid=1;
        rt.uop[item.vuopIdx].send_lane=lane;
    end
    return 1;
endfunction

// 抽象职责：清除本次发送保留；DATA的lane绑定留给同成员后续store重发。
function void release_vector_send_reservation(input memblock_vec_issue_item_t item);
    if (!vec_runtime_table.exists(item.uid) ||
        vec_runtime_table[item.uid].dynamic_epoch != item.dynamic_epoch) return;
    if (item.kind == MEMBLOCK_VEC_ISSUE_TAIL)
        vec_runtime_table[item.uid].fof_tail_reserved=0;
    else if (item.vuopIdx < vec_runtime_table[item.uid].data_uop_num &&
             item.replay_seq == vec_runtime_table[item.uid].uop[item.vuopIdx].replay_seq)
        vec_runtime_table[item.uid].uop[item.vuopIdx].send_reserved=0;
    if (vector_fof_reservation_valid && vector_fof_uid == item.uid &&
        vector_fof_epoch == item.dynamic_epoch) vector_fof_reservation_valid=0;
endfunction

// 抽象职责：接收driver已采样的真实fire，一次尝试最多记账一次。
// 即使redirect已覆盖当前实例也保存接受历史；不把旧fire更新到新epoch。
function memblock_vec_update_result_e mark_vector_issue_fire(
    input memblock_vec_issue_item_t item, input int unsigned lane,
    input longint unsigned sample_seq);
    memblock_vector_runtime rt;
    memblock_vec_runtime_event_t ev;
    memblock_vec_update_result_e result;
    if (lane >= 2) return MEMBLOCK_VEC_INVALID;
    if (!vec_runtime_table.exists(item.uid)) return MEMBLOCK_VEC_STALE;
    rt=vec_runtime_table[item.uid];
    if (rt.dynamic_epoch != item.dynamic_epoch) return MEMBLOCK_VEC_STALE;
    if (item.kind == MEMBLOCK_VEC_ISSUE_TAIL) begin
        if (!rt.is_fof) return MEMBLOCK_VEC_INVALID;
        if (rt.fof_tail_fire_seen) return MEMBLOCK_VEC_DUPLICATE;
        if (!rt.canceled && (!rt.fof_tail_reserved || !rt.fof_tail_lane_valid ||
                            rt.fof_tail_lane != lane)) return MEMBLOCK_VEC_INVALID;
        rt.fof_tail_fire_seen=1; rt.fof_tail_fire_sample=sample_seq;
    end else begin
        if (item.vuopIdx >= rt.data_uop_num) return MEMBLOCK_VEC_INVALID;
        if (item.replay_seq != rt.uop[item.vuopIdx].replay_seq) return MEMBLOCK_VEC_STALE;
        if (rt.uop[item.vuopIdx].fire_count > item.replay_seq) return MEMBLOCK_VEC_DUPLICATE;
        if (!rt.canceled && (!rt.uop[item.vuopIdx].send_reserved ||
            !rt.uop[item.vuopIdx].send_lane_valid || rt.uop[item.vuopIdx].send_lane != lane))
            return MEMBLOCK_VEC_INVALID;
        rt.uop[item.vuopIdx].fire_count++;
        rt.external_execution_version++;
        rt.uop[item.vuopIdx].last_fire_lane=lane;
        rt.uop[item.vuopIdx].last_fire_sample_seq=sample_seq;
    end
    release_vector_send_reservation(item);
    vector_delete_issue_item(item);
    ev='{kind:MEMBLOCK_VEC_ISSUE,default:'0};
    ev.kind=(item.kind == MEMBLOCK_VEC_ISSUE_TAIL) ? MEMBLOCK_VEC_TAIL_ISSUE : MEMBLOCK_VEC_ISSUE;
    ev.uid=item.uid; ev.dynamic_epoch=item.dynamic_epoch; ev.vuopIdx=item.vuopIdx;
    result=apply_vector_runtime_event(ev);
    if (memblock_sync_pkg::common_enabled)
        memblock_sync_pkg::common_emit($sformatf("VISSUE %0d %0d %0d %0d %0d %0d %0d %0d",
            item.uid,item.dynamic_epoch,item.kind,item.vuopIdx,item.replay_seq,lane,sample_seq,result));
    if (result == MEMBLOCK_VEC_APPLIED && item.kind == MEMBLOCK_VEC_ISSUE_DATA)
        register_vector_access_on_issue(item.uid,item.dynamic_epoch,sample_seq);
    if (result == MEMBLOCK_VEC_APPLIED && rt.is_fof) begin
        vector_fof_owner_valid=1; vector_fof_uid=item.uid; vector_fof_epoch=item.dynamic_epoch;
    end
    return result;
endfunction

// 抽象职责：描述在activation已准备，此处按本宏真实LQ资源释放及merge汇总开放tail资格。
// merge_confirmed由第八章提供；普通WB计数不能替代它，不在此驱动FOF原始valid。
function bit refresh_vector_tail_eligibility(input memblock_uid_t uid,
    input memblock_lq_key_t head, input bit head_valid, input bit merge_confirmed);
    memblock_vector_runtime rt;
    memblock_lq_key_t endpoint;
    if (!head_valid || !merge_confirmed || !vector_runtime_is_live(uid)) return 0;
    rt=vec_runtime_table[uid];
    if (!rt.is_fof || !rt.enq_done() || !rt.initial_route_done || rt.fault_count != 0 ||
        rt.fof_tail_issued || rt.fof_tail_canceled || !rt.fof_tail_prepared) return 0;
    endpoint=rt.uop[rt.data_uop_num-1].lq_start;
    repeat(rt.range_size) begin
        if (endpoint.value == `MEMBLOCK_DUT_LQ_SIZE-1) begin endpoint.value=0; endpoint.flag=~endpoint.flag; end
        else endpoint.value++;
    end
    rt.fof_tail_order_key=endpoint; rt.fof_tail_order_key_valid=1;
    // RELEASE逐entry去重并按实例隔离，完整入队后查询不会以空集冒充完成。
    // 保留末端元数据；批量deq可同时释放年轻load，无须在末端停留。
    rt.fof_tail_pending=rt.resources_released();
    return rt.fof_tail_pending;
endfunction

// 抽象职责：复用标量ROB范围判断，清被覆盖实例的发送权限，不退资源或推进epoch。
// redirect事件只扫描公共活动窗口；VLS执行取消与SQ保留/drain由专用恢复入口分别处理。
function void cancel_vector_sends_by_redirect(input memblock_redirect_payload_t redirect);
    if (vec_runtime_table.num() == 0) return;
    for (memblock_uid_t uid=get_active_scan_begin_uid(); uid<get_active_scan_end_uid(); uid++)
        if (vec_runtime_table.exists(uid) && get_status(uid).active &&
            rob_order_util::vector_need_flush(vec_runtime_table[uid].rob_key,redirect))
            cancel_vector_issue_work(uid,vec_runtime_table[uid].dynamic_epoch);
endfunction
