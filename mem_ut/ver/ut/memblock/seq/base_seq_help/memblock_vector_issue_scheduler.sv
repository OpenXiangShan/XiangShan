`ifndef MEMBLOCK_VECTOR_ISSUE_SCHEDULER__SV
`define MEMBLOCK_VECTOR_ISSUE_SCHEDULER__SV
// 抽象职责：从当前两个候选池统一选取最多两个任务并保留不同lane；不驱动端口，
// 不生成假WB、不分配资源。扫描仅限已分配成员池，首版不按类别固定优先。
class memblock_vector_issue_scheduler extends uvm_object;
    `uvm_object_utils(memblock_vector_issue_scheduler)
    common_data_transaction data;
    lsq_ctrl_model lsq;
    function new(string name="memblock_vector_issue_scheduler");
        super.new(name); data=common_data_transaction::get(); lsq=lsq_ctrl_model::get();
    endfunction

    function bit eligible(input memblock_vec_issue_item_t item, input int unsigned lane);
        memblock_vector_runtime rt;
        if (lane>=2) return 0;
        if (item.kind == MEMBLOCK_VEC_ISSUE_TAIL) begin
            if (!data.vector_tail_can_issue(item,lsq.lq_deq_ptr,1)) return 0;
        end else begin
            if (!data.vector_can_issue(item.uid,item.dynamic_epoch,item.vuopIdx)) return 0;
            rt=data.vec_runtime_table[item.uid];
            if (rt.is_ordered && !rt.is_store &&
                !data.vector_ordered_lq_ready(item.uid,item.vuopIdx,lsq.lq_deq_ptr,1)) return 0;
            if (rt.uop[item.vuopIdx].send_reserved || item.replay_seq != rt.uop[item.vuopIdx].replay_seq) return 0;
            if (rt.uop[item.vuopIdx].send_lane_valid && rt.uop[item.vuopIdx].send_lane != lane) return 0;
        end
        rt=data.vec_runtime_table[item.uid];
        if (rt.is_fof) begin
            if (data.vector_fof_reservation_valid) return 0;
            if (data.vector_fof_owner_valid &&
                (data.vector_fof_uid!=item.uid || data.vector_fof_epoch!=item.dynamic_epoch)) return 0;
            if (item.kind == MEMBLOCK_VEC_ISSUE_DATA &&
                !data.vector_fof_lq_ready(item.uid,item.vuopIdx,lsq.lq_deq_ptr,1)) return 0;
        end
        return 1;
    endfunction

    // 抽象职责：普通仲裁和受控让位共用新增发送总闸，不影响已有请求结算。
    function bit admission_open();
        return !data.is_global_stop_prepare_requested() && !data.is_global_stop_requested() &&
               !data.issue_blocked_by_global_flush();
    endfunction

    // 抽象职责：比较当前活动DATA身份的环形年龄；同宏仅同UID/epoch内比较uopIdx。
    function bit older_data(input memblock_vec_issue_item_t candidate,
                            input memblock_vec_issue_item_t held);
        memblock_rob_key_t candidate_rob, held_rob;
        if (candidate.kind != MEMBLOCK_VEC_ISSUE_DATA || held.kind != MEMBLOCK_VEC_ISSUE_DATA ||
            !data.vector_runtime_is_live(candidate.uid) || !data.vector_runtime_is_live(held.uid)) return 0;
        if (data.vec_runtime_table[candidate.uid].dynamic_epoch != candidate.dynamic_epoch ||
            data.vec_runtime_table[held.uid].dynamic_epoch != held.dynamic_epoch) return 0;
        candidate_rob=data.vec_runtime_table[candidate.uid].rob_key;
        held_rob=data.vec_runtime_table[held.uid].rob_key;
        if (candidate_rob==held_rob)
            return candidate.uid==held.uid && candidate.dynamic_epoch==held.dynamic_epoch &&
                   candidate.vuopIdx<held.vuopIdx;
        return rob_order_util::rob_is_after(held_rob,candidate_rob);
    endfunction

    // 抽象职责：比较两个活动动态实例的严格宏年龄；同ROB不比较DATA/TAIL先后。
    function bit strict_macro_older(input memblock_vec_issue_item_t candidate,
                                   input memblock_vec_issue_item_t other);
        memblock_rob_key_t candidate_rob,other_rob;
        if(!data.vector_runtime_is_live(candidate.uid) || !data.vector_runtime_is_live(other.uid)) return 0;
        if(data.vec_runtime_table[candidate.uid].dynamic_epoch!=candidate.dynamic_epoch ||
           data.vec_runtime_table[other.uid].dynamic_epoch!=other.dynamic_epoch) return 0;
        candidate_rob=data.vec_runtime_table[candidate.uid].rob_key;
        other_rob=data.vec_runtime_table[other.uid].rob_key;
        return candidate_rob!=other_rob && rob_order_util::rob_is_after(other_rob,candidate_rob);
    endfunction

    // 抽象职责：只有未接受DATA可让位；TAIL候选必须属于当前唯一FOF且严格更老。
    // 这是发送槽前进性规则，不给普通空槽仲裁增加TAIL固定优先级。
    function bit older_yield_candidate(input memblock_vec_issue_item_t candidate,
                                      input memblock_vec_issue_item_t held);
        if(held.kind!=MEMBLOCK_VEC_ISSUE_DATA) return 0;
        if(candidate.kind==MEMBLOCK_VEC_ISSUE_DATA) return older_data(candidate,held);
        if(!data.vector_fof_owner_valid || candidate.uid!=data.vector_fof_uid ||
           candidate.dynamic_epoch!=data.vector_fof_epoch ||
           !data.vector_runtime_is_live(candidate.uid) || !data.vec_runtime_table[candidate.uid].is_fof)
            return 0;
        return strict_macro_older(candidate,held);
    endfunction

    // 抽象职责：只读有界活动池，为被背压lane找一个严格更老且当前可发的替代者。
    // 不保留、不记fire；另一lane冻结的目标按完整身份排除。
    function bit find_older_eligible(input memblock_vec_issue_item_t held,
        input int unsigned lane, input bit excluded_valid,
        input memblock_vec_issue_item_t excluded, output memblock_vec_issue_item_t target);
        memblock_vec_issue_item_t candidates[$];
        bit found;
        target='{default:'0}; found=0;
        if (lane>=2 || !admission_open()) return 0;
        foreach(data.vector_ordered_issue_q[i]) candidates.push_back(data.vector_ordered_issue_q[i]);
        foreach(data.vector_unordered_issue_q[i]) candidates.push_back(data.vector_unordered_issue_q[i]);
        if(data.vector_fof_owner_valid) begin
            target='{kind:MEMBLOCK_VEC_ISSUE_TAIL,default:'0};
            target.uid=data.vector_fof_uid;target.dynamic_epoch=data.vector_fof_epoch;
            candidates.push_back(target);target='{default:'0};
        end
        foreach(candidates[i]) begin
            if (excluded_valid && data.vector_same_issue_item(candidates[i],excluded)) continue;
            if (!eligible(candidates[i],lane) || !older_yield_candidate(candidates[i],held)) continue;
            if (!found ||
                ((candidates[i].kind==MEMBLOCK_VEC_ISSUE_DATA && target.kind==MEMBLOCK_VEC_ISSUE_DATA) ?
                    older_data(candidates[i],target) : strict_macro_older(candidates[i],target))) begin
                found=1; target=candidates[i];
            end
        end
        return found;
    endfunction

    // 抽象职责：对当前空闲接口匹配两池候选；default随机，开启静态priority则最大并列随机。
    function void select_batch(output memblock_vec_issue_item_t items[$], output int unsigned lanes[$]);
        memblock_vec_issue_item_t candidates[$], item;
        bit [1:0] free_lanes;
        bit compare_pri;
        int unsigned best_pri, pri, selected, ties;
        bit found, can0, can1;
        memblock_vector_gen_cfg_t cfg;
        items.delete(); lanes.delete();
        if (!admission_open()) return;
        cfg=seq_csr_common::get_vector_gen_cfg(); compare_pri=(cfg.vec_uop_send_pri_en!=0);
        foreach(data.vector_ordered_issue_q[i]) candidates.push_back(data.vector_ordered_issue_q[i]);
        foreach(data.vector_unordered_issue_q[i]) candidates.push_back(data.vector_unordered_issue_q[i]);
        // tail不放入普通DATA池；从唯一活动FOF的独立资格构造临时候选。
        // 不增加tail专用优先级，仍参与本批普通仲裁；原始接收协议待第八章接通。
        if (data.vector_fof_owner_valid) begin
            item='{kind:MEMBLOCK_VEC_ISSUE_TAIL,default:'0}; item.uid=data.vector_fof_uid;
            item.dynamic_epoch=data.vector_fof_epoch; item.kind=MEMBLOCK_VEC_ISSUE_TAIL;
            candidates.push_back(item);
        end
        free_lanes=2'b11 & ~data.vector_driver_pending_mask;
        // 持续发送时每拍结算后调用；pending掩码排除仍在等待的lane，仅补充空闲接口。
        repeat(2) begin
            found=0; best_pri=0; selected=0; ties=0;
            foreach(candidates[i]) begin
                can0=free_lanes[0] && eligible(candidates[i],0);
                can1=free_lanes[1] && eligible(candidates[i],1);
                if (!can0 && !can1) continue;
                pri=0;
                if (compare_pri && candidates[i].kind == MEMBLOCK_VEC_ISSUE_DATA) begin
                    main_control_transaction tr;
                    tr=data.get_main_transaction(candidates[i].uid);
                    pri=tr.vec_table.uop[candidates[i].vuopIdx].uop_send_pri;
                end
                if (!found || pri>best_pri) begin
                    found=1; selected=i; best_pri=pri; ties=1;
                end else if (pri==best_pri) begin
                    ties++; if ($urandom_range(1,ties)==1) selected=i;
                end
            end
            if (!found) break;
            item=candidates[selected];
            can0=free_lanes[0] && eligible(item,0); can1=free_lanes[1] && eligible(item,1);
            begin
                int unsigned lane;
                lane=(can0 && can1) ? $urandom_range(0,1) : (can0 ? 0 : 1);
                if (!data.reserve_vector_issue(item,lane,lsq.lq_deq_ptr,1))
                    `uvm_fatal("VEC_ISSUE", "candidate changed during atomic selection")
                items.push_back(item); lanes.push_back(lane); free_lanes[lane]=0;
            end
        end
    endfunction
endclass
`endif
