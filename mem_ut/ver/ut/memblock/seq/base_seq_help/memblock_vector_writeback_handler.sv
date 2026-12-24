`ifndef MEMBLOCK_VECTOR_WRITEBACK_HANDLER__SV
`define MEMBLOCK_VECTOR_WRITEBACK_HANDLER__SV
// 抽象职责：恢复真实向量WB的活动身份与DATA/TAIL角色，再更新运行状态。
// 不进入scalar normalization，不申请异常head、不提交ROB、不回收LSQ或运行RM。
class memblock_vector_writeback_handler extends uvm_object;
    `uvm_object_utils(memblock_vector_writeback_handler)
    common_data_transaction data;
    function new(string name="memblock_vector_writeback_handler");
        super.new(name); data=common_data_transaction::get();
    endfunction

    // 原始采样与活动ROB、发送历史一并核对后冻结epoch；硬件没有返回epoch字段。
    function bit convert(input memblock_sync_pkg::dispatch_raw_vec_wb_t raw,
                         output memblock_wb_event_t event_item);
        memblock_uid_t uid;
        memblock_rob_key_t rob;
        memblock_vector_runtime rt;
        main_control_transaction tr;
        bit tail_role;
        longint unsigned fire_sample;
        event_item=data.make_empty_wb_event();
        if(!raw.valid) return 0;
        rob='{flag:raw.rob_flag,value:raw.rob_value};
        if(!data.lookup_active_uid_by_rob(rob,uid)) begin
            if(data.vector_old_raw_protected(rob,raw.sample_seq,raw.sample_flush_epoch)) return 0;
            `uvm_fatal("VEC_WB_OWNER",$sformatf("vector WB has no protected active owner rob=%0d/%0d sample=%0d",rob.flag,rob.value,raw.sample_seq))
        end
        if(!data.vec_runtime_table.exists(uid))
            `uvm_fatal("VEC_WB_OWNER","vector WB resolved to a scalar or missing vector runtime")
        rt=data.vec_runtime_table[uid]; tr=data.get_main_transaction(uid);
        if(rt.dynamic_epoch!=data.get_status(uid).dynamic_epoch || rt.rob_key!=rob)
            `uvm_fatal("VEC_WB_OWNER","vector WB active identity mismatch")
        if(raw.sample_flush_epoch<rt.activation_flush_epoch) begin
            `uvm_info("VEC_WB_STALE","drop captured WB predating current activation",UVM_LOW)
            return 0;
        end
        tail_role=raw.vl_wen && !raw.vec_wen && !raw.v0_wen;
        if(raw.vl_wen && !tail_role)
            `uvm_fatal("VEC_WB_ROLE","invalid mixed DATA/TAIL write enables")
        if(tail_role) begin
            if(!rt.is_fof || !rt.fof_tail_fire_seen || raw.port_id!=1 ||
               raw.pdest!=8'(1+((uid%16)*8+rt.data_uop_num)%128))
                `uvm_fatal("VEC_WB_ROLE","tail WB has no matching accepted FOF tail")
            fire_sample=rt.fof_tail_fire_sample;
        end else begin
            if(raw.vuop_idx>=rt.data_uop_num || rt.uop[raw.vuop_idx].fire_count==0)
                `uvm_fatal("VEC_WB_ROLE","DATA WB has invalid or never-accepted member")
            if(raw.pdest!=tr.vec_table.uop[raw.vuop_idx].pdest)
                `uvm_fatal("VEC_WB_ROLE","DATA WB destination disagrees with frozen input")
            fire_sample=rt.uop[raw.vuop_idx].last_fire_sample_seq;
        end
        if(raw.sample_seq==0 || raw.sample_seq<fire_sample)
            `uvm_fatal("VEC_WB_SAMPLE","WB sample predates accepted input")
        // 当前不把flushPipe/replayInst/trigger事件猜成普通结果；保留真实payload并明确能力边界。
        // 当前生成的VLMergeBuffer在fromSplit分配时trigger置0（真实异常再覆盖）。
        // 保留raw值；BreakpointExp由exceptionVec[3]证明，不能把无异常的0占位误判成恢复请求。
        if(raw.flush_pipe || raw.replay_inst || !(raw.trigger inside {4'h0,4'hf}))
            `uvm_fatal("VEC_WB_CONTROL_PENDING",$sformatf("unhandled vector control flush=%0d replay=%0d trigger=0x%0h",raw.flush_pipe,raw.replay_inst,raw.trigger))
        event_item.valid=1; event_item.source=MEMBLOCK_WB_EVENT_SOURCE_VECTOR_WB;
        event_item.port_id=raw.port_id; event_item.uid=uid; event_item.has_uid=1;
        event_item.rob_key=rob; event_item.has_rob=1;
        event_item.vector_ls=1; event_item.real_wb_valid=1;
        event_item.dynamic_epoch=rt.dynamic_epoch; event_item.has_dynamic_epoch=1;
        event_item.vector_wb=raw; event_item.uop_index=raw.vuop_idx;
        event_item.exception_vec=raw.exception_vec; event_item.has_exception=(raw.exception_vec!=0);
        event_item.cycle=raw.cycle;
        return 1;
    endfunction

    // 抽象职责：用完整base SQ的独立反馈身份恢复store DATA，允许base资源已出队。
    // 已取消且base已释放仍复用原严格旧保护；LQ字段不能作为身份fallback。
    function bit convert_feedback(input memblock_sync_pkg::dispatch_raw_iq_feedback_t raw,
                                  output memblock_wb_event_t event_item);
        memblock_vec_entry_owner_t owner;
        memblock_redirect_deleted_owner_t old;
        memblock_sq_key_t sq;
        memblock_vector_runtime rt;
        event_item=data.make_empty_wb_event();
        if(!raw.valid) return 0;
        sq='{flag:raw.sq_flag,value:raw.sq_value};
        if(!raw.vector_feedback || !raw.sq_valid) begin
            `uvm_fatal("VEC_FB_OWNER","vector feedback is missing full SQ key")
            return 0;
        end
        if(!data.vector_store_feedback_owner_by_sq.exists(rob_order_util::sq_to_map_key(sq))) begin
            if(data.vector_protected_sq.exists(rob_order_util::sq_to_map_key(sq))) begin
                old=data.vector_protected_sq[rob_order_util::sq_to_map_key(sq)];
                if(old.is_vector && data.vector_old_raw_protected(data.vec_runtime_table[old.uid].rob_key,
                    raw.sample_seq,raw.sample_flush_epoch)) return 0;
            end
            `uvm_fatal("VEC_FB_OWNER","vector feedback has no protected full SQ owner")
            return 0;
        end
        owner=data.vector_store_feedback_owner_by_sq[rob_order_util::sq_to_map_key(sq)];
        if(!data.vec_runtime_table.exists(owner.uid)) begin
            `uvm_fatal("VEC_FB_OWNER","vector feedback runtime missing")
            return 0;
        end
        rt=data.vec_runtime_table[owner.uid];
        if(!rt.is_store || rt.dynamic_epoch!=owner.dynamic_epoch ||
           data.get_status(owner.uid).dynamic_epoch!=owner.dynamic_epoch || owner.vuopIdx>=rt.data_uop_num) begin
            `uvm_fatal("VEC_FB_OWNER","vector feedback owner identity mismatch")
            return 0;
        end
        if(owner.offset!=0 || sq!=rt.uop[owner.vuopIdx].sq_start) begin
            `uvm_fatal("VEC_FB_OWNER","vector feedback key is not the allocated DATA base")
            return 0;
        end
        if(rt.canceled && rt.uop[owner.vuopIdx].released_mask[0]) begin
            // 原资源map在base释放后只容许严格受保护的旧反馈，不能因新索引存活而吞掉越界。
            if(data.vector_protected_sq.exists(rob_order_util::sq_to_map_key(sq))) begin
                old=data.vector_protected_sq[rob_order_util::sq_to_map_key(sq)];
                if(old.is_vector && old.uid==owner.uid && old.old_dynamic_epoch==owner.dynamic_epoch &&
                   data.vector_old_raw_protected(rt.rob_key,raw.sample_seq,raw.sample_flush_epoch)) return 0;
            end
            `uvm_fatal("VEC_FB_OWNER","canceled released DATA feedback has no matching protection")
            return 0;
        end
        if(raw.sample_flush_epoch<rt.activation_flush_epoch) return 0;
        if(!rt.uop[owner.vuopIdx].allocation_sampled || rt.uop[owner.vuopIdx].fire_count==0 ||
           raw.sample_seq==0 || raw.sample_seq<rt.uop[owner.vuopIdx].last_fire_sample_seq) begin
            `uvm_fatal("VEC_FB_SAMPLE","feedback predates real accepted DATA")
            return 0;
        end
        event_item.valid=1; event_item.vector_ls=1;
        event_item.source=MEMBLOCK_WB_EVENT_SOURCE_VECTOR_FEEDBACK;
        event_item.uid=owner.uid; event_item.has_uid=1;
        event_item.rob_key=rt.rob_key; event_item.has_rob=1;
        event_item.sq_key=sq; event_item.has_sq=1;
        event_item.uop_index=owner.vuopIdx;
        event_item.dynamic_epoch=owner.dynamic_epoch; event_item.has_dynamic_epoch=1;
        event_item.replay_seq=rt.uop[owner.vuopIdx].replay_seq; event_item.has_replay_seq=1;
        event_item.vector_feedback=raw; event_item.port_id=raw.port_id; event_item.cycle=raw.cycle;
        return 1;
    endfunction

    // 抽象职责：成功反馈不冒充WB；partial miss在无时间消耗操作中迁移状态并唯一回原池。
    function bit handle_feedback(input memblock_wb_event_t event_item);
        memblock_vector_runtime rt;
        memblock_vec_runtime_event_t ev;
        memblock_vec_issue_item_t item;
        memblock_sync_pkg::dispatch_raw_iq_feedback_t raw;
        int unsigned idx;
        if(!event_item.vector_ls || !event_item.has_dynamic_epoch || !event_item.has_replay_seq)
            `uvm_fatal("VEC_FB_EVENT","feedback requires frozen instance and accepted attempt")
        rt=data.vec_runtime_table[event_item.uid]; idx=event_item.uop_index;
        raw=event_item.vector_feedback;
        if(rt.dynamic_epoch!=event_item.dynamic_epoch || rt.canceled) return 0;
        if(idx>=rt.data_uop_num || event_item.replay_seq!=rt.uop[idx].replay_seq)
            `uvm_fatal("VEC_FB_EVENT","feedback attempt changed before handling")
        if(raw.hit) begin
            // 同拍IQ先于WB；允许已正常WB后的成功通知，但不允许重复计数或无接受历史。
            if(rt.uop[idx].feedback_success_seen || rt.uop[idx].replay_pending ||
               (!rt.uop[idx].issue_accepted && !rt.uop[idx].terminal)) begin
                `uvm_fatal("VEC_FB_EVENT","duplicate or unaccepted success feedback")
                return 0;
            end
            rt.uop[idx].feedback_success_seen=1;
        end else begin
            if(!raw.is_vec_part_replay || raw.vec_replay_mask==0 ||
               (raw.vec_replay_mask >> rt.range_size)!=0 || !rt.uop[idx].issue_accepted ||
               rt.uop[idx].terminal || rt.uop[idx].replay_pending || rt.uop[idx].feedback_success_seen ||
               !rt.uop[idx].send_lane_valid)
                `uvm_fatal("VEC_FB_REPLAY","partial replay has invalid fields or no live outstanding DATA; full retry protocol not inferred")
            item='{kind:MEMBLOCK_VEC_ISSUE_DATA,default:'0};
            item.uid=rt.uid; item.dynamic_epoch=rt.dynamic_epoch; item.vuopIdx=idx;
            item.replay_seq=rt.uop[idx].replay_seq;
            foreach(data.vector_ordered_issue_q[i])
                if(data.vector_same_issue_item(data.vector_ordered_issue_q[i],item))
                    `uvm_fatal("VEC_FB_REPLAY","accepted DATA unexpectedly remains in ordered pool")
            foreach(data.vector_unordered_issue_q[i])
                if(data.vector_same_issue_item(data.vector_unordered_issue_q[i],item))
                    `uvm_fatal("VEC_FB_REPLAY","accepted DATA unexpectedly remains in unordered pool")
            ev='{kind:MEMBLOCK_VEC_STORE_REPLAY,default:'0};
            ev.uid=rt.uid; ev.dynamic_epoch=rt.dynamic_epoch; ev.vuopIdx=idx;
            ev.replay_mask=raw.vec_replay_mask; ev.replay_mb_idx=raw.vec_replay_mb_idx;
            if(data.apply_vector_runtime_event(ev)!=MEMBLOCK_VEC_APPLIED)
                `uvm_fatal("VEC_FB_REPLAY","preflighted replay transition failed")
            item.replay_seq=rt.uop[idx].replay_seq;
            if(rt.is_ordered) data.vector_ordered_issue_q.push_back(item);
            else data.vector_unordered_issue_q.push_back(item);
        end
        rt.uop[idx].feedback_snapshot=raw;
        if(raw.hit) data.release_completed_vector_store_feedback_identity(rt.uid,rt.dynamic_epoch,idx);
        `uvm_info("VEC_FB_STATE",$sformatf("uid=%0d uop=%0d hit=%0d mask=0x%0h replay_seq=%0d lane=%0d sample=%0d",
            rt.uid,idx,raw.hit,raw.vec_replay_mask,rt.uop[idx].replay_seq,rt.uop[idx].send_lane,raw.sample_seq),UVM_LOW)
        data.try_retire_committed_uid(event_item.uid);
        return 1;
    endfunction

    function bit handle(input memblock_wb_event_t event_item);
        memblock_vec_runtime_event_t ev;
        memblock_vec_update_result_e result;
        memblock_vector_runtime rt;
        bit tail_role;
        if(!event_item.vector_ls || !event_item.has_dynamic_epoch || !event_item.real_wb_valid)
            `uvm_fatal("VEC_WB_EVENT","vector handler requires converted immutable WB")
        if(!data.vec_runtime_table.exists(event_item.uid))
            `uvm_fatal("VEC_WB_EVENT","vector runtime disappeared before semantic handling")
        rt=data.vec_runtime_table[event_item.uid];
        if(rt.dynamic_epoch!=event_item.dynamic_epoch) return 0;
        tail_role=event_item.vector_wb.vl_wen && !event_item.vector_wb.vec_wen && !event_item.vector_wb.v0_wen;
        ev='{default:'0}; ev.uid=event_item.uid; ev.dynamic_epoch=event_item.dynamic_epoch;
        ev.vuopIdx=event_item.uop_index; ev.wb_data=event_item.vector_wb.data;
        ev.exception_vec=event_item.exception_vec; ev.final_vl=event_item.vector_wb.vl;
        ev.kind=tail_role ? MEMBLOCK_VEC_TAIL_WRITEBACK :
                (event_item.has_exception ? MEMBLOCK_VEC_FAULT : MEMBLOCK_VEC_WRITEBACK);
        result=data.apply_vector_runtime_event(ev);
        if(result==MEMBLOCK_VEC_STALE) return 0;
        if(result!=MEMBLOCK_VEC_APPLIED)
            `uvm_fatal("VEC_WB_EVENT","duplicate or invalid true vector writeback")
        if(tail_role) rt.fof_tail_wb_snapshot=event_item.vector_wb;
        else rt.uop[ev.vuopIdx].wb_snapshot=event_item.vector_wb;
        if(!tail_role && rt.is_store)
            data.release_completed_vector_store_feedback_identity(rt.uid,rt.dynamic_epoch,ev.vuopIdx);
        `uvm_info("VEC_WB_STATE",$sformatf("uid=%0d epoch=%0d role=%s uop=%0d sample=%0d exception=0x%0h outstanding=%0d WB=%0d faults=%0d",
            ev.uid,ev.dynamic_epoch,tail_role?"TAIL":"DATA",ev.vuopIdx,event_item.vector_wb.sample_seq,
            ev.exception_vec,rt.outstanding_count,rt.written_back_count,rt.fault_count),UVM_LOW)
        data.try_retire_committed_uid(event_item.uid);
        return 1;
    endfunction
endclass
`endif
