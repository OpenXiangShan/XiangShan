`ifndef MEMBLOCK_MIXED_ISSUE_DISPATCH_BASE_SEQUENCE__SV
`define MEMBLOCK_MIXED_ISSUE_DISPATCH_BASE_SEQUENCE__SV

// 抽象职责：显式混合回归逐端口保持背压中的普通 STA，同时逐逻辑请求保留有界等待。
// 不改变纯标量默认策略，不驱动端口、不制造fire，不改变公共IQ生命周期。
class memblock_mixed_issue_dispatch_base_sequence extends memblock_issue_dispatch_base_sequence;
    `uvm_object_utils(memblock_mixed_issue_dispatch_base_sequence)
    typedef struct {
        memblock_issue_q_item_t item;
        longint unsigned first_cycle;
    } wait_record_t;
    // 中文注释：只跟踪已呈现但未fire的有限IQ成员；换物理pipe不产生新身份。
    protected wait_record_t waits[$];
    protected longint unsigned last_cycle;
    protected int unsigned reset_epoch;
    protected bit clock_seen;
    // 中文注释：普通Store/CBO.ZERO的STA整批呈现后推进一次；仅选择物理端口，
    // 不表示实例或等待年龄；其它CMO和原子批次不推进本偏移。
    protected int unsigned sta_pipe_offset;
    // 动态实例绑定到首次发射的队列，replay_seq 变化不重新选路。
    typedef struct {
        int unsigned dynamic_epoch;
        memblock_rob_key_t rob_key;
        int unsigned lane;
    } sta_owner_t;
    protected sta_owner_t sta_owner[memblock_uid_t];
    protected memblock_issue_q_item_t held_sta[$];

    function new(string name="memblock_mixed_issue_dispatch_base_sequence");
        super.new(name);
        clock_seen=0;
        sta_pipe_offset=0;
    endfunction

    // 已有端口轮换和跨重发绑定仅适用于普通 Store 和 CBO.ZERO。
    protected function bit persistent_sta(input memblock_issue_q_item_t item,
                                          input bit for_lane_binding);
        main_control_transaction main_tr;
        memblock_op_behavior_t behavior;
        if (item.target != MEMBLOCK_ISSUE_TARGET_STA) return 0;
        main_tr = data.get_main_transaction(item.uid);
        behavior = lsq_ctrl_model::derive_op_behavior(main_tr);
        if (main_tr.fuType != MEMBLOCK_FUTYPE_STU || behavior.is_atomic) return 0;
        if (main_tr.op_class == MEMBLOCK_OP_CLASS_CBO) begin
            if (behavior.kind != MEMBLOCK_OP_BEHAVIOR_CBO || !behavior.is_cbo)
                return 0;
            if (main_tr.fuOpType == MEMBLOCK_LSUOP_CBO_ZERO) return 1;
            return !for_lane_binding &&
                   (main_tr.fuOpType inside {MEMBLOCK_LSUOP_CBO_CLEAN, MEMBLOCK_LSUOP_CBO_FLUSH,
                                             MEMBLOCK_LSUOP_CBO_INVAL});
        end
        return main_tr.op_class == MEMBLOCK_OP_CLASS_STORE &&
               behavior.kind == MEMBLOCK_OP_BEHAVIOR_STORE && !behavior.is_cbo &&
               main_tr.fuOpType inside {MEMBLOCK_LSUOP_SB, MEMBLOCK_LSUOP_SH,
                                        MEMBLOCK_LSUOP_SW, MEMBLOCK_LSUOP_SD};
    endfunction

    // 轮换只决定新实例的首选端口。实际分配还要服从已占用端口及原队列绑定。
    virtual function void choose_issue_pipes(input memblock_issue_q_item_t items[$],
                                             output int unsigned pipes[$]);
        super.choose_issue_pipes(items,pipes);
        if (items.size() == 0 || MEMBLOCK_DUT_STA_PIPE_NUM < 2 ||
            seq_csr_common::get_sta_pip_num_limit() < 2) return;
        foreach (items[i]) if (!persistent_sta(items[i], 1'b1)) return;
        foreach (pipes[i]) pipes[i] = (i + sta_pipe_offset) % MEMBLOCK_DUT_STA_PIPE_NUM;
        sta_pipe_offset = (sta_pipe_offset + 1) % MEMBLOCK_DUT_STA_PIPE_NUM;
    endfunction

    // 已上端口的请求先排空。独占重试仍留在 IQ，下一轮由原调度器重新判优。
    virtual function void assign_issue_candidates(input lintsissue_agent_agent_xaction tr,
        input memblock_issue_q_item_t load_items[$], sta_items[$], std_items[$],
        ref memblock_issue_q_item_t fired_items[$]);
        bit exclusive_retry;
        memblock_issue_q_item_t empty[$];
        if (held_sta.size() != 0) begin
            foreach (load_items[i]) exclusive_retry |= issue_sched.item_has_live_uncache_retry_boost(load_items[i]);
            foreach (sta_items[i])  exclusive_retry |= issue_sched.item_has_live_uncache_retry_boost(sta_items[i]);
            foreach (std_items[i])  exclusive_retry |= issue_sched.item_has_live_uncache_retry_boost(std_items[i]);
            if (exclusive_retry) begin
                assign_sta_candidates(tr, empty, fired_items);
                return;
            end
        end
        assign_issue_items(tr, load_items, fired_items);
        assign_sta_candidates(tr, sta_items, fired_items);
        assign_issue_items(tr, std_items, fired_items);
    endfunction

    // 正在背压的请求每拍在同一端口优先呈现。仅选中真正可呈现的成员，
    // 冲突者保留在原 IQ 中，未呈现的请求绝不进入 fired_mask。
    function void assign_sta_candidates(input lintsissue_agent_agent_xaction tr,
        input memblock_issue_q_item_t items[$], ref memblock_issue_q_item_t fired_items[$]);
        int unsigned preferred[$];
        bit [MEMBLOCK_DUT_STA_PIPE_NUM-1:0] used;
        int unsigned limit;
        limit = seq_csr_common::get_sta_pip_num_limit();
        choose_issue_pipes(items, preferred);
        foreach (held_sta[i]) begin
            int unsigned lane;
            lane = held_sta[i].issue_pipe_index;
            if (used[lane])
                `uvm_fatal("STA_CONTINUATION", "invalid or duplicate pending STA")
            field_assigner.assign_issue_item_fields(tr, held_sta[i], lane);
            fired_items.push_back(held_sta[i]);
            tr.memblock_sta_persistent[lane] = 1;
            used[lane] = 1;
        end
        foreach (items[i]) begin
            memblock_issue_q_item_t item;
            int unsigned lane;
            bit ordinary, bound, already_presented;
            item = items[i];
            // 调度候选的次序可能改变，同一重发仍只由原端口上的呈现处理。
            already_presented = 0;
            foreach (held_sta[j])
                if (same_wait_identity(held_sta[j], item)) already_presented = 1;
            if (already_presented) continue;
            lane = preferred[i];
            ordinary = persistent_sta(item, 1'b1);
            bound = ordinary && sta_owner.exists(item.uid) &&
                    sta_owner[item.uid].dynamic_epoch == item.dynamic_epoch &&
                    sta_owner[item.uid].rob_key == item.rob_key;
            if (bound) lane = sta_owner[item.uid].lane;
            if (used[lane]) begin
                if (bound || !ordinary || limit < 2 || used[1-lane]) continue;
                lane = 1-lane;
            end
            item.issue_pipe_index = lane;
            if (ordinary)
                sta_owner[item.uid] = '{dynamic_epoch:item.dynamic_epoch, rob_key:item.rob_key, lane:lane};
            // 与整核 STA 输出寄存器一致，非 ZERO CBO 也在本次呈现期间保持请求。
            if (ordinary || persistent_sta(item, 1'b0))
                tr.memblock_sta_persistent[lane] = 1;
            used[lane] = 1;
            field_assigner.assign_issue_item_fields(tr, item, lane);
            fired_items.push_back(item);
        end
    endfunction

    // 抽象职责：独立检查线程不依赖finish_item返回；仅在本sequence生命周期内存活。
    virtual task body();
        fork : mixed_issue_policy_workers
            begin
                super.body();
            end
            begin
                watch_wait_timeouts();
            end
        join_any
        disable mixed_issue_policy_workers;
    endtask

    // 仲裁前先解除已失效的旧呈现。全局冻结只暂停驱动，survivor 保留绑定和等待年龄。
    virtual function void configure_issue_policy(input lintsissue_agent_agent_xaction tr);
        super.configure_issue_policy(tr);
        tr.memblock_dispatch_nonblocking_issue = 1'b1;
        synchronize_wait_clock();
        for (int i = held_sta.size() - 1; i >= 0; i--) begin
            string reason;
            reason = wait_finished_reason(held_sta[i]);
            if (reason != "" || data.issue_blocked_by_global_flush()) begin
                if (reason != "") remove_wait(held_sta[i], reason);
                tr.memblock_sta_release[held_sta[i].issue_pipe_index] = 1;
                held_sta.delete(i);
            end
        end
        // atomic 入队要求 terminal 前缀已到 token，仍存活的更老 STA 表示屏障违约。
        if (held_sta.size() != 0 && data.active_atomic_barrier_valid)
            `uvm_fatal("STA_CONTINUATION", "atomic barrier precedes older pending STA completion")
    endfunction

    // 抽象职责：区分逻辑请求与本轮呈现端口；跨端口轮换不重置等待时间。
    protected function bit same_wait_identity(input memblock_issue_q_item_t a,
                                               input memblock_issue_q_item_t b);
        return a.uid==b.uid && a.rob_key==b.rob_key && a.target==b.target &&
               a.dynamic_epoch==b.dynamic_epoch && a.replay_seq==b.replay_seq &&
               a.uop_index==b.uop_index;
    endfunction

    protected function void remove_wait(input memblock_issue_q_item_t item,
                                         input string reason);
        for(int i=waits.size()-1;i>=0;i--) begin
            if(same_wait_identity(waits[i].item,item)) begin
                `uvm_info("MIXED_ISSUE_WAIT_CLEAR",$sformatf("uid=%0d target=%0d dynamic=%0d replay=%0d uop=%0d reason=%s",
                    item.uid,item.target,item.dynamic_epoch,item.replay_seq,item.uop_index,reason),UVM_LOW)
                waits.delete(i);
            end
        end
    endfunction

    // 抽象职责：只承认永久生命周期结束；临时不可发、全局flush或丢队列不能删账。
    protected function string wait_finished_reason(input memblock_issue_q_item_t item);
        status_transaction status;
        if(!data.is_valid_uid(item.uid)) begin
            `uvm_fatal("MIXED_ISSUE_WAIT_IDENTITY","tracked UID disappeared without reset")
            return "";
        end
        status=data.get_status(item.uid);
        if(status.dynamic_epoch!=item.dynamic_epoch) return "dynamic_replaced";
        if(status.get_rob_key()!=item.rob_key) begin
            `uvm_fatal("MIXED_ISSUE_WAIT_IDENTITY","ROB identity changed without dynamic replacement")
            return "";
        end
        if(status.terminal_done) return "terminal";
        if(status.flushed) return "flushed";
        if(status.issue_killed) return "killed";
        if(!data.target_replay_seq_match(status,item.target,item.replay_seq)) return "target_replay_replaced";
        // 中文注释：此mask只能由原cancel_atomic_unasserted_std通过身份核验后置位。
        if(item.target==MEMBLOCK_ISSUE_TARGET_STD && data.is_atomic_uid(item.uid) &&
           item.uop_index<4 && status.atomic_std_canceled_mask[item.uop_index])
            return "verified_atomic_cancel";
        return "";
    endfunction

    // 抽象职责：复位切断旧实例的等待；单纯全局redirect版本变化不清除older survivor。
    protected function void synchronize_wait_clock();
        longint unsigned now_cycle;
        now_cycle=memblock_sync_pkg::get_dispatch_service_cycle();
        if(clock_seen && (reset_epoch!=memblock_sync_pkg::l2tlb_current_reset_epoch ||
                          now_cycle<last_cycle)) begin
            `uvm_info("MIXED_ISSUE_WAIT_CLEAR","physical reset/service clock reset clears old wait identities",UVM_LOW)
            waits.delete();
            held_sta.delete();
            sta_owner.delete();
        end
        reset_epoch=memblock_sync_pkg::l2tlb_current_reset_epoch;
        last_cycle=now_cycle;
        clock_seen=1;
    endfunction

    // 抽象职责：消费真实采样结果；只有父类核验并结算后的取消可走此回调。
    virtual function void observe_issue_result(input lintsissue_agent_agent_xaction tr,
        input memblock_issue_q_item_t items[$],
        input bit [MEMBLOCK_DUT_SCALAR_ISSUE_MASK_W-1:0] fired_mask);
        bit aborted;
        synchronize_wait_clock();
        aborted=tr.memblock_dispatch_aborted_by_redirect ||
                tr.memblock_dispatch_flush_epoch!=memblock_sync_pkg::dispatch_flush_epoch;
        held_sta.delete();
        foreach(items[i]) begin
            int found;
            if(fired_mask[port_idx_for_item(items[i])]) begin
                remove_wait(items[i],"real_fire");
                continue;
            end
            if(tr.memblock_atomic_std_cancelled_never_asserted) begin
                remove_wait(items[i],"verified_atomic_cancel");
                continue;
            end
            if(aborted) continue;
            if (items[i].target == MEMBLOCK_ISSUE_TARGET_STA &&
                tr.memblock_sta_persistent[items[i].issue_pipe_index])
                held_sta.push_back(items[i]);
            found=-1;
            foreach(waits[j]) if(same_wait_identity(waits[j].item,items[i])) found=j;
            if(found<0) begin
                wait_record_t record;
                record.item=items[i];record.first_cycle=last_cycle;
                waits.push_back(record);
            end else begin
                // 中文注释：更新最后呈现pipe仅供诊断，首次计时点绝不刷新。
                waits[found].item.issue_pipe_index=items[i].issue_pipe_index;
            end
        end
    endfunction

    // 抽象职责：独立检查每个未接受身份，别的请求fire不会让它无限续期。
    function void check_wait_timeouts();
        int unsigned timeout_cycles;
        synchronize_wait_clock();
        if(data==null) return;
        for(int i=waits.size()-1;i>=0;i--) begin
            string reason;
            reason=wait_finished_reason(waits[i].item);
            if(reason!="") remove_wait(waits[i].item,reason);
        end
        timeout_cycles=seq_csr_common::get_dispatch_ready_timeout();
        if(timeout_cycles==0) return;
        foreach(waits[i]) begin
            if(last_cycle-waits[i].first_cycle>=timeout_cycles) begin
                `uvm_fatal("MIXED_ISSUE_READY_TIMEOUT",$sformatf("uid=%0d target=%0d rob=%0b/%0d dynamic=%0d replay=%0d uop=%0d pipe=%0d waited=%0d limit=%0d terminal_prefix=%0d",
                    waits[i].item.uid,waits[i].item.target,waits[i].item.rob_key.flag,
                    waits[i].item.rob_key.value,waits[i].item.dynamic_epoch,
                    waits[i].item.replay_seq,waits[i].item.uop_index,
                    waits[i].item.issue_pipe_index,last_cycle-waits[i].first_cycle,
                    timeout_cycles,data.dispatch_progress.terminal_done_uid))
            end
        end
    endfunction

    // 抽象职责：生产service在negedge处理状态；posedge的真实fire先结算再检查。
    task watch_wait_timeouts();
        forever begin
            @(memblock_sync_pkg::dispatch_service_cycle);
            #1ps;
            check_wait_timeouts();
        end
    endtask
endclass
`endif
