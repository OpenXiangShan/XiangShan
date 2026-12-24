// 本文件在 common_data_transaction 类内 include，保持唯一公共数据 owner。
// 抽象职责：只初始化公共状态空壳，不激活 ROB，不预分配 LSQ，也不发布运行期 ready。
function status_transaction init_vector_status_for_uid(input memblock_uid_t uid);
    main_control_transaction tr;
    tr=get_main_transaction(uid);
    if (!(tr.op_class inside {MEMBLOCK_OP_CLASS_V_LOAD,MEMBLOCK_OP_CLASS_V_STORE}) ||
        tr.vec_table == null || vec_runtime_table.exists(uid)) begin
        `uvm_fatal("VEC_RUNTIME", $sformatf("invalid vector status initialization uid=%0d",uid))
    end
    return init_status_for_uid(uid);
endfunction

// 抽象职责：将已有公共 activation 与向量状态创建组合起来，不创建第二张 ROB map。
// 新 epoch 必须先由公共 recovery 更新并清理标志；本入口不会自行模拟 redirect。
function bit activate_vector_uid(input memblock_uid_t uid);
    main_control_transaction tr;
    status_transaction status;
    memblock_vector_runtime runtime;
    bit reissue;
    tr=get_main_transaction(uid);
    status=get_status(uid);
    reissue=vec_runtime_table.exists(uid) && status.redirect_pending && status.flushed &&
        vec_runtime_table[uid].canceled && vec_runtime_table[uid].resources_released() &&
        vec_runtime_table[uid].dynamic_epoch<status.dynamic_epoch;
    if (!(tr.op_class inside {MEMBLOCK_OP_CLASS_V_LOAD,MEMBLOCK_OP_CLASS_V_STORE}) ||
        tr.vec_table == null) begin
        `uvm_error("VEC_RUNTIME", $sformatf("activation requires vector static entry uid=%0d",uid))
        return 0;
    end
    if (!tr.vec_table.check_structure(tr.op_class == MEMBLOCK_OP_CLASS_V_LOAD,uid) ||
        status.active || status.terminal_done || status.enq || status.rob_commit || status.lsq_deq || status.success ||
        status.writeback || status.pass || status.fault || status.exception_pending ||
        status.replay_pending || ((status.redirect_pending || status.flushed || status.issue_killed) && !reissue) ||
        status.active_lq_mapped || status.active_sq_mapped ||
        status.get_rob_key() != tr.get_rob_key()) begin
        `uvm_error("VEC_RUNTIME", $sformatf("activation requires clean public instance uid=%0d",uid))
        return 0;
    end
    if(vector_protected_rob.exists(rob_order_util::rob_to_map_key(tr.get_rob_key()))) return 0;
    if (vec_runtime_table.exists(uid)) begin
        runtime=vec_runtime_table[uid];
        if (runtime == null || !runtime.canceled || !runtime.resources_released() ||
            runtime.dynamic_epoch >= status.dynamic_epoch) begin
            `uvm_error("VEC_RUNTIME", $sformatf("previous vector instance not recovered uid=%0d",uid))
            return 0;
        end
    end
    if(reissue) begin
        // 仅旧资源和保护均收敛后清重入门控；公共epoch已由redirect推进，本入口不再递增。
        status.redirect_pending=0;status.flushed=0;status.issue_killed=0;
    end
    runtime=memblock_vector_runtime::type_id::create($sformatf("vector_runtime_%0d",uid));
    runtime.initialize(tr,status.dynamic_epoch);
    // activate_uid 只建立公共 ROB owner，向量不能映射一个伪造的标量 LQ/SQ entry。
    activate_uid(uid,0,0);
    vec_runtime_table[uid]=runtime;
    vector_terminal_required=1;
    notify_vector_rm(VECTOR_RM_ACTIVATE, uid);
    return 1;
endfunction

// 抽象职责：接收已恢复完整身份、已完成外部协议确认的单个事实，更新向量和公共汇总。
// 同拍排序由公共adapter/batch handler执行；本入口不从raw event猜epoch，不分配资源或排队。
function memblock_vec_update_result_e apply_vector_runtime_event(input memblock_vec_runtime_event_t ev);
    status_transaction status;
    main_control_transaction tr;
    memblock_vector_runtime runtime;
    memblock_vec_update_result_e result;
    memblock_rob_map_key_t map_key;
    if (!is_valid_uid(ev.uid) || main_table_by_uid[ev.uid] == null) begin
        `uvm_error("VEC_RUNTIME", "vector event has invalid UID")
        return MEMBLOCK_VEC_INVALID;
    end
    tr=get_main_transaction(ev.uid);
    status=get_status(ev.uid);
    if (!(tr.op_class inside {MEMBLOCK_OP_CLASS_V_LOAD,MEMBLOCK_OP_CLASS_V_STORE})) begin
        `uvm_error("VEC_RUNTIME", $sformatf("vector event targets scalar uid=%0d",ev.uid))
        return MEMBLOCK_VEC_INVALID;
    end
    if (ev.dynamic_epoch < status.dynamic_epoch) begin
        // 已由旧 range owner 确认的释放，可继续结算尚未被替换的 canceled runtime。
        // 不同步公共新实例；旧资源未收尾时 activate_vector_uid 本身禁止替换运行项。
        if (ev.kind == MEMBLOCK_VEC_RELEASE && vec_runtime_table.exists(ev.uid)) begin
            runtime=vec_runtime_table[ev.uid];
            if (runtime != null && runtime.canceled && runtime.dynamic_epoch == ev.dynamic_epoch) begin
                result=runtime.apply(ev);
                if (result == MEMBLOCK_VEC_INVALID)
                    `uvm_error("VEC_RUNTIME", $sformatf("invalid old range release uid=%0d epoch=%0d",ev.uid,ev.dynamic_epoch))
                return result;
            end
        end
        return MEMBLOCK_VEC_STALE;
    end
    if (ev.dynamic_epoch != status.dynamic_epoch || !vec_runtime_table.exists(ev.uid)) begin
        `uvm_error("VEC_RUNTIME", $sformatf("vector event has no current runtime uid=%0d epoch=%0d",ev.uid,ev.dynamic_epoch))
        return MEMBLOCK_VEC_INVALID;
    end
    runtime=vec_runtime_table[ev.uid];
    if (runtime == null || runtime.dynamic_epoch != ev.dynamic_epoch ||
        runtime.rob_key != status.get_rob_key()) begin
        `uvm_error("VEC_RUNTIME", $sformatf("vector runtime identity mismatch uid=%0d",ev.uid))
        return MEMBLOCK_VEC_INVALID;
    end
    // 资源结算与取消必须可在执行被门控后到达；其它旧执行事件不能再推进状态。
    if (!(ev.kind inside {MEMBLOCK_VEC_RELEASE,MEMBLOCK_VEC_CANCEL}) &&
        (status.terminal_done || runtime.canceled || status.issue_killed ||
         status.redirect_pending || status.flushed)) return MEMBLOCK_VEC_STALE;
    if ((ev.kind inside {MEMBLOCK_VEC_ISSUE,MEMBLOCK_VEC_TAIL_ISSUE}) &&
        active_redirect.valid && rob_order_util::vector_need_flush(runtime.rob_key,active_redirect))
        return MEMBLOCK_VEC_STALE;
    map_key=rob_order_util::rob_to_map_key(runtime.rob_key);
    if (!status.active || !uid_by_active_rob.exists(map_key) || uid_by_active_rob[map_key] != ev.uid) begin
        // recovery 已撤去公共 owner 时，只允许旧 runtime 继续结算它已确认的 range。
        if (!(ev.kind inside {MEMBLOCK_VEC_RELEASE,MEMBLOCK_VEC_CANCEL}) || !runtime.canceled) begin
            `uvm_error("VEC_RUNTIME", $sformatf("vector event lacks active ROB owner uid=%0d",ev.uid))
            return MEMBLOCK_VEC_INVALID;
        end
    end
    result=runtime.apply(ev);
    if (result == MEMBLOCK_VEC_INVALID) begin
        `uvm_error("VEC_RUNTIME", $sformatf("invalid vector transition uid=%0d epoch=%0d kind=%0d uop=%0d",ev.uid,ev.dynamic_epoch,ev.kind,ev.vuopIdx))
        return result;
    end
    if (result != MEMBLOCK_VEC_APPLIED) return result;
    // 只同步公共汇总，不填写标量 LOAD/STA/STD target，也不改 commit/终态/epoch。
    // 沿用公共顺序入队进度，不另建向量 cursor；恢复时的 cursor 回退仍由公共流程负责。
    if (status.enq != runtime.enq_done())
        set_status_field(ev.uid,MEMBLOCK_STATUS_ENQ,runtime.enq_done());
    status.writeback=runtime.execution_done();
    // 执行完成不等于独立检查通过；向量RM尚未接入，本入口不伪造pass。
    status.pass=0;
    status.replay_pending=runtime.replay_pending_count != 0;
    status.lsq_deq=runtime.enq_done() && runtime.resources_released();
    if (ev.kind == MEMBLOCK_VEC_FAULT) begin
        status.fault=1; status.exception_pending=1;
        status.exception_vec|=ev.exception_vec;
        status.pass=0;
        // 这里只记录异常；禁止以宏级fault直接kill其它DATA。恢复由公共redirect边界负责。
    end
    if (ev.kind == MEMBLOCK_VEC_CANCEL) begin
        close_vector_access_context(ev.uid,ev.dynamic_epoch);
        status.issue_killed=1;
        status.pass=0;
        notify_vector_rm(VECTOR_RM_CANCEL, ev.uid);
    end
    if (ev.kind == MEMBLOCK_VEC_TAIL_WRITEBACK && vector_fof_owner_valid &&
        vector_fof_uid == ev.uid && vector_fof_epoch == ev.dynamic_epoch)
        vector_fof_owner_valid=0;
    return result;
endfunction

// 抽象职责：统一查询公共身份与恢复门控；运行项不另存可变的 active/epoch 真源。
function bit vector_runtime_is_live(input memblock_uid_t uid);
    status_transaction status;
    memblock_rob_map_key_t map_key;
    if (!is_valid_uid(uid) || !vec_runtime_table.exists(uid)) return 0;
    status=get_status(uid);
    map_key=rob_order_util::rob_to_map_key(status.get_rob_key());
    if (active_redirect.valid && rob_order_util::vector_need_flush(status.get_rob_key(),active_redirect)) return 0;
    // 自身VLS恢复会保留active ROB并清公共kill标志以等待资源drain，执行取消事实仍在runtime。
    // 保留身份不等于可再次执行：迟到allocation sample只结算采样，不重发ENQUEUE/route。
    return !vec_runtime_table[uid].canceled &&
           status.active && !status.terminal_done && !status.issue_killed &&
           !status.redirect_pending && !status.flushed && uid_by_active_rob.exists(map_key) && uid_by_active_rob[map_key] == uid &&
           vec_runtime_table[uid].rob_key == status.get_rob_key() &&
           vec_runtime_table[uid].dynamic_epoch == status.dynamic_epoch;
endfunction

// 抽象职责：供vector scheduler在真正fire前复核成员与公共恢复状态。
function bit vector_can_issue(input memblock_uid_t uid, input int unsigned epoch,
                              input int unsigned idx);
    if (issue_blocked_by_global_flush() || !vector_runtime_is_live(uid)) return 0;
    return epoch == get_status(uid).dynamic_epoch && vec_runtime_table[uid].can_issue(idx);
endfunction

// 抽象职责：给后续提交路径提供纯查询，不选择 ROB head，也不发送 commit。
function bit vector_execution_done(input memblock_uid_t uid);
    if (!vector_runtime_is_live(uid)) return 0;
    return vec_runtime_table[uid].execution_done();
endfunction

// 抽象职责：按公共提交事实与真实 range 释放事实判断正常收尾资格；不替代第十章回收器。
function bit vector_retire_ready(input memblock_uid_t uid);
    status_transaction status;
    if (!vector_execution_done(uid)) return 0;
    status=get_status(uid);
    if (active_redirect.valid && rob_order_util::vector_need_flush(status.get_rob_key(),active_redirect)) return 0;
    return status.rob_commit && !status.fault && !status.replay_pending &&
           !status.active_lq_mapped && !status.active_sq_mapped &&
           vec_runtime_table[uid].resources_released();
endfunction

// 抽象职责：供公共提交器查询向量正常资格；不读取或伪造标量pass/target，不改cursor。
function bit vector_normal_commit_ready(input memblock_uid_t uid);
    status_transaction status;
    if (!vector_runtime_is_live(uid)) return 0;
    status=get_status(uid);
    return !status.rob_commit && !status.fault && !status.exception_pending &&
           vec_runtime_table[uid].execution_done();
endfunction

// 抽象职责：非FOF自身异常先收齐全部DATA最终结果，再申请恢复，避免较年轻异常提前取消较老成员。
// FOF保留既有独立处理条件；外部更老redirect仍按公共覆盖取消，不在这里阻挡。
function bit vector_fault_commit_ready(input memblock_uid_t uid);
    memblock_vector_runtime rt;
    status_transaction status;
    if (!vector_runtime_is_live(uid)) return 0;
    rt=vec_runtime_table[uid]; status=get_status(uid);
    if (status.rob_commit || !status.fault || rt.fault_count == 0) return 0;
    if (!rt.is_fof) return rt.data_results_done();
    return rt.replay_pending_count == 0;
endfunction

// 抽象职责：同DATA的最终WB和成功反馈都收齐后结束反馈身份，允许同宏后项复用完整SQ键。
// 两个handler中后到的事件调用；partial及单一结果仍保留身份，不释放任何SQ资源。
function void release_completed_vector_store_feedback_identity(input memblock_uid_t uid,
    input int unsigned epoch, input int unsigned idx);
    memblock_vector_runtime rt;
    memblock_vec_entry_owner_t owner;
    memblock_sq_map_key_t key;
    if (!vec_runtime_table.exists(uid) || vec_runtime_table[uid].dynamic_epoch!=epoch) begin
        `uvm_fatal("VEC_FB_OWNER", "completed feedback cleanup has no matching vector instance")
        return;
    end
    rt=vec_runtime_table[uid];
    if (idx>=rt.data_uop_num) begin
        `uvm_fatal("VEC_FB_OWNER", "completed feedback cleanup has invalid DATA index")
        return;
    end
    if (!rt.is_store || !rt.uop[idx].allocation_valid ||
        !rt.uop[idx].terminal || !rt.uop[idx].feedback_success_seen) return;
    key=rob_order_util::sq_to_map_key(rt.uop[idx].sq_start);
    if (!vector_store_feedback_owner_by_sq.exists(key)) begin
        `uvm_fatal("VEC_FB_OWNER", "completed DATA feedback identity disappeared before final response")
        return;
    end
    owner=vector_store_feedback_owner_by_sq[key];
    if (owner.uid!=uid || owner.dynamic_epoch!=epoch || owner.vuopIdx!=idx || owner.offset!=0) begin
        `uvm_fatal("VEC_FB_OWNER", "completed feedback cleanup would delete a rebound DATA owner")
        return;
    end
    vector_store_feedback_owner_by_sq.delete(key);
endfunction

// 抽象职责：普通取消完成旧保护交接或宏最终退役时，结束本实例尚存的DATA反馈身份。
// 仅遍历当前宏已分配成员，不清逐entry资源账本，不推进指针或归还容量。
function void release_vector_store_feedback_identity(input memblock_uid_t uid,
                                                     input int unsigned epoch);
    memblock_vector_runtime rt;
    memblock_vec_entry_owner_t owner;
    memblock_sq_map_key_t key;
    if (!vec_runtime_table.exists(uid) || vec_runtime_table[uid].dynamic_epoch!=epoch) begin
        `uvm_fatal("VEC_FB_OWNER", "feedback identity cleanup has no matching vector instance")
        return;
    end
    rt=vec_runtime_table[uid];
    if (!rt.is_store) return;
    foreach (rt.uop[i]) begin
        if (!rt.uop[i].allocation_valid) continue;
        key=rob_order_util::sq_to_map_key(rt.uop[i].sq_start);
        if (!vector_store_feedback_owner_by_sq.exists(key)) begin
            if (rt.uop[i].terminal && rt.uop[i].feedback_success_seen) continue;
            `uvm_fatal("VEC_FB_OWNER", "allocated store DATA lost its feedback identity before cleanup")
            return;
        end
        owner=vector_store_feedback_owner_by_sq[key];
        if (owner.uid!=uid || owner.dynamic_epoch!=epoch || owner.vuopIdx!=i || owner.offset!=0) begin
            // 同宏可超过完整SQ键周期；旧DATA已收齐结果时不能误删新DATA的同键身份。
            if (rt.uop[i].terminal && rt.uop[i].feedback_success_seen) continue;
            `uvm_fatal("VEC_FB_OWNER", "feedback identity cleanup would delete another DATA owner")
            return;
        end
        vector_store_feedback_owner_by_sq.delete(key);
    end
endfunction

// 抽象职责：公共retire分派的向量分支；仅核对真实资源已结算，不再次归还容量。
function void try_retire_vector_uid(input memblock_uid_t uid);
    status_transaction status;
    memblock_vector_runtime rt;
    memblock_rob_map_key_t key;
    if (!vec_runtime_table.exists(uid)) return;
    status=get_status(uid); rt=vec_runtime_table[uid];
    if (!status.active || !status.rob_commit || status.terminal_done ||
        status.dynamic_epoch != rt.dynamic_epoch) return;
    // 发射暂停不等于所有宏禁止收尾；只阻止被覆盖实例，较老宏的最后一次deq仍可触发回收。
    // 若无差别等待全局flush结束，未覆盖宏可能再无新事件而永久保持active。
    if (active_redirect.valid && rob_order_util::vector_need_flush(rt.rob_key,active_redirect)) return;
    key=rob_order_util::rob_to_map_key(rt.rob_key);
    if (!rt.resources_released() || vector_protected_rob.exists(key)) return;
    if (status.fault) begin
        // 自身VLS恢复已经真实生效并完成旧事件保护，才可异常terminal；申请时不能提前回收。
        if (!rt.canceled || status.redirect_pending || status.flushed) return;
    end else if (!rt.execution_done() || status.replay_pending || status.issue_killed) return;
    // 本宏只等待自己的发送保留；另一宏的driver慢路不能阻止本宏收尾。
    if (rt.fof_tail_reserved) return;
    foreach(rt.uop[i]) begin
        if (rt.uop[i].send_reserved || rt.uop[i].issue_accepted || rt.uop[i].replay_pending) return;
        if (!status.fault && rt.is_store && !rt.uop[i].feedback_success_seen) return;
    end
    release_vector_store_feedback_identity(uid,rt.dynamic_epoch);
    status.lsq_deq=1; status.exception_pending=0; status.replay_pending=0;
    status.redirect_pending=0; status.flushed=0; status.issue_killed=0;
    // success仅为正常运行期终态；pass保持0，日志明确未运行向量RM。
    set_status_field(uid,MEMBLOCK_STATUS_SUCCESS,!status.fault);
    set_status_field(uid,MEMBLOCK_STATUS_TERMINAL_DONE,1);
    // 部分入队的load/FOF可在自身异常恢复后终结；剩余静态成员已经被取消，不会再入队。
    // 沿用顺序admission前缀跨过这个真实终态，不能等待已删除runtime，也不能伪造enq_done。
    // 已整宏入队或已被后继超过的UID不重复推进；标量不经过此回收入口。
    if (status.fault && get_next_new_admit_uid()==uid) begin
        mark_uid_enqueued(uid);
        `uvm_info("VEC_ADMISSION_TERMINAL",$sformatf("advance past partial fault terminal uid=%0d enqueued=%0d DATA=%0d",
            uid,rt.enqueued_count,rt.data_uop_num),UVM_LOW)
    end
    // 同步交付值副本后照常回收；不等待RM算法/check，也不保留内部可写句柄。
    notify_vector_rm(VECTOR_RM_RETIRE, uid);
    retire_active_uid(uid);
    if (!release_vector_access_context(uid,rt.dynamic_epoch))
        `uvm_fatal("VEC_RETIRE","completed vector context still has an active consumer")
    `uvm_info("VEC_RETIRE",$sformatf("uid=%0d epoch=%0d fault=%0d DATA=%0d WB=%0d faults=%0d released=%0d RM=NOT_RUN",
        uid,rt.dynamic_epoch,status.fault,rt.data_uop_num,rt.written_back_count,rt.fault_count,rt.released_count),UVM_LOW)
    vec_runtime_table.delete(uid);
endfunction
