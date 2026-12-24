// 在唯一 lsq_ctrl_model 内 include；标量 commit_allocate() 保留原有语义。
static function bit is_vector_main(input main_control_transaction tr);
    return tr != null && tr.op_class inside {MEMBLOCK_OP_CLASS_V_LOAD,MEMBLOCK_OP_CLASS_V_STORE};
endfunction

// 抽象职责：从宏静态形状派生成员资源需求，不把向量送进标量 route/commit 分类。
static function memblock_op_behavior_t derive_vector_behavior(input main_control_transaction tr);
    memblock_op_behavior_t b;
    b=make_default_behavior();
    if (!is_vector_main(tr) || tr.vec_table == null)
        `uvm_fatal("VEC_LSQ", "vector allocation requires static vector macro")
    b.uses_lq=(tr.op_class == MEMBLOCK_OP_CLASS_V_LOAD);
    b.uses_sq=!b.uses_lq;
    b.need_alloc=b.uses_lq ? 2'b01 : 2'b10;
    b.num_ls_elem=memblock_num_ls_elem_t'(tr.vec_table.layout.data_uop_numLsElem);
    return b;
endfunction

// 抽象职责：只预检当前成员的 F 个 key、容量和已有归属，不预占整宏资源。
function bit can_allocate_vector_member(input memblock_uid_t uid, input int unsigned idx,
                                        input bit already_launched=0);
    main_control_transaction tr;
    memblock_op_behavior_t b;
    memblock_lq_key_t lk;
    memblock_sq_key_t sk;
    memblock_lq_map_key_t lm;
    memblock_sq_map_key_t sm;
    tr=data.get_main_transaction(uid); b=derive_vector_behavior(tr);
    if (idx >= tr.vec_table.layout.data_uop_num || b.num_ls_elem == 0 ||
        (b.uses_lq && b.num_ls_elem > MEMBLOCK_LQ_SIZE) ||
        (b.uses_sq && b.num_ls_elem > MEMBLOCK_SQ_SIZE))
        `uvm_fatal("VEC_LSQ", "single vector member exceeds physical capacity or shape")
    if (data.get_status(uid).active) begin
        // driver 已回报 launch 的事实必须入账，不能因随后到达的 redirect 再拒绝登记。
        // 发送前的候选预检仍必须遵守执行门控，sample 后路由另行复核。
        if (!already_launched && !data.vector_runtime_is_live(uid)) return 0;
        if (idx != data.vec_runtime_table[uid].enqueued_count ||
            data.vec_runtime_table[uid].uop[idx].allocation_valid) return 0;
    end else if (idx != 0) return 0;
    if (!can_allocate(b)) return 0;
    for (int unsigned i=0;i<b.num_ls_elem;i++) begin
        if (b.uses_lq) begin
            lk=advance_lq_key(lq_enq_ptr,i); lm=rob_order_util::lq_to_map_key(lk);
            if (data.redirect_deleted_lq_owner_by_key.exists(lm)) return 0;
            if (data.uid_by_lq.exists(lm) || data.vec_range_owner_by_lq.exists(lm))
                `uvm_fatal("VEC_LSQ", "LQ owner conflict before vector allocation")
        end else begin
            sk=advance_sq_key(sq_enq_ptr,i); sm=rob_order_util::sq_to_map_key(sk);
            if (data.redirect_deleted_sq_owner_by_key.exists(sm)) return 0;
            if (data.uid_by_sq.exists(sm) || data.vec_range_owner_by_sq.exists(sm))
                `uvm_fatal("VEC_LSQ", "SQ owner conflict before vector allocation")
        end
    end
    return 1;
endfunction

// 抽象职责：只在 driver 确认已 launch 后登记一次分配，扣实际 F，宏只激活一次。
// 不改静态主表索引，不置宏 ENQ，也不建立初始 issue item。
function void commit_vector_launch(input memblock_uid_t uid, input int unsigned idx,
                                   input memblock_lq_key_t expected_lq,
                                   input memblock_sq_key_t expected_sq,
                                   input longint unsigned target_sample=0);
    memblock_vector_runtime rt;
    memblock_op_behavior_t b;
    memblock_vec_entry_owner_t owner;
    if (!can_allocate_vector_member(uid,idx,1) || expected_lq != lq_enq_ptr || expected_sq != sq_enq_ptr)
        `uvm_fatal("VEC_LSQ", "vector launch allocation failed preflight or pointer drifted")
    b=derive_vector_behavior(data.get_main_transaction(uid));
    if (b.uses_sq &&
        data.vector_store_feedback_owner_by_sq.exists(rob_order_util::sq_to_map_key(expected_sq))) begin
        `uvm_fatal("VEC_LSQ", "vector launch would overwrite a live DATA feedback identity")
        return;
    end
    if (!data.get_status(uid).active && !data.activate_vector_uid(uid))
        `uvm_fatal("VEC_LSQ", "vector launch could not activate macro")
    rt=data.vec_runtime_table[uid];
    rt.uop[idx].allocation_valid=1;
    rt.uop[idx].allocation_target_sample=target_sample;
    rt.uop[idx].lq_start=expected_lq; rt.uop[idx].sq_start=expected_sq;
    if (memblock_sync_pkg::common_enabled)
        memblock_sync_pkg::common_emit($sformatf("ALLOC %s %0d %0d %0d %0d %0d %0d %0d",
            b.uses_lq ? "L" : "S", uid,rt.dynamic_epoch,idx,
            b.uses_lq ? expected_lq.flag : expected_sq.flag,
            b.uses_lq ? expected_lq.value : expected_sq.value,b.num_ls_elem,target_sample));
    owner.uid=uid; owner.dynamic_epoch=rt.dynamic_epoch; owner.vuopIdx=idx;
    owner.offset=0;
    if (b.uses_sq)
        data.vector_store_feedback_owner_by_sq[rob_order_util::sq_to_map_key(expected_sq)]=owner;
    for (int unsigned i=0;i<b.num_ls_elem;i++) begin
        owner.offset=i;
        if (b.uses_lq)
            data.vec_range_owner_by_lq[rob_order_util::lq_to_map_key(advance_lq_key(expected_lq,i))]=owner;
        else
            data.vec_range_owner_by_sq[rob_order_util::sq_to_map_key(advance_sq_key(expected_sq,i))]=owner;
    end
    if (b.uses_lq) begin
        lq_enq_ptr=advance_lq_key(lq_enq_ptr,b.num_ls_elem); lq_free_count-=b.num_ls_elem;
    end else begin
        sq_enq_ptr=advance_sq_key(sq_enq_ptr,b.num_ls_elem); sq_free_count-=b.num_ls_elem;
    end
endfunction

// 抽象职责：公共释放/恢复方已确认一个真实 entry 的归属后，去重更新成员并清 owner。
// 不移动 pointer/free count；调用方必须把真实 deq 或公共 aggregate cancel 统一结算一次。
// raw deq/cancel由公共handler联合预检及唯一结算，旧key保护由公共恢复窗口持有。
function void settle_vector_entry(input bit is_store, input memblock_lq_key_t lk,
                                  input memblock_sq_key_t sk);
    memblock_vec_entry_owner_t owner;
    memblock_vec_runtime_event_t ev;
    memblock_vec_update_result_e result;
    if (is_store) begin
        if (!data.vec_range_owner_by_sq.exists(rob_order_util::sq_to_map_key(sk)))
            `uvm_fatal("VEC_LSQ", "SQ settlement has no vector owner")
        owner=data.vec_range_owner_by_sq[rob_order_util::sq_to_map_key(sk)];
    end else begin
        if (!data.vec_range_owner_by_lq.exists(rob_order_util::lq_to_map_key(lk)))
            `uvm_fatal("VEC_LSQ", "LQ settlement has no vector owner")
        owner=data.vec_range_owner_by_lq[rob_order_util::lq_to_map_key(lk)];
    end
    if (!data.vec_runtime_table.exists(owner.uid) ||
        data.vec_runtime_table[owner.uid].dynamic_epoch != owner.dynamic_epoch ||
        !data.vec_runtime_table[owner.uid].uop[owner.vuopIdx].allocation_sampled)
        `uvm_fatal("VEC_LSQ", "resource settlement requires matching sampled allocation")
    ev='{default:'0}; ev.kind=MEMBLOCK_VEC_RELEASE; ev.uid=owner.uid;
    ev.dynamic_epoch=owner.dynamic_epoch; ev.vuopIdx=owner.vuopIdx; ev.offset=owner.offset; ev.count=1;
    result=data.apply_vector_runtime_event(ev);
    if (result != MEMBLOCK_VEC_APPLIED)
        `uvm_fatal("VEC_LSQ", "vector resource settlement did not apply exactly once")
    if (is_store) data.vec_range_owner_by_sq.delete(rob_order_util::sq_to_map_key(sk));
    else data.vec_range_owner_by_lq.delete(rob_order_util::lq_to_map_key(lk));
endfunction
