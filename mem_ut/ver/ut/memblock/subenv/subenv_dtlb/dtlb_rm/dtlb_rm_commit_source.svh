// 两组 DTLB 只向本地检查器发布预测。每个方向至多保留一圈带 flag 的 ROB 键。
// 不创建公共单例，不注册提交回调，也不调用缺失时会报 RM_READONLY_API 的查询。
class dtlb_rm_commit_source;
    typedef struct packed {
        dtlb_rm_owner_t owner;
        bit [49:0] va;
        bit [47:0] addr;
        bit [2:0] cmd, size;
        bit guest_fault;
    } prediction_t;
    local static prediction_t pending[bit [MEMBLOCK_ROB_VALUE_W+1:0]];

    static function void clear(input bit st);
        foreach (pending[k])
            if (k[MEMBLOCK_ROB_VALUE_W+1] == st) pending.delete(k);
    endfunction

    static function dtlb_rm_owner_t identity(input memblock_uid_t uid,
        input status_transaction status_v, input bit st);
        dtlb_rm_owner_t id;
        id.uid = uid;
        id.dynamic_epoch = status_v.dynamic_epoch;
        id.issue_epoch = st ? status_v.sta_issue_epoch : status_v.load_issue_epoch;
        id.replay_seq = status_v.replay_seq;
        id.reset_epoch = memblock_sync_pkg::get_l2tlb_current_reset_epoch();
        return id;
    endfunction

    // ROB 只在采样当拍解析，重发、复位或资源复用后不得重新给旧样本归属。
    static function bit lookup(input bit st, input rob_t rob, output dtlb_rm_owner_t id);
        common_data_transaction data;
        memblock_uid_t uid;
        main_control_transaction tr;
        status_transaction status_v;
        data = common_data_transaction::m_inst;
        id = '0;
        if ($isunknown(rob) || data == null || !data.main_table_ready ||
            !data.uid_by_active_rob.exists(rob)) return 0;
        uid = data.uid_by_active_rob[rob];
        if (!data.is_valid_uid(uid)) return 0;
        tr = data.main_table_by_uid[uid];
        status_v = data.status_by_uid[uid];
        if (tr == null || status_v == null || !status_v.active ||
            {status_v.robIdx_flag,status_v.robIdx_value} != rob) return 0;
        if (st ? tr.op_class != MEMBLOCK_OP_CLASS_STORE :
            !(tr.op_class inside {MEMBLOCK_OP_CLASS_INT_LOAD,MEMBLOCK_OP_CLASS_FP_LOAD})) return 0;
        id = identity(uid,status_v,st);
        return 1;
    endfunction

    static function void capture(input bit st, input dtlb_rm_owner_t id,
        input req_t r, input resp_t e, input logic eligible);
        dtlb_rm_owner_t live;
        prediction_t p;
        // 请求拍的 fire 记账可晚于 DTLB 采样，发射代次到返回拍才稳定。
        // 两拍必须属于同一动态事务和重放轮次，提交时再校验完整身份。
        if (!lookup(st,r.rob,live) || live.uid != id.uid ||
            live.dynamic_epoch != id.dynamic_epoch || live.reset_epoch != id.reset_epoch ||
            live.replay_seq != id.replay_seq) return;
        pending.delete({st,r.rob});
        if (eligible !== 1'b1 || $isunknown({r.va,e.pmp_addr,e.pmp_cmd,r.size})) return;
        p.owner = live;
        p.va = r.va;
        p.addr = e.pmp_addr;
        p.cmd = e.pmp_cmd;
        p.size = r.size;
        p.guest_fault = st ? e.gpf_st : e.gpf_ld;
        pending[{st,r.rob}] = p;
    endfunction

    // 只消费本地预测。PF/GPF 来自 DTLB 模型，终态和写回均不参与构造期望。
    // 用历史权限表计算假设物理访问，缺少上下文只返回本地证据状态。
    static function dtlb_rm_af_proof_t take(input common_data_transaction data,
        input dtlb_rm_owner_t id, input bit st, input rob_t rob,
        output bit [23:0] expected);
        main_control_transaction tr;
        pma_pmp_eval_t v;
        dtlb_rm_af_proof_t proof;
        prediction_t p;
        pma_pmp_cmd_e cmd;
        bit hlvx;
        bit [63:0] va;
        int unsigned bytes;
        proof = '0;
        expected = '0;
        if (!pending.exists({st,rob})) return proof;
        p = pending[{st,rob}];
        pending.delete({st,rob});
        proof.state = DTLB_ID_MISMATCH;
        if (p.owner != id) return proof;
        tr = data.main_table_by_uid[id.uid];
        hlvx = memblock_op_behavior_util::is_hlvx(tr.fuType,tr.fuOpType);
        va = memblock_op_behavior_util::is_guest_memory(tr.fuType,tr.fuOpType) ?
             tr.src_0 : tr.src_0 + main_control_transaction::sign_extend_imm12(tr.imm);
        bytes = 1 << tr.fuOpType[1:0];
        // 跨页访问允许第二段从下一页首字节开始。
        proof.state = DTLB_REQ_MISMATCH;
        if ((p.va != va[49:0] && !(int'(va[11:0])+bytes > 4096 &&
              p.va == {va[49:12]+38'd1,12'b0})) ||
            p.cmd != (st ? 3'd1 : hlvx ? 3'd7 : 3'd0) || (1 << p.size) != bytes)
            return proof;
        expected[st ? (p.guest_fault ? 23 : 15) : (p.guest_fault ? 21 : 13)] = 1;
        proof.addr = p.addr;
        if (!seq_csr_common::is_initialized() || !seq_csr_common::get_pma_pmp_model_en()) begin
            proof.state = DTLB_MODEL_OFF;
            return proof;
        end
        cmd = st ? PMA_PMP_CMD_WRITE : hlvx ? PMA_PMP_CMD_READ_EXEC : PMA_PMP_CMD_READ;
        proof.state = DTLB_NO_CONTEXT;
        if (!data.evaluate_pma_pmp_for_uid_epoch(id.uid,id.dynamic_epoch,1'b1,
                p.addr,bytes,cmd,v) || !v.valid || !v.translation_eligible) return proof;
        proof.valid = 1;
        proof.state = DTLB_PROOF_READY;
        proof.pma = st ? v.pma_st_fault : v.pma_ld_fault || (hlvx && v.pma_instr_fault);
        proof.pmp = st ? v.pmp_st_fault : v.pmp_ld_fault || (hlvx && v.pmp_instr_fault);
        proof.pma_index = v.pma_hit_index; proof.pmp_index = v.pmp_hit_index;
        proof.pma_gen = v.pma_generation; proof.pmp_gen = v.pmp_generation;
        return proof;
    endfunction
endclass
