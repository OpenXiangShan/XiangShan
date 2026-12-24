`ifndef MEMBLOCK_VECTOR_ISSUE_PAYLOAD__SV
`define MEMBLOCK_VECTOR_ISSUE_PAYLOAD__SV
// 抽象职责：由静态主表与成员分配快照组装两路payload，不随机、不计算参考结果。
class memblock_vector_issue_payload;
    static function void clear(input vecissue_agent_agent_xaction tr);
        tr.io_ooo_to_mem_issueVldu_0_bits_flowNum='0;
        tr.io_ooo_to_mem_issueVldu_0_bits_isVecPartReplay='0;
        tr.io_ooo_to_mem_issueVldu_0_bits_src_0='0;
        tr.io_ooo_to_mem_issueVldu_0_bits_src_1='0;
        tr.io_ooo_to_mem_issueVldu_0_bits_src_2='0;
        tr.io_ooo_to_mem_issueVldu_0_bits_src_3='0;
        tr.io_ooo_to_mem_issueVldu_0_bits_src_4='0;
        tr.io_ooo_to_mem_issueVldu_0_bits_uop_ftqOffset='0;
        tr.io_ooo_to_mem_issueVldu_0_bits_uop_ftqPtr_flag='0;
        tr.io_ooo_to_mem_issueVldu_0_bits_uop_ftqPtr_value='0;
        tr.io_ooo_to_mem_issueVldu_0_bits_uop_fuOpType='0;
        tr.io_ooo_to_mem_issueVldu_0_bits_uop_fuType='0;
        tr.io_ooo_to_mem_issueVldu_0_bits_uop_lqIdx_flag='0;
        tr.io_ooo_to_mem_issueVldu_0_bits_uop_lqIdx_value='0;
        tr.io_ooo_to_mem_issueVldu_0_bits_uop_pdest='0;
        tr.io_ooo_to_mem_issueVldu_0_bits_uop_robIdx_flag='0;
        tr.io_ooo_to_mem_issueVldu_0_bits_uop_robIdx_value='0;
        tr.io_ooo_to_mem_issueVldu_0_bits_uop_sqIdx_flag='0;
        tr.io_ooo_to_mem_issueVldu_0_bits_uop_sqIdx_value='0;
        tr.io_ooo_to_mem_issueVldu_0_bits_uop_v0Wen='0;
        tr.io_ooo_to_mem_issueVldu_0_bits_uop_vecWen='0;
        tr.io_ooo_to_mem_issueVldu_0_bits_uop_vlWen='0;
        tr.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_isVleff='0;
        tr.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_lastUop='0;
        tr.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_nf='0;
        tr.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_veew='0;
        tr.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vlmul='0;
        tr.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vm='0;
        tr.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vma='0;
        tr.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vmask='0;
        tr.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vsew='0;
        tr.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vstart='0;
        tr.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vta='0;
        tr.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vuopIdx='0;
        tr.io_ooo_to_mem_issueVldu_0_bits_vecReplayMask='0;
        tr.io_ooo_to_mem_issueVldu_0_bits_vecReplayMbIdx='0;
        tr.io_ooo_to_mem_issueVldu_0_valid='0;
        tr.io_ooo_to_mem_issueVldu_1_bits_flowNum='0;
        tr.io_ooo_to_mem_issueVldu_1_bits_isVecPartReplay='0;
        tr.io_ooo_to_mem_issueVldu_1_bits_src_0='0;
        tr.io_ooo_to_mem_issueVldu_1_bits_src_1='0;
        tr.io_ooo_to_mem_issueVldu_1_bits_src_2='0;
        tr.io_ooo_to_mem_issueVldu_1_bits_src_3='0;
        tr.io_ooo_to_mem_issueVldu_1_bits_src_4='0;
        tr.io_ooo_to_mem_issueVldu_1_bits_uop_ftqOffset='0;
        tr.io_ooo_to_mem_issueVldu_1_bits_uop_ftqPtr_flag='0;
        tr.io_ooo_to_mem_issueVldu_1_bits_uop_ftqPtr_value='0;
        tr.io_ooo_to_mem_issueVldu_1_bits_uop_fuOpType='0;
        tr.io_ooo_to_mem_issueVldu_1_bits_uop_lqIdx_flag='0;
        tr.io_ooo_to_mem_issueVldu_1_bits_uop_lqIdx_value='0;
        tr.io_ooo_to_mem_issueVldu_1_bits_uop_pdest='0;
        tr.io_ooo_to_mem_issueVldu_1_bits_uop_robIdx_flag='0;
        tr.io_ooo_to_mem_issueVldu_1_bits_uop_robIdx_value='0;
        tr.io_ooo_to_mem_issueVldu_1_bits_uop_sqIdx_flag='0;
        tr.io_ooo_to_mem_issueVldu_1_bits_uop_sqIdx_value='0;
        tr.io_ooo_to_mem_issueVldu_1_bits_uop_v0Wen='0;
        tr.io_ooo_to_mem_issueVldu_1_bits_uop_vecWen='0;
        tr.io_ooo_to_mem_issueVldu_1_bits_uop_vlWen='0;
        tr.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_isVleff='0;
        tr.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_lastUop='0;
        tr.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_nf='0;
        tr.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_veew='0;
        tr.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vlmul='0;
        tr.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vm='0;
        tr.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vma='0;
        tr.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vmask='0;
        tr.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vsew='0;
        tr.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vstart='0;
        tr.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vta='0;
        tr.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vuopIdx='0;
        tr.io_ooo_to_mem_issueVldu_1_bits_vecReplayMask='0;
        tr.io_ooo_to_mem_issueVldu_1_bits_vecReplayMbIdx='0;
        tr.io_ooo_to_mem_issueVldu_1_valid='0;
        tr.pre_pkt_gap=0; tr.post_pkt_gap=0;
        tr.memblock_dispatch_fired_mask=0; tr.memblock_dispatch_canceled_mask=0;
        tr.memblock_dispatch_yielded_mask=0;
        tr.memblock_dispatch_cancel_request=0;
        foreach(tr.memblock_dispatch_fire_sample[i]) tr.memblock_dispatch_fire_sample[i]=0;
    endfunction

    // tail=1只准备独立TAIL字段；真实FOF驱动在第八章时序核实前保持禁用。
    static function void build(input vecissue_agent_agent_xaction tr,
        input main_control_transaction main_tr, input memblock_vector_runtime rt,
        input int unsigned idx, lane, input bit tail=0);
        memblock_vec_static_cfg_t cfg;
        memblock_vec_uop_t u;
        memblock_vec_uop_runtime_t state;
        bit [127:0] src1;
        cfg=main_tr.vec_table.static_cfg;
        if (lane>=2 || (!tail && idx>=rt.data_uop_num) || (tail && !rt.is_fof))
            `uvm_fatal("VEC_PAYLOAD", "invalid DATA/TAIL identity or lane")
        u='0; state='{default:'0}; src1=0;
        if (!tail) begin
            u=main_tr.vec_table.uop[idx]; state=rt.uop[idx];
            if (cfg.v_mode == MEMBLOCK_VEC_MODE_STRIDED) src1={64'b0,64'(cfg.stride)};
            else if (cfg.v_mode inside {MEMBLOCK_VEC_MODE_INDEXED_UNORDERED,MEMBLOCK_VEC_MODE_INDEXED_ORDERED})
                src1=u.indexedSrc1;
        end else begin
            u.isVleff=1; u.lastUop=1; u.vlWen=1;
            u.pdest=8'(1+((main_tr.uid%16)*8+rt.data_uop_num)%128);
        end
        if (lane==0) begin
            tr.io_ooo_to_mem_issueVldu_0_bits_flowNum=5'(tail ? 0 : rt.range_size);
            tr.io_ooo_to_mem_issueVldu_0_bits_isVecPartReplay=!tail && state.replay_pending;
            tr.io_ooo_to_mem_issueVldu_0_bits_src_0={64'b0,main_tr.src_0};
            tr.io_ooo_to_mem_issueVldu_0_bits_src_1=src1;
            tr.io_ooo_to_mem_issueVldu_0_bits_src_2=tail ? 128'b0 : u.src2;
            tr.io_ooo_to_mem_issueVldu_0_bits_src_3=tail ? 128'b0 : cfg.src_mask;
            tr.io_ooo_to_mem_issueVldu_0_bits_src_4=main_tr.vec_table.src_vl_payload();
            tr.io_ooo_to_mem_issueVldu_0_bits_uop_ftqOffset='0;
            tr.io_ooo_to_mem_issueVldu_0_bits_uop_ftqPtr_flag='0;
            tr.io_ooo_to_mem_issueVldu_0_bits_uop_ftqPtr_value='0;
            tr.io_ooo_to_mem_issueVldu_0_bits_uop_fuOpType=main_tr.fuOpType;
            tr.io_ooo_to_mem_issueVldu_0_bits_uop_fuType=`MEMBLOCK_DUT_FUTYPE_W'(main_tr.fuType);
            tr.io_ooo_to_mem_issueVldu_0_bits_uop_lqIdx_flag=state.lq_start.flag;
            tr.io_ooo_to_mem_issueVldu_0_bits_uop_lqIdx_value=state.lq_start.value;
            tr.io_ooo_to_mem_issueVldu_0_bits_uop_pdest=u.pdest;
            tr.io_ooo_to_mem_issueVldu_0_bits_uop_robIdx_flag=rt.rob_key.flag;
            tr.io_ooo_to_mem_issueVldu_0_bits_uop_robIdx_value=rt.rob_key.value;
            tr.io_ooo_to_mem_issueVldu_0_bits_uop_sqIdx_flag=state.sq_start.flag;
            tr.io_ooo_to_mem_issueVldu_0_bits_uop_sqIdx_value=state.sq_start.value;
            tr.io_ooo_to_mem_issueVldu_0_bits_uop_v0Wen=u.v0Wen;
            tr.io_ooo_to_mem_issueVldu_0_bits_uop_vecWen=u.vecWen;
            tr.io_ooo_to_mem_issueVldu_0_bits_uop_vlWen=u.vlWen;
            tr.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_isVleff=u.isVleff;
            tr.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_lastUop=u.lastUop;
            tr.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_nf=cfg.nf;
            tr.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_veew=cfg.veew;
            tr.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vlmul=cfg.vlmul;
            tr.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vm=cfg.vm;
            tr.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vma=cfg.vma;
            tr.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vmask='0;
            tr.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vsew=cfg.vsew;
            tr.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vstart=cfg.vstart;
            tr.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vta=cfg.vta;
            tr.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vuopIdx=u.vuopIdx;
            tr.io_ooo_to_mem_issueVldu_0_bits_vecReplayMask=state.replay_mask;
            tr.io_ooo_to_mem_issueVldu_0_bits_vecReplayMbIdx=4'(state.replay_mb_idx);
            tr.io_ooo_to_mem_issueVldu_0_valid=1'b1;
        end
        if (lane==1) begin
            tr.io_ooo_to_mem_issueVldu_1_bits_flowNum=5'(tail ? 0 : rt.range_size);
            tr.io_ooo_to_mem_issueVldu_1_bits_isVecPartReplay=!tail && state.replay_pending;
            tr.io_ooo_to_mem_issueVldu_1_bits_src_0={64'b0,main_tr.src_0};
            tr.io_ooo_to_mem_issueVldu_1_bits_src_1=src1;
            tr.io_ooo_to_mem_issueVldu_1_bits_src_2=tail ? 128'b0 : u.src2;
            tr.io_ooo_to_mem_issueVldu_1_bits_src_3=tail ? 128'b0 : cfg.src_mask;
            tr.io_ooo_to_mem_issueVldu_1_bits_src_4=main_tr.vec_table.src_vl_payload();
            tr.io_ooo_to_mem_issueVldu_1_bits_uop_ftqOffset='0;
            tr.io_ooo_to_mem_issueVldu_1_bits_uop_ftqPtr_flag='0;
            tr.io_ooo_to_mem_issueVldu_1_bits_uop_ftqPtr_value='0;
            tr.io_ooo_to_mem_issueVldu_1_bits_uop_fuOpType=main_tr.fuOpType;
            tr.io_ooo_to_mem_issueVldu_1_bits_uop_lqIdx_flag=state.lq_start.flag;
            tr.io_ooo_to_mem_issueVldu_1_bits_uop_lqIdx_value=state.lq_start.value;
            tr.io_ooo_to_mem_issueVldu_1_bits_uop_pdest=u.pdest;
            tr.io_ooo_to_mem_issueVldu_1_bits_uop_robIdx_flag=rt.rob_key.flag;
            tr.io_ooo_to_mem_issueVldu_1_bits_uop_robIdx_value=rt.rob_key.value;
            tr.io_ooo_to_mem_issueVldu_1_bits_uop_sqIdx_flag=state.sq_start.flag;
            tr.io_ooo_to_mem_issueVldu_1_bits_uop_sqIdx_value=state.sq_start.value;
            tr.io_ooo_to_mem_issueVldu_1_bits_uop_v0Wen=u.v0Wen;
            tr.io_ooo_to_mem_issueVldu_1_bits_uop_vecWen=u.vecWen;
            tr.io_ooo_to_mem_issueVldu_1_bits_uop_vlWen=u.vlWen;
            tr.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_isVleff=u.isVleff;
            tr.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_lastUop=u.lastUop;
            tr.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_nf=cfg.nf;
            tr.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_veew=cfg.veew;
            tr.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vlmul=cfg.vlmul;
            tr.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vm=cfg.vm;
            tr.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vma=cfg.vma;
            tr.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vmask='0;
            tr.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vsew=cfg.vsew;
            tr.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vstart=cfg.vstart;
            tr.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vta=cfg.vta;
            tr.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vuopIdx=u.vuopIdx;
            tr.io_ooo_to_mem_issueVldu_1_bits_vecReplayMask=state.replay_mask;
            tr.io_ooo_to_mem_issueVldu_1_bits_vecReplayMbIdx=4'(state.replay_mb_idx);
            tr.io_ooo_to_mem_issueVldu_1_valid=1'b1;
        end
    endfunction
endclass
`endif
