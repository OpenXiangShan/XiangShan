`ifndef TC_VECTOR_ISSUE_REFILL__SV
`define TC_VECTOR_ISSUE_REFILL__SV
// 抽象职责：在真实DUT生命周期回归旁被动观察两路入口，验收背压保持及独立补充。
// 不force ready、不伪造fire/WB/deq，仍由父类正式建表、发射、反馈和收尾。
class tc_vector_issue_refill extends tc_vector_lifecycle;
    `uvm_component_utils(tc_vector_issue_refill)
    virtual vecissue_agent_agent_interface vif;
    common_data_transaction data;
    // 中文注释：仅专项checker使用，按物理入口采样保存前一拍身份和全部payload。
    // 连续阻塞区间累计另一入口的真实接收，至少两次才算覆盖独立补充。
    bit prev_blocked[2];
    logic [1023:0] prev_payload[2];
    memblock_uid_t prev_uid[2];
    int unsigned prev_epoch[2], hold_fires[2], refill_windows[2], hold_samples[2];
    function new(string name="tc_vector_issue_refill",uvm_component parent=null);
        super.new(name,parent);
    endfunction
    function logic [1023:0] sample_payload(input int unsigned lane);
            if (lane==0) return {
                vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_flowNum,
                vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_isVecPartReplay,
                vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_src_0,
                vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_src_1,
                vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_src_2,
                vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_src_3,
                vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_src_4,
                vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_ftqOffset,
                vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_ftqPtr_flag,
                vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_ftqPtr_value,
                vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_fuOpType,
                vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_fuType,
                vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_lqIdx_flag,
                vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_lqIdx_value,
                vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_pdest,
                vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_robIdx_flag,
                vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_robIdx_value,
                vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_sqIdx_flag,
                vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_sqIdx_value,
                vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_v0Wen,
                vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vecWen,
                vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vlWen,
                vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_isVleff,
                vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_lastUop,
                vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_nf,
                vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_veew,
                vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vlmul,
                vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vm,
                vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vma,
                vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vmask,
                vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vsew,
                vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vstart,
                vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vta,
                vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vuopIdx,
                vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_vecReplayMask,
                vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_vecReplayMbIdx};
            else if (lane==1) return {
                vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_flowNum,
                vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_isVecPartReplay,
                vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_src_0,
                vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_src_1,
                vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_src_2,
                vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_src_3,
                vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_src_4,
                vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_ftqOffset,
                vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_ftqPtr_flag,
                vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_ftqPtr_value,
                vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_fuOpType,
                vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_lqIdx_flag,
                vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_lqIdx_value,
                vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_pdest,
                vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_robIdx_flag,
                vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_robIdx_value,
                vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_sqIdx_flag,
                vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_sqIdx_value,
                vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_v0Wen,
                vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vecWen,
                vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vlWen,
                vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_isVleff,
                vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_lastUop,
                vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_nf,
                vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_veew,
                vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vlmul,
                vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vm,
                vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vma,
                vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vmask,
                vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vsew,
                vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vstart,
                vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vta,
                vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vuopIdx,
                vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_vecReplayMask,
                vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_vecReplayMbIdx};
        return '0;
    endfunction
    function bit sampled_valid(input int unsigned lane);
        return lane==0 ? vif.mon_cb.io_ooo_to_mem_issueVldu_0_valid === 1'b1 :
                         vif.mon_cb.io_ooo_to_mem_issueVldu_1_valid === 1'b1;
    endfunction
    function bit sampled_ready(input int unsigned lane);
        return lane==0 ? vif.mon_cb.io_ooo_to_mem_issueVldu_0_ready === 1'b1 :
                         vif.mon_cb.io_ooo_to_mem_issueVldu_1_ready === 1'b1;
    endfunction
    function bit sampled_tail(input int unsigned lane);
        return lane==0 ? (vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_isVleff &&
                         vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vlWen &&
                         vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_lastUop) :
                        (vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_isVleff &&
                         vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vlWen &&
                         vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_lastUop);
    endfunction
    function bit previous_canceled(input int unsigned lane);
        if (!data.vec_runtime_table.exists(prev_uid[lane]) ||
            data.vec_runtime_table[prev_uid[lane]].dynamic_epoch!=prev_epoch[lane] ||
            !data.vector_runtime_is_live(prev_uid[lane])) return 1;
        return data.active_redirect.valid && rob_order_util::vector_need_flush(
            data.vec_runtime_table[prev_uid[lane]].rob_key,data.active_redirect);
    endfunction
    task observe_inputs();
        forever begin
            @vif.mon_cb;
            if (vif.rst_n !== 1'b1 || !data.main_table_ready) continue;
            for (int unsigned lane=0;lane<2;lane++) begin
                logic [1023:0] payload;
                bit continuing;
                memblock_rob_key_t rob;
                memblock_rob_map_key_t key;
                payload=sample_payload(lane);
                continuing=prev_blocked[lane] && !previous_canceled(lane);
                if (continuing) begin
                    if (!sampled_valid(lane) || payload !== prev_payload[lane])
                        `uvm_fatal("VEC_REFILL_HOLD",$sformatf("pending lane %0d changed before reception/cancel",lane))
                    hold_samples[lane]++;
                end else hold_fires[lane]=0;
                if (continuing && sampled_valid(lane) && !sampled_ready(lane) &&
                    sampled_valid(1-lane) && (sampled_ready(1-lane) || sampled_tail(1-lane))) begin
                    hold_fires[lane]++;
                    if (hold_fires[lane]==2) begin
                        refill_windows[lane]++;
                        `uvm_info("VEC_REFILL_COVER",$sformatf("held_lane=%0d fast_lane=%0d accepted at least twice while held payload stayed unchanged",lane,1-lane),UVM_LOW)
                    end
                end
                prev_blocked[lane]=sampled_valid(lane) && !sampled_ready(lane) && !sampled_tail(lane);
                prev_payload[lane]=payload;
                if (prev_blocked[lane]) begin
                    rob.flag=lane==0 ? vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_robIdx_flag :
                                       vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_robIdx_flag;
                    rob.value=lane==0 ? vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_robIdx_value :
                                        vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_robIdx_value;
                    key=rob_order_util::rob_to_map_key(rob);
                    if (!data.uid_by_active_rob.exists(key))
                        `uvm_fatal("VEC_REFILL_OWNER","pending physical request has no active ROB owner")
                    prev_uid[lane]=data.uid_by_active_rob[key];
                    prev_epoch[lane]=data.vec_runtime_table[prev_uid[lane]].dynamic_epoch;
                end
            end
        end
    endtask
    virtual task main_phase(uvm_phase phase);
        phase.raise_objection(this);
        data=common_data_transaction::get();
        if (!uvm_config_db#(virtual vecissue_agent_agent_interface)::get(null,"uvm_test_top.env.u_vecissue_agent_agent*","vif",vif))
            `uvm_fatal("VEC_REFILL_VIF","vector issue interface unavailable")
        fork : refill_check
            observe_inputs();
            super.main_phase(phase);
        join_any
        disable refill_check;
        if (refill_windows[0]+refill_windows[1]==0)
            `uvm_fatal("VEC_REFILL_COVER","no independent refill window observed; scenario has not covered the requested behavior")
        `uvm_info("VEC_REFILL_PASS",$sformatf("hold_samples=%0d/%0d refill_windows=%0d/%0d RM=NOT_RUN",
                  hold_samples[0],hold_samples[1],refill_windows[0],refill_windows[1]),UVM_LOW)
        phase.drop_objection(this);
    endtask
endclass
`endif
