`ifndef MEMBLOCK_VECTOR_PORT_SMOKE_VSEQ__SV
`define MEMBLOCK_VECTOR_PORT_SMOKE_VSEQ__SV
// 抽象职责：验证第三至六章的真实输入链路；由物理端口采样确认接收，
// 不人工构造ENQUEUE/ISSUE/WB，不伪造ROB完成或资源释放。
class memblock_vector_port_smoke_vseq extends virtual_base_sequence;
    `uvm_object_utils(memblock_vector_port_smoke_vseq)
    common_data_transaction data;
    // 专项只持有一条采样服务线程；派生服务复用同一adapter，避免重复消费source-offer。
    // prepare_execution启动，finish_execution在输入/响应验收完成后请求停止。
    dispatch_monitor_event_adapter adapter;
    bit admission_service_done;
    virtual vecissue_agent_agent_interface vec_vif;
    virtual lsqenq_agent_agent_interface enq_vif;
    // 中文注释：仅本次端口验收使用，键为{UID,uopIdx}；真实valid采样/握手时登记，
    // 不属于生产状态表。一个成员只能入队/接受一次，最终数量必须与静态D总和一致。
    bit enq_seen[bit [63:0]], fire_seen[bit [63:0]];
    int unsigned target_uops, enq_count, fire_count, lane_count[2];
    // 物理TAIL与replay观察独立于初始DATA计数，不能使用占位idx或再次增加target_uops。
    bit tail_input_seen[memblock_uid_t];
    int unsigned replay_fire_count;
    virtual function bit allows_replay_observation(); return 0; endfunction
    bit ports_done;
    function new(string name="memblock_vector_port_smoke_vseq"); super.new(name); endfunction

    // 抽象职责：从完整ROB key查询宏身份，不依赖发送器的fired_mask作观测依据。
    function memblock_uid_t owner(input memblock_rob_key_t rob);
        memblock_rob_map_key_t key;
        key=rob_order_util::rob_to_map_key(rob);
        if (!data.uid_by_active_rob.exists(key))
            `uvm_fatal("VEC_PORT",$sformatf("physical port has no active ROB owner rob=%0d/%0d",rob.flag,rob.value))
        return data.uid_by_active_rob[key];
    endfunction

    // 抽象职责：检查LSQ slot0的实际采样，记录单成员入队事实的外部观测。
    function void sample_enqueue();
        memblock_rob_key_t rob;
        memblock_uid_t uid;
        main_control_transaction tr;
        int unsigned idx;
        bit [63:0] key;
        if (enq_vif.mon_cb.io_ooo_to_mem_enqLsq_req_0_valid !== 1'b1) return;
        rob.flag=enq_vif.mon_cb.io_ooo_to_mem_enqLsq_req_0_bits_robIdx_flag;
        rob.value=enq_vif.mon_cb.io_ooo_to_mem_enqLsq_req_0_bits_robIdx_value;
        uid=owner(rob); tr=data.get_main_transaction(uid);
        idx=enq_vif.mon_cb.io_ooo_to_mem_enqLsq_req_0_bits_uopIdx; key={uid,idx};
        if (idx>=tr.vec_table.layout.data_uop_num || enq_seen.exists(key) ||
            enq_vif.mon_cb.io_ooo_to_mem_enqLsq_req_0_bits_numLsElem !==
                memblock_num_ls_elem_t'(tr.vec_table.layout.data_uop_numLsElem) ||
            enq_vif.mon_cb.io_ooo_to_mem_enqLsq_req_0_bits_fuOpType !== tr.fuOpType ||
            enq_vif.mon_cb.io_ooo_to_mem_enqLsq_needAlloc_0 !==
                (tr.op_class==MEMBLOCK_OP_CLASS_V_LOAD ? 2'b01 : 2'b10))
            `uvm_fatal("VEC_PORT","LSQ input duplicate or inconsistent with static macro")
        enq_seen[key]=1; enq_count++;
        `uvm_info("VEC_PORT_ENQ",$sformatf("uid=%0d rob=%0d/%0d uop=%0d F=%0d",
                  uid,rob.flag,rob.value,idx,tr.vec_table.layout.data_uop_numLsElem),UVM_LOW)
    endfunction

    // 抽象职责：观察lane0实际valid及全部bits，并按真实ready记录接收。
    function void sample_lane_0();
        memblock_rob_key_t rob;
        memblock_uid_t uid;
        main_control_transaction tr;
        memblock_vector_runtime rt;
        vecissue_agent_agent_xaction expected;
        int unsigned idx;
        bit [63:0] key;
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_valid !== 1'b1) return;
        rob.flag=vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_robIdx_flag;
        rob.value=vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_robIdx_value;
        uid=owner(rob); tr=data.get_main_transaction(uid); rt=data.vec_runtime_table[uid];
        if(vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vlWen &&
           vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_isVleff) begin
            if(!supports_fof() || !rt.is_fof || tail_input_seen.exists(uid) ||
               !vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_lastUop ||
               vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vecWen ||
               vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_v0Wen ||
               vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_flowNum!=0 ||
               vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_pdest!=8'(1+((uid%16)*8+rt.data_uop_num)%128) ||
               vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_src_4!=tr.vec_table.src_vl_payload())
                `uvm_fatal("VEC_PORT_TAIL","TAIL role/payload invalid or valid held for more than one sample")
            tail_input_seen[uid]=1;
            `uvm_info("VEC_PORT_TAIL",$sformatf("uid=%0d lane=0 sampled once independently of split ready",uid),UVM_LOW)
            return;
        end
        idx=vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vuopIdx; key={uid,idx};
        if (idx>=rt.data_uop_num || !enq_seen.exists(key) || (fire_seen.exists(key) && !(allows_replay_observation() &&
             rt.uop[idx].feedback_snapshot.valid && !rt.uop[idx].feedback_snapshot.hit &&
             rt.uop[idx].feedback_snapshot.is_vec_part_replay)))
            `uvm_fatal("VEC_PORT","vector valid has invalid, not-enqueued or already-accepted member")
        expected=vecissue_agent_agent_xaction::type_id::create("expected_port_payload_0");
        memblock_vector_issue_payload::clear(expected);
        memblock_vector_issue_payload::build(expected,tr,rt,idx,0);
        if(fire_seen.exists(key) && allows_replay_observation()) begin
            expected.io_ooo_to_mem_issueVldu_0_bits_isVecPartReplay=1;
            expected.io_ooo_to_mem_issueVldu_0_bits_vecReplayMask=rt.uop[idx].feedback_snapshot.vec_replay_mask;
            expected.io_ooo_to_mem_issueVldu_0_bits_vecReplayMbIdx=rt.uop[idx].feedback_snapshot.vec_replay_mb_idx;
            if(!rt.uop[idx].send_lane_valid || rt.uop[idx].send_lane!=0)
                `uvm_fatal("VEC_PORT_REPLAY","replay changed original lane")
        end
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_flowNum !== expected.io_ooo_to_mem_issueVldu_0_bits_flowNum)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane0: io_ooo_to_mem_issueVldu_0_bits_flowNum differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_isVecPartReplay !== expected.io_ooo_to_mem_issueVldu_0_bits_isVecPartReplay)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane0: io_ooo_to_mem_issueVldu_0_bits_isVecPartReplay differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_src_0 !== expected.io_ooo_to_mem_issueVldu_0_bits_src_0)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane0: io_ooo_to_mem_issueVldu_0_bits_src_0 differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_src_1 !== expected.io_ooo_to_mem_issueVldu_0_bits_src_1)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane0: io_ooo_to_mem_issueVldu_0_bits_src_1 differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_src_2 !== expected.io_ooo_to_mem_issueVldu_0_bits_src_2)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane0: io_ooo_to_mem_issueVldu_0_bits_src_2 differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_src_3 !== expected.io_ooo_to_mem_issueVldu_0_bits_src_3)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane0: io_ooo_to_mem_issueVldu_0_bits_src_3 differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_src_4 !== expected.io_ooo_to_mem_issueVldu_0_bits_src_4)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane0: io_ooo_to_mem_issueVldu_0_bits_src_4 differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_ftqOffset !== expected.io_ooo_to_mem_issueVldu_0_bits_uop_ftqOffset)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane0: io_ooo_to_mem_issueVldu_0_bits_uop_ftqOffset differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_ftqPtr_flag !== expected.io_ooo_to_mem_issueVldu_0_bits_uop_ftqPtr_flag)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane0: io_ooo_to_mem_issueVldu_0_bits_uop_ftqPtr_flag differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_ftqPtr_value !== expected.io_ooo_to_mem_issueVldu_0_bits_uop_ftqPtr_value)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane0: io_ooo_to_mem_issueVldu_0_bits_uop_ftqPtr_value differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_fuOpType !== expected.io_ooo_to_mem_issueVldu_0_bits_uop_fuOpType)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane0: io_ooo_to_mem_issueVldu_0_bits_uop_fuOpType differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_fuType !== expected.io_ooo_to_mem_issueVldu_0_bits_uop_fuType)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane0: io_ooo_to_mem_issueVldu_0_bits_uop_fuType differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_lqIdx_flag !== expected.io_ooo_to_mem_issueVldu_0_bits_uop_lqIdx_flag)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane0: io_ooo_to_mem_issueVldu_0_bits_uop_lqIdx_flag differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_lqIdx_value !== expected.io_ooo_to_mem_issueVldu_0_bits_uop_lqIdx_value)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane0: io_ooo_to_mem_issueVldu_0_bits_uop_lqIdx_value differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_pdest !== expected.io_ooo_to_mem_issueVldu_0_bits_uop_pdest)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane0: io_ooo_to_mem_issueVldu_0_bits_uop_pdest differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_robIdx_flag !== expected.io_ooo_to_mem_issueVldu_0_bits_uop_robIdx_flag)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane0: io_ooo_to_mem_issueVldu_0_bits_uop_robIdx_flag differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_robIdx_value !== expected.io_ooo_to_mem_issueVldu_0_bits_uop_robIdx_value)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane0: io_ooo_to_mem_issueVldu_0_bits_uop_robIdx_value differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_sqIdx_flag !== expected.io_ooo_to_mem_issueVldu_0_bits_uop_sqIdx_flag)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane0: io_ooo_to_mem_issueVldu_0_bits_uop_sqIdx_flag differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_sqIdx_value !== expected.io_ooo_to_mem_issueVldu_0_bits_uop_sqIdx_value)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane0: io_ooo_to_mem_issueVldu_0_bits_uop_sqIdx_value differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_v0Wen !== expected.io_ooo_to_mem_issueVldu_0_bits_uop_v0Wen)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane0: io_ooo_to_mem_issueVldu_0_bits_uop_v0Wen differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vecWen !== expected.io_ooo_to_mem_issueVldu_0_bits_uop_vecWen)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane0: io_ooo_to_mem_issueVldu_0_bits_uop_vecWen differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vlWen !== expected.io_ooo_to_mem_issueVldu_0_bits_uop_vlWen)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane0: io_ooo_to_mem_issueVldu_0_bits_uop_vlWen differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_isVleff !== expected.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_isVleff)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane0: io_ooo_to_mem_issueVldu_0_bits_uop_vpu_isVleff differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_lastUop !== expected.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_lastUop)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane0: io_ooo_to_mem_issueVldu_0_bits_uop_vpu_lastUop differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_nf !== expected.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_nf)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane0: io_ooo_to_mem_issueVldu_0_bits_uop_vpu_nf differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_veew !== expected.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_veew)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane0: io_ooo_to_mem_issueVldu_0_bits_uop_vpu_veew differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vlmul !== expected.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vlmul)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane0: io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vlmul differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vm !== expected.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vm)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane0: io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vm differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vma !== expected.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vma)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane0: io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vma differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vmask !== expected.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vmask)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane0: io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vmask differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vsew !== expected.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vsew)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane0: io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vsew differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vstart !== expected.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vstart)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane0: io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vstart differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vta !== expected.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vta)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane0: io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vta differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vuopIdx !== expected.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vuopIdx)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane0: io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vuopIdx differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_vecReplayMask !== expected.io_ooo_to_mem_issueVldu_0_bits_vecReplayMask)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane0: io_ooo_to_mem_issueVldu_0_bits_vecReplayMask differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_vecReplayMbIdx !== expected.io_ooo_to_mem_issueVldu_0_bits_vecReplayMbIdx)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane0: io_ooo_to_mem_issueVldu_0_bits_vecReplayMbIdx differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_0_ready === 1'b1) begin
            if(fire_seen.exists(key)) replay_fire_count++;
            else begin fire_seen[key]=1; fire_count++; lane_count[0]++; end
            `uvm_info("VEC_PORT_FIRE",$sformatf("lane=0 uid=%0d rob=%0d/%0d uop=%0d F=%0d src0=0x%0h",
                      uid,rob.flag,rob.value,idx,rt.range_size,tr.src_0),UVM_LOW)
        end
    endfunction

    // 抽象职责：观察lane1实际valid及全部bits，并按真实ready记录接收。
    function void sample_lane_1();
        memblock_rob_key_t rob;
        memblock_uid_t uid;
        main_control_transaction tr;
        memblock_vector_runtime rt;
        vecissue_agent_agent_xaction expected;
        int unsigned idx;
        bit [63:0] key;
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_valid !== 1'b1) return;
        rob.flag=vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_robIdx_flag;
        rob.value=vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_robIdx_value;
        uid=owner(rob); tr=data.get_main_transaction(uid); rt=data.vec_runtime_table[uid];
        if(vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vlWen &&
           vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_isVleff) begin
            if(!supports_fof() || !rt.is_fof || tail_input_seen.exists(uid) ||
               !vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_lastUop ||
               vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vecWen ||
               vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_v0Wen ||
               vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_flowNum!=0 ||
               vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_pdest!=8'(1+((uid%16)*8+rt.data_uop_num)%128) ||
               vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_src_4!=tr.vec_table.src_vl_payload())
                `uvm_fatal("VEC_PORT_TAIL","TAIL role/payload invalid or valid held for more than one sample")
            tail_input_seen[uid]=1;
            `uvm_info("VEC_PORT_TAIL",$sformatf("uid=%0d lane=1 sampled once independently of split ready",uid),UVM_LOW)
            return;
        end
        idx=vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vuopIdx; key={uid,idx};
        if (idx>=rt.data_uop_num || !enq_seen.exists(key) || (fire_seen.exists(key) && !(allows_replay_observation() &&
             rt.uop[idx].feedback_snapshot.valid && !rt.uop[idx].feedback_snapshot.hit &&
             rt.uop[idx].feedback_snapshot.is_vec_part_replay)))
            `uvm_fatal("VEC_PORT","vector valid has invalid, not-enqueued or already-accepted member")
        expected=vecissue_agent_agent_xaction::type_id::create("expected_port_payload_1");
        memblock_vector_issue_payload::clear(expected);
        memblock_vector_issue_payload::build(expected,tr,rt,idx,1);
        if(fire_seen.exists(key) && allows_replay_observation()) begin
            expected.io_ooo_to_mem_issueVldu_1_bits_isVecPartReplay=1;
            expected.io_ooo_to_mem_issueVldu_1_bits_vecReplayMask=rt.uop[idx].feedback_snapshot.vec_replay_mask;
            expected.io_ooo_to_mem_issueVldu_1_bits_vecReplayMbIdx=rt.uop[idx].feedback_snapshot.vec_replay_mb_idx;
            if(!rt.uop[idx].send_lane_valid || rt.uop[idx].send_lane!=1)
                `uvm_fatal("VEC_PORT_REPLAY","replay changed original lane")
        end
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_flowNum !== expected.io_ooo_to_mem_issueVldu_1_bits_flowNum)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane1: io_ooo_to_mem_issueVldu_1_bits_flowNum differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_isVecPartReplay !== expected.io_ooo_to_mem_issueVldu_1_bits_isVecPartReplay)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane1: io_ooo_to_mem_issueVldu_1_bits_isVecPartReplay differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_src_0 !== expected.io_ooo_to_mem_issueVldu_1_bits_src_0)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane1: io_ooo_to_mem_issueVldu_1_bits_src_0 differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_src_1 !== expected.io_ooo_to_mem_issueVldu_1_bits_src_1)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane1: io_ooo_to_mem_issueVldu_1_bits_src_1 differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_src_2 !== expected.io_ooo_to_mem_issueVldu_1_bits_src_2)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane1: io_ooo_to_mem_issueVldu_1_bits_src_2 differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_src_3 !== expected.io_ooo_to_mem_issueVldu_1_bits_src_3)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane1: io_ooo_to_mem_issueVldu_1_bits_src_3 differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_src_4 !== expected.io_ooo_to_mem_issueVldu_1_bits_src_4)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane1: io_ooo_to_mem_issueVldu_1_bits_src_4 differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_ftqOffset !== expected.io_ooo_to_mem_issueVldu_1_bits_uop_ftqOffset)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane1: io_ooo_to_mem_issueVldu_1_bits_uop_ftqOffset differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_ftqPtr_flag !== expected.io_ooo_to_mem_issueVldu_1_bits_uop_ftqPtr_flag)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane1: io_ooo_to_mem_issueVldu_1_bits_uop_ftqPtr_flag differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_ftqPtr_value !== expected.io_ooo_to_mem_issueVldu_1_bits_uop_ftqPtr_value)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane1: io_ooo_to_mem_issueVldu_1_bits_uop_ftqPtr_value differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_fuOpType !== expected.io_ooo_to_mem_issueVldu_1_bits_uop_fuOpType)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane1: io_ooo_to_mem_issueVldu_1_bits_uop_fuOpType differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_lqIdx_flag !== expected.io_ooo_to_mem_issueVldu_1_bits_uop_lqIdx_flag)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane1: io_ooo_to_mem_issueVldu_1_bits_uop_lqIdx_flag differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_lqIdx_value !== expected.io_ooo_to_mem_issueVldu_1_bits_uop_lqIdx_value)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane1: io_ooo_to_mem_issueVldu_1_bits_uop_lqIdx_value differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_pdest !== expected.io_ooo_to_mem_issueVldu_1_bits_uop_pdest)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane1: io_ooo_to_mem_issueVldu_1_bits_uop_pdest differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_robIdx_flag !== expected.io_ooo_to_mem_issueVldu_1_bits_uop_robIdx_flag)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane1: io_ooo_to_mem_issueVldu_1_bits_uop_robIdx_flag differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_robIdx_value !== expected.io_ooo_to_mem_issueVldu_1_bits_uop_robIdx_value)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane1: io_ooo_to_mem_issueVldu_1_bits_uop_robIdx_value differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_sqIdx_flag !== expected.io_ooo_to_mem_issueVldu_1_bits_uop_sqIdx_flag)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane1: io_ooo_to_mem_issueVldu_1_bits_uop_sqIdx_flag differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_sqIdx_value !== expected.io_ooo_to_mem_issueVldu_1_bits_uop_sqIdx_value)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane1: io_ooo_to_mem_issueVldu_1_bits_uop_sqIdx_value differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_v0Wen !== expected.io_ooo_to_mem_issueVldu_1_bits_uop_v0Wen)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane1: io_ooo_to_mem_issueVldu_1_bits_uop_v0Wen differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vecWen !== expected.io_ooo_to_mem_issueVldu_1_bits_uop_vecWen)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane1: io_ooo_to_mem_issueVldu_1_bits_uop_vecWen differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vlWen !== expected.io_ooo_to_mem_issueVldu_1_bits_uop_vlWen)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane1: io_ooo_to_mem_issueVldu_1_bits_uop_vlWen differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_isVleff !== expected.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_isVleff)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane1: io_ooo_to_mem_issueVldu_1_bits_uop_vpu_isVleff differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_lastUop !== expected.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_lastUop)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane1: io_ooo_to_mem_issueVldu_1_bits_uop_vpu_lastUop differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_nf !== expected.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_nf)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane1: io_ooo_to_mem_issueVldu_1_bits_uop_vpu_nf differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_veew !== expected.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_veew)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane1: io_ooo_to_mem_issueVldu_1_bits_uop_vpu_veew differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vlmul !== expected.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vlmul)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane1: io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vlmul differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vm !== expected.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vm)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane1: io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vm differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vma !== expected.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vma)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane1: io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vma differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vmask !== expected.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vmask)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane1: io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vmask differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vsew !== expected.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vsew)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane1: io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vsew differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vstart !== expected.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vstart)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane1: io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vstart differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vta !== expected.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vta)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane1: io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vta differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vuopIdx !== expected.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vuopIdx)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane1: io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vuopIdx differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_vecReplayMask !== expected.io_ooo_to_mem_issueVldu_1_bits_vecReplayMask)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane1: io_ooo_to_mem_issueVldu_1_bits_vecReplayMask differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_vecReplayMbIdx !== expected.io_ooo_to_mem_issueVldu_1_bits_vecReplayMbIdx)
            `uvm_fatal("VEC_PORT_PAYLOAD","lane1: io_ooo_to_mem_issueVldu_1_bits_vecReplayMbIdx differs from static/allocation payload")
        if (vec_vif.mon_cb.io_ooo_to_mem_issueVldu_1_ready === 1'b1) begin
            if(fire_seen.exists(key)) replay_fire_count++;
            else begin fire_seen[key]=1; fire_count++; lane_count[1]++; end
            `uvm_info("VEC_PORT_FIRE",$sformatf("lane=1 uid=%0d rob=%0d/%0d uop=%0d F=%0d src0=0x%0h",
                      uid,rob.flag,rob.value,idx,rt.range_size,tr.src_0),UVM_LOW)
        end
    endfunction

    // 抽象职责：独立采样真实端口，全部目标被接收后结束本阶段；不以超时当作通过。
    task observe_ports();
        while (fire_count<target_uops) begin
            @(vec_vif.mon_cb);
            if (vec_vif.rst_n !== 1'b1 || !memblock_sync_pkg::reset_backend_done) continue;
            sample_enqueue(); sample_lane_0(); sample_lane_1();
        end
        ports_done=1;
    endtask

    // 中文注释：默认端口专项只推进真实采样/LSQ信用；第七章在相同输入路径增加responder。
    // 执行反馈专项可保留同一真实输入流程，只替换验收边界。
    virtual function bit supports_ordered_multi(); return 0; endfunction
    virtual function bit supports_fof(); return 0; endfunction
    virtual function void audit_accepted_member(input memblock_vector_runtime rt,input int unsigned idx);
        if(!rt.uop[idx].allocation_sampled || !rt.uop[idx].issue_accepted || rt.uop[idx].fire_count!=1)
            `uvm_fatal("VEC_PORT","real port observation disagrees with production runtime")
    endfunction
    virtual function void customize_generated_main(); endfunction
    virtual task service_execution_events(); endtask

    // 抽象职责：沿用正式主循环的真实采样顺序，为输入专项持续推进LSQ信用模型。
    // 默认不消费WB/反馈或执行ROB提交；派生专项通过hook扩展自己的验收阶段。
    task service_admission_samples();
        lsq_ctrl_model shadow;
        memblock_sync_pkg::dispatch_raw_cancel_snapshot_t snapshot;
        shadow=lsq_ctrl_model::get();
        while(!admission_service_done) begin
            @(negedge vec_vif.clk);
            memblock_sync_pkg::tick_dispatch_service_cycle();
            adapter.drain_csr_events();
            adapter.service_l2tlb_sfence_events();
            if(memblock_sync_pkg::reset_backend_done!==1'b1 ||
               memblock_sync_pkg::l2tlb_reset_active()) continue;
            adapter.drain_lsq_timing_sidebands();
            if(!data.get_latest_ctrl_sample_snapshot(snapshot)) continue;
            shadow.advance_driver_bound_admission_sample(snapshot,
                data.redirect_sampled_at(snapshot.sample_seq));
            service_execution_events();
            // 每拍只在派生事件处理之后对账一次，同时回收已过期的真实采样历史。
            adapter.service_lsq_timing_reconcile();
            if(data.is_global_stop_requested()) void'(memblock_sync_pkg::grant_l2tlb_final_release());
        end
    endtask

    virtual task prepare_execution();
        adapter=dispatch_monitor_event_adapter::type_id::create("vector_port_adapter");
        fork
            service_admission_samples();
        join_none
    endtask
    virtual task finish_issue_roles(); endtask
    virtual task finish_execution();
        admission_service_done=1;
    endtask
    virtual task body();
        memblock_dispatch_base_sequence builder;
        memblock_lsqenq_dispatch_base_sequence enq_seq;
        memblock_vector_issue_dispatch_base_sequence issue_seq;
        int unsigned lq_need, sq_need;
        seq_csr_common::init(); require_agent_sqr("LSQ",p_sequencer.lsqenq_sqr);
        require_agent_sqr("vector issue",p_sequencer.vecissue_sqr);
        if (!seq_csr_common::get_dispatch_issue_seq_en() || !seq_csr_common::get_lsqenq_seq_en())
            `uvm_fatal("VEC_PORT","port test requires real LSQ and vector issue workers enabled")
        if (!uvm_config_db#(virtual vecissue_agent_agent_interface)::get(null,
            "uvm_test_top.env.u_vecissue_agent_agent*","vif",vec_vif) ||
            !uvm_config_db#(virtual lsqenq_agent_agent_interface)::get(null,
            "uvm_test_top.env.u_lsqenq_agent_agent*","vif",enq_vif))
            `uvm_fatal("VEC_PORT","missing real DUT interface")
        builder=memblock_dispatch_base_sequence::type_id::create("vector_port_builder");
        builder.ensure_dispatch_runtime_helpers(); data=common_data_transaction::get();
        // 显式组合现有两阶段入口，不删除普通全流程的VEC_STATIC_ONLY保护。
        // 完整随机建表及静态split均调用生产函数；不手工填宏/uop或fake owner。
        builder.build_random_main_table(seq_csr_common::get_main_trans_num(),1);
        customize_generated_main();
        builder.init_status_for_main_table(1);
        foreach(data.main_table_by_uid[uid]) begin
            main_control_transaction tr;
            tr=data.get_main_transaction(uid);
            if (!lsq_ctrl_model::is_vector_main(tr) || (tr.vec_table.static_cfg.v_form==MEMBLOCK_VEC_FORM_FOF && !supports_fof()))
                `uvm_fatal("VEC_PORT_SCOPE","port smoke currently requires non-FOF vector macros")
            if (tr.vec_table.static_cfg.v_mode==MEMBLOCK_VEC_MODE_INDEXED_ORDERED &&
                tr.vec_table.layout.data_uop_num!=1 && !supports_ordered_multi())
                `uvm_fatal("VEC_PORT_SCOPE","ordered D>1 needs real WB adapter; use D=1 for ingress test")
            target_uops+=tr.vec_table.layout.data_uop_num;
            if (tr.op_class==MEMBLOCK_OP_CLASS_V_LOAD)
                lq_need+=tr.vec_table.layout.data_uop_num*tr.vec_table.layout.data_uop_numLsElem;
            else sq_need+=tr.vec_table.layout.data_uop_num*tr.vec_table.layout.data_uop_numLsElem;
            `uvm_info("VEC_PORT_BUILD",$sformatf("uid=%0d rob=%0d/%0d class=%0d form=%0d mode=%0d D=%0d F=%0d vl=%0d",
                uid,tr.robIdx_flag,tr.robIdx_value,tr.op_class,tr.vec_table.static_cfg.v_form,
                tr.vec_table.static_cfg.v_mode,tr.vec_table.layout.data_uop_num,
                tr.vec_table.layout.data_uop_numLsElem,tr.vec_table.static_cfg.vl),UVM_LOW)
        end
        // 该阶段不复用资源，必须一次容纳；禁止用假deq/commit制造容量。
        if (target_uops==0 || target_uops>4 || lq_need>`MEMBLOCK_DUT_LQ_SIZE || sq_need>`MEMBLOCK_DUT_SQ_SIZE)
            `uvm_fatal("VEC_PORT_SCOPE","keep ingress batch <=4 DATA and within physical LSQ capacity")
        data.check_main_table_complete();
        prepare_execution();
        enq_seq=memblock_lsqenq_dispatch_base_sequence::type_id::create("real_vector_enq");
        issue_seq=memblock_vector_issue_dispatch_base_sequence::type_id::create("real_vector_issue");
        fork
            enq_seq.start(p_sequencer.lsqenq_sqr);
            issue_seq.start(p_sequencer.vecissue_sqr);
            observe_ports();
        join_none
        wait(ports_done);
        // fire watcher在该sample内更新生产状态；这里在后续negedge审计，不注入事件。
        @(negedge vec_vif.clk);
        if (fire_count!=target_uops || enq_count!=target_uops || data.vector_driver_pending_mask!=0)
            `uvm_fatal("VEC_PORT","physical port counts or driver bookkeeping did not converge")
        foreach(data.vec_runtime_table[uid]) begin
            memblock_vector_runtime rt;
            rt=data.vec_runtime_table[uid];
            foreach(rt.uop[i]) audit_accepted_member(rt,i);
            if (data.get_status(uid).rob_commit || data.get_status(uid).terminal_done)
                `uvm_fatal("VEC_PORT","port-only test fabricated a commit/terminal result")
        end
        finish_issue_roles();
        enq_seq.kill(); issue_seq.kill();
        finish_execution();
        wait fork;
        `uvm_info("VEC_PORT_PASS",$sformatf("real DUT ingress passed: macros=%0d DATA=%0d lsq_samples=%0d fires=%0d lane0=%0d lane1=%0d; no WB/ROB/RM completion claimed",
            data.main_trans_num,target_uops,enq_count,fire_count,lane_count[0],lane_count[1]),UVM_LOW)
    endtask
endclass
`endif
