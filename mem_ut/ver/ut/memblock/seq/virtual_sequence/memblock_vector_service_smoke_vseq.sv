`ifndef MEMBLOCK_VECTOR_SERVICE_SMOKE_VSEQ__SV
`define MEMBLOCK_VECTOR_SERVICE_SMOKE_VSEQ__SV
// 抽象职责：复用真实建表/LSQ/issue端口专项，启动原翻译/内存服务并直接观测真实响应及WB。
// 本类默认只观察第七章服务与注错；派生第八章场景通过事件服务hook回填状态，不伪造ROB/deq。
class memblock_vector_service_smoke_vseq extends memblock_vector_port_smoke_vseq;
    `uvm_object_utils(memblock_vector_service_smoke_vseq)
    memblock_l2tlb_base_sequence tlb_seq;
    dcache_mem__access_base_sequence cache_seq;
    sbuffer_mem_access_base_sequence uncache_seq;
    memblock_mmu_sv39_csr_sequence csr_seq;
    virtual L2tlb_agent_agent_interface tlb_vif;
    virtual dcache_agent_agent_interface cache_vif;
    virtual io_mem_to_ooo_vec_wb_agent_agent_interface wb_vif;
    bit tlb_done, cache_done, uncache_done, csr_done, service_done;
    bit wb_seen[bit [63:0]];
    int unsigned wb_count, fault_count, req_count, resp_count, pf_count, af_count;
    // 独立TAIL观察不占DATA key，避免占位vuopIdx=0与DATA0相撞。
    bit tail_seen[memblock_uid_t];
    int unsigned tail_count;
    virtual function bit allows_store_execution(); return 0; endfunction
    // 中文注释：仅观察真实外侧D响应证据，不驱动错误或维护执行状态。
    int unsigned cache_req_count, cache_resp_count, denied_count, corrupt_count;
    function new(string name="memblock_vector_service_smoke_vseq"); super.new(name); endfunction

    virtual function void sample_wb(input bit valid, input memblock_rob_key_t rob,
        input int unsigned idx, input bit [23:0] exceptions,input bit tail_role=0);
        memblock_uid_t uid;
        bit [63:0] key;
        if (!valid) return;
        uid=owner(rob); key={uid,idx};
        if(tail_role) begin
            if(tail_seen.exists(uid) || !data.vec_runtime_table[uid].is_fof)
                `uvm_fatal("VEC_SERVICE","duplicate or non-FOF physical tail WB")
            tail_seen[uid]=1; tail_count++;
            `uvm_info("VEC_SERVICE_TAIL",$sformatf("uid=%0d physical tail WB",uid),UVM_LOW)
            return;
        end
        if (idx>=data.get_main_transaction(uid).vec_table.layout.data_uop_num || wb_seen.exists(key))
            `uvm_fatal("VEC_SERVICE", "unexpected or duplicate physical vector WB")
        wb_seen[key]=1; wb_count++;
        if (exceptions!=0) fault_count++;
        `uvm_info("VEC_SERVICE_WB",$sformatf("uid=%0d uop=%0d exception=0x%0h",uid,idx,exceptions),UVM_LOW)
    endfunction

    task observe_service();
        memblock_rob_key_t rob;
        bit [23:0] exceptions;
        while (!service_done) begin
            @(vec_vif.mon_cb);
            if (tlb_vif.mon_cb.io_ptw_req_0_valid && tlb_vif.mon_cb.io_ptw_req_0_ready) req_count++;
            if (cache_vif.mon_cb.auto_inner_dcache_client_out_a_valid &&
                cache_vif.mon_cb.auto_inner_dcache_client_out_a_ready) cache_req_count++;
            if (cache_vif.mon_cb.auto_inner_dcache_client_out_d_valid &&
                cache_vif.mon_cb.auto_inner_dcache_client_out_d_ready) begin
                cache_resp_count++;
                if (cache_vif.mon_cb.auto_inner_dcache_client_out_d_bits_denied) denied_count++;
                if (cache_vif.mon_cb.auto_inner_dcache_client_out_d_bits_corrupt) corrupt_count++;
            end
            if (tlb_vif.mon_cb.io_ptw_resp_valid) begin
                resp_count++;
                if (tlb_vif.mon_cb.io_ptw_resp_bits_s1_pf) pf_count++;
                if (tlb_vif.mon_cb.io_ptw_resp_bits_s1_af) af_count++;
            end
            rob.flag=wb_vif.mon_cb.io_mem_to_ooo_writebackVldu_0_bits_uop_robIdx_flag;
            rob.value=wb_vif.mon_cb.io_mem_to_ooo_writebackVldu_0_bits_uop_robIdx_value;
            exceptions='0;
            exceptions[3]=wb_vif.mon_cb.io_mem_to_ooo_writebackVldu_0_bits_uop_exceptionVec_3;
            exceptions[4]=wb_vif.mon_cb.io_mem_to_ooo_writebackVldu_0_bits_uop_exceptionVec_4;
            exceptions[5]=wb_vif.mon_cb.io_mem_to_ooo_writebackVldu_0_bits_uop_exceptionVec_5;
            exceptions[6]=wb_vif.mon_cb.io_mem_to_ooo_writebackVldu_0_bits_uop_exceptionVec_6;
            exceptions[7]=wb_vif.mon_cb.io_mem_to_ooo_writebackVldu_0_bits_uop_exceptionVec_7;
            exceptions[13]=wb_vif.mon_cb.io_mem_to_ooo_writebackVldu_0_bits_uop_exceptionVec_13;
            exceptions[15]=wb_vif.mon_cb.io_mem_to_ooo_writebackVldu_0_bits_uop_exceptionVec_15;
            exceptions[19]=wb_vif.mon_cb.io_mem_to_ooo_writebackVldu_0_bits_uop_exceptionVec_19;
            exceptions[21]=wb_vif.mon_cb.io_mem_to_ooo_writebackVldu_0_bits_uop_exceptionVec_21;
            exceptions[23]=wb_vif.mon_cb.io_mem_to_ooo_writebackVldu_0_bits_uop_exceptionVec_23;
            sample_wb(wb_vif.mon_cb.io_mem_to_ooo_writebackVldu_0_valid,rob,wb_vif.mon_cb.io_mem_to_ooo_writebackVldu_0_bits_uop_vpu_vuopIdx,exceptions,
                wb_vif.mon_cb.io_mem_to_ooo_writebackVldu_0_bits_uop_vlWen &&
                !wb_vif.mon_cb.io_mem_to_ooo_writebackVldu_0_bits_uop_vecWen &&
                !wb_vif.mon_cb.io_mem_to_ooo_writebackVldu_0_bits_uop_v0Wen);
            rob.flag=wb_vif.mon_cb.io_mem_to_ooo_writebackVldu_1_bits_uop_robIdx_flag;
            rob.value=wb_vif.mon_cb.io_mem_to_ooo_writebackVldu_1_bits_uop_robIdx_value;
            exceptions='0;
            exceptions[3]=wb_vif.mon_cb.io_mem_to_ooo_writebackVldu_1_bits_uop_exceptionVec_3;
            exceptions[4]=wb_vif.mon_cb.io_mem_to_ooo_writebackVldu_1_bits_uop_exceptionVec_4;
            exceptions[5]=wb_vif.mon_cb.io_mem_to_ooo_writebackVldu_1_bits_uop_exceptionVec_5;
            exceptions[6]=wb_vif.mon_cb.io_mem_to_ooo_writebackVldu_1_bits_uop_exceptionVec_6;
            exceptions[7]=wb_vif.mon_cb.io_mem_to_ooo_writebackVldu_1_bits_uop_exceptionVec_7;
            exceptions[13]=wb_vif.mon_cb.io_mem_to_ooo_writebackVldu_1_bits_uop_exceptionVec_13;
            exceptions[15]=wb_vif.mon_cb.io_mem_to_ooo_writebackVldu_1_bits_uop_exceptionVec_15;
            exceptions[19]=wb_vif.mon_cb.io_mem_to_ooo_writebackVldu_1_bits_uop_exceptionVec_19;
            exceptions[21]=wb_vif.mon_cb.io_mem_to_ooo_writebackVldu_1_bits_uop_exceptionVec_21;
            exceptions[23]=wb_vif.mon_cb.io_mem_to_ooo_writebackVldu_1_bits_uop_exceptionVec_23;
            sample_wb(wb_vif.mon_cb.io_mem_to_ooo_writebackVldu_1_valid,rob,wb_vif.mon_cb.io_mem_to_ooo_writebackVldu_1_bits_uop_vpu_vuopIdx,exceptions,
                wb_vif.mon_cb.io_mem_to_ooo_writebackVldu_1_bits_uop_vlWen &&
                !wb_vif.mon_cb.io_mem_to_ooo_writebackVldu_1_bits_uop_vecWen &&
                !wb_vif.mon_cb.io_mem_to_ooo_writebackVldu_1_bits_uop_v0Wen);
        end
    endtask

    // 默认第七章专项仍只观测服务；第八章派生场景在同一service tick接正式事件链。
    virtual task service_execution_events(); endtask

    virtual task prepare_execution();
        int unsigned cycles;
        require_agent_sqr("L2tlb",p_sequencer.L2tlb_sqr);
        require_agent_sqr("dcache",p_sequencer.dcache_sqr);
        require_agent_sqr("sbuffer",p_sequencer.sbuffer_sqr);
        require_agent_sqr("CSR",p_sequencer.csr_ctrl_sqr);
        if (!seq_csr_common::get_l2tlb_seq_en())
            `uvm_fatal("VEC_SERVICE", "service test requires the real L2TLB responder")
        if (!uvm_config_db#(virtual L2tlb_agent_agent_interface)::get(null,
            "uvm_test_top.env.u_L2tlb_agent_agent*","vif",tlb_vif) ||
            !uvm_config_db#(virtual dcache_agent_agent_interface)::get(null,
            "uvm_test_top.env.u_dcache_agent_agent*","vif",cache_vif) ||
            !uvm_config_db#(virtual io_mem_to_ooo_vec_wb_agent_agent_interface)::get(null,
            "uvm_test_top.env.u_io_mem_to_ooo_vec_wb_agent_agent*","vif",wb_vif))
            `uvm_fatal("VEC_SERVICE", "missing real response observation interfaces")
        foreach(data.main_table_by_uid[uid])
            if (data.get_main_transaction(uid).op_class!=MEMBLOCK_OP_CLASS_V_LOAD && !allows_store_execution())
                `uvm_fatal("VEC_SERVICE", "service boundary test uses loads; store retirement awaits chapter 10")
        memblock_sync_pkg::dispatch_real_smoke_active=1;
        mem_access_base_sequence::initialize_shared_memory_state(seq_csr_common::get_main_mem_ranges_en(),
            mem_access_base_sequence::mem_addr_t'(seq_csr_common::get_paddr_base()),seq_csr_common::get_paddr_range());
        // 与端口专项共用唯一的采样/LSQ服务；必须在等待CSR就绪前持续消费driver记录。
        super.prepare_execution();
        fork
            begin `uvm_do_on(tlb_seq,p_sequencer.L2tlb_sqr) tlb_done=1; end
            begin `uvm_do_on(cache_seq,p_sequencer.dcache_sqr) cache_done=1; end
            begin `uvm_do_on(uncache_seq,p_sequencer.sbuffer_sqr) uncache_done=1; end
            begin `uvm_do_on(csr_seq,p_sequencer.csr_ctrl_sqr) csr_done=1; end
            observe_service();
        join_none
        // 初始化CSR及请求历史确实生效后才开放向量输入，沿用原静态Sv39启动约束。
        while(data.mmu_csr_state.satp_mode!=8 || data.mmu_csr_state.priv_dmode!=0 ||
              !memblock_sync_pkg::l2tlb_lifecycle_owner_claimed ||
              !memblock_sync_pkg::l2tlb_sample_ready(memblock_sync_pkg::peek_current_dut_global_sample())) begin
            @(negedge vec_vif.clk); cycles++;
            if(cycles>1000) `uvm_fatal("VEC_SERVICE", "static CSR/responder startup did not converge")
        end
    endtask

    virtual function bit has_effective_memory_access();
        memblock_vec_access_t access;
        foreach(data.main_table_by_uid[uid]) begin
            for(int unsigned i=0;i<data.get_main_transaction(uid).vec_table.access_count();i++)
                if(data.get_main_transaction(uid).vec_table.get_access(i,1,access)) return 1;
        end
        return 0;
    endfunction

    virtual task finish_execution();
        int unsigned cycles;
        while(wb_count<target_uops) begin
            @(negedge vec_vif.clk); cycles++;
            if(cycles>5000) `uvm_fatal("VEC_SERVICE", "real vector result did not arrive; no WB fabricated")
        end
        if(req_count!=resp_count || (has_effective_memory_access() && req_count==0))
            `uvm_fatal("VEC_SERVICE", "real translation requests/responses did not balance")
        if(seq_csr_common::get_l2tlb_fault_1_wt(1,0)==100 && (pf_count==0 || fault_count==0))
            `uvm_fatal("VEC_SERVICE", "PF injection did not reach physical response/WB")
        if(seq_csr_common::get_l2tlb_fault_1_wt(1,1)==100 && (af_count==0 || fault_count==0))
            `uvm_fatal("VEC_SERVICE", "AF injection did not reach physical response/WB")
        if(seq_csr_common::get_l2_grantdata_denied_wt()==100 && (denied_count==0 || fault_count==0))
            `uvm_fatal("VEC_SERVICE", "denied injection did not reach real D response/vector WB")
        if(seq_csr_common::get_l2_grantdata_corrupt_wt()==100 && (corrupt_count==0 || fault_count==0))
            `uvm_fatal("VEC_SERVICE", "corrupt injection did not reach real D response/vector WB")
        if(seq_csr_common::get_l2tlb_pte_1_wt(1,0)==0 && fault_count==0)
            `uvm_fatal("VEC_SERVICE", "read permission rejection did not reach vector WB")
        if(seq_csr_common::get_l2tlb_pte_1_wt(1,0)!=0 && seq_csr_common::get_l2tlb_fault_1_wt(1,0)==0 && seq_csr_common::get_l2tlb_fault_1_wt(1,1)==0 &&
           seq_csr_common::get_l2_grantdata_denied_wt()==0 && seq_csr_common::get_l2_grantdata_corrupt_wt()==0 && fault_count!=0)
            `uvm_fatal("VEC_SERVICE", "normal service returned an unexpected vector exception")
        // 这是服务边界专项的显式停止，不修改任何UID终态、ROB提交或LSQ释放事实。
        data.global_stop_requested=1;
        cycles=0;
        while(!tlb_done || !cache_done || !uncache_done || !csr_done) begin
            @(negedge vec_vif.clk); cycles++;
            if(cycles>5000) `uvm_fatal("VEC_SERVICE", "original responders failed to drain")
        end
        service_done=1;
        super.finish_execution();
        memblock_sync_pkg::dispatch_real_smoke_active=0;
        `uvm_info("VEC_SERVICE_PASS",$sformatf("macros=%0d DATA=%0d req=%0d resp=%0d WB=%0d faults=%0d PFresp=%0d AFresp=%0d cacheA=%0d cacheD=%0d denied=%0d corrupt=%0d; no ROB/RM/recovery completion claimed",
            data.main_trans_num,target_uops,req_count,resp_count,wb_count,fault_count,pf_count,af_count,cache_req_count,cache_resp_count,denied_count,corrupt_count),UVM_LOW)
    endtask
endclass
`endif
