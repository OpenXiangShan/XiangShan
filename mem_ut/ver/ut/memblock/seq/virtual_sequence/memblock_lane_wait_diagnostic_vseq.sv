`ifndef MEMBLOCK_LANE_WAIT_DIAGNOSTIC_VSEQ__SV
`define MEMBLOCK_LANE_WAIT_DIAGNOSTIC_VSEQ__SV
// 抽象职责：仅显式factory override时并行补证长ready等待；完整沿用父类激励/检查。
// 不随机、不驱动、不消费raw或改变资格，只记录独立来源的sample/代次，不能据此拼同拍资格。
class memblock_lane_wait_diagnostic_vseq extends memblock_dispatch_real_smoke_vseq;
    `uvm_object_utils(memblock_lane_wait_diagnostic_vseq)
    common_data_transaction evidence_data;
    virtual vecissue_agent_agent_interface evidence_vif;
    // 中文注释：只有父类完整返回才置位；私有观测fork据此退出，不依赖下一拍clock/anchor。
    bit evidence_done;
    typedef struct packed {
        logic rob_flag,replay,vleff,last_uop,vl_wen;
        logic [7:0] rob_value,pdest;
        logic [6:0] uop;
        logic [8:0] fuop;
        logic [15:0] replay_mask;
        logic [3:0] replay_mb;
        logic [4:0] flow_num;
        logic [4:0][127:0] src;
    } held_evidence_t;
    function new(string name="memblock_lane_wait_diagnostic_vseq");super.new(name);endfunction

    // 抽象职责：保存该edge前真实输入身份；只由本被动线程用于累计自身观测年龄。
    function void read_held(input int unsigned lane,output logic valid,ready,output held_evidence_t held);
        if(lane==0) begin
            valid=evidence_vif.mon_cb.io_ooo_to_mem_issueVldu_0_valid;
            ready=evidence_vif.mon_cb.io_ooo_to_mem_issueVldu_0_ready;
            held.rob_flag=evidence_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_robIdx_flag;
            held.rob_value=evidence_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_robIdx_value;
            held.uop=evidence_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vuopIdx;
            held.pdest=evidence_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_pdest;
            held.fuop=evidence_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_fuOpType;
            held.replay=evidence_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_isVecPartReplay;
            held.replay_mask=evidence_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_vecReplayMask;
            held.replay_mb=evidence_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_vecReplayMbIdx;
            held.flow_num=evidence_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_flowNum;
            held.vleff=evidence_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_isVleff;
            held.last_uop=evidence_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_lastUop;
            held.vl_wen=evidence_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vlWen;
            held.src={evidence_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_src_4,
                evidence_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_src_3,
                evidence_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_src_2,
                evidence_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_src_1,
                evidence_vif.mon_cb.io_ooo_to_mem_issueVldu_0_bits_src_0};
        end else begin
            valid=evidence_vif.mon_cb.io_ooo_to_mem_issueVldu_1_valid;
            ready=evidence_vif.mon_cb.io_ooo_to_mem_issueVldu_1_ready;
            held.rob_flag=evidence_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_robIdx_flag;
            held.rob_value=evidence_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_robIdx_value;
            held.uop=evidence_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vuopIdx;
            held.pdest=evidence_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_pdest;
            held.fuop=evidence_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_fuOpType;
            held.replay=evidence_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_isVecPartReplay;
            held.replay_mask=evidence_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_vecReplayMask;
            held.replay_mb=evidence_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_vecReplayMbIdx;
            held.flow_num=evidence_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_flowNum;
            held.vleff=evidence_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_isVleff;
            held.last_uop=evidence_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_lastUop;
            held.vl_wen=evidence_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vlWen;
            held.src={evidence_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_src_4,
                evidence_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_src_3,
                evidence_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_src_2,
                evidence_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_src_1,
                evidence_vif.mon_cb.io_ooo_to_mem_issueVldu_1_bits_src_0};
        end
    endfunction

    // 抽象职责：输出独立来源原值，不绑定依赖、不调用会改变cache/资格的等待判断。
    // 仅长等待打印时遍历当前宏有界依赖集合（最多31×DATA），不扫描主表或历史map。
    function void dump_snapshot(input int unsigned lane,age,input longint unsigned sampled,
        input held_evidence_t held);
        memblock_sync_pkg::vector_lane_blocker_t blocker;
        memblock_sync_pkg::vector_merge_validity_t merge;
        memblock_vec_load_allocation_binding_t binding;
        memblock_vector_runtime rt;
        memblock_rob_map_key_t key;
        memblock_rob_key_t rob;
        memblock_uid_t uid;
        longint unsigned now_sample,published;
        bit healthy;
        now_sample=memblock_sync_pkg::peek_current_dut_global_sample();
        published=0;healthy=0;
        if(evidence_data.vector_external_provider!=null) begin
            published=evidence_data.vector_external_provider.published_sample();
            healthy=evidence_data.vector_external_provider.healthy(now_sample);
        end
        blocker=memblock_sync_pkg::vector_lane_blocker[lane];
        `uvm_info("LANE_WAIT_SNAPSHOT",$sformatf("lane=%0d observed_age=%0d input_sample=%0d now_sample=%0d capture_sample=%0d capture_current=%0b provider_sample=%0d provider_healthy=%0b raw_version=%0d service_cycle=%0d raw_flow_queue=%0d held_rob=%0d/%0d held_uop=%0d held_fuop=0x%0h blocker_valid=%0b blocker_rob=%0d/%0d blocker_uop=%0d slot=%0d generation=%0d alloc_sample=%0d blocker_sample=%0d blocker_raw=%0d phase_legend=UNKNOWN0_QUEUED1_DRIVEN2; independent_sources_only",
            lane,age,sampled,now_sample,memblock_sync_pkg::vector_external_capture_sample,
            memblock_sync_pkg::vector_lane_capture_current(now_sample),published,healthy,
            memblock_sync_pkg::vector_flow_observation_version,memblock_sync_pkg::get_dispatch_service_cycle(),
            memblock_sync_pkg::raw_vec_flow_q.size(),held.rob_flag,held.rob_value,held.uop,held.fuop,
            blocker.valid,blocker.rob_flag,blocker.rob_value,blocker.uop_idx,blocker.slot,
            blocker.generation,blocker.allocation_sample,blocker.sample_seq,blocker.raw_version),UVM_LOW)
        if(!blocker.valid) return;
        rob='{flag:blocker.rob_flag,value:blocker.rob_value};key=rob_order_util::rob_to_map_key(rob);
        if(!evidence_data.uid_by_active_rob.exists(key)) return;
        uid=evidence_data.uid_by_active_rob[key];
        if(!evidence_data.vec_runtime_table.exists(uid) || evidence_data.vec_runtime_table[uid]==null) return;
        rt=evidence_data.vec_runtime_table[uid];
        if(blocker.uop_idx>=rt.data_uop_num) return;
        binding=rt.load_flow_allocation[blocker.uop_idx];merge=memblock_sync_pkg::vector_merge_validity[blocker.slot];
        `uvm_info("LANE_WAIT_OWNER",$sformatf("lane=%0d uid=%0d epoch=%0d canceled=%0b is_store=%0b is_fof=%0b fire_count=%0d fire_lane=%0d fire_sample=%0d binding_valid=%0b binding_uid=%0d binding_epoch=%0d allocation=%p merge=%p budget_valid=%0b budget=%0d completed=%0d external_keys=%0d external_completed=%0d diagnostic_invalid=%0b last_completed=%p",
            lane,uid,rt.dynamic_epoch,rt.canceled,rt.is_store,rt.is_fof,
            rt.uop[blocker.uop_idx].fire_count,rt.uop[blocker.uop_idx].last_fire_lane,
            rt.uop[blocker.uop_idx].last_fire_sample_seq,binding.valid,binding.uid,binding.dynamic_epoch,
            binding.allocation,merge,rt.load_flow_budget_valid[blocker.uop_idx],rt.load_flow_budget[blocker.uop_idx],
            rt.load_flow_completed[blocker.uop_idx],rt.external_key_count[blocker.uop_idx],
            rt.external_completed_count[blocker.uop_idx],rt.external_diagnostic_invalid[blocker.uop_idx],
            rt.last_completed_load_flow[blocker.uop_idx]),UVM_LOW)
        foreach(rt.external_dependencies[access_key]) begin
            memblock_vector_external_dependency_t dependency;
            memblock_sync_pkg::vector_mshr_validity_t mshr;
            memblock_sync_pkg::vector_external_a_t accepted;
            memblock_vector_external_response_t response;
            bit read_valid;
            dependency=rt.external_dependencies[access_key];
            if(!dependency.has_miss || dependency.miss.uop_idx!=blocker.uop_idx) continue;
            mshr=memblock_sync_pkg::vector_mshr_validity[dependency.miss.mshr_id];
            accepted=memblock_sync_pkg::vector_external_a[dependency.miss.mshr_id];
            response='0;read_valid=0;
            if(evidence_data.vector_external_provider!=null)
                read_valid=evidence_data.vector_external_provider.read_source(dependency.miss.mshr_id,response);
            `uvm_info("LANE_WAIT_DEP",$sformatf("lane=%0d uid=%0d epoch=%0d key=%s completed=%0b bound=%0b miss=%p mshr=%p accepted_a=%p provider_read=%0b response_valid=%0b phase=%0d source=%0d line=0x%0h accept_sample=%0d token=%0d source_generation=%0d reset_epoch=%0d owner_generation=%0d provider_sample=%0d current_reset=%0d current_owner=%0d",
                lane,uid,rt.dynamic_epoch,access_key,dependency.completed,dependency.bound,dependency.miss,
                mshr,accepted,read_valid,response.valid,response.phase,response.source,response.line_addr,
                response.accept_sample,response.token,response.source_generation,response.reset_epoch,
                response.owner_generation,published,mem_access_base_sequence::l2_response_reset_epoch,
                mem_access_base_sequence::dcache_owner_generation),UVM_LOW)
        end
    endfunction

    // 抽象职责：只在原阈值附近采集日志；输入在posedge冻结，快照在negedge之后读取。
    // 所有来源单独标sample，不能因#1ps或healthy成立就推定runtime已消费同一拍。
    task observe_wait();
        held_evidence_t held[2],previous[2];
        int unsigned age[2],timeout,first_log;
        logic valid,ready;
        bit [1:0] dump_mask;
        longint unsigned sampled;
        foreach(age[lane]) age[lane]=0;
        forever begin
            @evidence_vif.mon_cb;
            dump_mask=0;
            for(int unsigned lane=0;lane<2;lane++) begin
                read_held(lane,valid,ready,held[lane]);
                if(valid===1'b1 && ready!==1'b1) begin
                    if(age[lane]!=0 && held[lane]===previous[lane]) age[lane]++;
                    else age[lane]=1;
                    timeout=seq_csr_common::get_dispatch_ready_timeout();
                    first_log=(timeout>400)?timeout-400:1;
                    if(timeout!=0 && age[lane]>=first_log && (age[lane]-first_log)%100==0)
                        dump_mask[lane]=1;
                end else age[lane]=0;
                previous[lane]=held[lane];
            end
            if(dump_mask==0) continue;
            memblock_sync_pkg::wait_for_l2tlb_sample_anchor($time,sampled);
            @(negedge evidence_vif.clk);
            #1ps;
            for(int unsigned lane=0;lane<2;lane++)
                if(dump_mask[lane]) dump_snapshot(lane,age[lane],sampled,held[lane]);
        end
    endtask

    virtual task body();
        evidence_done=0;evidence_data=common_data_transaction::get();
        if(!uvm_config_db#(virtual vecissue_agent_agent_interface)::get(null,
            "uvm_test_top.env.u_vecissue_agent_agent*","vif",evidence_vif))
            `uvm_fatal("LANE_WAIT_TRACE_SETUP","real vector interface unavailable")
        `uvm_info("LANE_WAIT_DIAGNOSTIC_ENABLED","explicit factory override; passive evidence only, original checks unchanged",UVM_LOW)
        fork
            begin super.body();evidence_done=1;end
            begin
                fork : evidence_lifetime
                    observe_wait();
                    wait(evidence_done);
                join_any
                disable evidence_lifetime;
            end
        join
    endtask
endclass
`endif
