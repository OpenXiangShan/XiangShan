//=========================================================
//File name    : vecissue_agent_agent_driver.sv
//Author       : OpenAI_Codex
//Module name  : vecissue_agent_agent_driver
//Discribution : vecissue_agent_agent_driver : driver
//Date         : 2026-04-12
//=========================================================
`ifndef VECISSUE_AGENT_AGENT_DRIVER__SV
`define VECISSUE_AGENT_AGENT_DRIVER__SV

class vecissue_agent_agent_driver  extends tcnt_driver_base#(virtual vecissue_agent_agent_interface,vecissue_agent_agent_cfg,vecissue_agent_agent_xaction);

    `uvm_component_utils(vecissue_agent_agent_driver)

    extern function new(string name, uvm_component parent);
    extern virtual function void build_phase(uvm_phase phase);
    extern virtual task reset_phase(uvm_phase phase);
    extern task main_phase(uvm_phase phase);
    extern task send_pkt(vecissue_agent_agent_xaction tr);
    extern task wait_dispatch_ready(vecissue_agent_agent_xaction tr);
    extern function bit has_pending(vecissue_agent_agent_xaction tr);
    extern function void settle_dispatch_lane_wait(vecissue_agent_agent_xaction tr,
        input int unsigned lane,input bit pending,input longint unsigned sample_seq,
        ref int unsigned age,input int unsigned peer_age);
    extern function void cancel_unaccepted(vecissue_agent_agent_xaction tr);
    // 中文注释：公共DUT采样编号，DATA握手或TAIL有效采样时保存，不使用driver私有轮次。
    longint unsigned vector_sample_seq;
    extern task drive_idle(tcnt_dec_base::drv_mode_e drv_mode);
endclass:vecissue_agent_agent_driver

function vecissue_agent_agent_driver::new(string name, uvm_component parent);
    super.new(name,parent);
endfunction:new

function void vecissue_agent_agent_driver::build_phase(uvm_phase phase);
    super.build_phase(phase);
endfunction:build_phase

task vecissue_agent_agent_driver::reset_phase(uvm_phase phase);

    super.reset_phase(phase);
    phase.raise_objection(this);

    repeat(2) begin
        @this.vif.drv_mp.drv_cb;
        this.drive_idle(this.cfg.drv_mode);
    end
    wait(vif.rst_n == 1'b1);
    wait(memblock_sync_pkg::reset_backend_done == 1'b1);
    repeat(20) begin
        @this.vif.drv_mp.drv_cb;
        this.drive_idle(this.cfg.drv_mode);
    end

    phase.drop_objection(this);
endtask:reset_phase

task vecissue_agent_agent_driver::main_phase(uvm_phase phase);
    super.main_phase(phase);
    //while(1) begin
    if(this.cfg.sqr_sw==tcnt_dec_base::ON && this.cfg.drv_sw==tcnt_dec_base::ON) begin
        while(1) begin
            req=null;
            seq_item_port.try_next_item(req);
            if(req!=null) begin
                repeat(req.pre_pkt_gap) begin
                    @this.vif.drv_mp.drv_cb;
                    this.drive_idle(this.cfg.drv_mode);
                end
                @this.vif.drv_mp.drv_cb;
                if (req.memblock_dispatch_wait_ready) cancel_unaccepted(req);
                this.send_pkt(req);
                if (req.memblock_dispatch_wait_ready) wait_dispatch_ready(req);
                repeat(req.post_pkt_gap) begin
                    @this.vif.drv_mp.drv_cb;
                    this.drive_idle(this.cfg.drv_mode);
                end
                seq_item_port.item_done();
            end
            else begin
                @this.vif.drv_mp.drv_cb;
                this.drive_idle(this.cfg.drv_mode);
            end
        end
    end
    else if (this.cfg.drv_sw==tcnt_dec_base::ON) begin
        while(1) begin
            @this.vif.drv_mp.drv_cb;
            `uvm_fatal(get_type_name(), $sformatf("sqr_sw==OFF & drv_sw==ON, please give a driver send task!"))
            //send task
        end
    end
endtask:main_phase

task vecissue_agent_agent_driver::send_pkt(vecissue_agent_agent_xaction tr);

    if (tr == null) begin
        `uvm_fatal(get_type_name(), "vecissue send_pkt got null transaction")
    end
    if ((tr.io_ooo_to_mem_issueVldu_0_valid || tr.io_ooo_to_mem_issueVldu_1_valid) &&
        !tr.memblock_dispatch_wait_ready)
        `uvm_fatal("VEC_ISSUE", "vector valid requires the dispatch batch handshake path")
    // FOF DATA仍按ready握手；TAIL由wait_dispatch_ready按真实有效采样撤valid。
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_flowNum <= tr.io_ooo_to_mem_issueVldu_0_bits_flowNum;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_isVecPartReplay <= tr.io_ooo_to_mem_issueVldu_0_bits_isVecPartReplay;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_src_0 <= tr.io_ooo_to_mem_issueVldu_0_bits_src_0;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_src_1 <= tr.io_ooo_to_mem_issueVldu_0_bits_src_1;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_src_2 <= tr.io_ooo_to_mem_issueVldu_0_bits_src_2;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_src_3 <= tr.io_ooo_to_mem_issueVldu_0_bits_src_3;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_src_4 <= tr.io_ooo_to_mem_issueVldu_0_bits_src_4;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_ftqOffset <= tr.io_ooo_to_mem_issueVldu_0_bits_uop_ftqOffset;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_ftqPtr_flag <= tr.io_ooo_to_mem_issueVldu_0_bits_uop_ftqPtr_flag;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_ftqPtr_value <= tr.io_ooo_to_mem_issueVldu_0_bits_uop_ftqPtr_value;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_fuOpType <= tr.io_ooo_to_mem_issueVldu_0_bits_uop_fuOpType;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_fuType <= tr.io_ooo_to_mem_issueVldu_0_bits_uop_fuType;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_lqIdx_flag <= tr.io_ooo_to_mem_issueVldu_0_bits_uop_lqIdx_flag;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_lqIdx_value <= tr.io_ooo_to_mem_issueVldu_0_bits_uop_lqIdx_value;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_pdest <= tr.io_ooo_to_mem_issueVldu_0_bits_uop_pdest;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_robIdx_flag <= tr.io_ooo_to_mem_issueVldu_0_bits_uop_robIdx_flag;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_robIdx_value <= tr.io_ooo_to_mem_issueVldu_0_bits_uop_robIdx_value;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_sqIdx_flag <= tr.io_ooo_to_mem_issueVldu_0_bits_uop_sqIdx_flag;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_sqIdx_value <= tr.io_ooo_to_mem_issueVldu_0_bits_uop_sqIdx_value;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_v0Wen <= tr.io_ooo_to_mem_issueVldu_0_bits_uop_v0Wen;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vecWen <= tr.io_ooo_to_mem_issueVldu_0_bits_uop_vecWen;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vlWen <= tr.io_ooo_to_mem_issueVldu_0_bits_uop_vlWen;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_isVleff <= tr.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_isVleff;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_lastUop <= tr.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_lastUop;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_nf <= tr.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_nf;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_veew <= tr.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_veew;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vlmul <= tr.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vlmul;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vm <= tr.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vm;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vma <= tr.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vma;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vmask <= tr.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vmask;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vsew <= tr.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vsew;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vstart <= tr.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vstart;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vta <= tr.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vta;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vuopIdx <= tr.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vuopIdx;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_vecReplayMask <= tr.io_ooo_to_mem_issueVldu_0_bits_vecReplayMask;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_vecReplayMbIdx <= tr.io_ooo_to_mem_issueVldu_0_bits_vecReplayMbIdx;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_valid <= tr.io_ooo_to_mem_issueVldu_0_valid;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_flowNum <= tr.io_ooo_to_mem_issueVldu_1_bits_flowNum;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_isVecPartReplay <= tr.io_ooo_to_mem_issueVldu_1_bits_isVecPartReplay;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_src_0 <= tr.io_ooo_to_mem_issueVldu_1_bits_src_0;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_src_1 <= tr.io_ooo_to_mem_issueVldu_1_bits_src_1;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_src_2 <= tr.io_ooo_to_mem_issueVldu_1_bits_src_2;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_src_3 <= tr.io_ooo_to_mem_issueVldu_1_bits_src_3;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_src_4 <= tr.io_ooo_to_mem_issueVldu_1_bits_src_4;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_ftqOffset <= tr.io_ooo_to_mem_issueVldu_1_bits_uop_ftqOffset;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_ftqPtr_flag <= tr.io_ooo_to_mem_issueVldu_1_bits_uop_ftqPtr_flag;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_ftqPtr_value <= tr.io_ooo_to_mem_issueVldu_1_bits_uop_ftqPtr_value;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_fuOpType <= tr.io_ooo_to_mem_issueVldu_1_bits_uop_fuOpType;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_lqIdx_flag <= tr.io_ooo_to_mem_issueVldu_1_bits_uop_lqIdx_flag;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_lqIdx_value <= tr.io_ooo_to_mem_issueVldu_1_bits_uop_lqIdx_value;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_pdest <= tr.io_ooo_to_mem_issueVldu_1_bits_uop_pdest;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_robIdx_flag <= tr.io_ooo_to_mem_issueVldu_1_bits_uop_robIdx_flag;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_robIdx_value <= tr.io_ooo_to_mem_issueVldu_1_bits_uop_robIdx_value;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_sqIdx_flag <= tr.io_ooo_to_mem_issueVldu_1_bits_uop_sqIdx_flag;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_sqIdx_value <= tr.io_ooo_to_mem_issueVldu_1_bits_uop_sqIdx_value;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_v0Wen <= tr.io_ooo_to_mem_issueVldu_1_bits_uop_v0Wen;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vecWen <= tr.io_ooo_to_mem_issueVldu_1_bits_uop_vecWen;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vlWen <= tr.io_ooo_to_mem_issueVldu_1_bits_uop_vlWen;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_isVleff <= tr.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_isVleff;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_lastUop <= tr.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_lastUop;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_nf <= tr.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_nf;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_veew <= tr.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_veew;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vlmul <= tr.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vlmul;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vm <= tr.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vm;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vma <= tr.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vma;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vmask <= tr.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vmask;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vsew <= tr.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vsew;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vstart <= tr.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vstart;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vta <= tr.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vta;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vuopIdx <= tr.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vuopIdx;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_vecReplayMask <= tr.io_ooo_to_mem_issueVldu_1_bits_vecReplayMask;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_vecReplayMbIdx <= tr.io_ooo_to_mem_issueVldu_1_bits_vecReplayMbIdx;
    vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_valid <= tr.io_ooo_to_mem_issueVldu_1_valid;

endtask:send_pkt

// 抽象职责：仅撤未接受且已被公共判断覆盖的lane，不误删同批未覆盖请求。
function void vecissue_agent_agent_driver::cancel_unaccepted(vecissue_agent_agent_xaction tr);
    if (tr.io_ooo_to_mem_issueVldu_0_valid && tr.dispatch_lane_canceled(0)) begin
        tr.io_ooo_to_mem_issueVldu_0_valid=0; tr.memblock_dispatch_canceled_mask[0]=1;
    end
    if (tr.io_ooo_to_mem_issueVldu_1_valid && tr.dispatch_lane_canceled(1)) begin
        tr.io_ooo_to_mem_issueVldu_1_valid=0; tr.memblock_dispatch_canceled_mask[1]=1;
    end
endfunction

function bit vecissue_agent_agent_driver::has_pending(vecissue_agent_agent_xaction tr);
    return tr.io_ooo_to_mem_issueVldu_0_valid || tr.io_ooo_to_mem_issueVldu_1_valid;
endfunction

// 抽象职责：只结算原局部ready年龄；真实同lane阻塞DATA推进可重启无进展窗口。
// 未pending仍清零，默认hook为假，阈值与零值关闭语义均沿用原transaction。
function void vecissue_agent_agent_driver::settle_dispatch_lane_wait(vecissue_agent_agent_xaction tr,
    input int unsigned lane,input bit pending,input longint unsigned sample_seq,ref int unsigned age,input int unsigned peer_age);
    bit progress;
    progress=tr.dispatch_lane_blocker_progress(lane,pending,sample_seq);
    if(!pending || progress) age=0;
    // 精确外部等待只保持已有年龄，不清零、不算执行进展；原全局timeout仍兜底。
    else if(tr.dispatch_lane_blocker_external_wait(lane,sample_seq)) begin end
    else age++;
    if(pending && tr.memblock_dispatch_ready_timeout!=0 && age>=tr.memblock_dispatch_ready_timeout) begin
        $display("VEC_TIMEOUT_AGE lane=%0d age=%0d peer_age=%0d peer_settled_this_sample=%b",lane,age,peer_age,lane==1);
        tr.report_lane_timeout(lane,sample_seq);
        `uvm_fatal("VEC_ISSUE",$sformatf("vector lane %0d ready timeout after %0d cycles",lane,age))
    end
endfunction

// 抽象职责：各路保持到真实接收或取消；逐拍结算后允许上层补充空闲lane。
// 先固化本sample真实fire，再撤被覆盖的尚未接受请求；同拍语义延续标量边界，
// raw反馈交公共adapter统一仲裁，VLS异常恢复仍待第十章；不以item_done代替真实fire。
task vecissue_agent_agent_driver::wait_dispatch_ready(vecissue_agent_agent_xaction tr);
    // 中文注释：每路独立累计当前请求的等待拍数；另一路fire/补充不能清零它的超时。
    int unsigned wait_cycles[2];
    foreach(wait_cycles[lane]) wait_cycles[lane]=0;
    while(has_pending(tr) || tr.dispatch_refill_active()) begin
        @vif.drv_mp.drv_cb;
        // 接受历史与真实WB必须使用同一DUT全局采样编号，不能用driver私有循环次数比较。
        memblock_sync_pkg::wait_for_l2tlb_sample_anchor($time,vector_sample_seq);
        if (tr.io_ooo_to_mem_issueVldu_0_valid &&
            ((tr.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_isVleff &&
              tr.io_ooo_to_mem_issueVldu_0_bits_uop_vlWen &&
              tr.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_lastUop) ||
             vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_ready === 1'b1)) begin
            tr.io_ooo_to_mem_issueVldu_0_valid=0;
            tr.memblock_dispatch_fire_sample[0]=vector_sample_seq;
            tr.memblock_dispatch_fired_mask[0]=1;
        end
        if (tr.io_ooo_to_mem_issueVldu_1_valid &&
            ((tr.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_isVleff &&
              tr.io_ooo_to_mem_issueVldu_1_bits_uop_vlWen &&
              tr.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_lastUop) ||
             vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_ready === 1'b1)) begin
            tr.io_ooo_to_mem_issueVldu_1_valid=0;
            tr.memblock_dispatch_fire_sample[1]=vector_sample_seq;
            tr.memblock_dispatch_fired_mask[1]=1;
        end
        cancel_unaccepted(tr);
        // 旧payload的fire/redirect取消已先固化。仅未接受请求可在此让位；
        // 新payload由下方回调准备后驱动，绝不借本拍旧ready记一次新fire。
        for (int unsigned lane=0;lane<2;lane++) begin
            bit pending;
            pending=(lane==0) ? tr.io_ooo_to_mem_issueVldu_0_valid : tr.io_ooo_to_mem_issueVldu_1_valid;
            if (pending && tr.dispatch_lane_yield(lane)) begin
                if (lane==0) tr.io_ooo_to_mem_issueVldu_0_valid=0;
                else tr.io_ooo_to_mem_issueVldu_1_valid=0;
                tr.memblock_dispatch_yielded_mask[lane]=1;
            end
        end
        if (has_pending(tr)) tr.dispatch_wait_producers(vector_sample_seq);
        for (int unsigned lane=0;lane<2;lane++) begin
            bit pending;
            pending=(lane==0) ? tr.io_ooo_to_mem_issueVldu_0_valid : tr.io_ooo_to_mem_issueVldu_1_valid;
            settle_dispatch_lane_wait(tr,lane,pending,vector_sample_seq,wait_cycles[lane],wait_cycles[1-lane]);
        end
        // 先固化本拍fire，再处理取消；同步结算完旧身份才能复用该lane。
        // 默认agent item的回调为空，仍保留原批次完成语义；正式向量item可持续补充。
        tr.dispatch_sample_complete();
        tr.dispatch_refill();
        send_pkt(tr);
        tr.dispatch_finish_sample_diagnostic();
    end
endtask

task vecissue_agent_agent_driver::drive_idle(tcnt_dec_base::drv_mode_e drv_mode);

    if(drv_mode==tcnt_dec_base::DRV_0) begin
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_flowNum <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_isVecPartReplay <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_src_0 <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_src_1 <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_src_2 <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_src_3 <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_src_4 <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_ftqOffset <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_ftqPtr_flag <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_ftqPtr_value <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_fuOpType <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_fuType <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_lqIdx_flag <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_lqIdx_value <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_pdest <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_robIdx_flag <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_robIdx_value <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_sqIdx_flag <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_sqIdx_value <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_v0Wen <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vecWen <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vlWen <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_isVleff <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_lastUop <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_nf <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_veew <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vlmul <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vm <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vma <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vmask <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vsew <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vstart <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vta <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vuopIdx <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_vecReplayMask <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_bits_vecReplayMbIdx <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_0_valid <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_flowNum <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_isVecPartReplay <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_src_0 <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_src_1 <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_src_2 <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_src_3 <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_src_4 <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_ftqOffset <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_ftqPtr_flag <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_ftqPtr_value <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_fuOpType <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_lqIdx_flag <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_lqIdx_value <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_pdest <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_robIdx_flag <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_robIdx_value <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_sqIdx_flag <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_sqIdx_value <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_v0Wen <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vecWen <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vlWen <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_isVleff <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_lastUop <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_nf <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_veew <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vlmul <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vm <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vma <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vmask <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vsew <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vstart <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vta <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vuopIdx <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_vecReplayMask <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_bits_vecReplayMbIdx <= '0;
        vif.drv_mp.drv_cb.io_ooo_to_mem_issueVldu_1_valid <= '0;

    end
    else if(drv_mode==tcnt_dec_base::DRV_1) begin

    end
    else if(drv_mode==tcnt_dec_base::DRV_X) begin

    end
    else if(drv_mode==tcnt_dec_base::DRV_RAND) begin

    end
    else if(drv_mode==tcnt_dec_base::DRV_LST) begin

    end

endtask:drive_idle

`endif
