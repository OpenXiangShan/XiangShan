//=========================================================
//File name    : io_mem_to_ooo_iq_feedback_agent_agent_monitor.sv
//Author       : OpenAI_Codex
//Module name  : io_mem_to_ooo_iq_feedback_agent_agent_monitor
//Discribution : io_mem_to_ooo_iq_feedback_agent_agent_monitor : monitor
//Date         : 2026-04-12
//=========================================================
`ifndef IO_MEM_TO_OOO_IQ_FEEDBACK_AGENT_AGENT_MONITOR__SV
`define IO_MEM_TO_OOO_IQ_FEEDBACK_AGENT_AGENT_MONITOR__SV

class io_mem_to_ooo_iq_feedback_agent_agent_monitor  extends tcnt_monitor_base#(virtual io_mem_to_ooo_iq_feedback_agent_agent_interface,io_mem_to_ooo_iq_feedback_agent_agent_cfg,io_mem_to_ooo_iq_feedback_agent_agent_xaction);

    `uvm_component_utils(io_mem_to_ooo_iq_feedback_agent_agent_monitor)

    extern function new(string name, uvm_component parent);
    extern virtual function void build_phase(uvm_phase phase);
    extern task run_phase(uvm_phase phase);
    extern task mon_data();
endclass:io_mem_to_ooo_iq_feedback_agent_agent_monitor

function io_mem_to_ooo_iq_feedback_agent_agent_monitor::new(string name, uvm_component parent);
    super.new(name,parent);
endfunction:new

function void io_mem_to_ooo_iq_feedback_agent_agent_monitor::build_phase(uvm_phase phase);
    super.build_phase(phase);
endfunction:build_phase

task io_mem_to_ooo_iq_feedback_agent_agent_monitor::run_phase(uvm_phase phase);
    super.run_phase(phase);
    this.mon_data();
endtask:run_phase

task io_mem_to_ooo_iq_feedback_agent_agent_monitor::mon_data();

    logic io_mem_to_ooo_staIqFeedback_0_feedbackSlow_valid;
    logic io_mem_to_ooo_staIqFeedback_0_feedbackSlow_bits_hit;
    logic io_mem_to_ooo_staIqFeedback_0_feedbackSlow_bits_sqIdx_flag;
    logic [`MEMBLOCK_DUT_SQ_VALUE_W-1:0] io_mem_to_ooo_staIqFeedback_0_feedbackSlow_bits_sqIdx_value;
    logic io_mem_to_ooo_staIqFeedback_1_feedbackSlow_valid;
    logic io_mem_to_ooo_staIqFeedback_1_feedbackSlow_bits_hit;
    logic io_mem_to_ooo_staIqFeedback_1_feedbackSlow_bits_sqIdx_flag;
    logic [`MEMBLOCK_DUT_SQ_VALUE_W-1:0] io_mem_to_ooo_staIqFeedback_1_feedbackSlow_bits_sqIdx_value;
    logic io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_valid;
    logic io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_hit;
    logic io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_sqIdx_flag;
    logic [`MEMBLOCK_DUT_SQ_VALUE_W-1:0] io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_sqIdx_value;
    logic io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_lqIdx_flag;
    logic [`MEMBLOCK_DUT_LQ_VALUE_W-1:0] io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_lqIdx_value;
    logic io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_valid;
    logic io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_hit;
    logic io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_sqIdx_flag;
    logic [`MEMBLOCK_DUT_SQ_VALUE_W-1:0] io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_sqIdx_value;
    logic io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_lqIdx_flag;
    logic [`MEMBLOCK_DUT_LQ_VALUE_W-1:0] io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_lqIdx_value;

    logic io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_isVecPartReplay;
    logic [15:0] io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_vecReplayMask;
    logic [3:0] io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_vecReplayMbIdx;
    logic io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_isVecPartReplay;
    logic [15:0] io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_vecReplayMask;
    logic [3:0] io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_vecReplayMbIdx;
    io_mem_to_ooo_iq_feedback_agent_agent_xaction  mon_tr;
    memblock_sync_pkg::dispatch_raw_iq_feedback_t raw_iq_feedback;
    while(1) begin
        @this.vif.mon_mp.mon_cb;
        io_mem_to_ooo_staIqFeedback_0_feedbackSlow_valid = this.vif.mon_mp.mon_cb.io_mem_to_ooo_staIqFeedback_0_feedbackSlow_valid;
        io_mem_to_ooo_staIqFeedback_0_feedbackSlow_bits_hit = this.vif.mon_mp.mon_cb.io_mem_to_ooo_staIqFeedback_0_feedbackSlow_bits_hit;
        io_mem_to_ooo_staIqFeedback_0_feedbackSlow_bits_sqIdx_flag = this.vif.mon_mp.mon_cb.io_mem_to_ooo_staIqFeedback_0_feedbackSlow_bits_sqIdx_flag;
        io_mem_to_ooo_staIqFeedback_0_feedbackSlow_bits_sqIdx_value = this.vif.mon_mp.mon_cb.io_mem_to_ooo_staIqFeedback_0_feedbackSlow_bits_sqIdx_value;
        io_mem_to_ooo_staIqFeedback_1_feedbackSlow_valid = this.vif.mon_mp.mon_cb.io_mem_to_ooo_staIqFeedback_1_feedbackSlow_valid;
        io_mem_to_ooo_staIqFeedback_1_feedbackSlow_bits_hit = this.vif.mon_mp.mon_cb.io_mem_to_ooo_staIqFeedback_1_feedbackSlow_bits_hit;
        io_mem_to_ooo_staIqFeedback_1_feedbackSlow_bits_sqIdx_flag = this.vif.mon_mp.mon_cb.io_mem_to_ooo_staIqFeedback_1_feedbackSlow_bits_sqIdx_flag;
        io_mem_to_ooo_staIqFeedback_1_feedbackSlow_bits_sqIdx_value = this.vif.mon_mp.mon_cb.io_mem_to_ooo_staIqFeedback_1_feedbackSlow_bits_sqIdx_value;
        io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_valid = this.vif.mon_mp.mon_cb.io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_valid;
        io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_hit = this.vif.mon_mp.mon_cb.io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_hit;
        io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_sqIdx_flag = this.vif.mon_mp.mon_cb.io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_sqIdx_flag;
        io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_sqIdx_value = this.vif.mon_mp.mon_cb.io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_sqIdx_value;
        io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_lqIdx_flag = this.vif.mon_mp.mon_cb.io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_lqIdx_flag;
        io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_lqIdx_value = this.vif.mon_mp.mon_cb.io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_lqIdx_value;
        io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_valid = this.vif.mon_mp.mon_cb.io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_valid;
        io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_hit = this.vif.mon_mp.mon_cb.io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_hit;
        io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_sqIdx_flag = this.vif.mon_mp.mon_cb.io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_sqIdx_flag;
        io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_sqIdx_value = this.vif.mon_mp.mon_cb.io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_sqIdx_value;
        io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_lqIdx_flag = this.vif.mon_mp.mon_cb.io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_lqIdx_flag;
        io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_lqIdx_value = this.vif.mon_mp.mon_cb.io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_lqIdx_value;

        io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_isVecPartReplay = this.vif.mon_mp.mon_cb.io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_isVecPartReplay;
        io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_vecReplayMask = this.vif.mon_mp.mon_cb.io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_vecReplayMask;
        io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_vecReplayMbIdx = this.vif.mon_mp.mon_cb.io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_vecReplayMbIdx;
        io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_isVecPartReplay = this.vif.mon_mp.mon_cb.io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_isVecPartReplay;
        io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_vecReplayMask = this.vif.mon_mp.mon_cb.io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_vecReplayMask;
        io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_vecReplayMbIdx = this.vif.mon_mp.mon_cb.io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_vecReplayMbIdx;

        if(this.cfg.xz_sw==tcnt_dec_base::ON && this.vif.rst_n==1'b1 && memblock_sync_pkg::reset_backend_done==1'b1) begin
            `TCNT_CHECK_SIG_XZ(io_mem_to_ooo_staIqFeedback_0_feedbackSlow_valid,io_mem_to_ooo_staIqFeedback_0_feedbackSlow_valid,1);
            `TCNT_CHECK_SIG_XZ(io_mem_to_ooo_staIqFeedback_0_feedbackSlow_bits_hit,io_mem_to_ooo_staIqFeedback_0_feedbackSlow_bits_hit,1);
            `TCNT_CHECK_SIG_XZ(io_mem_to_ooo_staIqFeedback_0_feedbackSlow_bits_sqIdx_flag,io_mem_to_ooo_staIqFeedback_0_feedbackSlow_bits_sqIdx_flag,1);
            `TCNT_CHECK_SIG_XZ(io_mem_to_ooo_staIqFeedback_0_feedbackSlow_bits_sqIdx_value,io_mem_to_ooo_staIqFeedback_0_feedbackSlow_bits_sqIdx_value,`MEMBLOCK_DUT_SQ_VALUE_W);
            `TCNT_CHECK_SIG_XZ(io_mem_to_ooo_staIqFeedback_1_feedbackSlow_valid,io_mem_to_ooo_staIqFeedback_1_feedbackSlow_valid,1);
            `TCNT_CHECK_SIG_XZ(io_mem_to_ooo_staIqFeedback_1_feedbackSlow_bits_hit,io_mem_to_ooo_staIqFeedback_1_feedbackSlow_bits_hit,1);
            `TCNT_CHECK_SIG_XZ(io_mem_to_ooo_staIqFeedback_1_feedbackSlow_bits_sqIdx_flag,io_mem_to_ooo_staIqFeedback_1_feedbackSlow_bits_sqIdx_flag,1);
            `TCNT_CHECK_SIG_XZ(io_mem_to_ooo_staIqFeedback_1_feedbackSlow_bits_sqIdx_value,io_mem_to_ooo_staIqFeedback_1_feedbackSlow_bits_sqIdx_value,`MEMBLOCK_DUT_SQ_VALUE_W);
            `TCNT_CHECK_SIG_XZ(io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_valid,io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_valid,1);
            `TCNT_CHECK_SIG_XZ(io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_hit,io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_hit,1);
            `TCNT_CHECK_SIG_XZ(io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_sqIdx_flag,io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_sqIdx_flag,1);
            `TCNT_CHECK_SIG_XZ(io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_sqIdx_value,io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_sqIdx_value,`MEMBLOCK_DUT_SQ_VALUE_W);
            `TCNT_CHECK_SIG_XZ(io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_lqIdx_flag,io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_lqIdx_flag,1);
            `TCNT_CHECK_SIG_XZ(io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_lqIdx_value,io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_lqIdx_value,`MEMBLOCK_DUT_LQ_VALUE_W);
            `TCNT_CHECK_SIG_XZ(io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_valid,io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_valid,1);
            `TCNT_CHECK_SIG_XZ(io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_hit,io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_hit,1);
            `TCNT_CHECK_SIG_XZ(io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_sqIdx_flag,io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_sqIdx_flag,1);
            `TCNT_CHECK_SIG_XZ(io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_sqIdx_value,io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_sqIdx_value,`MEMBLOCK_DUT_SQ_VALUE_W);
            `TCNT_CHECK_SIG_XZ(io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_lqIdx_flag,io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_lqIdx_flag,1);
            `TCNT_CHECK_SIG_XZ(io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_lqIdx_value,io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_lqIdx_value,`MEMBLOCK_DUT_LQ_VALUE_W);

        end
        if(this.vif.rst_n==1'b1 && memblock_sync_pkg::reset_backend_done==1'b1) begin
            // 向量反馈只采事实；与标量共用raw服务，在adapter前分域，禁止monitor改状态。
            if (!memblock_sync_pkg::l2tlb_reset_active()) begin
                for (int unsigned lane=0;lane<2;lane++) begin
                    logic vec_valid;
                    vec_valid=(lane==0) ? io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_valid : io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_valid;
                    if (memblock_sync_pkg::is_hard_xz_check_en() && $isunknown(vec_valid))
                        memblock_sync_pkg::report_hard_xz_error("IQ_FEEDBACK_MON","vector feedback valid is X/Z");
                    if (vec_valid===1'b1) begin
                        raw_iq_feedback=memblock_sync_pkg::make_empty_raw_iq_feedback();
                        raw_iq_feedback.valid=1; raw_iq_feedback.vector_feedback=1;
                        raw_iq_feedback.port_id=lane; raw_iq_feedback.sq_valid=1;
                        raw_iq_feedback.cycle=$time;
                        raw_iq_feedback.sample_flush_epoch=memblock_sync_pkg::dispatch_flush_epoch;
                        if (lane==0) begin
                            raw_iq_feedback.hit=io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_hit;
                            raw_iq_feedback.sq_flag=io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_sqIdx_flag;
                            raw_iq_feedback.sq_value=io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_sqIdx_value;
                            raw_iq_feedback.lq_flag=io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_lqIdx_flag;
                            raw_iq_feedback.lq_value=io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_lqIdx_value;
                            raw_iq_feedback.is_vec_part_replay=io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_isVecPartReplay;
                            raw_iq_feedback.vec_replay_mask=io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_vecReplayMask;
                            raw_iq_feedback.vec_replay_mb_idx=io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_vecReplayMbIdx;
                        end else begin
                            raw_iq_feedback.hit=io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_hit;
                            raw_iq_feedback.sq_flag=io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_sqIdx_flag;
                            raw_iq_feedback.sq_value=io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_sqIdx_value;
                            raw_iq_feedback.lq_flag=io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_lqIdx_flag;
                            raw_iq_feedback.lq_value=io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_lqIdx_value;
                            raw_iq_feedback.is_vec_part_replay=io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_isVecPartReplay;
                            raw_iq_feedback.vec_replay_mask=io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_vecReplayMask;
                            raw_iq_feedback.vec_replay_mb_idx=io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_vecReplayMbIdx;
                        end
                        memblock_sync_pkg::wait_for_l2tlb_sample_anchor($time,raw_iq_feedback.sample_seq);
                        memblock_sync_pkg::push_raw_iq_feedback(raw_iq_feedback);
                    end
                end
                memblock_sync_pkg::wait_for_l2tlb_sample_anchor($time,memblock_sync_pkg::vector_feedback_capture_sample);
            end
            if (io_mem_to_ooo_staIqFeedback_0_feedbackSlow_valid) begin
                raw_iq_feedback = memblock_sync_pkg::make_empty_raw_iq_feedback();
                raw_iq_feedback.valid = 1'b1;
                raw_iq_feedback.port_id = 0;
                raw_iq_feedback.is_sta = 1'b1;
                raw_iq_feedback.hit = io_mem_to_ooo_staIqFeedback_0_feedbackSlow_bits_hit;
                raw_iq_feedback.sq_valid = 1'b1;
                raw_iq_feedback.sq_flag = io_mem_to_ooo_staIqFeedback_0_feedbackSlow_bits_sqIdx_flag;
                raw_iq_feedback.sq_value = io_mem_to_ooo_staIqFeedback_0_feedbackSlow_bits_sqIdx_value;
                raw_iq_feedback.rob_valid = 1'b0;
                raw_iq_feedback.lq_valid = 1'b0;
                raw_iq_feedback.cycle = $time;
                memblock_sync_pkg::push_raw_iq_feedback(raw_iq_feedback);
            end
            if (io_mem_to_ooo_staIqFeedback_1_feedbackSlow_valid) begin
                raw_iq_feedback = memblock_sync_pkg::make_empty_raw_iq_feedback();
                raw_iq_feedback.valid = 1'b1;
                raw_iq_feedback.port_id = 1;
                raw_iq_feedback.is_sta = 1'b1;
                raw_iq_feedback.hit = io_mem_to_ooo_staIqFeedback_1_feedbackSlow_bits_hit;
                raw_iq_feedback.sq_valid = 1'b1;
                raw_iq_feedback.sq_flag = io_mem_to_ooo_staIqFeedback_1_feedbackSlow_bits_sqIdx_flag;
                raw_iq_feedback.sq_value = io_mem_to_ooo_staIqFeedback_1_feedbackSlow_bits_sqIdx_value;
                raw_iq_feedback.rob_valid = 1'b0;
                raw_iq_feedback.lq_valid = 1'b0;
                raw_iq_feedback.cycle = $time;
                memblock_sync_pkg::push_raw_iq_feedback(raw_iq_feedback);
            end
        end
        //if(xxxTODOxxx==1'b1) begin
        //    mon_tr = io_mem_to_ooo_iq_feedback_agent_agent_xaction::type_id::create("mon_tr");
        //    mon_tr.io_mem_to_ooo_staIqFeedback_0_feedbackSlow_valid = io_mem_to_ooo_staIqFeedback_0_feedbackSlow_valid;
        //    mon_tr.io_mem_to_ooo_staIqFeedback_0_feedbackSlow_bits_hit = io_mem_to_ooo_staIqFeedback_0_feedbackSlow_bits_hit;
        //    mon_tr.io_mem_to_ooo_staIqFeedback_0_feedbackSlow_bits_sqIdx_flag = io_mem_to_ooo_staIqFeedback_0_feedbackSlow_bits_sqIdx_flag;
        //    mon_tr.io_mem_to_ooo_staIqFeedback_0_feedbackSlow_bits_sqIdx_value = io_mem_to_ooo_staIqFeedback_0_feedbackSlow_bits_sqIdx_value;
        //    mon_tr.io_mem_to_ooo_staIqFeedback_1_feedbackSlow_valid = io_mem_to_ooo_staIqFeedback_1_feedbackSlow_valid;
        //    mon_tr.io_mem_to_ooo_staIqFeedback_1_feedbackSlow_bits_hit = io_mem_to_ooo_staIqFeedback_1_feedbackSlow_bits_hit;
        //    mon_tr.io_mem_to_ooo_staIqFeedback_1_feedbackSlow_bits_sqIdx_flag = io_mem_to_ooo_staIqFeedback_1_feedbackSlow_bits_sqIdx_flag;
        //    mon_tr.io_mem_to_ooo_staIqFeedback_1_feedbackSlow_bits_sqIdx_value = io_mem_to_ooo_staIqFeedback_1_feedbackSlow_bits_sqIdx_value;
        //    mon_tr.io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_valid = io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_valid;
        //    mon_tr.io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_hit = io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_hit;
        //    mon_tr.io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_sqIdx_flag = io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_sqIdx_flag;
        //    mon_tr.io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_sqIdx_value = io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_sqIdx_value;
        //    mon_tr.io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_lqIdx_flag = io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_lqIdx_flag;
        //    mon_tr.io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_lqIdx_value = io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_lqIdx_value;
        //    mon_tr.io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_valid = io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_valid;
        //    mon_tr.io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_hit = io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_hit;
        //    mon_tr.io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_sqIdx_flag = io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_sqIdx_flag;
        //    mon_tr.io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_sqIdx_value = io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_sqIdx_value;
        //    mon_tr.io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_lqIdx_flag = io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_lqIdx_flag;
        //    mon_tr.io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_lqIdx_value = io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_lqIdx_value;

        //    mon_tr.channel_id = this.cfg.channel_id;
        //    mon_tr.unpack();
        //    this.mon_item_port.write(mon_tr);
        //end
    end
endtask:mon_data

`endif
