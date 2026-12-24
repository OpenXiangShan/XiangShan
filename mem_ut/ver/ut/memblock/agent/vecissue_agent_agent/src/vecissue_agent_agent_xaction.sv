//=========================================================
//File name    : vecissue_agent_agent_xaction.sv
//Author       : OpenAI_Codex
//Module name  : vecissue_agent_agent_xaction
//Discribution : vecissue_agent_agent_xaction : agent transaction
//Date         : 2026-04-12
//=========================================================
`ifndef VECISSUE_AGENT_AGENT_XACTION__SV
`define VECISSUE_AGENT_AGENT_XACTION__SV

class vecissue_agent_agent_xaction  extends tcnt_data_base;
    // vecissue is a highly structured interface. Base constraints keep only the
    // stable vtype/index/capacity legality; scenario templates should still
    // refine fuOpType and vpu fields together.

    // 中文注释：仅用于sequence/driver协作，不送DUT。正式worker设置wait_ready；
    // driver每路真实握手后置持久fired_mask并记录采样序号，sequence watcher立即记账。
    bit memblock_dispatch_wait_ready;
    int unsigned memblock_dispatch_ready_timeout;
    bit [1:0] memblock_dispatch_fired_mask, memblock_dispatch_canceled_mask;
    longint unsigned memblock_dispatch_fire_sample[2];
    // 中文注释：仅软件发送协作。driver在本拍未fire、未取消且派生item请求让位时置位；
    // sample_complete只释放发送保留并清零，不删除候选、不增加DUT replay或fire计数。
    bit [1:0] memblock_dispatch_yielded_mask;
    // 默认agent item仍保持原hold；只有正式向量stream覆写，TAIL不参与让位。
    virtual function bit dispatch_lane_yield(input int unsigned lane); return 0; endfunction

    // 中文注释：只诊断本lane真实阻塞DATA的唯一FLOW进展；默认假保持原ready计数。
    // 正式派生item维护基线，pending为0时清基线；不改变payload或发送保留。
    virtual function bit dispatch_lane_blocker_progress(input int unsigned lane,
        input bit pending,input longint unsigned sample_seq); return 0; endfunction

    // 仅正式向量item可证明当前ordered阻塞元素正在等真实QUEUED响应；默认保持原加龄。
    // 仅超时分支请求证据，普通 agent 保持空实现。
    virtual function void report_lane_timeout(input int unsigned failing_lane,
        input longint unsigned sample_seq); endfunction

    virtual function bit dispatch_lane_blocker_external_wait(input int unsigned lane,
        input longint unsigned sample_seq); return 0; endfunction

    // 中文注释：上层可按冻结UID/epoch/ROB覆盖结果查询取消，driver不依赖seq_pkg类型。
    // 默认供agent专项使用；正式派生transaction覆写本函数复用公共范围判断。
    bit [1:0] memblock_dispatch_cancel_request;
    virtual function bit dispatch_lane_canceled(input int unsigned lane);
        return lane>=2 || memblock_dispatch_cancel_request[lane];
    endfunction

    // 中文注释：正式向量sequence通过派生transaction提供逐拍结算/补充回调。
    // driver只负责端口采样和驱动，不依赖主表或scheduler类型；普通agent item默认仍按批次结束。
    // active为1时即使暂时无候选也继续采样，直到上层请求停止；停止后仍结算已有pending。
    virtual function bit dispatch_refill_active(); return 0; endfunction
    virtual function void dispatch_sample_complete(); endfunction
    // 默认空；正式向量诊断在lane年龄结算前同时间步有界等待当前拍producer发布。
    virtual task dispatch_wait_producers(input longint unsigned sample_seq); endtask
    // 默认空；正式混合向量item仅在原驱动完成后结算同拍标量MAB诊断。
    virtual task dispatch_finish_sample_diagnostic(); endtask
    virtual function void dispatch_refill(); endfunction

    rand bit [4:0] io_ooo_to_mem_issueVldu_0_bits_flowNum;
    rand bit io_ooo_to_mem_issueVldu_0_bits_isVecPartReplay;
    rand bit [127:0] io_ooo_to_mem_issueVldu_0_bits_src_0;
    rand bit [127:0] io_ooo_to_mem_issueVldu_0_bits_src_1;
    rand bit [127:0] io_ooo_to_mem_issueVldu_0_bits_src_2;
    rand bit [127:0] io_ooo_to_mem_issueVldu_0_bits_src_3;
    rand bit [127:0] io_ooo_to_mem_issueVldu_0_bits_src_4;
    rand bit [`MEMBLOCK_DUT_FTQ_OFFSET_W-1:0] io_ooo_to_mem_issueVldu_0_bits_uop_ftqOffset;
    rand bit io_ooo_to_mem_issueVldu_0_bits_uop_ftqPtr_flag;
    rand bit [`MEMBLOCK_DUT_FTQ_PTR_VALUE_W-1:0] io_ooo_to_mem_issueVldu_0_bits_uop_ftqPtr_value;
    rand bit [8:0] io_ooo_to_mem_issueVldu_0_bits_uop_fuOpType;
    rand bit [`MEMBLOCK_DUT_FUTYPE_W-1:0] io_ooo_to_mem_issueVldu_0_bits_uop_fuType;
    rand bit io_ooo_to_mem_issueVldu_0_bits_uop_lqIdx_flag;
    rand bit [`MEMBLOCK_DUT_LQ_VALUE_W-1:0] io_ooo_to_mem_issueVldu_0_bits_uop_lqIdx_value;
    rand bit [7:0] io_ooo_to_mem_issueVldu_0_bits_uop_pdest;
    rand bit io_ooo_to_mem_issueVldu_0_bits_uop_robIdx_flag;
    rand bit [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] io_ooo_to_mem_issueVldu_0_bits_uop_robIdx_value;
    rand bit io_ooo_to_mem_issueVldu_0_bits_uop_sqIdx_flag;
    rand bit [`MEMBLOCK_DUT_SQ_VALUE_W-1:0] io_ooo_to_mem_issueVldu_0_bits_uop_sqIdx_value;
    rand bit io_ooo_to_mem_issueVldu_0_bits_uop_v0Wen;
    rand bit io_ooo_to_mem_issueVldu_0_bits_uop_vecWen;
    rand bit io_ooo_to_mem_issueVldu_0_bits_uop_vlWen;
    rand bit io_ooo_to_mem_issueVldu_0_bits_uop_vpu_isVleff;
    rand bit io_ooo_to_mem_issueVldu_0_bits_uop_vpu_lastUop;
    rand bit [2:0] io_ooo_to_mem_issueVldu_0_bits_uop_vpu_nf;
    rand bit [1:0] io_ooo_to_mem_issueVldu_0_bits_uop_vpu_veew;
    rand bit [2:0] io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vlmul;
    rand bit io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vm;
    rand bit io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vma;
    rand bit [127:0] io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vmask;
    rand bit [1:0] io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vsew;
    rand bit [7:0] io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vstart;
    rand bit io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vta;
    rand bit [6:0] io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vuopIdx;
    rand bit [15:0] io_ooo_to_mem_issueVldu_0_bits_vecReplayMask;
    rand bit [3:0] io_ooo_to_mem_issueVldu_0_bits_vecReplayMbIdx;
    rand bit io_ooo_to_mem_issueVldu_0_ready;
    rand bit io_ooo_to_mem_issueVldu_0_valid;
    rand bit [4:0] io_ooo_to_mem_issueVldu_1_bits_flowNum;
    rand bit io_ooo_to_mem_issueVldu_1_bits_isVecPartReplay;
    rand bit [127:0] io_ooo_to_mem_issueVldu_1_bits_src_0;
    rand bit [127:0] io_ooo_to_mem_issueVldu_1_bits_src_1;
    rand bit [127:0] io_ooo_to_mem_issueVldu_1_bits_src_2;
    rand bit [127:0] io_ooo_to_mem_issueVldu_1_bits_src_3;
    rand bit [127:0] io_ooo_to_mem_issueVldu_1_bits_src_4;
    rand bit [`MEMBLOCK_DUT_FTQ_OFFSET_W-1:0] io_ooo_to_mem_issueVldu_1_bits_uop_ftqOffset;
    rand bit io_ooo_to_mem_issueVldu_1_bits_uop_ftqPtr_flag;
    rand bit [`MEMBLOCK_DUT_FTQ_PTR_VALUE_W-1:0] io_ooo_to_mem_issueVldu_1_bits_uop_ftqPtr_value;
    rand bit [8:0] io_ooo_to_mem_issueVldu_1_bits_uop_fuOpType;
    rand bit io_ooo_to_mem_issueVldu_1_bits_uop_lqIdx_flag;
    rand bit [`MEMBLOCK_DUT_LQ_VALUE_W-1:0] io_ooo_to_mem_issueVldu_1_bits_uop_lqIdx_value;
    rand bit [7:0] io_ooo_to_mem_issueVldu_1_bits_uop_pdest;
    rand bit io_ooo_to_mem_issueVldu_1_bits_uop_robIdx_flag;
    rand bit [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] io_ooo_to_mem_issueVldu_1_bits_uop_robIdx_value;
    rand bit io_ooo_to_mem_issueVldu_1_bits_uop_sqIdx_flag;
    rand bit [`MEMBLOCK_DUT_SQ_VALUE_W-1:0] io_ooo_to_mem_issueVldu_1_bits_uop_sqIdx_value;
    rand bit io_ooo_to_mem_issueVldu_1_bits_uop_v0Wen;
    rand bit io_ooo_to_mem_issueVldu_1_bits_uop_vecWen;
    rand bit io_ooo_to_mem_issueVldu_1_bits_uop_vlWen;
    rand bit io_ooo_to_mem_issueVldu_1_bits_uop_vpu_isVleff;
    rand bit io_ooo_to_mem_issueVldu_1_bits_uop_vpu_lastUop;
    rand bit [2:0] io_ooo_to_mem_issueVldu_1_bits_uop_vpu_nf;
    rand bit [1:0] io_ooo_to_mem_issueVldu_1_bits_uop_vpu_veew;
    rand bit [2:0] io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vlmul;
    rand bit io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vm;
    rand bit io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vma;
    rand bit [127:0] io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vmask;
    rand bit [1:0] io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vsew;
    rand bit [7:0] io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vstart;
    rand bit io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vta;
    rand bit [6:0] io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vuopIdx;
    rand bit [15:0] io_ooo_to_mem_issueVldu_1_bits_vecReplayMask;
    rand bit [3:0] io_ooo_to_mem_issueVldu_1_bits_vecReplayMbIdx;
    rand bit io_ooo_to_mem_issueVldu_1_ready;
    rand bit io_ooo_to_mem_issueVldu_1_valid;

    extern function new(string name="vecissue_agent_agent_xaction");
    extern function void pack();
    extern function void unpack();
    extern function void pre_randomize();
    extern function void post_randomize();
    extern function string psdisplay(string prefix = "");
    extern function bit compare(uvm_object rhs, uvm_comparer comparer=null);

    `uvm_object_utils_begin(vecissue_agent_agent_xaction)

        `uvm_field_int(io_ooo_to_mem_issueVldu_0_bits_flowNum, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_0_bits_isVecPartReplay, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_0_bits_src_0, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_0_bits_src_1, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_0_bits_src_2, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_0_bits_src_3, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_0_bits_src_4, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_0_bits_uop_ftqOffset, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_0_bits_uop_ftqPtr_flag, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_0_bits_uop_ftqPtr_value, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_0_bits_uop_fuOpType, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_0_bits_uop_fuType, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_0_bits_uop_lqIdx_flag, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_0_bits_uop_lqIdx_value, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_0_bits_uop_pdest, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_0_bits_uop_robIdx_flag, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_0_bits_uop_robIdx_value, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_0_bits_uop_sqIdx_flag, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_0_bits_uop_sqIdx_value, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_0_bits_uop_v0Wen, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_0_bits_uop_vecWen, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_0_bits_uop_vlWen, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_0_bits_uop_vpu_isVleff, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_0_bits_uop_vpu_lastUop, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_0_bits_uop_vpu_nf, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_0_bits_uop_vpu_veew, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vlmul, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vm, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vma, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vmask, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vsew, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vstart, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vta, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vuopIdx, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_0_bits_vecReplayMask, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_0_bits_vecReplayMbIdx, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_0_ready, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_0_valid, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_1_bits_flowNum, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_1_bits_isVecPartReplay, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_1_bits_src_0, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_1_bits_src_1, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_1_bits_src_2, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_1_bits_src_3, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_1_bits_src_4, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_1_bits_uop_ftqOffset, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_1_bits_uop_ftqPtr_flag, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_1_bits_uop_ftqPtr_value, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_1_bits_uop_fuOpType, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_1_bits_uop_lqIdx_flag, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_1_bits_uop_lqIdx_value, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_1_bits_uop_pdest, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_1_bits_uop_robIdx_flag, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_1_bits_uop_robIdx_value, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_1_bits_uop_sqIdx_flag, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_1_bits_uop_sqIdx_value, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_1_bits_uop_v0Wen, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_1_bits_uop_vecWen, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_1_bits_uop_vlWen, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_1_bits_uop_vpu_isVleff, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_1_bits_uop_vpu_lastUop, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_1_bits_uop_vpu_nf, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_1_bits_uop_vpu_veew, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vlmul, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vm, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vma, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vmask, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vsew, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vstart, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vta, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vuopIdx, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_1_bits_vecReplayMask, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_1_bits_vecReplayMbIdx, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_1_ready, UVM_ALL_ON);
        `uvm_field_int(io_ooo_to_mem_issueVldu_1_valid, UVM_ALL_ON);
    `uvm_object_utils_end

endclass:vecissue_agent_agent_xaction
































































































































function vecissue_agent_agent_xaction::new(string name = "vecissue_agent_agent_xaction");
    super.new();
endfunction:new

function void vecissue_agent_agent_xaction::pack();
    super.pack();
endfunction:pack
function void vecissue_agent_agent_xaction::unpack();
    super.unpack();
endfunction:unpack
function void vecissue_agent_agent_xaction::pre_randomize();
    super.pre_randomize();
endfunction:pre_randomize
function void vecissue_agent_agent_xaction::post_randomize();
    super.post_randomize();
    //this.pack();
endfunction:post_randomize

function string vecissue_agent_agent_xaction::psdisplay(string prefix = "");
    string pkt_str;
    pkt_str = $sformatf("%s for packet[%0d] >>>>",prefix,this.pkt_index);
    pkt_str = $sformatf("%schannel_id=%0d ",pkt_str,this.channel_id);
    pkt_str = $sformatf("%sstart=%0f finish=%0f >>>>\n",pkt_str,this.start,this.finish);
    //foreach(this.pload_q[i]) begin
    //    pkt_str = $sformatf("%spload_q[%0d]=0x%2h  ",pkt_str,i,this.pload_q[i]);
    //end

    return pkt_str;
endfunction:psdisplay

function bit vecissue_agent_agent_xaction::compare(uvm_object rhs, uvm_comparer comparer=null);
    bit super_result;
    vecissue_agent_agent_xaction  rhs_;
    if(!$cast(rhs_, rhs)) begin
        `uvm_fatal(get_type_name(),$sformatf("rhs is not a vecissue_agent_agent_xaction or its extend"))
    end
    super_result = super.compare(rhs_,comparer);
    if(super_result==0) begin
        super_result = 1;
        //foreach(this.pload_q[i]) begin
        //    if(this.pload_q[i]!=rhs_.pload_q[i]) begin
        //        super_result = 0;
        //        `uvm_info(get_type_name(),$sformatf("compare fail for this.pload[%0d]=0x%2h while the rhs_.pload[%0d]=0x%2h",i,this.pload_q[i],i,rhs_.pload_q[i]),UVM_NONE)
        //    end
        //end
































































































































    end
    return super_result;
endfunction:compare

`endif
