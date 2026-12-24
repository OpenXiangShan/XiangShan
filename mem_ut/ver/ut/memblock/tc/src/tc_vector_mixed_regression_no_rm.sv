`ifndef TC_VECTOR_MIXED_REGRESSION_NO_RM__SV
`define TC_VECTOR_MIXED_REGRESSION_NO_RM__SV
// 中文注释：独立无RM回归入口，只在结束阶段统计主表与已处理终态。
// 仅本入口选择未接受请求可重新仲裁的发射策略；不改变纯标量入口。
class tc_vector_mixed_regression_no_rm extends tc_vector_lifecycle_known_sta0_no_rm;
    `uvm_component_utils(tc_vector_mixed_regression_no_rm)
    function new(string name="tc_vector_mixed_regression_no_rm",uvm_component parent=null);
        super.new(name,parent);
    endfunction
    // 抽象职责：为显式混合回归安装专用issue策略，其余test及公共缺省保持原样。
    virtual function void build_phase(uvm_phase phase);
        uvm_factory::get().set_type_override_by_type(
            memblock_issue_dispatch_base_sequence::get_type(),
            memblock_mixed_issue_dispatch_base_sequence::get_type());
        super.build_phase(phase);
    endfunction
    // 抽象职责：只在显式打开此报告ID的故障诊断中，有限次读取SQ和当前状态。
    // 不写RTL或框架状态，不随机化，不参与驱动/等待/完成判定。
    virtual task run_phase(uvm_phase phase);
        time previous_time;
        time points[$];
        string names[$];
        uvm_hdl_data_t value;
        common_data_transaction d;
        main_control_transaction tr;
        status_transaction s;
        if(!uvm_report_enabled(UVM_HIGH,UVM_INFO,"REG_BUS_SQ_DIAG")) return;
        previous_time=0;
        for(int i=0;i<=84;i++) points.push_back(6800ns+i*5ns);
        points.push_back(10000ns);
        points.push_back(50000ns);
        names='{"mmioState","rdataPtrExt_0_flag","rdataPtrExt_0_value",
            "deqPtrExt_0_flag","deqPtrExt_0_value","cmtPtrExt_0_flag","cmtPtrExt_0_value",
            "io_rob_pendingst","REG_4","io_uncache_req_valid","io_uncache_req_ready",
            "io_uncache_req_bits_addr","io_mmioStout_valid","io_mmioStout_ready",
            "uncacheUop_fuOpType","uncacheUop_robIdx_flag","uncacheUop_robIdx_value",
            "allocated_5","completed_5","allocated_6","completed_6",
            "allocated_7","completed_7","io_cmoOpReq_valid","io_cmoOpReq_ready","io_cmoOpReq_bits_address","io_cmoOpResp_valid","io_cmoOpResp_ready","io_cmoOpResp_bits_denied","io_cmoOpResp_bits_corrupt","io_uncache_req_bits_robIdx_flag","io_uncache_req_bits_robIdx_value","io_uncache_resp_valid","io_uncache_resp_bits_denied","io_uncache_resp_bits_corrupt","io_mmioStout_bits_uop_exceptionVec_7","io_mmioStout_bits_uop_exceptionVec_19","io_mmioStout_bits_uop_robIdx_flag","io_mmioStout_bits_uop_robIdx_value","io_rob_pendingPtr_flag","io_rob_pendingPtr_value","io_brqRedirect_valid","io_brqRedirect_bits_robIdx_flag","io_brqRedirect_bits_robIdx_value","io_brqRedirect_bits_level","io_sqDeq","io_sbuffer_0_valid","io_sbuffer_0_ready","io_sbuffer_1_valid","io_sbuffer_1_ready","uncacheUop_exceptionVec_7","uncacheUop_exceptionVec_19","pending_5","committed_5","addrvalid_5","datavalid_5","hasException_5","pending_6","committed_6","addrvalid_6","datavalid_6","hasException_6","pending_7","committed_7","addrvalid_7","datavalid_7","hasException_7"};
        foreach(points[i]) begin
            #(points[i]-previous_time);
            previous_time=points[i];
            d=common_data_transaction::get();
            `uvm_info("REG_BUS_SQ_DIAG",$sformatf("snapshot time=%0t terminal_prefix=%0d",$time,d.dispatch_progress.terminal_done_uid),UVM_HIGH)
            foreach(names[j]) begin
                if(!uvm_hdl_read({"top_tb.U_MEMBLOCK.inner_lsq.storeQueue.",names[j]},value))
                    `uvm_error("REG_BUS_SQ_DIAG",{"missing diagnostic path ",names[j]})
                else
                    `uvm_info("REG_BUS_SQ_DIAG",$sformatf("time=%0t field=%s value=%h",$time,names[j],value[63:0]),UVM_HIGH)
            end
            if(i==0 || i==40 || i==84 || i>=85) for(int uid=12;uid<=20;uid++) begin
                if(!d.is_valid_uid(uid)) continue;
                tr=d.get_main_transaction(uid);s=d.get_status(uid);
                `uvm_info("REG_BUS_SQ_DIAG",$sformatf("time=%0t uid=%0d class=%s op=%h va=%h epoch=%0d terminal=%0b active=%0b enq=%0b WB=%0b commit=%0b deq=%0b mapped_sq=%0b sq=%0b/%0d fault=%0b redirect=%0b",
                    $time,uid,tr.op_class.name(),tr.fuOpType,tr.vaddr,s.dynamic_epoch,
                    s.terminal_done,s.active,s.enq,s.writeback,s.rob_commit,s.lsq_deq,
                    s.active_sq_mapped,s.sqIdx_flag,s.sqIdx_value,s.fault,s.redirect_pending),UVM_HIGH)
            end
        end
    endtask
    // 抽象职责：仿真结束时发布实际生成类别和终态分布；不宣称执行了数据比较。
    virtual function void check_phase(uvm_phase phase);
        common_data_transaction d;
        main_control_transaction tr;
        status_transaction s;
        int unsigned classes[string],terminals[string],faults[string],opcodes[string];
        int unsigned forms[string],shapes[string];
        int unsigned total,done,fault,atomic_fires,atomic_feedback,atomic_wb;
        string key;
        super.check_phase(phase);
        d=common_data_transaction::get();
        total=0;done=0;fault=0;atomic_fires=0;atomic_feedback=0;atomic_wb=0;
        foreach(d.main_table_by_uid[uid]) begin
            tr=d.get_main_transaction(uid);
            s=d.get_status(uid);
            key=tr.op_class.name();
            classes[key]++;total++;
            if(s.terminal_done) begin terminals[key]++;done++;end
            if(s.fault) begin faults[key]++;fault++;end
            opcodes[$sformatf("%s:0x%0h",key,tr.fuOpType)]++;
            if(tr.op_class==MEMBLOCK_OP_CLASS_AMO) begin
                atomic_fires+=s.atomic_piece_fire_count;
                atomic_feedback+=s.atomic_feedback_seen_count;
                atomic_wb+=s.atomic_final_wb_seen_count;
            end
            if(tr.vec_table!=null) begin
                forms[$sformatf("%s:%s:%s",key,tr.vec_table.static_cfg.v_form.name(),
                    tr.vec_table.static_cfg.v_mode.name())]++;
                shapes[$sformatf("SEW%0d_EEW%0d_LMULenc%0d_NFenc%0d_DATA%0d",
                    8<<tr.vec_table.static_cfg.vsew,8<<tr.vec_table.static_cfg.veew,
                    tr.vec_table.static_cfg.vlmul,tr.vec_table.static_cfg.nf,
                    tr.vec_table.layout.data_uop_num)]++;
            end
        end
        `uvm_info("REG_TYPE_SUMMARY",$sformatf("generated=%0d terminal=%0d fault=%0d atomic_piece_fire=%0d atomic_feedback=%0d atomic_wb=%0d scalar_RM=NOT_RUN vector_RM=NOT_RUN",
            total,done,fault,atomic_fires,atomic_feedback,atomic_wb),UVM_NONE)
        foreach(classes[k])
            `uvm_info("REG_CLASS",$sformatf("class=%s generated=%0d terminal=%0d fault=%0d",k,classes[k],terminals[k],faults[k]),UVM_NONE)
        foreach(forms[k])
            `uvm_info("REG_VECTOR_FORM",$sformatf("kind=%s generated=%0d",k,forms[k]),UVM_NONE)
        foreach(opcodes[k])
            `uvm_info("REG_OPCODE",$sformatf("kind=%s generated=%0d",k,opcodes[k]),UVM_NONE)
        foreach(shapes[k])
            `uvm_info("REG_VECTOR_SHAPE",$sformatf("kind=%s generated=%0d",k,shapes[k]),UVM_NONE)
    endfunction
endclass
`endif
