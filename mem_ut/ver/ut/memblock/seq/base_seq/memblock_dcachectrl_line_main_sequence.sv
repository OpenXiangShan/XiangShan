`ifndef MEMBLOCK_DCACHECTRL_LINE_MAIN_SEQUENCE_SV
`define MEMBLOCK_DCACHECTRL_LINE_MAIN_SEQUENCE_SV
`ifdef MEMBLOCK_RM_DCACHECTRL_EN

class memblock_dcachectrl_line_main_sequence extends
    memblock_main_dispatch_auto_build_main_table_base_sequence;
    `uvm_object_utils(memblock_dcachectrl_line_main_sequence)

    function new(string name="memblock_dcachectrl_line_main_sequence");
        super.new(name);
    endfunction

    // 抽象职责：逐个寄存器构造实际 LD(reset)、SD(data) 和 LD(readback)，沿用原 issue/commit。
    virtual task build_main_table();
        int unsigned count;
        main_control_transaction tr;
        ensure_dispatch_runtime_helpers();
        count=seq_csr_common::get_main_trans_num();
        if (!(count inside {3,30}) || !seq_csr_common::get_rob_start_fixed_en() ||
            seq_csr_common::get_rob_start_fixed_value()!=0)
            `uvm_fatal(get_type_name(),"DCacheCtrl requires a fixed ROB start at zero and 3 or 30 requests")
        clear_manual_main_table();
        for (int unsigned u=0;u<count;u++) begin
            tr=main_control_transaction::type_id::create($sformatf("dcachectrl_reg_%0d_op_%0d",u/3,u%3));
            tr.op_class=(u%3==1) ? MEMBLOCK_OP_CLASS_STORE : MEMBLOCK_OP_CLASS_INT_LOAD;
            tr.robIdx_flag=0;
            tr.robIdx_value=MEMBLOCK_ROB_VALUE_W'(u);
            tr.src_0=64'h80000000+64'(8*(u/3));
            tr.imm=0;
            tr.delay=0;
            tr.boundary_profile=MEMBLOCK_BOUNDARY_PROFILE_ALIGNED;
            tr.boundary_size_bytes=8;
            if (u%3==1) begin
                tr.std_data_override_valid[0]=1;
                // bit0 置零使 CTRL.ESE 保持关闭，这是无伪错误的寄存器读写用例。
                tr.std_data_override[0]=(u/3==0) ? 64'h10 :
                    (64'hA1B2_C3D4_56E8_0000 | (64'(u/3+1)<<4));
                apply_op_class_template(tr,MEMBLOCK_LSUOP_SD);
            end else begin
                apply_op_class_template(tr,MEMBLOCK_LSUOP_LD);
            end
            set_manual_main_transaction(u,tr);
        end
        import_manual_main_table();
        check_main_table_control_policy(get_type_name());
    endtask
endclass
`endif
`endif
