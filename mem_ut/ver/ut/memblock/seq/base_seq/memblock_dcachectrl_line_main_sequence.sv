`ifndef MEMBLOCK_DCACHECTRL_LINE_MAIN_SEQUENCE_SV
`define MEMBLOCK_DCACHECTRL_LINE_MAIN_SEQUENCE_SV
`ifdef MEMBLOCK_RM_DCACHECTRL_EN

class memblock_dcachectrl_line_main_sequence extends
    memblock_main_dispatch_auto_build_main_table_base_sequence;
    `uvm_object_utils(memblock_dcachectrl_line_main_sequence)

    function new(string name="memblock_dcachectrl_line_main_sequence");
        super.new(name);
    endfunction

    // 生成零翻转测试。先暖缓存，再分别写延迟、开控制、读回、关控制并读暖行。
    // 两次延时独立于 DUT 和检查器的状态，保证消费走正常的缓存访问路径。
    local function void build_pseudo_table();
        localparam bit [63:0] CTRL_VA = 64'h9000_0000;
        localparam bit [63:0] WARM_VA = 64'hd7fd_e000;
        main_control_transaction tr;
        if (!seq_csr_common::get_main_mem_ranges_en() ||
            seq_csr_common::get_main_vaddr_base()!=CTRL_VA ||
            seq_csr_common::get_paddr_base()!=64'h3802_2000 ||
            seq_csr_common::get_main_vaddr_range()!=64'h4800_0000 ||
            seq_csr_common::get_paddr_range()!=64'h4800_0000)
            `uvm_fatal(get_type_name(),"DCacheCtrl 11 笔专项需要固定的设备和 DDR 地址窗口")
        for (int unsigned u=0; u<11; u++) begin
            tr=main_control_transaction::type_id::create($sformatf("dcachectrl_pseudo_%0d",u));
            tr.robIdx_flag=0;
            tr.robIdx_value=MEMBLOCK_ROB_VALUE_W'(u);
            tr.src_0=CTRL_VA;
            tr.imm=0;
            tr.delay=0;
            tr.boundary_profile=MEMBLOCK_BOUNDARY_PROFILE_ALIGNED;
            tr.boundary_size_bytes=8;
            case (u)
                0,5,10: begin
                    tr.src_0=WARM_VA;
                    if (u==5) tr.delay=500;
                    if (u==10) tr.delay=1200;
                end
                1,6: begin
                    tr.src_0=CTRL_VA+8;
                    tr.std_data_override[0]=4;
                end
                2: tr.std_data_override[0]=64'h17;
                7: tr.std_data_override[0]=64'h1f;
                4,9: tr.std_data_override[0]=0;
                default: ; // 3、8 读回仍在持续模式的 CTRL。
            endcase
            tr.std_data_override_valid[0]=(u inside {1,2,4,6,7,9});
            if (tr.std_data_override_valid[0]) begin
                tr.op_class=MEMBLOCK_OP_CLASS_STORE;
                apply_op_class_template(tr,MEMBLOCK_LSUOP_SD);
            end else begin
                tr.op_class=MEMBLOCK_OP_CLASS_INT_LOAD;
                apply_op_class_template(tr,MEMBLOCK_LSUOP_LD);
            end
            set_manual_main_transaction(u,tr);
        end
    endfunction

    // 3/30 笔执行寄存器读写，11 笔执行双路零翻转，均沿用原 issue/commit。
    virtual task build_main_table();
        int unsigned count;
        main_control_transaction tr;
        ensure_dispatch_runtime_helpers();
        count=seq_csr_common::get_main_trans_num();
        if (!(count inside {3,11,30}) || !seq_csr_common::get_rob_start_fixed_en() ||
            seq_csr_common::get_rob_start_fixed_value()!=0)
            `uvm_fatal(get_type_name(),"DCacheCtrl requires a fixed ROB start at zero and 3, 11 or 30 requests")
        clear_manual_main_table();
        dcachectrl_monitor_pkg::expect_pseudo_zero=(count==11);
        if (count==11) begin
            build_pseudo_table();
        end else for (int unsigned u=0;u<count;u++) begin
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
