`ifndef MEMBLOCK_LOAD_MISALIGN_FLUSH_LINE_MAIN_SEQUENCE_SV
`define MEMBLOCK_LOAD_MISALIGN_FLUSH_LINE_MAIN_SEQUENCE_SV

class memblock_load_misalign_flush_line_main_sequence extends
    memblock_main_dispatch_auto_build_main_table_base_sequence;
    `uvm_object_utils(memblock_load_misalign_flush_line_main_sequence)

    // 老 LD 的首次发射延迟；新执行实例仍使用原 redirect/refetch 生命周期。
    int unsigned fault_issue_delay = 38;

    function new(string name = "memblock_load_misalign_flush_line_main_sequence");
        super.new(name);
    endfunction

    // 抽象职责：安排先到缓冲区的年轻跨行 Load，以及稍后真实发生的老 Load 页异常。
    virtual task build_main_table();
        ensure_dispatch_runtime_helpers();
        if (seq_csr_common::get_main_trans_num() != 2 ||
            !seq_csr_common::get_rob_start_fixed_en() ||
            seq_csr_common::get_rob_start_fixed_value() != 0)
            `uvm_fatal(get_type_name(), "load misalign flush requires two fixed ROB owners starting at zero")
        clear_manual_main_table();
        for (int unsigned i = 0; i < 2; i++) begin
            main_control_transaction ld;
            ld = main_control_transaction::type_id::create($sformatf("misalign_flush_ld_%0d", i));
            ld.op_class = MEMBLOCK_OP_CLASS_INT_LOAD;
            ld.robIdx_value = MEMBLOCK_ROB_VALUE_W'(i);
            ld.src_0 = i == 0 ? 64'h0000_4000_8000_4000 : 64'h0000_0000_8000_207c;
            ld.imm = 0;
            ld.delay = i == 0 ? fault_issue_delay : 0;
            ld.boundary_size_bytes = 8;
            ld.boundary_profile = i == 0 ? MEMBLOCK_BOUNDARY_PROFILE_ALIGNED :
                                           MEMBLOCK_BOUNDARY_PROFILE_CROSS_CACHELINE_SAME_4K;
            apply_op_class_template(ld, MEMBLOCK_LSUOP_LD);
            set_manual_main_transaction(i, ld);
        end
        import_manual_main_table();
        check_main_table_control_policy(get_type_name());
        `uvm_info("MISALIGN_FLUSH_LINE", $sformatf("older fault issue delay=%0d; two ROB owners", fault_issue_delay),
                  UVM_LOW)
    endtask
endclass
`endif
