`ifndef MEMBLOCK_L2_QUERY_LINE_MAIN_SEQUENCE_SV
`define MEMBLOCK_L2_QUERY_LINE_MAIN_SEQUENCE_SV

class memblock_l2_query_line_main_sequence extends memblock_main_dispatch_auto_build_main_table_base_sequence;
    `uvm_object_utils(memblock_l2_query_line_main_sequence)

    function new(string name = "memblock_l2_query_line_main_sequence");
        super.new(name);
    endfunction

    // 用独立页的真实 LD 保持普通发射、翻译和退休服务，给预取查询留出回填窗口。
    virtual task build_main_table();
        main_control_transaction ld;
        ensure_dispatch_runtime_helpers();
        if (seq_csr_common::get_main_trans_num() != 1 ||
            !seq_csr_common::get_main_mem_ranges_en() ||
            seq_csr_common::get_paddr_base() != 64'h8000_0000 ||
            seq_csr_common::get_paddr_range() != 64'h40000 ||
            !seq_csr_common::get_l2tlb_seq_en() ||
            memblock_sync_pkg::get_control_worker_topology_mode() !=
                memblock_sync_pkg::MEMBLOCK_CONTROL_TOPOLOGY_DISABLED)
            `uvm_fatal(get_type_name(), "L2 query requires one LD, static Sv39 and a 256 KiB PA window at 0x80000000")
        clear_manual_main_table();
        ld = main_control_transaction::type_id::create("retire_after_queries");
        ld.op_class = MEMBLOCK_OP_CLASS_INT_LOAD;
        ld.robIdx_value = 0;
        ld.src_0 = 64'h8000_0000;
        ld.delay = 640;
        ld.boundary_profile = MEMBLOCK_BOUNDARY_PROFILE_ALIGNED;
        ld.boundary_size_bytes = 8;
        apply_op_class_template(ld, MEMBLOCK_LSUOP_LD);
        set_manual_main_transaction(0, ld);
        import_manual_main_table();
        check_main_table_control_policy(get_type_name());
    endtask
endclass

`endif
