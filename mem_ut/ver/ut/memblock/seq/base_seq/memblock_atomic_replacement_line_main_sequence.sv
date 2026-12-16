`ifndef MEMBLOCK_ATOMIC_REPLACEMENT_LINE_MAIN_SEQUENCE_SV
`define MEMBLOCK_ATOMIC_REPLACEMENT_LINE_MAIN_SEQUENCE_SV

class memblock_atomic_replacement_line_main_sequence extends memblock_main_dispatch_auto_build_main_table_base_sequence;
    `uvm_object_utils(memblock_atomic_replacement_line_main_sequence)

    function new(string name = "memblock_atomic_replacement_line_main_sequence");
        super.new(name);
    endfunction

    // LD 和 LR.D 的操作码相同，按显式操作类别生成不同的发射模板。
    protected function void add_access(int unsigned key, int unsigned page_idx,
                                       bit atomic, bit [8:0] opcode,
                                       int unsigned delay_cycles = 0, bit warm = 0);
        main_control_transaction tr;
        tr = main_control_transaction::type_id::create($sformatf("replacement_%0d", key));
        tr.robIdx_value = MEMBLOCK_ROB_VALUE_W'(key);
        tr.src_0 = 64'h8000_0000 + (64'(page_idx) << 14);
        if (warm)
            tr.src_0 += 64'h40;
        tr.boundary_profile = MEMBLOCK_BOUNDARY_PROFILE_ALIGNED;
        tr.boundary_size_bytes = 8;
        tr.delay = delay_cycles;
        if (atomic) begin
            tr.op_class = MEMBLOCK_OP_CLASS_AMO;
            tr.amo_alignment_bytes = 8;
            if (opcode != MEMBLOCK_LSUOP_LR_D) begin
                tr.std_data_override_valid[0] = 1'b1;
                tr.std_data_override[0] = 64'h1234;
            end
        end else
            tr.op_class = MEMBLOCK_OP_CLASS_INT_LOAD;
        apply_op_class_template(tr, opcode);
        set_manual_main_transaction(key, tr);
    endfunction

    // 预热翻译，填满目标组。首行提前发射，使其成为替换候选。
    protected task prepare_set(int unsigned count);
        ensure_dispatch_runtime_helpers();
        if (seq_csr_common::get_main_trans_num() != count ||
            seq_csr_common::get_main_vaddr_base() != 64'h8000_0000 ||
            seq_csr_common::get_main_vaddr_range() < 'h20000 ||
            !seq_csr_common::get_l2tlb_seq_en() ||
            memblock_sync_pkg::get_control_worker_topology_mode() !=
                memblock_sync_pkg::MEMBLOCK_CONTROL_TOPOLOGY_DISABLED)
            `uvm_fatal(get_type_name(), "atomic replacement needs matching table size and static translation over 128 KiB at 0x80000000")
        clear_manual_main_table();
        for (int unsigned i = 0; i < 8; i++)
            add_access(i, i, 0, MEMBLOCK_LSUOP_LD, 0, 1);
        for (int unsigned i = 0; i < 4; i++)
            add_access(8+i, i, 0, MEMBLOCK_LSUOP_LD, 120+32*i);
    endtask

    // S03 在四笔冷读发起替换后，对首行执行 AMOADD.D 并读回。
    virtual task build_main_table();
        prepare_set(18);
        for (int unsigned i = 4; i < 8; i++)
            add_access(8+i, i, 0, MEMBLOCK_LSUOP_LD, 120+32*i);
        add_access(16, 0, 1, MEMBLOCK_LSUOP_AMOADD_D);
        add_access(17, 0, 0, MEMBLOCK_LSUOP_LD);
        import_manual_main_table();
        check_main_table_control_policy(get_type_name());
    endtask
endclass

class memblock_lr_replacement_line_main_sequence extends memblock_atomic_replacement_line_main_sequence;
    `uvm_object_utils(memblock_lr_replacement_line_main_sequence)

    function new(string name = "memblock_lr_replacement_line_main_sequence");
        super.new(name);
    endfunction

    // D9 在 LR.D 后访问其余三路，再以四笔冷读触发替换，最后执行 SC.D 并读回。
    virtual task build_main_table();
        prepare_set(22);
        add_access(12, 0, 1, MEMBLOCK_LSUOP_LR_D);
        for (int unsigned i = 1; i < 8; i++)
            add_access(12+i, i, 0, MEMBLOCK_LSUOP_LD);
        add_access(20, 0, 1, MEMBLOCK_LSUOP_SC_D);
        add_access(21, 0, 0, MEMBLOCK_LSUOP_LD);
        import_manual_main_table();
        check_main_table_control_policy(get_type_name());
    endtask
endclass

`endif
