`ifndef MEMBLOCK_PREFETCH_WINDOW_LINE_MAIN_SEQUENCE_SV
`define MEMBLOCK_PREFETCH_WINDOW_LINE_MAIN_SEQUENCE_SV

class memblock_prefetch_window_line_main_sequence extends memblock_main_dispatch_auto_build_main_table_base_sequence;
    `uvm_object_utils(memblock_prefetch_window_line_main_sequence)

    function new(string name = "memblock_prefetch_window_line_main_sequence");
        super.new(name);
    endfunction

    // 每对请求依次读冷行和预取同一行。第二个窗口只在一条暖行上产生预取命中。
    virtual task build_main_table();
        if (seq_csr_common::get_main_trans_num() != 4001 ||
            seq_csr_common::get_main_vaddr_base() != 64'h8000_0000 ||
            seq_csr_common::get_main_vaddr_range() < 'h20000 ||
            seq_csr_common::get_boundary_profile_gen_en() ||
            seq_csr_common::get_addr_reuse_en_1_wt() != 0 ||
            seq_csr_common::get_use_manual_main_table() ||
            !seq_csr_common::get_l2tlb_seq_en() ||
            memblock_sync_pkg::get_control_worker_topology_mode() !=
                memblock_sync_pkg::MEMBLOCK_CONTROL_TOPOLOGY_DISABLED)
            `uvm_fatal(get_type_name(), "D8 requires 4001 automatic entries, static translation, 128 KiB VA and no address reuse")
        super.build_main_table();
    endtask

    // 父类负责 UID、ROB 与初始属性。末笔 LD 等到退避计数窗口结束后才参与发射。
    virtual function void randomize_main_transaction(
        input main_control_transaction tr, input memblock_uid_t uid,
        input memblock_rob_key_t rob_key);
        super.randomize_main_transaction(tr, uid, rob_key);
        if (tr.op_class != MEMBLOCK_OP_CLASS_INT_LOAD)
            `uvm_fatal(get_type_name(), "D8 requires an integer load template")
        tr.src_0 = 64'h8000_0000;
        if (uid < 2400)
            tr.src_0 += (64'(uid) / 2 + 1) * 64;
        tr.imm = 0;
        tr.delay = 0;
        if ((uid < 2400 && uid[0]) || (uid > 2400 && uid < 4000)) begin
            tr.op_class = MEMBLOCK_OP_CLASS_PREFETCH;
            apply_op_class_template(tr, MEMBLOCK_LSUOP_PREFETCH_R);
        end else begin
            apply_op_class_template(tr, MEMBLOCK_LSUOP_LD);
            if (uid == 4000)
                tr.delay = 210000;
        end
        tr.update_vaddr();
        validate_main_table_entry(tr, $sformatf("prefetch window uid=%0d", uid));
    endfunction
endclass

`endif
