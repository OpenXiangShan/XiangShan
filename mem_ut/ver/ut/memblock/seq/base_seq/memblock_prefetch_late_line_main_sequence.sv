`ifndef MEMBLOCK_PREFETCH_LATE_LINE_MAIN_SEQUENCE_SV
`define MEMBLOCK_PREFETCH_LATE_LINE_MAIN_SEQUENCE_SV

class memblock_prefetch_late_line_main_sequence extends memblock_main_dispatch_auto_build_main_table_base_sequence;
    `uvm_object_utils(memblock_prefetch_late_line_main_sequence)

    function new(string name = "memblock_prefetch_late_line_main_sequence");
        super.new(name);
    endfunction

    // 每组一笔需求读和七笔同址读预取，256 组覆盖四个页。
    virtual task build_main_table();
        if (seq_csr_common::get_main_trans_num() != 2048 ||
            seq_csr_common::get_main_vaddr_base() != 64'h8000_0000 ||
            seq_csr_common::get_main_vaddr_range() < 'h4000 ||
            seq_csr_common::get_boundary_profile_gen_en() ||
            seq_csr_common::get_addr_reuse_en_1_wt() != 0 ||
            seq_csr_common::get_use_manual_main_table() ||
            !seq_csr_common::get_l2tlb_seq_en() ||
            memblock_sync_pkg::get_control_worker_topology_mode() !=
                memblock_sync_pkg::MEMBLOCK_CONTROL_TOPOLOGY_DISABLED)
            `uvm_fatal(get_type_name(), "late prefetch requires 2048 automatic entries, static translation, 16 KiB VA and no address reuse")
        super.build_main_table();
    endtask

    // 页内反转行号的六个位，打散相邻访问。给需求读保留先分配 MSHR 的时间。
    virtual function void randomize_main_transaction(
        input main_control_transaction tr, input memblock_uid_t uid,
        input memblock_rob_key_t rob_key);
        bit [5:0] line_index;
        super.randomize_main_transaction(tr, uid, rob_key);
        if (tr.op_class != MEMBLOCK_OP_CLASS_INT_LOAD)
            `uvm_fatal(get_type_name(), "late prefetch requires an integer load template")
        line_index = {<<{uid[8:3]}};
        tr.src_0 = 64'h8000_0000 + {uid[10:9], line_index, 6'b0};
        tr.imm = 0;
        if (uid[2:0] == 0) begin
            tr.delay = 0;
            apply_op_class_template(tr, MEMBLOCK_LSUOP_LD);
        end else begin
            tr.delay = 5;
            tr.op_class = MEMBLOCK_OP_CLASS_PREFETCH;
            apply_op_class_template(tr, MEMBLOCK_LSUOP_PREFETCH_R);
        end
        tr.update_vaddr();
        validate_main_table_entry(tr, $sformatf("late prefetch uid=%0d", uid));
    endfunction
endclass

`endif
