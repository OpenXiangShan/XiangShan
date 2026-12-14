`ifndef MEMBLOCK_DCACHE_PROBE_QUEUE_LINE_MAIN_SEQUENCE_SV
`define MEMBLOCK_DCACHE_PROBE_QUEUE_LINE_MAIN_SEQUENCE_SV

class memblock_dcache_probe_queue_line_main_sequence extends memblock_dcache_release_queue_line_main_sequence;
    `uvm_object_utils(memblock_dcache_probe_queue_line_main_sequence)

    localparam int unsigned WARM_COUNT = 16;
    localparam bit [63:0] WARM_BASE = 64'h8000_0800;

    function new(string name = "memblock_dcache_probe_queue_line_main_sequence");
        super.new(name);
    endfunction

    // 先放置暖行 Load，再导入与 D6 相同的数据图样及组轮转 Store。
    virtual task build_main_table();
        ensure_dispatch_runtime_helpers();
        if (seq_csr_common::get_main_trans_num() != WARM_COUNT + REQUEST_COUNT ||
            seq_csr_common::get_main_vaddr_base() != 64'h8000_0000 ||
            seq_csr_common::get_main_vaddr_range() != 64'h40000 ||
            seq_csr_common::get_paddr_range() != 64'h40000 ||
            !seq_csr_common::get_main_mem_ranges_en() ||
            !seq_csr_common::get_l2tlb_seq_en() ||
            seq_csr_common::get_l2_probe_en() ||
            seq_csr_common::get_flushsb_seq_en() ||
            memblock_sync_pkg::get_control_worker_topology_mode() !=
                memblock_sync_pkg::MEMBLOCK_CONTROL_TOPOLOGY_DISABLED) begin
            `uvm_fatal(get_type_name(), "D5 requires 160 transactions, fixed ranges, static Sv39 and no random Probe or periodic flushSb")
        end
        clear_manual_main_table();
        for (int unsigned i = 0; i < WARM_COUNT; i++) begin
            main_control_transaction ld;
            ld = main_control_transaction::type_id::create($sformatf("probe_queue_ld_%0d", i));
            ld.op_class = MEMBLOCK_OP_CLASS_INT_LOAD;
            ld.robIdx_value = MEMBLOCK_ROB_VALUE_W'(i);
            ld.src_0 = WARM_BASE + (64'(i) << 6);
            ld.boundary_profile = MEMBLOCK_BOUNDARY_PROFILE_ALIGNED;
            ld.boundary_size_bytes = 8;
            apply_op_class_template(ld, MEMBLOCK_LSUOP_LD);
            set_manual_main_transaction(i, ld);
        end
        for (int unsigned round_idx = 0; round_idx < ROUND_COUNT; round_idx++) begin
            for (int unsigned set_idx = 0; set_idx < SET_COUNT; set_idx++) begin
                add_pressure_store(round_idx, set_idx, WARM_COUNT);
            end
        end
        finish_pressure_main_table();
    endtask
endclass

`endif
