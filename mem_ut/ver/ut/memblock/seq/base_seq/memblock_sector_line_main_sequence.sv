`ifndef MEMBLOCK_SECTOR_LINE_MAIN_SEQUENCE_SV
`define MEMBLOCK_SECTOR_LINE_MAIN_SEQUENCE_SV

// 仅在静态 Sv39 恒等映射中模拟同一扇区内相邻 PTE 的合并返回。
// A 的映射来自先前真实响应，B 的 pteidx 和公共 owner 的请求身份保持一致。
class memblock_sector_line_responder extends memblock_l2tlb_base_sequence;
    `uvm_object_utils(memblock_sector_line_responder)
    local bit seen_first[bit [34:0]];

    function new(string name = "memblock_sector_line_responder");
        super.new(name);
    endfunction

    virtual function void fill_dtlb_resp_from_entry(input memblock_tlb_entry entry,
                                                     ref L2tlb_agent_agent_xaction resp);
        super.fill_dtlb_resp_from_entry(entry, resp);
        if (entry.s2xlate != 0 || entry.s1_level != 0 || entry.s1_pte_n ||
            entry.s1_entry_pbmt != 0 || entry.s1_asid != 0 || entry.pmaAF ||
            entry.has_effective_fault() ||
            {entry.s1_pte_v, entry.s1_pte_r, entry.s1_pte_w, entry.s1_pte_x,
             entry.s1_pte_u, entry.s1_pte_g, entry.s1_pte_a, entry.s1_pte_d} != 8'b11101011 ||
            {entry.s1_entry_ppn_raw, entry.s1_ppn_low[entry.s1_addr_low]} !=
            {6'b0, entry.s1_tag, entry.s1_addr_low})
            `uvm_fatal(get_type_name(), "expected static Sv39 identity mapping with matching attributes")
        if (entry.s1_addr_low == 0)
            seen_first[entry.s1_tag] = 1;
        if (entry.s1_addr_low == 1 && seen_first.exists(entry.s1_tag)) begin
            resp.io_ptw_resp_bits_s1_valididx_0 = 1;
            resp.io_ptw_resp_bits_s1_ppn_low_0 = 0;
            `uvm_info("SECTOR_PAIR", $sformatf("tag=%h valididx=03 pteidx=02",entry.s1_tag), UVM_LOW)
        end
    endfunction
endclass

class memblock_sector_line_main_sequence extends memblock_dcache_release_queue_line_main_sequence;
    `uvm_object_utils(memblock_sector_line_main_sequence)

    function new(string name = "memblock_sector_line_main_sequence");
        super.new(name);
    endfunction

    local function void add_access(int unsigned key, bit store, int unsigned offset, int unsigned delay_ticks);
        main_control_transaction tr;
        tr = main_control_transaction::type_id::create($sformatf("sector_%0d", key));
        tr.robIdx_value = MEMBLOCK_ROB_VALUE_W'(key);
        tr.src_0 = 64'h8000_0000 + 64'(offset);
        tr.delay = delay_ticks;
        tr.boundary_profile = MEMBLOCK_BOUNDARY_PROFILE_ALIGNED;
        tr.boundary_size_bytes = 8;
        if (store) begin
            tr.op_class = MEMBLOCK_OP_CLASS_STORE;
            tr.std_data_override_valid[0] = 1;
            tr.std_data_override[0] = 64'h1234_5678;
            apply_op_class_template(tr, MEMBLOCK_LSUOP_SD);
        end else begin
            tr.op_class = MEMBLOCK_OP_CLASS_INT_LOAD;
            apply_op_class_template(tr, MEMBLOCK_LSUOP_LD);
        end
        set_manual_main_transaction(key, tr);
    endfunction

    // 两个扇区各预热 A、B，随后在 A 上发射多笔独立访问。
    virtual task build_main_table();
        ensure_dispatch_runtime_helpers();
        if (seq_csr_common::get_main_trans_num() != 10 ||
            !seq_csr_common::get_main_mem_ranges_en() || !seq_csr_common::get_l2tlb_seq_en() ||
            memblock_sync_pkg::get_control_worker_topology_mode() !=
                memblock_sync_pkg::MEMBLOCK_CONTROL_TOPOLOGY_DISABLED)
            `uvm_fatal(get_type_name(), "sector test requires 10 accesses and static translation")
        clear_manual_main_table();
        add_access(0, 0, 'h0000, 0);
        add_access(1, 1, 'h8000, 0);
        add_access(2, 0, 'h1000, 128);
        add_access(3, 1, 'h9000, 128);
        for (int i = 0; i < 3; i++)
            add_access(4+i, 0, 64*(i+1), 256);
        for (int i = 0; i < 2; i++)
            add_access(7+i, 1, 'h8000+64*(i+1), 384);
        add_access(9, 0, 'h0040, 640);
        finish_pressure_main_table();
    endtask
endclass

`endif
