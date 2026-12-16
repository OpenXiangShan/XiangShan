`ifndef MEMBLOCK_DCACHE_STORE_MERGE_LINE_MAIN_SEQUENCE_SV
`define MEMBLOCK_DCACHE_STORE_MERGE_LINE_MAIN_SEQUENCE_SV

class memblock_dcache_store_merge_line_main_sequence extends memblock_dcache_release_queue_line_main_sequence;
    `uvm_object_utils(memblock_dcache_store_merge_line_main_sequence)

    // 周期生产者关闭，专项只借用间隔作为运行中唯一一次排空的相对拍号。
    local int unsigned flush_cycle;
    local bit flush_sent;

    function new(string name = "memblock_dcache_store_merge_line_main_sequence");
        super.new(name);
    endfunction

    // 建立同页自然对齐访问。目标 Store 与旁路 Load 分处同一行的不同半行。
    local function void add_access(int unsigned key, int unsigned offset,
                                   int unsigned delay_ticks, bit is_store = 0);
        main_control_transaction tr;
        tr = main_control_transaction::type_id::create($sformatf("merge_%0d", key));
        tr.robIdx_value = MEMBLOCK_ROB_VALUE_W'(key);
        tr.src_0 = 64'h8000_0000 + 64'(offset);
        tr.delay = delay_ticks;
        tr.boundary_profile = MEMBLOCK_BOUNDARY_PROFILE_ALIGNED;
        tr.boundary_size_bytes = 8;
        if (is_store) begin
            tr.op_class = MEMBLOCK_OP_CLASS_STORE;
            tr.std_data_override_valid[0] = 1;
            tr.std_data_override[0] = 64'hd310_2718_aa55_5aa5;
            apply_op_class_template(tr, MEMBLOCK_LSUOP_SD);
        end else begin
            tr.op_class = MEMBLOCK_OP_CLASS_INT_LOAD;
            apply_op_class_template(tr, MEMBLOCK_LSUOP_LD);
        end
        set_manual_main_transaction(key, tr);
    endfunction

    // 暖翻译后先提交 SD，再用独立冷行占用低槽，最后读回 SD 的字。
    virtual task build_main_table();
        int unsigned count;
        ensure_dispatch_runtime_helpers();
        count = seq_csr_common::get_main_trans_num();
        flush_cycle = seq_csr_common::get_flushsb_request_cycle();
        if (!(count inside {[4:18]}) || !(flush_cycle inside {[150:310]}) ||
            seq_csr_common::get_main_vaddr_base() != 64'h8000_0000 ||
            !seq_csr_common::get_main_mem_ranges_en() || !seq_csr_common::get_l2tlb_seq_en() ||
            seq_csr_common::get_l2_probe_en() || seq_csr_common::get_flushsb_seq_en() ||
            memblock_sync_pkg::get_control_worker_topology_mode() !=
                memblock_sync_pkg::MEMBLOCK_CONTROL_TOPOLOGY_DISABLED)
            `uvm_fatal(get_type_name(), "D3 requires 4..18 accesses, static translation and a single flush at cycle 150..310")
        clear_manual_main_table();
        flush_sent = 0;
        add_access(0, 0, 0);
        add_access(1, 'h40, 100, 1);
        for (int unsigned i = 0; i < count - 4; i++)
            add_access(i + 2, 'h100 + i * 64, 188);
        add_access(count - 2, 'h60, 220);
        add_access(count - 1, 'h40, 480);
        finish_pressure_main_table();
    endtask

    // 运行中只提交一次顶层 flushSb，终态检查及最终排空沿用压力用例。
    virtual function bit all_transactions_terminal_done();
        if (!flush_sent && data != null && data.main_table_ready &&
            !data.is_global_stop_requested() && !data.is_global_stop_prepare_requested() &&
            memblock_sync_pkg::get_dispatch_service_cycle() >= start_cycle + flush_cycle) begin
            data.push_flushsb_request();
            flush_sent = 1;
        end
        return super.all_transactions_terminal_done();
    endfunction
endclass

`endif
