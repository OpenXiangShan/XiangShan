`ifndef MEMBLOCK_DCACHE_RELEASE_QUEUE_LINE_MAIN_SEQUENCE_SV
`define MEMBLOCK_DCACHE_RELEASE_QUEUE_LINE_MAIN_SEQUENCE_SV

class memblock_dcache_release_queue_line_main_sequence extends memblock_main_dispatch_auto_build_main_table_base_sequence;
    `uvm_object_utils(memblock_dcache_release_queue_line_main_sequence)

    localparam int unsigned SET_COUNT = 24;
    localparam int unsigned ROUND_COUNT = 6;
    localparam int unsigned REQUEST_COUNT = SET_COUNT * ROUND_COUNT;
    protected bit drain_requested;
    protected longint unsigned start_cycle;

    function new(string name = "memblock_dcache_release_queue_line_main_sequence");
        super.new(name);
    endfunction

    // 根据 round/set 填入一笔压力 Store。ROB 偏移仅影响表位置，数据图样沿用 D6。
    protected function void add_pressure_store(int unsigned round_idx,
                                               int unsigned set_idx,
                                               int unsigned rob_offset);
        int unsigned pattern_idx;
        int unsigned key;
        main_control_transaction st;

        pattern_idx = round_idx * SET_COUNT + set_idx;
        key = rob_offset + pattern_idx;
        st = main_control_transaction::type_id::create($sformatf("release_queue_sd_%0d", key));
        st.op_class = MEMBLOCK_OP_CLASS_STORE;
        st.robIdx_value = MEMBLOCK_ROB_VALUE_W'(key);
        st.src_0 = 64'h8000_0000 + (64'(round_idx) << 14) + (64'(set_idx) << 6);
        st.std_data_override_valid[0] = 1'b1;
        st.std_data_override[0] = 64'hbacc_0000_0000_0000 | 64'(pattern_idx);
        apply_op_class_template(st, MEMBLOCK_LSUOP_SD);
        set_manual_main_transaction(key, st);
    endfunction

    protected task finish_pressure_main_table();
        import_manual_main_table();
        check_main_table_control_policy(get_type_name());
        drain_requested = 0;
        start_cycle = memblock_sync_pkg::get_dispatch_service_cycle();
    endtask

    // 抽象职责：按组轮转排列真实 Store，前四轮填充，后两轮触发脏行替换。
    virtual task build_main_table();
        ensure_dispatch_runtime_helpers();
        if (seq_csr_common::get_main_trans_num() != REQUEST_COUNT ||
            memblock_sync_pkg::get_control_worker_topology_mode() !=
                memblock_sync_pkg::MEMBLOCK_CONTROL_TOPOLOGY_DISABLED ||
            seq_csr_common::get_flushsb_seq_en())
            `uvm_fatal(get_type_name(), "release-queue Line scenario requires 144 transactions, static Sv39 and periodic flushSb disabled")

        clear_manual_main_table();
        for (int unsigned round_idx = 0; round_idx < ROUND_COUNT; round_idx++) begin
            for (int unsigned set_idx = 0; set_idx < SET_COUNT; set_idx++) begin
                add_pressure_store(round_idx, set_idx, 0);
            end
        end
        finish_pressure_main_table();
    endtask

    // 抽象职责：保持普通退休检查，所有事务终态后请求一次真实 SBuffer 排空。
    virtual function bit all_transactions_terminal_done();
        if (data != null && data.main_table_ready) begin
            if (!drain_requested && data.transaction_done()) begin
                drain_requested = 1;
                data.push_flushsb_request();
            end
            if (memblock_sync_pkg::get_dispatch_service_cycle() > start_cycle + 20000)
                `uvm_fatal(get_type_name(), "DCache pressure Line scenario did not complete within 20000 service cycles")
        end
        return super.all_transactions_terminal_done();
    endfunction
endclass

`endif
