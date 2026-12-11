`ifndef MEMBLOCK_LSQ_ADDR_WAIT_LINE_MAIN_SEQUENCE_SV
`define MEMBLOCK_LSQ_ADDR_WAIT_LINE_MAIN_SEQUENCE_SV

// 只构造两条合法标量访存并申请一次收尾排空，复用真实 issue/commit/检查。
class memblock_lsq_addr_wait_line_main_sequence extends memblock_main_dispatch_auto_build_main_table_base_sequence;
    `uvm_object_utils(memblock_lsq_addr_wait_line_main_sequence)
    local bit drain_requested;
    local longint unsigned start_cycle;

    function new(string name = "memblock_lsq_addr_wait_line_main_sequence");
        super.new(name);
    endfunction

    // 抽象职责：为固定场景初始化主表并复用真实访存服务循环。
    virtual task build_main_table();
        ensure_dispatch_runtime_helpers();
        if (memblock_sync_pkg::get_control_worker_topology_mode() !=
                memblock_sync_pkg::MEMBLOCK_CONTROL_TOPOLOGY_DISABLED ||
            seq_csr_common::get_flushsb_seq_en())
            `uvm_fatal(get_type_name(), "LSQ wait test requires static Sv39 and periodic flushSb disabled")
        clear_manual_main_table();
        populate_wait_transactions();
        import_manual_main_table();
        check_main_table_control_policy(get_type_name());
        drain_requested = 0;
        start_cycle = memblock_sync_pkg::get_dispatch_service_cycle();
    endtask

    // 抽象职责：生成一个较老、地址迟到的 SD 及其同址年轻 LD。
    protected virtual function void populate_wait_transactions();
        main_control_transaction st, ld;

        if (seq_csr_common::get_mdp_load_wait_wt() != 100)
            `uvm_fatal(get_type_name(), "address-wait test requires MDP wait=100")
        st = main_control_transaction::type_id::create("older_sd");
        st.op_class = MEMBLOCK_OP_CLASS_STORE;
        st.src_0 = 64'h8000_1000;
        st.delay = 64;
        st.std_data_override_valid[0] = 1'b1;
        st.std_data_override[0] = 64'h1234_5678_aabb_ccdd;
        apply_op_class_template(st, MEMBLOCK_LSUOP_SD);
        set_manual_main_transaction(0, st);
        ld = main_control_transaction::type_id::create("younger_ld");
        ld.op_class = MEMBLOCK_OP_CLASS_INT_LOAD;
        ld.robIdx_value = 1;
        ld.src_0 = st.src_0;
        apply_op_class_template(ld, MEMBLOCK_LSUOP_LD);
        set_manual_main_transaction(1, ld);
    endfunction

    // 全部合法访存退休后，只入队一次顶层 flushSb；监控和结束条件仍由父类处理。
    virtual function bit all_transactions_terminal_done();
        if (data != null && data.main_table_ready) begin
            if (!drain_requested && data.transaction_done()) begin
                data.push_flushsb_request();
                drain_requested = 1;
            end
            if (memblock_sync_pkg::get_dispatch_service_cycle() > start_cycle + 16000)
                `uvm_fatal(get_type_name(), "address-wait test did not reach normal drain within 16000 service cycles")
        end
        return super.all_transactions_terminal_done();
    endfunction
endclass

class memblock_lsq_data_wait_line_main_sequence extends memblock_lsq_addr_wait_line_main_sequence;
    `uvm_object_utils(memblock_lsq_data_wait_line_main_sequence)

    function new(string name = "memblock_lsq_data_wait_line_main_sequence");
        super.new(name);
    endfunction

    // 抽象职责：预热同页，再使年轻 Load 落在普通 Store 的 STA/STD 间隔内。
    protected virtual function void populate_wait_transactions();
        const bit [63:0] addr = 64'h8000_1000;
        main_control_transaction tr;

        if (seq_csr_common::get_mdp_load_wait_wt() != 0)
            `uvm_fatal(get_type_name(), "data-wait test requires MDP wait=0")
        tr = main_control_transaction::type_id::create("warmup_ld");
        tr.op_class = MEMBLOCK_OP_CLASS_INT_LOAD;
        tr.src_0 = addr;
        apply_op_class_template(tr, MEMBLOCK_LSUOP_LD);
        set_manual_main_transaction(0, tr);

        tr = main_control_transaction::type_id::create("older_sd");
        tr.op_class = MEMBLOCK_OP_CLASS_STORE;
        tr.robIdx_value = 1;
        tr.src_0 = addr;
        tr.delay = 64;
        tr.std_delay_override_valid = 1'b1;
        tr.std_delay_override = 512;
        tr.std_data_override_valid[0] = 1'b1;
        tr.std_data_override[0] = 64'h0fed_cba9_8765_4321;
        apply_op_class_template(tr, MEMBLOCK_LSUOP_SD);
        set_manual_main_transaction(1, tr);

        for (int unsigned i = 2; i < 14; i++) begin
            tr = main_control_transaction::type_id::create($sformatf("younger_ld_%0d", i));
            tr.op_class = MEMBLOCK_OP_CLASS_INT_LOAD;
            tr.robIdx_value = MEMBLOCK_ROB_VALUE_W'(i);
            tr.src_0 = addr;
            tr.delay = 256;
            apply_op_class_template(tr, MEMBLOCK_LSUOP_LD);
            set_manual_main_transaction(i, tr);
        end
    endfunction
endclass
`endif
