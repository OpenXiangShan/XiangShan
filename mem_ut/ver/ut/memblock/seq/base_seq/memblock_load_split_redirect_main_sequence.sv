`ifndef MEMBLOCK_LOAD_SPLIT_REDIRECT_MAIN_SEQUENCE_SV
`define MEMBLOCK_LOAD_SPLIT_REDIRECT_MAIN_SEQUENCE_SV

class memblock_load_split_redirect_main_sequence extends memblock_main_dispatch_auto_build_main_table_base_sequence;
    `uvm_object_utils(memblock_load_split_redirect_main_sequence)

    local int unsigned intent_id;
    local bit accepted;

    function new(string name = "memblock_load_split_redirect_main_sequence");
        super.new(name);
    endfunction

    // 唯一一笔队首 LD 跨越两个缓存行，冲刷后以同一 UID 重新入队。
    virtual task build_main_table();
        main_control_transaction ld;
        ensure_dispatch_runtime_helpers();
        if (seq_csr_common::get_main_trans_num() != 1 ||
            !seq_csr_common::get_rob_start_fixed_en() ||
            seq_csr_common::get_rob_start_fixed_value() != 0)
            `uvm_fatal(get_type_name(), "split redirect requires a single ROB 0 load")
        intent_id = 0;
        accepted = 0;
        clear_manual_main_table();
        ld = main_control_transaction::type_id::create("split_head");
        ld.op_class = MEMBLOCK_OP_CLASS_INT_LOAD;
        ld.src_0 = 64'h8000_207c;
        ld.boundary_profile = MEMBLOCK_BOUNDARY_PROFILE_CROSS_CACHELINE_SAME_4K;
        ld.boundary_size_bytes = 8;
        apply_op_class_template(ld, MEMBLOCK_LSUOP_LD);
        set_manual_main_transaction(0, ld);
        import_manual_main_table();
        check_main_table_control_policy(get_type_name());
    endtask

    // 只读观察驻留窗口，通过公共后端仲裁向 MemBlock 顶层发送一次 flushItself。
    local function void request_split_redirect();
        uvm_hdl_data_t resident;
        status_transaction head;
        memblock_redirect_payload_t redirect;
        head = data.get_status(0);
        if (!head.active || !head.active_lq_mapped || !head.load_dispatched)
            return;
        if (!uvm_hdl_read("top_tb.U_MEMBLOCK.inner_loadMisalignBuffer.req_valid", resident))
            `uvm_fatal(get_type_name(), "missing split load occupancy signal")
        if (resident[0] !== 1'b1)
            return;
        redirect = '{default:'0};
        redirect.valid = 1;
        redirect.flush_itself = 1;
        redirect.level = 1;
        redirect.rob_key = head.get_rob_key();
        if (!data.submit_redirect_intent(0, redirect, intent_id))
            `uvm_fatal(get_type_name(), "split redirect request rejected")
    endfunction

    // 只消费本用例的批准通知。取消计数和重发仍由公共路径对账。
    virtual function bit all_transactions_terminal_done();
        bit done;
        if (!accepted && data.main_table_ready && !data.is_global_stop_requested()) begin
            if (intent_id == 0)
                request_split_redirect();
            else if (data.consume_redirect_intent_canceled(intent_id))
                `uvm_fatal(get_type_name(), "split redirect canceled")
            else if (data.consume_redirect_intent_accepted(intent_id)) begin
                accepted = 1;
                `uvm_info(get_type_name(), "split head redirect accepted", UVM_LOW)
            end
        end
        done = super.all_transactions_terminal_done();
        if (done && (!accepted || data.cancel_reconcile_lq_nonzero_match_count == 0))
            `uvm_fatal(get_type_name(), "missing split load cancellation")
        return done;
    endfunction
endclass

`endif
