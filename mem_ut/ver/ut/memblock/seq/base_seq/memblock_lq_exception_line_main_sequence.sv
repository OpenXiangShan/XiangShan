`ifndef MEMBLOCK_LQ_EXCEPTION_LINE_MAIN_SEQUENCE_SV
`define MEMBLOCK_LQ_EXCEPTION_LINE_MAIN_SEQUENCE_SV

typedef enum { LQ_EXCEPTION_EMPTY, LQ_EXCEPTION_KEEP, LQ_EXCEPTION_REPLACE } memblock_lq_exception_line_mode_e;

class memblock_lq_exception_line_main_sequence extends memblock_main_dispatch_auto_build_main_table_base_sequence;
    `uvm_object_utils(memblock_lq_exception_line_main_sequence)

    memblock_lq_exception_line_mode_e scenario_mode = LQ_EXCEPTION_EMPTY;

    function new(string name = "memblock_lq_exception_line_main_sequence");
        super.new(name);
    endfunction

    // 抽象职责：放置一个延迟的队首 Store、一条真实 NC Load 和最多两条地址故障 Load。
    virtual task build_main_table();
        int unsigned count;
        int unsigned rob_start;
        int unsigned overlap_delay;
        int unsigned overlap_center;
        int unsigned nc_index;
        main_control_transaction tr;

        ensure_dispatch_runtime_helpers();
        count = (scenario_mode == LQ_EXCEPTION_EMPTY) ? 3 : 4;
        nc_index = (scenario_mode == LQ_EXCEPTION_KEEP) ? 2 : 1;
        rob_start = seq_csr_common::get_rob_start_fixed_value();
        if (seq_csr_common::get_main_trans_num() != count ||
            !seq_csr_common::get_rob_start_fixed_en() ||
            !(rob_start inside {0, MEMBLOCK_ROB_SIZE - 2, MEMBLOCK_ROB_SIZE - 1})) begin
            `uvm_fatal(get_type_name(), "LQ exception Line scenario requires its fixed transaction count and ROB start")
        end
        // N 先发射并等待 D；留给 E 提前产生 PF 的窗口，再微调 F 的首次发射。
        overlap_center = (scenario_mode == LQ_EXCEPTION_REPLACE) ? 56 : 57;
        if (!std::randomize(overlap_delay) with {
            overlap_delay inside {[overlap_center - 3 : overlap_center + 3]};
        }) begin
            `uvm_fatal(get_type_name(), "failed to choose LQ overlap delay")
        end
        `uvm_info("LQ_EXCEPTION_OVERLAP", $sformatf("mode=%s late_lda_delay=%0d nc_ordinal=%0d",
            scenario_mode.name(), overlap_delay, nc_index), UVM_LOW)

        clear_manual_main_table();
        for (int unsigned i = 0; i < count; i++) begin
            tr = main_control_transaction::type_id::create($sformatf("lq_exception_%0d", i));
            tr.robIdx_flag = (rob_start + i >= MEMBLOCK_ROB_SIZE);
            tr.robIdx_value = MEMBLOCK_ROB_VALUE_W'((rob_start + i) % MEMBLOCK_ROB_SIZE);
            tr.imm = 0;
            tr.boundary_profile = MEMBLOCK_BOUNDARY_PROFILE_ALIGNED;
            tr.boundary_size_bytes = 8;
            if (i == 0) begin
                tr.op_class = MEMBLOCK_OP_CLASS_STORE;
                tr.src_0 = 64'h0000_4000_8000_2000;
                tr.delay = 320;
                tr.std_delay_override_valid = 1'b1;
                tr.std_delay_override = 0;
                tr.std_data_override_valid[0] = 1'b1;
                tr.std_data_override[0] = 64'h2468_ace0_1357_9bdf;
                apply_op_class_template(tr, MEMBLOCK_LSUOP_SD);
            end else begin
                tr.op_class = MEMBLOCK_OP_CLASS_INT_LOAD;
                tr.delay = (i == count - 1) ? overlap_delay : (i == nc_index) ? 0 : 12;
                tr.src_0 = (i == nc_index) ? 64'h0000_0000_8000_1008 :
                           (i == count - 1) ? 64'h0000_4000_8000_4000 : 64'h0000_4000_8000_3000;
                apply_op_class_template(tr, MEMBLOCK_LSUOP_LD);
            end
            set_manual_main_transaction(i, tr);
        end
        import_manual_main_table();
        check_main_table_control_policy(get_type_name());
    endtask
endclass : memblock_lq_exception_line_main_sequence

`endif
