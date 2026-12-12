`ifndef MEMBLOCK_SQ_EXCEPTION_LINE_MAIN_SEQUENCE_SV
`define MEMBLOCK_SQ_EXCEPTION_LINE_MAIN_SEQUENCE_SV

class memblock_sq_exception_line_main_sequence extends memblock_main_dispatch_auto_build_main_table_base_sequence;
    `uvm_object_utils(memblock_sq_exception_line_main_sequence)

    function new(string name = "memblock_sq_exception_line_main_sequence");
        super.new(name);
    endfunction

    // 抽象职责：选择已驻留试点或同拍专项，不改变其它真实访存服务。
    protected virtual function bit use_overlap();
        return 1'b0;
    endfunction

    // 抽象职责：按模式构建 MMIO Store 及较年轻的地址故障，供原 issue/commit 消费。
    virtual task build_main_table();
        main_control_transaction st;
        int unsigned rob_start;
        int unsigned count;
        int unsigned overlap_delay;
        bit overlap;

        ensure_dispatch_runtime_helpers();
        overlap = use_overlap();
        count = seq_csr_common::get_main_trans_num();
        overlap_delay = 0;
        rob_start = seq_csr_common::get_rob_start_fixed_value();
        if ((count != 2 && !(overlap && count == 3)) ||
            !seq_csr_common::get_rob_start_fixed_en() ||
            !(rob_start inside {0, MEMBLOCK_ROB_SIZE - 1})) begin
            `uvm_fatal(get_type_name(), "SQ exception Line requires two stores, or three for overlap, at a fixed ROB start")
        end
        if (overlap) begin
            // 只在场景构造时抽一次延时。D 固定延时，seed 扫描两路真正到达比较级的相对拍。
            if (!std::randomize(overlap_delay) with { overlap_delay inside {[46:62]}; }) begin
                `uvm_fatal(get_type_name(), "failed to select SQ overlap delay")
            end
            `uvm_info("SQ_EXCEPTION_OVERLAP", $sformatf("resident=%0b late_sta_delay=%0d", count == 3, overlap_delay), UVM_LOW)
        end

        clear_manual_main_table();
        for (int unsigned i = 0; i < count; i++) begin
            st = main_control_transaction::type_id::create($sformatf("sq_exception_sd_%0d", i));
            st.op_class = MEMBLOCK_OP_CLASS_STORE;
            st.robIdx_flag = (rob_start + i >= MEMBLOCK_ROB_SIZE);
            st.robIdx_value = MEMBLOCK_ROB_VALUE_W'((rob_start + i) % MEMBLOCK_ROB_SIZE);
            st.imm = 0;
            st.delay = (overlap && i == count - 1) ? overlap_delay : 0;
            st.std_delay_override_valid = (overlap && i == count - 1);
            st.std_delay_override = 0;
            st.boundary_profile = MEMBLOCK_BOUNDARY_PROFILE_ALIGNED;
            st.boundary_size_bytes = 8;
            st.std_data_override_valid[0] = 1'b1;
            case (i)
                0: begin
                    st.src_0 = 64'h0000_0000_8000_1008;
                    st.std_data_override[0] = 64'h1234_5678_aabb_ccdd;
                end
                1: begin
                    st.src_0 = 64'h0000_4000_8000_3000;
                    st.std_data_override[0] = 64'h0fed_cba9_8765_4321;
                end
                2: begin
                    st.src_0 = 64'h0000_4000_8000_4000;
                    st.std_data_override[0] = 64'hcafe_8ace_1357_2468;
                end
                default: `uvm_fatal(get_type_name(), "unexpected SQ exception Line store ordinal")
            endcase
            apply_op_class_template(st, MEMBLOCK_LSUOP_SD);
            set_manual_main_transaction(i, st);
        end
        import_manual_main_table();
        check_main_table_control_policy(get_type_name());
    endtask
endclass : memblock_sq_exception_line_main_sequence

class memblock_sq_exception_overlap_line_main_sequence extends memblock_sq_exception_line_main_sequence;
    `uvm_object_utils(memblock_sq_exception_overlap_line_main_sequence)

    function new(string name = "memblock_sq_exception_overlap_line_main_sequence");
        super.new(name);
    endfunction

    protected virtual function bit use_overlap();
        return 1'b1;
    endfunction
endclass : memblock_sq_exception_overlap_line_main_sequence

`endif
