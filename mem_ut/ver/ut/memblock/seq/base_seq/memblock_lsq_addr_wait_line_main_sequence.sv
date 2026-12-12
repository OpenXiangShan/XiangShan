`ifndef MEMBLOCK_LSQ_ADDR_WAIT_LINE_MAIN_SEQUENCE_SV
`define MEMBLOCK_LSQ_ADDR_WAIT_LINE_MAIN_SEQUENCE_SV

// 构造有限的标量等待场景，复用真实 issue/commit/检查及一次收尾排空。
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

    // 抽象职责：向主表追加指定数量、依赖同一物理地址的年轻 LD。
    protected function void append_wait_loads(int unsigned first, int unsigned total,
                                               bit [63:0] addr, int unsigned base_delay,
                                               bit stagger);
        for (int unsigned i = first; i < total; i++) begin
            main_control_transaction ld;
            ld = main_control_transaction::type_id::create($sformatf("younger_ld_%0d", i));
            ld.op_class = MEMBLOCK_OP_CLASS_INT_LOAD;
            ld.robIdx_value = MEMBLOCK_ROB_VALUE_W'(i);
            ld.src_0 = addr;
            ld.delay = base_delay + ((stagger && ((i - first) % 9 == 8)) ? 6 : 0);
            apply_op_class_template(ld, MEMBLOCK_LSUOP_LD);
            set_manual_main_transaction(i, ld);
        end
    endfunction

    // 抽象职责：为两组 LD 提供中间填位，使两个等待目标分别落到 LDA0 和 LDA2。
    protected function void append_fill_load(int unsigned key, bit [63:0] addr,
                                              int unsigned delay_ticks, int unsigned pri);
        main_control_transaction ld;
        ld = main_control_transaction::type_id::create($sformatf("fill_case_ld_%0d", key));
        ld.op_class = MEMBLOCK_OP_CLASS_INT_LOAD;
        ld.robIdx_value = MEMBLOCK_ROB_VALUE_W'(key);
        ld.src_0 = addr;
        ld.delay = delay_ticks;
        ld.send_pri = pri;
        apply_op_class_template(ld, MEMBLOCK_LSUOP_LD);
        set_manual_main_transaction(key, ld);
    endfunction

    // 抽象职责：构建 9 笔试点主表，只改变场景操作数、顺序和首发时刻。
    protected function void populate_middle_fill(bit data_wait);
        const bit [63:0] target_addr = 64'h8000_1000;
        const bit [63:0] fill_addr = 64'h8000_1048;
        main_control_transaction st;

        if (seq_csr_common::get_load_pip_num_limit() != 3)
            `uvm_fatal(get_type_name(), "middle fill requires LDA=3")
        append_fill_load(0, fill_addr, 0, 0);
        append_fill_load(1, target_addr, 16, 0);
        // 延迟只给出各组最早可发窗口，组内对齐由专项 issue sequence 负责。
        append_fill_load(2, fill_addr, 256, 50);
        append_fill_load(3, fill_addr, 384, 50);

        st = main_control_transaction::type_id::create("fill_case_sd");
        st.op_class = MEMBLOCK_OP_CLASS_STORE;
        st.robIdx_value = 4;
        st.src_0 = target_addr;
        st.delay = data_wait ? 64 : 768;
        st.std_delay_override_valid = data_wait;
        st.std_delay_override = 1024;
        st.std_data_override_valid[0] = 1'b1;
        st.std_data_override[0] = 64'h1234_5678_aabb_ccdd;
        apply_op_class_template(st, MEMBLOCK_LSUOP_SD);
        set_manual_main_transaction(4, st);

        append_fill_load(5, target_addr, 256, 90);
        append_fill_load(6, target_addr, 256, 10);
        append_fill_load(7, target_addr, 384, 90);
        append_fill_load(8, target_addr, 384, 10);
    endfunction

    // 抽象职责：生成一个较老、地址迟到的 SD 及同址年轻 LD。
    protected virtual function void populate_wait_transactions();
        main_control_transaction st;
        int unsigned total = seq_csr_common::get_main_trans_num();
        bit extended_window = total inside {32, 68};

        if (seq_csr_common::get_mdp_load_wait_wt() != 100 || (!(total inside {2, 9}) && !extended_window))
            `uvm_fatal(get_type_name(), "address-wait test requires MDP wait=100 and MAIN_TRANS_NUM=2/9/32/68")
        if (total == 9) begin
            populate_middle_fill(1'b0);
            return;
        end
        st = main_control_transaction::type_id::create("older_sd");
        st.op_class = MEMBLOCK_OP_CLASS_STORE;
        st.src_0 = 64'h8000_1000;
        st.delay = extended_window ? 768 : 64;
        st.std_data_override_valid[0] = 1'b1;
        st.std_data_override[0] = 64'h1234_5678_aabb_ccdd;
        apply_op_class_template(st, MEMBLOCK_LSUOP_SD);
        set_manual_main_transaction(0, st);
        append_wait_loads(1, total, st.src_0, extended_window ? 256 : 0, extended_window);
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
        int unsigned total = seq_csr_common::get_main_trans_num();
        bit extended_window = total inside {32, 68};

        if (seq_csr_common::get_mdp_load_wait_wt() != 0 ||
            (!(total inside {2, 9, 14}) && !extended_window))
            `uvm_fatal(get_type_name(), "data-wait test requires MDP wait=0 and MAIN_TRANS_NUM=2/9/14/32/68")
        if (total == 9) begin
            populate_middle_fill(1'b1);
            return;
        end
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
        tr.std_delay_override = extended_window ? 1024 : 512;
        tr.std_data_override_valid[0] = 1'b1;
        tr.std_data_override[0] = 64'h0fed_cba9_8765_4321;
        apply_op_class_template(tr, MEMBLOCK_LSUOP_SD);
        set_manual_main_transaction(1, tr);

        append_wait_loads(2, extended_window ? total : 14, addr, 256, extended_window);
    endfunction
endclass
class memblock_lsq_adjacent_mask_line_main_sequence extends memblock_lsq_addr_wait_line_main_sequence;
    `uvm_object_utils(memblock_lsq_adjacent_mask_line_main_sequence)

    function new(string name = "memblock_lsq_adjacent_mask_line_main_sequence");
        super.new(name);
    endfunction

    // 抽象职责：构造一个共同阻塞 Store 和两个相邻 Replay 入口的首次发射组。
    protected virtual function void populate_wait_transactions();
        const bit [63:0] target_addr = 64'h8000_1000;
        int unsigned mdp_wait = seq_csr_common::get_mdp_load_wait_wt();
        main_control_transaction st;

        if (seq_csr_common::get_main_trans_num() != 9 ||
            seq_csr_common::get_load_pip_num_limit() != 3 || !(mdp_wait inside {0, 100}))
            `uvm_fatal(get_type_name(), "adjacent-mask test requires MAIN_TRANS_NUM=9, LDA=3, MDP wait=0/100")
        for (int unsigned uid = 0; uid < 3; uid++)
            append_fill_load(uid, target_addr, uid * 16, 0);

        st = main_control_transaction::type_id::create("adjacent_case_sd");
        st.op_class = MEMBLOCK_OP_CLASS_STORE;
        st.robIdx_value = 3;
        st.src_0 = target_addr;
        st.delay = (mdp_wait == 0) ? 64 : 768;
        st.std_delay_override_valid = (mdp_wait == 0);
        st.std_delay_override = 1024;
        st.std_data_override_valid[0] = 1'b1;
        st.std_data_override[0] = 64'h1234_5678_aabb_ccdd;
        apply_op_class_template(st, MEMBLOCK_LSUOP_SD);
        set_manual_main_transaction(3, st);

        for (int unsigned uid = 4; uid < 9; uid++)
            append_fill_load(uid, target_addr, (uid < 7) ? 256 : 384, 0);
    endfunction
endclass

typedef struct packed {
    memblock_uid_t first_uid;
    memblock_uid_t store_uid;
    memblock_uid_t end_uid;
    bit [2:0] mask;
} memblock_lsq_sweep_wave_t;

// 抽象职责：同一份确定性的批布局供建表和发射消费。末 UID 为开区间。
class memblock_lsq_replay_sweep_layout;
    static function bit get_phase_pad(input int unsigned total, input bit [2:0] mask,
                                      output int unsigned pad);
        pad = 0;
        case (mask)
            3'b101: begin
                if (total inside {18, 142, 146}) return 1'b1;
                if (total inside {20, 144}) begin pad = 1; return 1'b1; end
            end
            3'b111: begin
                if (total inside {18, 98}) return 1'b1;
                if (total inside {20, 100}) begin pad = 1; return 1'b1; end
                if (total inside {22, 102}) begin pad = 2; return 1'b1; end
            end
            3'b011: begin
                if (total inside {14, 107, 110}) return 1'b1;
                if (total inside {16, 109, 112}) begin pad = 1; return 1'b1; end
            end
            3'b001: begin
                if (total inside {10, 72}) return 1'b1;
            end
            default: ;
        endcase
        return 1'b0;
    endfunction

    // 每个预置单笔批只有 SD/LD，可按真实分配改变后续组的空槽相位。
    static function memblock_lsq_sweep_wave_t describe_wave(input memblock_uid_t first_uid,
                                                            input int unsigned pad,
                                                            input bit [2:0] sweep_mask);
        memblock_lsq_sweep_wave_t wave_desc;
        int unsigned width;
        wave_desc.first_uid = first_uid;
        wave_desc.mask = (first_uid < (2 + 2 * pad)) ? 3'b001 : sweep_mask;
        wave_desc.store_uid = (wave_desc.mask == 3'b101) ? first_uid + 1 : first_uid;
        case (wave_desc.mask)
            3'b001: width = 1;
            3'b011, 3'b101: width = 2;
            3'b111: width = 3;
            default: width = 0;
        endcase
        wave_desc.end_uid = wave_desc.store_uid + width + 1;
        return wave_desc;
    endfunction

    static function void get_issue_group(input memblock_lsq_sweep_wave_t wave_desc,
                                         output memblock_uid_t group_uids[$]);
        group_uids.delete();
        for (int unsigned lane = 0; lane < 3; lane++) begin
            if (wave_desc.mask[lane]) begin
                group_uids.push_back(wave_desc.store_uid + group_uids.size() + 1 -
                                     ((wave_desc.mask == 3'b101 && lane == 2) ? 1 : 0));
            end else if (wave_desc.mask == 3'b101 && lane == 1) begin
                group_uids.push_back(wave_desc.first_uid);
            end
        end
    endfunction
endclass

class memblock_lsq_replay_sweep_main_sequence extends memblock_lsq_addr_wait_line_main_sequence;
    `uvm_object_utils(memblock_lsq_replay_sweep_main_sequence)

    // 由专项 vseq 启动前设置，决定每批的目标组型，不改变公共 cfg。
    bit [2:0] sweep_mask;

    function new(string name = "memblock_lsq_replay_sweep_main_sequence");
        super.new(name);
    endfunction

    // 抽象职责：一次建好可顺序退休的小批，每个阻塞 Store 只服务本批。
    protected virtual function void populate_wait_transactions();
        const bit [63:0] target_addr = 64'h8000_1000;
        const bit [63:0] fill_addr = 64'h8000_1048;
        int unsigned total = seq_csr_common::get_main_trans_num();
        int unsigned mdp_wait = seq_csr_common::get_mdp_load_wait_wt();
        int unsigned pad;
        memblock_uid_t first_uid;

        if (!memblock_lsq_replay_sweep_layout::get_phase_pad(total, sweep_mask, pad) ||
            seq_csr_common::get_load_pip_num_limit() != 3 || !(mdp_wait inside {0, 100}))
            `uvm_fatal(get_type_name(),
                       $sformatf("invalid Replay sweep mask=%03b requests=%0d, requires LDA=3 and MDP 0/100",
                                 sweep_mask, total))
        append_fill_load(0, fill_addr, 0, 0);
        append_fill_load(1, target_addr, 16, 0);
        first_uid = 2;
        while (first_uid < total) begin
            memblock_lsq_sweep_wave_t wave_desc;
            main_control_transaction st;
            wave_desc = memblock_lsq_replay_sweep_layout::describe_wave(first_uid, pad, sweep_mask);
            if (wave_desc.mask == 3'b101)
                append_fill_load(first_uid, fill_addr, 0, 0);
            st = main_control_transaction::type_id::create($sformatf("sweep_sd_%0d", wave_desc.store_uid));
            st.op_class = MEMBLOCK_OP_CLASS_STORE;
            st.robIdx_value = MEMBLOCK_ROB_VALUE_W'(wave_desc.store_uid);
            st.src_0 = target_addr;
            st.delay = 0;
            st.std_data_override_valid[0] = 1'b1;
            st.std_data_override[0] = 64'h1234_5678_aabb_ccdd ^ 64'(wave_desc.store_uid);
            apply_op_class_template(st, MEMBLOCK_LSUOP_SD);
            set_manual_main_transaction(wave_desc.store_uid, st);
            for (memblock_uid_t uid = wave_desc.store_uid + 1; uid < wave_desc.end_uid; uid++)
                append_fill_load(uid, target_addr, 0, 0);
            first_uid = wave_desc.end_uid;
        end
    endfunction
endclass

`endif
