`ifndef MEMBLOCK_LSQ_ADDR_WAIT_LINE_VSEQ_SV
`define MEMBLOCK_LSQ_ADDR_WAIT_LINE_VSEQ_SV

// 专用于 9 笔场景；复用公共 driver、握手续账和 replay，只改变首次发射的候选。
class memblock_lsq_middle_fill_issue_sequence extends memblock_issue_dispatch_base_sequence;
    `uvm_object_utils(memblock_lsq_middle_fill_issue_sequence)

    // L2 必须等 UID4 的 STA 正常写回；L1 保持主表定义的 STA 迟到窗口。
    bit wait_for_store_addr;
    // 相邻入口场景使用 UID3 的 Store，首发组三笔/两笔；缺省保持试点 101。
    bit adjacent_masks;

    function new(string name = "memblock_lsq_middle_fill_issue_sequence");
        super.new(name);
    endfunction

    // 抽象职责：从现有 issue queue 取出指定组的当代候选，按 LDA0/1/2 排列。
    // 仅 9 笔场景调用；最多检查 3 个指定 UID，各扫描最多 8 个 Load 队列项。
    protected function bit collect_first_loads(input memblock_uid_t group_uid[$],
                                               output memblock_issue_q_item_t group_items[$]);
        group_items.delete();
        foreach (group_uid[lane]) begin
            bit found;

            // 只要真实 fire 已留下 issue epoch，该 UID 后续的 replay 走普通仲裁。
            if (data.get_status(group_uid[lane]).load_issue_epoch != 0)
                continue;
            found = 1'b0;
            foreach (data.load_issue_q[idx]) begin
                if (data.load_issue_q[idx].uid == group_uid[lane] &&
                    issue_sched.is_issue_item_eligible(data.load_issue_q[idx])) begin
                    group_items.push_back(data.load_issue_q[idx]);
                    found = 1'b1;
                    break;
                end
            end
            if (!found) begin
                group_items.delete();
                return 1'b0;
            end
        end
        return 1'b1;
    endfunction

    // 抽象职责：用预热写回和组内共同就绪来控制首次 Load 发射；其余沿用普通行为。
    protected virtual function void select_dispatch_items(
        output memblock_issue_q_item_t load_items[$],
        output memblock_issue_q_item_t sta_items[$],
        output memblock_issue_q_item_t std_items[$]
    );
        memblock_uid_t first_group[$];
        memblock_uid_t second_group[$];
        memblock_uid_t store_uid;
        memblock_issue_q_item_t group_items[$];
        bit first_group_fired = 1'b1;

        if (adjacent_masks) begin
            first_group = '{4, 5, 6};
            second_group = '{7, 8};
            store_uid = 3;
        end else begin
            first_group = '{5, 2, 6};
            second_group = '{7, 3, 8};
            store_uid = 4;
        end
        super.select_dispatch_items(load_items, sta_items, std_items);
        foreach (first_group[lane]) begin
            if (data.get_status(first_group[lane]).load_issue_epoch == 0)
                first_group_fired = 1'b0;
        end

        // 删除两个专项组尚未真实 fire 的候选。预热及已有 fire 的重发保留普通仲裁。
        for (int idx = load_items.size() - 1; idx >= 0; idx--) begin
            if ((adjacent_masks ? (load_items[idx].uid inside {[4:8]}) :
                                  (load_items[idx].uid inside {2, 3, 5, 6, 7, 8})) &&
                data.get_status(load_items[idx].uid).load_issue_epoch == 0)
                load_items.delete(idx);
        end
        if (load_items.size() != 0 ||
            !data.get_status(0).load_writeback || !data.get_status(0).load_pass ||
            !data.get_status(1).load_writeback || !data.get_status(1).load_pass ||
            (adjacent_masks &&
             (!data.get_status(2).load_writeback || !data.get_status(2).load_pass)) ||
            (wait_for_store_addr &&
             (!data.get_status(store_uid).sta_writeback || !data.get_status(store_uid).sta_pass)))
            return;

        if (first_group_fired) begin
            if (!collect_first_loads(second_group, group_items))
                return;
        end else begin
            if (!collect_first_loads(first_group, group_items))
                return;
        end
        // 无暂停操作的选择入口不改变 issue epoch、LSQ 或 DUT 状态。
        // 部分握手时仅剩余未 fire UID 重试，实际是否三路同拍由各 lane 的握手日志证明。
        load_items = group_items;
        if (load_items.size() == 3)
            `uvm_info(get_type_name(),
                      $sformatf("LSQ first issue group lane0/1/2 uid=%0d/%0d/%0d",
                                load_items[0].uid, load_items[1].uid, load_items[2].uid),
                      UVM_LOW)
        if (adjacent_masks && load_items.size() == 2)
            `uvm_info(get_type_name(),
                      $sformatf("LSQ first issue group lane0/1 uid=%0d/%0d",
                                load_items[0].uid, load_items[1].uid),
                      UVM_LOW)
    endfunction
endclass

// 保留父类 responder 和真实接口所有者，只换专项主表与结束排空请求。
class memblock_lsq_addr_wait_line_vseq extends memblock_dispatch_real_smoke_vseq;
    `uvm_object_utils(memblock_lsq_addr_wait_line_vseq)

    function new(string name = "memblock_lsq_addr_wait_line_vseq");
        super.new(name);
    endfunction

    // 抽象职责：9 笔试点切换到组发射，其余请求规模保持原 producer。
    protected virtual task start_issue_dispatch_sequence();
        memblock_lsq_middle_fill_issue_sequence issue_seq;

        if (seq_csr_common::get_main_trans_num() != 9) begin
            super.start_issue_dispatch_sequence();
            return;
        end
        `uvm_create_on(issue_seq, p_sequencer.lintsissue_sqr)
        configure_middle_fill_issue(issue_seq);
        `uvm_send(issue_seq)
    endtask

    // 抽象职责：把场景自身的依赖种类传给本次发射 producer。
    protected virtual function void configure_middle_fill_issue(memblock_lsq_middle_fill_issue_sequence issue_seq);
        issue_seq.wait_for_store_addr = needs_store_addr_for_issue();
    endfunction

    protected virtual function bit needs_store_addr_for_issue();
        return 1'b0;
    endfunction

    virtual task start_main_dispatch_sequence();
        memblock_lsq_addr_wait_line_main_sequence main_seq;
        `uvm_do_on(main_seq, p_sequencer)
    endtask
endclass

class memblock_lsq_data_wait_line_vseq extends memblock_lsq_addr_wait_line_vseq;
    `uvm_object_utils(memblock_lsq_data_wait_line_vseq)

    function new(string name = "memblock_lsq_data_wait_line_vseq");
        super.new(name);
    endfunction

    protected virtual function bit needs_store_addr_for_issue();
        return 1'b1;
    endfunction

    // 抽象职责：保留真实发射与 responder，仅切换为地址先到、数据后到的固定主表。
    virtual task start_main_dispatch_sequence();
        memblock_lsq_data_wait_line_main_sequence main_seq;
        `uvm_do_on(main_seq, p_sequencer)
    endtask
endclass

class memblock_lsq_adjacent_mask_line_vseq extends memblock_lsq_addr_wait_line_vseq;
    `uvm_object_utils(memblock_lsq_adjacent_mask_line_vseq)

    function new(string name = "memblock_lsq_adjacent_mask_line_vseq");
        super.new(name);
    endfunction

    protected virtual function void configure_middle_fill_issue(memblock_lsq_middle_fill_issue_sequence issue_seq);
        issue_seq.adjacent_masks = 1'b1;
        issue_seq.wait_for_store_addr = (seq_csr_common::get_mdp_load_wait_wt() == 0);
    endfunction

    // 抽象职责：选择相邻入口试点的固定主表，其余 top-level 流程由父类提供。
    virtual task start_main_dispatch_sequence();
        memblock_lsq_adjacent_mask_line_main_sequence main_seq;
        `uvm_do_on(main_seq, p_sequencer)
    endtask
endclass

class memblock_lsq_replay_sweep_issue_sequence extends memblock_lsq_middle_fill_issue_sequence;
    `uvm_object_utils(memblock_lsq_replay_sweep_issue_sequence)

    // 由 vseq 在 start 前提供；每个实例只发送一种主批组型。
    bit [2:0] sweep_mask;
    // 最近一次终态前缀选定的批；必要时在新批重置 Store 释放时间。
    local memblock_lsq_sweep_wave_t current_wave;
    local longint unsigned release_store_cycle;
    local int unsigned phase_pad;
    local int unsigned total;
    localparam int unsigned PIPELINE_SETTLE_CYCLES = 8;

    function new(string name = "memblock_lsq_replay_sweep_issue_sequence");
        super.new(name);
    endfunction

    virtual task body();
        seq_csr_common::init();
        total = seq_csr_common::get_main_trans_num();
        if (!memblock_lsq_replay_sweep_layout::get_phase_pad(total, sweep_mask, phase_pad))
            `uvm_fatal(get_type_name(), "invalid Replay sweep phase configuration")
        current_wave = '{default:'0};
        release_store_cycle = 0;
        super.body();
    endtask

    // 抽象职责：只把当前批真实可发的候选送给 driver；其它批等待前缀前进。
    protected virtual function void select_dispatch_items(
        output memblock_issue_q_item_t load_items[$],
        output memblock_issue_q_item_t sta_items[$],
        output memblock_issue_q_item_t std_items[$]
    );
        memblock_uid_t prefix;
        memblock_uid_t group_uids[$];
        memblock_issue_q_item_t group_items[$];
        status_transaction store_status;
        longint unsigned now_cycle;
        bit group_fired;

        // 直接保留公共选择逻辑；父类 9 笔的布局不适用于 sweep。
        issue_sched.select_issue_candidates(load_items, sta_items, std_items);
        prefix = data.dispatch_progress.terminal_done_uid;
        if (prefix >= total)
            return;
        if (prefix < 2) begin
            for (int i = load_items.size() - 1; i >= 0; i--)
                if (load_items[i].uid >= 2)
                    load_items.delete(i);
            sta_items.delete();
            std_items.delete();
            return;
        end

        if (prefix >= current_wave.end_uid) begin
            current_wave = memblock_lsq_replay_sweep_layout::describe_wave(prefix, phase_pad, sweep_mask);
            release_store_cycle = 0;
        end
        memblock_lsq_replay_sweep_layout::get_issue_group(current_wave, group_uids);
        store_status = data.get_status(current_wave.store_uid);
        group_fired = 1'b1;
        foreach (group_uids[i])
            if (data.get_status(group_uids[i]).load_issue_epoch == 0)
                group_fired = 1'b0;
        now_cycle = memblock_sync_pkg::get_dispatch_service_cycle();
        if (group_fired && release_store_cycle == 0)
            release_store_cycle = now_cycle + PIPELINE_SETTLE_CYCLES;

        // 已完成真实首发的 Load 若需重发，继续走原仲裁。未首发者必须列入当前组。
        for (int i = load_items.size() - 1; i >= 0; i--)
            if (load_items[i].uid < current_wave.first_uid ||
                load_items[i].uid >= current_wave.end_uid ||
                data.get_status(load_items[i].uid).load_issue_epoch == 0)
                load_items.delete(i);
        for (int i = sta_items.size() - 1; i >= 0; i--)
            if (sta_items[i].uid != current_wave.store_uid ||
                (!wait_for_store_addr && (release_store_cycle == 0 || now_cycle < release_store_cycle)))
                sta_items.delete(i);
        for (int i = std_items.size() - 1; i >= 0; i--)
            if (std_items[i].uid != current_wave.store_uid ||
                release_store_cycle == 0 || now_cycle < release_store_cycle)
                std_items.delete(i);

        if (group_fired || load_items.size() != 0 ||
            (wait_for_store_addr && (!store_status.sta_writeback || !store_status.sta_pass)))
            return;
        if (collect_first_loads(group_uids, group_items)) begin
            load_items = group_items;
            if (load_items.size() == group_uids.size())
                `uvm_info(get_type_name(),
                          $sformatf("LSQ sweep group first_uid=%0d store_uid=%0d expected_mask=%03b lane_uid_order=%p",
                                    current_wave.first_uid, current_wave.store_uid,
                                    current_wave.mask, group_uids),
                          UVM_LOW)
        end
    endfunction
endclass

virtual class memblock_lsq_replay_slot_sweep_vseq extends memblock_dispatch_real_smoke_vseq;
    function new(string name = "memblock_lsq_replay_slot_sweep_vseq");
        super.new(name);
    endfunction

    protected virtual function bit [2:0] get_sweep_mask();
        return 3'b000;
    endfunction

    // 抽象职责：装配本场景的两个 producer，原 sequencer 及其它 producer 归属不变。
    protected virtual task start_issue_dispatch_sequence();
        memblock_lsq_replay_sweep_issue_sequence issue_seq;
        `uvm_create_on(issue_seq, p_sequencer.lintsissue_sqr)
        issue_seq.sweep_mask = get_sweep_mask();
        issue_seq.wait_for_store_addr = (seq_csr_common::get_mdp_load_wait_wt() == 0);
        `uvm_send(issue_seq)
    endtask

    virtual task start_main_dispatch_sequence();
        memblock_lsq_replay_sweep_main_sequence main_seq;
        `uvm_create_on(main_seq, p_sequencer)
        main_seq.sweep_mask = get_sweep_mask();
        `uvm_send(main_seq)
    endtask
endclass

class memblock_lsq_replay_slot_sweep_101_vseq extends memblock_lsq_replay_slot_sweep_vseq;
    `uvm_object_utils(memblock_lsq_replay_slot_sweep_101_vseq)
    function new(string name = "memblock_lsq_replay_slot_sweep_101_vseq");
        super.new(name);
    endfunction
    protected virtual function bit [2:0] get_sweep_mask();
        return 3'b101;
    endfunction
endclass

class memblock_lsq_replay_slot_sweep_111_vseq extends memblock_lsq_replay_slot_sweep_vseq;
    `uvm_object_utils(memblock_lsq_replay_slot_sweep_111_vseq)
    function new(string name = "memblock_lsq_replay_slot_sweep_111_vseq");
        super.new(name);
    endfunction
    protected virtual function bit [2:0] get_sweep_mask();
        return 3'b111;
    endfunction
endclass

class memblock_lsq_replay_slot_sweep_011_vseq extends memblock_lsq_replay_slot_sweep_vseq;
    `uvm_object_utils(memblock_lsq_replay_slot_sweep_011_vseq)
    function new(string name = "memblock_lsq_replay_slot_sweep_011_vseq");
        super.new(name);
    endfunction
    protected virtual function bit [2:0] get_sweep_mask();
        return 3'b011;
    endfunction
endclass

class memblock_lsq_replay_slot_sweep_001_vseq extends memblock_lsq_replay_slot_sweep_vseq;
    `uvm_object_utils(memblock_lsq_replay_slot_sweep_001_vseq)
    function new(string name = "memblock_lsq_replay_slot_sweep_001_vseq");
        super.new(name);
    endfunction
    protected virtual function bit [2:0] get_sweep_mask();
        return 3'b001;
    endfunction
endclass

`endif
