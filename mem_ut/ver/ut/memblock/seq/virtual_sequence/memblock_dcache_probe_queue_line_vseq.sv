`ifndef MEMBLOCK_DCACHE_PROBE_QUEUE_LINE_VSEQ_SV
`define MEMBLOCK_DCACHE_PROBE_QUEUE_LINE_VSEQ_SV

class memblock_dcache_probe_queue_line_responder extends dcache_mem__access_base_sequence;
    `uvm_object_utils(memblock_dcache_probe_queue_line_responder)

    localparam int unsigned WARM_COUNT = memblock_dcache_probe_queue_line_main_sequence::WARM_COUNT;
    localparam int unsigned RELEASE_OWNER_COUNT = 16;
    localparam int unsigned RELEASE_ACK_DELAY = 4096;
    localparam int unsigned RELEASE_ACK_MARGIN = 48;
    localparam bit [47:0] WARM_BASE = 48'(memblock_dcache_probe_queue_line_main_sequence::WARM_BASE);
    localparam bit [5:0] WB_SOURCE_FIRST = 6'd17;
    localparam bit [5:0] WB_SOURCE_LAST = 6'd34;

    // 每次运行只登记一批，进入停止阶段仍未登记时仅报告一次。
    local longint unsigned batch_id;
    local bit batch_miss_reported;
    function new(string name = "memblock_dcache_probe_queue_line_responder");
        super.new(name);
    endfunction

    virtual function void on_dcache_runtime_reset();
        batch_id = 0;
        batch_miss_reported = 0;
    endfunction

    // 仅调整 ReleaseAck 的最早发送拍，复用公共队列和容量管理。
    virtual function void enqueue_dcache_response(input dcache_response_record_t response_record);
        if (response_record.kind == DCACHE_PENDING_D_RELEASE_ACK) begin
            // 保持已经登记的到期时间，批次建立后的新响应沿用公共排程。
            if (batch_id == 0)
                response_record.eligible_cycle += RELEASE_ACK_DELAY;
            `uvm_info("D5_RELEASE", $sformatf("complete_c=%0d eligible=%0d line=0x%0h source=%0d token=%0d",
                service_cycle, response_record.eligible_cycle, response_record.line_addr,
                response_record.source, response_record.response_token), UVM_LOW)
        end
        super.enqueue_dcache_response(response_record);
    endfunction

    virtual function void process_d_fire();
        if (current_d_valid && current_d_record.kind == DCACHE_PENDING_D_RELEASE_ACK) begin
            `uvm_info("D5_RELEASE", $sformatf("fire_d=%0d line=0x%0h source=%0d token=%0d",
                service_cycle, current_d_record.line_addr, current_d_record.source,
                current_d_record.response_token), UVM_LOW)
        end
        super.process_d_fire();
    endfunction

    // 统计公共有界响应表与当前 D 帧中的未完成 ReleaseAck。
    local function int unsigned count_pending_release_ack_owners(output longint unsigned earliest);
        int unsigned count;
        earliest = '1;
        count = 0;
        foreach (dcache_rsp_q[i]) begin
            if (dcache_rsp_q[i].kind == DCACHE_PENDING_D_RELEASE_ACK) begin
                count++;
                if (dcache_rsp_q[i].eligible_cycle < earliest)
                    earliest = dcache_rsp_q[i].eligible_cycle;
            end
        end
        if (current_d_valid && current_d_record.kind == DCACHE_PENDING_D_RELEASE_ACK) begin
            count++;
            if (current_d_record.eligible_cycle < earliest)
                earliest = current_d_record.eligible_cycle;
        end
        return count;
    endfunction

    // 本 cfg 的暖行采用已验证的恒等映射；真实 Grant/E 建立 ACTIVE 状态后确认驻留。
    local function bit get_warm_lines(input common_data_transaction shared_data,
                                      output bit [47:0] lines[WARM_COUNT]);
        if (!shared_data.main_table_ready ||
            shared_data.dispatch_progress.terminal_done_uid < WARM_COUNT)
            return 0;
        for (int unsigned i = 0; i < WARM_COUNT; i++) begin
            status_transaction warm_status;
            warm_status = shared_data.get_status(i);
            if (!warm_status.success)
                return 0;
            lines[i] = WARM_BASE + (48'(i) << 6);
            if (!cached_line_by_addr.exists(lines[i]) ||
                !cached_line_by_addr[lines[i]].alias_valid ||
                cached_line_by_addr[lines[i]].lifecycle_state != DCACHE_LINE_ACTIVE ||
                has_probe_for_line(lines[i]))
                return 0;
        end
        return 1;
    endfunction

    local function void try_submit_d5_batch(input common_data_transaction shared_data);
        longint unsigned earliest;
        bit [47:0] lines[WARM_COUNT];
        dcache_probe_token_t token;

        if (probe_record_q.size() != 0 || c_assembly_owner != DCACHE_C_OWNER_NONE ||
            count_pending_release_ack_owners(earliest) != RELEASE_OWNER_COUNT ||
            earliest < service_cycle + RELEASE_ACK_MARGIN)
            return;
        if (!get_warm_lines(shared_data, lines))
            return;

        batch_id = next_probe_batch_id;
        next_probe_batch_id++;
        foreach (lines[i]) begin
            if (!submit_probe(lines[i], TL_CAP_TON, DCACHE_PROBE_OWNER_RANDOM, batch_id, token)) begin
                `uvm_fatal("D5_BATCH", $sformatf("cannot submit Probe for warm line 0x%0h", lines[i]))
                return;
            end
            `uvm_info("D5_BATCH", $sformatf("cycle=%0d line=0x%0h token=%0d",
                service_cycle, lines[i], token), UVM_LOW)
        end
        `uvm_info("D5_BATCH", $sformatf("cycle=%0d release_owners=%0d earliest_margin=%0d",
            service_cycle, RELEASE_OWNER_COUNT, earliest-service_cycle), UVM_LOW)
    endfunction

    // 使用公共构造器保存 alias；所有 B hold 重发帧都要求返回缓存行数据。
    virtual function void build_probe_b_xaction(inout dcache_agent_agent_xaction cycle_xact);
        super.build_probe_b_xaction(cycle_xact);
        if (cycle_xact.auto_inner_dcache_client_out_b_valid)
            cycle_xact.auto_inner_dcache_client_out_b_bits_data[0] = 1'b1;
    endfunction

    // 仅记录真正的 ProbeAckData 两拍，公共 C 路径保留唯一的装配和回收责任。
    virtual function void on_dcache_cycle_sample(input dcache_agent_agent_xaction sampled_c_xact,
                                                input bit sampled_c_valid, input bit c_fire);
        int index;
        int unsigned beat;
        bit [5:0] source;
        bit [47:0] line_addr;
        if (!c_fire || batch_id == 0 ||
            !(sampled_c_xact.auto_inner_dcache_client_out_c_bits_opcode inside
                {TL_C_OPCODE_PROBE_ACK, TL_C_OPCODE_PROBE_ACKDATA}))
            return;

        source = sampled_c_xact.auto_inner_dcache_client_out_c_bits_source;
        line_addr = sampled_c_xact.auto_inner_dcache_client_out_c_bits_address;
        if (c_assembly_owner == DCACHE_C_OWNER_PROBE) begin
            index = find_probe_record_by_token(c_assembly_probe_token);
            beat = c_assembly_received_beats;
        end else begin
            index = find_waiting_probe_record_by_line(line_addr);
            beat = 0;
        end
        if (index < 0 || probe_record_q[index].batch_id != batch_id ||
            source < WB_SOURCE_FIRST || source > WB_SOURCE_LAST ||
            sampled_c_xact.auto_inner_dcache_client_out_c_bits_size != TL_LINE_SIZE ||
            line_addr != probe_record_q[index].line_addr) begin
            `uvm_fatal("D5_PROBE", "Probe C does not match the batch and writeback source")
            return;
        end
        if (sampled_c_xact.auto_inner_dcache_client_out_c_bits_opcode != TL_C_OPCODE_PROBE_ACKDATA)
            `uvm_error("D5_PROBE", $sformatf("warm line 0x%0h did not return ProbeAckData", line_addr))
        `uvm_info("D5_PROBE", $sformatf("c_fire=%0d token=%0d line=0x%0h source=%0d beat=%0d",
            service_cycle, probe_record_q[index].token, line_addr, source, beat), UVM_LOW)
    endfunction

    // 已注册 B 批次与公共 C/D 独立推进，使用 DUT 的自然背压。
    virtual function void adjust_dcache_cycle_xaction(input dcache_agent_agent_xaction sampled_c_xact,
                                                      input bit sampled_c_valid,
                                                      input bit sampled_b_ready,
                                                      inout dcache_agent_agent_xaction cycle_xact);
        common_data_transaction shared_data;
        bit draining;

        shared_data = common_data_transaction::get();
        draining = shared_data.is_global_stop_prepare_requested() ||
                   shared_data.is_global_stop_requested() ||
                   l2_flush_state != DCACHE_L2_FLUSH_IDLE;
        if (batch_id == 0) begin
            if (!draining) begin
                try_submit_d5_batch(shared_data);
            end else if (!batch_miss_reported &&
                         (shared_data.is_global_stop_prepare_requested() || shared_data.is_global_stop_requested())) begin
                batch_miss_reported = 1;
                `uvm_error("D5_BATCH", "entered stop without reaching the Probe batch preconditions")
            end
        end
        if (batch_id == 0)
            return;

        // 已登记事务继续完成 B 握手，公共 drain 负责回收对应 C。
        service_probe_b_hold();
        if (probe_b_hold_valid && !cycle_xact.auto_inner_dcache_client_out_b_valid)
            build_probe_b_xaction(cycle_xact);

    endfunction
endclass

class memblock_dcache_probe_queue_line_vseq extends memblock_dispatch_real_smoke_vseq;
    `uvm_object_utils(memblock_dcache_probe_queue_line_vseq)

    function new(string name = "memblock_dcache_probe_queue_line_vseq");
        super.new(name);
    endfunction

    protected virtual task start_dcache_responder();
        memblock_dcache_probe_queue_line_responder responder;
        `uvm_do_on(responder, p_sequencer.dcache_sqr)
    endtask

    virtual task start_main_dispatch_sequence();
        memblock_dcache_probe_queue_line_main_sequence main_seq;
        `uvm_do_on(main_seq, p_sequencer)
    endtask
endclass

`endif
