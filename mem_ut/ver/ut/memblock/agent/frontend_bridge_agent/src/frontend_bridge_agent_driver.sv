class frontend_bridge_agent_driver extends uvm_driver #(frontend_bridge_agent_xaction);
    `uvm_component_utils(frontend_bridge_agent_driver)
    localparam int MAX_WAIT = 64;
    virtual frontend_bridge_agent_interface vif;

    function new(string name, uvm_component parent);
        super.new(name, parent);
    endfunction

    function void build_phase(uvm_phase phase);
        super.build_phase(phase);
        if (!uvm_config_db#(virtual frontend_bridge_agent_interface)::get(this, "", "vif", vif))
            `uvm_fatal(get_type_name(), "missing frontend bridge driver interface")
    endfunction

    // 统一使用时钟块的采样值确认上升沿上的接口状态。
    task sample();
        @(vif.sample_cb);
        if (vif.sample_cb.rst_n !== 1'b1)
            `uvm_fatal(get_type_name(), "reset asserted during active frontend bridge transfer")
    endtask

    // 从可见且匹配的 A 生成正常访问响应。源 ID 与长度来自真实 A 接收。
    function frontend_bridge_d_t make_d(input frontend_bridge_a_t accepted_a,
                                         input logic [255:0] payload);
        frontend_bridge_d_t result = '0;
        result.opcode = FRONTEND_TL_ACCESS_ACK_DATA;
        result.size = accepted_a.size;
        result.source = accepted_a.source;
        result.data = payload;
        return result;
    endfunction

    // 按已有协议调用一次 A，等真实外侧接受后才允许发对应 D。
    task transfer(input frontend_bridge_agent_xaction item);
        int p;
        int sent_d, received_d, stalled;
        bit saw_in_a, saw_out_a, saw_stalled_a, have_held_d;
        frontend_bridge_d_t held_d;
        p = int'(item.bridge);
        if (p < 0 || p >= FRONTEND_BRIDGE_PORTS || $isunknown(item.expected_a) ||
            item.expected_a.opcode != FRONTEND_TL_GET ||
            item.d_beats != ((p == FRONTEND_BRIDGE_ICACHE) ? 2 : 1) ||
            item.expected_a.size != ((p == FRONTEND_BRIDGE_ICACHE) ? 6 : 3) ||
            ((p == FRONTEND_BRIDGE_ICACHE) && (item.expected_a.source[4] ||
                                                item.expected_a.address[5:0] != 0)) ||
            ((p == FRONTEND_BRIDGE_ICACHECTRL) && (item.expected_a.address[47:30] != 0 ||
                !(item.expected_a.address inside {48'h38022080, 48'h38022088}))) ||
            ((p == FRONTEND_BRIDGE_INSTR_UNCACHE) && item.expected_a.source != 0) ||
            (p != FRONTEND_BRIDGE_ICACHE && item.expected_a.address[2:0] != 0) ||
            (p != FRONTEND_BRIDGE_ICACHECTRL && item.stall_d))
            `uvm_fatal(get_type_name(), "invalid frontend bridge directed request")
        for (int beat = 0; beat < item.d_beats; beat++)
            if ($isunknown(item.d_data[beat]) || (p != FRONTEND_BRIDGE_ICACHE && item.d_data[beat][255:64] != 0))
                `uvm_fatal(get_type_name(), "invalid frontend bridge directed response payload")

        @(negedge vif.clk);
        vif.in_a[p] = item.expected_a;
        vif.in_a_valid[p] = 1'b1;
        vif.out_a_ready[p] = !item.stall_a;
        for (int cycle = 0; cycle < MAX_WAIT; cycle++) begin
            sample();
            if ($isunknown({vif.sample_cb.in_a_ready[p], vif.sample_cb.out_a_valid[p]}) ||
                vif.sample_cb.in_d_valid[p] !== 1'b0)
                `uvm_fatal(get_type_name(), $sformatf("bridge=%0d invalid A control or D without owner", p))
            if (vif.sample_cb.in_a_valid[p] && vif.sample_cb.in_a_ready[p]) begin
                if (saw_in_a)
                    `uvm_fatal(get_type_name(), "duplicate frontend bridge input A")
                saw_in_a = 1;
            end
            if (vif.sample_cb.out_a_valid[p]) begin
                if (!saw_in_a || vif.sample_cb.out_a[p] !== item.expected_a)
                    `uvm_fatal(get_type_name(), $sformatf("bridge=%0d A mismatch expected=%p observed=%p",
                                                          p, item.expected_a, vif.sample_cb.out_a[p]))
                saw_stalled_a |= !vif.sample_cb.out_a_ready[p];
                if (vif.sample_cb.out_a_ready[p]) begin
                    saw_out_a = 1;
                    item.observed_a = vif.sample_cb.out_a[p];
                end
            end else if (saw_stalled_a) begin
                `uvm_fatal(get_type_name(), "frontend bridge A valid dropped while stalled")
            end
            @(negedge vif.clk);
            if (saw_in_a) vif.in_a_valid[p] = 1'b0;
            // 外端看见有效请求后释放有限 A 反压。
            if (saw_stalled_a) vif.out_a_ready[p] = 1'b1;
            if (saw_out_a) break;
        end
        if (!saw_in_a || !saw_out_a || (item.stall_a && !saw_stalled_a))
            `uvm_fatal(get_type_name(), $sformatf("bridge=%0d A handshake timed out", p))

        sent_d = 0;
        received_d = 0;
        stalled = 0;
        for (int cycle = 0; cycle < MAX_WAIT; cycle++) begin
            vif.out_d_valid[p] = (sent_d < item.d_beats);
            if (sent_d < item.d_beats)
                vif.out_d[p] = make_d(item.observed_a, item.d_data[sent_d]);
            vif.in_d_ready[p] = !item.stall_d || stalled >= 2;
            sample();
            if ($isunknown({vif.sample_cb.out_d_ready[p], vif.sample_cb.in_d_valid[p]}))
                `uvm_fatal(get_type_name(), $sformatf("bridge=%0d unknown D handshake", p))
            if (vif.sample_cb.out_d_valid[p] && vif.sample_cb.out_d_ready[p]) sent_d++;
            if (have_held_d &&
                (vif.sample_cb.in_d_valid[p] !== 1'b1 || vif.sample_cb.in_d[p] !== held_d))
                `uvm_fatal(get_type_name(), "frontend bridge stalled D did not remain stable")
            if (vif.sample_cb.in_d_valid[p]) begin
                if (received_d >= sent_d || $isunknown(vif.sample_cb.in_d[p]))
                    `uvm_fatal(get_type_name(), "frontend bridge D unknown or without accepted response")
                if (vif.sample_cb.actual_in_d_ready[p]) begin
                    item.observed_d[received_d++] = vif.sample_cb.in_d[p];
                    have_held_d = 0;
                end else begin
                    held_d = vif.sample_cb.in_d[p];
                    have_held_d = 1;
                    stalled++;
                end
            end
            @(negedge vif.clk);
            if (received_d == item.d_beats) break;
        end
        if (sent_d != item.d_beats || received_d != item.d_beats || (item.stall_d && stalled < 2))
            `uvm_fatal(get_type_name(), $sformatf("bridge=%0d D timeout or beat mismatch: sent=%0d received=%0d",
                                                 p, sent_d, received_d))
        item.observed_d_count = received_d;
        vif.in_a[p] = '0;
        vif.out_d_valid[p] = 1'b0;
        vif.out_d[p] = '0;
        vif.out_a_ready[p] = 1'b1;
        vif.in_d_ready[p] = 1'b1;
        repeat (4) begin
            sample();
            if (vif.sample_cb.out_a_valid[p] !== 1'b0 || vif.sample_cb.in_d_valid[p] !== 1'b0)
                `uvm_fatal(get_type_name(), $sformatf("bridge=%0d duplicate A or D after completion", p))
        end
        @(negedge vif.clk);
        vif.out_a_ready[p] = 1'b0;
        vif.in_d_ready[p] = 1'b0;
    endtask

    task run_phase(uvm_phase phase);
        frontend_bridge_agent_xaction item;
        wait (memblock_sync_pkg::reset_backend_done === 1'b1);
        sample();
        forever begin
            seq_item_port.get_next_item(item);
            if (item == null) `uvm_fatal(get_type_name(), "null frontend bridge item")
            transfer(item);
            seq_item_port.item_done();
        end
    endtask
endclass
