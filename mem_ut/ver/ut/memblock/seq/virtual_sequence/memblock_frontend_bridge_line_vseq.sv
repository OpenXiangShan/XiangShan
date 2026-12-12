`ifndef MEMBLOCK_FRONTEND_BRIDGE_LINE_VSEQ_SV
`define MEMBLOCK_FRONTEND_BRIDGE_LINE_VSEQ_SV

class memblock_frontend_bridge_line_vseq extends virtual_base_sequence;
    `uvm_object_utils(memblock_frontend_bridge_line_vseq)

    function new(string name = "memblock_frontend_bridge_line_vseq");
        super.new(name);
    endfunction

    // 构造单一已翻译地址的取指或 ICacheCtrl 读及其确定响应。
    task run_bridge(input frontend_bridge_port_e port_id);
        frontend_bridge_agent_xaction item;
        frontend_bridge_d_t expected_d;
        for (int i = 0; i < 3; i++) begin
            item = frontend_bridge_agent_xaction::type_id::create($sformatf("bridge_%0d_get_%0d", port_id, i));
            item.bridge = port_id;
            item.expected_a = '0;
            item.expected_a.opcode = FRONTEND_TL_GET;
            item.expected_a.size = (port_id == FRONTEND_BRIDGE_ICACHE) ? 6 : 3;
            item.expected_a.source = (port_id == FRONTEND_BRIDGE_INSTR_UNCACHE) ? 0 : 5'(i);
            item.expected_a.mask = (port_id == FRONTEND_BRIDGE_ICACHE) ? '1 : 32'hff;
            item.expected_a.req_source = (port_id == FRONTEND_BRIDGE_ICACHE) ? 5'd1 : 5'd0;
            case (port_id)
                FRONTEND_BRIDGE_ICACHE: item.expected_a.address = 48'h80001000 + 48'(64*i);
                FRONTEND_BRIDGE_ICACHECTRL: item.expected_a.address = 48'h38022080 + 48'(8*(i%2));
                FRONTEND_BRIDGE_INSTR_UNCACHE: item.expected_a.address = 48'h80002000 + 48'(8*i);
                default: `uvm_fatal(get_type_name(), "invalid frontend bridge index")
            endcase
            item.stall_a = (i == 1);
            item.stall_d = (i == 1 && port_id == FRONTEND_BRIDGE_ICACHECTRL);
            item.d_beats = (port_id == FRONTEND_BRIDGE_ICACHE) ? 2 : 1;
            for (int beat = 0; beat < item.d_beats; beat++) begin
                item.d_data[beat] = '0;
                item.d_data[beat][63:0] = 64'h0123_4567_89ab_cdef ^ 64'((int'(port_id)<<8) + i*16 + beat);
                if (port_id == FRONTEND_BRIDGE_ICACHE)
                    item.d_data[beat][255:64] = {item.d_data[beat][63:0],
                                                 ~item.d_data[beat][63:0],
                                                 item.d_data[beat][63:0]};
            end
            start_item(item, -1, p_sequencer.frontend_bridge_sqr);
            finish_item(item);
            if (item.observed_a !== item.expected_a || item.observed_d_count != item.d_beats)
                `uvm_fatal(get_type_name(), $sformatf("bridge=%0d request=%0d incomplete A/D transport", port_id, i))
            for (int beat = 0; beat < item.d_beats; beat++) begin
                expected_d = '0;
                if (port_id != FRONTEND_BRIDGE_INSTR_UNCACHE) expected_d.opcode = FRONTEND_TL_ACCESS_ACK_DATA;
                if (port_id == FRONTEND_BRIDGE_ICACHECTRL) expected_d.size = item.expected_a.size;
                expected_d.source = item.expected_a.source;
                expected_d.data = item.d_data[beat];
                if (expected_d !== item.observed_d[beat])
                    `uvm_fatal(get_type_name(), $sformatf("bridge=%0d request=%0d beat=%0d expected=%p observed=%p",
                                                         port_id, i, beat, expected_d, item.observed_d[beat]))
            end
        end
        `uvm_info("FRONTEND_BRIDGE_LINE", $sformatf("bridge=%0d requests=3 checked_d_beats=%0d",
            port_id, (port_id == FRONTEND_BRIDGE_ICACHE) ? 6 : 3), UVM_LOW)
    endtask

    virtual task body();
        require_virtual_sqr();
        require_agent_sqr("frontend_bridge", p_sequencer.frontend_bridge_sqr);
        run_bridge(FRONTEND_BRIDGE_ICACHE);
        run_bridge(FRONTEND_BRIDGE_ICACHECTRL);
        run_bridge(FRONTEND_BRIDGE_INSTR_UNCACHE);
        `uvm_info("FRONTEND_BRIDGE_LINE", "complete requests=9 checked_d_beats=12", UVM_LOW)
    endtask
endclass
`endif
