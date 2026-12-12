class frontend_bridge_agent_xaction extends uvm_sequence_item;
    `uvm_object_utils(frontend_bridge_agent_xaction)

    // 预期 A 为归一化后的完整协议报文，connect 只投影该端口支持的字段。
    frontend_bridge_port_e bridge;
    frontend_bridge_a_t expected_a;
    // 对端只根据实际 A 接收记录发出这些数据。一笔最多两拍。
    logic [255:0] d_data[2];
    int unsigned d_beats;
    bit stall_a;
    bit stall_d;

    // driver 从边界采到的报文；同一对象在 item_done 前写入。
    frontend_bridge_a_t observed_a;
    frontend_bridge_d_t observed_d[2];
    int unsigned observed_d_count;

    function new(string name = "frontend_bridge_agent_xaction");
        super.new(name);
    endfunction
endclass
