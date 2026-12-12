class frontend_bridge_agent_default_sequence extends uvm_sequence #(frontend_bridge_agent_xaction);
    `uvm_object_utils(frontend_bridge_agent_default_sequence)

    function new(string name = "frontend_bridge_agent_default_sequence");
        super.new(name);
    endfunction
    // 默认不生产流量；驱动输入保持已知 idle。
endclass
