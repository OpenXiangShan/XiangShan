class frontend_bridge_agent_cfg extends uvm_object;
    `uvm_object_utils(frontend_bridge_agent_cfg)
    // 默认关闭；仅 basicTest 选取前端桥专项时创建该 active agent。
    bit enabled = 1'b0;

    function new(string name = "frontend_bridge_agent_cfg");
        super.new(name);
    endfunction
endclass
