`ifndef MEMBLOCK_FRONTEND_BRIDGE_AGENT_CONNECT_SV
`define MEMBLOCK_FRONTEND_BRIDGE_AGENT_CONNECT_SV
import frontend_bridge_agent_dec::*;

// 直接连接 MemBlock 顶层；三组端口由一个 interface 的已知 idle 或唯一 driver 驱动。
frontend_bridge_agent_interface frontend_bridge_if(clk, tc_if.rst_n);
initial begin
    uvm_config_db#(virtual frontend_bridge_agent_interface)::set(
        null, "uvm_test_top.env.u_frontend_bridge_agent", "vif", frontend_bridge_if);
end

// instr_uncache：只转换实际端口；不可见字段由归一化视图置零。
assign frontend_bridge_if.in_a_ready[FRONTEND_BRIDGE_INSTR_UNCACHE] = auto_inner_frontendBridge_instr_uncache_in_a_ready;
assign auto_inner_frontendBridge_instr_uncache_in_a_valid = frontend_bridge_if.in_a_valid[FRONTEND_BRIDGE_INSTR_UNCACHE];
assign auto_inner_frontendBridge_instr_uncache_in_a_bits_address = 48'(frontend_bridge_if.in_a[FRONTEND_BRIDGE_INSTR_UNCACHE].address);
assign frontend_bridge_if.in_d_valid[FRONTEND_BRIDGE_INSTR_UNCACHE] = auto_inner_frontendBridge_instr_uncache_in_d_valid;
assign auto_inner_frontendBridge_instr_uncache_out_a_ready = frontend_bridge_if.out_a_ready[FRONTEND_BRIDGE_INSTR_UNCACHE];
assign frontend_bridge_if.out_a_valid[FRONTEND_BRIDGE_INSTR_UNCACHE] = auto_inner_frontendBridge_instr_uncache_out_a_valid;
assign frontend_bridge_if.out_d_ready[FRONTEND_BRIDGE_INSTR_UNCACHE] = auto_inner_frontendBridge_instr_uncache_out_d_ready;
assign auto_inner_frontendBridge_instr_uncache_out_d_valid = frontend_bridge_if.out_d_valid[FRONTEND_BRIDGE_INSTR_UNCACHE];
assign auto_inner_frontendBridge_instr_uncache_out_d_bits_opcode = 4'(frontend_bridge_if.out_d[FRONTEND_BRIDGE_INSTR_UNCACHE].opcode);
assign auto_inner_frontendBridge_instr_uncache_out_d_bits_param = 2'(frontend_bridge_if.out_d[FRONTEND_BRIDGE_INSTR_UNCACHE].param_bits);
assign auto_inner_frontendBridge_instr_uncache_out_d_bits_size = 3'(frontend_bridge_if.out_d[FRONTEND_BRIDGE_INSTR_UNCACHE].size);
assign auto_inner_frontendBridge_instr_uncache_out_d_bits_source = 1'(frontend_bridge_if.out_d[FRONTEND_BRIDGE_INSTR_UNCACHE].source);
assign auto_inner_frontendBridge_instr_uncache_out_d_bits_sink = 1'(frontend_bridge_if.out_d[FRONTEND_BRIDGE_INSTR_UNCACHE].sink);
assign auto_inner_frontendBridge_instr_uncache_out_d_bits_denied = 1'(frontend_bridge_if.out_d[FRONTEND_BRIDGE_INSTR_UNCACHE].denied);
assign auto_inner_frontendBridge_instr_uncache_out_d_bits_data = 64'(frontend_bridge_if.out_d[FRONTEND_BRIDGE_INSTR_UNCACHE].data);
assign auto_inner_frontendBridge_instr_uncache_out_d_bits_corrupt = 1'(frontend_bridge_if.out_d[FRONTEND_BRIDGE_INSTR_UNCACHE].corrupt);
assign frontend_bridge_if.out_a[FRONTEND_BRIDGE_INSTR_UNCACHE] = '{
    param_bits: 3'(auto_inner_frontendBridge_instr_uncache_out_a_bits_param),
    address: 48'(auto_inner_frontendBridge_instr_uncache_out_a_bits_address),
    corrupt: 1'(auto_inner_frontendBridge_instr_uncache_out_a_bits_corrupt),
    opcode: FRONTEND_TL_GET,
    size: 3'd3,
    mask: 32'hff,
    default: '0
};
assign frontend_bridge_if.in_d[FRONTEND_BRIDGE_INSTR_UNCACHE] = '{
    source: 5'(auto_inner_frontendBridge_instr_uncache_in_d_bits_source),
    data: 256'(auto_inner_frontendBridge_instr_uncache_in_d_bits_data),
    corrupt: 1'(auto_inner_frontendBridge_instr_uncache_in_d_bits_corrupt),
    default: '0
};
assign frontend_bridge_if.actual_in_d_ready[FRONTEND_BRIDGE_INSTR_UNCACHE] = 1'b1;

// icachectrl：只转换实际端口；不可见字段由归一化视图置零。
assign frontend_bridge_if.in_a_ready[FRONTEND_BRIDGE_ICACHECTRL] = auto_inner_frontendBridge_icachectrl_in_a_ready;
assign auto_inner_frontendBridge_icachectrl_in_a_valid = frontend_bridge_if.in_a_valid[FRONTEND_BRIDGE_ICACHECTRL];
assign auto_inner_frontendBridge_icachectrl_in_a_bits_opcode = 4'(frontend_bridge_if.in_a[FRONTEND_BRIDGE_ICACHECTRL].opcode);
assign auto_inner_frontendBridge_icachectrl_in_a_bits_param = 3'(frontend_bridge_if.in_a[FRONTEND_BRIDGE_ICACHECTRL].param_bits);
assign auto_inner_frontendBridge_icachectrl_in_a_bits_size = 2'(frontend_bridge_if.in_a[FRONTEND_BRIDGE_ICACHECTRL].size);
assign auto_inner_frontendBridge_icachectrl_in_a_bits_source = 5'(frontend_bridge_if.in_a[FRONTEND_BRIDGE_ICACHECTRL].source);
assign auto_inner_frontendBridge_icachectrl_in_a_bits_address = 30'(frontend_bridge_if.in_a[FRONTEND_BRIDGE_ICACHECTRL].address);
assign auto_inner_frontendBridge_icachectrl_in_a_bits_mask = 8'(frontend_bridge_if.in_a[FRONTEND_BRIDGE_ICACHECTRL].mask);
assign auto_inner_frontendBridge_icachectrl_in_a_bits_data = 64'(frontend_bridge_if.in_a[FRONTEND_BRIDGE_ICACHECTRL].data);
assign auto_inner_frontendBridge_icachectrl_in_a_bits_corrupt = 1'(frontend_bridge_if.in_a[FRONTEND_BRIDGE_ICACHECTRL].corrupt);
assign auto_inner_frontendBridge_icachectrl_in_d_ready = frontend_bridge_if.in_d_ready[FRONTEND_BRIDGE_ICACHECTRL];
assign frontend_bridge_if.in_d_valid[FRONTEND_BRIDGE_ICACHECTRL] = auto_inner_frontendBridge_icachectrl_in_d_valid;
assign auto_inner_frontendBridge_icachectrl_out_a_ready = frontend_bridge_if.out_a_ready[FRONTEND_BRIDGE_ICACHECTRL];
assign frontend_bridge_if.out_a_valid[FRONTEND_BRIDGE_ICACHECTRL] = auto_inner_frontendBridge_icachectrl_out_a_valid;
assign frontend_bridge_if.out_d_ready[FRONTEND_BRIDGE_ICACHECTRL] = auto_inner_frontendBridge_icachectrl_out_d_ready;
assign auto_inner_frontendBridge_icachectrl_out_d_valid = frontend_bridge_if.out_d_valid[FRONTEND_BRIDGE_ICACHECTRL];
assign auto_inner_frontendBridge_icachectrl_out_d_bits_opcode = 4'(frontend_bridge_if.out_d[FRONTEND_BRIDGE_ICACHECTRL].opcode);
assign auto_inner_frontendBridge_icachectrl_out_d_bits_size = 2'(frontend_bridge_if.out_d[FRONTEND_BRIDGE_ICACHECTRL].size);
assign auto_inner_frontendBridge_icachectrl_out_d_bits_source = 5'(frontend_bridge_if.out_d[FRONTEND_BRIDGE_ICACHECTRL].source);
assign auto_inner_frontendBridge_icachectrl_out_d_bits_data = 64'(frontend_bridge_if.out_d[FRONTEND_BRIDGE_ICACHECTRL].data);
assign frontend_bridge_if.out_a[FRONTEND_BRIDGE_ICACHECTRL] = '{
    opcode: 4'(auto_inner_frontendBridge_icachectrl_out_a_bits_opcode),
    size: 3'(auto_inner_frontendBridge_icachectrl_out_a_bits_size),
    source: 5'(auto_inner_frontendBridge_icachectrl_out_a_bits_source),
    address: 48'(auto_inner_frontendBridge_icachectrl_out_a_bits_address),
    mask: 32'(auto_inner_frontendBridge_icachectrl_out_a_bits_mask),
    data: 256'(auto_inner_frontendBridge_icachectrl_out_a_bits_data),
    default: '0
};
assign frontend_bridge_if.in_d[FRONTEND_BRIDGE_ICACHECTRL] = '{
    opcode: 4'(auto_inner_frontendBridge_icachectrl_in_d_bits_opcode),
    param_bits: 2'(auto_inner_frontendBridge_icachectrl_in_d_bits_param),
    size: 3'(auto_inner_frontendBridge_icachectrl_in_d_bits_size),
    source: 5'(auto_inner_frontendBridge_icachectrl_in_d_bits_source),
    sink: 10'(auto_inner_frontendBridge_icachectrl_in_d_bits_sink),
    denied: 1'(auto_inner_frontendBridge_icachectrl_in_d_bits_denied),
    data: 256'(auto_inner_frontendBridge_icachectrl_in_d_bits_data),
    corrupt: 1'(auto_inner_frontendBridge_icachectrl_in_d_bits_corrupt),
    default: '0
};
assign frontend_bridge_if.actual_in_d_ready[FRONTEND_BRIDGE_ICACHECTRL] = auto_inner_frontendBridge_icachectrl_in_d_ready;

// icache：只转换实际端口；不可见字段由归一化视图置零。
assign frontend_bridge_if.in_a_ready[FRONTEND_BRIDGE_ICACHE] = auto_inner_frontendBridge_icache_in_a_ready;
assign auto_inner_frontendBridge_icache_in_a_valid = frontend_bridge_if.in_a_valid[FRONTEND_BRIDGE_ICACHE];
assign auto_inner_frontendBridge_icache_in_a_bits_source = 4'(frontend_bridge_if.in_a[FRONTEND_BRIDGE_ICACHE].source);
assign auto_inner_frontendBridge_icache_in_a_bits_address = 48'(frontend_bridge_if.in_a[FRONTEND_BRIDGE_ICACHE].address);
assign frontend_bridge_if.in_d_valid[FRONTEND_BRIDGE_ICACHE] = auto_inner_frontendBridge_icache_in_d_valid;
assign auto_inner_frontendBridge_icache_out_a_ready = frontend_bridge_if.out_a_ready[FRONTEND_BRIDGE_ICACHE];
assign frontend_bridge_if.out_a_valid[FRONTEND_BRIDGE_ICACHE] = auto_inner_frontendBridge_icache_out_a_valid;
assign frontend_bridge_if.out_d_ready[FRONTEND_BRIDGE_ICACHE] = auto_inner_frontendBridge_icache_out_d_ready;
assign auto_inner_frontendBridge_icache_out_d_valid = frontend_bridge_if.out_d_valid[FRONTEND_BRIDGE_ICACHE];
assign auto_inner_frontendBridge_icache_out_d_bits_opcode = 4'(frontend_bridge_if.out_d[FRONTEND_BRIDGE_ICACHE].opcode);
assign auto_inner_frontendBridge_icache_out_d_bits_param = 2'(frontend_bridge_if.out_d[FRONTEND_BRIDGE_ICACHE].param_bits);
assign auto_inner_frontendBridge_icache_out_d_bits_size = 3'(frontend_bridge_if.out_d[FRONTEND_BRIDGE_ICACHE].size);
assign auto_inner_frontendBridge_icache_out_d_bits_source = 4'(frontend_bridge_if.out_d[FRONTEND_BRIDGE_ICACHE].source);
assign auto_inner_frontendBridge_icache_out_d_bits_sink = 10'(frontend_bridge_if.out_d[FRONTEND_BRIDGE_ICACHE].sink);
assign auto_inner_frontendBridge_icache_out_d_bits_denied = 1'(frontend_bridge_if.out_d[FRONTEND_BRIDGE_ICACHE].denied);
assign auto_inner_frontendBridge_icache_out_d_bits_data = 256'(frontend_bridge_if.out_d[FRONTEND_BRIDGE_ICACHE].data);
assign auto_inner_frontendBridge_icache_out_d_bits_corrupt = 1'(frontend_bridge_if.out_d[FRONTEND_BRIDGE_ICACHE].corrupt);
assign frontend_bridge_if.out_a[FRONTEND_BRIDGE_ICACHE] = '{
    opcode: 4'(auto_inner_frontendBridge_icache_out_a_bits_opcode),
    param_bits: 3'(auto_inner_frontendBridge_icache_out_a_bits_param),
    size: 3'(auto_inner_frontendBridge_icache_out_a_bits_size),
    source: 5'(auto_inner_frontendBridge_icache_out_a_bits_source),
    address: 48'(auto_inner_frontendBridge_icache_out_a_bits_address),
    alias_bits: 2'(auto_inner_frontendBridge_icache_out_a_bits_user_alias),
    req_source: 5'(auto_inner_frontendBridge_icache_out_a_bits_user_reqSource),
    need_hint: 1'(auto_inner_frontendBridge_icache_out_a_bits_user_needHint),
    mask: 32'(auto_inner_frontendBridge_icache_out_a_bits_mask),
    data: 256'(auto_inner_frontendBridge_icache_out_a_bits_data),
    corrupt: 1'(auto_inner_frontendBridge_icache_out_a_bits_corrupt),
    default: '0
};
assign frontend_bridge_if.in_d[FRONTEND_BRIDGE_ICACHE] = '{
    opcode: 4'(auto_inner_frontendBridge_icache_in_d_bits_opcode),
    source: 5'(auto_inner_frontendBridge_icache_in_d_bits_source),
    data: 256'(auto_inner_frontendBridge_icache_in_d_bits_data),
    corrupt: 1'(auto_inner_frontendBridge_icache_in_d_bits_corrupt),
    default: '0
};
assign frontend_bridge_if.actual_in_d_ready[FRONTEND_BRIDGE_ICACHE] = 1'b1;

`endif
