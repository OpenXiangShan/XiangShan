package frontend_bridge_agent_dec;
    typedef enum int {
        FRONTEND_BRIDGE_ICACHE = 0,
        FRONTEND_BRIDGE_ICACHECTRL,
        FRONTEND_BRIDGE_INSTR_UNCACHE
    } frontend_bridge_port_e;
    localparam int FRONTEND_BRIDGE_PORTS = 3;

    // 同一布局供三组桥使用；connect 仅映射各桥确实存在的端口。
    typedef struct packed {
        logic [3:0]   opcode;
        logic [2:0]   param_bits;
        logic [2:0]   size;
        logic [4:0]   source;
        logic [47:0]  address;
        logic [31:0]  mask;
        logic [255:0] data;
        logic [1:0]   alias_bits;
        logic [4:0]   req_source;
        logic         need_hint;
        logic         corrupt;
    } frontend_bridge_a_t;

    typedef struct packed {
        logic [3:0]   opcode;
        logic [1:0]   param_bits;
        logic [2:0]   size;
        logic [4:0]   source;
        logic [9:0]   sink;
        logic [255:0] data;
        logic         denied;
        logic         corrupt;
    } frontend_bridge_d_t;

    localparam logic [3:0] FRONTEND_TL_GET = 4'd4;
    localparam logic [3:0] FRONTEND_TL_ACCESS_ACK_DATA = 4'd1;
endpackage
