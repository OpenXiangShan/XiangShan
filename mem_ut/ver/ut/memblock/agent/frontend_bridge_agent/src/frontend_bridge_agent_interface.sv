interface frontend_bridge_agent_interface(input logic clk, input logic rst_n);
    import frontend_bridge_agent_dec::*;

    // 唯一写者为选中场景的 driver；未创建 agent 时保持原 DUT 的全零输入。
    logic [FRONTEND_BRIDGE_PORTS-1:0] in_a_valid = '0;
    frontend_bridge_a_t [FRONTEND_BRIDGE_PORTS-1:0] in_a = '0;
    logic [FRONTEND_BRIDGE_PORTS-1:0] out_a_ready = '0;
    logic [FRONTEND_BRIDGE_PORTS-1:0] out_d_valid = '0;
    frontend_bridge_d_t [FRONTEND_BRIDGE_PORTS-1:0] out_d = '0;
    logic [FRONTEND_BRIDGE_PORTS-1:0] in_d_ready = '0;

    wire [FRONTEND_BRIDGE_PORTS-1:0] in_a_ready, out_a_valid, out_d_ready, in_d_valid;
    wire frontend_bridge_a_t [FRONTEND_BRIDGE_PORTS-1:0] out_a;
    wire frontend_bridge_d_t [FRONTEND_BRIDGE_PORTS-1:0] in_d;
    wire [FRONTEND_BRIDGE_PORTS-1:0] actual_in_d_ready;

    // 读的是 DUT 边沿握手所用的旧值，不用 NBA 后的下个拍值。
    clocking sample_cb @(posedge clk);
        default input #1step;
        input rst_n, in_a_valid, in_a, in_a_ready, out_a_ready, out_a_valid, out_a;
        input out_d_valid, out_d, out_d_ready, in_d_valid, in_d, actual_in_d_ready;
    endclocking
endinterface
