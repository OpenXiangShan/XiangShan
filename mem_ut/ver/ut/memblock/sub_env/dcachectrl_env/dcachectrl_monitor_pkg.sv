`include "memblock_compile_params.svh"

`ifdef MEMBLOCK_RM_DCACHECTRL_EN
package dcachectrl_monitor_pkg;
    timeunit 1ns;
    timeprecision 1ps;

    localparam bit [29:0] CTRL_BASE = 30'h38022000;
    localparam int unsigned CTRL_REGISTER_COUNT = 10;
    typedef struct packed {
        logic [8:0] rob;
        logic [3:0] opcode;
        logic [1:0] size;
        logic [3:0] source;
        logic [29:0] address;
        logic [7:0] mask;
        logic [63:0] data;
    } device_a_t;
    typedef struct packed {
        logic [3:0] opcode;
        logic [1:0] size;
        logic [3:0] source;
        logic denied, corrupt;
        logic [63:0] data;
    } device_d_t;
    typedef struct packed {
        device_a_t a;
        device_d_t d;
        longint unsigned a_sample, d_sample, reset_epoch;
    } device_transfer_t;

    // 单个架构 MMIO 队首持有设备，独立于 sink 所用 source/ROB 编码。
    device_transfer_t pending, completed[$];
    // Store D 到设备上的握手比 Uncache 消费早，发布独立快照给传输 checker。
    device_transfer_t last_write;
    bit last_write_valid;
    bit pending_valid;
    longint unsigned watermark, epoch;
    int unsigned a_count, d_count;

    function automatic void reset_observations();
        pending_valid=0; completed.delete(); watermark=0; epoch=0;
        a_count=0; d_count=0; last_write_valid=0;
    endfunction

    // 抽象职责：发布真实设备 A/D 握手；RAM 数据和协议字段均保持原值。
    function automatic void publish(bit a_fire, device_a_t a, bit d_fire, device_d_t d,
                                    longint unsigned sample, longint unsigned reset_epoch);
        if (epoch != reset_epoch) reset_observations();
        epoch = reset_epoch;
        if (a_fire) begin
            if (pending_valid)
                uvm_pkg::uvm_report_error("DCACHECTRL_A", "第二笔设备 MMIO 在第一笔应答前被接受");
            else begin
                pending = '{default:'0};
                pending.a=a; pending.a_sample=sample; pending.reset_epoch=reset_epoch;
                pending_valid=1; a_count++;
            end
        end
        if (d_fire) begin
            if (!pending_valid || d.source !== pending.a.source || d.size !== pending.a.size)
                uvm_pkg::uvm_report_error("DCACHECTRL_D", "设备 D 没有同 source/size 的有效 A");
            else begin
                pending.d=d; pending.d_sample=sample; completed.push_back(pending);
                if (pending.a.opcode inside {4'd0,4'd1}) begin
                    last_write=pending; last_write_valid=1;
                end
                pending_valid=0; d_count++;
            end
        end
        watermark = sample;
    endfunction
endpackage
`endif
