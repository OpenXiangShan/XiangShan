`include "memblock_compile_params.svh"

`ifdef MEMBLOCK_RM_DCACHECTRL_EN
module dcachectrl_monitor (
    input logic clk, reset,
    input logic a_valid, a_ready,
    input dcachectrl_monitor_pkg::device_a_t a,
    input logic d_valid, d_ready,
    input dcachectrl_monitor_pkg::device_d_t d,
    input dcachectrl_monitor_pkg::pseudo_probe_t tag_probe, data_probe,
    input logic external_a_valid, external_a_ready,
    input logic [47:0] external_a_address
);
    timeunit 1ns;
    timeprecision 1ps;
    import dcachectrl_monitor_pkg::*;

    clocking mon_cb @(posedge clk);
        default input #1step;
        input reset, a_valid, a_ready, a, d_valid, d_ready, d;
        input tag_probe, data_probe;
        input external_a_valid, external_a_ready, external_a_address;
    endclocking

    // 抽象职责：在真实时钟边沿采样接口，和已有 CSR/ROB evidence 共享样本编号。
    initial begin
        forever begin
            longint unsigned edge_time, sample;
            bit a_fire, d_fire;
            device_a_t a_fact;
            device_d_t d_fact;
            pseudo_probe_t tag_fact,data_fact;
            @mon_cb;
            if (mon_cb.reset !== 1'b0 ||
                memblock_sync_pkg::reset_backend_done !== 1'b1 ||
                memblock_sync_pkg::l2tlb_reset_active()) begin
                reset_observations();
            end else begin
                edge_time=$time;
                a_fire=mon_cb.a_valid === 1'b1 && mon_cb.a_ready === 1'b1;
                d_fire=mon_cb.d_valid === 1'b1 && mon_cb.d_ready === 1'b1;
                a_fact=mon_cb.a; d_fact=mon_cb.d;
                tag_fact=mon_cb.tag_probe; data_fact=mon_cb.data_probe;
                if (mon_cb.external_a_valid === 1'b1 && mon_cb.external_a_ready === 1'b1 &&
                    mon_cb.external_a_address[47:7] === {18'b0, CTRL_BASE[29:7]})
                    uvm_pkg::uvm_report_error("DCACHECTRL_ROUTE", "设备寄存器地址错误地发往外部 Uncache");
                memblock_sync_pkg::wait_for_l2tlb_sample_anchor(edge_time,sample);
                publish(a_fire,a_fact,d_fire,d_fact,sample,
                        memblock_sync_pkg::get_l2tlb_current_reset_epoch());
                observe_pseudo(0,tag_fact,sample);
                observe_pseudo(1,data_fact,sample);
            end
        end
    end
endmodule
`endif
