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

    typedef struct packed {
        logic in_fire, out_fire, out_valid;
        logic [7:0] in_bank, out_bank;
        logic [511:0] in_xor_mask, out_xor_mask;
    } pseudo_probe_t;

    // 主表在发射前固定场景选择，跨复位保留。各路握手证据按复位代次清空。
    bit expect_pseudo_zero;
    // 实际 CTRL 写应答打开和关闭窗口。-1 表示已关闭，下一路依次为 Tag 和 Data。
    int active_component, next_component;
    longint unsigned enable_sample, disable_sample;
    longint unsigned pseudo_in_sample[2], pseudo_out_sample[2];
    logic [1:0] pseudo_out_valid;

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
        active_component=-1; next_component=0; enable_sample=0; disable_sample=0;
        foreach (pseudo_in_sample[i]) begin
            pseudo_in_sample[i]=0; pseudo_out_sample[i]=0;
        end
        pseudo_out_valid='0;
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
                    if (expect_pseudo_zero && pending.a.address===CTRL_BASE &&
                        pending.a.mask===8'hff) begin
                        if (pending.a.data inside {64'h17,64'h1f}) begin
                            if (active_component!=-1 || next_component>1 ||
                                int'(pending.a.data[3])!=next_component ||
                                (next_component==1 && pseudo_out_sample[0]==0))
                                uvm_pkg::uvm_report_error("DCACHECTRL_PSEUDO", "使能次序或上一组件排空错误");
                            else begin
                                active_component=next_component;
                                enable_sample=sample; disable_sample=0; next_component++;
                            end
                        end else if (pending.a.data===64'h0) begin
                            if (active_component<0 || pseudo_in_sample[active_component]==0)
                                uvm_pkg::uvm_report_error("DCACHECTRL_PSEUDO", "关闭前未见合法输入握手");
                            active_component=-1; disable_sample=sample;
                        end
                    end
                end
                pending_valid=0; d_count++;
            end
        end
        watermark = sample;
    endfunction

    // 抽象职责：核对零翻转项在真实 CTRL 窗口内入队，并在关闭后原样出队。
    function automatic void observe_pseudo(int i, pseudo_probe_t probe, longint unsigned sample);
        if (!expect_pseudo_zero) return;
        pseudo_out_valid[i]=probe.out_valid;
        if ($isunknown({probe.in_fire,probe.out_valid,probe.out_fire}))
            uvm_pkg::uvm_report_error("DCACHECTRL_PSEUDO","伪错误握手含未知值");
        if (pseudo_in_sample[i]!=0 && pseudo_out_sample[i]==0 &&
            (probe.out_valid!==1'b1 || probe.out_bank!==8'h01 || probe.out_xor_mask!=='0))
            uvm_pkg::uvm_report_error("DCACHECTRL_PSEUDO","伪错误在消费前丢失或载荷变化");
        if (probe.in_fire === 1'b1) begin
            if (active_component!=i || sample<=enable_sample || pseudo_in_sample[i]!=0 ||
                probe.in_bank!==8'h01 || probe.in_xor_mask!=='0)
                uvm_pkg::uvm_report_error("DCACHECTRL_PSEUDO",
                    $sformatf("组件 %0d 输入错误 sample=%0d active=%0d bank=%h",
                        i,sample,active_component,probe.in_bank));
            else begin
                pseudo_in_sample[i]=sample;
                uvm_pkg::uvm_report_info("DCACHECTRL_PSEUDO",
                    $sformatf("component=%0d stage=IN sample=%0d enable=%0d bank=01 xor=0",i,sample,enable_sample),
                    uvm_pkg::UVM_LOW);
            end
        end
        if (probe.out_fire === 1'b1) begin
            if (active_component!=-1 || disable_sample==0 || sample<=disable_sample ||
                pseudo_in_sample[i]<=enable_sample || pseudo_in_sample[i]>=disable_sample ||
                pseudo_out_sample[i]!=0 || probe.out_bank!==8'h01 || probe.out_xor_mask!=='0)
                uvm_pkg::uvm_report_error("DCACHECTRL_PSEUDO",
                    $sformatf("组件 %0d 输出错误 sample=%0d active=%0d disable=%0d bank=%h",
                        i,sample,active_component,disable_sample,probe.out_bank));
            else begin
                pseudo_out_sample[i]=sample;
                uvm_pkg::uvm_report_info("DCACHECTRL_PSEUDO",
                    $sformatf("component=%0d stage=OUT sample=%0d disable=%0d bank=01 xor=0",i,sample,disable_sample),
                    uvm_pkg::UVM_LOW);
            end
        end
    endfunction
endpackage
`endif
