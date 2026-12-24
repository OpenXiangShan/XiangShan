//=========================================================
//File name    : lsqcommit_agent_agent_interface.sv
//Author       : OpenAI_Codex
//Module name  : lsqcommit_agent_agent_interface
//Discribution : lsqcommit_agent_agent_interface : signal interface
//Date         : 2026-04-12
//=========================================================
`ifndef LSQCOMMIT_AGENT_AGENT_INTERFACE__SV
`define LSQCOMMIT_AGENT_AGENT_INTERFACE__SV

`include "memblock_compile_params.svh"

`ifndef DEF_SETUP_TIME
    `define DEF_SETUP_TIME 1
`endif
`ifndef DEF_HOLD_TIME
    `define DEF_HOLD_TIME 1
`endif

interface lsqcommit_agent_agent_interface  (input bit clk,input bit rst_n);

    logic io_ooo_to_mem_lsqio_pendingPtr_flag;
    logic [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] io_ooo_to_mem_lsqio_pendingPtr_value;
    logic io_ooo_to_mem_lsqio_pendingPtrNext_flag;
    logic [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] io_ooo_to_mem_lsqio_pendingPtrNext_value;
    // 只读端直接采样 DUT 两个 ROB 头输入，供 monitor 发现驱动和端口之间的断接。
    wire dut_pendingPtr_flag, dut_pendingPtrNext_flag;
    wire [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] dut_pendingPtr_value, dut_pendingPtrNext_value;
    logic io_ooo_to_mem_flushSb        ;

    logic io_ooo_to_mem_lsqio_pendingMMIOld;
    logic io_ooo_to_mem_lsqio_pendingst;
    logic [3:0] io_ooo_to_mem_lsqio_scommit;
    logic io_ooo_to_mem_isStoreException;

    clocking drv_cb @(posedge clk);
        `ifdef INTERFACE_ADD_DELAY
            default input #`DEF_SETUP_TIME output #`DEF_HOLD_TIME;
        `endif
        output io_ooo_to_mem_lsqio_pendingPtr_flag;
        output io_ooo_to_mem_lsqio_pendingPtr_value;
        output io_ooo_to_mem_lsqio_pendingPtrNext_flag;
        output io_ooo_to_mem_lsqio_pendingPtrNext_value;
        output io_ooo_to_mem_flushSb;

        output io_ooo_to_mem_lsqio_pendingMMIOld;
        output io_ooo_to_mem_lsqio_pendingst;
        output io_ooo_to_mem_lsqio_scommit;
        output io_ooo_to_mem_isStoreException;
    endclocking:drv_cb

    clocking mon_cb @(posedge clk);
        `ifdef INTERFACE_ADD_DELAY
            default input #`DEF_SETUP_TIME output #`DEF_HOLD_TIME;
        `endif
        input  io_ooo_to_mem_lsqio_pendingPtr_flag;
        input  io_ooo_to_mem_lsqio_pendingPtr_value;
        input  io_ooo_to_mem_lsqio_pendingPtrNext_flag;
        input  io_ooo_to_mem_lsqio_pendingPtrNext_value;
        input dut_pendingPtr_flag, dut_pendingPtr_value;
        input dut_pendingPtrNext_flag, dut_pendingPtrNext_value;
        input  io_ooo_to_mem_flushSb;

        input  io_ooo_to_mem_lsqio_pendingMMIOld;
        input  io_ooo_to_mem_lsqio_pendingst;
        input  io_ooo_to_mem_lsqio_scommit;
        input  io_ooo_to_mem_isStoreException;
    endclocking:mon_cb

    modport drv_mp (clocking drv_cb);
    modport mon_mp (clocking mon_cb);

endinterface:lsqcommit_agent_agent_interface

`endif
