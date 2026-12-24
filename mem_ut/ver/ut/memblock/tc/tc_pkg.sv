//=========================================================
//File name    : tc_pkg.sv
//Author       : OpenAI_Codex
//Module name  : tc_pkg
//Discribution : tc_pkg : package
//Date         : 2026-04-12
//=========================================================
`ifndef TC_PKG__SV
`define TC_PKG__SV

`ifndef TCNT_HAD_INCLUDE_UVM_MACROS
`define TCNT_HAD_INCLUDE_UVM_MACROS
    `include "uvm_macros.svh"
`endif

`include "tc_define.sv"
`include "tc_if.sv"
package tc_pkg;

    import uvm_pkg::*;
    import tcnt_realtime::*;
    import tcnt_dec_base::*;
    import tcnt_common_method::*;
    import tcnt_base_pkg::*;
    import backendToTopBypass_agent_agent_dec::*;
    import backendToTopBypass_agent_agent_pkg::*;
    import fence_agent_agent_dec::*;
    import fence_agent_agent_pkg::*;
    import csr_ctrl_agent_agent_dec::*;
    import csr_ctrl_agent_agent_pkg::*;
    import lsqcommit_agent_agent_dec::*;
    import lsqcommit_agent_agent_pkg::*;
    import lsqenq_agent_agent_dec::*;
    import lsqenq_agent_agent_pkg::*;
    import lintsissue_agent_agent_dec::*;
    import lintsissue_agent_agent_pkg::*;
    import vecissue_agent_agent_dec::*;
    import vecissue_agent_agent_pkg::*;
    import redirect_agent_agent_dec::*;
    import redirect_agent_agent_pkg::*;
    import sbuffer_agent_agent_dec::*;
    import sbuffer_agent_agent_pkg::*;
    import dcache_agent_agent_dec::*;
    import dcache_agent_agent_pkg::*;
    import int_sink_agent_agent_dec::*;
    import int_sink_agent_agent_pkg::*;
    import L2tlb_agent_agent_dec::*;
    import L2tlb_agent_agent_pkg::*;
    import itlb_agent_agent_dec::*;
    import itlb_agent_agent_pkg::*;
    import prefetch_agent_agent_dec::*;
    import prefetch_agent_agent_pkg::*;
    import io_mem_to_ooo_ctrl_agent_agent_dec::*;
    import io_mem_to_ooo_ctrl_agent_agent_pkg::*;
    import io_mem_to_ooo_int_wb_agent_agent_dec::*;
    import io_mem_to_ooo_int_wb_agent_agent_pkg::*;
    import io_mem_to_ooo_vec_wb_agent_agent_dec::*;
    import io_mem_to_ooo_vec_wb_agent_agent_pkg::*;
    import io_mem_to_ooo_wakeup_agent_agent_dec::*;
    import io_mem_to_ooo_wakeup_agent_agent_pkg::*;
    import io_mem_to_ooo_iq_feedback_agent_agent_dec::*;
    import io_mem_to_ooo_iq_feedback_agent_agent_pkg::*;
    import other_ctrl_agent_agent_dec::*;
    import other_ctrl_agent_agent_pkg::*;


    import memblock_dec::*;
    import memblock_common_pkg::*;

    import memblock_env_pkg::*;
    import plus_pkg::*;
    import seq_pkg::*;

    // 软件专项需要已定义的env类型；专用testcase隔离fixture，复用basicTest的ts启动协议。
    `include "memblock_vector_rm_store_plan_checker.sv"
    `include "soft_test/memblock_vector_rm_discovery_soft_vseq.sv"
    `include "soft_test/memblock_vector_rm_context_soft_vseq.sv"
    `include "soft_test/memblock_vector_rm_lifecycle_soft_vseq.sv"
    `include "soft_test/memblock_vector_rm_access_plan_soft_vseq.sv"
    `include "soft_test/memblock_vector_rm_positions_soft_vseq.sv"
    `include "soft_test/memblock_vector_rm_addresses_soft_vseq.sv"
    `include "soft_test/memblock_vector_rm_handoff_soft_vseq.sv"
    `include "soft_test/memblock_vector_rm_commit_soft_vseq.sv"
    `include "soft_test/memblock_vector_rm_store_address_soft_vseq.sv"
    `include "soft_test/memblock_vector_rm_memory_soft_vseq.sv"
    `include "soft_test/memblock_vector_rm_store_plan_soft_vseq.sv"
    `include "memblock_vector_rm_stage_vseq.sv"
    `include "memblock_vector_rm_memory_stage_vseq.sv"
    `include "memblock_vector_rm_result_stage_vseq.sv"
    `include "memblock_vector_rm_actual_directed_vseq.sv"
    `include "memblock_vector_rm_type_sweep_vseq.sv"
    `include "memblock_vector_rm_closeout_vseq.sv"
    `include "memblock_vector_rm_redirect_compare_vseq.sv"
    `include "soft_test/memblock_vector_rm_result_soft_vseq.sv"

    `include "basicTest.sv"
    `include "soft_test_tc_vector_external_timeout_negative.sv"
    `include "soft_test_tc_vector_rm_discovery.sv"
    `include "memblock_virtualization_rm_selftest_vseq.sv"
    `include "tc_dtlb_0501_0504_live.sv"
    `include "tc_dtlb_0505_0508_live.sv"
    `include "tc_dtlb_0801_0806_live.sv"
    `include "tc_rm_cmo_uncache_final.sv"
    `include "tc_base.sv"
    `include "tc_sanity.sv"
    `include "tc_smoke.sv"
    `include "tc_vector_port_smoke.sv"
    `include "tc_vector_service_smoke.sv"
    `include "tc_vector_lifecycle.sv"
    `include "tc_vector_rm_type_sweep.sv"
    `include "tc_vector_lifecycle_known_sta0_exclusion.sv"
    `include "tc_vector_lifecycle_known_sta0_no_rm.sv"
    `include "tc_vector_mixed_regression_no_rm.sv"
    `include "tc_vector_miss_pressure_no_rm.sv"
    `include "tc_vector_framework_no_rm_soft.sv"
    `include "tc_vector_issue_refill.sv"
    `include "tc_wave_learning4.sv"
    `include "tc_vector_rm_retention.sv"
    `include "soft_test_tc_dispatch_smoke.sv"
    `include "soft_test_tc_vector_static.sv"
    `include "soft_test_tc_vector_runtime.sv"
    `include "soft_test_tc_vector_issue.sv"
    `include "soft_test_tc_pma_pmp_csr_fifo.sv"
    `include "soft_test_tc_dispatch_replay_smoke.sv"
    `include "soft_test_tc_dispatch_fault_smoke.sv"
    `include "soft_test_tc_boundary_addr_reuse_gate.sv"
    `include "soft_test_tc_l2tlb_range_lookup.sv"
    `include "soft_test_tc_l2tlb_ppn_reuse.sv"
    `include "soft_test_tc_l2tlb_pbmt_csr_gate.sv"
    `include "soft_test_tc_rm_pbmt_effective_fault.sv"
    `include "soft_test_tc_rm_cmo_translation.sv"
    `include "soft_test_tc_rm_cmo_core.sv"
    `include "soft_test_tc_lsq_amo_admission.sv"
    `include "tc_dispatch_real_smoke.sv"
    `include "tc_dispatch_real_store_smoke.sv"
    `include "tc_dispatch_real_store_wb_smoke.sv"
    `include "tc_dispatch_real_store_sta_wb_smoke.sv"
    `include "tc_dispatch_real_multi_store_wb_smoke.sv"
    `include "tc_dispatch_real_mixed_wb_smoke.sv"
    `include "tc_dispatch_real_mixed_sta_wb_smoke.sv"

endpackage

import tc_pkg::*;

`endif
