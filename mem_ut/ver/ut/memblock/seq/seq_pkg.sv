//=========================================================
//File name    : seq_pkg.sv
//Author       : OpenAI_Codex
//Module name  : seq_pkg
//Discribution : memblock sequence package
//Date         : 2026-05-21
//=========================================================
`ifndef MEMBLOCK_SEQ_PKG__SV
`define MEMBLOCK_SEQ_PKG__SV

`ifndef TCNT_HAD_INCLUDE_UVM_MACROS
`define TCNT_HAD_INCLUDE_UVM_MACROS
    `include "uvm_macros.svh"
`endif

package seq_pkg;

    import uvm_pkg::*;
    import frontend_bridge_agent_dec::*;
    import frontend_bridge_agent_pkg::*;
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
    import plus_pkg::*;

    `include "memblock_dispatch_types.sv"
    `include "memblock_commit_observer.sv"
    `include "rob_order_util.sv"
    `include "seq_csr_common.sv"
    `include "mmu_csr_runtime_state.sv"
    `include "memblock_pma_pmp_model.sv"
    `include "memblock_csr_config_state.sv"
    `include "memblock_csr_randomizer.sv"
    `include "main_control_transaction.sv"
    `include "memblock_op_behavior_util.sv"
    `include "status_transaction.sv"
    `include "memblock_tlb_entry.sv"
    `include "memblock_routed_ppn_policy.sv"
    `include "memblock_routed_ppn_intent.svh"
    `include "tlb_map_builder.sv"
    `include "common_data_transaction.sv"
    `include "lsq_ctrl_model.sv"
    `include "issue_queue_scheduler.sv"
    `include "issue_field_assigner.sv"
    `include "writeback_status_handler.sv"
    `include "dispatch_monitor_batch_handler.sv"
    `include "exception_redirect_replay_handler.sv"
    `include "lsq_commit_handler.sv"
    `include "memblock_backend_cycle_scheduler.sv"
    `include "memblock_control_barrier_service.sv"
    `include "dispatch_monitor_event_adapter.sv"
    `include "memblock_dispatch_base_sequence.sv"
    `include "soft_test_memblock_dispatch_smoke_sequence.sv"
    `include "soft_test_memblock_dispatch_fault_smoke_sequence.sv"
    `include "soft_test_memblock_backend_cycle_sequence.sv"
    `include "soft_test_memblock_dispatch_replay_smoke_sequence.sv"
    `include "soft_test_boundary_addr_reuse_gate_sequence.sv"
    `include "soft_test_l2tlb_range_lookup_sequence.sv"
    `include "soft_test_memblock_pending_mmio_directed_sequence.sv"
    `include "soft_test_memblock_uncache_retry_boost_sequence.sv"
    `include "soft_test_memblock_rob_admission_window_sequence.sv"
    `include "memblock_lsqenq_dispatch_base_sequence.sv"
    `include "soft_test_memblock_lsq_amo_admission_sequence.sv"
    `include "memblock_issue_dispatch_base_sequence.sv"
    `include "memblock_lsqcommit_dispatch_base_sequence.sv"
    `include "memblock_flushsb_base_sequence.sv"
    `include "memblock_csr_initial_config_sequence.sv"
    `include "memblock_dynamic_csr_change_sequence.sv"
    `include "memblock_csr_control_base_sequence.sv"
    `include "memblock_sfence_control_base_sequence.sv"
    `include "memblock_redirect_dispatch_base_sequence.sv"
    `include "memblock_l2tlb_base_sequence.sv"
    `include "soft_test_l2tlb_ppn_reuse_sequence.sv"
    `include "soft_test_l2tlb_routed_ppn_sequence.sv"
    // memblock_main_dispatch_auto_build_main_table_base_sequence 的终态审计
    // 需要调用 mem_access_base_sequence 的共享 memory helper；先声明 responder
    // 基类，再声明依赖它的 main orchestration class。
    `include "mem_base_sequence.sv"
    `include "soft_test_l2tlb_pbmt_csr_gate_sequence.sv"
    `include "memblock_main_dispatch_auto_build_main_table_base_sequence.sv"
    `include "memblock_main_dispatch_cbo_directed_sequence.sv"
    `include "memblock_lsq_addr_wait_line_main_sequence.sv"
    `include "memblock_dcache_release_queue_line_main_sequence.sv"
    `include "memblock_dcache_probe_queue_line_main_sequence.sv"
    `include "memblock_dcache_store_merge_line_main_sequence.sv"
    `include "memblock_l2_query_line_main_sequence.sv"
    `include "memblock_sector_line_main_sequence.sv"
    `include "memblock_prefetch_window_line_main_sequence.sv"
    `include "memblock_prefetch_late_line_main_sequence.sv"
    `include "memblock_sq_exception_line_main_sequence.sv"
    `include "memblock_lq_exception_line_main_sequence.sv"
    `include "memblock_main_dispatch_cbo_fault_cold_sequence.sv"
    `include "memblock_main_dispatch_routed_ppn_sequence.sv"
    `include "memblock_csr_scalar_stress_main_sequence_base.sv"
    `include "memblock_csr_scalar_load_10k_main_sequence.sv"
    `include "memblock_csr_scalar_store_10k_main_sequence.sv"
    `include "memblock_csr_scalar_mixed_10k_main_sequence.sv"
    `include "memblock_csr_scalar_store_sta_std_10k_main_sequence.sv"
    `include "memblock_main_dispatch_manual_main_table_sequence.sv"
    `include "memblock_main_dispatch_manual_control_main_table_sequence.sv"
    `include "memblock_main_dispatch_cancel_reconcile_sequence.sv"
    `include "memblock_main_dispatch_pbmt_response_fault_sequence.sv"
    `include "memblock_rm_dut_writeback_observer.sv"
    `include "memblock_rm_readonly_api.sv"
    `include "soft_test_rm_pbmt_effective_fault_sequence.sv"
    `include "soft_test_pma_pmp_csr_fifo_sequence.sv"
    `include "soft_test_l2_line_history_sequence.sv"
    `include "soft_test_rm_provenance_followup_sequence.sv"
    `include "soft_test_rm_uncache_d_error_ledger_sequence.sv"
    `include "memblock_virtual_sequencer.sv"
    `include "virtual_base_sequence.sv"
    `include "memblock_frontend_bridge_line_vseq.sv"
    `include "memblock_backend_cycle_selftest_vseq.sv"
    `include "memblock_backend_transport_selftest_vseq.sv"
    `include "memblock_mmu_sv39_csr_sequence.sv"
    `include "memblock_mmu_sv39_pbmt0_non_nc_csr_sequence.sv"
    `include "memblock_l2tlb_pbmt_toggle_csr_sequence.sv"
    `include "memblock_pending_mmio_directed_vseq.sv"
    `include "memblock_uncache_retry_boost_directed_vseq.sv"
    `include "memblock_rob_admission_window_directed_vseq.sv"
    `include "memblock_l2_line_history_directed_vseq.sv"
    `include "memblock_rm_provenance_followup_directed_vseq.sv"
    `include "memblock_rm_uncache_d_error_ledger_directed_vseq.sv"
    `include "memblock_dispatch_real_smoke_vseq.sv"
    `include "memblock_dispatch_real_cbo_directed_vseq.sv"
    `include "memblock_lsq_addr_wait_line_vseq.sv"
    `include "memblock_dcache_grant_forward_line_vseq.sv"
    `include "memblock_dcache_release_queue_line_vseq.sv"
    `include "memblock_dcache_probe_queue_line_vseq.sv"
    `include "memblock_dcache_store_merge_line_vseq.sv"
    `include "memblock_l2_query_line_vseq.sv"
    `include "memblock_sector_line_vseq.sv"
    `include "memblock_prefetch_window_line_vseq.sv"
    `include "memblock_prefetch_late_line_vseq.sv"
    `include "memblock_csr_perf_event_line_vseq.sv"
    `include "memblock_nc_outstanding_line_vseq.sv"
    `include "memblock_dcachectrl_line_main_sequence.sv"
    `include "memblock_pma_pmp_line_vseq.sv"
    `include "memblock_dcachectrl_line_vseq.sv"
    `include "memblock_sq_exception_line_vseq.sv"
    `include "memblock_lq_exception_line_vseq.sv"
    `include "memblock_dispatch_real_cbo_fault_cold_vseq.sv"
    `include "memblock_l2tlb_routed_ppn_vseq.sv"
    `include "soft_test/memblock_l2tlb_routed_ppn_soft_vseq.sv"
    `include "memblock_dispatch_real_mmu_sv39_pbmt0_non_nc_vseq.sv"
    `include "memblock_csr_random_config_vseq.sv"
    `include "memblock_pmm_real_vseq.sv"
    `include "memblock_csr_mapping_transport_negative_vseq.sv"
    `include "memblock_virtualization_framework_selftest_vseq.sv"
    `include "memblock_csr_scalar_stress_vseq_base.sv"
    `include "memblock_csr_scalar_load_10k_vseq.sv"
    `include "memblock_csr_scalar_store_10k_vseq.sv"
    `include "memblock_csr_scalar_mixed_10k_vseq.sv"
    `include "memblock_csr_scalar_store_sta_std_10k_vseq.sv"
    `include "memblock_dispatch_manual_control_vseq.sv"
    `include "memblock_dispatch_real_cancel_reconcile_vseq.sv"
    `include "memblock_l2tlb_pbmt_response_fault_vseq.sv"
    `include "memblock_dtlb_hwpf_training_vseq.sv"
    `include "memblock_dtlb_0101_source_vseq.sv"
    `include "memblock_dtlb_0102_pipeline_vseq.sv"
    `include "memblock_dtlb_0103_0105_vseq.sv"
    `include "dtlb/0201-0204/memblock_dtlb_0201_0204_vseq.sv"
    `include "dtlb/0301-0305/memblock_dtlb_0301_0305_vseq.sv"
    `include "dtlb/0401-0402/memblock_dtlb_0401_0402_vseq.sv"
    `include "dtlb/0501-0504/memblock_dtlb_0501_0504_vseq.sv"
    `include "dtlb/0505-0508/memblock_dtlb_0505_0508_vseq.sv"
    `include "dtlb/0701-0705/memblock_dtlb_0701_0705_vseq.sv"
    `include "dtlb/allstage_mxr_live_20261120/memblock_dtlb_allstage_mxr_live_vseq.sv"
    `include "dtlb/0601-0605/memblock_dtlb_0601_0605_vseq.sv"
    `include "dtlb/0801-0806/memblock_dtlb_0801_0806_vseq.sv"
    `include "dtlb/0801-0806/memblock_dtlb_0804_live_vseq.sv"
    `include "dtlb/0403-0407/memblock_dtlb_0403_0407_vseq.sv"
    `include "dtlb/0306-0307/memblock_dtlb_0306_0307_vseq.sv"

    `include "store_unit/0102_20261104/memblock_storeunit_0102_vseq.sv"

endpackage

import seq_pkg::*;

`endif
