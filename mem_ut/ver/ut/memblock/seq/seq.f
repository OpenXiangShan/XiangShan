+incdir+./base_seq_help/soft_test

+incdir+./base_seq_help
+incdir+./base_seq_help/soft_test
+incdir+./base_seq
+incdir+./base_seq/soft_test
+incdir+./virtual_sequence
+incdir+./virtual_sequence/store_unit/0102_20261104
+incdir+./virtual_sequence/soft_test
+incdir+./virtual_sequence/dtlb/0101
+incdir+./virtual_sequence/dtlb/0102
+incdir+./virtual_sequence/dtlb/0103-0105
+incdir+./virtual_sequence/dtlb/0201-0204
+incdir+./virtual_sequence/dtlb/0301-0305
+incdir+./virtual_sequence/dtlb/0306-0307
+incdir+./virtual_sequence/dtlb/0401-0402
+incdir+./virtual_sequence/dtlb/0403-0407
+incdir+./virtual_sequence/dtlb/0501-0504
+incdir+./virtual_sequence/dtlb/0505-0508
+incdir+./virtual_sequence/dtlb/0701-0705
+incdir+./virtual_sequence/dtlb/allstage_mxr_live_20261120
+incdir+./virtual_sequence/dtlb/0601-0605
+incdir+./virtual_sequence/dtlb/0801-0806
+incdir+./csr_scalar_stress/base_seq
+incdir+./csr_scalar_stress/main_sequence
+incdir+./csr_scalar_stress/virtual_sequence
+incdir+../env/src/memblock_rm
+incdir+../env/src
seq_pkg.sv

// ./base_seq_help/memblock_dispatch_types.sv
// ./base_seq_help/rob_order_util.sv
// ./base_seq_help/seq_csr_common.sv
// ./base_seq_help/mmu_csr_runtime_state.sv
// ./base_seq_help/memblock_pma_pmp_model.sv
// ./base_seq_help/memblock_csr_config_state.sv
// ./base_seq_help/memblock_csr_randomizer.sv
// ./base_seq_help/main_control_transaction.sv
// ./base_seq_help/memblock_op_behavior_util.sv
// ./base_seq_help/status_transaction.sv
// ./base_seq_help/memblock_tlb_entry.sv
// ./base_seq_help/common_data_transaction.sv
// ./base_seq_help/lsq_ctrl_model.sv
// ./base_seq_help/tlb_map_builder.sv
// ./base_seq_help/issue_queue_scheduler.sv
// ./base_seq_help/issue_field_assigner.sv
// ./base_seq_help/writeback_status_handler.sv
// ./base_seq_help/dispatch_monitor_batch_handler.sv
// ./base_seq_help/exception_redirect_replay_handler.sv
// ./base_seq_help/lsq_commit_handler.sv
// ./base_seq_help/memblock_backend_cycle_scheduler.sv
// ./base_seq_help/memblock_control_barrier_service.sv
// ./base_seq_help/dispatch_monitor_event_adapter.sv
// ./base_seq_help/memblock_dispatch_base_sequence.sv
// ./base_seq_help/mem_base_sequence.sv
// ./base_seq/soft_test/soft_test_memblock_dispatch_smoke_sequence.sv
// ./base_seq/soft_test/soft_test_memblock_dispatch_fault_smoke_sequence.sv
// ./base_seq/soft_test/soft_test_memblock_dispatch_replay_smoke_sequence.sv
// ./base_seq/soft_test/soft_test_l2tlb_range_lookup_sequence.sv
// ./base_seq/soft_test/soft_test_memblock_pending_mmio_directed_sequence.sv
// ./base_seq/soft_test/soft_test_l2tlb_pbmt_csr_gate_sequence.sv
// ./base_seq/memblock_lsqenq_dispatch_base_sequence.sv
// ./base_seq/memblock_issue_dispatch_base_sequence.sv
// ./base_seq/memblock_lsqcommit_dispatch_base_sequence.sv
// ./base_seq/memblock_flushsb_base_sequence.sv
// ./base_seq/memblock_csr_initial_config_sequence.sv
// ./base_seq/memblock_dynamic_csr_change_sequence.sv
// ./base_seq/memblock_csr_control_base_sequence.sv
// ./base_seq/memblock_sfence_control_base_sequence.sv
// ./base_seq/memblock_redirect_dispatch_base_sequence.sv
// ./base_seq/memblock_l2tlb_base_sequence.sv
// ./base_seq/soft_test/soft_test_l2tlb_ppn_reuse_sequence.sv
// ./base_seq/memblock_main_dispatch_auto_build_main_table_base_sequence.sv
// ./base_seq/memblock_known_sta0_exclusion_build_sequence.sv
// ./base_seq/memblock_miss_pressure_build_sequence.sv
// ./base_seq/memblock_main_dispatch_cbo_directed_sequence.sv
// ./base_seq/memblock_lsq_addr_wait_line_main_sequence.sv
// ./base_seq/memblock_dcache_release_queue_line_main_sequence.sv
// ./base_seq/memblock_dcache_probe_queue_line_main_sequence.sv
// ./base_seq/memblock_dcache_store_merge_line_main_sequence.sv
// ./base_seq/memblock_l2_query_line_main_sequence.sv
// ./base_seq/memblock_sector_line_main_sequence.sv
// ./base_seq/memblock_prefetch_window_line_main_sequence.sv
// ./base_seq/memblock_prefetch_late_line_main_sequence.sv
// ./base_seq/memblock_atomic_replacement_line_main_sequence.sv
// ./base_seq/memblock_load_split_redirect_main_sequence.sv
// ./base_seq/memblock_gpa_redirect_main_sequence.sv
// ./base_seq/memblock_tlb_replay_stage_main_sequence.sv
// ./base_seq/memblock_sq_exception_line_main_sequence.sv
// ./base_seq/memblock_lq_exception_line_main_sequence.sv
// ./base_seq/memblock_main_dispatch_cbo_fault_cold_sequence.sv
// isolated class is in the same included source
// ./base_seq/memblock_main_dispatch_manual_main_table_sequence.sv
// ./base_seq/memblock_main_dispatch_manual_control_main_table_sequence.sv
// ./base_seq/memblock_main_dispatch_cancel_reconcile_sequence.sv
// ./base_seq/memblock_main_dispatch_pbmt_response_fault_sequence.sv
// ../env/src/memblock_virtual_sequencer.sv
// ./virtual_sequence/virtual_base_sequence.sv
// ./virtual_sequence/memblock_frontend_bridge_line_vseq.sv
// ./virtual_sequence/memblock_mmu_sv39_csr_sequence.sv
// ./virtual_sequence/memblock_mmu_sv39_pbmt0_non_nc_csr_sequence.sv
// ./virtual_sequence/memblock_l2tlb_pbmt_toggle_csr_sequence.sv
// ./virtual_sequence/memblock_pending_mmio_directed_vseq.sv
// ./virtual_sequence/memblock_dispatch_real_smoke_vseq.sv
// ./virtual_sequence/memblock_dispatch_real_cbo_directed_vseq.sv
// ./virtual_sequence/memblock_lsq_addr_wait_line_vseq.sv
// ./virtual_sequence/memblock_dcache_grant_forward_line_vseq.sv
// ./virtual_sequence/memblock_dcache_release_queue_line_vseq.sv
// ./virtual_sequence/memblock_dcache_probe_queue_line_vseq.sv
// ./virtual_sequence/memblock_dcache_store_merge_line_vseq.sv
// ./virtual_sequence/memblock_l2_query_line_vseq.sv
// ./virtual_sequence/memblock_sector_line_vseq.sv
// ./virtual_sequence/memblock_lq_cancel_line_vseq.sv
// ./virtual_sequence/memblock_prefetch_window_line_vseq.sv
// ./virtual_sequence/memblock_prefetch_late_line_vseq.sv
// ./virtual_sequence/memblock_atomic_replacement_line_vseq.sv
// ./virtual_sequence/memblock_load_split_redirect_vseq.sv
// ./virtual_sequence/memblock_csr_perf_event_line_vseq.sv
// ./virtual_sequence/memblock_nc_outstanding_line_vseq.sv
// ./virtual_sequence/memblock_pma_pmp_line_vseq.sv
// ./base_seq/memblock_dcachectrl_line_main_sequence.sv
// ./virtual_sequence/memblock_dcachectrl_line_vseq.sv
// ./virtual_sequence/memblock_sq_exception_line_vseq.sv
// ./virtual_sequence/memblock_lq_exception_line_vseq.sv
// ./virtual_sequence/memblock_dispatch_real_cbo_fault_cold_vseq.sv
// isolated class is in the same included source
// ./virtual_sequence/memblock_dispatch_real_mmu_sv39_pbmt0_non_nc_vseq.sv
// ./virtual_sequence/memblock_csr_random_config_vseq.sv
// ./virtual_sequence/memblock_gpa_redirect_vseq.sv
// ./virtual_sequence/memblock_tlb_replay_stage_vseq.sv
// ./virtual_sequence/memblock_dispatch_manual_control_vseq.sv
// ./virtual_sequence/memblock_dispatch_real_cancel_reconcile_vseq.sv
// ./virtual_sequence/memblock_l2tlb_pbmt_response_fault_vseq.sv

// ./base_seq_help/memblock_vector_issue_scheduler.sv
// ./base_seq_help/memblock_vector_issue_payload.sv
// ./base_seq/memblock_vector_issue_dispatch_base_sequence.sv

// ./base_seq_help/soft_test/soft_test_vector_issue_sequence.sv

// ./virtual_sequence/memblock_vector_port_smoke_vseq.sv

// ./base_seq_help/memblock_vector_access_context.sv
// ./base_seq_help/memblock_vector_access_api.svh
// ./virtual_sequence/memblock_vector_context_smoke_vseq.sv
// ./virtual_sequence/memblock_vector_service_smoke_vseq.sv
// Routed PPN sources are included by seq_pkg.sv; do not compile twice.
// ./base_seq_help/memblock_routed_ppn_intent.svh
// ./base_seq_help/memblock_routed_ppn_policy.sv
// ./base_seq_help/memblock_routed_ppn_profile_v2.svh
// ./base_seq/soft_test/soft_test_l2tlb_routed_ppn_sequence.sv
// ./base_seq/memblock_main_dispatch_routed_ppn_sequence.sv
// ./virtual_sequence/soft_test/memblock_l2tlb_routed_ppn_soft_vseq.sv
// ./virtual_sequence/memblock_l2tlb_routed_ppn_vseq.sv

// ./base_seq/memblock_wave_learning_main_sequence.sv
// ./virtual_sequence/memblock_wave_learning_vseq.sv

// ./virtual_sequence/soft_test/memblock_vector_yield_soft_vseq.sv

// ./virtual_sequence/soft_test/memblock_vector_flow_progress_soft_vseq.sv

// ./base_seq_help/memblock_vector_terminal_drain_api.svh
// ./base_seq_help/memblock_vector_terminal_memory_reader.sv
// ./virtual_sequence/soft_test/memblock_vector_terminal_drain_soft_vseq.sv

// memblock_vector_external_provider.sv由seq_pkg在mem_base_sequence之后include

// memblock_scalar_mab_wait_soft_vseq由seq_pkg接入

// memblock_vector_lane_ready_soft_vseq由seq_pkg接入
// memblock_vector_lane_wait_soft_vseq由seq_pkg接入
// memblock_vector_ordered_macro_wait_soft_vseq由seq_pkg接入

// memblock_lane_wait_diagnostic_vseq由seq_pkg接入；仅显式factory override补证

// memblock_vector_lane_wait_api.svh在mem_base_sequence之后由seq_pkg接入
// soft_test_memblock_backend_cycle_sequence.sv and memblock_backend_cycle_selftest_vseq.sv are included by seq_pkg.sv.

// Test-only PMM real-DUT classes included by seq_pkg.sv.
// ./virtual_sequence/memblock_pmm_real_vseq.sv

// memblock_miss_pressure_responder_trace由seq_pkg接入，仅显式短test安装

// 混合发射策略由seq_pkg包含；复用base_seq与virtual_sequence/soft_test搜索路径。
