`ifndef _BASICTEST_SV
`define  _BASICTEST_SV

//import seqlib_pkg::*;
//import tc_pkg::*;
class basicTest extends tcnt_test_base ;
      plus    plus_args ;
      memblock_env env;
      memblock_env_cfg real_smoke_cfg;
      string main_vseq_name;
      uvm_object_wrapper main_vseq_wrapper;
      `uvm_component_utils(basicTest)
      virtual tc_if rst_vif;

      function new(string name = "basicTest", uvm_component parent);
          super.new(name,parent);
          plus_args = new();
          main_vseq_name = "";
      endfunction:new

      function bit vseq_starts_l2tlb(input string vseq_name);
          return (vseq_name inside {"memblock_vector_rm_actual_directed_vseq","memblock_vector_rm_redirect_compare_vseq",
                  "memblock_vector_writeback_smoke_vseq","memblock_vector_fof_truncate_vseq",
                  "memblock_vector_redirect_smoke_vseq","memblock_vector_redirect_self_smoke_vseq","memblock_vector_redirect_partial_smoke_vseq"}) ||
                  vseq_name == "memblock_l2tlb_routed_ppn_vseq" ||
                 vseq_name == "memblock_dispatch_real_smoke_vseq" ||
                 vseq_name == "memblock_dispatch_real_cbo_directed_vseq" ||
                 vseq_name == "memblock_lsq_addr_wait_line_vseq" ||
                 vseq_name == "memblock_dcache_grant_forward_line_vseq" ||
                 vseq_name == "memblock_dcache_release_queue_line_vseq" ||
                 vseq_name == "memblock_dcache_probe_queue_line_vseq" ||
                 vseq_name == "memblock_dcache_store_merge_line_vseq" ||
                 vseq_name == "memblock_l2_query_line_vseq" ||
                 vseq_name == "memblock_sector_line_vseq" ||
                 vseq_name == "memblock_prefetch_window_line_vseq" ||
                 vseq_name == "memblock_prefetch_late_line_vseq" ||
                 vseq_name == "memblock_atomic_replacement_line_vseq" ||
                 vseq_name == "memblock_lr_replacement_line_vseq" ||
                 vseq_name == "memblock_load_split_redirect_vseq" ||
                 vseq_name == "memblock_lsq_adjacent_mask_line_vseq" ||
                 vseq_name == "memblock_lsq_replay_slot_sweep_101_vseq" ||
                 vseq_name == "memblock_lsq_replay_slot_sweep_111_vseq" ||
                 vseq_name == "memblock_lsq_replay_slot_sweep_011_vseq" ||
                 vseq_name == "memblock_lsq_replay_slot_sweep_001_vseq" ||
                 vseq_name == "memblock_nc_outstanding_line_vseq" ||
                 vseq_name == "memblock_pma_pmp_line_vseq" ||
                 vseq_name == "memblock_dcachectrl_line_vseq" ||
                 vseq_name == "memblock_sq_exception_line_vseq" ||
                 vseq_name == "memblock_sq_exception_overlap_line_vseq" ||
                 vseq_name == "memblock_lq_exception_empty_line_vseq" ||
                 vseq_name == "memblock_lq_exception_keep_line_vseq" ||
                 vseq_name == "memblock_lq_exception_replace_line_vseq" ||
                 vseq_name == "memblock_lsq_data_wait_line_vseq" ||
                 vseq_name == "memblock_csr_perf_event_line_vseq" ||
                 vseq_name == "memblock_dispatch_real_cbo_fault_cold_vseq" ||
                 vseq_name == "memblock_dispatch_real_cbo_fault_cold_isolated_vseq" ||
                 vseq_name == "memblock_dispatch_real_mmu_sv39_pbmt0_non_nc_vseq" ||
                  vseq_name == "memblock_dtlb_hwpf_training_vseq" ||
                  vseq_name == "memblock_dtlb_sms_training_vseq" ||
                  vseq_name == "memblock_sector_training_vseq" ||
                  // 正式DTLB专项显式持有唯一responder及静态CSR/Fence。
                  vseq_name == "memblock_dtlb_0501_0504_vseq" ||
                  vseq_name == "memblock_dtlb_05_allocation_vseq" ||
                  vseq_name == "memblock_dtlb_05_merge_vseq" ||
                  vseq_name == "memblock_dtlb_05_integration_vseq" ||
                  vseq_name == "memblock_dtlb_0505_0508_vseq" ||
                  vseq_name == "memblock_dtlb_0505_stall_vseq" ||
                  vseq_name == "memblock_dtlb_0506_multi_vseq" ||
                  vseq_name == "memblock_dtlb_0508_reorder_vseq" ||
                  vseq_name == "memblock_dtlb_0508_route_vseq" ||
                  vseq_name == "memblock_dtlb_0804_live_vseq" ||
                 vseq_name == "memblock_dispatch_manual_control_vseq" ||
                 vseq_name == "memblock_csr_random_config_vseq" ||
                 vseq_name == "memblock_gpa_redirect_vseq" ||
                  vseq_name == "memblock_tlb_replay_stage_vseq" ||
                 vseq_name == "memblock_pmm10_real_vseq" ||
                 vseq_name == "memblock_pmm11_real_vseq" ||
                 vseq_name == "memblock_pmm00_preaf_real_vseq" ||
                 vseq_name == "memblock_pmm_s2_alias_real_vseq" ||
                 vseq_name == "memblock_csr_scalar_load_10k_vseq" ||
                 vseq_name == "memblock_csr_scalar_store_10k_vseq" ||
                 vseq_name == "memblock_csr_scalar_mixed_10k_vseq" ||
                 vseq_name == "memblock_csr_scalar_store_sta_std_10k_vseq" ||
                 vseq_name == "memblock_dispatch_real_cancel_reconcile_vseq" ||
                 vseq_name == "memblock_l2tlb_pbmt_response_fault_vseq";
      endfunction:vseq_starts_l2tlb

      // 中文注释：只有这些专项 VSEQ 可以成为 active control topology 的显式
      // worker/main sequence owner；普通 VSEQ 不能因为 plus=1/3 被隐式扩展为控制场景。
      function bit vseq_supports_control_worker_topology(input string vseq_name);
          return vseq_name == "memblock_virtualization_framework_selftest_vseq" ||
                 vseq_name == "memblock_csr_mapping_transport_negative_vseq" ||
                 vseq_name == "memblock_vector_rm_actual_directed_vseq" ||
                 vseq_name == "memblock_vector_rm_redirect_compare_vseq" ||
                 vseq_name == "memblock_dispatch_real_smoke_vseq" ||
                 vseq_name == "memblock_dispatch_real_cbo_directed_vseq" ||
                 vseq_name == "memblock_dispatch_real_cbo_fault_cold_vseq" ||
                 vseq_name == "memblock_dispatch_real_cbo_fault_cold_isolated_vseq" ||
                 vseq_name == "memblock_dispatch_manual_control_vseq" ||
                 vseq_name == "memblock_csr_random_config_vseq" ||
                 vseq_name == "memblock_gpa_redirect_vseq" ||
                 vseq_name == "memblock_tlb_replay_stage_vseq" ||
                 vseq_name == "memblock_pmm10_real_vseq" ||
                 vseq_name == "memblock_pmm11_real_vseq" ||
                 vseq_name == "memblock_pmm00_preaf_real_vseq" ||
                 vseq_name == "memblock_pmm_s2_alias_real_vseq" ||
                 vseq_name == "memblock_csr_scalar_load_10k_vseq" ||
                 vseq_name == "memblock_csr_scalar_store_10k_vseq" ||
                 vseq_name == "memblock_csr_scalar_mixed_10k_vseq" ||
                 vseq_name == "memblock_csr_scalar_store_sta_std_10k_vseq";
      endfunction:vseq_supports_control_worker_topology

      // 中文注释：real-smoke 的 disabled topology 由 VSEQ 持续驱动静态 Sv39 CSR。
      // CSR/Fence agent 的 main_phase default sequence 必须换成无 producer 基类，
      // 否则旧 default sequence 会在同一个 sequencer 上插入随机 CSR 或 SFence。
      function bit vseq_owns_static_mmu_csr(input string vseq_name);
          return ((vseq_name inside {"memblock_vector_rm_actual_directed_vseq","memblock_vector_rm_redirect_compare_vseq",
                  "memblock_vector_writeback_smoke_vseq","memblock_vector_fof_truncate_vseq",
                  "memblock_vector_redirect_smoke_vseq","memblock_vector_redirect_self_smoke_vseq","memblock_vector_redirect_partial_smoke_vseq"}) ||
                  vseq_name == "memblock_l2tlb_routed_ppn_vseq" ||
                  vseq_name == "memblock_dispatch_real_smoke_vseq" ||
                  vseq_name == "memblock_dispatch_real_cbo_directed_vseq" ||
                  vseq_name == "memblock_lsq_addr_wait_line_vseq" ||
                  vseq_name == "memblock_dcache_grant_forward_line_vseq" ||
                  vseq_name == "memblock_dcache_release_queue_line_vseq" ||
                  vseq_name == "memblock_dcache_probe_queue_line_vseq" ||
                  vseq_name == "memblock_dcache_store_merge_line_vseq" ||
                  vseq_name == "memblock_l2_query_line_vseq" ||
                  vseq_name == "memblock_sector_line_vseq" ||
                  vseq_name == "memblock_prefetch_window_line_vseq" ||
                  vseq_name == "memblock_prefetch_late_line_vseq" ||
                  vseq_name == "memblock_atomic_replacement_line_vseq" ||
                  vseq_name == "memblock_lr_replacement_line_vseq" ||
                  vseq_name == "memblock_load_split_redirect_vseq" ||
                  vseq_name == "memblock_lsq_adjacent_mask_line_vseq" ||
                  vseq_name == "memblock_lsq_replay_slot_sweep_101_vseq" ||
                  vseq_name == "memblock_lsq_replay_slot_sweep_111_vseq" ||
                  vseq_name == "memblock_lsq_replay_slot_sweep_011_vseq" ||
                  vseq_name == "memblock_lsq_replay_slot_sweep_001_vseq" ||
                  vseq_name == "memblock_nc_outstanding_line_vseq" ||
                  vseq_name == "memblock_pma_pmp_line_vseq" ||
                  vseq_name == "memblock_dcachectrl_line_vseq" ||
                  vseq_name == "memblock_sq_exception_line_vseq" ||
                  vseq_name == "memblock_sq_exception_overlap_line_vseq" ||
                  vseq_name == "memblock_lq_exception_empty_line_vseq" ||
                  vseq_name == "memblock_lq_exception_keep_line_vseq" ||
                  vseq_name == "memblock_lq_exception_replace_line_vseq" ||
                  vseq_name == "memblock_lsq_data_wait_line_vseq" ||
                  vseq_name == "memblock_csr_perf_event_line_vseq" ||
                 vseq_name == "memblock_dispatch_real_cbo_fault_cold_vseq" ||
                 vseq_name == "memblock_dispatch_real_cbo_fault_cold_isolated_vseq" ||
                  vseq_name == "memblock_dispatch_real_mmu_sv39_pbmt0_non_nc_vseq" ||
                  vseq_name == "memblock_dtlb_hwpf_training_vseq" ||
                  vseq_name == "memblock_dtlb_sms_training_vseq" ||
                  vseq_name == "memblock_sector_training_vseq" ||
                  // 正式DTLB专项显式持有唯一responder及静态CSR/Fence。
                  vseq_name == "memblock_dtlb_0501_0504_vseq" ||
                  vseq_name == "memblock_dtlb_05_allocation_vseq" ||
                  vseq_name == "memblock_dtlb_05_merge_vseq" ||
                  vseq_name == "memblock_dtlb_05_integration_vseq" ||
                  vseq_name == "memblock_dtlb_0505_0508_vseq" ||
                  vseq_name == "memblock_dtlb_0505_stall_vseq" ||
                  vseq_name == "memblock_dtlb_0506_multi_vseq" ||
                  vseq_name == "memblock_dtlb_0508_reorder_vseq" ||
                  vseq_name == "memblock_dtlb_0508_route_vseq" ||
                  vseq_name == "memblock_dtlb_0804_live_vseq" ||
                  vseq_name == "memblock_l2tlb_pbmt_response_fault_vseq") &&
                 !memblock_sync_pkg::uses_control_barrier_topology();
      endfunction:vseq_owns_static_mmu_csr

      function void initialize_l2tlb_testcase_lifecycle();
          bit needs_response;
          memblock_sync_pkg::memblock_l2tlb_responder_mode_e responder_mode;
          memblock_sync_pkg::memblock_l2tlb_dispatch_topology_e dispatch_topology;
          memblock_sync_pkg::memblock_l2tlb_start_mode_e start_mode;

          // basicTest only starts the selected virtual sequence.  Keep the
          // default responder plus from creating an unowned responder when
          // that sequence is not a dispatch topology.
          needs_response = seq_csr_common::get_l2tlb_seq_en() &&
                           vseq_starts_l2tlb(main_vseq_name);
          responder_mode = needs_response ?
              memblock_sync_pkg::MEMBLOCK_L2TLB_RESPONDER_ENABLED :
              memblock_sync_pkg::MEMBLOCK_L2TLB_RESPONDER_DISABLED;
          dispatch_topology = vseq_starts_l2tlb(main_vseq_name) ?
              memblock_sync_pkg::MEMBLOCK_L2TLB_TOPOLOGY_DISPATCH_ACTIVE :
              memblock_sync_pkg::MEMBLOCK_L2TLB_TOPOLOGY_NO_DISPATCH;
          if (!needs_response) begin
              start_mode = memblock_sync_pkg::MEMBLOCK_L2TLB_START_DISABLED;
          end
          else if (vseq_starts_l2tlb(main_vseq_name)) begin
              start_mode = memblock_sync_pkg::MEMBLOCK_L2TLB_START_EXPLICIT;
          end
          else begin
              start_mode = memblock_sync_pkg::MEMBLOCK_L2TLB_START_DISABLED;
          end
          memblock_sync_pkg::initialize_l2tlb_testcase_lifecycle(
              responder_mode,
              dispatch_topology,
              start_mode,
              needs_response,
              memblock_sync_pkg::l2tlb_responder_active,
              get_type_name());
          if (seq_csr_common::get_l2tlb_seq_en() && !needs_response) begin
              `uvm_info(get_type_name(),
                        "MEMBLOCK_L2TLB_SEQ_EN is ignored because the selected basicTest VSEQ has no dispatch topology",
                        UVM_LOW)
          end
      endfunction:initialize_l2tlb_testcase_lifecycle

      virtual function void build_phase(uvm_phase phase);

            uvm_cmdline_processor uvm_cmdline_proc;
            super.build_phase(phase);
                    seq_csr_common::reload_from_plus();
            real_smoke_cfg = memblock_env_cfg::type_id::create("real_smoke_cfg");
            void'(real_smoke_cfg.randomize());
            configure_real_env_cfg(real_smoke_cfg);
            uvm_config_db#(memblock_env_cfg)::set(this, "env", "cfg", real_smoke_cfg);
            this.env = memblock_env::type_id::create("env", this);
            // Long real-dispatch stress presets can require more than 10 ms
            // of simulation time to drain fault/redirect/replay traffic.
            // Keep the timeout as a testbench safety bound without cutting
            // off a legal 100000-request run before terminal retirement.
            uvm_top.set_timeout(100000us,1);
            uvm_cmdline_proc = uvm_cmdline_processor::get_inst();
            `uvm_info(get_type_name(),"enter test_build_phase",UVM_LOW)

            main_vseq_name = "virtual_base_sequence";
            if (!$value$plusargs("VSEQ_MAIN=%s", main_vseq_name)) begin
                void'(uvm_cmdline_proc.get_arg_value("+VSEQ_MAIN=", main_vseq_name));
            end
            // 前端桥在独立场景中才需要 active agent；其他用例仍保持顶层输入 idle。
            real_smoke_cfg.u_frontend_bridge_agent_cfg.enabled =
                (main_vseq_name == "memblock_frontend_bridge_line_vseq");
            // 负向自测依赖两个 driver 分别注入 fence 和 CSR 的运输故障。
            // 在子组件 build 前绑定本用例的实例，避免由回归参数拼装测试拓扑。
            if (main_vseq_name == "memblock_csr_mapping_transport_negative_vseq") begin
                set_inst_override_by_type(
                    "env.u_fence_agent_agent.drv",
                    fence_agent_agent_driver::get_type(),
                    memblock_csr_mapping_negative_fence_driver::get_type());
                set_inst_override_by_type(
                    "env.u_csr_ctrl_agent_agent.drv",
                    csr_ctrl_agent_agent_driver::get_type(),
                    memblock_csr_mapping_negative_csr_driver::get_type());
            end
            // 中文注释：basicTest 先解析 VSEQ_MAIN，再冻结 topology 并校验场景能力；
            // VSEQ 本身只读 snapshot，不拥有 mode 的设置或修正权限。
            seq_csr_common::initialize_control_worker_topology_from_plus(get_type_name());
            seq_csr_common::check_control_worker_dispatch_capability(
                vseq_supports_control_worker_topology(main_vseq_name), main_vseq_name);
            // 中文注释：active-control worker 或 disabled-topology 的静态 Sv39 CSR 都由
            // 选中 VSEQ 显式持有 CSR/Fence producer。main_phase 默认 sequence 必须安装
            // 无 producer 的 idle 基类，避免 agent fallback/default sequence 插入随机 item。
            if (memblock_sync_pkg::uses_control_barrier_topology() ||
                vseq_owns_static_mmu_csr(main_vseq_name)) begin
                uvm_config_db#(uvm_object_wrapper)::set(
                    this,
                    "env.u_csr_ctrl_agent_agent.sqr.main_phase",
                    "default_sequence",
                    tcnt_default_sequence_base#(csr_ctrl_agent_agent_xaction)::type_id::get());
                uvm_config_db#(uvm_object_wrapper)::set(
                    this,
                    "env.u_fence_agent_agent.sqr.main_phase",
                    "default_sequence",
                    tcnt_default_sequence_base#(fence_agent_agent_xaction)::type_id::get());
            end
            if (get_type_name()=="basicTest" && main_vseq_name=="memblock_dispatch_real_smoke_vseq" &&
                seq_csr_common::vector_generation_enabled()) begin
                // 双 RM 混合入口复用主回归的 STA 保持、重发选路和逐请求等待检查。
                if (seq_csr_common::get_op_class_int_load_wt() != 0 ||
                    seq_csr_common::get_op_class_fp_load_wt() != 0 ||
                    seq_csr_common::get_op_class_store_wt() != 0 ||
                    seq_csr_common::get_op_class_prefetch_wt() != 0 ||
                    seq_csr_common::get_op_class_amo_wt() != 0 ||
                    seq_csr_common::get_op_class_cbo_wt() != 0)
                    uvm_factory::get().set_type_override_by_type(
                        memblock_issue_dispatch_base_sequence::get_type(),
                        memblock_mixed_issue_dispatch_base_sequence::get_type());
                uvm_config_db#(bit)::set(this,"env.u_vector_merge_observer","capture_enabled",1);
                real_smoke_cfg.u_io_mem_to_ooo_vec_wb_agent_agent_cfg.mon_sw=tcnt_dec_base::ON;
            end
            if(main_vseq_name inside {"memblock_vector_rm_actual_directed_vseq","memblock_vector_rm_redirect_compare_vseq",
                "memblock_vector_writeback_smoke_vseq","memblock_vector_fof_truncate_vseq",
                "memblock_vector_redirect_smoke_vseq","memblock_vector_redirect_self_smoke_vseq","memblock_vector_redirect_partial_smoke_vseq"}) begin
                uvm_config_db#(bit)::set(this,"env.u_vector_merge_observer","capture_enabled",1);
                // 这些向量专项不运行标量 RM；只影响当前 test 工厂。
                uvm_factory::get().set_type_override_by_name("memblock_rm","memblock_vector_port_rm");
                real_smoke_cfg.u_io_mem_to_ooo_ctrl_agent_agent_cfg.mon_sw=tcnt_dec_base::ON;
                real_smoke_cfg.u_io_mem_to_ooo_vec_wb_agent_agent_cfg.mon_sw=tcnt_dec_base::ON;
                real_smoke_cfg.u_io_mem_to_ooo_int_wb_agent_agent_cfg.mon_sw=tcnt_dec_base::OFF;
                real_smoke_cfg.u_io_mem_to_ooo_iq_feedback_agent_agent_cfg.mon_sw=tcnt_dec_base::ON;
                real_smoke_cfg.u_io_mem_to_ooo_wakeup_agent_agent_cfg.mon_sw=tcnt_dec_base::OFF;
                uvm_config_db#(uvm_object_wrapper)::set(this,"env.u_backendToTopBypass_agent_agent.sqr.main_phase",
                    "default_sequence",tcnt_default_sequence_base#(backendToTopBypass_agent_agent_xaction)::type_id::get());
                uvm_config_db#(uvm_object_wrapper)::set(this,"env.u_fence_agent_agent.sqr.main_phase",
                    "default_sequence",tcnt_default_sequence_base#(fence_agent_agent_xaction)::type_id::get());
                uvm_config_db#(uvm_object_wrapper)::set(this,"env.u_csr_ctrl_agent_agent.sqr.main_phase",
                    "default_sequence",tcnt_default_sequence_base#(csr_ctrl_agent_agent_xaction)::type_id::get());
                uvm_config_db#(uvm_object_wrapper)::set(this,"env.u_lsqcommit_agent_agent.sqr.main_phase",
                    "default_sequence",tcnt_default_sequence_base#(lsqcommit_agent_agent_xaction)::type_id::get());
                uvm_config_db#(uvm_object_wrapper)::set(this,"env.u_lsqenq_agent_agent.sqr.main_phase",
                    "default_sequence",tcnt_default_sequence_base#(lsqenq_agent_agent_xaction)::type_id::get());
                uvm_config_db#(uvm_object_wrapper)::set(this,"env.u_lintsissue_agent_agent.sqr.main_phase",
                    "default_sequence",tcnt_default_sequence_base#(lintsissue_agent_agent_xaction)::type_id::get());
                uvm_config_db#(uvm_object_wrapper)::set(this,"env.u_vecissue_agent_agent.sqr.main_phase",
                    "default_sequence",tcnt_default_sequence_base#(vecissue_agent_agent_xaction)::type_id::get());
                uvm_config_db#(uvm_object_wrapper)::set(this,"env.u_redirect_agent_agent.sqr.main_phase",
                    "default_sequence",tcnt_default_sequence_base#(redirect_agent_agent_xaction)::type_id::get());
                uvm_config_db#(uvm_object_wrapper)::set(this,"env.u_sbuffer_agent_agent.sqr.main_phase",
                    "default_sequence",tcnt_default_sequence_base#(sbuffer_agent_agent_xaction)::type_id::get());
                uvm_config_db#(uvm_object_wrapper)::set(this,"env.u_dcache_agent_agent.sqr.main_phase",
                    "default_sequence",tcnt_default_sequence_base#(dcache_agent_agent_xaction)::type_id::get());
                uvm_config_db#(uvm_object_wrapper)::set(this,"env.u_int_sink_agent_agent.sqr.main_phase",
                    "default_sequence",tcnt_default_sequence_base#(int_sink_agent_agent_xaction)::type_id::get());
                uvm_config_db#(uvm_object_wrapper)::set(this,"env.u_L2tlb_agent_agent.sqr.main_phase",
                    "default_sequence",tcnt_default_sequence_base#(L2tlb_agent_agent_xaction)::type_id::get());
                uvm_config_db#(uvm_object_wrapper)::set(this,"env.u_itlb_agent_agent.sqr.main_phase",
                    "default_sequence",tcnt_default_sequence_base#(itlb_agent_agent_xaction)::type_id::get());
                uvm_config_db#(uvm_object_wrapper)::set(this,"env.u_prefetch_agent_agent.sqr.main_phase",
                    "default_sequence",tcnt_default_sequence_base#(prefetch_agent_agent_xaction)::type_id::get());
                uvm_config_db#(uvm_object_wrapper)::set(this,"env.u_io_mem_to_ooo_ctrl_agent_agent.sqr.main_phase",
                    "default_sequence",tcnt_default_sequence_base#(io_mem_to_ooo_ctrl_agent_agent_xaction)::type_id::get());
                uvm_config_db#(uvm_object_wrapper)::set(this,"env.u_io_mem_to_ooo_int_wb_agent_agent.sqr.main_phase",
                    "default_sequence",tcnt_default_sequence_base#(io_mem_to_ooo_int_wb_agent_agent_xaction)::type_id::get());
                uvm_config_db#(uvm_object_wrapper)::set(this,"env.u_io_mem_to_ooo_vec_wb_agent_agent.sqr.main_phase",
                    "default_sequence",tcnt_default_sequence_base#(io_mem_to_ooo_vec_wb_agent_agent_xaction)::type_id::get());
                uvm_config_db#(uvm_object_wrapper)::set(this,"env.u_io_mem_to_ooo_wakeup_agent_agent.sqr.main_phase",
                    "default_sequence",tcnt_default_sequence_base#(io_mem_to_ooo_wakeup_agent_agent_xaction)::type_id::get());
                uvm_config_db#(uvm_object_wrapper)::set(this,"env.u_io_mem_to_ooo_iq_feedback_agent_agent.sqr.main_phase",
                    "default_sequence",tcnt_default_sequence_base#(io_mem_to_ooo_iq_feedback_agent_agent_xaction)::type_id::get());
                uvm_config_db#(uvm_object_wrapper)::set(this,"env.u_other_ctrl_agent_agent.sqr.main_phase",
                    "default_sequence",tcnt_default_sequence_base#(other_ctrl_agent_agent_xaction)::type_id::get());
            end
            `uvm_info(get_type_name(),$sformatf("usr_test_vseq_name:%0s",main_vseq_name),UVM_LOW)
            main_vseq_wrapper = uvm_factory::get().find_wrapper_by_name(main_vseq_name);
            if (main_vseq_wrapper == null) begin
                `uvm_fatal("BASIC_VSEQ_FACTORY",
                           $sformatf("+VSEQ_MAIN type is not registered: %0s",
                                     main_vseq_name))
            end
            if (!uvm_config_db#(virtual tc_if)::get(this, "", "vif", rst_vif)) `uvm_error(get_type_name(), "Failed to get tc_if interface!");
      endfunction:build_phase

      virtual task main_phase(uvm_phase phase);
          uvm_object created_obj;
          virtual_base_sequence main_vseq;

          super.main_phase(phase);
          if (env == null || env.vsqr == null) begin
              `uvm_fatal("BASIC_VSEQ_SQR",
                         "memblock_env.vsqr is null; cannot start +VSEQ_MAIN")
          end
          if (main_vseq_wrapper == null) begin
              `uvm_fatal("BASIC_VSEQ_FACTORY",
                         "main virtual sequence wrapper was not resolved in build_phase")
          end

          created_obj = uvm_factory::get().create_object_by_type(
              main_vseq_wrapper, env.vsqr.get_full_name(), main_vseq_name);
          if (created_obj == null) begin
              `uvm_fatal("BASIC_VSEQ_CREATE",
                         $sformatf("factory failed to create +VSEQ_MAIN type: %0s",
                                   main_vseq_name))
          end
          if (!$cast(main_vseq, created_obj)) begin
              `uvm_fatal("BASIC_VSEQ_TYPE",
                         $sformatf("+VSEQ_MAIN type must extend virtual_base_sequence: %0s",
                                   created_obj.get_type_name()))
          end

          // 中文注释：testcase objection 覆盖整个 start() 调用；派生 vseq 不依赖
          // pre_body()/post_body() objection 来保持 main_phase 存活。
          phase.raise_objection(this, "starting main virtual sequence");
          main_vseq.set_sequencer(env.vsqr);
          main_vseq.reseed();
          main_vseq.set_starting_phase(phase);
          if (!main_vseq.do_not_randomize && !main_vseq.randomize()) begin
              `uvm_fatal("BASIC_VSEQ_RANDOMIZE",
                         $sformatf("failed to randomize +VSEQ_MAIN type: %0s",
                                   main_vseq.get_type_name()))
          end
          main_vseq.uvm_report_info(
              "VSEQ_BODY",
              $sformatf("starting body on %0s", env.vsqr.get_full_name()),
              UVM_LOW);
          if (get_type_name()=="basicTest" && main_vseq_name=="memblock_dispatch_real_smoke_vseq" &&
              seq_csr_common::vector_generation_enabled())
              env.vector_rm.enable_dual_comparison(env.rm);
          main_vseq.start(env.vsqr);
          main_vseq.uvm_report_info("VSEQ_BODY", "body completed", UVM_LOW);
          phase.drop_objection(this, "main virtual sequence completed");
      endtask:main_phase

    virtual function void configure_real_env_cfg(input memblock_env_cfg cfg);
        if (cfg == null) begin
            `uvm_fatal(get_type_name(), "configure_real_env_cfg got null cfg")
        end

        cfg.u_backendToTopBypass_agent_agent_cfg.drv_mode = tcnt_dec_base::DRV_0;
        cfg.u_fence_agent_agent_cfg.drv_mode = tcnt_dec_base::DRV_0;
        cfg.u_csr_ctrl_agent_agent_cfg.drv_mode = tcnt_dec_base::DRV_0;
        cfg.u_lsqcommit_agent_agent_cfg.drv_mode = tcnt_dec_base::DRV_0;
        cfg.u_lsqenq_agent_agent_cfg.drv_mode = tcnt_dec_base::DRV_0;
        cfg.u_lintsissue_agent_agent_cfg.drv_mode = tcnt_dec_base::DRV_0;
        cfg.u_vecissue_agent_agent_cfg.drv_mode = tcnt_dec_base::DRV_0;
        cfg.u_redirect_agent_agent_cfg.drv_mode = tcnt_dec_base::DRV_0;
        cfg.u_sbuffer_agent_agent_cfg.drv_mode = tcnt_dec_base::DRV_0;
        cfg.u_dcache_agent_agent_cfg.drv_mode = tcnt_dec_base::DRV_0;
        cfg.u_int_sink_agent_agent_cfg.drv_mode = tcnt_dec_base::DRV_0;
        cfg.u_L2tlb_agent_agent_cfg.drv_mode = tcnt_dec_base::DRV_0;
        cfg.u_itlb_agent_agent_cfg.drv_mode = tcnt_dec_base::DRV_0;
        cfg.u_prefetch_agent_agent_cfg.drv_mode = tcnt_dec_base::DRV_0;
        cfg.u_io_mem_to_ooo_ctrl_agent_agent_cfg.drv_mode = tcnt_dec_base::DRV_0;
        cfg.u_io_mem_to_ooo_int_wb_agent_agent_cfg.drv_mode = tcnt_dec_base::DRV_0;
        cfg.u_io_mem_to_ooo_vec_wb_agent_agent_cfg.drv_mode = tcnt_dec_base::DRV_0;
        cfg.u_io_mem_to_ooo_wakeup_agent_agent_cfg.drv_mode = tcnt_dec_base::DRV_0;
        cfg.u_io_mem_to_ooo_iq_feedback_agent_agent_cfg.drv_mode = tcnt_dec_base::DRV_0;
        cfg.u_other_ctrl_agent_agent_cfg.drv_mode = tcnt_dec_base::DRV_0;

        cfg.u_backendToTopBypass_agent_agent_cfg.xz_sw = tcnt_dec_base::OFF;
        cfg.u_fence_agent_agent_cfg.xz_sw = tcnt_dec_base::OFF;
        cfg.u_csr_ctrl_agent_agent_cfg.xz_sw = tcnt_dec_base::OFF;
        cfg.u_lsqcommit_agent_agent_cfg.xz_sw = tcnt_dec_base::OFF;
        cfg.u_lsqenq_agent_agent_cfg.xz_sw = tcnt_dec_base::OFF;
        cfg.u_lintsissue_agent_agent_cfg.xz_sw = tcnt_dec_base::OFF;
        cfg.u_vecissue_agent_agent_cfg.xz_sw = tcnt_dec_base::OFF;
        cfg.u_redirect_agent_agent_cfg.xz_sw = tcnt_dec_base::OFF;
        cfg.u_sbuffer_agent_agent_cfg.xz_sw = tcnt_dec_base::OFF;
        cfg.u_dcache_agent_agent_cfg.xz_sw = tcnt_dec_base::OFF;
        cfg.u_int_sink_agent_agent_cfg.xz_sw = tcnt_dec_base::OFF;
        cfg.u_L2tlb_agent_agent_cfg.xz_sw = tcnt_dec_base::OFF;
        cfg.u_itlb_agent_agent_cfg.xz_sw = tcnt_dec_base::OFF;
        cfg.u_prefetch_agent_agent_cfg.xz_sw = tcnt_dec_base::OFF;
        cfg.u_io_mem_to_ooo_ctrl_agent_agent_cfg.xz_sw = tcnt_dec_base::OFF;
        cfg.u_io_mem_to_ooo_int_wb_agent_agent_cfg.xz_sw = tcnt_dec_base::OFF;
        cfg.u_io_mem_to_ooo_vec_wb_agent_agent_cfg.xz_sw = tcnt_dec_base::OFF;
        cfg.u_io_mem_to_ooo_wakeup_agent_agent_cfg.xz_sw = tcnt_dec_base::OFF;
        cfg.u_io_mem_to_ooo_iq_feedback_agent_agent_cfg.xz_sw = tcnt_dec_base::OFF;
        cfg.u_other_ctrl_agent_agent_cfg.xz_sw = tcnt_dec_base::OFF;
    endfunction:configure_real_env_cfg


      virtual function void connect_phase(uvm_phase phase);
         super.connect_phase(phase);
         // 此UVM方法只打印未读资源，不进行功能校验；常规回归不展开整张资源表。
         if (uvm_top.get_report_verbosity_level() >= UVM_HIGH) check_config_usage();
      endfunction:connect_phase

      virtual task reset_phase(uvm_phase phase) ;
         super.reset_phase(phase);
         phase.raise_objection(this);
         phase.drop_objection(this);
      endtask:reset_phase

      virtual task configure_phase(uvm_phase phase);

      endtask:configure_phase

      // 中文注释：全局静默回归只保留场景完成合同和最终归属账；
      // 本函数在 elaboration 结束调用一次，不改变激励、检查或错误处理。
      virtual function void configure_quiet_acceptance_reporting();
          string acceptance_ids[$] = '{
            "UVM/REPORT/SERVER",
            "DTLB0101_COMPLETE",
            "DTLB0102_CHECK",
            "DTLB0102_COMPLETE",
            "DTLB0204_COMPLETE",
            "DTLB0305_COMPLETE",
            "DTLB030607_COMPLETE",
            "DTLB0402_COMPLETE",
            "DTLB0407_COMPLETE",
            "DTLB0504_COMPLETE",
            "DTLB0508_COMPLETE",
            "DTLB0508_OWNER_FINAL",
            "DTLB06_COMPLETE",
            "DTLB07_COMPLETE",
            "DTLB0804_OWNER_FINAL",
            "DTLB0806_COMPLETE",
            "DTLB_MXR_COMPLETE",
            "PMM_REAL_TEST",
            "ROUTED_PPN_SOFT",
            "STU0102_COMPLETE",
            "VIRTUALIZATION_RM_SELFTEST",
            "VIRTUALIZATION_SELFTEST",
            "memblock_csr_scalar_load_10k_vseq",
            "memblock_csr_scalar_mixed_10k_vseq",
            "memblock_csr_scalar_store_10k_vseq",
            "memblock_csr_scalar_store_sta_std_10k_vseq",
            "memblock_dispatch_real_smoke_vseq",
            "memblock_dtlb_hwpf_training_vseq",
            "memblock_dtlb_sms_training_vseq",
            "memblock_sector_training_vseq",
            "memblock_l2tlb_pbmt_response_fault_vseq",
            "memblock_l2tlb_routed_ppn_vseq",
            "memblock_pmm00_preaf_real_vseq",
            "memblock_pmm10_real_vseq",
            "memblock_pmm11_real_vseq",
            "memblock_pmm_s2_alias_real_vseq",
            "soft_test_l2_line_history_sequence",
            "soft_test_memblock_pending_mmio_directed_sequence",
            "soft_test_memblock_rob_admission_window_sequence",
            "soft_test_memblock_uncache_retry_boost_sequence",
            "soft_test_rm_provenance_followup_sequence",
            "soft_test_rm_uncache_d_error_ledger_sequence",
            "virtual_base_sequence"
          };

          if (uvm_top.get_report_verbosity_level() != UVM_NONE) begin
              return;
          end
          foreach (acceptance_ids[i]) begin
              uvm_top.set_report_id_verbosity_hier(acceptance_ids[i], UVM_LOW);
          end
      endfunction:configure_quiet_acceptance_reporting

      virtual function void end_of_elaboration_phase(uvm_phase phase);
        super.end_of_elaboration_phase(phase);
        initialize_l2tlb_testcase_lifecycle();
        if (uvm_top.get_report_verbosity_level() != UVM_NONE) begin
            uvm_top.print_topology();
        end
        configure_quiet_acceptance_reporting();
      endfunction:end_of_elaboration_phase

      virtual function void report_phase(uvm_phase phase);
            uvm_report_server rs ;
            // common_data_transaction::get().report_l2tlb_parent_occupancy_stats();
            rs = uvm_report_server::get_server();
            if(rs.get_severity_count(UVM_FATAL)+rs.get_severity_count(UVM_ERROR)== 0) begin
                 $display("--------------------TEST_PASS---------------------");
                 if (uvm_top.get_report_verbosity_level() >= UVM_HIGH) begin
                 $display("          ||                  ||      ||          ");
                 $display("      ||||||||      |       |||||   |||||         ");
                 $display("        ||  ||     |||     |||  || |||  ||        ");
                 $display("        ||   ||    |||     ||    | ||    |        ");
                 $display("        ||   ||    | |      |||     |||           ");
                 $display("        ||  ||    |||||       |||     |||         ");
                 $display("        |||||     |||||        |||     |||        ");
                 $display("        ||       ||   |          |       |        ");
                 $display("        ||       |    ||   ||    | ||    |        ");
                 $display("        ||       |    ||   ||||||| |||||||        ");
                 $display("       ||||    ||||  ||||| ||||||  ||||||         ");
                 end
            end
            else begin
                $display("------------------ TSET_FAULT----------------------");
                 if (uvm_top.get_report_verbosity_level() >= UVM_HIGH) begin
                $display("       ++++++     ++     ++  ++   ++       ++++++  ");
                $display("       ++++++     ++     ++  ++   ++       ++++++  ");
                $display("       ++        ++++    ++  ++   ++         ++    ");
                $display("       ++        ++++    ++  ++   ++         ++    ");
                $display("       +++++     ++++    ++  ++   ++         ++    ");
                $display("       +++++     +  +    ++  ++   ++         ++    ");
                $display("       ++       ++++++   ++  ++   ++         ++    ");
                $display("       ++       ++++++   ++  ++   ++         ++    ");
                $display("       ++       ++  ++   ++  ++   ++         ++    ");
                $display("       ++      ++    ++  ++++++   ++++++     ++    ");
                $display("       ++      ++    ++   ++++    ++++++     ++    ");
                 end
            end
      endfunction:report_phase
endclass
`endif
