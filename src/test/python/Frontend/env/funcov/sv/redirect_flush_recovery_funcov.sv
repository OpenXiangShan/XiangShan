module frontend_redirect_flush_recovery_funcov (
  input logic                 clock,
  input logic                 reset,
  input logic                 backend_redirect_valid,
  input logic [50:0]          backend_redirect_target,
  input logic                 backend_redirect_level,
  input logic                 backend_redirect_is_rvc,
  input logic                 backend_redirect_iaf,
  input logic                 backend_redirect_ipf,
  input logic                 backend_redirect_igpf,
  input logic                 backend_redirect_is_ctrl,
  input logic                 backend_redirect_is_mem_vio,
  input logic                 ftq_idx_ahead_valid,
  input logic                 ftq_idx_ahead_flag,
  input logic [5:0]           ftq_idx_ahead_value,
  input logic                 backend_redirect_ftq_idx_flag,
  input logic [5:0]           backend_redirect_ftq_idx_value,
  input logic [4:0]           backend_redirect_ftq_offset,
  input logic                 ftq_meta_valid,
  input logic                 ftq_meta_idx_flag,
  input logic [5:0]           ftq_meta_idx_value,
  input logic                 to_bpu_redirect_valid,
  input logic [49:0]          to_bpu_redirect_target,
  input logic                 icache_redirect_flush,
  input logic                 bpu_flush_valid,
  input logic                 ifu_wb_redirect_valid,
  input logic [50:0]          ifu_wb_redirect_target,
  input logic                 ifu_wb_redirect_taken,
  input logic                 ifu_wb_redirect_is_rvc,
  input logic                 ibuffer_empty,
  input logic                 ibuffer_ready,
  input logic                 icache_response_valid,
  input logic                 uncache_response_valid,
  input logic                 uncache_finish,
  input logic                 uncache_response_need_resend,
  input logic [46:0]          uncache_entry_req_addr,
  input logic                 icache_a_valid,
  input logic                 icache_a_ready,
  input logic [3:0]           icache_a_source,
  input logic [3:0]           icache_d_source,
  input logic                 uncache_a_valid,
  input logic                 uncache_a_ready,
  input logic                 ifu_to_ibuffer_valid,
  input logic                 icache_to_ifu_valid,
  input logic                 main_fetch_valid,
  input logic                 main_fetch_ready,
  input logic                 main_fetch_has_backend_exception,
  input logic                 backend_exception_active,
  input logic                 prefetch_valid,
  input logic                 ifu_s1_valid,
  input logic                 ifu_s2_valid,
  input logic                 backend_can_accept,
  input logic                 pred_checker_remask_fault,
  input logic                 pred_checker_not_cfi_taken,
  input logic                 pred_checker_invalid_taken,
  input logic                 itlb_flush_pipe,
  input logic                 fencei,
  input logic                 icache_cacheable_hit,
  input logic                 prefetch_s1_valid,
  input logic                 prefetch_wait_itlb,
  input logic                 prefetch_tlb_latch_valid,
  input logic                 sfence_valid,
  input logic                 satp_changed,
  input logic                 vsatp_changed,
  input logic                 hgatp_changed,
  input logic                 priv_virt_changed,
  input logic [7:0]           cfvec_valid,
  input logic [7:0][9:0]      cfvec_foldpc,
  input logic [7:0][5:0]      cfvec_ftq_value,
  input logic [7:0][4:0]      cfvec_ftq_offset,
  input logic [7:0]           cfvec_is_rvc,
  input logic                 from_ftq_wen,
  input logic [5:0]           from_ftq_idx,
  input logic [49:0]          from_ftq_start_pc_addr,
  input logic [7:0]           cfvec_iaf,
  input logic [7:0]           cfvec_ipf,
  input logic [7:0]           cfvec_igpf
);

  logic        recovery_pending;
  logic [3:0]  recovery_age;
  logic [49:0] recovery_target;
  logic        recovery_iaf;
  logic        recovery_ipf;
  logic        recovery_igpf;
  logic        recovery_unclassified;
  logic        recovery_was_delayed;
  logic        cfvec_target_seen;
  logic        cfvec_iaf_seen;
  logic        cfvec_ipf_seen;
  logic        cfvec_igpf_seen;
  logic        ahead_idx_prev_valid;
  logic        ahead_idx_prev_flag;
  logic [5:0]  ahead_idx_prev_value;
  logic [63:0] ftq_redirect_meta_seen;
  logic [63:0] ftq_redirect_meta_epoch;
  logic        main_fetch_pending_last_cycle;
  logic        backend_exception_active_prev;
  logic        backend_exception_marked_fetch_seen;
  logic        backend_exception_three_main_fetch_sample;
  logic [15:0] icache_outstanding_sources;
  logic [15:0] old_icache_sources;
  logic        uncache_outstanding;
  logic        old_uncache_outstanding;
  logic        old_prefetch_response_sample;
  logic        old_icache_response_sample;
  logic        old_uncache_response_sample;
  logic [49:0] ftq_start_pc [0:63];
  logic [63:0] ftq_start_pc_valid;
  logic [7:0][49:0] cfvec_pc;
  logic recovery_target_seen;
  logic recovery_old_icache_seen;
  logic recovery_old_uncache_seen;
  logic completed_uncache_valid;
  logic completed_uncache_need_resend;
  logic [46:0] completed_uncache_addr;
  wire old_uncache_response = old_uncache_outstanding && uncache_response_valid;
  wire old_icache_response = old_icache_sources[icache_d_source] && icache_response_valid;

  wire ahead_idx_match = ahead_idx_prev_valid &&
    {ahead_idx_prev_flag, ahead_idx_prev_value} ==
      {backend_redirect_ftq_idx_flag, backend_redirect_ftq_idx_value};
  wire redirect_other = backend_redirect_valid &&
    !backend_redirect_is_ctrl && !backend_redirect_is_mem_vio &&
    !backend_redirect_iaf && !backend_redirect_ipf && !backend_redirect_igpf;
  wire backend_redirect_meta_present =
    ftq_redirect_meta_seen[backend_redirect_ftq_idx_value] &&
    ftq_redirect_meta_epoch[backend_redirect_ftq_idx_value] == backend_redirect_ftq_idx_flag;
  wire main_fetch_fire = main_fetch_valid && main_fetch_ready;
  wire main_fetch_pending = main_fetch_valid && !main_fetch_ready;
  wire icache_a_fire = icache_a_valid && icache_a_ready;
  wire uncache_a_fire = uncache_a_valid && uncache_a_ready;

  function automatic logic [9:0] fold_pc(input logic [49:0] pc);
    logic [48:0] half_pc;
    begin
      half_pc = pc[49:1];
      fold_pc = half_pc[9:0] ^ half_pc[19:10] ^ half_pc[29:20] ^
        half_pc[39:30] ^ {1'b0, half_pc[48:40]};
    end
  endfunction

  always_comb begin
    cfvec_target_seen = 1'b0;
    cfvec_iaf_seen = 1'b0;
    cfvec_ipf_seen = 1'b0;
    cfvec_igpf_seen = 1'b0;
    for (int slot = 0; slot < 8; slot++) begin
      cfvec_pc[slot] = ftq_start_pc[cfvec_ftq_value[slot]] +
        {44'd0, cfvec_ftq_offset[slot], 1'b0} - (cfvec_is_rvc[slot] ? 50'd0 : 50'd2);
      cfvec_target_seen |= cfvec_valid[slot] &&
        ftq_start_pc_valid[cfvec_ftq_value[slot]] &&
        cfvec_pc[slot] == recovery_target && cfvec_foldpc[slot] == fold_pc(cfvec_pc[slot]);
      cfvec_iaf_seen |= cfvec_valid[slot] && cfvec_iaf[slot];
      cfvec_ipf_seen |= cfvec_valid[slot] && cfvec_ipf[slot];
      cfvec_igpf_seen |= cfvec_valid[slot] && cfvec_igpf[slot];
    end

  end

  always_ff @(posedge clock) begin
    if (reset) begin
      recovery_pending <= 1'b0;
      recovery_age <= '0;
      recovery_target <= '0;
      recovery_iaf <= 1'b0;
      recovery_ipf <= 1'b0;
      recovery_igpf <= 1'b0;
      recovery_unclassified <= 1'b0;
      recovery_was_delayed <= 1'b0;
      ahead_idx_prev_valid <= 1'b0;
      ahead_idx_prev_flag <= 1'b0;
      ahead_idx_prev_value <= '0;
      ftq_redirect_meta_seen <= '0;
      ftq_redirect_meta_epoch <= '0;
      main_fetch_pending_last_cycle <= 1'b0;
      backend_exception_active_prev <= 1'b0;
      backend_exception_marked_fetch_seen <= 1'b0;
      backend_exception_three_main_fetch_sample <= 1'b0;
      icache_outstanding_sources <= '0;
      old_icache_sources <= '0;
      uncache_outstanding <= 1'b0;
      old_uncache_outstanding <= 1'b0;
      old_prefetch_response_sample <= 1'b0;
      old_icache_response_sample <= 1'b0;
      old_uncache_response_sample <= 1'b0;
      ftq_start_pc_valid <= '0;
      recovery_target_seen <= 1'b0;
      recovery_old_icache_seen <= 1'b0;
      recovery_old_uncache_seen <= 1'b0;
      completed_uncache_valid <= 1'b0;
    end else begin
      if (backend_redirect_valid) completed_uncache_valid <= 1'b0;
      else if (uncache_response_valid) begin
        completed_uncache_valid <= 1'b1;
        completed_uncache_need_resend <= uncache_response_need_resend;
        completed_uncache_addr <= uncache_entry_req_addr;
      end else if (uncache_finish) completed_uncache_valid <= 1'b0;
      ahead_idx_prev_valid <= ftq_idx_ahead_valid;
      ahead_idx_prev_flag <= ftq_idx_ahead_flag;
      ahead_idx_prev_value <= ftq_idx_ahead_value;
      if (ftq_meta_valid) begin
        ftq_redirect_meta_seen[ftq_meta_idx_value] <= 1'b1;
        ftq_redirect_meta_epoch[ftq_meta_idx_value] <= ftq_meta_idx_flag;
      end
      main_fetch_pending_last_cycle <= main_fetch_pending;
      backend_exception_active_prev <= backend_exception_active;
      backend_exception_three_main_fetch_sample <= 1'b0;
      old_prefetch_response_sample <= 1'b0;
      old_icache_response_sample <= 1'b0;
      old_uncache_response_sample <= 1'b0;
      if (from_ftq_wen) begin
        ftq_start_pc[from_ftq_idx] <= {from_ftq_start_pc_addr[48:0], 1'b0};
        ftq_start_pc_valid[from_ftq_idx] <= 1'b1;
      end

      if (icache_a_fire)
        icache_outstanding_sources[icache_a_source] <= 1'b1;
      if (icache_response_valid)
        icache_outstanding_sources[icache_d_source] <= 1'b0;
      if (uncache_a_fire)
        uncache_outstanding <= 1'b1;
      if (uncache_response_valid)
        uncache_outstanding <= 1'b0;

      if (old_icache_sources[icache_d_source] && icache_response_valid) begin
        old_icache_response_sample <= 1'b1;
        old_prefetch_response_sample <= icache_d_source >= 4'd4;
        old_icache_sources[icache_d_source] <= 1'b0;
      end
      if (old_uncache_outstanding && uncache_response_valid) begin
        old_uncache_response_sample <= 1'b1;
        old_uncache_outstanding <= 1'b0;
      end
      if (backend_redirect_valid) begin
        recovery_pending <= 1'b1;
        recovery_age <= '0;
        recovery_target <= backend_redirect_target[49:0];
        recovery_iaf <= backend_redirect_iaf;
        recovery_ipf <= backend_redirect_ipf;
        recovery_igpf <= backend_redirect_igpf;
        recovery_unclassified <= redirect_other;
        recovery_was_delayed <= !ahead_idx_match;
        recovery_target_seen <= 1'b0;
        recovery_old_icache_seen <= 1'b0;
        recovery_old_uncache_seen <= 1'b0;
        old_icache_sources <= (icache_outstanding_sources |
          (icache_a_fire ? (16'b1 << icache_a_source) : 16'b0)) &
          ~(icache_response_valid ? (16'b1 << icache_d_source) : 16'b0);
        old_uncache_outstanding <= (uncache_outstanding || uncache_a_fire) && !uncache_response_valid;
      end else if (recovery_pending) begin
        if (!(&recovery_age)) recovery_age <= recovery_age + 1'b1;
        if (cfvec_target_seen) recovery_target_seen <= 1'b1;
        if (old_icache_response) recovery_old_icache_seen <= 1'b1;
        if (old_uncache_response) recovery_old_uncache_seen <= 1'b1;
        if (recovery_target_seen && old_icache_sources == 0 && !old_uncache_outstanding)
          recovery_pending <= 1'b0;
      end

      if (backend_redirect_valid &&
          (backend_redirect_iaf || backend_redirect_ipf || backend_redirect_igpf)) begin
        backend_exception_marked_fetch_seen <= 1'b0;
      end else if (main_fetch_fire && main_fetch_has_backend_exception) begin
        backend_exception_marked_fetch_seen <= 1'b1;
      end

      if (backend_exception_active_prev && !backend_exception_active &&
          backend_exception_marked_fetch_seen) begin
        backend_exception_three_main_fetch_sample <= 1'b1;
        backend_exception_marked_fetch_seen <= 1'b0;
      end
    end
  end

  covergroup frontend_redirect_flush_recovery_cg @(posedge clock);
    option.per_instance = 1;

    RFR_control_flow_redirect_cp: coverpoint (backend_redirect_valid && backend_redirect_is_ctrl) iff (!reset) {
      bins control_flow_redirect = {1'b1};
    }
    RFR_memory_violation_redirect_cp: coverpoint (backend_redirect_valid && backend_redirect_is_mem_vio) iff (!reset) {
      bins memory_violation_redirect = {1'b1};
    }
    RFR_unclassified_redirect_cp: coverpoint (redirect_other) iff (!reset) {
      bins unclassified_redirect = {1'b1};
    }
    RFR_unclassified_redirect_recovery_cp: coverpoint (recovery_pending && recovery_unclassified &&
          cfvec_target_seen) iff (!reset) {
      bins target_recovered = {1'b1};
    }
    RFR_iaf_delivery_cp: coverpoint (recovery_pending && recovery_iaf && cfvec_iaf_seen) iff (!reset) {
      bins delivers_instruction_access_fault_during_recovery = {1'b1};
    }
    RFR_ipf_delivery_cp: coverpoint (recovery_pending && recovery_ipf && cfvec_ipf_seen) iff (!reset) {
      bins delivers_instruction_page_fault_during_recovery = {1'b1};
    }
    RFR_igpf_delivery_cp: coverpoint (recovery_pending && recovery_igpf && cfvec_igpf_seen) iff (!reset) {
      bins delivers_instruction_guest_page_fault_during_recovery = {1'b1};
    }
    RFR_backend_iaf_redirect_condition_cp:
      coverpoint (backend_redirect_valid && backend_redirect_iaf &&
        !backend_redirect_ipf && !backend_redirect_igpf) iff (!reset) {
        bins backend_iaf_redirect_condition = {1'b1};
    }
    RFR_backend_ipf_redirect_condition_cp:
      coverpoint (backend_redirect_valid && backend_redirect_ipf &&
        !backend_redirect_iaf && !backend_redirect_igpf) iff (!reset) {
        bins backend_ipf_redirect_condition = {1'b1};
    }
    RFR_backend_igpf_redirect_condition_cp:
      coverpoint (backend_redirect_valid && backend_redirect_igpf &&
        !backend_redirect_iaf && !backend_redirect_ipf) iff (!reset) {
        bins backend_igpf_redirect_condition = {1'b1};
    }
    RFR_backend_exception_three_main_fetch_cp:
      coverpoint backend_exception_three_main_fetch_sample iff (!reset) {
        bins backend_exception_three_main_fetch = {1'b1};
    }

    RFR_redirect_level_cp:
      coverpoint backend_redirect_level iff (!reset && backend_redirect_valid) {
        bins flush_after = {1'b0};
        bins flush_itself = {1'b1};
    }

    RFR_redirect_range_cp:
      coverpoint {backend_redirect_valid, backend_redirect_level, backend_redirect_is_rvc}
        iff (!reset) {
        bins flush_after_rvi = {3'b100};
        bins flush_after_rvc = {3'b101};
        bins flush_itself_rvi = {3'b110};
        bins flush_itself_rvc = {3'b111};
    }

    RFR_redirect_ftq_offset_cp:
      coverpoint backend_redirect_ftq_offset iff (!reset && backend_redirect_valid) {
        bins head = {5'd0};
        bins interior = {[5'd1:5'd30]};
        bins tail = {5'd31};
    }
    RFR_redirect_boundary_cross:
      cross RFR_redirect_range_cp, RFR_redirect_ftq_offset_cp {
        bins flush_after_rvi_head =
          binsof(RFR_redirect_range_cp.flush_after_rvi) &&
          binsof(RFR_redirect_ftq_offset_cp.head);
        bins flush_after_rvi_interior =
          binsof(RFR_redirect_range_cp.flush_after_rvi) &&
          binsof(RFR_redirect_ftq_offset_cp.interior);
        bins flush_after_rvi_tail =
          binsof(RFR_redirect_range_cp.flush_after_rvi) &&
          binsof(RFR_redirect_ftq_offset_cp.tail);
        bins flush_after_rvc_head =
          binsof(RFR_redirect_range_cp.flush_after_rvc) &&
          binsof(RFR_redirect_ftq_offset_cp.head);
        bins flush_after_rvc_interior =
          binsof(RFR_redirect_range_cp.flush_after_rvc) &&
          binsof(RFR_redirect_ftq_offset_cp.interior);
        bins flush_after_rvc_tail =
          binsof(RFR_redirect_range_cp.flush_after_rvc) &&
          binsof(RFR_redirect_ftq_offset_cp.tail);
        bins flush_itself_rvi_head =
          binsof(RFR_redirect_range_cp.flush_itself_rvi) &&
          binsof(RFR_redirect_ftq_offset_cp.head);
        bins flush_itself_rvi_interior =
          binsof(RFR_redirect_range_cp.flush_itself_rvi) &&
          binsof(RFR_redirect_ftq_offset_cp.interior);
        bins flush_itself_rvi_tail =
          binsof(RFR_redirect_range_cp.flush_itself_rvi) &&
          binsof(RFR_redirect_ftq_offset_cp.tail);
        bins flush_itself_rvc_head =
          binsof(RFR_redirect_range_cp.flush_itself_rvc) &&
          binsof(RFR_redirect_ftq_offset_cp.head);
        bins flush_itself_rvc_interior =
          binsof(RFR_redirect_range_cp.flush_itself_rvc) &&
          binsof(RFR_redirect_ftq_offset_cp.interior);
        bins flush_itself_rvc_tail =
          binsof(RFR_redirect_range_cp.flush_itself_rvc) &&
          binsof(RFR_redirect_ftq_offset_cp.tail);
    }

    RFR_ftq_idx_ahead_match_cp: coverpoint (backend_redirect_valid && ahead_idx_match && to_bpu_redirect_valid) iff (!reset) {
      bins ftq_idx_ahead_match = {1'b1};
    }
    RFR_delayed_redirect_cp: coverpoint (recovery_pending && recovery_was_delayed && to_bpu_redirect_valid) iff (!reset) {
      bins delayed_redirect = {1'b1};
    }
    RFR_ftq_idx_ahead_match_condition_cp:
      coverpoint (backend_redirect_valid && ahead_idx_match) iff (!reset) {
        bins ftq_idx_ahead_match_condition = {1'b1};
    }
    RFR_ftq_idx_ahead_mismatch_condition_cp:
      coverpoint (backend_redirect_valid && !ahead_idx_match) iff (!reset) {
        bins ftq_idx_ahead_mismatch_condition = {1'b1};
    }

    RFR_backend_redirect_to_bpu_cp: coverpoint (backend_redirect_valid && to_bpu_redirect_valid &&
      to_bpu_redirect_target == backend_redirect_target[50:1] && !ifu_wb_redirect_valid) iff (!reset) {
      bins target_matched = {1'b1};
    }
    RFR_ibuffer_delayed_empty_cp: coverpoint (recovery_pending && recovery_age == 4'd1 && ibuffer_empty) iff (!reset) {
      bins empty_at_t1 = {1'b1};
    }
    RFR_icache_redirect_flush_cp: coverpoint (recovery_pending && icache_redirect_flush) iff (!reset) {
      bins flush_observed = {1'b1};
    }
    RFR_ifu_pipeline_flush_cp: coverpoint (backend_redirect_valid && !ifu_to_ibuffer_valid) iff (!reset) {
      bins no_ibuffer_write = {1'b1};
    }
    RFR_redirect_with_old_icache_request_cp:
      coverpoint (backend_redirect_valid && (main_fetch_valid || prefetch_valid)) iff (!reset) {
        bins redirect_with_old_icache_request = {1'b1};
    }
    RFR_redirect_with_old_ifu_pipeline_cp:
      coverpoint (backend_redirect_valid && (ifu_s1_valid || ifu_s2_valid || ifu_to_ibuffer_valid)) iff (!reset) {
        bins redirect_with_old_ifu_pipeline = {1'b1};
    }
    RFR_redirect_with_old_ibuffer_state_cp:
      coverpoint (backend_redirect_valid && (!ibuffer_empty || !backend_can_accept)) iff (!reset) {
        bins redirect_with_old_ibuffer_state = {1'b1};
    }
    RFR_backend_redirect_without_ifu_redirect_cp:
      coverpoint (backend_redirect_valid && backend_redirect_meta_present &&
        !ifu_wb_redirect_valid) iff (!reset) {
        bins backend_redirect_without_ifu_redirect = {1'b1};
    }
    RFR_backend_redirect_target_condition_cp:
      coverpoint backend_redirect_valid iff (!reset) {
        bins backend_redirect_target_condition = {1'b1};
    }
    RFR_redirect_after_old_main_fetch_cp:
      coverpoint (backend_redirect_valid && main_fetch_pending_last_cycle) iff (!reset) {
        bins redirect_after_old_main_fetch = {1'b1};
    }
    RFR_late_icache_response_recovery_cp: coverpoint (recovery_pending && recovery_age >= 4'd1 &&
      (old_icache_response || recovery_old_icache_seen) &&
      (cfvec_target_seen || recovery_target_seen)) iff (!reset) {
      bins target_recovered = {1'b1};
    }
    RFR_late_uncache_response_recovery_cp: coverpoint (recovery_pending && recovery_age >= 4'd1 &&
      (old_uncache_response || recovery_old_uncache_seen) &&
      (cfvec_target_seen || recovery_target_seen)) iff (!reset) {
      bins target_recovered = {1'b1};
    }
    RFR_old_prefetch_response_after_redirect_cp: coverpoint old_prefetch_response_sample iff (!reset) {
      bins old_prefetch_response_after_redirect = {1'b1};
    }
    RFR_old_icache_response_after_redirect_cp: coverpoint old_icache_response_sample iff (!reset) {
      bins old_icache_response_after_redirect = {1'b1};
    }
    RFR_old_uncache_response_after_redirect_cp: coverpoint old_uncache_response_sample iff (!reset) {
      bins old_uncache_response_after_redirect = {1'b1};
    }
    RFR_prefetch_recovery_cp: coverpoint (recovery_pending && icache_redirect_flush && itlb_flush_pipe) iff (!reset) {
      bins flushpipe_observed = {1'b1};
    }
    RFR_main_fetch_recovery_cp: coverpoint (recovery_pending && recovery_age >= 4'd1 && icache_to_ifu_valid) iff (!reset) {
      bins recovered_request = {1'b1};
    }
    RFR_cfvec_target_recovery_cp: coverpoint (recovery_pending && recovery_age >= 4'd2 && cfvec_target_seen) iff (!reset) {
      bins target_recovered = {1'b1};
    }

    RFR_uncache_cross_page_redirect_cp: coverpoint (ifu_wb_redirect_valid && uncache_finish && completed_uncache_valid &&
      completed_uncache_need_resend && completed_uncache_addr[10:0] == 11'h7ff &&
      !backend_redirect_valid) iff (!reset) { bins page_tail_resend_redirect = {1'b1}; }
    RFR_uncache_sequential_redirect_cp: coverpoint (ifu_wb_redirect_valid && uncache_finish && completed_uncache_valid &&
      !completed_uncache_need_resend && ibuffer_ready && !backend_redirect_valid)
      iff (!reset) { bins uncache_completion_redirects_without_resend = {1'b1}; }
    RFR_ifu_taken_target_redirect_cp: coverpoint (ifu_wb_redirect_valid && ifu_wb_redirect_taken &&
      ifu_wb_redirect_target != '0 && !backend_redirect_valid) iff (!reset) { bins taken_redirect_with_target = {1'b1}; }
    RFR_ifu_not_cfi_redirect_cp: coverpoint (ifu_wb_redirect_valid && !ifu_wb_redirect_taken &&
      !ifu_wb_redirect_is_rvc && !backend_redirect_valid) iff (!reset) { bins not_taken_rvi_redirect = {1'b1}; }
    RFR_ifu_invalid_taken_rvc_redirect_cp: coverpoint (ifu_wb_redirect_valid && !ifu_wb_redirect_taken &&
      ifu_wb_redirect_is_rvc && !backend_redirect_valid) iff (!reset) { bins not_taken_rvc_redirect = {1'b1}; }
    RFR_pred_checker_remask_fault_condition_cp:
      coverpoint (pred_checker_remask_fault && !backend_redirect_valid) iff (!reset) {
        bins pred_checker_remask_fault_condition = {1'b1};
    }
    RFR_pred_checker_not_cfi_taken_condition_cp:
      coverpoint (pred_checker_not_cfi_taken && !backend_redirect_valid) iff (!reset) {
        bins pred_checker_not_cfi_taken_condition = {1'b1};
    }
    RFR_pred_checker_invalid_taken_condition_cp:
      coverpoint (pred_checker_invalid_taken && !backend_redirect_valid) iff (!reset) {
        bins pred_checker_invalid_taken_condition = {1'b1};
    }

    RFR_prefetch_flushpipe_cp: coverpoint (itlb_flush_pipe && (icache_redirect_flush || bpu_flush_valid)) iff (!reset) {
      bins flushpipe_observed = {1'b1};
    }
    RFR_bpu_s3_override_cp: coverpoint (bpu_flush_valid && !backend_redirect_valid) iff (!reset) {
      bins flush_observed = {1'b1};
    }
    RFR_fencei_cp: coverpoint (fencei) iff (!reset) {
      bins fencei_observed = {1'b1};
    }
    RFR_fencei_with_cache_state_cp:
      coverpoint (fencei && (icache_cacheable_hit || |icache_outstanding_sources)) iff (!reset) {
        bins fencei_with_cache_state = {1'b1};
      }
    RFR_sfence_cp: coverpoint (sfence_valid) iff (!reset) {
      bins sfence_observed = {1'b1};
    }
    RFR_tlb_csr_changed_cp: coverpoint ((satp_changed || vsatp_changed || hgatp_changed || priv_virt_changed)) iff (!reset) {
      bins change_observed = {1'b1};
    }
    RFR_prefetch_flushpipe_with_itlb_state_cp:
      coverpoint (itlb_flush_pipe && (icache_redirect_flush || bpu_flush_valid) &&
        prefetch_s1_valid && (prefetch_wait_itlb || prefetch_tlb_latch_valid)) iff (!reset) {
        bins prefetch_flushpipe_with_itlb_state = {1'b1};
      }
  endgroup

  frontend_redirect_flush_recovery_cg cg = new();
endmodule

module frontend_ifu_redirect_priority_funcov (
  input logic clock,
  input logic reset,
  input logic ifu_checker_redirect,
  input logic backend_redirect,
  input logic bypassed_backend_redirect,
  input logic [61:0] backend_payload,
  input logic selected_redirect,
  input logic [61:0] selected_payload,
  input logic [2:0] ifu_flush,
  input logic pipeline_cleared,
  input logic ifu_redirect_cleared,
  input logic [1:0] finished_response_flush,
  input logic main_window_cleared,
  input logic held_old_ifu_payload,
  input logic old_ifu_payload_enqueued
);
  logic contention;
  logic backend_bypassed;
  logic had_held_payload;
  logic [1:0] canceled_main_response;

  always_ff @(posedge clock) begin
    if (reset) begin
      contention <= 1'b0;
      had_held_payload <= 1'b0;
      canceled_main_response <= '0;
    end else begin
      contention <= ifu_checker_redirect && backend_redirect &&
        selected_redirect && ifu_flush == 3'b111 &&
        !$isunknown(backend_payload) && selected_payload == backend_payload;
      if (backend_redirect) backend_bypassed <= bypassed_backend_redirect;
      had_held_payload <= held_old_ifu_payload && !backend_redirect;
      canceled_main_response <= finished_response_flush;
    end
  end

  covergroup frontend_ifu_redirect_priority_cg @(posedge clock);
    option.per_instance = 1;

    backend_arbitration_cp: coverpoint backend_bypassed
      iff (!reset && contention && ifu_redirect_cleared && pipeline_cleared) {
      bins registered_backend_redirect_wins_over_checker = {1'b0};
      bins ahead_matched_backend_redirect_wins_over_checker = {1'b1};
    }
    suppress_held_payload_cp: coverpoint
      (had_held_payload && backend_redirect && ifu_flush[2] && !old_ifu_payload_enqueued)
      iff (!reset) {
      bins backend_redirect_blocks_previously_held_ifu_payload = {1'b1};
    }
    main_response_flush_cp: coverpoint canceled_main_response
      iff (!reset && main_window_cleared && (canceled_main_response != 2'b01 || pipeline_cleared)) {
      bins backend_redirect_suppresses_completed_mainpipe_return = {2'b01};
      bins stage3_match_suppresses_completed_mainpipe_return = {2'b10};
    }
  endgroup

  frontend_ifu_redirect_priority_cg redirect_priority_cov = new;
endmodule
