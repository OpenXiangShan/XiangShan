module frontend_mmio_fetch_funcov (
  input logic        clock,
  input logic        reset,
  input logic        s2_valid,
  input logic        s2_req_is_uncache,
  input logic        s2_use_uncache,
  input logic        s2_double_line,
  input logic        s2_pmp_mmio_0,
  input logic [1:0]  s2_pbmt_0,
  input logic [2:0]  s2_exception_0,
  input logic [49:0] s2_pc_0,
  input logic        is_first_instr,
  input logic        uncache_input_valid,
  input logic        uncache_input_ready,
  input logic [1:0]  uncache_state,
  input logic [1:0]  uncache_pbmt,
  input logic        uncache_is_mmio,
  input logic        uncache_busy,
  input logic        backend_commit,
  input logic        backend_can_accept,
  input logic        owned_tl_d_fire,
  input logic        owned_tl_d_with_flush,
  input logic        tl_d_corrupt,
  input logic        tl_d_denied,
  input logic        entry_resending,
  input logic [46:0] entry_req_addr,
  input logic [2:0]  uncache_resp_exception,
  input logic        first_page_fault_d_checked,
  input logic        first_page_fault_response_checked,
  input logic        first_page_fault_delivery_checked,
  input logic [1:0]  registered_response_kind,
  input logic        response_suppressed,
  input logic        tl_fault_delivery_checked,
  input logic        reserved_slot_delivery,
  input logic        response_without_ibuffer_ready,
  input logic        to_ibuffer_valid,
  input logic        to_ibuffer_ready,
  input logic [35:0] to_ibuffer_enq,
  input logic [2:0]  to_ibuffer_exception,
  input logic        backend_redirect,
  input logic        ifu_flush,
  input logic [1:0]  uncache_branch_type,
  input logic        cfvec_valid
);

  localparam logic [1:0] UNCACHE_IDLE             = 2'h0;
  localparam logic [1:0] UNCACHE_WAIT_LAST_COMMIT = 2'h1;
  localparam logic [1:0] UNCACHE_SEND_REQ         = 2'h2;
  localparam logic [1:0] PBMT_NC                   = 2'h1;
  localparam logic [1:0] PBMT_IO                   = 2'h2;

  logic        prev_backend_can_accept;
  logic        mmio_stall_valid;
  logic [49:0] mmio_stall_pc;
  logic [1:0]  mmio_stall_pbmt;
  logic        mmio_stall_mmio;
  logic [2:0]  mmio_stall_exception;
  logic        mmio_uncache_request_seen;
  logic        nc_uncache_request_seen;
  int unsigned mmio_result_without_ibuffer_slot_count;

  wire mmio_candidate = s2_valid && s2_pmp_mmio_0;
  wire nc_candidate = s2_valid && !s2_pmp_mmio_0 && s2_pbmt_0 == PBMT_NC;
  wire ordered_s2_candidate = s2_valid && s2_req_is_uncache &&
    (s2_pmp_mmio_0 || s2_pbmt_0 != PBMT_NC);
  wire mmio_uncache_request = ordered_s2_candidate && s2_use_uncache && uncache_input_valid;
  wire nc_uncache_request = nc_candidate && s2_use_uncache && uncache_input_valid;
  wire [1:0] observed_uncache_attribute_paths = {
    mmio_uncache_request_seen || mmio_uncache_request,
    nc_uncache_request_seen || nc_uncache_request
  };
  wire ordered_uncache = s2_valid && s2_use_uncache && !ifu_flush &&
    (s2_pmp_mmio_0 || s2_pbmt_0 == PBMT_IO);
  wire mmio_delivery = to_ibuffer_valid && to_ibuffer_ready &&
    s2_req_is_uncache && s2_pmp_mmio_0;
  wire single_delivery = $onehot(to_ibuffer_enq);
  wire s2_page_tail = &s2_pc_0[10:0];
  wire beat_tail_request = &entry_req_addr[1:0];
  wire mmio_pending = mmio_candidate || (s2_valid && s2_pbmt_0 == PBMT_IO) ||
    ((uncache_busy || uncache_state != UNCACHE_IDLE) && (uncache_is_mmio || uncache_pbmt == PBMT_IO));
  wire [2:0] d_response_kind = !owned_tl_d_fire ? 3'h0 :
    tl_d_denied ? 3'h3 : tl_d_corrupt ? 3'h2 :
    3'h1;
  wire [1:0] tl_error_kind = !tl_fault_delivery_checked ? 2'h0 :
    uncache_resp_exception == 3'h3 ? 2'h1 :
    uncache_resp_exception == 3'h5 ? 2'h2 : 2'h0;

  always_ff @(posedge clock) begin
    if (reset) begin
      prev_backend_can_accept <= 1'b0;
      mmio_result_without_ibuffer_slot_count <= '0;
      mmio_stall_valid <= 1'b0;
      mmio_stall_pc <= '0;
      mmio_stall_pbmt <= '0;
      mmio_stall_mmio <= 1'b0;
      mmio_stall_exception <= '0;
      mmio_uncache_request_seen <= 1'b0;
      nc_uncache_request_seen <= 1'b0;
    end else begin
      prev_backend_can_accept <= backend_can_accept;
      if (mmio_uncache_request) mmio_uncache_request_seen <= 1'b1;
      if (nc_uncache_request) nc_uncache_request_seen <= 1'b1;
      if (uncache_input_valid && !uncache_input_ready && !$isunknown({s2_pc_0, s2_pbmt_0,
          s2_pmp_mmio_0, s2_exception_0})) begin
        mmio_stall_valid <= 1'b1;
        mmio_stall_pc <= s2_pc_0;
        mmio_stall_pbmt <= s2_pbmt_0;
        mmio_stall_mmio <= s2_pmp_mmio_0;
        mmio_stall_exception <= s2_exception_0;
      end else if (uncache_input_ready || !uncache_input_valid || backend_redirect || ifu_flush) begin
        mmio_stall_valid <= 1'b0;
      end

      if (response_without_ibuffer_ready)
        mmio_result_without_ibuffer_slot_count <= mmio_result_without_ibuffer_slot_count + 1'b1;
    end
  end

  covergroup frontend_mmio_fetch_cg @(posedge clock);
    option.per_instance = 1;

    MMIO_first_fetch_cp:
      coverpoint (mmio_candidate && is_first_instr && backend_can_accept) iff (!reset) {
        bins first_fetch = {1'b1};
      }
    MMIO_nonfirst_without_commit_cp:
      coverpoint (mmio_candidate && !is_first_instr && !backend_commit) iff (!reset) {
        bins nonfirst_without_commit = {1'b1};
      }
    MMIO_nonfirst_with_commit_cp:
      coverpoint (mmio_candidate && !is_first_instr && backend_commit) iff (!reset) {
        bins nonfirst_with_commit = {1'b1};
      }
    MMIO_branch_delivery_cp:
      coverpoint (mmio_delivery && is_first_instr && backend_can_accept &&
                  uncache_branch_type == 2'h1) iff (!reset) {
        bins branch_delivery = {1'b1};
      }
    MMIO_jump_delivery_cp:
      coverpoint (mmio_delivery && is_first_instr && backend_can_accept &&
                  uncache_branch_type inside {2'h2, 2'h3}) iff (!reset) {
        bins jump_delivery = {1'b1};
      }
    MMIO_can_accept_stays_low_cp:
      coverpoint (mmio_pending && !prev_backend_can_accept && !backend_can_accept && !cfvec_valid) iff (!reset) {
        bins can_accept_stays_low = {1'b1};
      }
    MMIO_can_accept_rises_cp:
      coverpoint (mmio_pending && !prev_backend_can_accept && backend_can_accept && cfvec_valid) iff (!reset) {
        bins can_accept_rises = {1'b1};
      }
    MMIO_can_accept_stays_high_single_delivery_cp:
      coverpoint (mmio_delivery && prev_backend_can_accept && backend_can_accept && single_delivery) iff (!reset) {
        bins can_accept_stays_high_single_delivery = {1'b1};
      }
    MMIO_can_accept_falls_cp:
      coverpoint (mmio_pending && prev_backend_can_accept && !backend_can_accept && !cfvec_valid) iff (!reset) {
        bins can_accept_falls = {1'b1};
      }
    MMIO_cross_8b_first_d_error_cp:
      coverpoint {tl_d_corrupt, tl_d_denied} iff (!reset && beat_tail_request &&
                  !entry_resending && owned_tl_d_fire) {
        bins corrupt = {2'b10};
        bins corrupt_and_denied = {2'b11};
      }
    MMIO_s2_accept_without_flush_cp:
      coverpoint (mmio_candidate && s2_use_uncache && uncache_input_valid && uncache_input_ready &&
                  !ifu_flush && !backend_redirect) iff (!reset) {
        bins s2_accept_without_flush = {1'b1};
      }
    ordered_s2_without_flush_cp:
      coverpoint (ordered_s2_candidate && !ifu_flush && !backend_redirect) iff (!reset) {
        bins ordered_s2_without_flush = {1'b1};
      }
    MMIO_pmp_mmio_non_nc_cp:
      coverpoint (s2_valid && s2_pmp_mmio_0 && s2_pbmt_0 != PBMT_NC) iff (!reset) {
        bins pmp_mmio_non_nc = {1'b1};
      }
    MMIO_pmp_mmio_with_nc_cp:
      coverpoint (s2_valid && s2_pmp_mmio_0 && s2_pbmt_0 == PBMT_NC) iff (!reset) {
        bins pmp_mmio_with_nc = {1'b1};
      }
    MMIO_nc_without_pmp_mmio_cp:
      coverpoint nc_candidate iff (!reset) {
        bins nc_without_pmp_mmio = {1'b1};
      }
    MMIO_attribute_with_fetch_exception_cp:
      coverpoint (mmio_candidate && s2_exception_0 != 3'h0) iff (!reset) {
        bins attribute_with_fetch_exception = {1'b1};
      }
    ordered_s2_fetch_exception_cp:
      coverpoint (ordered_s2_candidate && s2_exception_0 != 3'd0) iff (!reset) {
        bins ordered_attribute_with_fetch_exception = {1'b1};
      }
    MMIO_first_page_pmp_exception_cp:
      coverpoint (s2_valid && s2_req_is_uncache && s2_pmp_mmio_0 &&
                  s2_exception_0 == 3'h3 && !s2_use_uncache) iff (!reset) {
        bins first_page_pmp_exception = {1'b1};
      }
    MMIO_and_nc_share_uncache_with_different_gate_cp:
      coverpoint {mmio_candidate && s2_use_uncache && uncache_input_valid,
                  nc_candidate && s2_use_uncache && uncache_input_valid} iff (!reset) {
        bins mmio = {2'b10};
        bins nc = {2'b01};
      }
    mmio_and_nc_paths_both_enter_uncache_cp:
      coverpoint observed_uncache_attribute_paths iff (!reset) {
        bins both_attribute_paths_reach_uncache_request = {2'b11};
      }
    MMIO_uncache_idle_cp:
      coverpoint (uncache_state == UNCACHE_IDLE && !uncache_input_valid) iff (!reset) {
        bins uncache_idle = {1'b1};
      }
    MMIO_d_response_sample_cp:
      coverpoint d_response_kind iff (!reset) {
        bins clean = {3'h1};
        bins corrupt = {3'h2};
        bins denied = {3'h3};
      }
    mmio_registered_response_cp:
      coverpoint registered_response_kind iff (!reset) {
        bins clean_data_and_need_resend_match_entry = {2'd1};
        bins corrupt_data_and_hardware_error_match_entry = {2'd2};
        bins denied_data_and_access_fault_match_entry = {2'd3};
      }
    mmio_response_flush_cp:
      coverpoint response_suppressed iff (!reset) {
        bins mmio_flush_prevents_old_response_delivery = {1'b1};
      }
    MMIO_d_response_with_flush_cp:
      coverpoint owned_tl_d_with_flush iff (!reset) {
        bins d_response_with_flush = {1'b1};
      }
    MMIO_first_page_half_exception_cp:
      coverpoint first_page_fault_d_checked iff (!reset) {
        bins first_page_half_exception = {1'b1};
      }
    MMIO_first_page_half_error_no_resend_cp:
      coverpoint first_page_fault_response_checked iff (!reset) {
        bins first_page_half_error_no_resend = {1'b1};
      }
    MMIO_both_pages_exception_cp:
      coverpoint first_page_fault_delivery_checked iff (!reset) {
        bins both_pages_exception = {1'b1};
      }
    MMIO_first_page_iaf_not_illegal_cp:
      coverpoint (s2_valid && s2_req_is_uncache && !s2_use_uncache &&
                  s2_pmp_mmio_0 && s2_page_tail &&
                  s2_exception_0 == 3'h3 && to_ibuffer_valid &&
                  to_ibuffer_exception == 3'h3) iff (!reset) {
        bins first_page_iaf_not_illegal = {1'b1};
      }
    MMIO_result_uses_reserved_ibuffer_slot_cp:
      coverpoint (reserved_slot_delivery && !backend_can_accept) iff (!reset) {
        bins mmio_result_fires_into_reserved_ibuffer_slot = {1'b1};
      }
    MMIO_tl_error_to_instruction_slot_cp:
      coverpoint tl_error_kind iff (!reset) {
        bins denied = {2'h1};
        bins corrupt = {2'h2};
      }
  endgroup

  frontend_mmio_fetch_cg mmio_fetch_cg = new();

  covergroup ifu_mmio_v3_cg @(posedge clock);
    option.per_instance = 1;
    tl_a_stall_cp: coverpoint
      (mmio_stall_valid && uncache_input_valid && !uncache_input_ready &&
       s2_pc_0 == mmio_stall_pc && s2_pbmt_0 == mmio_stall_pbmt &&
       s2_pmp_mmio_0 == mmio_stall_mmio && s2_exception_0 == mmio_stall_exception)
      iff (!reset) {
      bins stable_until_accept = {1'b1};
    }
    reserved_slot_cp: coverpoint
      (reserved_slot_delivery && to_ibuffer_ready && s2_req_is_uncache && s2_pmp_mmio_0)
      iff (!reset) {
      bins reserved_slot_fire = {1'b1};
    }
  endgroup

  ifu_mmio_v3_cg mmio_v3_cov = new();

  covergroup uncache_ordering @(posedge clock);
    option.per_instance = 1;

    pbmt_nc_pmp_mmio_wait_commit_cp:
      coverpoint (uncache_state == UNCACHE_WAIT_LAST_COMMIT &&
                  uncache_pbmt == PBMT_NC && uncache_is_mmio) {
        bins pbmt_nc_pmp_mmio_wait_commit = {1'b1};
      }
    pbmt_nc_non_mmio_no_commit_gate_cp:
      coverpoint (uncache_state == UNCACHE_SEND_REQ && !backend_can_accept &&
                  uncache_pbmt == PBMT_NC && !uncache_is_mmio) {
        bins pbmt_nc_non_mmio_no_commit_gate = {1'b1};
      }
    pbmt_io_wait_commit_cp:
      coverpoint (uncache_state == UNCACHE_WAIT_LAST_COMMIT &&
                  uncache_pbmt == PBMT_IO && !uncache_is_mmio) {
        bins pbmt_io_wait_commit = {1'b1};
      }
  endgroup

  covergroup ifu_uncache_ordering_cg @(posedge clock);
    option.per_instance = 1;
    pbmt_nc_mmio_wait_cp: coverpoint
      (uncache_state == UNCACHE_WAIT_LAST_COMMIT && uncache_pbmt == PBMT_NC && uncache_is_mmio) {
      bins pbmt_nc_pmp_mmio_wait_commit = {1'b1};
    }
    pbmt_nc_non_mmio_send_cp: coverpoint
      (uncache_state == UNCACHE_SEND_REQ && !backend_can_accept &&
       uncache_pbmt == PBMT_NC && !uncache_is_mmio) {
      bins pbmt_nc_non_mmio_no_commit_gate = {1'b1};
    }
    pbmt_io_wait_cp: coverpoint
      (uncache_state == UNCACHE_WAIT_LAST_COMMIT && uncache_pbmt == PBMT_IO && !uncache_is_mmio) {
      bins pbmt_io_wait_commit = {1'b1};
    }
  endgroup

  ifu_uncache_ordering_cg uncache_ordering_cov = new();

  uncache_ordering ordering_cov = new;

endmodule

module frontend_mmio_v3_direct_funcov (
  input logic clock,
  input logic reset,
  input logic tl_a_valid,
  input logic tl_a_ready,
  input logic [47:0] tl_a_address,
  input logic [49:0] s2_pc,
  input logic s2_pmp_mmio,
  input logic [1:0] s2_pbmt,
  input logic [2:0] s2_exception,
  input logic s2_flush,
  input logic backend_redirect,
  input logic response_valid,
  input logic ibuffer_valid,
  input logic ibuffer_ready,
  input logic request_is_uncache,
  input logic request_is_mmio,
  input logic second_page_exec_not_illegal
);
  logic stalled_context_valid;
  logic [103:0] stalled_context;

  wire [103:0] current_context = {
    tl_a_address, s2_pc, s2_pmp_mmio, s2_pbmt, s2_exception
  };
  wire stable_tl_a_stall = tl_a_valid && !tl_a_ready && stalled_context_valid &&
    current_context == stalled_context;
  wire reserved_slot_fire = response_valid && ibuffer_valid && request_is_uncache &&
    request_is_mmio && ibuffer_ready;

  covergroup ifu_mmio_tl_a_stall @(posedge clock);
    option.per_instance = 1;

    stable_tl_a_stall_cp: coverpoint stable_tl_a_stall iff (!reset) {
      bins stable_until_accept = {1'b1};
    }
  endgroup

  covergroup ifu_mmio_backpressure @(posedge clock);
    option.per_instance = 1;

    reserved_slot_fire_cp: coverpoint reserved_slot_fire iff (!reset) {
      bins reserved_slot_fire = {1'b1};
    }
  endgroup

  covergroup ifu_mmio_exception_priority @(posedge clock);
    option.per_instance = 1;

    second_page_exec_not_illegal_cp: coverpoint second_page_exec_not_illegal iff (!reset) {
      bins second_page_exec_not_illegal = {1'b1};
    }
  endgroup

  ifu_mmio_tl_a_stall tl_a_stall_cov = new;
  ifu_mmio_backpressure backpressure_cov = new;
  ifu_mmio_exception_priority exception_priority_cov = new;

  always_ff @(posedge clock) begin
    if (reset) begin
      stalled_context_valid <= 1'b0;
      stalled_context <= '0;
    end else if (tl_a_valid && !tl_a_ready && !$isunknown(current_context)) begin
      if (stalled_context_valid) begin
        if (current_context != stalled_context) stalled_context_valid <= 1'b0;
      end else begin
        stalled_context_valid <= 1'b1;
        stalled_context <= current_context;
      end
    end else if (tl_a_ready || !tl_a_valid || s2_flush || backend_redirect) begin
      stalled_context_valid <= 1'b0;
    end
  end
endmodule
