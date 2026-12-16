module frontend_instr_uncache_entry_protocol_funcov (
  input logic        clock,
  input logic        reset,
  input logic        wfi_req,
  input logic [1:0]  state,
  input logic        resending,
  input logic        req_fire,
  input logic [46:0] req_half_addr,
  input logic [1:0]  req_user,
  input logic        a_valid,
  input logic        a_ready,
  input logic [47:0] a_addr,
  input logic [1:0]  a_user,
  input logic        d_valid,
  input logic [63:0] d_data,
  input logic        d_corrupt,
  input logic        d_denied,
  input logic        d_internal_resend,
  input logic        resp_valid,
  input logic [31:0] resp_data,
  input logic        resp_corrupt,
  input logic        resp_denied,
  input logic        resp_need_resend
);

  localparam logic [1:0] IDLE = 2'd0, REFILL_REQ = 2'd1, REFILL_RESP = 2'd2, SEND_RESP = 2'd3;

  logic        request_active;
  logic [46:0] request_half_addr;
  logic [1:0]  request_user;
  logic        stalled_a;
  logic [47:0] stall_addr;
  logic [1:0]  stall_user;
  logic        wfi_retracted_a;
  logic        accepted_a;
  logic        beat_outstanding;
  logic        outstanding_resend;
  logic        preceding_d;
  logic        preceding_resend;
  logic        preceding_internal_resend;
  logic        preceding_corrupt;
  logic        preceding_denied;
  logic [31:0] preceding_word;
  logic [15:0] first_rvi_half;
  logic        first_half_valid;
  logic        page_tail_response;
  logic        resend_response_completed;
  logic [2:0]  seen_non_crossing_rvi_offsets;

  wire a_fire = a_valid && a_ready;
  wire beat_tail = &request_half_addr[1:0];
  wire page_tail = &request_half_addr[10:0];
  wire [44:0] beat_addr = request_half_addr[46:2] + {44'd0, resending};
  wire matching_a_address = request_active && state == REFILL_REQ && a_addr == {beat_addr, 3'b000};
  wire owned_a_present = a_valid && matching_a_address && a_user == request_user &&
    !wfi_req && (!resending || first_half_valid);
  wire owned_a_fire = a_ready && owned_a_present;
  wire awaiting_owned_beat = request_active && beat_outstanding &&
    resending == outstanding_resend && state == REFILL_RESP;
  wire d_fire = awaiting_owned_beat && d_valid;
  wire [1:0] current_half_index = resending ? 2'd0 : request_half_addr[1:0];
  wire [63:0] shifted_d = d_data >> {current_half_index, 4'b0000};
  wire [31:0] d_word = shifted_d[31:0];
  wire owned_response = request_active && preceding_d && state == SEND_RESP && resp_valid &&
    !a_valid && !resending && !preceding_internal_resend;
  wire response_error_matches = resp_corrupt == preceding_corrupt &&
    resp_denied == preceding_denied;
  wire response_fields_match = owned_response && response_error_matches && (!preceding_denied || preceding_corrupt);
  wire response_is_rvi = preceding_word[1:0] == 2'b11;
  wire first_response_matches = response_fields_match && !preceding_resend &&
    (!beat_tail || page_tail || !response_is_rvi || preceding_corrupt) && resp_data == preceding_word &&
    resp_need_resend == (page_tail && response_is_rvi && !preceding_corrupt);
  wire checked_single_beat_response = first_response_matches && !preceding_corrupt && !resp_need_resend;
  wire non_crossing_rvi_response = checked_single_beat_response && !beat_tail && response_is_rvi;
  wire [2:0] non_crossing_rvi_offset = 3'b001 << request_half_addr[1:0];
  wire clean_resend_d = d_fire && d_internal_resend && !resending && beat_tail && !page_tail &&
    d_word[1:0] == 2'b11 && !d_corrupt && !d_denied;
  wire page_tail_rvi_fault_d = d_fire && !resending && page_tail && d_word[1:0] == 2'b11 && d_corrupt;
  wire checked_resend_response = response_fields_match && preceding_resend && first_half_valid &&
    !resp_need_resend && resp_data == {preceding_word[15:0], first_rvi_half};
  wire checked_response = first_response_matches || checked_resend_response;
  wire resend_payload_matches = checked_resend_response && !preceding_corrupt && !preceding_denied;
  wire page_tail_rvi_response = first_response_matches && resp_need_resend;
  wire page_tail_rvi_fault_response = first_response_matches && page_tail && response_is_rvi && preceding_corrupt;
  wire page_tail_released = page_tail_response && state == IDLE && !resp_valid && !a_valid && !resending;
  wire resend_released = resend_response_completed && state == IDLE && !resp_valid && !a_valid && !resending;

  always_ff @(posedge clock) begin
    if (reset) begin
      request_active <= 1'b0;
      stalled_a <= 1'b0;
      wfi_retracted_a <= 1'b0;
      accepted_a <= 1'b0;
      beat_outstanding <= 1'b0;
      preceding_d <= 1'b0;
      first_half_valid <= 1'b0;
      page_tail_response <= 1'b0;
      resend_response_completed <= 1'b0;
      seen_non_crossing_rvi_offsets <= '0;
    end else begin
      if (req_fire) begin
        request_active <= 1'b1;
        request_half_addr <= req_half_addr;
        request_user <= req_user;
      end else if (resp_valid || (a_fire && owned_a_fire !== 1'b1)) begin
        request_active <= 1'b0;
      end

      if (a_fire || state != REFILL_REQ) begin
        stalled_a <= 1'b0;
        wfi_retracted_a <= 1'b0;
      end else if (stalled_a && wfi_req && !a_valid) begin
        wfi_retracted_a <= 1'b1;
      end else if (!a_valid || (stalled_a && (wfi_req || a_addr !== stall_addr || a_user !== stall_user))) begin
        stalled_a <= 1'b0;
        wfi_retracted_a <= 1'b0;
      end else if (matching_a_address && !a_ready && !stalled_a && a_user == request_user && !wfi_req) begin
        stalled_a <= 1'b1;
        stall_addr <= a_addr;
        stall_user <= a_user;
      end

      accepted_a <= owned_a_fire;
      if (state != REFILL_RESP || d_valid) beat_outstanding <= 1'b0;
      if (owned_a_fire) begin
        beat_outstanding <= 1'b1;
        outstanding_resend <= resending;
      end
      preceding_d <= d_fire;
      if (d_fire) begin
        preceding_resend <= resending;
        preceding_internal_resend <= d_internal_resend;
        preceding_corrupt <= d_corrupt;
        preceding_denied <= d_denied;
        preceding_word <= d_word;
      end

      if (clean_resend_d) begin
        first_rvi_half <= d_word[15:0];
        first_half_valid <= 1'b1;
      end else if (req_fire || resp_valid) begin
        first_half_valid <= 1'b0;
      end

      page_tail_response <= page_tail_rvi_response;
      resend_response_completed <= checked_resend_response;
      if (non_crossing_rvi_response)
        seen_non_crossing_rvi_offsets <= seen_non_crossing_rvi_offsets | non_crossing_rvi_offset;
    end
  end

  covergroup frontend_instr_uncache_entry_cg @(posedge clock);
    option.per_instance = 1;

    truncated_address_cp: coverpoint
      (beat_addr[44] && a_addr == {1'b0, beat_addr[43:0], 3'b000})
      iff (!reset && request_active && state == REFILL_REQ && a_fire && !resending &&
           !wfi_req && a_user == request_user) {
      bins first_request_loses_physical_address_bit_47 = {1'b1};
    }

    stalled_address_cp: coverpoint (a_valid && !a_ready && stalled_a && state == REFILL_REQ &&
      !wfi_req && !wfi_retracted_a && a_addr == stall_addr) iff (!reset) {
      bins address_stable_across_a_stall = {1'b1};
    }
    stalled_backing_type_cp: coverpoint (a_valid && !a_ready && stalled_a && state == REFILL_REQ &&
      !wfi_req && !wfi_retracted_a && a_user[1] == stall_user[1]) iff (!reset) {
      bins backing_type_stable_across_a_stall = {1'b1};
    }
    stalled_page_type_cp: coverpoint (a_valid && !a_ready && stalled_a && state == REFILL_REQ &&
      !wfi_req && !wfi_retracted_a && a_user[0] == stall_user[0]) iff (!reset) {
      bins page_type_stable_across_a_stall = {1'b1};
    }
    a_to_d_wait_cp: coverpoint (accepted_a && state == REFILL_RESP && !a_valid)
      iff (!reset) {
      bins accepted_a_enters_d_wait = {1'b1};
    }
    returned_data_cp: coverpoint (owned_response && !preceding_resend && response_error_matches &&
      resp_data == preceding_word) iff (!reset) {
      bins returned_data_matches_selected_halfword_offset = {1'b1};
    }
    denied_response_cp: coverpoint (owned_response && preceding_denied && preceding_corrupt &&
      response_error_matches && !resp_need_resend)
      iff (!reset) {
      bins d_denied_propagates_to_entry_response = {1'b1};
    }
    corrupt_response_cp: coverpoint (owned_response && preceding_corrupt &&
      response_error_matches && !resp_need_resend)
      iff (!reset) {
      bins d_corrupt_propagates_to_entry_response = {1'b1};
    }
    wfi_reissue_cp: coverpoint (wfi_retracted_a && owned_a_fire &&
      a_addr == stall_addr && a_user == stall_user) iff (!reset) {
      bins wfi_release_reissues_same_request = {1'b1};
    }
    internal_resend_start_cp: coverpoint (preceding_d && preceding_internal_resend && !preceding_resend &&
      first_half_valid && state == REFILL_REQ && resending && !resp_valid) iff (!reset) {
      bins clean_rvi_at_beat_tail_starts_in_page_resend = {1'b1};
    }
    intra_page_rvi_beat_tail_cp: coverpoint (resending && owned_a_fire) iff (!reset) {
      bins intra_page_rvi_fetches_next_aligned_beat = {1'b1};
    }
    non_crossing_rvi_offset_cp: coverpoint request_half_addr[1:0]
      iff (!reset && non_crossing_rvi_response) {
      bins rvi_at_byte_zero_fits_one_beat = {2'd0};
      bins rvi_at_byte_two_fits_one_beat = {2'd1};
      bins rvi_at_byte_four_fits_one_beat = {2'd2};
    }
    non_crossing_rvi_offset_matrix_cp: coverpoint (&(seen_non_crossing_rvi_offsets | non_crossing_rvi_offset))
      iff (!reset && non_crossing_rvi_response) {
      bins rvi_at_all_three_aligned_offsets_fits_one_beat = {1'b1};
    }
    rvc_beat_tail_cp: coverpoint (checked_single_beat_response && beat_tail && !response_is_rvi) iff (!reset) {
      bins rvc_at_beat_tail_fits_one_beat = {1'b1};
    }
    initial_beat_error_cp: coverpoint {preceding_corrupt, preceding_denied}
      iff (!reset && first_response_matches && beat_tail && !page_tail && response_is_rvi) {
      bins corrupt_only_first_beat_returns_without_resend = {2'b10};
      bins corrupt_denied_first_beat_returns_without_resend = {2'b11};
    }
    resend_payload_cp: coverpoint resend_payload_matches
      iff (!reset) {
      bins next_beat_completes_rvi_and_clears_resend = {1'b1};
    }
    resend_release_cp: coverpoint resend_released iff (!reset) {
      bins completed_resend_returns_once_and_releases_entry = {1'b1};
    }
    resend_beat_error_cp: coverpoint {preceding_corrupt, preceding_denied}
      iff (!reset && checked_resend_response) {
      bins corrupt_only_second_beat_faults_same_rvi = {2'b10};
      bins corrupt_denied_second_beat_faults_same_rvi = {2'b11};
    }
    page_tail_rvi_cp: coverpoint page_tail_rvi_response iff (!reset) {
      bins page_tail_rvi_returns_low_half_for_translation = {1'b1};
    }
    page_tail_entry_release_cp: coverpoint page_tail_released iff (!reset) {
      bins page_tail_releases_entry_without_physical_page_guess = {1'b1};
    }
    page_tail_rvc_cp: coverpoint (checked_single_beat_response && page_tail && !response_is_rvi) iff (!reset) {
      bins page_tail_rvc_completes_without_second_page = {1'b1};
    }
    page_tail_corrupt_cp: coverpoint page_tail_rvi_fault_response iff (!reset) {
      bins corrupt_page_tail_suppresses_halfword_refetch = {1'b1};
    }
    backing_type_cp: coverpoint a_user[1]
      iff (!reset && matching_a_address && a_fire && a_user[1] == request_user[1]) {
      bins device_backing_forwarded = {1'b0};
      bins memory_backing_forwarded = {1'b1};
    }
    page_type_cp: coverpoint a_user[0]
      iff (!reset && matching_a_address && a_fire && a_user[0] == request_user[0]) {
      bins non_nc_page_type_forwarded = {1'b0};
      bins nc_page_type_forwarded = {1'b1};
    }
  endgroup

  frontend_instr_uncache_entry_cg entry_cov = new;
endmodule
