module frontend_wfi_funcov (
  input logic        clock,
  input logic        reset,
  input logic        backend_wfi_req,
  input logic        delayed_wfi_req,
  input logic        backend_wfi_safe,
  input logic        icache_wfi_safe,
  input logic        instr_uncache_wfi_safe,
  input logic        icache_tl_a_valid,
  input logic        icache_tl_a_ready,
  input logic        instr_uncache_tl_a_valid,
  input logic        instr_uncache_tl_a_ready,
  input logic [13:0] icache_mshr_valid,
  input logic [13:0] icache_mshr_issue,
  input logic [1:0]  instr_uncache_entry_state,
  input logic [1:0]  owned_uncache_wait_d,
  input logic [3:0]  owned_uncache_d_return,
  input logic        frontend_flush,
  input logic        backend_redirect
);

  localparam logic [1:0] REFILL_REQ  = 2'h1;
  localparam logic [1:0] REFILL_RESP = 2'h2;
  localparam logic [1:0] SEND_RESP   = 2'h3;

  logic delayed_wfi_req_last_cycle;
  logic icache_issued_last_cycle;
  logic [1:0] owned_uncache_blocks_safe;
  logic [3:0] owned_uncache_d_returned;
  logic [3:0] owned_uncache_safe_after_d;

  wire icache_a_fire = icache_tl_a_valid && icache_tl_a_ready;
  wire instr_uncache_a_fire =
    instr_uncache_tl_a_valid && instr_uncache_tl_a_ready;
  wire icache_mshr_unissued = |(icache_mshr_valid & ~icache_mshr_issue);
  wire icache_mshr_issued = |(icache_mshr_valid & icache_mshr_issue);
  wire icache_multiple_mshr_issued =
    $countones(icache_mshr_valid & icache_mshr_issue) >= 2;
  wire icache_prefetch_unissued =
    |(icache_mshr_valid[13:4] & ~icache_mshr_issue[13:4]);
  wire instr_uncache_refill_req = instr_uncache_entry_state == REFILL_REQ;
  wire instr_uncache_refill_resp = instr_uncache_entry_state == REFILL_RESP;
  wire redirect_or_flush = frontend_flush || backend_redirect;
  wire uncached_beat_inhibits_safe = delayed_wfi_req && icache_wfi_safe &&
    instr_uncache_refill_resp && !instr_uncache_wfi_safe;
  wire uncache_can_release_safe = !redirect_or_flush && delayed_wfi_req && icache_wfi_safe &&
    instr_uncache_wfi_safe && !instr_uncache_tl_a_valid && !backend_wfi_safe;

  always_ff @(posedge clock) begin
    if (reset) begin
      delayed_wfi_req_last_cycle <= 1'b0;
      icache_issued_last_cycle <= 1'b0;
      owned_uncache_blocks_safe <= '0;
      owned_uncache_d_returned <= '0;
      owned_uncache_safe_after_d <= '0;
    end else begin
      delayed_wfi_req_last_cycle <= delayed_wfi_req;
      icache_issued_last_cycle <= icache_mshr_issued;
      owned_uncache_blocks_safe <= uncached_beat_inhibits_safe ? owned_uncache_wait_d : 2'b0;
      owned_uncache_d_returned <= uncached_beat_inhibits_safe && !redirect_or_flush ?
        {2{owned_uncache_wait_d}} & owned_uncache_d_return : 4'b0;
      // Backend safe sees the entry's new safe value one edge after D changes the state.
      owned_uncache_safe_after_d <= uncache_can_release_safe ? {
        (instr_uncache_refill_req ? owned_uncache_d_returned[3:2] : 2'b0),
        (instr_uncache_entry_state == SEND_RESP ? owned_uncache_d_returned[1:0] : 2'b0)} : 4'b0;
    end
  end

  covergroup frontend_wfi_funcov_cg @(posedge clock);
    WFI_req_propagation_delay_cp:
      coverpoint (backend_wfi_req && delayed_wfi_req &&
                  !delayed_wfi_req_last_cycle) iff (!reset) {
        bins req_propagation_delay = {1'b1};
      }
    WFI_idle_safe_return_cp:
      coverpoint (delayed_wfi_req && !icache_mshr_valid &&
                  instr_uncache_entry_state == 2'h0 && icache_wfi_safe &&
                  instr_uncache_wfi_safe && backend_wfi_safe) iff (!reset) {
        bins idle_safe_return = {1'b1};
      }
    WFI_safe_gated_by_req_cp:
      coverpoint (!backend_wfi_req && icache_wfi_safe &&
                  instr_uncache_wfi_safe && !backend_wfi_safe) iff (!reset) {
        bins safe_gated_by_req = {1'b1};
      }
    WFI_safe_and_cp:
      coverpoint (delayed_wfi_req &&
                  (icache_wfi_safe ^ instr_uncache_wfi_safe) &&
                  !backend_wfi_safe) iff (!reset) {
        bins safe_and = {1'b1};
      }
    WFI_blocks_external_a_cp:
      coverpoint (delayed_wfi_req &&
                  (icache_mshr_unissued || instr_uncache_refill_req) &&
                  !icache_tl_a_valid && !instr_uncache_tl_a_valid) iff (!reset) {
        bins blocks_external_a = {1'b1};
      }
    WFI_release_reissues_blocked_request_cp:
      coverpoint (delayed_wfi_req_last_cycle && !delayed_wfi_req &&
                  (icache_mshr_unissued || instr_uncache_refill_req) &&
                  (icache_a_fire || instr_uncache_a_fire)) iff (!reset) {
        bins release_reissues_blocked_request = {1'b1};
      }
    WFI_flush_or_redirect_cp:
      coverpoint (delayed_wfi_req && (frontend_flush || backend_redirect) &&
                  (icache_mshr_unissued || instr_uncache_refill_req) &&
                  !icache_tl_a_valid && !instr_uncache_tl_a_valid) iff (!reset) {
        bins flush_or_redirect = {1'b1};
      }
    WFI_reset_request_cp:
      coverpoint (reset && backend_wfi_req) {
        bins reset_request = {1'b1};
      }
    WFI_icache_unissued_mshr_gated_cp:
      coverpoint (delayed_wfi_req && icache_mshr_unissued &&
                  !icache_tl_a_valid) iff (!reset) {
        bins icache_unissued_mshr_gated = {1'b1};
      }
    WFI_icache_issued_mshr_pending_cp:
      coverpoint (delayed_wfi_req && icache_mshr_issued &&
                  !icache_wfi_safe && !backend_wfi_safe) iff (!reset) {
        bins icache_issued_mshr_pending = {1'b1};
      }
    WFI_icache_pending_completion_cp:
      coverpoint (icache_issued_last_cycle && delayed_wfi_req &&
                  !icache_mshr_issued && icache_wfi_safe) iff (!reset) {
        bins icache_pending_completion = {1'b1};
      }
    WFI_icache_multiple_mshr_pending_cp:
      coverpoint (delayed_wfi_req && icache_multiple_mshr_issued &&
                  !icache_wfi_safe) iff (!reset) {
        bins icache_multiple_mshr_pending = {1'b1};
      }
    WFI_prefetch_unissued_gated_cp:
      coverpoint (delayed_wfi_req && icache_prefetch_unissued &&
                  !icache_tl_a_valid) iff (!reset) {
        bins prefetch_unissued_gated = {1'b1};
      }
    WFI_instr_uncache_refill_req_gated_cp:
      coverpoint (delayed_wfi_req && instr_uncache_refill_req &&
                  !instr_uncache_tl_a_valid) iff (!reset) {
        bins instr_uncache_refill_req_gated = {1'b1};
      }
    WFI_instr_uncache_refill_resp_pending_cp:
      coverpoint (delayed_wfi_req && instr_uncache_refill_resp &&
                  !instr_uncache_wfi_safe && !backend_wfi_safe) iff (!reset) {
        bins instr_uncache_refill_resp_pending = {1'b1};
      }
    WFI_owned_uncache_safe_inhibit_cp:
      coverpoint owned_uncache_blocks_safe iff (!reset && !backend_wfi_safe) {
        bins nc_response_pending_blocks_safe_return = {2'b01};
        bins ordered_response_pending_blocks_safe_return = {2'b10};
      }
    WFI_owned_uncache_safe_after_d_cp:
      coverpoint owned_uncache_safe_after_d
        iff (!reset && !redirect_or_flush && delayed_wfi_req && backend_wfi_safe) {
        bins nc_final_d_allows_safe_return = {4'b0001};
        bins ordered_final_d_allows_safe_return = {4'b0010};
        bins nc_next_beat_waits_to_issue_while_safe = {4'b0100};
        bins ordered_next_beat_waits_to_issue_while_safe = {4'b1000};
      }
  endgroup

  frontend_wfi_funcov_cg wfi_funcov_cg = new();

endmodule
