module frontend_nc_fetch_funcov (
  input logic         clock,
  input logic         reset,
  input logic         s2_valid,
  input logic         s2_req_is_uncache,
  input logic         s2_use_uncache,
  input logic         s2_pmp_mmio_0,
  input logic [1:0]   s2_pbmt_0,
  input logic [2:0]   s2_exception_0,
  input logic         nc_fetch_fault_bypasses_uncache,
  input logic         nc_itlb_fault_delivered,
  input logic         nc_pmp_instr_fault_delivered,
  input logic         uncache_input_valid,
  input logic         uncache_input_ready,
  input logic [1:0]   uncache_state,
  input logic         backend_can_accept,
  input logic         owned_tl_d_fire,
  input logic         tl_d_corrupt,
  input logic         tl_d_denied,
  input logic         uncache_resp_valid,
  input logic         response_retires,
  input logic         response_suppressed,
  input logic         to_ibuffer_valid,
  input logic         to_ibuffer_ready,
  input logic         backend_redirect,
  input logic         ifu_flush,
  input logic         wb_redirect,
  input logic         wb_path_valid,
  input logic         s0_accept,
  input logic         s1_transfer,
  input logic         s1_flush,
  input logic [1:0]   icache_nc_refill_bypass
);

  localparam logic [1:0] IDLE             = 2'h0;
  localparam logic [1:0] WAIT_RESP        = 2'h3;
  localparam logic [1:0] PBMT_NC          = 2'h1;
  logic        nc_active;
  logic        prev_backend_can_accept;
  logic [1:0] s1_nc_refill_bypass;
  logic [1:0] s2_nc_refill_bypass;

  wire nc_candidate = s2_valid && s2_req_is_uncache &&
    !s2_pmp_mmio_0 && s2_pbmt_0 == PBMT_NC;
  wire uncache_input_fire = uncache_input_valid && uncache_input_ready;
  wire nc_accept = nc_candidate && s2_use_uncache && uncache_input_fire && !ifu_flush;
  wire nc_pending = nc_candidate || nc_active;
  wire [3:0] nc_path_selection =
    (s2_valid && s2_req_is_uncache) ? {1'b1, s2_pmp_mmio_0, s2_pbmt_0} : 4'h0;
  wire [2:0] nc_d_response_kind = owned_tl_d_fire ? {1'b1, tl_d_corrupt, tl_d_denied} : 3'h0;

  // Carry MainPipe's refill disposition along the actual IFU transfer.
  always_ff @(posedge clock) begin
    if (reset || s1_flush) s1_nc_refill_bypass <= '0;
    else if (s0_accept) s1_nc_refill_bypass <= icache_nc_refill_bypass;
    else if (s1_transfer) s1_nc_refill_bypass <= '0;

    if (reset || ifu_flush) s2_nc_refill_bypass <= '0;
    else if (s1_transfer) s2_nc_refill_bypass <= s1_nc_refill_bypass;
  end

  always_ff @(posedge clock) begin
    if (reset) begin
      nc_active <= 1'b0;
      prev_backend_can_accept <= 1'b0;
    end else begin
      if (ifu_flush) begin
        nc_active <= 1'b0;
      end else if (nc_accept) begin
        nc_active <= 1'b1;
      end else if (uncache_resp_valid) begin
        nc_active <= 1'b0;
      end

      prev_backend_can_accept <= backend_can_accept;
    end
  end

  covergroup frontend_nc_fetch_cg @(posedge clock);
    option.per_instance = 1;

    NC_path_selection_cp:
      coverpoint nc_path_selection iff (!reset) {
        bins pbmt_nc = {4'b1001};
        bins pmp_mmio = {4'b1100, 4'b1101, 4'b1110, 4'b1111};
      }
    NC_path_with_fetch_exception_cp:
      coverpoint nc_fetch_fault_bypasses_uncache iff (!reset) {
        bins path_with_fetch_exception = {1'b1};
      }
    NC_exception_source_cp:
      coverpoint {nc_itlb_fault_delivered, nc_pmp_instr_fault_delivered} iff (!reset) {
        bins itlb_exception_bypasses_uncache = {2'b10};
        bins pmp_instruction_fault_bypasses_uncache = {2'b01};
      }
    NC_non_nc_fetch_exception_cp:
      coverpoint (s2_valid && s2_pbmt_0 != PBMT_NC &&
                  !s2_pmp_mmio_0 && s2_exception_0 != 3'h0) iff (!reset) {
        bins non_nc_fetch_exception = {1'b1};
      }
    NC_pbmt_nc_with_pmp_mmio_cp:
      coverpoint (s2_valid && s2_req_is_uncache && s2_pmp_mmio_0 &&
                  s2_pbmt_0 == PBMT_NC) iff (!reset) {
        bins pbmt_nc_with_pmp_mmio = {1'b1};
      }
    NC_uncache_path_accept_cp:
      coverpoint nc_accept iff (!reset) {
        bins uncache_path_accept = {1'b1};
      }
    NC_icache_refill_bypass_cp:
      coverpoint s2_nc_refill_bypass iff (!reset && nc_accept) {
        bins nc_without_matching_way_bypasses_demand_refill = {2'h1};
        bins nc_with_matching_way_bypasses_demand_refill = {2'h2};
      }
    NC_wait_resp_rejects_new_req_cp:
      coverpoint (nc_active && uncache_state == WAIT_RESP &&
                  !uncache_input_ready) iff (!reset) {
        bins wait_resp_rejects_new_req = {1'b1};
      }
    NC_tl_d_response_cp:
      coverpoint nc_d_response_kind iff (!reset) {
        bins clean = {3'b100};
        bins corrupt = {3'b110};
        bins denied = {3'b101, 3'b111};
      }
    NC_response_to_idle_cp:
      coverpoint response_retires iff (!reset) {
        bins response_to_idle = {1'b1};
      }
    NC_backend_redirect_pending_cp:
      coverpoint (nc_pending && backend_redirect) iff (!reset) {
        bins backend_redirect_pending = {1'b1};
      }
    NC_backend_redirect_wait_resp_cp:
      coverpoint (nc_active && uncache_state == WAIT_RESP &&
                  backend_redirect) iff (!reset) {
        bins backend_redirect_wait_resp = {1'b1};
      }
    NC_checker_redirect_pending_cp:
      coverpoint (nc_pending && wb_path_valid && wb_redirect) iff (!reset) {
        bins checker_redirect_pending = {1'b1};
      }
    NC_flush_with_response_cp:
      coverpoint response_suppressed iff (!reset) {
        bins flush_with_response = {1'b1};
      }
    NC_backend_can_accept_low_cp:
      coverpoint (nc_pending && !backend_can_accept) iff (!reset) {
        bins backend_can_accept_low = {1'b1};
      }
    NC_backend_can_accept_rise_cp:
      coverpoint (nc_pending && !prev_backend_can_accept &&
                  backend_can_accept) iff (!reset) {
        bins backend_can_accept_rise = {1'b1};
      }
    NC_backend_can_accept_high_cp:
      coverpoint (nc_pending && prev_backend_can_accept &&
                  backend_can_accept) iff (!reset) {
        bins backend_can_accept_high = {1'b1};
      }
    NC_backend_can_accept_fall_cp:
      coverpoint (nc_pending && prev_backend_can_accept &&
                  !backend_can_accept) iff (!reset) {
        bins backend_can_accept_fall = {1'b1};
      }
    NC_result_held_by_ibuffer_cp:
      coverpoint (nc_active && to_ibuffer_valid && !to_ibuffer_ready) iff (!reset) {
        bins result_held_by_ibuffer = {1'b1};
      }
  endgroup

  frontend_nc_fetch_cg nc_fetch_cg = new();

endmodule
