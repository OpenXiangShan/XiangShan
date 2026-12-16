module frontend_ifu_exception_delivery_funcov (
  input logic             clock,
  input logic             reset,
  input logic             ptw_resp_valid,
  input logic [1:0]       ptw_resp_s2xlate,
  input logic             ptw_resp_s1_pf,
  input logic             ptw_resp_s1_af,
  input logic             ptw_resp_s2_gpf,
  input logic             ptw_resp_s2_gaf,
  input logic             ptw_req_valid,
  input logic             ptw_req_ready,
  input logic [37:0]      ptw_req_vpn,
  input logic [1:0]       ptw_req_s2xlate,
  input logic             ptw_filter_resp_valid,
  input logic [7:0]       ptw_filter_match_vec,
  input logic [7:0][37:0] ptw_filter_match_vpn,
  input logic [1:0]       ptw_filter_resp_s2xlate,
  input logic             ptw_filter_resp_s1_pf,
  input logic             ptw_filter_resp_s1_af,
  input logic             ptw_filter_resp_s2_gpf,
  input logic             ptw_filter_resp_s2_gaf,
  input logic             ptw_filter_flush,
  input logic             icache_d_valid,
  input logic             icache_d_denied,
  input logic             icache_d_corrupt,
  input logic             icache_cross64_first_denied,
  input logic             icache_cross64_first_corrupt,
  input logic             icache_cross64_second_denied,
  input logic             icache_cross64_second_corrupt,
  input logic             icache_cross64_rvi,
  input logic             icache_ifu_req_valid,
  input logic [49:0]      icache_ifu_start_vaddr,
  input logic [31:0]      icache_ifu_maybe_rvc_map,
  input logic [1:0]       icache_ifu_pbmt,
  input logic             icache_ifu_pmp_mmio,
  input logic [2:0]       icache_ifu_exception,
  input logic             icache_meta_ecc_error,
  input logic             icache_data_ecc_error,
  input logic             backend_can_accept,
  input logic             uncache_d_valid,
  input logic             uncache_d_denied,
  input logic             uncache_d_corrupt,
  input logic             uncache_req_valid,
  input logic             uncache_req_ready,
  input logic [2:0]       uncache_req_addr_low,
  input logic             uncache_ifu_resp_valid,
  input logic             uncache_ifu_resp_denied,
  input logic             uncache_ifu_resp_corrupt,
  input logic             uncache_ifu_resp_need_resend,
  input logic [49:0]      uncache_pc,
  input logic             ifu_to_ibuffer_valid,
  input logic             ifu_to_ibuffer_ready,
  input logic             ifu_to_ibuffer_ftq_flag,
  input logic [5:0]       ifu_to_ibuffer_ftq_value,
  input logic [2:0]       ifu_exception_type,
  input logic             ifu_exception_cross_page,
  input logic             ifu_s2_req_is_uncache,
  input logic             ifu_s2_prev_end_half_rvi,
  input logic [49:0]      ifu_s2_prev_end_half_rvi_pc,
  input logic             ifu_s2_flush,
  input logic             ifu_s2_ftq_flag,
  input logic [5:0]       ifu_s2_ftq_value,
  input logic [49:0]      ifu_s2_pc,
  input logic [2:0]       ifu_s2_icache_exception,
  input logic [2:0]       ifu_uncache_exception,
  input logic             trigger_pc_match,
  input logic             ifu_s2_cacheable,
  input logic             uncache_response_valid,
  input logic [7:0]       cfvec_valid,
  input logic [7:0]       cfvec_is_rvc,
  input logic [7:0]       cfvec_illegal_instruction,
  input logic [7:0][3:0]  cfvec_trigger
);

  localparam logic [1:0] NO_STAGE    = 2'b00;
  localparam logic [1:0] ONLY_STAGE1 = 2'b01;
  localparam logic [1:0] ONLY_STAGE2 = 2'b10;
  localparam logic [1:0] ALL_STAGE   = 2'b11;

  logic cfvec_triggered;
  logic illegal_rvc_seen;
  logic uncache_cross8_pending;
  logic uncache_cross8_wait_second;
  logic [2:0] uncache_cross8_first_error_sample;
  logic [2:0] uncache_cross8_second_error_sample;
  logic [37:0] uncache_cross_page_expected_vpn;
  logic       uncache_cross_page_context_pending;
  logic       uncache_cross_page_saved_fault_valid;
  logic [37:0] uncache_cross_page_saved_fault_vpn;
  logic [3:0] uncache_cross_page_saved_fault_kind;
  logic [1:0] uncache_cross_page_saved_no_stage_fault;
  logic       uncache_cross_page_fault_pending;
  logic [3:0] uncache_cross_page_fault_kind;
  logic [1:0] uncache_cross_page_no_stage_fault_sample;
  logic       uncache_cross_page_delivery_pending;
  logic [49:0] uncache_cross_page_half_pc;
  logic       cacheable_cross_page_pending;
  logic       cacheable_cross_page_wait_resp;
  logic [37:0] cacheable_cross_page_expected_vpn;
  logic [1:0]  cacheable_cross_page_s2xlate;
  logic       cacheable_cross_page_fault_pending;
  logic [3:0] cacheable_cross_page_fault_kind;
  logic       cacheable_last_ptw_req_valid;
  logic [37:0] cacheable_last_ptw_req_vpn;
  logic [1:0]  cacheable_last_ptw_req_s2xlate;
  logic       cacheable_saved_ptw_resp_valid;
  logic [37:0] cacheable_saved_ptw_resp_vpn;
  logic [3:0]  cacheable_saved_ptw_resp_kind;

  wire ifu_to_ibuffer_fire = ifu_to_ibuffer_valid && ifu_to_ibuffer_ready;
  wire uncache_req_fire = uncache_req_valid && uncache_req_ready;
  wire uncache_cross8_req_fire = uncache_req_fire && uncache_req_addr_low[1:0] == 2'b11;
  wire uncache_cross8_first_resp =
    uncache_cross8_pending && !uncache_cross8_wait_second && uncache_d_valid;
  wire uncache_cross8_second_resp =
    uncache_cross8_pending && uncache_cross8_wait_second && uncache_d_valid;
  wire [1:0] uncache_cross8_response_error =
    {uncache_d_corrupt, uncache_d_denied};
  wire uncache_cross_page_context_event =
    (uncache_ifu_resp_valid && uncache_ifu_resp_need_resend &&
      uncache_pc[10:0] == 11'h7ff) ||
    (ifu_s2_req_is_uncache && ifu_s2_prev_end_half_rvi &&
      ifu_s2_prev_end_half_rvi_pc[10:0] == 11'h7ff);
  wire [37:0] uncache_cross_page_context_expected_vpn =
    (uncache_ifu_resp_valid && uncache_ifu_resp_need_resend &&
      uncache_pc[10:0] == 11'h7ff)
      ? uncache_pc[48:11] + 1'b1
      : ifu_s2_prev_end_half_rvi_pc[48:11] + 1'b1;
  wire [37:0] uncache_cross_page_match_vpn =
    uncache_cross_page_context_event
      ? uncache_cross_page_context_expected_vpn
      : uncache_cross_page_expected_vpn;
  logic uncache_cross_page_vpn_match;
  always_comb begin
    uncache_cross_page_vpn_match = 1'b0;
    for (int entry = 0; entry < 8; entry++) begin
      uncache_cross_page_vpn_match |= ptw_filter_match_vec[entry] &&
        ptw_filter_match_vpn[entry] == uncache_cross_page_match_vpn;
    end
  end
  wire ptw_filter_response_fault =
    (ptw_filter_resp_s2xlate == NO_STAGE &&
      (ptw_filter_resp_s1_pf || ptw_filter_resp_s1_af)) ||
    (ptw_filter_resp_s2xlate == ONLY_STAGE1 &&
      (ptw_filter_resp_s1_pf || ptw_filter_resp_s1_af)) ||
    (ptw_filter_resp_s2xlate == ONLY_STAGE2 &&
      (ptw_filter_resp_s2_gpf || ptw_filter_resp_s2_gaf)) ||
    (ptw_filter_resp_s2xlate == ALL_STAGE &&
      (ptw_filter_resp_s1_pf || ptw_filter_resp_s1_af ||
       ptw_filter_resp_s2_gpf || ptw_filter_resp_s2_gaf));
  wire [3:0] ptw_filter_response_fault_kind =
    ptw_filter_resp_s2xlate == NO_STAGE
      ? 4'd0
      : ptw_filter_resp_s2xlate == ONLY_STAGE1
      ? (ptw_filter_resp_s1_pf ? 4'd1 : 4'd2)
      : ptw_filter_resp_s2xlate == ONLY_STAGE2
        ? (ptw_filter_resp_s2_gpf ? 4'd3 : 4'd4)
        : ptw_filter_resp_s1_pf ? 4'd5
        : ptw_filter_resp_s1_af ? 4'd6
        : ptw_filter_resp_s2_gpf ? 4'd7 : 4'd8;
  wire [3:0] ptw_filter_fault_kind_for_cacheable =
    ptw_filter_resp_s2xlate == NO_STAGE
      ? (ptw_filter_resp_s1_pf ? 4'd1 : 4'd2)
      : ptw_filter_resp_s2xlate == ONLY_STAGE1
        ? (ptw_filter_resp_s1_pf ? 4'd3 : 4'd4)
        : ptw_filter_resp_s2xlate == ONLY_STAGE2
          ? (ptw_filter_resp_s2_gpf ? 4'd5 : 4'd6)
          : ptw_filter_resp_s1_pf ? 4'd7
          : ptw_filter_resp_s1_af ? 4'd8
          : ptw_filter_resp_s2_gpf ? 4'd9 : 4'd10;
  wire uncache_cross_page_ptw_fault = ptw_filter_resp_valid &&
    (uncache_cross_page_context_pending || uncache_cross_page_context_event) &&
    uncache_cross_page_vpn_match && ptw_filter_response_fault;
  logic [37:0] ptw_filter_fault_vpn;
  logic ptw_filter_fault_vpn_valid;
  always_comb begin
    ptw_filter_fault_vpn = '0;
    ptw_filter_fault_vpn_valid = 1'b0;
    for (int entry = 0; entry < 8; entry++) begin
      if (!ptw_filter_fault_vpn_valid && ptw_filter_match_vec[entry]) begin
        ptw_filter_fault_vpn = ptw_filter_match_vpn[entry];
        ptw_filter_fault_vpn_valid = 1'b1;
      end
    end
  end
  wire uncache_cross_page_saved_fault_match = uncache_cross_page_context_event &&
    uncache_cross_page_saved_fault_valid &&
    uncache_cross_page_saved_fault_vpn == uncache_cross_page_context_expected_vpn;
  wire ptw_req_fire = ptw_req_valid && ptw_req_ready;
  wire [1:0] uncache_cross_page_no_stage_fault =
    uncache_cross_page_ptw_fault && ptw_filter_resp_s2xlate == NO_STAGE
      ? {ptw_filter_resp_s1_pf, ptw_filter_resp_s1_af} : 2'b00;
  wire cacheable_cross_page_first_half = icache_ifu_req_valid &&
    !cacheable_cross_page_pending && !cacheable_cross_page_wait_resp &&
    !cacheable_cross_page_fault_pending &&
    icache_ifu_start_vaddr[10:0] == 11'h7e0 &&
    !icache_ifu_maybe_rvc_map[5'd31] && icache_ifu_pbmt == 2'b00 &&
    !icache_ifu_pmp_mmio && icache_ifu_exception == 3'd0;
  wire [37:0] cacheable_cross_page_expected_vpn_now =
    icache_ifu_start_vaddr[48:11] + 1'b1;
  wire cacheable_cross_page_ptw_req = cacheable_cross_page_pending &&
    ptw_req_fire && ptw_req_vpn == cacheable_cross_page_expected_vpn;
  wire cacheable_cross_page_same_cycle_ptw_req = cacheable_cross_page_first_half &&
    ptw_req_fire && ptw_req_vpn == cacheable_cross_page_expected_vpn_now;
  wire cacheable_saved_ptw_resp_match = cacheable_cross_page_first_half &&
    cacheable_saved_ptw_resp_valid &&
    cacheable_saved_ptw_resp_vpn == cacheable_cross_page_expected_vpn_now;
  wire cacheable_last_ptw_req_match = cacheable_cross_page_first_half &&
    cacheable_last_ptw_req_valid &&
    cacheable_last_ptw_req_vpn == cacheable_cross_page_expected_vpn_now;
  wire cacheable_cross_page_ptw_resp = cacheable_cross_page_wait_resp &&
    ptw_resp_valid && ptw_resp_s2xlate == cacheable_cross_page_s2xlate;
  wire cacheable_cross_page_ptw_fault = cacheable_cross_page_ptw_resp &&
    ((ptw_resp_s2xlate == NO_STAGE && (ptw_resp_s1_pf || ptw_resp_s1_af)) ||
     (ptw_resp_s2xlate == ONLY_STAGE1 && (ptw_resp_s1_pf || ptw_resp_s1_af)) ||
     (ptw_resp_s2xlate == ONLY_STAGE2 && (ptw_resp_s2_gpf || ptw_resp_s2_gaf)) ||
     (ptw_resp_s2xlate == ALL_STAGE &&
      (ptw_resp_s1_pf || ptw_resp_s1_af || ptw_resp_s2_gpf || ptw_resp_s2_gaf)));
  wire cross_page_exception = ifu_to_ibuffer_fire && ifu_exception_cross_page &&
    ifu_exception_type != 3'd0;
  wire uncache_cross_page_single_exception_source =
    (ifu_s2_icache_exception != 3'd0) ^ (ifu_uncache_exception != 3'd0);
  wire uncache_cross_page_exception_delivery = cross_page_exception &&
    uncache_cross_page_delivery_pending &&
    {ifu_to_ibuffer_ftq_flag, ifu_to_ibuffer_ftq_value} ==
      {ifu_s2_ftq_flag, ifu_s2_ftq_value} &&
    ifu_s2_prev_end_half_rvi &&
    ifu_s2_prev_end_half_rvi_pc == uncache_cross_page_half_pc &&
    ifu_s2_pc[48:11] == uncache_cross_page_expected_vpn;
  wire uncache_cross_page_exception_condition =
    uncache_cross_page_exception_delivery && uncache_cross_page_single_exception_source;
  wire illegal_rvc_cfvec = |(cfvec_valid & cfvec_is_rvc & cfvec_illegal_instruction);
  wire any_cfvec_exception = |(cfvec_valid & cfvec_illegal_instruction);

  always_comb begin
    cfvec_triggered = 1'b0;
    for (int slot = 0; slot < 8; slot++) begin
      cfvec_triggered |= cfvec_valid[slot] && cfvec_trigger[slot] != 4'd0;
    end
  end

  always_ff @(posedge clock) begin
    if (reset) begin
      illegal_rvc_seen <= 1'b0;
      uncache_cross8_pending <= 1'b0;
      uncache_cross8_wait_second <= 1'b0;
      uncache_cross8_first_error_sample <= 3'b000;
      uncache_cross8_second_error_sample <= 3'b000;
      uncache_cross_page_expected_vpn <= '0;
      uncache_cross_page_context_pending <= 1'b0;
      uncache_cross_page_saved_fault_valid <= 1'b0;
      uncache_cross_page_saved_fault_vpn <= '0;
      uncache_cross_page_saved_fault_kind <= 4'd0;
      uncache_cross_page_saved_no_stage_fault <= 2'b00;
      uncache_cross_page_fault_pending <= 1'b0;
      uncache_cross_page_fault_kind <= 4'd0;
      uncache_cross_page_no_stage_fault_sample <= 2'b00;
      uncache_cross_page_delivery_pending <= 1'b0;
      uncache_cross_page_half_pc <= '0;
      cacheable_cross_page_pending <= 1'b0;
      cacheable_cross_page_wait_resp <= 1'b0;
      cacheable_cross_page_expected_vpn <= '0;
      cacheable_cross_page_s2xlate <= NO_STAGE;
      cacheable_cross_page_fault_pending <= 1'b0;
      cacheable_cross_page_fault_kind <= 4'd0;
      cacheable_last_ptw_req_valid <= 1'b0;
      cacheable_last_ptw_req_vpn <= '0;
      cacheable_last_ptw_req_s2xlate <= NO_STAGE;
      cacheable_saved_ptw_resp_valid <= 1'b0;
      cacheable_saved_ptw_resp_vpn <= '0;
      cacheable_saved_ptw_resp_kind <= 4'd0;
    end else begin
      uncache_cross_page_fault_pending <= 1'b0;
      uncache_cross_page_no_stage_fault_sample <= 2'b00;
      cacheable_cross_page_fault_pending <= 1'b0;
      if (ptw_req_fire) begin
        cacheable_last_ptw_req_valid <= 1'b1;
        cacheable_last_ptw_req_vpn <= ptw_req_vpn;
        cacheable_last_ptw_req_s2xlate <= ptw_req_s2xlate;
      end
      if (ptw_filter_resp_valid && ptw_filter_response_fault &&
          ptw_filter_fault_vpn_valid) begin
        cacheable_saved_ptw_resp_valid <= 1'b1;
        cacheable_saved_ptw_resp_vpn <= ptw_filter_fault_vpn;
        cacheable_saved_ptw_resp_kind <= ptw_filter_fault_kind_for_cacheable;
      end
      illegal_rvc_seen <= illegal_rvc_cfvec;
      uncache_cross8_first_error_sample <= {
        uncache_cross8_first_resp,
        uncache_cross8_response_error
      };
      uncache_cross8_second_error_sample <= {
        uncache_cross8_second_resp,
        uncache_cross8_response_error
      };

      // Capture a cross-page candidate from the first-half resend or saved IFU context.
      if (uncache_cross_page_context_event) begin
        uncache_cross_page_context_pending <= 1'b1;
        uncache_cross_page_expected_vpn <= uncache_cross_page_context_expected_vpn;
        uncache_cross_page_delivery_pending <= 1'b0;
        uncache_cross_page_fault_kind <= 4'd0;
        uncache_cross_page_half_pc <= uncache_ifu_resp_valid && uncache_ifu_resp_need_resend
          ? uncache_pc : ifu_s2_prev_end_half_rvi_pc;
      end

      if (ptw_filter_resp_valid && ptw_filter_response_fault &&
          ptw_filter_fault_vpn_valid) begin
        uncache_cross_page_saved_fault_valid <= 1'b1;
        uncache_cross_page_saved_fault_vpn <= ptw_filter_fault_vpn;
        uncache_cross_page_saved_fault_kind <= ptw_filter_response_fault_kind;
        uncache_cross_page_saved_no_stage_fault <=
          ptw_filter_resp_s2xlate == NO_STAGE
            ? {ptw_filter_resp_s1_pf, ptw_filter_resp_s1_af}
            : 2'b00;
      end

      if (uncache_cross_page_saved_fault_match) begin
        uncache_cross_page_fault_pending <= 1'b1;
        uncache_cross_page_delivery_pending <= 1'b1;
        uncache_cross_page_fault_kind <= uncache_cross_page_saved_fault_kind;
        uncache_cross_page_no_stage_fault_sample <=
          uncache_cross_page_saved_no_stage_fault;
        uncache_cross_page_saved_fault_valid <= 1'b0;
      end

      // PTWFilter supplies the response-aligned set of request VPNs satisfied by this response.
      if (uncache_cross_page_ptw_fault) begin
        uncache_cross_page_fault_pending <= 1'b1;
        uncache_cross_page_delivery_pending <= 1'b1;
        uncache_cross_page_fault_kind <= ptw_filter_response_fault_kind;
        uncache_cross_page_no_stage_fault_sample <= uncache_cross_page_no_stage_fault;
        uncache_cross_page_saved_fault_valid <= 1'b0;
      end

      if (uncache_cross_page_exception_delivery) begin
        uncache_cross_page_context_pending <= 1'b0;
        uncache_cross_page_delivery_pending <= 1'b0;
      end else if ((uncache_ifu_resp_valid && !uncache_ifu_resp_need_resend &&
                    !uncache_cross_page_delivery_pending) ||
                   (uncache_req_fire && !uncache_cross_page_context_event) ||
                   ifu_s2_flush || ptw_filter_flush) begin
        uncache_cross_page_context_pending <= 1'b0;
        uncache_cross_page_delivery_pending <= 1'b0;
        if (ifu_s2_flush || ptw_filter_flush)
          uncache_cross_page_saved_fault_valid <= 1'b0;
      end

      if (cacheable_cross_page_first_half) begin
        cacheable_cross_page_pending <= 1'b1;
        cacheable_cross_page_wait_resp <= 1'b0;
        cacheable_cross_page_expected_vpn <=
          cacheable_cross_page_expected_vpn_now;
        cacheable_cross_page_fault_kind <= 4'd0;
        if (cacheable_saved_ptw_resp_match) begin
          cacheable_cross_page_fault_pending <= 1'b1;
          cacheable_cross_page_fault_kind <= cacheable_saved_ptw_resp_kind;
          cacheable_saved_ptw_resp_valid <= 1'b0;
        end else if (cacheable_last_ptw_req_match) begin
          cacheable_cross_page_wait_resp <= 1'b1;
          cacheable_cross_page_s2xlate <= cacheable_last_ptw_req_s2xlate;
        end
      end
      if (cacheable_cross_page_ptw_req || cacheable_cross_page_same_cycle_ptw_req) begin
        cacheable_cross_page_pending <= 1'b0;
        cacheable_cross_page_wait_resp <= 1'b1;
        cacheable_cross_page_s2xlate <= ptw_req_s2xlate;
      end
      if (cacheable_cross_page_ptw_resp) begin
        cacheable_cross_page_wait_resp <= 1'b0;
      end
      if (cacheable_cross_page_ptw_fault) begin
        cacheable_cross_page_fault_pending <= 1'b1;
        if (ptw_resp_s2xlate == NO_STAGE)
          cacheable_cross_page_fault_kind <= ptw_resp_s1_pf ? 4'd1 : 4'd2;
        else if (ptw_resp_s2xlate == ONLY_STAGE1)
          cacheable_cross_page_fault_kind <= ptw_resp_s1_pf ? 4'd3 : 4'd4;
        else if (ptw_resp_s2xlate == ONLY_STAGE2)
          cacheable_cross_page_fault_kind <= ptw_resp_s2_gpf ? 4'd5 : 4'd6;
        else if (ptw_resp_s1_pf)
          cacheable_cross_page_fault_kind <= 4'd7;
        else if (ptw_resp_s1_af)
          cacheable_cross_page_fault_kind <= 4'd8;
        else if (ptw_resp_s2_gpf)
          cacheable_cross_page_fault_kind <= 4'd9;
        else
          cacheable_cross_page_fault_kind <= 4'd10;
      end

      if (uncache_cross8_req_fire && !uncache_cross8_pending) begin
        uncache_cross8_pending <= 1'b1;
        uncache_cross8_wait_second <= 1'b0;
      end else if (uncache_cross8_first_resp) begin
        if (uncache_cross8_response_error == 2'b00) begin
          uncache_cross8_wait_second <= 1'b1;
        end else begin
          uncache_cross8_pending <= 1'b0;
          uncache_cross8_wait_second <= 1'b0;
        end
      end else if (uncache_cross8_second_resp) begin
        uncache_cross8_pending <= 1'b0;
        uncache_cross8_wait_second <= 1'b0;
      end
    end
  end

  covergroup frontend_ifu_exception_delivery_cg @(posedge clock);
    option.per_instance = 1;

    IFED_ptw_no_stage_page_fault_cp: coverpoint (ptw_resp_valid && ptw_resp_s2xlate == NO_STAGE && ptw_resp_s1_pf) iff (!reset) {
      bins ptw_no_stage_page_fault = {1'b1};
    }
    IFED_ptw_no_stage_access_fault_cp: coverpoint (ptw_resp_valid && ptw_resp_s2xlate == NO_STAGE && ptw_resp_s1_af) iff (!reset) {
      bins ptw_no_stage_access_fault = {1'b1};
    }
    IFED_ptw_only_stage1_page_fault_cp: coverpoint (ptw_resp_valid && ptw_resp_s2xlate == ONLY_STAGE1 && ptw_resp_s1_pf) iff (!reset) {
      bins ptw_only_stage1_page_fault = {1'b1};
    }
    IFED_ptw_only_stage1_access_fault_cp: coverpoint (ptw_resp_valid && ptw_resp_s2xlate == ONLY_STAGE1 && ptw_resp_s1_af) iff (!reset) {
      bins ptw_only_stage1_access_fault = {1'b1};
    }
    IFED_ptw_only_stage2_guest_page_fault_cp: coverpoint (ptw_resp_valid && ptw_resp_s2xlate == ONLY_STAGE2 && ptw_resp_s2_gpf) iff (!reset) {
      bins ptw_only_stage2_guest_page_fault = {1'b1};
    }
    IFED_ptw_only_stage2_guest_access_fault_cp: coverpoint (ptw_resp_valid && ptw_resp_s2xlate == ONLY_STAGE2 && ptw_resp_s2_gaf) iff (!reset) {
      bins ptw_only_stage2_guest_access_fault = {1'b1};
    }
    IFED_ptw_all_stage_page_fault_cp: coverpoint (ptw_resp_valid && ptw_resp_s2xlate == ALL_STAGE && ptw_resp_s1_pf) iff (!reset) {
      bins ptw_all_stage_page_fault = {1'b1};
    }
    IFED_ptw_all_stage_access_fault_cp: coverpoint (ptw_resp_valid && ptw_resp_s2xlate == ALL_STAGE && ptw_resp_s1_af) iff (!reset) {
      bins ptw_all_stage_access_fault = {1'b1};
    }
    IFED_ptw_all_stage_guest_page_fault_cp: coverpoint (ptw_resp_valid && ptw_resp_s2xlate == ALL_STAGE && ptw_resp_s2_gpf) iff (!reset) {
      bins ptw_all_stage_guest_page_fault = {1'b1};
    }
    IFED_ptw_all_stage_guest_access_fault_cp: coverpoint (ptw_resp_valid && ptw_resp_s2xlate == ALL_STAGE && ptw_resp_s2_gaf) iff (!reset) {
      bins ptw_all_stage_guest_access_fault = {1'b1};
    }

    IFED_icache_d_corrupt_cp:
      coverpoint (icache_d_valid && icache_d_corrupt) iff (!reset) {
        bins icache_d_corrupt = {1'b1};
      }
    IFED_icache_d_denied_cp:
      coverpoint (icache_d_valid && icache_d_denied) iff (!reset) {
        bins icache_d_denied = {1'b1};
      }
    IFED_icache_cross64_first_corrupt_cp:
      coverpoint (icache_cross64_rvi && icache_cross64_first_corrupt) iff (!reset) {
        bins icache_cross64_first_corrupt = {1'b1};
      }
    IFED_icache_cross64_first_denied_cp:
      coverpoint (icache_cross64_rvi && icache_cross64_first_denied) iff (!reset) {
        bins icache_cross64_first_denied = {1'b1};
      }
    IFED_icache_cross64_second_corrupt_cp:
      coverpoint (icache_cross64_rvi &&
        !icache_cross64_first_corrupt && !icache_cross64_first_denied &&
        icache_cross64_second_corrupt) iff (!reset) {
        bins icache_cross64_second_corrupt = {1'b1};
      }
    IFED_icache_cross64_second_denied_cp:
      coverpoint (icache_cross64_rvi &&
        !icache_cross64_first_corrupt && !icache_cross64_first_denied &&
        icache_cross64_second_denied) iff (!reset) {
        bins icache_cross64_second_denied = {1'b1};
      }
    IFED_icache_meta_ecc_error_cp:
      coverpoint (icache_meta_ecc_error && backend_can_accept) iff (!reset) {
        bins icache_meta_ecc_error = {1'b1};
    }
    IFED_icache_data_ecc_error_cp:
      coverpoint (icache_data_ecc_error && backend_can_accept) iff (!reset) {
        bins icache_data_ecc_error = {1'b1};
    }
    IFED_uncache_d_corrupt_cp:
      coverpoint (uncache_d_valid && uncache_d_corrupt) iff (!reset) {
        bins uncache_d_corrupt = {1'b1};
      }
    IFED_uncache_d_denied_cp:
      coverpoint (uncache_d_valid && uncache_d_denied) iff (!reset) {
        bins uncache_d_denied = {1'b1};
      }
    IFED_uncache_cross8_first_corrupt_cp:
      coverpoint (uncache_cross8_first_error_sample[2] &&
        uncache_cross8_first_error_sample[1]) iff (!reset) {
        bins uncache_cross8_first_corrupt = {1'b1};
      }
    IFED_uncache_cross8_first_denied_cp:
      coverpoint (uncache_cross8_first_error_sample[2] &&
        uncache_cross8_first_error_sample[0]) iff (!reset) {
        bins uncache_cross8_first_denied = {1'b1};
      }
    IFED_uncache_cross8_second_corrupt_cp:
      coverpoint (uncache_cross8_second_error_sample[2] &&
        uncache_cross8_second_error_sample[1]) iff (!reset) {
        bins uncache_cross8_second_corrupt = {1'b1};
      }
    IFED_uncache_cross8_second_denied_cp:
      coverpoint (uncache_cross8_second_error_sample[2] &&
        uncache_cross8_second_error_sample[0]) iff (!reset) {
        bins uncache_cross8_second_denied = {1'b1};
      }

    IFED_cross_page_exception_delivery_cp:
      coverpoint {cross_page_exception, ifu_exception_type} iff (!reset) {
        bins instruction_page_fault = {4'b1001};
        bins instruction_guest_page_fault = {4'b1010};
        bins instruction_access_fault = {4'b1011};
    }
    IFED_trigger_delivery_cp: coverpoint (cfvec_triggered) iff (!reset) {
      bins trigger_marked = {1'b1};
    }
    IFED_cacheable_trigger_condition_cp:
      coverpoint (trigger_pc_match && ifu_s2_cacheable) iff (!reset) {
        bins cacheable_trigger_condition = {1'b1};
      }
    IFED_illegal_rvc_cp: coverpoint (illegal_rvc_cfvec) iff (!reset) {
      bins illegal_rvc = {1'b1};
    }
    IFED_legal_after_illegal_rvc_cp: coverpoint (illegal_rvc_seen && cfvec_valid != '0 && !any_cfvec_exception) iff (!reset) {
      bins legal_after_illegal_rvc = {1'b1};
    }
    IFED_uncache_cross_page_exception_cp:
      coverpoint uncache_cross_page_exception_delivery iff (!reset) {
      bins uncache_cross_page_exception = {1'b1};
    }
    IFED_uncache_cross_page_condition_cp:
      coverpoint uncache_cross_page_exception_condition iff (!reset) {
        bins uncache_cross_page_condition = {1'b1};
      }
    IFED_uncache_cross_page_ptw_fault_cp: coverpoint uncache_cross_page_fault_kind iff (!reset && uncache_cross_page_fault_pending) {
      bins only_stage1_page_fault = {4'd1};
      bins only_stage1_access_fault = {4'd2};
      bins only_stage2_guest_page_fault = {4'd3};
      bins only_stage2_guest_access_fault = {4'd4};
      bins all_stage_vs_page_fault = {4'd5};
      bins all_stage_vs_access_fault = {4'd6};
      bins all_stage_g_page_fault = {4'd7};
      bins all_stage_g_access_fault = {4'd8};
    }
    IFED_uncache_cross_page_no_stage_ptw_fault_cp:
      coverpoint (uncache_cross_page_no_stage_fault_sample != 2'b00
        ? uncache_cross_page_no_stage_fault_sample
        : uncache_cross_page_no_stage_fault) iff (!reset) {
        bins page_fault = {2'b10};
        bins access_fault = {2'b01};
      }
    IFED_cacheable_cross_page_ptw_fault_cp:
      coverpoint cacheable_cross_page_fault_kind iff (!reset && cacheable_cross_page_fault_pending) {
        bins no_stage_page_fault = {4'd1};
        bins no_stage_access_fault = {4'd2};
        bins only_stage1_page_fault = {4'd3};
        bins only_stage1_access_fault = {4'd4};
        bins only_stage2_guest_page_fault = {4'd5};
        bins only_stage2_guest_access_fault = {4'd6};
        bins all_stage_vs_page_fault = {4'd7};
        bins all_stage_vs_access_fault = {4'd8};
        bins all_stage_g_page_fault = {4'd9};
        bins all_stage_g_access_fault = {4'd10};
      }
  endgroup

  frontend_ifu_exception_delivery_cg cg = new();
endmodule

module frontend_ifu_exception_metadata_funcov (
  input logic clock,
  input logic reset,
  input logic flush,
  input logic accepted_output,
  input logic [35:0] output_valid_lanes,
  input logic [35:0] output_enq_enable,
  input logic [35:0] output_exception_mask,
  input logic [35:0] aligned_second_block,
  input logic [35:0] aligned_cross_block,
  input logic [35:0][49:0] aligned_pc,
  input logic [35:0][31:0] aligned_data,
  input logic [35:0] aligned_rvc,
  input logic [35:0][6:0] output_ftq,
  input logic [35:0][9:0] output_foldpc,
  input logic [35:0][4:0] output_end_offset,
  input logic [35:0] output_rvc,
  input logic [35:0][31:0] output_data,
  input logic [2:0] delivered_exception,
  input logic [1:0][2:0] block_exception,
  input logic [1:0][6:0] block_ftq,
  input logic [1:0][49:0] block_pc,
  input logic [1:0][54:0] block_gpaddr,
  input logic [1:0] block_nonleaf,
  input logic [1:0] block_valid,
  input logic backend_exception,
  input logic satp_flush,
  input logic output_backend_exception,
  input logic output_satp_flush,
  input logic output_cross_page,
  input logic [1:0] half_valid,
  input logic [1:0][49:0] half_pc,
  input logic [1:0][15:0] half_data,
  input logic uncache_cross_page_fault,
  input logic uncache_first_page_ordered,
  input logic uncache_first_page_tl_fault,
  input logic uncache_tl_fault_ordered,
  input logic uncache_request_valid,
  input logic uncache_request_owner_valid,
  input logic [56:0] uncache_request_owner,
  input logic uncache_a_valid,
  input logic uncache_a_owner_valid,
  input logic [56:0] uncache_a_owner,
  input logic backend_redirect_valid,
  input logic backend_redirect_flushes_rvi,
  input logic [6:0] backend_redirect_ftq,
  input logic [4:0] backend_redirect_end_offset,
  input logic ifu_backend_redirect,
  input logic ibuffer_flush,
  input logic ibuffer_empty,
  input logic ifu_saved_half,
  input logic [65:0] ifu_saved_half_payload,
  input logic ifu_pipeline_empty,
  input logic gpa_write,
  input logic [5:0] gpa_ftq_value,
  input logic [55:0] gpa_data,
  input logic gpa_nonleaf,
  input logic ibuffer_exception_slot_busy,
  input logic [7:0] ibuffer_bypass_exception,
  input logic [7:0] ibuffer_dequeue_exception,
  input logic [2:0] ibuffer_output_count,
  input logic decode_ready,
  input logic [7:0] backend_valid,
  input logic [7:0][6:0] backend_ftq,
  input logic [7:0][9:0] backend_foldpc,
  input logic [7:0][4:0] backend_end_offset,
  input logic [7:0] backend_rvc,
  input logic [7:0][31:0] backend_data,
  input logic [7:0][7:0] backend_exception_metadata,
  input logic backend_pc_write,
  input logic [6:0] backend_pc_write_ftq,
  input logic [49:0] backend_pc_write_start
);

  typedef struct packed {
    logic [6:0] ftq;
    logic [9:0] foldpc;
    logic [4:0] end_offset;
    logic rvc;
    logic [31:0] instruction;
  } lane_t;

  typedef struct packed {
    lane_t lane;
    logic [7:0] metadata;
    logic [4:0] cases;
    logic [5:0] uncache_page_fault_cases;
    logic [3:0] first_page_tl_fault_cases;
    logic [49:0] original_half_pc;
  } fault_witness_t;

  fault_witness_t queued_fault, output_faults[8];
  fault_witness_t decoded_first_page_tl_fault, accepted_first_page_tl_fault;
  typedef enum logic [1:0] {NO_ACCEPTED_FAULT, WAIT_BACKEND_REDIRECT, WAIT_IBUFFER_FLUSH,
    CHECK_IFU_HALF_CLEARED} first_page_fault_phase_e;
  first_page_fault_phase_e first_page_fault_phase;
  logic first_page_fault_ifu_redirect_ahead;
  logic [4:0] decoded_metadata_cases;
  logic [5:0] decoded_uncache_page_fault_cases;
  logic [3:0] decoded_first_page_tl_fault_cases;
  logic decoded_leaf_gpf;
  logic decode_mismatch;
  int unsigned backend_metadata_mismatch_count;
  lane_t first_lane, exception_lane;
  logic [5:0] selected_lane;
  logic backend_pc_write_pending;
  logic [6:0] pending_backend_pc_ftq;
  logic [49:0] pending_backend_pc_start;
  logic [63:0] backend_pc_valid;
  logic [50:0] backend_pc_entries[64];

  function automatic logic [9:0] fold_pc(input logic [49:0] pc);
    return pc[9:0] ^ pc[19:10] ^ pc[29:20] ^ pc[39:30] ^ {1'b0, pc[48:40]};
  endfunction

  function automatic logic backend_fault_pc_matches(input lane_t lane, input logic [49:0] expected_pc);
    logic [5:0] slot;
    logic [50:0] entry;
    slot = lane.ftq[5:0];
    entry = backend_pc_entries[slot];
    return backend_pc_valid[slot] && entry[50] == lane.ftq[6] &&
      entry[49:0] + {45'b0, lane.end_offset} - (lane.rvc ? 50'd0 : 50'd1) == expected_pc &&
      (backend_pc_write_pending === 1'b0 ||
       (backend_pc_write_pending === 1'b1 &&
        (pending_backend_pc_ftq[5:0] != slot ||
         {pending_backend_pc_ftq, pending_backend_pc_start} == {lane.ftq, entry[49:0]})));
  endfunction

  function automatic logic independent_uncache_request(
      input logic active, input logic owner_valid, input logic [56:0] owner,
      input fault_witness_t witness);
    return active === 1'b0 || (active === 1'b1 && owner_valid === 1'b1 && !$isunknown(owner) &&
      owner != {witness.original_half_pc, witness.lane.ftq} &&
      owner != {witness.original_half_pc + 50'd1, witness.lane.ftq + 7'd1});
  endfunction

  // Keep the no-retry evidence with the actual exception slot through decode backpressure.
  function automatic fault_witness_t filter_first_page_tl_fault(input fault_witness_t witness);
    if ((|witness.first_page_tl_fault_cases) &&
        (!independent_uncache_request(uncache_request_valid, uncache_request_owner_valid,
                                      uncache_request_owner, witness) ||
         !independent_uncache_request(uncache_a_valid, uncache_a_owner_valid, uncache_a_owner, witness)))
      witness.first_page_tl_fault_cases = '0;
    return witness;
  endfunction

  // CtrlBlock registers the Frontend write before updating its PC memory.
  always_ff @(posedge clock) begin
    if (reset) begin
      backend_pc_write_pending <= 1'b0;
      backend_pc_valid <= '0;
    end else begin
      backend_pc_write_pending <= backend_pc_write;
      if (backend_pc_write) begin
        pending_backend_pc_ftq <= backend_pc_write_ftq;
        pending_backend_pc_start <= backend_pc_write_start;
      end
      if (backend_pc_write_pending === 1'b1 && !$isunknown(pending_backend_pc_ftq[5:0])) begin
        backend_pc_valid[pending_backend_pc_ftq[5:0]] <=
          !$isunknown({pending_backend_pc_ftq[6], pending_backend_pc_start});
        backend_pc_entries[pending_backend_pc_ftq[5:0]] <= {pending_backend_pc_ftq[6], pending_backend_pc_start};
      end else if (backend_pc_write_pending !== 1'b0) begin
        backend_pc_valid <= '0;
      end
    end
  end

  wire accepted_lanes = accepted_output && !flush &&
    !$isunknown({output_valid_lanes, output_enq_enable}) && (|output_enq_enable) &&
    (output_enq_enable & ~output_valid_lanes) == '0;
  wire fault_in_second = block_exception[0] == 3'd0;
  wire fault_type_matches = (delivered_exception inside {3'd1, 3'd2, 3'd3, 3'd5}) &&
    block_exception[fault_in_second] == delivered_exception;

  always_comb begin
    lane_t output_lane;
    first_lane = '0;
    exception_lane = '0;
    selected_lane = '0;
    for (int lane = 35; lane >= 0; lane--) begin
      output_lane = {output_ftq[lane], output_foldpc[lane], output_end_offset[lane],
        output_rvc[lane], output_data[lane]};
      if (output_enq_enable[lane]) first_lane = output_lane;
      if (output_exception_mask[lane]) begin
        exception_lane = output_lane;
        selected_lane = 6'(lane);
      end
    end
  end

  wire accepted_exception_lane = accepted_lanes &&
    !$isunknown({output_exception_mask, exception_lane}) && $onehot(output_exception_mask) &&
    (output_exception_mask & output_enq_enable) == output_exception_mask;
  wire fault_lane_owned = accepted_exception_lane && fault_type_matches && block_valid[fault_in_second] &&
    (aligned_second_block[selected_lane] || aligned_cross_block[selected_lane]) == fault_in_second &&
    exception_lane.ftq == block_ftq[fault_in_second] &&
    exception_lane.foldpc == fold_pc(aligned_pc[selected_lane]);
  wire wrote_owned_gpf = fault_lane_owned && delivered_exception == 3'd2 && gpa_write &&
    gpa_ftq_value == block_ftq[fault_in_second][5:0] &&
    gpa_data == {block_gpaddr[fault_in_second], 1'b0} &&
    gpa_nonleaf == block_nonleaf[fault_in_second];
  wire preserved_backend_exception = fault_lane_owned && !fault_in_second &&
    backend_exception && output_backend_exception && (delivered_exception inside {3'd1, 3'd2, 3'd3});
  wire preserved_satp_flush = satp_flush && output_satp_flush &&
    (fault_lane_owned || (accepted_lanes && delivered_exception == 3'd0 && block_valid[0] &&
      block_exception[0] == 3'd0 && output_exception_mask == '0 &&
      first_lane.ftq == block_ftq[0] && !$isunknown(first_lane)));
  wire [49:0] selected_half_pc = half_pc[fault_in_second];
  wire adjacent_page_fault = fault_lane_owned && output_cross_page && half_valid[fault_in_second] &&
    (&selected_half_pc[10:0]) && block_pc[fault_in_second] == selected_half_pc + 50'd1 &&
    (!fault_in_second || (block_valid[0] && selected_half_pc >= block_pc[0] &&
      selected_half_pc - block_pc[0] < 50'd32 && block_ftq[1] == block_ftq[0] + 7'd1)) &&
    !aligned_second_block[selected_lane] && aligned_cross_block[selected_lane] == fault_in_second &&
    aligned_pc[selected_lane] == selected_half_pc && !aligned_rvc[selected_lane] &&
    !exception_lane.rvc && exception_lane.end_offset == 5'd0 &&
    aligned_data[selected_lane] == exception_lane.instruction &&
    exception_lane.instruction[15:0] == half_data[fault_in_second] &&
    half_data[fault_in_second][1:0] == 2'b11;
  wire [4:0] accepted_metadata_cases = {preserved_backend_exception === 1'b1,
    preserved_satp_flush === 1'b1, adjacent_page_fault === 1'b1, wrote_owned_gpf === 1'b1,
    (wrote_owned_gpf && gpa_nonleaf) === 1'b1};
  wire [2:0] page_fault_kind = {
    delivered_exception == 3'd3, delivered_exception == 3'd2, delivered_exception == 3'd1};
  wire uncache_page_fault_owned = adjacent_page_fault && !fault_in_second && uncache_cross_page_fault;
  wire [5:0] accepted_uncache_page_fault_cases = uncache_page_fault_owned === 1'b1 ?
    {uncache_first_page_ordered === 1'b1 ? page_fault_kind : 3'b0,
     uncache_first_page_ordered === 1'b0 ? page_fault_kind : 3'b0} : 6'b0;
  wire owned_first_page_tl_fault = accepted_exception_lane && uncache_first_page_tl_fault &&
    output_enq_enable == output_exception_mask && block_valid[0] && block_exception[0] == 3'd0 &&
    (&block_pc[0][10:0]) && exception_lane.ftq == block_ftq[0] &&
    exception_lane.foldpc == fold_pc(block_pc[0]) && exception_lane.end_offset == 5'd1 &&
    !exception_lane.rvc && (&exception_lane.instruction[1:0]) && !output_cross_page &&
    delivered_exception inside {3'd3, 3'd5};
  wire [1:0] tl_page_fault_kind = {delivered_exception == 3'd5, delivered_exception == 3'd3};
  wire [3:0] accepted_first_page_tl_fault_cases = owned_first_page_tl_fault === 1'b1 ?
    {uncache_tl_fault_ordered === 1'b1 ? tl_page_fault_kind : 2'b0,
     uncache_tl_fault_ordered === 1'b0 ? tl_page_fault_kind : 2'b0} : 4'b0;
  // Completed observations accumulate per instance across DUT resets.
  logic [4:0] sampled_metadata_cases = '0;
  always @(posedge clock) begin
    if (!reset) sampled_metadata_cases <= sampled_metadata_cases | accepted_metadata_cases;
  end

  // Follow the exception slot and the registered output lanes independently of FTQ reuse.
  wire [7:0] expected_backend_metadata = {output_backend_exception, output_satp_flush, output_cross_page,
    delivered_exception == 3'd2, delivered_exception == 3'd5, delivered_exception == 3'd1,
    1'b0, delivered_exception == 3'd3};
  wire fault_witness_valid = ((fault_lane_owned && |accepted_metadata_cases) ||
    |accepted_first_page_tl_fault_cases) &&
    !$isunknown(expected_backend_metadata);
  wire fault_witness_t input_fault = {exception_lane, expected_backend_metadata, accepted_metadata_cases,
    accepted_uncache_page_fault_cases, accepted_first_page_tl_fault_cases,
    owned_first_page_tl_fault === 1'b1 ? block_pc[0] : selected_half_pc};
  // While decode stalls, new dequeue lanes append after the resident output lanes.
  wire [7:0] exception_to_output = decode_ready ? ibuffer_dequeue_exception :
    ibuffer_dequeue_exception << ibuffer_output_count;
  always_comb begin
    lane_t lane;
    fault_witness_t witness;
    decoded_metadata_cases = '0;
    decoded_uncache_page_fault_cases = '0;
    decoded_first_page_tl_fault_cases = '0;
    decoded_first_page_tl_fault = '0;
    decoded_leaf_gpf = 1'b0;
    decode_mismatch = 1'b0;
    for (int idx = 0; idx < 8; idx++) begin
      lane = {backend_ftq[idx], backend_foldpc[idx], backend_end_offset[idx], backend_rvc[idx], backend_data[idx]};
      witness = filter_first_page_tl_fault(output_faults[idx]);
      if (decode_ready && backend_valid[idx] && (|witness.cases || |witness.first_page_tl_fault_cases)) begin
        if ({lane, backend_exception_metadata[idx]} === {witness.lane, witness.metadata}) begin
          decoded_metadata_cases |= witness.cases;
          if (backend_fault_pc_matches(lane, witness.original_half_pc)) begin
            decoded_uncache_page_fault_cases |= witness.uncache_page_fault_cases;
            if (decoded_first_page_tl_fault_cases == '0 && |witness.first_page_tl_fault_cases)
              decoded_first_page_tl_fault = witness;
            decoded_first_page_tl_fault_cases |= witness.first_page_tl_fault_cases;
          end
          decoded_leaf_gpf |= witness.cases[1] && !witness.cases[0];
        end else decode_mismatch = 1'b1;
      end
    end
  end

  wire fault_witness_t filtered_accepted_fault = filter_first_page_tl_fault(accepted_first_page_tl_fault);
  wire oldest_accepted_fault_valid = first_page_fault_phase != NO_ACCEPTED_FAULT;
  wire oldest_accepted_fault_has_no_retry = |filtered_accepted_fault.first_page_tl_fault_cases;
  wire matching_first_page_fault_redirect = backend_redirect_valid === 1'b1 &&
    backend_redirect_flushes_rvi === 1'b1 &&
    backend_redirect_ftq == accepted_first_page_tl_fault.lane.ftq &&
    backend_redirect_end_offset == accepted_first_page_tl_fault.lane.end_offset;
  wire first_page_fault_ibuffer_flushed = first_page_fault_phase == WAIT_IBUFFER_FLUSH &&
    ibuffer_flush === 1'b1 && backend_redirect_valid === 1'b0;
  wire first_page_fault_ifu_cleared = ifu_saved_half === 1'b0 && ifu_saved_half_payload === 66'b0 &&
    ifu_pipeline_empty === 1'b1;
  wire first_page_fault_buffers_cleared = first_page_fault_phase == CHECK_IFU_HALF_CLEARED &&
    flush === 1'b0 && ibuffer_empty === 1'b1 &&
    ibuffer_exception_slot_busy === 1'b0 && backend_valid === '0 &&
    (first_page_fault_ifu_redirect_ahead || first_page_fault_ifu_cleared);
  wire [3:0] flushed_first_page_tl_fault_cases = first_page_fault_buffers_cleared ?
    filtered_accepted_fault.first_page_tl_fault_cases : 4'b0;

  // An accepted exception can wait in the backend while speculative fetch continues.
  // A different backend redirect can reuse the same PC and FTQ pointer.
  always_ff @(posedge clock) begin
    if (reset || (oldest_accepted_fault_valid && !oldest_accepted_fault_has_no_retry)) begin
      first_page_fault_phase <= NO_ACCEPTED_FAULT;
    end else begin
      case (first_page_fault_phase)
        NO_ACCEPTED_FAULT: if (flush === 1'b0 && |decoded_first_page_tl_fault_cases) begin
          accepted_first_page_tl_fault <= decoded_first_page_tl_fault;
          first_page_fault_phase <= WAIT_BACKEND_REDIRECT;
        end
        WAIT_BACKEND_REDIRECT: if (flush !== 1'b0) begin
          first_page_fault_phase <= matching_first_page_fault_redirect === 1'b1 ?
            WAIT_IBUFFER_FLUSH : NO_ACCEPTED_FAULT;
          first_page_fault_ifu_redirect_ahead <= ifu_backend_redirect === 1'b1;
        end
        // With the FTQ bypass, the IFU cleared on the prior edge and may already be refilling.
        WAIT_IBUFFER_FLUSH: first_page_fault_phase <= first_page_fault_ibuffer_flushed &&
          (first_page_fault_ifu_redirect_ahead ? first_page_fault_ifu_cleared : ifu_backend_redirect === 1'b1) ?
          CHECK_IFU_HALF_CLEARED : NO_ACCEPTED_FAULT;
        CHECK_IFU_HALF_CLEARED: first_page_fault_phase <= NO_ACCEPTED_FAULT;
        default: first_page_fault_phase <= NO_ACCEPTED_FAULT;
      endcase
    end
  end

  always_ff @(posedge clock) begin
    if (reset) backend_metadata_mismatch_count <= '0;
    else if (!flush && decode_mismatch)
      backend_metadata_mismatch_count <= backend_metadata_mismatch_count + 1'b1;
    if (reset || flush) begin
      queued_fault <= '0;
      for (int idx = 0; idx < 8; idx++) output_faults[idx] <= '0;
    end else begin
      if (fault_witness_valid && !ibuffer_exception_slot_busy && !(|ibuffer_bypass_exception))
        queued_fault <= filter_first_page_tl_fault(input_fault);
      else if (|ibuffer_dequeue_exception)
        queued_fault <= '0;
      else
        queued_fault <= filter_first_page_tl_fault(queued_fault);
      for (int idx = 0; idx < 8; idx++)
        if (fault_witness_valid && ibuffer_bypass_exception[idx])
          output_faults[idx] <= filter_first_page_tl_fault(input_fault);
        else if (exception_to_output[idx])
          output_faults[idx] <= filter_first_page_tl_fault(queued_fault);
        else if (decode_ready)
          output_faults[idx] <= '0;
        else
          output_faults[idx] <= filter_first_page_tl_fault(output_faults[idx]);
    end
  end

  covergroup frontend_ifu_exception_metadata_cg @(posedge clock);
    option.per_instance = 1;

    backend_exception_cp: coverpoint preserved_backend_exception iff (!reset) {
      bins accepted_ifu_fault_preserves_backend_exception_flag = {1'b1};
    }
    satp_flush_cp: coverpoint (delivered_exception != 3'd0)
      iff (!reset && preserved_satp_flush) {
        bins satp_flush_survives_normal_instruction_delivery = {1'b0};
        bins satp_flush_survives_faulting_instruction_delivery = {1'b1};
      }
    owned_gpf_cp: coverpoint fault_in_second iff (!reset && wrote_owned_gpf) {
      bins first_block_gpf_writes_matching_ftq_and_gpa = {1'b0};
      bins second_block_gpf_writes_matching_ftq_and_gpa = {1'b1};
    }
    gpf_nonleaf_cp: coverpoint (wrote_owned_gpf && gpa_nonleaf) iff (!reset) {
      bins nonleaf_gpf_propagates_pte_flag_with_same_gpa_write = {1'b1};
    }
    cross_page_cp: coverpoint fault_in_second iff (!reset && adjacent_page_fault) {
      bins first_block_fault_preserves_preceding_saved_rvi_context = {1'b0};
      bins second_block_fault_preserves_first_block_low_half = {1'b1};
    }
    backend_fault_flags_cp: coverpoint decoded_metadata_cases[4] iff (!reset && !flush) {
      bins backend_accepts_owned_backend_exception = {1'b1};
    }
    backend_satp_fault_cp: coverpoint decoded_metadata_cases[3] iff (!reset && !flush) {
      bins backend_accepts_owned_satp_first_fetch_fault = {1'b1};
    }
    backend_cross_page_fault_cp: coverpoint decoded_metadata_cases[2] iff (!reset && !flush) {
      bins backend_accepts_owned_cross_page_fault = {1'b1};
    }
    backend_uncache_cross_page_fault_cp: coverpoint decoded_uncache_page_fault_cases iff (!reset && !flush) {
      wildcard bins backend_accepts_nc_rvi_start_with_second_page_pf = {6'b?????1};
      wildcard bins backend_accepts_nc_rvi_start_with_second_page_gpf = {6'b????1?};
      wildcard bins backend_accepts_nc_rvi_start_with_second_page_iaf = {6'b???1??};
      wildcard bins backend_accepts_ordered_rvi_start_with_second_page_pf = {6'b??1???};
      wildcard bins backend_accepts_ordered_rvi_start_with_second_page_gpf = {6'b?1????};
      wildcard bins backend_accepts_ordered_rvi_start_with_second_page_iaf = {6'b1?????};
    }
    backend_first_page_tl_fault_cp: coverpoint decoded_first_page_tl_fault_cases iff (!reset && !flush) {
      wildcard bins backend_accepts_nc_page_tail_rvi_denied_as_iaf = {4'b???1};
      wildcard bins backend_accepts_nc_page_tail_rvi_corrupt_as_hwe = {4'b??1?};
      wildcard bins backend_accepts_ordered_page_tail_rvi_denied_as_iaf = {4'b?1??};
      wildcard bins backend_accepts_ordered_page_tail_rvi_corrupt_as_hwe = {4'b1???};
    }
    first_page_tl_fault_flush_cp: coverpoint flushed_first_page_tl_fault_cases iff (!reset) {
      bins nc_page_tail_iaf_flushes_without_refetch = {4'b0001};
      bins nc_page_tail_hwe_flushes_without_refetch = {4'b0010};
      bins ordered_page_tail_iaf_flushes_without_refetch = {4'b0100};
      bins ordered_page_tail_hwe_flushes_without_refetch = {4'b1000};
    }
    backend_leaf_guest_page_fault_cp: coverpoint decoded_leaf_gpf iff (!reset && !flush) {
      bins backend_accepts_leaf_guest_page_fault_with_owned_gpa = {1'b1};
    }
    backend_nonleaf_guest_page_fault_cp: coverpoint decoded_metadata_cases[0] iff (!reset && !flush) {
      bins backend_accepts_nonleaf_guest_page_fault_with_owned_gpa = {1'b1};
    }
    metadata_components_cp: coverpoint (&(sampled_metadata_cases | accepted_metadata_cases))
      iff (!reset && |accepted_metadata_cases) {
      bins all_five_exception_metadata_components_delivered = {1'b1};
    }
  endgroup

  frontend_ifu_exception_metadata_cg metadata_cov = new;
endmodule
