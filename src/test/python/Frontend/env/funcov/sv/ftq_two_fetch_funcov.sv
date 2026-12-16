module frontend_ftq_two_fetch_funcov (
  input logic clock,
  input logic reset,
  input logic ftq_valid,
  input logic ftq_ready,
  input logic req_second_valid,
  input logic [6:0] fetch_ptr,
  input logic [6:0] next_fetch_ptr,
  input logic [6:0] pnr_ptr,
  input logic [6:0] bpu_ptr,
  input logic ftq_redirect,
  input logic [49:0] first_pc,
  input logic [49:0] second_pc,
  input logic [4:0] first_end,
  input logic [4:0] second_end,
  input logic [1:0] fetch_taken,
  input logic ftq_req0_exception,
  input logic backend_exception,
  input logic satp_flush,
  input logic [6:0] backend_exception_ptr,
  input logic bpu_s2_flush,
  input logic [6:0] bpu_s2_ptr,
  input logic bpu_s3_flush,
  input logic [6:0] bpu_s3_ptr,
  input logic bpu_s3_prediction_writes,
  input logic [55:0] bpu_prediction,
  input logic backend_redirect,
  input logic [49:0] backend_redirect_half_pc,
  input logic main_s0_fire,
  input logic main_s0_bpu_flush,
  input logic main_real_two,
  input logic data_read_fire,
  input logic data_read_second,
  input logic waylookup_valid,
  input logic second_waylookup_valid,
  input logic [3:0][7:0] data_banks,
  input logic [3:0][3:0] waymasks,
  input logic [3:0][7:0] vsets,
  input logic [1:0] way_mmio,
  input logic [1:0] way_itlb_exception,
  input logic way_empty,
  input logic way_write_fire,
  input logic way_write_pair,
  input logic [5:0] way_write_ptr,
  input logic way_read_fire,
  input logic [5:0] way_read_ptr,
  input logic way_flush,
  input logic way_tail_flush,
  input logic main_s1_valid,
  input logic main_s1_flush,
  input logic main_s1_flagged,
  input logic [1:0][6:0] main_s1_tags,
  input logic [1:0][49:0] main_s1_pcs,
  input logic [1:0][4:0] main_s1_ends,
  input logic [1:0] main_s1_taken,
  input logic main_s1_dual,
  input logic [3:0] main_missing_lines,
  input logic [3:0] main_sram_hits,
  input logic [3:0] main_raw_refill,
  input logic [3:0] main_registered_refill,
  input logic main_miss_sent,
  input logic main_miss_accept,
  input logic [49:0] main_miss_line,
  input logic main_clean_refill,
  input logic [49:0] main_refill_line,
  input logic [511:0] main_refill_data,
  input logic [1:0][511:0] main_sram_data,
  input logic [3:0][7:0] main_s1_vsets,
  input logic [3:0] ifu_s1_ecc,
  input logic [3:0][41:0] main_s0_lines,
  input logic [3:0] main_s0_line_valid,
  input logic [3:0][41:0] main_s1_lines,
  input logic [15:0] icache_pending_after_bus,
  input logic [15:0][41:0] icache_lines_after_bus,
  input logic icache_d_last,
  input logic [3:0] icache_d_source,
  input logic ifu_fire,
  input logic main_response_valid,
  input logic [1:0][5:0] ifu_block_size,
  input logic [1:0] ifu_block_taken,
  input logic [1:0][511:0] ifu_block_data,
  input logic [31:0] ifu_maybe_rvc,
  input logic ifu_backend_flush,
  input logic ifu_s1_accept,
  input logic ifu_s1_flush,
  input logic ifu_s2_valid,
  input logic ifu_s2_flush,
  input logic ifu_dual,
  input logic [1:0][6:0] ifu_tags,
  input logic [49:0] ifu_first_pc,
  input logic [49:0] ifu_second_pc,
  input logic ibuffer_valid,
  input logic ibuffer_ready,
  input logic ibuffer_flush,
  input logic [35:0] ibuffer_lanes,
  input logic [35:0][6:0] ibuffer_tags,
  input logic [3:0][49:0] ibuffer_first_four_pc,
  input logic [35:0][9:0] ibuffer_foldpc,
  input logic [35:0][4:0] ibuffer_offset,
  input logic [35:0] ibuffer_rvc,
  input logic [35:0][31:0] ibuffer_instructions,
  input logic [35:0] ibuffer_verified_lanes,
  input logic ibuffer_verified_dual_delivery,
  input logic [1:0][6:0] ifu_s1_tags,
  input logic ifu_s1_dual,
  input logic [1:0][6:0] ifu_s2_tags,
  input logic [1:0][49:0] ifu_s2_pcs,
  input logic ifu_s2_dual,
  input logic [7:0] backend_valid,
  input logic dual_output_fire,
  input logic dual_output_release,
  input logic [7:0] backend_delivered,
  input logic [7:0][54:0] backend_instructions
);

  typedef struct packed {
    logic [1:0] valid;
    logic [1:0][6:0] tags;
    logic [1:0][49:0] pcs;
  } ifu_window_t;

  // IBuffer has 48 queue slots and up to 8 registered decode entries.
  localparam int REUSED_TAG_QUEUE_SIZE = 64;
  typedef struct packed {
    logic [6:0] ftq;
    logic [49:0] pc;
    logic [4:0] end_position;
    logic taken;
  } fetch_candidate_t;

  logic stalled_pair;
  fetch_candidate_t [1:0] stalled_candidates;
  logic s3_replay_pending;
  fetch_candidate_t s3_replay_candidate;
  logic s3_replay_accepted;
  logic [1:0] accepted_steps;
  fetch_candidate_t [1:0] accepted_candidates;
  logic [5:0] accepted_way_ptr;
  logic accepted_eligible_dual;
  logic accepted_main_fallback;
  logic [6:0] accepted_bpu_distance;
  logic accepted_dual_metadata;
  logic [3:0] accepted_single_causes;
  logic accepted_live_pair;
  logic [1:0] accepted_fault_owner;
  logic [3:0] accepted_fallback_causes;
  logic [1:0] accepted_mmio_owners;
  logic [1:0] accepted_itlb_owners;
  logic followup_pending;
  fetch_candidate_t followup_candidate;
  typedef enum logic [2:0] {OTHER_SINGLE, PNR_BLOCKED, PAGE_BLOCKED, SIZE_BLOCKED,
    MAINPIPE_FALLBACK, DUAL_WRAP} followup_t;
  followup_t followup_kind, accepted_followup_kind;
  logic followup_accepted;
  logic [3:0] accepted_required_lines;
  logic [3:0][49:0] accepted_line_keys;
  logic [1:0] first_only_uncache_owners;
  logic first_only_second_itlb;
  fetch_candidate_t first_only_candidate;
  logic main_pair_active;
  fetch_candidate_t [1:0] main_pair_candidates;
  logic [3:0] pair_missing_lines;
  logic [3:0] pair_required_lines;
  logic [3:0] preceding_raw_refill;
  logic [511:0] preceding_refill_data;
  logic [1:0][511:0] pair_data;
  logic [3:0][49:0] pair_lines;
  logic [3:0] pair_requested_lines;
  logic [3:0] matched_refill_lines, issued_missing_lines;
  logic [1:0][511:0] current_pair_data;
  logic pair_response_matches;
  logic pair_had_invalid_response;
  int unsigned invalid_dual_response_count;
  logic [3:0] observed_registered_lines;
  logic completed_pair_pending;
  logic completed_pair_direct_hit;
  logic [3:0] completed_pair_missing;
  logic [3:0] completed_pair_required;
  logic completed_pair_all_misses_requested;
  logic data_bank_conflict;
  logic first_owner_enqueued;
  logic second_owner_enqueued;
  logic recovery_pending;
  logic recovery_observing;
  logic recovery_ifu_flushed;
  logic recovery_ibuffer_flushed;
  logic target_owner_valid;
  logic [49:0] target_pc;
  logic [6:0] target_owner;
  logic target_first_ibuffer_lane;
  logic [54:0] ibuffer_first_instruction;
  logic [54:0] target_first_instruction;
  logic target_enqueued;
  logic [127:0] redirect_old_tags;
  ifu_window_t refetched_s1;
  ifu_window_t refetched_s2;
  logic [1:0] refetched_s2_owners;
  logic [35:0] ibuffer_reused_lanes;
  logic [54:0] reused_tag_queue [REUSED_TAG_QUEUE_SIZE];
  logic [5:0] reused_tag_head;
  logic [5:0] reused_tag_tail;
  int unsigned reused_tag_count;
  int unsigned reused_tag_enqueued;
  int unsigned reused_tag_delivered;
  logic refetched_enqueue_verified;
  logic unverified_ibuffer_lanes;
  logic unverified_backend_lanes;
  logic [15:0] canceled_dual_sources;
  logic [15:0] inflight_dual_sources;
  logic accepted_recovery;
  logic late_dual_d_retired;
  int unsigned wrong_first_ibuffer_delivery_count;
  int unsigned wrong_first_backend_delivery_count;
  int unsigned unverified_post_flush_ibuffer_count;
  int unsigned unverified_post_flush_backend_count;
  logic way_empty_write_pending;
  logic [5:0] expected_way_write_ptr;
  int unsigned way_empty_write_count;
  int unsigned way_empty_write_pointer_mismatch_count;
  int unsigned way_refill_owner_mismatch_count;

  logic last_fetch_ptr_valid;
  logic [6:0] last_fetch_ptr;
  logic [1:0] expected_ptr_step;
  logic bpu_pending_dual;
  logic [6:0] bpu_pending_ptr;
  logic mainpipe_pending_valid;
  logic [1:0][6:0] mainpipe_pending_tags;
  logic [3:0] initial_misses, raw_seen, raw_previous, registered_seen, refill_verified;
  logic previous_main_dual;
  logic [1:0][6:0] previous_main_tags;
  logic [1:0][6:0] expected_backend_tags;
  logic [6:0] backend_window_left;
  logic previous_backend_redirect;
  logic backend_two_owners;
  logic backend_width_mix;
  logic backend_rvc_owner_boundary;
  logic backend_seen_rvc;
  logic backend_seen_rvi;

  function automatic logic ptr_at_or_after(input logic [6:0] lhs,
                                                   input logic [6:0] rhs);
    logic [6:0] delta;
    begin
      delta = lhs - rhs;
      return delta <= 7'd64;
    end
  endfunction

  wire ftq_fire = ftq_valid && ftq_ready;
  wire accepted_s0 = ftq_fire && main_s0_fire && data_read_fire && way_read_fire &&
    data_read_second == main_real_two && !ftq_redirect && !backend_redirect && !main_s0_bpu_flush;
  wire fallback = accepted_s0 && req_second_valid && !main_real_two;
  wire waylookup_fallback = main_s0_fire && req_second_valid && !main_real_two;
  wire observed_fallback_cause = !second_waylookup_valid || data_bank_conflict ||
    (|way_mmio) || (|way_itlb_exception);
  wire second_itlb_candidate = waylookup_fallback && second_waylookup_valid && way_itlb_exception == 2'b10;
  wire uncache_fallback = waylookup_fallback && second_waylookup_valid && (|way_mmio);
  wire [5:0] first_size = {1'b0, first_end} + 6'd1 - {2'b0, first_pc[3:0]};
  wire [5:0] second_size = {1'b0, second_end} + 6'd1 - {2'b0, second_pc[3:0]};
  wire [6:0] total_size = {1'b0, first_size} + {1'b0, second_size};
  wire [6:0] bpu_distance = bpu_ptr - fetch_ptr;
  wire backend_exception_candidate = backend_exception &&
    (backend_exception_ptr == fetch_ptr || backend_exception_ptr == next_fetch_ptr);
  wire [6:0] previous_fetch_delta = fetch_ptr - last_fetch_ptr;
  wire step_one = last_fetch_ptr_valid &&
    expected_ptr_step == 2'd1 && previous_fetch_delta == 7'd1;
  wire step_two = last_fetch_ptr_valid &&
    expected_ptr_step == 2'd2 && previous_fetch_delta == 7'd2;
  wire wrap_step_two = step_two &&
    (fetch_ptr[6] != last_fetch_ptr[6] || fetch_ptr[5:0] < last_fetch_ptr[5:0]);
  wire bpu_drop_before_issue = bpu_pending_dual && bpu_s3_flush &&
    !main_s0_fire && ptr_at_or_after(bpu_pending_ptr, bpu_s3_ptr);
  wire waylookup_dual = main_s0_fire && req_second_valid && main_real_two;
  wire waylookup_vsets_equal =
    vsets[0] == vsets[1] &&
    vsets[0] == vsets[2] &&
    vsets[0] == vsets[3];
  wire waylookup_insufficient_meta = waylookup_fallback && !second_waylookup_valid;
  wire waylookup_mmio = waylookup_fallback && second_waylookup_valid &&
    waylookup_vsets_equal && (|way_mmio);
  wire waylookup_itlb = waylookup_fallback && second_waylookup_valid &&
    waylookup_vsets_equal && !(|way_mmio) && (|way_itlb_exception);

  wire dual_delivery_window = ifu_s2_valid && ifu_s2_dual && ibuffer_valid &&
    !backend_redirect && !bpu_s3_flush && !main_s1_flush && !ifu_s2_flush;
  wire dual_fire = dual_delivery_window && ibuffer_ready && dual_output_fire;

  // A cfVec batch can follow its two IFU owners many cycles later.
  always_comb begin
    logic [6:0] first_tag, second_tag, previous_tag, lane_tag;
    logic first_seen, second_seen, extra_owner, previous_rvc;
    first_seen = 1'b0;
    second_seen = 1'b0;
    extra_owner = 1'b0;
    first_tag = '0;
    second_tag = '0;
    previous_tag = '0;
    previous_rvc = 1'b0;
    backend_rvc_owner_boundary = 1'b0;
    backend_seen_rvc = 1'b0;
    backend_seen_rvi = 1'b0;
    for (int lane = 0; lane < 8; ++lane) begin
      lane_tag = backend_instructions[lane][54:48];
      if (backend_valid[lane]) begin
        backend_rvc_owner_boundary |= first_seen && previous_rvc && previous_tag != lane_tag;
        if (!first_seen) begin
          first_tag = lane_tag;
          first_seen = 1'b1;
        end else if (lane_tag != first_tag) begin
          if (second_seen) extra_owner |= lane_tag != second_tag;
          else begin
            second_tag = lane_tag;
            second_seen = 1'b1;
          end
        end
        previous_tag = lane_tag;
        previous_rvc = backend_instructions[lane][32];
        backend_seen_rvc |= previous_rvc;
        backend_seen_rvi |= !previous_rvc;
      end
    end
    backend_width_mix = backend_seen_rvc && backend_seen_rvi;
    backend_two_owners = !backend_redirect && !previous_backend_redirect && second_seen &&
      !extra_owner && !$isunknown({first_tag, second_tag}) &&
      (dual_fire ? {second_tag, first_tag} == ifu_s2_tags :
       backend_window_left == 0 || {second_tag, first_tag} == expected_backend_tags);
  end

  always_ff @(posedge clock) begin
    previous_backend_redirect <= !reset && backend_redirect;
    if (reset || backend_redirect || ibuffer_flush || backend_two_owners)
      backend_window_left <= '0;
    else if (dual_fire) begin
      expected_backend_tags <= ifu_s2_tags;
      backend_window_left <= 7'd64;
    end else if (backend_window_left != 0)
      backend_window_left <= backend_window_left - 1'b1;
  end
  wire accepted_bpu_long_runahead = accepted_bpu_distance > 7'd3;
  wire live_pair = bpu_distance inside {[7'd2:7'd64]} && next_fetch_ptr == fetch_ptr + 7'd1;
  wire legal_first_size = first_size inside {[6'd1:6'd32]};
  wire legal_pair_sizes = legal_first_size && second_size inside {[6'd1:6'd32]};
  wire same_page = first_pc[49:11] == second_pc[49:11];
  wire has_run_ahead = pnr_ptr[6] ^ next_fetch_ptr[6] ^
    (pnr_ptr[5:0] > next_fetch_ptr[5:0]);
  wire exception_blocks_pair = (backend_exception || satp_flush) &&
    (backend_exception_ptr == fetch_ptr || backend_exception_ptr == next_fetch_ptr);
  wire fetch_candidate_t [1:0] ftq_candidates = {
    {next_fetch_ptr, second_pc, second_end, fetch_taken[1]}, {fetch_ptr, first_pc, first_end, fetch_taken[0]}};
  wire fetch_candidate_t [1:0] registered_candidates = {
    {main_s1_tags[1], main_s1_pcs[1], main_s1_ends[1], main_s1_taken[1]},
    {main_s1_tags[0], main_s1_pcs[0], main_s1_ends[0], main_s1_taken[0]}};
  wire fits_pair_before_pnr = live_pair && legal_pair_sizes && same_page && total_size <= 7'd32 &&
    !exception_blocks_pair && !$isunknown(ftq_candidates);
  wire eligible_pair = fits_pair_before_pnr && has_run_ahead;
  wire only_first_live = bpu_distance == 7'd1 && next_fetch_ptr == fetch_ptr + 7'd1 &&
    legal_first_size && !$isunknown(ftq_candidates[0]) &&
    !((backend_exception || satp_flush) && backend_exception_ptr == fetch_ptr);
  wire pnr_blocks_dual = !has_run_ahead && (only_first_live || fits_pair_before_pnr);
  wire blocked_size = live_pair && has_run_ahead && legal_pair_sizes && same_page &&
    total_size > 7'd32 && !exception_blocks_pair;
  wire blocked_page = live_pair && has_run_ahead && legal_pair_sizes && !same_page &&
    total_size <= 7'd32 && !exception_blocks_pair;
  wire blocked_backend = live_pair && has_run_ahead && legal_pair_sizes && same_page &&
    total_size <= 7'd32 && exception_blocks_pair;
  wire s2_rewinds_fetch_ptr = bpu_s2_flush &&
    (bpu_s2_ptr[6] ^ fetch_ptr[6] ^ (bpu_s2_ptr[5:0] <= fetch_ptr[5:0]));
  wire s3_rewinds_fetch_ptr = bpu_s3_flush &&
    (bpu_s3_ptr[6] ^ fetch_ptr[6] ^ (bpu_s3_ptr[5:0] <= fetch_ptr[5:0]));
  wire pnr_past_s3 = pnr_ptr[6] ^ bpu_s3_ptr[6] ^ (pnr_ptr[5:0] > bpu_s3_ptr[5:0]);
  wire s3_drops_pnr_blocked_pair = stalled_pair && s3_rewinds_fetch_ptr && !s2_rewinds_fetch_ptr &&
    bpu_s3_prediction_writes && !pnr_past_s3 && !req_second_valid && !has_run_ahead &&
    ftq_valid && (main_s0_bpu_flush == waylookup_valid) &&
    !ftq_fire && !main_s0_fire && !data_read_fire && !way_read_fire &&
    stalled_candidates == ftq_candidates && !ftq_redirect && !backend_redirect;
  wire s3_replays_fetch = s3_replay_pending && accepted_s0 &&
    ftq_candidates[0] == s3_replay_candidate && !s2_rewinds_fetch_ptr && !s3_rewinds_fetch_ptr && !way_flush;
  wire [6:0] ptr_delta = fetch_ptr - accepted_candidates[0].ftq;
  wire [5:0] way_ptr_delta = way_read_ptr - accepted_way_ptr;
  wire accepted_pointer_progress = accepted_steps != 2'd0 && !backend_redirect && !ftq_redirect && !way_flush &&
    ptr_delta == {5'd0, accepted_steps} && way_ptr_delta == {4'd0, accepted_steps} &&
    next_fetch_ptr == fetch_ptr + 7'd1;
  wire accepted_s1_payload = main_s1_valid && !main_s1_flush &&
    main_s1_dual == (accepted_steps == 2'd2) &&
    (main_s1_dual ? registered_candidates == accepted_candidates :
      registered_candidates[0] == accepted_candidates[0]);
  wire registered_single_fetch = accepted_steps == 2'd1 && accepted_pointer_progress && accepted_s1_payload;
  wire fetch_caught_up = accepted_pointer_progress && accepted_s1_payload && fetch_ptr == bpu_ptr &&
    !s2_rewinds_fetch_ptr && !s3_rewinds_fetch_ptr && !ftq_valid && !main_s0_fire && !data_read_fire && !way_read_fire;
  wire single_fetch_reason_known = !accepted_eligible_dual || accepted_main_fallback;
  wire registered_dual_wrap = accepted_steps == 2'd2 && accepted_pointer_progress && accepted_s1_payload &&
    fetch_ptr[6] != accepted_candidates[0].ftq[6];
  wire track_next_fetch = registered_dual_wrap || (registered_single_fetch && single_fetch_reason_known && accepted_live_pair &&
    !$isunknown(accepted_candidates[1]));
  wire followup_t next_fetch_kind = registered_dual_wrap ? DUAL_WRAP :
    accepted_single_causes[0] ? PNR_BLOCKED :
    accepted_single_causes[2] ? PAGE_BLOCKED : accepted_single_causes[1] ? SIZE_BLOCKED :
    accepted_main_fallback ? MAINPIPE_FALLBACK : OTHER_SINGLE;
  wire fetch_candidate_t next_fetch_candidate = registered_dual_wrap ?
    {accepted_candidates[0].ftq + 7'd2, 56'b0} : accepted_candidates[1];
  wire fetch_candidate_t expected_followup = track_next_fetch ? next_fetch_candidate : followup_candidate;
  wire followup_t expected_followup_kind = track_next_fetch ? next_fetch_kind : followup_kind;
  wire followup_matches = (track_next_fetch || followup_pending) && accepted_s0 &&
    !$isunknown(ftq_candidates[0]) && fetch_ptr == expected_followup.ftq &&
    (expected_followup_kind == DUAL_WRAP || ftq_candidates[0] == expected_followup) &&
    !s2_rewinds_fetch_ptr && !s3_rewinds_fetch_ptr && !way_flush;

  wire main_s1_clean_pair = main_s1_valid && main_s1_dual && !main_s1_flagged &&
    !main_s1_flush && !backend_redirect && !$isunknown({main_s1_tags, main_missing_lines});
  wire [3:0][49:0] current_pair_lines = {
    {main_s1_lines[3], main_s1_vsets[3]}, {main_s1_lines[2], main_s1_vsets[2]},
    {main_s1_lines[1], main_s1_vsets[1]}, {main_s1_lines[0], main_s1_vsets[0]}};
  wire [3:0] initial_line_matches;
  for (genvar line = 0; line < 4; line++) begin : check_initial_line
    assign initial_line_matches[line] = !accepted_required_lines[line] ||
      current_pair_lines[line] == accepted_line_keys[line];
  end
  wire new_main_pair = accepted_dual_metadata && accepted_pointer_progress && accepted_s1_payload &&
    main_s1_clean_pair && (&initial_line_matches) && !$isunknown({main_sram_hits, accepted_required_lines});
  wire [1:0][6:0] main_pair_tags = {main_pair_candidates[1].ftq, main_pair_candidates[0].ftq};
  wire same_main_pair = main_pair_active && main_s1_clean_pair &&
    registered_candidates == main_pair_candidates && current_pair_lines == pair_lines;
  wire [3:0] current_missing_lines = new_main_pair ? (accepted_required_lines & ~main_sram_hits) : pair_missing_lines;
  wire [3:0] current_required_lines = new_main_pair ? accepted_required_lines : pair_required_lines;
  wire [3:0] registered_owned_refill = same_main_pair ?
    preceding_raw_refill & main_registered_refill : 4'b0;
  wire [3:0] witnessed_refills = (same_main_pair ? observed_registered_lines : 4'b0) | registered_owned_refill;
  wire [3:0] witnessed_miss_requests =
    (same_main_pair ? pair_requested_lines : 4'b0) | issued_missing_lines;
  wire pair_ready = main_missing_lines == '0 &&
    (witnessed_refills & current_missing_lines) == current_missing_lines &&
    (current_missing_lines != '0 || !main_miss_sent);
  wire invalid_pair_response = (new_main_pair || same_main_pair) && main_response_valid &&
    ((pair_ready && pair_response_matches) !== 1'b1);
  wire dual_ifu_accept = ifu_fire && ifu_dual && !backend_redirect;
  wire first_only_window = ((|first_only_uncache_owners) || first_only_second_itlb) &&
    main_s1_valid && !main_s1_flush && !main_s1_dual &&
    registered_candidates[0] == first_only_candidate;
  wire verified_first_only_ifu = first_only_window && main_response_valid && !ifu_dual &&
    ifu_tags[0] == first_only_candidate.ftq && ifu_first_pc == first_only_candidate.pc;
  wire pair_completed = dual_ifu_accept && main_response_valid && (new_main_pair || same_main_pair) &&
    pair_ready && pair_response_matches && (new_main_pair || !pair_had_invalid_response);
  wire [1:0] pair_miss_pattern = {
    |completed_pair_missing[1:0], |completed_pair_missing[3:2]
  };
  wire clean_pair_completed = completed_pair_pending && ifu_s1_ecc == '0 &&
    !ifu_s1_flush && !backend_redirect && !ftq_redirect;

  always_comb begin : compare_dual_return
    logic [1:0][5:0] expected_size;
    logic [31:0] expected_rvc_map;
    logic [15:0] halfword;
    int line_slot, index_in_line, fetch_index;

    for (int line = 0; line < 4; line++) begin
      matched_refill_lines[line] = current_required_lines[line] && main_clean_refill && main_raw_refill[line] &&
        main_refill_line == current_pair_lines[line];
      issued_missing_lines[line] = current_missing_lines[line] && main_missing_lines[line] &&
        main_miss_accept && main_miss_line == current_pair_lines[line];
    end

    current_pair_data = new_main_pair ? main_sram_data : pair_data;
    expected_rvc_map = '0;
    halfword = '0;
    line_slot = 0;
    index_in_line = 0;
    fetch_index = 0;
    pair_response_matches = ifu_dual && ifu_tags == main_s1_tags &&
      {ifu_second_pc, ifu_first_pc} == main_s1_pcs && ifu_block_taken == main_s1_taken;
    for (int block_id = 0; block_id < 2; block_id++) begin
      expected_size[block_id] = {1'b0, main_s1_ends[block_id]} + 6'd1 - {2'b0, main_s1_pcs[block_id][3:0]};
      for (int offset = 0; offset < 32; offset++) begin
        if (offset < int'(expected_size[block_id])) begin
          index_in_line = int'(main_s1_pcs[block_id][4:0]) + offset;
          line_slot = 2 * block_id + (index_in_line >= 32 ? 1 : 0);
          index_in_line %= 32;
          if (registered_owned_refill[line_slot])
            current_pair_data[block_id][index_in_line * 16 +: 16] = preceding_refill_data[index_in_line * 16 +: 16];
          halfword = current_pair_data[block_id][index_in_line * 16 +: 16];
          if (fetch_index < 32) expected_rvc_map[fetch_index] = halfword[1:0] != 2'b11;
          fetch_index++;
          pair_response_matches &= !$isunknown(halfword) &&
            ifu_block_data[block_id][index_in_line * 16 +: 16] == halfword;
        end
      end
    end
    pair_response_matches &= expected_size == ifu_block_size && expected_size[0] != 6'd0 &&
      expected_size[1] != 6'd0 && {1'b0, expected_size[0]} + {1'b0, expected_size[1]} <= 7'd32 &&
      expected_rvc_map == ifu_maybe_rvc;
  end
  wire dual_ibuffer_payload = ibuffer_valid && !ibuffer_flush &&
    ifu_s2_dual && ifu_s2_tags[0] != ifu_s2_tags[1] &&
    first_owner_enqueued && second_owner_enqueued;
  wire ibuffer_fire = ibuffer_valid && ibuffer_ready && !ibuffer_flush;
  wire ibuffer_delivery = ibuffer_fire && (|ibuffer_lanes);
  wire recovery_flushed = recovery_ifu_flushed && recovery_ibuffer_flushed;
  wire observe_delivery = recovery_observing && recovery_flushed && !backend_redirect && !ibuffer_flush;
  wire unverified_delivery = unverified_ibuffer_lanes || unverified_backend_lanes;
  wire target_ibuffer_fire = ibuffer_delivery && target_owner_valid && target_first_ibuffer_lane;
  wire target_backend_fire = backend_delivered[0] && !ibuffer_flush &&
    target_enqueued && backend_instructions[0] == target_first_instruction;
  wire verified_backend_recovery = recovery_pending && recovery_flushed && target_backend_fire &&
    !unverified_delivery;
  wire late_dual_d = icache_d_last && canceled_dual_sources[icache_d_source];
  wire canceled_sources_drained = canceled_dual_sources == '0 ||
    (late_dual_d && canceled_dual_sources == (16'b1 << icache_d_source));
  wire verified_recovery_window = observe_delivery && !unverified_delivery && canceled_sources_drained &&
    (accepted_recovery || verified_backend_recovery);
  wire redirect_hits_main_pair = main_s1_valid && main_s1_dual &&
    !$isunknown(main_s1_tags) && main_s1_tags[0] != main_s1_tags[1];
  wire redirect_hits_s1_pair = ifu_s1_dual &&
    !$isunknown(ifu_s1_tags) && ifu_s1_tags[0] != ifu_s1_tags[1];
  wire redirect_hits_s2_pair = ifu_s2_dual &&
    !$isunknown(ifu_s2_tags) && ifu_s2_tags[0] != ifu_s2_tags[1];
  wire redirect_hits_new_pair = main_s0_fire && main_real_two &&
    !$isunknown({fetch_ptr, next_fetch_ptr}) && fetch_ptr != next_fetch_ptr;
  wire [127:0] inflight_dual_tags =
    (redirect_hits_main_pair ? ((128'b1 << main_s1_tags[0]) | (128'b1 << main_s1_tags[1])) : '0) |
    (redirect_hits_s1_pair ? ((128'b1 << ifu_s1_tags[0]) | (128'b1 << ifu_s1_tags[1])) : '0) |
    (redirect_hits_s2_pair ? ((128'b1 << ifu_s2_tags[0]) | (128'b1 << ifu_s2_tags[1])) : '0) |
    (redirect_hits_new_pair ? ((128'b1 << fetch_ptr) | (128'b1 << next_fetch_ptr)) : '0);

  function automatic logic [9:0] fold_pc(input logic [49:0] half_pc);
    return half_pc[9:0] ^ half_pc[19:10] ^ half_pc[29:20] ^
      half_pc[39:30] ^ {1'b0, half_pc[48:40]};
  endfunction

  function automatic logic [54:0] ibuffer_payload(input int lane);
    return {ibuffer_tags[lane], ibuffer_foldpc[lane], ibuffer_offset[lane],
      ibuffer_rvc[lane], ibuffer_instructions[lane]};
  endfunction

  always_comb begin
    data_bank_conflict = 1'b0;
    for (int first = 0; first < 2; ++first) begin
      for (int second = 2; second < 4; ++second) begin
        data_bank_conflict |= |(data_banks[first] & data_banks[second]) &&
          waymasks[first] == waymasks[second] && vsets[first] != vsets[second];
      end
    end

    first_owner_enqueued = 1'b0;
    second_owner_enqueued = 1'b0;
    target_first_ibuffer_lane = 1'b0;
    ibuffer_first_instruction = '0;
    inflight_dual_sources = '0;
    for (int source = 0; source < 16; ++source) begin
      for (int line = 0; line < 4; ++line) begin
        inflight_dual_sources[source] |= icache_pending_after_bus[source] &&
          ((redirect_hits_main_pair && main_missing_lines[line] &&
            icache_lines_after_bus[source] == main_s1_lines[line]) ||
           (redirect_hits_new_pair && main_s0_line_valid[line] &&
            icache_lines_after_bus[source] == main_s0_lines[line]));
      end
    end
    for (int lane = 0; lane < 36; ++lane) begin
      first_owner_enqueued |= ibuffer_lanes[lane] && ibuffer_tags[lane] == ifu_s2_tags[0];
      second_owner_enqueued |= ibuffer_lanes[lane] && ibuffer_tags[lane] == ifu_s2_tags[1];
    end
    for (int lane = 0; lane < 4; ++lane) begin
      if (ibuffer_lanes[lane] && (ibuffer_lanes & ((36'b1 << lane) - 36'b1)) == '0) begin
        target_first_ibuffer_lane = ibuffer_first_four_pc[lane] == target_pc &&
          ibuffer_foldpc[lane] == fold_pc(target_pc) && ibuffer_tags[lane] == target_owner;
        ibuffer_first_instruction = ibuffer_payload(lane);
      end
    end
  end

  always_comb begin
    ibuffer_reused_lanes = '0;
    reused_tag_enqueued = 0;
    reused_tag_delivered = 0;
    unverified_backend_lanes = 1'b0;
    for (int block = 0; block < 2; ++block) begin
      refetched_s2_owners[block] = refetched_s2.valid[block] && ifu_s2_valid && !ifu_s2_flush &&
        (block == 0 || ifu_s2_dual) && refetched_s2.tags[block] == ifu_s2_tags[block] &&
        refetched_s2.pcs[block] == ifu_s2_pcs[block];
    end

    refetched_enqueue_verified = !ibuffer_fire || !$isunknown(ibuffer_lanes);
    unverified_ibuffer_lanes = observe_delivery && !refetched_enqueue_verified;
    for (int lane = 0; lane < 36; ++lane) begin
      logic verified_lane;
      verified_lane = ibuffer_verified_lanes[lane] === 1'b1 && !$isunknown(ibuffer_payload(lane)) &&
        ((refetched_s2_owners[0] && ibuffer_tags[lane] == ifu_s2_tags[0]) ||
         (refetched_s2_owners[1] && ibuffer_tags[lane] == ifu_s2_tags[1])) === 1'b1;
      if (ibuffer_fire && ibuffer_lanes[lane]) begin
        refetched_enqueue_verified &= verified_lane;
        if (observe_delivery) begin
          if ($isunknown(ibuffer_tags[lane])) begin
            unverified_ibuffer_lanes = 1'b1;
          end else if (redirect_old_tags[ibuffer_tags[lane]]) begin
            ibuffer_reused_lanes[lane] = 1'b1;
            reused_tag_enqueued += 1;
            if (!verified_lane) unverified_ibuffer_lanes = 1'b1;
          end
        end
      end
    end

    if (observe_delivery) begin
      unverified_backend_lanes = $isunknown(backend_delivered);
      for (int lane = 0; lane < 8; ++lane) begin
        if (backend_delivered[lane]) begin
          if ($isunknown(backend_instructions[lane][54:48])) begin
            unverified_backend_lanes = 1'b1;
          end else if (redirect_old_tags[backend_instructions[lane][54:48]]) begin
            if (reused_tag_delivered >= reused_tag_count || $isunknown(backend_instructions[lane]) ||
                reused_tag_queue[6'(int'(reused_tag_head) + reused_tag_delivered)] !== backend_instructions[lane])
              unverified_backend_lanes = 1'b1;
            reused_tag_delivered += 1;
          end
        end
      end
      if (reused_tag_enqueued + reused_tag_count > REUSED_TAG_QUEUE_SIZE + reused_tag_delivered)
        unverified_ibuffer_lanes = 1'b1;
    end
  end

  // Track accepted IFU owners across the actual flush even when no dual window was canceled.
  always_ff @(posedge clock) begin
    if (reset || backend_redirect || ifu_backend_flush) begin
      refetched_s1.valid <= '0;
      refetched_s2.valid <= '0;
    end else begin
      if (ifu_s1_flush) refetched_s1.valid <= '0;
      else if (ifu_fire) begin
        refetched_s1 <= {{ifu_dual, 1'b1}, ifu_tags, ifu_second_pc, ifu_first_pc};
      end else if (ifu_s1_accept) refetched_s1.valid <= '0;

      if (ifu_s2_flush) refetched_s2.valid <= '0;
      else if (ifu_s1_accept) refetched_s2 <= refetched_s1;
      else if (ibuffer_fire || !ifu_s2_valid) refetched_s2.valid <= '0;
    end
  end

  always_ff @(posedge clock) begin
    if (reset || backend_redirect || !recovery_observing) begin
      reused_tag_head <= '0;
      reused_tag_tail <= '0;
      reused_tag_count <= 0;
    end else if (observe_delivery && !unverified_delivery) begin
      // Only copy reissued tags. Registered cfVec output consumes earlier IBuffer accepts.
      int unsigned rank;
      rank = 0;
      for (int lane = 0; lane < 36; ++lane) begin
        if (ibuffer_reused_lanes[lane]) begin
          reused_tag_queue[6'(int'(reused_tag_tail) + rank)] <= ibuffer_payload(lane);
          rank += 1;
        end
      end
      reused_tag_head <= reused_tag_head + 6'(reused_tag_delivered);
      reused_tag_tail <= reused_tag_tail + 6'(reused_tag_enqueued);
      reused_tag_count <= reused_tag_count + reused_tag_enqueued - reused_tag_delivered;
    end
  end

  always_ff @(posedge clock) begin
    if (reset || backend_redirect) begin
      canceled_dual_sources <= reset ? '0 : inflight_dual_sources;
      accepted_recovery <= 1'b0;
      late_dual_d_retired <= 1'b0;
    end else begin
      if (icache_d_last) canceled_dual_sources[icache_d_source] <= 1'b0;
      if (late_dual_d === 1'b1) late_dual_d_retired <= 1'b1;
      if (verified_backend_recovery === 1'b1) accepted_recovery <= 1'b1;
    end
  end

  always_ff @(posedge clock) begin
    if (reset) begin
      way_empty_write_pending <= 1'b0;
      way_empty_write_count <= '0;
      way_empty_write_pointer_mismatch_count <= '0;
      way_refill_owner_mismatch_count <= '0;
    end else begin
      way_empty_write_pending <= way_empty && way_write_fire && !way_flush &&
        !$isunknown({way_write_ptr, way_write_pair});
      if (way_empty && way_write_fire && !way_flush) begin
        expected_way_write_ptr <= way_write_ptr + (way_write_pair ? 6'd2 : 6'd1);
        way_empty_write_count <= way_empty_write_count + 1'b1;
      end
      if (way_empty_write_pending && way_write_ptr !== expected_way_write_ptr)
        way_empty_write_pointer_mismatch_count <= way_empty_write_pointer_mismatch_count + 1'b1;
      if (main_pair_active && !backend_redirect && !main_s1_flush && dual_ifu_accept &&
          (ifu_tags !== main_pair_tags || main_s1_tags !== main_pair_tags))
        way_refill_owner_mismatch_count <= way_refill_owner_mismatch_count + 1'b1;
    end
  end

  always_ff @(posedge clock) begin
    if (reset) begin
      recovery_pending <= 1'b0;
      recovery_observing <= 1'b0;
      recovery_ifu_flushed <= 1'b0;
      recovery_ibuffer_flushed <= 1'b0;
      target_owner_valid <= 1'b0;
      target_enqueued <= 1'b0;
      redirect_old_tags <= '0;
      wrong_first_ibuffer_delivery_count <= '0;
      wrong_first_backend_delivery_count <= '0;
      unverified_post_flush_ibuffer_count <= '0;
      unverified_post_flush_backend_count <= '0;
    end else if (backend_redirect) begin
      recovery_pending <= !$isunknown(backend_redirect_half_pc) && (|inflight_dual_tags);
      recovery_observing <= !$isunknown(backend_redirect_half_pc) && (|inflight_dual_tags);
      recovery_ifu_flushed <= ifu_backend_flush;
      recovery_ibuffer_flushed <= 1'b0;
      target_owner_valid <= 1'b0;
      target_enqueued <= 1'b0;
      target_pc <= backend_redirect_half_pc;
      redirect_old_tags <= inflight_dual_tags;
    end else if (recovery_observing) begin
      if (ifu_backend_flush) recovery_ifu_flushed <= 1'b1;
      if (ibuffer_flush) recovery_ibuffer_flushed <= 1'b1;
      if (recovery_pending && ifu_fire && recovery_ifu_flushed && !target_owner_valid) begin
        target_owner_valid <= ifu_first_pc == target_pc && !$isunknown(ifu_tags[0]);
        target_owner <= ifu_tags[0];
        if (ifu_first_pc !== target_pc || $isunknown(ifu_tags[0])) begin
          recovery_pending <= 1'b0;
          recovery_observing <= 1'b0;
        end
      end
      if (recovery_pending && observe_delivery && ibuffer_delivery && !target_enqueued) begin
        if (target_ibuffer_fire === 1'b1 && !$isunknown(ibuffer_first_instruction)) begin
          target_enqueued <= 1'b1;
          target_first_instruction <= ibuffer_first_instruction;
        end else begin
          recovery_pending <= 1'b0;
          recovery_observing <= 1'b0;
          wrong_first_ibuffer_delivery_count <= wrong_first_ibuffer_delivery_count + 1'b1;
        end
      end
      if (recovery_pending && observe_delivery && (|backend_delivered)) begin
        recovery_pending <= 1'b0;
        if (target_backend_fire !== 1'b1) begin
          recovery_observing <= 1'b0;
          wrong_first_backend_delivery_count <= wrong_first_backend_delivery_count + 1'b1;
        end
      end
      if (unverified_delivery) begin
        recovery_pending <= 1'b0;
        recovery_observing <= 1'b0;
        if (unverified_ibuffer_lanes)
          unverified_post_flush_ibuffer_count <= unverified_post_flush_ibuffer_count + 1'b1;
        if (unverified_backend_lanes)
          unverified_post_flush_backend_count <= unverified_post_flush_backend_count + 1'b1;
      end
      if (verified_recovery_window) recovery_observing <= 1'b0;
    end
  end

  always_ff @(posedge clock) begin
    if (reset || backend_redirect || ftq_redirect) begin
      stalled_pair <= 1'b0;
      s3_replay_pending <= 1'b0;
      s3_replay_accepted <= 1'b0;
      followup_pending <= 1'b0;
      followup_accepted <= 1'b0;
      accepted_steps <= '0;
      accepted_eligible_dual <= 1'b0;
      accepted_main_fallback <= 1'b0;
      accepted_dual_metadata <= 1'b0;
      accepted_single_causes <= '0;
      accepted_fallback_causes <= '0;
      first_only_uncache_owners <= '0;
      first_only_second_itlb <= 1'b0;
      main_pair_active <= 1'b0;
      completed_pair_pending <= 1'b0;
      if (reset) invalid_dual_response_count <= '0;
    end else begin
      stalled_pair <= ftq_valid && !ftq_ready && fits_pair_before_pnr && !has_run_ahead && !req_second_valid &&
        !s2_rewinds_fetch_ptr && !s3_rewinds_fetch_ptr;
      if (ftq_valid && !ftq_ready) stalled_candidates <= ftq_candidates;
      if (s3_drops_pnr_blocked_pair && !$isunknown(bpu_prediction)) begin
        s3_replay_pending <= 1'b1;
        s3_replay_candidate <= {bpu_s3_ptr, bpu_prediction};
      end else if (ftq_fire || s2_rewinds_fetch_ptr || s3_rewinds_fetch_ptr || way_flush ||
          fetch_ptr !== s3_replay_candidate.ftq)
        s3_replay_pending <= 1'b0;
      s3_replay_accepted <= s3_replays_fetch;

      followup_accepted <= followup_matches;
      if (followup_matches) accepted_followup_kind <= expected_followup_kind;
      if (ftq_fire || s2_rewinds_fetch_ptr || s3_rewinds_fetch_ptr || way_flush ||
          fetch_ptr !== expected_followup.ftq)
        followup_pending <= 1'b0;
      else if (track_next_fetch) begin
        followup_pending <= 1'b1;
        followup_candidate <= next_fetch_candidate;
        followup_kind <= next_fetch_kind;
      end

      accepted_steps <= accepted_s0 ? (main_real_two ? 2'd2 : 2'd1) : 2'd0;
      accepted_eligible_dual <= accepted_s0 && eligible_pair && req_second_valid;
      accepted_main_fallback <= fallback && eligible_pair && observed_fallback_cause;
      accepted_dual_metadata <= accepted_s0 && main_real_two && eligible_pair && req_second_valid &&
        second_waylookup_valid && !observed_fallback_cause;
      accepted_single_causes <= accepted_s0 && !req_second_valid && !main_real_two ?
        {blocked_backend, blocked_page, blocked_size, pnr_blocks_dual} : '0;
      accepted_fallback_causes <= fallback ? {
        (|way_itlb_exception) && way_mmio == '0 && !data_bank_conflict && second_waylookup_valid,
        (|way_mmio) && way_itlb_exception == '0 && !data_bank_conflict && second_waylookup_valid,
        data_bank_conflict && way_mmio == '0 && way_itlb_exception == '0 && second_waylookup_valid,
        !second_waylookup_valid} : '0;
      if (accepted_s0) begin
        accepted_candidates <= ftq_candidates;
        accepted_way_ptr <= way_read_ptr;
        accepted_bpu_distance <= bpu_distance;
        accepted_live_pair <= live_pair;
        accepted_fault_owner <= {backend_exception, backend_exception_ptr == next_fetch_ptr};
        accepted_mmio_owners <= way_mmio;
        accepted_itlb_owners <= way_itlb_exception;
        accepted_required_lines <= main_s0_line_valid;
        accepted_line_keys <= {{main_s0_lines[3], vsets[3]}, {main_s0_lines[2], vsets[2]},
          {main_s0_lines[1], vsets[1]}, {main_s0_lines[0], vsets[0]}};
      end
      completed_pair_pending <= pair_completed;
      if (pair_completed) begin
        completed_pair_direct_hit <= new_main_pair && current_missing_lines == '0;
        completed_pair_missing <= current_missing_lines;
        completed_pair_required <= current_required_lines;
        completed_pair_all_misses_requested <=
          (witnessed_miss_requests & current_missing_lines) == current_missing_lines;
      end
      if (invalid_pair_response) invalid_dual_response_count <= invalid_dual_response_count + 1'b1;
      if (!first_only_window || main_response_valid) begin
        first_only_uncache_owners <= '0;
        first_only_second_itlb <= 1'b0;
      end
      if (second_itlb_candidate || uncache_fallback) begin
        first_only_uncache_owners <= uncache_fallback ? way_mmio : '0;
        first_only_second_itlb <= second_itlb_candidate;
        first_only_candidate <= ftq_candidates[0];
      end
      if (main_s1_flush || ifu_fire || !main_s1_valid) begin
        main_pair_active <= 1'b0;
      end else if (new_main_pair) begin
        main_pair_active <= 1'b1;
        main_pair_candidates <= registered_candidates;
        pair_missing_lines <= current_missing_lines;
        pair_required_lines <= accepted_required_lines;
        pair_lines <= current_pair_lines;
        pair_requested_lines <= issued_missing_lines;
        pair_had_invalid_response <= invalid_pair_response;
        pair_data <= current_pair_data;
        preceding_raw_refill <= matched_refill_lines;
        preceding_refill_data <= main_refill_data;
        observed_registered_lines <= '0;
      end else if (same_main_pair) begin
        pair_requested_lines <= witnessed_miss_requests;
        pair_had_invalid_response <= pair_had_invalid_response || invalid_pair_response;
        pair_data <= current_pair_data;
        preceding_raw_refill <= matched_refill_lines;
        preceding_refill_data <= main_refill_data;
        observed_registered_lines <= witnessed_refills;
      end else begin
        main_pair_active <= 1'b0;
      end
    end
  end

  // Keep the pointer/flush history used by the Python producer independent
  // from the stronger RTL transaction proof below.
  always_ff @(posedge clock) begin
    if (reset || ftq_redirect || backend_redirect) begin
      last_fetch_ptr_valid <= 1'b0;
      last_fetch_ptr <= '0;
      expected_ptr_step <= '0;
      bpu_pending_dual <= 1'b0;
      bpu_pending_ptr <= '0;
    end else begin
      if (!$isunknown(fetch_ptr)) begin
        last_fetch_ptr_valid <= 1'b1;
        last_fetch_ptr <= fetch_ptr;
      end
      if (main_s0_fire && req_second_valid && !$isunknown(main_real_two))
        expected_ptr_step <= main_real_two ? 2'd2 : 2'd1;
      else
        expected_ptr_step <= '0;
      bpu_pending_dual <= ftq_valid && !ftq_ready && req_second_valid;
      if (ftq_valid && !ftq_ready && req_second_valid)
        bpu_pending_ptr <= fetch_ptr;
    end
  end

  // Keep the initial miss mask through stalls. Each required line must register
  // its first raw refill exactly one edge later, including on the response edge.
  wire start_main_pair = main_s1_clean_pair &&
    (!previous_main_dual || main_s1_tags != previous_main_tags);
  wire [3:0] required_refills = start_main_pair ? main_missing_lines : initial_misses;
  wire [3:0] first_raw = main_raw_refill & required_refills & (start_main_pair ? 4'hf : ~raw_seen);
  wire [3:0] first_registered = main_registered_refill & required_refills &
    (start_main_pair ? 4'hf : ~registered_seen);
  wire [3:0] completed_refills = start_main_pair ? 4'b0 :
    refill_verified | (raw_previous & first_registered);
  wire [1:0] mainpipe_pending_pattern = {|required_refills[1:0], |required_refills[3:2]};
  wire completed_pair = !backend_redirect && !main_s1_flush && !ftq_redirect &&
    (start_main_pair || mainpipe_pending_valid) && ifu_fire && ifu_dual &&
    ifu_tags == (start_main_pair ? main_s1_tags : mainpipe_pending_tags) &&
    (completed_refills & required_refills) == required_refills;

  always_ff @(posedge clock) begin
    if (reset || backend_redirect || main_s1_flush || ftq_redirect) begin
      previous_main_dual <= 1'b0;
      mainpipe_pending_valid <= 1'b0;
      raw_previous <= '0;
    end else begin
      previous_main_dual <= main_s1_valid && main_s1_dual;
      previous_main_tags <= main_s1_tags;
      if (start_main_pair) begin
        initial_misses <= main_missing_lines;
        mainpipe_pending_tags <= main_s1_tags;
      end
      if (start_main_pair || mainpipe_pending_valid) begin
        mainpipe_pending_valid <= !(ifu_fire && ifu_dual);
        raw_seen <= start_main_pair ? first_raw : raw_seen | first_raw;
        registered_seen <= start_main_pair ? first_registered : registered_seen | first_registered;
        raw_previous <= first_raw;
        refill_verified <= completed_refills;
      end
    end
  end

  covergroup two_fetch_eligibility_cg @(posedge clock);
    option.per_instance = 1;
    eligible_dual_cp: coverpoint (ftq_fire && req_second_valid) iff (!reset) {
      bins eligible_dual = {1'b1};
    }
    blocked_runahead_cp: coverpoint
      (ftq_fire && !req_second_valid && bpu_distance <= 7'd3) iff (!reset) {
      bins blocked_runahead = {1'b1};
    }
    blocked_size_cp: coverpoint
      (ftq_fire && !req_second_valid && total_size > 7'd32) iff (!reset) {
      bins blocked_size = {1'b1};
    }
    blocked_cross_page_cp: coverpoint
      (ftq_fire && !req_second_valid && !same_page) iff (!reset) {
      bins blocked_cross_page = {1'b1};
    }
    blocked_exception_cp: coverpoint
      (ftq_fire && !req_second_valid &&
       (ftq_req0_exception || backend_exception_candidate)) iff (!reset) {
      bins blocked_backend_exception = {1'b1};
    }
    step_two_cp: coverpoint step_two iff (!reset) {
      bins step_two = {1'b1};
    }
    step_one_cp: coverpoint step_one iff (!reset) {
      bins step_one = {1'b1};
    }
    wrap_step_two_cp: coverpoint wrap_step_two iff (!reset) {
      bins wrap_step_two = {1'b1};
    }
    flush_cp: coverpoint bpu_drop_before_issue iff (!reset) {
      bins bpu_s3_drop_before_issue = {1'b1};
    }
  endgroup

  two_fetch_eligibility_cg two_fetch_eligibility_cov = new;

  covergroup two_fetch_transaction_cg @(posedge clock);
    option.per_instance = 1;
    dual_served_cp: coverpoint waylookup_dual iff (!reset) {
      bins dual_served = {1'b1};
    }
    single_fallback_cp: coverpoint waylookup_fallback iff (!reset) {
      bins single_fallback = {1'b1};
    }
    fallback_reason_cp: coverpoint {
      waylookup_insufficient_meta,
      waylookup_mmio,
      waylookup_itlb
    } iff (!reset) {
      bins insufficient_meta = {3'b100};
      bins mmio = {3'b010};
      bins itlb_exception = {3'b001};
    }
    hit_pattern_cp: coverpoint mainpipe_pending_pattern
      iff (!reset && completed_pair) {
      bins hit_hit = {2'b00};
      bins hit_miss = {2'b01};
      bins miss_hit = {2'b10};
      bins miss_miss = {2'b11};
    }
    wait_refill_cp: coverpoint (mainpipe_pending_pattern != 2'b00)
      iff (!reset && completed_pair) {
      bins wait_refill_then_dual = {1'b1};
    }
    dual_window_cp: coverpoint (ifu_fire && ifu_dual) iff (!reset) {
      bins dual_window = {1'b1};
    }
  endgroup

  two_fetch_transaction_cg two_fetch_transaction_cov = new;

  covergroup two_fetch_delivery_cg @(posedge clock);
    option.per_instance = 1;
    dual_window_cp: coverpoint (ifu_fire && ifu_dual) iff (!reset) {
      bins dual_window = {1'b1};
    }
    two_owner_cp: coverpoint backend_two_owners iff (!reset) {
      bins two_ftq_sources = {1'b1};
    }
    mixed_width_cp: coverpoint backend_width_mix iff (!reset && backend_two_owners) {
      bins mixed_rvc_rvi = {1'b1};
    }
    rvc_owner_boundary_cp: coverpoint backend_rvc_owner_boundary iff (!reset && backend_two_owners) {
      bins rvc_independent = {1'b1};
    }
    dual_stall_cp: coverpoint (dual_delivery_window && ibuffer_ready && dual_output_release)
      iff (!reset) {
      bins dual_stall = {1'b1};
    }
    blocksel_switch_cp: coverpoint
      (ifu_fire && ifu_dual && ifu_block_size[0] != 0 && ifu_block_size[1] != 0)
      iff (!reset) {
      bins blocksel_switch = {1'b1};
    }
    taken_separates_cp: coverpoint
      (ifu_fire && ifu_dual && ifu_block_taken[0]) iff (!reset) {
      bins taken_separates_blocks = {1'b1};
    }
    dual_fire_cp: coverpoint dual_fire iff (!reset) {
      bins dual_fire = {1'b1};
    }
    two_entries_same_cycle_cp: coverpoint backend_two_owners iff (!reset) {
      bins two_ftq_entries_same_cycle = {1'b1};
    }
  endgroup

  two_fetch_delivery_cg two_fetch_delivery_cov = new;

  covergroup frontend_ftq_two_fetch_cg @(posedge clock);
    option.per_instance = 1;

    waylookup_write_into_empty_cp: coverpoint way_empty_write_pending
      iff (!reset && !way_flush && !way_tail_flush && way_write_ptr == expected_way_write_ptr) {
      bins write_into_empty_waylookup_advances_registered_pointer = {1'b1};
    }
    mainpipe_hit_pattern_cp: coverpoint pair_miss_pattern
      iff (!reset && clean_pair_completed && (completed_pair_direct_hit || pair_miss_pattern != '0)) {
      bins both_fetch_blocks_hit = {2'b00};
      bins first_block_hits_second_misses = {2'b01};
      bins first_block_misses_second_hits = {2'b10};
      bins both_fetch_blocks_have_a_missing_line = {2'b11};
    }
    all_lines_miss_cp: coverpoint (completed_pair_missing == completed_pair_required)
      iff (!reset && clean_pair_completed && pair_miss_pattern == 2'b11) {
      bins every_required_line_misses_and_refills_before_dual_return = {1'b1};
    }
    all_lines_miss_requested_cp: coverpoint completed_pair_all_misses_requested
      iff (!reset && clean_pair_completed && completed_pair_missing == completed_pair_required) {
      bins all_missing_line_addresses_are_accepted_by_miss_arbiter = {1'b1};
    }
    ibuffer_dual_ready_cp: coverpoint ibuffer_ready iff (!reset && dual_ibuffer_payload &&
      (!ibuffer_ready || ibuffer_verified_dual_delivery)) {
      bins both_ftq_owners_handshake_into_ibuffer = {1'b1};
      bins both_ftq_owners_pending_under_ibuffer_stall = {1'b0};
    }
    backend_drops_dual_cp: coverpoint redirect_old_tags[target_owner]
      iff (!reset && !backend_redirect && verified_backend_recovery) {
      bins first_delivery_after_dual_flush_uses_different_ftq_pointer = {1'b0};
      bins first_delivery_after_dual_flush_reassigns_ftq_pointer_at_target_pc = {1'b1};
    }
    backend_drops_dual_with_late_d_cp: coverpoint
      (verified_recovery_window && (late_dual_d || late_dual_d_retired)) iff (!reset) {
      bins canceled_dual_line_responses_drain_with_only_verified_recovery_delivery = {1'b1};
    }

    eligible_cp: coverpoint accepted_bpu_long_runahead
      iff (!reset && accepted_eligible_dual && accepted_pointer_progress && accepted_s1_payload) {
      bins live_dual_request_with_bpu_more_than_three_slots_ahead = {1'b1};
      bins pnr_qualified_dual_request_with_bpu_up_to_three_slots_ahead = {1'b0};
    }

    short_runahead_cp: coverpoint accepted_live_pair
      iff (!reset && registered_single_fetch && accepted_single_causes[0] && !accepted_bpu_long_runahead) {
      bins short_runahead_has_only_one_live_entry = {1'b0};
      bins short_runahead_leaves_second_live_entry_behind_pnr = {1'b1};
    }

    fetch_caught_up_cp: coverpoint accepted_steps iff (!reset && fetch_caught_up) {
      bins single_accept_catches_up_to_bpu_and_stops_fetch = {2'd1};
      bins dual_accept_catches_up_to_bpu_and_stops_fetch = {2'd2};
    }

    size_block_cp: coverpoint accepted_single_causes[1] iff (!reset && registered_single_fetch) {
      bins second_block_blocked_by_combined_window_size = {1'b1};
    }

    page_block_cp: coverpoint accepted_single_causes[2] iff (!reset && registered_single_fetch) {
      bins second_block_blocked_by_different_virtual_page = {1'b1};
    }

    exception_block_cp: coverpoint accepted_fault_owner
      iff (!reset && registered_single_fetch && accepted_single_causes[3]) {
      bins satp_flush_blocks_dual_at_first_owner = {2'b00};
      bins satp_flush_blocks_dual_at_second_owner = {2'b01};
      bins backend_exception_blocks_dual_at_first_owner = {2'b10};
      bins backend_exception_blocks_dual_at_second_owner = {2'b11};
    }

    serve_width_cp: coverpoint accepted_dual_metadata
      iff (!reset && accepted_pointer_progress && accepted_s1_payload) {
      bins both_data_requests_register_and_advance_ftq_and_waylookup_by_two = {1'b1};
    }

    short_runahead_dual_service_cp: coverpoint accepted_bpu_distance
      iff (!reset && accepted_dual_metadata && accepted_pointer_progress && accepted_s1_payload) {
      bins pnr_qualified_two_slot_runahead_registers_both_blocks = {7'd2};
      bins pnr_qualified_three_slot_runahead_registers_both_blocks = {7'd3};
    }

    fallback_cp: coverpoint accepted_main_fallback iff (!reset && registered_single_fetch) {
      bins dual_candidate_falls_back_to_single_request = {1'b1};
    }

    waylookup_incomplete_cp: coverpoint accepted_fallback_causes[0] iff (!reset && registered_single_fetch) {
      bins fallback_without_second_waylookup_metadata = {1'b1};
    }

    bank_conflict_cp: coverpoint accepted_fallback_causes[1] iff (!reset && registered_single_fetch) {
      bins fallback_on_data_bank_way_alias = {1'b1};
    }

    mmio_fallback_cp: coverpoint accepted_mmio_owners
      iff (!reset && registered_single_fetch && accepted_fallback_causes[2]) {
      bins first_metadata_mmio_blocks_dual = {2'b01};
      bins second_metadata_mmio_blocks_dual = {2'b10};
      bins both_metadata_mmio_block_dual = {2'b11};
    }

    itlb_fallback_cp: coverpoint accepted_itlb_owners
      iff (!reset && registered_single_fetch && accepted_fallback_causes[3]) {
      bins first_metadata_itlb_exception_blocks_dual = {2'b01};
      bins second_metadata_itlb_exception_blocks_dual = {2'b10};
      bins both_metadata_itlb_exceptions_block_dual = {2'b11};
    }

    first_only_ifu_cp: coverpoint first_only_uncache_owners
      iff (!reset && !backend_redirect && verified_first_only_ifu) {
        bins uncache_first_candidate_reaches_ifu_alone = {2'b01};
        bins uncache_second_candidate_leaves_first_owner_only = {2'b10};
        bins two_uncache_candidates_leave_first_owner_only = {2'b11};
    }

    second_itlb_first_only_cp: coverpoint first_only_second_itlb
      iff (!reset && !backend_redirect && verified_first_only_ifu) {
        bins second_waylookup_itlb_fault_leaves_first_owner_only = {1'b1};
    }

    step_one_cp: coverpoint accepted_main_fallback
      iff (!reset && registered_single_fetch && single_fetch_reason_known) {
      bins ftq_single_request_advances_fetch_ptr_one_slot = {1'b0};
      bins mainpipe_fallback_advances_fetch_ptr_one_slot = {1'b1};
    }

    step_two_cp: coverpoint (accepted_steps == 2'd2 && accepted_pointer_progress && accepted_s1_payload) iff (!reset) {
      bins dual_accept_advances_fetch_ptr_two_slots = {1'b1};
    }

    step_two_wrap_cp: coverpoint registered_dual_wrap iff (!reset) {
      bins dual_accept_advances_fetch_ptr_across_wrap = {1'b1};
    }
    followup_fetch_cp: coverpoint accepted_followup_kind
      iff (!reset && followup_accepted && accepted_pointer_progress && accepted_s1_payload) {
      bins single_service_reissues_retained_second_owner = {OTHER_SINGLE};
      bins pnr_blocked_pair_reissues_retained_second_owner = {PNR_BLOCKED};
      bins next_page_owner_is_accepted_after_first_page = {PAGE_BLOCKED};
      bins oversized_pair_keeps_second_owner_for_later_service = {SIZE_BLOCKED};
      bins mainpipe_fallback_preserves_second_owner_for_later_service = {MAINPIPE_FALLBACK};
      bins dual_wrap_resumes_at_first_unconsumed_owner = {DUAL_WRAP};
    }

    s3_cancel_cp: coverpoint waylookup_valid iff (!reset && s3_drops_pnr_blocked_pair) {
      bins bpu_s3_override_cancels_stalled_pair_before_pnr = {1'b1};
      bins bpu_s3_override_cancels_pnr_blocked_pair_before_waylookup = {1'b0};
    }
    s3_replay_cp: coverpoint s3_replay_accepted
      iff (!reset && accepted_pointer_progress && accepted_s1_payload) {
      bins stage3_replacement_prediction_reaches_mainpipe = {1'b1};
    }

    refill_complete_cp: coverpoint (clean_pair_completed && completed_pair_missing != 4'b0) iff (!reset) {
      bins all_required_refills_register_before_dual_delivery = {1'b1};
    }
  endgroup

  frontend_ftq_two_fetch_cg two_fetch_cov = new;
endmodule

module frontend_ifu_dual_delivery_funcov (
  input logic clock,
  input logic reset,
  input logic flush,
  input logic cfi_redirect_applied,
  input logic [5:0] queue_occupancy,
  input logic [6:0] ibuffer_enqueue_pointer,
  input logic [5:0] ifu_enqueue_base,
  input logic enqueue,
  input logic [35:0] enq_lanes,
  input logic [35:0] valid_lanes,
  input logic [35:0][6:0] enq_ftq,
  input logic [35:0][9:0] enq_foldpc,
  input logic [35:0][4:0] enq_offset,
  input logic [35:0] enq_rvc,
  input logic [35:0][31:0] enq_data,
  input logic [35:0] enq_taken,
  input logic [35:0][49:0] enq_pc,
  input logic [35:0] enq_ftq_tails,
  input logic enq_ftq_tails_checked,
  input logic [35:0] enq_crossing_rvi,
  input logic cacheable_enqueue_verified,
  input logic verified_redirect_cacheable,
  input logic redirect_cacheable_enqueue_verified,
  input logic [49:0] redirect_cacheable_pc,
  input logic verified_dual,
  input logic verified_stalled,
  input logic verified_full_stall,
  input logic near_capacity_mixed,
  input logic held_window_retired,
  input logic backend_can_accept,
  input logic decode_ready,
  input logic [7:0] decode_valid,
  input logic [7:0][54:0] decode_payload,
  input logic [7:0] decode_taken,
  input logic [7:0] decode_ftq_tails,
  input logic [7:0] decode_fault
);
  // At most 48 queued instructions and 8 registered output entries.
  typedef struct packed {
    logic [55:0] payload;
    logic [49:0] half_pc;
    logic [31:0] fetch_generation;
    logic [5:0] cases;
    logic cacheable;
    logic first_in_window;
    logic last_in_window;
    logic projected_ftq_tail;
    logic checked_ftq_tail;
    logic crossing_rvi;
  } entry_t;
  entry_t entries[64];
  entry_t last_accepted_entry, last_accepted_after;
  logic [5:0] head, tail;
  int unsigned count;
  int unsigned interrupted_prefix;
  logic stream_live, held_retirement_pending;
  logic held_base_matches;
  logic [6:0] held_next_enqueue_pointer;
  logic stream_matches;
  logic [5:0] completed_cases, pending_cases;
  logic crossed_owners, pending_owner_crossing;
  logic backend_was_blocked;
  logic released_cacheable_pair;
  logic [3:0] cacheable_pairs;
  logic [1:0] cacheable_ftq_progression;
  logic [1:0] accepted_cacheable_widths;
  logic accepted_same_block_mixed_batch;
  logic [2:0] accepted_cacheable_positions;
  logic [1:0] accepted_sequential_steps;
  logic accepted_mixed_sequential_pair;
  logic accepted_rvi_with_compressed_high_half;
  logic [1:0] accepted_ftq_tail_boundary;
  logic [1:0] accepted_checked_ftq_tail_boundary;
  logic accepted_tail_before_crossing_rvi;
  logic accepted_checked_tail_before_crossing_rvi;
  logic [31:0] fetch_generation;
  logic [7:0][128:0] cacheable_receipts;
  int unsigned mismatch_count;
  logic redirect_prefix_tracking;
  logic [3:0] redirect_prefix_enqueued, redirect_prefix_accepted;
  logic [49:0] redirect_prefix_next_pc;
  logic [3:0] redirect_prefix_enqueued_after;
  logic [49:0] redirect_prefix_pc_after;
  logic redirect_prefix_enqueue_matches, redirect_prefix_accepts_clean;

  wire [35:0] push_lanes = enqueue ? enq_lanes : '0;
  wire [7:0] pop_lanes = decode_ready ? decode_valid : '0;
  wire [31:0] push_count = $countones(push_lanes);
  wire [31:0] pop_count = $countones(pop_lanes);
  wire [31:0] hardware_count = int'(queue_occupancy) + $countones(decode_valid);
  wire [6:0] enqueue_pointer_sum = {1'b0, ibuffer_enqueue_pointer[5:0]} + 7'(push_count);
  wire enqueue_wraps = enqueue_pointer_sum >= 7'd48;
  wire [6:0] next_enqueue_pointer = {ibuffer_enqueue_pointer[6] ^ enqueue_wraps,
    6'(enqueue_wraps ? enqueue_pointer_sum - 7'd48 : enqueue_pointer_sum)};
  wire held_enqueue_verified = held_window_retired === 1'b1 && held_base_matches &&
    ibuffer_enqueue_pointer === held_next_enqueue_pointer;
  wire [5:0] enq_cases = {verified_redirect_cacheable === 1'b1,
    near_capacity_mixed === 1'b1, verified_full_stall === 1'b1,
    verified_stalled === 1'b1, verified_dual === 1'b1 && decode_ready === 1'b1, verified_dual === 1'b1};
  wire held_enqueue = enqueue && (|enq_cases[3:2]);
  wire redirect_cacheable_window_delivered = pending_cases[5] && stream_live && stream_matches;
  wire starts_redirect_prefix = verified_redirect_cacheable === 1'b1 && count == 0 && (|push_lanes);
  wire [4:0] redirect_prefix_accepted_after = {1'b0, redirect_prefix_accepted} + 5'(pop_count);
  wire redirect_cacheable_prefix_delivered = redirect_prefix_tracking && !flush && stream_live && stream_matches &&
    redirect_prefix_enqueued == 4'd8 && redirect_prefix_accepted_after >= 5'd8 && redirect_prefix_accepts_clean;

  always_comb begin : compare_redirect_prefix_enqueues
    redirect_prefix_enqueued_after = starts_redirect_prefix ? 4'd0 : redirect_prefix_enqueued;
    redirect_prefix_pc_after = starts_redirect_prefix ? redirect_cacheable_pc : redirect_prefix_next_pc;
    redirect_prefix_enqueue_matches = 1'b1;
    if (starts_redirect_prefix || redirect_prefix_tracking) begin
      for (int lane = 0; lane < 36; ++lane) begin
        if (push_lanes[lane] && redirect_prefix_enqueued_after < 4'd8) begin
          redirect_prefix_enqueue_matches &= redirect_cacheable_enqueue_verified === 1'b1 &&
            !$isunknown({redirect_prefix_pc_after, enq_pc[lane], enq_rvc[lane]}) &&
            enq_pc[lane] == redirect_prefix_pc_after;
          redirect_prefix_enqueued_after++;
          redirect_prefix_pc_after += enq_rvc[lane] ? 50'd1 : 50'd2;
        end
      end
    end
  end

  always_comb begin : compare_decode_batch
    entry_t expected, previous;
    logic [49:0] last_half_pc;
    logic [1:0] pair_widths;
    expected = '0;
    previous = last_accepted_entry;
    last_half_pc = '0;
    pair_widths = '0;
    stream_matches = !$isunknown({queue_occupancy, enqueue, push_lanes, decode_ready, decode_valid}) &&
      (!enqueue || (enq_lanes & ~valid_lanes) === '0) &&
      count == hardware_count && pop_count <= count && count + push_count - pop_count <= 56 &&
      (pop_lanes & (pop_lanes + 8'd1)) == '0 &&
      (!held_retirement_pending || held_enqueue_verified);
    completed_cases = '0;
    crossed_owners = 1'b0;
    released_cacheable_pair = 1'b0;
    cacheable_pairs = '0;
    cacheable_ftq_progression = '0;
    accepted_cacheable_widths = '0;
    accepted_same_block_mixed_batch = 1'b0;
    accepted_cacheable_positions = '0;
    accepted_sequential_steps = '0;
    accepted_mixed_sequential_pair = 1'b0;
    accepted_rvi_with_compressed_high_half = 1'b0;
    accepted_ftq_tail_boundary = '0;
    accepted_checked_ftq_tail_boundary = '0;
    accepted_tail_before_crossing_rvi = 1'b0;
    accepted_checked_tail_before_crossing_rvi = 1'b0;
    cacheable_receipts = '0;
    redirect_prefix_accepts_clean = 1'b1;
    for (int lane = 0; lane < 8; lane++) begin
      if (pop_lanes[lane]) begin
        expected = entries[6'(int'(head) + lane)];
        if (redirect_prefix_tracking && int'(redirect_prefix_accepted) + lane < 8)
          redirect_prefix_accepts_clean &= decode_fault[lane] === 1'b0;
        stream_matches &= !$isunknown(expected.payload) &&
          {decode_payload[lane], decode_taken[lane]} === expected.payload &&
          (!(expected.cases[0] || expected.cases[5]) || decode_fault[lane] === 1'b0);
        crossed_owners |= lane != 0 && previous.cases[0] && expected.cases[0] && !expected.first_in_window &&
          previous.payload[55:49] != expected.payload[55:49];
        if (expected.last_in_window)
          completed_cases |= expected.cases & {4'b1111, lane >= int'(interrupted_prefix), 1'b1};
        expected.cacheable &= decode_fault[lane] === 1'b0;
        expected.checked_ftq_tail &= decode_ftq_tails[lane] === expected.projected_ftq_tail;
        if (previous.cacheable && previous.projected_ftq_tail && expected.cacheable &&
            previous.fetch_generation == expected.fetch_generation &&
            previous.payload[55:49] != expected.payload[55:49]) begin
          accepted_ftq_tail_boundary[lane == 0] = 1'b1;
          accepted_tail_before_crossing_rvi |= !expected.first_in_window && expected.crossing_rvi;
          if (previous.checked_ftq_tail && expected.checked_ftq_tail) begin
            accepted_checked_ftq_tail_boundary[lane == 0] = 1'b1;
            accepted_checked_tail_before_crossing_rvi |= !expected.first_in_window && expected.crossing_rvi;
          end
        end
        cacheable_receipts[lane] = {expected.fetch_generation, expected.cacheable, expected.half_pc,
          expected.payload[55:49], expected.payload[38:0]};
        if (expected.cacheable) begin
          accepted_cacheable_widths[expected.payload[33]] = 1'b1;
          if (expected.half_pc[4:0] <= 5'd1) accepted_cacheable_positions[0] = 1'b1;
          else if (expected.half_pc[4:0] <= 5'd29) accepted_cacheable_positions[1] = 1'b1;
          else if (expected.half_pc[4:0] == 5'd30 || expected.payload[33])
            accepted_cacheable_positions[2] = 1'b1;
        end
        if (expected.cacheable && previous.cacheable && expected.fetch_generation == previous.fetch_generation &&
            expected.payload[55:49] == previous.payload[55:49] + 7'd1)
          cacheable_ftq_progression[expected.payload[54:49] == 6'd0] = 1'b1;
        if (expected.cacheable && previous.cacheable && !expected.first_in_window &&
            expected.fetch_generation == previous.fetch_generation &&
            previous.payload[55:49] == expected.payload[55:49] &&
            expected.half_pc == previous.half_pc + (previous.payload[33] ? 50'd1 : 50'd2)) begin
          pair_widths = {previous.payload[33], expected.payload[33]};
          accepted_same_block_mixed_batch |= lane != 0 && pair_widths[0] != pair_widths[1];
          last_half_pc = expected.half_pc + (expected.payload[33] ? 50'd0 : 50'd1);
          if (pair_widths[0] != pair_widths[1] || previous.half_pc[49:5] == last_half_pc[49:5])
            cacheable_pairs[pair_widths] = 1'b1;
          if (!previous.payload[0] && !expected.payload[0]) begin
            accepted_sequential_steps[0] |= !previous.payload[33];
            accepted_sequential_steps[1] |= &pair_widths;
            accepted_mixed_sequential_pair |= pair_widths[0] != pair_widths[1];
            accepted_rvi_with_compressed_high_half |= !previous.payload[33] &&
              previous.payload[18:17] != 2'b11;
          end
          if (lane != 0 && backend_was_blocked && lane < int'(interrupted_prefix))
            released_cacheable_pair = 1'b1;
        end
        previous = expected;
      end
    end
    last_accepted_after = previous;
  end

  // An IFU correction can leave older entries in IBuffer after FTQ restarts.
  always_ff @(posedge clock) begin
    if (reset) fetch_generation <= '0;
    else if (cfi_redirect_applied) fetch_generation <= fetch_generation + 32'd1;
  end

  always_ff @(posedge clock) begin
    if (reset || flush) begin
      redirect_prefix_tracking <= 1'b0;
      redirect_prefix_enqueued <= '0;
      redirect_prefix_accepted <= '0;
    end else if (starts_redirect_prefix || redirect_prefix_tracking) begin
      redirect_prefix_tracking <= stream_live && stream_matches && redirect_prefix_enqueue_matches &&
        redirect_prefix_accepts_clean && !redirect_cacheable_prefix_delivered;
      redirect_prefix_enqueued <= redirect_prefix_enqueued_after;
      redirect_prefix_accepted <= starts_redirect_prefix ? 4'd0 : 4'(redirect_prefix_accepted_after);
      redirect_prefix_next_pc <= redirect_prefix_pc_after;
    end
  end

  // Decode consumes only the previously registered entries, including on a bypass cycle.
  always_ff @(posedge clock) begin : track_enqueues_and_accepts
    int unsigned rank;
    if (reset || flush) begin
      head <= '0;
      tail <= '0;
      count <= 0;
      interrupted_prefix <= 0;
      stream_live <= 1'b1;
      held_retirement_pending <= 1'b0;
      last_accepted_entry <= '0;
      backend_was_blocked <= 1'b0;
      pending_cases <= '0;
      pending_owner_crossing <= 1'b0;
      if (reset) mismatch_count <= 0;
    end else if (stream_matches === 1'b1 && (stream_live || hardware_count == 0)) begin
      rank = 0;
      for (int lane = 0; lane < 36; lane++) begin
        if (push_lanes[lane]) begin
          entries[6'(int'(tail) + int'(rank))] <= {
            enq_ftq[lane], enq_foldpc[lane], enq_offset[lane], enq_rvc[lane], enq_data[lane], enq_taken[lane],
            enq_pc[lane], fetch_generation, enq_cases,
            cacheable_enqueue_verified === 1'b1 && !$isunknown(enq_pc[lane]),
            rank == 0, rank + 1 == push_count,
            enq_ftq_tails[lane] === 1'b1, enq_ftq_tails_checked === 1'b1, enq_crossing_rvi[lane] === 1'b1};
          rank++;
        end
      end
      head <= head + 6'(pop_count);
      tail <= tail + 6'(push_count);
      count <= count + push_count - pop_count;
      if (!decode_ready) interrupted_prefix <= count + push_count;
      else interrupted_prefix <= pop_count >= interrupted_prefix ? 0 : interrupted_prefix - pop_count;
      stream_live <= 1'b1;
      held_retirement_pending <= held_enqueue;
      if (held_enqueue) begin
        held_base_matches <= !$isunknown({ibuffer_enqueue_pointer, ifu_enqueue_base}) &&
          ibuffer_enqueue_pointer[5:0] < 6'd48 && ibuffer_enqueue_pointer[5:0] == ifu_enqueue_base;
        held_next_enqueue_pointer <= next_enqueue_pointer;
      end
      last_accepted_entry <= last_accepted_after;
      backend_was_blocked <= backend_can_accept === 1'b0;
      pending_cases <= completed_cases;
      pending_owner_crossing <= crossed_owners;
    end else begin
      if (stream_live) mismatch_count <= mismatch_count + 1'b1;
      head <= '0;
      tail <= '0;
      count <= 0;
      interrupted_prefix <= 0;
      stream_live <= 1'b0;
      held_retirement_pending <= 1'b0;
      last_accepted_entry <= '0;
      backend_was_blocked <= 1'b0;
      pending_cases <= '0;
      pending_owner_crossing <= 1'b0;
    end
  end

  covergroup frontend_ifu_dual_delivery_cg @(posedge clock);
    option.per_instance = 1;
    same_batch_cp: coverpoint pending_owner_crossing iff (!reset && !flush && stream_live && stream_matches) {
      bins decode_batch_accepts_verified_same_window_ftq_boundary = {1'b1};
    }
    completed_windows_cp: coverpoint pending_cases[4:0] iff (!reset && !flush && stream_live && stream_matches) {
      wildcard bins both_ftq_blocks_deliver_all_lanes_in_order = {5'b????1};
      wildcard bins ready_decode_accepts_all_lanes_without_backpressure = {5'b???1?};
      wildcard bins held_instruction_payload_delivers_all_lanes_once = {5'b??1??};
      wildcard bins complete_held_payload_delivers_all_lanes_once = {5'b?1???};
      wildcard bins maximum_mixed_window_delivers_all_lanes_in_order = {5'b1????};
    }
    cacheable_width_pairs_cp: coverpoint cacheable_pairs iff (!reset && !flush && stream_live && stream_matches) {
      wildcard bins consecutive_rvi_pair_in_one_cacheline = {4'b???1};
      wildcard bins cacheable_rvi_then_rvc_in_same_fetch_block = {4'b??1?};
      wildcard bins cacheable_rvc_then_rvi_in_same_fetch_block = {4'b?1??};
      wildcard bins consecutive_rvc_pair_in_one_cacheline = {4'b1???};
    }
    accepted_cacheable_width_cp: coverpoint accepted_cacheable_widths
      iff (!reset && !flush && stream_live && stream_matches) {
      wildcard bins verified_rvi_start_reaches_decode = {2'b?1};
      wildcard bins verified_rvc_start_reaches_decode = {2'b1?};
    }
    accepted_same_block_mixed_width_cp: coverpoint accepted_same_block_mixed_batch
      iff (!reset && !flush && stream_live && stream_matches) {
      bins verified_rvc_and_rvi_from_same_block_reach_one_decode_batch = {1'b1};
    }
    accepted_cacheable_position_cp: coverpoint accepted_cacheable_positions
      iff (!reset && !flush && stream_live && stream_matches) {
      wildcard bins valid_start_at_cacheline_head = {3'b??1};
      wildcard bins valid_start_at_cacheline_middle = {3'b?1?};
      wildcard bins complete_instruction_at_cacheline_tail = {3'b1??};
    }
    sequential_cacheable_step_cp: coverpoint accepted_sequential_steps
      iff (!reset && !flush && stream_live && stream_matches) {
      wildcard bins decode_advances_four_bytes_after_rvi = {2'b?1};
      wildcard bins decode_advances_two_bytes_between_rvc_starts = {2'b1?};
    }
    mixed_sequential_pair_cp: coverpoint accepted_mixed_sequential_pair
      iff (!reset && !flush && stream_live && stream_matches) {
      bins adjacent_different_widths_in_one_block_have_no_pc_gap = {1'b1};
    }
    verified_high_half_suppression_cp: coverpoint accepted_rvi_with_compressed_high_half
      iff (!reset && !flush && stream_live && stream_matches) {
      bins compressed_looking_rvi_high_half_does_not_reach_decode_separately = {1'b1};
    }
    cacheable_ftq_progression_cp:
      coverpoint cacheable_ftq_progression iff (!reset && !flush && stream_live && stream_matches) {
        wildcard bins adjacent_cacheable_ftq_owners_accept_in_order = {2'b?1};
        wildcard bins cacheable_ftq_index_wraps_and_epoch_flips_on_accept = {2'b1?};
      }
    cacheable_backend_recovery_cp: coverpoint released_cacheable_pair
      iff (!reset && !flush && stream_live && stream_matches) {
      bins backend_resumes_with_two_adjacent_instructions_already_queued = {1'b1};
    }
  endgroup

  frontend_ifu_dual_delivery_cg delivery_cov = new;

  covergroup frontend_ifu_decode_ftq_boundary_cg with function sample(
    logic [1:0] boundary, bit before_crossing_rvi,
    logic [1:0] checked_boundary, bit checked_before_crossing_rvi);
    option.per_instance = 1;
    ftq_tail_cp: coverpoint boundary {
      wildcard bins projected_ftq_tail_precedes_new_owner_in_same_decode_batch = {2'b?1};
      wildcard bins projected_ftq_tail_precedes_new_owner_in_later_decode_batch = {2'b1?};
    }
    crossing_rvi_cp: coverpoint before_crossing_rvi {
      bins projected_first_owner_tail_precedes_second_owner_crossing_rvi = {1'b1};
    }
    checked_ftq_tail_cp: coverpoint checked_boundary {
      wildcard bins actual_ftq_tail_reaches_decode_before_new_owner_in_same_batch = {2'b?1};
      wildcard bins actual_ftq_tail_reaches_decode_before_new_owner_in_later_batch = {2'b1?};
    }
    checked_crossing_rvi_cp: coverpoint checked_before_crossing_rvi {
      bins actual_first_owner_tail_reaches_decode_before_second_owner_crossing_rvi = {1'b1};
    }
  endgroup

  frontend_ifu_decode_ftq_boundary_cg decode_ftq_boundary_cov = new;

  always @(posedge clock) begin
    if (!reset && !flush && stream_live && stream_matches && |accepted_ftq_tail_boundary)
      decode_ftq_boundary_cov.sample(accepted_ftq_tail_boundary, accepted_tail_before_crossing_rvi,
        accepted_checked_ftq_tail_boundary, accepted_checked_tail_before_crossing_rvi);
  end
endmodule

module frontend_ftq_two_prefetch_funcov (
  input logic clock,
  input logic reset,
  input logic s0_fire,
  input logic [3:0] s0_layout,
  input logic [1:0] s0_software,
  input logic [1:0] s0_cross_line,
  input logic [1:0][49:0] s0_start_pc,
  input logic [1:0][49:0] s0_next_pc,
  input logic [1:0][6:0] s0_ftq,
  input logic meta_read_fire,
  input logic [1:0][7:0] meta_read_set,
  input logic meta_read_double,
  input logic s1_valid,
  input logic s1_flush,
  input logic s1_fire,
  input logic s1_need_meta,
  input logic s1_translation_ready,
  input logic [1:0] s1_sram_valid,
  input logic [3:0] s1_layout,
  input logic [1:0] s1_software,
  input logic [1:0][49:0] s1_start_pc,
  input logic [1:0][49:0] s1_next_pc,
  input logic [1:0][6:0] s1_ftq,
  input logic [1:0][49:0] s1_read_pc,
  input logic [1:0][7:0] s1_read_set,
  input logic s1_read_double,
  input logic [1:0][3:0][69:0] sram_entries,
  input logic refill_valid,
  input logic refill_corrupt,
  input logic [7:0] refill_set,
  input logic [35:0] refill_tag,
  input logic [3:0] refill_waymask,
  input logic [31:0] refill_rvc_map,
  input logic [38:0] s1_attributes,
  input logic write_pair,
  input logic [1:0][6:0] write_ftq,
  input logic [1:0][128:0] write_entries,
  input logic [5:0] write_ptr,
  input logic [6:0] tail_ftq,
  input logic waylookup_flush,
  input logic [31:0][128:0] waylookup_entries
);
  localparam logic [3:0] SAME_LINE = 4'b0001;
  localparam logic [3:0] OVERLAP_FIRST = 4'b0010;
  localparam logic [3:0] OVERLAP_SECOND = 4'b0100;
  localparam logic [3:0] INTERLEAVE = 4'b1000;

  typedef struct packed {
    logic valid;
    logic [35:0] tag;
    logic [31:0] rvc_map;
    logic code;
  } sram_entry_t;

  typedef struct packed {
    logic [3:0] waymask;
    logic [31:0] rvc_map;
    logic code;
  } metadata_t;

  typedef struct packed {
    logic [38:0] attributes;
    logic [7:0] second_set;
    logic [36:0] second_metadata;
    logic [7:0] first_set;
    logic [36:0] first_metadata;
  } waylookup_entry_t;

  logic [3:0] address_layout;
  logic [1:0][49:0] read_pc, saved_read_pc;
  logic [1:0][7:0] read_set, saved_read_set;
  logic read_double, saved_double;
  logic issue_checked, paired_fdip;
  logic pending, read_inflight, read_returned;
  logic [3:0] saved_layout;
  logic [1:0][49:0] saved_start_pc, saved_next_pc;
  logic [1:0][6:0] saved_ftq;
  logic [35:0] held_pTag;
  logic [1:0][36:0] held_metadata, expected_metadata;
  logic s1_matches, replay_fire, sram_return, write_checked, check_second_metadata;
  logic [1:0][128:0] expected_entries, committed_entries;
  logic [3:0] committed_layout;
  logic [5:0] committed_ptr;
  logic [6:0] committed_tail;
  logic commit_pending, committed_second_metadata, commit_checked;
  logic [4:0] committed_second_slot;

  function automatic logic entry_matches(
    input waylookup_entry_t actual_entry,
    input waylookup_entry_t expected_entry,
    input logic second_metadata_valid
  );
    return actual_entry.attributes == expected_entry.attributes &&
      actual_entry.first_set == expected_entry.first_set &&
      actual_entry.second_set == expected_entry.second_set &&
      actual_entry.first_metadata == expected_entry.first_metadata &&
      (!second_metadata_valid || actual_entry.second_metadata == expected_entry.second_metadata);
  endfunction

  always_comb begin
    address_layout = '0;
    if (!$isunknown({s0_start_pc, s0_cross_line}) && s0_start_pc[0][49:11] == s0_start_pc[1][49:11]) begin
      if (s0_start_pc[0][49:5] == s0_start_pc[1][49:5])
        address_layout = SAME_LINE;
      else if (s0_cross_line == 2'b01 && s0_next_pc[0][49:5] == s0_start_pc[1][49:5])
        address_layout = OVERLAP_FIRST;
      else if (s0_cross_line == 2'b10 && s0_next_pc[1][49:5] == s0_start_pc[0][49:5])
        address_layout = OVERLAP_SECOND;
      else if (s0_cross_line == 2'b00 && s0_start_pc[0][5] != s0_start_pc[1][5])
        address_layout = INTERLEAVE;
    end
    read_pc = {s0_next_pc[0], s0_start_pc[0]};
    if (address_layout == OVERLAP_SECOND)
      read_pc = {s0_next_pc[1], s0_start_pc[1]};
    else if (address_layout == INTERLEAVE)
      read_pc[1] = s0_start_pc[1];
    read_set = {read_pc[1][12:5], read_pc[0][12:5]};
    read_double = address_layout != SAME_LINE || (|s0_cross_line);
  end

  assign issue_checked = !reset && !s1_flush && s0_fire && !s1_need_meta && meta_read_fire &&
    address_layout != 4'd0 && address_layout == s0_layout && meta_read_double == read_double &&
    meta_read_set[0] == read_set[0] && (!read_double || meta_read_set[1] == read_set[1]);
  assign paired_fdip = s0_software == 2'b00 && s0_ftq[1] == s0_ftq[0] + 7'd1 &&
    s0_next_pc[0] == s0_start_pc[0] + 50'd32 && s0_next_pc[1] == s0_start_pc[1] + 50'd32;
  assign s1_matches = pending && s1_valid && !s1_flush && s1_software == 2'b00 &&
    s1_layout == saved_layout && s1_ftq == saved_ftq && s1_start_pc == saved_start_pc &&
    s1_next_pc == saved_next_pc && s1_read_pc == saved_read_pc &&
    s1_read_set == saved_read_set && s1_read_double == saved_double;
  assign replay_fire = s1_need_meta && meta_read_fire;
  assign sram_return = s1_matches && read_inflight && s1_translation_ready &&
    s1_sram_valid[0] && (!saved_double || s1_sram_valid[1]);

  // SRAM returns the registered read. Refill can update that result on the same edge or while S1 waits.
  always_comb begin
    for (int port = 0; port < 2; port++) begin
      sram_entry_t entry;
      metadata_t from_sram, base, replaced;
      logic selected;
      from_sram = '0;
      for (int way = 0; way < 4; way++) begin
        entry = sram_entries[port][way];
        selected = entry.valid && entry.tag == s1_attributes[38:3];
        from_sram.waymask[way] = selected;
        from_sram.rvc_map |= entry.rvc_map & {32{selected}};
        from_sram.code |= entry.code & selected;
      end
      base = sram_return ? from_sram : held_metadata[port];
      replaced = base;
      replaced.waymask = base.waymask == refill_waymask ? 4'b0 : base.waymask;
      expected_metadata[port] = refill_valid && !refill_corrupt && refill_set == saved_read_set[port]
        ? (refill_tag == s1_attributes[38:3] ? {refill_waymask, refill_rvc_map, ^{refill_tag, refill_rvc_map}} :
            replaced)
        : base;
    end
  end

  always_comb begin
    logic [1:0][36:0] first_metadata, second_metadata;
    first_metadata[0] = saved_layout == OVERLAP_SECOND ? expected_metadata[1] : expected_metadata[0];
    first_metadata[1] = (saved_layout == SAME_LINE || saved_layout == OVERLAP_SECOND)
      ? expected_metadata[0] : expected_metadata[1];
    second_metadata[0] = (saved_layout == OVERLAP_SECOND || saved_layout == INTERLEAVE)
      ? '0 : expected_metadata[1];
    second_metadata[1] = (saved_layout == OVERLAP_FIRST || saved_layout == INTERLEAVE)
      ? '0 : expected_metadata[1];
    for (int block = 0; block < 2; block++)
      expected_entries[block] = {s1_attributes, saved_next_pc[block][12:5], second_metadata[block],
        saved_start_pc[block][12:5], first_metadata[block]};
  end

  assign check_second_metadata = saved_layout != SAME_LINE || saved_double;
  assign write_checked = !reset && !waylookup_flush && s1_matches && write_pair &&
    !s1_need_meta && !refill_valid && s1_translation_ready &&
    (sram_return || (read_returned && held_pTag == s1_attributes[38:3])) && write_ftq == saved_ftq &&
    entry_matches(write_entries[0], expected_entries[0], check_second_metadata) &&
    entry_matches(write_entries[1], expected_entries[1], check_second_metadata);
  assign committed_second_slot = committed_ptr[4:0] + 5'd1;
  assign commit_checked = !reset && commit_pending && write_ptr == committed_ptr + 6'd2 &&
    tail_ftq == committed_tail &&
    entry_matches(waylookup_entries[committed_ptr[4:0]], committed_entries[0], committed_second_metadata) &&
    entry_matches(waylookup_entries[committed_second_slot], committed_entries[1], committed_second_metadata);

  always_ff @(posedge clock) begin
    if (reset) begin
      pending <= 1'b0;
      read_inflight <= 1'b0;
      read_returned <= 1'b0;
      commit_pending <= 1'b0;
    end else begin
      if (s1_matches && !s1_fire) begin
        read_inflight <= replay_fire;
        if (replay_fire) begin
          pending <= meta_read_double == saved_double && meta_read_set[0] == saved_read_set[0] &&
            (!saved_double || meta_read_set[1] == saved_read_set[1]);
          read_returned <= 1'b0;
        end else if (sram_return || read_returned) begin
          read_returned <= sram_return || held_pTag == s1_attributes[38:3];
          held_pTag <= s1_attributes[38:3];
          held_metadata <= expected_metadata;
        end
      end else begin
        pending <= 1'b0;
        read_inflight <= 1'b0;
        read_returned <= 1'b0;
      end
      if (s0_fire) begin
        pending <= issue_checked && paired_fdip;
        read_inflight <= issue_checked && paired_fdip;
        read_returned <= 1'b0;
        saved_layout <= address_layout;
        saved_start_pc <= s0_start_pc;
        saved_next_pc <= s0_next_pc;
        saved_ftq <= s0_ftq;
        saved_read_pc <= read_pc;
        saved_read_set <= read_set;
        saved_double <= read_double;
      end
      commit_pending <= write_checked;
      if (write_checked) begin
        committed_layout <= saved_layout;
        committed_ptr <= write_ptr;
        committed_tail <= saved_ftq[1];
        committed_entries <= expected_entries;
        committed_second_metadata <= check_second_metadata;
      end
    end
  end

  covergroup prefetch_layout_cg @(posedge clock);
    option.per_instance = 1;
    prefetch_layout_cp: coverpoint address_layout iff (issue_checked) {
      bins two_prefetch_blocks_in_same_line = {SAME_LINE};
      bins two_prefetch_blocks_overlap_first_layout = {OVERLAP_FIRST};
      bins two_prefetch_blocks_overlap_second_layout = {OVERLAP_SECOND};
      bins two_prefetch_blocks_interleave = {INTERLEAVE};
    }
    waylookup_layout_cp: coverpoint committed_layout iff (commit_checked) {
      bins same_line_metadata_reused = {SAME_LINE};
      bins first_block_next_line_metadata_reused = {OVERLAP_FIRST};
      bins second_block_next_line_metadata_reused = {OVERLAP_SECOND};
      bins interleaved_metadata_written_in_ftq_order = {INTERLEAVE};
    }
  endgroup

  prefetch_layout_cg prefetch_layout_coverage = new;

  // The source coverage samples the prefetch handshake and case directly. This
  // point does not require
  // metadata return, SRAM matching, or WayLookup write completion.
  covergroup two_prefetch_layout_cg @(posedge clock);
    option.per_instance = 1;
    prefetch_layout_cp: coverpoint s0_layout iff (!reset && s0_fire) {
      bins same_line = {SAME_LINE};
      bins overlap1 = {OVERLAP_FIRST};
      bins overlap2 = {OVERLAP_SECOND};
      bins interleave = {INTERLEAVE};
    }
  endgroup

  two_prefetch_layout_cg two_prefetch_layout_cov = new;
endmodule

module frontend_ftq_training_funcov (
  input logic clock,
  input logic reset,
  input logic train_fire,
  input logic [6:0] train_ftq,
  input logic [48:0] train_start_pc,
  input logic [7:0] branch_valid,
  input logic [7:0][59:0] branch_payload,
  input logic backend_redirect,
  input logic [6:0] redirect_ftq,
  input logic cache_valid,
  input logic [6:0] cache_ftq,
  input logic [48:0] cache_start_pc,
  input logic [7:0] cache_branch_valid,
  input logic [7:0][59:0] cache_branch_payload,
  input logic bpu_valid,
  input logic bpu_ready,
  input logic [48:0] bpu_start_pc,
  input logic [7:0] bpu_branch_valid,
  input logic [7:0][59:0] bpu_branch_payload
);
  typedef struct packed {
    logic [48:0] target;
    logic taken;
    logic [4:0] position;
    logic [3:0] attribute;
    logic mispredict;
  } training_branch_t;

  function automatic logic ftq_after(input logic [6:0] lhs, rhs);
    return (lhs[6] ^ rhs[6]) ^ (lhs[5:0] > rhs[5:0]);
  endfunction

  training_branch_t [7:0] branches;
  assign branches = branch_payload;
  logic input_known;
  logic [7:0] preserve_branch;
  logic younger_branch_present, tied_branch_masked;
  logic previous_redirect;
  logic [6:0] previous_redirect_ftq;
  logic pending;
  logic just_registered, stalled, canceled;
  logic expected_younger, expected_tie;
  logic [6:0] expected_ftq;
  logic [48:0] expected_start_pc;
  logic [7:0] expected_valid;
  logic [7:0][59:0] expected_payload;
  logic cache_matches, bpu_matches;

  wire cache_flush = backend_redirect && cache_valid && ftq_after(cache_ftq, redirect_ftq);
  wire input_canceled = (backend_redirect && ftq_after(train_ftq, redirect_ftq)) ||
    (previous_redirect && ftq_after(train_ftq, previous_redirect_ftq));
  wire bpu_fire = bpu_valid && bpu_ready;
  wire qualifies_input = train_fire && input_known && (younger_branch_present || tied_branch_masked) &&
    cache_flush === 1'b0 && input_canceled === 1'b0 && (!cache_valid || bpu_fire);
  wire owned_cache = pending && cache_matches === 1'b1;
  wire owned_bpu_presentation = owned_cache && cache_flush === 1'b0 && bpu_valid && bpu_matches;
  wire verified_training_accept = owned_bpu_presentation && bpu_ready;

  always_comb begin
    logic mispredict_present;
    logic [4:0] first_position;
    int first_index;
    mispredict_present = 1'b0;
    first_position = 5'd31;
    first_index = 0;
    input_known = !$isunknown({train_ftq, train_start_pc, branch_valid});
    for (int index = 0; index < 8; ++index) begin
      if (branch_valid[index]) begin
        input_known &= !$isunknown(branches[index]);
        // CompareMatrix orders equal positions by descending slot index.
        if (branches[index].mispredict && (!mispredict_present || branches[index].position <= first_position)) begin
          first_position = branches[index].position;
          first_index = index;
          mispredict_present = 1'b1;
        end
      end
    end

    younger_branch_present = 1'b0;
    tied_branch_masked = 1'b0;
    cache_matches = cache_valid && {cache_ftq, cache_start_pc, cache_branch_valid} ==
      {expected_ftq, expected_start_pc, expected_valid};
    bpu_matches = {bpu_start_pc, bpu_branch_valid} == {expected_start_pc, expected_valid};
    for (int index = 0; index < 8; ++index) begin
      preserve_branch[index] = branch_valid[index] &&
        (!mispredict_present || branches[index].position < first_position ||
         (branches[index].position == first_position && index >= first_index));
      if (mispredict_present && branch_valid[index]) begin
        younger_branch_present |= branches[index].position > first_position;
        tied_branch_masked |= branches[index].position == first_position && index < first_index;
      end
      if (expected_valid[index]) begin
        cache_matches &= cache_branch_payload[index] == expected_payload[index];
        bpu_matches &= bpu_branch_payload[index] == expected_payload[index];
      end
    end
  end

  always_ff @(posedge clock) begin
    if (reset) begin
      previous_redirect <= 1'b0;
      pending <= 1'b0;
      just_registered <= 1'b0;
      stalled <= 1'b0;
      canceled <= 1'b0;
    end else begin
      previous_redirect <= backend_redirect;
      if (backend_redirect) previous_redirect_ftq <= redirect_ftq;
      just_registered <= qualifies_input === 1'b1;
      canceled <= owned_cache && cache_flush === 1'b1 && bpu_valid === 1'b0;

      if (qualifies_input === 1'b1) begin
        pending <= 1'b1;
        stalled <= 1'b0;
        expected_younger <= younger_branch_present;
        expected_tie <= tied_branch_masked;
        expected_ftq <= train_ftq;
        expected_start_pc <= train_start_pc;
        expected_valid <= preserve_branch;
        expected_payload <= branch_payload;
      end else if (owned_bpu_presentation === 1'b1 && bpu_ready === 1'b0 && !train_fire) begin
        stalled <= 1'b1;
      end else begin
        pending <= 1'b0;
        stalled <= 1'b0;
      end
    end
  end

  covergroup frontend_ftq_training_cg @(posedge clock);
    option.per_instance = 1;
    first_mispredict_mask_cp: coverpoint (just_registered && owned_cache && expected_younger) iff (!reset) {
      bins training_retains_first_mispredict_and_suppresses_younger_branches = {1'b1};
    }
    tied_mispredict_cp: coverpoint (just_registered && owned_cache && expected_tie) iff (!reset) {
      bins same_position_uses_resolve_slot_priority = {1'b1};
    }
    mask_at_bpu_cp: coverpoint stalled iff (!reset && verified_training_accept && expected_younger) {
      bins bpu_accepts_owned_masked_training_packet = {1'b0};
      bins bpu_accepts_owned_masked_training_packet_after_stall = {1'b1};
    }
    canceled_packet_cp: coverpoint (canceled && !cache_valid && !bpu_valid) iff (!reset) {
      bins redirect_removes_masked_younger_training_before_bpu_accept = {1'b1};
    }
  endgroup

  frontend_ftq_training_cg training_cov = new;
endmodule
