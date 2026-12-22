module frontend_ifu_cacheable_pipeline_funcov (
  input logic clock,
  input logic reset,
  input logic main_response_complete,
  input logic main_bpu_flush,
  input logic main_redirect_flush,
  input logic req_valid,
  input logic req_ready,
  input logic s0_fire,
  input logic s0_flush,
  input logic backend_redirect,
  input logic wb_redirect,
  input logic uncache_redirect,
  input logic bpu_flush,
  input logic [6:0] bpu_flush_ptr,
  input logic s0_bpu_flush,
  input logic s0_saved_half,
  input logic [69:0] req_first,
  input logic [69:0] req_second,
  input logic [63:0] req_ranges,
  input logic [31:0] req_maybe_rvc,
  input logic [31:0] boundary_maybe_rvc,
  input logic [31:0] boundary_raw_block_select,
  input logic [31:0] boundary_raw_valid,
  input logic [31:0] boundary_raw_rvc,
  input logic [31:0][4:0] boundary_raw_index,
  input logic boundary_first_is_saved_half,
  input logic boundary_first_is_rvc,
  input logic boundary_first_end_half,
  input logic boundary_total_end_half,
  input logic req_cacheable,
  input logic [52:0] req_first_protection,
  input logic [2:0] req_second_exception,
  input logic [511:0] req_first_data,
  input logic [511:0] req_second_data,
  input logic s1_valid,
  input logic s1_ready,
  input logic s1_fire,
  input logic s1_flush,
  input logic s1_uncache,
  input logic [52:0] s1_first_protection,
  input logic s1_first_corrupt,
  input logic s1_use_uncache,
  input logic [2:0] s1_exception,
  input logic [2:0] s1_second_exception,
  input logic [31:0] s1_predicted_lanes,
  input logic [31:0] s1_invalid_taken_lanes,
  input logic s1_saved_half,
  input logic [49:0] s1_saved_half_pc,
  input logic [15:0] s1_saved_half_data,
  input logic s1_total_end_half,
  input logic [49:0] s1_tail_half_pc,
  input logic [15:0] s1_tail_half_data,
  input logic s1_first_invalid_taken,
  input logic [31:0] s1_instruction_ends,
  input logic [6:0] s1_instruction_count,
  input logic [69:0] s1_first,
  input logic [69:0] s1_second,
  input logic [63:0] s1_ranges,
  input logic [511:0] s1_first_data,
  input logic [511:0] s1_second_data,
  input logic [5:0] s1_data_enqueue_ptr,
  input logic [5:0] s1_valid_enqueue_ptr,
  input logic [35:0] s1_aligned_valid,
  input logic [34:0][4:0] s1_aligned_index,
  input logic [34:0][86:0] s1_aligned_payload,
  input logic s2_valid,
  input logic s2_ready,
  input logic s2_flush,
  input logic [52:0] s2_first_protection,
  input logic s2_use_uncache,
  input logic uncache_req_valid,
  input logic uncache_req_ready,
  input logic [2:0] s2_exception,
  input logic [6:0] s2_instruction_count,
  input logic [5:0] s2_previous_enqueue_ptr,
  input logic [1:0] s2_output_shift,
  input logic [69:0] s2_first,
  input logic [69:0] s2_second,
  input logic [35:0] s2_aligned_valid,
  input logic checker_predecode_available,
  input logic [35:0] checker_predecode_valid,
  input logic [34:0][88:0] s2_aligned_payload,
  input logic [34:0][4:0] s2_aligned_end,
  input logic output_fire,
  input logic output_valid,
  input logic [2:0] output_exception,
  input logic [35:0] output_valid_lanes,
  input logic [35:0] output_enq_enable,
  input logic [6:0] output_first_ftq,
  input logic [35:0] output_exception_mask,
  input logic [35:0] output_checked_lanes
);

  typedef struct packed {
    logic valid;
    logic [6:0] ftq;
    logic [49:0] pc;
    logic taken;
    logic [4:0] taken_offset;
    logic [5:0] size;
  } block_t;

  typedef struct packed {
    block_t first;
    block_t second;
    logic [63:0] ranges;
  } metadata_t;

  typedef enum logic [2:0] {SINGLE_BLOCK, DUAL_BLOCK, CROSSES_LINE,
    STITCHES_SAVED_HALF, STITCHES_PREVIOUS_PAGE} early_shape_t;
  typedef enum logic [1:0] {COMPRESSED, FULL_WIDTH, STITCHED} early_width_t;
  typedef enum logic [1:0] {NOT_TAKEN, PREDICTED_TAKEN, INVALID_TAKEN, NON_CFI_TAKEN} early_prediction_t;
  typedef struct packed {
    logic valid;
    early_shape_t shape;
    early_width_t width;
    early_prediction_t prediction;
  } early_lane_t;

  typedef struct packed {
    logic [49:0] pc;
    logic [31:0] data;
    logic rvc;
    logic second;
    logic spans_blocks;
    logic [1:0] branch_type;
    logic [1:0] ras_action;
  } aligned_lane_t;

  typedef struct packed {
    logic [46:0] half_paddr;
    logic pmp_mmio;
    logic [1:0] pbmt;
    logic [2:0] exception;
  } protection_t;

  wire block_t request_first = req_first;
  wire block_t request_second = req_second;
  wire block_t stage1_first = s1_first;
  wire block_t stage1_second = s1_second;
  wire block_t stage2_first = s2_first;
  wire block_t stage2_second = s2_second;
  wire protection_t request_protection = req_first_protection;
  wire protection_t stage1_protection = s1_first_protection;
  wire protection_t stage2_protection = s2_first_protection;
  wire metadata_t request_meta = {
    request_first, request_second.valid ? request_second : 70'b0, req_ranges
  };
  wire metadata_t stage1_meta = {
    stage1_first, stage1_second.valid ? stage1_second : 70'b0, s1_ranges
  };
  wire [1259:0] request_payload = {
    request_meta, req_maybe_rvc, req_first_data, request_second.valid ? req_second_data : 512'b0
  };
  wire [1227:0] stage1_payload = {
    stage1_meta, s1_first_data, stage1_second.valid ? s1_second_data : 512'b0
  };
  wire [139:0] stage2_blocks = {
    stage2_first, stage2_second.valid ? stage2_second : 70'b0
  };

  logic previous_accept;
  logic previous_ftq_ptr_valid;
  logic [6:0] previous_ftq_ptr;
  logic accepted_outside_bpu_flush;
  logic canceled_dual_pending, retain_older_s1;
  metadata_t older_s1_meta;
  logic previous_cacheable_transfer;
  logic had_accept;
  logic gapped_accept;
  metadata_t accepted_meta;
  logic accepted_cacheable;
  logic last_verified_transfer_valid;
  logic [1227:0] last_verified_transfer_payload;
  logic request_stalled;
  logic [1259:0] stalled_request_payload;
  logic s1_stalled;
  logic [1227:0] stalled_s1_payload;
  logic s1_transfer;
  logic first_fault_pending;
  logic truncation_pending;
  logic invalid_taken_fault_pending;
  logic [139:0] transferred_blocks;
  logic [2:0] transferred_exception;
  logic [2:0] start_regions;
  logic [1:0] start_alignments;
  logic [63:0] block_sizes;
  logic [1:0] s1_widths;
  logic [1:0] s2_widths;
  logic s1_widths_valid;
  logic s2_widths_valid;
  early_lane_t [31:0] ingress_lanes;
  early_lane_t [31:0] s1_lanes;
  logic [31:0] expected_ingress_taken;
  logic [31:0] expected_ingress_invalid;
  logic [31:0] expected_s1_taken;
  logic [31:0] expected_s1_invalid;
  logic [31:0] expected_s1_ends;
  logic [31:0] expected_s1_starts;
  logic s1_boundary_verified;
  logic s1_suppresses_compressed_looking_high_half;
  logic [1227:0] ingress_s1_payload;
  logic ingress_s1_valid;
  logic ingress_saved_half;
  logic [65:0] ingress_saved_payload;
  logic tail_waiting_for_successor;
  logic tail_successor_pending;
  logic tail_completion_owned;
  logic [65:0] saved_tail_payload;
  logic [56:0] saved_tail_head;
  logic aligned_s1_checked, aligned_s2_owned, aligned_s2_checked;
  logic s1_all_non_cfi;
  logic [5:0] transferred_enqueue_ptr;
  logic [35:0] transferred_valid;
  logic [1:0] transferred_excluded_halfwords;
  logic [34:0][88:0] expected_s1_aligned_payload, transferred_lanes;
  logic [34:0][4:0] expected_s1_aligned_end, transferred_aligned_end;
  logic [34:0] expected_s1_second_source, transferred_second_source;
  logic [3:0] delivered_branch_types, witnessed_branch_types;
  logic [1:0] delivered_ras_actions, witnessed_ras_actions;
  logic [2:0][1:0] delivered_indirect_forms;
  protection_t accepted_protection, transferred_protection;
  logic s1_route_pending, s1_route_held;
  logic s2_route_pending, s2_route_was_held;

  wire icache_response_fire = req_valid && req_ready && s0_fire && !s0_flush;
  wire accepts_icache = icache_response_fire && !$isunknown(request_payload);
  wire icache_stalled = req_valid && !req_ready && !s0_flush;
  wire s1_held = s1_valid && !s1_ready && !s1_flush;
  // MainPipe suppresses req_valid before a canceled response reaches IFU.
  wire main_suppressed = main_response_complete && !req_valid && !s0_fire;
  wire bpu_blocked = main_suppressed && main_bpu_flush && !main_redirect_flush;
  wire backend_blocked = main_suppressed && main_redirect_flush && backend_redirect;
  wire ingress_canceled = bpu_blocked || backend_blocked;
  wire flush_blocks_response = req_valid && req_ready && s0_flush && !s0_fire;
  wire metadata_transferred = previous_accept && s1_valid && !s1_flush &&
    stage1_meta == accepted_meta;
  wire registered_s2 = s1_transfer && s2_valid && !s2_flush &&
    stage2_blocks == transferred_blocks;
  wire cacheable_s1 = s1_valid && !s1_uncache && s1_exception == 3'b0;
  wire cacheable_metadata_transferred = metadata_transferred && accepted_cacheable &&
    cacheable_s1 && stage1_first.valid && (!stage1_second.valid || s1_second_exception == 3'd0);
  function automatic logic ftq_ptr_progresses(input logic [6:0] previous, input logic [6:0] current);
    return (current[6] == previous[6] && {1'b0, current[5:0]} == {1'b0, previous[5:0]} + 7'd1) ||
      (current[6] != previous[6] && current[5:0] < previous[5:0]);
  endfunction
  wire ftq_progression_observed = cacheable_metadata_transferred &&
    ((previous_ftq_ptr_valid && ftq_ptr_progresses(previous_ftq_ptr, stage1_first.ftq)) ||
     (stage1_second.valid && ftq_ptr_progresses(stage1_first.ftq, stage1_second.ftq)));
  wire [31:0] raw_instruction_ends = s1_instruction_ends & s1_ranges[31:0];
  wire first_invalid_taken_clips_dual_window = cacheable_s1 && s1_fire && !s1_flush && !s2_flush &&
    stage1_second.valid && s1_first_invalid_taken && !$isunknown({raw_instruction_ends, s1_ranges[63:32]}) &&
    |(raw_instruction_ends & s1_ranges[63:32]) && |(raw_instruction_ends & ~s1_ranges[63:32]) &&
    s1_instruction_count == 7'($countones(raw_instruction_ends & s1_ranges[63:32]));
  wire first_fault_transfer = s1_fire && !s1_flush && !s2_flush && !s1_uncache && stage1_first.valid &&
    (s1_exception inside {3'd1, 3'd2, 3'd3, 3'd5}) &&
    !$isunknown({stage1_meta.first, stage1_meta.second});
  wire multi_candidate_fetch_fault = first_fault_transfer && !$isunknown(raw_instruction_ends) &&
    $countones(raw_instruction_ends) > 1;
  wire invalid_taken_with_fetch_fault = s1_fire && !s1_flush && !s2_flush && !s1_uncache &&
    stage1_first.valid && stage1_first.taken && s1_first_invalid_taken &&
    s1_exception inside {3'd1, 3'd3, 3'd5} &&
    !$isunknown({stage1_meta.first, stage1_meta.second});
  wire bpu_matches_first = bpu_flush_ptr[6] ^ request_first.ftq[6] ^
    (bpu_flush_ptr[5:0] <= request_first.ftq[5:0]);
  wire bpu_matches_second = bpu_flush_ptr[6] ^ request_second.ftq[6] ^
    (bpu_flush_ptr[5:0] <= request_second.ftq[5:0]);
  wire [35:0] output_lanes = output_valid_lanes & output_enq_enable;
  wire owned_aligned_delivery = output_fire && output_exception == 3'd0 && aligned_s2_checked &&
    (|output_lanes) && (output_lanes & ~(transferred_valid & output_checked_lanes)) == '0;
  wire [35:0] first_output_lane = 36'b1 << s2_output_shift;
  wire owned_first_fault_delivery = s2_valid && !s2_flush &&
    stage2_blocks == transferred_blocks && s2_exception == transferred_exception &&
    s2_instruction_count == 7'd1 && output_fire && output_exception == transferred_exception &&
    output_valid_lanes == first_output_lane && output_enq_enable == first_output_lane &&
    output_exception_mask == first_output_lane && output_first_ftq == stage2_first.ftq;
  wire starts_uncache_route = icache_response_fire && request_first.valid && !request_second.valid &&
    !$isunknown({request_meta, request_protection.pmp_mmio, request_protection.pbmt, request_protection.exception}) &&
    request_protection.pbmt inside {2'd0, 2'd1, 2'd2} &&
    (request_protection.pmp_mmio || request_protection.pbmt != 2'd0);
  wire [2:0] expected_s1_route_exception = accepted_protection.exception != 3'd0 ?
    accepted_protection.exception : (s1_first_corrupt ? 3'd5 : 3'd0);
  wire s1_route_matches = s1_route_pending && s1_valid && !s1_flush &&
    stage1_meta == accepted_meta &&
    {stage1_protection.pmp_mmio, stage1_protection.pbmt, stage1_protection.exception} ==
    {accepted_protection.pmp_mmio, accepted_protection.pbmt, accepted_protection.exception} &&
    (expected_s1_route_exception != 3'd0 || stage1_protection.half_paddr == accepted_protection.half_paddr) &&
    s1_exception == expected_s1_route_exception && s1_use_uncache == (expected_s1_route_exception == 3'd0);
  wire s2_route_matches = s2_route_pending && s2_valid && !s2_flush &&
    stage2_blocks == transferred_blocks &&
    {stage2_protection.pmp_mmio, stage2_protection.pbmt, stage2_protection.exception} ==
    {transferred_protection.pmp_mmio, transferred_protection.pbmt, transferred_protection.exception} &&
    (transferred_protection.exception != 3'd0 || stage2_protection.half_paddr == transferred_protection.half_paddr) &&
    s2_exception == transferred_protection.exception &&
    s2_use_uncache == (transferred_protection.exception == 3'd0);
  wire uncached_route_issues = s2_route_matches && s2_use_uncache &&
    output_valid === 1'b0 && uncache_req_valid && uncache_req_ready;
  wire uncache_route_reports_fault = s2_route_matches && !s2_use_uncache &&
    uncache_req_valid === 1'b0 && owned_first_fault_delivery;
  wire ordered_uncache_route = transferred_protection.pmp_mmio || transferred_protection.pbmt == 2'd2;
  wire [31:0] raw_starts = boundary_raw_valid & req_ranges[31:0] &
    (s0_saved_half ? 32'hfffffffe : 32'hffffffff);
  wire input_has_rvc = |(raw_starts & boundary_raw_rvc);
  wire input_has_rvi = |(raw_starts & ~boundary_raw_rvc);
  wire [1:0] input_widths = {input_has_rvc, input_has_rvi | s0_saved_half};
  wire input_widths_known = !$isunknown({raw_starts, boundary_raw_rvc & raw_starts, s0_saved_half});
  wire [2:0] redirects = {backend_redirect, wb_redirect, uncache_redirect};
  wire [3:0] ingress_redirects = {bpu_blocked, redirects};
  wire [31:0] ingress_starts = boundary_raw_valid & req_ranges[31:0];
  wire [31:0] ingress_first_starts = boundary_raw_valid & req_ranges[63:32];
  wire ingress_bytes_known = req_cacheable &&
    (!request_second.valid || req_second_exception == 3'd0) &&
    !$isunknown({request_payload, ingress_starts, ingress_first_starts,
      boundary_raw_block_select, boundary_raw_rvc, s0_saved_half, boundary_first_end_half, boundary_total_end_half}) &&
    (req_ranges[31:0] & (req_ranges[31:0] + 32'd1)) == '0 &&
    (req_ranges[63:32] & (req_ranges[63:32] + 32'd1)) == '0 &&
    (req_ranges[63:32] & ~req_ranges[31:0]) == '0;
  wire [49:0] ingress_half_pc = s1_valid ? s1_tail_half_pc : s1_saved_half_pc;
  wire [15:0] ingress_half_data = s1_valid ? s1_tail_half_data : s1_saved_half_data;
  wire ingress_stitch_verified = s0_saved_half && ingress_starts[0] &&
    (!s1_valid || (cacheable_s1 && s1_total_end_half)) &&
    !$isunknown({ingress_half_pc, ingress_half_data}) &&
    ingress_half_pc + 50'd1 == request_first.pc && ingress_half_data[1:0] == 2'b11;
  wire cacheline_crossing = {1'b0, request_first.pc[4:0]} + request_first.size > 6'd32 ||
    (request_second.valid && (request_first.pc[49:5] != request_second.pc[49:5] ||
      {1'b0, request_second.pc[4:0]} + request_second.size > 6'd32));
  wire early_shape_t ingress_shape = cacheline_crossing ? CROSSES_LINE :
    request_second.valid ? DUAL_BLOCK : SINGLE_BLOCK;
  wire ingress_control_window = (req_valid || ingress_canceled) && ingress_bytes_known &&
    !$isunknown({s0_flush, req_ready, ingress_redirects}) &&
    ((s0_flush || ingress_canceled) ? (!s0_fire && (|ingress_redirects)) :
      (request_stalled && request_payload == stalled_request_payload && (!req_ready || accepts_icache)));
  wire ingress_matches_s1 = ingress_s1_valid && cacheable_s1 &&
    (!stage1_second.valid || s1_second_exception == 3'd0) &&
    stage1_payload == ingress_s1_payload && s1_saved_half == ingress_saved_half &&
    s1_predicted_lanes == expected_s1_taken && s1_invalid_taken_lanes == expected_s1_invalid;
  wire registered_cacheable_ranges_match = cacheable_metadata_transferred &&
    ingress_matches_s1 && s1_boundary_verified;
  wire s1_control_window = ingress_matches_s1 &&
    !$isunknown({s1_flush, s1_ready, s1_instruction_count, redirects}) &&
    (s1_flush ? (|redirects) :
      (s1_stalled && stage1_payload == stalled_s1_payload && (!s1_ready || s1_fire)));

  wire [6:0] ingress_size = {1'b0, request_first.size} +
    (request_second.valid ? {1'b0, request_second.size} : 7'd0);
  wire [31:0] expected_first_range = 32'hffffffff >> (7'd32 - {1'b0, request_first.size});
  wire [31:0] expected_total_range = 32'hffffffff >> (7'd32 - ingress_size);
  wire accepted_dual_window = accepts_icache && request_first.valid && request_second.valid &&
    request_second.ftq == request_first.ftq + 7'd1 &&
    request_first.size != 6'd0 && request_second.size != 6'd0 && ingress_size <= 7'd32;
  wire dual_window_ranges_match = accepted_dual_window &&
    req_ranges == {expected_first_range, expected_total_range};
  wire dual_block_select_matches = dual_window_ranges_match &&
    (boundary_raw_block_select & expected_total_range) == (expected_total_range & ~expected_first_range) &&
    boundary_raw_index[5'(request_first.size)] == request_second.pc[4:0];
  wire sequential_cross_block_half = accepted_dual_window && !request_first.taken &&
    boundary_first_end_half && request_first.size == {1'b0, request_first.taken_offset} + 6'd1 &&
    request_first.pc + {44'd0, request_first.size} == request_second.pc;
  wire [31:0] unchecked_block_boundary = sequential_cross_block_half ? '0 : 32'b1 << request_first.size;
  logic [31:0] expected_ingress_ends;
  logic ingress_boundary_matches;
  logic ingress_has_compressed_looking_rvi_high_half;
  always_comb begin
    logic [31:0] rvc_map, raw_valid, raw_rvc, first_range, total_range;
    logic [4:0] halfword_index;
    logic next_is_start, second_block;

    rvc_map = '0;
    raw_valid = '0;
    raw_rvc = '0;
    first_range = '0;
    total_range = '0;
    expected_ingress_ends = '0;
    halfword_index = '0;
    next_is_start = !s0_saved_half;
    second_block = 1'b0;
    ingress_boundary_matches = ingress_bytes_known && request_first.size != 0 &&
      (!request_second.valid || request_second.size != 0) && ingress_size <= 7'd32;
    for (int slot = 0; slot < 32; ++slot) begin
      first_range[slot] = slot < int'(request_first.size);
      total_range[slot] = slot < int'(ingress_size);
      if (total_range[slot]) begin
        second_block = !first_range[slot];
        halfword_index = second_block ? request_second.pc[4:0] + 5'(slot - int'(request_first.size)) :
          request_first.pc[4:0] + 5'(slot);
        rvc_map[slot] = second_block ? req_second_data[int'(halfword_index) * 16 +: 2] != 2'b11 :
          req_first_data[int'(halfword_index) * 16 +: 2] != 2'b11;
        raw_valid[slot] = next_is_start || slot == 0;
        raw_rvc[slot] = next_is_start && rvc_map[slot];
        next_is_start = !next_is_start || rvc_map[slot];
        expected_ingress_ends[slot] = next_is_start;
        ingress_boundary_matches &= boundary_raw_index[slot] == halfword_index &&
          boundary_raw_block_select[slot] == second_block;
      end
    end
    ingress_boundary_matches &= req_ranges == {first_range, total_range} &&
      req_maybe_rvc == rvc_map && boundary_maybe_rvc == rvc_map &&
      (boundary_raw_valid & total_range) == raw_valid && (boundary_raw_rvc & total_range) == raw_rvc &&
      boundary_first_end_half == !expected_ingress_ends[5'(request_first.size - 6'd1)] &&
      boundary_total_end_half == !expected_ingress_ends[5'(ingress_size - 7'd1)];
    // Include block 1's first halfword only for a verified sequential stitch.
    ingress_has_compressed_looking_rvi_high_half = |(
      ((raw_valid & ~raw_rvc) << 1) & ~raw_valid & rvc_map & ~unchecked_block_boundary);
  end

  wire verified_boundary_transfer = ingress_matches_s1 && s1_boundary_verified &&
    s1_fire && !s1_flush && !s2_flush && raw_instruction_ends == expected_s1_ends;
  wire block_t s1_tail_block = stage1_second.valid ? stage1_second : stage1_first;
  wire [4:0] s1_tail_position = 5'($countones(s1_ranges[31:0]) - 1);
  wire [4:0] s1_tail_index = s1_tail_block.pc[4:0] + s1_tail_block.taken_offset;
  wire [511:0] s1_tail_line = stage1_second.valid ? s1_second_data : s1_first_data;
  wire [15:0] raw_tail_halfword = s1_tail_line[16 * int'(s1_tail_index) +: 16];
  wire verified_cacheable_tail = verified_boundary_transfer && s1_total_end_half &&
    expected_s1_starts[s1_tail_position] && !expected_s1_ends[s1_tail_position] &&
    s1_tail_block.size == {1'b0, s1_tail_block.taken_offset} + 6'd1 &&
    s1_tail_half_pc == s1_tail_block.pc + {45'd0, s1_tail_block.taken_offset} &&
    raw_tail_halfword[1:0] == 2'b11 && s1_tail_half_data == raw_tail_halfword;
  wire [56:0] tail_next_head = {s1_tail_block.ftq + 7'd1, s1_tail_half_pc + 50'd1};
  wire held_tail_matches = tail_waiting_for_successor && !s1_valid &&
    {s1_saved_half_pc, s1_saved_half_data} == saved_tail_payload;
  wire tail_successor_accepted = accepts_icache && req_cacheable && ingress_stitch_verified &&
    boundary_first_is_saved_half && !boundary_first_is_rvc &&
    (verified_cacheable_tail || held_tail_matches) &&
    {request_first.ftq, request_first.pc} == (verified_cacheable_tail ? tail_next_head : saved_tail_head);
  wire tail_successor_matches_s1 = tail_successor_pending && !s1_flush &&
    ingress_matches_s1 && s1_boundary_verified &&
    s1_saved_half && {s1_saved_half_pc, s1_saved_half_data} == saved_tail_payload;
  wire tail_successor_registered = previous_accept && tail_successor_matches_s1;
  wire [6:0] expected_s1_count = 7'($countones(expected_s1_ends &
    (s1_first_invalid_taken ? s1_ranges[63:32] : s1_ranges[31:0])));
  wire [1:0] s1_data_shift = s1_data_enqueue_ptr[1:0];
  wire [35:0] expected_s1_aligned_valid =
    ((36'b1 << expected_s1_count) - 36'b1) << s1_data_shift;
  wire [49:0] s1_last_block_pc = stage1_second.valid ? stage1_second.pc : stage1_first.pc;
  wire [5:0] s1_last_block_size = stage1_second.valid ? stage1_second.size : stage1_first.size;
  wire [6:0] s1_after_last_halfword = {2'b0, s1_last_block_pc[4:0]} + {1'b0, s1_last_block_size};
  wire s1_excludes_outside_nop = !s1_total_end_half && s1_after_last_halfword < 7'd32 &&
    s1_tail_line[16 * int'(s1_after_last_halfword[4:0]) +: 16] == 16'h0001;

  function automatic logic [3:0] predecode_attributes(input logic [31:0] word_data);
    logic [1:0] branch_type;
    logic [4:0] rd, rs1;
    logic rvc, push, pop;
    rvc = word_data[1:0] != 2'b11;
    branch_type = 2'd0;
    if (rvc) begin
      case ({word_data[15:13], word_data[1:0]})
        5'b10101: branch_type = 2'd2;
        5'b11001, 5'b11101: branch_type = 2'd1;
        5'b10010: if (word_data[6:2] == 5'd0 && word_data[11:7] != 5'd0) branch_type = 2'd3;
        default: begin end
      endcase
    end else begin
      case (word_data[6:0])
        7'h63: branch_type = 2'd1;
        7'h6f: branch_type = 2'd2;
        7'h67: if (word_data[14:12] == 3'd0) branch_type = 2'd3;
        default: begin end
      endcase
    end
    rd = rvc ? {4'b0, word_data[12]} : word_data[11:7];
    rs1 = rvc ? word_data[11:7] : word_data[19:15];
    push = (branch_type == 2'd3 || (!rvc && branch_type == 2'd2)) && (rd inside {5'd1, 5'd5});
    pop = branch_type == 2'd3 && (rs1 inside {5'd1, 5'd5}) && rd != rs1;
    return {branch_type, push, pop};
  endfunction

  always_comb begin
    int rank, slot;
    logic second, spans_blocks, completes_half, is_rvc;
    logic [4:0] offset, index;
    logic [49:0] base_pc, expected_pc;
    logic [511:0] line_data;
    logic [31:0] word_data;
    aligned_lane_t expected_lane;

    rank = 0;
    slot = 0;
    second = 1'b0;
    spans_blocks = 1'b0;
    completes_half = 1'b0;
    is_rvc = 1'b0;
    offset = '0;
    index = '0;
    base_pc = '0;
    expected_pc = '0;
    line_data = '0;
    word_data = '0;
    expected_lane = '0;
    expected_s1_aligned_payload = '0;
    expected_s1_aligned_end = '0;
    expected_s1_second_source = '0;
    s1_all_non_cfi = 1'b1;
    aligned_s1_checked = verified_boundary_transfer && (expected_s1_count inside {[7'd1:7'd32]}) &&
      s1_instruction_count == expected_s1_count && s1_data_enqueue_ptr == s1_valid_enqueue_ptr &&
      s1_aligned_valid == expected_s1_aligned_valid &&
      (!s1_saved_half || {s1_saved_half_pc, s1_saved_half_data} == ingress_saved_payload);
    for (int raw = 0; raw < 32; raw++) begin
      if (expected_s1_starts[raw] && rank < int'(expected_s1_count)) begin
        slot = rank + int'(s1_data_shift);
        second = stage1_second.valid && raw >= int'(stage1_first.size);
        offset = second ? 5'(raw - int'(stage1_first.size)) : 5'(raw);
        base_pc = second ? stage1_second.pc : stage1_first.pc;
        index = base_pc[4:0] + offset;
        line_data = second ? s1_second_data : s1_first_data;
        completes_half = raw == 0 && s1_saved_half;
        is_rvc = !completes_half && line_data[16 * int'(index) +: 2] != 2'b11;
        spans_blocks = stage1_second.valid && !second && !stage1_first.taken && !is_rvc &&
          !completes_half && raw + 1 == int'(stage1_first.size);
        word_data[15:0] = line_data[16 * int'(index) +: 16];
        word_data[31:16] = spans_blocks
          ? s1_second_data[16 * int'(stage1_second.pc[4:0]) +: 16]
          : line_data[16 * int'(5'(index + 5'd1)) +: 16];
        expected_pc = base_pc + {45'b0, offset};
        if (completes_half) begin
          word_data = {word_data[15:0], s1_saved_half_data};
          expected_pc = s1_saved_half_pc;
        end
        expected_lane = {expected_pc, word_data, is_rvc, second, spans_blocks, predecode_attributes(word_data)};
        s1_all_non_cfi &= expected_lane.branch_type == 2'd0;
        expected_s1_aligned_payload[slot] = expected_lane;
        aligned_s1_checked &= s1_aligned_index[slot] == index &&
          s1_aligned_payload[slot] == {expected_lane.pc, expected_lane.data, expected_lane.rvc,
            expected_lane.second, expected_lane.spans_blocks, expected_lane.branch_type} &&
          (!spans_blocks || stage1_second.pc == expected_pc + 50'd1);
        expected_s1_aligned_end[slot] = (completes_half || spans_blocks) ? 5'd0 :
          offset + (is_rvc ? 5'd0 : 5'd1);
        expected_s1_second_source[slot] = second || spans_blocks;
        rank++;
      end
    end
    aligned_s1_checked &= rank == int'(expected_s1_count);
  end

  always_comb begin
    aligned_s2_checked = aligned_s2_owned && s2_valid && !s2_flush &&
      stage2_blocks == transferred_blocks && s2_aligned_valid == transferred_valid &&
      s2_previous_enqueue_ptr == transferred_enqueue_ptr &&
      s2_output_shift == transferred_enqueue_ptr[1:0] &&
      s2_instruction_count == 7'($countones(transferred_valid));
    for (int slot = 0; slot < 35; slot++)
      if (transferred_valid[slot])
        aligned_s2_checked &= s2_aligned_payload[slot] == transferred_lanes[slot] &&
          s2_aligned_end[slot] == transferred_aligned_end[slot];
  end

  always_comb begin
    aligned_lane_t lane;
    delivered_branch_types = '0;
    delivered_ras_actions = '0;
    delivered_indirect_forms = '0;
    lane = '0;
    for (int slot = 0; slot < 35; slot++) begin
      if (owned_aligned_delivery && output_lanes[slot]) begin
        lane = s2_aligned_payload[slot];
        delivered_branch_types[lane.branch_type] = 1'b1;
        delivered_ras_actions |= lane.ras_action;
        if (lane.branch_type == 2'd3) begin
          if (lane.ras_action == 2'b00) delivered_indirect_forms[0][lane.rvc] = 1'b1;
          if (lane.ras_action[1]) delivered_indirect_forms[1][lane.rvc] = 1'b1;
          if (lane.ras_action[0]) delivered_indirect_forms[2][lane.rvc] = 1'b1;
        end
      end
    end
  end

  function automatic logic is_control_flow(input logic [15:0] low_half);
    if (low_half[1:0] != 2'b11)
      return ({low_half[15:13], low_half[1:0]} inside {5'b10101, 5'b11001, 5'b11101}) ||
        ({low_half[15:13], low_half[1:0]} == 5'b10010 && low_half[6:2] == 5'd0 &&
         low_half[11:7] != 5'd0);
    return (low_half[6:0] inside {7'h63, 7'h6f}) ||
      (low_half[6:0] == 7'h67 && low_half[14:12] == 3'd0);
  endfunction

  always_comb begin
    int rank;
    logic first_taken;
    logic second_taken;
    logic invalid_taken;
    logic saved_lane;
    logic next_half_available;
    logic [15:0] low_half;

    ingress_lanes = '0;
    expected_ingress_taken = '0;
    expected_ingress_invalid = '0;
    rank = 0;
    first_taken = 1'b0;
    second_taken = 1'b0;
    invalid_taken = 1'b0;
    saved_lane = 1'b0;
    next_half_available = 1'b0;
    low_half = '0;
    if ((req_valid || ingress_canceled) && ingress_bytes_known) begin
      for (int raw = 0; raw < 32; ++raw) begin
        if (ingress_starts[raw]) begin
          first_taken = request_first.taken && ingress_first_starts[raw] &&
            (ingress_first_starts >> (raw + 1)) == '0;
          second_taken = request_second.valid && request_second.taken &&
            (ingress_starts >> (raw + 1)) == '0;
          invalid_taken = (first_taken && boundary_first_end_half) ||
            (second_taken && boundary_total_end_half);
          expected_ingress_taken[rank] = first_taken || second_taken;
          expected_ingress_invalid[rank] = invalid_taken;
          saved_lane = raw == 0 && s0_saved_half;
          low_half = saved_lane ? ingress_half_data :
            boundary_raw_block_select[raw] ? req_second_data[int'(boundary_raw_index[raw]) * 16 +: 16] :
              req_first_data[int'(boundary_raw_index[raw]) * 16 +: 16];
          next_half_available = 1'b0;
          if (raw < 31) begin
            next_half_available = req_ranges[raw + 1] &&
              (boundary_raw_block_select[raw] == boundary_raw_block_select[raw + 1] ||
                (request_second.valid && !request_first.taken && !boundary_raw_block_select[raw] &&
                  request_first.pc + {44'd0, request_first.size} == request_second.pc));
          end

          ingress_lanes[rank].valid = saved_lane ? ingress_stitch_verified :
            (boundary_raw_rvc[raw] == (low_half[1:0] != 2'b11) &&
              (boundary_raw_rvc[raw] || invalid_taken || next_half_available));
          ingress_lanes[rank].shape = saved_lane ?
            ((&ingress_half_pc[10:0]) ? STITCHES_PREVIOUS_PAGE : STITCHES_SAVED_HALF) : ingress_shape;
          ingress_lanes[rank].width = saved_lane ? STITCHED : boundary_raw_rvc[raw] ? COMPRESSED : FULL_WIDTH;
          if (invalid_taken) ingress_lanes[rank].prediction = INVALID_TAKEN;
          else if (first_taken || second_taken) begin
            ingress_lanes[rank].prediction = is_control_flow(low_half) ? PREDICTED_TAKEN : NON_CFI_TAKEN;
          end else ingress_lanes[rank].prediction = NOT_TAKEN;
          rank += 1;
        end
      end
    end
  end

  function automatic logic [2:0] start_region(input logic [4:0] halfword);
    if (halfword <= 5'd10) return 3'b001;
    if (halfword <= 5'd20) return 3'b010;
    return 3'b100;
  endfunction

  wire [2:0] current_start_regions = start_region(stage1_first.pc[4:0]) |
    (stage1_second.valid ? start_region(stage1_second.pc[4:0]) : 3'b0);
  wire [1:0] current_start_alignments = (2'b01 << stage1_first.pc[0]) |
    (stage1_second.valid ? (2'b01 << stage1_second.pc[0]) : 2'b0);
  wire [63:0] current_block_sizes = (64'b1 << stage1_first.size) |
    (stage1_second.valid ? (64'b1 << stage1_second.size) : 64'b0);

  always_ff @(posedge clock) begin
    if (reset || s1_flush || s2_flush || (|redirects)) begin
      tail_waiting_for_successor <= 1'b0;
      tail_successor_pending <= 1'b0;
    end else begin
      if (s0_fire) tail_successor_pending <= tail_successor_accepted === 1'b1;
      else if (s1_fire || tail_successor_matches_s1 !== 1'b1) tail_successor_pending <= 1'b0;
      if (verified_cacheable_tail) begin
        saved_tail_payload <= {s1_tail_half_pc, s1_tail_half_data};
        saved_tail_head <= tail_next_head;
      end
      if (s1_fire || s0_fire || held_tail_matches !== 1'b1)
        tail_waiting_for_successor <= verified_cacheable_tail && !s0_fire;
    end
    if (reset || s2_flush) tail_completion_owned <= 1'b0;
    else if (s1_fire && !s1_flush)
      tail_completion_owned <= (aligned_s1_checked && tail_successor_matches_s1) === 1'b1;
    else if (output_fire || aligned_s2_checked !== 1'b1) tail_completion_owned <= 1'b0;
  end

  always_ff @(posedge clock) begin
    if (reset) begin
      previous_accept <= 1'b0;
      previous_ftq_ptr_valid <= 1'b0;
      previous_ftq_ptr <= '0;
      accepted_outside_bpu_flush <= 1'b0;
      canceled_dual_pending <= 1'b0;
      previous_cacheable_transfer <= 1'b0;
      had_accept <= 1'b0;
      last_verified_transfer_valid <= 1'b0;
      last_verified_transfer_payload <= '0;
      request_stalled <= 1'b0;
      s1_stalled <= 1'b0;
      s1_transfer <= 1'b0;
      first_fault_pending <= 1'b0;
      truncation_pending <= 1'b0;
      invalid_taken_fault_pending <= 1'b0;
      accepted_cacheable <= 1'b0;
      start_regions <= '0;
      start_alignments <= '0;
      block_sizes <= '0;
      s1_widths_valid <= 1'b0;
      s2_widths_valid <= 1'b0;
      ingress_s1_valid <= 1'b0;
      aligned_s2_owned <= 1'b0;
      witnessed_branch_types <= '0;
      witnessed_ras_actions <= '0;
    end else begin
      if (cacheable_metadata_transferred) begin
        previous_ftq_ptr <= stage1_second.valid ? stage1_second.ftq : stage1_first.ftq;
        previous_ftq_ptr_valid <= 1'b1;
      end
      if (owned_aligned_delivery) begin
        witnessed_branch_types <= witnessed_branch_types | delivered_branch_types;
        witnessed_ras_actions <= witnessed_ras_actions | delivered_ras_actions;
      end
      previous_accept <= accepts_icache;
      canceled_dual_pending <= bpu_blocked && request_first.valid && request_second.valid &&
        bpu_flush && bpu_matches_first && !s1_flush;
      retain_older_s1 <= s1_valid && !s1_fire;
      older_s1_meta <= stage1_meta;
      accepted_outside_bpu_flush <= accepts_icache && bpu_flush &&
        !bpu_matches_first && !s0_bpu_flush;
      previous_cacheable_transfer <= cacheable_metadata_transferred;
      if (icache_response_fire) begin
        accepted_meta <= request_meta;
        accepted_cacheable <= req_cacheable;
      end
      if (accepts_icache) begin
        had_accept <= 1'b1;
        gapped_accept <= had_accept && !previous_accept;
      end

      request_stalled <= icache_stalled && !$isunknown(request_payload);
      if (icache_stalled) stalled_request_payload <= request_payload;

      s1_stalled <= s1_held && !$isunknown(stage1_payload);
      if (s1_held) stalled_s1_payload <= stage1_payload;

      s1_transfer <= s1_fire && !s1_flush && !s2_flush &&
        !$isunknown({stage1_meta.first, stage1_meta.second});
      if (s1_fire && !s1_flush && !s2_flush) begin
        transferred_blocks <= {stage1_meta.first, stage1_meta.second};
        transferred_exception <= s1_exception;
      end

      if (s2_flush || output_fire) begin
        aligned_s2_owned <= 1'b0;
        first_fault_pending <= 1'b0;
        truncation_pending <= 1'b0;
        invalid_taken_fault_pending <= 1'b0;
      end
      if (s1_fire && !s1_flush && !s2_flush) begin
        aligned_s2_owned <= aligned_s1_checked;
        first_fault_pending <= first_fault_transfer && s1_instruction_count == 7'd1;
        if (aligned_s1_checked) begin
          transferred_enqueue_ptr <= s1_data_enqueue_ptr;
          transferred_valid <= s1_aligned_valid;
          transferred_excluded_halfwords <= {
            s1_excludes_outside_nop, s1_suppresses_compressed_looking_high_half};
          transferred_lanes <= expected_s1_aligned_payload;
          transferred_aligned_end <= expected_s1_aligned_end;
          transferred_second_source <= expected_s1_second_source;
        end
        truncation_pending <= multi_candidate_fetch_fault && s1_instruction_count == 7'd1;
        invalid_taken_fault_pending <= invalid_taken_with_fetch_fault && s1_instruction_count == 7'd1;
      end

      if (s1_flush || s1_fire) s1_widths_valid <= 1'b0;
      if (accepts_icache) begin
        s1_widths <= input_widths;
        s1_widths_valid <= req_cacheable && input_widths_known && input_widths != '0;
      end
      if (s1_flush || s1_fire) ingress_s1_valid <= 1'b0;
      if (accepts_icache) begin
        ingress_s1_valid <= ingress_bytes_known;
        ingress_s1_payload <= {request_meta, req_first_data, request_second.valid ? req_second_data : 512'b0};
        ingress_saved_half <= s0_saved_half;
        ingress_saved_payload <= {ingress_half_pc, ingress_half_data};
        s1_lanes <= ingress_lanes;
        expected_s1_taken <= expected_ingress_taken;
        expected_s1_invalid <= expected_ingress_invalid;
        s1_boundary_verified <= ingress_boundary_matches;
        s1_suppresses_compressed_looking_high_half <= ingress_has_compressed_looking_rvi_high_half;
        expected_s1_ends <= expected_ingress_ends;
        expected_s1_starts <= ingress_starts;
      end
      if (s2_flush || output_fire) s2_widths_valid <= 1'b0;
      if (s1_fire && !s1_flush && !s2_flush) begin
        s2_widths <= s1_widths;
        s2_widths_valid <= s1_widths_valid && cacheable_s1;
      end

      if (registered_cacheable_ranges_match) begin
        last_verified_transfer_valid <= 1'b1;
        last_verified_transfer_payload <= stage1_payload;
      end
      if (cacheable_metadata_transferred) begin
        start_regions <= start_regions | current_start_regions;
        start_alignments <= start_alignments | current_start_alignments;
      end
      if (registered_cacheable_ranges_match)
        block_sizes <= block_sizes | current_block_sizes;
    end
  end

  always_ff @(posedge clock) begin
    if (reset) begin
      s1_route_pending <= 1'b0;
      s1_route_held <= 1'b0;
      s2_route_pending <= 1'b0;
      s2_route_was_held <= 1'b0;
    end else begin
      if (icache_response_fire) begin
        s1_route_pending <= starts_uncache_route;
        s1_route_held <= 1'b0;
        accepted_protection <= request_protection;
      end else if (s1_fire || s1_route_matches !== 1'b1) begin
        s1_route_pending <= 1'b0;
        s1_route_held <= 1'b0;
      end else if (s1_held) s1_route_held <= 1'b1;

      if (s2_route_matches !== 1'b1 || output_fire || uncached_route_issues ||
          (s2_use_uncache ? output_valid !== 1'b0 : uncache_req_valid !== 1'b0))
        s2_route_pending <= 1'b0;
      if (s1_fire && !s1_flush && !s2_flush) begin
        s2_route_pending <= s1_route_matches;
        s2_route_was_held <= s1_route_held;
        transferred_protection <= {accepted_protection.half_paddr,
          accepted_protection.pmp_mmio, accepted_protection.pbmt, expected_s1_route_exception};
      end
    end
  end

  covergroup frontend_ifu_uncache_route_cg @(posedge clock);
    option.per_instance = 1;
    route_cp: coverpoint {transferred_protection.pmp_mmio, transferred_protection.pbmt}
      iff (!reset && uncached_route_issues) {
        bins nc_main_memory_accepts_uncache_request = {3'b001};
        bins io_main_memory_accepts_uncache_request = {3'b010};
        bins pma_device_accepts_uncache_request = {3'b100};
        bins nc_device_accepts_uncache_request = {3'b101};
        bins io_device_accepts_uncache_request = {3'b110};
    }
    held_s1_cp: coverpoint ordered_uncache_route
      iff (!reset && s2_route_was_held && uncached_route_issues) {
        bins retained_nc_window_accepts_uncache_request = {1'b0};
        bins retained_ordered_window_accepts_uncache_request = {1'b1};
    }
    masked_request_cp: coverpoint s2_exception iff (!reset && uncache_route_reports_fault) {
      bins prefaulted_window_delivers_page_fault_without_uncache_request = {3'd1};
      bins prefaulted_window_delivers_guest_page_fault_without_uncache_request = {3'd2};
      bins prefaulted_window_delivers_access_fault_without_uncache_request = {3'd3};
      bins prefaulted_window_delivers_hardware_error_without_uncache_request = {3'd5};
    }
  endgroup

  frontend_ifu_uncache_route_cg uncache_route_cov = new;

  // Direct coverage points sample the request and S1 predicates. They keep
  // the source conditions separate from stronger transaction-proof points.
  logic have_previous_accept;
  logic have_previous_stall;
  logic previous_req_payload_valid;
  logic [1259:0] previous_req_payload;
  logic previous_s1_payload_valid;
  logic [1227:0] previous_s1_payload;

  wire req_accept = req_valid && req_ready && s0_fire && !s0_flush;
  wire req_backpressure = req_valid && !req_ready;
  wire s1_fire_to_s2 = s1_valid && s1_fire && !s1_flush;
  wire s1_backpressure = s1_valid && !s1_ready && !s1_flush;
  wire response_backpressured = req_valid && !req_ready && s1_valid && !s1_ready && !s1_flush;
  wire s1_cacheable = s1_fire_to_s2 && !s1_uncache && s1_exception == 3'd0;
  wire flush_blocks = req_valid && s0_flush && !s0_fire;
  wire back_to_back_accept = req_accept && have_previous_accept;
  wire req_payload_stable = req_backpressure && previous_req_payload_valid &&
    request_payload == previous_req_payload;
  wire s1_payload_stable = s1_backpressure && previous_s1_payload_valid &&
    stage1_payload == previous_s1_payload;

  always_ff @(posedge clock) begin
    if (reset || backend_redirect || wb_redirect || uncache_redirect) begin
      have_previous_accept <= 1'b0;
      have_previous_stall <= 1'b0;
      previous_req_payload_valid <= 1'b0;
      previous_s1_payload_valid <= 1'b0;
    end else begin
      have_previous_accept <= req_accept;
      if (req_backpressure) begin
        previous_req_payload_valid <= !$isunknown(request_payload);
        previous_req_payload <= request_payload;
      end else begin
        previous_req_payload_valid <= 1'b0;
      end
      if (s1_backpressure) begin
        previous_s1_payload_valid <= !$isunknown(stage1_payload);
        previous_s1_payload <= stage1_payload;
      end else begin
        previous_s1_payload_valid <= 1'b0;
      end
      have_previous_stall <= req_backpressure;
    end
  end

  covergroup ifu_cacheable_pipeline_cg @(posedge clock);
    option.per_instance = 1;
    ingress_cp: coverpoint {
      req_accept,
      req_backpressure,
      req_payload_stable,
      back_to_back_accept
    } iff (!reset) {
      wildcard bins accepted = {4'b1???};
      wildcard bins backpressured = {4'b?1??};
      wildcard bins backpressure_payload_stable = {4'b??1?};
      wildcard bins back_to_back_accept = {4'b???1};
    }
    s1_cp: coverpoint {
      s1_fire_to_s2,
      s1_cacheable,
      response_backpressured,
      s1_payload_stable
    } iff (!reset) {
      wildcard bins fire_to_s2 = {4'b1???};
      wildcard bins cacheable_no_uncache = {4'b?1??};
      wildcard bins response_backpressured_by_s2 = {4'b??1?};
      wildcard bins s1_payload_stable = {4'b???1};
    }
    flush_cp: coverpoint {
      flush_blocks,
      backend_blocked,
      flush_blocks && wb_redirect,
      bpu_blocked,
      req_accept && bpu_flush && !s0_bpu_flush
    } iff (!reset) {
      wildcard bins flush_wins_fire = {5'b1????};
      wildcard bins backend_redirect_blocks = {5'b?1???};
      wildcard bins wb_redirect_blocks = {5'b??1??};
      wildcard bins bpu_match_blocks = {5'b???1?};
      wildcard bins bpu_miss_allows = {5'b????1};
    }
  endgroup

  ifu_cacheable_pipeline_cg cacheable_pipeline_cov = new;

  covergroup ifu_cacheable_window_metadata_cg @(posedge clock);
    option.per_instance = 1;
    source_transfer_cp: coverpoint metadata_transferred iff (!reset) {
      bins source_ftq_address_matched = {1'b1};
    }
    cacheable_path_cp: coverpoint stage1_second.valid iff (!reset && metadata_transferred && cacheable_s1) {
      bins single_cacheable_path = {1'b0};
      bins dual_cacheable_path = {1'b1};
    }
    window_cp: coverpoint stage1_second.valid iff (!reset && metadata_transferred) {
      bins single_block = {1'b0};
      bins dual_block = {1'b1};
    }
    metadata_cp: coverpoint {
      metadata_transferred && stage1_first.valid,
      metadata_transferred && stage1_second.valid,
      metadata_transferred && !stage1_first.taken,
      metadata_transferred && stage1_first.taken && stage1_first.taken_offset != 0
    } iff (!reset) {
      wildcard bins first_ftq_preserved = {4'b1???};
      wildcard bins second_ftq_preserved = {4'b?1??};
      wildcard bins not_taken_preserved = {4'b??1?};
      wildcard bins taken_offset_preserved = {4'b???1};
    }
    address_cp: coverpoint {
      &(start_regions | current_start_regions),
      &(start_alignments | current_start_alignments)
    } iff (!reset && cacheable_metadata_transferred) {
      wildcard bins head_mid_tail_seen = {2'b1?};
      wildcard bins align_2b_4b_seen = {2'b?1};
    }
    range_cp: coverpoint {
      metadata_transferred && !stage1_first.taken && stage1_first.size == 6'd32,
      registered_cacheable_ranges_match && $countones(block_sizes | current_block_sizes) >= 2
    } iff (!reset) {
      bins sequential_full_fetch = {2'b10, 2'b11};
      bins fetch_size_variation = {2'b01, 2'b11};
    }
    crossline_cp: coverpoint dual_window_ranges_match iff (!reset) {
      bins cross_cacheline_dual_block = {1'b1};
    }
    flush_shape_cp: coverpoint {
      backend_blocked,
      flush_blocks && wb_redirect,
      bpu_blocked,
      req_accept && bpu_flush && !s0_bpu_flush
    } iff (!reset) {
      bins backend_redirect_blocks = {4'b1000, 4'b1100, 4'b1010, 4'b1110};
      bins wb_redirect_blocks = {4'b0100, 4'b1100, 4'b0110, 4'b1110};
      bins bpu_match_blocks = {4'b0010, 4'b1010, 4'b0110, 4'b1110};
      bins bpu_miss_allows = {4'b0001};
    }
    flush_wins_cp: coverpoint flush_blocks iff (!reset) {
      bins flush_wins_fire = {1'b1};
    }
  endgroup

  ifu_cacheable_window_metadata_cg cacheable_window_metadata_cov = new;


  covergroup frontend_ifu_cacheable_pipeline_cg @(posedge clock);
    option.per_instance = 1;

    icache_response_width_cp: coverpoint stage1_second.valid
      iff (!reset && metadata_transferred) {
      bins accepted_single_block_window = {1'b0};
      bins accepted_dual_block_window = {1'b1};
    }
    cacheable_response_width_cp: coverpoint stage1_second.valid
      iff (!reset && registered_cacheable_ranges_match) {
      bins single_cacheable_fetch_block = {1'b0};
      bins dual_cacheable_fetch_blocks = {1'b1};
    }
    bpu_discards_dual_window_cp: coverpoint
      (retain_older_s1 ? s1_valid && stage1_meta == older_s1_meta : !s1_valid)
      iff (!reset && canceled_dual_pending) {
      bins first_owner_s3_flush_discards_both_fetch_blocks = {1'b1};
    }
    bpu_second_only_match_cp: coverpoint (accepts_icache && request_second.valid &&
      bpu_flush && bpu_matches_second && !bpu_matches_first && !s0_bpu_flush)
      iff (!reset) {
      bins second_owner_only_s3_match_preserves_dual_window = {1'b1};
    }
    boundary_input_coordinates_cp: coverpoint stage1_second.valid
      iff (!reset && verified_boundary_transfer) {
      bins single_block_map_matches_halfwords_and_registered_boundaries = {1'b0};
      bins dual_block_map_matches_halfwords_and_registered_boundaries = {1'b1};
    }
    source_instruction_widths_cp: coverpoint s1_widths
      iff (!reset && verified_boundary_transfer && s1_widths_valid) {
        bins source_rvi_boundaries_follow_four_byte_widths = {2'b01};
        bins source_rvc_boundaries_follow_two_byte_widths = {2'b10};
        bins source_mixed_boundaries_follow_each_instruction_width = {2'b11};
      }
    boundary_suppresses_high_half_cp: coverpoint s1_suppresses_compressed_looking_high_half
      iff (!reset && verified_boundary_transfer) {
      bins compressed_looking_rvi_high_half_has_no_raw_start = {1'b1};
    }
    cacheable_tail_half_cp: coverpoint verified_cacheable_tail iff (!reset) {
      bins raw_window_ends_in_an_incomplete_rvi_low_half = {1'b1};
    }
    cacheable_tail_saved_cp: coverpoint tail_successor_registered
      iff (!reset && !s2_flush && !(|redirects)) {
        bins successor_registers_previous_low_half_pc_and_data_together = {1'b1};
      }
    dual_window_ranges_cp: coverpoint dual_window_ranges_match iff (!reset) {
      bins ifu_accepts_two_blocks_with_combined_halfword_range = {1'b1};
    }
    raw_second_block_cp: coverpoint dual_block_select_matches iff (!reset) {
      bins first_range_drives_raw_block_select_at_real_dual_boundary = {1'b1};
    }
    saved_half_boundary_cp: coverpoint (accepts_icache && ingress_boundary_matches &&
      ingress_stitch_verified && boundary_first_is_saved_half && !boundary_first_is_rvc)
      iff (!reset) {
      bins first_halfword_completes_previous_rvi_instead_of_starting_rvc = {1'b1};
    }
    not_taken_without_cfi_cp: coverpoint s1_predicted_lanes
      iff (!reset && aligned_s1_checked && s1_all_non_cfi && !stage1_first.taken &&
           (!stage1_second.valid || !stage1_second.taken)) {
      bins non_cfi_window_has_no_active_taken_rank = {32'b0};
    }
    taken_range_cp: coverpoint stage1_second.valid
      iff (!reset && aligned_s1_checked && s1_tail_block.taken &&
           s1_tail_block.size == {1'b0, s1_tail_block.taken_offset} + 6'd1) {
      bins single_window_ends_at_taken_range = {1'b0};
      bins combined_window_ends_at_second_taken_range = {1'b1};
    }
    first_fetch_exception_cp: coverpoint transferred_exception
      iff (!reset && first_fault_pending && owned_first_fault_delivery) {
        bins first_visible_lane_reports_page_fault = {3'd1};
        bins first_visible_lane_reports_guest_page_fault = {3'd2};
        bins first_visible_lane_reports_access_fault = {3'd3};
        bins first_visible_lane_reports_hardware_error = {3'd5};
    }
    multi_candidate_fetch_fault_cp: coverpoint multi_candidate_fetch_fault iff (!reset) {
      bins first_block_fault_in_multi_instruction_raw_window = {1'b1};
    }
    first_invalid_taken_clips_dual_window_cp: coverpoint first_invalid_taken_clips_dual_window iff (!reset) {
      bins first_block_invalid_taken_truncates_before_second_block = {1'b1};
    }
    first_fault_truncation_cp: coverpoint (truncation_pending && owned_first_fault_delivery) iff (!reset) {
      bins multi_candidate_window_enqueues_only_first_faulting_lane = {1'b1};
    }
    invalid_taken_fetch_fault_condition_cp: coverpoint s1_exception
      iff (!reset && invalid_taken_with_fetch_fault) {
        bins invalid_taken_with_page_fault = {3'd1};
        bins invalid_taken_with_access_fault = {3'd3};
        bins invalid_taken_with_hardware_error = {3'd5};
    }
    invalid_taken_fetch_fault_delivery_cp: coverpoint
      (invalid_taken_fault_pending && owned_first_fault_delivery) iff (!reset) {
      bins fetch_fault_preempts_invalid_taken_and_enqueues_one_lane = {1'b1};
    }

    accept_cp: coverpoint (accepts_icache) iff (!reset) {
      bins icache_response_accepted = {1'b1};
    }

    consecutive_accept_cp: coverpoint (cacheable_metadata_transferred && previous_cacheable_transfer) iff (!reset) {
      bins back_to_back_icache_responses_register_matching_metadata = {1'b1};
    }

    ingress_stall_cp: coverpoint (icache_stalled) iff (!reset) {
      bins icache_response_blocked_by_ifu = {1'b1};
    }

    ingress_hold_cp: coverpoint (icache_stalled && request_stalled && request_payload == stalled_request_payload) iff (!reset) {
      bins icache_response_payload_stable_under_stall = {1'b1};
    }

    s1_hold_cp: coverpoint (s1_held && s1_stalled && stage1_payload == stalled_s1_payload) iff (!reset) {
      bins registered_s1_payload_stable_under_stall = {1'b1};
    }

    s2_backpressure_cp: coverpoint (icache_stalled && s1_held) iff (!reset) {
      bins held_s1_blocks_new_icache_response = {1'b1};
    }

    s0_to_s1_transfer_cp: coverpoint cacheable_metadata_transferred iff (!reset) {
      bins s0_accept_registers_matching_s1_metadata = {1'b1};
    }

    first_ftq_cp: coverpoint (metadata_transferred && stage1_first.valid) iff (!reset) {
      bins first_block_preserves_ftq_and_start_pc = {1'b1};
    }

    second_ftq_cp: coverpoint (metadata_transferred && stage1_second.valid) iff (!reset) {
      bins second_block_preserves_ftq_and_start_pc = {1'b1};
    }

    not_taken_cp: coverpoint (registered_cacheable_ranges_match && !stage1_first.taken &&
      (!stage1_second.valid || !stage1_second.taken) && s1_predicted_lanes == '0) iff (!reset) {
      bins not_taken_metadata_preserved_in_s1 = {1'b1};
    }

    taken_offset_cp: coverpoint (registered_cacheable_ranges_match &&
      (stage1_first.taken || stage1_second.valid && stage1_second.taken)) iff (!reset) {
      bins taken_cfi_offset_preserved_in_s1 = {1'b1};
    }

    cross_cacheline_cp: coverpoint (registered_cacheable_ranges_match && stage1_second.valid &&
      stage1_second.ftq == stage1_first.ftq + 7'd1 && stage1_first.pc[49:5] != stage1_second.pc[49:5]) iff (!reset) {
      bins dual_blocks_start_on_different_cachelines = {1'b1};
    }

    head_mid_tail_cp: coverpoint (cacheable_metadata_transferred &&
      &(start_regions | current_start_regions)) iff (!reset) {
      bins fetches_start_at_head_middle_and_tail = {1'b1};
    }

    start_alignment_cp: coverpoint (cacheable_metadata_transferred &&
      &(start_alignments | current_start_alignments)) iff (!reset) {
      bins both_two_byte_only_and_four_byte_aligned_starts = {1'b1};
    }

    full_sequential_cp: coverpoint (cacheable_metadata_transferred && ((!stage1_first.taken && stage1_first.size == 6'd32)
      || (stage1_second.valid && !stage1_second.taken && stage1_second.size == 6'd32))) iff (!reset) {
      bins not_taken_full_fetch_window = {1'b1};
    }

    window_size_cp: coverpoint (registered_cacheable_ranges_match &&
      $countones(block_sizes | current_block_sizes) >= 2) iff (!reset) {
      bins distinct_fetch_window_sizes = {1'b1};
    }

    gapped_metadata_cp: coverpoint (registered_cacheable_ranges_match && gapped_accept &&
      last_verified_transfer_valid && stage1_payload != last_verified_transfer_payload) iff (!reset) {
      bins gapped_response_replaces_previous_metadata = {1'b1};
    }
    ftq_pointer_progression_cp: coverpoint ftq_progression_observed iff (!reset) {
      bins successive_s1_block_pointers_advance_or_wrap = {1'b1};
    }

    s1_fire_cp: coverpoint (s1_fire && !s1_flush) iff (!reset) {
      bins s1_fires_to_s2 = {1'b1};
    }

    cacheable_s1_fire_cp: coverpoint (s1_fire && !s1_flush && cacheable_s1) iff (!reset) {
      bins clean_cacheable_s1_advances_without_uncache = {1'b1};
    }

    s1_to_registered_s2_cp: coverpoint (registered_s2) iff (!reset) {
      bins s2_registers_matching_fetch_block_owners = {1'b1};
    }

    aligned_pipeline_transfer_cp: coverpoint stage2_second.valid
      iff (!reset && registered_s2 && aligned_s2_checked) {
      bins single_block_slots_preserve_aligned_data_pc_and_predecode = {1'b0};
      bins dual_block_slots_preserve_aligned_data_pc_and_predecode = {1'b1};
    }
    excluded_halfwords_cp: coverpoint transferred_excluded_halfwords
      iff (!reset && owned_aligned_delivery && output_valid_lanes == transferred_valid &&
           (output_enq_enable & ~transferred_valid) == '0) {
      wildcard bins compressed_looking_rvi_high_half_has_no_valid_output_lane = {2'b?1};
      wildcard bins nop_beyond_prediction_range_has_no_valid_output_lane = {2'b1?};
    }
    excluded_predecode_cp: coverpoint transferred_excluded_halfwords
      iff (!reset && owned_aligned_delivery && output_valid_lanes == transferred_valid &&
           (output_enq_enable & ~transferred_valid) == '0 &&
           checker_predecode_available && checker_predecode_valid == transferred_valid) {
      wildcard bins compressed_looking_rvi_high_half_has_no_predecode_valid_lane = {2'b?1};
      wildcard bins nop_beyond_prediction_range_has_no_predecode_valid_lane = {2'b1?};
    }
    aligned_enqueue_pointer_cp: coverpoint {transferred_enqueue_ptr != 6'd0, s2_output_shift != 2'd0}
      iff (!reset && owned_aligned_delivery && (|(output_lanes & first_output_lane))) {
        bins zero_pointer_preserves_slot_zero = {2'b00};
        bins nonzero_pointer_with_zero_low_bits_preserves_slot_zero = {2'b10};
        bins nonzero_pointer_low_bits_select_first_enqueue_slot = {2'b11};
      }

    aligned_first_block_delivery_cp: coverpoint
      (|(output_lanes[34:0] & ~transferred_second_source))
      iff (!reset && owned_aligned_delivery) {
      bins queued_first_block_slots_use_their_source_halfwords = {1'b1};
    }

    aligned_second_block_delivery_cp: coverpoint
      (|(output_lanes[34:0] & transferred_second_source))
      iff (!reset && owned_aligned_delivery) {
      bins queued_second_block_slots_use_their_source_halfwords = {1'b1};
    }

    maximum_aligned_delivery_cp: coverpoint
      (s2_output_shift == 2'd3 && s2_instruction_count == 7'd32 && output_lanes == transferred_valid)
      iff (!reset && owned_aligned_delivery) {
      bins all_32_instructions_fit_in_slots_three_through_34 = {1'b1};
    }

    witnessed_cfi_types_cp: coverpoint (&(witnessed_branch_types[3:1] | delivered_branch_types[3:1]))
      iff (!reset && owned_aligned_delivery) {
      bins branch_direct_and_indirect_encodings_all_match = {1'b1};
    }

    witnessed_branch_types_cp: coverpoint (&(witnessed_branch_types | delivered_branch_types))
      iff (!reset && owned_aligned_delivery) {
      bins non_cfi_and_all_cfi_encodings_match_slotted_delivery = {1'b1};
    }

    witnessed_ras_actions_cp: coverpoint (&(witnessed_ras_actions | delivered_ras_actions))
      iff (!reset && owned_aligned_delivery) {
      bins call_push_and_return_pop_match_decoded_registers = {1'b1};
    }
    indirect_decode_cp: coverpoint delivered_indirect_forms iff (!reset && owned_aligned_delivery) {
      wildcard bins rvi_plain_jalr_has_no_push_or_pop = {6'b?????1};
      wildcard bins rvc_plain_jr_has_no_push_or_pop = {6'b????1?};
      wildcard bins rvi_link_register_push_matches_encoding = {6'b???1??};
      wildcard bins rvc_link_register_push_matches_encoding = {6'b??1???};
      wildcard bins rvi_link_register_pop_matches_encoding = {6'b?1????};
      wildcard bins rvc_link_register_pop_matches_encoding = {6'b1?????};
    }

    backend_redirect_cp: coverpoint backend_blocked iff (!reset) {
      bins backend_redirect_blocks_icache_response = {1'b1};
    }

    writeback_redirect_cp: coverpoint (flush_blocks_response && wb_redirect) iff (!reset) {
      bins writeback_redirect_blocks_icache_response = {1'b1};
    }

    bpu_flush_match_cp: coverpoint bpu_blocked iff (!reset) {
      bins bpu_flush_matches_and_blocks_icache_response = {1'b1};
    }

    bpu_flush_miss_cp: coverpoint (accepted_outside_bpu_flush && cacheable_metadata_transferred) iff (!reset) {
      bins bpu_flush_outside_owner_preserves_accept = {1'b1};
    }

    flush_over_accept_cp: coverpoint (flush_blocks_response) iff (!reset) {
      bins flush_blocks_valid_response_before_accept = {1'b1};
    }

  endgroup

  frontend_ifu_cacheable_pipeline_cg pipeline_cov = new;

  typedef enum logic [2:0] {BACKPRESSURE, BPU_CANCEL, UNCACHE_CANCEL, CHECKER_CANCEL, BACKEND_CANCEL}
    early_control_t;

  function automatic early_control_t effective_early_control(input logic [3:0] sources);
    if (sources[2]) return BACKEND_CANCEL;
    if (sources[1]) return CHECKER_CANCEL;
    if (sources[0]) return UNCACHE_CANCEL;
    if (sources[3]) return BPU_CANCEL;
    return BACKPRESSURE;
  endfunction

  covergroup frontend_ifu_early_cacheable_window_cg with function sample(
    bit in_s1, early_shape_t shape, early_width_t width, early_prediction_t prediction,
    early_control_t control, logic [3:0] redirect_sources);
    option.per_instance = 1;
    stage_cp: coverpoint in_s1 {
      bins icache_response_at_s0 = {1'b0};
      bins registered_window_at_s1 = {1'b1};
    }
    shape_cp: coverpoint shape {
      bins single_cacheable_block = {SINGLE_BLOCK};
      bins dual_cacheable_blocks = {DUAL_BLOCK};
      bins window_crosses_cacheline = {CROSSES_LINE};
      bins lane_completes_saved_half = {STITCHES_SAVED_HALF};
      bins lane_completes_previous_page_half = {STITCHES_PREVIOUS_PAGE};
    }
    width_cp: coverpoint width {
      bins compressed_start = {COMPRESSED};
      bins full_width_encoding = {FULL_WIDTH};
      bins rvi_from_saved_half = {STITCHED};
    }
    prediction_cp: coverpoint prediction {
      bins lane_without_taken_marker = {NOT_TAKEN};
      bins control_flow_lane_predicted_taken = {PREDICTED_TAKEN};
      bins taken_at_incomplete_rvi_tail = {INVALID_TAKEN};
      bins non_control_flow_lane_predicted_taken = {NON_CFI_TAKEN};
    }
    control_cp: coverpoint control {
      bins backpressure_holds_same_window = {BACKPRESSURE};
      bins bpu_stage_three_cancels_s0_window = {BPU_CANCEL};
      bins uncache_redirect_cancels_window = {UNCACHE_CANCEL};
      bins checker_redirect_cancels_window = {CHECKER_CANCEL};
      bins backend_redirect_cancels_window = {BACKEND_CANCEL};
    }
    competing_redirects_cp: coverpoint control iff ($countones(redirect_sources) > 1) {
      bins backend_wins_over_other_redirect = {BACKEND_CANCEL};
      bins checker_wins_over_other_redirect = {CHECKER_CANCEL};
      bins uncache_redirect_wins_over_bpu_flush = {UNCACHE_CANCEL};
    }
    stage_shape_width_prediction_control: cross stage_cp, shape_cp, width_cp, prediction_cp, control_cp {
      ignore_bins stage_three_flush_has_no_s1_path = binsof(stage_cp.registered_window_at_s1) &&
        binsof(control_cp.bpu_stage_three_cancels_s0_window);
      ignore_bins stitch_requires_saved_half = binsof(width_cp.rvi_from_saved_half) &&
        !binsof(shape_cp.lane_completes_saved_half) && !binsof(shape_cp.lane_completes_previous_page_half);
      ignore_bins saved_half_lane_is_stitched = !binsof(width_cp.rvi_from_saved_half) &&
        (binsof(shape_cp.lane_completes_saved_half) || binsof(shape_cp.lane_completes_previous_page_half));
      ignore_bins invalid_taken_requires_incomplete_rvi = binsof(prediction_cp.taken_at_incomplete_rvi_tail) &&
        !binsof(width_cp.full_width_encoding);
    }
  endgroup

  frontend_ifu_early_cacheable_window_cg early_control_cov = new;

  always @(posedge clock) begin
    logic [3:0] active_redirects;
    if (!reset && ingress_control_window) begin
      active_redirects = (s0_flush || ingress_canceled) ? ingress_redirects : '0;
      for (int lane = 0; lane < 32; ++lane) begin
        if (ingress_lanes[lane].valid)
          early_control_cov.sample(1'b0, ingress_lanes[lane].shape, ingress_lanes[lane].width,
            ingress_lanes[lane].prediction, effective_early_control(active_redirects), active_redirects);
      end
    end
    if (!reset && s1_control_window) begin
      active_redirects = s1_flush ? {1'b0, redirects} : '0;
      for (int lane = 0; lane < 32; ++lane) begin
        if (s1_lanes[lane].valid &&
            (lane < int'(s1_instruction_count) || s1_lanes[lane].prediction == INVALID_TAKEN) &&
            (s1_lanes[lane].width != STITCHED ||
             {s1_saved_half_pc, s1_saved_half_data} == ingress_saved_payload))
          early_control_cov.sample(1'b1, s1_lanes[lane].shape, s1_lanes[lane].width,
            s1_lanes[lane].prediction, effective_early_control(active_redirects), active_redirects);
      end
    end
  end

  // Preserve the S2 ready and redirect relationship for the whole cacheable window.
  covergroup frontend_ifu_s2_window_control_cg with function sample(
    bit dual, logic [1:0] widths, bit predicted_taken, bit ready_to_advance,
    logic [2:0] redirects);
    option.per_instance = 1;
    owners_cp: coverpoint dual {
      bins one_fetch_block = {1'b0};
      bins two_fetch_blocks = {1'b1};
    }
    widths_cp: coverpoint widths {
      bins rvi_window = {2'b01};
      bins rvc_window = {2'b10};
      bins mixed_rvc_rvi_window = {2'b11};
    }
    prediction_cp: coverpoint predicted_taken {
      bins no_owner_predicted_taken = {1'b0};
      bins owner_predicted_taken = {1'b1};
    }
    readiness_cp: coverpoint ready_to_advance {
      bins downstream_stalled = {1'b0};
      bins downstream_ready = {1'b1};
    }
    redirects_cp: coverpoint redirects {
      bins hold_without_redirect = {3'b000};
      bins checker_redirect_cancels_window = {3'b010};
      bins backend_redirect_cancels_window = {3'b100};
      bins backend_and_checker_redirect_compete = {3'b110};
    }
    owners_width_prediction_control: cross owners_cp, widths_cp, prediction_cp, readiness_cp, redirects_cp {
      // FallThroughPredictor advances to the next 64 B window aligned to 32 B,
      // clipping at 4 KiB. Two consecutive same-page fall-through blocks need
      // at least 33 halfwords, exceeding Ftq.rawTwoFetchValid's 32-halfword limit.
      ignore_bins dual_requires_a_taken_owner =
        binsof(owners_cp.two_fetch_blocks) && binsof(prediction_cp.no_owner_predicted_taken);
      ignore_bins ready_without_control_event =
        binsof(readiness_cp.downstream_ready) && binsof(redirects_cp.hold_without_redirect);
    }
  endgroup

  frontend_ifu_s2_window_control_cg s2_control_cov = new;
  wire s2_predicted_taken = stage2_first.taken || (stage2_second.valid && stage2_second.taken);

  always @(posedge clock) begin
    if (!reset && s2_widths_valid && s2_valid &&
        ((!s2_flush && !s2_ready) || (s2_flush && !output_fire && (|redirects))) &&
        !$isunknown({s2_ready, redirects, stage2_second.valid, s2_predicted_taken}))
      s2_control_cov.sample(stage2_second.valid, s2_widths, s2_predicted_taken, s2_ready,
        s2_flush ? redirects : 3'b0);
  end
endmodule

module frontend_ifu_redirect_lifecycle_funcov (
  input logic clock,
  input logic reset,
  input logic backend_redirect,
  input logic wb_redirect,
  input logic uncache_redirect,
  input logic [2:0] stage_flush,
  input logic s0_fire,
  input logic [56:0] s0_owner,
  input logic s0_saved_half,
  input logic s1_valid,
  input logic s1_accept,
  input logic s1_cacheable,
  input logic [49:0] s1_first_instruction_pc,
  input logic [56:0] s1_owner,
  input logic s1_saved_half,
  input logic [65:0] s1_half_payload,
  input logic [1:0][5:0] s1_enqueue_indices,
  input logic [6:0] s1_accepted_count,
  input logic s2_valid,
  input logic s2_uncache,
  input logic [56:0] s2_owner,
  input logic [66:0] s2_half,
  input logic output_fire,
  input logic [6:0] wb_first_ftq,
  input logic [5:0] wb_enqueue_index,
  input logic [5:0] wb_instruction_count,
  input logic [66:0] wb_half,
  input logic [5:0] uncache_enqueue_index,
  input logic [66:0] uncache_half
);
  localparam logic [6:0] IBUFFER_ENTRIES = 7'd48;
  typedef enum logic [2:0] {
    BACKEND_CLEARS, CHECKER_CLEARS, CHECKER_RETAINS_STALLED, CHECKER_ACCEPTS_S2,
    UNCACHE_RESTARTS, UNCACHE_COMPLETES
  } redirect_e;

  logic previously_reset;
  bit sampled_reset_release;
  logic had_saved_half;
  logic had_first_enqueue_index;
  logic had_valid_pipeline;
  logic backend_cleanup_pending;
  logic backend_half_cleanup_pending;
  logic backend_pointer_cleanup_pending;
  logic checker_pipeline_cleanup_pending;
  logic transition_pending;
  logic next_owner_pending;
  logic next_owner_accepted;
  redirect_e previous_redirect;
  logic had_enqueue_history;
  logic had_half_history;
  logic [5:0] expected_enqueue_index;
  logic [66:0] expected_half;
  logic [56:0] previous_s2_owner;
  logic [56:0] accepted_owner;
  logic uncache_half_pending;
  logic [66:0] uncache_saved_half;
  logic backend_canceled_uncache_half;
  logic cacheable_recovery_held;
  typedef enum logic [1:0] {NO_ENQUEUE_ADVANCE, ADVANCE_WITHIN_RING, ADVANCE_ACROSS_RING_END} enqueue_step_t;
  logic enqueue_step_pending;
  enqueue_step_t expected_enqueue_step;
  logic [5:0] accepted_next_enqueue_index;
  logic [56:0] accepted_enqueue_owner;

  function automatic logic [5:0] advance_index(input logic [5:0] index, input logic [5:0] count);
    logic [6:0] sum;
    sum = {1'b0, index} + {1'b0, count};
    if (sum >= IBUFFER_ENTRIES) sum = sum - IBUFFER_ENTRIES;
    return sum[5:0];
  endfunction

  wire redirects = backend_redirect || wb_redirect || uncache_redirect;
  wire [6:0] enqueue_index_sum = {1'b0, s1_enqueue_indices[0]} + s1_accepted_count;
  wire starts_cacheable_enqueue_step = s1_valid && s1_accept && s1_cacheable &&
    !stage_flush[1] && !stage_flush[2] && !redirects &&
    s1_accepted_count <= 7'd32 && {1'b0, s1_enqueue_indices[0]} < IBUFFER_ENTRIES &&
    s1_enqueue_indices[0] == s1_enqueue_indices[1];
  wire cacheable_enqueue_step_matches = enqueue_step_pending && s2_valid && !s2_uncache &&
    s2_owner == accepted_enqueue_owner &&
    s1_enqueue_indices == {accepted_next_enqueue_index, accepted_next_enqueue_index};
  wire keeps_s2 = s2_valid && s2_owner[56:50] == wb_first_ftq;
  wire checker_state_change = wb_redirect && stage_flush[1:0] == 2'b11 &&
    (keeps_s2 ? !stage_flush[2] && !s2_uncache :
                stage_flush[2] && !output_fire && (s1_valid || s2_valid)) &&
    !$isunknown({s2_valid, output_fire, wb_first_ftq, wb_enqueue_index, wb_instruction_count, wb_half}) &&
    {1'b0, wb_enqueue_index} < IBUFFER_ENTRIES;
  wire uncache_state_change = uncache_redirect && stage_flush == 3'b011 &&
    s2_valid && s2_uncache && output_fire == !uncache_half[66] &&
    !$isunknown({uncache_enqueue_index, uncache_half}) &&
    {1'b0, uncache_enqueue_index} < IBUFFER_ENTRIES;
  wire restored_half = s0_saved_half == expected_half[66] && s1_half_payload == expected_half[65:0];
  wire s2_follows_redirect = previous_redirect == CHECKER_RETAINS_STALLED ?
    s2_valid && s2_owner == previous_s2_owner : !s2_valid;
  wire post_redirect_matches = transition_pending && !s1_valid && s2_follows_redirect &&
    restored_half && s1_enqueue_indices == {expected_enqueue_index, expected_enqueue_index};
  wire recovery_owner_matches = next_owner_accepted && s1_valid && !stage_flush[1] &&
    s1_owner == accepted_owner && s1_saved_half == expected_half[66] &&
    (!expected_half[66] || s1_half_payload == expected_half[65:0]);
  wire fresh_cacheable_owner = recovery_owner_matches && had_half_history && !expected_half[66] &&
    s1_cacheable && s1_first_instruction_pc == s1_owner[49:0];
  wire uncache_half_page_tail = uncache_state_change && uncache_half[66] &&
    (&uncache_half[26:16]) && uncache_half[1:0] == 2'b11;
  wire backend_cancels_uncache_half = backend_redirect && uncache_half_pending &&
    s2_valid && s2_uncache && s2_half == uncache_saved_half &&
    s2_owner[49:0] == uncache_saved_half[65:16] + 50'd1 && !output_fire;
  wire same_cacheable_recovery_owner = s1_valid && !stage_flush[1] &&
    s1_owner == accepted_owner && !s1_saved_half;
  wire clean_cacheable_recovery = (recovery_owner_matches || cacheable_recovery_held) &&
    same_cacheable_recovery_owner && s1_accept && s1_cacheable &&
    s1_first_instruction_pc == s1_owner[49:0] &&
    s1_first_instruction_pc != uncache_saved_half[65:16] &&
    s1_first_instruction_pc != uncache_saved_half[65:16] + 50'd1;

  wire backend_flushes_pipeline = backend_redirect && stage_flush == 3'b111;
  wire checker_flushes_pipeline = !backend_redirect && wb_redirect && stage_flush == 3'b111;

  always_ff @(posedge clock) begin
    previously_reset <= reset;
    if (!reset && previously_reset)
      sampled_reset_release <= 1'b1;
    had_saved_half <= !reset && s0_saved_half;
    had_first_enqueue_index <= !reset && s1_enqueue_indices[0] != '0;
    had_valid_pipeline <= !reset && (s1_valid || s2_valid);
    backend_cleanup_pending <= !reset && backend_flushes_pipeline;
    backend_half_cleanup_pending <= !reset && backend_flushes_pipeline && had_saved_half;
    backend_pointer_cleanup_pending <= !reset && backend_flushes_pipeline && had_first_enqueue_index;
    checker_pipeline_cleanup_pending <= !reset && checker_flushes_pipeline && had_valid_pipeline;
    if (reset) begin
      transition_pending <= 1'b0;
      next_owner_pending <= 1'b0;
      next_owner_accepted <= 1'b0;
      uncache_half_pending <= 1'b0;
      backend_canceled_uncache_half <= 1'b0;
      cacheable_recovery_held <= 1'b0;
      enqueue_step_pending <= 1'b0;
    end else begin
      enqueue_step_pending <= starts_cacheable_enqueue_step;
      if (starts_cacheable_enqueue_step) begin
        accepted_next_enqueue_index <= advance_index(s1_enqueue_indices[0], s1_accepted_count[5:0]);
        accepted_enqueue_owner <= s1_owner;
        if (s1_accepted_count == 7'd0) expected_enqueue_step <= NO_ENQUEUE_ADVANCE;
        else if (enqueue_index_sum >= IBUFFER_ENTRIES) expected_enqueue_step <= ADVANCE_ACROSS_RING_END;
        else expected_enqueue_step <= ADVANCE_WITHIN_RING;
      end
      transition_pending <= 1'b0;
      next_owner_accepted <= 1'b0;
      if (uncache_half_page_tail && !backend_redirect && !wb_redirect) begin
        uncache_half_pending <= 1'b1;
        uncache_saved_half <= uncache_half;
      end else if (redirects || output_fire) begin
        uncache_half_pending <= 1'b0;
      end
      if (redirects) begin
        next_owner_pending <= 1'b0;
        backend_canceled_uncache_half <= backend_cancels_uncache_half;
        cacheable_recovery_held <= 1'b0;
        if (!s0_fire && !$isunknown({backend_redirect, wb_redirect, uncache_redirect})) begin
          had_half_history <= s0_saved_half || (s1_valid && s1_saved_half) || (s2_valid && s2_half[66]);
          if (backend_redirect && stage_flush == 3'b111) begin
            transition_pending <= 1'b1;
            previous_redirect <= BACKEND_CLEARS;
            expected_enqueue_index <= '0;
            expected_half <= '0;
            had_enqueue_history <= (|s1_enqueue_indices) && !$isunknown(s1_enqueue_indices);
          end else if (!backend_redirect && checker_state_change) begin
            transition_pending <= 1'b1;
            if (!keeps_s2) previous_redirect <= CHECKER_CLEARS;
            else if (output_fire) previous_redirect <= CHECKER_ACCEPTS_S2;
            else previous_redirect <= CHECKER_RETAINS_STALLED;
            previous_s2_owner <= s2_owner;
            expected_enqueue_index <= advance_index(wb_enqueue_index, wb_instruction_count);
            expected_half <= wb_half;
          end else if (!backend_redirect && !wb_redirect && uncache_state_change) begin
            transition_pending <= 1'b1;
            previous_redirect <= uncache_half[66] ? UNCACHE_RESTARTS : UNCACHE_COMPLETES;
            expected_enqueue_index <= advance_index(uncache_enqueue_index, {5'b0, !uncache_half[66]});
            expected_half <= uncache_half;
          end
        end
      end else if (s0_fire) begin
        next_owner_accepted <= (post_redirect_matches || next_owner_pending) &&
          !$isunknown(s0_owner) && s0_saved_half == expected_half[66];
        accepted_owner <= s0_owner;
        next_owner_pending <= 1'b0;
      end else if (post_redirect_matches) begin
        next_owner_pending <= 1'b1;
      end
      if (!redirects && backend_canceled_uncache_half) begin
        cacheable_recovery_held <= (recovery_owner_matches || cacheable_recovery_held) &&
          same_cacheable_recovery_owner && !s1_accept;
      end
    end
  end

  covergroup frontend_ifu_redirect_lifecycle_cg @(posedge clock);
    option.per_instance = 1;
    reset_state_cp: coverpoint (!s0_saved_half && !s1_saved_half && s1_half_payload == '0 &&
      s1_enqueue_indices == '0 && !s1_valid && !s2_valid)
      iff (!reset && previously_reset && !sampled_reset_release) {
      bins reset_releases_with_empty_pipeline_and_zero_half_and_enqueue_state = {1'b1};
    }
    backend_cleanup_cp: coverpoint (!s1_valid && !s2_valid && !s0_saved_half &&
      !s1_saved_half && s1_half_payload == '0 && s1_enqueue_indices[0] == '0)
      iff (!reset && backend_cleanup_pending) {
      bins backend_redirect_clears_pipeline_half_and_enqueue_index = {1'b1};
    }
    saved_half_cleanup_cp: coverpoint (!s1_valid && !s2_valid && !s0_saved_half &&
      !s1_saved_half && s1_half_payload == '0) iff (!reset && backend_half_cleanup_pending) {
      bins backend_flush_clears_previously_saved_half_pc_and_data = {1'b1};
    }
    first_enqueue_index_clear_cp: coverpoint (!s1_valid && !s2_valid && s1_enqueue_indices[0] == '0)
      iff (!reset && backend_pointer_cleanup_pending) {
        bins backend_flush_clears_previously_nonzero_first_enqueue_index = {1'b1};
    }
    checker_pipeline_clear_cp: coverpoint (!s1_valid && !s2_valid)
      iff (!reset && checker_pipeline_cleanup_pending) {
        bins checker_flush_empties_previously_valid_pipeline = {1'b1};
    }
    redirect_state_cp: coverpoint previous_redirect iff (!reset && post_redirect_matches) {
      bins backend_redirect_clears_ifu_pipeline_and_half_payload = {BACKEND_CLEARS};
      bins checker_redirect_discards_younger_window_and_restores_selected_payload = {CHECKER_CLEARS};
      bins checker_redirect_keeps_same_stalled_s2_owner = {CHECKER_RETAINS_STALLED};
      bins checker_redirect_allows_same_s2_owner_to_enqueue_before_emptying = {CHECKER_ACCEPTS_S2};
      bins uncache_resend_restores_half_without_advancing_enqueue_index = {UNCACHE_RESTARTS};
      bins uncache_completion_advances_enqueue_index_without_saving_half = {UNCACHE_COMPLETES};
    }
    backend_enqueue_reset_cp: coverpoint (post_redirect_matches && had_enqueue_history)
      iff (!reset && previous_redirect == BACKEND_CLEARS) {
      bins backend_redirect_clears_nonzero_enqueue_history = {1'b1};
    }
    normal_enqueue_index_step_cp: coverpoint expected_enqueue_step
      iff (!reset && cacheable_enqueue_step_matches) {
      bins no_complete_instruction_keeps_both_s1_enqueue_indices = {NO_ENQUEUE_ADVANCE};
      bins accepted_s1_instruction_count_advances_both_enqueue_indices = {ADVANCE_WITHIN_RING};
      bins accepted_s1_instruction_count_wraps_both_enqueue_indices = {ADVANCE_ACROSS_RING_END};
    }
    backend_half_isolation_cp: coverpoint fresh_cacheable_owner
      iff (!reset && !redirects && previous_redirect == BACKEND_CLEARS) {
      bins first_post_backend_redirect_owner_does_not_reuse_old_half = {1'b1};
    }
    checker_half_isolation_cp: coverpoint fresh_cacheable_owner
      iff (!reset && !redirects &&
           (previous_redirect inside {CHECKER_CLEARS, CHECKER_RETAINS_STALLED, CHECKER_ACCEPTS_S2})) {
      bins first_post_checker_redirect_owner_does_not_reuse_old_half = {1'b1};
    }
    backend_uncache_half_isolation_cp: coverpoint clean_cacheable_recovery
      iff (!reset && !redirects && previous_redirect == BACKEND_CLEARS && backend_canceled_uncache_half) {
      bins backend_cancels_saved_uncache_half_before_clean_cacheable_accept = {1'b1};
    }
  endgroup

  frontend_ifu_redirect_lifecycle_cg redirect_cov = new;
endmodule

module frontend_ifu_late_cacheline_fault_funcov (
  input logic clock,
  input logic reset,
  input logic late_first_line_fault,
  input logic late_second_line_tl_fault,
  input logic [1:0] line_refill_fault,
  input logic [1:0] line_clean_refill,
  input logic [1:0][63:0] refill_banks,
  input logic [2:0] late_exception,
  input logic [49:0] main_refill_identity,
  input logic [1:0][49:0] main_line_identities,
  input logic [56:0] main_identity,
  input logic main_valid,
  input logic main_flush,
  input logic main_cross_line,
  input logic main_first_sram_read,
  input logic main_sram_ecc_enabled,
  input logic [1:0][3:0] main_sram_line_ways,
  input logic [7:0][3:0] main_sram_bank_ways,
  input logic [7:0] main_sram_bank_refill,
  input logic main_sram_invalidate,
  input logic [7:0][63:0] main_first_sram_data,
  input logic [7:0] main_first_sram_codes,
  input logic [1:0][67:0] main_sram_meta,
  input logic [1:0] main_sram_meta_code,
  input logic source_valid,
  input logic source_ready,
  input logic source_flush,
  input logic source_accept,
  input logic [56:0] source_identity,
  input logic [46:0] source_half_paddr,
  input logic [1:0][63:0] source_banks,
  input logic [2:0] source_exception,
  input logic source_cacheable,
  input logic source_backend_exception,
  input logic [2:0] source_itlb_exception,
  input logic source_execute_denied,
  input logic source_execute_request_owned,
  input logic source_pmp_only_denied,
  input logic s1_valid,
  input logic s1_ready,
  input logic s1_flush,
  input logic s1_accept,
  input logic [56:0] s1_identity,
  input logic [46:0] s1_half_paddr,
  input logic [1:0][63:0] s1_banks,
  input logic [31:0] s1_first_raw_starts,
  input logic [31:0] s1_first_range,
  input logic s1_saved_half,
  input logic [2:0] s1_input_exception,
  input logic [2:0] s1_exception,
  input logic s1_raw_first_line_ecc,
  input logic s1_ecc_first_line,
  input logic s1_ecc_second_line,
  input logic s2_valid,
  input logic s2_flush,
  input logic [56:0] s2_identity,
  input logic [46:0] s2_half_paddr,
  input logic s2_dual,
  input logic s2_first_fetch_fault_precedes_illegal,
  input logic [49:0] s2_first_aligned_pc,
  input logic [15:0] s2_first_halfword,
  input logic [2:0] s2_exception,
  input logic [6:0] s2_instruction_count,
  input logic output_fire,
  input logic [2:0] output_exception,
  input logic [35:0] s2_first_lane,
  input logic [35:0] output_valid_lanes,
  input logic [35:0] output_enq_enable,
  input logic [35:0] output_exception_mask,
  input logic [35:0] coherent_output
);

  typedef enum logic [3:0] {NO_FAULT, TL_DENIED, TL_CORRUPT, SRAM_ECC,
    SECOND_LINE_TL_DENIED, SECOND_LINE_TL_CORRUPT, SECOND_LINE_SRAM_ECC,
    ITLB_PAGE_FAULT, ITLB_GUEST_PAGE_FAULT, ITLB_ACCESS_FAULT, PMP_ACCESS_FAULT, PROTECTION_ACCESS_FAULT} fault_e;
  logic pending_source;
  logic pending_second_line;
  logic source_stalled;
  logic [56:0] pending_source_owner;
  logic [2:0] pending_source_exception;
  logic s1_owner_valid;
  logic [56:0] s1_owner;
  logic [46:0] s1_owner_half_paddr;
  fault_e s1_input_fault;
  logic [2:0] s1_saved_input_exception;
  logic s1_stalled;
  logic [56:0] s2_owner;
  logic [46:0] s2_owner_half_paddr;
  fault_e s2_fault;
  logic s2_had_stall;
  logic [1:0] clean_sram_pending;
  logic s1_first_half_verified;
  logic [1:0] s1_banks_verified;
  logic [1:0][63:0] s1_returned_banks;
  logic s2_first_half_verified;
  logic [15:0] s2_returned_first_halfword;
  logic s2_legal_suffix_checked;
  logic s2_suffix_uses_next_bank;
  logic s2_suffix_crosses_line;

  wire owned_late_first_line = late_first_line_fault && main_refill_identity == main_line_identities[0];
  wire owned_late_second_line = late_second_line_tl_fault && main_refill_identity == main_line_identities[1];
  wire source_first_line_matches = source_half_paddr[46:5] == main_line_identities[0][49:8];
  wire source_second_line_matches = main_cross_line && source_half_paddr[10:5] != 6'h3f &&
    source_half_paddr[46:5] + 42'd1 == main_line_identities[1][49:8];
  wire [15:0] source_first_halfword = source_banks[0][{source_identity[1:0], 4'b0} +: 16];
  // A stalled MainPipe holds the SRAM data after the read-cycle parity signals are gone.
  wire [1:0] owned_clean_sram, owned_clean_refill, owned_clean_banks;
  wire [1:0][63:0] owned_sram_banks, owned_refill_banks;
  for (genvar bank = 0; bank < 2; ++bank) begin : select_source_bank
    wire [3:0] index = {1'b0, main_identity[4:2]} + 4'(bank);
    wire line = index[3];
    wire line_matches = source_first_line_matches && (!line || source_second_line_matches);
    wire line_fault = line_refill_fault[line];
    wire clean_refill_matches = line_clean_refill[line] && main_refill_identity == main_line_identities[line];
    wire selected_bank_refill = main_sram_bank_refill[index[2:0]];
    wire clear_bank_history = reset || !main_valid || main_flush || source_flush || source_accept ||
      line_fault || main_sram_invalidate;
    wire [63:0] sram_bank = main_first_sram_data[index[2:0]];
    logic [56:0] clean_sram_owner;
    logic [49:0] clean_sram_line;
    logic [63:0] clean_sram_bank;
    logic clean_refill_pending;
    logic [56:0] clean_refill_owner;
    logic [49:0] clean_refill_line;
    logic [63:0] clean_refill_bank;

    wire [106:0] owner_and_line = {main_identity, main_line_identities[line]};
    wire matches_held_sram_line = owner_and_line == {clean_sram_owner, clean_sram_line};
    wire [3:0] expected_sram_way = main_sram_line_ways[line];
    // An unselected bank can return zero with valid parity even when the line hits.
    wire sram_bank_clean = (!line || main_cross_line) && main_sram_ecc_enabled &&
      $onehot(expected_sram_way) && main_sram_bank_ways[index[2:0]] == expected_sram_way &&
      !$isunknown({owner_and_line, sram_bank, expected_sram_way,
        main_first_sram_codes[index[2:0]], main_sram_meta[line], main_sram_meta_code[line]}) &&
      (^sram_bank) == main_first_sram_codes[index[2:0]] &&
      (^main_sram_meta[line]) == main_sram_meta_code[line];
    assign owned_clean_sram[bank] = main_valid && source_identity == main_identity && line_matches &&
      !main_sram_invalidate && !selected_bank_refill && !line_fault &&
      (main_first_sram_read ? sram_bank_clean : clean_sram_pending[bank] && matches_held_sram_line);
    assign owned_sram_banks[bank] = main_first_sram_read ? sram_bank : clean_sram_bank;
    assign owned_clean_refill[bank] = main_valid && clean_refill_pending && line_matches &&
      !line_fault && !main_sram_invalidate && main_identity == clean_refill_owner &&
      source_identity == clean_refill_owner && main_line_identities[line] == clean_refill_line;
    assign owned_refill_banks[bank] = clean_refill_bank;
    assign owned_clean_banks[bank] = !$isunknown(source_banks[bank]) &&
      ((owned_clean_refill[bank] && source_banks[bank] == owned_refill_banks[bank]) ||
       (owned_clean_sram[bank] && source_banks[bank] == owned_sram_banks[bank]));

    always_ff @(posedge clock) begin
      if (clear_bank_history || selected_bank_refill || clean_refill_matches) begin
        clean_sram_pending[bank] <= 1'b0;
      end else if (main_first_sram_read) begin
        clean_sram_pending[bank] <= sram_bank_clean;
        {clean_sram_owner, clean_sram_line} <= owner_and_line;
        clean_sram_bank <= sram_bank;
      end else if (owner_and_line !== {clean_sram_owner, clean_sram_line}) begin
        clean_sram_pending[bank] <= 1'b0;
      end
      if (clear_bank_history ||
          (clean_refill_pending && owner_and_line !== {clean_refill_owner, clean_refill_line})) begin
        clean_refill_pending <= 1'b0;
      end else if (clean_refill_matches && (!line || main_cross_line) &&
          !$isunknown({main_identity, main_refill_identity})) begin
        clean_refill_pending <= 1'b1;
        {clean_refill_owner, clean_refill_line} <= owner_and_line;
        clean_refill_bank <= refill_banks[bank];
      end
    end
  end
  wire [5:0] source_bank_offset = {source_identity[1:0], 4'b0};
  wire owned_clean_refill_half = owned_clean_refill[0] &&
    source_first_halfword == owned_refill_banks[0][source_bank_offset +: 16];
  wire owned_clean_sram_half = owned_clean_sram[0] &&
    source_first_halfword == owned_sram_banks[0][source_bank_offset +: 16];
  wire owned_pending_second_line = pending_source && pending_second_line && main_valid &&
    main_identity == pending_source_owner && !line_refill_fault[0];
  wire matching_source = pending_source && (!pending_second_line || owned_pending_second_line) && source_valid &&
    main_valid && main_identity == pending_source_owner && !source_backend_exception &&
    source_identity == pending_source_owner && source_exception == pending_source_exception;
  wire matching_s1 = s1_owner_valid && s1_valid && s1_identity == s1_owner;
  wire [127:0] s1_banks_from_start = s1_banks >> {s1_identity[1:0], 4'b0};
  wire [2:0] s1_suffix_start = s1_banks_from_start[1:0] == 2'b11 ? 3'd2 : 3'd1;
  wire [31:0] s1_suffix_word = 32'(s1_banks_from_start >> {s1_suffix_start, 4'b0});
  wire s1_suffix_rvi = s1_suffix_word[1:0] == 2'b11;
  wire [2:0] s1_suffix_last = s1_suffix_start + {2'b0, s1_suffix_rvi};
  wire [31:0] s1_suffix_expanded;
  wire s1_suffix_rvc_illegal;
  RvcExpander suffix_expander (
    .io_in({16'b0, s1_suffix_word[15:0]}),
    .io_fsIsOff(1'b1),
    .io_out_bits(s1_suffix_expanded),
    .io_ill(s1_suffix_rvc_illegal)
  );

  // Match the RV64I data and control-flow encodings from Instructions.scala.
  function automatic logic legal_integer_instruction(input logic [31:0] instruction);
    logic [2:0] funct3;
    logic [6:0] funct7;
    funct3 = instruction[14:12];
    funct7 = instruction[31:25];
    case (instruction[6:0])
      7'h17, 7'h37, 7'h6f: return 1'b1;  // AUIPC, LUI, JAL
      7'h67: return funct3 == 3'd0;  // JALR
      7'h63: return !(funct3 inside {3'd2, 3'd3});  // Branch
      7'h03: return funct3 != 3'd7;  // Load
      7'h23: return !funct3[2];  // Store
      7'h13: case (funct3)
        3'd1: return funct7[6:1] == 6'h00;
        3'd5: return funct7[6:1] inside {6'h00, 6'h10};
        default: return 1'b1;
      endcase
      7'h1b: return funct3 == 3'd0 ||
        (funct3 inside {3'd1, 3'd5} && funct7 == 7'h00) || (funct3 == 3'd5 && funct7 == 7'h20);
      7'h33: return funct7 == 7'h00 || (funct7 == 7'h20 && funct3 inside {3'd0, 3'd5});
      7'h3b: return (funct7 == 7'h00 && funct3 inside {3'd0, 3'd1, 3'd5}) ||
        (funct7 == 7'h20 && funct3 inside {3'd0, 3'd5});
      default: return 1'b0;
    endcase
  endfunction

  wire [31:0] s1_suffix_instruction = s1_suffix_rvi ? s1_suffix_word : s1_suffix_expanded;
  wire s1_suffix_decodable = !$isunknown(s1_suffix_word[15:0]) && !$isunknown(s1_suffix_instruction) &&
    (s1_suffix_rvi || s1_suffix_rvc_illegal === 1'b0) && legal_integer_instruction(s1_suffix_instruction);
  wire s1_suffix_uses_next_bank = {1'b0, s1_identity[1:0]} + s1_suffix_last >= 3'd4;
  wire s1_has_fetched_legal_suffix = s1_banks_verified[0] && s1_banks[0] == s1_returned_banks[0] &&
    (!s1_suffix_uses_next_bank || (s1_banks_verified[1] && s1_banks[1] == s1_returned_banks[1])) &&
    s1_saved_half === 1'b0 &&
    !s1_raw_first_line_ecc && s1_half_paddr == s1_owner_half_paddr &&
    s1_first_raw_starts[0] && s1_first_raw_starts[5'(s1_suffix_start)] && s1_first_range[5'(s1_suffix_last)] &&
    s1_suffix_decodable;
  wire fault_e source_protection_fault = !source_cacheable || !main_valid || source_backend_exception ||
    main_identity != source_identity || $isunknown({source_itlb_exception, source_execute_denied}) ? NO_FAULT :
    source_itlb_exception == 3'd1 && source_exception == 3'd1 ? ITLB_PAGE_FAULT :
    source_itlb_exception == 3'd2 && source_exception == 3'd2 ? ITLB_GUEST_PAGE_FAULT :
    source_itlb_exception == 3'd3 && source_exception == 3'd3 ? ITLB_ACCESS_FAULT :
    source_itlb_exception == 3'd0 && source_execute_denied && source_execute_request_owned &&
      !$isunknown(source_half_paddr) && source_exception == 3'd3 ?
      (source_pmp_only_denied === 1'b1 ? PMP_ACCESS_FAULT : PROTECTION_ACCESS_FAULT) : NO_FAULT;
  // Both a TileLink denial and an execute denial encode the same access fault.
  wire clean_source_permission_checks = source_itlb_exception === 3'd0 && source_execute_denied === 1'b0;
  wire fault_e incoming_fault = source_protection_fault != NO_FAULT ? source_protection_fault :
    !matching_source || !clean_source_permission_checks ? NO_FAULT :
    pending_second_line ? (pending_source_exception == 3'd3 ? SECOND_LINE_TL_DENIED : SECOND_LINE_TL_CORRUPT) :
    (pending_source_exception == 3'd3 ? TL_DENIED : TL_CORRUPT);
  wire s1_permission_address_matches = !(s1_input_fault inside {PMP_ACCESS_FAULT, PROTECTION_ACCESS_FAULT}) ||
    s1_half_paddr == s1_owner_half_paddr;
  wire fault_e s1_fault = !matching_s1 || s1_input_exception != s1_saved_input_exception ||
    !s1_permission_address_matches ? NO_FAULT :
    s1_input_fault != NO_FAULT && s1_exception == s1_saved_input_exception &&
      (!(s1_input_fault inside {SECOND_LINE_TL_DENIED, SECOND_LINE_TL_CORRUPT}) || !s1_raw_first_line_ecc) ?
      s1_input_fault :
    s1_ecc_first_line && s1_exception == 3'd5 ? SRAM_ECC :
    s1_ecc_second_line && s1_exception == 3'd5 ? SECOND_LINE_SRAM_ECC : NO_FAULT;
  wire s2_permission_address_matches = !(s2_fault inside {PMP_ACCESS_FAULT, PROTECTION_ACCESS_FAULT}) ||
    s2_half_paddr == s2_owner_half_paddr;
  wire matching_s2 = s2_fault != NO_FAULT && s2_valid && s2_identity == s2_owner && s2_permission_address_matches;
  wire s1_second_line_fault = s1_fault inside {SECOND_LINE_TL_DENIED, SECOND_LINE_TL_CORRUPT, SECOND_LINE_SRAM_ECC};
  wire s2_second_line_fault = s2_fault inside {SECOND_LINE_TL_DENIED, SECOND_LINE_TL_CORRUPT, SECOND_LINE_SRAM_ECC};
  wire [2:0] expected_s2_fault = s2_fault == ITLB_PAGE_FAULT ? 3'd1 :
    s2_fault == ITLB_GUEST_PAGE_FAULT ? 3'd2 :
    (s2_fault inside {ITLB_ACCESS_FAULT, PMP_ACCESS_FAULT, PROTECTION_ACCESS_FAULT,
      TL_DENIED, SECOND_LINE_TL_DENIED}) ? 3'd3 : 3'd5;
  wire owned_fault_delivered = matching_s2 && !s2_flush && output_fire &&
    output_exception == expected_s2_fault && s2_exception == expected_s2_fault &&
    s2_instruction_count == 7'd1 && $onehot(s2_first_lane) &&
    output_valid_lanes == s2_first_lane && output_enq_enable == s2_first_lane &&
    output_exception_mask == s2_first_lane && coherent_output == s2_first_lane;
  wire second_line_source_flushed = (owned_pending_second_line &&
    (main_flush || (matching_source && source_flush && !source_accept))) ||
    (owned_late_second_line && main_flush);
  wire second_line_fault_delivered = owned_fault_delivered && s2_second_line_fault && s2_had_stall;
  wire verified_fetch_fault_before_illegal = s2_valid && !s2_flush && output_fire &&
    s2_first_fetch_fault_precedes_illegal && s2_first_half_verified &&
    s2_identity == s2_owner && s2_half_paddr == s2_owner_half_paddr &&
    s2_first_halfword == s2_returned_first_halfword;
  wire verified_fault_truncates_fetched_suffix = owned_fault_delivered && s2_legal_suffix_checked &&
    s2_first_aligned_pc == s2_owner[49:0] && s2_half_paddr == s2_owner_half_paddr &&
    s2_first_halfword == s2_returned_first_halfword;

  always_ff @(posedge clock) begin
    if (reset) begin
      pending_source <= 1'b0;
      pending_second_line <= 1'b0;
      source_stalled <= 1'b0;
      s1_owner_valid <= 1'b0;
      s1_input_fault <= NO_FAULT;
      s1_stalled <= 1'b0;
      s2_fault <= NO_FAULT;
      s2_first_half_verified <= 1'b0;
      s2_legal_suffix_checked <= 1'b0;
    end else begin
      if (source_flush || source_accept || !main_valid || main_flush ||
          (pending_source && (main_identity !== pending_source_owner ||
            (pending_second_line && line_refill_fault[0])))) begin
        pending_source <= 1'b0;
        source_stalled <= 1'b0;
      end else if ((owned_late_first_line || owned_late_second_line) && !pending_source &&
          !$isunknown({main_identity, late_exception})) begin
        pending_source <= 1'b1;
        pending_second_line <= owned_late_second_line && !owned_late_first_line;
        pending_source_owner <= main_identity;
        pending_source_exception <= late_exception;
      end else if (matching_source && !source_ready) begin
        source_stalled <= 1'b1;
      end

      // The late ECC outputs come from the MainPipe registers written on the
      // same edge that transfers the source owner into IFU S1.
      if (s1_flush || s1_accept) s1_owner_valid <= 1'b0;
      if (source_accept && !source_flush && !s1_flush) begin
        s1_owner_valid <= !$isunknown(source_identity);
        s1_owner <= source_identity;
        s1_owner_half_paddr <= source_half_paddr;
        s1_first_half_verified <= owned_clean_refill_half || owned_clean_sram_half;
        // An ITLB fault can leave a tag-shaped address without a valid translation.
        s1_banks_verified <= source_cacheable && source_itlb_exception === 3'd0 &&
          source_half_paddr[4:0] == source_identity[4:0] ? owned_clean_banks : '0;
        s1_returned_banks <= source_banks;
        s1_input_fault <= incoming_fault;
        s1_saved_input_exception <= source_exception;
        s1_stalled <= matching_source && source_stalled;
      end else if (s1_fault != NO_FAULT && !s1_ready && !s1_flush) begin
        s1_stalled <= 1'b1;
      end

      if (s2_flush || output_fire) begin
        s2_fault <= NO_FAULT;
        s2_first_half_verified <= 1'b0;
        s2_legal_suffix_checked <= 1'b0;
      end
      if (s1_accept && !s1_flush && !s2_flush) begin
        s2_owner <= s1_identity;
        s2_owner_half_paddr <= s1_owner_half_paddr;
        s2_fault <= s1_fault;
        s2_had_stall <= s1_stalled;
        s2_first_half_verified <= matching_s1 && s1_half_paddr == s1_owner_half_paddr &&
          !$isunknown(s1_half_paddr) && s1_first_half_verified;
        s2_returned_first_halfword <= s1_returned_banks[0][{s1_owner[1:0], 4'b0} +: 16];
        s2_legal_suffix_checked <= matching_s1 && s1_has_fetched_legal_suffix;
        s2_suffix_uses_next_bank <= s1_suffix_uses_next_bank;
        s2_suffix_crosses_line <= s1_suffix_uses_next_bank && (&s1_identity[4:2]);
      end
    end
  end

  covergroup frontend_ifu_late_first_line_fault_cg @(posedge clock);
    option.per_instance = 1;
    first_line_stalled_fault_cp: coverpoint s2_fault
      iff (!reset && owned_fault_delivered && s2_had_stall) {
        bins stalled_first_line_denial_preserves_access_fault_owner = {TL_DENIED};
        bins stalled_first_line_tl_corruption_preserves_hardware_error_owner = {TL_CORRUPT};
        bins stalled_first_line_ecc_preserves_hardware_error_owner = {SRAM_ECC};
    }
    first_line_tl_flushed_cp: coverpoint
      ((owned_late_first_line && main_flush) ||
       (pending_source && !pending_second_line && main_valid && main_identity == pending_source_owner && main_flush) ||
       (matching_source && !pending_second_line && source_flush && !source_accept) ||
       ((s1_fault inside {TL_DENIED, TL_CORRUPT}) && s1_flush && !s1_accept) ||
       (matching_s2 && (s2_fault inside {TL_DENIED, TL_CORRUPT}) && s2_flush && !output_fire))
      iff (!reset) {
      bins flush_cancels_window_with_owned_first_line_tl_fault = {1'b1};
    }
    first_line_ecc_flushed_cp: coverpoint
      ((s1_fault == SRAM_ECC && s1_flush && !s1_accept) ||
       (matching_s2 && s2_fault == SRAM_ECC && s2_flush && !output_fire)) iff (!reset) {
      bins flush_cancels_window_with_owned_first_line_ecc = {1'b1};
    }
    protection_fault_cp: coverpoint s2_fault iff (!reset && owned_fault_delivered) {
      bins itlb_page_fault_delivers_matching_first_slot = {ITLB_PAGE_FAULT};
      bins itlb_guest_page_fault_delivers_matching_first_slot = {ITLB_GUEST_PAGE_FAULT};
      bins itlb_access_fault_delivers_matching_first_slot = {ITLB_ACCESS_FAULT};
      bins pmp_denial_delivers_matching_first_slot = {PMP_ACCESS_FAULT};
      bins combined_protection_check_denial_delivers_matching_first_slot = {PROTECTION_ACCESS_FAULT};
    }
  endgroup

  frontend_ifu_late_first_line_fault_cg late_fault_cov = new;

  covergroup frontend_ifu_fetch_exception_priority_cg @(posedge clock);
    option.per_instance = 1;
    fetch_exception_priority_cp: coverpoint s2_dual iff (!reset && verified_fetch_fault_before_illegal) {
      bins single_block_fetch_exception_precedes_illegal_compressed_encoding = {1'b0};
      bins dual_block_fetch_exception_precedes_illegal_compressed_encoding = {1'b1};
    }
    fetched_suffix_fault_cp: coverpoint s2_fault iff (!reset && verified_fault_truncates_fetched_suffix) {
      bins protection_fault_discards_fetched_legal_suffix = {PMP_ACCESS_FAULT, PROTECTION_ACCESS_FAULT};
      bins second_line_fault_discards_fetched_legal_suffix =
        {SECOND_LINE_TL_DENIED, SECOND_LINE_TL_CORRUPT, SECOND_LINE_SRAM_ECC};
    }
    fetched_suffix_cross_bank_cp: coverpoint s2_suffix_uses_next_bank
      iff (!reset && verified_fault_truncates_fetched_suffix) {
        bins fault_discards_legal_suffix_with_bytes_in_next_bank = {1'b1};
    }
    fetched_suffix_cross_line_cp: coverpoint s2_suffix_crosses_line
      iff (!reset && verified_fault_truncates_fetched_suffix) {
      bins fault_discards_legal_suffix_with_bytes_in_next_cacheline = {1'b1};
    }
  endgroup

  frontend_ifu_fetch_exception_priority_cg fetch_exception_priority_cov = new;

  // The RTL merges line errors into the fetch block's exception metadata.
  covergroup frontend_ifu_second_cacheline_fault_diagnostic_cg @(posedge clock);
    option.per_instance = 1;
    second_line_tl_source_cp: coverpoint late_exception
      iff (!reset && main_valid && owned_late_second_line) {
        bins first_tl_error_hits_only_second_cacheline_denied = {3'd3};
        bins first_tl_error_hits_only_second_cacheline_corrupt = {3'd5};
    }
    second_line_stall_cp: coverpoint s1_fault
      iff (!reset && s1_second_line_fault && !s1_ready && !s1_flush) {
        bins second_cacheline_tl_denial_stalls_owned_s1_window = {SECOND_LINE_TL_DENIED};
        bins second_cacheline_tl_corruption_stalls_owned_s1_window = {SECOND_LINE_TL_CORRUPT};
        bins second_cacheline_ecc_stalls_owned_s1_window = {SECOND_LINE_SRAM_ECC};
    }
    second_line_source_flush_cp: coverpoint second_line_source_flushed iff (!reset) {
        bins flush_discards_owned_second_cacheline_refill_error = {1'b1};
    }
    second_line_ifu_flush_cp: coverpoint ((s1_second_line_fault && s1_flush) ||
      (matching_s2 && s2_second_line_fault && s2_flush && !output_fire)) iff (!reset) {
        bins flush_discards_owned_second_cacheline_fault = {1'b1};
    }
    second_line_head_delivery_cp: coverpoint s2_fault iff (!reset && second_line_fault_delivered) {
        bins second_cacheline_tl_denial_delivers_merged_window_access_fault = {SECOND_LINE_TL_DENIED};
        bins second_cacheline_tl_corruption_delivers_merged_window_hardware_error = {SECOND_LINE_TL_CORRUPT};
        bins second_cacheline_ecc_delivers_merged_window_exception = {SECOND_LINE_SRAM_ECC};
    }
  endgroup

  frontend_ifu_second_cacheline_fault_diagnostic_cg second_line_fault_diagnostic_cov = new;
endmodule

module frontend_ifu_dual_line_fault_funcov (
  input logic clock,
  input logic reset,
  input logic main_disjoint_lines,
  input logic main_shared_first_line,
  input logic main_flush,
  input logic [1:0][56:0] main_window,
  input logic [2:0] main_new_second_line_tl_fault,
  input logic main_first_line_fault,
  input logic source_accept,
  input logic [1:0][56:0] source_window,
  input logic [2:0] source_second_exception,
  input logic s1_valid,
  input logic s1_ready,
  input logic s1_accept,
  input logic s1_flush,
  input logic [1:0][56:0] s1_window,
  input logic [2:0] s1_first_exception,
  input logic [2:0] s1_second_exception,
  input logic s1_second_line_ecc,
  input logic s1_second_block_tail_ecc,
  input logic s1_first_invalid_taken,
  input logic [5:0] s1_first_instr_count,
  input logic s1_first_ends_with_rvi_low_half,
  input logic s2_valid,
  input logic s2_output_stalled,
  input logic s2_flush,
  input logic [1:0][56:0] s2_window,
  input logic [2:0] s2_first_exception,
  input logic [2:0] s2_second_exception,
  input logic [49:0] s2_first_end_half_pc,
  input logic [35:0] s2_first_lane,
  input logic [35:0] s2_second_owner_lanes,
  input logic [35:0] s2_cross_block_lanes,
  input logic [35:0][49:0] s2_lane_pc,
  input logic [35:0] coherent_output,
  input logic output_fire,
  input logic [35:0] output_lanes,
  input logic [35:0] output_exception_mask,
  input logic [2:0] output_exception
);
  typedef enum logic [1:0] {NO_FAULT, TL_DENIAL, TL_CORRUPTION, SRAM_ECC} fault_t;
  logic [2:0] pending_tl_exception;
  logic [1:0][56:0] pending_tl_window;
  logic pending_tl_shared_first_line;
  logic s1_owned;
  logic s1_shared_first_line;
  logic [1:0][56:0] s1_owned_window;
  logic [2:0] s1_tl_exception;
  logic s1_stalled;
  fault_t s2_fault;
  logic [1:0][56:0] s2_owned_window;
  logic s2_had_stall;
  logic s2_shared_first_line;
  logic [5:0] first_instr_count;
  logic crosses_from_first;
  fault_t flushed_stalled_s1;
  fault_t flushed_stalled_s2;
  logic [1:0][56:0] flushed_s1_window;

  wire main_two_line_window = main_disjoint_lines || main_shared_first_line;
  wire source_tl_matches = pending_tl_exception != 3'd0 && main_two_line_window &&
    !main_first_line_fault && pending_tl_shared_first_line == main_shared_first_line &&
    pending_tl_window == main_window &&
    pending_tl_window == source_window && source_second_exception == pending_tl_exception;
  wire matching_s1 = s1_owned && s1_valid && s1_window == s1_owned_window;
  wire s1_owned_line_ecc = s1_shared_first_line ? s1_second_block_tail_ecc : s1_second_line_ecc;
  wire fault_t s1_fault =
    matching_s1 && s1_first_exception == 3'd0 ? (
      s1_second_exception != 3'd0 && s1_tl_exception == s1_second_exception ?
        (s1_tl_exception == 3'd3 ? TL_DENIAL : TL_CORRUPTION) :
      s1_owned_line_ecc && s1_second_exception == 3'd5 ? SRAM_ECC : NO_FAULT) : NO_FAULT;
  wire matching_s2 = s2_valid && s2_fault != NO_FAULT && s2_window == s2_owned_window;
  wire [35:0] second_fault_lane = s2_first_lane << first_instr_count;
  wire [35:0] first_prefix = second_fault_lane - s2_first_lane;
  wire [49:0] expected_fault_pc = s2_owned_window[1][49:0] - {49'b0, crosses_from_first};
  wire [2:0] expected_fault_exception = s2_fault == TL_DENIAL ? 3'd3 : 3'd5;
  wire s2_exception_matches = s2_first_exception == 3'd0 && s2_second_exception == expected_fault_exception;
  logic fault_lane_pc_matches;

  always_comb begin
    fault_lane_pc_matches = 1'b0;
    for (int lane = 0; lane < 36; ++lane)
      if (second_fault_lane[lane])
        fault_lane_pc_matches = s2_lane_pc[lane] == expected_fault_pc &&
          s2_cross_block_lanes[lane] == crosses_from_first;
  end

  wire second_owner_fault_delivered = matching_s2 && !s2_flush && output_fire &&
    s2_exception_matches &&
    (first_instr_count != 0 || crosses_from_first) &&
    (!crosses_from_first || s2_first_end_half_pc == expected_fault_pc) &&
    $onehot(second_fault_lane) && fault_lane_pc_matches &&
    output_lanes == (first_prefix | second_fault_lane) && coherent_output == output_lanes &&
    (s2_second_owner_lanes & output_lanes) == second_fault_lane &&
    output_exception_mask == second_fault_lane && output_exception == expected_fault_exception;
  wire dual_line_fault_delivered = second_owner_fault_delivered && !s2_shared_first_line;
  wire tail_fault_delivered_on_shared_line = second_owner_fault_delivered && s2_shared_first_line &&
    expected_fault_pc[49:5] == s2_owned_window[0][49:5];

  always_ff @(posedge clock) begin
    if (reset) begin
      pending_tl_exception <= 3'd0;
      s1_owned <= 1'b0;
      s1_tl_exception <= 3'd0;
      s1_stalled <= 1'b0;
      s2_fault <= NO_FAULT;
      s2_had_stall <= 1'b0;
    end else begin
      if (!main_two_line_window || main_flush || main_first_line_fault || source_accept ||
          (pending_tl_exception != 3'd0 &&
            (pending_tl_window !== main_window || pending_tl_shared_first_line !== main_shared_first_line)))
        pending_tl_exception <= 3'd0;
      else if (pending_tl_exception == 3'd0 && (main_new_second_line_tl_fault inside {3'd3, 3'd5}) &&
          !$isunknown(main_window)) begin
        pending_tl_exception <= main_new_second_line_tl_fault;
        pending_tl_window <= main_window;
        pending_tl_shared_first_line <= main_shared_first_line;
      end

      if (s1_flush) s1_owned <= 1'b0;
      else if (source_accept) begin
        s1_owned <= main_two_line_window && !main_flush && !$isunknown(source_window) &&
          source_window == main_window;
        s1_owned_window <= source_window;
        s1_shared_first_line <= main_shared_first_line;
        s1_tl_exception <= source_tl_matches ? pending_tl_exception : 3'd0;
        s1_stalled <= 1'b0;
      end else if (s1_accept) s1_owned <= 1'b0;
      else if (s1_fault != NO_FAULT && !s1_ready) s1_stalled <= 1'b1;

      if (s2_flush || output_fire) s2_fault <= NO_FAULT;
      if (matching_s2 && s2_exception_matches && !s2_flush && s2_output_stalled)
        s2_had_stall <= 1'b1;
      if (s1_accept && !s1_flush && !s2_flush) begin
        s2_fault <= s1_first_invalid_taken ? NO_FAULT : s1_fault;
        s2_owned_window <= s1_window;
        s2_had_stall <= 1'b0;
        s2_shared_first_line <= s1_shared_first_line;
        first_instr_count <= s1_first_instr_count;
        crosses_from_first <= s1_first_ends_with_rvi_low_half;
      end
    end
  end

  covergroup frontend_ifu_dual_line_fault_cg @(posedge clock);
    option.per_instance = 1;
    second_owner_stall_cp: coverpoint s1_fault iff (!reset && !s1_ready && !s1_flush) {
      bins second_owner_denial_stalls = {TL_DENIAL};
      bins second_owner_corruption_stalls = {TL_CORRUPTION};
      bins second_owner_ecc_stalls = {SRAM_ECC};
    }
    second_owner_flush_cp: coverpoint ((s1_fault != NO_FAULT && s1_flush) ||
      (matching_s2 && s2_flush && !output_fire)) iff (!reset) {
      bins two_line_window_with_second_owner_fault_is_discarded = {1'b1};
    }
    second_owner_fault_lane_cp: coverpoint s2_fault iff (!reset && dual_line_fault_delivered) {
      bins second_owner_tl_denial_keeps_first_prefix_and_marks_second_lane = {TL_DENIAL};
      bins second_owner_tl_corruption_keeps_first_prefix_and_marks_second_lane = {TL_CORRUPTION};
      bins second_owner_ecc_keeps_first_prefix_and_marks_second_lane = {SRAM_ECC};
    }
    second_owner_crossing_rvi_cp: coverpoint crosses_from_first iff (!reset && dual_line_fault_delivered) {
      bins second_line_fault_marks_rvi_starting_in_first_line = {1'b1};
    }
    second_owner_tail_fault_on_shared_line_cp: coverpoint s2_fault iff (!reset && tail_fault_delivered_on_shared_line) {
      bins second_block_tail_tl_denial_marks_start_on_shared_first_line = {TL_DENIAL};
      bins second_block_tail_tl_corruption_marks_start_on_shared_first_line = {TL_CORRUPTION};
      bins second_block_tail_ecc_marks_start_on_shared_first_line = {SRAM_ECC};
    }
  endgroup

  frontend_ifu_dual_line_fault_cg dual_line_fault_cov = new;

  covergroup frontend_ifu_dual_line_fault_flush_cg with function sample(fault_t s1_kind, fault_t s2_kind);
    option.per_instance = 1;
    stalled_s1_flush_cp: coverpoint s1_kind {
      bins stalled_s1_denial_drops_before_s2 = {TL_DENIAL};
      bins stalled_s1_corruption_drops_before_s2 = {TL_CORRUPTION};
      bins stalled_s1_ecc_drops_before_s2 = {SRAM_ECC};
    }
    stalled_s2_flush_cp: coverpoint s2_kind {
      bins stalled_window_denial_drops_from_s2_without_enqueue = {TL_DENIAL};
      bins stalled_window_corruption_drops_from_s2_without_enqueue = {TL_CORRUPTION};
      bins stalled_window_ecc_drops_from_s2_without_enqueue = {SRAM_ECC};
    }
  endgroup

  frontend_ifu_dual_line_fault_flush_cg dual_line_fault_flush_cov = new;
  wire stalled_s1_flush = s1_fault != NO_FAULT && s1_stalled && s1_flush && !s1_first_invalid_taken;
  wire fault_t confirmed_s1_flush = !s1_valid && (!s2_valid || s2_window != flushed_s1_window) ?
    flushed_stalled_s1 : NO_FAULT;
  wire fault_t confirmed_s2_flush = !s2_valid ? flushed_stalled_s2 : NO_FAULT;

  always @(posedge clock) begin
    if (reset) begin
      flushed_stalled_s1 <= NO_FAULT;
      flushed_stalled_s2 <= NO_FAULT;
    end else begin
      dual_line_fault_flush_cov.sample(confirmed_s1_flush, confirmed_s2_flush);
      // IFU S1 fire can remain asserted on the flush edge; the flush still masks S2 valid.
      flushed_stalled_s1 <= stalled_s1_flush ? s1_fault : NO_FAULT;
      if (stalled_s1_flush) flushed_s1_window <= s1_window;
      flushed_stalled_s2 <= matching_s2 && s2_exception_matches && s2_had_stall &&
        s2_flush && !output_fire ? s2_fault : NO_FAULT;
    end
  end
endmodule
