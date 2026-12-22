module frontend_ifu_compact_funcov (
  input logic clock,
  input logic reset,
  input logic s1_transfer,
  input logic s1_req_is_uncache,
  input logic s1_fire,
  input logic s1_valid,
  input logic s1_ready,
  input logic s1_flush,
  input logic [1:0][6:0] s1_owner,
  input logic [1:0][49:0] s1_block_pc,
  input logic s1_use_uncache,
  input logic [5:0] s1_spec_instr_count,
  input logic s0_fire,
  input logic [49:0] s0_first_pc,
  input logic s0_saved_half,
  input logic s1_cacheable,
  input logic [31:0] s1_raw_starts,
  input logic [31:0] s1_first_range,
  input logic [31:0] s1_total_range,
  input logic [31:0] s1_predicted_taken_mask,
  input logic [4:0] s1_first_taken_offset,
  input logic s1_first_taken,
  input logic s1_second_taken,
  input logic s1_second_valid,
  input logic s1_first_end_half,
  input logic s1_first_invalid_taken,
  input logic s1_tail_half,
  input logic s1_first_invalid_cuts_second,
  input logic [6:0] s1_instruction_count,
  input logic [1:0][49:0] s1_tail_pc,
  input logic [1:0][15:0] s1_tail_data,
  input logic s1_saved_half,
  input logic [49:0] s1_saved_pc,
  input logic [15:0] s1_saved_data,
  input logic [15:0] s1_new_high_half,
  input logic [31:0] s1_sequential_boundary_word,
  input logic s1_sequential_boundary,
  input logic s2_valid,
  input logic s2_fire,
  input logic s2_first_valid,
  input logic s2_flush,
  input logic s2_cacheable,
  input logic s2_dual,
  input logic [1:0][2:0] s2_fetch_exception,
  input logic s2_first_taken,
  input logic s2_second_taken,
  input logic [1:0][4:0] s2_taken_offset,
  input logic [6:0] s2_instruction_count,
  input logic [5:0] s2_previous_enqueue_ptr,
  input logic [1:0] s2_shift,
  input logic [49:0] s2_first_block_pc,
  input logic [49:0] s2_second_block_pc,
  input logic [5:0] s2_first_block_size,
  input logic [5:0] s2_second_block_size,
  input logic [1:0][6:0] s2_owner,
  input logic s2_saved_half,
  input logic [49:0] s2_saved_pc,
  input logic [15:0] s2_saved_data,
  input logic s2_use_uncache,
  input logic [35:0] aligned_valid,
  input logic [35:0] aligned_rvc,
  input logic [35:0] aligned_predicted_taken,
  input logic [35:0] aligned_invalid_taken,
  input logic [35:0] aligned_second_block,
  input logic [35:0] aligned_cross_block,
  input logic [35:0][49:0] aligned_pc,
  input logic [35:0][49:0] jump_offset,
  input logic [35:0][31:0] aligned_data,
  input logic [35:0][4:0] aligned_offset,
  input logic [35:0][1:0] branch_type,
  input logic [35:0][1:0] ras_action,
  input logic [35:0] predecode_is_rvc,
  input logic [35:0][2:0] trigger_pc_hits,
  input logic [35:0] expansion_illegal,
  input logic fs_is_off,
  input logic [35:0][31:0] expanded_data,
  input logic [35:0] fixed_valid,
  input logic [35:0] checker_fixed_taken,
  input logic output_valid,
  input logic output_ready,
  input logic source_aligned_delivery,
  input logic source_tail_completion,
  input logic [35:0] output_present_lanes,
  input logic [35:0] output_enq_enable,
  input logic output_ftq_tails_available,
  input logic [35:0] output_ftq_tails,
  input logic [35:0] output_lanes,
  input logic [35:0][31:0] output_data,
  input logic [35:0][9:0] output_foldpc,
  input logic [35:0][6:0] output_ftq,
  input logic [35:0][4:0] output_offset,
  input logic [35:0] output_rvc,
  input logic [35:0] output_predicted_taken,
  input logic [35:0][3:0] output_triggered,
  input logic [35:0] output_exception_mask,
  input logic [2:0] output_exception,
  input logic [2:0] output_exception_context,
  input logic [5:0] output_capacity_hint,
  input logic [6:0] output_topdown_reason,
  input logic wb_valid,
  input logic wb_enable,
  input logic wb_redirect,
  input logic uncache_redirect,
  input logic backend_redirect,
  input logic [5:0] wb_count,
  input logic [1:0][6:0] wb_owner,
  input logic [1:0][49:0] wb_block_pc,
  input logic [5:0] wb_enqueue_base,
  input logic checker_request,
  input logic checker_redirect,
  input logic checker_fault_index_valid,
  input logic [5:0] checker_fault_index,
  input logic checker_fault_details_available,
  input logic [48:0] checker_fault_pc,
  input logic [1:0][2:0] checker_perf_fault,
  input logic checker_invalid_taken,
  input logic checker_non_cfi_taken,
  input logic [49:0] checker_target,
  input logic checker_block_select,
  input logic checker_cross_block,
  input logic checker_rvc,
  input logic checker_taken,
  input logic [4:0] checker_end_offset,
  input logic [1:0] checker_branch_type,
  input logic [1:0] checker_ras_action,
  input logic wb_redirect_valid,
  input logic [6:0] wb_redirect_ftq,
  input logic [49:0] wb_redirect_pc,
  input logic [49:0] wb_redirect_target,
  input logic [4:0] wb_redirect_offset,
  input logic [5:0] wb_redirect_attributes,
  input logic [1:0] wb_half_valid,
  input logic [1:0][49:0] wb_half_pc,
  input logic [1:0][15:0] wb_half_data
);

  typedef struct packed {
    logic [31:0] data;
    logic [9:0] foldpc;
    logic [6:0] ftq;
    logic [4:0] offset;
    logic rvc;
    logic predicted_taken;
    logic [3:0] triggered;
  } lane_t;
  typedef enum logic [2:0] {
    NO_FAULT, JAL_NOT_TAKEN, JALR_NOT_TAKEN, RETURN_NOT_TAKEN, NON_CFI_TAKEN, INVALID_TAKEN
  } fault_e;
  typedef struct packed {
    logic [49:0] target;
    logic [49:0] block_pc;
    logic [6:0] ftq;
    logic [4:0] end_offset;
    logic [1:0] branch_type;
    logic [1:0] ras_action;
    logic block_select;
    logic cross_block;
    logic invalid_taken;
    logic non_cfi_taken;
    logic rvc;
    logic taken;
  } predicted_redirect_t;
  typedef enum logic [2:0] {
    SINGLE_BLOCK_WINDOW, DUAL_BLOCK_WINDOW, CROSSES_CACHELINE, COMPLETES_SAVED_HALF,
    COMPLETES_PREVIOUS_PAGE_HALF
  } window_shape_e;
  typedef enum logic [1:0] {COMPRESSED_START, FULL_WIDTH_START, STITCHED_RVI} width_e;
  typedef enum logic [1:0] {
    NOT_TAKEN_LANE, PREDICTED_TAKEN_LANE, INVALID_TAKEN_LANE, NON_CFI_TAKEN_LANE
  } prediction_e;
  typedef enum logic [2:0] {
    DELIVERED, HELD_AT_IBUFFER, CANCELED_BY_CHECKER, CANCELED_BY_BACKEND,
    CANCELED_WITH_BACKEND_AND_CHECKER, CHECKER_REDIRECTS_INVALID_TAIL
  } delivery_e;
  typedef struct packed {
    logic [31:0] raw_instruction;
    logic is_rvc;
    logic predicted_taken;
    logic invalid_taken;
    logic second_block;
    logic cross_block;
    logic [4:0] end_offset;
    logic pd_is_rvc;
    logic [1:0] branch_type;
    logic [1:0] ras_action;
    logic [49:0] jump_offset;
    logic [31:0] expanded_instruction;
  } predecode_lane_t;
  typedef bit [49:0] half_pc_t;
  predecode_lane_t untriggered_predecode[half_pc_t];

  lane_t [35:0] output_payload;
  lane_t [35:0] stalled_payload;
  logic [35:0][49:0] active_output_pc, stalled_active_pc;
  logic [113:0] stalled_controls;
  logic stalled;
  logic stalled_dual_owner;
  logic held_on_multiple_edges;
  logic stalled_payload_changed;
  logic [1:0][6:0] stalled_owner;
  int unsigned dual_payload_change_count;
  int unsigned dual_capacity_hint_mismatch_count;
  int unsigned dual_release_state_mismatch_count;
  lane_t [35:0] full_output_payload;
  lane_t [35:0] stalled_full_payload;
  logic [5:0] stalled_capacity_hint;
  logic [6:0] stalled_topdown_reason;
  logic [5:0] stalled_enqueue_base;
  logic [1:0][49:0] stalled_block_pc;
  logic stalled_full_payload_known;
  logic stalled_full_payload_changed;
  logic dual_release_pending;
  logic release_has_new_s2;
  logic release_has_distinct_owners;
  logic release_second_valid;
  logic [1:0][6:0] release_owner;
  logic [1:0][49:0] release_pc;
  logic [5:0] release_enqueue_base;
  logic [2:0] release_sideband_changes;
  logic release_full_stall_verified;
  logic [1:0] stalled_payload_cancel_source;
  typedef struct packed {
    logic [1:0][6:0] ftq;
    logic [1:0][49:0] pc;
    logic [5:0] enqueue_base;
    logic [5:0] count;
    logic dual;
    logic delivered_both_owners;
    logic clean_prediction;
    logic not_taken_checker_request;
    fault_e retained_instruction_fault;
    logic preserves_fault_prefix;
    logic drops_fault_suffix;
    logic retains_fault_between_prefix_and_suffix;
    logic enqueued;
  } writeback_owner_t;

  writeback_owner_t writeback_owner;
  logic writeback_pending;
  logic writeback_waiting_for_enqueue;
  logic waiting_writeback_is_ordinary;
  logic waiting_writeback_has_checker_redirect;
  logic [1:0] observed_checker_target_kinds;
  logic [2:0] observed_checker_owner_kinds;
  logic [5:0] next_enqueue_ptr;
  logic expected_ptr_valid;

  logic stitch_pending;
  logic [31:0] stitched_instruction;
  logic [49:0] stitched_pc;
  logic cross_block_word_valid;
  logic [31:0] cross_block_word;
  logic [1:0][6:0] cross_block_owners;
  logic [1:0][49:0] cross_block_pcs;

  logic contiguous_lanes;
  logic [35:0] delivered_owner_tails;
  logic sequential_owner_lanes;
  logic ordered_owner_lanes;
  logic first_owner;
  logic second_owner;
  logic skips_compressed_looking_high_half;
  logic independent_compressed_boundary;
  logic checked_high_pc_carry;
  logic [1:0] boundary_region;
  bit [1:0] delivered_boundary_regions;
  logic boundary_window_matches;
  logic output_pc_matches_owner;
  logic adjacent_rvc_slots;
  logic raw_rvi_preserved;
  logic legal_rvc_expansion_matches;
  logic [1:0] checked_end_widths;
  logic illegal_rvc_lane_delivered;
  logic [35:0] expected_illegal_lanes;
  logic [35:0] coherent_output;
  logic [35:0] fp_rvc_lane;
  logic [35:0] predecode_match;
  logic predecode_non_cfi_seen;
  logic [2:0] checked_predecode_kinds;
  logic [35:0] call_or_return;
  logic [35:0] crossing_rvi;
  logic second_block_high_half_is_start;
  logic [35:0] source_one_before_clipping;
  logic [35:0] raw_second_block_before_clipping;
  logic [35:0] stitch_lanes;
  logic enqueues_stitched_high_half;
  logic [35:0] fault_mask;
  logic [35:0] fault_candidates;
  logic [35:0] younger_lanes;
  logic [35:0] older_lanes;
  logic [35:0] jal_faults;
  logic [35:0] jalr_faults;
  logic [35:0] non_cfi_faults;
  logic [35:0] cfi_taken_slots;
  logic [35:0] cfi_taken_before_position_15;
  logic [35:0] cross_taken_position_15;
  logic [1:0][49:0] taken_jal_target;
  logic [1:0] taken_jal_valid;
  logic [1:0] taken_jal_rvc;
  logic [15:0] taken_offsets;
  logic [1:0] taken_branch_width;
  logic [2:0][1:0] taken_indirect_width;
  logic [15:0] wb_taken_offsets;
  logic [1:0] wb_taken_branch_width;
  logic [2:0][1:0] wb_taken_indirect_width;
  logic wb_taken_jal;
  logic wb_not_taken;
  logic [2:0] verified_jump_kinds;
  logic [15:0] verified_taken_offsets;
  logic [2:0] verified_indirect_forms;
  logic [1:0][6:0] checked_taken_owner;
  logic [1:0][49:0] checked_taken_block_pc;
  logic checked_taken_dual;
  fault_e first_fault;
  logic first_source_slot_seen;
  logic second_source_slot_seen;
  logic second_source_slots_match;
  logic rvi_crossing_precedes_second_block_slot;
  logic rvc_before_second_block_start;
  logic second_block_suppressed_by_range;
  logic younger_cross_taken;
  logic younger_invalid_fault;
  int unsigned fault_count;
  logic fault_inputs_known;
  logic checker_has_entries;
  logic checker_has_fault;
  logic checker_all_not_taken;
  logic [4:0] checker_taken_kinds;
  logic [15:0] checker_taken_offsets;
  logic [3:0] checker_jump_faults;
  bit [4:0] seen_checker_taken_kinds;
  bit [15:0] seen_checker_taken_offsets;
  bit [3:0] seen_checker_jump_faults;
  logic not_taken_checker_pending;
  logic [5:0] first_fault_slot;
  logic checker_pending;
  logic pending_encoded_invalid_tail;
  logic pending_conditional_invalid_tail;
  window_shape_e pending_window_shape;
  logic checked_dual_window;
  logic first_block_wins_two_block_faults;
  logic first_block_delivers_before_second_fault;
  logic second_block_start_delivered;
  fault_e pending_fault;
  logic [5:0] pending_fault_index;
  logic [48:0] pending_fault_pc;
  logic competing_faults;
  logic later_invalid_taken;
  logic clipped_younger_taken_cfi;
  logic clipped_younger_taken_before_position_15;
  logic clipped_younger_cross_taken;
  logic clipped_younger_jump_fault;
  logic later_non_cfi;
  logic fault_window_clipped;
  logic cross_boundary_fault;
  logic cross_boundary_non_cfi_at_position_15;
  logic single_unpredicted_compressed_jump;
  logic [3:0] verified_jump_fault_forms;
  logic without_jal;
  logic without_jalr;
  predicted_redirect_t expected_redirect;
  logic canceled_opposite_checker_pending;
  logic preceding_checker_request;
  logic preceding_checker_wb_enable;
  logic checker_writeback_before_bubble;
  logic checker_bubble_confirmed;
  logic [6:0] preceding_correction_ftq;
  logic [49:0] preceding_correction_pc;
  logic [49:0] preceding_correction_target;
  logic preceding_correction_taken;
  logic half_writeback_pending;
  logic half_writeback_accepted;
  logic half_writeback_install_pending;
  logic unused_half_candidate_pending;
  logic half_writeback_second;
  logic [6:0] half_writeback_recovery_ftq;
  logic [49:0] half_writeback_pc;
  logic [15:0] half_writeback_data;
  logic s2_invalid_tail_pending;
  logic s2_invalid_tail_dual;
  logic s2_invalid_tail_dual_range;
  logic s2_invalid_tail_second;
  logic [1:0][6:0] s2_invalid_tail_owners;
  logic [1:0][49:0] s2_invalid_tail_block_pcs;
  logic [49:0] s2_invalid_tail_pc;
  logic [15:0] s2_invalid_low_half;
  logic [6:0] s2_invalid_tail_count;
  logic pending_dual_invalid_tail;
  logic [15:0] pending_invalid_low_half;

  wire [1:0][49:0] s2_block_pc = {s2_second_block_pc, s2_first_block_pc};
  wire clean_s1_transfer = s1_transfer && s1_cacheable;
  wire [31:0] raw_starts_in_window = s1_raw_starts & s1_total_range;
  wire [5:0] first_block_starts = 6'($countones(raw_starts_in_window & s1_first_range));
  wire [5:0] total_block_starts = 6'($countones(raw_starts_in_window));
  wire matches_first_taken = s1_first_taken && !s1_second_taken && !s1_first_end_half &&
    first_block_starts != 6'd0 &&
    s1_predicted_taken_mask == (32'b1 << (first_block_starts - 6'd1));
  wire matches_second_taken = s1_second_valid && !s1_first_taken && s1_second_taken &&
    !s1_tail_half && first_block_starts != 6'd0 && total_block_starts > first_block_starts &&
    s1_predicted_taken_mask == (32'b1 << (total_block_starts - 6'd1));
  wire first_taken_index_matches = s1_valid && s1_first_taken && !s1_second_taken &&
    !s1_first_end_half && first_block_starts != 6'd0 &&
    s1_predicted_taken_mask == (32'b1 << (first_block_starts - 6'd1));
  wire second_taken_index_matches = s1_valid && s1_second_valid &&
    !s1_first_taken && s1_second_taken && !s1_tail_half &&
    first_block_starts != 6'd0 && total_block_starts > first_block_starts &&
    s1_predicted_taken_mask == (32'b1 << (total_block_starts - 6'd1));
  wire taken_index_matches = first_taken_index_matches || second_taken_index_matches;
  wire clean_cacheable_stage = s2_valid && s2_cacheable && !s2_flush;
  wire cross_block_source_matches = cross_block_word_valid && s2_dual &&
    s2_owner[1] == s2_owner[0] + 7'd1 && s2_owner == cross_block_owners && s2_block_pc == cross_block_pcs;
  wire output_fire = output_valid && output_ready && (|output_lanes);
  wire ibuffer_present = clean_cacheable_stage && output_valid && |output_lanes;
  wire ibuffer_fire = ibuffer_present && output_ready;
  wire clean_delivery = ibuffer_fire && output_exception == 3'b0;
  wire dual_owner_delivery = clean_delivery && s2_dual && first_owner && second_owner &&
    s2_owner[1] == s2_owner[0] + 7'd1 && output_pc_matches_owner && contiguous_lanes &&
    coherent_output == output_lanes && fault_candidates == '0 &&
    (output_exception_mask & output_lanes) == '0;
  wire [35:0] second_block_lanes = aligned_second_block | aligned_cross_block;
  // The generated interface elides isLastInFtqEntry. Compare its source expression
  // on enqueued lanes with the boundaries visible in the delivered FTQ pointers.
  wire [35:0] projected_entry_tails = output_enq_enable ^
    (~(second_block_lanes ^ (second_block_lanes >> 1)) & (output_enq_enable >> 1));
  wire owner_tails_agree = contiguous_lanes && output_enq_enable == output_lanes &&
    (projected_entry_tails & output_lanes) == delivered_owner_tails;
  wire [35:0] first_block_valid_lanes = aligned_valid & ~second_block_lanes;
  wire [35:0] rvc_lanes = output_lanes & output_rvc;
  wire [35:0] rvi_lanes = output_lanes & ~output_rvc;
  wire [35:0] coherent_rvc = coherent_output & rvc_lanes;
  wire [35:0] coherent_rvi = coherent_output & rvi_lanes;
  wire [5:0] output_count = 6'($countones(output_lanes));
  wire [35:0] first_exception_lane = 36'b1 << s2_shift;
  wire [35:0] second_accepted_lanes = output_lanes & second_block_lanes;
  wire [35:0] second_exception_lane = second_accepted_lanes & (~second_accepted_lanes + 36'd1);
  wire first_block_has_illegal_rvc = |(expected_illegal_lanes & ~second_block_lanes);
  wire [1:0] block_has_fetch_exception = {
    s2_fetch_exception[1] inside {3'd1, 3'd2, 3'd3, 3'd5},
    s2_fetch_exception[0] inside {3'd1, 3'd2, 3'd3, 3'd5}};
  wire accepted_exception_lanes = ibuffer_fire && contiguous_lanes && output_pc_matches_owner &&
    output_lanes == fixed_valid && coherent_output == output_lanes &&
    output_present_lanes == aligned_valid && output_enq_enable == fixed_valid &&
    (output_lanes & first_exception_lane) == first_exception_lane &&
    (expansion_illegal & fixed_valid) == expected_illegal_lanes &&
    !$isunknown({s2_fetch_exception[0], s2_dual, expected_illegal_lanes,
      output_lanes, output_exception_mask, output_exception});
  wire first_fetch_fault_wins = accepted_exception_lanes && block_has_fetch_exception[0] &&
    output_exception == s2_fetch_exception[0] && output_exception_mask == first_exception_lane &&
    output_lanes == first_exception_lane && (first_exception_lane & second_block_lanes) == '0;
  wire [35:0] accepted_exception_mask = output_lanes & output_exception_mask;
  wire [35:0] first_accepted_exception = accepted_exception_mask & (~accepted_exception_mask + 36'd1);
  wire fetch_fault_delivery = output_valid && output_ready &&
    (output_exception inside {3'd1, 3'd2, 3'd3, 3'd5});
  wire fetch_exception_over_illegal_rvc = fetch_fault_delivery &&
    (|(accepted_exception_mask & output_rvc & expected_illegal_lanes));
  wire fetch_fault_blocks_normal_suffix = fetch_fault_delivery && accepted_exception_mask != '0 &&
    (output_lanes & ~accepted_exception_mask & ~(first_accepted_exception - 36'd1)) == '0;
  wire ordered_second_block_fault = accepted_exception_lanes && s2_dual &&
    s2_owner[1] == s2_owner[0] + 7'd1 &&
    s2_fetch_exception[0] == 3'd0 && block_has_fetch_exception[1] &&
    (first_exception_lane & second_block_lanes) == '0 && (|second_exception_lane) &&
    second_accepted_lanes == (output_lanes & ~(second_exception_lane - 36'd1));
  wire first_illegal_rvc_wins = ordered_second_block_fault && first_block_has_illegal_rvc &&
    output_exception == 3'd4 && output_exception_mask == expected_illegal_lanes;
  wire second_fetch_fault_wins = ordered_second_block_fault && !first_block_has_illegal_rvc &&
    output_exception == s2_fetch_exception[1] && output_exception_mask == second_exception_lane &&
    second_accepted_lanes == second_exception_lane;
  wire [35:0] fetch_exception_lane = first_fetch_fault_wins ? first_exception_lane : second_exception_lane;
  wire [34:0] younger_fetch_exception_slots = 35'(~(fetch_exception_lane | (fetch_exception_lane - 36'd1)));
  logic younger_predecode_cleared;
  always_comb begin
    younger_predecode_cleared = (|younger_fetch_exception_slots) &&
      (aligned_valid[34:0] & younger_fetch_exception_slots) === 35'b0 &&
      (output_enq_enable[34:0] & younger_fetch_exception_slots) === 35'b0;
    for (int lane = 0; lane < 35; ++lane)
      if (younger_fetch_exception_slots[lane])
        younger_predecode_cleared &= {branch_type[lane], ras_action[lane]} === 4'b0;
  end
  wire fetch_exception_ignores_invalid_suffix = (first_fetch_fault_wins || second_fetch_fault_wins) &&
    younger_predecode_cleared;
  wire [6:0] lanes_after_shift = 7'd36 - {5'b0, s2_shift};
  wire [6:0] expected_compact_count = s2_instruction_count < lanes_after_shift ?
    s2_instruction_count : lanes_after_shift;
  wire checked_compact_rank = clean_delivery && contiguous_lanes &&
    coherent_output == output_lanes && {1'b0, output_count} == expected_compact_count &&
    (output_lanes & (~output_lanes + 36'd1)) == (36'b1 << s2_shift);
  // A full 32-halfword window fits 30 instructions when each block contains its own RVI.
  wire full_mixed_dual_delivery = dual_owner_delivery && checked_compact_rank && sequential_owner_lanes &&
    !s2_saved_half && aligned_pc[int'(s2_shift)] == s2_first_block_pc &&
    output_present_lanes == aligned_valid && output_enq_enable == aligned_valid &&
    output_count == 6'd30 && (|(coherent_rvc & ~second_block_lanes)) &&
    (|(coherent_rvc & second_block_lanes)) && (|(coherent_rvi & ~second_block_lanes)) &&
    (|(coherent_rvi & aligned_second_block & ~aligned_cross_block));
  wire [6:0] enqueue_pointer_sum = {1'b0, s2_previous_enqueue_ptr} + s2_instruction_count;
  wire [5:0] following_enqueue_base = 6'(enqueue_pointer_sum >= 7'd48 ?
    enqueue_pointer_sum - 7'd48 : enqueue_pointer_sum);
  wire [113:0] output_controls = {output_present_lanes, output_enq_enable, output_exception_mask,
    output_exception, output_exception_context};
  wire stalled_payload_matches = stalled && s2_dual == stalled_dual_owner &&
    s2_owner[0] == stalled_owner[0] && s2_block_pc[0] == stalled_block_pc[0] &&
    (!s2_dual || (s2_owner[1] == stalled_owner[1] && s2_block_pc[1] == stalled_block_pc[1])) &&
    s2_previous_enqueue_ptr == stalled_enqueue_base && active_output_pc == stalled_active_pc &&
    output_payload == stalled_payload && output_controls == stalled_controls && !stalled_payload_changed;
  wire payload_held = ibuffer_present && stalled_payload_matches;
  wire stalled_payload_canceled = s2_valid && s2_cacheable && s2_flush && !output_valid &&
    stalled_payload_matches &&
    !$isunknown({backend_redirect, wb_redirect});
  always_ff @(posedge clock) begin
    if (reset) stalled_payload_cancel_source <= '0;
    else stalled_payload_cancel_source <= stalled_payload_canceled === 1'b1 ?
      {backend_redirect, wb_redirect} : 2'b00;
  end
  wire dual_payload_held = payload_held && stalled_dual_owner && s2_dual;
  wire dual_nonempty_fire = dual_payload_held && output_ready && first_owner && second_owner &&
    s2_block_pc[1] == stalled_block_pc[1] && coherent_output == output_lanes;
  wire [5:0] required_capacity_hint = s1_fire ?
    (s1_use_uncache ? 6'd1 : s1_spec_instr_count) : s2_instruction_count[5:0];
  wire [2:0] full_payload_changes = {output_topdown_reason != stalled_topdown_reason,
    output_capacity_hint != stalled_capacity_hint, full_output_payload != stalled_full_payload};
  wire full_payload_comparable = stalled_full_payload_known &&
    !$isunknown({full_output_payload, output_capacity_hint, output_topdown_reason});
  wire successor_owners_distinct = s1_owner[0] != s2_owner[0] && s1_owner[0] != s2_owner[1] &&
    (!s1_second_valid || (s1_owner[1] != s2_owner[0] && s1_owner[1] != s2_owner[1]));
  wire released_s2_has_advanced = release_has_new_s2 ?
    (release_has_distinct_owners && s2_valid && s2_previous_enqueue_ptr == release_enqueue_base &&
      s2_dual == release_second_valid &&
      s2_owner[0] == release_owner[0] && s2_first_block_pc == release_pc[0] &&
      (!release_second_valid || (s2_owner[1] == release_owner[1] && s2_second_block_pc == release_pc[1]))) :
    !s2_valid;
  wire ordered_dual_output = output_valid && output_ready && first_owner && second_owner &&
    ordered_owner_lanes && coherent_output == output_lanes && s2_owner[0] != s2_owner[1];
  wire stable_dual_release = output_valid && output_ready && stalled_dual_owner && stalled_payload_matches;
  wire ordered_dual_accept = dual_owner_delivery && ordered_owner_lanes;
  wire verified_full_compact_delivery;
  wire verified_stalled_dual_accept = ordered_dual_accept && verified_full_compact_delivery &&
    dual_nonempty_fire && {1'b0, output_count} == s2_instruction_count &&
    output_capacity_hint == required_capacity_hint && s2_previous_enqueue_ptr < 6'd48;
  wire verified_full_dual_accept = verified_stalled_dual_accept && full_payload_comparable &&
    !stalled_full_payload_changed && full_payload_changes == '0;

  function automatic logic [9:0] fold_pc(input logic [49:0] half_pc);
    return half_pc[9:0] ^ half_pc[19:10] ^ half_pc[29:20] ^
      half_pc[39:30] ^ {1'b0, half_pc[48:40]};
  endfunction

  function automatic logic [49:0] jal_half_offset(
    input logic [31:0] instruction, input logic is_rvc);
    if (is_rvc)
      return 50'($signed({instruction[12], instruction[8], instruction[10:9], instruction[6],
        instruction[7], instruction[2], instruction[11], instruction[5:3]}));
    return 50'($signed({instruction[31], instruction[19:12], instruction[20], instruction[30:21]}));
  endfunction

  function automatic logic [49:0] branch_half_offset(
    input logic [31:0] instruction, input logic is_rvc);
    if (is_rvc)
      return 50'($signed({instruction[12], instruction[6:5], instruction[2],
        instruction[11:10], instruction[4:3]}));
    return 50'($signed({instruction[31], instruction[7], instruction[30:25], instruction[11:8]}));
  endfunction

  // RV64 compressed encodings accepted by this Frontend, including Zcb and Zcmop.
  // The high bit marks a legal encoding. Illegal inputs have no expected data payload.
  function automatic logic [32:0] expected_rvc(input logic [15:0] raw, input logic fs_off);
    logic [4:0] rd, rs2, rs1_prime, rs2_prime;
    logic [11:0] ci, word_disp, double_disp;
    logic [20:0] jump;
    logic [12:0] branch;
    logic [5:0] shift_amount;
    rd = raw[11:7];
    rs2 = raw[6:2];
    rs1_prime = {2'b01, raw[9:7]};
    rs2_prime = {2'b01, raw[4:2]};
    ci = {{7{raw[12]}}, raw[6:2]};
    shift_amount = {raw[12], raw[6:2]};
    word_disp = {5'b0, raw[5], raw[12:10], raw[6], 2'b0};
    double_disp = {4'b0, raw[6:5], raw[12:10], 3'b0};
    jump = {20'(jal_half_offset({16'b0, raw}, 1'b1)), 1'b0};
    branch = {12'(branch_half_offset({16'b0, raw}, 1'b1)), 1'b0};

    case ({raw[1:0], raw[15:13]})
      5'b00000: return {|raw[12:5], 2'b0, raw[10:7], raw[12:11], raw[5], raw[6],
        2'b0, 5'd2, 3'd0, rs2_prime, 7'h13};
      5'b00001: return {!fs_off, double_disp, rs1_prime, 3'd3, rs2_prime, 7'h07};
      5'b00010: return {1'b1, word_disp, rs1_prime, 3'd2, rs2_prime, 7'h03};
      5'b00011: return {1'b1, double_disp, rs1_prime, 3'd3, rs2_prime, 7'h03};
      5'b00100: begin
        if (raw[12]) return '0;
        case (raw[11:10])
          2'd0: return {1'b1, 10'b0, raw[5], raw[6], rs1_prime, 3'd4, rs2_prime, 7'h03};
          2'd1: return {1'b1, 10'b0, raw[5], 1'b0, rs1_prime, raw[6] ? 3'd1 : 3'd5, rs2_prime, 7'h03};
          2'd2: return {1'b1, 7'b0, rs2_prime, rs1_prime, 3'd0, 3'b0, raw[5], raw[6], 7'h23};
          2'd3: return {!raw[6], 7'b0, rs2_prime, rs1_prime, 3'd1, 3'b0, raw[5], 1'b0, 7'h23};
        endcase
      end
      5'b00101: return {!fs_off, double_disp[11:5], rs2_prime, rs1_prime, 3'd3, double_disp[4:0], 7'h27};
      5'b00110: return {1'b1, word_disp[11:5], rs2_prime, rs1_prime, 3'd2, word_disp[4:0], 7'h23};
      5'b00111: return {1'b1, double_disp[11:5], rs2_prime, rs1_prime, 3'd3, double_disp[4:0], 7'h23};

      5'b01000: return {1'b1, (rd == 5'd0 ? 32'h00000013 : {ci, rd, 3'd0, rd, 7'h13})};
      5'b01001: return {|rd, ci, rd, 3'd0, rd, 7'h1b};
      5'b01010: return {1'b1, ci, 5'd0, 3'd0, rd, 7'h13};
      5'b01011: begin
        if (ci == 12'd0 && rd[4] == 1'b0 && rd[0]) return {1'b1, 32'h00000013};
        if (rd == 5'd2)
          return {|ci, {3{raw[12]}}, raw[4:3], raw[5], raw[2], raw[6], 4'b0, rd, 3'd0, rd, 7'h13};
        return {|ci, {15{raw[12]}}, raw[6:2], rd, 7'h37};
      end
      5'b01100: begin
        case (raw[11:10])
          2'd0: return {1'b1, 6'h00, shift_amount, rs1_prime, 3'd5, rs1_prime, 7'h13};
          2'd1: return {1'b1, 6'h10, shift_amount, rs1_prime, 3'd5, rs1_prime, 7'h13};
          2'd2: return {1'b1, ci, rs1_prime, 3'd7, rs1_prime, 7'h13};
          2'd3: begin
            case ({raw[12], raw[6:5]})
              3'd0: return {1'b1, 7'h20, rs2_prime, rs1_prime, 3'd0, rs1_prime, 7'h33};
              3'd1: return {1'b1, 7'h00, rs2_prime, rs1_prime, 3'd4, rs1_prime, 7'h33};
              3'd2: return {1'b1, 7'h00, rs2_prime, rs1_prime, 3'd6, rs1_prime, 7'h33};
              3'd3: return {1'b1, 7'h00, rs2_prime, rs1_prime, 3'd7, rs1_prime, 7'h33};
              3'd4: return {1'b1, 7'h20, rs2_prime, rs1_prime, 3'd0, rs1_prime, 7'h3b};
              3'd5: return {1'b1, 7'h00, rs2_prime, rs1_prime, 3'd0, rs1_prime, 7'h3b};
              3'd6: return {1'b1, 7'h01, rs2_prime, rs1_prime, 3'd0, rs1_prime, 7'h33};
              3'd7: begin
                case (raw[4:2])
                  3'd0: return {1'b1, 12'h0ff, rs1_prime, 3'd7, rs1_prime, 7'h13};
                  3'd1: return {1'b1, 12'h604, rs1_prime, 3'd1, rs1_prime, 7'h13};
                  3'd2: return {1'b1, 7'h04, 5'd0, rs1_prime, 3'd4, rs1_prime, 7'h3b};
                  3'd3: return {1'b1, 12'h605, rs1_prime, 3'd1, rs1_prime, 7'h13};
                  3'd4: return {1'b1, 7'h04, 5'd0, rs1_prime, 3'd0, rs1_prime, 7'h3b};
                  3'd5: return {1'b1, 12'hfff, rs1_prime, 3'd4, rs1_prime, 7'h13};
                  default: return '0;
                endcase
              end
            endcase
          end
        endcase
      end
      5'b01101: return {1'b1, jump[20], jump[10:1], jump[11], jump[19:12], 5'd0, 7'h6f};
      5'b01110, 5'b01111: return {1'b1, branch[12], branch[10:5], 5'd0, rs1_prime,
        2'b0, raw[13], branch[4:1], branch[11], 7'h63};

      5'b10000: return {1'b1, 6'h00, shift_amount, rd, 3'd1, rd, 7'h13};
      5'b10001, 5'b10011: return {(raw[14] ? |rd : !fs_off), 3'b0, raw[4:2],
        raw[12], raw[6:5], 3'b0, 5'd2, 3'd3, rd, raw[14] ? 7'h03 : 7'h07};
      5'b10010: return {|rd, 4'b0, raw[3:2], raw[12], raw[6:4], 2'b0, 5'd2, 3'd2, rd, 7'h03};
      5'b10100: begin
        if (rs2 == 5'd0) begin
          if (rd == 5'd0) return {raw[12], 32'h00100073};
          return {1'b1, 12'd0, rd, 3'd0, 4'd0, raw[12], 7'h67};
        end
        if (raw[12]) return {1'b1, 7'd0, rs2, rd, 3'd0, rd, 7'h33};
        return {1'b1, 12'd0, rs2, 3'd0, rd, 7'h13};
      end
      5'b10101, 5'b10111: return {(raw[14] || !fs_off), 3'b0, raw[9:7], raw[12], rs2, 5'd2, 3'd3,
        raw[11:10], 3'b0, raw[14] ? 7'h23 : 7'h27};
      5'b10110: return {1'b1, 4'b0, raw[8:7], raw[12], rs2, 5'd2, 3'd2, raw[11:9], 2'b0, 7'h23};
      default: return '0;
    endcase
    return '0;
  endfunction

  function automatic logic [1:0] address_boundary_region(input logic [48:0] half_pc);
    return {(&half_pc[48:12]), (~|half_pc[48:12])};
  endfunction

  function automatic logic [1:0] decode_branch(input logic [6:0] opcode);
    case (opcode)
      7'h63: return 2'd1;
      7'h6f: return 2'd2;
      7'h67: return 2'd3;
      default: return 2'd0;
    endcase
  endfunction

  function automatic logic [1:0] indirect_ras_action(input logic [31:0] instruction);
    logic [4:0] rd;
    logic [4:0] rs1;
    rd = instruction[11:7];
    rs1 = instruction[19:15];
    return {(rd inside {5'd1, 5'd5}), (rs1 inside {5'd1, 5'd5}) && rd != rs1};
  endfunction

  always_comb begin
    bit lane_gap;
    bit seen_enqueued_lane;
    int previous_enqueued_lane;
    logic effective_owner;
    logic [49:0] owner_base;
    logic [49:0] expected_pc;
    logic [32:0] expected_expansion;
    fault_e lane_fault;

    output_payload = '0;
    coherent_output = '0;
    fp_rvc_lane = '0;
    predecode_match = '0;
    predecode_non_cfi_seen = 1'b0;
    checked_predecode_kinds = '0;
    call_or_return = '0;
    crossing_rvi = '0;
    second_block_high_half_is_start = 1'b0;
    source_one_before_clipping = aligned_valid & second_block_lanes;
    raw_second_block_before_clipping = aligned_valid & aligned_second_block;
    stitch_lanes = '0;
    enqueues_stitched_high_half = 1'b0;
    fault_mask = '0;
    fault_candidates = '0;
    younger_lanes = '0;
    older_lanes = '0;
    jal_faults = '0;
    jalr_faults = '0;
    non_cfi_faults = '0;
    cfi_taken_slots = '0;
    cfi_taken_before_position_15 = '0;
    cross_taken_position_15 = '0;
    taken_jal_target = '0;
    taken_jal_valid = '0;
    taken_jal_rvc = '0;
    taken_offsets = '0;
    taken_branch_width = '0;
    taken_indirect_width = '0;
    first_fault = NO_FAULT;
    younger_cross_taken = 1'b0;
    younger_invalid_fault = 1'b0;
    fault_count = 0;
    fault_inputs_known = !$isunknown({aligned_valid, aligned_invalid_taken});
    checker_has_entries = 1'b0;
    checker_has_fault = 1'b0;
    checker_all_not_taken = 1'b1;
    checker_taken_kinds = '0;
    checker_taken_offsets = '0;
    checker_jump_faults = '0;
    first_fault_slot = '0;
    first_owner = 1'b0;
    second_owner = 1'b0;
    first_source_slot_seen = 1'b0;
    second_source_slot_seen = 1'b0;
    second_source_slots_match = 1'b1;
    rvi_crossing_precedes_second_block_slot = 1'b0;
    rvc_before_second_block_start = 1'b0;
    second_block_start_delivered = 1'b0;
    skips_compressed_looking_high_half = 1'b0;
    independent_compressed_boundary = 1'b0;
    checked_high_pc_carry = 1'b0;
    boundary_region = address_boundary_region(s2_first_block_pc[48:0]);
    boundary_window_matches = (|boundary_region) && !$isunknown({boundary_region, output_lanes});
    output_pc_matches_owner = !$isunknown(output_lanes);
    adjacent_rvc_slots = 1'b0;
    raw_rvi_preserved = 1'b0;
    legal_rvc_expansion_matches = 1'b0;
    checked_end_widths = '0;
    illegal_rvc_lane_delivered = 1'b0;
    expected_illegal_lanes = '0;
    contiguous_lanes = 1'b1;
    delivered_owner_tails = '0;
    sequential_owner_lanes = 1'b1;
    ordered_owner_lanes = 1'b1;
    lane_gap = 1'b0;
    seen_enqueued_lane = 1'b0;
    previous_enqueued_lane = 0;

    for (int slot = 0; slot < 36; ++slot) begin
      effective_owner = aligned_second_block[slot] || aligned_cross_block[slot];
      second_block_high_half_is_start |= aligned_valid[slot] &&
        aligned_pc[slot] == s2_second_block_pc;
      owner_base = effective_owner ? s2_second_block_pc : s2_first_block_pc;
      expected_pc = owner_base + {45'b0, aligned_offset[slot]} -
        (aligned_rvc[slot] ? 50'd0 : 50'd1);
      expected_expansion = $isunknown({aligned_data[slot][15:0], fs_is_off}) ? 'x :
        expected_rvc(aligned_data[slot][15:0], fs_is_off);
      expected_illegal_lanes[slot] = fixed_valid[slot] && aligned_rvc[slot] &&
        aligned_data[slot][1:0] != 2'b11 && !expected_expansion[32];
      full_output_payload[slot] = {output_data[slot], output_foldpc[slot], output_ftq[slot],
        output_offset[slot], output_rvc[slot], output_predicted_taken[slot], output_triggered[slot]};
      active_output_pc[slot] = '0;
      if (output_present_lanes[slot]) begin
        output_payload[slot] = full_output_payload[slot];
        active_output_pc[slot] = aligned_pc[slot];
      end
      if (output_lanes[slot]) begin
        if (slot < 35 && output_lanes[slot + 1])
          delivered_owner_tails[slot] = output_ftq[slot] != output_ftq[slot + 1];
        else
          delivered_owner_tails[slot] = 1'b1;
        if (s2_saved_half && slot == int'(s2_shift))
          expected_pc = stitched_pc;
        output_pc_matches_owner &= aligned_pc[slot][48:0] == expected_pc[48:0] &&
          (!(s2_saved_half && slot == int'(s2_shift)) || stitch_pending);
        boundary_window_matches &= aligned_pc[slot][48:0] == expected_pc[48:0] &&
          address_boundary_region(aligned_pc[slot][48:0]) == boundary_region &&
          (!(s2_saved_half && slot == int'(s2_shift)) || stitch_pending);
        contiguous_lanes &= !lane_gap;
        coherent_output[slot] = aligned_valid[slot] && output_rvc[slot] == aligned_rvc[slot] &&
          output_foldpc[slot] == fold_pc(aligned_pc[slot]) && output_data[slot] == expanded_data[slot] &&
          output_offset[slot] == aligned_offset[slot] && output_ftq[slot] == s2_owner[effective_owner];
        raw_rvi_preserved |= coherent_output[slot] && !output_rvc[slot] && !expansion_illegal[slot] &&
          aligned_data[slot][1:0] == 2'b11 && aligned_data[slot] == output_data[slot];
        legal_rvc_expansion_matches |= coherent_output[slot] && output_rvc[slot] &&
          !expansion_illegal[slot] && expected_expansion == {1'b1, output_data[slot]};
        if (coherent_output[slot] && !aligned_cross_block[slot] &&
            !(s2_saved_half && slot == int'(s2_shift)) &&
            aligned_rvc[slot] == (aligned_data[slot][1:0] != 2'b11) &&
            aligned_pc[slot][48:0] == expected_pc[48:0])
          checked_end_widths[aligned_rvc[slot]] = 1'b1;
        if (coherent_output[slot] && output_rvc[slot] && aligned_data[slot][1:0] != 2'b11 &&
            expansion_illegal[slot] && expected_expansion[32] == 1'b0 && output_exception_mask[slot] &&
            aligned_pc[slot][48:0] == expected_pc[48:0]) begin
          illegal_rvc_lane_delivered |= output_exception == 3'd4 &&
            s2_fetch_exception[0] == 3'd0 && s2_fetch_exception[effective_owner] == 3'd0;
        end
        predecode_match[slot] = coherent_output[slot] && !expansion_illegal[slot] &&
          branch_type[slot] == decode_branch(output_data[slot][6:0]);
        predecode_non_cfi_seen |= predecode_match[slot] && branch_type[slot] == 2'd0;
        if (predecode_match[slot] && aligned_pc[slot][48:0] == expected_pc[48:0]) begin
          case (branch_type[slot])
            2'd0: checked_predecode_kinds[0] |= ras_action[slot] == 2'b00 &&
              !aligned_predicted_taken[slot] && !aligned_invalid_taken[slot];
            2'd1: checked_predecode_kinds[1] |= jump_offset[slot] == branch_half_offset(aligned_data[slot], aligned_rvc[slot]) &&
              (aligned_rvc[slot] ? {aligned_data[slot][15:13], aligned_data[slot][1:0]} inside {5'b11001, 5'b11101} :
                aligned_data[slot][6:0] == 7'h63);
            2'd2: checked_predecode_kinds[2] |= jump_offset[slot] == jal_half_offset(aligned_data[slot], aligned_rvc[slot]) &&
              (aligned_rvc[slot] ? {aligned_data[slot][15:13], aligned_data[slot][1:0]} == 5'b10101 :
                aligned_data[slot][6:0] == 7'h6f);
            default: begin end
          endcase
        end
        fp_rvc_lane[slot] = coherent_output[slot] && output_rvc[slot] &&
          s2_fetch_exception[0] == 3'd0 && s2_fetch_exception[effective_owner] == 3'd0 &&
          {aligned_data[slot][1:0], aligned_data[slot][15:13]} inside {5'h01, 5'h05, 5'h11, 5'h15} &&
          expansion_illegal[slot] == fs_is_off;
        call_or_return[slot] = predecode_match[slot] && |ras_action[slot] &&
          branch_type[slot] inside {2'd2, 2'd3};
        first_owner |= coherent_output[slot] && !effective_owner;
        second_owner |= coherent_output[slot] && effective_owner;
        first_source_slot_seen |= coherent_output[slot] && !aligned_second_block[slot] &&
          !aligned_cross_block[slot] && !effective_owner;
        second_source_slot_seen |= coherent_output[slot] && effective_owner;
        if (coherent_output[slot] && effective_owner)
          second_source_slots_match &= !$isunknown(s2_owner[1]) && output_ftq[slot] == s2_owner[1];
        second_block_start_delivered |= coherent_output[slot] && aligned_second_block[slot] &&
          !aligned_cross_block[slot] && aligned_pc[slot] == s2_second_block_pc;
        crossing_rvi[slot] = coherent_output[slot] && !output_rvc[slot] && s2_dual &&
          cross_block_word_valid && !aligned_second_block[slot] && aligned_cross_block[slot] &&
          !(s2_saved_half && slot == int'(s2_shift)) &&
          aligned_pc[slot] == s2_second_block_pc - 50'd1 &&
          aligned_data[slot] == cross_block_word && output_data[slot] == cross_block_word;
        checked_high_pc_carry |= coherent_output[slot] && !aligned_cross_block[slot] &&
          !(s2_saved_half && slot == int'(s2_shift)) && aligned_pc[slot] == expected_pc &&
          {1'b0, owner_base[9:0]} + {6'b0, aligned_offset[slot]} >= 11'd1024;
        if (seen_enqueued_lane) begin
          if (second_block_lanes[previous_enqueued_lane] == effective_owner)
            ordered_owner_lanes &= aligned_pc[slot] == aligned_pc[previous_enqueued_lane] +
              (output_rvc[previous_enqueued_lane] ? 50'd1 : 50'd2);
          else
            ordered_owner_lanes &= effective_owner &&
              aligned_pc[slot] + {49'd0, aligned_cross_block[slot]} == s2_second_block_pc;
          skips_compressed_looking_high_half |= coherent_output[previous_enqueued_lane] &&
            coherent_output[slot] && slot == previous_enqueued_lane + 1 &&
            !output_rvc[previous_enqueued_lane] &&
            output_data[previous_enqueued_lane] == aligned_data[previous_enqueued_lane] &&
            aligned_data[previous_enqueued_lane][17:16] != 2'b11 &&
            aligned_pc[slot] == aligned_pc[previous_enqueued_lane] + 50'd2;
          sequential_owner_lanes &= aligned_pc[slot] == aligned_pc[previous_enqueued_lane] +
            (output_rvc[previous_enqueued_lane] ? 50'd1 : 50'd2) &&
            (!second_block_lanes[previous_enqueued_lane] || effective_owner);
          adjacent_rvc_slots |= coherent_output[previous_enqueued_lane] && coherent_output[slot] &&
            slot == previous_enqueued_lane + 1 && output_rvc[previous_enqueued_lane] && output_rvc[slot] &&
            aligned_pc[slot] == aligned_pc[previous_enqueued_lane] + 50'd1;
          independent_compressed_boundary |= coherent_output[previous_enqueued_lane] &&
            coherent_output[slot] && output_rvc[previous_enqueued_lane] &&
            !second_block_lanes[previous_enqueued_lane] &&
            aligned_second_block[slot] && !aligned_cross_block[slot] &&
            {1'b0, aligned_offset[previous_enqueued_lane]} + 6'd1 == s2_first_block_size &&
            aligned_pc[slot] == s2_second_block_pc &&
            aligned_pc[slot] == aligned_pc[previous_enqueued_lane] + 50'd1;
          rvi_crossing_precedes_second_block_slot |= crossing_rvi[previous_enqueued_lane] &&
            output_ftq[previous_enqueued_lane] == s2_owner[1] && coherent_output[slot] &&
            aligned_second_block[slot] && !aligned_cross_block[slot] &&
            output_ftq[slot] == s2_owner[1] &&
            {1'b0, aligned_pc[previous_enqueued_lane]} + 51'd2 == {1'b0, aligned_pc[slot]};
          rvc_before_second_block_start |= coherent_output[previous_enqueued_lane] &&
            output_rvc[previous_enqueued_lane] && !second_block_lanes[previous_enqueued_lane] &&
            aligned_second_block[slot] && !aligned_cross_block[slot] && effective_owner &&
            output_ftq[previous_enqueued_lane] == s2_owner[0] && output_ftq[slot] == s2_owner[1] &&
            {1'b0, aligned_pc[previous_enqueued_lane]} + 51'd1 == {1'b0, aligned_pc[slot]};
        end
        previous_enqueued_lane = slot;
        seen_enqueued_lane = 1'b1;
        stitch_lanes[slot] = coherent_output[slot] && !output_rvc[slot] &&
          slot == int'(s2_shift) && aligned_pc[slot] == stitched_pc &&
          aligned_data[slot] == stitched_instruction && output_data[slot] == stitched_instruction;
        enqueues_stitched_high_half |= aligned_pc[slot] == stitched_pc + 50'd1;
      end else if (seen_enqueued_lane) begin
        lane_gap = 1'b1;
      end

      lane_fault = NO_FAULT;
      if (aligned_valid[slot]) begin
        fault_inputs_known &= !$isunknown({branch_type[slot], ras_action[slot],
          aligned_predicted_taken[slot], aligned_invalid_taken[slot]});
        if (!aligned_predicted_taken[slot] && branch_type[slot] == 2'd2)
          lane_fault = JAL_NOT_TAKEN;
        else if (!aligned_predicted_taken[slot] && branch_type[slot] == 2'd3)
          lane_fault = ras_action[slot][0] ? RETURN_NOT_TAKEN : JALR_NOT_TAKEN;
        else if (!aligned_predicted_taken[slot] && ras_action[slot][0])
          lane_fault = RETURN_NOT_TAKEN;
        else if (aligned_predicted_taken[slot] && branch_type[slot] == 2'd0)
          lane_fault = NON_CFI_TAKEN;
        cross_taken_position_15[slot] = cross_block_source_matches && aligned_predicted_taken[slot] &&
          !s2_first_taken && s2_second_taken && s2_taken_offset[1] == 5'd0 &&
          !aligned_rvc[slot] && !aligned_invalid_taken[slot] &&
          !aligned_second_block[slot] && aligned_cross_block[slot] && aligned_offset[slot] == 5'd0 &&
          aligned_pc[slot][3:0] == 4'd15 && aligned_pc[slot] + 50'd1 == s2_second_block_pc &&
          aligned_data[slot] == cross_block_word && branch_type[slot] == decode_branch(cross_block_word[6:0]);
        if (aligned_predicted_taken[slot] && branch_type[slot] != 2'd0) begin
          cfi_taken_slots[slot] = 1'b1;
          cfi_taken_before_position_15[slot] = !aligned_cross_block[slot] && aligned_offset[slot] < 5'd15;
          if (coherent_output[slot] && output_predicted_taken[slot] && checker_fixed_taken[slot] &&
              !expansion_illegal[slot] &&
              branch_type[slot] == decode_branch(expanded_data[slot][6:0]) &&
              (!effective_owner || s2_dual) &&
              (effective_owner ? s2_second_taken : s2_first_taken) &&
              aligned_offset[slot] == s2_taken_offset[effective_owner] &&
              aligned_pc[slot] == expected_pc &&
              (fixed_valid & (effective_owner ? second_block_lanes : ~second_block_lanes) &
               (36'hfffffffff << (slot + 1))) == '0 &&
              !$isunknown({ras_action[slot], aligned_rvc[slot], aligned_offset[slot]})) begin
            if (aligned_offset[slot] < 5'd16) taken_offsets[aligned_offset[slot][3:0]] = 1'b1;
            case (branch_type[slot])
              2'd1: taken_branch_width[aligned_rvc[slot]] = 1'b1;
              2'd2: if (jump_offset[slot] == jal_half_offset(aligned_data[slot], aligned_rvc[slot])) begin
                taken_jal_valid[effective_owner] = 1'b1;
                taken_jal_target[effective_owner] = aligned_pc[slot] + jump_offset[slot];
                taken_jal_rvc[effective_owner] = aligned_rvc[slot];
              end
              2'd3: if (expanded_data[slot][14:12] == 3'd0 &&
                         ras_action[slot] == indirect_ras_action(expanded_data[slot])) begin
                if (ras_action[slot][0]) taken_indirect_width[2][aligned_rvc[slot]] = 1'b1;
                else if (ras_action[slot][1]) taken_indirect_width[1][aligned_rvc[slot]] = 1'b1;
                else taken_indirect_width[0][aligned_rvc[slot]] = 1'b1;
              end
              default: begin end
            endcase
          end
        end
      end
      if (aligned_invalid_taken[slot] && lane_fault == NO_FAULT)
        lane_fault = INVALID_TAKEN;
      if ((aligned_valid[slot] || aligned_invalid_taken[slot]) &&
          !$isunknown({aligned_valid[slot], aligned_invalid_taken[slot], aligned_rvc[slot],
            aligned_predicted_taken[slot], aligned_second_block[slot], aligned_cross_block[slot],
            aligned_offset[slot], branch_type[slot], ras_action[slot], aligned_pc[slot],
            jump_offset[slot], fixed_valid[slot]})) begin
        checker_has_entries = 1'b1;
        checker_has_fault |= lane_fault != NO_FAULT;
        checker_all_not_taken &= !aligned_predicted_taken[slot] &&
          (branch_type[slot] inside {2'd0, 2'd1});
        if (aligned_predicted_taken[slot]) begin
          if (aligned_offset[slot] < 5'd16)
            checker_taken_offsets[aligned_offset[slot][3:0]] = 1'b1;
          case (branch_type[slot])
            2'd1: checker_taken_kinds[0] = 1'b1; // Branch
            2'd2: checker_taken_kinds[1] = 1'b1; // JAL
            2'd3: begin
              if (ras_action[slot][0]) checker_taken_kinds[4] = 1'b1; // RET
              else if (ras_action[slot][1]) checker_taken_kinds[3] = 1'b1; // CALL
              else checker_taken_kinds[2] = 1'b1; // JALR
            end
            default: begin end
          endcase
        end
        case (lane_fault)
          JAL_NOT_TAKEN: checker_jump_faults[ras_action[slot][1] ? 2 : 0] = 1'b1;
          JALR_NOT_TAKEN: checker_jump_faults[1] = 1'b1;
          RETURN_NOT_TAKEN: checker_jump_faults[3] = 1'b1;
          default: begin end
        endcase
      end
      jal_faults[slot] = lane_fault == JAL_NOT_TAKEN;
      jalr_faults[slot] = lane_fault == JALR_NOT_TAKEN;
      non_cfi_faults[slot] = lane_fault == NON_CFI_TAKEN;
      fault_candidates[slot] = lane_fault != NO_FAULT;
      if (lane_fault != NO_FAULT) ++fault_count;

      if (first_fault != NO_FAULT) begin
        younger_lanes[slot] = aligned_valid[slot];
        younger_invalid_fault |= lane_fault == INVALID_TAKEN;
        younger_cross_taken |= cfi_taken_slots[slot] && !aligned_rvc[slot] &&
          !aligned_second_block[slot] && aligned_cross_block[slot] &&
          aligned_offset[slot] == 0 && aligned_pc[slot][3:0] == 4'd15;
      end else if (lane_fault != NO_FAULT) begin
        first_fault = lane_fault;
        first_fault_slot = 6'(slot);
        fault_mask[slot] = 1'b1;
      end else begin
        older_lanes[slot] = aligned_valid[slot];
      end
    end
    second_block_suppressed_by_range = s2_fire && s2_cacheable && s2_first_valid && s2_dual &&
      |raw_second_block_before_clipping && first_source_slot_seen &&
      coherent_output == output_lanes && (output_lanes & second_block_lanes) == '0;
  end

  always_ff @(posedge clock) begin
    if (reset) dual_payload_change_count <= '0;
    else if (!s2_flush && stalled && stalled_dual_owner && !stalled_payload_changed &&
        (payload_held !== 1'b1 || s2_dual !== 1'b1 || s2_block_pc[1] !== stalled_block_pc[1]))
      dual_payload_change_count <= dual_payload_change_count + 1'b1;
  end

  always_ff @(posedge clock) begin
    if (reset) begin
      dual_release_pending <= 1'b0;
      release_full_stall_verified <= 1'b0;
      dual_capacity_hint_mismatch_count <= '0;
      dual_release_state_mismatch_count <= '0;
    end else begin
      dual_release_pending <= verified_stalled_dual_accept;
      if (!s2_flush && stalled_dual_owner && payload_held &&
          (output_capacity_hint == required_capacity_hint) !== 1'b1)
        dual_capacity_hint_mismatch_count <= dual_capacity_hint_mismatch_count + 1'b1;
      if (dual_release_pending && !s2_flush && released_s2_has_advanced !== 1'b1)
        dual_release_state_mismatch_count <= dual_release_state_mismatch_count + 1'b1;
      if (dual_nonempty_fire) begin
        release_has_new_s2 <= s1_transfer;
        release_has_distinct_owners <= successor_owners_distinct;
        release_second_valid <= s1_second_valid;
        release_owner <= s1_owner;
        release_pc <= s1_block_pc;
        release_enqueue_base <= following_enqueue_base;
        release_full_stall_verified <= full_payload_comparable && !stalled_full_payload_changed;
        release_sideband_changes <= full_payload_changes;
      end
    end
  end

  wire clean_boundary_delivery = ibuffer_fire && boundary_window_matches &&
    coherent_output == output_lanes && (output_exception_mask & output_lanes) == '0 &&
    s2_fetch_exception[0] == 3'd0 && (!s2_dual || s2_fetch_exception[1] == 3'd0);
  wire cacheable_start_delivery_matches = clean_delivery && !s2_saved_half && contiguous_lanes &&
    output_lanes[int'(s2_shift)] && aligned_pc[int'(s2_shift)] == s2_first_block_pc &&
    output_present_lanes == aligned_valid && output_enq_enable == fixed_valid &&
    coherent_output == output_lanes && (output_exception_mask & output_lanes) == '0;
  wire clean_checker_window = wb_enable && checker_request && ibuffer_present &&
    !backend_redirect && !wb_redirect && !uncache_redirect && first_fault == NO_FAULT &&
    fault_inputs_known && fixed_valid == aligned_valid && output_exception == 3'd0 &&
    output_lanes == fixed_valid && coherent_output == output_lanes &&
    !$isunknown({s2_owner[0], s2_dual}) &&
    (!s2_dual || !$isunknown(s2_owner[1]));
  wire checker_writeback_timing_matches;
  wire clean_taken_writeback = checker_writeback_timing_matches && wb_valid &&
    !checker_redirect && !wb_redirect && !wb_redirect_valid &&
    !backend_redirect && !uncache_redirect && wb_owner[0] == checked_taken_owner[0] &&
    wb_block_pc[0] == checked_taken_block_pc[0] &&
    (!checked_taken_dual ||
      (wb_owner[1] == checked_taken_owner[1] && wb_block_pc[1] == checked_taken_block_pc[1]));
  wire [2:0] wb_indirect_forms = {
    (|wb_taken_indirect_width[2]), (|wb_taken_indirect_width[1]), (|wb_taken_indirect_width[0])};
  wire [2:0] wb_jump_kinds = {wb_indirect_forms[2], wb_indirect_forms[0], wb_taken_jal};

  always_ff @(posedge clock) begin
    if (reset) begin
      wb_taken_offsets <= '0;
      wb_taken_branch_width <= '0;
      wb_taken_indirect_width <= '0;
      wb_taken_jal <= 1'b0;
      wb_not_taken <= 1'b0;
      verified_taken_offsets <= '0;
      verified_indirect_forms <= '0;
      verified_jump_kinds <= '0;
    end else begin
      wb_taken_offsets <= clean_checker_window ? taken_offsets : '0;
      wb_taken_branch_width <= clean_checker_window ? taken_branch_width : '0;
      wb_taken_indirect_width <= clean_checker_window ? taken_indirect_width : '0;
      wb_taken_jal <= clean_checker_window && (|taken_jal_valid);
      wb_not_taken <= clean_checker_window && !s2_first_taken && (!s2_dual || !s2_second_taken) &&
        ((aligned_predicted_taken | checker_fixed_taken) & aligned_valid) == '0;
      if (clean_checker_window) begin
        checked_taken_owner <= s2_owner;
        checked_taken_block_pc <= s2_block_pc;
        checked_taken_dual <= s2_dual;
      end
      if (clean_taken_writeback) begin
        verified_taken_offsets <= verified_taken_offsets | wb_taken_offsets;
        verified_indirect_forms <= verified_indirect_forms | wb_indirect_forms;
        verified_jump_kinds <= verified_jump_kinds | wb_jump_kinds;
      end
    end
  end

  always_ff @(posedge clock) begin
    if (!reset && clean_boundary_delivery)
      delivered_boundary_regions <= delivered_boundary_regions | boundary_region;
  end

  wire stitched_delivery = clean_delivery && stitch_pending && s2_saved_half &&
    s2_first_block_pc == stitched_pc + 50'd1 && |stitch_lanes;
  wire cacheable_stitch_delivery_matches = stitched_delivery && contiguous_lanes &&
    output_present_lanes == aligned_valid && output_enq_enable == fixed_valid &&
    coherent_output == output_lanes && (output_exception_mask & output_lanes) == '0;
  // wbEnable is a pulse on entry to S2. It can precede the IBuffer handshake.
  wire capture_cacheable_writeback = wb_enable && ibuffer_present &&
    !backend_redirect && !uncache_redirect && !wb_redirect &&
    output_exception == 3'd0 && (output_exception_mask & output_lanes) == '0 &&
    output_enq_enable == output_lanes && output_lanes == fixed_valid &&
    coherent_output == output_lanes && output_pc_matches_owner &&
    !$isunknown({s2_owner[0], s2_first_block_pc, s2_previous_enqueue_ptr, output_count, output_ready, s2_dual}) &&
    (!s2_dual || !$isunknown({s2_owner[1], s2_second_block_pc}));
  wire registered_writeback_matches = writeback_pending && wb_valid &&
    wb_count == writeback_owner.count && wb_enqueue_base == writeback_owner.enqueue_base &&
    wb_owner[0] == writeback_owner.ftq[0] && wb_block_pc[0] == writeback_owner.pc[0] &&
    (!writeback_owner.dual || (wb_owner[1] == writeback_owner.ftq[1] && wb_block_pc[1] == writeback_owner.pc[1]));
  wire writeback_owner_still_held = payload_held && s2_dual == writeback_owner.dual &&
    s2_owner[0] == writeback_owner.ftq[0] && s2_first_block_pc == writeback_owner.pc[0] &&
    s2_previous_enqueue_ptr == writeback_owner.enqueue_base &&
    (!s2_dual || (s2_owner[1] == writeback_owner.ftq[1] && s2_second_block_pc == writeback_owner.pc[1]));
  wire matching_delayed_enqueue = writeback_owner_still_held && ibuffer_fire &&
    output_count == writeback_owner.count && coherent_output == output_lanes && output_pc_matches_owner;
  wire ordinary_writeback_phase = writeback_owner.clean_prediction &&
    !checker_redirect && !wb_redirect && !uncache_redirect && !wb_redirect_valid && !backend_redirect;
  wire matching_writeback = !backend_redirect && !uncache_redirect &&
    ((registered_writeback_matches && (writeback_owner.enqueued || matching_delayed_enqueue)) ||
     (writeback_waiting_for_enqueue && matching_delayed_enqueue));
  wire normal_writeback = matching_writeback && ordinary_writeback_phase &&
    (registered_writeback_matches || waiting_writeback_is_ordinary);
  wire owned_checker_writeback;
  wire verified_checker_range_delivery = matching_writeback &&
    ((registered_writeback_matches && owned_checker_writeback) ||
     (writeback_waiting_for_enqueue && waiting_writeback_has_checker_redirect &&
      !wb_redirect && matching_delayed_enqueue));
  wire [31:0] fault_instruction = output_data[first_fault_slot];
  wire rvi_fault_encoding_matches = !aligned_rvc[first_fault_slot] && fault_instruction[1:0] == 2'b11 &&
    fault_instruction == aligned_data[first_fault_slot];
  wire indirect_fault_encoding_matches = fault_instruction[6:0] == 7'h67 && fault_instruction[14:12] == 3'd0 &&
    ras_action[first_fault_slot] == indirect_ras_action(fault_instruction);
  wire fault_owner = aligned_second_block[first_fault_slot] || aligned_cross_block[first_fault_slot];
  wire clips_younger_lanes = fixed_valid == (aligned_valid & ~younger_lanes);
  wire checker_range_matches = fault_inputs_known && first_fault != NO_FAULT && clips_younger_lanes &&
    output_present_lanes == aligned_valid && !$isunknown({fault_candidates, aligned_valid, fixed_valid});
  wire fault_block_not_taken = fault_owner ? !s2_second_taken : !s2_first_taken;
  logic checked_instruction_fault;
  always_comb begin
    case (first_fault)
      JAL_NOT_TAKEN: checked_instruction_fault = fault_block_not_taken && rvi_fault_encoding_matches &&
        fault_instruction[6:0] == 7'h6f;
      JALR_NOT_TAKEN: checked_instruction_fault = fault_block_not_taken && rvi_fault_encoding_matches &&
        indirect_fault_encoding_matches;
      RETURN_NOT_TAKEN: checked_instruction_fault = indirect_fault_encoding_matches &&
        (rvi_fault_encoding_matches || (aligned_rvc[first_fault_slot] &&
          expected_rvc(aligned_data[first_fault_slot][15:0], fs_is_off) == {1'b1, fault_instruction}));
      NON_CFI_TAKEN: checked_instruction_fault = rvi_fault_encoding_matches && aligned_offset[first_fault_slot] <= 5'd14 &&
        decode_branch(fault_instruction[6:0]) == 2'd0 && ras_action[first_fault_slot] == 2'd0;
      default: checked_instruction_fault = 1'b0;
    endcase
  end
  wire retains_checked_instruction_fault = checker_request && checker_range_matches &&
    predecode_match[first_fault_slot] && !aligned_invalid_taken[first_fault_slot] && checked_instruction_fault;
  wire fault_e delivered_instruction_fault = verified_checker_range_delivery ?
    writeback_owner.retained_instruction_fault : NO_FAULT;

  always_ff @(posedge clock) begin
    if (reset) begin
      writeback_pending <= 1'b0;
      writeback_waiting_for_enqueue <= 1'b0;
      waiting_writeback_has_checker_redirect <= 1'b0;
    end else begin
      writeback_pending <= capture_cacheable_writeback;
      if (capture_cacheable_writeback) begin
        writeback_owner.ftq <= s2_owner;
        writeback_owner.pc <= s2_block_pc;
        writeback_owner.enqueue_base <= s2_previous_enqueue_ptr;
        writeback_owner.count <= output_count;
        writeback_owner.dual <= s2_dual;
        writeback_owner.delivered_both_owners <= s2_dual && first_owner && second_owner &&
          s2_owner[1] == s2_owner[0] + 7'd1;
        writeback_owner.clean_prediction <= fault_inputs_known && fault_candidates == '0 &&
          aligned_invalid_taken == '0 && fixed_valid == aligned_valid;
        writeback_owner.not_taken_checker_request <= checker_request && !s2_first_taken &&
          (!s2_dual || !s2_second_taken) && (aligned_predicted_taken & aligned_valid) == '0 &&
          (checker_fixed_taken & aligned_valid) == '0 &&
          (predecode_match & aligned_valid) == aligned_valid;
        writeback_owner.retained_instruction_fault <= retains_checked_instruction_fault === 1'b1 ? first_fault : NO_FAULT;
        writeback_owner.preserves_fault_prefix <= checker_range_matches && |older_lanes;
        writeback_owner.drops_fault_suffix <= checker_range_matches && |younger_lanes;
        writeback_owner.retains_fault_between_prefix_and_suffix <= checker_range_matches &&
          (|older_lanes) && (|younger_lanes) && (|(fixed_valid & fault_mask));
        writeback_owner.enqueued <= ibuffer_fire;
      end
      if (wb_enable || writeback_owner_still_held !== 1'b1 || ibuffer_fire ||
          s1_transfer || backend_redirect || uncache_redirect) begin
        writeback_waiting_for_enqueue <= 1'b0;
        waiting_writeback_has_checker_redirect <= 1'b0;
      end else if (registered_writeback_matches && !writeback_owner.enqueued) begin
        writeback_waiting_for_enqueue <= 1'b1;
        waiting_writeback_is_ordinary <= ordinary_writeback_phase;
        waiting_writeback_has_checker_redirect <= owned_checker_writeback;
      end else begin
        if (!ordinary_writeback_phase) waiting_writeback_is_ordinary <= 1'b0;
        if (wb_redirect) waiting_writeback_has_checker_redirect <= 1'b0;
      end
    end
  end
  wire crosses_cacheline = {1'b0, s2_first_block_pc[4:0]} + s2_first_block_size > 6'd32 ||
    (s2_dual && (s2_first_block_pc[49:5] != s2_second_block_pc[49:5] ||
      {1'b0, s2_second_block_pc[4:0]} + s2_second_block_size > 6'd32));
  wire window_shape_e s2_window_shape = crosses_cacheline ? CROSSES_CACHELINE :
    s2_dual ? DUAL_BLOCK_WINDOW : SINGLE_BLOCK_WINDOW;

  function automatic logic encoded_invalid_tail(input int lane);
    return !$isunknown({aligned_predicted_taken[lane], aligned_invalid_taken[lane],
      aligned_valid[lane], aligned_rvc[lane], aligned_data[lane][1:0], aligned_pc[lane]}) &&
      aligned_predicted_taken[lane] && aligned_invalid_taken[lane] && !aligned_valid[lane] &&
      !aligned_rvc[lane] && aligned_data[lane][1:0] == 2'b11;
  endfunction

  wire s1_invalid_second_tail = !s1_first_invalid_taken && s1_second_valid && s1_second_taken && s1_tail_half;
  wire owned_invalid_tail_window = s2_invalid_tail_pending && s2_dual == s2_invalid_tail_dual &&
    s2_fetch_exception[0] == 3'd0 && s2_owner[0] == s2_invalid_tail_owners[0] &&
    s2_first_block_pc == s2_invalid_tail_block_pcs[0] &&
    (!s2_dual || (s2_fetch_exception[1] == 3'd0 && s2_owner[1] == s2_invalid_tail_owners[1] &&
      s2_second_block_pc == s2_invalid_tail_block_pcs[1])) &&
    s2_instruction_count == s2_invalid_tail_count && 7'($countones(aligned_valid)) == s2_invalid_tail_count;

  function automatic logic invalid_tail_lane_matches(input int lane);
    return encoded_invalid_tail(lane) && !aligned_cross_block[lane] &&
      aligned_second_block[lane] == s2_invalid_tail_second &&
      aligned_pc[lane] == s2_invalid_tail_pc && aligned_data[lane][15:0] == s2_invalid_low_half &&
      aligned_offset[lane] == s2_taken_offset[s2_invalid_tail_second] + 5'd1;
  endfunction

  wire invalid_tail_source_matches = owned_invalid_tail_window && first_fault == INVALID_TAKEN &&
    invalid_tail_lane_matches(int'(first_fault_slot));
  logic later_invalid_tail_matches;
  always_comb begin
    later_invalid_tail_matches = 1'b0;
    if (owned_invalid_tail_window && clips_younger_lanes)
      // The incomplete tail is a checker fault even though it is absent from aligned_valid.
      for (int lane = int'(first_fault_slot) + 1; lane < 35; ++lane)
        later_invalid_tail_matches |= invalid_tail_lane_matches(lane);
  end

  wire dual_invalid_tail_matches = invalid_tail_source_matches && s2_dual && s2_invalid_tail_dual_range &&
    output_valid && output_present_lanes == aligned_valid && fixed_valid == aligned_valid &&
    output_enq_enable == fixed_valid &&
    (|(aligned_valid & ~second_block_lanes)) &&
    (s2_invalid_tail_second || (aligned_valid & second_block_lanes) == '0);
  wire conditional_invalid_tail_matches = !s2_flush && invalid_tail_source_matches && checker_range_matches &&
    (fault_owner ? s2_second_taken : s2_first_taken) &&
    aligned_data[first_fault_slot][6:0] == 7'h63 && branch_type[first_fault_slot] == 2'd1 &&
    !(aligned_data[first_fault_slot][14:12] inside {3'd2, 3'd3}) &&
    ras_action[first_fault_slot] == 2'd0 && !predecode_is_rvc[first_fault_slot];
  wire owned_fixed_range_delivery = clean_delivery && coherent_output == output_lanes &&
    output_pc_matches_owner && output_present_lanes == aligned_valid &&
    output_enq_enable == fixed_valid && output_lanes == fixed_valid;
  wire verified_compact_delivery = source_aligned_delivery && owned_fixed_range_delivery &&
    (output_exception_mask & output_lanes) == '0;
  wire verified_contiguous_delivery = verified_compact_delivery && contiguous_lanes &&
    output_lanes[int'(s2_shift)];
  assign verified_full_compact_delivery = verified_contiguous_delivery && output_lanes == aligned_valid;
  wire verified_dual_delivery = verified_contiguous_delivery && s2_dual && s2_owner[1] == s2_owner[0] + 7'd1;
  wire verified_cross_block_rvi = verified_dual_delivery &&
    $onehot(crossing_rvi) && !second_block_high_half_is_start;
  wire verified_projected_entry_tails = clean_delivery && output_pc_matches_owner &&
    coherent_output == output_lanes && owner_tails_agree && (|delivered_owner_tails);
  wire checked_output_ftq_tails = output_ftq_tails_available &&
    (output_ftq_tails & output_lanes) == delivered_owner_tails;
  wire verified_raw_selector_and_effective_owner = verified_full_compact_delivery &&
    verified_cross_block_rvi && owner_tails_agree &&
    |(coherent_output & aligned_second_block & ~aligned_cross_block);
  wire mixed_dual_offsets_verified = verified_full_compact_delivery && ordered_dual_accept &&
    (|coherent_rvc) && (|coherent_rvi);
  wire verified_stitched_delivery = verified_contiguous_delivery && stitched_delivery &&
    output_offset[int'(s2_shift)] == 5'd0 && !enqueues_stitched_high_half;
  wire [1:0] stitched_branch_type = branch_type[int'(s2_shift)];
  wire stitched_predecode_matches = verified_stitched_delivery && predecode_match[int'(s2_shift)] &&
    ((stitched_branch_type == 2'd0 && ras_action[int'(s2_shift)] == 2'b00) ||
     (stitched_branch_type == 2'd1 && jump_offset[int'(s2_shift)] == branch_half_offset(stitched_instruction, 1'b0)) ||
     (stitched_branch_type == 2'd2 && jump_offset[int'(s2_shift)] == jal_half_offset(stitched_instruction, 1'b0)) ||
     (stitched_branch_type == 2'd3 && ras_action[int'(s2_shift)] == indirect_ras_action(stitched_instruction)));
  wire first_owner_only_after_clipping = owned_fixed_range_delivery && s2_dual &&
    s2_owner[1] == s2_owner[0] + 7'd1 && fault_inputs_known && first_fault != NO_FAULT && !fault_owner &&
    |(aligned_valid & aligned_second_block) && clips_younger_lanes && fixed_valid == first_block_valid_lanes &&
    (output_exception_mask & output_lanes) == '0;
  logic accepted_taken_metadata;
  always_comb begin
    logic all_taken_fields_match, any_taken, expected_fixed_taken;
    all_taken_fields_match = !$isunknown(output_lanes);
    any_taken = 1'b0;
    expected_fixed_taken = 1'b0;
    for (int lane = 0; lane < 35; lane++) begin
      if (output_lanes[lane]) begin
        expected_fixed_taken = (branch_type[lane] inside {2'd2, 2'd3}) ||
          (aligned_predicted_taken[lane] && branch_type[lane] != 2'd0);
        all_taken_fields_match &= predecode_match[lane] &&
          output_predicted_taken[lane] == aligned_predicted_taken[lane] &&
          checker_fixed_taken[lane] == expected_fixed_taken;
        any_taken |= output_predicted_taken[lane] || checker_fixed_taken[lane];
      end
    end
    accepted_taken_metadata = all_taken_fields_match && any_taken && !output_lanes[35];
  end
  wire checker_metadata_matches_prediction = checker_redirect &&
    checker_block_select == expected_redirect.block_select &&
    checker_cross_block == expected_redirect.cross_block &&
    checker_end_offset == expected_redirect.end_offset &&
    checker_invalid_taken == expected_redirect.invalid_taken &&
    checker_non_cfi_taken == expected_redirect.non_cfi_taken &&
    checker_rvc == expected_redirect.rvc &&
    checker_taken == expected_redirect.taken &&
    checker_branch_type == expected_redirect.branch_type &&
    checker_ras_action == expected_redirect.ras_action;
  wire checker_metadata_matches = checker_pending && checker_metadata_matches_prediction;
  wire checker_target_matches = checker_pending && checker_redirect &&
    checker_target == expected_redirect.target;
  assign owned_checker_writeback = checker_metadata_matches && checker_target_matches &&
    wb_valid && wb_redirect_valid && wb_redirect_target == expected_redirect.target &&
    wb_redirect_ftq == expected_redirect.ftq && wb_redirect_pc == expected_redirect.block_pc &&
    wb_redirect_offset == expected_redirect.end_offset &&
    wb_redirect_attributes == {expected_redirect.taken, expected_redirect.rvc,
      expected_redirect.branch_type, expected_redirect.ras_action};

  wire checker_fault_candidate = checker_request && s2_valid && s2_cacheable &&
    s2_fetch_exception[0] == 3'd0 && (!s2_dual || s2_fetch_exception[1] == 3'd0) &&
    fault_inputs_known && first_fault != NO_FAULT;
  wire predicted_redirect_t current_checker_prediction = '{
    target: aligned_pc[first_fault_slot] +
      (first_fault == JAL_NOT_TAKEN ? jal_half_offset(aligned_data[first_fault_slot], aligned_rvc[first_fault_slot]) :
       aligned_rvc[first_fault_slot] || aligned_invalid_taken[first_fault_slot] ? 50'd1 : 50'd2),
    block_pc: fault_owner ? s2_second_block_pc : s2_first_block_pc,
    ftq: s2_owner[fault_owner],
    end_offset: aligned_offset[first_fault_slot],
    branch_type: aligned_invalid_taken[first_fault_slot] ? 2'b0 : branch_type[first_fault_slot],
    ras_action: aligned_invalid_taken[first_fault_slot] ? 2'b0 : ras_action[first_fault_slot],
    block_select: aligned_second_block[first_fault_slot],
    cross_block: aligned_cross_block[first_fault_slot],
    invalid_taken: aligned_invalid_taken[first_fault_slot],
    non_cfi_taken: first_fault == NON_CFI_TAKEN,
    rvc: aligned_rvc[first_fault_slot],
    taken: (branch_type[first_fault_slot] inside {2'd2, 2'd3}) ||
      (aligned_predicted_taken[first_fault_slot] && branch_type[first_fault_slot] != 2'd0)
  };
  // PredChecker accepts raw S2 even when the older redirect kills its IFU writeback.
  wire cancels_opposite_checker_request = checker_fault_candidate && wb_redirect && s2_flush &&
    !wb_enable && !backend_redirect && owned_checker_writeback && s2_owner[0] != wb_owner[0] &&
    current_checker_prediction.ftq != expected_redirect.ftq &&
    current_checker_prediction.block_pc != expected_redirect.block_pc &&
    current_checker_prediction.target != expected_redirect.target &&
    current_checker_prediction.taken != expected_redirect.taken && !$isunknown(current_checker_prediction);
  wire canceled_checker_matches = canceled_opposite_checker_pending && checker_metadata_matches_prediction &&
    checker_target == expected_redirect.target && !wb_valid && !wb_redirect_valid && !backend_redirect;

  always_ff @(posedge clock) begin
    canceled_opposite_checker_pending <= !reset && cancels_opposite_checker_request;
    if (!reset && ((checker_fault_candidate && !s2_flush) || cancels_opposite_checker_request))
      expected_redirect <= current_checker_prediction;
  end

  assign checker_writeback_timing_matches =
    !$isunknown({preceding_checker_request, preceding_checker_wb_enable, checker_redirect,
                wb_valid, wb_redirect, wb_redirect_valid}) &&
    wb_valid == preceding_checker_wb_enable && (preceding_checker_request || !checker_redirect);
  wire registered_checker_bubble = checker_writeback_timing_matches &&
    !preceding_checker_request && !wb_valid && !wb_redirect && !wb_redirect_valid;
  wire verified_checker_correction = checker_writeback_timing_matches && owned_checker_writeback && wb_redirect;
  wire verified_no_remask_writeback = registered_writeback_matches && checker_writeback_timing_matches &&
    writeback_owner.not_taken_checker_request && ordinary_writeback_phase;
  wire applied_checker_correction = verified_checker_correction && !backend_redirect;
  wire checked_registered_fault_location = checker_fault_details_available && checker_fault_index_valid &&
    checker_fault_index == pending_fault_index && checker_fault_pc == pending_fault_pc;
  logic [2:0] expected_perf_fault;
  always_comb begin
    case (pending_fault)
      JAL_NOT_TAKEN:    expected_perf_fault = 3'd1;
      RETURN_NOT_TAKEN: expected_perf_fault = 3'd2;
      NON_CFI_TAKEN:    expected_perf_fault = 3'd4;
      INVALID_TAKEN:    expected_perf_fault = 3'd5;
      JALR_NOT_TAKEN:   expected_perf_fault = 3'd6;
      default:          expected_perf_fault = 3'd0;
    endcase
  end
  wire checked_perf_fault = checker_perf_fault[expected_redirect.block_select] == expected_perf_fault &&
    checker_perf_fault[!expected_redirect.block_select] == 3'd0;
  wire [1:0] completed_checker_target_kind = applied_checker_correction === 1'b1 ?
    {pending_fault != JAL_NOT_TAKEN, pending_fault == JAL_NOT_TAKEN} : 2'b0;
  wire [2:0] completed_checker_owner_kind = applied_checker_correction === 1'b1 ? {
    !expected_redirect.block_select && expected_redirect.cross_block && cross_boundary_fault === 1'b1,
    expected_redirect.block_select && !expected_redirect.cross_block && checked_dual_window === 1'b1,
    !expected_redirect.block_select && !expected_redirect.cross_block
  } : 3'b0;
  always_ff @(posedge clock) begin
    if (reset) begin
      observed_checker_target_kinds <= '0;
      observed_checker_owner_kinds <= '0;
    end else begin
      observed_checker_target_kinds <= observed_checker_target_kinds | completed_checker_target_kind;
      observed_checker_owner_kinds <= observed_checker_owner_kinds | completed_checker_owner_kind;
    end
  end
  wire verified_jal_cfi_correction = verified_checker_correction && pending_fault == JAL_NOT_TAKEN;
  wire checker_correction_sequence_valid = backend_redirect === 1'b0 && uncache_redirect === 1'b0 &&
    checker_writeback_timing_matches && (!(wb_redirect || wb_redirect_valid) || verified_checker_correction);
  wire opposite_checker_writeback_after_bubble = checker_correction_sequence_valid && verified_checker_correction &&
    checker_writeback_before_bubble && checker_bubble_confirmed && expected_redirect.ftq != preceding_correction_ftq &&
    expected_redirect.block_pc != preceding_correction_pc && expected_redirect.target != preceding_correction_target &&
    expected_redirect.taken != preceding_correction_taken;

  always_ff @(posedge clock) begin
    preceding_checker_request <= reset ? 1'b0 : checker_request;
    preceding_checker_wb_enable <= reset ? 1'b0 : wb_enable;
    if (reset || checker_correction_sequence_valid !== 1'b1) begin
      checker_writeback_before_bubble <= 1'b0;
      checker_bubble_confirmed <= 1'b0;
    end else if (verified_checker_correction) begin
      checker_writeback_before_bubble <= 1'b1;
      checker_bubble_confirmed <= 1'b0;
      preceding_correction_ftq <= expected_redirect.ftq;
      preceding_correction_pc <= expected_redirect.block_pc;
      preceding_correction_target <= expected_redirect.target;
      preceding_correction_taken <= expected_redirect.taken;
    end else if (wb_valid) begin
      // Only the next accepted writeback can complete the sequence.
      checker_writeback_before_bubble <= 1'b0;
      checker_bubble_confirmed <= 1'b0;
    end else if (checker_writeback_before_bubble && registered_checker_bubble) begin
      checker_bubble_confirmed <= 1'b1;
    end
  end
  wire [3:0] wb_jump_fault_form = {
    pending_fault == RETURN_NOT_TAKEN,
    (pending_fault inside {JAL_NOT_TAKEN, JALR_NOT_TAKEN}) && expected_redirect.ras_action[1],
    pending_fault == JALR_NOT_TAKEN && !expected_redirect.ras_action[1],
    pending_fault == JAL_NOT_TAKEN && !expected_redirect.ras_action[1]};

  always_ff @(posedge clock) begin
    if (reset) verified_jump_fault_forms <= '0;
    else if (owned_checker_writeback && fault_window_clipped && !backend_redirect)
      verified_jump_fault_forms <= verified_jump_fault_forms | wb_jump_fault_form;
  end
  // Raw blockSel selects the saved half. Cross-block ownership only affects FTQ writeback.
  wire half_writeback = applied_checker_correction && checker_invalid_taken &&
    pending_encoded_invalid_tail && wb_half_valid[checker_block_select] &&
    wb_half_pc[checker_block_select] + 50'd1 == expected_redirect.target &&
    wb_half_data[checker_block_select] == pending_invalid_low_half;
  wire verified_conditional_invalid_tail = pending_conditional_invalid_tail &&
    half_writeback;
  wire owned_dual_invalid_tail_writeback = half_writeback && pending_dual_invalid_tail;
  wire selected_half_installed = half_writeback_pending && s0_saved_half &&
    s1_saved_pc == half_writeback_pc && s1_saved_data == half_writeback_data;
  wire half_writeback_recovered = verified_stitched_delivery && half_writeback_pending &&
    half_writeback_accepted && s2_owner[0] == half_writeback_recovery_ftq &&
    stitched_pc == half_writeback_pc &&
    stitched_instruction[15:0] == half_writeback_data;

  always_ff @(posedge clock) begin
    half_writeback_install_pending <= !reset && half_writeback;
    unused_half_candidate_pending <= !reset && applied_checker_correction &&
      !checker_invalid_taken && wb_half_valid[checker_block_select];
    if (reset || backend_redirect || uncache_redirect) begin
      half_writeback_pending <= 1'b0;
      half_writeback_accepted <= 1'b0;
    end else if (wb_redirect) begin
      half_writeback_pending <= half_writeback;
      half_writeback_accepted <= 1'b0;
      if (half_writeback) begin
        half_writeback_second <= checker_block_select;
        half_writeback_recovery_ftq <= wb_redirect_ftq + 7'd1;
        half_writeback_pc <= wb_half_pc[checker_block_select];
        half_writeback_data <= wb_half_data[checker_block_select];
      end
    end else if (half_writeback_pending && !half_writeback_accepted && s0_fire) begin
      half_writeback_pending <= selected_half_installed && s0_first_pc == half_writeback_pc + 50'd1;
      half_writeback_accepted <= selected_half_installed && s0_first_pc == half_writeback_pc + 50'd1;
    end else if (half_writeback_install_pending && selected_half_installed !== 1'b1) begin
      half_writeback_pending <= 1'b0;
    end else if (half_writeback_accepted && output_valid && output_ready) begin
      half_writeback_pending <= 1'b0;
      half_writeback_accepted <= 1'b0;
    end
  end

  always_ff @(posedge clock) begin
    if (reset || s2_flush || backend_redirect || uncache_redirect) begin
      s2_invalid_tail_pending <= 1'b0;
    end else if (s1_transfer) begin
      s2_invalid_tail_pending <= clean_s1_transfer && (s1_first_invalid_taken || s1_invalid_second_tail) &&
        (!s1_second_valid || (s1_owner[1] == s1_owner[0] + 7'd1 &&
          !$isunknown({s1_owner[1], s1_block_pc[1]}))) &&
        !$isunknown({s1_owner[0], s1_block_pc[0], s1_second_valid, s1_instruction_count,
          s1_tail_pc[s1_invalid_second_tail], s1_tail_data[s1_invalid_second_tail]}) &&
        s1_tail_data[s1_invalid_second_tail][1:0] == 2'b11;
      s2_invalid_tail_dual <= s1_second_valid;
      s2_invalid_tail_dual_range <= s1_first_invalid_cuts_second || s1_invalid_second_tail;
      s2_invalid_tail_owners <= s1_owner;
      s2_invalid_tail_block_pcs <= s1_block_pc;
      s2_invalid_tail_second <= s1_invalid_second_tail;
      s2_invalid_tail_pc <= s1_tail_pc[s1_invalid_second_tail];
      s2_invalid_low_half <= s1_tail_data[s1_invalid_second_tail];
      s2_invalid_tail_count <= s1_instruction_count;
    end else if (ibuffer_fire || !s2_valid) begin
      s2_invalid_tail_pending <= 1'b0;
    end
  end

  always_ff @(posedge clock) begin
    later_invalid_taken <= !reset && checker_fault_candidate && !s2_flush && wb_enable &&
      later_invalid_tail_matches;
    if (reset || s2_flush) begin
      stalled <= 1'b0;
      stalled_dual_owner <= 1'b0;
      held_on_multiple_edges <= 1'b0;
      stalled_payload_changed <= 1'b0;
      stalled_full_payload_changed <= 1'b0;
      expected_ptr_valid <= 1'b0;
      stitch_pending <= 1'b0;
      cross_block_word_valid <= 1'b0;
      checker_pending <= 1'b0;
      pending_conditional_invalid_tail <= 1'b0;
    end else begin
      checker_pending <= checker_fault_candidate;
      if (checker_fault_candidate) begin
        pending_dual_invalid_tail <= dual_invalid_tail_matches;
        pending_conditional_invalid_tail <= wb_enable && conditional_invalid_tail_matches;
        pending_invalid_low_half <= s2_invalid_low_half;
        pending_encoded_invalid_tail <= invalid_tail_source_matches && !$isunknown(s2_window_shape);
        pending_window_shape <= s2_window_shape;
        checked_dual_window <= s2_dual && s2_owner[1] == s2_owner[0] + 7'd1 &&
          !$isunknown({s2_owner, second_block_lanes, aligned_valid, fault_candidates});
        first_block_wins_two_block_faults <= !fault_owner && clips_younger_lanes &&
          |(fault_candidates & ~second_block_lanes) && |(fault_candidates & second_block_lanes) &&
          |source_one_before_clipping && (fixed_valid & source_one_before_clipping) == '0;
        first_block_delivers_before_second_fault <= aligned_second_block[first_fault_slot] &&
          clean_delivery && clips_younger_lanes &&
          (fault_candidates & ~second_block_lanes) == '0 && |first_block_valid_lanes &&
          (coherent_output & first_block_valid_lanes) == first_block_valid_lanes &&
          (fixed_valid & first_block_valid_lanes) == first_block_valid_lanes &&
          (output_lanes & younger_lanes) == '0;
        pending_fault <= first_fault;
        pending_fault_index <= first_fault_slot;
        pending_fault_pc <= aligned_pc[first_fault_slot][48:0];
        competing_faults <= fault_count > 1;
        clipped_younger_taken_cfi <= clips_younger_lanes && |(cfi_taken_slots & younger_lanes);
        clipped_younger_taken_before_position_15 <= clips_younger_lanes &&
          |(cfi_taken_before_position_15 & younger_lanes &
            (fault_owner ? second_block_lanes : ~second_block_lanes));
        clipped_younger_cross_taken <= checker_range_matches && output_enq_enable == fixed_valid &&
          !second_block_high_half_is_start && |(cross_taken_position_15 & cfi_taken_slots & younger_lanes);
        clipped_younger_jump_fault <= clips_younger_lanes && fault_block_not_taken &&
          |(jal_faults & younger_lanes & (fault_owner ? second_block_lanes : ~second_block_lanes));
        later_non_cfi <= |(non_cfi_faults & younger_lanes);
        fault_window_clipped <= clips_younger_lanes;
        cross_boundary_fault <= s2_dual && !aligned_rvc[first_fault_slot] &&
          aligned_cross_block[first_fault_slot] && !aligned_second_block[first_fault_slot] &&
          aligned_offset[first_fault_slot] == '0 &&
          aligned_pc[first_fault_slot] + 50'd1 == s2_second_block_pc && crossing_rvi[first_fault_slot];
        cross_boundary_non_cfi_at_position_15 <= cross_taken_position_15[first_fault_slot] &&
          !second_block_high_half_is_start && retains_checked_instruction_fault &&
          output_enq_enable == fixed_valid && output_predicted_taken[first_fault_slot] &&
          !checker_fixed_taken[first_fault_slot];
        single_unpredicted_compressed_jump <= fault_block_not_taken && aligned_rvc[first_fault_slot] &&
          predecode_match[first_fault_slot] &&
          expected_rvc(aligned_data[first_fault_slot][15:0], fs_is_off) == {1'b1, fault_instruction} &&
          (fault_candidates & (fault_owner ? second_block_lanes : ~second_block_lanes)) == fault_mask;
        without_jal <= jal_faults == '0;
        without_jalr <= jalr_faults == '0;
      end
      if (!clean_cacheable_stage || ibuffer_fire) begin
        stalled <= 1'b0;
        held_on_multiple_edges <= 1'b0;
        stalled_payload_changed <= 1'b0;
        stalled_full_payload_changed <= 1'b0;
      end else if (!stalled && ibuffer_present && !output_ready) begin
        stalled <= !$isunknown({output_payload, active_output_pc, output_controls, s2_owner[0], s2_dual,
          s2_block_pc[0], s2_previous_enqueue_ptr}) && (!s2_dual || !$isunknown({s2_owner[1], s2_block_pc[1]}));
        stalled_dual_owner <= s2_dual;
        stalled_payload <= output_payload;
        stalled_active_pc <= active_output_pc;
        stalled_controls <= output_controls;
        stalled_owner <= s2_owner;
        stalled_block_pc <= s2_block_pc;
        stalled_enqueue_base <= s2_previous_enqueue_ptr;
        stalled_full_payload <= full_output_payload;
        stalled_capacity_hint <= output_capacity_hint;
        stalled_topdown_reason <= output_topdown_reason;
        stalled_full_payload_known <= !$isunknown({full_output_payload, output_capacity_hint, output_topdown_reason});
      end else if (stalled) begin
        if (payload_held !== 1'b1) stalled_payload_changed <= 1'b1;
        else if (!output_ready) held_on_multiple_edges <= 1'b1;
        if (!full_payload_comparable || full_payload_changes !== '0)
          stalled_full_payload_changed <= 1'b1;
      end

      if (wb_redirect || uncache_redirect) begin
        expected_ptr_valid <= 1'b0;
      end else if (clean_delivery) begin
        expected_ptr_valid <= 1'b1;
        next_enqueue_ptr <= following_enqueue_base;
      end

      if (clean_s1_transfer) begin
        stitch_pending <= s1_saved_half && !$isunknown({s1_saved_pc, s1_new_high_half, s1_saved_data});
        stitched_pc <= s1_saved_pc;
        stitched_instruction <= {s1_new_high_half, s1_saved_data};
        cross_block_word_valid <= s1_sequential_boundary &&
          !$isunknown(s1_sequential_boundary_word) && s1_sequential_boundary_word[1:0] == 2'b11;
        cross_block_word <= s1_sequential_boundary_word;
        cross_block_owners <= s1_owner;
        cross_block_pcs <= s1_block_pc;
      end else if (s1_transfer || (output_valid && output_ready)) begin
        stitch_pending <= 1'b0;
        cross_block_word_valid <= 1'b0;
      end
    end
  end

  // Precompute variable selects to avoid VCS Q-2020.03 Pass2 temporaries.
  wire selected_half_valid = wb_half_valid[checker_block_select];
  wire redirect_block = checker_block_select | checker_cross_block;
  wire redirect_source_matches = wb_redirect_ftq == wb_owner[redirect_block] &&
    wb_redirect_pc == wb_block_pc[redirect_block];

  covergroup frontend_ifu_compact_cg @(posedge clock);
    option.per_instance = 1;

    cacheable_s1_tail_half_cp: coverpoint (s1_valid && s1_transfer && !s1_req_is_uncache && s1_tail_half)
      iff (!reset) {
      bins cacheable_s1_transfer_has_tail_half_rvi = {1'b1};
    }

    instruction_width_cp: coverpoint {|coherent_rvc, |coherent_rvi}
      iff (!reset && clean_delivery && coherent_output == output_lanes) {
        bins all_rvi_in_aligned_window = {2'b01};
        bins all_rvc_in_aligned_window = {2'b10};
        bins mixed_rvc_and_rvi_in_aligned_window = {2'b11};
      }
    fault_kind_cp: coverpoint first_fault iff (!reset && clean_cacheable_stage && fault_inputs_known &&
      aligned_valid != '0 &&
      !$isunknown({aligned_valid, aligned_invalid_taken, aligned_predicted_taken})) {
      bins valid_window_without_remask_fault = {NO_FAULT};
      bins jal_requires_predicted_taken = {JAL_NOT_TAKEN};
      bins jalr_requires_predicted_taken = {JALR_NOT_TAKEN};
      bins return_requires_predicted_taken = {RETURN_NOT_TAKEN};
      bins predicted_taken_on_non_control_flow = {NON_CFI_TAKEN};
      bins predicted_taken_points_to_invalid_start = {INVALID_TAKEN};
    }
    fetch_exception_over_illegal_rvc_cp:
      coverpoint fetch_exception_over_illegal_rvc iff (!reset) {
        bins fetch_exception_masks_illegal_rvc = {1'b1};
      }
    dual_fetch_exception_over_illegal_rvc_cp:
      coverpoint (s2_dual && fetch_exception_over_illegal_rvc) iff (!reset) {
        bins dual_window_fetch_exception_masks_illegal_rvc = {1'b1};
      }
    fetch_fault_suffix_cp: coverpoint fetch_fault_blocks_normal_suffix iff (!reset) {
      bins accepted_fetch_exception_has_no_younger_normal_lanes = {1'b1};
    }
    first_taken_rank_cp: coverpoint (clean_s1_transfer && matches_first_taken)
      iff (!reset) {
      bins first_taken_rank_ends_at_last_instruction_in_first_range = {1'b1};
    }
    full_pc_carry_cp: coverpoint (clean_delivery && checked_high_pc_carry) iff (!reset) {
      bins delivered_pc_includes_carry_into_upper_address_bits = {1'b1};
    }
    address_boundary_delivery_cp: coverpoint boundary_region iff (!reset && clean_boundary_delivery) {
      bins low_address_boundary_keeps_instruction_pcs = {2'b01};
      bins high_address_boundary_keeps_instruction_pcs = {2'b10};
    }
    address_boundary_pair_cp: coverpoint (&(delivered_boundary_regions | boundary_region))
      iff (!reset && clean_boundary_delivery) {
        bins both_address_boundaries_keep_instruction_pcs = {1'b1};
    }
    cacheable_fp_rvc_cp: coverpoint fs_is_off
      iff (!reset && ibuffer_fire && |fp_rvc_lane &&
           (fs_is_off ? output_exception == 3'd4 && |(output_exception_mask & fp_rvc_lane) :
                        output_exception == 3'd0)) {
        bins enabled_fs_accepts_cacheable_fp_rvc = {1'b0};
        bins disabled_fs_rejects_cacheable_fp_rvc = {1'b1};
    }
    second_taken_rank_cp: coverpoint (clean_s1_transfer && matches_second_taken)
      iff (!reset) {
      bins second_taken_rank_includes_first_block_instruction_count = {1'b1};
    }
    first_taken_index_cp: coverpoint first_taken_index_matches iff (!reset) {
      bins block_zero_taken_offset_selects_last_first_range_instruction = {1'b1};
    }
    second_taken_index_cp: coverpoint second_taken_index_matches iff (!reset) {
      bins block_one_taken_offset_selects_last_total_range_instruction = {1'b1};
    }
    taken_index_cp: coverpoint taken_index_matches iff (!reset) {
      bins taken_offset_maps_to_the_compacted_instruction_index = {1'b1};
    }
    first_taken_offset_range_cp: coverpoint s1_first_taken_offset
      iff (!reset && first_taken_index_matches) {
      bins first_range_taken_offset_is_within_fetch_block = {[0:15]};
    }
    no_taken_rank_cp: coverpoint (clean_s1_transfer && !s1_first_taken &&
      (!s1_second_valid || !s1_second_taken) && raw_starts_in_window != '0 &&
      s1_predicted_taken_mask == '0) iff (!reset) {
      bins not_taken_window_has_no_compacted_taken_index = {1'b1};
    }
    taken_on_first_tail_half_cp: coverpoint (clean_s1_transfer && s1_first_taken &&
      s1_first_end_half && s1_first_invalid_taken) iff (!reset) {
      bins taken_on_incomplete_first_block_rvi_raises_invalid_taken = {1'b1};
    }
    oldest_fault_preserves_prefix_cp: coverpoint writeback_owner.preserves_fault_prefix
      iff (!reset && verified_checker_range_delivery) {
      bins instructions_before_checker_fault_reach_ibuffer = {1'b1};
    }
    checker_target_cp: coverpoint (pending_fault == JAL_NOT_TAKEN)
      iff (!reset && checker_target_matches) {
        bins jal_checker_redirect_uses_pc_relative_target = {1'b1};
        bins other_checker_redirects_use_instruction_successor = {1'b0};
    }
    checker_writeback_offset_cp: coverpoint applied_checker_correction iff (!reset) {
      bins registered_ftq_writeback_matches_checker_end_offset = {1'b1};
    }
    checker_registered_location_cp: coverpoint checked_registered_fault_location
      iff (!reset && applied_checker_correction) {
      bins registered_checker_index_and_pc_match_earliest_fault = {1'b1};
    }
    checker_registered_fault_priority_cp: coverpoint checked_perf_fault
      iff (!reset && applied_checker_correction && checked_registered_fault_location && competing_faults) {
      bins first_fault_in_dual_or_single_window_has_expected_priority_code = {1'b1};
    }
    canceled_opposite_checker_cp: coverpoint expected_redirect.taken iff (!reset && canceled_checker_matches) {
      bins taken_redirect_suppresses_later_not_taken_correction = {1'b0};
      bins not_taken_redirect_suppresses_later_taken_correction = {1'b1};
    }
    opposite_checker_writeback_after_bubble_cp: coverpoint expected_redirect.taken
      iff (!reset && opposite_checker_writeback_after_bubble) {
        bins taken_redirect_then_not_taken_ftq_writeback_after_bubble = {1'b0};
        bins not_taken_redirect_then_taken_ftq_writeback_after_bubble = {1'b1};
    }
    earlier_jump_fault_cp: coverpoint (pending_fault == JAL_NOT_TAKEN)
      iff (!reset && applied_checker_correction && later_invalid_taken &&
           pending_fault inside {JAL_NOT_TAKEN, JALR_NOT_TAKEN}) {
        bins earlier_jal_redirect_wins_over_later_invalid_taken = {1'b1};
        bins earlier_jalr_redirect_wins_over_later_invalid_taken = {1'b0};
    }
    earlier_jal_before_taken_cp: coverpoint pending_fault
      iff (!reset && applied_checker_correction && clipped_younger_taken_before_position_15) {
        bins earlier_jal_clips_younger_predicted_taken_cfi = {JAL_NOT_TAKEN};
    }
    earlier_jalr_before_taken_cp: coverpoint pending_fault
      iff (!reset && applied_checker_correction && clipped_younger_taken_cfi) {
        bins earlier_jalr_clips_younger_predicted_taken_cfi = {JALR_NOT_TAKEN};
    }
    earlier_jal_before_position_15_cross_cp: coverpoint (pending_fault == JAL_NOT_TAKEN)
      iff (!reset && applied_checker_correction && clipped_younger_cross_taken) {
        bins earlier_jal_clips_predicted_taken_rvi_spanning_32b_boundary = {1'b1};
    }
    earliest_jalr_before_other_jump_cp: coverpoint (pending_fault == JALR_NOT_TAKEN)
      iff (!reset && owned_checker_writeback && clipped_younger_jump_fault) {
        bins earliest_unpredicted_jalr_clips_later_jump = {1'b1};
    }
    jump_before_non_cfi_cp: coverpoint pending_fault
      iff (!reset && owned_checker_writeback && fault_window_clipped && later_non_cfi) {
        bins earlier_jal_redirect_wins_over_later_non_cfi_taken = {JAL_NOT_TAKEN};
        bins earlier_jalr_redirect_wins_over_later_non_cfi_taken = {JALR_NOT_TAKEN};
    }
    compressed_jump_fault_cp: coverpoint pending_fault
      iff (!reset && applied_checker_correction && fault_window_clipped && single_unpredicted_compressed_jump) {
        bins unpredicted_compressed_jump_corrects_to_decoded_target = {JAL_NOT_TAKEN};
        bins unpredicted_compressed_jalr_corrects_to_sequential_pc = {JALR_NOT_TAKEN};
    }
    compressed_non_cfi_fault_cp: coverpoint pending_fault
      iff (!reset && applied_checker_correction && fault_window_clipped && expected_redirect.rvc) {
        bins compressed_non_cfi_taken_corrects_to_pc_plus_two = {NON_CFI_TAKEN};
    }
    cross_block_fault_cp: coverpoint pending_fault
      iff (!reset && owned_checker_writeback && fault_window_clipped && cross_boundary_fault) {
        bins cross_block_jal_uses_low_half_pc_and_second_ftq_owner = {JAL_NOT_TAKEN};
        bins cross_block_jalr_uses_low_half_pc_and_second_ftq_owner = {JALR_NOT_TAKEN};
    }
    cross_block_non_cfi_fault_cp: coverpoint pending_fault
      iff (!reset && applied_checker_correction && fault_window_clipped && cross_boundary_fault &&
           cross_boundary_non_cfi_at_position_15) {
        bins cross_block_non_cfi_taken_uses_low_half_pc_and_second_ftq_owner = {NON_CFI_TAKEN};
    }
    jump_fault_form_matrix_cp: coverpoint (&(verified_jump_fault_forms | wb_jump_fault_form))
      iff (!reset && owned_checker_writeback && fault_window_clipped && !backend_redirect && (|wb_jump_fault_form)) {
        bins jal_jalr_call_and_return_all_correct_their_own_fetch_windows = {1'b1};
    }
    invalid_only_without_jal_cp: coverpoint (verified_conditional_invalid_tail && without_jal) iff (!reset) {
      bins invalid_taken_redirect_without_jal_fault = {1'b1};
    }
    invalid_only_without_jalr_cp: coverpoint (verified_conditional_invalid_tail && without_jalr) iff (!reset) {
      bins invalid_taken_redirect_without_jalr_fault = {1'b1};
    }
    clean_taken_branch_cp: coverpoint wb_taken_branch_width
      iff (!reset && clean_taken_writeback) {
      wildcard bins predicted_rvi_branch_keeps_its_block_range = {2'b?1};
      wildcard bins predicted_rvc_branch_keeps_its_block_range = {2'b1?};
    }
    clean_not_taken_cp: coverpoint wb_not_taken iff (!reset && clean_taken_writeback) {
      bins not_taken_window_without_ending_cfi_keeps_its_full_range = {1'b1};
    }
    clean_taken_indirect_cp: coverpoint wb_indirect_forms
      iff (!reset && clean_taken_writeback) {
      wildcard bins predicted_jalr_keeps_indirect_attribute = {3'b??1};
      wildcard bins predicted_call_keeps_push_attribute = {3'b?1?};
      wildcard bins predicted_return_keeps_pop_attribute = {3'b1??};
    }
    clean_taken_indirect_forms_cp: coverpoint (&(verified_indirect_forms | wb_indirect_forms))
      iff (!reset && clean_taken_writeback && (|wb_indirect_forms)) {
      bins jalr_call_and_return_all_complete_clean_checker_writeback = {1'b1};
    }
    clean_taken_jump_kinds_cp: coverpoint (&(verified_jump_kinds | wb_jump_kinds))
      iff (!reset && clean_taken_writeback && (|wb_jump_kinds)) {
      bins jal_jalr_and_return_all_complete_clean_checker_writeback = {1'b1};
    }
    taken_ftq_end_offset_cp: coverpoint (&(verified_taken_offsets | wb_taken_offsets))
      iff (!reset && clean_taken_writeback && (|wb_taken_offsets)) {
      bins taken_cfi_end_offsets_zero_through_fifteen_complete_clean_writeback = {1'b1};
    }
    owner_writeback_cp: coverpoint expected_redirect.block_select
      iff (!reset && !backend_redirect && owned_checker_writeback && checked_dual_window &&
           fault_window_clipped && !expected_redirect.cross_block) {
        bins first_block_fault_writes_first_ftq_owner = {1'b0};
        bins second_block_fault_writes_second_ftq_owner = {1'b1};
    }
    dual_window_fault_priority_cp: coverpoint
      {first_block_wins_two_block_faults, first_block_delivers_before_second_fault}
      iff (!reset && owned_checker_writeback && checked_dual_window) {
      bins first_block_fault_clips_second_block_with_its_own_fault = {2'b10};
      bins isolated_second_block_fault_preserves_first_block_delivery = {2'b01};
    }
    dual_invalid_taken_redirect_cp: coverpoint checker_block_select
      iff (!reset && owned_dual_invalid_tail_writeback) {
      bins first_block_invalid_taken_clips_second_and_redirects_first_owner = {1'b0};
      bins second_block_invalid_taken_redirects_second_owner = {1'b1};
    }
    invalid_half_payload_cp: coverpoint selected_half_valid
      iff (!reset && checker_redirect && checker_invalid_taken && wb_valid && wb_redirect &&
           wb_redirect_valid && redirect_source_matches &&
           wb_redirect_target == checker_target && wb_redirect_offset == checker_end_offset &&
           wb_redirect_attributes == {checker_taken, checker_rvc, checker_branch_type, checker_ras_action}) {
      bins invalid_taken_writes_selected_half_with_matching_payload = {1'b1};
    }
    install_writeback_half_cp: coverpoint half_writeback_second
      iff (!reset && half_writeback_install_pending && selected_half_installed) {
        bins invalid_taken_installs_first_block_saved_half = {1'b0};
        bins invalid_taken_installs_total_window_saved_half = {1'b1};
    }
    unused_writeback_half_cp: coverpoint s0_saved_half iff (!reset && unused_half_candidate_pending) {
      bins checker_correction_without_invalid_taken_leaves_saved_half_invalid = {1'b0};
    }
    deliver_writeback_half_cp: coverpoint half_writeback_recovered
      iff (!reset && !backend_redirect) {
        bins checker_recovery_fetch_completes_saved_rvi = {1'b1};
    }

    start_bits_cp: coverpoint (clean_s1_transfer && |(s1_raw_starts & s1_total_range)) iff (!reset) {
      bins raw_instruction_starts_in_fetch_range = {1'b1};
    }

    rank_cp: coverpoint checked_compact_rank iff (!reset) {
      bins compacted_instruction_rank_matches_aligned_output_slots = {1'b1};
    }

    stitch_cp: coverpoint verified_stitched_delivery iff (!reset) {
      bins next_fetch_stitches_owned_saved_halfword = {1'b1};
    }
    stitched_predecode_cp: coverpoint stitched_branch_type iff (!reset && stitched_predecode_matches) {
      bins stitched_sequential_instruction_keeps_low_half_pc = {2'd0};
      bins stitched_branch_uses_low_half_pc_and_decoded_offset = {2'd1};
      bins stitched_jal_uses_low_half_pc_and_decoded_offset = {2'd2};
      bins stitched_jalr_keeps_low_half_pc_and_ras_attributes = {2'd3};
    }

    stitch_continuation_cp: coverpoint (verified_stitched_delivery && sequential_owner_lanes &&
      output_count > 6'd1) iff (!reset) {
      bins contiguous_output_continues_after_saved_half_stitch = {1'b1};
    }

    slot_layout_cp: coverpoint (verified_contiguous_delivery && output_count > 6'd1)
      iff (!reset) {
      bins compacted_instruction_slots_are_contiguous = {1'b1};
    }

    slot_pc_encoding_cp: coverpoint verified_compact_delivery iff (!reset) {
      bins aligned_pc_encoding_and_ftq_reach_same_output_slot = {1'b1};
    }

    projected_entry_tail_cp: coverpoint verified_projected_entry_tails iff (!reset) {
      bins projected_ftq_tails_match_accepted_owner_boundaries = {1'b1};
    }
    output_ftq_tail_cp: coverpoint checked_output_ftq_tails iff (!reset && verified_projected_entry_tails) {
      bins ifu_ftq_tail_bits_match_accepted_owner_boundaries = {1'b1};
    }
    crossing_rvi_ftq_tail_cp: coverpoint checked_output_ftq_tails
      iff (!reset && verified_raw_selector_and_effective_owner) {
      bins crossing_rvi_keeps_ifu_ftq_tail_in_its_effective_owner = {1'b1};
    }

    rvi_high_half_cp: coverpoint (clean_delivery && skips_compressed_looking_high_half) iff (!reset) {
      bins rvi_high_half_not_delivered_as_compressed_start = {1'b1};
    }

    cross_owner_cp: coverpoint (verified_dual_delivery && ordered_dual_accept) iff (!reset) {
      bins dual_fetch_delivers_coherent_first_and_second_owner_slots = {1'b1};
    }

    raw_selector_and_effective_owner_cp: coverpoint verified_raw_selector_and_effective_owner iff (!reset) {
      bins spanning_rvi_and_ordinary_second_block_slots_share_second_ftq_owner = {1'b1};
    }

    first_owner_cp: coverpoint (clean_delivery && first_owner) iff (!reset) {
      bins first_fetch_block_data_and_owner_are_coherent = {1'b1};
    }

    different_block_widths_cp: coverpoint mixed_dual_offsets_verified iff (!reset) {
      bins dual_owner_window_has_mixed_instruction_widths_and_matched_offsets = {1'b1};
    }

    full_mixed_dual_delivery_cp: coverpoint full_mixed_dual_delivery iff (!reset) {
      bins both_blocks_deliver_mixed_widths_at_maximum_mixed_window_size = {1'b1};
    }

    crossing_rvi_cp: coverpoint verified_cross_block_rvi iff (!reset) {
      bins rvi_at_block_boundary_uses_second_block_owner = {1'b1};
    }

    independent_rvc_cp: coverpoint (verified_dual_delivery && independent_compressed_boundary) iff (!reset) {
      bins compressed_first_block_tail_leaves_next_block_start_independent = {1'b1};
    }

    second_owner_clipped_cp: coverpoint first_owner_only_after_clipping iff (!reset) {
      bins first_owner_clips_preexisting_second_block_slots = {1'b1};
    }
    taken_first_block_separates_second_cp: coverpoint (verified_dual_delivery && s2_first_taken &&
      s2_owner[1] == s2_owner[0] + 7'd1 && second_block_start_delivered &&
      (|(aligned_predicted_taken & output_lanes & ~second_block_lanes)) &&
      (aligned_valid & aligned_cross_block) == '0)
      iff (!reset) {
      bins taken_first_block_keeps_second_target_instruction_independent = {1'b1};
    }

    rvi_passthrough_cp: coverpoint (clean_delivery && raw_rvi_preserved) iff (!reset) {
      bins rvi_reaches_output_without_expansion = {1'b1};
    }

    compact_rvi_slot_cp: coverpoint raw_rvi_preserved
      iff (!reset && checked_compact_rank && output_pc_matches_owner) {
      bins rvi_uses_one_compacted_instruction_slot = {1'b1};
    }

    compact_rvc_slots_cp: coverpoint adjacent_rvc_slots
      iff (!reset && checked_compact_rank && output_pc_matches_owner) {
      bins adjacent_2byte_instructions_use_consecutive_slots = {1'b1};
    }

    mixed_width_end_offset_cp: coverpoint (&checked_end_widths)
      iff (!reset && checked_compact_rank) {
      bins mixed_rvc_and_rvi_use_last_halfword_offsets = {1'b1};
    }

    legal_rvc_expansion_cp: coverpoint (clean_delivery && legal_rvc_expansion_matches) iff (!reset) {
      bins legal_rvc_matches_expected_32bit_expansion_at_output = {1'b1};
    }

    illegal_rvc_cp: coverpoint (ibuffer_fire && illegal_rvc_lane_delivered) iff (!reset) {
      bins illegal_compressed_instruction_reports_illegal_exception = {1'b1};
    }

    first_illegal_before_second_fault_cp: coverpoint first_illegal_rvc_wins iff (!reset) {
      bins earlier_illegal_compressed_instruction_precedes_second_block_fetch_exception = {1'b1};
    }
    second_fetch_fault_cp: coverpoint second_fetch_fault_wins iff (!reset) {
      bins second_block_fetch_exception_marks_its_first_slot_without_earlier_illegal_instruction = {1'b1};
    }
    first_fetch_fault_truncation_cp: coverpoint first_fetch_fault_wins iff (!reset) {
      bins first_fetch_exception_marks_the_only_accepted_slot = {1'b1};
    }
    invalid_suffix_predecode_cp: coverpoint fetch_exception_ignores_invalid_suffix iff (!reset) {
      bins fetch_exception_clears_branch_and_ras_attributes_of_invalid_suffix = {1'b1};
    }

    predecode_cp: coverpoint (clean_delivery && |predecode_match) iff (!reset) {
      bins expanded_opcode_matches_aligned_predecode = {1'b1};
    }
    predecode_non_cfi_observed_cp: coverpoint predecode_non_cfi_seen
      iff (!reset && output_fire) {
      bins non_cfi_encoding_matches_its_aligned_predecode = {1'b1};
    }
    cfi_offset_matches_encoding_cp: coverpoint (|(checked_predecode_kinds[2:1]))
      iff (!reset && output_fire) {
      bins branch_or_jal_offset_matches_its_encoded_immediate = {1'b1};
    }
    predecode_slots_coherent_cp: coverpoint (predecode_match == output_lanes)
      iff (!reset && output_fire) {
      bins every_output_slot_matches_its_instruction_predecode = {1'b1};
    }

    predecode_non_cfi_cp: coverpoint checked_predecode_kinds[0] iff (!reset && clean_delivery) {
      bins sequential_non_cfi_keeps_no_branch_or_ras_attribute = {1'b1};
    }

    predecode_branch_offset_cp: coverpoint checked_predecode_kinds[1] iff (!reset && clean_delivery) {
      bins conditional_branch_offset_matches_raw_encoding = {1'b1};
    }

    predecode_jal_offset_cp: coverpoint checked_predecode_kinds[2] iff (!reset && clean_delivery) {
      bins direct_jump_offset_matches_raw_encoding = {1'b1};
    }

    predecode_ras_cp: coverpoint (clean_delivery && |call_or_return) iff (!reset) {
      bins predecoded_call_or_return_keeps_ras_action = {1'b1};
    }

    fault_range_cp: coverpoint (owned_fixed_range_delivery && |fault_mask && clips_younger_lanes &&
      |younger_lanes && (fixed_valid & fault_mask) == fault_mask) iff (!reset) {
      bins first_fault_inclusive_range_removes_younger_slots = {1'b1};
    }
    checker_fault_suffix_cp: coverpoint writeback_owner.drops_fault_suffix
      iff (!reset && verified_checker_range_delivery) {
      bins younger_lanes_are_absent_from_verified_checker_window_enqueue = {1'b1};
    }

    taken_end_metadata_cp: coverpoint accepted_taken_metadata
      iff (!reset && owned_fixed_range_delivery) {
      bins accepted_offsets_keep_predicted_and_checker_corrected_taken_metadata = {1'b1};
    }

    registered_invalid_taken_cp: coverpoint (checker_redirect && checker_invalid_taken) iff (!reset) {
      bins registered_checker_redirect_reports_invalid_taken = {1'b1};
    }

    held_dual_fire_cp: coverpoint (dual_release_pending && released_s2_has_advanced) iff (!reset && !s2_flush) {
      bins stalled_dual_window_hands_off_same_instruction_payload_and_retires = {1'b1};
    }

    held_dual_full_payload_cp: coverpoint release_sideband_changes
      iff (!reset && !s2_flush && dual_release_pending && released_s2_has_advanced && release_full_stall_verified) {
        bins full_observable_payload_is_unchanged = {3'b000};
        bins inactive_lanes_change_at_release = {3'b001};
        bins capacity_hint_changes_at_release = {3'b010, 3'b011};
        bins topdown_reason_changes_at_release = {[3'b100:3'b111]};
    }

    upstream_stall_cp: coverpoint (output_valid && !output_ready && s1_valid && !s1_ready)
      iff (!reset) {
      bins ibuffer_backpressure_holds_upstream_transfer = {1'b1};
    }
    stalled_payload_canceled_cp: coverpoint stalled_payload_cancel_source
      iff (!reset && !s2_valid && !output_valid) {
        bins checker_redirect_discards_owned_stalled_payload = {2'b01};
        bins backend_redirect_discards_owned_stalled_payload = {2'b10};
        bins competing_redirects_discard_owned_stalled_payload = {2'b11};
    }

    bounded_alignment_cp: coverpoint (ibuffer_fire && s2_shift == 2'd3 && output_lanes == (36'h0ffffffff << 3)) iff (!reset) {
      bins maximum_window_at_shift_three_stays_within_slots = {1'b1};
    }

    enqueue_progress_cp: coverpoint (clean_delivery && expected_ptr_valid && s2_previous_enqueue_ptr == next_enqueue_ptr
      && !wb_redirect && !uncache_redirect) iff (!reset) {
      bins next_enqueue_pointer_advances_by_owned_instruction_count = {1'b1};
    }

    normal_wb_cp: coverpoint (normal_writeback) iff (!reset) {
      bins cacheable_writeback_without_redirect_matches_enqueue = {1'b1};
    }

    dual_wb_cp: coverpoint (matching_writeback && writeback_owner.delivered_both_owners) iff (!reset) {
      bins dual_writeback_preserves_both_ftq_owners = {1'b1};
    }

    wb_count_cp: coverpoint matching_writeback iff (!reset) {
      bins registered_writeback_count_matches_owned_ibuffer_accept = {1'b1};
    }
  endgroup

  function automatic logic output_slots_contiguous(input logic [35:0] lanes);
    logic found_first;
    logic gap_after_first;
    int unsigned active_count;
    begin
      found_first = 1'b0;
      gap_after_first = 1'b0;
      active_count = 0;
      for (int slot = 0; slot < 36; ++slot) begin
        if (lanes[slot]) begin
          active_count++;
          if (found_first && gap_after_first) return 1'b0;
          found_first = 1'b1;
        end else if (found_first) begin
          gap_after_first = 1'b1;
        end
      end
      return active_count >= 2;
    end
  endfunction

  logic sequential_output;
  logic high_half_looks_compressed;
  logic compact_ftq_offset_observed;
  logic compact_last_in_ftq_observed;
  logic compact_end_width_rvc;
  logic compact_end_width_rvi;
  logic compact_two_fetch_source;
  logic compact_rvi_seen;
  logic compact_legal_rvc_input_seen;
  logic compact_rvc_multi_slot;
  logic compact_taken_end_known;
  logic compact_taken_end_seen;

  always_comb begin
    int previous_slot;
    logic first_tag_known;
    logic second_tag_known;
    logic [6:0] first_tag;
    logic [6:0] second_tag;
    previous_slot = -1;
    first_tag_known = 1'b0;
    second_tag_known = 1'b0;
    first_tag = '0;
    second_tag = '0;
    sequential_output = 1'b1;
    high_half_looks_compressed = 1'b0;
    compact_ftq_offset_observed = 1'b1;
    compact_last_in_ftq_observed = 1'b0;
    compact_end_width_rvc = 1'b0;
    compact_end_width_rvi = 1'b0;
    compact_rvi_seen = 1'b0;
    compact_legal_rvc_input_seen = 1'b0;
    compact_rvc_multi_slot = 1'b0;
    compact_taken_end_known = 1'b1;
    compact_taken_end_seen = 1'b0;
    for (int slot = 0; slot < 36; ++slot) begin
      if (output_lanes[slot]) begin
        compact_ftq_offset_observed &= !$isunknown({output_ftq[slot], output_offset[slot]});
        compact_last_in_ftq_observed |= output_ftq_tails_available ? output_ftq_tails[slot] : projected_entry_tails[slot];
        compact_rvi_seen |= !output_rvc[slot];
        high_half_looks_compressed |= !output_rvc[slot] && aligned_data[slot][17:16] != 2'b11;
        compact_legal_rvc_input_seen |= output_rvc[slot] && !expansion_illegal[slot];
        compact_taken_end_known &= !$isunknown({output_offset[slot],
          output_predicted_taken[slot], checker_fixed_taken[slot]});
        compact_taken_end_seen |= output_predicted_taken[slot] || checker_fixed_taken[slot];
        if (previous_slot >= 0) begin
          sequential_output &= aligned_pc[slot] == aligned_pc[previous_slot] +
            (output_rvc[previous_slot] ? 50'd1 : 50'd2);
          compact_end_width_rvc |= output_rvc[previous_slot] &&
            {1'b0, aligned_pc[previous_slot]} + 51'd1 == {1'b0, aligned_pc[slot]} &&
            {1'b0, output_offset[previous_slot]} + 6'd1 == {1'b0, output_offset[slot]};
          compact_end_width_rvi |= !output_rvc[previous_slot] &&
            {1'b0, aligned_pc[previous_slot]} + 51'd2 == {1'b0, aligned_pc[slot]} &&
            {1'b0, output_offset[previous_slot]} + 6'd2 == {1'b0, output_offset[slot]};
          compact_rvc_multi_slot |= output_rvc[previous_slot] && output_rvc[slot] &&
            {1'b0, aligned_pc[previous_slot]} + 51'd1 == {1'b0, aligned_pc[slot]};
        end
        previous_slot = slot;
        if (!$isunknown(output_ftq[slot])) begin
          if (!first_tag_known) begin
            first_tag = output_ftq[slot];
            first_tag_known = 1'b1;
          end else if (!second_tag_known && output_ftq[slot] != first_tag) begin
            second_tag = output_ftq[slot];
            second_tag_known = 1'b1;
          end
        end
      end
    end
    compact_two_fetch_source = s2_dual && second_tag_known &&
      first_tag == s2_owner[0] && second_tag == s2_owner[1];
  end

  wire contiguous_output_slots = output_slots_contiguous(output_lanes);

  covergroup compact_output_observation_cg @(posedge clock);
    option.per_instance = 1;
    contiguous_slots_cp: coverpoint contiguous_output_slots
      iff (!reset && output_valid && output_ready) {
      bins contiguous_slots = {1'b1};
    }
    rvi_single_slot_cp: coverpoint compact_rvi_seen iff (!reset && output_valid && output_ready) {
      bins rvi_single_slot = {1'b1};
    }
    rvc_multi_slot_cp: coverpoint compact_rvc_multi_slot iff (!reset && output_valid && output_ready) {
      bins rvc_multi_slot = {1'b1};
    }
    mixed_end_offset_cp: coverpoint {compact_end_width_rvc, compact_end_width_rvi}
      iff (!reset && output_valid && output_ready) {
      bins rvc_rvi_end_offset = {2'b11};
    }
    two_fetch_source_cp: coverpoint compact_two_fetch_source iff (!reset && output_valid && output_ready) {
      bins two_fetch_source_observed = {1'b1};
    }
    ftq_offset_observed_cp: coverpoint compact_ftq_offset_observed
      iff (!reset && output_valid && output_ready) {
      bins ftq_offset_observed = {1'b1};
    }
    fixed_range_clipped_cp: coverpoint (|(output_present_lanes & ~output_enq_enable))
      iff (!reset && output_fire) {
      bins fixed_range_clipped = {1'b1};
    }
    last_in_ftq_entry_cp: coverpoint compact_last_in_ftq_observed
      iff (!reset && output_valid && output_ready) {
      bins last_in_ftq_entry = {1'b1};
    }
    legal_rvc_input_seen_cp: coverpoint compact_legal_rvc_input_seen
      iff (!reset && output_valid && output_ready) {
      bins legal_rvc_input_seen = {1'b1};
    }
    rvi_input_seen_cp: coverpoint compact_rvi_seen iff (!reset && output_valid && output_ready) {
      bins rvi_input_seen = {1'b1};
    }
    taken_end_metadata_cp: coverpoint compact_taken_end_seen
      iff (!reset && output_fire && compact_taken_end_known) {
      bins taken_end_metadata = {1'b1};
    }
    dual_cacheable_s2_delivery_cp:
      coverpoint (s2_fire && s2_cacheable && s2_first_valid && s2_dual && output_exception == 3'd0)
      iff (!reset && output_fire) {
        bins dual_cacheable_s2_reaches_ibuffer_without_exception = {1'b1};
      }
    first_source_slot_cp: coverpoint first_source_slot_seen iff (!reset && output_fire) {
      bins coherent_first_block_source_is_observed = {1'b1};
    }
    second_source_slot_cp:
      coverpoint (second_source_slot_seen && second_source_slots_match && !$isunknown(s2_owner[1]))
      iff (!reset && output_fire) {
        bins coherent_second_block_sources_match_its_ftq_tag = {1'b1};
      }
    rvi_crossing_precedes_second_block_slot_cp:
      coverpoint rvi_crossing_precedes_second_block_slot iff (!reset && output_fire) {
        bins crossing_rvi_is_followed_by_the_next_second_block_instruction = {1'b1};
      }
    independent_compressed_boundary_cp:
      coverpoint rvc_before_second_block_start iff (!reset && output_fire) {
        bins rvc_does_not_consume_the_second_block_first_halfword = {1'b1};
      }
    second_block_suppressed_by_range_cp:
      coverpoint second_block_suppressed_by_range iff (!reset && output_fire) {
        bins range_clipping_suppresses_preexisting_second_block_slots = {1'b1};
      }
    aligned_slot_coherence_cp: coverpoint (coherent_output == output_lanes)
      iff (!reset && output_fire) {
      bins pc_data_valid_coherent = {1'b1};
    }
  endgroup

  compact_output_observation_cg compact_output_observation_cov = new();

  wire [35:0] head_mask = 36'b1 << s2_shift;
  wire aligned_head = (output_lanes & (~output_lanes + 36'd1)) == head_mask;
  wire saved_head = output_fire && s2_cacheable && s2_saved_half && aligned_head &&
    !output_rvc[int'(s2_shift)];
  wire [4:0] saved_head_offset = output_offset[int'(s2_shift)];
  wire saved_pc_matches = aligned_pc[int'(s2_shift)] == s2_saved_pc;
  wire saved_data_matches = output_data[int'(s2_shift)][15:0] == s2_saved_data &&
    output_data[int'(s2_shift)] == aligned_data[int'(s2_shift)] &&
    stitch_pending && output_data[int'(s2_shift)] == stitched_instruction;
  wire saved_head_matches = saved_head && saved_pc_matches && saved_data_matches;
  wire saved_head_selected = saved_head_matches && s2_first_block_pc == s2_saved_pc + 50'd1;
  wire [35:0] ranked_lanes = ((36'b1 << expected_compact_count) - 36'b1) << s2_shift;
  logic [3:0] decoded_types;
  logic [1:0] decoded_ras;
  bit [3:0] seen_types;
  bit [1:0] seen_ras;
  always_comb begin
    decoded_types = '0;
    decoded_ras = '0;
    for (int lane = 0; lane < 36; ++lane) begin
      if (output_lanes[lane] && predecode_match[lane]) begin
        decoded_types[branch_type[lane]] = 1'b1;
        if (branch_type[lane] inside {2'd2, 2'd3})
          decoded_ras[1] |= ras_action[lane][1];
        if (branch_type[lane] == 2'd3)
          decoded_ras[0] |= ras_action[lane][0];
      end
    end
  end

  always_ff @(posedge clock) begin
    if (!reset && output_fire) begin
      seen_types <= seen_types | decoded_types;
      seen_ras <= seen_ras | decoded_ras;
    end
  end

  covergroup ifu_compact_decode_cg @(posedge clock);
    option.per_instance = 1;
    boundary_cp: coverpoint {|rvi_lanes, |rvc_lanes}
      iff (!reset && output_fire && output_count >= 2 && sequential_output) {
      bins all_rvi_4b = {2'b10};
      bins all_rvc_2b = {2'b01};
      bins mixed_rvc_rvi = {2'b11};
    }
    high_half_cp: coverpoint high_half_looks_compressed iff (!reset && output_fire) {
      bins rvi_high_half_rvc_like = {1'b1};
    }
    checker_valid_cp: coverpoint (aligned_valid == ranked_lanes && output_present_lanes == aligned_valid)
      iff (!reset && s2_cacheable && checker_request && output_fire && s2_instruction_count < 32) {
      bins checker_consumes_only_ranked_instruction_starts = {1'b1};
    }
    high_half_predecode_cp: coverpoint (predecode_match == output_lanes)
      iff (!reset && output_fire && high_half_looks_compressed) {
      bins high_half_does_not_create_an_extra_predecode_slot = {1'b1};
    }
    stable_stall_cp: coverpoint (payload_held && !output_ready) iff (!reset) {
      bins same_payload_on_consecutive_stall_cycles = {1'b1};
    }
    held_redirect_cp: coverpoint (stalled && (backend_redirect || wb_redirect || uncache_redirect) &&
      !(output_valid && output_ready)) iff (!reset) {
      bins redirect_discards_held_payload = {1'b1};
    }
    exception_lane_cp: coverpoint (|(output_exception_mask & output_lanes))
      iff (!reset && output_fire && s2_cacheable && output_exception != 0) {
      bins active_lane_carries_exception = {1'b1};
    }
    head_half_cp: coverpoint saved_head iff (!reset) {
      bins head_half_completion = {1'b1};
    }
    saved_pc_cp: coverpoint saved_pc_matches iff (!reset && saved_head) {
      bins stitched_pc_uses_half_pc = {1'b1};
    }
    saved_data_cp: coverpoint saved_data_matches iff (!reset && saved_head) {
      bins stitched_data_matches = {1'b1};
    }
    forwarded_half_cp: coverpoint saved_head_matches iff (!reset) {
      bins saved_half_forwarded = {1'b1};
    }
    saved_source_cp: coverpoint saved_head_selected iff (!reset) {
      bins saved_half_selected = {1'b1};
    }
    stitched_offset_cp: coverpoint saved_head_offset iff (!reset && saved_head) {
      bins stitched_at_align_head = {0};
    }
    single_stitch_cp: coverpoint enqueues_stitched_high_half iff (!reset && saved_head_matches) {
      bins stitched_single_rvi = {1'b0};
    }
    predecode_types_cp: coverpoint (seen_types | decoded_types) iff (!reset && output_fire) {
      wildcard bins branch_jal_jalr_correct = {4'b111?};
    }
    predecode_all_cp: coverpoint (seen_types | decoded_types) iff (!reset && output_fire) {
      bins predecode_matches_encoding = {4'b1111};
    }
    predecode_ras_cp: coverpoint (seen_ras | decoded_ras) iff (!reset && output_fire) {
      bins call_return_correct = {2'b11};
    }
    raw_output_cp: coverpoint (|coherent_output) iff (!reset && output_fire) {
      bins instr_pc_isrvc_observed = {1'b1};
    }
    rank_mapping_cp: coverpoint (output_lanes == ranked_lanes) iff (!reset && output_fire) {
      bins rank_matches_output_slot = {1'b1};
    }
    max_shift_cp: coverpoint (s2_instruction_count == 32 && s2_shift == 3 && output_lanes == ranked_lanes)
      iff (!reset && output_fire) {
      bins max_window_shift_bounded = {1'b1};
    }
    zero_shift_cp: coverpoint (s2_previous_enqueue_ptr == 0 && s2_shift == 0 && output_lanes[0]) iff (!reset && output_fire) {
      bins zero_pointer_slot_zero = {1'b1};
    }
    nonzero_shift_cp: coverpoint (s2_shift != 0 && aligned_head && s2_previous_enqueue_ptr[1:0] == s2_shift)
      iff (!reset && output_fire) {
      bins nonzero_shift_matches_slot = {1'b1};
    }
    writeback_count_cp: coverpoint matching_writeback iff (!reset) {
      bins instr_count_matches_enq = {1'b1};
    }
    writeback_sources_cp: coverpoint writeback_owner.dual iff (!reset && matching_writeback) {
      bins dual_fetch_sources_match = {1'b1};
    }
    first_invalid_cp: coverpoint (s1_instruction_count == {1'b0, first_block_starts})
      iff (!reset && s1_valid && s1_first_invalid_taken && s1_second_valid && !s1_flush) {
      bins first_invalid_taken_masks_second = {1'b1};
    }
  endgroup

  ifu_compact_decode_cg compact_decode_cov = new;

  frontend_ifu_compact_cg compact_cov = new;

  wire checker_request_without_fault = checker_request && !checker_has_fault;
  wire not_taken_checker_request = checker_request_without_fault &&
    checker_has_entries && checker_all_not_taken;
  wire [4:0] accumulated_checker_taken_kinds = seen_checker_taken_kinds | checker_taken_kinds;
  wire [15:0] accumulated_checker_taken_offsets = seen_checker_taken_offsets | checker_taken_offsets;
  wire [3:0] accumulated_checker_jump_faults = seen_checker_jump_faults | checker_jump_faults;

  always_ff @(posedge clock) begin
    not_taken_checker_pending <= !reset && not_taken_checker_request;
    // The request classifications accumulate for the lifetime of the coverage instance.
    if (!reset && checker_request_without_fault) begin
      seen_checker_taken_kinds <= accumulated_checker_taken_kinds;
      seen_checker_taken_offsets <= accumulated_checker_taken_offsets;
    end
    if (!reset && checker_request && checker_has_fault)
      seen_checker_jump_faults <= accumulated_checker_jump_faults;
  end

  wire request_fault = checker_request && checker_has_fault;
  wire first_fault_rvc = aligned_rvc[first_fault_slot];
  wire [4:0] first_fault_offset = aligned_offset[first_fault_slot];
  wire first_cross_rvi = !first_fault_rvc && !aligned_second_block[first_fault_slot] &&
    aligned_cross_block[first_fault_slot];
  wire first_invalid_branch = first_fault == INVALID_TAKEN &&
    branch_type[first_fault_slot] == 2'd1 && first_fault_offset == 5'd15;
  wire inclusive_fault_range = |older_lanes && |younger_lanes && fixed_valid[first_fault_slot] &&
    (older_lanes & fixed_valid) == older_lanes && !(|(younger_lanes & fixed_valid));

  // PredChecker registers the request independently of IFU writeback and IBuffer stalls.
  predicted_redirect_t request_redirect, request_prediction;
  always_comb begin
    request_prediction = current_checker_prediction;
    if (first_fault == JAL_NOT_TAKEN)
      request_prediction.target = aligned_pc[first_fault_slot] + jump_offset[first_fault_slot];
  end
  logic request_pending, request_jal, request_dual;
  logic incomplete_tail;
  logic [1:0] tail_opcode_kind;
  logic both_blocks_fault, first_prefix_retained;

  logic [1:0][6:0] request_owners;
  logic [1:0][49:0] request_pcs;
  wire response_valid = request_pending && checker_redirect;
  wire dual_response = response_valid && request_dual;
  wire response_metadata = response_valid &&
    {checker_invalid_taken, checker_rvc, checker_block_select, checker_cross_block,
     checker_branch_type, checker_ras_action, checker_end_offset} ==
    {request_redirect.invalid_taken, request_redirect.rvc, request_redirect.block_select,
     request_redirect.cross_block, request_redirect.branch_type, request_redirect.ras_action,
     request_redirect.end_offset};
  wire response_target = response_valid && checker_target == request_redirect.target;
  wire response_checked = response_metadata && response_target;
  wire second_owner_response = checker_block_select || checker_cross_block;
  wire second_owner_writeback = response_checked && second_owner_response && request_dual &&
    wb_valid && wb_redirect_valid && wb_owner == request_owners && wb_block_pc == request_pcs &&
    wb_redirect_ftq == request_owners[1] && wb_redirect_pc == request_pcs[1] &&
    wb_redirect_target == checker_target && wb_redirect_offset == checker_end_offset &&
    wb_redirect_attributes == {checker_taken, checker_rvc, checker_branch_type, checker_ras_action};
  bit [1:0] target_kinds_seen;
  wire [1:0] response_kind = request_jal ? 2'b10 : 2'b01;

  always_ff @(posedge clock) begin
    request_pending <= !reset && request_fault;
    // The incomplete slot has a low halfword but no valid instruction.
    incomplete_tail <= !reset && request_fault && first_fault == INVALID_TAKEN &&
      encoded_invalid_tail(int'(first_fault_slot)) && !s2_flush &&
      !$isunknown(aligned_data[first_fault_slot][6:0]);
    if (request_fault)
      tail_opcode_kind <= decode_branch(aligned_data[first_fault_slot][6:0]);
    if (!reset && request_fault) begin
      request_redirect <= request_prediction;
      request_jal <= first_fault == JAL_NOT_TAKEN;
      request_dual <= s2_valid && !s2_flush && !s2_use_uncache && s2_first_valid && s2_dual &&
        s2_owner[0] != s2_owner[1];
      both_blocks_fault <= |(fault_candidates & ~second_block_lanes) &&
        |(fault_candidates & second_block_lanes);
      first_prefix_retained <= |first_block_valid_lanes &&
        (fixed_valid & first_block_valid_lanes) == first_block_valid_lanes;
      request_owners <= s2_owner;
      request_pcs <= s2_block_pc;
    end
    if (!reset && response_target)
      target_kinds_seen <= target_kinds_seen | response_kind;
  end

  covergroup frontend_predchecker_request_cg @(posedge clock);
    option.per_instance = 1;
    first_fault_cp: coverpoint first_fault iff (!reset && request_fault) {
      bins jal_not_taken = {JAL_NOT_TAKEN};
      bins jalr_not_taken = {JALR_NOT_TAKEN};
      bins ret_not_taken = {RETURN_NOT_TAKEN};
    }
    invalid_taken_cp: coverpoint ((request_fault && first_fault == INVALID_TAKEN) ||
      (checker_redirect && checker_invalid_taken)) iff (!reset) {
      bins invalid_taken = {1'b1};
    }
    non_cfi_cp: coverpoint first_fault iff (!reset && request_fault &&
      !first_fault_rvc && first_fault_offset <= 14) {
      bins not_cfi_taken = {NON_CFI_TAKEN};
    }
    incomplete_branch_cp: coverpoint first_invalid_branch iff (!reset && request_fault) {
      bins invalid_taken_branch_at_offset_15 = {1'b1};
    }
    incomplete_opcode_cp: coverpoint tail_opcode_kind
      iff (!reset && incomplete_tail && response_checked && checker_invalid_taken &&
           !checker_non_cfi_taken && checker_branch_type == 0 && checker_ras_action == 0) {
      bins jal_low_half_restores_next_halfword = {2'd2};
      bins jalr_low_half_restores_next_halfword = {2'd3};
      bins non_cfi_low_half_restores_next_halfword = {2'd0};
    }
    compressed_fault_cp: coverpoint first_fault iff (!reset && request_fault && first_fault_rvc) {
      bins compressed_jal = {JAL_NOT_TAKEN};
      bins compressed_jalr = {JALR_NOT_TAKEN};
      bins compressed_non_cfi_taken = {NON_CFI_TAKEN};
    }
    crossing_fault_cp: coverpoint first_fault iff (!reset && request_fault && first_cross_rvi) {
      bins crossing_jal = {JAL_NOT_TAKEN};
      bins crossing_jalr = {JALR_NOT_TAKEN};
      bins crossing_non_cfi_taken = {NON_CFI_TAKEN};
    }
    before_taken_cp: coverpoint first_fault iff (!reset && request_fault && |(cfi_taken_slots & younger_lanes)) {
      bins jal_before_taken_cfi = {JAL_NOT_TAKEN};
      bins jalr_before_taken_cfi = {JALR_NOT_TAKEN};
    }
    before_crossing_cp: coverpoint first_fault iff (!reset && request_fault && younger_cross_taken) {
      bins jal_before_crossing_taken_cfi = {JAL_NOT_TAKEN};
    }
    before_jump_cp: coverpoint first_fault iff (!reset && request_fault &&
      |((jal_faults | jalr_faults) & younger_lanes)) {
      bins jalr_before_younger_jump_fault = {JALR_NOT_TAKEN};
    }
    before_invalid_cp: coverpoint first_fault iff (!reset && request_fault && younger_invalid_fault) {
      bins jal_before_invalid_taken = {JAL_NOT_TAKEN};
      bins jalr_before_invalid_taken = {JALR_NOT_TAKEN};
    }
    before_non_cfi_cp: coverpoint first_fault iff (!reset && request_fault && |(non_cfi_faults & younger_lanes)) {
      bins jump_before_non_cfi_taken = {JAL_NOT_TAKEN, JALR_NOT_TAKEN};
    }
    multiple_faults_cp: coverpoint (fault_count >= 2) iff (!reset && request_fault) {
      bins earliest_fault_selected = {1'b1};
    }
    fixed_range_cp: coverpoint inclusive_fault_range iff (!reset && request_fault) {
      bins fault_inclusive_younger_masked = {1'b1};
    }
    target_kinds_cp: coverpoint (target_kinds_seen | response_kind) iff (!reset && response_target) {
      bins direct_and_sequential_targets = {2'b11};
    }
    metadata_cp: coverpoint response_metadata iff (!reset) {
      bins metadata_matches_earliest_fault = {1'b1};
    }
    redirect_cp: coverpoint response_checked iff (!reset) {
      bins target_and_metadata_match = {1'b1};
    }
    first_owner_cp: coverpoint second_owner_response iff (!reset && response_checked) {
      bins first_block_redirect = {1'b0};
    }
    second_owner_cp: coverpoint second_owner_writeback iff (!reset) {
      bins second_block_redirect_written_to_ftq = {1'b1};
    }
    dual_redirect_cp: coverpoint second_owner_response iff (!reset && dual_response) {
      bins first_block = {1'b0};
      bins second_block = {1'b1};
    }
    dual_fault_priority_cp: coverpoint both_blocks_fault iff (!reset && dual_response && !second_owner_response) {
      bins first_fault_masks_second = {1'b1};
    }
    second_invalid_cp: coverpoint checker_invalid_taken
      iff (!reset && dual_response && second_owner_response && first_prefix_retained) {
      bins second_invalid_after_first_prefix = {1'b1};
    }
    registered_index_cp: coverpoint (checker_fault_index_valid && checker_fault_index == pending_fault_index)
      iff (!reset && checker_pending && checker_redirect) {
      bins registered_index_matches_first_fault = {1'b1};
    }
    not_taken_cp: coverpoint not_taken_checker_request iff (!reset) {
      bins non_cfi_and_not_taken_branches_without_fault = {1'b1};
    }
    no_redirect_cp: coverpoint checker_redirect iff (!reset && !backend_redirect && not_taken_checker_pending) {
      bins not_taken_request_has_no_next_cycle_checker_redirect = {1'b0};
    }
    taken_branch_cp: coverpoint checker_taken_kinds[0] iff (!reset && checker_request_without_fault) {
      bins request_contains_taken_branch_without_fault = {1'b1};
    }
    observed_taken_branch_cp:
      coverpoint accumulated_checker_taken_kinds[0] iff (!reset && checker_request_without_fault) {
        bins taken_branch_seen_without_fault = {1'b1};
    }
    observed_taken_jal_cp:
      coverpoint accumulated_checker_taken_kinds[1] iff (!reset && checker_request_without_fault) {
        bins taken_jal_seen_without_fault = {1'b1};
    }
    taken_jump_kinds_cp: coverpoint {accumulated_checker_taken_kinds[4], accumulated_checker_taken_kinds[2:1]}
      iff (!reset && checker_request_without_fault) {
        bins taken_jal_jalr_and_return_without_fault = {3'b111};
    }
    taken_indirect_forms_cp: coverpoint accumulated_checker_taken_kinds[4:2]
      iff (!reset && checker_request_without_fault) {
        bins taken_jalr_call_and_return_without_fault = {3'b111};
    }
    taken_offsets_cp: coverpoint (&accumulated_checker_taken_offsets)
      iff (!reset && checker_request_without_fault) {
        bins taken_cfi_observed_at_all_sixteen_end_offsets = {1'b1};
    }
    jump_faults_cp: coverpoint (&accumulated_checker_jump_faults)
      iff (!reset && checker_request && checker_has_fault) {
        bins unpredicted_jal_jalr_call_and_return_candidates = {1'b1};
    }
  endgroup

  frontend_predchecker_request_cg predchecker_request_cov = new;

  covergroup frontend_predchecker_fault_completion_cg with function sample(fault_e delivered, bit no_remask,
    bit earliest_fault, bit inclusive_range, bit all_target_kinds, bit all_owner_kinds);
    option.per_instance = 1;
    retained_fault_cp: coverpoint delivered {
      bins unpredicted_rvi_jal_keeps_fault_slot_and_redirects = {JAL_NOT_TAKEN};
      bins unpredicted_rvi_jalr_keeps_fault_slot_and_redirects = {JALR_NOT_TAKEN};
      bins unpredicted_return_keeps_pop_attribute_and_redirects = {RETURN_NOT_TAKEN};
      bins predicted_rvi_non_cfi_keeps_fault_slot_and_redirects = {NON_CFI_TAKEN};
    }
    no_remask_cp: coverpoint no_remask {
      bins not_taken_window_writes_back_without_checker_redirect = {1'b1};
    }
    earliest_fault_cp: coverpoint earliest_fault {
      bins simultaneous_faults_select_earliest_registered_metadata = {1'b1};
    }
    inclusive_range_cp: coverpoint inclusive_range {
      bins accepted_prefix_includes_fault_slot_and_excludes_valid_suffix = {1'b1};
    }
    target_kinds_cp: coverpoint all_target_kinds {
      bins verified_direct_and_sequential_recovery_targets = {1'b1};
    }
    owner_kinds_cp: coverpoint all_owner_kinds {
      bins verified_first_second_and_cross_block_redirect_owners = {1'b1};
    }
  endgroup

  frontend_predchecker_fault_completion_cg predchecker_fault_completion_cov = new;

  always @(posedge clock) begin
    if (!reset)
      predchecker_fault_completion_cov.sample(delivered_instruction_fault, verified_no_remask_writeback === 1'b1,
        (applied_checker_correction && competing_faults) === 1'b1,
        (verified_checker_range_delivery && writeback_owner.retains_fault_between_prefix_and_suffix) === 1'b1,
        ((|completed_checker_target_kind) && &(observed_checker_target_kinds | completed_checker_target_kind)) === 1'b1,
        ((|completed_checker_owner_kind) && &(observed_checker_owner_kinds | completed_checker_owner_kind)) === 1'b1);
  end

  covergroup frontend_conditional_invalid_taken_cg with function sample(bit corrected);
    option.per_instance = 1;
    branch_tail_redirect_cp: coverpoint corrected {
      bins incomplete_rvi_branch_clears_attributes_and_redirects_to_next_halfword = {1'b1};
    }
  endgroup

  frontend_conditional_invalid_taken_cg conditional_invalid_taken_cov = new;

  always @(posedge clock) begin
    if (!reset)
      conditional_invalid_taken_cov.sample(verified_conditional_invalid_tail === 1'b1);
  end

  covergroup frontend_ifu_held_delivery_cg with function sample(bit accepted, bit multiple_stalls);
    option.per_instance = 1;
    held_fire_cp: coverpoint accepted {
      bins previously_stalled_payload_handshakes_unchanged = {1'b1};
    }
    held_sequence_cp: coverpoint (accepted && multiple_stalls) {
      bins payload_held_through_consecutive_stalls_and_accepted_unchanged = {1'b1};
    }
  endgroup

  frontend_ifu_held_delivery_cg held_delivery_cov = new;

  always @(posedge clock) begin
    if (!reset)
      held_delivery_cov.sample((payload_held && ibuffer_fire) === 1'b1, held_on_multiple_edges);
  end

  covergroup frontend_ifu_saved_tail_completion_cg with function sample(bit completed);
    option.per_instance = 1;
    saved_tail_completion_cp: coverpoint completed {
      bins current_window_enqueues_rvi_from_verified_previous_cacheable_tail = {1'b1};
    }
  endgroup

  frontend_ifu_saved_tail_completion_cg saved_tail_completion_cov = new;

  // Read the accepting window before the S2 witness is retired or replaced.
  always @(posedge clock) begin
    if (!reset && verified_stitched_delivery)
      saved_tail_completion_cov.sample(source_tail_completion === 1'b1);
  end

  covergroup frontend_cacheable_window_cross_cg with function sample(
    window_shape_e shape, width_e width, prediction_e prediction, delivery_e delivery);
    option.per_instance = 1;
    window_shape_cp: coverpoint shape {
      bins single_cacheable_fetch_window = {SINGLE_BLOCK_WINDOW};
      bins dual_cacheable_fetch_window = {DUAL_BLOCK_WINDOW};
      bins cacheable_fetch_window_crosses_line = {CROSSES_CACHELINE};
      bins cacheable_fetch_completes_previous_window_half = {COMPLETES_SAVED_HALF};
      bins cacheable_fetch_completes_previous_page_half = {COMPLETES_PREVIOUS_PAGE_HALF};
    }
    instruction_width_cp: coverpoint width {
      bins compressed_instruction_start = {COMPRESSED_START};
      bins full_width_instruction_start = {FULL_WIDTH_START};
      bins rvi_stitched_from_saved_half = {STITCHED_RVI};
    }
    prediction_cp: coverpoint prediction {
      bins lane_not_predicted_taken = {NOT_TAKEN_LANE};
      bins control_flow_lane_predicted_taken = {PREDICTED_TAKEN_LANE};
      bins invalid_taken_lane_in_window = {INVALID_TAKEN_LANE};
      bins non_control_flow_lane_predicted_taken = {NON_CFI_TAKEN_LANE};
    }
    delivery_cp: coverpoint delivery {
      bins cacheable_window_delivered = {DELIVERED};
      bins cacheable_window_stalled_at_ibuffer = {HELD_AT_IBUFFER};
      bins checker_redirect_suppresses_cacheable_window = {CANCELED_BY_CHECKER};
      bins backend_redirect_suppresses_cacheable_window = {CANCELED_BY_BACKEND};
      bins backend_and_checker_compete_on_cacheable_window = {CANCELED_WITH_BACKEND_AND_CHECKER};
      bins checker_writeback_repairs_incomplete_taken_tail = {CHECKER_REDIRECTS_INVALID_TAIL};
    }
    cacheable_shape_width_prediction_delivery: cross
      window_shape_cp, instruction_width_cp, prediction_cp, delivery_cp {
        ignore_bins stitch_requires_saved_half_window =
          binsof(instruction_width_cp.rvi_stitched_from_saved_half) &&
          !binsof(window_shape_cp.cacheable_fetch_completes_previous_window_half) &&
          !binsof(window_shape_cp.cacheable_fetch_completes_previous_page_half);
        ignore_bins saved_half_window_requires_stitched_rvi =
          (binsof(window_shape_cp.cacheable_fetch_completes_previous_window_half) ||
           binsof(window_shape_cp.cacheable_fetch_completes_previous_page_half)) &&
          !binsof(instruction_width_cp.rvi_stitched_from_saved_half);
        ignore_bins invalid_taken_tail_is_never_delivered =
          binsof(prediction_cp.invalid_taken_lane_in_window) && binsof(delivery_cp.cacheable_window_delivered);
        ignore_bins invalid_taken_tail_uses_full_width_encoding =
          binsof(prediction_cp.invalid_taken_lane_in_window) &&
          !binsof(instruction_width_cp.full_width_instruction_start);
        ignore_bins invalid_tail_writeback_requires_invalid_taken =
          binsof(delivery_cp.checker_writeback_repairs_incomplete_taken_tail) &&
          !binsof(prediction_cp.invalid_taken_lane_in_window);
    }
  endgroup

  frontend_cacheable_window_cross_cg window_cross_cov = new;
  wire canceled_cacheable_window = s2_valid && s2_cacheable && s2_flush && !output_valid &&
    (backend_redirect || wb_redirect) && !$isunknown({backend_redirect, wb_redirect});
  wire held_cacheable_window = clean_cacheable_stage && output_valid && !output_ready;

  always @(posedge clock) begin : sample_cacheable_window
    window_shape_e shape;
    width_e width;
    prediction_e prediction;
    delivery_e delivery;
    if (!reset && (ibuffer_present || held_cacheable_window || canceled_cacheable_window)) begin
      if (canceled_cacheable_window) begin
        delivery = backend_redirect ?
          (wb_redirect ? CANCELED_WITH_BACKEND_AND_CHECKER : CANCELED_BY_BACKEND) : CANCELED_BY_CHECKER;
      end else begin
        delivery = output_ready ? DELIVERED : HELD_AT_IBUFFER;
      end
      for (int lane = 0; lane < 36; ++lane) begin
        // The invalid-taken marker survives after IFU clips the incomplete RVI from aligned_valid.
        if ((held_cacheable_window || canceled_cacheable_window) && encoded_invalid_tail(lane) &&
            !$isunknown(s2_window_shape)) begin
          window_cross_cov.sample(s2_window_shape, FULL_WIDTH_START, INVALID_TAKEN_LANE, delivery);
        end else if ((canceled_cacheable_window ? aligned_valid[lane] : coherent_output[lane]) &&
            !aligned_invalid_taken[lane] &&
            !$isunknown({aligned_predicted_taken[lane], aligned_invalid_taken[lane],
                         aligned_rvc[lane], branch_type[lane], s2_saved_half,
                         s2_dual, crosses_cacheline}) &&
            (canceled_cacheable_window || !$isunknown(output_ready))) begin
          if (s2_saved_half && lane == int'(s2_shift)) begin
            // A failed stitch check must not credit an ordinary instruction start.
            if ((stitch_pending && !aligned_rvc[lane] && s2_first_block_pc == stitched_pc + 50'd1 &&
                 aligned_pc[lane] == stitched_pc && aligned_data[lane] == stitched_instruction &&
                 (canceled_cacheable_window || stitch_lanes[lane])) !== 1'b1) continue;
            shape = (&stitched_pc[10:0]) ? COMPLETES_PREVIOUS_PAGE_HALF : COMPLETES_SAVED_HALF;
            width = STITCHED_RVI;
          end else begin
            shape = s2_window_shape;
            width = aligned_rvc[lane] ? COMPRESSED_START : FULL_WIDTH_START;
          end
          if (aligned_predicted_taken[lane] && branch_type[lane] == 2'd0)
            prediction = NON_CFI_TAKEN_LANE;
          else if (aligned_predicted_taken[lane])
            prediction = PREDICTED_TAKEN_LANE;
          else
            prediction = NOT_TAKEN_LANE;
          window_cross_cov.sample(shape, width, prediction, delivery);
        end
      end
    end
    if (!reset && pending_encoded_invalid_tail && owned_checker_writeback && fault_window_clipped &&
        !backend_redirect)
      window_cross_cov.sample(pending_window_shape, FULL_WIDTH_START, INVALID_TAKEN_LANE,
        CHECKER_REDIRECTS_INVALID_TAIL);
  end

  covergroup frontend_ifu_trigger_predecode_cg with function sample(bit unchanged);
    option.per_instance = 1;
    same_instruction_predecode_cp: coverpoint unchanged {
      bins pc_trigger_match_keeps_instruction_boundary_and_predecode = {1'b1};
    }
  endgroup

  frontend_ifu_trigger_predecode_cg trigger_predecode_cov = new;

  always @(posedge clock) begin : sample_trigger_predecode
    predecode_lane_t decoded_lane;
    half_pc_t pc;
    if (reset) begin
      untriggered_predecode.delete();
    end else if (clean_cacheable_stage) begin
      for (int lane = 0; lane < 36; ++lane) begin
        decoded_lane = {
          aligned_data[lane], aligned_rvc[lane], aligned_predicted_taken[lane],
          aligned_invalid_taken[lane], aligned_second_block[lane], aligned_cross_block[lane],
          aligned_offset[lane], predecode_is_rvc[lane], branch_type[lane],
          ras_action[lane], jump_offset[lane], expanded_data[lane]
        };
        if (aligned_valid[lane] && !$isunknown({aligned_pc[lane], decoded_lane,
            trigger_pc_hits[lane], s2_owner[0], s2_dual}) &&
            (!(aligned_second_block[lane] || aligned_cross_block[lane]) ||
             (s2_dual && !$isunknown(s2_owner[1])))) begin
          pc = half_pc_t'(aligned_pc[lane]);
          if (trigger_pc_hits[lane] == '0) begin
            untriggered_predecode[pc] = decoded_lane;
          end else if (checker_request && untriggered_predecode.exists(pc) != 0) begin
            trigger_predecode_cov.sample(decoded_lane == untriggered_predecode[pc]);
          end
        end
      end
    end
  end
endmodule

module frontend_ifu_non_cfi_resolve_funcov (
  input logic clock,
  input logic reset,
  input logic backend_redirect,
  input logic owned_non_cfi_writeback,
  input logic wb_can_train,
  input logic [115:0] wb_payload,
  input logic resolve_valid,
  input logic [115:0] resolve_payload
);
  logic pending;
  logic [115:0] expected_resolve;
  wire matching_resolve = pending && resolve_valid && resolve_payload == expected_resolve;

  always_ff @(posedge clock) begin
    if (reset || backend_redirect) begin
      pending <= 1'b0;
    end else begin
      pending <= owned_non_cfi_writeback && wb_can_train && !$isunknown(wb_payload);
      if (owned_non_cfi_writeback && wb_can_train)
        expected_resolve <= wb_payload;
    end
  end

  covergroup frontend_ifu_non_cfi_resolve_cg @(posedge clock);
    option.per_instance = 1;
    training_resolve_cp: coverpoint matching_resolve iff (!reset && !backend_redirect) {
      bins non_cfi_taken_writeback_reaches_ftq_resolve_as_mispredict = {1'b1};
    }
  endgroup

  frontend_ifu_non_cfi_resolve_cg resolve_cov = new;
endmodule

module frontend_taken_jal_successor_funcov (
  input logic clock,
  input logic reset,
  input logic ftq_rewinds,
  input logic [6:0] ftq_head,
  input logic [6:0] ftq_tail,
  input logic [63:0][49:0] ftq_start_pc,
  input logic [63:0] ftq_taken,
  input logic checker_window,
  input logic clean_checker_writeback,
  input logic [1:0][6:0] source_owner,
  input logic [1:0][49:0] source_start_pc,
  input logic [1:0][49:0] decoded_target,
  input logic [1:0] decoded_jal,
  input logic [1:0] decoded_rvc
);
  logic [1:0] matched_widths;
  logic [1:0] wb_matched_widths;
  wire [6:0] live_entries = ftq_tail - ftq_head;

  always_comb begin
    logic [6:0] owner;
    logic [6:0] successor;
    logic [6:0] successor_distance;
    matched_widths = '0;
    for (int block = 0; block < 2; ++block) begin
      owner = source_owner[block];
      successor = owner + 7'd1;
      successor_distance = successor - ftq_head;
      if (checker_window && !ftq_rewinds && decoded_jal[block] &&
          live_entries <= 7'd64 && successor_distance > 7'd0 && successor_distance < live_entries &&
          ftq_taken[owner[5:0]] && ftq_start_pc[owner[5:0]] == source_start_pc[block] &&
          ftq_start_pc[successor[5:0]] == decoded_target[block] && !$isunknown(decoded_rvc[block]))
        matched_widths[decoded_rvc[block]] = 1'b1;
    end
  end

  always_ff @(posedge clock) begin
    if (reset) wb_matched_widths <= '0;
    else wb_matched_widths <= matched_widths;
  end

  covergroup frontend_taken_jal_successor_cg @(posedge clock);
    option.per_instance = 1;
    predicted_rvi_jal_cp: coverpoint wb_matched_widths[0]
      iff (!reset && !ftq_rewinds && clean_checker_writeback) {
      bins rvi_jal_target_matches_next_live_ftq_start = {1'b1};
    }
    predicted_rvc_jal_cp: coverpoint wb_matched_widths[1]
      iff (!reset && !ftq_rewinds && clean_checker_writeback) {
      bins compressed_jump_target_matches_next_live_ftq_start = {1'b1};
    }
  endgroup

  frontend_taken_jal_successor_cg taken_jal_cov = new;
endmodule
