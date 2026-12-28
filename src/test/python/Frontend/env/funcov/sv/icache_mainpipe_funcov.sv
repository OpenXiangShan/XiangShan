package frontend_icache_mainpipe_funcov_types;
  typedef enum logic [4:0] {
    INVALID_LAYOUT, SINGLE_LINE, SINGLE_CROSS_LINE, SAME_LINE_SINGLE_SINGLE,
    SAME_LINE_SINGLE_CROSS, SAME_LINE_CROSS_SINGLE, SAME_LINE_CROSS_CROSS,
    FIRST_TAIL_SHARED, SECOND_TAIL_SHARED, ADJACENT_LINES, ODD_DISTANCE,
    SAME_META_BANK, BOTH_CROSS_FIRST_TAIL_SHARED, BOTH_CROSS_SECOND_TAIL_SHARED,
    SEPARATE_SINGLE_CROSS, SEPARATE_CROSS_SINGLE, SEPARATE_CROSS_CROSS
  } main_layout_t;
endpackage

module frontend_icache_mainpipe_funcov (
  input logic clock, reset,
  input logic certified_release, certified_write, dual_enqueue,
  input logic [1:0][56:0] written_id,
  input logic [5:0] head_ptr, queue_count,
  input logic [6:0] read_owner,
  input logic accept, flush, data_read,
  input logic second_candidate, second_metadata, second_accepted,
  input logic two_fetch_reason_visible,
  input logic [1:0] two_fetch_fail_reason,
  input logic blocked_by_attribute, blocked_by_exception,
  input logic [3:0][7:0] candidate_banks,
  input logic enqueue_second,
  input logic [1:0] cross_line,
  input logic [3:0][7:0] sets,
  input logic [3:0][3:0] ways,
  input logic [35:0] physical_tag,
  input logic [3:0] clean_refill, any_refill, miss_slots,
  input logic [41:0] miss_block,
  input logic [7:0] miss_set,
  input logic miss_fire, reads_match, prefetch_enabled, fencei,
  input logic out_valid, out_ready, out_second, out_cacheable,
  input logic [56:0] request0, request1, delivery0, delivery1,
  input logic [46:0] delivery_paddr,
  input logic [511:0] data0, data1,
  input logic [5:0] size0, size1,
  input logic [95:0] delivery_ranges,
  input logic [1:0][4:0] request_end,
  input logic [1:0][511:0] sram_data,
  input logic sram_result,
  input logic [511:0] refill_data,
  input logic disabled_ftq_query, prefetch_empty,
  input logic [56:0] query_request,
  input logic [49:0] query_key,
  input logic [3:0] query_way,
  input logic prefetch_miss_fire,
  input logic [49:0] prefetch_miss_key,
  input logic [3:0] new_fetch_slot, reused_fetch_slot, response_source,
  input logic matched_clean_write, has_reused_fetch,
  input logic [1:0][2:0] candidate_exception,
  input logic [1:0] candidate_nonleaf,
  input logic [1:0] delivered_pbmt,
  input logic [2:0] out_exception,
  input logic out_pmp_fault, out_pmp_mmio, out_backend_exception,
  input logic certified_fault_without_second_entry,
  input logic [5:0] lookup_read_pointer,
  input logic [3:0] replacement_touches,
  input logic [3:0][7:0] touch_sets,
  input logic [3:0][1:0] touch_ways
);
  import frontend_icache_mainpipe_funcov_types::*;

  // Classification uses the accepted fetch blocks and the two-halfword-address line bits.
  wire [44:0] first_line = request0[49:5];
  wire [44:0] second_line = request1[49:5];
  wire same_page = first_line[44:6] == second_line[44:6];
  wire same_start_line = first_line == second_line;
  wire first_before_second = first_line + 45'd1 == second_line;
  wire second_before_first = second_line + 45'd1 == first_line;
  main_layout_t active_layout, candidate_layout;

  always_comb begin
    candidate_layout = INVALID_LAYOUT;
    if (!second_candidate)
      candidate_layout = cross_line[0] ? SINGLE_CROSS_LINE : SINGLE_LINE;
    else if (same_page) begin
      case (cross_line)
        2'b00: begin
          if (same_start_line) candidate_layout = SAME_LINE_SINGLE_SINGLE;
          else if (first_before_second || second_before_first) candidate_layout = ADJACENT_LINES;
          else if (sets[0][0] != sets[2][0]) candidate_layout = ODD_DISTANCE;
          else candidate_layout = SAME_META_BANK;
        end
        2'b01: begin
          if (same_start_line) candidate_layout = SAME_LINE_CROSS_SINGLE;
          else if (first_before_second) candidate_layout = FIRST_TAIL_SHARED;
          else candidate_layout = SEPARATE_CROSS_SINGLE;
        end
        2'b10: begin
          if (same_start_line) candidate_layout = SAME_LINE_SINGLE_CROSS;
          else if (second_before_first) candidate_layout = SECOND_TAIL_SHARED;
          else candidate_layout = SEPARATE_SINGLE_CROSS;
        end
        2'b11: begin
          if (same_start_line) candidate_layout = SAME_LINE_CROSS_CROSS;
          else if (first_before_second) candidate_layout = BOTH_CROSS_FIRST_TAIL_SHARED;
          else if (second_before_first) candidate_layout = BOTH_CROSS_SECOND_TAIL_SHARED;
          else candidate_layout = SEPARATE_CROSS_CROSS;
        end
      endcase
    end
  end

  wire [3:0] active_lines = {second_accepted && cross_line[1], second_accepted,
                            cross_line[0], 1'b1};
  logic [3:0] unique_lines, initial_hits;
  logic consistent_ways;
  always_comb begin
    unique_lines = active_lines;
    initial_hits = '0;
    consistent_ways = 1'b1;
    for (int later = 0; later < 4; later++) begin
      if (active_lines[later]) begin
        initial_hits[later] = |ways[later];
        consistent_ways &= $onehot0(ways[later]);
        for (int earlier = 0; earlier < later; earlier++) begin
          if (active_lines[earlier] && sets[later] == sets[earlier]) begin
            unique_lines[later] = 1'b0;
            consistent_ways &= ways[earlier] == ways[later];
          end
        end
      end
    end
  end

  logic [3:0] conflict_pairs;
  logic candidate_ways_consistent;
  wire [3:0] candidate_lines = {second_candidate && cross_line[1], second_candidate,
                                cross_line[0], 1'b1};
  always_comb begin
    conflict_pairs = '0;
    candidate_ways_consistent = 1'b1;
    for (int a = 0; a < 4; a++) begin
      if (candidate_lines[a]) begin
        candidate_ways_consistent &= $onehot0(ways[a]);
        for (int b = 0; b < a; b++) begin
          if (candidate_lines[b] && sets[a] == sets[b])
            candidate_ways_consistent &= ways[a] == ways[b];
        end
      end
    end
    for (int a = 0; a < 2; a++) begin
      for (int b = 0; b < 2; b++) begin
        conflict_pairs[2 * a + b] = candidate_lines[a] && candidate_lines[2 + b] &&
          (|(candidate_banks[a] & candidate_banks[2 + b])) &&
          sets[a] != sets[2 + b] && ways[a] == ways[2 + b];
      end
    end
  end

  wire bank_conflict = |conflict_pairs;
  logic observed, dual, degraded;
  logic prefetch_stayed_disabled;
  logic flow_ok;
  logic [1:0] saved_cross_line;
  logic [2:0] line_count, hit_count;
  logic [3:0] scenario_hits;
  logic [3:0] missing_slots, issued_slots, line_key_matches;
  logic [3:0][7:0] accepted_sets;
  logic [3:0][3:0] accepted_waymasks;
  logic [3:0] expected_touches;
  logic [5:0] expected_read_pointer;
  logic replacement_checked;
  logic touches_match;
  logic [3:0][41:0] accepted_blocks;
  logic [1:0][5:0] expected_size;
  logic [1:0][4:0] accepted_offset;
  logic [1:0][5:0] accepted_bank_range;
  logic [1:0] accepted_set_parity;
  logic accepted_ranges_legal, accepted_range_overlap;
  logic [3:0] accepted_equal_way_pairs;
  logic [1:0][511:0] expected_data;
  logic [3:0][7:0] accepted_bank_map;
  logic [1:0][7:0] bank_available;
  logic payload_matches;
  logic [31:0] expected_rvc_map;
  logic [31:0] expected_first_range, expected_total_range;
  logic [1:0][5:0] candidate_size;
  logic [1:0][5:0] candidate_bank_range;
  logic [3:0][7:0] range_bank_masks;
  logic [3:0] equal_way_pairs;
  wire candidate_ranges_legal =
    request_end[0] >= {1'b0, request0[3:0]} &&
    sets[0] == request0[12:5] &&
    (!cross_line[0] || (request0[10:5] != 6'h3f && sets[1] == sets[0] + 8'd1)) &&
    (!second_accepted || (request_end[1] >= {1'b0, request1[3:0]} &&
      sets[2] == request1[12:5] &&
      (!cross_line[1] || (request1[10:5] != 6'h3f && sets[3] == sets[2] + 8'd1)) &&
      int'(candidate_size[0]) + int'(candidate_size[1]) <= 32)) &&
    range_bank_masks[1:0] == candidate_banks[1:0] &&
    (!second_accepted || range_bank_masks[3:2] == candidate_banks[3:2]);
  wire range_overlap = |((range_bank_masks[0] | range_bank_masks[1]) &
                         (range_bank_masks[2] | range_bank_masks[3]));

  // The end position is relative to the 32B-aligned start half. Compute bank
  // intervals from the two addresses, independently of the FTQ bank masks.
  always_comb begin
    range_bank_masks = '0;
    for (int slot = 0; slot < 2; slot++) begin
      automatic logic [4:0] start_offset = slot == 0 ? request0[4:0] : request1[4:0];
      automatic logic [5:0] end_offset = {1'b0, request_end[slot]} +
        (start_offset[4] ? 6'd16 : 6'd0);
      candidate_bank_range[slot] = {start_offset[4:2], end_offset[4:2]};
      for (int bank = 0; bank < 16; bank++)
        range_bank_masks[2 * slot + bank / 8][bank % 8] =
          bank >= int'(start_offset[4:2]) && bank <= int'(end_offset[5:2]);
    end
    equal_way_pairs = '0;
    for (int a = 0; a < 2; a++)
      for (int b = 0; b < 2; b++)
        equal_way_pairs[2 * a + b] = active_lines[a] && active_lines[2 + b] &&
          sets[a] != sets[2 + b] && ways[a] == ways[2 + b];
  end
  logic [3:0] missing_lines, refilled;
  logic [56:0] first_identity, second_identity;
  logic [7:0] held_cycles;
  logic stable_during_hold;
  logic [511:0] held_data0, held_data1;
  logic [5:0] held_size0, held_size1;
  logic [95:0] held_ranges;
  wire correctly_owned = delivery0 == first_identity && out_second == dual &&
    (!dual || delivery1 == second_identity);
  // The generated IFU interface retains the first block's physical address.
  wire delivery_paddr_matches = delivery_paddr == {accepted_blocks[0][41:6], first_identity[10:0]};
  logic held_data_matches;
  wire held_payload_matches = correctly_owned && delivery_paddr_matches && held_data_matches &&
    size0 == held_size0 && delivery_ranges == held_ranges && (!dual || size1 == held_size1);
  always_comb begin
    held_data_matches = 1'b1;
    for (int slot = 0; slot < 2; slot++)
      for (int offset = 0; offset < 32; offset++)
        if (offset < int'(expected_size[slot])) begin
          automatic int index = (int'(accepted_offset[slot]) + offset) % 32;
          held_data_matches &= slot == 0 ? data0[16 * index +: 16] == held_data0[16 * index +: 16] :
            data1[16 * index +: 16] == held_data1[16 * index +: 16];
        end
  end
  wire clean_delivery = !reset && !flush && observed && out_valid && out_ready &&
    out_cacheable && correctly_owned &&
    ((refilled | clean_refill) & missing_lines) == missing_lines;
  wire [3:0] slot_fires = miss_fire ? miss_slots : '0;
  wire miss_matches = !miss_fire || ($onehot(slot_fires) &&
    (slot_fires & ~line_key_matches) == 0 &&
    (slot_fires & (~missing_slots | issued_slots)) == 0);
  wire early_refill = |(any_refill & missing_slots) && issued_slots != missing_slots;
  wire unexpected_refill = |(any_refill & (~missing_slots | refilled)) ||
    |(any_refill & ~clean_refill);
  // One physical return can set both logical slot bits for a shared line.
  wire early_output = out_valid && (refilled & missing_lines) != missing_lines;
  wire checked_delivery = clean_delivery && flow_ok && !fencei &&
    !early_refill && !unexpected_refill && !early_output &&
    miss_matches && (issued_slots | slot_fires) == missing_slots && payload_matches;
  wire flow_delivery = checked_delivery && !degraded && prefetch_stayed_disabled && !prefetch_enabled;
  wire stable_delivery = checked_delivery && !degraded && held_cycles > 1 &&
    stable_during_hold && held_payload_matches;

  // The conflict is classified at S0, then sampled only after both FTQ owners
  // are served as two distinct, checked single-block transactions.
  logic conflict_degrade;
  logic replay_accepted, replay_pending;
  logic [56:0] deferred_identity;
  main_layout_t deferred_layout;
  logic [3:0] deferred_conflicts, deferred_hits;
  logic deferred_head_ways_equal, deferred_other_ways_ok;
  wire matched_replacement_and_consume = sram_result ? touches_match : replacement_checked;
  wire first_degraded_delivery = conflict_degrade && checked_delivery && degraded &&
    matched_replacement_and_consume;
  wire replay_delivery = checked_delivery && replay_accepted && !dual &&
    first_identity == deferred_identity && matched_replacement_and_consume;
  wire [1:0] selected_range_shape = {candidate_banks[0][7] && candidate_banks[2][7],
                                     candidate_banks[0][0] && candidate_banks[2][0]};
  logic [2:0] deferred_bank_shape;

  logic other_conflict_ways_ok;
  always_comb begin
    other_conflict_ways_ok = 1'b1;
    if ($onehot(conflict_pairs) && candidate_layout inside {
        BOTH_CROSS_FIRST_TAIL_SHARED, BOTH_CROSS_SECOND_TAIL_SHARED,
        SEPARATE_SINGLE_CROSS, SEPARATE_CROSS_SINGLE, SEPARATE_CROSS_CROSS}) begin
      for (int a = 0; a < 2; a++) begin
        for (int b = 0; b < 2; b++) begin
          if (conflict_pairs[2*a+b]) begin
            if (candidate_layout == SEPARATE_CROSS_CROSS) begin
              other_conflict_ways_ok &= $onehot(ways[1-a]) && $onehot(ways[3-b]) &&
                ways[1-a] != ways[3-b];
            end else begin
              for (int line = 0; line < 4; line++) begin
                if (candidate_lines[line] && sets[line] != sets[a] && sets[line] != sets[2+b])
                  other_conflict_ways_ok &= $onehot(ways[line]) && ways[line] != ways[a];
              end
            end
          end
        end
      end
    end
  end

  wire [3:0] candidate_way_hits = {(|ways[3]), (|ways[2]), (|ways[1]), (|ways[0])};
  logic [3:0] candidate_hits;
  always_comb begin
    // H/M order is A/B/C/D as defined by each layout in the canonical table.
    // A rejected R1 still contributes to the independent S0 conflict classification.
    case (candidate_layout)
      SINGLE_LINE, SAME_LINE_SINGLE_SINGLE: candidate_hits = {3'b0, candidate_way_hits[0]};
      SINGLE_CROSS_LINE, SAME_LINE_SINGLE_CROSS, SAME_LINE_CROSS_SINGLE,
      SAME_LINE_CROSS_CROSS, FIRST_TAIL_SHARED, SECOND_TAIL_SHARED:
        candidate_hits = {2'b0, (candidate_layout == SAME_LINE_SINGLE_CROSS ||
          candidate_layout == SECOND_TAIL_SHARED) ? candidate_way_hits[3] : candidate_way_hits[1],
          candidate_layout == SECOND_TAIL_SHARED ? candidate_way_hits[2] : candidate_way_hits[0]};
      ADJACENT_LINES, ODD_DISTANCE, SAME_META_BANK:
        candidate_hits = {2'b0, candidate_way_hits[2], candidate_way_hits[0]};
      BOTH_CROSS_FIRST_TAIL_SHARED: candidate_hits = {1'b0, candidate_way_hits[3], candidate_way_hits[1:0]};
      BOTH_CROSS_SECOND_TAIL_SHARED: candidate_hits = {1'b0, candidate_way_hits[1:0], candidate_way_hits[2]};
      SEPARATE_SINGLE_CROSS: candidate_hits = {1'b0, candidate_way_hits[3:2], candidate_way_hits[0]};
      SEPARATE_CROSS_SINGLE: candidate_hits = {1'b0, candidate_way_hits[2:0]};
      SEPARATE_CROSS_CROSS: candidate_hits = candidate_way_hits;
      default: candidate_hits = '0;
    endcase
    for (int slot = 0; slot < 4; slot++)
      line_key_matches[slot] = miss_block == accepted_blocks[slot] &&
        miss_set == accepted_sets[slot];
  end
  always_comb begin
    candidate_size[0] = {1'b0, request_end[0]} - {2'b0, request0[3:0]} + 6'd1;
    candidate_size[1] = {1'b0, request_end[1]} - {2'b0, request1[3:0]} + 6'd1;
    expected_first_range = 32'hFFFFFFFF >> (32 - int'(expected_size[0]));
    expected_total_range = 32'hFFFFFFFF >>
      (32 - int'(expected_size[0]) - int'(expected_size[1]));
    expected_rvc_map = '0;
    payload_matches = size0 == expected_size[0] && (!dual || size1 == expected_size[1]);
    for (int slot = 0; slot < 2; slot++) begin
      for (int halfword = 0; halfword < 32; halfword++) begin
        if (halfword < int'(expected_size[slot])) begin
          automatic int index = (int'(accepted_offset[slot]) + halfword) % 32;
          automatic int position = halfword + (slot == 0 ? 0 : int'(expected_size[0]));
          automatic int line = 2 * slot + int'(index < int'(accepted_offset[slot]));
          automatic bit live_sram = sram_result && !missing_slots[line];
          automatic logic [15:0] expected = live_sram ? sram_data[slot][16 * index +: 16] :
            expected_data[slot][16 * index +: 16];
          automatic logic [15:0] actual = slot == 0 ? data0[16 * index +: 16] :
            data1[16 * index +: 16];
          payload_matches &= (live_sram || bank_available[slot][index / 4]) && expected == actual;
          if (position < 32)
            expected_rvc_map[position] = expected[1:0] != 2'b11;
        end
      end
    end
    payload_matches &= delivery_ranges ==
      {expected_first_range, expected_total_range, expected_rvc_map};
  end

  // The Data SRAM read returns one cycle after the matched FTQ/WayLookup
  // acceptance. Validate the actual replacement-policy touches at that edge.
  always_comb begin
    touches_match = lookup_read_pointer == expected_read_pointer &&
      replacement_touches == expected_touches;
    for (int line = 0; line < 4; line++) begin
      if (expected_touches[line]) begin
        touches_match &= touch_sets[line] == accepted_sets[line] &&
          (4'b0001 << touch_ways[line]) == accepted_waymasks[line];
      end
    end
  end
  always_ff @(posedge clock) begin
    if (reset || flush || fencei) begin
      replacement_checked <= 1'b0;
    end else if (accept) begin
      replacement_checked <= 1'b0;
      expected_touches <= initial_hits;
      expected_read_pointer <= lookup_read_pointer + (second_accepted ? 6'd2 : 6'd1);
      accepted_waymasks <= ways;
    end else if (sram_result) begin
      replacement_checked <= touches_match;
    end
  end

  always_ff @(posedge clock) begin
    if (reset || flush) begin
      observed <= 1'b0;
      flow_ok <= 1'b0;
      held_cycles <= '0;
      stable_during_hold <= 1'b0;
    end else if (accept) begin
      observed <= data_read && consistent_ways;
      prefetch_stayed_disabled <= !prefetch_enabled;
      flow_ok <= reads_match && !fencei && candidate_layout != INVALID_LAYOUT &&
        (second_accepted ? !bank_conflict : 1'b1);
      active_layout <= candidate_layout;
      scenario_hits <= candidate_hits;
      expected_size <= {second_accepted ? candidate_size[1] : 6'd0, candidate_size[0]};
      accepted_offset <= {request1[4:0], request0[4:0]};
      accepted_bank_range <= candidate_bank_range;
      accepted_set_parity <= {request1[5], request0[5]};
      accepted_ranges_legal <= candidate_ranges_legal;
      accepted_range_overlap <= range_overlap;
      accepted_equal_way_pairs <= equal_way_pairs;
      bank_available <= '0;
      accepted_bank_map <= '0;
      for (int slot = 0; slot < 2; slot++) begin
        for (int bank = 0; bank < 8; bank++) begin
          if (slot == 0 || second_accepted) begin
            // Cacheline bank order starts at the request's line-local offset.
            automatic logic [49:0] pc = slot == 0 ? request0[49:0] : request1[49:0];
            for (int index = 0; index < 4; index++) begin
              if (((bank * 4 + index - int'(pc[4:0]) + 32) % 32) < int'(candidate_size[slot]))
                accepted_bank_map[2 * slot + int'(bank < int'(pc[4:2]))][bank] <= 1'b1;
            end
          end
        end
      end
      missing_slots <= active_lines & ~initial_hits;
      issued_slots <= '0;
      accepted_sets <= sets;
      accepted_blocks <= {{physical_tag, (second_line[5:0] + 6'd1)},
                          {physical_tag, second_line[5:0]},
                          {physical_tag, (first_line[5:0] + 6'd1)},
                          {physical_tag, first_line[5:0]}};
      dual <= second_accepted;
      degraded <= second_candidate && !second_accepted;
      saved_cross_line <= cross_line;
      line_count <= 3'($countones(unique_lines));
      hit_count <= 3'($countones(initial_hits & unique_lines));
      missing_lines <= unique_lines & ~initial_hits;
      refilled <= '0;
      first_identity <= request0;
      second_identity <= request1;
      held_cycles <= '0;
      stable_during_hold <= 1'b1;
    end else if (out_valid && out_ready) begin
      observed <= 1'b0;
      flow_ok <= 1'b0;
      held_cycles <= '0;
    end else if (observed) begin
      refilled <= refilled | clean_refill;
      issued_slots <= issued_slots | slot_fires;
      prefetch_stayed_disabled <= prefetch_stayed_disabled && !prefetch_enabled;
      flow_ok <= flow_ok && !fencei && !early_refill &&
        !unexpected_refill && !early_output && miss_matches;
      for (int line = 0; line < 4; line++) begin
        for (int bank = 0; bank < 8; bank++) begin
          if (accepted_bank_map[line][bank] &&
              ((sram_result && !missing_slots[line]) || clean_refill[line])) begin
            expected_data[line / 2][64 * bank +: 64] <= clean_refill[line]
              ? refill_data[64 * bank +: 64] : sram_data[line / 2][64 * bank +: 64];
            bank_available[line / 2][bank] <= 1'b1;
          end
        end
      end
      if (out_valid && !out_ready) begin
        if (held_cycles != '1)
          held_cycles <= held_cycles + 1'b1;
        if (held_cycles == 0) begin
          held_data0 <= data0;
          held_data1 <= data1;
          held_size0 <= size0;
          held_size1 <= size1;
          held_ranges <= delivery_ranges;
          stable_during_hold <= correctly_owned && delivery_paddr_matches && payload_matches;
        end else begin
          stable_during_hold <= stable_during_hold && held_payload_matches && payload_matches;
        end
      end else if (held_cycles != 0) begin
        stable_during_hold <= 1'b0;
      end
    end
  end

  always_ff @(posedge clock) begin
    if (reset || flush || fencei) begin
      conflict_degrade <= 1'b0;
      replay_pending <= 1'b0;
      replay_accepted <= 1'b0;
    end else begin
      if (first_degraded_delivery && !accept)
        replay_pending <= 1'b1;
      if (accept) begin
        conflict_degrade <= second_candidate && second_metadata && !second_accepted &&
          !(replay_pending || first_degraded_delivery) &&
          bank_conflict && candidate_ways_consistent && !blocked_by_attribute &&
          !blocked_by_exception && data_read && reads_match;
        replay_accepted <= (replay_pending || first_degraded_delivery) &&
          request0 == deferred_identity && !second_accepted;
        replay_pending <= 1'b0;
        if (second_candidate && second_metadata && !second_accepted && bank_conflict &&
            !(replay_pending || first_degraded_delivery)) begin
          deferred_identity <= request1;
          deferred_layout <= candidate_layout;
          deferred_conflicts <= conflict_pairs;
          deferred_hits <= candidate_hits;
          deferred_head_ways_equal <= ways[0] == ways[1];
          deferred_other_ways_ok <= other_conflict_ways_ok;
          deferred_bank_shape <= {request0[4:2] == request1[4:2], selected_range_shape};
        end
      end else if (out_valid && out_ready) begin
        conflict_degrade <= 1'b0;
        replay_accepted <= 1'b0;
      end
    end
  end

  // S0 records why dual selection was rejected. PMP and the final exception
  // are sampled from the S1 response for that same first-block owner.
  logic gated_candidate, gated_by_mmio, gated_miss_sent;
  logic gated_fault_excluded_second;
  localparam logic [1:0] NO_META_REASON = 2'd0, HAS_MMIO_REASON = 2'd2;
  logic [1:0] saved_fail_reason;
  wire no_meta_encoding_ok = !two_fetch_reason_visible || saved_fail_reason == NO_META_REASON;
  wire has_mmio_encoding_ok = !two_fetch_reason_visible || saved_fail_reason == HAS_MMIO_REASON;
  logic [1:0] gated_layout_shape;
  main_layout_t gated_layout;
  logic [2:0] saved_first_fault, saved_candidate_fault;
  logic saved_candidate_nonleaf;
  wire [2:0] selected_itlb_fault = candidate_exception[0] != 0
    ? candidate_exception[0] : candidate_exception[1];
  wire selected_nonleaf = candidate_exception[0] != 0
    ? candidate_nonleaf[0] : candidate_nonleaf[1];
  wire [2:0] expected_degraded_fault = saved_first_fault != 0
    ? saved_first_fault : out_pmp_fault ? 3'd3 : 3'd0;
  wire gated_delivery = !reset && !flush && !fencei && gated_candidate &&
    out_valid && out_ready && correctly_owned && !out_second && !out_backend_exception &&
    out_exception == expected_degraded_fault && size0 == expected_size[0] &&
    delivery_ranges[95:64] == expected_first_range &&
    delivery_ranges[63:32] == expected_first_range &&
    !gated_miss_sent && !miss_fire && any_refill == 0 && matched_replacement_and_consume;
  wire [2:0] selected_attribute = {out_pmp_mmio, delivered_pbmt};
  always_ff @(posedge clock) begin
    if (reset || flush || fencei) begin
      gated_candidate <= 1'b0;
      gated_miss_sent <= 1'b0;
    end else if (accept) begin
      gated_candidate <= second_candidate && !second_accepted && data_read && reads_match &&
        ((certified_fault_without_second_entry && !second_metadata) ||
         (second_metadata && !bank_conflict && blocked_by_attribute && !blocked_by_exception));
      saved_fail_reason <= two_fetch_fail_reason;
      gated_by_mmio <= second_metadata && blocked_by_attribute;
      gated_fault_excluded_second <= certified_fault_without_second_entry;
      gated_layout_shape <= cross_line;
      gated_layout <= candidate_layout;
      saved_first_fault <= candidate_exception[0];
      saved_candidate_fault <= selected_itlb_fault;
      saved_candidate_nonleaf <= selected_nonleaf;
      gated_miss_sent <= 1'b0;
    end else if (out_valid && out_ready) begin
      gated_candidate <= 1'b0;
    end else
      gated_miss_sent <= gated_miss_sent || miss_fire || any_refill != 0;
  end

  // A departed PrefetchPipe query is tied to the later MainPipe acceptance by
  // the full FTQ pointer, PC, physical block, virtual set and original waymask.
  typedef enum logic [2:0] {NO_DISABLED_FETCH, DISABLED_HIT, DISABLED_NEW,
    DISABLED_FETCH_REUSE, DISABLED_PREFETCH_REUSE} disabled_fetch_t;
  logic [127:0] disabled_queries;
  logic [49:0] query_pc [128];
  logic [49:0] saved_query_key [128];
  logic [3:0] saved_query_way [128];
  wire [6:0] query_index = query_request[56:50];
  wire [6:0] request_index = request0[56:50];
  wire [49:0] accepted_key = {physical_tag, request0[10:5], sets[0]};
  wire matching_query = disabled_queries[request_index] &&
    query_pc[request_index] == request0[49:0] &&
    saved_query_key[request_index] == accepted_key && saved_query_way[request_index] == ways[0];
  logic disabled_fetch;
  disabled_fetch_t disabled_fetch_kind;
  logic [3:0] disabled_fetch_source;
  logic disabled_write_seen;
  wire matching_write = clean_refill[0] && matched_clean_write &&
    disabled_fetch_kind != NO_DISABLED_FETCH && disabled_fetch_kind != DISABLED_HIT &&
    response_source == disabled_fetch_source;
  wire disabled_fetch_finished = checked_delivery && disabled_fetch && !prefetch_enabled &&
    !(prefetch_miss_fire && prefetch_miss_key == {accepted_blocks[0], accepted_sets[0]}) &&
    (disabled_fetch_kind == DISABLED_HIT || disabled_write_seen);
  always_ff @(posedge clock) begin
    if (reset || flush || fencei || prefetch_enabled) begin
      disabled_queries <= '0;
      disabled_fetch <= 1'b0;
      disabled_write_seen <= 1'b0;
      disabled_fetch_kind <= NO_DISABLED_FETCH;
    end else begin
      if (disabled_ftq_query) begin
        disabled_queries[query_index] <= 1'b1;
        query_pc[query_index] <= query_request[49:0];
        saved_query_key[query_index] <= query_key;
        saved_query_way[query_index] <= query_way;
      end
      if (accept) begin
        disabled_queries[request_index] <= 1'b0;
        disabled_fetch <= matching_query && prefetch_empty &&
          !second_candidate && !cross_line[0] && !blocked_by_attribute && !blocked_by_exception;
        disabled_fetch_kind <= ways[0] != 0 ? DISABLED_HIT : NO_DISABLED_FETCH;
        disabled_write_seen <= 1'b0;
      end else if (out_valid && out_ready) begin
        disabled_fetch <= 1'b0;
      end else if (disabled_fetch) begin
        if (prefetch_miss_fire && prefetch_miss_key == {accepted_blocks[0], accepted_sets[0]})
          disabled_fetch <= 1'b0;
        if (miss_fire) begin
          if (disabled_fetch_kind != NO_DISABLED_FETCH || !miss_matches) begin
            disabled_fetch <= 1'b0;
          end else if ($onehot(new_fetch_slot)) begin
            disabled_fetch_kind <= DISABLED_NEW;
            for (int source = 0; source < 4; source++) begin
              if (new_fetch_slot[source])
                disabled_fetch_source <= 4'(source);
            end
          end else if (has_reused_fetch) begin
            disabled_fetch_source <= reused_fetch_slot;
            disabled_fetch_kind <= reused_fetch_slot < 4 ? DISABLED_FETCH_REUSE : DISABLED_PREFETCH_REUSE;
          end else begin
            disabled_fetch <= 1'b0;
          end
        end
        if (matching_write)
          disabled_write_seen <= 1'b1;
      end
    end
  end

  logic warm_snapshot, fence_observed, fence_with_redirect, post_fence_fetch;
  logic [56:0] warmed_owner;
  logic [49:0] warmed_key;
  logic [511:0] warmed_data;
  logic [5:0] warmed_size;
  wire after_fence_delivery = checked_delivery && post_fence_fetch && !dual &&
    accepted_blocks[0] == warmed_key[49:8] && accepted_sets[0] == warmed_key[7:0];
  logic valid_bytes_changed;
  always_comb begin
    valid_bytes_changed = 1'b0;
    for (int index = 0; index < 32; index++) begin
      if (index < int'(warmed_size)) begin
        automatic int position = (int'(accepted_offset[0]) + index) % 32;
        valid_bytes_changed |= data0[16 * position +: 16] != warmed_data[16 * position +: 16];
      end
    end
  end
  always_ff @(posedge clock) begin
    if (reset) begin
      warm_snapshot <= 1'b0;
      fence_observed <= 1'b0;
      fence_with_redirect <= 1'b0;
      post_fence_fetch <= 1'b0;
    end else begin
      if (checked_delivery && !dual && !saved_cross_line[0] && missing_lines == 0 && !fence_observed) begin
        warm_snapshot <= 1'b1;
        warmed_owner <= first_identity;
        warmed_key <= {accepted_blocks[0], accepted_sets[0]};
        warmed_data <= data0;
        warmed_size <= size0;
      end
      if (fencei) begin
        fence_observed <= warm_snapshot;
        fence_with_redirect <= warm_snapshot && (fence_with_redirect || flush);
      end else if (flush && fence_observed) begin
        fence_with_redirect <= 1'b1;
      end
      if (accept) begin
        post_fence_fetch <= fence_observed && fence_with_redirect && !second_candidate &&
          !cross_line[0] && ways[0] == 0 && accepted_key == warmed_key &&
          request0[49:0] == warmed_owner[49:0] && request0 != warmed_owner;
      end else if (flush || fencei || (out_valid && out_ready)) begin
        post_fence_fetch <= 1'b0;
      end
      if (after_fence_delivery) begin
        fence_observed <= 1'b0;
        fence_with_redirect <= 1'b0;
        warm_snapshot <= 1'b0;
      end
    end
  end

  // A coincident enqueue cannot be consumed on the same edge. Require
  // first delivery, the exact deferred owner at the new head and its delivery.
  logic lost_second, waited_second, delivered_first, accepted_later, wrote_later;
  logic [56:0] missing_id;
  logic [5:0] next_head;
  wire [1:0] writing_missing = {enqueue_second && dual_enqueue && written_id[1] == missing_id,
    enqueue_second && written_id[0] == missing_id};
  wire writing_candidate = enqueue_second && (written_id[0] == request1 ||
    (dual_enqueue && written_id[1] == request1));
  always_ff @(posedge clock) begin
    if (reset || flush || fencei) begin
      lost_second <= 0;
      accepted_later <= 0;
    end else begin
      if (lost_second) begin
        if (checked_delivery && !dual && second_identity == missing_id) delivered_first <= 1;
        if (|writing_missing) wrote_later <= 1;
        if (head_ptr != next_head || (wrote_later && |writing_missing)) lost_second <= 0;
      end
      if (out_valid && out_ready) accepted_later <= 0;
      if (accept) begin
        accepted_later <= lost_second && head_ptr == next_head && wrote_later &&
          (delivered_first || (checked_delivery && !dual && second_identity == missing_id)) &&
          request0 == missing_id && read_owner == missing_id[56:50] && reads_match;
        lost_second <= data_read && reads_match && second_candidate && !second_metadata &&
          !second_accepted && !blocked_by_attribute && !blocked_by_exception && queue_count == 1;
        if (second_candidate && !second_metadata) begin
          next_head <= head_ptr + 1'b1;
          missing_id <= request1;
          waited_second <= writing_candidate;
          wrote_later <= writing_candidate;
          delivered_first <= 0;
        end
      end
    end
  end

  // Join issue/return/release to the disabled fetch before closing delivery.
  logic disabled_released;
  logic [3:0] return_id;
  logic disabled_return;
  always_ff @(posedge clock) begin
    if (reset || flush || fencei || prefetch_enabled || accept) begin
      disabled_released <= 0;
      disabled_return <= 0;
    end else begin
      disabled_return <= matching_write && disabled_fetch && certified_write;
      if (matching_write) return_id <= response_source;
      if (disabled_return)
        disabled_released <= certified_release && return_id == disabled_fetch_source;
    end
  end
  wire verified_disabled_fetch = disabled_fetch_finished && (disabled_fetch_kind == DISABLED_HIT ||
    disabled_released || (disabled_return && certified_release && return_id == disabled_fetch_source));

  covergroup icache_mainpipe_fence_refetch_cg @(posedge clock);
    option.per_instance = 1;
    cold_requery_cp: coverpoint after_fence_delivery iff (!reset) {
      bins previous_sram_hit_becomes_miss_and_refills = {1};
    }
    changed_instruction_bytes_cp: coverpoint valid_bytes_changed
      iff (after_fence_delivery && size0 == warmed_size) {
      bins new_bytes_in_refetched_range = {1};
    }
  endgroup
  icache_mainpipe_fence_refetch_cg fence_refetch = new;

  covergroup icache_mainpipe_single_flow_cg @(posedge clock);
    option.per_instance = 1;
    scenario_cp: coverpoint {active_layout, scenario_hits} iff (flow_delivery) {
      bins single_line_h = {{SINGLE_LINE, 4'b0001}};
      bins single_line_m = {{SINGLE_LINE, 4'b0000}};
      bins single_cross_line_hh = {{SINGLE_CROSS_LINE, 4'b0011}};
      bins single_cross_line_hm = {{SINGLE_CROSS_LINE, 4'b0001}};
      bins single_cross_line_mh = {{SINGLE_CROSS_LINE, 4'b0010}};
      bins single_cross_line_mm = {{SINGLE_CROSS_LINE, 4'b0000}};
    }
    start_set_cp: coverpoint accepted_set_parity[0]
      iff (flow_delivery && !dual && accepted_ranges_legal);
    scenario_set_cross: cross scenario_cp, start_set_cp;
    disabled_fetch_cp: coverpoint disabled_fetch_kind iff (verified_disabled_fetch) {
      bins sram_hit = {DISABLED_HIT};
      bins new_fetch_mshr = {DISABLED_NEW};
      bins reused_fetch_mshr = {DISABLED_FETCH_REUSE};
      bins reused_prefetch_mshr = {DISABLED_PREFETCH_REUSE};
    }
    single_line_cp: coverpoint hit_count iff (clean_delivery && !dual && !degraded &&
                                             !saved_cross_line[0]) {
      bins miss = {0};
      bins hit = {1};
    }
    two_line_cp: coverpoint missing_lines[1:0]
      iff (clean_delivery && !dual && !degraded && saved_cross_line[0]) {
      bins both_hit = {2'b00};
      bins first_missing = {2'b01};
      bins second_missing = {2'b10};
      bins both_missing = {2'b11};
    }
  endgroup

  covergroup icache_mainpipe_dual_flow_cg @(posedge clock);
    option.per_instance = 1;
    scenario_cp: coverpoint {active_layout, scenario_hits} iff (flow_delivery) {
      bins same_line_single_single_h = {{SAME_LINE_SINGLE_SINGLE, 4'b0001}};
      bins same_line_single_single_m = {{SAME_LINE_SINGLE_SINGLE, 4'b0000}};
      bins same_line_single_cross_hh = {{SAME_LINE_SINGLE_CROSS, 4'b0011}};
      bins same_line_single_cross_hm = {{SAME_LINE_SINGLE_CROSS, 4'b0001}};
      bins same_line_single_cross_mh = {{SAME_LINE_SINGLE_CROSS, 4'b0010}};
      bins same_line_single_cross_mm = {{SAME_LINE_SINGLE_CROSS, 4'b0000}};
      bins same_line_cross_single_hh = {{SAME_LINE_CROSS_SINGLE, 4'b0011}};
      bins same_line_cross_single_hm = {{SAME_LINE_CROSS_SINGLE, 4'b0001}};
      bins same_line_cross_single_mh = {{SAME_LINE_CROSS_SINGLE, 4'b0010}};
      bins same_line_cross_single_mm = {{SAME_LINE_CROSS_SINGLE, 4'b0000}};
      bins same_line_cross_cross_hh = {{SAME_LINE_CROSS_CROSS, 4'b0011}};
      bins same_line_cross_cross_hm = {{SAME_LINE_CROSS_CROSS, 4'b0001}};
      bins same_line_cross_cross_mh = {{SAME_LINE_CROSS_CROSS, 4'b0010}};
      bins same_line_cross_cross_mm = {{SAME_LINE_CROSS_CROSS, 4'b0000}};
      bins first_tail_shared_hh = {{FIRST_TAIL_SHARED, 4'b0011}};
      bins first_tail_shared_hm = {{FIRST_TAIL_SHARED, 4'b0001}};
      bins first_tail_shared_mh = {{FIRST_TAIL_SHARED, 4'b0010}};
      bins first_tail_shared_mm = {{FIRST_TAIL_SHARED, 4'b0000}};
      bins second_tail_shared_hh = {{SECOND_TAIL_SHARED, 4'b0011}};
      bins second_tail_shared_hm = {{SECOND_TAIL_SHARED, 4'b0001}};
      bins second_tail_shared_mh = {{SECOND_TAIL_SHARED, 4'b0010}};
      bins second_tail_shared_mm = {{SECOND_TAIL_SHARED, 4'b0000}};
      bins adjacent_lines_hh = {{ADJACENT_LINES, 4'b0011}};
      bins adjacent_lines_hm = {{ADJACENT_LINES, 4'b0001}};
      bins adjacent_lines_mh = {{ADJACENT_LINES, 4'b0010}};
      bins adjacent_lines_mm = {{ADJACENT_LINES, 4'b0000}};
      bins odd_distance_hh = {{ODD_DISTANCE, 4'b0011}};
      bins odd_distance_hm = {{ODD_DISTANCE, 4'b0001}};
      bins odd_distance_mh = {{ODD_DISTANCE, 4'b0010}};
      bins odd_distance_mm = {{ODD_DISTANCE, 4'b0000}};
      bins same_meta_bank_hh = {{SAME_META_BANK, 4'b0011}};
      bins same_meta_bank_hm = {{SAME_META_BANK, 4'b0001}};
      bins same_meta_bank_mh = {{SAME_META_BANK, 4'b0010}};
      bins same_meta_bank_mm = {{SAME_META_BANK, 4'b0000}};
      bins both_cross_first_tail_shared_hhh = {{BOTH_CROSS_FIRST_TAIL_SHARED, 4'b0111}};
      bins both_cross_first_tail_shared_hhm = {{BOTH_CROSS_FIRST_TAIL_SHARED, 4'b0011}};
      bins both_cross_first_tail_shared_hmh = {{BOTH_CROSS_FIRST_TAIL_SHARED, 4'b0101}};
      bins both_cross_first_tail_shared_mhh = {{BOTH_CROSS_FIRST_TAIL_SHARED, 4'b0110}};
      bins both_cross_first_tail_shared_mhm = {{BOTH_CROSS_FIRST_TAIL_SHARED, 4'b0010}};
      bins both_cross_second_tail_shared_hhh = {{BOTH_CROSS_SECOND_TAIL_SHARED, 4'b0111}};
      bins both_cross_second_tail_shared_hhm = {{BOTH_CROSS_SECOND_TAIL_SHARED, 4'b0011}};
      bins both_cross_second_tail_shared_hmh = {{BOTH_CROSS_SECOND_TAIL_SHARED, 4'b0101}};
      bins both_cross_second_tail_shared_mhh = {{BOTH_CROSS_SECOND_TAIL_SHARED, 4'b0110}};
      bins both_cross_second_tail_shared_mhm = {{BOTH_CROSS_SECOND_TAIL_SHARED, 4'b0010}};
      bins separate_single_cross_hhh = {{SEPARATE_SINGLE_CROSS, 4'b0111}};
      bins separate_single_cross_hhm = {{SEPARATE_SINGLE_CROSS, 4'b0011}};
      bins separate_single_cross_hmh = {{SEPARATE_SINGLE_CROSS, 4'b0101}};
      bins separate_single_cross_hmm = {{SEPARATE_SINGLE_CROSS, 4'b0001}};
      bins separate_single_cross_mhh = {{SEPARATE_SINGLE_CROSS, 4'b0110}};
      bins separate_single_cross_mhm = {{SEPARATE_SINGLE_CROSS, 4'b0010}};
      bins separate_single_cross_mmh = {{SEPARATE_SINGLE_CROSS, 4'b0100}};
      bins separate_single_cross_mmm = {{SEPARATE_SINGLE_CROSS, 4'b0000}};
      bins separate_cross_single_hhh = {{SEPARATE_CROSS_SINGLE, 4'b0111}};
      bins separate_cross_single_hhm = {{SEPARATE_CROSS_SINGLE, 4'b0011}};
      bins separate_cross_single_hmh = {{SEPARATE_CROSS_SINGLE, 4'b0101}};
      bins separate_cross_single_hmm = {{SEPARATE_CROSS_SINGLE, 4'b0001}};
      bins separate_cross_single_mhh = {{SEPARATE_CROSS_SINGLE, 4'b0110}};
      bins separate_cross_single_mhm = {{SEPARATE_CROSS_SINGLE, 4'b0010}};
      bins separate_cross_single_mmh = {{SEPARATE_CROSS_SINGLE, 4'b0100}};
      bins separate_cross_single_mmm = {{SEPARATE_CROSS_SINGLE, 4'b0000}};
      bins separate_cross_cross_hhhh = {{SEPARATE_CROSS_CROSS, 4'b1111}};
      bins separate_cross_cross_hhhm = {{SEPARATE_CROSS_CROSS, 4'b0111}};
      bins separate_cross_cross_hhmh = {{SEPARATE_CROSS_CROSS, 4'b1011}};
      bins separate_cross_cross_hhmm = {{SEPARATE_CROSS_CROSS, 4'b0011}};
      bins separate_cross_cross_hmhh = {{SEPARATE_CROSS_CROSS, 4'b1101}};
      bins separate_cross_cross_hmmh = {{SEPARATE_CROSS_CROSS, 4'b1001}};
      bins separate_cross_cross_mhhh = {{SEPARATE_CROSS_CROSS, 4'b1110}};
      bins separate_cross_cross_mhhm = {{SEPARATE_CROSS_CROSS, 4'b0110}};
      bins separate_cross_cross_mmhh = {{SEPARATE_CROSS_CROSS, 4'b1100}};
    }
    shape_cp: coverpoint saved_cross_line iff (clean_delivery && dual) {
      bins both_single = {2'b00};
      bins first_crosses = {2'b01};
      bins second_crosses = {2'b10};
      bins both_cross = {2'b11};
    }
    line_count_cp: coverpoint line_count iff (clean_delivery && dual) {
      bins shared_line = {1};
      bins two_lines = {2};
      bins three_lines = {3};
      bins four_lines = {4};
    }
    line_result_cp: coverpoint {line_count, hit_count} iff (clean_delivery && dual) {
      bins one_line[] = {6'o10, 6'o11};
      bins two_lines[] = {[6'o20:6'o22]};
      bins three_lines[] = {[6'o30:6'o33]};
      bins four_lines[] = {[6'o40:6'o44]};
    }
    missing_slots_cp: coverpoint missing_lines iff (clean_delivery && dual) {
      bins all_initially_hit = {0};
      bins one_missing[] = {4'b0001, 4'b0010, 4'b0100, 4'b1000};
      bins two_missing[] = {4'b0011, 4'b0101, 4'b1001, 4'b0110, 4'b1010, 4'b1100};
      bins three_missing[] = {4'b0111, 4'b1011, 4'b1101, 4'b1110};
      bins four_missing = {4'b1111};
    }
    start_set_cp: coverpoint accepted_set_parity[0]
      iff (flow_delivery && dual && accepted_ranges_legal);
    scenario_set_cross: cross scenario_cp, start_set_cp;
  endgroup

  covergroup icache_mainpipe_bank_params_cg @(posedge clock);
    option.per_instance = 1;
    first_range_cp: coverpoint {accepted_set_parity[0], accepted_bank_range[0]}
      iff (flow_delivery && accepted_ranges_legal) {
      bins even_single[] = {[0:7], [9:15], [18:23], [27:31], [36:39], [45:47], [54:55], 63};
      bins odd_single[] = {[64:71], [73:79], [82:87], [91:95], [100:103], [109:111], [118:119], 127};
      bins even_cross[] = {[32:35], [40:43], [48:51], [56:59]};
      bins odd_cross[] = {[96:99], [104:107], [112:115], [120:123]};
    }
    second_range_cp: coverpoint {accepted_set_parity[1], accepted_bank_range[1]}
      iff (flow_delivery && dual && accepted_ranges_legal) {
      bins even_single[] = {[0:7], [9:15], [18:23], [27:31], [36:39], [45:47], [54:55], 63};
      bins odd_single[] = {[64:71], [73:79], [82:87], [91:95], [100:103], [109:111], [118:119], 127};
      bins even_cross[] = {[32:35], [40:43], [48:51], [56:59]};
      bins odd_cross[] = {[96:99], [104:107], [112:115], [120:123]};
    }
    ordered_starts_cp: coverpoint {accepted_bank_range[0][5:3], accepted_bank_range[1][5:3]}
      iff (flow_delivery && dual && accepted_ranges_legal) {
      bins pair[] = {[0:63]};
    }
    pair_relation_cp: coverpoint {accepted_set_parity[0] == accepted_set_parity[1],
                                  accepted_range_overlap, |accepted_equal_way_pairs}
      iff (flow_delivery && dual && accepted_ranges_legal) {
      bins relation[] = {[0:7]};
    }
  endgroup
  icache_mainpipe_bank_params_cg bank_params = new;

  covergroup icache_mainpipe_dual_degrade_cg @(posedge clock);
    option.per_instance = 1;
    // Bits of the conflict mask are C11, C10, C01, C00, in that order.
    conflict_replay_cp: coverpoint {deferred_layout, deferred_conflicts, deferred_hits}
      iff (replay_delivery && deferred_other_ways_ok) {
      bins same_line_single_cross_c01_hh = {{SAME_LINE_SINGLE_CROSS, 4'b0010, 4'b0011}};
      bins same_line_single_cross_c01_mm = {{SAME_LINE_SINGLE_CROSS, 4'b0010, 4'b0000}};
      bins same_line_cross_single_c10_hh = {{SAME_LINE_CROSS_SINGLE, 4'b0100, 4'b0011}};
      bins same_line_cross_single_c10_mm = {{SAME_LINE_CROSS_SINGLE, 4'b0100, 4'b0000}};
      bins first_tail_shared_c00_hh = {{FIRST_TAIL_SHARED, 4'b0001, 4'b0011}};
      bins first_tail_shared_c00_mm = {{FIRST_TAIL_SHARED, 4'b0001, 4'b0000}};
      bins second_tail_shared_c00_hh = {{SECOND_TAIL_SHARED, 4'b0001, 4'b0011}};
      bins second_tail_shared_c00_mm = {{SECOND_TAIL_SHARED, 4'b0001, 4'b0000}};
      bins adjacent_lines_c00_hh = {{ADJACENT_LINES, 4'b0001, 4'b0011}};
      bins adjacent_lines_c00_mm = {{ADJACENT_LINES, 4'b0001, 4'b0000}};
      bins odd_distance_c00_hh = {{ODD_DISTANCE, 4'b0001, 4'b0011}};
      bins odd_distance_c00_mm = {{ODD_DISTANCE, 4'b0001, 4'b0000}};
      bins same_meta_bank_c00_hh = {{SAME_META_BANK, 4'b0001, 4'b0011}};
      bins same_meta_bank_c00_mm = {{SAME_META_BANK, 4'b0001, 4'b0000}};
      bins both_cross_first_tail_shared_c00_hhh = {{BOTH_CROSS_FIRST_TAIL_SHARED, 4'b0001, 4'b0111}};
      bins both_cross_first_tail_shared_c00_mmh = {{BOTH_CROSS_FIRST_TAIL_SHARED, 4'b0001, 4'b0100}};
      bins both_cross_first_tail_shared_c11_hhh = {{BOTH_CROSS_FIRST_TAIL_SHARED, 4'b1000, 4'b0111}};
      bins both_cross_first_tail_shared_c11_hmm = {{BOTH_CROSS_FIRST_TAIL_SHARED, 4'b1000, 4'b0001}};
      bins both_cross_first_tail_shared_c00_c11_hhh = {{BOTH_CROSS_FIRST_TAIL_SHARED, 4'b1001, 4'b0111}};
      bins both_cross_first_tail_shared_c00_c11_mmm = {{BOTH_CROSS_FIRST_TAIL_SHARED, 4'b1001, 4'b0000}};
      bins both_cross_second_tail_shared_c00_hhh = {{BOTH_CROSS_SECOND_TAIL_SHARED, 4'b0001, 4'b0111}};
      bins both_cross_second_tail_shared_c00_mmh = {{BOTH_CROSS_SECOND_TAIL_SHARED, 4'b0001, 4'b0100}};
      bins both_cross_second_tail_shared_c11_hhh = {{BOTH_CROSS_SECOND_TAIL_SHARED, 4'b1000, 4'b0111}};
      bins both_cross_second_tail_shared_c11_hmm = {{BOTH_CROSS_SECOND_TAIL_SHARED, 4'b1000, 4'b0001}};
      bins both_cross_second_tail_shared_c00_c11_hhh = {{BOTH_CROSS_SECOND_TAIL_SHARED, 4'b1001, 4'b0111}};
      bins both_cross_second_tail_shared_c00_c11_mmm = {{BOTH_CROSS_SECOND_TAIL_SHARED, 4'b1001, 4'b0000}};
      bins separate_single_cross_c00_hhh = {{SEPARATE_SINGLE_CROSS, 4'b0001, 4'b0111}};
      bins separate_single_cross_c00_mmh = {{SEPARATE_SINGLE_CROSS, 4'b0001, 4'b0100}};
      bins separate_single_cross_c01_hhh = {{SEPARATE_SINGLE_CROSS, 4'b0010, 4'b0111}};
      bins separate_single_cross_c01_mhm = {{SEPARATE_SINGLE_CROSS, 4'b0010, 4'b0010}};
      bins separate_single_cross_c00_c01_hhh = {{SEPARATE_SINGLE_CROSS, 4'b0011, 4'b0111}};
      bins separate_single_cross_c00_c01_mmm = {{SEPARATE_SINGLE_CROSS, 4'b0011, 4'b0000}};
      bins separate_cross_single_c00_hhh = {{SEPARATE_CROSS_SINGLE, 4'b0001, 4'b0111}};
      bins separate_cross_single_c00_mhm = {{SEPARATE_CROSS_SINGLE, 4'b0001, 4'b0010}};
      bins separate_cross_single_c10_hhh = {{SEPARATE_CROSS_SINGLE, 4'b0100, 4'b0111}};
      bins separate_cross_single_c10_hmm = {{SEPARATE_CROSS_SINGLE, 4'b0100, 4'b0001}};
      bins separate_cross_single_c00_c10_hhh = {{SEPARATE_CROSS_SINGLE, 4'b0101, 4'b0111}};
      bins separate_cross_single_c00_c10_mmm = {{SEPARATE_CROSS_SINGLE, 4'b0101, 4'b0000}};
      bins separate_cross_cross_c00_hhhh = {{SEPARATE_CROSS_CROSS, 4'b0001, 4'b1111}};
      bins separate_cross_cross_c00_mhmh = {{SEPARATE_CROSS_CROSS, 4'b0001, 4'b1010}};
      bins separate_cross_cross_c11_hhhh = {{SEPARATE_CROSS_CROSS, 4'b1000, 4'b1111}};
      bins separate_cross_cross_c11_hmhm = {{SEPARATE_CROSS_CROSS, 4'b1000, 4'b0101}};
      bins separate_cross_cross_c00_c11_hmhm = {{SEPARATE_CROSS_CROSS, 4'b1001, 4'b0101}};
      bins separate_cross_cross_c00_c11_mhmh = {{SEPARATE_CROSS_CROSS, 4'b1001, 4'b1010}};
      bins separate_cross_cross_c00_c11_mmmm = {{SEPARATE_CROSS_CROSS, 4'b1001, 4'b0000}};
    }
    four_hit_double_conflict_cp: coverpoint deferred_head_ways_equal
      iff (replay_delivery && deferred_layout == SEPARATE_CROSS_CROSS &&
        deferred_conflicts == 4'b1001 && deferred_hits == 4'b1111) {
      bins distinct_pair_ways = {0};
      bins same_way = {1};
    }
    adjacent_overlap_cp: coverpoint deferred_bank_shape
      iff (replay_delivery && deferred_layout == ADJACENT_LINES && deferred_conflicts == 4'b0001) {
      wildcard bins different_start = {3'b0??};
      wildcard bins same_start = {3'b1??};
    }
    adjacent_overlap_bank_cp: coverpoint deferred_bank_shape[1:0]
      iff (replay_delivery && deferred_layout == ADJACENT_LINES && deferred_conflicts == 4'b0001) {
      bins middle_banks_only = {0};
      bins overlaps_bank_zero = {1};
      bins overlaps_bank_seven = {2};
    }
    missing_second_at_accept_cp: coverpoint waited_second
      iff (accepted_later && checked_delivery && first_identity == missing_id) {
      bins second_not_enqueued = {0};
      bins second_enqueued_same_cycle = {1};
    }
    itlb_only_reduces_pair_cp: coverpoint {saved_candidate_fault, saved_candidate_nonleaf}
      iff (gated_delivery && gated_fault_excluded_second && no_meta_encoding_ok &&
        selected_attribute == 0 &&
        !out_pmp_fault && saved_candidate_fault == saved_first_fault) {
      wildcard bins pf = {4'b001?};
      bins target_gpf = {4'b0100};
      bins implicit_guest_walk_gpf = {4'b0101};
      wildcard bins af = {4'b011?};
    }
    mmio_only_reduces_pair_cp: coverpoint selected_attribute
      iff (gated_delivery && gated_by_mmio && !out_pmp_fault && out_exception == 0) {
      bins nc = {3'b001};
      bins io = {3'b010};
      bins pmp_mmio = {3'b100};
      bins nc_mmio = {3'b101};
      bins io_mmio = {3'b110};
    }
    pmp_fault_reduces_mmio_pair_cp: coverpoint selected_attribute
      iff (gated_delivery && gated_by_mmio && has_mmio_encoding_ok &&
        out_pmp_fault && out_exception == 3'd3) {
      bins nc = {3'b001};
      bins io = {3'b010};
      bins pmp_mmio = {3'b100};
      bins nc_mmio = {3'b101};
      bins io_mmio = {3'b110};
    }
    mmio_with_itlb_fault_excludes_second_cp: coverpoint {
      saved_candidate_fault, saved_candidate_nonleaf, out_pmp_fault}
      iff (gated_delivery && gated_fault_excluded_second && no_meta_encoding_ok &&
        saved_first_fault != 0 &&
        saved_candidate_fault == saved_first_fault &&
        selected_attribute inside {3'b001, 3'b010, 3'b100, 3'b101, 3'b110}) {
      wildcard bins pf_only = {5'b001?0};
      wildcard bins af_only = {5'b011?0};
      bins target_gpf_only = {5'b01000};
      bins guest_walk_gpf_only = {5'b01010};
      wildcard bins pf_and_pmp = {5'b001?1};
      wildcard bins af_and_pmp = {5'b011?1};
      bins target_gpf_and_pmp = {5'b01001};
      bins guest_walk_gpf_and_pmp = {5'b01011};
    }
    fault_gate_layout_cp: coverpoint gated_layout_shape
      iff (gated_delivery && (gated_fault_excluded_second || gated_by_mmio)) {
      bins single_single = {2'b00};
      bins cross_single = {2'b01};
      bins single_cross = {2'b10};
      bins cross_cross = {2'b11};
    }
    fault_gate_relation_cp: coverpoint gated_layout iff (gated_delivery) {
      bins shared[] = {SAME_LINE_SINGLE_SINGLE, SAME_LINE_SINGLE_CROSS,
        SAME_LINE_CROSS_SINGLE, SAME_LINE_CROSS_CROSS, FIRST_TAIL_SHARED,
        SECOND_TAIL_SHARED, BOTH_CROSS_FIRST_TAIL_SHARED, BOTH_CROSS_SECOND_TAIL_SHARED};
      bins separate[] = {ADJACENT_LINES, ODD_DISTANCE, SAME_META_BANK,
        SEPARATE_SINGLE_CROSS, SEPARATE_CROSS_SINGLE, SEPARATE_CROSS_CROSS};
    }
    itlb_layout_cross: cross itlb_only_reduces_pair_cp, fault_gate_relation_cp;
    attribute_layout_cross: cross mmio_only_reduces_pair_cp, fault_gate_relation_cp;
    pmp_attribute_layout_cross: cross pmp_fault_reduces_mmio_pair_cp, fault_gate_relation_cp;
    itlb_attribute_cp: coverpoint selected_attribute
      iff (gated_delivery && gated_fault_excluded_second && no_meta_encoding_ok &&
        saved_first_fault != 0) {
      bins attribute[] = {3'b001, 3'b010, 3'b100, 3'b101, 3'b110};
    }
    itlb_attribute_layout_cross: cross mmio_with_itlb_fault_excludes_second_cp,
      itlb_attribute_cp, fault_gate_relation_cp;
    observed_reason_cp: coverpoint {gated_fault_excluded_second, selected_attribute != 0, saved_fail_reason}
      iff (two_fetch_reason_visible && gated_delivery &&
        ((gated_fault_excluded_second && no_meta_encoding_ok) ||
         (gated_by_mmio && has_mmio_encoding_ok && out_pmp_fault))) {
      bins no_meta_cacheable = {4'b1000};
      bins no_meta_noncacheable = {4'b1100};
      bins mmio_with_pmp_af = {4'b0110};
    }
    reason_cp: coverpoint {second_metadata, bank_conflict, blocked_by_attribute, blocked_by_exception}
      iff (!reset && accept && data_read && second_candidate && !second_accepted) {
      wildcard bins missing_second_metadata = {4'b0???};
      bins data_bank_conflict = {4'b1100};
      bins memory_attribute = {4'b1010};
      bins exception_state = {4'b1001};
      bins attribute_and_exception = {4'b1011};
    }
  endgroup

  icache_mainpipe_single_flow_cg single_flow = new;
  icache_mainpipe_dual_flow_cg dual_flow = new;
  icache_mainpipe_dual_degrade_cg dual_degrade = new;
endmodule

// Carry the checked MainPipe stall through the actual IFU pipeline. A flush
// invalidates only the affected stage. An enqueue consumes the witness once.
module frontend_icache_mainpipe_ifu_backpressure_funcov (
  input logic clock, reset,
  input logic stall_release, ifu_accept, ifu_advance, s1_flush, s2_flush,
  input logic [56:0] source0, source1, ibuffer0, ibuffer1,
  input logic [4:0] layout,
  input logic [3:0] hits,
  input logic [7:0] held,
  input logic dual, ibuffer_dual,
  input logic ibuffer_fire, ibuffer_checked
);
  import frontend_icache_mainpipe_funcov_types::*;
  typedef struct packed {
    logic valid, dual;
    main_layout_t layout;
    logic [3:0] hits;
    logic [7:0] held;
    logic [56:0] owner0, owner1;
  } stall_sample_t;
  stall_sample_t s1_sample, s2_sample;
  wire matched_delivery = !reset && !s2_flush && s2_sample.valid && ibuffer_fire && ibuffer_checked &&
    s2_sample.owner0 == ibuffer0 && s2_sample.dual == ibuffer_dual &&
    (!s2_sample.dual || s2_sample.owner1 == ibuffer1);

  always_ff @(posedge clock) begin
    if (reset || s1_flush)
      s1_sample.valid <= 1'b0;
    else if (ifu_accept)
      s1_sample <= '{stall_release, dual, main_layout_t'(layout), hits, held, source0, source1};
    else if (ifu_advance)
      s1_sample.valid <= 1'b0;

    if (reset || s2_flush)
      s2_sample.valid <= 1'b0;
    else if (ifu_advance && !s1_flush)
      s2_sample <= s1_sample;
    else if (ibuffer_fire)
      s2_sample.valid <= 1'b0;
  end

  covergroup icache_mainpipe_ifu_backpressure_cg @(posedge clock);
    option.per_instance = 1;
    dual_sources_cp: coverpoint {s2_sample.layout, s2_sample.hits} iff (matched_delivery && s2_sample.dual) {
      bins same_line_single_single_s = {{SAME_LINE_SINGLE_SINGLE, 4'b0001}};
      bins same_line_single_single_r = {{SAME_LINE_SINGLE_SINGLE, 4'b0000}};
      bins same_line_single_cross_ss = {{SAME_LINE_SINGLE_CROSS, 4'b0011}};
      bins same_line_single_cross_sr = {{SAME_LINE_SINGLE_CROSS, 4'b0001}};
      bins same_line_single_cross_rs = {{SAME_LINE_SINGLE_CROSS, 4'b0010}};
      bins same_line_single_cross_rr = {{SAME_LINE_SINGLE_CROSS, 4'b0000}};
      bins same_line_cross_single_ss = {{SAME_LINE_CROSS_SINGLE, 4'b0011}};
      bins same_line_cross_single_sr = {{SAME_LINE_CROSS_SINGLE, 4'b0001}};
      bins same_line_cross_single_rs = {{SAME_LINE_CROSS_SINGLE, 4'b0010}};
      bins same_line_cross_single_rr = {{SAME_LINE_CROSS_SINGLE, 4'b0000}};
      bins same_line_cross_cross_ss = {{SAME_LINE_CROSS_CROSS, 4'b0011}};
      bins same_line_cross_cross_sr = {{SAME_LINE_CROSS_CROSS, 4'b0001}};
      bins same_line_cross_cross_rs = {{SAME_LINE_CROSS_CROSS, 4'b0010}};
      bins same_line_cross_cross_rr = {{SAME_LINE_CROSS_CROSS, 4'b0000}};
      bins first_tail_shared_ss = {{FIRST_TAIL_SHARED, 4'b0011}};
      bins first_tail_shared_sr = {{FIRST_TAIL_SHARED, 4'b0001}};
      bins first_tail_shared_rs = {{FIRST_TAIL_SHARED, 4'b0010}};
      bins first_tail_shared_rr = {{FIRST_TAIL_SHARED, 4'b0000}};
      bins second_tail_shared_ss = {{SECOND_TAIL_SHARED, 4'b0011}};
      bins second_tail_shared_sr = {{SECOND_TAIL_SHARED, 4'b0001}};
      bins second_tail_shared_rs = {{SECOND_TAIL_SHARED, 4'b0010}};
      bins second_tail_shared_rr = {{SECOND_TAIL_SHARED, 4'b0000}};
      bins adjacent_lines_ss = {{ADJACENT_LINES, 4'b0011}};
      bins adjacent_lines_sr = {{ADJACENT_LINES, 4'b0001}};
      bins adjacent_lines_rs = {{ADJACENT_LINES, 4'b0010}};
      bins adjacent_lines_rr = {{ADJACENT_LINES, 4'b0000}};
      bins odd_distance_ss = {{ODD_DISTANCE, 4'b0011}};
      bins odd_distance_sr = {{ODD_DISTANCE, 4'b0001}};
      bins odd_distance_rs = {{ODD_DISTANCE, 4'b0010}};
      bins odd_distance_rr = {{ODD_DISTANCE, 4'b0000}};
      bins same_meta_bank_ss = {{SAME_META_BANK, 4'b0011}};
      bins same_meta_bank_sr = {{SAME_META_BANK, 4'b0001}};
      bins same_meta_bank_rs = {{SAME_META_BANK, 4'b0010}};
      bins same_meta_bank_rr = {{SAME_META_BANK, 4'b0000}};
      bins both_cross_first_tail_shared_sss = {{BOTH_CROSS_FIRST_TAIL_SHARED, 4'b0111}};
      bins both_cross_first_tail_shared_ssr = {{BOTH_CROSS_FIRST_TAIL_SHARED, 4'b0011}};
      bins both_cross_first_tail_shared_srs = {{BOTH_CROSS_FIRST_TAIL_SHARED, 4'b0101}};
      bins both_cross_first_tail_shared_rss = {{BOTH_CROSS_FIRST_TAIL_SHARED, 4'b0110}};
      bins both_cross_first_tail_shared_rsr = {{BOTH_CROSS_FIRST_TAIL_SHARED, 4'b0010}};
      bins both_cross_second_tail_shared_sss = {{BOTH_CROSS_SECOND_TAIL_SHARED, 4'b0111}};
      bins both_cross_second_tail_shared_ssr = {{BOTH_CROSS_SECOND_TAIL_SHARED, 4'b0011}};
      bins both_cross_second_tail_shared_srs = {{BOTH_CROSS_SECOND_TAIL_SHARED, 4'b0101}};
      bins both_cross_second_tail_shared_rss = {{BOTH_CROSS_SECOND_TAIL_SHARED, 4'b0110}};
      bins both_cross_second_tail_shared_rsr = {{BOTH_CROSS_SECOND_TAIL_SHARED, 4'b0010}};
      bins separate_single_cross_sss = {{SEPARATE_SINGLE_CROSS, 4'b0111}};
      bins separate_single_cross_ssr = {{SEPARATE_SINGLE_CROSS, 4'b0011}};
      bins separate_single_cross_srs = {{SEPARATE_SINGLE_CROSS, 4'b0101}};
      bins separate_single_cross_srr = {{SEPARATE_SINGLE_CROSS, 4'b0001}};
      bins separate_single_cross_rss = {{SEPARATE_SINGLE_CROSS, 4'b0110}};
      bins separate_single_cross_rsr = {{SEPARATE_SINGLE_CROSS, 4'b0010}};
      bins separate_single_cross_rrs = {{SEPARATE_SINGLE_CROSS, 4'b0100}};
      bins separate_single_cross_rrr = {{SEPARATE_SINGLE_CROSS, 4'b0000}};
      bins separate_cross_single_sss = {{SEPARATE_CROSS_SINGLE, 4'b0111}};
      bins separate_cross_single_ssr = {{SEPARATE_CROSS_SINGLE, 4'b0011}};
      bins separate_cross_single_srs = {{SEPARATE_CROSS_SINGLE, 4'b0101}};
      bins separate_cross_single_srr = {{SEPARATE_CROSS_SINGLE, 4'b0001}};
      bins separate_cross_single_rss = {{SEPARATE_CROSS_SINGLE, 4'b0110}};
      bins separate_cross_single_rsr = {{SEPARATE_CROSS_SINGLE, 4'b0010}};
      bins separate_cross_single_rrs = {{SEPARATE_CROSS_SINGLE, 4'b0100}};
      bins separate_cross_single_rrr = {{SEPARATE_CROSS_SINGLE, 4'b0000}};
      bins separate_cross_cross_ssss = {{SEPARATE_CROSS_CROSS, 4'b1111}};
      bins separate_cross_cross_sssr = {{SEPARATE_CROSS_CROSS, 4'b0111}};
      bins separate_cross_cross_ssrs = {{SEPARATE_CROSS_CROSS, 4'b1011}};
      bins separate_cross_cross_ssrr = {{SEPARATE_CROSS_CROSS, 4'b0011}};
      bins separate_cross_cross_srss = {{SEPARATE_CROSS_CROSS, 4'b1101}};
      bins separate_cross_cross_srrs = {{SEPARATE_CROSS_CROSS, 4'b1001}};
      bins separate_cross_cross_rsss = {{SEPARATE_CROSS_CROSS, 4'b1110}};
      bins separate_cross_cross_rssr = {{SEPARATE_CROSS_CROSS, 4'b0110}};
      bins separate_cross_cross_rrss = {{SEPARATE_CROSS_CROSS, 4'b1100}};
    }
    single_sources_cp: coverpoint {s2_sample.layout, s2_sample.hits} iff (matched_delivery && !s2_sample.dual) {
      bins single_line_s = {{SINGLE_LINE, 4'b0001}};
      bins single_line_r = {{SINGLE_LINE, 4'b0000}};
      bins single_cross_line_ss = {{SINGLE_CROSS_LINE, 4'b0011}};
      bins single_cross_line_sr = {{SINGLE_CROSS_LINE, 4'b0001}};
      bins single_cross_line_rs = {{SINGLE_CROSS_LINE, 4'b0010}};
      bins single_cross_line_rr = {{SINGLE_CROSS_LINE, 4'b0000}};
    }
    duration_cp: coverpoint s2_sample.held iff (matched_delivery) {
      bins two_cycles = {2};
      bins three_cycles = {3};
      bins four_or_more_cycles = {[4:255]};
    }
    single_duration_cross: cross single_sources_cp, duration_cp;
    dual_duration_cross: cross dual_sources_cp, duration_cp;
  endgroup
  icache_mainpipe_ifu_backpressure_cg ifu_backpressure = new;
endmodule
