module frontend_icache_prefetchpipe_funcov (
  input logic clock, reset,
  input logic [56:0] incoming_owner,
  input logic itlb_valid, translation_pulse,
  input logic [49:0] itlb_vaddr,
  input logic [35:0] translated_tag,
  input logic flush, s1_flush, fencei,
  input logic accept, s1_fire, s2_accept, s2_complete, s2_valid, enabled,
  input logic [1:0] candidate_cross_line,
  input logic [3:0] layout,
  input logic [1:0] software,
  input logic [49:0] start0, start1,
  input logic [1:0] pbmt,
  input logic [2:0] s2_exception,
  input logic s2_mmio,
  input logic double_line,
  input logic [3:0] waymask0, waymask1,
  input logic meta_query, metadata_valid, translation_ready, protection_clean,
  input logic [1:0][7:0] queried_set, lookup_set,
  input logic queried_double,
  input logic [41:0] line0, line1, miss_block,
  input logic [7:0] set0, set1, miss_set,
  input logic way_write, way_write_two, way_write_matches, miss_fire,
  input logic way_queue_ready, way_queue_read, way_queue_flush,
  input logic [18:0] way_queue_position,
  input logic refill, same_page, different_meta_banks,
  input logic tlb_wait, tlb_retry, meta_retry, meta_ready,
  input logic [56:0] lookup_owner,
  input logic [35:0] lookup_tag,
  input logic [1:0][3:0] original_way, metadata_way,
  input logic [1:0][31:0] metadata_rvc,
  input logic [1:0] metadata_code,
  input logic [49:0] refill_key,
  input logic [3:0] refill_way,
  input logic [31:0] refill_rvc,
  input logic refill_corrupt, refill_denied,
  input logic [3:0] error_beats,
  input logic refill_from_prefetch,
  input logic s2_cold_unsent_first, s2_single_line
);
  typedef enum logic [4:0] {
    INVALID_LAYOUT, HARDWARE_SINGLE, HARDWARE_CROSS, HARDWARE_SAME_LINE,
    HARDWARE_SAME_LINE_SINGLE_CROSS, HARDWARE_SAME_LINE_CROSS_SINGLE,
    HARDWARE_SAME_LINE_CROSS_CROSS, HARDWARE_FIRST_OVERLAP, HARDWARE_SECOND_OVERLAP,
    HARDWARE_ADJACENT, HARDWARE_NONADJACENT, SOFTWARE_SINGLE, SOFTWARE_SAME_LINE,
    SOFTWARE_ADJACENT, SOFTWARE_NONADJACENT, MIXED_SAME_LINE, MIXED_SAME_LINE_CROSS,
    MIXED_FIRST_OVERLAP, MIXED_ADJACENT, MIXED_NONADJACENT
  } prefetch_layout_t;
  localparam logic [3:0] SINGLE = 4'b0000, SAME_LINE = 4'b0001,
    OVERLAP_FIRST = 4'b0010, OVERLAP_SECOND = 4'b0100, INTERLEAVE = 4'b1000;
  logic [1:0] cross_line_q;
  logic first_s2_cycle;
  always_ff @(posedge clock)
    first_s2_cycle <= !reset && !flush && !fencei && s2_accept;
  logic way_written, wrote_two, wrote_matching, refill_during_lookup;
  logic translated_retry, meta_blocked, meta_reissued;
  logic metadata_observed, query_matches;
  logic [1:0][7:0] last_query_set;
  logic last_query_double;
  logic [1:0] first_hits;
  logic [1:0] remaining_miss, submitted;
  logic unexpected_miss, recurring_refill;
  logic completed_lookup, completed_write_ok;
  logic [3:0] completed_layout;
  logic [1:0] completed_cross_line, completed_software;
  logic [2:0] completed_pattern;
  logic completed_adjacent;
  prefetch_layout_t scenario_layout, lookup_layout;
  logic [1:0] scenario_hits;
  logic [1:0][4:0] completed_start_offset;
  logic [1:0] completed_start_parity;
  wire [44:0] first_line = start0[49:5];
  wire [44:0] second_line = start1[49:5];
  wire adjacent = first_line + 45'd1 == second_line || second_line + 45'd1 == first_line;

  always_comb begin
    lookup_layout = INVALID_LAYOUT;
    if (layout == SINGLE)
      lookup_layout = software[0]
        ? (double_line ? INVALID_LAYOUT : SOFTWARE_SINGLE)
        : (double_line ? HARDWARE_CROSS : HARDWARE_SINGLE);
    else if (same_page) begin
      case (layout)
        SAME_LINE: if (first_line == second_line) begin
          case (software)
            2'b00: case (cross_line_q)
              2'b00: lookup_layout = HARDWARE_SAME_LINE;
              2'b01: lookup_layout = HARDWARE_SAME_LINE_CROSS_SINGLE;
              2'b10: lookup_layout = HARDWARE_SAME_LINE_SINGLE_CROSS;
              2'b11: lookup_layout = HARDWARE_SAME_LINE_CROSS_CROSS;
            endcase
            2'b10: lookup_layout = cross_line_q[0] ? MIXED_SAME_LINE_CROSS : MIXED_SAME_LINE;
            2'b11: if (cross_line_q == 0) lookup_layout = SOFTWARE_SAME_LINE;
            default: ;
          endcase
        end
        OVERLAP_FIRST: if (cross_line_q == 2'b01 && first_line + 45'd1 == second_line) begin
          if (software == 2'b00) lookup_layout = HARDWARE_FIRST_OVERLAP;
          if (software == 2'b10) lookup_layout = MIXED_FIRST_OVERLAP;
        end
        OVERLAP_SECOND: if (software == 2'b00 && cross_line_q == 2'b10 &&
                            second_line + 45'd1 == first_line && double_line &&
                            lookup_set == {start0[12:5], start1[12:5]})
          lookup_layout = HARDWARE_SECOND_OVERLAP;
        INTERLEAVE: if (cross_line_q == 0 && different_meta_banks &&
                       first_line != second_line) begin
          case (software)
            2'b00: lookup_layout = adjacent ? HARDWARE_ADJACENT : HARDWARE_NONADJACENT;
            2'b10: lookup_layout = adjacent ? MIXED_ADJACENT : MIXED_NONADJACENT;
            2'b11: lookup_layout = adjacent ? SOFTWARE_ADJACENT : SOFTWARE_NONADJACENT;
            default: ;
          endcase
        end
        default: ;
      endcase
    end
  end
  wire software_only = software[0] && (layout == 0 || software[1]);
  wire write_ok = software_only
    ? !(way_written || way_write)
    : (way_written != way_write) && (way_write ? way_write_matches : wrote_matching) &&
      (way_write ? way_write_two : wrote_two) == (layout != 0 && !software[1]);
  wire [1:0] initial_hits = {double_line && (|waymask1), |waymask0};
  wire valid_lookup_snapshot = metadata_valid && translation_ready && protection_clean &&
    $onehot0(waymask0) && (!double_line || $onehot0(waymask1));
  wire lookup_matches_request = query_matches && (metadata_observed || valid_lookup_snapshot) &&
    (!metadata_observed || initial_hits == first_hits) &&
    (lookup_layout != HARDWARE_SECOND_OVERLAP ||
      (last_query_double && last_query_set == {start0[12:5], start1[12:5]}));

  logic s1_started_disabled, s2_single_software, s2_hardware_only;
  always_ff @(posedge clock) begin
    if (reset || s1_flush || fencei)
      s1_started_disabled <= 1'b0;
    else if (accept)
      s1_started_disabled <= !enabled;
    else if (enabled || s1_fire)
      s1_started_disabled <= 1'b0;
    if (reset || flush || fencei) begin
      s2_single_software <= 1'b0;
      s2_hardware_only <= 1'b0;
    end else if (s2_accept) begin
      s2_single_software <= lookup_layout == SOFTWARE_SINGLE;
      s2_hardware_only <= !software[0] && (layout == SINGLE || !software[1]);
    end
  end
  wire disabled_single_query = !reset && !s1_flush && !fencei && s1_fire &&
    s1_started_disabled && !enabled && !s2_valid && !s2_accept && write_ok &&
    pbmt == 0 && translation_ready && protection_clean && lookup_matches_request &&
    !refill_during_lookup && !refill && !miss_fire && layout == SINGLE && !double_line;

  wire [1:0] fired_lines = {
    miss_fire && completed_pattern[2] && miss_block == line1 && miss_set == set1,
    miss_fire && miss_block == line0 && miss_set == set0
  };
  wire invalid_submission = miss_fire &&
    (!$onehot(fired_lines) || |(fired_lines & (~remaining_miss | submitted)));
  wire clean_complete = !reset && !flush && !fencei && s2_complete && completed_lookup && completed_write_ok &&
    s2_exception == 0 && !s2_mmio && !unexpected_miss && !invalid_submission &&
    !recurring_refill && !refill && (submitted | fired_lines) == remaining_miss;

  // Retain the S1 result across WayLookup backpressure and the S2 miss handshake.
  always_ff @(posedge clock) begin
    if (reset || s1_flush) begin
      cross_line_q <= '0;
      way_written <= 1'b0;
      wrote_two <= 1'b0;
      wrote_matching <= 1'b0;
      refill_during_lookup <= 1'b0;
      translated_retry <= 1'b0;
      meta_blocked <= 1'b0;
      meta_reissued <= 1'b0;
      metadata_observed <= 1'b0;
      query_matches <= 1'b0;
    end else begin
      if (s1_fire || accept) begin
        way_written <= 1'b0;
        refill_during_lookup <= 1'b0;
        translated_retry <= 1'b0;
        meta_blocked <= 1'b0;
        meta_reissued <= 1'b0;
        metadata_observed <= 1'b0;
      end else begin
        if (way_write) begin
          way_written <= 1'b1;
          wrote_two <= way_write_two;
          wrote_matching <= way_write_matches && !way_written;
        end
        refill_during_lookup <= refill_during_lookup || refill || fencei;
        translated_retry <= translated_retry || (tlb_wait && tlb_retry);
        meta_blocked <= meta_blocked || (meta_retry && !meta_ready);
        meta_reissued <= meta_reissued || (meta_retry && meta_ready);
        if (valid_lookup_snapshot && !metadata_observed) begin
          metadata_observed <= 1'b1;
          first_hits <= initial_hits;
        end
      end
      if (accept) begin
        cross_line_q <= candidate_cross_line;
        // S0 addresses are retained in S1 on the same handshake.
        query_matches <= meta_query;
      end else if (meta_query && meta_retry) begin
        query_matches <= queried_double == double_line && queried_set[0] == lookup_set[0] &&
          (!double_line || queried_set[1] == lookup_set[1]);
      end
      if (meta_query && (accept || meta_retry)) begin
        last_query_set <= queried_set;
        last_query_double <= queried_double;
      end
    end

    if (reset || flush || fencei) begin
      completed_lookup <= 1'b0;
      completed_write_ok <= 1'b0;
      completed_layout <= '0;
      completed_cross_line <= '0;
      completed_software <= '0;
      completed_pattern <= '0;
      completed_adjacent <= 1'b0;
      completed_start_offset <= '0;
      completed_start_parity <= '0;
      scenario_layout <= INVALID_LAYOUT;
      scenario_hits <= '0;
      remaining_miss <= '0;
      submitted <= '0;
      unexpected_miss <= 1'b0;
      recurring_refill <= 1'b0;
    end else if (s2_accept) begin
      completed_lookup <= pbmt == 0 && protection_clean && !refill_during_lookup && !refill &&
        lookup_matches_request;
      completed_write_ok <= write_ok;
      completed_layout <= layout;
      completed_cross_line <= cross_line_q;
      completed_software <= software;
      completed_pattern <= {double_line, initial_hits};
      completed_adjacent <= adjacent;
      completed_start_offset <= {start1[4:0], start0[4:0]};
      completed_start_parity <= {start1[5], start0[5]};
      scenario_layout <= lookup_layout;
      scenario_hits <= layout == INTERLEAVE && second_line < first_line
        ? {initial_hits[0], initial_hits[1]} : initial_hits;
      remaining_miss <= {double_line, 1'b1} & ~initial_hits;
      submitted <= '0;
      unexpected_miss <= 1'b0;
      recurring_refill <= 1'b0;
    end else if (s2_complete) begin
      completed_lookup <= 1'b0;
    end else if (completed_lookup) begin
      submitted <= submitted | fired_lines;
      unexpected_miss <= unexpected_miss || invalid_submission;
      recurring_refill <= recurring_refill || refill;
    end
  end

  wire hardware_complete = clean_complete && !completed_software[0] &&
    (completed_layout == 0 || !completed_software[1]);
  wire overlap2_complete = hardware_complete && scenario_layout == HARDWARE_SECOND_OVERLAP;
  wire software_complete = clean_complete && completed_software[0] &&
    (completed_layout == 0 || completed_software[1]);
  wire mixed_complete = clean_complete && completed_layout != 0 &&
    completed_software[0] != completed_software[1];

  logic quiet_queue_s1, quiet_queue_s2;
  logic [18:0] s1_queue_position, s2_queue_position;
  wire queue_idle = way_queue_ready && !way_queue_read && !way_write && !way_queue_flush;
  // WAY-044 excludes unrelated queue activity throughout the software query.
  always_ff @(posedge clock) begin
    if (reset || s1_flush || fencei) begin
      quiet_queue_s1 <= 1'b0;
    end else if (accept) begin
      quiet_queue_s1 <= queue_idle;
      s1_queue_position <= way_queue_position;
    end else if (s1_fire || !queue_idle || way_queue_position != s1_queue_position) begin
      quiet_queue_s1 <= 1'b0;
    end

    if (reset || flush || fencei) begin
      quiet_queue_s2 <= 1'b0;
    end else if (s2_accept) begin
      quiet_queue_s2 <= software_only && quiet_queue_s1 && queue_idle &&
        way_queue_position == s1_queue_position;
      s2_queue_position <= s1_queue_position;
    end else if (s2_complete || !queue_idle || way_queue_position != s2_queue_position) begin
      quiet_queue_s2 <= 1'b0;
    end
  end
  wire software_preserves_queue = software_complete && quiet_queue_s2 && queue_idle &&
    way_queue_position == s2_queue_position;

  logic [1:0] update_pending, replaced_pending;
  logic [56:0] updated_owner;
  logic [3:0] updated_way;
  logic [31:0] updated_rvc;
  wire lookup_update = !reset && !s1_flush && !fencei && translation_ready &&
    metadata_valid && protection_clean && refill && !refill_corrupt && !refill_denied &&
    !way_write;
  logic [1:0] matched_update, replaced_update;
  logic [1:0] checked_fill, checked_replacement;
  always_comb begin
    for (int line = 0; line < 2; line++) begin
      matched_update[line] = lookup_update && (line == 0 || double_line) &&
        refill_key[7:0] == lookup_set[line] && refill_key[49:14] == lookup_tag &&
        original_way[line] == 0 && $onehot(refill_way);
      replaced_update[line] = lookup_update && (line == 0 || double_line) &&
        refill_key[7:0] == lookup_set[line] && refill_key[49:14] != lookup_tag &&
        original_way[line] == refill_way && $onehot(refill_way);
      checked_fill[line] = !reset && !s1_flush && !refill && lookup_owner == updated_owner &&
        update_pending[line] && metadata_way[line] == updated_way && metadata_rvc[line] == updated_rvc &&
        metadata_code[line] == (^{lookup_tag, updated_rvc});
      checked_replacement[line] = !reset && !s1_flush && !refill && lookup_owner == updated_owner &&
        replaced_pending[line] && metadata_way[line] == 0;
    end
  end
  logic matching_error_pending;
  logic [4:0] matching_error_kind;
  wire same_pending_miss = s2_valid && s2_cold_unsent_first && enabled && s2_single_line &&
    refill_key == {line0, set0};
  wire checked_error_retry = !reset && !flush && !fencei && miss_fire &&
    miss_block == line0 && miss_set == set0 &&
    (matching_error_pending || (refill && refill_corrupt && same_pending_miss));
  always_ff @(posedge clock) begin
    if (reset || s1_flush || fencei || s1_fire || accept) begin
      update_pending <= '0;
      replaced_pending <= '0;
    end else if (refill) begin
      update_pending <= matched_update;
      replaced_pending <= replaced_update;
      updated_owner <= lookup_owner;
      updated_way <= refill_way;
      updated_rvc <= refill_rvc;
    end
    if (reset || flush || fencei || s2_complete || s2_accept || checked_error_retry)
      matching_error_pending <= 1'b0;
    else if (refill && same_pending_miss) begin
      matching_error_pending <= refill_corrupt;
      matching_error_kind <= {error_beats, refill_from_prefetch};
    end
  end

  // S1 retry ownership starts at the FTQ handshake. A later translation
  // cannot legitimize a stale Meta response from the first lookup.
  logic [56:0] admission, previous_disabled;
  logic retry_ok, retry_sent, retry_return, disabled_wait, disabled_clear, retry_done;
  logic [1:0] disabled_class;
  logic [49:0] disabled_target;
  logic [35:0] final_tag;
  logic [1:0][7:0] held_sets;
  logic held_double;
  logic retry_blocked;
  wire retry_identity = admission == lookup_owner && start0 == admission[49:0];
  wire replay_snapshot = retry_identity && retry_return && lookup_tag == final_tag &&
    lookup_matches_request && write_ok && way_write && way_write_matches && !way_written;
  wire no_disabled_effect = !enabled && !s2_valid && !s2_accept &&
    !(miss_fire && {miss_block,miss_set} == disabled_target);
  wire next_query_ok = disabled_wait && !reset && !flush && !s1_flush && !fencei &&
    disabled_clear && no_disabled_effect && s1_fire && write_ok && retry_identity &&
    lookup_owner != previous_disabled && translation_ready && lookup_matches_request;
  always_ff @(posedge clock) begin
    if (reset || flush || s1_flush || fencei) begin
      disabled_wait <= 0;
      retry_ok <= 0;
      retry_done <= 0;
    end else begin
      retry_done <= retry_ok && s1_fire && translated_retry && retry_sent &&
        (meta_reissued || (meta_retry && meta_ready)) && replay_snapshot;
      if (retry_ok) begin
        if (!retry_identity || (tlb_retry && (!itlb_valid || itlb_vaddr != admission[49:0])) ||
            (tlb_wait && (way_write || s2_accept || miss_fire)) ||
            (meta_retry && (queried_set[0] != admission[12:5] ||
              (meta_blocked && (queried_set != held_sets || queried_double != held_double)))) ||
            (way_write && (!s1_fire || !replay_snapshot))) retry_ok <= 0;
        if (tlb_retry && itlb_valid && itlb_vaddr == admission[49:0]) retry_sent <= 1;
        if (translation_pulse && retry_sent) begin
          retry_return <= 1;
          final_tag <= translated_tag;
        end
        if (meta_retry && !meta_blocked) begin
          held_sets <= queried_set;
          held_double <= queried_double;
        end
      end
      if (s1_fire) retry_ok <= 0;
      if (accept) begin
        admission <= incoming_owner;
        retry_ok <= 1;
        retry_sent <= 0;
        retry_return <= 0;
      end
      if (disabled_wait && (!no_disabled_effect || s1_fire || (way_write && software_only)))
        disabled_wait <= 0;
      if (disabled_single_query && software_only && retry_identity && !way_write && !way_written) begin
        disabled_wait <= 1;
        disabled_clear <= !miss_fire;
        previous_disabled <= lookup_owner;
        disabled_target <= {lookup_tag,start0[10:5],start0[12:5]};
        disabled_class <= {software_only, |waymask0};
      end
      if (disabled_wait && !no_disabled_effect) disabled_clear <= 0;
      if (s1_fire) retry_blocked <= meta_blocked;
    end
  end

  covergroup icache_prefetch_refill_update_cg @(posedge clock);
    option.per_instance = 1;
    s1_refill_changes_metadata_cp: coverpoint {checked_replacement, checked_fill}
      iff (way_write && write_ok) {
      bins filled_first = {4'b0001};
      bins filled_second = {4'b0010};
      bins replaced_first = {4'b0100};
      bins replaced_second = {4'b1000};
    }
    error_preserves_miss_cp: coverpoint (matching_error_pending ? matching_error_kind :
      {error_beats, refill_from_prefetch}) iff (checked_error_retry) {
      bins first_beat_corrupt[] = {5'b10000, 5'b10001};
      bins last_beat_corrupt[] = {5'b00100, 5'b00101};
      bins both_beats_corrupt[] = {5'b10100, 5'b10101};
      bins both_beats_denied[] = {5'b11110, 5'b11111};
    }
  endgroup
  icache_prefetch_refill_update_cg refill_update = new;

  covergroup icache_prefetch_hardware_flow_cg @(posedge clock);
    option.per_instance = 1;
    scenario_cp: coverpoint {scenario_layout, scenario_hits} iff (clean_complete) {
      bins hardware_single_h = {{HARDWARE_SINGLE, 2'b01}};
      bins hardware_single_m = {{HARDWARE_SINGLE, 2'b00}};
      bins hardware_cross_hh = {{HARDWARE_CROSS, 2'b11}};
      bins hardware_cross_hm = {{HARDWARE_CROSS, 2'b01}};
      bins hardware_cross_mh = {{HARDWARE_CROSS, 2'b10}};
      bins hardware_cross_mm = {{HARDWARE_CROSS, 2'b00}};
      bins hardware_same_line_h = {{HARDWARE_SAME_LINE, 2'b01}};
      bins hardware_same_line_m = {{HARDWARE_SAME_LINE, 2'b00}};
      bins hardware_same_line_single_cross_hh = {{HARDWARE_SAME_LINE_SINGLE_CROSS, 2'b11}};
      bins hardware_same_line_single_cross_hm = {{HARDWARE_SAME_LINE_SINGLE_CROSS, 2'b01}};
      bins hardware_same_line_single_cross_mh = {{HARDWARE_SAME_LINE_SINGLE_CROSS, 2'b10}};
      bins hardware_same_line_single_cross_mm = {{HARDWARE_SAME_LINE_SINGLE_CROSS, 2'b00}};
      bins hardware_same_line_cross_single_hh = {{HARDWARE_SAME_LINE_CROSS_SINGLE, 2'b11}};
      bins hardware_same_line_cross_single_hm = {{HARDWARE_SAME_LINE_CROSS_SINGLE, 2'b01}};
      bins hardware_same_line_cross_single_mh = {{HARDWARE_SAME_LINE_CROSS_SINGLE, 2'b10}};
      bins hardware_same_line_cross_single_mm = {{HARDWARE_SAME_LINE_CROSS_SINGLE, 2'b00}};
      bins hardware_same_line_cross_cross_hh = {{HARDWARE_SAME_LINE_CROSS_CROSS, 2'b11}};
      bins hardware_same_line_cross_cross_hm = {{HARDWARE_SAME_LINE_CROSS_CROSS, 2'b01}};
      bins hardware_same_line_cross_cross_mh = {{HARDWARE_SAME_LINE_CROSS_CROSS, 2'b10}};
      bins hardware_same_line_cross_cross_mm = {{HARDWARE_SAME_LINE_CROSS_CROSS, 2'b00}};
      bins hardware_first_overlap_hh = {{HARDWARE_FIRST_OVERLAP, 2'b11}};
      bins hardware_first_overlap_hm = {{HARDWARE_FIRST_OVERLAP, 2'b01}};
      bins hardware_first_overlap_mh = {{HARDWARE_FIRST_OVERLAP, 2'b10}};
      bins hardware_first_overlap_mm = {{HARDWARE_FIRST_OVERLAP, 2'b00}};
      bins hardware_second_overlap_hh = {{HARDWARE_SECOND_OVERLAP, 2'b11}};
      bins hardware_second_overlap_hm = {{HARDWARE_SECOND_OVERLAP, 2'b01}};
      bins hardware_second_overlap_mh = {{HARDWARE_SECOND_OVERLAP, 2'b10}};
      bins hardware_second_overlap_mm = {{HARDWARE_SECOND_OVERLAP, 2'b00}};
      bins hardware_adjacent_hh = {{HARDWARE_ADJACENT, 2'b11}};
      bins hardware_adjacent_hm = {{HARDWARE_ADJACENT, 2'b01}};
      bins hardware_adjacent_mh = {{HARDWARE_ADJACENT, 2'b10}};
      bins hardware_adjacent_mm = {{HARDWARE_ADJACENT, 2'b00}};
      bins hardware_nonadjacent_hh = {{HARDWARE_NONADJACENT, 2'b11}};
      bins hardware_nonadjacent_hm = {{HARDWARE_NONADJACENT, 2'b01}};
      bins hardware_nonadjacent_mh = {{HARDWARE_NONADJACENT, 2'b10}};
      bins hardware_nonadjacent_mm = {{HARDWARE_NONADJACENT, 2'b00}};
    }
    start_set_cp: coverpoint completed_start_parity[0] iff (hardware_complete);
    scenario_set_cross: cross scenario_cp, start_set_cp;
    single_line_cp: coverpoint completed_pattern[0]
      iff (hardware_complete && completed_layout == 0 && !completed_pattern[2]) {
      bins miss = {0};
      bins hit = {1};
    }
    cross_line_cp: coverpoint completed_pattern[1:0]
      iff (hardware_complete && completed_layout == 0 && completed_pattern[2]) {
      bins both_miss = {2'b00};
      bins first_hit = {2'b01};
      bins second_hit = {2'b10};
      bins both_hit = {2'b11};
    }
    dual_layout_cp: coverpoint {completed_layout, completed_cross_line}
      iff (hardware_complete && completed_layout != 0) {
      bins same_line[] = {[6'b000100:6'b000111]};
      bins first_overlap = {6'b001001};
      bins second_overlap = {6'b010010};
      bins interleave = {6'b100000};
    }
    interleave_distance_cp: coverpoint completed_adjacent
      iff (hardware_complete && completed_layout == 4'b1000) {
      bins nonadjacent = {0};
      bins adjacent = {1};
    }
  endgroup

  covergroup icache_prefetch_software_flow_cg @(posedge clock);
    option.per_instance = 1;
    scenario_cp: coverpoint {scenario_layout, scenario_hits} iff (clean_complete) {
      bins software_single_h = {{SOFTWARE_SINGLE, 2'b01}};
      bins software_single_m = {{SOFTWARE_SINGLE, 2'b00}};
      bins software_same_line_h = {{SOFTWARE_SAME_LINE, 2'b01}};
      bins software_same_line_m = {{SOFTWARE_SAME_LINE, 2'b00}};
      bins software_adjacent_hh = {{SOFTWARE_ADJACENT, 2'b11}};
      bins software_adjacent_hm = {{SOFTWARE_ADJACENT, 2'b01}};
      bins software_adjacent_mh = {{SOFTWARE_ADJACENT, 2'b10}};
      bins software_adjacent_mm = {{SOFTWARE_ADJACENT, 2'b00}};
      bins software_nonadjacent_hh = {{SOFTWARE_NONADJACENT, 2'b11}};
      bins software_nonadjacent_hm = {{SOFTWARE_NONADJACENT, 2'b01}};
      bins software_nonadjacent_mh = {{SOFTWARE_NONADJACENT, 2'b10}};
      bins software_nonadjacent_mm = {{SOFTWARE_NONADJACENT, 2'b00}};
    }
    no_waylookup_enqueue_cp: coverpoint scenario_layout iff (software_preserves_queue) {
      bins single_request = {SOFTWARE_SINGLE};
      bins same_line_pair = {SOFTWARE_SAME_LINE};
      bins adjacent_pair = {SOFTWARE_ADJACENT};
      bins nonadjacent_pair = {SOFTWARE_NONADJACENT};
    }
    first_target_cp: coverpoint {completed_start_parity[0], completed_start_offset[0]}
      iff (software_complete) {
      bins target[] = {[0:63]};
    }
    scenario_first_target_cross: cross scenario_cp, first_target_cp;
    second_target_cp: coverpoint {completed_start_parity[1], completed_start_offset[1]}
      iff (software_complete && completed_layout != SINGLE) {
      bins target[] = {[0:63]};
    }
    request_layout_cp: coverpoint {completed_layout, completed_adjacent}
      iff (software_complete) {
      wildcard bins single = {5'b0000?};
      wildcard bins shared_line = {5'b0001?};
      bins adjacent = {5'b10001};
      bins nonadjacent = {5'b10000};
    }
    hit_pattern_cp: coverpoint completed_pattern iff (software_complete) {
      bins single[] = {[3'b000:3'b001]};
      bins double_line[] = {[3'b100:3'b111]};
    }
  endgroup

  covergroup icache_prefetch_mixed_flow_cg @(posedge clock);
    option.per_instance = 1;
    scenario_cp: coverpoint {scenario_layout, scenario_hits} iff (clean_complete) {
      bins mixed_same_line_h = {{MIXED_SAME_LINE, 2'b01}};
      bins mixed_same_line_m = {{MIXED_SAME_LINE, 2'b00}};
      bins mixed_same_line_cross_hh = {{MIXED_SAME_LINE_CROSS, 2'b11}};
      bins mixed_same_line_cross_hm = {{MIXED_SAME_LINE_CROSS, 2'b01}};
      bins mixed_same_line_cross_mh = {{MIXED_SAME_LINE_CROSS, 2'b10}};
      bins mixed_same_line_cross_mm = {{MIXED_SAME_LINE_CROSS, 2'b00}};
      bins mixed_first_overlap_hh = {{MIXED_FIRST_OVERLAP, 2'b11}};
      bins mixed_first_overlap_hm = {{MIXED_FIRST_OVERLAP, 2'b01}};
      bins mixed_first_overlap_mh = {{MIXED_FIRST_OVERLAP, 2'b10}};
      bins mixed_first_overlap_mm = {{MIXED_FIRST_OVERLAP, 2'b00}};
      bins mixed_adjacent_hh = {{MIXED_ADJACENT, 2'b11}};
      bins mixed_adjacent_hm = {{MIXED_ADJACENT, 2'b01}};
      bins mixed_adjacent_mh = {{MIXED_ADJACENT, 2'b10}};
      bins mixed_adjacent_mm = {{MIXED_ADJACENT, 2'b00}};
      bins mixed_nonadjacent_hh = {{MIXED_NONADJACENT, 2'b11}};
      bins mixed_nonadjacent_hm = {{MIXED_NONADJACENT, 2'b01}};
      bins mixed_nonadjacent_mh = {{MIXED_NONADJACENT, 2'b10}};
      bins mixed_nonadjacent_mm = {{MIXED_NONADJACENT, 2'b00}};
    }
    software_target_cp: coverpoint {completed_start_parity[1], completed_start_offset[1]}
      iff (mixed_complete) {
      bins target[] = {[0:63]};
    }
    scenario_software_target_cross: cross scenario_cp, software_target_cp;
    request_layout_cp: coverpoint {completed_layout, completed_cross_line, completed_adjacent}
      iff (mixed_complete) {
      wildcard bins both_in_one_line = {7'b000100?};
      wildcard bins hardware_crosses_same_line = {7'b000101?};
      wildcard bins first_overlap = {7'b001001?};
      bins adjacent = {7'b1000001};
      bins nonadjacent = {7'b1000000};
    }
    hit_pattern_cp: coverpoint completed_pattern iff (mixed_complete) {
      bins single[] = {[3'b000:3'b001]};
      bins double_line[] = {[3'b100:3'b111]};
    }
  endgroup

  covergroup icache_prefetch_bank_params_cg @(posedge clock);
    option.per_instance = 1;
    ordered_starts_cp: coverpoint {completed_start_offset[0][4:2], completed_start_offset[1][4:2]}
      iff (clean_complete && !flush && completed_layout != SINGLE && scenario_layout != INVALID_LAYOUT) {
      bins pair[] = {[0:63]};
    }
  endgroup

  covergroup icache_prefetch_enable_cg @(posedge clock);
    option.per_instance = 1;
    disabled_query_cp: coverpoint {software_only, double_line, initial_hits}
      iff (!reset && s1_fire && !enabled && !s2_accept && write_ok && pbmt == 0) {
      wildcard bins hardware_single = {4'b000?};
      wildcard bins hardware_double = {4'b01??};
      wildcard bins software_single = {4'b100?};
      wildcard bins software_double = {4'b11??};
    }
    disabled_single_query_cp: coverpoint (next_query_ok ? disabled_class : {software_only, |waymask0})
      iff (next_query_ok || (disabled_single_query && !software_only)) {
      bins ftq_miss = {2'b00};
      bins ftq_hit = {2'b01};
      bins software_miss = {2'b10};
      bins software_hit = {2'b11};
    }
    goes_disabled_cp: coverpoint miss_fire iff (!reset && !enabled && s2_complete) {
      bins drains_without_new_send = {0};
      bins sends_pending = {1};
    }
    refill_while_disabled_cp: coverpoint refill iff (!reset && !enabled) {
      bins observed = {1};
    }
  endgroup

  covergroup icache_prefetch_translation_wait_cg @(posedge clock);
    option.per_instance = 1;
    completes_reissued_query_cp: coverpoint retry_blocked
      iff (!reset && retry_done && !flush && !s1_flush && !fencei) {
      bins unblocked = {0};
      bins previously_blocked = {1};
    }
  endgroup

  icache_prefetch_hardware_flow_cg hardware_flow = new;
  icache_prefetch_software_flow_cg software_flow = new;
  icache_prefetch_mixed_flow_cg mixed_flow = new;
  icache_prefetch_enable_cg prefetch_enable = new;
  icache_prefetch_translation_wait_cg translation_wait = new;
  icache_prefetch_bank_params_cg bank_params = new;
endmodule

// The ICache prefetch interface carries the start address and the cross-line
// bit. Take the hardware end position from the corresponding FTQ entry on
// the same handshake and retain it through completion of that batch.
module frontend_icache_prefetch_range_funcov (
  input logic clock, reset, fencei, s1_flush, flush,
  input logic accept, advance, complete,
  input logic overlap2_complete,
  input logic [1:0] completed_hits,
  input logic [1:0] hardware_slot, ftq_matches, cross_line,
  input logic [1:0][49:0] start_pc,
  input logic [1:0][4:0] end_position
);
  logic [1:0] s1_valid, s2_valid;
  logic [1:0][6:0] s1_range, s2_range;
  logic [1:0][44:0] s1_start_line, s2_start_line;
  logic [1:0][1:0][7:0] s1_banks, s2_banks;
  wire [44:0] first_line = s2_start_line[0];
  wire [44:0] second_line = s2_start_line[1];
  wire bank_overlap =
    (first_line == second_line && |(s2_banks[0][0] & s2_banks[1][0])) ||
    (first_line + 45'd1 == second_line && |(s2_banks[0][1] & s2_banks[1][0])) ||
    (second_line + 45'd1 == first_line && |(s2_banks[0][0] & s2_banks[1][1])) ||
    (first_line == second_line && |(s2_banks[0][1] & s2_banks[1][1]));
  wire overlap2_range_sample = !reset && !fencei && !flush && complete && overlap2_complete &&
    (&s2_valid) && second_line + 45'd1 == first_line &&
    s2_banks[0][1] == 0 && s2_banks[1][1] != 0;
  wire [2:0] r0_start = s2_range[0][5:3], r0_end = s2_range[0][2:0];
  wire [1:0] r1_start_in_upper_half = s2_range[1][4:3], r1_end_in_lower_half = s2_range[1][1:0];
  // Number the 36 legal R0 intervals in start/end order, followed by the 16
  // R1 intervals and the two parities of the starting set of R1.
  wire [31:0] r0_interval = (int'(r0_start) * (17 - int'(r0_start))) / 2 +
    int'(r0_end) - int'(r0_start);
  wire [10:0] overlap2_range = 11'(int'(second_line[0]) * 576 + int'(r0_interval) * 16 +
    int'(r1_start_in_upper_half) * 4 + int'(r1_end_in_lower_half));

  always_ff @(posedge clock) begin
    if (reset || fencei || s1_flush)
      s1_valid <= '0;
    else if (accept) begin
      for (int slot = 0; slot < 2; slot++) begin
        automatic logic [5:0] end_offset = {1'b0, end_position[slot]} +
          (start_pc[slot][4] ? 6'd16 : 6'd0);
        s1_valid[slot] <= hardware_slot[slot] && ftq_matches[slot] &&
          end_position[slot] >= {1'b0, start_pc[slot][3:0]} &&
          end_offset[5] == cross_line[slot] &&
          (!cross_line[slot] || start_pc[slot][10:5] != 6'h3f);
        s1_range[slot] <= {start_pc[slot][5:2], end_offset[4:2]};
        s1_start_line[slot] <= start_pc[slot][49:5];
        for (int bank = 0; bank < 8; bank++) begin
          s1_banks[slot][0][bank] <= bank >= int'(start_pc[slot][4:2]) &&
            (end_offset[5] || bank <= int'(end_offset[4:2]));
          s1_banks[slot][1][bank] <= end_offset[5] && bank <= int'(end_offset[4:2]);
        end
      end
    end else if (advance)
      s1_valid <= '0;

    if (reset || fencei || flush)
      s2_valid <= '0;
    else if (advance && !s1_flush) begin
      s2_valid <= s1_valid;
      s2_range <= s1_range;
      s2_start_line <= s1_start_line;
      s2_banks <= s1_banks;
    end else if (complete)
      s2_valid <= '0;
  end

  covergroup icache_prefetch_ftq_range_cg @(posedge clock);
    option.per_instance = 1;
    first_hardware_range_cp: coverpoint s2_range[0] iff (complete && s2_valid[0]) {
      bins even_single[] = {[0:7], [9:15], [18:23], [27:31], [36:39], [45:47], [54:55], 63};
      bins odd_single[] = {[64:71], [73:79], [82:87], [91:95], [100:103], [109:111], [118:119], 127};
      bins even_cross[] = {[32:35], [40:43], [48:51], [56:59]};
      bins odd_cross[] = {[96:99], [104:107], [112:115], [120:123]};
    }
    second_hardware_range_cp: coverpoint s2_range[1] iff (complete && (&s2_valid)) {
      bins even_single[] = {[0:7], [9:15], [18:23], [27:31], [36:39], [45:47], [54:55], 63};
      bins odd_single[] = {[64:71], [73:79], [82:87], [91:95], [100:103], [109:111], [118:119], 127};
      bins even_cross[] = {[32:35], [40:43], [48:51], [56:59]};
      bins odd_cross[] = {[96:99], [104:107], [112:115], [120:123]};
    }
    ordered_starts_cp: coverpoint {s2_range[0][5:3], s2_range[1][5:3]}
      iff (complete && (&s2_valid)) {
      bins pair[] = {[0:63]};
    }
    pair_relation_cp: coverpoint {s2_range[0][6] == s2_range[1][6], bank_overlap}
      iff (complete && (&s2_valid)) {
      bins relation[] = {[0:3]};
    }
    overlap2_shared_bank_cp: coverpoint {completed_hits, bank_overlap} iff (overlap2_range_sample) {
      bins hh_disjoint = {3'b110};
      bins hh_overlap = {3'b111};
      bins hm_disjoint = {3'b010};
      bins hm_overlap = {3'b011};
      bins mh_disjoint = {3'b100};
      bins mh_overlap = {3'b101};
      bins mm_disjoint = {3'b000};
      bins mm_overlap = {3'b001};
    }
    overlap2_hh_range_cp: coverpoint overlap2_range iff (overlap2_range_sample && completed_hits == 2'b11) {
      bins even_address_parameters[] = {[0:575]};
      bins odd_address_parameters[] = {[576:1151]};
    }
    overlap2_hm_range_cp: coverpoint overlap2_range iff (overlap2_range_sample && completed_hits == 2'b01) {
      bins even_address_parameters[] = {[0:575]};
      bins odd_address_parameters[] = {[576:1151]};
    }
    overlap2_mh_range_cp: coverpoint overlap2_range iff (overlap2_range_sample && completed_hits == 2'b10) {
      bins even_address_parameters[] = {[0:575]};
      bins odd_address_parameters[] = {[576:1151]};
    }
    overlap2_mm_range_cp: coverpoint overlap2_range iff (overlap2_range_sample && completed_hits == 2'b00) {
      bins even_address_parameters[] = {[0:575]};
      bins odd_address_parameters[] = {[576:1151]};
    }
  endgroup
  icache_prefetch_ftq_range_cg ftq_range = new;
endmodule
