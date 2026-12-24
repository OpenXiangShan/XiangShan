module frontend_icache_prefetchpipe_funcov (
  input logic clock, reset,
  input logic flush, s1_flush,
  input logic accept, s1_fire, s2_accept, s2_complete, enabled,
  input logic [1:0] candidate_cross_line,
  input logic [3:0] layout,
  input logic [1:0] software,
  input logic [49:0] start0, start1,
  input logic [1:0] pbmt,
  input logic [2:0] s2_exception,
  input logic s2_mmio,
  input logic double_line,
  input logic [3:0] waymask0, waymask1,
  input logic [41:0] line0, line1, miss_block,
  input logic [7:0] set0, set1, miss_set,
  input logic way_write, way_write_two, way_write_matches, miss_fire,
  input logic refill,
  input logic tlb_wait, tlb_retry, meta_retry, meta_ready
);
  logic [1:0] cross_line_q;
  logic way_written, wrote_two, wrote_matching, refill_during_lookup;
  logic translated_retry, meta_blocked, meta_reissued;
  logic [1:0] remaining_miss, submitted;
  logic unexpected_miss, recurring_refill;
  logic completed_lookup, completed_write_ok;
  logic [3:0] completed_layout;
  logic [1:0] completed_cross_line, completed_software;
  logic [2:0] completed_pattern;
  logic completed_adjacent;
  wire software_only = software[0] && (layout == 0 || software[1]);
  wire write_ok = software_only
    ? !(way_written || way_write)
    : (way_written != way_write) && (way_write ? way_write_matches : wrote_matching) &&
      (way_write ? way_write_two : wrote_two) == (layout != 0 && !software[1]);
  wire [1:0] initial_hits = {double_line && (|waymask1), |waymask0};
  wire [1:0] fired_lines = {
    miss_fire && completed_pattern[2] && miss_block == line1 && miss_set == set1,
    miss_fire && miss_block == line0 && miss_set == set0
  };
  wire invalid_submission = miss_fire &&
    (!$onehot(fired_lines) || |(fired_lines & (~remaining_miss | submitted)));
  wire clean_complete = !reset && s2_complete && completed_lookup && completed_write_ok &&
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
    end else begin
      if (s1_fire || accept) begin
        way_written <= 1'b0;
        refill_during_lookup <= 1'b0;
        translated_retry <= 1'b0;
        meta_blocked <= 1'b0;
        meta_reissued <= 1'b0;
      end else begin
        if (way_write) begin
          way_written <= 1'b1;
          wrote_two <= way_write_two;
          wrote_matching <= way_write_matches && !way_written;
        end
        refill_during_lookup <= refill_during_lookup || refill;
        translated_retry <= translated_retry || (tlb_wait && tlb_retry);
        meta_blocked <= meta_blocked || (meta_retry && !meta_ready);
        meta_reissued <= meta_reissued || (meta_retry && meta_ready);
      end
      if (accept)
        cross_line_q <= candidate_cross_line;
    end

    if (reset || flush) begin
      completed_lookup <= 1'b0;
      completed_write_ok <= 1'b0;
      completed_layout <= '0;
      completed_cross_line <= '0;
      completed_software <= '0;
      completed_pattern <= '0;
      completed_adjacent <= 1'b0;
      remaining_miss <= '0;
      submitted <= '0;
      unexpected_miss <= 1'b0;
      recurring_refill <= 1'b0;
    end else if (s2_accept) begin
      completed_lookup <= pbmt == 0 && !refill_during_lookup && !refill &&
        $onehot0(waymask0) && (!double_line || $onehot0(waymask1));
      completed_write_ok <= write_ok;
      completed_layout <= layout;
      completed_cross_line <= cross_line_q;
      completed_software <= software;
      completed_pattern <= {double_line, initial_hits};
      completed_adjacent <= start0[49:5] + 45'd1 == start1[49:5] ||
        start1[49:5] + 45'd1 == start0[49:5];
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
  wire software_complete = clean_complete && completed_software[0] &&
    (completed_layout == 0 || completed_software[1]);
  wire mixed_complete = clean_complete && completed_layout != 0 &&
    completed_software[0] != completed_software[1];

  covergroup icache_prefetch_hardware_flow_cg @(posedge clock);
    option.per_instance = 1;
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

  covergroup icache_prefetch_enable_cg @(posedge clock);
    option.per_instance = 1;
    disabled_query_cp: coverpoint {software_only, double_line, initial_hits}
      iff (!reset && s1_fire && !enabled && !s2_accept && write_ok && pbmt == 0) {
      wildcard bins hardware_single = {4'b000?};
      wildcard bins hardware_double = {4'b01??};
      wildcard bins software_single = {4'b100?};
      wildcard bins software_double = {4'b11??};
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
    completes_reissued_query_cp: coverpoint meta_blocked
      iff (!reset && s1_fire && translated_retry &&
           (meta_reissued || (meta_retry && meta_ready)) && write_ok) {
      bins unblocked = {0};
      bins previously_blocked = {1};
    }
  endgroup

  icache_prefetch_hardware_flow_cg hardware_flow = new;
  icache_prefetch_software_flow_cg software_flow = new;
  icache_prefetch_mixed_flow_cg mixed_flow = new;
  icache_prefetch_enable_cg prefetch_enable = new;
  icache_prefetch_translation_wait_cg translation_wait = new;
endmodule
