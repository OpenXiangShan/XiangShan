module frontend_icache_mainpipe_funcov (
  input logic clock, reset,
  input logic accept, flush, data_read,
  input logic second_candidate, second_metadata, second_accepted,
  input logic bank_conflict, blocked_by_attribute, blocked_by_exception,
  input logic [1:0] cross_line,
  input logic [3:0][7:0] sets,
  input logic [3:0][3:0] ways,
  input logic [3:0] clean_refill,
  input logic out_valid, out_ready, out_second, out_cacheable,
  input logic [56:0] request0, request1, delivery0, delivery1,
  input logic [511:0] data0, data1,
  input logic [5:0] size0, size1,
  input logic [95:0] delivery_ranges
);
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

  logic observed, dual, degraded;
  logic [1:0] saved_cross_line;
  logic [2:0] line_count, hit_count;
  logic [3:0] missing_lines, refilled;
  logic [56:0] first_identity, second_identity;
  logic [7:0] held_cycles;
  logic stable_during_hold;
  logic [511:0] held_data0, held_data1;
  logic [5:0] held_size0, held_size1;
  logic [95:0] held_ranges;
  wire correctly_owned = delivery0 == first_identity && out_second == dual &&
    (!dual || delivery1 == second_identity);
  wire clean_delivery = !reset && !flush && observed && out_valid && out_ready &&
    out_cacheable && correctly_owned &&
    ((refilled | clean_refill) & missing_lines) == missing_lines;
  wire held_payload_matches = correctly_owned && data0 == held_data0 && size0 == held_size0 &&
    delivery_ranges == held_ranges && (!dual || (data1 == held_data1 && size1 == held_size1));

  always_ff @(posedge clock) begin
    if (reset || flush) begin
      observed <= 1'b0;
      held_cycles <= '0;
      stable_during_hold <= 1'b0;
    end else if (accept) begin
      observed <= data_read && consistent_ways;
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
      held_cycles <= '0;
    end else if (observed) begin
      refilled <= refilled | clean_refill;
      if (out_valid && !out_ready) begin
        if (held_cycles != '1)
          held_cycles <= held_cycles + 1'b1;
        if (held_cycles == 0) begin
          held_data0 <= data0;
          held_data1 <= data1;
          held_size0 <= size0;
          held_size1 <= size1;
          held_ranges <= delivery_ranges;
          stable_during_hold <= correctly_owned;
        end else begin
          stable_during_hold <= stable_during_hold && held_payload_matches;
        end
      end else if (held_cycles != 0) begin
        stable_during_hold <= 1'b0;
      end
    end
  end

  covergroup icache_mainpipe_single_flow_cg @(posedge clock);
    option.per_instance = 1;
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
  endgroup

  covergroup icache_mainpipe_dual_degrade_cg @(posedge clock);
    option.per_instance = 1;
    reason_cp: coverpoint {second_metadata, bank_conflict, blocked_by_attribute, blocked_by_exception}
      iff (!reset && accept && data_read && second_candidate && !second_accepted) {
      wildcard bins missing_second_metadata = {4'b0???};
      bins data_bank_conflict = {4'b1100};
      bins memory_attribute = {4'b1010};
      bins exception_state = {4'b1001};
      bins attribute_and_exception = {4'b1011};
    }
  endgroup

  covergroup icache_mainpipe_ifu_backpressure_cg @(posedge clock);
    option.per_instance = 1;
    stable_delivery_cp: coverpoint {dual, saved_cross_line[0], |missing_lines}
      iff (clean_delivery && held_cycles > 1 && stable_during_hold && held_payload_matches) {
      bins single_line[] = {3'b000, 3'b001};
      bins single_cross_line[] = {3'b010, 3'b011};
      bins dual_sram[] = {3'b100, 3'b110};
      bins dual_with_refill[] = {3'b101, 3'b111};
    }
  endgroup

  icache_mainpipe_single_flow_cg single_flow = new;
  icache_mainpipe_dual_flow_cg dual_flow = new;
  icache_mainpipe_dual_degrade_cg dual_degrade = new;
  icache_mainpipe_ifu_backpressure_cg ifu_backpressure = new;
endmodule
