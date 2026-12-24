module frontend_icache_sram_funcov (
  input logic clock, reset,
  input logic meta_valid, meta_ready, meta_double,
  input logic [7:0] meta_set0, meta_set1,
  input logic data_valid, data_ready, data_dual,
  input logic [3:0][7:0] data_sets, data_banks,
  input logic refill, corrupt, fencei,
  input logic [7:0] refill_set, meta_write_set, data_write_set,
  input logic [3:0] refill_way, meta_write_way, data_write_way,
  input logic meta_write_valid, meta_write_ready, data_write_valid, data_write_ready
);
  wire read_matches_refill = (meta_valid &&
    (meta_set0 == refill_set || (meta_double && meta_set1 == refill_set))) ||
    (data_valid && ((|data_banks[0] && data_sets[0] == refill_set) ||
                    (|data_banks[1] && data_sets[1] == refill_set) ||
                    (data_dual && |data_banks[2] && data_sets[2] == refill_set) ||
                    (data_dual && |data_banks[3] && data_sets[3] == refill_set)));
  wire matched_write = meta_write_valid && meta_write_ready &&
    data_write_valid && data_write_ready && $onehot(refill_way) &&
    meta_write_set == refill_set && data_write_set == refill_set &&
    meta_write_way == refill_way && data_write_way == refill_way;
  wire write_blocked = !meta_write_valid && !data_write_valid;

  covergroup icache_sram_meta_read_cg @(posedge clock);
    option.per_instance = 1;
    query_cp: coverpoint {meta_double, meta_set0[0]}
      iff (!reset && meta_valid && meta_ready &&
           (!meta_double || meta_set0[0] != meta_set1[0])) {
      bins single_even = {2'b00};
      bins single_odd = {2'b01};
      bins double_even_first = {2'b10};
      bins double_odd_first = {2'b11};
    }
  endgroup

  covergroup icache_sram_data_read_cg @(posedge clock);
    option.per_instance = 1;
    selected_line_slots_cp: coverpoint {data_dual, |data_banks[3], |data_banks[1]}
      iff (!reset && data_valid && data_ready && |data_banks[0] &&
           (data_dual ? |data_banks[2] : !(|data_banks[3]))) {
      bins single_single = {3'b000};
      bins single_cross = {3'b001};
      bins dual_single_single = {3'b100};
      bins dual_cross_single = {3'b101};
      bins dual_single_cross = {3'b110};
      bins dual_cross_cross = {3'b111};
    }
  endgroup

  covergroup icache_sram_refill_arbitration_cg @(posedge clock);
    option.per_instance = 1;
    clean_refill_cp: coverpoint {meta_valid, data_valid, read_matches_refill}
      iff (!reset && refill && !corrupt && !fencei && matched_write) {
      bins no_read = {3'b000};
      bins data_read[] = {3'b010, 3'b011};
      bins meta_read[] = {3'b100, 3'b101};
      bins both_reads[] = {3'b110, 3'b111};
    }
    refill_write_suppressed_cp: coverpoint {corrupt, fencei, read_matches_refill}
      iff (!reset && refill && write_blocked) {
      bins corrupt_only[] = {3'b100, 3'b101};
      bins fencei_only[] = {3'b010, 3'b011};
      bins corrupt_with_fencei[] = {3'b110, 3'b111};
    }
  endgroup

  icache_sram_meta_read_cg meta_read = new;
  icache_sram_data_read_cg data_read = new;
  icache_sram_refill_arbitration_cg refill_arbitration = new;
endmodule
