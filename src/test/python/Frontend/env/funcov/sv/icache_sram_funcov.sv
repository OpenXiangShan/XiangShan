module frontend_icache_sram_funcov (
  input logic clock, reset,
  input logic meta_valid, meta_ready, meta_double,
  input logic [7:0] meta_set0, meta_set1,
  input logic [3:0] prefetch_layout,
  input logic prefetch_accept,
  input logic data_valid, data_ready, data_dual,
  input logic [3:0][7:0] data_sets, data_banks,
  input logic data_candidate_two, main_accept, main_matches_refill, prefetch_matches_refill,
  input logic [3:0][7:0] candidate_banks,
  input logic [3:0][3:0] candidate_ways,
  input logic [3:0][7:0] candidate_sets,
  input logic [255:0][3:0] resident_ways,
  input logic final_grant_clean, redirect,
  input logic [56:0] meta_request_id, meta_lookup_id, data_request_id, data_delivery_id,
  input logic meta_retry, meta_translated, meta_lookup_checked, data_delivery_checked,
  input logic prefetch_flush, final_grant, final_grant_live,
  input logic [7:0] meta_lookup_set,
  input logic [3:0] meta_lookup_ways,
  input logic [35:0] meta_read_tag, data_read_tag, refill_tag,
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
  wire first_crosses = |data_banks[1];
  wire second_crosses = |data_banks[3];
  wire share_first = data_sets[0] == data_sets[2];
  wire first_tail_shared = first_crosses && data_sets[1] == data_sets[2];
  wire second_tail_shared = second_crosses && data_sets[0] == data_sets[3];
  wire candidate_conflict = ((|(candidate_banks[0] & candidate_banks[2])) &&
    candidate_ways[0] == candidate_ways[2] && candidate_sets[0] != candidate_sets[2]) ||
    ((|(candidate_banks[0] & candidate_banks[3])) &&
    candidate_ways[0] == candidate_ways[3] && candidate_sets[0] != candidate_sets[3]) ||
    ((|(candidate_banks[1] & candidate_banks[2])) &&
    candidate_ways[1] == candidate_ways[2] && candidate_sets[1] != candidate_sets[2]) ||
    ((|(candidate_banks[1] & candidate_banks[3])) &&
    candidate_ways[1] == candidate_ways[3] && candidate_sets[1] != candidate_sets[3]);
  wire victim_was_valid = |(resident_ways[refill_set] & refill_way);
  logic check_global_clear;
  logic [1:0] clear_layout;
  logic [8:0] resident_sets;
  logic [10:0] valid_ways;
  always_comb begin
    resident_sets = '0;
    valid_ways = '0;
    for (int index = 0; index < 256; index++) begin
      resident_sets += 9'(|resident_ways[index]);
      valid_ways += 11'($countones(resident_ways[index]));
    end
  end
  always_ff @(posedge clock) begin
    if (reset) begin
      check_global_clear <= 1'b0;
    end else begin
      check_global_clear <= fencei && !refill && resident_sets != 0;
      if (fencei)
        clear_layout <= resident_sets > 1 ? 2'd3 : valid_ways > 1 ? 2'd2 : 2'd1;
    end
  end

  // The S0 request has not been translated. Use a previous checked query of
  // the same virtual line, then confirm its physical tag again at completion.
  logic [255:0] warmed_meta;
  logic [43:0] warmed_meta_line [256];
  logic [35:0] warmed_meta_tag [256];
  logic [3:0] warmed_meta_way [256];
  logic fence_seen, prior_final_grant, prior_clean_live_grant;
  typedef enum logic [1:0] {META_FENCE_IDLE, META_FENCE_CLEAR,
    META_FENCE_ACCEPT, META_FENCE_LOOKUP} meta_fence_state_t;
  meta_fence_state_t meta_fence_state;
  logic fence_meta_refill;
  logic [56:0] fence_meta_owner;
  logic [7:0] fence_meta_set;
  logic [35:0] fence_meta_tag;
  wire fence_meta_candidate = fencei && !fence_seen && !redirect && !prefetch_flush &&
    meta_valid && !meta_ready && !meta_retry && !meta_double && prefetch_layout == 0 &&
    !data_valid && write_blocked && !final_grant && warmed_meta[meta_set0] &&
    warmed_meta_line[meta_set0] == meta_request_id[49:6] &&
    (resident_ways[meta_set0] & warmed_meta_way[meta_set0]) != 0;
  wire fence_meta_no_refill = !prior_final_grant && !refill;
  // fence.i masks the normal response valid. Use the prior clean live final
  // D handshake to identify the write candidate before the fence gate.
  wire clean_refill_at_fence = fencei && !fence_seen && !redirect && !prefetch_flush &&
    prior_clean_live_grant && !final_grant && !refill && write_blocked &&
    meta_write_ready && data_write_ready;
  wire fence_meta_other_refill = clean_refill_at_fence && refill_set != meta_set0;
  logic check_fence_refill_no_reader;
  wire fence_refill_no_reader_completed = check_fence_refill_no_reader &&
    !reset && !redirect && !prefetch_flush && resident_sets == 0 && !refill && write_blocked;
  wire fence_meta_same_request = meta_valid && !meta_retry && !meta_double &&
    meta_request_id == fence_meta_owner && meta_set0 == fence_meta_set;
  wire fence_meta_accept = fence_meta_same_request && meta_ready && prefetch_accept;
  wire fence_meta_recovery_context = !reset && !redirect && !prefetch_flush &&
    !refill && !final_grant && write_blocked;
  wire fence_meta_completed = meta_fence_state == META_FENCE_LOOKUP &&
    fence_meta_recovery_context && !fencei && meta_lookup_checked &&
    meta_lookup_id == fence_meta_owner && meta_lookup_set == fence_meta_set &&
    meta_read_tag == fence_meta_tag && meta_lookup_ways == 0 &&
    !(meta_valid && meta_request_id == fence_meta_owner);

  always_ff @(posedge clock) begin
    check_fence_refill_no_reader <= !reset && clean_refill_at_fence && !meta_valid && !data_valid;
    if (reset) begin
      fence_seen <= 1'b0;
      prior_final_grant <= 1'b0;
      prior_clean_live_grant <= 1'b0;
    end else begin
      fence_seen <= fencei;
      prior_final_grant <= final_grant;
      prior_clean_live_grant <= final_grant_clean && final_grant_live;
    end
    if (reset || fencei) begin
      warmed_meta <= '0;
    end else begin
      if (meta_lookup_checked && $onehot(meta_lookup_ways)) begin
        warmed_meta[meta_lookup_set] <= 1'b1;
        warmed_meta_line[meta_lookup_set] <= meta_lookup_id[49:6];
        warmed_meta_tag[meta_lookup_set] <= meta_read_tag;
        warmed_meta_way[meta_lookup_set] <= meta_lookup_ways;
      end
      if (meta_write_valid && meta_write_ready)
        warmed_meta[meta_write_set] <= 1'b0;
    end

    if (reset || redirect || prefetch_flush) begin
      meta_fence_state <= META_FENCE_IDLE;
    end else if (fencei && !fence_seen) begin
      meta_fence_state <= META_FENCE_IDLE;
      if (fence_meta_candidate && (fence_meta_no_refill || fence_meta_other_refill)) begin
        fence_meta_owner <= meta_request_id;
        fence_meta_set <= meta_set0;
        fence_meta_tag <= warmed_meta_tag[meta_set0];
        fence_meta_refill <= fence_meta_other_refill;
        meta_fence_state <= META_FENCE_CLEAR;
      end
    end else if (!fence_meta_recovery_context) begin
      meta_fence_state <= META_FENCE_IDLE;
    end else begin
      case (meta_fence_state)
        META_FENCE_CLEAR, META_FENCE_ACCEPT: begin
          if ((meta_fence_state == META_FENCE_CLEAR && resident_sets != 0) ||
              !fence_meta_same_request || (meta_ready && !fence_meta_accept))
            meta_fence_state <= META_FENCE_IDLE;
          else if (fence_meta_accept && !fencei)
            meta_fence_state <= META_FENCE_LOOKUP;
          else
            meta_fence_state <= META_FENCE_ACCEPT;
        end
        META_FENCE_LOOKUP: begin
          if (fencei || (meta_valid && meta_request_id == fence_meta_owner) ||
              meta_lookup_checked)
            meta_fence_state <= META_FENCE_IDLE;
        end
        default: meta_fence_state <= META_FENCE_IDLE;
      endcase
    end
  end

  // The SRAM arbiter uses set and bank. A response match also requires
  // the physical tag. A first S0 Meta read does not yet know that tag.
  wire meta_set_matches = meta_set0 == refill_set || (meta_double && meta_set1 == refill_set);
  wire data_set_matches = (|data_banks[0] && data_sets[0] == refill_set) ||
    (|data_banks[1] && data_sets[1] == refill_set) ||
    (data_dual && (((|data_banks[2]) && data_sets[2] == refill_set) ||
      ((|data_banks[3]) && data_sets[3] == refill_set)));
  wire known_meta_match = meta_set_matches && meta_retry && meta_translated &&
    meta_read_tag == refill_tag;
  wire known_meta_mismatch = !meta_set_matches ||
    (meta_retry && meta_translated && meta_read_tag != refill_tag);
  wire data_key_matches = data_set_matches && data_read_tag == refill_tag;
  wire clean_other_write = !reset && !fencei && !redirect && refill && !corrupt && matched_write;
  wire meta_waits_on_write = clean_other_write && meta_valid && !data_valid &&
    !meta_ready && known_meta_mismatch;
  wire data_waits_on_write = clean_other_write && data_valid && !meta_valid &&
    !data_ready && !data_key_matches;
  logic pending_meta, pending_data, meta_read_recovered, data_read_recovered;
  logic retry_meta_hit_case, retry_data_hit_case;
  logic [56:0] waiting_meta_id, waiting_data_id;
  logic [15:0] waiting_meta_sets;
  always_ff @(posedge clock) begin
    if (reset || redirect || fencei) begin
      pending_meta <= 1'b0;
      pending_data <= 1'b0;
      meta_read_recovered <= 1'b0;
      data_read_recovered <= 1'b0;
    end else begin
      if (meta_waits_on_write) begin
        pending_meta <= 1'b1;
        retry_meta_hit_case <= !meta_double && !meta_retry && !meta_set_matches;
        waiting_meta_id <= meta_request_id;
        waiting_meta_sets <= {meta_set0, meta_set1};
      end else if (pending_meta && meta_valid && meta_ready) begin
        pending_meta <= 1'b0;
        meta_read_recovered <= meta_request_id == waiting_meta_id &&
          {meta_set0, meta_set1} == waiting_meta_sets;
      end else if (pending_meta && (!meta_valid || meta_request_id != waiting_meta_id)) begin
        pending_meta <= 1'b0;
      end
      if (meta_lookup_checked || prefetch_accept)
        meta_read_recovered <= pending_meta && meta_valid && meta_ready &&
          meta_request_id == waiting_meta_id && {meta_set0, meta_set1} == waiting_meta_sets;

      if (data_waits_on_write) begin
        pending_data <= 1'b1;
        retry_data_hit_case <= !data_dual && !first_crosses &&
          candidate_ways[0] != 0 && !data_set_matches;
        waiting_data_id <= data_request_id;
      end else if (pending_data && main_accept && data_valid && data_ready) begin
        pending_data <= 1'b0;
        data_read_recovered <= data_request_id == waiting_data_id;
      end else if (pending_data && (!data_valid || data_request_id != waiting_data_id)) begin
        pending_data <= 1'b0;
      end
      if (data_delivery_checked)
        data_read_recovered <= pending_data && main_accept && data_valid && data_ready &&
          data_request_id == waiting_data_id;
    end
  end

  covergroup icache_sram_meta_read_cg @(posedge clock);
    option.per_instance = 1;
    source_layout_cp: coverpoint {prefetch_layout, meta_double}
      iff (!reset && prefetch_accept && meta_valid && meta_ready) {
      bins single_line = {5'b00000};
      bins single_cross = {5'b00001};
      wildcard bins same_line = {5'b0001?};
      bins first_overlap = {5'b00101};
      bins second_overlap = {5'b01001};
      bins interleave = {5'b10001};
    }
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
    dual_address_layout_cp: coverpoint {second_crosses, first_crosses, share_first,
      first_tail_shared, second_tail_shared}
      iff (!reset && main_accept && data_valid && data_ready && data_dual) {
      bins same_single_single = {5'b00100};
      bins same_cross_single = {5'b01100};
      bins same_single_cross = {5'b10100};
      bins same_cross_cross = {5'b11100};
      bins overlap_cross_single = {5'b01010};
      bins overlap_single_cross = {5'b10001};
      bins both_cross_first_tail_shared = {5'b11010};
      bins both_cross_second_tail_shared = {5'b11001};
      bins separate_cross_single = {5'b01000};
      bins separate_single_cross = {5'b10000};
      bins separate_cross_cross = {5'b11000};
    }
    dual_distinct_single_cp: coverpoint (data_sets[0][0] == data_sets[2][0])
      iff (!reset && main_accept && data_valid && data_ready && data_dual &&
           !share_first && !first_crosses && !second_crosses) {
      bins interleaved = {0};
      bins same_meta_bank = {1};
    }
    bank_result_cp: coverpoint {candidate_conflict, data_dual}
      iff (!reset && main_accept && data_valid && data_ready && data_candidate_two) {
      bins no_conflict_both_accepted = {2'b01};
      bins conflict_second_filtered = {2'b10};
    }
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
    global_valid_clear_cp: coverpoint clear_layout
      iff (!reset && check_global_clear && resident_sets == 0) {
      bins single_set_single_way = {1};
      bins single_set_multiple_ways = {2};
      bins multiple_sets = {3};
    }
    refill_destination_cp: coverpoint {prefetch_matches_refill, main_matches_refill, victim_was_valid}
      iff (!reset && refill && !corrupt && !fencei && matched_write) {
      wildcard bins main_inflight = {3'b01?};
      wildcard bins prefetch_inflight = {3'b10?};
      wildcard bins both_inflight = {3'b11?};
      bins replaces_valid_way_without_inflight_read = {3'b001};
    }
    corrupt_inflight_match_cp: coverpoint {prefetch_matches_refill, main_matches_refill}
      iff (!reset && refill && corrupt && !fencei && !meta_write_valid && !data_write_valid) {
      wildcard bins main_target = {2'b?1};
      wildcard bins prefetch_target = {2'b1?};
    }
    meta_read_recovers_after_write_cp: coverpoint retry_meta_hit_case
      iff (!reset && !redirect && !fencei && meta_read_recovered && meta_lookup_checked &&
        meta_lookup_id == waiting_meta_id) {
      bins general_read_recovers = {0};
      bins single_first_query_recovers = {1};
    }
    data_read_recovers_after_write_cp: coverpoint retry_data_hit_case
      iff (!reset && !redirect && !fencei && data_read_recovered && data_delivery_checked &&
        data_delivery_id == waiting_data_id) {
      bins general_read_recovers = {0};
      bins single_sram_hit_recovers = {1};
    }
    corrupt_read_keys_cp: coverpoint {meta_valid && known_meta_match,
      meta_valid && known_meta_mismatch, data_valid && data_key_matches,
      data_valid && !data_key_matches}
      iff (!reset && !fencei && !redirect && refill && corrupt && write_blocked) {
      wildcard bins meta_same_line = {4'b1???};
      wildcard bins meta_different_line = {4'b?1??};
      wildcard bins data_same_line = {4'b??1?};
      wildcard bins data_different_line = {4'b???1};
    }
    error_with_read_cp: coverpoint {fencei, prefetch_matches_refill, main_matches_refill,
      meta_valid, data_valid}
      iff (!reset && refill && corrupt && write_blocked) {
      wildcard bins meta_match = {5'b01?1?};
      wildcard bins meta_unrelated = {5'b00?1?};
      wildcard bins data_match = {5'b0?1?1};
      wildcard bins data_unrelated = {5'b0?0?1};
      wildcard bins matching_inflight_at_fence = {5'b11???, 5'b101??};
      wildcard bins unrelated_inflight_at_fence = {5'b1001?, 5'b10001};
    }
    fence_read_race_cp: coverpoint {refill, meta_valid, data_valid, meta_ready, data_ready}
      iff (!reset && fencei && !corrupt && write_blocked) {
      wildcard bins refill_no_reader = {5'b100??};
      wildcard bins refill_meta_blocked = {5'b1100?};
      wildcard bins refill_with_data_read = {5'b101??};
      wildcard bins no_refill_meta_blocked = {5'b0100?};
      wildcard bins no_refill_with_data_read = {5'b001??};
    }
    fence_meta_read_recovery_cp: coverpoint fence_meta_refill iff (fence_meta_completed) {
      bins without_refill = {0};
      bins with_unrelated_refill = {1};
    }
    fence_refill_no_reader_cp: coverpoint fence_refill_no_reader_completed {
      bins valid_bits_cleared_without_writeback = {1};
    }
    last_grant_fencei_cp: coverpoint final_grant_clean
      iff (!reset && fencei && !refill && !meta_valid && !data_valid) {
      bins same_cycle = {1};
    }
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

module frontend_icache_sram_residency (
  input logic [127:0][3:0] even_sets, odd_sets,
  output wire [255:0][3:0] valid_sets
);
  for (genvar set_index = 0; set_index < 128; set_index++) begin : interleave
    assign valid_sets[2 * set_index] = even_sets[set_index];
    assign valid_sets[2 * set_index + 1] = odd_sets[set_index];
  end
endmodule
