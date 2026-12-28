module frontend_icache_sram_funcov #(
  parameter int NUM_MSHRS = 14,
  parameter int FETCH_MSHRS = 4,
  parameter int SOURCE_WIDTH = 4
) (
  input logic clock, reset,
  input logic [SOURCE_WIDTH-1:0] response_source,
  input logic [41:0] response_block,
  input logic data_response_fire, data_error, corrupt_response_ok,
  input logic response_denied,
  input logic [3:0] main_s1_lines, main_refill_bypass, main_refill_bypass_q,
  input logic [3:0][7:0] main_s1_sets,
  input logic [35:0] main_s1_tag,
  input logic [1:0][2:0] main_bus_exception,
  input logic [1:0][3:0][68:0] meta_response,
  input logic [1:0][3:0] meta_response_valid,
  input logic [3:0][7:0] lookup_sets, expected_banks,
  input logic [3:0][3:0] hit_vectors, actual_ways,
  input logic [3:0][31:0] lookup_maps,
  input logic [3:0] lookup_codes, lookup_active,
  input logic [31:0] refill_map,
  input logic [56:0] second_meta_request_id, second_request_id, second_delivery_id, data_s1_owner,
  input logic ranges_legal, ports_match, second_taken, conflict_reference, array_return,
  input logic [1:0][7:0][63:0] read_words,
  input logic [1:0][7:0] read_codes,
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
  input logic [SOURCE_WIDTH-1:0] final_grant_source,
  input logic [NUM_MSHRS-1:0] miss_live, miss_valid, miss_finish,
  input logic [NUM_MSHRS-1:0][49:0] miss_key,
  input logic clean_writeback,
  input logic [511:0] data_write_payload, first_read_payload,
  input logic [3:0] first_read_way,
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
  // The prior clean live final D handshake identifies the write candidate
  // before the fence gate. MissUnit may still broadcast its response.
  wire clean_refill_at_fence = fencei && !fence_seen && !redirect && !prefetch_flush &&
    prior_clean_live_grant && !final_grant && write_blocked &&
    meta_write_ready && data_write_ready;
  logic [SOURCE_WIDTH-1:0] last_grant_source;
  logic [49:0] last_grant_key;
  logic prior_grant_known;
  logic fence_last_finish, fence_last_release;
  logic [SOURCE_WIDTH-1:0] fence_last_source;
  logic [49:0] fence_last_key;
  wire fence_last_candidate = !reset && !redirect && fencei && !fence_seen &&
    final_grant_clean && final_grant_live && int'(final_grant_source) < NUM_MSHRS &&
    !refill && !meta_valid && !data_valid && write_blocked &&
    !prior_final_grant && !miss_finish[final_grant_source];
  wire fence_last_finish_ok = fence_last_finish && !reset && !redirect &&
    !refill && write_blocked && miss_finish == ({{(NUM_MSHRS-1){1'b0}}, 1'b1} << fence_last_source) &&
    miss_valid[fence_last_source] && !miss_live[fence_last_source] && miss_key[fence_last_source] == fence_last_key;
  wire fence_last_completed = fence_last_release && !reset && !redirect &&
    !miss_finish[fence_last_source] && !miss_valid[fence_last_source] &&
    !miss_live[fence_last_source];
  always_ff @(posedge clock) begin
    if (reset) begin
      prior_grant_known <= 1'b0;
      fence_last_finish <= 1'b0;
      fence_last_release <= 1'b0;
    end else begin
      prior_grant_known <= final_grant_clean && final_grant_live &&
        int'(final_grant_source) < NUM_MSHRS;
      if (final_grant && int'(final_grant_source) < NUM_MSHRS) begin
        last_grant_source <= final_grant_source;
        last_grant_key <= miss_key[final_grant_source];
      end
      fence_last_finish <= fence_last_candidate;
      fence_last_release <= fence_last_finish_ok;
      if (fence_last_candidate) begin
        fence_last_source <= final_grant_source;
        fence_last_key <= miss_key[final_grant_source];
      end
    end
  end

  // DataArray retains its physical contents after fence.i. Record the data
  // written by a checked refill and compare the selected banks at read return.
  logic [255:0][3:0] known_data;
  logic [511:0] stored_data [256][4];
  logic [35:0] stored_data_tag [256][4];
  logic [511:0] expected_fence_data;
  logic [7:0] fence_data_banks;
  logic fence_data_pending, fence_data_refill;
  logic [511:0] chosen_data;
  logic chosen_data_known;
  logic fence_data_matches;
  always_comb begin
    chosen_data_known = 1'b0;
    chosen_data = '0;
    for (int way = 0; way < 4; way++) begin
      if (first_read_way == (4'b0001 << way) && known_data[data_sets[0]][way] &&
          resident_ways[data_sets[0]][way] &&
          stored_data_tag[data_sets[0]][way] == data_read_tag) begin
        chosen_data_known = 1'b1;
        chosen_data = stored_data[data_sets[0]][way];
      end
    end
    fence_data_matches = 1'b1;
    for (int bank = 0; bank < 8; bank++)
      if (fence_data_banks[bank])
        fence_data_matches &= first_read_payload[bank * 64 +: 64] == expected_fence_data[bank * 64 +: 64];
  end
  wire fence_data_candidate = !reset && !redirect && fencei && !fence_seen &&
    data_valid && data_ready && main_accept && !data_dual && !first_crosses &&
    !meta_valid && !final_grant && write_blocked && (|data_banks[0]) && chosen_data_known;
  wire fence_data_has_refill = prior_grant_known &&
    last_grant_key[7:0] != data_sets[0] && int'(last_grant_source) < NUM_MSHRS &&
    miss_live[last_grant_source] && miss_finish[last_grant_source] &&
    meta_write_ready && data_write_ready;
  wire fence_data_completed = fence_data_pending && !reset && !redirect &&
    resident_sets == 0 && fence_data_matches;
  always_ff @(posedge clock) begin
    if (reset) begin
      known_data <= '0;
      fence_data_pending <= 1'b0;
    end else begin
      if (data_write_valid && data_write_ready) begin
        for (int way = 0; way < 4; way++) begin
          if (data_write_way[way]) begin
            known_data[data_write_set][way] <= clean_writeback;
            if (clean_writeback) begin
              stored_data[data_write_set][way] <= data_write_payload;
              stored_data_tag[data_write_set][way] <= refill_tag;
            end
          end
        end
      end
      fence_data_pending <= fence_data_candidate &&
        (fence_data_has_refill || (!prior_final_grant && !refill));
      if (fence_data_candidate) begin
        fence_data_refill <= fence_data_has_refill;
        expected_fence_data <= chosen_data;
        fence_data_banks <= data_banks[0];
      end
    end
  end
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

  // Independent refill image, indexed by physical SRAM set and way.
  // Capture all ways at request time. An overlapping write/flush poisons
  // the snapshot rather than treating a newer line as the original lookup.
  logic [255:0][3:0] initialized;
  logic [31:0] shadow_map [256][4];
  logic [1:0][3:0] lookup_hits;
  logic [3:0] saved_layout;
  logic saved_double, pending_lookup, check_array, saved_odd, meta_read_verified;
  logic [56:0] accepted_lookup;
  logic [1:0][7:0] saved_sets;
  logic [1:0][3:0] saved_valid;
  logic [1:0][3:0][68:0] snapshot_meta;
  logic lookup_consistent, array_consistent;
  always_comb begin
    lookup_hits = '0;
    lookup_consistent = 1;
    array_consistent = 1;
    for (int line = 0; line < 2; line++) begin
      for (int w = 0; w < 4; w++) begin
        if (line == 0 || saved_double) begin
          array_consistent &= meta_response_valid[line][w] == saved_valid[line][w];
          if (saved_valid[line][w]) begin
            array_consistent &= meta_response[line][w] == snapshot_meta[line][w];
            lookup_hits[line][w] = snapshot_meta[line][w][68:33] == meta_read_tag;
          end
        end
      end
    end
    for (int i = 0; i < 4; i++) begin
      automatic int b = 0;
      automatic logic [3:0] hits = '0;
      if (lookup_active[i]) begin
        lookup_consistent &= lookup_sets[i] == saved_sets[0] ||
          (saved_double && lookup_sets[i] == saved_sets[1]);
        b = int'(lookup_sets[i] != saved_sets[0]);
        hits = lookup_hits[b];
        lookup_consistent &= $onehot0(hits) && hit_vectors[i] == hits;
        for (int w = 0; w < 4; w++)
          if (hits[w])
            lookup_consistent &= lookup_maps[i] == snapshot_meta[b][w][32:1] &&
              lookup_codes[i] == snapshot_meta[b][w][0];
      end
    end
  end
  // Overlap2 reads the second block's head first. Interleave reads one
  // line per block. Other double-line layouts read consecutive sets.
  wire [7:0] expected_meta_head = prefetch_layout == 4'b0100
    ? second_meta_request_id[12:5] : meta_request_id[12:5];
  wire [7:0] expected_meta_tail = prefetch_layout == 4'b1000
    ? second_meta_request_id[12:5] : expected_meta_head + 1'b1;
  wire meta_fire = meta_valid && meta_ready;
  wire data_fire = data_valid && data_ready && main_accept;
  wire completed_meta = !reset && !redirect && !prefetch_flush && !fencei && !refill &&
    pending_lookup && (check_array ? array_consistent : meta_read_verified) &&
    meta_lookup_checked && accepted_lookup == meta_lookup_id && lookup_consistent;
  always_ff @(posedge clock) begin
    if (reset || fencei) initialized <= 0;
    else if (meta_write_valid && meta_write_ready) begin
      for (int w = 0; w < 4; w++) begin
        if (meta_write_way[w]) begin
          initialized[meta_write_set][w] <= clean_writeback;
          shadow_map[meta_write_set][w] <= refill_map;
        end
      end
    end
    if (reset || redirect || fencei || prefetch_flush) begin
      check_array <= 0;
      pending_lookup <= 0;
      meta_read_verified <= 0;
    end else begin
      check_array <= meta_fire;
      if (check_array) meta_read_verified <= array_consistent;
      if (refill || meta_lookup_checked) pending_lookup <= 0;
      if (meta_fire) begin
        saved_layout <= prefetch_layout;
        saved_odd <= meta_set0[0];
        saved_double <= meta_double;
        saved_sets <= {meta_set1,meta_set0};
        accepted_lookup <= meta_request_id;
        pending_lookup <= prefetch_accept && !meta_retry && !refill &&
          meta_set0 == expected_meta_head && (!meta_double || (meta_set1 == expected_meta_tail &&
            meta_set0[0] != meta_set1[0]));
        for (int r = 0; r < 2; r++) begin
          automatic logic [7:0] idx = r == 0 ? meta_set0 : meta_set1;
          saved_valid[r] <= resident_ways[idx];
          for (int w = 0; w < 4; w++) begin
            automatic logic [67:0] payload = {stored_data_tag[idx][w],shadow_map[idx][w]};
            if ((r == 0 || meta_double) && resident_ways[idx][w] && !initialized[idx][w])
              pending_lookup <= 0;
            snapshot_meta[r][w] <= {payload,^payload};
          end
        end
      end
    end
  end

  // Data arrays return a bank per slot. Walk the address-derived masks, not
  // the DUT read-enable mask, to select independent words from the last refill.
  typedef struct packed {
    logic [4:0] shape;
    logic [2:0] slots;
    logic two_candidates, conflict, dual, same_bank, adjacent;
    logic [56:0] owner0, owner1;
    logic [1:0][7:0] banks;
    logic [1:0][7:0][63:0] words;
  } read_t;
  read_t candidate, inflight;
  logic address_valid, return_valid, read_pending, awaiting_delivery;
  always_comb begin
    address_valid = ranges_legal && ports_match && data_dual == second_taken &&
      (!data_candidate_two || candidate_conflict == conflict_reference);
    candidate = '0;
    candidate.shape = {second_crosses, first_crosses, share_first, first_tail_shared, second_tail_shared};
    candidate.slots = {data_dual, data_dual && |data_banks[3], |data_banks[1]};
    candidate.two_candidates = data_candidate_two;
    candidate.conflict = candidate_conflict;
    candidate.dual = data_dual;
    candidate.same_bank = data_sets[0][0] == data_sets[2][0];
    candidate.adjacent = candidate_sets[0] + 8'd1 == candidate_sets[2] ||
      candidate_sets[2] + 8'd1 == candidate_sets[0];
    candidate.owner0 = data_request_id;
    candidate.owner1 = second_request_id;
    for (int i = 0; i < 4; i++) begin
      automatic int b = i / 2;
      automatic logic [7:0] active_banks = (b == 0 || data_dual) ? expected_banks[i] : '0;
      if (b == 0 || data_dual) address_valid &= data_banks[i] == active_banks;
      if (|active_banks) begin
        address_valid &= data_sets[i] == candidate_sets[i] && actual_ways[i] == candidate_ways[i] &&
          $onehot(candidate_ways[i]) && !(|(candidate.banks[b] & active_banks));
        candidate.banks[b] |= active_banks;
        for (int w = 0; w < 4; w++) begin
          if (candidate_ways[i][w]) begin
            address_valid &= resident_ways[data_sets[i]][w] && known_data[data_sets[i]][w] &&
              stored_data_tag[data_sets[i]][w] == data_read_tag;
            for (int k = 0; k < 8; k++)
              if (active_banks[k]) candidate.words[b][k] = stored_data[data_sets[i]][w][64*k +: 64];
          end
        end
      end
    end
  end
  always_comb begin
    return_valid = array_return && data_s1_owner == inflight.owner0;
    for (int b = 0; b < 2; b++)
      for (int k = 0; k < 8; k++)
        if (inflight.banks[b][k])
          return_valid &= read_words[b][k] == inflight.words[b][k] &&
            read_codes[b][k] == ^inflight.words[b][k];
  end
  wire completed_data = !reset && !redirect && !fencei && data_delivery_checked &&
    (read_pending ? return_valid : awaiting_delivery) && data_delivery_id == inflight.owner0 &&
    (!inflight.dual || second_delivery_id == inflight.owner1);
  always_ff @(posedge clock) begin
    if (reset || redirect || fencei) begin
      read_pending <= 0;
      awaiting_delivery <= 0;
    end else begin
      read_pending <= data_fire && address_valid;
      if (read_pending) awaiting_delivery <= return_valid;
      if (data_fire) begin
        inflight <= candidate;
        awaiting_delivery <= 0;
      end else if (data_delivery_checked || (awaiting_delivery && data_s1_owner != inflight.owner0))
        awaiting_delivery <= 0;
    end
  end

  // Hold response provenance past the array edge. Keep arbitration inputs
  // frozen until every affected client passes the corresponding result check.
  logic follow_response, require_meta, require_data;
  logic [SOURCE_WIDTH-1:0] saved_source;
  logic [49:0] saved_response_key;
  logic [3:0] saved_response_way, prior_set_valid;
  logic [56:0] meta_owner_q, data_owner_q;
  logic [4:0] read_kind;
  logic [3:0] corrupt_keys;
  logic [2:0] clean_kind;
  logic error_case, match_pf, match_main;
  logic [7:0] saved_meta_set, saved_data_set;
  logic [35:0] saved_data_tag;
  logic meta_admitted, data_admitted, response_retired;
  wire meta_owner_matches = meta_lookup_id == meta_owner_q;
  wire data_owner_matches = data_delivery_id == data_owner_q;
  wire queue_lookup_done = meta_lookup_checked && meta_owner_matches &&
    (!match_pf || (meta_read_tag == saved_response_key[49:14] &&
      (meta_lookup_set == saved_response_key[7:0] || lookup_sets[1] == saved_response_key[7:0]) &&
      (error_case ? !(|(hit_vectors & {4{saved_response_way}})) :
        (|(hit_vectors & {4{saved_response_way}})))));
  wire delivery_done = data_response_fire && data_owner_matches &&
    (match_main && error_case ? data_error : !data_error && data_delivery_checked);
  wire released_response = !miss_valid[saved_source] && !miss_live[saved_source] &&
    !miss_finish[saved_source];
  wire meta_consumed = !require_meta || (meta_admitted && (match_pf ?
    queue_lookup_done : completed_meta && meta_owner_matches));
  wire data_consumed = !require_data || (data_admitted && (match_main ?
    delivery_done : completed_data && data_owner_matches));
  wire owner_return_ok = follow_response && !reset && !redirect &&
    (response_retired || released_response) && meta_consumed && data_consumed &&
    (!read_kind[4] || resident_sets == 0);
  wire refill_read_done = owner_return_ok && (|read_kind[3:0]);
  wire target_live = int'(response_source) < NUM_MSHRS && miss_valid[response_source] &&
    miss_finish[response_source] && miss_key[response_source] == {response_block,refill_set};
  wire clean_array_commit = clean_writeback && matched_write && $onehot(refill_way) &&
    refill_tag == response_block[41:6];
  wire meta_hold_ok = !require_meta || meta_admitted || (meta_valid && meta_request_id == meta_owner_q &&
    meta_set0 == saved_meta_set);
  wire data_hold_ok = !require_data || data_admitted || (data_valid && data_request_id == data_owner_q &&
    data_sets[0] == saved_data_set && data_read_tag == saved_data_tag);
  always_ff @(posedge clock) begin
    if (reset || redirect || (fencei && !refill)) begin
      follow_response <= 0;
    end else if (refill) begin
      follow_response <= target_live && ((corrupt && corrupt_response_ok && write_blocked) ||
        (!fencei && clean_array_commit)) &&
        (!data_valid || !data_ready || main_accept) &&
        (!(main_matches_refill && data_response_fire) || (corrupt ? data_error : data_delivery_checked)) &&
        (!meta_valid || !meta_ready || prefetch_accept || meta_retry) &&
        (!corrupt || !(meta_valid && !known_meta_match && !known_meta_mismatch));
      saved_source <= response_source;
      saved_response_key <= {response_block,refill_set};
      saved_response_way <= refill_way;
      prior_set_valid <= resident_ways[refill_set];
      meta_owner_q <= prefetch_matches_refill ? meta_lookup_id : meta_request_id;
      data_owner_q <= main_matches_refill ? data_s1_owner : data_request_id;
      error_case <= corrupt;
      saved_meta_set <= meta_set0;
      saved_data_set <= data_sets[0];
      saved_data_tag <= data_read_tag;
      read_kind <= {fencei,prefetch_matches_refill,main_matches_refill,meta_valid,data_valid};
      corrupt_keys <= {meta_valid && known_meta_match,meta_valid && known_meta_mismatch,
        data_valid && data_key_matches,data_valid && !data_key_matches};
      clean_kind <= {prefetch_matches_refill,main_matches_refill,victim_was_valid};
      match_pf <= prefetch_matches_refill;
      match_main <= main_matches_refill;
      require_meta <= !fencei && (prefetch_matches_refill || meta_valid) &&
        !(prefetch_matches_refill && meta_lookup_checked);
      require_data <= !fencei && (main_matches_refill || data_valid) &&
        !(main_matches_refill && data_response_fire && (corrupt ? data_error : data_delivery_checked));
      meta_admitted <= prefetch_matches_refill || meta_fire;
      data_admitted <= main_matches_refill || data_fire;
      response_retired <= 0;
    end else if (follow_response) begin
      if (!response_retired) begin
        if (!released_response || (error_case && !read_kind[4] &&
          resident_ways[saved_response_key[7:0]] != prior_set_valid)) follow_response <= 0;
        response_retired <= released_response;
      end
      if (!meta_hold_ok || !data_hold_ok || owner_return_ok ||
          (require_meta && prefetch_flush) || (read_kind[4] && resident_sets != 0)) follow_response <= 0;
      if (meta_fire) meta_admitted <= 1;
      if (data_fire) data_admitted <= 1;
      if (meta_consumed) require_meta <= 0;
      if (data_consumed) require_data <= 0;
      if (require_meta && meta_lookup_checked && !meta_consumed) follow_response <= 0;
      if (require_data && data_response_fire && !data_consumed) follow_response <= 0;
    end
  end
  // Compare the refill with the accepted S1 reads, not the next S0 port
  // request. Verify both the line's bypass and the owning block's bus fault
  // register after the edge, including unrelated blocks in the same bundle.
  logic fence_error_pending;
  logic [1:0] fence_error_kind;
  logic [3:0] fence_expected_bypass;
  logic [1:0][2:0] fence_expected_exception;
  logic [3:0] fence_line_match;
  wire [1:0] fence_block_present = {main_s1_lines[2], main_s1_lines[0]};
  wire [1:0] fence_block_match = {|fence_line_match[3:2], |fence_line_match[1:0]};
  always_comb begin
    for (int line = 0; line < 4; line++)
      fence_line_match[line] = main_s1_lines[line] && main_s1_tag == refill_tag &&
        main_s1_sets[line] == refill_set;
  end
  always_ff @(posedge clock) begin
    fence_error_pending <= !reset && !redirect && fencei && refill && corrupt && target_live &&
      corrupt_response_ok && write_blocked && (|fence_block_present) &&
      main_refill_bypass == fence_line_match;
    if (fencei && refill && corrupt) begin
      fence_error_kind <= {|fence_block_match, |(fence_block_present & ~fence_block_match)};
      fence_expected_bypass <= fence_line_match;
      for (int block_idx = 0; block_idx < 2; block_idx++) begin
        if (fence_block_match[block_idx])
          fence_expected_exception[block_idx] <= main_bus_exception[block_idx] != 0 ?
            main_bus_exception[block_idx] : response_denied ? 3'd3 : 3'd5;
        else
          fence_expected_exception[block_idx] <= main_accept ? 3'd0 : main_bus_exception[block_idx];
      end
    end
  end

  // An invalidation only closes when a formerly valid key is re-queried
  // before being refilled. Existing invalid payload is deliberately ignored.
  logic fence_witness;
  logic [255:0][3:0] invalidated;
  logic [1:0] fence_layout_q;
  logic [35:0] invalidated_tags [256][4];
  logic [255:0][3:0] old_victims;
  logic [35:0] displaced_tags [256][4];
  logic [35:0] replacement_tags [256][4];
  logic [255:0][3:0] replacement_hit;
  logic observed_victim_miss, observed_cleared_miss;
  always_comb begin
    observed_cleared_miss = 0;
    observed_victim_miss = 0;
    for (int way = 0; way < 4; way++) begin
      if (meta_lookup_ways == 0) begin
        observed_cleared_miss |= invalidated[meta_lookup_set][way] &&
          invalidated_tags[meta_lookup_set][way] == meta_read_tag;
        observed_victim_miss |= old_victims[meta_lookup_set][way] &&
          displaced_tags[meta_lookup_set][way] == meta_read_tag && replacement_hit[meta_lookup_set][way];
      end
    end
  end
  always_ff @(posedge clock) begin
    if (reset) begin
      fence_witness <= 0;
      invalidated <= 0;
      old_victims <= 0;
      replacement_hit <= 0;
    end else if (fencei && !fence_seen) begin
      fence_witness <= write_blocked && resident_sets != 0;
      invalidated <= resident_ways & initialized;
      old_victims <= 0;
      replacement_hit <= 0;
      for (int i = 0; i < 256; i++)
        for (int w = 0; w < 4; w++)
          if (resident_ways[i][w] && initialized[i][w]) invalidated_tags[i][w] <= stored_data_tag[i][w];
    end else begin
      if (check_global_clear) begin
        fence_witness <= fence_witness && resident_sets == 0;
        fence_layout_q <= clear_layout;
      end
      if (completed_meta) begin
        for (int w = 0; w < 4; w++)
          if (old_victims[meta_lookup_set][w] && replacement_tags[meta_lookup_set][w] == meta_read_tag &&
              meta_lookup_ways == (4'b1 << w)) replacement_hit[meta_lookup_set][w] <= 1;
      end
      if (meta_write_valid && meta_write_ready) begin
        invalidated[meta_write_set] <= invalidated[meta_write_set] & ~meta_write_way;
        for (int w = 0; w < 4; w++) begin
          if (meta_write_way[w]) begin
            replacement_hit[meta_write_set][w] <= 0;
            old_victims[meta_write_set][w] <= clean_array_commit && resident_ways[meta_write_set][w] &&
              initialized[meta_write_set][w] && stored_data_tag[meta_write_set][w] != refill_tag;
            displaced_tags[meta_write_set][w] <= stored_data_tag[meta_write_set][w];
            replacement_tags[meta_write_set][w] <= refill_tag;
          end
        end
      end
    end
  end

  covergroup icache_sram_meta_read_cg @(posedge clock);
    option.per_instance = 1;
    source_layout_cp: coverpoint {saved_layout,saved_double}
      iff (completed_meta) {
      bins single_line = {5'b00000};
      bins single_cross = {5'b00001};
      wildcard bins same_line = {5'b0001?};
      bins first_overlap = {5'b00101};
      bins second_overlap = {5'b01001};
      bins interleave = {5'b10001};
    }
    same_line_meta_width_cp: coverpoint saved_double
      iff (completed_meta && saved_layout == 4'b0001) {
      bins both_single_line = {0};
      bins includes_cross_line = {1};
    }
    query_cp: coverpoint {saved_double,saved_odd}
      iff (completed_meta) {
      bins single_even = {2'b00};
      bins single_odd = {2'b01};
      bins double_even_first = {2'b10};
      bins double_odd_first = {2'b11};
    }
  endgroup

  covergroup icache_sram_data_read_cg @(posedge clock);
    option.per_instance = 1;
    dual_address_layout_cp: coverpoint inflight.shape
      iff (completed_data && inflight.dual) {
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
    dual_distinct_single_cp: coverpoint inflight.same_bank
      iff (completed_data && inflight.slots == 4 && inflight.shape == 0) {
      bins interleaved = {0};
      bins same_meta_bank = {1};
    }
    interleave_distance_cp: coverpoint inflight.adjacent
      iff (completed_data && inflight.slots == 4 && inflight.shape == 0 &&
        !inflight.same_bank && inflight.owner0[49:11] == inflight.owner1[49:11]) {
      bins same_page_nonadjacent = {0};
      bins same_page_adjacent = {1};
    }
    bank_result_cp: coverpoint {inflight.conflict,inflight.dual}
      iff (completed_data && inflight.two_candidates) {
      bins no_conflict_both_accepted = {2'b01};
      bins conflict_second_filtered = {2'b10};
    }
    selected_line_slots_cp: coverpoint inflight.slots
      iff (completed_data) {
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
    global_valid_clear_cp: coverpoint fence_layout_q
      iff (fence_witness && completed_meta && observed_cleared_miss) {
      bins single_set_single_way = {1};
      bins single_set_multiple_ways = {2};
      bins multiple_sets = {3};
    }
    refill_destination_cp: coverpoint (observed_victim_miss && completed_meta ? 3'b001 : clean_kind)
      iff ((completed_meta && observed_victim_miss) ||
           (owner_return_ok && !error_case && |clean_kind[2:1])) {
      wildcard bins main_inflight = {3'b01?};
      wildcard bins prefetch_inflight = {3'b10?};
      wildcard bins both_inflight = {3'b11?};
      bins replaces_valid_way_without_inflight_read = {3'b001};
    }
    corrupt_inflight_match_cp: coverpoint read_kind[3:2]
      iff (owner_return_ok && error_case && !read_kind[4]) {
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
    corrupt_read_keys_cp: coverpoint corrupt_keys
      iff (refill_read_done && error_case && !read_kind[4]) {
      wildcard bins meta_same_line = {4'b1???};
      wildcard bins meta_different_line = {4'b?1??};
      wildcard bins data_same_line = {4'b??1?};
      wildcard bins data_different_line = {4'b???1};
    }
    error_with_read_cp: coverpoint read_kind
      iff (refill_read_done && error_case) {
      wildcard bins meta_match = {5'b01?1?};
      wildcard bins meta_unrelated = {5'b00?1?};
      wildcard bins data_match = {5'b0?1?1};
      wildcard bins data_unrelated = {5'b0?0?1};
      wildcard bins matching_inflight_at_fence = {5'b11???, 5'b101??};
      wildcard bins unrelated_inflight_at_fence = {5'b1001?, 5'b10001};
    }
    fence_corrupt_read_ownership_cp: coverpoint fence_error_kind
      iff (!reset && fence_error_pending && resident_sets == 0 && released_response &&
        main_refill_bypass_q == fence_expected_bypass && main_bus_exception == fence_expected_exception) {
      wildcard bins matching_inflight = {2'b1?};
      wildcard bins unrelated_inflight = {2'b?1};
    }
    fence_read_race_cp: coverpoint {refill, meta_valid, data_valid, meta_ready, data_ready}
      iff (!reset && fencei && !corrupt && write_blocked) {
      wildcard bins refill_no_reader = {5'b100??};
      wildcard bins refill_meta_blocked = {5'b1100?};
      wildcard bins refill_with_data_read = {5'b101?1};
      wildcard bins no_refill_meta_blocked = {5'b0100?};
      wildcard bins no_refill_with_data_read = {5'b001?1};
    }
    fence_meta_read_recovery_cp: coverpoint fence_meta_refill iff (fence_meta_completed) {
      bins without_refill = {0};
      bins with_unrelated_refill = {1};
    }
    fence_refill_no_reader_cp: coverpoint fence_refill_no_reader_completed {
      bins valid_bits_cleared_without_writeback = {1};
    }
    fence_data_read_response_cp: coverpoint fence_data_refill iff (fence_data_completed) {
      bins with_unrelated_refill = {1};
      bins without_refill = {0};
    }
    last_grant_fencei_cp: coverpoint (int'(fence_last_source) >= FETCH_MSHRS)
      iff (fence_last_completed) {
      bins fetch = {0};
      bins prefetch = {1};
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
