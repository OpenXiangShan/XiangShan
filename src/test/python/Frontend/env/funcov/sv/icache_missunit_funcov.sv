module frontend_icache_missunit_funcov #(
  parameter int NUM_MSHRS = 14,
  parameter int FETCH_MSHRS = 4,
  parameter int SOURCE_WIDTH = 4
) (
  input logic clock, reset,
  input logic fetch_valid, fetch_ready, fetch_merge,
  input logic prefetch_valid, prefetch_ready, prefetch_merge,
  input logic redirect, fencei, wfi,
  input logic prefetch_enabled, bpu_flush, prefetch_software_only, prefetch_hardware_only,
  input logic [49:0] fetch_key, prefetch_key,
  input logic [NUM_MSHRS-1:0] get_slot, slot_live, slot_valid, slot_alloc, slot_finish,
  input logic [NUM_MSHRS-1:0][49:0] slot_key,
  input logic [NUM_MSHRS-1:0][1:0] latched_slot_way,
  input logic acquire_valid, acquire_ready, victim_selected,
  input logic [SOURCE_WIDTH-1:0] acquire_source, grant_source, response_source,
  input logic [47:0] acquire_address,
  input logic [1:0] acquire_alias,
  input logic [1:0] victim_way,
  input logic [7:0] victim_set,
  input logic grant_data, grant_last, grant_corrupt, grant_denied,
  input logic [255:0] grant_payload,
  input logic response_valid, response_corrupt, response_denied,
  input logic [41:0] response_block,
  input logic [7:0] response_set, meta_write_set, data_write_set,
  input logic [3:0] response_way, meta_write_way, data_write_way,
  input logic [511:0] response_payload,
  input logic [31:0] response_rvc,
  input logic meta_write, data_write,
  input logic [35:0] meta_write_tag,
  input logic [31:0] meta_write_rvc,
  input logic [511:0] data_write_payload,
  input logic [7:0] data_write_codes,
  input logic meta_write_code,
  input logic redirected_pf_first_cycle, redirected_pf_matches_response, redirected_pf_sent,
  input logic redirected_main_first_cycle, redirected_main_matches_response, redirected_way_target,
  input logic [49:0] redirected_main_key,
  input logic redirected_way_owner_valid,
  input logic [56:0] redirected_way_owner,
  input logic redirect_query,
  input logic [56:0] redirect_query_owner,
  input logic [49:0] redirect_query_key,
  input logic main_accept, main_single_accept,
  input logic [56:0] main_request_owner, main_delivery_owner,
  input logic [49:0] main_request_key,
  input logic [47:0] main_delivery_address,
  input logic [5:0] main_request_size, main_delivery_size,
  input logic [3:0] main_request_way,
  input logic [31:0] main_request_rvc,
  input logic main_request_code,
  input logic main_delivery_valid, main_delivery_fire,
  input logic [511:0] main_delivery_data,
  input logic [95:0] main_delivery_ranges,
  input logic fifo_push, d_counter,
  input logic [3:0] fifo_in, fifo_out,
  input logic prefetch_fifo_pop, prefetch_fifo_empty,
  input logic [NUM_MSHRS-1:0] slot_issue,
  input logic hit_touch,
  input logic [49:0] hit_touch_key
);
  typedef enum logic [1:0] {NO_ERROR, HARDWARE_ERROR, ACCESS_FAULT} response_kind_t;
  typedef enum logic [2:0] {NO_REQUEST, ALLOCATE, MERGE, WAIT_FOR_SLOT,
    ACCEPTED_BY_FETCH_PRIORITY} request_state_t;
  logic [NUM_MSHRS-1:0] acquired, saw_first_beat, first_error, first_denied;
  logic [NUM_MSHRS-1:0][41:0] acquired_block;
  logic [NUM_MSHRS-1:0][7:0] acquired_set;
  logic [NUM_MSHRS-1:0][3:0] acquired_way;
  logic [NUM_MSHRS-1:0][255:0] first_beat_payload;
  logic [511:0] expected_response;
  logic [31:0] expected_rvc;
  logic [7:0] expected_codes;
  logic [3:0] completed_errors;
  logic response_sample, completed_first_error, completed_last_error, completed_denied;
  logic [SOURCE_WIDTH-1:0] response_sample_source;
  logic completed_prefetch;
  logic acquire_held, acquire_stable;
  logic [7:0] hold_cycles;
  logic [NUM_MSHRS-1:0] stalled_sources;
  logic [NUM_MSHRS-1:0] unsent_victim_ok, acquire_victim_ok;
  logic [NUM_MSHRS-1:0][1:0] unsent_way;
  logic completing_preissue_victim, completed_preissue_victim;
  logic completed_with_gap;
  logic [NUM_MSHRS-1:0] observed_gap;
  logic completed_response_ok, completed_bad_response, completed_stall, completing_stall;
  logic completed_clean, completed_victim, completing_victim;
  logic [NUM_MSHRS-1:0] victim_stays_latched;
  logic completed_latched_victim, completing_latched_victim;
  logic [3:0] released_errors;
  logic released_prefetch, released_gap;
  response_kind_t released_reuse;
  wire last_beat_now;
  wire response_kind_t current_error_reuse;
  logic [SOURCE_WIDTH-1:0] release_source;
  logic [SOURCE_WIDTH+49:0] saved_acquire;
  // This ICache interface carries only a fixed-size cacheline read.
  wire [SOURCE_WIDTH+49:0] acquire_payload = {acquire_source, acquire_address, acquire_alias};
  wire acquire_fire = acquire_valid && acquire_ready;
  logic [31:0] coverage_cycle;
  logic [31:0] issued_cycle [NUM_MSHRS], first_grant_cycle [NUM_MSHRS];
  always_ff @(posedge clock) begin
    if (reset) begin
      coverage_cycle <= '0;
    end else begin
      coverage_cycle <= coverage_cycle + 1'b1;
      if (acquire_fire && int'(acquire_source) < NUM_MSHRS)
        issued_cycle[acquire_source] <= coverage_cycle;
      if (grant_data && !grant_last && int'(grant_source) < NUM_MSHRS &&
          acquired[grant_source] && !saw_first_beat[grant_source])
        first_grant_cycle[grant_source] <= coverage_cycle;
    end
  end
  wire [31:0] response_issue_cycle = issued_cycle[response_source];
  wire [31:0] response_first_grant_cycle = first_grant_cycle[response_source];
  function automatic bit key_unallocated(input logic [49:0] key);
    for (int source = 0; source < NUM_MSHRS; source++)
      if (slot_valid[source] && slot_key[source] == key) return 0;
    return 1;
  endfunction
  wire fetch_fire = fetch_valid && fetch_ready;
  wire prefetch_fire = prefetch_valid && prefetch_ready;
  wire response_matches = response_sample && response_valid &&
    int'(response_source) < NUM_MSHRS && response_source == response_sample_source &&
    response_block == acquired_block[response_source] &&
    response_set == acquired_set[response_source] && response_way == acquired_way[response_source];
  wire clean_writeback = response_matches && !response_corrupt && !response_denied &&
    response_payload == expected_response && response_rvc == expected_rvc &&
    meta_write && data_write && meta_write_set == response_set && data_write_set == response_set &&
    meta_write_way == response_way && data_write_way == response_way &&
    meta_write_tag == response_block[41:6] && meta_write_rvc == expected_rvc &&
    meta_write_code == (^{meta_write_tag, meta_write_rvc}) &&
    data_write_payload == expected_response && data_write_codes == expected_codes;
  wire normal_context = !redirect && !fencei && !wfi;

  // Preserve allocation provenance independently of the TL source number. Both
  // software and FDIP requests can occupy a Prefetch MSHR.
  typedef enum logic [1:0] {FETCH_ORIGIN, FDIP_ORIGIN, SOFTWARE_ORIGIN, UNKNOWN_ORIGIN} origin_t;
  typedef enum logic [1:0] {NO_DISABLE, BEFORE_FIRST_BEAT, ON_LAST_BEAT, IN_WRITE_WINDOW} disable_timing_t;
  origin_t origin [NUM_MSHRS], released_origin;
  disable_timing_t disable_timing [NUM_MSHRS], released_disable_timing;
  logic was_enabled;
  wire disabled_now = was_enabled && !prefetch_enabled;
  wire disable_context = normal_context && !bpu_flush;
  wire [NUM_MSHRS-1:0] finish_mask = ({{(NUM_MSHRS-1){1'b0}}, 1'b1} << response_source);
  // A final D beat is registered into the next cycle's response and write.
  always_ff @(posedge clock) begin
    if (reset) begin
      was_enabled <= 1'b0;
      origin <= '{default: UNKNOWN_ORIGIN};
      disable_timing <= '{default: NO_DISABLE};
      released_origin <= UNKNOWN_ORIGIN;
      released_disable_timing <= NO_DISABLE;
    end else begin
      was_enabled <= prefetch_enabled;
      released_disable_timing <= NO_DISABLE;
      for (int source = 0; source < NUM_MSHRS; source++) begin
        if (slot_alloc[source]) begin
          origin[source] <= !prefetch_enabled ? UNKNOWN_ORIGIN :
            (source < FETCH_MSHRS ? FETCH_ORIGIN :
            (prefetch_software_only ? SOFTWARE_ORIGIN :
            (prefetch_hardware_only ? FDIP_ORIGIN : UNKNOWN_ORIGIN)));
          disable_timing[source] <= NO_DISABLE;
        end else if (!disable_context || prefetch_enabled || !slot_live[source]) begin
          disable_timing[source] <= NO_DISABLE;
        end else if (disabled_now && acquired[source]) begin
          if (grant_data && int'(grant_source) == source)
            disable_timing[source] <= grant_last && saw_first_beat[source]
              ? ON_LAST_BEAT : NO_DISABLE;
          else
            disable_timing[source] <= saw_first_beat[source] ? NO_DISABLE : BEFORE_FIRST_BEAT;
        end
      end
      if (disable_context && !prefetch_enabled && clean_writeback && slot_finish == finish_mask) begin
        released_origin <= origin[response_source];
        released_disable_timing <= disabled_now ? IN_WRITE_WINDOW : disable_timing[response_source];
      end
    end
  end

  logic [NUM_MSHRS-1:0] fetch_key_hit, prefetch_key_hit;
  always_comb begin
    for (int source = 0; source < NUM_MSHRS; source++) begin
      fetch_key_hit[source] = slot_live[source] && slot_key[source] == fetch_key;
      prefetch_key_hit[source] = slot_live[source] && slot_key[source] == prefetch_key;
    end
    for (int halfword = 0; halfword < 32; halfword++)
      expected_rvc[halfword] = expected_response[16 * halfword +: 2] != 2'b11;
    for (int bank = 0; bank < 8; bank++)
      expected_codes[bank] = ^expected_response[64 * bank +: 64];
  end
  logic [SOURCE_WIDTH-1:0] fetch_hit_source;
  always_comb begin
    fetch_hit_source = '0;
    for (int source = 0; source < NUM_MSHRS; source++) begin
      if (fetch_key_hit[source])
        fetch_hit_source = SOURCE_WIDTH'(source);
    end
  end
  wire fetch_alloc = $onehot(slot_alloc[FETCH_MSHRS-1:0]);
  wire prefetch_alloc = $onehot(slot_alloc[NUM_MSHRS-1:FETCH_MSHRS]);
  wire fetch_full = !(|get_slot[FETCH_MSHRS-1:0]);
  wire prefetch_full = !(|get_slot[NUM_MSHRS-1:FETCH_MSHRS]);
  wire same_key = fetch_valid && prefetch_valid && fetch_key == prefetch_key;
  wire fetch_reused = fetch_fire && fetch_merge && $onehot(fetch_key_hit) && !fetch_alloc;
  wire prefetch_reused = prefetch_fire && prefetch_merge &&
    ($onehot(prefetch_key_hit) || (same_key && fetch_alloc)) && !prefetch_alloc;
  request_state_t fetch_state, prefetch_state;
  always_comb begin
    fetch_state = NO_REQUEST;
    prefetch_state = NO_REQUEST;
    if (fetch_valid) begin
      if (fetch_fire && !fetch_merge && fetch_alloc && !fetch_full)
        fetch_state = ALLOCATE;
      else if (fetch_reused)
        fetch_state = MERGE;
      else if (!fetch_ready && !fetch_merge && fetch_full)
        fetch_state = WAIT_FOR_SLOT;
    end
    if (prefetch_valid) begin
      if (prefetch_fire && !prefetch_merge && prefetch_alloc && !prefetch_full)
        prefetch_state = ALLOCATE;
      else if (prefetch_reused)
        prefetch_state = MERGE;
      else if (prefetch_fire && prefetch_merge && same_key &&
               fetch_state == WAIT_FOR_SLOT && !prefetch_alloc && prefetch_key_hit == 0)
        prefetch_state = ACCEPTED_BY_FETCH_PRIORITY;
      else if (!prefetch_ready && !prefetch_merge && prefetch_full)
        prefetch_state = WAIT_FOR_SLOT;
    end
  end

  logic fetch_wait, prefetch_wait;
  logic wait_same_key;
  request_state_t initial_fetch_state, initial_prefetch_state;
  logic [49:0] waiting_fetch_key, waiting_prefetch_key;
  wire same_fetch_request = fetch_valid && fetch_key == waiting_fetch_key;
  wire same_prefetch_request = prefetch_valid && prefetch_key == waiting_prefetch_key;
  wire fetch_recovered = fetch_wait && same_fetch_request && fetch_state == ALLOCATE;
  wire prefetch_recovered = prefetch_wait && same_prefetch_request && prefetch_state == ALLOCATE;
  logic recovery_fetch_done, recovery_prefetch_done, recovery_same_merge;
  wire recover_fetch_done = initial_fetch_state != WAIT_FOR_SLOT || recovery_fetch_done || fetch_recovered;
  wire recover_prefetch_done = initial_prefetch_state != WAIT_FOR_SLOT ||
    recovery_prefetch_done || prefetch_recovered;
  wire simultaneous_recovery = (fetch_recovered || prefetch_recovered) &&
    recover_fetch_done && recover_prefetch_done &&
    (!wait_same_key || recovery_same_merge || (same_prefetch_request && prefetch_reused));

  always_ff @(posedge clock) begin
    if (reset || !normal_context) begin
      fetch_wait <= 1'b0;
      prefetch_wait <= 1'b0;
      recovery_fetch_done <= 1'b0;
      recovery_prefetch_done <= 1'b0;
      recovery_same_merge <= 1'b0;
    end else begin
      if (!fetch_wait && !prefetch_wait &&
          (fetch_state == WAIT_FOR_SLOT || prefetch_state == WAIT_FOR_SLOT)) begin
        initial_fetch_state <= fetch_state;
        initial_prefetch_state <= prefetch_state;
        waiting_fetch_key <= fetch_key;
        waiting_prefetch_key <= prefetch_key;
        wait_same_key <= same_key;
        recovery_fetch_done <= 1'b0;
        recovery_prefetch_done <= 1'b0;
        recovery_same_merge <= same_key &&
          (prefetch_reused || prefetch_state == ACCEPTED_BY_FETCH_PRIORITY);
      end else begin
        recovery_fetch_done <= recovery_fetch_done || fetch_recovered;
        recovery_prefetch_done <= recovery_prefetch_done || prefetch_recovered;
        recovery_same_merge <= recovery_same_merge || (wait_same_key && same_prefetch_request && prefetch_reused);
      end
      if ((!fetch_wait && !prefetch_wait) && fetch_state == WAIT_FOR_SLOT)
        fetch_wait <= 1'b1;
      else if (!same_fetch_request || fetch_fire)
        fetch_wait <= 1'b0;
      if ((!fetch_wait && !prefetch_wait) && prefetch_state == WAIT_FOR_SLOT)
        prefetch_wait <= 1'b1;
      else if (!same_prefetch_request || prefetch_fire)
        prefetch_wait <= 1'b0;
    end
  end

  always_ff @(posedge clock) begin
    if (reset) begin
      acquired <= '0;
      victim_stays_latched <= '0;
      completing_latched_victim <= 1'b0;
      completed_latched_victim <= 1'b0;
      saw_first_beat <= '0;
      first_error <= '0;
      first_denied <= '0;
      response_sample <= 1'b0;
      acquire_held <= 1'b0;
      acquire_stable <= 1'b0;
      hold_cycles <= '0;
      stalled_sources <= '0;
      unsent_victim_ok <= '0;
      acquire_victim_ok <= '0;
      completing_preissue_victim <= 1'b0;
      completed_preissue_victim <= 1'b0;
      observed_gap <= '0;
      completed_response_ok <= 1'b0;
      completed_bad_response <= 1'b0;
      completed_stall <= 1'b0;
      completed_clean <= 1'b0;
      completed_victim <= 1'b0;
      completing_stall <= 1'b0;
      completing_victim <= 1'b0;
    end else begin
      response_sample <= grant_data && grant_last && int'(grant_source) < NUM_MSHRS &&
        acquired[grant_source] && saw_first_beat[grant_source];
      if (grant_data && int'(grant_source) < NUM_MSHRS && acquired[grant_source]) begin
        if (grant_last) begin
          response_sample_source <= grant_source;
          completed_first_error <= first_error[grant_source];
          completed_last_error <= grant_corrupt;
          completed_denied <= first_denied[grant_source] || grant_denied;
          completed_errors <= {first_error[grant_source], first_denied[grant_source],
            grant_corrupt, grant_denied};
          expected_response <= {grant_payload, first_beat_payload[grant_source]};
          completed_with_gap <= observed_gap[grant_source];
          completing_stall <= stalled_sources[grant_source];
          completing_preissue_victim <= acquire_victim_ok[grant_source];
          completing_victim <= acquired_way[grant_source] != 0;
          completing_latched_victim <= victim_stays_latched[grant_source] &&
            slot_key[grant_source] == {acquired_block[grant_source], acquired_set[grant_source]} &&
            acquired_way[grant_source] == (4'b0001 << latched_slot_way[grant_source]);
          completed_prefetch <= int'(grant_source) >= FETCH_MSHRS;
          acquired[grant_source] <= 1'b0;
          saw_first_beat[grant_source] <= 1'b0;
          stalled_sources[grant_source] <= 1'b0;
        end else begin
          first_error[grant_source] <= grant_corrupt;
          first_denied[grant_source] <= grant_denied;
          first_beat_payload[grant_source] <= grant_payload;
          saw_first_beat[grant_source] <= 1'b1;
        end
      end
      for (int source = 0; source < NUM_MSHRS; source++) begin
        if (slot_alloc[source]) begin
          unsent_way[source] <= latched_slot_way[source];
          unsent_victim_ok[source] <= normal_context && !bpu_flush &&
            (!victim_selected || acquire_fire);
        end else if (!normal_context || bpu_flush || !slot_live[source] || acquired[source] ||
                     (victim_selected && !acquire_fire) || latched_slot_way[source] != unsent_way[source]) begin
          unsent_victim_ok[source] <= 1'b0;
        end
        if (acquired[source])
          victim_stays_latched[source] <= victim_stays_latched[source] && slot_live[source] &&
            slot_key[source] == {acquired_block[source], acquired_set[source]} &&
            acquired_way[source] == (4'b0001 << latched_slot_way[source]);
        if (slot_alloc[source])
          observed_gap[source] <= 1'b0;
        else if (saw_first_beat[source] && !grant_data)
          observed_gap[source] <= 1'b1;
      end
      completed_response_ok <= normal_context && response_matches &&
        slot_finish == ({{(NUM_MSHRS-1){1'b0}}, 1'b1} << response_source);
      completed_bad_response <= normal_context && response_matches && response_corrupt &&
        response_denied == completed_denied && !meta_write && !data_write;
      completed_clean <= normal_context && clean_writeback;
      completed_stall <= completing_stall;
      completed_preissue_victim <= completing_preissue_victim;
      completed_victim <= completing_victim;
      completed_latched_victim <= completing_latched_victim;
      if (response_matches) begin
        release_source <= response_source;
        released_prefetch <= completed_prefetch;
        released_errors <= completed_errors;
        released_gap <= completed_with_gap;
        released_reuse <= current_error_reuse;
      end
      if (acquire_fire && int'(acquire_source) < NUM_MSHRS) begin
        acquired[acquire_source] <= 1'b1;
        acquire_victim_ok[acquire_source] <= unsent_victim_ok[acquire_source] &&
          latched_slot_way[acquire_source] == unsent_way[acquire_source];
        acquired_block[acquire_source] <= acquire_address[47:6];
        acquired_set[acquire_source] <= slot_key[acquire_source][7:0];
        victim_stays_latched[acquire_source] <= normal_context && slot_live[acquire_source] &&
          victim_selected && victim_set == slot_key[acquire_source][7:0] &&
          slot_key[acquire_source][49:8] == acquire_address[47:6];
        acquired_way[acquire_source] <= victim_selected &&
          victim_set == slot_key[acquire_source][7:0] ? (4'b0001 << victim_way) : '0;
        saw_first_beat[acquire_source] <= 1'b0;
        stalled_sources[acquire_source] <= acquire_held && hold_cycles > 1 && acquire_stable &&
          saved_acquire == acquire_payload && $onehot(slot_valid) &&
          (!(int'(acquire_source) >= FETCH_MSHRS) || prefetch_fifo_pop);
      end
      if (normal_context && acquire_valid && !acquire_ready && $onehot(slot_valid) &&
          !prefetch_fifo_pop && !(|slot_alloc)) begin
        if (acquire_held) begin
          acquire_stable <= acquire_stable && saved_acquire == acquire_payload;
        end else begin
          saved_acquire <= acquire_payload;
          acquire_stable <= 1'b1;
        end
        acquire_held <= 1'b1;
        if (!(&hold_cycles))
          hold_cycles <= hold_cycles + 1'b1;
      end else begin
        acquire_held <= 1'b0;
        acquire_stable <= 1'b0;
        hold_cycles <= '0;
      end
    end
  end
  // Observe the entire allocation-to-release interval for MSHR-019/020.
  logic [NUM_MSHRS-1:0] retention_ok, retention_waited, retention_software, retention_touched;
  logic check_other_ways;
  logic [NUM_MSHRS-1:0] other_live;
  logic [NUM_MSHRS-1:0][1:0] other_ways;
  logic [SOURCE_WIDTH-1:0] retention_source;
  logic retained_candidate, retained_completed;
  wire retained_other_ways_ok = !check_other_ways ||
    other_ways_match(other_live & slot_live, other_ways);
  function automatic bit other_ways_match(
    input logic [NUM_MSHRS-1:0] mask,
    input logic [NUM_MSHRS-1:0][1:0] original
  );
    bit ok = 1'b1;
    for (int source = 0; source < NUM_MSHRS; source++)
      if (mask[source] && latched_slot_way[source] != original[source])
        ok = 1'b0;
    return ok;
  endfunction

  always_ff @(posedge clock) begin
    if (reset || !normal_context || bpu_flush) begin
      retention_ok <= '0;
      retention_waited <= '0;
      retention_software <= '0;
      retention_touched <= '0;
      check_other_ways <= 1'b0;
      retained_candidate <= 1'b0;
      retained_completed <= 1'b0;
    end else begin
      check_other_ways <= acquire_fire && int'(acquire_source) < NUM_MSHRS;
      if (acquire_fire && int'(acquire_source) < NUM_MSHRS) begin
        retention_source <= acquire_source;
        other_live <= slot_live & ~(NUM_MSHRS'(1) << acquire_source);
        other_ways <= latched_slot_way;
      end
      for (int source = 0; source < NUM_MSHRS; source++) begin
        if (slot_alloc[source]) begin
          retention_ok[source] <= !acquire_fire && !victim_selected;
          retention_waited[source] <= 1'b0;
          retention_software[source] <= prefetch_software_only;
          retention_touched[source] <= 1'b0;
        end else if (!slot_live[source] ||
                     (acquire_fire && int'(acquire_source) != source) ||
                     (victim_selected && !acquire_fire) ||
                     (slot_issue[source] != acquired[source]) ||
                     (check_other_ways && int'(retention_source) == source && !retained_other_ways_ok)) begin
          retention_ok[source] <= 1'b0;
        end
        if (slot_live[source] && !acquired[source] && acquire_valid && !acquire_ready &&
            int'(acquire_source) == source)
          retention_waited[source] <= 1'b1;
        if (acquired[source] && hit_touch && hit_touch_key[7:0] == acquired_set[source] &&
            hit_touch_key[49:8] != acquired_block[source])
          retention_touched[source] <= 1'b1;
      end
      if (last_beat_now) begin
        retained_candidate <= retention_ok[grant_source] && retention_waited[grant_source] &&
          slot_issue[grant_source] && acquired[grant_source] &&
          !acquire_fire && !victim_selected &&
          (int'(grant_source) < FETCH_MSHRS ||
           (retention_software[grant_source] &&
            (retention_touched[grant_source] ||
             (hit_touch && hit_touch_key[7:0] == acquired_set[grant_source] &&
              hit_touch_key[49:8] != acquired_block[grant_source])))) &&
          (!check_other_ways || retention_source != grant_source || retained_other_ways_ok);
      end
      retained_completed <= response_matches && retained_candidate && !acquire_fire && !victim_selected;
    end
  end

  wire released = !reset && normal_context && completed_response_ok &&
    !slot_valid[release_source] && !slot_finish[release_source];

  // Observe successive complete responses whose A beats were already sent.
  // B's first D beat can legally arrive on the same edge as A's SRAM write.
  function automatic bit uniform_response(input logic [3:0] flags);
    return flags inside {4'b0000, 4'b1010, 4'b1111};
  endfunction

  function automatic response_kind_t response_kind(input logic [3:0] flags);
    case (flags)
      4'b1010: return HARDWARE_ERROR;
      4'b1111: return ACCESS_FAULT;
      default: return NO_ERROR;
    endcase
  endfunction

  wire checked_response = response_matches && slot_finish == finish_mask &&
    (clean_writeback || (response_corrupt && !meta_write && !data_write &&
     response_corrupt == (completed_errors[3] || completed_errors[1]) &&
     response_denied == (completed_errors[2] || completed_errors[0]) &&
     response_payload == expected_response));
  logic previous_tail, valid_predecessor, pair_first_beat;
  logic [SOURCE_WIDTH-1:0] previous_tail_source, pair_source;
  logic predecessor_release_pending, predecessor_released;
  logic pair_release_pending, pair_predecessor_released;
  logic [SOURCE_WIDTH-1:0] pair_predecessor_source;
  logic [NUM_MSHRS-1:0] inflight_at_tail;
  logic [1:0] d_gap, pair_gap, completed_pair_gap;
  logic [49:0] previous_key, pair_key;
  logic [511:0] previous_payload, pair_payload;
  response_kind_t previous_kind, pair_kind, completed_pair_first, completed_pair_second;
  logic completed_pair;
  wire predecessor_releases_now = predecessor_release_pending && released &&
    release_source == previous_tail_source;
  wire pair_first_now = grant_data && !grant_last && int'(grant_source) < NUM_MSHRS &&
    (previous_tail ? (checked_response && uniform_response(completed_errors)) : valid_predecessor) &&
    inflight_at_tail[grant_source] && grant_source != previous_tail_source && acquired[grant_source];
  always_ff @(posedge clock) begin
    if (reset || !normal_context || bpu_flush) begin
      previous_tail <= 1'b0;
      valid_predecessor <= 1'b0;
      pair_first_beat <= 1'b0;
      predecessor_release_pending <= 1'b0;
      predecessor_released <= 1'b0;
      pair_release_pending <= 1'b0;
      pair_predecessor_released <= 1'b0;
      completed_pair <= 1'b0;
      d_gap <= '0;
    end else begin
      previous_tail <= grant_data && grant_last;
      completed_pair <= 1'b0;
      if (grant_data && grant_last) begin
        previous_tail_source <= grant_source;
        inflight_at_tail <= acquired;
        d_gap <= '0;
      end else if (!grant_data && d_gap < 2)
        d_gap <= d_gap + 1'b1;

      if (previous_tail) begin
        valid_predecessor <= checked_response && uniform_response(completed_errors) && !grant_data;
        predecessor_release_pending <= checked_response && uniform_response(completed_errors);
        predecessor_released <= 1'b0;
        previous_key <= {response_block, response_set};
        previous_payload <= response_payload;
        previous_kind <= response_kind(completed_errors);
      end else if (grant_data) begin
        valid_predecessor <= 1'b0;
      end
      // The former request must leave its slot on the edge after its finish
      // indication. The next first beat may already be in flight on that edge.
      if (!previous_tail && predecessor_release_pending) begin
        predecessor_release_pending <= 1'b0;
        predecessor_released <= predecessor_releases_now;
      end

      if (grant_data && !grant_last) begin
        pair_first_beat <= pair_first_now && (!pair_first_beat || previous_tail);
        pair_release_pending <= pair_first_now && previous_tail;
        pair_predecessor_source <= previous_tail_source;
        pair_predecessor_released <= !previous_tail && (predecessor_released || predecessor_releases_now);
        pair_source <= grant_source;
        pair_gap <= d_gap;
        pair_key <= previous_tail ? {response_block, response_set} : previous_key;
        pair_payload <= previous_tail ? response_payload : previous_payload;
        pair_kind <= previous_tail ? response_kind(completed_errors) : previous_kind;
      end else if (pair_release_pending) begin
        pair_release_pending <= 1'b0;
        pair_predecessor_released <= released && release_source == pair_predecessor_source;
      end
      if (previous_tail) begin
        completed_pair <= pair_first_beat && pair_predecessor_released && pair_source == response_source &&
          checked_response && uniform_response(completed_errors) &&
          pair_key != {response_block, response_set} && pair_payload != response_payload;
        completed_pair_gap <= pair_gap;
        completed_pair_first <= pair_kind;
        completed_pair_second <= response_kind(completed_errors);
        if (!(grant_data && !grant_last))
          pair_first_beat <= 1'b0;
      end
    end
  end

  // Fence cancels all MSHRs while redirect cancels only Prefetch MSHRs.
  // Already issued entries continue to accept D beats until their own release.
  localparam logic [NUM_MSHRS-1:0] FETCH_SOURCES = (1 << FETCH_MSHRS) - 1;
  typedef enum logic [2:0] {NO_CANCEL, ONE_FETCH, MULTI_FETCH,
    ONE_PREFETCH, MULTI_PREFETCH, MIXED_POOL} cancelled_pool_t;
  typedef enum logic [1:0] {NO_REDIRECT, BEFORE_LAST_BEAT, REDIRECT_ON_LAST_BEAT,
    IN_REFILL_WINDOW} redirect_window_t;
  logic fence_seen, redirect_seen;
  cancelled_pool_t cancelled_pool;
  logic [NUM_MSHRS-1:0] fence_inflight, fence_complete;
  logic fence_first_prefetch;
  redirect_window_t redirected [NUM_MSHRS], completed_redirect;
  logic [NUM_MSHRS-1:0] redirect_had_first_beat;
  logic redirect_partial_return;
  logic redirect_refill_completed, redirect_response_checked, redirect_source_prefetch;
  logic [SOURCE_WIDTH-1:0] redirect_release_source;
  logic fence_group_clean;
  wire [NUM_MSHRS-1:0] live_inflight = acquired & slot_live;
  wire no_fence_tail_collision = !(grant_data && grant_last &&
    int'(grant_source) < NUM_MSHRS && live_inflight[grant_source]);
  wire [NUM_MSHRS-1:0] fence_released = fence_complete & ~slot_valid;
  wire all_fence_released = fence_inflight != 0 && fence_released == fence_inflight &&
    !(|(slot_finish & fence_inflight)) && fence_group_clean;
  wire finishing_source = response_sample && response_source == response_sample_source &&
    int'(response_source) < NUM_MSHRS &&
    slot_finish == finish_mask;
  wire clean_tail = completed_errors == 0;
  wire no_write = !meta_write && !data_write;
  assign last_beat_now = grant_data && grant_last && int'(grant_source) < NUM_MSHRS;
  wire [NUM_MSHRS-1:0] unsent_slots = slot_live & ~acquired;
  logic [NUM_MSHRS-1:0] cancelled_unsent;
  logic unsent_fetch_full, unsent_prefetch_full;
  logic unsent_cancel_redirect, unsent_selected, unsent_a_ready;
  logic unsent_selected_prefetch;
  origin_t unsent_selected_origin;
  logic tracked_unsent_fetch;
  logic tracked_fetch_stalled;
  logic [SOURCE_WIDTH-1:0] tracked_fetch_source;
  logic [SOURCE_WIDTH+49:0] tracked_fetch_payload;
  wire acquired_redirect = redirect && !fencei && !redirect_seen && acquire_fire &&
    int'(acquire_source) < FETCH_MSHRS && unsent_slots[acquire_source] &&
    acquire_held && acquire_stable && acquire_payload == saved_acquire;

  // Each cancelled source remains occupied and invisible to matching until
  // its own checked finish. A still occupied source must not be allocated again.
  wire [NUM_MSHRS-1:0] fence_pending_release = fence_inflight & ~fence_complete;
  wire fence_sources_ok = (slot_valid & fence_pending_release) == fence_pending_release &&
    !(|(slot_live & fence_inflight)) && slot_finish == (finishing_source ? finish_mask : '0) &&
    !(|(slot_alloc & fence_inflight));

  always_ff @(posedge clock) begin
    if (reset) begin
      fence_seen <= 1'b0;
      redirect_seen <= 1'b0;
      fence_inflight <= '0;
      fence_complete <= '0;
      fence_group_clean <= 1'b0;
      cancelled_pool <= NO_CANCEL;
      redirected <= '{default: NO_REDIRECT};
      redirect_had_first_beat <= '0;
      redirect_response_checked <= 1'b0;
      redirect_refill_completed <= 1'b0;
      cancelled_unsent <= '0;
      tracked_unsent_fetch <= 1'b0;
      tracked_fetch_stalled <= 1'b0;
    end else begin
      fence_seen <= fencei;
      redirect_seen <= redirect;
      redirect_refill_completed <= 1'b0;
      redirect_response_checked <= 1'b0;
      cancelled_unsent <= '0;
      if (all_fence_released) begin
        fence_inflight <= '0;
        fence_complete <= '0;
      end
      if (fencei && !fence_seen) begin
        fence_inflight <= no_fence_tail_collision ? live_inflight : '0;
        fence_complete <= '0;
        fence_group_clean <= 1'b1;
        if ((|(live_inflight & FETCH_SOURCES)) && (|(live_inflight & ~FETCH_SOURCES)))
          cancelled_pool <= MIXED_POOL;
        else if (|(live_inflight & FETCH_SOURCES))
          cancelled_pool <= $onehot(live_inflight) ? ONE_FETCH : MULTI_FETCH;
        else if (|(live_inflight & ~FETCH_SOURCES))
          cancelled_pool <= $onehot(live_inflight) ? ONE_PREFETCH : MULTI_PREFETCH;
        else
          cancelled_pool <= NO_CANCEL;
      end else if (fence_inflight != 0 && !all_fence_released) begin
        fence_group_clean <= fence_group_clean && fence_sources_ok && !redirect && !wfi;
        if (response_sample && fence_inflight[response_sample_source]) begin
          fence_group_clean <= fence_group_clean && fence_sources_ok && !redirect && !wfi &&
            finishing_source && clean_tail && no_write && !response_valid &&
            !fence_complete[response_sample_source] &&
            slot_key[response_sample_source] ==
              {acquired_block[response_sample_source], acquired_set[response_sample_source]};
          fence_complete[response_sample_source] <= 1'b1;
          if (fence_complete == 0)
            fence_first_prefetch <= int'(response_sample_source) >= FETCH_MSHRS;
        end
      end

      if ((fencei && !fence_seen) || (redirect && !redirect_seen && !fencei)) begin
        if (!acquire_fire || !fencei) begin
          cancelled_unsent <= fencei ? unsent_slots : (unsent_slots & ~FETCH_SOURCES);
          unsent_fetch_full <= !(|((~slot_valid) & FETCH_SOURCES));
          unsent_prefetch_full <= !(|((~slot_valid) & ~FETCH_SOURCES));
          unsent_cancel_redirect <= !fencei;
          unsent_a_ready <= acquire_ready;
          unsent_selected <= acquire_held && acquire_stable &&
            int'(saved_acquire[SOURCE_WIDTH+49:50]) < NUM_MSHRS &&
            unsent_slots[saved_acquire[SOURCE_WIDTH+49:50]] && !acquire_fire;
          unsent_selected_prefetch <= int'(saved_acquire[SOURCE_WIDTH+49:50]) >= FETCH_MSHRS;
          if (int'(saved_acquire[SOURCE_WIDTH+49:50]) < NUM_MSHRS)
            unsent_selected_origin <= origin[saved_acquire[SOURCE_WIDTH+49:50]];
        end
      end
      if (fencei || (tracked_unsent_fetch &&
          (!slot_live[tracked_fetch_source] ||
           !acquire_valid || acquire_payload != tracked_fetch_payload || acquire_fire))) begin
        tracked_unsent_fetch <= 1'b0;
      end else if (redirect && !redirect_seen && acquire_valid && !acquire_ready &&
          int'(acquire_source) < FETCH_MSHRS && unsent_slots[acquire_source]) begin
        tracked_unsent_fetch <= 1'b1;
        tracked_fetch_stalled <= 1'b0;
        tracked_fetch_source <= acquire_source;
        tracked_fetch_payload <= acquire_payload;
      end else if (tracked_unsent_fetch && !redirect && acquire_valid && !acquire_ready) begin
        tracked_fetch_stalled <= 1'b1;
      end

      for (int source = 0; source < NUM_MSHRS; source++) begin
        if (fencei || slot_alloc[source] || !slot_valid[source]) begin
          redirected[source] <= NO_REDIRECT;
          redirect_had_first_beat[source] <= 1'b0;
        end else if (redirect && !redirect_seen && acquired[source] && slot_live[source]) begin
          redirected[source] <= last_beat_now && int'(grant_source) == source
            ? REDIRECT_ON_LAST_BEAT : BEFORE_LAST_BEAT;
          redirect_had_first_beat[source] <= saw_first_beat[source];
        end
      end
      if (finishing_source && !fencei && clean_tail &&
          (redirected[response_source] != NO_REDIRECT ||
           (redirect && !redirect_seen && slot_live[response_source]))) begin
        completed_redirect <= redirect && !redirect_seen && slot_live[response_source]
          ? IN_REFILL_WINDOW : redirected[response_source];
        redirect_source_prefetch <= int'(response_source) >= FETCH_MSHRS;
        redirect_partial_return <= redirect_had_first_beat[response_source];
        redirect_release_source <= response_source;
        redirect_response_checked <= 1'b1;
        if (!redirect && int'(response_source) < FETCH_MSHRS) begin
          redirect_refill_completed <= clean_writeback;
          redirect_response_checked <= clean_writeback;
        end else if (redirect && slot_live[response_source]) begin
          redirect_response_checked <= response_matches && response_payload == expected_response &&
            !response_corrupt && !response_denied && no_write;
        end else begin
          redirect_response_checked <= !response_valid && no_write;
        end
      end
    end
  end

  wire cancelled_slots_released = !reset && cancelled_unsent != 0 &&
    !(|(slot_valid & cancelled_unsent)) && !(|(slot_finish & cancelled_unsent)) &&
    (!acquire_fire || !cancelled_unsent[acquire_source]);

  // Observe the full backpressure-to-ready window. A source belongs to the
  // cancelled generation until a real allocation starts a new one.
  typedef enum logic [1:0] {FENCE_STALL_IDLE, FENCE_STALL_CLEAR, FENCE_STALL_WAIT_READY}
    fence_stall_state_t;
  fence_stall_state_t fence_stall_state;
  logic prior_acquire_stall;
  logic fence_stall_fetch, fence_stall_prefetch;
  logic fence_stall_fetch_full, fence_stall_prefetch_full;
  logic [NUM_MSHRS-1:0] fence_stall_unsent, fence_stall_sent;
  wire [NUM_MSHRS-1:0] prefetch_sources = ~FETCH_SOURCES;
  wire cancelling_stalled_fetch = |(unsent_slots & FETCH_SOURCES);
  wire cancelling_stalled_prefetch = |(unsent_slots & prefetch_sources) && !prefetch_fifo_empty;
  wire [NUM_MSHRS-1:0] cancelling_pools =
    ({NUM_MSHRS{cancelling_stalled_fetch}} & FETCH_SOURCES) |
    ({NUM_MSHRS{cancelling_stalled_prefetch}} & prefetch_sources);
  wire fence_stall_stale_acquire = acquire_valid && int'(acquire_source) < NUM_MSHRS &&
    fence_stall_unsent[acquire_source];
  wire fence_stall_observation = !reset && !redirect && !bpu_flush && !wfi &&
    !last_beat_now && !(|slot_finish);
  wire fence_stall_retained_sent = (slot_valid & fence_stall_sent) == fence_stall_sent &&
    !(|(slot_live & fence_stall_sent)) && !(|(slot_alloc & fence_stall_sent));
  wire fence_stall_no_old_revival = !(|(fence_stall_unsent & slot_valid & ~slot_alloc)) &&
    !fence_stall_stale_acquire;
  wire fence_stall_clear_ok = fence_stall_state != FENCE_STALL_CLEAR ||
    (!(|slot_alloc) && (!fence_stall_prefetch || prefetch_fifo_empty));
  wire fence_stall_ready = fence_stall_state != FENCE_STALL_IDLE &&
    fence_stall_observation && fence_stall_retained_sent && fence_stall_no_old_revival &&
    fence_stall_clear_ok && !fencei && acquire_ready;

  always_ff @(posedge clock) begin
    prior_acquire_stall <= fence_stall_observation && !fencei && !acquire_ready;
    if (!fence_stall_observation) begin
      fence_stall_state <= FENCE_STALL_IDLE;
      fence_stall_unsent <= '0;
      fence_stall_sent <= '0;
    end else if (fencei && !fence_seen) begin
      fence_stall_state <= FENCE_STALL_IDLE;
      if (prior_acquire_stall && !acquire_ready && !acquire_valid &&
          !(|slot_alloc) && cancelling_pools != 0) begin
        fence_stall_fetch <= cancelling_stalled_fetch;
        fence_stall_prefetch <= cancelling_stalled_prefetch;
        fence_stall_fetch_full <= (slot_valid & FETCH_SOURCES) == FETCH_SOURCES;
        fence_stall_prefetch_full <= (slot_valid & prefetch_sources) == prefetch_sources;
        fence_stall_unsent <= unsent_slots & cancelling_pools;
        fence_stall_sent <= slot_live & acquired & cancelling_pools;
        fence_stall_state <= FENCE_STALL_CLEAR;
      end
    end else if (fence_stall_state != FENCE_STALL_IDLE) begin
      fence_stall_unsent <= fence_stall_unsent & ~slot_alloc;
      if (!fence_stall_retained_sent || !fence_stall_no_old_revival ||
          !fence_stall_clear_ok || fence_stall_ready)
        fence_stall_state <= FENCE_STALL_IDLE;
      else
        fence_stall_state <= FENCE_STALL_WAIT_READY;
    end
  end

  // FENCEI-011/012: ready rises on the fence edge itself. The old A
  // candidate must be tracked by its source and key even with sent slots live.
  typedef enum logic [2:0] {
    READY_FENCE_IDLE, READY_FENCE_CLEAR, READY_FENCE_ALLOC,
    READY_FENCE_SEND, READY_FENCE_RESPONSE, READY_FENCE_RELEASE
  } ready_fence_state_t;
  ready_fence_state_t ready_fence_state;
  logic ready_fence_prior_stall, ready_fence_prefetch, ready_fence_background;
  logic ready_fence_old_generation, ready_fence_pass;
  logic [SOURCE_WIDTH-1:0] ready_fence_prior_source, ready_fence_old_source, ready_fence_new_source;
  logic [49:0] ready_fence_prior_key, ready_fence_new_key;
  logic [NUM_MSHRS-1:0] ready_fence_sent;
  wire ready_fence_context = !reset && !redirect && !bpu_flush && !wfi;
  wire ready_fence_prior_prefetch = int'(ready_fence_prior_source) >= FETCH_MSHRS;
  wire ready_fence_stale_a = ready_fence_old_generation &&
    acquire_valid && acquire_source == ready_fence_old_source;
  wire [NUM_MSHRS-1:0] ready_fence_new_alloc = slot_alloc &
    (ready_fence_prefetch ? ~FETCH_SOURCES : FETCH_SOURCES);

  always_ff @(posedge clock) begin
    ready_fence_prior_stall <= ready_fence_context && !fencei &&
      acquire_valid && !acquire_ready && int'(acquire_source) < NUM_MSHRS &&
      unsent_slots[acquire_source] && slot_key[acquire_source][49:8] == acquire_address[47:6] &&
      (int'(acquire_source) < FETCH_MSHRS || (!prefetch_fifo_empty && fifo_out == 4'(acquire_source)));
    if (acquire_valid && int'(acquire_source) < NUM_MSHRS) begin
      ready_fence_prior_source <= acquire_source;
      ready_fence_prior_key <= slot_key[acquire_source];
    end
    ready_fence_pass <= 1'b0;
    if (!ready_fence_context) begin
      ready_fence_state <= READY_FENCE_IDLE;
      ready_fence_old_generation <= 1'b0;
    end else if (fencei && !fence_seen) begin
      ready_fence_state <= READY_FENCE_IDLE;
      ready_fence_old_generation <= 1'b0;
      if (ready_fence_prior_stall && acquire_ready && !acquire_valid &&
          !victim_selected && !prefetch_fifo_pop && !(|slot_alloc) && !(|slot_finish) &&
          !last_beat_now && unsent_slots[ready_fence_prior_source] &&
          slot_key[ready_fence_prior_source] == ready_fence_prior_key &&
          (!ready_fence_prior_prefetch ||
           (!prefetch_fifo_empty && fifo_out == 4'(ready_fence_prior_source)))) begin
        ready_fence_state <= READY_FENCE_CLEAR;
        ready_fence_old_source <= ready_fence_prior_source;
        ready_fence_old_generation <= 1'b1;
        ready_fence_prefetch <= ready_fence_prior_prefetch;
        ready_fence_sent <= slot_valid & acquired;
        ready_fence_background <= |(slot_valid & acquired);
      end
    end else if (ready_fence_state != READY_FENCE_IDLE) begin
      if (slot_alloc[ready_fence_old_source])
        ready_fence_old_generation <= 1'b0;
      if (ready_fence_stale_a ||
          (ready_fence_old_generation && slot_valid[ready_fence_old_source])) begin
        ready_fence_state <= READY_FENCE_IDLE;
      end else if (ready_fence_state inside {READY_FENCE_CLEAR, READY_FENCE_ALLOC}) begin
        if (ready_fence_state == READY_FENCE_CLEAR &&
            (slot_live[ready_fence_old_source] || slot_finish[ready_fence_old_source] ||
             (slot_valid & ready_fence_sent) != ready_fence_sent ||
             |(slot_live & ready_fence_sent) ||
             (ready_fence_prefetch && !prefetch_fifo_empty))) begin
          ready_fence_state <= READY_FENCE_IDLE;
        end else if (!fencei && $onehot(ready_fence_new_alloc)) begin
          for (int source = 0; source < NUM_MSHRS; source++) begin
            if (ready_fence_new_alloc[source])
              ready_fence_new_source <= SOURCE_WIDTH'(source);
          end
          ready_fence_state <= READY_FENCE_SEND;
        end else begin
          ready_fence_state <= READY_FENCE_ALLOC;
        end
      end else begin
        case (ready_fence_state)
          READY_FENCE_SEND: begin
            if (!slot_live[ready_fence_new_source])
              ready_fence_state <= READY_FENCE_IDLE;
            else if (acquire_fire && acquire_source == ready_fence_new_source &&
                     slot_key[ready_fence_new_source][49:8] == acquire_address[47:6]) begin
              ready_fence_new_key <= slot_key[ready_fence_new_source];
              ready_fence_state <= READY_FENCE_RESPONSE;
            end
          end
          READY_FENCE_RESPONSE: begin
            if (!slot_live[ready_fence_new_source] || slot_alloc[ready_fence_new_source])
              ready_fence_state <= READY_FENCE_IDLE;
            else if (clean_writeback && response_source == ready_fence_new_source &&
                     {response_block, response_set} == ready_fence_new_key &&
                     slot_finish[ready_fence_new_source])
              ready_fence_state <= READY_FENCE_RELEASE;
          end
          READY_FENCE_RELEASE: begin
            ready_fence_pass <= !slot_valid[ready_fence_new_source] &&
              !slot_finish[ready_fence_new_source];
            ready_fence_state <= READY_FENCE_IDLE;
          end
          default: ready_fence_state <= READY_FENCE_IDLE;
        endcase
      end
    end
  end

  wire unsent_fetch_reissued = tracked_unsent_fetch && tracked_fetch_stalled && acquire_fire &&
    acquire_source == tracked_fetch_source && acquire_payload == tracked_fetch_payload && !redirect;

  logic [NUM_MSHRS-1:0] reusable_source, observed_reuse;
  logic [NUM_MSHRS-1:0][1:0] released_idle, reuse_gap;
  logic [NUM_MSHRS-1:0][49:0] finished_key;
  logic [NUM_MSHRS-1:0][3:0] finished_way;
  logic [NUM_MSHRS-1:0][511:0] finished_payload;
  response_kind_t released_error [NUM_MSHRS], reallocated_after_error [NUM_MSHRS];
  logic [NUM_MSHRS-1:0][49:0] finished_error_key;
  logic checked_bad_predecessor;
  logic [NUM_MSHRS-1:0] previous_alloc, reused_immediate;
  logic reused_changed_way, completed_reused_source, reused_distinct_data, reused_sent_immediately;
  logic [1:0] completed_reuse_gap;
  logic held_fence_fetch, held_fence_prefetch;
  logic [49:0] held_fence_fetch_key, held_fence_prefetch_key;
  function automatic logic distinct_payloads(input logic [511:0] old_line, new_line);
    return old_line[255:0] != old_line[511:256] && new_line[255:0] != new_line[511:256] &&
      old_line[255:0] != new_line[255:0] && old_line[255:0] != new_line[511:256] &&
      old_line[511:256] != new_line[255:0] && old_line[511:256] != new_line[511:256];
  endfunction

  // Count only a newly allocated generation following a checked error
  // release. A recurring source ID by itself cannot establish this sequence.
  assign current_error_reuse =
    normal_context && !bpu_flush && clean_writeback &&
    finished_error_key[response_source] != {response_block, response_set} &&
    distinct_payloads(finished_payload[response_source], expected_response)
      ? reallocated_after_error[response_source] : NO_ERROR;

  always_ff @(posedge clock) begin
    if (reset || !normal_context || bpu_flush) begin
      reusable_source <= '0;
      released_error <= '{default: NO_ERROR};
      reallocated_after_error <= '{default: NO_ERROR};
      observed_reuse <= '0;
      previous_alloc <= '0;
      reused_immediate <= '0;
      completed_reused_source <= 1'b0;
      checked_bad_predecessor <= 1'b0;
    end else begin
      completed_reused_source <= 1'b0;
      previous_alloc <= slot_alloc;
      checked_bad_predecessor <= checked_response && response_corrupt &&
        uniform_response(completed_errors);
      if (acquire_fire && int'(acquire_source) < NUM_MSHRS)
        reused_immediate[acquire_source] <= previous_alloc[acquire_source] &&
          $onehot(slot_valid) && (int'(acquire_source) < FETCH_MSHRS || prefetch_fifo_pop);
      for (int source = 0; source < NUM_MSHRS; source++) begin
        if (released && int'(release_source) == source && checked_bad_predecessor) begin
          finished_error_key[source] <= {acquired_block[source], acquired_set[source]};
          if (slot_alloc[source]) begin
            reallocated_after_error[source] <= response_kind(released_errors);
            released_error[source] <= NO_ERROR;
          end else begin
            released_error[source] <= response_kind(released_errors);
          end
        end else if (slot_alloc[source]) begin
          reallocated_after_error[source] <= released_error[source];
          released_error[source] <= NO_ERROR;
        end

        if (released && int'(release_source) == source && completed_clean) begin
          reusable_source[source] <= !slot_alloc[source];
          released_idle[source] <= 1;
          finished_key[source] <= {acquired_block[source], acquired_set[source]};
          finished_way[source] <= acquired_way[source];
          if (slot_alloc[source]) begin
            observed_reuse[source] <= 1'b1;
            reuse_gap[source] <= 0;
          end
        end else if (slot_alloc[source]) begin
          reusable_source[source] <= 1'b0;
          observed_reuse[source] <= reusable_source[source];
          reuse_gap[source] <= released_idle[source];
        end else if (reusable_source[source] && released_idle[source] < 3) begin
          released_idle[source] <= released_idle[source] + 1'b1;
        end
      end
      if (checked_response) begin
        completed_reused_source <= observed_reuse[response_source] &&
          finished_key[response_source] != {response_block, response_set};
        completed_reuse_gap <= reuse_gap[response_source];
        reused_changed_way <= finished_way[response_source] != response_way;
        reused_sent_immediately <= reused_immediate[response_source];
        reused_distinct_data <= distinct_payloads(finished_payload[response_source], expected_response);
        finished_payload[response_source] <= expected_response;
      end
    end
    if (reset || redirect || bpu_flush || wfi) begin
      held_fence_fetch <= 1'b0;
      held_fence_prefetch <= 1'b0;
    end else if (fencei) begin
      held_fence_fetch <= fetch_valid && !fetch_ready && !fetch_alloc &&
        fetch_key_hit == 0 && (|(~slot_valid & FETCH_SOURCES));
      held_fence_prefetch <= prefetch_valid && !prefetch_ready && !prefetch_alloc &&
        prefetch_key_hit == 0 && !same_key && (|(~slot_valid & ~FETCH_SOURCES));
      held_fence_fetch_key <= fetch_key;
      held_fence_prefetch_key <= prefetch_key;
    end else begin
      if (!fetch_valid || fetch_key != held_fence_fetch_key || fetch_fire)
        held_fence_fetch <= 1'b0;
      if (!prefetch_valid || prefetch_key != held_fence_prefetch_key || prefetch_fire)
        held_fence_prefetch <= 1'b0;
    end
  end

  logic [FETCH_MSHRS-1:0] new_prefetch_reused_fetch, new_main_reused_fetch;
  logic [FETCH_MSHRS-1:0] pf_peer_match;
  always_comb begin
    for (int source = 0; source < FETCH_MSHRS; source++)
      pf_peer_match[source] = prefetch_key_hit[source] && redirected[source] == BEFORE_LAST_BEAT;
  end
  wire prior_fetch_return = !reset && normal_context && !bpu_flush && clean_writeback &&
    int'(response_source) < FETCH_MSHRS && redirected[response_source] == BEFORE_LAST_BEAT;
  wire new_fetch_matches_old_return = redirected_main_matches_response &&
    redirected_main_key == {response_block, response_set};
  wire [FETCH_MSHRS-1:0] fetch_response_onehot = FETCH_MSHRS'(1) << response_source;
  wire reused_by_new_prefetch = |(new_prefetch_reused_fetch & fetch_response_onehot);
  wire reused_by_new_main = |(new_main_reused_fetch & fetch_response_onehot);
  always_ff @(posedge clock) begin
    if (reset || !normal_context || bpu_flush) begin
      new_prefetch_reused_fetch <= '0;
      new_main_reused_fetch <= '0;
    end else begin
      for (int source = 0; source < FETCH_MSHRS; source++) begin
        if (slot_alloc[source] || slot_finish[source]) begin
          new_prefetch_reused_fetch[source] <= 1'b0;
          new_main_reused_fetch[source] <= 1'b0;
        end else begin
          if (prefetch_reused && $onehot(prefetch_key_hit) && pf_peer_match[source])
            new_prefetch_reused_fetch[source] <= 1'b1;
          if (fetch_reused && fetch_key_hit[source] && redirected[source] == BEFORE_LAST_BEAT)
            new_main_reused_fetch[source] <= 1'b1;
        end
      end
    end
  end

  // REDIR-023..026: enroll the new lookup in the generation of the old,
  // already issued Fetch MSHR. Retire the sample at the matching IFU handshake.
  typedef enum logic [2:0] {
    NO_REUSE, SUPPRESSED_PREFETCH, UPDATED_QUEUE, FIRST_MAIN_MISS, WAITED_FOR_RETURN
  } redirect_reuse_t;
  logic [FETCH_MSHRS-1:0] reuse_query, reuse_main, reuse_bad, reuse_returned, reuse_delivered;
  logic [FETCH_MSHRS-1:0] reuse_pf_sent, reuse_fetch_sent;
  logic [FETCH_MSHRS-1:0][56:0] reuse_owner;
  logic [FETCH_MSHRS-1:0][49:0] reuse_key;
  logic [FETCH_MSHRS-1:0][5:0] reuse_size;
  logic [FETCH_MSHRS-1:0][511:0] reuse_data;
  logic [FETCH_MSHRS-1:0][31:0] reuse_rvc;
  logic [FETCH_MSHRS-1:0][3:0] reuse_way;
  logic [FETCH_MSHRS-1:0] reuse_target_a, reuse_target_pf, reuse_target_fetch;
  redirect_reuse_t reuse_case[FETCH_MSHRS];
  redirect_reuse_t checked_reuse;
  wire reuse_context = !reset && normal_context && !bpu_flush && prefetch_enabled;

  function automatic bit reuse_payload_matches(
    input logic [511:0] expected,
    input logic [31:0] rvc,
    input logic [4:0] offset,
    input logic [5:0] length
  );
    logic [31:0] valid_range;
    bit payload_ok;
    valid_range = 32'hffffffff >> (32 - int'(length));
    payload_ok = length != 0 && int'(offset) + int'(length) <= 32 &&
      main_delivery_size == length &&
      main_delivery_ranges == {valid_range, valid_range, (rvc >> offset) & valid_range};
    for (int index = 0; index < 32; index++)
      if (index >= int'(offset) && index < int'(offset) + int'(length))
        payload_ok &= main_delivery_data[16 * index +: 16] == expected[16 * index +: 16];
    return payload_ok;
  endfunction

  always_comb begin
    checked_reuse = NO_REUSE;
    for (int source = 0; source < FETCH_MSHRS; source++) begin
      reuse_target_a[source] = acquire_fire && int'(acquire_source) < NUM_MSHRS &&
        {acquire_address[47:6], slot_key[acquire_source][7:0]} == reuse_key[source];
      reuse_target_pf[source] = prefetch_fire && prefetch_key == reuse_key[source];
      reuse_target_fetch[source] = fetch_fire && fetch_key == reuse_key[source];
      if (reuse_context && reuse_returned[source] && reuse_main[source] && !reuse_bad[source] &&
          !(reuse_target_a[source] || reuse_target_pf[source] || reuse_target_fetch[source]) &&
          main_delivery_fire && main_delivery_owner == reuse_owner[source] &&
          main_delivery_address == {reuse_key[source][49:8], reuse_owner[source][4:0], 1'b0} &&
          reuse_payload_matches(reuse_data[source], reuse_rvc[source],
            reuse_owner[source][4:0], reuse_size[source]))
        checked_reuse = reuse_case[source];
    end
  end

  always_ff @(posedge clock) begin
    if (!reuse_context) begin
      reuse_query <= '0;
      reuse_main <= '0;
      reuse_bad <= '0;
      reuse_returned <= '0;
      reuse_delivered <= '0;
      reuse_pf_sent <= '0;
      reuse_fetch_sent <= '0;
    end else begin
      for (int source = 0; source < FETCH_MSHRS; source++) begin
        automatic bit target_pf = reuse_target_pf[source];
        automatic bit target_fetch = reuse_target_fetch[source];
        automatic bit owner_accept = main_single_accept &&
          main_request_owner == reuse_owner[source] && main_request_key == reuse_key[source];
        automatic bit owner_output = main_delivery_valid && main_delivery_owner == reuse_owner[source];
        // A new acceptance of this FTQ/PC identity starts a distinct request.
        if (main_accept && main_request_owner == reuse_owner[source])
          reuse_delivered[source] <= 1'b0;
        if (reuse_delivered[source] && owner_output)
          assert (!main_delivery_fire) else $error("Duplicate ICache delivery after redirect reuse");
        if (redirect_query && acquired[source] && slot_live[source] &&
            redirected[source] == BEFORE_LAST_BEAT &&
            redirect_query_key == {acquired_block[source], acquired_set[source]}) begin
          reuse_query[source] <= 1'b1;
          reuse_returned[source] <= 1'b0;
          reuse_delivered[source] <= 1'b0;
          reuse_owner[source] <= redirect_query_owner;
          reuse_key[source] <= redirect_query_key;
          reuse_main[source] <= 1'b0;
          reuse_bad[source] <= reuse_query[source];
          reuse_pf_sent[source] <= 1'b0;
          reuse_fetch_sent[source] <= 1'b0;
        end else if (reuse_query[source] || reuse_returned[source]) begin
          if (owner_accept) begin
            reuse_main[source] <= 1'b1;
            reuse_size[source] <= main_request_size;
            if (reuse_main[source] ||
                (reuse_returned[source] && (main_request_way != reuse_way[source] ||
                 main_request_rvc != reuse_rvc[source] ||
                 main_request_code != (^{reuse_key[source][49:14], reuse_rvc[source]}))))
              reuse_bad[source] <= 1'b1;
          end
          if (target_pf)
            reuse_pf_sent[source] <= 1'b1;
          if (target_fetch)
            reuse_fetch_sent[source] <= 1'b1;
          if (reuse_target_a[source] || (owner_output && !reuse_returned[source]) ||
              (target_pf && (reuse_returned[source] || reuse_pf_sent[source] ||
               !prefetch_reused || !prefetch_key_hit[source])) ||
              (target_fetch && (reuse_returned[source] || reuse_fetch_sent[source] ||
               !fetch_reused || !fetch_key_hit[source])))
            reuse_bad[source] <= 1'b1;
          if (reuse_query[source] && slot_finish[source]) begin
            reuse_query[source] <= 1'b0;
            if (prior_fetch_return && int'(response_source) == source) begin
              reuse_data[source] <= expected_response;
              reuse_rvc[source] <= expected_rvc;
              reuse_way[source] <= response_way;
              reuse_returned[source] <= 1'b1;
              if (!reuse_pf_sent[source] && !target_pf && redirected_pf_first_cycle &&
                  redirected_pf_matches_response && !redirected_pf_sent)
                reuse_case[source] <= SUPPRESSED_PREFETCH;
              else if (reuse_pf_sent[source] && !reuse_main[source] &&
                       !owner_accept && redirected_way_owner_valid &&
                       redirected_way_owner == reuse_owner[source] && !target_fetch)
                reuse_case[source] <= UPDATED_QUEUE;
              else if (reuse_pf_sent[source] && reuse_main[source] && new_fetch_matches_old_return &&
                       (reuse_fetch_sent[source] || redirected_main_first_cycle))
                reuse_case[source] <= reuse_fetch_sent[source] ? WAITED_FOR_RETURN : FIRST_MAIN_MISS;
              else
                reuse_case[source] <= NO_REUSE;
            end
          end
          if (reuse_returned[source] && owner_output && main_delivery_fire) begin
            reuse_returned[source] <= 1'b0;
            reuse_delivered[source] <= reuse_case[source] != NO_REUSE;
          end
        end
      end
    end
  end

  // A source is reusable immediately after finish. Keep a certificate for
  // exactly one allocation generation, independent of subsequent slot keys.
  typedef logic [NUM_MSHRS-1:0] source_set_t;
  source_set_t enrolled, sent_once, first_seen, write_checked, completed_sources;
  logic [NUM_MSHRS-1:0][49:0] recorded_key;
  logic [NUM_MSHRS-1:0][1:0] recorded_victim;
  typedef enum logic [1:0] {OTHER_ALLOCATION, SINGLE_FETCH, SINGLE_PREFETCH, SHARED_FETCH} allocation_kind_t;
  allocation_kind_t allocation_kind [NUM_MSHRS];
  logic other_pool_full [NUM_MSHRS];
  logic [1:0] redirect_kind [NUM_MSHRS];
  logic [1:0] done_redirect;
  logic [1:0] fence_kind [NUM_MSHRS], done_fence;
  typedef struct packed {
    logic watching, began_full, joint, equal_key;
    request_state_t fetch_state, prefetch_state;
    logic [49:0] fetch_key, prefetch_key;
    logic [1:0] pools, key_relation, first_free, resources_released, missing_alloc;
    logic [1:0][1:0] merge_origin;
    source_set_t pending_sources, old_sources;
  } ingress_trace_t;
  ingress_trace_t ingress [2];
  wire [1:0] ingress_done;
  wire transaction_done = ingress_done[0];
  wire independent_done = ingress_done[1];
  wire ingress_trace_t shared_or_single = ingress[0];
  wire ingress_trace_t independent_pair = ingress[1];
  wire any_ingress_done = independent_done || transaction_done;
  wire ingress_trace_t completed_ingress = independent_done ? independent_pair : shared_or_single;
  wire [1:0] pools = {fetch_full, prefetch_full};
  wire [1:0] just_allocated = {fetch_alloc, prefetch_alloc};
  wire [1:0] wait_mask = {fetch_state == WAIT_FOR_SLOT, prefetch_state == WAIT_FOR_SLOT};
  wire classified_fetch = !fetch_valid || fetch_state != NO_REQUEST;
  wire classified_prefetch = !prefetch_valid || prefetch_state != NO_REQUEST;
  wire initial_allocations_ok =
    (fetch_alloc ? fetch_state == ALLOCATE && fetch_key_hit == 0 :
      !(|(slot_alloc & FETCH_SOURCES))) &&
    (prefetch_alloc ? prefetch_state == ALLOCATE && prefetch_key_hit == 0 &&
      fifo_push && !(same_key && fetch_alloc) : !(|(slot_alloc & ~FETCH_SOURCES)) && !fifo_push);
  wire accept_scenario = !(|slot_finish) &&
    ((|wait_mask) || fetch_state == MERGE || prefetch_state == MERGE ||
      (fetch_alloc && prefetch_alloc)) && !(same_key && fetch_alloc) &&
    classified_fetch && classified_prefetch && initial_allocations_ok;
  wire grant_expected = grant_data && int'(grant_source) < NUM_MSHRS && acquired[grant_source] &&
    grant_last == saw_first_beat[grant_source] && grant_last == d_counter;
  logic prior_d, prior_last;
  logic [SOURCE_WIDTH-1:0] prior_d_source;
  wire beat_order_ok = (!grant_data || (grant_expected && grant_last == prior_d &&
    (!prior_d || grant_source == prior_d_source))) && d_counter == prior_d && response_valid == prior_last &&
    (!response_valid || (response_source == prior_d_source && slot_finish == finish_mask)) &&
    (response_valid || slot_finish == 0);
  // D may have idle cycles between beats. Keep the counter and source until
  // the next accepted beat, not just for a one-cycle gap.
  logic beat_count_ok, beat_release_ok;
  wire [1:0] classified_redirect = {acquired_redirect, unsent_fetch_reissued};
  always_ff @(posedge clock) begin
    if (reset) begin
      prior_d <= 0;
      prior_last <= 0;
      beat_count_ok <= 0;
      beat_release_ok <= 0;
      write_checked <= 0;
      enrolled <= 0;
      sent_once <= 0;
      first_seen <= 0;
    end else begin
      prior_last <= grant_data && grant_last;
      if (grant_data) begin
        prior_d <= !grant_last;
        prior_d_source <= grant_source;
      end
      beat_count_ok <= beat_order_ok && (!prior_d || beat_count_ok);
      beat_release_ok <= beat_count_ok && beat_order_ok && checked_response && clean_writeback;
      for (int i = 0; i < NUM_MSHRS; i++) begin
        automatic logic a = acquire_fire && int'(acquire_source) == i;
        automatic logic d = grant_data && int'(grant_source) == i;
        automatic logic pf = i >= FETCH_MSHRS;
        automatic logic [49:0] key = pf ? prefetch_key : fetch_key;
        write_checked[i] <= enrolled[i] && sent_once[i] && first_seen[i] &&
          slot_finish[i] && checked_response && clean_writeback && slot_issue[i] &&
          latched_slot_way[i] == recorded_victim[i] && slot_key[i] == recorded_key[i] &&
          beat_count_ok && beat_order_ok && !a && !fencei;
        if (reset || fencei || (pf && redirect) || slot_finish[i]) begin
          enrolled[i] <= 0;
        end else if (slot_alloc[i]) begin
          enrolled[i] <= !slot_valid[i] && get_slot[i] && !a && !d &&
            (pf ? prefetch_state == ALLOCATE && fifo_push &&
              int'(fifo_in) == i-FETCH_MSHRS : fetch_state == ALLOCATE);
          recorded_key[i] <= key;
          allocation_kind[i] <= OTHER_ALLOCATION;
          other_pool_full[i] <= pf ? fetch_full : prefetch_full;
          if (!(|slot_finish) && initial_allocations_ok && !fetch_wait && !prefetch_wait) begin
            if (pf && !fetch_valid) allocation_kind[i] <= SINGLE_PREFETCH;
            if (!pf && !prefetch_valid) allocation_kind[i] <= SINGLE_FETCH;
            if (!pf && same_key && prefetch_state == MERGE)
              allocation_kind[i] <= SHARED_FETCH;
          end
          sent_once[i] <= 0;
          first_seen[i] <= 0;
          redirect_kind[i] <= '0;
          fence_kind[i] <= {held_fence_fetch && !pf && key == held_fence_fetch_key,
            held_fence_prefetch && pf && key == held_fence_prefetch_key};
        end else if (!slot_live[i] || slot_key[i] != recorded_key[i] ||
            slot_issue[i] != sent_once[i] || (sent_once[i] && latched_slot_way[i] != recorded_victim[i]) ||
            (d && (!grant_expected || grant_last != first_seen[i])) ||
            (a && (sent_once[i] || !victim_selected || victim_set != recorded_key[i][7:0] ||
              acquire_address != {recorded_key[i][49:8],6'b0} || acquire_alias != recorded_key[i][7:6] ||
              (pf != prefetch_fifo_pop && !pf) ||
              (pf && (!prefetch_fifo_pop || int'(fifo_out) != i-FETCH_MSHRS))))) begin
          enrolled[i] <= 0;
        end else begin
          if (a) begin
            sent_once[i] <= 1;
            recorded_victim[i] <= victim_way;
            redirect_kind[i] <= classified_redirect;
          end
          if (d && !grant_last) first_seen[i] <= 1;
        end
      end
      if (checked_response) begin
        done_redirect <= redirect_kind[response_source];
        done_fence <= fence_kind[response_source];
      end
    end
  end
  wire generation_released = released && completed_clean && write_checked[release_source] &&
    !slot_live[release_source] && !(acquire_fire && acquire_source == release_source);
  assign completed_sources = generation_released ? NUM_MSHRS'(1) << release_source : '0;

  source_set_t redirected_fetch_pending;
  logic [SOURCE_WIDTH-1:0] redirected_fetch_target;
  logic [1:0] redirect_group_timing, redirect_group_resources;
  wire complete_redirected_target = generation_released && release_source == redirected_fetch_target;
  wire checked_redirect_group = (redirected_fetch_pending != 0) && normal_context &&
    !(|(redirected_fetch_pending & slot_alloc)) &&
    (!complete_redirected_target || done_redirect == redirect_group_timing);
  wire finished_redirect_group = checked_redirect_group &&
    (redirected_fetch_pending & ~completed_sources) == 0;
  always_ff @(posedge clock) begin
    if (reset || fencei || wfi || bpu_flush) begin
      redirected_fetch_pending <= '0;
    end else if (redirect) begin
      redirected_fetch_pending <= '0;
      if (!redirect_seen && acquire_valid && int'(acquire_source) < FETCH_MSHRS &&
          unsent_slots[acquire_source] && (!acquire_ready || acquired_redirect)) begin
        redirected_fetch_pending <= unsent_slots & FETCH_SOURCES;
        redirected_fetch_target <= acquire_source;
        redirect_group_timing <= acquire_ready ? 2'b10 : 2'b01;
        redirect_group_resources <= {fetch_full, !$onehot(unsent_slots & FETCH_SOURCES)};
      end
    end else if (checked_redirect_group) begin
      redirected_fetch_pending <= redirected_fetch_pending & ~completed_sources;
    end else begin
      redirected_fetch_pending <= '0;
    end
  end

  // A blocked single ingress may still be live when the other ingress arrives.
  // Track the independent pair from that later observation edge, with its own
  // pool snapshot and completion mask. The single/shared witness keeps running.
  wire [NUM_MSHRS-1:0] merge_targets = (fetch_reused ? fetch_key_hit : '0) |
    (prefetch_reused ? prefetch_key_hit : '0);
  wire independent_inputs = fetch_valid && prefetch_valid && !same_key;
  wire can_start_ingress = accept_scenario && (merge_targets & ~enrolled) == 0 &&
    (!(|wait_mask) || ((slot_valid & ~enrolled) == 0)) && (!same_key || prefetch_fire);
  for (genvar observer = 0; observer < 2; observer++) begin : g_ingress
    wire ingress_trace_t trace = ingress[observer];
    wire [1:0] target_release = {
      |(completed_sources & trace.old_sources & FETCH_SOURCES),
      |(completed_sources & trace.old_sources & ~FETCH_SOURCES)};
    wire [1:0] recovery_slots = trace.resources_released | target_release;
    wire source_set_t unfinished = trace.pending_sources & ~completed_sources;
    wire invalid_wait =
      (trace.missing_alloc[1] && (!fetch_valid || fetch_key != trace.fetch_key ||
        !(fetch_state inside {ALLOCATE,WAIT_FOR_SLOT}) || (fetch_alloc && !recovery_slots[1]))) ||
      (trace.missing_alloc[0] && (!prefetch_valid || prefetch_key != trace.prefetch_key ||
        !(prefetch_state inside {ALLOCATE,WAIT_FOR_SLOT}) || (prefetch_alloc && !recovery_slots[0])));
    wire valid_window = trace.watching && normal_context && !reset && !invalid_wait &&
      !(|(unfinished & (~enrolled | slot_alloc))) &&
      !(fetch_fire && !trace.missing_alloc[1] && fetch_key == trace.fetch_key) &&
      !(prefetch_fire && !trace.missing_alloc[0] && prefetch_key == trace.prefetch_key);
    assign ingress_done[observer] = valid_window && unfinished == 0 && trace.missing_alloc == 0 &&
      |(trace.pending_sources & completed_sources);
    always_ff @(posedge clock) begin
      if (reset || !normal_context) begin
        ingress[observer].watching <= 0;
      end else if (!trace.watching) begin
        if (can_start_ingress &&
            (observer == 1 ? independent_inputs : !independent_inputs && !fetch_wait && !prefetch_wait)) begin
          ingress[observer] <= '{
            watching: 1'b1, began_full: |wait_mask, joint: fetch_valid && prefetch_valid, equal_key: same_key,
            fetch_state: fetch_state, prefetch_state: prefetch_state,
            fetch_key: fetch_valid ? fetch_key : prefetch_key,
            prefetch_key: prefetch_valid ? prefetch_key : fetch_key,
            pools: pools, key_relation: {fetch_key[49:8] != prefetch_key[49:8], fetch_key[7:0] != prefetch_key[7:0]},
            missing_alloc: wait_mask, pending_sources: slot_alloc | merge_targets, old_sources: slot_valid,
            default: '0};
          for (int i = 0; i < NUM_MSHRS; i++) begin
            if (fetch_key_hit[i] && fetch_reused)
              ingress[observer].merge_origin[1] <= {i >= FETCH_MSHRS, sent_once[i]};
            if (prefetch_key_hit[i] && prefetch_reused)
              ingress[observer].merge_origin[0] <= {i >= FETCH_MSHRS, sent_once[i]};
          end
        end
      end else begin
        if (!valid_window || ingress_done[observer]) ingress[observer].watching <= 0;
        ingress[observer].pending_sources <= unfinished |
          (slot_alloc & {{(NUM_MSHRS-FETCH_MSHRS){trace.missing_alloc[0]}},
                         {FETCH_MSHRS{trace.missing_alloc[1]}}});
        ingress[observer].missing_alloc <= trace.missing_alloc & ~just_allocated;
        ingress[observer].resources_released <= recovery_slots;
        ingress[observer].old_sources <= trace.old_sources & ~completed_sources;
        if (trace.first_free == 0) ingress[observer].first_free <= target_release;
      end
    end
  end

  logic pending_query;
  logic [49:0] disabled_key;
  logic [3:0] disabled_way;
  logic [31:0] disabled_rvc;
  disable_timing_t query_timing;
  origin_t query_origin;
  wire confirmed_query = pending_query && main_accept && main_single_accept &&
    main_request_key == disabled_key && main_request_way == disabled_way &&
    main_request_rvc == disabled_rvc && main_request_code == ^{disabled_key[49:14],disabled_rvc};
  always_ff @(posedge clock) begin
    if (reset || !disable_context || prefetch_enabled) pending_query <= 0;
    else if (generation_released && released_disable_timing != NO_DISABLE) begin
      pending_query <= 1;
      disabled_key <= recorded_key[release_source];
      disabled_way <= acquired_way[release_source];
      disabled_rvc <= expected_rvc;
      query_timing <= released_disable_timing;
      query_origin <= released_origin;
    end else if ((main_accept && main_request_key == disabled_key) ||
        (meta_write && meta_write_set == disabled_key[7:0] && meta_write_way == disabled_way))
      pending_query <= 0;
  end

  covergroup icache_missunit_allocation_cg @(posedge clock);
    option.per_instance = 1;
    new_request_waits_out_fence_cp: coverpoint done_fence iff (generation_released) {
      wildcard bins fetch_allocates_after_fence = {2'b1?};
      wildcard bins prefetch_allocates_after_fence = {2'b?1};
    }
    single_allocation_cp: coverpoint (transaction_done ?
      {shared_or_single.fetch_state, shared_or_single.prefetch_state} : {fetch_state, prefetch_state})
      iff (transaction_done && !shared_or_single.joint && !shared_or_single.began_full ||
        !reset && normal_context && fetch_valid != prefetch_valid && !fetch_wait && !prefetch_wait &&
        (fetch_state == ALLOCATE || prefetch_state == ALLOCATE)) {
      bins fetch_new = {{ALLOCATE, NO_REQUEST}};
      bins fetch_reuse = {{MERGE, NO_REQUEST}};
      bins prefetch_new = {{NO_REQUEST, ALLOCATE}};
      bins prefetch_reuse = {{NO_REQUEST, MERGE}};
    }
    simultaneous_allocation_cp: coverpoint ((independent_done || (transaction_done && shared_or_single.joint)) ?
      {completed_ingress.equal_key, completed_ingress.fetch_state, completed_ingress.prefetch_state} : {same_key, fetch_state, prefetch_state})
      iff (any_ingress_done && completed_ingress.joint && !completed_ingress.began_full ||
        !reset && normal_context && fetch_state == ALLOCATE &&
        (prefetch_state == ALLOCATE || (prefetch_state == MERGE && same_key))) {
      bins shared_new = {{1'b1, ALLOCATE, MERGE}};
      bins shared_reuse = {{1'b1, MERGE, MERGE}};
      bins independent_new = {{1'b0, ALLOCATE, ALLOCATE}};
      bins fetch_reuse = {{1'b0, MERGE, ALLOCATE}};
      bins prefetch_reuse = {{1'b0, ALLOCATE, MERGE}};
      bins independent_reuse = {{1'b0, MERGE, MERGE}};
    }
    // 00/01/10/11 encode Fetch-unsent, Fetch-issued, Prefetch-unsent, Prefetch-issued.
    reuse_generation_cp: coverpoint {completed_ingress.fetch_state, completed_ingress.prefetch_state, completed_ingress.equal_key,
      completed_ingress.merge_origin, completed_ingress.pools, completed_ingress.key_relation, completed_ingress.first_free}
      iff (any_ingress_done && (completed_ingress.fetch_state == MERGE || completed_ingress.prefetch_state == MERGE));
    recovery_order_cp: coverpoint {completed_ingress.fetch_state, completed_ingress.prefetch_state, completed_ingress.equal_key,
      completed_ingress.pools, completed_ingress.key_relation, completed_ingress.first_free} iff (any_ingress_done && completed_ingress.began_full);
    // N is the first classified request cycle. Hold its pool occupancy and
    // merge origin until the same generations complete. Live pool occupancy on
    // the response cycle would mix the full and nonfull cases.
    single_fetch_allocation_cp: coverpoint other_pool_full[release_source]
      iff (generation_released && allocation_kind[release_source] == SINGLE_FETCH) {
      bins prefetch_nonfull = {0};
      bins prefetch_full = {1};
    }
    single_prefetch_allocation_cp: coverpoint other_pool_full[release_source]
      iff (generation_released && allocation_kind[release_source] == SINGLE_PREFETCH) {
      bins fetch_nonfull = {0};
      bins fetch_full = {1};
    }
    shared_new_allocation_cp: coverpoint other_pool_full[release_source]
      iff (generation_released && allocation_kind[release_source] == SHARED_FETCH) {
      bins prefetch_nonfull = {0};
      bins prefetch_full = {1};
    }
    independent_new_allocation_cp: coverpoint independent_pair.key_relation
      iff (independent_done && independent_pair.pools == 0 &&
        independent_pair.fetch_state == ALLOCATE && independent_pair.prefetch_state == ALLOCATE) {
      bins same_block_different_set = {2'b01};
      bins different_block_same_set = {2'b10};
      bins different_block_different_set = {2'b11};
    }
    fetch_pool_wait_cp: coverpoint {shared_or_single.pools, shared_or_single.first_free}
      iff (transaction_done && !shared_or_single.joint && shared_or_single.fetch_state == WAIT_FOR_SLOT) {
      wildcard bins prefetch_nonfull = {4'b10??};
      bins fetch_first = {4'b1110};
      bins prefetch_first = {4'b1101};
    }
    prefetch_pool_wait_cp: coverpoint {shared_or_single.pools, shared_or_single.first_free}
      iff (transaction_done && !shared_or_single.joint && shared_or_single.prefetch_state == WAIT_FOR_SLOT) {
      wildcard bins fetch_nonfull = {4'b01??};
      bins fetch_first = {4'b1110};
      bins prefetch_first = {4'b1101};
    }
    shared_fetch_pool_wait_cp: coverpoint {shared_or_single.pools, shared_or_single.first_free}
      iff (transaction_done && shared_or_single.joint && shared_or_single.equal_key &&
        shared_or_single.fetch_state == WAIT_FOR_SLOT && shared_or_single.prefetch_state == ACCEPTED_BY_FETCH_PRIORITY) {
      wildcard bins prefetch_nonfull = {4'b10??};
      bins fetch_first = {4'b1110};
      bins prefetch_first = {4'b1101};
    }
    independent_pool_wait_cp: coverpoint {independent_pair.pools, independent_pair.first_free, independent_pair.key_relation}
      iff (independent_done &&
        independent_pair.fetch_state inside {ALLOCATE, WAIT_FOR_SLOT} &&
        independent_pair.prefetch_state inside {ALLOCATE, WAIT_FOR_SLOT}) {
      // Normal completion releases one source per D channel response.
      wildcard bins only_fetch_full_same_block_different_set = {6'b10??_01};
      wildcard bins only_fetch_full_different_block_same_set = {6'b10??_10};
      wildcard bins only_fetch_full_different_block_different_set = {6'b10??_11};
      wildcard bins only_prefetch_full_same_block_different_set = {6'b01??_01};
      wildcard bins only_prefetch_full_different_block_same_set = {6'b01??_10};
      wildcard bins only_prefetch_full_different_block_different_set = {6'b01??_11};
      bins both_full_fetch_first_same_block_different_set = {6'b1110_01};
      bins both_full_fetch_first_different_block_same_set = {6'b1110_10};
      bins both_full_fetch_first_different_block_different_set = {6'b1110_11};
      bins both_full_prefetch_first_same_block_different_set = {6'b1101_01};
      bins both_full_prefetch_first_different_block_same_set = {6'b1101_10};
      bins both_full_prefetch_first_different_block_different_set = {6'b1101_11};
    }
    single_fetch_merge_cp: coverpoint {shared_or_single.pools, shared_or_single.merge_origin[1]}
      iff (transaction_done && !shared_or_single.joint && shared_or_single.fetch_state == MERGE) {
      bins pool_and_origin[] = {[0:15]};
    }
    single_prefetch_merge_cp: coverpoint {shared_or_single.pools, shared_or_single.merge_origin[0]}
      iff (transaction_done && !shared_or_single.joint && shared_or_single.prefetch_state == MERGE) {
      bins pool_and_origin[] = {[0:15]};
    }
    shared_existing_merge_cp: coverpoint {shared_or_single.pools, shared_or_single.merge_origin[1]}
      iff (transaction_done && shared_or_single.joint && shared_or_single.equal_key &&
        shared_or_single.fetch_state == MERGE && shared_or_single.prefetch_state == MERGE) {
      bins pool_and_origin[] = {[0:15]};
    }
    independent_existing_merge_cp: coverpoint {independent_pair.key_relation, independent_pair.pools, independent_pair.merge_origin}
      iff (independent_done &&
        independent_pair.fetch_state == MERGE && independent_pair.prefetch_state == MERGE) {
      bins same_block_different_set[] = {[64:127]};
      bins different_block_same_set[] = {[128:191]};
      bins different_block_different_set[] = {[192:255]};
    }
    fetch_merge_prefetch_new_cp: coverpoint {independent_pair.key_relation, independent_pair.pools[1], independent_pair.merge_origin[1]}
      iff (independent_done &&
        independent_pair.fetch_state == MERGE && independent_pair.prefetch_state == ALLOCATE) {
      bins same_block_different_set[] = {[8:15]};
      bins different_block_same_set[] = {[16:23]};
      bins different_block_different_set[] = {[24:31]};
    }
    fetch_merge_prefetch_wait_cp: coverpoint {independent_pair.key_relation, independent_pair.pools[1], independent_pair.merge_origin[1]}
      iff (independent_done &&
        independent_pair.fetch_state == MERGE && independent_pair.prefetch_state == WAIT_FOR_SLOT) {
      bins same_block_different_set[] = {[8:15]};
      bins different_block_same_set[] = {[16:23]};
      bins different_block_different_set[] = {[24:31]};
    }
    prefetch_merge_fetch_new_cp: coverpoint {independent_pair.key_relation, independent_pair.pools[0], independent_pair.merge_origin[0]}
      iff (independent_done &&
        independent_pair.fetch_state == ALLOCATE && independent_pair.prefetch_state == MERGE) {
      bins same_block_different_set[] = {[8:15]};
      bins different_block_same_set[] = {[16:23]};
      bins different_block_different_set[] = {[24:31]};
    }
    prefetch_merge_fetch_wait_cp: coverpoint {independent_pair.key_relation, independent_pair.pools[0], independent_pair.merge_origin[0]}
      iff (independent_done &&
        independent_pair.fetch_state == WAIT_FOR_SLOT && independent_pair.prefetch_state == MERGE) {
      bins same_block_different_set[] = {[8:15]};
      bins different_block_same_set[] = {[16:23]};
      bins different_block_different_set[] = {[24:31]};
    }
    pool_recovery_cp: coverpoint {completed_ingress.equal_key, completed_ingress.fetch_state, completed_ingress.prefetch_state}
      iff (any_ingress_done && completed_ingress.began_full) {
      bins single_fetch = {{1'b0, WAIT_FOR_SLOT, NO_REQUEST}};
      bins single_prefetch = {{1'b0, NO_REQUEST, WAIT_FOR_SLOT}};
      bins shared_wait = {{1'b1, WAIT_FOR_SLOT, ACCEPTED_BY_FETCH_PRIORITY}};
      bins independent_prefetch_wait = {{1'b0, ALLOCATE, WAIT_FOR_SLOT}};
      bins independent_fetch_wait = {{1'b0, WAIT_FOR_SLOT, ALLOCATE}};
      bins both_wait = {{1'b0, WAIT_FOR_SLOT, WAIT_FOR_SLOT}};
      bins prefetch_wait_fetch_reused = {{1'b0, MERGE, WAIT_FOR_SLOT}};
      bins fetch_wait_prefetch_reused = {{1'b0, WAIT_FOR_SLOT, MERGE}};
    }
    fetch_action_cp: coverpoint fetch_merge iff (!reset && fetch_fire) {
      bins allocate = {0};
      bins merge = {1};
    }
    prefetch_action_cp: coverpoint prefetch_merge iff (!reset && prefetch_fire) {
      bins allocate = {0};
      bins merge = {1};
    }
    simultaneous_cp: coverpoint {fetch_merge, prefetch_merge}
      iff (!reset && fetch_fire && prefetch_fire) {
      bins both_allocate = {2'b00};
      bins prefetch_merges = {2'b01};
      bins fetch_merges = {2'b10};
      bins both_merge = {2'b11};
    }
  endgroup

  covergroup icache_missunit_issue_refill_cg @(posedge clock);
    option.per_instance = 1;
    fence_drained_pool_cp: coverpoint cancelled_pool iff (!reset && all_fence_released) {
      bins one_fetch = {ONE_FETCH};
      bins multiple_fetch = {MULTI_FETCH};
      bins one_prefetch = {ONE_PREFETCH};
      bins multiple_prefetch = {MULTI_PREFETCH};
      bins mixed = {MIXED_POOL};
    }
    fence_mixed_completion_cp: coverpoint fence_first_prefetch
      iff (!reset && all_fence_released && cancelled_pool == MIXED_POOL && fence_sources_ok) {
      bins fetch_first = {0};
      bins prefetch_first = {1};
    }
    fence_unsent_fetch_cp: coverpoint unsent_fetch_full
      iff (cancelled_slots_released && !unsent_cancel_redirect && |(cancelled_unsent & FETCH_SOURCES)) {
      bins nonfull = {0};
      bins full = {1};
    }
    fence_unsent_prefetch_cp: coverpoint unsent_prefetch_full
      iff (cancelled_slots_released && !unsent_cancel_redirect && |(cancelled_unsent & ~FETCH_SOURCES)) {
      bins nonfull = {0};
      bins full = {1};
    }
    fence_fetch_backpressure_recovery_cp: coverpoint fence_stall_fetch_full
      iff (fence_stall_ready && fence_stall_fetch) {
      bins nonfull = {0};
      bins full = {1};
    }
    fence_prefetch_backpressure_recovery_cp: coverpoint fence_stall_prefetch_full
      iff (fence_stall_ready && fence_stall_prefetch) {
      bins nonfull = {0};
      bins full = {1};
    }
    fence_at_acquire_ready_cp: coverpoint {ready_fence_prefetch, ready_fence_background}
      iff (!reset && ready_fence_pass) {
      bins fetch_without_background = {2'b00};
      bins fetch_with_sent_background = {2'b01};
      bins prefetch_without_background = {2'b10};
      bins prefetch_with_sent_background = {2'b11};
    }
    unsent_selected_cancel_cp: coverpoint {unsent_cancel_redirect, unsent_a_ready, unsent_selected_prefetch}
      iff (cancelled_slots_released && unsent_selected) {
      bins fetch_fence_at_ready = {3'b010};
      bins prefetch_fence_at_ready = {3'b011};
      bins prefetch_redirect_while_stalled = {3'b101};
      bins prefetch_redirect_at_ready = {3'b111};
    }
    redirect_prefetch_stalled_cp: coverpoint {unsent_prefetch_full, !$onehot(cancelled_unsent),
        unsent_selected_origin == SOFTWARE_ORIGIN}
      iff (cancelled_slots_released && unsent_selected && unsent_cancel_redirect &&
        unsent_selected_prefetch && !unsent_a_ready && prefetch_fifo_empty &&
        !prefetch_fifo_pop && unsent_selected_origin inside {FDIP_ORIGIN, SOFTWARE_ORIGIN}) {
      bins occupancy_and_origin[] = {[0:7]};
    }
    redirect_prefetch_ready_cp: coverpoint {unsent_prefetch_full, !$onehot(cancelled_unsent),
        unsent_selected_origin == SOFTWARE_ORIGIN}
      iff (cancelled_slots_released && unsent_selected && unsent_cancel_redirect &&
        unsent_selected_prefetch && unsent_a_ready && prefetch_fifo_empty &&
        !prefetch_fifo_pop && unsent_selected_origin inside {FDIP_ORIGIN, SOFTWARE_ORIGIN}) {
      bins occupancy_and_origin[] = {[0:7]};
    }
    redirect_fetch_request_cp: coverpoint done_redirect iff (generation_released) {
      bins acquires_after_redirect = {2'b01};
      bins acquires_with_redirect = {2'b10};
    }
    redirect_fetch_resources_cp: coverpoint {redirect_group_timing, redirect_group_resources}
      iff (finished_redirect_group) {
      bins after_redirect_occupancy[] = {[4:7]};
      bins same_cycle_occupancy[] = {[8:11]};
    }
    redirected_fetch_reuse_cp: coverpoint {reused_by_new_prefetch, reused_by_new_main,
      redirected_pf_first_cycle && redirected_pf_matches_response && !redirected_pf_sent,
      redirected_way_target, redirected_main_first_cycle && new_fetch_matches_old_return,
      new_fetch_matches_old_return}
      iff (prior_fetch_return) {
      bins first_prefetch_miss_suppressed = {6'b001000};
      wildcard bins updates_unconsumed_new_record = {6'b10?100};
      wildcard bins with_new_main_first_miss = {6'b10?011};
      wildcard bins after_new_main_reuse = {6'b11?001};
    }
    redirected_delivery_cp: coverpoint checked_reuse iff (checked_reuse != NO_REUSE) {
      bins first_prefetch_miss_suppressed = {SUPPRESSED_PREFETCH};
      bins updates_unconsumed_new_record = {UPDATED_QUEUE};
      bins with_new_main_first_miss = {FIRST_MAIN_MISS};
      bins after_new_main_reuse = {WAITED_FOR_RETURN};
    }
    redirect_refill_cp: coverpoint {completed_redirect, redirect_source_prefetch, redirect_refill_completed}
      iff (!reset && redirect_response_checked && !slot_valid[redirect_release_source] &&
        !slot_finish[redirect_release_source]) {
      bins earlier_prefetch_cancelled = {{BEFORE_LAST_BEAT, 2'b10}};
      bins earlier_fetch_retained = {{BEFORE_LAST_BEAT, 2'b01}};
      bins prefetch_last_beat = {{REDIRECT_ON_LAST_BEAT, 2'b10}};
      bins fetch_last_beat = {{REDIRECT_ON_LAST_BEAT, 2'b01}};
      bins prefetch_write_suppressed = {{IN_REFILL_WINDOW, 2'b10}};
      bins fetch_write_suppressed = {{IN_REFILL_WINDOW, 2'b00}};
    }
    redirect_early_progress_cp: coverpoint {redirect_source_prefetch, redirect_partial_return}
      iff (!reset && !redirect && !fencei && redirect_response_checked &&
        completed_redirect == BEFORE_LAST_BEAT && !slot_valid[redirect_release_source] &&
        !slot_finish[redirect_release_source]) {
      bins fetch_before_first = {2'b00};
      bins fetch_after_first = {2'b01};
      bins prefetch_before_first = {2'b10};
      bins prefetch_after_first = {2'b11};
    }
    reused_source_victim_cp: coverpoint {released_prefetch, completed_reuse_gap, completed_stall}
      iff (released && completed_clean && completed_reused_source && completed_latched_victim &&
        completed_preissue_victim && reused_changed_way && (reused_sent_immediately || completed_stall)) {
      bins fetch_d0_immediate = {4'b0000};
      bins fetch_d0_stalled = {4'b0001};
      bins fetch_d1_immediate = {4'b0010};
      bins fetch_d1_stalled = {4'b0011};
      bins fetch_d2_immediate = {4'b0100};
      bins fetch_d2_stalled = {4'b0101};
      bins prefetch_d0_immediate = {4'b1000};
      bins prefetch_d0_stalled = {4'b1001};
      bins prefetch_d1_immediate = {4'b1010};
      bins prefetch_d1_stalled = {4'b1011};
      bins prefetch_d2_immediate = {4'b1100};
      bins prefetch_d2_stalled = {4'b1101};
    }
    reused_source_writeback_cp: coverpoint {released_prefetch, completed_reuse_gap}
      iff (released && completed_clean && completed_reused_source && reused_changed_way &&
        reused_distinct_data) {
      bins fetch_d0 = {3'b000};
      bins fetch_d1 = {3'b001};
      bins fetch_d2 = {3'b010};
      bins prefetch_d0 = {3'b100};
      bins prefetch_d1 = {3'b101};
      bins prefetch_d2 = {3'b110};
    }
    retained_victim_cp: coverpoint released_prefetch
      iff (released && completed_clean && completed_latched_victim &&
        completed_preissue_victim && retained_completed && !acquire_fire && !victim_selected) {
      bins fetch = {0};
      bins prefetch = {1};
    }
    matched_writeback_cp: coverpoint released_prefetch
      iff (generation_released && completed_victim &&
        (!released_prefetch || (retained_completed && released_origin == SOFTWARE_ORIGIN))) {
      bins fetch = {0};
      bins prefetch = {1};
    }
    assembled_beats_cp: coverpoint released_gap
      iff (generation_released && beat_release_ok && !response_valid && !prior_d) {
      bins consecutive = {0};
      bins with_idle_cycle = {1};
    }
    victim_query_cp: coverpoint (int'(acquire_source) >= FETCH_MSHRS)
      iff (!reset && acquire_fire && victim_selected) {
      bins fetch = {0};
      bins prefetch = {1};
    }
    clean_refill_cp: coverpoint completed_prefetch
      iff (!reset && response_matches && !response_corrupt && !response_denied &&
           meta_write && data_write) {
      bins fetch = {0};
      bins prefetch = {1};
    }
  endgroup

  covergroup icache_missunit_l2_error_cg @(posedge clock);
    option.per_instance = 1;
    consecutive_response_cp: coverpoint {completed_pair_first, completed_pair_second, completed_pair_gap}
      iff (released && completed_pair) {
      bins clean_then_clean[] = {{NO_ERROR, NO_ERROR, 2'd0}, {NO_ERROR, NO_ERROR, 2'd1}, {NO_ERROR, NO_ERROR, 2'd2}};
      bins clean_then_hwe[] = {{NO_ERROR, HARDWARE_ERROR, 2'd0}, {NO_ERROR, HARDWARE_ERROR, 2'd1}, {NO_ERROR, HARDWARE_ERROR, 2'd2}};
      bins clean_then_af[] = {{NO_ERROR, ACCESS_FAULT, 2'd0}, {NO_ERROR, ACCESS_FAULT, 2'd1}, {NO_ERROR, ACCESS_FAULT, 2'd2}};
      bins hwe_then_clean[] = {{HARDWARE_ERROR, NO_ERROR, 2'd0}, {HARDWARE_ERROR, NO_ERROR, 2'd1}, {HARDWARE_ERROR, NO_ERROR, 2'd2}};
      bins hwe_then_hwe[] = {{HARDWARE_ERROR, HARDWARE_ERROR, 2'd0}, {HARDWARE_ERROR, HARDWARE_ERROR, 2'd1}, {HARDWARE_ERROR, HARDWARE_ERROR, 2'd2}};
      bins hwe_then_af[] = {{HARDWARE_ERROR, ACCESS_FAULT, 2'd0}, {HARDWARE_ERROR, ACCESS_FAULT, 2'd1}, {HARDWARE_ERROR, ACCESS_FAULT, 2'd2}};
      bins af_then_clean[] = {{ACCESS_FAULT, NO_ERROR, 2'd0}, {ACCESS_FAULT, NO_ERROR, 2'd1}, {ACCESS_FAULT, NO_ERROR, 2'd2}};
      bins af_then_hwe[] = {{ACCESS_FAULT, HARDWARE_ERROR, 2'd0}, {ACCESS_FAULT, HARDWARE_ERROR, 2'd1}, {ACCESS_FAULT, HARDWARE_ERROR, 2'd2}};
      bins af_then_af[] = {{ACCESS_FAULT, ACCESS_FAULT, 2'd0}, {ACCESS_FAULT, ACCESS_FAULT, 2'd1}, {ACCESS_FAULT, ACCESS_FAULT, 2'd2}};
    }
    error_on_beats_cp: coverpoint {released_errors, released_prefetch}
      iff (released && completed_bad_response) {
      bins fetch_first_corrupt = {5'b10000};
      bins prefetch_first_corrupt = {5'b10001};
      bins fetch_last_corrupt = {5'b00100};
      bins prefetch_last_corrupt = {5'b00101};
      bins fetch_both_corrupt = {5'b10100};
      bins prefetch_both_corrupt = {5'b10101};
      bins fetch_both_denied = {5'b11110};
      bins prefetch_both_denied = {5'b11111};
    }
    reuse_after_error_cp: coverpoint {released_reuse, released_prefetch}
      iff (released && completed_clean && released_reuse != NO_ERROR) {
      bins fetch_after_hardware_error = {{HARDWARE_ERROR, 1'b0}};
      bins prefetch_after_hardware_error = {{HARDWARE_ERROR, 1'b1}};
      bins fetch_after_access_fault = {{ACCESS_FAULT, 1'b0}};
      bins prefetch_after_access_fault = {{ACCESS_FAULT, 1'b1}};
    }
    bad_beat_cp: coverpoint {completed_first_error, completed_last_error, response_denied}
      iff (!reset && response_matches && response_corrupt &&
           response_denied == completed_denied && !meta_write && !data_write) {
      bins first_only = {3'b100};
      bins last_only = {3'b010};
      bins both_beats = {3'b110};
      bins access_fault[] = {3'b011, 3'b101, 3'b111};
    }
    clean_reuse_cp: coverpoint {current_error_reuse, completed_prefetch}
      iff (!reset && response_matches && current_error_reuse != NO_ERROR && !response_corrupt &&
           !response_denied && meta_write && data_write) {
      bins fetch_after_hardware_error = {{HARDWARE_ERROR, 1'b0}};
      bins prefetch_after_hardware_error = {{HARDWARE_ERROR, 1'b1}};
      bins fetch_after_access_fault = {{ACCESS_FAULT, 1'b0}};
      bins prefetch_after_access_fault = {{ACCESS_FAULT, 1'b1}};
    }
  endgroup

  covergroup icache_missunit_l2_backpressure_cg @(posedge clock);
    option.per_instance = 1;
    disable_during_refill_cp: coverpoint {query_timing, query_origin}
      iff (confirmed_query && !reset && !prefetch_enabled && disable_context) {
      bins fetch_before_first = {{BEFORE_FIRST_BEAT, FETCH_ORIGIN}};
      bins fdip_before_first = {{BEFORE_FIRST_BEAT, FDIP_ORIGIN}};
      bins software_before_first = {{BEFORE_FIRST_BEAT, SOFTWARE_ORIGIN}};
      bins fetch_on_last = {{ON_LAST_BEAT, FETCH_ORIGIN}};
      bins fdip_on_last = {{ON_LAST_BEAT, FDIP_ORIGIN}};
      bins software_on_last = {{ON_LAST_BEAT, SOFTWARE_ORIGIN}};
      bins fetch_in_write = {{IN_WRITE_WINDOW, FETCH_ORIGIN}};
      bins fdip_in_write = {{IN_WRITE_WINDOW, FDIP_ORIGIN}};
      bins software_in_write = {{IN_WRITE_WINDOW, SOFTWARE_ORIGIN}};
    }
    completes_after_stall_cp: coverpoint released_prefetch
      iff (released && completed_clean && completed_stall) {
      bins fetch = {0};
      bins prefetch = {1};
    }
    stable_acquire_cp: coverpoint (int'(acquire_source) >= FETCH_MSHRS)
      iff (!reset && acquire_fire && acquire_held && acquire_stable &&
           saved_acquire == acquire_payload) {
      bins fetch = {0};
      bins prefetch = {1};
    }
  endgroup

  icache_missunit_allocation_cg allocation = new;
  icache_missunit_issue_refill_cg issue_refill = new;
  icache_missunit_l2_error_cg l2_error = new;
  icache_missunit_l2_backpressure_cg l2_backpressure = new;
endmodule
