module frontend_icache_flush_funcov (
  input logic clock, reset,
  input logic [6:0] bpu_s2_ftq,
  input logic [56:0] main_candidate, pf_candidate, delivered_id,
  input logic data_issued, dual_consume, queue_ready, new_head_ok, queue_state_ok,
  input logic bpu_s2, bpu_s3, redirect, fencei,
  input logic prefetch_input, prefetch_accept, prefetch_pending, prefetch_flush,
  input logic main_input, main_accept, main_pending, main_flush,
  input logic prefetch_entry_cancel, main_entry_cancel,
  input logic queue_tail_drop,
  input logic final_grant, refill_valid, refill_corrupt, refill_prefetch,
  input logic meta_write_valid, data_write_valid,
  input logic meta_valid_bits_set,
  input logic grant_clean, grant_live, wfi, allocation,
  input logic [3:0] grant_source, refill_source,
  input logic [13:0] mshr_valid, mshr_finish,
  input logic waylookup_valid,
  input logic main_s0_ready, prefetch_s0_ready, prefetch_software_s0, prefetch_software_s1,
  input logic prefetch_waits_itlb, prefetch_visits_meta, prefetch_enqueue, prefetch_s2_entry,
  input logic prefetch_s2_valid, prefetch_software_s2, prefetch_unsent_miss, prefetch_miss_accepted,
  input logic main_unsent_miss, main_miss_accepted, main_ready_to_deliver, main_delivers,
  input logic main_target_fresh, prefetch_target_fresh, main_miss_valid,
  input logic [5:0] queue_count,
  input logic queue_exception, queue_enqueue, queue_dequeue,
  input logic [5:0] queue_read_ptr, queue_write_ptr, queue_exception_ptr,
  input logic [58:0] queue_exception_info,
  input logic [6:0] bpu_s3_ftq,
  input logic [56:0] main_s1_owner, prefetch_s1_owner,
  input logic main_waits_for_refill, main_delivery_fire, prefetch_waits_for_queue
);
  logic check_queue_clear;
  logic prior_fencei, fence_on_last_grant, expect_release, release_is_prefetch;
  logic fence_in_write_window;
  logic [3:0] saved_source;
  logic [3:0] released_source;
  wire [13:0] source_finish_mask = 14'h1 << saved_source;
  wire [13:0] response_finish_mask = 14'h1 << refill_source;
  wire suppress_writes = !meta_write_valid && !data_write_valid;
  wire fence_start = fencei && !prior_fencei;
  wire last_grant_cancel = fence_on_last_grant && !refill_valid &&
    suppress_writes && refill_source == saved_source && mshr_finish == source_finish_mask;
  wire write_window_cancel = fence_start && !redirect && !wfi && !allocation &&
    refill_valid && !refill_corrupt && suppress_writes &&
    mshr_finish == response_finish_mask && mshr_valid[refill_source];

  always_ff @(posedge clock) begin
    if (reset) begin
      check_queue_clear <= 1'b0;
      prior_fencei <= 1'b0;
      fence_on_last_grant <= 1'b0;
      expect_release <= 1'b0;
    end else begin
      check_queue_clear <= redirect && waylookup_valid;
      prior_fencei <= fencei;
      fence_on_last_grant <= fence_start && !redirect && !wfi && !allocation &&
        final_grant && grant_clean && grant_live;
      if (final_grant)
        saved_source <= grant_source;
      expect_release <= (last_grant_cancel || write_window_cancel) && !redirect && !wfi;
      if (last_grant_cancel || write_window_cancel) begin
        released_source <= refill_source;
        release_is_prefetch <= refill_prefetch;
        fence_in_write_window <= write_window_cancel;
      end
    end
  end

  wire released = !reset && !redirect && expect_release &&
    !mshr_valid[released_source] && !mshr_finish[released_source];

  logic fence_in_sequence, fence_only_exception;
  always_ff @(posedge clock) begin
    if (reset || redirect) begin
      fence_in_sequence <= 0;
      fence_only_exception <= 0;
    end else if (fencei) begin
      fence_in_sequence <= 1;
      fence_only_exception <= queue_exception;
    end
  end
  wire queue_reset_after_flush = !reset && queue_count == 0 && queue_read_ptr == 0 &&
    queue_write_ptr == 0 && !queue_exception && !waylookup_valid;

  typedef enum logic [1:0] {NO_STAGE, BEFORE_MISS, WAITING_REFILL, READY_RESPONSE} main_state_t;
  typedef enum logic [1:0] {NO_QUERY, ITLB_WAIT, META_QUERY, QUEUE_WAIT} prefetch_state_t;
  wire main_state_t main_phase = main_unsent_miss ? BEFORE_MISS :
    main_waits_for_refill ? WAITING_REFILL : main_ready_to_deliver ? READY_RESPONSE : NO_STAGE;
  wire prefetch_state_t prefetch_phase = prefetch_waits_itlb ? ITLB_WAIT :
    prefetch_visits_meta ? META_QUERY : prefetch_waits_for_queue ? QUEUE_WAIT : NO_QUERY;
  function automatic logic in_s3_window(input logic [56:0] owner);
    return bpu_s3_ftq[6] ^ owner[56] ^ (bpu_s3_ftq[5:0] <= owner[55:50]);
  endfunction
  wire isolated_s3 = bpu_s3 && !bpu_s2 && !redirect && !fencei;
  logic kept_main_s3, kept_prefetch_s3;
  logic [56:0] observed_main_owner, observed_prefetch_owner;
  main_state_t observed_main_phase;
  prefetch_state_t observed_prefetch_phase;
  logic check_s2_exception_retention;
  logic [17:0] queue_positions_before_s2;
  logic [58:0] exception_before_s2;
  always_ff @(posedge clock) begin
    if (reset || redirect || fencei) begin
      kept_main_s3 <= 1'b0;
      kept_prefetch_s3 <= 1'b0;
      check_s2_exception_retention <= 1'b0;
    end else begin
      if (isolated_s3) begin
        kept_main_s3 <= 1'b0;
        kept_prefetch_s3 <= 1'b0;
        if (main_pending && main_phase != NO_STAGE) begin
          observed_main_owner <= main_s1_owner;
          observed_main_phase <= main_phase;
          kept_main_s3 <= !in_s3_window(main_s1_owner) && !main_flush && !main_delivery_fire;
        end
        if (prefetch_pending && !prefetch_software_s1 && prefetch_phase != NO_QUERY) begin
          observed_prefetch_owner <= prefetch_s1_owner;
          observed_prefetch_phase <= prefetch_phase;
          kept_prefetch_s3 <= !in_s3_window(prefetch_s1_owner) &&
            !prefetch_flush && !prefetch_s2_entry;
        end
      end else begin
        if (main_flush || !main_pending || main_s1_owner != observed_main_owner || main_delivery_fire)
          kept_main_s3 <= 1'b0;
        if (prefetch_flush || !prefetch_pending || prefetch_s1_owner != observed_prefetch_owner ||
            prefetch_s2_entry)
          kept_prefetch_s3 <= 1'b0;
      end
      check_s2_exception_retention <= bpu_s2 && !bpu_s3 && queue_exception &&
        !queue_dequeue && !queue_enqueue;
      if (bpu_s2 && !bpu_s3 && queue_exception) begin
        queue_positions_before_s2 <= {queue_read_ptr, queue_write_ptr, queue_exception_ptr};
        exception_before_s2 <= queue_exception_info;
      end
    end
  end

  // Independent full pointer relations: equality, same-generation younger/
  // older, then wrap in either direction. Reject overlapping flush causes.
  function automatic logic [2:0] distance_class(input logic [6:0] owner, boundary);
    if (owner == boundary) return 0;
    if (owner[6] == boundary[6]) return owner[5:0] > boundary[5:0] ? 1 : 2;
    return owner[5:0] < boundary[5:0] ? 3 : 4;
  endfunction
  wire [6:0] boundary = bpu_s2 ? bpu_s2_ftq : bpu_s3_ftq;
  wire [2:0] main_relation = distance_class(main_candidate[56:50],boundary);
  wire [2:0] pf_relation = distance_class(pf_candidate[56:50],boundary);
  wire main_drop = main_relation inside {0,1,3};
  wire pf_drop = pf_relation inside {0,1,3};
  logic [2:0] previous_main_relation, previous_pf_relation, main_s3_relation, pf_s3_relation;
  logic [2:0] kept_main_relation, kept_pf_relation;
  logic [56:0] previous_main, previous_pf, old_main, old_pf, s2_owner;
  logic [1:0] main_entry, pf_entry, old_entry;
  logic entry_is_s2, main_entry_valid, pf_entry_valid, sw_denied;
  logic [5:0] expected_head;
  logic [3:0] watch_main, watch_pf;
  logic saved_software;
  wire isolated_bpu = (bpu_s2 ^ bpu_s3) && !redirect && !fencei;
  wire main_entry_ok = !reset && main_entry_valid && !redirect && !fencei &&
    queue_read_ptr == expected_head && (main_entry[1] ? !main_pending :
      main_pending && main_s1_owner == previous_main);
  wire pf_entry_ok = !reset && pf_entry_valid && !redirect && !fencei &&
    (pf_entry[1] ? !prefetch_pending : prefetch_pending && prefetch_s1_owner == previous_pf);
  wire isolated_redirect = redirect && !fencei && !bpu_s2 && !bpu_s3;
  wire main_old_output = (main_delivers && delivered_id == old_main) ||
    (main_miss_accepted && main_s1_owner == old_main);
  wire pf_old_output = (prefetch_enqueue && prefetch_s1_owner == old_pf) ||
    (prefetch_miss_accepted && s2_owner == old_pf);
  wire main_restored = main_delivery_fire && main_s1_owner != old_main;
  wire pf_restored = (prefetch_enqueue && prefetch_s1_owner != old_pf) ||
    (prefetch_miss_accepted && s2_owner != old_pf);
  wire old_main_dead = !reset && !redirect && !fencei && |watch_main &&
    !(main_pending && main_s1_owner == old_main) && !main_old_output &&
    !(main_accept && main_candidate == old_main);
  wire old_pf_dead = !reset && !redirect && !fencei && |watch_pf &&
    !(prefetch_pending && prefetch_s1_owner == old_pf) &&
    !(prefetch_s2_valid && s2_owner == old_pf) && !pf_old_output &&
    !(prefetch_accept && pf_candidate == old_pf);
  wire main_recovered = old_main_dead && main_restored;
  wire pf_recovered = old_pf_dead && pf_restored;
  logic check_s2_queue;
  wire queue_restored = !reset && !redirect && queue_dequeue && new_head_ok &&
    !queue_exception && queue_read_ptr == 0 && !queue_tail_drop;
  logic queue_waiting, fault_waiting;
  logic fence_same_cycle_as_queue_flush;
  logic [5:0] old_count;
  main_state_t old_main_phase;
  prefetch_state_t old_pf_phase;
  logic [1:0] main_cancel_reason, sw_cancel_reason;
  logic first_main_recovery, first_pf_recovery;
  wire entry_recovered = (old_entry[1] && main_recovered && (!old_entry[0] || first_pf_recovery || pf_recovered)) ||
    (old_entry[0] && pf_recovered && (!old_entry[1] || first_main_recovery));
  always_ff @(posedge clock) begin
    if (reset) begin
      main_entry_valid <= 0;
      pf_entry_valid <= 0;
      check_s2_queue <= 0;
      watch_main <= 0;
      watch_pf <= 0;
      sw_denied <= 0;
      queue_waiting <= 0;
      fault_waiting <= 0;
    end else begin
      if (prefetch_s2_entry) s2_owner <= prefetch_s1_owner;
      previous_main <= main_candidate;
      previous_pf <= pf_candidate;
      previous_main_relation <= main_relation;
      previous_pf_relation <= pf_relation;
      expected_head <= queue_read_ptr + 6'(queue_dequeue);
      entry_is_s2 <= bpu_s2;
      main_entry <= {main_drop, main_accept};
      pf_entry <= {pf_drop, prefetch_accept};
      main_entry_valid <= isolated_bpu && main_input && main_s0_ready && !main_pending &&
        main_entry_cancel == main_drop && main_accept == !main_drop &&
        queue_dequeue == main_accept && data_issued == main_accept && !dual_consume;
      pf_entry_valid <= isolated_bpu && prefetch_input && !prefetch_software_s0 &&
        prefetch_s0_ready && !prefetch_pending && prefetch_entry_cancel == pf_drop &&
        prefetch_accept == !pf_drop;
      if (isolated_s3) begin
        main_s3_relation <= distance_class(main_s1_owner[56:50],boundary);
        pf_s3_relation <= distance_class(prefetch_s1_owner[56:50],boundary);
        kept_main_relation <= distance_class(main_s1_owner[56:50],boundary);
        kept_pf_relation <= distance_class(prefetch_s1_owner[56:50],boundary);
      end
      check_s2_queue <= bpu_s2 && !bpu_s3 && !redirect && !fencei && queue_exception &&
        !queue_enqueue && !queue_dequeue && !queue_ready && !queue_tail_drop;
      sw_denied <= isolated_redirect && prefetch_input && prefetch_software_s0 &&
        prefetch_s0_ready && !prefetch_accept && !prefetch_enqueue;
      if (redirect) begin
        first_main_recovery <= 0;
        first_pf_recovery <= 0;
        main_cancel_reason <= {main_unsent_miss, main_ready_to_deliver};
        sw_cancel_reason <= {prefetch_waits_itlb, prefetch_visits_meta};
        old_entry <= {main_input && !main_pending && !main_accept && !data_issued && !queue_dequeue,
          prefetch_input && !prefetch_pending && !prefetch_accept && !prefetch_enqueue};
        old_main <= main_pending ? main_s1_owner : main_candidate;
        old_pf <= prefetch_s2_valid && prefetch_unsent_miss ? s2_owner :
          prefetch_pending ? prefetch_s1_owner : pf_candidate;
        watch_main <= {3'b000,isolated_redirect && main_input && !main_accept && !main_pending &&
          !data_issued && !queue_dequeue} |
          {1'b0,isolated_redirect && main_pending && main_unsent_miss && main_target_fresh &&
           !main_miss_valid && !main_miss_accepted && !allocation,
           isolated_redirect && main_pending && main_ready_to_deliver && !main_delivers,1'b0};
        watch_pf <= {isolated_redirect && prefetch_s2_valid && prefetch_unsent_miss &&
          prefetch_target_fresh && !prefetch_miss_accepted && !allocation,
          isolated_redirect && prefetch_pending && prefetch_software_s1 &&
          !prefetch_enqueue && !prefetch_s2_entry && prefetch_visits_meta,
          isolated_redirect && prefetch_pending && prefetch_software_s1 && !prefetch_enqueue &&
          !prefetch_s2_entry && prefetch_waits_itlb,
          isolated_redirect && prefetch_input && !prefetch_accept && !prefetch_pending && !prefetch_enqueue};
        saved_software <= prefetch_software_s2;
        queue_waiting <= !queue_enqueue && !queue_dequeue && !bpu_s2 && !bpu_s3 &&
          (fence_in_sequence || fencei) && queue_count != 0 && !queue_exception;
        fault_waiting <= !queue_enqueue && !queue_dequeue && !bpu_s2 && !bpu_s3 &&
          (fence_in_sequence || fencei) && queue_exception;
        fence_same_cycle_as_queue_flush <= fencei && !fence_in_sequence;
        old_count <= queue_count;
      end else begin
        if (main_recovered && watch_main[0]) first_main_recovery <= 1;
        if (pf_recovered && watch_pf[0]) first_pf_recovery <= 1;
        if (!old_main_dead || main_restored) watch_main <= 0;
        if (!old_pf_dead || pf_restored) watch_pf <= 0;
        if (queue_dequeue || fencei || bpu_s3 || (check_queue_clear && !queue_reset_after_flush)) begin
          queue_waiting <= 0;
          fault_waiting <= 0;
        end
      end
      if (isolated_s3 && main_pending && in_s3_window(main_s1_owner) && main_flush &&
          main_phase != NO_STAGE && !main_miss_accepted && !main_delivers) begin
        old_main <= main_s1_owner;
        old_main_phase <= main_phase;
        watch_main <= 4'b1000;
      end
      if (isolated_s3 && prefetch_pending && !prefetch_software_s1 &&
          in_s3_window(prefetch_s1_owner) && prefetch_flush && prefetch_phase != NO_QUERY &&
          !prefetch_enqueue && !prefetch_s2_entry) begin
        old_pf <= prefetch_s1_owner;
        sw_cancel_reason <= 0;
        old_pf_phase <= prefetch_phase;
        watch_pf <= 4'b0100;
      end
    end
  end

  covergroup icache_bpu_flush_cg @(posedge clock);
    option.per_instance = 1;
    main_entry_range_cp: coverpoint {entry_is_s2,previous_main_relation} iff (main_entry_ok) {
      bins s2_relations[] = {[8:12]};
      bins s3_relations[] = {[0:4]};
    }
    prefetch_entry_range_cp: coverpoint {entry_is_s2,previous_pf_relation} iff (pf_entry_ok) {
      bins s2_relations[] = {[8:12]};
      bins s3_relations[] = {[0:4]};
    }
    main_pending_range_cp: coverpoint {main_s3_relation,old_main_phase}
      iff (main_recovered && watch_main[3]) {
      bins equal_pointer[] = {[1:3]};
      bins younger[] = {[5:7]};
      bins wrap_in_range[] = {[13:15]};
    }
    prefetch_pending_range_cp: coverpoint {pf_s3_relation,old_pf_phase}
      iff (pf_recovered && watch_pf[2] && !watch_pf[3] && sw_cancel_reason == 0) {
      bins equal_pointer[] = {[1:3]};
      bins younger[] = {[5:7]};
      bins wrap_in_range[] = {[13:15]};
    }
    main_survival_range_cp: coverpoint {
      (isolated_s3 ? distance_class(main_s1_owner[56:50], bpu_s3_ftq) : kept_main_relation),
      (isolated_s3 ? main_phase : observed_main_phase)}
      iff (!reset && !redirect && !fencei && main_delivery_fire && !main_flush &&
        (isolated_s3 ? !in_s3_window(main_s1_owner) :
          kept_main_s3 && main_s1_owner == observed_main_owner)) {
      bins older[] = {[9:11]};
      bins wrap_outside[] = {[17:19]};
    }
    prefetch_survival_range_cp: coverpoint {
      (isolated_s3 ? distance_class(prefetch_s1_owner[56:50], bpu_s3_ftq) : kept_pf_relation),
      (isolated_s3 ? prefetch_phase : observed_prefetch_phase)}
      iff (!reset && !redirect && !fencei && prefetch_s2_entry && !prefetch_flush &&
        (isolated_s3 ? !prefetch_software_s1 && !in_s3_window(prefetch_s1_owner) :
          kept_prefetch_s3 && prefetch_s1_owner == observed_prefetch_owner)) {
      bins older[] = {[9:11]};
      bins wrap_outside[] = {[17:19]};
    }
    s2_main_cp: coverpoint main_entry
      iff (main_entry_ok && entry_is_s2) {
      bins preserved_and_accepted = {2'b01};
      bins cancelled = {2'b10};
    }
    s2_prefetch_cp: coverpoint pf_entry
      iff (pf_entry_ok && entry_is_s2) {
      bins preserved_and_accepted = {2'b01};
      bins cancelled = {2'b10};
    }
    s3_main_s0_cp: coverpoint main_entry
      iff (main_entry_ok && !entry_is_s2) {
      bins survivor_accepted = {2'b01};
      bins cancelled = {2'b10};
    }
    s3_prefetch_s0_cp: coverpoint pf_entry
      iff (pf_entry_ok && !entry_is_s2) {
      bins survivor_accepted = {2'b01};
      bins cancelled = {2'b10};
    }
    s3_main_cancellation_cp: coverpoint old_main_phase
      iff (main_recovered && watch_main[3]) {
      bins before_miss = {BEFORE_MISS};
      bins waiting_refill = {WAITING_REFILL};
      bins ready_response = {READY_RESPONSE};
    }
    s3_main_survival_cp: coverpoint (isolated_s3 ? main_phase : observed_main_phase)
      iff (!reset && !redirect && !fencei && main_delivery_fire &&
        ((isolated_s3 && !in_s3_window(main_s1_owner)) ||
        (kept_main_s3 && main_s1_owner == observed_main_owner))) {
      bins before_miss = {BEFORE_MISS};
      bins waiting_refill = {WAITING_REFILL};
      bins ready_response = {READY_RESPONSE};
    }
    s3_prefetch_cancellation_cp: coverpoint old_pf_phase
      iff (pf_recovered && watch_pf[2] && !watch_pf[3] && sw_cancel_reason == 0) {
      bins itlb_wait = {ITLB_WAIT};
      bins meta_query = {META_QUERY};
      bins queue_wait = {QUEUE_WAIT};
    }
    s3_prefetch_survival_cp: coverpoint (isolated_s3 ? prefetch_phase : observed_prefetch_phase)
      iff (!reset && !redirect && !fencei && prefetch_s2_entry &&
        ((isolated_s3 && !in_s3_window(prefetch_s1_owner)) ||
        (kept_prefetch_s3 && prefetch_s1_owner == observed_prefetch_owner))) {
      bins itlb_wait = {ITLB_WAIT};
      bins meta_query = {META_QUERY};
      bins queue_wait = {QUEUE_WAIT};
    }
    s2_retains_exception_cp: coverpoint queue_exception
      iff (!reset && check_s2_exception_retention && check_s2_queue && queue_state_ok && !queue_ready &&
        {queue_read_ptr, queue_write_ptr, queue_exception_ptr} == queue_positions_before_s2 &&
        queue_exception_info == exception_before_s2) {
      bins same_exception_retained = {1};
    }
    s3_pipeline_flush_cp: coverpoint {main_pending && main_flush, prefetch_pending && prefetch_flush}
      iff (!reset && bpu_s3 && !redirect) {
      bins prefetch = {2'b01};
      bins main = {2'b10};
      bins both = {2'b11};
    }
    s3_waylookup_cp: coverpoint queue_tail_drop iff (!reset && bpu_s3 && !redirect) {
      bins dropped = {1};
    }
  endgroup

  covergroup icache_redirect_flush_cg @(posedge clock);
    option.per_instance = 1;
    cancelled_main_context_cp: coverpoint main_cancel_reason
      iff (main_recovered && |watch_main[2:1] && !watch_main[3]) {
      wildcard bins before_miss_submission = {2'b1?};
      bins before_ifu_handshake = {2'b01};
    }
    cancelled_prefetch_miss_cp: coverpoint saved_software
      iff (pf_recovered && watch_pf[3]) {
      bins fdip = {0};
      bins software = {1};
    }
    software_at_redirect_cp: coverpoint sw_cancel_reason
      iff (pf_recovered && |watch_pf[2:1] && !watch_pf[3] && sw_cancel_reason != 0) {
      bins itlb_query = {2'b10};
      bins meta_query = {2'b01};
    }
    software_s0_waits_cp: coverpoint 1'b0
      iff (sw_denied && !reset && !prefetch_pending && !prefetch_s2_valid && !prefetch_enqueue) {
      bins old_request_not_accepted = {0};
    }
    entry_block_cp: coverpoint old_entry
      iff (entry_recovered) {
      bins prefetch_only = {2'b01};
      bins main_only = {2'b10};
      bins both = {2'b11};
    }
    waylookup_after_redirect_cp: coverpoint waylookup_valid iff (!reset && check_queue_clear) {
      bins unavailable = {0};
    }
    discarded_refill_cp: coverpoint {refill_corrupt, refill_prefetch}
      iff (!reset && redirect && refill_valid && suppress_writes) {
      bins fetch_clean = {2'b00};
      bins prefetch_clean = {2'b01};
      bins fetch_corrupt = {2'b10};
      bins prefetch_corrupt = {2'b11};
    }
  endgroup

  covergroup icache_fencei_cg @(posedge clock);
    option.per_instance = 1;
    associated_queue_flush_cp: coverpoint old_count
      iff (queue_waiting && queue_restored) {
      bins single_record = {1};
      bins multiple_records = {[2:32]};
    }
    associated_exception_flush_cp: coverpoint queue_restored
      iff (fault_waiting && queue_restored) {
      bins exception_context_removed = {1};
    }
    fence_queue_order_cp: coverpoint fence_same_cycle_as_queue_flush
      iff (queue_restored && queue_waiting) {
      bins earlier_invalidation = {0};
      bins same_cycle = {1};
    }
    fence_exception_order_cp: coverpoint fence_same_cycle_as_queue_flush
      iff (queue_restored && fault_waiting) {
      bins earlier_invalidation = {0};
      bins same_cycle = {1};
    }
    fence_preserves_exception_until_redirect_cp: coverpoint queue_exception
      iff (!reset && fence_only_exception && !redirect) {
      bins persists = {1};
    }
    meets_last_grant_cp: coverpoint final_grant iff (!reset && fencei && !redirect) {
      bins same_cycle = {1};
    }
    suppresses_write_cp: coverpoint {refill_corrupt, refill_prefetch}
      iff (!reset && fencei && !redirect && refill_valid && suppress_writes) {
      bins fetch_clean = {2'b00};
      bins prefetch_clean = {2'b01};
      bins fetch_corrupt = {2'b10};
      bins prefetch_corrupt = {2'b11};
    }
    cancelled_at_last_beat_cp: coverpoint release_is_prefetch
      iff (released && !fence_in_write_window) {
      bins fetch = {0};
      bins prefetch = {1};
    }
    cancelled_in_write_window_cp: coverpoint release_is_prefetch
      iff (released && fence_in_write_window && !meta_valid_bits_set) {
      bins fetch = {0};
      bins prefetch = {1};
    }
  endgroup

  icache_bpu_flush_cg bpu_flush = new;
  icache_redirect_flush_cg redirect_flush = new;
  icache_fencei_cg fencei_scope = new;
endmodule

module frontend_icache_ecc_flush_context_funcov (
  input logic clock, reset, fencei, redirect, ifu_redirect, bpu_flush,
  input logic main_to_ifu_fire, main_ecc_fire, ifu_s1_valid, ifu_s1_flush,
  input logic ifu_s2_valid, local_error,
  input logic [56:0] main_owner, ifu_s1_owner, ifu_s2_owner
);
  logic delivered_previous_cycle, clearing_context;
  logic [56:0] delivered_owner, cancelled_owner;
  always_ff @(posedge clock) begin
    if (reset) begin
      delivered_previous_cycle <= 1'b0;
      clearing_context <= 1'b0;
    end else begin
      delivered_previous_cycle <= main_to_ifu_fire && !fencei && !redirect && !bpu_flush;
      if (main_to_ifu_fire)
        delivered_owner <= main_owner;
      clearing_context <= redirect && ifu_redirect && !fencei && !bpu_flush && !local_error &&
        main_ecc_fire && delivered_previous_cycle && ifu_s1_valid && ifu_s1_flush &&
        ifu_s1_owner == delivered_owner;
      if (redirect)
        cancelled_owner <= delivered_owner;
    end
  end

  covergroup icache_redirect_ecc_context_cg @(posedge clock);
    option.per_instance = 1;
    cancelled_ecc_context_cp: coverpoint (main_ecc_fire ||
      (ifu_s1_valid && ifu_s1_owner == cancelled_owner) ||
      (ifu_s2_valid && ifu_s2_owner == cancelled_owner)) iff (!reset && clearing_context) {
      bins previous_handshake_cleared = {0};
    }
  endgroup
  icache_redirect_ecc_context_cg redirect_ecc_context = new;
endmodule

// FTQ hides both hardware candidates on the redirect edge. Use the old
// producer pointers and payloads, then observe the receiving interfaces.
module frontend_icache_redirect_entry_funcov #(
  parameter int FTQ_INDEX_WIDTH = 6
) (
  input logic clock, reset, redirect, isolated,
  input logic [FTQ_INDEX_WIDTH:0] prediction_ptr, fetch_ptr, prefetch_ptr, commit_ptr,
  input logic [56:0] fetch_owner, prefetch_owner, main_s1_owner, prefetch_s1_owner,
  input logic [56:0] main_admitted_owner, prefetch_admitted_owner,
  input logic main_matches_head, main_ready, prefetch_ready,
  input logic main_accept, prefetch_accept, prefetch_software,
  input logic queue_dequeue, data_issued, main_s1_valid, prefetch_s1_valid
);
  localparam logic [FTQ_INDEX_WIDTH:0] FTQ_LIMIT = (1 << FTQ_INDEX_WIDTH) - 1;

  function automatic logic younger(
    input logic [FTQ_INDEX_WIDTH:0] lhs, rhs
  );
    return lhs[FTQ_INDEX_WIDTH] ^ rhs[FTQ_INDEX_WIDTH] ^
      (lhs[FTQ_INDEX_WIDTH-1:0] > rhs[FTQ_INDEX_WIDTH-1:0]);
  endfunction

  wire main_waiting = younger(prediction_ptr, fetch_ptr) &&
    fetch_ptr - commit_ptr < FTQ_LIMIT && main_matches_head && main_ready;
  wire prefetch_waiting = younger(prediction_ptr, prefetch_ptr) && prefetch_ready;
  logic main_watching, prefetch_watching, main_pass, prefetch_pass;
  logic [56:0] cancelled_main, cancelled_prefetch;
  wire old_main_s1 = main_s1_valid && main_s1_owner == cancelled_main;
  wire old_prefetch_s1 = prefetch_s1_valid && prefetch_s1_owner == cancelled_prefetch;

  always_ff @(posedge clock) begin
    main_pass <= 1'b0;
    prefetch_pass <= 1'b0;
    if (reset || !isolated) begin
      main_watching <= 1'b0;
      prefetch_watching <= 1'b0;
    end else if (redirect) begin
      main_watching <= main_waiting && !main_accept && !queue_dequeue && !data_issued;
      prefetch_watching <= prefetch_waiting && !prefetch_accept;
      cancelled_main <= fetch_owner;
      cancelled_prefetch <= prefetch_owner;
    end else begin
      if (old_main_s1 || main_accept) begin
        main_watching <= 1'b0;
        main_pass <= main_watching && !old_main_s1 && main_accept &&
          main_admitted_owner != cancelled_main;
      end
      if (old_prefetch_s1 || (prefetch_accept && !prefetch_software)) begin
        prefetch_watching <= 1'b0;
        prefetch_pass <= prefetch_watching && !old_prefetch_s1 && prefetch_accept &&
          !prefetch_software && prefetch_admitted_owner != cancelled_prefetch;
      end
    end
  end

  covergroup icache_redirect_entry_cg @(posedge clock);
    option.per_instance = 1;
    cancelled_entry_cp: coverpoint {main_pass, prefetch_pass} iff (!reset) {
      wildcard bins hardware_prefetch = {2'b?1};
      wildcard bins main_fetch = {2'b1?};
    }
  endgroup
  icache_redirect_entry_cg entry = new;
endmodule
