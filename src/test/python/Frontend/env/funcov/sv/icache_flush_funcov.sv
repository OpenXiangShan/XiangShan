module frontend_icache_flush_funcov (
  input logic clock, reset,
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

  logic abort_main_miss, abort_main_response, abort_pf_s2;
  logic cancelled_pf_software, abort_sw_itlb, abort_sw_meta;
  logic fence_in_sequence, fence_redirect_normal, fence_redirect_exception;
  logic fence_only_exception, fence_had_exception;
  logic [5:0] old_queue_count;
  always_ff @(posedge clock) begin
    if (reset) begin
      abort_main_miss <= 1'b0;
      abort_main_response <= 1'b0;
      abort_pf_s2 <= 1'b0;
      abort_sw_itlb <= 1'b0;
      abort_sw_meta <= 1'b0;
      fence_in_sequence <= 1'b0;
      fence_redirect_normal <= 1'b0;
      fence_redirect_exception <= 1'b0;
      fence_only_exception <= 1'b0;
      fence_had_exception <= 1'b0;
    end else begin
      abort_main_miss <= redirect && main_pending && main_unsent_miss && !main_miss_accepted;
      abort_main_response <= redirect && main_pending && main_ready_to_deliver && !main_delivers;
      abort_pf_s2 <= redirect && prefetch_s2_valid && prefetch_unsent_miss && !prefetch_miss_accepted;
      cancelled_pf_software <= prefetch_software_s2;
      abort_sw_itlb <= redirect && prefetch_pending && prefetch_software_s1 &&
        prefetch_waits_itlb && !prefetch_enqueue && !prefetch_s2_entry;
      abort_sw_meta <= redirect && prefetch_pending && prefetch_software_s1 &&
        prefetch_visits_meta && !prefetch_enqueue && !prefetch_s2_entry;
      fence_redirect_normal <= (fence_in_sequence || fencei) && redirect &&
        !queue_dequeue && queue_count != 0 && !queue_exception;
      fence_redirect_exception <= (fence_in_sequence || fencei) && redirect &&
        !queue_dequeue && queue_exception && (fencei || fence_had_exception);
      fence_only_exception <= fence_only_exception || (fencei && !redirect && queue_exception);
      if (fencei && !redirect) begin
        fence_in_sequence <= 1'b1;
        fence_had_exception <= queue_exception;
      end else if (redirect) begin
        fence_in_sequence <= 1'b0;
        fence_had_exception <= 1'b0;
        fence_only_exception <= 1'b0;
      end
      if (redirect)
        old_queue_count <= queue_count;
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
  logic cancelled_main_s3, cancelled_prefetch_s3, kept_main_s3, kept_prefetch_s3;
  logic [56:0] observed_main_owner, observed_prefetch_owner;
  main_state_t observed_main_phase;
  prefetch_state_t observed_prefetch_phase;
  logic check_s2_exception_retention;
  logic [17:0] queue_positions_before_s2;
  logic [58:0] exception_before_s2;
  always_ff @(posedge clock) begin
    if (reset || redirect || fencei) begin
      cancelled_main_s3 <= 1'b0;
      cancelled_prefetch_s3 <= 1'b0;
      kept_main_s3 <= 1'b0;
      kept_prefetch_s3 <= 1'b0;
      check_s2_exception_retention <= 1'b0;
    end else begin
      cancelled_main_s3 <= 1'b0;
      cancelled_prefetch_s3 <= 1'b0;
      if (isolated_s3) begin
        if (main_pending && main_phase != NO_STAGE) begin
          observed_main_owner <= main_s1_owner;
          observed_main_phase <= main_phase;
          cancelled_main_s3 <= in_s3_window(main_s1_owner) && main_flush &&
            !main_miss_accepted && !main_delivers;
          kept_main_s3 <= !in_s3_window(main_s1_owner) && !main_flush && !main_delivery_fire;
        end
        if (prefetch_pending && !prefetch_software_s1 && prefetch_phase != NO_QUERY) begin
          observed_prefetch_owner <= prefetch_s1_owner;
          observed_prefetch_phase <= prefetch_phase;
          cancelled_prefetch_s3 <= in_s3_window(prefetch_s1_owner) && prefetch_flush &&
            !prefetch_enqueue && !prefetch_s2_entry;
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

  covergroup icache_bpu_flush_cg @(posedge clock);
    option.per_instance = 1;
    s2_main_cp: coverpoint {main_entry_cancel, main_accept}
      iff (!reset && bpu_s2 && !bpu_s3 && !redirect && main_input) {
      bins preserved_and_accepted = {2'b01};
      bins cancelled = {2'b10};
    }
    s2_prefetch_cp: coverpoint {prefetch_entry_cancel, prefetch_accept}
      iff (!reset && bpu_s2 && !bpu_s3 && !redirect && prefetch_input) {
      bins preserved_and_accepted = {2'b01};
      bins cancelled = {2'b10};
    }
    s3_main_s0_cp: coverpoint {main_entry_cancel, main_accept}
      iff (!reset && bpu_s3 && !bpu_s2 && !redirect && !fencei && main_input && main_s0_ready) {
      bins survivor_accepted = {2'b01};
      bins cancelled = {2'b10};
    }
    s3_prefetch_s0_cp: coverpoint {prefetch_entry_cancel, prefetch_accept}
      iff (!reset && bpu_s3 && !bpu_s2 && !redirect && !fencei &&
        prefetch_input && prefetch_s0_ready && !prefetch_software_s0) {
      bins survivor_accepted = {2'b01};
      bins cancelled = {2'b10};
    }
    s3_main_cancellation_cp: coverpoint observed_main_phase
      iff (!reset && cancelled_main_s3 && !main_pending) {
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
    s3_prefetch_cancellation_cp: coverpoint observed_prefetch_phase
      iff (!reset && cancelled_prefetch_s3 && !prefetch_pending && !prefetch_waits_itlb) {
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
      iff (!reset && check_s2_exception_retention &&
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
    cancelled_main_context_cp: coverpoint {abort_main_miss, abort_main_response}
      iff (!reset && !main_pending) {
      wildcard bins before_miss_submission = {2'b1?};
      bins before_ifu_handshake = {2'b01};
    }
    cancelled_prefetch_miss_cp: coverpoint cancelled_pf_software
      iff (!reset && abort_pf_s2 && !prefetch_s2_valid) {
      bins fdip = {0};
      bins software = {1};
    }
    software_at_redirect_cp: coverpoint {abort_sw_itlb, abort_sw_meta}
      iff (!reset && !prefetch_pending) {
      bins itlb_query = {2'b10};
      bins meta_query = {2'b01};
    }
    software_s0_waits_cp: coverpoint prefetch_accept
      iff (!reset && redirect && !fencei && prefetch_input && prefetch_software_s0 &&
        prefetch_s0_ready && !prefetch_enqueue) {
      bins old_request_not_accepted = {0};
    }
    entry_block_cp: coverpoint {main_input && !main_accept, prefetch_input && !prefetch_accept}
      iff (!reset && redirect) {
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
    associated_queue_flush_cp: coverpoint old_queue_count
      iff (fence_redirect_normal && queue_reset_after_flush && !queue_enqueue) {
      bins single_record = {1};
      bins multiple_records = {[2:32]};
    }
    associated_exception_flush_cp: coverpoint queue_reset_after_flush
      iff (!reset && fence_redirect_exception) {
      bins exception_context_removed = {1};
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
