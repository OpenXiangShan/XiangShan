module frontend_icache_missunit_funcov #(
  parameter int NUM_MSHRS = 14,
  parameter int FETCH_MSHRS = 4,
  parameter int SOURCE_WIDTH = 4
) (
  input logic clock, reset,
  input logic fetch_valid, fetch_ready, fetch_merge,
  input logic prefetch_valid, prefetch_ready, prefetch_merge,
  input logic acquire_valid, acquire_ready, victim_selected,
  input logic [SOURCE_WIDTH-1:0] acquire_source, grant_source, response_source,
  input logic [47:0] acquire_address,
  input logic [1:0] acquire_alias,
  input logic grant_data, grant_last, grant_corrupt, grant_denied,
  input logic response_valid, response_corrupt, response_denied,
  input logic [41:0] response_block,
  input logic meta_write, data_write
);
  typedef enum logic [1:0] {NO_ERROR, HARDWARE_ERROR, ACCESS_FAULT} response_kind_t;
  logic [NUM_MSHRS-1:0] acquired, saw_first_beat, first_error, first_denied;
  logic [NUM_MSHRS-1:0][41:0] acquired_block;
  response_kind_t previous_response [NUM_MSHRS], follows_error [NUM_MSHRS];
  logic response_sample, completed_first_error, completed_last_error, completed_denied;
  logic completed_prefetch;
  response_kind_t completed_reuse;
  logic acquire_held, acquire_stable;
  logic [SOURCE_WIDTH+49:0] saved_acquire;
  wire [SOURCE_WIDTH+49:0] acquire_payload = {acquire_source, acquire_address, acquire_alias};
  wire acquire_fire = acquire_valid && acquire_ready;
  wire fetch_fire = fetch_valid && fetch_ready;
  wire prefetch_fire = prefetch_valid && prefetch_ready;
  wire response_matches = response_sample && response_valid &&
    int'(response_source) < NUM_MSHRS &&
    response_block == acquired_block[response_source];

  always_ff @(posedge clock) begin
    if (reset) begin
      acquired <= '0;
      saw_first_beat <= '0;
      first_error <= '0;
      first_denied <= '0;
      previous_response <= '{default: NO_ERROR};
      follows_error <= '{default: NO_ERROR};
      response_sample <= 1'b0;
      acquire_held <= 1'b0;
      acquire_stable <= 1'b0;
    end else begin
      response_sample <= grant_data && grant_last && int'(grant_source) < NUM_MSHRS &&
        acquired[grant_source] && saw_first_beat[grant_source];
      if (grant_data && int'(grant_source) < NUM_MSHRS && acquired[grant_source]) begin
        if (grant_last) begin
          completed_first_error <= first_error[grant_source];
          completed_last_error <= grant_corrupt;
          completed_denied <= first_denied[grant_source] || grant_denied;
          completed_prefetch <= int'(grant_source) >= FETCH_MSHRS;
          completed_reuse <= follows_error[grant_source];
          acquired[grant_source] <= 1'b0;
          saw_first_beat[grant_source] <= 1'b0;
        end else begin
          first_error[grant_source] <= grant_corrupt;
          first_denied[grant_source] <= grant_denied;
          saw_first_beat[grant_source] <= 1'b1;
        end
      end
      if (response_matches)
        previous_response[response_source] <= response_denied ? ACCESS_FAULT :
          (response_corrupt ? HARDWARE_ERROR : NO_ERROR);
      if (acquire_fire && int'(acquire_source) < NUM_MSHRS) begin
        acquired[acquire_source] <= 1'b1;
        acquired_block[acquire_source] <= acquire_address[47:6];
        saw_first_beat[acquire_source] <= 1'b0;
        follows_error[acquire_source] <= previous_response[acquire_source];
        previous_response[acquire_source] <= NO_ERROR;
      end
      if (acquire_valid && !acquire_ready) begin
        if (acquire_held) begin
          acquire_stable <= acquire_stable && saved_acquire == acquire_payload;
        end else begin
          saved_acquire <= acquire_payload;
          acquire_stable <= 1'b1;
        end
        acquire_held <= 1'b1;
      end else begin
        acquire_held <= 1'b0;
        acquire_stable <= 1'b0;
      end
    end
  end

  covergroup icache_missunit_allocation_cg @(posedge clock);
    option.per_instance = 1;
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
    bad_beat_cp: coverpoint {completed_first_error, completed_last_error, response_denied}
      iff (!reset && response_matches && response_corrupt &&
           response_denied == completed_denied && !meta_write && !data_write) {
      bins first_only = {3'b100};
      bins last_only = {3'b010};
      bins both_beats = {3'b110};
      bins access_fault[] = {3'b011, 3'b101, 3'b111};
    }
    clean_reuse_cp: coverpoint {completed_reuse, completed_prefetch}
      iff (!reset && response_matches && completed_reuse != NO_ERROR && !response_corrupt &&
           !response_denied && meta_write && data_write) {
      bins fetch_after_hardware_error = {{HARDWARE_ERROR, 1'b0}};
      bins prefetch_after_hardware_error = {{HARDWARE_ERROR, 1'b1}};
      bins fetch_after_access_fault = {{ACCESS_FAULT, 1'b0}};
      bins prefetch_after_access_fault = {{ACCESS_FAULT, 1'b1}};
    }
  endgroup

  covergroup icache_missunit_l2_backpressure_cg @(posedge clock);
    option.per_instance = 1;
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
