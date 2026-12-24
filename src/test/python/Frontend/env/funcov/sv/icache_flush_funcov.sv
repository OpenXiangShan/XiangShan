module frontend_icache_flush_funcov (
  input logic clock, reset,
  input logic bpu_s2, bpu_s3, redirect, fencei,
  input logic prefetch_input, prefetch_accept, prefetch_pending, prefetch_flush,
  input logic main_input, main_accept, main_pending, main_flush,
  input logic prefetch_entry_cancel, main_entry_cancel,
  input logic queue_tail_drop,
  input logic final_grant, refill_valid, refill_corrupt, refill_prefetch,
  input logic meta_write_valid, data_write_valid,
  input logic waylookup_valid
);
  logic check_queue_clear;
  always_ff @(posedge clock) begin
    if (reset)
      check_queue_clear <= 1'b0;
    else
      check_queue_clear <= redirect && waylookup_valid;
  end

  wire suppress_writes = !meta_write_valid && !data_write_valid;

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
  endgroup

  icache_bpu_flush_cg bpu_flush = new;
  icache_redirect_flush_cg redirect_flush = new;
  icache_fencei_cg fencei_scope = new;
endmodule
