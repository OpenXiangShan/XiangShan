module frontend_icache_permission_funcov (
  input logic clock, reset,
  input logic accept, flush, deliver,
  input logic demand_miss_fire, backend_exception,
  input logic [2:0] itlb_exception, delivered_exception,
  input logic pmp_fault, pmp_mmio,
  input logic [1:0] pbmt,
  input logic first_line_hit,
  input logic [56:0] request_identity, delivered_identity
);
  localparam logic [2:0] NONE = 3'd0, PF = 3'd1, GPF = 3'd2, AF = 3'd3;
  logic in_flight, sent_miss;
  logic [56:0] accepted_identity;
  wire no_fetch_miss = !sent_miss && !demand_miss_fire;
  wire matching_delivery = !reset && !flush && in_flight && deliver &&
    delivered_identity == accepted_identity && !backend_exception;
  wire known_itlb_fault = itlb_exception inside {PF, GPF, AF};

  always_ff @(posedge clock) begin
    if (reset || flush) begin
      in_flight <= 1'b0;
      sent_miss <= 1'b0;
    end else if (accept) begin
      in_flight <= 1'b1;
      accepted_identity <= request_identity;
      sent_miss <= 1'b0;
    end else if (deliver) begin
      in_flight <= 1'b0;
    end else if (in_flight) begin
      sent_miss <= sent_miss || demand_miss_fire;
    end
  end

  covergroup icache_permission_exception_cg @(posedge clock);
    option.per_instance = 1;
    itlb_fault_cp: coverpoint {delivered_exception, first_line_hit}
      iff (matching_delivery && no_fetch_miss && known_itlb_fault &&
           delivered_exception == itlb_exception) {
      bins page_fault[] = {4'b0010, 4'b0011};
      bins guest_page_fault[] = {4'b0100, 4'b0101};
      bins access_fault[] = {4'b0110, 4'b0111};
    }
    pmp_denial_cp: coverpoint first_line_hit
      iff (matching_delivery && no_fetch_miss && pmp_fault &&
           itlb_exception == NONE && delivered_exception == AF) {
      bins first_line_miss = {0};
      bins first_line_hit = {1};
    }
  endgroup

  covergroup icache_permission_memory_attribute_cg @(posedge clock);
    option.per_instance = 1;
    uncache_attribute_cp: coverpoint {pmp_mmio, pbmt, first_line_hit}
      iff (matching_delivery && no_fetch_miss && itlb_exception == NONE &&
           delivered_exception == NONE && !pmp_fault) {
      bins pbmt_noncacheable[] = {4'b0010, 4'b0011};
      bins pbmt_io[] = {4'b0100, 4'b0101};
      bins pmp_mmio[] = {4'b1000, 4'b1001};
    }
  endgroup

  covergroup icache_permission_fault_attribute_priority_cg @(posedge clock);
    option.per_instance = 1;
    exception_with_uncache_cp: coverpoint {delivered_exception, pmp_mmio, pbmt}
      iff (matching_delivery && no_fetch_miss &&
           ((known_itlb_fault && delivered_exception == itlb_exception) ||
            (itlb_exception == NONE && pmp_fault && delivered_exception == AF))) {
      wildcard bins noncacheable = {6'b????01};
      wildcard bins io = {6'b????10};
      wildcard bins pmp_mmio = {6'b???100};
    }
  endgroup

  icache_permission_exception_cg exception_delivery = new;
  icache_permission_memory_attribute_cg memory_attribute = new;
  icache_permission_fault_attribute_priority_cg fault_priority = new;
endmodule
