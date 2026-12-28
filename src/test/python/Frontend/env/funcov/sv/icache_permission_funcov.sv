module frontend_icache_permission_funcov (
  input logic clock, reset,
  input logic accept, flush, deliver,
  input logic demand_miss_fire, backend_exception,
  input logic [2:0] itlb_exception, delivered_exception,
  input logic pmp_fault, pmp_mmio, pmp_mmio_expected,
  input logic [1:0] pbmt,
  input logic first_line_hit,
  input logic [56:0] request_identity, delivered_identity,
  input logic publish_translation, invalidate,
  input logic [56:0] translation_identity,
  input logic [2:0] translation_exception, translation_backend_exception,
  input logic [1:0] translation_pbmt,
  input logic [54:0] translation_gpa, delivered_gpa,
  input logic translation_nonleaf, delivered_nonleaf
);
  localparam logic [2:0] NONE = 3'd0, PF = 3'd1, GPF = 3'd2, AF = 3'd3;
  logic in_flight, sent_miss;
  logic [56:0] accepted_identity;
  localparam int FTQ_IDENTITIES = 128;
  typedef struct packed {
    logic [49:0] pc;
    logic [2:0] tlb_fault, backend_fault;
    logic [1:0] memory_type;
    logic [54:0] gpa;
    logic nonleaf;
  } translation_t;
  translation_t translations [FTQ_IDENTITIES];
  logic [FTQ_IDENTITIES-1:0] translation_present;
  translation_t accepted_translation;
  logic accepted_translation_valid;
  wire no_fetch_miss = !sent_miss && !demand_miss_fire;
  wire matching_delivery = !reset && !flush && in_flight && deliver &&
    delivered_identity == accepted_identity && !backend_exception;
  wire traced_delivery = !reset && !flush && !invalidate && in_flight && deliver &&
    delivered_identity == accepted_identity && accepted_translation_valid && no_fetch_miss;
  wire [2:0] expected_exception = accepted_translation.backend_fault != NONE
    ? accepted_translation.backend_fault : accepted_translation.tlb_fault != NONE
      ? accepted_translation.tlb_fault : pmp_fault ? AF : NONE;
  wire matching_exception = delivered_exception == expected_exception &&
    backend_exception == (accepted_translation.backend_fault != NONE);
  wire gpf_metadata_matches = delivered_exception != GPF ||
    (delivered_gpa == accepted_translation.gpa && delivered_nonleaf == accepted_translation.nonleaf);
  wire expected_fault = traced_delivery && matching_exception && gpf_metadata_matches;
  wire matching_attribute = pbmt == accepted_translation.memory_type &&
    pmp_mmio == pmp_mmio_expected;
  wire uncache_attribute = pbmt == 2'd1 || pbmt == 2'd2 || pmp_mmio;
  wire known_itlb_fault = itlb_exception inside {PF, GPF, AF};

  always_ff @(posedge clock) begin
    if (reset || invalidate) begin
      translation_present <= '0;
    end else begin
      if (accept)
        translation_present[request_identity[56:50]] <= 1'b0;
      if (publish_translation) begin
        translation_present[translation_identity[56:50]] <= 1'b1;
        translations[translation_identity[56:50]] <= {translation_identity[49:0],
          translation_exception, translation_backend_exception, translation_pbmt,
          translation_gpa, translation_nonleaf};
      end
    end
    if (reset || flush || invalidate) begin
      in_flight <= 1'b0;
      sent_miss <= 1'b0;
      accepted_translation_valid <= 1'b0;
    end else if (accept) begin
      in_flight <= 1'b1;
      accepted_identity <= request_identity;
      sent_miss <= 1'b0;
      accepted_translation <= translations[request_identity[56:50]];
      accepted_translation_valid <= translation_present[request_identity[56:50]] &&
        translations[request_identity[56:50]].pc == request_identity[49:0];
    end else if (deliver) begin
      in_flight <= 1'b0;
    end else if (in_flight) begin
      sent_miss <= sent_miss || demand_miss_fire;
    end
  end

  covergroup icache_permission_exception_cg @(posedge clock);
    option.per_instance = 1;
    primary_fault_cp: coverpoint {first_line_hit, delivered_exception, delivered_nonleaf}
      iff (expected_fault && !uncache_attribute && !pmp_fault && !backend_exception &&
           accepted_translation.tlb_fault != NONE) {
      wildcard bins miss_pf = {5'b0001?};
      bins miss_gpf_leaf = {5'b00100};
      bins miss_gpf_nonleaf = {5'b00101};
      wildcard bins miss_af = {5'b0011?};
      wildcard bins hit_pf = {5'b1001?};
      bins hit_gpf_leaf = {5'b10100};
      bins hit_gpf_nonleaf = {5'b10101};
      wildcard bins hit_af = {5'b1011?};
    }
    itlb_and_pmp_cp: coverpoint {first_line_hit, delivered_exception, delivered_nonleaf}
      iff (expected_fault && !uncache_attribute && pmp_fault && !backend_exception &&
           accepted_translation.tlb_fault != NONE) {
      wildcard bins miss_pf = {5'b0001?};
      bins miss_gpf_leaf = {5'b00100};
      bins miss_gpf_nonleaf = {5'b00101};
      wildcard bins miss_af = {5'b0011?};
      wildcard bins hit_pf = {5'b1001?};
      bins hit_gpf_leaf = {5'b10100};
      bins hit_gpf_nonleaf = {5'b10101};
      wildcard bins hit_af = {5'b1011?};
    }
    backend_only_cp: coverpoint {first_line_hit, delivered_exception}
      iff (expected_fault && backend_exception && accepted_translation.tlb_fault == NONE &&
           !pmp_fault && !uncache_attribute) {
      bins miss_pf = {4'b0001};
      bins miss_gpf = {4'b0010};
      bins miss_af = {4'b0011};
      bins hit_pf = {4'b1001};
      bins hit_gpf = {4'b1010};
      bins hit_af = {4'b1011};
    }
    backend_and_itlb_cp: coverpoint {first_line_hit, delivered_exception, accepted_translation.tlb_fault}
      iff (expected_fault && backend_exception && accepted_translation.tlb_fault != NONE &&
        !pmp_fault && !uncache_attribute) {
      bins miss_backend_pf[] = {[7'b0001001:7'b0001011]};
      bins miss_backend_gpf[] = {[7'b0010001:7'b0010011]};
      bins miss_backend_af[] = {[7'b0011001:7'b0011011]};
      bins hit_backend_pf[] = {[7'b1001001:7'b1001011]};
      bins hit_backend_gpf[] = {[7'b1010001:7'b1010011]};
      bins hit_backend_af[] = {[7'b1011001:7'b1011011]};
    }
    itlb_fault_cp: coverpoint {delivered_exception, first_line_hit}
      iff (matching_delivery && no_fetch_miss && known_itlb_fault &&
           delivered_exception == itlb_exception) {
      bins page_fault[] = {4'b0010, 4'b0011};
      bins guest_page_fault[] = {4'b0100, 4'b0101};
      bins access_fault[] = {4'b0110, 4'b0111};
    }
    pmp_denial_cp: coverpoint first_line_hit
      iff (expected_fault && pmp_fault && !backend_exception && !uncache_attribute &&
           accepted_translation.tlb_fault == NONE && delivered_exception == AF) {
      bins first_line_miss = {0};
      bins first_line_hit = {1};
    }
  endgroup

  covergroup icache_permission_memory_attribute_cg @(posedge clock);
    option.per_instance = 1;
    uncache_attribute_cp: coverpoint {pmp_mmio, pbmt, first_line_hit}
      iff (traced_delivery && matching_exception && delivered_exception == NONE &&
           matching_attribute) {
      bins noncacheable_miss = {4'b0010};
      bins noncacheable_hit = {4'b0011};
      bins io_miss = {4'b0100};
      bins io_hit = {4'b0101};
      bins pmp_mmio_miss = {4'b1000};
      bins pmp_mmio_hit = {4'b1001};
      bins noncacheable_mmio_miss = {4'b1010};
      bins noncacheable_mmio_hit = {4'b1011};
      bins io_mmio_miss = {4'b1100};
      bins io_mmio_hit = {4'b1101};
    }
  endgroup

  covergroup icache_permission_fault_attribute_priority_cg @(posedge clock);
    option.per_instance = 1;
    // Require the attribute, fault provenance and delivery to be observed together.
    uncache_fault_cp: coverpoint {first_line_hit, accepted_translation.tlb_fault,
      delivered_nonleaf, pmp_fault, pmp_mmio, pbmt}
      iff (expected_fault && matching_attribute && uncache_attribute &&
           !backend_exception && delivered_exception != NONE) {
      wildcard bins miss_itlb_only_nc_pf = {9'b0001?0001};
      bins miss_itlb_only_nc_target_gpf = {9'b001000001};
      bins miss_itlb_only_nc_guest_walk_gpf = {9'b001010001};
      wildcard bins miss_itlb_only_nc_af = {9'b0011?0001};
      wildcard bins miss_itlb_only_io_pf = {9'b0001?0010};
      bins miss_itlb_only_io_target_gpf = {9'b001000010};
      bins miss_itlb_only_io_guest_walk_gpf = {9'b001010010};
      wildcard bins miss_itlb_only_io_af = {9'b0011?0010};
      wildcard bins miss_itlb_only_pmp_mmio_pf = {9'b0001?0100};
      bins miss_itlb_only_pmp_mmio_target_gpf = {9'b001000100};
      bins miss_itlb_only_pmp_mmio_guest_walk_gpf = {9'b001010100};
      wildcard bins miss_itlb_only_pmp_mmio_af = {9'b0011?0100};
      wildcard bins miss_itlb_only_nc_mmio_pf = {9'b0001?0101};
      bins miss_itlb_only_nc_mmio_target_gpf = {9'b001000101};
      bins miss_itlb_only_nc_mmio_guest_walk_gpf = {9'b001010101};
      wildcard bins miss_itlb_only_nc_mmio_af = {9'b0011?0101};
      wildcard bins miss_itlb_only_io_mmio_pf = {9'b0001?0110};
      bins miss_itlb_only_io_mmio_target_gpf = {9'b001000110};
      bins miss_itlb_only_io_mmio_guest_walk_gpf = {9'b001010110};
      wildcard bins miss_itlb_only_io_mmio_af = {9'b0011?0110};
      wildcard bins miss_pmp_only_nc_af = {9'b0000?1001};
      wildcard bins miss_pmp_only_io_af = {9'b0000?1010};
      wildcard bins miss_pmp_only_pmp_mmio_af = {9'b0000?1100};
      wildcard bins miss_pmp_only_nc_mmio_af = {9'b0000?1101};
      wildcard bins miss_pmp_only_io_mmio_af = {9'b0000?1110};
      wildcard bins miss_itlb_and_pmp_nc_pf = {9'b0001?1001};
      bins miss_itlb_and_pmp_nc_target_gpf = {9'b001001001};
      bins miss_itlb_and_pmp_nc_guest_walk_gpf = {9'b001011001};
      wildcard bins miss_itlb_and_pmp_nc_af = {9'b0011?1001};
      wildcard bins miss_itlb_and_pmp_io_pf = {9'b0001?1010};
      bins miss_itlb_and_pmp_io_target_gpf = {9'b001001010};
      bins miss_itlb_and_pmp_io_guest_walk_gpf = {9'b001011010};
      wildcard bins miss_itlb_and_pmp_io_af = {9'b0011?1010};
      wildcard bins miss_itlb_and_pmp_pmp_mmio_pf = {9'b0001?1100};
      bins miss_itlb_and_pmp_pmp_mmio_target_gpf = {9'b001001100};
      bins miss_itlb_and_pmp_pmp_mmio_guest_walk_gpf = {9'b001011100};
      wildcard bins miss_itlb_and_pmp_pmp_mmio_af = {9'b0011?1100};
      wildcard bins miss_itlb_and_pmp_nc_mmio_pf = {9'b0001?1101};
      bins miss_itlb_and_pmp_nc_mmio_target_gpf = {9'b001001101};
      bins miss_itlb_and_pmp_nc_mmio_guest_walk_gpf = {9'b001011101};
      wildcard bins miss_itlb_and_pmp_nc_mmio_af = {9'b0011?1101};
      wildcard bins miss_itlb_and_pmp_io_mmio_pf = {9'b0001?1110};
      bins miss_itlb_and_pmp_io_mmio_target_gpf = {9'b001001110};
      bins miss_itlb_and_pmp_io_mmio_guest_walk_gpf = {9'b001011110};
      wildcard bins miss_itlb_and_pmp_io_mmio_af = {9'b0011?1110};
      wildcard bins hit_itlb_only_nc_pf = {9'b1001?0001};
      bins hit_itlb_only_nc_target_gpf = {9'b101000001};
      bins hit_itlb_only_nc_guest_walk_gpf = {9'b101010001};
      wildcard bins hit_itlb_only_nc_af = {9'b1011?0001};
      wildcard bins hit_itlb_only_io_pf = {9'b1001?0010};
      bins hit_itlb_only_io_target_gpf = {9'b101000010};
      bins hit_itlb_only_io_guest_walk_gpf = {9'b101010010};
      wildcard bins hit_itlb_only_io_af = {9'b1011?0010};
      wildcard bins hit_itlb_only_pmp_mmio_pf = {9'b1001?0100};
      bins hit_itlb_only_pmp_mmio_target_gpf = {9'b101000100};
      bins hit_itlb_only_pmp_mmio_guest_walk_gpf = {9'b101010100};
      wildcard bins hit_itlb_only_pmp_mmio_af = {9'b1011?0100};
      wildcard bins hit_itlb_only_nc_mmio_pf = {9'b1001?0101};
      bins hit_itlb_only_nc_mmio_target_gpf = {9'b101000101};
      bins hit_itlb_only_nc_mmio_guest_walk_gpf = {9'b101010101};
      wildcard bins hit_itlb_only_nc_mmio_af = {9'b1011?0101};
      wildcard bins hit_itlb_only_io_mmio_pf = {9'b1001?0110};
      bins hit_itlb_only_io_mmio_target_gpf = {9'b101000110};
      bins hit_itlb_only_io_mmio_guest_walk_gpf = {9'b101010110};
      wildcard bins hit_itlb_only_io_mmio_af = {9'b1011?0110};
      wildcard bins hit_pmp_only_nc_af = {9'b1000?1001};
      wildcard bins hit_pmp_only_io_af = {9'b1000?1010};
      wildcard bins hit_pmp_only_pmp_mmio_af = {9'b1000?1100};
      wildcard bins hit_pmp_only_nc_mmio_af = {9'b1000?1101};
      wildcard bins hit_pmp_only_io_mmio_af = {9'b1000?1110};
      wildcard bins hit_itlb_and_pmp_nc_pf = {9'b1001?1001};
      bins hit_itlb_and_pmp_nc_target_gpf = {9'b101001001};
      bins hit_itlb_and_pmp_nc_guest_walk_gpf = {9'b101011001};
      wildcard bins hit_itlb_and_pmp_nc_af = {9'b1011?1001};
      wildcard bins hit_itlb_and_pmp_io_pf = {9'b1001?1010};
      bins hit_itlb_and_pmp_io_target_gpf = {9'b101001010};
      bins hit_itlb_and_pmp_io_guest_walk_gpf = {9'b101011010};
      wildcard bins hit_itlb_and_pmp_io_af = {9'b1011?1010};
      wildcard bins hit_itlb_and_pmp_pmp_mmio_pf = {9'b1001?1100};
      bins hit_itlb_and_pmp_pmp_mmio_target_gpf = {9'b101001100};
      bins hit_itlb_and_pmp_pmp_mmio_guest_walk_gpf = {9'b101011100};
      wildcard bins hit_itlb_and_pmp_pmp_mmio_af = {9'b1011?1100};
      wildcard bins hit_itlb_and_pmp_nc_mmio_pf = {9'b1001?1101};
      bins hit_itlb_and_pmp_nc_mmio_target_gpf = {9'b101001101};
      bins hit_itlb_and_pmp_nc_mmio_guest_walk_gpf = {9'b101011101};
      wildcard bins hit_itlb_and_pmp_nc_mmio_af = {9'b1011?1101};
      wildcard bins hit_itlb_and_pmp_io_mmio_pf = {9'b1001?1110};
      bins hit_itlb_and_pmp_io_mmio_target_gpf = {9'b101001110};
      bins hit_itlb_and_pmp_io_mmio_guest_walk_gpf = {9'b101011110};
      wildcard bins hit_itlb_and_pmp_io_mmio_af = {9'b1011?1110};
    }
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

// The next page's fault has already passed through the ICache response. Pair
// that response with the IFU's actual saved-half stitch and IBuffer enqueue.
module frontend_icache_page_edge_funcov (
  input logic clock, reset, flush,
  input logic traced_page_fault,
  input logic [56:0] fault_owner,
  input logic [2:0] itlb_fault, exception_kind,
  input logic pmp_fault, fault_nonleaf,
  input logic accept_output, cross_page, adjacent_page_fault, gpf_write_matches,
  input logic accepted_fault_owner,
  input logic [56:0] selected_fault_owner,
  input logic [2:0] output_fault_kind,
  input logic [35:0] lane_enable, lane_fault, second_owner, lane_rvc, aligned_rvc,
  input logic [35:0][49:0] lane_pc,
  input logic [35:0][6:0] lane_ftq,
  input logic [35:0][31:0] lane_data, aligned_data,
  input logic [1:0][6:0] owner_ftq,
  input logic [1:0][2:0] owner_exception
);
  typedef struct packed {
    logic [49:0] pc;
    logic [2:0] tlb, merged;
    logic pmp, nonleaf;
  } fault_t;
  fault_t faults[128];
  logic [127:0] pending;
  wire [6:0] selected_ftq = selected_fault_owner[56:50];
  wire fault_t selected = faults[selected_ftq];
  wire matching_fault = !reset && !flush && accepted_fault_owner && pending[selected_ftq] &&
    selected.pc == selected_fault_owner[49:0] && selected.merged == output_fault_kind &&
    (selected.merged != 3'd2 || gpf_write_matches);
  wire coherent_fault = matching_fault && adjacent_page_fault;
  logic [6:0] current_tail_next_ftq;
  logic [49:0] current_tail_next_pc;
  logic [127:0] pending_tail;
  logic [49:0] expected_next_pc[128];
  logic [127:0] was_rvc;
  logic [127:0] delivered_owners;
  logic [49:0] current_tail_pc;
  logic [6:0] current_tail_ftq;
  int tail_copies;
  logic clean_page_tail_rvc, clean_page_tail_rvi;
  wire accepted_tail = !reset && !flush && accept_output && !cross_page &&
    (clean_page_tail_rvc != clean_page_tail_rvi) && tail_copies == 1;
  wire separate_next_fault = matching_fault && !cross_page &&
    ((pending_tail[selected_ftq] && expected_next_pc[selected_ftq] == selected.pc) ||
    (accepted_tail && current_tail_next_ftq == selected_ftq && current_tail_next_pc == selected.pc));
  wire tail_was_rvc = accepted_tail && current_tail_next_ftq == selected_ftq &&
    current_tail_next_pc == selected.pc
    ? clean_page_tail_rvc : was_rvc[selected_ftq];
  always_comb begin
    clean_page_tail_rvc = 1'b0;
    clean_page_tail_rvi = 1'b0;
    current_tail_ftq = '0;
    current_tail_pc = '0;
    delivered_owners = '0;
    tail_copies = 0;
    for (int lane = 0; lane < 36; lane++) begin
      if (accept_output && lane_enable[lane])
        delivered_owners[lane_ftq[lane]] = 1'b1;
      if (lane_enable[lane] && !lane_fault[lane] &&
          owner_exception[second_owner[lane]] == 0 &&
          lane_ftq[lane] == owner_ftq[second_owner[lane]] &&
          lane_rvc[lane] == aligned_rvc[lane] &&
          lane_data[lane] == aligned_data[lane]) begin
        clean_page_tail_rvc |= lane_rvc[lane] && (&lane_pc[lane][10:0]) &&
          lane_data[lane][1:0] != 2'b11;
        clean_page_tail_rvi |= !lane_rvc[lane] && lane_pc[lane][10:0] == 11'h7fe &&
          lane_data[lane][1:0] == 2'b11;
        if ((lane_rvc[lane] && (&lane_pc[lane][10:0]) && lane_data[lane][1:0] != 2'b11) ||
            (!lane_rvc[lane] && lane_pc[lane][10:0] == 11'h7fe && lane_data[lane][1:0] == 2'b11)) begin
          current_tail_ftq = lane_ftq[lane];
          current_tail_pc = lane_pc[lane];
        end
      end
    end
    for (int lane = 0; lane < 36; lane++)
      if (lane_enable[lane] && lane_ftq[lane] == current_tail_ftq &&
          lane_pc[lane] == current_tail_pc)
        tail_copies++;
    current_tail_next_ftq = current_tail_ftq + 7'd1;
    current_tail_next_pc = current_tail_pc + (clean_page_tail_rvc ? 50'd1 : 50'd2);
  end
  always_ff @(posedge clock) begin
    if (reset || flush) begin
      pending <= '0;
      pending_tail <= '0;
    end else begin
      pending_tail <= pending_tail & ~delivered_owners;
      if (accepted_fault_owner) begin
        pending[selected_ftq] <= 1'b0;
        pending_tail[selected_ftq] <= 1'b0;
      end
      // A normal delivery can also consume the successor before a fault.
      if (accepted_tail && !delivered_owners[current_tail_next_ftq] &&
          !(accepted_fault_owner && selected_ftq == current_tail_next_ftq)) begin
        pending_tail[current_tail_next_ftq] <= 1'b1;
        expected_next_pc[current_tail_next_ftq] <= current_tail_next_pc;
        was_rvc[current_tail_next_ftq] <= clean_page_tail_rvc;
      end
      if (traced_page_fault) begin
        pending[fault_owner[56:50]] <= 1'b1;
        faults[fault_owner[56:50]] <= {fault_owner[49:0], itlb_fault, exception_kind,
                                     pmp_fault, fault_nonleaf};
      end
    end
  end

  covergroup icache_permission_page_edge_cg @(posedge clock);
    option.per_instance = 1;
    page_tail_delivery_cp: coverpoint {clean_page_tail_rvc, clean_page_tail_rvi}
      iff (accepted_tail) {
      bins rvc_at_last_halfword = {2'b10};
      bins complete_rvi_at_last_word = {2'b01};
    }
    independent_next_page_exception_cp: coverpoint {tail_was_rvc, selected.tlb,
      selected.nonleaf, selected.pmp} iff (separate_next_fault) {
      wildcard bins rvi_then_pf = {6'b0001?0};
      bins rvi_then_leaf_gpf = {6'b001000};
      bins rvi_then_nonleaf_gpf = {6'b001010};
      wildcard bins rvi_then_itlb_af = {6'b0011?0};
      wildcard bins rvi_then_pmp_af = {6'b0000?1};
      wildcard bins rvc_then_pf = {6'b1001?0};
      bins rvc_then_leaf_gpf = {6'b101000};
      bins rvc_then_nonleaf_gpf = {6'b101010};
      wildcard bins rvc_then_itlb_af = {6'b1011?0};
      wildcard bins rvc_then_pmp_af = {6'b1000?1};
    }
    next_page_itlb_cp: coverpoint {selected.tlb, selected.nonleaf}
      iff (coherent_fault && !selected.pmp) {
      wildcard bins pf = {4'b001?};
      bins leaf_gpf = {4'b0100};
      bins nonleaf_gpf = {4'b0101};
      wildcard bins af = {4'b011?};
    }
    next_page_pmp_cp: coverpoint selected.merged
      iff (coherent_fault && selected.pmp && selected.tlb == 0) {
      bins execution_af = {3'd3};
    }
    next_page_both_cp: coverpoint {selected.tlb, selected.nonleaf}
      iff (coherent_fault && selected.pmp && selected.merged == selected.tlb) {
      wildcard bins pf_over_pmp = {4'b001?};
      bins leaf_gpf_over_pmp = {4'b0100};
      bins nonleaf_gpf_over_pmp = {4'b0101};
      wildcard bins both_af = {4'b011?};
    }
  endgroup
  icache_permission_page_edge_cg page_edge = new;
endmodule
