module frontend_icache_ecc_funcov (
  input logic clock, reset,
  input logic [56:0] response_owner,
  input logic s1_dual,
  input logic [1:0][2:0] s1_begin_bank, s1_end_bank,
  input logic [3:0][31:0] s1_map, final_map,
  input logic [3:0] s1_meta_code, final_meta_code,
  input logic [3:0][7:0] final_sets,
  input logic [1:0] s1_crosses,
  input logic [1:0] reported_severity,
  input logic [3:0] observed_meta_error,
  input logic [1:0][7:0] observed_bank_error,
  input logic [1:0][7:0][63:0] array_data,
  input logic [1:0][7:0] array_code,
  input logic [35:0] matched_delivery_tag,
  input logic delivered, enabled, flush, fencei,
  input logic read_return, new_read, ifu_stall, delivery_fire,
  input logic [3:0] matched_refill, effective_lines, multiple_ways,
  input logic [3:0][7:0] read_sets,
  input logic [3:0][3:0] read_ways,
  input logic [35:0] read_tag,
  input logic [1:0][7:0][63:0] sram_data,
  input logic [1:0][7:0] sram_code,
  input logic write_line,
  input logic [7:0] write_set,
  input logic [3:0] write_ways,
  input logic [35:0] write_tag,
  input logic [511:0] write_data,
  input logic [7:0] probe_set, selected_probe_banks,
  input logic [35:0] probe_tag,
  input logic [56:0] probe_owner, delivery_owner,
  input logic [3:0] probe_ways, resident_probe_ways,
  input logic single_probe,
  input logic clean_refill_writeback, delivery_payload_ok,
  input logic [31:0] coverage_cycle, refill_issue_cycle, refill_first_grant_cycle,
  input logic [255:0][3:0] prior_resident_ways,
  input logic [3:0][68:0] raw_meta,
  input logic [3:0][7:0][65:0] raw_data,
  input logic [3:0] sram_hit, meta_mismatch, reported_lines,
  input logic [1:0][7:0] data_corrupt_bank, sram_bank,
  input logic [1:0][2:0] first_bank, last_bank,
  input logic [1:0] cross_line,
  input logic [3:0][47:0] physical_address,
  input logic error_valid,
  input logic [47:0] reported_address,
  input logic reported_data_source
);
  // Reference contents come from a prior clean refill into the measured set/way.
  // Capture the reference on the SRAM return edge, before a later refill can replace it.
  logic [255:0][3:0] known;
  logic [35:0] stored_tag [256][4];
  logic [511:0] stored_data [256][4];
  logic [3:0] reference_valid;
  logic [3:0][511:0] reference_data;
  logic [1:0] stall_cycles;
  logic [3:0] refill_history, delivered_refill;
  logic delivered_after_stall;
  logic [2:0] sram_response_age, delivered_sram_age;
  logic stall_started_at_read, delivered_read_stall;
  logic [31:0] sram_cycle;
  logic sram_cycle_valid;
  logic [1:0] delayed_refill_kind, delivered_delayed_refill;
  wire [31:0] first_beat_after_issue = refill_first_grant_cycle - refill_issue_cycle;
  wire [31:0] first_beat_after_sram = refill_first_grant_cycle - sram_cycle;
  // The later of the two prerequisites has the smaller forward distance.
  wire [31:0] refill_delay_after_prerequisites = first_beat_after_issue < first_beat_after_sram ?
    first_beat_after_issue : first_beat_after_sram;
  wire ordered_refill = sram_cycle_valid && clean_refill_writeback &&
    first_beat_after_sram < coverage_cycle - sram_cycle &&
    first_beat_after_issue < coverage_cycle - refill_issue_cycle;
  always_ff @(posedge clock) begin
    if (reset) begin
      known <= '0;
    end else if (write_line && $onehot(write_ways)) begin
      for (int way = 0; way < 4; way++) begin
        if (write_ways[way]) begin
          known[write_set][way] <= 1'b1;
          stored_tag[write_set][way] <= write_tag;
          stored_data[write_set][way] <= write_data;
        end
      end
    end
    if (reset || fencei || flush) begin
      reference_valid <= '0;
      stall_cycles <= '0;
      refill_history <= '0;
      delivered_refill <= '0;
      delivered_after_stall <= 1'b0;
      sram_response_age <= '0;
      stall_started_at_read <= 1'b0;
      delivered_read_stall <= 1'b0;
      sram_cycle_valid <= 1'b0;
      delayed_refill_kind <= '0;
      delivered_delayed_refill <= '0;
    end else begin
      if (new_read || delivery_fire) begin
        sram_cycle_valid <= 1'b0;
        delayed_refill_kind <= '0;
      end
      if (read_return && !delivery_fire) begin
        sram_cycle <= coverage_cycle;
        sram_cycle_valid <= 1'b1;
      end
      if (ordered_refill && !new_read && !delivery_fire) begin
        if (matched_refill == 4'b0010 && refill_delay_after_prerequisites == 4)
          delayed_refill_kind <= 2'd1;
        else if (matched_refill == 4'b0001 && refill_delay_after_prerequisites == 8)
          delayed_refill_kind <= 2'd2;
      end
      if (new_read || read_return || delivery_fire) begin
        sram_response_age <= '0;
        stall_started_at_read <= read_return && !delivery_fire && ifu_stall;
      end else if (stall_started_at_read) begin
        if (!ifu_stall) stall_started_at_read <= 1'b0;
        if (sram_response_age != 7) sram_response_age <= sram_response_age + 1'b1;
      end
      if (read_return) begin
        for (int line = 0; line < 4; line++) begin
          reference_valid[line] <= 1'b0;
          for (int way = 0; way < 4; way++) begin
            if (read_ways[line][way] && known[read_sets[line]][way] &&
                stored_tag[read_sets[line]][way] == read_tag) begin
              reference_valid[line] <= 1'b1;
              reference_data[line] <= stored_data[read_sets[line]][way];
            end
          end
        end
      end
      if (delivery_fire) begin
        delivered_after_stall <= stall_cycles >= 2;
        delivered_refill <= refill_history;
        delivered_sram_age <= sram_response_age == 7 ? 3'd7 : sram_response_age + 1'b1;
        delivered_read_stall <= !read_return && stall_started_at_read;
        delivered_delayed_refill <= delayed_refill_kind;
      end
      if (new_read || delivery_fire) begin
        stall_cycles <= '0;
        refill_history <= '0;
      end else begin
        if (ifu_stall && stall_cycles != '1)
          stall_cycles <= stall_cycles + 1'b1;
        else if (!ifu_stall)
          stall_cycles <= '0;
        refill_history <= refill_history | matched_refill;
      end
    end
  end

  logic [3:0] data_corrupt;
  logic [1:0][7:0] code_flips, data_flips, parity_cancelled, other_data_changes;
  logic [3:0] data_lines_changed;
  always_comb begin
    data_corrupt = '0;
    code_flips = '0;
    data_flips = '0;
    parity_cancelled = '0;
    other_data_changes = '0;
    data_lines_changed = '0;
    for (int block = 0; block < 2; block++) begin
      for (int bank = 0; bank < 8; bank++) begin
        automatic int line = 2 * block + int'(bank < int'(first_bank[block]));
        automatic logic [63:0] reference_word = reference_data[line][64 * bank +: 64];
        if (effective_lines[line] && sram_bank[block][bank] && sram_hit[line] &&
            (cross_line[block] || bank <= int'(last_bank[block])) &&
            (bank >= int'(first_bank[block]) || bank <= int'(last_bank[block]))) begin
          data_corrupt[line] |= data_corrupt_bank[block][bank];
          if (reference_valid[line]) begin
            code_flips[block][bank] = sram_code[block][bank] != (^reference_word);
            data_flips[block][bank] = $onehot(sram_data[block][bank] ^ reference_word);
            other_data_changes[block][bank] = sram_data[block][bank] != reference_word &&
              !data_flips[block][bank];
            parity_cancelled[block][bank] = code_flips[block][bank] && data_flips[block][bank] &&
              !data_corrupt_bank[block][bank];
            data_lines_changed[line] |= code_flips[block][bank] || data_flips[block][bank];
          end
        end
      end
    end
  end

  wire [3:0] meta_error = meta_mismatch & sram_hit & effective_lines;
  wire [3:0] multihit = multiple_ways & effective_lines;
  wire [3:0] combined_error = meta_error | data_corrupt;
  wire both_on_same_line = |(meta_error & data_corrupt);
  wire only_data_codes_changed = code_flips != 0 && data_flips == 0 && other_data_changes == 0 &&
    data_corrupt == data_lines_changed;
  wire shared_error_line = (combined_error[0] && combined_error[2] &&
        physical_address[0][47:6] == physical_address[2][47:6]) ||
      (combined_error[0] && combined_error[3] &&
        physical_address[0][47:6] == physical_address[3][47:6]) ||
      (combined_error[1] && combined_error[2] &&
        physical_address[1][47:6] == physical_address[2][47:6]) ||
      (combined_error[1] && combined_error[3] &&
        physical_address[1][47:6] == physical_address[3][47:6]);

  logic [255:0][3:0] fenced_ways;
  logic previous_fence;
  logic [3:0] raw_matches, dirty_meta;
  logic [7:0] raw_code_flip, raw_data_flip;
  logic raw_other_change;
  logic [4:0] residual_fault, delivered_residual;
  logic [7:0] residual_code_banks, residual_data_banks;
  logic [7:0] delivered_residual_code, delivered_residual_data;
  logic [56:0] residual_owner;
  logic [43:0] residual_key;
  logic recovery_write_seen, delivered_recovery;
  logic coexist_faults, delivered_coexist;
  logic inactive_bank_fault, delivered_inactive_bank_fault;
  logic [1:0] raw_code_selection, delivered_code_selection;
  wire [7:0] raw_changed_banks = raw_code_flip | raw_data_flip;

  // The raw SRAM view observes unselected banks and the invalidated ways before
  // a new refill overwrites them. The valid mask still comes from the MetaArray.
  always_comb begin
    raw_matches = '0;
    dirty_meta = '0;
    raw_code_flip = '0;
    raw_data_flip = '0;
    raw_other_change = 1'b0;
    for (int way = 0; way < 4; way++) begin
      raw_matches[way] = raw_meta[way][68:33] == probe_tag &&
        (probe_ways[way] || fenced_ways[probe_set][way]);
      dirty_meta[way] = raw_matches[way] && (^{raw_meta[way]}) != 0;
      if (raw_matches[way] && known[probe_set][way] && stored_tag[probe_set][way] == probe_tag) begin
        for (int bank = 0; bank < 8; bank++) begin
          automatic logic [63:0] clean_word = stored_data[probe_set][way][64 * bank +: 64];
          automatic logic [63:0] raw_word = raw_data[way][bank][65:2];
          raw_code_flip[bank] |= raw_data[way][bank][1] != (^clean_word);
          raw_data_flip[bank] |= $onehot(raw_word ^ clean_word);
          raw_other_change |= raw_word != clean_word && !$onehot(raw_word ^ clean_word);
        end
      end
    end
  end
  always_ff @(posedge clock) begin
    previous_fence <= !reset && fencei;
    if (reset) begin
      fenced_ways <= '0;
    end else if (fencei && !previous_fence) begin
      fenced_ways <= prior_resident_ways;
    end else if (write_line) begin
      fenced_ways[write_set] <= fenced_ways[write_set] & ~write_ways;
    end

    if (reset || flush || fencei) begin
      residual_fault <= '0;
      delivered_residual <= '0;
      recovery_write_seen <= 1'b0;
      delivered_recovery <= 1'b0;
      coexist_faults <= 1'b0;
      delivered_coexist <= 1'b0;
      inactive_bank_fault <= 1'b0;
      delivered_inactive_bank_fault <= 1'b0;
      raw_code_selection <= '0;
      delivered_code_selection <= '0;
      residual_code_banks <= '0;
      residual_data_banks <= '0;
      delivered_residual_code <= '0;
      delivered_residual_data <= '0;
    end else begin
      if (new_read) begin
        residual_fault <= '0;
        residual_owner <= probe_owner;
        residual_key <= {probe_tag, probe_set};
        residual_code_banks <= raw_code_flip;
        residual_data_banks <= raw_data_flip;
        recovery_write_seen <= 1'b0;
        if (single_probe && probe_ways == 0 && resident_probe_ways == 0 &&
            raw_matches != 0 && !raw_other_change)
          residual_fault <= {(|dirty_meta), !$onehot(raw_matches), (|raw_code_flip),
            (|raw_data_flip), (|(raw_changed_banks & selected_probe_banks))};
        coexist_faults <= (|(probe_ways & dirty_meta)) && !$onehot0(probe_ways);
        inactive_bank_fault <= single_probe && $onehot(probe_ways) && !raw_other_change &&
          (|(raw_changed_banks & ~selected_probe_banks)) &&
          (raw_changed_banks & selected_probe_banks) == 0;
        raw_code_selection <= single_probe && $onehot(probe_ways) && !raw_other_change &&
          raw_data_flip == 0 ? {(|(raw_code_flip & ~selected_probe_banks)),
          (|(raw_code_flip & selected_probe_banks))} : 2'b00;
      end else if (residual_fault != 0 && matched_refill[0]) begin
        // The clean return must write both arrays for the very same miss whose
        // invalidated SRAM payload was observed at acceptance.
        recovery_write_seen <= clean_refill_writeback && {write_tag, write_set} == residual_key;
      end
      if (delivery_fire) begin
        delivered_residual <= residual_fault;
        delivered_recovery <= recovery_write_seen && delivery_owner == residual_owner &&
          delivery_payload_ok;
        delivered_coexist <= coexist_faults;
        delivered_inactive_bank_fault <= inactive_bank_fault;
        delivered_code_selection <= raw_code_selection;
        delivered_residual_code <= residual_code_banks;
        delivered_residual_data <= residual_data_banks;
      end
    end
  end

  // Capture the input contract before MainPipe can hold or bypass a bank.
  // Expected selection is a function of byte range and pre-read ways only.
  logic [3:0] input_lines, captured_lines, captured_meta, captured_multi;
  logic [1:0][7:0] input_mask, captured_mask, captured_code;
  logic [1:0][7:0][63:0] captured_data;
  logic [3:0][7:0] captured_sets;
  logic [3:0][3:0] captured_ways;
  logic [3:0][31:0] captured_map;
  logic [3:0] captured_meta_code;
  logic [35:0] captured_tag;
  logic [56:0] captured_owner;
  logic [1:0][2:0] captured_first, captured_last;
  logic [255:0][3:0] pre_fence_evidence;
  logic [255:0][3:0] pre_fence_match;
  logic [3:0][68:0] saved_meta [256];
  logic [3:0][7:0][65:0] saved_data [256];
  logic [56:0] saved_owner [256];
  logic [3:0][68:0] before_clear_meta [256];
  logic [3:0][7:0][65:0] before_clear_data [256];
  logic [56:0] before_clear_owner [256];
  logic residue_checked, residue_s1;
  logic active_read, held_delivery;
  always_comb begin
    input_mask = '0;
    input_lines = '0;
    for (int b = 0; b < 2; b++) begin
      if (b == 0 || s1_dual) begin
        for (int bank = 0; bank < 8; bank++) begin
          automatic int offset = (bank - int'(s1_begin_bank[b]) + 8) % 8;
          input_mask[b][bank] = offset <= int'(s1_end_bank[b]) - int'(s1_begin_bank[b]) + (s1_crosses[b] ? 8 : 0);
        end
        input_lines[2*b] = 1;
        input_lines[2*b+1] = s1_crosses[b];
      end
    end
  end
  always_ff @(posedge clock) begin
    if (reset) begin
      pre_fence_evidence <= 0;
      pre_fence_match <= 0;
    end else if (fencei) begin
      if (!previous_fence) begin
        pre_fence_match <= pre_fence_evidence & prior_resident_ways;
        for (int i = 0; i < 256; i++) begin
          if (|pre_fence_evidence[i]) begin
            before_clear_meta[i] <= saved_meta[i];
            before_clear_data[i] <= saved_data[i];
            before_clear_owner[i] <= saved_owner[i];
          end
        end
      end
      pre_fence_evidence <= 0;
    end else begin
      if (new_read && single_probe && raw_matches != 0 && !raw_other_change &&
          (|dirty_meta || !$onehot(raw_matches) || |raw_changed_banks)) begin
        pre_fence_evidence[probe_set] <= raw_matches & resident_probe_ways;
        saved_meta[probe_set] <= raw_meta;
        saved_data[probe_set] <= raw_data;
        saved_owner[probe_set] <= probe_owner;
      end
      if (write_line) begin
        pre_fence_match[write_set] <= pre_fence_match[write_set] & ~write_ways;
        pre_fence_evidence[write_set] <= pre_fence_evidence[write_set] & ~write_ways;
      end
    end
    if (reset || flush || fencei) begin
      active_read <= 0;
      held_delivery <= 0;
      residue_checked <= 0;
      residue_s1 <= 0;
    end else begin
      if (new_read)
        residue_s1 <= single_probe && |raw_matches &&
          (pre_fence_match[probe_set] & raw_matches) == raw_matches &&
          before_clear_owner[probe_set] != probe_owner &&
          before_clear_meta[probe_set] == raw_meta && before_clear_data[probe_set] == raw_data;
      if (delivery_fire) residue_checked <= residue_s1;
      if (delivery_fire) begin
        active_read <= 0;
        held_delivery <= 0;
      end
      if (read_return) begin
        active_read <= 1;
        captured_owner <= response_owner;
        captured_tag <= read_tag;
        captured_sets <= read_sets;
        captured_ways <= read_ways;
        captured_lines <= input_lines;
        captured_first <= s1_begin_bank;
        captured_last <= s1_end_bank;
        captured_map <= s1_map;
        captured_meta_code <= s1_meta_code;
        captured_data <= array_data;
        captured_code <= array_code;
        captured_mask <= input_mask;
        for (int line = 0; line < 4; line++) begin
          captured_multi[line] <= !$onehot0(read_ways[line]);
          captured_meta[line] <= !$onehot0(read_ways[line]) ||
            ($onehot(read_ways[line]) && ^{read_tag,s1_map[line],s1_meta_code[line]});
        end
      end
      if (delivery_fire)
        held_delivery <= (read_return || (active_read && captured_owner == response_owner)) &&
          response_owner == delivery_owner;
      if (active_read && (response_owner != captured_owner || read_sets != captured_sets ||
          read_ways != captured_ways || read_tag != captured_tag || s1_map != captured_map ||
          s1_meta_code != captured_meta_code)) active_read <= 0;
    end
  end
  logic [3:0] predicted_data, predicted_meta;
  logic clean_readback, inputs_match;
  logic [1:0][7:0] parity_error;
  always_comb begin
    predicted_data = 0;
    predicted_meta = captured_lines & captured_meta & ~delivered_refill;
    clean_readback = 1;
    parity_error = 0;
    inputs_match = held_delivery && captured_lines == effective_lines && (captured_first[0] == first_bank[0] && captured_last[0] == last_bank[0]) &&
      (!captured_lines[2] ||
        (captured_first[1] == first_bank[1] && captured_last[1] == last_bank[1])) &&
      ((captured_multi ^ multiple_ways) & captured_lines & ~delivered_refill) == 0 &&
      ((captured_meta ^ meta_mismatch) & captured_lines & ~delivered_refill) == 0 &&
      (matched_delivery_tag == captured_tag);
    for (int line = 0; line < 4; line++) begin
      if (captured_lines[line] && !delivered_refill[line]) begin
        inputs_match &= sram_hit[line] == (|captured_ways[line]) &&
          captured_sets[line] == final_sets[line] &&
          final_map[line] == captured_map[line] && final_meta_code[line] == captured_meta_code[line];
      end
    end
    for (int block = 0; block < 2; block++) begin
      for (int bank = 0; bank < 8; bank++) begin
        automatic int line = 2 * block + int'(bank < int'(captured_first[block]));
        automatic logic selected = captured_mask[block][bank] && captured_lines[line] &&
          |captured_ways[line] && !delivered_refill[line];
        parity_error[block][bank] = ^{captured_data[block][bank],captured_code[block][bank]};
        if (selected) begin
          automatic logic [63:0] original_word = reference_data[line][64*bank +: 64];
          predicted_data[line] |= parity_error[block][bank];
          inputs_match &= sram_bank[block][bank] &&
            sram_data[block][bank] == captured_data[block][bank] &&
            sram_code[block][bank] == captured_code[block][bank] &&
            data_corrupt_bank[block][bank] == parity_error[block][bank] &&
            observed_bank_error[block][bank] == (enabled && parity_error[block][bank]);
          clean_readback &= reference_valid[line] && captured_data[block][bank] == original_word &&
            captured_code[block][bank] == ^original_word;
          if (parity_error[block][bank] && !reference_valid[line]) inputs_match = 0;
        end
      end
    end
  end

  wire [3:0] expected_fault = predicted_meta | predicted_data;
  logic [47:0] priority_address;
  logic priority_data_source;
  always_comb begin
    priority_address = '0;
    priority_data_source = 1'b0;
    for (int line = 3; line >= 0; line--) begin
      if (expected_fault[line]) begin
        priority_address = physical_address[line];
        priority_data_source = !predicted_meta[line];
      end
    end
  end
  wire [3:0] expected_corrupt = enabled ? expected_fault : 0;
  // T+1. Reported lines are held on idle cycles, error_valid is pulsed.
  wire local_result_ok = delivered && inputs_match && reported_lines == expected_corrupt &&
    ((observed_meta_error ^ (enabled ? predicted_meta : 4'b0)) &
      captured_lines & ~delivered_refill) == 0 &&
    error_valid == (|expected_corrupt) && (!error_valid ||
      (reported_address == priority_address && reported_data_source == priority_data_source &&
        reported_severity == 2'b11));
  wire local_pass = !reset && !flush && !fencei && local_result_ok;
  wire [15:0] fault_shape = {enabled,captured_lines,predicted_meta,predicted_data,
    |code_flips,|data_flips,|multiple_ways};
  wire valid_report = local_pass && enabled && |expected_fault;
  // R0 spans two lines, R1 uses one, and all three physical lines are distinct.
  wire dual_priority_layout = valid_report && captured_lines == 4'b0111 &&
    captured_multi == 0 && delivered_refill == 0 && only_data_codes_changed &&
    $onehot(code_flips) &&
    physical_address[0][47:6] != physical_address[1][47:6] &&
    physical_address[0][47:6] != physical_address[2][47:6] &&
    physical_address[1][47:6] != physical_address[2][47:6];
  wire no_report = local_pass && !error_valid && reported_lines == 0;
  wire [7:0] meta_case = {captured_lines, predicted_meta};
  wire separate_heads = physical_address[0][47:6] != physical_address[2][47:6];
  wire distinct_representative = !captured_lines[2] || separate_heads;
  wire same_line_representative = distinct_representative && predicted_meta == predicted_data &&
    only_data_codes_changed;
  wire edge_data_fault = |(code_flips[0] & 8'h81);
  wire verified_residue = enabled && no_report && residue_checked && delivered_recovery &&
    delivered_refill[0] && !sram_hit[0];
  wire [3:0] ineligible_meta_faults = meta_mismatch & ~effective_lines;
  wire [3:0] ineligible_multi = multiple_ways & ineligible_meta_faults;
  wire isolated_second_meta = !effective_lines[2] && (|ineligible_meta_faults[3:2]) &&
    !ineligible_meta_faults[1];
  wire isolated_tail_meta = !effective_lines[1] && ineligible_meta_faults == 4'b0010;
  wire lower_banks_adjacent = |(data_flips[0] & (data_flips[0] << 1));
  wire upper_banks_adjacent = |(data_flips[1] & (data_flips[1] << 1));
  wire single_data_bit_per_block = valid_report && predicted_meta == 0 && code_flips == 0 &&
    other_data_changes == 0 && predicted_data == data_lines_changed &&
    captured_lines inside {4'b0001, 4'b0101} && distinct_representative &&
    $countones(data_flips[0]) <= 1 && $countones(data_flips[1]) <= 1;
  logic [1:0] shared_bank_use;
  always_comb begin
    shared_bank_use = '0;
    for (int bank = 0; bank < 8; bank++) begin
      automatic int first_line = int'(bank < int'(captured_first[0]));
      automatic int second_line = 2 + int'(bank < int'(captured_first[1]));
      automatic logic [7:0] first_mask = '0, second_mask = '0;
      if (captured_lines[first_line] && captured_lines[second_line] &&
          captured_sets[first_line] == captured_sets[second_line] &&
          physical_address[first_line][47:6] == physical_address[second_line][47:6] &&
          captured_ways[first_line] == captured_ways[second_line] &&
          $onehot(captured_ways[first_line])) begin
        for (int b = 0; b < 8; b++) begin
          first_mask[b] = captured_mask[0][b] &&
            ((b < int'(captured_first[0])) == (first_line == 1));
          second_mask[b] = captured_mask[1][b] &&
            ((b < int'(captured_first[1])) == (second_line == 3));
        end
        if ((|(first_mask & second_mask)) && first_mask != second_mask &&
            (code_flips[0] | code_flips[1]) == (8'b1 << bank) &&
            code_flips[0][bank] == first_mask[bank] && code_flips[1][bank] == second_mask[bank])
          shared_bank_use = {second_mask[bank], first_mask[bank]};
      end
    end
  end
  // Keep line topology and bank location joint. Use separate masks for
  // faults that cancel and faults which should be observable.
  covergroup icache_ecc_snapshot_cg @(posedge clock);
    option.per_instance = 1;
    fault_location_cp: coverpoint {captured_lines,predicted_meta,predicted_data,captured_multi,
      enabled,delivered_after_stall,|delivered_refill} iff (local_pass && (|expected_fault || |parity_cancelled));
    bank_location_cp: coverpoint {first_bank,last_bank,code_flips,data_flips}
      iff (local_pass && |(data_flips | code_flips) && !(|other_data_changes));
    residue_position_cp: coverpoint {delivered_residual,selected_probe_banks}
      iff (no_report && delivered_recovery && residue_checked && |delivered_residual);
  endgroup
  icache_ecc_snapshot_cg snapshot = new;

  covergroup icache_ecc_meta_cg @(posedge clock);
    option.per_instance = 1;
    single_meta_location_cp: coverpoint meta_case
      iff (valid_report && clean_readback && predicted_data == 0 && captured_multi == 0 &&
        distinct_representative) {
      bins first_block_only = {8'h11};
      bins first_block_tail = {8'h32};
      bins second_block_head = {8'h54};
    }
    multiple_way_location_cp: coverpoint meta_case
      iff (valid_report && clean_readback && predicted_data == 0 &&
        predicted_meta == captured_multi && distinct_representative &&
        (meta_case == 8'h11 ? $countones(captured_ways[0]) == 2 :
          meta_case == 8'h54 ? (&captured_ways[2]) :
          $countones(captured_ways[0]) == 2 && $countones(captured_ways[2]) == 2)) {
      bins single_two_ways = {8'h11};
      bins second_block_all_ways = {8'h54};
      bins both_blocks_two_ways = {8'h55};
    }
    coexist_location_cp: coverpoint meta_case
      iff (valid_report && clean_readback && predicted_data == 0 &&
        predicted_meta == captured_multi && distinct_representative &&
        (!predicted_meta[0] || ^{captured_tag,captured_map[0],captured_meta_code[0]}) &&
        (!predicted_meta[2] || ^{captured_tag,captured_map[2],captured_meta_code[2]})) {
      bins first_block_only = {8'h11};
      bins second_block_only = {8'h54};
      bins both_blocks = {8'h55};
    }
    ordered_meta_reports_cp: coverpoint meta_case
      iff (valid_report && clean_readback && predicted_data == 0 && captured_multi == 0 &&
        distinct_representative) {
      bins single_cross_line = {8'h33};
      bins first_tail_and_second_head = {8'h76};
    }
    parity_and_multiple_way_cp: coverpoint delivered_coexist
      iff (valid_report && multihit[0] && data_corrupt == 0) {
      bins both_faults_in_first_line = {1};
    }
    invalid_meta_payload_cp: coverpoint {meta_mismatch[1] && !effective_lines[1],
      (|(meta_mismatch[3:2])) && !effective_lines[2]}
      iff (enabled && no_report && combined_error == 0) {
      wildcard bins ineligible_second_block = {2'b?1};
      wildcard bins ineligible_second_line = {2'b1?};
    }
    invalid_meta_form_cp: coverpoint {isolated_second_meta, (|ineligible_multi)}
      iff (enabled && no_report && predicted_meta == 0 && predicted_data == 0 &&
        (isolated_second_meta || isolated_tail_meta)) {
      bins inactive_tail_parity = {2'b00};
      bins inactive_tail_multi = {2'b01};
      bins inactive_second_parity = {2'b10};
      bins inactive_second_multi = {2'b11};
    }
    active_meta_control_cp: coverpoint {captured_lines[2], (|captured_multi)}
      iff (valid_report && clean_readback && predicted_data == 0 &&
        (captured_lines == 4'b0011 && predicted_meta == 4'b0010 ||
         captured_lines == 4'b0101 && predicted_meta == 4'b0100)) {
      bins active_tail_parity = {2'b00};
      bins active_tail_multi = {2'b01};
      bins active_second_parity = {2'b10};
      bins active_second_multi = {2'b11};
    }
    meta_fault_form_cp: coverpoint {(|multihit), $onehot(meta_error)}
      iff (valid_report && clean_readback && meta_error != 0 && data_corrupt == 0) {
      bins single_meta_parity = {2'b01};
      bins single_multiple_way = {2'b11};
      bins ordered_parity_reports = {2'b00};
    }
    shared_meta_fault_cp: coverpoint shared_error_line
      iff (valid_report && clean_readback && captured_lines == 4'b0101 && predicted_meta == 4'b0101 &&
        captured_multi == 0 && predicted_data == 0 && physical_address[0][5:0] != physical_address[2][5:0]) {
      bins both_blocks_report_same_line = {1};
    }
    isolated_meta_error_cp: coverpoint meta_error iff (valid_report && data_corrupt == 0) {
      bins first_block_first_line = {4'b0001};
      bins first_block_second_line = {4'b0010};
      bins second_block_first_line = {4'b0100};
      bins second_block_second_line = {4'b1000};
      bins multiple_lines = {3, [5:7], [9:15]};
    }
  endgroup

  covergroup icache_ecc_data_cg @(posedge clock);
    option.per_instance = 1;
    single_data_flip_layout_cp: coverpoint {captured_lines[2], (|data_flips[1]), (|data_flips[0])}
      iff (single_data_bit_per_block) {
      bins first_block_only = {3'b001};
      bins second_block_only = {3'b110};
      bins both_blocks = {3'b111};
    }
    multi_data_flip_layout_cp: coverpoint {captured_lines[2], (|data_flips[0]),
      lower_banks_adjacent, upper_banks_adjacent}
      iff (valid_report && predicted_meta == 0 && code_flips == 0 && other_data_changes == 0 &&
        predicted_data == data_lines_changed && captured_lines inside {4'b0001, 4'b0101} &&
        distinct_representative && (!captured_lines[2] || (|data_flips[1])) &&
        ($countones(data_flips[0]) == 0 || $countones(data_flips[0]) == 2) &&
        ($countones(data_flips[1]) == 0 || $countones(data_flips[1]) == 2)) {
      bins single_adjacent = {4'b0110};
      bins second_nonadjacent = {4'b1000};
      bins dual_mixed_adjacency = {4'b1101, 4'b1110};
    }
    selected_bank_control_cp: coverpoint delivered_code_selection
      iff (enabled && predicted_meta == 0 && captured_lines == 4'b0001 &&
        (delivered_code_selection[0] ? valid_report && only_data_codes_changed : no_report)) {
      bins inactive_only = {2'b10};
      bins active_only = {2'b01};
      bins active_and_inactive = {2'b11};
    }
    data_code_location_cp: coverpoint {captured_lines, predicted_data}
      iff (valid_report && only_data_codes_changed && predicted_meta == 0 &&
        $countones(code_flips) == (predicted_data == 4'b1000 ? 2 : 1)) {
      bins first_block_only = {8'h11};
      bins first_block_tail = {8'h32};
      bins second_block_head = {8'h54};
      bins second_block_tail = {8'hd8};
    }
    mixed_bank_fault_cp: coverpoint {(|data_flips[1]), (|data_flips[0])}
      iff (valid_report && captured_lines == 4'b0101 && separate_heads && predicted_meta == 0 &&
        other_data_changes == 0 && !(|(code_flips & data_flips)) &&
        $countones(code_flips[1]) == 1 && $countones(data_flips[1]) == 1 &&
        $countones(code_flips[0]) == $countones(data_flips[0]) &&
        $countones(data_flips[0]) <= 1) {
      bins second_block_only = {2'b10};
      bins both_blocks = {2'b11};
    }
    invalid_data_payload_cp: coverpoint {
      (|(data_corrupt_bank[0] & ((8'b1 << first_bank[0]) - 1'b1))) && !cross_line[0],
      (|data_corrupt_bank[1]) && !effective_lines[2]}
      iff (enabled && no_report && combined_error == 0) {
      wildcard bins ineligible_second_block = {2'b?1};
      wildcard bins ineligible_second_line = {2'b1?};
    }
    unselected_bank_fault_cp: coverpoint delivered_inactive_bank_fault
      iff (enabled && no_report && combined_error == 0) {
      bins corrupted_unselected_bank = {1};
    }
    ordered_data_reports_cp: coverpoint data_corrupt
      iff (valid_report && meta_error == 0 && only_data_codes_changed && !shared_error_line) {
      bins first_block_head_reported = {4'b0101};
      bins first_block_tail_reported = {4'b0110};
    }
    ordered_data_locations_cp: coverpoint {captured_lines, predicted_data}
      iff (valid_report && predicted_meta == 0 && only_data_codes_changed &&
        $countones(code_flips) == 2 && distinct_representative && !shared_error_line) {
      bins single_cross_line = {8'h33};
      bins first_tail_and_second_head = {8'h76};
    }
    selected_bank_bit_changes_cp: coverpoint {(|code_flips), (|data_flips), $onehot(data_flips)}
      iff (valid_report && data_corrupt != 0 && meta_error == 0 && other_data_changes == 0 &&
        data_corrupt == data_lines_changed) {
      bins changed_codes_only = {3'b100};
      bins single_data_bit = {3'b011};
      bins one_data_bit_per_bank = {3'b010};
      bins code_and_data_detected[] = {3'b110, 3'b111};
    }
    parity_cancellation_cp: coverpoint $onehot(parity_cancelled)
      iff (no_report && enabled && meta_error == 0 && data_corrupt == 0 &&
        other_data_changes == 0 && code_flips == parity_cancelled && data_flips == parity_cancelled) {
      bins flipped_code_and_data_same_bank = {1};
    }
    data_code_after_wait_cp: coverpoint {delivered_after_stall, |delivered_refill}
      iff (valid_report && meta_error == 0 && only_data_codes_changed) {
      bins after_ifu_stall = {2'b10};
      bins after_other_line_refill = {2'b01};
      bins both = {2'b11};
    }
    one_line_ifu_hold_cp: coverpoint delivered_sram_age
      iff (valid_report && delivered_read_stall && captured_lines == 4'b0001 &&
        predicted_meta == 0 && delivered_refill == 0 &&
        only_data_codes_changed && $onehot(code_flips)) {
      bins one_cycle = {1};
      bins four_cycles = {4};
    }
    cross_line_delayed_refill_cp: coverpoint delivered_delayed_refill
      iff (valid_report && captured_lines == 4'b0011 && predicted_meta == 0 &&
        only_data_codes_changed && $onehot(code_flips) &&
        {predicted_data[1:0],delivered_refill[1:0]} inside {4'b0110,4'b1001}) {
      bins head_fault_tail_refills_after_four = {1};
      bins tail_fault_head_refills_after_eight = {2};
    }
    held_code_bank_class_cp: coverpoint edge_data_fault
      iff (valid_report && delivered_read_stall && captured_lines == 4'b0001 &&
        predicted_meta == 0 && delivered_refill == 0 && delivered_sram_age inside {1, 4} &&
        only_data_codes_changed && $onehot(code_flips)) {
      bins middle_bank = {0};
      bins boundary_bank = {1};
    }
    shared_code_bank_users_cp: coverpoint shared_bank_use
      iff (valid_report && predicted_meta == 0 && only_data_codes_changed) {
      bins first_only = {2'b01};
      bins second_only = {2'b10};
      bins both_blocks = {2'b11};
    }
    shared_data_code_cp: coverpoint shared_error_line
      iff (valid_report && meta_error == 0 && only_data_codes_changed) {
      bins both_blocks_report_same_line = {1};
    }
    isolated_data_error_cp: coverpoint data_corrupt iff (valid_report && meta_error == 0) {
      bins first_block_first_line = {4'b0001};
      bins first_block_second_line = {4'b0010};
      bins second_block_first_line = {4'b0100};
      bins second_block_second_line = {4'b1000};
      bins multiple_lines = {3, [5:7], [9:15]};
    }
  endgroup

  covergroup icache_ecc_data_bit_cg with function sample(
    int bank, bit first_bit, bit last_bit, bit rising);
    option.per_instance = 1;
    bank_cp: coverpoint bank {
      bins first = {0};
      bins middle = {[1:6]};
      bins last = {7};
    }
    bit_cp: coverpoint {last_bit, first_bit} {
      bins first = {2'b01};
      bins middle = {2'b00};
      bins last = {2'b10};
    }
    direction_cp: coverpoint rising {
      bins zero_to_one = {1};
      bins one_to_zero = {0};
    }
  endgroup
  icache_ecc_data_bit_cg data_bit_flip = new;
  always @(posedge clock) begin
    if (single_data_bit_per_block) begin
      for (int block = 0; block < 2; block++) begin
        for (int bank = 0; bank < 8; bank++) begin
          if (data_flips[block][bank]) begin
            // The gated representatives are single-line per participating block.
            automatic logic [63:0] changed = sram_data[block][bank] ^
              reference_data[2 * block][64 * bank +: 64];
            data_bit_flip.sample(bank, changed[0], changed[63], |(sram_data[block][bank] & changed));
          end
        end
      end
    end
  end

  covergroup icache_ecc_error_isolation_cg @(posedge clock);
    option.per_instance = 1;
    same_line_meta_data_cp: coverpoint meta_case
      iff (valid_report && same_line_representative && captured_multi == 0) {
      bins first_block_only = {8'h11};
      bins second_block_only = {8'h54};
      bins both_blocks = {8'h55};
    }
    same_line_multi_data_cp: coverpoint meta_case
      iff (valid_report && same_line_representative && predicted_meta == captured_multi) {
      bins first_block_only = {8'h11};
      bins second_block_only = {8'h54};
      bins both_blocks = {8'h55};
    }
    shared_line_distinct_bank_use_cp: coverpoint (data_corrupt[3:2] == meta_error[3:2])
      iff (valid_report && shared_error_line && only_data_codes_changed &&
        meta_error[1:0] != 0 && meta_error[3:2] != 0 &&
        data_corrupt[1:0] == 0 && data_corrupt[3:2] != 0 && !priority_data_source) {
      bins meta_in_both_data_only_in_second = {1};
    }
    invalidated_residue_cp: coverpoint delivered_residual
      iff (enabled && no_report && residue_checked && delivered_recovery && delivered_refill[0] && !sram_hit[0]) {
      bins meta_parity = {5'b10000};
      bins repeated_meta = {5'b01000};
      bins data_parity = {5'b00101};
      bins data_single_bit = {5'b00011};
      bins meta_and_data_faults[] = {5'b10101, 5'b10011, 5'b10111};
    }
    invalidated_residue_recovery_cp: coverpoint delivered_residual
      iff (enabled && no_report && residue_checked && delivered_recovery && delivered_refill[0] && !sram_hit[0]) {
      bins meta_parity = {5'b10000};
      bins repeated_meta = {5'b01000};
      bins data_parity = {5'b00101};
      bins data_single_bit = {5'b00011};
      bins meta_and_data_faults[] = {5'b10101, 5'b10011, 5'b10111};
    }
    invalidated_data_bank_count_cp: coverpoint {
      2'($countones(delivered_residual_code)),
      2'($countones(delivered_residual_data))}
      iff (verified_residue && !delivered_residual[4] && !delivered_residual[3] &&
        delivered_residual[0] && $countones(delivered_residual_code) <= 2 &&
        $countones(delivered_residual_data) <= 2) {
      bins one_code_bank = {4'b0100};
      bins two_code_banks = {4'b1000};
      bins one_data_bank = {4'b0001};
      bins two_data_banks = {4'b0010};
    }
    mixed_priority_cp: coverpoint {priority_data_source, effective_lines[2],
                                     both_on_same_line, |multihit}
      iff (valid_report && meta_error != 0 && only_data_codes_changed) {
      bins meta_code_reports_first = {4'b0000};
      bins data_code_reports_first = {4'b1000};
      bins dual_meta_code_reports_first = {4'b0100};
      bins dual_data_code_reports_first = {4'b1100};
      bins same_line_meta_code_only = {4'b0010};
      bins same_line_multiple_way = {4'b0011};
    }
    disabled_fault_kind_cp: coverpoint {(|meta_error), (|multihit), only_data_codes_changed}
      iff (no_report && !enabled) {
      bins meta_parity = {3'b100};
      bins multiple_way = {3'b110};
      bins data_code = {3'b001};
    }
    ecc_enable_control_cp: coverpoint {enabled, (|captured_multi), (|predicted_data)}
      iff ((enabled ? valid_report : no_report) && $onehot(expected_fault) &&
        (predicted_data == 0 ? clean_readback && predicted_meta != 0 && !delivered_coexist :
          only_data_codes_changed && $onehot(code_flips) && predicted_meta == 0)) {
      bins disabled_meta_code = {3'b000};
      bins disabled_multi_way = {3'b010};
      bins disabled_data_code = {3'b001};
      bins enabled_meta_code = {3'b100};
      bins enabled_multi_way = {3'b110};
      bins enabled_data_code = {3'b101};
    }
    simultaneous_errors_cp: coverpoint both_on_same_line
      iff (valid_report && meta_error != 0 && data_corrupt != 0) {
      bins distinct_lines = {0};
      bins shared_line = {1};
    }
    disabled_error_report_cp: coverpoint {error_valid, |reported_lines}
      iff (no_report && !enabled && |expected_fault) {
      bins suppressed = {0};
    }
  endgroup

  icache_ecc_meta_cg meta_ecc = new;
  icache_ecc_data_cg data_ecc = new;
  icache_ecc_error_isolation_cg isolation = new;
endmodule

// The integration report is three registers after MainPipe's T+1 result.
// Shift valid and the full expected payload independently for back-to-back batches.
module frontend_icache_ecc_report_funcov (
  input logic clock, reset, transfer, local_pass, dual_priority_layout,
  input logic [15:0] signature_bits,
  input logic [47:0] expected_address, beu_address,
  input logic expected_source, beu_valid, beu_source,
  input logic [1:0] beu_severity
);
  typedef struct packed {
    logic checked;
    logic expect_error;
    logic dual_priority_layout;
    logic [15:0] shape;
    logic [47:0] address;
    logic source;
  } report_t;
  report_t reports [3];
  logic handshake_q, previous_error;
  wire error_expected = signature_bits[15] && |signature_bits[10:3];
  wire beu_match = !reset && reports[2].checked && beu_valid == reports[2].expect_error &&
    (!beu_valid || (beu_severity == 3 && beu_address == reports[2].address &&
      beu_source == reports[2].source));
  always_ff @(posedge clock) begin
    if (reset) begin
      handshake_q <= 0;
      reports <= '{default: '0};
      previous_error <= 0;
    end else begin
      handshake_q <= transfer;
      reports[0] <= {handshake_q && local_pass, error_expected, dual_priority_layout, signature_bits,
        expected_address, expected_source};
      reports[1] <= reports[0];
      reports[2] <= reports[1];
      previous_error <= beu_match && beu_valid;
    end
  end
  covergroup icache_ecc_integration_cg @(posedge clock);
    option.per_instance = 1;
    report_t4_cp: coverpoint reports[2].shape iff (beu_match);
    dual_priority_position_cp: coverpoint {reports[2].shape[10:3], reports[2].source}
      iff (beu_match && reports[2].dual_priority_layout) {
      bins r0_tail_meta_r1_head_data = {9'b0010_0100_0};
      bins r0_tail_data_r1_head_meta = {9'b0100_0010_1};
    }
    report_source_cp: coverpoint {beu_valid,beu_valid && beu_source} iff (beu_match) {
      bins address_error = {2'b10};
      bins data_error = {2'b11};
      bins no_error = {2'b00};
    }
    consecutive_cp: coverpoint beu_valid iff (beu_match && previous_error) {
      bins independent_reports = {1};
      bins no_second_error = {0};
    }
  endgroup
  icache_ecc_integration_cg integration = new;
endmodule
