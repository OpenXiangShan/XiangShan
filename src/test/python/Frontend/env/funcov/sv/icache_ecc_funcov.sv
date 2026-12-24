module frontend_icache_ecc_funcov (
  input logic clock, reset,
  input logic delivered, enabled,
  input logic [3:0] sram_hit, meta_mismatch, reported_lines,
  input logic [1:0][7:0] data_corrupt_bank, sram_bank,
  input logic [1:0][2:0] first_bank, last_bank,
  input logic [1:0] cross_line,
  input logic [3:0][41:0] physical_lines,
  input logic error_valid,
  input logic [41:0] reported_block
);
  logic [3:0] data_corrupt, reported_identity;
  always_comb begin
    data_corrupt = '0;
    reported_identity = '0;
    for (int slot = 0; slot < 2; slot++) begin
      for (int bank = 0; bank < 8; bank++) begin
        if (data_corrupt_bank[slot][bank] && sram_bank[slot][bank]) begin
          if (bank >= int'(first_bank[slot]) &&
              (cross_line[slot] || bank <= int'(last_bank[slot])))
            data_corrupt[2 * slot] = sram_hit[2 * slot];
          if (cross_line[slot] && bank <= int'(last_bank[slot]))
            data_corrupt[2 * slot + 1] = sram_hit[2 * slot + 1];
        end
      end
      reported_identity[2 * slot] = physical_lines[2 * slot] == reported_block;
      reported_identity[2 * slot + 1] = physical_lines[2 * slot + 1] == reported_block;
    end
  end

  wire [3:0] meta_error = meta_mismatch & sram_hit;
  wire valid_report = !reset && delivered && enabled && error_valid &&
    (|(reported_identity & reported_lines)) &&
    reported_lines == (meta_error | data_corrupt);
  wire both_on_same_line = |(meta_error & data_corrupt);

  covergroup icache_ecc_meta_cg @(posedge clock);
    option.per_instance = 1;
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
    isolated_data_error_cp: coverpoint data_corrupt iff (valid_report && meta_error == 0) {
      bins first_block_first_line = {4'b0001};
      bins first_block_second_line = {4'b0010};
      bins second_block_first_line = {4'b0100};
      bins second_block_second_line = {4'b1000};
      bins multiple_lines = {3, [5:7], [9:15]};
    }
  endgroup

  covergroup icache_ecc_error_isolation_cg @(posedge clock);
    option.per_instance = 1;
    simultaneous_errors_cp: coverpoint both_on_same_line
      iff (valid_report && meta_error != 0 && data_corrupt != 0) {
      bins distinct_lines = {0};
      bins shared_line = {1};
    }
    disabled_error_report_cp: coverpoint {error_valid, |reported_lines}
      iff (!reset && delivered && !enabled && (meta_error != 0 || data_corrupt != 0)) {
      bins suppressed = {0};
    }
  endgroup

  icache_ecc_meta_cg meta_ecc = new;
  icache_ecc_data_cg data_ecc = new;
  icache_ecc_error_isolation_cg isolation = new;
endmodule
