`ifdef MEMBLOCK_RM_DCACHECTRL_EN
    dcachectrl_monitor u_dcachectrl_monitor (
        .clk(clk), .reset(U_MEMBLOCK._resetGen_o_reset),
        .a_valid(U_MEMBLOCK._inner_buffers_auto_out_a_valid),
        .a_ready(U_MEMBLOCK._inner_dcache_auto_uncache_in_a_ready),
        .a({U_MEMBLOCK.io_ooo_to_mem_lsqio_pendingPtr_flag,
            U_MEMBLOCK.io_ooo_to_mem_lsqio_pendingPtr_value,
            U_MEMBLOCK._inner_buffers_auto_out_a_bits_opcode,
            U_MEMBLOCK._inner_buffers_auto_out_a_bits_size,
            U_MEMBLOCK._inner_buffers_auto_out_a_bits_source,
            U_MEMBLOCK._inner_buffers_auto_out_a_bits_address,
            U_MEMBLOCK._inner_buffers_auto_out_a_bits_mask,
            U_MEMBLOCK._inner_buffers_auto_out_a_bits_data}),
        .d_valid(U_MEMBLOCK._inner_dcache_auto_uncache_in_d_valid),
        .d_ready(U_MEMBLOCK._inner_buffers_auto_out_d_ready),
        .d({U_MEMBLOCK._inner_dcache_auto_uncache_in_d_bits_opcode,
            U_MEMBLOCK._inner_dcache_auto_uncache_in_d_bits_size,
            U_MEMBLOCK._inner_dcache_auto_uncache_in_d_bits_source,
            U_MEMBLOCK.inner_buffers.auto_out_d_bits_denied,
            U_MEMBLOCK.inner_buffers.auto_out_d_bits_corrupt,
            U_MEMBLOCK._inner_dcache_auto_uncache_in_d_bits_data}),
        .external_a_valid(U_MEMBLOCK.auto_inner_buffers_out_a_valid),
        .external_a_ready(U_MEMBLOCK.auto_inner_buffers_out_a_ready),
        .external_a_address(U_MEMBLOCK.auto_inner_buffers_out_a_bits_address)
    );
`endif
