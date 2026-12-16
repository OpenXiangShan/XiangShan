`ifdef MEMBLOCK_RM_DCACHECTRL_EN
`define DCACHECTRL_PSEUDO_PORT(P) \
    {P.io_in_ready & P.io_in_valid, P.io_out_ready & P.io_out_valid, P.io_out_valid, \
     P.io_in_bits_7_valid, P.io_in_bits_6_valid, P.io_in_bits_5_valid, P.io_in_bits_4_valid, \
     P.io_in_bits_3_valid, P.io_in_bits_2_valid, P.io_in_bits_1_valid, P.io_in_bits_0_valid, \
     P.io_out_bits_7_valid, P.io_out_bits_6_valid, P.io_out_bits_5_valid, P.io_out_bits_4_valid, \
     P.io_out_bits_3_valid, P.io_out_bits_2_valid, P.io_out_bits_1_valid, P.io_out_bits_0_valid, \
     P.io_in_bits_7_mask, P.io_in_bits_6_mask, P.io_in_bits_5_mask, P.io_in_bits_4_mask, \
     P.io_in_bits_3_mask, P.io_in_bits_2_mask, P.io_in_bits_1_mask, P.io_in_bits_0_mask, \
     P.io_out_bits_7_mask, P.io_out_bits_6_mask, P.io_out_bits_5_mask, P.io_out_bits_4_mask, \
     P.io_out_bits_3_mask, P.io_out_bits_2_mask, P.io_out_bits_1_mask, P.io_out_bits_0_mask}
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
        .tag_probe(`DCACHECTRL_PSEUDO_PORT(U_MEMBLOCK.inner_dcache.dcache.cacheCtrlOpt.CtrlUnitPseudoErrorPipelineConnect0)),
        .data_probe(`DCACHECTRL_PSEUDO_PORT(U_MEMBLOCK.inner_dcache.dcache.cacheCtrlOpt.CtrlUnitPseudoErrorPipelineConnect1)),
        .external_a_valid(U_MEMBLOCK.auto_inner_buffers_out_a_valid),
        .external_a_ready(U_MEMBLOCK.auto_inner_buffers_out_a_ready),
        .external_a_address(U_MEMBLOCK.auto_inner_buffers_out_a_bits_address)
    );
`undef DCACHECTRL_PSEUDO_PORT
`endif
