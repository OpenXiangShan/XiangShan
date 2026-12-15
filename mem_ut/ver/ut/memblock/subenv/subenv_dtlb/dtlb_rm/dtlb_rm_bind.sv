`ifndef MEMBLOCK_DTLB_RM_BIND_SV
`define MEMBLOCK_DTLB_RM_BIND_SV
`include "memblock_compile_params.svh"
`ifdef MEMBLOCK_RM_DTLB_EN
// V2 RTL 3624cdcaa6。结构布局见 dtlb_rm_types.sv。数组从高下标到低下标。
`define DTLB_RM_COMMON { \
    io_csr_satp_mode, io_csr_vsatp_mode, io_csr_hgatp_mode, io_csr_satp_asid, io_csr_vsatp_asid, io_csr_hgatp_vmid, \
    io_csr_satp_changed, io_csr_vsatp_changed, io_csr_hgatp_changed, io_csr_priv_virt_changed, io_csr_mbmc_BME, \
    io_csr_mbmc_CMODE, io_csr_priv_mxr, io_csr_priv_sum, io_csr_priv_vmxr, io_csr_priv_vsum, io_csr_priv_virt, \
    io_csr_priv_spvp, io_csr_priv_debug, io_csr_pfRefresh_enable, io_csr_priv_imode, io_csr_priv_dmode, \
    io_csr_pmm_mseccfg, io_csr_pmm_menvcfg, io_csr_pmm_henvcfg, io_csr_pmm_hstatus, io_csr_pmm_senvcfg, \
    io_sfence_valid, io_sfence_bits_rs1, io_sfence_bits_rs2, io_sfence_bits_flushPipe, io_sfence_bits_hv, \
    io_sfence_bits_hg, io_sfence_bits_addr, io_sfence_bits_id, io_redirect_valid, io_redirect_bits_level, \
    io_redirect_bits_robIdx_flag, io_redirect_bits_robIdx_value, io_robPendingPtr_flag, io_robPendingPtr_value, \
    io_ptw_resp_valid, io_ptw_resp_bits_s2xlate, io_ptw_resp_bits_s1_entry_tag, io_ptw_resp_bits_s1_entry_asid, \
    io_ptw_resp_bits_s1_entry_vmid, io_ptw_resp_bits_s1_entry_n, io_ptw_resp_bits_s1_entry_pbmt, \
    io_ptw_resp_bits_s1_entry_level, io_ptw_resp_bits_s1_pf, io_ptw_resp_bits_s1_af, io_ptw_resp_bits_s1_entry_v, \
    io_ptw_resp_bits_s1_entry_perm_d, io_ptw_resp_bits_s1_entry_perm_a, io_ptw_resp_bits_s1_entry_perm_g, \
    io_ptw_resp_bits_s1_entry_perm_u, io_ptw_resp_bits_s1_entry_perm_x, io_ptw_resp_bits_s1_entry_perm_w, \
    io_ptw_resp_bits_s1_entry_perm_r, io_ptw_resp_bits_s1_entry_ppn, io_ptw_resp_bits_s1_addr_low, \
    io_ptw_resp_bits_s1_ppn_low_7, io_ptw_resp_bits_s1_ppn_low_6, io_ptw_resp_bits_s1_ppn_low_5, \
    io_ptw_resp_bits_s1_ppn_low_4, io_ptw_resp_bits_s1_ppn_low_3, io_ptw_resp_bits_s1_ppn_low_2, \
    io_ptw_resp_bits_s1_ppn_low_1, io_ptw_resp_bits_s1_ppn_low_0, io_ptw_resp_bits_s1_valididx_7, \
    io_ptw_resp_bits_s1_valididx_6, io_ptw_resp_bits_s1_valididx_5, io_ptw_resp_bits_s1_valididx_4, \
    io_ptw_resp_bits_s1_valididx_3, io_ptw_resp_bits_s1_valididx_2, io_ptw_resp_bits_s1_valididx_1, \
    io_ptw_resp_bits_s1_valididx_0, io_ptw_resp_bits_s1_pteidx_7, io_ptw_resp_bits_s1_pteidx_6, \
    io_ptw_resp_bits_s1_pteidx_5, io_ptw_resp_bits_s1_pteidx_4, io_ptw_resp_bits_s1_pteidx_3, \
    io_ptw_resp_bits_s1_pteidx_2, io_ptw_resp_bits_s1_pteidx_1, io_ptw_resp_bits_s1_pteidx_0, \
    io_ptw_resp_bits_s2_entry_tag, io_ptw_resp_bits_s2_entry_vmid, io_ptw_resp_bits_s2_entry_n, \
    io_ptw_resp_bits_s2_entry_pbmt, io_ptw_resp_bits_s2_entry_level, io_ptw_resp_bits_s2_gpf, \
    io_ptw_resp_bits_s2_gaf, 1'b0, io_ptw_resp_bits_s2_entry_perm_d, io_ptw_resp_bits_s2_entry_perm_a, \
    io_ptw_resp_bits_s2_entry_perm_g, io_ptw_resp_bits_s2_entry_perm_u, io_ptw_resp_bits_s2_entry_perm_x, \
    io_ptw_resp_bits_s2_entry_perm_w, io_ptw_resp_bits_s2_entry_perm_r, io_ptw_resp_bits_s2_entry_ppn, \
    io_ptw_resp_bits_getGpa, io_ptw_resp_bits_fromHwPrefetch }
`define DTLB_RM_WAY(P,N) { \
    P.entries_``N``_tag, P.entries_``N``_asid, P.entries_``N``_level, P.entries_``N``_ppn, P.entries_``N``_n, \
    P.entries_``N``_pbmt, P.entries_``N``_g_pbmt, P.entries_``N``_perm_pf, P.entries_``N``_perm_af, \
    P.entries_``N``_perm_v, P.entries_``N``_perm_d, P.entries_``N``_perm_a, P.entries_``N``_perm_g, \
    P.entries_``N``_perm_u, P.entries_``N``_perm_x, P.entries_``N``_perm_w, P.entries_``N``_perm_r, \
    P.entries_``N``_valididx_7, P.entries_``N``_valididx_6, P.entries_``N``_valididx_5, P.entries_``N``_valididx_4, \
    P.entries_``N``_valididx_3, P.entries_``N``_valididx_2, P.entries_``N``_valididx_1, P.entries_``N``_valididx_0, \
    P.entries_``N``_pteidx_7, P.entries_``N``_pteidx_6, P.entries_``N``_pteidx_5, P.entries_``N``_pteidx_4, \
    P.entries_``N``_pteidx_3, P.entries_``N``_pteidx_2, P.entries_``N``_pteidx_1, P.entries_``N``_pteidx_0, \
    P.entries_``N``_ppn_low_7, P.entries_``N``_ppn_low_6, P.entries_``N``_ppn_low_5, P.entries_``N``_ppn_low_4, \
    P.entries_``N``_ppn_low_3, P.entries_``N``_ppn_low_2, P.entries_``N``_ppn_low_1, P.entries_``N``_ppn_low_0, \
    P.entries_``N``_g_perm_pf, P.entries_``N``_g_perm_af, P.entries_``N``_g_perm_d, P.entries_``N``_g_perm_a, \
    P.entries_``N``_g_perm_x, P.entries_``N``_g_perm_w, P.entries_``N``_g_perm_r, P.entries_``N``_vmid, \
    P.entries_``N``_s2xlate, P.entries_``N``_entryFromHwPrefetch }
`define DTLB_RM_BANK(P) { \
    `DTLB_RM_WAY(P,47), `DTLB_RM_WAY(P,46), `DTLB_RM_WAY(P,45), `DTLB_RM_WAY(P,44), `DTLB_RM_WAY(P,43), \
    `DTLB_RM_WAY(P,42), `DTLB_RM_WAY(P,41), `DTLB_RM_WAY(P,40), `DTLB_RM_WAY(P,39), `DTLB_RM_WAY(P,38), \
    `DTLB_RM_WAY(P,37), `DTLB_RM_WAY(P,36), `DTLB_RM_WAY(P,35), `DTLB_RM_WAY(P,34), `DTLB_RM_WAY(P,33), \
    `DTLB_RM_WAY(P,32), `DTLB_RM_WAY(P,31), `DTLB_RM_WAY(P,30), `DTLB_RM_WAY(P,29), `DTLB_RM_WAY(P,28), \
    `DTLB_RM_WAY(P,27), `DTLB_RM_WAY(P,26), `DTLB_RM_WAY(P,25), `DTLB_RM_WAY(P,24), `DTLB_RM_WAY(P,23), \
    `DTLB_RM_WAY(P,22), `DTLB_RM_WAY(P,21), `DTLB_RM_WAY(P,20), `DTLB_RM_WAY(P,19), `DTLB_RM_WAY(P,18), \
    `DTLB_RM_WAY(P,17), `DTLB_RM_WAY(P,16), `DTLB_RM_WAY(P,15), `DTLB_RM_WAY(P,14), `DTLB_RM_WAY(P,13), \
    `DTLB_RM_WAY(P,12), `DTLB_RM_WAY(P,11), `DTLB_RM_WAY(P,10), `DTLB_RM_WAY(P,9), `DTLB_RM_WAY(P,8), \
    `DTLB_RM_WAY(P,7), `DTLB_RM_WAY(P,6), `DTLB_RM_WAY(P,5), `DTLB_RM_WAY(P,4), `DTLB_RM_WAY(P,3), \
    `DTLB_RM_WAY(P,2), `DTLB_RM_WAY(P,1), `DTLB_RM_WAY(P,0) }
`define DTLB_RM_VALID(P) { \
    P.v_47, P.v_46, P.v_45, P.v_44, P.v_43, P.v_42, P.v_41, P.v_40, P.v_39, P.v_38, P.v_37, P.v_36, P.v_35, P.v_34, \
    P.v_33, P.v_32, P.v_31, P.v_30, P.v_29, P.v_28, P.v_27, P.v_26, P.v_25, P.v_24, P.v_23, P.v_22, P.v_21, P.v_20, \
    P.v_19, P.v_18, P.v_17, P.v_16, P.v_15, P.v_14, P.v_13, P.v_12, P.v_11, P.v_10, P.v_9, P.v_8, P.v_7, P.v_6, \
    P.v_5, P.v_4, P.v_3, P.v_2, P.v_1, P.v_0 }

// LD 的被裁剪字段填零，present 对应位为零，比较器不会把占位值当成观测。
bind TLBNonBlock dtlb_rm_monitor #(.PORTS(4), .GROUP("LD")) u_dtlb_rm (
    .clock(clock), .reset(reset),
    .stimulus({`DTLB_RM_COMMON,
        io_requestor_3_req_valid, io_requestor_3_req_bits_vaddr, io_requestor_3_req_bits_fullva,
        io_requestor_3_req_bits_checkfullva, io_requestor_3_req_bits_cmd, io_requestor_3_req_bits_hyperinst,
        io_requestor_3_req_bits_hlvx, io_requestor_3_req_bits_size, io_requestor_3_req_bits_kill,
        io_requestor_3_req_bits_fromHwPrefetch, io_requestor_3_req_bits_no_translate, io_requestor_3_req_bits_pmp_addr,
        io_requestor_3_req_bits_frm_mabuf, io_requestor_3_req_bits_debug_robIdx_flag,
        io_requestor_3_req_bits_debug_robIdx_value, 1'b0,
        io_requestor_2_req_valid, io_requestor_2_req_bits_vaddr, io_requestor_2_req_bits_fullva,
        io_requestor_2_req_bits_checkfullva, io_requestor_2_req_bits_cmd, io_requestor_2_req_bits_hyperinst,
        io_requestor_2_req_bits_hlvx, io_requestor_2_req_bits_size, io_requestor_2_req_bits_kill,
        io_requestor_2_req_bits_fromHwPrefetch, io_requestor_2_req_bits_no_translate, io_requestor_2_req_bits_pmp_addr,
        io_requestor_2_req_bits_frm_mabuf, io_requestor_2_req_bits_debug_robIdx_flag,
        io_requestor_2_req_bits_debug_robIdx_value, io_requestor_2_req_kill,
        io_requestor_1_req_valid, io_requestor_1_req_bits_vaddr, io_requestor_1_req_bits_fullva,
        io_requestor_1_req_bits_checkfullva, io_requestor_1_req_bits_cmd, io_requestor_1_req_bits_hyperinst,
        io_requestor_1_req_bits_hlvx, io_requestor_1_req_bits_size, io_requestor_1_req_bits_kill,
        io_requestor_1_req_bits_fromHwPrefetch, io_requestor_1_req_bits_no_translate, io_requestor_1_req_bits_pmp_addr,
        io_requestor_1_req_bits_frm_mabuf, io_requestor_1_req_bits_debug_robIdx_flag,
        io_requestor_1_req_bits_debug_robIdx_value, io_requestor_1_req_kill,
        io_requestor_0_req_valid, io_requestor_0_req_bits_vaddr, io_requestor_0_req_bits_fullva,
        io_requestor_0_req_bits_checkfullva, io_requestor_0_req_bits_cmd, io_requestor_0_req_bits_hyperinst,
        io_requestor_0_req_bits_hlvx, io_requestor_0_req_bits_size, io_requestor_0_req_bits_kill,
        io_requestor_0_req_bits_fromHwPrefetch, io_requestor_0_req_bits_no_translate, io_requestor_0_req_bits_pmp_addr,
        io_requestor_0_req_bits_frm_mabuf, io_requestor_0_req_bits_debug_robIdx_flag,
        io_requestor_0_req_bits_debug_robIdx_value, io_requestor_0_req_kill}),
    .observed({
        io_requestor_3_resp_valid, io_requestor_3_resp_bits_paddr_0, 48'b0, 64'b0, 64'b0, 64'b0,
        io_requestor_3_resp_bits_pbmt_0, io_requestor_3_resp_bits_miss, 1'b0, 1'b0, 1'b0, 1'b0,
        io_requestor_3_resp_bits_excp_0_gpf_ld, 1'b0, io_requestor_3_resp_bits_excp_0_pf_ld, 1'b0,
        io_requestor_3_resp_bits_excp_0_af_ld, 1'b0, io_ptw_req_3_valid, io_ptw_req_3_bits_vpn,
        io_ptw_req_3_bits_s2xlate, io_ptw_req_3_bits_getGpa, io_ptw_req_3_bits_fromHwPrefetch, io_pmp_3_valid,
        io_pmp_3_bits_addr, io_pmp_3_bits_cmd, io_pmpMode_3, io_tlbreplay_3, io_tlbreplayWaitRob_3,
        io_requestor_2_resp_valid, io_requestor_2_resp_bits_paddr_0, io_requestor_2_resp_bits_paddr_1,
        io_requestor_2_resp_bits_gpaddr_0, io_requestor_2_resp_bits_fullva, io_requestor_2_resp_bits_triggerVa,
        io_requestor_2_resp_bits_pbmt_0, io_requestor_2_resp_bits_miss, io_requestor_2_resp_bits_fastMiss,
        io_requestor_2_resp_bits_isForVSnonLeafPTE, io_requestor_2_resp_bits_excp_0_vaNeedExt,
        io_requestor_2_resp_bits_excp_0_isHyper, io_requestor_2_resp_bits_excp_0_gpf_ld, 1'b0,
        io_requestor_2_resp_bits_excp_0_pf_ld, 1'b0, io_requestor_2_resp_bits_excp_0_af_ld, 1'b0, io_ptw_req_2_valid,
        io_ptw_req_2_bits_vpn, io_ptw_req_2_bits_s2xlate, io_ptw_req_2_bits_getGpa, io_ptw_req_2_bits_fromHwPrefetch,
        io_pmp_2_valid, io_pmp_2_bits_addr, io_pmp_2_bits_cmd, io_pmpMode_2, io_tlbreplay_2, io_tlbreplayWaitRob_2,
        io_requestor_1_resp_valid, io_requestor_1_resp_bits_paddr_0, io_requestor_1_resp_bits_paddr_1,
        io_requestor_1_resp_bits_gpaddr_0, io_requestor_1_resp_bits_fullva, io_requestor_1_resp_bits_triggerVa,
        io_requestor_1_resp_bits_pbmt_0, io_requestor_1_resp_bits_miss, io_requestor_1_resp_bits_fastMiss,
        io_requestor_1_resp_bits_isForVSnonLeafPTE, io_requestor_1_resp_bits_excp_0_vaNeedExt,
        io_requestor_1_resp_bits_excp_0_isHyper, io_requestor_1_resp_bits_excp_0_gpf_ld, 1'b0,
        io_requestor_1_resp_bits_excp_0_pf_ld, 1'b0, io_requestor_1_resp_bits_excp_0_af_ld, 1'b0, io_ptw_req_1_valid,
        io_ptw_req_1_bits_vpn, io_ptw_req_1_bits_s2xlate, io_ptw_req_1_bits_getGpa, io_ptw_req_1_bits_fromHwPrefetch,
        io_pmp_1_valid, io_pmp_1_bits_addr, io_pmp_1_bits_cmd, io_pmpMode_1, io_tlbreplay_1, io_tlbreplayWaitRob_1,
        io_requestor_0_resp_valid, io_requestor_0_resp_bits_paddr_0, io_requestor_0_resp_bits_paddr_1,
        io_requestor_0_resp_bits_gpaddr_0, io_requestor_0_resp_bits_fullva, io_requestor_0_resp_bits_triggerVa,
        io_requestor_0_resp_bits_pbmt_0, io_requestor_0_resp_bits_miss, io_requestor_0_resp_bits_fastMiss,
        io_requestor_0_resp_bits_isForVSnonLeafPTE, io_requestor_0_resp_bits_excp_0_vaNeedExt,
        io_requestor_0_resp_bits_excp_0_isHyper, io_requestor_0_resp_bits_excp_0_gpf_ld,
        io_requestor_0_resp_bits_excp_0_gpf_st, io_requestor_0_resp_bits_excp_0_pf_ld,
        io_requestor_0_resp_bits_excp_0_pf_st, io_requestor_0_resp_bits_excp_0_af_ld,
        io_requestor_0_resp_bits_excp_0_af_st, io_ptw_req_0_valid, io_ptw_req_0_bits_vpn, io_ptw_req_0_bits_s2xlate,
        io_ptw_req_0_bits_getGpa, io_ptw_req_0_bits_fromHwPrefetch, io_pmp_0_valid, io_pmp_0_bits_addr,
        io_pmp_0_bits_cmd, io_pmpMode_0, io_tlbreplay_0, io_tlbreplayWaitRob_0,
        io_perf_0_value, io_perf_1_value}),
    .present({
        1'b1, 48'b111111111111111111111111111111111111111111111111, 48'b0, 64'b0, 64'b0, 64'b0, 2'b11, 1'b1, 1'b0,
        1'b0, 1'b0, 1'b0, 1'b1, 1'b0, 1'b1, 1'b0, 1'b1, 1'b0, 1'b1, 38'b11111111111111111111111111111111111111, 2'b11,
        1'b1, 1'b1, 1'b1, 48'b111111111111111111111111111111111111111111111111, 3'b111, 2'b11, 1'b1, 1'b1,
        1'b1, 48'b111111111111111111111111111111111111111111111111,
        48'b111111111111111111111111111111111111111111111111,
        64'b1111111111111111111111111111111111111111111111111111111111111111,
        64'b1111111111111111111111111111111111111111111111111111111111111111,
        64'b1111111111111111111111111111111111111111111111111111111111111111, 2'b11, 1'b1, 1'b1, 1'b1, 1'b1, 1'b1,
        1'b1, 1'b0, 1'b1, 1'b0, 1'b1, 1'b0, 1'b1, 38'b11111111111111111111111111111111111111, 2'b11, 1'b1, 1'b1, 1'b1,
        48'b111111111111111111111111111111111111111111111111, 3'b111, 2'b11, 1'b1, 1'b1,
        1'b1, 48'b111111111111111111111111111111111111111111111111,
        48'b111111111111111111111111111111111111111111111111,
        64'b1111111111111111111111111111111111111111111111111111111111111111,
        64'b1111111111111111111111111111111111111111111111111111111111111111,
        64'b1111111111111111111111111111111111111111111111111111111111111111, 2'b11, 1'b1, 1'b1, 1'b1, 1'b1, 1'b1,
        1'b1, 1'b0, 1'b1, 1'b0, 1'b1, 1'b0, 1'b1, 38'b11111111111111111111111111111111111111, 2'b11, 1'b1, 1'b1, 1'b1,
        48'b111111111111111111111111111111111111111111111111, 3'b111, 2'b11, 1'b1, 1'b1,
        1'b1, 48'b111111111111111111111111111111111111111111111111,
        48'b111111111111111111111111111111111111111111111111,
        64'b1111111111111111111111111111111111111111111111111111111111111111,
        64'b1111111111111111111111111111111111111111111111111111111111111111,
        64'b1111111111111111111111111111111111111111111111111111111111111111, 2'b11, 1'b1, 1'b1, 1'b1, 1'b1, 1'b1,
        1'b1, 1'b1, 1'b1, 1'b1, 1'b1, 1'b1, 1'b1, 38'b11111111111111111111111111111111111111, 2'b11, 1'b1, 1'b1, 1'b1,
        48'b111111111111111111111111111111111111111111111111, 3'b111, 2'b11, 1'b1, 1'b1,
        6'b111111, 6'b111111}),
    .stored_valid(`DTLB_RM_VALID(entries.page_ldtlb_storage_fa)),
    .stored(`DTLB_RM_BANK(entries.page_ldtlb_storage_fa)),
    .replacement(entries.refill_idx_state_reg),
    .multi_counts({entries.page_ldtlb_storage_fa.portMultiHits_multiHitCount_3,
                   entries.page_ldtlb_storage_fa.portMultiHits_multiHitCount_2,
                   entries.page_ldtlb_storage_fa.portMultiHits_multiHitCount_1,
                   entries.page_ldtlb_storage_fa.portMultiHits_multiHitCount})
);

// ST 的被裁剪字段填零，present 对应位为零，比较器不会把占位值当成观测。
bind TLBNonBlock_1 dtlb_rm_monitor #(.PORTS(2), .GROUP("ST")) u_dtlb_rm (
    .clock(clock), .reset(reset),
    .stimulus({`DTLB_RM_COMMON,
        1'b0, 50'b0, 64'b0, 1'b0, 3'b0, 1'b0, 1'b0, 3'b0, 1'b0, 1'b0, 1'b0, 48'b0, 1'b0, 1'b0, 8'b0, 1'b0,
        1'b0, 50'b0, 64'b0, 1'b0, 3'b0, 1'b0, 1'b0, 3'b0, 1'b0, 1'b0, 1'b0, 48'b0, 1'b0, 1'b0, 8'b0, 1'b0,
        io_requestor_1_req_valid, io_requestor_1_req_bits_vaddr, io_requestor_1_req_bits_fullva,
        io_requestor_1_req_bits_checkfullva, io_requestor_1_req_bits_cmd, io_requestor_1_req_bits_hyperinst, 1'b0,
        io_requestor_1_req_bits_size, 1'b0, 1'b0, 1'b0, 48'b0, io_requestor_1_req_bits_frm_mabuf,
        io_requestor_1_req_bits_debug_robIdx_flag, io_requestor_1_req_bits_debug_robIdx_value, 1'b0,
        io_requestor_0_req_valid, io_requestor_0_req_bits_vaddr, io_requestor_0_req_bits_fullva,
        io_requestor_0_req_bits_checkfullva, io_requestor_0_req_bits_cmd, io_requestor_0_req_bits_hyperinst, 1'b0,
        io_requestor_0_req_bits_size, 1'b0, 1'b0, 1'b0, 48'b0, io_requestor_0_req_bits_frm_mabuf,
        io_requestor_0_req_bits_debug_robIdx_flag, io_requestor_0_req_bits_debug_robIdx_value, 1'b0}),
    .observed({
        1'b0, 48'b0, 48'b0, 64'b0, 64'b0, 64'b0, 2'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0,
        1'b0, 1'b0, 38'b0, 2'b0, 1'b0, 1'b0, 1'b0, 48'b0, 3'b0, 2'b0, 1'b0, 1'b0,
        1'b0, 48'b0, 48'b0, 64'b0, 64'b0, 64'b0, 2'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0,
        1'b0, 1'b0, 38'b0, 2'b0, 1'b0, 1'b0, 1'b0, 48'b0, 3'b0, 2'b0, 1'b0, 1'b0,
        io_requestor_1_resp_valid, io_requestor_1_resp_bits_paddr_0, 48'b0, io_requestor_1_resp_bits_gpaddr_0,
        io_requestor_1_resp_bits_fullva, io_requestor_1_resp_bits_triggerVa, io_requestor_1_resp_bits_pbmt_0,
        io_requestor_1_resp_bits_miss, 1'b0, io_requestor_1_resp_bits_isForVSnonLeafPTE,
        io_requestor_1_resp_bits_excp_0_vaNeedExt, io_requestor_1_resp_bits_excp_0_isHyper,
        io_requestor_1_resp_bits_excp_0_gpf_ld, io_requestor_1_resp_bits_excp_0_gpf_st,
        io_requestor_1_resp_bits_excp_0_pf_ld, io_requestor_1_resp_bits_excp_0_pf_st,
        io_requestor_1_resp_bits_excp_0_af_ld, io_requestor_1_resp_bits_excp_0_af_st, io_ptw_req_1_valid,
        io_ptw_req_1_bits_vpn, io_ptw_req_1_bits_s2xlate, io_ptw_req_1_bits_getGpa, 1'b0, io_pmp_1_valid,
        io_pmp_1_bits_addr, io_pmp_1_bits_cmd, io_pmpMode_1, 1'b0, 1'b0,
        io_requestor_0_resp_valid, io_requestor_0_resp_bits_paddr_0, 48'b0, io_requestor_0_resp_bits_gpaddr_0,
        io_requestor_0_resp_bits_fullva, io_requestor_0_resp_bits_triggerVa, io_requestor_0_resp_bits_pbmt_0,
        io_requestor_0_resp_bits_miss, 1'b0, io_requestor_0_resp_bits_isForVSnonLeafPTE,
        io_requestor_0_resp_bits_excp_0_vaNeedExt, io_requestor_0_resp_bits_excp_0_isHyper,
        io_requestor_0_resp_bits_excp_0_gpf_ld, io_requestor_0_resp_bits_excp_0_gpf_st,
        io_requestor_0_resp_bits_excp_0_pf_ld, io_requestor_0_resp_bits_excp_0_pf_st,
        io_requestor_0_resp_bits_excp_0_af_ld, io_requestor_0_resp_bits_excp_0_af_st, io_ptw_req_0_valid,
        io_ptw_req_0_bits_vpn, io_ptw_req_0_bits_s2xlate, io_ptw_req_0_bits_getGpa, 1'b0, io_pmp_0_valid,
        io_pmp_0_bits_addr, io_pmp_0_bits_cmd, io_pmpMode_0, 1'b0, 1'b0,
        io_perf_0_value, io_perf_1_value}),
    .present({
        1'b0, 48'b0, 48'b0, 64'b0, 64'b0, 64'b0, 2'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0,
        1'b0, 1'b0, 38'b0, 2'b0, 1'b0, 1'b0, 1'b0, 48'b0, 3'b0, 2'b0, 1'b0, 1'b0,
        1'b0, 48'b0, 48'b0, 64'b0, 64'b0, 64'b0, 2'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0,
        1'b0, 1'b0, 38'b0, 2'b0, 1'b0, 1'b0, 1'b0, 48'b0, 3'b0, 2'b0, 1'b0, 1'b0,
        1'b1, 48'b111111111111111111111111111111111111111111111111, 48'b0,
        64'b1111111111111111111111111111111111111111111111111111111111111111,
        64'b1111111111111111111111111111111111111111111111111111111111111111,
        64'b1111111111111111111111111111111111111111111111111111111111111111, 2'b11, 1'b1, 1'b0, 1'b1, 1'b1, 1'b1,
        1'b1, 1'b1, 1'b1, 1'b1, 1'b1, 1'b1, 1'b1, 38'b11111111111111111111111111111111111111, 2'b11, 1'b1, 1'b0, 1'b1,
        48'b111111111111111111111111111111111111111111111111, 3'b111, 2'b11, 1'b0, 1'b0,
        1'b1, 48'b111111111111111111111111111111111111111111111111, 48'b0,
        64'b1111111111111111111111111111111111111111111111111111111111111111,
        64'b1111111111111111111111111111111111111111111111111111111111111111,
        64'b1111111111111111111111111111111111111111111111111111111111111111, 2'b11, 1'b1, 1'b0, 1'b1, 1'b1, 1'b1,
        1'b1, 1'b1, 1'b1, 1'b1, 1'b1, 1'b1, 1'b1, 38'b11111111111111111111111111111111111111, 2'b11, 1'b1, 1'b0, 1'b1,
        48'b111111111111111111111111111111111111111111111111, 3'b111, 2'b11, 1'b0, 1'b0,
        6'b111111, 6'b111111}),
    .stored_valid(`DTLB_RM_VALID(entries.page_sttlb_storage_fa)),
    .stored(`DTLB_RM_BANK(entries.page_sttlb_storage_fa)),
    .replacement(entries.refill_idx_state_reg),
    .multi_counts({5'b0,
                   5'b0,
                   entries.page_sttlb_storage_fa.portMultiHits_multiHitCount_1,
                   entries.page_sttlb_storage_fa.portMultiHits_multiHitCount})
);

// PF 的被裁剪字段填零，present 对应位为零，比较器不会把占位值当成观测。
bind TLBNonBlock_2 dtlb_rm_monitor #(.PORTS(2), .GROUP("PF")) u_dtlb_rm (
    .clock(clock), .reset(reset),
    .stimulus({`DTLB_RM_COMMON,
        1'b0, 50'b0, 64'b0, 1'b0, 3'b0, 1'b0, 1'b0, 3'b0, 1'b0, 1'b0, 1'b0, 48'b0, 1'b0, 1'b0, 8'b0, 1'b0,
        1'b0, 50'b0, 64'b0, 1'b0, 3'b0, 1'b0, 1'b0, 3'b0, 1'b0, 1'b0, 1'b0, 48'b0, 1'b0, 1'b0, 8'b0, 1'b0,
        io_requestor_1_req_valid, io_requestor_1_req_bits_vaddr, 64'b0, 1'b0, io_requestor_1_req_bits_cmd, 1'b0, 1'b0,
        3'b0, io_requestor_1_req_bits_kill, io_requestor_1_req_bits_fromHwPrefetch,
        io_requestor_1_req_bits_no_translate, 48'b0, 1'b0, 1'b0, 8'b0, 1'b0,
        io_requestor_0_req_valid, io_requestor_0_req_bits_vaddr, io_requestor_0_req_bits_fullva,
        io_requestor_0_req_bits_checkfullva, io_requestor_0_req_bits_cmd, io_requestor_0_req_bits_hyperinst,
        io_requestor_0_req_bits_hlvx, io_requestor_0_req_bits_size, io_requestor_0_req_bits_kill,
        io_requestor_0_req_bits_fromHwPrefetch, io_requestor_0_req_bits_no_translate, io_requestor_0_req_bits_pmp_addr,
        io_requestor_0_req_bits_frm_mabuf, io_requestor_0_req_bits_debug_robIdx_flag,
        io_requestor_0_req_bits_debug_robIdx_value, 1'b0}),
    .observed({
        1'b0, 48'b0, 48'b0, 64'b0, 64'b0, 64'b0, 2'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0,
        1'b0, 1'b0, 38'b0, 2'b0, 1'b0, 1'b0, 1'b0, 48'b0, 3'b0, 2'b0, 1'b0, 1'b0,
        1'b0, 48'b0, 48'b0, 64'b0, 64'b0, 64'b0, 2'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0,
        1'b0, 1'b0, 38'b0, 2'b0, 1'b0, 1'b0, 1'b0, 48'b0, 3'b0, 2'b0, 1'b0, 1'b0,
        io_requestor_1_resp_valid, io_requestor_1_resp_bits_paddr_0, 48'b0, 64'b0, 64'b0, 64'b0,
        io_requestor_1_resp_bits_pbmt_0, io_requestor_1_resp_bits_miss, 1'b0, 1'b0, 1'b0, 1'b0,
        io_requestor_1_resp_bits_excp_0_gpf_ld, 1'b0, io_requestor_1_resp_bits_excp_0_pf_ld, 1'b0,
        io_requestor_1_resp_bits_excp_0_af_ld, 1'b0, io_ptw_req_1_valid, io_ptw_req_1_bits_vpn,
        io_ptw_req_1_bits_s2xlate, io_ptw_req_1_bits_getGpa, io_ptw_req_1_bits_fromHwPrefetch, io_pmp_1_valid,
        io_pmp_1_bits_addr, io_pmp_1_bits_cmd, io_pmpMode_1, 1'b0, 1'b0,
        io_requestor_0_resp_valid, io_requestor_0_resp_bits_paddr_0, 48'b0, 64'b0, 64'b0, 64'b0,
        io_requestor_0_resp_bits_pbmt_0, io_requestor_0_resp_bits_miss, 1'b0, 1'b0, 1'b0, 1'b0,
        io_requestor_0_resp_bits_excp_0_gpf_ld, 1'b0, io_requestor_0_resp_bits_excp_0_pf_ld, 1'b0,
        io_requestor_0_resp_bits_excp_0_af_ld, 1'b0, io_ptw_req_0_valid, io_ptw_req_0_bits_vpn,
        io_ptw_req_0_bits_s2xlate, io_ptw_req_0_bits_getGpa, io_ptw_req_0_bits_fromHwPrefetch, io_pmp_0_valid,
        io_pmp_0_bits_addr, io_pmp_0_bits_cmd, io_pmpMode_0, 1'b0, 1'b0,
        6'b0, 6'b0}),
    .present({
        1'b0, 48'b0, 48'b0, 64'b0, 64'b0, 64'b0, 2'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0,
        1'b0, 1'b0, 38'b0, 2'b0, 1'b0, 1'b0, 1'b0, 48'b0, 3'b0, 2'b0, 1'b0, 1'b0,
        1'b0, 48'b0, 48'b0, 64'b0, 64'b0, 64'b0, 2'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0, 1'b0,
        1'b0, 1'b0, 38'b0, 2'b0, 1'b0, 1'b0, 1'b0, 48'b0, 3'b0, 2'b0, 1'b0, 1'b0,
        1'b1, 48'b111111111111111111111111111111111111111111111111, 48'b0, 64'b0, 64'b0, 64'b0, 2'b11, 1'b1, 1'b0,
        1'b0, 1'b0, 1'b0, 1'b1, 1'b0, 1'b1, 1'b0, 1'b1, 1'b0, 1'b1, 38'b11111111111111111111111111111111111111, 2'b11,
        1'b1, 1'b1, 1'b1, 48'b111111111111111111111111111111111111111111111111, 3'b111, 2'b11, 1'b0, 1'b0,
        1'b1, 48'b111111111111111111111111111111111111111111111111, 48'b0, 64'b0, 64'b0, 64'b0, 2'b11, 1'b1, 1'b0,
        1'b0, 1'b0, 1'b0, 1'b1, 1'b0, 1'b1, 1'b0, 1'b1, 1'b0, 1'b1, 38'b11111111111111111111111111111111111111, 2'b11,
        1'b1, 1'b1, 1'b1, 48'b111111111111111111111111111111111111111111111111, 3'b111, 2'b11, 1'b0, 1'b0,
        6'b0, 6'b0}),
    .stored_valid(`DTLB_RM_VALID(entries.page_pftlb_storage_fa)),
    .stored(`DTLB_RM_BANK(entries.page_pftlb_storage_fa)),
    .replacement(entries.refill_idx_state_reg),
    .multi_counts({5'b0,
                   5'b0,
                   entries.page_pftlb_storage_fa.portMultiHits_multiHitCount_1,
                   entries.page_pftlb_storage_fa.portMultiHits_multiHitCount})
);
`undef DTLB_RM_COMMON
`undef DTLB_RM_WAY
`undef DTLB_RM_BANK
`undef DTLB_RM_VALID
`ifdef TCNT_USE_UVM12
// 独立采样 V2 的三路 LDA 和两路 STA。按各 lane 真实保留的位拼接四态向量。
`define DTLB_WB_ID(P) P``_valid, P``_bits_uop_robIdx_flag, P``_bits_uop_robIdx_value
`define DTLB_EX(P,N) P``_bits_uop_exceptionVec_``N
`define DTLB_LDA(P,ST23,ST15,ST76) { \
    `DTLB_WB_ID(P), P``_bits_uop_replayInst, P``_bits_uop_flushPipe, \
    ST23, 1'b0, `DTLB_EX(P,21), 1'b0, `DTLB_EX(P,19), 3'b0, ST15, 1'b0, `DTLB_EX(P,13), \
    5'b0, ST76, `DTLB_EX(P,5), `DTLB_EX(P,4), `DTLB_EX(P,3), 3'b0 }
`define DTLB_STA0(P) { `DTLB_WB_ID(P), 2'b0, \
    `DTLB_EX(P,23), `DTLB_EX(P,22), `DTLB_EX(P,21), `DTLB_EX(P,20), \
    `DTLB_EX(P,19), `DTLB_EX(P,18), `DTLB_EX(P,17), `DTLB_EX(P,16), \
    `DTLB_EX(P,15), `DTLB_EX(P,14), `DTLB_EX(P,13), `DTLB_EX(P,12), \
    `DTLB_EX(P,11), `DTLB_EX(P,10), `DTLB_EX(P,9), `DTLB_EX(P,8), \
    `DTLB_EX(P,7), `DTLB_EX(P,6), `DTLB_EX(P,5), `DTLB_EX(P,4), \
    `DTLB_EX(P,3), `DTLB_EX(P,2), `DTLB_EX(P,1), `DTLB_EX(P,0) }
`define DTLB_STA1(P) { `DTLB_WB_ID(P), 2'b0, `DTLB_EX(P,23), 3'b0, `DTLB_EX(P,19), \
    3'b0, `DTLB_EX(P,15), 7'b0, `DTLB_EX(P,7), `DTLB_EX(P,6), 2'b0, `DTLB_EX(P,3), 3'b0 }
bind MemBlock dtlb_rm_commit_monitor u_dtlb_rm_commit (
    .clock(clock), .reset(reset),
    .wb({`DTLB_STA1(io_mem_to_ooo_writebackSta_1),
         `DTLB_STA0(io_mem_to_ooo_writebackSta_0),
         `DTLB_LDA(io_mem_to_ooo_writebackLda_2,1'b0,1'b0,2'b0),
         `DTLB_LDA(io_mem_to_ooo_writebackLda_1,1'b0,1'b0,2'b0),
         `DTLB_LDA(io_mem_to_ooo_writebackLda_0,
             `DTLB_EX(io_mem_to_ooo_writebackLda_0,23),
             `DTLB_EX(io_mem_to_ooo_writebackLda_0,15),
             {`DTLB_EX(io_mem_to_ooo_writebackLda_0,7),`DTLB_EX(io_mem_to_ooo_writebackLda_0,6)})})
);
`undef DTLB_WB_ID
`undef DTLB_EX
`undef DTLB_LDA
`undef DTLB_STA0
`undef DTLB_STA1
`endif
`endif
`endif
