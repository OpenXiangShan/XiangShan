//=========================================================
//File name    : seq_csr_common.sv
//Author       : OpenAI_Codex
//Module name  : seq_csr_common
//Discribution : dispatch sequence common parameter snapshot
//Date         : 2026-05-18
//=========================================================
`ifndef SEQ_CSR_COMMON__SV
`define SEQ_CSR_COMMON__SV

class seq_csr_common;

    // 中文注释：load_from_plus 写入，getter 只返回值拷贝；向量权重为零时不启用新路径。
    static memblock_vector_gen_cfg_t vector_gen_cfg;

    static bit initialized = 1'b0;
    static semaphore init_sem = new(1);

    static int unsigned main_trans_num = 1;
    static bit          use_manual_main_table = 1'b0;
    // 中文注释：控制 worker topology 的 plus 快照。load_from_plus() 写入，
    // check_control_worker_topology_mode() 只校验合法范围；测试运行期不得改写它。
    static int          control_worker_topology_mode = 0;
    // 中文注释：AUTO 主表的 CSR/SFence 预约参数。enable 为 0 时 interval 不消费；
    // enable 为 1 时 check_control_interval_config() 要求 min>=1 且 max>=min。
    static bit          csr_control_enable = 1'b0;
    static int          csr_control_min_interval = 1;
    static int          csr_control_max_interval = 1;
    // 中文注释：静态 Sv39 CSR 的 PBMTE 快照。load_from_plus() 在 testcase 启动时冻结，
    // getter 只供静态 CSR sequence 驱动 mPBMTE/hPBMTE；不会改写 CSR monitor runtime state。
    static bit          mmu_sv39_m_pbmte_en = 1'b0;
    static bit          mmu_sv39_h_pbmte_en = 1'b0;
    static memblock_csr_sequence_cfg_t csr_sequence_cfg = '{default:'0};
    static bit          sfence_control_enable = 1'b0;
    static int          sfence_control_min_interval = 1;
    static int          sfence_control_max_interval = 1;
    static int unsigned enq_per_cycle = 4;
    // 控制get_enq_per_cycle()是否按ZERO/MIDDLE/MAX权重采样[0:物理slot数]目标上限。
    static bit          enq_per_cycle_rand_en = 1'b0;
    // 三个raw权重来自plus；MIDDLE=-1表示AUTO，effective字段保存按物理slot数解析后的非负值。
    // ZERO允许成为唯一非零权重；此时sequence只发送idle，退出仍由既有外部global-stop/UVM phase负责。
    static int unsigned enq_per_cycle_zero_weight = 0;
    static int          enq_per_cycle_middle_weight = -1;
    static int unsigned enq_per_cycle_effective_middle_weight = 0;
    static int unsigned enq_per_cycle_max_weight = 1;
    // LOAD/STA/STD issue运行期使用上限；由plus加载并被编译期物理pipe数clamp。
    // 调度路径不直接把它当本拍发射数，必须通过sample_*_pip_num()按随机开关采样。
    static int unsigned load_pip_num_limit = 3;
    static int unsigned sta_pip_num_limit = 2;
    static int unsigned std_pip_num_limit = 2;
    // pipe随机开关：0表示每拍固定返回*_pip_num_limit；1表示每拍在[1:limit]内随机。
    static bit          load_pip_num_random_en = 1'b0;
    static bit          sta_pip_num_random_en = 1'b0;
    static bit          std_pip_num_random_en = 1'b0;

    static int unsigned op_class_int_load_wt = 8;
    static int unsigned op_class_fp_load_wt = 1;
    static int unsigned op_class_store_wt = 6;
    static int unsigned op_class_prefetch_wt = 1;
    static int unsigned op_class_amo_wt = 0;
    static int unsigned op_class_cbo_wt = 0;
    // 中文注释：从plus冻结的特殊访存与fence生成权重；0不进入自动候选。
    static int unsigned load_fuop_hlvb_wt = 0;
    static int unsigned load_fuop_hlvbu_wt = 0;
    static int unsigned load_fuop_hlvh_wt = 0;
    static int unsigned load_fuop_hlvhu_wt = 0;
    static int unsigned load_fuop_hlvw_wt = 0;
    static int unsigned load_fuop_hlvwu_wt = 0;
    static int unsigned load_fuop_hlvd_wt = 0;
    static int unsigned load_fuop_hlvxhu_wt = 0;
    static int unsigned load_fuop_hlvxwu_wt = 0;
    static int unsigned store_fuop_hsvb_wt = 0;
    static int unsigned store_fuop_hsvh_wt = 0;
    static int unsigned store_fuop_hsvw_wt = 0;
    static int unsigned store_fuop_hsvd_wt = 0;
    static int unsigned sfence_vma_wt = 1;
    static int unsigned hfence_vvma_wt = 1;
    static int unsigned hfence_gvma_wt = 1;
    static int unsigned hinval_vvma_wt = 0;
    static int unsigned hinval_gvma_wt = 0;
    static int unsigned load_fuop_lb_wt = 1;
    static int unsigned load_fuop_lh_wt = 1;
    static int unsigned load_fuop_lw_wt = 1;
    static int unsigned load_fuop_ld_wt = 1;
    static int unsigned load_fuop_lbu_wt = 1;
    static int unsigned load_fuop_lhu_wt = 1;
    static int unsigned load_fuop_lwu_wt = 1;
    static int unsigned store_fuop_sb_wt = 1;
    static int unsigned store_fuop_sh_wt = 1;
    static int unsigned store_fuop_sw_wt = 1;
    static int unsigned store_fuop_sd_wt = 1;
    static int unsigned prefetch_fuop_i_wt = 1;
    static int unsigned prefetch_fuop_r_wt = 1;
    static int unsigned prefetch_fuop_w_wt = 1;
    static int unsigned cbo_fuop_zero_wt = 1;
    static int unsigned cbo_fuop_clean_wt = 1;
    static int unsigned cbo_fuop_flush_wt = 1;
    static int unsigned cbo_fuop_inval_wt = 1;
    static int unsigned amo_fuop_lr_w_wt = 1;
    static int unsigned amo_fuop_sc_w_wt = 1;
    static int unsigned amo_fuop_amoswap_w_wt = 1;
    static int unsigned amo_fuop_amoadd_w_wt = 1;
    static int unsigned amo_fuop_amoxor_w_wt = 1;
    static int unsigned amo_fuop_amoand_w_wt = 1;
    static int unsigned amo_fuop_amoor_w_wt = 1;
    static int unsigned amo_fuop_amomin_w_wt = 1;
    static int unsigned amo_fuop_amomax_w_wt = 1;
    static int unsigned amo_fuop_amominu_w_wt = 1;
    static int unsigned amo_fuop_amomaxu_w_wt = 1;
    static int unsigned amo_fuop_lr_d_wt = 1;
    static int unsigned amo_fuop_sc_d_wt = 1;
    static int unsigned amo_fuop_amoswap_d_wt = 1;
    static int unsigned amo_fuop_amoadd_d_wt = 1;
    static int unsigned amo_fuop_amoxor_d_wt = 1;
    static int unsigned amo_fuop_amoand_d_wt = 1;
    static int unsigned amo_fuop_amoor_d_wt = 1;
    static int unsigned amo_fuop_amomin_d_wt = 1;
    static int unsigned amo_fuop_amomax_d_wt = 1;
    static int unsigned amo_fuop_amominu_d_wt = 1;
    static int unsigned amo_fuop_amomaxu_d_wt = 1;
    static int unsigned amo_fuop_amocas_w_wt = 0;
    static int unsigned amo_fuop_amocas_d_wt = 0;
    static int unsigned amo_fuop_amocas_q_wt = 0;
    static int unsigned amo_issue_order_mode = 0;
    static int unsigned amo_std_shuffle_en = 0;
    // 启动时冻结原子专用 STA 物理编号，供发射及被动输入检查使用；与普通 STA 发射宽度无关。
    static int unsigned amo_sta_pipe_index = 0;
    // 启动时冻结；仅控制 CAS.Q 数据片的物理 STD 配对，0 保留原 STD0 路由。
    static int unsigned amocas_q_paired_std_en = 0;
    static int unsigned amo_misalign_permille = 1;
    static int unsigned amo_lr_sc_pair_en_1_wt = 80;
    static int unsigned amo_lr_sc_same_addr_1_wt = 90;
    static int unsigned amo_lr_sc_dist_fixed_wt = 0;
    static int unsigned amo_lr_sc_dist_fixed_value = 0;
    static int unsigned amo_lr_sc_dist_0_wt = 1;
    static int unsigned amo_lr_sc_dist_1_5_wt = 1;
    static int unsigned amo_lr_sc_dist_6_10_wt = 1;
    static int unsigned amo_lr_sc_dist_11_100_wt = 1;
    // 中文注释：公共 CAS prefill 参数快照，由 load_from_plus 更新，getter 只读；
    // 使能为 0 时不抽样、不建预约。距离相对最后一条前置 Store，不含 LR/SC 的 +1。
    static int unsigned amo_cas_prefill_en_1_wt = 0;
    static int unsigned amo_cas_prefill_dist_wt[3] = '{1, 1, 1};
    // boundary_profile生成默认关闭；关闭时主表继续使用原地址模板。
    static bit          boundary_profile_gen_en = 1'b0;
    static int unsigned boundary_aligned_wt = 1;
    static int unsigned boundary_misalign_within_8b_wt = 0;
    static int unsigned boundary_cross_8b_within_16b_wt = 0;
    static int unsigned boundary_cross_16b_same_line_wt = 0;
    static int unsigned boundary_cross_cacheline_same_4k_wt = 0;
    static int unsigned boundary_cross_4k_wt = 0;
    static bit          store_cross_8b_within_16b_en = 1'b0;
    static bit          lsq_resync_on_mismatch = 1'b0;

    // send_pri仲裁总开关：0时主表使用default priority，issue只按ROB age；1时主表随机priority且issue比较priority。
    static bit          send_pri_mode_en = 1'b1;
    // send_pri模式下本拍启用global priority filter的随机权重；sample_global_send_pri_en()读取它。
    static int unsigned global_send_pri_en_wt = 0;
    static int unsigned send_pri_default = 50;
    static int unsigned send_pri_low_wt = 1;
    static int unsigned send_pri_mid_wt = 8;
    static int unsigned send_pri_high_wt = 1;
    static int unsigned send_pri_std_default = 50;
    static int unsigned send_pri_std_low_wt = 1;
    static int unsigned send_pri_std_mid_wt = 8;
    static int unsigned send_pri_std_high_wt = 1;

    // 主表生成期地址复用参数：recent queue只保存窗口内uid，避免后处理全表扫描。
    static int unsigned addr_reuse_en_1_wt = 1;
    static int unsigned addr_reuse_en_0_wt = 19;
    static int unsigned addr_reuse_load_after_store_wt = 1;
    static int unsigned addr_reuse_load_after_load_wt = 0;
    static int unsigned addr_reuse_store_after_load_wt = 1;
    static int unsigned addr_reuse_store_after_store_wt = 0;
    static int unsigned addr_reuse_keep_ref_size_en_1_wt = 0;
    static int unsigned addr_reuse_keep_ref_size_en_0_wt = 1;
    static int unsigned addr_ref_window_fixed = 0;
    static int unsigned addr_ref_window_small_weight = 0;
    static int unsigned addr_ref_window_medium_weight = 0;
    static int unsigned addr_ref_window_large_weight = 1;
    // ROB起始只随机value，初始flag固定为0，避免人为制造跨flag初始态。
    static bit          rob_start_fixed_en = 1'b1;
    static int unsigned rob_start_fixed_value = 0;
    static int unsigned rob_start_zero_wt = 1;
    static int unsigned rob_start_mid_wt = 0;
    static int unsigned rob_start_near_wrap_wt = 0;

    static int unsigned delay_0_wt = 10;
    static int unsigned delay_1_20_wt = 5;
    static int unsigned delay_21_50_wt = 1;

    static int unsigned mdp_load_wait_wt = 0;
    static int unsigned mdp_storeset_hit_wt = 0;
    static int unsigned load_wait_strict_wt = 0;
    static int unsigned rvc_wt = 0;
    static bit [63:0]   pc_base = 64'h8000_0000;
    static int unsigned pc_stride = 4;
    static int unsigned ftq_idx_base = 0;
    static int unsigned pdest_base = 1;
    static int unsigned pdest_range = 128;

    // 中文注释：L2TLB payload 配置由 plus 读取、这里快照化并提供给 builder。
    // 下标顺序固定为 R/W/X/U/G/A/D/N/V；S2 数组只有 R/W/X/U/G/A/D/N，没有 V。
    static bit l2tlb_level_weight_en = 1'b0;
    static int unsigned l2tlb_s1_fault_wt[2];
    static int unsigned l2tlb_s2_fault_wt[2];
    static int unsigned l2tlb_s1_level_wt[4];
    static int unsigned l2tlb_s2_level_wt[4];
    static int unsigned l2tlb_s1_pte_1_wt[9];
    static int unsigned l2tlb_s2_pte_1_wt[8];
    static int unsigned l2tlb_s1_pbmt_wt[3];
    static int unsigned l2tlb_s2_pbmt_wt[3];
    static int unsigned l2tlb_s1_pte_mode = 0;
    static int unsigned l2tlb_s2_pte_mode = 0;

    // 中文注释：自动主表 normal transaction 的虚拟地址生成窗口。
    // 由 plus/default cfg 初始化，apply_legal_addr_template() 只读；默认值保持既有 Bare smoke 分布。
    static bit [63:0]   main_vaddr_base = 64'h8000_0000;
    static bit [63:0]   main_vaddr_range = 64'h1000_0000;
    // 中文注释：TLB entry 的物理地址映射窗口，由 tlb_map_builder 只读消费。
    // 该窗口与自动主表虚拟地址窗口可独立配置，不再作为 vaddr 生成约束。
    static bit [63:0]   paddr_base = 64'h8000_0000;
    static bit [63:0]   paddr_range = 64'h1000_0000;
    // 中文注释：DCache/Uncache shared sparse memory 是否启用 PADDR window 严格检查。
    // 设置：plus/default cfg 在 load_from_plus() 写入；读取：memory lifecycle owner 初始化 shared store。
    // 作用：为 1 时两个 memory-facing responder 都限制在 PADDR window，为 0 时按 48-bit 地址懒分配；
    // 不改变 tlb_map_builder 的 PPN 生成窗口。
    static bit common_observe_en = 0;
    static bit common_page_permute_en = 0;
    static int unsigned common_segment_gap = 0;
    static int unsigned common_pressure_delay = 0;
    static bit          main_mem_ranges_en = 1'b1;
    // 中文注释：PMA/PMP AF-only RM 模型开关。默认关闭保持旧回归行为；开启后
    // RM 只消费冻结 request context 的 AF 结论，不读取 main_view 属性字段。
    static bit          pma_pmp_model_en = 1'b0;
    static bit          pma_pmp_raw_compare_en = 1'b1;
    static bit          pma_pmp_xmr_check_en = 1'b0;
    static bit          pma_pmp_undefined_after_tlb_fault = 1'b1;
    // 中文注释：非通用 xz_sw 路径的硬 X/Z 诊断开关。
    // 设置：testcase build 期从 plus 冻结并同步给 memblock_sync_pkg；读取：sequence 走本 getter，
    // agent 走 sync package 查询接口。为 1 时仅输出 UVM_ERROR，为 0 时不执行对应诊断。
    static bit          hard_xz_check_en = 1'b0;
    // 中文注释：DUT scalar writeback 输出的 trigger metadata 诊断快照。默认开启以保持既有严格行为；
    // writeback adapter 通过 getter 读取，不影响 LSQ enqueue 输入 item 的结构合同。
    static bit          trigger_check_en = 1'b1;
    static int unsigned active_seq_no_progress_warn_cycles = 10000;
    // 中文注释：init从plus冻结，仅向量issue watchdog读取；0关闭本项诊断，不改变执行和标量计数。
    static int unsigned vec_issue_no_progress_error_cycles = 60000;
    static bit          dispatch_issue_seq_en = 1'b0;
    // 中文注释：lintsissue 非阻塞发射模式开关。
    // 为 1 时 driver 只采样一次 ready，未 fire 的 issue item 不出队，后续重新仲裁。
    static bit          dispatch_issue_nonblocking_en = 1'b0;
    static int unsigned dispatch_ready_timeout = 1000;
    // 中文注释：0表示向量driver继承公共阈值；非零时仅覆盖向量ready等待。
    static int unsigned vec_dispatch_ready_timeout = 0;
    static bit          redirect_seq_en = 1'b1;
    static int unsigned redirect_drive_timeout = 1000;
    static int unsigned redirect_freeze_timeout = 1000;
    static bit          sta_real_wb_pass_en = 1'b0;
    static bit          lsqenq_seq_en = 1'b1;
    static int unsigned lsqenq_ready_timeout = 1000;
    static bit          lsqcommit_seq_en = 1'b1;
    static bit          flushsb_seq_en = 1'b0;
    static int unsigned flushsb_request_cycle = 0;
    static int unsigned flushsb_timeout = 1000;
    static bit          replay_wait_ptw_en = 1'b0;
    static int unsigned replay_wait_ptw_timeout = 1000;
    // 中文注释：DCache/Uncache 各自的四档 response scheduling delay 权重。
    // 设置：plus/default cfg 写入；读取：各 responder scheduler 在一轮返回调度开始时一次采样。
    // 作用：只控制 record 入队后的返回等待，不改变物理 outstanding 上限或 A-channel handshake。
    static int unsigned l2_rsp_delay_zero_wt = 0;
    static int unsigned l2_rsp_delay_small_wt = 1;
    static int unsigned l2_rsp_delay_medium_wt = 0;
    static int unsigned l2_rsp_delay_large_wt = 0;
    static int unsigned uncache_rsp_delay_zero_wt = 0;
    static int unsigned uncache_rsp_delay_small_wt = 1;
    static int unsigned uncache_rsp_delay_medium_wt = 0;
    static int unsigned uncache_rsp_delay_large_wt = 0;
    static bit          l2_rsp_reorder_en = 1'b0;
    static bit          uncache_rsp_reorder_en = 1'b0;
    // ledger 的清空边界是 testcase/shared-memory 初始化，CBO/Probe 不参与清除。
    // 中文注释：DCache/Uncache D-channel 错误注入的百分比权重。
    // 设置：plus 读取后由 validate_and_clamp() 校验为 0..100；读取：response record 创建时一次采样。
    // 作用：只决定该 record 的 denied/corrupt 字段，不改变 A handshake、scheduler、D hold 或 terminal。
    static int unsigned l2_grantdata_denied_wt = 0;
    static int unsigned l2_grantdata_corrupt_wt = 0;
    static int unsigned l2_cbo_ack_denied_wt = 0;
    static int unsigned l2_cbo_ack_corrupt_wt = 0;
    static int unsigned uncache_denied_wt = 0;
    static int unsigned uncache_corrupt_wt = 0;
    // 中文注释：每个 AcquireBlock 产生 hint 的百分比权重。
    // 0 表示关闭，100 表示每次都命中；sequence 只读 getter，不在 getter 内修改状态。
    static int unsigned l2_hint_valid_wt = 0;
    // 中文注释：Probe batch 的公共运行时配置。
    // 设置：plus/default cfg 在 init 时写入；读取：DCache responder 只经 getter 采样。
    // 作用：EN 关闭时不创建随机 Probe；其余权重依次控制每拍 batch 启动、1/MID/LARGE 数量
    // 和 Probe(toB) 概率。它们不改变固定的 16 笔 Probe record 容量。
    static bit          l2_probe_en = 1'b0;
    static int unsigned l2_probe_pre_start_wt = 0;
    static int unsigned l2_probe_count_one_wt = 1;
    static int unsigned l2_probe_count_mid_wt = 0;
    static int unsigned l2_probe_count_large_wt = 0;
    static int unsigned l2_probe_to_b_wt = 0;
    // 中文注释：L2TLB responder运行期开关与队列/调度策略。
    // load_from_plus()设置，validate/apply入口校验并按compile filter容量收敛，sequence只读getter。
    static bit          l2tlb_seq_en = 1'b1;
    static int unsigned l2tlb_max_outstanding = 8;
    static bit          l2tlb_resp_reorder_en = 1'b0;
    // 中文注释：三档最早response间隔及权重；1C档固定为1拍，MID/LONG由plus配置。
    // 三项权重至少一项非零，sequence使用std::randomize/dist选择每个request的due类别。
    static int unsigned l2tlb_resp_mid_latency = 4;
    static int unsigned l2tlb_resp_long_latency = 16;
    static int unsigned l2tlb_resp_1c_wt = 8;
    static int unsigned l2tlb_resp_mid_wt = 3;
    static int unsigned l2tlb_resp_long_wt = 1;
    static int unsigned l2tlb_idle_stop_cycle = 5000;
    // 中文注释：L2TLB PPN reuse 的运行期冻结配置。
    // 仅 responder sequence 在启动时读取；EN=0 时不允许读写 completed-response history。
    // HISTORY_SIZE 是 software FIFO 上限，不映射到 DUT 物理资源，最大值固定为 256。
    // 中文注释：初始化时冻结，builder只读；-1随机窗口，0..6为profile窗口ID。
    static int unsigned l2tlb_ppn_region_random_wt = 50;
    static int signed   l2tlb_ppn_region_id = -1;
    static bit          l2tlb_ppn_reuse_en = 1'b0;
    static int unsigned l2tlb_ppn_reuse_history_size = 5;
    static int unsigned l2tlb_ppn_reuse_wt = 40;

    static task init();
        init_sem.get();
        if (initialized) begin
            init_sem.put();
            return;
        end

        plus::reload_from_cmdline();
        load_from_plus();
        validate_and_clamp();
        initialized = 1'b1;
        if (get_common_observe_en()) memblock_sync_pkg::common_open();
        init_sem.put();
    endtask:init

    static function void reload_from_plus();
        plus::reload_from_cmdline();
        load_from_plus();
        validate_and_clamp();
        initialized = 1'b1;
        if (get_common_observe_en()) memblock_sync_pkg::common_open();
    endfunction:reload_from_plus

    static function bit is_initialized();
        return initialized;
    endfunction:is_initialized

    static function void check_initialized(string caller = "seq_csr_common");
        if (!initialized) begin
            `uvm_fatal("SEQ_CSR_INIT", $sformatf("%s called before seq_csr_common::init()", caller))
        end
    endfunction:check_initialized

    static function void load_from_plus();
        vector_gen_cfg.op_class_vec_load_wt = get_non_negative_int("MEMBLOCK_OP_CLASS_VEC_LOAD_WT", plus::MEMBLOCK_OP_CLASS_VEC_LOAD_WT);
        vector_gen_cfg.op_class_vec_store_wt = get_non_negative_int("MEMBLOCK_OP_CLASS_VEC_STORE_WT", plus::MEMBLOCK_OP_CLASS_VEC_STORE_WT);
        vector_gen_cfg.vec_form_normal_wt = get_non_negative_int("MEMBLOCK_VEC_FORM_NORMAL_WT", plus::MEMBLOCK_VEC_FORM_NORMAL_WT);
        vector_gen_cfg.vec_form_whole_register_wt = get_non_negative_int("MEMBLOCK_VEC_FORM_WHOLE_REGISTER_WT", plus::MEMBLOCK_VEC_FORM_WHOLE_REGISTER_WT);
        vector_gen_cfg.vec_form_mask_load_wt = get_non_negative_int("MEMBLOCK_VEC_FORM_MASK_LOAD_WT", plus::MEMBLOCK_VEC_FORM_MASK_LOAD_WT);
        vector_gen_cfg.vec_vl_profile = get_non_negative_int("MEMBLOCK_VEC_VL_PROFILE", plus::MEMBLOCK_VEC_VL_PROFILE);
        vector_gen_cfg.vec_index_profile = get_non_negative_int("MEMBLOCK_VEC_INDEX_PROFILE", plus::MEMBLOCK_VEC_INDEX_PROFILE);
        vector_gen_cfg.vec_vstart_profile = get_non_negative_int("MEMBLOCK_VEC_VSTART_PROFILE", plus::MEMBLOCK_VEC_VSTART_PROFILE);
        vector_gen_cfg.vec_form_mask_store_wt = get_non_negative_int("MEMBLOCK_VEC_FORM_MASK_STORE_WT", plus::MEMBLOCK_VEC_FORM_MASK_STORE_WT);
        vector_gen_cfg.vec_form_fof_wt = get_non_negative_int("MEMBLOCK_VEC_FORM_FOF_WT", plus::MEMBLOCK_VEC_FORM_FOF_WT);
        vector_gen_cfg.vec_mode_unit_stride_wt = get_non_negative_int("MEMBLOCK_VEC_MODE_UNIT_STRIDE_WT", plus::MEMBLOCK_VEC_MODE_UNIT_STRIDE_WT);
        vector_gen_cfg.vec_mode_strided_wt = get_non_negative_int("MEMBLOCK_VEC_MODE_STRIDED_WT", plus::MEMBLOCK_VEC_MODE_STRIDED_WT);
        vector_gen_cfg.vec_mode_indexed_unordered_wt = get_non_negative_int("MEMBLOCK_VEC_MODE_INDEXED_UNORDERED_WT", plus::MEMBLOCK_VEC_MODE_INDEXED_UNORDERED_WT);
        vector_gen_cfg.vec_mode_indexed_ordered_wt = get_non_negative_int("MEMBLOCK_VEC_MODE_INDEXED_ORDERED_WT", plus::MEMBLOCK_VEC_MODE_INDEXED_ORDERED_WT);
        vector_gen_cfg.vec_vsew_e8_wt = get_non_negative_int("MEMBLOCK_VEC_VSEW_E8_WT", plus::MEMBLOCK_VEC_VSEW_E8_WT);
        vector_gen_cfg.vec_vsew_e16_wt = get_non_negative_int("MEMBLOCK_VEC_VSEW_E16_WT", plus::MEMBLOCK_VEC_VSEW_E16_WT);
        vector_gen_cfg.vec_vsew_e32_wt = get_non_negative_int("MEMBLOCK_VEC_VSEW_E32_WT", plus::MEMBLOCK_VEC_VSEW_E32_WT);
        vector_gen_cfg.vec_vsew_e64_wt = get_non_negative_int("MEMBLOCK_VEC_VSEW_E64_WT", plus::MEMBLOCK_VEC_VSEW_E64_WT);
        vector_gen_cfg.vec_veew_e8_wt = get_non_negative_int("MEMBLOCK_VEC_VEEW_E8_WT", plus::MEMBLOCK_VEC_VEEW_E8_WT);
        vector_gen_cfg.vec_veew_e16_wt = get_non_negative_int("MEMBLOCK_VEC_VEEW_E16_WT", plus::MEMBLOCK_VEC_VEEW_E16_WT);
        vector_gen_cfg.vec_veew_e32_wt = get_non_negative_int("MEMBLOCK_VEC_VEEW_E32_WT", plus::MEMBLOCK_VEC_VEEW_E32_WT);
        vector_gen_cfg.vec_veew_e64_wt = get_non_negative_int("MEMBLOCK_VEC_VEEW_E64_WT", plus::MEMBLOCK_VEC_VEEW_E64_WT);
        vector_gen_cfg.vec_vlmul_m1_wt = get_non_negative_int("MEMBLOCK_VEC_VLMUL_M1_WT", plus::MEMBLOCK_VEC_VLMUL_M1_WT);
        vector_gen_cfg.vec_vlmul_m2_wt = get_non_negative_int("MEMBLOCK_VEC_VLMUL_M2_WT", plus::MEMBLOCK_VEC_VLMUL_M2_WT);
        vector_gen_cfg.vec_vlmul_m4_wt = get_non_negative_int("MEMBLOCK_VEC_VLMUL_M4_WT", plus::MEMBLOCK_VEC_VLMUL_M4_WT);
        vector_gen_cfg.vec_vlmul_m8_wt = get_non_negative_int("MEMBLOCK_VEC_VLMUL_M8_WT", plus::MEMBLOCK_VEC_VLMUL_M8_WT);
        vector_gen_cfg.vec_vlmul_mf8_wt = get_non_negative_int("MEMBLOCK_VEC_VLMUL_MF8_WT", plus::MEMBLOCK_VEC_VLMUL_MF8_WT);
        vector_gen_cfg.vec_vlmul_mf4_wt = get_non_negative_int("MEMBLOCK_VEC_VLMUL_MF4_WT", plus::MEMBLOCK_VEC_VLMUL_MF4_WT);
        vector_gen_cfg.vec_vlmul_mf2_wt = get_non_negative_int("MEMBLOCK_VEC_VLMUL_MF2_WT", plus::MEMBLOCK_VEC_VLMUL_MF2_WT);
        vector_gen_cfg.vec_whole_nf_1reg_wt = get_non_negative_int("MEMBLOCK_VEC_WHOLE_NF_1REG_WT", plus::MEMBLOCK_VEC_WHOLE_NF_1REG_WT);
        vector_gen_cfg.vec_whole_nf_2reg_wt = get_non_negative_int("MEMBLOCK_VEC_WHOLE_NF_2REG_WT", plus::MEMBLOCK_VEC_WHOLE_NF_2REG_WT);
        vector_gen_cfg.vec_whole_nf_4reg_wt = get_non_negative_int("MEMBLOCK_VEC_WHOLE_NF_4REG_WT", plus::MEMBLOCK_VEC_WHOLE_NF_4REG_WT);
        vector_gen_cfg.vec_whole_nf_8reg_wt = get_non_negative_int("MEMBLOCK_VEC_WHOLE_NF_8REG_WT", plus::MEMBLOCK_VEC_WHOLE_NF_8REG_WT);
        vector_gen_cfg.vec_vm_unmasked_wt = get_non_negative_int("MEMBLOCK_VEC_VM_UNMASKED_WT", plus::MEMBLOCK_VEC_VM_UNMASKED_WT);
        vector_gen_cfg.vec_vm_masked_wt = get_non_negative_int("MEMBLOCK_VEC_VM_MASKED_WT", plus::MEMBLOCK_VEC_VM_MASKED_WT);
        vector_gen_cfg.vec_mask_all_on_wt = get_non_negative_int("MEMBLOCK_VEC_MASK_ALL_ON_WT", plus::MEMBLOCK_VEC_MASK_ALL_ON_WT);
        vector_gen_cfg.vec_mask_all_off_wt = get_non_negative_int("MEMBLOCK_VEC_MASK_ALL_OFF_WT", plus::MEMBLOCK_VEC_MASK_ALL_OFF_WT);
        vector_gen_cfg.vec_mask_dense_wt = get_non_negative_int("MEMBLOCK_VEC_MASK_DENSE_WT", plus::MEMBLOCK_VEC_MASK_DENSE_WT);
        vector_gen_cfg.vec_mask_sparse_wt = get_non_negative_int("MEMBLOCK_VEC_MASK_SPARSE_WT", plus::MEMBLOCK_VEC_MASK_SPARSE_WT);
        vector_gen_cfg.vec_mask_random_wt = get_non_negative_int("MEMBLOCK_VEC_MASK_RANDOM_WT", plus::MEMBLOCK_VEC_MASK_RANDOM_WT);
        vector_gen_cfg.vec_vma_undisturbed_wt = get_non_negative_int("MEMBLOCK_VEC_VMA_UNDISTURBED_WT", plus::MEMBLOCK_VEC_VMA_UNDISTURBED_WT);
        vector_gen_cfg.vec_vma_agnostic_wt = get_non_negative_int("MEMBLOCK_VEC_VMA_AGNOSTIC_WT", plus::MEMBLOCK_VEC_VMA_AGNOSTIC_WT);
        vector_gen_cfg.vec_vta_undisturbed_wt = get_non_negative_int("MEMBLOCK_VEC_VTA_UNDISTURBED_WT", plus::MEMBLOCK_VEC_VTA_UNDISTURBED_WT);
        vector_gen_cfg.vec_vta_agnostic_wt = get_non_negative_int("MEMBLOCK_VEC_VTA_AGNOSTIC_WT", plus::MEMBLOCK_VEC_VTA_AGNOSTIC_WT);
        vector_gen_cfg.vec_vtype_illegal_0_wt = get_non_negative_int("MEMBLOCK_VEC_VTYPE_ILLEGAL_0_WT", plus::MEMBLOCK_VEC_VTYPE_ILLEGAL_0_WT);
        vector_gen_cfg.vec_base_aligned_wt = get_non_negative_int("MEMBLOCK_VEC_BASE_ALIGNED_WT", plus::MEMBLOCK_VEC_BASE_ALIGNED_WT);
        vector_gen_cfg.vec_base_unaligned_wt = get_non_negative_int("MEMBLOCK_VEC_BASE_UNALIGNED_WT", plus::MEMBLOCK_VEC_BASE_UNALIGNED_WT);
        vector_gen_cfg.vec_addr_guard_bytes = get_non_negative_int("MEMBLOCK_VEC_ADDR_GUARD_BYTES", plus::MEMBLOCK_VEC_ADDR_GUARD_BYTES);
        vector_gen_cfg.vec_index_aligned_wt = get_non_negative_int("MEMBLOCK_VEC_INDEX_ALIGNED_WT", plus::MEMBLOCK_VEC_INDEX_ALIGNED_WT);
        vector_gen_cfg.vec_stride_zero_wt = get_non_negative_int("MEMBLOCK_VEC_STRIDE_ZERO_WT", plus::MEMBLOCK_VEC_STRIDE_ZERO_WT);
        vector_gen_cfg.vec_stride_pos_wt = get_non_negative_int("MEMBLOCK_VEC_STRIDE_POS_WT", plus::MEMBLOCK_VEC_STRIDE_POS_WT);
        vector_gen_cfg.vec_stride_neg_wt = get_non_negative_int("MEMBLOCK_VEC_STRIDE_NEG_WT", plus::MEMBLOCK_VEC_STRIDE_NEG_WT);
        vector_gen_cfg.vec_stride_min_eew_mult = get_non_negative_int("MEMBLOCK_VEC_STRIDE_MIN_EEW_MULT", plus::MEMBLOCK_VEC_STRIDE_MIN_EEW_MULT);
        vector_gen_cfg.vec_stride_max_eew_mult = get_non_negative_int("MEMBLOCK_VEC_STRIDE_MAX_EEW_MULT", plus::MEMBLOCK_VEC_STRIDE_MAX_EEW_MULT);
        vector_gen_cfg.vec_stride_aligned_wt = get_non_negative_int("MEMBLOCK_VEC_STRIDE_ALIGNED_WT", plus::MEMBLOCK_VEC_STRIDE_ALIGNED_WT);
        vector_gen_cfg.vec_stride_unaligned_wt = get_non_negative_int("MEMBLOCK_VEC_STRIDE_UNALIGNED_WT", plus::MEMBLOCK_VEC_STRIDE_UNALIGNED_WT);
        vector_gen_cfg.vec_uop_send_pri_en = get_non_negative_int("MEMBLOCK_VEC_UOP_SEND_PRI_EN", plus::MEMBLOCK_VEC_UOP_SEND_PRI_EN);

        main_trans_num              = get_non_negative_int("MEMBLOCK_MAIN_TRANS_NUM", plus::MEMBLOCK_MAIN_TRANS_NUM);
        use_manual_main_table       = plus::MEMBLOCK_USE_MANUAL_MAIN_TABLE;
        control_worker_topology_mode = plus::MEMBLOCK_CONTROL_WORKER_TOPOLOGY_MODE;
        csr_control_enable          = plus::MEMBLOCK_CSR_CONTROL_ENABLE;
        csr_control_min_interval    = plus::MEMBLOCK_CSR_CONTROL_MIN_INTERVAL;
        csr_control_max_interval    = plus::MEMBLOCK_CSR_CONTROL_MAX_INTERVAL;
        mmu_sv39_m_pbmte_en          = plus::MEMBLOCK_MMU_SV39_M_PBMTE_EN;
        mmu_sv39_h_pbmte_en          = plus::MEMBLOCK_MMU_SV39_H_PBMTE_EN;
        csr_sequence_cfg = '{
            default: '0,
            init_spvp_0_wt: plus::MEMBLOCK_CSR_INIT_SPVP_0_WT,
            init_spvp_1_wt: plus::MEMBLOCK_CSR_INIT_SPVP_1_WT,
            change_spvp_enable: plus::MEMBLOCK_CSR_CHANGE_SPVP_EN,
            change_spvp_0_wt: plus::MEMBLOCK_CSR_CHANGE_SPVP_0_WT,
            change_spvp_1_wt: plus::MEMBLOCK_CSR_CHANGE_SPVP_1_WT,
            init_satp_bare_wt: plus::MEMBLOCK_CSR_INIT_SATP_BARE_WT,
            init_satp_sv39_wt: plus::MEMBLOCK_CSR_INIT_SATP_SV39_WT,
            init_satp_sv48_wt: plus::MEMBLOCK_CSR_INIT_SATP_SV48_WT,
            init_vsatp_bare_wt: plus::MEMBLOCK_CSR_INIT_VSATP_BARE_WT,
            init_vsatp_sv39_wt: plus::MEMBLOCK_CSR_INIT_VSATP_SV39_WT,
            init_vsatp_sv48_wt: plus::MEMBLOCK_CSR_INIT_VSATP_SV48_WT,
            init_hgatp_bare_wt: plus::MEMBLOCK_CSR_INIT_HGATP_BARE_WT,
            init_hgatp_sv39x4_wt: plus::MEMBLOCK_CSR_INIT_HGATP_SV39X4_WT,
            init_hgatp_sv48x4_wt: plus::MEMBLOCK_CSR_INIT_HGATP_SV48X4_WT,
            init_satp_asid_min: plus::MEMBLOCK_CSR_INIT_SATP_ASID_MIN,
            init_satp_asid_max: plus::MEMBLOCK_CSR_INIT_SATP_ASID_MAX,
            init_vsatp_asid_min: plus::MEMBLOCK_CSR_INIT_VSATP_ASID_MIN,
            init_vsatp_asid_max: plus::MEMBLOCK_CSR_INIT_VSATP_ASID_MAX,
            init_hgatp_vmid_min: plus::MEMBLOCK_CSR_INIT_HGATP_VMID_MIN,
            init_hgatp_vmid_max: plus::MEMBLOCK_CSR_INIT_HGATP_VMID_MAX,
            init_mxr_0_wt: plus::MEMBLOCK_CSR_INIT_MXR_0_WT,
            init_mxr_1_wt: plus::MEMBLOCK_CSR_INIT_MXR_1_WT,
            init_sum_0_wt: plus::MEMBLOCK_CSR_INIT_SUM_0_WT,
            init_sum_1_wt: plus::MEMBLOCK_CSR_INIT_SUM_1_WT,
            init_vmxr_0_wt: plus::MEMBLOCK_CSR_INIT_VMXR_0_WT,
            init_vmxr_1_wt: plus::MEMBLOCK_CSR_INIT_VMXR_1_WT,
            init_vsum_0_wt: plus::MEMBLOCK_CSR_INIT_VSUM_0_WT,
            init_vsum_1_wt: plus::MEMBLOCK_CSR_INIT_VSUM_1_WT,
            init_priv_virt_0_wt: plus::MEMBLOCK_CSR_INIT_PRIV_VIRT_0_WT,
            init_priv_virt_1_wt: plus::MEMBLOCK_CSR_INIT_PRIV_VIRT_1_WT,
            init_priv_imode_u_wt: plus::MEMBLOCK_CSR_INIT_PRIV_IMODE_U_WT,
            init_priv_imode_s_wt: plus::MEMBLOCK_CSR_INIT_PRIV_IMODE_S_WT,
            init_priv_imode_m_wt: plus::MEMBLOCK_CSR_INIT_PRIV_IMODE_M_WT,
            init_priv_dmode_u_wt: plus::MEMBLOCK_CSR_INIT_PRIV_DMODE_U_WT,
            init_priv_dmode_s_wt: plus::MEMBLOCK_CSR_INIT_PRIV_DMODE_S_WT,
            init_priv_dmode_m_wt: plus::MEMBLOCK_CSR_INIT_PRIV_DMODE_M_WT,
            enable_l1d_pf_0_wt: plus::MEMBLOCK_CSR_ENABLE_L1D_PF_0_WT,
            enable_l1d_pf_1_wt: plus::MEMBLOCK_CSR_ENABLE_L1D_PF_1_WT,
            enable_l1d_pf_agt_0_wt: plus::MEMBLOCK_CSR_ENABLE_L1D_PF_AGT_0_WT,
            enable_l1d_pf_agt_1_wt: plus::MEMBLOCK_CSR_ENABLE_L1D_PF_AGT_1_WT,
            enable_l1d_pf_pht_0_wt: plus::MEMBLOCK_CSR_ENABLE_L1D_PF_PHT_0_WT,
            enable_l1d_pf_pht_1_wt: plus::MEMBLOCK_CSR_ENABLE_L1D_PF_PHT_1_WT,
            enable_l1d_pf_stride_0_wt: plus::MEMBLOCK_CSR_ENABLE_L1D_PF_STRIDE_0_WT,
            enable_l1d_pf_stride_1_wt: plus::MEMBLOCK_CSR_ENABLE_L1D_PF_STRIDE_1_WT,
            enable_l2_pf_master_0_wt: plus::MEMBLOCK_CSR_ENABLE_L2_PF_MASTER_0_WT,
            enable_l2_pf_master_1_wt: plus::MEMBLOCK_CSR_ENABLE_L2_PF_MASTER_1_WT,
            enable_l2_pf_recv_0_wt: plus::MEMBLOCK_CSR_ENABLE_L2_PF_RECV_0_WT,
            enable_l2_pf_recv_1_wt: plus::MEMBLOCK_CSR_ENABLE_L2_PF_RECV_1_WT,
            enable_l2_pf_pbop_0_wt: plus::MEMBLOCK_CSR_ENABLE_L2_PF_PBOP_0_WT,
            enable_l2_pf_pbop_1_wt: plus::MEMBLOCK_CSR_ENABLE_L2_PF_PBOP_1_WT,
            enable_l2_pf_vbop_0_wt: plus::MEMBLOCK_CSR_ENABLE_L2_PF_VBOP_0_WT,
            enable_l2_pf_vbop_1_wt: plus::MEMBLOCK_CSR_ENABLE_L2_PF_VBOP_1_WT,
            enable_ldld_vio_0_wt: plus::MEMBLOCK_CSR_ENABLE_LDLD_VIO_0_WT,
            enable_ldld_vio_1_wt: plus::MEMBLOCK_CSR_ENABLE_LDLD_VIO_1_WT,
            enable_cache_error_0_wt: plus::MEMBLOCK_CSR_ENABLE_CACHE_ERROR_0_WT,
            enable_cache_error_1_wt: plus::MEMBLOCK_CSR_ENABLE_CACHE_ERROR_1_WT,
            enable_uncache_outstanding_0_wt: plus::MEMBLOCK_CSR_ENABLE_UNCACHE_OUTSTANDING_0_WT,
            enable_uncache_outstanding_1_wt: plus::MEMBLOCK_CSR_ENABLE_UNCACHE_OUTSTANDING_1_WT,
            enable_misalign_ld_0_wt: plus::MEMBLOCK_CSR_ENABLE_MISALIGN_LD_0_WT,
            enable_misalign_ld_1_wt: plus::MEMBLOCK_CSR_ENABLE_MISALIGN_LD_1_WT,
            enable_misalign_st_0_wt: plus::MEMBLOCK_CSR_ENABLE_MISALIGN_ST_0_WT,
            enable_misalign_st_1_wt: plus::MEMBLOCK_CSR_ENABLE_MISALIGN_ST_1_WT,
            change_satp_enable: plus::MEMBLOCK_CSR_CHANGE_SATP_ENABLE,
            change_vsatp_enable: plus::MEMBLOCK_CSR_CHANGE_VSATP_ENABLE,
            change_hgatp_enable: plus::MEMBLOCK_CSR_CHANGE_HGATP_ENABLE,
            change_permission_enable: plus::MEMBLOCK_CSR_CHANGE_PERMISSION_ENABLE,
            change_priv_context_enable: plus::MEMBLOCK_CSR_CHANGE_PRIV_CONTEXT_ENABLE,
            change_pmp_pma_enable: plus::MEMBLOCK_CSR_CHANGE_PMP_PMA_ENABLE,
            change_satp_bare_wt: plus::MEMBLOCK_CSR_CHANGE_SATP_BARE_WT,
            change_satp_sv39_wt: plus::MEMBLOCK_CSR_CHANGE_SATP_SV39_WT,
            change_satp_sv48_wt: plus::MEMBLOCK_CSR_CHANGE_SATP_SV48_WT,
            change_vsatp_bare_wt: plus::MEMBLOCK_CSR_CHANGE_VSATP_BARE_WT,
            change_vsatp_sv39_wt: plus::MEMBLOCK_CSR_CHANGE_VSATP_SV39_WT,
            change_vsatp_sv48_wt: plus::MEMBLOCK_CSR_CHANGE_VSATP_SV48_WT,
            change_hgatp_bare_wt: plus::MEMBLOCK_CSR_CHANGE_HGATP_BARE_WT,
            change_hgatp_sv39x4_wt: plus::MEMBLOCK_CSR_CHANGE_HGATP_SV39X4_WT,
            change_hgatp_sv48x4_wt: plus::MEMBLOCK_CSR_CHANGE_HGATP_SV48X4_WT,
            change_satp_asid_min: plus::MEMBLOCK_CSR_CHANGE_SATP_ASID_MIN,
            change_satp_asid_max: plus::MEMBLOCK_CSR_CHANGE_SATP_ASID_MAX,
            change_vsatp_asid_min: plus::MEMBLOCK_CSR_CHANGE_VSATP_ASID_MIN,
            change_vsatp_asid_max: plus::MEMBLOCK_CSR_CHANGE_VSATP_ASID_MAX,
            change_hgatp_vmid_min: plus::MEMBLOCK_CSR_CHANGE_HGATP_VMID_MIN,
            change_hgatp_vmid_max: plus::MEMBLOCK_CSR_CHANGE_HGATP_VMID_MAX,
            change_mxr_0_wt: plus::MEMBLOCK_CSR_CHANGE_MXR_0_WT,
            change_mxr_1_wt: plus::MEMBLOCK_CSR_CHANGE_MXR_1_WT,
            change_sum_0_wt: plus::MEMBLOCK_CSR_CHANGE_SUM_0_WT,
            change_sum_1_wt: plus::MEMBLOCK_CSR_CHANGE_SUM_1_WT,
            change_vmxr_0_wt: plus::MEMBLOCK_CSR_CHANGE_VMXR_0_WT,
            change_vmxr_1_wt: plus::MEMBLOCK_CSR_CHANGE_VMXR_1_WT,
            change_vsum_0_wt: plus::MEMBLOCK_CSR_CHANGE_VSUM_0_WT,
            change_vsum_1_wt: plus::MEMBLOCK_CSR_CHANGE_VSUM_1_WT,
            change_priv_virt_0_wt: plus::MEMBLOCK_CSR_CHANGE_PRIV_VIRT_0_WT,
            change_priv_virt_1_wt: plus::MEMBLOCK_CSR_CHANGE_PRIV_VIRT_1_WT,
            change_priv_imode_u_wt: plus::MEMBLOCK_CSR_CHANGE_PRIV_IMODE_U_WT,
            change_priv_imode_s_wt: plus::MEMBLOCK_CSR_CHANGE_PRIV_IMODE_S_WT,
            change_priv_imode_m_wt: plus::MEMBLOCK_CSR_CHANGE_PRIV_IMODE_M_WT,
            change_priv_dmode_u_wt: plus::MEMBLOCK_CSR_CHANGE_PRIV_DMODE_U_WT,
            change_priv_dmode_s_wt: plus::MEMBLOCK_CSR_CHANGE_PRIV_DMODE_S_WT,
            change_priv_dmode_m_wt: plus::MEMBLOCK_CSR_CHANGE_PRIV_DMODE_M_WT,
            pmp_pma_exception_enable: plus::MEMBLOCK_CSR_PMP_PMA_EXCEPTION_ENABLE,
            pmp_pma_exception_base: plus::MEMBLOCK_CSR_PMP_PMA_EXCEPTION_BASE,
            pmp_pma_exception_range: plus::MEMBLOCK_CSR_PMP_PMA_EXCEPTION_RANGE,
            pmp_exception_r_0_wt: plus::MEMBLOCK_CSR_PMP_EXCEPTION_R_0_WT,
            pmp_exception_r_1_wt: plus::MEMBLOCK_CSR_PMP_EXCEPTION_R_1_WT,
            pmp_exception_w_0_wt: plus::MEMBLOCK_CSR_PMP_EXCEPTION_W_0_WT,
            pmp_exception_w_1_wt: plus::MEMBLOCK_CSR_PMP_EXCEPTION_W_1_WT,
            pmp_exception_x_0_wt: plus::MEMBLOCK_CSR_PMP_EXCEPTION_X_0_WT,
            pmp_exception_x_1_wt: plus::MEMBLOCK_CSR_PMP_EXCEPTION_X_1_WT,
            pma_exception_c_0_wt: plus::MEMBLOCK_CSR_PMA_EXCEPTION_C_0_WT,
            pma_exception_c_1_wt: plus::MEMBLOCK_CSR_PMA_EXCEPTION_C_1_WT,
            pma_exception_atomic_0_wt: plus::MEMBLOCK_CSR_PMA_EXCEPTION_ATOMIC_0_WT,
            pma_exception_atomic_1_wt: plus::MEMBLOCK_CSR_PMA_EXCEPTION_ATOMIC_1_WT
        };
        sfence_control_enable       = plus::MEMBLOCK_SFENCE_CONTROL_ENABLE;
        sfence_control_min_interval = plus::MEMBLOCK_SFENCE_CONTROL_MIN_INTERVAL;
        sfence_control_max_interval = plus::MEMBLOCK_SFENCE_CONTROL_MAX_INTERVAL;
        enq_per_cycle               = get_non_negative_int("MEMBLOCK_ENQ_PER_CYCLE", plus::MEMBLOCK_ENQ_PER_CYCLE);
        enq_per_cycle_rand_en       = plus::MEMBLOCK_ENQ_PER_CYCLE_RAND_EN;
        enq_per_cycle_zero_weight   = get_non_negative_int("MEMBLOCK_ENQ_PER_CYCLE_ZERO_WEIGHT",
                                                            plus::MEMBLOCK_ENQ_PER_CYCLE_ZERO_WEIGHT);
        enq_per_cycle_middle_weight = plus::MEMBLOCK_ENQ_PER_CYCLE_MIDDLE_WEIGHT;
        enq_per_cycle_max_weight    = get_non_negative_int("MEMBLOCK_ENQ_PER_CYCLE_MAX_WEIGHT",
                                                            plus::MEMBLOCK_ENQ_PER_CYCLE_MAX_WEIGHT);
        load_pip_num_limit          = get_non_negative_int("MEMBLOCK_LOAD_PIP_NUM_LIMIT", plus::MEMBLOCK_LOAD_PIP_NUM_LIMIT);
        sta_pip_num_limit           = get_non_negative_int("MEMBLOCK_STA_PIP_NUM_LIMIT", plus::MEMBLOCK_STA_PIP_NUM_LIMIT);
        std_pip_num_limit           = get_non_negative_int("MEMBLOCK_STD_PIP_NUM_LIMIT", plus::MEMBLOCK_STD_PIP_NUM_LIMIT);
        load_pip_num_random_en      = plus::MEMBLOCK_LOAD_PIP_NUM_RANDOM_EN;
        sta_pip_num_random_en       = plus::MEMBLOCK_STA_PIP_NUM_RANDOM_EN;
        std_pip_num_random_en       = plus::MEMBLOCK_STD_PIP_NUM_RANDOM_EN;

        op_class_int_load_wt        = get_non_negative_int("MEMBLOCK_OP_CLASS_INT_LOAD_WT", plus::MEMBLOCK_OP_CLASS_INT_LOAD_WT);
        op_class_fp_load_wt         = get_non_negative_int("MEMBLOCK_OP_CLASS_FP_LOAD_WT", plus::MEMBLOCK_OP_CLASS_FP_LOAD_WT);
        op_class_store_wt           = get_non_negative_int("MEMBLOCK_OP_CLASS_STORE_WT", plus::MEMBLOCK_OP_CLASS_STORE_WT);
        op_class_prefetch_wt        = get_non_negative_int("MEMBLOCK_OP_CLASS_PREFETCH_WT", plus::MEMBLOCK_OP_CLASS_PREFETCH_WT);
        op_class_amo_wt             = get_non_negative_int("MEMBLOCK_OP_CLASS_AMO_WT", plus::MEMBLOCK_OP_CLASS_AMO_WT);
        op_class_cbo_wt             = get_non_negative_int("MEMBLOCK_OP_CLASS_CBO_WT", plus::MEMBLOCK_OP_CLASS_CBO_WT);
        load_fuop_hlvb_wt = get_non_negative_int("MEMBLOCK_LOAD_FUOP_HLVB_WT", plus::MEMBLOCK_LOAD_FUOP_HLVB_WT);
        load_fuop_hlvbu_wt = get_non_negative_int("MEMBLOCK_LOAD_FUOP_HLVBU_WT", plus::MEMBLOCK_LOAD_FUOP_HLVBU_WT);
        load_fuop_hlvh_wt = get_non_negative_int("MEMBLOCK_LOAD_FUOP_HLVH_WT", plus::MEMBLOCK_LOAD_FUOP_HLVH_WT);
        load_fuop_hlvhu_wt = get_non_negative_int("MEMBLOCK_LOAD_FUOP_HLVHU_WT", plus::MEMBLOCK_LOAD_FUOP_HLVHU_WT);
        load_fuop_hlvw_wt = get_non_negative_int("MEMBLOCK_LOAD_FUOP_HLVW_WT", plus::MEMBLOCK_LOAD_FUOP_HLVW_WT);
        load_fuop_hlvwu_wt = get_non_negative_int("MEMBLOCK_LOAD_FUOP_HLVWU_WT", plus::MEMBLOCK_LOAD_FUOP_HLVWU_WT);
        load_fuop_hlvd_wt = get_non_negative_int("MEMBLOCK_LOAD_FUOP_HLVD_WT", plus::MEMBLOCK_LOAD_FUOP_HLVD_WT);
        load_fuop_hlvxhu_wt = get_non_negative_int("MEMBLOCK_LOAD_FUOP_HLVXHU_WT", plus::MEMBLOCK_LOAD_FUOP_HLVXHU_WT);
        load_fuop_hlvxwu_wt = get_non_negative_int("MEMBLOCK_LOAD_FUOP_HLVXWU_WT", plus::MEMBLOCK_LOAD_FUOP_HLVXWU_WT);
        store_fuop_hsvb_wt = get_non_negative_int("MEMBLOCK_STORE_FUOP_HSVB_WT", plus::MEMBLOCK_STORE_FUOP_HSVB_WT);
        store_fuop_hsvh_wt = get_non_negative_int("MEMBLOCK_STORE_FUOP_HSVH_WT", plus::MEMBLOCK_STORE_FUOP_HSVH_WT);
        store_fuop_hsvw_wt = get_non_negative_int("MEMBLOCK_STORE_FUOP_HSVW_WT", plus::MEMBLOCK_STORE_FUOP_HSVW_WT);
        store_fuop_hsvd_wt = get_non_negative_int("MEMBLOCK_STORE_FUOP_HSVD_WT", plus::MEMBLOCK_STORE_FUOP_HSVD_WT);
        sfence_vma_wt = get_non_negative_int("MEMBLOCK_SFENCE_VMA_WT", plus::MEMBLOCK_SFENCE_VMA_WT);
        hfence_vvma_wt = get_non_negative_int("MEMBLOCK_HFENCE_VVMA_WT", plus::MEMBLOCK_HFENCE_VVMA_WT);
        hfence_gvma_wt = get_non_negative_int("MEMBLOCK_HFENCE_GVMA_WT", plus::MEMBLOCK_HFENCE_GVMA_WT);
        hinval_vvma_wt = get_non_negative_int("MEMBLOCK_HINVAL_VVMA_WT", plus::MEMBLOCK_HINVAL_VVMA_WT);
        hinval_gvma_wt = get_non_negative_int("MEMBLOCK_HINVAL_GVMA_WT", plus::MEMBLOCK_HINVAL_GVMA_WT);
        load_fuop_lb_wt             = get_non_negative_int("MEMBLOCK_LOAD_FUOP_LB_WT", plus::MEMBLOCK_LOAD_FUOP_LB_WT);
        load_fuop_lh_wt             = get_non_negative_int("MEMBLOCK_LOAD_FUOP_LH_WT", plus::MEMBLOCK_LOAD_FUOP_LH_WT);
        load_fuop_lw_wt             = get_non_negative_int("MEMBLOCK_LOAD_FUOP_LW_WT", plus::MEMBLOCK_LOAD_FUOP_LW_WT);
        load_fuop_ld_wt             = get_non_negative_int("MEMBLOCK_LOAD_FUOP_LD_WT", plus::MEMBLOCK_LOAD_FUOP_LD_WT);
        load_fuop_lbu_wt            = get_non_negative_int("MEMBLOCK_LOAD_FUOP_LBU_WT", plus::MEMBLOCK_LOAD_FUOP_LBU_WT);
        load_fuop_lhu_wt            = get_non_negative_int("MEMBLOCK_LOAD_FUOP_LHU_WT", plus::MEMBLOCK_LOAD_FUOP_LHU_WT);
        load_fuop_lwu_wt            = get_non_negative_int("MEMBLOCK_LOAD_FUOP_LWU_WT", plus::MEMBLOCK_LOAD_FUOP_LWU_WT);
        store_fuop_sb_wt            = get_non_negative_int("MEMBLOCK_STORE_FUOP_SB_WT", plus::MEMBLOCK_STORE_FUOP_SB_WT);
        store_fuop_sh_wt            = get_non_negative_int("MEMBLOCK_STORE_FUOP_SH_WT", plus::MEMBLOCK_STORE_FUOP_SH_WT);
        store_fuop_sw_wt            = get_non_negative_int("MEMBLOCK_STORE_FUOP_SW_WT", plus::MEMBLOCK_STORE_FUOP_SW_WT);
        store_fuop_sd_wt            = get_non_negative_int("MEMBLOCK_STORE_FUOP_SD_WT", plus::MEMBLOCK_STORE_FUOP_SD_WT);
        prefetch_fuop_i_wt          = get_non_negative_int("MEMBLOCK_PREFETCH_FUOP_I_WT", plus::MEMBLOCK_PREFETCH_FUOP_I_WT);
        prefetch_fuop_r_wt          = get_non_negative_int("MEMBLOCK_PREFETCH_FUOP_R_WT", plus::MEMBLOCK_PREFETCH_FUOP_R_WT);
        prefetch_fuop_w_wt          = get_non_negative_int("MEMBLOCK_PREFETCH_FUOP_W_WT", plus::MEMBLOCK_PREFETCH_FUOP_W_WT);
        cbo_fuop_zero_wt            = get_non_negative_int("MEMBLOCK_CBO_FUOP_ZERO_WT", plus::MEMBLOCK_CBO_FUOP_ZERO_WT);
        cbo_fuop_clean_wt           = get_non_negative_int("MEMBLOCK_CBO_FUOP_CLEAN_WT", plus::MEMBLOCK_CBO_FUOP_CLEAN_WT);
        cbo_fuop_flush_wt           = get_non_negative_int("MEMBLOCK_CBO_FUOP_FLUSH_WT", plus::MEMBLOCK_CBO_FUOP_FLUSH_WT);
        cbo_fuop_inval_wt           = get_non_negative_int("MEMBLOCK_CBO_FUOP_INVAL_WT", plus::MEMBLOCK_CBO_FUOP_INVAL_WT);
        amo_fuop_lr_w_wt            = get_non_negative_int("MEMBLOCK_AMO_FUOP_LR_W_WT", plus::MEMBLOCK_AMO_FUOP_LR_W_WT);
        amo_fuop_sc_w_wt            = get_non_negative_int("MEMBLOCK_AMO_FUOP_SC_W_WT", plus::MEMBLOCK_AMO_FUOP_SC_W_WT);
        amo_fuop_amoswap_w_wt       = get_non_negative_int("MEMBLOCK_AMO_FUOP_AMOSWAP_W_WT", plus::MEMBLOCK_AMO_FUOP_AMOSWAP_W_WT);
        amo_fuop_amoadd_w_wt        = get_non_negative_int("MEMBLOCK_AMO_FUOP_AMOADD_W_WT", plus::MEMBLOCK_AMO_FUOP_AMOADD_W_WT);
        amo_fuop_amoxor_w_wt        = get_non_negative_int("MEMBLOCK_AMO_FUOP_AMOXOR_W_WT", plus::MEMBLOCK_AMO_FUOP_AMOXOR_W_WT);
        amo_fuop_amoand_w_wt        = get_non_negative_int("MEMBLOCK_AMO_FUOP_AMOAND_W_WT", plus::MEMBLOCK_AMO_FUOP_AMOAND_W_WT);
        amo_fuop_amoor_w_wt         = get_non_negative_int("MEMBLOCK_AMO_FUOP_AMOOR_W_WT", plus::MEMBLOCK_AMO_FUOP_AMOOR_W_WT);
        amo_fuop_amomin_w_wt        = get_non_negative_int("MEMBLOCK_AMO_FUOP_AMOMIN_W_WT", plus::MEMBLOCK_AMO_FUOP_AMOMIN_W_WT);
        amo_fuop_amomax_w_wt        = get_non_negative_int("MEMBLOCK_AMO_FUOP_AMOMAX_W_WT", plus::MEMBLOCK_AMO_FUOP_AMOMAX_W_WT);
        amo_fuop_amominu_w_wt       = get_non_negative_int("MEMBLOCK_AMO_FUOP_AMOMINU_W_WT", plus::MEMBLOCK_AMO_FUOP_AMOMINU_W_WT);
        amo_fuop_amomaxu_w_wt       = get_non_negative_int("MEMBLOCK_AMO_FUOP_AMOMAXU_W_WT", plus::MEMBLOCK_AMO_FUOP_AMOMAXU_W_WT);
        amo_fuop_lr_d_wt            = get_non_negative_int("MEMBLOCK_AMO_FUOP_LR_D_WT", plus::MEMBLOCK_AMO_FUOP_LR_D_WT);
        amo_fuop_sc_d_wt            = get_non_negative_int("MEMBLOCK_AMO_FUOP_SC_D_WT", plus::MEMBLOCK_AMO_FUOP_SC_D_WT);
        amo_fuop_amoswap_d_wt       = get_non_negative_int("MEMBLOCK_AMO_FUOP_AMOSWAP_D_WT", plus::MEMBLOCK_AMO_FUOP_AMOSWAP_D_WT);
        amo_fuop_amoadd_d_wt        = get_non_negative_int("MEMBLOCK_AMO_FUOP_AMOADD_D_WT", plus::MEMBLOCK_AMO_FUOP_AMOADD_D_WT);
        amo_fuop_amoxor_d_wt        = get_non_negative_int("MEMBLOCK_AMO_FUOP_AMOXOR_D_WT", plus::MEMBLOCK_AMO_FUOP_AMOXOR_D_WT);
        amo_fuop_amoand_d_wt        = get_non_negative_int("MEMBLOCK_AMO_FUOP_AMOAND_D_WT", plus::MEMBLOCK_AMO_FUOP_AMOAND_D_WT);
        amo_fuop_amoor_d_wt         = get_non_negative_int("MEMBLOCK_AMO_FUOP_AMOOR_D_WT", plus::MEMBLOCK_AMO_FUOP_AMOOR_D_WT);
        amo_fuop_amomin_d_wt        = get_non_negative_int("MEMBLOCK_AMO_FUOP_AMOMIN_D_WT", plus::MEMBLOCK_AMO_FUOP_AMOMIN_D_WT);
        amo_fuop_amomax_d_wt        = get_non_negative_int("MEMBLOCK_AMO_FUOP_AMOMAX_D_WT", plus::MEMBLOCK_AMO_FUOP_AMOMAX_D_WT);
        amo_fuop_amominu_d_wt       = get_non_negative_int("MEMBLOCK_AMO_FUOP_AMOMINU_D_WT", plus::MEMBLOCK_AMO_FUOP_AMOMINU_D_WT);
        amo_fuop_amomaxu_d_wt       = get_non_negative_int("MEMBLOCK_AMO_FUOP_AMOMAXU_D_WT", plus::MEMBLOCK_AMO_FUOP_AMOMAXU_D_WT);
        amo_fuop_amocas_w_wt        = get_non_negative_int("MEMBLOCK_AMO_FUOP_AMOCAS_W_WT", plus::MEMBLOCK_AMO_FUOP_AMOCAS_W_WT);
        amo_fuop_amocas_d_wt        = get_non_negative_int("MEMBLOCK_AMO_FUOP_AMOCAS_D_WT", plus::MEMBLOCK_AMO_FUOP_AMOCAS_D_WT);
        amo_fuop_amocas_q_wt        = get_non_negative_int("MEMBLOCK_AMO_FUOP_AMOCAS_Q_WT", plus::MEMBLOCK_AMO_FUOP_AMOCAS_Q_WT);
        amo_issue_order_mode        = get_non_negative_int("MEMBLOCK_AMO_ISSUE_ORDER_MODE", plus::MEMBLOCK_AMO_ISSUE_ORDER_MODE);
        amo_std_shuffle_en          = get_non_negative_int("MEMBLOCK_AMO_STD_SHUFFLE_EN", plus::MEMBLOCK_AMO_STD_SHUFFLE_EN);
        amo_sta_pipe_index          = get_non_negative_int("MEMBLOCK_AMO_STA_PIPE_INDEX", plus::MEMBLOCK_AMO_STA_PIPE_INDEX);
        amocas_q_paired_std_en      = get_non_negative_int("MEMBLOCK_AMOCAS_Q_PAIRED_STD_EN", plus::MEMBLOCK_AMOCAS_Q_PAIRED_STD_EN);
        amo_misalign_permille       = get_non_negative_int("MEMBLOCK_AMO_MISALIGN_PERMILLE", plus::MEMBLOCK_AMO_MISALIGN_PERMILLE);
        amo_lr_sc_pair_en_1_wt      = get_non_negative_int("MEMBLOCK_AMO_LR_SC_PAIR_EN_1_WT", plus::MEMBLOCK_AMO_LR_SC_PAIR_EN_1_WT);
        amo_lr_sc_same_addr_1_wt    = get_non_negative_int("MEMBLOCK_AMO_LR_SC_SAME_ADDR_1_WT", plus::MEMBLOCK_AMO_LR_SC_SAME_ADDR_1_WT);
        amo_lr_sc_dist_fixed_wt     = get_non_negative_int("MEMBLOCK_AMO_LR_SC_DIST_FIXED_WT", plus::MEMBLOCK_AMO_LR_SC_DIST_FIXED_WT);
        amo_lr_sc_dist_fixed_value  = get_non_negative_int("MEMBLOCK_AMO_LR_SC_DIST_FIXED_VALUE", plus::MEMBLOCK_AMO_LR_SC_DIST_FIXED_VALUE);
        amo_lr_sc_dist_0_wt         = get_non_negative_int("MEMBLOCK_AMO_LR_SC_DIST_0_WT", plus::MEMBLOCK_AMO_LR_SC_DIST_0_WT);
        amo_lr_sc_dist_1_5_wt       = get_non_negative_int("MEMBLOCK_AMO_LR_SC_DIST_1_5_WT", plus::MEMBLOCK_AMO_LR_SC_DIST_1_5_WT);
        amo_lr_sc_dist_6_10_wt      = get_non_negative_int("MEMBLOCK_AMO_LR_SC_DIST_6_10_WT", plus::MEMBLOCK_AMO_LR_SC_DIST_6_10_WT);
        amo_lr_sc_dist_11_100_wt    = get_non_negative_int("MEMBLOCK_AMO_LR_SC_DIST_11_100_WT", plus::MEMBLOCK_AMO_LR_SC_DIST_11_100_WT);
        amo_cas_prefill_en_1_wt = get_non_negative_int("MEMBLOCK_AMO_CAS_PREFILL_EN_1_WT", plus::MEMBLOCK_AMO_CAS_PREFILL_EN_1_WT);
        amo_cas_prefill_dist_wt[0] = get_non_negative_int("MEMBLOCK_AMO_CAS_PREFILL_DIST_1_5_WT", plus::MEMBLOCK_AMO_CAS_PREFILL_DIST_1_5_WT);
        amo_cas_prefill_dist_wt[1] = get_non_negative_int("MEMBLOCK_AMO_CAS_PREFILL_DIST_6_10_WT", plus::MEMBLOCK_AMO_CAS_PREFILL_DIST_6_10_WT);
        amo_cas_prefill_dist_wt[2] = get_non_negative_int("MEMBLOCK_AMO_CAS_PREFILL_DIST_11_30_WT", plus::MEMBLOCK_AMO_CAS_PREFILL_DIST_11_30_WT);
        boundary_profile_gen_en     = plus::MEMBLOCK_BOUNDARY_PROFILE_GEN_EN;
        boundary_aligned_wt         = get_non_negative_int("MEMBLOCK_BOUNDARY_ALIGNED_WT", plus::MEMBLOCK_BOUNDARY_ALIGNED_WT);
        boundary_misalign_within_8b_wt = get_non_negative_int("MEMBLOCK_BOUNDARY_MISALIGN_WITHIN_8B_WT", plus::MEMBLOCK_BOUNDARY_MISALIGN_WITHIN_8B_WT);
        boundary_cross_8b_within_16b_wt = get_non_negative_int("MEMBLOCK_BOUNDARY_CROSS_8B_WITHIN_16B_WT", plus::MEMBLOCK_BOUNDARY_CROSS_8B_WITHIN_16B_WT);
        boundary_cross_16b_same_line_wt = get_non_negative_int("MEMBLOCK_BOUNDARY_CROSS_16B_SAME_LINE_WT", plus::MEMBLOCK_BOUNDARY_CROSS_16B_SAME_LINE_WT);
        boundary_cross_cacheline_same_4k_wt = get_non_negative_int("MEMBLOCK_BOUNDARY_CROSS_CACHELINE_SAME_4K_WT", plus::MEMBLOCK_BOUNDARY_CROSS_CACHELINE_SAME_4K_WT);
        boundary_cross_4k_wt        = get_non_negative_int("MEMBLOCK_BOUNDARY_CROSS_4K_WT", plus::MEMBLOCK_BOUNDARY_CROSS_4K_WT);
        store_cross_8b_within_16b_en = plus::MEMBLOCK_STORE_CROSS_8B_WITHIN_16B_EN;
        lsq_resync_on_mismatch      = plus::MEMBLOCK_LSQ_RESYNC_ON_MISMATCH;

        send_pri_mode_en            = plus::MEMBLOCK_SEND_PRI_MODE_EN;
        global_send_pri_en_wt       = get_non_negative_int("MEMBLOCK_GLOBAL_SEND_PRI_EN_WT", plus::MEMBLOCK_GLOBAL_SEND_PRI_EN_WT);
        send_pri_default            = get_non_negative_int("MEMBLOCK_SEND_PRI_DEFAULT", plus::MEMBLOCK_SEND_PRI_DEFAULT);
        send_pri_low_wt             = get_non_negative_int("MEMBLOCK_SEND_PRI_LOW_WT", plus::MEMBLOCK_SEND_PRI_LOW_WT);
        send_pri_mid_wt             = get_non_negative_int("MEMBLOCK_SEND_PRI_MID_WT", plus::MEMBLOCK_SEND_PRI_MID_WT);
        send_pri_high_wt            = get_non_negative_int("MEMBLOCK_SEND_PRI_HIGH_WT", plus::MEMBLOCK_SEND_PRI_HIGH_WT);
        send_pri_std_default        = get_non_negative_int("MEMBLOCK_SEND_PRI_STD_DEFAULT", plus::MEMBLOCK_SEND_PRI_STD_DEFAULT);
        send_pri_std_low_wt         = get_non_negative_int("MEMBLOCK_SEND_PRI_STD_LOW_WT", plus::MEMBLOCK_SEND_PRI_STD_LOW_WT);
        send_pri_std_mid_wt         = get_non_negative_int("MEMBLOCK_SEND_PRI_STD_MID_WT", plus::MEMBLOCK_SEND_PRI_STD_MID_WT);
        send_pri_std_high_wt        = get_non_negative_int("MEMBLOCK_SEND_PRI_STD_HIGH_WT", plus::MEMBLOCK_SEND_PRI_STD_HIGH_WT);

        addr_reuse_en_1_wt          = get_non_negative_int("MEMBLOCK_ADDR_REUSE_EN_1_WT", plus::MEMBLOCK_ADDR_REUSE_EN_1_WT);
        addr_reuse_en_0_wt          = get_non_negative_int("MEMBLOCK_ADDR_REUSE_EN_0_WT", plus::MEMBLOCK_ADDR_REUSE_EN_0_WT);
        addr_reuse_load_after_store_wt = get_non_negative_int("MEMBLOCK_ADDR_REUSE_LOAD_AFTER_STORE_WT", plus::MEMBLOCK_ADDR_REUSE_LOAD_AFTER_STORE_WT);
        addr_reuse_load_after_load_wt  = get_non_negative_int("MEMBLOCK_ADDR_REUSE_LOAD_AFTER_LOAD_WT", plus::MEMBLOCK_ADDR_REUSE_LOAD_AFTER_LOAD_WT);
        addr_reuse_store_after_load_wt = get_non_negative_int("MEMBLOCK_ADDR_REUSE_STORE_AFTER_LOAD_WT", plus::MEMBLOCK_ADDR_REUSE_STORE_AFTER_LOAD_WT);
        addr_reuse_store_after_store_wt = get_non_negative_int("MEMBLOCK_ADDR_REUSE_STORE_AFTER_STORE_WT", plus::MEMBLOCK_ADDR_REUSE_STORE_AFTER_STORE_WT);
        addr_reuse_keep_ref_size_en_1_wt = get_non_negative_int("MEMBLOCK_ADDR_REUSE_KEEP_REF_SIZE_EN_1_WT", plus::MEMBLOCK_ADDR_REUSE_KEEP_REF_SIZE_EN_1_WT);
        addr_reuse_keep_ref_size_en_0_wt = get_non_negative_int("MEMBLOCK_ADDR_REUSE_KEEP_REF_SIZE_EN_0_WT", plus::MEMBLOCK_ADDR_REUSE_KEEP_REF_SIZE_EN_0_WT);
        addr_ref_window_fixed       = get_non_negative_int("MEMBLOCK_ADDR_REF_WINDOW_FIXED", plus::MEMBLOCK_ADDR_REF_WINDOW_FIXED);
        addr_ref_window_small_weight = get_non_negative_int("MEMBLOCK_ADDR_REF_WINDOW_SMALL_WEIGHT", plus::MEMBLOCK_ADDR_REF_WINDOW_SMALL_WEIGHT);
        addr_ref_window_medium_weight = get_non_negative_int("MEMBLOCK_ADDR_REF_WINDOW_MEDIUM_WEIGHT", plus::MEMBLOCK_ADDR_REF_WINDOW_MEDIUM_WEIGHT);
        addr_ref_window_large_weight = get_non_negative_int("MEMBLOCK_ADDR_REF_WINDOW_LARGE_WEIGHT", plus::MEMBLOCK_ADDR_REF_WINDOW_LARGE_WEIGHT);
        rob_start_fixed_en          = plus::MEMBLOCK_ROB_START_FIXED_EN;
        rob_start_fixed_value       = get_non_negative_int("MEMBLOCK_ROB_START_FIXED_VALUE", plus::MEMBLOCK_ROB_START_FIXED_VALUE);
        rob_start_zero_wt           = get_non_negative_int("MEMBLOCK_ROB_START_ZERO_WT", plus::MEMBLOCK_ROB_START_ZERO_WT);
        rob_start_mid_wt            = get_non_negative_int("MEMBLOCK_ROB_START_MID_WT", plus::MEMBLOCK_ROB_START_MID_WT);
        rob_start_near_wrap_wt      = get_non_negative_int("MEMBLOCK_ROB_START_NEAR_WRAP_WT", plus::MEMBLOCK_ROB_START_NEAR_WRAP_WT);

        delay_0_wt                  = get_non_negative_int("MEMBLOCK_DELAY_0_WT", plus::MEMBLOCK_DELAY_0_WT);
        delay_1_20_wt               = get_non_negative_int("MEMBLOCK_DELAY_1_20_WT", plus::MEMBLOCK_DELAY_1_20_WT);
        delay_21_50_wt              = get_non_negative_int("MEMBLOCK_DELAY_21_50_WT", plus::MEMBLOCK_DELAY_21_50_WT);

        mdp_load_wait_wt            = get_non_negative_int("MEMBLOCK_MDP_LOAD_WAIT_WT", plus::MEMBLOCK_MDP_LOAD_WAIT_WT);
        mdp_storeset_hit_wt         = get_non_negative_int("MEMBLOCK_MDP_STORESET_HIT_WT", plus::MEMBLOCK_MDP_STORESET_HIT_WT);
        load_wait_strict_wt         = get_non_negative_int("MEMBLOCK_LOAD_WAIT_STRICT_WT", plus::MEMBLOCK_LOAD_WAIT_STRICT_WT);
        rvc_wt                      = get_non_negative_int("MEMBLOCK_RVC_WT", plus::MEMBLOCK_RVC_WT);
        pc_base                     = plus::MEMBLOCK_PC_BASE;
        pc_stride                   = get_non_negative_int("MEMBLOCK_PC_STRIDE", plus::MEMBLOCK_PC_STRIDE);
        ftq_idx_base                = get_non_negative_int("MEMBLOCK_FTQ_IDX_BASE", plus::MEMBLOCK_FTQ_IDX_BASE);
        pdest_base                  = get_non_negative_int("MEMBLOCK_PDEST_BASE", plus::MEMBLOCK_PDEST_BASE);
        pdest_range                 = get_non_negative_int("MEMBLOCK_PDEST_RANGE", plus::MEMBLOCK_PDEST_RANGE);

        l2tlb_level_weight_en = plus::MEMBLOCK_L2TLB_LEVEL_WEIGHT_EN;
        l2tlb_s1_fault_wt[0] = get_non_negative_int("MEMBLOCK_L2TLB_S1_PF_1_WT", plus::MEMBLOCK_L2TLB_S1_PF_1_WT);
        l2tlb_s1_fault_wt[1] = get_non_negative_int("MEMBLOCK_L2TLB_S1_AF_1_WT", plus::MEMBLOCK_L2TLB_S1_AF_1_WT);
        l2tlb_s2_fault_wt[0] = get_non_negative_int("MEMBLOCK_L2TLB_S2_GPF_1_WT", plus::MEMBLOCK_L2TLB_S2_GPF_1_WT);
        l2tlb_s2_fault_wt[1] = get_non_negative_int("MEMBLOCK_L2TLB_S2_GAF_1_WT", plus::MEMBLOCK_L2TLB_S2_GAF_1_WT);
        l2tlb_s1_level_wt[0] = get_non_negative_int("MEMBLOCK_L2TLB_S1_LEVEL_0_WT", plus::MEMBLOCK_L2TLB_S1_LEVEL_0_WT);
        l2tlb_s1_level_wt[1] = get_non_negative_int("MEMBLOCK_L2TLB_S1_LEVEL_1_WT", plus::MEMBLOCK_L2TLB_S1_LEVEL_1_WT);
        l2tlb_s1_level_wt[2] = get_non_negative_int("MEMBLOCK_L2TLB_S1_LEVEL_2_WT", plus::MEMBLOCK_L2TLB_S1_LEVEL_2_WT);
        l2tlb_s1_level_wt[3] = get_non_negative_int("MEMBLOCK_L2TLB_S1_LEVEL_3_WT", plus::MEMBLOCK_L2TLB_S1_LEVEL_3_WT);
        l2tlb_s2_level_wt[0] = get_non_negative_int("MEMBLOCK_L2TLB_S2_LEVEL_0_WT", plus::MEMBLOCK_L2TLB_S2_LEVEL_0_WT);
        l2tlb_s2_level_wt[1] = get_non_negative_int("MEMBLOCK_L2TLB_S2_LEVEL_1_WT", plus::MEMBLOCK_L2TLB_S2_LEVEL_1_WT);
        l2tlb_s2_level_wt[2] = get_non_negative_int("MEMBLOCK_L2TLB_S2_LEVEL_2_WT", plus::MEMBLOCK_L2TLB_S2_LEVEL_2_WT);
        l2tlb_s2_level_wt[3] = get_non_negative_int("MEMBLOCK_L2TLB_S2_LEVEL_3_WT", plus::MEMBLOCK_L2TLB_S2_LEVEL_3_WT);
        l2tlb_s1_pte_mode = get_non_negative_int("MEMBLOCK_L2TLB_S1_PTE_MODE", plus::MEMBLOCK_L2TLB_S1_PTE_MODE);
        l2tlb_s2_pte_mode = get_non_negative_int("MEMBLOCK_L2TLB_S2_PTE_MODE", plus::MEMBLOCK_L2TLB_S2_PTE_MODE);
        l2tlb_s1_pte_1_wt[0] = get_non_negative_int("MEMBLOCK_L2TLB_S1_PTE_R_1_WT", plus::MEMBLOCK_L2TLB_S1_PTE_R_1_WT);
        l2tlb_s1_pte_1_wt[1] = get_non_negative_int("MEMBLOCK_L2TLB_S1_PTE_W_1_WT", plus::MEMBLOCK_L2TLB_S1_PTE_W_1_WT);
        l2tlb_s1_pte_1_wt[2] = get_non_negative_int("MEMBLOCK_L2TLB_S1_PTE_X_1_WT", plus::MEMBLOCK_L2TLB_S1_PTE_X_1_WT);
        l2tlb_s1_pte_1_wt[3] = get_non_negative_int("MEMBLOCK_L2TLB_S1_PTE_U_1_WT", plus::MEMBLOCK_L2TLB_S1_PTE_U_1_WT);
        l2tlb_s1_pte_1_wt[4] = get_non_negative_int("MEMBLOCK_L2TLB_S1_PTE_G_1_WT", plus::MEMBLOCK_L2TLB_S1_PTE_G_1_WT);
        l2tlb_s1_pte_1_wt[5] = get_non_negative_int("MEMBLOCK_L2TLB_S1_PTE_A_1_WT", plus::MEMBLOCK_L2TLB_S1_PTE_A_1_WT);
        l2tlb_s1_pte_1_wt[6] = get_non_negative_int("MEMBLOCK_L2TLB_S1_PTE_D_1_WT", plus::MEMBLOCK_L2TLB_S1_PTE_D_1_WT);
        l2tlb_s1_pte_1_wt[7] = get_non_negative_int("MEMBLOCK_L2TLB_S1_PTE_N_1_WT", plus::MEMBLOCK_L2TLB_S1_PTE_N_1_WT);
        l2tlb_s1_pte_1_wt[8] = get_non_negative_int("MEMBLOCK_L2TLB_S1_PTE_V_1_WT", plus::MEMBLOCK_L2TLB_S1_PTE_V_1_WT);
        for (int i = 0; i < 8; i++) begin
            string field_name;
            case (i)
                0: field_name = "R"; 1: field_name = "W"; 2: field_name = "X"; 3: field_name = "U";
                4: field_name = "G"; 5: field_name = "A"; 6: field_name = "D"; default: field_name = "N";
            endcase
            l2tlb_s2_pte_1_wt[i] = get_non_negative_int(
                $sformatf("MEMBLOCK_L2TLB_S2_PTE_%s_1_WT", field_name),
                (i == 0) ? plus::MEMBLOCK_L2TLB_S2_PTE_R_1_WT :
                (i == 1) ? plus::MEMBLOCK_L2TLB_S2_PTE_W_1_WT :
                (i == 2) ? plus::MEMBLOCK_L2TLB_S2_PTE_X_1_WT :
                (i == 3) ? plus::MEMBLOCK_L2TLB_S2_PTE_U_1_WT :
                (i == 4) ? plus::MEMBLOCK_L2TLB_S2_PTE_G_1_WT :
                (i == 5) ? plus::MEMBLOCK_L2TLB_S2_PTE_A_1_WT :
                (i == 6) ? plus::MEMBLOCK_L2TLB_S2_PTE_D_1_WT : plus::MEMBLOCK_L2TLB_S2_PTE_N_1_WT);
        end
        l2tlb_s1_pbmt_wt[0] = get_non_negative_int("MEMBLOCK_L2TLB_S1_PBMT_0_WT", plus::MEMBLOCK_L2TLB_S1_PBMT_0_WT);
        l2tlb_s1_pbmt_wt[1] = get_non_negative_int("MEMBLOCK_L2TLB_S1_PBMT_1_WT", plus::MEMBLOCK_L2TLB_S1_PBMT_1_WT);
        l2tlb_s1_pbmt_wt[2] = get_non_negative_int("MEMBLOCK_L2TLB_S1_PBMT_2_WT", plus::MEMBLOCK_L2TLB_S1_PBMT_2_WT);
        l2tlb_s2_pbmt_wt[0] = get_non_negative_int("MEMBLOCK_L2TLB_S2_PBMT_0_WT", plus::MEMBLOCK_L2TLB_S2_PBMT_0_WT);
        l2tlb_s2_pbmt_wt[1] = get_non_negative_int("MEMBLOCK_L2TLB_S2_PBMT_1_WT", plus::MEMBLOCK_L2TLB_S2_PBMT_1_WT);
        l2tlb_s2_pbmt_wt[2] = get_non_negative_int("MEMBLOCK_L2TLB_S2_PBMT_2_WT", plus::MEMBLOCK_L2TLB_S2_PBMT_2_WT);

        main_vaddr_base             = plus::MEMBLOCK_MAIN_VADDR_BASE;
        main_vaddr_range            = plus::MEMBLOCK_MAIN_VADDR_RANGE;
        paddr_base                  = plus::MEMBLOCK_PADDR_BASE;
        paddr_range                 = plus::MEMBLOCK_PADDR_RANGE;
        common_observe_en = plus::MEMBLOCK_COMMON_OBSERVE_EN;
        common_page_permute_en = plus::MEMBLOCK_COMMON_PAGE_PERMUTE_EN;
        common_segment_gap = get_non_negative_int("MEMBLOCK_COMMON_SEGMENT_GAP", plus::MEMBLOCK_COMMON_SEGMENT_GAP);
        common_pressure_delay = get_non_negative_int("MEMBLOCK_COMMON_PRESSURE_DELAY", plus::MEMBLOCK_COMMON_PRESSURE_DELAY);
        main_mem_ranges_en          = plus::MEMBLOCK_MAIN_MEM_RANGES_EN;
        pma_pmp_model_en            = plus::MEMBLOCK_PMA_PMP_MODEL_EN;
        pma_pmp_raw_compare_en      = plus::MEMBLOCK_PMA_PMP_RAW_COMPARE_EN;
        pma_pmp_xmr_check_en        = plus::MEMBLOCK_PMA_PMP_XMR_CHECK_EN;
        pma_pmp_undefined_after_tlb_fault =
            plus::MEMBLOCK_PMA_PMP_UNDEFINED_AFTER_TLB_FAULT;
        hard_xz_check_en             = plus::MEMBLOCK_HARD_XZ_CHECK_EN;
        memblock_sync_pkg::set_hard_xz_check_en(hard_xz_check_en);
        trigger_check_en             = plus::MEMBLOCK_CHECK_TRIGGER_EN;
        active_seq_no_progress_warn_cycles = get_non_negative_int("MEMBLOCK_ACTIVE_SEQ_NO_PROGRESS_WARN_CYCLES", plus::MEMBLOCK_ACTIVE_SEQ_NO_PROGRESS_WARN_CYCLES);
        vec_issue_no_progress_error_cycles = get_non_negative_int("MEMBLOCK_VEC_ISSUE_NO_PROGRESS_ERROR_CYCLES", plus::MEMBLOCK_VEC_ISSUE_NO_PROGRESS_ERROR_CYCLES);
        dispatch_issue_seq_en       = plus::MEMBLOCK_DISPATCH_ISSUE_SEQ_EN;
        dispatch_issue_nonblocking_en = plus::MEMBLOCK_DISPATCH_ISSUE_NONBLOCKING_EN;
        dispatch_ready_timeout      = get_non_negative_int("MEMBLOCK_DISPATCH_READY_TIMEOUT", plus::MEMBLOCK_DISPATCH_READY_TIMEOUT);
        vec_dispatch_ready_timeout  = get_non_negative_int("MEMBLOCK_VEC_DISPATCH_READY_TIMEOUT", plus::MEMBLOCK_VEC_DISPATCH_READY_TIMEOUT);
        redirect_seq_en             = plus::MEMBLOCK_REDIRECT_SEQ_EN;
        redirect_drive_timeout      = get_non_negative_int("MEMBLOCK_REDIRECT_DRIVE_TIMEOUT", plus::MEMBLOCK_REDIRECT_DRIVE_TIMEOUT);
        redirect_freeze_timeout     = get_non_negative_int("MEMBLOCK_REDIRECT_FREEZE_TIMEOUT", plus::MEMBLOCK_REDIRECT_FREEZE_TIMEOUT);
        sta_real_wb_pass_en         = plus::MEMBLOCK_STA_REAL_WB_PASS_EN;
        lsqenq_seq_en               = plus::MEMBLOCK_LSQENQ_SEQ_EN;
        lsqenq_ready_timeout        = get_non_negative_int("MEMBLOCK_LSQENQ_READY_TIMEOUT", plus::MEMBLOCK_LSQENQ_READY_TIMEOUT);
        lsqcommit_seq_en            = plus::MEMBLOCK_LSQCOMMIT_SEQ_EN;
        flushsb_seq_en              = plus::MEMBLOCK_FLUSHSB_SEQ_EN;
        flushsb_request_cycle       = get_non_negative_int("MEMBLOCK_FLUSHSB_REQUEST_CYCLE", plus::MEMBLOCK_FLUSHSB_REQUEST_CYCLE);
        flushsb_timeout             = get_non_negative_int("MEMBLOCK_FLUSHSB_TIMEOUT", plus::MEMBLOCK_FLUSHSB_TIMEOUT);
        replay_wait_ptw_en          = plus::MEMBLOCK_REPLAY_WAIT_PTW_EN;
        replay_wait_ptw_timeout     = get_non_negative_int("MEMBLOCK_REPLAY_WAIT_PTW_TIMEOUT", plus::MEMBLOCK_REPLAY_WAIT_PTW_TIMEOUT);
        l2_rsp_delay_zero_wt        = get_non_negative_int("MEMBLOCK_L2_RSP_DELAY_ZERO_WT", plus::MEMBLOCK_L2_RSP_DELAY_ZERO_WT);
        l2_rsp_delay_small_wt       = get_non_negative_int("MEMBLOCK_L2_RSP_DELAY_SMALL_WT", plus::MEMBLOCK_L2_RSP_DELAY_SMALL_WT);
        l2_rsp_delay_medium_wt      = get_non_negative_int("MEMBLOCK_L2_RSP_DELAY_MEDIUM_WT", plus::MEMBLOCK_L2_RSP_DELAY_MEDIUM_WT);
        l2_rsp_delay_large_wt       = get_non_negative_int("MEMBLOCK_L2_RSP_DELAY_LARGE_WT", plus::MEMBLOCK_L2_RSP_DELAY_LARGE_WT);
        uncache_rsp_delay_zero_wt   = get_non_negative_int("MEMBLOCK_UNCACHE_RSP_DELAY_ZERO_WT", plus::MEMBLOCK_UNCACHE_RSP_DELAY_ZERO_WT);
        uncache_rsp_delay_small_wt  = get_non_negative_int("MEMBLOCK_UNCACHE_RSP_DELAY_SMALL_WT", plus::MEMBLOCK_UNCACHE_RSP_DELAY_SMALL_WT);
        uncache_rsp_delay_medium_wt = get_non_negative_int("MEMBLOCK_UNCACHE_RSP_DELAY_MEDIUM_WT", plus::MEMBLOCK_UNCACHE_RSP_DELAY_MEDIUM_WT);
        uncache_rsp_delay_large_wt  = get_non_negative_int("MEMBLOCK_UNCACHE_RSP_DELAY_LARGE_WT", plus::MEMBLOCK_UNCACHE_RSP_DELAY_LARGE_WT);
        l2_rsp_reorder_en           = plus::MEMBLOCK_L2_RSP_REORDER_EN;
        uncache_rsp_reorder_en      = plus::MEMBLOCK_UNCACHE_RSP_REORDER_EN;
        l2_grantdata_denied_wt      = get_non_negative_int("MEMBLOCK_L2_GRANTDATA_DENIED_WT", plus::MEMBLOCK_L2_GRANTDATA_DENIED_WT);
        l2_grantdata_corrupt_wt     = get_non_negative_int("MEMBLOCK_L2_GRANTDATA_CORRUPT_WT", plus::MEMBLOCK_L2_GRANTDATA_CORRUPT_WT);
        l2_cbo_ack_denied_wt        = get_non_negative_int("MEMBLOCK_L2_CBO_ACK_DENIED_WT", plus::MEMBLOCK_L2_CBO_ACK_DENIED_WT);
        l2_cbo_ack_corrupt_wt       = get_non_negative_int("MEMBLOCK_L2_CBO_ACK_CORRUPT_WT", plus::MEMBLOCK_L2_CBO_ACK_CORRUPT_WT);
        uncache_denied_wt           = get_non_negative_int("MEMBLOCK_UNCACHE_DENIED_WT", plus::MEMBLOCK_UNCACHE_DENIED_WT);
        uncache_corrupt_wt          = get_non_negative_int("MEMBLOCK_UNCACHE_CORRUPT_WT", plus::MEMBLOCK_UNCACHE_CORRUPT_WT);
        l2_hint_valid_wt            = get_non_negative_int("MEMBLOCK_L2_HINT_VALID_WT", plus::MEMBLOCK_L2_HINT_VALID_WT);
        l2_probe_en                  = plus::MEMBLOCK_L2_PROBE_EN;
        l2_probe_pre_start_wt        = get_non_negative_int("MEMBLOCK_L2_PROBE_PRE_START_WT", plus::MEMBLOCK_L2_PROBE_PRE_START_WT);
        l2_probe_count_one_wt        = get_non_negative_int("MEMBLOCK_L2_PROBE_COUNT_ONE_WT", plus::MEMBLOCK_L2_PROBE_COUNT_ONE_WT);
        l2_probe_count_mid_wt        = get_non_negative_int("MEMBLOCK_L2_PROBE_COUNT_MID_WT", plus::MEMBLOCK_L2_PROBE_COUNT_MID_WT);
        l2_probe_count_large_wt      = get_non_negative_int("MEMBLOCK_L2_PROBE_COUNT_LARGE_WT", plus::MEMBLOCK_L2_PROBE_COUNT_LARGE_WT);
        l2_probe_to_b_wt             = get_non_negative_int("MEMBLOCK_L2_PROBE_TO_B_WT", plus::MEMBLOCK_L2_PROBE_TO_B_WT);
        l2tlb_seq_en                = plus::MEMBLOCK_L2TLB_SEQ_EN;
        l2tlb_max_outstanding       = get_non_negative_int("MEMBLOCK_L2TLB_MAX_OUTSTANDING", plus::MEMBLOCK_L2TLB_MAX_OUTSTANDING);
        l2tlb_resp_reorder_en       = plus::MEMBLOCK_L2TLB_RESP_REORDER_EN;
        l2tlb_resp_mid_latency      = get_non_negative_int("MEMBLOCK_L2TLB_RESP_MID_LATENCY", plus::MEMBLOCK_L2TLB_RESP_MID_LATENCY);
        l2tlb_resp_long_latency     = get_non_negative_int("MEMBLOCK_L2TLB_RESP_LONG_LATENCY", plus::MEMBLOCK_L2TLB_RESP_LONG_LATENCY);
        l2tlb_resp_1c_wt            = get_non_negative_int("MEMBLOCK_L2TLB_RESP_1C_WT", plus::MEMBLOCK_L2TLB_RESP_1C_WT);
        l2tlb_resp_mid_wt           = get_non_negative_int("MEMBLOCK_L2TLB_RESP_MID_WT", plus::MEMBLOCK_L2TLB_RESP_MID_WT);
        l2tlb_resp_long_wt          = get_non_negative_int("MEMBLOCK_L2TLB_RESP_LONG_WT", plus::MEMBLOCK_L2TLB_RESP_LONG_WT);
        l2tlb_idle_stop_cycle       = get_non_negative_int("MEMBLOCK_L2TLB_IDLE_STOP_CYCLE", plus::MEMBLOCK_L2TLB_IDLE_STOP_CYCLE);
        l2tlb_ppn_region_random_wt = get_non_negative_int(
            "MEMBLOCK_L2TLB_PPN_REGION_RANDOM_WT", plus::MEMBLOCK_L2TLB_PPN_REGION_RANDOM_WT);
        l2tlb_ppn_region_id = plus::MEMBLOCK_L2TLB_PPN_REGION_ID;
        l2tlb_ppn_reuse_en          = plus::MEMBLOCK_L2TLB_PPN_REUSE_EN;
        l2tlb_ppn_reuse_history_size = get_non_negative_int(
            "MEMBLOCK_L2TLB_PPN_REUSE_HISTORY_SIZE",
            plus::MEMBLOCK_L2TLB_PPN_REUSE_HISTORY_SIZE);
        l2tlb_ppn_reuse_wt = get_non_negative_int(
            "MEMBLOCK_L2TLB_PPN_REUSE_WT",
            plus::MEMBLOCK_L2TLB_PPN_REUSE_WT);
    endfunction:load_from_plus

    // 中文注释：在 responder 开放 ready 前校验本专项的静态 payload 配置。
    // 该函数只诊断配置，不选择 level/PBMT，也不修改 entry、pending 或 lifecycle 状态。
    static function void check_l2tlb_payload_weight_cfg();
        for (int i = 0; i < 4; i++) begin
            if (l2tlb_s1_level_wt[i] > 100 || l2tlb_s2_level_wt[i] > 100) begin
                if (l2tlb_level_weight_en) `uvm_fatal("SEQ_CSR_CFG", "enabled L2TLB level weight must be in [0:100]")
            end
        end
        for (int i = 0; i < 2; i++) begin
            if (l2tlb_s1_fault_wt[i] > 100 || l2tlb_s2_fault_wt[i] > 100)
                `uvm_fatal("SEQ_CSR_CFG", "L2TLB fault weight must be in [0:100]");
        end
        for (int i = 0; i < 9; i++) begin
            if (l2tlb_s1_pte_1_wt[i] > 100) `uvm_fatal("SEQ_CSR_CFG", "S1 PTE weight must be in [0:100]");
        end
        for (int i = 0; i < 8; i++) begin
            if (l2tlb_s2_pte_1_wt[i] > 100) `uvm_fatal("SEQ_CSR_CFG", "S2 PTE weight must be in [0:100]");
        end
        for (int i = 0; i < 3; i++) begin
            if (l2tlb_s1_pbmt_wt[i] > 100 || l2tlb_s2_pbmt_wt[i] > 100)
                `uvm_fatal("SEQ_CSR_CFG", "L2TLB PBMT weight must be in [0:100]");
        end
        if (l2tlb_s1_pbmt_wt[0] + l2tlb_s1_pbmt_wt[1] + l2tlb_s1_pbmt_wt[2] == 0 ||
            l2tlb_s2_pbmt_wt[0] + l2tlb_s2_pbmt_wt[1] + l2tlb_s2_pbmt_wt[2] == 0)
            `uvm_fatal("SEQ_CSR_CFG", "S1/S2 PBMT weights must not be all zero");
        if (l2tlb_s1_pte_mode > 2 || l2tlb_s2_pte_mode > 2)
            `uvm_fatal("SEQ_CSR_CFG", "S1/S2 PTE mode must be LEGAL, MIXED or EXCEPTION_BIASED");
        if (l2tlb_level_weight_en && main_mem_ranges_en)
            `uvm_fatal("SEQ_CSR_CFG", "LEVEL_WEIGHT_EN requires MAIN_MEM_RANGES_EN=0");
    endfunction:check_l2tlb_payload_weight_cfg

    // 中文注释：只校验 PPN reuse 参数的表达范围，不读取 history、不随机且不修改 TLB entry。
    // ENABLE 打开时 FIFO 容量必须非零；关闭时允许容量为零以保持旧路径完全旁路。
    static function void check_l2tlb_ppn_reuse_cfg();
        if (l2tlb_ppn_region_random_wt > 100 ||
            l2tlb_ppn_region_id < -1 || l2tlb_ppn_region_id > 6)
            `uvm_fatal("SEQ_CSR_CFG", "invalid routed PPN window probability or ID")
        if (l2tlb_ppn_reuse_history_size > 256) begin
            `uvm_fatal("SEQ_CSR_CFG",
                       $sformatf("MEMBLOCK_L2TLB_PPN_REUSE_HISTORY_SIZE=%0d exceeds framework bound=256",
                                 l2tlb_ppn_reuse_history_size))
        end
        if (l2tlb_ppn_reuse_wt > 100) begin
            `uvm_fatal("SEQ_CSR_CFG",
                       $sformatf("MEMBLOCK_L2TLB_PPN_REUSE_WT=%0d must be within [0:100]",
                                 l2tlb_ppn_reuse_wt))
        end
        if (l2tlb_ppn_reuse_en && l2tlb_ppn_reuse_history_size == 0) begin
            `uvm_fatal("SEQ_CSR_CFG",
                       "MEMBLOCK_L2TLB_PPN_REUSE_HISTORY_SIZE must be non-zero when reuse is enabled")
        end
    endfunction:check_l2tlb_ppn_reuse_cfg

    // 抽象职责：只校验控制 worker topology plus 的枚举范围；不冻结、不改写运行期状态。
    static function void check_control_worker_topology_mode();
        if (control_worker_topology_mode < 0 || control_worker_topology_mode > 3) begin
            `uvm_fatal("SEQ_CSR_CFG",
                       $sformatf("MEMBLOCK_CONTROL_WORKER_TOPOLOGY_MODE=%0d must be within [0:3]",
                                 control_worker_topology_mode))
        end
    endfunction:check_control_worker_topology_mode

    // 抽象职责：只校验已启用控制标记的预约间隔；enable=0 时该组 interval 不参与语义。
    static function void check_control_interval_config(input string control_name,
                                                       input bit enabled,
                                                       input int min_interval,
                                                       input int max_interval);
        if (!enabled) begin
            return;
        end
        if (min_interval < 1 || max_interval < min_interval) begin
            `uvm_fatal("SEQ_CSR_CFG",
                       $sformatf("%0s control interval is invalid: min=%0d max=%0d; require min>=1 and max>=min",
                                 control_name, min_interval, max_interval))
        end
    endfunction:check_control_interval_config

    // 抽象职责：公开第三章构建期配置快照，不允许调用者修改参数真源。
    static function memblock_vector_gen_cfg_t get_vector_gen_cfg();
        check_initialized("get_vector_gen_cfg");
        return vector_gen_cfg;
    endfunction

    static function bit vector_generation_enabled();
        return vector_gen_cfg.op_class_vec_load_wt != 0 || vector_gen_cfg.op_class_vec_store_wt != 0;
    endfunction

    // 抽象职责：在建表前拒绝非法公共配置；具体形式/VTYPE 无解由合法候选池报告。
    static function void check_vector_gen_cfg();
        if (!vector_generation_enabled()) return;
        if (MEMBLOCK_DUT_VLEN != 128 || MEMBLOCK_DUT_MAX_UOP_SIZE < 8)
            `uvm_fatal("VEC_CFG", "vector static builder requires current V2 128-bit/8-uop profile")
        if (vector_gen_cfg.vec_vtype_illegal_0_wt != 100)
            `uvm_fatal("VEC_CFG", "normal vector generation requires VTYPE_ILLEGAL_0_WT=100")
        if (vector_gen_cfg.vec_addr_guard_bytes < 1 ||
            2 * longint'(vector_gen_cfg.vec_addr_guard_bytes) + 16 > main_vaddr_range)
            `uvm_fatal("VEC_CFG", "MAIN window cannot contain vector SAFE interval and guard")
        if (vector_gen_cfg.vec_index_aligned_wt > 1 || vector_gen_cfg.vec_uop_send_pri_en > 1)
            `uvm_fatal("VEC_CFG", "INDEX_ALIGNED_WT and UOP_SEND_PRI_EN must be 0 or 1")
        if (vector_gen_cfg.vec_form_fof_wt > 100)
            `uvm_fatal("VEC_CFG", "FOF form weight must be in [0,100]")
        if (longint'(vector_gen_cfg.vec_base_aligned_wt)+vector_gen_cfg.vec_base_unaligned_wt == 0)
            `uvm_fatal("VEC_CFG", "vector base alignment weights are all zero")
        if (vector_gen_cfg.vec_form_whole_register_wt != 0 &&
            longint'(vector_gen_cfg.vec_whole_nf_1reg_wt)+vector_gen_cfg.vec_whole_nf_2reg_wt+
            vector_gen_cfg.vec_whole_nf_4reg_wt+vector_gen_cfg.vec_whole_nf_8reg_wt == 0)
            `uvm_fatal("VEC_CFG", "whole-register NF weights are all zero")
        if (vector_gen_cfg.vec_form_normal_wt != 0 ||
            (vector_gen_cfg.op_class_vec_load_wt != 0 && vector_gen_cfg.vec_form_fof_wt != 0)) begin
            if (longint'(vector_gen_cfg.vec_vm_unmasked_wt)+vector_gen_cfg.vec_vm_masked_wt == 0)
                `uvm_fatal("VEC_CFG", "vector VM weights are all zero")
            if (vector_gen_cfg.vec_vm_masked_wt != 0 &&
                longint'(vector_gen_cfg.vec_mask_all_on_wt)+vector_gen_cfg.vec_mask_all_off_wt+
                vector_gen_cfg.vec_mask_dense_wt+vector_gen_cfg.vec_mask_sparse_wt+vector_gen_cfg.vec_mask_random_wt == 0)
                `uvm_fatal("VEC_CFG", "vector mask pattern weights are all zero")
            if (vector_gen_cfg.op_class_vec_load_wt != 0 &&
                (longint'(vector_gen_cfg.vec_vma_undisturbed_wt)+vector_gen_cfg.vec_vma_agnostic_wt == 0 ||
                 longint'(vector_gen_cfg.vec_vta_undisturbed_wt)+vector_gen_cfg.vec_vta_agnostic_wt == 0))
                `uvm_fatal("VEC_CFG", "vector load VMA/VTA weights are all zero")
        end
        if (vector_gen_cfg.vec_form_normal_wt != 0 && vector_gen_cfg.vec_mode_strided_wt != 0) begin
            if (longint'(vector_gen_cfg.vec_stride_zero_wt)+vector_gen_cfg.vec_stride_pos_wt+
                vector_gen_cfg.vec_stride_neg_wt == 0)
                `uvm_fatal("VEC_CFG", "stride zero/positive/negative weights are all zero")
            // 零步长直接返回，不消费非零步长的对齐候选；混合配置仍须校验非零分支。
            if (longint'(vector_gen_cfg.vec_stride_pos_wt)+vector_gen_cfg.vec_stride_neg_wt != 0 &&
                longint'(vector_gen_cfg.vec_stride_aligned_wt)+vector_gen_cfg.vec_stride_unaligned_wt == 0)
                `uvm_fatal("VEC_CFG", "nonzero stride alignment weights are all zero")
        end
        if (addr_reuse_en_1_wt != 0 &&
            ((vector_gen_cfg.op_class_vec_load_wt != 0 &&
              longint'(addr_reuse_load_after_load_wt)+addr_reuse_load_after_store_wt == 0) ||
             (vector_gen_cfg.op_class_vec_store_wt != 0 &&
              longint'(addr_reuse_store_after_load_wt)+addr_reuse_store_after_store_wt == 0)))
            `uvm_fatal("VEC_CFG", "enabled vector direction has no positive address relation weight")
        if (vector_gen_cfg.vec_stride_min_eew_mult < 1 ||
            vector_gen_cfg.vec_stride_max_eew_mult < vector_gen_cfg.vec_stride_min_eew_mult ||
            vector_gen_cfg.vec_stride_max_eew_mult > 32'h7fffffff)
            `uvm_fatal("VEC_CFG", "invalid vector stride multiplier interval")
    endfunction
    // 抽象职责：检查 CAS 激励配置能否建立无物理别名的虚拟地址保护，不修改运行期状态。
    static function void check_amo_cas_prefill_config();
        if (amo_cas_prefill_en_1_wt > 100)
            `uvm_fatal("SEQ_CSR_CFG", "MEMBLOCK_AMO_CAS_PREFILL_EN_1_WT must be within [0:100]")
        if ((64'(amo_cas_prefill_dist_wt[0]) + 64'(amo_cas_prefill_dist_wt[1]) +
             64'(amo_cas_prefill_dist_wt[2])) == 0)
            `uvm_fatal("SEQ_CSR_CFG", "CAS prefill distance weights must not all be zero")
        if (amo_cas_prefill_en_1_wt != 0 &&
            (l2tlb_ppn_reuse_en || l2tlb_ppn_region_id >= 0))
            `uvm_fatal("SEQ_CSR_CFG", "CAS prefill does not support PPN reuse or directed routed-PPN alias scenarios")
    endfunction:check_amo_cas_prefill_config

    static function void validate_and_clamp();
        bit [63:0] main_vaddr_upper;

        check_compile_param_consistency();
        check_amo_cas_prefill_config();
        // 公共片段占用三个主表位置，提前拒绝会重新预约这些位置的模式。
        if (common_segment_gap != 0 &&
            (common_segment_gap < 2 || common_segment_gap > 320 || common_segment_gap >= main_trans_num ||
             use_manual_main_table || control_worker_topology_mode != 0 || boundary_profile_gen_en ||
             op_class_amo_wt != 0 || main_vaddr_range < 8 || main_vaddr_base[2:0] != 0))
            `uvm_fatal("COMMON_SEGMENT", "requires random table, aligned 8B, no AMO/boundary/control and gap 2..min(320,N-1)")
        if (common_pressure_delay > 1000)
            `uvm_fatal("COMMON_PRESSURE", "extra delay exceeds 1000 cycles")
        if (common_page_permute_en &&
            (!main_mem_ranges_en || paddr_range < 32768 || (paddr_range & (paddr_range-1)) != 0 ||
             paddr_base[11:0] != 0 || l2tlb_ppn_reuse_en))
            `uvm_fatal("COMMON_PAGE", "requires aligned strict power-of-two pool >=8 pages and disabled PPN alias generation")
        check_control_worker_topology_mode();
        check_control_interval_config("CSR",
                                      csr_control_enable,
                                      csr_control_min_interval,
                                      csr_control_max_interval);
        check_control_interval_config("SFence",
                                      sfence_control_enable,
                                      sfence_control_min_interval,
                                      sfence_control_max_interval);
        fatal_if_zero("main_trans_num", main_trans_num);
        fatal_if_zero("main_vaddr_range", main_vaddr_range);
        fatal_if_zero("paddr_range", paddr_range);
        fatal_if_zero("l2tlb_max_outstanding", l2tlb_max_outstanding);
        apply_runtime_resource_limits();

        if (amo_issue_order_mode > 2 || amo_std_shuffle_en > 1 ||
            amo_misalign_permille > 1000 || amo_lr_sc_pair_en_1_wt > 100 ||
            amo_lr_sc_same_addr_1_wt > 100 || amo_lr_sc_dist_fixed_value > 100) begin
            `uvm_fatal("SEQ_CSR_CFG",
                       "AMO order/shuffle/misalignment/LR-SC parameters are outside their legal ranges")
        end
        if ((amo_lr_sc_dist_fixed_wt + amo_lr_sc_dist_0_wt +
             amo_lr_sc_dist_1_5_wt + amo_lr_sc_dist_6_10_wt +
             amo_lr_sc_dist_11_100_wt) == 0) begin
            `uvm_fatal("SEQ_CSR_CFG", "AMO LR/SC distance weights must not all be zero")
        end
        if (op_class_amo_wt != 0 &&
            (sta_pip_num_limit == 0 || std_pip_num_limit == 0)) begin
            `uvm_fatal("SEQ_CSR_CFG", "AMO requires at least STA pipe0 and STD pipe0")
        end
        main_vaddr_upper = main_vaddr_base + main_vaddr_range - 1;
        if (main_vaddr_upper < main_vaddr_base) begin
            `uvm_fatal("SEQ_CSR_CFG", "main_vaddr_base + main_vaddr_range - 1 overflows")
        end
        if (main_vaddr_base[63:38] != '0 || main_vaddr_upper[63:38] != '0) begin
            `uvm_fatal("SEQ_CSR_CFG",
                       $sformatf("main vaddr window must stay in Sv39 positive-canonical space: base=0x%0h upper=0x%0h",
                                 main_vaddr_base,
                                 main_vaddr_upper))
        end

        if ((paddr_base + paddr_range) < paddr_base) begin
            `uvm_fatal("SEQ_CSR_CFG", "paddr_base + paddr_range overflows")
        end

        clamp_int("send_pri_default", send_pri_default, 0, 100);
        clamp_int("send_pri_std_default", send_pri_std_default, 0, 100);
        clamp_int("global_send_pri_en_wt", global_send_pri_en_wt, 0, 100);
        fatal_if_all_zero2("addr_reuse_en weights", addr_reuse_en_1_wt, addr_reuse_en_0_wt);
        fatal_if_all_zero4("addr_reuse kind weights",
                           addr_reuse_load_after_store_wt,
                           addr_reuse_load_after_load_wt,
                           addr_reuse_store_after_load_wt,
                           addr_reuse_store_after_store_wt);
        fatal_if_all_zero2("addr_reuse_keep_ref_size_en weights",
                           addr_reuse_keep_ref_size_en_1_wt,
                           addr_reuse_keep_ref_size_en_0_wt);
        if (addr_ref_window_fixed > 0) begin
            clamp_int("addr_ref_window_fixed", addr_ref_window_fixed, 1, get_addr_ref_window_max());
        end else begin
            fatal_if_all_zero3("addr_ref_window weights",
                               addr_ref_window_small_weight,
                               addr_ref_window_medium_weight,
                               addr_ref_window_large_weight);
        end
        clamp_int("rob_start_fixed_value", rob_start_fixed_value, 0, MEMBLOCK_ROB_SIZE - 1);
        if (!rob_start_fixed_en) begin
            fatal_if_all_zero3("rob_start weights", rob_start_zero_wt, rob_start_mid_wt, rob_start_near_wrap_wt);
        end
        clamp_int("mdp_load_wait_wt", mdp_load_wait_wt, 0, 100);
        clamp_int("mdp_storeset_hit_wt", mdp_storeset_hit_wt, 0, 100);
        clamp_int("load_wait_strict_wt", load_wait_strict_wt, 0, 100);
        clamp_int("rvc_wt", rvc_wt, 0, 100);

        if (dispatch_issue_seq_en && dispatch_ready_timeout == 0) begin
            `uvm_warning("SEQ_CSR_CFG", "dispatch_ready_timeout=0 while dispatch issue sequence is enabled, clamp to 1")
            dispatch_ready_timeout = 1;
        end
        if (redirect_seq_en && redirect_drive_timeout == 0) begin
            `uvm_warning("SEQ_CSR_CFG", "redirect_drive_timeout=0 while redirect sequence is enabled, clamp to 1")
            redirect_drive_timeout = 1;
        end
        if (redirect_freeze_timeout == 0) begin
            `uvm_warning("SEQ_CSR_CFG", "redirect_freeze_timeout=0, clamp to 1")
            redirect_freeze_timeout = 1;
        end
        if (MEMBLOCK_DUT_LSQ_ENQ_HAS_ACCEPT_RESP &&
            lsqenq_seq_en && lsqenq_ready_timeout == 0) begin
            `uvm_warning("SEQ_CSR_CFG", "lsqenq_ready_timeout=0 while lsqenq sequence is enabled, clamp to 1")
            lsqenq_ready_timeout = 1;
        end
        if (flushsb_seq_en && flushsb_request_cycle != 0 && !lsqcommit_seq_en) begin
            `uvm_info("SEQ_CSR_CFG",
                      "MEMBLOCK_FLUSHSB_REQUEST_CYCLE is configured but MEMBLOCK_LSQCOMMIT_SEQ_EN=0; periodic flushSb producer will stay idle",
                      UVM_LOW)
        end
        if (replay_wait_ptw_en && replay_wait_ptw_timeout == 0) begin
            `uvm_warning("SEQ_CSR_CFG", "replay_wait_ptw_timeout=0 while replay wait PTW is enabled, clamp to 1")
            replay_wait_ptw_timeout = 1;
        end
        fatal_if_all_zero4("DCache L2 response delay weights",
                           l2_rsp_delay_zero_wt,
                           l2_rsp_delay_small_wt,
                           l2_rsp_delay_medium_wt,
                           l2_rsp_delay_large_wt);
        fatal_if_all_zero4("Uncache response delay weights",
                           uncache_rsp_delay_zero_wt,
                           uncache_rsp_delay_small_wt,
                           uncache_rsp_delay_medium_wt,
                           uncache_rsp_delay_large_wt);
        if (l2_grantdata_denied_wt > 100 || l2_grantdata_corrupt_wt > 100 ||
            l2_cbo_ack_denied_wt > 100 || l2_cbo_ack_corrupt_wt > 100 ||
            uncache_denied_wt > 100 || uncache_corrupt_wt > 100) begin
            `uvm_fatal("SEQ_CSR_CFG",
                       $sformatf("D response error weights must be within [0:100]: grantData=%0d/%0d cboAck=%0d/%0d uncache=%0d/%0d",
                                 l2_grantdata_denied_wt,
                                 l2_grantdata_corrupt_wt,
                                 l2_cbo_ack_denied_wt,
                                 l2_cbo_ack_corrupt_wt,
                                 uncache_denied_wt,
                                 uncache_corrupt_wt))
        end
        if (l2_hint_valid_wt > 100) begin
            `uvm_fatal("SEQ_CSR_CFG",
                       $sformatf("MEMBLOCK_L2_HINT_VALID_WT=%0d must be within [0:100]", l2_hint_valid_wt))
        end
        if (l2_probe_pre_start_wt > 10000 || l2_probe_to_b_wt > 10000) begin
            `uvm_fatal("SEQ_CSR_CFG",
                       $sformatf("L2 Probe 10000-scale weights exceed range: pre_start=%0d toB=%0d",
                                 l2_probe_pre_start_wt,
                                 l2_probe_to_b_wt))
        end
        fatal_if_all_zero3("L2 Probe batch count weights",
                           l2_probe_count_one_wt,
                           l2_probe_count_mid_wt,
                           l2_probe_count_large_wt);
        if (l2tlb_resp_mid_latency <= 1) begin
            `uvm_fatal("SEQ_CSR_CFG", "MEMBLOCK_L2TLB_RESP_MID_LATENCY must be greater than 1")
        end
        if (l2tlb_resp_long_latency <= l2tlb_resp_mid_latency) begin
            `uvm_fatal("SEQ_CSR_CFG", "MEMBLOCK_L2TLB_RESP_LONG_LATENCY must exceed MID_LATENCY")
        end
        fatal_if_all_zero3("L2TLB response latency weights",
                           l2tlb_resp_1c_wt,
                           l2tlb_resp_mid_wt,
                           l2tlb_resp_long_wt);
        if (l2tlb_seq_en && l2tlb_idle_stop_cycle == 0) begin
            `uvm_warning("SEQ_CSR_CFG", "l2tlb_idle_stop_cycle=0 while L2TLB sequence is enabled, clamp to 1")
            l2tlb_idle_stop_cycle = 1;
        end
        fatal_if_zero("pc_stride", pc_stride);
        fatal_if_zero("pdest_range", pdest_range);
        clamp_int("ftq_idx_base",
                  ftq_idx_base,
                  0,
                  int'((64'd1 << MEMBLOCK_FTQ_PTR_VALUE_W) - 1));
        clamp_int("pdest_base", pdest_base, 0, 255);
        clamp_int("pdest_range", pdest_range, 1, 256);

        if (send_pri_mode_en) begin
            fatal_if_all_zero3("send_pri weights", send_pri_low_wt, send_pri_mid_wt, send_pri_high_wt);
            fatal_if_all_zero3("send_pri_std weights", send_pri_std_low_wt, send_pri_std_mid_wt, send_pri_std_high_wt);
        end
        fatal_if_all_zero3("delay weights", delay_0_wt, delay_1_20_wt, delay_21_50_wt);
        if (!vector_generation_enabled()) begin
        fatal_if_all_zero6("op_class weights",
                           op_class_int_load_wt,
                           op_class_fp_load_wt,
                           op_class_store_wt,
                           op_class_prefetch_wt,
                           op_class_amo_wt,
                           op_class_cbo_wt);
        end
        check_virtualization_weight_cfg();
        if (!boundary_profile_gen_en) begin
            if (op_class_prefetch_wt != 0 &&
                (prefetch_fuop_i_wt + prefetch_fuop_r_wt + prefetch_fuop_w_wt) == 0) begin
                `uvm_fatal("SEQ_CSR_CFG", "prefetch fuOpType weights must not be all zero when PREFETCH op_class weight is non-zero")
            end
            if (op_class_cbo_wt != 0 &&
                (cbo_fuop_zero_wt + cbo_fuop_clean_wt + cbo_fuop_flush_wt + cbo_fuop_inval_wt) == 0) begin
                `uvm_fatal("SEQ_CSR_CFG", "CBO fuOpType weights must not be all zero when CBO op_class weight is non-zero")
            end
            if (op_class_amo_wt != 0 &&
                (amo_fuop_lr_w_wt + amo_fuop_sc_w_wt + amo_fuop_amoswap_w_wt + amo_fuop_amoadd_w_wt +
                 amo_fuop_amoxor_w_wt + amo_fuop_amoand_w_wt + amo_fuop_amoor_w_wt +
                 amo_fuop_amomin_w_wt + amo_fuop_amomax_w_wt + amo_fuop_amominu_w_wt +
                 amo_fuop_amomaxu_w_wt + amo_fuop_lr_d_wt + amo_fuop_sc_d_wt +
                 amo_fuop_amoswap_d_wt + amo_fuop_amoadd_d_wt + amo_fuop_amoxor_d_wt +
                 amo_fuop_amoand_d_wt + amo_fuop_amoor_d_wt + amo_fuop_amomin_d_wt +
                 amo_fuop_amomax_d_wt + amo_fuop_amominu_d_wt + amo_fuop_amomaxu_d_wt +
                 amo_fuop_amocas_w_wt + amo_fuop_amocas_d_wt + amo_fuop_amocas_q_wt) == 0) begin
                `uvm_fatal("SEQ_CSR_CFG", "AMO fuOpType weights must not be all zero when AMO op_class weight is non-zero")
            end
        end
        if (boundary_profile_gen_en) begin
            fatal_if_all_zero6("boundary_profile weights",
                               boundary_aligned_wt,
                               boundary_misalign_within_8b_wt,
                               boundary_cross_8b_within_16b_wt,
                               boundary_cross_16b_same_line_wt,
                               boundary_cross_cacheline_same_4k_wt,
                               boundary_cross_4k_wt);
        end

        check_vector_gen_cfg();
        check_csr_sequence_cfg();
        check_l2tlb_payload_weight_cfg();
        check_l2tlb_ppn_reuse_cfg();
    endfunction:validate_and_clamp

    // 中文注释：校验 CSR sequence 的冻结 plus 快照。所有检查只诊断配置，不选择
    // candidate、不改写权重；使能组必须存在至少一个合法候选，关闭组的 change
    // 权重可以保持为 0，避免默认配置无意启动动态 CSR 行为。
    static function void check_csr_sequence_cfg();
        memblock_csr_sequence_cfg_t cfg;
        cfg = csr_sequence_cfg;
        check_csr_weight_pair("INIT_SPVP", cfg.init_spvp_0_wt, cfg.init_spvp_1_wt, 1'b1);
        check_csr_weight_pair("CHANGE_SPVP", cfg.change_spvp_0_wt, cfg.change_spvp_1_wt, cfg.change_spvp_enable);
        check_csr_weight_pair("INIT_MXR", cfg.init_mxr_0_wt, cfg.init_mxr_1_wt, 1'b1);
        check_csr_weight_pair("INIT_SUM", cfg.init_sum_0_wt, cfg.init_sum_1_wt, 1'b1);
        check_csr_weight_pair("INIT_VMXR", cfg.init_vmxr_0_wt, cfg.init_vmxr_1_wt, 1'b1);
        check_csr_weight_pair("INIT_VSUM", cfg.init_vsum_0_wt, cfg.init_vsum_1_wt, 1'b1);
        check_csr_weight_pair("INIT_PRIV_VIRT", cfg.init_priv_virt_0_wt, cfg.init_priv_virt_1_wt, 1'b1);
        check_csr_weight_triple("INIT_PRIV_IMODE", cfg.init_priv_imode_u_wt,
                                cfg.init_priv_imode_s_wt, cfg.init_priv_imode_m_wt, 1'b1);
        check_csr_weight_triple("INIT_PRIV_DMODE", cfg.init_priv_dmode_u_wt,
                                cfg.init_priv_dmode_s_wt, cfg.init_priv_dmode_m_wt, 1'b1);
        check_csr_weight_triple("INIT_SATP_MODE", cfg.init_satp_bare_wt,
                                cfg.init_satp_sv39_wt, cfg.init_satp_sv48_wt, 1'b1);
        check_csr_weight_triple("INIT_VSATP_MODE", cfg.init_vsatp_bare_wt,
                                cfg.init_vsatp_sv39_wt, cfg.init_vsatp_sv48_wt, 1'b1);
        check_csr_weight_triple("INIT_HGATP_MODE", cfg.init_hgatp_bare_wt,
                                cfg.init_hgatp_sv39x4_wt, cfg.init_hgatp_sv48x4_wt, 1'b1);

        check_csr_weight_pair("INIT_L1D_PF", cfg.enable_l1d_pf_0_wt, cfg.enable_l1d_pf_1_wt, 1'b1);
        check_csr_weight_pair("INIT_L1D_PF_AGT", cfg.enable_l1d_pf_agt_0_wt, cfg.enable_l1d_pf_agt_1_wt, 1'b1);
        check_csr_weight_pair("INIT_L1D_PF_PHT", cfg.enable_l1d_pf_pht_0_wt, cfg.enable_l1d_pf_pht_1_wt, 1'b1);
        check_csr_weight_pair("INIT_L1D_PF_STRIDE", cfg.enable_l1d_pf_stride_0_wt, cfg.enable_l1d_pf_stride_1_wt, 1'b1);
        check_csr_weight_pair("INIT_L2_PF_MASTER", cfg.enable_l2_pf_master_0_wt, cfg.enable_l2_pf_master_1_wt, 1'b1);
        check_csr_weight_pair("INIT_L2_PF_RECV", cfg.enable_l2_pf_recv_0_wt, cfg.enable_l2_pf_recv_1_wt, 1'b1);
        check_csr_weight_pair("INIT_L2_PF_PBOP", cfg.enable_l2_pf_pbop_0_wt, cfg.enable_l2_pf_pbop_1_wt, 1'b1);
        check_csr_weight_pair("INIT_L2_PF_VBOP", cfg.enable_l2_pf_vbop_0_wt, cfg.enable_l2_pf_vbop_1_wt, 1'b1);
        check_csr_weight_pair("INIT_LDLD", cfg.enable_ldld_vio_0_wt, cfg.enable_ldld_vio_1_wt, 1'b1);
        check_csr_weight_pair("INIT_CACHE_ERROR", cfg.enable_cache_error_0_wt, cfg.enable_cache_error_1_wt, 1'b1);
        check_csr_weight_pair("INIT_UNCACHE", cfg.enable_uncache_outstanding_0_wt, cfg.enable_uncache_outstanding_1_wt, 1'b1);
        check_csr_weight_pair("INIT_MISALIGN_LD", cfg.enable_misalign_ld_0_wt, cfg.enable_misalign_ld_1_wt, 1'b1);
        check_csr_weight_pair("INIT_MISALIGN_ST", cfg.enable_misalign_st_0_wt, cfg.enable_misalign_st_1_wt, 1'b1);

        check_csr_id_range("INIT_SATP_ASID", cfg.init_satp_asid_min, cfg.init_satp_asid_max, 16'hffff);
        check_csr_id_range("INIT_VSATP_ASID", cfg.init_vsatp_asid_min, cfg.init_vsatp_asid_max, 16'hffff);
        check_csr_id_range("INIT_HGATP_VMID", cfg.init_hgatp_vmid_min, cfg.init_hgatp_vmid_max, 14'h3fff);
        if (cfg.change_satp_enable) begin
            check_csr_weight_triple("CHANGE_SATP_MODE", cfg.change_satp_bare_wt,
                                    cfg.change_satp_sv39_wt, cfg.change_satp_sv48_wt, 1'b1);
            check_csr_id_range("CHANGE_SATP_ASID", cfg.change_satp_asid_min, cfg.change_satp_asid_max, 16'hffff);
        end
        if (cfg.change_vsatp_enable) begin
            check_csr_weight_triple("CHANGE_VSATP_MODE", cfg.change_vsatp_bare_wt,
                                    cfg.change_vsatp_sv39_wt, cfg.change_vsatp_sv48_wt, 1'b1);
            check_csr_id_range("CHANGE_VSATP_ASID", cfg.change_vsatp_asid_min, cfg.change_vsatp_asid_max, 16'hffff);
        end
        if (cfg.change_hgatp_enable) begin
            check_csr_weight_triple("CHANGE_HGATP_MODE", cfg.change_hgatp_bare_wt,
                                    cfg.change_hgatp_sv39x4_wt, cfg.change_hgatp_sv48x4_wt, 1'b1);
            check_csr_id_range("CHANGE_HGATP_VMID", cfg.change_hgatp_vmid_min, cfg.change_hgatp_vmid_max, 14'h3fff);
        end
        if (cfg.change_permission_enable) begin
            check_csr_weight_pair("CHANGE_MXR", cfg.change_mxr_0_wt, cfg.change_mxr_1_wt, 1'b1);
            check_csr_weight_pair("CHANGE_SUM", cfg.change_sum_0_wt, cfg.change_sum_1_wt, 1'b1);
            check_csr_weight_pair("CHANGE_VMXR", cfg.change_vmxr_0_wt, cfg.change_vmxr_1_wt, 1'b1);
            check_csr_weight_pair("CHANGE_VSUM", cfg.change_vsum_0_wt, cfg.change_vsum_1_wt, 1'b1);
        end
        if (cfg.change_priv_context_enable) begin
            check_csr_weight_pair("CHANGE_PRIV_VIRT", cfg.change_priv_virt_0_wt,
                                  cfg.change_priv_virt_1_wt, 1'b1);
            check_csr_weight_triple("CHANGE_PRIV_IMODE", cfg.change_priv_imode_u_wt,
                                    cfg.change_priv_imode_s_wt, cfg.change_priv_imode_m_wt, 1'b1);
            check_csr_weight_triple("CHANGE_PRIV_DMODE", cfg.change_priv_dmode_u_wt,
                                    cfg.change_priv_dmode_s_wt, cfg.change_priv_dmode_m_wt, 1'b1);
        end
        if (cfg.pmp_pma_exception_enable) begin
            check_csr_weight_pair("PMP_EXCEPTION_R", cfg.pmp_exception_r_0_wt,
                                  cfg.pmp_exception_r_1_wt, 1'b1);
            check_csr_weight_pair("PMP_EXCEPTION_W", cfg.pmp_exception_w_0_wt,
                                  cfg.pmp_exception_w_1_wt, 1'b1);
            check_csr_weight_pair("PMP_EXCEPTION_X", cfg.pmp_exception_x_0_wt,
                                  cfg.pmp_exception_x_1_wt, 1'b1);
            check_csr_weight_pair("PMA_EXCEPTION_C", cfg.pma_exception_c_0_wt,
                                  cfg.pma_exception_c_1_wt, 1'b1);
            check_csr_weight_pair("PMA_EXCEPTION_ATOMIC", cfg.pma_exception_atomic_0_wt,
                                  cfg.pma_exception_atomic_1_wt, 1'b1);
            if (cfg.pmp_exception_w_1_wt > 0 && cfg.pmp_exception_w_0_wt == 0 &&
                cfg.pmp_exception_r_1_wt == 0)
                `uvm_fatal("SEQ_CSR_CFG", "PMP W=1 has no legal R=1 candidate")
        end
    endfunction:check_csr_sequence_cfg

    static function void check_csr_weight_non_negative(string name, int value);
        if (value < 0)
            `uvm_fatal("SEQ_CSR_CFG", $sformatf("%0s weight must not be negative: %0d", name, value))
    endfunction:check_csr_weight_non_negative

    static function void check_csr_weight_pair(string name, int w0, int w1, bit require_nonzero);
        check_csr_weight_non_negative({name, "_0"}, w0);
        check_csr_weight_non_negative({name, "_1"}, w1);
        if (require_nonzero && w0 == 0 && w1 == 0)
            `uvm_fatal("SEQ_CSR_CFG", $sformatf("%0s weights must not be all zero", name))
    endfunction:check_csr_weight_pair

    static function void check_csr_weight_triple(string name, int w0, int w1, int w2,
                                                  bit require_nonzero);
        check_csr_weight_non_negative({name, "_0"}, w0);
        check_csr_weight_non_negative({name, "_1"}, w1);
        check_csr_weight_non_negative({name, "_2"}, w2);
        if (require_nonzero && w0 == 0 && w1 == 0 && w2 == 0)
            `uvm_fatal("SEQ_CSR_CFG", $sformatf("%0s weights must not be all zero", name))
    endfunction:check_csr_weight_triple

    static function void check_csr_id_range(string name, int min_value, int max_value,
                                             int unsigned max_allowed);
        if (min_value < 0 || max_value < 0 || min_value > max_value ||
            max_value > int'(max_allowed)) begin
            `uvm_fatal("SEQ_CSR_CFG",
                       $sformatf("%0s range is invalid: min=%0d max=%0d allowed=0..%0d",
                                 name, min_value, max_value, max_allowed))
        end
    endfunction:check_csr_id_range

    // 中文注释：只检查编译期结构常量的可编码关系，不修改任何runtime参数。
    static function void check_compile_param_consistency();
        int unsigned fu_bits[$];

        if (MEMBLOCK_ROB_VALUE_W == 0 || MEMBLOCK_LQ_VALUE_W == 0 || MEMBLOCK_SQ_VALUE_W == 0 ||
            MEMBLOCK_INTERNAL_FUTYPE_W == 0 || MEMBLOCK_DUT_FUTYPE_W == 0 ||
            MEMBLOCK_FTQ_PTR_VALUE_W == 0 || MEMBLOCK_FTQ_OFFSET_W == 0 ||
            MEMBLOCK_DUT_LSQ_ENQ_SLOT_NUM == 0 || MEMBLOCK_DUT_LSQ_LD_ENQ_WIDTH == 0 ||
            MEMBLOCK_DUT_LSQ_ST_ENQ_WIDTH == 0 || MEMBLOCK_DUT_LOAD_PIPE_NUM == 0 ||
            MEMBLOCK_DUT_STA_PIPE_NUM == 0 || MEMBLOCK_DUT_STD_PIPE_NUM == 0 ||
            MEMBLOCK_DUT_MMIO_LOAD_PORT_NUM == 0 || MEMBLOCK_DUT_MAX_UOP_SIZE == 0 ||
            MEMBLOCK_DUT_UOP_IDX_W == 0 || MEMBLOCK_DUT_VLEN == 0 ||
            MEMBLOCK_DUT_MAX_LS_ELEM == 0 || MEMBLOCK_DUT_NUM_LS_ELEM_W == 0 ||
            MEMBLOCK_DUT_ENSBUFFER_WIDTH == 0 || MEMBLOCK_SQ_DEQ_COUNT_W == 0 ||
            MEMBLOCK_LQ_CANCEL_COUNT_W == 0 || MEMBLOCK_SQ_CANCEL_COUNT_W == 0 ||
            MEMBLOCK_DUT_L2TLB_DFILTER_SIZE == 0 ||
            MEMBLOCK_DUT_L2TLB_FLUSH_HOLD_CYCLES == 0) begin
            `uvm_fatal("SEQ_COMPILE_CFG", "compile-time width/count values must be non-zero")
        end
        if (MEMBLOCK_DUT_LSQ_LD_ENQ_WIDTH > MEMBLOCK_DUT_LSQ_ENQ_SLOT_NUM ||
            MEMBLOCK_DUT_LSQ_ST_ENQ_WIDTH > MEMBLOCK_DUT_LSQ_ENQ_SLOT_NUM) begin
            `uvm_fatal("SEQ_COMPILE_CFG", "LSQ load/store enqueue width exceeds total slot count")
        end
        if (MEMBLOCK_DUT_LSQ_ENQ_SLOT_NUM != 6 ||
            MEMBLOCK_DUT_LSQ_LD_ENQ_WIDTH != 6 ||
            MEMBLOCK_DUT_LSQ_ST_ENQ_WIDTH != 4) begin
            `uvm_fatal("SEQ_COMPILE_CFG",
                       $sformatf("current V2 LSQ field expansion requires slot/load/store tuple 6/6/4, got %0d/%0d/%0d",
                                 MEMBLOCK_DUT_LSQ_ENQ_SLOT_NUM,
                                 MEMBLOCK_DUT_LSQ_LD_ENQ_WIDTH,
                                 MEMBLOCK_DUT_LSQ_ST_ENQ_WIDTH))
        end
        if (MEMBLOCK_DUT_UOP_IDX_W != $clog2(MEMBLOCK_DUT_MAX_UOP_SIZE + 1)) begin
            `uvm_fatal("SEQ_COMPILE_CFG", "UOP_IDX_W is not derived from MAX_UOP_SIZE")
        end
        if (MEMBLOCK_SQ_DEQ_COUNT_W != $clog2(MEMBLOCK_DUT_ENSBUFFER_WIDTH + 1) ||
            MEMBLOCK_LQ_CANCEL_COUNT_W != $clog2(MEMBLOCK_LQ_SIZE + 1) ||
            MEMBLOCK_SQ_CANCEL_COUNT_W != $clog2(MEMBLOCK_SQ_SIZE + 1)) begin
            `uvm_fatal("SEQ_COMPILE_CFG", "SQ deq/cancel widths are not derived from their compile-time owners")
        end
        if (MEMBLOCK_DUT_REDIRECT_TO_LSQ_LATENCY == 0 ||
            MEMBLOCK_DUT_CANCEL_OUTPUT_LATENCY == 0 ||
            MEMBLOCK_TB_CANCEL_MONITOR_SAMPLE_OFFSET != 1 ||
            MEMBLOCK_CANCEL_SNAPSHOT_OBSERVE_LATENCY !=
                MEMBLOCK_DUT_CANCEL_OUTPUT_LATENCY +
                MEMBLOCK_TB_CANCEL_MONITOR_SAMPLE_OFFSET ||
            MEMBLOCK_CANCEL_RECORD_MAX_DEPTH !=
                MEMBLOCK_CANCEL_SNAPSHOT_OBSERVE_LATENCY + 2 ||
            MEMBLOCK_CANCEL_SNAPSHOT_QUEUE_MAX_DEPTH !=
                2 * MEMBLOCK_CANCEL_SNAPSHOT_OBSERVE_LATENCY + 8) begin
            `uvm_fatal("SEQ_COMPILE_CFG", "cancel observe latency is not derived from DUT update and monitor offset")
        end
        if ((MEMBLOCK_DUT_VLEN % 8) != 0 ||
            MEMBLOCK_DUT_MAX_LS_ELEM != (MEMBLOCK_DUT_VLEN / 8) ||
            MEMBLOCK_DUT_NUM_LS_ELEM_W != ($clog2(MEMBLOCK_DUT_MAX_LS_ELEM) + 1)) begin
            `uvm_fatal("SEQ_COMPILE_CFG", "numLsElem constants are not derived from VLEN")
        end
        if (MEMBLOCK_DUT_FUTYPE_W > MEMBLOCK_INTERNAL_FUTYPE_W) begin
            `uvm_fatal("SEQ_COMPILE_CFG",
                       $sformatf("DUT FuType width=%0d exceeds internal width=%0d",
                                 MEMBLOCK_DUT_FUTYPE_W,
                                 MEMBLOCK_INTERNAL_FUTYPE_W))
        end
        if (MEMBLOCK_DUT_STA_PORT_BASE != MEMBLOCK_DUT_LOAD_PORT_BASE + MEMBLOCK_DUT_LOAD_PIPE_NUM ||
            MEMBLOCK_DUT_STD_PORT_BASE != MEMBLOCK_DUT_STA_PORT_BASE + MEMBLOCK_DUT_STA_PIPE_NUM ||
            MEMBLOCK_DUT_SCALAR_ISSUE_PORT_NUM != MEMBLOCK_DUT_STD_PORT_BASE + MEMBLOCK_DUT_STD_PIPE_NUM ||
            MEMBLOCK_DUT_SCALAR_ISSUE_MASK_W != MEMBLOCK_DUT_SCALAR_ISSUE_PORT_NUM ||
            MEMBLOCK_DUT_LOAD_PORT_BASE >= MEMBLOCK_DUT_SCALAR_ISSUE_PORT_NUM) begin
            `uvm_fatal("SEQ_COMPILE_CFG", "scalar issue PORT_BASE/PORT_NUM/MASK_W constants are inconsistent")
        end
        if (MEMBLOCK_DUT_ISSUE_PORT_STYLE_SPLIT &&
            (MEMBLOCK_DUT_LOAD_PIPE_NUM > 3 ||
             MEMBLOCK_DUT_STA_PIPE_NUM > 2 ||
             MEMBLOCK_DUT_STD_PIPE_NUM > 2)) begin
            `uvm_fatal("SEQ_COMPILE_CFG",
                       $sformatf("split issue physical expansion supports at most LDA/STA/STD=3/2/2, got %0d/%0d/%0d",
                                 MEMBLOCK_DUT_LOAD_PIPE_NUM,
                                 MEMBLOCK_DUT_STA_PIPE_NUM,
                                 MEMBLOCK_DUT_STD_PIPE_NUM))
        end
        for (int unsigned port_idx = MEMBLOCK_DUT_LOAD_PORT_BASE;
             port_idx < MEMBLOCK_DUT_SCALAR_ISSUE_PORT_NUM;
             port_idx++) begin
            int unsigned membership;
            membership = 0;
            if (port_idx >= MEMBLOCK_DUT_LOAD_PORT_BASE && port_idx < MEMBLOCK_DUT_STA_PORT_BASE) membership++;
            if (port_idx >= MEMBLOCK_DUT_STA_PORT_BASE && port_idx < MEMBLOCK_DUT_STD_PORT_BASE) membership++;
            if (port_idx >= MEMBLOCK_DUT_STD_PORT_BASE && port_idx < MEMBLOCK_DUT_SCALAR_ISSUE_PORT_NUM) membership++;
            if (membership != 1) begin
                `uvm_fatal("SEQ_COMPILE_CFG", $sformatf("scalar issue port=%0d has membership=%0d", port_idx, membership))
            end
        end

        fu_bits.push_back(MEMBLOCK_DUT_FUTYPE_LDU_BIT);
        fu_bits.push_back(MEMBLOCK_DUT_FUTYPE_STU_BIT);
        fu_bits.push_back(MEMBLOCK_DUT_FUTYPE_MOU_BIT);
        fu_bits.push_back(MEMBLOCK_DUT_FUTYPE_VLDU_BIT);
        fu_bits.push_back(MEMBLOCK_DUT_FUTYPE_VSTU_BIT);
        fu_bits.push_back(MEMBLOCK_DUT_FUTYPE_VSEGLDU_BIT);
        fu_bits.push_back(MEMBLOCK_DUT_FUTYPE_VSEGSTU_BIT);
        foreach (fu_bits[i]) begin
            if (fu_bits[i] >= MEMBLOCK_INTERNAL_FUTYPE_W) begin
                `uvm_fatal("SEQ_COMPILE_CFG", $sformatf("FUTYPE bit=%0d exceeds internal width=%0d", fu_bits[i], MEMBLOCK_INTERNAL_FUTYPE_W))
            end
            if (fu_bits[i] >= MEMBLOCK_DUT_FUTYPE_W) begin
                `uvm_fatal("SEQ_COMPILE_CFG", $sformatf("FUTYPE bit=%0d exceeds DUT width=%0d", fu_bits[i], MEMBLOCK_DUT_FUTYPE_W))
            end
            for (int unsigned j = 0; j < i; j++) begin
                if (fu_bits[i] == fu_bits[j]) begin
                    `uvm_fatal("SEQ_COMPILE_CFG", $sformatf("duplicate FUTYPE bit=%0d", fu_bits[i]))
                end
            end
        end
    endfunction:check_compile_param_consistency

    // 中文注释：runtime资源参数只控制本次testcase使用量，物理上限统一取编译期DUT常量。
    // 本函数是enqueue/issue资源限制的唯一修改点；interface尺寸和driver物理循环不读取plus。
    static function void apply_runtime_resource_limits();
        longint unsigned enq_weight_sum;

        if (MEMBLOCK_DUT_LSQ_ENQ_SLOT_NUM == 0 ||
            MEMBLOCK_DUT_LOAD_PIPE_NUM == 0 ||
            MEMBLOCK_DUT_STA_PIPE_NUM == 0 ||
            MEMBLOCK_DUT_STD_PIPE_NUM == 0 ||
            MEMBLOCK_DUT_L2TLB_DFILTER_SIZE == 0) begin
            `uvm_fatal("SEQ_CSR_CFG", "compile-time LSQ enqueue/issue resource counts must be non-zero")
        end

        if (amo_sta_pipe_index > 1 || amo_sta_pipe_index >= MEMBLOCK_DUT_STA_PIPE_NUM) begin
            `uvm_fatal("SEQ_CSR_CFG",
                       $sformatf("MEMBLOCK_AMO_STA_PIPE_INDEX=%0d must select STA0 or STA1 within %0d physical STA pipes",
                                 amo_sta_pipe_index, MEMBLOCK_DUT_STA_PIPE_NUM))
        end

        if (amocas_q_paired_std_en > 1 ||
            (amocas_q_paired_std_en != 0 &&
             (MEMBLOCK_DUT_STA_PIPE_NUM != 2 || MEMBLOCK_DUT_STD_PIPE_NUM != 2))) begin
            `uvm_fatal("SEQ_CSR_CFG",
                       $sformatf("MEMBLOCK_AMOCAS_Q_PAIRED_STD_EN=%0d requires 0 or 1; 1 requires 2 STA/STD ports (got %0d/%0d)",
                                 amocas_q_paired_std_en, MEMBLOCK_DUT_STA_PIPE_NUM, MEMBLOCK_DUT_STD_PIPE_NUM))
        end

        if (enq_per_cycle == 0 || enq_per_cycle > MEMBLOCK_DUT_LSQ_ENQ_SLOT_NUM) begin
            `uvm_fatal("SEQ_CSR_CFG",
                       $sformatf("MEMBLOCK_ENQ_PER_CYCLE=%0d must be in [1:%0d]",
                                 enq_per_cycle,
                                 MEMBLOCK_DUT_LSQ_ENQ_SLOT_NUM))
        end
        if (enq_per_cycle_middle_weight < -1) begin
            `uvm_fatal("SEQ_CSR_CFG",
                       $sformatf("MEMBLOCK_ENQ_PER_CYCLE_MIDDLE_WEIGHT=%0d must be -1(AUTO) or non-negative",
                                 enq_per_cycle_middle_weight))
        end
        if (enq_per_cycle_middle_weight == -1) begin
            enq_per_cycle_effective_middle_weight = MEMBLOCK_DUT_LSQ_ENQ_SLOT_NUM - 1;
        end else begin
            enq_per_cycle_effective_middle_weight = enq_per_cycle_middle_weight;
        end
        if (enq_per_cycle_rand_en) begin
            if (MEMBLOCK_DUT_LSQ_ENQ_SLOT_NUM <= 1 &&
                enq_per_cycle_effective_middle_weight != 0) begin
                `uvm_fatal("SEQ_CSR_CFG", "MIDDLE enqueue weight requires at least two physical slots")
            end
            enq_weight_sum = enq_per_cycle_zero_weight;
            enq_weight_sum += enq_per_cycle_effective_middle_weight;
            enq_weight_sum += enq_per_cycle_max_weight;
            if (enq_weight_sum == 0) begin
                `uvm_fatal("SEQ_CSR_CFG", "LSQ enqueue ZERO/MIDDLE/MAX weights must not all be zero")
            end
        end

        clamp_int("load_pip_num_limit", load_pip_num_limit, 1, MEMBLOCK_DUT_LOAD_PIPE_NUM);
        clamp_int("sta_pip_num_limit", sta_pip_num_limit, 1, MEMBLOCK_DUT_STA_PIPE_NUM);
        clamp_int("std_pip_num_limit", std_pip_num_limit, 1, MEMBLOCK_DUT_STD_PIPE_NUM);
        if (l2tlb_max_outstanding > MEMBLOCK_DUT_L2TLB_DFILTER_SIZE) begin
            `uvm_warning("SEQ_CSR_CFG",
                         $sformatf("MEMBLOCK_L2TLB_MAX_OUTSTANDING=%0d exceeds DUT DTLB filter size=%0d, clamp to compile limit",
                                   l2tlb_max_outstanding,
                                   MEMBLOCK_DUT_L2TLB_DFILTER_SIZE))
            l2tlb_max_outstanding = MEMBLOCK_DUT_L2TLB_DFILTER_SIZE;
        end
    endfunction:apply_runtime_resource_limits

    static function int unsigned get_non_negative_int(string name, int value);
        if (value < 0) begin
            `uvm_fatal("SEQ_CSR_CFG", $sformatf("%s must not be negative, got %0d", name, value))
        end
        return value;
    endfunction:get_non_negative_int

    static function void fatal_if_zero(string name, longint unsigned value);
        if (value == 0) begin
            `uvm_fatal("SEQ_CSR_CFG", $sformatf("%s must be non-zero", name))
        end
    endfunction:fatal_if_zero

    static function void fatal_if_all_zero2(string name, int unsigned w0, int unsigned w1);
        if (w0 == 0 && w1 == 0) begin
            `uvm_fatal("SEQ_CSR_CFG", $sformatf("%s must not be all zero", name))
        end
    endfunction:fatal_if_all_zero2

    static function void fatal_if_all_zero3(string name, int unsigned w0, int unsigned w1, int unsigned w2);
        if (w0 == 0 && w1 == 0 && w2 == 0) begin
            `uvm_fatal("SEQ_CSR_CFG", $sformatf("%s must not be all zero", name))
        end
    endfunction:fatal_if_all_zero3

    static function void fatal_if_all_zero4(string name, int unsigned w0, int unsigned w1, int unsigned w2, int unsigned w3);
        if (w0 == 0 && w1 == 0 && w2 == 0 && w3 == 0) begin
            `uvm_fatal("SEQ_CSR_CFG", $sformatf("%s must not be all zero", name))
        end
    endfunction:fatal_if_all_zero4

    static function void fatal_if_all_zero5(string name, int unsigned w0, int unsigned w1, int unsigned w2, int unsigned w3, int unsigned w4);
        if (w0 == 0 && w1 == 0 && w2 == 0 && w3 == 0 && w4 == 0) begin
            `uvm_fatal("SEQ_CSR_CFG", $sformatf("%s must not be all zero", name))
        end
    endfunction:fatal_if_all_zero5

    static function void fatal_if_all_zero6(string name,
                                            int unsigned w0,
                                            int unsigned w1,
                                            int unsigned w2,
                                            int unsigned w3,
                                            int unsigned w4,
                                            int unsigned w5);
        if (w0 == 0 && w1 == 0 && w2 == 0 && w3 == 0 && w4 == 0 && w5 == 0) begin
            `uvm_fatal("SEQ_CSR_CFG", $sformatf("%s must not be all zero", name))
        end
    endfunction:fatal_if_all_zero6

    static function void clamp_int(input string name, ref int unsigned value, input int unsigned min_v, input int unsigned max_v);
        if (value < min_v) begin
            `uvm_warning("SEQ_CSR_CFG", $sformatf("%s=%0d is below min %0d, clamp to %0d", name, value, min_v, min_v))
            value = min_v;
        end else if (value > max_v) begin
            `uvm_warning("SEQ_CSR_CFG", $sformatf("%s=%0d exceeds max %0d, clamp to %0d", name, value, max_v, max_v))
            value = max_v;
        end
    endfunction:clamp_int

    static function int unsigned get_main_trans_num();
        check_initialized("get_main_trans_num");
        return main_trans_num;
    endfunction:get_main_trans_num

    static function int get_control_worker_topology_mode();
        check_initialized("get_control_worker_topology_mode");
        return control_worker_topology_mode;
    endfunction:get_control_worker_topology_mode

    // 抽象职责：把已完成范围校验的公共 plus 值冻结到 common 层的唯一 topology 槽。
    // testcase build 期调用；后续 VSEQ、main sequence 和 worker 只读该槽，不能自行改写 mode。
    static function void initialize_control_worker_topology_from_plus(
        input string initializer
    );
        memblock_sync_pkg::memblock_control_worker_topology_mode_e mode;

        check_initialized("initialize_control_worker_topology_from_plus");
        case (control_worker_topology_mode)
            0: mode = memblock_sync_pkg::MEMBLOCK_CONTROL_TOPOLOGY_DISABLED;
            1: mode = memblock_sync_pkg::MEMBLOCK_CONTROL_TOPOLOGY_AUTO_MAIN_TABLE;
            2: mode = memblock_sync_pkg::MEMBLOCK_CONTROL_TOPOLOGY_MANUAL_MAIN_TABLE;
            3: mode = memblock_sync_pkg::MEMBLOCK_CONTROL_TOPOLOGY_MANUAL_CONTROL_TABLE;
            default: begin
                // validate_and_clamp() 已经 fail-fast；保留此处是为了防止调用顺序被后续改坏。
                `uvm_fatal("SEQ_CSR_CFG",
                           $sformatf("cannot freeze invalid control topology mode=%0d",
                                     control_worker_topology_mode))
            end
        endcase
        memblock_sync_pkg::initialize_control_worker_topology(mode, initializer);
    endfunction:initialize_control_worker_topology_from_plus

    // 抽象职责：只校验 active control topology 是否有可承载 worker/main flow 的 dispatch 场景。
    // 它不从 testcase/VSEQ 名称反推 mode，也不修改已冻结的 topology snapshot。
    static function void check_control_worker_dispatch_capability(
        input bit dispatch_capable,
        input string scenario_name
    );
        check_initialized("check_control_worker_dispatch_capability");
        if (memblock_sync_pkg::uses_control_barrier_topology() && !dispatch_capable) begin
            `uvm_fatal("MEMBLOCK_CONTROL_TOPOLOGY",
                       $sformatf("active control topology mode=%0d requires a dispatch-capable scenario, got %0s",
                                 memblock_sync_pkg::get_control_worker_topology_mode(),
                                 scenario_name))
        end
    endfunction:check_control_worker_dispatch_capability

    static function bit get_csr_control_enable();
        check_initialized("get_csr_control_enable");
        return csr_control_enable;
    endfunction:get_csr_control_enable

    static function int get_csr_control_min_interval();
        check_initialized("get_csr_control_min_interval");
        return csr_control_min_interval;
    endfunction:get_csr_control_min_interval

    static function int get_csr_control_max_interval();
        check_initialized("get_csr_control_max_interval");
        return csr_control_max_interval;
    endfunction:get_csr_control_max_interval

    static function bit get_mmu_sv39_m_pbmte_en();
        check_initialized("get_mmu_sv39_m_pbmte_en");
        return mmu_sv39_m_pbmte_en;
    endfunction:get_mmu_sv39_m_pbmte_en

    static function bit get_mmu_sv39_h_pbmte_en();
        check_initialized("get_mmu_sv39_h_pbmte_en");
        return mmu_sv39_h_pbmte_en;
    endfunction:get_mmu_sv39_h_pbmte_en

    static function memblock_csr_sequence_cfg_t get_csr_sequence_cfg();
        check_initialized("get_csr_sequence_cfg");
        return csr_sequence_cfg;
    endfunction:get_csr_sequence_cfg

    static function bit get_sfence_control_enable();
        check_initialized("get_sfence_control_enable");
        return sfence_control_enable;
    endfunction:get_sfence_control_enable

    static function int get_sfence_control_min_interval();
        check_initialized("get_sfence_control_min_interval");
        return sfence_control_min_interval;
    endfunction:get_sfence_control_min_interval

    static function int get_sfence_control_max_interval();
        check_initialized("get_sfence_control_max_interval");
        return sfence_control_max_interval;
    endfunction:get_sfence_control_max_interval

    static function bit get_use_manual_main_table();
        check_initialized("get_use_manual_main_table");
        return use_manual_main_table;
    endfunction:get_use_manual_main_table

    // 只读配置是否允许非零入队，不代表本拍grant；诊断不得重复调用下方随机采样getter。
    // 初始化后读取既有归一权重，不改变任何随机态、标量采样或admission状态。
    static function bit enq_config_allows_nonzero();
        check_initialized("enq_config_allows_nonzero");
        if (!enq_per_cycle_rand_en) return enq_per_cycle>0;
        return enq_per_cycle_effective_middle_weight>0 || enq_per_cycle_max_weight>0;
    endfunction:enq_config_allows_nonzero

    static function int unsigned get_enq_per_cycle();
        int unsigned sample_class;
        int unsigned middle_value;
        int unsigned zero_weight;
        int unsigned middle_weight;
        int unsigned max_weight;

        check_initialized("get_enq_per_cycle");
        if (!enq_per_cycle_rand_en) begin
            return enq_per_cycle;
        end

        zero_weight = enq_per_cycle_zero_weight;
        middle_weight = enq_per_cycle_effective_middle_weight;
        max_weight = enq_per_cycle_max_weight;
        if (!std::randomize(sample_class) with {
                sample_class dist {
                    0 := zero_weight,
                    1 := middle_weight,
                    2 := max_weight
                };
            }) begin
            `uvm_fatal("SEQ_CSR_CFG", "failed to randomize LSQ enqueue ZERO/MIDDLE/MAX class")
        end
        case (sample_class)
            0: return 0;
            1: begin
                if (!std::randomize(middle_value) with {
                        middle_value inside {[1:MEMBLOCK_DUT_LSQ_ENQ_SLOT_NUM-1]};
                    }) begin
                    `uvm_fatal("SEQ_CSR_CFG", "failed to randomize LSQ enqueue MIDDLE value")
                end
                return middle_value;
            end
            2: return MEMBLOCK_DUT_LSQ_ENQ_SLOT_NUM;
            default: begin
                `uvm_fatal("SEQ_CSR_CFG", $sformatf("invalid LSQ enqueue random class=%0d", sample_class))
            end
        endcase
        return 0;
    endfunction:get_enq_per_cycle

    static function int unsigned get_load_pip_num_limit();
        check_initialized("get_load_pip_num_limit");
        return load_pip_num_limit;
    endfunction:get_load_pip_num_limit

    static function int unsigned get_sta_pip_num_limit();
        check_initialized("get_sta_pip_num_limit");
        return sta_pip_num_limit;
    endfunction:get_sta_pip_num_limit

    static function int unsigned get_std_pip_num_limit();
        check_initialized("get_std_pip_num_limit");
        return std_pip_num_limit;
    endfunction:get_std_pip_num_limit

    static function bit get_load_pip_num_random_en();
        check_initialized("get_load_pip_num_random_en");
        return load_pip_num_random_en;
    endfunction:get_load_pip_num_random_en

    static function bit get_sta_pip_num_random_en();
        check_initialized("get_sta_pip_num_random_en");
        return sta_pip_num_random_en;
    endfunction:get_sta_pip_num_random_en

    static function bit get_std_pip_num_random_en();
        check_initialized("get_std_pip_num_random_en");
        return std_pip_num_random_en;
    endfunction:get_std_pip_num_random_en

    static function int unsigned sample_load_pip_num();
        check_initialized("sample_load_pip_num");
        if (load_pip_num_random_en) begin
            return $urandom_range(load_pip_num_limit, 1);
        end
        return load_pip_num_limit;
    endfunction:sample_load_pip_num

    static function int unsigned sample_sta_pip_num();
        check_initialized("sample_sta_pip_num");
        if (sta_pip_num_random_en) begin
            return $urandom_range(sta_pip_num_limit, 1);
        end
        return sta_pip_num_limit;
    endfunction:sample_sta_pip_num

    static function int unsigned sample_std_pip_num();
        check_initialized("sample_std_pip_num");
        if (std_pip_num_random_en) begin
            return $urandom_range(std_pip_num_limit, 1);
        end
        return std_pip_num_limit;
    endfunction:sample_std_pip_num

    static function int unsigned get_op_class_int_load_wt();
        check_initialized("get_op_class_int_load_wt");
        return op_class_int_load_wt;
    endfunction:get_op_class_int_load_wt

    static function int unsigned get_op_class_fp_load_wt();
        check_initialized("get_op_class_fp_load_wt");
        return op_class_fp_load_wt;
    endfunction:get_op_class_fp_load_wt

    static function int unsigned get_op_class_store_wt();
        check_initialized("get_op_class_store_wt");
        return op_class_store_wt;
    endfunction:get_op_class_store_wt

    static function int unsigned get_op_class_prefetch_wt();
        check_initialized("get_op_class_prefetch_wt");
        return op_class_prefetch_wt;
    endfunction:get_op_class_prefetch_wt

    static function int unsigned get_op_class_amo_wt();
        check_initialized("get_op_class_amo_wt");
        return op_class_amo_wt;
    endfunction:get_op_class_amo_wt

    static function int unsigned get_amo_issue_order_mode();
        check_initialized("get_amo_issue_order_mode");
        return amo_issue_order_mode;
    endfunction:get_amo_issue_order_mode

    static function bit get_amo_std_shuffle_en();
        check_initialized("get_amo_std_shuffle_en");
        return amo_std_shuffle_en != 0;
    endfunction:get_amo_std_shuffle_en

    static function int unsigned get_amo_sta_pipe_index();
        check_initialized("get_amo_sta_pipe_index");
        return amo_sta_pipe_index;
    endfunction:get_amo_sta_pipe_index

    // 使用逻辑片号推导期望物理 STD。CAS.Q 的标签 0/2 与地址片同编号，
    // 标签 1/3 走另一个编号；不改变 fuOpType 标签或操作数索引。
    static function int unsigned get_amo_std_pipe_index(input bit [8:0] fu_op_type,
                                                        input int unsigned slot);
        check_initialized("get_amo_std_pipe_index");
        if (amocas_q_paired_std_en == 0 || fu_op_type != MEMBLOCK_LSUOP_AMOCAS_Q)
            return 0;
        return slot[0] ? 1 - amo_sta_pipe_index : amo_sta_pipe_index;
    endfunction:get_amo_std_pipe_index

    static function int unsigned get_amo_misalign_permille();
        check_initialized("get_amo_misalign_permille");
        return amo_misalign_permille;
    endfunction:get_amo_misalign_permille

    static function int unsigned get_amo_lr_sc_pair_en_1_wt();
        check_initialized("get_amo_lr_sc_pair_en_1_wt");
        return amo_lr_sc_pair_en_1_wt;
    endfunction:get_amo_lr_sc_pair_en_1_wt

    static function int unsigned get_amo_cas_prefill_en_1_wt();
        check_initialized("get_amo_cas_prefill_en_1_wt");
        return amo_cas_prefill_en_1_wt;
    endfunction:get_amo_cas_prefill_en_1_wt

    static function int unsigned get_amo_cas_prefill_dist_weight(input int unsigned bucket);
        check_initialized("get_amo_cas_prefill_dist_weight");
        if (bucket >= 3) `uvm_fatal("SEQ_CSR_CFG", "invalid CAS prefill distance bucket")
        return amo_cas_prefill_dist_wt[bucket];
    endfunction:get_amo_cas_prefill_dist_weight

    static function int unsigned get_amo_lr_sc_same_addr_1_wt();
        check_initialized("get_amo_lr_sc_same_addr_1_wt");
        return amo_lr_sc_same_addr_1_wt;
    endfunction:get_amo_lr_sc_same_addr_1_wt

    static function int unsigned get_amo_lr_sc_dist_weight(input int unsigned bucket);
        check_initialized("get_amo_lr_sc_dist_weight");
        case (bucket)
            0: return amo_lr_sc_dist_fixed_wt;
            1: return amo_lr_sc_dist_0_wt;
            2: return amo_lr_sc_dist_1_5_wt;
            3: return amo_lr_sc_dist_6_10_wt;
            4: return amo_lr_sc_dist_11_100_wt;
            default: `uvm_fatal("SEQ_CSR_CFG", "invalid AMO LR/SC distance bucket")
        endcase
        return 0;
    endfunction:get_amo_lr_sc_dist_weight

    static function int unsigned get_amo_lr_sc_dist_fixed_value();
        check_initialized("get_amo_lr_sc_dist_fixed_value");
        return amo_lr_sc_dist_fixed_value;
    endfunction:get_amo_lr_sc_dist_fixed_value

    static function int unsigned get_op_class_cbo_wt();
        check_initialized("get_op_class_cbo_wt");
        return op_class_cbo_wt;
    endfunction:get_op_class_cbo_wt

    // 抽象职责：只校验冻结候选分布；INT/FP分别求和，防止HLV掩盖空FP组。
    static function void check_virtualization_weight_cfg();
        longint unsigned ordinary_load_total, guest_load_total, store_total, fence_total;
        ordinary_load_total = 64'(load_fuop_lb_wt) +
            64'(load_fuop_lh_wt) +
            64'(load_fuop_lw_wt) +
            64'(load_fuop_ld_wt) +
            64'(load_fuop_lbu_wt) +
            64'(load_fuop_lhu_wt) +
            64'(load_fuop_lwu_wt);
        guest_load_total = 64'(load_fuop_hlvb_wt) +
            64'(load_fuop_hlvbu_wt) +
            64'(load_fuop_hlvh_wt) +
            64'(load_fuop_hlvhu_wt) +
            64'(load_fuop_hlvw_wt) +
            64'(load_fuop_hlvwu_wt) +
            64'(load_fuop_hlvd_wt) +
            64'(load_fuop_hlvxhu_wt) +
            64'(load_fuop_hlvxwu_wt);
        store_total = 64'(store_fuop_sb_wt) +
            64'(store_fuop_sh_wt) +
            64'(store_fuop_sw_wt) +
            64'(store_fuop_sd_wt) +
            64'(store_fuop_hsvb_wt) +
            64'(store_fuop_hsvh_wt) +
            64'(store_fuop_hsvw_wt) +
            64'(store_fuop_hsvd_wt);
        fence_total = 64'(sfence_vma_wt) +
            64'(hfence_vvma_wt) +
            64'(hfence_gvma_wt) +
            64'(hinval_vvma_wt) +
            64'(hinval_gvma_wt);
        if (op_class_int_load_wt != 0 && ordinary_load_total + guest_load_total == 0)
            `uvm_fatal("SEQ_CSR_CFG", "INT_LOAD has no positive opcode weight")
        if (op_class_fp_load_wt != 0 && ordinary_load_total == 0)
            `uvm_fatal("SEQ_CSR_CFG", "FP_LOAD has no positive ordinary load weight; HLV is integer-only")
        if (op_class_store_wt != 0 && store_total == 0)
            `uvm_fatal("SEQ_CSR_CFG", "STORE has no positive opcode weight")
        if (sfence_control_enable && fence_total == 0)
            `uvm_fatal("SEQ_CSR_CFG", "automatic SFENCE has no positive type weight")
    endfunction:check_virtualization_weight_cfg

    // 抽象职责：按固定0..4类型顺序提供已校验权重，调用者用64位累计及采样。
    static function int unsigned get_sfence_type_weight(input int unsigned kind);
        check_initialized("get_sfence_type_weight");
        case (kind)
            0: return sfence_vma_wt;
            1: return hfence_vvma_wt;
            2: return hfence_gvma_wt;
            3: return hinval_vvma_wt;
            4: return hinval_gvma_wt;
            default: `uvm_fatal("SEQ_CSR_CFG", "invalid fence type index")
        endcase
        return 0;
    endfunction:get_sfence_type_weight

    static function int unsigned get_sfence_vma_wt();
        return get_sfence_type_weight(0);
    endfunction:get_sfence_vma_wt

    static function int unsigned get_hfence_vvma_wt();
        return get_sfence_type_weight(1);
    endfunction:get_hfence_vvma_wt

    static function int unsigned get_hfence_gvma_wt();
        return get_sfence_type_weight(2);
    endfunction:get_hfence_gvma_wt

    static function int unsigned get_hinval_vvma_wt();
        return get_sfence_type_weight(3);
    endfunction:get_hinval_vvma_wt

    static function int unsigned get_hinval_gvma_wt();
        return get_sfence_type_weight(4);
    endfunction:get_hinval_gvma_wt

    static function int unsigned get_fuop_weight(input memblock_op_class_e op_class,
                                                 input bit [8:0] fuOpType);
        check_initialized("get_fuop_weight");
        if (op_class == MEMBLOCK_OP_CLASS_INT_LOAD) begin
            case (fuOpType)
                MEMBLOCK_LSUOP_HLVB: return load_fuop_hlvb_wt;
                MEMBLOCK_LSUOP_HLVBU: return load_fuop_hlvbu_wt;
                MEMBLOCK_LSUOP_HLVH: return load_fuop_hlvh_wt;
                MEMBLOCK_LSUOP_HLVHU: return load_fuop_hlvhu_wt;
                MEMBLOCK_LSUOP_HLVW: return load_fuop_hlvw_wt;
                MEMBLOCK_LSUOP_HLVWU: return load_fuop_hlvwu_wt;
                MEMBLOCK_LSUOP_HLVD: return load_fuop_hlvd_wt;
                MEMBLOCK_LSUOP_HLVXHU: return load_fuop_hlvxhu_wt;
                MEMBLOCK_LSUOP_HLVXWU: return load_fuop_hlvxwu_wt;
                default: begin end
            endcase
        end
        if (op_class == MEMBLOCK_OP_CLASS_STORE) begin
            case (fuOpType)
                MEMBLOCK_LSUOP_HSVB: return store_fuop_hsvb_wt;
                MEMBLOCK_LSUOP_HSVH: return store_fuop_hsvh_wt;
                MEMBLOCK_LSUOP_HSVW: return store_fuop_hsvw_wt;
                MEMBLOCK_LSUOP_HSVD: return store_fuop_hsvd_wt;
                default: begin end
            endcase
        end
        case (op_class)
            MEMBLOCK_OP_CLASS_INT_LOAD,
            MEMBLOCK_OP_CLASS_FP_LOAD: begin
                case (fuOpType)
                    MEMBLOCK_LSUOP_LB:  return load_fuop_lb_wt;
                    MEMBLOCK_LSUOP_LH:  return load_fuop_lh_wt;
                    MEMBLOCK_LSUOP_LW:  return load_fuop_lw_wt;
                    MEMBLOCK_LSUOP_LD:  return load_fuop_ld_wt;
                    MEMBLOCK_LSUOP_LBU: return load_fuop_lbu_wt;
                    MEMBLOCK_LSUOP_LHU: return load_fuop_lhu_wt;
                    MEMBLOCK_LSUOP_LWU: return load_fuop_lwu_wt;
                    default:            return 0;
                endcase
            end
            MEMBLOCK_OP_CLASS_STORE: begin
                case (fuOpType)
                    MEMBLOCK_LSUOP_SB: return store_fuop_sb_wt;
                    MEMBLOCK_LSUOP_SH: return store_fuop_sh_wt;
                    MEMBLOCK_LSUOP_SW: return store_fuop_sw_wt;
                    MEMBLOCK_LSUOP_SD: return store_fuop_sd_wt;
                    default:           return 0;
                endcase
            end
            MEMBLOCK_OP_CLASS_PREFETCH: begin
                case (fuOpType)
                    MEMBLOCK_LSUOP_PREFETCH_I: return prefetch_fuop_i_wt;
                    MEMBLOCK_LSUOP_PREFETCH_R: return prefetch_fuop_r_wt;
                    MEMBLOCK_LSUOP_PREFETCH_W: return prefetch_fuop_w_wt;
                    default:                   return 0;
                endcase
            end
            MEMBLOCK_OP_CLASS_CBO: begin
                case (fuOpType)
                    MEMBLOCK_LSUOP_CBO_ZERO:  return cbo_fuop_zero_wt;
                    MEMBLOCK_LSUOP_CBO_CLEAN: return cbo_fuop_clean_wt;
                    MEMBLOCK_LSUOP_CBO_FLUSH: return cbo_fuop_flush_wt;
                    MEMBLOCK_LSUOP_CBO_INVAL: return cbo_fuop_inval_wt;
                    default:                  return 0;
                endcase
            end
            MEMBLOCK_OP_CLASS_AMO: begin
                case (fuOpType)
                    MEMBLOCK_LSUOP_LR_W:       return amo_fuop_lr_w_wt;
                    MEMBLOCK_LSUOP_SC_W:       return amo_fuop_sc_w_wt;
                    MEMBLOCK_LSUOP_AMOSWAP_W:  return amo_fuop_amoswap_w_wt;
                    MEMBLOCK_LSUOP_AMOADD_W:   return amo_fuop_amoadd_w_wt;
                    MEMBLOCK_LSUOP_AMOXOR_W:   return amo_fuop_amoxor_w_wt;
                    MEMBLOCK_LSUOP_AMOAND_W:   return amo_fuop_amoand_w_wt;
                    MEMBLOCK_LSUOP_AMOOR_W:    return amo_fuop_amoor_w_wt;
                    MEMBLOCK_LSUOP_AMOMIN_W:   return amo_fuop_amomin_w_wt;
                    MEMBLOCK_LSUOP_AMOMAX_W:   return amo_fuop_amomax_w_wt;
                    MEMBLOCK_LSUOP_AMOMINU_W:  return amo_fuop_amominu_w_wt;
                    MEMBLOCK_LSUOP_AMOMAXU_W:  return amo_fuop_amomaxu_w_wt;
                    MEMBLOCK_LSUOP_LR_D:       return amo_fuop_lr_d_wt;
                    MEMBLOCK_LSUOP_SC_D:       return amo_fuop_sc_d_wt;
                    MEMBLOCK_LSUOP_AMOSWAP_D:  return amo_fuop_amoswap_d_wt;
                    MEMBLOCK_LSUOP_AMOADD_D:   return amo_fuop_amoadd_d_wt;
                    MEMBLOCK_LSUOP_AMOXOR_D:   return amo_fuop_amoxor_d_wt;
                    MEMBLOCK_LSUOP_AMOAND_D:   return amo_fuop_amoand_d_wt;
                    MEMBLOCK_LSUOP_AMOOR_D:    return amo_fuop_amoor_d_wt;
                    MEMBLOCK_LSUOP_AMOMIN_D:   return amo_fuop_amomin_d_wt;
                    MEMBLOCK_LSUOP_AMOMAX_D:   return amo_fuop_amomax_d_wt;
                    MEMBLOCK_LSUOP_AMOMINU_D:  return amo_fuop_amominu_d_wt;
                    MEMBLOCK_LSUOP_AMOMAXU_D:  return amo_fuop_amomaxu_d_wt;
                    MEMBLOCK_LSUOP_AMOCAS_W:   return amo_fuop_amocas_w_wt;
                    MEMBLOCK_LSUOP_AMOCAS_D:   return amo_fuop_amocas_d_wt;
                    MEMBLOCK_LSUOP_AMOCAS_Q:   return amo_fuop_amocas_q_wt;
                    default:                   return 0;
                endcase
            end
            default: begin
                return 0;
            end
        endcase
    endfunction:get_fuop_weight

    static function bit get_boundary_profile_gen_en();
        check_initialized("get_boundary_profile_gen_en");
        return boundary_profile_gen_en;
    endfunction:get_boundary_profile_gen_en

    static function int unsigned get_boundary_profile_weight(input memblock_boundary_profile_e profile);
        check_initialized("get_boundary_profile_weight");
        case (profile)
            MEMBLOCK_BOUNDARY_PROFILE_ALIGNED:                 return boundary_aligned_wt;
            MEMBLOCK_BOUNDARY_PROFILE_MISALIGN_WITHIN_8B:      return boundary_misalign_within_8b_wt;
            MEMBLOCK_BOUNDARY_PROFILE_CROSS_8B_WITHIN_16B:     return boundary_cross_8b_within_16b_wt;
            MEMBLOCK_BOUNDARY_PROFILE_CROSS_16B_SAME_LINE:     return boundary_cross_16b_same_line_wt;
            MEMBLOCK_BOUNDARY_PROFILE_CROSS_CACHELINE_SAME_4K: return boundary_cross_cacheline_same_4k_wt;
            MEMBLOCK_BOUNDARY_PROFILE_CROSS_4K:                return boundary_cross_4k_wt;
            default:                                           return 0;
        endcase
    endfunction:get_boundary_profile_weight

    static function bit get_store_cross_8b_within_16b_en();
        check_initialized("get_store_cross_8b_within_16b_en");
        return store_cross_8b_within_16b_en;
    endfunction:get_store_cross_8b_within_16b_en

    static function bit get_lsq_resync_on_mismatch();
        check_initialized("get_lsq_resync_on_mismatch");
        return lsq_resync_on_mismatch;
    endfunction:get_lsq_resync_on_mismatch

    static function bit get_send_pri_mode_en();
        check_initialized("get_send_pri_mode_en");
        return send_pri_mode_en;
    endfunction:get_send_pri_mode_en

    static function int unsigned get_global_send_pri_en_wt();
        check_initialized("get_global_send_pri_en_wt");
        return global_send_pri_en_wt;
    endfunction:get_global_send_pri_en_wt

    static function bit sample_global_send_pri_en();
        check_initialized("sample_global_send_pri_en");
        if (!send_pri_mode_en || global_send_pri_en_wt == 0) begin
            return 1'b0;
        end
        if (global_send_pri_en_wt >= 100) begin
            return 1'b1;
        end
        return $urandom_range(99, 0) < global_send_pri_en_wt;
    endfunction:sample_global_send_pri_en

    static function int unsigned get_send_pri_default();
        check_initialized("get_send_pri_default");
        return send_pri_default;
    endfunction:get_send_pri_default

    static function int unsigned get_send_pri_std_default();
        check_initialized("get_send_pri_std_default");
        return send_pri_std_default;
    endfunction:get_send_pri_std_default

    static function int unsigned get_send_pri_low_wt();
        check_initialized("get_send_pri_low_wt");
        return send_pri_low_wt;
    endfunction:get_send_pri_low_wt

    static function int unsigned get_send_pri_mid_wt();
        check_initialized("get_send_pri_mid_wt");
        return send_pri_mid_wt;
    endfunction:get_send_pri_mid_wt

    static function int unsigned get_send_pri_high_wt();
        check_initialized("get_send_pri_high_wt");
        return send_pri_high_wt;
    endfunction:get_send_pri_high_wt

    static function int unsigned get_send_pri_std_low_wt();
        check_initialized("get_send_pri_std_low_wt");
        return send_pri_std_low_wt;
    endfunction:get_send_pri_std_low_wt

    static function int unsigned get_send_pri_std_mid_wt();
        check_initialized("get_send_pri_std_mid_wt");
        return send_pri_std_mid_wt;
    endfunction:get_send_pri_std_mid_wt

    static function int unsigned get_send_pri_std_high_wt();
        check_initialized("get_send_pri_std_high_wt");
        return send_pri_std_high_wt;
    endfunction:get_send_pri_std_high_wt

    static function int unsigned get_addr_reuse_en_1_wt();
        check_initialized("get_addr_reuse_en_1_wt");
        return addr_reuse_en_1_wt;
    endfunction:get_addr_reuse_en_1_wt

    static function int unsigned get_addr_reuse_en_0_wt();
        check_initialized("get_addr_reuse_en_0_wt");
        return addr_reuse_en_0_wt;
    endfunction:get_addr_reuse_en_0_wt

    static function int unsigned get_addr_reuse_load_after_store_wt();
        check_initialized("get_addr_reuse_load_after_store_wt");
        return addr_reuse_load_after_store_wt;
    endfunction:get_addr_reuse_load_after_store_wt

    static function int unsigned get_addr_reuse_load_after_load_wt();
        check_initialized("get_addr_reuse_load_after_load_wt");
        return addr_reuse_load_after_load_wt;
    endfunction:get_addr_reuse_load_after_load_wt

    static function int unsigned get_addr_reuse_store_after_load_wt();
        check_initialized("get_addr_reuse_store_after_load_wt");
        return addr_reuse_store_after_load_wt;
    endfunction:get_addr_reuse_store_after_load_wt

    static function int unsigned get_addr_reuse_store_after_store_wt();
        check_initialized("get_addr_reuse_store_after_store_wt");
        return addr_reuse_store_after_store_wt;
    endfunction:get_addr_reuse_store_after_store_wt

    static function int unsigned get_addr_reuse_keep_ref_size_en_1_wt();
        check_initialized("get_addr_reuse_keep_ref_size_en_1_wt");
        return addr_reuse_keep_ref_size_en_1_wt;
    endfunction:get_addr_reuse_keep_ref_size_en_1_wt

    static function int unsigned get_addr_reuse_keep_ref_size_en_0_wt();
        check_initialized("get_addr_reuse_keep_ref_size_en_0_wt");
        return addr_reuse_keep_ref_size_en_0_wt;
    endfunction:get_addr_reuse_keep_ref_size_en_0_wt

    static function int unsigned get_addr_ref_window_fixed();
        check_initialized("get_addr_ref_window_fixed");
        return addr_ref_window_fixed;
    endfunction:get_addr_ref_window_fixed

    static function int unsigned get_addr_ref_window_small_weight();
        check_initialized("get_addr_ref_window_small_weight");
        return addr_ref_window_small_weight;
    endfunction:get_addr_ref_window_small_weight

    static function int unsigned get_addr_ref_window_medium_weight();
        check_initialized("get_addr_ref_window_medium_weight");
        return addr_ref_window_medium_weight;
    endfunction:get_addr_ref_window_medium_weight

    static function int unsigned get_addr_ref_window_large_weight();
        check_initialized("get_addr_ref_window_large_weight");
        return addr_ref_window_large_weight;
    endfunction:get_addr_ref_window_large_weight

    static function int unsigned get_addr_ref_window_max();
        return (MEMBLOCK_LQ_SIZE < MEMBLOCK_SQ_SIZE) ? MEMBLOCK_LQ_SIZE : MEMBLOCK_SQ_SIZE;
    endfunction:get_addr_ref_window_max

    static function bit get_rob_start_fixed_en();
        check_initialized("get_rob_start_fixed_en");
        return rob_start_fixed_en;
    endfunction:get_rob_start_fixed_en

    static function int unsigned get_rob_start_fixed_value();
        check_initialized("get_rob_start_fixed_value");
        return rob_start_fixed_value;
    endfunction:get_rob_start_fixed_value

    static function int unsigned get_rob_start_zero_wt();
        check_initialized("get_rob_start_zero_wt");
        return rob_start_zero_wt;
    endfunction:get_rob_start_zero_wt

    static function int unsigned get_rob_start_mid_wt();
        check_initialized("get_rob_start_mid_wt");
        return rob_start_mid_wt;
    endfunction:get_rob_start_mid_wt

    static function int unsigned get_rob_start_near_wrap_wt();
        check_initialized("get_rob_start_near_wrap_wt");
        return rob_start_near_wrap_wt;
    endfunction:get_rob_start_near_wrap_wt

    static function int unsigned get_delay_0_wt();
        check_initialized("get_delay_0_wt");
        return delay_0_wt;
    endfunction:get_delay_0_wt

    static function int unsigned get_delay_1_20_wt();
        check_initialized("get_delay_1_20_wt");
        return delay_1_20_wt;
    endfunction:get_delay_1_20_wt

    static function int unsigned get_delay_21_50_wt();
        check_initialized("get_delay_21_50_wt");
        return delay_21_50_wt;
    endfunction:get_delay_21_50_wt

    static function int unsigned get_mdp_load_wait_wt();
        check_initialized("get_mdp_load_wait_wt");
        return mdp_load_wait_wt;
    endfunction:get_mdp_load_wait_wt

    static function int unsigned get_mdp_storeset_hit_wt();
        check_initialized("get_mdp_storeset_hit_wt");
        return mdp_storeset_hit_wt;
    endfunction:get_mdp_storeset_hit_wt

    static function int unsigned get_load_wait_strict_wt();
        check_initialized("get_load_wait_strict_wt");
        return load_wait_strict_wt;
    endfunction:get_load_wait_strict_wt

    static function int unsigned get_rvc_wt();
        check_initialized("get_rvc_wt");
        return rvc_wt;
    endfunction:get_rvc_wt

    static function bit [63:0] get_pc_base();
        check_initialized("get_pc_base");
        return pc_base;
    endfunction:get_pc_base

    static function int unsigned get_pc_stride();
        check_initialized("get_pc_stride");
        return pc_stride;
    endfunction:get_pc_stride

    static function int unsigned get_ftq_idx_base();
        check_initialized("get_ftq_idx_base");
        return ftq_idx_base;
    endfunction:get_ftq_idx_base

    static function int unsigned get_pdest_base();
        check_initialized("get_pdest_base");
        return pdest_base;
    endfunction:get_pdest_base

    static function int unsigned get_pdest_range();
        check_initialized("get_pdest_range");
        return pdest_range;
    endfunction:get_pdest_range

    static function bit get_l2tlb_level_weight_en(); check_initialized("get_l2tlb_level_weight_en"); return l2tlb_level_weight_en; endfunction
    static function int unsigned get_l2tlb_fault_1_wt(input bit s1, input int unsigned fault_idx);
        check_initialized("get_l2tlb_fault_1_wt");
        if (fault_idx > 1) `uvm_fatal("SEQ_CSR_CFG", "invalid L2TLB fault index");
        return s1 ? l2tlb_s1_fault_wt[fault_idx] : l2tlb_s2_fault_wt[fault_idx];
    endfunction
    static function int unsigned get_l2tlb_level_wt(input bit s1, input int unsigned level_idx);
        check_initialized("get_l2tlb_level_wt");
        if (level_idx > 3) `uvm_fatal("SEQ_CSR_CFG", "invalid L2TLB level index");
        return s1 ? l2tlb_s1_level_wt[level_idx] : l2tlb_s2_level_wt[level_idx];
    endfunction
    static function int unsigned get_l2tlb_pte_1_wt(input bit s1, input int unsigned field_idx);
        check_initialized("get_l2tlb_pte_1_wt");
        if (field_idx > (s1 ? 8 : 7)) `uvm_fatal("SEQ_CSR_CFG", "invalid L2TLB PTE field index");
        return s1 ? l2tlb_s1_pte_1_wt[field_idx] : l2tlb_s2_pte_1_wt[field_idx];
    endfunction
    static function int unsigned get_l2tlb_pbmt_wt(input bit s1, input int unsigned pbmt_idx);
        check_initialized("get_l2tlb_pbmt_wt");
        if (pbmt_idx > 2) `uvm_fatal("SEQ_CSR_CFG", "invalid L2TLB PBMT index");
        return s1 ? l2tlb_s1_pbmt_wt[pbmt_idx] : l2tlb_s2_pbmt_wt[pbmt_idx];
    endfunction
    static function int unsigned get_l2tlb_pte_mode(input bit s1);
        check_initialized("get_l2tlb_pte_mode");
        return s1 ? l2tlb_s1_pte_mode : l2tlb_s2_pte_mode;
    endfunction

    static function bit [63:0] get_main_vaddr_base();
        check_initialized("get_main_vaddr_base");
        return main_vaddr_base;
    endfunction:get_main_vaddr_base

    static function bit [63:0] get_main_vaddr_range();
        check_initialized("get_main_vaddr_range");
        return main_vaddr_range;
    endfunction:get_main_vaddr_range

    static function bit [63:0] get_paddr_base();
        check_initialized("get_paddr_base");
        return paddr_base;
    endfunction:get_paddr_base

    static function bit [63:0] get_paddr_range();
        check_initialized("get_paddr_range");
        return paddr_range;
    endfunction:get_paddr_range

    static function bit get_common_observe_en();
        check_initialized("get_common_observe_en");
        return common_observe_en;
    endfunction:get_common_observe_en

    static function bit get_common_page_permute_en();
        check_initialized("get_common_page_permute_en");
        return common_page_permute_en;
    endfunction:get_common_page_permute_en

    static function int unsigned get_common_segment_gap();
        check_initialized("get_common_segment_gap");
        return common_segment_gap;
    endfunction:get_common_segment_gap

    static function int unsigned get_common_pressure_delay();
        check_initialized("get_common_pressure_delay");
        return common_pressure_delay;
    endfunction:get_common_pressure_delay

    static function bit get_main_mem_ranges_en();
        check_initialized("get_main_mem_ranges_en");
        return main_mem_ranges_en;
    endfunction:get_main_mem_ranges_en

    static function bit get_pma_pmp_model_en();
        check_initialized("get_pma_pmp_model_en");
        return pma_pmp_model_en;
    endfunction:get_pma_pmp_model_en

    static function bit get_pma_pmp_raw_compare_en();
        check_initialized("get_pma_pmp_raw_compare_en");
        return pma_pmp_raw_compare_en;
    endfunction:get_pma_pmp_raw_compare_en

    static function bit get_pma_pmp_xmr_check_en();
        check_initialized("get_pma_pmp_xmr_check_en");
        return pma_pmp_xmr_check_en;
    endfunction:get_pma_pmp_xmr_check_en

    static function bit get_pma_pmp_undefined_after_tlb_fault();
        check_initialized("get_pma_pmp_undefined_after_tlb_fault");
        return pma_pmp_undefined_after_tlb_fault;
    endfunction:get_pma_pmp_undefined_after_tlb_fault

    static function bit get_hard_xz_check_en();
        check_initialized("get_hard_xz_check_en");
        return hard_xz_check_en;
    endfunction:get_hard_xz_check_en

    static function bit get_trigger_check_en();
        check_initialized("get_trigger_check_en");
        return trigger_check_en;
    endfunction:get_trigger_check_en

    static function bit get_dispatch_issue_seq_en();
        check_initialized("get_dispatch_issue_seq_en");
        return dispatch_issue_seq_en;
    endfunction:get_dispatch_issue_seq_en

    static function bit get_dispatch_issue_nonblocking_en();
        check_initialized("get_dispatch_issue_nonblocking_en");
        return dispatch_issue_nonblocking_en;
    endfunction:get_dispatch_issue_nonblocking_en

    static function int unsigned get_active_seq_no_progress_warn_cycles();
        check_initialized("get_active_seq_no_progress_warn_cycles");
        return active_seq_no_progress_warn_cycles;
    endfunction:get_active_seq_no_progress_warn_cycles

    // 抽象职责：返回向量专用无进展报错阈值；公共及标量调用仍走原getter。
    static function int unsigned get_vec_issue_no_progress_error_cycles();
        check_initialized("get_vec_issue_no_progress_error_cycles");
        return vec_issue_no_progress_error_cycles;
    endfunction:get_vec_issue_no_progress_error_cycles

    static function int unsigned get_dispatch_ready_timeout();
        check_initialized("get_dispatch_ready_timeout");
        return dispatch_ready_timeout;
    endfunction:get_dispatch_ready_timeout

    static function int unsigned get_vec_dispatch_ready_timeout();
        check_initialized("get_vec_dispatch_ready_timeout");
        return vec_dispatch_ready_timeout == 0 ? dispatch_ready_timeout : vec_dispatch_ready_timeout;
    endfunction:get_vec_dispatch_ready_timeout

    static function bit get_redirect_seq_en();
        check_initialized("get_redirect_seq_en");
        return redirect_seq_en;
    endfunction:get_redirect_seq_en

    static function int unsigned get_redirect_drive_timeout();
        check_initialized("get_redirect_drive_timeout");
        return redirect_drive_timeout;
    endfunction:get_redirect_drive_timeout

    static function int unsigned get_redirect_freeze_timeout();
        check_initialized("get_redirect_freeze_timeout");
        return redirect_freeze_timeout;
    endfunction:get_redirect_freeze_timeout

    static function bit get_sta_real_wb_pass_en();
        check_initialized("get_sta_real_wb_pass_en");
        return sta_real_wb_pass_en;
    endfunction:get_sta_real_wb_pass_en

    static function bit get_lsqenq_seq_en();
        check_initialized("get_lsqenq_seq_en");
        return lsqenq_seq_en;
    endfunction:get_lsqenq_seq_en

    static function int unsigned get_lsqenq_ready_timeout();
        check_initialized("get_lsqenq_ready_timeout");
        return lsqenq_ready_timeout;
    endfunction:get_lsqenq_ready_timeout

    static function bit get_lsqcommit_seq_en();
        check_initialized("get_lsqcommit_seq_en");
        return lsqcommit_seq_en;
    endfunction:get_lsqcommit_seq_en

    static function bit get_flushsb_seq_en();
        check_initialized("get_flushsb_seq_en");
        return flushsb_seq_en;
    endfunction:get_flushsb_seq_en

    static function int unsigned get_flushsb_timeout();
        check_initialized("get_flushsb_timeout");
        return flushsb_timeout;
    endfunction:get_flushsb_timeout

    static function int unsigned get_flushsb_request_cycle();
        check_initialized("get_flushsb_request_cycle");
        return flushsb_request_cycle;
    endfunction:get_flushsb_request_cycle

    static function bit get_replay_wait_ptw_en();
        check_initialized("get_replay_wait_ptw_en");
        return replay_wait_ptw_en;
    endfunction:get_replay_wait_ptw_en

    static function int unsigned get_replay_wait_ptw_timeout();
        check_initialized("get_replay_wait_ptw_timeout");
        return replay_wait_ptw_timeout;
    endfunction:get_replay_wait_ptw_timeout

    static function int unsigned get_l2_rsp_delay_small_wt();
        check_initialized("get_l2_rsp_delay_small_wt");
        return l2_rsp_delay_small_wt;
    endfunction:get_l2_rsp_delay_small_wt

    static function int unsigned get_l2_rsp_delay_zero_wt();
        check_initialized("get_l2_rsp_delay_zero_wt");
        return l2_rsp_delay_zero_wt;
    endfunction:get_l2_rsp_delay_zero_wt

    static function int unsigned get_l2_rsp_delay_medium_wt();
        check_initialized("get_l2_rsp_delay_medium_wt");
        return l2_rsp_delay_medium_wt;
    endfunction:get_l2_rsp_delay_medium_wt

    static function int unsigned get_l2_rsp_delay_large_wt();
        check_initialized("get_l2_rsp_delay_large_wt");
        return l2_rsp_delay_large_wt;
    endfunction:get_l2_rsp_delay_large_wt

    static function int unsigned get_uncache_rsp_delay_zero_wt();
        check_initialized("get_uncache_rsp_delay_zero_wt");
        return uncache_rsp_delay_zero_wt;
    endfunction:get_uncache_rsp_delay_zero_wt

    static function int unsigned get_uncache_rsp_delay_small_wt();
        check_initialized("get_uncache_rsp_delay_small_wt");
        return uncache_rsp_delay_small_wt;
    endfunction:get_uncache_rsp_delay_small_wt

    static function int unsigned get_uncache_rsp_delay_medium_wt();
        check_initialized("get_uncache_rsp_delay_medium_wt");
        return uncache_rsp_delay_medium_wt;
    endfunction:get_uncache_rsp_delay_medium_wt

    static function int unsigned get_uncache_rsp_delay_large_wt();
        check_initialized("get_uncache_rsp_delay_large_wt");
        return uncache_rsp_delay_large_wt;
    endfunction:get_uncache_rsp_delay_large_wt

    static function bit get_l2_rsp_reorder_en();
        check_initialized("get_l2_rsp_reorder_en");
        return l2_rsp_reorder_en;
    endfunction:get_l2_rsp_reorder_en



    static function bit get_uncache_rsp_reorder_en();
        check_initialized("get_uncache_rsp_reorder_en");
        return uncache_rsp_reorder_en;
    endfunction:get_uncache_rsp_reorder_en

    static function int unsigned get_l2_grantdata_denied_wt();
        check_initialized("get_l2_grantdata_denied_wt");
        return l2_grantdata_denied_wt;
    endfunction:get_l2_grantdata_denied_wt

    static function int unsigned get_l2_grantdata_corrupt_wt();
        check_initialized("get_l2_grantdata_corrupt_wt");
        return l2_grantdata_corrupt_wt;
    endfunction:get_l2_grantdata_corrupt_wt

    static function int unsigned get_l2_cbo_ack_denied_wt();
        check_initialized("get_l2_cbo_ack_denied_wt");
        return l2_cbo_ack_denied_wt;
    endfunction:get_l2_cbo_ack_denied_wt

    static function int unsigned get_l2_cbo_ack_corrupt_wt();
        check_initialized("get_l2_cbo_ack_corrupt_wt");
        return l2_cbo_ack_corrupt_wt;
    endfunction:get_l2_cbo_ack_corrupt_wt

    static function int unsigned get_uncache_denied_wt();
        check_initialized("get_uncache_denied_wt");
        return uncache_denied_wt;
    endfunction:get_uncache_denied_wt

    static function int unsigned get_uncache_corrupt_wt();
        check_initialized("get_uncache_corrupt_wt");
        return uncache_corrupt_wt;
    endfunction:get_uncache_corrupt_wt

    static function int unsigned get_l2_hint_valid_wt();
        check_initialized("get_l2_hint_valid_wt");
        return l2_hint_valid_wt;
    endfunction:get_l2_hint_valid_wt

    static function bit get_l2_probe_en();
        check_initialized("get_l2_probe_en");
        return l2_probe_en;
    endfunction:get_l2_probe_en

    static function int unsigned get_l2_probe_pre_start_wt();
        check_initialized("get_l2_probe_pre_start_wt");
        return l2_probe_pre_start_wt;
    endfunction:get_l2_probe_pre_start_wt

    static function int unsigned get_l2_probe_count_one_wt();
        check_initialized("get_l2_probe_count_one_wt");
        return l2_probe_count_one_wt;
    endfunction:get_l2_probe_count_one_wt

    static function int unsigned get_l2_probe_count_mid_wt();
        check_initialized("get_l2_probe_count_mid_wt");
        return l2_probe_count_mid_wt;
    endfunction:get_l2_probe_count_mid_wt

    static function int unsigned get_l2_probe_count_large_wt();
        check_initialized("get_l2_probe_count_large_wt");
        return l2_probe_count_large_wt;
    endfunction:get_l2_probe_count_large_wt

    static function int unsigned get_l2_probe_to_b_wt();
        check_initialized("get_l2_probe_to_b_wt");
        return l2_probe_to_b_wt;
    endfunction:get_l2_probe_to_b_wt

    static function bit get_l2tlb_seq_en();
        check_initialized("get_l2tlb_seq_en");
        return l2tlb_seq_en;
    endfunction:get_l2tlb_seq_en

    static function int unsigned get_l2tlb_max_outstanding();
        check_initialized("get_l2tlb_max_outstanding");
        return l2tlb_max_outstanding;
    endfunction:get_l2tlb_max_outstanding

    static function bit get_l2tlb_resp_reorder_en();
        check_initialized("get_l2tlb_resp_reorder_en");
        return l2tlb_resp_reorder_en;
    endfunction:get_l2tlb_resp_reorder_en

    static function int unsigned get_l2tlb_resp_mid_latency();
        check_initialized("get_l2tlb_resp_mid_latency");
        return l2tlb_resp_mid_latency;
    endfunction:get_l2tlb_resp_mid_latency

    static function int unsigned get_l2tlb_resp_long_latency();
        check_initialized("get_l2tlb_resp_long_latency");
        return l2tlb_resp_long_latency;
    endfunction:get_l2tlb_resp_long_latency

    static function int unsigned get_l2tlb_resp_1c_wt();
        check_initialized("get_l2tlb_resp_1c_wt");
        return l2tlb_resp_1c_wt;
    endfunction:get_l2tlb_resp_1c_wt

    static function int unsigned get_l2tlb_resp_mid_wt();
        check_initialized("get_l2tlb_resp_mid_wt");
        return l2tlb_resp_mid_wt;
    endfunction:get_l2tlb_resp_mid_wt

    static function int unsigned get_l2tlb_resp_long_wt();
        check_initialized("get_l2tlb_resp_long_wt");
        return l2tlb_resp_long_wt;
    endfunction:get_l2tlb_resp_long_wt

    static function int unsigned get_l2tlb_idle_stop_cycle();
        check_initialized("get_l2tlb_idle_stop_cycle");
        return l2tlb_idle_stop_cycle;
    endfunction:get_l2tlb_idle_stop_cycle

    static function int unsigned get_l2tlb_ppn_region_random_wt();
        check_initialized("get_l2tlb_ppn_region_random_wt");
        return l2tlb_ppn_region_random_wt;
    endfunction

    static function int signed get_l2tlb_ppn_region_id();
        check_initialized("get_l2tlb_ppn_region_id");
        return l2tlb_ppn_region_id;
    endfunction

    static function bit get_l2tlb_ppn_reuse_en();
        check_initialized("get_l2tlb_ppn_reuse_en");
        return l2tlb_ppn_reuse_en;
    endfunction:get_l2tlb_ppn_reuse_en

    static function int unsigned get_l2tlb_ppn_reuse_history_size();
        check_initialized("get_l2tlb_ppn_reuse_history_size");
        return l2tlb_ppn_reuse_history_size;
    endfunction:get_l2tlb_ppn_reuse_history_size

    static function int unsigned get_l2tlb_ppn_reuse_wt();
        check_initialized("get_l2tlb_ppn_reuse_wt");
        return l2tlb_ppn_reuse_wt;
    endfunction:get_l2tlb_ppn_reuse_wt

endclass:seq_csr_common

`endif
