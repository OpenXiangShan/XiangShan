//=========================================================
//File name    : csr_ctrl_agent_agent_monitor.sv
//Author       : OpenAI_Codex
//Module name  : csr_ctrl_agent_agent_monitor
//Discribution : csr_ctrl_agent_agent_monitor : monitor
//Date         : 2026-04-12
//=========================================================
`ifndef CSR_CTRL_AGENT_AGENT_MONITOR__SV
`define CSR_CTRL_AGENT_AGENT_MONITOR__SV

class csr_ctrl_agent_agent_monitor  extends tcnt_monitor_base#(virtual csr_ctrl_agent_agent_interface,csr_ctrl_agent_agent_cfg,csr_ctrl_agent_agent_xaction);

    `uvm_component_utils(csr_ctrl_agent_agent_monitor)

    extern function new(string name, uvm_component parent);
    extern virtual function void build_phase(uvm_phase phase);
    extern task run_phase(uvm_phase phase);
    extern task mon_data();
endclass:csr_ctrl_agent_agent_monitor

function csr_ctrl_agent_agent_monitor::new(string name, uvm_component parent);
    super.new(name,parent);
endfunction:new

function void csr_ctrl_agent_agent_monitor::build_phase(uvm_phase phase);
    super.build_phase(phase);
endfunction:build_phase

task csr_ctrl_agent_agent_monitor::run_phase(uvm_phase phase);
    super.run_phase(phase);
    this.mon_data();
endtask:run_phase

task csr_ctrl_agent_agent_monitor::mon_data();

    logic [3:0] io_ooo_to_mem_tlbCsr_satp_mode;
    logic [15:0] io_ooo_to_mem_tlbCsr_satp_asid;
    logic [43:0] io_ooo_to_mem_tlbCsr_satp_ppn;
    logic io_ooo_to_mem_tlbCsr_satp_changed;
    logic [3:0] io_ooo_to_mem_tlbCsr_vsatp_mode;
    logic [15:0] io_ooo_to_mem_tlbCsr_vsatp_asid;
    logic [43:0] io_ooo_to_mem_tlbCsr_vsatp_ppn;
    logic io_ooo_to_mem_tlbCsr_vsatp_changed;
    logic [3:0] io_ooo_to_mem_tlbCsr_hgatp_mode;
    logic [15:0] io_ooo_to_mem_tlbCsr_hgatp_vmid;
    logic [43:0] io_ooo_to_mem_tlbCsr_hgatp_ppn;
    logic io_ooo_to_mem_tlbCsr_hgatp_changed;
    logic io_ooo_to_mem_tlbCsr_mbmc_BME;
    logic io_ooo_to_mem_tlbCsr_mbmc_CMODE;
    logic io_ooo_to_mem_tlbCsr_mbmc_BCLEAR;
    logic [57:0] io_ooo_to_mem_tlbCsr_mbmc_BMA;
    logic io_ooo_to_mem_tlbCsr_priv_mxr;
    logic io_ooo_to_mem_tlbCsr_priv_sum;
    logic io_ooo_to_mem_tlbCsr_priv_vmxr;
    logic io_ooo_to_mem_tlbCsr_priv_vsum;
    logic io_ooo_to_mem_tlbCsr_priv_virt;
    logic io_ooo_to_mem_tlbCsr_priv_fenceVirt;
    logic io_ooo_to_mem_tlbCsr_priv_virt_changed;
    logic io_ooo_to_mem_tlbCsr_priv_spvp;
    logic [1:0] io_ooo_to_mem_tlbCsr_priv_imode;
    logic [1:0] io_ooo_to_mem_tlbCsr_priv_dmode;
    logic io_ooo_to_mem_tlbCsr_mPBMTE  ;
    logic io_ooo_to_mem_tlbCsr_hPBMTE  ;
    logic [1:0] io_ooo_to_mem_tlbCsr_pmm_mseccfg;
    logic [1:0] io_ooo_to_mem_tlbCsr_pmm_menvcfg;
    logic [1:0] io_ooo_to_mem_tlbCsr_pmm_henvcfg;
    logic [1:0] io_ooo_to_mem_tlbCsr_pmm_hstatus;
    logic [1:0] io_ooo_to_mem_tlbCsr_pmm_senvcfg;
    logic io_ooo_to_mem_csrCtrl_pf_ctrl_l1I_pf_enable;
    logic io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_enable;
    logic io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_enable;
    logic io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_train_on_hit;
    logic io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_enable_agt;
    logic io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_enable_pht;
    logic [3:0] io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_active_threshold;
    logic [5:0] io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_active_stride;
    logic io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_enable_stride;
    logic io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_store_only;
    logic io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_recv_enable;
    logic io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_pbop_enable;
    logic io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_vbop_enable;
    logic io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_tp_enable;
    logic [9:0] io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_delay_latency;
    logic [21:0] io_ooo_to_mem_csrCtrl_sbuffer_timeout;
    logic io_ooo_to_mem_csrCtrl_ldld_vio_check_enable;
    logic io_ooo_to_mem_csrCtrl_cache_error_enable;
    logic io_ooo_to_mem_csrCtrl_uncache_write_outstanding_enable;
    logic io_ooo_to_mem_csrCtrl_power_down_enable;
    logic io_ooo_to_mem_csrCtrl_flush_l2_enable;
    logic io_ooo_to_mem_csrCtrl_distribute_csr_w_valid;
    logic [11:0] io_ooo_to_mem_csrCtrl_distribute_csr_w_bits_addr;
    logic [63:0] io_ooo_to_mem_csrCtrl_distribute_csr_w_bits_data;
    logic io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_valid;
    logic [1:0] io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_addr;
    logic [1:0] io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_matchType;
    logic io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_select;
    logic [3:0] io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_action;
    logic io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_chain;
    logic [63:0] io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_tdata2;
    logic io_ooo_to_mem_csrCtrl_frontend_trigger_tEnableVec_0;
    logic io_ooo_to_mem_csrCtrl_frontend_trigger_tEnableVec_1;
    logic io_ooo_to_mem_csrCtrl_frontend_trigger_tEnableVec_2;
    logic io_ooo_to_mem_csrCtrl_frontend_trigger_tEnableVec_3;
    logic io_ooo_to_mem_csrCtrl_frontend_trigger_triggerCanRaiseBpExp;
    logic io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_valid;
    logic [1:0] io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_addr;
    logic [1:0] io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_matchType;
    logic io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_select;
    logic [3:0] io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_action;
    logic io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_chain;
    logic io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_store;
    logic io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_load;
    logic [63:0] io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_tdata2;
    logic io_ooo_to_mem_csrCtrl_mem_trigger_tEnableVec_0;
    logic io_ooo_to_mem_csrCtrl_mem_trigger_tEnableVec_1;
    logic io_ooo_to_mem_csrCtrl_mem_trigger_tEnableVec_2;
    logic io_ooo_to_mem_csrCtrl_mem_trigger_tEnableVec_3;
    logic io_ooo_to_mem_csrCtrl_mem_trigger_triggerCanRaiseBpExp;
    logic io_ooo_to_mem_csrCtrl_fsIsOff;

    logic io_ooo_to_mem_csrCtrl_bp_ctrl_btb_enable;
    logic io_ooo_to_mem_csrCtrl_bp_ctrl_ras_enable;
    logic io_ooo_to_mem_csrCtrl_bp_ctrl_sc_enable;
    logic io_ooo_to_mem_csrCtrl_bp_ctrl_tage_enable;
    logic io_ooo_to_mem_csrCtrl_bp_ctrl_ubtb_enable;
    logic io_ooo_to_mem_csrCtrl_frontend_trigger_debugMode;
    logic io_ooo_to_mem_csrCtrl_hd_misalign_ld_enable;
    logic io_ooo_to_mem_csrCtrl_hd_misalign_st_enable;
    logic io_ooo_to_mem_csrCtrl_mem_trigger_debugMode;
    logic io_ooo_to_mem_tlbCsr_priv_debug;
    csr_ctrl_agent_agent_xaction  mon_tr;
    memblock_sync_pkg::dispatch_raw_csr_t raw_csr;
    // 中文注释：该值型事件保留真实 distribute CSR write，不在 monitor 中解释
    // pmpcfg/pmaaddr 地址。PMA/PMP model 以 sample 顺序消费，避免 sequence 预测值
    // 直接改写参考表。
    memblock_sync_pkg::dispatch_raw_pma_pmp_csr_write_t raw_pma_pmp_csr_write;
    bit [memblock_sync_pkg::MEMBLOCK_CSR_FULL_PAYLOAD_BITS-1:0] full_csr_payload;
    // 中文注释：逐拍runtime CSR payload baseline，只由本monitor维护。
    // reset清valid；post-reset每拍更新，独立于semantic raw capture gate。
    memblock_sync_pkg::dispatch_raw_csr_t last_runtime_csr;
    bit has_last_runtime_csr;
    bit runtime_payload_changed;
    longint unsigned current_sample_seq;
    longint unsigned reset_epoch;
    int unsigned reset_wait_sample_count;
    int unsigned control_reset_epoch;
    bit control_reset_ack_sample;

    last_runtime_csr = memblock_sync_pkg::make_empty_raw_csr();
    has_last_runtime_csr = 1'b0;
    reset_wait_sample_count = 0;
    while(1) begin
        @this.vif.mon_mp.mon_cb;
        io_ooo_to_mem_tlbCsr_satp_mode = this.vif.mon_mp.mon_cb.io_ooo_to_mem_tlbCsr_satp_mode;
        io_ooo_to_mem_tlbCsr_satp_asid = this.vif.mon_mp.mon_cb.io_ooo_to_mem_tlbCsr_satp_asid;
        io_ooo_to_mem_tlbCsr_satp_ppn = this.vif.mon_mp.mon_cb.io_ooo_to_mem_tlbCsr_satp_ppn;
        io_ooo_to_mem_tlbCsr_satp_changed = this.vif.mon_mp.mon_cb.io_ooo_to_mem_tlbCsr_satp_changed;
        io_ooo_to_mem_tlbCsr_vsatp_mode = this.vif.mon_mp.mon_cb.io_ooo_to_mem_tlbCsr_vsatp_mode;
        io_ooo_to_mem_tlbCsr_vsatp_asid = this.vif.mon_mp.mon_cb.io_ooo_to_mem_tlbCsr_vsatp_asid;
        io_ooo_to_mem_tlbCsr_vsatp_ppn = this.vif.mon_mp.mon_cb.io_ooo_to_mem_tlbCsr_vsatp_ppn;
        io_ooo_to_mem_tlbCsr_vsatp_changed = this.vif.mon_mp.mon_cb.io_ooo_to_mem_tlbCsr_vsatp_changed;
        io_ooo_to_mem_tlbCsr_hgatp_mode = this.vif.mon_mp.mon_cb.io_ooo_to_mem_tlbCsr_hgatp_mode;
        io_ooo_to_mem_tlbCsr_hgatp_vmid = this.vif.mon_mp.mon_cb.io_ooo_to_mem_tlbCsr_hgatp_vmid;
        io_ooo_to_mem_tlbCsr_hgatp_ppn = this.vif.mon_mp.mon_cb.io_ooo_to_mem_tlbCsr_hgatp_ppn;
        io_ooo_to_mem_tlbCsr_hgatp_changed = this.vif.mon_mp.mon_cb.io_ooo_to_mem_tlbCsr_hgatp_changed;
        io_ooo_to_mem_tlbCsr_mbmc_BME = this.vif.mon_mp.mon_cb.io_ooo_to_mem_tlbCsr_mbmc_BME;
        io_ooo_to_mem_tlbCsr_mbmc_CMODE = this.vif.mon_mp.mon_cb.io_ooo_to_mem_tlbCsr_mbmc_CMODE;
        io_ooo_to_mem_tlbCsr_mbmc_BCLEAR = this.vif.mon_mp.mon_cb.io_ooo_to_mem_tlbCsr_mbmc_BCLEAR;
        io_ooo_to_mem_tlbCsr_mbmc_BMA = this.vif.mon_mp.mon_cb.io_ooo_to_mem_tlbCsr_mbmc_BMA;
        io_ooo_to_mem_tlbCsr_priv_mxr = this.vif.mon_mp.mon_cb.io_ooo_to_mem_tlbCsr_priv_mxr;
        io_ooo_to_mem_tlbCsr_priv_sum = this.vif.mon_mp.mon_cb.io_ooo_to_mem_tlbCsr_priv_sum;
        io_ooo_to_mem_tlbCsr_priv_vmxr = this.vif.mon_mp.mon_cb.io_ooo_to_mem_tlbCsr_priv_vmxr;
        io_ooo_to_mem_tlbCsr_priv_vsum = this.vif.mon_mp.mon_cb.io_ooo_to_mem_tlbCsr_priv_vsum;
        io_ooo_to_mem_tlbCsr_priv_virt = this.vif.mon_mp.mon_cb.io_ooo_to_mem_tlbCsr_priv_virt;
        io_ooo_to_mem_tlbCsr_priv_fenceVirt = this.vif.mon_mp.mon_cb.io_ooo_to_mem_tlbCsr_priv_fenceVirt;
        io_ooo_to_mem_tlbCsr_priv_virt_changed = this.vif.mon_mp.mon_cb.io_ooo_to_mem_tlbCsr_priv_virt_changed;
        io_ooo_to_mem_tlbCsr_priv_spvp = this.vif.mon_mp.mon_cb.io_ooo_to_mem_tlbCsr_priv_spvp;
        io_ooo_to_mem_tlbCsr_priv_imode = this.vif.mon_mp.mon_cb.io_ooo_to_mem_tlbCsr_priv_imode;
        io_ooo_to_mem_tlbCsr_priv_dmode = this.vif.mon_mp.mon_cb.io_ooo_to_mem_tlbCsr_priv_dmode;
        io_ooo_to_mem_tlbCsr_mPBMTE = this.vif.mon_mp.mon_cb.io_ooo_to_mem_tlbCsr_mPBMTE;
        io_ooo_to_mem_tlbCsr_hPBMTE = this.vif.mon_mp.mon_cb.io_ooo_to_mem_tlbCsr_hPBMTE;
        io_ooo_to_mem_tlbCsr_pmm_mseccfg = this.vif.mon_mp.mon_cb.io_ooo_to_mem_tlbCsr_pmm_mseccfg;
        io_ooo_to_mem_tlbCsr_pmm_menvcfg = this.vif.mon_mp.mon_cb.io_ooo_to_mem_tlbCsr_pmm_menvcfg;
        io_ooo_to_mem_tlbCsr_pmm_henvcfg = this.vif.mon_mp.mon_cb.io_ooo_to_mem_tlbCsr_pmm_henvcfg;
        io_ooo_to_mem_tlbCsr_pmm_hstatus = this.vif.mon_mp.mon_cb.io_ooo_to_mem_tlbCsr_pmm_hstatus;
        io_ooo_to_mem_tlbCsr_pmm_senvcfg = this.vif.mon_mp.mon_cb.io_ooo_to_mem_tlbCsr_pmm_senvcfg;
        io_ooo_to_mem_csrCtrl_pf_ctrl_l1I_pf_enable = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_pf_ctrl_l1I_pf_enable;
        io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_enable = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_enable;
        io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_enable = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_enable;
        io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_train_on_hit = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_train_on_hit;
        io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_enable_agt = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_enable_agt;
        io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_enable_pht = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_enable_pht;
        io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_active_threshold = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_active_threshold;
        io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_active_stride = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_active_stride;
        io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_enable_stride = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_enable_stride;
        io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_store_only = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_store_only;
        io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_recv_enable = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_recv_enable;
        io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_pbop_enable = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_pbop_enable;
        io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_vbop_enable = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_vbop_enable;
        io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_tp_enable = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_tp_enable;
        io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_delay_latency = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_delay_latency;
        io_ooo_to_mem_csrCtrl_sbuffer_timeout = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_sbuffer_timeout;
        io_ooo_to_mem_csrCtrl_ldld_vio_check_enable = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_ldld_vio_check_enable;
        io_ooo_to_mem_csrCtrl_cache_error_enable = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_cache_error_enable;
        io_ooo_to_mem_csrCtrl_uncache_write_outstanding_enable = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_uncache_write_outstanding_enable;
        io_ooo_to_mem_csrCtrl_power_down_enable = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_power_down_enable;
        io_ooo_to_mem_csrCtrl_flush_l2_enable = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_flush_l2_enable;
        io_ooo_to_mem_csrCtrl_distribute_csr_w_valid = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_distribute_csr_w_valid;
        io_ooo_to_mem_csrCtrl_distribute_csr_w_bits_addr = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_distribute_csr_w_bits_addr;
        io_ooo_to_mem_csrCtrl_distribute_csr_w_bits_data = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_distribute_csr_w_bits_data;
        io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_valid = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_valid;
        io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_addr = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_addr;
        io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_matchType = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_matchType;
        io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_select = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_select;
        io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_action = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_action;
        io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_chain = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_chain;
        io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_tdata2 = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_tdata2;
        io_ooo_to_mem_csrCtrl_frontend_trigger_tEnableVec_0 = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_frontend_trigger_tEnableVec_0;
        io_ooo_to_mem_csrCtrl_frontend_trigger_tEnableVec_1 = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_frontend_trigger_tEnableVec_1;
        io_ooo_to_mem_csrCtrl_frontend_trigger_tEnableVec_2 = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_frontend_trigger_tEnableVec_2;
        io_ooo_to_mem_csrCtrl_frontend_trigger_tEnableVec_3 = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_frontend_trigger_tEnableVec_3;
        io_ooo_to_mem_csrCtrl_frontend_trigger_triggerCanRaiseBpExp = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_frontend_trigger_triggerCanRaiseBpExp;
        io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_valid = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_valid;
        io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_addr = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_addr;
        io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_matchType = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_matchType;
        io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_select = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_select;
        io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_action = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_action;
        io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_chain = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_chain;
        io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_store = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_store;
        io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_load = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_load;
        io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_tdata2 = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_tdata2;
        io_ooo_to_mem_csrCtrl_mem_trigger_tEnableVec_0 = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_mem_trigger_tEnableVec_0;
        io_ooo_to_mem_csrCtrl_mem_trigger_tEnableVec_1 = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_mem_trigger_tEnableVec_1;
        io_ooo_to_mem_csrCtrl_mem_trigger_tEnableVec_2 = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_mem_trigger_tEnableVec_2;
        io_ooo_to_mem_csrCtrl_mem_trigger_tEnableVec_3 = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_mem_trigger_tEnableVec_3;
        io_ooo_to_mem_csrCtrl_mem_trigger_triggerCanRaiseBpExp = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_mem_trigger_triggerCanRaiseBpExp;
        io_ooo_to_mem_csrCtrl_fsIsOff = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_fsIsOff;

        io_ooo_to_mem_csrCtrl_bp_ctrl_btb_enable = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_bp_ctrl_btb_enable;
        io_ooo_to_mem_csrCtrl_bp_ctrl_ras_enable = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_bp_ctrl_ras_enable;
        io_ooo_to_mem_csrCtrl_bp_ctrl_sc_enable = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_bp_ctrl_sc_enable;
        io_ooo_to_mem_csrCtrl_bp_ctrl_tage_enable = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_bp_ctrl_tage_enable;
        io_ooo_to_mem_csrCtrl_bp_ctrl_ubtb_enable = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_bp_ctrl_ubtb_enable;
        io_ooo_to_mem_csrCtrl_frontend_trigger_debugMode = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_frontend_trigger_debugMode;
        io_ooo_to_mem_csrCtrl_hd_misalign_ld_enable = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_hd_misalign_ld_enable;
        io_ooo_to_mem_csrCtrl_hd_misalign_st_enable = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_hd_misalign_st_enable;
        io_ooo_to_mem_csrCtrl_mem_trigger_debugMode = this.vif.mon_mp.mon_cb.io_ooo_to_mem_csrCtrl_mem_trigger_debugMode;
        io_ooo_to_mem_tlbCsr_priv_debug = this.vif.mon_mp.mon_cb.io_ooo_to_mem_tlbCsr_priv_debug;

        if(this.cfg.xz_sw==tcnt_dec_base::ON && this.vif.rst_n==1'b1 &&
           memblock_sync_pkg::reset_backend_done==1'b1 &&
           !memblock_sync_pkg::l2tlb_reset_active()) begin
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_tlbCsr_satp_mode,io_ooo_to_mem_tlbCsr_satp_mode,4);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_tlbCsr_satp_asid,io_ooo_to_mem_tlbCsr_satp_asid,16);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_tlbCsr_satp_ppn,io_ooo_to_mem_tlbCsr_satp_ppn,44);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_tlbCsr_satp_changed,io_ooo_to_mem_tlbCsr_satp_changed,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_tlbCsr_vsatp_mode,io_ooo_to_mem_tlbCsr_vsatp_mode,4);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_tlbCsr_vsatp_asid,io_ooo_to_mem_tlbCsr_vsatp_asid,16);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_tlbCsr_vsatp_ppn,io_ooo_to_mem_tlbCsr_vsatp_ppn,44);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_tlbCsr_vsatp_changed,io_ooo_to_mem_tlbCsr_vsatp_changed,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_tlbCsr_hgatp_mode,io_ooo_to_mem_tlbCsr_hgatp_mode,4);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_tlbCsr_hgatp_vmid,io_ooo_to_mem_tlbCsr_hgatp_vmid,16);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_tlbCsr_hgatp_ppn,io_ooo_to_mem_tlbCsr_hgatp_ppn,44);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_tlbCsr_hgatp_changed,io_ooo_to_mem_tlbCsr_hgatp_changed,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_tlbCsr_mbmc_BME,io_ooo_to_mem_tlbCsr_mbmc_BME,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_tlbCsr_mbmc_CMODE,io_ooo_to_mem_tlbCsr_mbmc_CMODE,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_tlbCsr_mbmc_BCLEAR,io_ooo_to_mem_tlbCsr_mbmc_BCLEAR,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_tlbCsr_mbmc_BMA,io_ooo_to_mem_tlbCsr_mbmc_BMA,58);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_tlbCsr_priv_mxr,io_ooo_to_mem_tlbCsr_priv_mxr,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_tlbCsr_priv_sum,io_ooo_to_mem_tlbCsr_priv_sum,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_tlbCsr_priv_vmxr,io_ooo_to_mem_tlbCsr_priv_vmxr,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_tlbCsr_priv_vsum,io_ooo_to_mem_tlbCsr_priv_vsum,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_tlbCsr_priv_virt,io_ooo_to_mem_tlbCsr_priv_virt,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_tlbCsr_priv_fenceVirt,io_ooo_to_mem_tlbCsr_priv_fenceVirt,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_tlbCsr_priv_virt_changed,io_ooo_to_mem_tlbCsr_priv_virt_changed,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_tlbCsr_priv_spvp,io_ooo_to_mem_tlbCsr_priv_spvp,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_tlbCsr_priv_imode,io_ooo_to_mem_tlbCsr_priv_imode,2);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_tlbCsr_priv_dmode,io_ooo_to_mem_tlbCsr_priv_dmode,2);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_tlbCsr_mPBMTE,io_ooo_to_mem_tlbCsr_mPBMTE,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_tlbCsr_hPBMTE,io_ooo_to_mem_tlbCsr_hPBMTE,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_tlbCsr_pmm_mseccfg,io_ooo_to_mem_tlbCsr_pmm_mseccfg,2);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_tlbCsr_pmm_menvcfg,io_ooo_to_mem_tlbCsr_pmm_menvcfg,2);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_tlbCsr_pmm_henvcfg,io_ooo_to_mem_tlbCsr_pmm_henvcfg,2);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_tlbCsr_pmm_hstatus,io_ooo_to_mem_tlbCsr_pmm_hstatus,2);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_tlbCsr_pmm_senvcfg,io_ooo_to_mem_tlbCsr_pmm_senvcfg,2);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_pf_ctrl_l1I_pf_enable,io_ooo_to_mem_csrCtrl_pf_ctrl_l1I_pf_enable,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_enable,io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_enable,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_enable,io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_enable,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_train_on_hit,io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_train_on_hit,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_enable_agt,io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_enable_agt,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_enable_pht,io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_enable_pht,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_active_threshold,io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_active_threshold,4);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_active_stride,io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_active_stride,6);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_enable_stride,io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_enable_stride,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_store_only,io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_store_only,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_recv_enable,io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_recv_enable,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_pbop_enable,io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_pbop_enable,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_vbop_enable,io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_vbop_enable,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_tp_enable,io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_tp_enable,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_delay_latency,io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_delay_latency,10);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_sbuffer_timeout,io_ooo_to_mem_csrCtrl_sbuffer_timeout,22);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_ldld_vio_check_enable,io_ooo_to_mem_csrCtrl_ldld_vio_check_enable,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_cache_error_enable,io_ooo_to_mem_csrCtrl_cache_error_enable,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_uncache_write_outstanding_enable,io_ooo_to_mem_csrCtrl_uncache_write_outstanding_enable,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_power_down_enable,io_ooo_to_mem_csrCtrl_power_down_enable,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_flush_l2_enable,io_ooo_to_mem_csrCtrl_flush_l2_enable,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_distribute_csr_w_valid,io_ooo_to_mem_csrCtrl_distribute_csr_w_valid,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_distribute_csr_w_bits_addr,io_ooo_to_mem_csrCtrl_distribute_csr_w_bits_addr,12);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_distribute_csr_w_bits_data,io_ooo_to_mem_csrCtrl_distribute_csr_w_bits_data,64);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_valid,io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_valid,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_addr,io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_addr,2);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_matchType,io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_matchType,2);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_select,io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_select,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_action,io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_action,4);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_chain,io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_chain,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_tdata2,io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_tdata2,64);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_frontend_trigger_tEnableVec_0,io_ooo_to_mem_csrCtrl_frontend_trigger_tEnableVec_0,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_frontend_trigger_tEnableVec_1,io_ooo_to_mem_csrCtrl_frontend_trigger_tEnableVec_1,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_frontend_trigger_tEnableVec_2,io_ooo_to_mem_csrCtrl_frontend_trigger_tEnableVec_2,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_frontend_trigger_tEnableVec_3,io_ooo_to_mem_csrCtrl_frontend_trigger_tEnableVec_3,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_frontend_trigger_triggerCanRaiseBpExp,io_ooo_to_mem_csrCtrl_frontend_trigger_triggerCanRaiseBpExp,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_valid,io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_valid,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_addr,io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_addr,2);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_matchType,io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_matchType,2);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_select,io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_select,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_action,io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_action,4);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_chain,io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_chain,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_store,io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_store,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_load,io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_load,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_tdata2,io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_tdata2,64);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_mem_trigger_tEnableVec_0,io_ooo_to_mem_csrCtrl_mem_trigger_tEnableVec_0,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_mem_trigger_tEnableVec_1,io_ooo_to_mem_csrCtrl_mem_trigger_tEnableVec_1,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_mem_trigger_tEnableVec_2,io_ooo_to_mem_csrCtrl_mem_trigger_tEnableVec_2,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_mem_trigger_tEnableVec_3,io_ooo_to_mem_csrCtrl_mem_trigger_tEnableVec_3,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_mem_trigger_triggerCanRaiseBpExp,io_ooo_to_mem_csrCtrl_mem_trigger_triggerCanRaiseBpExp,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_fsIsOff,io_ooo_to_mem_csrCtrl_fsIsOff,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_hd_misalign_ld_enable,io_ooo_to_mem_csrCtrl_hd_misalign_ld_enable,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_csrCtrl_hd_misalign_st_enable,io_ooo_to_mem_csrCtrl_hd_misalign_st_enable,1);
            `TCNT_CHECK_SIG_XZ(io_ooo_to_mem_tlbCsr_priv_debug,io_ooo_to_mem_tlbCsr_priv_debug,1);

        end
        if (this.vif.rst_n!=1'b1 || memblock_sync_pkg::reset_backend_done!=1'b1) begin
            // CSR monitor owns publication of the shared L2TLB reset boundary.
            // Direct owners consume the frozen epoch later; they do not infer
            // reset from their local queue or a stale sequence item.
            memblock_sync_pkg::reset_cache_error_control();
            memblock_sync_pkg::begin_l2tlb_runtime_reset();
            reset_epoch = memblock_sync_pkg::get_l2tlb_current_reset_epoch();
            memblock_sync_pkg::reset_l2tlb_csr_runtime_state(reset_epoch);
            reset_wait_sample_count = 0;
            has_last_runtime_csr = 1'b0;
            last_runtime_csr = memblock_sync_pkg::make_empty_raw_csr();
        end
        if(this.vif.rst_n==1'b1 && memblock_sync_pkg::reset_backend_done==1'b1) begin
            if (memblock_sync_pkg::l2tlb_reset_active()) begin
                reset_wait_sample_count++;
                if (reset_wait_sample_count >
                    `MEMBLOCK_L2TLB_RESET_WATCHDOG_MAX_SAMPLES) begin
                    `uvm_fatal(get_type_name(),
                               $sformatf("L2TLB reset coordinator watchdog expired epoch=%0d count=%0d ack=0x%0h required=0x%0h",
                                         memblock_sync_pkg::get_l2tlb_current_reset_epoch(),
                                         reset_wait_sample_count,
                                         memblock_sync_pkg::l2tlb_runtime_reset_ack_mask,
                                         memblock_sync_pkg::l2tlb_runtime_reset_required_ack_mask))
                end
            end
            memblock_sync_pkg::end_l2tlb_runtime_reset();
            if (!memblock_sync_pkg::l2tlb_reset_active()) begin
            reset_wait_sample_count = 0;
            // CSR monitor is the sole writer of the DUT global sample. All
            // other same-edge producers anchor to this value and only peek.
            current_sample_seq = memblock_sync_pkg::advance_dut_global_sample($time);
            memblock_sync_pkg::publish_cache_error_control(
                current_sample_seq, memblock_sync_pkg::get_l2tlb_current_reset_epoch(),
                io_ooo_to_mem_csrCtrl_cache_error_enable);
            raw_csr = memblock_sync_pkg::make_empty_raw_csr();
            raw_csr.valid             = 1'b1;
            raw_csr.satp_mode         = io_ooo_to_mem_tlbCsr_satp_mode;
            raw_csr.satp_asid         = io_ooo_to_mem_tlbCsr_satp_asid;
            raw_csr.satp_ppn          = io_ooo_to_mem_tlbCsr_satp_ppn;
            raw_csr.satp_changed      = io_ooo_to_mem_tlbCsr_satp_changed;
            raw_csr.vsatp_mode        = io_ooo_to_mem_tlbCsr_vsatp_mode;
            raw_csr.vsatp_asid        = io_ooo_to_mem_tlbCsr_vsatp_asid;
            raw_csr.vsatp_ppn         = io_ooo_to_mem_tlbCsr_vsatp_ppn;
            raw_csr.vsatp_changed     = io_ooo_to_mem_tlbCsr_vsatp_changed;
            raw_csr.hgatp_mode        = io_ooo_to_mem_tlbCsr_hgatp_mode;
            raw_csr.hgatp_vmid        = io_ooo_to_mem_tlbCsr_hgatp_vmid;
            raw_csr.hgatp_ppn         = io_ooo_to_mem_tlbCsr_hgatp_ppn;
            raw_csr.hgatp_changed     = io_ooo_to_mem_tlbCsr_hgatp_changed;
            raw_csr.priv_mxr          = io_ooo_to_mem_tlbCsr_priv_mxr;
            raw_csr.priv_sum          = io_ooo_to_mem_tlbCsr_priv_sum;
            raw_csr.priv_vmxr         = io_ooo_to_mem_tlbCsr_priv_vmxr;
            raw_csr.priv_vsum         = io_ooo_to_mem_tlbCsr_priv_vsum;
            `ifdef MEMBLOCK_UT
            if (io_ooo_to_mem_tlbCsr_priv_fenceVirt !== io_ooo_to_mem_tlbCsr_priv_virt) begin
                `uvm_fatal("CSR_CURRENT_V", "sampled fenceVirt/current V differs from dvirt in the no-MPRV framework")
            end
            `endif
            raw_csr.priv_virt         = io_ooo_to_mem_tlbCsr_priv_virt;
            raw_csr.priv_fence_virt   = io_ooo_to_mem_tlbCsr_priv_fenceVirt;
            raw_csr.priv_virt_changed = io_ooo_to_mem_tlbCsr_priv_virt_changed;
            raw_csr.priv_spvp         = io_ooo_to_mem_tlbCsr_priv_spvp;
            raw_csr.pmm_mseccfg = io_ooo_to_mem_tlbCsr_pmm_mseccfg;
            raw_csr.pmm_menvcfg = io_ooo_to_mem_tlbCsr_pmm_menvcfg;
            raw_csr.pmm_henvcfg = io_ooo_to_mem_tlbCsr_pmm_henvcfg;
            raw_csr.pmm_hstatus = io_ooo_to_mem_tlbCsr_pmm_hstatus;
            raw_csr.pmm_senvcfg = io_ooo_to_mem_tlbCsr_pmm_senvcfg;

            raw_csr.priv_imode        = io_ooo_to_mem_tlbCsr_priv_imode;
            raw_csr.priv_dmode        = io_ooo_to_mem_tlbCsr_priv_dmode;
            raw_csr.hd_misalign_ld_enable = io_ooo_to_mem_csrCtrl_hd_misalign_ld_enable;
            raw_csr.hd_misalign_st_enable = io_ooo_to_mem_csrCtrl_hd_misalign_st_enable;
            raw_csr.priv_debug        = io_ooo_to_mem_tlbCsr_priv_debug;
            raw_csr.m_pbmt_en         = io_ooo_to_mem_tlbCsr_mPBMTE;
            raw_csr.h_pbmt_en         = io_ooo_to_mem_tlbCsr_hPBMTE;
            raw_csr.cycle             = $time;
            full_csr_payload = {
                io_ooo_to_mem_tlbCsr_satp_mode,
                io_ooo_to_mem_tlbCsr_satp_asid,
                io_ooo_to_mem_tlbCsr_satp_ppn,
                io_ooo_to_mem_tlbCsr_satp_changed,
                io_ooo_to_mem_tlbCsr_vsatp_mode,
                io_ooo_to_mem_tlbCsr_vsatp_asid,
                io_ooo_to_mem_tlbCsr_vsatp_ppn,
                io_ooo_to_mem_tlbCsr_vsatp_changed,
                io_ooo_to_mem_tlbCsr_hgatp_mode,
                io_ooo_to_mem_tlbCsr_hgatp_vmid,
                io_ooo_to_mem_tlbCsr_hgatp_ppn,
                io_ooo_to_mem_tlbCsr_hgatp_changed,
                io_ooo_to_mem_tlbCsr_mbmc_BME,
                io_ooo_to_mem_tlbCsr_mbmc_CMODE,
                io_ooo_to_mem_tlbCsr_mbmc_BCLEAR,
                io_ooo_to_mem_tlbCsr_mbmc_BMA,
                io_ooo_to_mem_tlbCsr_priv_mxr,
                io_ooo_to_mem_tlbCsr_priv_sum,
                io_ooo_to_mem_tlbCsr_priv_vmxr,
                io_ooo_to_mem_tlbCsr_priv_vsum,
                io_ooo_to_mem_tlbCsr_priv_virt,
                io_ooo_to_mem_tlbCsr_priv_fenceVirt,
                io_ooo_to_mem_tlbCsr_priv_virt_changed,
                io_ooo_to_mem_tlbCsr_priv_spvp,
                io_ooo_to_mem_tlbCsr_priv_imode,
                io_ooo_to_mem_tlbCsr_priv_dmode,
                io_ooo_to_mem_tlbCsr_mPBMTE,
                io_ooo_to_mem_tlbCsr_hPBMTE,
                io_ooo_to_mem_tlbCsr_pmm_mseccfg,
                io_ooo_to_mem_tlbCsr_pmm_menvcfg,
                io_ooo_to_mem_tlbCsr_pmm_henvcfg,
                io_ooo_to_mem_tlbCsr_pmm_hstatus,
                io_ooo_to_mem_tlbCsr_pmm_senvcfg,
                io_ooo_to_mem_csrCtrl_pf_ctrl_l1I_pf_enable,
                io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_enable,
                io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_enable,
                io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_train_on_hit,
                io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_enable_agt,
                io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_enable_pht,
                io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_active_threshold,
                io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_active_stride,
                io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_enable_stride,
                io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_store_only,
                io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_recv_enable,
                io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_pbop_enable,
                io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_vbop_enable,
                io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_delay_latency,
                io_ooo_to_mem_csrCtrl_sbuffer_timeout,
                io_ooo_to_mem_csrCtrl_ldld_vio_check_enable,
                io_ooo_to_mem_csrCtrl_cache_error_enable,
                io_ooo_to_mem_csrCtrl_uncache_write_outstanding_enable,
                io_ooo_to_mem_csrCtrl_power_down_enable,
                io_ooo_to_mem_csrCtrl_flush_l2_enable,
                io_ooo_to_mem_csrCtrl_distribute_csr_w_valid,
                io_ooo_to_mem_csrCtrl_distribute_csr_w_bits_addr,
                io_ooo_to_mem_csrCtrl_distribute_csr_w_bits_data,
                io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_valid,
                io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_addr,
                io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_matchType,
                io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_select,
                io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_action,
                io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_chain,
                io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_tdata2,
                io_ooo_to_mem_csrCtrl_frontend_trigger_tEnableVec_0,
                io_ooo_to_mem_csrCtrl_frontend_trigger_tEnableVec_1,
                io_ooo_to_mem_csrCtrl_frontend_trigger_tEnableVec_2,
                io_ooo_to_mem_csrCtrl_frontend_trigger_tEnableVec_3,
                io_ooo_to_mem_csrCtrl_frontend_trigger_triggerCanRaiseBpExp,
                io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_valid,
                io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_addr,
                io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_matchType,
                io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_select,
                io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_action,
                io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_chain,
                io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_store,
                io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_load,
                io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_tdata2,
                io_ooo_to_mem_csrCtrl_mem_trigger_tEnableVec_0,
                io_ooo_to_mem_csrCtrl_mem_trigger_tEnableVec_1,
                io_ooo_to_mem_csrCtrl_mem_trigger_tEnableVec_2,
                io_ooo_to_mem_csrCtrl_mem_trigger_tEnableVec_3,
                io_ooo_to_mem_csrCtrl_mem_trigger_triggerCanRaiseBpExp,
                io_ooo_to_mem_csrCtrl_fsIsOff,
                io_ooo_to_mem_csrCtrl_bp_ctrl_btb_enable,
                io_ooo_to_mem_csrCtrl_bp_ctrl_ras_enable,
                io_ooo_to_mem_csrCtrl_bp_ctrl_sc_enable,
                io_ooo_to_mem_csrCtrl_bp_ctrl_tage_enable,
                io_ooo_to_mem_csrCtrl_bp_ctrl_ubtb_enable,
                io_ooo_to_mem_csrCtrl_frontend_trigger_debugMode,
                io_ooo_to_mem_csrCtrl_hd_misalign_ld_enable,
                io_ooo_to_mem_csrCtrl_hd_misalign_st_enable,
                io_ooo_to_mem_csrCtrl_mem_trigger_debugMode,
                io_ooo_to_mem_tlbCsr_priv_debug
            };
            memblock_sync_pkg::publish_csr_full_snapshot(full_csr_payload,
                                                          current_sample_seq,
                                                          $time);

            // 中文注释：当前 control epoch 的第一拍只确认 CSR monitor 已采到
            // post-reset payload；ready 后下一拍才允许发布 runtime snapshot，防止旧
            // latest 在 service 创建 token 前成为伪 baseline。
            control_reset_ack_sample =
                memblock_sync_pkg::control_csr_monitor_reset_ack_needed(control_reset_epoch);
            if (control_reset_ack_sample) begin
                memblock_sync_pkg::ack_control_csr_monitor_reset(control_reset_epoch);
            end else begin
                runtime_payload_changed =
                    !has_last_runtime_csr ||
                    memblock_sync_pkg::raw_csr_payload_changed(last_runtime_csr, raw_csr);
                memblock_sync_pkg::publish_runtime_csr_snapshot(raw_csr,
                                                                 runtime_payload_changed);
            end
            // History is written every sample, including an unchanged CSR
            // payload, because the DUT consumes a fixed C-2 snapshot.
            memblock_sync_pkg::publish_l2tlb_csr_history(raw_csr,
                                                         current_sample_seq);
            if (io_ooo_to_mem_csrCtrl_distribute_csr_w_valid === 1'b1) begin
                if (!memblock_sync_pkg::publish_raw_pma_pmp_csr_write_observation(
                        io_ooo_to_mem_csrCtrl_distribute_csr_w_bits_addr,
                        io_ooo_to_mem_csrCtrl_distribute_csr_w_bits_data,
                        current_sample_seq, $time, this)) begin
                    continue;
                end
            end
            // 中文注释：SFENCE/HFENCE 的 stage 解释必须使用该 fence 同拍的
            // CSR，而不能在 adapter drain 时读取 latest。该发布独立于 semantic
            // raw capture gate，晚到的同拍 fence 会由同步包补齐 context。
            memblock_sync_pkg::publish_l2tlb_sfence_csr_context(
                raw_csr,
                current_sample_seq,
                memblock_sync_pkg::get_l2tlb_current_reset_epoch(),
                $time);
            // Only translation-context changes invalidate the L2TLB filter.
            // Runtime permission/debug/misalign snapshots remain observable
            // metadata and must not become an implicit flush event.
            if (raw_csr.satp_changed || raw_csr.vsatp_changed ||
                raw_csr.hgatp_changed || raw_csr.priv_virt_changed) begin
                memblock_sync_pkg::note_l2tlb_flush_event(
                    $time, memblock_sync_pkg::MEMBLOCK_L2TLB_REASON_CSR);
            end
            memblock_sync_pkg::mark_l2tlb_sample_producer_done(
                current_sample_seq, 2'b01);
            if (memblock_sync_pkg::dispatch_monitor_capture_en) begin
                memblock_sync_pkg::push_raw_csr(raw_csr);
            end
            last_runtime_csr = raw_csr;
            has_last_runtime_csr = 1'b1;
            end
        end
        //if(xxxTODOxxx==1'b1) begin
        //    mon_tr = csr_ctrl_agent_agent_xaction::type_id::create("mon_tr");
        //    mon_tr.io_ooo_to_mem_tlbCsr_satp_mode = io_ooo_to_mem_tlbCsr_satp_mode;
        //    mon_tr.io_ooo_to_mem_tlbCsr_satp_asid = io_ooo_to_mem_tlbCsr_satp_asid;
        //    mon_tr.io_ooo_to_mem_tlbCsr_satp_ppn = io_ooo_to_mem_tlbCsr_satp_ppn;
        //    mon_tr.io_ooo_to_mem_tlbCsr_satp_changed = io_ooo_to_mem_tlbCsr_satp_changed;
        //    mon_tr.io_ooo_to_mem_tlbCsr_vsatp_mode = io_ooo_to_mem_tlbCsr_vsatp_mode;
        //    mon_tr.io_ooo_to_mem_tlbCsr_vsatp_asid = io_ooo_to_mem_tlbCsr_vsatp_asid;
        //    mon_tr.io_ooo_to_mem_tlbCsr_vsatp_ppn = io_ooo_to_mem_tlbCsr_vsatp_ppn;
        //    mon_tr.io_ooo_to_mem_tlbCsr_vsatp_changed = io_ooo_to_mem_tlbCsr_vsatp_changed;
        //    mon_tr.io_ooo_to_mem_tlbCsr_hgatp_mode = io_ooo_to_mem_tlbCsr_hgatp_mode;
        //    mon_tr.io_ooo_to_mem_tlbCsr_hgatp_vmid = io_ooo_to_mem_tlbCsr_hgatp_vmid;
        //    mon_tr.io_ooo_to_mem_tlbCsr_hgatp_ppn = io_ooo_to_mem_tlbCsr_hgatp_ppn;
        //    mon_tr.io_ooo_to_mem_tlbCsr_hgatp_changed = io_ooo_to_mem_tlbCsr_hgatp_changed;
        //    mon_tr.io_ooo_to_mem_tlbCsr_mbmc_BME = io_ooo_to_mem_tlbCsr_mbmc_BME;
        //    mon_tr.io_ooo_to_mem_tlbCsr_mbmc_CMODE = io_ooo_to_mem_tlbCsr_mbmc_CMODE;
        //    mon_tr.io_ooo_to_mem_tlbCsr_mbmc_BCLEAR = io_ooo_to_mem_tlbCsr_mbmc_BCLEAR;
        //    mon_tr.io_ooo_to_mem_tlbCsr_mbmc_BMA = io_ooo_to_mem_tlbCsr_mbmc_BMA;
        //    mon_tr.io_ooo_to_mem_tlbCsr_priv_mxr = io_ooo_to_mem_tlbCsr_priv_mxr;
        //    mon_tr.io_ooo_to_mem_tlbCsr_priv_sum = io_ooo_to_mem_tlbCsr_priv_sum;
        //    mon_tr.io_ooo_to_mem_tlbCsr_priv_vmxr = io_ooo_to_mem_tlbCsr_priv_vmxr;
        //    mon_tr.io_ooo_to_mem_tlbCsr_priv_vsum = io_ooo_to_mem_tlbCsr_priv_vsum;
        //    mon_tr.io_ooo_to_mem_tlbCsr_priv_virt = io_ooo_to_mem_tlbCsr_priv_virt;
        //    mon_tr.io_ooo_to_mem_tlbCsr_priv_fenceVirt = io_ooo_to_mem_tlbCsr_priv_fenceVirt;
        //    mon_tr.io_ooo_to_mem_tlbCsr_priv_virt_changed = io_ooo_to_mem_tlbCsr_priv_virt_changed;
        //    mon_tr.io_ooo_to_mem_tlbCsr_priv_spvp = io_ooo_to_mem_tlbCsr_priv_spvp;
        //    mon_tr.io_ooo_to_mem_tlbCsr_priv_imode = io_ooo_to_mem_tlbCsr_priv_imode;
        //    mon_tr.io_ooo_to_mem_tlbCsr_priv_dmode = io_ooo_to_mem_tlbCsr_priv_dmode;
        //    mon_tr.io_ooo_to_mem_tlbCsr_mPBMTE = io_ooo_to_mem_tlbCsr_mPBMTE;
        //    mon_tr.io_ooo_to_mem_tlbCsr_hPBMTE = io_ooo_to_mem_tlbCsr_hPBMTE;
        //    mon_tr.io_ooo_to_mem_tlbCsr_pmm_mseccfg = io_ooo_to_mem_tlbCsr_pmm_mseccfg;
        //    mon_tr.io_ooo_to_mem_tlbCsr_pmm_menvcfg = io_ooo_to_mem_tlbCsr_pmm_menvcfg;
        //    mon_tr.io_ooo_to_mem_tlbCsr_pmm_henvcfg = io_ooo_to_mem_tlbCsr_pmm_henvcfg;
        //    mon_tr.io_ooo_to_mem_tlbCsr_pmm_hstatus = io_ooo_to_mem_tlbCsr_pmm_hstatus;
        //    mon_tr.io_ooo_to_mem_tlbCsr_pmm_senvcfg = io_ooo_to_mem_tlbCsr_pmm_senvcfg;
        //    mon_tr.io_ooo_to_mem_csrCtrl_pf_ctrl_l1I_pf_enable = io_ooo_to_mem_csrCtrl_pf_ctrl_l1I_pf_enable;
        //    mon_tr.io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_enable = io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_enable;
        //    mon_tr.io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_enable = io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_enable;
        //    mon_tr.io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_train_on_hit = io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_train_on_hit;
        //    mon_tr.io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_enable_agt = io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_enable_agt;
        //    mon_tr.io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_enable_pht = io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_enable_pht;
        //    mon_tr.io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_active_threshold = io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_active_threshold;
        //    mon_tr.io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_active_stride = io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_active_stride;
        //    mon_tr.io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_enable_stride = io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_enable_stride;
        //    mon_tr.io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_store_only = io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_store_only;
        //    mon_tr.io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_recv_enable = io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_recv_enable;
        //    mon_tr.io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_pbop_enable = io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_pbop_enable;
        //    mon_tr.io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_vbop_enable = io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_vbop_enable;
        //    mon_tr.io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_tp_enable = io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_tp_enable;
        //    mon_tr.io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_delay_latency = io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_delay_latency;
        //    mon_tr.io_ooo_to_mem_csrCtrl_sbuffer_timeout = io_ooo_to_mem_csrCtrl_sbuffer_timeout;
        //    mon_tr.io_ooo_to_mem_csrCtrl_ldld_vio_check_enable = io_ooo_to_mem_csrCtrl_ldld_vio_check_enable;
        //    mon_tr.io_ooo_to_mem_csrCtrl_cache_error_enable = io_ooo_to_mem_csrCtrl_cache_error_enable;
        //    mon_tr.io_ooo_to_mem_csrCtrl_uncache_write_outstanding_enable = io_ooo_to_mem_csrCtrl_uncache_write_outstanding_enable;
        //    mon_tr.io_ooo_to_mem_csrCtrl_power_down_enable = io_ooo_to_mem_csrCtrl_power_down_enable;
        //    mon_tr.io_ooo_to_mem_csrCtrl_flush_l2_enable = io_ooo_to_mem_csrCtrl_flush_l2_enable;
        //    mon_tr.io_ooo_to_mem_csrCtrl_distribute_csr_w_valid = io_ooo_to_mem_csrCtrl_distribute_csr_w_valid;
        //    mon_tr.io_ooo_to_mem_csrCtrl_distribute_csr_w_bits_addr = io_ooo_to_mem_csrCtrl_distribute_csr_w_bits_addr;
        //    mon_tr.io_ooo_to_mem_csrCtrl_distribute_csr_w_bits_data = io_ooo_to_mem_csrCtrl_distribute_csr_w_bits_data;
        //    mon_tr.io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_valid = io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_valid;
        //    mon_tr.io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_addr = io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_addr;
        //    mon_tr.io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_matchType = io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_matchType;
        //    mon_tr.io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_select = io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_select;
        //    mon_tr.io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_action = io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_action;
        //    mon_tr.io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_chain = io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_chain;
        //    mon_tr.io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_tdata2 = io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_tdata2;
        //    mon_tr.io_ooo_to_mem_csrCtrl_frontend_trigger_tEnableVec_0 = io_ooo_to_mem_csrCtrl_frontend_trigger_tEnableVec_0;
        //    mon_tr.io_ooo_to_mem_csrCtrl_frontend_trigger_tEnableVec_1 = io_ooo_to_mem_csrCtrl_frontend_trigger_tEnableVec_1;
        //    mon_tr.io_ooo_to_mem_csrCtrl_frontend_trigger_tEnableVec_2 = io_ooo_to_mem_csrCtrl_frontend_trigger_tEnableVec_2;
        //    mon_tr.io_ooo_to_mem_csrCtrl_frontend_trigger_tEnableVec_3 = io_ooo_to_mem_csrCtrl_frontend_trigger_tEnableVec_3;
        //    mon_tr.io_ooo_to_mem_csrCtrl_frontend_trigger_triggerCanRaiseBpExp = io_ooo_to_mem_csrCtrl_frontend_trigger_triggerCanRaiseBpExp;
        //    mon_tr.io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_valid = io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_valid;
        //    mon_tr.io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_addr = io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_addr;
        //    mon_tr.io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_matchType = io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_matchType;
        //    mon_tr.io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_select = io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_select;
        //    mon_tr.io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_action = io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_action;
        //    mon_tr.io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_chain = io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_chain;
        //    mon_tr.io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_store = io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_store;
        //    mon_tr.io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_load = io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_load;
        //    mon_tr.io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_tdata2 = io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_tdata2;
        //    mon_tr.io_ooo_to_mem_csrCtrl_mem_trigger_tEnableVec_0 = io_ooo_to_mem_csrCtrl_mem_trigger_tEnableVec_0;
        //    mon_tr.io_ooo_to_mem_csrCtrl_mem_trigger_tEnableVec_1 = io_ooo_to_mem_csrCtrl_mem_trigger_tEnableVec_1;
        //    mon_tr.io_ooo_to_mem_csrCtrl_mem_trigger_tEnableVec_2 = io_ooo_to_mem_csrCtrl_mem_trigger_tEnableVec_2;
        //    mon_tr.io_ooo_to_mem_csrCtrl_mem_trigger_tEnableVec_3 = io_ooo_to_mem_csrCtrl_mem_trigger_tEnableVec_3;
        //    mon_tr.io_ooo_to_mem_csrCtrl_mem_trigger_triggerCanRaiseBpExp = io_ooo_to_mem_csrCtrl_mem_trigger_triggerCanRaiseBpExp;
        //    mon_tr.io_ooo_to_mem_csrCtrl_fsIsOff = io_ooo_to_mem_csrCtrl_fsIsOff;

        //    mon_tr.channel_id = this.cfg.channel_id;
        //    mon_tr.unpack();
        //    this.mon_item_port.write(mon_tr);
        //end
    end
endtask:mon_data

`endif
