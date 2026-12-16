# V2 20261210 最新 DUT 接口适配及信号矩阵

## 1. 权威输入与范围

2026-12-16 在 `mem_ut_uvm_v2` 上核对外部 V2 仓库 `/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/RTL/XiangShan_latest_v2_20261210`，提交 `f2145ad6dd8cd2568711123c28ea5859ef1a60f6`。以 `build/rtl/filelist.f`、`build/rtl/MemBlock.sv` 及其子模块为准。

DUT入口为 `mem_ut/ver/ut/memblock/tb/dut_inst.sv`；总connect入口为 `tb/memblock_connect.sv`，另由 `tb/top_tb.sv` 展开前端桥、CMO 和可选 DCacheCtrl 探针。三个变化agent为LSQ commit、CSR control及integer WB，不新增agent。

新增17端口：pendingPtrNext flag/value、priv_fenceVirt，LDA0异常位0,1,2,8,9,10,11,12,14,16,17,18,20,22。旧端口无删除/改名/位宽变化。

语义及边界见 [本轮适配方案](../../../plan/test_framework/plan/do/memblock_v2_latest_dut_adapt_plan_20261210.md)。fenceVirt是当前V；当前无MPRV框架约束它等于访存dvirt。LDA0完整24位进入既有raw异常处理，物理能力掩码与真实端口同步，结果检查保持。

## 2. 逐agent逐信号矩阵

以下按源码字面连接与实际vif读写生成；clock/rst_n构造参数不属于transaction。只计活跃代码，不计注释。top-level agent的MEMBLOCK_UT分支优先读取force方向；复杂结构单独标明。没有driver驱动的DUT output为合理例外。矩阵为静态证据，不能替代编译器解析宏分支和时序验证。

### backendToTopBypass_agent_agent

- interface：`mem_ut/ver/ut/memblock/agent/backendToTopBypass_agent_agent/src/backendToTopBypass_agent_agent_interface.sv`。
- xaction：`mem_ut/ver/ut/memblock/agent/backendToTopBypass_agent_agent/src/backendToTopBypass_agent_agent_xaction.sv`。
- connect：`mem_ut/ver/ut/memblock/tb/backendToTopBypass_agent_connect.sv`。
- monitor：`mem_ut/ver/ut/memblock/agent/backendToTopBypass_agent_agent/src/backendToTopBypass_agent_agent_monitor.sv`。
- driver：`mem_ut/ver/ut/memblock/agent/backendToTopBypass_agent_agent/src/backendToTopBypass_agent_agent_driver.sv`。

| 信号 | 位宽/维度 | interface方向 | transaction字段 | connect | connect方向/对象 | monitor采集 | driver驱动 |
|---|---|---|---|---|---|---|---|
| io_ooo_to_mem_backendToTopBypass_cpuCriticalError | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_backendToTopBypass_cpuHalted | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_backendToTopBypass_msiAck | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |

### fence_agent_agent

- interface：`mem_ut/ver/ut/memblock/agent/fence_agent_agent/src/fence_agent_agent_interface.sv`。
- xaction：`mem_ut/ver/ut/memblock/agent/fence_agent_agent/src/fence_agent_agent_xaction.sv`。
- connect：`mem_ut/ver/ut/memblock/tb/fence_agent_connect.sv`。
- monitor：`mem_ut/ver/ut/memblock/agent/fence_agent_agent/src/fence_agent_agent_monitor.sv`。
- driver：`mem_ut/ver/ut/memblock/agent/fence_agent_agent/src/fence_agent_agent_driver.sv`。

| 信号 | 位宽/维度 | interface方向 | transaction字段 | connect | connect方向/对象 | monitor采集 | driver驱动 |
|---|---|---|---|---|---|---|---|
| io_ooo_to_mem_sfence_valid | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_sfence_bits_rs1 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_sfence_bits_rs2 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_sfence_bits_addr | [49:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_sfence_bits_id | [15:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_sfence_bits_hv | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_sfence_bits_hg | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_sfence_bits_flushPipe | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |

### csr_ctrl_agent_agent

- interface：`mem_ut/ver/ut/memblock/agent/csr_ctrl_agent_agent/src/csr_ctrl_agent_agent_interface.sv`。
- xaction：`mem_ut/ver/ut/memblock/agent/csr_ctrl_agent_agent/src/csr_ctrl_agent_agent_xaction.sv`。
- connect：`mem_ut/ver/ut/memblock/tb/csr_ctrl_agent_connect.sv`。
- monitor：`mem_ut/ver/ut/memblock/agent/csr_ctrl_agent_agent/src/csr_ctrl_agent_agent_monitor.sv`。
- driver：`mem_ut/ver/ut/memblock/agent/csr_ctrl_agent_agent/src/csr_ctrl_agent_agent_driver.sv`。

| 信号 | 位宽/维度 | interface方向 | transaction字段 | connect | connect方向/对象 | monitor采集 | driver驱动 |
|---|---|---|---|---|---|---|---|
| io_ooo_to_mem_tlbCsr_satp_mode | [3:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_tlbCsr_satp_asid | [15:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_tlbCsr_satp_ppn | [43:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_tlbCsr_satp_changed | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_tlbCsr_vsatp_mode | [3:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_tlbCsr_vsatp_asid | [15:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_tlbCsr_vsatp_ppn | [43:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_tlbCsr_vsatp_changed | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_tlbCsr_hgatp_mode | [3:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_tlbCsr_hgatp_vmid | [15:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_tlbCsr_hgatp_ppn | [43:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_tlbCsr_hgatp_changed | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_tlbCsr_mbmc_BME | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_tlbCsr_mbmc_CMODE | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_tlbCsr_mbmc_BCLEAR | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_tlbCsr_mbmc_BMA | [57:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_tlbCsr_priv_mxr | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_tlbCsr_priv_sum | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_tlbCsr_priv_vmxr | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_tlbCsr_priv_vsum | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_tlbCsr_priv_virt | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_tlbCsr_priv_fenceVirt | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_tlbCsr_priv_virt_changed | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_tlbCsr_priv_spvp | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_tlbCsr_priv_imode | [1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_tlbCsr_priv_dmode | [1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_tlbCsr_mPBMTE | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_tlbCsr_hPBMTE | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_tlbCsr_pmm_mseccfg | [1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_tlbCsr_pmm_menvcfg | [1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_tlbCsr_pmm_henvcfg | [1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_tlbCsr_pmm_hstatus | [1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_tlbCsr_pmm_senvcfg | [1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_pf_ctrl_l1I_pf_enable | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_enable | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_enable | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_train_on_hit | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_enable_agt | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_enable_pht | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_active_threshold | [3:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_active_stride | [5:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_pf_ctrl_l1D_pf_enable_stride | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_store_only | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_recv_enable | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_pbop_enable | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_vbop_enable | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_tp_enable | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_pf_ctrl_l2_pf_delay_latency | [9:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_sbuffer_timeout | [21:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_ldld_vio_check_enable | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_cache_error_enable | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_uncache_write_outstanding_enable | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_power_down_enable | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_flush_l2_enable | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_distribute_csr_w_valid | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_distribute_csr_w_bits_addr | [11:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_distribute_csr_w_bits_data | [63:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_valid | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_addr | [1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_matchType | [1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_select | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_action | [3:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_chain | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_frontend_trigger_tUpdate_bits_tdata_tdata2 | [63:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_frontend_trigger_tEnableVec_0 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_frontend_trigger_tEnableVec_1 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_frontend_trigger_tEnableVec_2 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_frontend_trigger_tEnableVec_3 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_frontend_trigger_triggerCanRaiseBpExp | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_valid | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_addr | [1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_matchType | [1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_select | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_action | [3:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_chain | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_store | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_load | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_tdata2 | [63:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_mem_trigger_tEnableVec_0 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_mem_trigger_tEnableVec_1 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_mem_trigger_tEnableVec_2 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_mem_trigger_tEnableVec_3 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_mem_trigger_triggerCanRaiseBpExp | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_fsIsOff | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_bp_ctrl_btb_enable | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_bp_ctrl_ras_enable | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_bp_ctrl_sc_enable | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_bp_ctrl_tage_enable | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_bp_ctrl_ubtb_enable | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_frontend_trigger_debugMode | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_hd_misalign_ld_enable | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_hd_misalign_st_enable | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_csrCtrl_mem_trigger_debugMode | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_tlbCsr_priv_debug | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |

### lsqcommit_agent_agent

- interface：`mem_ut/ver/ut/memblock/agent/lsqcommit_agent_agent/src/lsqcommit_agent_agent_interface.sv`。
- xaction：`mem_ut/ver/ut/memblock/agent/lsqcommit_agent_agent/src/lsqcommit_agent_agent_xaction.sv`。
- connect：`mem_ut/ver/ut/memblock/tb/lsqcommit_agent_connect.sv`。
- monitor：`mem_ut/ver/ut/memblock/agent/lsqcommit_agent_agent/src/lsqcommit_agent_agent_monitor.sv`。
- driver：`mem_ut/ver/ut/memblock/agent/lsqcommit_agent_agent/src/lsqcommit_agent_agent_driver.sv`。

| 信号 | 位宽/维度 | interface方向 | transaction字段 | connect | connect方向/对象 | monitor采集 | driver驱动 |
|---|---|---|---|---|---|---|---|
| io_ooo_to_mem_lsqio_pendingPtr_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_lsqio_pendingPtrNext_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_lsqio_pendingPtr_value | [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_lsqio_pendingPtrNext_value | [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_flushSb | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_lsqio_pendingMMIOld | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_lsqio_pendingst | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_lsqio_scommit | [3:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_isStoreException | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |

### lsqenq_agent_agent

- interface：`mem_ut/ver/ut/memblock/agent/lsqenq_agent_agent/src/lsqenq_agent_agent_interface.sv`。
- xaction：`mem_ut/ver/ut/memblock/agent/lsqenq_agent_agent/src/lsqenq_agent_agent_xaction.sv`。
- connect：`mem_ut/ver/ut/memblock/tb/lsqenq_agent_connect.sv`。
- monitor：`mem_ut/ver/ut/memblock/agent/lsqenq_agent_agent/src/lsqenq_agent_agent_monitor.sv`。
- driver：`mem_ut/ver/ut/memblock/agent/lsqenq_agent_agent/src/lsqenq_agent_agent_driver.sv`。

| 信号 | 位宽/维度 | interface方向 | transaction字段 | connect | connect方向/对象 | monitor采集 | driver驱动 |
|---|---|---|---|---|---|---|---|
| io_ooo_to_mem_enqLsq_needAlloc_0 | [1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_needAlloc_1 | [1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_needAlloc_2 | [1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_needAlloc_3 | [1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_needAlloc_4 | [1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_needAlloc_5 | [1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_0_valid | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_0_bits_fuType | [`MEMBLOCK_DUT_FUTYPE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_0_bits_uopIdx | [`MEMBLOCK_DUT_UOP_IDX_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_0_bits_robIdx_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_0_bits_robIdx_value | [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_0_bits_lqIdx_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_0_bits_lqIdx_value | [`MEMBLOCK_DUT_LQ_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_0_bits_sqIdx_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_0_bits_sqIdx_value | [`MEMBLOCK_DUT_SQ_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_0_bits_numLsElem | [`MEMBLOCK_DUT_NUM_LS_ELEM_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_1_valid | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_1_bits_fuType | [`MEMBLOCK_DUT_FUTYPE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_1_bits_uopIdx | [`MEMBLOCK_DUT_UOP_IDX_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_1_bits_robIdx_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_1_bits_robIdx_value | [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_1_bits_lqIdx_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_1_bits_lqIdx_value | [`MEMBLOCK_DUT_LQ_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_1_bits_sqIdx_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_1_bits_sqIdx_value | [`MEMBLOCK_DUT_SQ_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_1_bits_numLsElem | [`MEMBLOCK_DUT_NUM_LS_ELEM_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_2_valid | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_2_bits_fuType | [`MEMBLOCK_DUT_FUTYPE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_2_bits_uopIdx | [`MEMBLOCK_DUT_UOP_IDX_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_2_bits_robIdx_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_2_bits_robIdx_value | [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_2_bits_lqIdx_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_2_bits_lqIdx_value | [`MEMBLOCK_DUT_LQ_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_2_bits_sqIdx_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_2_bits_sqIdx_value | [`MEMBLOCK_DUT_SQ_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_2_bits_numLsElem | [`MEMBLOCK_DUT_NUM_LS_ELEM_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_3_valid | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_3_bits_fuType | [`MEMBLOCK_DUT_FUTYPE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_3_bits_uopIdx | [`MEMBLOCK_DUT_UOP_IDX_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_3_bits_robIdx_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_3_bits_robIdx_value | [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_3_bits_lqIdx_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_3_bits_lqIdx_value | [`MEMBLOCK_DUT_LQ_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_3_bits_sqIdx_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_3_bits_sqIdx_value | [`MEMBLOCK_DUT_SQ_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_3_bits_numLsElem | [`MEMBLOCK_DUT_NUM_LS_ELEM_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_4_valid | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_4_bits_fuType | [`MEMBLOCK_DUT_FUTYPE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_4_bits_uopIdx | [`MEMBLOCK_DUT_UOP_IDX_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_4_bits_robIdx_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_4_bits_robIdx_value | [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_4_bits_lqIdx_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_4_bits_lqIdx_value | [`MEMBLOCK_DUT_LQ_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_4_bits_sqIdx_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_4_bits_sqIdx_value | [`MEMBLOCK_DUT_SQ_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_4_bits_numLsElem | [`MEMBLOCK_DUT_NUM_LS_ELEM_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_5_valid | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_5_bits_fuType | [`MEMBLOCK_DUT_FUTYPE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_5_bits_uopIdx | [`MEMBLOCK_DUT_UOP_IDX_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_5_bits_robIdx_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_5_bits_robIdx_value | [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_5_bits_lqIdx_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_5_bits_lqIdx_value | [`MEMBLOCK_DUT_LQ_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_5_bits_sqIdx_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_5_bits_sqIdx_value | [`MEMBLOCK_DUT_SQ_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_5_bits_numLsElem | [`MEMBLOCK_DUT_NUM_LS_ELEM_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_0_bits_exceptionVec_0 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_0_bits_exceptionVec_1 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_0_bits_exceptionVec_10 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_0_bits_exceptionVec_11 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_0_bits_exceptionVec_12 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_0_bits_exceptionVec_13 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_0_bits_exceptionVec_14 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_0_bits_exceptionVec_15 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_0_bits_exceptionVec_16 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_0_bits_exceptionVec_17 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_0_bits_exceptionVec_18 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_0_bits_exceptionVec_19 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_0_bits_exceptionVec_2 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_0_bits_exceptionVec_20 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_0_bits_exceptionVec_21 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_0_bits_exceptionVec_22 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_0_bits_exceptionVec_23 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_0_bits_exceptionVec_3 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_0_bits_exceptionVec_4 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_0_bits_exceptionVec_5 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_0_bits_exceptionVec_6 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_0_bits_exceptionVec_7 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_0_bits_exceptionVec_8 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_0_bits_exceptionVec_9 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_0_bits_flushPipe | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_0_bits_fuOpType | [8:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_0_bits_lastUop | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_0_bits_trigger | [3:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_1_bits_exceptionVec_0 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_1_bits_exceptionVec_1 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_1_bits_exceptionVec_10 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_1_bits_exceptionVec_11 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_1_bits_exceptionVec_12 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_1_bits_exceptionVec_13 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_1_bits_exceptionVec_14 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_1_bits_exceptionVec_15 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_1_bits_exceptionVec_16 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_1_bits_exceptionVec_17 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_1_bits_exceptionVec_18 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_1_bits_exceptionVec_19 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_1_bits_exceptionVec_2 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_1_bits_exceptionVec_20 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_1_bits_exceptionVec_21 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_1_bits_exceptionVec_22 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_1_bits_exceptionVec_23 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_1_bits_exceptionVec_3 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_1_bits_exceptionVec_4 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_1_bits_exceptionVec_5 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_1_bits_exceptionVec_6 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_1_bits_exceptionVec_7 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_1_bits_exceptionVec_8 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_1_bits_exceptionVec_9 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_1_bits_flushPipe | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_1_bits_fuOpType | [8:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_1_bits_lastUop | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_1_bits_trigger | [3:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_2_bits_exceptionVec_0 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_2_bits_exceptionVec_1 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_2_bits_exceptionVec_10 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_2_bits_exceptionVec_11 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_2_bits_exceptionVec_12 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_2_bits_exceptionVec_13 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_2_bits_exceptionVec_14 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_2_bits_exceptionVec_15 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_2_bits_exceptionVec_16 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_2_bits_exceptionVec_17 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_2_bits_exceptionVec_18 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_2_bits_exceptionVec_19 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_2_bits_exceptionVec_2 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_2_bits_exceptionVec_20 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_2_bits_exceptionVec_21 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_2_bits_exceptionVec_22 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_2_bits_exceptionVec_23 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_2_bits_exceptionVec_3 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_2_bits_exceptionVec_4 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_2_bits_exceptionVec_5 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_2_bits_exceptionVec_6 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_2_bits_exceptionVec_7 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_2_bits_exceptionVec_8 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_2_bits_exceptionVec_9 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_2_bits_flushPipe | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_2_bits_fuOpType | [8:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_2_bits_lastUop | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_2_bits_trigger | [3:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_3_bits_exceptionVec_0 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_3_bits_exceptionVec_1 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_3_bits_exceptionVec_10 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_3_bits_exceptionVec_11 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_3_bits_exceptionVec_12 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_3_bits_exceptionVec_13 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_3_bits_exceptionVec_14 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_3_bits_exceptionVec_15 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_3_bits_exceptionVec_16 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_3_bits_exceptionVec_17 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_3_bits_exceptionVec_18 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_3_bits_exceptionVec_19 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_3_bits_exceptionVec_2 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_3_bits_exceptionVec_20 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_3_bits_exceptionVec_21 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_3_bits_exceptionVec_22 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_3_bits_exceptionVec_23 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_3_bits_exceptionVec_3 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_3_bits_exceptionVec_4 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_3_bits_exceptionVec_5 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_3_bits_exceptionVec_6 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_3_bits_exceptionVec_7 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_3_bits_exceptionVec_8 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_3_bits_exceptionVec_9 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_3_bits_flushPipe | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_3_bits_fuOpType | [8:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_3_bits_lastUop | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_3_bits_trigger | [3:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_4_bits_exceptionVec_0 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_4_bits_exceptionVec_1 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_4_bits_exceptionVec_10 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_4_bits_exceptionVec_11 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_4_bits_exceptionVec_12 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_4_bits_exceptionVec_13 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_4_bits_exceptionVec_14 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_4_bits_exceptionVec_15 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_4_bits_exceptionVec_16 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_4_bits_exceptionVec_17 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_4_bits_exceptionVec_18 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_4_bits_exceptionVec_19 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_4_bits_exceptionVec_2 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_4_bits_exceptionVec_20 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_4_bits_exceptionVec_21 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_4_bits_exceptionVec_22 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_4_bits_exceptionVec_23 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_4_bits_exceptionVec_3 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_4_bits_exceptionVec_4 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_4_bits_exceptionVec_5 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_4_bits_exceptionVec_6 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_4_bits_exceptionVec_7 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_4_bits_exceptionVec_8 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_4_bits_exceptionVec_9 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_4_bits_flushPipe | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_4_bits_fuOpType | [8:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_4_bits_lastUop | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_4_bits_trigger | [3:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_5_bits_exceptionVec_0 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_5_bits_exceptionVec_1 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_5_bits_exceptionVec_10 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_5_bits_exceptionVec_11 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_5_bits_exceptionVec_12 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_5_bits_exceptionVec_13 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_5_bits_exceptionVec_14 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_5_bits_exceptionVec_15 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_5_bits_exceptionVec_16 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_5_bits_exceptionVec_17 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_5_bits_exceptionVec_18 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_5_bits_exceptionVec_19 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_5_bits_exceptionVec_2 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_5_bits_exceptionVec_20 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_5_bits_exceptionVec_21 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_5_bits_exceptionVec_22 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_5_bits_exceptionVec_23 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_5_bits_exceptionVec_3 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_5_bits_exceptionVec_4 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_5_bits_exceptionVec_5 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_5_bits_exceptionVec_6 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_5_bits_exceptionVec_7 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_5_bits_exceptionVec_8 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_5_bits_exceptionVec_9 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_5_bits_flushPipe | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_5_bits_fuOpType | [8:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_5_bits_lastUop | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_enqLsq_req_5_bits_trigger | [3:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |

### lintsissue_agent_agent

- interface：`mem_ut/ver/ut/memblock/agent/lintsissue_agent_agent/src/lintsissue_agent_agent_interface.sv`。
- xaction：`mem_ut/ver/ut/memblock/agent/lintsissue_agent_agent/src/lintsissue_agent_agent_xaction.sv`。
- connect：`mem_ut/ver/ut/memblock/tb/lintsissue_agent_connect.sv`。
- monitor：`mem_ut/ver/ut/memblock/agent/lintsissue_agent_agent/src/lintsissue_agent_agent_monitor.sv`。
- driver：`mem_ut/ver/ut/memblock/agent/lintsissue_agent_agent/src/lintsissue_agent_agent_driver.sv`。

| 信号 | 位宽/维度 | interface方向 | transaction字段 | connect | connect方向/对象 | monitor采集 | driver驱动 |
|---|---|---|---|---|---|---|---|
| io_ooo_to_mem_issueLda_0_bits_src_0 | [63:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_0_bits_uop_fpWen | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_0_bits_uop_ftqOffset | [`MEMBLOCK_DUT_FTQ_OFFSET_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_0_bits_uop_ftqPtr_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_0_bits_uop_ftqPtr_value | [`MEMBLOCK_DUT_FTQ_PTR_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_0_bits_uop_fuOpType | [8:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_0_bits_uop_imm | [31:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_0_bits_uop_loadWaitBit | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_0_bits_uop_loadWaitStrict | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_0_bits_uop_lqIdx_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_0_bits_uop_lqIdx_value | [`MEMBLOCK_DUT_LQ_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_0_bits_uop_pc | [49:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_0_bits_uop_pdest | [7:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_0_bits_uop_preDecodeInfo_isRVC | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_0_bits_uop_rfWen | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_0_bits_uop_robIdx_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_0_bits_uop_robIdx_value | [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_0_bits_uop_sqIdx_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_0_bits_uop_sqIdx_value | [`MEMBLOCK_DUT_SQ_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_0_bits_uop_storeSetHit | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_0_bits_uop_waitForRobIdx_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_0_bits_uop_waitForRobIdx_value | [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_0_ready | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_ooo_to_mem_issueLda_0_valid | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_1_bits_src_0 | [63:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_1_bits_uop_fpWen | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_1_bits_uop_ftqOffset | [`MEMBLOCK_DUT_FTQ_OFFSET_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_1_bits_uop_ftqPtr_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_1_bits_uop_ftqPtr_value | [`MEMBLOCK_DUT_FTQ_PTR_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_1_bits_uop_fuOpType | [8:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_1_bits_uop_imm | [31:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_1_bits_uop_loadWaitBit | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_1_bits_uop_loadWaitStrict | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_1_bits_uop_lqIdx_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_1_bits_uop_lqIdx_value | [`MEMBLOCK_DUT_LQ_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_1_bits_uop_pc | [49:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_1_bits_uop_pdest | [7:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_1_bits_uop_preDecodeInfo_isRVC | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_1_bits_uop_rfWen | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_1_bits_uop_robIdx_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_1_bits_uop_robIdx_value | [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_1_bits_uop_sqIdx_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_1_bits_uop_sqIdx_value | [`MEMBLOCK_DUT_SQ_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_1_bits_uop_storeSetHit | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_1_bits_uop_waitForRobIdx_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_1_bits_uop_waitForRobIdx_value | [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_1_ready | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_ooo_to_mem_issueLda_1_valid | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_2_bits_src_0 | [63:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_2_bits_uop_fpWen | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_2_bits_uop_ftqOffset | [`MEMBLOCK_DUT_FTQ_OFFSET_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_2_bits_uop_ftqPtr_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_2_bits_uop_ftqPtr_value | [`MEMBLOCK_DUT_FTQ_PTR_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_2_bits_uop_fuOpType | [8:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_2_bits_uop_imm | [31:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_2_bits_uop_loadWaitBit | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_2_bits_uop_loadWaitStrict | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_2_bits_uop_lqIdx_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_2_bits_uop_lqIdx_value | [`MEMBLOCK_DUT_LQ_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_2_bits_uop_pc | [49:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_2_bits_uop_pdest | [7:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_2_bits_uop_preDecodeInfo_isRVC | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_2_bits_uop_rfWen | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_2_bits_uop_robIdx_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_2_bits_uop_robIdx_value | [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_2_bits_uop_sqIdx_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_2_bits_uop_sqIdx_value | [`MEMBLOCK_DUT_SQ_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_2_bits_uop_storeSetHit | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_2_bits_uop_waitForRobIdx_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_2_bits_uop_waitForRobIdx_value | [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueLda_2_ready | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_ooo_to_mem_issueLda_2_valid | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueSta_0_bits_src_0 | [63:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueSta_0_bits_uop_fuOpType | [8:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueSta_0_bits_uop_fuType | [`MEMBLOCK_DUT_FUTYPE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueSta_0_bits_uop_imm | [31:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueSta_0_bits_uop_pdest | [7:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueSta_0_bits_uop_rfWen | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueSta_0_bits_uop_robIdx_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueSta_0_bits_uop_robIdx_value | [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueSta_0_bits_uop_sqIdx_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueSta_0_bits_uop_sqIdx_value | [`MEMBLOCK_DUT_SQ_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueSta_0_ready | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_ooo_to_mem_issueSta_0_valid | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueSta_1_bits_src_0 | [63:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueSta_1_bits_uop_fuOpType | [8:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueSta_1_bits_uop_fuType | [`MEMBLOCK_DUT_FUTYPE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueSta_1_bits_uop_imm | [31:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueSta_1_bits_uop_pdest | [7:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueSta_1_bits_uop_rfWen | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueSta_1_bits_uop_robIdx_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueSta_1_bits_uop_robIdx_value | [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueSta_1_bits_uop_sqIdx_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueSta_1_bits_uop_sqIdx_value | [`MEMBLOCK_DUT_SQ_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueSta_1_ready | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_ooo_to_mem_issueSta_1_valid | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueStd_0_bits_src_0 | [63:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueStd_0_bits_uop_fuOpType | [8:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueStd_0_bits_uop_fuType | [`MEMBLOCK_DUT_FUTYPE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueStd_0_bits_uop_robIdx_value | [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueStd_0_bits_uop_sqIdx_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueStd_0_bits_uop_sqIdx_value | [`MEMBLOCK_DUT_SQ_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueStd_0_ready | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_ooo_to_mem_issueStd_0_valid | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueStd_1_bits_src_0 | [63:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueStd_1_bits_uop_fuOpType | [8:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueStd_1_bits_uop_fuType | [`MEMBLOCK_DUT_FUTYPE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueStd_1_bits_uop_robIdx_value | [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueStd_1_bits_uop_sqIdx_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueStd_1_bits_uop_sqIdx_value | [`MEMBLOCK_DUT_SQ_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueStd_1_ready | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_ooo_to_mem_issueStd_1_valid | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |

### vecissue_agent_agent

- interface：`mem_ut/ver/ut/memblock/agent/vecissue_agent_agent/src/vecissue_agent_agent_interface.sv`。
- xaction：`mem_ut/ver/ut/memblock/agent/vecissue_agent_agent/src/vecissue_agent_agent_xaction.sv`。
- connect：`mem_ut/ver/ut/memblock/tb/vecissue_agent_connect.sv`。
- monitor：`mem_ut/ver/ut/memblock/agent/vecissue_agent_agent/src/vecissue_agent_agent_monitor.sv`。
- driver：`mem_ut/ver/ut/memblock/agent/vecissue_agent_agent/src/vecissue_agent_agent_driver.sv`。

| 信号 | 位宽/维度 | interface方向 | transaction字段 | connect | connect方向/对象 | monitor采集 | driver驱动 |
|---|---|---|---|---|---|---|---|
| io_ooo_to_mem_issueVldu_0_bits_flowNum | [4:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_0_bits_isVecPartReplay | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_0_bits_src_0 | [127:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_0_bits_src_1 | [127:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_0_bits_src_2 | [127:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_0_bits_src_3 | [127:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_0_bits_src_4 | [127:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_0_bits_uop_ftqOffset | [`MEMBLOCK_DUT_FTQ_OFFSET_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_0_bits_uop_ftqPtr_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_0_bits_uop_ftqPtr_value | [`MEMBLOCK_DUT_FTQ_PTR_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_0_bits_uop_fuOpType | [8:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_0_bits_uop_fuType | [`MEMBLOCK_DUT_FUTYPE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_0_bits_uop_lqIdx_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_0_bits_uop_lqIdx_value | [`MEMBLOCK_DUT_LQ_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_0_bits_uop_pdest | [7:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_0_bits_uop_robIdx_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_0_bits_uop_robIdx_value | [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_0_bits_uop_sqIdx_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_0_bits_uop_sqIdx_value | [`MEMBLOCK_DUT_SQ_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_0_bits_uop_v0Wen | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_0_bits_uop_vecWen | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_0_bits_uop_vlWen | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_0_bits_uop_vpu_isVleff | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_0_bits_uop_vpu_lastUop | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_0_bits_uop_vpu_nf | [2:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_0_bits_uop_vpu_veew | [1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vlmul | [2:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vm | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vma | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vmask | [127:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vsew | [1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vstart | [7:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vta | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vuopIdx | [6:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_0_bits_vecReplayMask | [15:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_0_bits_vecReplayMbIdx | [3:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_0_ready | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_ooo_to_mem_issueVldu_0_valid | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_1_bits_flowNum | [4:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_1_bits_isVecPartReplay | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_1_bits_src_0 | [127:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_1_bits_src_1 | [127:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_1_bits_src_2 | [127:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_1_bits_src_3 | [127:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_1_bits_src_4 | [127:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_1_bits_uop_ftqOffset | [`MEMBLOCK_DUT_FTQ_OFFSET_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_1_bits_uop_ftqPtr_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_1_bits_uop_ftqPtr_value | [`MEMBLOCK_DUT_FTQ_PTR_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_1_bits_uop_fuOpType | [8:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_1_bits_uop_lqIdx_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_1_bits_uop_lqIdx_value | [`MEMBLOCK_DUT_LQ_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_1_bits_uop_pdest | [7:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_1_bits_uop_robIdx_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_1_bits_uop_robIdx_value | [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_1_bits_uop_sqIdx_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_1_bits_uop_sqIdx_value | [`MEMBLOCK_DUT_SQ_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_1_bits_uop_v0Wen | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_1_bits_uop_vecWen | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_1_bits_uop_vlWen | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_1_bits_uop_vpu_isVleff | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_1_bits_uop_vpu_lastUop | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_1_bits_uop_vpu_nf | [2:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_1_bits_uop_vpu_veew | [1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vlmul | [2:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vm | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vma | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vmask | [127:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vsew | [1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vstart | [7:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vta | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vuopIdx | [6:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_1_bits_vecReplayMask | [15:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_1_bits_vecReplayMbIdx | [3:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_ooo_to_mem_issueVldu_1_ready | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_ooo_to_mem_issueVldu_1_valid | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |

### redirect_agent_agent

- interface：`mem_ut/ver/ut/memblock/agent/redirect_agent_agent/src/redirect_agent_agent_interface.sv`。
- xaction：`mem_ut/ver/ut/memblock/agent/redirect_agent_agent/src/redirect_agent_agent_xaction.sv`。
- connect：`mem_ut/ver/ut/memblock/tb/redirect_agent_connect.sv`。
- monitor：`mem_ut/ver/ut/memblock/agent/redirect_agent_agent/src/redirect_agent_agent_monitor.sv`。
- driver：`mem_ut/ver/ut/memblock/agent/redirect_agent_agent/src/redirect_agent_agent_driver.sv`。

| 信号 | 位宽/维度 | interface方向 | transaction字段 | connect | connect方向/对象 | monitor采集 | driver驱动 |
|---|---|---|---|---|---|---|---|
| io_redirect_valid | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_redirect_bits_level | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_redirect_bits_isVlsException | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_redirect_bits_robIdx_flag | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_redirect_bits_robIdx_value | [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |

### sbuffer_agent_agent

- interface：`mem_ut/ver/ut/memblock/agent/sbuffer_agent_agent/src/sbuffer_agent_agent_interface.sv`。
- xaction：`mem_ut/ver/ut/memblock/agent/sbuffer_agent_agent/src/sbuffer_agent_agent_xaction.sv`。
- connect：`mem_ut/ver/ut/memblock/tb/sbuffer_agent_connect.sv`。
- monitor：`mem_ut/ver/ut/memblock/agent/sbuffer_agent_agent/src/sbuffer_agent_agent_monitor.sv`。
- driver：`mem_ut/ver/ut/memblock/agent/sbuffer_agent_agent/src/sbuffer_agent_agent_driver.sv`。

| 信号 | 位宽/维度 | interface方向 | transaction字段 | connect | connect方向/对象 | monitor采集 | driver驱动 |
|---|---|---|---|---|---|---|---|
| auto_inner_buffers_out_a_ready | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| auto_inner_buffers_out_a_valid | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| auto_inner_buffers_out_a_bits_opcode | [3:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| auto_inner_buffers_out_a_bits_param | [2:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| auto_inner_buffers_out_a_bits_size | [2:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| auto_inner_buffers_out_a_bits_source | [3:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| auto_inner_buffers_out_a_bits_address | [47:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| auto_inner_buffers_out_a_bits_mask | [7:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| auto_inner_buffers_out_a_bits_data | [63:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| auto_inner_buffers_out_a_bits_corrupt | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| auto_inner_buffers_out_d_ready | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| auto_inner_buffers_out_d_valid | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| auto_inner_buffers_out_d_bits_opcode | [3:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| auto_inner_buffers_out_d_bits_param | [1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| auto_inner_buffers_out_d_bits_size | [2:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| auto_inner_buffers_out_d_bits_source | [3:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| auto_inner_buffers_out_d_bits_sink | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| auto_inner_buffers_out_d_bits_denied | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| auto_inner_buffers_out_d_bits_data | [63:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| auto_inner_buffers_out_d_bits_corrupt | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |

### dcache_agent_agent

- interface：`mem_ut/ver/ut/memblock/agent/dcache_agent_agent/src/dcache_agent_agent_interface.sv`。
- xaction：`mem_ut/ver/ut/memblock/agent/dcache_agent_agent/src/dcache_agent_agent_xaction.sv`。
- connect：`mem_ut/ver/ut/memblock/tb/dcache_agent_connect.sv`。
- monitor：`mem_ut/ver/ut/memblock/agent/dcache_agent_agent/src/dcache_agent_agent_monitor.sv`。
- driver：`mem_ut/ver/ut/memblock/agent/dcache_agent_agent/src/dcache_agent_agent_driver.sv`。

| 信号 | 位宽/维度 | interface方向 | transaction字段 | connect | connect方向/对象 | monitor采集 | driver驱动 |
|---|---|---|---|---|---|---|---|
| auto_inner_dcache_client_out_a_ready | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| auto_inner_dcache_client_out_a_valid | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| auto_inner_dcache_client_out_a_bits_opcode | [3:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| auto_inner_dcache_client_out_a_bits_param | [2:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| auto_inner_dcache_client_out_a_bits_size | [2:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| auto_inner_dcache_client_out_a_bits_source | [5:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| auto_inner_dcache_client_out_a_bits_address | [47:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| auto_inner_dcache_client_out_a_bits_user_alias | [1:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| auto_inner_dcache_client_out_a_bits_user_vaddr | [43:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| auto_inner_dcache_client_out_a_bits_user_reqSource | [4:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| auto_inner_dcache_client_out_a_bits_user_needHint | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| auto_inner_dcache_client_out_a_bits_echo_isKeyword | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| auto_inner_dcache_client_out_a_bits_mask | [31:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| auto_inner_dcache_client_out_a_bits_data | [255:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| auto_inner_dcache_client_out_a_bits_corrupt | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| auto_inner_dcache_client_out_b_ready | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| auto_inner_dcache_client_out_b_valid | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| auto_inner_dcache_client_out_b_bits_opcode | [2:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| auto_inner_dcache_client_out_b_bits_param | [1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| auto_inner_dcache_client_out_b_bits_size | [2:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| auto_inner_dcache_client_out_b_bits_source | [5:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| auto_inner_dcache_client_out_b_bits_address | [47:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| auto_inner_dcache_client_out_b_bits_mask | [31:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| auto_inner_dcache_client_out_b_bits_data | [255:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| auto_inner_dcache_client_out_b_bits_corrupt | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| auto_inner_dcache_client_out_c_ready | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| auto_inner_dcache_client_out_c_valid | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| auto_inner_dcache_client_out_c_bits_opcode | [2:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| auto_inner_dcache_client_out_c_bits_param | [2:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| auto_inner_dcache_client_out_c_bits_size | [2:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| auto_inner_dcache_client_out_c_bits_source | [5:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| auto_inner_dcache_client_out_c_bits_address | [47:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| auto_inner_dcache_client_out_c_bits_user_alias | [1:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| auto_inner_dcache_client_out_c_bits_user_vaddr | [43:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| auto_inner_dcache_client_out_c_bits_user_reqSource | [4:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| auto_inner_dcache_client_out_c_bits_user_needHint | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| auto_inner_dcache_client_out_c_bits_echo_isKeyword | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| auto_inner_dcache_client_out_c_bits_data | [255:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| auto_inner_dcache_client_out_c_bits_corrupt | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| auto_inner_dcache_client_out_d_ready | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| auto_inner_dcache_client_out_d_valid | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| auto_inner_dcache_client_out_d_bits_opcode | [3:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| auto_inner_dcache_client_out_d_bits_param | [1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| auto_inner_dcache_client_out_d_bits_size | [2:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| auto_inner_dcache_client_out_d_bits_source | [5:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| auto_inner_dcache_client_out_d_bits_sink | [9:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| auto_inner_dcache_client_out_d_bits_denied | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| auto_inner_dcache_client_out_d_bits_echo_isKeyword | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| auto_inner_dcache_client_out_d_bits_data | [255:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| auto_inner_dcache_client_out_d_bits_corrupt | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| auto_inner_dcache_client_out_e_ready | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| auto_inner_dcache_client_out_e_valid | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| auto_inner_dcache_client_out_e_bits_sink | [9:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_l2_hint_valid | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_l2_hint_bits_sourceId | [3:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_l2_hint_bits_isKeyword | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_l2_flush_done | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |

### int_sink_agent_agent

- interface：`mem_ut/ver/ut/memblock/agent/int_sink_agent_agent/src/int_sink_agent_agent_interface.sv`。
- xaction：`mem_ut/ver/ut/memblock/agent/int_sink_agent_agent/src/int_sink_agent_agent_xaction.sv`。
- connect：`mem_ut/ver/ut/memblock/tb/int_sink_agent_connect.sv`。
- monitor：`mem_ut/ver/ut/memblock/agent/int_sink_agent_agent/src/int_sink_agent_agent_monitor.sv`。
- driver：`mem_ut/ver/ut/memblock/agent/int_sink_agent_agent/src/int_sink_agent_agent_driver.sv`。

| 信号 | 位宽/维度 | interface方向 | transaction字段 | connect | connect方向/对象 | monitor采集 | driver驱动 |
|---|---|---|---|---|---|---|---|
| auto_inner_beu_local_int_sink_in_0 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| auto_inner_nmi_int_sink_in_0 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| auto_inner_nmi_int_sink_in_1 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| auto_inner_plic_int_sink_in_1_0 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| auto_inner_plic_int_sink_in_0_0 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| auto_inner_clint_int_sink_in_0 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| auto_inner_clint_int_sink_in_1 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |

### L2tlb_agent_agent

- interface：`mem_ut/ver/ut/memblock/agent/L2tlb_agent_agent/src/L2tlb_agent_agent_interface.sv`。
- xaction：`mem_ut/ver/ut/memblock/agent/L2tlb_agent_agent/src/L2tlb_agent_agent_xaction.sv`。
- connect：`mem_ut/ver/ut/memblock/tb/L2tlb_agent_connect.sv`。
- monitor：`mem_ut/ver/ut/memblock/agent/L2tlb_agent_agent/src/L2tlb_agent_agent_monitor.sv`。
- driver：`mem_ut/ver/ut/memblock/agent/L2tlb_agent_agent/src/L2tlb_agent_agent_driver.sv`。

| 信号 | 位宽/维度 | interface方向 | transaction字段 | connect | connect方向/对象 | monitor采集 | driver驱动 |
|---|---|---|---|---|---|---|---|
| io_ptw_req_0_ready | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_req_0_valid | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 没有 | 没有 |
| io_ptw_req_0_bits_vpn | [37:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 没有 | 没有 |
| io_ptw_req_0_bits_s2xlate | [1:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 没有 | 没有 |
| split_load_req_valid | 1 | drv_cb:input,mon_cb:input | 没有 | 有 | RTL->IF | 没有 | 没有 |
| split_load_req_ready | 1 | drv_cb:input,mon_cb:input | 没有 | 有 | RTL->IF | 没有 | 没有 |
| split_load_req_rob_flag | 1 | drv_cb:input,mon_cb:input | 没有 | 有 | RTL->IF | 没有 | 没有 |
| split_load_req_rob_value | [7:0] | drv_cb:input,mon_cb:input | 没有 | 有 | RTL->IF | 没有 | 没有 |
| split_load_req_fullva | [63:0] | drv_cb:input,mon_cb:input | 没有 | 有 | RTL->IF | 没有 | 没有 |
| split_load_req_misalign_need_wakeup | 1 | drv_cb:input,mon_cb:input | 没有 | 有 | RTL->IF | 没有 | 没有 |
| split_load_resp_valid | 1 | drv_cb:input,mon_cb:input | 没有 | 有 | RTL->IF | 没有 | 没有 |
| split_load_resp_rob_flag | 1 | drv_cb:input,mon_cb:input | 没有 | 有 | RTL->IF | 没有 | 没有 |
| split_load_resp_rob_value | [7:0] | drv_cb:input,mon_cb:input | 没有 | 有 | RTL->IF | 没有 | 没有 |
| split_load_resp_vaddr | [63:0] | drv_cb:input,mon_cb:input | 没有 | 有 | RTL->IF | 没有 | 没有 |
| split_load_resp_nc | 1 | drv_cb:input,mon_cb:input | 没有 | 有 | RTL->IF | 没有 | 没有 |
| split_load_resp_mmio | 1 | drv_cb:input,mon_cb:input | 没有 | 有 | RTL->IF | 没有 | 没有 |
| split_load_resp_need_replay | 1 | drv_cb:input,mon_cb:input | 没有 | 有 | RTL->IF | 没有 | 没有 |
| split_load_resp_misalign_need_wakeup | 1 | drv_cb:input,mon_cb:input | 没有 | 有 | RTL->IF | 没有 | 没有 |
| lu1_split_data_valid | 1 | drv_cb:input,mon_cb:input | 没有 | 有 | RTL->IF | 没有 | 没有 |
| lu1_split_data_rob_flag | 1 | drv_cb:input,mon_cb:input | 没有 | 有 | RTL->IF | 没有 | 没有 |
| lu1_split_data_rob_value | [7:0] | drv_cb:input,mon_cb:input | 没有 | 有 | RTL->IF | 没有 | 没有 |
| lu1_split_data_vaddr | [63:0] | drv_cb:input,mon_cb:input | 没有 | 有 | RTL->IF | 没有 | 没有 |
| lu1_split_data_cache_eligible | 1 | drv_cb:input,mon_cb:input | 没有 | 有 | RTL->IF | 没有 | 没有 |
| lu1_tlb_req_valid | 1 | drv_cb:input,mon_cb:input | 没有 | 有 | RTL->IF | 没有 | 没有 |
| lu1_tlb_req_fullva | [63:0] | drv_cb:input,mon_cb:input | 没有 | 有 | RTL->IF | 没有 | 没有 |
| lu1_tlb_req_frm_mabuf | 1 | drv_cb:input,mon_cb:input | 没有 | 有 | RTL->IF | 没有 | 没有 |
| lu1_tlb_req_rob_flag | 1 | drv_cb:input,mon_cb:input | 没有 | 有 | RTL->IF | 没有 | 没有 |
| lu1_tlb_req_rob_value | [7:0] | drv_cb:input,mon_cb:input | 没有 | 有 | RTL->IF | 没有 | 没有 |
| lu1_tlb_req_kill | 1 | drv_cb:input,mon_cb:input | 没有 | 有 | RTL->IF | 没有 | 没有 |
| lu1_ptw_req_valid | 1 | drv_cb:input,mon_cb:input | 没有 | 有 | RTL->IF | 没有 | 没有 |
| lu1_ptw_req_vpn | [37:0] | drv_cb:input,mon_cb:input | 没有 | 有 | RTL->IF | 没有 | 没有 |
| lu1_ptw_req_s2xlate | [1:0] | drv_cb:input,mon_cb:input | 没有 | 有 | RTL->IF | 没有 | 没有 |
| split_store_req_valid | 1 | drv_cb:input,mon_cb:input | 没有 | 有 | RTL->IF | 没有 | 没有 |
| split_store_req_ready | 1 | drv_cb:input,mon_cb:input | 没有 | 有 | RTL->IF | 没有 | 没有 |
| split_store_req_rob_flag | 1 | drv_cb:input,mon_cb:input | 没有 | 有 | RTL->IF | 没有 | 没有 |
| split_store_req_rob_value | [7:0] | drv_cb:input,mon_cb:input | 没有 | 有 | RTL->IF | 没有 | 没有 |
| split_store_req_vaddr | [63:0] | drv_cb:input,mon_cb:input | 没有 | 有 | RTL->IF | 没有 | 没有 |
| stu0_tlb_req_valid | 1 | drv_cb:input,mon_cb:input | 没有 | 有 | RTL->IF | 没有 | 没有 |
| stu0_tlb_req_frm_mabuf | 1 | drv_cb:input,mon_cb:input | 没有 | 有 | RTL->IF | 没有 | 没有 |
| stu0_tlb_req_rob_flag | 1 | drv_cb:input,mon_cb:input | 没有 | 有 | RTL->IF | 没有 | 没有 |
| stu0_tlb_req_rob_value | [7:0] | drv_cb:input,mon_cb:input | 没有 | 有 | RTL->IF | 没有 | 没有 |
| stu0_tlb_req_vaddr | [63:0] | drv_cb:input,mon_cb:input | 没有 | 有 | RTL->IF | 没有 | 没有 |
| stu0_ptw_req_valid | 1 | drv_cb:input,mon_cb:input | 没有 | 有 | RTL->IF | 没有 | 没有 |
| stu0_ptw_req_vpn | [37:0] | drv_cb:input,mon_cb:input | 没有 | 有 | RTL->IF | 没有 | 没有 |
| stu0_ptw_req_s2xlate | [1:0] | drv_cb:input,mon_cb:input | 没有 | 有 | RTL->IF | 没有 | 没有 |
| io_ptw_resp_valid | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s2xlate | [1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s1_entry_tag | [34:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s1_entry_asid | [15:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s1_entry_vmid | [13:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s1_entry_n | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s1_entry_pbmt | [1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s1_entry_perm_d | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s1_entry_perm_a | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s1_entry_perm_g | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s1_entry_perm_u | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s1_entry_perm_x | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s1_entry_perm_w | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s1_entry_perm_r | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s1_entry_level | [1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s1_entry_v | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s1_entry_ppn | [40:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s1_addr_low | [2:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s1_ppn_low_0 | [2:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s1_ppn_low_1 | [2:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s1_ppn_low_2 | [2:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s1_ppn_low_3 | [2:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s1_ppn_low_4 | [2:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s1_ppn_low_5 | [2:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s1_ppn_low_6 | [2:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s1_ppn_low_7 | [2:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s1_valididx_0 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s1_valididx_1 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s1_valididx_2 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s1_valididx_3 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s1_valididx_4 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s1_valididx_5 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s1_valididx_6 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s1_valididx_7 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s1_pteidx_0 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s1_pteidx_1 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s1_pteidx_2 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s1_pteidx_3 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s1_pteidx_4 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s1_pteidx_5 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s1_pteidx_6 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s1_pteidx_7 | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s1_pf | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s1_af | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s2_entry_tag | [37:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s2_entry_vmid | [13:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s2_entry_n | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s2_entry_pbmt | [1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s2_entry_ppn | [37:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s2_entry_perm_d | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s2_entry_perm_a | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s2_entry_perm_g | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s2_entry_perm_u | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s2_entry_perm_x | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s2_entry_perm_w | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s2_entry_perm_r | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s2_entry_level | [1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s2_gpf | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |
| io_ptw_resp_bits_s2_gaf | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 没有 | 有 |

### itlb_agent_agent

- interface：`mem_ut/ver/ut/memblock/agent/itlb_agent_agent/src/itlb_agent_agent_interface.sv`。
- xaction：`mem_ut/ver/ut/memblock/agent/itlb_agent_agent/src/itlb_agent_agent_xaction.sv`。
- connect：`mem_ut/ver/ut/memblock/tb/itlb_agent_connect.sv`。
- monitor：`mem_ut/ver/ut/memblock/agent/itlb_agent_agent/src/itlb_agent_agent_monitor.sv`。
- driver：`mem_ut/ver/ut/memblock/agent/itlb_agent_agent/src/itlb_agent_agent_driver.sv`。

| 信号 | 位宽/维度 | interface方向 | transaction字段 | connect | connect方向/对象 | monitor采集 | driver驱动 |
|---|---|---|---|---|---|---|---|
| io_fetch_to_mem_itlb_req_0_ready | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_req_0_valid | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_fetch_to_mem_itlb_req_0_bits_vpn | [37:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_fetch_to_mem_itlb_req_0_bits_s2xlate | [1:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_fetch_to_mem_itlb_resp_ready | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_fetch_to_mem_itlb_resp_valid | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s2xlate | [1:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s1_entry_tag | [34:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s1_entry_asid | [15:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s1_entry_vmid | [13:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s1_entry_n | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s1_entry_pbmt | [1:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s1_entry_perm_d | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s1_entry_perm_a | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s1_entry_perm_g | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s1_entry_perm_u | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s1_entry_perm_x | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s1_entry_perm_w | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s1_entry_perm_r | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s1_entry_level | [1:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s1_entry_v | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s1_entry_ppn | [40:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s1_addr_low | [2:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s1_ppn_low_0 | [2:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s1_ppn_low_1 | [2:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s1_ppn_low_2 | [2:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s1_ppn_low_3 | [2:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s1_ppn_low_4 | [2:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s1_ppn_low_5 | [2:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s1_ppn_low_6 | [2:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s1_ppn_low_7 | [2:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s1_valididx_0 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s1_valididx_1 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s1_valididx_2 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s1_valididx_3 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s1_valididx_4 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s1_valididx_5 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s1_valididx_6 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s1_valididx_7 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s1_pteidx_0 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s1_pteidx_1 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s1_pteidx_2 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s1_pteidx_3 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s1_pteidx_4 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s1_pteidx_5 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s1_pteidx_6 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s1_pteidx_7 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s1_pf | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s1_af | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s2_entry_tag | [37:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s2_entry_vmid | [13:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s2_entry_n | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s2_entry_pbmt | [1:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s2_entry_ppn | [37:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s2_entry_perm_d | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s2_entry_perm_a | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s2_entry_perm_g | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s2_entry_perm_u | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s2_entry_perm_x | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s2_entry_perm_w | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s2_entry_perm_r | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s2_entry_level | [1:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s2_gpf | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_fetch_to_mem_itlb_resp_bits_s2_gaf | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |

### prefetch_agent_agent

- interface：`mem_ut/ver/ut/memblock/agent/prefetch_agent_agent/src/prefetch_agent_agent_interface.sv`。
- xaction：`mem_ut/ver/ut/memblock/agent/prefetch_agent_agent/src/prefetch_agent_agent_xaction.sv`。
- connect：`mem_ut/ver/ut/memblock/tb/prefetch_agent_connect.sv`。
- monitor：`mem_ut/ver/ut/memblock/agent/prefetch_agent_agent/src/prefetch_agent_agent_monitor.sv`。
- driver：`mem_ut/ver/ut/memblock/agent/prefetch_agent_agent/src/prefetch_agent_agent_driver.sv`。

| 信号 | 位宽/维度 | interface方向 | transaction字段 | connect | connect方向/对象 | monitor采集 | driver驱动 |
|---|---|---|---|---|---|---|---|
| auto_inner_l3_pf_sender_out_addr | [63:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| auto_inner_l3_pf_sender_out_addr_valid | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| auto_inner_l2_pf_sender_out_addr | [63:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| auto_inner_l2_pf_sender_out_pf_source | [4:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| auto_inner_l2_pf_sender_out_addr_valid | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_ifetchPrefetch_0_valid | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_ifetchPrefetch_0_bits_vaddr | [49:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_ifetchPrefetch_1_valid | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_ifetchPrefetch_1_bits_vaddr | [49:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_ifetchPrefetch_2_valid | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_ifetchPrefetch_2_bits_vaddr | [49:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |

### io_mem_to_ooo_ctrl_agent_agent

- interface：`mem_ut/ver/ut/memblock/agent/io_mem_to_ooo_ctrl_agent_agent/src/io_mem_to_ooo_ctrl_agent_agent_interface.sv`。
- xaction：`mem_ut/ver/ut/memblock/agent/io_mem_to_ooo_ctrl_agent_agent/src/io_mem_to_ooo_ctrl_agent_agent_xaction.sv`。
- connect：`mem_ut/ver/ut/memblock/tb/io_mem_to_ooo_ctrl_agent_connect.sv`。
- monitor：`mem_ut/ver/ut/memblock/agent/io_mem_to_ooo_ctrl_agent_agent/src/io_mem_to_ooo_ctrl_agent_agent_monitor.sv`。
- driver：`mem_ut/ver/ut/memblock/agent/io_mem_to_ooo_ctrl_agent_agent/src/io_mem_to_ooo_ctrl_agent_agent_driver.sv`。

| 信号 | 位宽/维度 | interface方向 | transaction字段 | connect | connect方向/对象 | monitor采集 | driver驱动 |
|---|---|---|---|---|---|---|---|
| io_mem_to_ooo_topToBackendBypass_hartId | [5:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_topToBackendBypass_externalInterrupt_mtip | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_topToBackendBypass_externalInterrupt_msip | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_topToBackendBypass_externalInterrupt_meip | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_topToBackendBypass_externalInterrupt_seip | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_topToBackendBypass_externalInterrupt_debug | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_topToBackendBypass_externalInterrupt_nmi_nmi_31 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_topToBackendBypass_externalInterrupt_nmi_nmi_43 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_topToBackendBypass_msiInfo_valid | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_topToBackendBypass_msiInfo_bits | [11:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_topToBackendBypass_clintTime_valid | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_topToBackendBypass_clintTime_bits | [63:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_topToBackendBypass_l2FlushDone | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_lqCancelCnt | [`MEMBLOCK_LQ_CANCEL_COUNT_W-1:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_sqCancelCnt | [`MEMBLOCK_SQ_CANCEL_COUNT_W-1:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_sqDeq | [`MEMBLOCK_SQ_DEQ_COUNT_W-1:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_lqDeq | [3:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_lqDeqPtr_flag | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_lqDeqPtr_value | [`MEMBLOCK_DUT_LQ_VALUE_W-1:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_memoryViolation_valid | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_memoryViolation_bits_ftqIdx_flag | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_memoryViolation_bits_ftqIdx_value | [`MEMBLOCK_DUT_FTQ_PTR_VALUE_W-1:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_memoryViolation_bits_ftqOffset | [`MEMBLOCK_DUT_FTQ_OFFSET_W-1:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_memoryViolation_bits_isRVC | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_memoryViolation_bits_level | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_memoryViolation_bits_robIdx_flag | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_memoryViolation_bits_robIdx_value | [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_sbIsEmpty | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_lsqio_vaddr | [63:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_lsqio_gpaddr | [63:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_lsqio_isForVSnonLeafPTE | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_ldCancel_0_ld2Cancel | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_ldCancel_1_ld2Cancel | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_ldCancel_2_ld2Cancel | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_lsqio_loadMmioUop_0_robIdx_value | [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 没有 | 没有 |
| io_mem_to_ooo_lsqio_loadMmioUop_1_robIdx_value | [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 没有 | 没有 |
| io_mem_to_ooo_lsqio_loadMmioUop_2_robIdx_value | [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 没有 | 没有 |
| io_mem_to_ooo_lsqio_loadMmio_0 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 没有 | 没有 |
| io_mem_to_ooo_lsqio_loadMmio_1 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 没有 | 没有 |
| io_mem_to_ooo_lsqio_loadMmio_2 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 没有 | 没有 |
| io_mem_to_ooo_lsqio_storeMmio | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 没有 | 没有 |
| io_mem_to_ooo_lsqio_storeMmioUop_robIdx_value | [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 没有 | 没有 |
| rollback_winner_vec | [5:0][5:0] | drv_cb:结构化/未声明,mon_cb:input | 没有 | 有 | RTL->IF | 有 | 没有 |
| rollback_candidate_valid | [5:0] | drv_cb:结构化/未声明,mon_cb:input | 没有 | 有 | RTL->IF | 有 | 没有 |
| rollback_candidate_rob_flag | [5:0] | drv_cb:结构化/未声明,mon_cb:input | 没有 | 有 | RTL->IF | 有 | 没有 |
| rollback_candidate_rob_value | [5:0][`MEMBLOCK_DUT_ROB_VALUE_W-1:0] | drv_cb:结构化/未声明,mon_cb:input | 没有 | 有 | RTL->IF | 有 | 没有 |
| rollback_candidate_level | [5:0] | drv_cb:结构化/未声明,mon_cb:input | 没有 | 有 | RTL->IF | 有 | 没有 |
| rollback_lu_vp_match_fail | [2:0] | drv_cb:结构化/未声明,mon_cb:input | 没有 | 有 | RTL->IF | 有 | 没有 |
| rollback_lu_ldld_resp_valid | [2:0] | drv_cb:结构化/未声明,mon_cb:input | 没有 | 有 | RTL->IF | 有 | 没有 |
| rollback_lu_rep_frm_fetch | [2:0] | drv_cb:结构化/未声明,mon_cb:input | 没有 | 有 | RTL->IF | 有 | 没有 |
| rollback_lu_ldld_rep_inst | [2:0] | drv_cb:结构化/未声明,mon_cb:input | 没有 | 有 | RTL->IF | 有 | 没有 |
| rollback_lu_frm_mis_flush | [2:0] | drv_cb:结构化/未声明,mon_cb:input | 没有 | 有 | RTL->IF | 有 | 没有 |
| rollback_uncache_can_allocate | [2:0] | drv_cb:结构化/未声明,mon_cb:input | 没有 | 有 | RTL->IF | 有 | 没有 |
| rollback_raw_store_valid | [1:0] | drv_cb:结构化/未声明,mon_cb:input | 没有 | 有 | RTL->IF | 有 | 没有 |
| rollback_raw_store_rob_flag | [1:0] | drv_cb:结构化/未声明,mon_cb:input | 没有 | 有 | RTL->IF | 有 | 没有 |
| rollback_raw_store_rob_value | [1:0][`MEMBLOCK_DUT_ROB_VALUE_W-1:0] | drv_cb:结构化/未声明,mon_cb:input | 没有 | 有 | RTL->IF | 有 | 没有 |
| rollback_raw_store_paddr | [1:0][47:0] | drv_cb:结构化/未声明,mon_cb:input | 没有 | 有 | RTL->IF | 有 | 没有 |
| rollback_raw_store_mask | [1:0][15:0] | drv_cb:结构化/未声明,mon_cb:input | 没有 | 有 | RTL->IF | 有 | 没有 |
| uncache_lq_req_valid | [15:0] | drv_cb:结构化/未声明,mon_cb:input | 没有 | 有 | RTL->IF | 有 | 没有 |
| uncache_lq_state | [15:0][1:0] | drv_cb:结构化/未声明,mon_cb:input | 没有 | 有 | RTL->IF | 有 | 没有 |
| uncache_lq_rob_flag | [15:0] | drv_cb:结构化/未声明,mon_cb:input | 没有 | 有 | RTL->IF | 有 | 没有 |
| uncache_lq_rob_value | [15:0][`MEMBLOCK_DUT_ROB_VALUE_W-1:0] | drv_cb:结构化/未声明,mon_cb:input | 没有 | 有 | RTL->IF | 有 | 没有 |
| uncache_lq_slave_valid | [15:0] | drv_cb:结构化/未声明,mon_cb:input | 没有 | 有 | RTL->IF | 有 | 没有 |
| uncache_lq_slave_id | [15:0][3:0] | drv_cb:结构化/未声明,mon_cb:input | 没有 | 有 | RTL->IF | 有 | 没有 |
| uncache_lq_need_flush | [15:0] | drv_cb:结构化/未声明,mon_cb:input | 没有 | 有 | RTL->IF | 有 | 没有 |
| uncache_lq_need_flush_reg | [15:0] | drv_cb:结构化/未声明,mon_cb:input | 没有 | 有 | RTL->IF | 有 | 没有 |
| uncache_lq_flush | [15:0] | drv_cb:结构化/未声明,mon_cb:input | 没有 | 有 | RTL->IF | 有 | 没有 |
| uncache_lq_nc_out_valid | [15:0] | drv_cb:结构化/未声明,mon_cb:input | 没有 | 有 | RTL->IF | 有 | 没有 |
| uncache_lq_mmio_out_valid | [15:0] | drv_cb:结构化/未声明,mon_cb:input | 没有 | 有 | RTL->IF | 有 | 没有 |
| uncache_lq_free_mask | [15:0] | drv_cb:结构化/未声明,mon_cb:input | 没有 | 有 | RTL->IF | 有 | 没有 |
| uncache_top_nc | [15:0] | drv_cb:结构化/未声明,mon_cb:input | 没有 | 有 | RTL->IF | 没有 | 没有 |
| uncache_top_valid | [15:0] | drv_cb:结构化/未声明,mon_cb:input | 没有 | 有 | RTL->IF | 有 | 没有 |
| uncache_top_inflight | [15:0] | drv_cb:结构化/未声明,mon_cb:input | 没有 | 有 | RTL->IF | 有 | 没有 |
| uncache_top_wait_same | [15:0] | drv_cb:结构化/未声明,mon_cb:input | 没有 | 有 | RTL->IF | 有 | 没有 |
| uncache_top_wait_return | [15:0] | drv_cb:结构化/未声明,mon_cb:input | 没有 | 有 | RTL->IF | 有 | 没有 |
| uncache_top_lsq_id_resp_valid | 1 | drv_cb:结构化/未声明,mon_cb:input | 没有 | 有 | RTL->IF | 有 | 没有 |
| uncache_top_lsq_id_resp_mid | [6:0] | drv_cb:结构化/未声明,mon_cb:input | 没有 | 有 | RTL->IF | 有 | 没有 |
| uncache_top_lsq_id_resp_sid | [3:0] | drv_cb:结构化/未声明,mon_cb:input | 没有 | 有 | RTL->IF | 有 | 没有 |
| uncache_top_lsq_resp_valid | 1 | drv_cb:结构化/未声明,mon_cb:input | 没有 | 有 | RTL->IF | 有 | 没有 |
| uncache_top_lsq_resp_ready | 1 | drv_cb:结构化/未声明,mon_cb:input | 没有 | 有 | RTL->IF | 有 | 没有 |
| uncache_top_lsq_resp_id | [3:0] | drv_cb:结构化/未声明,mon_cb:input | 没有 | 有 | RTL->IF | 有 | 没有 |
| uncache_top_a_valid | 1 | drv_cb:结构化/未声明,mon_cb:input | 没有 | 有 | RTL->IF | 有 | 没有 |
| uncache_top_a_ready | 1 | drv_cb:结构化/未声明,mon_cb:input | 没有 | 有 | RTL->IF | 有 | 没有 |
| uncache_top_a_source | [3:0] | drv_cb:结构化/未声明,mon_cb:input | 没有 | 有 | RTL->IF | 有 | 没有 |
| uncache_top_d_valid | 1 | drv_cb:结构化/未声明,mon_cb:input | 没有 | 有 | RTL->IF | 有 | 没有 |
| uncache_top_d_source | [3:0] | drv_cb:结构化/未声明,mon_cb:input | 没有 | 有 | RTL->IF | 有 | 没有 |

### io_mem_to_ooo_int_wb_agent_agent

- interface：`mem_ut/ver/ut/memblock/agent/io_mem_to_ooo_int_wb_agent_agent/src/io_mem_to_ooo_int_wb_agent_agent_interface.sv`。
- xaction：`mem_ut/ver/ut/memblock/agent/io_mem_to_ooo_int_wb_agent_agent/src/io_mem_to_ooo_int_wb_agent_agent_xaction.sv`。
- connect：`mem_ut/ver/ut/memblock/tb/io_mem_to_ooo_int_wb_agent_connect.sv`。
- monitor：`mem_ut/ver/ut/memblock/agent/io_mem_to_ooo_int_wb_agent_agent/src/io_mem_to_ooo_int_wb_agent_agent_monitor.sv`。
- driver：`mem_ut/ver/ut/memblock/agent/io_mem_to_ooo_int_wb_agent_agent/src/io_mem_to_ooo_int_wb_agent_agent_driver.sv`。

| 信号 | 位宽/维度 | interface方向 | transaction字段 | connect | connect方向/对象 | monitor采集 | driver驱动 |
|---|---|---|---|---|---|---|---|
| io_mem_to_ooo_writebackLda_0_valid | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_3 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_0 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_1 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_2 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_8 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_9 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_10 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_11 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_12 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_14 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_16 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_17 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_18 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_20 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_22 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_4 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_5 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_6 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_7 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_13 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_15 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_19 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_21 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_23 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_0_bits_uop_trigger | [3:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_0_bits_uop_rfWen | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_0_bits_uop_fpWen | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_0_bits_uop_flushPipe | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_0_bits_uop_pdest | [7:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_0_bits_uop_robIdx_flag | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_0_bits_uop_robIdx_value | [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_0_bits_uop_replayInst | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_0_bits_data | [63:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_0_bits_isFromLoadUnit | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_0_bits_debug_isMMIO | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_0_bits_debug_isNCIO | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_0_bits_debug_isPerfCnt | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_1_valid | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_1_bits_uop_exceptionVec_3 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_1_bits_uop_exceptionVec_4 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_1_bits_uop_exceptionVec_5 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_1_bits_uop_exceptionVec_13 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_1_bits_uop_exceptionVec_19 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_1_bits_uop_exceptionVec_21 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_1_bits_uop_trigger | [3:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_1_bits_uop_rfWen | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_1_bits_uop_fpWen | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_1_bits_uop_flushPipe | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_1_bits_uop_pdest | [7:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_1_bits_uop_robIdx_flag | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_1_bits_uop_robIdx_value | [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_1_bits_uop_replayInst | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_1_bits_data | [63:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_1_bits_debug_isMMIO | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_1_bits_debug_isNCIO | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_1_bits_debug_isPerfCnt | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_2_valid | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_2_bits_uop_exceptionVec_3 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_2_bits_uop_exceptionVec_4 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_2_bits_uop_exceptionVec_5 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_2_bits_uop_exceptionVec_13 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_2_bits_uop_exceptionVec_19 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_2_bits_uop_exceptionVec_21 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_2_bits_uop_trigger | [3:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_2_bits_uop_rfWen | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_2_bits_uop_fpWen | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_2_bits_uop_flushPipe | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_2_bits_uop_pdest | [7:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_2_bits_uop_robIdx_flag | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_2_bits_uop_robIdx_value | [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_2_bits_uop_replayInst | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_2_bits_data | [63:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_2_bits_debug_isMMIO | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_2_bits_debug_isNCIO | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackLda_2_bits_debug_isPerfCnt | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackSta_0_valid | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_0 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_1 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_2 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_3 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_4 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_5 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_6 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_7 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_8 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_9 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_10 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_11 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_12 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_13 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_14 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_15 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_16 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_17 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_18 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_19 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_20 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_21 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_22 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_23 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackSta_0_bits_uop_trigger | [3:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackSta_0_bits_uop_flushPipe | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackSta_0_bits_uop_robIdx_flag | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackSta_0_bits_uop_robIdx_value | [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackSta_0_bits_debug_isMMIO | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackSta_0_bits_debug_isNCIO | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackSta_1_valid | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackSta_1_bits_uop_exceptionVec_3 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackSta_1_bits_uop_exceptionVec_6 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackSta_1_bits_uop_exceptionVec_7 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackSta_1_bits_uop_exceptionVec_15 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackSta_1_bits_uop_exceptionVec_19 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackSta_1_bits_uop_exceptionVec_23 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackSta_1_bits_uop_trigger | [3:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackSta_1_bits_uop_robIdx_flag | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackSta_1_bits_uop_robIdx_value | [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackSta_1_bits_debug_isMMIO | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackSta_1_bits_debug_isNCIO | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackStd_0_valid | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackStd_0_bits_uop_robIdx_value | [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackStd_1_valid | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackStd_1_bits_uop_robIdx_value | [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |

### io_mem_to_ooo_vec_wb_agent_agent

- interface：`mem_ut/ver/ut/memblock/agent/io_mem_to_ooo_vec_wb_agent_agent/src/io_mem_to_ooo_vec_wb_agent_agent_interface.sv`。
- xaction：`mem_ut/ver/ut/memblock/agent/io_mem_to_ooo_vec_wb_agent_agent/src/io_mem_to_ooo_vec_wb_agent_agent_xaction.sv`。
- connect：`mem_ut/ver/ut/memblock/tb/io_mem_to_ooo_vec_wb_agent_connect.sv`。
- monitor：`mem_ut/ver/ut/memblock/agent/io_mem_to_ooo_vec_wb_agent_agent/src/io_mem_to_ooo_vec_wb_agent_agent_monitor.sv`。
- driver：`mem_ut/ver/ut/memblock/agent/io_mem_to_ooo_vec_wb_agent_agent/src/io_mem_to_ooo_vec_wb_agent_agent_driver.sv`。

| 信号 | 位宽/维度 | interface方向 | transaction字段 | connect | connect方向/对象 | monitor采集 | driver驱动 |
|---|---|---|---|---|---|---|---|
| io_mem_to_ooo_writebackVldu_0_bits_data | [127:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_0_bits_debug_isMMIO | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_0_bits_debug_isNCIO | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_0_bits_debug_isPerfCnt | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_0_bits_uop_exceptionVec_13 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_0_bits_uop_exceptionVec_15 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_0_bits_uop_exceptionVec_19 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_0_bits_uop_exceptionVec_21 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_0_bits_uop_exceptionVec_23 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_0_bits_uop_exceptionVec_3 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_0_bits_uop_exceptionVec_4 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_0_bits_uop_exceptionVec_5 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_0_bits_uop_exceptionVec_6 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_0_bits_uop_exceptionVec_7 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_0_bits_uop_flushPipe | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_0_bits_uop_fuOpType | [8:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_0_bits_uop_pdest | [7:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_0_bits_uop_replayInst | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_0_bits_uop_robIdx_flag | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_0_bits_uop_robIdx_value | [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_0_bits_uop_trigger | [3:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_0_bits_uop_v0Wen | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_0_bits_uop_vecWen | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_0_bits_uop_vlWen | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_0_bits_uop_vpu_nf | [2:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_0_bits_uop_vpu_veew | [1:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_0_bits_uop_vpu_vl | [7:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_0_bits_uop_vpu_vlmul | [2:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_0_bits_uop_vpu_vm | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_0_bits_uop_vpu_vma | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_0_bits_uop_vpu_vmask | [127:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_0_bits_uop_vpu_vsew | [1:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_0_bits_uop_vpu_vstart | [7:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_0_bits_uop_vpu_vta | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_0_bits_uop_vpu_vuopIdx | [6:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_0_bits_vdIdxInField | [2:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_0_valid | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_1_bits_data | [127:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_1_bits_uop_exceptionVec_13 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_1_bits_uop_exceptionVec_15 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_1_bits_uop_exceptionVec_19 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_1_bits_uop_exceptionVec_21 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_1_bits_uop_exceptionVec_23 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_1_bits_uop_exceptionVec_3 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_1_bits_uop_exceptionVec_4 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_1_bits_uop_exceptionVec_5 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_1_bits_uop_exceptionVec_6 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_1_bits_uop_exceptionVec_7 | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_1_bits_uop_flushPipe | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_1_bits_uop_fuOpType | [8:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_1_bits_uop_pdest | [7:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_1_bits_uop_replayInst | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_1_bits_uop_robIdx_flag | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_1_bits_uop_robIdx_value | [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_1_bits_uop_trigger | [3:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_1_bits_uop_v0Wen | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_1_bits_uop_vecWen | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_1_bits_uop_vlWen | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_1_bits_uop_vpu_nf | [2:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_1_bits_uop_vpu_veew | [1:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_1_bits_uop_vpu_vl | [7:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_1_bits_uop_vpu_vlmul | [2:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_1_bits_uop_vpu_vm | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_1_bits_uop_vpu_vma | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_1_bits_uop_vpu_vmask | [127:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_1_bits_uop_vpu_vsew | [1:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_1_bits_uop_vpu_vstart | [7:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_1_bits_uop_vpu_vta | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_1_bits_uop_vpu_vuopIdx | [6:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_1_bits_vdIdxInField | [2:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_writebackVldu_1_valid | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |

### io_mem_to_ooo_wakeup_agent_agent

- interface：`mem_ut/ver/ut/memblock/agent/io_mem_to_ooo_wakeup_agent_agent/src/io_mem_to_ooo_wakeup_agent_agent_interface.sv`。
- xaction：`mem_ut/ver/ut/memblock/agent/io_mem_to_ooo_wakeup_agent_agent/src/io_mem_to_ooo_wakeup_agent_agent_xaction.sv`。
- connect：`mem_ut/ver/ut/memblock/tb/io_mem_to_ooo_wakeup_agent_connect.sv`。
- monitor：`mem_ut/ver/ut/memblock/agent/io_mem_to_ooo_wakeup_agent_agent/src/io_mem_to_ooo_wakeup_agent_agent_monitor.sv`。
- driver：`mem_ut/ver/ut/memblock/agent/io_mem_to_ooo_wakeup_agent_agent/src/io_mem_to_ooo_wakeup_agent_agent_driver.sv`。

| 信号 | 位宽/维度 | interface方向 | transaction字段 | connect | connect方向/对象 | monitor采集 | driver驱动 |
|---|---|---|---|---|---|---|---|
| io_mem_to_ooo_wakeup_0_valid | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_wakeup_0_bits_rfWen | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_wakeup_0_bits_fpWen | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_wakeup_0_bits_pdest | [7:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_wakeup_1_valid | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_wakeup_1_bits_rfWen | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_wakeup_1_bits_fpWen | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_wakeup_1_bits_pdest | [7:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_wakeup_2_valid | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_wakeup_2_bits_rfWen | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_wakeup_2_bits_fpWen | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_wakeup_2_bits_pdest | [7:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |

### io_mem_to_ooo_iq_feedback_agent_agent

- interface：`mem_ut/ver/ut/memblock/agent/io_mem_to_ooo_iq_feedback_agent_agent/src/io_mem_to_ooo_iq_feedback_agent_agent_interface.sv`。
- xaction：`mem_ut/ver/ut/memblock/agent/io_mem_to_ooo_iq_feedback_agent_agent/src/io_mem_to_ooo_iq_feedback_agent_agent_xaction.sv`。
- connect：`mem_ut/ver/ut/memblock/tb/io_mem_to_ooo_iq_feedback_agent_connect.sv`。
- monitor：`mem_ut/ver/ut/memblock/agent/io_mem_to_ooo_iq_feedback_agent_agent/src/io_mem_to_ooo_iq_feedback_agent_agent_monitor.sv`。
- driver：`mem_ut/ver/ut/memblock/agent/io_mem_to_ooo_iq_feedback_agent_agent/src/io_mem_to_ooo_iq_feedback_agent_agent_driver.sv`。

| 信号 | 位宽/维度 | interface方向 | transaction字段 | connect | connect方向/对象 | monitor采集 | driver驱动 |
|---|---|---|---|---|---|---|---|
| io_mem_to_ooo_staIqFeedback_0_feedbackSlow_valid | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_staIqFeedback_0_feedbackSlow_bits_hit | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_staIqFeedback_0_feedbackSlow_bits_sqIdx_flag | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_staIqFeedback_0_feedbackSlow_bits_sqIdx_value | [`MEMBLOCK_DUT_SQ_VALUE_W-1:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_staIqFeedback_1_feedbackSlow_valid | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_staIqFeedback_1_feedbackSlow_bits_hit | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_staIqFeedback_1_feedbackSlow_bits_sqIdx_flag | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_staIqFeedback_1_feedbackSlow_bits_sqIdx_value | [`MEMBLOCK_DUT_SQ_VALUE_W-1:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_valid | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_hit | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_sqIdx_flag | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_sqIdx_value | [`MEMBLOCK_DUT_SQ_VALUE_W-1:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_lqIdx_flag | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_lqIdx_value | [`MEMBLOCK_DUT_LQ_VALUE_W-1:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_valid | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_hit | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_sqIdx_flag | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_sqIdx_value | [`MEMBLOCK_DUT_SQ_VALUE_W-1:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_lqIdx_flag | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_lqIdx_value | [`MEMBLOCK_DUT_LQ_VALUE_W-1:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_isVecPartReplay | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_vecReplayMask | [15:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_vecReplayMbIdx | [3:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_isVecPartReplay | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_vecReplayMask | [15:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_vecReplayMbIdx | [3:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |

### other_ctrl_agent_agent

- interface：`mem_ut/ver/ut/memblock/agent/other_ctrl_agent_agent/src/other_ctrl_agent_agent_interface.sv`。
- xaction：`mem_ut/ver/ut/memblock/agent/other_ctrl_agent_agent/src/other_ctrl_agent_agent_xaction.sv`。
- connect：`mem_ut/ver/ut/memblock/tb/other_ctrl_agent_connect.sv`。
- monitor：`mem_ut/ver/ut/memblock/agent/other_ctrl_agent_agent/src/other_ctrl_agent_agent_monitor.sv`。
- driver：`mem_ut/ver/ut/memblock/agent/other_ctrl_agent_agent/src/other_ctrl_agent_agent_driver.sv`。

| 信号 | 位宽/维度 | interface方向 | transaction字段 | connect | connect方向/对象 | monitor采集 | driver驱动 |
|---|---|---|---|---|---|---|---|
| io_hartId | [5:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_dcacheError_ecc_error_valid | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_dcacheError_ecc_error_bits | [47:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_uncacheError_ecc_error_valid | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_uncacheError_ecc_error_bits | [47:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_inner_reset_vector | [47:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_outer_reset_vector | [47:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_outer_l2_flush_en | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_outer_power_down_en | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_outer_cpu_critical_error | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_outer_msi_ack | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_inner_beu_errors_icache_ecc_error_valid | 1 | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_inner_beu_errors_icache_ecc_error_bits | [47:0] | drv_cb:output,mon_cb:input | 有 | 有 | IF->RTL | 有 | 有 |
| io_outer_beu_errors_icache_ecc_error_valid | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_outer_beu_errors_icache_ecc_error_bits | [47:0] | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_reset_backend | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |
| io_outer_cpu_halt | 1 | drv_cb:input,mon_cb:input | 有 | 有 | RTL->IF | 有 | 没有 |

### cmo_path_agent

- interface：`mem_ut/ver/ut/memblock/subagent/cmo_path_agent/src/cmo_path_agent_interface.sv`。
- xaction：`mem_ut/ver/ut/memblock/subagent/cmo_path_agent/src/cmo_path_agent_xaction.sv`。
- connect：`mem_ut/ver/ut/memblock/tb/cmo_path_agent_connect.sv`。
- monitor：`mem_ut/ver/ut/memblock/subagent/cmo_path_agent/src/cmo_path_agent_monitor.sv`。
- driver：`mem_ut/ver/ut/memblock/subagent/cmo_path_agent/src/cmo_path_agent_driver.sv`。

| 信号 | 位宽/维度 | interface方向 | transaction字段 | connect | connect方向/对象 | monitor采集 | driver驱动 |
|---|---|---|---|---|---|---|---|
| probes | $bits(cmo_path_probe_t)[CMO_PATH_PROBE_NUM] | mon_cb:input | 结构化probe/raw映射 | 有 | RTL->IF（结构化probes） | 有 | 没有 |

### frontend_bridge_agent

- interface 文件为 `mem_ut/ver/ut/memblock/agent/frontend_bridge_agent/src/frontend_bridge_agent_interface.sv`。
- xaction 文件为 `mem_ut/ver/ut/memblock/agent/frontend_bridge_agent/src/frontend_bridge_agent_xaction.sv`。
- connect 文件为 `mem_ut/ver/ut/memblock/tb/frontend_bridge_agent_connect.sv`。
- monitor 文件为 `mem_ut/ver/ut/memblock/agent/frontend_bridge_agent/src/frontend_bridge_agent_monitor.sv`。
- driver 文件为 `mem_ut/ver/ut/memblock/agent/frontend_bridge_agent/src/frontend_bridge_agent_driver.sv`。

三路接口按 icache、icachectrl、instr_uncache 排列。driver 在事务完成前记录实际报文，monitor 独立采样握手并统计。结构体按各端口实际位宽投影，未导出的成员在归一化视图补齐。

| 信号 | 位宽/维度 | interface方向 | transaction字段 | connect | connect方向/对象 | monitor采集 | driver驱动 |
|---|---|---|---|---|---|---|---|
| in_a_valid | 3 | driver 写 | 握手 | 有 | IF->RTL | 有 | 有 |
| in_a | 3 × frontend_bridge_a_t | driver 写 | expected_a | 有 | IF->RTL | 没有 | 有 |
| out_a_ready | 3 | driver 写 | stall_a 生成 | 有 | IF->RTL | 有 | 有 |
| out_d_valid | 3 | driver 写 | d_beats 与已发拍数生成 | 有 | IF->RTL | 有 | 有 |
| out_d | 3 × frontend_bridge_d_t | driver 写 | observed_a、d_data 合成 | 有 | IF->RTL | 没有 | 有 |
| in_d_ready | 3 | driver 写 | stall_d 生成 | 有 | IF->RTL，仅 icachectrl | 没有 | 有 |
| in_a_ready | 3 | sample_cb 读 | 握手 | 有 | RTL->IF | 有 | 没有 |
| out_a_valid | 3 | sample_cb 读 | 握手 | 有 | RTL->IF | 有 | 没有 |
| out_d_ready | 3 | sample_cb 读 | 握手 | 有 | RTL->IF | 有 | 没有 |
| in_d_valid | 3 | sample_cb 读 | 握手 | 有 | RTL->IF | 有 | 没有 |
| out_a | 3 × frontend_bridge_a_t | sample_cb 读 | observed_a | 有 | RTL->IF | 有 | 没有 |
| in_d | 3 × frontend_bridge_d_t | sample_cb 读 | observed_d、observed_d_count | 有 | RTL->IF | 有 | 没有 |
| actual_in_d_ready | 3 | sample_cb 读 | 握手 | 有 | icachectrl 回读，其余恒 1 | 有 | 没有 |

## 3. 缺失项汇总

以下是字面覆盖缺项，不等同于本次新增缺陷；纯output不需要driver，握手/local字段可能不进入xaction。原有缺项需要单独review，不在17端口适配中扩写功能。结构化映射已在逐信号表中单列。

| agent | 信号 | 缺项 | 判断/后续建议 |
|---|---|---|---|
| lintsissue_agent_agent | io_ooo_to_mem_issueLda_0_ready | driver驱动 | output/被动采集可合理无driver |
| lintsissue_agent_agent | io_ooo_to_mem_issueLda_1_ready | driver驱动 | output/被动采集可合理无driver |
| lintsissue_agent_agent | io_ooo_to_mem_issueLda_2_ready | driver驱动 | output/被动采集可合理无driver |
| lintsissue_agent_agent | io_ooo_to_mem_issueSta_0_ready | driver驱动 | output/被动采集可合理无driver |
| lintsissue_agent_agent | io_ooo_to_mem_issueSta_1_ready | driver驱动 | output/被动采集可合理无driver |
| lintsissue_agent_agent | io_ooo_to_mem_issueStd_0_ready | driver驱动 | output/被动采集可合理无driver |
| lintsissue_agent_agent | io_ooo_to_mem_issueStd_1_ready | driver驱动 | output/被动采集可合理无driver |
| vecissue_agent_agent | io_ooo_to_mem_issueVldu_0_ready | driver驱动 | output/被动采集可合理无driver |
| vecissue_agent_agent | io_ooo_to_mem_issueVldu_1_ready | driver驱动 | output/被动采集可合理无driver |
| sbuffer_agent_agent | auto_inner_buffers_out_a_valid | driver驱动 | output/被动采集可合理无driver |
| sbuffer_agent_agent | auto_inner_buffers_out_a_bits_opcode | driver驱动 | output/被动采集可合理无driver |
| sbuffer_agent_agent | auto_inner_buffers_out_a_bits_param | driver驱动 | output/被动采集可合理无driver |
| sbuffer_agent_agent | auto_inner_buffers_out_a_bits_size | driver驱动 | output/被动采集可合理无driver |
| sbuffer_agent_agent | auto_inner_buffers_out_a_bits_source | driver驱动 | output/被动采集可合理无driver |
| sbuffer_agent_agent | auto_inner_buffers_out_a_bits_address | driver驱动 | output/被动采集可合理无driver |
| sbuffer_agent_agent | auto_inner_buffers_out_a_bits_mask | driver驱动 | output/被动采集可合理无driver |
| sbuffer_agent_agent | auto_inner_buffers_out_a_bits_data | driver驱动 | output/被动采集可合理无driver |
| sbuffer_agent_agent | auto_inner_buffers_out_a_bits_corrupt | driver驱动 | output/被动采集可合理无driver |
| sbuffer_agent_agent | auto_inner_buffers_out_d_ready | driver驱动 | output/被动采集可合理无driver |
| dcache_agent_agent | auto_inner_dcache_client_out_a_valid | driver驱动 | output/被动采集可合理无driver |
| dcache_agent_agent | auto_inner_dcache_client_out_a_bits_opcode | driver驱动 | output/被动采集可合理无driver |
| dcache_agent_agent | auto_inner_dcache_client_out_a_bits_param | driver驱动 | output/被动采集可合理无driver |
| dcache_agent_agent | auto_inner_dcache_client_out_a_bits_size | driver驱动 | output/被动采集可合理无driver |
| dcache_agent_agent | auto_inner_dcache_client_out_a_bits_source | driver驱动 | output/被动采集可合理无driver |
| dcache_agent_agent | auto_inner_dcache_client_out_a_bits_address | driver驱动 | output/被动采集可合理无driver |
| dcache_agent_agent | auto_inner_dcache_client_out_a_bits_user_alias | driver驱动 | output/被动采集可合理无driver |
| dcache_agent_agent | auto_inner_dcache_client_out_a_bits_user_vaddr | driver驱动 | output/被动采集可合理无driver |
| dcache_agent_agent | auto_inner_dcache_client_out_a_bits_user_reqSource | driver驱动 | output/被动采集可合理无driver |
| dcache_agent_agent | auto_inner_dcache_client_out_a_bits_user_needHint | driver驱动 | output/被动采集可合理无driver |
| dcache_agent_agent | auto_inner_dcache_client_out_a_bits_echo_isKeyword | driver驱动 | output/被动采集可合理无driver |
| dcache_agent_agent | auto_inner_dcache_client_out_a_bits_mask | driver驱动 | output/被动采集可合理无driver |
| dcache_agent_agent | auto_inner_dcache_client_out_a_bits_data | driver驱动 | output/被动采集可合理无driver |
| dcache_agent_agent | auto_inner_dcache_client_out_a_bits_corrupt | driver驱动 | output/被动采集可合理无driver |
| dcache_agent_agent | auto_inner_dcache_client_out_b_ready | driver驱动 | output/被动采集可合理无driver |
| dcache_agent_agent | auto_inner_dcache_client_out_c_valid | driver驱动 | output/被动采集可合理无driver |
| dcache_agent_agent | auto_inner_dcache_client_out_c_bits_opcode | driver驱动 | output/被动采集可合理无driver |
| dcache_agent_agent | auto_inner_dcache_client_out_c_bits_param | driver驱动 | output/被动采集可合理无driver |
| dcache_agent_agent | auto_inner_dcache_client_out_c_bits_size | driver驱动 | output/被动采集可合理无driver |
| dcache_agent_agent | auto_inner_dcache_client_out_c_bits_source | driver驱动 | output/被动采集可合理无driver |
| dcache_agent_agent | auto_inner_dcache_client_out_c_bits_address | driver驱动 | output/被动采集可合理无driver |
| dcache_agent_agent | auto_inner_dcache_client_out_c_bits_user_alias | driver驱动 | output/被动采集可合理无driver |
| dcache_agent_agent | auto_inner_dcache_client_out_c_bits_user_vaddr | driver驱动 | output/被动采集可合理无driver |
| dcache_agent_agent | auto_inner_dcache_client_out_c_bits_user_reqSource | driver驱动 | output/被动采集可合理无driver |
| dcache_agent_agent | auto_inner_dcache_client_out_c_bits_user_needHint | driver驱动 | output/被动采集可合理无driver |
| dcache_agent_agent | auto_inner_dcache_client_out_c_bits_echo_isKeyword | driver驱动 | output/被动采集可合理无driver |
| dcache_agent_agent | auto_inner_dcache_client_out_c_bits_data | driver驱动 | output/被动采集可合理无driver |
| dcache_agent_agent | auto_inner_dcache_client_out_c_bits_corrupt | driver驱动 | output/被动采集可合理无driver |
| dcache_agent_agent | auto_inner_dcache_client_out_d_ready | driver驱动 | output/被动采集可合理无driver |
| dcache_agent_agent | auto_inner_dcache_client_out_e_valid | driver驱动 | output/被动采集可合理无driver |
| dcache_agent_agent | auto_inner_dcache_client_out_e_bits_sink | driver驱动 | output/被动采集可合理无driver |
| L2tlb_agent_agent | io_ptw_req_0_ready | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_req_0_valid | monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_req_0_bits_vpn | monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_req_0_bits_s2xlate | monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | split_load_req_valid | transaction字段,monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | split_load_req_ready | transaction字段,monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | split_load_req_rob_flag | transaction字段,monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | split_load_req_rob_value | transaction字段,monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | split_load_req_fullva | transaction字段,monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | split_load_req_misalign_need_wakeup | transaction字段,monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | split_load_resp_valid | transaction字段,monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | split_load_resp_rob_flag | transaction字段,monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | split_load_resp_rob_value | transaction字段,monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | split_load_resp_vaddr | transaction字段,monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | split_load_resp_nc | transaction字段,monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | split_load_resp_mmio | transaction字段,monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | split_load_resp_need_replay | transaction字段,monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | split_load_resp_misalign_need_wakeup | transaction字段,monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | lu1_split_data_valid | transaction字段,monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | lu1_split_data_rob_flag | transaction字段,monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | lu1_split_data_rob_value | transaction字段,monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | lu1_split_data_vaddr | transaction字段,monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | lu1_split_data_cache_eligible | transaction字段,monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | lu1_tlb_req_valid | transaction字段,monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | lu1_tlb_req_fullva | transaction字段,monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | lu1_tlb_req_frm_mabuf | transaction字段,monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | lu1_tlb_req_rob_flag | transaction字段,monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | lu1_tlb_req_rob_value | transaction字段,monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | lu1_tlb_req_kill | transaction字段,monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | lu1_ptw_req_valid | transaction字段,monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | lu1_ptw_req_vpn | transaction字段,monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | lu1_ptw_req_s2xlate | transaction字段,monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | split_store_req_valid | transaction字段,monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | split_store_req_ready | transaction字段,monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | split_store_req_rob_flag | transaction字段,monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | split_store_req_rob_value | transaction字段,monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | split_store_req_vaddr | transaction字段,monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | stu0_tlb_req_valid | transaction字段,monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | stu0_tlb_req_frm_mabuf | transaction字段,monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | stu0_tlb_req_rob_flag | transaction字段,monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | stu0_tlb_req_rob_value | transaction字段,monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | stu0_tlb_req_vaddr | transaction字段,monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | stu0_ptw_req_valid | transaction字段,monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | stu0_ptw_req_vpn | transaction字段,monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | stu0_ptw_req_s2xlate | transaction字段,monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_valid | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s2xlate | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s1_entry_tag | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s1_entry_asid | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s1_entry_vmid | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s1_entry_n | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s1_entry_pbmt | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s1_entry_perm_d | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s1_entry_perm_a | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s1_entry_perm_g | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s1_entry_perm_u | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s1_entry_perm_x | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s1_entry_perm_w | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s1_entry_perm_r | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s1_entry_level | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s1_entry_v | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s1_entry_ppn | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s1_addr_low | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s1_ppn_low_0 | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s1_ppn_low_1 | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s1_ppn_low_2 | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s1_ppn_low_3 | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s1_ppn_low_4 | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s1_ppn_low_5 | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s1_ppn_low_6 | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s1_ppn_low_7 | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s1_valididx_0 | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s1_valididx_1 | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s1_valididx_2 | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s1_valididx_3 | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s1_valididx_4 | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s1_valididx_5 | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s1_valididx_6 | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s1_valididx_7 | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s1_pteidx_0 | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s1_pteidx_1 | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s1_pteidx_2 | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s1_pteidx_3 | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s1_pteidx_4 | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s1_pteidx_5 | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s1_pteidx_6 | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s1_pteidx_7 | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s1_pf | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s1_af | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s2_entry_tag | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s2_entry_vmid | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s2_entry_n | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s2_entry_pbmt | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s2_entry_ppn | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s2_entry_perm_d | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s2_entry_perm_a | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s2_entry_perm_g | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s2_entry_perm_u | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s2_entry_perm_x | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s2_entry_perm_w | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s2_entry_perm_r | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s2_entry_level | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s2_gpf | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| L2tlb_agent_agent | io_ptw_resp_bits_s2_gaf | monitor采集 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| itlb_agent_agent | io_fetch_to_mem_itlb_req_0_ready | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_valid | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s2xlate | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s1_entry_tag | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s1_entry_asid | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s1_entry_vmid | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s1_entry_n | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s1_entry_pbmt | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s1_entry_perm_d | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s1_entry_perm_a | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s1_entry_perm_g | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s1_entry_perm_u | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s1_entry_perm_x | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s1_entry_perm_w | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s1_entry_perm_r | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s1_entry_level | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s1_entry_v | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s1_entry_ppn | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s1_addr_low | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s1_ppn_low_0 | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s1_ppn_low_1 | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s1_ppn_low_2 | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s1_ppn_low_3 | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s1_ppn_low_4 | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s1_ppn_low_5 | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s1_ppn_low_6 | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s1_ppn_low_7 | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s1_valididx_0 | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s1_valididx_1 | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s1_valididx_2 | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s1_valididx_3 | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s1_valididx_4 | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s1_valididx_5 | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s1_valididx_6 | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s1_valididx_7 | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s1_pteidx_0 | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s1_pteidx_1 | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s1_pteidx_2 | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s1_pteidx_3 | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s1_pteidx_4 | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s1_pteidx_5 | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s1_pteidx_6 | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s1_pteidx_7 | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s1_pf | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s1_af | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s2_entry_tag | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s2_entry_vmid | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s2_entry_n | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s2_entry_pbmt | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s2_entry_ppn | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s2_entry_perm_d | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s2_entry_perm_a | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s2_entry_perm_g | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s2_entry_perm_u | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s2_entry_perm_x | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s2_entry_perm_w | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s2_entry_perm_r | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s2_entry_level | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s2_gpf | driver驱动 | output/被动采集可合理无driver |
| itlb_agent_agent | io_fetch_to_mem_itlb_resp_bits_s2_gaf | driver驱动 | output/被动采集可合理无driver |
| prefetch_agent_agent | auto_inner_l3_pf_sender_out_addr | driver驱动 | output/被动采集可合理无driver |
| prefetch_agent_agent | auto_inner_l3_pf_sender_out_addr_valid | driver驱动 | output/被动采集可合理无driver |
| prefetch_agent_agent | auto_inner_l2_pf_sender_out_addr | driver驱动 | output/被动采集可合理无driver |
| prefetch_agent_agent | auto_inner_l2_pf_sender_out_pf_source | driver驱动 | output/被动采集可合理无driver |
| prefetch_agent_agent | auto_inner_l2_pf_sender_out_addr_valid | driver驱动 | output/被动采集可合理无driver |
| prefetch_agent_agent | io_ifetchPrefetch_0_valid | driver驱动 | output/被动采集可合理无driver |
| prefetch_agent_agent | io_ifetchPrefetch_0_bits_vaddr | driver驱动 | output/被动采集可合理无driver |
| prefetch_agent_agent | io_ifetchPrefetch_1_valid | driver驱动 | output/被动采集可合理无driver |
| prefetch_agent_agent | io_ifetchPrefetch_1_bits_vaddr | driver驱动 | output/被动采集可合理无driver |
| prefetch_agent_agent | io_ifetchPrefetch_2_valid | driver驱动 | output/被动采集可合理无driver |
| prefetch_agent_agent | io_ifetchPrefetch_2_bits_vaddr | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_ctrl_agent_agent | io_mem_to_ooo_topToBackendBypass_hartId | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_ctrl_agent_agent | io_mem_to_ooo_topToBackendBypass_externalInterrupt_mtip | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_ctrl_agent_agent | io_mem_to_ooo_topToBackendBypass_externalInterrupt_msip | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_ctrl_agent_agent | io_mem_to_ooo_topToBackendBypass_externalInterrupt_meip | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_ctrl_agent_agent | io_mem_to_ooo_topToBackendBypass_externalInterrupt_seip | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_ctrl_agent_agent | io_mem_to_ooo_topToBackendBypass_externalInterrupt_debug | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_ctrl_agent_agent | io_mem_to_ooo_topToBackendBypass_externalInterrupt_nmi_nmi_31 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_ctrl_agent_agent | io_mem_to_ooo_topToBackendBypass_externalInterrupt_nmi_nmi_43 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_ctrl_agent_agent | io_mem_to_ooo_topToBackendBypass_msiInfo_valid | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_ctrl_agent_agent | io_mem_to_ooo_topToBackendBypass_msiInfo_bits | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_ctrl_agent_agent | io_mem_to_ooo_topToBackendBypass_clintTime_valid | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_ctrl_agent_agent | io_mem_to_ooo_topToBackendBypass_clintTime_bits | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_ctrl_agent_agent | io_mem_to_ooo_topToBackendBypass_l2FlushDone | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_ctrl_agent_agent | io_mem_to_ooo_lqCancelCnt | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_ctrl_agent_agent | io_mem_to_ooo_sqCancelCnt | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_ctrl_agent_agent | io_mem_to_ooo_sqDeq | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_ctrl_agent_agent | io_mem_to_ooo_lqDeq | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_ctrl_agent_agent | io_mem_to_ooo_lqDeqPtr_flag | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_ctrl_agent_agent | io_mem_to_ooo_lqDeqPtr_value | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_ctrl_agent_agent | io_mem_to_ooo_memoryViolation_valid | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_ctrl_agent_agent | io_mem_to_ooo_memoryViolation_bits_ftqIdx_flag | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_ctrl_agent_agent | io_mem_to_ooo_memoryViolation_bits_ftqIdx_value | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_ctrl_agent_agent | io_mem_to_ooo_memoryViolation_bits_ftqOffset | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_ctrl_agent_agent | io_mem_to_ooo_memoryViolation_bits_isRVC | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_ctrl_agent_agent | io_mem_to_ooo_memoryViolation_bits_level | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_ctrl_agent_agent | io_mem_to_ooo_memoryViolation_bits_robIdx_flag | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_ctrl_agent_agent | io_mem_to_ooo_memoryViolation_bits_robIdx_value | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_ctrl_agent_agent | io_mem_to_ooo_sbIsEmpty | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_ctrl_agent_agent | io_mem_to_ooo_lsqio_vaddr | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_ctrl_agent_agent | io_mem_to_ooo_lsqio_gpaddr | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_ctrl_agent_agent | io_mem_to_ooo_lsqio_isForVSnonLeafPTE | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_ctrl_agent_agent | io_mem_to_ooo_ldCancel_0_ld2Cancel | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_ctrl_agent_agent | io_mem_to_ooo_ldCancel_1_ld2Cancel | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_ctrl_agent_agent | io_mem_to_ooo_ldCancel_2_ld2Cancel | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_ctrl_agent_agent | io_mem_to_ooo_lsqio_loadMmioUop_0_robIdx_value | monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | io_mem_to_ooo_lsqio_loadMmioUop_1_robIdx_value | monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | io_mem_to_ooo_lsqio_loadMmioUop_2_robIdx_value | monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | io_mem_to_ooo_lsqio_loadMmio_0 | monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | io_mem_to_ooo_lsqio_loadMmio_1 | monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | io_mem_to_ooo_lsqio_loadMmio_2 | monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | io_mem_to_ooo_lsqio_storeMmio | monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | io_mem_to_ooo_lsqio_storeMmioUop_robIdx_value | monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | rollback_winner_vec | transaction字段,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | rollback_candidate_valid | transaction字段,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | rollback_candidate_rob_flag | transaction字段,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | rollback_candidate_rob_value | transaction字段,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | rollback_candidate_level | transaction字段,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | rollback_lu_vp_match_fail | transaction字段,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | rollback_lu_ldld_resp_valid | transaction字段,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | rollback_lu_rep_frm_fetch | transaction字段,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | rollback_lu_ldld_rep_inst | transaction字段,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | rollback_lu_frm_mis_flush | transaction字段,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | rollback_uncache_can_allocate | transaction字段,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | rollback_raw_store_valid | transaction字段,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | rollback_raw_store_rob_flag | transaction字段,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | rollback_raw_store_rob_value | transaction字段,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | rollback_raw_store_paddr | transaction字段,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | rollback_raw_store_mask | transaction字段,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | uncache_lq_req_valid | transaction字段,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | uncache_lq_state | transaction字段,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | uncache_lq_rob_flag | transaction字段,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | uncache_lq_rob_value | transaction字段,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | uncache_lq_slave_valid | transaction字段,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | uncache_lq_slave_id | transaction字段,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | uncache_lq_need_flush | transaction字段,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | uncache_lq_need_flush_reg | transaction字段,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | uncache_lq_flush | transaction字段,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | uncache_lq_nc_out_valid | transaction字段,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | uncache_lq_mmio_out_valid | transaction字段,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | uncache_lq_free_mask | transaction字段,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | uncache_top_nc | transaction字段,monitor采集,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | uncache_top_valid | transaction字段,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | uncache_top_inflight | transaction字段,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | uncache_top_wait_same | transaction字段,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | uncache_top_wait_return | transaction字段,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | uncache_top_lsq_id_resp_valid | transaction字段,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | uncache_top_lsq_id_resp_mid | transaction字段,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | uncache_top_lsq_id_resp_sid | transaction字段,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | uncache_top_lsq_resp_valid | transaction字段,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | uncache_top_lsq_resp_ready | transaction字段,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | uncache_top_lsq_resp_id | transaction字段,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | uncache_top_a_valid | transaction字段,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | uncache_top_a_ready | transaction字段,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | uncache_top_a_source | transaction字段,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | uncache_top_d_valid | transaction字段,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_ctrl_agent_agent | uncache_top_d_source | transaction字段,driver驱动 | 既有设计需按用途另案判断；本轮新增字段见专项校验 |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_0_valid | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_3 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_0 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_1 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_2 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_8 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_9 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_10 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_11 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_12 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_14 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_16 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_17 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_18 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_20 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_22 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_4 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_5 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_6 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_7 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_13 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_15 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_19 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_21 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_23 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_0_bits_uop_trigger | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_0_bits_uop_rfWen | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_0_bits_uop_fpWen | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_0_bits_uop_flushPipe | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_0_bits_uop_pdest | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_0_bits_uop_robIdx_flag | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_0_bits_uop_robIdx_value | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_0_bits_uop_replayInst | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_0_bits_data | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_0_bits_isFromLoadUnit | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_0_bits_debug_isMMIO | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_0_bits_debug_isNCIO | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_0_bits_debug_isPerfCnt | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_1_valid | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_1_bits_uop_exceptionVec_3 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_1_bits_uop_exceptionVec_4 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_1_bits_uop_exceptionVec_5 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_1_bits_uop_exceptionVec_13 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_1_bits_uop_exceptionVec_19 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_1_bits_uop_exceptionVec_21 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_1_bits_uop_trigger | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_1_bits_uop_rfWen | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_1_bits_uop_fpWen | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_1_bits_uop_flushPipe | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_1_bits_uop_pdest | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_1_bits_uop_robIdx_flag | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_1_bits_uop_robIdx_value | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_1_bits_uop_replayInst | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_1_bits_data | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_1_bits_debug_isMMIO | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_1_bits_debug_isNCIO | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_1_bits_debug_isPerfCnt | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_2_valid | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_2_bits_uop_exceptionVec_3 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_2_bits_uop_exceptionVec_4 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_2_bits_uop_exceptionVec_5 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_2_bits_uop_exceptionVec_13 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_2_bits_uop_exceptionVec_19 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_2_bits_uop_exceptionVec_21 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_2_bits_uop_trigger | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_2_bits_uop_rfWen | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_2_bits_uop_fpWen | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_2_bits_uop_flushPipe | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_2_bits_uop_pdest | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_2_bits_uop_robIdx_flag | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_2_bits_uop_robIdx_value | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_2_bits_uop_replayInst | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_2_bits_data | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_2_bits_debug_isMMIO | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_2_bits_debug_isNCIO | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackLda_2_bits_debug_isPerfCnt | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackSta_0_valid | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_0 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_1 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_2 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_3 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_4 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_5 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_6 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_7 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_8 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_9 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_10 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_11 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_12 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_13 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_14 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_15 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_16 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_17 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_18 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_19 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_20 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_21 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_22 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_23 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackSta_0_bits_uop_trigger | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackSta_0_bits_uop_flushPipe | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackSta_0_bits_uop_robIdx_flag | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackSta_0_bits_uop_robIdx_value | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackSta_0_bits_debug_isMMIO | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackSta_0_bits_debug_isNCIO | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackSta_1_valid | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackSta_1_bits_uop_exceptionVec_3 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackSta_1_bits_uop_exceptionVec_6 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackSta_1_bits_uop_exceptionVec_7 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackSta_1_bits_uop_exceptionVec_15 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackSta_1_bits_uop_exceptionVec_19 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackSta_1_bits_uop_exceptionVec_23 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackSta_1_bits_uop_trigger | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackSta_1_bits_uop_robIdx_flag | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackSta_1_bits_uop_robIdx_value | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackSta_1_bits_debug_isMMIO | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackSta_1_bits_debug_isNCIO | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackStd_0_valid | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackStd_0_bits_uop_robIdx_value | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackStd_1_valid | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_int_wb_agent_agent | io_mem_to_ooo_writebackStd_1_bits_uop_robIdx_value | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_0_bits_data | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_0_bits_debug_isMMIO | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_0_bits_debug_isNCIO | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_0_bits_debug_isPerfCnt | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_0_bits_uop_exceptionVec_13 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_0_bits_uop_exceptionVec_15 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_0_bits_uop_exceptionVec_19 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_0_bits_uop_exceptionVec_21 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_0_bits_uop_exceptionVec_23 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_0_bits_uop_exceptionVec_3 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_0_bits_uop_exceptionVec_4 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_0_bits_uop_exceptionVec_5 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_0_bits_uop_exceptionVec_6 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_0_bits_uop_exceptionVec_7 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_0_bits_uop_flushPipe | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_0_bits_uop_fuOpType | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_0_bits_uop_pdest | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_0_bits_uop_replayInst | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_0_bits_uop_robIdx_flag | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_0_bits_uop_robIdx_value | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_0_bits_uop_trigger | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_0_bits_uop_v0Wen | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_0_bits_uop_vecWen | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_0_bits_uop_vlWen | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_0_bits_uop_vpu_nf | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_0_bits_uop_vpu_veew | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_0_bits_uop_vpu_vl | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_0_bits_uop_vpu_vlmul | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_0_bits_uop_vpu_vm | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_0_bits_uop_vpu_vma | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_0_bits_uop_vpu_vmask | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_0_bits_uop_vpu_vsew | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_0_bits_uop_vpu_vstart | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_0_bits_uop_vpu_vta | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_0_bits_uop_vpu_vuopIdx | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_0_bits_vdIdxInField | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_0_valid | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_1_bits_data | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_1_bits_uop_exceptionVec_13 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_1_bits_uop_exceptionVec_15 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_1_bits_uop_exceptionVec_19 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_1_bits_uop_exceptionVec_21 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_1_bits_uop_exceptionVec_23 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_1_bits_uop_exceptionVec_3 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_1_bits_uop_exceptionVec_4 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_1_bits_uop_exceptionVec_5 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_1_bits_uop_exceptionVec_6 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_1_bits_uop_exceptionVec_7 | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_1_bits_uop_flushPipe | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_1_bits_uop_fuOpType | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_1_bits_uop_pdest | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_1_bits_uop_replayInst | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_1_bits_uop_robIdx_flag | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_1_bits_uop_robIdx_value | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_1_bits_uop_trigger | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_1_bits_uop_v0Wen | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_1_bits_uop_vecWen | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_1_bits_uop_vlWen | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_1_bits_uop_vpu_nf | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_1_bits_uop_vpu_veew | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_1_bits_uop_vpu_vl | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_1_bits_uop_vpu_vlmul | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_1_bits_uop_vpu_vm | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_1_bits_uop_vpu_vma | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_1_bits_uop_vpu_vmask | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_1_bits_uop_vpu_vsew | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_1_bits_uop_vpu_vstart | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_1_bits_uop_vpu_vta | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_1_bits_uop_vpu_vuopIdx | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_1_bits_vdIdxInField | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_vec_wb_agent_agent | io_mem_to_ooo_writebackVldu_1_valid | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_wakeup_agent_agent | io_mem_to_ooo_wakeup_0_valid | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_wakeup_agent_agent | io_mem_to_ooo_wakeup_0_bits_rfWen | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_wakeup_agent_agent | io_mem_to_ooo_wakeup_0_bits_fpWen | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_wakeup_agent_agent | io_mem_to_ooo_wakeup_0_bits_pdest | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_wakeup_agent_agent | io_mem_to_ooo_wakeup_1_valid | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_wakeup_agent_agent | io_mem_to_ooo_wakeup_1_bits_rfWen | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_wakeup_agent_agent | io_mem_to_ooo_wakeup_1_bits_fpWen | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_wakeup_agent_agent | io_mem_to_ooo_wakeup_1_bits_pdest | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_wakeup_agent_agent | io_mem_to_ooo_wakeup_2_valid | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_wakeup_agent_agent | io_mem_to_ooo_wakeup_2_bits_rfWen | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_wakeup_agent_agent | io_mem_to_ooo_wakeup_2_bits_fpWen | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_wakeup_agent_agent | io_mem_to_ooo_wakeup_2_bits_pdest | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_iq_feedback_agent_agent | io_mem_to_ooo_staIqFeedback_0_feedbackSlow_valid | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_iq_feedback_agent_agent | io_mem_to_ooo_staIqFeedback_0_feedbackSlow_bits_hit | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_iq_feedback_agent_agent | io_mem_to_ooo_staIqFeedback_0_feedbackSlow_bits_sqIdx_flag | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_iq_feedback_agent_agent | io_mem_to_ooo_staIqFeedback_0_feedbackSlow_bits_sqIdx_value | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_iq_feedback_agent_agent | io_mem_to_ooo_staIqFeedback_1_feedbackSlow_valid | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_iq_feedback_agent_agent | io_mem_to_ooo_staIqFeedback_1_feedbackSlow_bits_hit | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_iq_feedback_agent_agent | io_mem_to_ooo_staIqFeedback_1_feedbackSlow_bits_sqIdx_flag | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_iq_feedback_agent_agent | io_mem_to_ooo_staIqFeedback_1_feedbackSlow_bits_sqIdx_value | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_iq_feedback_agent_agent | io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_valid | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_iq_feedback_agent_agent | io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_hit | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_iq_feedback_agent_agent | io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_sqIdx_flag | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_iq_feedback_agent_agent | io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_sqIdx_value | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_iq_feedback_agent_agent | io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_lqIdx_flag | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_iq_feedback_agent_agent | io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_lqIdx_value | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_iq_feedback_agent_agent | io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_valid | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_iq_feedback_agent_agent | io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_hit | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_iq_feedback_agent_agent | io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_sqIdx_flag | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_iq_feedback_agent_agent | io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_sqIdx_value | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_iq_feedback_agent_agent | io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_lqIdx_flag | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_iq_feedback_agent_agent | io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_lqIdx_value | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_iq_feedback_agent_agent | io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_isVecPartReplay | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_iq_feedback_agent_agent | io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_vecReplayMask | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_iq_feedback_agent_agent | io_mem_to_ooo_vstuIqFeedback_0_feedbackSlow_bits_vecReplayMbIdx | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_iq_feedback_agent_agent | io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_isVecPartReplay | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_iq_feedback_agent_agent | io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_vecReplayMask | driver驱动 | output/被动采集可合理无driver |
| io_mem_to_ooo_iq_feedback_agent_agent | io_mem_to_ooo_vstuIqFeedback_1_feedbackSlow_bits_vecReplayMbIdx | driver驱动 | output/被动采集可合理无driver |
| other_ctrl_agent_agent | io_dcacheError_ecc_error_valid | driver驱动 | output/被动采集可合理无driver |
| other_ctrl_agent_agent | io_dcacheError_ecc_error_bits | driver驱动 | output/被动采集可合理无driver |
| other_ctrl_agent_agent | io_uncacheError_ecc_error_valid | driver驱动 | output/被动采集可合理无driver |
| other_ctrl_agent_agent | io_uncacheError_ecc_error_bits | driver驱动 | output/被动采集可合理无driver |
| other_ctrl_agent_agent | io_inner_reset_vector | driver驱动 | output/被动采集可合理无driver |
| other_ctrl_agent_agent | io_outer_l2_flush_en | driver驱动 | output/被动采集可合理无driver |
| other_ctrl_agent_agent | io_outer_power_down_en | driver驱动 | output/被动采集可合理无driver |
| other_ctrl_agent_agent | io_outer_cpu_critical_error | driver驱动 | output/被动采集可合理无driver |
| other_ctrl_agent_agent | io_outer_msi_ack | driver驱动 | output/被动采集可合理无driver |
| other_ctrl_agent_agent | io_outer_beu_errors_icache_ecc_error_valid | driver驱动 | output/被动采集可合理无driver |
| other_ctrl_agent_agent | io_outer_beu_errors_icache_ecc_error_bits | driver驱动 | output/被动采集可合理无driver |
| other_ctrl_agent_agent | io_reset_backend | driver驱动 | output/被动采集可合理无driver |
| other_ctrl_agent_agent | io_outer_cpu_halt | driver驱动 | output/被动采集可合理无driver |
| cmo_path_agent | probes | driver驱动 | output/被动采集可合理无driver |

所有登记agent均存在driver/monitor源码；输出agent保留空driver是已有拓扑，不表示应驱动DUT输出。
| frontend_bridge_agent | in_a_valid | 无独立事务字段 | 驱动侧生成，monitor 采实际握手及返回报文 |
| frontend_bridge_agent | in_a | monitor 未直接读取 | 驱动侧生成，monitor 采实际握手及返回报文 |
| frontend_bridge_agent | out_a_ready |  | 驱动侧生成，monitor 采实际握手及返回报文 |
| frontend_bridge_agent | out_d_valid |  | 驱动侧生成，monitor 采实际握手及返回报文 |
| frontend_bridge_agent | out_d | monitor 未直接读取 | 驱动侧生成，monitor 采实际握手及返回报文 |
| frontend_bridge_agent | in_d_ready | monitor 未直接读取 | 驱动侧生成，monitor 采实际握手及返回报文 |
| frontend_bridge_agent | in_a_ready | 无独立事务字段、无 driver 驱动 | DUT 输出，由 monitor 采样 |
| frontend_bridge_agent | out_a_valid | 无独立事务字段、无 driver 驱动 | DUT 输出，由 monitor 采样 |
| frontend_bridge_agent | out_d_ready | 无独立事务字段、无 driver 驱动 | DUT 输出，由 monitor 采样 |
| frontend_bridge_agent | in_d_valid | 无独立事务字段、无 driver 驱动 | DUT 输出，由 monitor 采样 |
| frontend_bridge_agent | out_a | 无 driver 驱动 | DUT 输出，由 monitor 采样 |
| frontend_bridge_agent | in_d | 无 driver 驱动 | DUT 输出，由 monitor 采样 |
| frontend_bridge_agent | actual_in_d_ready | 无独立事务字段、无 driver 驱动 | 回读有效 ready |

## 4. DUT顶层未归属agent端口

未归属表示活动connect中无该顶层端口字面归属；本地时钟/复位及既有tie-off单独列出。本轮17个新增端口全部归入既有agent。其余既有项不据此创建新agent。

| 端口 | 方向 | 位宽 | tb连接 | 默认源 | 分类/建议 |
|---|---|---|---|---|---|
| clock | input | 1 | clk | wire/无显式初值 | 本地clock/reset控制，已有owner |
| reset | input | 1 | ~tc_if.rst_n | wire/无显式初值 | 本地clock/reset控制，已有owner |
| auto_inner_ptw_to_l2_buffer_out_a_ready | input | 1 | auto_inner_ptw_to_l2_buffer_out_a_ready | 1'b1 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| auto_inner_ptw_to_l2_buffer_out_a_valid | output | 1 | auto_inner_ptw_to_l2_buffer_out_a_valid | wire/无显式初值 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| auto_inner_ptw_to_l2_buffer_out_a_bits_opcode | output | [3:0] | auto_inner_ptw_to_l2_buffer_out_a_bits_opcode | wire/无显式初值 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| auto_inner_ptw_to_l2_buffer_out_a_bits_param | output | [2:0] | auto_inner_ptw_to_l2_buffer_out_a_bits_param | wire/无显式初值 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| auto_inner_ptw_to_l2_buffer_out_a_bits_size | output | [2:0] | auto_inner_ptw_to_l2_buffer_out_a_bits_size | wire/无显式初值 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| auto_inner_ptw_to_l2_buffer_out_a_bits_source | output | [3:0] | auto_inner_ptw_to_l2_buffer_out_a_bits_source | wire/无显式初值 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| auto_inner_ptw_to_l2_buffer_out_a_bits_address | output | [47:0] | auto_inner_ptw_to_l2_buffer_out_a_bits_address | wire/无显式初值 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| auto_inner_ptw_to_l2_buffer_out_a_bits_user_reqSource | output | [4:0] | auto_inner_ptw_to_l2_buffer_out_a_bits_user_reqSource | wire/无显式初值 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| auto_inner_ptw_to_l2_buffer_out_a_bits_mask | output | [31:0] | auto_inner_ptw_to_l2_buffer_out_a_bits_mask | wire/无显式初值 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| auto_inner_ptw_to_l2_buffer_out_a_bits_data | output | [255:0] | auto_inner_ptw_to_l2_buffer_out_a_bits_data | wire/无显式初值 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| auto_inner_ptw_to_l2_buffer_out_a_bits_corrupt | output | 1 | auto_inner_ptw_to_l2_buffer_out_a_bits_corrupt | wire/无显式初值 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| auto_inner_ptw_to_l2_buffer_out_d_ready | output | 1 | auto_inner_ptw_to_l2_buffer_out_d_ready | wire/无显式初值 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| auto_inner_ptw_to_l2_buffer_out_d_valid | input | 1 | auto_inner_ptw_to_l2_buffer_out_d_valid | '0 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| auto_inner_ptw_to_l2_buffer_out_d_bits_opcode | input | [3:0] | auto_inner_ptw_to_l2_buffer_out_d_bits_opcode | '0 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| auto_inner_ptw_to_l2_buffer_out_d_bits_param | input | [1:0] | auto_inner_ptw_to_l2_buffer_out_d_bits_param | '0 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| auto_inner_ptw_to_l2_buffer_out_d_bits_size | input | [2:0] | auto_inner_ptw_to_l2_buffer_out_d_bits_size | '0 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| auto_inner_ptw_to_l2_buffer_out_d_bits_source | input | [3:0] | auto_inner_ptw_to_l2_buffer_out_d_bits_source | '0 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| auto_inner_ptw_to_l2_buffer_out_d_bits_sink | input | [9:0] | auto_inner_ptw_to_l2_buffer_out_d_bits_sink | '0 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| auto_inner_ptw_to_l2_buffer_out_d_bits_denied | input | 1 | auto_inner_ptw_to_l2_buffer_out_d_bits_denied | '0 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| auto_inner_ptw_to_l2_buffer_out_d_bits_data | input | [255:0] | auto_inner_ptw_to_l2_buffer_out_d_bits_data | '0 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| auto_inner_ptw_to_l2_buffer_out_d_bits_corrupt | input | 1 | auto_inner_ptw_to_l2_buffer_out_d_bits_corrupt | '0 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| auto_inner_debug_int_sink_in_0 | input | 1 | auto_inner_debug_int_sink_in_0 | '0 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| io_ooo_to_mem_tlbCsr_pfRefresh_enable | input | 1 | io_ooo_to_mem_tlbCsr_pfRefresh_enable | 1'b1 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| io_ooo_to_mem_csrCtrl_tso_enable | input | 1 | io_ooo_to_mem_csrCtrl_tso_enable | 1'b0 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| io_l2_tlb_req_req_valid | input | 1 | io_l2_tlb_req_req_valid | '0 | L2侧查询/保护边界；input需独立requestor/常量源，不属于DTLB responder |
| io_l2_tlb_req_req_bits_vaddr | input | [49:0] | io_l2_tlb_req_req_bits_vaddr | '0 | L2侧查询/保护边界；input需独立requestor/常量源，不属于DTLB responder |
| io_l2_tlb_req_req_bits_cmd | input | [2:0] | io_l2_tlb_req_req_bits_cmd | '0 | L2侧查询/保护边界；input需独立requestor/常量源，不属于DTLB responder |
| io_l2_tlb_req_req_bits_kill | input | 1 | io_l2_tlb_req_req_bits_kill | '0 | L2侧查询/保护边界；input需独立requestor/常量源，不属于DTLB responder |
| io_l2_tlb_req_req_bits_fromHwPrefetch | input | 1 | io_l2_tlb_req_req_bits_fromHwPrefetch | '0 | L2侧查询/保护边界；input需独立requestor/常量源，不属于DTLB responder |
| io_l2_tlb_req_req_bits_no_translate | input | 1 | io_l2_tlb_req_req_bits_no_translate | '0 | L2侧查询/保护边界；input需独立requestor/常量源，不属于DTLB responder |
| io_l2_tlb_req_resp_valid | output | 1 | io_l2_tlb_req_resp_valid | wire/无显式初值 | L2侧查询/保护边界；input需独立requestor/常量源，不属于DTLB responder |
| io_l2_tlb_req_resp_bits_paddr_0 | output | [47:0] | io_l2_tlb_req_resp_bits_paddr_0 | wire/无显式初值 | L2侧查询/保护边界；input需独立requestor/常量源，不属于DTLB responder |
| io_l2_tlb_req_resp_bits_pbmt_0 | output | [1:0] | io_l2_tlb_req_resp_bits_pbmt_0 | wire/无显式初值 | L2侧查询/保护边界；input需独立requestor/常量源，不属于DTLB responder |
| io_l2_tlb_req_resp_bits_miss | output | 1 | io_l2_tlb_req_resp_bits_miss | wire/无显式初值 | L2侧查询/保护边界；input需独立requestor/常量源，不属于DTLB responder |
| io_l2_tlb_req_resp_bits_excp_0_gpf_ld | output | 1 | io_l2_tlb_req_resp_bits_excp_0_gpf_ld | wire/无显式初值 | L2侧查询/保护边界；input需独立requestor/常量源，不属于DTLB responder |
| io_l2_tlb_req_resp_bits_excp_0_pf_ld | output | 1 | io_l2_tlb_req_resp_bits_excp_0_pf_ld | wire/无显式初值 | L2侧查询/保护边界；input需独立requestor/常量源，不属于DTLB responder |
| io_l2_tlb_req_resp_bits_excp_0_af_ld | output | 1 | io_l2_tlb_req_resp_bits_excp_0_af_ld | wire/无显式初值 | L2侧查询/保护边界；input需独立requestor/常量源，不属于DTLB responder |
| io_l2_pmp_resp_ld | output | 1 | io_l2_pmp_resp_ld | wire/无显式初值 | L2侧查询/保护边界；input需独立requestor/常量源，不属于DTLB responder |
| io_l2_pmp_resp_mmio | output | 1 | io_l2_pmp_resp_mmio | wire/无显式初值 | L2侧查询/保护边界；input需独立requestor/常量源，不属于DTLB responder |
| io_fromTopToBackend_msiInfo_valid | input | 1 | io_fromTopToBackend_msiInfo_valid | '0 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| io_fromTopToBackend_msiInfo_bits | input | [11:0] | io_fromTopToBackend_msiInfo_bits | '0 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| io_fromTopToBackend_clintTime_valid | input | 1 | io_fromTopToBackend_clintTime_valid | '0 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| io_fromTopToBackend_clintTime_bits | input | [63:0] | io_fromTopToBackend_clintTime_bits | '0 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| io_inner_hc_perfEvents_0_value | output | [5:0] | io_inner_hc_perfEvents_0_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_1_value | output | [5:0] | io_inner_hc_perfEvents_1_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_2_value | output | [5:0] | io_inner_hc_perfEvents_2_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_3_value | output | [5:0] | io_inner_hc_perfEvents_3_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_4_value | output | [5:0] | io_inner_hc_perfEvents_4_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_5_value | output | [5:0] | io_inner_hc_perfEvents_5_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_6_value | output | [5:0] | io_inner_hc_perfEvents_6_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_7_value | output | [5:0] | io_inner_hc_perfEvents_7_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_8_value | output | [5:0] | io_inner_hc_perfEvents_8_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_9_value | output | [5:0] | io_inner_hc_perfEvents_9_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_10_value | output | [5:0] | io_inner_hc_perfEvents_10_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_11_value | output | [5:0] | io_inner_hc_perfEvents_11_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_12_value | output | [5:0] | io_inner_hc_perfEvents_12_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_13_value | output | [5:0] | io_inner_hc_perfEvents_13_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_14_value | output | [5:0] | io_inner_hc_perfEvents_14_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_15_value | output | [5:0] | io_inner_hc_perfEvents_15_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_16_value | output | [5:0] | io_inner_hc_perfEvents_16_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_17_value | output | [5:0] | io_inner_hc_perfEvents_17_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_18_value | output | [5:0] | io_inner_hc_perfEvents_18_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_19_value | output | [5:0] | io_inner_hc_perfEvents_19_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_20_value | output | [5:0] | io_inner_hc_perfEvents_20_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_21_value | output | [5:0] | io_inner_hc_perfEvents_21_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_22_value | output | [5:0] | io_inner_hc_perfEvents_22_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_23_value | output | [5:0] | io_inner_hc_perfEvents_23_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_24_value | output | [5:0] | io_inner_hc_perfEvents_24_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_25_value | output | [5:0] | io_inner_hc_perfEvents_25_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_26_value | output | [5:0] | io_inner_hc_perfEvents_26_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_27_value | output | [5:0] | io_inner_hc_perfEvents_27_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_28_value | output | [5:0] | io_inner_hc_perfEvents_28_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_29_value | output | [5:0] | io_inner_hc_perfEvents_29_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_30_value | output | [5:0] | io_inner_hc_perfEvents_30_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_31_value | output | [5:0] | io_inner_hc_perfEvents_31_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_32_value | output | [5:0] | io_inner_hc_perfEvents_32_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_33_value | output | [5:0] | io_inner_hc_perfEvents_33_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_34_value | output | [5:0] | io_inner_hc_perfEvents_34_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_35_value | output | [5:0] | io_inner_hc_perfEvents_35_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_36_value | output | [5:0] | io_inner_hc_perfEvents_36_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_37_value | output | [5:0] | io_inner_hc_perfEvents_37_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_38_value | output | [5:0] | io_inner_hc_perfEvents_38_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_39_value | output | [5:0] | io_inner_hc_perfEvents_39_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_40_value | output | [5:0] | io_inner_hc_perfEvents_40_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_41_value | output | [5:0] | io_inner_hc_perfEvents_41_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_42_value | output | [5:0] | io_inner_hc_perfEvents_42_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_43_value | output | [5:0] | io_inner_hc_perfEvents_43_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_44_value | output | [5:0] | io_inner_hc_perfEvents_44_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_45_value | output | [5:0] | io_inner_hc_perfEvents_45_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_46_value | output | [5:0] | io_inner_hc_perfEvents_46_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_47_value | output | [5:0] | io_inner_hc_perfEvents_47_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_48_value | output | [5:0] | io_inner_hc_perfEvents_48_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_49_value | output | [5:0] | io_inner_hc_perfEvents_49_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_50_value | output | [5:0] | io_inner_hc_perfEvents_50_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_51_value | output | [5:0] | io_inner_hc_perfEvents_51_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_52_value | output | [5:0] | io_inner_hc_perfEvents_52_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_53_value | output | [5:0] | io_inner_hc_perfEvents_53_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_54_value | output | [5:0] | io_inner_hc_perfEvents_54_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_55_value | output | [5:0] | io_inner_hc_perfEvents_55_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_56_value | output | [5:0] | io_inner_hc_perfEvents_56_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_57_value | output | [5:0] | io_inner_hc_perfEvents_57_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_58_value | output | [5:0] | io_inner_hc_perfEvents_58_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_59_value | output | [5:0] | io_inner_hc_perfEvents_59_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_60_value | output | [5:0] | io_inner_hc_perfEvents_60_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_61_value | output | [5:0] | io_inner_hc_perfEvents_61_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_62_value | output | [5:0] | io_inner_hc_perfEvents_62_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_63_value | output | [5:0] | io_inner_hc_perfEvents_63_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_64_value | output | [5:0] | io_inner_hc_perfEvents_64_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_65_value | output | [5:0] | io_inner_hc_perfEvents_65_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_66_value | output | [5:0] | io_inner_hc_perfEvents_66_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_inner_hc_perfEvents_67_value | output | [5:0] | io_inner_hc_perfEvents_67_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_1_value | input | [5:0] | io_outer_hc_perfEvents_1_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_2_value | input | [5:0] | io_outer_hc_perfEvents_2_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_3_value | input | [5:0] | io_outer_hc_perfEvents_3_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_4_value | input | [5:0] | io_outer_hc_perfEvents_4_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_5_value | input | [5:0] | io_outer_hc_perfEvents_5_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_6_value | input | [5:0] | io_outer_hc_perfEvents_6_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_7_value | input | [5:0] | io_outer_hc_perfEvents_7_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_8_value | input | [5:0] | io_outer_hc_perfEvents_8_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_9_value | input | [5:0] | io_outer_hc_perfEvents_9_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_10_value | input | [5:0] | io_outer_hc_perfEvents_10_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_11_value | input | [5:0] | io_outer_hc_perfEvents_11_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_12_value | input | [5:0] | io_outer_hc_perfEvents_12_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_13_value | input | [5:0] | io_outer_hc_perfEvents_13_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_14_value | input | [5:0] | io_outer_hc_perfEvents_14_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_15_value | input | [5:0] | io_outer_hc_perfEvents_15_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_16_value | input | [5:0] | io_outer_hc_perfEvents_16_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_17_value | input | [5:0] | io_outer_hc_perfEvents_17_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_18_value | input | [5:0] | io_outer_hc_perfEvents_18_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_19_value | input | [5:0] | io_outer_hc_perfEvents_19_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_20_value | input | [5:0] | io_outer_hc_perfEvents_20_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_21_value | input | [5:0] | io_outer_hc_perfEvents_21_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_22_value | input | [5:0] | io_outer_hc_perfEvents_22_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_23_value | input | [5:0] | io_outer_hc_perfEvents_23_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_24_value | input | [5:0] | io_outer_hc_perfEvents_24_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_25_value | input | [5:0] | io_outer_hc_perfEvents_25_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_26_value | input | [5:0] | io_outer_hc_perfEvents_26_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_27_value | input | [5:0] | io_outer_hc_perfEvents_27_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_28_value | input | [5:0] | io_outer_hc_perfEvents_28_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_29_value | input | [5:0] | io_outer_hc_perfEvents_29_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_30_value | input | [5:0] | io_outer_hc_perfEvents_30_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_31_value | input | [5:0] | io_outer_hc_perfEvents_31_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_32_value | input | [5:0] | io_outer_hc_perfEvents_32_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_33_value | input | [5:0] | io_outer_hc_perfEvents_33_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_34_value | input | [5:0] | io_outer_hc_perfEvents_34_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_35_value | input | [5:0] | io_outer_hc_perfEvents_35_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_36_value | input | [5:0] | io_outer_hc_perfEvents_36_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_37_value | input | [5:0] | io_outer_hc_perfEvents_37_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_38_value | input | [5:0] | io_outer_hc_perfEvents_38_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_39_value | input | [5:0] | io_outer_hc_perfEvents_39_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_40_value | input | [5:0] | io_outer_hc_perfEvents_40_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_41_value | input | [5:0] | io_outer_hc_perfEvents_41_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_42_value | input | [5:0] | io_outer_hc_perfEvents_42_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_43_value | input | [5:0] | io_outer_hc_perfEvents_43_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_44_value | input | [5:0] | io_outer_hc_perfEvents_44_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_45_value | input | [5:0] | io_outer_hc_perfEvents_45_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_46_value | input | [5:0] | io_outer_hc_perfEvents_46_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_47_value | input | [5:0] | io_outer_hc_perfEvents_47_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_48_value | input | [5:0] | io_outer_hc_perfEvents_48_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_49_value | input | [5:0] | io_outer_hc_perfEvents_49_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_50_value | input | [5:0] | io_outer_hc_perfEvents_50_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_51_value | input | [5:0] | io_outer_hc_perfEvents_51_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_52_value | input | [5:0] | io_outer_hc_perfEvents_52_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_53_value | input | [5:0] | io_outer_hc_perfEvents_53_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_54_value | input | [5:0] | io_outer_hc_perfEvents_54_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_55_value | input | [5:0] | io_outer_hc_perfEvents_55_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_56_value | input | [5:0] | io_outer_hc_perfEvents_56_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_57_value | input | [5:0] | io_outer_hc_perfEvents_57_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_58_value | input | [5:0] | io_outer_hc_perfEvents_58_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_59_value | input | [5:0] | io_outer_hc_perfEvents_59_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_60_value | input | [5:0] | io_outer_hc_perfEvents_60_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_61_value | input | [5:0] | io_outer_hc_perfEvents_61_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_62_value | input | [5:0] | io_outer_hc_perfEvents_62_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_63_value | input | [5:0] | io_outer_hc_perfEvents_63_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_64_value | input | [5:0] | io_outer_hc_perfEvents_64_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_65_value | input | [5:0] | io_outer_hc_perfEvents_65_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_66_value | input | [5:0] | io_outer_hc_perfEvents_66_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_67_value | input | [5:0] | io_outer_hc_perfEvents_67_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_hc_perfEvents_68_value | input | [5:0] | io_outer_hc_perfEvents_68_value | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_outer_l2PfCtrl_l2_pf_master_en | output | 1 | io_outer_l2PfCtrl_l2_pf_master_en | wire/无显式初值 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| io_outer_l2PfCtrl_l2_pf_recv_en | output | 1 | io_outer_l2PfCtrl_l2_pf_recv_en | wire/无显式初值 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| io_outer_l2PfCtrl_l2_pbop_en | output | 1 | io_outer_l2PfCtrl_l2_pbop_en | wire/无显式初值 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| io_outer_l2PfCtrl_l2_vbop_en | output | 1 | io_outer_l2PfCtrl_l2_vbop_en | wire/无显式初值 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| io_outer_l2PfCtrl_l2_tp_en | output | 1 | io_outer_l2PfCtrl_l2_tp_en | wire/无显式初值 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| io_outer_l2PfCtrl_l2_pf_delay_latency | output | [9:0] | io_outer_l2PfCtrl_l2_pf_delay_latency | wire/无显式初值 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| io_resetInFrontendBypass_fromFrontend | input | 1 | io_resetInFrontendBypass_fromFrontend | '0 | trace/旁路控制；先确认语义及输入owner |
| io_resetInFrontendBypass_toL2Top | output | 1 | io_resetInFrontendBypass_toL2Top | wire/无显式初值 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_fromBackend_fromEncoder_enable | output | 1 | io_traceCoreInterfaceBypass_fromBackend_fromEncoder_enable | wire/无显式初值 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_fromBackend_fromEncoder_stall | output | 1 | io_traceCoreInterfaceBypass_fromBackend_fromEncoder_stall | wire/无显式初值 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_fromBackend_toEncoder_priv | input | [2:0] | io_traceCoreInterfaceBypass_fromBackend_toEncoder_priv | '0 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_fromBackend_toEncoder_mstatus | input | [63:0] | io_traceCoreInterfaceBypass_fromBackend_toEncoder_mstatus | '0 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_fromBackend_toEncoder_trap_cause | input | [63:0] | io_traceCoreInterfaceBypass_fromBackend_toEncoder_trap_cause | '0 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_fromBackend_toEncoder_trap_tval | input | [49:0] | io_traceCoreInterfaceBypass_fromBackend_toEncoder_trap_tval | '0 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_fromBackend_toEncoder_groups_0_valid | input | 1 | io_traceCoreInterfaceBypass_fromBackend_toEncoder_groups_0_valid | '0 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_fromBackend_toEncoder_groups_0_bits_iaddr | input | [49:0] | io_traceCoreInterfaceBypass_fromBackend_toEncoder_groups_0_bits_iaddr | '0 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_fromBackend_toEncoder_groups_0_bits_ftqOffset | input | [3:0] | io_traceCoreInterfaceBypass_fromBackend_toEncoder_groups_0_bits_ftqOffset | '0 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_fromBackend_toEncoder_groups_0_bits_itype | input | [3:0] | io_traceCoreInterfaceBypass_fromBackend_toEncoder_groups_0_bits_itype | '0 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_fromBackend_toEncoder_groups_0_bits_iretire | input | [6:0] | io_traceCoreInterfaceBypass_fromBackend_toEncoder_groups_0_bits_iretire | '0 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_fromBackend_toEncoder_groups_0_bits_ilastsize | input | 1 | io_traceCoreInterfaceBypass_fromBackend_toEncoder_groups_0_bits_ilastsize | '0 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_fromBackend_toEncoder_groups_1_valid | input | 1 | io_traceCoreInterfaceBypass_fromBackend_toEncoder_groups_1_valid | '0 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_fromBackend_toEncoder_groups_1_bits_iaddr | input | [49:0] | io_traceCoreInterfaceBypass_fromBackend_toEncoder_groups_1_bits_iaddr | '0 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_fromBackend_toEncoder_groups_1_bits_ftqOffset | input | [3:0] | io_traceCoreInterfaceBypass_fromBackend_toEncoder_groups_1_bits_ftqOffset | '0 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_fromBackend_toEncoder_groups_1_bits_itype | input | [3:0] | io_traceCoreInterfaceBypass_fromBackend_toEncoder_groups_1_bits_itype | '0 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_fromBackend_toEncoder_groups_1_bits_iretire | input | [6:0] | io_traceCoreInterfaceBypass_fromBackend_toEncoder_groups_1_bits_iretire | '0 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_fromBackend_toEncoder_groups_1_bits_ilastsize | input | 1 | io_traceCoreInterfaceBypass_fromBackend_toEncoder_groups_1_bits_ilastsize | '0 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_fromBackend_toEncoder_groups_2_valid | input | 1 | io_traceCoreInterfaceBypass_fromBackend_toEncoder_groups_2_valid | '0 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_fromBackend_toEncoder_groups_2_bits_iaddr | input | [49:0] | io_traceCoreInterfaceBypass_fromBackend_toEncoder_groups_2_bits_iaddr | '0 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_fromBackend_toEncoder_groups_2_bits_ftqOffset | input | [3:0] | io_traceCoreInterfaceBypass_fromBackend_toEncoder_groups_2_bits_ftqOffset | '0 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_fromBackend_toEncoder_groups_2_bits_itype | input | [3:0] | io_traceCoreInterfaceBypass_fromBackend_toEncoder_groups_2_bits_itype | '0 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_fromBackend_toEncoder_groups_2_bits_iretire | input | [6:0] | io_traceCoreInterfaceBypass_fromBackend_toEncoder_groups_2_bits_iretire | '0 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_fromBackend_toEncoder_groups_2_bits_ilastsize | input | 1 | io_traceCoreInterfaceBypass_fromBackend_toEncoder_groups_2_bits_ilastsize | '0 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_toL2Top_fromEncoder_enable | input | 1 | io_traceCoreInterfaceBypass_toL2Top_fromEncoder_enable | '0 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_toL2Top_fromEncoder_stall | input | 1 | io_traceCoreInterfaceBypass_toL2Top_fromEncoder_stall | '0 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_toL2Top_toEncoder_priv | output | [2:0] | io_traceCoreInterfaceBypass_toL2Top_toEncoder_priv | wire/无显式初值 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_toL2Top_toEncoder_mstatus | output | [63:0] | io_traceCoreInterfaceBypass_toL2Top_toEncoder_mstatus | wire/无显式初值 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_toL2Top_toEncoder_trap_cause | output | [63:0] | io_traceCoreInterfaceBypass_toL2Top_toEncoder_trap_cause | wire/无显式初值 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_toL2Top_toEncoder_trap_tval | output | [49:0] | io_traceCoreInterfaceBypass_toL2Top_toEncoder_trap_tval | wire/无显式初值 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_toL2Top_toEncoder_groups_0_valid | output | 1 | io_traceCoreInterfaceBypass_toL2Top_toEncoder_groups_0_valid | wire/无显式初值 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_toL2Top_toEncoder_groups_0_bits_iaddr | output | [49:0] | io_traceCoreInterfaceBypass_toL2Top_toEncoder_groups_0_bits_iaddr | wire/无显式初值 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_toL2Top_toEncoder_groups_0_bits_itype | output | [3:0] | io_traceCoreInterfaceBypass_toL2Top_toEncoder_groups_0_bits_itype | wire/无显式初值 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_toL2Top_toEncoder_groups_0_bits_iretire | output | [6:0] | io_traceCoreInterfaceBypass_toL2Top_toEncoder_groups_0_bits_iretire | wire/无显式初值 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_toL2Top_toEncoder_groups_0_bits_ilastsize | output | 1 | io_traceCoreInterfaceBypass_toL2Top_toEncoder_groups_0_bits_ilastsize | wire/无显式初值 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_toL2Top_toEncoder_groups_1_valid | output | 1 | io_traceCoreInterfaceBypass_toL2Top_toEncoder_groups_1_valid | wire/无显式初值 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_toL2Top_toEncoder_groups_1_bits_iaddr | output | [49:0] | io_traceCoreInterfaceBypass_toL2Top_toEncoder_groups_1_bits_iaddr | wire/无显式初值 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_toL2Top_toEncoder_groups_1_bits_itype | output | [3:0] | io_traceCoreInterfaceBypass_toL2Top_toEncoder_groups_1_bits_itype | wire/无显式初值 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_toL2Top_toEncoder_groups_1_bits_iretire | output | [6:0] | io_traceCoreInterfaceBypass_toL2Top_toEncoder_groups_1_bits_iretire | wire/无显式初值 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_toL2Top_toEncoder_groups_1_bits_ilastsize | output | 1 | io_traceCoreInterfaceBypass_toL2Top_toEncoder_groups_1_bits_ilastsize | wire/无显式初值 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_toL2Top_toEncoder_groups_2_valid | output | 1 | io_traceCoreInterfaceBypass_toL2Top_toEncoder_groups_2_valid | wire/无显式初值 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_toL2Top_toEncoder_groups_2_bits_iaddr | output | [49:0] | io_traceCoreInterfaceBypass_toL2Top_toEncoder_groups_2_bits_iaddr | wire/无显式初值 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_toL2Top_toEncoder_groups_2_bits_itype | output | [3:0] | io_traceCoreInterfaceBypass_toL2Top_toEncoder_groups_2_bits_itype | wire/无显式初值 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_toL2Top_toEncoder_groups_2_bits_iretire | output | [6:0] | io_traceCoreInterfaceBypass_toL2Top_toEncoder_groups_2_bits_iretire | wire/无显式初值 | trace/旁路控制；先确认语义及输入owner |
| io_traceCoreInterfaceBypass_toL2Top_toEncoder_groups_2_bits_ilastsize | output | 1 | io_traceCoreInterfaceBypass_toL2Top_toEncoder_groups_2_bits_ilastsize | wire/无显式初值 | trace/旁路控制；先确认语义及输入owner |
| io_wfi_wfiReq | input | 1 | io_wfi_wfiReq | '0 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| io_wfi_wfiSafe | output | 1 | io_wfi_wfiSafe | wire/无显式初值 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| io_topDownInfo_fromL2Top_l2Miss | input | 1 | io_topDownInfo_fromL2Top_l2Miss | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_topDownInfo_fromL2Top_l3Miss | input | 1 | io_topDownInfo_fromL2Top_l3Miss | '0 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_topDownInfo_toBackend_replayAllocate | output | 1 | io_topDownInfo_toBackend_replayAllocate | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_topDownInfo_toBackend_sqFull | output | 1 | io_topDownInfo_toBackend_sqFull | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_topDownInfo_toBackend_sbFull | output | 1 | io_topDownInfo_toBackend_sbFull | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_topDownInfo_toBackend_l1Miss | output | 1 | io_topDownInfo_toBackend_l1Miss | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_topDownInfo_toBackend_l2TopMiss_l2Miss | output | 1 | io_topDownInfo_toBackend_l2TopMiss_l2Miss | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_topDownInfo_toBackend_l2TopMiss_l3Miss | output | 1 | io_topDownInfo_toBackend_l2TopMiss_l3Miss | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_dft_ram_hold | input | 1 | io_dft_ram_hold | '0 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| io_dft_ram_bypass | input | 1 | io_dft_ram_bypass | '0 | trace/旁路控制；先确认语义及输入owner |
| io_dft_ram_bp_clken | input | 1 | io_dft_ram_bp_clken | '0 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| io_dft_ram_aux_clk | input | 1 | io_dft_ram_aux_clk | '0 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| io_dft_ram_aux_ckbp | input | 1 | io_dft_ram_aux_ckbp | '0 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| io_dft_ram_mcp_hold | input | 1 | io_dft_ram_mcp_hold | '0 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| io_dft_cgen | input | 1 | io_dft_cgen | '0 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| io_dft_reset_lgc_rst_n | input | 1 | io_dft_reset_lgc_rst_n | 1'b1 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| io_dft_reset_mode | input | 1 | io_dft_reset_mode | '0 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| io_dft_reset_scan_mode | input | 1 | io_dft_reset_scan_mode | '0 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| io_dft_frnt_ram_hold | output | 1 | io_dft_frnt_ram_hold | wire/无显式初值 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| io_dft_frnt_ram_bypass | output | 1 | io_dft_frnt_ram_bypass | wire/无显式初值 | trace/旁路控制；先确认语义及输入owner |
| io_dft_frnt_ram_bp_clken | output | 1 | io_dft_frnt_ram_bp_clken | wire/无显式初值 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| io_dft_frnt_ram_aux_clk | output | 1 | io_dft_frnt_ram_aux_clk | wire/无显式初值 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| io_dft_frnt_ram_aux_ckbp | output | 1 | io_dft_frnt_ram_aux_ckbp | wire/无显式初值 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| io_dft_frnt_ram_mcp_hold | output | 1 | io_dft_frnt_ram_mcp_hold | wire/无显式初值 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| io_dft_frnt_cgen | output | 1 | io_dft_frnt_cgen | wire/无显式初值 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| io_dft_reset_frnt_lgc_rst_n | output | 1 | io_dft_reset_frnt_lgc_rst_n | wire/无显式初值 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| io_dft_reset_frnt_mode | output | 1 | io_dft_reset_frnt_mode | wire/无显式初值 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| io_dft_reset_frnt_scan_mode | output | 1 | io_dft_reset_frnt_scan_mode | wire/无显式初值 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| io_dft_bcknd_cgen | output | 1 | io_dft_bcknd_cgen | wire/无显式初值 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| io_dft_reset_bcknd_lgc_rst_n | output | 1 | io_dft_reset_bcknd_lgc_rst_n | wire/无显式初值 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| io_dft_reset_bcknd_mode | output | 1 | io_dft_reset_bcknd_mode | wire/无显式初值 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| io_dft_reset_bcknd_scan_mode | output | 1 | io_dft_reset_bcknd_scan_mode | wire/无显式初值 | 既有未归属项，需另案语义分类；input需driver/外部源 |
| io_perf_0_value | output | [5:0] | io_perf_0_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_perf_1_value | output | [5:0] | io_perf_1_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_perf_2_value | output | [5:0] | io_perf_2_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_perf_3_value | output | [5:0] | io_perf_3_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_perf_4_value | output | [5:0] | io_perf_4_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_perf_5_value | output | [5:0] | io_perf_5_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_perf_6_value | output | [5:0] | io_perf_6_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |
| io_perf_7_value | output | [5:0] | io_perf_7_value | wire/无显式初值 | 性能事件；output可被动monitor，input需激励/常量源 |

## 5. 统计、复查及边界

2026-12-16 主线的 22 个 agent 共 1152 个显式 interface 字段。1354 个 DUT 顶层端口中有 1078 个归属 agent，276 个列于第 4 节，含本地时钟、复位等。原矩阵中 88 个前端桥端口现归属 frontend_bridge_agent，其中 41 个输入由连接层连续赋值。原未归属清单另有 85 个 auto_inner 端口已通过宏接入，对照第 2 节逐项去重，其中 dcache 53 个、sbuffer 20 个、int_sink 7 个、prefetch 5 个。

`sub_env/dcachectrl_env/dcachectrl_connect.svh` 的 94 条内部探针按宏展开后单独核对。原矩阵 1986 条交接路径加上前端桥和探针，共 2168 条，包含 17 条新增端口。与旧版相比，2151 条既有路径的声明方向、类型和位宽逐项一致。

原始 2026-12-10 矩阵和评审见 `/nfs/home/lixiangrui/.tmp/coverage_all_20261209/latest_v2_retest_20261210`。本轮路径清单见 `/nfs/home/lixiangrui/.tmp/v2dut.nrM0eWtp/adapt_connect_paths.json`，静态检查见 `/nfs/home/lixiangrui/.tmp/v2dut.nrM0eWtp/adapt_static_checks.json`，动态结果见[实现复核](../../../plan/test_framework/review_doc/do/memblock_v2_latest_dut_adapt_implementation_review_20261210.md)。端口的静态归属仅反映接线，运行时握手以对应场景的监测记录为准。
