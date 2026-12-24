//=========================================================
//File name    : memblock_dispatch_types.sv
//Author       : OpenAI_Codex
//Module name  : memblock_dispatch_types
//Discribution : shared dispatch framework typedefs
//Date         : 2026-05-18
//=========================================================
`ifndef MEMBLOCK_DISPATCH_TYPES__SV
`define MEMBLOCK_DISPATCH_TYPES__SV

`include "memblock_compile_params.svh"

localparam int unsigned MEMBLOCK_ROB_SIZE = `MEMBLOCK_DUT_ROB_SIZE;
localparam int unsigned MEMBLOCK_LQ_SIZE  = `MEMBLOCK_DUT_LQ_SIZE;
localparam int unsigned MEMBLOCK_SQ_SIZE  = `MEMBLOCK_DUT_SQ_SIZE;
localparam int unsigned MEMBLOCK_COMMIT_WIDTH = `MEMBLOCK_DUT_COMMIT_WIDTH;

// 中文注释：CSR sequence 参数的冻结快照。plus.sv 集中解析，seq_csr_common
// 统一校验并持有不可变副本，每次 initial/dynamic action 只接收一份值拷贝。
typedef struct {
    int init_satp_bare_wt, init_satp_sv39_wt, init_satp_sv48_wt;
    int init_vsatp_bare_wt, init_vsatp_sv39_wt, init_vsatp_sv48_wt;
    int init_hgatp_bare_wt, init_hgatp_sv39x4_wt, init_hgatp_sv48x4_wt;
    int init_satp_asid_min, init_satp_asid_max;
    int init_vsatp_asid_min, init_vsatp_asid_max;
    int init_hgatp_vmid_min, init_hgatp_vmid_max;
    int init_mxr_0_wt, init_mxr_1_wt;
    int init_sum_0_wt, init_sum_1_wt;
    int init_vmxr_0_wt, init_vmxr_1_wt;
    int init_vsum_0_wt, init_vsum_1_wt;
    int init_priv_virt_0_wt, init_priv_virt_1_wt;
    int init_priv_imode_u_wt, init_priv_imode_s_wt, init_priv_imode_m_wt;
    int init_priv_dmode_u_wt, init_priv_dmode_s_wt, init_priv_dmode_m_wt;
    // 中文注释：初始SPVP分布及动态独立使能；关闭动态修改时保持committed值。
    int init_spvp_0_wt, init_spvp_1_wt;
    bit change_spvp_enable;
    int change_spvp_0_wt, change_spvp_1_wt;
    int enable_l1d_pf_0_wt, enable_l1d_pf_1_wt;
    int enable_l1d_pf_agt_0_wt, enable_l1d_pf_agt_1_wt;
    int enable_l1d_pf_pht_0_wt, enable_l1d_pf_pht_1_wt;
    int enable_l1d_pf_stride_0_wt, enable_l1d_pf_stride_1_wt;
    int enable_l2_pf_master_0_wt, enable_l2_pf_master_1_wt;
    int enable_l2_pf_recv_0_wt, enable_l2_pf_recv_1_wt;
    int enable_l2_pf_pbop_0_wt, enable_l2_pf_pbop_1_wt;
    int enable_l2_pf_vbop_0_wt, enable_l2_pf_vbop_1_wt;
    int enable_ldld_vio_0_wt, enable_ldld_vio_1_wt;
    int enable_cache_error_0_wt, enable_cache_error_1_wt;
    int enable_uncache_outstanding_0_wt, enable_uncache_outstanding_1_wt;
    int enable_misalign_ld_0_wt, enable_misalign_ld_1_wt;
    int enable_misalign_st_0_wt, enable_misalign_st_1_wt;
    bit change_satp_enable, change_vsatp_enable, change_hgatp_enable;
    bit change_permission_enable, change_priv_context_enable, change_pmp_pma_enable;
    int change_satp_bare_wt, change_satp_sv39_wt, change_satp_sv48_wt;
    int change_vsatp_bare_wt, change_vsatp_sv39_wt, change_vsatp_sv48_wt;
    int change_hgatp_bare_wt, change_hgatp_sv39x4_wt, change_hgatp_sv48x4_wt;
    int change_satp_asid_min, change_satp_asid_max;
    int change_vsatp_asid_min, change_vsatp_asid_max;
    int change_hgatp_vmid_min, change_hgatp_vmid_max;
    int change_mxr_0_wt, change_mxr_1_wt;
    int change_sum_0_wt, change_sum_1_wt;
    int change_vmxr_0_wt, change_vmxr_1_wt;
    int change_vsum_0_wt, change_vsum_1_wt;
    int change_priv_virt_0_wt, change_priv_virt_1_wt;
    int change_priv_imode_u_wt, change_priv_imode_s_wt, change_priv_imode_m_wt;
    int change_priv_dmode_u_wt, change_priv_dmode_s_wt, change_priv_dmode_m_wt;
    bit pmp_pma_exception_enable;
    bit [63:0] pmp_pma_exception_base, pmp_pma_exception_range;
    int pmp_exception_r_0_wt, pmp_exception_r_1_wt;
    int pmp_exception_w_0_wt, pmp_exception_w_1_wt;
    int pmp_exception_x_0_wt, pmp_exception_x_1_wt;
    int pma_exception_c_0_wt, pma_exception_c_1_wt;
    int pma_exception_atomic_0_wt, pma_exception_atomic_1_wt;
} memblock_csr_sequence_cfg_t;

// 中文注释：由 CSR 随机器一次求解得到的 PMA/PMP 区域与属性，write plan、
// monitor 回放 model 和最终提交确认共同使用同一份 profile。
typedef struct {
    bit          valid;
    bit          exception_enable;
    bit [63:0]   normal_base;
    bit [63:0]   normal_range;
    bit [63:0]   exception_base;
    bit [63:0]   exception_range;
    bit          pmp_r;
    bit          pmp_w;
    bit          pmp_x;
    bit          pma_c;
    bit          pma_atomic;
} memblock_csr_pmp_pma_profile_t;

// 中文注释：generic CSR write 的原子拍描述；sequence 按队列顺序发送，model
// 只根据 monitor 观测回放，不能由 sequence 直接修改。
typedef struct {
    bit          valid;
    bit [11:0]   addr;
    bit [63:0]   data;
} memblock_csr_write_beat_t;

// 中文注释：DUT物理LSQ enqueue slot和scalar issue pipe数量。
// interface/driver/scheduler直接消费这些编译期常量；runtime plus只能调小行为使用量。
localparam int unsigned MEMBLOCK_DUT_LSQ_ENQ_SLOT_NUM = `MEMBLOCK_DUT_LSQ_ENQ_SLOT_NUM;
localparam int unsigned MEMBLOCK_DUT_LSQ_LD_ENQ_WIDTH = `MEMBLOCK_DUT_LSQ_LD_ENQ_WIDTH;
localparam int unsigned MEMBLOCK_DUT_LSQ_ST_ENQ_WIDTH = `MEMBLOCK_DUT_LSQ_ST_ENQ_WIDTH;
localparam int unsigned MEMBLOCK_DUT_LOAD_PIPE_NUM    = `MEMBLOCK_DUT_LOAD_PIPE_NUM;
localparam int unsigned MEMBLOCK_DUT_STA_PIPE_NUM     = `MEMBLOCK_DUT_STA_PIPE_NUM;
localparam int unsigned MEMBLOCK_DUT_STD_PIPE_NUM     = `MEMBLOCK_DUT_STD_PIPE_NUM;
localparam int unsigned MEMBLOCK_DUT_LOAD_PORT_BASE   = `MEMBLOCK_DUT_LOAD_PORT_BASE;
localparam int unsigned MEMBLOCK_DUT_STA_PORT_BASE =
    MEMBLOCK_DUT_LOAD_PORT_BASE + MEMBLOCK_DUT_LOAD_PIPE_NUM;
localparam int unsigned MEMBLOCK_DUT_STD_PORT_BASE =
    MEMBLOCK_DUT_STA_PORT_BASE + MEMBLOCK_DUT_STA_PIPE_NUM;
localparam int unsigned MEMBLOCK_DUT_SCALAR_ISSUE_PORT_NUM =
    MEMBLOCK_DUT_STD_PORT_BASE + MEMBLOCK_DUT_STD_PIPE_NUM;
localparam int unsigned MEMBLOCK_DUT_SCALAR_ISSUE_MASK_W =
    MEMBLOCK_DUT_SCALAR_ISSUE_PORT_NUM;
localparam int unsigned MEMBLOCK_DUT_MMIO_LOAD_PORT_NUM = `MEMBLOCK_DUT_MMIO_LOAD_PORT_NUM;
// 中文注释：两个外部 memory responder 的物理 response record 上限。
// 设置：由 V2 compile profile 宏固定；使用：DCache/Uncache scheduler 准入时直接读取。
// 作用：避免 runtime plus 生成超过 DUT in-flight 能力的 request 接收行为。
localparam int unsigned MEMBLOCK_DUT_DCACHE_A_MAX_OUTSTANDING =
    `MEMBLOCK_DUT_DCACHE_A_MAX_OUTSTANDING;
localparam int unsigned MEMBLOCK_DUT_UNCACHE_MAX_OUTSTANDING =
    `MEMBLOCK_DUT_UNCACHE_MAX_OUTSTANDING;
localparam bit MEMBLOCK_DUT_ISSUE_PORT_STYLE_SPLIT = `MEMBLOCK_DUT_ISSUE_PORT_STYLE_SPLIT;
localparam bit MEMBLOCK_DUT_LSQ_ENQ_HAS_ACCEPT_RESP = `MEMBLOCK_DUT_LSQ_ENQ_HAS_ACCEPT_RESP;
localparam bit MEMBLOCK_DUT_HAS_SQ_DEQ_PTR = `MEMBLOCK_DUT_HAS_SQ_DEQ_PTR;
localparam int unsigned MEMBLOCK_DUT_ENSBUFFER_WIDTH = `MEMBLOCK_DUT_ENSBUFFER_WIDTH;
localparam int unsigned MEMBLOCK_SQ_DEQ_COUNT_W = `MEMBLOCK_SQ_DEQ_COUNT_W;
localparam int unsigned MEMBLOCK_LQ_CANCEL_COUNT_W = `MEMBLOCK_LQ_CANCEL_COUNT_W;
localparam int unsigned MEMBLOCK_SQ_CANCEL_COUNT_W = `MEMBLOCK_SQ_CANCEL_COUNT_W;
localparam int unsigned MEMBLOCK_DUT_REDIRECT_TO_LSQ_LATENCY = `MEMBLOCK_DUT_REDIRECT_TO_LSQ_LATENCY;
localparam int unsigned MEMBLOCK_DUT_CANCEL_OUTPUT_LATENCY = `MEMBLOCK_DUT_CANCEL_OUTPUT_LATENCY;
localparam int unsigned MEMBLOCK_TB_CANCEL_MONITOR_SAMPLE_OFFSET =
    `MEMBLOCK_TB_CANCEL_MONITOR_SAMPLE_OFFSET;
localparam int unsigned MEMBLOCK_CANCEL_SNAPSHOT_OBSERVE_LATENCY =
    `MEMBLOCK_CANCEL_SNAPSHOT_OBSERVE_LATENCY;
localparam int unsigned MEMBLOCK_CANCEL_RECORD_MAX_DEPTH = `MEMBLOCK_CANCEL_RECORD_MAX_DEPTH;
localparam int unsigned MEMBLOCK_CANCEL_SNAPSHOT_QUEUE_MAX_DEPTH =
    `MEMBLOCK_CANCEL_SNAPSHOT_QUEUE_MAX_DEPTH;
// 中文注释：V2 DTLB filter容量和顶层flush观测到filter清空的hold拍数。
// L2TLB responder只读这些typed localparam，用于queue上界、参数收敛和ready恢复边界。
localparam int unsigned MEMBLOCK_DUT_L2TLB_DFILTER_SIZE =
    `MEMBLOCK_DUT_L2TLB_DFILTER_SIZE;
// 中文注释：同一 raw range shape 的 candidate 数量上限。设置：由 V2
// compile profile 固定；使用：range index 注册时限制单个 bucket，避免普通
// request lookup 退化为无界全表扫描。
localparam int unsigned MEMBLOCK_TLB_RANGE_CANDIDATE_MAX =
    `MEMBLOCK_TLB_RANGE_CANDIDATE_MAX;
localparam int unsigned MEMBLOCK_DUT_L2TLB_FLUSH_HOLD_CYCLES =
    `MEMBLOCK_DUT_L2TLB_FLUSH_HOLD_CYCLES;
localparam int unsigned MEMBLOCK_DUT_L2TLB_CSR_PIPE_STAGES =
    `MEMBLOCK_DUT_L2TLB_CSR_PIPE_STAGES;
localparam int unsigned MEMBLOCK_L2TLB_EVENT_HISTORY_MAX_DEPTH =
    `MEMBLOCK_L2TLB_EVENT_HISTORY_MAX_DEPTH;
localparam int unsigned MEMBLOCK_L2TLB_SAMPLE_MAILBOX_DEPTH =
    `MEMBLOCK_L2TLB_SAMPLE_MAILBOX_DEPTH;
localparam int unsigned MEMBLOCK_L2TLB_SAMPLE_PROBE_MAX_DELTA =
    `MEMBLOCK_L2TLB_SAMPLE_PROBE_MAX_DELTA;
localparam int unsigned MEMBLOCK_L2TLB_SAMPLE_NOT_READY_MAX_SAMPLES =
    `MEMBLOCK_L2TLB_SAMPLE_NOT_READY_MAX_SAMPLES;
localparam int unsigned MEMBLOCK_L2TLB_BASELINE_MAX_SAMPLE_DISTANCE =
    `MEMBLOCK_L2TLB_BASELINE_MAX_SAMPLE_DISTANCE;
localparam int unsigned MEMBLOCK_DUT_MAX_UOP_SIZE = `MEMBLOCK_DUT_MAX_UOP_SIZE;
localparam int unsigned MEMBLOCK_DUT_UOP_IDX_W = `MEMBLOCK_DUT_UOP_IDX_W;
localparam int unsigned MEMBLOCK_DUT_VLEN = `MEMBLOCK_DUT_VLEN;
localparam int unsigned MEMBLOCK_DUT_MAX_LS_ELEM = `MEMBLOCK_DUT_MAX_LS_ELEM;
localparam int unsigned MEMBLOCK_DUT_NUM_LS_ELEM_W = `MEMBLOCK_DUT_NUM_LS_ELEM_W;

// 中文注释：index value字段宽度只覆盖value本体，wrap flag单独保存在memblock_*_key_t。
// V2默认ROB value为8 bit；合法取值仍由MEMBLOCK_*_SIZE限制，避免随机到DUT不存在的entry。
localparam int unsigned MEMBLOCK_ROB_VALUE_W = `MEMBLOCK_DUT_ROB_VALUE_W;
localparam int unsigned MEMBLOCK_LQ_VALUE_W  = `MEMBLOCK_DUT_LQ_VALUE_W;
localparam int unsigned MEMBLOCK_SQ_VALUE_W  = `MEMBLOCK_DUT_SQ_VALUE_W;
localparam int unsigned MEMBLOCK_FTQ_PTR_VALUE_W = `MEMBLOCK_DUT_FTQ_PTR_VALUE_W;
localparam int unsigned MEMBLOCK_FTQ_OFFSET_W    = `MEMBLOCK_DUT_FTQ_OFFSET_W;

// 当前版本FuType one-hot编码。内部容器保留36 bit，DUT-facing宽度单独检查。
localparam int unsigned MEMBLOCK_INTERNAL_FUTYPE_W = `MEMBLOCK_INTERNAL_FUTYPE_W;
localparam int unsigned MEMBLOCK_DUT_FUTYPE_W      = `MEMBLOCK_DUT_FUTYPE_W;
localparam int unsigned MEMBLOCK_DUT_FUTYPE_LDU_BIT     = `MEMBLOCK_DUT_FUTYPE_LDU_BIT;
localparam int unsigned MEMBLOCK_DUT_FUTYPE_STU_BIT     = `MEMBLOCK_DUT_FUTYPE_STU_BIT;
localparam int unsigned MEMBLOCK_DUT_FUTYPE_MOU_BIT     = `MEMBLOCK_DUT_FUTYPE_MOU_BIT;
localparam int unsigned MEMBLOCK_DUT_FUTYPE_VLDU_BIT    = `MEMBLOCK_DUT_FUTYPE_VLDU_BIT;
localparam int unsigned MEMBLOCK_DUT_FUTYPE_VSTU_BIT    = `MEMBLOCK_DUT_FUTYPE_VSTU_BIT;
localparam int unsigned MEMBLOCK_DUT_FUTYPE_VSEGLDU_BIT = `MEMBLOCK_DUT_FUTYPE_VSEGLDU_BIT;
localparam int unsigned MEMBLOCK_DUT_FUTYPE_VSEGSTU_BIT = `MEMBLOCK_DUT_FUTYPE_VSEGSTU_BIT;

localparam bit [MEMBLOCK_INTERNAL_FUTYPE_W-1:0] MEMBLOCK_FUTYPE_LDU =
    MEMBLOCK_INTERNAL_FUTYPE_W'(1) << MEMBLOCK_DUT_FUTYPE_LDU_BIT;
localparam bit [MEMBLOCK_INTERNAL_FUTYPE_W-1:0] MEMBLOCK_FUTYPE_STU =
    MEMBLOCK_INTERNAL_FUTYPE_W'(1) << MEMBLOCK_DUT_FUTYPE_STU_BIT;
localparam bit [MEMBLOCK_INTERNAL_FUTYPE_W-1:0] MEMBLOCK_FUTYPE_MOU =
    MEMBLOCK_INTERNAL_FUTYPE_W'(1) << MEMBLOCK_DUT_FUTYPE_MOU_BIT;
localparam bit [MEMBLOCK_INTERNAL_FUTYPE_W-1:0] MEMBLOCK_FUTYPE_VLDU =
    MEMBLOCK_INTERNAL_FUTYPE_W'(1) << MEMBLOCK_DUT_FUTYPE_VLDU_BIT;
localparam bit [MEMBLOCK_INTERNAL_FUTYPE_W-1:0] MEMBLOCK_FUTYPE_VSTU =
    MEMBLOCK_INTERNAL_FUTYPE_W'(1) << MEMBLOCK_DUT_FUTYPE_VSTU_BIT;
localparam bit [MEMBLOCK_INTERNAL_FUTYPE_W-1:0] MEMBLOCK_FUTYPE_VSEGLDU =
    MEMBLOCK_INTERNAL_FUTYPE_W'(1) << MEMBLOCK_DUT_FUTYPE_VSEGLDU_BIT;
localparam bit [MEMBLOCK_INTERNAL_FUTYPE_W-1:0] MEMBLOCK_FUTYPE_VSEGSTU =
    MEMBLOCK_INTERNAL_FUTYPE_W'(1) << MEMBLOCK_DUT_FUTYPE_VSEGSTU_BIT;

function automatic bit [MEMBLOCK_DUT_FUTYPE_W-1:0]
encode_and_fit_dut_futype(input bit [MEMBLOCK_INTERNAL_FUTYPE_W-1:0] internal_fuType,
                          input string caller);
    case (internal_fuType)
        MEMBLOCK_FUTYPE_LDU,
        MEMBLOCK_FUTYPE_STU,
        MEMBLOCK_FUTYPE_MOU: begin
        end
        MEMBLOCK_FUTYPE_VLDU,
        MEMBLOCK_FUTYPE_VSTU,
        MEMBLOCK_FUTYPE_VSEGLDU,
        MEMBLOCK_FUTYPE_VSEGSTU: begin
            `uvm_fatal("MEMBLOCK_FUTYPE", $sformatf("%s does not support vector LS FuType=0x%0h", caller, internal_fuType))
        end
        default: begin
            `uvm_fatal("MEMBLOCK_FUTYPE", $sformatf("%s got unknown FuType=0x%0h", caller, internal_fuType))
        end
    endcase

    if ((internal_fuType >> MEMBLOCK_DUT_FUTYPE_W) != '0) begin
        `uvm_fatal("MEMBLOCK_FUTYPE",
                   $sformatf("%s FuType=0x%0h has bits above DUT width=%0d",
                             caller, internal_fuType, MEMBLOCK_DUT_FUTYPE_W))
    end
    return internal_fuType[MEMBLOCK_DUT_FUTYPE_W-1:0];
endfunction:encode_and_fit_dut_futype

function automatic bit [MEMBLOCK_ROB_VALUE_W-1:0]
fit_directed_rob_value_or_fatal(input int unsigned value,
                                input string caller_context);
    longint unsigned exclusive_limit;
    longint unsigned promoted_value;

    if (MEMBLOCK_ROB_VALUE_W == 0) begin
        `uvm_fatal("MEMBLOCK_ROB_FIT", $sformatf("%s ROB value width is zero", caller_context))
    end
    if (MEMBLOCK_ROB_VALUE_W >= $bits(longint unsigned)) begin
        `uvm_fatal("MEMBLOCK_ROB_FIT",
                   $sformatf("%s ROB value width=%0d cannot form a 64-bit exclusive limit",
                             caller_context, MEMBLOCK_ROB_VALUE_W))
    end

    exclusive_limit = 64'd1 << MEMBLOCK_ROB_VALUE_W;
    promoted_value = value;
    if (promoted_value >= exclusive_limit) begin
        `uvm_fatal("MEMBLOCK_ROB_FIT",
                   $sformatf("%s ROB value=%0d exceeds width=%0d maximum=%0d",
                             caller_context, value, MEMBLOCK_ROB_VALUE_W, exclusive_limit - 1))
    end
    return MEMBLOCK_ROB_VALUE_W'(value);
endfunction:fit_directed_rob_value_or_fatal

// LSUOpType constants from src/main/scala/xiangshan/package.scala.
// 中文注释：特殊访存opcode与MOU部分编码重叠，consumer必须先匹配LDU/STU。
localparam bit [8:0] MEMBLOCK_LSUOP_HLVB         = 9'd16;
localparam bit [8:0] MEMBLOCK_LSUOP_HLVH         = 9'd17;
localparam bit [8:0] MEMBLOCK_LSUOP_HLVW         = 9'd18;
localparam bit [8:0] MEMBLOCK_LSUOP_HLVD         = 9'd19;
localparam bit [8:0] MEMBLOCK_LSUOP_HLVBU        = 9'd20;
localparam bit [8:0] MEMBLOCK_LSUOP_HLVHU        = 9'd21;
localparam bit [8:0] MEMBLOCK_LSUOP_HLVWU        = 9'd22;
localparam bit [8:0] MEMBLOCK_LSUOP_HLVXHU       = 9'd29;
localparam bit [8:0] MEMBLOCK_LSUOP_HLVXWU       = 9'd30;
localparam bit [8:0] MEMBLOCK_LSUOP_HSVB         = 9'd16;
localparam bit [8:0] MEMBLOCK_LSUOP_HSVH         = 9'd17;
localparam bit [8:0] MEMBLOCK_LSUOP_HSVW         = 9'd18;
localparam bit [8:0] MEMBLOCK_LSUOP_HSVD         = 9'd19;

localparam bit [8:0] MEMBLOCK_LSUOP_LB          = 9'd0;
localparam bit [8:0] MEMBLOCK_LSUOP_LH          = 9'd1;
localparam bit [8:0] MEMBLOCK_LSUOP_LW          = 9'd2;
localparam bit [8:0] MEMBLOCK_LSUOP_LD          = 9'd3;
localparam bit [8:0] MEMBLOCK_LSUOP_LBU         = 9'd4;
localparam bit [8:0] MEMBLOCK_LSUOP_LHU         = 9'd5;
localparam bit [8:0] MEMBLOCK_LSUOP_LWU         = 9'd6;
localparam bit [8:0] MEMBLOCK_LSUOP_SB          = 9'd0;
localparam bit [8:0] MEMBLOCK_LSUOP_SH          = 9'd1;
localparam bit [8:0] MEMBLOCK_LSUOP_SW          = 9'd2;
localparam bit [8:0] MEMBLOCK_LSUOP_SD          = 9'd3;
localparam bit [8:0] MEMBLOCK_LSUOP_PREFETCH_I  = 9'd8;
localparam bit [8:0] MEMBLOCK_LSUOP_PREFETCH_R  = 9'd9;
localparam bit [8:0] MEMBLOCK_LSUOP_PREFETCH_W  = 9'd10;
localparam bit [8:0] MEMBLOCK_LSUOP_CBO_ZERO    = 9'd7;
localparam bit [8:0] MEMBLOCK_LSUOP_CBO_CLEAN   = 9'd12;
localparam bit [8:0] MEMBLOCK_LSUOP_CBO_FLUSH   = 9'd13;
localparam bit [8:0] MEMBLOCK_LSUOP_CBO_INVAL   = 9'd14;
localparam bit [8:0] MEMBLOCK_LSUOP_LR_W        = 9'd2;
localparam bit [8:0] MEMBLOCK_LSUOP_SC_W        = 9'd6;
localparam bit [8:0] MEMBLOCK_LSUOP_AMOSWAP_W   = 9'd10;
localparam bit [8:0] MEMBLOCK_LSUOP_AMOADD_W    = 9'd14;
localparam bit [8:0] MEMBLOCK_LSUOP_AMOXOR_W    = 9'd18;
localparam bit [8:0] MEMBLOCK_LSUOP_AMOAND_W    = 9'd22;
localparam bit [8:0] MEMBLOCK_LSUOP_AMOOR_W     = 9'd26;
localparam bit [8:0] MEMBLOCK_LSUOP_AMOMIN_W    = 9'd30;
localparam bit [8:0] MEMBLOCK_LSUOP_AMOMAX_W    = 9'd34;
localparam bit [8:0] MEMBLOCK_LSUOP_AMOMINU_W   = 9'd38;
localparam bit [8:0] MEMBLOCK_LSUOP_AMOMAXU_W   = 9'd42;
localparam bit [8:0] MEMBLOCK_LSUOP_AMOCAS_W    = 9'd46;
localparam bit [8:0] MEMBLOCK_LSUOP_LR_D        = 9'd3;
localparam bit [8:0] MEMBLOCK_LSUOP_SC_D        = 9'd7;
localparam bit [8:0] MEMBLOCK_LSUOP_AMOSWAP_D   = 9'd11;
localparam bit [8:0] MEMBLOCK_LSUOP_AMOADD_D    = 9'd15;
localparam bit [8:0] MEMBLOCK_LSUOP_AMOXOR_D    = 9'd19;
localparam bit [8:0] MEMBLOCK_LSUOP_AMOAND_D    = 9'd23;
localparam bit [8:0] MEMBLOCK_LSUOP_AMOOR_D     = 9'd27;
localparam bit [8:0] MEMBLOCK_LSUOP_AMOMIN_D    = 9'd31;
localparam bit [8:0] MEMBLOCK_LSUOP_AMOMAX_D    = 9'd35;
localparam bit [8:0] MEMBLOCK_LSUOP_AMOMINU_D   = 9'd39;
localparam bit [8:0] MEMBLOCK_LSUOP_AMOMAXU_D   = 9'd43;
localparam bit [8:0] MEMBLOCK_LSUOP_AMOCAS_D    = 9'd47;
localparam bit [8:0] MEMBLOCK_LSUOP_AMOCAS_Q    = 9'd44;
localparam bit [5:0] MEMBLOCK_LSUOP_AMOCAS_W_LO = 6'd46;
localparam bit [5:0] MEMBLOCK_LSUOP_AMOCAS_D_LO = 6'd47;
localparam bit [5:0] MEMBLOCK_LSUOP_AMOCAS_Q_LO = 6'd44;

typedef int unsigned memblock_uid_t;
typedef bit [MEMBLOCK_DUT_NUM_LS_ELEM_W-1:0] memblock_num_ls_elem_t;

typedef struct {
    // 从0开始连续terminal_done后的第一个uid；route/redirect/reissue都从这里开始扫描。
    memblock_uid_t terminal_done_uid;
    // 下一条尚未释放 ROB slot 的 UID。只有 commit handler 推进；redirect 不回退。
    memblock_uid_t rob_commit_frontier_uid;
    // 当前连续有效LSQ admission高水位；redirect后会回退到最老flush uid的前一个uid。
    memblock_uid_t max_enqueued_uid;
    // max_enqueued_uid是否有效；还没有任何uid成功admission时为0。
    bit            max_enqueued_uid_valid;
} memblock_dispatch_progress_t;

// Circular pointer key used by DUT-facing ROB/LQ/SQ indices.
// Do not compare value alone; helpers must account for flag/wrap semantics.
typedef struct packed {
    bit       flag;
    bit [MEMBLOCK_ROB_VALUE_W-1:0] value;
} memblock_rob_key_t;

typedef struct packed {
    bit       flag;
    bit [MEMBLOCK_LQ_VALUE_W-1:0] value;
} memblock_lq_key_t;

typedef struct packed {
    bit       flag;
    bit [MEMBLOCK_SQ_VALUE_W-1:0] value;
} memblock_sq_key_t;

// Packed associative-array key form: {flag, value}, width is VALUE_W + 1.
typedef bit [MEMBLOCK_ROB_VALUE_W:0] memblock_rob_map_key_t;
typedef bit [MEMBLOCK_LQ_VALUE_W:0]  memblock_lq_map_key_t;
typedef bit [MEMBLOCK_SQ_VALUE_W:0]  memblock_sq_map_key_t;

// 中文注释：fault redirect/terminal 删除已 fire STD 的 active ROB owner 前保存的
// 短时身份。STD raw 只携带 ROB value，adapter 用 flag=0/1 分别查询该记录；它只
// 用于丢弃 redirect 前的流水线残留，绝不重建 issue/writeback 或 LSQ 资源状态。
typedef struct {
    bit                 valid;
    memblock_uid_t      uid;
    int unsigned        dynamic_epoch;
    int unsigned        redirect_epoch;
    longint unsigned    expire_service_sample;
} memblock_std_late_raw_tombstone_t;

// 中文注释：redirect 删除 active LQ/SQ owner 前保存的单代旧实例身份。
// 写入：redirect active UID 扫描；清除：迟到 deq 消费或剩余 cancel 应用完成。
// 作用：active map 已删除后，仍可把 RTL 流水线中的迟到 deq 归属到旧 dynamic epoch。
typedef struct {
    bit            valid;
    memblock_uid_t uid;
    int unsigned   old_dynamic_epoch;
    int unsigned   old_activation_flush_epoch;
    int unsigned   redirect_epoch;
    int unsigned   cancel_record_id;
    // 向量旧owner保留精确DATA/offset，迟到deq和剩余cancel均更新原分配一次。
    bit            is_vector;
    int unsigned   vuop_idx,entry_offset;
} memblock_redirect_deleted_owner_t;

typedef enum bit {
    // 当前 active map 中仍存在的普通 LQ/SQ owner。
    MEMBLOCK_DEQ_OWNER_LIVE = 1'b0,
    // 当前单代 redirect 临时表中保存的旧动态实例 owner。
    MEMBLOCK_DEQ_OWNER_REDIRECT_DELETED = 1'b1
} memblock_deq_owner_kind_e;

// 中文注释：LQ deq 预检冻结项。预检写入，联合提交只消费该快照，
// 避免 LQ/SQ 两侧预检完成前公共 map 变化造成部分提交。
typedef struct {
    memblock_lq_key_t         key;
    memblock_deq_owner_kind_e owner_kind;
    memblock_uid_t            uid;
    int unsigned              old_dynamic_epoch;
    int unsigned              redirect_epoch;
    int unsigned              cancel_record_id;
    // 真实向量owner快照；预检填入，提交更新该DATA的物理entry，不按UID去重。
    bit                       is_vector;
    int unsigned              vuop_idx, entry_offset;
} memblock_lq_deq_apply_item_t;

// 中文注释：SQ deq 预检冻结项；语义与 LQ apply item 相同，但保留
// SQ 自身的完整 flag/value key，避免两种物理指针宽度被混用。
typedef struct {
    memblock_sq_key_t         key;
    memblock_deq_owner_kind_e owner_kind;
    memblock_uid_t            uid;
    int unsigned              old_dynamic_epoch;
    int unsigned              redirect_epoch;
    int unsigned              cancel_record_id;
    // 向量SQ的逐entry冻结归属，提交侧不使用标量单entry退休判断。
    bit                       is_vector;
    int unsigned              vuop_idx, entry_offset;
} memblock_sq_deq_apply_item_t;

typedef struct packed {
    bit                valid;
    bit                flush_itself;
    // level 保留顶层 redirect 原始输入。模型需要 VLS 覆盖后的有效 level 时，
    // 必须调用下方 helper；is_vls_exception=1 时生成 RTL 将有效 level 压为 0。
    bit                level;
    bit                is_vls_exception;
    memblock_rob_key_t rob_key;
} memblock_redirect_payload_t;

function automatic bit memblock_redirect_effective_level(
    input memblock_redirect_payload_t redirect
);
    // VLS exception 的 level 覆盖只影响语义投影，不改写原始顶层输入记录。
    return redirect.is_vls_exception ? 1'b0 : redirect.level;
endfunction

typedef enum int unsigned {
    MEMBLOCK_REDIRECT_PHASE_IDLE                = 0,
    MEMBLOCK_REDIRECT_PHASE_DETECTED            = 1,
    MEMBLOCK_REDIRECT_PHASE_FREEZE_REQUESTED    = 2,
    MEMBLOCK_REDIRECT_PHASE_REDIRECT_DRIVEN     = 3,
    MEMBLOCK_REDIRECT_PHASE_STATE_FLUSH_APPLIED = 4
} memblock_redirect_phase_e;

typedef struct packed {
    bit [51:0] vpn;
    bit [15:0] asid;
    bit [15:0] vmid;
    bit [1:0]  s2xlate;
} memblock_tlb_lookup_key_t;

// 中文注释：range_kind 描述 secondary index 复用哪一套 DUT raw-hit
// 形状。s2xlate 仍保留在 key 中，防止相同上下文的不同翻译组合混桶。
typedef enum bit [1:0] {
    MEMBLOCK_TLB_RANGE_KIND_S1       = 2'd0,
    MEMBLOCK_TLB_RANGE_KIND_S2       = 2'd1,
    MEMBLOCK_TLB_RANGE_KIND_ALLSTAGE = 2'd2
} memblock_tlb_range_kind_e;

// 中文注释：lookup result 只记录 request 对 canonical live entry 的复用
// 来源，供 token audit/debug 使用；它不参与 DUT response wire 或 UID 完成。
typedef enum bit [1:0] {
    MEMBLOCK_TLB_LOOKUP_EXACT_HIT  = 2'd0,
    MEMBLOCK_TLB_LOOKUP_RANGE_HIT  = 2'd1,
    MEMBLOCK_TLB_LOOKUP_MISS_BUILD = 2'd2
} memblock_tlb_lookup_result_e;

typedef enum bit {
    PBMT_RF_SLOT_B = 1'b0,
    PBMT_RF_SLOT_C = 1'b1
} memblock_pbmt_rf_slot_kind_e;

typedef enum bit {
    PBMT_RF_REQ_STORE = 1'b0,
    PBMT_RF_REQ_LOAD  = 1'b1
} memblock_pbmt_rf_requestor_kind_e;

typedef struct {
    bit                                 valid;
    memblock_pbmt_rf_slot_kind_e        slot;
    memblock_uid_t                      uid;
    memblock_pbmt_rf_requestor_kind_e   requestor;
    longint unsigned                    request_token;
    bit [37:0]                          request_vpn;
    bit [1:0]                           s2xlate;
    memblock_tlb_lookup_result_e        lookup_kind;
    memblock_tlb_lookup_key_t           request_key;
    memblock_tlb_lookup_key_t           anchor_key;
    longint unsigned                    entry_generation;
    longint unsigned                    accept_dut_sample_seq;
    longint unsigned                    accept_csr_history_sample_seq;
    bit                                 accept_m_pbmt_en;
    bit                                 accept_h_pbmt_en;
    bit                                 complete_valid;
    longint unsigned                    complete_dut_sample_seq;
    longint unsigned                    complete_csr_history_sample_seq;
    bit                                 complete_m_pbmt_en;
    bit                                 complete_h_pbmt_en;
    bit                                 raw_s1_pf;
    bit                                 raw_s1_af;
    bit                                 raw_s2_gpf;
    bit                                 raw_s2_gaf;
    bit                                 effective_s1_pf;
    bit                                 effective_s1_af;
    bit                                 effective_s2_gpf;
    bit                                 effective_s2_gaf;
    bit                                 pma_af;
    bit                                 forced_s1_pf;
    bit                                 forced_s2_gpf;
    bit                                 canceled;
    string                              cancel_reason;
} memblock_pbmt_rf_audit_slot_t;

// 中文注释：枚举值表示DUT raw-hit的实际地址覆盖范围，由小到大单调排列。
// live表不允许多个coverage同时命中；该值只用于索引、约束和非法重叠诊断。
typedef enum int unsigned {
    MEMBLOCK_TLB_COVERAGE_4K   = 0,
    MEMBLOCK_TLB_COVERAGE_64K  = 1,
    MEMBLOCK_TLB_COVERAGE_2M   = 2,
    MEMBLOCK_TLB_COVERAGE_1G   = 3,
    MEMBLOCK_TLB_COVERAGE_512G = 4
} memblock_tlb_range_coverage_rank_e;

// Packed associative-map key for a canonical entry's raw range shape.
// asid_global=1 时 asid 固定为 0；S2-only 也固定 asid/asid_global 为 0。
typedef struct packed {
    memblock_tlb_range_kind_e range_kind;
    bit [1:0]                  s2xlate;
    bit                        asid_global;
    bit [15:0]                 asid;
    bit [15:0]                 vmid;
    bit [1:0]                  level;
    bit                        napot;
    bit [51:0]                 normalized_vpn;
} memblock_tlb_range_index_key_t;

// 中文注释：parent occupancy的上下文作用域直接编码进关联数组key。
// EXACT_ASID/GLOBAL用于候选查询，ANY_ASID用于global候选检查任意S1 owner，
// S2_ONLY表示onlyStage2只按VMID隔离，不参与ASID/global语义。
typedef enum bit [1:0] {
    MEMBLOCK_TLB_CONTEXT_EXACT_ASID = 2'd0,
    MEMBLOCK_TLB_CONTEXT_GLOBAL     = 2'd1,
    MEMBLOCK_TLB_CONTEXT_ANY_ASID   = 2'd2,
    MEMBLOCK_TLB_CONTEXT_S2_ONLY    = 2'd3
} memblock_tlb_context_scope_e;

// 中文注释：该key表示某个上下文中的一个大页父区域是否已有更小canonical
// live entry占用。注册/删除维护count；真正miss只按key做固定次数查询。
typedef struct packed {
    memblock_tlb_range_kind_e          range_kind;
    bit [1:0]                          s2xlate;
    bit [15:0]                         vmid;
    memblock_tlb_context_scope_e       context_scope;
    bit [15:0]                         asid;
    // 实际owner的raw-hit范围。parent_region表示该owner登记到哪个候选
    // 区域，两者分离后可区分“区域内child”和“真正覆盖当前地址的parent”。
    memblock_tlb_range_coverage_rank_e owner_shape;
    memblock_tlb_range_coverage_rank_e parent_region;
    bit [51:0]                         normalized_vpn;
} memblock_tlb_parent_occupancy_key_t;

// 中文注释：owner key把父区域与canonical anchor绑定，用于拒绝重复注册、
// 精确删除和fatal诊断；正常miss路径不遍历该集合。
typedef struct packed {
    memblock_tlb_parent_occupancy_key_t parent_key;
    memblock_tlb_lookup_key_t           anchor_key;
} memblock_tlb_parent_owner_key_t;

typedef enum int unsigned {
    // HS/S-stage SFENCE.VMA，只作用于 noS2xlate 的 S1 entry。
    MEMBLOCK_SFENCE_TARGET_HS_S1 = 0,
    // 虚拟态 SFENCE.VMA 或 HFENCE.VVMA，作用于 VS S1 entry。
    MEMBLOCK_SFENCE_TARGET_VS_S1 = 1,
    // HFENCE.GVMA，作用于 G-stage S2 entry。
    MEMBLOCK_SFENCE_TARGET_G_S2  = 2
} memblock_sfence_target_stage_e;

// 中文注释：由主表选择通配范围；自动默认全地址/全ID，手工零地址和零ID仍合法。
// worker只按枚举转换rs1/rs2，不再次随机或依据数值零推导通配。
typedef enum int unsigned {
    MEMBLOCK_SFENCE_SCOPE_ALL_ADDR_ALL_ID = 0, // 全地址、全ID；rs1/rs2=11
    MEMBLOCK_SFENCE_SCOPE_ADDR_ALL_ID = 1,     // 指定地址、全ID；rs1/rs2=01
    MEMBLOCK_SFENCE_SCOPE_ALL_ADDR_ID = 2,     // 全地址、指定ID；rs1/rs2=10
    MEMBLOCK_SFENCE_SCOPE_ADDR_ID = 3          // 指定地址、指定ID；rs1/rs2=00
} memblock_sfence_scope_e;

typedef struct {
    bit               valid;
    bit               ignore_addr;
    bit               ignore_id;
    // 中文注释：HFENCE/SFENCE为1，HINVAL为0；保持失效语义，仅描述流水冲刷属性。
    bit               flushPipe;
    bit [49:0]        addr;
    bit [15:0]        id;
    bit               hv;
    bit               hg;
    // 中文注释：target_stage 和 S1/S2 地址均在 raw fence 采样时确定。
    // matcher 只读这些冻结字段，不能在 drain 时从 current CSR 重算 stage。
    memblock_sfence_target_stage_e target_stage;
    bit [37:0]        s1_vpn;
    bit [51:0]        s2_gvpn;
    bit               priv_virt_at_sample;
    bit [15:0]        hgatp_vmid_at_sample;
    bit [3:0]         satp_mode_at_sample;
    bit [3:0]         vsatp_mode_at_sample;
    bit [3:0]         hgatp_mode_at_sample;
    longint unsigned  sample_seq;
    longint unsigned  reset_epoch;
    longint unsigned  lifecycle_event_seq;
    longint unsigned  cycle;
} memblock_sfence_payload_t;

typedef enum int unsigned {
    MEMBLOCK_OP_CLASS_UNKNOWN  = 0,
    MEMBLOCK_OP_CLASS_INT_LOAD = 1,
    MEMBLOCK_OP_CLASS_FP_LOAD  = 2,
    MEMBLOCK_OP_CLASS_STORE    = 3,
    MEMBLOCK_OP_CLASS_PREFETCH = 4,
    MEMBLOCK_OP_CLASS_AMO      = 5,
    MEMBLOCK_OP_CLASS_CBO      = 6,
    // 中文注释：占用 UID/ROB、等待前序提交的 CSR 控制标记；不进入 LSQ 或 issue。
    MEMBLOCK_OP_CLASS_CSR_CONTROL = 7,
    // 中文注释：占用 UID/ROB、先 flushSb 再完成 C0/C4 生命周期的 SFence 控制标记。
    MEMBLOCK_OP_CLASS_SFENCE_CONTROL = 8,
    // 中文注释：自动主表末尾的 L2Cache flush 控制标记；不属于普通 store LSQ 流程。
    MEMBLOCK_OP_CLASS_CHECK_STORE = 9,
    // 中文注释：向量宏指令静态类别；后续 runtime 支持完成前不进入标量 LSQ/issue。
    MEMBLOCK_OP_CLASS_V_LOAD = 10,
    MEMBLOCK_OP_CLASS_V_STORE = 11
} memblock_op_class_e;

typedef enum int unsigned {
    MEMBLOCK_CONTROL_KIND_NONE        = 0,
    MEMBLOCK_CONTROL_KIND_CSR         = 1,
    MEMBLOCK_CONTROL_KIND_SFENCE      = 2,
    MEMBLOCK_CONTROL_KIND_CHECK_STORE = 3
} memblock_control_kind_e;

typedef enum int unsigned {
    MEMBLOCK_CONTROL_STATE_NONE                         = 0,
    MEMBLOCK_CONTROL_STATE_WAIT_OLDER_ROB_COMMIT        = 1,
    MEMBLOCK_CONTROL_STATE_CSR_CONFIG_PENDING           = 2,
    MEMBLOCK_CONTROL_STATE_CSR_SENDOVER                 = 3,
    MEMBLOCK_CONTROL_STATE_WAIT_CSR_RUNTIME_SNAPSHOT    = 4,
    MEMBLOCK_CONTROL_STATE_WAIT_FLUSHSB_REQ             = 5,
    MEMBLOCK_CONTROL_STATE_WAIT_SB_EMPTY                = 6,
    MEMBLOCK_CONTROL_STATE_SFENCE_REQ                   = 7,
    MEMBLOCK_CONTROL_STATE_SFENCE_SENDOVER              = 8,
    MEMBLOCK_CONTROL_STATE_WAIT_L2TLB_FLUSH_EFFECTIVE   = 9,
    MEMBLOCK_CONTROL_STATE_CHECK_STORE_FLUSHSB_PENDING  = 10,
    MEMBLOCK_CONTROL_STATE_CHECK_STORE_WAIT_SB_EMPTY    = 11,
    MEMBLOCK_CONTROL_STATE_CHECK_STORE_L2_CSR_ASSERT    = 12,
    MEMBLOCK_CONTROL_STATE_WAIT_L2_FLUSH_DONE            = 13,
    MEMBLOCK_CONTROL_STATE_WAIT_L2_FLUSH_IDLE            = 14,
    MEMBLOCK_CONTROL_STATE_CONTROL_COMMIT_READY          = 15,
    // 中文注释：check_store 已观察到当前 owner 的 L2 done 高电平，正在等待 CSR worker
    // 交付同一 owner 的低电平 RELEASE；不能和 ASSERT 发送完成或 done-low 混用。
    MEMBLOCK_CONTROL_STATE_CHECK_STORE_L2_CSR_RELEASE    = 16
} memblock_control_state_e;

typedef enum int unsigned {
    MEMBLOCK_CONTROL_COMPLETION_NONE                 = 0,
    MEMBLOCK_CONTROL_COMPLETION_RUNTIME_CSR_SNAPSHOT = 1,
    MEMBLOCK_CONTROL_COMPLETION_L2_FLUSH_LEVEL       = 2
} memblock_control_completion_profile_e;

// 中文注释：L2 flush level token 在 CSR worker 内部的单次交付阶段。
// ASSERT 建立 driver 私有 high hold；RELEASE 只允许匹配同一 owner 的 hold 拉低。
// 普通 CSR token 固定为 NONE，不能误触发 L2 flush metadata。
typedef enum int unsigned {
    MEMBLOCK_L2_FLUSH_PHASE_NONE    = 0,
    MEMBLOCK_L2_FLUSH_PHASE_ASSERT  = 1,
    MEMBLOCK_L2_FLUSH_PHASE_RELEASE = 2
} memblock_l2_flush_phase_e;

// 中文注释：action owner 是控制动作的唯一版本身份。
// 设置：control barrier service 在静态等待结束后绑定；清除：terminal/abort/reset 收敛。
// 作用：旧 token、旧 completion 或旧 RELEASE 不能推进/清除新 dynamic 实例。
typedef struct {
    bit                     valid;
    memblock_uid_t          uid;
    int unsigned            dynamic_epoch;
    int unsigned            action_generation;
    memblock_control_kind_e kind;
} memblock_control_owner_t;

typedef struct {
    memblock_control_owner_t                owner;
    memblock_control_completion_profile_e   completion_profile;
    memblock_l2_flush_phase_e                l2_flush_phase;
    bit                                      csr_baseline_valid;
    memblock_sync_pkg::dispatch_raw_csr_t   csr_baseline;
    int unsigned                             csr_baseline_snapshot_seq;
    int unsigned                             runtime_snapshot_seq_before_drive;
    // 中文注释：CSR worker 按 baseline 构造后期望 monitor 观察到的运行期字段。
    // 写入：configure_csr_control_xaction()；读取：service 的 snapshot completion 分支。
    // 作用：禁止把已发送 xaction 当作完成事实，必须由新 monitor snapshot 匹配该期望值。
    bit                                      expected_runtime_csr_valid;
    memblock_sync_pkg::dispatch_raw_csr_t   expected_runtime_csr;
    int unsigned                             control_reset_epoch;
} memblock_csr_control_action_t;

typedef struct {
    memblock_control_owner_t                owner;
    // 中文注释：service复制主表目标，worker首次构造后冻结类型；运输重试不重新选择。
    memblock_sfence_scope_e                  scope;
    bit [49:0]                              addr;
    bit [15:0]                              id;
    bit                                     type_frozen;
    memblock_sfence_payload_t               expected_fence;
    longint unsigned                        pre_drive_event_seq;
    longint unsigned                        l2tlb_reset_epoch_at_arm;
    // 中文注释：worker 在 start_item() 前置位，允许 adapter 捕获同拍 C0；
    // finish_item() 后只允许 service 消费该 record，不能由 armed 本身完成状态。
    bit                                      sfence_c0_match_armed;
} memblock_sfence_control_action_t;

typedef struct {
    memblock_control_owner_t owner;
    int unsigned             control_reset_epoch;
    longint unsigned         release_baseline_observation_seq;
} memblock_l2_flush_release_request_t;

// 中文注释：flushSb 的 owner 化完成记录。设置：update_sb_is_empty() 只在 sendover 后
// 消费新鲜 high observation 时写入；清除：control service 用 req_id+owner 确认后删除。
// 作用：periodic 或其它 directed flushSb 的 sbIsEmpty 不能解除当前控制屏障。
typedef struct {
    bit                         valid;
    int unsigned                req_id;
    memblock_control_owner_t    owner;
    longint unsigned            observation_seq;
    longint unsigned            cycle;
} memblock_flushsb_completion_t;

// 中文注释：L2TLB adapter 已观察到的 control SFence C0/C4 事实。adapter 写入
// owner-neutral raw fence 后按当前 armed owner 转换为该记录；control service 是唯一
// consumer，按 owner+event+reset epoch 匹配，不能由 monitor 直接写 status。
typedef struct {
    bit                         valid;
    memblock_control_owner_t    owner;
    memblock_sfence_payload_t   payload;
    longint unsigned            lifecycle_event_seq;
    longint unsigned            reset_epoch;
    longint unsigned            anchor_sample_seq;
    longint unsigned            due_sample_seq;
} memblock_control_sfence_observation_t;

// 抽象职责：比较两个已绑定 control action 的唯一身份。无效 owner 绝不视为相等，
// 防止尚未开始动作的静态屏障误消费旧 token、completion 或 RELEASE 请求。
function automatic bit memblock_control_owner_equal(
    input memblock_control_owner_t left,
    input memblock_control_owner_t right
);
    return left.valid && right.valid &&
           left.uid == right.uid &&
           left.dynamic_epoch == right.dynamic_epoch &&
           left.action_generation == right.action_generation &&
           left.kind == right.kind;
endfunction:memblock_control_owner_equal

function automatic bit is_control_op_class(input memblock_op_class_e op_class);
    return op_class == MEMBLOCK_OP_CLASS_CSR_CONTROL ||
           op_class == MEMBLOCK_OP_CLASS_SFENCE_CONTROL ||
           op_class == MEMBLOCK_OP_CLASS_CHECK_STORE;
endfunction:is_control_op_class

function automatic memblock_control_kind_e control_kind_from_op_class(
    input memblock_op_class_e op_class
);
    case (op_class)
        MEMBLOCK_OP_CLASS_CSR_CONTROL:    return MEMBLOCK_CONTROL_KIND_CSR;
        MEMBLOCK_OP_CLASS_SFENCE_CONTROL: return MEMBLOCK_CONTROL_KIND_SFENCE;
        MEMBLOCK_OP_CLASS_CHECK_STORE:    return MEMBLOCK_CONTROL_KIND_CHECK_STORE;
        default:                           return MEMBLOCK_CONTROL_KIND_NONE;
    endcase
endfunction:control_kind_from_op_class

// boundary_profile 是主表生成侧的地址边界标签，只描述激励构造目标。
// DUT结果正确性、coverage命中和RM对比不读取该字段做通过/失败判断。
typedef enum int unsigned {
    MEMBLOCK_BOUNDARY_PROFILE_UNKNOWN                 = 0,
    MEMBLOCK_BOUNDARY_PROFILE_ALIGNED                 = 1,
    MEMBLOCK_BOUNDARY_PROFILE_MISALIGN_WITHIN_8B      = 2,
    MEMBLOCK_BOUNDARY_PROFILE_CROSS_8B_WITHIN_16B     = 3,
    MEMBLOCK_BOUNDARY_PROFILE_CROSS_16B_SAME_LINE     = 4,
    MEMBLOCK_BOUNDARY_PROFILE_CROSS_CACHELINE_SAME_4K = 5,
    MEMBLOCK_BOUNDARY_PROFILE_CROSS_4K                = 6
} memblock_boundary_profile_e;

typedef struct {
    bit [8:0]                  fuOpType;
    int unsigned               size_bytes;
    int unsigned               cfg_fuop_weight;
    int unsigned               effective_weight;
    bit                        use_default;
} memblock_boundary_fuop_candidate_t;

typedef struct {
    memblock_op_class_e        op_class;
    int unsigned               op_class_weight;
    memblock_boundary_fuop_candidate_t fuop_cache[$];
} memblock_boundary_op_candidate_t;

typedef struct {
    memblock_boundary_profile_e profile;
    int unsigned                profile_weight;
    memblock_boundary_op_candidate_t op_cache[$];
} memblock_boundary_profile_candidate_t;

typedef enum int unsigned {
    MEMBLOCK_ADDR_REUSE_LOAD_AFTER_STORE  = 0,
    MEMBLOCK_ADDR_REUSE_LOAD_AFTER_LOAD   = 1,
    MEMBLOCK_ADDR_REUSE_STORE_AFTER_LOAD  = 2,
    MEMBLOCK_ADDR_REUSE_STORE_AFTER_STORE = 3
} memblock_addr_reuse_kind_e;

typedef enum int unsigned {
    MEMBLOCK_LSQ_FLOW_NONE   = 0,
    MEMBLOCK_LSQ_FLOW_LOAD   = 1,
    MEMBLOCK_LSQ_FLOW_STORE  = 2,
    MEMBLOCK_LSQ_FLOW_ATOMIC = 3,
    MEMBLOCK_LSQ_FLOW_CBO    = 4
} memblock_lsq_flow_e;

typedef enum int unsigned {
    MEMBLOCK_ISSUE_TARGET_NONE = 0,
    MEMBLOCK_ISSUE_TARGET_LOAD = 1,
    MEMBLOCK_ISSUE_TARGET_STA  = 2,
    MEMBLOCK_ISSUE_TARGET_STD  = 3
} memblock_issue_target_e;

typedef enum int unsigned {
    MEMBLOCK_WB_EVENT_SOURCE_NONE             = 0,
    MEMBLOCK_WB_EVENT_SOURCE_LOAD_WB          = 1,
    MEMBLOCK_WB_EVENT_SOURCE_ATOMIC_WB        = 2,
    MEMBLOCK_WB_EVENT_SOURCE_STORE_WB         = 3,
    MEMBLOCK_WB_EVENT_SOURCE_SQ_WB            = 4,
    MEMBLOCK_WB_EVENT_SOURCE_STA_FEEDBACK     = 5,
    MEMBLOCK_WB_EVENT_SOURCE_STD_FEEDBACK     = 6,
    MEMBLOCK_WB_EVENT_SOURCE_EXCEPTION_INFO   = 7,
    MEMBLOCK_WB_EVENT_SOURCE_MEMORY_VIOLATION = 8,
    MEMBLOCK_WB_EVENT_SOURCE_BACKEND_REPLAY   = 9,
    MEMBLOCK_WB_EVENT_SOURCE_REDIRECT         = 10,
    // 向量最终WB走独立handler，不能进入标量target归一化。
    MEMBLOCK_WB_EVENT_SOURCE_VECTOR_WB        = 11,
    MEMBLOCK_WB_EVENT_SOURCE_VECTOR_FEEDBACK  = 12
} memblock_wb_event_source_e;

typedef enum int unsigned {
    MEMBLOCK_ROLLBACK_SUBTYPE_NONE = 0,
    MEMBLOCK_ROLLBACK_SUBTYPE_LOAD_VP_MATCH = 1,
    MEMBLOCK_ROLLBACK_SUBTYPE_LOAD_FRM_MISALIGN = 2,
    MEMBLOCK_ROLLBACK_SUBTYPE_LOAD_LDLD_FETCH = 3,
    MEMBLOCK_ROLLBACK_SUBTYPE_LOAD_MIXED = 4,
    MEMBLOCK_ROLLBACK_SUBTYPE_UNCACHE_NACK = 5,
    MEMBLOCK_ROLLBACK_SUBTYPE_RAW_NUKE_0 = 6,
    MEMBLOCK_ROLLBACK_SUBTYPE_RAW_NUKE_1 = 7,
    MEMBLOCK_ROLLBACK_SUBTYPE_INCOMPLETE = 8
} memblock_rollback_subtype_e;

typedef enum bit [2:0] {
    MEMBLOCK_OP_BEHAVIOR_UNKNOWN  = 3'd0,
    MEMBLOCK_OP_BEHAVIOR_LOAD     = 3'd1,
    MEMBLOCK_OP_BEHAVIOR_PREFETCH = 3'd2,
    MEMBLOCK_OP_BEHAVIOR_STORE    = 3'd3,
    MEMBLOCK_OP_BEHAVIOR_CBO      = 3'd4,
    MEMBLOCK_OP_BEHAVIOR_ATOMIC   = 3'd5
} memblock_op_behavior_kind_e;

typedef enum bit [1:0] {
    // 当前动态实例没有 MMIO 属性；不得作为 setter 的有效 kind。
    MEMBLOCK_MMIO_KIND_NONE  = 2'd0,
    // scalar load 的 MMIO 属性；只允许绑定到 active load 动态实例。
    MEMBLOCK_MMIO_KIND_LOAD  = 2'd1,
    // scalar store 的 MMIO 属性；只允许绑定到 active store 动态实例。
    MEMBLOCK_MMIO_KIND_STORE = 2'd2
} memblock_mmio_kind_e;

typedef enum bit [1:0] {
    // 空 tag 的中性来源；有效 tag 不允许使用该值。
    MEMBLOCK_MMIO_TAG_NONE     = 2'd0,
    // software-only directed 场景通过 canonical API 预置的属性。
    MEMBLOCK_MMIO_TAG_DIRECTED = 2'd1,
    // ctrl monitor 的真实 loadMmio/storeMmio output，经 adapter 归一化后的属性。
    MEMBLOCK_MMIO_TAG_MONITOR  = 2'd2
} memblock_mmio_tag_source_e;

typedef enum bit {
    // raw ROB value 唯一归属于当前 active 动态实例，可以进入 tag staging。
    MEMBLOCK_MMIO_RESOLVE_CURRENT    = 1'b0,
    // raw 可证明早于当前动态实例或属于已经消失的旧 epoch，只丢弃该 port。
    MEMBLOCK_MMIO_RESOLVE_STALE_DROP = 1'b1
} memblock_mmio_resolve_result_e;

typedef struct packed {
    memblock_op_behavior_kind_e kind;
    bit [1:0]                   need_alloc;
    bit                         uses_lq;
    bit                         uses_sq;
    bit                         route_load;
    bit                         route_sta;
    bit                         route_std;
    // Commit classification flags.  The current dispatch framework mainly
    // uses need_alloc/uses_lq/uses_sq to choose the LSQ admission path.
    // commit_is_normal marks operations that are not modeled as ordinary
    // load-commit or store-commit LSQ users, such as the current simplified
    // MOU/atomic behavior.
    bit                         commit_is_load;
    bit                         commit_is_store;
    bit                         commit_is_normal;
    bit                         is_prefetch;
    bit                         is_cbo;
    bit                         is_atomic;
    memblock_num_ls_elem_t      num_ls_elem;
    bit [2:0]                   atomic_sta_uop_count;
    bit [2:0]                   atomic_data_uop_count;
} memblock_op_behavior_t;

typedef struct {
    memblock_uid_t            uid;
    memblock_rob_key_t        rob_key;
    memblock_issue_target_e   target;
    int unsigned              send_pri;
    longint unsigned          ready_cycle;
    int unsigned              replay_seq;
    // 中文注释：candidate 创建时所属的 UID 动态实例编号。
    // redirect/reissue 后 status.dynamic_epoch 会递增，旧 candidate 不能给新实例记账。
    int unsigned              dynamic_epoch;
    // 中文注释：issue item 创建时冻结的独立 Uncache retry boost；比较器只能读取
    // 这份 snapshot，不能在选择过程中动态访问 status。
    bit                       uncache_retry_boost;
    int unsigned              uncache_retry_count;
    bit                       uncache_retry_identity_valid;
    bit                       uncache_retry_has_dynamic_epoch;
    int unsigned              uncache_retry_dynamic_epoch;
    bit                       has_lqIdx;
    memblock_lq_key_t         lq_key;
    bit                       has_sqIdx;
    memblock_sq_key_t         sq_key;
    memblock_num_ls_elem_t    numLsElem;
    int unsigned              uop_index;
    int unsigned              uop_count;
    int unsigned              issue_pipe_index;
} memblock_issue_q_item_t;

typedef struct {
    bit                       valid;
    memblock_uid_t            uid;
    memblock_issue_target_e   target;
    int unsigned              issue_epoch;
    int unsigned              replay_seq;
    longint unsigned          start_cycle;
} memblock_ptw_wait_replay_t;

typedef struct {
    // flushSb请求编号只用于日志/debug，不参与DUT接口赋值。
    int unsigned              req_id;
    // 请求入队时的dispatch service cycle，用于定位请求滞留时间。
    longint unsigned          enqueue_cycle;
    // 请求来源标签：0=directed/unknown，1=periodic，后续可扩展其它producer。
    int unsigned              source;
    // 中文注释：owner_valid 为 1 表示请求属于控制屏障；LSQ commit 是唯一 consumer，
    // control service 仅以 req_id+owner 消费完成记录，普通 periodic 请求保持 owner_valid=0。
    bit                       owner_valid;
    memblock_control_owner_t  owner;
    // 中文注释：同一 request 在 LSQ commit driver finish_item() 返回后冻结的
    // sbIsEmpty latest observation 序号。后续 raw 只有序号更大时才能完成该 request，
    // 防止发送前已经为高的 level 被误认为本次 flushSb 完成。
    longint unsigned          sb_is_empty_observation_seq_at_sendover;
} memblock_flushsb_req_t;

typedef enum bit [1:0] {
    MEMBLOCK_LSQ_RESERVATION_NONE = 2'd0,
    MEMBLOCK_LSQ_RESERVATION_LAUNCHED_PENDING_SAMPLE = 2'd1,
    MEMBLOCK_LSQ_RESERVATION_DUT_VISIBLE = 2'd2,
    MEMBLOCK_LSQ_RESERVATION_CANCEL_ACCOUNTED = 2'd3
} memblock_lsq_reservation_state_e;

// 中文伪代码：真实 LSQ launch 后创建 token；下一采样边界把同一 token 标记为 DUT_VISIBLE。
typedef struct {
    bit          valid;
    memblock_uid_t uid;
    int unsigned launch_epoch;
} memblock_lsq_reservation_token_t;

// 中文注释：每个 framework redirect epoch 唯一的 cancel 对账记录。
// request_redirect_flush() 创建，redirect monitor anchor 按 FIFO 绑定；active scan 写
// software count，LSQ enqueue sequence 只应用该 count，main service 只比较 DUT snapshot。
// software_applied、observed_valid 与 shadow_restore_consumed 均完成，且无故障资源或删除owner窗口引用时，可独立回收；存活记录保序。
typedef struct {
    bit                         valid;
    int unsigned                redirect_epoch;
    int unsigned                cancel_record_id;
    memblock_redirect_payload_t redirect;
    longint unsigned            redirect_service_cycle;
    bit                         redirect_drive_done_valid;
    longint unsigned            redirect_drive_done_service_cycle;
    longint unsigned            state_flush_applied_service_cycle;
    longint unsigned            anchor_deadline_service_cycle;
    bit                         redirect_anchor_valid;
    longint unsigned            redirect_sample_seq;
    longint unsigned            redirect_lsq_sample_seq;
    longint unsigned            dut_cancel_update_sample_seq;
    longint unsigned            compare_snapshot_sample_seq;
    longint unsigned            deadline_sample_seq;
    int unsigned                software_cancel_lq_count;
    int unsigned                software_cancel_sq_count;
    bit                         active_scan_done;
    bit                         software_count_finalized;
    bit                         software_applied;
    // 中文注释：精确目标采样已由 service_cancel_reconcile 保存；创建时为0，
    // 仅在实际 sample 等于 compare_snapshot_sample_seq 时置1，随record回收清除。
    // 允许软件数继续等待晚到出队；不能据此释放仍依赖 observed_valid 的屏障。
    bit                         target_snapshot_valid;
    // 中文注释：保存的目标已与最终软件数比较通过；不同于仅收到目标采样。
    bit                         observed_valid;
    bit                         shadow_restore_consumed;
    longint unsigned            shadow_restore_sample_seq;
    // 中文注释：目标采样到达时写入实际取消数，此后保持；最终比较只读。
    int unsigned                observed_cancel_lq_count;
    int unsigned                observed_cancel_sq_count;
} memblock_cancel_reconcile_t;

typedef memblock_cancel_reconcile_t memblock_lsq_cancel_record_t;

// A fault LSQ resource is held until the DUT makes its final reclaim path
// observable.  It intentionally has one owner because fault recovery is
// serialized by the commit head.
typedef enum bit [2:0] {
    MEMBLOCK_FAULT_LSQ_DISPOSITION_NONE = 3'd0,
    MEMBLOCK_FAULT_LSQ_DISPOSITION_LQ_CANCEL_PENDING = 3'd1,
    MEMBLOCK_FAULT_LSQ_DISPOSITION_SQ_CANDIDATE = 3'd2,
    MEMBLOCK_FAULT_LSQ_DISPOSITION_WAIT_SQ_DEQ = 3'd3,
    MEMBLOCK_FAULT_LSQ_DISPOSITION_CANCEL_APPLIED_WAIT_RECORD_APPLY = 3'd4,
    MEMBLOCK_FAULT_LSQ_DISPOSITION_CANCEL_APPLIED = 3'd5,
    MEMBLOCK_FAULT_LSQ_DISPOSITION_LATE_DEQ = 3'd6,
    MEMBLOCK_FAULT_LSQ_DISPOSITION_SQ_DEQED = 3'd7
} memblock_fault_lsq_disposition_e;

typedef struct {
    bit                                 valid;
    memblock_uid_t                      uid;
    int unsigned                        dynamic_epoch;
    bit                                 is_lq;
    memblock_lq_key_t                   lq_key;
    memblock_sq_key_t                   sq_key;
    int unsigned                        redirect_epoch;
    int unsigned                        cancel_record_id;
    memblock_fault_lsq_disposition_e    disposition;
} memblock_fault_redirect_resource_t;

typedef struct {
    bit                         valid;
    memblock_wb_event_source_e  source;
    int unsigned                port_id;
    memblock_issue_target_e     target;
    memblock_uid_t              uid;
    bit                         has_uid;
    memblock_rob_key_t          rob_key;
    bit                         has_rob;
    memblock_lq_key_t           lq_key;
    bit                         has_lq;
    memblock_sq_key_t           sq_key;
    bit                         has_sq;
    int unsigned                issue_epoch;
    bit                         has_issue_epoch;
    int unsigned                replay_seq;
    bit                         has_replay_seq;
    // 中文注释：DUT真实 int writeback/pass/fault 有效标志，只能由真实 int writeback 置位。
    // IQ feedback hit 不允许写该字段；handler 只在真实 writeback 分支用它更新 target writeback/pass。
    bit                         real_wb_valid;
    bit                         has_exception;
    bit [23:0]                  exception_vec;
    // 中文注释：保留真实 writeback 端口提供的 flushPipe 快照。该字段只描述
    // monitor 事实，不替代 enqueue uop 中恒为 0 的静态 flushPipe。
    bit                         flush_pipe_valid;
    bit                         flush_pipe;
    // 中文注释：同一 STA0 CBO writeback 既完成 owner 又产生 flushAfter 时置位，
    // batch handler 必须先固化 owner completion，再把 redirect 交给公共 recovery。
    bit                         completion_before_redirect;
    // 中文注释：DUT IssueQueue feedback 有效标志。置位后只表示本次 issue response 已返回，不等价于 ROB/RF writeback。
    // 由 convert_raw_iq_feedback() 设置；handler 按 target 的兼容策略决定是否只记录 feedback done。
    bit                         iq_feedback_valid;
    // 中文注释：IssueQueue feedback hit/finalSuccess。为1时表示该 target 本次 issue 被 IQ 接受成功。
    // STA 可由既有兼容开关决定是否只更新 issue_feedback_success；STD 永不作为 pass 来源。
    bit                         iq_feedback_hit;
    // 中文注释：IssueQueue feedback failed。为1时表示该 target 本次 issue 失败；当前 STA failed 转 replay，STD 进入严格拒绝路径。
    bit                         iq_feedback_failed;
    // 中文注释：IssueQueue feedback flush_state 原始语义保留位，用于区分 PTW/TLB back replay 等状态来源。
    // 它本身不代表真实 writeback，也不单独生成 pass。
    bit                         iq_feedback_flush_state;
    bit                         replay_valid;
    bit                         redirect_valid;
    memblock_redirect_payload_t redirect;
    bit                         rollback_diag_valid;
    bit                         rollback_diag_complete;
    int unsigned                rollback_selected_input;
    memblock_rollback_subtype_e rollback_subtype;
    // 中文注释：memory violation raw 转换时冻结当前 active owner 的 dynamic identity；
    // selected 阶段必须再次与 UID/ROB/status 比对，迟到旧事件不能更新新实例。
    // 向量 converter 同样在活动 ROB 和发送记录核验后冻结此 epoch，handler 不得套用当前值。
    bit                         has_dynamic_epoch;
    int unsigned                dynamic_epoch;
    bit                         has_control_seq;
    longint unsigned            control_eligible_seq;
    longint unsigned            control_reset_epoch;
    int unsigned                redirect_intent_id;
    bit                         ptw_back_replay;
    memblock_sync_pkg::dispatch_raw_vec_wb_t vector_wb;
    // 仅VECTOR_FEEDBACK来源消费，converter冻结真实payload及本次已接受尝试。
    memblock_sync_pkg::dispatch_raw_iq_feedback_t vector_feedback;
    bit                         vector_ls;
    int unsigned                uop_index;
    longint unsigned            cycle;
} memblock_wb_event_t;

//   | uop_index | 拆分后的 micro-op 编号 | 预留给 atomic/vector 或多 uop 操作定位具体子 uop。当前普通标量 load/sta/std 基本都是 0，主流程不依赖它做状态转移。 |
//   | ptw_back_replay | 由 raw feedback monitor 的 flush_state 派生出来的“PTW-back replay”标志 | 当前逻辑大致是 STA && !hit && flush_state 时置高。wb_event 只保存该语义化字段；它才是真正参与 replay 控制的字段：如果开启等待 PTW/L2TLB 相关流程，会先进入 PTW wait replay，而不是立刻重新入队。 |
//   | vector_ls | 表示该 writeback/feedback 来自 vector load/store | 向量 WB 经独立 converter/handler；vector IQ replay 接入仍受单独能力边界保护。 |

typedef enum int unsigned {
    MEMBLOCK_STATUS_ACTIVE             = 0,
    MEMBLOCK_STATUS_ENQ                = 1,
    MEMBLOCK_STATUS_TLB_MAPPED         = 2,
    MEMBLOCK_STATUS_QUEUED_LOAD        = 3,
    MEMBLOCK_STATUS_QUEUED_STA         = 4,
    MEMBLOCK_STATUS_QUEUED_STD         = 5,
    MEMBLOCK_STATUS_LOAD_DISPATCHED    = 6,
    MEMBLOCK_STATUS_STA_DISPATCHED     = 7,
    MEMBLOCK_STATUS_STD_DISPATCHED     = 8,
    MEMBLOCK_STATUS_WRITEBACK          = 9,
    MEMBLOCK_STATUS_PASS               = 10,
    MEMBLOCK_STATUS_FAULT              = 11,
    MEMBLOCK_STATUS_EXCEPTION_PENDING  = 12,
    MEMBLOCK_STATUS_REPLAY_PENDING     = 13,
    MEMBLOCK_STATUS_REDIRECT_PENDING   = 14,
    MEMBLOCK_STATUS_FLUSHED            = 15,
    MEMBLOCK_STATUS_ISSUE_READY        = 16,
    MEMBLOCK_STATUS_ROB_COMMIT         = 17,
    MEMBLOCK_STATUS_LSQ_DEQ            = 18,
    MEMBLOCK_STATUS_SUCCESS            = 19,
    MEMBLOCK_STATUS_TERMINAL_DONE      = 20,
    MEMBLOCK_STATUS_LOAD_WRITEBACK     = 21,
    MEMBLOCK_STATUS_STA_WRITEBACK      = 22,
    MEMBLOCK_STATUS_STD_WRITEBACK      = 23,
    MEMBLOCK_STATUS_LOAD_PASS          = 24,
    MEMBLOCK_STATUS_STA_PASS           = 25,
    MEMBLOCK_STATUS_STD_PASS           = 26,
    MEMBLOCK_STATUS_LOAD_FAULT         = 27,
    MEMBLOCK_STATUS_STA_FAULT          = 28,
    MEMBLOCK_STATUS_STD_FAULT          = 29
} memblock_status_field_e;

// 中文注释：既有 TL A.user_reqSource 的编译期编码，来自 utility BusKeyField.scala；不是 runtime 配置。
typedef enum bit [4:0] {
    MEMBLOCK_REQ_CPU_LOAD = 5'd2, MEMBLOCK_REQ_CPU_STORE = 5'd3,
    MEMBLOCK_REQ_CPU_ATOMIC = 5'd4, MEMBLOCK_REQ_L1_PREFETCH = 5'd6
} memblock_tl_req_source_e;

`endif
