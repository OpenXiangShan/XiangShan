// V2 Kunminghu，结构顺序同时定义被动采样总线的布局。信号保留四态。
localparam int WAYS = 48, SECTORS = 8, LANES = 4;
localparam logic [1:0] HOST = 0, VS = 1, GUEST = 2, BOTH = 3;
typedef logic [37:0] vpn_t;
typedef logic [35:0] ppn_t;
typedef logic [47:0] ways_t;
typedef logic [46:0] plru_t;
typedef logic [8:0] rob_t; // {flag, value}
typedef logic [7:0][2:0] lows_t;

typedef struct packed {
    logic [3:0] satp, vsatp, hgatp;
    logic [15:0] asid, vasid, vmid;
    logic satp_changed, vsatp_changed, hgatp_changed, virt_changed;
    logic bme, cmode, mxr, sum, vmxr, vsum, virt, spvp, debug_mode, refresh;
    logic [1:0] imode, dmode, mseccfg, menvcfg, henvcfg, hstatus, senvcfg;
} csr_t;

typedef struct packed {
    logic valid, all_va, all_id, flush_pipe, hv, hg;
    logic [49:0] addr;
    logic [15:0] id;
} fence_t;

typedef struct packed {
    logic valid, self;
    rob_t rob;
} redirect_t;

typedef struct packed {
    logic valid;
    logic [49:0] va;
    logic [63:0] fullva;
    logic check_va;
    logic [2:0] cmd;
    logic hyper, hlvx;
    logic [2:0] size;
    logic kill, hwpf, bypass;
    logic [47:0] pmp_addr;
    logic mabuf;
    rob_t rob;
    logic late_kill;
} req_t;

typedef struct packed {
    logic pf, af, v, d, a, g, u, x, w, r;
} perm_t;

typedef struct packed {
    logic valid;
    logic [1:0] stage;
    logic [34:0] tag;
    logic [15:0] asid;
    logic [13:0] vmid;
    logic napot;
    logic [1:0] pbmt, lvl;
    perm_t perm;
    logic [40:0] ppn;
    logic [2:0] addr_low;
    lows_t low;
    logic [7:0] sectors, pteidx;
    vpn_t gtag;
    logic [13:0] gvmid;
    logic gnapot;
    logic [1:0] gpbmt, glvl;
    perm_t gp;
    vpn_t gppn;
    logic get_gpa, hwpf;
} ptw_t;

typedef struct packed {
    csr_t csr;
    fence_t fence_op;
    redirect_t redir;
    rob_t pending_rob;
    ptw_t ptw;
    req_t [LANES-1:0] req;
} sample_t;

// 只含实际 TLBFA 中保留的字段。G 阶段未保留 U/G/V，不能从 DUT 读回。
typedef struct packed {
    logic pf, af, d, a, x, w, r;
} gperm_t;
typedef struct packed {
    logic [34:0] tag;
    logic [15:0] asid;
    logic [1:0] lvl;
    logic [32:0] ppn;
    logic napot;
    logic [1:0] pbmt, gpbmt;
    perm_t perm;
    logic [7:0] sectors, pteidx;
    lows_t low;
    gperm_t gp;
    logic [13:0] vmid;
    logic [1:0] stage;
    logic hwpf;
} entry_t;
typedef entry_t [WAYS-1:0] entries_t;
typedef logic [LANES-1:0][4:0] counts_t;

typedef struct packed {
    logic valid;
    logic [47:0] pa, pa_dup;
    logic [63:0] gpa, fullva, trigger_va;
    logic [1:0] pbmt;
    logic miss, fast_miss, nonleaf, ext, hyper;
    logic gpf_ld, gpf_st, pf_ld, pf_st, af_ld, af_st;
    logic walk;
    vpn_t vpn;
    logic [1:0] stage;
    logic get_gpa, hwpf, pmp_valid;
    logic [47:0] pmp_addr;
    logic [2:0] pmp_cmd;
    logic [1:0] pmp_mode;
    logic replay, wait_rob;
} resp_t;
typedef struct packed {
    resp_t [LANES-1:0] port;
    logic [5:0] accesses, misses;
} result_t;

typedef struct packed {
    logic [63:0] effective, report_va;
    logic pf, gpf, af;
} precheck_t;
typedef struct packed {
    logic [43:0] gvpn;
    logic [1:0] lvl;
    logic leaf, fake;
} gpa_info_t;
typedef struct packed {
    logic [35:0] ppn;
    logic [1:0] pbmt, gpbmt, stage;
    perm_t perm;
    gperm_t gp;
} translation_t;
typedef struct packed {
    req_t req;
    logic valid, fire, virt, bypass;
    precheck_t pre;
    ways_t hits, reject_mask;
    logic forwarded;
    translation_t fwd;
    gpa_info_t gpa;
} pipe_t;
typedef struct packed {
    logic busy, clear_next, owner_valid, filled;
    rob_t owner;
    vpn_t vpn;
    logic [1:0] stage;
    logic [8:0] count;
    gpa_info_t info;
} recovery_t;
