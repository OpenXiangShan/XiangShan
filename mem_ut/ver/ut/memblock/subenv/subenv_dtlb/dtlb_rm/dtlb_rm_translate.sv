// 按 DTLB 本地两拍延迟后的 CSR 解释输入。stage 表示失效域，Bare 仍需另判翻译使能。
function automatic logic [1:0] stage_of(input csr_t c, input logic guest);
    if (!guest) return HOST;
    if (c.vsatp == 0) return GUEST;
    return c.hgatp == 0 ? VS : BOTH;
endfunction

function automatic logic paging(input csr_t c, input logic guest, input logic [1:0] mode);
    return mode != 3 && (guest ? ((c.vsatp inside {8,9}) || (c.hgatp inside {8,9}))
                              : (c.satp inside {8,9}));
endfunction

function automatic logic flushed(input rob_t rob, input redirect_t rd);
    return rd.valid && ((rd.self && rob == rd.rob) ||
        ((rob[8] != rd.rob[8]) ^ (rob[7:0] > rd.rob[7:0])));
endfunction

function automatic logic [63:0] mask_pointer(input logic [63:0] va,
    input logic [1:0] pmm, input logic sign_extend);
    case (pmm)
        2: return {{7{sign_extend && va[56]}}, va[56:0]};
        3: return {{16{sign_extend && va[47]}}, va[47:0]};
        default: return va;
    endcase
endfunction

function automatic precheck_t precheck(input req_t r, input csr_t c);
    precheck_t p;
    logic guest, translate, virtual_va;
    logic [1:0] mode, pmm, bad;
    logic [3:0] scheme;
    logic [63:0] last_va, a;
    p = '0;
    guest = r.hyper || c.virt;
    mode = r.hyper ? {1'b0,c.spvp} : c.dmode;
    translate = paging(c, guest, mode);
    virtual_va = translate && (!guest || c.vsatp != 0);
    scheme = !guest ? c.satp : (virtual_va ? c.vsatp : c.hgatp);
    pmm = 0;
    if (!r.hlvx) begin
        if (mode == 3) pmm = c.mseccfg;
        else if (!(c.mxr || (guest && c.vmxr))) begin
            if (mode == 1) pmm = guest ? c.henvcfg : c.menvcfg;
            else if (r.hyper && c.imode == 0) pmm = c.hstatus;
            else if (mode == 0) pmm = c.senvcfg;
        end
    end
    p.effective = mask_pointer(r.fullva, pmm, virtual_va);
    // Zpm 17.1.2.6：非对齐访问的各字节独立去标签。先加偏移再掩码，
    // 否则跨越 PMLEN=16 的符号位边界时会凭空产生一个非规范地址。
    last_va = r.fullva;
    if (r.cmd != 4 && r.cmd != 5 && r.size <= 3)
        last_va += (64'd1 << r.size) - 1;
    last_va = mask_pointer(last_va,pmm,virtual_va);
    bad = 0;
    if (r.valid && r.check_va) begin
        for (int i = 0; i < 2; i++) begin
            a = i == 0 ? p.effective : last_va;
            if (!translate) bad[i] = |a[63:48];
            else if (virtual_va) bad[i] = scheme == 8 ?
                (a[63:39] != {25{a[38]}}) : (a[63:48] != {16{a[47]}});
            else bad[i] = scheme == 8 ? (|a[63:41]) : (|a[63:50]);
        end
    end
    p.report_va = bad == 2 ? {last_va[63:12],12'b0} : p.effective;
    p.af = (|bad) && !translate;
    p.pf = (|bad) && virtual_va;
    p.gpf = (|bad) && translate && !virtual_va;
    return p;
endfunction

// 统一以页号为单位，普通页、64 KiB、2 MiB、1 GiB、512 GiB 分别补 0/4/9/18/27 位。
function automatic vpn_t page_mask(input logic [1:0] lvl, input logic napot);
    case (lvl)
        3: return (38'd1 << 27)-1;
        2: return (38'd1 << 18)-1;
        1: return (38'd1 << 9)-1;
        default: return napot ? 38'hf : 0;
    endcase
endfunction
function automatic vpn_t merge_pn(input vpn_t base, input vpn_t source,
    input logic [1:0] lvl, input logic napot);
    vpn_t mask;
    mask = page_mask(lvl, napot);
    return (base & ~mask) | (source & mask);
endfunction
function automatic logic [1:0] merged_level(input ptw_t t);
    case (t.stage)
        GUEST: return t.glvl;
        BOTH: return t.lvl < t.glvl ? t.lvl : t.glvl;
        default: return t.lvl;
    endcase
endfunction
function automatic logic merged_n(input ptw_t t);
    case (t.stage)
        GUEST: return t.gnapot;
        BOTH: return (t.napot && (t.gnapot || t.glvl != 0)) ||
                     (t.gnapot && t.lvl != 0);
        default: return t.napot;
    endcase
endfunction
function automatic logic leaf(input perm_t a);
    return a.v && (a.r || a.x || a.w);
endfunction
function automatic logic fake_pte(input perm_t a);
    return !a.v && !a.pf && !a.af;
endfunction
function automatic logic non_leaf(input perm_t a);
    return a.v && !leaf(a) && !a.pf && !a.af;
endfunction
function automatic gperm_t stored_gp(input perm_t a);
    return {a.pf,a.af,a.d,a.a,a.x,a.w,a.r};
endfunction
function automatic logic [2:0] sector_index(input logic [7:0] bits);
    logic [2:0] idx;
    idx = 0;
    for (int i = 0; i < SECTORS; i++) if (bits[i]) idx |= i[2:0];
    return idx;
endfunction

// 普通旁路使用 addr_low 或 sector 范围。补取 GPA 的返回用 pteidx 重建原 VPN。
function automatic logic ptw_hit(input ptw_t t, input vpn_t vpn,
    input logic [1:0] stage, input csr_t c);
    vpn_t base, mask;
    if (!t.valid || stage != t.stage) return 0;
    mask = page_mask(merged_level(t),merged_n(t));
    base = {t.tag,t.addr_low};
    if (stage == GUEST) begin
        if ({2'b0,t.gvmid} != c.vmid) return 0;
        base = t.gtag;
    end else begin
        if (!t.perm.g && t.asid != (stage == HOST ? c.asid : c.vasid)) return 0;
        if (stage != HOST && {2'b0,t.vmid} != c.vmid) return 0;
        if (stage != BOTH && t.lvl == 0 && !t.napot) begin
            if (!t.sectors[vpn[2:0]]) return 0;
            mask[2:0] = 3'b111;
        end
    end
    return ((base ^ vpn) & ~mask) == 0;
endfunction
function automatic vpn_t refill_vpn(input ptw_t t, input vpn_t vpn);
    vpn_t base;
    base = t.stage == GUEST ? t.gtag : {t.tag,sector_index(t.pteidx)};
    return merge_pn(base,vpn,merged_level(t),merged_n(t));
endfunction

function automatic gpa_info_t gpa_info(input ptw_t t, input vpn_t vpn);
    gpa_info_t g;
    logic [43:0] raw;
    raw = {t.ppn,t.low[vpn[2:0]]};
    g.lvl = t.lvl;
    g.leaf = leaf(t.perm);
    g.fake = fake_pte(t.perm);
    g.gvpn = raw;
    if (!non_leaf(t.perm)) g.gvpn[37:0] = merge_pn(raw[37:0],vpn,t.lvl,t.napot);
    if (t.stage == GUEST) g.gvpn = {6'b0,t.gtag};
    return g;
endfunction

function automatic translation_t forward_ptw(input ptw_t t, input vpn_t vpn);
    translation_t x;
    vpn_t s1, s2;
    s1 = merge_pn({t.ppn[34:0],t.low[vpn[2:0]]},vpn,t.lvl,t.napot);
    s2 = merge_pn(t.gppn,t.stage == GUEST ? vpn : s1,t.glvl,t.gnapot);
    x.ppn = t.stage[1] ? s2[35:0] : s1[35:0];
    x.perm = t.perm;
    x.gp = stored_gp(t.gp);
    x.pbmt = t.pbmt;
    x.gpbmt = t.gpbmt;
    x.stage = t.stage;
    return x;
endfunction

function automatic logic [63:0] fault_gpa(input pipe_t q, input gpa_info_t g,
    input logic [1:0] stage, input csr_t c);
    logic [63:0] va;
    logic [1:0] idx;
    logic [11:0] off;
    va = (q.req.va[12] == q.pre.effective[12]) ? q.pre.effective : {14'b0,q.req.va};
    if (stage == GUEST) return va;
    idx = g.fake ? (c.vsatp == 8 ? 2'd2 : 2'd3) : g.lvl-1'b1;
    off = g.leaf ? va[11:0] : {va[12+int'(idx)*9 +: 9],3'b0};
    return {8'b0,g.gvpn,off};
endfunction
