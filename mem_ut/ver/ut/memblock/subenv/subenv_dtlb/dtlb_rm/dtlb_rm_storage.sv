// 仅由页表返回构造参考条目。异常项的失效范围可能大于两阶段合并后的叶页。
function automatic entry_t make_entry(input ptw_t t);
    entry_t e;
    vpn_t pn;
    e = '0;
    e.stage = t.stage;
    e.tag = t.stage == GUEST ? t.gtag[37:3] : t.tag;
    e.asid = t.asid;
    e.vmid = t.stage == GUEST ? t.gvmid : t.vmid;
    e.lvl = merged_level(t);
    if (t.stage == BOTH) begin
        // MMUBundle.scala 的外层 Mux 已包含 fake PTE；内层常量 3 不可达。
        if (t.perm.pf || t.perm.af || ((t.gp.pf || t.gp.af) && !leaf(t.perm)))
            e.lvl = t.lvl;
    end
    e.napot = merged_n(t);
    e.pbmt = t.pbmt;
    e.gpbmt = t.gpbmt;
    e.perm = t.perm;
    e.gp = stored_gp(t.gp);
    e.hwpf = t.hwpf;
    e.pteidx = t.stage == GUEST ? (8'b1 << t.gtag[2:0]) : t.pteidx;
    e.sectors = t.stage == GUEST ? e.pteidx : t.sectors;
    if (e.lvl != 0 || e.napot) e.sectors = '1;
    if (t.stage[1]) begin
        pn = merge_pn(t.gppn,t.gtag,t.glvl,t.gnapot);
        e.ppn = pn[35:3];
        e.low = {SECTORS{pn[2:0]}};
    end else begin
        e.ppn = t.ppn[32:0];
        e.low = t.low;
    end
    return e;
endfunction

function automatic logic has_page_fault(input entry_t e);
    return (e.stage != GUEST && e.perm.pf) || (e.stage[1] && e.gp.pf);
endfunction
function automatic logic tag_match(input entry_t e, input vpn_t vpn);
    vpn_t mask;
    mask = page_mask(e.lvl,e.napot);
    return ((e.tag ^ vpn[37:3]) & ~mask[37:3]) == 0;
endfunction
function automatic logic matches_page(input entry_t e, input vpn_t vpn,
    input logic [1:0] stage, input csr_t c);
    if (e.stage != stage || !e.sectors[vpn[2:0]]) return 0;
    if (stage != HOST && {2'b0,e.vmid} != c.vmid) return 0;
    if (stage != GUEST && !e.perm.g && e.asid != (stage == HOST ? c.asid : c.vasid)) return 0;
    if (stage[1] && e.lvl == 0 && !e.napot && !e.pteidx[vpn[2:0]]) return 0;
    return tag_match(e,vpn);
endfunction

// 单扇区重复回填为异常。多扇区合并及正在处理的维持多命中冲突单独处理。
function automatic logic duplicate_refill(input entry_t e, input ptw_t t, input csr_t c);
    logic [7:0] sel, idx;
    vpn_t va;
    idx = t.stage == GUEST ? 8'b1 << t.gtag[2:0] : t.pteidx;
    sel = t.stage == GUEST ? (t.gnapot ? 8'hff : idx) : (t.napot ? 8'hff : t.sectors);
    va = t.stage == GUEST ? t.gtag : {t.tag,3'b0};
    if (t.stage != e.stage || !$onehot(sel) || !(|(sel & e.sectors))) return 0;
    if (e.stage != HOST && ({2'b0,e.vmid} != c.vmid || e.pteidx != idx)) return 0;
    if (e.stage != GUEST && !t.perm.g && e.asid != (e.stage == HOST ? c.asid : c.vasid)) return 0;
    return tag_match(e,va);
endfunction

function automatic logic invalidate(input entry_t e, input fence_t f, input csr_t c);
    logic guest, in_vm, scope_id;
    guest = e.stage != HOST;
    in_vm = guest && {2'b0,e.vmid} == c.vmid;
    scope_id = f.all_id || (!e.perm.g && e.asid == f.id);
    if (!f.valid) return 0;
    if (f.hg) return guest && (f.all_id || {2'b0,e.vmid} == f.id);
    if (f.hv || c.virt) return in_vm && scope_id;
    if (f.all_va || (c.bme && !c.cmode)) return !guest && scope_id;
    // 地址限定的 SFENCE 在 V2 逐扇区命中后失效整路，允许额外失效。
    return scope_id && e.sectors[f.addr[14:12]] && tag_match(e,f.addr[49:12]);
endfunction
function automatic translation_t read_entry(input entry_t e, input vpn_t vpn);
    translation_t x;
    vpn_t pn;
    pn = merge_pn({2'b0,e.ppn,e.low[vpn[2:0]]},vpn,e.lvl,e.napot);
    x.ppn = pn[35:0];
    x.pbmt = e.pbmt;
    x.gpbmt = e.gpbmt;
    x.perm = e.perm;
    x.gp = e.gp;
    x.stage = e.stage;
    return x;
endfunction
