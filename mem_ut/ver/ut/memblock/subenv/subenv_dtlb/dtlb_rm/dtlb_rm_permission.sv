// 从访问类别和两阶段独立权限计算异常。页表读导致的 AF 已由 PTW 标记。
// 本级假定 G.U=1；仍使用 S1.U、G 级 R/W/X、A/D 和 PTW 返回的故障位。
function automatic resp_t permissions(input pipe_t q, input csr_t c,
    input translation_t x, input logic [1:0] stage, input logic enabled,
    input logic [1:0] mode);
    resp_t outp;
    logic ld, st, guest, sum, mxr, user_ok, read_ok, gread_ok;
    logic af, pf, gpf, use_vs, use_g, pre_fault;
    perm_t a;
    gperm_t b;
    a = x.perm;
    b = x.gp;
    outp = '0;
    guest = q.virt || q.req.hyper;
    ld = q.req.cmd[1:0] == 0;
    st = q.req.cmd[1:0] == 1;
    sum = guest ? c.vsum : c.sum;
    mxr = c.mxr || (guest && c.vmxr);
    user_ok = (mode != 0 || a.u) && (mode != 1 || !a.u || sum);
    read_ok = q.req.hlvx ? a.x : a.r || (mxr && a.x);
    gread_ok = q.req.hlvx ? b.x : b.r || (c.mxr && b.x);
    use_vs = enabled && stage != GUEST;
    use_g = enabled && stage[1];
    pre_fault = q.pre.pf || q.pre.gpf || q.pre.af;
    outp.ext = !pre_fault;
    outp.hyper = q.valid && q.req.hyper;
    outp.nonleaf = !pre_fault && (non_leaf(a) || (fake_pte(a) && stage != GUEST));
    if (pre_fault) begin
        pf = q.pre.pf;
        gpf = q.pre.gpf;
        af = q.pre.af;
    end else begin
        af = (use_vs && a.af) || (use_g && b.af);
        pf = use_vs && !af && !outp.nonleaf &&
             (a.pf || !user_ok || !a.a || (ld && !read_ok) || (st && (!a.w || !a.d)));
        gpf = use_g && !af && !pf &&
              (b.pf || !b.a || (ld && !gread_ok) || (st && (!b.w || !b.d)));
    end
    outp.pf_ld = pf && ld;
    outp.pf_st = pf && st;
    outp.gpf_ld = gpf && ld;
    outp.gpf_st = gpf && st;
    outp.af_ld = af && ld;
    outp.af_st = af && st;
    if (enabled)
        outp.pbmt = (stage == GUEST || (stage == BOTH && x.pbmt == 0)) ? x.gpbmt : x.pbmt;
    return outp;
endfunction
