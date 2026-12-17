// 先独立比较 valid，再按期望有效域解码，不因错误的实际 valid 漏报。
// 端口被优化掉的字段由 present 标记。PMP 和 PTW 各自使用独立 valid。
`define DTLB_RM_FIELD(F) \
    if (|m.F) begin \
        checked.F = '1; \
        if ((a.F !== e.F) || $isunknown(a.F)) \
            mismatch($sformatf("port=%0d va=%h stage=%b %s expected=%h actual=%h", \
                     i,e.trigger_va,e.stage,`"F`",e.F,a.F)); \
    end

// 未执行覆盖该地址的 SFENCE.VMA 时，允许采用完整的旧或新翻译。只要求本次访问结果
// 来自同一候选，不因未使用的另一阶段、权限位或 fault 时无效的 PA 误报。
function automatic logic legal_fallback(input int i, input resp_t a, input resp_t mask);
    resp_t candidate, compare_bits;
    for (int w = 0; w < WAYS; w++) if (model.alternatives[i][w]) begin
        candidate = model.candidate[i][w];
        compare_bits = '0;
        compare_bits.gpf_ld = 1;
        compare_bits.gpf_st = 1;
        compare_bits.pf_ld = 1;
        compare_bits.pf_st = 1;
        compare_bits.af_ld = 1;
        compare_bits.af_st = 1;
        if (candidate.gpf_ld || candidate.gpf_st) compare_bits.nonleaf = 1;
        else if (!(candidate.pf_ld || candidate.pf_st || candidate.af_ld || candidate.af_st)) begin
            compare_bits.pa = '1;
            compare_bits.pa_dup = '1;
            compare_bits.pbmt = '1;
            compare_bits.pmp_addr = '1;
        end
        compare_bits &= mask;
        if (((candidate ^ a) & compare_bits) === '0) return 1;
    end
    return 0;
endfunction

function automatic void check_outputs(input result_t exp, input result_t act, input result_t mask);
    resp_t e, a, m, checked;
    longint unsigned before_port, before_ptw;
    logic fault, fallback;
    for (int i = 0; i < PORTS; i++) begin
        checked = '0;
        before_port = errors;
        e = exp.port[i];
        a = act.port[i];
        m = mask.port[i];
        fallback = |model.alternatives[i] && !e.miss;
        fault = e.pf_ld || e.pf_st || e.gpf_ld || e.gpf_st || e.af_ld || e.af_st;
        if (e.valid) responses++;
        if (e.walk) walks++;
        `DTLB_RM_FIELD(valid)
        // 空闲预取口的 no_translate 在首次请求前可为 X。仅允许由此输入
        // 推导出的同值 X；已知值不匹配、非空闲的 X 仍须报错。
        if (!(model.idle_bypass_x[i] && e.pmp_valid === 1'bx && a.pmp_valid === 1'bx)) begin
            `DTLB_RM_FIELD(pmp_valid)
        end
        `DTLB_RM_FIELD(replay)
        `DTLB_RM_FIELD(wait_rob)
        if (e.valid) begin
            `DTLB_RM_FIELD(miss)
            `DTLB_RM_FIELD(fast_miss)
            `DTLB_RM_FIELD(fullva)
            `DTLB_RM_FIELD(trigger_va)
            `DTLB_RM_FIELD(ext)
            `DTLB_RM_FIELD(hyper)
        end
        if (fallback && !legal_fallback(i,a,m)) begin
            string choices;
            choices = "";
            for (int w = 0; w < WAYS; w++) if (model.alternatives[i][w])
                choices = {choices,$sformatf(" way%0d:%h",w,model.candidate[i][w] & m)};
            mismatch($sformatf("port=%0d va=%h multi-hit result is not a candidate mapping ways=%h expected={%s} actual=%h pa=%h pbmt=%h",
                     i,e.trigger_va,model.alternatives[i],choices,a & m,a.pa,a.pbmt));
        end
        if (e.valid && !e.miss && !fallback) begin
            `DTLB_RM_FIELD(gpf_ld)
            `DTLB_RM_FIELD(gpf_st)
            `DTLB_RM_FIELD(pf_ld)
            `DTLB_RM_FIELD(pf_st)
            `DTLB_RM_FIELD(af_ld)
            `DTLB_RM_FIELD(af_st)
        end
        if (e.valid && !e.miss && !fault && !fallback) begin
            `DTLB_RM_FIELD(pa)
            `DTLB_RM_FIELD(pa_dup)
            `DTLB_RM_FIELD(pbmt)
        end
        if (e.valid && !e.miss && (e.gpf_ld || e.gpf_st)) begin
            `DTLB_RM_FIELD(nonleaf)
            `DTLB_RM_FIELD(gpa)
        end
        if (e.pmp_valid) begin
            `DTLB_RM_FIELD(pmp_mode)
            `DTLB_RM_FIELD(pmp_cmd)
            if (!fallback || fault) begin
                `DTLB_RM_FIELD(pmp_addr)
            end
        end
        // 分隔两个输出通道的判定，日志复用实际比较门控，不另造通过条件。
        before_ptw = errors;
        `DTLB_RM_FIELD(walk)
        if (e.walk) begin
            `DTLB_RM_FIELD(vpn)
            `DTLB_RM_FIELD(stage)
            `DTLB_RM_FIELD(get_gpa)
            `DTLB_RM_FIELD(hwpf)
        end
`ifdef TCNT_USE_UVM12
        trace_outputs(i,e,a,checked,fallback,before_ptw != before_port,errors != before_ptw);
`endif
    end
    if (age >= 3 && (|mask.accesses) &&
        ({exp.accesses,exp.misses} !== {act.accesses,act.misses} ||
          $isunknown({act.accesses,act.misses})))
        mismatch($sformatf("perf expected=%0d/%0d actual=%0d/%0d",
                 exp.accesses,exp.misses,act.accesses,act.misses));
    if (|model.duplicate)
        mismatch($sformatf("duplicate PTW refill ways=%h",model.duplicate));
endfunction
`undef DTLB_RM_FIELD
