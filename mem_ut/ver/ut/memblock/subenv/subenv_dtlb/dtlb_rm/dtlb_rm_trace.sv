// 由 dtlb_rm_monitor 在工程 UVM 分支中包含。只读同一采样沿的快照。
// 每组仅一条 PTW 返回，不能按端口重复计数。晚取消也要记录（此时新 req 可无效）。
function automatic void trace_inputs(input sample_t s);
    req_t r;
    ptw_t t;
    t = s.ptw;
    for (int i = 0; i < PORTS; i++) begin
        r = s.req[i];
        if (r.valid !== 1'b0 || r.late_kill === 1'b1)
            uvm_pkg::uvm_report_info("DTLB_RM_REQ", $sformatf(
                {"group=%s cycle=%0d port=%0d valid=%b va=%h fullva=%h check_va=%b cmd=%b hyper=%b hlvx=%b size=%0d ",
                 "kill=%b hwpf=%b bypass=%b pmp_addr=%h mabuf=%b rob=%h late_kill=%b"},
                GROUP,cycle,i,r.valid,r.va,r.fullva,r.check_va,r.cmd,r.hyper,r.hlvx,r.size,
                r.kill,r.hwpf,r.bypass,r.pmp_addr,r.mabuf,r.rob,r.late_kill),uvm_pkg::UVM_LOW);
    end
    if (t.valid !== 1'b0)
        uvm_pkg::uvm_report_info("DTLB_RM_PTW_RESP", $sformatf(
            {"group=%s cycle=%0d valid=%b stage=%b tag=%h asid=%h vmid=%h napot=%b pbmt=%b lvl=%d ",
             "s1_pf_af_v_daguxwr=%b ppn=%h addr_low=%h low=%h sectors=%h pteidx=%h ",
             "gtag=%h gvmid=%h gnapot=%b gpbmt=%b glvl=%d g_pf_af_daguxwr=%b gppn=%h get_gpa=%b hwpf=%b"},
            GROUP,cycle,t.valid,t.stage,t.tag,t.asid,t.vmid,t.napot,t.pbmt,t.lvl,
            t.perm,t.ppn,t.addr_low,t.low,t.sectors,t.pteidx,
            t.gtag,t.gvmid,t.gnapot,t.gpbmt,t.glvl,
            {t.gp.pf,t.gp.af,t.gp.d,t.gp.a,t.gp.g,t.gp.u,t.gp.x,t.gp.w,t.gp.r},
            t.gppn,t.get_gpa,t.hwpf),uvm_pkg::UVM_LOW);
endfunction

// 原始值与实际比较使能分开打印，避免把 miss 拍的无效 PA 当作差异。
// check 位序和下方 resp_text 的字段顺序一致；每个字段只需一个使能位。
function automatic logic [23:0] resp_checks(input resp_t m);
    return {m.valid,m.miss,m.fast_miss,m.pa[0],m.pa_dup[0],m.pbmt[0],
            m.fullva[0],m.trigger_va[0],m.ext,m.hyper,
            m.gpf_ld,m.gpf_st,m.pf_ld,m.pf_st,m.af_ld,m.af_st,m.nonleaf,m.gpa[0],
            m.replay,m.wait_rob,m.pmp_valid,m.pmp_addr[0],m.pmp_cmd[0],m.pmp_mode[0]};
endfunction

function automatic string resp_text(input resp_t p);
    return $sformatf(
        {"valid=%b miss=%b fast_miss=%b pa=%h pa_dup=%h pbmt=%b fullva=%h trigger_va=%h ext=%b hyper=%b ",
         "gpf_ld=%b gpf_st=%b pf_ld=%b pf_st=%b af_ld=%b af_st=%b nonleaf=%b gpa=%h ",
         "replay=%b wait_rob=%b pmp_valid=%b pmp_addr=%h pmp_cmd=%b pmp_mode=%b"},
        p.valid,p.miss,p.fast_miss,p.pa,p.pa_dup,p.pbmt,p.fullva,p.trigger_va,p.ext,p.hyper,
        p.gpf_ld,p.gpf_st,p.pf_ld,p.pf_st,p.af_ld,p.af_st,p.nonleaf,p.gpa,
        p.replay,p.wait_rob,p.pmp_valid,p.pmp_addr,p.pmp_cmd,p.pmp_mode);
endfunction

function automatic string walk_text(input resp_t p);
    return $sformatf("valid=%b vpn=%h stage=%b get_gpa=%b hwpf=%b",p.walk,p.vpn,p.stage,p.get_gpa,p.hwpf);
endfunction

function automatic void trace_outputs(input int i, input resp_t e, a, m,
                                       input logic fallback, input bit resp_error, walk_error);
    if (e.valid !== 1'b0 || a.valid !== 1'b0 || e.pmp_valid === 1'b1 ||
        e.replay === 1'b1 || e.wait_rob === 1'b1 || resp_error)
        uvm_pkg::uvm_report_info("DTLB_RM_RESP", $sformatf(
            "group=%s cycle=%0d port=%0d result=%s check=%b fallback=%b RM={%s} DUT={%s}",
            GROUP,cycle,i,resp_error ? "FAIL" : "PASS",resp_checks(m),fallback,
            resp_text(e),resp_text(a)),uvm_pkg::UVM_LOW);
    if (e.walk !== 1'b0 || a.walk !== 1'b0 || walk_error)
        uvm_pkg::uvm_report_info("DTLB_RM_PTW_REQ", $sformatf(
            "group=%s cycle=%0d port=%0d result=%s check=%b RM={%s} DUT={%s}",
            GROUP,cycle,i,walk_error ? "FAIL" : "PASS",{m.walk,m.vpn[0],m.stage[0],m.get_gpa,m.hwpf},
            walk_text(e),walk_text(a)),uvm_pkg::UVM_LOW);
endfunction

// bit i 始终对应端口 i。即使两个接口都空闲，也保留该拍比较结果。
function automatic void trace_cycle(input sample_t s, input result_t e, a,
                                    input longint unsigned new_errors);
    logic [LANES-1:0] req, resp_rm, resp_dut, walk_rm, walk_dut;
    if (!uvm_pkg::uvm_report_enabled(uvm_pkg::UVM_MEDIUM,uvm_pkg::UVM_INFO,"DTLB_RM_CHECK")) return;
    req = '0;
    resp_rm = '0;
    resp_dut = '0;
    walk_rm = '0;
    walk_dut = '0;
    for (int i = 0; i < PORTS; i++) begin
        req[i] = s.req[i].valid;
        resp_rm[i] = e.port[i].valid;
        resp_dut[i] = a.port[i].valid;
        walk_rm[i] = e.port[i].walk;
        walk_dut[i] = a.port[i].walk;
    end
    uvm_pkg::uvm_report_info("DTLB_RM_CHECK", $sformatf(
        {"group=%s cycle=%0d result=%s errors=%0d req=%b ptw_resp=%b ",
         "resp_rm=%b resp_dut=%b ptw_req_rm=%b ptw_req_dut=%b"},
        GROUP,cycle,new_errors != 0 ? "FAIL" : "PASS",new_errors,req,s.ptw.valid,
        resp_rm,resp_dut,walk_rm,walk_dut),uvm_pkg::UVM_MEDIUM);
endfunction
