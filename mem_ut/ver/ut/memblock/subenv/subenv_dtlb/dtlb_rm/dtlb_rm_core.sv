// 每个 TLBNonBlock 实例独占一个对象。step 在同一份旧状态上完成并行预测，最后统一提交。
// observed 信号不会传入本类。对带寄存器的表项，监控器在本拍 step 之前检查上拍提交值。
class dtlb_model;
    int ports;
    entry_t ram[WAYS];
    ways_t valid;
    plru_t tree;
    counts_t conflicts;
    logic last_write;
    logic [5:0] last_way;
    csr_t csr_d1, csr_d2;
    fence_t fence_d1, fence_d2;
    pipe_t pipe_q[LANES];
    recovery_t rec;
    ptw_t previous;
    redirect_t previous_redirect;
    logic [5:0] access_d1, access_d2, miss_d1, miss_d2;
    ways_t duplicate;
    logic [LANES-1:0] idle_bypass_x;
    // 仅回退拍有效。候选在同拍写 RAM 之前保存，绝不从实际输出反推。
    ways_t alternatives[LANES];
    resp_t candidate[LANES][WAYS];
    longint unsigned refills, lookups, multi_hits, recoveries;
    function new(input int n);
        ports = n;
        csr_d1 = '0;
        fence_d1 = '0;
        refills = 0;
        lookups = 0;
        multi_hits = 0;
        recoveries = 0;
        reset_state();
    endfunction

    function void reset_state();
        valid = '0;
        tree = '0;
        conflicts = '0;
        rec = '0;
        last_write = 0;
        last_way = 0;
        previous = '0;
        previous_redirect = '0;
        idle_bypass_x = '0;
        duplicate = '0;
        foreach (alternatives[i]) alternatives[i] = '0;
        access_d1 = 0;
        access_d2 = 0;
        miss_d1 = 0;
        miss_d2 = 0;
        foreach (pipe_q[i]) pipe_q[i] = '0;
        foreach (ram[w]) ram[w] = '0;
    endfunction

    // DelayN 和 noTranslateReg 都没有 reset，复位期间仍采样。
    function void sample_control(input sample_t s);
        for (int i = 0; i < ports; i++) pipe_q[i].bypass = s.req[i].bypass;
        csr_d2 = csr_d1;
        csr_d1 = s.csr;
        fence_d2 = fence_d1;
        fence_d1 = s.fence_op;
    endfunction

    function void step(input sample_t s, output result_t expected);
        csr_t c;
        fence_t f;
        recovery_t next_rec;
        pipe_t incoming[LANES], q, n;
        req_t r;
        resp_t o;
        translation_t x, single_way;
        resp_t option_result;
        gpa_info_t info;
        logic [1:0] mode, stage, input_stage;
        logic guest, enabled, ready_gpa, has_gpf, pre_fault, hit, missed;
        logic multiple, rejected, storage_hit, prev_redir, eligible, start_gpa, clear_gpa;
        logic same_return, global_flush, write_en, pf_clear, suppress, flushed_owner;
        logic [5:0] write_way, touch_way;
        logic [5:0] accesses, misses;
        ways_t purge, in_conflict, rejected_pf, redirect_pf, next_valid;
        plru_t next_tree;
        counts_t next_counts;
        vpn_t vpn;
        c = csr_d2;
        f = fence_d2;
        expected = '0;
        expected.accesses = access_d2;
        expected.misses = miss_d2;
        accesses = 0;
        misses = 0;
        next_rec = rec;
        next_rec.clear_next = 0;
        next_counts = conflicts;
        next_tree = tree;
        duplicate = '0;
        foreach (alternatives[i]) alternatives[i] = '0;
        start_gpa = 0;
        clear_gpa = 0;
        purge = '0;
        in_conflict = '0;
        global_flush = f.valid || c.satp_changed || c.vsatp_changed || c.hgatp_changed || c.virt_changed;
        flushed_owner = rec.owner_valid && flushed(rec.owner,s.redir);
        same_return = s.ptw.valid && rec.busy && s.ptw.stage == rec.stage &&
                      refill_vpn(s.ptw,rec.vpn) == rec.vpn;
        // 先汇总所有端口的冲突，保证跨端口清除在本拍输入查找前生效。
        for (int i = 0; i < ports; i++) begin
            q = pipe_q[i];
            if (q.fire && $countones(q.hits) > 1) begin
                in_conflict |= q.hits;
                if (!conflicts[i][4]) purge |= q.hits;
                multi_hits++;
            end
        end
        // 返回级与本拍 PTW 同时可见。端口按声明次序折叠写入优先级。
        for (int i = 0; i < ports; i++) begin
            q = pipe_q[i];
            r = s.req[i];
            vpn = q.req.va[49:12];
            guest = q.virt || (q.valid && q.req.hyper);
            mode = q.valid && q.req.hyper ? {1'b0,c.spvp} : c.dmode;
            stage = stage_of(c,guest);
            enabled = paging(c,guest,mode) && !q.bypass;
            multiple = $countones(q.hits) > 1;
            rejected = |(q.hits & q.reject_mask);
            storage_hit = (|q.hits) && (!multiple || conflicts[i][4]) && !rejected;
            if (s.redir.valid) next_counts[i] = 0;
            else if (q.fire && !conflicts[i][4]) begin
                if (storage_hit) next_counts[i] = 0;
                else if (multiple && !rejected) next_counts[i] = conflicts[i]+5'd1;
            end
            x = '0;
            touch_way = 0;
            if (q.fire) begin
                for (int w = 0; w < WAYS; w++) if (q.hits[w]) begin
                    x |= read_entry(ram[w],vpn);
                    touch_way = w[5:0];
                end
                if (storage_hit && multiple && !q.forwarded && enabled && q.valid &&
                    !(q.pre.af || q.pre.pf || q.pre.gpf)) begin
                    alternatives[i] = q.hits;
                    for (int w = 0; w < WAYS; w++) if (q.hits[w]) begin
                        single_way = read_entry(ram[w],vpn);
                        option_result = permissions(q,c,single_way,stage,enabled,mode);
                        option_result.pa = {single_way.ppn,q.req.va[11:0]};
                        option_result.pa_dup = option_result.pa;
                        option_result.pmp_addr = option_result.pa;
                        candidate[i][w] = option_result;
                    end
                end
                if (!last_write && storage_hit && !multiple) next_tree = touch(next_tree,touch_way);
            end
            if (q.forwarded) x = q.fwd;
            info = q.forwarded ? q.gpa : rec.info;
            hit = storage_hit || q.forwarded;
            o = permissions(q,c,x,stage,enabled,mode);
            pre_fault = !o.ext;
            has_gpf = hit && (o.gpf_ld || o.gpf_st);
            ready_gpa = rec.filled && rec.vpn == vpn && rec.stage == stage;
            prev_redir = flushed(q.req.rob,previous_redirect);
            missed = (!hit && enabled) || (has_gpf && !q.forwarded && !ready_gpa &&
                     stage != GUEST && !q.req.hwpf && !prev_redir);
            o.valid = q.valid;
            o.miss = missed && !pre_fault;
            o.fast_miss = !hit && enabled;
            o.fullva = q.pre.report_va;
            o.trigger_va = q.pre.effective;
            o.pa = enabled ? {x.ppn,q.req.va[11:0]} : (q.bypass ? r.pmp_addr : q.req.va[47:0]);
            o.pa_dup = o.pa;
            o.gpa = pre_fault ? o.fullva : fault_gpa(q,info,x.stage,c);
            o.pmp_valid = q.valid || q.bypass;
            idle_bypass_x[i] = (q.fire === 1'b0) && $isunknown(q.bypass);
            o.pmp_addr = o.pa;
            o.pmp_cmd = q.req.hlvx ? 3'b111 : q.req.cmd;
            o.pmp_mode = q.req.hwpf ? c.dmode : mode;
            // 对 GPF 补取的占有、清除和返回使用旧 owner 匹配，不允许在同拍互相穿透。
            input_stage = stage_of(c,c.virt || r.hyper);
            n = '0;
            n.forwarded = ptw_hit(s.ptw,r.va[49:12],input_stage,c);
            if (n.forwarded) begin
                n.fwd = forward_ptw(s.ptw,r.va[49:12]);
                n.gpa = gpa_info(s.ptw,r.va[49:12]);
            end
            eligible = q.valid && !q.forwarded && !ready_gpa && stage != GUEST &&
                       has_gpf && !rec.busy && !r.late_kill && !q.req.hwpf &&
                       !flushed(q.req.rob,s.redir) && !prev_redir;
            if (flushed_owner || rec.clear_next || (&rec.count) || (|purge)) begin
                next_rec.busy = 0;
                next_rec.filled = 0;
                next_rec.vpn = 0;
                next_rec.owner_valid = 0;
                clear_gpa = 1;
            end else if (eligible) begin
                if (q.req.rob == s.pending_rob || q.req.mabuf || q.req.cmd[1:0] == 2) begin
                    start_gpa = 1;
                    next_rec.busy = 1;
                    next_rec.vpn = vpn;
                    next_rec.stage = stage;
                    next_rec.filled = 0;
                    next_rec.owner = q.req.rob;
                    next_rec.owner_valid = 1;
                    next_rec.clear_next |= n.forwarded;
                end else o.wait_rob = 1;
            end else if (same_return) begin
                next_rec.info = gpa_info(s.ptw,rec.vpn);
                next_rec.filled = 1;
            end
            if (q.valid && has_gpf && ready_gpa) begin
                next_rec.busy = 0;
                clear_gpa = 1;
            end
            o.vpn = vpn;
            o.stage = stage_of(c,q.virt || q.req.hyper);
            o.get_gpa = has_gpf && hit;
            o.hwpf = q.req.hwpf;
            suppress = ptw_hit(s.ptw,vpn,o.stage,c) || ptw_hit(previous,vpn,o.stage,c) ||
                       o.wait_rob || (rec.busy && !(rec.vpn == vpn && rec.stage == o.stage) && !rec.filled);
            o.replay = (q.valid && missed && suppress) || (r.late_kill && q.fire);
            o.walk = q.valid && missed && !o.replay;
            expected.port[i] = o;
            if (q.fire && enabled) accesses++;
            if (o.walk) misses++;
            n.fire = r.valid;
            n.valid = r.valid && !r.kill;
            n.req = r.valid ? r : q.req;
            n.virt = r.valid ? c.virt : q.virt;
            n.pre = precheck(r,c);
            incoming[i] = n;
        end

        if (start_gpa || clear_gpa || (&rec.count)) next_rec.count = 0;
        else if (rec.busy && s.ptw.valid && s.ptw.get_gpa) next_rec.count = rec.count+9'd1;
        if (start_gpa) recoveries++;
        write_en = s.ptw.valid && !s.ptw.get_gpa && !rec.busy && !start_gpa && !global_flush;
        write_way = victim(tree);
        // 前一拍写入独占替换更新。当前写路由拍初的树决定，查询屏蔽该路。
        if (last_write) next_tree = touch(tree,last_way);
        pf_clear = rec.busy ? flushed(rec.owner,s.redir) : (s.redir.valid && !start_gpa);
        redirect_pf = '0;
        rejected_pf = '0;
        next_valid = valid;
        for (int w = 0; w < WAYS; w++) if (valid[w]) begin
            if (invalidate(ram[w],f,c)) next_valid[w] = 0;
            redirect_pf[w] = c.refresh && pf_clear && has_page_fault(ram[w]);
        end
        for (int i = 0; i < ports; i++) begin
            r = s.req[i];
            n = incoming[i];
            n.reject_mask = purge | redirect_pf;
            if (r.valid) begin
                lookups++;
                input_stage = stage_of(c,c.virt || r.hyper);
                for (int w = 0; w < WAYS; w++) begin
                    if (valid[w] && !(write_en && write_way == w[5:0]) &&
                        matches_page(ram[w],r.va[49:12],input_stage,c)) begin
                        n.hits[w] = 1;
                        if (!r.hwpf && ram[w].hwpf && has_page_fault(ram[w])) begin
                            n.reject_mask[w] = 1;
                            rejected_pf[w] = 1;
                        end
                    end
                end
            end
            pipe_q[i] = n;
        end
        next_valid &= ~(redirect_pf | rejected_pf);
        if (write_en) begin
            for (int w = 0; w < WAYS; w++)
                if (valid[w] && !redirect_pf[w] && !rejected_pf[w] && !in_conflict[w])
                    duplicate[w] = duplicate_refill(ram[w],s.ptw,c);
            next_valid[write_way] = 1;
            ram[write_way] = make_entry(s.ptw);
            last_way = write_way;
            refills++;
        end
        valid = next_valid & ~purge;
        last_write = write_en;
        tree = next_tree;
        rec = next_rec;
        conflicts = next_counts;
        previous = s.ptw;
        previous_redirect = s.redir;
        access_d2 = access_d1;
        access_d1 = accesses;
        miss_d2 = miss_d1;
        miss_d1 = misses;
        sample_control(s);
    endfunction
endclass
