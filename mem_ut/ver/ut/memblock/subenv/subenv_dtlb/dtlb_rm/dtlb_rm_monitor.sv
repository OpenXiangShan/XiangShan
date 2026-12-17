`ifndef MEMBLOCK_DTLB_RM_MONITOR_SV
`define MEMBLOCK_DTLB_RM_MONITOR_SV
`include "memblock_compile_params.svh"
`ifdef MEMBLOCK_RM_DTLB_EN
module dtlb_rm_monitor #(
    parameter int PORTS = 4,
    parameter string GROUP = "LD"
) (
    input wire clock, reset,
    input dtlb_rm_pkg::sample_t stimulus,
    input dtlb_rm_pkg::result_t observed, present,
    input dtlb_rm_pkg::ways_t stored_valid,
    input dtlb_rm_pkg::entries_t stored,
    input dtlb_rm_pkg::plru_t replacement,
    input dtlb_rm_pkg::counts_t multi_counts
);
    import dtlb_rm_pkg::*;
    dtlb_model model;
    longint unsigned cycle, age, responses, walks, checked_entries, errors;
    longint unsigned checked_cycles, failed_cycles;
    bit initialized;
    clocking mon_cb @(posedge clock);
        default input #1step;
        input reset, stimulus, observed, stored_valid, stored, replacement, multi_counts;
    endclocking

    function automatic void mismatch(input string detail);
        string msg;
        errors++;
        msg = $sformatf("%m group=%s cycle=%0d %s (expected=RM actual=DUT)",GROUP,cycle,detail);
`ifdef TCNT_USE_UVM12
        uvm_pkg::uvm_report_error("DTLB_RM",msg);
`else
        $error("DTLB_RM %s",msg);
`endif
    endfunction
`ifdef TCNT_USE_UVM12
    `include "dtlb_rm_trace.sv"
    // 在请求拍固定身份，次拍只发布模型预测给本地检查器。
    req_t previous_req[PORTS];
    dtlb_rm_owner_t previous_id[PORTS];
    bit previous_owned[PORTS];
    function automatic void publish_commit_inputs(input sample_t s, input result_t exp);
        resp_t e;
        bit st;
        logic eligible;
        st = GROUP == "ST";
        if (!st && GROUP != "LD") return;
        for (int i = 0; i < PORTS; i++) begin
            if (previous_owned[i]) begin
                e = exp.port[i];
                eligible = e.valid && !e.miss && !e.replay && e.pmp_valid &&
                           !(|model.alternatives[i]) && !flushed(previous_req[i].rob,s.redir) &&
                           (st ? ((e.pf_st ^ e.gpf_st) && !e.af_st) :
                                 ((e.pf_ld ^ e.gpf_ld) && !e.af_ld));
                dtlb_rm_commit_source::capture(st,previous_id[i],previous_req[i],e,eligible);
            end
            previous_req[i] = s.req[i];
            previous_owned[i] = 0;
            if (s.req[i].valid === 1'b1 && s.req[i].hwpf === 1'b0 &&
                s.req[i].bypass === 1'b0 && s.req[i].cmd === (st ? 3'd1 : 3'd0))
                previous_owned[i] = dtlb_rm_commit_source::lookup(st,s.req[i].rob,previous_id[i]);
        end
    endfunction
`endif
    `include "dtlb_rm_checker.sv"
    `include "dtlb_rm_storage_checker.sv"

    initial begin
        sample_t s;
        result_t predicted;
        longint unsigned errors_before;
        cycle = 0;
        age = 0;
        responses = 0;
        walks = 0;
        checked_entries = 0;
        checked_cycles = 0;
        failed_cycles = 0;
        errors = 0;
        model = new(PORTS);
        $display("[DTLB_RM] %m active ports=%0d ways=%0d",PORTS,WAYS);
        forever begin
            @(mon_cb);
            cycle++;
            s = mon_cb.stimulus;
            if (mon_cb.reset === 1'b1) begin
                initialized = 1;
                age = 0;
                model.reset_state();
                model.sample_control(s);
`ifdef TCNT_USE_UVM12
                foreach (previous_owned[i]) previous_owned[i] = 0;
                if (GROUP == "LD" || GROUP == "ST")
                    dtlb_rm_commit_source::clear(GROUP == "ST");
`endif
            end else if (initialized && mon_cb.reset === 1'b0) begin
                errors_before = errors;
`ifdef TCNT_USE_UVM12
                trace_inputs(s);
`endif
                check_storage(mon_cb.stored_valid,mon_cb.stored,mon_cb.replacement,mon_cb.multi_counts);
                // 本级按 G.U=1 建模，保留 PTW 原始输入供观察，不再根据 G.U 判错。
                model.step(s,predicted);
`ifdef TCNT_USE_UVM12
                publish_commit_inputs(s,predicted);
`endif
                check_outputs(predicted,mon_cb.observed,present);
                checked_cycles++;
                if (errors != errors_before) failed_cycles++;
`ifdef TCNT_USE_UVM12
                trace_cycle(s,predicted,mon_cb.observed,errors-errors_before);
`endif
                age++;
            end else if (initialized) mismatch("unknown reset");
        end
    end
    final begin
        $display("[DTLB_RM_TOTAL] %m group=%s checked_cycles=%0d failed_cycles=%0d",GROUP,checked_cycles,failed_cycles);
        $display("[DTLB_RM] %m cycles=%0d requests=%0d responses=%0d walks=%0d refills=%0d checked_entries=%0d multi=%0d getGpa=%0d errors=%0d",
            cycle,model.lookups,responses,walks,model.refills,checked_entries,model.multi_hits,model.recoveries,errors);
    end
endmodule
`ifdef TCNT_USE_UVM12
    `include "dtlb_rm_commit_monitor.svh"
`endif
`endif
`endif
