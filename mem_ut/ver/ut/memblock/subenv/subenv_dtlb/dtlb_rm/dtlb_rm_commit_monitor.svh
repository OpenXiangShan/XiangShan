// 独立观察 MemBlock 写回和已批准的提交。这里的游标、缓存、统计和错误均为 DTLB 私有。
module dtlb_rm_commit_monitor (
    input wire clock, reset,
    input dtlb_rm_pkg::dtlb_rm_wb_t [4:0] wb
);
    import seq_pkg::*;
    import dtlb_rm_pkg::*;

    typedef struct packed {
        dtlb_rm_owner_t owner;
        logic [23:0] vec;
    } load_wb_t;
    load_wb_t loads[memblock_rob_map_key_t];
    memblock_uid_t next_uid;
    longint unsigned page_checks, af_confirmed, no_proof, vector_errors, wb_xz;
    clocking wb_cb @(posedge clock);
        default input #1step;
        input reset, wb;
    endclocking

    // 终态向量只有两态，在原始有效写回上检查 X/Z。Load 只保留最终写回。
    function automatic void sample_wb(input int lane, input dtlb_rm_wb_t w);
        dtlb_rm_owner_t id;
        bit st;
        st = lane >= 3;
        if (w.valid !== 1'b1 || !dtlb_rm_commit_source::lookup(st,w.rob,id)) return;
        if ($isunknown(w.vec)) begin
            wb_xz++;
            uvm_pkg::uvm_report_error("DTLB_RM_WB_XZ",$sformatf(
                "uid=%0d rob=%h op=%s lane=%0d exception=%b",
                id.uid,w.rob,st ? "ST" : "LD",st ? lane-3 : lane,w.vec));
        end
        if (!st && {w.replay,w.flush_pipe} === 2'b00)
            loads[w.rob] = '{owner:id,vec:w.vec};
    endfunction

    // Load 同时检查 LDA 和终态，Store 以终态为准。不从实际向量反推期望。
    function automatic void check_commit(input common_data_transaction data,
        input memblock_uid_t uid, input status_transaction status_v);
        dtlb_rm_af_proof_t proof;
        dtlb_rm_owner_t id;
        dtlb_rm_verdict_e status_result, wb_result;
        bit [23:0] expected, terminal;
        logic [23:0] lda;
        bit st, wb_found, ok;
        rob_t rob;
        string detail;
        case (data.main_table_by_uid[uid].op_class)
            MEMBLOCK_OP_CLASS_INT_LOAD, MEMBLOCK_OP_CLASS_FP_LOAD: st = 0;
            MEMBLOCK_OP_CLASS_STORE: st = 1;
            default: return;
        endcase
        rob = {status_v.robIdx_flag,status_v.robIdx_value};
        id = dtlb_rm_commit_source::identity(uid,status_v,st);
        proof = dtlb_rm_commit_source::take(data,id,st,rob,expected);
        terminal = status_v.exception_vec;
        wb_found = 0;
        lda = '0;
        if (!st && loads.exists(rob)) begin
            wb_found = loads[rob].owner == id;
            if (wb_found) lda = loads[rob].vec;
            loads.delete(rob);
        end
        // 无局部页异常预测时也检查实际多出的 PF/GPF，避免样本缺失变成假通过。
        if (expected == '0 && !(st ? (terminal[15] || terminal[23]) :
            (terminal[13] || terminal[21] || lda[13] || lda[21]))) return;
        page_checks++;
        if (!proof.valid) no_proof++;
        status_result = dtlb_rm_check_vector(expected,terminal,st,proof);
        ok = expected != '0 && dtlb_rm_vector_ok(status_result);
        detail = "wb=NA";
        if (!st) begin
            wb_result = dtlb_rm_check_vector(expected,lda,st,proof);
            ok &= wb_found && dtlb_rm_vector_ok(wb_result);
            detail = wb_found ? $sformatf("wb=%06h wb_check=%s",lda,wb_result.name()) : "wb=MISSING";
        end
        if (ok && status_result == DTLB_AF_CONFIRMED) af_confirmed++;
        detail = $sformatf(
            {"uid=%0d rob=%0d/%0d op=%s expected=%06h status=%06h status_check=%s %s ",
             "proof=%b source=%s addr=%012h pma=%b pmp=%b pma_idx=%0d pmp_idx=%0d pma_gen=%0d pmp_gen=%0d ok=%b"},
            uid,rob[8],rob[7:0],st ? "ST" : "LD",expected,terminal,status_result.name(),detail,
            proof.valid,proof.state.name(),proof.addr,proof.pma,proof.pmp,proof.pma_index,
            proof.pmp_index,proof.pma_gen,proof.pmp_gen,ok);
        if (ok) uvm_pkg::uvm_report_info("DTLB_RM_COMMIT",detail,uvm_pkg::UVM_LOW);
        else begin
            vector_errors++;
            uvm_pkg::uvm_report_error("DTLB_RM_COMMIT",detail);
        end
    endfunction

    // 写回采样后只读取已批准的连续提交前缀。尚未发布的 UID 留到下一拍。
    initial begin
        common_data_transaction data;
        status_transaction status_v;
        forever begin
            @(wb_cb);
            if (wb_cb.reset !== 1'b0 || !memblock_sync_pkg::reset_backend_done ||
                memblock_sync_pkg::l2tlb_reset_active()) begin
                loads.delete();
                next_uid = 0;
                continue;
            end
            for (int lane = 0; lane < 5; lane++) sample_wb(lane,wb_cb.wb[lane]);
            @(negedge clock);
            data = common_data_transaction::m_inst;
            if (reset !== 1'b0 || memblock_sync_pkg::l2tlb_reset_active() ||
                data == null || !data.main_table_ready) continue;
            while (next_uid < data.main_trans_num) begin
                status_v = data.status_by_uid[next_uid];
                if (status_v == null || !status_v.rob_commit) break;
                check_commit(data,next_uid,status_v);
                next_uid++;
            end
        end
    end

    final begin
        $display("[DTLB_RM_COMMIT_TOTAL] page_checks=%0d af_confirmed=%0d no_proof=%0d vector_errors=%0d wb_xz=%0d",
            page_checks,af_confirmed,no_proof,vector_errors,wb_xz);
    end
endmodule
