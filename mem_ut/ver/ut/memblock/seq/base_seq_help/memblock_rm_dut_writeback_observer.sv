//=========================================================
//File name    : memblock_rm_dut_writeback_observer.sv
//Module name  : memblock_rm_dut_writeback_observer
//Discribution : RM-only passive DUT integer writeback history
//Date         : 2026-08-20
//=========================================================
`ifndef MEMBLOCK_RM_DUT_WRITEBACK_OBSERVER__SV
`define MEMBLOCK_RM_DUT_WRITEBACK_OBSERVER__SV

// 这是 DUT writeback 的值型副本，不复用 raw event，也不写入现有 monitor/status 链。
// 所有 split integer-WB lane 共用一条历史队列；source_kind/lane 保留原始来源。
typedef struct packed {
    bit                  valid;
    bit [1:0]            source_kind;
    bit [2:0]            lane;
    bit                  rob_valid;
    bit                  rob_flag_valid;
    logic                rob_flag;
    bit                  rob_value_only_without_flag;
    logic [MEMBLOCK_ROB_VALUE_W-1:0] rob_value;
    bit                  data_valid;
    logic [63:0]         data;
    bit                  exception_valid;
    logic [23:0]         exception_vec;
    bit                  trigger_valid;
    logic [3:0]          trigger;
    bit                  flush_pipe_valid;
    logic                flush_pipe;
    bit                  replay_inst_valid;
    logic                replay_inst;
    bit                  pdest_valid;
    logic [7:0]          pdest;
    bit                  rf_wen_valid;
    logic                rf_wen;
    bit                  fp_wen_valid;
    logic                fp_wen;
    bit                  is_from_load_unit_valid;
    logic                is_from_load_unit;
    bit                  debug_valid;
    logic                debug_is_mmio;
    logic                debug_is_ncio;
    logic                debug_is_perf_cnt;
    bit                  owner_valid;
    memblock_uid_t       owner_uid;
    int unsigned         owner_dynamic_epoch;
    int unsigned         owner_issue_epoch;
    // CMO 记录采样时可见的 STA owner，迟到故障的原发射归属由框架墓碑核验。
    bit                  cmo_instance_valid;
    memblock_sq_key_t    cmo_sq;
    int unsigned         cmo_replay_seq;
    int unsigned         cmo_instance_flush;
    int unsigned         sample_flush_epoch;
    longint unsigned     sample_seq;
    longint unsigned     sample_cycle;
} memblock_rm_dut_writeback_record_t;

class memblock_rm_dut_writeback_observer extends uvm_object;
    localparam bit [1:0] RM_WB_SOURCE_LDA = 2'd1;
    localparam bit [1:0] RM_WB_SOURCE_STA = 2'd2;
    localparam bit [1:0] RM_WB_SOURCE_STD = 2'd3;

    typedef memblock_rm_dut_writeback_record_t writeback_record_t;
    typedef writeback_record_t writeback_record_q_t[$];

    virtual io_mem_to_ooo_int_wb_agent_agent_interface.mon_mp vif;
    bit vif_bound;
    bit running;
    bit previous_reset_backend_done;
    writeback_record_q_t writeback_history_q;
    // 各类写回按完整ROB key索引，避免每次扫描全场历史。
    writeback_record_q_t load_history_by_rob[bit [MEMBLOCK_ROB_VALUE_W:0]];
    writeback_record_q_t sta0_history_by_rob[bit [MEMBLOCK_ROB_VALUE_W:0]];
    // 中文注释：CMO前置fault可来自STA0/1；独立ROB局部历史不改变普通MMIO的STA0合同。
    writeback_record_q_t cmo_sta_history_by_rob[bit [MEMBLOCK_ROB_VALUE_W:0]];
    // 已被RM唯一消费的CMO终态摘要，仅按物理ROB key索引；复用时由live owner优先替换。
    typedef struct packed {
        bit valid;
        writeback_record_t completion;
        memblock_sq_key_t sq;
        int unsigned sta_issue_epoch;
        int unsigned replay_seq;
        int unsigned instance_flush_epoch;
        bit [8:0] fu_op_type;
        bit late_normal_seen;
    } cmo_terminal_audit_t;
    cmo_terminal_audit_t cmo_terminal_by_rob[bit [MEMBLOCK_ROB_VALUE_W:0]];
    int unsigned cmo_late_error_count;
    // 中文注释：全部WB lane处理完才由run发布已封闭采样号，空拍同样推进；
    // clear_history清零，reset身份隔离旧运行，MMIO查询不得借全局当前sample作水位。
    longint unsigned sample_watermark;
    longint unsigned sample_reset_epoch;
    // 中文注释：普通MMIO成功比较后按完整物理ROB保存原选中记录、冻结C和reset。
    // 最多2^(ROB宽度+1)=512项；新owner成功消费时替换该key，reset全部删除。
    // ownerless_audit_open为1时无归属尾拍报错；明确新owner后关闭，但已冻结同owner重复仍报错。
    typedef struct packed {
        writeback_record_t completion;
        longint unsigned commit_sample;
        longint unsigned reset_epoch;
        bit ownerless_audit_open;
    } mmio_terminal_audit_t;
    mmio_terminal_audit_t mmio_terminal_by_rob[bit [MEMBLOCK_ROB_VALUE_W:0]];
    // 中文注释：普通MMIO额外完成的独立错误计数，仅report递增、reset清零，不继承CMO豁免。
    int unsigned mmio_late_error_count;
    longint unsigned writeback_count;
    longint unsigned unknown_valid_count;

    `uvm_object_utils(memblock_rm_dut_writeback_observer)

    function new(string name = "memblock_rm_dut_writeback_observer");
        super.new(name);
        vif_bound = 1'b0;
        running = 1'b0;
        previous_reset_backend_done = 1'b0;
        clear_history();
    endfunction:new

    function void bind_vif(
        virtual io_mem_to_ooo_int_wb_agent_agent_interface.mon_mp vif_i
    );
        if (vif_bound) begin
            return;
        end
        vif = vif_i;
        vif_bound = vif_i != null;
    endfunction:bind_vif

    function bit is_bound();
        return vif_bound && vif != null;
    endfunction:is_bound

    function void clear_history();
        writeback_history_q.delete();
        sta0_history_by_rob.delete();
        cmo_sta_history_by_rob.delete();
        load_history_by_rob.delete();
        cmo_terminal_by_rob.delete(); cmo_late_error_count=0;
        mmio_terminal_by_rob.delete(); mmio_late_error_count=0;
        sample_watermark=0;
        sample_reset_epoch=memblock_sync_pkg::get_l2tlb_current_reset_epoch();
        writeback_count = 0;
        unknown_valid_count = 0;
    endfunction:clear_history

    // Only a valid=1 lane is copied.  replay/flush records are intentionally
    // retained; the RM filters them when selecting a comparable Load record.
    function bit sample_lane(input bit [1:0] source_kind,
                             input int unsigned lane,
                             output writeback_record_t record);
        logic sampled_valid;

        record = '{default:'0};
        sampled_valid = 1'b0;
        case (source_kind)
            RM_WB_SOURCE_LDA: begin
                case (lane)
                    0: sampled_valid = vif.mon_cb.io_mem_to_ooo_writebackLda_0_valid;
                    1: sampled_valid = vif.mon_cb.io_mem_to_ooo_writebackLda_1_valid;
                    2: sampled_valid = vif.mon_cb.io_mem_to_ooo_writebackLda_2_valid;
                    default: return 1'b0;
                endcase
            end
            RM_WB_SOURCE_STA: begin
                case (lane)
                    0: sampled_valid = vif.mon_cb.io_mem_to_ooo_writebackSta_0_valid;
                    1: sampled_valid = vif.mon_cb.io_mem_to_ooo_writebackSta_1_valid;
                    default: return 1'b0;
                endcase
            end
            RM_WB_SOURCE_STD: begin
                case (lane)
                    0: sampled_valid = vif.mon_cb.io_mem_to_ooo_writebackStd_0_valid;
                    1: sampled_valid = vif.mon_cb.io_mem_to_ooo_writebackStd_1_valid;
                    default: return 1'b0;
                endcase
            end
            default: return 1'b0;
        endcase
        if (sampled_valid === 1'b0) begin
            return 1'b0;
        end
        if (sampled_valid !== 1'b1) begin
            unknown_valid_count++;
            // 中文注释：X/Z valid 仍按既有语义不构造 RM 写回记录；仅在公共硬
            // 诊断开启时上报，避免默认配置把未知值升级为测试终止条件。
            if (memblock_sync_pkg::is_hard_xz_check_en()) begin
                memblock_sync_pkg::report_hard_xz_error(
                    get_type_name(),
                    $sformatf("RM writeback valid is X/Z: source_kind=%0d lane=%0d",
                              source_kind, lane));
            end
            return 1'b0;
        end

        record.valid = 1'b1;
        record.source_kind = source_kind;
        record.lane = lane[2:0];
        record.sample_flush_epoch = memblock_sync_pkg::dispatch_flush_epoch;
        record.sample_seq = memblock_sync_pkg::peek_current_dut_global_sample();
        record.sample_cycle = $time;
        case (source_kind)
            RM_WB_SOURCE_LDA: begin
                record.rob_valid = 1'b1;
                record.rob_flag_valid = 1'b1;
                record.data_valid = 1'b1;
                record.exception_valid = 1'b1;
                record.trigger_valid = 1'b1;
                record.flush_pipe_valid = 1'b1;
                record.replay_inst_valid = 1'b1;
                record.pdest_valid = 1'b1;
                record.rf_wen_valid = 1'b1;
                record.fp_wen_valid = 1'b1;
                record.debug_valid = 1'b1;
                case (lane)
                    0: begin
                        record.rob_flag = vif.mon_cb.io_mem_to_ooo_writebackLda_0_bits_uop_robIdx_flag;
                        record.rob_value = vif.mon_cb.io_mem_to_ooo_writebackLda_0_bits_uop_robIdx_value;
                        record.data = vif.mon_cb.io_mem_to_ooo_writebackLda_0_bits_data;
                        record.trigger = vif.mon_cb.io_mem_to_ooo_writebackLda_0_bits_uop_trigger;
                        record.flush_pipe = vif.mon_cb.io_mem_to_ooo_writebackLda_0_bits_uop_flushPipe;
                        record.replay_inst = vif.mon_cb.io_mem_to_ooo_writebackLda_0_bits_uop_replayInst;
                        record.pdest = vif.mon_cb.io_mem_to_ooo_writebackLda_0_bits_uop_pdest;
                        record.rf_wen = vif.mon_cb.io_mem_to_ooo_writebackLda_0_bits_uop_rfWen;
                        record.fp_wen = vif.mon_cb.io_mem_to_ooo_writebackLda_0_bits_uop_fpWen;
                        record.is_from_load_unit_valid = 1'b1;
                        record.is_from_load_unit = vif.mon_cb.io_mem_to_ooo_writebackLda_0_bits_isFromLoadUnit;
                        record.debug_is_mmio = vif.mon_cb.io_mem_to_ooo_writebackLda_0_bits_debug_isMMIO;
                        record.debug_is_ncio = vif.mon_cb.io_mem_to_ooo_writebackLda_0_bits_debug_isNCIO;
                        record.debug_is_perf_cnt = vif.mon_cb.io_mem_to_ooo_writebackLda_0_bits_debug_isPerfCnt;
                        record.exception_vec[3] = vif.mon_cb.io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_3;
                        record.exception_vec[4] = vif.mon_cb.io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_4;
                        record.exception_vec[5] = vif.mon_cb.io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_5;
                        record.exception_vec[6] = vif.mon_cb.io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_6;
                        record.exception_vec[7] = vif.mon_cb.io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_7;
                        record.exception_vec[13] = vif.mon_cb.io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_13;
                        record.exception_vec[15] = vif.mon_cb.io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_15;
                        record.exception_vec[19] = vif.mon_cb.io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_19;
                        record.exception_vec[21] = vif.mon_cb.io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_21;
                        record.exception_vec[23] = vif.mon_cb.io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_23;
                    end
                    1: begin
                        record.rob_flag = vif.mon_cb.io_mem_to_ooo_writebackLda_1_bits_uop_robIdx_flag;
                        record.rob_value = vif.mon_cb.io_mem_to_ooo_writebackLda_1_bits_uop_robIdx_value;
                        record.data = vif.mon_cb.io_mem_to_ooo_writebackLda_1_bits_data;
                        record.trigger = vif.mon_cb.io_mem_to_ooo_writebackLda_1_bits_uop_trigger;
                        record.flush_pipe = vif.mon_cb.io_mem_to_ooo_writebackLda_1_bits_uop_flushPipe;
                        record.replay_inst = vif.mon_cb.io_mem_to_ooo_writebackLda_1_bits_uop_replayInst;
                        record.pdest = vif.mon_cb.io_mem_to_ooo_writebackLda_1_bits_uop_pdest;
                        record.rf_wen = vif.mon_cb.io_mem_to_ooo_writebackLda_1_bits_uop_rfWen;
                        record.fp_wen = vif.mon_cb.io_mem_to_ooo_writebackLda_1_bits_uop_fpWen;
                        record.debug_is_mmio = vif.mon_cb.io_mem_to_ooo_writebackLda_1_bits_debug_isMMIO;
                        record.debug_is_ncio = vif.mon_cb.io_mem_to_ooo_writebackLda_1_bits_debug_isNCIO;
                        record.debug_is_perf_cnt = vif.mon_cb.io_mem_to_ooo_writebackLda_1_bits_debug_isPerfCnt;
                        record.exception_vec[3] = vif.mon_cb.io_mem_to_ooo_writebackLda_1_bits_uop_exceptionVec_3;
                        record.exception_vec[4] = vif.mon_cb.io_mem_to_ooo_writebackLda_1_bits_uop_exceptionVec_4;
                        record.exception_vec[5] = vif.mon_cb.io_mem_to_ooo_writebackLda_1_bits_uop_exceptionVec_5;
                        record.exception_vec[13] = vif.mon_cb.io_mem_to_ooo_writebackLda_1_bits_uop_exceptionVec_13;
                        record.exception_vec[19] = vif.mon_cb.io_mem_to_ooo_writebackLda_1_bits_uop_exceptionVec_19;
                        record.exception_vec[21] = vif.mon_cb.io_mem_to_ooo_writebackLda_1_bits_uop_exceptionVec_21;
                    end
                    2: begin
                        record.rob_flag = vif.mon_cb.io_mem_to_ooo_writebackLda_2_bits_uop_robIdx_flag;
                        record.rob_value = vif.mon_cb.io_mem_to_ooo_writebackLda_2_bits_uop_robIdx_value;
                        record.data = vif.mon_cb.io_mem_to_ooo_writebackLda_2_bits_data;
                        record.trigger = vif.mon_cb.io_mem_to_ooo_writebackLda_2_bits_uop_trigger;
                        record.flush_pipe = vif.mon_cb.io_mem_to_ooo_writebackLda_2_bits_uop_flushPipe;
                        record.replay_inst = vif.mon_cb.io_mem_to_ooo_writebackLda_2_bits_uop_replayInst;
                        record.pdest = vif.mon_cb.io_mem_to_ooo_writebackLda_2_bits_uop_pdest;
                        record.rf_wen = vif.mon_cb.io_mem_to_ooo_writebackLda_2_bits_uop_rfWen;
                        record.fp_wen = vif.mon_cb.io_mem_to_ooo_writebackLda_2_bits_uop_fpWen;
                        record.debug_is_mmio = vif.mon_cb.io_mem_to_ooo_writebackLda_2_bits_debug_isMMIO;
                        record.debug_is_ncio = vif.mon_cb.io_mem_to_ooo_writebackLda_2_bits_debug_isNCIO;
                        record.debug_is_perf_cnt = vif.mon_cb.io_mem_to_ooo_writebackLda_2_bits_debug_isPerfCnt;
                        record.exception_vec[3] = vif.mon_cb.io_mem_to_ooo_writebackLda_2_bits_uop_exceptionVec_3;
                        record.exception_vec[4] = vif.mon_cb.io_mem_to_ooo_writebackLda_2_bits_uop_exceptionVec_4;
                        record.exception_vec[5] = vif.mon_cb.io_mem_to_ooo_writebackLda_2_bits_uop_exceptionVec_5;
                        record.exception_vec[13] = vif.mon_cb.io_mem_to_ooo_writebackLda_2_bits_uop_exceptionVec_13;
                        record.exception_vec[19] = vif.mon_cb.io_mem_to_ooo_writebackLda_2_bits_uop_exceptionVec_19;
                        record.exception_vec[21] = vif.mon_cb.io_mem_to_ooo_writebackLda_2_bits_uop_exceptionVec_21;
                    end
                endcase
            end
            RM_WB_SOURCE_STA: begin
                record.rob_valid = 1'b1;
                record.rob_flag_valid = 1'b1;
                record.exception_valid = 1'b1;
                record.trigger_valid = 1'b1;
                record.debug_valid = 1'b1;
                case (lane)
                    0: begin
                        record.rob_flag = vif.mon_cb.io_mem_to_ooo_writebackSta_0_bits_uop_robIdx_flag;
                        record.rob_value = vif.mon_cb.io_mem_to_ooo_writebackSta_0_bits_uop_robIdx_value;
                        record.trigger = vif.mon_cb.io_mem_to_ooo_writebackSta_0_bits_uop_trigger;
                        record.flush_pipe_valid = 1'b1;
                        record.flush_pipe = vif.mon_cb.io_mem_to_ooo_writebackSta_0_bits_uop_flushPipe;
                        record.debug_is_mmio = vif.mon_cb.io_mem_to_ooo_writebackSta_0_bits_debug_isMMIO;
                        record.debug_is_ncio = vif.mon_cb.io_mem_to_ooo_writebackSta_0_bits_debug_isNCIO;
                        record.exception_vec[0] = vif.mon_cb.io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_0;
                        record.exception_vec[1] = vif.mon_cb.io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_1;
                        record.exception_vec[2] = vif.mon_cb.io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_2;
                        record.exception_vec[3] = vif.mon_cb.io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_3;
                        record.exception_vec[4] = vif.mon_cb.io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_4;
                        record.exception_vec[5] = vif.mon_cb.io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_5;
                        record.exception_vec[6] = vif.mon_cb.io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_6;
                        record.exception_vec[7] = vif.mon_cb.io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_7;
                        record.exception_vec[8] = vif.mon_cb.io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_8;
                        record.exception_vec[9] = vif.mon_cb.io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_9;
                        record.exception_vec[10] = vif.mon_cb.io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_10;
                        record.exception_vec[11] = vif.mon_cb.io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_11;
                        record.exception_vec[12] = vif.mon_cb.io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_12;
                        record.exception_vec[13] = vif.mon_cb.io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_13;
                        record.exception_vec[14] = vif.mon_cb.io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_14;
                        record.exception_vec[15] = vif.mon_cb.io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_15;
                        record.exception_vec[16] = vif.mon_cb.io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_16;
                        record.exception_vec[17] = vif.mon_cb.io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_17;
                        record.exception_vec[18] = vif.mon_cb.io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_18;
                        record.exception_vec[19] = vif.mon_cb.io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_19;
                        record.exception_vec[20] = vif.mon_cb.io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_20;
                        record.exception_vec[21] = vif.mon_cb.io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_21;
                        record.exception_vec[22] = vif.mon_cb.io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_22;
                        record.exception_vec[23] = vif.mon_cb.io_mem_to_ooo_writebackSta_0_bits_uop_exceptionVec_23;
                    end
                    1: begin
                        record.rob_flag = vif.mon_cb.io_mem_to_ooo_writebackSta_1_bits_uop_robIdx_flag;
                        record.rob_value = vif.mon_cb.io_mem_to_ooo_writebackSta_1_bits_uop_robIdx_value;
                        record.trigger = vif.mon_cb.io_mem_to_ooo_writebackSta_1_bits_uop_trigger;
                        record.debug_is_mmio = vif.mon_cb.io_mem_to_ooo_writebackSta_1_bits_debug_isMMIO;
                        record.debug_is_ncio = vif.mon_cb.io_mem_to_ooo_writebackSta_1_bits_debug_isNCIO;
                        record.exception_vec[3] = vif.mon_cb.io_mem_to_ooo_writebackSta_1_bits_uop_exceptionVec_3;
                        record.exception_vec[6] = vif.mon_cb.io_mem_to_ooo_writebackSta_1_bits_uop_exceptionVec_6;
                        record.exception_vec[7] = vif.mon_cb.io_mem_to_ooo_writebackSta_1_bits_uop_exceptionVec_7;
                        record.exception_vec[15] = vif.mon_cb.io_mem_to_ooo_writebackSta_1_bits_uop_exceptionVec_15;
                        record.exception_vec[19] = vif.mon_cb.io_mem_to_ooo_writebackSta_1_bits_uop_exceptionVec_19;
                        record.exception_vec[23] = vif.mon_cb.io_mem_to_ooo_writebackSta_1_bits_uop_exceptionVec_23;
                    end
                endcase
            end
            RM_WB_SOURCE_STD: begin
                record.rob_valid = 1'b1;
                record.rob_value_only_without_flag = 1'b1;
                if (lane == 0) begin
                    record.rob_value = vif.mon_cb.io_mem_to_ooo_writebackStd_0_bits_uop_robIdx_value;
                end else begin
                    record.rob_value = vif.mon_cb.io_mem_to_ooo_writebackStd_1_bits_uop_robIdx_value;
                end
            end
        endcase
        return 1'b1;
    endfunction:sample_lane

    virtual function void report_cmo_audit_error(input string detail);
        cmo_late_error_count++;
        `uvm_error("RM_CMO_LATE_COMPLETION",detail)
    endfunction

    // 抽象职责：仅RM成功消费后冻结终态身份；后续写回增量检查不再依赖程序cursor重访该UID。
    function bit mark_cmo_completion_consumed(input writeback_record_t completion);
        common_data_transaction data;
        main_control_transaction main_tr;
        status_transaction status_v;
        cmo_terminal_audit_t terminal_v;
        bit [MEMBLOCK_ROB_VALUE_W:0] key;
        int unsigned instance_flush;
        data=common_data_transaction::m_inst;
        if(!completion.valid || !completion.owner_valid || completion.source_kind!=RM_WB_SOURCE_STA ||
           !(completion.lane inside {0,1}) ||
           (completion.lane!=0 && (completion.exception_vec===24'b0 || $isunknown(completion.exception_vec))) ||
           !completion.exception_valid || !completion.rob_flag_valid || data==null ||
           !data.is_valid_uid(completion.owner_uid)) return 0;
        status_v=data.get_status(completion.owner_uid); main_tr=data.get_main_transaction(completion.owner_uid);
        if(status_v==null || main_tr==null || main_tr.op_class!=MEMBLOCK_OP_CLASS_CBO ||
           status_v.dynamic_epoch!=completion.owner_dynamic_epoch ||
           status_v.get_rob_key()!=memblock_rob_key_t'{flag:completion.rob_flag,value:completion.rob_value}) return 0;
        if(!status_v.get_target_instance_flush_epoch(MEMBLOCK_ISSUE_TARGET_STA,instance_flush)) begin
            if(!status_v.active_instance_flush_epoch_valid) return 0;
            instance_flush=status_v.active_instance_flush_epoch;
        end
        key={completion.rob_flag,completion.rob_value};
        if(cmo_terminal_by_rob.exists(key) &&
           cmo_terminal_by_rob[key].completion.owner_uid==completion.owner_uid &&
           cmo_terminal_by_rob[key].completion.owner_dynamic_epoch==completion.owner_dynamic_epoch) return 0;
        terminal_v='0; terminal_v.valid=1; terminal_v.completion=completion;
        terminal_v.sq='{flag:status_v.sqIdx_flag,value:status_v.sqIdx_value}; terminal_v.sta_issue_epoch=status_v.sta_issue_epoch;
        terminal_v.replay_seq=status_v.replay_seq; terminal_v.instance_flush_epoch=instance_flush;
        terminal_v.fu_op_type=main_tr.fuOpType;
        cmo_terminal_by_rob[key]=terminal_v;
        // 注册只发生一次：补查该ROB在RM排到此UID之前已采到的尾拍，避免程序cursor较慢漏审。
        if(cmo_sta_history_by_rob.exists(key)) begin
            foreach(cmo_sta_history_by_rob[key][i])
                if(cmo_sta_history_by_rob[key][i].sample_seq>completion.sample_seq)
                    audit_cmo_sta0(cmo_sta_history_by_rob[key][i]);
            // 只释放本次已消费owner及经审计的无归属尾拍，保留同ROB其他待比较owner。
            for(int index=int'(cmo_sta_history_by_rob[key].size())-1;index>=0;index--)
                if(!cmo_sta_history_by_rob[key][index].owner_valid ||
                   (cmo_sta_history_by_rob[key][index].owner_uid==completion.owner_uid &&
                    cmo_sta_history_by_rob[key][index].owner_dynamic_epoch==completion.owner_dynamic_epoch))
                    cmo_sta_history_by_rob[key].delete(index);
            if(cmo_sta_history_by_rob[key].size()==0) cmo_sta_history_by_rob.delete(key);
        end
        return 1;
    endfunction

    // 抽象职责：只读判定fault后的STA0正常尾拍是否具有原终态完整来源；查询与增量审计共用。
    function bit cmo_fault_tail_matches(input writeback_record_t completion,
        input writeback_record_t record, input memblock_sq_key_t sq,
        input int unsigned sta_issue_epoch, input int unsigned replay_seq,
        input int unsigned expected_instance_flush, input bit [8:0] fu_op_type);
        common_data_transaction data;
        status_transaction status_v;
        main_control_transaction main_tr;
        memblock_uid_t live_uid;
        memblock_rob_key_t rob_key;
        int unsigned instance_flush;
        data=common_data_transaction::m_inst;
        rob_key='{flag:completion.rob_flag,value:completion.rob_value};
        if(completion.exception_vec===24'b0 || $isunknown(completion.exception_vec) ||
           record.source_kind!=RM_WB_SOURCE_STA || record.lane!=0 ||
           !record.exception_valid || record.exception_vec!==24'b0 ||
           record.sample_seq<=completion.sample_seq ||
           (record.owner_valid && (record.owner_uid!=completion.owner_uid ||
            record.owner_dynamic_epoch!=completion.owner_dynamic_epoch)) || data==null ||
           data.lookup_active_uid_by_rob(rob_key,live_uid) ||
           !data.is_valid_uid(completion.owner_uid)) return 0;
        status_v=data.get_status(completion.owner_uid); main_tr=data.get_main_transaction(completion.owner_uid);
        return status_v!=null && main_tr!=null && !status_v.active && status_v.terminal_done &&
            status_v.fault && status_v.sta_fault && status_v.sta_writeback &&
            status_v.dynamic_epoch==completion.owner_dynamic_epoch && status_v.get_rob_key()==rob_key &&
            status_v.sqIdx_flag==sq.flag && status_v.sqIdx_value==sq.value &&
            status_v.sta_issue_epoch==sta_issue_epoch && status_v.replay_seq==replay_seq &&
            status_v.get_target_instance_flush_epoch(MEMBLOCK_ISSUE_TARGET_STA,instance_flush) &&
            instance_flush==expected_instance_flush && main_tr.op_class==MEMBLOCK_OP_CLASS_CBO &&
            main_tr.fuOpType==fu_op_type && status_v.exception_vec!=0 &&
            record.sample_flush_epoch>=completion.sample_flush_epoch &&
            record.sample_flush_epoch==memblock_sync_pkg::dispatch_flush_epoch;
    endfunction

    // 抽象职责：对已消费CMO后的真实STA0逐事件检查。fault后的唯一normal尾拍不算第二次架构完成，
    // 但必须重用框架已有的完整终态provenance，第二fault/第二normal均报错。
    function void audit_cmo_sta0(input writeback_record_t record);
        common_data_transaction data;
        cmo_terminal_audit_t terminal_v;
        status_transaction status_v;
        memblock_uid_t live_uid;
        memblock_rob_key_t rob_key;
        bit [MEMBLOCK_ROB_VALUE_W:0] key;
        if(!record.valid || record.source_kind!=RM_WB_SOURCE_STA || !(record.lane inside {0,1}) ||
           !record.rob_flag_valid) return;
        key={record.rob_flag,record.rob_value};
        if(!cmo_terminal_by_rob.exists(key)) return;
        terminal_v=cmo_terminal_by_rob[key];
        if(record.sample_seq<=terminal_v.completion.sample_seq) return;
        data=common_data_transaction::m_inst;
        rob_key='{flag:record.rob_flag,value:record.rob_value};
        if(record.owner_valid && (record.owner_uid!=terminal_v.completion.owner_uid ||
           record.owner_dynamic_epoch!=terminal_v.completion.owner_dynamic_epoch)) begin
            cmo_terminal_by_rob.delete(key); return;
        end
        if(data!=null && data.lookup_active_uid_by_rob(rob_key,live_uid)) begin
            status_v=data.get_status(live_uid);
            if(live_uid!=terminal_v.completion.owner_uid || status_v==null ||
               status_v.dynamic_epoch!=terminal_v.completion.owner_dynamic_epoch) begin
                // 真实ROB复用已明确新owner；新动态实例优先，不误判旧终态重复。
                cmo_terminal_by_rob.delete(key); return;
            end
        end
        if(!terminal_v.late_normal_seen && cmo_fault_tail_matches(terminal_v.completion,record,
            terminal_v.sq,terminal_v.sta_issue_epoch,terminal_v.replay_seq,
            terminal_v.instance_flush_epoch,terminal_v.fu_op_type)) begin
            terminal_v.late_normal_seen=1; cmo_terminal_by_rob[key]=terminal_v; return;
        end
        report_cmo_audit_error($sformatf(
            "已消费CMO收到非法重复STA0 uid=%0d epoch=%0d rob=%0d/%0d terminal=%0d duplicate=%0d exception=0x%0h",
            terminal_v.completion.owner_uid,terminal_v.completion.owner_dynamic_epoch,
            record.rob_flag,record.rob_value,terminal_v.completion.sample_seq,record.sample_seq,record.exception_vec));
    endfunction

    // 抽象职责：比较适配层验证唯一原始STA0的必要元信息，不按payload删候选。
    // exception_vec保留四态，交RM与独立期望作!==比较；debugMMIO已知0也合法。
    function bit mmio_sta0_metadata_matches(input writeback_record_t record,
        input memblock_uid_t uid, input memblock_rob_key_t rob_key,
        input int unsigned dynamic_epoch, input longint unsigned commit_sample);
        return record.valid && record.source_kind==RM_WB_SOURCE_STA && record.lane==0 &&
            record.rob_valid && record.rob_flag_valid && !record.rob_value_only_without_flag &&
            record.rob_flag===rob_key.flag && record.rob_value===rob_key.value &&
            record.owner_valid && record.owner_uid==uid && record.owner_dynamic_epoch==dynamic_epoch &&
            record.sample_seq!=0 && record.sample_seq<=commit_sample &&
            record.exception_valid && record.trigger_valid && record.flush_pipe_valid && record.debug_valid &&
            record.flush_pipe===1'b0 && record.debug_is_ncio===1'b0 &&
            !$isunknown(record.debug_is_mmio);
    endfunction

    // 抽象职责：只对同ROB局部历史统计全部冻结同owner STA0，不依赖CMO flush代际。
    // 水位未覆盖冻结C只pending；封闭后零条/重复/晚交/坏元信息均严格失败。
    function bit read_mmio_sta0_by_rob(input memblock_rob_key_t rob_key,
        input memblock_uid_t uid, input int unsigned dynamic_epoch,
        input longint unsigned commit_sample, input longint unsigned reset_epoch,
        output writeback_record_t record, output bit pending, output string detail);
        bit [MEMBLOCK_ROB_VALUE_W:0] key;
        int unsigned match_count;
        record='0; pending=0; detail=""; match_count=0; key={rob_key.flag,rob_key.value};
        if(commit_sample==0 || reset_epoch!=memblock_sync_pkg::get_l2tlb_current_reset_epoch()) begin
            detail="MMIO Store冻结提交/reset身份无效"; return 0;
        end
        if(reset_epoch!=sample_reset_epoch || sample_watermark<commit_sample) begin
            pending=1; detail="等待MMIO Store完整WB采样水位"; return 0;
        end
        if(sta0_history_by_rob.exists(key)) begin
            foreach(sta0_history_by_rob[key][i]) begin
                if(sta0_history_by_rob[key][i].owner_valid &&
                   sta0_history_by_rob[key][i].owner_uid==uid &&
                   sta0_history_by_rob[key][i].owner_dynamic_epoch==dynamic_epoch) begin
                    record=sta0_history_by_rob[key][i]; match_count++;
                end
            end
        end
        // 不按C、响应消费号、flush或异常筛掉早期/额外记录；C后第二条同样重复。
        if(match_count!=1) begin
            detail=match_count==0 ? "MMIO Store封闭提交边界缺少同owner STA0" : "MMIO Store最终STA0重复";
            return 0;
        end
        if(!mmio_sta0_metadata_matches(record,uid,rob_key,dynamic_epoch,commit_sample)) begin
            detail="MMIO Store STA0元信息无效或晚于冻结提交"; return 0;
        end
        return 1;
    endfunction

    // 抽象职责：全部lane采样结束后发布封闭边界，供生产run及软件组合测试共用。
    function void publish_sample_watermark(input longint unsigned sample);
        sample_reset_epoch=memblock_sync_pkg::get_l2tlb_current_reset_epoch();
        sample_watermark=sample;
    endfunction

    virtual function void report_mmio_audit_error(input string detail);
        mmio_late_error_count++;
        `uvm_error("RM_MMIO_LATE_COMPLETION",detail)
    endfunction

    // 抽象职责：逐STA0审计普通MMIO额外完成。历史回放只读冻结owner；
    // 实时可读当拍active map交接无owner审计段，永不回填raw owner或issue。
    // 裸ROB无法识别新owner活跃时全部可见信息恰相同的伪装旧输出，不能声称证明原attempt。
    function void audit_mmio_sta0(input writeback_record_t record, input bit historical=0);
        bit [MEMBLOCK_ROB_VALUE_W:0] key;
        mmio_terminal_audit_t terminal_v;
        common_data_transaction data;
        memblock_uid_t live_uid;
        status_transaction live_status;
        if(!record.valid || record.source_kind!=RM_WB_SOURCE_STA || record.lane!=0 ||
           !record.rob_valid || !record.rob_flag_valid || $isunknown({record.rob_flag,record.rob_value})) return;
        key={record.rob_flag,record.rob_value};
        if(!mmio_terminal_by_rob.exists(key)) return;
        terminal_v=mmio_terminal_by_rob[key];
        if(terminal_v.reset_epoch!=memblock_sync_pkg::get_l2tlb_current_reset_epoch()) return;
        // 已冻结同owner的额外记录最先判错：不能被当前新owner或历史交接豁免。
        if(record.owner_valid && record.owner_uid==terminal_v.completion.owner_uid &&
           record.owner_dynamic_epoch==terminal_v.completion.owner_dynamic_epoch) begin
            report_mmio_audit_error($sformatf("已消费MMIO重复STA0 uid=%0d epoch=%0d rob=%0d/%0d selected=%0d extra=%0d C=%0d",
                record.owner_uid,record.owner_dynamic_epoch,record.rob_flag,record.rob_value,
                terminal_v.completion.sample_seq,record.sample_seq,terminal_v.commit_sample));
            return;
        end
        // 更早ownerless无可靠生命周期上界，不追溯补贴UID；明确列为接口可观测边界。
        if(record.sample_seq<=terminal_v.completion.sample_seq) return;
        if(record.owner_valid) terminal_v.ownerless_audit_open=0;
        else if(!historical) begin
            data=common_data_transaction::m_inst;
            if(data!=null && data.lookup_active_uid_by_rob(
                '{flag:record.rob_flag,value:record.rob_value},live_uid)) begin
                live_status=data.get_status(live_uid);
                if(live_status!=null && (live_uid!=terminal_v.completion.owner_uid ||
                   live_status.dynamic_epoch!=terminal_v.completion.owner_dynamic_epoch))
                    terminal_v.ownerless_audit_open=0;
            end
        end
        mmio_terminal_by_rob[key]=terminal_v;
        if(!record.owner_valid && terminal_v.ownerless_audit_open)
            report_mmio_audit_error($sformatf("已消费MMIO后无owner STA0来源未证明 rob=%0d/%0d sample=%0d C=%0d",
                record.rob_flag,record.rob_value,record.sample_seq,terminal_v.commit_sample));
    endfunction

    // 抽象职责：成功比较后登记原选择记录与冻结提交身份，并按sample顺序补查同ROB历史。
    // 原记录仅跳过一次；新owner交接不能掩盖历史中已冻结同owner的任何额外完成。
    function bit mark_mmio_completion_consumed(input writeback_record_t completion,
        input longint unsigned commit_sample, input longint unsigned reset_epoch);
        bit [MEMBLOCK_ROB_VALUE_W:0] key;
        mmio_terminal_audit_t terminal_v;
        writeback_record_q_t history;
        bit completion_seen;
        if(reset_epoch!=memblock_sync_pkg::get_l2tlb_current_reset_epoch() ||
           reset_epoch!=sample_reset_epoch || sample_watermark<commit_sample ||
           !mmio_sta0_metadata_matches(completion,completion.owner_uid,
               '{flag:completion.rob_flag,value:completion.rob_value},completion.owner_dynamic_epoch,commit_sample)) return 0;
        key={completion.rob_flag,completion.rob_value};
        if(mmio_terminal_by_rob.exists(key) &&
           mmio_terminal_by_rob[key].completion.owner_uid==completion.owner_uid &&
           mmio_terminal_by_rob[key].completion.owner_dynamic_epoch==completion.owner_dynamic_epoch) return 0;
        // 登记必须以同ROB历史中全字段四态相等的原记录为证据；缺失不得创建或替换摘要。
        if(!sta0_history_by_rob.exists(key)) return 0;
        history=sta0_history_by_rob[key];
        completion_seen=0;
        foreach(history[i]) begin
            if(history[i]===completion) begin completion_seen=1; break; end
        end
        if(!completion_seen) return 0;
        terminal_v='0; terminal_v.completion=completion; terminal_v.commit_sample=commit_sample;
        terminal_v.reset_epoch=reset_epoch; terminal_v.ownerless_audit_open=1;
        mmio_terminal_by_rob[key]=terminal_v;
        completion_seen=0;
        history.sort() with (item.sample_seq);
        foreach(history[i]) begin
            if(!completion_seen && history[i]===completion) completion_seen=1;
            else audit_mmio_sta0(history[i],1);
        end
        return 1;
    endfunction

    function void sample_and_enqueue(input bit [1:0] source_kind,
                                     input int unsigned lane);
        writeback_record_t record;
        common_data_transaction owner_data;
        main_control_transaction owner_main;
        memblock_rob_map_key_t owner_key;
        memblock_uid_t owner_uid;
        if (sample_lane(source_kind, lane, record)) begin
            // 仅冻结采样当拍可见owner；裸ROB本身不能证明隐藏原attempt，查询不事后重标。
            owner_data=common_data_transaction::m_inst;
            owner_key={record.rob_flag,record.rob_value};
            if(record.rob_valid && record.rob_flag_valid && owner_data!=null &&
               owner_data.uid_by_active_rob.exists(owner_key)) begin
                owner_uid=owner_data.uid_by_active_rob[owner_key];
                if(owner_data.is_valid_uid(owner_uid) && owner_data.status_by_uid[owner_uid]!=null) begin
                    record.owner_valid=1; record.owner_uid=owner_uid;
                    record.owner_dynamic_epoch=owner_data.status_by_uid[owner_uid].dynamic_epoch;
                    if (source_kind == RM_WB_SOURCE_LDA)
                        record.owner_issue_epoch=owner_data.status_by_uid[owner_uid].load_issue_epoch;
                end
            end
            if (source_kind == RM_WB_SOURCE_STA && record.owner_valid) begin
                owner_main=owner_data.get_main_transaction(record.owner_uid);
                if (owner_main!=null && owner_main.op_class==MEMBLOCK_OP_CLASS_CBO) begin
                    status_transaction owner;
                    owner=owner_data.status_by_uid[record.owner_uid];
                    record.owner_issue_epoch=owner.sta_issue_epoch;
                    record.cmo_replay_seq=owner.replay_seq;
                    record.cmo_sq='{flag:owner.sqIdx_flag,value:owner.sqIdx_value};
                    record.cmo_instance_valid=owner.get_target_instance_flush_epoch(
                        MEMBLOCK_ISSUE_TARGET_STA,record.cmo_instance_flush);
                    if (!record.cmo_instance_valid && owner.active_instance_flush_epoch_valid) begin
                        record.cmo_instance_valid=1;
                        record.cmo_instance_flush=owner.active_instance_flush_epoch;
                    end
                end
            end
            audit_cmo_sta0(record);
            audit_mmio_sta0(record);
            writeback_history_q.push_back(record);
            if (record.source_kind == RM_WB_SOURCE_LDA && record.rob_valid && record.rob_flag_valid)
                load_history_by_rob[{record.rob_flag,record.rob_value}].push_back(record);
            if (record.source_kind == RM_WB_SOURCE_STA && record.rob_valid && record.rob_flag_valid) begin
                if(record.lane==0) sta0_history_by_rob[{record.rob_flag, record.rob_value}].push_back(record);
                // 新owner不能删掉RM尚未消费的旧owner证据；查询仍只遍历一个物理ROB的局部历史。
                // 已消费记录由终态摘要承担后续审计，登记后从局部队列释放。
                if(record.owner_valid && owner_main!=null && owner_main.op_class==MEMBLOCK_OP_CLASS_CBO) begin
                    bit [MEMBLOCK_ROB_VALUE_W:0] cmo_key;
                    cmo_key={record.rob_flag,record.rob_value};
                    if(cmo_sta_history_by_rob.exists(cmo_key))
                        for(int index=int'(cmo_sta_history_by_rob[cmo_key].size())-1;index>=0;index--)
                            if(cmo_sta_history_by_rob[cmo_key][index].owner_valid &&
                               cmo_sta_history_by_rob[cmo_key][index].owner_uid==record.owner_uid &&
                               cmo_sta_history_by_rob[cmo_key][index].owner_dynamic_epoch!=record.owner_dynamic_epoch)
                                cmo_sta_history_by_rob[cmo_key].delete(index);
                    cmo_sta_history_by_rob[cmo_key].push_back(record);
                end else if(!record.owner_valid && cmo_sta_history_by_rob.exists({record.rob_flag,record.rob_value}))
                    cmo_sta_history_by_rob[{record.rob_flag,record.rob_value}].push_back(record);
            end
            writeback_count++;
        end
    endfunction:sample_and_enqueue

    task run();
        longint unsigned edge_sample;
        if (!is_bound()) begin
            `uvm_error("RM_DUT_WB_PROBE", "integer-WB monitor VIF is not bound")
            return;
        end
        if (running) begin
            return;
        end
        running = 1'b1;
        forever begin
            @(vif.mon_cb);
            if (!memblock_sync_pkg::reset_backend_done ||
                memblock_sync_pkg::l2tlb_reset_active()) begin
                if (previous_reset_backend_done) begin
                    clear_history();
                end
                previous_reset_backend_done = 1'b0;
                continue;
            end
            memblock_sync_pkg::wait_for_l2tlb_sample_anchor($time,edge_sample);
            previous_reset_backend_done = 1'b1;
            sample_and_enqueue(RM_WB_SOURCE_LDA, 0);
            sample_and_enqueue(RM_WB_SOURCE_LDA, 1);
            sample_and_enqueue(RM_WB_SOURCE_LDA, 2);
            sample_and_enqueue(RM_WB_SOURCE_STA, 0);
            sample_and_enqueue(RM_WB_SOURCE_STA, 1);
            sample_and_enqueue(RM_WB_SOURCE_STD, 0);
            sample_and_enqueue(RM_WB_SOURCE_STD, 1);
            publish_sample_watermark(edge_sample);
        end
    endtask:run

    // RM comparison performs the only selection: latest non-replay/non-flush
    // LDA record with the requested ROB key. Payload X values are retained so
    // the RM reports a value mismatch rather than a missing writeback.
    // 抽象职责：选择CMO原始最终STA；两lane共同查重，只有独立前置fault才可用STA1。
    // 先对同一动态实例的两路写回查重，再核对发射身份与全局代区间。
    function bit read_cmo_sta_by_rob(input memblock_rob_key_t rob_key,
        input int unsigned flush_epoch,input memblock_uid_t uid,input int unsigned dynamic_epoch,
        output writeback_record_t record,output bit duplicate);
        bit [MEMBLOCK_ROB_VALUE_W:0] key;
        int unsigned match_count,tail_count;
        writeback_record_t candidate;
        common_data_transaction data;
        status_transaction status_v;
        main_control_transaction main_tr;
        record='0; duplicate=0; match_count=0; tail_count=0; key={rob_key.flag,rob_key.value};
        if(sample_reset_epoch!=memblock_sync_pkg::get_l2tlb_current_reset_epoch() ||
           sample_watermark<memblock_sync_pkg::peek_current_dut_global_sample()) return 0;
        if(!cmo_sta_history_by_rob.exists(key)) return 0;
        data=common_data_transaction::m_inst;
        if(data==null || !data.is_valid_uid(uid)) return 0;
        status_v=data.get_status(uid); main_tr=data.get_main_transaction(uid);
        if(status_v==null || main_tr==null) return 0;
        foreach(cmo_sta_history_by_rob[key][i]) begin
            candidate=cmo_sta_history_by_rob[key][i];
            if(candidate.owner_valid && (candidate.owner_uid!=uid ||
               candidate.owner_dynamic_epoch!=dynamic_epoch)) continue;
            // 一旦选到fault，后续记录只可作为有完整来源的唯一normal尾拍；不按期望异常删候选。
            if(match_count==1 && cmo_fault_tail_matches(record,candidate,
                '{flag:status_v.sqIdx_flag,value:status_v.sqIdx_value},status_v.sta_issue_epoch,
                status_v.replay_seq,flush_epoch,main_tr.fuOpType)) begin
                tail_count++; if(tail_count>1) duplicate=1; continue;
            end
            if(!candidate.owner_valid) continue; // 无归属且不合法的尾拍在终态登记时由原审计报错。
            if(match_count==0) record=candidate;
            // 已选到最终记录后，其他同owner写回不能凭不同全局标签逃过重复检查。
            match_count++;
        end
        duplicate |= match_count>1;
        if(duplicate || match_count!=1) return 0;
        // 年轻 redirect 可推进全局代。存活的老 CMO 仍须匹配当拍冻结的发射身份。
        if(!record.cmo_instance_valid || record.cmo_instance_flush!=flush_epoch ||
           record.sample_flush_epoch<flush_epoch ||
           record.sample_flush_epoch>memblock_sync_pkg::dispatch_flush_epoch ||
           record.owner_issue_epoch!=status_v.sta_issue_epoch ||
           record.cmo_replay_seq!=status_v.replay_seq ||
           record.cmo_sq!=memblock_sq_key_t'{flag:status_v.sqIdx_flag,value:status_v.sqIdx_value})
            return 0;
        // 错lane仍作为actual交核心报错，不从候选集合删掉以掩盖重复。
        // 独立preaccess资格由调用者及核心校验，查询不按期望异常修改actual。
        return 1;
    endfunction

    // 抽象职责：按ROB局部历史返回当前执行实例的最终Load写回，隔离旧代和重发。
    function bit read_load_instance(input memblock_uid_t uid, input memblock_rob_key_t rob_key,
        input int unsigned dynamic_epoch, input int unsigned issue_epoch,
        input bit flush_epoch_valid, input int unsigned flush_epoch,
        input longint unsigned minimum_sample, output writeback_record_t record);
        bit [MEMBLOCK_ROB_VALUE_W:0] key;
        record = '0;
        key = {rob_key.flag,rob_key.value};
        if (!load_history_by_rob.exists(key)) return 0;
        for (int index=int'(load_history_by_rob[key].size())-1;index>=0;index--) begin
            writeback_record_t candidate;
            candidate=load_history_by_rob[key][index];
            if (candidate.owner_valid && candidate.owner_uid==uid &&
                candidate.owner_dynamic_epoch==dynamic_epoch && candidate.owner_issue_epoch==issue_epoch &&
                (!flush_epoch_valid || candidate.sample_flush_epoch>=flush_epoch) &&
                candidate.sample_seq>=minimum_sample && candidate.replay_inst_valid &&
                candidate.replay_inst===1'b0 && candidate.flush_pipe_valid && candidate.flush_pipe===1'b0) begin
                record=candidate;
                return 1;
            end
        end
        return 0;
    endfunction:read_load_instance

    // 抽象职责：保留非标量旧consumer的查询合同，扫描仅限同ROB局部历史。
    function bit read_latest_load_by_rob(input memblock_rob_key_t rob_key,
        output writeback_record_t record);
        bit [MEMBLOCK_ROB_VALUE_W:0] key;
        record='0;key={rob_key.flag,rob_key.value};
        if (!load_history_by_rob.exists(key)) return 0;
        for (int index=int'(load_history_by_rob[key].size())-1;index>=0;index--) begin
            if (load_history_by_rob[key][index].replay_inst_valid &&
                load_history_by_rob[key][index].replay_inst===1'b0 &&
                load_history_by_rob[key][index].flush_pipe_valid &&
                load_history_by_rob[key][index].flush_pipe===1'b0) begin
                record=load_history_by_rob[key][index]; return 1;
            end
        end
        return 0;
    endfunction:read_latest_load_by_rob

    function bit read_atomic_loads_by_rob(
        input memblock_rob_key_t rob_key,
        input longint unsigned minimum_sample_seq,
        input int unsigned minimum_flush_epoch,
        output writeback_record_q_t records
    );
        writeback_record_t swap_record;
        records.delete();
        foreach (writeback_history_q[index]) begin
            if (writeback_history_q[index].valid &&
                writeback_history_q[index].source_kind == RM_WB_SOURCE_LDA &&
                writeback_history_q[index].lane == 0 &&
                writeback_history_q[index].rob_valid &&
                writeback_history_q[index].rob_flag_valid &&
                writeback_history_q[index].rob_flag === rob_key.flag &&
                writeback_history_q[index].rob_value === rob_key.value &&
                writeback_history_q[index].sample_seq >= minimum_sample_seq &&
                writeback_history_q[index].sample_flush_epoch == minimum_flush_epoch &&
                writeback_history_q[index].replay_inst_valid &&
                writeback_history_q[index].replay_inst === 1'b0 &&
                writeback_history_q[index].flush_pipe_valid &&
                writeback_history_q[index].flush_pipe === 1'b0) begin
                records.push_back(writeback_history_q[index]);
            end
        end
        for (int unsigned left = 0; left < records.size(); left++) begin
            for (int unsigned right = left + 1; right < records.size(); right++) begin
                if (records[right].sample_seq < records[left].sample_seq) begin
                    swap_record = records[left];
                    records[left] = records[right];
                    records[right] = swap_record;
                end
            end
        end
        return records.size() != 0;
    endfunction:read_atomic_loads_by_rob

endclass:memblock_rm_dut_writeback_observer

`endif // MEMBLOCK_RM_DUT_WRITEBACK_OBSERVER__SV
