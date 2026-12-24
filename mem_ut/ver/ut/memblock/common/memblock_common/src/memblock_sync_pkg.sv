//=========================================================
//File name    : memblock_sync_pkg.sv
//Author       : OpenAI_Codex
//Module name  : memblock_sync_pkg
//Discribution : shared sync state for memblock tb/uvm
//Date         : 2026-04-14
//=========================================================
`ifndef MEMBLOCK_SYNC_PKG__SV
`define MEMBLOCK_SYNC_PKG__SV

`include "memblock_compile_params.svh"

package memblock_sync_pkg;

    import uvm_pkg::*;

    // 中文注释：后端周期发布只保留一个在途单元；主/尾投影先共同准备，
    // 唯一 dispatch service 最终确认未来边沿。两个 agent 仍各自写原端口。
    typedef struct packed {
        logic pending_flag;
        logic [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] pending_value;
        // 当前帧生效后的 ROB 头，由提交模型在入队前冻结。取消帧无驱动，尾拍保持。
        logic pending_next_flag;
        logic [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] pending_next_value;
        logic pending_st, pending_mmio, store_exception;
        logic [3:0] scommit;
        logic redirect_valid, redirect_level, redirect_vls, redirect_flag;
        logic [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] redirect_value;
    } backend_cycle_projection_t;

    typedef struct packed {
        longint unsigned frame_id, tail_id, reset_epoch;
        bit has_tail;
        backend_cycle_projection_t head, tail;
    } backend_cycle_transport_t;

    typedef struct packed {
        bit valid, committed, canceled;
        bit [1:0] ready, driven, tail_driven, finished;
        longint unsigned edge_sample;
    } backend_cycle_release_t;

    typedef struct packed {
        longint unsigned reset_epoch, sample_seq;
        backend_cycle_projection_t value;
    } backend_cycle_input_t;

    typedef struct packed {
        longint unsigned reset_epoch, sample_seq;
        logic [63:0] vaddr, gpaddr;
        logic is_for_vs_non_leaf;
    } backend_fault_address_raw_t;

    backend_cycle_release_t backend_release_by_id[longint unsigned];
    backend_cycle_input_t backend_lsq_input_by_sample[longint unsigned];
    backend_cycle_input_t backend_redirect_input_by_sample[longint unsigned];
    backend_fault_address_raw_t backend_address_by_sample[longint unsigned];
    longint unsigned backend_lsq_watermark, backend_redirect_watermark, backend_address_watermark;
    // 中文注释：只保护尚未消费的最早目标；固定容量耗尽时报错，禁止静默覆盖。
    longint unsigned backend_input_required_sample, backend_address_required_sample;
    longint unsigned backend_lsq_sample_time, backend_redirect_sample_time;
    bit backend_cycle_mode;
    bit backend_lsq_worker_online, backend_redirect_worker_online;
    bit backend_flushsb_requested, backend_flushsb_driven;

    // 抽象职责：清除测试轮次/复位前的运输身份与连续原始样本；不改变业务表。
    function void reset_backend_cycle_transport(input bit disable_mode = 1);
        backend_release_by_id.delete();
        backend_lsq_input_by_sample.delete();
        backend_redirect_input_by_sample.delete();
        backend_address_by_sample.delete();
        backend_input_required_sample = 0;
        backend_address_required_sample = 0;
        backend_lsq_sample_time = 0;
        backend_redirect_sample_time = 0;
        backend_lsq_watermark = 0;
        backend_redirect_watermark = 0;
        backend_address_watermark = 0;
        if (disable_mode) backend_cycle_mode = 0;
        backend_lsq_worker_online = 0;
        backend_redirect_worker_online = 0;
        backend_flushsb_requested = 0;
        backend_flushsb_driven = 0;
    endfunction

    function void prepare_backend_transport(input longint unsigned id);
        backend_release_by_id[id] = '{default:'0};
        backend_release_by_id[id].valid = 1;
    endfunction

    function backend_cycle_release_t get_backend_release(input longint unsigned id);
        if (!backend_release_by_id.exists(id)) return '{default:'0};
        return backend_release_by_id[id];
    endfunction

    function void acknowledge_backend_ready(input longint unsigned id, input int side);
        if (backend_release_by_id.exists(id)) backend_release_by_id[id].ready[side] = 1;
    endfunction

    function void acknowledge_backend_drive(input longint unsigned id, input int side,
                                             input bit tail, input longint unsigned edge_sample);
        if (!backend_release_by_id.exists(id) || !backend_release_by_id[id].committed ||
            edge_sample != backend_release_by_id[id].edge_sample + (tail ? 1 : 0)) begin
            `uvm_fatal("BACKEND_FRAME", "driver missed committed backend edge or identity")
        end
        if (tail) backend_release_by_id[id].tail_driven[side] = 1;
        else backend_release_by_id[id].driven[side] = 1;
    endfunction

    // 抽象职责：两路输入和ctrl地址的独立完成水位及64拍历史。消费者精确按
    // sample查找；历史溢出时禁止覆盖在途帧可能依赖的数据。
    function void publish_backend_input(input int side, input backend_cycle_input_t raw);
        longint unsigned oldest;
        if (side == 0) begin
            backend_lsq_input_by_sample[raw.sample_seq] = raw;
            backend_lsq_watermark = raw.sample_seq;
            if (raw.sample_seq > 64) begin
                oldest = raw.sample_seq - 64;
                if (backend_input_required_sample != 0 && oldest >= backend_input_required_sample)
                    `uvm_fatal("BACKEND_HISTORY", "unconsumed LSQ input exceeded bounded transport history")
                backend_lsq_input_by_sample.delete(oldest);
            end
        end else begin
            backend_redirect_input_by_sample[raw.sample_seq] = raw;
            backend_redirect_watermark = raw.sample_seq;
            if (raw.sample_seq > 64) begin
                oldest = raw.sample_seq - 64;
                if (backend_input_required_sample != 0 && oldest >= backend_input_required_sample)
                    `uvm_fatal("BACKEND_HISTORY", "unconsumed redirect input exceeded bounded transport history")
                backend_redirect_input_by_sample.delete(oldest);
            end
        end
    endfunction

    function void publish_backend_fault_address(input backend_fault_address_raw_t raw);
        backend_address_by_sample[raw.sample_seq] = raw;
        backend_address_watermark = raw.sample_seq;
        if (raw.sample_seq > 64) begin
            if (backend_address_required_sample != 0 && raw.sample_seq - 64 >= backend_address_required_sample)
                `uvm_fatal("BACKEND_HISTORY", "unconsumed fault address exceeded bounded transport history")
            backend_address_by_sample.delete(raw.sample_seq - 64);
        end
    endfunction

    // 抽象职责：保存每个真实DUT采样的错误控制输入；RM按消费时间读取，
    // 不从最终异常反推门控。CSR monitor是唯一发布者，复位清除当前代记录。
    typedef struct packed {
        bit valid;
        bit enable;
        int unsigned reset_epoch;
        longint unsigned sample_seq;
    } memblock_cache_error_control_t;
    memblock_cache_error_control_t cache_error_control_by_sample[longint unsigned];

    function void reset_cache_error_control();
        cache_error_control_by_sample.delete();
    endfunction

    function void publish_cache_error_control(input longint unsigned sample_seq,
                                              input int unsigned reset_epoch,
                                              input logic enable);
        memblock_cache_error_control_t record;
        if (sample_seq == 0 || $isunknown(enable)) begin
            `uvm_error("RM_CACHE_ERROR_CONTROL", "cache_error_enable缺少有效采样身份或含X/Z")
            return;
        end
        record = '{valid:1'b1, enable:enable, reset_epoch:reset_epoch,
                   sample_seq:sample_seq};
        if (cache_error_control_by_sample.exists(sample_seq) &&
            cache_error_control_by_sample[sample_seq] !== record) begin
            `uvm_error("RM_CACHE_ERROR_CONTROL", "同一sample错误控制输入被重复改写")
            return;
        end
        cache_error_control_by_sample[sample_seq] = record;
    endfunction

    function bit read_cache_error_control(input longint unsigned sample_seq,
                                          output memblock_cache_error_control_t record);
        record = '0;
        if (!cache_error_control_by_sample.exists(sample_seq)) return 0;
        record = cache_error_control_by_sample[sample_seq];
        return record.valid;
    endfunction

    // 中文注释：跨 agent/sequence 的硬 X/Z 诊断运行时镜像。
    // 设置：seq_csr_common 在 testcase build 期冻结 plus 后写入；读取：先于 seq_pkg 编译的
    // agent 通过本包查询。为 0 时不执行非通用 xz_sw 的诊断，为 1 时统一只报告 UVM_ERROR。
    bit hard_xz_check_en = 1'b0;

    function void set_hard_xz_check_en(input bit enable);
        hard_xz_check_en = enable;
    endfunction:set_hard_xz_check_en

    function bit is_hard_xz_check_en();
        return hard_xz_check_en;
    endfunction:is_hard_xz_check_en

    function void report_hard_xz_error(input string report_id, input string message);
        if (hard_xz_check_en) begin
            `uvm_error(report_id, message)
        end
    endfunction:report_hard_xz_error

    // 中文注释：控制屏障的静态拓扑模式。plus 解析后仅允许初始化一次；
    // sequence/worker/service 只读此快照，不能通过 testcase 或 VSEQ 推断/改写模式。
    typedef enum int unsigned {
        MEMBLOCK_CONTROL_TOPOLOGY_DISABLED             = 0,
        MEMBLOCK_CONTROL_TOPOLOGY_AUTO_MAIN_TABLE      = 1,
        MEMBLOCK_CONTROL_TOPOLOGY_MANUAL_MAIN_TABLE    = 2,
        MEMBLOCK_CONTROL_TOPOLOGY_MANUAL_CONTROL_TABLE = 3
    } memblock_control_worker_topology_mode_e;

    bit control_worker_topology_initialized = 1'b0;
    memblock_control_worker_topology_mode_e control_worker_topology_mode =
        MEMBLOCK_CONTROL_TOPOLOGY_DISABLED;
    bit control_worker_topology_active = 1'b0;
    string control_worker_topology_initializer = "";
    // 中文注释：该生命周期标志只由专项 CSR VSEQ 持有；agent 只能读取它来选择
    // 受限 level-hold 路径，任何普通 testcase 均保持 0 并沿用原 driver idle 行为。
    bit csr_special_sequence_active = 1'b0;

    // PBMT response-fault directed scenario state.  This package-level state
    // is intentionally value-only so the CSR monitor, issue scheduler and
    // responder can share readiness facts without owning sequence objects.
    typedef enum int unsigned {
        PBMT_RF_RESET = 0,
        PBMT_RF_ANCHOR_PUBLISHED,
        PBMT_RF_B_RUNTIME_READY,
        PBMT_RF_B_ACCEPTED,
        PBMT_RF_B_COMPLETED,
        PBMT_RF_B_TERMINAL,
        PBMT_RF_C_ENABLE_MONITORED,
        PBMT_RF_C_C2_READY_ACK,
        PBMT_RF_C_ACCEPTED,
        PBMT_RF_C_COMPLETED,
        PBMT_RF_C_TERMINAL,
        PBMT_RF_AUDIT_READY,
        PBMT_RF_AUDIT_PASSED
    } memblock_pbmt_rf_phase_e;

    localparam bit [11:0] PBMT_RF_PMPADDR0_CSR_ADDR = 12'h3b0;
    localparam bit [11:0] PBMT_RF_PMPCFG0_CSR_ADDR  = 12'h3a0;
    localparam bit [63:0] PBMT_RF_PMPADDR0_TOR_TOP  = 64'h0000_3fff_ffff_ffff;
    localparam bit [63:0] PBMT_RF_PMPCFG0_TOR_RWX   = 64'h0000_0000_0000_000f;

    bit pbmt_rf_scenario_active = 1'b0;
    string pbmt_rf_scenario_owner = "";
    uvm_object pbmt_rf_scenario_owner_handle = null;
    uvm_object pbmt_rf_main_owner_handle = null;
    uvm_object pbmt_rf_responder_owner_handle = null;
    uvm_object pbmt_rf_csr_owner_handle = null;
    uvm_object pbmt_rf_pmp_observer_owner_handle = null;
    memblock_pbmt_rf_phase_e pbmt_rf_phase = PBMT_RF_RESET;
    string pbmt_rf_phase_owner = "";
    longint unsigned pbmt_rf_pmpaddr0_observed_sample = 0;
    longint unsigned pbmt_rf_pmpcfg0_observed_sample = 0;
    longint unsigned pbmt_rf_b_ready_sample = 0;
    longint unsigned pbmt_rf_c_ready_sample = 0;

    typedef struct {
        bit active;
        bit csr_hold;
        memblock_pbmt_rf_phase_e phase;
        string scenario_owner;
        string main_owner;
        string responder_owner;
        string csr_owner;
        string pmp_observer_owner;
        string phase_owner;
        longint unsigned pmpaddr0_sample;
        longint unsigned pmpcfg0_sample;
        longint unsigned b_ready_sample;
        longint unsigned c_ready_sample;
    } memblock_pbmt_rf_shared_snapshot_t;

    function bit reset_pbmt_rf_shared_state(input uvm_object owner);
        if (owner == null || pbmt_rf_scenario_active || csr_special_sequence_active) begin
            `uvm_fatal("PBMT_RF_PHASE",
                       $sformatf("cannot reset active scenario phase=%0d owner=%s csr_hold=%0d",
                                 pbmt_rf_phase, pbmt_rf_scenario_owner,
                                 csr_special_sequence_active))
            return 1'b0;
        end
        pbmt_rf_phase = PBMT_RF_RESET;
        pbmt_rf_scenario_owner = "";
        pbmt_rf_scenario_owner_handle = null;
        pbmt_rf_main_owner_handle = null;
        pbmt_rf_responder_owner_handle = null;
        pbmt_rf_csr_owner_handle = null;
        pbmt_rf_pmp_observer_owner_handle = null;
        pbmt_rf_phase_owner = owner.get_full_name();
        pbmt_rf_pmpaddr0_observed_sample = 0;
        pbmt_rf_pmpcfg0_observed_sample = 0;
        pbmt_rf_b_ready_sample = 0;
        pbmt_rf_c_ready_sample = 0;
        return 1'b1;
    endfunction:reset_pbmt_rf_shared_state

    function bit activate_pbmt_rf_scenario(
        input uvm_object owner,
        input uvm_object main_owner,
        input uvm_object responder_owner,
        input uvm_object csr_owner);
        if (owner == null || main_owner == null || responder_owner == null ||
            csr_owner == null || owner == main_owner || owner == responder_owner ||
            owner == csr_owner || main_owner == responder_owner ||
            main_owner == csr_owner || responder_owner == csr_owner ||
            pbmt_rf_scenario_active ||
            pbmt_rf_phase != PBMT_RF_RESET || csr_special_sequence_active) begin
            `uvm_fatal("PBMT_RF_PHASE",
                       $sformatf("invalid activation active=%0d phase=%0d csr_hold=%0d owner=%s",
                                 pbmt_rf_scenario_active, pbmt_rf_phase,
                                 csr_special_sequence_active,
                                 owner == null ? "<null>" : owner.get_full_name()))
            return 1'b0;
        end
        pbmt_rf_scenario_active = 1'b1;
        pbmt_rf_scenario_owner_handle = owner;
        pbmt_rf_main_owner_handle = main_owner;
        pbmt_rf_responder_owner_handle = responder_owner;
        pbmt_rf_csr_owner_handle = csr_owner;
        pbmt_rf_scenario_owner = owner.get_full_name();
        pbmt_rf_phase_owner = owner.get_full_name();
        csr_special_sequence_active = 1'b1;
        return 1'b1;
    endfunction:activate_pbmt_rf_scenario

    // A caught fatal/failed final checker must not leave the CSR driver in the
    // dedicated hold path.  This releases only driver ownership; it deliberately
    // preserves PBMT phase/audit state for failure diagnosis.
    function bit release_pbmt_rf_csr_level_hold(input uvm_object owner);
        if (!pbmt_rf_scenario_active || !csr_special_sequence_active ||
            owner == null || owner != pbmt_rf_scenario_owner_handle) begin
            `uvm_fatal("PBMT_RF_PHASE",
                       $sformatf("invalid CSR hold release active=%0d hold=%0d owner=%s expected=%s",
                                 pbmt_rf_scenario_active,
                                 csr_special_sequence_active,
                                 owner == null ? "<null>" : owner.get_full_name(),
                                 pbmt_rf_scenario_owner))
            return 1'b0;
        end
        csr_special_sequence_active = 1'b0;
        return 1'b1;
    endfunction:release_pbmt_rf_csr_level_hold

    function bit is_pbmt_rf_scenario_active();
        return pbmt_rf_scenario_active;
    endfunction:is_pbmt_rf_scenario_active

    function memblock_pbmt_rf_phase_e get_pbmt_rf_phase();
        return pbmt_rf_phase;
    endfunction:get_pbmt_rf_phase

    function void get_pbmt_rf_shared_snapshot(
        output memblock_pbmt_rf_shared_snapshot_t snapshot);
        snapshot.active = pbmt_rf_scenario_active;
        snapshot.csr_hold = csr_special_sequence_active;
        snapshot.phase = pbmt_rf_phase;
        snapshot.scenario_owner = pbmt_rf_scenario_owner;
        snapshot.main_owner = pbmt_rf_main_owner_handle == null ? "" :
                              pbmt_rf_main_owner_handle.get_full_name();
        snapshot.responder_owner = pbmt_rf_responder_owner_handle == null ? "" :
                                   pbmt_rf_responder_owner_handle.get_full_name();
        snapshot.csr_owner = pbmt_rf_csr_owner_handle == null ? "" :
                             pbmt_rf_csr_owner_handle.get_full_name();
        snapshot.pmp_observer_owner = pbmt_rf_pmp_observer_owner_handle == null ? "" :
                                      pbmt_rf_pmp_observer_owner_handle.get_full_name();
        snapshot.phase_owner = pbmt_rf_phase_owner;
        snapshot.pmpaddr0_sample = pbmt_rf_pmpaddr0_observed_sample;
        snapshot.pmpcfg0_sample = pbmt_rf_pmpcfg0_observed_sample;
        snapshot.b_ready_sample = pbmt_rf_b_ready_sample;
        snapshot.c_ready_sample = pbmt_rf_c_ready_sample;
    endfunction:get_pbmt_rf_shared_snapshot

    function uvm_object get_pbmt_rf_expected_owner(
        input memblock_pbmt_rf_phase_e next_phase);
        case (next_phase)
            PBMT_RF_ANCHOR_PUBLISHED,
            PBMT_RF_C_TERMINAL: return pbmt_rf_main_owner_handle;
            PBMT_RF_B_RUNTIME_READY,
            PBMT_RF_B_ACCEPTED,
            PBMT_RF_B_COMPLETED,
            PBMT_RF_C_C2_READY_ACK,
            PBMT_RF_C_ACCEPTED,
            PBMT_RF_C_COMPLETED: return pbmt_rf_responder_owner_handle;
            PBMT_RF_B_TERMINAL,
            PBMT_RF_C_ENABLE_MONITORED: return pbmt_rf_csr_owner_handle;
            PBMT_RF_AUDIT_READY,
            PBMT_RF_AUDIT_PASSED: return pbmt_rf_scenario_owner_handle;
            default: return null;
        endcase
    endfunction:get_pbmt_rf_expected_owner

    function bit can_publish_pbmt_rf_phase(
        input memblock_pbmt_rf_phase_e expected_previous,
        input memblock_pbmt_rf_phase_e next_phase,
        input uvm_object owner);
        uvm_object expected_owner;

        expected_owner = get_pbmt_rf_expected_owner(next_phase);
        return pbmt_rf_scenario_active && owner != null &&
               expected_owner != null && owner == expected_owner &&
               pbmt_rf_phase == expected_previous &&
               next_phase == memblock_pbmt_rf_phase_e'(expected_previous + 1);
    endfunction:can_publish_pbmt_rf_phase

    function void commit_pbmt_rf_phase_prechecked(
        input memblock_pbmt_rf_phase_e expected_previous,
        input memblock_pbmt_rf_phase_e next_phase,
        input uvm_object owner);
        pbmt_rf_phase = next_phase;
        pbmt_rf_phase_owner = owner.get_full_name();
        `uvm_info("PBMT_RF_PHASE",
                  $sformatf("phase %0d -> %0d owner=%s time=%0t",
                            expected_previous, next_phase,
                            owner.get_full_name(), $time),
                  UVM_LOW)
    endfunction:commit_pbmt_rf_phase_prechecked

    function bit publish_pbmt_rf_phase(
        input memblock_pbmt_rf_phase_e expected_previous,
        input memblock_pbmt_rf_phase_e next_phase,
        input uvm_object owner
    );
        if (!can_publish_pbmt_rf_phase(expected_previous, next_phase, owner)) begin
            `uvm_fatal("PBMT_RF_PHASE",
                       $sformatf("illegal phase transition active=%0d current=%0d expected=%0d next=%0d owner=%s previous_owner=%s",
                                 pbmt_rf_scenario_active, pbmt_rf_phase,
                                 expected_previous, next_phase,
                                 owner == null ? "<null>" : owner.get_full_name(),
                                 pbmt_rf_phase_owner))
            return 1'b0;
        end
        commit_pbmt_rf_phase_prechecked(expected_previous, next_phase, owner);
        return 1'b1;
    endfunction:publish_pbmt_rf_phase

    function bit publish_pbmt_rf_pmp_write_observation(
        input bit [11:0] addr,
        input bit [63:0] data,
        input longint unsigned sample_seq,
        input uvm_object owner
    );
        if (!pbmt_rf_scenario_active) begin
            return 1'b1;
        end
        if (sample_seq == 0 || owner == null) begin
            `uvm_fatal("PBMT_RF_PMP", "PMP observation requires non-zero sample and owner")
            return 1'b0;
        end
        if (pbmt_rf_pmp_observer_owner_handle != null &&
            owner != pbmt_rf_pmp_observer_owner_handle) begin
            `uvm_fatal("PBMT_RF_PMP",
                       $sformatf("PMP observation owner mismatch owner=%s expected=%s",
                                 owner.get_full_name(),
                                 pbmt_rf_pmp_observer_owner_handle.get_full_name()))
            return 1'b0;
        end
        if (addr == PBMT_RF_PMPADDR0_CSR_ADDR) begin
            if (data != PBMT_RF_PMPADDR0_TOR_TOP ||
                pbmt_rf_pmpaddr0_observed_sample != 0) begin
                `uvm_fatal("PBMT_RF_PMP",
                           $sformatf("invalid pmpaddr0 observation data=0x%0h sample=%0d previous=%0d",
                                     data, sample_seq,
                                     pbmt_rf_pmpaddr0_observed_sample))
                return 1'b0;
            end
            if (pbmt_rf_pmp_observer_owner_handle == null)
                pbmt_rf_pmp_observer_owner_handle = owner;
            pbmt_rf_pmpaddr0_observed_sample = sample_seq;
        end
        else if (addr == PBMT_RF_PMPCFG0_CSR_ADDR) begin
            if (data != PBMT_RF_PMPCFG0_TOR_RWX ||
                pbmt_rf_pmpcfg0_observed_sample != 0 ||
                pbmt_rf_pmpaddr0_observed_sample == 0 ||
                sample_seq <= pbmt_rf_pmpaddr0_observed_sample) begin
                `uvm_fatal("PBMT_RF_PMP",
                           $sformatf("invalid pmpcfg0 observation data=0x%0h sample=%0d addr_sample=%0d previous=%0d",
                                     data, sample_seq,
                                     pbmt_rf_pmpaddr0_observed_sample,
                                     pbmt_rf_pmpcfg0_observed_sample))
                return 1'b0;
            end
            if (pbmt_rf_pmp_observer_owner_handle == null)
                pbmt_rf_pmp_observer_owner_handle = owner;
            pbmt_rf_pmpcfg0_observed_sample = sample_seq;
        end
        return 1'b1;
    endfunction:publish_pbmt_rf_pmp_write_observation

    function bit get_pbmt_rf_pmp_write_observations(
        output longint unsigned pmpaddr0_sample,
        output longint unsigned pmpcfg0_sample
    );
        pmpaddr0_sample = pbmt_rf_pmpaddr0_observed_sample;
        pmpcfg0_sample = pbmt_rf_pmpcfg0_observed_sample;
        return pbmt_rf_scenario_active && pmpaddr0_sample != 0 &&
               pmpcfg0_sample > pmpaddr0_sample;
    endfunction:get_pbmt_rf_pmp_write_observations

    function bit publish_pbmt_rf_b_runtime_ready(
        input longint unsigned sample_seq,
        input uvm_object owner
    );
        if (sample_seq == 0 || pbmt_rf_b_ready_sample != 0 ||
            !can_publish_pbmt_rf_phase(PBMT_RF_ANCHOR_PUBLISHED,
                                       PBMT_RF_B_RUNTIME_READY, owner)) begin
            `uvm_fatal("PBMT_RF_PHASE", "invalid B runtime-ready sample")
            return 1'b0;
        end
        pbmt_rf_b_ready_sample = sample_seq;
        commit_pbmt_rf_phase_prechecked(PBMT_RF_ANCHOR_PUBLISHED,
                                        PBMT_RF_B_RUNTIME_READY, owner);
        return 1'b1;
    endfunction:publish_pbmt_rf_b_runtime_ready

    function bit publish_pbmt_rf_c_c2_ready(
        input longint unsigned sample_seq,
        input uvm_object owner
    );
        if (sample_seq == 0 || pbmt_rf_c_ready_sample != 0 ||
            !can_publish_pbmt_rf_phase(PBMT_RF_C_ENABLE_MONITORED,
                                       PBMT_RF_C_C2_READY_ACK, owner)) begin
            `uvm_fatal("PBMT_RF_PHASE", "invalid C C-2 ready sample")
            return 1'b0;
        end
        pbmt_rf_c_ready_sample = sample_seq;
        commit_pbmt_rf_phase_prechecked(PBMT_RF_C_ENABLE_MONITORED,
                                        PBMT_RF_C_C2_READY_ACK, owner);
        return 1'b1;
    endfunction:publish_pbmt_rf_c_c2_ready

    function longint unsigned get_pbmt_rf_b_ready_sample();
        return pbmt_rf_b_ready_sample;
    endfunction:get_pbmt_rf_b_ready_sample

    function longint unsigned get_pbmt_rf_c_ready_sample();
        return pbmt_rf_c_ready_sample;
    endfunction:get_pbmt_rf_c_ready_sample

    function bit pbmt_rf_issue_gate(input int unsigned uid);
        if (!pbmt_rf_scenario_active) begin
            return 1'b1;
        end
        case (uid)
            0: return pbmt_rf_phase >= PBMT_RF_B_RUNTIME_READY;
            1: return pbmt_rf_phase >= PBMT_RF_C_C2_READY_ACK;
            default: begin
                `uvm_fatal("PBMT_RF_PHASE",
                           $sformatf("unexpected directed UID=%0d phase=%0d",
                                     uid, pbmt_rf_phase))
                return 1'b0;
            end
        endcase
    endfunction:pbmt_rf_issue_gate

    function bit cleanup_pbmt_rf_shared_state(input uvm_object owner);
        if (!pbmt_rf_scenario_active || pbmt_rf_phase != PBMT_RF_AUDIT_PASSED ||
            owner == null || owner != pbmt_rf_scenario_owner_handle) begin
            `uvm_fatal("PBMT_RF_PHASE",
                       $sformatf("cleanup before audit pass active=%0d phase=%0d owner=%s expected=%s",
                                 pbmt_rf_scenario_active, pbmt_rf_phase,
                                 owner == null ? "<null>" : owner.get_full_name(),
                                 pbmt_rf_scenario_owner))
            return 1'b0;
        end
        pbmt_rf_scenario_active = 1'b0;
        pbmt_rf_scenario_owner = "";
        pbmt_rf_scenario_owner_handle = null;
        pbmt_rf_main_owner_handle = null;
        pbmt_rf_responder_owner_handle = null;
        pbmt_rf_csr_owner_handle = null;
        pbmt_rf_pmp_observer_owner_handle = null;
        pbmt_rf_phase = PBMT_RF_RESET;
        pbmt_rf_phase_owner = owner.get_full_name();
        pbmt_rf_pmpaddr0_observed_sample = 0;
        pbmt_rf_pmpcfg0_observed_sample = 0;
        pbmt_rf_b_ready_sample = 0;
        pbmt_rf_c_ready_sample = 0;
        csr_special_sequence_active = 1'b0;
        return 1'b1;
    endfunction:cleanup_pbmt_rf_shared_state

    // 中文注释：当前 active-control runtime 的 CSR 基线许可。CSR monitor 在四路
    // reset ack 完成后的首个 sample 写入；service 只有看到同一 epoch 的 valid
    // baseline 后才能创建 CSR/L2 action，避免读取建表或 reset 前的 latest snapshot。
    typedef struct {
        bit          valid;
        int unsigned reset_epoch;
        int unsigned first_snapshot_seq;
    } memblock_control_csr_runtime_baseline_t;

    // 中文注释：控制屏障消费的 level 型 monitor 事实。monitor 是唯一写者，
    // service 只读取 latest+单调序号；request 新 epoch 时统一清 valid，后续
    // ASSERT/RELEASE 或 flushSb sendover 以新的 observation_seq 排除旧电平。
    typedef struct {
        bit               valid;
        bit               level;
        longint unsigned  observation_seq;
        longint unsigned  sample_seq;
    } memblock_control_level_observation_t;

    // 中文注释：control reset/request 握手只服务 AUTO/MANUAL_CONTROL topology。
    // service 在建表后或启动窗口 reset 时发起 request 并递增 epoch；CSR driver 与
    // CSR/DCache/ctrl monitor 各自只写所属 ack。四路齐备后 package 置 runtime_ready，
    // 三个 monitor 的下一 sample 才允许发布可被控制状态机消费的事实。
    bit          control_reset_request_active = 1'b0;
    int unsigned control_reset_epoch = 0;
    bit          control_runtime_ready = 1'b0;
    string       control_reset_request_reason = "";
    int unsigned control_csr_driver_reset_ack_epoch = 0;
    int unsigned control_csr_monitor_reset_ack_epoch = 0;
    int unsigned control_dcache_monitor_reset_ack_epoch = 0;
    int unsigned control_ctrl_monitor_reset_ack_epoch = 0;
    memblock_control_csr_runtime_baseline_t control_csr_runtime_baseline = '{default:'0};
    memblock_control_level_observation_t control_sb_is_empty_observation = '{default:'0};
    memblock_control_level_observation_t control_l2_flush_done_observation = '{default:'0};

    // 抽象职责：把已经校验的公共 plus mode 冻结为本 testcase 的唯一 runtime topology。
    // 同一 mode 的重复调用是幂等的；不同 mode 的第二写者直接 fatal，避免场景入口竞争。
    function void initialize_control_worker_topology(
        input memblock_control_worker_topology_mode_e mode,
        input string initializer
    );
        if (control_worker_topology_initialized) begin
            if (control_worker_topology_mode != mode) begin
                `uvm_fatal("MEMBLOCK_CONTROL_TOPOLOGY",
                           $sformatf("topology already frozen to %0d by %0s, cannot rewrite to %0d by %0s",
                                     control_worker_topology_mode,
                                     control_worker_topology_initializer,
                                     mode,
                                     initializer))
            end
            return;
        end
        control_worker_topology_mode = mode;
        control_worker_topology_active =
            mode == MEMBLOCK_CONTROL_TOPOLOGY_AUTO_MAIN_TABLE ||
            mode == MEMBLOCK_CONTROL_TOPOLOGY_MANUAL_CONTROL_TABLE;
        control_worker_topology_initializer = initializer;
        control_worker_topology_initialized = 1'b1;
    endfunction:initialize_control_worker_topology

    function memblock_control_worker_topology_mode_e get_control_worker_topology_mode();
        if (!control_worker_topology_initialized) begin
            `uvm_fatal("MEMBLOCK_CONTROL_TOPOLOGY", "control worker topology read before initialization")
        end
        return control_worker_topology_mode;
    endfunction:get_control_worker_topology_mode

    function bit uses_control_barrier_topology();
        return get_control_worker_topology_mode() == MEMBLOCK_CONTROL_TOPOLOGY_AUTO_MAIN_TABLE ||
               get_control_worker_topology_mode() == MEMBLOCK_CONTROL_TOPOLOGY_MANUAL_CONTROL_TABLE;
    endfunction:uses_control_barrier_topology

    function bit uses_auto_control_barrier_topology();
        return get_control_worker_topology_mode() == MEMBLOCK_CONTROL_TOPOLOGY_AUTO_MAIN_TABLE;
    endfunction:uses_auto_control_barrier_topology

    // 抽象职责：判断当前 testcase 是否真的需要 control reset handshake。monitor 在
    // topology 尚未初始化的启动阶段调用它会得到 0，而不会因读取 mode snapshot 过早 fatal。
    function bit control_runtime_handshake_active();
        return control_worker_topology_initialized && control_worker_topology_active;
    endfunction:control_runtime_handshake_active

    // 抽象职责：发起一个新的 control runtime epoch，并失效旧的控制观察/CSR baseline。
    // 仅 service 调用；重复观察同一个未完成 request 保持幂等，不能重复递增 epoch。
    function void request_control_runtime_reset(input string reason);
        if (!control_runtime_handshake_active()) begin
            return;
        end
        if (control_reset_request_active) begin
            return;
        end
        control_reset_epoch++;
        if (control_reset_epoch == 0) begin
            `uvm_fatal("MEMBLOCK_CONTROL_RESET", "control reset epoch wrapped")
        end
        control_reset_request_active = 1'b1;
        control_runtime_ready = 1'b0;
        control_reset_request_reason = reason;
        control_csr_driver_reset_ack_epoch = 0;
        control_csr_monitor_reset_ack_epoch = 0;
        control_dcache_monitor_reset_ack_epoch = 0;
        control_ctrl_monitor_reset_ack_epoch = 0;
        control_csr_runtime_baseline = '{default:'0};
        control_sb_is_empty_observation = '{default:'0};
        control_l2_flush_done_observation = '{default:'0};
    endfunction:request_control_runtime_reset

    function int unsigned get_control_runtime_reset_epoch();
        if (!control_runtime_handshake_active() || control_reset_epoch == 0) begin
            `uvm_fatal("MEMBLOCK_CONTROL_RESET", "control reset epoch read before active bootstrap")
        end
        return control_reset_epoch;
    endfunction:get_control_runtime_reset_epoch

    function bit control_runtime_reset_requested(output int unsigned epoch);
        epoch = control_reset_epoch;
        return control_runtime_handshake_active() && control_reset_request_active && epoch != 0;
    endfunction:control_runtime_reset_requested

    function bit control_csr_driver_reset_ack_needed(output int unsigned epoch);
        epoch = control_reset_epoch;
        return control_runtime_handshake_active() && control_reset_request_active &&
               control_csr_driver_reset_ack_epoch != epoch;
    endfunction:control_csr_driver_reset_ack_needed

    function bit control_csr_monitor_reset_ack_needed(output int unsigned epoch);
        epoch = control_reset_epoch;
        return control_runtime_handshake_active() && control_reset_request_active &&
               control_csr_monitor_reset_ack_epoch != epoch;
    endfunction:control_csr_monitor_reset_ack_needed

    function bit control_dcache_monitor_reset_ack_needed(output int unsigned epoch);
        epoch = control_reset_epoch;
        return control_runtime_handshake_active() && control_reset_request_active &&
               control_dcache_monitor_reset_ack_epoch != epoch;
    endfunction:control_dcache_monitor_reset_ack_needed

    function bit control_ctrl_monitor_reset_ack_needed(output int unsigned epoch);
        epoch = control_reset_epoch;
        return control_runtime_handshake_active() && control_reset_request_active &&
               control_ctrl_monitor_reset_ack_epoch != epoch;
    endfunction:control_ctrl_monitor_reset_ack_needed

    // 抽象职责：在四个独立 writer 均确认已清理/采到 post-reset sample 后打开
    // runtime ready。ack 所有权固定，避免 service 或无关 monitor 代写另一组件的 bit。
    function void complete_control_runtime_reset_if_ready();
        if (!control_reset_request_active) begin
            return;
        end
        if (control_csr_driver_reset_ack_epoch == control_reset_epoch &&
            control_csr_monitor_reset_ack_epoch == control_reset_epoch &&
            control_dcache_monitor_reset_ack_epoch == control_reset_epoch &&
            control_ctrl_monitor_reset_ack_epoch == control_reset_epoch) begin
            control_reset_request_active = 1'b0;
            control_runtime_ready = 1'b1;
        end
    endfunction:complete_control_runtime_reset_if_ready

    function void ack_control_csr_driver_reset(input int unsigned epoch);
        if (!control_runtime_handshake_active() || !control_reset_request_active ||
            epoch == 0 || epoch != control_reset_epoch) begin
            `uvm_fatal("MEMBLOCK_CONTROL_RESET", "invalid CSR driver control reset acknowledgement")
        end
        control_csr_driver_reset_ack_epoch = epoch;
        complete_control_runtime_reset_if_ready();
    endfunction:ack_control_csr_driver_reset

    function void ack_control_csr_monitor_reset(input int unsigned epoch);
        if (!control_runtime_handshake_active() || !control_reset_request_active ||
            epoch == 0 || epoch != control_reset_epoch) begin
            `uvm_fatal("MEMBLOCK_CONTROL_RESET", "invalid CSR monitor control reset acknowledgement")
        end
        control_csr_monitor_reset_ack_epoch = epoch;
        complete_control_runtime_reset_if_ready();
    endfunction:ack_control_csr_monitor_reset

    function void ack_control_dcache_monitor_reset(input int unsigned epoch);
        if (!control_runtime_handshake_active() || !control_reset_request_active ||
            epoch == 0 || epoch != control_reset_epoch) begin
            `uvm_fatal("MEMBLOCK_CONTROL_RESET", "invalid DCache monitor control reset acknowledgement")
        end
        control_dcache_monitor_reset_ack_epoch = epoch;
        complete_control_runtime_reset_if_ready();
    endfunction:ack_control_dcache_monitor_reset

    function void ack_control_ctrl_monitor_reset(input int unsigned epoch);
        if (!control_runtime_handshake_active() || !control_reset_request_active ||
            epoch == 0 || epoch != control_reset_epoch) begin
            `uvm_fatal("MEMBLOCK_CONTROL_RESET", "invalid ctrl monitor control reset acknowledgement")
        end
        control_ctrl_monitor_reset_ack_epoch = epoch;
        complete_control_runtime_reset_if_ready();
    endfunction:ack_control_ctrl_monitor_reset

    function bit control_runtime_ready_for_current_epoch();
        return control_runtime_handshake_active() && control_runtime_ready &&
               !control_reset_request_active && control_reset_epoch != 0;
    endfunction:control_runtime_ready_for_current_epoch

    function bit get_control_csr_runtime_baseline(
        output memblock_control_csr_runtime_baseline_t baseline
    );
        baseline = control_csr_runtime_baseline;
        return control_runtime_ready_for_current_epoch() && baseline.valid &&
               baseline.reset_epoch == control_reset_epoch &&
               baseline.first_snapshot_seq != 0;
    endfunction:get_control_csr_runtime_baseline

    bit reset_backend_done = 1'b0;
    // Runtime reset is a shared lifecycle boundary.  The CSR monitor is the
    // only publisher; consumers copy this state into their frozen sample and
    // never infer an epoch from a transaction or the current owner.
    // Testcase startup begins from the virtual epoch-0 baseline.  The first
    // physical/runtime reset call creates epoch 1 and its acknowledgement
    // mask; epoch 0 must never wait for component callbacks.
    bit l2tlb_runtime_reset_active = 1'b0;
    longint unsigned l2tlb_current_reset_epoch = 0;
    bit dispatch_flush_in_progress = 1'b0;
    bit dispatch_monitor_capture_en = 1'b0;
    bit l2tlb_responder_active = 1'b0;
    bit dispatch_real_smoke_active = 1'b0;
    // L2TLB connect takeover only describes whether the testbench owns the
    // wires.  Testcase lifecycle chooses separately whether a responder and
    // dispatch live-entry service are actually present.
    typedef enum bit {
        MEMBLOCK_L2TLB_RESPONDER_DISABLED,
        MEMBLOCK_L2TLB_RESPONDER_ENABLED
    } memblock_l2tlb_responder_mode_e;
    typedef enum bit {
        MEMBLOCK_L2TLB_TOPOLOGY_NO_DISPATCH,
        MEMBLOCK_L2TLB_TOPOLOGY_DISPATCH_ACTIVE
    } memblock_l2tlb_dispatch_topology_e;
    typedef enum bit [1:0] {
        MEMBLOCK_L2TLB_START_DISABLED,
        MEMBLOCK_L2TLB_START_DEFAULT,
        MEMBLOCK_L2TLB_START_EXPLICIT
    } memblock_l2tlb_start_mode_e;
    bit                                l2tlb_testcase_lifecycle_initialized = 1'b0;
    memblock_l2tlb_responder_mode_e    l2tlb_testcase_responder_mode =
                                        MEMBLOCK_L2TLB_RESPONDER_DISABLED;
    memblock_l2tlb_dispatch_topology_e l2tlb_testcase_dispatch_topology =
                                        MEMBLOCK_L2TLB_TOPOLOGY_NO_DISPATCH;
    memblock_l2tlb_start_mode_e        l2tlb_testcase_start_mode =
                                        MEMBLOCK_L2TLB_START_DISABLED;
    bit                                l2tlb_testcase_needs_response = 1'b0;
    string                             l2tlb_testcase_topology_name = "";
    // This tracks an actually running dispatch adapter service.  Startup reset
    // happens before UVM sequences begin, so an inactive service is N/A for
    // that reset epoch rather than an acknowledgement that can never arrive.
    bit                                l2tlb_adapter_service_active = 1'b0;
    string                             l2tlb_adapter_service_owner_name = "";
    // 中文注释：DCache responder 已在 global stop 后发送 terminal idle 并自然返回。
    // legacy testcase 用它保持 phase objection，避免 responder 被 phase 提前杀掉。
    bit dcache_responder_done = 1'b0;
    // 中文注释：SBuffer/Uncache responder 已在 global stop 后发送 terminal idle 并自然返回。
    // 只有 DCache 与 SBuffer 都完成后，主 dispatch 才允许关闭 monitor capture 并执行最终审计。
    bit sbuffer_responder_done = 1'b0;
    bit dispatch_flushsb_waiting_empty = 1'b0;
    int unsigned dispatch_flush_epoch = 0;
    bit atomic_issue_owner_snapshot_valid = 1'b0;
    int unsigned atomic_issue_owner_snapshot_uid = 0;
    int unsigned atomic_issue_owner_snapshot_dynamic_epoch = 0;
    int unsigned atomic_issue_owner_snapshot_activation_flush_epoch = 0;
    bit [3:0] atomic_issue_owner_snapshot_required_sta_mask = '0;
    bit [3:0] atomic_issue_owner_snapshot_required_std_mask = '0;
    // 中文注释：同实例真实故障观察不代替adapter语义WB；精确边沿凭据只协调同拍线程。
    bit atomic_issue_owner_snapshot_rob_flag = 1'b0;
    bit [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] atomic_issue_owner_snapshot_rob_value = '0;
    longint unsigned atomic_issue_owner_snapshot_reset_epoch = 0;
    bit atomic_std_fault_observed = 1'b0;
    bit atomic_wb_observation_valid = 1'b0;
    bit atomic_wb_observation_running = 1'b0;
    realtime atomic_wb_observation_edge_time = 0.0;
    longint unsigned atomic_wb_observation_reset_epoch = 0;
    longint unsigned dispatch_service_cycle = 0;
    int unsigned raw_csr_rearm_epoch = 0;

    // 中文注释：SBuffer responder 是 Uncache A/D lifecycle 的唯一生产者；redirect
    // service 只通过这些标量查询 outstanding 与最近活动，不扫描 responder queue。
    bit [15:0]       sbuffer_uncache_outstanding_mask = '0;
    longint unsigned sbuffer_uncache_last_a_sample = 0;
    longint unsigned sbuffer_uncache_last_d_sample = 0;
    longint unsigned sbuffer_uncache_last_drain_sample = 0;

    // 抽象职责：在 SBuffer responder reset 时原子清除公共 Uncache 生命周期镜像。
    // 本函数不清 DUT global sample，也不改 redirect/cancel owner 状态。
    function void reset_sbuffer_uncache_lifecycle();
        sbuffer_uncache_outstanding_mask = '0;
        sbuffer_uncache_last_a_sample = 0;
        sbuffer_uncache_last_d_sample = 0;
        sbuffer_uncache_last_drain_sample = 0;
    endfunction:reset_sbuffer_uncache_lifecycle

    // 抽象职责：发布一个已经真实 A.fire 的 source owner，并冻结其 sample provenance。
    // source 复用或 sample 回退均表示 responder 与公共镜像失配，必须严格拒绝。
    function void publish_sbuffer_uncache_a_accept(
        input bit [3:0] source,
        input longint unsigned sample_seq
    );
        if (sample_seq == 0 ||
            (sbuffer_uncache_last_a_sample != 0 &&
             sample_seq < sbuffer_uncache_last_a_sample) ||
            (sbuffer_uncache_last_d_sample != 0 &&
             sample_seq < sbuffer_uncache_last_d_sample) ||
            sbuffer_uncache_outstanding_mask[source]) begin
            `uvm_fatal("SBUFFER_UNCACHE_LIFECYCLE",
                       $sformatf("invalid A accept source=%0d sample=%0d last_a=%0d mask=0x%04h",
                                 source, sample_seq,
                                 sbuffer_uncache_last_a_sample,
                                 sbuffer_uncache_outstanding_mask))
            return;
        end
        sbuffer_uncache_outstanding_mask[source] = 1'b1;
        sbuffer_uncache_last_a_sample = sample_seq;
    endfunction:publish_sbuffer_uncache_a_accept

    // 抽象职责：发布一个已经真实 D.fire 的 source completion；最后一个 owner
    // 排空时额外记录 drain sample，供 redirect window 跨过同 sample 调度边界。
    function void publish_sbuffer_uncache_d_complete(
        input bit [3:0] source,
        input longint unsigned sample_seq
    );
        if (sample_seq == 0 ||
            (sbuffer_uncache_last_d_sample != 0 &&
             sample_seq < sbuffer_uncache_last_d_sample) ||
            (sbuffer_uncache_last_a_sample != 0 &&
             sample_seq < sbuffer_uncache_last_a_sample) ||
            !sbuffer_uncache_outstanding_mask[source]) begin
            `uvm_fatal("SBUFFER_UNCACHE_LIFECYCLE",
                       $sformatf("invalid D complete source=%0d sample=%0d last_d=%0d mask=0x%04h",
                                 source, sample_seq,
                                 sbuffer_uncache_last_d_sample,
                                 sbuffer_uncache_outstanding_mask))
            return;
        end
        sbuffer_uncache_outstanding_mask[source] = 1'b0;
        sbuffer_uncache_last_d_sample = sample_seq;
        if (sbuffer_uncache_outstanding_mask == '0) begin
            sbuffer_uncache_last_drain_sample = sample_seq;
        end
    endfunction:publish_sbuffer_uncache_d_complete

    // 抽象职责：提供只读 O(1) 生命周期快照；调用者不得据此修改 responder owner。
    function void get_sbuffer_uncache_lifecycle(
        output bit [15:0] outstanding_mask,
        output longint unsigned last_a_sample,
        output longint unsigned last_d_sample,
        output longint unsigned last_drain_sample
    );
        outstanding_mask = sbuffer_uncache_outstanding_mask;
        last_a_sample = sbuffer_uncache_last_a_sample;
        last_d_sample = sbuffer_uncache_last_d_sample;
        last_drain_sample = sbuffer_uncache_last_drain_sample;
    endfunction:get_sbuffer_uncache_lifecycle

    // 抽象职责：判断 redirect owner window 是否仍需保护 SBuffer 尾响应。
    // outstanding 生命周期无超时；排空后继续覆盖调用者声明的下游吸收 sample 数。
    function bit sbuffer_uncache_redirect_guard_active(
        input longint unsigned current_sample,
        input int unsigned post_drain_hold_samples
    );
        return sbuffer_uncache_outstanding_mask != '0 ||
               (sbuffer_uncache_last_drain_sample != 0 &&
                current_sample <= sbuffer_uncache_last_drain_sample +
                                  post_drain_hold_samples);
    endfunction:sbuffer_uncache_redirect_guard_active

    function void publish_atomic_issue_owner_snapshot(
        input int unsigned uid,
        input int unsigned dynamic_epoch,
        input int unsigned activation_flush_epoch,
        input bit [3:0] required_sta_mask,
        input bit [3:0] required_std_mask,
        input bit rob_flag,
        input bit [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] rob_value
    );
        atomic_std_fault_observed = 1'b0;
        atomic_issue_owner_snapshot_rob_flag = rob_flag;
        atomic_issue_owner_snapshot_rob_value = rob_value;
        atomic_issue_owner_snapshot_reset_epoch = l2tlb_current_reset_epoch;
        atomic_issue_owner_snapshot_valid = 1'b1;
        atomic_issue_owner_snapshot_uid = uid;
        atomic_issue_owner_snapshot_dynamic_epoch = dynamic_epoch;
        atomic_issue_owner_snapshot_activation_flush_epoch = activation_flush_epoch;
        atomic_issue_owner_snapshot_required_sta_mask = required_sta_mask;
        atomic_issue_owner_snapshot_required_std_mask = required_std_mask;
    endfunction:publish_atomic_issue_owner_snapshot

    function void clear_atomic_issue_owner_snapshot();
        atomic_std_fault_observed = 1'b0;
        atomic_issue_owner_snapshot_rob_flag = 1'b0;
        atomic_issue_owner_snapshot_rob_value = '0;
        atomic_issue_owner_snapshot_reset_epoch = 0;
        atomic_issue_owner_snapshot_valid = 1'b0;
        atomic_issue_owner_snapshot_uid = 0;
        atomic_issue_owner_snapshot_dynamic_epoch = 0;
        atomic_issue_owner_snapshot_activation_flush_epoch = 0;
        atomic_issue_owner_snapshot_required_sta_mask = '0;
        atomic_issue_owner_snapshot_required_std_mask = '0;
    endfunction:clear_atomic_issue_owner_snapshot

    function void get_atomic_issue_owner_snapshot(
        output bit valid,
        output int unsigned uid,
        output int unsigned dynamic_epoch,
        output int unsigned activation_flush_epoch,
        output bit [3:0] required_sta_mask,
        output bit [3:0] required_std_mask
    );
        valid = atomic_issue_owner_snapshot_valid;
        uid = atomic_issue_owner_snapshot_uid;
        dynamic_epoch = atomic_issue_owner_snapshot_dynamic_epoch;
        activation_flush_epoch = atomic_issue_owner_snapshot_activation_flush_epoch;
        required_sta_mask = atomic_issue_owner_snapshot_required_sta_mask;
        required_std_mask = atomic_issue_owner_snapshot_required_std_mask;
    endfunction:get_atomic_issue_owner_snapshot
    // 中文注释：同一时刻唯一的L2TLB responder生命周期owner。
    // enable sequence在开放ready前claim，最终inactive item完成后release；DUT reset不清owner。
    bit l2tlb_lifecycle_owner_claimed = 1'b0;
    string l2tlb_lifecycle_owner_name = "";
    bit l2tlb_owner_claimed_once = 1'b0;
    longint unsigned l2tlb_owner_admission_settled_sample_seq = 0;
    bit l2tlb_release_admission_close_requested = 1'b0;
    string l2tlb_release_admission_request_owner_name = "";
    longint unsigned l2tlb_release_admission_close_request_sample_seq = 0;
    longint unsigned l2tlb_release_admission_close_reset_epoch = 0;
    longint unsigned l2tlb_release_admission_close_generation = 0;
    bit l2tlb_release_admission_closed = 1'b0;
    string l2tlb_release_admission_owner_name = "";
    longint unsigned l2tlb_release_admission_closed_generation = 0;
    longint unsigned l2tlb_release_admission_cutoff_sample_seq = 0;
    bit l2tlb_response_drain_done = 1'b0;
    string l2tlb_response_drain_owner_name = "";
    longint unsigned l2tlb_response_drain_generation = 0;
    bit l2tlb_release_final_inactive_item_done = 1'b0;
    longint unsigned l2tlb_release_final_inactive_generation = 0;
    longint unsigned l2tlb_release_final_inactive_transport_sample_seq = 0;
    longint unsigned l2tlb_transport_sample_recycle_done_seq = 0;
    bit l2tlb_monitor_final_sample_settled_valid = 1'b0;
    longint unsigned l2tlb_monitor_final_sample_settled_epoch = 0;
    longint unsigned l2tlb_monitor_final_sample_settled_transport_sample_seq = 0;
    bit l2tlb_release_closing = 1'b0;
    string l2tlb_release_closing_owner_name = "";
    longint unsigned l2tlb_release_closing_generation = 0;
    bit l2tlb_release_granted = 1'b0;
    string l2tlb_release_grant_owner_name = "";
    longint unsigned l2tlb_release_grant_reset_epoch = 0;
    longint unsigned l2tlb_release_grant_generation = 0;
    // Release proofs owned by the adapter/fence producer are kept in the
    // shared package so the parent and the responder use one gate.  A proof
    // is valid only for the exact current reset epoch and close generation;
    // an empty queue alone is not a producer-close proof.
    bit l2tlb_adapter_drain_done = 1'b0;
    longint unsigned l2tlb_adapter_drain_epoch = 0;
    longint unsigned l2tlb_adapter_drain_generation = 0;
    longint unsigned l2tlb_raw_fence_producer_settled_sample_seq = 0;
    bit l2tlb_raw_fence_intake_closed = 1'b0;
    longint unsigned l2tlb_raw_fence_intake_closed_reset_epoch = 0;
    longint unsigned l2tlb_raw_fence_intake_closed_generation = 0;
    longint unsigned l2tlb_raw_fence_intake_cutoff_sample_seq = 0;
    // The final transport sample is the only mailbox state relevant to the
    // release gate.  Driver-side final confirmation makes it non-empty;
    // driver-side recycle returns it to empty.
    bit l2tlb_transport_sample_mailbox_empty_state = 1'b1;
    uvm_event l2tlb_release_state_changed_ev;

    // Runtime reset uses a small acknowledgement mask.  The coordinator owns
    // only the epoch and grant invalidation; each bit is written by the
    // component that owns the corresponding runtime state.
    parameter bit [4:0] MEMBLOCK_L2TLB_RESET_ACK_CSR      = 5'b00001;
    parameter bit [4:0] MEMBLOCK_L2TLB_RESET_ACK_FENCE    = 5'b00010;
    parameter bit [4:0] MEMBLOCK_L2TLB_RESET_ACK_ADAPTER  = 5'b00100;
    parameter bit [4:0] MEMBLOCK_L2TLB_RESET_ACK_MONITOR  = 5'b01000;
    parameter bit [4:0] MEMBLOCK_L2TLB_RESET_ACK_RESPONSE = 5'b10000;
    bit [4:0] l2tlb_runtime_reset_required_ack_mask = '0;
    bit [4:0] l2tlb_runtime_reset_ack_mask = '0;
    longint unsigned l2tlb_response_owner_reset_done_epoch = 0;
    // Each direct writer records the epoch for which its cleanup function has
    // already run.  The guard is separate from the ack mask so a repeated
    // monitor/service tick cannot repeat a cleanup or ack side effect.
    longint unsigned l2tlb_csr_reset_done_epoch = 0;
    longint unsigned l2tlb_fence_reset_done_epoch = 0;
    longint unsigned l2tlb_adapter_reset_done_epoch = 0;
    longint unsigned l2tlb_driver_reset_done_epoch = 0;
    longint unsigned l2tlb_monitor_reset_done_epoch = 0;
    // Driver-owned proof that the current epoch has crossed one inactive
    // post-reset baseline sample.  Stop/final items may not bypass it.
    bit l2tlb_post_reset_baseline_done_valid = 1'b0;
    longint unsigned l2tlb_post_reset_baseline_done_epoch = 0;
    longint unsigned l2tlb_post_reset_baseline_done_sample_seq = 0;
    string l2tlb_runtime_reset_ack_provenance[0:4];

    // L2TLB monitor reset proof is a transport tuple, not a level.  The
    // monitor writes the pending/processed/ack fields; the coordinator only
    // consumes the ack bit when deciding whether reset may end.
    longint unsigned l2tlb_monitor_reset_pending_epoch = 0;
    longint unsigned l2tlb_monitor_reset_processed_epoch = 0;
    longint unsigned l2tlb_monitor_reset_processed_transport_sample_seq = 0;
    longint unsigned l2tlb_monitor_reset_ack_floor_transport_sample_seq = 0;
    longint unsigned l2tlb_monitor_reset_ack_epoch = 0;
    longint unsigned l2tlb_monitor_reset_ack_transport_sample_seq = 0;

    typedef enum bit [1:0] {
        // 无有效 V2 int-WB 来源，只用于 empty raw 的中性默认值。
        MEMBLOCK_INT_WB_SOURCE_INVALID    = 2'd0,
        // V2 标量 load-address writebackLda_0/1/2，port_id 为 kind 内 lane。
        MEMBLOCK_INT_WB_SOURCE_SCALAR_LDA = 2'd1,
        // V2 store-address writebackSta_0/1，port_id 为 kind 内 lane。
        MEMBLOCK_INT_WB_SOURCE_STA        = 2'd2,
        // V2 store-data writebackStd_0/1，port_id 为 kind 内 lane。
        MEMBLOCK_INT_WB_SOURCE_STD        = 2'd3
    } memblock_int_wb_source_kind_e;

    typedef struct {
        bit                           valid;
        // source_kind 区分 split writeback 类别，port_id 只表示该类别内的物理 lane。
        memblock_int_wb_source_kind_e source_kind;
        int unsigned                  port_id;
        // monitor 在 payload 同拍冻结 flush epoch，adapter 不得用消费拍状态回填来源信息。
        int unsigned                  sample_flush_epoch;
        // 缺 key 标志由 monitor 按真实端口能力设置，后续 adapter 负责查询并补齐。
        bit                           key_needs_state_lookup;
        bit                           rob_value_only_without_flag;
        bit                           rob_valid;
        bit                           rob_flag;
        bit [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] rob_value;
        bit                           lq_valid;
        bit                           lq_flag;
        bit [`MEMBLOCK_DUT_LQ_VALUE_W-1:0] lq_value;
        bit                           sq_valid;
        bit                           sq_flag;
        bit [`MEMBLOCK_DUT_SQ_VALUE_W-1:0] sq_value;
        // metadata valid 明确区分“端口不存在该字段”和“真实字段采样值为 0”。
        bit                           replay_inst_valid;
        bit                           flush_pipe_valid;
        bit                           trigger_valid;
        bit                           replay_inst;
        bit                           flush_pipe;
        bit [3:0]                     trigger;
        // STA0 的 trigger=0 只有在 uncache/CBO provenance 下才可视为中性值。
        // monitor 按真实 debug sideband 设置；adapter 只读，不据此直接推进 pass/fault。
        bit                           debug_is_mmio;
        bit                           debug_is_ncio;
        bit [23:0]                    exception_vec;
        longint unsigned              cycle;
    } dispatch_raw_int_wb_t;

    // 抽象职责：只认当前唯一原子owner的真实LDA0异常，绝不消费或制造WB事件。
    function void observe_atomic_std_fault(input dispatch_raw_int_wb_t raw,
                                           input logic is_from_load);
        if (atomic_issue_owner_snapshot_valid &&
            atomic_issue_owner_snapshot_reset_epoch == l2tlb_current_reset_epoch &&
            !dispatch_flush_in_progress && raw.valid &&
            raw.source_kind == MEMBLOCK_INT_WB_SOURCE_SCALAR_LDA &&
            raw.port_id == 0 && is_from_load === 1'b0 &&
            raw.exception_vec != '0 && raw.rob_valid &&
            !raw.rob_value_only_without_flag &&
            raw.rob_flag == atomic_issue_owner_snapshot_rob_flag &&
            raw.rob_value == atomic_issue_owner_snapshot_rob_value &&
            raw.sample_flush_epoch == dispatch_flush_epoch &&
            raw.sample_flush_epoch >= atomic_issue_owner_snapshot_activation_flush_epoch)
            atomic_std_fault_observed = 1'b1;
    endfunction:observe_atomic_std_fault

    // 抽象职责：monitor每个物理边沿（含无WB/复位）完成采样后唯一发布；不用整数时间取整。
    function void publish_atomic_wb_observation_done(input realtime edge_time,
                                                    input bit running);
        if (!running) atomic_std_fault_observed = 1'b0;
        atomic_wb_observation_edge_time = edge_time;
        atomic_wb_observation_reset_epoch = l2tlb_current_reset_epoch;
        atomic_wb_observation_running = running;
        atomic_wb_observation_valid = 1'b1;
    endfunction:publish_atomic_wb_observation_done

    function bit atomic_std_identity_matches(input int unsigned uid,
                                             input int unsigned dynamic_epoch,
                                             input int unsigned activation_epoch,
                                             input int unsigned slot,
                                             input bit rob_flag,
                                             input bit [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] rob_value);
        return atomic_issue_owner_snapshot_valid && slot < 4 &&
               atomic_issue_owner_snapshot_required_std_mask[slot] &&
               atomic_issue_owner_snapshot_uid == uid &&
               atomic_issue_owner_snapshot_dynamic_epoch == dynamic_epoch &&
               atomic_issue_owner_snapshot_activation_flush_epoch == activation_epoch &&
               atomic_issue_owner_snapshot_rob_flag == rob_flag &&
               atomic_issue_owner_snapshot_rob_value == rob_value &&
               atomic_issue_owner_snapshot_reset_epoch == l2tlb_current_reset_epoch;
    endfunction:atomic_std_identity_matches

    // 中文注释：真实向量WB的不可变采样；monitor写入、公共adapter消费，reset清队列。
    // sample_seq/cycle/flush epoch只描述采样来源，不伪造RTL未返回的UID或执行代际。
    typedef struct {
        bit valid;
        int unsigned port_id, sample_flush_epoch;
        longint unsigned sample_seq, cycle;
        bit rob_flag;
        bit [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] rob_value;
        bit [6:0] vuop_idx;
        bit [7:0] pdest, vl, vstart;
        bit vec_wen, v0_wen, vl_wen, flush_pipe, replay_inst;
        bit [3:0] trigger;
        bit [8:0] fuop_type;
        bit [23:0] exception_vec;
        bit [`MEMBLOCK_DUT_VLEN-1:0] data;
        logic [`MEMBLOCK_DUT_VLEN-1:0] vmask;
        bit vmask_valid;
        bit [2:0] vd_idx;
    } dispatch_raw_vec_wb_t;

    typedef struct {
        bit               valid;
        int unsigned      port_id;
        bit               is_sta;
        bit               is_std;
        bit               rob_valid;
        bit               rob_flag;
        bit [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] rob_value;
        bit               lq_valid;
        bit               lq_flag;
        bit [`MEMBLOCK_DUT_LQ_VALUE_W-1:0] lq_value;
        bit               sq_valid;
        bit               sq_flag;
        bit [`MEMBLOCK_DUT_SQ_VALUE_W-1:0] sq_value;
        bit               hit;
        bit               flush_state;
        bit [3:0]         source_type;
        bit               vector_feedback;
        // 向量feedback保留原采样/恢复代际及真实重发字段；标量默认清零，不改变原STA合同。
        longint unsigned  sample_seq;
        int unsigned      sample_flush_epoch;
        bit               is_vec_part_replay;
        bit [15:0]        vec_replay_mask;
        bit [3:0]         vec_replay_mb_idx;
        longint unsigned  cycle;
    } dispatch_raw_iq_feedback_t;

    typedef struct {
        bit               valid;
        bit [3:0]         lq_deq;
        bit [`MEMBLOCK_SQ_DEQ_COUNT_W-1:0] sq_deq;
        // 真实deq采样出处；count-only SQ以monitor累计真实deq恢复捕获时起点，延期不得重算。
        longint unsigned deq_sample_seq;
        bit sq_capture_start_valid,sq_capture_start_flag;
        bit [`MEMBLOCK_DUT_SQ_VALUE_W-1:0] sq_capture_start_value;
        bit               lq_deq_ptr_flag;
        bit [`MEMBLOCK_DUT_LQ_VALUE_W-1:0] lq_deq_ptr_value;
        // SQ pointer capability 与 payload 分离。V2 count-only profile 恒为 0；
        // pointer-capable profile 只在 sq_deq 非零且真实 pointer 被采样时置 1。
        bit               sq_deq_ptr_valid;
        bit               sq_deq_ptr_flag;
        bit [`MEMBLOCK_DUT_SQ_VALUE_W-1:0] sq_deq_ptr_value;
        // ctrl monitor 是 MMIO output 的唯一 producer。valid 为 1 的 lane 才允许
        // adapter 读取对应 ROB value；mmio_flush_epoch 固定为采样拍的 flush epoch。
        bit [`MEMBLOCK_DUT_MMIO_LOAD_PORT_NUM-1:0] load_mmio_valid;
        bit [`MEMBLOCK_DUT_MMIO_LOAD_PORT_NUM-1:0][`MEMBLOCK_DUT_ROB_VALUE_W-1:0]
                          load_mmio_rob_value;
        bit               store_mmio_valid;
        bit [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] store_mmio_rob_value;
        int unsigned      mmio_flush_epoch;
        // 中文注释：MMIO output 由 LoadQueueUncache 的 s1 后一拍脉冲产生；该序号
        // 是 ctrl monitor 采样该脉冲的 DUT sample provenance，不等同于 flush epoch。
        // 只有 monitor 在 MMIO valid 时写入，adapter 不得用当前 sample 重新推导。
        longint unsigned  mmio_sample_seq;
        bit               memory_violation_valid;
        bit               memory_violation_rob_valid;
        bit               memory_violation_rob_flag;
        bit [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] memory_violation_rob_value;
        bit               memory_violation_ftq_flag;
        bit [`MEMBLOCK_DUT_FTQ_PTR_VALUE_W-1:0] memory_violation_ftq_value;
        bit [`MEMBLOCK_DUT_FTQ_OFFSET_W-1:0] memory_violation_ftq_offset;
        bit               memory_violation_is_rvc;
        bit [49:0]        memory_violation_target;
        bit               memory_violation_level;
        // Same-sample provenance for the six-input memoryViolation arbiter:
        // LoadUnit[0:2], uncache nack, RAW nuke[0:1].
        bit               rollback_diag_valid;
        bit               rollback_diag_complete;
        bit [5:0]         rollback_candidate_known;
        bit [5:0]         rollback_candidate_valid;
        bit [5:0]         rollback_candidate_rob_flag;
        bit [5:0][`MEMBLOCK_DUT_ROB_VALUE_W-1:0]
                          rollback_candidate_rob_value;
        bit [5:0]         rollback_candidate_level;
        bit [5:0]         rollback_winner_known;
        bit [5:0]         rollback_winner;
        bit [2:0]         rollback_lu_reason_known;
        bit [2:0]         rollback_lu_vp_match_fail;
        bit [2:0]         rollback_lu_ldld_resp_valid;
        bit [2:0]         rollback_lu_rep_frm_fetch;
        bit [2:0]         rollback_lu_ldld_rep_inst;
        bit [2:0]         rollback_lu_frm_mis_flush;
        bit [2:0]         rollback_uncache_can_allocate;
        bit [2:0]         rollback_uncache_known;
        bit [1:0]         rollback_raw_store_known;
        bit [1:0]         rollback_raw_store_valid;
        bit [1:0]         rollback_raw_store_payload_known;
        bit [1:0]         rollback_raw_store_rob_flag;
        bit [1:0][`MEMBLOCK_DUT_ROB_VALUE_W-1:0]
                          rollback_raw_store_rob_value;
        bit [1:0][47:0]   rollback_raw_store_paddr;
        bit [1:0][15:0]   rollback_raw_store_mask;
        bit               sb_is_empty;
        // 中文注释：ctrl monitor 为 sbIsEmpty 采样分配的不可变 observation 序号。
        // 设置：monitor 每个有效 sample 发布 latest 后写入 raw；读取：flushSb
        // 生命周期在 deferred raw 重试时仍以该原始序号判断 sendover 后的新鲜完成。
        longint unsigned  sb_is_empty_observation_seq;
        longint unsigned  cycle;
    } dispatch_raw_ctrl_t;

    // Diagnostic-only snapshot of the framework sideband that controls the
    // DUT LoadQueueUncache s_idle -> s_req transition.  The sample sequence
    // is captured when the LSQ commit transaction is built and is compared by
    // the Uncache monitor against the DUT sample token; no behavior is driven
    // from this record.
    typedef struct {
        bit                                      valid;
        longint unsigned                         sample_seq;
        longint unsigned                         service_cycle;
        bit                                      pending_ptr_flag;
        bit [`MEMBLOCK_DUT_ROB_VALUE_W-1:0]      pending_ptr_value;
        bit                                      pending_mmio_old;
        bit                                      pending_st;
        bit [`MEMBLOCK_SQ_DEQ_COUNT_W-1:0]       commit;
        bit                                      has_commit;
        bit                                      has_fault_head;
    } memblock_lsq_pending_diag_t;

    memblock_lsq_pending_diag_t lsq_pending_diag;

    typedef struct {
        bit                 valid;
        longint unsigned    sample_seq;
        dispatch_raw_ctrl_t snapshot;
    } memblock_rollback_provenance_cache_entry_t;

    localparam int unsigned MEMBLOCK_ROLLBACK_PROVENANCE_MAX_AGE = 4;
    memblock_rollback_provenance_cache_entry_t rollback_provenance_cache[$];

    // 中文伪代码：ctrl monitor 每个 post-reset sample 都记录一次 held cancel level，
    // 即使两个 count 都为 0 也入队；该队列不属于 semantic ctrl raw batch。
    typedef struct {
        bit                                      valid;
        bit                                      complete;
        bit [3:0]                                lq_deq_count;
        bit [`MEMBLOCK_SQ_DEQ_COUNT_W-1:0]       sq_deq_count;
        bit [`MEMBLOCK_LQ_CANCEL_COUNT_W-1:0] lq_cancel_count;
        bit [`MEMBLOCK_SQ_CANCEL_COUNT_W-1:0] sq_cancel_count;
        bit                                      backend_done;
        int unsigned                             control_reset_epoch;
        longint unsigned                       sample_seq;
        longint unsigned                       cycle;
    } dispatch_raw_cancel_snapshot_t;

    // 中文注释：driver 在 E[n] 发布源端 Q fire；target=n 用于 N[n] 结算
    // Q/信用，dut_sample=n+1 才是寄存输出被 MemBlock 采样的边沿。
    typedef struct {
        bit                                      valid;
        bit [`MEMBLOCK_DUT_LSQ_ENQ_SLOT_NUM-1:0] fire_mask;
        bit                                      need_alloc_nonzero;
        int unsigned                             lq_alloc;
        int unsigned                             sq_alloc;
        int unsigned                             control_reset_epoch;
        longint unsigned                         launch_sample_seq;
        longint unsigned                         target_sample_seq;
        longint unsigned                         dut_sample_seq;
    } dispatch_lsq_source_offer_t;

    // 中文伪代码：redirect monitor 只记录 DUT 实际采样到的输入投影和 sample 序号，
    // 不把该 sideband 重新包装成 recovery event。
    typedef struct {
        bit                                      valid;
        // level 保留顶层原始输入；effective_level 按 VLS 规则保存 DUT 有效值。
        bit                                      level;
        bit                                      is_vls_exception;
        bit                                      effective_level;
        bit                                      rob_flag;
        bit [`MEMBLOCK_DUT_ROB_VALUE_W-1:0]     rob_value;
        longint unsigned                         sample_seq;
        longint unsigned                         cycle;
    } dispatch_raw_redirect_anchor_t;

    typedef struct {
        bit               valid;
        bit [3:0]         satp_mode;
        bit [15:0]        satp_asid;
        bit [43:0]        satp_ppn;
        bit               satp_changed;
        bit [3:0]         vsatp_mode;
        bit [15:0]        vsatp_asid;
        bit [43:0]        vsatp_ppn;
        bit               vsatp_changed;
        bit [3:0]         hgatp_mode;
        bit [15:0]        hgatp_vmid;
        bit [43:0]        hgatp_ppn;
        bit               hgatp_changed;
        bit               priv_mxr;
        bit               priv_sum;
        bit               priv_vmxr;
        bit               priv_vsum;
        bit               priv_virt;
        // 中文注释：当前V，CSR monitor逐拍采集；当前无MPRV框架要求等于priv_virt。
        bit               priv_fence_virt;
        bit               priv_virt_changed;
        bit               priv_spvp;
        bit [1:0]         pmm_mseccfg;
        bit [1:0]         pmm_menvcfg;
        bit [1:0]         pmm_henvcfg;
        bit [1:0]         pmm_hstatus;
        bit [1:0]         pmm_senvcfg;

        bit [1:0]         priv_imode;
        bit [1:0]         priv_dmode;
        bit               hd_misalign_ld_enable;
        bit               hd_misalign_st_enable;
        bit               priv_debug;
        bit               m_pbmt_en;
        bit               h_pbmt_en;
        longint unsigned  cycle;
    } dispatch_raw_csr_t;

    // 中文注释：完整快照严格对应 DUT 的 93 个 CSR 输入，总位宽 588；transaction-only
    // TP 兼容字段不进入 payload。monitor 是唯一发布者，sequence/service 只读取。
    localparam int unsigned MEMBLOCK_CSR_FULL_PAYLOAD_BITS = 588; // 新增当前V/fenceVirt，producer与monitor同序。
    typedef struct {
        bit                                      valid;
        bit [MEMBLOCK_CSR_FULL_PAYLOAD_BITS-1:0] payload;
        longint unsigned                         sample_seq;
        time                                     sample_time;
    } memblock_csr_full_snapshot_t;

    // 中文注释：分发到 PMP/PMA 的通用 CSR 写事实。CSR monitor 在 w.valid 的
    // DUT sample 建立该值型记录；PMA/PMP model 在 request-fire 前按 sample
    // 顺序消费，保证同边沿 request 使用旧表、后续 request 使用新 generation。
    typedef struct {
        bit               valid;
        bit [11:0]        addr;
        bit [63:0]        data;
        longint unsigned  sample_seq;
        time              sample_time;
        longint unsigned  reset_epoch;
    } dispatch_raw_pma_pmp_csr_write_t;

    typedef struct {
        bit               valid;
        bit               rs1;
        bit               rs2;
        bit [49:0]        addr;
        bit [15:0]        id;
        bit               hv;
        bit               hg;
        bit               flushPipe;
        longint unsigned  sample_seq;
        time              sample_time;
        // 中文注释：raw fence 必须绑定产生它的 runtime reset epoch 与 CSR context。
        // adapter 只消费同 epoch、同 sample 已绑定的 item，避免旧 fence 删除新 entry。
        longint unsigned  reset_epoch;
        longint unsigned  lifecycle_event_seq;
        bit               context_valid;
        longint unsigned  context_reset_epoch;
        bit               priv_virt_at_sample;
        bit [15:0]        hgatp_vmid_at_sample;
        bit [3:0]         satp_mode_at_sample;
        bit [3:0]         vsatp_mode_at_sample;
        bit [3:0]         hgatp_mode_at_sample;
        longint unsigned  csr_sample_seq;
        longint unsigned  cycle;
    } dispatch_raw_sfence_t;

    // L2TLB lifecycle reason bits. A CSR change and a fence observed in the
    // same DUT sample share one event record rather than creating two barriers.
    localparam bit [1:0] MEMBLOCK_L2TLB_REASON_CSR   = 2'b01;
    localparam bit [1:0] MEMBLOCK_L2TLB_REASON_FENCE = 2'b10;
    localparam longint unsigned MEMBLOCK_L2TLB_EVENT_SEQ_NONE = 0;

    typedef enum int unsigned {
        MEMBLOCK_L2TLB_ITEM_NORMAL,
        MEMBLOCK_L2TLB_ITEM_RELEASE_STOP,
        MEMBLOCK_L2TLB_ITEM_RELEASE_FINAL_INACTIVE
    } memblock_l2tlb_release_item_kind_e;

    typedef enum int unsigned {
        MEMBLOCK_L2TLB_SAMPLE_NOT_READY,
        MEMBLOCK_L2TLB_SAMPLE_READY
    } memblock_l2tlb_sample_ready_result_e;

    typedef enum int unsigned {
        MEMBLOCK_L2TLB_SAMPLE_CONSUMED,
        MEMBLOCK_L2TLB_SAMPLE_DROPPED
    } memblock_l2tlb_transport_terminal_e;

    typedef struct {
        longint unsigned event_seq;
        bit [1:0]         reason_mask;
        longint unsigned anchor_sample_seq;
        time              sample_time;
    } memblock_l2tlb_event_record_t;

    typedef struct {
        longint unsigned sample_seq;
        dispatch_raw_csr_t payload;
        bit                 valid;
    } memblock_l2tlb_csr_history_entry_t;

    typedef struct {
        bit               valid;
        longint unsigned  sample_seq;
        time              sample_time;
        longint unsigned  reset_epoch;
        bit               priv_virt_at_sample;
        bit [15:0]        hgatp_vmid_at_sample;
        bit [3:0]         satp_mode_at_sample;
        bit [3:0]         vsatp_mode_at_sample;
        bit [3:0]         hgatp_mode_at_sample;
    } memblock_l2tlb_sfence_csr_context_t;

    // 内部被动monitor采集的真实汇总，adapter只为FOF保留成员证据；reset统一清理。
    typedef struct {
        bit valid,rob_flag;
        bit [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] rob_value;
        bit [6:0] uop_idx;
        bit [7:0] vl;
        bit [23:0] exception_vec;
        int unsigned port_id,sample_flush_epoch;
        longint unsigned sample_seq,cycle;
    } dispatch_raw_vec_merge_t;
    // 中文注释：只用于向量load停滞诊断；ALLOC冻结分配，FLOW引用同槽同代分配。
    // monitor采样入队，adapter消费；公共raw清理递增版本，阻止旧等待中样本重新入队。
    typedef struct {
        bit allocation,rob_flag;
        // 仅向量诊断：真实输入fire建立receipt，身份未知产生撤资格通知，均不算FLOW完成。
        // monitor设置，adapter消费；initialize/观测版本清理阻止旧凭据复用。
        bit request_receipt,invalid_observation,invalid_allocation,from_mab,mab_identity_valid;
        // 只在真实 LoadUnit 接收端填写，未记录来源的历史回执不可用于本地计龄。
        bit request_lane_valid,request_lane;
        longint unsigned request_sample,mab_incarnation;
        // 保留原反馈字段；vaddr/offset在唯一真实请求关联后才归一，不能用静态地址代填。
        bit [63:0] feedback_vaddr;
        bit [3:0] feedback_reg_offset;
        // MISS只保存真实handled依赖，不作为完成；A身份由同代MSHR及真实accept sample绑定。
        bit external_miss,handled_by_mshr;
        bit [3:0] mshr_id;
        bit [47:0] miss_paddr;
        longint unsigned mshr_generation,mshr_allocation_sample;
        bit [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] rob_value;
        bit [6:0] uop_idx;
        bit [7:0] pdest,elem_idx,elem_inside;
        bit [63:0] vaddr;
        bit [15:0] mask;
        bit [3:0] reg_offset;
        bit [2:0] aligned_type;
        int unsigned slot,flow_budget,sample_flush_epoch;
        longint unsigned generation,allocation_sample,sample_seq,observation_version;
    } dispatch_raw_vec_flow_t;
    dispatch_raw_vec_flow_t raw_vec_flow_q[$];
    longint unsigned vector_flow_observation_version=1;
    // 仅诊断的固定16槽有效性摘要；observer每拍发布，停采/clear/reset撤销，不补建已有槽。
    typedef struct packed {
        bit valid,rob_flag;
        bit [7:0] rob_value,pdest;
        bit [6:0] uop_idx;
        longint unsigned generation,allocation_sample;
    } vector_merge_validity_t;
    typedef struct packed {
        bit valid;
        bit [47:0] line_addr;
        longint unsigned generation,allocation_sample;
    } vector_mshr_validity_t;
    typedef struct packed {
        bit valid;
        bit [3:0] source;
        bit [47:0] line_addr;
        longint unsigned accept_sample,mshr_generation,mshr_allocation_sample,raw_version;
    } vector_external_a_t;
    // 被动观察MissQueue入队侧、实际深度2 L1D->L2 A FIFO及出队头；不驱动RTL。
    typedef struct packed {
        bit valid;
        logic internal_valid,internal_ready;
        logic [3:0] internal_opcode;
        logic [5:0] internal_source;
        logic [2:0] internal_size;
        logic [1:0] internal_param,internal_alias;
        logic [47:0] internal_address;
        logic external_valid,external_ready,fifo_full;
        logic [2:0] external_opcode,external_size;
        logic [5:0] external_source;
        logic [1:0] external_param,external_alias;
        logic [47:0] external_address;
        logic [15:0] acquire_pending,acquire_valid;
        longint unsigned sample_seq,raw_version,reset_epoch,owner_generation;
    } vector_pre_a_hardware_t;
    vector_pre_a_hardware_t vector_pre_a_hardware='0;
    // 只供混合向量watchdog读取的当前标量MAB低分片MISS；无历史表，不改标量context。
    typedef struct packed {
        bit valid,has_miss,rob_flag,isvec,cur_ptr,uncache,exception;
        bit [7:0] rob_value;
        bit [2:0] state;
        bit [63:0] original_vaddr,miss_vaddr;
        bit [47:0] paddr;
        bit [3:0] mshr_id;
        longint unsigned mshr_generation,mshr_allocation_sample,sample_seq,raw_version,reset_epoch;
    } vector_scalar_mab_observation_t;
    vector_scalar_mab_observation_t vector_scalar_mab;
    // 仅向量诊断：MISS当时的只读软件归属，reader设置；不拥有ROB/LQ或执行状态。
    typedef struct packed {
        bit valid;
        int unsigned uid,dynamic_epoch,issue_epoch,instance_flush_epoch,activation_flush_epoch;
    } vector_scalar_cache_owner_t;
    // 严格采集域门控：真实capture/observe置1，停采及资格撤销不清；全表reset清。
    // 为1时禁止退回旧瞬态MAB证明，避免poison被旧raw绕过；不代表执行进展。
    bit vector_scalar_mab_tracking=0;
    // 唯一标量MAB当前分片占用：observer经真实admission建立，publish复制。
    // tracked保留占用，poisoned锁拒绝到新admission/reset；pending只由真实request fire建立。
    // cur_ptr区分低/高段，分片切换清segment-local字段；首MISS固定MSHR身份。
    typedef struct packed {
        bit tracked,poisoned,has_miss,pending,request_seen,cur_ptr,rob_flag;
        bit [7:0] rob_value,pdest;
        bit [6:0] hw_uop_idx;
        bit [49:0] original_address,request_vaddr;
        bit [63:0] original_vaddr,request_fullva;
        bit [15:0] request_mask;
        vector_scalar_cache_owner_t owner;
        int unsigned sample_flush_epoch;
        longint unsigned incarnation,raw_version,reset_epoch,sample_seq;
        longint unsigned admission_sample,request_sample,first_miss_sample;
        bit [3:0] mshr_id;
        bit [47:0] paddr;
        longint unsigned mshr_generation,mshr_allocation_sample;
    } vector_scalar_mab_lifecycle_t;
    vector_scalar_mab_lifecycle_t vector_scalar_mab_lifecycle;
    // 真实MISS与连续Replay槽的诊断身份。新MISS建立，锁槽失效/reset/停采撤销。
    // valid保留真实MISS身份（含待注册），replay_matched才表示本拍严格物理匹配。
    // 待注册也必须提前封存响应；consumer仍须replay_matched，incarnation不由持续QUEUED刷新。
    typedef struct packed {
        bit valid,replay_matched,rob_flag,lq_flag;
        bit [7:0] rob_value;
        bit [6:0] lq_value,replay_slot;
        bit [3:0] mshr_id;
        bit [47:0] paddr;
        vector_scalar_cache_owner_t owner;
        int unsigned sample_flush_epoch;
        longint unsigned incarnation,miss_sample,mshr_generation,mshr_allocation_sample;
        longint unsigned sample_seq,raw_version,reset_epoch;
    } vector_scalar_replay_observation_t;
    // V2物理Replay容量独立于LQ；只读connect固定72槽，不提供运行期覆盖参数。
    localparam int VECTOR_SCALAR_REPLAY_SIZE=72;
    vector_scalar_replay_observation_t vector_scalar_replay[`MEMBLOCK_DUT_LQ_SIZE];
    longint unsigned vector_scalar_replay_sample=0;
    bit vector_scalar_lq_head_valid,vector_scalar_lq_head_flag;
    bit [6:0] vector_scalar_lq_head_value;
    // 固定两lane因果阻塞摘要：与Merge身份同拍冻结，当前失效覆盖旧值，不保留可回退历史。
    typedef struct packed {
        bit valid,held_rob_flag,rob_flag;
        bit [7:0] held_rob_value,rob_value,pdest;
        bit [6:0] held_uop_idx,uop_idx;
        bit [3:0] slot;
        longint unsigned generation,allocation_sample,sample_seq,raw_version;
    } vector_lane_blocker_t;
    vector_lane_blocker_t vector_lane_blocker[2];
    // 与blocker同组发布的ordered stop2许可，独立于身份比较；离开stop2即撤销。
    // observer唯一置位，停采/reset/raw clear及新ALLOC清零，不影响原FLOW基线。
    bit [1:0] vector_lane_ordered_wait;

    // 内部DATA当前仍在ordered stop2的凭据，独立于是否有新请求占据发送端。
    // observer按两lane冻结/发布；失效、换owner、新ALLOC、停采/reset/raw clear撤销。
    // 唯一消费者是partial宏诊断；不代表FLOW、WB、释放或其它执行进展。
    typedef struct packed {
        bit valid,rob_flag;
        bit [7:0] rob_value,pdest;
        bit [6:0] uop_idx;
        bit [3:0] slot;
        longint unsigned generation,allocation_sample,sample_seq,raw_version;
    } vector_ordered_internal_wait_t;
    vector_ordered_internal_wait_t vector_ordered_internal_wait[2];

    // 向量MAB物理owner：admission建立，Merge正式分配解释软件DATA下标，不能用硬件uopIdx代替。
    // incarnation隔离同ROB/同槽复用；raw/reset及分配代次随reset/停采/新分配撤资格。
    typedef struct packed {
        bit valid,rob_flag;
        bit [7:0] rob_value,pdest,elem_idx,elem_inside;
        bit [6:0] uop_idx,hw_uop_idx;
        bit [3:0] slot;
        bit [49:0] vaddr;
        bit [63:0] fullva;
        longint unsigned merge_generation,allocation_sample,incarnation,raw_version,reset_epoch;
    } vector_mab_owner_t;
    // 仅向量诊断：真实MAB valid1/ready0建立的同占用反压事实；不是admission或执行进展。
    // observer维护固定16槽，holder释放/换代/reset及waiter Merge重用清除；诊断只读。
    typedef struct packed {
        bit valid;
        // waiter.valid仅表示反压payload可由正式Merge解码；incarnation关联holder，不代表waiter入MAB。
        vector_mab_owner_t waiter,holder;
        // blocked_sample只记录首次真实反压；sample_seq仅发布水位，重复反压/刷新不计进展。
        longint unsigned blocked_sample,sample_seq;
    } vector_mab_blocked_request_t;
    vector_mab_blocked_request_t vector_mab_blocked_request[16];
    // 每lane最后真实ordered元素fire凭据；observer设置/撤销，不产生预算或完成事件。
    typedef struct packed {
        bit valid,rob_flag;
        bit [7:0] rob_value,pdest,elem_idx,elem_inside;
        bit [6:0] uop_idx,hw_uop_idx;
        bit [3:0] slot;
        bit [63:0] vaddr;
        bit [15:0] mask;
        longint unsigned merge_generation,allocation_sample,raw_version,sample_seq;
    } vector_ordered_element_t;
    vector_ordered_element_t vector_ordered_element[2];
    // 宏诊断的真实ordered接受历史：observer按原lane/正式Merge槽保存，不能被其他槽握手覆盖。
    // 同槽新元素、分配失代、取消、停采和raw版本/reset失效均撤销；仅提供事实，不代表FLOW/WB。
    vector_ordered_element_t vector_ordered_element_by_slot[2][16];
    // 唯一MAB当前part/attempt/最后handled MISS；同part重试保留证明，不计进展。
    // poisoned在part生命周期内保持拒绝，part/owner更换后才建新记录；两part独立证明。
    typedef struct packed {
        bit valid,has_miss,poisoned,pending,cur_ptr,request_seen;
        vector_mab_owner_t owner;
        longint unsigned part_generation,sample_seq,request_sample,first_request_sample;
        longint unsigned miss_sample,first_miss_sample,mshr_generation,mshr_allocation_sample;
        bit [49:0] request_vaddr;
        bit [63:0] request_fullva;
        bit [15:0] request_mask;
        bit [47:0] miss_paddr;
        bit [3:0] mshr_id;
    } vector_mab_observation_t;
    vector_mab_observation_t vector_mab;
    // lane/macro共用首次外部响应封存；observer同context发布不得覆盖，冲突后持续poisoned。
    // 只供诊断读取，不拥有RTL队列、软件flow或资源；新owner/part/raw/reset才清除。
    typedef struct packed {
        bit valid,poisoned;
        int unsigned uid,dynamic_epoch,replay_seq;
        longint unsigned incarnation,part_generation,raw_version;
        bit [3:0] source;
        bit [47:0] line_addr;
        longint unsigned mshr_generation,mshr_allocation_sample,a_accept_sample;
        longint unsigned token,source_generation,reset_epoch,owner_generation;
    } vector_mab_binding_t;
    vector_mab_binding_t vector_mab_binding;

    // 只读的全局Merge阈值反压原因；observer冻结/发布，失效、停采及raw clear清除。
    // valid只代表本lane自身两级空闲但被真实threshold挡住，不代表可跳过超时。
    typedef struct packed {
        bit valid,held_rob_flag,head_rob_flag;
        bit [7:0] held_rob_value,head_rob_value;
        bit [6:0] held_uop_idx,head_uop_idx;
        bit [8:0] held_fuop;
        longint unsigned sample_seq,raw_version;
    } vector_lane_merge_pressure_t;
    vector_lane_merge_pressure_t vector_lane_merge_pressure[2];
    // 同lane splitBuffer被ordered头占用时的内部外部等待摘要；只由observer严格发布。
    // valid表示pipeline为空且threshold指向同一已知ordered owner，并满足：
    // skid_blocked=0时skid为空；skid_blocked=1时skid满且输出被该splitBuffer挡住。
    // 摘要不表示进展，不授予跳过超时的许可；skid身份供consumer做ROB/uop顺序复核。
    typedef struct packed {
        bit valid,held_rob_flag,head_rob_flag;
        bit [7:0] held_rob_value,head_rob_value,pdest;
        bit [6:0] held_uop_idx,head_uop_idx;
        bit [8:0] held_fuop;
        bit [3:0] slot;
        bit skid_blocked,skid_rob_flag;
        bit [7:0] skid_rob_value;
        bit [6:0] skid_uop_idx;
        longint unsigned generation,allocation_sample,sample_seq,raw_version;
    } vector_lane_internal_merge_pressure_t;
    vector_lane_internal_merge_pressure_t vector_lane_internal_merge_pressure[2];
    // 只读 forward-store 等待快照：只由 observer 在同一 sample anchor 后发布。
    // 任何字段 X/Z 或身份不完整时保持全零，不授予等待资格。
    typedef struct packed {
        bit valid;
        bit lq_flag;
        bit [6:0] lq_value;
        bit rob_flag;
        bit [7:0] rob_value;
        bit [6:0] replay_slot;
        bit block_sq_flag;
        bit [6:0] block_sq_value;
        bit block_allocated,block_committed,block_addrvalid,block_datavalid;
        bit block_completed,block_unaligned,block_isvec,block_vec_mb_commit;
        bit block_mmio,block_nc,block_cross16,block_has_exception,block_wait_store_s2;
        bit block_st_data_ready,block_st_data_ready_reg,block_rob_flag;
        bit [7:0] block_rob_value;
        bit sq_deq_flag;
        bit [6:0] sq_deq_value;
        bit sq_enq_flag;
        bit [6:0] sq_enq_value;
        bit sq_data_ready_flag;
        bit [6:0] sq_data_ready_value;
        bit deq_allocated,deq_committed,deq_addrvalid,deq_datavalid,deq_completed;
        bit deq_unaligned,deq_isvec,deq_vec_mb_commit,deq_mmio,deq_nc,deq_cross16;
        bit deq_has_exception,deq_wait_store_s2,deq_st_data_ready,deq_st_data_ready_reg;
        bit sb_full,sb_all_blocked,sb_all_mshr_matched;
        bit [15:0] sb_valid_mask,sb_inflight_mask,sb_sameblock_mask;
        bit [15:0][41:0] sb_ptag;
        bit [15:0] mshr_valid_mask,mshr_waiting_grant_mask,mshr_store_mask;
        bit [15:0] inflight_mshr_mask;
        bit [15:0][47:0] mshr_line_addr;
        bit [15:0][63:0] mshr_generation;
        bit [15:0][63:0] mshr_allocation_sample;
        longint unsigned sample_seq,raw_version;
    } vector_forward_store_wait_t;
    // 唯一 SBuffer/MSHR 逐项匹配实现；monitor decode 调用一次，driver 只消费结果。
    function bit sb_entries_match_mshrs(
        input bit [15:0] sb_valid_mask,
        input bit [15:0] sb_inflight_mask,
        input bit [15:0] sb_sameblock_mask,
        input bit [15:0][41:0] sb_ptag,
        input bit [15:0] mshr_valid_mask,
        input bit [15:0] mshr_store_mask,
        input bit [15:0] mshr_waiting_grant_mask,
        input bit [15:0][47:0] mshr_line_addr,
        output bit [15:0] inflight_mshr_mask);
        bit matched;
        inflight_mshr_mask='0;
        if(sb_valid_mask!=16'hffff) return 0;
        for(int unsigned s=0;s<16;s++) begin
            if(!sb_inflight_mask[s] && !sb_sameblock_mask[s]) return 0;
            if(sb_inflight_mask[s] && sb_sameblock_mask[s]) return 0;
        end
        for(int unsigned s=0;s<16;s++) begin
            if(!sb_inflight_mask[s]) continue;
            matched=0;
            for(int unsigned m=0;m<16;m++) begin
                if(mshr_valid_mask[m] && mshr_store_mask[m] &&
                   mshr_waiting_grant_mask[m] &&
                   mshr_line_addr[m][47:6]==sb_ptag[s]) begin
                    inflight_mshr_mask[m]=1'b1;
                    matched=1;
                end
            end
            if(!matched) begin inflight_mshr_mask='0;return 0;end
        end
        for(int unsigned s=0;s<16;s++) begin
            if(!sb_sameblock_mask[s]) continue;
            matched=0;
            for(int unsigned j=0;j<16;j++) begin
                if(!sb_inflight_mask[j] || sb_ptag[j]!=sb_ptag[s]) continue;
                for(int unsigned m=0;m<16;m++)
                    if(inflight_mshr_mask[m] && mshr_line_addr[m][47:6]==sb_ptag[s])
                        matched=1;
            end
            if(!matched) begin inflight_mshr_mask='0;return 0;end
        end
        if(inflight_mshr_mask==0) return 0;
        for(int unsigned m=0;m<16;m++) begin
            if(!inflight_mshr_mask[m]) continue;
            matched=0;
            for(int unsigned s=0;s<16;s++)
                if(sb_inflight_mask[s] && mshr_line_addr[m][47:6]==sb_ptag[s])
                    matched=1;
            if(!matched) begin inflight_mshr_mask='0;return 0;end
        end
        return 1;
    endfunction
    vector_forward_store_wait_t vector_forward_store_wait='0;
    // 队头 C_FF 的直接 SQ 依赖。仅在相邻采样之间核对实际出队。
    typedef struct packed {
        bit valid,lq_flag,rob_flag,block_rob_flag,block_sq_flag,deq_flag,enq_flag;
        bit block_cross16;
        bit [6:0] lq_value,replay_slot,block_sq_value,deq_value,enq_value;
        bit [7:0] rob_value,block_rob_value;
        bit [1:0] deq_count;
        longint unsigned sample_seq,raw_version;
    } vector_forward_sq_t;
    vector_forward_sq_t vector_forward_sq='0;
    // 仅新增normal/global和独立Vector MAB诊断读取：冻结即撤旧代，完整新分配发布后才清对应位。
    // 原ordered/FOF/FLOW资格不读这些标记；不修改执行、资源或标量状态。
    bit [15:0] vector_diag_merge_revoked='0,vector_diag_mshr_revoked='0;
    bit vector_diag_freeze_valid=0;
    realtime vector_diag_freeze_realtime=0.0;
    longint unsigned vector_diag_freeze_version=0;
    // 两端都在本包读取realtime，避免调用者timeunit及整数时间舍入差异。
    function void record_normal_wait_freeze();
        vector_diag_freeze_realtime=$realtime;
        vector_diag_freeze_version=vector_flow_observation_version;
        vector_diag_freeze_valid=1;
    endfunction
    function bit normal_wait_freeze_current();
        return vector_diag_freeze_valid && vector_diag_freeze_realtime==$realtime &&
            vector_diag_freeze_version==vector_flow_observation_version;
    endfunction

    // 容量拒绝只作向量诊断：monitor按同边沿真实s2拒绝建立，元素/槽换代或停采撤销。
    // 不进入raw执行事件；冻结只撤已失效资格，完整发布才授新资格，未知占用不能当满载。
    typedef struct packed {
        logic valid,fire,isvec,is_fof,from_mab,tlb_miss,rob_flag;
        logic [7:0] rob_value,pdest,elem,inside_idx;
        logic [3:0] slot,offset;
        logic [63:0] vaddr;
        logic [15:0] mask;
        logic [2:0] aligned_type;
        logic cache_valid,real_miss,no_mshr,ready,cancel,kill,btot,wbq;
        logic [3:0] tag_errors;
        logic [47:0] paddr;
    } vector_capacity_pipe_sample_t;
    typedef struct packed {
        bit valid,rob_flag,is_fof;
        bit [7:0] rob_value,pdest,elem,inside_idx;
        bit [6:0] uop_idx;
        bit [3:0] slot,offset;
        bit [63:0] vaddr;
        bit [47:0] paddr;
        bit [15:0] mask;
        bit [2:0] aligned_type;
        int unsigned flush_epoch;
        longint unsigned generation,allocation_sample,raw_version,reject_sample,sample_seq;
    } vector_capacity_reject_t;
    vector_capacity_reject_t vector_capacity_reject[16];
    // 标量重试 s2 的专用冻结字段，仅用于向量 ready 计龄。
    typedef struct packed {
        logic is_replay,lq_flag,uncached,exception,misalign,prefetch;
        logic [6:0] lq_value,slot;
        logic [3:0] trigger_action;
    } vector_scalar_capacity_s2_t;
    // 由 observer 每拍覆盖，只证明本拍队首容量拒绝，跨拍、换代或停采即失效。
    typedef struct packed {
        bit valid,rob_flag,lq_flag;
        bit [7:0] rob_value;
        bit [6:0] lq_value,replay_slot;
        bit [47:0] paddr;
        vector_scalar_cache_owner_t owner;
        int unsigned flush_epoch;
        longint unsigned sample_seq,raw_version,reset_epoch;
    } vector_scalar_capacity_reject_t;
    vector_scalar_capacity_reject_t vector_scalar_capacity_reject='0;
    bit vector_capacity_full=0;
    // 仅混合等待使用，任何非全满采样都撤销本轮的拒绝资格。
    bit [15:0] vector_mixed_reject_live=0;
    // 消费者经包函数读取当前发布值；该兼容读法已通过负例，历史观测矛盾原因尚未证实。
    function bit vector_capacity_is_full();
        return vector_capacity_full;
    endfunction
    bit [15:0] vector_capacity_waiting_grant='0;
    longint unsigned vector_capacity_sample=0;

    vector_merge_validity_t vector_merge_validity[16];
    vector_mshr_validity_t vector_mshr_validity[16];
    vector_external_a_t vector_external_a[16];
    // 中文注释：MissQueue到A缓冲的真实接受凭据，与外A分域；observer唯一发布。
    // 同MSHR换代/释放及停采/raw/reset清零；仅宏watchdog消费一次诊断进展，不表示完成。
    vector_external_a_t vector_internal_a[16];
    longint unsigned vector_latest_internal_a_sample=0;
    bit vector_external_capture_valid=0;
    longint unsigned vector_external_capture_sample=0,vector_external_validity_version=1;
    // 只撤销诊断资格，不触碰RTL执行事实；即使没有新raw也不能沿用旧证明。
    function void invalidate_vector_external_observation();
        vector_external_capture_valid=0;vector_external_validity_version++;
        vector_pre_a_hardware='0;
        vector_mixed_reject_live='0;vector_capacity_full=0;vector_capacity_waiting_grant='0;vector_capacity_sample=0;
        foreach(vector_capacity_reject[i]) vector_capacity_reject[i]='0;
        vector_scalar_capacity_reject='0;
        vector_latest_internal_a_sample=0;
        vector_scalar_mab='0;vector_scalar_mab_lifecycle='0;vector_mab='0;vector_mab_binding='0;
        foreach(vector_mab_blocked_request[i]) vector_mab_blocked_request[i]='0;
        foreach(vector_scalar_replay[i]) vector_scalar_replay[i]='0;
        vector_scalar_replay_sample=0;vector_scalar_lq_head_valid=0;
        foreach(vector_ordered_element[i]) vector_ordered_element[i]='0;
        foreach(vector_ordered_element_by_slot[i,j]) vector_ordered_element_by_slot[i][j]='0;
        vector_lane_ordered_wait='0;
        vector_diag_merge_revoked='0;vector_diag_mshr_revoked='0;
        vector_diag_freeze_valid=0;vector_diag_freeze_realtime=0.0;vector_diag_freeze_version=0;
        foreach(vector_lane_merge_pressure[i]) vector_lane_merge_pressure[i]='0;
        foreach(vector_lane_internal_merge_pressure[i]) vector_lane_internal_merge_pressure[i]='0;
        vector_forward_store_wait='0;
        vector_forward_sq='0;
        foreach(vector_lane_blocker[i]) vector_lane_blocker[i]='0;
        foreach(vector_ordered_internal_wait[i]) vector_ordered_internal_wait[i]='0;
        foreach(vector_merge_validity[i]) begin
            vector_merge_validity[i]='0;vector_mshr_validity[i]='0;vector_external_a[i]='0;vector_internal_a[i]='0;
        end
    endfunction
    // 中文注释：新lane诊断通过同一包函数读取采集水位，保持跨class消费者一致。
    function bit vector_lane_capture_current(input longint unsigned sample_seq);
        return vector_external_capture_valid && vector_external_capture_sample<=sample_seq &&
            sample_seq-vector_external_capture_sample<=1;
    endfunction
    // producer每个真实采样边界发布排空水位，恢复保护只读，不拥有任何执行状态。
    longint unsigned vector_wb_capture_sample=0,vector_feedback_capture_sample=0,vector_merge_capture_sample=0;
    dispatch_raw_vec_merge_t raw_vec_merge_q[$];
    dispatch_raw_vec_wb_t      raw_vec_wb_q[$];
    dispatch_raw_int_wb_t      raw_int_wb_q[$];
    dispatch_raw_iq_feedback_t raw_iq_feedback_q[$];
    dispatch_raw_ctrl_t        raw_ctrl_q[$];
    // ctrl raw 已完成 semantic conversion、但尚未完成 LSQ owner apply 的持久 FIFO。
    // 不能放在一次 service task 的 automatic queue 中，否则 resync warning 后会丢失。
    dispatch_raw_ctrl_t        deferred_raw_ctrl_q[$];
    dispatch_raw_cancel_snapshot_t raw_cancel_snapshot_q[$];
    dispatch_lsq_source_offer_t    lsq_source_offer_q[$];
    bit                            lsq_source_offer_publish_en = 1'b0;
    // driver 首次发布后逐拍连续；即使 FIFO 已被消费为空，也不能漏拍或重拍。
    // clear_lsq_source_offers/reset 清除本代覆盖窗口，停止发布后不再要求新拍。
    longint unsigned               lsq_source_offer_first_sample_seq;
    longint unsigned               lsq_source_offer_last_sample_seq;
    int unsigned                   lsq_source_offer_reset_epoch;
    dispatch_raw_redirect_anchor_t raw_redirect_anchor_q[$];
    dispatch_raw_sfence_t      raw_sfence_q[$];
    // 中文注释：generic CSR 写只由 CSR monitor 追加、由 common_data 的
    // 持续 sample service 在 capture+2 成熟后按前缀消费，不依赖 request。
    dispatch_raw_pma_pmp_csr_write_t raw_pma_pmp_csr_write_q[$];
    // 中文注释：CSR monitor 每个 DUT sample 发布一份短生命周期 context。
    // 同拍 fence 先到时 raw 留在 FIFO 等待绑定；下拍仍未绑定即为 monitor 时序错误。
    memblock_l2tlb_sfence_csr_context_t l2tlb_sfence_csr_context;
    dispatch_raw_csr_t         latest_raw_csr;
    bit                        latest_raw_csr_valid;
    int unsigned               latest_raw_csr_seq;
    // 中文注释：CSR monitor独立发布的post-reset runtime latest视图。
    // payload变化时序号单调递增；clear semantic raw queue和DUT reset均不清该公共快照。
    dispatch_raw_csr_t         runtime_csr_snapshot;
    bit                        runtime_csr_snapshot_valid;
    int unsigned               runtime_csr_snapshot_seq;
    memblock_csr_full_snapshot_t csr_full_snapshot;
    // 中文注释：CSR changed或sfence monitor事件的non-destructive history。
    // producer只追加/合并，唯一response owner按连续cursor回收前缀。
    longint unsigned raw_pma_pmp_csr_write_revision = 1;
    // 当前 reset epoch 已捕获的 generic write 总数；producer push 递增，reset 清零。
    // completion 与 consumer applied count 对照，避免最后一笔未捕获/未成熟时提前释放。
    longint unsigned raw_pma_pmp_csr_write_produced_count = 0;
    localparam longint unsigned MEMBLOCK_PMA_PMP_MAX_U64 = 64'hffff_ffff_ffff_ffff;
    longint unsigned           l2tlb_flush_event_seq;
    time                       l2tlb_flush_sample_time;
    bit                        l2tlb_flush_event_valid;
    bit [1:0]                   l2tlb_flush_event_reason_mask;
    longint unsigned            last_allocated_l2tlb_event_seq;
    memblock_l2tlb_event_record_t l2tlb_flush_event_history[$];
    longint unsigned            response_owner_event_cursor;
    longint unsigned            lifecycle_event_published_seq;
    longint unsigned            sample_producer_active_seq;
    bit [1:0]                    sample_producer_done_mask;
    bit [1:0]                    sample_producer_reason_mask;
    bit                          dispatch_l2tlb_lookup_active = 1'b0;
    bit                          l2tlb_sample_anchor_valid;
    longint unsigned           dut_sample_seq;
    longint unsigned           dut_sample_time;
    bit                        dut_sample_time_valid;
    longint unsigned            csr_history_published_seq;
    memblock_l2tlb_csr_history_entry_t l2tlb_csr_history[0:2];

    function dispatch_raw_int_wb_t make_empty_raw_int_wb();
        dispatch_raw_int_wb_t item;
        item.valid                       = 1'b0;
        item.source_kind                 = MEMBLOCK_INT_WB_SOURCE_INVALID;
        item.port_id                     = 0;
        item.sample_flush_epoch          = 0;
        item.key_needs_state_lookup      = 1'b0;
        item.rob_value_only_without_flag = 1'b0;
        item.rob_valid                   = 1'b0;
        item.rob_flag                    = 1'b0;
        item.rob_value                   = '0;
        item.lq_valid                    = 1'b0;
        item.lq_flag                     = 1'b0;
        item.lq_value                    = '0;
        item.sq_valid                    = 1'b0;
        item.sq_flag                     = 1'b0;
        item.sq_value                    = '0;
        item.replay_inst_valid           = 1'b0;
        item.flush_pipe_valid            = 1'b0;
        item.trigger_valid               = 1'b0;
        item.replay_inst                 = 1'b0;
        item.flush_pipe                  = 1'b0;
        item.trigger                     = 4'hf;
        item.debug_is_mmio                = 1'b0;
        item.debug_is_ncio                = 1'b0;
        item.exception_vec               = '0;
        item.cycle                       = 0;
        return item;
    endfunction:make_empty_raw_int_wb

    function dispatch_raw_iq_feedback_t make_empty_raw_iq_feedback();
        dispatch_raw_iq_feedback_t item;
        item.valid           = 1'b0;
        item.port_id         = 0;
        item.is_sta          = 1'b0;
        item.is_std          = 1'b0;
        item.rob_valid       = 1'b0;
        item.rob_flag        = 1'b0;
        item.rob_value       = '0;
        item.lq_valid        = 1'b0;
        item.lq_flag         = 1'b0;
        item.lq_value        = '0;
        item.sq_valid        = 1'b0;
        item.sq_flag         = 1'b0;
        item.sq_value        = '0;
        item.hit             = 1'b0;
        item.flush_state     = 1'b0;
        item.source_type     = '0;
        item.vector_feedback = 1'b0;
        item.sample_seq=0; item.sample_flush_epoch=0;
        item.is_vec_part_replay=0; item.vec_replay_mask=0; item.vec_replay_mb_idx=0;
        item.cycle           = 0;
        return item;
    endfunction:make_empty_raw_iq_feedback

    function dispatch_raw_ctrl_t make_empty_raw_ctrl();
        dispatch_raw_ctrl_t item;
        item.valid                      = 1'b0;
        item.lq_deq                     = '0;
        item.deq_sample_seq=0; item.sq_capture_start_valid=0;
        item.sq_capture_start_flag=0; item.sq_capture_start_value=0;
        item.sq_deq                     = '0;
        item.lq_deq_ptr_flag            = 1'b0;
        item.lq_deq_ptr_value           = '0;
        item.sq_deq_ptr_valid           = 1'b0;
        item.sq_deq_ptr_flag            = 1'b0;
        item.sq_deq_ptr_value           = '0;
        item.load_mmio_valid            = '0;
        item.load_mmio_rob_value        = '0;
        item.store_mmio_valid           = 1'b0;
        item.store_mmio_rob_value       = '0;
        item.mmio_flush_epoch           = 0;
        item.mmio_sample_seq            = 0;
        item.memory_violation_valid     = 1'b0;
        item.memory_violation_rob_valid = 1'b0;
        item.memory_violation_rob_flag  = 1'b0;
        item.memory_violation_rob_value = '0;
        item.memory_violation_ftq_flag  = 1'b0;
        item.memory_violation_ftq_value = '0;
        item.memory_violation_ftq_offset = '0;
        item.memory_violation_is_rvc    = 1'b0;
        item.memory_violation_target    = '0;
        item.memory_violation_level     = 1'b0;
        item.rollback_diag_valid        = 1'b0;
        item.rollback_diag_complete     = 1'b0;
        item.rollback_candidate_known   = '0;
        item.rollback_candidate_valid   = '0;
        item.rollback_candidate_rob_flag = '0;
        item.rollback_candidate_rob_value = '0;
        item.rollback_candidate_level  = '0;
        item.rollback_winner_known     = '0;
        item.rollback_winner           = '0;
        item.rollback_lu_reason_known  = '0;
        item.rollback_lu_vp_match_fail = '0;
        item.rollback_lu_ldld_resp_valid = '0;
        item.rollback_lu_rep_frm_fetch = '0;
        item.rollback_lu_ldld_rep_inst = '0;
        item.rollback_lu_frm_mis_flush = '0;
        item.rollback_uncache_can_allocate = '0;
        item.rollback_uncache_known    = '0;
        item.rollback_raw_store_known  = '0;
        item.rollback_raw_store_valid  = '0;
        item.rollback_raw_store_payload_known = '0;
        item.rollback_raw_store_rob_flag = '0;
        item.rollback_raw_store_rob_value = '0;
        item.rollback_raw_store_paddr  = '0;
        item.rollback_raw_store_mask   = '0;
        item.sb_is_empty                 = 1'b0;
        item.sb_is_empty_observation_seq = 0;
        item.cycle                      = 0;
        return item;
    endfunction:make_empty_raw_ctrl

    function void clear_rollback_provenance_cache();
        rollback_provenance_cache.delete();
    endfunction:clear_rollback_provenance_cache

    function bit rollback_provenance_payload_equal(
        input dispatch_raw_ctrl_t lhs,
        input dispatch_raw_ctrl_t rhs
    );
        return lhs.rollback_diag_valid == rhs.rollback_diag_valid &&
               lhs.rollback_diag_complete == rhs.rollback_diag_complete &&
               lhs.rollback_candidate_known == rhs.rollback_candidate_known &&
               lhs.rollback_candidate_valid == rhs.rollback_candidate_valid &&
               lhs.rollback_candidate_rob_flag == rhs.rollback_candidate_rob_flag &&
               lhs.rollback_candidate_rob_value == rhs.rollback_candidate_rob_value &&
               lhs.rollback_candidate_level == rhs.rollback_candidate_level &&
               lhs.rollback_winner_known == rhs.rollback_winner_known &&
               lhs.rollback_winner == rhs.rollback_winner &&
               lhs.rollback_lu_reason_known == rhs.rollback_lu_reason_known &&
               lhs.rollback_lu_vp_match_fail == rhs.rollback_lu_vp_match_fail &&
               lhs.rollback_lu_ldld_resp_valid == rhs.rollback_lu_ldld_resp_valid &&
               lhs.rollback_lu_rep_frm_fetch == rhs.rollback_lu_rep_frm_fetch &&
               lhs.rollback_lu_ldld_rep_inst == rhs.rollback_lu_ldld_rep_inst &&
               lhs.rollback_lu_frm_mis_flush == rhs.rollback_lu_frm_mis_flush &&
               lhs.rollback_uncache_known == rhs.rollback_uncache_known &&
               lhs.rollback_uncache_can_allocate == rhs.rollback_uncache_can_allocate &&
               lhs.rollback_raw_store_known == rhs.rollback_raw_store_known &&
               lhs.rollback_raw_store_valid == rhs.rollback_raw_store_valid &&
               lhs.rollback_raw_store_payload_known == rhs.rollback_raw_store_payload_known &&
               lhs.rollback_raw_store_rob_flag == rhs.rollback_raw_store_rob_flag &&
               lhs.rollback_raw_store_rob_value == rhs.rollback_raw_store_rob_value &&
               lhs.rollback_raw_store_paddr == rhs.rollback_raw_store_paddr &&
               lhs.rollback_raw_store_mask == rhs.rollback_raw_store_mask;
    endfunction:rollback_provenance_payload_equal

    function void cache_rollback_input_provenance(
        input dispatch_raw_ctrl_t snapshot,
        input longint unsigned sample_seq
    );
        memblock_rollback_provenance_cache_entry_t entry;

        if (!snapshot.rollback_diag_valid || !snapshot.rollback_diag_complete ||
            !snapshot.memory_violation_valid ||
            !snapshot.memory_violation_rob_valid || sample_seq == 0) begin
            `uvm_fatal("ROLLBACK_PROVENANCE",
                       "attempted to cache incomplete rollback input provenance")
        end
        while (rollback_provenance_cache.size() != 0 &&
               sample_seq > rollback_provenance_cache[0].sample_seq +
                            MEMBLOCK_ROLLBACK_PROVENANCE_MAX_AGE) begin
            rollback_provenance_cache.pop_front();
        end
        entry.valid = 1'b1;
        entry.sample_seq = sample_seq;
        entry.snapshot = snapshot;
        rollback_provenance_cache.push_back(entry);
    endfunction:cache_rollback_input_provenance

    function bit resolve_rollback_output_provenance(
        input bit rob_flag,
        input bit [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] rob_value,
        input bit level,
        input longint unsigned output_sample_seq,
        output dispatch_raw_ctrl_t snapshot,
        output longint unsigned input_sample_seq,
        output bit conflicting
    );
        int selected_idx;

        snapshot = make_empty_raw_ctrl();
        input_sample_seq = 0;
        conflicting = 1'b0;
        selected_idx = -1;
        while (rollback_provenance_cache.size() != 0 &&
               output_sample_seq > rollback_provenance_cache[0].sample_seq +
                                   MEMBLOCK_ROLLBACK_PROVENANCE_MAX_AGE) begin
            rollback_provenance_cache.pop_front();
        end
        foreach (rollback_provenance_cache[idx]) begin
            // 中文注释：V2顶层仲裁为同拍组合输出；历史保存上界不是输出延迟容差。
            // 只比较本拍同身份的重复证明，不能把不同拍的合法winner变化归为冲突。
            if (!rollback_provenance_cache[idx].valid ||
                rollback_provenance_cache[idx].sample_seq != output_sample_seq ||
                rollback_provenance_cache[idx].snapshot.memory_violation_rob_flag != rob_flag ||
                rollback_provenance_cache[idx].snapshot.memory_violation_rob_value != rob_value ||
                rollback_provenance_cache[idx].snapshot.memory_violation_level != level) begin
                continue;
            end
            if (selected_idx >= 0 &&
                !rollback_provenance_payload_equal(
                    rollback_provenance_cache[selected_idx].snapshot,
                    rollback_provenance_cache[idx].snapshot)) begin
                conflicting = 1'b1;
                return 1'b0;
            end
            selected_idx = idx;
        end
        if (selected_idx < 0) begin
            return 1'b0;
        end
        snapshot = rollback_provenance_cache[selected_idx].snapshot;
        input_sample_seq = rollback_provenance_cache[selected_idx].sample_seq;
        return 1'b1;
    endfunction:resolve_rollback_output_provenance

    function dispatch_raw_cancel_snapshot_t make_empty_raw_cancel_snapshot();
        dispatch_raw_cancel_snapshot_t item;
        item.valid = 1'b0;
        item.complete = 1'b0;
        item.lq_deq_count = '0;
        item.sq_deq_count = '0;
        item.lq_cancel_count = '0;
        item.sq_cancel_count = '0;
        item.backend_done = 1'b0;
        item.control_reset_epoch = 0;
        item.sample_seq = 0;
        item.cycle = 0;
        return item;
    endfunction:make_empty_raw_cancel_snapshot

    function dispatch_raw_redirect_anchor_t make_empty_raw_redirect_anchor();
        dispatch_raw_redirect_anchor_t item;
        item.valid = 1'b0;
        item.level = 1'b0;
        item.is_vls_exception = 1'b0;
        item.effective_level = 1'b0;
        item.rob_flag = 1'b0;
        item.rob_value = '0;
        item.sample_seq = 0;
        item.cycle = 0;
        return item;
    endfunction:make_empty_raw_redirect_anchor

    function dispatch_raw_csr_t make_empty_raw_csr();
        dispatch_raw_csr_t item;
        item.valid             = 1'b0;
        item.satp_mode         = '0;
        item.satp_asid         = '0;
        item.satp_ppn          = '0;
        item.satp_changed      = 1'b0;
        item.vsatp_mode        = '0;
        item.vsatp_asid        = '0;
        item.vsatp_ppn         = '0;
        item.vsatp_changed     = 1'b0;
        item.hgatp_mode        = '0;
        item.hgatp_vmid        = '0;
        item.hgatp_ppn         = '0;
        item.hgatp_changed     = 1'b0;
        item.priv_mxr          = 1'b0;
        item.priv_sum          = 1'b0;
        item.priv_vmxr         = 1'b0;
        item.priv_vsum         = 1'b0;
        item.priv_virt         = 1'b0;
        item.priv_fence_virt   = 1'b0;
        item.priv_virt_changed = 1'b0;
        item.priv_spvp         = 1'b0;
        item.pmm_mseccfg = '0;
        item.pmm_menvcfg = '0;
        item.pmm_henvcfg = '0;
        item.pmm_hstatus = '0;
        item.pmm_senvcfg = '0;

        item.priv_imode        = '0;
        item.priv_dmode        = '0;
        item.hd_misalign_ld_enable = 1'b1;
        item.hd_misalign_st_enable = 1'b1;
        item.priv_debug        = 1'b0;
        item.m_pbmt_en         = 1'b0;
        item.h_pbmt_en         = 1'b0;
        item.cycle             = 0;
        return item;
    endfunction:make_empty_raw_csr

    function dispatch_raw_pma_pmp_csr_write_t make_empty_raw_pma_pmp_csr_write();
        dispatch_raw_pma_pmp_csr_write_t item;

        item.valid = 1'b0;
        item.addr = '0;
        item.data = '0;
        item.sample_seq = 0;
        item.sample_time = 0;
        item.reset_epoch = 0;
        return item;
    endfunction:make_empty_raw_pma_pmp_csr_write

    function bit pma_pmp_csr_epoch_state_is_current(
        input bit lifecycle_initialized,
        input bit reset_active,
        input longint unsigned current_epoch,
        input longint unsigned event_epoch
    );
        if (!lifecycle_initialized || event_epoch != current_epoch) begin
            return 1'b0;
        end
        return !reset_active || current_epoch != 0;
    endfunction:pma_pmp_csr_epoch_state_is_current

    function bit pma_pmp_csr_epoch_is_current(input longint unsigned event_epoch);
        return pma_pmp_csr_epoch_state_is_current(
            l2tlb_testcase_lifecycle_initialized,
            l2tlb_runtime_reset_active,
            l2tlb_current_reset_epoch,
            event_epoch);
    endfunction:pma_pmp_csr_epoch_is_current

    function bit checked_pma_pmp_csr_write_count_add(
        input longint unsigned base,
        input longint unsigned delta,
        output longint unsigned result
    );
        result = base;
        if (base > MEMBLOCK_PMA_PMP_MAX_U64 - delta) begin
            return 1'b0;
        end
        result = base + delta;
        return 1'b1;
    endfunction:checked_pma_pmp_csr_write_count_add

    function bit pma_pmp_csr_revision_can_advance(input longint unsigned revision);
        return revision <= MEMBLOCK_PMA_PMP_MAX_U64 - 2;
    endfunction:pma_pmp_csr_revision_can_advance

    function void bump_raw_pma_pmp_csr_write_revision();
        if (!pma_pmp_csr_revision_can_advance(raw_pma_pmp_csr_write_revision)) begin
            `uvm_fatal("MEMBLOCK_SYNC", "raw PMA/PMP CSR FIFO revision has no next live value")
            return;
        end
        raw_pma_pmp_csr_write_revision++;
    endfunction:bump_raw_pma_pmp_csr_write_revision

    function memblock_csr_full_snapshot_t make_empty_csr_full_snapshot();
        memblock_csr_full_snapshot_t item;
        item = '{default:'0};
        return item;
    endfunction:make_empty_csr_full_snapshot

    function dispatch_raw_sfence_t make_empty_raw_sfence();
        dispatch_raw_sfence_t item;
        item.valid = 1'b0;
        item.rs1   = 1'b0;
        item.rs2   = 1'b0;
        item.addr  = '0;
        item.id    = '0;
        item.hv    = 1'b0;
        item.hg    = 1'b0;
        item.flushPipe = 1'b0;
        item.sample_seq = 0;
        item.sample_time = 0;
        item.reset_epoch = 0;
        item.reset_epoch = 0;
        item.lifecycle_event_seq = MEMBLOCK_L2TLB_EVENT_SEQ_NONE;
        item.context_valid = 1'b0;
        item.context_reset_epoch = 0;
        item.priv_virt_at_sample = 1'b0;
        item.hgatp_vmid_at_sample = '0;
        item.satp_mode_at_sample = '0;
        item.vsatp_mode_at_sample = '0;
        item.hgatp_mode_at_sample = '0;
        item.csr_sample_seq = 0;
        item.cycle = 0;
        return item;
    endfunction:make_empty_raw_sfence

    function memblock_l2tlb_sfence_csr_context_t make_empty_l2tlb_sfence_csr_context();
        memblock_l2tlb_sfence_csr_context_t context;

        context.valid = 1'b0;
        context.sample_seq = 0;
        context.sample_time = 0;
        context.reset_epoch = 0;
        context.priv_virt_at_sample = 1'b0;
        context.hgatp_vmid_at_sample = '0;
        context.satp_mode_at_sample = '0;
        context.vsatp_mode_at_sample = '0;
        context.hgatp_mode_at_sample = '0;
        return context;
    endfunction:make_empty_l2tlb_sfence_csr_context

    function bit raw_csr_payload_changed(input dispatch_raw_csr_t prev,
                                         input dispatch_raw_csr_t cur);
        return
            prev.satp_mode         != cur.satp_mode         ||
            prev.satp_asid         != cur.satp_asid         ||
            prev.satp_ppn          != cur.satp_ppn          ||
            prev.vsatp_mode        != cur.vsatp_mode        ||
            prev.vsatp_asid        != cur.vsatp_asid        ||
            prev.vsatp_ppn         != cur.vsatp_ppn         ||
            prev.hgatp_mode        != cur.hgatp_mode        ||
            prev.hgatp_vmid        != cur.hgatp_vmid        ||
            prev.hgatp_ppn         != cur.hgatp_ppn         ||
            prev.priv_mxr          != cur.priv_mxr          ||
            prev.priv_sum          != cur.priv_sum          ||
            prev.priv_vmxr         != cur.priv_vmxr         ||
            prev.priv_vsum         != cur.priv_vsum         ||
            prev.priv_virt         != cur.priv_virt         ||
            prev.priv_fence_virt   != cur.priv_fence_virt   ||
            prev.priv_spvp         != cur.priv_spvp         ||
            prev.pmm_mseccfg != cur.pmm_mseccfg ||
            prev.pmm_menvcfg != cur.pmm_menvcfg ||
            prev.pmm_henvcfg != cur.pmm_henvcfg ||
            prev.pmm_hstatus != cur.pmm_hstatus ||
            prev.pmm_senvcfg != cur.pmm_senvcfg ||

            prev.priv_imode        != cur.priv_imode        ||
            prev.priv_dmode        != cur.priv_dmode        ||
            prev.hd_misalign_ld_enable != cur.hd_misalign_ld_enable ||
            prev.hd_misalign_st_enable != cur.hd_misalign_st_enable ||
            prev.priv_debug        != cur.priv_debug        ||
            prev.m_pbmt_en         != cur.m_pbmt_en         ||
            prev.h_pbmt_en         != cur.h_pbmt_en         ||
            (cur.satp_changed      && !prev.satp_changed)   ||
            (cur.vsatp_changed     && !prev.vsatp_changed)  ||
            (cur.hgatp_changed     && !prev.hgatp_changed)  ||
            (cur.priv_virt_changed && !prev.priv_virt_changed);
    endfunction:raw_csr_payload_changed

    // Abstract responsibility: freeze the testcase-level L2TLB topology before
    // reset/sample processing begins.  It chooses which direct writers can
    // exist; it does not start a sequence or alter response ownership.
    function void initialize_l2tlb_testcase_lifecycle(
        input memblock_l2tlb_responder_mode_e responder_mode,
        input memblock_l2tlb_dispatch_topology_e dispatch_topology,
        input memblock_l2tlb_start_mode_e start_mode,
        input bit needs_response,
        input bit connect_takeover_active,
        input string topology_name);
        if (topology_name == "") begin
            `uvm_fatal("MEMBLOCK_L2TLB_TOPOLOGY",
                       "L2TLB testcase topology requires a non-empty owner name")
        end
        if (connect_takeover_active != l2tlb_responder_active) begin
            `uvm_fatal("MEMBLOCK_L2TLB_TOPOLOGY",
                       $sformatf("L2TLB connect capability mismatch input=%0d observed=%0d topology=%s",
                                 connect_takeover_active, l2tlb_responder_active,
                                 topology_name))
        end
        if (responder_mode == MEMBLOCK_L2TLB_RESPONDER_DISABLED) begin
            if (dispatch_topology != MEMBLOCK_L2TLB_TOPOLOGY_NO_DISPATCH ||
                start_mode != MEMBLOCK_L2TLB_START_DISABLED ||
                needs_response) begin
                `uvm_fatal("MEMBLOCK_L2TLB_TOPOLOGY",
                           $sformatf("invalid disabled L2TLB topology=%s dispatch=%0d start=%0d needs_response=%0d",
                                     topology_name, dispatch_topology, start_mode,
                                     needs_response))
            end
        end
        else begin
            if (!connect_takeover_active ||
                dispatch_topology != MEMBLOCK_L2TLB_TOPOLOGY_DISPATCH_ACTIVE ||
                !(start_mode inside {MEMBLOCK_L2TLB_START_DEFAULT,
                                     MEMBLOCK_L2TLB_START_EXPLICIT}) ||
                !needs_response) begin
                `uvm_fatal("MEMBLOCK_L2TLB_TOPOLOGY",
                           $sformatf("invalid enabled L2TLB topology=%s connect=%0d dispatch=%0d start=%0d needs_response=%0d",
                                     topology_name, connect_takeover_active,
                                     dispatch_topology, start_mode,
                                     needs_response))
            end
        end
        if (l2tlb_testcase_lifecycle_initialized) begin
            if (l2tlb_testcase_responder_mode != responder_mode ||
                l2tlb_testcase_dispatch_topology != dispatch_topology ||
                l2tlb_testcase_start_mode != start_mode ||
                l2tlb_testcase_needs_response != needs_response ||
                l2tlb_testcase_topology_name != topology_name) begin
                `uvm_fatal("MEMBLOCK_L2TLB_TOPOLOGY",
                           $sformatf("L2TLB testcase topology changed old=%s new=%s",
                                     l2tlb_testcase_topology_name, topology_name))
            end
            return;
        end
        l2tlb_testcase_responder_mode = responder_mode;
        l2tlb_testcase_dispatch_topology = dispatch_topology;
        l2tlb_testcase_start_mode = start_mode;
        l2tlb_testcase_needs_response = needs_response;
        l2tlb_testcase_topology_name = topology_name;
        dispatch_l2tlb_lookup_active =
            (dispatch_topology == MEMBLOCK_L2TLB_TOPOLOGY_DISPATCH_ACTIVE);
        l2tlb_testcase_lifecycle_initialized = 1'b1;
    endfunction:initialize_l2tlb_testcase_lifecycle

    function bit l2tlb_responder_enabled();
        return l2tlb_testcase_lifecycle_initialized &&
               l2tlb_testcase_responder_mode == MEMBLOCK_L2TLB_RESPONDER_ENABLED;
    endfunction:l2tlb_responder_enabled

    function bit l2tlb_dispatch_active();
        return l2tlb_testcase_lifecycle_initialized &&
               l2tlb_testcase_dispatch_topology ==
                   MEMBLOCK_L2TLB_TOPOLOGY_DISPATCH_ACTIVE;
    endfunction:l2tlb_dispatch_active

    // Abstract responsibility: record the unique service that can clear
    // adapter-owned raw/live state on later runtime resets.  This is separate
    // from connect takeover and does not modify the fixed testcase topology.
    function void register_l2tlb_adapter_service(input string owner_name);
        if (!l2tlb_testcase_lifecycle_initialized ||
            !l2tlb_dispatch_active() || owner_name == "") begin
            `uvm_fatal("MEMBLOCK_L2TLB_TOPOLOGY",
                       $sformatf("invalid L2TLB adapter service registration owner=%s initialized=%0d dispatch=%0d",
                                 owner_name, l2tlb_testcase_lifecycle_initialized,
                                 l2tlb_dispatch_active()))
        end
        if (l2tlb_adapter_service_active &&
            l2tlb_adapter_service_owner_name != owner_name) begin
            `uvm_fatal("MEMBLOCK_L2TLB_TOPOLOGY",
                       $sformatf("duplicate L2TLB adapter service old=%s new=%s",
                                 l2tlb_adapter_service_owner_name, owner_name))
        end
        l2tlb_adapter_service_active = 1'b1;
        l2tlb_adapter_service_owner_name = owner_name;
    endfunction:register_l2tlb_adapter_service

    function void unregister_l2tlb_adapter_service(input string owner_name);
        if (!l2tlb_adapter_service_active) begin
            return;
        end
        if (l2tlb_adapter_service_owner_name != owner_name) begin
            `uvm_fatal("MEMBLOCK_L2TLB_TOPOLOGY",
                       $sformatf("L2TLB adapter service unregister owner mismatch old=%s new=%s",
                                 l2tlb_adapter_service_owner_name, owner_name))
        end
        if (l2tlb_reset_active()) begin
            `uvm_fatal("MEMBLOCK_L2TLB_TOPOLOGY",
                       "cannot remove L2TLB adapter service during runtime reset")
        end
        l2tlb_adapter_service_active = 1'b0;
        l2tlb_adapter_service_owner_name = "";
    endfunction:unregister_l2tlb_adapter_service

    function bit try_claim_l2tlb_lifecycle_owner(input string owner_name,
                                                  output string current_owner);
        current_owner = l2tlb_lifecycle_owner_name;
        if (l2tlb_runtime_reset_active || reset_backend_done !== 1'b1) begin
            // A lifecycle owner must not be created while reset is still
            // being coordinated.  The caller waits for reset release and
            // retries; this function never silently claims a reset epoch.
            return 1'b0;
        end
        if (l2tlb_lifecycle_owner_claimed) begin
            return 1'b0;
        end
        if (l2tlb_owner_claimed_once) begin
            current_owner = l2tlb_lifecycle_owner_name;
            return 1'b0;
        end
        l2tlb_lifecycle_owner_claimed = 1'b1;
        l2tlb_lifecycle_owner_name = owner_name;
        l2tlb_owner_claimed_once = 1'b1;
        current_owner = owner_name;
        return 1'b1;
    endfunction:try_claim_l2tlb_lifecycle_owner

    function bit try_release_l2tlb_lifecycle_owner(input string owner_name,
                                                    output string current_owner);
        current_owner = l2tlb_lifecycle_owner_name;
        if (!l2tlb_lifecycle_owner_claimed ||
            l2tlb_lifecycle_owner_name != owner_name) begin
            return 1'b0;
        end
        if (!l2tlb_release_granted ||
            l2tlb_release_grant_owner_name != owner_name ||
            !release_grantable(owner_name,
                               l2tlb_release_grant_reset_epoch)) begin
            return 1'b0;
        end
        l2tlb_lifecycle_owner_claimed = 1'b0;
        l2tlb_lifecycle_owner_name = "";
        l2tlb_owner_admission_settled_sample_seq = 0;
        l2tlb_release_admission_close_requested = 1'b0;
        l2tlb_release_admission_request_owner_name = "";
        l2tlb_release_admission_close_request_sample_seq = 0;
        l2tlb_release_admission_close_reset_epoch = 0;
        l2tlb_release_closing = 1'b0;
        l2tlb_release_closing_owner_name = "";
        l2tlb_response_drain_done = 1'b0;
        l2tlb_response_drain_owner_name = "";
        current_owner = "";
        return 1'b1;
    endfunction:try_release_l2tlb_lifecycle_owner

    function uvm_event get_l2tlb_release_state_changed_ev();
        if (l2tlb_release_state_changed_ev == null) begin
            l2tlb_release_state_changed_ev = new("l2tlb_release_state_changed_ev");
        end
        return l2tlb_release_state_changed_ev;
    endfunction:get_l2tlb_release_state_changed_ev

    function bit l2tlb_reset_active();
        return l2tlb_runtime_reset_active;
    endfunction:l2tlb_reset_active

    function longint unsigned get_l2tlb_current_reset_epoch();
        return l2tlb_current_reset_epoch;
    endfunction:get_l2tlb_current_reset_epoch

    // The coordinator only publishes the reset boundary and invalidates a
    // pending grant.  Each direct owner clears its own queues/proofs.
    function void begin_l2tlb_runtime_reset();
        if (!l2tlb_runtime_reset_active) begin
            l2tlb_current_reset_epoch++;
            if (l2tlb_current_reset_epoch == 0) begin
                `uvm_fatal("MEMBLOCK_L2TLB_RESET", "L2TLB reset epoch wrapped to zero")
            end

            // The fixed topology determines which roles may exist.  The
            // adapter acknowledgement is required only after its service has
            // actually registered: initial physical reset precedes UVM
            // sequence startup and therefore has no adapter-owned state.
            // A response owner is likewise required only after claim.
            l2tlb_runtime_reset_required_ack_mask =
                MEMBLOCK_L2TLB_RESET_ACK_CSR |
                MEMBLOCK_L2TLB_RESET_ACK_FENCE |
                MEMBLOCK_L2TLB_RESET_ACK_MONITOR;
            if (l2tlb_adapter_service_active) begin
                l2tlb_runtime_reset_required_ack_mask |=
                    MEMBLOCK_L2TLB_RESET_ACK_ADAPTER;
            end
            if (l2tlb_lifecycle_owner_claimed) begin
                l2tlb_runtime_reset_required_ack_mask |=
                    MEMBLOCK_L2TLB_RESET_ACK_RESPONSE;
            end
            l2tlb_runtime_reset_ack_mask = '0;
            foreach (l2tlb_runtime_reset_ack_provenance[idx]) begin
                l2tlb_runtime_reset_ack_provenance[idx] = "";
            end

            // Grant provenance belongs to the coordinator.  Other release
            // proof, token, mailbox, CSR and raw-fence state is deliberately
            // left to its direct writer below.
            l2tlb_release_granted = 1'b0;
            l2tlb_release_grant_owner_name = "";
            l2tlb_release_grant_reset_epoch = 0;
            l2tlb_release_grant_generation = 0;
            l2tlb_response_owner_reset_done_epoch = 0;
        end
        l2tlb_runtime_reset_active = 1'b1;
        get_l2tlb_release_state_changed_ev().trigger();
    endfunction:begin_l2tlb_runtime_reset

    // Abstract responsibility: record completion by one reset direct writer.
    // The ack contains no cleanup side effect and is valid only for the live
    // reset epoch, preventing a delayed old callback from re-arming reset.
    function void acknowledge_l2tlb_runtime_reset(
        input bit [4:0] owner_ack_bit,
        input longint unsigned reset_epoch,
        input string writer_name);
        int unsigned ack_idx;
        if (!l2tlb_runtime_reset_active || reset_epoch == 0 ||
            reset_epoch != l2tlb_current_reset_epoch ||
            owner_ack_bit == '0 ||
            (owner_ack_bit & (owner_ack_bit - 1'b1)) != '0 ||
            (owner_ack_bit & l2tlb_runtime_reset_required_ack_mask) != owner_ack_bit ||
            writer_name == "") begin
            `uvm_fatal("MEMBLOCK_L2TLB_RESET",
                       $sformatf("invalid L2TLB reset ack bit=0x%0h epoch=%0d current=%0d active=%0d required=0x%0h writer=%s",
                                 owner_ack_bit, reset_epoch,
                                 l2tlb_current_reset_epoch,
                                 l2tlb_runtime_reset_active,
                                 l2tlb_runtime_reset_required_ack_mask,
                                 writer_name))
        end
        case (owner_ack_bit)
            MEMBLOCK_L2TLB_RESET_ACK_CSR:      ack_idx = 0;
            MEMBLOCK_L2TLB_RESET_ACK_FENCE:    ack_idx = 1;
            MEMBLOCK_L2TLB_RESET_ACK_ADAPTER:  ack_idx = 2;
            MEMBLOCK_L2TLB_RESET_ACK_MONITOR:  ack_idx = 3;
            MEMBLOCK_L2TLB_RESET_ACK_RESPONSE: ack_idx = 4;
            default: begin
                `uvm_fatal("MEMBLOCK_L2TLB_RESET",
                           $sformatf("unmapped L2TLB reset ack bit=0x%0h", owner_ack_bit))
                ack_idx = 0;
            end
        endcase
        if ((l2tlb_runtime_reset_ack_mask & owner_ack_bit) != '0) begin
            `uvm_fatal("MEMBLOCK_L2TLB_RESET",
                       $sformatf("duplicate L2TLB reset ack bit=0x%0h epoch=%0d writer=%s previous_writer=%s",
                                 owner_ack_bit, reset_epoch, writer_name,
                                 l2tlb_runtime_reset_ack_provenance[ack_idx]))
        end
        l2tlb_runtime_reset_ack_mask |= owner_ack_bit;
        l2tlb_runtime_reset_ack_provenance[ack_idx] = writer_name;
        get_l2tlb_release_state_changed_ev().trigger();
    endfunction:acknowledge_l2tlb_runtime_reset

    function bit l2tlb_runtime_reset_acks_complete();
        return (l2tlb_runtime_reset_ack_mask &
                l2tlb_runtime_reset_required_ack_mask) ==
               l2tlb_runtime_reset_required_ack_mask;
    endfunction:l2tlb_runtime_reset_acks_complete

    // CSR monitor direct-writer reset.  The allocator remains monotonic so
    // post-reset records cannot be confused with old history.
    function void reset_l2tlb_csr_runtime_state(
        input longint unsigned reset_epoch);
        if (!l2tlb_runtime_reset_active ||
            reset_epoch != l2tlb_current_reset_epoch) begin
            `uvm_fatal("MEMBLOCK_L2TLB_RESET", "CSR reset direct-writer epoch mismatch")
        end
        if (l2tlb_csr_reset_done_epoch == reset_epoch) begin
            return;
        end
        l2tlb_flush_event_history.delete();
        l2tlb_flush_event_seq = MEMBLOCK_L2TLB_EVENT_SEQ_NONE;
        l2tlb_flush_event_reason_mask = 2'b00;
        l2tlb_flush_sample_time = 0;
        l2tlb_flush_event_valid = 1'b0;
        sample_producer_active_seq = 0;
        sample_producer_done_mask = 2'b00;
        sample_producer_reason_mask = 2'b00;
        l2tlb_sfence_csr_context = make_empty_l2tlb_sfence_csr_context();
        lifecycle_event_published_seq = 0;
        csr_history_published_seq = 0;
        foreach (l2tlb_csr_history[idx]) begin
            l2tlb_csr_history[idx].sample_seq = 0;
            l2tlb_csr_history[idx].payload = make_empty_raw_csr();
            l2tlb_csr_history[idx].valid = 1'b0;
        end
        l2tlb_csr_reset_done_epoch = reset_epoch;
        acknowledge_l2tlb_runtime_reset(MEMBLOCK_L2TLB_RESET_ACK_CSR,
                                        reset_epoch,
                                        "csr_ctrl_agent_agent_monitor");
    endfunction:reset_l2tlb_csr_runtime_state

    // Fence monitor direct-writer reset.  It does not touch adapter raw FIFO.
    function void reset_l2tlb_fence_runtime_state(
        input longint unsigned reset_epoch);
        if (!l2tlb_runtime_reset_active ||
            reset_epoch != l2tlb_current_reset_epoch) begin
            `uvm_fatal("MEMBLOCK_L2TLB_RESET", "fence reset direct-writer epoch mismatch")
        end
        if (l2tlb_fence_reset_done_epoch == reset_epoch) begin
            return;
        end
        l2tlb_raw_fence_producer_settled_sample_seq = 0;
        l2tlb_raw_fence_intake_closed = 1'b0;
        l2tlb_raw_fence_intake_closed_reset_epoch = 0;
        l2tlb_raw_fence_intake_closed_generation = 0;
        l2tlb_raw_fence_intake_cutoff_sample_seq = 0;
        l2tlb_fence_reset_done_epoch = reset_epoch;
        acknowledge_l2tlb_runtime_reset(MEMBLOCK_L2TLB_RESET_ACK_FENCE,
                                        reset_epoch,
                                        "fence_agent_agent_monitor");
    endfunction:reset_l2tlb_fence_runtime_state

    // Adapter direct-writer reset. This helper clears package-owned raw state
    // only; CSR monitor remains the sole writer that clears the short-lived
    // SFENCE CSR context. The adapter sends its ACK after clearing its live
    // table and range index.
    function void reset_l2tlb_adapter_runtime_state(
        input longint unsigned reset_epoch);
        if (!l2tlb_runtime_reset_active ||
            reset_epoch != l2tlb_current_reset_epoch) begin
            `uvm_fatal("MEMBLOCK_L2TLB_RESET", "adapter reset direct-writer epoch mismatch")
        end
        if (l2tlb_adapter_reset_done_epoch == reset_epoch) begin
            return;
        end
        raw_sfence_q.delete();
        l2tlb_adapter_drain_done = 1'b0;
        l2tlb_adapter_drain_epoch = 0;
        l2tlb_adapter_drain_generation = 0;
        l2tlb_adapter_reset_done_epoch = reset_epoch;
    endfunction:reset_l2tlb_adapter_runtime_state

    // Response owner direct-writer reset.  Token/UID cancellation is still
    // performed by the sequence before it calls this helper.
    function void reset_l2tlb_response_owner_runtime_state(
        input string owner_name,
        input longint unsigned reset_epoch);
        if (!l2tlb_runtime_reset_active ||
            reset_epoch != l2tlb_current_reset_epoch ||
            !l2tlb_lifecycle_owner_claimed ||
            l2tlb_lifecycle_owner_name != owner_name) begin
            `uvm_fatal("MEMBLOCK_L2TLB_RESET", "response-owner reset direct-writer mismatch")
        end
        if (l2tlb_response_owner_reset_done_epoch == reset_epoch) begin
            return;
        end
        l2tlb_owner_admission_settled_sample_seq = 0;
        l2tlb_release_admission_close_requested = 1'b0;
        l2tlb_release_admission_request_owner_name = "";
        l2tlb_release_admission_close_request_sample_seq = 0;
        l2tlb_release_admission_close_reset_epoch = 0;
        l2tlb_release_admission_closed = 1'b0;
        l2tlb_release_admission_owner_name = "";
        l2tlb_release_admission_closed_generation = 0;
        l2tlb_release_admission_cutoff_sample_seq = 0;
        l2tlb_response_drain_done = 1'b0;
        l2tlb_response_drain_owner_name = "";
        l2tlb_response_drain_generation = 0;
        l2tlb_release_closing = 1'b0;
        l2tlb_release_closing_owner_name = "";
        l2tlb_release_closing_generation = 0;
        response_owner_event_cursor = last_allocated_l2tlb_event_seq;
        // The response owner only proves that its token/UID state is reset.
        // The driver writes the RESPONSE ack after its transport slot and
        // local metadata have also become quiescent.
        l2tlb_response_owner_reset_done_epoch = reset_epoch;
    endfunction:reset_l2tlb_response_owner_runtime_state

    // Driver and monitor each clear only their own transport proof state.
    function void reset_l2tlb_driver_runtime_state(
        input longint unsigned reset_epoch);
        if (!l2tlb_runtime_reset_active ||
            reset_epoch != l2tlb_current_reset_epoch) begin
            `uvm_fatal("MEMBLOCK_L2TLB_RESET", "driver reset direct-writer epoch mismatch")
        end
        if (l2tlb_driver_reset_done_epoch == reset_epoch) begin
            return;
        end
        l2tlb_release_final_inactive_item_done = 1'b0;
        l2tlb_release_final_inactive_generation = 0;
        l2tlb_release_final_inactive_transport_sample_seq = 0;
        l2tlb_transport_sample_recycle_done_seq = 0;
        l2tlb_post_reset_baseline_done_valid = 1'b0;
        l2tlb_post_reset_baseline_done_epoch = 0;
        l2tlb_post_reset_baseline_done_sample_seq = 0;
        l2tlb_driver_reset_done_epoch = reset_epoch;
    endfunction:reset_l2tlb_driver_runtime_state

    // Abstract responsibility: publish the driver proof that one NORMAL
    // inactive item crossed a later real sample in this reset epoch.  It
    // prevents a newly re-armed owner from confirming release stop/final
    // metadata before the transport baseline exists.
    function void mark_l2tlb_post_reset_baseline_done(
        input longint unsigned reset_epoch,
        input longint unsigned sample_seq);
        if (reset_epoch == 0 || sample_seq == 0 ||
            reset_epoch != get_l2tlb_current_reset_epoch() ||
            l2tlb_reset_active()) begin
            `uvm_fatal("MEMBLOCK_L2TLB_BASELINE",
                       $sformatf("invalid post-reset baseline proof epoch=%0d current=%0d sample=%0d reset=%0d",
                                 reset_epoch, get_l2tlb_current_reset_epoch(),
                                 sample_seq, l2tlb_reset_active()))
        end
        if (l2tlb_post_reset_baseline_done_valid) begin
            if (l2tlb_post_reset_baseline_done_epoch != reset_epoch ||
                l2tlb_post_reset_baseline_done_sample_seq != sample_seq) begin
                `uvm_fatal("MEMBLOCK_L2TLB_BASELINE",
                           $sformatf("post-reset baseline proof changed old=%0d/%0d new=%0d/%0d",
                                     l2tlb_post_reset_baseline_done_epoch,
                                     l2tlb_post_reset_baseline_done_sample_seq,
                                     reset_epoch, sample_seq))
            end
            return;
        end
        l2tlb_post_reset_baseline_done_valid = 1'b1;
        l2tlb_post_reset_baseline_done_epoch = reset_epoch;
        l2tlb_post_reset_baseline_done_sample_seq = sample_seq;
    endfunction:mark_l2tlb_post_reset_baseline_done

    function bit l2tlb_post_reset_baseline_done(
        input longint unsigned reset_epoch);
        return l2tlb_post_reset_baseline_done_valid &&
               l2tlb_post_reset_baseline_done_epoch == reset_epoch &&
               l2tlb_post_reset_baseline_done_sample_seq != 0;
    endfunction:l2tlb_post_reset_baseline_done

    // Abstract responsibility: close the response reset handshake only after
    // both direct owners have proved their state and the transport mailbox is
    // empty.  This helper is called by the driver at a real drv_cb boundary;
    // it never clears the mailbox or substitutes for its recycle operation.
    function void acknowledge_l2tlb_response_reset_if_quiescent(
        input string owner_name,
        input longint unsigned reset_epoch);
        if (!l2tlb_runtime_reset_active ||
            !(l2tlb_runtime_reset_required_ack_mask &
              MEMBLOCK_L2TLB_RESET_ACK_RESPONSE)) begin
            return;
        end
        if (reset_epoch != l2tlb_current_reset_epoch ||
            !l2tlb_lifecycle_owner_claimed ||
            l2tlb_lifecycle_owner_name != owner_name) begin
            `uvm_fatal("MEMBLOCK_L2TLB_RESET",
                       $sformatf("response reset quiescent owner/epoch mismatch owner=%s current=%s epoch=%0d current_epoch=%0d",
                                 owner_name, l2tlb_lifecycle_owner_name,
                                 reset_epoch, l2tlb_current_reset_epoch))
        end
        if (l2tlb_response_owner_reset_done_epoch != reset_epoch ||
            l2tlb_driver_reset_done_epoch != reset_epoch ||
            !l2tlb_transport_sample_mailbox_empty()) begin
            return;
        end
        if (l2tlb_runtime_reset_ack_mask & MEMBLOCK_L2TLB_RESET_ACK_RESPONSE) begin
            return;
        end
        acknowledge_l2tlb_runtime_reset(MEMBLOCK_L2TLB_RESET_ACK_RESPONSE,
                                        reset_epoch,
                                        "L2tlb_agent_agent_driver");
    endfunction:acknowledge_l2tlb_response_reset_if_quiescent

    function void reset_l2tlb_monitor_runtime_state(
        input longint unsigned reset_epoch);
        if (!l2tlb_runtime_reset_active ||
            reset_epoch != l2tlb_current_reset_epoch) begin
            `uvm_fatal("MEMBLOCK_L2TLB_RESET", "monitor reset direct-writer epoch mismatch")
        end
        if (l2tlb_monitor_reset_done_epoch == reset_epoch) begin
            return;
        end
        l2tlb_monitor_final_sample_settled_valid = 1'b0;
        l2tlb_monitor_final_sample_settled_epoch = 0;
        l2tlb_monitor_final_sample_settled_transport_sample_seq = 0;
        l2tlb_monitor_reset_pending_epoch = reset_epoch;
        l2tlb_monitor_reset_processed_epoch = 0;
        l2tlb_monitor_reset_processed_transport_sample_seq = 0;
        l2tlb_monitor_reset_ack_floor_transport_sample_seq =
            l2tlb_monitor_reset_ack_transport_sample_seq;
        l2tlb_monitor_reset_done_epoch = reset_epoch;
    endfunction:reset_l2tlb_monitor_runtime_state

    // Abstract responsibility: publish the L2TLB monitor's reset tuple only
    // after the matching frozen reset-active transport sample has been fully
    // processed.  A normal sample or a repeated callback cannot substitute
    // for that tuple.
    function void acknowledge_l2tlb_monitor_reset(
        input longint unsigned reset_epoch,
        input longint unsigned reset_sample_transport_seq,
        input longint unsigned processed_epoch,
        input longint unsigned processed_transport_sample_seq,
        input string writer_name);
        if (!l2tlb_runtime_reset_active ||
            reset_epoch != l2tlb_current_reset_epoch ||
            l2tlb_monitor_reset_pending_epoch != reset_epoch ||
            processed_epoch != reset_epoch ||
            processed_transport_sample_seq != reset_sample_transport_seq ||
            reset_sample_transport_seq <=
                l2tlb_monitor_reset_ack_floor_transport_sample_seq ||
            (l2tlb_runtime_reset_ack_mask &
             MEMBLOCK_L2TLB_RESET_ACK_MONITOR) != '0) begin
            `uvm_fatal("MEMBLOCK_L2TLB_RESET",
                       $sformatf("invalid L2TLB monitor reset tuple epoch=%0d/current=%0d pending=%0d sample=%0d processed=%0d/%0d floor=%0d ack=0x%0h",
                                 reset_epoch, l2tlb_current_reset_epoch,
                                 l2tlb_monitor_reset_pending_epoch,
                                 reset_sample_transport_seq,
                                 processed_epoch,
                                 processed_transport_sample_seq,
                                 l2tlb_monitor_reset_ack_floor_transport_sample_seq,
                                 l2tlb_runtime_reset_ack_mask))
        end
        l2tlb_monitor_reset_ack_epoch = reset_epoch;
        l2tlb_monitor_reset_ack_transport_sample_seq =
            reset_sample_transport_seq;
        acknowledge_l2tlb_runtime_reset(
            MEMBLOCK_L2TLB_RESET_ACK_MONITOR,
            reset_epoch,
            writer_name);
        l2tlb_monitor_reset_pending_epoch = 0;
    endfunction:acknowledge_l2tlb_monitor_reset

    function void end_l2tlb_runtime_reset();
        if (!l2tlb_runtime_reset_active) begin
            return;
        end
        if (!l2tlb_runtime_reset_acks_complete()) begin
            return;
        end
        l2tlb_runtime_reset_active = 1'b0;
        get_l2tlb_release_state_changed_ev().trigger();
    endfunction:end_l2tlb_runtime_reset

    function void mark_l2tlb_owner_admission_settled(input string owner_name,
                                                     input longint unsigned sample_seq);
        if (!l2tlb_lifecycle_owner_claimed ||
            l2tlb_lifecycle_owner_name != owner_name ||
            sample_seq == 0) begin
            `uvm_fatal("MEMBLOCK_L2TLB_RELEASE",
                       $sformatf("invalid admission settled owner=%s current=%s claimed=%0d sample=%0d",
                                 owner_name, l2tlb_lifecycle_owner_name,
                                 l2tlb_lifecycle_owner_claimed, sample_seq))
        end
        if (l2tlb_owner_admission_settled_sample_seq > sample_seq) begin
            `uvm_fatal("MEMBLOCK_L2TLB_RELEASE",
                       $sformatf("admission settled sample regressed old=%0d new=%0d",
                                 l2tlb_owner_admission_settled_sample_seq,
                                 sample_seq))
        end
        l2tlb_owner_admission_settled_sample_seq = sample_seq;
    endfunction:mark_l2tlb_owner_admission_settled

    function longint unsigned close_l2tlb_admission_for_release(
        input string owner_name,
        input longint unsigned current_sample);
        if (!l2tlb_lifecycle_owner_claimed ||
            l2tlb_lifecycle_owner_name != owner_name ||
            current_sample == 0) begin
            `uvm_fatal("MEMBLOCK_L2TLB_RELEASE",
                       $sformatf("invalid close request owner=%s current=%s claimed=%0d sample=%0d",
                                 owner_name, l2tlb_lifecycle_owner_name,
                                 l2tlb_lifecycle_owner_claimed, current_sample))
        end
        if (l2tlb_owner_admission_settled_sample_seq != current_sample) begin
            `uvm_fatal("MEMBLOCK_L2TLB_RELEASE",
                       $sformatf("close request before admission settled owner=%s settled=%0d current=%0d",
                                 owner_name,
                                 l2tlb_owner_admission_settled_sample_seq,
                                 current_sample))
        end
        if (get_l2tlb_current_reset_epoch() != 0 &&
            !l2tlb_post_reset_baseline_done(get_l2tlb_current_reset_epoch())) begin
            `uvm_fatal("MEMBLOCK_L2TLB_BASELINE",
                       $sformatf("close request before post-reset transport baseline proof owner=%s epoch=%0d sample=%0d",
                                 owner_name,
                                 get_l2tlb_current_reset_epoch(),
                                 current_sample))
        end
        if (l2tlb_release_admission_close_requested) begin
            if (l2tlb_release_admission_request_owner_name != owner_name) begin
                `uvm_fatal("MEMBLOCK_L2TLB_RELEASE",
                           $sformatf("close request owner mismatch old=%s new=%s",
                                     l2tlb_release_admission_request_owner_name,
                                     owner_name))
            end
            return l2tlb_release_admission_close_generation;
        end
        l2tlb_release_admission_close_generation++;
        if (l2tlb_release_admission_close_generation == 0) begin
            `uvm_fatal("MEMBLOCK_L2TLB_RELEASE", "close generation wrapped to zero")
        end
        l2tlb_release_admission_close_requested = 1'b1;
        l2tlb_release_admission_request_owner_name = owner_name;
        l2tlb_release_admission_close_request_sample_seq = current_sample;
        l2tlb_release_admission_close_reset_epoch =
            get_l2tlb_current_reset_epoch();
        l2tlb_release_admission_closed = 1'b0;
        l2tlb_release_admission_owner_name = "";
        l2tlb_release_admission_closed_generation = 0;
        l2tlb_release_admission_cutoff_sample_seq = 0;
        l2tlb_response_drain_done = 1'b0;
        l2tlb_response_drain_owner_name = "";
        l2tlb_response_drain_generation = 0;
        l2tlb_release_final_inactive_item_done = 1'b0;
        l2tlb_release_final_inactive_generation = 0;
        l2tlb_release_final_inactive_transport_sample_seq = 0;
        l2tlb_transport_sample_recycle_done_seq = 0;
        l2tlb_monitor_final_sample_settled_valid = 1'b0;
        l2tlb_release_closing = 1'b0;
        l2tlb_release_closing_owner_name = "";
        l2tlb_release_closing_generation = 0;
        l2tlb_release_granted = 1'b0;
        l2tlb_release_grant_owner_name = "";
        l2tlb_release_grant_reset_epoch = 0;
        l2tlb_release_grant_generation = 0;
        l2tlb_response_owner_reset_done_epoch = 0;
        return l2tlb_release_admission_close_generation;
    endfunction:close_l2tlb_admission_for_release

    function void confirm_l2tlb_admission_closed_at_drv_cb(
        input string owner_name,
        input longint unsigned dut_sample_seq_i,
        input longint unsigned sampled_reset_epoch,
        input string sampled_item_owner_name,
        input memblock_l2tlb_release_item_kind_e sampled_item_kind,
        input longint unsigned sampled_item_generation,
        input longint unsigned sampled_item_reset_epoch,
        input bit sampled_req_fire,
        input logic sampled_req_ready);
        if (sampled_item_kind != MEMBLOCK_L2TLB_ITEM_RELEASE_STOP) begin
            return;
        end
        if (sampled_item_owner_name != owner_name ||
            !l2tlb_release_admission_close_requested ||
            l2tlb_release_admission_request_owner_name != owner_name ||
            sampled_item_generation != l2tlb_release_admission_close_generation ||
            sampled_item_reset_epoch != sampled_reset_epoch ||
            dut_sample_seq_i <= l2tlb_release_admission_close_request_sample_seq ||
            sampled_req_ready === 1'b1 ||
            sampled_req_fire) begin
            `uvm_fatal("MEMBLOCK_L2TLB_RELEASE",
                       $sformatf("invalid RELEASE_STOP sample owner=%s item_owner=%s gen=%0d close_gen=%0d item_epoch=%0d sample_epoch=%0d sample=%0d close_sample=%0d ready=%b fire=%0d",
                                 owner_name, sampled_item_owner_name,
                                 sampled_item_generation,
                                 l2tlb_release_admission_close_generation,
                                 sampled_item_reset_epoch, sampled_reset_epoch,
                                 dut_sample_seq_i,
                                 l2tlb_release_admission_close_request_sample_seq,
                                 sampled_req_ready, sampled_req_fire))
        end
        if (l2tlb_release_admission_closed) begin
            `uvm_fatal("MEMBLOCK_L2TLB_RELEASE", "duplicate admission closed confirm")
        end
        l2tlb_release_admission_closed = 1'b1;
        l2tlb_release_admission_owner_name = owner_name;
        l2tlb_release_admission_closed_generation =
            l2tlb_release_admission_close_generation;
        l2tlb_release_admission_cutoff_sample_seq = dut_sample_seq_i;
    endfunction:confirm_l2tlb_admission_closed_at_drv_cb

    function void mark_l2tlb_response_drain_done(input string owner_name);
        if (!l2tlb_release_admission_closed ||
            l2tlb_release_admission_owner_name != owner_name) begin
            `uvm_fatal("MEMBLOCK_L2TLB_RELEASE",
                       $sformatf("response drain before admission closed owner=%s closed_owner=%s closed=%0d",
                                 owner_name,
                                 l2tlb_release_admission_owner_name,
                                 l2tlb_release_admission_closed))
        end
        l2tlb_response_drain_done = 1'b1;
        l2tlb_response_drain_owner_name = owner_name;
        l2tlb_response_drain_generation =
            l2tlb_release_admission_close_generation;
    endfunction:mark_l2tlb_response_drain_done

    function void mark_l2tlb_final_inactive_at_drv_cb(
        input string owner_name,
        input longint unsigned dut_sample_seq_i,
        input longint unsigned transport_sample_seq,
        input longint unsigned sampled_reset_epoch,
        input string sampled_item_owner_name,
        input memblock_l2tlb_release_item_kind_e sampled_item_kind,
        input longint unsigned sampled_item_generation,
        input longint unsigned sampled_item_reset_epoch,
        input logic sampled_req_ready,
        input bit sampled_req_fire,
        input logic sampled_resp_valid);
        if (sampled_item_kind != MEMBLOCK_L2TLB_ITEM_RELEASE_FINAL_INACTIVE) begin
            return;
        end
        if (sampled_item_owner_name != owner_name ||
            !l2tlb_release_admission_closed ||
            sampled_item_generation != l2tlb_release_admission_close_generation ||
            sampled_item_reset_epoch != sampled_reset_epoch ||
            dut_sample_seq_i <= l2tlb_release_admission_cutoff_sample_seq ||
            sampled_req_ready === 1'b1 ||
            sampled_req_fire ||
            sampled_resp_valid === 1'b1) begin
            `uvm_fatal("MEMBLOCK_L2TLB_RELEASE",
                       $sformatf("invalid RELEASE_FINAL_INACTIVE sample owner=%s item_owner=%s gen=%0d close_gen=%0d sample=%0d cutoff=%0d ready=%b fire=%0d resp_valid=%b",
                                 owner_name, sampled_item_owner_name,
                                 sampled_item_generation,
                                 l2tlb_release_admission_close_generation,
                                 dut_sample_seq_i,
                                 l2tlb_release_admission_cutoff_sample_seq,
                                 sampled_req_ready, sampled_req_fire,
                                 sampled_resp_valid))
        end
        if (!l2tlb_response_drain_done ||
            l2tlb_response_drain_owner_name != owner_name ||
            l2tlb_response_drain_generation != l2tlb_release_admission_close_generation) begin
            `uvm_fatal("MEMBLOCK_L2TLB_RELEASE", "final inactive before response drain")
        end
        if (l2tlb_release_final_inactive_item_done) begin
            `uvm_fatal("MEMBLOCK_L2TLB_RELEASE", "duplicate final inactive confirm")
        end
        l2tlb_release_final_inactive_item_done = 1'b1;
        l2tlb_release_final_inactive_generation =
            l2tlb_release_admission_close_generation;
        l2tlb_release_final_inactive_transport_sample_seq =
            transport_sample_seq;
        // This only records that the final item crossed the physical driver
        // boundary.  The final transport sample is not PUBLISHED until the
        // driver reserves the sequencer slot later in the same callback.
        // Setting mailbox-empty false here would suppress that publication
        // and strand the owner before it can acknowledge the final sample.
    endfunction:mark_l2tlb_final_inactive_at_drv_cb

    function void mark_l2tlb_monitor_final_sample_settled(
        input longint unsigned reset_epoch,
        input longint unsigned transport_sample_seq);
        l2tlb_monitor_final_sample_settled_valid = 1'b1;
        l2tlb_monitor_final_sample_settled_epoch = reset_epoch;
        l2tlb_monitor_final_sample_settled_transport_sample_seq =
            transport_sample_seq;
    endfunction:mark_l2tlb_monitor_final_sample_settled

    function bit monitor_final_sample_settled(input longint unsigned reset_epoch,
                                              input longint unsigned transport_sample_seq);
        return l2tlb_monitor_final_sample_settled_valid &&
               l2tlb_monitor_final_sample_settled_epoch == reset_epoch &&
               l2tlb_monitor_final_sample_settled_transport_sample_seq ==
                   transport_sample_seq;
    endfunction:monitor_final_sample_settled

    function void begin_l2tlb_release_closing(input string owner_name);
        if (!l2tlb_lifecycle_owner_claimed ||
            l2tlb_lifecycle_owner_name != owner_name ||
            !l2tlb_response_drain_done ||
            !l2tlb_release_final_inactive_item_done ||
            l2tlb_reset_active() ||
            l2tlb_release_admission_close_reset_epoch !=
                get_l2tlb_current_reset_epoch() ||
            !monitor_final_sample_settled(get_l2tlb_current_reset_epoch(),
                l2tlb_release_final_inactive_transport_sample_seq)) begin
            `uvm_fatal("MEMBLOCK_L2TLB_RELEASE",
                       $sformatf("release closing not ready owner=%s current=%s drain=%0d final=%0d monitor=%0d",
                                 owner_name, l2tlb_lifecycle_owner_name,
                                 l2tlb_response_drain_done,
                                 l2tlb_release_final_inactive_item_done,
                                 monitor_final_sample_settled(
                                     get_l2tlb_current_reset_epoch(),
                                     l2tlb_release_final_inactive_transport_sample_seq)))
        end
        if (l2tlb_release_closing) begin
            if (l2tlb_release_closing_owner_name != owner_name ||
                l2tlb_release_closing_generation !=
                    l2tlb_release_admission_close_generation) begin
                `uvm_fatal("MEMBLOCK_L2TLB_RELEASE", "release closing owner/generation mismatch")
            end
            return;
        end
        l2tlb_release_closing = 1'b1;
        l2tlb_release_closing_owner_name = owner_name;
        l2tlb_release_closing_generation =
            l2tlb_release_admission_close_generation;
    endfunction:begin_l2tlb_release_closing

    function void mark_l2tlb_transport_sample_recycled(
        input longint unsigned transport_sample_seq);
        if (transport_sample_seq == 0 ||
            transport_sample_seq != l2tlb_release_final_inactive_transport_sample_seq) begin
            return;
        end
        l2tlb_transport_sample_recycle_done_seq = transport_sample_seq;
        l2tlb_transport_sample_mailbox_empty_state = 1'b1;
    endfunction:mark_l2tlb_transport_sample_recycled

    // Abstract function: record that the adapter has drained all work that
    // can delete or update a live L2TLB entry for one release generation.
    // The raw-fence input queue is checked here as an additional cheap guard;
    // adapter-local pending state must be represented by the proof itself.
    function void mark_l2tlb_adapter_drain_done(
        input longint unsigned reset_epoch,
        input longint unsigned generation);
        if (!dispatch_l2tlb_lookup_active) begin
            return;
        end
        if (l2tlb_reset_active() ||
            reset_epoch != get_l2tlb_current_reset_epoch() ||
            !l2tlb_release_admission_close_requested ||
            generation == 0 ||
            generation != l2tlb_release_admission_close_generation) begin
            `uvm_fatal("MEMBLOCK_L2TLB_RELEASE",
                       $sformatf("invalid adapter drain proof epoch=%0d current=%0d generation=%0d current_generation=%0d close=%0d reset=%0d",
                                 reset_epoch, get_l2tlb_current_reset_epoch(),
                                 generation, l2tlb_release_admission_close_generation,
                                 l2tlb_release_admission_close_requested,
                                 l2tlb_reset_active()))
        end
        if (raw_sfence_q.size() != 0) begin
            `uvm_fatal("MEMBLOCK_L2TLB_RELEASE",
                       $sformatf("adapter drain proof published with raw fence queue size=%0d",
                                 raw_sfence_q.size()))
        end
        l2tlb_adapter_drain_done = 1'b1;
        l2tlb_adapter_drain_epoch = reset_epoch;
        l2tlb_adapter_drain_generation = generation;
    endfunction:mark_l2tlb_adapter_drain_done

    // Abstract function: expose the adapter's release-safe drain proof.  In
    // no-dispatch topology there is no adapter-owned live-entry work.
    function bit dispatch_l2tlb_live_entry_drain_done();
        if (!dispatch_l2tlb_lookup_active) begin
            return 1'b1;
        end
        return l2tlb_adapter_drain_done &&
               l2tlb_adapter_drain_epoch == get_l2tlb_current_reset_epoch() &&
               l2tlb_adapter_drain_generation ==
                   l2tlb_release_admission_close_generation &&
               raw_sfence_q.size() == 0;
    endfunction:dispatch_l2tlb_live_entry_drain_done

    // Abstract function: publish the fence monitor's per-sample producer
    // watermark.  It does not consume the raw-fence queue.
    function void mark_l2tlb_raw_fence_producer_settled(
        input longint unsigned sample_seq);
        if (sample_seq == 0 ||
            (dut_sample_time_valid && sample_seq > dut_sample_seq) ||
            sample_seq < l2tlb_raw_fence_producer_settled_sample_seq) begin
            `uvm_fatal("MEMBLOCK_L2TLB_RELEASE",
                       $sformatf("invalid raw fence producer watermark sample=%0d current=%0d previous=%0d",
                                 sample_seq, dut_sample_seq,
                                 l2tlb_raw_fence_producer_settled_sample_seq))
        end
        l2tlb_raw_fence_producer_settled_sample_seq = sample_seq;
    endfunction:mark_l2tlb_raw_fence_producer_settled

    // Abstract function: close future raw-fence admission after the fence
    // monitor has completed a full sample strictly after the owner close
    // request.  It is a producer proof, not an adapter drain operation.
    function void close_dispatch_raw_fence_intake_for_release(
        input longint unsigned sample_seq);
        if (!dispatch_l2tlb_lookup_active ||
            !l2tlb_release_admission_close_requested ||
            l2tlb_reset_active()) begin
            return;
        end
        if (l2tlb_release_admission_close_reset_epoch !=
                get_l2tlb_current_reset_epoch()) begin
            `uvm_fatal("MEMBLOCK_L2TLB_RELEASE",
                       $sformatf("raw fence close epoch mismatch close_epoch=%0d current=%0d",
                                 l2tlb_release_admission_close_reset_epoch,
                                 get_l2tlb_current_reset_epoch()))
        end
        if (sample_seq <= l2tlb_release_admission_close_request_sample_seq) begin
            return;
        end
        if (l2tlb_raw_fence_producer_settled_sample_seq != sample_seq) begin
            `uvm_fatal("MEMBLOCK_L2TLB_RELEASE",
                       $sformatf("raw fence close before producer settled sample=%0d settled=%0d",
                                 sample_seq,
                                 l2tlb_raw_fence_producer_settled_sample_seq))
        end
        if (l2tlb_raw_fence_intake_closed) begin
            if (l2tlb_raw_fence_intake_closed_reset_epoch !=
                    get_l2tlb_current_reset_epoch() ||
                l2tlb_raw_fence_intake_closed_generation !=
                    l2tlb_release_admission_close_generation) begin
                `uvm_fatal("MEMBLOCK_L2TLB_RELEASE",
                           "raw fence intake close provenance changed")
            end
            return;
        end
        l2tlb_raw_fence_intake_closed = 1'b1;
        l2tlb_raw_fence_intake_closed_reset_epoch =
            get_l2tlb_current_reset_epoch();
        l2tlb_raw_fence_intake_closed_generation =
            l2tlb_release_admission_close_generation;
        l2tlb_raw_fence_intake_cutoff_sample_seq = sample_seq;
    endfunction:close_dispatch_raw_fence_intake_for_release

    // Abstract function: check the exact producer-close proof required by the
    // release gate.  No-dispatch has no raw-fence producer to close.
    function bit dispatch_raw_fence_intake_closed_for_release(
        input longint unsigned generation,
        input longint unsigned reset_epoch);
        if (!dispatch_l2tlb_lookup_active) begin
            return 1'b1;
        end
        return l2tlb_raw_fence_intake_closed &&
               l2tlb_raw_fence_intake_closed_reset_epoch == reset_epoch &&
               l2tlb_raw_fence_intake_closed_generation == generation &&
               reset_epoch == get_l2tlb_current_reset_epoch() &&
               l2tlb_raw_fence_intake_cutoff_sample_seq >
                   l2tlb_release_admission_close_request_sample_seq;
    endfunction:dispatch_raw_fence_intake_closed_for_release

    // Abstract function: report whether the single transport sample slot is
    // reusable.  The driver is the only component that may publish/recycle
    // this proof; the package never infers it from a UVM item handle.
    function bit l2tlb_transport_sample_mailbox_empty();
        return l2tlb_transport_sample_mailbox_empty_state;
    endfunction:l2tlb_transport_sample_mailbox_empty

    function void mark_l2tlb_transport_sample_mailbox_nonempty();
        l2tlb_transport_sample_mailbox_empty_state = 1'b0;
    endfunction:mark_l2tlb_transport_sample_mailbox_nonempty

    function void mark_l2tlb_transport_sample_mailbox_empty();
        l2tlb_transport_sample_mailbox_empty_state = 1'b1;
    endfunction:mark_l2tlb_transport_sample_mailbox_empty

    function bit l2tlb_transport_monitor_drain_done(
        input longint unsigned reset_epoch,
        input longint unsigned transport_sample_seq);
        return monitor_final_sample_settled(reset_epoch, transport_sample_seq);
    endfunction:l2tlb_transport_monitor_drain_done

    function bit release_grantable(input string owner_name,
                                   input longint unsigned reset_epoch);
        longint unsigned generation;

        if (!l2tlb_lifecycle_owner_claimed ||
            l2tlb_lifecycle_owner_name != owner_name ||
            reset_epoch != get_l2tlb_current_reset_epoch() ||
            l2tlb_reset_active()) begin
            return 1'b0;
        end
        if (reset_epoch != 0 &&
            !l2tlb_post_reset_baseline_done(reset_epoch)) begin
            return 1'b0;
        end
        generation = l2tlb_release_admission_close_generation;
        if (!l2tlb_release_admission_close_requested ||
            generation == 0 ||
            l2tlb_release_admission_request_owner_name != owner_name ||
            l2tlb_release_admission_close_reset_epoch != reset_epoch ||
            !l2tlb_release_admission_closed ||
            l2tlb_release_admission_owner_name != owner_name ||
            l2tlb_release_admission_closed_generation != generation ||
            !l2tlb_response_drain_done ||
            l2tlb_response_drain_owner_name != owner_name ||
            l2tlb_response_drain_generation != generation ||
            !l2tlb_release_final_inactive_item_done ||
            l2tlb_release_final_inactive_generation != generation ||
            l2tlb_release_final_inactive_transport_sample_seq == 0 ||
            !l2tlb_transport_monitor_drain_done(
                reset_epoch, l2tlb_release_final_inactive_transport_sample_seq) ||
            !l2tlb_release_closing ||
            l2tlb_release_closing_owner_name != owner_name ||
            l2tlb_release_closing_generation != generation ||
            l2tlb_transport_sample_recycle_done_seq !=
                l2tlb_release_final_inactive_transport_sample_seq ||
            !l2tlb_transport_sample_mailbox_empty() ||
            !dispatch_l2tlb_live_entry_drain_done() ||
            !dispatch_raw_fence_intake_closed_for_release(
                generation, reset_epoch)) begin
            return 1'b0;
        end
        return 1'b1;
    endfunction:release_grantable

    function bit grant_l2tlb_final_release();
        string owner_name;
        longint unsigned current_epoch;
        longint unsigned current_generation;

        if (!l2tlb_lifecycle_owner_claimed) begin
            // No owner means there is no grant to issue.  This is not a
            // successful release and must not wake a future owner.
            return 1'b0;
        end
        if (l2tlb_reset_active()) begin
            return 1'b0;
        end
        owner_name = l2tlb_lifecycle_owner_name;
        current_epoch = get_l2tlb_current_reset_epoch();
        current_generation = l2tlb_release_admission_close_generation;
        if (l2tlb_release_granted) begin
            if (l2tlb_release_grant_owner_name != owner_name ||
                l2tlb_release_grant_reset_epoch != current_epoch ||
                l2tlb_release_grant_generation != current_generation ||
                !release_grantable(owner_name, current_epoch)) begin
                `uvm_fatal("MEMBLOCK_L2TLB_RELEASE",
                           $sformatf("existing release grant is no longer valid owner=%s grant_owner=%s epoch=%0d/%0d generation=%0d/%0d",
                                     owner_name, l2tlb_release_grant_owner_name,
                                     current_epoch, l2tlb_release_grant_reset_epoch,
                                     current_generation, l2tlb_release_grant_generation))
            end
            return 1'b1;
        end
        if (!release_grantable(owner_name, current_epoch)) begin
            return 1'b0;
        end
        l2tlb_release_granted = 1'b1;
        l2tlb_release_grant_owner_name = owner_name;
        l2tlb_release_grant_reset_epoch = current_epoch;
        l2tlb_release_grant_generation = current_generation;
        get_l2tlb_release_state_changed_ev().trigger();
        // A return value of 1 means that a valid grant is now available.  A
        // repeated call is idempotent and also returns 1 without re-triggering.
        return 1'b1;
    endfunction:grant_l2tlb_final_release

    task automatic wait_for_l2tlb_release_grant_or_reset(
        input string owner_name,
        input longint unsigned expected_reset_epoch,
        input longint unsigned expected_generation,
        output bit granted);
        granted = 1'b0;
        forever begin
            // Reset has priority over a stale grant.  The reset publisher
            // triggers the same event, so this branch also guarantees that a
            // waiter cannot remain blocked after grant invalidation.
            if (l2tlb_reset_active() ||
                get_l2tlb_current_reset_epoch() != expected_reset_epoch) begin
                granted = 1'b0;
                return;
            end
            if (l2tlb_release_granted) begin
                if (l2tlb_release_grant_owner_name != owner_name ||
                    l2tlb_release_grant_reset_epoch != expected_reset_epoch ||
                    l2tlb_release_grant_generation != expected_generation ||
                    !release_grantable(owner_name, expected_reset_epoch)) begin
                    `uvm_fatal("MEMBLOCK_L2TLB_RELEASE",
                               $sformatf("invalid release grant owner=%s grant_owner=%s epoch=%0d/%0d gen=%0d/%0d",
                                         owner_name,
                                         l2tlb_release_grant_owner_name,
                                         expected_reset_epoch,
                                         l2tlb_release_grant_reset_epoch,
                                         expected_generation,
                                         l2tlb_release_grant_generation))
                end
                granted = 1'b1;
                return;
            end
            get_l2tlb_release_state_changed_ev().wait_ptrigger();
        end
    endtask:wait_for_l2tlb_release_grant_or_reset

    function longint unsigned note_l2tlb_flush_event(input time sample_time,
                                                      input bit [1:0] reason_mask = MEMBLOCK_L2TLB_REASON_FENCE);
        memblock_l2tlb_event_record_t event_record;

        if (!dut_sample_time_valid || dut_sample_seq == 0) begin
            `uvm_fatal("MEMBLOCK_L2TLB_SAMPLE",
                       "cannot record an L2TLB event before the CSR sample anchor")
        end
        if (reason_mask == 2'b00 ||
            (reason_mask & ~(MEMBLOCK_L2TLB_REASON_CSR |
                             MEMBLOCK_L2TLB_REASON_FENCE)) != 2'b00) begin
            `uvm_fatal("MEMBLOCK_L2TLB_EVENT",
                       $sformatf("invalid L2TLB event reason mask=0x%0h", reason_mask))
        end
        // The first producer may call this function before publishing its
        // producer-done bit.  Establish the reason ledger for this sample at
        // the event boundary, while preserving the missed-barrier check.
        if (sample_producer_active_seq != dut_sample_seq) begin
            if (sample_producer_active_seq != 0 &&
                sample_producer_done_mask != 2'b11) begin
                `uvm_fatal("MEMBLOCK_L2TLB_EVENT",
                           $sformatf("flush reason advanced before producer barrier closed sample=%0d mask=0x%0h new_sample=%0d reason=0x%0h",
                                     sample_producer_active_seq,
                                     sample_producer_done_mask,
                                     dut_sample_seq,
                                     reason_mask))
            end
            sample_producer_active_seq = dut_sample_seq;
            sample_producer_done_mask = 2'b00;
            sample_producer_reason_mask = 2'b00;
        end
        if ((sample_producer_reason_mask & reason_mask) != 2'b00) begin
            `uvm_fatal("MEMBLOCK_L2TLB_EVENT",
                       $sformatf("duplicate L2TLB flush reason sample=%0d old_reason=0x%0h new_reason=0x%0h",
                                 dut_sample_seq,
                                 sample_producer_reason_mask,
                                 reason_mask))
        end
        if (l2tlb_flush_event_history.size() != 0 &&
            l2tlb_flush_event_history[$].anchor_sample_seq == dut_sample_seq) begin
            l2tlb_flush_event_history[$].reason_mask |= reason_mask;
            l2tlb_flush_event_history[$].sample_time = sample_time;
            l2tlb_flush_event_seq = l2tlb_flush_event_history[$].event_seq;
            l2tlb_flush_event_reason_mask = l2tlb_flush_event_history[$].reason_mask;
            l2tlb_flush_sample_time = sample_time;
            l2tlb_flush_event_valid = 1'b1;
            sample_producer_reason_mask |= reason_mask;
            return l2tlb_flush_event_seq;
        end
        if (!dispatch_l2tlb_lookup_active) begin
            // No-dispatch topology has no response-side event history. Keep
            // the producer reason/watermark only for the sample barrier.
            sample_producer_reason_mask |= reason_mask;
            return MEMBLOCK_L2TLB_EVENT_SEQ_NONE;
        end
        if (l2tlb_flush_event_history.size() >= `MEMBLOCK_L2TLB_EVENT_HISTORY_MAX_DEPTH) begin
            `uvm_fatal("MEMBLOCK_L2TLB_EVENT",
                       $sformatf("L2TLB event history exceeds bound=%0d",
                                 `MEMBLOCK_L2TLB_EVENT_HISTORY_MAX_DEPTH))
        end
        last_allocated_l2tlb_event_seq++;
        if (last_allocated_l2tlb_event_seq == MEMBLOCK_L2TLB_EVENT_SEQ_NONE) begin
            `uvm_fatal("MEMBLOCK_L2TLB_EVENT", "L2TLB event sequence wrapped to NONE")
        end
        event_record.event_seq = last_allocated_l2tlb_event_seq;
        event_record.reason_mask = reason_mask;
        event_record.anchor_sample_seq = dut_sample_seq;
        event_record.sample_time = sample_time;
        l2tlb_flush_event_history.push_back(event_record);
        l2tlb_flush_event_seq = event_record.event_seq;
        l2tlb_flush_event_reason_mask = reason_mask;
        l2tlb_flush_sample_time = sample_time;
        l2tlb_flush_event_valid = 1'b1;
        sample_producer_reason_mask |= reason_mask;
        return event_record.event_seq;
    endfunction:note_l2tlb_flush_event

    function void get_latest_l2tlb_flush_event(output longint unsigned event_seq,
                                                output time sample_time,
                                                output bit valid);
        event_seq = l2tlb_flush_event_seq;
        sample_time = l2tlb_flush_sample_time;
        valid = l2tlb_flush_event_valid;
    endfunction:get_latest_l2tlb_flush_event

    function bit get_l2tlb_event_after(input longint unsigned cursor,
                                       output memblock_l2tlb_event_record_t event_record);
        longint unsigned expected_seq;

        event_record = '{default:'0};
        expected_seq = cursor + 1;
        foreach (l2tlb_flush_event_history[idx]) begin
            if (l2tlb_flush_event_history[idx].event_seq > cursor) begin
                if (l2tlb_flush_event_history[idx].event_seq != expected_seq) begin
                    `uvm_fatal("MEMBLOCK_L2TLB_EVENT",
                               $sformatf("L2TLB event sequence gap cursor=%0d expected=%0d actual=%0d history_index=%0d",
                                         cursor,
                                         expected_seq,
                                         l2tlb_flush_event_history[idx].event_seq,
                                         idx))
                end
                event_record = l2tlb_flush_event_history[idx];
                return 1'b1;
            end
        end
        return 1'b0;
    endfunction:get_l2tlb_event_after

    function void retire_l2tlb_event_history_prefix(input longint unsigned cursor);
        if (cursor > last_allocated_l2tlb_event_seq) begin
            `uvm_fatal("MEMBLOCK_L2TLB_EVENT",
                       $sformatf("event cursor=%0d exceeds last allocated=%0d",
                                 cursor, last_allocated_l2tlb_event_seq))
        end
        while (l2tlb_flush_event_history.size() != 0 &&
               l2tlb_flush_event_history[0].event_seq <= cursor) begin
            l2tlb_flush_event_history.pop_front();
        end
        response_owner_event_cursor = cursor;
    endfunction:retire_l2tlb_event_history_prefix

    function void mark_l2tlb_sample_producer_done(input longint unsigned sample_seq,
                                                   input bit [1:0] producer_kind);
        bit [1:0] required_mask;
        required_mask = 2'b11;
        if (!dut_sample_time_valid || sample_seq != dut_sample_seq) begin
            `uvm_fatal("MEMBLOCK_L2TLB_SAMPLE",
                       $sformatf("producer sample mismatch producer=0x%0h sample=%0d current=%0d",
                                 producer_kind, sample_seq, dut_sample_seq))
        end
        if (producer_kind == 2'b00 ||
            (producer_kind & ~required_mask) != 2'b00 ||
            (producer_kind & (producer_kind - 1'b1)) != 2'b00) begin
            `uvm_fatal("MEMBLOCK_L2TLB_SAMPLE",
                       $sformatf("invalid producer kind=0x%0h", producer_kind))
        end
        if (producer_kind == 2'b10) begin
            // The fence monitor is the caller of this producer barrier. Its
            // completion is therefore also the raw-fence producer watermark;
            // no second sample writer is introduced here.
            mark_l2tlb_raw_fence_producer_settled(sample_seq);
            close_dispatch_raw_fence_intake_for_release(sample_seq);
        end
        if (sample_producer_active_seq != sample_seq) begin
            if (sample_producer_active_seq != 0 &&
                sample_producer_done_mask != required_mask) begin
                `uvm_fatal("MEMBLOCK_L2TLB_SAMPLE",
                           $sformatf("producer barrier missed sample=%0d mask=0x%0h",
                                     sample_producer_active_seq, sample_producer_done_mask))
            end
            sample_producer_active_seq = sample_seq;
            sample_producer_done_mask = 2'b00;
            sample_producer_reason_mask = 2'b00;
        end
        if ((sample_producer_done_mask & producer_kind) != 2'b00) begin
            `uvm_fatal("MEMBLOCK_L2TLB_SAMPLE",
                       $sformatf("producer kind repeated sample=%0d kind=0x%0h",
                                 sample_seq, producer_kind))
        end
        sample_producer_done_mask |= producer_kind;
        if (sample_producer_done_mask == required_mask) begin
            lifecycle_event_published_seq = sample_seq;
        end
    endfunction:mark_l2tlb_sample_producer_done

    function bit l2tlb_sample_ready(input longint unsigned sample_seq);
        return sample_seq != 0 &&
               csr_history_published_seq >= sample_seq &&
               lifecycle_event_published_seq >= sample_seq;
    endfunction:l2tlb_sample_ready

    function longint unsigned get_l2tlb_lifecycle_event_published_seq();
        return lifecycle_event_published_seq;
    endfunction:get_l2tlb_lifecycle_event_published_seq

    // 抽象职责：发布 CSR monitor 已观察到的 runtime snapshot。当前 control epoch
    // ready 后的首份 sample 即使 payload 不变也强制发布并登记 baseline；后续仍只在
    // payload 改变时递增，避免旧 snapshot 被新 action 当作当前代完成证据。
    function void publish_runtime_csr_snapshot(input dispatch_raw_csr_t item,
                                               input bit payload_changed);
        bit force_current_control_baseline;

        force_current_control_baseline = control_runtime_ready_for_current_epoch() &&
                                         !control_csr_runtime_baseline.valid;
        if (item.valid && (payload_changed || force_current_control_baseline)) begin
            runtime_csr_snapshot = item;
            runtime_csr_snapshot_valid = 1'b1;
            runtime_csr_snapshot_seq++;
            if (force_current_control_baseline) begin
                control_csr_runtime_baseline.valid = 1'b1;
                control_csr_runtime_baseline.reset_epoch = control_reset_epoch;
                control_csr_runtime_baseline.first_snapshot_seq = runtime_csr_snapshot_seq;
            end
        end
    endfunction:publish_runtime_csr_snapshot

    function bit get_latest_runtime_csr_snapshot(output dispatch_raw_csr_t item,
                                                  output int unsigned seq);
        seq = runtime_csr_snapshot_seq;
        if (!runtime_csr_snapshot_valid) begin
            item = make_empty_raw_csr();
            return 1'b0;
        end
        item = runtime_csr_snapshot;
        return 1'b1;
    endfunction:get_latest_runtime_csr_snapshot

    function void publish_csr_full_snapshot(
        input bit [MEMBLOCK_CSR_FULL_PAYLOAD_BITS-1:0] payload,
        input longint unsigned sample_seq,
        input time sample_time
    );
        if (sample_seq == 0) begin
            `uvm_fatal("MEMBLOCK_CSR_SNAPSHOT", "full CSR snapshot requires a non-zero sample")
        end
        csr_full_snapshot.valid = 1'b1;
        csr_full_snapshot.payload = payload;
        csr_full_snapshot.sample_seq = sample_seq;
        csr_full_snapshot.sample_time = sample_time;
    endfunction:publish_csr_full_snapshot

    function bit get_latest_csr_full_snapshot(output memblock_csr_full_snapshot_t item);
        item = csr_full_snapshot;
        return csr_full_snapshot.valid;
    endfunction:get_latest_csr_full_snapshot

    // 抽象职责：由 ctrl monitor 为每个有效 DUT sample 发布 sbIsEmpty 的 latest
    // 事实。序号即使 level 不变也递增，使 flushSb request 可严格要求 sendover 后
    // 的新 sample；该 helper 不判断当前是否存在控制 action。
    function void publish_control_sb_is_empty_observation(
        input bit level,
        input longint unsigned sample_seq
    );
        if (sample_seq == 0) begin
            `uvm_fatal("MEMBLOCK_CONTROL_OBSERVATION",
                       "sbIsEmpty observation has zero sample sequence")
        end
        control_sb_is_empty_observation.valid = 1'b1;
        control_sb_is_empty_observation.level = level;
        control_sb_is_empty_observation.observation_seq++;
        control_sb_is_empty_observation.sample_seq = sample_seq;
    endfunction:publish_control_sb_is_empty_observation

    function bit get_latest_control_sb_is_empty_observation(
        output memblock_control_level_observation_t observation
    );
        observation = control_sb_is_empty_observation;
        return observation.valid;
    endfunction:get_latest_control_sb_is_empty_observation

    // 抽象职责：由 DCache agent monitor 发布 L2 flush done 的 owner-neutral level
    // 事实。check_store 在 ASSERT/RELEASE 边界冻结 observation_seq 后，只消费
    // io_l2_flush_done 产生的新 high/low；ctrl monitor 的 TopToBackendBypass 观察
    // 不是本控制协议的完成源，禁止调用本函数。
    function void publish_control_l2_flush_done_observation(
        input logic level,
        input longint unsigned sample_seq
    );
        if (sample_seq == 0) begin
            `uvm_fatal("MEMBLOCK_CONTROL_OBSERVATION",
                       "L2 flush done observation has zero sample sequence")
        end
        if (is_hard_xz_check_en() && level !== 1'b0 && level !== 1'b1) begin
            report_hard_xz_error("MEMBLOCK_CONTROL_OBSERVATION",
                                 "L2 flush done observation is X/Z");
        end
        control_l2_flush_done_observation.valid = 1'b1;
        control_l2_flush_done_observation.level = level;
        control_l2_flush_done_observation.observation_seq++;
        control_l2_flush_done_observation.sample_seq = sample_seq;
    endfunction:publish_control_l2_flush_done_observation

    function bit get_latest_control_l2_flush_done_observation(
        output memblock_control_level_observation_t observation
    );
        observation = control_l2_flush_done_observation;
        return observation.valid;
    endfunction:get_latest_control_l2_flush_done_observation

    function void push_raw_vec_wb(input dispatch_raw_vec_wb_t item);
        if (dispatch_monitor_capture_en && item.valid) raw_vec_wb_q.push_back(item);
    endfunction

    function bit pop_raw_vec_wb(output dispatch_raw_vec_wb_t item);
        item='{default:'0};
        if (raw_vec_wb_q.size()==0) return 0;
        item=raw_vec_wb_q.pop_front();
        return 1;
    endfunction

    function void push_raw_int_wb(input dispatch_raw_int_wb_t item);
        if (dispatch_monitor_capture_en && item.valid) begin
            raw_int_wb_q.push_back(item);
        end
    endfunction:push_raw_int_wb

    function bit pop_raw_int_wb(output dispatch_raw_int_wb_t item);
        if (raw_int_wb_q.size() == 0) begin
            item = make_empty_raw_int_wb();
            return 1'b0;
        end
        item = raw_int_wb_q.pop_front();
        return 1'b1;
    endfunction:pop_raw_int_wb

    function void push_raw_iq_feedback(input dispatch_raw_iq_feedback_t item);
        if (dispatch_monitor_capture_en && item.valid) begin
            raw_iq_feedback_q.push_back(item);
        end
    endfunction:push_raw_iq_feedback

    function bit pop_raw_iq_feedback(output dispatch_raw_iq_feedback_t item);
        if (raw_iq_feedback_q.size() == 0) begin
            item = make_empty_raw_iq_feedback();
            return 1'b0;
        end
        item = raw_iq_feedback_q.pop_front();
        return 1'b1;
    endfunction:pop_raw_iq_feedback

    function void push_raw_ctrl(input dispatch_raw_ctrl_t item);
        if (dispatch_monitor_capture_en && item.valid) begin
            raw_ctrl_q.push_back(item);
        end
    endfunction:push_raw_ctrl

    function bit pop_raw_ctrl(output dispatch_raw_ctrl_t item);
        if (raw_ctrl_q.size() == 0) begin
            item = make_empty_raw_ctrl();
            return 1'b0;
        end
        item = raw_ctrl_q.pop_front();
        return 1'b1;
    endfunction:pop_raw_ctrl

    function void push_deferred_raw_ctrl(input dispatch_raw_ctrl_t item);
        // 该 raw 已经在 monitor capture 开启时进入 deferred 阶段；后续即使
        // capture 开关变化，也不能丢失等待重试的事实。
        if (item.valid) begin
            deferred_raw_ctrl_q.push_back(item);
        end
    endfunction:push_deferred_raw_ctrl

    function bit peek_deferred_raw_ctrl(output dispatch_raw_ctrl_t item);
        if (deferred_raw_ctrl_q.size() == 0) begin
            item = make_empty_raw_ctrl();
            return 1'b0;
        end
        item = deferred_raw_ctrl_q[0];
        return 1'b1;
    endfunction:peek_deferred_raw_ctrl

    function bit pop_deferred_raw_ctrl(output dispatch_raw_ctrl_t item);
        if (deferred_raw_ctrl_q.size() == 0) begin
            item = make_empty_raw_ctrl();
            return 1'b0;
        end
        item = deferred_raw_ctrl_q.pop_front();
        return 1'b1;
    endfunction:pop_deferred_raw_ctrl

    function longint unsigned advance_dut_global_sample(input longint unsigned sample_time);
        if (!dut_sample_time_valid) begin
            dut_sample_time = sample_time;
            dut_sample_time_valid = 1'b1;
            dut_sample_seq = 1;
        end else if (sample_time <= dut_sample_time) begin
            `uvm_fatal("MEMBLOCK_SAMPLE_SEQ",
                       $sformatf("CSR monitor advanced sample at non-increasing time: previous=%0d current=%0d",
                                 dut_sample_time, sample_time))
        end else begin
            if (sample_producer_active_seq != 0 &&
                sample_producer_active_seq == dut_sample_seq &&
                sample_producer_done_mask != 2'b11) begin
                `uvm_fatal("MEMBLOCK_L2TLB_SAMPLE",
                           $sformatf("CSR monitor advanced before producer barrier closed sample=%0d mask=0x%0h",
                                     dut_sample_seq, sample_producer_done_mask))
            end
            dut_sample_time = sample_time;
            dut_sample_seq++;
        end
        l2tlb_sample_anchor_valid = 1'b1;
        return dut_sample_seq;
    endfunction:advance_dut_global_sample

    // Non-CSR consumers must use this side-effect-free accessor. Keeping the
    // old name out of the package prevents accidental reintroduction of a
    // second sample writer.
    function longint unsigned peek_current_dut_global_sample();
        return dut_sample_seq;
    endfunction:peek_current_dut_global_sample

    function void publish_lsq_pending_diag(
        input bit pending_ptr_flag,
        input bit [`MEMBLOCK_DUT_ROB_VALUE_W-1:0] pending_ptr_value,
        input bit pending_mmio_old,
        input bit pending_st,
        input bit [`MEMBLOCK_SQ_DEQ_COUNT_W-1:0] commit,
        input bit has_commit,
        input bit has_fault_head);
        lsq_pending_diag.valid = 1'b1;
        lsq_pending_diag.sample_seq = dut_sample_seq;
        lsq_pending_diag.service_cycle = dispatch_service_cycle;
        lsq_pending_diag.pending_ptr_flag = pending_ptr_flag;
        lsq_pending_diag.pending_ptr_value = pending_ptr_value;
        lsq_pending_diag.pending_mmio_old = pending_mmio_old;
        lsq_pending_diag.pending_st = pending_st;
        lsq_pending_diag.commit = commit;
        lsq_pending_diag.has_commit = has_commit;
        lsq_pending_diag.has_fault_head = has_fault_head;
    endfunction:publish_lsq_pending_diag

    function bit peek_lsq_pending_diag(
        output memblock_lsq_pending_diag_t item);
        item = lsq_pending_diag;
        return lsq_pending_diag.valid;
    endfunction:peek_lsq_pending_diag

    task automatic wait_for_l2tlb_sample_anchor(input longint unsigned sample_time,
                                                 output longint unsigned sample_seq);
        sample_seq = 0;
        for (int unsigned delta = 0;
             delta <= `MEMBLOCK_L2TLB_SAMPLE_PROBE_MAX_DELTA;
             delta++) begin
            if (dut_sample_time_valid && dut_sample_time == sample_time) begin
                sample_seq = dut_sample_seq;
                return;
            end
            // Clocking-block producers may publish the anchor from the NBA
            // region of the same edge.  Visit that bounded region before the
            // next delta check; never wait for another clock here.
            uvm_wait_for_nba_region();
            #0;
        end
        `uvm_fatal("MEMBLOCK_SAMPLE_SEQ",
                   $sformatf("no CSR sample anchor at time=%0t after bounded probe=%0d valid=%0d anchor=%0d stored_time=%0t stored_seq=%0d reset_active=%0d reset_backend_done=%0d now=%0t",
                             sample_time, `MEMBLOCK_L2TLB_SAMPLE_PROBE_MAX_DELTA,
                             dut_sample_time_valid, l2tlb_sample_anchor_valid,
                             dut_sample_time, dut_sample_seq,
                             l2tlb_runtime_reset_active, reset_backend_done,
                             $realtime))
        sample_seq = 0;
    endtask:wait_for_l2tlb_sample_anchor

    function void publish_l2tlb_csr_history(input dispatch_raw_csr_t item,
                                             input longint unsigned sample_seq);
        int unsigned slot;

        if (!item.valid || sample_seq == 0 || sample_seq != dut_sample_seq) begin
            `uvm_fatal("MEMBLOCK_L2TLB_CSR",
                       $sformatf("invalid CSR history publish sample=%0d current=%0d valid=%0d",
                                 sample_seq, dut_sample_seq, item.valid))
        end
        slot = sample_seq % 3;
        l2tlb_csr_history[slot].sample_seq = sample_seq;
        l2tlb_csr_history[slot].payload = item;
        l2tlb_csr_history[slot].valid = 1'b1;
        csr_history_published_seq = sample_seq;
    endfunction:publish_l2tlb_csr_history

    function bit get_l2tlb_request_csr_history(input longint unsigned sample_seq,
                                               output dispatch_raw_csr_t item);
        longint signed target_sample;
        int unsigned slot;

        item = make_empty_raw_csr();
        if (sample_seq <= `MEMBLOCK_DUT_L2TLB_CSR_PIPE_STAGES) begin
            return 1'b0;
        end
        target_sample = longint'(sample_seq) -
                        longint'(`MEMBLOCK_DUT_L2TLB_CSR_PIPE_STAGES);
        slot = target_sample % 3;
        if (!l2tlb_csr_history[slot].valid ||
            l2tlb_csr_history[slot].sample_seq != target_sample) begin
            return 1'b0;
        end
        item = l2tlb_csr_history[slot].payload;
        return item.valid;
    endfunction:get_l2tlb_request_csr_history

    function void push_raw_cancel_snapshot(input dispatch_raw_cancel_snapshot_t item);
        if (dispatch_monitor_capture_en) begin
            if (raw_cancel_snapshot_q.size() >= `MEMBLOCK_CANCEL_SNAPSHOT_QUEUE_MAX_DEPTH) begin
                `uvm_fatal("MEMBLOCK_SYNC", $sformatf("raw cancel snapshot queue exceeds compile bound=%0d",
                                                        `MEMBLOCK_CANCEL_SNAPSHOT_QUEUE_MAX_DEPTH))
            end
            raw_cancel_snapshot_q.push_back(item);
        end
    endfunction:push_raw_cancel_snapshot

    function bit pop_raw_cancel_snapshot(output dispatch_raw_cancel_snapshot_t item);
        if (raw_cancel_snapshot_q.size() == 0) begin
            item = make_empty_raw_cancel_snapshot();
            return 1'b0;
        end
        item = raw_cancel_snapshot_q.pop_front();
        return 1'b1;
    endfunction:pop_raw_cancel_snapshot

    function void set_lsq_source_offer_publish_en(input bit enable);
        // 发布暂停期间允许 DUT sample 继续前进。重新开启时从下一份 offer
        // 建立新的连续窗口，但不能跳过仍在 FIFO 中等待结算的旧 offer。
        if (enable && !lsq_source_offer_publish_en) begin
            if (lsq_source_offer_q.size() != 0) begin
                `uvm_fatal("MEMBLOCK_LSQ_SOURCE_OFFER",
                           $sformatf("cannot resume source-offer publication with %0d queued offers",
                                     lsq_source_offer_q.size()))
            end
            lsq_source_offer_first_sample_seq = 0;
            lsq_source_offer_last_sample_seq = 0;
            lsq_source_offer_reset_epoch = 0;
        end
        lsq_source_offer_publish_en = enable;
    endfunction:set_lsq_source_offer_publish_en

    function bit get_lsq_source_offer_publish_en();
        return lsq_source_offer_publish_en;
    endfunction:get_lsq_source_offer_publish_en

    // 仅在 driver 已取得真实 launch 边沿的 sample anchor 后调用；sequence
    // 构造 item 的时刻不参与 target 计算。soft test 复用同一绑定函数。
    function dispatch_lsq_source_offer_t make_lsq_source_offer_at_launch(
        input longint unsigned launch_sample_seq,
        input int unsigned reset_epoch
    );
        dispatch_lsq_source_offer_t item;

        item = '{default:'0};
        item.valid = 1'b1;
        item.launch_sample_seq = launch_sample_seq;
        item.target_sample_seq = launch_sample_seq;
        item.dut_sample_seq = launch_sample_seq + 1;
        item.control_reset_epoch = reset_epoch;
        return item;
    endfunction:make_lsq_source_offer_at_launch

    function void push_lsq_source_offer(input dispatch_lsq_source_offer_t item);
        if (!item.valid || item.launch_sample_seq == 0 ||
            item.target_sample_seq != item.launch_sample_seq ||
            item.dut_sample_seq != item.launch_sample_seq + 1) begin
            `uvm_fatal("MEMBLOCK_LSQ_SOURCE_OFFER", "invalid driver source-offer sample binding")
        end
        if (lsq_source_offer_q.size() >= `MEMBLOCK_CANCEL_SNAPSHOT_QUEUE_MAX_DEPTH) begin
            `uvm_fatal("MEMBLOCK_LSQ_SOURCE_OFFER", "driver source-offer queue overflow")
        end
        if (lsq_source_offer_first_sample_seq != 0 &&
            item.control_reset_epoch == lsq_source_offer_reset_epoch &&
            item.target_sample_seq != lsq_source_offer_last_sample_seq + 1) begin
            `uvm_fatal("MEMBLOCK_LSQ_SOURCE_OFFER",
                       $sformatf("non-contiguous driver offers previous/current=%0d/%0d",
                                 lsq_source_offer_last_sample_seq,
                                 item.target_sample_seq))
        end
        if (lsq_source_offer_first_sample_seq == 0 ||
            item.control_reset_epoch != lsq_source_offer_reset_epoch) begin
            lsq_source_offer_first_sample_seq = item.target_sample_seq;
            lsq_source_offer_reset_epoch = item.control_reset_epoch;
        end
        lsq_source_offer_last_sample_seq = item.target_sample_seq;
        lsq_source_offer_q.push_back(item);
    endfunction:push_lsq_source_offer

    function bit peek_lsq_source_offer(output dispatch_lsq_source_offer_t item);
        if (lsq_source_offer_q.size() == 0) begin
            item = '{default:'0};
            return 1'b0;
        end
        item = lsq_source_offer_q[0];
        return 1'b1;
    endfunction:peek_lsq_source_offer

    function bit pop_lsq_source_offer(output dispatch_lsq_source_offer_t item);
        if (!peek_lsq_source_offer(item)) begin
            return 1'b0;
        end
        void'(lsq_source_offer_q.pop_front());
        return 1'b1;
    endfunction:pop_lsq_source_offer

    function void clear_lsq_source_offers();
        lsq_source_offer_q.delete();
        lsq_source_offer_first_sample_seq = 0;
        lsq_source_offer_last_sample_seq = 0;
        lsq_source_offer_reset_epoch = 0;
    endfunction:clear_lsq_source_offers

    function bit lsq_source_offer_required(input longint unsigned sample_seq,
                                           input int unsigned reset_epoch);
        return lsq_source_offer_publish_en && lsq_source_offer_first_sample_seq != 0 &&
               reset_epoch == lsq_source_offer_reset_epoch &&
               sample_seq >= lsq_source_offer_first_sample_seq;
    endfunction:lsq_source_offer_required

    function int unsigned lsq_source_offer_queue_size();
        return lsq_source_offer_q.size();
    endfunction:lsq_source_offer_queue_size

    function void push_raw_redirect_anchor(input dispatch_raw_redirect_anchor_t item);
        if (dispatch_monitor_capture_en && item.valid) begin
            if (raw_redirect_anchor_q.size() >= `MEMBLOCK_CANCEL_RECORD_MAX_DEPTH) begin
                `uvm_fatal("MEMBLOCK_SYNC", $sformatf("raw redirect anchor queue exceeds compile bound=%0d",
                                                        `MEMBLOCK_CANCEL_RECORD_MAX_DEPTH))
            end
            raw_redirect_anchor_q.push_back(item);
        end
    endfunction:push_raw_redirect_anchor

    function bit pop_raw_redirect_anchor(output dispatch_raw_redirect_anchor_t item);
        if (raw_redirect_anchor_q.size() == 0) begin
            item = make_empty_raw_redirect_anchor();
            return 1'b0;
        end
        item = raw_redirect_anchor_q.pop_front();
        return 1'b1;
    endfunction:pop_raw_redirect_anchor

    function void push_raw_csr(input dispatch_raw_csr_t item);
        if (dispatch_monitor_capture_en && item.valid &&
            runtime_csr_snapshot_valid &&
            (!latest_raw_csr_valid ||
             latest_raw_csr_seq != runtime_csr_snapshot_seq)) begin
            latest_raw_csr = item;
            latest_raw_csr_valid = 1'b1;
            latest_raw_csr_seq = runtime_csr_snapshot_seq;
        end
    endfunction:push_raw_csr

    function bit get_latest_raw_csr(output dispatch_raw_csr_t item,
                                    output int unsigned seq);
        seq = latest_raw_csr_seq;
        if (!latest_raw_csr_valid) begin
            item = make_empty_raw_csr();
            return 1'b0;
        end
        item = latest_raw_csr;
        return 1'b1;
    endfunction:get_latest_raw_csr

    // 中文注释：generic CSR write 的 producer 是 CSR monitor；该事件独立于 dispatch
    // semantic capture gate，确保静态 Sv39 或早期 PMP/PMA 写也能按 sample 顺序回放。
    // helper 不解释 CSR 地址，也不改变 PMA/PMP 表，语义由 common_data 的严格
    // sample-order consumer 负责。
    // Report-free producer contract used by directed boundary tests and by the
    // production wrapper before any queue/counter/revision mutation.
    function bit precheck_raw_pma_pmp_csr_write_push(
        input dispatch_raw_pma_pmp_csr_write_t item
    );
        return item.valid &&
               item.sample_seq != 0 &&
               item.sample_seq <= MEMBLOCK_PMA_PMP_MAX_U64 - 2 &&
               pma_pmp_csr_epoch_is_current(item.reset_epoch) &&
               raw_pma_pmp_csr_write_produced_count != MEMBLOCK_PMA_PMP_MAX_U64 &&
               pma_pmp_csr_revision_can_advance(raw_pma_pmp_csr_write_revision);
    endfunction:precheck_raw_pma_pmp_csr_write_push

    function bit push_raw_pma_pmp_csr_write(
        input dispatch_raw_pma_pmp_csr_write_t item
    );
        if (!precheck_raw_pma_pmp_csr_write_push(item)) begin
            `uvm_fatal("MEMBLOCK_SYNC", $sformatf(
                "invalid PMA/PMP CSR write valid=%0d sample=%0d event_epoch=%0d current_epoch=%0d lifecycle=%0d reset=%0d produced=%0d revision=%0d",
                item.valid,
                item.sample_seq, item.reset_epoch, l2tlb_current_reset_epoch,
                l2tlb_testcase_lifecycle_initialized, l2tlb_runtime_reset_active,
                raw_pma_pmp_csr_write_produced_count,
                raw_pma_pmp_csr_write_revision))
            return 1'b0;
        end
        raw_pma_pmp_csr_write_q.push_back(item);
        raw_pma_pmp_csr_write_produced_count++;
        bump_raw_pma_pmp_csr_write_revision();
        return 1'b1;
    endfunction:push_raw_pma_pmp_csr_write

    // 抽象职责：CSR monitor 对一笔真实 CSR write 先完成场景 owner/watermark
    // 校验，再原子发布 generic PMA/PMP replay event。前置校验失败时不得入队。
    function bit publish_raw_pma_pmp_csr_write_observation(
        input bit [11:0] addr,
        input bit [63:0] data,
        input longint unsigned sample_seq,
        input time sample_time,
        input uvm_object owner
    );
        dispatch_raw_pma_pmp_csr_write_t item;

        item = make_empty_raw_pma_pmp_csr_write();
        item.valid = 1'b1;
        item.addr = addr;
        item.data = data;
        item.sample_seq = sample_seq;
        item.sample_time = sample_time;
        item.reset_epoch = get_l2tlb_current_reset_epoch();
        if (!precheck_raw_pma_pmp_csr_write_push(item)) begin
            `uvm_fatal("MEMBLOCK_SYNC", "PMA/PMP CSR observation failed generic FIFO precheck")
            return 1'b0;
        end
        if (!publish_pbmt_rf_pmp_write_observation(
                addr, data, sample_seq, owner)) begin
            return 1'b0;
        end
        return push_raw_pma_pmp_csr_write(item);
    endfunction:publish_raw_pma_pmp_csr_write_observation

    function bit peek_raw_pma_pmp_csr_write(
        output dispatch_raw_pma_pmp_csr_write_t item
    );
        if (raw_pma_pmp_csr_write_q.size() == 0) begin
            item = make_empty_raw_pma_pmp_csr_write();
            return 1'b0;
        end
        item = raw_pma_pmp_csr_write_q[0];
        return 1'b1;
    endfunction:peek_raw_pma_pmp_csr_write

    function bit pop_raw_pma_pmp_csr_write(
        output dispatch_raw_pma_pmp_csr_write_t item
    );
        if (!peek_raw_pma_pmp_csr_write(item)) begin
            return 1'b0;
        end
        item = raw_pma_pmp_csr_write_q.pop_front();
        bump_raw_pma_pmp_csr_write_revision();
        return 1'b1;
    endfunction:pop_raw_pma_pmp_csr_write

    function int unsigned raw_pma_pmp_csr_write_size();
        return raw_pma_pmp_csr_write_q.size();
    endfunction:raw_pma_pmp_csr_write_size

    function bit peek_raw_pma_pmp_csr_write_at(
        input int unsigned index,
        output dispatch_raw_pma_pmp_csr_write_t item
    );
        if (index >= raw_pma_pmp_csr_write_q.size()) begin
            item = make_empty_raw_pma_pmp_csr_write();
            return 1'b0;
        end
        item = raw_pma_pmp_csr_write_q[index];
        return item.valid;
    endfunction:peek_raw_pma_pmp_csr_write_at

    function longint unsigned get_raw_pma_pmp_csr_write_revision();
        return raw_pma_pmp_csr_write_revision;
    endfunction:get_raw_pma_pmp_csr_write_revision

    function bit precheck_raw_pma_pmp_csr_write_prefix(
        input longint unsigned expected_revision,
        input dispatch_raw_pma_pmp_csr_write_t expected_events[$]
    );
        longint unsigned expected_count64;
        longint unsigned queued_count64;
        expected_count64 = $unsigned(expected_events.size());
        queued_count64 = $unsigned(raw_pma_pmp_csr_write_q.size());
        if (expected_revision != raw_pma_pmp_csr_write_revision ||
            queued_count64 < expected_count64 ||
            !pma_pmp_csr_revision_can_advance(raw_pma_pmp_csr_write_revision)) begin
            return 1'b0;
        end
        foreach (expected_events[index]) begin
            if (raw_pma_pmp_csr_write_q[index] != expected_events[index]) begin
                return 1'b0;
            end
        end
        return 1'b1;
    endfunction:precheck_raw_pma_pmp_csr_write_prefix

    function void commit_raw_pma_pmp_csr_write_prefix(
        input longint unsigned count
    );
        dispatch_raw_pma_pmp_csr_write_t ignored_item;
        for (longint unsigned index = 0; index < count; index++) begin
            ignored_item = raw_pma_pmp_csr_write_q.pop_front();
        end
        raw_pma_pmp_csr_write_revision++;
    endfunction:commit_raw_pma_pmp_csr_write_prefix

    // runtime reset 的 replay owner 调用；只清本 FIFO 与本 epoch 计数。
    function void reset_raw_pma_pmp_csr_writes();
        if (!pma_pmp_csr_revision_can_advance(raw_pma_pmp_csr_write_revision)) begin
            `uvm_fatal("MEMBLOCK_SYNC", "raw PMA/PMP CSR FIFO revision has no next live value on reset")
            return;
        end
        raw_pma_pmp_csr_write_q.delete();
        raw_pma_pmp_csr_write_produced_count = 0;
        bump_raw_pma_pmp_csr_write_revision();
    endfunction:reset_raw_pma_pmp_csr_writes

    // Abstract responsibility: copy one immutable CSR sample into a raw fence
    // from the same DUT sample/reset epoch. It never changes FIFO order and
    // does not decide whether the fence should invalidate an entry.
    function dispatch_raw_sfence_t bind_raw_sfence_context(
        input dispatch_raw_sfence_t item,
        input memblock_l2tlb_sfence_csr_context_t context);
        dispatch_raw_sfence_t bound_item;

        bound_item = item;
        if (!context.valid || item.sample_seq != context.sample_seq) begin
            return bound_item;
        end
        if (item.reset_epoch != context.reset_epoch) begin
            `uvm_fatal("MEMBLOCK_L2TLB_SFENCE_CONTEXT",
                       $sformatf("raw/context reset epoch mismatch raw=%0d context=%0d sample=%0d",
                                 item.reset_epoch, context.reset_epoch,
                                 item.sample_seq))
        end
        if (item.context_valid) begin
            if (item.context_reset_epoch != context.reset_epoch ||
                item.csr_sample_seq != context.sample_seq ||
                item.priv_virt_at_sample != context.priv_virt_at_sample ||
                item.hgatp_vmid_at_sample != context.hgatp_vmid_at_sample ||
                item.satp_mode_at_sample != context.satp_mode_at_sample ||
                item.vsatp_mode_at_sample != context.vsatp_mode_at_sample ||
                item.hgatp_mode_at_sample != context.hgatp_mode_at_sample) begin
                `uvm_fatal("MEMBLOCK_L2TLB_SFENCE_CONTEXT",
                           $sformatf("raw fence context changed sample=%0d", item.sample_seq))
            end
            return bound_item;
        end
        bound_item.context_valid = 1'b1;
        bound_item.context_reset_epoch = context.reset_epoch;
        bound_item.priv_virt_at_sample = context.priv_virt_at_sample;
        bound_item.hgatp_vmid_at_sample = context.hgatp_vmid_at_sample;
        bound_item.satp_mode_at_sample = context.satp_mode_at_sample;
        bound_item.vsatp_mode_at_sample = context.vsatp_mode_at_sample;
        bound_item.hgatp_mode_at_sample = context.hgatp_mode_at_sample;
        bound_item.csr_sample_seq = context.sample_seq;
        return bound_item;
    endfunction:bind_raw_sfence_context

    // Abstract responsibility: publish the CSR context that interprets raw
    // SFENCE/HFENCE bits for one DUT sample. The CSR monitor is its sole
    // caller; a later adapter only reads the frozen fields on the raw item.
    function void publish_l2tlb_sfence_csr_context(
        input dispatch_raw_csr_t raw_csr,
        input longint unsigned sample_seq,
        input longint unsigned reset_epoch,
        input time sample_time);
        memblock_l2tlb_sfence_csr_context_t context;

        if (!raw_csr.valid || !dut_sample_time_valid || sample_seq == 0 ||
            sample_seq != dut_sample_seq || sample_time != dut_sample_time) begin
            `uvm_fatal("MEMBLOCK_L2TLB_SFENCE_CONTEXT",
                       $sformatf("invalid CSR context publication sample=%0d current=%0d time=%0t/%0t valid=%0d",
                                 sample_seq, dut_sample_seq, sample_time,
                                 dut_sample_time, raw_csr.valid))
        end
        if (l2tlb_runtime_reset_active || reset_epoch != l2tlb_current_reset_epoch) begin
            `uvm_fatal("MEMBLOCK_L2TLB_SFENCE_CONTEXT",
                       $sformatf("CSR context reset epoch mismatch sample=%0d context=%0d current=%0d reset_active=%0d",
                                 sample_seq, reset_epoch,
                                 l2tlb_current_reset_epoch,
                                 l2tlb_runtime_reset_active))
        end
        context = make_empty_l2tlb_sfence_csr_context();
        context.valid = 1'b1;
        context.sample_seq = sample_seq;
        context.sample_time = sample_time;
        context.reset_epoch = reset_epoch;
        context.priv_virt_at_sample = raw_csr.priv_virt;
        context.hgatp_vmid_at_sample = raw_csr.hgatp_vmid;
        context.satp_mode_at_sample = raw_csr.satp_mode;
        context.vsatp_mode_at_sample = raw_csr.vsatp_mode;
        context.hgatp_mode_at_sample = raw_csr.hgatp_mode;

        if (l2tlb_sfence_csr_context.valid &&
            l2tlb_sfence_csr_context.sample_seq == sample_seq &&
            l2tlb_sfence_csr_context.reset_epoch == reset_epoch) begin
            if (l2tlb_sfence_csr_context.priv_virt_at_sample != context.priv_virt_at_sample ||
                l2tlb_sfence_csr_context.hgatp_vmid_at_sample != context.hgatp_vmid_at_sample ||
                l2tlb_sfence_csr_context.satp_mode_at_sample != context.satp_mode_at_sample ||
                l2tlb_sfence_csr_context.vsatp_mode_at_sample != context.vsatp_mode_at_sample ||
                l2tlb_sfence_csr_context.hgatp_mode_at_sample != context.hgatp_mode_at_sample) begin
                `uvm_fatal("MEMBLOCK_L2TLB_SFENCE_CONTEXT",
                           $sformatf("CSR context duplicate changed payload sample=%0d", sample_seq))
            end
        end
        else begin
            if (l2tlb_sfence_csr_context.valid &&
                l2tlb_sfence_csr_context.sample_seq >= sample_seq) begin
                `uvm_fatal("MEMBLOCK_L2TLB_SFENCE_CONTEXT",
                           $sformatf("CSR context sample did not advance previous=%0d current=%0d",
                                     l2tlb_sfence_csr_context.sample_seq,
                                     sample_seq))
            end
            l2tlb_sfence_csr_context = context;
        end

        // 同一接口每个 sample 最多产生一条 fence，FIFO 也按 sample 顺序入队。
        // 因而只需检查/绑定当前 sample 的队尾，不能每拍扫描积压 raw FIFO。
        if (raw_sfence_q.size() != 0) begin
            if (!raw_sfence_q[$].context_valid &&
                raw_sfence_q[$].sample_seq < sample_seq) begin
                `uvm_fatal("MEMBLOCK_L2TLB_SFENCE_CONTEXT",
                           $sformatf("raw fence missed same-sample CSR context raw_sample=%0d publish_sample=%0d",
                                     raw_sfence_q[$].sample_seq, sample_seq))
            end
            if (raw_sfence_q[$].sample_seq > sample_seq) begin
                `uvm_fatal("MEMBLOCK_L2TLB_SFENCE_CONTEXT",
                           $sformatf("raw fence sample advanced ahead of CSR context raw_sample=%0d publish_sample=%0d",
                                     raw_sfence_q[$].sample_seq, sample_seq))
            end
            if (raw_sfence_q[$].sample_seq == sample_seq) begin
                raw_sfence_q[$] = bind_raw_sfence_context(raw_sfence_q[$], context);
            end
        end
    endfunction:publish_l2tlb_sfence_csr_context

    function void push_raw_sfence(input dispatch_raw_sfence_t item);
        dispatch_raw_sfence_t bound_item;

        if (!item.valid) begin
            return;
        end
        if (!l2tlb_testcase_lifecycle_initialized) begin
            `uvm_fatal("MEMBLOCK_L2TLB_TOPOLOGY",
                       "raw fence observed before testcase L2TLB topology was initialized")
        end
        if (item.sample_seq == 0 || item.reset_epoch > l2tlb_current_reset_epoch) begin
            `uvm_fatal("MEMBLOCK_L2TLB_SFENCE_CONTEXT",
                       $sformatf("invalid/future raw fence sample=%0d raw_epoch=%0d current_epoch=%0d",
                                 item.sample_seq, item.reset_epoch,
                                 l2tlb_current_reset_epoch))
        end
        if (item.reset_epoch < l2tlb_current_reset_epoch) begin
            `uvm_info("MEMBLOCK_L2TLB_SFENCE_CONTEXT",
                      $sformatf("drop stale raw fence sample=%0d raw_epoch=%0d current_epoch=%0d",
                                item.sample_seq, item.reset_epoch,
                                l2tlb_current_reset_epoch), UVM_LOW)
            return;
        end
        if (!dispatch_l2tlb_lookup_active) begin
            if (item.lifecycle_event_seq != MEMBLOCK_L2TLB_EVENT_SEQ_NONE) begin
                `uvm_fatal("MEMBLOCK_L2TLB_TOPOLOGY",
                           $sformatf("no-dispatch raw fence has response event seq=%0d",
                                     item.lifecycle_event_seq))
            end
            return;
        end
        if (l2tlb_raw_fence_intake_closed) begin
            `uvm_fatal("MEMBLOCK_L2TLB_RELEASE",
                       $sformatf("raw fence arrived after intake close sample=%0d close_sample=%0d epoch=%0d generation=%0d",
                                 item.sample_seq,
                                 l2tlb_raw_fence_intake_cutoff_sample_seq,
                                 l2tlb_raw_fence_intake_closed_reset_epoch,
                                 l2tlb_raw_fence_intake_closed_generation))
        end
        bound_item = item;
        if (l2tlb_sfence_csr_context.valid &&
            l2tlb_sfence_csr_context.sample_seq == item.sample_seq) begin
            bound_item = bind_raw_sfence_context(item, l2tlb_sfence_csr_context);
        end
        else if (l2tlb_sfence_csr_context.valid &&
                 l2tlb_sfence_csr_context.sample_seq > item.sample_seq) begin
            `uvm_fatal("MEMBLOCK_L2TLB_SFENCE_CONTEXT",
                       $sformatf("raw fence arrived after its CSR context expired raw_sample=%0d latest_context=%0d",
                                 item.sample_seq,
                                 l2tlb_sfence_csr_context.sample_seq))
        end
        raw_sfence_q.push_back(bound_item);
    endfunction:push_raw_sfence

    function bit peek_raw_sfence(output dispatch_raw_sfence_t item);
        if (raw_sfence_q.size() == 0) begin
            item = make_empty_raw_sfence();
            return 1'b0;
        end
        item = raw_sfence_q[0];
        return 1'b1;
    endfunction:peek_raw_sfence

    function bit pop_raw_sfence(output dispatch_raw_sfence_t item);
        if (raw_sfence_q.size() == 0) begin
            item = make_empty_raw_sfence();
            return 1'b0;
        end
        item = raw_sfence_q.pop_front();
        return 1'b1;
    endfunction:pop_raw_sfence

    function void initialize_l2tlb_sample_coordinator();
        // This helper is testcase-start only.  Runtime reset uses the
        // owner-specific reset path and must not silently re-arm a second
        // responder, rewrite the testcase topology, or discard a registered
        // adapter service.  Testcase topology is initialized by the testcase
        // lifecycle owner, not by this sample-state helper.
        if (l2tlb_testcase_lifecycle_initialized ||
            l2tlb_lifecycle_owner_claimed ||
            l2tlb_adapter_service_active) begin
            `uvm_fatal("MEMBLOCK_L2TLB_TOPOLOGY",
                       "sample coordinator initialized after L2TLB testcase lifecycle became active")
        end
        l2tlb_lifecycle_owner_claimed = 1'b0;
        l2tlb_lifecycle_owner_name = "";
        dut_sample_seq = 0;
        dut_sample_time = 0;
        dut_sample_time_valid = 1'b0;
        lsq_pending_diag = '{default:'0};
        csr_full_snapshot = make_empty_csr_full_snapshot();
        l2tlb_sample_anchor_valid = 1'b0;
        l2tlb_owner_claimed_once = 1'b0;
        l2tlb_owner_admission_settled_sample_seq = 0;
        l2tlb_release_admission_close_requested = 1'b0;
        l2tlb_release_admission_request_owner_name = "";
        l2tlb_release_admission_close_request_sample_seq = 0;
        l2tlb_release_admission_close_reset_epoch = 0;
        l2tlb_release_admission_close_generation = 0;
        l2tlb_release_admission_closed = 1'b0;
        l2tlb_release_admission_owner_name = "";
        l2tlb_release_admission_closed_generation = 0;
        l2tlb_release_admission_cutoff_sample_seq = 0;
        l2tlb_response_drain_done = 1'b0;
        l2tlb_response_drain_owner_name = "";
        l2tlb_response_drain_generation = 0;
        l2tlb_release_final_inactive_item_done = 1'b0;
        l2tlb_release_final_inactive_generation = 0;
        l2tlb_release_final_inactive_transport_sample_seq = 0;
        l2tlb_transport_sample_recycle_done_seq = 0;
        l2tlb_monitor_final_sample_settled_valid = 1'b0;
        l2tlb_monitor_final_sample_settled_epoch = 0;
        l2tlb_monitor_final_sample_settled_transport_sample_seq = 0;
        l2tlb_release_closing = 1'b0;
        l2tlb_release_closing_owner_name = "";
        l2tlb_release_closing_generation = 0;
        l2tlb_release_granted = 1'b0;
        l2tlb_release_grant_owner_name = "";
        l2tlb_release_grant_reset_epoch = 0;
        l2tlb_release_grant_generation = 0;
        l2tlb_adapter_drain_done = 1'b0;
        l2tlb_adapter_drain_epoch = 0;
        l2tlb_adapter_drain_generation = 0;
        l2tlb_raw_fence_producer_settled_sample_seq = 0;
        l2tlb_raw_fence_intake_closed = 1'b0;
        l2tlb_raw_fence_intake_closed_reset_epoch = 0;
        l2tlb_raw_fence_intake_closed_generation = 0;
        l2tlb_raw_fence_intake_cutoff_sample_seq = 0;
        l2tlb_transport_sample_mailbox_empty_state = 1'b1;
        l2tlb_runtime_reset_active = 1'b0;
        l2tlb_current_reset_epoch = 0;
        l2tlb_runtime_reset_required_ack_mask = '0;
        l2tlb_runtime_reset_ack_mask = '0;
        l2tlb_response_owner_reset_done_epoch = 0;
        l2tlb_csr_reset_done_epoch = 0;
        l2tlb_fence_reset_done_epoch = 0;
        l2tlb_adapter_reset_done_epoch = 0;
        l2tlb_driver_reset_done_epoch = 0;
        l2tlb_monitor_reset_done_epoch = 0;
        l2tlb_post_reset_baseline_done_valid = 1'b0;
        l2tlb_post_reset_baseline_done_epoch = 0;
        l2tlb_post_reset_baseline_done_sample_seq = 0;
        foreach (l2tlb_runtime_reset_ack_provenance[idx]) begin
            l2tlb_runtime_reset_ack_provenance[idx] = "";
        end
        l2tlb_monitor_reset_pending_epoch = 0;
        l2tlb_monitor_reset_processed_epoch = 0;
        l2tlb_monitor_reset_processed_transport_sample_seq = 0;
        l2tlb_monitor_reset_ack_floor_transport_sample_seq = 0;
        l2tlb_monitor_reset_ack_epoch = 0;
        l2tlb_monitor_reset_ack_transport_sample_seq = 0;
        if (l2tlb_release_state_changed_ev == null) begin
            l2tlb_release_state_changed_ev = new("l2tlb_release_state_changed_ev");
        end
        csr_history_published_seq = 0;
        foreach (l2tlb_csr_history[idx]) begin
            l2tlb_csr_history[idx].sample_seq = 0;
            l2tlb_csr_history[idx].payload = make_empty_raw_csr();
            l2tlb_csr_history[idx].valid = 1'b0;
        end
        l2tlb_flush_event_history.delete();
        l2tlb_flush_event_seq = MEMBLOCK_L2TLB_EVENT_SEQ_NONE;
        l2tlb_flush_event_reason_mask = 2'b00;
        l2tlb_flush_sample_time = 0;
        l2tlb_flush_event_valid = 1'b0;
        last_allocated_l2tlb_event_seq = MEMBLOCK_L2TLB_EVENT_SEQ_NONE;
        response_owner_event_cursor = MEMBLOCK_L2TLB_EVENT_SEQ_NONE;
        lifecycle_event_published_seq = 0;
        sample_producer_active_seq = 0;
        sample_producer_done_mask = 2'b00;
        sample_producer_reason_mask = 2'b00;
        l2tlb_sfence_csr_context = make_empty_l2tlb_sfence_csr_context();
    endfunction:initialize_l2tlb_sample_coordinator

    function void clear_raw_monitor_queues();
        raw_vec_wb_q.delete(); raw_vec_merge_q.delete();
        raw_vec_flow_q.delete(); vector_flow_observation_version++;
        invalidate_vector_external_observation();
        reset_backend_cycle_transport(1'b0);
        raw_int_wb_q.delete();
        raw_iq_feedback_q.delete();
        raw_ctrl_q.delete();
        deferred_raw_ctrl_q.delete();
        raw_cancel_snapshot_q.delete();
        clear_lsq_source_offers();
        lsq_source_offer_publish_en = 1'b0;
        raw_redirect_anchor_q.delete();
        raw_sfence_q.delete();
        l2tlb_sfence_csr_context = make_empty_l2tlb_sfence_csr_context();
        latest_raw_csr = make_empty_raw_csr();
        latest_raw_csr_valid = 1'b0;
        latest_raw_csr_seq = 0;
        csr_full_snapshot = make_empty_csr_full_snapshot();
        // Runtime/raw queue clearing must not rewind the DUT global sample or
        // CSR/event history. Testcase-start calls the explicit coordinator
        // initializer; runtime reset has its own direct-writer contract.
        raw_csr_rearm_epoch++;
        dispatch_service_cycle = 0;
        lsq_pending_diag = '{default:'0};
    endfunction:clear_raw_monitor_queues

    function void tick_dispatch_service_cycle();
        dispatch_service_cycle++;
    endfunction:tick_dispatch_service_cycle

    function longint unsigned get_dispatch_service_cycle();
        return dispatch_service_cycle;
    endfunction:get_dispatch_service_cycle

    function int unsigned raw_monitor_queue_size();
        return raw_vec_flow_q.size() + raw_vec_merge_q.size() + raw_vec_wb_q.size() + raw_int_wb_q.size() +
               raw_iq_feedback_q.size() +
               raw_ctrl_q.size() +
               deferred_raw_ctrl_q.size() +
               raw_cancel_snapshot_q.size() +
               raw_redirect_anchor_q.size() +
               raw_sfence_q.size();
    endfunction:raw_monitor_queue_size

    function int unsigned lsq_timing_sideband_queue_size();
        return raw_cancel_snapshot_q.size() + raw_redirect_anchor_q.size();
    endfunction:lsq_timing_sideband_queue_size
    // 公共事件流只读取正式状态。序号给出模型调用顺序，硬件相位另带上升沿编号。
    bit common_enabled = 0;
    int common_fd = 0;
    longint unsigned common_serial = 0;
    int unsigned common_table = 0;

    function automatic void common_open();
        int unsigned seed;
        string path;
        int old_fd;
        if (common_fd != 0) return;
        if (!$value$plusargs("ntb_random_seed=%d", seed)) $fatal(1,"common observer needs explicit seed");
        path = $sformatf("common_%0d.events",seed);
        old_fd = $fopen(path,"r");
        if (old_fd) begin
            $fclose(old_fd);
            $fatal(1,"archive previous common trace before reusing seed %0d",seed);
        end
        common_fd = $fopen(path,"w");
        if (!common_fd) $fatal(1,"cannot create common trace");
        $fdisplay(common_fd,"V 1 %0d %0d %0d %0d",seed,`MEMBLOCK_DUT_ROB_SIZE,`MEMBLOCK_DUT_LQ_SIZE,`MEMBLOCK_DUT_SQ_SIZE);
        common_enabled = 1;
    endfunction

    function automatic void common_emit(input string payload);
        if (!common_enabled) return;
        if (common_serial >= 2000000) begin
            $fdisplay(common_fd,"TRUNCATED %0d",common_serial);
            common_enabled = 0;
            return;
        end
        common_serial++;
        $fdisplay(common_fd,"%0d %0d %0d %0d %0d %s",common_serial,$time,
            peek_current_dut_global_sample(),get_l2tlb_current_reset_epoch(),common_table,payload);
    endfunction

endpackage

`endif
