//=========================================================
//File name    : memblock_rm_readonly_api.sv
//Author       : OpenAI_Codex
//Module name  : memblock_rm_readonly_api
//Discribution : Read-only value views for a future reference model
//Date         : 2026-08-11
//=========================================================
`ifndef MEMBLOCK_RM_READONLY_API__SV
`define MEMBLOCK_RM_READONLY_API__SV

`include "memblock_rm_observer_api.sv"

// Pure expected-data formatter shared by the RM core and RM directed tests.
// The caller supplies main-table fpWen provenance; DUT writeback metadata is
// deliberately not an input to the expected result.
function automatic bit [63:0] memblock_rm_format_load_data(
    input bit [63:0] raw_data,
    input bit [8:0] op,
    input bit fp_wen,
    input bit is_signed,
    input int unsigned size_bytes
);
    bit [63:0] formatted;

    formatted = '0;
    case (size_bytes)
        1: formatted[7:0] = raw_data[7:0];
        2: formatted[15:0] = raw_data[15:0];
        4: formatted[31:0] = raw_data[31:0];
        8: formatted = raw_data;
        default: formatted = raw_data;
    endcase
    if (fp_wen && op == MEMBLOCK_LSUOP_LH) begin
        formatted = {48'hffffffffffff, formatted[15:0]};
    end else if (fp_wen && op == MEMBLOCK_LSUOP_LW) begin
        formatted = {32'hffffffff, formatted[31:0]};
    end else if (is_signed) begin
        case (size_bytes)
            1: formatted = {{56{formatted[7]}}, formatted[7:0]};
            2: formatted = {{48{formatted[15]}}, formatted[15:0]};
            4: formatted = {{32{formatted[31]}}, formatted[31:0]};
            default: ;
        endcase
    end
    return formatted;
endfunction:memblock_rm_format_load_data

// 抽象职责：该 class 是测试框架状态到后续 RM 的唯一只读 façade。
// 它只探测已经存在的 owner、表项和 memory map，并把结果复制成值型 view；
// 不创建 singleton/table entry，不触发懒分配，也不返回任何内部 object/queue handle。
class memblock_rm_readonly_api extends uvm_object;

    typedef memblock_rm_dut_writeback_record_t dut_writeback_view_t;
    typedef dut_writeback_view_t dut_writeback_view_q_t[$];
    typedef mem_access_base_sequence::mem_addr_t      mem_addr_t;
    typedef mem_access_base_sequence::mem_line_addr_t mem_line_addr_t;
    typedef mem_access_base_sequence::mem_line_data_t mem_line_data_t;
    typedef mem_access_base_sequence::mem_line_mask_t mem_line_mask_t;
    // 中文注释：RM 默认只消费 PMA/PMP 的 Access-Fault 视图。该 view 额外携带
    // normal_cacheable 窄事实，仅供 scalar 非对齐的硬件拆分资格判断；它不暴露
    // 或比较 DUT 的 MMIO/NCIO 路由属性。
    typedef pma_pmp_af_view_t pma_pmp_af_view_for_rm_t;

    typedef struct packed {
        bit                  valid;
        memblock_uid_t       uid;
        int unsigned         op_class;
        bit                  check_store;
        int unsigned         boundary_profile;
        int unsigned         boundary_size_bytes;
        int unsigned         lsq_flow;
        bit [MEMBLOCK_INTERNAL_FUTYPE_W-1:0] fu_type;
        bit [8:0]            fu_op_type;
        bit [63:0]           src_0;
        bit [63:0]           imm;
        bit [63:0]           vaddr;
        bit                  rob_idx_flag;
        bit [MEMBLOCK_ROB_VALUE_W-1:0] rob_idx_value;
        bit                  lq_idx_flag;
        bit [MEMBLOCK_LQ_VALUE_W-1:0] lq_idx_value;
        bit                  sq_idx_flag;
        bit [MEMBLOCK_SQ_VALUE_W-1:0] sq_idx_value;
        memblock_num_ls_elem_t num_ls_elem;
        bit                  tlb_af;
        bit                  tlb_pf;
        bit                  tlb_gpf;
        bit [1:0]            pbmt;
        bit                  pma_af;
        bit                  corrupt;
        bit                  denied;
        bit                  amo_expect_misaligned;
        int unsigned         amo_alignment_bytes;
        bit [3:0]            atomic_std_valid_mask;
        bit [255:0]          atomic_std_data_flat;
        int unsigned         delay;
        int unsigned         send_pri;
        int unsigned         send_pri_std;
    } main_transaction_view_t;

    // 中文注释：这里只分类静态输入查询，不表示计算完成或检查通过。
    typedef enum {
        VECTOR_INPUT_WAIT,        // owner或主表尚未发布，可稍后重试。
        VECTOR_INPUT_READY,       // 本次返回的静态值完整，可交给后续语义计算。
        VECTOR_INPUT_NOT_VECTOR,  // 已发布的标量表项，向量RM不接管。
        VECTOR_INPUT_ERROR        // 已发布输入缺失或结构矛盾，已报告错误。
    } vector_input_result_e;

    // 中文注释：一次查询交付一条宏指令的静态输入；不保存动态ROB/epoch或内部对象。
    // API填充，调用者拥有返回值及DATA数组；修改副本不回写主表，失败时清空输出。
    typedef struct {
        memblock_uid_t uid;
        int unsigned op_class;
        bit [MEMBLOCK_INTERNAL_FUTYPE_W-1:0] fu_type;
        bit [8:0] fu_op_type;
        bit [63:0] base_addr;             // 最终src_0，不采用标量src_0+imm。
        memblock_vec_static_cfg_t cfg;    // 形式、模式、VTYPE、mask及stride的值副本。
        int unsigned lmul_x8, emul_x8, vlmax; // 直接读取建表期公共派生参数，不重算。
        int unsigned data_uop_num;
        int unsigned lsq_flow_reservation; // 每个DATA的F预留量，不是有效flow数。
        memblock_vec_uop_t data_uops[];   // 只含DATA的操作数与标签，FOF TAIL不在此数组。
    } vector_static_view_t;

    // 中文注释：发现任务所需的发布快照；generation仅表示主表批次，不是redirect代次。
    typedef struct packed {
        longint unsigned generation; // reset_all_tables更新，跨owner重建也不复用编号。
        bit published;               // check_main_table_complete置位；为0时不得发现表项。
        int unsigned main_count;     // 当前主表大小，只有published时才用于发现。
    } vector_catalog_view_t;

    // 中文注释：动态输入查询分类；WAIT仅表示尚未激活/首发，STALE不借用新实例。
    typedef enum {
        VECTOR_DYNAMIC_WAIT,   // 合法依赖未成立，调用者可稍后查询。
        VECTOR_DYNAMIC_READY,  // 本次查询所需身份或上下文已齐备，不表示参考结果正确。
        VECTOR_DYNAMIC_STALE,  // 表批次或执行代次已变化，交第四部分处理失效及重入。
        VECTOR_DYNAMIC_ERROR   // 已发布材料/实例身份矛盾，或已首发却丢失上下文。
    } vector_dynamic_result_e;

    // 中文注释：由公共runtime提供的身份值；RM绑定后不自行改epoch或只比较ROB value。
    typedef struct packed {
        bit valid;
        longint unsigned table_generation;
        memblock_uid_t uid;
        int unsigned dynamic_epoch;
        memblock_rob_key_t rob_key;
    } vector_instance_view_t;

    // 中文注释：冻结CSR的全部值字段；无可写对象句柄，也不包含页面翻译结果。
    typedef struct packed {
        bit [3:0] satp_mode, vsatp_mode, hgatp_mode;
        bit [15:0] satp_asid, vsatp_asid, hgatp_vmid;
        bit [43:0] satp_ppn, vsatp_ppn, hgatp_ppn;
        bit priv_virt, priv_spvp;
        bit [1:0] priv_imode, priv_dmode;
        bit priv_mxr, priv_sum, priv_vmxr, priv_vsum;
        bit [1:0] pmm_mseccfg, pmm_menvcfg, pmm_henvcfg, pmm_hstatus, pmm_senvcfg;
        bit m_pbmt_en, h_pbmt_en;
        bit hd_misalign_ld_enable, hd_misalign_st_enable, priv_debug;
        int unsigned update_seq;
    } vector_csr_view_t;

    // 中文注释：只读查询成功后保存到RM任务；权限代数引用公共历史，不复制权限算法。
    // first_fire_sample属于该宏首次DATA接受；permission_model_enabled=0不要求权限模型上下文。
    typedef struct packed {
        bit valid;
        vector_instance_view_t instance;
        longint unsigned first_fire_sample;
        bit [1:0] s2xlate;
        vector_csr_view_t csr;
        bit permission_model_enabled;
        pma_pmp_uid_context_t permission;
    } vector_context_view_t;

    // 仅在真实retire删除前复制；动态数组元素均为值，不共享runtime/CSR对象。
    // 后续9.5.6消费原始WB/反馈事实，本节只留存已有事实，不推导期望或执行比较。
    typedef struct {
        bit valid, fault, success, canceled;
        vector_instance_view_t instance;
        vector_static_view_t static_input;
        vector_context_view_t context_input;
        memblock_vec_uop_runtime_t uops[];
        int unsigned written_back_count, fault_count, released_count;
        longint unsigned retire_sample;
        bit [23:0] exception_vec;
        bit fof_tail_written_back;
        bit fof_tail_canceled;
        bit [7:0] fof_final_vl;
        memblock_sync_pkg::dispatch_raw_vec_wb_t fof_tail_wb_snapshot;
    } vector_retained_view_t;

    // 注册不创建common owner，也不暴露内部表；env只能注册一个同步观察者。
    function void attach_vector_observer(input memblock_vector_rm_observer observer);
        if (observer == null || (common_data_transaction::vector_rm_observer != null &&
            common_data_transaction::vector_rm_observer != observer)) begin
            `uvm_fatal("VEC_RM_LIFECYCLE", "vector RM requires one nonnull observer")
            return;
        end
        common_data_transaction::vector_rm_observer = observer;
    endfunction

    extern function vector_dynamic_result_e read_vector_retirement_for_rm(
        input memblock_uid_t uid, input longint unsigned generation,
        output vector_retained_view_t view, output string reason);

    extern function vector_dynamic_result_e read_vector_commit_for_rm(
        input longint unsigned generation, input memblock_commit_event_t event_item,
        output vector_context_view_t view, output string reason);

    // 错误来源探针只用真实ROB/LQ/DATA身份定位，最多核对本宏8个成员的分配范围。
    function bit read_vector_error_owner_for_rm(input bit [8:0] rob,
        input bit [7:0] lq, input bit [8:0] uop,
        output vector_instance_view_t instance);
        common_data_transaction data;
        memblock_uid_t uid;
        memblock_vector_runtime runtime;
        memblock_lq_key_t lq_key, lq_start;
        int signed offset;
        instance = '0;
        if (!try_get_common_data(data) || !try_read_uid_by_rob_for_rm(memblock_rob_key_t'(rob), uid) ||
            !data.vec_runtime_table.exists(uid)) return 0;
        runtime = data.vec_runtime_table[uid];
        if (runtime == null || runtime.is_store || runtime.canceled || uop >= runtime.uop.size() ||
            !runtime.uop[uop].allocation_valid) return 0;
        lq_key = memblock_lq_key_t'(lq);
        lq_start = runtime.uop[uop].lq_start;
        if (lq_key.value >= MEMBLOCK_LQ_SIZE || lq_start.value >= MEMBLOCK_LQ_SIZE) return 0;
        // The flag flips at the physical LQ depth, not at the packed value width.
        offset = int'(lq_key.value) - int'(lq_start.value);
        if (lq_key.flag != lq_start.flag) offset += int'(MEMBLOCK_LQ_SIZE);
        if (offset < 0 || offset >= int'(runtime.range_size)) return 0;
        instance = '{valid:1, table_generation:data.vector_rm_table_generation, uid:uid,
            dynamic_epoch:runtime.dynamic_epoch, rob_key:runtime.rob_key};
        return 1;
    endfunction

    // 入队时只核对本 DATA 已分配的范围，发射和出队发生在后续拍。
    function bit validate_vector_sq_enqueue(input memblock_uid_t uid, input int unsigned epoch,
        input logic [8:0] rob, input logic [6:0] sq, input logic [15:0] idx,
        input logic [31:0] count, input longint unsigned sample_seq);
        common_data_transaction data;
        memblock_vector_runtime rt;
        memblock_sq_map_key_t key;
        memblock_vec_entry_owner_t entry;
        if ($isunknown({rob,sq,idx,count}) || !try_get_common_data(data) ||
            !data.vec_runtime_table.exists(uid)) return 0;
        rt=data.vec_runtime_table[uid];
        // redirect 先停止发射，已被 SQ 接受的 DATA 在取消结算前仍持有完整分配。
        if (rt==null || !rt.is_store || rt.dynamic_epoch!=epoch ||
            rt.rob_key!=memblock_rob_key_t'(rob) || idx>=rt.uop.size() ||
            !rt.uop[idx].allocation_valid || rt.uop[idx].sq_start!=memblock_sq_key_t'(sq) ||
            count==0 || count!=rt.range_size || count>MEMBLOCK_SQ_SIZE) return 0;
        if (sample_seq==0 || rt.uop[idx].allocation_target_sample!=sample_seq ||
            (rt.uop[idx].allocation_sampled && rt.uop[idx].allocation_sample_seq!=sample_seq)) begin
            `uvm_error("RM_SQ_SAMPLE",$sformatf("uid=%0d epoch=%0d DATA=%0d target=%0d observed=%0d settled=%0d",
                uid,epoch,idx,rt.uop[idx].allocation_target_sample,sample_seq,rt.uop[idx].allocation_sample_seq))
            return 0;
        end
        for (int unsigned offset=0; offset<count; offset++) begin
            key=rob_order_util::sq_to_map_key(lsq_ctrl_model::advance_sq_key(rt.uop[idx].sq_start,offset));
            if (!data.vec_range_owner_by_sq.exists(key)) return 0;
            entry=data.vec_range_owner_by_sq[key];
            if (entry.uid!=uid || entry.dynamic_epoch!=epoch ||
                entry.vuopIdx!=idx || entry.offset!=offset) return 0;
        end
        return 1;
    endfunction

    // Resolve the real SQ transfer before the service loop removes its owner.
    // A dataBuffer entry is still allocated at fire. Its low index and the
    // contemporaneous physical dequeue head select its unique ring generation.
    function bit read_vector_sq_effect_owner(input logic [6:0] low,
        input logic [6:0] head, input longint unsigned sample,
        output vector_instance_view_t instance, output memblock_sq_key_t sq,
        output int unsigned uop_idx, entry_offset, attempt, output bit known_nonvector);
        common_data_transaction data;
        memblock_sq_key_t head_key;
        memblock_sq_map_key_t key;
        memblock_vec_entry_owner_t entry;
        memblock_redirect_deleted_owner_t old_entry;
        memblock_vector_runtime rt;
        memblock_uid_t uid;
        instance='0; sq='0; uop_idx=0; entry_offset=0; attempt=0; known_nonvector=0;
        if ($isunknown({low,head}) || low >= MEMBLOCK_SQ_SIZE ||
            !try_get_common_data(data)) return 0;
        head_key = memblock_sq_key_t'(head);
        if (head_key.value >= MEMBLOCK_SQ_SIZE) return 0;
        sq.value = low[MEMBLOCK_SQ_VALUE_W-1:0];
        sq.flag = head_key.flag ^ (sq.value < head_key.value);
        key = rob_order_util::sq_to_map_key(sq);
        if (data.vec_range_owner_by_sq.exists(key)) begin
            entry = data.vec_range_owner_by_sq[key];
        end else if (data.redirect_deleted_sq_owner_by_key.exists(key)) begin
            old_entry = data.redirect_deleted_sq_owner_by_key[key];
            if (!old_entry.is_vector) begin known_nonvector=1; return 0; end
            entry.uid=old_entry.uid; entry.dynamic_epoch=old_entry.old_dynamic_epoch;
            entry.vuopIdx=old_entry.vuop_idx; entry.offset=old_entry.entry_offset;
        end else begin
            known_nonvector = data.lookup_active_uid_by_sq(sq,uid);
            return 0;
        end
        if (!data.vec_runtime_table.exists(entry.uid)) return 0;
        rt = data.vec_runtime_table[entry.uid];
        if (rt == null || !rt.is_store || rt.dynamic_epoch != entry.dynamic_epoch ||
            entry.vuopIdx >= rt.uop.size() || entry.offset >= rt.range_size ||
            !rt.uop[entry.vuopIdx].allocation_valid ||
            lsq_ctrl_model::advance_sq_key(rt.uop[entry.vuopIdx].sq_start,entry.offset) != sq ||
            rt.uop[entry.vuopIdx].last_fire_sample_seq == 0 ||
            sample < rt.uop[entry.vuopIdx].last_fire_sample_seq) return 0;
        instance = '{valid:1, table_generation:data.vector_rm_table_generation, uid:entry.uid,
            dynamic_epoch:rt.dynamic_epoch, rob_key:rt.rob_key};
        uop_idx=entry.vuopIdx; entry_offset=entry.offset; attempt=rt.uop[uop_idx].replay_seq;
        return 1;
    endfunction

    function bit read_vector_uncache_effect_owner(input logic [8:0] rob,
        output vector_instance_view_t instance);
        common_data_transaction data;
        memblock_uid_t uid;
        memblock_vector_runtime rt;
        instance='0;
        if ($isunknown(rob) || !try_get_common_data(data) ||
            !try_read_uid_by_rob_for_rm(memblock_rob_key_t'(rob),uid) ||
            !data.vec_runtime_table.exists(uid)) return 0;
        rt=data.vec_runtime_table[uid];
        if (rt == null || !rt.is_store || rt.rob_key != memblock_rob_key_t'(rob)) return 0;
        instance = '{valid:1, table_generation:data.vector_rm_table_generation, uid:uid,
            dynamic_epoch:rt.dynamic_epoch, rob_key:rt.rob_key};
        return 1;
    endfunction

    extern local function bit vector_commit_capture_matches(input common_data_transaction data,
        input memblock_uid_t uid, input longint unsigned generation);

    // 抽象职责：正常缺owner时安静返回0；只复制发布信息，不触发建表。
    function bit try_read_vector_catalog_for_rm(output vector_catalog_view_t view);
        common_data_transaction data;
        view = '0;
        if (!try_get_common_data(data)) return 0;
        view.generation = data.vector_rm_table_generation;
        view.published = data.main_table_ready;
        view.main_count = data.main_trans_num;
        return 1;
    endfunction

    typedef struct packed {
        bit                  valid;
        memblock_uid_t       uid;
        bit                  active;
        bit                  enq;
        bit                  issue_ready;
        bit                  tlb_mapped;
        bit                  queued_load;
        bit                  queued_sta;
        bit                  queued_std;
        bit                  load_dispatched;
        bit                  sta_dispatched;
        bit                  std_dispatched;
        bit                  writeback;
        bit                  pass;
        bit                  fault;
        bit                  load_writeback;
        bit                  sta_writeback;
        bit                  std_writeback;
        bit                  load_pass;
        bit                  sta_pass;
        bit                  std_pass;
        bit                  load_fault;
        bit                  sta_fault;
        bit                  std_fault;
        bit                  exception_pending;
        bit                  replay_pending;
        bit                  redirect_pending;
        bit                  flushed;
        bit                  rob_commit;
        bit                  lsq_deq;
        bit                  success;
        bit                  terminal_done;
        bit                  rob_idx_flag;
        bit [MEMBLOCK_ROB_VALUE_W-1:0] rob_idx_value;
        bit                  lq_idx_flag;
        bit [MEMBLOCK_LQ_VALUE_W-1:0] lq_idx_value;
        bit                  sq_idx_flag;
        bit [MEMBLOCK_SQ_VALUE_W-1:0] sq_idx_value;
        bit                  active_lq_mapped;
        bit                  active_sq_mapped;
        int unsigned         dynamic_epoch;
        bit [3:0]            atomic_required_sta_mask;
        bit [3:0]            atomic_required_std_mask;
        bit [3:0]            atomic_sta_fired_mask;
        bit [3:0]            atomic_std_fired_mask;
        int unsigned         atomic_final_wb_expected_count;
        int unsigned         atomic_final_wb_seen_count;
        bit                  atomic_pending_fault;
        bit                  atomic_finalized;
        bit                  active_instance_flush_epoch_valid;
        int unsigned         active_instance_flush_epoch;
        bit                  sta_instance_flush_epoch_valid;
        int unsigned         sta_instance_flush_epoch;
        bit                  std_instance_flush_epoch_valid;
        int unsigned         std_instance_flush_epoch;
        int unsigned         load_issue_epoch;
        bit                  load_instance_flush_epoch_valid;
        int unsigned         load_instance_flush_epoch;
        int unsigned         replay_seq;
        bit                  issue_killed;
        bit                  mmio_tag_valid;
        bit                  is_mmio_load;
        bit                  is_mmio_store;
        int unsigned         mmio_tag_dynamic_epoch;
        bit [23:0]           exception_vec;
        bit [63:0]           exception_vaddr;
        bit [63:0]           exception_gpaddr;
        longint unsigned     last_event_cycle;
    } status_view_t;

    typedef struct packed {
        bit                  valid;
        bit                  found;
        bit                  queued_load;
        bit                  queued_sta;
        bit                  queued_std;
        bit                  load_dispatched;
        bit                  sta_dispatched;
        bit                  std_dispatched;
    } issue_membership_view_t;

    typedef struct packed {
        bit                  valid;
        memblock_tlb_lookup_key_t lookup_key;
        bit [1:0]            s2xlate;
        bit [3:0]            s1_translation_mode_at_build;
        bit [3:0]            s2_translation_mode_at_build;
        bit [1:0]            s1_pte_mode_at_build;
        bit [1:0]            s2_pte_mode_at_build;
        bit [43:0]           s1_root_ppn_at_build;
        bit [43:0]           s2_root_ppn_at_build;
        int unsigned         csr_context_seq_at_build;
        longint unsigned     entry_generation;
        bit                  s1_stage_active;
        bit                  s2_stage_active;
        bit                  fault_raw_s1_pf;
        bit                  fault_raw_s1_af;
        bit                  fault_raw_s2_gpf;
        bit                  fault_raw_s2_gaf;
        bit                  fault_effective_s1_pf;
        bit                  fault_effective_s1_af;
        bit                  fault_effective_s2_gpf;
        bit                  fault_effective_s2_gaf;
        bit [1:0]            fault_stage_selected;
        bit [40:0]           s1_entry_ppn_raw;
        bit [7:0][2:0]      s1_ppn_low;
        bit                  s1_resolved_ppn_valid;
        bit [43:0]           s1_resolved_ppn;
        bit [1:0]            s1_level;
        bit                  s1_pte_n;
        bit [1:0]            s1_entry_pbmt;
        bit                  s1_pte_r;
        bit                  s1_pte_w;
        bit                  s1_pte_x;
        bit                  s1_pte_u;
        bit                  s1_pte_g;
        bit                  s1_pte_a;
        bit                  s1_pte_d;
        bit                  s1_pte_v;
        bit [2:0]            s1_addr_low;
        bit [37:0]           s2_entry_ppn_raw;
        bit                  s2_resolved_ppn_valid;
        bit [43:0]           s2_resolved_ppn;
        bit [1:0]            s2_level;
        bit                  s2_pte_n;
        bit [1:0]            s2_entry_pbmt;
        bit                  s2_pte_r;
        bit                  s2_pte_w;
        bit                  s2_pte_x;
        bit                  s2_pte_u;
        bit                  s2_pte_g;
        bit                  s2_pte_a;
        bit                  s2_pte_d;
        bit                  fault;
        bit                  pma_af;
        longint unsigned     create_cycle;
        longint unsigned     last_hit_cycle;
    } tlb_entry_view_t;

    // 只读请求上下文。entry_key 仅解析 tlb_entry_by_key 的 canonical key；
    // 表项内容必须另行调用 read_tlb_entry_for_rm() 取得。
    typedef struct packed {
        bit                  valid;
        memblock_uid_t       uid;
        bit [51:0]           request_vpn;
        bit [1:0]            s2xlate;
        bit                  is_hypervisor_inst;
        memblock_tlb_lookup_key_t request_key;
        memblock_tlb_lookup_key_t entry_key;
        bit                  range_hit;
        bit                  request_translation_valid;
        bit [43:0]           request_s1_resolved_ppn;
        bit [43:0]           request_s2_resolved_ppn;
        bit [51:0]           request_gvpn;
        bit [3:0]            satp_mode;
        bit [15:0]           satp_asid;
        bit [43:0]           satp_ppn;
        bit [3:0]            vsatp_mode;
        bit [15:0]           vsatp_asid;
        bit [43:0]           vsatp_ppn;
        bit [3:0]            hgatp_mode;
        bit [15:0]           hgatp_vmid;
        bit [43:0]           hgatp_ppn;
        bit                  priv_virt;
        bit                  priv_spvp;
        bit [1:0]            pmm_mseccfg, pmm_menvcfg, pmm_henvcfg, pmm_hstatus, pmm_senvcfg;
        bit [1:0]            priv_imode;
        bit [1:0]            priv_dmode;
        bit                  priv_mxr;
        bit                  priv_sum;
        bit                  priv_vmxr;
        bit                  priv_vsum;
        bit                  m_pbmt_en;
        bit                  h_pbmt_en;
        bit                  hd_misalign_ld_enable;
        bit                  hd_misalign_st_enable;
        bit                  priv_debug;
        int unsigned         csr_update_seq;
        bit address_inputs_valid, request_valid, checkfullva;
        bit [63:0] raw_address, request_fullva, request_vaddr;
        bit [2:0] cmd, size;
        longint unsigned issue_sample, reset_epoch;
        int unsigned issue_epoch, replay_seq;
    } tlb_request_context_view_t;

    // 中文注释：异常地址actual独立于参考输入，保留四态及其真实采样身份。
    typedef struct packed {
        bit valid, required, pending, captured, canceled, missing;
        memblock_uid_t uid;
        memblock_rob_key_t rob_key;
        int unsigned dynamic_epoch, issue_epoch, replay_seq;
        longint unsigned frame_id, reset_epoch, input_sample, target_sample, sample_seq;
        int unsigned address_source, cancel_reason;
        logic [63:0] vaddr, gpaddr;
        logic is_for_vs_non_leaf;
    } backend_exception_address_view_t;

    // A value-only proof that a matching L2TLB response was sampled by the
    // DUT-facing transport.  This is intentionally separate from the live
    // canonical entry, which can exist before any response is completed.
    typedef struct packed {
        bit                  valid;
        memblock_tlb_lookup_key_t request_key;
        memblock_tlb_lookup_key_t entry_key;
        bit                  range_hit;
        longint unsigned     response_token;
        longint unsigned     response_sample_seq;
        longint unsigned     entry_generation;
    } tlb_response_provenance_view_t;

    typedef struct packed {
        bit              valid;
        memblock_uid_t   uid;
        int unsigned     dynamic_epoch;
        memblock_rob_key_t rob_key;
        bit [63:0]       vaddr;
        bit              nc;
        bit              mmio;
        bit              l2_request_observed;
        longint unsigned l2_request_sample_seq;
        longint unsigned response_token;
        longint unsigned sample_seq;
    } later_split_load_response_view_t;

    typedef struct packed {
        bit                  valid;
        memblock_uid_t       uid;
        bit                  record_valid;
        bit                  pte_valid;
        bit [51:0]           vpn;
        bit [1:0]            s2xlate;
        bit                  is_hypervisor_inst;
        memblock_tlb_lookup_key_t lookup_key;
        int unsigned         wait_epoch;
        int unsigned         wait_state;
        longint unsigned     uid_wait_start_sample_seq;
        longint unsigned     first_request_fire_sample_seq;
        longint unsigned     pte_update_cycle;
        bit                  payload_valid;
        bit [43:0]           request_s1_resolved_ppn;
        bit [43:0]           request_s2_resolved_ppn;
        bit [51:0]           request_gvpn;
        int unsigned         csr_update_seq;
    } uid_tlb_view_t;

    typedef struct packed {
        bit                  valid;
        bit                  corrupt;
        bit                  data_valid;
        mem_line_data_t      data;
        mem_line_mask_t      byte_valid;
        mem_line_mask_t      corrupt_byte_mask;
    } memory_read_view_t;

    typedef struct packed {
        bit                  valid;
        bit                  ready;
    } dcache_overlay_readiness_view_t;

    // 中文注释：RM 读取的 L2 D-error 值型快照。valid 表示账本已经完成 testcase
    // 初始化；state/activation 来自指定 query sample，绝不暴露 live associative map。
    typedef struct packed {
        bit                  valid;
        bit                  ledger_ready;
        bit                  line_seen;
        bit                  consumption_proven;
        bit                  full_complete;
        bit [1:0]            beat_valid;
        longint unsigned     response_token;
        longint unsigned     reset_epoch;
        longint unsigned     source_generation;
        bit                  denied;
        bit                  corrupt;
        mem_access_base_sequence::l2_d_error_state_e state;
        longint unsigned     generation;
        longint unsigned     corrupt_activation_sample;
        longint unsigned     denied_activation_sample;
        bit                  source_valid;
        bit [9:0]            source;
    } l2_d_error_view_t;

    // 中文注释：RM按动态Load owner读取的Uncache D-error值型视图。found只在
    // D.fire历史已对查询sample生效时置位；pending/missing不会被解释为clean。
    typedef struct packed {
        bit                  valid;
        bit                  found;
        bit                  not_ready;
        bit                  identity_mismatch;
        bit                  address_mismatch;
        bit                  denied;
        bit                  corrupt;
        bit [3:0]            source;
        longint unsigned     generation;
        mem_addr_t           address;
        bit [2:0]            size;
        longint unsigned     a_sample;
        longint unsigned     d_sample;
    } uncache_d_error_view_t;

    // 中文注释：dispatch 上下文是 RM 关联 UID 表项、当前采样和 flush/replay
    // 生命周期的只读标量快照。它不暴露或消费任一内部 queue；其中 pending 计数
    // 只表示调用瞬间已有 PTW-wait replay 项数，不能用于驱动或推进 replay。
    typedef struct packed {
        bit                  valid;
        bit                  main_table_ready;
        int unsigned         main_trans_num;
        memblock_uid_t       next_uid;
        memblock_uid_t       terminal_done_uid;
        bit                  global_stop_requested;
        bit                  reset_backend_done;
        bit                  flush_in_progress;
        int unsigned         redirect_phase;
        bit                  redirect_drive_inflight;
        int unsigned         global_issue_epoch;
        int unsigned         dispatch_flush_epoch;
        bit                  dispatch_flush_in_progress;
        int unsigned         ptw_wait_replay_count;
        longint unsigned     current_dut_sample_seq;
        longint unsigned     latest_drained_cancel_sample_seq;
    } framework_context_view_t;

    static memblock_rm_readonly_api m_inst;
    static memblock_rm_observer_cache m_observer;
    static memblock_rm_dut_writeback_observer m_dut_writeback_observer;

    // 第四节标量写入桥只读捕获提交窗口；不借标量RM私有参考状态。
    function bit read_memory_commit_for_rm(input longint unsigned generation,
        input memblock_commit_event_t ev, output main_transaction_view_t main_view,
        output status_view_t status, output tlb_request_context_view_t context_view);
        common_data_transaction data;
        main_view = '0; status = '0; context_view = '0;
        if (!try_get_common_data(data) || !data.vector_rm_commit_capture_active ||
            generation != data.vector_rm_table_generation || !data.is_valid_uid(ev.uid) ||
            data.vector_rm_commit_capture_event.uid != ev.uid ||
            data.vector_rm_commit_capture_event.dynamic_epoch != ev.dynamic_epoch ||
            data.vector_rm_commit_capture_event.rob_key != ev.rob_key ||
            ev.reset_epoch != memblock_sync_pkg::get_l2tlb_current_reset_epoch()) return 0;
        if (!read_main_transaction_for_rm(ev.uid, main_view) || !read_status_for_rm(ev.uid, status) ||
            !status.rob_commit || status.dynamic_epoch != ev.dynamic_epoch ||
            {status.rob_idx_flag,status.rob_idx_value} != ev.rob_key) return 0;
        if (main_view.op_class != MEMBLOCK_OP_CLASS_STORE) return 1;
        return read_shared_mmu_context_for_rm(0, context_view);
    endfunction

    `uvm_object_utils(memblock_rm_readonly_api)

    extern function new(string name = "memblock_rm_readonly_api");
    extern static function memblock_rm_readonly_api get();
    extern static function void bind_observer(memblock_rm_observer_cache observer);
    extern static function void bind_dut_writeback_observer_vif_for_rm(
        virtual io_mem_to_ooo_int_wb_agent_agent_interface.mon_mp vif
    );
    extern task run_dut_writeback_observer_for_rm();
    extern function bit mark_dut_cmo_completion_consumed_for_rm(input dut_writeback_view_t completion);
    extern function bit read_dut_cmo_writeback_for_rm(input memblock_uid_t uid,
        input memblock_rob_key_t key, input int unsigned dynamic_epoch,
        output dut_writeback_view_t view, output bit duplicate);

    extern function bit read_dut_mmio_store_writeback_for_rm(input memblock_uid_t uid,
        input memblock_rob_key_t key, input int unsigned dynamic_epoch,
        input longint unsigned commit_sample, input longint unsigned reset_epoch,
        input longint unsigned path_watermark, output dut_writeback_view_t view,
        output bit pending, output string detail,
        input bit internal_device = 0);
    extern function bit mark_dut_mmio_completion_consumed_for_rm(input dut_writeback_view_t completion,
        input longint unsigned commit_sample, input longint unsigned reset_epoch);

    // 抽象职责：公共控制/页表查询不接受UID；执行身份另走纯标量接口。
    extern function bit read_shared_mmu_context_for_rm(input bit hyperinst,
        output tlb_request_context_view_t context_view);
    extern function bit resolve_shared_tlb_entry_for_rm(input bit [51:0] request_vpn,
        input tlb_request_context_view_t context_view, output tlb_entry_view_t entry_view,
        output tlb_request_context_view_t page_context);
    extern function bit read_access_identity_for_rm(input memblock_uid_t uid,
        output tlb_request_context_view_t identity);

    extern function bit read_backend_exception_address_for_rm(input memblock_uid_t uid,
        input int unsigned dynamic_epoch, input memblock_rob_key_t rob_key,
        output backend_exception_address_view_t view);

    extern function bit read_dut_load_instance_for_rm(input memblock_uid_t uid,
        input memblock_rob_key_t key, input int unsigned dynamic_epoch,
        output dut_writeback_view_t view);

    extern function bit read_dut_load_writeback_for_rm(
        input memblock_rob_key_t key,
        output dut_writeback_view_t view
    );
    extern function bit read_dut_atomic_writebacks_for_rm(
        input memblock_uid_t uid,
        input memblock_rob_key_t key,
        input int unsigned dynamic_epoch,
        input int unsigned expected_count,
        input longint unsigned minimum_sample_seq,
        output dut_writeback_view_q_t records
    );
    extern function bit read_observer_capability_for_rm(
        output memblock_rm_observer_cache::capability_view_t view
    );
    extern function bit read_load_actual_for_rm(
        input memblock_uid_t uid,
        output memblock_rm_observer_cache::load_actual_view_t view
    );
    extern function bit read_store_input_for_rm(
        input memblock_uid_t uid,
        output memblock_rm_observer_cache::store_input_view_t view
    );
    extern function bit read_translation_snapshot_for_rm(
        input memblock_uid_t uid,
        output memblock_rm_observer_cache::translation_snapshot_view_t view
    );
    extern function bit read_commit_rob_for_rm(
        input int unsigned cursor,
        output memblock_rm_observer_cache::commit_rob_view_t view
    );
    extern function bit read_store_final_for_rm(
        input longint unsigned pa,
        output memblock_rm_observer_cache::store_final_entry_view_t view
    );
    extern function int unsigned read_commit_count_for_rm();
    extern function int unsigned read_store_final_count_for_rm();
    extern function bit read_store_final_by_index_for_rm(
        input int unsigned index,
        output memblock_rm_observer_cache::store_final_entry_view_t view
    );
    extern function bit read_main_transaction_for_rm(
        input  memblock_uid_t uid,
        output main_transaction_view_t view
    );
    extern function vector_input_result_e read_vector_static_for_rm(
        input  memblock_uid_t uid,
        output vector_static_view_t view,
        output string reason
    );
    extern function vector_dynamic_result_e read_vector_instance_for_rm(
        input memblock_uid_t uid,
        input longint unsigned table_generation,
        output vector_instance_view_t view,
        output string reason,
        input bit require_epoch = 0,
        input int unsigned expected_epoch = 0,
        input bit allow_terminal = 0,
        input bit commit_capture = 0
    );
    extern function vector_dynamic_result_e read_vector_context_for_rm(
        input vector_instance_view_t instance,
        output vector_context_view_t view,
        output string reason,
        input bit allow_terminal = 0,
        input bit commit_capture = 0
    );
    // 抽象职责：动态输入错误统一报告；合法WAIT/STALE不走此入口，避免后台重复刷错。
    local function vector_dynamic_result_e vector_dynamic_error(input string reason);
        `uvm_error("VEC_RM_CONTEXT", reason)
        return VECTOR_DYNAMIC_ERROR;
    endfunction
    extern function bit read_status_for_rm(
        input  memblock_uid_t uid,
        output status_view_t view
    );
    extern function bit read_active_atomic_owner_for_rm(
        output memblock_uid_t uid,
        output main_transaction_view_t main_view,
        output status_view_t status_view
    );
    extern function bit read_issue_membership_for_rm(
        input  memblock_uid_t uid,
        output issue_membership_view_t view
    );
    extern function bit read_framework_context_for_rm(
        output framework_context_view_t view
    );
    extern function bit framework_ready_for_rm();
    extern function bit is_commit_observer_bound_for_rm(input memblock_commit_observer expected);
    extern function bit is_split_observation_complete_for_rm(input longint unsigned bound_load_sample);
    extern function bit try_read_uid_by_rob_for_rm(input memblock_rob_key_t key, output memblock_uid_t uid);
    extern function bit try_read_uid_by_sq_for_rm(input memblock_sq_key_t key, output memblock_uid_t uid);
    extern function bit read_uid_by_rob_for_rm(
        input  memblock_rob_key_t key,
        output memblock_uid_t uid
    );
    extern function bit read_uid_by_lq_for_rm(
        input  memblock_lq_key_t key,
        output memblock_uid_t uid
    );
    extern function bit read_uid_by_sq_for_rm(
        input  memblock_sq_key_t key,
        output memblock_uid_t uid
    );
    extern function bit read_tlb_entry_for_rm(
        input  memblock_tlb_lookup_key_t key,
        output tlb_entry_view_t view
    );
    // 中文注释：向量既有调用保留显式epoch冻结输入；标量继续采用主线shared-context服务。
    extern function bit read_tlb_request_context_for_rm(
        input memblock_uid_t uid, input bit [51:0] request_vpn,
        output tlb_request_context_view_t view, input int unsigned dynamic_epoch = '1);
    extern function bit resolve_tlb_entry_key_for_rm(
        input memblock_uid_t uid, input bit [51:0] request_vpn,
        output tlb_request_context_view_t view, input int unsigned dynamic_epoch = '1);
    extern function bit try_read_completed_later_split_provenance_for_rm(
        input memblock_uid_t uid,input int unsigned dynamic_epoch,input memblock_rob_key_t rob_key,
        input bit [51:0] request_vpn,input bit [1:0] request_s2xlate,
        output tlb_response_provenance_view_t provenance_view);
    extern function bit try_read_later_split_load_response_for_rm(
        input  memblock_uid_t uid,
        input  int unsigned dynamic_epoch,
        input  memblock_rob_key_t rob_key,
        input  bit [51:0] request_vpn,
        output later_split_load_response_view_t response_view
    );
    // 中文注释：只读首段执行与独立D-error历史；pending区分尚未消费和已消费但无证明。
    extern function bit try_read_first_split_access_context_for_rm(
        input memblock_uid_t uid,
        input int unsigned dynamic_epoch,
        input memblock_rob_key_t rob_key,
        input bit [63:0] original_vaddr,
        input longint unsigned bound_load_sample,
        output memblock_first_split_access_context_t context_view,
        output bit observation_pending
    );
    // 中文注释：RM 与 software-only 检查共用的纯值 PBMT/PBMTE 语义入口。
    // 只消费 readonly view，不访问 common_data owner，也不修改任何 entry。
    extern static function bit eval_pbmt_fault_overlay(
        input tlb_entry_view_t entry,
        input tlb_request_context_view_t tlb_context,
        input bit s1_active,
        input bit s2_active,
        output bit force_s1_pf,
        output bit force_s2_gpf
    );
    extern function bit read_uid_tlb_for_rm(
        input  memblock_uid_t uid,
        output uid_tlb_view_t view
    );
    extern function bit read_initialized_backing_for_rm(
        input  mem_addr_t      addr,
        input  mem_line_mask_t byte_mask,
        output memory_read_view_t view
    );
    extern function bit try_read_initialized_backing_for_rm(
        input  mem_addr_t      addr,
        input  mem_line_mask_t byte_mask,
        output memory_read_view_t view
    );
    extern function bit read_committed_overlay_for_rm(
        input  mem_addr_t      addr,
        input  mem_line_mask_t byte_mask,
        output memory_read_view_t view
    );
    extern function bit try_read_committed_overlay_for_rm(
        input  mem_addr_t      addr,
        input  mem_line_mask_t byte_mask,
        output memory_read_view_t view
    );
    extern function bit get_dcache_overlay_readiness_for_rm(
        output dcache_overlay_readiness_view_t view
    );
    extern function bit read_l2_response_for_rm(
        input longint unsigned token, input mem_addr_t line_addr,
        input longint unsigned sample, input bit [1:0] required_beats,
        output l2_d_error_view_t view);
    extern function bit read_l2_d_error_for_rm(
        input  mem_addr_t          line_addr,
        input  longint unsigned    sample,
        output l2_d_error_view_t   view
    );
    extern function bit read_uncache_response_at_accept_for_rm(input longint unsigned sample,
        input bit [3:0] source, output mem_access_base_sequence::uncache_d_error_record_t record);
    extern function bit read_uncache_response_by_token_for_rm(input longint unsigned token,
        output mem_access_base_sequence::uncache_d_error_record_t record);
    extern function bit read_uncache_write_fact_for_rm(input longint unsigned token,
        output mem_access_base_sequence::uncache_write_fact_t fact);
    extern function bit read_uncache_d_error_for_rm(
        input memblock_uid_t       uid,
        input int unsigned         dynamic_epoch,
        input bit                  rob_flag,
        input bit [MEMBLOCK_ROB_VALUE_W-1:0] rob_value,
        input bit                  lq_flag,
        input bit [MEMBLOCK_LQ_VALUE_W-1:0] lq_value,
        input mem_addr_t           paddr,
        input int unsigned         size_bytes,
        input longint unsigned     sample,
        output uncache_d_error_view_t view
    );
    extern function bit read_pma_pmp_af_for_rm(
        input memblock_uid_t            uid,
        input int unsigned              dynamic_epoch,
        input bit                       translation_success,
        input bit [47:0]                paddr,
        input int unsigned              size_bytes,
        input pma_pmp_cmd_e             cmd,
        output pma_pmp_af_view_for_rm_t view
    );

    extern function bit try_get_common_data(output common_data_transaction data);
    extern function bit report_query_miss(input string query_name, input string detail);
    extern function bit read_memory_map(
        input  bit              overlay,
        input  bit              report_miss,
        input  mem_addr_t       addr,
        input  mem_line_mask_t  byte_mask,
        output memory_read_view_t view
    );
    extern function void copy_main_transaction(
        input  main_control_transaction source,
        output main_transaction_view_t view
    );
    extern function void copy_status(
        input  status_transaction source,
        output status_view_t view
    );
    extern function void copy_tlb_entry(
        input  memblock_tlb_entry source,
        output tlb_entry_view_t view
    );
    extern function void copy_uid_tlb_record(
        input  memblock_uid_tlb_record source,
        output uid_tlb_view_t view
    );

endclass:memblock_rm_readonly_api

function memblock_rm_readonly_api::new(string name = "memblock_rm_readonly_api");
    super.new(name);
endfunction:new

function memblock_rm_readonly_api memblock_rm_readonly_api::get();
    if (m_inst == null) begin
        m_inst = new("memblock_rm_readonly_api_singleton");
    end
    if (m_dut_writeback_observer == null) begin
        m_dut_writeback_observer = new("memblock_rm_dut_writeback_observer_singleton");
    end
    return m_inst;
endfunction:get

function void memblock_rm_readonly_api::bind_observer(memblock_rm_observer_cache observer);
    m_observer = observer;
endfunction:bind_observer

function void memblock_rm_readonly_api::bind_dut_writeback_observer_vif_for_rm(
    virtual io_mem_to_ooo_int_wb_agent_agent_interface.mon_mp vif
);
    memblock_rm_readonly_api api;
    api = get();
    m_dut_writeback_observer.bind_vif(vif);
endfunction:bind_dut_writeback_observer_vif_for_rm

task memblock_rm_readonly_api::run_dut_writeback_observer_for_rm();
    void'(get());
    m_dut_writeback_observer.run();
endtask:run_dut_writeback_observer_for_rm

// 抽象职责：只读当前CMO动态实例的唯一真实STA0，允许normal nonzero flushPipe=1。
function bit memblock_rm_readonly_api::read_dut_cmo_writeback_for_rm(input memblock_uid_t uid,
    input memblock_rob_key_t key, input int unsigned dynamic_epoch,
    output dut_writeback_view_t view, output bit duplicate);
    status_view_t status_view;
    int unsigned flush_epoch;
    view = '0;
    duplicate = 0;
    void'(get());
    if (!read_status_for_rm(uid,status_view) || !status_view.valid ||
        status_view.dynamic_epoch != dynamic_epoch || status_view.rob_idx_flag != key.flag ||
        status_view.rob_idx_value != key.value) return 0;
    if (status_view.sta_instance_flush_epoch_valid) flush_epoch = status_view.sta_instance_flush_epoch;
    // fault恢复可能尚未置STA专属标记；只允许同一status动态epoch已有的active代际。
    else if (status_view.active_instance_flush_epoch_valid) flush_epoch = status_view.active_instance_flush_epoch;
    else return 0;
    return m_dut_writeback_observer.read_cmo_sta_by_rob(key,flush_epoch,uid,dynamic_epoch,view,duplicate);
endfunction:read_dut_cmo_writeback_for_rm

// 抽象职责：按冻结提交身份提供普通MMIO唯一原始STA0；路径/独立响应未封闭到C只等待。
// 不读取当前status推导actual，不以响应下界或全局flush标签筛选记录，原链错误由原模型保留。
function bit memblock_rm_readonly_api::read_dut_mmio_store_writeback_for_rm(input memblock_uid_t uid,
    input memblock_rob_key_t key, input int unsigned dynamic_epoch,
    input longint unsigned commit_sample, input longint unsigned reset_epoch,
    input longint unsigned path_watermark, output dut_writeback_view_t view,
    output bit pending, output string detail, input bit internal_device);
    view='0; pending=0; detail=""; void'(get());
    if(commit_sample==0 || reset_epoch!=memblock_sync_pkg::get_l2tlb_current_reset_epoch()) begin
        detail="MMIO Store冻结提交/reset身份无效"; return 0;
    end
    if(path_watermark<commit_sample || (!internal_device &&
       mem_access_base_sequence::uncache_history_sample_watermark<commit_sample)) begin
        pending=1; detail="等待MMIO Store提交边界路径/独立响应水位"; return 0;
    end
    return m_dut_writeback_observer.read_mmio_sta0_by_rob(key,uid,dynamic_epoch,
        commit_sample,reset_epoch,view,pending,detail);
endfunction

// 抽象职责：成功比较后仅透传原选择记录及C/reset，不在登记时按当前status重新选择。
function bit memblock_rm_readonly_api::mark_dut_mmio_completion_consumed_for_rm(input dut_writeback_view_t completion,
    input longint unsigned commit_sample, input longint unsigned reset_epoch);
    void'(get());
    return m_dut_writeback_observer.mark_mmio_completion_consumed(completion,commit_sample,reset_epoch);
endfunction

// 抽象职责：核心CMO成功消费后登记被动写回终态审计，不修改框架owner/epoch。
function bit memblock_rm_readonly_api::mark_dut_cmo_completion_consumed_for_rm(input dut_writeback_view_t completion);
    void'(get());
    return m_dut_writeback_observer.mark_cmo_completion_consumed(completion);
endfunction

// 抽象职责：复制统一后端帧已经绑定的整组地址事实，不重新采样或寻找变化沿。
function bit memblock_rm_readonly_api::read_backend_exception_address_for_rm(input memblock_uid_t uid,
    input int unsigned dynamic_epoch, input memblock_rob_key_t rob_key,
    output backend_exception_address_view_t view);
    common_data_transaction data;
    memblock_backend_cycle_frame_t frame;
    view='0;
    if (!try_get_common_data(data) || !data.backend_fault_address_by_uid.exists(uid)) return 0;
    frame=data.backend_fault_address_by_uid[uid];
    if (frame==null || frame.uid!=uid || frame.dynamic_epoch!=dynamic_epoch || frame.rob_key!=rob_key) return 0;
    view.valid=1;view.uid=uid;view.rob_key=frame.rob_key;view.dynamic_epoch=frame.dynamic_epoch;
    view.issue_epoch=frame.issue_epoch;view.replay_seq=frame.replay_seq;
    view.frame_id=frame.transport.frame_id;view.reset_epoch=frame.transport.reset_epoch;
    view.input_sample=frame.input_sample;view.target_sample=frame.target_sample;
    view.sample_seq=frame.address.sample_seq;view.address_source=frame.address_source;
    view.required=frame.address_required;view.captured=frame.address_captured;
    view.cancel_reason=int'(frame.address_status);
    view.canceled=frame.address_status inside {memblock_backend_cycle_frame_t::CANCELLED_RESET,
        memblock_backend_cycle_frame_t::CANCELLED_COVERED};
    view.missing=frame.address_status==memblock_backend_cycle_frame_t::ERROR_MISSING_SAMPLE;
    view.pending=frame.address_required && !view.captured && !view.canceled && !view.missing;
    view.vaddr=frame.address.vaddr;view.gpaddr=frame.address.gpaddr;
    view.is_for_vs_non_leaf=frame.address.is_for_vs_non_leaf;
    return 1;
endfunction:read_backend_exception_address_for_rm

// 抽象职责：用已冻结status实例过滤真实Load写回，不改变框架状态。
function bit memblock_rm_readonly_api::read_dut_load_instance_for_rm(input memblock_uid_t uid,
    input memblock_rob_key_t key, input int unsigned dynamic_epoch,
    output dut_writeback_view_t view);
    status_view_t status_v;
    common_data_transaction data;
    longint unsigned first_sample;
    view='0;first_sample=0;
    void'(get());
    if (!read_status_for_rm(uid,status_v) || status_v.dynamic_epoch!=dynamic_epoch) return 0;
    if (try_get_common_data(data) && data.uid_tlb_record_by_uid.exists(uid) &&
        data.uid_tlb_record_by_uid[uid]!=null)
        first_sample=data.uid_tlb_record_by_uid[uid].uid_wait_start_sample_seq;
    return m_dut_writeback_observer.read_load_instance(uid,key,dynamic_epoch,status_v.load_issue_epoch,
        status_v.load_instance_flush_epoch_valid,status_v.load_instance_flush_epoch,first_sample,view);
endfunction:read_dut_load_instance_for_rm

function bit memblock_rm_readonly_api::read_dut_load_writeback_for_rm(
    input memblock_rob_key_t key,
    output dut_writeback_view_t view
);
    view = '{default:'0};
    void'(get());
    return m_dut_writeback_observer.read_latest_load_by_rob(key, view);
endfunction:read_dut_load_writeback_for_rm

function bit memblock_rm_readonly_api::read_dut_atomic_writebacks_for_rm(
    input memblock_uid_t uid,
    input memblock_rob_key_t key,
    input int unsigned dynamic_epoch,
    input int unsigned expected_count,
    input longint unsigned minimum_sample_seq,
    output dut_writeback_view_q_t records
);
    status_view_t status_view;

    records.delete();
    void'(get());
    if (!read_status_for_rm(uid, status_view) || !status_view.valid ||
        status_view.dynamic_epoch != dynamic_epoch ||
        !status_view.active_instance_flush_epoch_valid || expected_count == 0 ||
        expected_count > 2) begin
        return 1'b0;
    end
    void'(m_dut_writeback_observer.read_atomic_loads_by_rob(
        key, minimum_sample_seq, status_view.active_instance_flush_epoch, records));
    return records.size() >= expected_count;
endfunction:read_dut_atomic_writebacks_for_rm

function bit memblock_rm_readonly_api::read_observer_capability_for_rm(
    output memblock_rm_observer_cache::capability_view_t view
);
    view = '{default:'0};
    // Observer facts arrive asynchronously.  Returning zero here is a normal
    // not-ready condition; the RM records a semantic failure only on commit.
    return m_observer != null && m_observer.read_capability(view);
endfunction:read_observer_capability_for_rm

function bit memblock_rm_readonly_api::read_load_actual_for_rm(
    input memblock_uid_t uid,
    output memblock_rm_observer_cache::load_actual_view_t view
);
    view = '{default:'0};
    return m_observer != null && m_observer.read_load_actual(uid, view);
endfunction:read_load_actual_for_rm

function bit memblock_rm_readonly_api::read_store_input_for_rm(
    input memblock_uid_t uid,
    output memblock_rm_observer_cache::store_input_view_t view
);
    view = '{default:'0};
    return m_observer != null && m_observer.read_store_input(uid, view);
endfunction:read_store_input_for_rm

function bit memblock_rm_readonly_api::read_translation_snapshot_for_rm(
    input memblock_uid_t uid,
    output memblock_rm_observer_cache::translation_snapshot_view_t view
);
    view = '{default:'0};
    return m_observer != null && m_observer.read_translation(uid, view);
endfunction:read_translation_snapshot_for_rm

function bit memblock_rm_readonly_api::read_commit_rob_for_rm(
    input int unsigned cursor,
    output memblock_rm_observer_cache::commit_rob_view_t view
);
    view = '{default:'0};
    return m_observer != null && m_observer.read_commit(cursor, view);
endfunction:read_commit_rob_for_rm

function bit memblock_rm_readonly_api::read_store_final_for_rm(
    input longint unsigned pa,
    output memblock_rm_observer_cache::store_final_entry_view_t view
);
    mem_line_mask_t   byte_mask;
    memory_read_view_t memory_view;

    // 按 RM 给出的最终 PA 复制框架 Mem_overlay 的单 byte 结果；不依赖 observer
    // producer，不创建 overlay line，也不修改 shared-memory 生命周期。
    view = '{default:'0};
    if (pa > 64'h0000_ffff_ffff_ffff) return 1'b0;

    byte_mask = '0;
    byte_mask[0] = 1'b1;
    if (!read_memory_map(1'b1, 1'b0, mem_addr_t'(pa), byte_mask, memory_view)) begin
        return 1'b0;
    end

    view.valid          = memory_view.valid;
    view.pa             = pa;
    view.value          = memory_view.data[7:0];
    view.byte_valid     = memory_view.byte_valid[0];
    view.corrupt        = memory_view.corrupt_byte_mask[0];
    view.observed_cycle = memblock_sync_pkg::peek_current_dut_global_sample();
    return view.valid && (view.byte_valid || view.corrupt);
endfunction:read_store_final_for_rm

function int unsigned memblock_rm_readonly_api::read_commit_count_for_rm();
    if (m_observer == null) return 0;
    return m_observer.commit_count();
endfunction:read_commit_count_for_rm

function int unsigned memblock_rm_readonly_api::read_store_final_count_for_rm();
    if (m_observer == null) return 0;
    return m_observer.final_store_count();
endfunction:read_store_final_count_for_rm

function bit memblock_rm_readonly_api::read_store_final_by_index_for_rm(
    input int unsigned index,
    output memblock_rm_observer_cache::store_final_entry_view_t view
);
    view = '{default:'0};
    return m_observer != null && m_observer.read_store_final_by_index(index, view);
endfunction:read_store_final_by_index_for_rm

function bit memblock_rm_readonly_api::try_get_common_data(output common_data_transaction data);
    data = common_data_transaction::m_inst;
    return data != null;
endfunction:try_get_common_data

// 抽象职责：只判断实际分段观察者是否已处理匹配WB之前的事实，不提供翻译期望。
function bit memblock_rm_readonly_api::is_split_observation_complete_for_rm(
    input longint unsigned bound_load_sample);
    common_data_transaction data;
    return bound_load_sample>0 && try_get_common_data(data) &&
        data.split_observed_reset_epoch==memblock_sync_pkg::get_l2tlb_current_reset_epoch() &&
        data.split_observed_sample_seq>=bound_load_sample;
endfunction:is_split_observation_complete_for_rm

// 抽象职责：只读核对公共提交通道是否仍绑定当前RM，不参与框架控制放行。
function bit memblock_rm_readonly_api::is_commit_observer_bound_for_rm(
    input memblock_commit_observer expected);
    common_data_transaction data;
    return expected!=null && try_get_common_data(data) && data.commit_observer==expected;
endfunction:is_commit_observer_bound_for_rm

function bit memblock_rm_readonly_api::framework_ready_for_rm();
    return common_data_transaction::m_inst != null;
endfunction:framework_ready_for_rm

function bit memblock_rm_readonly_api::report_query_miss(input string query_name, input string detail);
    `uvm_error("RM_READONLY_API", $sformatf("%s query miss: %s", query_name, detail))
    return 1'b0;
endfunction:report_query_miss

function void memblock_rm_readonly_api::copy_main_transaction(
    input  main_control_transaction source,
    output main_transaction_view_t view
);
    view = '{default:'0};
    view.valid              = 1'b1;
    view.uid                = source.uid;
    view.op_class           = source.op_class;
    view.check_store        = source.op_class == MEMBLOCK_OP_CLASS_CHECK_STORE;
    view.boundary_profile   = source.boundary_profile;
    view.boundary_size_bytes = source.boundary_size_bytes;
    view.lsq_flow           = source.lsq_flow;
    view.fu_type            = source.fuType;
    view.fu_op_type         = source.fuOpType;
    view.src_0              = source.src_0;
    view.imm                = source.imm;
    view.vaddr              = source.vaddr;
    view.rob_idx_flag       = source.robIdx_flag;
    view.rob_idx_value      = source.robIdx_value;
    view.lq_idx_flag        = source.lqIdx_flag;
    view.lq_idx_value       = source.lqIdx_value;
    view.sq_idx_flag        = source.sqIdx_flag;
    view.sq_idx_value       = source.sqIdx_value;
    view.num_ls_elem        = source.numLsElem;
    view.tlb_af             = source.tlbAF;
    view.tlb_pf             = source.tlbPF;
    view.tlb_gpf            = source.tlbGPF;
    view.pbmt               = source.PBMT;
    view.pma_af             = source.pmaAF;
    view.corrupt            = source.corrupt;
    view.denied             = source.denied;
    view.amo_expect_misaligned = source.amo_expect_misaligned;
    view.amo_alignment_bytes = source.amo_alignment_bytes;
    foreach (source.std_data_override_valid[slot]) begin
        view.atomic_std_valid_mask[slot] = source.std_data_override_valid[slot];
        view.atomic_std_data_flat[(slot * 64) +: 64] = source.std_data_override[slot];
    end
    view.delay              = source.delay;
    view.send_pri           = source.send_pri;
    view.send_pri_std       = source.send_pri_std;
endfunction:copy_main_transaction

function void memblock_rm_readonly_api::copy_status(
    input  status_transaction source,
    output status_view_t view
);
    view = '{default:'0};
    view.valid              = 1'b1;
    view.uid                = source.uid;
    view.active             = source.active;
    view.enq                = source.enq;
    view.issue_ready        = source.issue_ready;
    view.tlb_mapped         = source.tlb_mapped;
    view.queued_load        = source.queued_load;
    view.queued_sta         = source.queued_sta;
    view.queued_std         = source.queued_std;
    view.load_dispatched    = source.load_dispatched;
    view.sta_dispatched     = source.sta_dispatched;
    view.std_dispatched     = source.std_dispatched;
    view.writeback          = source.writeback;
    view.pass               = source.pass;
    view.fault              = source.fault;
    view.load_writeback     = source.load_writeback;
    view.sta_writeback      = source.sta_writeback;
    view.std_writeback      = source.std_writeback;
    view.load_pass          = source.load_pass;
    view.sta_pass           = source.sta_pass;
    view.std_pass           = source.std_pass;
    view.load_fault         = source.load_fault;
    view.sta_fault          = source.sta_fault;
    view.std_fault          = source.std_fault;
    view.exception_pending  = source.exception_pending;
    view.replay_pending     = source.replay_pending;
    view.redirect_pending   = source.redirect_pending;
    view.flushed            = source.flushed;
    view.rob_commit         = source.rob_commit;
    view.lsq_deq            = source.lsq_deq;
    view.success            = source.success;
    view.terminal_done      = source.terminal_done;
    view.rob_idx_flag       = source.robIdx_flag;
    view.rob_idx_value      = source.robIdx_value;
    view.lq_idx_flag        = source.lqIdx_flag;
    view.lq_idx_value       = source.lqIdx_value;
    view.sq_idx_flag        = source.sqIdx_flag;
    view.sq_idx_value       = source.sqIdx_value;
    view.active_lq_mapped   = source.active_lq_mapped;
    view.active_sq_mapped   = source.active_sq_mapped;
    view.dynamic_epoch      = source.dynamic_epoch;
    view.atomic_required_sta_mask = source.atomic_required_sta_mask;
    view.atomic_required_std_mask = source.atomic_required_std_mask;
    view.atomic_sta_fired_mask = source.atomic_sta_fired_mask;
    view.atomic_std_fired_mask = source.atomic_std_fired_mask;
    view.atomic_final_wb_expected_count = source.atomic_final_wb_expected_count;
    view.atomic_final_wb_seen_count = source.atomic_final_wb_seen_count;
    view.atomic_pending_fault = source.atomic_pending_fault;
    view.atomic_finalized = source.atomic_finalized;
    view.active_instance_flush_epoch_valid = source.active_instance_flush_epoch_valid;
    view.active_instance_flush_epoch = source.active_instance_flush_epoch;
    view.sta_instance_flush_epoch_valid = source.sta_instance_flush_epoch_valid;
    view.sta_instance_flush_epoch = source.sta_instance_flush_epoch;
    view.std_instance_flush_epoch_valid = source.std_instance_flush_epoch_valid;
    view.std_instance_flush_epoch = source.std_instance_flush_epoch;
    view.load_issue_epoch   = source.load_issue_epoch;
    view.load_instance_flush_epoch_valid = source.load_instance_flush_epoch_valid;
    view.load_instance_flush_epoch = source.load_instance_flush_epoch;
    view.replay_seq         = source.replay_seq;
    view.issue_killed       = source.issue_killed;
    view.mmio_tag_valid     = source.mmio_tag_valid;
    view.is_mmio_load       = source.is_mmio_load;
    view.is_mmio_store      = source.is_mmio_store;
    view.mmio_tag_dynamic_epoch = source.mmio_tag_dynamic_epoch;
    view.exception_vec      = source.exception_vec;
    view.exception_vaddr    = source.exception_vaddr;
    view.exception_gpaddr   = source.exception_gpaddr;
    view.last_event_cycle   = source.last_event_cycle;
endfunction:copy_status

function void memblock_rm_readonly_api::copy_tlb_entry(
    input  memblock_tlb_entry source,
    output tlb_entry_view_t view
);
    view = '{default:'0};
    view.valid                  = 1'b1;
    view.lookup_key             = source.lookup_key;
    view.s2xlate                = source.s2xlate;
    view.s1_translation_mode_at_build = source.s1_translation_mode_at_build;
    view.s2_translation_mode_at_build = source.s2_translation_mode_at_build;
    view.s1_pte_mode_at_build   = source.s1_pte_mode_at_build;
    view.s2_pte_mode_at_build   = source.s2_pte_mode_at_build;
    view.s1_root_ppn_at_build   = source.s1_root_ppn_at_build;
    view.s2_root_ppn_at_build   = source.s2_root_ppn_at_build;
    view.csr_context_seq_at_build = source.csr_context_seq_at_build;
    view.entry_generation       = source.entry_generation;
    view.s1_stage_active        = source.s1_stage_active;
    view.s2_stage_active        = source.s2_stage_active;
    view.fault_raw_s1_pf        = source.fault_raw_s1_pf;
    view.fault_raw_s1_af        = source.fault_raw_s1_af;
    view.fault_raw_s2_gpf       = source.fault_raw_s2_gpf;
    view.fault_raw_s2_gaf       = source.fault_raw_s2_gaf;
    view.fault_effective_s1_pf  = source.fault_effective_s1_pf;
    view.fault_effective_s1_af  = source.fault_effective_s1_af;
    view.fault_effective_s2_gpf = source.fault_effective_s2_gpf;
    view.fault_effective_s2_gaf = source.fault_effective_s2_gaf;
    view.fault_stage_selected   = source.fault_stage_selected;
    view.s1_entry_ppn_raw       = source.s1_entry_ppn_raw;
    foreach(source.s1_ppn_low[i]) view.s1_ppn_low[i] = source.s1_ppn_low[i];
    view.s1_resolved_ppn_valid  = source.s1_resolved_ppn_valid;
    view.s1_resolved_ppn        = source.s1_resolved_ppn;
    view.s1_level               = source.s1_level;
    view.s1_pte_n               = source.s1_pte_n;
    view.s1_entry_pbmt          = source.s1_entry_pbmt;
    view.s1_pte_r               = source.s1_pte_r;
    view.s1_pte_w               = source.s1_pte_w;
    view.s1_pte_x               = source.s1_pte_x;
    view.s1_pte_u               = source.s1_pte_u;
    view.s1_pte_g               = source.s1_pte_g;
    view.s1_pte_a               = source.s1_pte_a;
    view.s1_pte_d               = source.s1_pte_d;
    view.s1_pte_v               = source.s1_pte_v;
    view.s1_addr_low            = source.s1_addr_low;
    view.s2_entry_ppn_raw       = source.s2_entry_ppn_raw;
    view.s2_resolved_ppn_valid  = source.s2_resolved_ppn_valid;
    view.s2_resolved_ppn        = source.s2_resolved_ppn;
    view.s2_level               = source.s2_level;
    view.s2_pte_n               = source.s2_pte_n;
    view.s2_entry_pbmt          = source.s2_entry_pbmt;
    view.s2_pte_r               = source.s2_pte_r;
    view.s2_pte_w               = source.s2_pte_w;
    view.s2_pte_x               = source.s2_pte_x;
    view.s2_pte_u               = source.s2_pte_u;
    view.s2_pte_g               = source.s2_pte_g;
    view.s2_pte_a               = source.s2_pte_a;
    view.s2_pte_d               = source.s2_pte_d;
    view.fault                  = source.has_effective_fault();
    view.pma_af                 = source.pmaAF;
    view.create_cycle           = source.create_cycle;
    view.last_hit_cycle         = source.last_hit_cycle;
endfunction:copy_tlb_entry

// 抽象职责：校验 RM 当前 byte 使用的 entry/context 形状，并计算 PBMT
// 非零且对应 PBMTE 关闭时的局部 PF/GPF overlay。该函数不产生 RM error，
// 调用者可将返回 0 解释为 entry/context 不一致。
function bit memblock_rm_readonly_api::eval_pbmt_fault_overlay(
    input tlb_entry_view_t entry,
    input tlb_request_context_view_t tlb_context,
    input bit s1_active,
    input bit s2_active,
    output bit force_s1_pf,
    output bit force_s2_gpf
);
    force_s1_pf = 1'b0;
    force_s2_gpf = 1'b0;
    if (!entry.valid || !tlb_context.valid) begin
        return 1'b0;
    end
    if (entry.s1_stage_active != s1_active ||
        entry.s2_stage_active != s2_active ||
        entry.s2xlate != tlb_context.s2xlate) begin
        return 1'b0;
    end
    if ((!s1_active && entry.s1_entry_pbmt != 2'd0) ||
        (!s2_active && entry.s2_entry_pbmt != 2'd0) ||
        (s1_active && entry.s1_entry_pbmt == 2'b11) ||
        (s2_active && entry.s2_entry_pbmt == 2'b11)) begin
        return 1'b0;
    end
    mmu_csr_runtime_state::compute_pbmt_fault_overlay(
        s1_active, s2_active, tlb_context.s2xlate,
        entry.s1_entry_pbmt, entry.s2_entry_pbmt,
        tlb_context.m_pbmt_en, tlb_context.h_pbmt_en,
        force_s1_pf, force_s2_gpf);
    return 1'b1;
endfunction:eval_pbmt_fault_overlay

function void memblock_rm_readonly_api::copy_uid_tlb_record(
    input  memblock_uid_tlb_record source,
    output uid_tlb_view_t view
);
    view = '{default:'0};
    view.valid                       = 1'b1;
    view.uid                         = source.uid;
    view.record_valid                = source.record_valid;
    view.pte_valid                   = source.pte_valid;
    view.vpn                         = source.vpn;
    view.s2xlate                     = source.s2xlate;
    view.is_hypervisor_inst          = source.is_hypervisor_inst;
    view.lookup_key                  = source.lookup_key;
    view.wait_epoch                  = source.uid_tlb_wait_epoch;
    view.wait_state                  = source.uid_tlb_wait_state;
    view.uid_wait_start_sample_seq  = source.uid_wait_start_sample_seq;
    view.first_request_fire_sample_seq = source.uid_tlb_first_request_fire_sample_seq;
    view.pte_update_cycle            = source.pte_update_cycle;
    view.payload_valid               = source.payload != null;
    view.request_s1_resolved_ppn     = source.request_s1_resolved_ppn;
    view.request_s2_resolved_ppn     = source.request_s2_resolved_ppn;
    view.request_gvpn                = source.request_gvpn;
    if (source.csr_snapshot != null) begin
        view.csr_update_seq = source.csr_snapshot.update_seq;
    end
endfunction:copy_uid_tlb_record

// 抽象职责：只读绑定已激活的向量身份；不把建表期预置ROB或尚未激活状态当执行实例。
function bit memblock_rm_readonly_api::vector_commit_capture_matches(
    input common_data_transaction data, input memblock_uid_t uid,
    input longint unsigned generation);
    status_transaction status;
    memblock_commit_event_t ev;
    if (data == null || !data.vector_rm_commit_capture_active ||
        data.vector_rm_table_generation != generation || !data.is_valid_uid(uid)) return 0;
    ev = data.vector_rm_commit_capture_event;
    status = data.get_status(uid);
    return ev.uid == uid && status.active && status.rob_commit && !status.terminal_done &&
        ev.dynamic_epoch == status.dynamic_epoch && ev.rob_key == status.get_rob_key() &&
        ev.reset_epoch == memblock_sync_pkg::get_l2tlb_current_reset_epoch() &&
        ev.commit_sample == memblock_sync_pkg::peek_current_dut_global_sample() &&
        ev.kind inside {MEMBLOCK_COMMIT_NORMAL, MEMBLOCK_COMMIT_FAULT} &&
        (ev.kind != MEMBLOCK_COMMIT_FAULT || status.fault);
endfunction

function memblock_rm_readonly_api::vector_dynamic_result_e
memblock_rm_readonly_api::read_vector_commit_for_rm(
    input longint unsigned generation, input memblock_commit_event_t event_item,
    output vector_context_view_t view, output string reason);
    common_data_transaction data;
    vector_instance_view_t instance;
    view = '0;
    reason = "";
    if (!try_get_common_data(data) || !vector_commit_capture_matches(data, event_item.uid, generation) ||
        event_item.dynamic_epoch != data.vector_rm_commit_capture_event.dynamic_epoch ||
        event_item.rob_key != data.vector_rm_commit_capture_event.rob_key ||
        event_item.reset_epoch != data.vector_rm_commit_capture_event.reset_epoch ||
        event_item.commit_sample != data.vector_rm_commit_capture_event.commit_sample ||
        event_item.kind != data.vector_rm_commit_capture_event.kind) begin
        reason = "vector commit query is outside its matching synchronous notification";
        return vector_dynamic_error(reason);
    end
    instance = '{valid:1, table_generation:generation, uid:event_item.uid,
        dynamic_epoch:event_item.dynamic_epoch, rob_key:event_item.rob_key};
    return read_vector_context_for_rm(instance, view, reason, 0, 1);
endfunction

function memblock_rm_readonly_api::vector_dynamic_result_e
memblock_rm_readonly_api::read_vector_instance_for_rm(
    input memblock_uid_t uid,
    input longint unsigned table_generation,
    output vector_instance_view_t view,
    output string reason,
    input bit require_epoch,
    input int unsigned expected_epoch,
    input bit allow_terminal,
    input bit commit_capture
);
    common_data_transaction data;
    main_control_transaction tr;
    status_transaction status;
    memblock_vector_runtime runtime;
    view = '0;
    reason = "";
    if (!try_get_common_data(data)) begin
        reason = "common data owner is not initialized";
        return VECTOR_DYNAMIC_WAIT;
    end
    if (commit_capture && !vector_commit_capture_matches(data, uid, table_generation)) begin
        reason = "vector commit capture has no approved matching event";
        return vector_dynamic_error(reason);
    end
    if (data.vector_rm_table_generation != table_generation) begin
        reason = "main table generation changed";
        return VECTOR_DYNAMIC_STALE;
    end
    if (!data.main_table_ready) begin
        reason = "main table is not published";
        return VECTOR_DYNAMIC_WAIT;
    end
    if (uid >= data.main_trans_num || uid >= data.main_table_by_uid.size() ||
        uid >= data.status_by_uid.size()) begin
        reason = $sformatf("dynamic input uid=%0d is outside the published table", uid);
        return vector_dynamic_error(reason);
    end
    tr = data.main_table_by_uid[uid];
    status = data.status_by_uid[uid];
    if (tr == null || status == null) begin
        reason = $sformatf("published vector main/status entry is missing uid=%0d", uid);
        return vector_dynamic_error(reason);
    end
    if (tr.uid != uid || status.uid != uid ||
        !(tr.op_class inside {MEMBLOCK_OP_CLASS_V_LOAD, MEMBLOCK_OP_CLASS_V_STORE})) begin
        reason = $sformatf("vector main/status identity mismatch uid=%0d", uid);
        return vector_dynamic_error(reason);
    end
    if (allow_terminal && !status.terminal_done) begin
        reason = "terminal context query requires a real terminal fact";
        return vector_dynamic_error(reason);
    end
    // 已绑定查询必须先按可信status判旧代，再看可能已清理的runtime；首次绑定不指定epoch。
    if (require_epoch && status.dynamic_epoch > expected_epoch) begin
        reason = "bound vector epoch was superseded";
        return VECTOR_DYNAMIC_STALE;
    end
    if (require_epoch && status.dynamic_epoch < expected_epoch) begin
        reason = $sformatf("bound vector epoch is ahead of status uid=%0d epoch=%0d", uid, expected_epoch);
        return vector_dynamic_error(reason);
    end
    if (!data.vec_runtime_table.exists(uid)) begin
        if (status.active || status.terminal_done) begin
            reason = $sformatf("vector runtime unavailable after activation or retirement uid=%0d", uid);
            return vector_dynamic_error(reason);
        end
        reason = "vector instance is not activated";
        return VECTOR_DYNAMIC_WAIT;
    end
    runtime = data.vec_runtime_table[uid];
    if (runtime == null) begin
        reason = $sformatf("vector runtime entry is null uid=%0d", uid);
        return vector_dynamic_error(reason);
    end
    if ((runtime.canceled && !allow_terminal && !(commit_capture &&
         data.vector_rm_commit_capture_event.kind == MEMBLOCK_COMMIT_FAULT)) ||
        runtime.dynamic_epoch < status.dynamic_epoch) begin
        reason = "vector instance was canceled or superseded";
        return VECTOR_DYNAMIC_STALE;
    end
    if (!status.active || runtime.uid != uid || runtime.dynamic_epoch != status.dynamic_epoch ||
        runtime.rob_key != status.get_rob_key() || runtime.rob_key != tr.get_rob_key() ||
        runtime.is_store != (tr.op_class == MEMBLOCK_OP_CLASS_V_STORE)) begin
        reason = $sformatf("vector runtime/status/ROB identity mismatch uid=%0d epoch=%0d", uid, status.dynamic_epoch);
        return vector_dynamic_error(reason);
    end
    view.valid = 1;
    view.table_generation = table_generation;
    view.uid = uid;
    view.dynamic_epoch = runtime.dynamic_epoch;
    view.rob_key = runtime.rob_key;
    return VECTOR_DYNAMIC_READY;
endfunction:read_vector_instance_for_rm

// 抽象职责：按已绑定身份读取首发历史配置的纯值；不读取latest CSR，不创建映射或权限上下文。
function memblock_rm_readonly_api::vector_dynamic_result_e
memblock_rm_readonly_api::read_vector_context_for_rm(
    input vector_instance_view_t instance,
    output vector_context_view_t view,
    output string reason,
    input bit allow_terminal,
    input bit commit_capture
);
    common_data_transaction data;
    vector_instance_view_t current_instance;
    vector_dynamic_result_e result;
    memblock_vector_runtime runtime;
    memblock_vector_access_context context_record;
    mmu_csr_runtime_state csr;
    bit [63:0] key;
    view = '0;
    reason = "";
    if (!instance.valid) begin
        reason = "vector context query requires a bound instance";
        return vector_dynamic_error(reason);
    end
    result = read_vector_instance_for_rm(instance.uid, instance.table_generation, current_instance, reason,
                                          1, instance.dynamic_epoch, allow_terminal, commit_capture);
    if (result != VECTOR_DYNAMIC_READY) return result;
    if (current_instance != instance) begin
        reason = "bound vector instance no longer matches current epoch/ROB";
        return VECTOR_DYNAMIC_STALE;
    end
    if (!try_get_common_data(data)) begin
        reason = "common data owner is not initialized";
        return VECTOR_DYNAMIC_WAIT;
    end
    runtime = data.vec_runtime_table[instance.uid];
    key = {instance.uid, instance.dynamic_epoch};
    if (!data.vector_access_context_by_instance.exists(key)) begin
        // DATA数由已发布形状限定；只在缺上下文时检查本宏成员，不扫描主表。
        foreach (runtime.uop[i]) begin
            // cancel也会将未发射成员置terminal，只有fire/issue事实才能证明上下文丢失。
            if (runtime.uop[i].fire_count != 0 || runtime.uop[i].issue_accepted) begin
                reason = $sformatf("issued vector context is missing uid=%0d epoch=%0d", instance.uid, instance.dynamic_epoch);
                return vector_dynamic_error(reason);
            end
        end
        reason = "waiting for first DATA fire context";
        return VECTOR_DYNAMIC_WAIT;
    end
    context_record = data.vector_access_context_by_instance[key];
    if (context_record == null || context_record.csr_snapshot == null) begin
        reason = $sformatf("vector context/CSR snapshot is missing uid=%0d epoch=%0d", instance.uid, instance.dynamic_epoch);
        return vector_dynamic_error(reason);
    end
    if (context_record.uid != instance.uid || context_record.dynamic_epoch != instance.dynamic_epoch ||
        context_record.rob_key != instance.rob_key || context_record.first_fire_sample == 0) begin
        reason = $sformatf("vector context identity/sample mismatch uid=%0d epoch=%0d", instance.uid, instance.dynamic_epoch);
        return vector_dynamic_error(reason);
    end
    if (!context_record.active && !allow_terminal && !(commit_capture &&
        data.vector_rm_commit_capture_event.kind == MEMBLOCK_COMMIT_FAULT)) begin
        reason = "vector access context is closed";
        return VECTOR_DYNAMIC_STALE;
    end
    csr = context_record.csr_snapshot;
    if (context_record.s2xlate != csr.expected_s2xlate(0)) begin
        reason = $sformatf("vector translation context mismatch uid=%0d epoch=%0d", instance.uid, instance.dynamic_epoch);
        return vector_dynamic_error(reason);
    end
    if (seq_csr_common::get_pma_pmp_model_en() &&
        (!context_record.permission_context.valid || context_record.permission_context.uid != instance.uid ||
         context_record.permission_context.dynamic_epoch != instance.dynamic_epoch ||
         context_record.permission_context.access_seq == 0 ||
         context_record.permission_context.csr_update_seq != csr.update_seq ||
         context_record.permission_context.capture_sample != context_record.first_fire_sample ||
         context_record.permission_context.priv_mode != csr.priv_dmode ||
         context_record.permission_context.debug != csr.priv_debug)) begin
        reason = $sformatf("vector permission context mismatch uid=%0d epoch=%0d", instance.uid, instance.dynamic_epoch);
        return vector_dynamic_error(reason);
    end
    view.instance = instance;
    view.first_fire_sample = context_record.first_fire_sample;
    view.s2xlate = context_record.s2xlate;
    view.permission_model_enabled = seq_csr_common::get_pma_pmp_model_en();
    view.permission = context_record.permission_context;
    view.csr.satp_mode = csr.satp_mode;
    view.csr.satp_asid = csr.satp_asid;
    view.csr.satp_ppn = csr.satp_ppn;
    view.csr.vsatp_mode = csr.vsatp_mode;
    view.csr.vsatp_asid = csr.vsatp_asid;
    view.csr.vsatp_ppn = csr.vsatp_ppn;
    view.csr.hgatp_mode = csr.hgatp_mode;
    view.csr.hgatp_vmid = csr.hgatp_vmid;
    view.csr.hgatp_ppn = csr.hgatp_ppn;
    view.csr.priv_virt = csr.priv_virt;
    view.csr.priv_spvp = csr.priv_spvp;
    view.csr.priv_imode = csr.priv_imode;
    view.csr.priv_dmode = csr.priv_dmode;
    view.csr.priv_mxr = csr.priv_mxr;
    view.csr.priv_sum = csr.priv_sum;
    view.csr.priv_vmxr = csr.priv_vmxr;
    view.csr.priv_vsum = csr.priv_vsum;
    view.csr.pmm_mseccfg = csr.pmm_mseccfg;
    view.csr.pmm_menvcfg = csr.pmm_menvcfg;
    view.csr.pmm_henvcfg = csr.pmm_henvcfg;
    view.csr.pmm_hstatus = csr.pmm_hstatus;
    view.csr.pmm_senvcfg = csr.pmm_senvcfg;
    view.csr.m_pbmt_en = csr.m_pbmt_en;
    view.csr.h_pbmt_en = csr.h_pbmt_en;
    view.csr.hd_misalign_ld_enable = csr.hd_misalign_ld_enable;
    view.csr.hd_misalign_st_enable = csr.hd_misalign_st_enable;
    view.csr.priv_debug = csr.priv_debug;
    view.csr.update_seq = csr.update_seq;
    view.valid = 1;
    return VECTOR_DYNAMIC_READY;
endfunction:read_vector_context_for_rm

// 抽象职责：retire同步通知内可靠读取即将删除的值；不要求RM事先轮询过，也不延迟回收。
function memblock_rm_readonly_api::vector_dynamic_result_e
memblock_rm_readonly_api::read_vector_retirement_for_rm(
    input memblock_uid_t uid, input longint unsigned generation,
    output vector_retained_view_t view, output string reason
);
    common_data_transaction data;
    memblock_vector_runtime runtime;
    status_transaction status;
    vector_retained_view_t empty_view, candidate;
    vector_dynamic_result_e result;
    view = empty_view;
    result = read_vector_instance_for_rm(uid, generation, candidate.instance, reason, 0, 0, 1);
    if (result != VECTOR_DYNAMIC_READY) return result;
    if (read_vector_static_for_rm(uid, candidate.static_input, reason) != VECTOR_INPUT_READY)
        return VECTOR_DYNAMIC_ERROR;
    result = read_vector_context_for_rm(candidate.instance, candidate.context_input, reason, 1);
    if (result != VECTOR_DYNAMIC_READY) return result;
    if (!try_get_common_data(data)) return VECTOR_DYNAMIC_WAIT;
    runtime = data.vec_runtime_table[uid];
    status = data.status_by_uid[uid];
    if (!status.rob_commit || !runtime.resources_released() ||
        (!status.fault && !runtime.execution_done())) begin
        reason = "retirement snapshot lacks final execution/resource facts";
        return vector_dynamic_error(reason);
    end
    candidate.uops = runtime.uop;
    candidate.retire_sample = memblock_sync_pkg::peek_current_dut_global_sample();
    candidate.fault = status.fault;
    candidate.success = status.success;
    candidate.canceled = runtime.canceled;
    candidate.written_back_count = runtime.written_back_count;
    candidate.fault_count = runtime.fault_count;
    candidate.released_count = runtime.released_count;
    candidate.exception_vec = status.exception_vec;
    candidate.fof_tail_written_back = runtime.fof_tail_written_back;
    candidate.fof_tail_canceled = runtime.fof_tail_canceled;
    candidate.fof_final_vl = runtime.fof_final_vl;
    candidate.fof_tail_wb_snapshot = runtime.fof_tail_wb_snapshot;
    candidate.valid = 1;
    view = candidate;
    return VECTOR_DYNAMIC_READY;
endfunction:read_vector_retirement_for_rm

function bit memblock_rm_readonly_api::read_main_transaction_for_rm(
    input  memblock_uid_t uid,
    output main_transaction_view_t view
);
    common_data_transaction data;
    view = '{default:'0};
    if (!try_get_common_data(data)) begin
        return report_query_miss("main_transaction", "common data owner is not initialized");
    end
    if (uid >= data.main_trans_num || data.main_table_by_uid.size() <= uid) begin
        return report_query_miss("main_transaction", $sformatf("uid=%0d is outside the initialized table", uid));
    end
    if (data.main_table_by_uid[uid] == null) begin
        return report_query_miss("main_transaction", $sformatf("uid=%0d has no table entry", uid));
    end
    copy_main_transaction(data.main_table_by_uid[uid], view);
    return 1'b1;
endfunction:read_main_transaction_for_rm

// 抽象职责：按UID提供已发布向量宏的静态值；不触发建表、参数派生或执行状态更新。
// 等待只用于发布前；已发布材料缺失必须报错，不能伪造空指令或预期异常。
function memblock_rm_readonly_api::vector_input_result_e
memblock_rm_readonly_api::read_vector_static_for_rm(
    input memblock_uid_t uid,
    output vector_static_view_t view,
    output string reason
);
    common_data_transaction data;
    main_transaction_view_t main_view;
    memblock_vector_table vec;
    vector_static_view_t empty_view;

    // 默认值包含空动态数组，失败查询不得遗留上一次成功输出。
    view = empty_view;
    reason = "";
    if (!try_get_common_data(data)) begin
        reason = "common data owner is not initialized";
        return VECTOR_INPUT_WAIT;
    end
    if (!data.main_table_ready) begin
        reason = "main table is not published";
        return VECTOR_INPUT_WAIT;
    end
    if (!read_main_transaction_for_rm(uid, main_view)) begin
        reason = $sformatf("published main entry is missing uid=%0d", uid);
        return VECTOR_INPUT_ERROR;
    end
    if (main_view.uid != uid) begin
        reason = $sformatf("main entry identity mismatch uid=%0d entry_uid=%0d", uid, main_view.uid);
    end else if (!(main_view.op_class inside {MEMBLOCK_OP_CLASS_V_LOAD, MEMBLOCK_OP_CLASS_V_STORE})) begin
        reason = "main entry belongs to the scalar path";
        return VECTOR_INPUT_NOT_VECTOR;
    end else begin
        // 内部对象仅在API内读取，绝不经view返回；本函数无耗时操作。
        vec = data.main_table_by_uid[uid].vec_table;
        if (vec == null) begin
            reason = $sformatf("published vector table is missing uid=%0d", uid);
        end else if (vec.static_cfg.v_form == MEMBLOCK_VEC_FORM_NONE ||
                     !(vec.layout.data_uop_num inside {[1:8]}) ||
                     !(vec.layout.data_uop_numLsElem inside {[1:MEMBLOCK_DUT_MAX_LS_ELEM]}) ||
                     vec.uop.size() != vec.layout.data_uop_num ||
                     vec.layout.lmul_x8 == 0 || vec.layout.emul_x8 == 0 || vec.layout.vlmax == 0) begin
            reason = $sformatf("incomplete vector static structure uid=%0d", uid);
        end else begin
            foreach (vec.uop[i]) begin
                if (vec.uop[i].vuopIdx != i) begin
                    reason = $sformatf("DATA identity mismatch uid=%0d index=%0d", uid, i);
                    break;
                end
            end
        end
    end
    if (reason != "") begin
        `uvm_error("VEC_RM_INPUT", reason)
        return VECTOR_INPUT_ERROR;
    end

    view.uid = main_view.uid;
    view.op_class = main_view.op_class;
    view.fu_type = main_view.fu_type;
    view.fu_op_type = main_view.fu_op_type;
    view.base_addr = main_view.src_0;
    view.cfg = vec.static_cfg;
    view.lmul_x8 = vec.layout.lmul_x8;
    view.emul_x8 = vec.layout.emul_x8;
    view.vlmax = vec.layout.vlmax;
    view.data_uop_num = vec.layout.data_uop_num;
    view.lsq_flow_reservation = vec.layout.data_uop_numLsElem;
    view.data_uops = new[vec.uop.size()];
    foreach (vec.uop[i]) view.data_uops[i] = vec.uop[i];
    return VECTOR_INPUT_READY;
endfunction:read_vector_static_for_rm

function bit memblock_rm_readonly_api::read_status_for_rm(
    input  memblock_uid_t uid,
    output status_view_t view
);
    common_data_transaction data;
    view = '{default:'0};
    if (!try_get_common_data(data)) begin
        return report_query_miss("status", "common data owner is not initialized");
    end
    if (uid >= data.main_trans_num || data.status_by_uid.size() <= uid) begin
        return report_query_miss("status", $sformatf("uid=%0d is outside the initialized table", uid));
    end
    if (data.status_by_uid[uid] == null) begin
        return report_query_miss("status", $sformatf("uid=%0d has no status entry", uid));
    end
    copy_status(data.status_by_uid[uid], view);
    return 1'b1;
endfunction:read_status_for_rm

function bit memblock_rm_readonly_api::read_active_atomic_owner_for_rm(
    output memblock_uid_t uid,
    output main_transaction_view_t main_view,
    output status_view_t status_view
);
    common_data_transaction data;

    uid = '0;
    main_view = '{default:'0};
    status_view = '{default:'0};
    if (!try_get_common_data(data) || data == null ||
        !data.active_atomic_barrier_valid) return 1'b0;
    uid = data.active_atomic_barrier_uid;
    return read_main_transaction_for_rm(uid, main_view) &&
           read_status_for_rm(uid, status_view) &&
           main_view.valid && status_view.valid;
endfunction:read_active_atomic_owner_for_rm

function bit memblock_rm_readonly_api::read_issue_membership_for_rm(
    input  memblock_uid_t uid,
    output issue_membership_view_t view
);
    status_view_t status_view;
    view = '{default:'0};
    if (!read_status_for_rm(uid, status_view)) begin
        return 1'b0;
    end
    view.valid           = 1'b1;
    view.found           = status_view.active || status_view.queued_load ||
                           status_view.queued_sta || status_view.queued_std ||
                           status_view.load_dispatched || status_view.sta_dispatched ||
                           status_view.std_dispatched;
    view.queued_load     = status_view.queued_load;
    view.queued_sta      = status_view.queued_sta;
    view.queued_std      = status_view.queued_std;
    view.load_dispatched = status_view.load_dispatched;
    view.sta_dispatched  = status_view.sta_dispatched;
    view.std_dispatched  = status_view.std_dispatched;
    return 1'b1;
endfunction:read_issue_membership_for_rm

function bit memblock_rm_readonly_api::read_framework_context_for_rm(
    output framework_context_view_t view
);
    common_data_transaction data;

    view = '{default:'0};
    if (!try_get_common_data(data)) begin
        return report_query_miss("framework_context", "common data owner is not initialized");
    end
    view.valid                            = 1'b1;
    view.main_table_ready                 = data.main_table_ready;
    view.main_trans_num                   = data.main_trans_num;
    view.next_uid                         = data.next_uid;
    view.terminal_done_uid                = data.dispatch_progress.terminal_done_uid;
    view.global_stop_requested            = data.global_stop_requested;
    view.reset_backend_done               = memblock_sync_pkg::reset_backend_done;
    view.flush_in_progress                = data.flush_in_progress;
    view.redirect_phase                   = data.redirect_phase;
    view.redirect_drive_inflight          = data.redirect_drive_inflight;
    view.global_issue_epoch               = data.global_issue_epoch;
    view.dispatch_flush_epoch             = memblock_sync_pkg::dispatch_flush_epoch;
    view.dispatch_flush_in_progress       = memblock_sync_pkg::dispatch_flush_in_progress;
    view.ptw_wait_replay_count            = data.ptw_wait_replay_q.size();
    view.current_dut_sample_seq           = memblock_sync_pkg::peek_current_dut_global_sample();
    view.latest_drained_cancel_sample_seq = data.latest_drained_cancel_sample_seq;
    return 1'b1;
endfunction:read_framework_context_for_rm

// 抽象职责：被动采样的无副作用 owner 探测；正常缺失不生成 UVM_ERROR。
function bit memblock_rm_readonly_api::try_read_uid_by_rob_for_rm(
    input memblock_rob_key_t key, output memblock_uid_t uid);
    common_data_transaction data;
    memblock_rob_map_key_t map_key;
    uid = '0;
    if (!try_get_common_data(data)) return 0;
    map_key = {key.flag, key.value};
    if (!data.uid_by_active_rob.exists(map_key)) return 0;
    uid = data.uid_by_active_rob[map_key];
    return 1;
endfunction:try_read_uid_by_rob_for_rm

function bit memblock_rm_readonly_api::try_read_uid_by_sq_for_rm(
    input memblock_sq_key_t key, output memblock_uid_t uid);
    common_data_transaction data;
    memblock_sq_map_key_t map_key;
    uid = '0;
    if (!try_get_common_data(data)) return 0;
    map_key = {key.flag, key.value};
    if (!data.uid_by_sq.exists(map_key)) return 0;
    uid = data.uid_by_sq[map_key];
    return 1;
endfunction:try_read_uid_by_sq_for_rm

function bit memblock_rm_readonly_api::read_uid_by_rob_for_rm(
    input  memblock_rob_key_t key,
    output memblock_uid_t uid
);
    common_data_transaction data;
    memblock_rob_map_key_t map_key;
    uid = '0;
    if (!try_get_common_data(data)) begin
        return report_query_miss("uid_by_rob", "common data owner is not initialized");
    end
    map_key = {key.flag, key.value};
    if (!data.uid_by_active_rob.exists(map_key)) begin
        return report_query_miss("uid_by_rob", $sformatf("ROB key flag=%0d value=%0d is absent", key.flag, key.value));
    end
    uid = data.uid_by_active_rob[map_key];
    return 1'b1;
endfunction:read_uid_by_rob_for_rm

function bit memblock_rm_readonly_api::read_uid_by_lq_for_rm(
    input  memblock_lq_key_t key,
    output memblock_uid_t uid
);
    common_data_transaction data;
    memblock_lq_map_key_t map_key;
    uid = '0;
    if (!try_get_common_data(data)) begin
        return report_query_miss("uid_by_lq", "common data owner is not initialized");
    end
    map_key = {key.flag, key.value};
    if (!data.uid_by_lq.exists(map_key)) begin
        return report_query_miss("uid_by_lq", $sformatf("LQ key flag=%0d value=%0d is absent", key.flag, key.value));
    end
    uid = data.uid_by_lq[map_key];
    return 1'b1;
endfunction:read_uid_by_lq_for_rm

function bit memblock_rm_readonly_api::read_uid_by_sq_for_rm(
    input  memblock_sq_key_t key,
    output memblock_uid_t uid
);
    common_data_transaction data;
    memblock_sq_map_key_t map_key;
    uid = '0;
    if (!try_get_common_data(data)) begin
        return report_query_miss("uid_by_sq", "common data owner is not initialized");
    end
    map_key = {key.flag, key.value};
    if (!data.uid_by_sq.exists(map_key)) begin
        return report_query_miss("uid_by_sq", $sformatf("SQ key flag=%0d value=%0d is absent", key.flag, key.value));
    end
    uid = data.uid_by_sq[map_key];
    return 1'b1;
endfunction:read_uid_by_sq_for_rm

function bit memblock_rm_readonly_api::read_tlb_entry_for_rm(
    input  memblock_tlb_lookup_key_t key,
    output tlb_entry_view_t view
);
    common_data_transaction data;
    view = '{default:'0};
    if (!try_get_common_data(data)) begin
        return report_query_miss("tlb_entry", "common data owner is not initialized");
    end
    if (!data.tlb_entry_by_key.exists(key) || data.tlb_entry_by_key[key] == null) begin
        return report_query_miss("tlb_entry", "requested lookup key is absent");
    end
    copy_tlb_entry(data.tlb_entry_by_key[key], view);
    return 1'b1;
endfunction:read_tlb_entry_for_rm

// 抽象职责：复制monitor发布的唯一公共控制，不查询UID历史或创建映射。
function bit memblock_rm_readonly_api::read_shared_mmu_context_for_rm(
    input bit hyperinst, output tlb_request_context_view_t context_view);
    common_data_transaction data;
    mmu_csr_runtime_state csr;
    memblock_sync_pkg::dispatch_raw_csr_t raw;
    int unsigned raw_seq;
    context_view='0;
    if (memblock_sync_pkg::l2tlb_runtime_reset_active || !try_get_common_data(data) ||
        !memblock_sync_pkg::get_latest_runtime_csr_snapshot(raw,raw_seq) || !raw.valid)
        return 0;
    data.apply_raw_csr_runtime(raw,raw_seq);
    if (data.mmu_csr_state==null) return 0;
    csr=mmu_csr_runtime_state::type_id::create("rm_shared_context_local");
    csr.copy_from(data.mmu_csr_state);
    context_view.valid=1;
    context_view.is_hypervisor_inst=hyperinst;
    context_view.s2xlate=csr.expected_s2xlate(hyperinst);
    context_view.satp_mode        = csr.satp_mode;
    context_view.satp_asid        = csr.satp_asid;
    context_view.satp_ppn         = csr.satp_ppn;
    context_view.vsatp_mode       = csr.vsatp_mode;
    context_view.vsatp_asid       = csr.vsatp_asid;
    context_view.vsatp_ppn        = csr.vsatp_ppn;
    context_view.hgatp_mode       = csr.hgatp_mode;
    context_view.hgatp_vmid       = csr.hgatp_vmid;
    context_view.hgatp_ppn        = csr.hgatp_ppn;
    context_view.priv_virt        = csr.priv_virt;
    context_view.priv_spvp        = csr.priv_spvp;
    context_view.pmm_mseccfg = csr.pmm_mseccfg;
    context_view.pmm_menvcfg = csr.pmm_menvcfg;
    context_view.pmm_henvcfg = csr.pmm_henvcfg;
    context_view.pmm_hstatus = csr.pmm_hstatus;
    context_view.pmm_senvcfg = csr.pmm_senvcfg;
    context_view.priv_imode       = csr.priv_imode;
    context_view.priv_dmode       = csr.priv_dmode;
    context_view.priv_mxr         = csr.priv_mxr;
    context_view.priv_sum         = csr.priv_sum;
    context_view.priv_vmxr        = csr.priv_vmxr;
    context_view.priv_vsum        = csr.priv_vsum;
    context_view.m_pbmt_en        = csr.m_pbmt_en;
    context_view.h_pbmt_en        = csr.h_pbmt_en;
    context_view.hd_misalign_ld_enable = csr.hd_misalign_ld_enable;
    context_view.hd_misalign_st_enable = csr.hd_misalign_st_enable;
    context_view.priv_debug       = csr.priv_debug;
    context_view.csr_update_seq   = csr.update_seq;
    return 1;
endfunction:read_shared_mmu_context_for_rm

// 抽象职责：以一次公共控制和完整VPN只读查询canonical映射；miss不建表。
function bit memblock_rm_readonly_api::resolve_shared_tlb_entry_for_rm(
    input bit [51:0] request_vpn, input tlb_request_context_view_t context_view,
    output tlb_entry_view_t entry_view, output tlb_request_context_view_t page_context);
    common_data_transaction data;
    mmu_csr_runtime_state csr;
    memblock_tlb_entry entry;
    memblock_tlb_lookup_result_e lookup_result;
    entry_view='0;page_context=context_view;
    page_context.request_vpn=request_vpn;
    page_context.request_translation_valid=0;
    page_context.request_s1_resolved_ppn=0;page_context.request_s2_resolved_ppn=0;
    page_context.request_gvpn=0;page_context.range_hit=0;
    if (!context_view.valid || !try_get_common_data(data)) begin
        page_context.valid=0;return 0;
    end
    csr=mmu_csr_runtime_state::type_id::create("rm_shared_lookup_local");
    csr.satp_mode=context_view.satp_mode;
    csr.satp_asid=context_view.satp_asid;
    csr.satp_ppn=context_view.satp_ppn;
    csr.vsatp_mode=context_view.vsatp_mode;
    csr.vsatp_asid=context_view.vsatp_asid;
    csr.vsatp_ppn=context_view.vsatp_ppn;
    csr.hgatp_mode=context_view.hgatp_mode;
    csr.hgatp_vmid=context_view.hgatp_vmid;
    csr.hgatp_ppn=context_view.hgatp_ppn;
    csr.priv_virt=context_view.priv_virt;
    csr.priv_spvp=context_view.priv_spvp;
    csr.pmm_mseccfg=context_view.pmm_mseccfg;
    csr.pmm_menvcfg=context_view.pmm_menvcfg;
    csr.pmm_henvcfg=context_view.pmm_henvcfg;
    csr.pmm_hstatus=context_view.pmm_hstatus;
    csr.pmm_senvcfg=context_view.pmm_senvcfg;
    csr.priv_imode=context_view.priv_imode;
    csr.priv_dmode=context_view.priv_dmode;
    csr.priv_mxr=context_view.priv_mxr;
    csr.priv_sum=context_view.priv_sum;
    csr.priv_vmxr=context_view.priv_vmxr;
    csr.priv_vsum=context_view.priv_vsum;
    csr.m_pbmt_en=context_view.m_pbmt_en;
    csr.h_pbmt_en=context_view.h_pbmt_en;
    csr.hd_misalign_ld_enable=context_view.hd_misalign_ld_enable;
    csr.hd_misalign_st_enable=context_view.hd_misalign_st_enable;
    csr.priv_debug=context_view.priv_debug;
    csr.update_seq=context_view.csr_update_seq;
    if (!data.find_existing_l2tlb_entry_by_req_with_snapshot(request_vpn,
        context_view.s2xlate,csr,page_context.request_key,page_context.entry_key,
        lookup_result,entry) || entry==null) begin
        page_context.valid=0;return 0;
    end
    copy_tlb_entry(entry,entry_view);
    page_context.range_hit=lookup_result==MEMBLOCK_TLB_LOOKUP_RANGE_HIT;
    data.derive_tlb_request_fields(entry,request_vpn,context_view.s2xlate,csr,
        page_context.request_translation_valid,page_context.request_s1_resolved_ppn,
        page_context.request_s2_resolved_ppn,page_context.request_gvpn);
    return 1;
endfunction:resolve_shared_tlb_entry_for_rm

function bit memblock_rm_readonly_api::read_tlb_request_context_for_rm(
    input  memblock_uid_t uid,
    input  bit [51:0] request_vpn,
    output tlb_request_context_view_t view,
    input int unsigned dynamic_epoch
);
    common_data_transaction data;
    mmu_csr_runtime_state csr;
    pma_pmp_uid_context_t permission_context;
    bit [1:0] s2xlate;
    bit context_active, is_hypervisor_inst;

    view = '{default:'0};
    if (!try_get_common_data(data)) begin
        return report_query_miss("tlb_request_context", "common data owner is not initialized");
    end
    // 中文注释：向量按显式epoch读取实例上下文；省略epoch的既有调用只读当前代。
    // 标量仍使用原UID记录，不把向量加入标量WAITING索引。
    if (data.is_valid_uid(uid) && data.main_table_by_uid[uid]!=null &&
        data.get_main_transaction(uid).op_class inside
        {MEMBLOCK_OP_CLASS_V_LOAD,MEMBLOCK_OP_CLASS_V_STORE}) begin
        if (dynamic_epoch == '1) dynamic_epoch=data.get_status(uid).dynamic_epoch;
        if (!data.read_vector_access_context(uid,dynamic_epoch,csr,s2xlate,
                                             permission_context,context_active))
            return report_query_miss("vector_tlb_context", "vector issue context is unavailable");
        is_hypervisor_inst=0;
    end else begin
        if (!read_shared_mmu_context_for_rm(
                memblock_op_behavior_util::is_guest_memory(
                    data.get_main_transaction(uid).fuType, data.get_main_transaction(uid).fuOpType), view)) return 0;
        view.uid = uid;
        view.request_vpn = request_vpn;
        return 1;
    end
    if (csr==null) return report_query_miss("tlb_request_context", "CSR snapshot is unavailable");

    view.valid            = 1'b1;
    view.uid              = uid;
    view.request_vpn      = request_vpn;
    view.s2xlate          = s2xlate;
    view.is_hypervisor_inst = is_hypervisor_inst;
    view.request_key      = csr.make_lookup_key(request_vpn, s2xlate);
    view.entry_key        = view.request_key;
    view.satp_mode        = csr.satp_mode;
    view.satp_asid        = csr.satp_asid;
    view.satp_ppn         = csr.satp_ppn;
    view.vsatp_mode       = csr.vsatp_mode;
    view.vsatp_asid       = csr.vsatp_asid;
    view.vsatp_ppn        = csr.vsatp_ppn;
    view.hgatp_mode       = csr.hgatp_mode;
    view.hgatp_vmid       = csr.hgatp_vmid;
    view.hgatp_ppn        = csr.hgatp_ppn;
    view.priv_virt        = csr.priv_virt;
    view.priv_spvp        = csr.priv_spvp;
    view.pmm_mseccfg = csr.pmm_mseccfg;
    view.pmm_menvcfg = csr.pmm_menvcfg;
    view.pmm_henvcfg = csr.pmm_henvcfg;
    view.pmm_hstatus = csr.pmm_hstatus;
    view.pmm_senvcfg = csr.pmm_senvcfg;
    view.priv_imode       = csr.priv_imode;
    view.priv_dmode       = csr.priv_dmode;
    view.priv_mxr         = csr.priv_mxr;
    view.priv_sum         = csr.priv_sum;
    view.priv_vmxr        = csr.priv_vmxr;
    view.priv_vsum        = csr.priv_vsum;
    view.m_pbmt_en        = csr.m_pbmt_en;
    view.h_pbmt_en        = csr.h_pbmt_en;
    view.hd_misalign_ld_enable = csr.hd_misalign_ld_enable;
    view.hd_misalign_st_enable = csr.hd_misalign_st_enable;
    view.priv_debug       = csr.priv_debug;
    view.csr_update_seq   = csr.update_seq;
    return 1'b1;
endfunction:read_tlb_request_context_for_rm

// 中文注释：保留向量冻结上下文查询入口，映射解析复用最新主线只读服务。
function bit memblock_rm_readonly_api::resolve_tlb_entry_key_for_rm(
    input memblock_uid_t uid, input bit [51:0] request_vpn,
    output tlb_request_context_view_t view, input int unsigned dynamic_epoch
);
    tlb_request_context_view_t context_view;
    tlb_entry_view_t entry_view;
    view = '0;
    if (!read_tlb_request_context_for_rm(uid, request_vpn, context_view, dynamic_epoch)) return 0;
    return resolve_shared_tlb_entry_for_rm(request_vpn, context_view, entry_view, view);
endfunction:resolve_tlb_entry_key_for_rm

// 抽象职责：只复制当前执行的标量身份和地址几何，不复制CSR/PTE或历史页。
function bit memblock_rm_readonly_api::read_access_identity_for_rm(
    input memblock_uid_t uid, output tlb_request_context_view_t identity);
    common_data_transaction data;
    main_control_transaction main_tr;
    status_transaction status_v;
    memblock_uid_tlb_record record;
    memblock_issue_target_e target;
    identity='0;
    if (!try_get_common_data(data) || !data.is_valid_uid(uid) ||
        data.main_table_by_uid[uid]==null || data.status_by_uid[uid]==null) return 0;
    main_tr=data.main_table_by_uid[uid];status_v=data.status_by_uid[uid];
    identity.valid=1;identity.uid=uid;
    identity.is_hypervisor_inst=memblock_op_behavior_util::is_guest_memory(
        main_tr.fuType,main_tr.fuOpType);
    identity.raw_address=identity.is_hypervisor_inst ? main_tr.src_0 :
        main_tr.src_0+{{52{main_tr.imm[11]}},main_tr.imm[11:0]};
    identity.request_fullva=identity.raw_address;
    identity.request_vaddr={14'b0,identity.raw_address[49:0]};
    identity.request_vpn=identity.request_vaddr[63:12];
    identity.address_inputs_valid=1;identity.request_valid=1;identity.checkfullva=1;
    identity.cmd=main_tr.fuType==MEMBLOCK_FUTYPE_STU ? 3'd1 : 3'd0;
    identity.size={1'b0,main_tr.fuOpType[1:0]};
    identity.reset_epoch=memblock_sync_pkg::get_l2tlb_current_reset_epoch();
    target=main_tr.fuType==MEMBLOCK_FUTYPE_STU ? MEMBLOCK_ISSUE_TARGET_STA : MEMBLOCK_ISSUE_TARGET_LOAD;
    identity.issue_epoch=status_v.get_target_issue_epoch(target);
    identity.replay_seq=status_v.replay_seq;
    if (data.uid_tlb_record_by_uid.exists(uid) && data.uid_tlb_record_by_uid[uid]!=null) begin
        record=data.uid_tlb_record_by_uid[uid];
        if (record.record_valid) identity.issue_sample=record.uid_wait_start_sample_seq;
    end
    return 1;
endfunction:read_access_identity_for_rm

// 抽象职责：只导出后页真实完成的运输身份，不能作为expected页表来源。
function bit memblock_rm_readonly_api::try_read_completed_later_split_provenance_for_rm(
    input memblock_uid_t uid,input int unsigned dynamic_epoch,input memblock_rob_key_t rob_key,
    input bit [51:0] request_vpn,input bit [1:0] request_s2xlate,
    output tlb_response_provenance_view_t provenance_view);
    common_data_transaction data;
    memblock_later_split_tlb_record record;
    provenance_view='0;
    if (!try_get_common_data(data) || !data.later_split_tlb_record_by_uid.exists(uid) ||
        data.later_split_tlb_record_by_uid[uid]==null) return 0;
    record=data.later_split_tlb_record_by_uid[uid];
    if (record.uid!=uid || record.dynamic_epoch!=dynamic_epoch || record.rob_key!=rob_key ||
        record.split_vpn!=request_vpn || record.s2xlate!=request_s2xlate ||
        record.state!=memblock_later_split_tlb_record::MEMBLOCK_LATER_SPLIT_COMPLETED ||
        record.split_fire_sample_seq==0 || record.lu1_request_sample_seq==0 ||
        (!record.issue_hit && (record.lu1_ptw_sample_seq==0 || record.l2_request_sample_seq==0)) ||
        record.response_sample_seq==0 || record.entry_generation==0 || record.payload==null ||
        record.payload.lookup_key!=record.entry_anchor_key ||
        record.payload.entry_generation!=record.entry_generation ||
        record.request_lookup_key.vpn!=request_vpn ||
        record.request_lookup_key.s2xlate!=request_s2xlate ||
        (!record.issue_hit && record.response_sample_seq<=record.l2_request_sample_seq)) return 0;
    provenance_view.valid=1;provenance_view.request_key=record.request_lookup_key;
    provenance_view.entry_key=record.entry_anchor_key;
    provenance_view.range_hit=record.request_lookup_key!=record.entry_anchor_key;
    provenance_view.response_token=record.response_token;
    provenance_view.response_sample_seq=record.response_sample_seq;
    provenance_view.entry_generation=record.entry_generation;
    return 1;
endfunction:try_read_completed_later_split_provenance_for_rm

function bit memblock_rm_readonly_api::try_read_later_split_load_response_for_rm(
    input  memblock_uid_t uid,
    input  int unsigned dynamic_epoch,
    input  memblock_rob_key_t rob_key,
    input  bit [51:0] request_vpn,
    output later_split_load_response_view_t response_view
);
    common_data_transaction data;
    memblock_later_split_tlb_record record;

    response_view = '{default:'0};
    if (!try_get_common_data(data) ||
        !data.later_split_tlb_record_by_uid.exists(uid) ||
        data.later_split_tlb_record_by_uid[uid] == null) begin
        return 1'b0;
    end
    record = data.later_split_tlb_record_by_uid[uid];
    if (record.uid != uid || record.dynamic_epoch != dynamic_epoch ||
        record.rob_key != rob_key || record.split_vpn != request_vpn ||
        record.state == memblock_later_split_tlb_record::MEMBLOCK_LATER_SPLIT_CANCELED ||
        record.split_fire_sample_seq == 0 ||
        record.lu1_request_sample_seq == 0 ||
        record.mabuf_response_sample_seq == 0 ||
        record.mabuf_response_sample_seq < record.lu1_request_sample_seq ||
        record.mabuf_response_vaddr != record.split_vaddr ||
        (record.mabuf_response_need_replay &&
         !record.mabuf_response_nc && !record.mabuf_response_mmio)) begin
        return 1'b0;
    end
    response_view.valid = 1'b1;
    response_view.uid = record.uid;
    response_view.dynamic_epoch = record.dynamic_epoch;
    response_view.rob_key = record.rob_key;
    response_view.vaddr = record.mabuf_response_vaddr;
    response_view.nc = record.mabuf_response_nc;
    response_view.mmio = record.mabuf_response_mmio;
    response_view.l2_request_observed = record.l2_request_sample_seq != 0;
    response_view.l2_request_sample_seq = record.l2_request_sample_seq;
    response_view.response_token = record.response_token;
    response_view.sample_seq = record.mabuf_response_sample_seq;
    return 1'b1;
endfunction:try_read_later_split_load_response_for_rm

function bit memblock_rm_readonly_api::try_read_first_split_access_context_for_rm(
    input memblock_uid_t uid,
    input int unsigned dynamic_epoch,
    input memblock_rob_key_t rob_key,
    input bit [63:0] original_vaddr,
    input longint unsigned bound_load_sample,
    output memblock_first_split_access_context_t context_view,
    output bit observation_pending
);
    common_data_transaction data;
    status_transaction status;
    memblock_first_split_access_context_t candidate;
    bit [63:0] expected_low_vaddr;

    context_view = '{default:'0};
    observation_pending = 1'b0;
    if (bound_load_sample == 0 || !try_get_common_data(data)) return 1'b0;
    // 必须先等消费边界，不能把尚未建立的context当作已经观察过但不存在。
    if (data.split_observed_sample_seq == 0 ||
        data.split_observed_reset_epoch != memblock_sync_pkg::get_l2tlb_current_reset_epoch() ||
        data.split_observed_sample_seq < bound_load_sample) begin
        observation_pending = 1'b1;
        return 1'b0;
    end
    if (!data.is_valid_uid(uid) || data.status_by_uid[uid] == null ||
        data.main_table_by_uid[uid] == null || data.main_table_by_uid[uid].vaddr != original_vaddr) return 1'b0;
    // V2 mabuf的低段可以向下对齐，但不能换成同页另一条line。
    expected_low_vaddr = {14'b0, original_vaddr[49:0]};
    case (data.main_table_by_uid[uid].fuOpType[1:0])
        2'd1: ;
        2'd2: if (original_vaddr[1:0] == 2'd1) expected_low_vaddr--;
        2'd3: begin
            case (original_vaddr[2:0])
                3'd1, 3'd2, 3'd3: expected_low_vaddr -= original_vaddr[2:0];
                3'd5: expected_low_vaddr--;
                default: ;
            endcase
        end
        default: return 1'b0;
    endcase
    status = data.status_by_uid[uid];
    candidate = status.first_split_access;
    if (!candidate.valid || candidate.uid != uid || status.dynamic_epoch != dynamic_epoch ||
        candidate.dynamic_epoch != dynamic_epoch || candidate.rob_key != rob_key ||
        status.get_rob_key() != rob_key || candidate.original_vaddr != original_vaddr ||
        candidate.reset_epoch != memblock_sync_pkg::get_l2tlb_current_reset_epoch() ||
        candidate.request_vaddr[49:12] != original_vaddr[49:12] ||
        candidate.request_vaddr[49:0] != expected_low_vaddr[49:0] ||
        candidate.request_vaddr[49:6] != original_vaddr[49:6] ||
        candidate.response_vaddr != candidate.request_vaddr ||
        candidate.request_sample_seq == 0 ||
        candidate.data_sample_seq <= candidate.request_sample_seq ||
        candidate.response_sample_seq <= candidate.data_sample_seq ||
        candidate.response_sample_seq > bound_load_sample ||
        candidate.later_page_seen || !candidate.data_cache_eligible ||
        candidate.response_nc || candidate.response_mmio || candidate.response_need_replay) return 1'b0;
    context_view = candidate;
    return 1'b1;
endfunction:try_read_first_split_access_context_for_rm

function bit memblock_rm_readonly_api::read_uid_tlb_for_rm(
    input  memblock_uid_t uid,
    output uid_tlb_view_t view
);
    common_data_transaction data;
    view = '{default:'0};
    if (!try_get_common_data(data)) begin
        return report_query_miss("uid_tlb", "common data owner is not initialized");
    end
    if (uid >= data.main_trans_num || !data.uid_tlb_record_by_uid.exists(uid) ||
        data.uid_tlb_record_by_uid[uid] == null) begin
        return report_query_miss("uid_tlb", $sformatf("uid=%0d has no UID-TLB record", uid));
    end
    copy_uid_tlb_record(data.uid_tlb_record_by_uid[uid], view);
    return 1'b1;
endfunction:read_uid_tlb_for_rm

function bit memblock_rm_readonly_api::read_memory_map(
    input  bit              overlay,
    input  bit              report_miss,
    input  mem_addr_t       addr,
    input  mem_line_mask_t  byte_mask,
    output memory_read_view_t view
);
    mem_addr_t      byte_addr;
    mem_line_addr_t line_addr;
    bit [9:0]        byte_offset;
    bit              miss;
    bit              corrupt_hit;

    view = '{default:'0};
    if (!mem_access_base_sequence::is_shared_memory_lifecycle_initialized()) begin
        if (report_miss) begin
            return report_query_miss(overlay ? "committed_overlay" : "initialized_backing",
                                     "shared-memory lifecycle is not initialized");
        end
        return 1'b0;
    end
    miss = 1'b0;
    corrupt_hit = 1'b0;
    foreach (byte_mask[i]) begin
        if (!byte_mask[i]) begin
            continue;
        end
        if (mem_addr_t'(i) > 48'hffff_ffff_ffff - addr) begin
            miss = 1'b1;
            continue;
        end
        byte_addr   = addr + mem_addr_t'(i);
        line_addr   = byte_addr[47:10];
        byte_offset = byte_addr[9:0];
        if (!overlay) begin
            // 只探测已有 backing line；这里禁止调用 ensure_main_line，避免 RM 查询改变主表。
            if (!mem_access_base_sequence::main_mem.exists(line_addr)) begin
                miss = 1'b1;
                continue;
            end
            view.data[(i * 8) +: 8] =
                mem_access_base_sequence::main_mem[line_addr][(byte_offset * 8) +: 8];
            view.byte_valid[i] = 1'b1;
        end
        else begin
            if (mem_access_base_sequence::write_overlay_corrupt_byte_mask.exists(line_addr) &&
                mem_access_base_sequence::write_overlay_corrupt_byte_mask[line_addr][byte_offset]) begin
                corrupt_hit = 1'b1;
                view.corrupt_byte_mask[i] = 1'b1;
            end
            else if (mem_access_base_sequence::write_overlay_byte_valid.exists(line_addr) &&
                     mem_access_base_sequence::write_overlay_byte_valid[line_addr][byte_offset]) begin
                view.data[(i * 8) +: 8] =
                    mem_access_base_sequence::write_overlay_mem[line_addr][(byte_offset * 8) +: 8];
                view.byte_valid[i] = 1'b1;
            end
            else begin
                miss = 1'b1;
            end
        end
    end

    if (miss && !corrupt_hit) begin
        if (report_miss) begin
            return report_query_miss(overlay ? "committed_overlay" : "initialized_backing",
                                     $sformatf("addr=0x%0h byte_mask=0x%0h has an unavailable byte",
                                               addr, byte_mask));
        end
        return 1'b0;
    end
    view.valid      = 1'b1;
    view.corrupt    = corrupt_hit;
    view.data_valid = !corrupt_hit && !miss;
    return 1'b1;
endfunction:read_memory_map

function bit memblock_rm_readonly_api::read_initialized_backing_for_rm(
    input  mem_addr_t       addr,
    input  mem_line_mask_t  byte_mask,
    output memory_read_view_t view
);
    return read_memory_map(1'b0, 1'b1, addr, byte_mask, view);
endfunction:read_initialized_backing_for_rm

function bit memblock_rm_readonly_api::try_read_initialized_backing_for_rm(
    input  mem_addr_t       addr,
    input  mem_line_mask_t  byte_mask,
    output memory_read_view_t view
);
    return read_memory_map(1'b0, 1'b0, addr, byte_mask, view);
endfunction:try_read_initialized_backing_for_rm

function bit memblock_rm_readonly_api::read_committed_overlay_for_rm(
    input  mem_addr_t       addr,
    input  mem_line_mask_t  byte_mask,
    output memory_read_view_t view
);
    return read_memory_map(1'b1, 1'b1, addr, byte_mask, view);
endfunction:read_committed_overlay_for_rm

function bit memblock_rm_readonly_api::try_read_committed_overlay_for_rm(
    input  mem_addr_t       addr,
    input  mem_line_mask_t  byte_mask,
    output memory_read_view_t view
);
    return read_memory_map(1'b1, 1'b0, addr, byte_mask, view);
endfunction:try_read_committed_overlay_for_rm

function bit memblock_rm_readonly_api::get_dcache_overlay_readiness_for_rm(
    output dcache_overlay_readiness_view_t view
);
    mem_access_base_sequence::dcache_aggregate_snapshot_t snapshot;

    view = '{default:'0};
    if (mem_access_base_sequence::peek_dcache_aggregate_snapshot(snapshot)) begin
        view.valid = 1'b1;
        view.ready = snapshot.dcache_overlay_read_ready;
        return 1'b1;
    end
    // owner release invalidates the live aggregate in the same drain-complete
    // flow, while committed overlay bytes intentionally remain readable.
    if (memblock_sync_pkg::dcache_responder_done) begin
        view.valid = 1'b1;
        view.ready = 1'b1;
        return 1'b1;
    end
    return 1'b0;
endfunction:get_dcache_overlay_readiness_for_rm

// 抽象职责：仅返回首次行选择诊断；没有 token 的查询不能授权任何指令错误。
function bit memblock_rm_readonly_api::read_l2_d_error_for_rm(
    input mem_addr_t line_addr, input longint unsigned sample, output l2_d_error_view_t view);
    mem_access_base_sequence::l2_d_error_line_record_t record;
    view = '0;
    if (!mem_access_base_sequence::query_l2_line_history_at_sample(line_addr, sample, record)) return 0;
    view.valid = 1;
    view.ledger_ready = 1;
    view.line_seen = record.valid;
    view.state = record.state;
    view.generation = record.generation;
    view.source_valid = record.source_valid;
    view.source = record.source;
    return 1;
endfunction:read_l2_d_error_for_rm

// 抽象职责：从实际消费 token 的已送达 beat 形成响应错误事实，不依赖永久行状态。
function bit memblock_rm_readonly_api::read_l2_response_for_rm(
    input longint unsigned token, input mem_addr_t line_addr,
    input longint unsigned sample, input bit [1:0] required_beats, output l2_d_error_view_t view);
    mem_access_base_sequence::l2_response_history_t record;
    bit available;
    view = '0;
    if (!mem_access_base_sequence::query_l2_response_history(token, line_addr, sample,
            required_beats, record, available)) return 0;
    view.valid = 1;
    view.ledger_ready = 1;
    view.line_seen = record.valid;
    view.consumption_proven = available;
    view.full_complete = record.full_complete;
    view.beat_valid = record.beat_valid;
    view.response_token = record.token;
    view.reset_epoch = record.reset_epoch;
    view.source_generation = record.source_generation;
    view.generation = record.line_generation;
    view.source_valid = record.valid;
    view.source = record.source;
    if (available) begin
        view.denied = (required_beats[0] && record.beat0.denied) || (required_beats[1] && record.beat1.denied);
        view.corrupt = (required_beats[0] && record.beat0.corrupt) || (required_beats[1] && record.beat1.corrupt);
        view.state = view.denied ? mem_access_base_sequence::L2_D_ERROR_DENIED :
            (view.corrupt ? mem_access_base_sequence::L2_D_ERROR_CORRUPT : mem_access_base_sequence::L2_D_ERROR_NONE);
        view.corrupt_activation_sample = required_beats[0] ? record.beat0.sample : record.beat1.sample;
        view.denied_activation_sample = view.denied ? view.corrupt_activation_sample : 0;
    end
    return 1;
endfunction:read_l2_response_for_rm

function bit memblock_rm_readonly_api::read_uncache_response_at_accept_for_rm(input longint unsigned sample,
    input bit [3:0] source, output mem_access_base_sequence::uncache_d_error_record_t record);
    return mem_access_base_sequence::read_uncache_response_at_accept(sample,source,record);
endfunction:read_uncache_response_at_accept_for_rm

function bit memblock_rm_readonly_api::read_uncache_response_by_token_for_rm(input longint unsigned token,
    output mem_access_base_sequence::uncache_d_error_record_t record);
    return mem_access_base_sequence::read_uncache_response_by_token(token,record);
endfunction:read_uncache_response_by_token_for_rm

function bit memblock_rm_readonly_api::read_uncache_write_fact_for_rm(input longint unsigned token,
    output mem_access_base_sequence::uncache_write_fact_t fact);
    return mem_access_base_sequence::read_uncache_write_fact(token,fact);
endfunction:read_uncache_write_fact_for_rm

function bit memblock_rm_readonly_api::read_uncache_d_error_for_rm(
    input memblock_uid_t       uid,
    input int unsigned         dynamic_epoch,
    input bit                  rob_flag,
    input bit [MEMBLOCK_ROB_VALUE_W-1:0] rob_value,
    input bit                  lq_flag,
    input bit [MEMBLOCK_LQ_VALUE_W-1:0] lq_value,
    input mem_addr_t           paddr,
    input int unsigned         size_bytes,
    input longint unsigned     sample,
    output uncache_d_error_view_t view
);
    mem_access_base_sequence::uncache_d_error_owner_t owner;
    mem_access_base_sequence::uncache_d_error_record_t record;
    mem_access_base_sequence::uncache_d_error_query_state_e query_state;
    bit identity_mismatch;
    bit address_mismatch;

    view = '{default:'0};
    owner = '{
        valid: 1'b1,
        uid: uid,
        dynamic_epoch: dynamic_epoch,
        rob_flag: rob_flag,
        rob_value: rob_value,
        lq_flag: lq_flag,
        lq_value: lq_value,
        uncache_lq_slot: '0
    };
    if (!mem_access_base_sequence::query_uncache_d_error_for_owner(
            owner, paddr, size_bytes, sample, query_state, record,
            identity_mismatch, address_mismatch)) begin
        return 1'b0;
    end
    view.valid             = 1'b1;
    view.found             = query_state == mem_access_base_sequence::UNCACHE_D_ERROR_QUERY_READY;
    view.not_ready         = query_state == mem_access_base_sequence::UNCACHE_D_ERROR_QUERY_NOT_READY;
    view.identity_mismatch = identity_mismatch;
    view.address_mismatch  = address_mismatch;
    if (view.found) begin
        view.denied    = record.denied;
        view.corrupt   = record.corrupt;
        view.source    = record.source;
        view.generation = record.generation;
        view.address   = record.address;
        view.size      = record.size;
        view.a_sample  = record.a_sample;
        view.d_sample  = record.d_sample;
    end
    return 1'b1;
endfunction:read_uncache_d_error_for_rm

function bit memblock_rm_readonly_api::read_pma_pmp_af_for_rm(
    input memblock_uid_t            uid,
    input int unsigned              dynamic_epoch,
    input bit                       translation_success,
    input bit [47:0]                paddr,
    input int unsigned              size_bytes,
    input pma_pmp_cmd_e             cmd,
    output pma_pmp_af_view_for_rm_t view
);
    common_data_transaction data;
    pma_pmp_eval_t          result;

    view = '{default:'0};
    if (!translation_success) begin
        // 翻译失败时 PMA/PMP 结果未定义，调用者不得把它解释为 fault 或 allow。
        return 1'b1;
    end
    if (!try_get_common_data(data) || data == null) begin
        return report_query_miss("pma_pmp", "common data owner is not initialized");
    end
    // 生产 RM 在两种配置下都需要物理权限。完整模型使用原 UID context，
    // 其余普通访存使用首发绑定，按实际 PA、访问宽度和命令查询同一历史表。
    if (!seq_csr_common::get_pma_pmp_model_en()) begin
        pma_pmp_rm_issue_t binding;
        pma_pmp_request_context_t request;
        memblock_vector_access_context vector_ctx;
        bit [63:0] key;
        key = {uid, dynamic_epoch};
        if (!data.is_valid_uid(uid) || data.main_table_by_uid[uid] == null ||
            data.pma_pmp_model == null)
            return report_query_miss("pma_pmp", $sformatf("missing model or instruction uid=%0d", uid));
        if (data.main_table_by_uid[uid].op_class inside {MEMBLOCK_OP_CLASS_V_LOAD, MEMBLOCK_OP_CLASS_V_STORE}) begin
            if (!data.vector_access_context_by_instance.exists(key))
                return report_query_miss("pma_pmp", $sformatf("missing vector issue uid=%0d epoch=%0d", uid, dynamic_epoch));
            vector_ctx = data.vector_access_context_by_instance[key];
            if (vector_ctx == null || vector_ctx.uid != uid || vector_ctx.dynamic_epoch != dynamic_epoch ||
                vector_ctx.first_fire_sample != vector_ctx.rm_permission_issue.request.capture_sample)
                return report_query_miss("pma_pmp", $sformatf("invalid vector issue uid=%0d epoch=%0d", uid, dynamic_epoch));
            binding = vector_ctx.rm_permission_issue;
        end else begin
            if (data.status_by_uid[uid] == null || data.status_by_uid[uid].dynamic_epoch != dynamic_epoch)
                return report_query_miss("pma_pmp", $sformatf("invalid scalar issue uid=%0d epoch=%0d", uid, dynamic_epoch));
            binding = data.status_by_uid[uid].rm_permission_issue;
        end
        request = binding.request;
        if (!request.valid || request.capture_sample == 0 || binding.uid != uid ||
            binding.dynamic_epoch != dynamic_epoch || binding.reset_epoch != data.pma_pmp_csr_replay_reset_epoch ||
            !memblock_sync_pkg::pma_pmp_csr_epoch_is_current(binding.reset_epoch))
            return report_query_miss("pma_pmp", $sformatf("invalid issue binding uid=%0d epoch=%0d", uid, dynamic_epoch));
        request.translation_success = translation_success;
        request.paddr = paddr;
        request.size_bytes = size_bytes;
        request.cmd = cmd;
        if (!data.pma_pmp_model.evaluate(request, result))
            return report_query_miss("pma_pmp", $sformatf("missing tables uid=%0d epoch=%0d pmp=%0d pma=%0d",
                uid, dynamic_epoch, request.pmp_generation, request.pma_generation));
    end else if (!data.evaluate_pma_pmp_for_uid_epoch(uid, dynamic_epoch,
                                                      translation_success, paddr,
                                                      size_bytes, cmd, result)) begin
        return report_query_miss(
            "pma_pmp",
            $sformatf("uid=%0d dynamic_epoch=%0d has no frozen PMA/PMP context or generation snapshot",
                      uid, dynamic_epoch));
    end
    data.pma_pmp_model.make_base_af_view(result, view);
    if (!view.valid || !view.translation_eligible) begin
        return report_query_miss(
            "pma_pmp",
            $sformatf("uid=%0d dynamic_epoch=%0d PMA/PMP result is not translation-eligible",
                      uid, dynamic_epoch));
    end
    return 1'b1;
endfunction:read_pma_pmp_af_for_rm

`endif
