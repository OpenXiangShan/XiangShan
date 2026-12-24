`ifndef MEMBLOCK_VECTOR_TYPES__SV
`define MEMBLOCK_VECTOR_TYPES__SV
// 中文注释：仅表示主表静态形式；NONE 用于标量，FOF tail 不属于独立宏形式。
typedef enum int unsigned {
    MEMBLOCK_VEC_FORM_NONE, MEMBLOCK_VEC_FORM_NORMAL,
    MEMBLOCK_VEC_FORM_WHOLE_REGISTER, MEMBLOCK_VEC_FORM_MASK_LOAD,
    MEMBLOCK_VEC_FORM_FOF
} memblock_vec_form_e;
// 中文注释：普通向量的地址模式；与 V2 fuOpType[6:5] 的 MOP 一一对应。
typedef enum int unsigned {
    MEMBLOCK_VEC_MODE_UNIT_STRIDE = 0,
    MEMBLOCK_VEC_MODE_INDEXED_UNORDERED = 1,
    MEMBLOCK_VEC_MODE_STRIDED = 2,
    MEMBLOCK_VEC_MODE_INDEXED_ORDERED = 3
} memblock_vec_mode_e;
// 中文注释：plus 经 seq_csr_common 冻结后的构建期配置；不保存任何运行期状态。
typedef struct {
    int unsigned op_class_vec_load_wt;
    int unsigned op_class_vec_store_wt;
    int unsigned vec_form_normal_wt;
    int unsigned vec_form_whole_register_wt;
    int unsigned vec_form_mask_load_wt;
    int unsigned vec_vl_profile;
    int unsigned vec_index_profile;
    int unsigned vec_vstart_profile;
    int unsigned vec_form_mask_store_wt;
    int unsigned vec_form_fof_wt;
    int unsigned vec_mode_unit_stride_wt;
    int unsigned vec_mode_strided_wt;
    int unsigned vec_mode_indexed_unordered_wt;
    int unsigned vec_mode_indexed_ordered_wt;
    int unsigned vec_vsew_e8_wt;
    int unsigned vec_vsew_e16_wt;
    int unsigned vec_vsew_e32_wt;
    int unsigned vec_vsew_e64_wt;
    int unsigned vec_veew_e8_wt;
    int unsigned vec_veew_e16_wt;
    int unsigned vec_veew_e32_wt;
    int unsigned vec_veew_e64_wt;
    int unsigned vec_vlmul_m1_wt;
    int unsigned vec_vlmul_m2_wt;
    int unsigned vec_vlmul_m4_wt;
    int unsigned vec_vlmul_m8_wt;
    int unsigned vec_vlmul_mf8_wt;
    int unsigned vec_vlmul_mf4_wt;
    int unsigned vec_vlmul_mf2_wt;
    int unsigned vec_whole_nf_1reg_wt;
    int unsigned vec_whole_nf_2reg_wt;
    int unsigned vec_whole_nf_4reg_wt;
    int unsigned vec_whole_nf_8reg_wt;
    int unsigned vec_vm_unmasked_wt;
    int unsigned vec_vm_masked_wt;
    int unsigned vec_mask_all_on_wt;
    int unsigned vec_mask_all_off_wt;
    int unsigned vec_mask_dense_wt;
    int unsigned vec_mask_sparse_wt;
    int unsigned vec_mask_random_wt;
    int unsigned vec_vma_undisturbed_wt;
    int unsigned vec_vma_agnostic_wt;
    int unsigned vec_vta_undisturbed_wt;
    int unsigned vec_vta_agnostic_wt;
    int unsigned vec_vtype_illegal_0_wt;
    int unsigned vec_base_aligned_wt;
    int unsigned vec_base_unaligned_wt;
    int unsigned vec_addr_guard_bytes;
    int unsigned vec_index_aligned_wt;
    int unsigned vec_stride_zero_wt;
    int unsigned vec_stride_pos_wt;
    int unsigned vec_stride_neg_wt;
    int unsigned vec_stride_min_eew_mult;
    int unsigned vec_stride_max_eew_mult;
    int unsigned vec_stride_aligned_wt;
    int unsigned vec_stride_unaligned_wt;
    int unsigned vec_uop_send_pri_en;
} memblock_vector_gen_cfg_t;
// 中文注释：宏指令共享输入，builder 一次生成，首次 issue 与 replay 均读取同一份。
// 基地址唯一保存在公共 src_0；index 分片保存在各 uop，不在此重复。
typedef struct packed {
    memblock_vec_form_e v_form;
    memblock_vec_mode_e v_mode;
    bit [7:0] vl;
    bit [1:0] vsew, veew;
    bit [2:0] vlmul, nf;
    bit vtypeIllegal, vm, vma, vta;
    bit [7:0] vstart;
    bit [MEMBLOCK_DUT_VLEN-1:0] src_mask;
    longint signed stride;
} memblock_vec_static_cfg_t;
// 中文注释：倍率以 1/8 为单位整数存储（1/2/4/8/16/32/64），避免 real 舍入。
// 相对地址范围包含初始 VL 下的 mask-off 元素，仅用作保守合法性检查。
typedef struct {
    int unsigned lmul_x8, emul_x8, vlmax;
    int unsigned data_uop_num, data_uop_numLsElem;
    bit addr_span_valid;
    longint signed addr_offset_lo, addr_offset_hi;
} memblock_vec_layout_t;
// 中文注释：每个 data-uop 的稳定描述；vuopIdx 为 0..D-1，不保存 LSQ 指针和完成位。
// 每侧静态资源需求由共享 F 派生；FOF tail 不占此数组。
typedef struct packed {
    bit [MEMBLOCK_DUT_UOP_IDX_W-1:0] vuopIdx;
    bit lastUop, isVleff;
    int unsigned uop_send_pri;
    bit [MEMBLOCK_DUT_VLEN-1:0] src2, indexedSrc1;
    bit [7:0] pdest;
    bit vecWen, v0Wen, vlWen;
} memblock_vec_uop_t;
// 中文注释：按需计算的有效元素/传输位置，不写成逐 flow 主表。
typedef struct {
    int unsigned element_idx, vuopIdx, index_slot, width_bytes;
    longint signed offset;
} memblock_vec_access_t;
// 中文注释：建表期地址关系诊断，只记录实际构造结果，不代表 RTL 已执行违例。
typedef struct {
    bit attempted, success, ref_valid;
    memblock_uid_t ref_uid;
    memblock_addr_reuse_kind_e kind;
    int unsigned ref_element, cur_element;
    bit [63:0] target_vaddr;
    string reason;
} memblock_vec_reuse_record_t;
// 只读向量收尾接口：具体实现后编译，公共状态不依赖mem_access类的编译顺序。
virtual class memblock_vector_terminal_memory_reader;
    pure virtual function bit shared_batches_empty();
endclass
// control topology关闭时epoch=0表示不适用，禁止调用未bootstrap的getter。
typedef struct packed {
    bit control_active;
    int unsigned control_epoch;
    longint unsigned l2_epoch,raw_version;
} memblock_vector_terminal_identity_t;
// 中文注释：仅向量诊断读取的A/GrantData响应阶段；UNKNOWN不允许暂停本地年龄。
typedef enum bit [1:0] { MEMBLOCK_EXTERNAL_UNKNOWN, MEMBLOCK_EXTERNAL_QUEUED,
                       MEMBLOCK_EXTERNAL_DRIVEN } memblock_external_phase_e;
typedef struct packed {
    bit valid;
    memblock_external_phase_e phase;
    bit [3:0] source;
    bit [47:0] line_addr;
    longint unsigned accept_sample,token,source_generation,reset_epoch,owner_generation;
} memblock_vector_external_response_t;
// scheduler全局服务窗口，只解释当前合法外部等待，不承诺某token必选。
// snapshot发布后复制；新发布/invalidate清空；消费者按采样差保守缩短剩余周期。
typedef struct packed {
    bit valid;
    longint unsigned sample_seq,raw_version,reset_epoch,owner_generation,service_cycle,due_cycle;
} memblock_vector_service_window_t;
// DCache responder的真实A准入结果，仅作为共享响应池背压诊断，不改变发送或响应选择。
typedef struct packed {
    bit valid,capacity_only;
    longint unsigned sample_seq,raw_version,reset_epoch,owner_generation,drive_cycle;
    bit [3:0] opcode;
    bit [5:0] source;
    bit [47:0] address;
    bit [1:0] alias_bits,param;
    bit [2:0] size;
    int unsigned pool_count,pool_limit;
} memblock_vector_a_admission_t;
// 同一物理sample的原子发布；complete=1且valid=0表示已发布但没有合法证据。
typedef struct packed {
    bit complete,valid;
    longint unsigned sample_seq,raw_version,reset_epoch,owner_generation;
    memblock_vector_a_admission_t previous,current;
    int unsigned eligible_now_count;
    longint unsigned service_cycle,due_cycle;
} memblock_vector_pre_a_root_t;
// 抽象职责：DCache发布值型诊断摘要，向量watchdog只读；不改变响应调度或driver字段。
virtual class memblock_vector_external_provider;
    pure virtual function void publish(input uvm_object publisher,
        input memblock_vector_external_response_t records[16],
        input longint unsigned sample_seq,raw_version,reset_epoch,owner_generation,
        input bit d_backpressured);
    virtual function void publish_service_window(input uvm_object publisher,
        input memblock_vector_service_window_t window);endfunction
    virtual function bit read_service_window(output memblock_vector_service_window_t window);
        window='0;return 0;
    endfunction
    virtual function void publish_pre_a_root(input uvm_object publisher,
        input memblock_vector_pre_a_root_t root);endfunction
    virtual function bit read_pre_a_root(output memblock_vector_pre_a_root_t root);
        root='0;return 0;
    endfunction
    pure virtual function void invalidate(input uvm_object publisher);
    pure virtual function bit healthy(input longint unsigned sample_seq);
    pure virtual function longint unsigned version();
    pure virtual function longint unsigned published_sample();
    // 只读响应方自身的两个代次域，避免公共状态类依赖后定义的responder类。
    pure virtual function bit response_domain_current(input memblock_vector_external_response_t record);
    pure virtual function bit read_source(input int unsigned source,
        output memblock_vector_external_response_t record);
    // 独立只读队列位置通道，避免修改原响应结构破坏既有整体相等比较。
    virtual function void publish_queue_ranks(input uvm_object publisher,
        input bit [15:0] valid_mask,input bit [15:0][4:0] ranks,
        input longint unsigned sample_seq,raw_version,reset_epoch,owner_generation);endfunction
    virtual function bit read_queue_rank(input int unsigned source,output bit [4:0] rank);
        rank='0;return 0;
    endfunction
endclass
`endif
