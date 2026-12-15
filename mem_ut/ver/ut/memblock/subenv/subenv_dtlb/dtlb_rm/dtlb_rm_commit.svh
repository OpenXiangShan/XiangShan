// 仅在 dtlb_rm_pkg 内使用。AF 只描述 LSU 原始位，不把 fault PA 当作翻译成功。
typedef struct packed {
    logic valid;
    rob_t rob;
    logic replay, flush_pipe;
    logic [23:0] vec;
} dtlb_rm_wb_t;

typedef struct packed {
    memblock_uid_t uid;
    int unsigned dynamic_epoch, issue_epoch, replay_seq;
    longint unsigned reset_epoch;
} dtlb_rm_owner_t;

typedef enum bit [2:0] {
    DTLB_NO_SAMPLE, DTLB_MODEL_OFF, DTLB_ID_MISMATCH, DTLB_REQ_MISMATCH,
    DTLB_NO_CONTEXT, DTLB_PROOF_READY
} dtlb_rm_proof_state_e;

typedef struct packed {
    bit valid;
    dtlb_rm_proof_state_e state;
    bit pma, pmp;
    bit [47:0] addr;
    int signed pma_index, pmp_index;
    longint unsigned pma_gen, pmp_gen;
} dtlb_rm_af_proof_t;

typedef enum bit [2:0] {
    DTLB_RAW_EQUAL, DTLB_AF_CONFIRMED, DTLB_VECTOR_XZ, DTLB_VECTOR_DIFFERENT,
    DTLB_AF_UNPROVEN, DTLB_AF_UNEXPECTED, DTLB_AF_MISSING
} dtlb_rm_verdict_e;

// 抽象职责：只允许单一原始页错误向量按同方向独立权限结果附加 AF。
// 对 PF/GPF 与 AF 的组合，V2 优先级保证前者胜出；其他位一律逐位检查。
function automatic dtlb_rm_verdict_e dtlb_rm_check_vector(
    input logic [23:0] expected_vec, actual_vec,
    input bit store_access, input dtlb_rm_af_proof_t proof);
    bit [23:0] af_mask;
    bit page_only, denied;
    if ($isunknown({expected_vec,actual_vec})) return DTLB_VECTOR_XZ;
    af_mask = store_access ? 24'h000080 : 24'h000020;
    page_only = store_access ? (expected_vec inside {24'h008000,24'h800000}) :
                               (expected_vec inside {24'h002000,24'h200000});
    denied = proof.valid && (proof.pma || proof.pmp);
    if (expected_vec == actual_vec)
        return page_only && denied ? DTLB_AF_MISSING : DTLB_RAW_EQUAL;
    if (!page_only || (expected_vec ^ actual_vec) != af_mask) return DTLB_VECTOR_DIFFERENT;
    if (!proof.valid) return DTLB_AF_UNPROVEN;
    return denied ? DTLB_AF_CONFIRMED : DTLB_AF_UNEXPECTED;
endfunction

function automatic bit dtlb_rm_vector_ok(input dtlb_rm_verdict_e verdict);
    return verdict inside {DTLB_RAW_EQUAL,DTLB_AF_CONFIRMED};
endfunction
