`ifndef MEMBLOCK_VECTOR_ACCESS_CONTEXT__SV
`define MEMBLOCK_VECTOR_ACCESS_CONTEXT__SV
// 中文注释：一个向量动态实例的公共配置快照；首个DATA真实fire创建，后续DATA复用。
// 不保存页面映射或逐flow完成位；取消仅撤销active，历史由显式消费者释放，reset统一清空。
class memblock_vector_access_context extends uvm_object;
    `uvm_object_utils(memblock_vector_access_context)
    memblock_uid_t uid;
    int unsigned dynamic_epoch;
    memblock_rob_key_t rob_key;
    bit active;
    longint unsigned first_fire_sample;
    bit [1:0] s2xlate;
    mmu_csr_runtime_state csr_snapshot;
    // 中文注释：保存首次fire时的权限表代数，而非某个地址的检查结论。
    // MODEL_EN=0时valid为0，不据此关闭DUT自身检查或屏蔽响应注错。
    pma_pmp_uid_context_t permission_context;
    pma_pmp_rm_issue_t rm_permission_issue;
    function new(string name="memblock_vector_access_context"); super.new(name); endfunction
endclass
`endif
