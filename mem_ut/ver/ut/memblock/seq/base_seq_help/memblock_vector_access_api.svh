// 本文件在common_data_transaction内include；公共表仍是页面映射的唯一owner。
// 抽象职责：首个DATA真实fire冻结实例配置，后续fire和store replay只复用，不预建VPN映射。
function void register_vector_access_on_issue(input memblock_uid_t uid,
    input int unsigned epoch, input longint unsigned fire_sample);
    bit [63:0] key;
    memblock_vector_access_context ctx;
    status_transaction status;
    mmu_csr_runtime_state snapshot;
    key={uid,epoch};
    status=get_status(uid);
    if (fire_sample==0 || epoch!=status.dynamic_epoch || !vec_runtime_table.exists(uid) ||
        vec_runtime_table[uid].dynamic_epoch!=epoch)
        `uvm_fatal("VEC_ACCESS", "vector context requires current instance and real nonzero fire sample")
    if (vector_access_context_by_instance.exists(key)) begin
        ctx=vector_access_context_by_instance[key];
        if (ctx==null || !ctx.active || ctx.rob_key!=status.get_rob_key())
            `uvm_fatal("VEC_ACCESS", "cannot reuse canceled or mismatched vector context")
        return;
    end
    // TODO(VEC_TRANSLATION_FENCE)：只约束新增向量场景，保留标量已有动态控制。
    if (seq_csr_common::get_csr_control_enable() || seq_csr_common::get_sfence_control_enable())
        `uvm_fatal("VEC_TRANSLATION_FENCE", "active vector CSR/fence concurrency requires the deferred adaptation")
    check_l2tlb_uid_registration_open("register_vector_access_on_issue");
    get_mmu_csr_snapshot(snapshot);
    ctx=memblock_vector_access_context::type_id::create($sformatf("vec_access_%0d_%0d",uid,epoch));
    ctx.uid=uid; ctx.dynamic_epoch=epoch; ctx.rob_key=status.get_rob_key();
    ctx.active=1; ctx.first_fire_sample=fire_sample; ctx.csr_snapshot=snapshot;
    ctx.s2xlate=snapshot.expected_s2xlate(1'b0);
    ctx.permission_context='{default:'0};
    // CSR写入是已采样事实，独立于是否开启权限检查；全mask-off也可能没有后续DTLB请求。
    // 仅消费截至首发拍已生效的写入，之后的写入留给后续请求。
    if (!apply_pma_pmp_csr_writes_before_request(fire_sample)) return;
    if (seq_csr_common::get_pma_pmp_model_en()) begin
        if (pma_pmp_model==null || !pma_pmp_model.capture_uid_context(uid,epoch,
                snapshot.priv_dmode,snapshot.priv_debug,0,0,'0,snapshot.update_seq,fire_sample) ||
            !pma_pmp_model.read_uid_context_for_epoch(uid,epoch,ctx.permission_context))
            `uvm_fatal("VEC_ACCESS", "failed to freeze vector PMA/PMP configuration")
    end else if (!freeze_rm_permission_issue(uid, epoch, fire_sample, snapshot.priv_dmode,
                                             snapshot, ctx.rm_permission_issue)) begin
        `uvm_fatal("VEC_ACCESS", "missing vector RM permission binding")
        return;
    end
    vector_access_context_by_instance[key]=ctx;
    `uvm_info("VEC_ACCESS_CAPTURE",$sformatf("uid=%0d epoch=%0d sample=%0d csr_seq=%0d s2xlate=%0d",
        uid,epoch,fire_sample,snapshot.update_seq,ctx.s2xlate),UVM_LOW)
endfunction

// 抽象职责：用显式实例保存的权限配置评估实际物理访问；旧epoch不借用model的latest UID记录。
function bit evaluate_vector_access_for_epoch(input memblock_uid_t uid, input int unsigned epoch,
    input bit translation_success, input bit [47:0] paddr, input int unsigned size_bytes,
    input pma_pmp_cmd_e cmd, output pma_pmp_eval_t result);
    bit [63:0] key;
    pma_pmp_uid_context_t ctx;
    pma_pmp_request_context_t request;
    result='{default:'0}; key={uid,epoch};
    if (pma_pmp_model==null || !vector_access_context_by_instance.exists(key)) return 0;
    ctx=vector_access_context_by_instance[key].permission_context;
    if (!ctx.valid) return 0;
    request='{valid:ctx.valid,translation_success:translation_success,paddr:paddr,
        size_bytes:size_bytes,cmd:cmd,priv_mode:ctx.priv_mode,debug:ctx.debug,
        keyid_enable:ctx.keyid_enable,cmode:ctx.cmode,keyid:ctx.keyid,
        csr_update_seq:ctx.csr_update_seq,pmp_generation:ctx.pmp_generation,
        pma_generation:ctx.pma_generation,capture_sample:ctx.capture_sample};
    return pma_pmp_model.evaluate(request,result);
endfunction

// 抽象职责：按显式UID/epoch复制历史上下文；不暴露内部可写句柄，不创建缺失记录或映射。
function bit read_vector_access_context(input memblock_uid_t uid, input int unsigned epoch,
    output mmu_csr_runtime_state snapshot, output bit [1:0] s2xlate,
    output pma_pmp_uid_context_t permission_context, output bit active);
    bit [63:0] key;
    memblock_vector_access_context ctx;
    snapshot=null; s2xlate=0; permission_context='{default:'0}; active=0;
    key={uid,epoch};
    if (!vector_access_context_by_instance.exists(key)) return 0;
    ctx=vector_access_context_by_instance[key];
    if (ctx==null || ctx.csr_snapshot==null) return 0;
    snapshot=mmu_csr_runtime_state::type_id::create("vector_access_read_snapshot");
    snapshot.copy_from(ctx.csr_snapshot);
    s2xlate=ctx.s2xlate; permission_context=ctx.permission_context; active=ctx.active;
    return 1;
endfunction

// 抽象职责：取消/正常retire撤销活动资格但保留历史；不失效全局映射或更改请求token。
function void close_vector_access_context(input memblock_uid_t uid, input int unsigned epoch);
    bit [63:0] key;
    key={uid,epoch};
    if (vector_access_context_by_instance.exists(key)) vector_access_context_by_instance[key].active=0;
endfunction

// 抽象职责：供第八至十章在旧事件及RM消费均收尾后显式释放历史；不猜测消费者完成。
// 公共retire确认真实资源和旧事件保护已收尾后调用；取消重执行在保护窗口关闭后调用。
function bit release_vector_access_context(input memblock_uid_t uid, input int unsigned epoch);
    bit [63:0] key;
    key={uid,epoch};
    if (!vector_access_context_by_instance.exists(key)) return 1;
    if (vector_access_context_by_instance[key].active) return 0;
    if (vec_runtime_table.exists(uid) && vec_runtime_table[uid].dynamic_epoch==epoch &&
        !vec_runtime_table[uid].resources_released()) return 0;
    vector_access_context_by_instance.delete(key);
    return 1;
endfunction
