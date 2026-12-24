`include "memblock_compile_params.svh"
class vector_merge_observer_monitor extends uvm_monitor;
    `uvm_component_utils(vector_merge_observer_monitor)
    virtual vector_merge_observer_interface vif;
    vector_merge_observer_cfg cfg;
    // 真实输入/反馈在转成二态raw之前保留四态身份；生产和软件共用decoder。
    typedef struct packed {
        logic valid,ready,rob_flag;
        logic [7:0] rob_value,pdest,elem_idx,elem_inside;
        logic [3:0] slot,reg_offset;
        logic [63:0] vaddr;
        logic [15:0] mask;
        logic [2:0] aligned_type;
    } load_request_sample_t;
    typedef struct packed {
        logic valid,external_miss,isvec,handled,cause,from_mab;
        logic rob_flag;
        logic [7:0] rob_value,elem_idx,elem_inside;
        logic [3:0] slot,reg_offset,mshr;
        logic [63:0] vaddr;
        logic [47:0] paddr;
        logic [15:0] mask;
        logic [2:0] aligned_type;
    } load_feedback_sample_t;

    typedef struct packed {
        logic valid,ready,response_valid,rob_flag;
        logic [7:0] rob_value,pdest;
        logic [6:0] uop_idx;
        logic [3:0] slot;
        logic [4:0] budget;
    } load_allocation_sample_t;

    function new(string name,uvm_component parent); super.new(name,parent); endfunction
    function void build_phase(uvm_phase phase);
        super.build_phase(phase);
        if(!uvm_config_db#(vector_merge_observer_cfg)::get(this,"","cfg",cfg))
            `uvm_fatal("VEC_MERGE_MON","missing passive capture configuration")
        if(!uvm_config_db#(virtual vector_merge_observer_interface)::get(this,"","vif",vif))
            `uvm_fatal("VEC_MERGE_MON","missing passive internal observation interface")
    endfunction
    // 容量拒绝私有状态：真实s2拒绝置位，后续新元素/完成/槽失代撤销；不产生执行事件。
    memblock_sync_pkg::vector_capacity_reject_t capacity_current[16];
    bit capacity_full_current;
    bit [15:0] mixed_reject_live;
    bit [15:0] capacity_waiting_current;
    // 候选身份未知后本冻结组只可撤销，后续pipe不得猜赢家；begin/reset解除。
    bit capacity_group_unknown;
    function bit same_capacity_reject(input memblock_sync_pkg::vector_capacity_reject_t a,b);
        a.sample_seq=0;a.reject_sample=0;b.sample_seq=0;b.reject_sample=0;
        return a.valid && b.valid && a==b;
    endfunction
    // 抽象职责：冻结MSHR真实占用及尚未收到首Grant的证人资格。
    function void observe_capacity_resources(input logic [15:0] occupied,grantfirst);
        capacity_full_current=occupied===16'hffff;
        if(!capacity_full_current) begin
            mixed_reject_live='0;memblock_sync_pkg::vector_mixed_reject_live='0;
        end
        capacity_waiting_current='0;
        for(int unsigned i=0;i<16;i++)
            capacity_waiting_current[i]=occupied[i]===1'b1 && grantfirst[i]===1'b0;
        // 冻结只能收缩上次完整发布，避免driver先于anchor后publisher结算的资格空窗。
        if(!capacity_full_current) memblock_sync_pkg::vector_capacity_full=0;
        memblock_sync_pkg::vector_capacity_waiting_grant &= capacity_waiting_current;
    endfunction
    // 抽象职责：将同边沿容量拒绝绑定到已知Merge分配，不把reject当作MISS/FLOW。
    function void observe_capacity_reject(input memblock_sync_pkg::vector_capacity_pipe_sample_t pipe_sample);
        memblock_sync_pkg::dispatch_raw_vec_flow_t alloc;
        memblock_sync_pkg::vector_capacity_reject_t rejected,previous;
        int unsigned slot;
        if(pipe_sample.valid===1'b0) return;
        // 已知非向量/未发射流水的未使用payload不参与向量诊断资格。
        if(pipe_sample.valid===1'b1 &&
           (pipe_sample.fire===1'b0 || pipe_sample.isvec===1'b0)) return;
        if($isunknown(pipe_sample)) begin
            capacity_group_unknown=1;
            foreach(capacity_current[i]) capacity_current[i]='0;
            foreach(memblock_sync_pkg::vector_capacity_reject[i]) memblock_sync_pkg::vector_capacity_reject[i]='0;
            return;
        end
        if(!pipe_sample.valid || !pipe_sample.fire || !pipe_sample.isvec) return;
        if(capacity_group_unknown) return;
        slot=pipe_sample.slot;previous=capacity_current[slot];capacity_current[slot]='0;
        if(!slot_valid[slot] || !capacity_full_current || pipe_sample.from_mab || pipe_sample.tlb_miss ||
           !pipe_sample.cache_valid || !pipe_sample.real_miss || !pipe_sample.no_mshr || pipe_sample.ready ||
           pipe_sample.cancel || pipe_sample.kill || pipe_sample.btot || pipe_sample.wbq ||
           pipe_sample.tag_errors!=0 || locally_canceled(pipe_sample.rob_flag,pipe_sample.rob_value)) begin
            memblock_sync_pkg::vector_capacity_reject[slot]='0;return;
        end
        alloc=slot_owner[slot];
        if(alloc.rob_flag!=pipe_sample.rob_flag || alloc.rob_value!=pipe_sample.rob_value ||
           alloc.pdest!=pipe_sample.pdest || alloc.observation_version!=observed_version) begin
            memblock_sync_pkg::vector_capacity_reject[slot]='0;return;
        end
        for(int unsigned i=0;i<16;i++)
            if(!mshr_owner[i].valid || mshr_owner[i].line_addr[47:6]==pipe_sample.paddr[47:6]) begin
                memblock_sync_pkg::vector_capacity_reject[slot]='0;return;
            end
        rejected='0;rejected.valid=1;rejected.is_fof=pipe_sample.is_fof;rejected.rob_flag=alloc.rob_flag;
        rejected.rob_value=alloc.rob_value;rejected.uop_idx=alloc.uop_idx;rejected.pdest=alloc.pdest;
        rejected.slot=4'(slot);rejected.generation=alloc.generation;
        rejected.allocation_sample=alloc.allocation_sample;rejected.raw_version=observed_version;
        rejected.flush_epoch=memblock_sync_pkg::dispatch_flush_epoch;
        rejected.elem=pipe_sample.elem;rejected.inside_idx=pipe_sample.inside_idx;
        rejected.vaddr=pipe_sample.vaddr;rejected.paddr=pipe_sample.paddr;
        rejected.mask=pipe_sample.mask;rejected.offset=pipe_sample.offset;
        rejected.aligned_type=pipe_sample.aligned_type;
        if(same_capacity_reject(previous,rejected)) rejected.reject_sample=previous.reject_sample;
        // 相同已发布访问只保留旧水位；新候选不能在anchor前增添public valid。
        if(!same_capacity_reject(memblock_sync_pkg::vector_capacity_reject[slot],rejected))
            memblock_sync_pkg::vector_capacity_reject[slot]='0;
        capacity_current[slot]=rejected;
        mixed_reject_live[slot]=1;
    endfunction
    // 抽象职责：完成同组发布后核验Merge身份；类型与元素资格由各等待helper分别核验。
    function void publish_capacity_observation(input longint unsigned sample_seq);
        memblock_sync_pkg::vector_capacity_reject_t rejected;
        memblock_sync_pkg::vector_merge_validity_t merge;
        for(int unsigned slot=0;slot<16;slot++) begin
            rejected=capacity_current[slot];merge=memblock_sync_pkg::vector_merge_validity[slot];
            if(capacity_group_unknown || !rejected.valid || !merge.valid || request_group_revoked[slot] ||
               memblock_sync_pkg::vector_diag_merge_revoked[slot] ||
               rejected.raw_version!=observed_version || rejected.flush_epoch!=memblock_sync_pkg::dispatch_flush_epoch ||
               rejected.rob_flag!=merge.rob_flag || rejected.rob_value!=merge.rob_value ||
               rejected.uop_idx!=merge.uop_idx || rejected.pdest!=merge.pdest ||
               rejected.generation!=merge.generation || rejected.allocation_sample!=merge.allocation_sample)
                rejected='0;
            if(rejected.valid) begin
                if(rejected.reject_sample==0) rejected.reject_sample=sample_seq;
                rejected.sample_seq=sample_seq;
            end
            if(!rejected.valid || !capacity_full_current) mixed_reject_live[slot]=0;
            memblock_sync_pkg::vector_mixed_reject_live[slot]=mixed_reject_live[slot];
            capacity_current[slot]=rejected;memblock_sync_pkg::vector_capacity_reject[slot]=rejected;
        end
        memblock_sync_pkg::vector_capacity_full=capacity_full_current;
        memblock_sync_pkg::vector_capacity_waiting_grant=capacity_waiting_current;
        memblock_sync_pkg::vector_capacity_sample=sample_seq;
    endfunction
    // 每槽分配身份仅由真实ALLOC建立；停采/reset/raw版本切换立即失效，不猜已有槽。
    bit slot_valid[16];
    memblock_sync_pkg::dispatch_raw_vec_flow_t slot_owner[16];
    longint unsigned slot_generation[16],observed_version;
    // MSHR身份仅真实分配递增；即使同source同行复用也不能继承旧等待。
    memblock_sync_pkg::vector_mshr_validity_t mshr_owner[16];
    longint unsigned mshr_generation[16];
    logic [4:0] mshr_cmd_current[16];
    bit [15:0] new_mshr_mask;
    // 仅完整、已知的新物理分配可在整组发布末尾撤销旧代拒绝标记。
    // 每拍begin清空，本拍已确认分配置位，finish消费；不改变原slot/MSHR owner。
    bit [15:0] normal_merge_publish_clear,normal_mshr_publish_clear;
    // 本拍任一分配身份未知时，不允许另一lane在同组发布时误清可能受影响的标记。
    bit normal_merge_allocation_unknown;
    // 本冻结组撤销的槽不能由组内较早的pending ALLOC重新开放；下一真实采样才重置。
    bit [15:0] request_group_revoked;
    // 本边沿冻结的控制许可，anchor后与blocker发布；不得并入blocker身份使FLOW丢基线。
    bit [1:0] captured_ordered_wait;
    // 仅保存本边沿freeze到anchor之间的内部stop2凭据；每拍覆盖，失效统一清空。
    // 不借用held blocker，也不把无效发送端的payload当成内部DATA的取消依据。
    memblock_sync_pkg::vector_ordered_internal_wait_t captured_ordered_internal_wait[2];
    // 仅诊断的物理LQ固定窗口：真实MISS建立，Replay注册后锁槽，断链不可复活。
    memblock_sync_pkg::vector_scalar_replay_observation_t scalar_replay_trace[`MEMBLOCK_DUT_LQ_SIZE];
    bit scalar_replay_locked[`MEMBLOCK_DUT_LQ_SIZE];
    longint unsigned scalar_replay_incarnation;
    typedef struct packed {
        logic valid,isvec,handled,rob_flag,lq_flag,nc,mmio;
        logic [7:0] rob_value;
        logic [6:0] lq_value;
        logic [3:0] mshr,trigger;
        logic [10:0] causes;
        logic [23:0] exceptions;
        logic [47:0] paddr;
    } scalar_cache_miss_sample_t;
    typedef struct packed {
        logic allocated,scheduled,blocking,rob_flag,lq_flag,isvec,canceled;
        logic [7:0] rob_value;
        logic [6:0] lq_value;
        logic [4:0] mshr;
        logic [10:0] causes;
    } scalar_replay_sample_t;
    typedef struct packed {
        logic flag;
        logic [6:0] value;
    } scalar_replay_block_sq_sample_t;
    // forward-store 原始四态输入：只有全部参与字段已知时才进入快照解码。
    typedef struct packed {
        logic head_flag;
        logic [6:0] head_value;
        logic sb_full;
        logic [55:0] sq_allocated,sq_committed,sq_addrvalid,sq_datavalid,sq_completed;
        logic [55:0] sq_unaligned,sq_isvec,sq_vec_mb_commit,sq_mmio,sq_nc,sq_cross16;
        logic [55:0] sq_has_exception,sq_wait_store_s2,sq_st_data_ready_vec,sq_st_data_ready_vec_reg;
        logic [55:0] sq_uop_rob_flag;
        logic [55:0][7:0] sq_uop_rob_value;
        logic sq_deq_flag;
        logic [6:0] sq_deq_value;
        logic [1:0] sq_deq_count;
        logic sq_enq_flag;
        logic [6:0] sq_enq_value;
        logic sq_data_ready_flag;
        logic [6:0] sq_data_ready_value;
        logic [15:0] sb_valid,sb_inflight,sb_sameblock;
        logic [15:0][41:0] sb_ptag;
        logic [15:0] mshr_occupied,mshr_valid,mshr_grantfirst;
        logic [15:0][4:0] mshr_cmd;
        logic [15:0][47:0] mshr_line_addr;
        logic [15:0][63:0] mshr_generation,mshr_allocation_sample;
    } forward_store_raw_sample_t;
    function void invalidate_external_slots();
        foreach(capacity_current[i]) capacity_current[i]='0;
        capacity_full_current=0;capacity_waiting_current='0;capacity_group_unknown=0;
        foreach(scalar_replay_trace[i]) begin scalar_replay_trace[i]='0;scalar_replay_locked[i]=0;end
        captured_ordered_wait='0;invalidate_vector_mab();
        foreach(captured_ordered_internal_wait[i]) captured_ordered_internal_wait[i]='0;
        normal_merge_publish_clear='0;normal_mshr_publish_clear='0;
        normal_merge_allocation_unknown=0;request_group_revoked='0;
        foreach(mshr_owner[i]) mshr_owner[i]='0;
        foreach(mshr_cmd_current[i]) mshr_cmd_current[i]='0;
        memblock_sync_pkg::invalidate_vector_external_observation();
    endfunction
    // 抽象职责：对真实四态MSHR冻结输入维护唯一物理代次，并在发布前撤销旧诊断资格。
    // 正式capture逐槽调用；软件复用同一入口验证新分配/静默失效，不直接写预期mask。
    function void observe_external_mshr(input int unsigned i,input logic reset_sample,allocation,cancel,occupied,
        input logic [47:0] new_address,address);
            if(reset_sample!==1'b0 || allocation!==1'b0 ||
               occupied!==1'b1 ||
               $isunknown(address))
                memblock_sync_pkg::vector_diag_mshr_revoked[i]=1;
            if(reset_sample!==1'b0) begin mshr_owner[i]='0;return;end
            if(allocation===1'b1 && cancel===1'b0) begin
                mshr_owner[i]='0;mshr_owner[i].valid=1;
                mshr_owner[i].generation=++mshr_generation[i];
                mshr_owner[i].line_addr={new_address[47:6],6'b0};
                new_mshr_mask[i]=1;
                if(!$isunknown(new_address)) normal_mshr_publish_clear[i]=1;
            end else if(occupied!==1'b1 ||
                        mshr_owner[i].line_addr[47:6]!=address[47:6])
                mshr_owner[i].valid=0;
            if(memblock_sync_pkg::vector_mshr_validity[i].valid &&
               memblock_sync_pkg::vector_mshr_validity[i]!=mshr_owner[i])
                memblock_sync_pkg::vector_diag_mshr_revoked[i]=1;
    endfunction
    // 向量MAB诊断独立于scalar decoder。一个物理owner/part/attempt，不产生正式FLOW。
    typedef struct packed {
        logic valid,ready,isvec,rob_flag;
        logic [7:0] rob_value,pdest,elem_idx,elem_inside;
        logic [6:0] hw_uop_idx;
        logic [3:0] slot;
        logic [49:0] vaddr;
        logic [63:0] fullva;
    } vector_mab_owner_sample_t;
    typedef struct packed {
        vector_mab_owner_sample_t owner;
        logic cur_ptr,uncache,exception;
        logic [2:0] state;
        logic request_valid,request_ready,request_rob_flag;
        logic [7:0] request_rob_value,request_pdest;
        logic [6:0] request_hw_uop;
        logic [49:0] request_vaddr;
        logic [63:0] request_fullva;
        logic [15:0] request_mask;
        logic response_valid,response_rob_flag,response_from_mab,response_wakeup_selected;
        logic [7:0] response_rob_value,response_pdest;
        logic [6:0] response_hw_uop;
        logic [49:0] response_vaddr;
        logic [63:0] response_fullva;
        logic response_nc,response_mmio,response_wakeup,handled;
        logic [10:0] causes;
        logic [23:0] exceptions;
        logic [3:0] trigger,mshr;
        logic [47:0] paddr;
    } vector_mab_sample_t;
    typedef struct packed {
        logic valid,ready,rob_flag;
        logic [2:0] inst_type;
        logic [7:0] rob_value,pdest,elem_idx,elem_inside;
        logic [6:0] hw_uop_idx;
        logic [3:0] slot;
        logic [63:0] vaddr;
        logic [15:0] mask;
    } vector_ordered_element_sample_t;
    // private owner只由真实admission建立；part代次只随物理生命周期边界递增。
    memblock_sync_pkg::vector_mab_owner_t vector_mab_admitted,vector_mab_live_owner;
    memblock_sync_pkg::vector_mab_observation_t vector_mab_current;
    memblock_sync_pkg::vector_ordered_element_t vector_element_current[2];
    // 仅宏诊断使用的真实接受历史；按固定Merge槽保留，首次sample固定，不能由发布或重试重建。
    // observe写入；同槽新接受/分配、取消/未知、raw/reset/停采及冻结身份失配同时撤私有和公共。
    memblock_sync_pkg::vector_ordered_element_t vector_element_by_slot_current[2][16];
    longint unsigned vector_mab_incarnation,vector_mab_part_generation;
    // 标量低段专属只读生命周期；只由真实admission建立，不借Merge/LQ或当前head冷建。
    // poison在本占用保持，新admission/reset才清；incarnation单调隔离物理重用。
    memblock_sync_pkg::vector_scalar_mab_lifecycle_t scalar_mab_current;
    longint unsigned scalar_mab_incarnation;
    // private只保留当前真实holder占用内的反压事实；跨replay空拍保留，失代即撤私有/公共两份。
    memblock_sync_pkg::vector_mab_blocked_request_t vector_mab_blocked_current[16];
    function void invalidate_vector_mab();
        invalidate_scalar_mab_lifecycle();
        vector_mab_admitted='0;vector_mab_live_owner='0;vector_mab_current='0;
        foreach(vector_mab_blocked_current[i]) begin
            vector_mab_blocked_current[i]='0;memblock_sync_pkg::vector_mab_blocked_request[i]='0;
        end
        foreach(vector_element_current[i]) vector_element_current[i]='0;
        memblock_sync_pkg::vector_mab='0;memblock_sync_pkg::vector_mab_binding='0;
        foreach(memblock_sync_pkg::vector_ordered_element[i])
            memblock_sync_pkg::vector_ordered_element[i]='0;
        foreach(vector_element_by_slot_current[i,j]) begin
            vector_element_by_slot_current[i][j]='0;
            memblock_sync_pkg::vector_ordered_element_by_slot[i][j]='0;
        end
    endfunction
    // 抽象职责：撤销标量低段证明，保留严格域门控，禁止停采后回退旧瞬态helper。
    function void invalidate_scalar_mab_lifecycle();
        scalar_mab_current='0;memblock_sync_pkg::vector_scalar_mab_lifecycle='0;
    endfunction
    function void poison_scalar_mab_lifecycle();
        scalar_mab_current.poisoned=1;
        scalar_mab_current.has_miss=0;scalar_mab_current.pending=0;
        memblock_sync_pkg::vector_scalar_mab_lifecycle=scalar_mab_current;
    endfunction
    // 抽象职责：从同边沿四态接收/holder/子请求/返回维护唯一标量MAB当前分片生命周期。
    // 低段/高段切换和完成回绕严格受真实状态门控；绝不改执行或资源账本。
    function void observe_scalar_mab_lifecycle(input vector_mab_sample_t sample,
        input vector_mab_owner_sample_t admission[3],input bit [2:0] canceled='0,
        input bit redirect_unknown=0);
        memblock_sync_pkg::vector_scalar_cache_owner_t owner;
        memblock_sync_pkg::vector_mshr_validity_t mshr;
        int unsigned accepted,selected;
        bit unknown_admission;
        memblock_sync_pkg::vector_scalar_mab_tracking=1;
        accepted=0;selected=0;unknown_admission=0;
        for(int unsigned i=0;i<3;i++) begin
            if(admission[i].valid!==1'b0 && admission[i].ready!==1'b0 &&
               $isunknown({admission[i].valid,admission[i].ready})) unknown_admission=1;
            if(admission[i].valid===1'b1 && admission[i].ready===1'b1) begin
                accepted++;selected=i;
            end
        end
        if(unknown_admission || accepted>1 || redirect_unknown) begin
            poison_scalar_mab_lifecycle();return;
        end
        if(accepted==1) begin
            scalar_mab_current='0;
            scalar_mab_current.incarnation=++scalar_mab_incarnation;
            if(canceled[selected] || admission[selected].isvec!==1'b0 ||
               $isunknown({admission[selected].rob_flag,admission[selected].rob_value,
                 admission[selected].pdest,admission[selected].hw_uop_idx,
                 admission[selected].vaddr,admission[selected].fullva}) || cfg.scalar_owner_reader==null ||
               !cfg.scalar_owner_reader.read_mab_owner(admission[selected].rob_flag,
                 admission[selected].rob_value,admission[selected].fullva,
                 memblock_sync_pkg::dispatch_flush_epoch,owner)) begin
                poison_scalar_mab_lifecycle();return;
            end
            scalar_mab_current.tracked=1;scalar_mab_current.cur_ptr=0;
            scalar_mab_current.owner=owner;
            scalar_mab_current.rob_flag=admission[selected].rob_flag;
            scalar_mab_current.rob_value=admission[selected].rob_value;
            scalar_mab_current.pdest=admission[selected].pdest;
            scalar_mab_current.hw_uop_idx=admission[selected].hw_uop_idx;
            scalar_mab_current.original_address=admission[selected].vaddr;
            scalar_mab_current.original_vaddr=admission[selected].fullva;
            scalar_mab_current.raw_version=observed_version;
            scalar_mab_current.reset_epoch=memblock_sync_pkg::get_l2tlb_current_reset_epoch();
            scalar_mab_current.sample_flush_epoch=memblock_sync_pkg::dispatch_flush_epoch;
            // 接收拍holder仍为旧值，不用它或旧子请求解释本次新占用。
            memblock_sync_pkg::vector_scalar_mab_lifecycle='0;return;
        end
        if(!scalar_mab_current.tracked || scalar_mab_current.poisoned) return;
        if(sample.owner.valid!==1'b1 || sample.owner.isvec!==1'b0 ||
           $isunknown({sample.owner.rob_flag,sample.owner.rob_value,sample.owner.pdest,
             sample.owner.hw_uop_idx,sample.owner.vaddr,sample.owner.fullva,
             sample.cur_ptr,sample.state,sample.uncache,sample.exception}) ||
           sample.owner.rob_flag!=scalar_mab_current.rob_flag ||
           sample.owner.rob_value!=scalar_mab_current.rob_value ||
           sample.owner.pdest!=scalar_mab_current.pdest ||
           sample.owner.hw_uop_idx!=scalar_mab_current.hw_uop_idx ||
           sample.owner.vaddr!=scalar_mab_current.original_address ||
           sample.owner.fullva!=scalar_mab_current.original_vaddr ||
           sample.uncache || sample.exception ||
           locally_canceled(scalar_mab_current.rob_flag,scalar_mab_current.rob_value) ||
           scalar_mab_current.raw_version!=observed_version ||
           scalar_mab_current.reset_epoch!=memblock_sync_pkg::get_l2tlb_current_reset_epoch() ||
           cfg.scalar_owner_reader==null || !cfg.scalar_owner_reader.read_mab_owner(
             scalar_mab_current.rob_flag,scalar_mab_current.rob_value,scalar_mab_current.original_vaddr,
             memblock_sync_pkg::dispatch_flush_epoch,owner) || owner!=scalar_mab_current.owner) begin
            poison_scalar_mab_lifecycle();return;
        end
        scalar_mab_current.sample_flush_epoch=memblock_sync_pkg::dispatch_flush_epoch;
        // 初始state0/1尚无MISS可等待；已建立MISS/pending后只允许真实重试阶段。
        if(scalar_mab_current.has_miss && !(sample.state inside {3'd2,3'd3})) begin
            poison_scalar_mab_lifecycle();return;
        end
        if(scalar_mab_current.pending && !(sample.state inside {3'd2,3'd3})) begin
            poison_scalar_mab_lifecycle();return;
        end
        // 0->1只允许低段完成后的s_req；1->0只允许高分片正常完成后的完成态。
        if(sample.cur_ptr!=scalar_mab_current.cur_ptr) begin
            if(!((!scalar_mab_current.cur_ptr && sample.cur_ptr && sample.state==3'd2) ||
                 (scalar_mab_current.cur_ptr && !sample.cur_ptr &&
                  sample.state inside {3'd4,3'd5})) ||
               scalar_mab_current.pending || scalar_mab_current.has_miss ||
               !scalar_mab_current.request_seen) begin
                poison_scalar_mab_lifecycle();return;
            end
            scalar_mab_current.has_miss=0;scalar_mab_current.pending=0;
            scalar_mab_current.request_seen=0;
            scalar_mab_current.request_vaddr='0;scalar_mab_current.request_fullva='0;
            scalar_mab_current.request_mask='0;scalar_mab_current.request_sample=0;
            scalar_mab_current.first_miss_sample=0;scalar_mab_current.paddr='0;
            scalar_mab_current.mshr_id='0;scalar_mab_current.mshr_generation=0;
            scalar_mab_current.mshr_allocation_sample=0;
            scalar_mab_current.cur_ptr=sample.cur_ptr;
        end
        if(sample.request_valid!==1'b0 && sample.request_ready!==1'b0 &&
           $isunknown({sample.request_valid,sample.request_ready})) begin
            poison_scalar_mab_lifecycle();return;
        end
        if(sample.request_valid===1'b1 && sample.request_ready===1'b1) begin
            if(sample.state==3'd2) begin
                if(scalar_mab_current.pending ||
                   $isunknown({sample.request_rob_flag,sample.request_rob_value,sample.request_pdest,
                     sample.request_hw_uop,sample.request_vaddr,sample.request_fullva,sample.request_mask}) ||
                   sample.request_rob_flag!=scalar_mab_current.rob_flag ||
                   sample.request_rob_value!=scalar_mab_current.rob_value ||
                   sample.request_pdest!=scalar_mab_current.pdest ||
                   sample.request_hw_uop!=scalar_mab_current.hw_uop_idx ||
                   sample.request_fullva!=scalar_mab_current.original_vaddr || sample.request_mask==0 ||
                   (scalar_mab_current.request_seen &&
                     (sample.request_vaddr!=scalar_mab_current.request_vaddr ||
                      sample.request_mask!=scalar_mab_current.request_mask))) begin
                    poison_scalar_mab_lifecycle();return;
                end
                scalar_mab_current.pending=1;scalar_mab_current.request_seen=1;
                scalar_mab_current.request_vaddr=sample.request_vaddr;
                scalar_mab_current.request_fullva=sample.request_fullva;
                scalar_mab_current.request_mask=sample.request_mask;scalar_mab_current.request_sample=0;
            end else if(sample.state==3'd4 && !scalar_mab_current.pending &&
                        !scalar_mab_current.has_miss) begin
                // 标量完成后的wakeup请求不是新的分片内存请求。
            end else begin
                poison_scalar_mab_lifecycle();return;
            end
        end
        if($isunknown(sample.response_valid)) begin
            poison_scalar_mab_lifecycle();return;
        end
        if(sample.response_valid===1'b1 && sample.state inside {3'd4,3'd5} &&
           sample.response_wakeup_selected===1'b1 &&
           !scalar_mab_current.pending && !scalar_mab_current.has_miss) return;
        if(sample.response_valid!==1'b0) begin
            if(sample.response_valid!==1'b1 || sample.state!=3 ||
               !scalar_mab_current.pending || scalar_mab_current.request_sample==0 ||
               $isunknown({sample.response_rob_flag,sample.response_rob_value,sample.response_pdest,
                 sample.response_hw_uop,sample.response_vaddr,sample.response_fullva,sample.causes,
                 sample.handled,sample.exceptions,sample.trigger,sample.response_nc,sample.response_mmio,
                 sample.response_wakeup}) ||
               sample.response_from_mab!==1'b1 || sample.response_wakeup_selected!==1'b0 ||
               sample.response_rob_flag!=scalar_mab_current.rob_flag ||
               sample.response_rob_value!=scalar_mab_current.rob_value ||
               sample.response_pdest!=scalar_mab_current.pdest ||
               sample.response_hw_uop!=scalar_mab_current.hw_uop_idx ||
               sample.response_vaddr!=scalar_mab_current.request_vaddr ||
               sample.response_fullva!={14'b0,scalar_mab_current.request_vaddr} ||
               sample.exceptions!=0 || sample.trigger!=4'hf ||
               sample.response_nc || sample.response_mmio || sample.response_wakeup) begin
                poison_scalar_mab_lifecycle();return;
            end
            if(sample.causes==11'd0) begin
                // 无replay完成：handled=0为命中，handled=1表示miss已由MSHR接收但当前分片数据已前递/完成。
                scalar_mab_current.pending=0;scalar_mab_current.has_miss=0;
                scalar_mab_current.paddr='0;scalar_mab_current.mshr_id='0;
                scalar_mab_current.mshr_generation=0;scalar_mab_current.mshr_allocation_sample=0;
                scalar_mab_current.first_miss_sample=0;
            end else if(sample.causes==11'h10 && sample.handled===1'b1) begin
                if($isunknown({sample.mshr,sample.paddr})) begin
                    poison_scalar_mab_lifecycle();return;
                end
                mshr=mshr_owner[sample.mshr];
                if(!mshr.valid || mshr.generation==0 || mshr.allocation_sample==0 ||
                   mshr.line_addr[47:6]!=sample.paddr[47:6] ||
                   (scalar_mab_current.has_miss &&
                    (scalar_mab_current.mshr_id!=sample.mshr ||
                     scalar_mab_current.paddr!=sample.paddr ||
                     scalar_mab_current.mshr_generation!=mshr.generation ||
                     scalar_mab_current.mshr_allocation_sample!=mshr.allocation_sample))) begin
                    poison_scalar_mab_lifecycle();return;
                end
                if(!scalar_mab_current.has_miss) begin
                    scalar_mab_current.has_miss=1;scalar_mab_current.mshr_id=sample.mshr;
                    scalar_mab_current.paddr=sample.paddr;scalar_mab_current.mshr_generation=mshr.generation;
                    scalar_mab_current.mshr_allocation_sample=mshr.allocation_sample;
                end
                scalar_mab_current.pending=0;
            end else if($countones(sample.causes)==1 && sample.causes!=11'h10 &&
                        sample.handled===1'b0) begin
                // 瞬态replay只结束当前attempt；已有MSHR身份保留，等待证明仍由该MSHR决定。
                scalar_mab_current.pending=0;
            end else begin
                poison_scalar_mab_lifecycle();return;
            end
        end
        if(scalar_mab_current.has_miss) begin
            mshr=mshr_owner[scalar_mab_current.mshr_id];
            if(!mshr.valid || mshr.generation!=scalar_mab_current.mshr_generation ||
               mshr.allocation_sample!=scalar_mab_current.mshr_allocation_sample ||
               mshr.line_addr[47:6]!=scalar_mab_current.paddr[47:6]) poison_scalar_mab_lifecycle();
        end
    endfunction
    // 抽象职责：补本边沿事件水位并复核软件owner/MSHR，再发布；水位不等于进展。
    function void publish_scalar_mab_lifecycle(input longint unsigned sample_seq);
        memblock_sync_pkg::vector_scalar_cache_owner_t owner;
        memblock_sync_pkg::vector_mshr_validity_t mshr;
        if(scalar_mab_current.tracked && !scalar_mab_current.poisoned) begin
            if(scalar_mab_current.admission_sample==0) scalar_mab_current.admission_sample=sample_seq;
            if(scalar_mab_current.pending && scalar_mab_current.request_sample==0)
                scalar_mab_current.request_sample=sample_seq;
            if(scalar_mab_current.has_miss && scalar_mab_current.first_miss_sample==0) begin
                scalar_mab_current.first_miss_sample=sample_seq;
                if(scalar_mab_current.mshr_allocation_sample==0)
                    scalar_mab_current.mshr_allocation_sample=mshr_owner[scalar_mab_current.mshr_id].allocation_sample;
            end
            if(scalar_mab_current.raw_version!=memblock_sync_pkg::vector_flow_observation_version ||
               scalar_mab_current.reset_epoch!=memblock_sync_pkg::get_l2tlb_current_reset_epoch() ||
               cfg.scalar_owner_reader==null || !cfg.scalar_owner_reader.read_mab_owner(
                 scalar_mab_current.rob_flag,scalar_mab_current.rob_value,scalar_mab_current.original_vaddr,
                 scalar_mab_current.sample_flush_epoch,owner) || owner!=scalar_mab_current.owner)
                poison_scalar_mab_lifecycle();
            mshr=memblock_sync_pkg::vector_mshr_validity[scalar_mab_current.mshr_id];
            if(scalar_mab_current.has_miss && (!mshr.valid ||
               mshr.generation!=scalar_mab_current.mshr_generation ||
               mshr.allocation_sample!=scalar_mab_current.mshr_allocation_sample ||
               mshr.line_addr[47:6]!=scalar_mab_current.paddr[47:6])) poison_scalar_mab_lifecycle();
        end
        scalar_mab_current.sample_seq=sample_seq;
        memblock_sync_pkg::vector_scalar_mab_lifecycle=scalar_mab_current;
    endfunction
    // 抽象职责：把MAB物理字段关联到已知正式Merge分配，绝不猜软件DATA编号。
    function memblock_sync_pkg::vector_mab_owner_t decode_vector_mab_owner(
        input vector_mab_owner_sample_t sample);
        memblock_sync_pkg::vector_mab_owner_t owner;
        memblock_sync_pkg::dispatch_raw_vec_flow_t allocation;
        owner='0;
        if(sample.valid!==1'b1 || sample.isvec!==1'b1 || $isunknown(sample) ||
           !slot_valid[sample.slot] || locally_canceled(sample.rob_flag,sample.rob_value)) return owner;
        allocation=slot_owner[sample.slot];
        if(allocation.rob_flag!=sample.rob_flag || allocation.rob_value!=sample.rob_value ||
           allocation.pdest!=sample.pdest || allocation.observation_version!=observed_version) return owner;
        owner.valid=1;owner.rob_flag=sample.rob_flag;owner.rob_value=sample.rob_value;
        owner.slot=sample.slot;owner.uop_idx=allocation.uop_idx;owner.hw_uop_idx=sample.hw_uop_idx;
        owner.pdest=sample.pdest;owner.elem_idx=sample.elem_idx;owner.elem_inside=sample.elem_inside;
        owner.vaddr=sample.vaddr;owner.fullva=sample.fullva;
        owner.merge_generation=allocation.generation;owner.allocation_sample=allocation.allocation_sample;
        owner.incarnation=vector_mab_incarnation;owner.raw_version=observed_version;
        owner.reset_epoch=memblock_sync_pkg::get_l2tlb_current_reset_epoch();
        return owner;
    endfunction
    // 抽象职责：冻结每lane最后真实ordered元素fire，当前stop2不能用未来输出代替该凭据。
    function void observe_vector_ordered_element(input vector_ordered_element_sample_t sample[2]);
        memblock_sync_pkg::vector_ordered_element_t receipt,old;
        memblock_sync_pkg::dispatch_raw_vec_flow_t allocation;
        for(int unsigned lane=0;lane<2;lane++) begin
            receipt=vector_element_current[lane];
            if(receipt.valid && (!slot_valid[receipt.slot] ||
               slot_owner[receipt.slot].generation!=receipt.merge_generation ||
               slot_owner[receipt.slot].allocation_sample!=receipt.allocation_sample ||
               locally_canceled(receipt.rob_flag,receipt.rob_value))) receipt='0;
            if(sample[lane].valid===1'b1 && sample[lane].ready===1'b1) begin
                receipt='0;
                if(!$isunknown(sample[lane]) && sample[lane].inst_type==3 &&
                   slot_valid[sample[lane].slot] &&
                   !locally_canceled(sample[lane].rob_flag,sample[lane].rob_value)) begin
                    allocation=slot_owner[sample[lane].slot];
                    if(allocation.rob_flag==sample[lane].rob_flag &&
                       allocation.rob_value==sample[lane].rob_value && allocation.pdest==sample[lane].pdest) begin
                        receipt.valid=1;receipt.rob_flag=sample[lane].rob_flag;
                        receipt.rob_value=sample[lane].rob_value;receipt.slot=sample[lane].slot;
                        receipt.uop_idx=allocation.uop_idx;receipt.hw_uop_idx=sample[lane].hw_uop_idx;
                        receipt.pdest=sample[lane].pdest;receipt.elem_idx=sample[lane].elem_idx;
                        receipt.elem_inside=sample[lane].elem_inside;receipt.vaddr=sample[lane].vaddr;
                        receipt.mask=sample[lane].mask;receipt.merge_generation=allocation.generation;
                        receipt.allocation_sample=allocation.allocation_sample;receipt.raw_version=observed_version;
                    end
                end
            end
            old=memblock_sync_pkg::vector_ordered_element[lane];old.sample_seq=receipt.sample_seq;
            if(!receipt.valid || receipt!=old) memblock_sync_pkg::vector_ordered_element[lane].valid=0;
            vector_element_current[lane]=receipt;
        end
        observe_vector_ordered_receipt_history(sample);
    endfunction
    // 抽象职责：物理槽换主或接受新元素时立即撤销两lane旧凭据，不等冻结发布。
    function void revoke_ordered_receipt_slot(input int unsigned slot);
        if(slot>=16) return;
        for(int unsigned lane=0;lane<2;lane++) begin
            vector_element_by_slot_current[lane][slot]='0;
            memblock_sync_pkg::vector_ordered_element_by_slot[lane][slot]='0;
        end
    endfunction
    // 抽象职责：按原始握手和正式Merge分配保存仍在执行的ordered元素；无关槽不会抹掉旧事实。
    function void observe_vector_ordered_receipt_history(input vector_ordered_element_sample_t sample[2]);
        memblock_sync_pkg::vector_ordered_element_t receipt;
        memblock_sync_pkg::dispatch_raw_vec_flow_t allocation;
        bit collision;
        for(int unsigned lane=0;lane<2;lane++) begin
            for(int unsigned slot=0;slot<16;slot++) begin
                receipt=vector_element_by_slot_current[lane][slot];allocation=slot_owner[slot];
                if(receipt.valid && (!slot_valid[slot] || receipt.raw_version!=observed_version ||
                   allocation.observation_version!=observed_version || receipt.slot!=slot ||
                   receipt.rob_flag!=allocation.rob_flag || receipt.rob_value!=allocation.rob_value ||
                   receipt.uop_idx!=allocation.uop_idx || receipt.pdest!=allocation.pdest ||
                   receipt.merge_generation!=allocation.generation ||
                   receipt.allocation_sample!=allocation.allocation_sample ||
                   locally_canceled(receipt.rob_flag,receipt.rob_value))) revoke_ordered_receipt_slot(slot);
            end
        end
        // valid0的payload无意义；可能真实接受却身份未知时不能续用任何旧历史。
        for(int unsigned lane=0;lane<2;lane++) begin
            if(sample[lane].valid!==1'b0 &&
               ($isunknown({sample[lane].valid,sample[lane].ready}) || $isunknown(sample[lane]))) begin
                for(int unsigned slot=0;slot<16;slot++) revoke_ordered_receipt_slot(slot);
                return;
            end
        end
        collision=sample[0].valid===1'b1 && sample[0].ready===1'b1 &&
            sample[1].valid===1'b1 && sample[1].ready===1'b1 && sample[0].slot==sample[1].slot;
        for(int unsigned lane=0;lane<2;lane++) begin
            if(sample[lane].valid!==1'b1 || sample[lane].ready!==1'b1) continue;
            revoke_ordered_receipt_slot(sample[lane].slot);
            // 原decoder已核真实握手及slot owner；同槽双fire不按循环顺序猜赢家。
            receipt=vector_element_current[lane];
            if(collision || sample[lane].inst_type!=3 || !receipt.valid) continue;
            allocation=slot_owner[sample[lane].slot];
            if(!slot_valid[sample[lane].slot] || allocation.observation_version!=observed_version ||
               receipt.slot!=sample[lane].slot || receipt.raw_version!=observed_version ||
               receipt.rob_flag!=allocation.rob_flag || receipt.rob_value!=allocation.rob_value ||
               receipt.uop_idx!=allocation.uop_idx || receipt.pdest!=allocation.pdest ||
               receipt.merge_generation!=allocation.generation ||
               receipt.allocation_sample!=allocation.allocation_sample) continue;
            receipt.sample_seq=0;
            vector_element_by_slot_current[lane][sample[lane].slot]=receipt;
        end
    endfunction
    // 抽象职责：冻结后再次核权威Merge身份，失配同时清私有/公共，防止下一空拍复活。
    function void publish_vector_ordered_receipt_history(input longint unsigned sample_seq);
        memblock_sync_pkg::vector_ordered_element_t receipt;
        memblock_sync_pkg::dispatch_raw_vec_flow_t allocation;
        memblock_sync_pkg::vector_merge_validity_t merge;
        for(int unsigned lane=0;lane<2;lane++) begin
            for(int unsigned slot=0;slot<16;slot++) begin
                receipt=vector_element_by_slot_current[lane][slot];allocation=slot_owner[slot];
                merge=memblock_sync_pkg::vector_merge_validity[slot];
                if(receipt.valid && (!slot_valid[slot] || receipt.raw_version!=observed_version ||
                   observed_version!=memblock_sync_pkg::vector_flow_observation_version ||
                   allocation.observation_version!=observed_version || receipt.slot!=slot ||
                   allocation.rob_flag!=receipt.rob_flag || allocation.rob_value!=receipt.rob_value ||
                   allocation.uop_idx!=receipt.uop_idx || allocation.pdest!=receipt.pdest ||
                   allocation.generation!=receipt.merge_generation ||
                   allocation.allocation_sample!=receipt.allocation_sample ||
                   locally_canceled(receipt.rob_flag,receipt.rob_value) ||
                   !merge.valid || memblock_sync_pkg::vector_diag_merge_revoked[slot] ||
                   merge.rob_flag!=receipt.rob_flag || merge.rob_value!=receipt.rob_value ||
                   merge.uop_idx!=receipt.uop_idx || merge.pdest!=receipt.pdest ||
                   merge.generation!=receipt.merge_generation ||
                   merge.allocation_sample!=receipt.allocation_sample)) receipt='0;
                if(receipt.valid && receipt.sample_seq==0) receipt.sample_seq=sample_seq;
                vector_element_by_slot_current[lane][slot]=receipt;
                memblock_sync_pkg::vector_ordered_element_by_slot[lane][slot]=receipt;
            end
        end
    endfunction
    // 未知采样只能撤资格并锁存拒绝，不能伪装成物理part边界清掉已有binding/poison。
    function void poison_vector_mab_context();
        if(vector_mab_current.valid) begin
            vector_mab_current.poisoned=1;vector_mab_current.has_miss=0;vector_mab_current.pending=0;
        end else vector_mab_admitted.valid=0;
    endfunction
    // 抽象职责：跨重试保留当前part最后真实MISS；任何失配先撤公共资格，再等anchor发布新事实。
    function void observe_vector_mab(input vector_mab_sample_t sample,
        input vector_mab_owner_sample_t admission[3],input bit [2:0] admission_canceled='0);
        memblock_sync_pkg::vector_mab_owner_t owner;
        memblock_sync_pkg::vector_mab_observation_t old;
        int unsigned accepted;
        bit unknown_admission;
        accepted=0;unknown_admission=0;
        for(int unsigned i=0;i<3;i++) begin
            if(admission[i].valid!==1'b0 && admission[i].ready!==1'b0 &&
               $isunknown({admission[i].valid,admission[i].ready})) unknown_admission=1;
            if(admission[i].valid===1'b1 && admission[i].ready===1'b1 &&
               !admission_canceled[i]) begin
                accepted++;vector_mab_incarnation++;
                vector_mab_admitted=decode_vector_mab_owner(admission[i]);
                vector_mab_current='0;
            end
        end
        if(unknown_admission || accepted>1) poison_vector_mab_context();
        owner=decode_vector_mab_owner(sample.owner);vector_mab_live_owner=owner;
        if(sample.owner.valid===1'b0) begin
            vector_mab_current='0;
            // 新admission锁存前会看到旧req_valid=0；只有没有新握手时这才结束旧owner。
            if(accepted==0) vector_mab_admitted='0;
        end else if(!owner.valid || !vector_mab_admitted.valid || owner!=vector_mab_admitted ||
           $isunknown({sample.cur_ptr,sample.state,sample.uncache,sample.exception}))
            poison_vector_mab_context();
        else if(sample.uncache || sample.exception || !(sample.state==2 || sample.state==3)) begin
            // 正常初始化/收尾/非MISS阶段仅撤证明，保留同owner/part的身份与持续拒绝状态。
            vector_mab_current.has_miss=0;vector_mab_current.pending=0;
        end
        else begin
            if(!vector_mab_current.valid || vector_mab_current.owner!=owner ||
               vector_mab_current.cur_ptr!=sample.cur_ptr) begin
                vector_mab_current='0;vector_mab_current.valid=1;vector_mab_current.owner=owner;
                vector_mab_current.cur_ptr=sample.cur_ptr;
                vector_mab_current.part_generation=++vector_mab_part_generation;
            end
            if(sample.request_valid!==1'b0 && sample.request_ready!==1'b0 &&
               $isunknown({sample.request_valid,sample.request_ready})) vector_mab_current.poisoned=1;
            if(sample.request_valid===1'b1 && sample.request_ready===1'b1) begin
                if(sample.state!=2 || vector_mab_current.pending ||
                   $isunknown({sample.request_rob_flag,sample.request_rob_value,sample.request_pdest,
                     sample.request_hw_uop,sample.request_vaddr,sample.request_fullva,sample.request_mask}) ||
                   sample.request_rob_flag!=owner.rob_flag || sample.request_rob_value!=owner.rob_value ||
                   sample.request_pdest!=owner.pdest || sample.request_hw_uop!=owner.hw_uop_idx ||
                   sample.request_fullva!=owner.fullva || sample.request_mask==0 ||
                   (vector_mab_current.request_seen &&
                     (vector_mab_current.request_vaddr!=sample.request_vaddr ||
                      vector_mab_current.request_mask!=sample.request_mask))) vector_mab_current.poisoned=1;
                else begin
                    vector_mab_current.pending=1;vector_mab_current.request_seen=1;
                    vector_mab_current.request_vaddr=sample.request_vaddr;
                    vector_mab_current.request_fullva=sample.request_fullva;
                    vector_mab_current.request_mask=sample.request_mask;
                    vector_mab_current.request_sample=0;
                end
            end
            if(sample.response_valid!==1'b0) begin
                if(sample.response_valid!==1'b1 || sample.state!=3 || !vector_mab_current.pending ||
                   $isunknown({sample.response_rob_flag,sample.response_rob_value,sample.response_pdest,
                     sample.response_hw_uop,sample.response_vaddr,sample.response_fullva,sample.causes,
                     sample.handled,sample.exceptions,sample.trigger,sample.response_nc,
                     sample.response_mmio,sample.response_wakeup}) ||
                   sample.response_from_mab!==1'b1 || sample.response_wakeup_selected!==1'b0 ||
                   sample.response_rob_flag!=owner.rob_flag || sample.response_rob_value!=owner.rob_value ||
                   sample.response_pdest!=owner.pdest || sample.response_hw_uop!=owner.hw_uop_idx ||
                   sample.response_vaddr!=vector_mab_current.request_vaddr ||
                   sample.response_fullva!={14'b0,vector_mab_current.request_vaddr})
                    poison_vector_mab_context();
                else if(sample.causes!==11'h10 || sample.handled!==1'b1 ||
                   sample.exceptions!==24'b0 || sample.trigger!==4'hf ||
                   sample.response_nc!==1'b0 || sample.response_mmio!==1'b0 || sample.response_wakeup!==1'b0) begin
                    // 合法非MISS重试不提供外部等待；未发生身份矛盾时，后续真实MISS仍可建立证明。
                    vector_mab_current.has_miss=0;
                end else if($isunknown({sample.mshr,sample.paddr}) || !mshr_owner[sample.mshr].valid ||
                   mshr_owner[sample.mshr].line_addr[47:6]!=sample.paddr[47:6]) begin
                    poison_vector_mab_context();
                end else begin
                    if(vector_mab_current.first_miss_sample!=0 && (vector_mab_current.mshr_id!=sample.mshr ||
                       vector_mab_current.mshr_generation!=mshr_owner[sample.mshr].generation ||
                       vector_mab_current.mshr_allocation_sample!=mshr_owner[sample.mshr].allocation_sample ||
                       vector_mab_current.miss_paddr!=sample.paddr)) vector_mab_current.poisoned=1;
                    vector_mab_current.has_miss=1;vector_mab_current.miss_paddr=sample.paddr;
                    vector_mab_current.mshr_id=sample.mshr;
                    vector_mab_current.mshr_generation=mshr_owner[sample.mshr].generation;
                    vector_mab_current.mshr_allocation_sample=mshr_owner[sample.mshr].allocation_sample;
                    vector_mab_current.miss_sample=0;
                end
                vector_mab_current.pending=0;
            end
        end
        old=memblock_sync_pkg::vector_mab;
        if(!vector_mab_current.valid || vector_mab_current.poisoned || !vector_mab_current.has_miss ||
           old.owner!=vector_mab_current.owner || old.part_generation!=vector_mab_current.part_generation ||
           old.mshr_id!=vector_mab_current.mshr_id || old.mshr_generation!=vector_mab_current.mshr_generation ||
           old.miss_paddr!=vector_mab_current.miss_paddr) memblock_sync_pkg::vector_mab.valid=0;
        observe_vector_mab_blocked_requests(sample,admission,admission_canceled,accepted!=0);
    endfunction
    // 抽象职责：记录真实向量MAB拒绝及其同代holder；replay空拍不丢因果，未知/撤销不得复活。
    // 每拍固定16槽+3输入，不扫描UID、不写执行账本，也不改变原MAB资格或poison。
    function void observe_vector_mab_blocked_requests(input vector_mab_sample_t sample,
        input vector_mab_owner_sample_t admission[3],input bit [2:0] admission_canceled,
        input bit new_admission);
        memblock_sync_pkg::vector_mab_owner_t waiter,holder;
        memblock_sync_pkg::vector_mab_blocked_request_t fact;
        memblock_sync_pkg::dispatch_raw_vec_flow_t allocation;
        bit revoke_all;
        holder=vector_mab_live_owner;
        revoke_all=new_admission || !holder.valid || !vector_mab_admitted.valid ||
            holder!=vector_mab_admitted || vector_mab_current.poisoned ||
            memblock_sync_pkg::vector_mab_binding.poisoned ||
            $isunknown({sample.owner,sample.cur_ptr,sample.state,sample.uncache,sample.exception}) ||
            sample.uncache!==1'b0 || sample.exception!==1'b0;
        // 未知valid/ready不能与已保存拒绝事实拼接；只撤新增许可，不影响原MAB observer。
        for(int unsigned lane=0;lane<3;lane++)
            if(admission[lane].valid!==1'b0 &&
               ($isunknown(admission[lane]) || admission_canceled[lane])) revoke_all=1;
        for(int unsigned slot=0;slot<16;slot++) begin
            fact=vector_mab_blocked_current[slot];allocation=slot_owner[slot];
            if(revoke_all || !slot_valid[slot] || request_group_revoked[slot] ||
               fact.holder!=holder || fact.waiter.raw_version!=observed_version ||
               fact.waiter.reset_epoch!=memblock_sync_pkg::get_l2tlb_current_reset_epoch() ||
               fact.waiter.slot!=slot || fact.waiter.rob_flag!=allocation.rob_flag ||
               fact.waiter.rob_value!=allocation.rob_value || fact.waiter.uop_idx!=allocation.uop_idx ||
               fact.waiter.pdest!=allocation.pdest || fact.waiter.merge_generation!=allocation.generation ||
               fact.waiter.allocation_sample!=allocation.allocation_sample ||
               locally_canceled(fact.waiter.rob_flag,fact.waiter.rob_value)) fact='0;
            vector_mab_blocked_current[slot]=fact;
            if(!fact.valid) memblock_sync_pkg::vector_mab_blocked_request[slot]='0;
        end
        if(revoke_all) return;
        for(int unsigned lane=0;lane<3;lane++) begin
            if(admission[lane].valid!==1'b1 || admission[lane].ready!==1'b0 ||
               admission[lane].isvec!==1'b1 || $isunknown(admission[lane]) || admission_canceled[lane]) continue;
            waiter=decode_vector_mab_owner(admission[lane]);
            if(!waiter.valid || request_group_revoked[waiter.slot] ||
               waiter.rob_flag!=holder.rob_flag || waiter.rob_value!=holder.rob_value ||
               waiter.uop_idx==holder.uop_idx) continue;
            fact=vector_mab_blocked_current[waiter.slot];
            if(!fact.valid || fact.waiter!=waiter || fact.holder!=holder) begin
                fact='0;fact.valid=1;fact.waiter=waiter;fact.holder=holder;
                memblock_sync_pkg::vector_mab_blocked_request[waiter.slot]='0;
            end
            vector_mab_blocked_current[waiter.slot]=fact;
        end
    endfunction
    // 抽象职责：同组权威Merge发布后刷新反压快照，只补首次锚点，不把发布当作进展。
    function void publish_vector_mab_blocked_requests(input longint unsigned sample_seq);
        memblock_sync_pkg::vector_mab_blocked_request_t fact;
        memblock_sync_pkg::vector_merge_validity_t waiter_merge,holder_merge;
        memblock_sync_pkg::vector_mab_owner_t holder;
        // 实际holder在首次part前已admit/live；不能从尚为空的part owner推断缓冲释放。
        holder=vector_mab_live_owner;
        for(int unsigned slot=0;slot<16;slot++) begin
            fact=vector_mab_blocked_current[slot];
            waiter_merge=memblock_sync_pkg::vector_merge_validity[slot];
            holder_merge=memblock_sync_pkg::vector_merge_validity[holder.slot];
            // holder生命周期取owner，不以当前part的MSHR暂时无资格冒充释放。
            if(!fact.valid || !holder.valid || fact.holder!=holder ||
               holder!=vector_mab_admitted ||
               memblock_sync_pkg::vector_mab.poisoned || memblock_sync_pkg::vector_mab_binding.poisoned ||
               holder.raw_version!=observed_version || observed_version!=memblock_sync_pkg::vector_flow_observation_version ||
               holder.reset_epoch!=memblock_sync_pkg::get_l2tlb_current_reset_epoch() ||
               fact.waiter.raw_version!=observed_version || fact.waiter.reset_epoch!=holder.reset_epoch ||
               request_group_revoked[slot] || request_group_revoked[holder.slot] ||
               !waiter_merge.valid || waiter_merge.rob_flag!=fact.waiter.rob_flag ||
               waiter_merge.rob_value!=fact.waiter.rob_value || waiter_merge.uop_idx!=fact.waiter.uop_idx ||
               waiter_merge.pdest!=fact.waiter.pdest || waiter_merge.generation!=fact.waiter.merge_generation ||
               waiter_merge.allocation_sample!=fact.waiter.allocation_sample ||
               !holder_merge.valid || holder_merge.rob_flag!=holder.rob_flag || holder_merge.rob_value!=holder.rob_value ||
               holder_merge.uop_idx!=holder.uop_idx || holder_merge.pdest!=holder.pdest ||
               holder_merge.generation!=holder.merge_generation || holder_merge.allocation_sample!=holder.allocation_sample)
                fact='0;
            if(fact.valid) begin
                if(fact.blocked_sample==0) fact.blocked_sample=sample_seq;
                fact.sample_seq=sample_seq;
            end
            vector_mab_blocked_current[slot]=fact;
            memblock_sync_pkg::vector_mab_blocked_request[slot]=fact;
        end
    endfunction
    // 抽象职责：发布冻结的诊断事实并保留同context消费者封存的唯一binding，不能每拍重新绑定。
    function void publish_vector_mab(input longint unsigned sample_seq);
        memblock_sync_pkg::vector_mab_observation_t raw,old;
        memblock_sync_pkg::vector_merge_validity_t merge;
        memblock_sync_pkg::vector_mshr_validity_t mshr;
        publish_vector_ordered_receipt_history(sample_seq);
        for(int unsigned lane=0;lane<2;lane++) begin
            if(vector_element_current[lane].valid && vector_element_current[lane].sample_seq==0)
                vector_element_current[lane].sample_seq=sample_seq;
            memblock_sync_pkg::vector_ordered_element[lane]=vector_element_current[lane];
        end
        if(vector_mab_current.request_seen && vector_mab_current.request_sample==0) begin
            vector_mab_current.request_sample=sample_seq;
            if(vector_mab_current.first_request_sample==0) vector_mab_current.first_request_sample=sample_seq;
        end
        if(vector_mab_current.has_miss && vector_mab_current.miss_sample==0) begin
            vector_mab_current.miss_sample=sample_seq;
            if(vector_mab_current.first_miss_sample==0) vector_mab_current.first_miss_sample=sample_seq;
            if(vector_mab_current.mshr_allocation_sample==0)
                vector_mab_current.mshr_allocation_sample=mshr_owner[vector_mab_current.mshr_id].allocation_sample;
        end
        raw=vector_mab_current;raw.sample_seq=sample_seq;old=memblock_sync_pkg::vector_mab;
        if(old.owner!=raw.owner || old.part_generation!=raw.part_generation)
            memblock_sync_pkg::vector_mab_binding='0;
        merge=memblock_sync_pkg::vector_merge_validity[raw.owner.slot];
        mshr=memblock_sync_pkg::vector_mshr_validity[raw.mshr_id];
        if(raw.owner.raw_version!=observed_version || raw.owner.raw_version!=memblock_sync_pkg::vector_flow_observation_version ||
           !merge.valid || merge.generation!=raw.owner.merge_generation ||
           merge.allocation_sample!=raw.owner.allocation_sample ||
           (raw.has_miss && (!mshr.valid || mshr.generation!=raw.mshr_generation ||
             mshr.allocation_sample!=raw.mshr_allocation_sample))) raw.valid=0;
        memblock_sync_pkg::vector_mab=raw;
        publish_vector_mab_blocked_requests(sample_seq);
    endfunction
    // 抽象职责：冻结真实向量元素/admission/MAB子请求与返回，再交唯一context维护逻辑。
    function void capture_vector_mab_observation();
        vector_mab_sample_t sample;
        vector_mab_owner_sample_t admissions[3];
        vector_ordered_element_sample_t elements[2];
        bit [2:0] admission_canceled;
        bit redirect_unknown;
        memblock_sync_pkg::vector_scalar_mab_tracking=1;
        redirect_unknown=$isunknown(vif.mon_cb.redirect_valid) ||
            (vif.mon_cb.redirect_valid===1'b1 && $isunknown({vif.mon_cb.redirect_flag,
             vif.mon_cb.redirect_value,vif.mon_cb.redirect_level}));
        sample='0;
        sample.owner.valid=vif.mon_cb.mab_req_valid;
        sample.owner.isvec=vif.mon_cb.mab_isvec;
        sample.owner.rob_flag=vif.mon_cb.mab_rob_flag;
        sample.owner.rob_value=vif.mon_cb.mab_rob_value;
        sample.owner.pdest=vif.mon_cb.vmab_pdest;
        sample.owner.hw_uop_idx=vif.mon_cb.vmab_hw_uop;
        sample.owner.slot=vif.mon_cb.vmab_slot;
        sample.owner.elem_idx=vif.mon_cb.vmab_elem;
        sample.owner.elem_inside=vif.mon_cb.vmab_inside;
        sample.owner.vaddr=vif.mon_cb.vmab_original_address;
        sample.owner.fullva=vif.mon_cb.mab_original_vaddr;
        sample.cur_ptr=vif.mon_cb.mab_cur_ptr;
        sample.uncache=vif.mon_cb.mab_uncache;
        sample.exception=vif.mon_cb.mab_exception;
        sample.state=vif.mon_cb.mab_state;
        sample.response_valid=vif.mon_cb.mab_response_valid;
        sample.response_rob_flag=vif.mon_cb.mab_response_rob_flag;
        sample.response_rob_value=vif.mon_cb.mab_response_rob_value;
        sample.response_vaddr=vif.mon_cb.vmab_response_address;
        sample.response_fullva=vif.mon_cb.mab_response_vaddr;
        sample.response_from_mab=vif.mon_cb.vmab_response_from_mab;
        sample.response_wakeup_selected=vif.mon_cb.vmab_response_wakeup_selected;
        sample.response_pdest=vif.mon_cb.vmab_response_pdest;
        sample.response_hw_uop=vif.mon_cb.vmab_response_hw_uop;
        sample.response_nc=vif.mon_cb.mab_response_nc;
        sample.response_mmio=vif.mon_cb.mab_response_mmio;
        sample.response_wakeup=vif.mon_cb.mab_wakeup;
        sample.handled=vif.mon_cb.mab_handled;
        sample.causes=vif.mon_cb.mab_causes;
        sample.exceptions=vif.mon_cb.mab_exceptions;
        sample.trigger=vif.mon_cb.mab_trigger;
        sample.mshr=vif.mon_cb.mab_mshr;
        sample.paddr=vif.mon_cb.mab_paddr;
        sample.request_valid=vif.mon_cb.vmab_request_valid;
        sample.request_ready=vif.mon_cb.vmab_request_ready;
        sample.request_rob_flag=vif.mon_cb.vmab_request_rob_flag;
        sample.request_rob_value=vif.mon_cb.vmab_request_rob_value;
        sample.request_pdest=vif.mon_cb.vmab_request_pdest;
        sample.request_hw_uop=vif.mon_cb.vmab_request_hw_uop;
        sample.request_vaddr=vif.mon_cb.vmab_request_vaddr;
        sample.request_fullva=vif.mon_cb.vmab_request_fullva;
        sample.request_mask=vif.mon_cb.vmab_request_mask;
        for(int unsigned i=0;i<3;i++) begin
            admissions[i].valid=vif.mon_cb.vmab_admit_valid[i];
            admissions[i].ready=vif.mon_cb.vmab_admit_ready[i];
            admissions[i].isvec=vif.mon_cb.vmab_admit_isvec[i];
            admissions[i].rob_flag=vif.mon_cb.vmab_admit_rob_flag[i];
            admissions[i].rob_value=vif.mon_cb.vmab_admit_rob_value[i];
            admissions[i].pdest=vif.mon_cb.vmab_admit_pdest[i];
            admissions[i].hw_uop_idx=vif.mon_cb.vmab_admit_hw_uop_idx[i];
            admissions[i].slot=vif.mon_cb.vmab_admit_slot[i];
            admissions[i].elem_idx=vif.mon_cb.vmab_admit_elem_idx[i];
            admissions[i].elem_inside=vif.mon_cb.vmab_admit_elem_inside[i];
            admissions[i].vaddr=vif.mon_cb.vmab_admit_vaddr[i];
            admissions[i].fullva=vif.mon_cb.vmab_admit_fullva[i];
            // 取消覆盖与其余字段同拍冻结；decoder复用该真实判定，不在anchor后重读控制。
            admission_canceled[i]=locally_canceled(admissions[i].rob_flag,admissions[i].rob_value);
        end
        for(int unsigned i=0;i<2;i++) begin
            elements[i].valid=vif.mon_cb.ordered_element_valid[i];
            elements[i].ready=vif.mon_cb.ordered_element_ready[i];
            elements[i].inst_type=vif.mon_cb.ordered_element_inst_type[i];
            elements[i].rob_flag=vif.mon_cb.ordered_element_rob_flag[i];
            elements[i].rob_value=vif.mon_cb.ordered_element_rob_value[i];
            elements[i].pdest=vif.mon_cb.ordered_element_pdest[i];
            elements[i].hw_uop_idx=vif.mon_cb.ordered_element_hw_uop_idx[i];
            elements[i].slot=vif.mon_cb.ordered_element_slot[i];
            elements[i].elem_idx=vif.mon_cb.ordered_element_elem_idx[i];
            elements[i].elem_inside=vif.mon_cb.ordered_element_elem_inside[i];
            elements[i].vaddr=vif.mon_cb.ordered_element_vaddr[i];
            elements[i].mask=vif.mon_cb.ordered_element_mask[i];
        end
        observe_vector_ordered_element(elements);
        observe_vector_mab(sample,admissions,admission_canceled);
        observe_scalar_mab_lifecycle(sample,admissions,admission_canceled,redirect_unknown);
    endfunction
    // 中文注释：内部A的四态采样，只有真实valid&&ready和当前MSHR同代才能建凭据。
    typedef struct packed {
        logic valid,ready;
        logic [3:0] opcode;
        logic [5:0] source;
        logic [47:0] address;
    } internal_a_sample_t;
    function void decode_internal_a_receipt(input internal_a_sample_t sample,
        output memblock_sync_pkg::vector_external_a_t receipt);
        int unsigned id;
        receipt='0;
        if(sample.valid!==1'b1 || sample.ready!==1'b1 ||
           $isunknown({sample.opcode,sample.source,sample.address}) || sample.opcode!=4'd6) return;
        id=sample.source;
        if(id>=16 || !mshr_owner[id].valid ||
           mshr_owner[id].line_addr[47:6]!=sample.address[47:6]) return;
        receipt.valid=1;receipt.source=4'(id);receipt.line_addr={sample.address[47:6],6'b0};
        receipt.mshr_generation=mshr_owner[id].generation;receipt.raw_version=observed_version;
    endfunction
    // 抽象职责：锚点后的同拍发布；不改变外A/响应token，不依赖D通道是否背压。
    function void publish_internal_a_receipt(input memblock_sync_pkg::vector_external_a_t captured,
        input longint unsigned sample_seq);
        memblock_sync_pkg::vector_external_a_t receipt;
        int unsigned id;
        id=captured.source;
        if(!captured.valid || sample_seq==0 || captured.raw_version!=observed_version ||
           observed_version!=memblock_sync_pkg::vector_flow_observation_version ||
           !mshr_owner[id].valid || captured.mshr_generation!=mshr_owner[id].generation ||
           captured.line_addr!=mshr_owner[id].line_addr || mshr_owner[id].allocation_sample==0 ||
           mshr_owner[id].allocation_sample>sample_seq) return;
        receipt=captured;receipt.accept_sample=sample_seq;
        receipt.mshr_allocation_sample=mshr_owner[id].allocation_sample;
        // 同一代MSHR只能接受一次内部Acquire；重复发布保留首次真实时间，不刷新进展。
        if(memblock_sync_pkg::vector_internal_a[id].valid) return;
        memblock_sync_pkg::vector_internal_a[id]=receipt;
        memblock_sync_pkg::vector_latest_internal_a_sample=sample_seq;
    endfunction
    // 抽象职责：先冻结本拍硬件MSHR提交，再采MISS和A；sample在共同锚点返回后补齐。
    function void capture_external_dependencies(ref memblock_sync_pkg::dispatch_raw_vec_flow_t pending[$],
        output memblock_sync_pkg::vector_external_a_t accepted_a);
        memblock_sync_pkg::dispatch_raw_vec_flow_t raw;
        int unsigned slot,id;
        new_mshr_mask=0;accepted_a='0;
        for(int unsigned i=0;i<16;i++)
            observe_external_mshr(i,vif.mon_cb.mshr_reset,vif.mon_cb.mshr_alloc[i],vif.mon_cb.mshr_cancel[i],
                vif.mon_cb.mshr_occupied[i],vif.mon_cb.mshr_new_addr[i],vif.mon_cb.mshr_addr[i]);
        for(int unsigned i=0;i<16;i++) begin
            if(new_mshr_mask[i])
                mshr_cmd_current[i]=vif.mon_cb.mshr_new_cmd[i];
            else if(!mshr_owner[i].valid || vif.mon_cb.mshr_cancel[i]===1'b1 ||
                    vif.mon_cb.mshr_reset!==1'b0)
                mshr_cmd_current[i]='0;
        end
        for(int unsigned lane=0;lane<3;lane++) begin
            load_feedback_sample_t sample;
            sample='0;sample.external_miss=1;
            sample.valid=vif.mon_cb.miss_valid[lane];sample.isvec=vif.mon_cb.miss_isvec[lane];
            sample.handled=vif.mon_cb.miss_handled[lane];sample.cause=vif.mon_cb.miss_cause[lane];
            sample.from_mab=vif.mon_cb.miss_from_mab[lane];sample.slot=vif.mon_cb.miss_slot[lane];
            sample.mshr=vif.mon_cb.miss_mshr[lane];sample.rob_flag=vif.mon_cb.miss_rob_flag[lane];
            sample.rob_value=vif.mon_cb.miss_rob_value[lane];sample.vaddr=vif.mon_cb.miss_vaddr[lane];
            sample.paddr=vif.mon_cb.miss_paddr[lane];sample.elem_idx=vif.mon_cb.miss_elem[lane];
            sample.elem_inside=vif.mon_cb.miss_inside[lane];sample.mask=vif.mon_cb.miss_mask[lane];
            sample.reg_offset=vif.mon_cb.miss_offset[lane];sample.aligned_type=vif.mon_cb.miss_aligned[lane];
            decode_load_feedback(sample,pending);
        end
        id=vif.mon_cb.a_source;
        if(vif.mon_cb.a_valid===1'b1 && vif.mon_cb.a_ready===1'b1 &&
           vif.mon_cb.a_opcode===3'd6 && id<16 && mshr_owner[id].valid &&
           mshr_owner[id].line_addr[47:6]==vif.mon_cb.a_address[47:6]) begin
            accepted_a.valid=1;accepted_a.source=4'(id);
            accepted_a.line_addr={vif.mon_cb.a_address[47:6],6'b0};
            accepted_a.mshr_generation=mshr_owner[id].generation;
            accepted_a.raw_version=observed_version;
        end
    endfunction
    // 抽象职责：冻结当前MAB低段的真实handled MISS；原RM eligibility位不作为MISS条件。
    typedef struct packed {
    logic mab_req_valid,mab_isvec,mab_rob_flag,mab_cur_ptr,mab_uncache,mab_exception;
    logic [7:0] mab_rob_value;
    logic [2:0] mab_state;
    logic [63:0] mab_original_vaddr,mab_response_vaddr;
    logic mab_response_valid,mab_response_rob_flag,mab_response_nc,mab_response_mmio,mab_wakeup;
    logic [7:0] mab_response_rob_value;
    logic [10:0] mab_causes;
    logic [23:0] mab_exceptions;
    logic [3:0] mab_trigger;
    logic mab_handled;
    logic [3:0] mab_mshr;
    logic [47:0] mab_paddr;
    } scalar_mab_sample_t;
    // 抽象职责：对同一冻结输入执行正式资格解码；logic保留X/Z，不写RTL或标量状态。
    function void decode_scalar_mab_observation(input scalar_mab_sample_t sample,
        input bit canceled,output memblock_sync_pkg::vector_scalar_mab_observation_t raw);
        int unsigned id;
        raw='0;
        if(sample.mab_req_valid!==1'b1 || $isunknown({sample.mab_isvec,
           sample.mab_rob_flag,sample.mab_rob_value,sample.mab_cur_ptr,
           sample.mab_state,sample.mab_original_vaddr,sample.mab_uncache,
           sample.mab_exception})) return;
        raw.valid=1;raw.rob_flag=sample.mab_rob_flag;raw.rob_value=sample.mab_rob_value;
        raw.isvec=sample.mab_isvec;raw.cur_ptr=sample.mab_cur_ptr;
        raw.state=sample.mab_state;raw.original_vaddr=sample.mab_original_vaddr;
        raw.uncache=sample.mab_uncache;raw.exception=sample.mab_exception;
        if(raw.isvec || raw.cur_ptr || raw.state!=3 || raw.uncache || raw.exception ||
           canceled || sample.mab_response_valid!==1'b1 ||
           sample.mab_handled!==1'b1 || sample.mab_wakeup!==1'b0 ||
           sample.mab_response_nc!==1'b0 || sample.mab_response_mmio!==1'b0 ||
           sample.mab_causes!==11'h10 || sample.mab_exceptions!==24'b0 ||
           // 标量MAB真实返回None编码为15；0是BreakpointExp，不适用向量Merge零占位。
           sample.mab_trigger!==4'hf ||
           $isunknown({sample.mab_response_rob_flag,sample.mab_response_rob_value,
                       sample.mab_response_vaddr,sample.mab_mshr,sample.mab_paddr})) return;
        id=sample.mab_mshr;
        if(sample.mab_response_rob_flag!=raw.rob_flag ||
           sample.mab_response_rob_value!=raw.rob_value || !mshr_owner[id].valid ||
           mshr_owner[id].line_addr[47:6]!=sample.mab_paddr[47:6]) return;
        raw.has_miss=1;raw.miss_vaddr=sample.mab_response_vaddr;raw.paddr=sample.mab_paddr;
        raw.mshr_id=4'(id);raw.mshr_generation=mshr_owner[id].generation;
        raw.mshr_allocation_sample=mshr_owner[id].allocation_sample;
    endfunction
    function void capture_scalar_mab_observation(output memblock_sync_pkg::vector_scalar_mab_observation_t raw);
        scalar_mab_sample_t sample;
        sample.mab_req_valid=vif.mon_cb.mab_req_valid;
        sample.mab_isvec=vif.mon_cb.mab_isvec;
        sample.mab_rob_flag=vif.mon_cb.mab_rob_flag;
        sample.mab_cur_ptr=vif.mon_cb.mab_cur_ptr;
        sample.mab_uncache=vif.mon_cb.mab_uncache;
        sample.mab_exception=vif.mon_cb.mab_exception;
        sample.mab_rob_value=vif.mon_cb.mab_rob_value;
        sample.mab_state=vif.mon_cb.mab_state;
        sample.mab_original_vaddr=vif.mon_cb.mab_original_vaddr;
        sample.mab_response_vaddr=vif.mon_cb.mab_response_vaddr;
        sample.mab_response_valid=vif.mon_cb.mab_response_valid;
        sample.mab_response_rob_flag=vif.mon_cb.mab_response_rob_flag;
        sample.mab_response_nc=vif.mon_cb.mab_response_nc;
        sample.mab_response_mmio=vif.mon_cb.mab_response_mmio;
        sample.mab_wakeup=vif.mon_cb.mab_wakeup;
        sample.mab_response_rob_value=vif.mon_cb.mab_response_rob_value;
        sample.mab_causes=vif.mon_cb.mab_causes;
        sample.mab_exceptions=vif.mon_cb.mab_exceptions;
        sample.mab_trigger=vif.mon_cb.mab_trigger;
        sample.mab_handled=vif.mon_cb.mab_handled;
        sample.mab_mshr=vif.mon_cb.mab_mshr;
        sample.mab_paddr=vif.mon_cb.mab_paddr;
        decode_scalar_mab_observation(sample,locally_canceled(sample.mab_rob_flag,sample.mab_rob_value),raw);
    endfunction
    function void publish_scalar_mab_observation(
        input memblock_sync_pkg::vector_scalar_mab_observation_t captured,
        input longint unsigned sample_seq);
        memblock_sync_pkg::vector_scalar_mab_observation_t raw;
        raw=captured;raw.sample_seq=sample_seq;raw.raw_version=observed_version;
        raw.reset_epoch=memblock_sync_pkg::get_l2tlb_current_reset_epoch();
        if(raw.has_miss && raw.mshr_allocation_sample==0)
            raw.mshr_allocation_sample=mshr_owner[raw.mshr_id].allocation_sample;
        memblock_sync_pkg::vector_scalar_mab=raw;
    endfunction
    // 抽象职责：只从真实标量handled MISS封存软件owner和同代MSHR，不预测地址。
    function void decode_scalar_cache_miss(input scalar_cache_miss_sample_t sample,
        input bit canceled,output memblock_sync_pkg::vector_scalar_replay_observation_t trace);
        memblock_sync_pkg::vector_scalar_cache_owner_t owner;
        int unsigned id;
        trace='0;
        if($isunknown(sample) || sample.valid!==1'b1 || sample.isvec!==1'b0 ||
           sample.handled!==1'b1 || sample.causes!==11'h10 || sample.exceptions!==24'b0 ||
           sample.trigger!==4'hf || sample.nc!==1'b0 || sample.mmio!==1'b0 ||
           canceled || sample.lq_value>=`MEMBLOCK_DUT_LQ_SIZE || cfg.scalar_owner_reader==null) return;
        id=sample.mshr;
        if(!mshr_owner[id].valid || mshr_owner[id].line_addr[47:6]!=sample.paddr[47:6] ||
           !cfg.scalar_owner_reader.read_owner(sample.rob_flag,sample.rob_value,
               sample.lq_flag,sample.lq_value,memblock_sync_pkg::dispatch_flush_epoch,owner)) return;
        trace.valid=1;trace.rob_flag=sample.rob_flag;trace.rob_value=sample.rob_value;
        trace.lq_flag=sample.lq_flag;trace.lq_value=sample.lq_value;
        trace.mshr_id=sample.mshr;trace.paddr=sample.paddr;trace.owner=owner;
        trace.sample_flush_epoch=memblock_sync_pkg::dispatch_flush_epoch;
        trace.mshr_generation=mshr_owner[id].generation;
        trace.mshr_allocation_sample=mshr_owner[id].allocation_sample;
    endfunction
    // 抽象职责：与原观察线程同边沿冻结3路MISS/72Replay，停采时本函数不会运行。
    function void capture_scalar_replay_observation(
        output memblock_sync_pkg::vector_scalar_replay_observation_t misses[3],
        output scalar_replay_sample_t replay_samples[72]);
        scalar_cache_miss_sample_t sample;
        bit redirect_unknown;
        redirect_unknown=$isunknown(vif.mon_cb.redirect_valid) ||
            (vif.mon_cb.redirect_valid===1'b1 && $isunknown({vif.mon_cb.redirect_flag,
             vif.mon_cb.redirect_value,vif.mon_cb.redirect_level}));
        foreach(scalar_replay_trace[i])
            if(scalar_replay_trace[i].valid && (redirect_unknown ||
               locally_canceled(scalar_replay_trace[i].rob_flag,scalar_replay_trace[i].rob_value))) begin
                scalar_replay_trace[i]='0;scalar_replay_locked[i]=0;
            end
        for(int unsigned lane=0;lane<3;lane++) begin
            sample='0;sample.valid=vif.mon_cb.miss_valid[lane];sample.isvec=vif.mon_cb.miss_isvec[lane];
            sample.handled=vif.mon_cb.miss_handled[lane];sample.rob_flag=vif.mon_cb.miss_rob_flag[lane];
            sample.rob_value=vif.mon_cb.miss_rob_value[lane];sample.lq_flag=vif.mon_cb.scalar_miss_lq_flag[lane];
            sample.lq_value=vif.mon_cb.scalar_miss_lq_value[lane];sample.mshr=vif.mon_cb.miss_mshr[lane];
            sample.paddr=vif.mon_cb.miss_paddr[lane];sample.nc=vif.mon_cb.scalar_miss_nc[lane];
            sample.mmio=vif.mon_cb.scalar_miss_mmio[lane];sample.causes=vif.mon_cb.scalar_miss_causes[lane];
            sample.exceptions=vif.mon_cb.scalar_miss_exceptions[lane];sample.trigger=vif.mon_cb.scalar_miss_trigger[lane];
            decode_scalar_cache_miss(sample,redirect_unknown || locally_canceled(sample.rob_flag,sample.rob_value),misses[lane]);
        end
        for(int unsigned slot=0;slot<72;slot++) begin
            replay_samples[slot].allocated=vif.mon_cb.scalar_replay_allocated[slot];
            replay_samples[slot].scheduled=vif.mon_cb.scalar_replay_scheduled[slot];
            replay_samples[slot].blocking=vif.mon_cb.scalar_replay_blocking[slot];
            replay_samples[slot].rob_flag=vif.mon_cb.scalar_replay_rob_flag[slot];
            replay_samples[slot].rob_value=vif.mon_cb.scalar_replay_rob_value[slot];
            replay_samples[slot].lq_flag=vif.mon_cb.scalar_replay_lq_flag[slot];
            replay_samples[slot].lq_value=vif.mon_cb.scalar_replay_lq_value[slot];
            replay_samples[slot].isvec=vif.mon_cb.scalar_replay_isvec[slot];
            replay_samples[slot].mshr=vif.mon_cb.scalar_replay_mshr[slot];
            replay_samples[slot].causes=vif.mon_cb.scalar_replay_causes[slot];
            replay_samples[slot].canceled=redirect_unknown ||
                locally_canceled(replay_samples[slot].rob_flag,replay_samples[slot].rob_value);
        end
    endfunction
    // 抽象职责：从固定 s2/Replay 窗口确认物理队首的本拍容量拒绝。
    function memblock_sync_pkg::vector_scalar_capacity_reject_t decode_scalar_capacity_reject(
        input memblock_sync_pkg::vector_capacity_pipe_sample_t pipes[3],
        input memblock_sync_pkg::vector_scalar_capacity_s2_t details[3],
        input scalar_replay_sample_t replays[72],
        input logic head_flag,input logic [6:0] head_value,
        input bit redirect_clear);
        memblock_sync_pkg::vector_scalar_capacity_reject_t reject;
        memblock_sync_pkg::vector_capacity_pipe_sample_t s2;
        memblock_sync_pkg::vector_scalar_capacity_s2_t detail;
        scalar_replay_sample_t entry;
        logic possible_owner;
        int unsigned owner_count;
        reject='0;
        if(!redirect_clear || !capacity_full_current || cfg.scalar_owner_reader==null ||
           $isunknown({head_flag,head_value}) || head_value>=`MEMBLOCK_DUT_LQ_SIZE) return '0;
        for(int unsigned i=0;i<3;i++) begin
            s2=pipes[i];detail=details[i];
            possible_owner=s2.valid && !s2.isvec &&
                detail.lq_flag==head_flag && detail.lq_value==head_value;
            if(possible_owner===1'b0) continue;
            if(possible_owner!==1'b1 || reject.valid) return '0;
            if($isunknown({s2.rob_flag,s2.rob_value,s2.paddr,detail.slot}) ||
               detail.slot>=72 ||
               {s2.fire,detail.is_replay,s2.cache_valid,s2.real_miss,s2.no_mshr}!==5'b11111 ||
               {s2.from_mab,s2.tlb_miss,s2.ready,s2.cancel,s2.kill,s2.btot,s2.wbq,
                s2.tag_errors,detail.uncached,detail.exception,detail.misalign,detail.prefetch}!==15'b0 ||
               detail.trigger_action!==4'hf) return '0;
            reject.valid=1;
            reject.rob_flag=s2.rob_flag;reject.rob_value=s2.rob_value;
            reject.lq_flag=head_flag;reject.lq_value=head_value;
            reject.replay_slot=detail.slot;reject.paddr=s2.paddr;
        end
        if(!reject.valid) return '0;
        owner_count=0;
        for(int unsigned i=0;i<72;i++) begin
            entry=replays[i];
            possible_owner=entry.allocated && !entry.isvec &&
                ((entry.lq_flag==head_flag && entry.lq_value==head_value) ||
                 (entry.rob_flag==reject.rob_flag && entry.rob_value==reject.rob_value));
            if(possible_owner===1'b0) continue;
            if(possible_owner!==1'b1 || i!=reject.replay_slot ||
               {entry.scheduled,entry.blocking,entry.canceled}!==3'b100 ||
               entry.causes!==11'h008 ||
               {entry.rob_flag,entry.rob_value,entry.lq_flag,entry.lq_value}!==
               {reject.rob_flag,reject.rob_value,reject.lq_flag,reject.lq_value}) return '0;
            owner_count++;
        end
        if(owner_count!=1 || !cfg.scalar_owner_reader.read_owner(reject.rob_flag,reject.rob_value,
            head_flag,head_value,memblock_sync_pkg::dispatch_flush_epoch,reject.owner)) return '0;
        reject.flush_epoch=memblock_sync_pkg::dispatch_flush_epoch;
        reject.reset_epoch=memblock_sync_pkg::get_l2tlb_current_reset_epoch();
        reject.raw_version=observed_version;
        return reject;
    endfunction
    function void publish_scalar_capacity_reject(
        input memblock_sync_pkg::vector_scalar_capacity_reject_t captured,
        input longint unsigned sample_seq);
        memblock_sync_pkg::vector_scalar_capacity_reject_t reject;
        reject=captured;
        if(reject.valid && reject.raw_version==observed_version &&
           reject.flush_epoch==memblock_sync_pkg::dispatch_flush_epoch &&
           reject.reset_epoch==memblock_sync_pkg::get_l2tlb_current_reset_epoch())
            reject.sample_seq=sample_seq;
        else reject='0;
        memblock_sync_pkg::vector_scalar_capacity_reject=reject;
    endfunction
    // 抽象职责：发布本拍连续匹配的Replay摘要；一拍注册间隔只保留trace、不授资格。
    function void publish_scalar_replay_observation(input longint unsigned sample_seq,
        input memblock_sync_pkg::vector_scalar_replay_observation_t misses[3],
        input scalar_replay_sample_t replay_samples[72],
        input logic head_flag,input logic [6:0] head_value);
        int unsigned counts[`MEMBLOCK_DUT_LQ_SIZE],slots[`MEMBLOCK_DUT_LQ_SIZE],idx;
        bit new_miss_seen[`MEMBLOCK_DUT_LQ_SIZE],conflict[`MEMBLOCK_DUT_LQ_SIZE],all_known;
        memblock_sync_pkg::vector_scalar_replay_observation_t trace,published;
        memblock_sync_pkg::vector_mshr_validity_t mshr;
        scalar_replay_sample_t entry;
        all_known=1;
        foreach(counts[i]) begin counts[i]=0;slots[i]=0;new_miss_seen[i]=0;conflict[i]=0;end
        foreach(misses[lane]) if(misses[lane].valid) begin
            idx=misses[lane].lq_value;
            if(idx>=`MEMBLOCK_DUT_LQ_SIZE) continue;
            if(new_miss_seen[idx]) begin conflict[idx]=1;scalar_replay_trace[idx]='0;scalar_replay_locked[idx]=0;continue;end
            new_miss_seen[idx]=1;trace=misses[lane];
            trace.incarnation=++scalar_replay_incarnation;trace.miss_sample=sample_seq;
            trace.raw_version=observed_version;trace.reset_epoch=memblock_sync_pkg::get_l2tlb_current_reset_epoch();
            if(trace.mshr_allocation_sample==0)
                trace.mshr_allocation_sample=mshr_owner[trace.mshr_id].allocation_sample;
            scalar_replay_trace[idx]=trace;scalar_replay_locked[idx]=0;
        end
        // 固定物理窗口只扫描一次，不能对每个UID或每个trace再扫整队列。
        for(int unsigned slot=0;slot<72;slot++) begin
            entry=replay_samples[slot];
            if(entry.allocated===1'b0) continue;
            if($isunknown(entry)) begin all_known=0;continue;end
            if(entry.allocated!==1'b1 || entry.lq_value>=`MEMBLOCK_DUT_LQ_SIZE) continue;
            idx=entry.lq_value;trace=scalar_replay_trace[idx];
            if(!trace.valid || entry.canceled || entry.isvec || entry.scheduled || !entry.blocking ||
               entry.causes!=11'h10 || entry.mshr>=16 || entry.mshr!=trace.mshr_id ||
               entry.rob_flag!=trace.rob_flag || entry.rob_value!=trace.rob_value || entry.lq_flag!=trace.lq_flag) continue;
            counts[idx]++;slots[idx]=slot;
        end
        foreach(scalar_replay_trace[i]) begin
            trace=scalar_replay_trace[i];published='0;
            if(trace.valid) begin
                mshr=mshr_owner[trace.mshr_id];
                if(conflict[i] || trace.raw_version!=observed_version ||
                   trace.reset_epoch!=memblock_sync_pkg::get_l2tlb_current_reset_epoch() ||
                   !mshr.valid || mshr.generation!=trace.mshr_generation ||
                   mshr.allocation_sample!=trace.mshr_allocation_sample ||
                   mshr.line_addr[47:6]!=trace.paddr[47:6]) trace='0;
                else if(scalar_replay_locked[i]) begin
                    entry=replay_samples[trace.replay_slot];
                    if($isunknown(entry) || counts[i]!=1 || slots[i]!=trace.replay_slot) trace='0;
                end else if(sample_seq>trace.miss_sample+1 || counts[i]>1) trace='0;
                else if(counts[i]==1 && all_known) begin
                    trace.replay_slot=7'(slots[i]);scalar_replay_locked[i]=1;
                end
                // 首次响应身份不能等Replay注册或成为最老才封存；许可与身份有效性分开。
                if(trace.valid) begin
                    published=trace;published.sample_seq=sample_seq;
                    published.replay_matched=scalar_replay_locked[i] && all_known && counts[i]==1;
                end
            end
            scalar_replay_trace[i]=trace;
            if(!trace.valid) scalar_replay_locked[i]=0;
            memblock_sync_pkg::vector_scalar_replay[i]=published;
        end
        memblock_sync_pkg::vector_scalar_lq_head_valid=!$isunknown({head_flag,head_value}) && head_value<`MEMBLOCK_DUT_LQ_SIZE;
        memblock_sync_pkg::vector_scalar_lq_head_flag=head_flag;
        memblock_sync_pkg::vector_scalar_lq_head_value=head_value;
        memblock_sync_pkg::vector_scalar_replay_sample=sample_seq;
    endfunction
    // 唯一 C_FF replay 与 SQ 身份，供出队证明和外部等待共用。
    function memblock_sync_pkg::vector_forward_store_wait_t decode_forward_sq_owner(
        input forward_store_raw_sample_t raw,
        input scalar_replay_sample_t replay_samples[72],
        input scalar_replay_block_sq_sample_t block_sqs[72]);
        memblock_sync_pkg::vector_forward_store_wait_t decoded;
        scalar_replay_sample_t e;
        scalar_replay_block_sq_sample_t bsq;
        int unsigned match_count,match_slot,block_idx,deq_idx;
        logic candidate;
        decoded='0;
        if($isunknown(raw.head_flag) || $isunknown(raw.head_value) ||
           raw.head_value>=`MEMBLOCK_DUT_LQ_SIZE) return decoded;
        match_count=0;match_slot=0;
        for(int unsigned slot=0;slot<72;slot++) begin
            e=replay_samples[slot];
            // 只有明确不匹配的槽可排除，潜在第二命中使本拍身份失效。
            candidate=e.allocated && e.isvec && !e.scheduled &&
                      e.blocking && e.causes==11'h004 && !e.canceled &&
                      e.lq_flag==raw.head_flag && e.lq_value==raw.head_value;
            if($isunknown(candidate)) return decoded;
            if(candidate) begin
                if($isunknown(e) || $isunknown(block_sqs[slot])) return decoded;
                match_count++;match_slot=slot;
            end
        end
        if(match_count!=1) return decoded;
        e=replay_samples[match_slot];bsq=block_sqs[match_slot];
        if($isunknown(bsq.flag) || $isunknown(bsq.value) ||
           bsq.value>=`MEMBLOCK_DUT_SQ_SIZE ||
           $isunknown({raw.sq_deq_flag,raw.sq_deq_value,raw.sq_enq_flag,raw.sq_enq_value,
                       raw.sq_data_ready_flag,raw.sq_data_ready_value}) ||
           raw.sq_deq_value>=`MEMBLOCK_DUT_SQ_SIZE ||
           raw.sq_enq_value>=`MEMBLOCK_DUT_SQ_SIZE ||
           raw.sq_data_ready_value>=`MEMBLOCK_DUT_SQ_SIZE) return decoded;
        block_idx=bsq.value;deq_idx=raw.sq_deq_value;
        if($isunknown({raw.sq_allocated[block_idx],raw.sq_committed[block_idx],
                       raw.sq_addrvalid[block_idx],raw.sq_datavalid[block_idx],
                       raw.sq_completed[block_idx],raw.sq_unaligned[block_idx],
                       raw.sq_isvec[block_idx],raw.sq_vec_mb_commit[block_idx],
                       raw.sq_mmio[block_idx],raw.sq_nc[block_idx],raw.sq_cross16[block_idx],
                       raw.sq_has_exception[block_idx],raw.sq_wait_store_s2[block_idx],
                       raw.sq_st_data_ready_vec[block_idx],raw.sq_st_data_ready_vec_reg[block_idx],
                       raw.sq_uop_rob_flag[block_idx],raw.sq_uop_rob_value[block_idx],
                       raw.sq_allocated[deq_idx],raw.sq_committed[deq_idx],
                       raw.sq_addrvalid[deq_idx],raw.sq_datavalid[deq_idx],
                       raw.sq_completed[deq_idx],raw.sq_unaligned[deq_idx],
                       raw.sq_isvec[deq_idx],raw.sq_vec_mb_commit[deq_idx],
                       raw.sq_mmio[deq_idx],raw.sq_nc[deq_idx],raw.sq_cross16[deq_idx],
                       raw.sq_has_exception[deq_idx],raw.sq_wait_store_s2[deq_idx],
                       raw.sq_st_data_ready_vec[deq_idx],raw.sq_st_data_ready_vec_reg[deq_idx]}))
            return decoded;
        decoded.valid=1'b1;
        decoded.lq_flag=raw.head_flag;decoded.lq_value=raw.head_value;
        decoded.rob_flag=e.rob_flag;decoded.rob_value=e.rob_value;
        decoded.replay_slot=7'(match_slot);
        decoded.block_sq_flag=bsq.flag;decoded.block_sq_value=7'(bsq.value);
        decoded.block_rob_flag=raw.sq_uop_rob_flag[block_idx];
        decoded.block_rob_value=raw.sq_uop_rob_value[block_idx];
        decoded.block_allocated=raw.sq_allocated[block_idx];
        decoded.block_committed=raw.sq_committed[block_idx];
        decoded.block_addrvalid=raw.sq_addrvalid[block_idx];
        decoded.block_datavalid=raw.sq_datavalid[block_idx];
        decoded.block_completed=raw.sq_completed[block_idx];
        decoded.block_unaligned=raw.sq_unaligned[block_idx];
        decoded.block_isvec=raw.sq_isvec[block_idx];
        decoded.block_vec_mb_commit=raw.sq_vec_mb_commit[block_idx];
        decoded.block_mmio=raw.sq_mmio[block_idx];
        decoded.block_nc=raw.sq_nc[block_idx];
        decoded.block_cross16=raw.sq_cross16[block_idx];
        decoded.block_has_exception=raw.sq_has_exception[block_idx];
        decoded.block_wait_store_s2=raw.sq_wait_store_s2[block_idx];
        decoded.block_st_data_ready=raw.sq_st_data_ready_vec[block_idx];
        decoded.block_st_data_ready_reg=raw.sq_st_data_ready_vec_reg[block_idx];
        decoded.sq_deq_flag=raw.sq_deq_flag;decoded.sq_deq_value=7'(raw.sq_deq_value);
        decoded.sq_enq_flag=raw.sq_enq_flag;decoded.sq_enq_value=7'(raw.sq_enq_value);
        decoded.sq_data_ready_flag=raw.sq_data_ready_flag;
        decoded.sq_data_ready_value=7'(raw.sq_data_ready_value);
        decoded.deq_allocated=raw.sq_allocated[deq_idx];
        decoded.deq_committed=raw.sq_committed[deq_idx];
        decoded.deq_addrvalid=raw.sq_addrvalid[deq_idx];
        decoded.deq_datavalid=raw.sq_datavalid[deq_idx];
        decoded.deq_completed=raw.sq_completed[deq_idx];
        decoded.deq_unaligned=raw.sq_unaligned[deq_idx];
        decoded.deq_isvec=raw.sq_isvec[deq_idx];
        decoded.deq_vec_mb_commit=raw.sq_vec_mb_commit[deq_idx];
        decoded.deq_mmio=raw.sq_mmio[deq_idx];
        decoded.deq_nc=raw.sq_nc[deq_idx];
        decoded.deq_cross16=raw.sq_cross16[deq_idx];
        decoded.deq_has_exception=raw.sq_has_exception[deq_idx];
        decoded.deq_wait_store_s2=raw.sq_wait_store_s2[deq_idx];
        decoded.deq_st_data_ready=raw.sq_st_data_ready_vec[deq_idx];
        decoded.deq_st_data_ready_reg=raw.sq_st_data_ready_vec_reg[deq_idx];
        return decoded;
    endfunction

    // 已提交的非对齐标量阻塞项等待在先 SQ 项释放。跨界属性随身份一起采样。
    function memblock_sync_pkg::vector_forward_sq_t decode_forward_sq_progress(
        input memblock_sync_pkg::vector_forward_store_wait_t owner,input logic [1:0] count);
        memblock_sync_pkg::vector_forward_sq_t sq;
        sq='0;
        if(!owner.valid || $isunknown(count) || count>2 ||
           !owner.block_allocated || !owner.block_committed || !owner.block_addrvalid ||
           !owner.block_datavalid || owner.block_completed || !owner.block_unaligned ||
           owner.block_isvec || owner.block_mmio || owner.block_nc ||
           owner.block_has_exception || owner.block_wait_store_s2 ||
           owner.block_st_data_ready || owner.block_st_data_ready_reg ||
           owner.sq_data_ready_flag!=owner.block_sq_flag ||
           owner.sq_data_ready_value!=owner.block_sq_value) return sq;
        sq.valid=1;
        sq.lq_flag=owner.lq_flag;sq.lq_value=owner.lq_value;
        sq.rob_flag=owner.rob_flag;sq.rob_value=owner.rob_value;
        sq.replay_slot=owner.replay_slot;
        sq.block_rob_flag=owner.block_rob_flag;sq.block_rob_value=owner.block_rob_value;
        sq.block_cross16=owner.block_cross16;
        sq.block_sq_flag=owner.block_sq_flag;sq.block_sq_value=owner.block_sq_value;
        sq.deq_flag=owner.sq_deq_flag;sq.deq_value=owner.sq_deq_value;
        sq.enq_flag=owner.sq_enq_flag;sq.enq_value=owner.sq_enq_value;
        sq.deq_count=count;
        return sq;
    endfunction

    // 仅在完整 SBuffer 和 MSHR 同拍证明成立时发布原外部等待信息。
    function memblock_sync_pkg::vector_forward_store_wait_t decode_forward_buffer(
        input forward_store_raw_sample_t raw,input memblock_sync_pkg::vector_forward_store_wait_t owner);
        memblock_sync_pkg::vector_forward_store_wait_t decoded;
        decoded='0;
        if(!owner.valid || $isunknown(raw.sb_full)) return decoded;
        if($isunknown({raw.sb_valid,raw.sb_inflight,raw.sb_sameblock})) return decoded;
        for(int unsigned s=0;s<16;s++) begin
            if(raw.sb_valid[s]!==1'b1) return decoded;
            if(raw.sb_inflight[s]!==1'b1 && raw.sb_sameblock[s]!==1'b1) return decoded;
            if(raw.sb_inflight[s]===1'b1 && raw.sb_sameblock[s]===1'b1) return decoded;
            if($isunknown(raw.sb_ptag[s])) return decoded;
        end
        if($isunknown({raw.mshr_occupied,raw.mshr_valid,raw.mshr_line_addr,
                       raw.mshr_generation,raw.mshr_allocation_sample})) return decoded;
        for(int unsigned m=0;m<16;m++) begin
            if(raw.mshr_valid[m]!==raw.mshr_occupied[m]) return decoded;
            if(raw.mshr_valid[m]===1'b1 &&
               $isunknown({raw.mshr_grantfirst[m],raw.mshr_cmd[m]})) return decoded;
        end
        decoded=owner;
        decoded.sb_full=(raw.sb_full===1'b1);
        decoded.sb_all_blocked=1'b1;
        decoded.sb_valid_mask=raw.sb_valid;
        decoded.sb_inflight_mask=raw.sb_inflight;
        decoded.sb_sameblock_mask=raw.sb_sameblock;
        decoded.sb_ptag=raw.sb_ptag;
        decoded.mshr_valid_mask=raw.mshr_valid;
        for(int unsigned m=0;m<16;m++) begin
            decoded.mshr_waiting_grant_mask[m]=
                raw.mshr_valid[m]===1'b1 && raw.mshr_grantfirst[m]===1'b0;
            decoded.mshr_store_mask[m]=
                raw.mshr_valid[m]===1'b1 && raw.mshr_cmd[m]===5'h01;
        end
        decoded.mshr_line_addr=raw.mshr_line_addr;
        decoded.mshr_generation=raw.mshr_generation;
        decoded.mshr_allocation_sample=raw.mshr_allocation_sample;
        decoded.sb_all_mshr_matched=memblock_sync_pkg::sb_entries_match_mshrs(
            decoded.sb_valid_mask,decoded.sb_inflight_mask,decoded.sb_sameblock_mask,
            decoded.sb_ptag,decoded.mshr_valid_mask,decoded.mshr_store_mask,
            decoded.mshr_waiting_grant_mask,decoded.mshr_line_addr,
            decoded.inflight_mshr_mask);
        if(!decoded.sb_all_mshr_matched) decoded.inflight_mshr_mask='0;
        return decoded;
    endfunction
    function memblock_sync_pkg::vector_forward_store_wait_t decode_forward_store_wait(
        input forward_store_raw_sample_t raw,
        input scalar_replay_sample_t replay_samples[72],
        input scalar_replay_block_sq_sample_t block_sqs[72]);
        return decode_forward_buffer(raw,decode_forward_sq_owner(raw,replay_samples,block_sqs));
    endfunction
    // SBuffer 满时检查外部等待，任一非对齐项存在时检查 SQ 前驱推进。
    function bit forward_store_capture_needed(input logic sb_full,input logic [55:0] sq_unaligned);
        return sb_full===1'b1 || (|sq_unaligned)===1'b1;
    endfunction

    // 抽象职责：在冻结拍读取实时 clocking 输入，构造 forward-store 快照；只读。
    function void capture_forward_store_wait(
        output memblock_sync_pkg::vector_forward_store_wait_t captured,
        output memblock_sync_pkg::vector_forward_sq_t sq,
        input scalar_replay_sample_t replay_samples[72]);
        forward_store_raw_sample_t raw;
        scalar_replay_block_sq_sample_t block_sqs[72];
        memblock_sync_pkg::vector_forward_store_wait_t owner;
        captured='0;sq='0;
        if($isunknown({vif.mon_cb.scalar_lq_head_flag,vif.mon_cb.scalar_lq_head_value}) ||
           vif.mon_cb.scalar_lq_head_value>=`MEMBLOCK_DUT_LQ_SIZE) return;
        if(!forward_store_capture_needed(vif.mon_cb.sb_full,vif.mon_cb.sq_unaligned)) return;
        raw='0;
        raw.head_flag=vif.mon_cb.scalar_lq_head_flag;
        raw.head_value=vif.mon_cb.scalar_lq_head_value;
        raw.sb_full=vif.mon_cb.sb_full;
        raw.sq_allocated=vif.mon_cb.sq_allocated;
        raw.sq_committed=vif.mon_cb.sq_committed;
        raw.sq_addrvalid=vif.mon_cb.sq_addrvalid;
        raw.sq_datavalid=vif.mon_cb.sq_datavalid;
        raw.sq_completed=vif.mon_cb.sq_completed;
        raw.sq_unaligned=vif.mon_cb.sq_unaligned;
        raw.sq_isvec=vif.mon_cb.sq_isvec;
        raw.sq_vec_mb_commit=vif.mon_cb.sq_vec_mb_commit;
        raw.sq_mmio=vif.mon_cb.sq_mmio;
        raw.sq_nc=vif.mon_cb.sq_nc;
        raw.sq_cross16=vif.mon_cb.sq_cross16;
        raw.sq_has_exception=vif.mon_cb.sq_has_exception;
        raw.sq_wait_store_s2=vif.mon_cb.sq_wait_store_s2;
        raw.sq_st_data_ready_vec=vif.mon_cb.sq_st_data_ready_vec;
        raw.sq_st_data_ready_vec_reg=vif.mon_cb.sq_st_data_ready_vec_reg;
        raw.sq_uop_rob_flag=vif.mon_cb.sq_uop_rob_flag;
        raw.sq_uop_rob_value=vif.mon_cb.sq_uop_rob_value;
        raw.sq_deq_flag=vif.mon_cb.sq_deq_flag;
        raw.sq_deq_value=vif.mon_cb.sq_deq_value;
        raw.sq_deq_count=vif.mon_cb.sq_deq_count;
        raw.sq_enq_flag=vif.mon_cb.sq_enq_flag;
        raw.sq_enq_value=vif.mon_cb.sq_enq_value;
        raw.sq_data_ready_flag=vif.mon_cb.sq_data_ready_flag;
        raw.sq_data_ready_value=vif.mon_cb.sq_data_ready_value;
        for(int unsigned slot=0;slot<72;slot++) begin
            block_sqs[slot].flag=vif.mon_cb.scalar_replay_block_sq_flag[slot];
            block_sqs[slot].value=vif.mon_cb.scalar_replay_block_sq_value[slot];
        end
        owner=decode_forward_sq_owner(raw,replay_samples,block_sqs);
        if(!owner.valid) return;
        sq=decode_forward_sq_progress(owner,raw.sq_deq_count);
        if(raw.sb_full!==1'b1 || $isunknown(vif.mon_cb.mshr_occupied) ||
           vif.mon_cb.mshr_occupied==16'h0000) return;
        raw.sb_valid=vif.mon_cb.sb_valid;
        raw.sb_inflight=vif.mon_cb.sb_inflight;
        raw.sb_sameblock=vif.mon_cb.sb_sameblock;
        raw.sb_ptag=vif.mon_cb.sb_ptag;
        for(int unsigned m=0;m<16;m++) begin
            raw.mshr_occupied[m]=vif.mon_cb.mshr_occupied[m];
            raw.mshr_valid[m]=mshr_owner[m].valid;
            raw.mshr_grantfirst[m]=vif.mon_cb.capacity_grantfirst[m];
            raw.mshr_cmd[m]=mshr_cmd_current[m];
            raw.mshr_line_addr[m]=mshr_owner[m].line_addr;
            raw.mshr_generation[m]=mshr_owner[m].generation;
            raw.mshr_allocation_sample[m]=mshr_owner[m].allocation_sample;
        end
        captured=decode_forward_buffer(raw,owner);
    endfunction
    // 抽象职责：anchor 后发布同 sample/raw 的 forward-store 快照，并补齐同拍新分配 MSHR 的 allocation sample。
    function void publish_forward_sq(input memblock_sync_pkg::vector_forward_sq_t sq,
        input longint unsigned sample_seq,input longint unsigned observed_version);
        memblock_sync_pkg::vector_forward_sq='0;
        if(!sq.valid || sq.sample_seq!=0 ||
           observed_version!=memblock_sync_pkg::vector_flow_observation_version) return;
        sq.sample_seq=sample_seq;sq.raw_version=observed_version;
        memblock_sync_pkg::vector_forward_sq=sq;
    endfunction
    function void publish_forward_store_wait(
        input memblock_sync_pkg::vector_forward_store_wait_t captured,
        input longint unsigned sample_seq,input longint unsigned observed_version);
        memblock_sync_pkg::vector_forward_store_wait_t published;
        published=captured;
        if(!published.valid || published.sample_seq!=0) begin
            memblock_sync_pkg::vector_forward_store_wait='0;return;
        end
        published.sample_seq=sample_seq;published.raw_version=observed_version;
        for(int unsigned m=0;m<16;m++)
            if(published.mshr_valid_mask[m] && published.mshr_allocation_sample[m]==0 &&
               memblock_sync_pkg::vector_mshr_validity[m].valid &&
               memblock_sync_pkg::vector_mshr_validity[m].line_addr==published.mshr_line_addr[m] &&
               memblock_sync_pkg::vector_mshr_validity[m].generation==published.mshr_generation[m])
                published.mshr_allocation_sample[m]=memblock_sync_pkg::vector_mshr_validity[m].allocation_sample;
        if(observed_version!=memblock_sync_pkg::vector_flow_observation_version) published='0;
        memblock_sync_pkg::vector_forward_store_wait=published;
    endfunction
    typedef struct packed {
        logic allocated,rob_flag,pipe_valid,pipe_ready,buffer_ready;
        logic [7:0] rob_value,pdest;
        logic [6:0] uop_idx;
        logic [3:0] slot;
        logic held_valid,held_ready,held_rob_flag;
        logic [7:0] held_rob_value;
        logic [6:0] held_uop_idx;
    } lane_blocker_sample_t;
    // 抽象职责：只识别真实ordered stop2；新增控制X/Z不扩张原FLOW的known检查。
    function bit decode_lane_ordered_wait(input logic [2:0] inst_type,input logic [1:0] stop_state);
        return inst_type===3'd3 && stop_state===2'd2;
    endfunction
    // 抽象职责：从同一冻结输入及旧槽owner建立因果阻塞身份，不给旧blocker补新代次。
    function void decode_lane_blocker(input lane_blocker_sample_t sample,input bit canceled,
        output memblock_sync_pkg::vector_lane_blocker_t raw);
        memblock_sync_pkg::dispatch_raw_vec_flow_t owner;
        raw='0;
        if(canceled || $isunknown(sample) || sample.allocated!==1'b1 ||
           sample.pipe_valid!==1'b1 || sample.pipe_ready!==1'b0 || sample.buffer_ready!==1'b0 ||
           sample.held_valid!==1'b1 || sample.held_ready!==1'b0 || !slot_valid[sample.slot]) return;
        owner=slot_owner[sample.slot];
        if(owner.rob_flag!=sample.rob_flag || owner.rob_value!=sample.rob_value ||
           owner.uop_idx!=sample.uop_idx || owner.pdest!=sample.pdest) return;
        raw.valid=1;raw.rob_flag=owner.rob_flag;raw.rob_value=owner.rob_value;
        raw.uop_idx=owner.uop_idx;raw.pdest=owner.pdest;raw.slot=sample.slot;
        raw.generation=owner.generation;raw.allocation_sample=owner.allocation_sample;
        raw.raw_version=observed_version;raw.held_rob_flag=sample.held_rob_flag;
        raw.held_rob_value=sample.held_rob_value;raw.held_uop_idx=sample.held_uop_idx;
    endfunction
    // 只读取当前split buffer的内部工作；held/pipeline可为空，不能拿它们约束stop2。
    typedef struct packed {
        logic allocated,rob_flag,buffer_ready;
        logic [7:0] rob_value,pdest;
        logic [6:0] uop_idx;
        logic [3:0] slot;
        logic [2:0] inst_type;
        logic [1:0] stop_state;
    } ordered_internal_sample_t;
    function void decode_ordered_internal_wait(input ordered_internal_sample_t sample,input bit canceled,
        output memblock_sync_pkg::vector_ordered_internal_wait_t raw);
        memblock_sync_pkg::dispatch_raw_vec_flow_t owner;
        raw='0;
        if(canceled || $isunknown(sample) || sample.allocated!==1'b1 ||
           sample.buffer_ready!==1'b0 || sample.inst_type!==3'd3 || sample.stop_state!==2'd2 ||
           !slot_valid[sample.slot]) return;
        owner=slot_owner[sample.slot];
        if(owner.observation_version!=observed_version || owner.rob_flag!=sample.rob_flag ||
           owner.rob_value!=sample.rob_value || owner.uop_idx!=sample.uop_idx ||
           owner.pdest!=sample.pdest) return;
        raw.valid=1;raw.rob_flag=owner.rob_flag;raw.rob_value=owner.rob_value;
        raw.uop_idx=owner.uop_idx;raw.pdest=owner.pdest;raw.slot=sample.slot;
        raw.generation=owner.generation;raw.allocation_sample=owner.allocation_sample;
        raw.raw_version=observed_version;
    endfunction
    // 与旧held发布并列；当前Merge正式owner换代时只发无效，不补建或恢复旧凭据。
    function void publish_ordered_internal_wait(
        input memblock_sync_pkg::vector_ordered_internal_wait_t captured[2],
        input longint unsigned sample_seq);
        memblock_sync_pkg::vector_ordered_internal_wait_t raw;
        memblock_sync_pkg::vector_merge_validity_t owner;
        for(int unsigned lane=0;lane<2;lane++) begin
            raw=captured[lane];owner=memblock_sync_pkg::vector_merge_validity[raw.slot];
            if(raw.raw_version!=memblock_sync_pkg::vector_flow_observation_version || !owner.valid ||
               owner.rob_flag!=raw.rob_flag || owner.rob_value!=raw.rob_value ||
               owner.uop_idx!=raw.uop_idx || owner.pdest!=raw.pdest ||
               owner.generation!=raw.generation || owner.allocation_sample!=raw.allocation_sample) raw.valid=0;
            raw.sample_seq=sample_seq;memblock_sync_pkg::vector_ordered_internal_wait[lane]=raw;
        end
    endfunction
    // 新冻结事实在等待anchor前撤销旧资格；供真实capture和软件合同复用同一入口。
    function void revoke_changed_ordered_internal_wait(
        input memblock_sync_pkg::vector_ordered_internal_wait_t captured[2]);
        memblock_sync_pkg::vector_ordered_internal_wait_t old_internal,current_internal;
        for(int unsigned lane=0;lane<2;lane++) begin
            old_internal=memblock_sync_pkg::vector_ordered_internal_wait[lane];old_internal.sample_seq=0;
            current_internal=captured[lane];current_internal.sample_seq=0;
            if(!current_internal.valid || current_internal!=old_internal)
                memblock_sync_pkg::vector_ordered_internal_wait[lane].valid=0;
        end
    endfunction
    // 抽象职责：冻结阶段已知失效立即撤销旧公共资格，不能等anchor后发布才撤销。
    // 相同有效身份保留原摘要以识别S拍晚结算；只撤销，绝不提前发布新有效身份。
    function void revoke_changed_lane_blockers(input memblock_sync_pkg::vector_lane_blocker_t captured[2]);
        memblock_sync_pkg::vector_lane_blocker_t old,current;
        for(int unsigned lane=0;lane<2;lane++) begin
            old=memblock_sync_pkg::vector_lane_blocker[lane];current=captured[lane];
            old.sample_seq=0;current.sample_seq=0;
            if(!current.valid || current!=old) begin
                memblock_sync_pkg::vector_lane_blocker[lane].valid=0;
                memblock_sync_pkg::vector_lane_ordered_wait[lane]=0;
            end
            // 同身份离开stop2也立即撤WAIT；原FLOW基线继续保留到真实返回结算。
            if(!captured_ordered_wait[lane]) memblock_sync_pkg::vector_lane_ordered_wait[lane]=0;
        end
    endfunction
    // 抽象职责：按已知或未知四态槽撤销引用它的internal ordered pressure，未知槽清空两lane。
    function void revoke_lane_internal_merge_pressure_for_slot(input logic [3:0] slot);
        for(int unsigned lane=0;lane<2;lane++)
            if(memblock_sync_pkg::vector_lane_internal_merge_pressure[lane].valid &&
               ($isunknown(slot) || memblock_sync_pkg::vector_lane_internal_merge_pressure[lane].slot==slot))
                memblock_sync_pkg::vector_lane_internal_merge_pressure[lane].valid=0;
    endfunction
    // 新ALLOC在anchor前已确认会覆盖物理槽，立即撤销引用旧代的lane摘要。
    function void revoke_lane_blockers_for_allocation(input int unsigned slot);
        revoke_ordered_receipt_slot(slot);
        for(int unsigned lane=0;lane<2;lane++)
            if(memblock_sync_pkg::vector_lane_blocker[lane].valid &&
               memblock_sync_pkg::vector_lane_blocker[lane].slot==slot) begin
                memblock_sync_pkg::vector_lane_blocker[lane].valid=0;
                memblock_sync_pkg::vector_lane_ordered_wait[lane]=0;
            end
        for(int unsigned lane=0;lane<2;lane++)
            if(memblock_sync_pkg::vector_ordered_internal_wait[lane].valid &&
               memblock_sync_pkg::vector_ordered_internal_wait[lane].slot==slot)
                memblock_sync_pkg::vector_ordered_internal_wait[lane].valid=0;
        revoke_lane_internal_merge_pressure_for_slot(4'(slot));
    endfunction
    function void capture_lane_blockers(output memblock_sync_pkg::vector_lane_blocker_t captured[2]);
        lane_blocker_sample_t sample;
        ordered_internal_sample_t internal_sample;
        for(int unsigned lane=0;lane<2;lane++) begin
            captured_ordered_wait[lane]=decode_lane_ordered_wait(
                vif.mon_cb.blocker_inst_type[lane],vif.mon_cb.blocker_stop_state[lane]);
            sample.allocated=vif.mon_cb.blocker_allocated[lane];
            sample.rob_flag=vif.mon_cb.blocker_rob_flag[lane];sample.rob_value=vif.mon_cb.blocker_rob_value[lane];
            sample.pdest=vif.mon_cb.blocker_pdest[lane];sample.uop_idx=vif.mon_cb.blocker_uop[lane];
            sample.slot=vif.mon_cb.blocker_slot[lane];sample.pipe_valid=vif.mon_cb.blocker_pipe_valid[lane];
            sample.pipe_ready=vif.mon_cb.blocker_pipe_ready[lane];sample.buffer_ready=vif.mon_cb.blocker_buffer_ready[lane];
            sample.held_valid=vif.mon_cb.held_valid[lane];sample.held_ready=vif.mon_cb.held_ready[lane];
            sample.held_rob_flag=vif.mon_cb.held_rob_flag[lane];sample.held_rob_value=vif.mon_cb.held_rob_value[lane];
            sample.held_uop_idx=vif.mon_cb.held_uop[lane];
            decode_lane_blocker(sample,locally_canceled(sample.rob_flag,sample.rob_value) ||
                locally_canceled(sample.held_rob_flag,sample.held_rob_value),captured[lane]);
            internal_sample='{default:'0};
            internal_sample.allocated=sample.allocated;internal_sample.buffer_ready=sample.buffer_ready;
            internal_sample.rob_flag=sample.rob_flag;internal_sample.rob_value=sample.rob_value;
            internal_sample.pdest=sample.pdest;internal_sample.uop_idx=sample.uop_idx;
            internal_sample.slot=sample.slot;internal_sample.inst_type=vif.mon_cb.blocker_inst_type[lane];
            internal_sample.stop_state=vif.mon_cb.blocker_stop_state[lane];
            decode_ordered_internal_wait(internal_sample,locally_canceled(sample.rob_flag,sample.rob_value),
                captured_ordered_internal_wait[lane]);
        end
        revoke_changed_lane_blockers(captured);
        revoke_changed_ordered_internal_wait(captured_ordered_internal_wait);
    endfunction
    function void publish_lane_blockers(input memblock_sync_pkg::vector_lane_blocker_t captured[2],
        input longint unsigned sample_seq);
        memblock_sync_pkg::vector_lane_blocker_t raw;
        memblock_sync_pkg::vector_merge_validity_t owner;
        for(int unsigned lane=0;lane<2;lane++) begin
            raw=captured[lane];owner=memblock_sync_pkg::vector_merge_validity[raw.slot];
            if(raw.raw_version!=memblock_sync_pkg::vector_flow_observation_version || !owner.valid ||
               owner.rob_flag!=raw.rob_flag || owner.rob_value!=raw.rob_value ||
               owner.uop_idx!=raw.uop_idx || owner.pdest!=raw.pdest ||
               owner.generation!=raw.generation || owner.allocation_sample!=raw.allocation_sample) raw.valid=0;
            raw.sample_seq=sample_seq;memblock_sync_pkg::vector_lane_blocker[lane]=raw;
            memblock_sync_pkg::vector_lane_ordered_wait[lane]=raw.valid && captured_ordered_wait[lane];
        end
        publish_ordered_internal_wait(captured_ordered_internal_wait,sample_seq);
    endfunction
    typedef struct packed {
        logic buffer_allocated,buffer_ready,buffer_rob_flag;
        logic [7:0] buffer_rob_value,buffer_pdest;
        logic [6:0] buffer_uop_idx;
        logic [3:0] buffer_slot;
        logic [2:0] buffer_inst_type;
        logic [1:0] buffer_stop_state;
        logic pipe_ready,pipe_valid,skid_empty,skid_input_valid,threshold_valid,head_rob_flag;
        logic [7:0] head_rob_value;
        logic [6:0] head_uop_idx;
        logic held_valid,held_ready,held_rob_flag;
        logic [7:0] held_rob_value;
        logic [6:0] held_uop_idx;
        logic [8:0] held_fuop;
        logic skid_rob_flag;
        logic [7:0] skid_rob_value;
        logic [6:0] skid_uop_idx;
    } lane_pressure_sample_t;
    // 抽象职责：只从同拍硬件控制证明本lane没有本地工作，仅被Merge阈值挡住。
    function void decode_lane_merge_pressure(input lane_pressure_sample_t sample,input bit canceled,
        output memblock_sync_pkg::vector_lane_merge_pressure_t raw);
        raw='0;
        if(canceled || $isunknown(sample) || sample.buffer_allocated!==1'b0 ||
           sample.pipe_ready!==1'b1 || sample.pipe_valid!==1'b0 || sample.threshold_valid!==1'b1 ||
           sample.held_valid!==1'b1 || sample.held_ready!==1'b0 ||
           (sample.held_rob_flag==sample.head_rob_flag && sample.held_rob_value==sample.head_rob_value &&
            sample.held_uop_idx==sample.head_uop_idx)) return;
        raw.valid=1;raw.held_rob_flag=sample.held_rob_flag;raw.held_rob_value=sample.held_rob_value;
        raw.held_uop_idx=sample.held_uop_idx;raw.held_fuop=sample.held_fuop;
        raw.head_rob_flag=sample.head_rob_flag;raw.head_rob_value=sample.head_rob_value;
        raw.head_uop_idx=sample.head_uop_idx;raw.raw_version=observed_version;
    endfunction
    // 抽象职责：在本lane splitBuffer被同一ordered头占用且pipeline为空时，
    // 用完整Merge owner证据建立内部外部等待摘要。skid为空与skid满且被splitBuffer挡住是两条显式路径；
    // 本函数位于observer包内，只做已知性、宏范围与握手检查，ROB/uop顺序由seq_pkg consumer复核。
    function void decode_lane_internal_merge_pressure(input lane_pressure_sample_t sample,input bit canceled,
        input bit skid_canceled,output memblock_sync_pkg::vector_lane_internal_merge_pressure_t raw);
        memblock_sync_pkg::dispatch_raw_vec_flow_t owner;
        raw='0;
        if(canceled || $isunknown(sample) || sample.buffer_allocated!==1'b1 ||
           sample.buffer_ready!==1'b0 || sample.pipe_ready!==1'b1 || sample.pipe_valid!==1'b0 ||
           sample.threshold_valid!==1'b1 || sample.held_valid!==1'b1 || sample.held_ready!==1'b0 ||
           sample.buffer_slot>=16 || sample.buffer_inst_type!==3'd3 || sample.buffer_stop_state!==2'd2 ||
           sample.buffer_rob_flag!==sample.head_rob_flag ||
           sample.buffer_rob_value!==sample.head_rob_value ||
           sample.buffer_uop_idx!==sample.head_uop_idx ||
           (sample.held_rob_flag===sample.head_rob_flag &&
            sample.held_rob_value===sample.head_rob_value &&
            sample.held_uop_idx===sample.head_uop_idx)) return;
        if(sample.skid_input_valid!==1'b0 || skid_canceled) return;
        if(sample.skid_empty===1'b1) begin
            raw.skid_blocked=0;
        end else if(sample.skid_empty===1'b0) begin
            if($isunknown({sample.skid_rob_flag,sample.skid_rob_value,sample.skid_uop_idx}) ||
               sample.skid_rob_value>=`MEMBLOCK_DUT_ROB_SIZE ||
               sample.buffer_rob_value>=`MEMBLOCK_DUT_ROB_SIZE) return;
            raw.skid_blocked=1;
            raw.skid_rob_flag=sample.skid_rob_flag;
            raw.skid_rob_value=sample.skid_rob_value;
            raw.skid_uop_idx=sample.skid_uop_idx;
        end else return;
        owner=slot_owner[sample.buffer_slot];
        if(!slot_valid[sample.buffer_slot] || owner.observation_version!=observed_version ||
           owner.generation==0 || owner.allocation_sample==0 ||
           owner.rob_flag!=sample.buffer_rob_flag || owner.rob_value!=sample.buffer_rob_value ||
           owner.uop_idx!=sample.buffer_uop_idx || owner.pdest!=sample.buffer_pdest ||
           memblock_sync_pkg::vector_diag_merge_revoked[sample.buffer_slot] ||
           request_group_revoked[sample.buffer_slot] || normal_merge_allocation_unknown) return;
        raw.valid=1;raw.held_rob_flag=sample.held_rob_flag;raw.held_rob_value=sample.held_rob_value;
        raw.held_uop_idx=sample.held_uop_idx;raw.held_fuop=sample.held_fuop;
        raw.head_rob_flag=sample.head_rob_flag;raw.head_rob_value=sample.head_rob_value;
        raw.head_uop_idx=sample.head_uop_idx;raw.pdest=owner.pdest;raw.slot=sample.buffer_slot;
        raw.generation=owner.generation;raw.allocation_sample=owner.allocation_sample;
        raw.raw_version=observed_version;
    endfunction
    function void revoke_changed_lane_merge_pressure(
        input memblock_sync_pkg::vector_lane_merge_pressure_t captured[2]);
        memblock_sync_pkg::vector_lane_merge_pressure_t old,current;
        for(int unsigned lane=0;lane<2;lane++) begin
            old=memblock_sync_pkg::vector_lane_merge_pressure[lane];current=captured[lane];
            old.sample_seq=0;current.sample_seq=0;
            if(!current.valid || current!=old) memblock_sync_pkg::vector_lane_merge_pressure[lane].valid=0;
        end
    endfunction
    function void revoke_changed_lane_internal_merge_pressure(
        input memblock_sync_pkg::vector_lane_internal_merge_pressure_t captured[2]);
        memblock_sync_pkg::vector_lane_internal_merge_pressure_t old,current;
        for(int unsigned lane=0;lane<2;lane++) begin
            old=memblock_sync_pkg::vector_lane_internal_merge_pressure[lane];current=captured[lane];
            old.sample_seq=0;current.sample_seq=0;
            if(!current.valid || current!=old) memblock_sync_pkg::vector_lane_internal_merge_pressure[lane].valid=0;
        end
    endfunction
    // 抽象职责：同一拍从真实硬件冻结lane压力样本，并清洗空splitBuffer的未初始化新增payload，
    // 保持原global decoder的$isunknown语义。
    function lane_pressure_sample_t sample_lane_merge_pressure(input int unsigned lane);
        lane_pressure_sample_t sample;
        sample='0;
        sample.buffer_allocated=vif.mon_cb.blocker_allocated[lane];
        sample.buffer_ready=vif.mon_cb.blocker_buffer_ready[lane];
        sample.buffer_rob_flag=vif.mon_cb.blocker_rob_flag[lane];
        sample.buffer_rob_value=vif.mon_cb.blocker_rob_value[lane];
        sample.buffer_pdest=vif.mon_cb.blocker_pdest[lane];
        sample.buffer_uop_idx=vif.mon_cb.blocker_uop[lane];
        sample.buffer_slot=vif.mon_cb.blocker_slot[lane];
        sample.buffer_inst_type=vif.mon_cb.blocker_inst_type[lane];
        sample.buffer_stop_state=vif.mon_cb.blocker_stop_state[lane];
        sample.pipe_ready=vif.mon_cb.pressure_pipe_ready[lane];
        sample.pipe_valid=vif.mon_cb.pressure_pipe_valid[lane];
        sample.skid_empty=vif.mon_cb.blocker_pipe_ready[lane];
        sample.skid_input_valid=vif.mon_cb.blocker_pipe_valid[lane];
        sample.skid_rob_flag=vif.mon_cb.skid_rob_flag[lane];
        sample.skid_rob_value=vif.mon_cb.skid_rob_value[lane];
        sample.skid_uop_idx=vif.mon_cb.skid_uop[lane];
        sample.threshold_valid=vif.mon_cb.pressure_threshold[lane];
        sample.head_rob_flag=vif.mon_cb.pressure_head_flag[lane];
        sample.head_rob_value=vif.mon_cb.pressure_head_value[lane];
        sample.head_uop_idx=vif.mon_cb.pressure_head_uop[lane];
        sample.held_valid=vif.mon_cb.held_valid[lane];sample.held_ready=vif.mon_cb.held_ready[lane];
        sample.held_rob_flag=vif.mon_cb.held_rob_flag[lane];
        sample.held_rob_value=vif.mon_cb.held_rob_value[lane];sample.held_uop_idx=vif.mon_cb.held_uop[lane];
        sample.held_fuop=vif.mon_cb.held_fuop[lane];
        if(sample.buffer_allocated!==1'b1) begin
            sample.buffer_ready=1'b0;sample.buffer_rob_flag=1'b0;sample.buffer_rob_value='0;
            sample.buffer_pdest='0;sample.buffer_uop_idx='0;sample.buffer_slot='0;
            sample.buffer_inst_type='0;sample.buffer_stop_state='0;
            sample.skid_empty=1'b0;sample.skid_input_valid=1'b0;
        end
        if(sample.buffer_allocated!==1'b1 || sample.skid_empty===1'b1) begin
            sample.skid_rob_flag=1'b0;sample.skid_rob_value='0;sample.skid_uop_idx='0;
        end
        return sample;
    endfunction
    function void capture_lane_merge_pressure(
        output memblock_sync_pkg::vector_lane_merge_pressure_t captured[2]);
        lane_pressure_sample_t sample;
        for(int unsigned lane=0;lane<2;lane++) begin
            sample=sample_lane_merge_pressure(lane);
            decode_lane_merge_pressure(sample,locally_canceled(sample.head_rob_flag,sample.head_rob_value) ||
                locally_canceled(sample.held_rob_flag,sample.held_rob_value),captured[lane]);
        end
        revoke_changed_lane_merge_pressure(captured);
    endfunction
    function void capture_lane_internal_merge_pressure(
        output memblock_sync_pkg::vector_lane_internal_merge_pressure_t captured[2]);
        lane_pressure_sample_t sample;
        bit canceled,skid_canceled;
        for(int unsigned lane=0;lane<2;lane++) begin
            sample=sample_lane_merge_pressure(lane);
            canceled=locally_canceled(sample.buffer_rob_flag,sample.buffer_rob_value) ||
                     locally_canceled(sample.head_rob_flag,sample.head_rob_value) ||
                     locally_canceled(sample.held_rob_flag,sample.held_rob_value);
            skid_canceled=(sample.skid_empty===1'b0) ?
                locally_canceled(sample.skid_rob_flag,sample.skid_rob_value) : 1'b0;
            decode_lane_internal_merge_pressure(sample,canceled,skid_canceled,captured[lane]);
        end
        revoke_changed_lane_internal_merge_pressure(captured);
    endfunction
    function void publish_lane_merge_pressure(
        input memblock_sync_pkg::vector_lane_merge_pressure_t captured[2],input longint unsigned sample_seq);
        memblock_sync_pkg::vector_lane_merge_pressure_t raw;
        for(int unsigned lane=0;lane<2;lane++) begin
            raw=captured[lane];
            if(raw.raw_version!=memblock_sync_pkg::vector_flow_observation_version) raw.valid=0;
            raw.sample_seq=sample_seq;memblock_sync_pkg::vector_lane_merge_pressure[lane]=raw;
        end
    endfunction
    // 抽象职责：anchor后再次核对Merge owner和本拍撤销标志，只在同代身份仍有效时发布内部摘要。
    function void publish_lane_internal_merge_pressure(
        input memblock_sync_pkg::vector_lane_internal_merge_pressure_t captured[2],
        input longint unsigned sample_seq);
        memblock_sync_pkg::vector_lane_internal_merge_pressure_t raw;
        memblock_sync_pkg::vector_merge_validity_t merge;
        for(int unsigned lane=0;lane<2;lane++) begin
            raw=captured[lane];
            if(raw.valid) begin
                if(raw.slot>=16) raw.valid=0;
                else if(raw.skid_blocked &&
                        (raw.skid_rob_value>=`MEMBLOCK_DUT_ROB_SIZE ||
                         raw.head_rob_value>=`MEMBLOCK_DUT_ROB_SIZE)) raw.valid=0;
                else begin
                    merge=memblock_sync_pkg::vector_merge_validity[raw.slot];
                    if(raw.raw_version!=memblock_sync_pkg::vector_flow_observation_version ||
                       !merge.valid || raw.generation==0 || raw.allocation_sample==0 ||
                       merge.rob_flag!=raw.head_rob_flag || merge.rob_value!=raw.head_rob_value ||
                       merge.uop_idx!=raw.head_uop_idx || merge.pdest!=raw.pdest ||
                       merge.generation!=raw.generation ||
                       merge.allocation_sample!=raw.allocation_sample ||
                       memblock_sync_pkg::vector_diag_merge_revoked[raw.slot] ||
                       request_group_revoked[raw.slot] || normal_merge_allocation_unknown) raw.valid=0;
                end
            end
            raw.sample_seq=sample_seq;
            memblock_sync_pkg::vector_lane_internal_merge_pressure[lane]=raw;
        end
    endfunction
    // 抽象职责：真实新ALLOC立即拒绝旧代；只把完整已知的新身份列入发布后可清集合。
    function void note_normal_merge_allocation(input int unsigned slot,input bit known_allocation);
        if(slot>=16 || !known_allocation) begin
            memblock_sync_pkg::vector_diag_merge_revoked='1;
            normal_merge_publish_clear='0;normal_merge_allocation_unknown=1;return;
        end
        memblock_sync_pkg::vector_diag_merge_revoked[slot]=1;
        if(!normal_merge_allocation_unknown) normal_merge_publish_clear[slot]=1;
    endfunction
    // 整组Merge/MSHR/A/MAB/blocker无等待发布完成后才提交水位。
    function void finish_external_publication(input longint unsigned sample_seq,
        input memblock_sync_pkg::vector_pre_a_hardware_t hardware='0);
        for(int unsigned i=0;i<16;i++) begin
            if(normal_merge_publish_clear[i] && memblock_sync_pkg::vector_merge_validity[i].valid)
                memblock_sync_pkg::vector_diag_merge_revoked[i]=0;
            if(normal_mshr_publish_clear[i] && memblock_sync_pkg::vector_mshr_validity[i].valid)
                memblock_sync_pkg::vector_diag_mshr_revoked[i]=0;
        end
        normal_merge_publish_clear='0;normal_mshr_publish_clear='0;
        normal_merge_allocation_unknown=0;request_group_revoked='0;
        memblock_sync_pkg::vector_external_capture_valid=1;
        memblock_sync_pkg::vector_external_capture_sample=sample_seq;
        memblock_sync_pkg::vector_pre_a_hardware=hardware;
        memblock_sync_pkg::vector_pre_a_hardware.sample_seq=sample_seq;
        memblock_sync_pkg::vector_pre_a_hardware.raw_version=memblock_sync_pkg::vector_flow_observation_version;
        // reset/owner代次由DCache provider的同sample root独立校验；monitor只记录真实端口sample/raw。
        memblock_sync_pkg::vector_pre_a_hardware.reset_epoch=0;
        memblock_sync_pkg::vector_pre_a_hardware.owner_generation=0;
        memblock_sync_pkg::vector_pre_a_hardware.valid=!$isunknown({hardware.internal_valid,hardware.internal_ready,
            hardware.external_valid,hardware.external_ready,hardware.fifo_full,
            hardware.external_opcode,hardware.external_source,hardware.external_size,hardware.external_param,
            hardware.external_alias,hardware.external_address});
    endfunction
    // 抽象职责：锚点后提交固定有效性摘要及真实A，静默失效也更新资格版本。
    function void publish_external_dependencies(input longint unsigned sample_seq,
        input memblock_sync_pkg::vector_external_a_t captured_a);
        memblock_sync_pkg::vector_merge_validity_t merge;
        memblock_sync_pkg::vector_external_a_t accepted_a;
        for(int unsigned i=0;i<16;i++) begin
            if(new_mshr_mask[i]) mshr_owner[i].allocation_sample=sample_seq;
            if(memblock_sync_pkg::vector_mshr_validity[i]!=mshr_owner[i]) begin
                memblock_sync_pkg::vector_mshr_validity[i]=mshr_owner[i];
                memblock_sync_pkg::vector_external_a[i]='0;
                memblock_sync_pkg::vector_internal_a[i]='0;
                memblock_sync_pkg::vector_external_validity_version++;
            end
            merge='0;merge.valid=slot_valid[i];
            if(merge.valid) begin
                merge.rob_flag=slot_owner[i].rob_flag;merge.rob_value=slot_owner[i].rob_value;
                merge.pdest=slot_owner[i].pdest;merge.uop_idx=slot_owner[i].uop_idx;
                merge.generation=slot_owner[i].generation;merge.allocation_sample=slot_owner[i].allocation_sample;
            end
            if(memblock_sync_pkg::vector_merge_validity[i]!=merge) begin
                memblock_sync_pkg::vector_merge_validity[i]=merge;
                memblock_sync_pkg::vector_external_validity_version++;
            end
        end
        if(captured_a.valid) begin
            accepted_a=captured_a;accepted_a.accept_sample=sample_seq;
            accepted_a.mshr_allocation_sample=mshr_owner[accepted_a.source].allocation_sample;
            memblock_sync_pkg::vector_external_a[accepted_a.source]=accepted_a;
            memblock_sync_pkg::vector_external_validity_version++;
        end
    endfunction
    function bit locally_canceled(input bit flag,input bit [7:0] value);
        return vif.mon_cb.redirect_valid===1'b1 &&
            ((flag==vif.mon_cb.redirect_flag && value==vif.mon_cb.redirect_value &&
              vif.mon_cb.redirect_level===1'b1) ||
             ((flag ^ vif.mon_cb.redirect_flag) ^ (value>vif.mon_cb.redirect_value)));
    endfunction
    // 抽象职责：只有真实且完整的新分配才能建立Merge代次；未知先撤旧资格。
    function void decode_load_allocation(input load_allocation_sample_t sample,
        ref memblock_sync_pkg::dispatch_raw_vec_flow_t pending[$]);
        memblock_sync_pkg::dispatch_raw_vec_flow_t raw;
        if(sample.valid===1'b0 || sample.ready===1'b0 || sample.response_valid===1'b0) return;
        if($isunknown(sample)) begin
            normal_merge_allocation_unknown=1;revoke_load_request_observation(sample.slot,pending);return;
        end
        if(locally_canceled(sample.rob_flag,sample.rob_value)) return;
        raw='{default:'0};raw.allocation=1;raw.slot=sample.slot;
        note_normal_merge_allocation(raw.slot,1);revoke_lane_blockers_for_allocation(raw.slot);
        capacity_current[raw.slot]='0;memblock_sync_pkg::vector_capacity_reject[raw.slot]='0;
        slot_generation[raw.slot]++;raw.generation=slot_generation[raw.slot];
        raw.rob_flag=sample.rob_flag;raw.rob_value=sample.rob_value;
        raw.uop_idx=sample.uop_idx;raw.pdest=sample.pdest;raw.flow_budget=sample.budget;
        raw.sample_flush_epoch=memblock_sync_pkg::dispatch_flush_epoch;
        raw.observation_version=observed_version;
        if(request_group_revoked[sample.slot]) begin
            raw.allocation=0;raw.invalid_observation=1;raw.invalid_allocation=1;
        end
        pending.push_back(raw);
    endfunction

    // 抽象职责：未知/冲突身份立即撤只读资格，并把已知旧owner的失效通知交原队列。
    // 无法定位槽时只扫描固定16槽，不从未知payload猜指令；新ALLOC才能重建观察。
    function void revoke_load_request_observation(input logic [3:0] slot,
        ref memblock_sync_pkg::dispatch_raw_vec_flow_t pending[$]);
        memblock_sync_pkg::dispatch_raw_vec_flow_t raw;
        int unsigned original_size;
        original_size=pending.size();
        for(int unsigned j=0;j<original_size;j++) begin
            if(!pending[j].allocation || (!$isunknown(slot) && pending[j].slot!=int'(slot))) continue;
            raw=pending[j];raw.allocation=0;raw.invalid_observation=1;raw.invalid_allocation=1;
            // 原pending ALLOC还没有anchor编号；publisher只给失效通知补采样，不建立分配。
            raw.allocation_sample=0;pending.push_back(raw);
        end
        for(int unsigned i=0;i<16;i++) begin
            if(!$isunknown(slot) && int'(slot)!=i) continue;
            request_group_revoked[i]=1;
            if(slot_valid[i]) begin
                raw=slot_owner[i];raw.allocation=0;raw.request_receipt=0;
                raw.external_miss=0;raw.invalid_observation=1;
                raw.sample_flush_epoch=memblock_sync_pkg::dispatch_flush_epoch;
                pending.push_back(raw);
            end
            slot_valid[i]=0;memblock_sync_pkg::vector_merge_validity[i]='0;
            memblock_sync_pkg::vector_diag_merge_revoked[i]=1;normal_merge_publish_clear[i]=0;
            revoke_lane_internal_merge_pressure_for_slot(4'(i));
        end
        memblock_sync_pkg::vector_external_validity_version++;
    endfunction

    // 抽象职责：把已实际接收的向量元素与已有ALLOC绑定，不把请求当完成。
    function void decode_load_request_receipt(input load_request_sample_t sample,
        ref memblock_sync_pkg::dispatch_raw_vec_flow_t pending[$],input int unsigned source_lane=2);
        memblock_sync_pkg::dispatch_raw_vec_flow_t raw;
        if(sample.valid===1'b0 || sample.ready===1'b0) return;
        if($isunknown(sample)) begin revoke_load_request_observation(sample.slot,pending);return;end
        if(!slot_valid[sample.slot]) return;
        raw=slot_owner[sample.slot];
        if(raw.rob_flag!=sample.rob_flag || raw.rob_value!=sample.rob_value ||
           raw.pdest!=sample.pdest || raw.observation_version!=observed_version) begin
            revoke_load_request_observation(sample.slot,pending);return;
        end
        capacity_current[sample.slot]='0;memblock_sync_pkg::vector_capacity_reject[sample.slot]='0;
        raw.allocation=0;raw.external_miss=0;raw.request_receipt=1;
        raw.request_lane_valid=source_lane<2;raw.request_lane=source_lane[0];
        raw.sample_flush_epoch=memblock_sync_pkg::dispatch_flush_epoch;
        raw.vaddr=sample.vaddr;raw.elem_idx=sample.elem_idx;raw.elem_inside=sample.elem_inside;
        raw.mask=sample.mask;raw.reg_offset=sample.reg_offset;raw.aligned_type=sample.aligned_type;
        pending.push_back(raw);
    endfunction

    // 抽象职责：冻结两个LoadUnit真实接收口，沿原anchor发布，不新增线程或时间等待。
    function void capture_load_request_receipts(
        ref memblock_sync_pkg::dispatch_raw_vec_flow_t pending[$]);
        load_request_sample_t sample;
        for(int unsigned lane=0;lane<2;lane++) begin
            sample='0;sample.valid=vif.mon_cb.request_valid[lane];sample.ready=vif.mon_cb.request_ready[lane];
            sample.rob_flag=vif.mon_cb.request_rob_flag[lane];sample.rob_value=vif.mon_cb.request_rob_value[lane];
            sample.pdest=vif.mon_cb.request_pdest[lane];sample.slot=vif.mon_cb.request_slot[lane];
            sample.vaddr=vif.mon_cb.request_vaddr[lane];sample.elem_idx=vif.mon_cb.request_elem[lane];
            sample.elem_inside=vif.mon_cb.request_inside[lane];sample.mask=vif.mon_cb.request_mask[lane];
            sample.reg_offset=vif.mon_cb.request_offset[lane];sample.aligned_type=vif.mon_cb.request_aligned[lane];
            decode_load_request_receipt(sample,pending,lane);
        end
    endfunction

    // 抽象职责：真实MISS/FLOW先核验四态和生命周期再生成raw；不把MAB分片当普通MISS。
    function void decode_load_feedback(input load_feedback_sample_t sample,
        ref memblock_sync_pkg::dispatch_raw_vec_flow_t pending[$]);
        memblock_sync_pkg::dispatch_raw_vec_flow_t raw;
        memblock_sync_pkg::vector_mab_owner_t owner;
        if(sample.valid===1'b0) return;
        if(sample.external_miss===1'b1 &&
           (sample.isvec===1'b0 || sample.handled===1'b0 || sample.cause===1'b0 ||
            sample.from_mab===1'b1)) return;
        if($isunknown(sample)) begin revoke_load_request_observation(sample.slot,pending);return;end
        if(!slot_valid[sample.slot]) return;
        raw=slot_owner[sample.slot];
        // slot_valid已在本边沿observe_external_merge_slot核验全部真实entry字段，不能再读变动vif。
        if(raw.observation_version!=observed_version) begin
            revoke_load_request_observation(sample.slot,pending);return;
        end
        raw.allocation=0;raw.sample_flush_epoch=memblock_sync_pkg::dispatch_flush_epoch;
        raw.elem_idx=sample.elem_idx;raw.elem_inside=sample.elem_inside;
        raw.vaddr=sample.vaddr;raw.mask=sample.mask;raw.reg_offset=sample.reg_offset;
        raw.aligned_type=sample.aligned_type;raw.from_mab=sample.from_mab;
        capacity_current[sample.slot]='0;memblock_sync_pkg::vector_capacity_reject[sample.slot]='0;
        if(sample.external_miss) begin
            if(raw.rob_flag!=sample.rob_flag || raw.rob_value!=sample.rob_value ||
               !mshr_owner[sample.mshr].valid ||
               mshr_owner[sample.mshr].line_addr[47:6]!=sample.paddr[47:6]) return;
            raw.external_miss=1;raw.handled_by_mshr=1;raw.mshr_id=sample.mshr;
            raw.miss_paddr=sample.paddr;raw.mshr_generation=mshr_owner[sample.mshr].generation;
            raw.mshr_allocation_sample=mshr_owner[sample.mshr].allocation_sample;
        end else if(sample.from_mab) begin
            owner=vector_mab_live_owner;
            if(!owner.valid || !vector_mab_admitted.valid || owner!=vector_mab_admitted ||
               vector_mab_current.poisoned || vector_mab_incarnation==0 ||
               owner.raw_version!=observed_version || owner.slot!=sample.slot ||
               owner.rob_flag!=raw.rob_flag || owner.rob_value!=raw.rob_value ||
               owner.uop_idx!=raw.uop_idx || owner.pdest!=raw.pdest ||
               owner.merge_generation!=raw.generation || owner.allocation_sample!=raw.allocation_sample ||
               owner.elem_idx!=sample.elem_idx || owner.elem_inside!=sample.elem_inside ||
               owner.fullva!=sample.vaddr || sample.reg_offset!=0) begin
                revoke_load_request_observation(sample.slot,pending);return;
            end
            raw.mab_identity_valid=1;raw.mab_incarnation=vector_mab_incarnation;
        end
        pending.push_back(raw);
    endfunction

    function void invalidate_slots();
        foreach(slot_valid[i]) begin slot_valid[i]=0;capacity_current[i]='0;end
        invalidate_external_slots();
    endfunction
    // 抽象职责：在采样开始处同步观测版本及采集许可；不猜测停采期间已有槽的归属。
    function bit begin_flow_observation(input bit capture_allowed);
        memblock_sync_pkg::vector_scalar_capacity_reject='0;
        memblock_sync_pkg::vector_diag_freeze_valid=0;
        // 当前拍硬件组完整发布前立即撤销旧sample，避免跨拍复用。
        memblock_sync_pkg::vector_pre_a_hardware='0;
        normal_merge_publish_clear='0;normal_mshr_publish_clear='0;
        normal_merge_allocation_unknown=0;request_group_revoked='0;
        capacity_group_unknown=0;
        if(observed_version!=memblock_sync_pkg::vector_flow_observation_version) begin
            invalidate_slots();observed_version=memblock_sync_pkg::vector_flow_observation_version;
        end
        if(!capture_allowed) begin invalidate_slots();return 0;end
        return 1;
    endfunction
    // 抽象职责：锚点到达后发布同一次冻结采样，版本/许可失效时丢弃整拍待发事件。
    function bit publish_flow_observation(input longint unsigned captured_version,
        input bit capture_allowed,input longint unsigned sample_seq,
        ref memblock_sync_pkg::dispatch_raw_vec_flow_t pending[$],
        ref memblock_sync_pkg::dispatch_raw_vec_merge_t pending_merge[$]);
        if(captured_version!=memblock_sync_pkg::vector_flow_observation_version || !capture_allowed) begin
            invalidate_slots();return 0;
        end
        foreach(pending[i]) begin
            if(request_group_revoked[pending[i].slot] && !pending[i].invalid_observation) continue;
            pending[i].sample_seq=sample_seq;
            if(pending[i].invalid_allocation) begin
                pending[i].allocation_sample=sample_seq;
            end else if(pending[i].allocation) begin
                pending[i].allocation_sample=sample_seq;
                slot_owner[pending[i].slot]=pending[i];slot_valid[pending[i].slot]=1;
            end else if(sample_seq<=pending[i].allocation_sample) continue;
            memblock_sync_pkg::raw_vec_flow_q.push_back(pending[i]);
        end
        foreach(pending_merge[i]) begin
            pending_merge[i].sample_seq=sample_seq;
            memblock_sync_pkg::raw_vec_merge_q.push_back(pending_merge[i]);
        end
        memblock_sync_pkg::vector_merge_capture_sample=sample_seq;
        return 1;
    endfunction
    // 抽象职责：本边沿entry未知先通知已知旧owner，再执行原物理槽有效性核验。
    function void observe_load_merge_slot(input int unsigned slot,input logic allocated,rob_flag,
        input logic [7:0] rob_value,pdest,input logic [6:0] uop_idx,input bit canceled,
        ref memblock_sync_pkg::dispatch_raw_vec_flow_t pending[$]);
        // 空槽的owner payload无有效身份，不能因其X/Z锁住同拍known新ALLOC。
        // 只忽略无效payload，不清此前真实未知事件建立的组锁；旧槽仍由原入口撤资格。
        if(allocated!==1'b0 && $isunknown({allocated,rob_flag,rob_value,pdest,uop_idx}))
            revoke_load_request_observation(4'(slot),pending);
        observe_external_merge_slot(slot,allocated,rob_flag,rob_value,pdest,uop_idx,canceled);
    endfunction
    // 抽象职责：同拍核验Merge真实有效性和owner；静默失效在anchor前拒绝旧normal资格。
    function void observe_external_merge_slot(input int unsigned slot,input logic allocated,rob_flag,
        input logic [7:0] rob_value,pdest,input logic [6:0] uop_idx,input bit canceled);
                if(allocated!==1'b1 || canceled ||
                   $isunknown({allocated,rob_flag,rob_value,uop_idx,pdest})) begin
                    if(slot_valid[slot]) revoke_lane_internal_merge_pressure_for_slot(4'(slot));
                    slot_valid[slot]=0;
                end
                if(slot_valid[slot] && (slot_owner[slot].rob_flag!=rob_flag ||
                    slot_owner[slot].rob_value!=rob_value ||
                    slot_owner[slot].uop_idx!=uop_idx ||
                    slot_owner[slot].pdest!=pdest)) begin
                    revoke_lane_internal_merge_pressure_for_slot(4'(slot));
                    slot_valid[slot]=0;
                end
                if(!slot_valid[slot] || $isunknown({allocated,
                   rob_flag,rob_value,
                   uop_idx,pdest}))
                    memblock_sync_pkg::vector_diag_merge_revoked[slot]=1;
    endfunction
    task run_phase(uvm_phase phase);
        forever begin
            memblock_sync_pkg::dispatch_raw_vec_flow_t pending[$],raw_flow;
            memblock_sync_pkg::dispatch_raw_vec_merge_t pending_merge[$];
            memblock_sync_pkg::vector_external_a_t accepted_a,internal_a;
            internal_a_sample_t internal_sample;
            memblock_sync_pkg::vector_scalar_mab_observation_t scalar_mab;
            memblock_sync_pkg::vector_scalar_replay_observation_t scalar_misses[3];
            scalar_replay_sample_t scalar_replays[72];
            memblock_sync_pkg::vector_scalar_capacity_reject_t scalar_capacity;
            memblock_sync_pkg::vector_forward_store_wait_t forward_store_wait;
            memblock_sync_pkg::vector_forward_sq_t forward_sq;
            logic scalar_head_flag;
            logic [6:0] scalar_head_value;
            memblock_sync_pkg::vector_lane_blocker_t blockers[2];
            memblock_sync_pkg::vector_lane_merge_pressure_t pressure[2];
            memblock_sync_pkg::vector_lane_internal_merge_pressure_t internal_pressure[2];
            memblock_sync_pkg::vector_pre_a_hardware_t pre_a_hardware;
            longint unsigned sample_seq,captured_version;
            int unsigned flush_epoch;
            @(vif.mon_cb);
            if(!begin_flow_observation(cfg.capture_enabled && vif.rst_n===1'b1 &&
                vif.mon_cb.merge_reset===1'b0 && memblock_sync_pkg::reset_backend_done &&
                memblock_sync_pkg::dispatch_monitor_capture_en &&
                !memblock_sync_pkg::l2tlb_reset_active())) continue;
            captured_version=observed_version;flush_epoch=memblock_sync_pkg::dispatch_flush_epoch;
            // 先保存旧槽返回，随后处理本拍新分配；等待anchor期间不再读取变动的clocking字段。
            for(int unsigned slot=0;slot<16;slot++)
                observe_load_merge_slot(slot,vif.mon_cb.allocated[slot],vif.mon_cb.entry_rob_flag[slot],
                    vif.mon_cb.entry_rob_value[slot],vif.mon_cb.entry_pdest[slot],vif.mon_cb.entry_uop[slot],
                    locally_canceled(vif.mon_cb.entry_rob_flag[slot],vif.mon_cb.entry_rob_value[slot]),pending);
            capture_external_dependencies(pending,accepted_a);
            // 同拍冻结MissQueue入队侧和L1D->L2深度2 A FIFO出队头；二者可对应不同request。
            pre_a_hardware='0;
            pre_a_hardware.internal_valid=vif.mon_cb.internal_a_valid;
            pre_a_hardware.internal_ready=vif.mon_cb.internal_a_ready;
            pre_a_hardware.internal_opcode=vif.mon_cb.internal_a_opcode;
            pre_a_hardware.internal_source=vif.mon_cb.internal_a_source;
            pre_a_hardware.internal_size=vif.mon_cb.internal_a_size;
            pre_a_hardware.internal_param=vif.mon_cb.internal_a_param;
            pre_a_hardware.internal_alias=vif.mon_cb.internal_a_alias;
            pre_a_hardware.internal_address=vif.mon_cb.internal_a_address;
            pre_a_hardware.external_valid=vif.mon_cb.a_valid;
            pre_a_hardware.external_ready=vif.mon_cb.a_ready;
            pre_a_hardware.fifo_full=vif.mon_cb.a_fifo_full;
            pre_a_hardware.external_opcode=vif.mon_cb.a_opcode;
            pre_a_hardware.external_source=vif.mon_cb.a_source;
            pre_a_hardware.external_size=vif.mon_cb.a_size;
            pre_a_hardware.external_param=vif.mon_cb.a_param;
            pre_a_hardware.external_alias=vif.mon_cb.a_alias;
            pre_a_hardware.external_address=vif.mon_cb.a_address;
            pre_a_hardware.acquire_pending=vif.mon_cb.mshr_acquire_pending;
            pre_a_hardware.acquire_valid=vif.mon_cb.mshr_acquire_valid;
            internal_sample.valid=vif.mon_cb.internal_a_valid;internal_sample.ready=vif.mon_cb.internal_a_ready;
            internal_sample.opcode=vif.mon_cb.internal_a_opcode;internal_sample.source=vif.mon_cb.internal_a_source;
            internal_sample.address=vif.mon_cb.internal_a_address;
            decode_internal_a_receipt(internal_sample,internal_a);
            capture_load_request_receipts(pending);
            capture_scalar_mab_observation(scalar_mab);
            capture_scalar_replay_observation(scalar_misses,scalar_replays);
            capture_forward_store_wait(forward_store_wait,forward_sq,scalar_replays);
            scalar_head_flag=vif.mon_cb.scalar_lq_head_flag;scalar_head_value=vif.mon_cb.scalar_lq_head_value;
            capture_lane_blockers(blockers);
            capture_lane_merge_pressure(pressure);
            capture_vector_mab_observation();
            for(int unsigned lane=0;lane<3;lane++) begin
                load_feedback_sample_t sample;
                sample='0;sample.valid=vif.mon_cb.flow_valid[lane];sample.slot=vif.mon_cb.flow_slot[lane];
                sample.elem_idx=vif.mon_cb.flow_elem[lane];sample.elem_inside=vif.mon_cb.flow_inside[lane];
                sample.vaddr=vif.mon_cb.flow_vaddr[lane];sample.mask=vif.mon_cb.flow_mask[lane];
                sample.reg_offset=vif.mon_cb.flow_reg_offset[lane];sample.aligned_type=vif.mon_cb.flow_aligned[lane];
                sample.from_mab=vif.mon_cb.flow_from_mab[lane];decode_load_feedback(sample,pending);
            end
            for(int unsigned lane=0;lane<2;lane++) begin
                memblock_sync_pkg::dispatch_raw_vec_merge_t raw;
                if(vif.mon_cb.valid[lane]===1'b1) begin
                    raw='{default:'0};raw.valid=1;raw.port_id=lane;raw.cycle=$time;
                    raw.sample_flush_epoch=flush_epoch;
                    raw.rob_flag=vif.mon_cb.rob_flag[lane];raw.rob_value=vif.mon_cb.rob_value[lane];
                    raw.uop_idx=vif.mon_cb.uop_idx[lane];raw.vl=vif.mon_cb.vl[lane];
                    raw.exception_vec=vif.mon_cb.exception_vec[lane];pending_merge.push_back(raw);
                end
                begin
                    load_allocation_sample_t sample;
                    sample='0;sample.valid=vif.mon_cb.alloc_valid[lane];sample.ready=vif.mon_cb.alloc_ready[lane];
                    sample.response_valid=vif.mon_cb.alloc_resp_valid[lane];sample.slot=vif.mon_cb.alloc_slot[lane];
                    sample.rob_flag=vif.mon_cb.alloc_rob_flag[lane];sample.rob_value=vif.mon_cb.alloc_rob_value[lane];
                    sample.uop_idx=vif.mon_cb.alloc_uop[lane];sample.pdest=vif.mon_cb.alloc_pdest[lane];
                    sample.budget=vif.mon_cb.alloc_budget[lane];decode_load_allocation(sample,pending);
                end
            end
            observe_capacity_resources(vif.mon_cb.mshr_occupied,vif.mon_cb.capacity_grantfirst);
            scalar_capacity='0;
            if(capacity_full_current && (pressure[0].valid || pressure[1].valid))
                scalar_capacity=decode_scalar_capacity_reject(vif.mon_cb.capacity_pipe,
                    vif.mon_cb.scalar_capacity_s2,scalar_replays,scalar_head_flag,scalar_head_value,
                    vif.mon_cb.redirect_valid===1'b0);
            for(int unsigned pipe_id=0;pipe_id<3;pipe_id++)
                observe_capacity_reject(vif.mon_cb.capacity_pipe[pipe_id]);
            // internal ordered pressure必须在ALLOC/撤销处理后冻结，才能看到本拍撤销标志。
            capture_lane_internal_merge_pressure(internal_pressure);
            // 必须在所有本拍失效/新分配撤资格之后发布，anchor本身不能代替此完成事实。
            memblock_sync_pkg::record_normal_wait_freeze();
            memblock_sync_pkg::wait_for_l2tlb_sample_anchor($time,sample_seq);
            foreach(pending[i])
                if(pending[i].external_miss && pending[i].mshr_allocation_sample==0)
                    pending[i].mshr_allocation_sample=sample_seq;
            if(publish_flow_observation(captured_version,
                cfg.capture_enabled && memblock_sync_pkg::dispatch_monitor_capture_en &&
                vif.rst_n===1'b1 && vif.mon_cb.merge_reset===1'b0 &&
                !memblock_sync_pkg::l2tlb_reset_active(),sample_seq,pending,pending_merge)) begin
                publish_external_dependencies(sample_seq,accepted_a);
                publish_internal_a_receipt(internal_a,sample_seq);
                publish_scalar_mab_observation(scalar_mab,sample_seq);
                publish_scalar_replay_observation(sample_seq,scalar_misses,scalar_replays,scalar_head_flag,scalar_head_value);
                publish_forward_sq(forward_sq,sample_seq,observed_version);
                publish_forward_store_wait(forward_store_wait,sample_seq,observed_version);
                publish_lane_blockers(blockers,sample_seq);
                publish_lane_merge_pressure(pressure,sample_seq);
                publish_lane_internal_merge_pressure(internal_pressure,sample_seq);
                publish_vector_mab(sample_seq);
                publish_scalar_mab_lifecycle(sample_seq);
                publish_capacity_observation(sample_seq);
                publish_scalar_capacity_reject(scalar_capacity,sample_seq);
                finish_external_publication(sample_seq,pre_a_hardware);
                if(cfg.scalar_owner_reader!=null) cfg.scalar_owner_reader.note_publication(sample_seq);
            end
        end
    endtask
endclass
