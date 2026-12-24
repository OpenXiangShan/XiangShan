`ifndef RM_DCACHE_ERROR_OBSERVER_SV
`define RM_DCACHE_ERROR_OBSERVER_SV
// 仅维护真实消费的错误来源身份，不保存数据、不查tag、不预测cache命中或替换。
class rm_dcache_error_observer;
    typedef struct packed {
        bit valid;
        bit proven;
        bit [1:0] raw;
        longint unsigned token;
        longint unsigned sample;
        bit [63:0] line_addr;
    } origin_t;
    typedef struct packed {
        bit valid;
        longint unsigned token;
        bit [63:0] line_addr;
        longint unsigned accept_sample;
        longint unsigned generation;
        int unsigned fired_beats;
        int unsigned source_id;
    } transport_t;
    // 中文注释：外D接受时冻结的单beat；跨TLBuffer保存旧token，source复用不能重绑。
    // 全部opcode均入队保序；只有Grant/GrantData具有独立A响应origin。
    typedef struct packed {
        transport_t source;
        origin_t origin;
        bit [8:0] opcode;
        int unsigned source_id;
        bit keyword;
        bit [1:0] actual_raw;
        int unsigned beat;
        longint unsigned outer_sample;
    } buffered_d_t;
    // 中文注释：仅由内D.fire推进的来源；外A复用不清除旧内代次。
    // mask/sample限定真正进入MissEntry的beat，reset或采样缺口统一清除。
    typedef struct packed {
        transport_t source;
        bit [1:0] beat_mask;
        longint unsigned beat0_sample;
        longint unsigned beat1_sample;
    } delivered_t;
    typedef struct packed {
        bit valid;
        memblock_uid_t uid;
        int unsigned epoch;
        bit [8:0] rob;
        bit [7:0] lq;
    } owner_t;
    typedef struct packed {
        bit valid;
        bit proven;
        bit [1:0] raw;
        owner_t owner;
        // 当前物理执行的微操作号，由S2/S3探针op冻结；V2实际7位，9位容器高位补零。
        // 各级匹配时与完整owner共同校验。
        // fast运输沿原值搬运，普通重发重新建立，reset/release随容器清除。
        bit [8:0] uop;
        // Load每项贡献先映射再合并；总denied不能抹掉另一来源的corrupt-only hardwareError。
        bit expected_load_af;
        bit expected_load_he;
        bit is_prefetch;
        // 仅标量异常地址查询使用。记录真实末段及合并前两段的地址证据。
        bit final_split;
        bit split_address_proven;
        bit [63:0] paddr;
        bit [15:0] byte_mask;
        // 对原子：state6消费sample与其前2拍顶层CSR输入sample分开保存。
        // top输入历史是独立答案，实际atomics enable仅作交叉核对。
        longint unsigned control_input_sample;
        // 原子来源诊断：Main寄存输入、Unit接受、state6控制分别留证。
        longint unsigned main_response_sample;
        bit [7:0] atomic_proof;
        bit actual_control_enable;
        bit [1:0] actual_raw;
        origin_t atomic_slot_origin;
        origin_t atomic_refill_origin;
        longint unsigned data_sample;
        longint unsigned sample;
    } consumption_t;
    typedef struct packed {
        bit valid;
        owner_t owner;
        // S1逐拍冻结的uop，S2仅能消费前一拍同owner/uop的独立forward来源。
        bit [8:0] uop;
        origin_t direct;
        // 独立总线raw与目标架构贡献分开；异行direct也须检查流水raw运输。
        origin_t direct_bus;
        origin_t mshr;
        longint unsigned sample;
    } forward_t;
    typedef bit [63:0] owner_key_t;
    // TL source当前占用代次只在真实A接受更新；旧slot/流水引用保存独立origin版本。
    transport_t transport_by_source[int unsigned];
    // 固定深度2、非直通/非满管线；只由外D.fire入队及内D.fire出队。
    buffered_d_t buffered_d[$];
    delivered_t delivered_by_source[int unsigned];
    origin_t origin_by_version[longint unsigned];
    // 版本只被真实slot、延迟写或S0旁路引用；S1之后复制纯值来源，无需保留无限历史。
    int unsigned version_refcount[longint unsigned];
    longint unsigned committed_version[bit [31:0]];
    longint unsigned next_version;
    // 物理读口和way上界；记录容器允许16way，实际connect仅当前V2的4way。
    // 每拍只扫描固定端口/way，不扫描指令或历史来源全集。
    bit read_pending_valid[CMO_PATH_ERROR_READ_PORTS];
    bit [15:0] read_pending_idx[CMO_PATH_ERROR_READ_PORTS];
    longint unsigned read_bypass_version[CMO_PATH_ERROR_READ_PORTS][16];
    bit previous_write_valid;
    bit [15:0] previous_write_idx;
    bit [15:0] previous_write_way;
    longint unsigned previous_write_version;
    origin_t main_first_s1;
    origin_t main_s2_flag;
    origin_t main_s3_flag;
    origin_t main_s3_refill;
    // DCache将source==2的MainPipe原子响应寄存一拍后送AtomicsUnit。
    bit main_atomic_registered_valid;
    origin_t main_atomic_registered,main_atomic_registered_slot,main_atomic_registered_refill;
    origin_t hit_delay1[CMO_PATH_LOAD_PORTS];
    origin_t hit_delay2[CMO_PATH_LOAD_PORTS];
    forward_t forward_pending[CMO_PATH_LOAD_PORTS];
    // S2真实fire产生、S3消费的单项来源；空级、出队、取消或替换结束旧有效期。
    consumption_t load_s2_pending[CMO_PATH_LOAD_PORTS];
    // fast回接的两个物理位置：S3真实接受写S1，S1 fire搬至S2，S2 fire消费。
    // 每项冻结owner/uop/raw及逐来源AF/HE；合法stall保持，kill/空级/错配清除。
    // 仅本次fast执行可继承；reset全部清除，release仅清精确UID/epoch。
    consumption_t fast_s1[CMO_PATH_LOAD_PORTS];
    consumption_t fast_s2[CMO_PATH_LOAD_PORTS];
    owner_t atomic_owner;
    consumption_t atomic_response_pending;
    // 完成fact按owner索引；每个owner只保留最后成功attempt，重放不会形成终态fact。
    consumption_t load_fact_by_owner[owner_key_t];
    consumption_t atomic_fact_by_owner[owner_key_t];
    consumption_t first_split_fact_by_owner[owner_key_t];
    consumption_t split_accumulator_by_owner[owner_key_t];
    longint unsigned reset_generation;
    longint unsigned watermark;
    bit initialized;

    function new();
        initialized=0;
        next_version=1;
        watermark=0;
        clear_active();
    endfunction

    function void acquire_version(input longint unsigned version);
        if(version==0) return;
        if(!version_refcount.exists(version)) version_refcount[version]=0;
        version_refcount[version]++;
    endfunction
    function void release_version(input longint unsigned version);
        if(version==0 || !version_refcount.exists(version)) return;
        if(version_refcount[version]>1) version_refcount[version]--;
        else begin
            version_refcount.delete(version);
            origin_by_version.delete(version);
        end
    endfunction
    // 只在root完成owner全部错误比较后调用；不触碰cache slot或其它仍活跃指令的来源。
    function void release_completed_owner(input memblock_uid_t uid,input int unsigned epoch);
        load_fact_by_owner.delete(owner_key(uid,epoch));
        atomic_fact_by_owner.delete(owner_key(uid,epoch));
        first_split_fact_by_owner.delete(owner_key(uid,epoch));
        split_accumulator_by_owner.delete(owner_key(uid,epoch));
        foreach(fast_s1[p]) begin
            if(fast_s1[p].owner.uid==uid && fast_s1[p].owner.epoch==epoch) fast_s1[p]='0;
            if(fast_s2[p].owner.uid==uid && fast_s2[p].owner.epoch==epoch) fast_s2[p]='0;
            if(load_s2_pending[p].owner.uid==uid && load_s2_pending[p].owner.epoch==epoch)
                load_s2_pending[p]='0;
            if(forward_pending[p].owner.uid==uid && forward_pending[p].owner.epoch==epoch)
                forward_pending[p]='0;
        end
    endfunction

    function automatic bit [31:0] slot_key(input bit [15:0] idx,input int unsigned way);
        return {idx,16'(way)};
    endfunction
    function automatic owner_key_t owner_key(input memblock_uid_t uid,input int unsigned epoch);
        return {epoch[31:0],uid[31:0]};
    endfunction

    // reset结束物理slot/源/流水与当前owner查询索引；独立L2不可变历史保留旧generation诊断。
    function void clear_active();
        transport_by_source.delete();
        buffered_d.delete();
        delivered_by_source.delete();
        committed_version.delete();
        origin_by_version.delete();
        version_refcount.delete();
        load_fact_by_owner.delete();
        atomic_fact_by_owner.delete();
        first_split_fact_by_owner.delete();
        split_accumulator_by_owner.delete();
        previous_write_valid=0;
        previous_write_idx=0;
        previous_write_way=0;
        previous_write_version=0;
        main_first_s1='0;
        main_s2_flag='0;
        main_s3_flag='0;
        main_s3_refill='0;
        main_atomic_registered_valid=0;
        main_atomic_registered='0;
        main_atomic_registered_slot='0;
        main_atomic_registered_refill='0;
        atomic_owner='0;
        atomic_response_pending='0;
        foreach(read_pending_valid[p]) begin
            read_pending_valid[p]=0;
            read_pending_idx[p]=0;
            for(int w=0;w<16;w++) read_bypass_version[p][w]=0;
        end
        foreach(hit_delay1[p]) begin
            hit_delay1[p]='0;
            hit_delay2[p]='0;
            forward_pending[p]='0;
            load_s2_pending[p]='0;
            fast_s1[p]='0;
            fast_s2[p]='0;
        end
    endfunction

    // 只读动态身份在接受拍冻结；不会创建epoch，也不会由PA或最近一条指令猜owner。
    virtual function owner_t observe_owner(input cmo_path_probe_t event_item);
        memblock_rm_readonly_api ro;
        memblock_rm_readonly_api::status_view_t status;
        memblock_uid_t uid;
        owner_t result;
        result='0;
        ro=memblock_rm_readonly_api::get();
        if(!event_item.owner_valid || ro==null ||
            !ro.try_read_uid_by_rob_for_rm(memblock_rob_key_t'(event_item.rob),uid) ||
            !ro.read_status_for_rm(uid,status)) return result;
        if({status.rob_idx_flag,status.rob_idx_value}!=event_item.rob) return result;
        // Load完整身份必须校验当前LQ归属；原子探针不携带LQ，不应用此Load资格。
        if((event_item.kind==CMO_PATH_LOAD_FORWARD_SOURCE || event_item.kind==CMO_PATH_LOAD_S2 ||
            event_item.kind==CMO_PATH_LOAD_S3) &&
            (!status.valid || {status.lq_idx_flag,status.lq_idx_value}!=event_item.lq)) return result;
        result.valid=1;
        result.uid=uid;
        result.epoch=status.dynamic_epoch;
        result.rob=event_item.rob;
        result.lq=event_item.lq;
        return result;
    endfunction

    // 抽象职责：校验冻结身份仍属于当前执行；只读查询只作校验，绝不重绑旧贡献。
    function automatic bit same_load_owner(input owner_t frozen,input owner_t current_owner);
        return frozen.valid && current_owner.valid && frozen.uid==current_owner.uid &&
            frozen.epoch==current_owner.epoch && frozen.rob==current_owner.rob &&
            frozen.lq==current_owner.lq;
    endfunction

    // 抽象职责：证明某物理运输项与本拍探针是同一次微操作的连续来源。
    function automatic bit matches_load(input consumption_t item,input cmo_path_probe_t probe,
        input owner_t current_owner);
        return item.valid && same_load_owner(item.owner,current_owner) && item.uop==probe.op &&
            item.owner.rob==probe.rob && item.owner.lq==probe.lq;
    endfunction

    // 抽象职责：将一个独立来源映射为AF/HE后合入payload；缺证据只能降低证明资格。
    function automatic consumption_t merge_load_origin(input consumption_t item,input origin_t contribution);
        consumption_t result;
        result=item;
        result.proven&=contribution.valid && contribution.proven;
        result.raw|=contribution.raw;
        result.expected_load_af|=contribution.raw[1];
        result.expected_load_he|=contribution.raw[0]&&!contribution.raw[1];
        return result;
    endfunction

    function automatic origin_t unknown_origin(input longint unsigned sample);
        origin_t result;
        result='0;
        result.sample=sample;
        return result;
    endfunction
    function automatic origin_t clean_origin(input longint unsigned sample);
        origin_t result;
        result='0;
        result.valid=1;
        result.proven=1;
        result.sample=sample;
        return result;
    endfunction

    // 独立L2响应记录是raw期望唯一来源；实际阵列raw只用于核对。
    // MSHR/refill只允许读取当前cutoff之前真实fire的beat，并检查物理半行覆盖。
    function automatic origin_t resolve_delivered(
        input transport_t source,input bit [63:0] paddr,
        input longint unsigned cutoff,input bit require_full);
        mem_access_base_sequence::l2_response_history_t record;
        bit available;
        bit [1:0] needed;
        bit [63:0] coverage;
        origin_t result;
        result=unknown_origin(cutoff);
        if(!source.valid || cutoff==0) return result;
        if(!mem_access_base_sequence::query_l2_response_history(source.token,
                mem_access_base_sequence::mem_addr_t'(paddr),cutoff,2'b01,record,available) || !record.valid ||
                record.source_generation!=source.generation ||
                record.line_addr[47:6]!=paddr[47:6]) return result;
        coverage=0;
        if(record.beat_valid[0]) coverage|=record.beat0.byte_mask;
        if(record.beat_valid[1]) coverage|=record.beat1.byte_mask;
        if(require_full) begin
            needed=record.kind==2 ? 2'b11 : 2'b01;
            if((record.beat_valid&needed)!=needed) return result;
        end else if(!coverage[paddr[5:0]]) return result;
        result.valid=1;
        result.proven=1;
        result.token=source.token;
        result.line_addr=source.line_addr;
        // MissEntry真实raw是截至采样前所有已fire beat累积OR，不仅是数据选中的半行。
        if(record.beat_valid[0]) result.raw|={record.beat0.denied,record.beat0.corrupt};
        if(record.beat_valid[1]) result.raw|={record.beat1.denied,record.beat1.corrupt};
        return result;
    endfunction

    // direct广播使用真实valid offer，允许ready=0；期望来自独立冻结token，不能引用未来fire。
    // 关键词与已fire beat数共同确定当前物理半行，source/generation/覆盖任一不符均不proven。
    function automatic origin_t resolve_offer(
        input transport_t source,input cmo_path_probe_t offer,
        input bit [63:0] paddr,input longint unsigned sample);
        mem_access_base_sequence::l2_response_history_t record;
        bit available;
        bit high_half;
        origin_t result;
        result=unknown_origin(sample);
        if(!source.valid || !offer.valid || offer.op!=9'd5 ||
            source.fired_beats>1 ||
            !mem_access_base_sequence::query_l2_response_history(source.token,
                mem_access_base_sequence::mem_addr_t'(paddr),sample,2'b01,record,available) || !record.valid ||
            record.kind!=2 || 32'(record.source)!=offer.id ||
            record.source_generation!=source.generation ||
            record.line_addr[47:6]!=paddr[47:6] ||
            record.echo_is_keyword!=offer.qual[0]) return result;
        high_half=record.echo_is_keyword^(source.fired_beats==1);
        if(paddr[5]!=high_half) return result;
        result.valid=1;
        result.proven=1;
        result.token=source.token;
        result.line_addr=source.line_addr;
        result.raw={record.denied,record.corrupt};
        return result;
    endfunction

    // 抽象职责：外D握手时冻结独立响应事实；不以实际raw生成期望，也不查未来source。
    function automatic buffered_d_t freeze_outer_d(input cmo_path_probe_t event_item,
        input longint unsigned sample);
        buffered_d_t result;
        mem_access_base_sequence::l2_response_history_t record;
        bit available;
        bit [1:0] required;
        longint unsigned beat_sample;
        result='0;
        result.opcode=event_item.op;
        result.source_id=event_item.id;
        result.keyword=event_item.qual[0];
        result.actual_raw=event_item.raw;
        result.outer_sample=sample;
        result.origin=unknown_origin(sample);
        if(event_item.op==9'd6 || event_item.op==9'd8) return result;
        if(event_item.op!=9'd4 && event_item.op!=9'd5) begin
            fail("RM_D_BUFFER_ORIGIN",$sformatf("不支持外D opcode=%0d sample=%0d",event_item.op,sample));
            return result;
        end
        result.source=source_identity(event_item.id);
        result.beat=result.source.fired_beats;
        required=result.beat==0 ? 2'b01 : 2'b10;
        if(!result.source.valid || result.beat>(event_item.op==9'd5 ? 1 : 0) ||
            !mem_access_base_sequence::query_l2_response_history(result.source.token,
                mem_access_base_sequence::mem_addr_t'(result.source.line_addr),sample,required,record,available) ||
            !record.valid || !available || record.source_generation!=result.source.generation ||
            32'(record.source)!=event_item.id || record.echo_is_keyword!=result.keyword ||
            record.kind!=(event_item.op==9'd5 ? 2 : 1)) begin
            fail("RM_D_BUFFER_ORIGIN",$sformatf("外D独立身份/beat缺失 source=%0d token=%0d beat=%0d sample=%0d",
                event_item.id,result.source.token,result.beat,sample));
            return result;
        end
        beat_sample=result.beat==0 ? record.beat0.sample : record.beat1.sample;
        if(beat_sample!=sample) begin
            fail("RM_D_BUFFER_ORIGIN","外D握手sample与独立响应记录不同");
            return result;
        end
        result.origin=clean_origin(sample);
        result.origin.token=result.source.token;
        result.origin.line_addr=result.source.line_addr;
        result.origin.raw=result.beat==0 ? {record.beat0.denied,record.beat0.corrupt} :
                                        {record.beat1.denied,record.beat1.corrupt};
        check_raw("TLBuffer.outerD",result.origin,event_item.raw);
        // raw不同仍保留独立答案，同时取消证明，不能让后续目标排除掩盖总线错误。
        if(result.origin.raw!=event_item.raw) result.origin.proven=0;
        return result;
    endfunction

    // 抽象职责：证明内D就是旧队首；ready为0时同样核验，禁止空队列同拍直通。
    function bit validate_inner_offer(input cmo_path_probe_t offer,input longint unsigned sample);
        buffered_d_t head;
        if(offer.valid!=(buffered_d.size()!=0)) begin
            fail("RM_D_BUFFER_ORDER",$sformatf("内D valid=%0d 旧队列=%0d sample=%0d",
                offer.valid,buffered_d.size(),sample));
            return 0;
        end
        if(!offer.valid) return 0;
        head=buffered_d[0];
        if(offer.id!=head.source_id || offer.op!=head.opcode || offer.qual[0]!=head.keyword ||
            offer.raw!=head.actual_raw) begin
            fail("RM_D_BUFFER_ORDER",$sformatf("内D与冻结队首身份/raw不符 source=%0d/%0d opcode=%0d/%0d sample=%0d",
                offer.id,head.source_id,offer.op,head.opcode,sample));
            return 0;
        end
        if(head.opcode==9'd4 || head.opcode==9'd5)
            check_raw("TLBuffer.innerD",head.origin,offer.raw);
        return 1;
    endfunction

    // 抽象职责：从已证明内offer获取Load贡献；异行只能排除架构贡献，不能省略总线raw核验。
    function automatic origin_t resolve_buffer_offer(input buffered_d_t head,
        input cmo_path_probe_t offer,input bit [63:0] paddr,input longint unsigned sample);
        origin_t result;
        bit high_half;
        result=unknown_origin(sample);
        if(!offer.valid || head.opcode!=9'd5 || offer.op!=head.opcode ||
            offer.id!=head.source_id || offer.qual[0]!=head.keyword ||
            offer.raw!=head.actual_raw || !head.origin.valid || !head.origin.proven) return result;
        high_half=head.keyword^(head.beat==1);
        if(paddr[5]!=high_half) return result;
        result=head.origin;
        result.sample=sample;
        if(head.source.line_addr[47:6]!=paddr[47:6]) result.raw=0;
        return result;
    endfunction

    // 抽象职责：仅合并内侧已消费的独立beat，外侧未来beat不能提前成为MSHR/refill答案。
    // 旧resolve_delivered保留单元接口合同；生产读端统一调用本函数。
    function automatic origin_t resolve_internal_delivered(input int unsigned source_id,
        input bit [63:0] paddr,input longint unsigned cutoff,input bit require_full);
        delivered_t delivered;
        mem_access_base_sequence::l2_response_history_t record;
        origin_t result;
        bit available;
        bit [1:0] mask,needed;
        bit [63:0] coverage;
        result=unknown_origin(cutoff);
        if(!delivered_by_source.exists(source_id) || cutoff==0) return result;
        delivered=delivered_by_source[source_id];
        if(!delivered.source.valid ||
            !mem_access_base_sequence::query_l2_response_history(delivered.source.token,
                mem_access_base_sequence::mem_addr_t'(paddr),cutoff,2'b01,record,available) ||
            !record.valid || record.source_generation!=delivered.source.generation ||
            32'(record.source)!=source_id || record.line_addr[47:6]!=paddr[47:6]) return result;
        mask=record.beat_valid&delivered.beat_mask;
        if(delivered.beat0_sample>cutoff) mask[0]=0;
        if(delivered.beat1_sample>cutoff) mask[1]=0;
        coverage=0;
        if(mask[0]) coverage|=record.beat0.byte_mask;
        if(mask[1]) coverage|=record.beat1.byte_mask;
        needed=record.kind==2 ? 2'b11 : 2'b01;
        if(require_full ? (mask&needed)!=needed : !coverage[paddr[5:0]]) return result;
        result=clean_origin(cutoff);
        result.token=delivered.source.token;
        result.line_addr=delivered.source.line_addr;
        if(mask[0]) result.raw|={record.beat0.denied,record.beat0.corrupt};
        if(mask[1]) result.raw|={record.beat1.denied,record.beat1.corrupt};
        return result;
    endfunction

    // 抽象职责：内D真实握手后记录内部已消费代次；非Grant只完成保序，不制造Load来源。
    function void record_inner_delivery(input buffered_d_t head,input longint unsigned sample);
        delivered_t delivered;
        if(head.opcode!=9'd4 && head.opcode!=9'd5) return;
        if(!head.origin.valid || !head.origin.proven) return;
        delivered='0;
        if(delivered_by_source.exists(head.source_id) &&
            delivered_by_source[head.source_id].source.token==head.source.token &&
            delivered_by_source[head.source_id].source.generation==head.source.generation)
            delivered=delivered_by_source[head.source_id];
        delivered.source=head.source;
        delivered.beat_mask[head.beat]=1;
        if(head.beat==0) delivered.beat0_sample=sample;
        else delivered.beat1_sample=sample;
        delivered_by_source[head.source_id]=delivered;
    endfunction

    // 抽象职责：逐beat核对真实L1预取响应；不创建UID，不等待软件预取WB或补造请求。
    function bit validate_prefetch_grant(input transport_t source,
        input cmo_path_probe_t event_item,input longint unsigned sample);
        mem_access_base_sequence::l2_response_history_t response;
        bit available;
        bit [1:0] required_beats,expected_raw;
        longint unsigned expected_sample;
        if(!source.valid || event_item.op!=9'd5) return 0;
        // 底座要求非零beat mask；首次01只取record元信息，不以available决定当前beat。
        if(!mem_access_base_sequence::query_l2_response_history(source.token,
            mem_access_base_sequence::mem_addr_t'(source.line_addr),sample,2'b01,response,available) ||
            !response.valid) begin
            return 0;
        end
        if(response.req_source!=MEMBLOCK_REQ_L1_PREFETCH) return 1;
        required_beats=source.fired_beats==0 ? 2'b01 : 2'b10;
        if(source.fired_beats>1 || response.kind!=2 ||
            response.source_generation!=source.generation || 32'(response.source)!=event_item.id ||
            !mem_access_base_sequence::query_l2_response_history(source.token,
                mem_access_base_sequence::mem_addr_t'(source.line_addr),sample,required_beats,response,available) ||
            !available) begin
            return 0;
        end
        expected_raw=source.fired_beats==0 ? {response.beat0.denied,response.beat0.corrupt} :
                                            {response.beat1.denied,response.beat1.corrupt};
        expected_sample=source.fired_beats==0 ? response.beat0.sample : response.beat1.sample;
        if(expected_sample!=sample || expected_raw!=event_item.raw) return 0;
        `uvm_info("RM_PREFETCH_GRANT",$sformatf(
            "token=%0d source=%0d generation=%0d beat=%0d sample=%0d raw=%0b 独立预取响应比较PASS",
            source.token,event_item.id,source.generation,source.fired_beats,sample,expected_raw),UVM_HIGH)
        return 1;
    endfunction

    // 抽象职责：复用Load终态身份，证明当前软件预取资格；不将数据错误映射成架构异常。
    function bit query_prefetch(input memblock_uid_t uid,input int unsigned epoch,
        input bit [8:0] rob,input bit [7:0] lq,input longint unsigned access_sample,
        output bit proven,output string detail);
        bit [1:0] raw;
        longint unsigned control_sample;
        owner_key_t key;
        if(!query(uid,epoch,rob,lq,access_sample,0,raw,control_sample,proven,detail)) return 0;
        key=owner_key(uid,epoch);
        if(!proven) return 1;
        if(!load_fact_by_owner.exists(key) || !load_fact_by_owner[key].is_prefetch ||
            load_fact_by_owner[key].expected_load_af || load_fact_by_owner[key].expected_load_he) begin
            proven=0;detail="软件预取终态的prefetch资格或错误抑制不一致";
        end
        return 1;
    endfunction

    static function bit prefetch_suppression_matches(input bit [23:0] actual_exception);
        return !actual_exception[5] && !actual_exception[19];
    endfunction

    // 非UVM component使用package报告入口，避免宏隐式引用不存在的this.uvm_report_*。
    virtual function void fail(input string report_id,input string detail);
        uvm_pkg::uvm_report_error(report_id,detail,UVM_NONE);
    endfunction

    // 同拍producer调度顺序不改变身份：A接受先登记sample，延后消费时按不可变accept key补齐token。
    function automatic transport_t source_identity(input int unsigned source_id);
        transport_t result;
        longint unsigned token;
        mem_access_base_sequence::l2_response_history_t response;
        bit available;
        result='0;
        if(!transport_by_source.exists(source_id)) return result;
        result=transport_by_source[source_id];
        if(!result.valid && result.accept_sample!=0 &&
            mem_access_base_sequence::find_l2_response_at_accept(result.accept_sample,
                10'(source_id),0,token) &&
            mem_access_base_sequence::query_l2_response_history(token,mem_access_base_sequence::mem_addr_t'(result.line_addr),
                result.accept_sample,2'b01,response,available) && response.valid) begin
            result.valid=1;
            result.token=token;
            result.generation=response.source_generation;
            transport_by_source[source_id]=result;
        end
        return result;
    endfunction

    // MemBlock将顶层csrCtrl延迟2拍后送AtomicsUnit；state6门控消费对应sample-2的独立输入。
    // actual_enable只用于检查连接/延迟，不能替代顶层monitor采集的期望值。
    function bit resolve_atomic_control(input longint unsigned latch_sample,
        input bit actual_enable,output longint unsigned input_sample);
        memblock_sync_pkg::memblock_cache_error_control_t control;
        input_sample=0;
        if(latch_sample<=2) return 0;
        input_sample=latch_sample-2;
        if(!memblock_sync_pkg::read_cache_error_control(input_sample,control) || !control.valid)
            return 0;
        if(control.enable!=actual_enable) begin
            fail("RM_ATOMIC_CSR_DELAY",$sformatf(
                "state6 sample=%0d top_input_sample=%0d expected_enable=%0d actual_enable=%0d",
                latch_sample,input_sample,control.enable,actual_enable));
            return 0;
        end
        return 1;
    endfunction

    function void check_raw(input string point,input origin_t expected,input bit [1:0] actual);
        if(expected.proven && expected.raw!=actual)
            fail("RM_D_ERROR_RAW",$sformatf("%s token=%0d sample=%0d expected=%b actual=%b",
                point,expected.token,expected.sample,expected.raw,actual));
    endfunction

    // 真实S1 hit-way选择S0各way已锁存旁路；无旁路时读取当前已提交slot版本。
    // MainPipe调用者仅在首S1拍保存此结果，LoadPipe固定流水在每次S1消费时选择。
    function automatic origin_t select_read_origin(
        input int unsigned port,input bit [15:0] way_mask,input longint unsigned sample);
        origin_t result;
        longint unsigned version;
        result=clean_origin(sample);
        if(way_mask==0) return result;
        if(port>=CMO_PATH_ERROR_READ_PORTS || !read_pending_valid[port] || !$onehot(way_mask))
            return unknown_origin(sample);
        for(int w=0;w<16;w++) if(way_mask[w]) begin
            version=read_bypass_version[port][w];
            if(version==0 && committed_version.exists(slot_key(read_pending_idx[port],w)))
                version=committed_version[slot_key(read_pending_idx[port],w)];
            if(version==0 || !origin_by_version.exists(version)) return unknown_origin(sample);
            result=origin_by_version[version];
            result.sample=sample;
        end
        return result;
    endfunction

    virtual function bit split_fault_overrides_replay(input cmo_path_probe_t probe,
        input consumption_t source, input longint unsigned sample);
        return 0;
    endfunction

    // 抽象职责：按全局sample消费一份内部被动批次，冻结独立来源并发布owner-bound终态事实。
    // 每阶段先读取本拍前状态，再更新下一拍状态；不依赖events入队顺序。
    function void observe_batch(input cmo_path_agent_xaction tr);
        cmo_path_probe_t event_item;
        cmo_path_probe_t offer;
        buffered_d_t outer_item,popped_item;
        bit inner_matches;
        int unsigned old_buffer_size;
        origin_t current_write;
        longint unsigned current_write_version;
        bit current_write_valid;
        bit [15:0] current_write_idx,current_write_way;
        origin_t next_hit[CMO_PATH_LOAD_PORTS];
        origin_t main_atomic_expected,main_atomic_slot,main_atomic_refill;
        bit has_main_atomic;
        transport_t source;
        forward_t next_forward[CMO_PATH_LOAD_PORTS];
        consumption_t next_load_s2[CMO_PATH_LOAD_PORTS];
        consumption_t next_fast_s1[CMO_PATH_LOAD_PORTS],next_fast_s2[CMO_PATH_LOAD_PORTS];
        cmo_path_probe_t s1_event[CMO_PATH_LOAD_PORTS],s2_event[CMO_PATH_LOAD_PORTS];
        owner_t s1_owner[CMO_PATH_LOAD_PORTS],s2_owner[CMO_PATH_LOAD_PORTS],s3_owner[CMO_PATH_LOAD_PORTS];
        consumption_t combined,base;
        bit forward_matches,completed,cacheable_split,split_fault;
        owner_t owner;
        origin_t selected;
        consumption_t accumulated;
        owner_key_t split_key;
        origin_t refill;
        origin_t next_main_s2;
        bit next_main_s2_valid;
        origin_t next_main_s3_flag,next_main_s3_refill;
        bit next_main_s3_valid;
        bit [1:0] selected_actual;
        longint unsigned token;
        mem_access_base_sequence::l2_response_history_t response;
        bit available;
        if(tr==null) return;
        if(!initialized || tr.reset_generation!=reset_generation || tr.reset_active) begin
            clear_active();
            reset_generation=tr.reset_generation;
            initialized=1;
            watermark=0;
            if(tr.reset_active) begin watermark=tr.sample_seq; return; end
        end
        if(tr.sample_seq<=watermark) return;
        // 缺整批证据不能证明跨缺口运输；这与完整空批次表示物理空级不同。
        // 不按固定拍数淘汰合法stall，只在采样链本身中断时撤销旧来源。
        if(watermark!=0 && tr.sample_seq!=watermark+1) begin
            fail("RM_D_BUFFER_SAMPLE_GAP",$sformatf("来源采样缺口 previous=%0d current=%0d",watermark,tr.sample_seq));
            clear_active();
            foreach(fast_s1[p]) begin
                fast_s1[p]='0;
                fast_s2[p]='0;
                load_s2_pending[p]='0;
                forward_pending[p]='0;
                hit_delay1[p]=unknown_origin(tr.sample_seq);
                hit_delay2[p]=unknown_origin(tr.sample_seq);
            end
        end
        offer='0;
        current_write='0;
        current_write_valid=0;
        current_write_version=0;
        current_write_idx=0;
        current_write_way=0;
        has_main_atomic=0;
        main_atomic_expected='0;
        main_atomic_slot='0;
        main_atomic_refill='0;
        next_main_s2_valid=0;
        next_main_s3_valid=0;
        next_main_s2='0;
        next_main_s3_flag='0;
        next_main_s3_refill='0;
        foreach(next_hit[p]) begin
            next_hit[p]=clean_origin(tr.sample_seq);
            next_forward[p]='0;
            next_load_s2[p]='0;
            next_fast_s1[p]='0;
            next_fast_s2[p]='0;
            s1_event[p]='0;s2_event[p]='0;
            s1_owner[p]='0;s2_owner[p]='0;s3_owner[p]='0;
        end
        // 每拍仅扫描固定探针集合，冻结本拍只读身份；后续各级一律读取旧运输项。
        foreach(tr.events[e]) begin
            event_item=tr.events[e];
            if(event_item.valid && int'(event_item.port_id)<CMO_PATH_LOAD_PORTS) begin
                case(event_item.kind)
                    CMO_PATH_LOAD_FORWARD_SOURCE: begin
                        s1_event[int'(event_item.port_id)]=event_item;
                        s1_owner[int'(event_item.port_id)]=observe_owner(event_item);
                    end
                    CMO_PATH_LOAD_S2: begin
                        s2_event[int'(event_item.port_id)]=event_item;
                        s2_owner[int'(event_item.port_id)]=observe_owner(event_item);
                    end
                    CMO_PATH_LOAD_S3: begin
                        s3_owner[int'(event_item.port_id)]=observe_owner(event_item);
                    end
                    default: begin end
                endcase
            end
        end
        // 内D只与本拍开始时旧队首比较；所有旧读端完成之前不得pop或接纳新外A。
        foreach(tr.events[e]) if(tr.events[e].kind==CMO_PATH_DCACHE_TL_D_OFFER)
            offer=tr.events[e];
        old_buffer_size=buffered_d.size();
        inner_matches=validate_inner_offer(offer,tr.sample_seq);
        // 先建立当前写版本，供同拍S0旁路引用；expected由已冻结S3来源提供。
        foreach(tr.events[e]) begin
            event_item=tr.events[e];
            if(event_item.kind==CMO_PATH_ERROR_ARRAY_WRITE) begin
                current_write=main_s3_refill;
                current_write.sample=tr.sample_seq;
                if(!event_item.state[0] || !current_write.valid ||
                    current_write.line_addr[47:6]!=event_item.addr[47:6])
                    current_write=unknown_origin(tr.sample_seq);
                if(current_write.proven &&
                    (!mem_access_base_sequence::query_l2_response_history(current_write.token,
                        mem_access_base_sequence::mem_addr_t'(event_item.addr),tr.sample_seq,2'b01,response,available) ||
                     !response.valid || 32'(response.source)!=event_item.id))
                    current_write=unknown_origin(tr.sample_seq);
                if(!current_write.proven) begin
                    source=source_identity(event_item.id);
                    fail("RM_D_ERROR_ORIGIN",$sformatf(
                        "errorArray写缺少独立refill来源 sample=%0d miss_id=%0d addr=0x%0h miss=%0d s3_origin(valid/proven/token/line/sample)=%0d/%0d/%0d/0x%0h/%0d transport(valid/token/accept/generation/beats)=%0d/%0d/%0d/%0d/%0d",
                        tr.sample_seq,event_item.id,event_item.addr,event_item.state[0],
                        main_s3_refill.valid,main_s3_refill.proven,main_s3_refill.token,
                        main_s3_refill.line_addr,main_s3_refill.sample,
                        source.valid,source.token,source.accept_sample,source.generation,source.fired_beats));
                end
                check_raw("errorArray.write",current_write,event_item.raw);
                current_write_valid=1;
                current_write_version=next_version++;
                origin_by_version[current_write_version]=current_write;
                current_write_idx=event_item.idx;
                current_write_way=event_item.way;
            end
        end
        // S1读、MainPipe流水与原子最终响应先取旧的已冻结状态。
        foreach(tr.events[e]) begin
            event_item=tr.events[e];
            case(event_item.kind)
                CMO_PATH_LOAD_PIPE_HIT: if(int'(event_item.port_id)<CMO_PATH_LOAD_PORTS) begin
                    selected=select_read_origin(int'(event_item.port_id),event_item.way,tr.sample_seq);
                    if(event_item.qual[0]) selected=clean_origin(tr.sample_seq);
                    next_hit[int'(event_item.port_id)]=selected;
                    selected_actual=0;
                    for(int w=0;w<16;w++) if(event_item.way[w])
                        selected_actual|=event_item.actual_by_way[w*2+:2];
                    if(!event_item.qual[0]) check_raw("LoadPipe.S1",selected,selected_actual);
                end
                CMO_PATH_MAIN_PIPE_S1: begin
                    selected=main_first_s1;
                    if(event_item.qual[0]) begin
                        selected=select_read_origin(CMO_PATH_LOAD_PORTS,event_item.way,tr.sample_seq);
                        main_first_s1=selected;
                        selected_actual=0;
                        for(int w=0;w<16;w++) if(event_item.way[w])
                            selected_actual|=event_item.actual_by_way[w*2+:2];
                        check_raw("MainPipe.firstS1",selected,selected_actual);
                    end
                    if(event_item.qual[1]) begin next_main_s2=selected; next_main_s2_valid=1; end
                end
                CMO_PATH_MAIN_PIPE_S2: if(event_item.qual[0]) begin
                    next_main_s3_flag=main_s2_flag;
                    next_main_s3_refill=clean_origin(tr.sample_seq);
                    check_raw("MainPipe.S2.flag",main_s2_flag,event_item.raw);
                    next_main_s3_valid=1;
                end
                CMO_PATH_MAIN_ATOMIC_RESPONSE: if(event_item.aux==2 && !event_item.state[2]) begin
                    if(event_item.state[1]!=event_item.state[0])
                        fail("RM_D_ERROR_ORIGIN","原子最终响应ack_miss_queue与真实s3_req.miss不一致");
                    main_atomic_expected=main_s3_flag;
                    main_atomic_slot=main_s3_flag;
                    main_atomic_refill=main_s3_refill;
                    main_atomic_expected.sample=tr.sample_seq;
                    if(event_item.state[0]) begin
                        main_atomic_expected.proven&=main_s3_refill.proven;
                        main_atomic_expected.raw|=main_s3_refill.raw;
                        check_raw("MainPipe.atomic.refill",main_s3_refill,event_item.raw);
                    end else if(event_item.raw!=0)
                        fail("RM_D_ERROR_RAW","non-refill atomic携带非零refill错误贡献");
                    check_raw("MainPipe.atomic.slot",main_s3_flag,event_item.raw_extra);
                    has_main_atomic=1;
                end
                default: begin end
            endcase
        end
        // S2 refill身份在source下一次重用前冻结，随后作为S3 error写及原子refill来源。
        foreach(tr.events[e]) begin
            event_item=tr.events[e];
            if(event_item.kind==CMO_PATH_MAIN_PIPE_REFILL && event_item.qual[0]) begin
                refill=unknown_origin(tr.sample_seq);
                refill=resolve_internal_delivered(event_item.id,event_item.addr,tr.sample_seq,1'b1);
                check_raw("MainPipe.refill",refill,event_item.raw);
                next_main_s3_refill=refill;
            end
        end
        // S1 forward每拍冻结真实source与此拍之前已送达范围；不会在S2查询后来复用的source。
        foreach(tr.events[e]) begin
            event_item=tr.events[e];
            if(event_item.kind==CMO_PATH_LOAD_FORWARD_SOURCE && int'(event_item.port_id)<CMO_PATH_LOAD_PORTS) begin
                next_forward[int'(event_item.port_id)].valid=1;
                next_forward[int'(event_item.port_id)].owner=s1_owner[int'(event_item.port_id)];
                next_forward[int'(event_item.port_id)].uop=event_item.op;
                next_forward[int'(event_item.port_id)].sample=tr.sample_seq;
                next_forward[int'(event_item.port_id)].direct=unknown_origin(tr.sample_seq);
                next_forward[int'(event_item.port_id)].mshr=unknown_origin(tr.sample_seq);
                next_forward[int'(event_item.port_id)].mshr=resolve_internal_delivered(event_item.id,
                    event_item.addr,tr.sample_seq-1,1'b0);
                if(event_item.qual[0] && event_item.qual[1] && event_item.aux==event_item.id &&
                    inner_matches && offer.valid && offer.id==event_item.aux)
                    begin
                        next_forward[int'(event_item.port_id)].direct=resolve_buffer_offer(buffered_d[0],offer,
                            event_item.addr,tr.sample_seq);
                        next_forward[int'(event_item.port_id)].direct_bus=buffered_d[0].origin;
                    end
            end
        end
        // 抽象职责：S2消费旧fast项并合并本拍有效forward贡献；S1再把旧项推进到空出的S2。
        // 优先级为S2清旧、S1入队、下方S3入队；stall仅保留同身份同uop的fast项。
        foreach(next_fast_s2[p]) begin
            event_item=s2_event[p];
            owner=s2_owner[p];
            if(event_item.valid && event_item.qual[7] &&
                matches_load(fast_s2[p],event_item,owner) && !event_item.qual[5] && !event_item.qual[6])
                next_fast_s2[p]=fast_s2[p];
            if(event_item.valid && event_item.qual[5] && !event_item.qual[6]) begin
                combined='0;
                combined.valid=1;
                combined.proven=owner.valid;
                combined.owner=owner;
                combined.uop=event_item.op;
                if(event_item.qual[7]) begin
                    if(matches_load(fast_s2[p],event_item,owner)) combined=fast_s2[p];
                    else combined.proven=0;
                end
                combined.sample=tr.sample_seq;
                combined.data_sample=tr.sample_seq;
                combined.is_prefetch=!event_item.qual[3];
                combined.paddr=event_item.addr;
                combined.byte_mask=event_item.mask[15:0];
                // forward是前一拍S1每拍冻结的来源，不能借fast停顿项的资格证明新增贡献。
                forward_matches=forward_pending[p].valid &&
                    forward_pending[p].sample+1==tr.sample_seq &&
                    same_load_owner(forward_pending[p].owner,owner) &&
                    forward_pending[p].uop==event_item.op;
                if(event_item.qual[2]&&event_item.qual[3]&&event_item.qual[4]) begin
                    if(event_item.qual[0]) begin
                        selected=forward_matches ? forward_pending[p].direct : unknown_origin(tr.sample_seq);
                        combined=merge_load_origin(combined,selected);
                        // 架构贡献可能因异行被排除，实际流水raw始终与独立总线答案比较。
                        check_raw("Load.S2.direct",forward_matches && forward_pending[p].direct_bus.valid ?
                            forward_pending[p].direct_bus : selected,event_item.raw);
                    end
                    if(event_item.qual[1]) begin
                        selected=forward_matches ? forward_pending[p].mshr : unknown_origin(tr.sample_seq);
                        combined=merge_load_origin(combined,selected);
                        check_raw("Load.S2.mshr",selected,event_item.raw_extra);
                    end
                end
                next_load_s2[p]=combined;
            end
        end
        foreach(next_fast_s1[p]) begin
            event_item=s1_event[p];
            owner=s1_owner[p];
            if(event_item.valid && !event_item.qual[4]) begin
                if(event_item.qual[3]) begin
                    // 出队默认清S1；普通S1推进必须覆盖为无fast项。
                    next_fast_s2[p]='0;
                    if(event_item.qual[5]) begin
                        combined='0;
                        combined.valid=1;
                        combined.owner=owner;
                        combined.uop=event_item.op;
                        if(matches_load(fast_s1[p],event_item,owner)) combined=fast_s1[p];
                        combined.sample=tr.sample_seq;
                        next_fast_s2[p]=combined;
                    end
                end else if(event_item.qual[5] && matches_load(fast_s1[p],event_item,owner))
                    next_fast_s1[p]=fast_s1[p];
            end
        end
        // 最终S3有效输出建立可查询事实；owner保留在S2接受时的epoch，不从最终exception倒推。
        foreach(tr.events[e]) begin
            event_item=tr.events[e];
            case(event_item.kind)
                CMO_PATH_LOAD_S3: if(int'(event_item.port_id)<CMO_PATH_LOAD_PORTS) begin
                    owner=s3_owner[int'(event_item.port_id)];
                    base='0;
                    base.valid=1;
                    base.owner=owner;
                    base.uop=event_item.op;
                    if(matches_load(load_s2_pending[int'(event_item.port_id)],event_item,owner))
                        base=load_s2_pending[int'(event_item.port_id)];
                    // 实际S3停顿时保留旧来源；出队/取消/空级清旧，新S2入队始终优先。
                    cacheable_split=event_item.qual[6]&&event_item.qual[7]&&event_item.qual[9];
                    split_fault=0;
                    combined=base;
                    if(cacheable_split && !event_item.qual[8] && !event_item.qual[13] &&
                        event_item.qual[0] && event_item.qual[1] && event_item.qual[2] &&
                        base.proven && base.paddr==event_item.addr && base.byte_mask==event_item.mask[15:0] &&
                        (!event_item.qual[5] || base.data_sample+1==tr.sample_seq)) begin
                        selected=event_item.qual[5] ? hit_delay2[int'(event_item.port_id)] : clean_origin(tr.sample_seq);
                        combined=merge_load_origin(base,selected);
                        split_fault=split_fault_overrides_replay(event_item,combined,tr.sample_seq);
                    end
                    completed=(event_item.qual[3]&&event_item.qual[4]) ||
                        (cacheable_split && (event_item.qual[8] || split_fault));
                    if(!event_item.qual[12] && !event_item.qual[13] && !completed && !event_item.qual[11] &&
                        matches_load(load_s2_pending[int'(event_item.port_id)],event_item,owner) &&
                        !next_load_s2[int'(event_item.port_id)].valid)
                        next_load_s2[int'(event_item.port_id)]=base;
                    // fast仅运输s3_in的base；延迟hit属于最终输出，不能污染fast payload或其proven。
                    // 真实S0接受优先于旧级取消，新项是否取消由随后真实S1 kill决定。
                    if(event_item.qual[11]) begin
                        base.sample=tr.sample_seq;
                        next_fast_s1[int'(event_item.port_id)]=base;
                    end
                    if(event_item.qual[13] || !completed) continue;
                    if(!split_fault) combined=base;
                    if(event_item.qual[0]&&event_item.qual[1]&&event_item.qual[2]) begin
                        selected=event_item.qual[5] ? hit_delay2[int'(event_item.port_id)] : clean_origin(tr.sample_seq);
                        if(!split_fault) combined=merge_load_origin(combined,selected);
                        check_raw("Load.S3.hit",selected,event_item.raw);
                    end
                    combined.valid=1;
                    combined.is_prefetch=!event_item.qual[1];
                    combined.sample=tr.sample_seq;
                    combined.paddr=event_item.addr;
                    combined.byte_mask=event_item.mask[15:0];
                    if(combined.owner.valid) begin
                        if(cacheable_split && (event_item.qual[8] || split_fault)) begin
                            split_key=owner_key(combined.owner.uid,combined.owner.epoch);
                            combined.final_split=event_item.qual[10];
                            combined.split_address_proven=base.proven && base.paddr==event_item.addr &&
                                base.byte_mask==event_item.mask[15:0] && event_item.qual[0] &&
                                event_item.qual[1] && event_item.qual[2];
                            // 首段与后段消费事实分别由真实mabuf返回驱动，未发出的段不会被模型补造。
                            if(!event_item.qual[10]) begin
                                first_split_fact_by_owner[split_key]=combined;
                                split_accumulator_by_owner[split_key]=combined;
                            end else begin
                                if(split_accumulator_by_owner.exists(split_key) && (!split_fault ||
                                    (first_split_fact_by_owner.exists(split_key) &&
                                     split_accumulator_by_owner[split_key]==first_split_fact_by_owner[split_key] &&
                                     !split_accumulator_by_owner[split_key].expected_load_af &&
                                     !split_accumulator_by_owner[split_key].expected_load_he &&
                                     split_accumulator_by_owner[split_key].sample < combined.sample))) begin
                                    accumulated=split_accumulator_by_owner[split_key];
                                    // 首段须已成功，合并后的异常才可唯一归于本次末段。
                                    combined.split_address_proven &= !accumulated.final_split &&
                                        accumulated.split_address_proven &&
                                        !accumulated.expected_load_af && !accumulated.expected_load_he &&
                                        (combined.expected_load_af || combined.expected_load_he);
                                    combined.proven&=accumulated.proven;
                                    combined.raw|=accumulated.raw;
                                    combined.expected_load_af|=accumulated.expected_load_af;
                                    combined.expected_load_he|=accumulated.expected_load_he;
                                end else combined.proven=0;
                                split_accumulator_by_owner[split_key]=combined;
                            end
                            if(event_item.qual[10] || combined.expected_load_af || combined.expected_load_he)
                                load_fact_by_owner[split_key]=combined;
                        end else load_fact_by_owner[owner_key(combined.owner.uid,combined.owner.epoch)]=combined;
                    end
                end
                CMO_PATH_ATOMIC_REQUEST: atomic_owner=observe_owner(event_item);
                CMO_PATH_ATOMIC_RESPONSE: if(!event_item.state[0]&&!event_item.state[1]) begin
                    combined='0;
                    combined.valid=1;
                    combined.owner=atomic_owner;
                    combined.sample=tr.sample_seq;
                    combined.main_response_sample=main_atomic_registered.sample;
                    combined.atomic_proof[0]=main_atomic_registered_valid;
                    combined.atomic_proof[1]=main_atomic_registered.proven;
                    combined.atomic_proof[2]=main_atomic_registered.sample+1==tr.sample_seq;
                    combined.atomic_proof[3]=atomic_owner.valid && atomic_owner.rob==event_item.rob;
                    combined.proven=&combined.atomic_proof[3:0];
                    combined.raw=main_atomic_registered.raw;
                    combined.actual_raw=event_item.raw;
                    combined.atomic_slot_origin=main_atomic_registered_slot;
                    combined.atomic_refill_origin=main_atomic_registered_refill;
                    if(main_atomic_registered_valid && combined.atomic_proof[2])
                        check_raw("AtomicsUnit.final",main_atomic_registered,event_item.raw);
                    atomic_response_pending=combined;
                end
                CMO_PATH_ATOMIC_LATCH_CONTROL: begin
                    combined=atomic_response_pending;
                    combined.atomic_proof[4]=combined.valid && combined.owner.valid &&
                        combined.owner.rob==event_item.rob && combined.sample+1==tr.sample_seq;
                    combined.sample=tr.sample_seq;
                    combined.atomic_proof[5]=resolve_atomic_control(tr.sample_seq,event_item.qual[0],
                        combined.control_input_sample);
                    combined.actual_control_enable=event_item.qual[0];
                    combined.actual_raw=event_item.raw;
                    combined.proven&=combined.atomic_proof[4] && combined.atomic_proof[5];
                    selected=clean_origin(tr.sample_seq);
                    selected.proven=combined.proven;
                    selected.raw=combined.raw;
                    check_raw("AtomicsUnit.latch",selected,event_item.raw);
                    if(combined.owner.valid)
                        atomic_fact_by_owner[owner_key(combined.owner.uid,combined.owner.epoch)]=combined;
                    atomic_response_pending='0;
                end
                default: begin end
            endcase
        end
        // 本拍S1读取完成后再提交前拍延迟写；S0当前/上一拍写旁路优先于array版本。
        if(previous_write_valid)
            for(int w=0;w<16;w++) if(previous_write_way[w]) begin
                if(committed_version.exists(slot_key(previous_write_idx,w)))
                    release_version(committed_version[slot_key(previous_write_idx,w)]);
                committed_version[slot_key(previous_write_idx,w)]=previous_write_version;
                acquire_version(previous_write_version);
            end
        foreach(read_pending_valid[p]) begin
            read_pending_valid[p]=0;
            for(int w=0;w<16;w++) begin
                release_version(read_bypass_version[p][w]);
                read_bypass_version[p][w]=0;
            end
        end
        foreach(tr.events[e]) begin
            event_item=tr.events[e];
            if(event_item.kind==CMO_PATH_ERROR_ARRAY_READ && int'(event_item.port_id)<CMO_PATH_ERROR_READ_PORTS) begin
                read_pending_valid[int'(event_item.port_id)]=1;
                read_pending_idx[int'(event_item.port_id)]=event_item.idx;
                for(int w=0;w<16;w++) begin
                    read_bypass_version[int'(event_item.port_id)][w]=0;
                    if(current_write_valid && current_write_idx==event_item.idx && current_write_way[w])
                        read_bypass_version[int'(event_item.port_id)][w]=current_write_version;
                    else if(previous_write_valid && previous_write_idx==event_item.idx && previous_write_way[w])
                        read_bypass_version[int'(event_item.port_id)][w]=previous_write_version;
                    acquire_version(read_bypass_version[int'(event_item.port_id)][w]);
                end
            end
        end
        if(previous_write_valid) release_version(previous_write_version);
        if(current_write_valid) acquire_version(current_write_version);
        previous_write_valid=current_write_valid;
        previous_write_idx=current_write_idx;
        previous_write_way=current_write_way;
        previous_write_version=current_write_version;
        if(next_main_s2_valid) main_s2_flag=next_main_s2;
        if(next_main_s3_valid) begin
            main_s3_flag=next_main_s3_flag;
            main_s3_refill=next_main_s3_refill;
        end
        foreach(hit_delay1[p]) begin
            hit_delay2[p]=hit_delay1[p];
            hit_delay1[p]=next_hit[p];
            forward_pending[p]=next_forward[p];
            load_s2_pending[p]=next_load_s2[p];
            fast_s1[p]=next_fast_s1[p];
            fast_s2[p]=next_fast_s2[p];
        end
        // 所有读端已取旧内态，随后真实内fire推进；空push不能成为本拍offer。
        if(offer.valid && offer.qual[1] && buffered_d.size()!=0) begin
            popped_item=buffered_d.pop_front();
            if(inner_matches) record_inner_delivery(popped_item,tr.sample_seq);
        end
        // 外D按旧外source冻结后入队；旧满时真实enq_ready为0，即使同拍pop也不允许fire。
        foreach(tr.events[e]) begin
            event_item=tr.events[e];
            if(event_item.valid && event_item.kind==CMO_PATH_DCACHE_TL_D) begin
                outer_item=freeze_outer_d(event_item,tr.sample_seq);
                if(old_buffer_size>=2)
                    fail("RM_D_BUFFER_ORDER","非pipe D缓冲旧满时出现外D.fire");
                else buffered_d.push_back(outer_item);
                if(event_item.op==9'd4 || event_item.op==9'd5) begin
                    source=outer_item.source;
                    source.fired_beats++;
                    transport_by_source[event_item.id]=source;
                end
            end
        end
        // 新外A最后登记，允许旧内D与同号新A重叠；不改已冻结FIFO和内部消费表。
        foreach(tr.events[e]) begin
            event_item=tr.events[e];
            if(event_item.kind==CMO_PATH_DCACHE_TL_A) begin
                source='0;
                source.source_id=event_item.id;
                source.accept_sample=tr.sample_seq;
                source.line_addr={event_item.addr[63:6],6'b0};
                if(mem_access_base_sequence::find_l2_response_at_accept(tr.sample_seq,
                        10'(event_item.id),1'b0,token) &&
                    mem_access_base_sequence::query_l2_response_history(token,
                        mem_access_base_sequence::mem_addr_t'(event_item.addr),tr.sample_seq,2'b01,response,available) && response.valid) begin
                    source.valid=1;
                    source.token=token;
                    source.line_addr={event_item.addr[63:6],6'b0};
                    source.accept_sample=tr.sample_seq;
                    source.generation=response.source_generation;
                end
                transport_by_source[event_item.id]=source;
            end
        end
        main_atomic_registered_valid=has_main_atomic;
        if(has_main_atomic) begin
            main_atomic_registered=main_atomic_expected;
            main_atomic_registered_slot=main_atomic_slot;
            main_atomic_registered_refill=main_atomic_refill;
        end
        watermark=tr.sample_seq;
    endfunction

    // 返回0仅表示producer水位尚未覆盖access_sample；返回1且proven=0为确定缺证据，RM必须FAIL。
    // 查询只返回已由真实完成attempt证明的错误输入；缺证据不能默认为CLEAN。
    function bit query(
        input memblock_uid_t uid,input int unsigned epoch,input bit [8:0] rob,
        input bit [7:0] lq,input longint unsigned access_sample,input bit atomic,
        output bit [1:0] expected_raw,output longint unsigned control_sample,
        output bit proven,output string detail);
        owner_key_t key;
        consumption_t fact;
        memblock_sync_pkg::memblock_cache_error_control_t control;
        bit control_found;
        key=owner_key(uid,epoch);
        expected_raw=0;
        control_sample=0;
        proven=0;
        detail="尚无owner-bound DCache错误消费事实";
        if(atomic) begin
            if(!atomic_fact_by_owner.exists(key)) return watermark>=access_sample;
            fact=atomic_fact_by_owner[key];
        end else begin
            if(!load_fact_by_owner.exists(key)) return watermark>=access_sample;
            fact=load_fact_by_owner[key];
        end
        if(!fact.valid || fact.sample>access_sample || fact.owner.rob!=rob ||
            (!atomic&&fact.owner.lq!=lq)) begin
            detail="DCache错误消费事实的sample/ROB/LQ不匹配";
            return watermark>=access_sample;
        end
        expected_raw=fact.raw;
        control_sample=atomic ? fact.control_input_sample : fact.sample;
        proven=fact.proven;
        detail=proven ? "独立token/slot来源已证明" : "实际消费存在，但独立错误来源缺失";
        control_found=0;
        if(atomic && !proven) begin
            control_found=memblock_sync_pkg::read_cache_error_control(fact.control_input_sample,control);
            detail=$sformatf(
            "原子证据proof[CSR/latch/owner/delay/raw/main]=%b uid=%0d epoch=%0d rob=%h main=%0d latch=%0d ctrl_input=%0d ctrl(found/expected/actual)=%0d/%0d/%0d expected_raw=%b actual_raw=%b slot(valid/proven/token/raw/sample)=%0d/%0d/%0d/%b/%0d refill=%0d/%0d/%0d/%b/%0d",
            fact.atomic_proof[5:0],fact.owner.uid,fact.owner.epoch,fact.owner.rob,
            fact.main_response_sample,fact.sample,fact.control_input_sample,control_found,control.enable,fact.actual_control_enable,
            fact.raw,fact.actual_raw,fact.atomic_slot_origin.valid,fact.atomic_slot_origin.proven,
            fact.atomic_slot_origin.token,fact.atomic_slot_origin.raw,fact.atomic_slot_origin.sample,
            fact.atomic_refill_origin.valid,fact.atomic_refill_origin.proven,fact.atomic_refill_origin.token,
            fact.atomic_refill_origin.raw,fact.atomic_refill_origin.sample);
        end
        return 1;
    endfunction
    // 跨页首段仅使用真实mabuf返回消费记录；调用者还需以现有readonly context证明首页路径/未发后页。
    // PA及mask必须覆盖调用者已独立翻译的prefix，不能仅owner+error授权无关物理line。
    function bit query_first_split_error(
        input memblock_uid_t uid,input int unsigned epoch,input bit [8:0] rob,
        input bit [7:0] lq,input bit [63:0] first_pa,input int unsigned prefix_bytes,
        input longint unsigned data_sample,input longint unsigned response_sample,
        input longint unsigned access_sample,
        output bit expected_access_fault,output bit expected_hardware_error,
        output longint unsigned control_sample,output bit proven,output string detail);
        owner_key_t key;
        consumption_t fact;
        int unsigned offset;
        bit [15:0] required_mask;
        key=owner_key(uid,epoch);
        expected_access_fault=0;
        expected_hardware_error=0;
        control_sample=0;
        proven=0;
        detail="跨页首页缺少真实mabuf错误消费事实";
        if(watermark<access_sample) return 0;
        if(!first_split_fact_by_owner.exists(key)) return 1;
        fact=first_split_fact_by_owner[key];
        if(!fact.valid || fact.owner.rob!=rob || fact.owner.lq!=lq ||
            fact.sample!=response_sample || fact.data_sample!=data_sample || data_sample>=response_sample ||
            fact.sample>access_sample || prefix_bytes==0 || prefix_bytes>16 ||
            fact.paddr[63:6]!=first_pa[63:6]) return 1;
        offset=int'(first_pa[3:0]);
        if(offset+prefix_bytes>16) return 1;
        required_mask=(16'hffff>>(16-prefix_bytes))<<offset;
        if((fact.byte_mask&required_mask)!=required_mask) return 1;
        expected_access_fault=fact.expected_load_af;
        expected_hardware_error=fact.expected_load_he;
        control_sample=fact.sample;
        proven=fact.proven;
        detail=proven ? "首页实际PA/mask/消费sample均已证明" : "首页实际消费来源证据缺失";
        return 1;
    endfunction

    // 同页跨16B的标量Load只按独立翻译和消费证据定位故障字节。
    // 低段可向下对齐、两段可扩大读宽，逐字节核对本指令需要的范围。
    function bit resolve_split_fault_va(input rm_ls_program_item_t item,
        input longint unsigned access_sample, output bit [63:0] fault_va);
        owner_key_t key;
        consumption_t first,last,part;
        int unsigned prefix,checked_bytes;
        bit [63:0] pa;
        fault_va=item.expected_vaddr;
        prefix=16-int'(item.effective_fullva[3:0]);
        if (prefix>=item.size_bytes || int'(item.effective_fullva[11:0])+item.size_bytes>4096)
            return 1;
        key=owner_key(item.uid,item.dynamic_epoch);
        if (watermark<access_sample || !load_fact_by_owner.exists(key) ||
            !first_split_fact_by_owner.exists(key) || !split_accumulator_by_owner.exists(key))
            return 0;
        last=load_fact_by_owner[key];
        first=first_split_fact_by_owner[key];
        if (!first.valid || !first.proven || !last.valid || !last.proven ||
            first.is_prefetch || last.is_prefetch ||
            first.final_split || !first.split_address_proven || !last.split_address_proven ||
            !(last.expected_load_af || last.expected_load_he) ||
            !same_load_owner(first.owner,last.owner) || first.uop!=last.uop ||
            last.owner.uid!=item.uid || last.owner.epoch!=item.dynamic_epoch ||
            last.owner.rob!={item.rob.flag,item.rob.value[7:0]} ||
            last.owner.lq!={item.lq_flag,item.lq_value} || split_accumulator_by_owner[key]!=last ||
            first.data_sample==0 || first.data_sample>=first.sample ||
            last.data_sample>=last.sample || last.sample>access_sample) return 0;
        // 首段故障即终止，需要首段、累计及终态三份记录一致，只核对已发出的字节。
        if (last.final_split) begin
            if (first.expected_load_af || first.expected_load_he || first.sample>=last.data_sample)
                return 0;
            checked_bytes=item.size_bytes;
        end else begin
            if (first!=last) return 0;
            checked_bytes=prefix;
        end
        if (!item.expected_address_valid || !(item.size_bytes inside {2,4,8}) ||
            item.expected_vaddr[11:0]!=item.effective_fullva[11:0]) return 0;
        for (int unsigned i=0;i<checked_bytes;i++) begin
            part=i<prefix ? first : last;
            pa=item.pa_by_byte[i];
            if (!item.pa_valid_mask[i] || pa!=item.pa_by_byte[0]+64'(i) ||
                pa[11:0]!=item.effective_fullva[11:0]+12'(i) ||
                part.paddr[63:4]!=pa[63:4] || !part.byte_mask[pa[3:0]]) return 0;
        end
        if (last.final_split) fault_va=item.expected_vaddr+64'(prefix);
        return 1;
    endfunction

    // Load异常按每个实际有效贡献独立映射后OR；不能对总raw统一执行denied优先。
    function bit query_load_exception_bits(
        input memblock_uid_t uid,input int unsigned epoch,input bit [8:0] rob,
        input bit [7:0] lq,input longint unsigned access_sample,
        output bit expected_access_fault,output bit expected_hardware_error,
        output longint unsigned control_sample,output bit proven,output string detail);
        bit [1:0] raw;
        owner_key_t key;
        expected_access_fault=0;
        expected_hardware_error=0;
        // 旧attempt可能已发布终态，等消费采样覆盖本次写回再读取。
        if(watermark<access_sample) return 0;
        if(!query(uid,epoch,rob,lq,access_sample,0,raw,control_sample,proven,detail)) return 0;
        key=owner_key(uid,epoch);
        if(!load_fact_by_owner.exists(key)) return 1;
        expected_access_fault=load_fact_by_owner[key].expected_load_af;
        expected_hardware_error=load_fact_by_owner[key].expected_load_he;
        return 1;
    endfunction

endclass

// 仅soft test使用的身份夹具：由场景显式登记只读归属，不依赖真实DUT主表。
// 不更改生产实例查询；可独立构造UID/epoch/指针复用，验证旧来源绝不重绑。
class rm_dcache_error_observer_soft_fixture extends rm_dcache_error_observer;
    owner_t owner_by_rob[bit [8:0]];
    // 负向soft场景只捕获指定来源错误；其他报错仍走生产UVM错误路径。
    bit capture_failures;
    int unsigned captured_failures;
    string captured_id;
    virtual function void fail(input string report_id,input string detail);
        if(capture_failures) begin
            captured_failures++;
            captured_id=report_id;
        end else super.fail(report_id,detail);
    endfunction
    function new();
        super.new();
        initialized=1;
    endfunction
    virtual function owner_t observe_owner(input cmo_path_probe_t event_item);
        owner_t result;
        result='0;
        if(!event_item.owner_valid || !owner_by_rob.exists(event_item.rob)) return result;
        result=owner_by_rob[event_item.rob];
        if(result.lq!=event_item.lq) return '0;
        return result;
    endfunction
endclass

// 仅software-only测试调用；测试前重置独立L2历史，禁止在真实DUT运行期调用。
// 提供class入口以便env之后编译的soft testcase复用，不依赖sequence->env反向import。
class rm_dcache_error_observer_soft_test;
    static function cmo_path_agent_xaction batch(input longint unsigned sample);
        cmo_path_agent_xaction tr;
        tr=new("d_error_soft_batch");
        tr.sample_seq=sample;
        tr.reset_generation=0;
        tr.reset_active=0;
        return tr;
    endfunction

    // 抽象职责：证明Main到Unit必须严格相隔一拍，旁路、空拍、重复及非原子响应不能授权。
    static function bit test_atomic_registered_transport(output string detail);
        rm_dcache_error_observer observer;
        cmo_path_agent_xaction tr;
        cmo_path_probe_t main_event,unit_event,latch_event;
        longint unsigned unit_sample,ctrl_sample;
        bit [1:0] raw;
        bit proven;
        string query_detail;
        for(int mode=0;mode<5;mode++) begin
            observer=new();
            observer.initialized=1;
            observer.atomic_owner='0;
            observer.atomic_owner.valid=1;
            observer.atomic_owner.uid=100+mode;
            observer.atomic_owner.epoch=3;
            observer.atomic_owner.rob=9'h40+9'(mode);
            // 此测试固定零贡献已知来源，单独检查寄存边界；真实raw在主测试由token推导。
            observer.main_s3_flag=observer.clean_origin(100);
            observer.main_s3_refill=observer.clean_origin(100);
            main_event='0;
            main_event.valid=1;
            main_event.kind=CMO_PATH_MAIN_ATOMIC_RESPONSE;
            main_event.aux=mode==3 ? 1 : 2;
            main_event.state=mode==4 ? 4 : 0;
            unit_event='0;
            unit_event.valid=1;
            unit_event.kind=CMO_PATH_ATOMIC_RESPONSE;
            unit_event.rob=observer.atomic_owner.rob;
            tr=batch(100);
            tr.events.push_back(main_event);
            if(mode==0) tr.events.push_back(unit_event);
            observer.observe_batch(tr);
            unit_sample=mode==0 ? 100 : mode==1 ? 102 : 101;
            if(mode!=0) begin
                if(mode==1) observer.observe_batch(batch(101));
                tr=batch(unit_sample);
                tr.events.push_back(unit_event);
                observer.observe_batch(tr);
            end
            memblock_sync_pkg::publish_cache_error_control(unit_sample-1,0,1);
            latch_event=unit_event;
            latch_event.kind=CMO_PATH_ATOMIC_LATCH_CONTROL;
            latch_event.qual=1;
            tr=batch(unit_sample+1);
            tr.events.push_back(latch_event);
            observer.observe_batch(tr);
            if(!observer.query(100+mode,3,unit_event.rob,0,unit_sample+1,1,
                    raw,ctrl_sample,proven,query_detail)) begin detail="原子负向测试水位缺失";return 0;end
            if(mode!=2 && proven) begin detail=$sformatf("非法原子寄存来源获准 mode=%0d",mode);return 0;end
            if(mode==2) begin
                if(!proven) begin detail="真实一拍Main到Unit未获证明";return 0;end
                // 完成后再重复Unit同一响应，前一拍Main Valid已清，不能复用旧raw。
                tr=batch(unit_sample+2);
                tr.events.push_back(unit_event);
                observer.observe_batch(tr);
                memblock_sync_pkg::publish_cache_error_control(unit_sample+1,0,1);
                tr=batch(unit_sample+3);
                tr.events.push_back(latch_event);
                observer.observe_batch(tr);
                if(!observer.query(100+mode,3,unit_event.rob,0,unit_sample+3,1,
                        raw,ctrl_sample,proven,query_detail)||proven) begin
                    detail="重复Unit响应复用了过期Main寄存来源";return 0;
                end
            end
        end
        detail="原子同拍/空拍/重复/source过滤/miss负向检查通过";
        return 1;
    endfunction

    // 抽象职责：验证预取错误传输与软件同步抑制相互独立，缺失身份不能视为CLEAN。
    static function bit test_prefetch_error_suppression(output string detail);
        rm_dcache_error_observer observer;
        rm_dcache_error_observer::transport_t source;
        rm_dcache_error_observer::consumption_t fact;
        mem_access_base_sequence::l2_d_error_line_record_t choice;
        mem_access_base_sequence::l2_response_history_t response;
        mem_access_base_sequence::mem_addr_t line;
        cmo_path_probe_t event_item;
        bit candidate,available,proven;
        longint unsigned token;
        string query_detail;
        observer=new();
        line=48'h80005000;
        void'(mem_access_base_sequence::lookup_l2_line_choice(line,60,10'd3,2,MEMBLOCK_REQ_L1_PREFETCH,1,
            mem_access_base_sequence::L2_D_ERROR_DENIED,candidate,choice));
        token=mem_access_base_sequence::begin_l2_response_history(line,60,10'd3,0,2,4'd6,
            MEMBLOCK_REQ_L1_PREFETCH,1,1,0,0);
        mem_access_base_sequence::publish_l2_response_beat_history(token,0,61);
        mem_access_base_sequence::publish_l2_response_beat_history(token,1,62);
        void'(mem_access_base_sequence::query_l2_response_history(token,line,62,2'b11,response,available));
        source='0;source.valid=1;source.token=token;source.line_addr=64'(line);
        source.source_id=3;source.generation=response.source_generation;source.accept_sample=60;
        event_item='0;event_item.valid=1;event_item.op=5;event_item.id=3;event_item.raw=2'b10;
        if(!observer.validate_prefetch_grant(source,event_item,61)) begin detail="预取首beat独立传输未获证明";return 0;end
        if(observer.validate_prefetch_grant(source,event_item,62)) begin detail="预取错误sample被接受";return 0;end
        event_item.raw=0;
        if(observer.validate_prefetch_grant(source,event_item,61)) begin detail="预取错误raw被接受";return 0;end
        event_item.raw=2'b10;source.fired_beats=1;
        if(observer.validate_prefetch_grant(source,event_item,61)) begin detail="预取未来第二beat被提前使用";return 0;end
        if(!observer.validate_prefetch_grant(source,event_item,62)) begin detail="预取第二beat独立传输未获证明";return 0;end
        // 预取无返回数据比较，消费资格与同步bit5/19抑制必须独立证明。
        fact='0;fact.valid=1;fact.proven=1;fact.is_prefetch=1;fact.sample=64;
        fact.owner.valid=1;fact.owner.uid=200;fact.owner.epoch=3;fact.owner.rob=9'h122;fact.owner.lq=8'h91;
        observer.watermark=64;
        observer.load_fact_by_owner[observer.owner_key(200,3)]=fact;
        if(!observer.query_prefetch(200,3,9'h122,8'h91,64,proven,query_detail)||!proven ||
            !rm_dcache_error_observer::prefetch_suppression_matches(0) || rm_dcache_error_observer::prefetch_suppression_matches(24'h20) ||
            rm_dcache_error_observer::prefetch_suppression_matches(24'h80000)) begin detail="软件预取同步错误抑制检查失败";return 0;end
        fact.is_prefetch=0;observer.load_fact_by_owner[observer.owner_key(200,3)]=fact;
        if(!observer.query_prefetch(200,3,9'h122,8'h91,64,proven,query_detail)||proven) begin detail="普通Load冒充预取终态";return 0;end
        if(!observer.query_prefetch(201,3,9'h122,8'h91,64,proven,query_detail)||proven) begin detail="预取缺失owner被当成CLEAN";return 0;end
        detail="预取逐beat token/raw/sample与软件资格/同步抑制通过";
        return 1;
    endfunction

    // 抽象职责：构造明确的动态身份和独立消费贡献，供边界测试驱动真实observer入口。
    static function rm_dcache_error_observer::owner_t load_owner(input int unsigned n);
        rm_dcache_error_observer::owner_t result;
        result='0;result.valid=1;result.uid=300+n;result.epoch=7;
        result.rob=9'h30+9'(n);result.lq=8'h20+8'(n);
        return result;
    endfunction
    static function rm_dcache_error_observer::consumption_t load_contribution(
        input rm_dcache_error_observer::owner_t owner,input bit [1:0] raw,input bit [8:0] uop=3);
        rm_dcache_error_observer::consumption_t result;
        result='0;result.valid=1;result.proven=1;result.owner=owner;result.uop=uop;
        result.raw=raw;result.expected_load_af=raw[1];result.expected_load_he=raw[0]&&!raw[1];
        result.paddr=64'h80000000;result.byte_mask=16'hff;
        return result;
    endfunction
    static function cmo_path_probe_t load_probe(input int unsigned stage,
        input rm_dcache_error_observer::owner_t owner,input bit [15:0] qual,input bit [8:0] uop=3);
        cmo_path_probe_t result;
        result='0;result.valid=1;result.owner_valid=1;result.rob=owner.rob;result.lq=owner.lq;
        result.op=uop;result.qual=qual;result.addr=64'h80000000;result.mask=64'hff;
        case(stage)
            1: result.kind=CMO_PATH_LOAD_FORWARD_SOURCE;
            2: result.kind=CMO_PATH_LOAD_S2;
            default: result.kind=CMO_PATH_LOAD_S3;
        endcase
        return result;
    endfunction
    // 通过真实S3消费入口检查同页跨行Load的后段故障、错误掩码与首段优先级。
    static function bit test_split_fault_va(output string detail);
        rm_dcache_error_observer_soft_fixture obs;
        rm_dcache_error_observer::owner_t owner;
        rm_ls_program_item_t item;
        cmo_path_agent_xaction tr;
        cmo_path_probe_t event_item;
        bit [63:0] va;
        bit [1:0] raw;
        bit resolved,first_fault;
        longint unsigned access_sample;
        owner=load_owner(2);
        item=new(owner.uid);
        item.kind=RM_LS_KIND_LOAD;
        item.dynamic_epoch=owner.epoch;
        item.rob.flag=owner.rob[8];
        item.rob.value=16'(owner.rob[7:0]);
        {item.lq_flag,item.lq_value}=owner.lq;
        item.size_bytes=8;
        item.expected_address_valid=1;
        item.effective_fullva=64'h8000_013b;
        item.expected_vaddr=item.effective_fullva;
        item.pa_valid_mask=16'hff;
        for(int i=0;i<8;i++) item.pa_by_byte[i]=64'h9000_013b+64'(i);
        // 0/1 后段AF/HE，2 首段AF，3 掩码缺字节，4 写回早于末段。
        // 5 普通返回，6 首段掩码不足，7 水位滞后，8 重复末段，9 S2/S3物理地址冲突。
        for(int mode=0;mode<10;mode++) begin
            obs=new();
            obs.owner_by_rob[owner.rob]=owner;
            obs.watermark=99;
            first_fault=mode inside {2,5,6,7};
            for(int seg=0;seg<(first_fault ? 1 : (mode==8 ? 3 : 2));seg++) begin
                tr=batch(100+2*64'(seg));
                event_item=load_probe(3,owner,seg==0 ? 16'h03c7 : 16'h07c7);
                if(mode==5) event_item.qual=16'h001f;
                event_item.addr=seg==0 ? 64'h9000_0138 : 64'h9000_0140;
                event_item.mask=seg==0 ? 64'hff00 : (mode==3 ? 64'h3 : 64'hf);
                if(mode==6) event_item.mask=64'hf000;
                raw=seg==0 ? (first_fault ? 2'b10 : 2'b00) : (mode==1 ? 2'b01 : 2'b10);
                obs.load_s2_pending[0]=load_contribution(owner,raw);
                obs.load_s2_pending[0].paddr=event_item.addr;
                if(mode==9 && seg==0) obs.load_s2_pending[0].paddr+=16;
                obs.load_s2_pending[0].byte_mask=event_item.mask[15:0];
                obs.load_s2_pending[0].data_sample=tr.sample_seq-1;
                tr.events.push_back(event_item);
                obs.observe_batch(tr);
                if(!first_fault && (seg==0 || (mode==8 && seg==1)))
                    obs.observe_batch(batch(tr.sample_seq+1));
            end
            access_sample=obs.watermark;
            if(mode==4) access_sample--;
            if(mode==7) access_sample++;
            resolved=obs.resolve_split_fault_va(item,access_sample,va);
            if (resolved!=(mode<3) || (resolved && va!=(mode==2 ? item.expected_vaddr : 64'h8000_0140))) begin
                detail=$sformatf("同页分段故障地址 mode=%0d resolved=%0d VA=%h",mode,resolved,va);
                return 0;
            end
        end
        return 1;
    endfunction

    // 抽象职责：建立一份已独立证明的前拍forward快照，单独测试继承与新增贡献的资格相交。
    static function void seed_forward(input rm_dcache_error_observer observer,
        input rm_dcache_error_observer::owner_t owner,input longint unsigned sample,
        input bit [1:0] direct_raw,input bit [1:0] mshr_raw,input bit [8:0] uop=3);
        observer.forward_pending[0]='0;
        observer.forward_pending[0].valid=1;observer.forward_pending[0].owner=owner;
        observer.forward_pending[0].sample=sample;observer.forward_pending[0].uop=uop;
        observer.forward_pending[0].direct=observer.clean_origin(sample);
        observer.forward_pending[0].direct.raw=direct_raw;
        observer.forward_pending[0].mshr=observer.clean_origin(sample);
        observer.forward_pending[0].mshr.raw=mshr_raw;
    endfunction

    // 抽象职责：用相邻A/B快重试检查两位置容量、同拍旧S3/新S2及AF/HE逐来源合并。
    static function bit test_fast_continuous(output string detail);
        rm_dcache_error_observer_soft_fixture o;
        rm_dcache_error_observer::owner_t a,b;
        rm_dcache_error_observer::consumption_t fact;
        cmo_path_agent_xaction tr;
        cmo_path_probe_t e;
        o=new();a=load_owner(0);b=load_owner(1);
        o.owner_by_rob[a.rob]=a;o.owner_by_rob[b.rob]=b;
        o.watermark=99;o.load_s2_pending[0]=load_contribution(a,2'b11);
        seed_forward(o,b,99,2'b01,0);
        tr=batch(100);tr.events.push_back(load_probe(3,a,16'h0807));
        e=load_probe(2,b,16'h003d);e.raw=1;tr.events.push_back(e);o.observe_batch(tr);
        if(!o.fast_s1[0].proven || o.fast_s1[0].owner!=a || o.load_s2_pending[0].owner!=b) begin
            detail="A接受与B首轮S2同拍身份混淆";return 0;
        end
        tr=batch(101);tr.events.push_back(load_probe(3,b,16'h0807));
        tr.events.push_back(load_probe(1,a,16'h0028));o.observe_batch(tr);
        if(o.fast_s1[0].owner!=b || o.fast_s2[0].owner!=a || !o.fast_s2[0].proven) begin
            detail="连续A/B fast容量或S1出队/新接受优先级错误";return 0;
        end
        // A原有denied+corrupt映射AF，本次独立corrupt-only再贡献HE。
        seed_forward(o,a,101,2'b01,0);
        tr=batch(102);e=load_probe(2,a,16'h00bd);e.raw=1;tr.events.push_back(e);
        tr.events.push_back(load_probe(1,b,16'h0028));o.observe_batch(tr);
        if(o.fast_s1[0].valid || o.fast_s2[0].owner!=b || o.load_s2_pending[0].owner!=a) begin
            detail="A重试S2消费和B搬运冲突";return 0;
        end
        tr=batch(103);tr.events.push_back(load_probe(3,a,16'h001f));
        tr.events.push_back(load_probe(2,b,16'h00bc));o.observe_batch(tr);
        if(o.fast_s2[0].valid || !o.load_fact_by_owner.exists(o.owner_key(a.uid,a.epoch))) begin
            detail="A完成或S2消费后清除失败";return 0;
        end
        fact=o.load_fact_by_owner[o.owner_key(a.uid,a.epoch)];
        if(!fact.proven || !fact.expected_load_af || !fact.expected_load_he || fact.raw!=3) begin
            detail="fast继承AF与新增HE未分别OR";return 0;
        end
        tr=batch(104);tr.events.push_back(load_probe(3,b,16'h001f));o.observe_batch(tr);
        fact=o.load_fact_by_owner[o.owner_key(b.uid,b.epoch)];
        if(!fact.proven || fact.expected_load_af || !fact.expected_load_he || fact.raw!=1 ||
            o.load_s2_pending[0].valid) begin detail="B终态或旧S3来源消费清除失败";return 0;end
        // 同身份后续普通完成没有新的S2，不能复用已消费来源。
        tr=batch(105);tr.events.push_back(load_probe(3,b,16'h001f));o.observe_batch(tr);
        if(o.load_fact_by_owner[o.owner_key(b.uid,b.epoch)].proven) begin
            detail="后续普通执行复用了旧S3来源";return 0;
        end
        detail="连续A/B及逐来源AF/HE通过";return 1;
    endfunction

    // 抽象职责：检查final与base独立、缺hit不污染fast、真实S3停顿与缺批次不混淆。
    static function bit test_fast_base_lifetime(output string detail);
        rm_dcache_error_observer_soft_fixture o;
        rm_dcache_error_observer::owner_t a;
        rm_dcache_error_observer::consumption_t fact;
        cmo_path_agent_xaction tr;
        cmo_path_probe_t e;
        a=load_owner(0);
        for(int unsigned mode=0;mode<3;mode++) begin
            o=new();o.owner_by_rob[a.rob]=a;o.watermark=199;
            o.load_s2_pending[0]=load_contribution(a,0);
            o.hit_delay2[0]=mode==1 ? o.unknown_origin(200) : o.clean_origin(200);
            if(mode==0) o.hit_delay2[0].raw=1;
            tr=batch(200);e=load_probe(3,a,16'h083f);e.raw=mode==0 ? 1 : 0;
            if(mode==2) o.load_s2_pending[0]='0;
            tr.events.push_back(e);o.observe_batch(tr);
            fact=o.load_fact_by_owner[o.owner_key(a.uid,a.epoch)];
            if(o.fast_s1[0].raw!=0 || o.fast_s1[0].expected_load_he ||
                o.fast_s1[0].proven!=(mode!=2) || fact.proven!=(mode==0) ||
                (mode==0 && !fact.expected_load_he)) begin
                detail=$sformatf("base/final、同时完成/接受或缺来源错误 mode=%0d",mode);return 0;
            end
        end
        // 完整连续批次中的真实S3停顿可保留，不依赖固定sample期限。
        o=new();o.owner_by_rob[a.rob]=a;o.watermark=209;
        o.load_s2_pending[0]=load_contribution(a,2'b11);
        for(int unsigned i=0;i<4;i++) begin
            tr=batch(210+i);tr.events.push_back(load_probe(3,a,16'h0007));o.observe_batch(tr);
            if(!o.load_s2_pending[0].proven) begin detail="真实S3停顿丢失来源";return 0;end
        end
        tr=batch(214);tr.events.push_back(load_probe(3,a,16'h0807));o.observe_batch(tr);
        if(!o.fast_s1[0].proven) begin detail="S3停顿后fast接受未继承base";return 0;end
        // 无事件的完整批次表示空S1，必须清旧项。
        o.observe_batch(batch(215));
        if(o.fast_s1[0].valid) begin detail="完整空级未清fast S1";return 0;end
        o.fast_s1[0]=load_contribution(a,2'b11);
        // 缺整批：即使当前身份相同，也不能证明跨缺口的物理链。
        o.capture_failures=1;
        tr=batch(217);tr.events.push_back(load_probe(1,a,16'h0028));o.observe_batch(tr);
        o.capture_failures=0;
        if(o.captured_failures!=1 || o.captured_id!="RM_D_BUFFER_SAMPLE_GAP") begin
            detail="缺整批未明确报告来源采样错误";return 0;
        end
        if(!o.fast_s2[0].valid || o.fast_s2[0].proven || o.fast_s2[0].raw!=0) begin
            detail="缺整批后同身份重新获得来源证明";return 0;
        end
        // S3真实出队但没有发布终态也必须清来源。
        o.load_s2_pending[0]=load_contribution(a,1);
        tr=batch(218);tr.events.push_back(load_probe(3,a,16'h1007));o.observe_batch(tr);
        if(o.load_s2_pending[0].valid) begin detail="S3可出队未清旧来源";return 0;end
        o.load_s2_pending[0]=load_contribution(a,1);
        tr=batch(219);tr.events.push_back(load_probe(3,a,16'h201f));o.observe_batch(tr);
        if(o.fast_s1[0].valid || o.load_s2_pending[0].valid) begin
            detail="无新接受时S3 kill仍保留旧来源";return 0;
        end
        o.load_s2_pending[0]=load_contribution(a,1);
        tr=batch(220);tr.events.push_back(load_probe(3,a,16'h2807));o.observe_batch(tr);
        if(!o.fast_s1[0].valid || !o.fast_s1[0].proven || o.load_s2_pending[0].valid) begin
            detail="旧S3取消误伤真实S0新接受";return 0;
        end
        tr=batch(221);tr.events.push_back(load_probe(1,a,16'h0030));o.observe_batch(tr);
        if(o.fast_s1[0].valid || o.fast_s2[0].valid) begin detail="新接受的实际S1 kill未清运输";return 0;end
        detail="base/final与S3生命周期通过";return 1;
    endfunction

    // 抽象职责：在真实S1/S2多拍停顿后检查推进、kill及新增direct/MSHR来源必须各自有证据。
    static function bit test_fast_stall_kill(output string detail);
        rm_dcache_error_observer_soft_fixture o;
        rm_dcache_error_observer::owner_t a,b;
        rm_dcache_error_observer::consumption_t fact;
        cmo_path_agent_xaction tr;
        cmo_path_probe_t e;
        a=load_owner(0);b=load_owner(1);
        o=new();o.owner_by_rob[a.rob]=a;o.owner_by_rob[b.rob]=b;o.watermark=299;
        o.fast_s1[0]=load_contribution(a,2'b11);
        for(int unsigned i=0;i<3;i++) begin
            tr=batch(300+i);tr.events.push_back(load_probe(1,a,16'h0020));o.observe_batch(tr);
            if(!o.fast_s1[0].proven || o.fast_s2[0].valid) begin detail="S1 stall运输错误";return 0;end
        end
        tr=batch(303);tr.events.push_back(load_probe(1,a,16'h0028));o.observe_batch(tr);
        if(o.fast_s1[0].valid || !o.fast_s2[0].proven) begin detail="S1 fire未清旧项或未搬运";return 0;end
        for(int unsigned mode=0;mode<9;mode++) begin
            o=new();o.owner_by_rob[a.rob]=a;o.owner_by_rob[b.rob]=b;o.watermark=309;
            o.fast_s2[0]=load_contribution(a,2'b11);
            // 邻近S1是B，逐拍forward快照必须按B更新，不能冒充停顿在S2的A。
            for(int unsigned i=0;i<3;i++) begin
                tr=batch(310+i);tr.events.push_back(load_probe(2,a,16'h009c));
                tr.events.push_back(load_probe(1,b,16'h0000));o.observe_batch(tr);
                if(!o.fast_s2[0].proven || o.fast_s2[0].owner!=a) begin detail="S2 stall丢失运输";return 0;end
            end
            if(mode>=1) seed_forward(o,a,312,1,1);
            case(mode)
                2: o.forward_pending[0].owner=b;
                3: o.forward_pending[0].uop=4;
                4: o.forward_pending[0].sample=311;
                5: o.forward_pending[0].valid=0;
                6: o.forward_pending[0].direct=o.unknown_origin(312);
                7: o.forward_pending[0].mshr=o.unknown_origin(312);
                8: o.forward_pending[0].owner.epoch++;
                default: begin end
            endcase
            tr=batch(313);e=load_probe(2,a,16'h00bf);e.raw=1;e.raw_extra=1;
            tr.events.push_back(e);o.observe_batch(tr);fact=o.load_s2_pending[0];
            if(o.fast_s2[0].valid || fact.proven!=(mode==1) ||
                !fact.expected_load_af || (mode==1 && !fact.expected_load_he)) begin
                detail=$sformatf("S2停顿后新增来源资格错误 mode=%0d",mode);return 0;
            end
        end
        // S1旧项kill不能删除同拍S3新接受；S2 kill不能删除S1同拍新入队。
        o=new();o.owner_by_rob[a.rob]=a;o.owner_by_rob[b.rob]=b;o.watermark=319;
        o.fast_s1[0]=load_contribution(b,1);o.load_s2_pending[0]=load_contribution(a,2'b11);
        tr=batch(320);tr.events.push_back(load_probe(1,b,16'h0030));
        tr.events.push_back(load_probe(3,a,16'h0807));o.observe_batch(tr);
        if(o.fast_s1[0].owner!=a || !o.fast_s1[0].proven || o.fast_s2[0].valid) begin
            detail="S1 younger kill误伤同拍新接受older";return 0;
        end
        o.fast_s2[0]=load_contribution(b,1);
        tr=batch(321);tr.events.push_back(load_probe(2,b,16'h00fc));
        tr.events.push_back(load_probe(1,a,16'h0028));o.observe_batch(tr);
        if(o.fast_s1[0].valid || o.fast_s2[0].owner!=a || !o.fast_s2[0].proven ||
            o.load_s2_pending[0].valid) begin detail="S2 kill与S1新入队优先级错误";return 0;end
        // 另一lane取消不应清除older运输；同lane空S1不影响S2合法stall。
        tr=batch(322);tr.events.push_back(load_probe(2,a,16'h009c));
        e=load_probe(1,b,16'h0030);e.port_id=1;tr.events.push_back(e);o.observe_batch(tr);
        if(!o.fast_s2[0].proven) begin detail="其它lane取消误伤older";return 0;end
        tr=batch(323);tr.events.push_back(load_probe(2,a,16'h00fc));o.observe_batch(tr);
        if(o.fast_s2[0].valid || o.load_s2_pending[0].valid) begin detail="S2 kill产生消费事实";return 0;end
        detail="S1/S2停顿、新增来源、kill及入队优先级通过";return 1;
    endfunction

    // 抽象职责：按身份每一维构造复用/错配，验证普通重发隔离及reset/精确owner释放。
    static function bit test_fast_owner_isolation(output string detail);
        rm_dcache_error_observer_soft_fixture o;
        rm_dcache_error_observer::owner_t a,b,current_owner;
        rm_dcache_error_observer::consumption_t fact;
        cmo_path_agent_xaction tr;
        cmo_path_probe_t e;
        a=load_owner(0);b=load_owner(1);
        for(int unsigned stage=1;stage<=3;stage++) begin
            for(int unsigned mode=0;mode<11;mode++) begin
                o=new();o.watermark=399;current_owner=a;
                case(mode)
                    1: current_owner.uid++;
                    2: current_owner.epoch++;
                    3: current_owner.rob[8]=!current_owner.rob[8];
                    4: current_owner.rob[7:0]++;
                    5: current_owner.lq[7]=!current_owner.lq[7];
                    6: current_owner.lq[6:0]++;
                    8: current_owner.valid=0;
                    default: begin end
                endcase
                o.owner_by_rob[current_owner.rob]=current_owner;
                fact=load_contribution(a,2'b11);
                if(mode==9) fact='0;
                if(stage==1) o.fast_s1[0]=fact;
                if(stage==2) o.fast_s2[0]=fact;
                if(stage==3) o.load_s2_pending[0]=fact;
                e=load_probe(stage,current_owner,stage==1 ? 16'h0028 : stage==2 ? 16'h00bc : 16'h081f);
                if(mode==7) e.op=4;
                // 普通同身份重发：S1/S2不能继承fast；S3则模拟旧S2已被消费后的重发。
                if(mode==10) begin
                    if(stage==1) e.qual[5]=0;
                    if(stage==2) e.qual[7]=0;
                    if(stage==3) o.load_s2_pending[0]='0;
                end
                tr=batch(400);tr.events.push_back(e);o.observe_batch(tr);
                if(stage==1) fact=o.fast_s2[0];
                if(stage==2) fact=o.load_s2_pending[0];
                if(stage==3) fact=o.fast_s1[0];
                if(mode==0) begin
                    if(!fact.proven || fact.raw!=3 || fact.owner!=a) begin
                        detail=$sformatf("同身份正向资格失败 stage=%0d",stage);return 0;
                    end
                end else if(mode==10 && stage<3) begin
                    if((stage==1 && fact.valid) || (stage==2 && (!fact.proven || fact.raw!=0))) begin
                        detail="普通同身份重发继承了fast历史";return 0;
                    end
                end else if(fact.proven || fact.raw!=0) begin
                    detail=$sformatf("错配来源被继承 stage=%0d mode=%0d",stage,mode);return 0;
                end
                if(stage==1 && o.fast_s1[0].valid) begin detail="S1出队旧项残留";return 0;end
            end
        end
        // 有fast候选但未被真正接受，以及空S3，均不得创建运输。
        o=new();o.owner_by_rob[a.rob]=a;o.watermark=409;o.load_s2_pending[0]=load_contribution(a,3);
        tr=batch(410);tr.events.push_back(load_probe(3,a,16'h0007));o.observe_batch(tr);
        if(o.fast_s1[0].valid) begin detail="未接受的fast候选建立运输";return 0;end
        o.observe_batch(batch(411));
        if(o.load_s2_pending[0].valid) begin detail="空S3仍保留旧S2来源";return 0;end
        o.fast_s1[0]=load_contribution(a,3);o.fast_s2[0]=load_contribution(b,1);
        o.fast_s1[1]=load_contribution(a,3);o.fast_s1[1].owner.epoch++;
        o.fast_s2[1]=load_contribution(a,3);
        seed_forward(o,a,411,1,1);
        o.load_s2_pending[0]=load_contribution(a,3);
        o.release_completed_owner(a.uid,a.epoch);
        if(o.fast_s1[0].valid || o.fast_s2[1].valid || o.forward_pending[0].valid ||
            o.load_s2_pending[0].valid || !o.fast_s2[0].valid || !o.fast_s1[1].valid) begin
            detail="精确UID/epoch release误伤其它owner或遗留旧项";return 0;
        end
        tr=batch(412);tr.reset_active=1;o.observe_batch(tr);
        foreach(o.fast_s1[p]) if(o.fast_s1[p].valid || o.fast_s2[p].valid || o.load_s2_pending[p].valid) begin
            detail="reset未清双位置及S2暂存";return 0;
        end
        o.fast_s1[0]=load_contribution(a,3);o.fast_s2[0]=load_contribution(b,1);
        tr=batch(413);tr.reset_generation=1;o.observe_batch(tr);
        if(o.fast_s1[0].valid || o.fast_s2[0].valid) begin detail="reset generation变化未清运输";return 0;end
        o.fast_s2[0]=load_contribution(a,3);
        tr=batch(414);tr.reset_generation=1;o.observe_batch(tr);
        if(o.fast_s2[0].valid) begin detail="完整空S2未清运输";return 0;end
        detail="owner各维隔离、普通重发、空级、reset/release通过";return 1;
    endfunction

    // 抽象职责：生成只含TL消息的探针，供真实observe_batch运输边界测试使用。
    static function cmo_path_probe_t d_probe(input bit inner,input int unsigned id,
        input bit [8:0] opcode,input bit keyword,input bit ready,input bit [1:0] raw);
        cmo_path_probe_t result;
        result='0;result.valid=1;result.id=id;result.op=opcode;result.raw=raw;
        result.kind=inner ? CMO_PATH_DCACHE_TL_D_OFFER : CMO_PATH_DCACHE_TL_D;
        result.qual[0]=keyword;result.qual[1]=ready;
        return result;
    endfunction

    // 抽象职责：从独立响应底座构造外A接受事实，不直接写observer内部source表。
    static function longint unsigned begin_buffer_token(input rm_dcache_error_observer o,
        input longint unsigned sample,input int unsigned id,input bit [63:0] line,
        input bit grant_data,input bit keyword,input bit [1:0] raw);
        mem_access_base_sequence::l2_d_error_line_record_t choice;
        cmo_path_probe_t e;
        cmo_path_agent_xaction tr;
        bit candidate;
        longint unsigned token;
        void'(mem_access_base_sequence::lookup_l2_line_choice(
            mem_access_base_sequence::mem_addr_t'(line),sample,10'(id),grant_data ? 2 : 1,
            5'd1,1,raw==0 ? mem_access_base_sequence::L2_D_ERROR_NONE :
            raw[1] ? mem_access_base_sequence::L2_D_ERROR_DENIED : mem_access_base_sequence::L2_D_ERROR_CORRUPT,
            candidate,choice));
        token=mem_access_base_sequence::begin_l2_response_history(
            mem_access_base_sequence::mem_addr_t'(line),sample,10'(id),0,grant_data ? 2 : 1,
            4'd6,5'd1,1,raw[1],raw[0],keyword);
        tr=batch(sample);e='0;e.valid=1;e.kind=CMO_PATH_DCACHE_TL_A;e.id=id;e.addr=line;
        tr.events.push_back(e);o.observe_batch(tr);
        return token;
    endfunction

    // 抽象职责：通过完整采样批次验证TLBuffer顺序、内部截止及source复用，不依赖固定延迟。
    static function bit test_tlbuffer_transport(output string detail);
        rm_dcache_error_observer_soft_fixture o;
        rm_dcache_error_observer::origin_t origin;
        rm_dcache_error_observer::owner_t owner;
        rm_dcache_error_observer::delivered_t delivered;
        cmo_path_agent_xaction tr;
        cmo_path_probe_t e,offer;
        longint unsigned token,new_token;
        bit [63:0] line,foreign;
        line=64'h80006000;foreign=64'h80007000;
        mem_access_base_sequence::reset_l2_line_history();
        o=new();owner=load_owner(9);o.owner_by_rob[owner.rob]=owner;
        token=begin_buffer_token(o,1000,1,line,1,1,1);
        mem_access_base_sequence::publish_l2_response_beat_history(token,0,1001);
        tr=batch(1001);tr.events.push_back(d_probe(0,1,5,1,1,1));o.observe_batch(tr);
        if(o.buffered_d.size()!=1 || o.delivered_by_source.exists(1)) begin
            detail="外D入队错误地直通内部消费";return 0;
        end
        // 关键词首beat在高半行；stall也能冻结direct，MSHR仍不能消费该beat。
        tr=batch(1002);offer=d_probe(1,1,5,1,0,1);tr.events.push_back(offer);
        e=load_probe(1,owner,16'h0003);e.id=1;e.aux=1;e.addr=line+32;tr.events.push_back(e);
        o.observe_batch(tr);
        if(!o.forward_pending[0].direct.proven || o.forward_pending[0].direct.raw!=1 ||
            o.forward_pending[0].mshr.proven || o.delivered_by_source.exists(1)) begin
            detail="内stall direct或尚未内部消费边界错误";return 0;
        end
        origin=o.resolve_buffer_offer(o.buffered_d[0],offer,line,1002);
        if(origin.proven) begin detail="keyword倒序首beat覆盖错误半行";return 0;end
        // 外侧第二beat与内侧第一beat同拍；S1仍只读前拍内部已消费集合。
        mem_access_base_sequence::publish_l2_response_beat_history(token,1,1003);
        tr=batch(1003);offer.qual[1]=1;tr.events.push_back(offer);
        tr.events.push_back(d_probe(0,1,5,1,1,1));
        e.addr=line+32;tr.events.push_back(e);o.observe_batch(tr);
        if(o.buffered_d.size()!=1 || o.forward_pending[0].mshr.proven ||
            o.delivered_by_source[1].beat_mask!=1) begin
            detail="同拍pop/push或读旧内部集合错误";return 0;
        end
        origin=o.resolve_internal_delivered(1,line,1003,0);
        if(origin.proven) begin detail="外未来beat提前覆盖内部未消费低半行";return 0;end
        origin=o.resolve_internal_delivered(1,line+32,1003,0);
        if(!origin.proven || origin.raw!=1) begin detail="内部已消费高半行遗漏";return 0;end
        mem_access_base_sequence::complete_l2_response_history(token);
        // 同source新A必须在旧内D之后登记；旧FIFO保存token，不能重查新代次。
        mem_access_base_sequence::register_clean_l2_access(mem_access_base_sequence::mem_addr_t'(foreign),1004,10'd1,2);
        new_token=mem_access_base_sequence::begin_l2_response_history(
            mem_access_base_sequence::mem_addr_t'(foreign),1004,10'd1,0,2,4'd6,5'd1,0,0,0,0);
        tr=batch(1004);offer=d_probe(1,1,5,1,0,1);tr.events.push_back(offer);
        e='0;e.valid=1;e.kind=CMO_PATH_DCACHE_TL_A;e.id=1;e.addr=foreign;tr.events.push_back(e);
        o.observe_batch(tr);
        if(o.transport_by_source[1].token!=new_token || o.buffered_d[0].source.token!=token ||
            o.delivered_by_source[1].source.token!=token) begin detail="source复用重绑旧队首或内部代次";return 0;end
        // 异行corrupt总线必须已证明，架构贡献独立排除；同target低半行仍贡献corrupt。
        origin=o.resolve_buffer_offer(o.buffered_d[0],offer,foreign,1004);
        if(!origin.proven || origin.raw!=0 || o.buffered_d[0].origin.raw!=1) begin
            detail="异行贡献排除吞掉独立总线来源";return 0;
        end
        origin=o.resolve_buffer_offer(o.buffered_d[0],offer,line,1004);
        if(!origin.proven || origin.raw!=1) begin detail="keyword第二beat低半行贡献错误";return 0;end
        // ready=0旧head不能出队；错误raw负向必须明确报错且不能被clean排除掩盖。
        o.capture_failures=1;tr=batch(1005);offer.raw=0;tr.events.push_back(offer);o.observe_batch(tr);
        if(o.captured_failures!=1 || o.captured_id!="RM_D_BUFFER_ORDER" || o.buffered_d.size()!=1) begin
            detail="错误内raw未报错或破坏stall保序";return 0;
        end
        o.capture_failures=0;
        tr=batch(1006);offer.raw=1;offer.qual[1]=1;tr.events.push_back(offer);o.observe_batch(tr);
        origin=o.resolve_internal_delivered(1,line,1006,1);
        if(!origin.proven || origin.token!=token || o.transport_by_source[1].token!=new_token) begin
            detail="旧token末beat内消费污染新外source或完整refill遗漏";return 0;
        end
        // ReleaseAck/CBOAck全程入队，只提供顺序；同号ReleaseAck不能生成A来源。
        tr=batch(1007);tr.events.push_back(d_probe(0,1,6,0,1,0));o.observe_batch(tr);
        tr=batch(1008);tr.events.push_back(d_probe(0,2,8,0,1,0));
        tr.events.push_back(d_probe(1,1,6,0,0,0));o.observe_batch(tr);
        if(o.buffered_d.size()!=2 || o.buffered_d[0].origin.valid) begin detail="非Grant未保序或生成Load来源";return 0;end
        tr=batch(1009);tr.events.push_back(d_probe(1,1,6,0,1,0));o.observe_batch(tr);
        tr=batch(1010);tr.events.push_back(d_probe(1,2,8,0,1,0));o.observe_batch(tr);
        if(o.buffered_d.size()!=0 || o.delivered_by_source[1].source.token!=token) begin
            detail="ReleaseAck同号污染Grant内部已消费代次";return 0;
        end
        // Grant无数据但仍携带独立错误；全行覆盖供full-overwrite refill。
        token=begin_buffer_token(o,1011,3,64'h80008000,0,0,2);
        mem_access_base_sequence::publish_l2_response_beat_history(token,0,1012);
        tr=batch(1012);tr.events.push_back(d_probe(0,3,4,0,1,2));o.observe_batch(tr);
        tr=batch(1013);tr.events.push_back(d_probe(1,3,4,0,1,2));o.observe_batch(tr);
        origin=o.resolve_internal_delivered(3,64'h80008038,1013,1);
        if(!origin.proven || origin.raw!=2) begin detail="Grant4独立错误或全行覆盖丢失";return 0;end
        // 旧满即使pop也不能外fire；明确检查此非pipe协议负向。
        tr=batch(1014);tr.events.push_back(d_probe(0,4,6,0,1,0));
        e='0;e.valid=1;e.kind=CMO_PATH_MAIN_PIPE_REFILL;e.qual=1;e.id=3;
        e.addr=64'h80008000;e.raw=2;tr.events.push_back(e);
        e='0;e.valid=1;e.kind=CMO_PATH_MAIN_PIPE_S2;e.qual=1;tr.events.push_back(e);
        o.main_s2_flag=o.clean_origin(1013);o.observe_batch(tr);
        if(!o.main_s3_refill.proven || o.main_s3_refill.raw!=2) begin
            detail="Grant4未进入MainPipe full-overwrite refill来源";return 0;
        end
        tr=batch(1015);tr.events.push_back(d_probe(1,4,6,0,0,0));
        tr.events.push_back(d_probe(0,5,8,0,1,0));o.observe_batch(tr);
        o.capture_failures=1;tr=batch(1016);tr.events.push_back(d_probe(1,4,6,0,1,0));
        tr.events.push_back(d_probe(0,6,6,0,1,0));o.observe_batch(tr);
        if(o.captured_failures!=2 || o.captured_id!="RM_D_BUFFER_ORDER" || o.buffered_d.size()!=1) begin
            detail="旧满同拍pop错误允许pipe接受";return 0;
        end
        // sample缺口报告并清运输；reset无需错误，清所有代次与队列。
        tr=batch(1018);o.observe_batch(tr);
        if(o.captured_failures!=3 || o.captured_id!="RM_D_BUFFER_SAMPLE_GAP" ||
            o.buffered_d.size()!=0 || o.delivered_by_source.num()!=0 || o.transport_by_source.num()!=0) begin
            detail="采样缺口未报错或旧运输残留";return 0;
        end
        o.capture_failures=0;
        tr=batch(1019);tr.events.push_back(d_probe(0,4,6,0,1,0));o.observe_batch(tr);
        tr=batch(1020);tr.reset_active=1;o.observe_batch(tr);
        if(o.buffered_d.size()!=0 || o.delivered_by_source.num()!=0) begin detail="reset残留D运输";return 0;end
        // 空队列不能接纳同拍内valid；明确检查无flow，而非仅观察正常入队延后一拍。
        o=new();o.capture_failures=1;
        tr=batch(1100);tr.events.push_back(d_probe(0,4,6,0,1,0));
        tr.events.push_back(d_probe(1,4,6,0,1,0));o.observe_batch(tr);
        if(o.captured_failures!=1 || o.captured_id!="RM_D_BUFFER_ORDER" || o.buffered_d.size()!=1) begin
            detail="空队列同拍伪直通未报错";return 0;
        end
        // 外D旧末beat与同source新A同拍时，push仍必须冻结旧token。
        mem_access_base_sequence::reset_l2_line_history();o=new();
        token=begin_buffer_token(o,1200,1,line,1,0,0);
        mem_access_base_sequence::publish_l2_response_beat_history(token,0,1201);
        tr=batch(1201);tr.events.push_back(d_probe(0,1,5,0,1,0));o.observe_batch(tr);
        mem_access_base_sequence::publish_l2_response_beat_history(token,1,1202);
        mem_access_base_sequence::complete_l2_response_history(token);
        mem_access_base_sequence::register_clean_l2_access(mem_access_base_sequence::mem_addr_t'(foreign),1202,10'd1,2);
        new_token=mem_access_base_sequence::begin_l2_response_history(
            mem_access_base_sequence::mem_addr_t'(foreign),1202,10'd1,0,2,4'd6,5'd1,0,0,0,0);
        tr=batch(1202);tr.events.push_back(d_probe(1,1,5,0,1,0));
        tr.events.push_back(d_probe(0,1,5,0,1,0));
        e='0;e.valid=1;e.kind=CMO_PATH_DCACHE_TL_A;e.id=1;e.addr=foreign;tr.events.push_back(e);
        o.observe_batch(tr);
        if(o.buffered_d[0].source.token!=token || o.buffered_d[0].beat!=1 ||
            o.transport_by_source[1].token!=new_token) begin detail="同拍外D/新A source复用污染旧beat";return 0;end
        offer=d_probe(1,1,5,0,0,0);
        origin=o.resolve_buffer_offer(o.buffered_d[0],offer,foreign+32,1202);
        if(!origin.proven || origin.raw!=0) begin detail="已证明异行clean不能排除目标贡献";return 0;end
        // 内侧valid丢失与身份不符均明确报错，不自动重新对齐。
        o.capture_failures=1;o.observe_batch(batch(1203));
        if(o.captured_failures!=1 || o.captured_id!="RM_D_BUFFER_ORDER" || o.buffered_d.size()!=1) begin
            detail="旧非空但内valid丢失未报错";return 0;
        end
        tr=batch(1204);offer.id=2;tr.events.push_back(offer);o.observe_batch(tr);
        if(o.captured_failures!=2 || o.buffered_d.size()!=1) begin detail="内source错配未报错或偷换队首";return 0;end
        detail="空入队非直通/keyword倒序/stall/同拍pop-push/内部截止/source复用/异行排除/raw负向/非Grant/Grant4/非pipe满/reset缺口通过";
        return 1;
    endfunction

    static function bit run(output string detail);
        rm_dcache_error_observer observer;
        rm_dcache_error_observer_soft_fixture fixture;
        rm_dcache_error_observer::transport_t source,bad_source;
        rm_dcache_error_observer::origin_t origin,corrupt_origin,clean;
        rm_dcache_error_observer::owner_t old_owner,new_owner;
        mem_access_base_sequence::l2_d_error_line_record_t choice;
        cmo_path_agent_xaction tr;
        cmo_path_probe_t event_item,offer;
        mem_access_base_sequence::mem_addr_t line;
        longint unsigned token,control_sample;
        bit needs_candidate,proven,expected_af,expected_he;
        bit [1:0] raw;
        string query_detail;
        longint unsigned csr_input_sample;
        memblock_sync_pkg::memblock_cache_error_control_t csr_control;
        detail="";
        line=48'h0000_8000_0000;
        fixture=new();
        observer=fixture;
        mem_access_base_sequence::reset_l2_line_history();
        if(!mem_access_base_sequence::lookup_l2_line_choice(line,10,10'd1,2,5'd1,1,
            mem_access_base_sequence::L2_D_ERROR_DENIED,needs_candidate,choice)) begin
            detail="建立source测试首次行选择失败"; return 0;
        end
        token=mem_access_base_sequence::begin_l2_response_history(line,10,10'd1,0,2,4'd6,
            5'd1,1,1,1,0);
        if(token==0) begin detail="建立source测试token失败"; return 0; end
        source='0;
        source.valid=1;
        source.source_id=1;
        source.token=token;
        source.line_addr=64'(line);
        source.accept_sample=10;
        source.generation=1;
        offer='0;
        offer.valid=1;
        offer.kind=CMO_PATH_DCACHE_TL_D_OFFER;
        offer.id=1;
        offer.op=5;
        offer.raw=2'b11;
        // valid=1、ready=0且尚无D.fire，direct真实消费仍可独立证明。
        origin=observer.resolve_offer(source,offer,64'(line),12);
        if(!origin.proven||origin.raw!=2'b11) begin detail="direct valid未ready来源证明失败"; return 0; end
        offer.id=2;
        origin=observer.resolve_offer(source,offer,64'(line),12);
        if(origin.proven) begin
            detail="错误source被当成direct证据"; return 0;
        end
        offer.id=1;
        bad_source=source;
        bad_source.generation=2;
        origin=observer.resolve_offer(bad_source,offer,64'(line),12);
        if(origin.proven) begin
            detail="错误source generation被当成direct证据"; return 0;
        end
        origin=observer.resolve_offer(source,offer,64'(line)+32,12);
        if(origin.proven) begin
            detail="direct错误物理半行被当成证据"; return 0;
        end
        origin=observer.resolve_delivered(source,64'(line),12,0);
        if(origin.proven) begin detail="MSHR错误地使用尚未fire的offer"; return 0; end
        mem_access_base_sequence::publish_l2_response_beat_history(token,0,15);
        origin=observer.resolve_delivered(source,64'(line),14,0);
        if(origin.proven) begin detail="未来D.fire污染较早消费"; return 0; end
        origin=observer.resolve_delivered(source,64'(line),15,0);
        if(!origin.proven||origin.raw!=2'b11) begin detail="首beat已fire来源遗漏"; return 0; end
        origin=observer.resolve_delivered(source,64'(line)+32,15,0);
        if(origin.proven) begin
            detail="MSHR使用未送达的另一物理半行"; return 0;
        end
        origin=observer.resolve_delivered(source,64'(line),15,1);
        if(origin.proven) begin
            detail="refill在末beat前被错误证明"; return 0;
        end
        mem_access_base_sequence::publish_l2_response_beat_history(token,1,20);
        origin=observer.resolve_delivered(source,64'(line),20,1);
        if(!origin.proven||origin.raw!=2'b11) begin detail="完整refill独立来源失败"; return 0; end
        mem_access_base_sequence::complete_l2_response_history(token);
        // S0 current写优先于previous s1写；未旁路的读在真实S1采用当前committed来源。
        observer.initialized=1;
        observer.reset_generation=0;
        observer.watermark=29;
        corrupt_origin=origin;
        corrupt_origin.raw=2'b01;
        clean=observer.clean_origin(29);
        observer.origin_by_version[1]=origin;
        observer.origin_by_version[2]=corrupt_origin;
        observer.acquire_version(2);
        observer.acquire_version(2);
        observer.origin_by_version[3]=clean;
        observer.next_version=4;
        observer.previous_write_valid=1;
        observer.previous_write_idx=7;
        observer.previous_write_way=1;
        observer.previous_write_version=2;
        observer.main_s3_refill=origin;
        tr=batch(30);
        event_item='0;
        event_item.valid=1;
        event_item.kind=CMO_PATH_ERROR_ARRAY_WRITE;
        event_item.idx=7;
        event_item.way=1;
        event_item.raw=2'b11;
        event_item.addr=64'(line);
        event_item.id=1;
        event_item.state=1;
        tr.events.push_back(event_item);
        event_item='0;
        event_item.valid=1;
        event_item.kind=CMO_PATH_ERROR_ARRAY_READ;
        event_item.idx=7;
        tr.events.push_back(event_item);
        observer.observe_batch(tr);
        origin=observer.select_read_origin(0,1,31);
        if(!origin.proven||origin.raw!=2'b11) begin detail="S0 current写未优先于s1写旁路"; return 0; end
        observer.observe_batch(batch(31));
        observer.committed_version[observer.slot_key(8,0)]=3;
        tr=batch(32);
        event_item.idx=8;
        tr.events.delete();
        tr.events.push_back(event_item);
        observer.observe_batch(tr);
        observer.committed_version[observer.slot_key(8,0)]=2;
        origin=observer.select_read_origin(0,1,33);
        if(!origin.proven||origin.raw!=2'b01) begin detail="无旁路S1未采用当前committed来源"; return 0; end
        // MainPipe首S1冻结后，即便array变化也必须跨stall保持。
        observer.read_pending_valid[3]=1;
        observer.read_pending_idx[3]=8;
        tr=batch(33);
        event_item='0;
        event_item.valid=1;
        event_item.kind=CMO_PATH_MAIN_PIPE_S1;
        event_item.way=1;
        event_item.qual=1;
        event_item.actual_by_way=1;
        tr.events.push_back(event_item);
        observer.observe_batch(tr);
        observer.committed_version[observer.slot_key(8,0)]=3;
        tr=batch(34);
        event_item.qual=2;
        tr.events.push_back(event_item);
        observer.observe_batch(tr);
        if(observer.main_s2_flag.raw!=2'b01||!observer.main_s2_flag.proven) begin
            detail="MainPipe首S1来源未跨stall保持"; return 0;
        end
        // 原子最终错误必须OR refill与slot两项，miss/replay不能提前建立终态。
        observer.transport_by_source[1]=source;
        // 此旧单元场景显式构造已内部消费状态；真实缓冲边界由下方新场景逐事件证明。
        observer.delivered_by_source[1]='0;
        observer.delivered_by_source[1].source=source;
        observer.delivered_by_source[1].beat_mask=2'b11;
        observer.delivered_by_source[1].beat0_sample=15;
        observer.delivered_by_source[1].beat1_sample=20;
        observer.atomic_owner='0;
        observer.atomic_owner.valid=1;
        observer.atomic_owner.uid=13;
        observer.atomic_owner.epoch=3;
        observer.atomic_owner.rob=9'h23;
        tr=batch(35);
        event_item='0;
        event_item.valid=1;
        event_item.kind=CMO_PATH_MAIN_PIPE_S2;
        event_item.qual=1;
        event_item.raw=2'b01;
        tr.events.push_back(event_item);
        event_item.kind=CMO_PATH_MAIN_PIPE_REFILL;
        event_item.raw=2'b11;
        event_item.id=1;
        event_item.addr=64'(line);
        tr.events.push_back(event_item);
        observer.observe_batch(tr);
        tr=batch(36);
        event_item='0;
        event_item.valid=1;
        event_item.kind=CMO_PATH_MAIN_ATOMIC_RESPONSE;
        event_item.aux=2;
        event_item.state=3;
        event_item.raw=2'b11;
        event_item.raw_extra=2'b01;
        tr.events.push_back(event_item);
        observer.observe_batch(tr);
        if(!observer.query(13,3,9'h23,0,36,1,raw,control_sample,proven,query_detail)||proven) begin
            detail="原子在真实latch控制拍之前提前形成终态"; return 0;
        end
        // DCache实际寄存Main响应一拍后，AtomicsUnit才接受最终响应。
        tr=batch(37);
        event_item.kind=CMO_PATH_ATOMIC_RESPONSE;
        event_item.state=0;
        event_item.rob=9'h23;
        tr.events.push_back(event_item);
        observer.observe_batch(tr);
        memblock_sync_pkg::publish_cache_error_control(36,0,1'b1);
        // 顶层当拍已经变为0，但内部state6仍使用前2拍输入1。
        memblock_sync_pkg::publish_cache_error_control(38,0,1'b0);
        tr=batch(38);
        event_item.qual=1;
        event_item.kind=CMO_PATH_ATOMIC_LATCH_CONTROL;
        event_item.raw=2'b11;
        tr.events.push_back(event_item);
        observer.observe_batch(tr);
        if(!observer.query(13,3,9'h23,0,38,1,raw,control_sample,proven,query_detail)||
            !proven||raw!=2'b11||control_sample!=36) begin detail="原子refill与slot独立贡献未OR"; return 0; end
        if(!memblock_sync_pkg::read_cache_error_control(control_sample,csr_control)||!csr_control.enable)
            begin detail="原子没有使用state6前2拍的顶层CSR1";return 0;end
        // 相反方向：顶层当拍变1，state6仍应读取前2拍的0；实际gate仅作交叉检验。
        memblock_sync_pkg::publish_cache_error_control(50,0,1'b0);
        memblock_sync_pkg::publish_cache_error_control(52,0,1'b1);
        if(!observer.resolve_atomic_control(52,0,csr_input_sample)||csr_input_sample!=50 ||
            !memblock_sync_pkg::read_cache_error_control(csr_input_sample,csr_control)||csr_control.enable)
            begin detail="原子CSR0到1变化偏移两拍证明失败";return 0;end
        if(observer.resolve_atomic_control(2,0,csr_input_sample)||csr_input_sample!=0)
            begin detail="原子sample不足2发生下溢或错误授权";return 0;end
        observer.atomic_owner.uid=14;
        observer.atomic_owner.rob=9'h24;
        tr=batch(39);
        event_item.kind=CMO_PATH_ATOMIC_RESPONSE;
        event_item.state=3;
        event_item.rob=9'h24;
        tr.events.push_back(event_item);
        observer.observe_batch(tr);
        if(!observer.query(14,3,9'h24,0,39,1,raw,control_sample,proven,query_detail)||proven) begin
            detail="原子miss/replay被当成最终响应"; return 0;
        end
        // Load direct denied与MSHR corrupt-only应同时给出AF、HE；同拍新S2不能覆盖旧S3。
        old_owner='0;
        old_owner.valid=1;
        old_owner.uid=11;
        old_owner.epoch=3;
        old_owner.rob=9'h21;
        old_owner.lq=8'h12;
        new_owner=old_owner;
        new_owner.uid=12;
        new_owner.rob=9'h22;
        new_owner.lq=8'h13;
        fixture.owner_by_rob[old_owner.rob]=old_owner;
        fixture.owner_by_rob[new_owner.rob]=new_owner;
        observer.forward_pending[0].valid=1;
        observer.forward_pending[0].owner=old_owner;
        observer.forward_pending[0].sample=39;
        observer.forward_pending[0].direct=observer.clean_origin(39);
        observer.forward_pending[0].direct.raw=2'b11;
        observer.forward_pending[0].mshr=observer.clean_origin(39);
        observer.forward_pending[0].mshr.raw=2'b01;
        tr=batch(40);
        event_item='0;
        event_item.valid=1;
        event_item.kind=CMO_PATH_LOAD_S2;
        event_item.owner_valid=1;
        event_item.rob=old_owner.rob;
        event_item.lq=old_owner.lq;
        event_item.qual=16'h003f;
        event_item.raw=2'b11;
        event_item.raw_extra=2'b01;
        tr.events.push_back(event_item);
        observer.observe_batch(tr);
        observer.forward_pending[0].valid=1;
        observer.forward_pending[0].owner=new_owner;
        observer.forward_pending[0].sample=40;
        tr=batch(41);
        event_item='0;
        event_item.valid=1;
        event_item.kind=CMO_PATH_LOAD_S3;
        event_item.owner_valid=1;
        event_item.rob=old_owner.rob;
        event_item.lq=old_owner.lq;
        event_item.qual=16'h001f;
        tr.events.push_back(event_item);
        event_item.kind=CMO_PATH_LOAD_S2;
        event_item.owner_valid=1;
        event_item.rob=new_owner.rob;
        event_item.lq=new_owner.lq;
        event_item.qual=16'h003c;
        tr.events.push_back(event_item);
        observer.observe_batch(tr);
        if(!observer.query_load_exception_bits(11,3,old_owner.rob,old_owner.lq,41,
            expected_af,expected_he,control_sample,proven,query_detail)||!proven||
            !expected_af||!expected_he||control_sample!=41) begin
            detail="Load独立AF/HE或同拍旧S3/新S2身份失败"; return 0;
        end
        // 首段mabuf返回独立归档，错误PA或错误响应sample不能借同owner授权。
        observer.load_s2_pending[0].valid=1;
        observer.load_s2_pending[0].proven=1;
        observer.load_s2_pending[0].owner=old_owner;
        observer.load_s2_pending[0].expected_load_af=1;
        observer.load_s2_pending[0].data_sample=41;
        observer.load_s2_pending[0].raw=2'b11;
        tr=batch(42);
        event_item='0;
        event_item.valid=1;
        event_item.kind=CMO_PATH_LOAD_S3;
        event_item.owner_valid=1;
        event_item.rob=old_owner.rob;
        event_item.lq=old_owner.lq;
        event_item.addr=64'(line)+16'hff8;
        event_item.mask=64'hff00;
        event_item.qual=16'h03c7;
        tr.events.push_back(event_item);
        observer.observe_batch(tr);
        if(!observer.query_first_split_error(11,3,old_owner.rob,old_owner.lq,
            64'(line)+16'hffc,4,41,42,44,expected_af,expected_he,control_sample,proven,query_detail)) begin
            // 调用上界44尚未到达水位，属于合法等待；先推进空批次。
            observer.observe_batch(batch(43));
            tr=batch(44); observer.observe_batch(tr);
        end
        if(!observer.query_first_split_error(11,3,old_owner.rob,old_owner.lq,
            64'(line)+16'hffc,4,41,42,44,expected_af,expected_he,control_sample,proven,query_detail)||
            !proven||!expected_af) begin detail="首段真实mabuf错误证据遗漏";return 0;end
        if(!observer.query_first_split_error(11,3,old_owner.rob,old_owner.lq,
            64'(line)+16'hfc0,4,41,42,44,expected_af,expected_he,control_sample,proven,query_detail)||
            proven) begin detail="首段未覆盖PA字节被错误授权";return 0;end
        if(!observer.query_first_split_error(11,3,old_owner.rob,old_owner.lq,
            64'(line)+16'hffc,4,40,41,44,expected_af,expected_he,control_sample,proven,query_detail)||
            proven) begin detail="首段错误sample被错误授权";return 0;end
        // 正常两段也必须经mabuf实际返回累积，最终段才形成正常完成来源事实。
        old_owner.uid=15;
        old_owner.rob=9'h25;
        old_owner.lq=8'h15;
        fixture.owner_by_rob[old_owner.rob]=old_owner;
        observer.load_s2_pending[0]='0;
        observer.load_s2_pending[0].valid=1;
        observer.load_s2_pending[0].proven=1;
        observer.load_s2_pending[0].owner=old_owner;
        observer.load_s2_pending[0].data_sample=44;
        tr=batch(45);
        event_item='0;
        event_item.valid=1;
        event_item.kind=CMO_PATH_LOAD_S3;
        event_item.owner_valid=1;
        event_item.rob=old_owner.rob;
        event_item.lq=old_owner.lq;
        event_item.addr=64'(line)+16'hff8;
        event_item.mask=64'hff00;
        event_item.qual=16'h03c7;
        tr.events.push_back(event_item);
        observer.observe_batch(tr);
        if(!observer.query(15,3,old_owner.rob,old_owner.lq,45,0,raw,control_sample,proven,query_detail)||proven) begin
            detail="正常split首段提前产生最终完成事实";return 0;
        end
        // 第二段是新的真实S2消费，不能复用已被首段S3消费的valid。
        observer.load_s2_pending[0]='0;
        observer.load_s2_pending[0].valid=1;
        observer.load_s2_pending[0].proven=1;
        observer.load_s2_pending[0].owner=old_owner;
        observer.load_s2_pending[0].data_sample=45;
        tr=batch(46);
        event_item.addr=64'(line)+16'h1000;
        event_item.mask=64'h000f;
        event_item.qual=16'h07c7;
        tr.events.push_back(event_item);
        observer.observe_batch(tr);
        if(!observer.query(15,3,old_owner.rob,old_owner.lq,46,0,raw,control_sample,proven,query_detail)||
            !proven||raw!=0||control_sample!=46) begin detail="正常split两段来源没有闭环";return 0;end
        if(observer.query(99,3,0,0,47,0,raw,control_sample,proven,query_detail)) begin
            detail="未到水位被误报为证据完备"; return 0;
        end
        if(!observer.query(99,3,0,0,46,0,raw,control_sample,proven,query_detail)||proven) begin
            detail="水位覆盖后的缺证据未明确失败"; return 0;
        end
        if(!test_split_fault_va(query_detail)) begin detail=query_detail;return 0;end
        if(!test_fast_continuous(query_detail)) begin detail=query_detail;return 0;end
        if(!test_fast_base_lifetime(query_detail)) begin detail=query_detail;return 0;end
        if(!test_fast_stall_kill(query_detail)) begin detail=query_detail;return 0;end
        if(!test_fast_owner_isolation(query_detail)) begin detail=query_detail;return 0;end
        if(!test_atomic_registered_transport(query_detail)) begin detail=query_detail;return 0;end
        if(!test_prefetch_error_suppression(query_detail)) begin detail=query_detail;return 0;end
        if(!test_tlbuffer_transport(query_detail)) begin detail=query_detail;return 0;end
        detail="direct offer/source-generation、已fire边界、逐way旁路、Main首S1保持、原子真实寄存拍/CSR/双贡献及重放、Load独立贡献及首段/正常split、fast连续运输/停顿/取消/base隔离/缺证据/owner/reset/release通过";
        return 1;
    endfunction
endclass
`endif
