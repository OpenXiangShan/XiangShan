`ifndef VECTOR_MEMORY_ERROR_OBSERVER_SV
`define VECTOR_MEMORY_ERROR_OBSERVER_SV

// 私有实例复用成熟的TL来源/缓存错误运输算法；不修改标量实例或标量算法。
class vector_memory_error_observer extends rm_dcache_error_observer;
    typedef bit [200:0] flow_key_t;
    typedef bit [215:0] byte_key_t;
    typedef struct packed {
        bit proven, denied, corrupt, first_mab_split;
        bit [7:0] lq;
        bit [27:0] va_block;
        longint unsigned sample;
    } error_byte_t;
    // opaque owner只在本观察器使用，使同宏不同DATA/flow不互相覆盖最后结果。
    local int unsigned next_owner = 1;
    local bit trace_enabled;
    local int unsigned owner_by_flow[flow_key_t];
    local memblock_rm_readonly_api::vector_instance_view_t instance_by_owner[int unsigned];
    local error_byte_t bytes_by_key[byte_key_t];

    function new();
        super.new();
        trace_enabled = $test$plusargs("vec_rm_error_trace");
    endfunction

    function flow_key_t flow_key(input memblock_rm_readonly_api::vector_instance_view_t i,
        input bit [7:0] lq, input bit [8:0] uop);
        return {i.table_generation, 64'(i.uid), i.dynamic_epoch, i.rob_key, lq, uop};
    endfunction

    function byte_key_t byte_key(input longint unsigned generation,
        input memblock_uid_t uid, input int unsigned epoch,
        input int unsigned uop, input bit [47:0] pa);
        return {generation, 64'(uid), epoch, 8'(uop), pa};
    endfunction

    virtual function owner_t observe_owner(input cmo_path_probe_t event_item);
        memblock_rm_readonly_api::vector_instance_view_t instance;
        owner_t result;
        flow_key_t key;
        result = '0;
        if (!event_item.owner_valid || !memblock_rm_readonly_api::get().read_vector_error_owner_for_rm(
            event_item.rob, event_item.lq, event_item.op, instance)) return result;
        key = flow_key(instance, event_item.lq, event_item.op);
        if (!owner_by_flow.exists(key)) begin
            owner_by_flow[key] = next_owner++;
            instance_by_owner[owner_by_flow[key]] = instance;
        end
        result.valid = 1;
        result.uid = owner_by_flow[key];
        result.epoch = instance.dynamic_epoch;
        result.rob = event_item.rob; result.lq = event_item.lq;
        return result;
    endfunction

    // MAB takes an exception before considering the replay cause on the same response.
    virtual function bit split_fault_overrides_replay(input cmo_path_probe_t probe,
        input consumption_t source, input longint unsigned sample);
        bit take_fault;
        take_fault = source.valid && source.owner.valid && source.proven &&
            (source.expected_load_af || source.expected_load_he);
        if (trace_enabled && take_fault)
            `uvm_info("VEC_RM_ERROR_TRACE", $sformatf(
                "MAB fault before replay sample=%0d ROB=%h LQ=%h DATA=%0d PA=%h mask=%h AF=%0b HE=%0b",
                sample, probe.rob, probe.lq, probe.op, probe.addr, probe.mask,
                source.expected_load_af, source.expected_load_he), UVM_NONE)
        return take_fault;
    endfunction

    // 每段使用自己的地址和mask；首段不能借末段的PA或合并后的覆盖范围。
    local function void save_byte_facts(input consumption_t fact, input owner_t owner,
        input cmo_path_probe_t event_item, input longint unsigned sample, input bit first_mab_split);
        memblock_rm_readonly_api::vector_instance_view_t instance;
        bit [47:0] base;
        error_byte_t byte_error;
        if (!fact.valid || fact.owner != owner || fact.sample != sample || fact.uop != event_item.op ||
            fact.paddr != event_item.addr || fact.byte_mask != event_item.mask[15:0]) return;
        instance = instance_by_owner[owner.uid];
        base = {fact.paddr[47:4], 4'b0};
        byte_error = '{proven:fact.proven, denied:fact.expected_load_af,
            corrupt:fact.expected_load_he, sample:fact.sample, first_mab_split:first_mab_split,
            lq:event_item.lq, va_block:event_item.aux[31:4]};
        for (int b = 0; b < 16; b++)
            if (fact.byte_mask[b])
                bytes_by_key[byte_key(instance.table_generation, instance.uid, instance.dynamic_epoch, fact.uop, base + 48'(b))] = byte_error;
    endfunction

    // 整批交给原算法一次，随后保存本拍首段和最终贡献，不读WB exception。
    function void consume(input cmo_path_agent_xaction tr);
        owner_t owner;
        consumption_t fact;
        owner_key_t key;
        bit first_mab_split;
        if (tr == null) return;
        if (!initialized || tr.reset_generation != reset_generation || tr.reset_active) begin
            owner_by_flow.delete(); instance_by_owner.delete(); bytes_by_key.delete(); next_owner = 1;
        end
        super.observe_batch(tr);
        if (tr.reset_active) return;
        foreach (tr.events[e]) begin
            if (tr.events[e].kind != CMO_PATH_LOAD_S3) continue;
            owner = observe_owner(tr.events[e]);
            if (trace_enabled)
                `uvm_info("VEC_RM_ERROR_TRACE", $sformatf("sample=%0d ROB=%h LQ=%h DATA=%0d PA=%h mask=%h qual=%h owner=%0d/%0d fact=%0d",
                tr.sample_seq, tr.events[e].rob, tr.events[e].lq, tr.events[e].op, tr.events[e].addr,
                tr.events[e].mask, tr.events[e].qual, owner.valid, owner.uid,
                load_fact_by_owner.exists(owner_key(owner.uid, owner.epoch))), UVM_NONE)
            if (!owner.valid) continue;
            key = owner_key(owner.uid, owner.epoch);
            first_mab_split = first_split_fact_by_owner.exists(key) &&
                first_split_fact_by_owner[key].sample == tr.sample_seq &&
                first_split_fact_by_owner[key].paddr == tr.events[e].addr &&
                first_split_fact_by_owner[key].byte_mask == tr.events[e].mask[15:0] &&
                tr.events[e].qual[6] && tr.events[e].qual[7] && !tr.events[e].qual[10];
            if (first_mab_split)
                save_byte_facts(first_split_fact_by_owner[key], owner, tr.events[e], tr.sample_seq, 1);
            if (!load_fact_by_owner.exists(key)) continue;
            fact = load_fact_by_owner[key];
            if (trace_enabled)
                `uvm_info("VEC_RM_ERROR_TRACE", $sformatf("fact_sample=%0d valid=%0d proven=%0d DATA=%0d PA=%h mask=%h raw=%h",
                    fact.sample, fact.valid, fact.proven, fact.uop, fact.paddr, fact.byte_mask, fact.raw), UVM_NONE)
            save_byte_facts(fact, owner, tr.events[e], tr.sample_seq, first_mab_split);
        end
    endfunction

    function bit read_byte(input memblock_rm_readonly_api::vector_instance_view_t instance,
        input int unsigned uop, input bit [47:0] pa, input longint unsigned commit_sample,
        output error_byte_t view);
        byte_key_t key;
        view = '0;
        key = byte_key(instance.table_generation, instance.uid, instance.dynamic_epoch, uop, pa);
        if (!bytes_by_key.exists(key)) return 0;
        view = bytes_by_key[key];
        return view.proven && view.sample <= commit_sample;
    endfunction

    // 单宏消费扫描有限在途owner/字节集合，保留仍由缓存slot引用的来源版本。
    function void release_instance(input memblock_rm_readonly_api::vector_instance_view_t instance);
        int unsigned id;
        flow_key_t keys[$];
        byte_key_t byte_keys[$];
        foreach (owner_by_flow[k]) begin
            id = owner_by_flow[k];
            if (instance_by_owner[id] == instance) begin
                super.release_completed_owner(memblock_uid_t'(id), instance.dynamic_epoch);
                instance_by_owner.delete(id); keys.push_back(k);
            end
        end
        foreach (keys[i]) owner_by_flow.delete(keys[i]);
        foreach (bytes_by_key[k])
            if (k[215:152] == instance.table_generation && k[151:88] == 64'(instance.uid) &&
                k[87:56] == instance.dynamic_epoch) byte_keys.push_back(k);
        foreach (byte_keys[i]) bytes_by_key.delete(byte_keys[i]);
    endfunction

    // 主表重建只清owner终态，保留物理cache slot仍有效的错误来源。
    function void forget_owners();
        foreach (instance_by_owner[id]) super.release_completed_owner(memblock_uid_t'(id), instance_by_owner[id].dynamic_epoch);
        owner_by_flow.delete(); instance_by_owner.delete(); bytes_by_key.delete();
    endfunction
endclass

`endif
