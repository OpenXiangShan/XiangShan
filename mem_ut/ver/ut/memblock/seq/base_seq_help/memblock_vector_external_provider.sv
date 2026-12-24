`ifndef MEMBLOCK_VECTOR_EXTERNAL_PROVIDER__SV
`define MEMBLOCK_VECTOR_EXTERNAL_PROVIDER__SV
// 抽象职责：保存DCache固定16项值型摘要，只为向量watchdog提供只读资格，不调度响应。
class memblock_vector_external_snapshot_provider extends memblock_vector_external_provider;
    // publisher首次发布锁存，退出/reset撤销valid；字段内容变化才递增version，sample推进不算进展。
    uvm_object publisher_owner;
    memblock_vector_external_response_t snapshot[16];
    // 新snapshot先撤旧窗口；唯一publisher重新发布本轮值，失效不影响原响应摘要。
    memblock_vector_service_window_t service_window;
    memblock_vector_pre_a_root_t pre_a_root;
    bit [15:0] queue_valid;
    bit [15:0][4:0] queue_rank;
    bit valid,blocked;
    longint unsigned sample,raw,reset_id,owner_id,revision;
    virtual function void publish(input uvm_object publisher,
        input memblock_vector_external_response_t records[16],
        input longint unsigned sample_seq,raw_version,reset_epoch,owner_generation,
        input bit d_backpressured);
        service_window='0;
        pre_a_root='0;
        queue_valid='0;queue_rank='0;
        if(publisher==null) return;
        if(publisher_owner==null) publisher_owner=publisher;
        if(publisher_owner!=publisher) begin valid=0;revision++;return;end
        if(!valid || raw!=raw_version || reset_id!=reset_epoch || owner_id!=owner_generation) revision++;
        foreach(snapshot[i]) if(snapshot[i]!=records[i]) begin snapshot[i]=records[i];revision++;end
        valid=sample_seq!=0;sample=sample_seq;raw=raw_version;
        reset_id=reset_epoch;owner_id=owner_generation;blocked=d_backpressured;
        // 原向量发布同步通知；observer或provider谁后完成谁封存，不改变任何响应排期。
        if(common_data_transaction::m_inst!=null) begin
            common_data_transaction::m_inst.observe_vector_scalar_replay_bindings(sample_seq);
            common_data_transaction::m_inst.observe_vector_scalar_mab_binding(sample_seq);
        end
    endfunction
    virtual function void publish_service_window(input uvm_object publisher,
        input memblock_vector_service_window_t window);
        service_window='0;
        if(publisher!=publisher_owner || !valid || !window.valid || window.sample_seq!=sample ||
           window.raw_version!=raw || window.reset_epoch!=reset_id || window.owner_generation!=owner_id) return;
        service_window=window;
    endfunction
    virtual function bit read_service_window(output memblock_vector_service_window_t window);
        window=service_window;
        return valid && window.valid && window.sample_seq==sample && window.raw_version==raw &&
            window.reset_epoch==reset_id && window.owner_generation==owner_id;
    endfunction
    virtual function void publish_pre_a_root(input uvm_object publisher,
        input memblock_vector_pre_a_root_t root);
        pre_a_root='0;
        if(publisher!=publisher_owner || !valid || !root.complete || root.sample_seq!=sample ||
           root.raw_version!=raw || root.reset_epoch!=reset_id || root.owner_generation!=owner_id) return;
        pre_a_root=root;
    endfunction
    virtual function bit read_pre_a_root(output memblock_vector_pre_a_root_t root);
        root=pre_a_root;
        return valid && root.complete && root.sample_seq==sample && root.raw_version==raw &&
            root.reset_epoch==reset_id && root.owner_generation==owner_id;
    endfunction
    virtual function void publish_queue_ranks(input uvm_object publisher,
        input bit [15:0] valid_mask,input bit [15:0][4:0] ranks,
        input longint unsigned sample_seq,raw_version,reset_epoch,owner_generation);
        if(publisher!=publisher_owner || !valid || sample_seq!=sample || raw_version!=raw ||
           reset_epoch!=reset_id || owner_generation!=owner_id) begin
            queue_valid='0;queue_rank='0;return;
        end
        queue_valid=valid_mask;
        for(int unsigned i=0;i<16;i++)
            queue_rank[i]=valid_mask[i]?ranks[i]:'0;
    endfunction
    virtual function bit read_queue_rank(input int unsigned source,output bit [4:0] rank);
        rank='0;
        if(source>=16 || !valid || !queue_valid[source] || queue_rank[source]>=16) return 0;
        rank=queue_rank[source];return 1;
    endfunction
    virtual function void invalidate(input uvm_object publisher);
        if(publisher_owner!=null && publisher_owner!=publisher) return;
        if(valid) revision++;
        valid=0;service_window='0;pre_a_root='0;queue_valid='0;queue_rank='0;
    endfunction
    virtual function bit healthy(input longint unsigned sample_seq);
        return valid && !blocked && sample<=sample_seq && sample_seq-sample<=1 &&
            raw==memblock_sync_pkg::vector_flow_observation_version &&
            reset_id==mem_access_base_sequence::l2_response_reset_epoch &&
            owner_id==mem_access_base_sequence::dcache_owner_generation &&
            !memblock_sync_pkg::l2tlb_reset_active();
    endfunction
    virtual function longint unsigned version();return revision;endfunction
    virtual function longint unsigned published_sample();return valid?sample:0;endfunction
    virtual function bit response_domain_current(input memblock_vector_external_response_t record);
        return record.reset_epoch==mem_access_base_sequence::l2_response_reset_epoch &&
            record.owner_generation==mem_access_base_sequence::dcache_owner_generation;
    endfunction
    virtual function bit read_source(input int unsigned source,
        output memblock_vector_external_response_t record);
        record='0;
        if(source>=16 || !valid) return 0;
        record=snapshot[source];return record.valid;
    endfunction
endclass
`endif
