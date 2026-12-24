// 仅诊断依赖反转：具体实现后编译于seq_pkg；普通class不参与UVM对象随机重播种。
virtual class vector_scalar_cache_owner_reader;
    pure virtual function bit read_owner(input bit rob_flag,input bit [7:0] rob_value,
        input bit lq_flag,input bit [6:0] lq_value,input int unsigned sample_flush_epoch,
        output memblock_sync_pkg::vector_scalar_cache_owner_t owner);
    pure virtual function void note_publication(input longint unsigned sample_seq);
    // 独立MAB只读合同不依赖LQ映射；默认拒绝，不扩大原Replay reader语义。
    virtual function bit read_mab_owner(input bit rob_flag,input bit [7:0] rob_value,
        input bit [63:0] original_vaddr,input int unsigned sample_flush_epoch,
        output memblock_sync_pkg::vector_scalar_cache_owner_t owner);
        owner='0;return 0;
    endfunction
endclass
class vector_merge_observer_cfg extends uvm_object;
    `uvm_object_utils(vector_merge_observer_cfg)
    // 默认关闭，只有持有第八章事件服务的test拓扑显式开启，避免输入专项留下无人消费的raw。
    // build期由basicTest的场景拓扑设置，运行期仍服从公共capture/reset，不驱动RTL。
    bit capture_enabled=0;
    // env注入只读桥；capture关闭时不调用，空句柄只拒绝新诊断、不影响原flow。
    vector_scalar_cache_owner_reader scalar_owner_reader;
    function new(string name="vector_merge_observer_cfg"); super.new(name); endfunction
endclass
