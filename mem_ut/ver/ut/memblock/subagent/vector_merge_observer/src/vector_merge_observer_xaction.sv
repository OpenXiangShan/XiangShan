class vector_merge_observer_xaction extends uvm_sequence_item;
    `uvm_object_utils(vector_merge_observer_xaction)
    memblock_sync_pkg::dispatch_raw_vec_merge_t raw;
    function new(string name="vector_merge_observer_xaction"); super.new(name); endfunction
endclass
