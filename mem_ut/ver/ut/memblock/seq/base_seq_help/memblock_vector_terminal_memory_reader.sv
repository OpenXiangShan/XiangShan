`ifndef MEMBLOCK_VECTOR_TERMINAL_MEMORY_READER__SV
`define MEMBLOCK_VECTOR_TERMINAL_MEMORY_READER__SV
// 抽象职责：在向量stop提交当下直接复核所有共享写者的batch，不复制写账本。
class memblock_vector_terminal_shared_memory_reader extends memblock_vector_terminal_memory_reader;
    virtual function bit shared_batches_empty();
        return mem_access_base_sequence::dcache_write_batch.size()==0 &&
               mem_access_base_sequence::uncache_write_batch.size()==0;
    endfunction
endclass
`endif
