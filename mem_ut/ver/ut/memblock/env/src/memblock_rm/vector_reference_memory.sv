`ifndef VECTOR_REFERENCE_MEMORY_SV
`define VECTOR_REFERENCE_MEMORY_SV

// 独立物理字节状态；只接收参考写入，不查询DUT的写入overlay。
class vector_reference_memory;
    typedef bit [47:0] pa_t;
    typedef struct packed {
        byte unsigned value;
        longint unsigned table_generation;
        memblock_uid_t uid;
        int unsigned position;
    } written_byte_t;
    // backing缓存和Store效果寿命属于物理内存，不随主表换批或指令释放而清除。
    local byte unsigned initial_bytes[pa_t];
    local written_byte_t written_bytes[pa_t];
    local longint unsigned memory_generation;
    longint unsigned backing_queries, backing_bytes, store_bytes, store_hits;

    function void synchronize(input longint unsigned generation);
        if (memory_generation == generation) return;
        initial_bytes.delete();
        written_bytes.delete();
        memory_generation = generation;
    endfunction

    function void write_byte(input pa_t pa, input byte unsigned value,
        input longint unsigned table_generation, input memblock_uid_t uid,
        input int unsigned position);
        written_bytes[pa] = '{value:value, table_generation:table_generation,
            uid:uid, position:position};
        store_bytes++;
    endfunction

    // 返回0仅代表材料缺失；有效零字节通过显式valid位区分，不代入默认值。
    function bit read_byte(input pa_t pa, output byte unsigned value,
        output bit from_store, output written_byte_t producer);
        memblock_rm_readonly_api::memory_read_view_t backing;
        memblock_rm_readonly_api::mem_line_mask_t mask;
        pa_t block;
        value = 0; from_store = 0; producer = '0;
        if (written_bytes.exists(pa)) begin
            producer = written_bytes[pa]; value = producer.value;
            from_store = 1; store_hits++;
            return 1;
        end
        if (!initial_bytes.exists(pa)) begin
            // 每次读取一个已有1024B软件块，避免每元素重复调用1024位mask扫描。
            block = {pa[47:10], 10'b0};
            mask = '1;
            backing_queries++;
            if (!memblock_rm_readonly_api::get().try_read_initialized_backing_for_rm(block, mask, backing) ||
                !backing.valid || !backing.data_valid || backing.corrupt) return 0;
            for (int b = 0; b < 1024; b++) begin
                if (!backing.byte_valid[b]) return 0;
                initial_bytes[block + pa_t'(b)] = backing.data[b*8 +: 8];
            end
            backing_bytes += 1024;
        end
        value = initial_bytes[pa];
        return 1;
    endfunction

    function int unsigned written_count(); return written_bytes.num(); endfunction
    function longint unsigned generation(); return memory_generation; endfunction
endclass

`endif
