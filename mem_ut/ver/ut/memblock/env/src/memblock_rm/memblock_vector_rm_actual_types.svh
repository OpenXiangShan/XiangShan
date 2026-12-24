    typedef memblock_rm_readonly_api::vector_instance_view_t actual_instance_t;
    typedef struct packed {
        longint unsigned sample, reset_epoch;
        int unsigned flush_epoch, data_index, sq_offset, attempt;
        bit has_data_index;
        memblock_sq_key_t sq;
        cmo_path_probe_t raw;
    } actual_path_t;
    typedef actual_path_t actual_path_queue_t[$];

    typedef struct {
        memblock_rm_readonly_api::vector_retained_view_t terminal;
        memblock_rm_readonly_api::backend_exception_address_view_t exception_address;
        longint unsigned reset_epoch, commit_sample;
        bit path_capture_lost;
        actual_path_queue_t events;
    } actual_result_t;

    local bit actual_stage_enabled;
    local actual_path_queue_t actual_paths[actual_instance_t];
    local bit actual_path_loss[actual_instance_t];
    local memblock_rm_readonly_api::backend_exception_address_view_t actual_exceptions[actual_instance_t];
    local memblock_store_checkpoint actual_checkpoints[memblock_uid_t];
    local longint unsigned actual_checkpoint_generation;
    local longint unsigned actual_sample;
    localparam int ACTUAL_EVENTS_PER_INSTANCE = 1024;
    localparam int ACTUAL_CHECKPOINT_LIMIT = 4;
    uvm_analysis_imp_vector_actual#(cmo_path_agent_xaction, memblock_vector_rm) actual_path_port;
