    typedef struct packed {
        int unsigned checked, loads, stores, faults, fof, failed, incomplete;
        int unsigned load_addr_checked, load_addr_partial, precise_fault_unchecked;
        int unsigned checkpoints, checkpoint_bytes, checkpoint_failed, checkpoint_incomplete;
    } comparison_progress_t;

    typedef struct packed {
        int unsigned position, offset;
        byte unsigned expected_value, actual_value;
    } exact_load_byte_t;

    typedef struct {
        int unsigned different, missing;
        exact_load_byte_t checked_bytes[$];
        int unsigned address_samples;
        bit precise_fault_unchecked;
        string first_difference, first_missing;
    } comparison_result_t;

    typedef bit [47:0] compare_pa_t;
    typedef struct packed {
        int unsigned source_data;
        compare_pa_t pa;
    } compare_store_key_t;
    typedef store_byte_expectation_t compare_store_queue_t[$];

    local bit compare_enabled, compare_releasing;
    local bit compare_scan_done, compare_checkpoint_capacity_lost;
    local int unsigned compare_checkpoints_remaining;
    local comparison_progress_t comparison_progress;
    local bit compare_pending_pa[compare_pa_t];
    localparam int COMPARE_PA_LIMIT = 1048576;
