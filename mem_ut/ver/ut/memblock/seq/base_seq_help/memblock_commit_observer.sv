// 中文注释：提交观察接口只单向传递已批准事实；不提供RM ready/ack或控制许可。
`ifndef MEMBLOCK_COMMIT_OBSERVER__SV
`define MEMBLOCK_COMMIT_OBSERVER__SV

class memblock_store_checkpoint;
    typedef bit [37:0] line_key_t;
    typedef bit [8191:0] line_data_t;
    typedef bit [1023:0] line_mask_t;

    // 中文注释：source在同一完整sample复制实际稀疏三表并置complete；发布后只读。
    // control持有到提交事件交付，随后仅RM持有到该标记比较完成；reset释放旧运行引用。
    bit complete;
    memblock_control_owner_t owner;
    memblock_uid_t uid;
    memblock_rob_key_t rob_key;
    longint unsigned reset_epoch;
    int unsigned dynamic_epoch;
    longint unsigned boundary_sample;
    longint unsigned drain_epoch;
    line_data_t data_by_line[line_key_t];
    line_mask_t valid_by_line[line_key_t];
    line_mask_t corrupt_by_line[line_key_t];

    function bit read_byte(input longint unsigned pa, output byte unsigned value,
                           output bit byte_valid, output bit corrupt);
        line_key_t line_key;
        bit [9:0] byte_offset;
        value = '0;
        byte_valid = 0;
        corrupt = 0;
        if (!complete || pa > 64'h0000_ffff_ffff_ffff) return 0;
        line_key = pa[47:10];
        byte_offset = pa[9:0];
        if (corrupt_by_line.exists(line_key)) corrupt = corrupt_by_line[line_key][byte_offset];
        if (valid_by_line.exists(line_key)) byte_valid = valid_by_line[line_key][byte_offset];
        if (byte_valid && data_by_line.exists(line_key))
            value = data_by_line[line_key][byte_offset*8 +: 8];
        // 中文注释：稳定corrupt是实际证据；空byte保持缺失，禁止回落live overlay。
        return byte_valid || corrupt;
    endfunction
endclass

typedef enum int unsigned {
    MEMBLOCK_COMMIT_NORMAL,
    MEMBLOCK_COMMIT_FAULT,
    MEMBLOCK_COMMIT_CONTROL
} memblock_commit_kind_e;

// 中文注释：非packed值事件包含只读checkpoint句柄；执行身份在退休回收前复制。
typedef struct {
    memblock_uid_t uid;
    memblock_rob_key_t rob_key;
    int unsigned dynamic_epoch;
    longint unsigned reset_epoch;
    int unsigned load_issue_epoch;
    int unsigned sta_issue_epoch;
    int unsigned std_issue_epoch;
    int unsigned replay_seq;
    longint unsigned commit_sample;
    memblock_commit_kind_e kind;
    memblock_store_checkpoint checkpoint;
} memblock_commit_event_t;

virtual class memblock_commit_observer;
    pure virtual function void on_commit(input memblock_commit_event_t event_item);
endclass

// 中文注释：只暴露实际生产完成事实，不引用RM；try_capture未齐只返回false。
virtual class memblock_store_checkpoint_source;
    pure virtual function bit try_capture(input memblock_control_owner_t owner,
        input longint unsigned boundary_sample, output memblock_store_checkpoint checkpoint);
    pure virtual function void release_delivered(input memblock_control_owner_t owner);
    pure virtual function bit has_pending();
    pure virtual function void reset_runtime();
endclass

`endif
