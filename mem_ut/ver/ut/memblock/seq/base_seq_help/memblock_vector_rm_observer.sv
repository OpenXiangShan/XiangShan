`ifndef MEMBLOCK_VECTOR_RM_OBSERVER__SV
`define MEMBLOCK_VECTOR_RM_OBSERVER__SV

typedef enum {
    VECTOR_RM_ACTIVATE,   // 新runtime已建立；普通replay不会发布此通知。
    VECTOR_RM_CANCEL,     // 当前实例已取消；自身异常仍可在稍后产生异常终态。
    VECTOR_RM_RETIRE,     // 真实终态已确认，runtime和上下文尚未删除。
    VECTOR_RM_TABLE_RESET,// 主表批次已变化；旧任务及留存全部失效。
    VECTOR_RM_RESET      // 物理reset使动态材料失效，不代表向量已恢复执行。
} memblock_vector_rm_notice_e;

// 抽象职责：同步只读观察边界；实现者只能保存RM自有值，不得等待、驱动或回写执行状态。
// 不传框架对象句柄，不建第二份资源账本；没有订阅者时不影响原框架。
virtual class memblock_vector_rm_observer;
    pure virtual function void observe(input memblock_vector_rm_notice_e kind,
        input longint unsigned generation, input memblock_uid_t uid,
        input int unsigned epoch, input memblock_rob_key_t rob);
    virtual function void on_commit(input longint unsigned generation,
        input memblock_commit_event_t event_item);
    endfunction
endclass

`endif
