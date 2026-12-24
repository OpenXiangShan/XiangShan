`ifndef MEMBLOCK_VECTOR_RM__SV
`define MEMBLOCK_VECTOR_RM__SV

typedef class memblock_vector_rm;
`uvm_analysis_imp_decl(_vector_actual)
`include "vector_reference_memory.sv"
`include "vector_memory_error_observer.sv"

// 窄适配器将公共同步通知交给env中的独立RM，不承担任何驱动职责。
class memblock_vector_rm_subscription extends memblock_vector_rm_observer;
    local memblock_vector_rm owner;
    function new(input memblock_vector_rm owner);
        this.owner = owner;
    endfunction
    extern virtual function void observe(input memblock_vector_rm_notice_e kind,
        input longint unsigned generation, input memblock_uid_t uid,
        input int unsigned epoch, input memblock_rob_key_t rob);
    extern virtual function void on_commit(input longint unsigned generation,
        input memblock_commit_event_t event_item);
endclass

class memblock_vector_rm extends uvm_component;

    // build_phase取得共享只读入口；仅供本组件查询，不持有框架内部表项句柄。
    local memblock_rm_readonly_api readonly_api;

    // 发现时按主表op_class分类；不从RTL的写回信号反推访问方向。
    typedef enum {
        VECTOR_TASK_LOAD,  // 向量读取任务，后续产生寄存器/异常期望。
        VECTOR_TASK_STORE  // 向量写入任务，后续走独立的Store检查路径。
    } task_kind_e;

    // 仅描述9.5.2静态计划阶段；READY须满足对应方向的完整契约，不是RM PASS。
    typedef enum {
        VECTOR_PLAN_WAIT_INPUT,     // 向量任务已发现，等待9.5.1静态输入。
        VECTOR_PLAN_BUILDING,       // 已接收静态材料，后续算法尚未全部完成。
        VECTOR_PLAN_READY,          // 完整计划已发布，后续阶段才可消费。
        VECTOR_PLAN_UNSUPPORTED,    // 输入超出当前支持域，不能解释成零访问。
        VECTOR_PLAN_ERROR,          // 输入或计算出错，保存原因，不无限重试。
        VECTOR_PLAN_NOT_APPLICABLE, // 保留历史枚举；当前已支持Load/Store都须建立计划。
        VECTOR_PLAN_RELEASED        // 消费者显式释放材料，不能重新启动旧任务。
    } access_plan_state_e;

    typedef enum {
        VECTOR_POSITION_UNCLASSIFIED, // 尚未分类，不能作为有效计划记录发布。
        VECTOR_POSITION_ACTIVE,       // 普通Load/Store的有效候选内存访问。
        VECTOR_POSITION_MASK_OFF,     // 原VL内被mask关闭，不访问内存。
        VECTOR_POSITION_TAIL,         // 原VL外的目的位置，包含分数容量余部。
        VECTOR_POSITION_NO_BODY,      // VL=0，无目的更新，不能套用tail agnostic。
        VECTOR_POSITION_FOF_CANDIDATE // 按原VL/mask形成，后续参考异常决定有效前缀。
    } position_kind_e;

    typedef enum {
        VECTOR_COORD_ELEMENT,  // 普通、whole和FOF使用宏内全局元素序号。
        VECTOR_COORD_MASK_BYTE // mask-load使用目的寄存器内的打包字节序号。
    } position_coord_e;

    typedef enum {
        VECTOR_RESULT_UNRESOLVED, // 还未确定策略，不代表任意数据均合法。
        VECTOR_RESULT_MEMORY,     // 预期来自参考内存；FOF候选还需后续收敛。
        VECTOR_RESULT_KEEP_OLD,   // undisturbed，后续按成员原src2恢复。
        VECTOR_RESULT_OLD_OR_ONES,// 普通agnostic，只允许旧值或全1。
        VECTOR_RESULT_NO_UPDATE,  // Load的VL=0等不更新目的位置。
        VECTOR_RESULT_STORE_WRITE, // Store候选写入，尚未经过翻译/异常效果裁剪。
        VECTOR_RESULT_STORE_SKIP   // Store不写位置，不套用Load旧值/agnostic策略。
    } position_result_e;

    // 第二/三部分填充的统一记录；不访问位置也保留，但不伪造来源DATA或有效VA。
    // 分类后补来源/VA/逻辑结果坐标；只有完整计划READY才可供后续阶段消费。
    typedef struct {
        position_coord_e coord;       // 元素还是mask字节，由类型解释阶段设置。
        int unsigned position_idx;    // 宏内全局位置，跨DATA不重新从0编号。
        position_kind_e kind;
        position_result_e result_policy;
        bit needs_memory;             // 分类阶段设置；只有有效/候选访问才能为1。
        int unsigned width_bytes;     // 语义数据宽度，不是index宽度或页片段大小。
        bit source_valid;             // 为1时source_data_uop才指向有效DATA成员。
        int unsigned source_data_uop;
        bit index_valid;              // indexed定位完成后置1，其余形式不使用以下索引字段。
        int unsigned index_slot, index_width_bytes;
        bit [63:0] index_value;        // 原始无符号字节偏移，不能按数据宽度缩放。
        bit signed [127:0] byte_offset; // 后续VA计算的宽中间值，保留负stride语义。
        bit va_valid;                 // 仅在完整VA算出后置1；inactive位置始终为0。
        bit [63:0] vaddr;             // RV64完整VA，页拆分和规范地址判断留9.5.3。
        bit result_valid;             // 逻辑目标坐标完成后置1，不表示预期数据已生成。
        int unsigned result_reg, result_byte; // 逻辑寄存器及其内部字节，不是pdest。
        bit [7:0] contributing_data_uops; // 当前记录的已知来源位；不等于9.5.5的完整WB投影，tail保持0。
        // 仅有效Store位置由map设置；其它位置保持清零，release/reset随整个计划清除。
        // write_data的低width_bytes字节是VA起始的原始字节，不是SQ广播/对齐格式。
        bit write_data_valid;
        int unsigned write_source_byte; // source_data_uop对应src2中的起始字节，不是index槽。
        bit [63:0] write_data;
    } access_position_t;

    // 一条宏的静态几何，不含动态epoch/ROB资格；状态由task.access_plan_state管理。
    // start_access_plans填头部，第二/三部分补记录和计数，第四部分完成原子发布。
    typedef struct {
        longint unsigned table_generation;
        memblock_uid_t uid;
        task_kind_e kind;             // 构建时固定方向，发布/读取核验，不能混用Load/Store契约。
        memblock_vec_form_e form;
        memblock_vec_mode_e mode;
        int unsigned input_vl, data_uop_num, lsq_flow_reservation; // 直接读输入，不重推D/F。
        bit fof, ordered;             // 保留候选/顺序义务，不证明RTL实际行为。
        // 分类时从零累计；active不含FOF，candidate仅统计FOF候选，均不是实际请求次数。
        int unsigned active_access_count, candidate_access_count;
        access_position_t positions[]; // 包含inactive；空数组在BUILDING时不代表合法零访问。
    } access_plan_t;

    typedef enum {
        VECTOR_ADDRESS_NOT_STARTED,    // 尚未模拟提交，不进行动态翻译。
        VECTOR_ADDRESS_READY,          // 已保存PA/局部异常，不代表取数或比较通过。
        VECTOR_ADDRESS_ERROR,          // 捕获输入或求值失败，不能当成架构异常。
        VECTOR_ADDRESS_NOT_APPLICABLE  // 保留给无地址求值语义的任务，不用于已支持Store。
    } address_state_e;

    typedef struct packed {
        bit evaluated, pa_valid;       // evaluated区分未求值与无异常；PA只在翻译成功后有效。
        bit [63:0] vaddr, effective_vaddr, paddr;
        bit [23:0] exception_vec;
        bit [1:0] pbmt;
        bit uncache, uncache_af; // 物理属性和有效 PBMT 决定路径，标量及向量分别判定异常。
        bit mapping_used;              // Bare/地址预检不查页表；其它情况记录页项代次。
        bit reference_missing;         // Store独立异常后的缺映射后缀；不是正常或无写效果。
        longint unsigned entry_generation;
        bit [47:0] permission_base;
        int unsigned permission_size;
    } address_byte_t;

    typedef struct {
        int unsigned position_idx, source_data_uop, width_bytes;
        bit needs_memory, skipped_after_fault; // 仅独立参考异常可排除后缀，不使用RTL故障位置。
        address_byte_t bytes_by_offset[];
    } address_position_t;

    typedef struct {
        bit valid, fault_commit;        // valid为候选完整；fault_commit只记通知类型，不生成期望。
        memblock_rm_readonly_api::vector_instance_view_t instance;
        longint unsigned reset_epoch, commit_sample;
        address_position_t positions[];
        int unsigned evaluated_bytes, mapped_pages, permission_queries;
        int unsigned missing_suffix_bytes; // 后续效果消费者不得把未求值字节视为不写。
        bit has_local_fault;
        bit pending_mab_suffix;
        int unsigned pending_position, pending_byte;
        bit [63:0] pending_va;
    } address_candidate_t;

    typedef enum {
        VECTOR_MEMORY_WAIT,     // 等待程序序轮到/真实终态及必要消费证据，不轮询未来映射。
        VECTOR_MEMORY_READY,    // 本实例字节/效果已固定，尚未经过阶段消费者或最终checker。
        VECTOR_MEMORY_ERROR,    // 材料或独立边界不一致；不能改成正常/无写入。
        VECTOR_MEMORY_CONSUMED  // 消费者确认当前阶段后前移UID，不表示完整架构check通过。
    } memory_state_e;

    typedef struct packed {
        bit valid, from_store, denied, corrupt;
        bit [47:0] paddr;
        byte unsigned value;
        memblock_uid_t producer_uid;
        longint unsigned producer_table_generation;
        int unsigned producer_position;
    } memory_byte_t;
    typedef struct {
        int unsigned position_idx;
        memory_byte_t bytes_by_offset[];
    } memory_position_t;
    typedef struct {
        bit valid, is_store, fault;
        memblock_rm_readonly_api::vector_instance_view_t instance;
        longint unsigned reset_epoch, memory_generation;
        bit fault_position_valid;
        int unsigned fault_position;
        bit [23:0] expected_exception;
        int unsigned data_bytes, write_bytes, store_source_bytes, backing_source_bytes;
        memory_position_t positions[];
    } memory_candidate_t;

    localparam int RESULT_BYTES = MEMBLOCK_DUT_VLEN / 8;
    typedef struct packed {
        int unsigned vuop_idx, result_reg, wb_vl;
        bit [7:0] pdest;
        bit vec_wen, v0_wen, vl_wen;
        // WB 的 vmask 是目的寄存器内的元素位。字节检查使用另一份掩码。
        bit [RESULT_BYTES-1:0] wb_element_mask;
        bit [MEMBLOCK_DUT_VLEN-1:0] data, old_data;
        bit [RESULT_BYTES-1:0] fixed_bytes, fof_prefix_bytes;
    } load_data_expectation_t;

    typedef struct packed {
        int unsigned result_reg, result_byte, width_bytes, source_data;
        position_result_e policy; // 普通 agnostic 按整元素使用旧值或全1。
        bit source_valid, fault_region, fof_vl_dependent;
        bit [7:0] old_data_sources; // 通过对应 DATA 的 src2 解释旧值，不任取其中一个。
    } load_position_expectation_t;

    typedef enum { STORE_EXPECT_WRITE, STORE_MASK_OFF, STORE_TAIL, STORE_NO_BODY,
                   STORE_FAULT_SUPPRESSED } store_byte_policy_e;
    typedef struct packed {
        store_byte_policy_e policy;
        int unsigned position, byte_offset, source_data;
        bit source_valid, pa_known;
        bit [47:0] pa;
        byte unsigned value;
    } store_byte_expectation_t;

    typedef struct {
        bit valid, is_store, is_fof;
        memblock_rm_readonly_api::vector_instance_view_t instance;
        longint unsigned reset_epoch, memory_generation;
        int unsigned data_count, fault_position, expected_vstart;
        bit local_fault, trap, tail_expected;
        bit [23:0] local_exception, trap_exception;
        int unsigned initial_vl, min_final_vl, max_final_vl;
        load_data_expectation_t load_data[];
        load_position_expectation_t load_positions[];
        store_byte_expectation_t store_bytes[];
        store_byte_expectation_t store_final[]; // 每个 PA 一个最终赢家，保留该赢家的来源。
    } result_expectation_t;

    typedef struct packed {
        int unsigned loads, stores, consumed;
    } result_progress_t;

    typedef struct {
        memblock_commit_event_t event_item;
        longint unsigned memory_generation; // 捕获时绑定物理内存寿命，禁止重建后重算旧提交。
        memblock_rm_readonly_api::main_transaction_view_t main_input;
        bit [63:0] scalar_store_data; // 提交窗口按既有STD输入契约固定，不修改原覆盖有效位。
        address_candidate_t scalar_address;
        memory_state_e state;
        string reason;
    } memory_commit_t;
    typedef struct packed {
        memblock_uid_t next_uid;
        int unsigned captured, ready, consumed, scalar_stores, scalar_special, scalar_skips, errors;
    } memory_progress_t;

    // 中文注释：这里只表示输入准备状态，READY不是期望计算完成，更不是检查PASS。
    typedef struct {
        memblock_uid_t uid;                     // 主表索引，一个任务对应一条宏指令。
        longint unsigned table_generation;     // 建任务时冻结的表批次，不是执行epoch。
        task_kind_e kind;                      // discover_tasks设置，本批次内不改变方向。
        memblock_rm_readonly_api::vector_input_result_e input_state; // 初始WAIT，准备后更新。
        memblock_rm_readonly_api::vector_static_view_t static_input; // READY才可供后续使用。
        string input_reason;                   // 暂缺/错误原因；成功查询后为空。
        // 中文注释：静态READY后独立准备动态依赖；首次绑定后身份不变，STALE不自动换代。
        memblock_rm_readonly_api::vector_instance_view_t instance;
        memblock_rm_readonly_api::vector_dynamic_result_e context_state;
        memblock_rm_readonly_api::vector_context_view_t context_input;
        string context_reason;                 // WAIT说明缺实例还是缺首发；ERROR/STALE留档。
        // 取消清动态材料；terminal由真实retire通知置位，released表示材料已显式消费。
        bit canceled, terminal, released;
        // 提交回调置位；普通取消/新epoch清除，自身异常提交保留到显式消费。
        bit committed, fault_committed;
        longint unsigned commit_sample, reset_epoch;
        address_state_e address_state;
        string address_reason;
        // 静态READY后单独排队，不依赖context/fire/前一UID；reset/release清除材料。
        access_plan_state_e access_plan_state;
        access_plan_t access_plan;     // RM拥有的值副本，取消不赋予旧动态实例新的资格。
        string access_plan_reason;    // 当前阶段尚缺的能力或失败原因。
        bit access_plan_queued;        // 入队置1，取出置0，防止同UID重复启动。
    } task_view_t;

    typedef struct packed {
        longint unsigned table_generation;     // service_tasks检测变化后清空旧任务和计数。
        memblock_uid_t next_uid;               // 下一个未发现UID；不代表参考或RTL完成。
        int unsigned main_count;              // 当前已发布主表总数，含非向量指令。
        int unsigned task_count;              // 已建立的向量宏任务数，不含标量和坏身份。
        int unsigned load_count, store_count;  // 已建立任务按方向计数。
        int unsigned scalar_count;            // 已发现但未接管的非向量表项数。
        int unsigned ready_count;             // 静态输入已保存的任务数，不是检查通过数。
        int unsigned error_count;             // 发现错误+准备错误；坏身份可能没有任务。
        int unsigned pending_count;           // prepare_task_inputs更新为等待队列长度。
        // 中文注释：以下只统计动态输入准备，不是期望完成/比较通过；表换批统一归零。
        int unsigned bound_count, context_ready_count, context_error_count;
        int unsigned context_stale_count, context_pending_count;
        // 累计生命周期事实；retained_count仅统计未消费副本，均不表示检查PASS。
        int unsigned canceled_count, reentered_count, terminal_count, retained_count;
        int unsigned late_count, lifecycle_error_count;
        // started/ready累计静态计算与发布次数，不随重发/重入增加，不是架构检查通过数。
        // error累计构建/发布失败，消费或换执行epoch不能将失败抹成通过；换主表统一清零。
        int unsigned plan_started_count, plan_pending_count, plan_ready_count, plan_error_count;
        int unsigned commit_count, address_ready_count, address_error_count;
    } progress_view_t;

    // 中文注释：发现/准备函数只更新RM自有值；service_tasks在表批次变化时统一清空。
    // 发现游标只前进；待准备队列独立轮转，单个等待项不阻塞其它UID。
    local task_view_t tasks_by_uid[memblock_uid_t];
    local memblock_uid_t pending_input_uids[$];
    // 静态READY时入队，独立有界消费；不每拍扫描全部任务或轮询未实现算法。
    local memblock_uid_t pending_access_plan_uids[$];
    local progress_view_t progress;
    local memblock_vector_rm_subscription subscription;
    // 只保留尚未消费的终态值；取消/reset/release删除，不留无限旧epoch历史。
    local memblock_rm_readonly_api::vector_retained_view_t retained_by_uid[memblock_uid_t];
    // 提交时保存纯值，取消/reset/显式消费时删除；不持有环境页表对象。
    local address_candidate_t address_by_uid[memblock_uid_t];
    localparam int RETAINED_LIMIT = 256; // 超限报错而不阻塞框架，后续消费者必须及时释放。
    local bit reset_blocked; // 物理/历史服务reset后锁定，直到主表重建，禁止借旧runtime重算。
    local bit material_loss; // 捕获失败/溢出的粘性审计，不随主表换批清除，禁止丢失证据后静默通过。
    // 第四节有明确消费者才启用；此前各节软件专项仍能单独验收，不伪装完整RM比较。
    local memblock_rm scalar_peer;
    function void enable_dual_comparison(input memblock_rm peer);
        if (peer==null || peer.get_object_type()!=memblock_rm::get_type())
            `uvm_fatal("RM_DUAL","联合入口需要生产标量参考模型")
        enable_comparison();
        scalar_peer=peer;
        scalar_peer.dual_enabled=1;
    endfunction

    local bit memory_stage_enabled;
    local vector_reference_memory reference_memory;
    local vector_memory_error_observer memory_errors;
    local memory_commit_t memory_commits[memblock_uid_t];
    local memory_candidate_t memory_by_uid[memblock_uid_t];
    local bit result_stage_enabled;
    local result_expectation_t current_result;
    local result_progress_t result_progress;
    local memory_progress_t memory_progress;
    `include "memblock_vector_rm_actual_types.svh"
    `include "memblock_vector_rm_compare_types.svh"
    uvm_tlm_analysis_fifo#(cmo_path_agent_xaction) memory_path_fifo;
    // 每次服务的工作上限，不是RTL宽度或可配置的发射参数。
    localparam int SERVICE_BATCH_SIZE = 64;

    `uvm_component_utils(memblock_vector_rm)

    function new(string name, uvm_component parent);
        super.new(name, parent);
    endfunction

    // 构建期只连接服务；自动发现由main_phase启动，不占用标量处理线程。
    virtual function void build_phase(uvm_phase phase);
        super.build_phase(phase);
        readonly_api = memblock_rm_readonly_api::get();
        subscription = new(this);
        readonly_api.attach_vector_observer(subscription);
        reference_memory = new();
        memory_errors = new();
        memory_path_fifo = new("memory_path_fifo", this);
        actual_path_port = new("actual_path_port", this);
        `uvm_info("VEC_RM_INIT",
                  "已连接向量只读接口，正式比较由测试入口选择。",
                  UVM_LOW)
    endfunction

    // 抽象职责：独立后台服务，不raise objection，也不等待任何指令fire/WB/done。
    virtual task main_phase(uvm_phase phase);
        super.main_phase(phase);
        forever begin
            service_memory_paths();
            service_tasks();
            #1ns;
        end
    endtask

    // 抽象职责：发现及准备输入后启动静态计划；动态依赖缺失不阻塞计划，不做结果比较。
    function void service_tasks();
        memblock_rm_readonly_api::vector_catalog_view_t catalog;
        if (!readonly_api.try_read_vector_catalog_for_rm(catalog)) return;
        if (catalog.generation != progress.table_generation) reset_tasks(catalog.generation);
        if (reset_blocked) return;
        if (!catalog.published) return;
        progress.main_count = catalog.main_count;
        discover_tasks();
        prepare_task_inputs();
        start_access_plans();
        if (compare_enabled) prepare_checkpoint_scope();
        if (memory_stage_enabled) service_memory();
        if (compare_enabled) service_comparison();
    endfunction

    // 抽象职责：按UID读身份并建任务；游标表示已经看过，不表示前序任务已完成。
    local function void discover_tasks();//获取主表信息构建参考模型的任务记录
        memblock_rm_readonly_api::main_transaction_view_t main_view;
        task_view_t item;
        memblock_uid_t uid;
        for (int scanned = 0; scanned < SERVICE_BATCH_SIZE &&
             progress.next_uid < progress.main_count; scanned++) begin
            uid = progress.next_uid;
            progress.next_uid++;
            if (tasks_by_uid.exists(uid)) continue; // 同步回收通知可能先于发现游标保存本UID。
            if (!readonly_api.read_main_transaction_for_rm(uid, main_view)) begin
                progress.error_count++;
                continue;
            end
            if (main_view.uid != uid) begin
                `uvm_error("VEC_RM_DISCOVERY", $sformatf("main entry identity mismatch uid=%0d entry_uid=%0d", uid, main_view.uid))
                progress.error_count++;
                continue;
            end
            if (!(main_view.op_class inside {MEMBLOCK_OP_CLASS_V_LOAD, MEMBLOCK_OP_CLASS_V_STORE})) begin
                progress.scalar_count++;
                continue;
            end
            item.uid = uid;
            item.table_generation = progress.table_generation;
            item.kind = main_view.op_class == MEMBLOCK_OP_CLASS_V_LOAD ? VECTOR_TASK_LOAD : VECTOR_TASK_STORE;
            item.input_state = memblock_rm_readonly_api::VECTOR_INPUT_WAIT;
            item.input_reason = "static input has not been read";
            item.context_state = memblock_rm_readonly_api::VECTOR_DYNAMIC_WAIT;
            item.context_reason = "static input is not ready";
            item.access_plan_state = VECTOR_PLAN_WAIT_INPUT;
            item.access_plan_reason = "static input is not ready";
            tasks_by_uid[uid] = item;
            pending_input_uids.push_back(uid);
            progress.task_count++;
            if (item.kind == VECTOR_TASK_LOAD) progress.load_count++;
            else progress.store_count++;
        end
    endfunction

    // 抽象职责：每次最多准备一批，WAIT放回队尾，ERROR留档但不无限重试刷屏。
    local function void prepare_task_inputs();//把任务记录做好填充，基本信息。
        task_view_t item;
        memblock_uid_t uid;
        int unsigned attempts;
        attempts = pending_input_uids.size();
        if (attempts > SERVICE_BATCH_SIZE) attempts = SERVICE_BATCH_SIZE;
        repeat (attempts) begin
            uid = pending_input_uids.pop_front();
            item = tasks_by_uid[uid];
            if (item.input_state != memblock_rm_readonly_api::VECTOR_INPUT_WAIT) continue;
            item.input_state = read_static_input(uid, item.static_input, item.input_reason);
            case (item.input_state)
                memblock_rm_readonly_api::VECTOR_INPUT_READY: begin
                    progress.ready_count++;
                    enqueue_access_plan(item);
                    item.context_reason = "vector instance is not bound";
                end
                memblock_rm_readonly_api::VECTOR_INPUT_WAIT: pending_input_uids.push_back(uid);
                default: begin
                    if (item.input_state == memblock_rm_readonly_api::VECTOR_INPUT_NOT_VECTOR) begin
                        item.input_state = memblock_rm_readonly_api::VECTOR_INPUT_ERROR;
                        item.input_reason = "published vector entry changed to scalar";
                        `uvm_error("VEC_RM_DISCOVERY", $sformatf("%s uid=%0d", item.input_reason, uid))
                    end
                    item.access_plan_state = VECTOR_PLAN_ERROR;
                    item.access_plan_reason = item.input_reason;
                    progress.error_count++;
                end
            endcase
            tasks_by_uid[uid] = item;
        end
        progress.pending_count = pending_input_uids.size();
    endfunction

    // 抽象职责：把静态输入齐备的向量任务交给9.5.2；普通发现及提前留存共用此入口。
    // 只操作RM自有任务/队列，不检查动态context，两种方向按各自契约构建。
    local function void enqueue_access_plan(ref task_view_t item);
        if (item.released || item.access_plan_queued ||
            item.access_plan_state != VECTOR_PLAN_WAIT_INPUT ||
            item.input_state != memblock_rm_readonly_api::VECTOR_INPUT_READY) return;
        pending_access_plan_uids.push_back(item.uid);
        item.access_plan_queued = 1;
        item.access_plan_reason = "static input ready; waiting for access planning";
        progress.plan_pending_count = pending_access_plan_uids.size();
    endfunction

    // 抽象职责：每轮最多构建一批向量计划；完整性核验后发布，不等待实际执行。
    // 静态READY不授予任意epoch消费权，后续必须经read_ready_plan核对实例及上下文。
    local function void start_access_plans();
        task_view_t item;
        memblock_uid_t uid;
        int unsigned attempts;
        attempts = pending_access_plan_uids.size();
        if (attempts > SERVICE_BATCH_SIZE) attempts = SERVICE_BATCH_SIZE;
        repeat (attempts) begin
            uid = pending_access_plan_uids.pop_front();
            item = tasks_by_uid[uid];
            item.access_plan_queued = 0;
            if (item.released || item.access_plan_state != VECTOR_PLAN_WAIT_INPUT) begin
                tasks_by_uid[uid] = item;
                continue;
            end
            build_static_plan(item);
            tasks_by_uid[uid] = item;
        end
        progress.plan_pending_count = pending_access_plan_uids.size();
    endfunction

    // 后台准备和提交补齐共用一次构建，不因队列里有旧槽而重复计数。
    local function void build_static_plan(ref task_view_t item);
        if (item.access_plan_state != VECTOR_PLAN_WAIT_INPUT ||
            item.input_state != memblock_rm_readonly_api::VECTOR_INPUT_READY) return;
        item.access_plan.table_generation = item.table_generation;
        item.access_plan.uid = item.uid;
        item.access_plan.kind = item.kind;
        item.access_plan.form = item.static_input.cfg.v_form;
        item.access_plan.mode = item.static_input.cfg.v_mode;
        item.access_plan.input_vl = item.static_input.cfg.vl;
        item.access_plan.data_uop_num = item.static_input.data_uop_num;
        item.access_plan.lsq_flow_reservation = item.static_input.lsq_flow_reservation;
        item.access_plan.fof = item.static_input.cfg.v_form == MEMBLOCK_VEC_FORM_FOF;
        item.access_plan.ordered = item.static_input.cfg.v_mode == MEMBLOCK_VEC_MODE_INDEXED_ORDERED;
        item.access_plan_state = VECTOR_PLAN_BUILDING;
        if (build_access_positions(item) && map_access_positions(item)) void'(publish_access_plan(item));
        if (item.access_plan_state inside {VECTOR_PLAN_ERROR, VECTOR_PLAN_UNSUPPORTED})
            progress.plan_error_count++;
        progress.plan_started_count++;
    endfunction

    // 抽象职责：由静态输入列出完整目的范围，标明各位置是否访存及结果策略。
    // 只写RM自有计划；不推导公共shape，不计算地址/来源DATA，不读取动态上下文或DUT结果。
    local function bit build_access_positions(ref task_view_t item);
        memblock_vec_static_cfg_t cfg;
        access_position_t position, empty_position;
        int unsigned register_bytes, width_bytes, position_count, body_count;
        bit indexed, whole, mask_load;
        string reason;

        cfg = item.static_input.cfg;
        register_bytes = MEMBLOCK_DUT_VLEN / 8;
        indexed = cfg.v_mode inside {MEMBLOCK_VEC_MODE_INDEXED_UNORDERED,
                                      MEMBLOCK_VEC_MODE_INDEXED_ORDERED};
        whole = cfg.v_form == MEMBLOCK_VEC_FORM_WHOLE_REGISTER;
        mask_load = cfg.v_form == MEMBLOCK_VEC_FORM_MASK_LOAD;
        reason = "";
        if (cfg.vstart != 0 && (cfg.v_form != MEMBLOCK_VEC_FORM_NORMAL || cfg.vstart >= MEMBLOCK_DUT_VLEN))
            reason = "input vstart outside normal vector scope";
        else if (cfg.vtypeIllegal) reason = "illegal VTYPE is not supported";
        else if (item.kind == VECTOR_TASK_STORE &&
                 !(cfg.v_form inside {MEMBLOCK_VEC_FORM_NORMAL, MEMBLOCK_VEC_FORM_WHOLE_REGISTER, MEMBLOCK_VEC_FORM_MASK_LOAD}))
            reason = "vector Store form is not supported";
        else if (item.kind == VECTOR_TASK_STORE && whole && cfg.veew != 0)
            reason = "whole-register Store requires byte EEW";
        else if (!(cfg.v_form inside {MEMBLOCK_VEC_FORM_NORMAL, MEMBLOCK_VEC_FORM_WHOLE_REGISTER,
                                      MEMBLOCK_VEC_FORM_MASK_LOAD, MEMBLOCK_VEC_FORM_FOF}))
            reason = "vector Load form is not supported";
        else if (!(cfg.v_mode inside {MEMBLOCK_VEC_MODE_UNIT_STRIDE, MEMBLOCK_VEC_MODE_STRIDED,
                                      MEMBLOCK_VEC_MODE_INDEXED_UNORDERED, MEMBLOCK_VEC_MODE_INDEXED_ORDERED}))
            reason = "vector Load addressing mode is not supported";
        else if (cfg.v_form != MEMBLOCK_VEC_FORM_NORMAL && cfg.v_mode != MEMBLOCK_VEC_MODE_UNIT_STRIDE)
            reason = "special Load form requires unit stride";
        else if ((!whole && cfg.nf != 0) || (whole && !(cfg.nf inside {0, 1, 3, 7})))
            reason = "segment or invalid whole-register count is not supported";
        else if (mask_load && cfg.veew != 0)
            reason = "mask Load requires byte EEW";
        if (reason != "") begin
            item.access_plan_state = VECTOR_PLAN_UNSUPPORTED;
            item.access_plan_reason = reason;
            `uvm_error("VEC_RM_PLAN", $sformatf("uid=%0d %s", item.uid, reason))
            return 0;
        end

        width_bytes = mask_load ? 1 : (1 << (indexed ? cfg.vsew : cfg.veew));
        body_count = mask_load ? (int'(cfg.vl) + 7) / 8 : int'(cfg.vl);
        if (whole) begin
            position_count = (int'(cfg.nf) + 1) * register_bytes / width_bytes;
            body_count = position_count;
        end else if (mask_load) position_count = register_bytes;
        else position_count = (item.static_input.vlmax > register_bytes / width_bytes) ?
                               item.static_input.vlmax : register_bytes / width_bytes;
        // 限定已支持的最大8寄存器范围；坏输入不能通过空数组或截断VL悄悄通过。
        if (position_count == 0 || position_count > 8 * register_bytes ||
            (!whole && (int'(cfg.vl) > item.static_input.vlmax ||
                        int'(cfg.vl) > MEMBLOCK_DUT_VLEN || body_count > position_count))) begin
            item.access_plan_state = VECTOR_PLAN_ERROR;
            item.access_plan_reason = "invalid logical range or VL exceeds published capacity";
            `uvm_error("VEC_RM_PLAN", $sformatf("uid=%0d %s", item.uid, item.access_plan_reason))
            return 0;
        end

        item.access_plan.positions = new[position_count];
        item.access_plan.active_access_count = 0;
        item.access_plan.candidate_access_count = 0;
        for (int unsigned i = 0; i < position_count; i++) begin
            position = empty_position;
            position.coord = mask_load ? VECTOR_COORD_MASK_BYTE : VECTOR_COORD_ELEMENT;
            position.position_idx = i;
            position.width_bytes = width_bytes;
            // whole不受占位VL/mask影响；VL=0则其它形式连tail也不得更新。
            if (!whole && (cfg.vstart >= cfg.vl || i < cfg.vstart)) begin
                position.kind = VECTOR_POSITION_NO_BODY;
                position.result_policy = VECTOR_RESULT_NO_UPDATE;
            end else if (i >= body_count) begin
                position.kind = VECTOR_POSITION_TAIL;
                position.result_policy = (mask_load || cfg.vta) ?
                                         VECTOR_RESULT_OLD_OR_ONES : VECTOR_RESULT_KEEP_OLD;
            end else if (!whole && !mask_load && !cfg.vm && !cfg.src_mask[i]) begin
                position.kind = VECTOR_POSITION_MASK_OFF;
                position.result_policy = cfg.vma ? VECTOR_RESULT_OLD_OR_ONES : VECTOR_RESULT_KEEP_OLD;
            end else begin
                position.needs_memory = 1;
                position.result_policy = VECTOR_RESULT_MEMORY;
                if (cfg.v_form == MEMBLOCK_VEC_FORM_FOF) begin
                    position.kind = VECTOR_POSITION_FOF_CANDIDATE;
                    item.access_plan.candidate_access_count++;
                end else begin
                    position.kind = VECTOR_POSITION_ACTIVE;
                    item.access_plan.active_access_count++;
                end
            end
            // Store只保留写/不写语义；vma/vta不能产生内存旧值或全1写入。
            if (item.kind == VECTOR_TASK_STORE)
                position.result_policy = position.needs_memory ? VECTOR_RESULT_STORE_WRITE : VECTOR_RESULT_STORE_SKIP;
            item.access_plan.positions[i] = position;
        end
        return 1;
    endfunction

    // 抽象职责：复用静态表的来源/index定位，为已分类位置补齐VA和逻辑结果坐标。
    // 私有表只装载9.5.1的值副本，不derive_shape、不改主表，也不查TLB/内存或实际WB。
    local function bit map_access_positions(ref task_view_t item);
        memblock_vector_table source;
        memblock_vec_access_t access;
        access_position_t position;
        bit signed [127:0] element_wide, stride_wide, address_wide;
        int unsigned register_bytes, result_offset;

        source = new("rm_access_source");
        source.static_cfg = item.static_input.cfg;
        source.layout.lmul_x8 = item.static_input.lmul_x8;
        source.layout.emul_x8 = item.static_input.emul_x8;
        source.layout.vlmax = item.static_input.vlmax;
        source.layout.data_uop_num = item.static_input.data_uop_num;
        source.layout.data_uop_numLsElem = item.static_input.lsq_flow_reservation;
        source.uop = item.static_input.data_uops;
        register_bytes = MEMBLOCK_DUT_VLEN / 8;
        foreach (item.access_plan.positions[i]) begin
            position = item.access_plan.positions[i];
            result_offset = position.position_idx * position.width_bytes;
            if (item.kind == VECTOR_TASK_LOAD) begin
                position.result_reg = result_offset / register_bytes;
                position.result_byte = result_offset % register_bytes;
                position.result_valid = 1;
            end
            // tail/无body保留完整目的几何，不调用只接受body坐标的helper，不伪造owner。
            if (position.needs_memory || (item.kind == VECTOR_TASK_LOAD && position.kind == VECTOR_POSITION_MASK_OFF)) begin
                if (!source.get_access(position.position_idx, 0, access)) begin
                    item.access_plan_state = VECTOR_PLAN_ERROR;
                    item.access_plan_reason = $sformatf("cannot map logical position=%0d to published DATA/index input", i);
                    `uvm_error("VEC_RM_PLAN", $sformatf("uid=%0d %s", item.uid, item.access_plan_reason))
                    return 0;
                end
                position.source_valid = 1;
                position.source_data_uop = access.vuopIdx;
                position.contributing_data_uops[access.vuopIdx] = 1;
                if (item.kind == VECTOR_TASK_STORE) begin
                    // indexed可能多个DATA共享逻辑数据寄存器；owner与src2字节坐标分开计算。
                    position.write_source_byte = result_offset % register_bytes;
                    if (position.write_source_byte + position.width_bytes > register_bytes) begin
                        item.access_plan_state = VECTOR_PLAN_ERROR;
                        item.access_plan_reason = "Store source byte range exceeds its DATA operand";
                        `uvm_error("VEC_RM_PLAN", $sformatf("uid=%0d %s", item.uid, item.access_plan_reason))
                        return 0;
                    end
                    for (int unsigned b = 0; b < position.width_bytes; b++)
                        position.write_data[8*b +: 8] =
                            item.static_input.data_uops[access.vuopIdx].src2[8*(position.write_source_byte+b) +: 8];
                    position.write_data_valid = 1;
                end
                if (source.is_indexed()) begin
                    position.index_valid = 1;
                    position.index_slot = access.index_slot;
                    position.index_width_bytes = 1 << source.static_cfg.veew;
                    // helper已做按EEW提取和零扩展；bit63=1的64位index仍沿用其拒绝边界。
                    position.index_value = 64'(access.offset);
                end
                if (position.needs_memory) begin
                    element_wide = $signed({96'b0, position.position_idx});
                    if (source.static_cfg.v_mode == MEMBLOCK_VEC_MODE_STRIDED) begin
                        // helper的offset只有64位；沿用其定位，但乘法须在截断前扩宽。
                        stride_wide = $signed({{64{source.static_cfg.stride[63]}}, source.static_cfg.stride});
                        position.byte_offset = element_wide * stride_wide;
                    end else if (source.is_indexed())
                        position.byte_offset = $signed({64'b0, position.index_value});
                    else
                        position.byte_offset = element_wide * position.width_bytes;
                    address_wide = $signed({64'b0, item.static_input.base_addr}) + position.byte_offset;
                    position.vaddr = address_wide[63:0];
                    position.va_valid = 1;
                end
            end
            item.access_plan.positions[i] = position;
        end
        return 1;
    endfunction

    // 抽象职责：检查本节交付契约后一次性发布；不重算地址算法、不读取DUT结果。
    // 零有效访问仍须保留完整目的范围；失败保留ERROR，不把部分有效字段当完整计划。
    local function bit publish_access_plan(ref task_view_t item);
        access_position_t position;
        int unsigned active, candidate, register_bytes;
        bit indexed, body, store;
        string reason;
        active = 0;
        candidate = 0;
        register_bytes = MEMBLOCK_DUT_VLEN / 8;
        store = item.kind == VECTOR_TASK_STORE;
        indexed = item.access_plan.mode inside {MEMBLOCK_VEC_MODE_INDEXED_ORDERED,
                                               MEMBLOCK_VEC_MODE_INDEXED_UNORDERED};
        if (item.access_plan_state != VECTOR_PLAN_BUILDING || item.access_plan.kind != item.kind ||
            item.input_state != memblock_rm_readonly_api::VECTOR_INPUT_READY ||
            item.access_plan.uid != item.uid || item.access_plan.table_generation != item.table_generation ||
            item.access_plan.form != item.static_input.cfg.v_form ||
            item.access_plan.mode != item.static_input.cfg.v_mode ||
            item.access_plan.input_vl != item.static_input.cfg.vl ||
            item.access_plan.data_uop_num != item.static_input.data_uop_num ||
            item.access_plan.lsq_flow_reservation != item.static_input.lsq_flow_reservation ||
            item.access_plan.positions.size() == 0)
            reason = "incomplete access plan header or logical range";
        foreach (item.access_plan.positions[i]) begin
            if (reason != "") break;
            position = item.access_plan.positions[i];
            body = store ? position.needs_memory : position.kind inside {
                VECTOR_POSITION_ACTIVE, VECTOR_POSITION_FOF_CANDIDATE, VECTOR_POSITION_MASK_OFF};
            if (position.position_idx != i ||
                !(position.width_bytes inside {1, 2, 4, 8}) ||
                position.kind == VECTOR_POSITION_UNCLASSIFIED ||
                position.result_policy == VECTOR_RESULT_UNRESOLVED ||
                position.needs_memory != (position.kind inside {VECTOR_POSITION_ACTIVE, VECTOR_POSITION_FOF_CANDIDATE}) ||
                position.va_valid != position.needs_memory || position.source_valid != body ||
                position.index_valid != (indexed && body))
                reason = $sformatf("incomplete access plan position=%0d", i);
            else if (body && (position.source_data_uop >= item.static_input.data_uop_num ||
                     position.contributing_data_uops != (8'b1 << position.source_data_uop)))
                reason = $sformatf("invalid DATA source at position=%0d", i);
            else if (!body && position.contributing_data_uops != 0)
                reason = $sformatf("inactive position has a fabricated DATA source position=%0d", i);
            if (reason == "" && store) begin
                if (position.result_valid || position.result_reg != 0 || position.result_byte != 0 ||
                    position.kind == VECTOR_POSITION_FOF_CANDIDATE ||
                    position.result_policy != (position.needs_memory ? VECTOR_RESULT_STORE_WRITE : VECTOR_RESULT_STORE_SKIP) ||
                    position.write_data_valid != position.needs_memory)
                    reason = $sformatf("Store position has invalid write/result policy position=%0d", i);
                else if (position.needs_memory &&
                    (position.write_source_byte != (i * position.width_bytes) % register_bytes ||
                     position.write_source_byte + position.width_bytes > register_bytes))
                    reason = $sformatf("Store source byte range is invalid position=%0d", i);
                else if (!position.needs_memory && (position.write_source_byte != 0 || position.write_data != 0))
                    reason = $sformatf("inactive Store position fabricated write data position=%0d", i);
            end else if (reason == "" && (!position.result_valid ||
                         position.result_reg != (i * position.width_bytes) / register_bytes ||
                         position.result_byte != (i * position.width_bytes) % register_bytes ||
                         position.result_reg >= 8 || position.result_byte + position.width_bytes > register_bytes ||
                         position.write_data_valid || position.write_source_byte != 0 || position.write_data != 0))
                reason = $sformatf("Load position has invalid result coordinates position=%0d", i);
            if (position.kind == VECTOR_POSITION_ACTIVE) active++;
            if (position.kind == VECTOR_POSITION_FOF_CANDIDATE) candidate++;
        end
        if (reason == "" && (active != item.access_plan.active_access_count ||
                            candidate != item.access_plan.candidate_access_count))
            reason = "access plan counts disagree with logical positions";
        if (reason != "") begin
            item.access_plan_state = VECTOR_PLAN_ERROR;
            item.access_plan_reason = reason;
            `uvm_error("VEC_RM_PLAN", $sformatf("uid=%0d %s", item.uid, reason))
            return 0;
        end
        item.access_plan_state = VECTOR_PLAN_READY;
        item.access_plan_reason = "static access plan ready; instance context required for next stage";
        progress.plan_ready_count++;
        return 1;
    endfunction

    // 抽象职责：后续阶段只拿到同一有效实例的完整计划和冻结上下文值副本。
    // 静态READY可领先发射；取消即时失去消费资格，普通replay不换身份，重入等待新上下文。
    // 自身异常retire后允许读取留存，以便后续检查异常；普通被冲刷实例不能借此恢复资格。
    function memblock_rm_readonly_api::vector_dynamic_result_e read_ready_plan(
        input memblock_rm_readonly_api::vector_instance_view_t instance,
        output access_plan_t plan,
        output memblock_rm_readonly_api::vector_context_view_t context_input,
        output string reason
    );
        task_view_t item;
        access_plan_t empty_plan;
        plan = empty_plan;
        context_input = '0;
        reason = "";
        if (!instance.valid || instance.table_generation > progress.table_generation) begin
            reason = "invalid or future access plan identity";
            return memblock_rm_readonly_api::VECTOR_DYNAMIC_ERROR;
        end
        if (reset_blocked || instance.table_generation != progress.table_generation) begin
            reason = "access plan table generation is stale";
            return memblock_rm_readonly_api::VECTOR_DYNAMIC_STALE;
        end
        if (!tasks_by_uid.exists(instance.uid)) begin
            reason = "vector task is not available";
            if (instance.uid < progress.next_uid)
                return memblock_rm_readonly_api::VECTOR_DYNAMIC_ERROR;
            return memblock_rm_readonly_api::VECTOR_DYNAMIC_WAIT;
        end
        item = tasks_by_uid[instance.uid];
        if (item.released || (item.instance.valid && instance.dynamic_epoch < item.instance.dynamic_epoch)) begin
            reason = "access plan instance has been replaced or released";
            return memblock_rm_readonly_api::VECTOR_DYNAMIC_STALE;
        end
        if (!item.instance.valid) begin
            // 已出错的任务不会再自动绑定；不能把确定失败伪装成可重试依赖。
            if (item.access_plan_state inside {VECTOR_PLAN_ERROR, VECTOR_PLAN_UNSUPPORTED} ||
                item.input_state == memblock_rm_readonly_api::VECTOR_INPUT_ERROR) begin
                reason = item.access_plan_reason;
                return memblock_rm_readonly_api::VECTOR_DYNAMIC_ERROR;
            end
            if (item.context_state inside {memblock_rm_readonly_api::VECTOR_DYNAMIC_ERROR,
                                           memblock_rm_readonly_api::VECTOR_DYNAMIC_STALE}) begin
                reason = item.context_reason;
                return item.context_state;
            end
            reason = "access plan execution instance is not bound";
            return memblock_rm_readonly_api::VECTOR_DYNAMIC_WAIT;
        end
        if (item.instance != instance) begin
            reason = "access plan epoch or ROB identity mismatch";
            return memblock_rm_readonly_api::VECTOR_DYNAMIC_ERROR;
        end
        if (item.canceled && !item.fault_committed && !(item.terminal && retained_by_uid.exists(instance.uid) &&
                               retained_by_uid[instance.uid].fault)) begin
            reason = "access plan execution was canceled";
            return memblock_rm_readonly_api::VECTOR_DYNAMIC_STALE;
        end
        if (item.access_plan_state inside {VECTOR_PLAN_ERROR, VECTOR_PLAN_UNSUPPORTED} ||
            item.input_state == memblock_rm_readonly_api::VECTOR_INPUT_ERROR) begin
            reason = item.access_plan_reason;
            return memblock_rm_readonly_api::VECTOR_DYNAMIC_ERROR;
        end
        if (item.access_plan_state != VECTOR_PLAN_READY) begin
            reason = "static access plan is not complete";
            return memblock_rm_readonly_api::VECTOR_DYNAMIC_WAIT;
        end
        if (item.context_state != memblock_rm_readonly_api::VECTOR_DYNAMIC_READY) begin
            reason = item.context_reason;
            return item.context_state;
        end
        if (!item.context_input.valid || item.context_input.instance != instance) begin
            reason = "ready access plan has no matching frozen context";
            return memblock_rm_readonly_api::VECTOR_DYNAMIC_ERROR;
        end
        plan = item.access_plan;
        context_input = item.context_input;
        return memblock_rm_readonly_api::VECTOR_DYNAMIC_READY;
    endfunction

    // 抽象职责：主表换批时清除RM自有材料，不触碰框架状态或资源。
    local function void reset_tasks(input longint unsigned generation);
        if (memory_stage_enabled && (memory_commits.num() != 0 || memory_by_uid.num() != 0)) begin
            material_loss = 1;
            `uvm_error("VEC_RM_MEMORY", "main table replaced with unconsumed memory candidates")
        end
        memory_commits.delete();
        memory_by_uid.delete();
        memory_progress = '0;
        clear_result();
        clear_actual();
        reset_comparison();
        result_progress = '0;
        if (memory_errors != null) memory_errors.forget_owners();
        tasks_by_uid.delete();
        pending_input_uids.delete();
        pending_access_plan_uids.delete();
        retained_by_uid.delete();
        address_by_uid.delete();
        progress = '0;
        progress.table_generation = generation;
        reset_blocked = 0;
    endfunction

    // 抽象职责：低频通知补齐尚未发现的任务，不推进全表游标，不扫描其它UID。
    local function bit ensure_lifecycle_task(input memblock_uid_t uid);
        task_view_t item;
        if (tasks_by_uid.exists(uid)) return 1;
        item.uid = uid;
        item.table_generation = progress.table_generation;
        item.input_state = read_static_input(uid, item.static_input, item.input_reason);
        if (item.input_state != memblock_rm_readonly_api::VECTOR_INPUT_READY) begin
            progress.lifecycle_error_count++;
            material_loss = 1;
            `uvm_error("VEC_RM_LIFECYCLE", $sformatf("lifecycle static input unavailable uid=%0d", uid))
            return 0;
        end
        item.kind = item.static_input.op_class == MEMBLOCK_OP_CLASS_V_LOAD ? VECTOR_TASK_LOAD : VECTOR_TASK_STORE;
        item.access_plan_state = VECTOR_PLAN_WAIT_INPUT;
        item.access_plan_reason = "static input ready; waiting for access planning";
        enqueue_access_plan(item);
        tasks_by_uid[uid] = item;
        progress.task_count++;
        progress.ready_count++;
        if (item.kind == VECTOR_TASK_LOAD) progress.load_count++;
        else progress.store_count++;
        return 1;
    endfunction

    // 抽象职责：同步保存通知对应的值；RETIRE必须在公共对象删除前完成，不启动算法。
    function void observe_lifecycle(input memblock_vector_rm_notice_e kind,
        input longint unsigned generation, input memblock_uid_t uid,
        input int unsigned epoch, input memblock_rob_key_t rob);
        task_view_t item;
        memblock_rm_readonly_api::vector_instance_view_t instance;
        memblock_rm_readonly_api::vector_retained_view_t retained;
        string reason;
        if (generation < progress.table_generation) begin progress.late_count++; return; end
        if (kind == VECTOR_RM_TABLE_RESET || generation != progress.table_generation)
            reset_tasks(generation);
        if (kind == VECTOR_RM_TABLE_RESET) return;
        if (kind == VECTOR_RM_RESET) begin
            if (reset_blocked) return;
            reset_tasks(generation);
            reset_blocked = 1;
            return;
        end
        if (reset_blocked) return;
        // 初次activation保留第2/3部分的有界发现；只有重入才唤醒已取消任务。
        if (kind == VECTOR_RM_ACTIVATE && !tasks_by_uid.exists(uid)) return;
        if (!ensure_lifecycle_task(uid)) return;
        item = tasks_by_uid[uid];
        instance = '{valid:1, table_generation:generation, uid:uid, dynamic_epoch:epoch, rob_key:rob};
        if (item.instance.valid && epoch < item.instance.dynamic_epoch) begin
            progress.late_count++; return;
        end
        if (item.instance.valid && epoch == item.instance.dynamic_epoch && item.instance.rob_key != rob) begin
            progress.lifecycle_error_count++;
            `uvm_error("VEC_RM_LIFECYCLE", "lifecycle ROB mismatch in the same epoch")
            return;
        end
        case (kind)
            VECTOR_RM_ACTIVATE: begin
                if (!item.canceled) return;
                if (!item.instance.valid || epoch <= item.instance.dynamic_epoch) begin
                    progress.lifecycle_error_count++;
                    `uvm_error("VEC_RM_LIFECYCLE", "reentry must use a newer execution epoch")
                    return;
                end
                // 旧取消实例的运输材料到这里才确定无后续合法消费；先清旧代再绑定新代。
                if (memory_errors != null) memory_errors.release_instance(item.instance);
                discard_canceled_actual(item.instance);
                item.instance = instance; // 立即钉住新代，防止轮询前迟到旧通知重新取消它。
                item.context_input = '0;
                item.context_state = memblock_rm_readonly_api::VECTOR_DYNAMIC_WAIT;
                item.context_reason = "waiting for reentered instance context";
                item.canceled = 0;
                item.committed = 0;
                item.fault_committed = 0;
                item.address_state = VECTOR_ADDRESS_NOT_STARTED;
                address_by_uid.delete(uid);
                progress.reentered_count++;
                progress.bound_count++;
            end
            VECTOR_RM_CANCEL: begin
                if (item.canceled && item.instance == instance) return;
                if (item.terminal || item.released) begin progress.late_count++; return; end
                item.instance = instance;
                if (!item.fault_committed) begin
                    // 自身异常CANCEL可能早于FAULT提交；只废弃候选，运输证据留至消费/重入/reset。
                    item.context_input = '0;
                    item.context_state = memblock_rm_readonly_api::VECTOR_DYNAMIC_STALE;
                    item.context_reason = "execution canceled; dynamic inputs invalidated";
                    item.committed = 0;
                    item.address_state = VECTOR_ADDRESS_NOT_STARTED;
                    address_by_uid.delete(uid);
                end
                item.canceled = 1;
                progress.canceled_count++;
            end
            VECTOR_RM_RETIRE: begin
                if (item.terminal || item.released) begin progress.late_count++; return; end
                if (!item.committed) begin
                    progress.lifecycle_error_count++;
                    material_loss = 1;
                    `uvm_error("VEC_RM_LIFECYCLE", "vector retired without a captured simulated commit")
                end
                if (retained_by_uid.num() >= RETAINED_LIMIT) begin
                    progress.lifecycle_error_count++;
                    material_loss = 1;
                    `uvm_error("VEC_RM_LIFECYCLE", "retained vector input capacity exhausted")
                    return;
                end
                if (readonly_api.read_vector_retirement_for_rm(uid, generation, retained, reason) !=
                    memblock_rm_readonly_api::VECTOR_DYNAMIC_READY || retained.instance != instance) begin
                    progress.lifecycle_error_count++;
                    material_loss = 1;
                    `uvm_error("VEC_RM_LIFECYCLE", $sformatf("retirement capture failed uid=%0d: %s", uid, reason))
                    return;
                end
                item.instance = instance;
                item.context_input = retained.context_input;
                item.context_state = memblock_rm_readonly_api::VECTOR_DYNAMIC_READY;
                item.context_reason = "terminal input retained; reference calculation/check NOT_RUN";
                item.terminal = 1;
                retained_by_uid[uid] = retained;
                progress.terminal_count++;
                progress.retained_count = retained_by_uid.num();
            end
            default: return;
        endcase
        tasks_by_uid[uid] = item;
    endfunction

    // 抽象职责：后续计算/检查只拿值；旧代查询不得读取新代材料。
    function bit read_retained(input memblock_rm_readonly_api::vector_instance_view_t instance,
        output memblock_rm_readonly_api::vector_retained_view_t view);
        memblock_rm_readonly_api::vector_retained_view_t empty_view;
        view = empty_view;
        if (!instance.valid || !retained_by_uid.exists(instance.uid) ||
            retained_by_uid[instance.uid].instance != instance) return 0;
        view = retained_by_uid[instance.uid];
        return 1;
    endfunction

    // 消费者确认后释放大数组；不是RM检查PASS，也不改变框架success/pass。
    virtual function bit release_retained(input memblock_rm_readonly_api::vector_instance_view_t instance);
        memblock_rm_readonly_api::vector_retained_view_t view;
        task_view_t item;
        memblock_rm_readonly_api::vector_static_view_t empty_static;
        access_plan_t empty_plan;
        if (compare_enabled && !compare_releasing) return 0;
        if (!read_retained(instance, view)) return 0;
        if (actual_stage_enabled && !actual_ready_to_release(instance)) return 0;
        if (memory_stage_enabled && !consume_memory_candidate(instance)) return 0;
        actual_paths.delete(instance);
        actual_path_loss.delete(instance);
        actual_exceptions.delete(instance);
        retained_by_uid.delete(instance.uid);
        item = tasks_by_uid[instance.uid];
        address_by_uid.delete(instance.uid);
        item.static_input = empty_static;
        item.context_input = '0;
        item.access_plan = empty_plan;
        item.access_plan_state = VECTOR_PLAN_RELEASED;
        item.access_plan_reason = "retained material explicitly released";
        item.released = 1;
        tasks_by_uid[instance.uid] = item;
        progress.retained_count = retained_by_uid.num();
        return 1;
    endfunction

    // 单次结束审计允许遍历任务；残留不得变成输入准备PASS，更不是架构检查PASS。
    function bit audit_input_completion();
        bit clean = 1;
        if (reset_blocked || material_loss || progress.error_count || progress.plan_error_count || progress.context_error_count ||
            progress.address_error_count ||
            progress.lifecycle_error_count || progress.next_uid != progress.main_count) clean = 0;
        foreach (tasks_by_uid[uid]) begin
            if (!tasks_by_uid[uid].terminal || !tasks_by_uid[uid].released) clean = 0;
        end
        if (memory_stage_enabled && (memory_progress.errors != 0 ||
            memory_progress.next_uid != progress.main_count || memory_commits.num() != 0 ||
            memory_by_uid.num() != 0)) clean = 0;
        if (result_stage_enabled && (current_result.valid ||
            result_progress.loads + result_progress.stores != result_progress.consumed ||
            result_progress.consumed != progress.load_count + progress.store_count)) clean = 0;
        if (actual_stage_enabled && !audit_actual()) clean = 0;
        if (!clean)
            `uvm_error("VEC_RM_RESIDUAL", $sformatf("unfinished vector inputs: reset=%0d loss=%0d retained=%0d discovered=%0d/%0d; RM=NOT_RUN",
                reset_blocked, material_loss, progress.retained_count, progress.next_uid, progress.main_count))
        return clean;
    endfunction

    virtual function void check_phase(uvm_phase phase);
        super.check_phase(phase);
        service_tasks();
        void'(audit_input_completion());
        if (compare_enabled) audit_comparison();
    endfunction

    // 抽象职责：教学/诊断读取值副本，不向调用者开放任务表或队列的写权限。
    function progress_view_t read_progress();
        return progress;
    endfunction

    function bit read_task(input memblock_uid_t uid, output task_view_t view);
        task_view_t empty_view;
        view = empty_view;
        if (!tasks_by_uid.exists(uid)) return 0;
        view = tasks_by_uid[uid];
        return 1;
    endfunction

    // 抽象职责：向量RM的静态输入入口，交付独立值及查询分类，不缓存任务或计算期望。
    function memblock_rm_readonly_api::vector_input_result_e read_static_input(
        input memblock_uid_t uid,
        output memblock_rm_readonly_api::vector_static_view_t view,
        output string reason
    );
        return readonly_api.read_vector_static_for_rm(uid, view, reason);
    endfunction

    `include "memblock_vector_rm_address.svh"
    `include "memblock_vector_rm_memory.svh"
    `include "memblock_vector_rm_result.svh"
    `include "memblock_vector_rm_actual.svh"
    `include "memblock_vector_rm_compare.svh"

endclass

function void memblock_vector_rm_subscription::observe(input memblock_vector_rm_notice_e kind,
    input longint unsigned generation, input memblock_uid_t uid,
    input int unsigned epoch, input memblock_rob_key_t rob);
    owner.observe_lifecycle(kind, generation, uid, epoch, rob);
endfunction

function void memblock_vector_rm_subscription::on_commit(input longint unsigned generation,
    input memblock_commit_event_t event_item);
    owner.observe_commit(generation, event_item);
endfunction

`endif
