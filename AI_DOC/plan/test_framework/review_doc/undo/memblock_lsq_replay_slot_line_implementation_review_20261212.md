# MemBlock Replay Line 补测实现评审（2026-12-12）

## 1. 术语与抽象功能说明

- UID：验证框架为主表指令提供的稳定编号；ROB、SQ 是 DUT 接收和归属用的实际索引。
- Replay：Load 的重发队列。LDA0/1/2 为顶层 Load 发射端口；STA/STD 为分开的 Store 地址和数据输入。
- 首发代次：由公共 issue watcher 在真实 `valid && ready` 后登记。专项只读其是否已经建立；执行代次与重发过滤仍由已有调度器处理。
- 批、终态前缀：由一个阻塞 Store 和少量依赖 Load 组成；只有前文各 UID 已按原框架退休才推进至下一批。
- 掩码从高位到低位表示 lane2、lane1、lane0；`needEnqueue` 包含既有项再入队，`newEnqueue` 指首次分配。MA、FF 分别是地址等待和数据等待 cause。

## 2. 变更范围

原随机/普通发射仍沿用调度结果，原 2/14/32/68 规模继续走同一公共入口；9 笔专项按真实候选打组，后续 sweep 通过固定短批覆盖不同 Replay mask 和槽位。用户未要求改变 RTL、RM、driver 或配置公共字段；这些未修改。新增派生 sequence 均放在既有编译接入的 LSQ 源文件。`basicTest` 的 dispatch/check allowlist 只增加各专项名称，保留并行的其它功能修改。目标以及每轮通过配置见对应 LSQ plan。

## 3. 关键逻辑核对

### 公共 vseq 的发射启动委托

抽象功能描述：在既有静态 CSR 等待之后，给当前场景一个创建唯一 issue producer 的入口。

源码：`mem_ut/ver/ut/memblock/seq/virtual_sequence/memblock_dispatch_real_smoke_vseq.sv:147`。

```systemverilog
task memblock_dispatch_real_smoke_vseq::start_issue_dispatch_sequence();
    memblock_issue_dispatch_base_sequence issue_seq;

    `uvm_do_on(issue_seq, p_sequencer.lintsissue_sqr)
endtask:start_issue_dispatch_sequence
```
中文伪代码：默认在原 lintsissue sequencer 启动原类型；既有并发结构、CSR 门槛和 sequence 生命周期保留。

### 公共候选选择委托

抽象功能描述：向发射周期提供 Load、STA、STD 候选，供既有 assignment 和 driver 继续工作。

源码：`mem_ut/ver/ut/memblock/seq/base_seq/memblock_issue_dispatch_base_sequence.sv:261`。

```systemverilog
function void memblock_issue_dispatch_base_sequence::select_dispatch_items(
    output memblock_issue_q_item_t load_items[$],
    output memblock_issue_q_item_t sta_items[$],
    output memblock_issue_q_item_t std_items[$]
);
    issue_sched.select_issue_candidates(load_items, sta_items, std_items);
endfunction:select_dispatch_items
```
中文伪代码：默认只有一层调度委托。原调用点换成该方法，driver/握手续账/清理没有替换。

### 首次发射候选的分组查找

抽象功能描述：在专项已知 UID 顺序下返回当代完整的未发射候选组。

源码：`mem_ut/ver/ut/memblock/seq/virtual_sequence/memblock_lsq_addr_wait_line_vseq.sv:19`。

```systemverilog
    protected function bit collect_first_loads(input memblock_uid_t group_uid[$],
                                               output memblock_issue_q_item_t group_items[$]);
        group_items.delete();
        foreach (group_uid[lane]) begin
            bit found;

            // 只要真实 fire 已留下 issue epoch，该 UID 后续的 replay 走普通仲裁。
            if (data.get_status(group_uid[lane]).load_issue_epoch != 0)
                continue;
            found = 1'b0;
            foreach (data.load_issue_q[idx]) begin
                if (data.load_issue_q[idx].uid == group_uid[lane] &&
                    issue_sched.is_issue_item_eligible(data.load_issue_q[idx])) begin
                    group_items.push_back(data.load_issue_q[idx]);
                    found = 1'b1;
                    break;
                end
            end
            if (!found) begin
                group_items.delete();
                return 1'b0;
            end
        end
        return 1'b1;
    endfunction
```
中文伪代码：逐一跳过已取得真实首发代次的 UID；在原队列找到当代 eligible 候选；任何一个尚未就绪时清候选并等待。完整组以目标 lane 顺序逐项返回。

### 9 笔试点的发射选择

抽象功能描述：在预热与真实写回条件满足时选出固定的三路/双路阶段。

源码：`mem_ut/ver/ut/memblock/seq/virtual_sequence/memblock_lsq_addr_wait_line_vseq.sv:46`。

```systemverilog
    protected virtual function void select_dispatch_items(
        output memblock_issue_q_item_t load_items[$],
        output memblock_issue_q_item_t sta_items[$],
        output memblock_issue_q_item_t std_items[$]
    );
        memblock_uid_t first_group[$];
        memblock_uid_t second_group[$];
        memblock_uid_t store_uid;
        memblock_issue_q_item_t group_items[$];
        bit first_group_fired = 1'b1;

        if (adjacent_masks) begin
            first_group = '{4, 5, 6};
            second_group = '{7, 8};
            store_uid = 3;
        end else begin
            first_group = '{5, 2, 6};
            second_group = '{7, 3, 8};
            store_uid = 4;
        end
        super.select_dispatch_items(load_items, sta_items, std_items);
        foreach (first_group[lane]) begin
            if (data.get_status(first_group[lane]).load_issue_epoch == 0)
                first_group_fired = 1'b0;
        end

        // 删除两个专项组尚未真实 fire 的候选。预热及已有 fire 的重发保留普通仲裁。
        for (int idx = load_items.size() - 1; idx >= 0; idx--) begin
            if ((adjacent_masks ? (load_items[idx].uid inside {[4:8]}) :
                                  (load_items[idx].uid inside {2, 3, 5, 6, 7, 8})) &&
                data.get_status(load_items[idx].uid).load_issue_epoch == 0)
                load_items.delete(idx);
        end
        if (load_items.size() != 0 ||
            !data.get_status(0).load_writeback || !data.get_status(0).load_pass ||
            !data.get_status(1).load_writeback || !data.get_status(1).load_pass ||
            (adjacent_masks &&
             (!data.get_status(2).load_writeback || !data.get_status(2).load_pass)) ||
            (wait_for_store_addr &&
             (!data.get_status(store_uid).sta_writeback || !data.get_status(store_uid).sta_pass)))
            return;

        if (first_group_fired) begin
            if (!collect_first_loads(second_group, group_items))
                return;
        end else begin
            if (!collect_first_loads(first_group, group_items))
                return;
        end
        // 无暂停操作的选择入口不改变 issue epoch、LSQ 或 DUT 状态。
        // 部分握手时仅剩余未 fire UID 重试，实际是否三路同拍由各 lane 的握手日志证明。
        load_items = group_items;
        if (load_items.size() == 3)
            `uvm_info(get_type_name(),
                      $sformatf("LSQ first issue group lane0/1/2 uid=%0d/%0d/%0d",
                                load_items[0].uid, load_items[1].uid, load_items[2].uid),
                      UVM_LOW)
        if (adjacent_masks && load_items.size() == 2)
            `uvm_info(get_type_name(),
                      $sformatf("LSQ first issue group lane0/1 uid=%0d/%0d",
                                load_items[0].uid, load_items[1].uid),
                      UVM_LOW)
    endfunction
```
中文伪代码：先取默认候选，移除尚未首发的专项目标，保留 STA、STD、预热和已发 UID 的重发。先等预热正常写回，L2 加等当前 Store 正常 STA WB。原入口使用 101 的两组；相邻入口使用 111 后接 011；优先级不决定实际组顺序。

### 相邻入口定向主表

抽象功能描述：为 111 后接 011 生成 9 个对 DUT 合法的主表项。

源码：`mem_ut/ver/ut/memblock/seq/base_seq/memblock_lsq_addr_wait_line_main_sequence.sv:178`。

```systemverilog
    protected virtual function void populate_wait_transactions();
        const bit [63:0] target_addr = 64'h8000_1000;
        int unsigned mdp_wait = seq_csr_common::get_mdp_load_wait_wt();
        main_control_transaction st;

        if (seq_csr_common::get_main_trans_num() != 9 ||
            seq_csr_common::get_load_pip_num_limit() != 3 || !(mdp_wait inside {0, 100}))
            `uvm_fatal(get_type_name(), "adjacent-mask test requires MAIN_TRANS_NUM=9, LDA=3, MDP wait=0/100")
        for (int unsigned uid = 0; uid < 3; uid++)
            append_fill_load(uid, target_addr, uid * 16, 0);

        st = main_control_transaction::type_id::create("adjacent_case_sd");
        st.op_class = MEMBLOCK_OP_CLASS_STORE;
        st.robIdx_value = 3;
        st.src_0 = target_addr;
        st.delay = (mdp_wait == 0) ? 64 : 768;
        st.std_delay_override_valid = (mdp_wait == 0);
        st.std_delay_override = 1024;
        st.std_data_override_valid[0] = 1'b1;
        st.std_data_override[0] = 64'h1234_5678_aabb_ccdd;
        apply_op_class_template(st, MEMBLOCK_LSUOP_SD);
        set_manual_main_transaction(3, st);

        for (int unsigned uid = 4; uid < 9; uid++)
            append_fill_load(uid, target_addr, (uid < 7) ? 256 : 384, 0);
    endfunction
```
中文伪代码：前三个 UID 预热，UID3 是同址 Store；UID4–6 与 UID7–8 两组目标在延迟后的不同窗口首次发射。保持当前配置由既有 MDP wait 指定地址等待或数据等待。

### 批布局与相位计算

抽象功能描述：把请求数、组型映射成建表和发射都能消费的 UID 布局。

源码：`mem_ut/ver/ut/memblock/seq/base_seq/memblock_lsq_addr_wait_line_main_sequence.sv:215`。

```systemverilog
    static function bit get_phase_pad(input int unsigned total, input bit [2:0] mask,
                                      output int unsigned pad);
        pad = 0;
        case (mask)
            3'b101: begin
                if (total inside {18, 142, 146}) return 1'b1;
                if (total inside {20, 144}) begin pad = 1; return 1'b1; end
            end
            3'b111: begin
                if (total inside {18, 98}) return 1'b1;
                if (total inside {20, 100}) begin pad = 1; return 1'b1; end
                if (total inside {22, 102}) begin pad = 2; return 1'b1; end
            end
            3'b011: begin
                if (total inside {14, 107, 110}) return 1'b1;
                if (total inside {16, 109, 112}) begin pad = 1; return 1'b1; end
            end
            3'b001: begin
                if (total inside {10, 72}) return 1'b1;
            end
            default: ;
        endcase
        return 1'b0;
    endfunction

    // 每个预置单笔批只有 SD/LD，可按真实分配改变后续组的空槽相位。
    static function memblock_lsq_sweep_wave_t describe_wave(input memblock_uid_t first_uid,
                                                            input int unsigned pad,
                                                            input bit [2:0] sweep_mask);
        memblock_lsq_sweep_wave_t wave_desc;
        int unsigned width;
        wave_desc.first_uid = first_uid;
        wave_desc.mask = (first_uid < (2 + 2 * pad)) ? 3'b001 : sweep_mask;
        wave_desc.store_uid = (wave_desc.mask == 3'b101) ? first_uid + 1 : first_uid;
        case (wave_desc.mask)
            3'b001: width = 1;
            3'b011, 3'b101: width = 2;
            3'b111: width = 3;
            default: width = 0;
        endcase
        wave_desc.end_uid = wave_desc.store_uid + width + 1;
        return wave_desc;
    endfunction

    static function void get_issue_group(input memblock_lsq_sweep_wave_t wave_desc,
                                         output memblock_uid_t group_uids[$]);
        group_uids.delete();
        for (int unsigned lane = 0; lane < 3; lane++) begin
            if (wave_desc.mask[lane]) begin
                group_uids.push_back(wave_desc.store_uid + group_uids.size() + 1 -
                                     ((wave_desc.mask == 3'b101 && lane == 2) ? 1 : 0));
            end else if (wave_desc.mask == 3'b101 && lane == 1) begin
                group_uids.push_back(wave_desc.first_uid);
            end
        end
    endfunction
endclass
```
中文伪代码：只接受完整布局的请求数。先算前置单组数量，按当前批起始 UID 决定单组或主要组型，再推导 Store、区间终点和发射映射。101 的中间 lane 是早于 Store 的干净填位。

### 正式 sweep 主表

抽象功能描述：按已审定的批布局生成真实、独立的小规模 Store/Load 依赖。

源码：`mem_ut/ver/ut/memblock/seq/base_seq/memblock_lsq_addr_wait_line_main_sequence.sv:284`。

```systemverilog
    protected virtual function void populate_wait_transactions();
        const bit [63:0] target_addr = 64'h8000_1000;
        const bit [63:0] fill_addr = 64'h8000_1048;
        int unsigned total = seq_csr_common::get_main_trans_num();
        int unsigned mdp_wait = seq_csr_common::get_mdp_load_wait_wt();
        int unsigned pad;
        memblock_uid_t first_uid;

        if (!memblock_lsq_replay_sweep_layout::get_phase_pad(total, sweep_mask, pad) ||
            seq_csr_common::get_load_pip_num_limit() != 3 || !(mdp_wait inside {0, 100}))
            `uvm_fatal(get_type_name(),
                       $sformatf("invalid Replay sweep mask=%03b requests=%0d, requires LDA=3 and MDP 0/100",
                                 sweep_mask, total))
        append_fill_load(0, fill_addr, 0, 0);
        append_fill_load(1, target_addr, 16, 0);
        first_uid = 2;
        while (first_uid < total) begin
            memblock_lsq_sweep_wave_t wave_desc;
            main_control_transaction st;
            wave_desc = memblock_lsq_replay_sweep_layout::describe_wave(first_uid, pad, sweep_mask);
            if (wave_desc.mask == 3'b101)
                append_fill_load(first_uid, fill_addr, 0, 0);
            st = main_control_transaction::type_id::create($sformatf("sweep_sd_%0d", wave_desc.store_uid));
            st.op_class = MEMBLOCK_OP_CLASS_STORE;
            st.robIdx_value = MEMBLOCK_ROB_VALUE_W'(wave_desc.store_uid);
            st.src_0 = target_addr;
            st.delay = 0;
            st.std_data_override_valid[0] = 1'b1;
            st.std_data_override[0] = 64'h1234_5678_aabb_ccdd ^ 64'(wave_desc.store_uid);
            apply_op_class_template(st, MEMBLOCK_LSUOP_SD);
            set_manual_main_transaction(wave_desc.store_uid, st);
            for (memblock_uid_t uid = wave_desc.store_uid + 1; uid < wave_desc.end_uid; uid++)
                append_fill_load(uid, target_addr, 0, 0);
            first_uid = wave_desc.end_uid;
        end
    endfunction
```
中文伪代码：先写两条已知地址预热 Load，之后遍历每批 UID 区间。按需写 101 填位，按批写地址一致而数据不同的 SD 和目标 Load。批间只用 UID 区间构造，数据继续走正常 STD 操作数。

### 正式 sweep 发射状态控制

抽象功能描述：按外部进度只驱动当前小批，在释放依赖 Store 后复用正常完成逻辑。

源码：`mem_ut/ver/ut/memblock/seq/virtual_sequence/memblock_lsq_addr_wait_line_vseq.sv:211`。

```systemverilog
    protected virtual function void select_dispatch_items(
        output memblock_issue_q_item_t load_items[$],
        output memblock_issue_q_item_t sta_items[$],
        output memblock_issue_q_item_t std_items[$]
    );
        memblock_uid_t prefix;
        memblock_uid_t group_uids[$];
        memblock_issue_q_item_t group_items[$];
        status_transaction store_status;
        longint unsigned now_cycle;
        bit group_fired;

        // 直接保留公共选择逻辑；父类 9 笔的布局不适用于 sweep。
        issue_sched.select_issue_candidates(load_items, sta_items, std_items);
        prefix = data.dispatch_progress.terminal_done_uid;
        if (prefix >= total)
            return;
        if (prefix < 2) begin
            for (int i = load_items.size() - 1; i >= 0; i--)
                if (load_items[i].uid >= 2)
                    load_items.delete(i);
            sta_items.delete();
            std_items.delete();
            return;
        end

        if (prefix >= current_wave.end_uid) begin
            current_wave = memblock_lsq_replay_sweep_layout::describe_wave(prefix, phase_pad, sweep_mask);
            release_store_cycle = 0;
        end
        memblock_lsq_replay_sweep_layout::get_issue_group(current_wave, group_uids);
        store_status = data.get_status(current_wave.store_uid);
        group_fired = 1'b1;
        foreach (group_uids[i])
            if (data.get_status(group_uids[i]).load_issue_epoch == 0)
                group_fired = 1'b0;
        now_cycle = memblock_sync_pkg::get_dispatch_service_cycle();
        if (group_fired && release_store_cycle == 0)
            release_store_cycle = now_cycle + PIPELINE_SETTLE_CYCLES;

        // 已完成真实首发的 Load 若需重发，继续走原仲裁。未首发者必须列入当前组。
        for (int i = load_items.size() - 1; i >= 0; i--)
            if (load_items[i].uid < current_wave.first_uid ||
                load_items[i].uid >= current_wave.end_uid ||
                data.get_status(load_items[i].uid).load_issue_epoch == 0)
                load_items.delete(i);
        for (int i = sta_items.size() - 1; i >= 0; i--)
            if (sta_items[i].uid != current_wave.store_uid ||
                (!wait_for_store_addr && (release_store_cycle == 0 || now_cycle < release_store_cycle)))
                sta_items.delete(i);
        for (int i = std_items.size() - 1; i >= 0; i--)
            if (std_items[i].uid != current_wave.store_uid ||
                release_store_cycle == 0 || now_cycle < release_store_cycle)
                std_items.delete(i);

        if (group_fired || load_items.size() != 0 ||
            (wait_for_store_addr && (!store_status.sta_writeback || !store_status.sta_pass)))
            return;
        if (collect_first_loads(group_uids, group_items)) begin
            load_items = group_items;
            if (load_items.size() == group_uids.size())
                `uvm_info(get_type_name(),
                          $sformatf("LSQ sweep group first_uid=%0d store_uid=%0d expected_mask=%03b lane_uid_order=%p",
                                    current_wave.first_uid, current_wave.store_uid,
                                    current_wave.mask, group_uids),
                          UVM_LOW)
        end
    endfunction
```
中文伪代码：从公用仲裁获取就绪项。预热期间只发 UID0/1；基于终态前缀进入下一批。先确认当前组都真实发射，再以服务周期给出固定余量；L1 保持 Store 地址和数据迟到，L2 正常发送 STA 并等待其 WB，只延后 STD。只在当前组指定位置未首发且合法就绪时组装，否则复用当前 UID 的常规重发候选。

### 专项 vseq 装配正式 sweep

抽象功能描述：把固定场景和原有 MDP 含义传给专项主表及发射 sequence。

源码：`mem_ut/ver/ut/memblock/seq/virtual_sequence/memblock_lsq_addr_wait_line_vseq.sv:291`。

```systemverilog
    protected virtual task start_issue_dispatch_sequence();
        memblock_lsq_replay_sweep_issue_sequence issue_seq;
        `uvm_create_on(issue_seq, p_sequencer.lintsissue_sqr)
        issue_seq.sweep_mask = get_sweep_mask();
        issue_seq.wait_for_store_addr = (seq_csr_common::get_mdp_load_wait_wt() == 0);
        `uvm_send(issue_seq)
    endtask

    virtual task start_main_dispatch_sequence();
        memblock_lsq_replay_sweep_main_sequence main_seq;
        `uvm_create_on(main_seq, p_sequencer)
        main_seq.sweep_mask = get_sweep_mask();
        `uvm_send(main_seq)
    endtask
endclass
```
中文伪代码：两类 producer 均由原 sequencer 启动；四个 factory vseq 各返回一个固定 mask 值，复用主表、issue 和后端通道；basicTest 仅登记需要真实接口的场景。

## 4. 与 Plan 不一致的实现

原差值补测先采用独立 delay；实测缺少同拍候选后，经评审批次改用专项分组选择。这是与最早方案的主要实现差异，具体源码及中文伪代码见第 3 节前三项。

## 5. Plan 未说明但实现补充的细节

执行中增补相邻组及固定批，方案以 `IMPLEMENTATION_DELTA` 单独登记。环回低槽模式只增加三个有效布局规模，从而多生成一个合法短批；其原因、具体分支和中文伪代码见第 3 节批布局和发射控制。

## 6. 验证结果


已核对预热正常写回、L2 等实际 STA WB、新分配 cause 和 SQ key；旧 Load 被重发时，在已真实接收 UID 上沿用原队列，不从内部波形反向生成刺激。实际场景响应和覆盖结果以逐 seed 最终日志、只读 FSDB 和同排除口径的 PASS URG 为准。外部共用的 driver、watcher、scheduler、checker 无本轮功能修改，因而本评审不展开其实现。

- 三路对齐：5/5 PASS，含默认及 real dispatch smoke。
- 相邻入口：3/3 PASS，实际触发 111 及 011。
- 小批和完整 sweep：8/8、15/15 PASS，实际目标 mask 在 FSDB 核验；Replay 缺口 504 → 11。
- 低槽复测 4/4 PASS，FSDB 记录 101→槽 1/2、011→槽 0/1 或 1/2；同排除口径 URG 确认 +11，Replay 最终未覆盖 0 项。
