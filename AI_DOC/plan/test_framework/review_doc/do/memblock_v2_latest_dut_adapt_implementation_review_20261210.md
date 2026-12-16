# V2 20261210 最新DUT环境适配实现 Review

## 1. 术语与抽象功能说明

| 术语 | 当前中文含义 | 代码落点 | 示例 |
|---|---|---|---|
| ROB、commit、redirect | 后端重排序队列、提交及恢复 | lsq_commit_handler / backend scheduler | 正常提交推进，异常保持 |
| head、key、cursor | 队首、完整flag/value、软件提交游标 | modeled_rob_deq_ptr / commit_cursor_uid | UID游标跳过fault不等于物理ROB正常出队 |
| frame、projection、tail | 冻结后端单元、字段投影及紧邻尾拍 | backend_cycle_transport_t | 主拍10/12，尾拍12/12 |
| idle、reset、epoch | 空闲保持、复位及执行代次 | driver缓存与共享采样包 | reset清缓存并取消旧帧 |
| CSR、V、dvirt、MPRV | 控制状态、当前虚拟化位、访存有效位及权限代理机制 | CSR agent | 无MPRV时两个V相同 |
| raw、LDA0、exception_vec | 原始采样、第0标量写回及24位异常 | integer WB monitor / adapter | 任一新增异常位进入原异常处理 |
| capability、payload | 物理端口能力及完整载荷 | adapter掩码 / CSR pack | 物理24位不等于放宽异常结果检查 |
| UID、watermark、hold | 指令编号、最后成功提交key及驱动持有快照 | commit handler / CSR driver | fault最终空闲不使用旧watermark |

## 2. 范围、权威来源与结论

本次以 `mem_ut_uvm_v2` 的 `7930598304` 为基线，集成 `codex/coverage-all-20261209` 的接口适配。权威 RTL 为 `/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/RTL/XiangShan_latest_v2_20261210` 的 `f2145ad6dd8cd2568711123c28ea5859ef1a60f6`。DTLB 指数据地址转换缓存，SFENCE 指按上下文刷新地址转换，bind 指将观测模型连接到 DUT 信号。

2026-12-10 的三轮方案评审、29 文件源码复核及接口初稿保存在 `/nfs/home/lixiangrui/.tmp/coverage_all_20261209/latest_v2_retest_20261210`。2026-12-16 主线复核补充 DTLB 白盒驱动、覆盖率采样信号、前端桥及 DCacheCtrl 探针，详见[接口矩阵](../../../../analysis/interface/v2/mem_ut_v2_latest_dut_interface_change_summary_20261210.md)。

功能变化：17个新增端口闭合；next从最终提交决定推导；末态保存区分正常后继/fault保持的空闲边界；CSR当前V全链路；LDA0全部24位完整采集。既有结果比较、lane1/2/STA/STD限制不放宽。

## 3. 修改文件覆盖

| 文件 | 修改前 | 修改后与核对 |
|---|---|---|
| `mem_ut/ver/ut/memblock/agent/csr_ctrl_agent_agent/src/csr_ctrl_agent_agent_driver.sv` | 仅访存virt，无当前V字段 | fenceVirt独立字段，约束/驱动前校验/双hold复制/采样/完整载荷 |
| `mem_ut/ver/ut/memblock/agent/csr_ctrl_agent_agent/src/csr_ctrl_agent_agent_interface.sv` | 仅访存virt，无当前V字段 | fenceVirt独立字段，约束/驱动前校验/双hold复制/采样/完整载荷 |
| `mem_ut/ver/ut/memblock/agent/csr_ctrl_agent_agent/src/csr_ctrl_agent_agent_monitor.sv` | 仅访存virt，无当前V字段 | fenceVirt独立字段，约束/驱动前校验/双hold复制/采样/完整载荷 |
| `mem_ut/ver/ut/memblock/agent/csr_ctrl_agent_agent/src/csr_ctrl_agent_agent_xaction.sv` | 仅访存virt，无当前V字段 | fenceVirt独立字段，约束/驱动前校验/双hold复制/采样/完整载荷 |
| `mem_ut/ver/ut/memblock/agent/io_mem_to_ooo_int_wb_agent_agent/src/io_mem_to_ooo_int_wb_agent_agent_interface.sv` | LDA0只有旧10位 | 补14位字段、XZ、UVM复制比较及raw下标映射 |
| `mem_ut/ver/ut/memblock/agent/io_mem_to_ooo_int_wb_agent_agent/src/io_mem_to_ooo_int_wb_agent_agent_monitor.sv` | LDA0只有旧10位 | 补14位字段、XZ、UVM复制比较及raw下标映射 |
| `mem_ut/ver/ut/memblock/agent/io_mem_to_ooo_int_wb_agent_agent/src/io_mem_to_ooo_int_wb_agent_agent_xaction.sv` | LDA0只有旧10位 | 补14位字段、XZ、UVM复制比较及raw下标映射 |
| `mem_ut/ver/ut/memblock/agent/lsqcommit_agent_agent/src/lsqcommit_agent_agent_default_sequence.sv` | 仅旧pending指针；默认入口可随机发事务 | next字段/复制比较/驱动采集/独立缓存；默认入口安全空闲 |
| `mem_ut/ver/ut/memblock/agent/lsqcommit_agent_agent/src/lsqcommit_agent_agent_driver.sv` | 仅旧pending指针；默认入口可随机发事务 | next字段/复制比较/驱动采集/独立缓存；默认入口安全空闲 |
| `mem_ut/ver/ut/memblock/agent/lsqcommit_agent_agent/src/lsqcommit_agent_agent_interface.sv` | 仅旧pending指针；默认入口可随机发事务 | next字段/复制比较/驱动采集/独立缓存；默认入口安全空闲 |
| `mem_ut/ver/ut/memblock/agent/lsqcommit_agent_agent/src/lsqcommit_agent_agent_monitor.sv` | 仅旧pending指针；默认入口可随机发事务 | next字段/复制比较/驱动采集/独立缓存；默认入口安全空闲 |
| `mem_ut/ver/ut/memblock/agent/lsqcommit_agent_agent/src/lsqcommit_agent_agent_xaction.sv` | 仅旧pending指针；默认入口可随机发事务 | next字段/复制比较/驱动采集/独立缓存；默认入口安全空闲 |
| `mem_ut/ver/ut/memblock/common/memblock_common/src/memblock_sync_pkg.sv` | 旧后端投影及587位CSR | 加入next/raw当前V，完整载荷588位及empty/change维护 |
| `mem_ut/ver/ut/memblock/seq/base_seq/memblock_csr_control_base_sequence.sv` | CSR过程赋值/打包不含当前V | 在既有virt赋值处同步fenceVirt；默认/raw/完整打包顺序一致 |
| `mem_ut/ver/ut/memblock/seq/base_seq/memblock_dynamic_csr_change_sequence.sv` | CSR过程赋值/打包不含当前V | 在既有virt赋值处同步fenceVirt；默认/raw/完整打包顺序一致 |
| `mem_ut/ver/ut/memblock/seq/base_seq/memblock_lsqcommit_dispatch_base_sequence.sv` | legacy可能驱动后再取消提交 | 真实DUT强制帧，软件路径补next与成功提交后收敛 |
| `mem_ut/ver/ut/memblock/seq/base_seq_help/dispatch_monitor_event_adapter.sv` | LDA0旧物理异常端口掩码 | 仅LDA0物理掩码匹配24个真实端口，检查谓词和异常结果判断保留 |
| `mem_ut/ver/ut/memblock/seq/base_seq_help/lsq_commit_handler.sv` | 最终pending使用watermark，fault末态清零 | 合法列表后继推导，idle边界正常后继/fault保持，reset清零 |
| `mem_ut/ver/ut/memblock/seq/base_seq_help/memblock_backend_cycle_scheduler.sv` | rollback才预装尾拍，无next | 最终列表后再算next，正常/控制提交也预装紧邻尾拍 |
| `mem_ut/ver/ut/memblock/seq/base_seq_help/memblock_csr_config_state.sv` | CSR过程赋值/打包不含当前V | 在既有virt赋值处同步fenceVirt；默认/raw/完整打包顺序一致 |
| `mem_ut/ver/ut/memblock/seq/base_seq_help/memblock_csr_randomizer.sv` | CSR过程赋值/打包不含当前V | 在既有virt赋值处同步fenceVirt；默认/raw/完整打包顺序一致 |
| `mem_ut/ver/ut/memblock/seq/virtual_sequence/memblock_csr_mapping_transport_negative_vseq.sv` | CSR过程赋值/打包不含当前V | 在既有virt赋值处同步fenceVirt；默认/raw/完整打包顺序一致 |
| `mem_ut/ver/ut/memblock/seq/virtual_sequence/memblock_mmu_sv39_csr_sequence.sv` | CSR过程赋值/打包不含当前V | 在既有virt赋值处同步fenceVirt；默认/raw/完整打包顺序一致 |
| `mem_ut/ver/ut/memblock/seq/virtual_sequence/memblock_pmm_real_vseq.sv` | CSR过程赋值/打包不含当前V | 在既有virt赋值处同步fenceVirt；默认/raw/完整打包顺序一致 |
| `mem_ut/ver/ut/memblock/seq/virtual_sequence/soft_test/memblock_virtualization_framework_selftest_vseq.sv` | CSR过程赋值/打包不含当前V | 在既有virt赋值处同步fenceVirt；默认/raw/完整打包顺序一致 |
| `mem_ut/ver/ut/memblock/tb/csr_ctrl_agent_connect.sv` | 缺新增端口或接线 | 补声明/初值/实例或force，端口方向与位宽静态核对 |
| `mem_ut/ver/ut/memblock/tb/dut_inst.sv` | 缺新增端口或接线 | 补声明/初值/实例或force，端口方向与位宽静态核对 |
| `mem_ut/ver/ut/memblock/tb/io_mem_to_ooo_int_wb_agent_connect.sv` | 缺新增端口或接线 | 补声明/初值/实例或force，端口方向与位宽静态核对 |
| `mem_ut/ver/ut/memblock/tb/lsqcommit_agent_connect.sv` | 缺新增端口或接线 | 补声明/初值/实例或force，端口方向与位宽静态核对 |
| `mem_ut/ver/ut/memblock/env/fcov/dtlb/memblock_dtlb_fcov_bind.sv` | 刷新采样取访存 V | 三个 TLBFA 采样当前 V |
| `mem_ut/ver/ut/memblock/env/fcov/load_unit/memblock_ldu_scalar_fcov.sv` | 模型使用 isPrefetch 别名 | 模型与绑定使用硬件预取标记 fromHwPrefetch |
| `mem_ut/ver/ut/memblock/env/fcov/load_unit/memblock_ldu_scalar_fcov_bind.sv` | 模型使用 isPrefetch 别名 | 模型与绑定使用硬件预取标记 fromHwPrefetch |
| `mem_ut/ver/ut/memblock/env/fcov/store_unit/memblock_storeunit_fcov_bind.sv` | 引用旧地址后缀 _0 | 保留模型输入名并接实际 64 位 vaddr |
| `mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0201-0204/dtlb_0201_0204_input_defaults.svh` | 只驱动访存 V | 三组 DTLB 默认输入统一调用 drive_priv_virt |
| `mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0201-0204/memblock_dtlb_0201_0204_vseq.sv` | 只驱动访存 V | 封装双 V 驱动，在请求配置和 virt_flip 复用 |
| `mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0301-0305/dtlb_0301_0305_input_defaults.svh` | 只驱动访存 V | 三组 DTLB 默认输入统一调用 drive_priv_virt |
| `mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0301-0305/memblock_dtlb_0301_0305_vseq.sv` | 只驱动访存 V | configure_context 同步更新两个 V，校准命中向量注释 |
| `mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0306-0307/dtlb_0306_0307_input_defaults.svh` | 只驱动访存 V | 三组 DTLB 默认输入统一调用 drive_priv_virt |
| `mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0401-0402/dtlb_0401_0402_input_defaults.svh` | 只驱动访存 V | 三组 DTLB 默认输入统一调用 drive_priv_virt |
| `mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0403-0407/dtlb_0403_0407_input_defaults.svh` | 只驱动访存 V | 三组 DTLB 默认输入统一调用 drive_priv_virt |
| `mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0501-0504/dtlb_0501_0504_input_defaults.svh` | 只驱动访存 V | 三组 DTLB 默认输入统一调用 drive_priv_virt |
| `mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0501-0504/dtlb_0501_0504_live_defaults.svh` | 只驱动访存 V | 三组 DTLB 默认输入统一调用 drive_priv_virt |

## 4. 关键实现与调用关系

| 调用阶段 | 函数 | 抽象职责与副作用 |
|---|---|---|
| 后端构造 | lsq_commit_handler::build_lsqcommit_xaction | 从原候选选择构造输入，普通候选计算next |
| 最终帧构造 | memblock_backend_cycle_scheduler::build_cycle_frame | 先完成rollback过滤与fault override，再冻结next与尾拍 |
| 实际输入确认 | lsq_commit_handler::apply_sampled_backend_cycle | 原整投影确认后记账，正常/控制更新idle边界为后继 |
| fault回收 | lsq_commit_handler::finish_fault_head_terminal | 保存fault边界再清token，保留原恢复生命周期 |
| 运输/采集 | LSQ driver/monitor | 两个指针独立缓存、共同帧驱动与同采样号raw发布 |
| CSR构建/确认 | randomizer/config_state/CSR driver/monitor | 所有过程赋值成对，同序93字段588位完整载荷 |

修改前的watermark记录最后成功提交位置。该字段保留原含义；新增idle_rob_deq_ptr保存空闲出队边界，两者在fault终态不同。例：最后正常提交0/159，idle为1/0；最后fault为1/7，idle保持1/7，不能退回旧正常watermark后继或0。

### 4.1 提交决定后的指针

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq_help/lsq_commit_handler.sv:631`。

抽象功能描述：由候选和帧构造调用，将最终获准提交列表转为下一ROB边界，只读公共状态，不申请资源或提交事件。

```systemverilog
    function memblock_rob_key_t project_pending_ptr_next(
            input memblock_uid_t commit_uids[$],
            input bit has_control = 0,
            input memblock_uid_t control_uid = 0);
        memblock_rob_key_t next_key;
        ensure_modeled_rob_deq_ptr_initialized();
        next_key = modeled_rob_deq_ptr;
        if (!modeled_head_valid) next_key = idle_rob_deq_ptr;
        if (commit_uids.size() != 0)
            next_key = rob_order_util::rob_advance(
                data.get_status(commit_uids[commit_uids.size()-1]).get_rob_key(), 1);
        else if (has_control)
            next_key = rob_order_util::rob_advance(data.get_status(control_uid).get_rob_key(), 1);
        return next_key;
    endfunction:project_pending_ptr_next
```
中文伪代码：

本逻辑提供新端口所需的下一head。先确保现有head初始化，默认取有效modeled head，无head则取idle保持值；列表非空取最后项key的环形后继，否则合法control取control后继；无提交与fault直接返回保持值。ensure_modeled_rob_deq_ptr_initialized负责现有初始化门禁，get_status只读权威身份，rob_advance按160项环形加一并翻转flag，不扫描历史主表。


### 4.2 空闲与历史store-fault边界

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq_help/lsq_commit_handler.sv:647`。

抽象功能描述：由原构造入口产生无提交脉冲的输入基线，保持当前head或最终边界，不决定提交资格。

```systemverilog
    function void clear_lsqcommit_xaction(input lsqcommit_agent_agent_xaction tr);
        if (tr == null) begin
            `uvm_fatal("LSQ_COMMIT", "clear_lsqcommit_xaction got null transaction")
        end
        ensure_modeled_rob_deq_ptr_initialized();
        // 中文注释：modeled head 有效时无条件发布其完整 key；active-map 命中只由
        // build_lsqcommit_xaction() 用于 pendingst/pendingMMIOld，不能反向决定 pendingPtr。
        // modeled head无效时发布idle_rob_deq_ptr；该边界区分正常提交后继与fault保持。
        if (modeled_head_valid && !head_pending_ptr_blocked(commit_cursor_uid)) begin
            tr.io_ooo_to_mem_lsqio_pendingPtr_flag  = modeled_rob_deq_ptr.flag;
            tr.io_ooo_to_mem_lsqio_pendingPtr_value = modeled_rob_deq_ptr.value;
        end else if (!modeled_head_valid) begin
            tr.io_ooo_to_mem_lsqio_pendingPtr_flag  = idle_rob_deq_ptr.flag;
            tr.io_ooo_to_mem_lsqio_pendingPtr_value = idle_rob_deq_ptr.value;
        end else if (modeled_head_valid) begin
            // 中文注释：没有已提交 watermark 的初始 pending fault 使用当前 head 的
            // 前一 ROB key，确保 StoreQueue 的 isNotAfter 比较不会把 fault SQ entry
            // 当成已提交项；该 pointer 仅为保持 level sideband 合法，不表示 commit。
            memblock_rob_key_t previous_head;
            previous_head = modeled_rob_deq_ptr;
            if (previous_head.value == 0) begin
                previous_head.value = MEMBLOCK_ROB_SIZE - 1;
                previous_head.flag = ~previous_head.flag;
            end else begin
                previous_head.value--;
            end
            tr.io_ooo_to_mem_lsqio_pendingPtr_flag  = previous_head.flag;
            tr.io_ooo_to_mem_lsqio_pendingPtr_value = previous_head.value;
            `uvm_info("LSQ_COMMIT",
                      $sformatf("hold pendingPtr before scalar fault dual real-WB uid=%0d head=%0d/%0d hold=%0d/%0d sta_wb=%0d std_wb=%0d",
                                commit_cursor_uid,
                                modeled_rob_deq_ptr.flag, modeled_rob_deq_ptr.value,
                                previous_head.flag, previous_head.value,
                                data.get_status(commit_cursor_uid).sta_writeback,
                                data.get_status(commit_cursor_uid).std_writeback), UVM_LOW)
        end else begin
            tr.io_ooo_to_mem_lsqio_pendingPtr_flag  = 1'b0;
            tr.io_ooo_to_mem_lsqio_pendingPtr_value = '0;
        end
        // 中文注释：next使用真实modeled head；历史store-fault的pendingPtr阻塞替代值
        // 不代表ROB已提交，不得传播到next。最终空闲使用区分正常后继与fault保持的idle_rob_deq_ptr。
        if (modeled_head_valid) begin
            tr.io_ooo_to_mem_lsqio_pendingPtrNext_flag = modeled_rob_deq_ptr.flag;
            tr.io_ooo_to_mem_lsqio_pendingPtrNext_value = modeled_rob_deq_ptr.value;
        end else begin
            tr.io_ooo_to_mem_lsqio_pendingPtrNext_flag = idle_rob_deq_ptr.flag;
            tr.io_ooo_to_mem_lsqio_pendingPtrNext_value = idle_rob_deq_ptr.value;
        end
        tr.io_ooo_to_mem_lsqio_pendingst        = 1'b0;
        tr.io_ooo_to_mem_lsqio_pendingMMIOld    = 1'b0;
        tr.io_ooo_to_mem_lsqio_scommit          = '0;
        tr.io_ooo_to_mem_flushSb                = 1'b0;
        tr.io_ooo_to_mem_isStoreException       = latched_is_store_exception;
    endfunction:clear_lsqcommit_xaction
```
中文伪代码：

本逻辑提供所有构造路径的默认输入。空事务句柄直接fatal；初始化head后，有效且未被历史store-fault阻塞时发布真实head，无有效head时发布idle边界，否则维持原前一key阻塞替代值。next始终取真实head或idle边界，不复制阻塞替代值。最后清pending分类及提交/flush脉冲，类别保持已发布值。head_pending_ptr_blocked读取既有store-fault记录，初始化helper不新建事务。


### 4.3 最终fault回收

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq_help/lsq_commit_handler.sv:230`。

抽象功能描述：由原fault终态流程调用，完成原资源回收并保存异常对应的空闲边界，不将异常当普通提交。

```systemverilog
    function void finish_fault_head_terminal();
        bit atomic_fault;

        if (!data.backend_fault_address_ready(fault_head_uid)) return;
        atomic_fault = data.is_atomic_uid(fault_head_uid);
        if (atomic_fault && memblock_sync_pkg::dispatch_real_smoke_active &&
            !data.redirect_recovery_complete()) begin
            `uvm_fatal("ATOMIC_REDIRECT",
                       $sformatf("fault atomic uid=%0d released before redirect recovery completed",
                                 fault_head_uid))
        end
        if (data.fault_redirect_resource_matches(fault_head_uid,
                                                 fault_head_dynamic_epoch)) begin
            data.complete_fault_redirect_resource(fault_head_uid);
        end
        // 异常token的软件终态不是正常ROB提交；最终空闲保持fault key，不取后继。
        idle_rob_deq_ptr = fault_head_rob_key;
        set_commit_cursor_uid(fault_head_uid + 1, "finish_fault_head_terminal");
        if (atomic_fault) begin
            data.release_atomic_barrier_after_terminal(fault_head_uid);
        end
        clear_fault_head_token();
        modeled_head_valid = 1'b0;
        rebase_framework_head_from_commit_cursor();
    endfunction:finish_fault_head_terminal
```
中文伪代码：

本逻辑在fault终态保留正确指针。地址未就绪直接返回；原atomic恢复未收敛则fatal；匹配的fault资源按原规则完成后，先将fault key写入idle边界，再推进软件UID游标，释放原atomic门禁并清token，最后rebase。backend_fault_address_ready只判断原地址记录完成性，资源helper维持原生命周期，rebase在最终无下一UID时使用idle边界；非最终fault仍是原静态UID恢复抽象。


### 4.4 主帧与紧邻尾拍

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq_help/memblock_backend_cycle_scheduler.sv:224`。

抽象功能描述：build_cycle_frame将已经筛选的提交与恢复决定冻结为主/尾投影，供两个原driver在共同边沿运输。

```systemverilog
        // 中文注释：必须在rollback过滤older列表、fault清空列表之后计算；
        // 不采用已取消候选、不按redirect目标移动ROB head。
        next_key = commits.project_pending_ptr_next(frame.commit_uids, frame.has_control, frame.uid);
        frame.transport.head.pending_next_flag = next_key.flag;
        frame.transport.head.pending_next_value = next_key.value;
        if (frame.rollback || frame.commit_uids.size() != 0 || frame.has_control) begin
            // 正常/控制提交后紧邻一拍让RegNext(deqPtr)追上RegNext(next_out)；
            // 尾拍随主帧预装载，取消/reset整帧处理，无等待气泡保留旧head。
            frame.transport.has_tail = 1;
            frame.transport.tail = frame.transport.head;
            frame.transport.tail.pending_flag = next_key.flag;
            frame.transport.tail.pending_value = next_key.value;
            frame.transport.tail.scommit = 0;
            frame.transport.tail.pending_st = 0;
            frame.transport.tail.pending_mmio = 0;
            frame.transport.tail.redirect_valid = 0;
        end
```
中文伪代码：

本逻辑保证新next来自最终列表。先从过滤后的正常列表/control状态计算next并写入主帧；rollback或普通/control提交需要尾拍时，复制主帧，将pending改成next，保留next自身，清提交数、pending分类及redirect有效位。project_pending_ptr_next只计算head，不再选择资格；取消、复位和主尾回执继续由原共同帧协议处理，尾拍不重复发布提交事件。


### 4.5 LSQ实际驱动与缓存

源码位置：`mem_ut/ver/ut/memblock/agent/lsqcommit_agent_agent/src/lsqcommit_agent_agent_driver.sv:116`。

抽象功能描述：由原主循环和帧运输调用，驱动一组完整输入并保存之后空闲所需电平，提交资格由producer负责。

```systemverilog
task lsqcommit_agent_agent_driver::send_pkt(lsqcommit_agent_agent_xaction tr);
    vif.drv_mp.drv_cb.io_ooo_to_mem_lsqio_pendingPtr_flag <= tr.io_ooo_to_mem_lsqio_pendingPtr_flag;
    vif.drv_mp.drv_cb.io_ooo_to_mem_lsqio_pendingPtrNext_flag <= tr.io_ooo_to_mem_lsqio_pendingPtrNext_flag;
    vif.drv_mp.drv_cb.io_ooo_to_mem_lsqio_pendingPtr_value <= tr.io_ooo_to_mem_lsqio_pendingPtr_value;
    vif.drv_mp.drv_cb.io_ooo_to_mem_lsqio_pendingPtrNext_value <= tr.io_ooo_to_mem_lsqio_pendingPtrNext_value;
    vif.drv_mp.drv_cb.io_ooo_to_mem_flushSb <= memblock_sync_pkg::backend_cycle_mode ?
        memblock_sync_pkg::backend_flushsb_requested : tr.io_ooo_to_mem_flushSb;
    if (memblock_sync_pkg::backend_cycle_mode && memblock_sync_pkg::backend_flushsb_requested) begin
        memblock_sync_pkg::backend_flushsb_requested = 0;
        memblock_sync_pkg::backend_flushsb_driven = 1;
    end

    vif.drv_mp.drv_cb.io_ooo_to_mem_lsqio_pendingMMIOld <= tr.io_ooo_to_mem_lsqio_pendingMMIOld;
    vif.drv_mp.drv_cb.io_ooo_to_mem_lsqio_pendingst <= tr.io_ooo_to_mem_lsqio_pendingst;
    vif.drv_mp.drv_cb.io_ooo_to_mem_lsqio_scommit <= tr.io_ooo_to_mem_lsqio_scommit;
    vif.drv_mp.drv_cb.io_ooo_to_mem_isStoreException <= tr.io_ooo_to_mem_isStoreException;
    cached_sideband_valid = 1'b1;
    cached_pending_ptr_flag = tr.io_ooo_to_mem_lsqio_pendingPtr_flag;
    cached_pending_ptr_next_flag = tr.io_ooo_to_mem_lsqio_pendingPtrNext_flag;
    cached_pending_ptr_value = tr.io_ooo_to_mem_lsqio_pendingPtr_value;
    cached_pending_ptr_next_value = tr.io_ooo_to_mem_lsqio_pendingPtrNext_value;
    cached_pending_st = tr.io_ooo_to_mem_lsqio_pendingst;
    cached_pending_mmio_ld = tr.io_ooo_to_mem_lsqio_pendingMMIOld;
    cached_is_store_exception = tr.io_ooo_to_mem_isStoreException;

endtask:send_pkt
```
中文伪代码：

本逻辑将两组指针分别写入clocking输出，并按原协议合成flushSb。接着驱动pending分类、提交数和类别，最后各自缓存当前/下一指针及level字段。等待和取消路径只复用这些缓存，不重复提交脉冲；reset清两个缓存，主帧后继由预装载尾拍收敛。该函数没有扫描、分配或业务提交副作用。


### 4.6 真实DUT与legacy边界

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq/memblock_lsqcommit_dispatch_base_sequence.sv:119`。

抽象功能描述：send_lsqcommit_cycle在任何item驱动前拒绝缺失共同帧的真实DUT主表拓扑，防止已驱动next后再取消提交。

```systemverilog
    // 真实DUT必须使用共同帧，在驱动前冻结提交资格；旧路径仅用于软件自测。
    if (memblock_sync_pkg::dispatch_real_smoke_active && !memblock_sync_pkg::backend_cycle_mode) begin
        `uvm_fatal("BACKEND_FRAME", "real DUT LSQ commit requires backend_cycle_mode before driving pendingPtrNext")
    end
```
中文伪代码：

本逻辑只检查新增指针必需的运输前提。真实DUT开关有效而共同帧关闭时先fatal，不运行后续start_item；共同帧开启则进入原transport路径，legacy仅保留software-only使用。该门禁不改变DUT输出比较或结果判定。

## 5. CSR与LDA0全链路核对

CSR xaction字段宏包含fenceVirt，随机约束要求当前支持范围内与priv_virt一致；每个过程赋值入口也同步设置，手工配置由driver驱动前fatal校验。CSR level hold与L2 flush hold均复制完整xaction，payload驱动统一经drive_csr_payload，因而无需另建当前V镜像。monitor逐拍采入raw.priv_fence_virt，empty清零、payload_changed参与变更判断；producer make_runtime_payload同字段赋值。完整载荷两侧93字段顺序一致、位数588，保留原确认严格性。被动整核不施加无MPRV限制。

LDA0 interface/xaction/connect/有效写回XZ检查及raw映射覆盖全部24位，raw异常位不会被归零或过滤。adapter只更新LDA0“物理端口是否存在”掩码为FFFFFF，lane1/2及STA/STD限制、metadata检查和handler异常结果规则保持。没有新增驱动DUT输出的行为。

## 6. 静态验证与风险

主线静态校验包含 1354 个顶层端口、2168 条交接路径、17 个新增字段、LDA0 的 24 位异常和 CSR 的 93 个字段共 588 位。305 项检查通过，另枚举 320 个 ROB 环形后继。证据位于 `/nfs/home/lixiangrui/.tmp/v2dut.nrM0eWtp` 下的 `adapt_static_checks.json`、`adapt_port_and_path_audit.json` 和 `adapt_rob_successor_320_cases.json`。

高频提交路径只读最终列表尾部和状态。最终 fault 回收后由 idle_rob_deq_ptr 保持原位置。非最终 fault 恢复沿用静态 UID 重新定位下一条事务，逐周期 ROB 恢复等价仍在该抽象的验证范围之外。

## 7. Plan对齐检查

对应方案：[20261210必要适配方案](../../plan/do/memblock_v2_latest_dut_adapt_plan_20261210.md)。同时检查既有后端帧、虚拟化方案，已增加本次接口补充链接。

### 与 plan 不一致的实现

主线实现与修订后的方案一致。执行期增加的内容见方案 IMPLEMENTATION_DELTA 及下节。

### plan 未说明但实现补充的细节

执行中明确的default sequence安全空闲、LSQ reset固定DRV_0及被动整核当前V检查范围均已写回方案IMPLEMENTATION_DELTA章节；没有隐藏扩展到RTL、checker或新参数。

#### DTLB 白盒上下文

抽象职责是保证绕过 CSR agent 的初始化、普通请求和上下文切换在无 MPRV 条件下使用一致的刷新范围。原序列直接 force 访存 V，独立的刷新 V 仍可能来自顶层。源码见第 3 节的 0201–0204、0301–0305 序列及 7 个默认输入文件。

```text
drive_priv_virt(模块路径, V)
    使用原 drive 在模块路径下驱动 io_csr_priv_virt 为 V
    在同一时刻驱动 io_csr_priv_fenceVirt 为 V
    两个路径由原有 driven_paths 去重记录，场景退出时统一释放
初始化传 0，发请求传 virt，翻转时传 !virt，配置上下文时传 stage != 0
```

#### 覆盖率采样和主线接线

抽象职责是让模型使用新版 RTL 的实际信号，并保留主线并行开发的功能。文件逐项见第 3 节。

```text
TLBFA_1、_2、_3 刷新采样取 fenceVirt，请求侧继续使用访存 V
LoadUnit 的模型输入和连接两端均使用 io_tlb_req_bits_fromHwPrefetch
StoreMisalignBuffer 从 io_vecWriteBack_1_bits_vaddr 取回 64 位地址
dut_inst 保留前端桥的连续驱动，dispatch_monitor_event_adapter 按真实 STA 通道认领原子反馈
```

## 8. 2026-12-10 初版评审范围

下表记录原工作区进入初版评审前已有的改动。2026-12-16 集成时以第 3 节为实际源码清单。主线已有用例和编译选项继续使用，独立试验排除配置保存在原工作区归档中。

| 类别 | 文件 | 原功能方向/处理 |
|---|---|---|
| 既有Buglist文档 | `AI_DOC/buglist/rm/v2/rm_buglist_2026-W50_20261207.md` | 原用户内容，本次未覆盖；其独立正确性不纳入本次适配review |
| 既有Buglist文档 | `AI_DOC/buglist/rtl/v2/rtl_buglist_2026-W50_20261207.md` | 原用户内容，本次未覆盖；其独立正确性不纳入本次适配review |
| 覆盖率配置/模型 | `mem_ut/ver/ut/memblock/cfg/vcs_mk/coverage_exclude.cfg` | 原用户内容，本次未覆盖；其独立正确性不纳入本次适配review |
| 覆盖率配置/模型 | `mem_ut/ver/ut/memblock/cfg/verif/project_cfg_vcs.mk` | 原用户内容，本次未覆盖；其独立正确性不纳入本次适配review |
| 覆盖率配置/模型 | `mem_ut/ver/ut/memblock/env/fcov/dtlb/memblock_dtlb_fcov_bind.sv` | 原用户内容，本次未覆盖；其独立正确性不纳入本次适配review |
| 覆盖率配置/模型 | `mem_ut/ver/ut/memblock/env/fcov/load_unit/memblock_ldu_scalar_fcov.sv` | 原用户内容，本次未覆盖；其独立正确性不纳入本次适配review |
| 覆盖率配置/模型 | `mem_ut/ver/ut/memblock/env/fcov/load_unit/memblock_ldu_scalar_fcov_bind.sv` | 原用户内容，本次未覆盖；其独立正确性不纳入本次适配review |
| 既有用例逻辑 | `mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0301-0305/memblock_dtlb_0301_0305_vseq.sv` | 原用户内容，本次未覆盖；其独立正确性不纳入本次适配review |
| 既有用例逻辑 | `mem_ut/ver/ut/memblock/tc/src/basicTest.sv` | 原用户内容，本次未覆盖；其独立正确性不纳入本次适配review |
| 既有用例逻辑 | `mem_ut/ver/ut/memblock/tc/src/soft_test/soft_test_tc_dispatch_smoke.sv` | 原用户内容，本次未覆盖；其独立正确性不纳入本次适配review |

## 9. 主线复核与验证

独立初审在 `/nfs/home/lixiangrui/.tmp/v2dut.nrM0eWtp/code_review.txt` 中指出直接驱动的 DTLB 与顶层 CSR 可能使用不同的 V 位。第 7 节已补齐这条路径。新旧输入对照覆盖三个 TLBNonBlock 模块及 24 处调用。

2026-12-16 在 eda01 以两份独立源码副本分别重新编译。两个批次的 826 个受控 mem_ut 文件与主线逐一核对 SHA256，VCS 实际解析的 2009 个 RTL 文件与新版 filelist 完全一致。每个批次的任务、源码摘要、控制器返回值和逐条日志分别见 `tasks.json`、`manifest.json`、`controller.rc` 和 `results/status`。

| 批次 | 配置 | 通过数 | 冻结输入数 |
|---|---|---:|---:|
| [final_default](/nfs/home/lixiangrui/.tmp/v2dut.nrM0eWtp/final_default/results/summary.log) | 主线默认编译配置 | 21/21 | 2853 |
| [final_all](/nfs/home/lixiangrui/.tmp/v2dut.nrM0eWtp/final_all/results/summary.log) | Vector US、LoadUnit、StoreUnit、DTLB 功能覆盖率，代码覆盖率及波形 | 24/24 | 2854 |

共 45 次运行，按 seed 去重为 24 个。控制器返回 0，所有任务均为 EXIT_CONFIRMED、rc=0、UVM_ERROR 和 UVM_FATAL 为 0，具备成功标志及 $finish。编译器报告的关键字、枚举赋值、等待表达式、数字位宽及工具选项警告见编译日志。URG 读取了全开配置的 24 个测试，定向回归的分支覆盖率为 51090/79693，见 `/nfs/home/lixiangrui/.tmp/v2dut.nrM0eWtp/branch_report/dashboard.txt`。复核记录见 `/nfs/home/lixiangrui/.tmp/v2dut.nrM0eWtp/recheck.txt`。

- 基础用例为 `basicTest / virtual_base_sequence / default`。真实分派覆盖常规、AMO 和前端桥，另验后端周期、虚拟化、CSR 负例、PMM10 和 4 个软件用例。全开配置额外运行 CSR 默认负例、W51 原 seed 和 192 个请求的分派场景。
- 两个批次的动态 CSR 原 seed `755728558` 都运行 10000 个请求，最终 Store 表对账通过。两组日志中 1360 条 RM_LS_TRACE_COMPARE 的 COMMIT 记录逐条相同，摘要见 `/nfs/home/lixiangrui/.tmp/v2dut.nrM0eWtp/csr_compare.json`。DTLB 的 `02_guest` 检查 62 个窗口，`0804_live` 检查 30 个窗口，`08_scope` 原 seed `1285946320` 核对 42 个刷新窗口、420 次请求、420 次返回及 420 次 way 检查。
- 覆盖边界为上述定向场景。主动虚拟化激励采用无 MPRV 约束。历史 82 个失败 seed 的责任归类仍见[原回归分析](../../../../analysis/testcase_flow/latest_v2_82seed_regression_analysis_20261211.md)。归档副本已用 URG 独立读取其中 22 个通过用例的 Line 数据，另核实全部 60 份失败波形。
