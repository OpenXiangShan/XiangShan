# MemBlock V2 公共翻译参考与控制解耦实现 Review

日期：2026-11-25。状态：实现与最新19项基础/专项验收完成，独立源码review PASS；正式20800次campaign尚未完成。各历史轮次结果以第13.1最新统一状态为准。

关联方案：`AI_DOC/plan/rm_plan/do/memblock_rm_shared_context_decoupled_formal_plan_20261124.md`。基线：`15101253e2874df71a3e8590d930a901d778a4d4`；实现工作树：`.codex_memblock_rm_shared_context_20261124`。本轮只修改 UVM/SystemVerilog 测试框架与文档，不修改 RTL。

## 1. 术语与抽象功能说明

| 英文术语 | 当前文档中的中文含义 | 对应代码对象或落点 | 使用场景/示例 |
|---|---|---|---|
| UID | 测试框架一条主表指令的编号，用于提交事实与实际证据归属 | `memblock_uid_t` | UID0 实际证据暂缺不阻止 UID1 的提交参考捕获 |
| ROB key | 后端指令位置和回绕标记 | `memblock_rob_key_t` | UID 相同但 ROB 不同不能认作同次执行 |
| epoch | 区分 reset、动态重发或目标 issue 的代次 | `dynamic_epoch/reset_epoch/*_issue_epoch` | redirect 后旧实例证据不得套给新实例 |
| observer / callback | 提交获准后同步接收事实的观察接口及其函数调用 | `memblock_commit_observer::on_commit` | 回调返回前已算出参考，无 ready/ack |
| reference / candidate | 提交时算出的纯派生参考及备选结果 | `rm_commit_reference/full_item/prefix_item` | 后续 CSR 变化后仍比较原 PA/异常结论 |
| prefix / full | 跨页 Load 的首页前缀候选与继续后页候选 | `split_prefix_bytes` | 首页独立 D 错误证明成立时不要求未执行后页 |
| canonical / live | L2TLB responder 使用的公共当前页表映射 | `tlb_entry_by_key` | VPN 与公共 CSR 查表，无 UID 页表历史 fallback |
| provenance / token | 实际响应的运输来源及每次握手标识 | later-split record | 只证明 NC/MMIO 响应归属，不提供期望 PTE |
| producer / watermark | 实际事实生产者及其处理完成采样水位 | DCache/Uncache/split 水位 | 水位未到 WB sample 时，缺事实不能解释为事实不存在 |
| owner / checkpoint | 控制动作的归属身份及固定实际内存快照 | `memblock_control_owner_t/memblock_store_checkpoint` | 两个 CHECK_STORE 分别持有自己的值副本 |
| overlay / batch | 已提交实际内存覆盖值及尚未结算的本拍写集合 | `write_overlay_*/dcache_write_batch` | batch 未清空时不能截取 CHECK_STORE 边界 |
| cursor / deferred | RM 顺序消费位置及证据未齐的暂缓结果 | `ls_model.current_uid/deferred` | 比较等待沿用 1ns 轮询和 256 次预算 |
| fake sink | 只统计人工提交事实的 soft 接收者 | `memblock_soft_commit_observer` | software-only 场景不伪造真实 WB |
| fixture / WB / actual / expected | 软件专项人工构造环境、已采集写回、实际值、独立期望值 | `extra_*`与WB历史 | 在提交捕获后补WB，不以实际exception反推期望PF |
| generation / beat / NC | 表项或响应代次、总线返回分拍、非缓存访问属性 | L2响应历史与later-split record | token同代次且响应完成后，才允许NC覆盖后页翻译故障 |
| PBMT / PMM / STD | 页表内存类型、指针掩码、Store 数据操作数 | 公共派生、PMM helper、冻结 STD | HSV 地址与 STD 数据分开处理 |
| `DTLB / PTW / fromHwPrefetch` | 数据地址翻译、页表返回及硬件预取来源属性；本轮仅适配专项驱动输入 | DTLB defaults、`drive_l2_query/drive_beat` | 局部自行返回来源为0，live返回仍由原有responder产生 |
| `size / lastVa / prepf` | 访问宽度编码、完整地址的末字节地址、页表权限前的格式故障 | `req_bits_size`与DTLB预检查 | size=0表示1字节；size=2表示4字节，未知size会使末地址和PF不确定 |

## 2. 总体结果及修改前后

修改前，RM 通过 UID 获取提交前复制的 CSR/PTE，或者取已完成响应 payload；PMM 还在 issue 保存独立 masked 页副本。该数据链同时承担运输归属和参考输入，后续同 VPN 响应、表项覆盖、fence 以及晚消费容易混淆生命周期。原 CHECK_STORE 比较实时 overlay，晚比较可能看到年轻写入。

修改后，框架在六个真实提交位置同步通知；RM 在这次调用中读取唯一公共 CSR，以完整 VPN 只读查询公共 canonical 表，计算 PA、权限、PBMT、PMM、VA/GPA 和异常等纯结果。回调不等待 WB、不推进顺序比较。后台只取已计算结果并等待独立实际证据，CSR/fence/dispatch 不查询 RM 进度。CHECK_STORE 在实际生产者排空且同采样完成时固定三张 packed 值表，随后提交只交付句柄。

```mermaid
flowchart LR
  A[唯一提交方批准 rob_commit] --> B[同步 publish_commit_event]
  B --> C[RM 公共 CSR 与 VPN 只读查表]
  C --> D[保存纯派生候选]
  B --> E[原退休/恢复/后续控制]
  D --> F[后台按 UID 顺序比较]
  G[独立 WB/总线/split 实际证据] --> F
  H[实际排空与双生产水位] --> I[固定 CHECK_STORE 快照]
  I --> B
  I --> F
```

图中没有从 RM 后台比较指向框架放行的边。同步计算只增加同一仿真时刻的函数调用，不形成硬件拍等待。独立实际证据可以晚到；晚到只影响后台消费。

## 3. 完整修改文件索引

以下路径均以 `mem_ut/ver/ut/memblock/` 为前缀；仅列本次实现源文件，文档及 CSV 在第 11 章说明。

| 文件 | 修改职责及本 review 落点 |
|---|---|
| `env/src/memblock_rm/memblock_rm.sv` | 同步捕获、候选选择、PMM、最终快照比较与结束审计；第 5/7 章 |
| `env/src/memblock_rm/rm_ls_core.sv` | 纯派生 split 元数据及完整值复制；第 5 章 |
| `seq/base_seq_help/memblock_rm_readonly_api.sv` | 公共 CSR/完整 VPN 查询、纯身份/运输证据、删除旧 UID 期望入口；第 4 章 |
| `seq/base_seq_help/common_data_transaction.sv` | 删除旧快照 map/构造，完整 VPN，观察连接、事件移交和残余审计；第 4/6/7 章 |
| `seq/base_seq_help/memblock_tlb_entry.sv` | 删除 RM snapshot class 与 PMM issue 页副本；第 4 章 |
| `seq/base_seq_help/memblock_commit_observer.sv` | 新抽象接口、值事件、固定实际快照；第 6 章 |
| `seq/base_seq_help/lsq_commit_handler.sv` | 六处提交同步发布；第 6 章 |
| `seq/base_seq_help/status_transaction.sv` | 控制快照引用及 reset 清理；第 7 章 |
| `seq/base_seq_help/mem_base_sequence.sv` | 实际双生产水位、排空采样和深复制 source；第 7 章 |
| `seq/base_seq_help/memblock_control_barrier_service.sv` | CHECK_STORE 原控制协议之后等待实际边界；第 7 章 |
| `env/src/memblock_env.sv` | connect 阶段绑定单向观察者和独立 source；第 8 章 |
| `seq/base_seq/memblock_main_dispatch_auto_build_main_table_base_sequence.sv` | 真实 admission 之前检查静态绑定；第 8 章 |
| `seq/seq_pkg.sv` | dispatch 类型之后、status/common 之前引入观察类型；第 8 章 |
| `seq/base_seq/memblock_l2tlb_base_sequence.sv` | 38 位 responder VPN 显式零扩展接入 52 位 readonly finder，UID 回填明确为运输身份用途；第 4 章 |
| `seq/base_seq/soft_test/soft_test_memblock_dispatch_smoke_sequence.sv` | fake sink 定义及人工基础入口绑定；第 8 章 |
| `seq/base_seq/soft_test/soft_test_memblock_backend_cycle_sequence.sv` | 人工 backend-cycle 入口绑定；第 8 章 |
| `seq/base_seq/soft_test/soft_test_memblock_dispatch_fault_smoke_sequence.sv` | 人工 fault 入口绑定；第 8 章 |
| `seq/base_seq/soft_test/soft_test_memblock_pending_mmio_directed_sequence.sv` | 人工 pending/mmio 入口绑定；第 8 章 |
| `seq/base_seq/soft_test/soft_test_rm_provenance_followup_sequence.sv` | public canonical 优先与无历史 fallback 自测迁移；第 8 章 |
| `seq/virtual_sequence/soft_test/memblock_virtualization_rm_selftest_vseq.sv` | 公共 CSR 发布、候选计算、PMM 与提交解耦/快照专项；第 8 章 |
| `seq/virtual_sequence/dtlb_0102/memblock_dtlb_0102_pipeline_vseq.sv` | 执行补充第11项（102），真实请求驱动helper：1处输入路径同义改名；第11.12章 |
| `seq/virtual_sequence/dtlb_0103_0105/dtlb_0103_0105_input_defaults.svh` | 执行补充第11项（102），局部初始化块：6处请求路径改名及3处PTW返回来源0；第11.12章 |
| `seq/virtual_sequence/dtlb_0101/memblock_dtlb_0101_source_vseq.sv` | 执行补充第11项（102），真实请求驱动helper：1处输入路径同义改名；第11.12章 |
| `seq/virtual_sequence/dtlb/0306-0307/dtlb_0306_0307_input_defaults.svh` | 执行补充第11项（102），局部初始化块：6处请求路径改名及3处PTW返回来源0；第11.12章 |
| `seq/virtual_sequence/dtlb/0201-0204/dtlb_0201_0204_input_defaults.svh` | 执行补充第11项（102），局部初始化块：6处请求路径改名及3处PTW返回来源0；第11.12章 |
| `seq/virtual_sequence/dtlb/0701-0705/memblock_dtlb_0701_0705_vseq.sv` | 执行补充第11项（102），真实请求驱动helper：2处输入路径同义改名；第11.12章 |
| `seq/virtual_sequence/dtlb/0401-0402/dtlb_0401_0402_input_defaults.svh` | 执行补充第11项（102），局部初始化块：6处请求路径改名及3处PTW返回来源0；第11.12章 |
| `seq/virtual_sequence/dtlb/0301-0305/dtlb_0301_0305_input_defaults.svh` | 执行补充第11项（102），局部初始化块：6处请求路径改名及3处PTW返回来源0；第11.12章 |
| `seq/virtual_sequence/dtlb/0403-0407/dtlb_0403_0407_input_defaults.svh` | 执行补充第11项（102），局部初始化块：6处请求路径改名及3处PTW返回来源0；第11.12章 |
| `seq/virtual_sequence/dtlb/0403-0407/memblock_dtlb_0403_0407_vseq.sv` | 执行补充第11项（102），真实请求驱动helper：2处输入路径同义改名；第11.12章 |
| `seq/virtual_sequence/dtlb/0501-0504/dtlb_0501_0504_input_defaults.svh` | 执行补充第11项（102），局部初始化块：6处请求路径改名及3处PTW返回来源0；第11.12章 |
| `seq/virtual_sequence/dtlb/0501-0504/dtlb_0501_0504_live_defaults.svh` | 执行补充第11项（102），live初始化块：6处请求路径改名，保持原返回所有权；第11.12章 |
| `seq/virtual_sequence/dtlb/0306-0307/memblock_dtlb_0306_0307_vseq.sv` | 执行补充第12项，`cross_probe()`有能力端口明确4字节片段size=2；第11.13章 |

本表现已包含33个实现源文件（25个SV、8个SVH）；新增13个DTLB文件属于同轮回归输入接口适配与size完整性修复，不能误认为新增了13个RM控制组件。

## 4. 公共翻译输入与旧历史删除

功能特性：expected 页表的来源收敛为公共输入；UID 保留指令身份作用。旧 `memblock_rm_access_snapshot_t`、`rm_access_snapshot_by_uid`、`freeze_access_reference_for_rm/get_rm_access_snapshot` 原来保存两页 PTE、CSR 和 PMM 页副本，由提交/fault 路径生产、RM 消费。它们已连同构造/copy/reset 闭包删除，替代者是当前公共 CSR 查询和回调产生的纯派生候选。

旧 UID 期望 API `read_tlb_request_context_for_rm/resolve_tlb_entry_for_rm/read_pmm_arch_reference_for_rm` 不再作为生产入口；后页 completed payload 查询已替换为不返回 PTE 的 provenance 查询。`memblock_uid_tlb_record` 中原真实运输 payload/CSR 继续用于 DTLB hit/response、getGpa、后页和实际身份，不能误称为“所有 UID 记录都删除”。PMA/PMP 的原访问时上下文也保留，其生命周期不属于本次页表参考替换。

### 4.1 公共 CSR 基线

抽象功能描述：RM 同步捕获阶段读取 monitor 已发布的唯一运行控制，并导出局部值，不创建页映射。

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq_help/memblock_rm_readonly_api.sv`，函数/对象：`read_shared_mmu_context_for_rm`。功能简析：下面片段用于核对该对象的输入边界、状态变化和返回条件。

```systemverilog
    context_view='0;
    if (memblock_sync_pkg::l2tlb_runtime_reset_active || !try_get_common_data(data) ||
        !memblock_sync_pkg::get_latest_runtime_csr_snapshot(raw,raw_seq) || !raw.valid)
        return 0;
    data.apply_raw_csr_runtime(raw,raw_seq);
    if (data.mmu_csr_state==null) return 0;
    csr=mmu_csr_runtime_state::type_id::create("rm_shared_context_local");
    csr.copy_from(data.mmu_csr_state);
```
中文伪代码：

1. 本段承担公共 CSR 有效性判定。
2. 先清输出；reset 期间、公共数据不存在或 monitor 未发布有效 raw 时返回失败。否则刷新公共镜像并复制到本次局部 CSR；局部字段导出后结束本次计算。
3. 子函数职责：get_latest_runtime_csr_snapshot 只取 monitor 基线；apply_raw_csr_runtime 刷新公共镜像；copy_from 复制值，均不提供 RM 进度许可。

正常启动没有 CSR 时后台可等待；真实提交回调缺基线则保存明确的参考合同错误，不能稍后借新 CSR 补算。

### 4.2 canonical 只读查表

抽象功能描述：以一次局部公共控制及完整 VPN 查询公共页表，返回请求侧派生字段，不建表、不取 UID 历史。

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq_help/memblock_rm_readonly_api.sv`，函数/对象：`resolve_shared_tlb_entry_for_rm`。功能简析：下面片段用于核对该对象的输入边界、状态变化和返回条件。

```systemverilog
    if (!data.find_existing_l2tlb_entry_by_req_with_snapshot(request_vpn,
        context_view.s2xlate,csr,page_context.request_key,page_context.entry_key,
        lookup_result,entry) || entry==null) begin
        page_context.valid=0;return 0;
    end
    copy_tlb_entry(entry,entry_view);
    page_context.range_hit=lookup_result==MEMBLOCK_TLB_LOOKUP_RANGE_HIT;
    data.derive_tlb_request_fields(entry,request_vpn,context_view.s2xlate,csr,
        page_context.request_translation_valid,page_context.request_s1_resolved_ppn,
        page_context.request_s2_resolved_ppn,page_context.request_gvpn);
    return 1;
```
中文伪代码：

1. 本段承担公共表查询与请求级派生。
2. 先按完整 VPN、s2xlate 和局部 CSR 查已有 exact/range entry；不存在立即返回失败并标记 page_context 无效。命中后复制页属性，记录 range hit，按请求 VPN 派生 PPN/GVPN，返回成功。
3. 子函数职责：find_existing_l2tlb_entry_by_req_with_snapshot 只查询已有映射；copy_tlb_entry 返回值视图；derive_tlb_request_fields 处理大页等请求偏移。

common 的 request VPN 参数由 38 扩到 52 位，并以 `{12'b0,vpn}` 构造 lookup key，避免 RM 独立 PMM 地址的高位被截断。PBMT 仍由原确定性规则推导，响应 C-2 处理未改成永久写回公共故障。

### 4.3 身份和实际运输信息保留

抽象功能描述：为已提交实例提供地址几何、代次及真实运输归属，不作为 CSR/PTE expected 来源。

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq_help/memblock_rm_readonly_api.sv`，函数/对象：`read_access_identity_for_rm`。功能简析：下面片段用于核对该对象的输入边界、状态变化和返回条件。

```systemverilog
    identity.valid=1;identity.uid=uid;
    identity.is_hypervisor_inst=memblock_op_behavior_util::is_guest_memory(
        main_tr.fuType,main_tr.fuOpType);
    identity.raw_address=identity.is_hypervisor_inst ? main_tr.src_0 :
        main_tr.src_0+{{52{main_tr.imm[11]}},main_tr.imm[11:0]};
    identity.request_fullva=identity.raw_address;
    identity.request_vaddr={14'b0,identity.raw_address[49:0]};
    identity.request_vpn=identity.request_vaddr[63:12];
    identity.address_inputs_valid=1;identity.request_valid=1;identity.checkfullva=1;
    identity.cmd=main_tr.fuType==MEMBLOCK_FUTYPE_STU ? 3'd1 : 3'd0;
    identity.size={1'b0,main_tr.fuOpType[1:0]};
```
中文伪代码：

1. 本段承担区分指令身份与翻译输入。
2. 读取主表和 status 后，联合 fuType/fuOpType 判定特殊访存；特殊访存 raw 地址取 src_0，其余保留普通地址加法；导出完整原始地址、50位请求地址、VPN、cmd 和 size。后续补执行代次及首发采样标量。
3. 子函数职责：is_guest_memory 负责联合分类；本段不调用页表历史或 CSR snapshot 读取。

后页 provenance API 严查 UID/dynamic/ROB/VPN/s2xlate/token/sample/generation；内部可核验运输 payload 身份，但输出不含 PTE。缺证据与候选预期缺页是两类不同错误。

## 5. RM 同步捕获与延后消费

功能特性：把参考计算从晚比较移至提交同一时刻，同时保留原顺序比较及独立实际证据。旧 `observer_build_commit_item_with_observation` 将查页、算期望和等待实际混在一起；新实现由 `observer_on_commit` 捕获，原构造入口只选择已经保存的候选。

`rm_commit_reference` 保存提交事件值、主表/status 值视图、full/prefix 的 `rm_ls_program_item_t` 和各自错误；不保存 CSR/PTE 对象。`rm_ls_program_item_t` 新增 split 前缀字节数、后页翻译故障标志、后页 VPN/s2xlate/generation；`copy_from()` 复制全部既有字段及这些纯结果字段。它是候选值复制，不引入新内存模型或重复 Store 记账。

### 5.1 共用初始化

抽象功能描述：首次提交和后台首次消费共同建立 RM 程序配置，已捕获参考不会因后台启动再次清空。

源码位置：`mem_ut/ver/ut/memblock/env/src/memblock_rm/memblock_rm.sv`，函数/对象：`observer_ensure_program_initialized`。功能简析：下面片段用于核对该对象的输入边界、状态变化和返回条件。

```systemverilog
function bit memblock_rm::observer_ensure_program_initialized();
    memblock_rm_readonly_api ro;
    memblock_rm_readonly_api::framework_context_view_t framework_view;
    ro=memblock_rm_readonly_api::get();
    if (!ro.framework_ready_for_rm() ||
        !ro.read_framework_context_for_rm(framework_view) || !framework_view.valid ||
        !framework_view.main_table_ready || framework_view.main_trans_num==0) return 0;
    if (ls_model.configured && observer_program_reset_epoch!=memblock_sync_pkg::get_l2tlb_current_reset_epoch() &&
        ls_model.current_uid==0 && commit_reference_by_uid.num()==0 && !observer_check_store_pending) begin
        ls_model.reset();observer_main_count=0;observer_check_store_checkpoint=null;
    end
    if (ls_model.configured) begin
        if (observer_main_count!=framework_view.main_trans_num ||
            observer_program_reset_epoch!=memblock_sync_pkg::get_l2tlb_current_reset_epoch()) begin
            `uvm_error("RM_PROGRAM_IDENTITY","已配置RM的主表或reset身份变化")
            return 0;
        end
        return 1;
    end
    if (!ls_model.configure(framework_view.main_trans_num)) return 0;
    observer_main_count=framework_view.main_trans_num;
    observer_program_reset_epoch=memblock_sync_pkg::get_l2tlb_current_reset_epoch();
    return 1;
endfunction
```
中文伪代码：

1. 本段承担一次性程序配置。
2. 公共主表未准备好时返回；允许原支持边界内尚无提交工作时切换 reset；已经配置则核对指令数和 reset，失败报告错误并返回；未配置时配置模型并记当前身份。
3. 子函数职责：read_framework_context_for_rm 提供主表准备事实；ls_model.configure 初始化 RM 自有模型；ls_model.reset 只在未开始消费且无捕获工作时使用。

后台未ready是正常等待；真实提交未ready是配置合同错误。不存在 RM 到主框架控制的反馈。

### 5.2 立即计算本次参考

抽象功能描述：批准提交的同步调用对这一条指令立刻计算候选，不等待先前 UID 的 actual，也不推进 cursor。

源码位置：`mem_ut/ver/ut/memblock/env/src/memblock_rm/memblock_rm.sv`，函数/对象：`observer_on_commit`。功能简析：下面片段用于核对该对象的输入边界、状态变化和返回条件。

```systemverilog
    saved_error=ls_model.last_error;saved_text=ls_model.last_error_text;
    saved_error_count=ls_model.error_count;
    hyperinst=memblock_op_behavior_util::is_guest_memory(reference.main_view.fu_type,
                                                        reference.main_view.fu_op_type);
    context_v='0;
    // 控制标记没有翻译责任，CSR/fence可能已经改变其公共环境。
    if (event_item.kind!=MEMBLOCK_COMMIT_CONTROL &&
        !ro.read_shared_mmu_context_for_rm(hyperinst,context_v)) begin
        reference.full_error=RM_LS_ERR_TLB_CONTEXT_NOT_READY;
        reference.full_error_text="提交时公共CSR缺失";
    end else begin
        reference.full_valid=observer_capture_reference_candidate(
            reference.main_view,reference.status_view,context_v,0,reference.full_item);
        if (!reference.full_valid) begin
            reference.full_error=ls_model.last_error;
            reference.full_error_text=ls_model.last_error_text;
        end
        // 首页结果单独计算；局部CSR/PTE在本次函数结束即丢弃。
        if (reference.full_item!=null && reference.full_item.split_prefix_bytes!=0) begin
            reference.prefix_valid=observer_capture_reference_candidate(
                reference.main_view,reference.status_view,context_v,1,reference.prefix_item);
            if (!reference.prefix_valid) begin
                reference.prefix_error=ls_model.last_error;
                reference.prefix_error_text=ls_model.last_error_text;
            end
        end
    end
    ls_model.last_error=saved_error;ls_model.last_error_text=saved_text;
    ls_model.error_count=saved_error_count;
    commit_reference_by_uid[event_item.uid]=reference;
```
中文伪代码：

1. 本段承担参考捕获与错误隔离。
2. 先保留模型错误 scratch；特殊访存用联合解码获得 hyperinst。非控制指令读取当前公共 CSR；失败固定本条错误，否则算 full。full 发现 split 前缀则同次调用另算 prefix；分别记录失败结论。最后恢复 scratch，把参考按 UID 保存。
3. 子函数职责：read_shared_mmu_context_for_rm 提供本次公共输入；observer_capture_reference_candidate 立即查页并算结论，之后局部 CSR/PTE 失去作用域。

函数前段还核对 ROB、reset、dynamic、三类 issue epoch、replay 和 rob_commit；CHECK_STORE 核对快照完整身份。重复同 UID 同身份事件不重复捕获，冲突报告错误。年轻参考的错误不污染老指令 ls_model.last_error。

### 5.3 跨页候选计算

抽象功能描述：在提交边界同时算可能访问的完整页和首页前缀，使晚到独立首页错误可选择前缀而不要求未执行后页。

源码位置：`mem_ut/ver/ut/memblock/env/src/memblock_rm/memblock_rm.sv`，函数/对象：`observer_capture_reference_candidate`。功能简析：下面片段用于核对该对象的输入边界、状态变化和返回条件。

```systemverilog
            if (byte_va[63:12] != first_vpn && item.kind == RM_LS_KIND_LOAD &&
                misaligned && item.split_prefix_bytes==0 && tlb_context.hd_misalign_ld_enable && all_bytes_pma_pbmt &&
                !translation_access_fault && !stage_one_fault && !stage_two_fault &&
                !pma_pmp_access_fault && !first_byte_is_pma_mmio) begin
                item.split_prefix_bytes=byte_index;
                item.split_high_vpn=byte_va[63:12];
                item.split_s2xlate=tlb_context.s2xlate;
                if (prefix_only) break;
            end
            if (prefix_only && item.split_prefix_bytes!=0 && byte_va[63:12]!=first_vpn) break;
            if (!cached_page || cached_vpn!=byte_va[63:12]) begin
                if (!ro.resolve_shared_tlb_entry_for_rm(byte_va[63:12],shared_context,entry,page_context)) begin
                    ls_model.set_error(RM_LS_ERR_TLB_ENTRY_NOT_READY,
                        $sformatf("uid=%0d 提交时byte=%0d公共翻译参考缺失",item.uid,byte_index));
                    return 0;
                end
                cached_vpn=byte_va[63:12];cached_page=1;
            end
```
中文伪代码：

1. 本段承担前缀边界和逐页公共查询。
2. 进入后页且满足可硬件处理的 misaligned Load 条件时，保存前缀长度及后页身份；prefix_only 模式立即停止后页访问。完整候选继续按 VPN 查询，miss 保存本条明确错误。相同 VPN 重用本次局部 entry，只有换页才查公共表。
3. 子函数职责：resolve_shared_tlb_entry_for_rm 只读当前 canonical；set_error 设置本条捕获失败结论。

权限、PBMT、PMA/PMP 与异常 VA/GPA 都在候选计算中完成；HSV 地址使用 src_0、数据仍取冻结 STD。原子被冻结 STD 的 expected 在本次捕获，实际被动 issue/pdest 检查留在选择阶段。

### 5.4 只从派生候选选择

抽象功能描述：后台依据独立实际证据挑选首页终止或完整候选，不再次读取公共 CSR/PTE。

源码位置：`mem_ut/ver/ut/memblock/env/src/memblock_rm/memblock_rm.sv`，函数/对象：`observer_select_commit_reference`。功能简析：下面片段用于核对该对象的输入边界、状态变化和返回条件。

```systemverilog
    if (reference.prefix_valid) begin
        item=new();item.copy_from(reference.prefix_item);
        prefix_terminated=observer_try_apply_first_split_data_error(
            item,item.split_prefix_bytes,deferred);
        if (deferred) return 0;
        if (prefix_terminated) return 1;
    end
    if (!reference.full_valid) begin
        ls_model.set_error(reference.full_error,reference.full_error_text);return 0;
    end
    item=new();item.copy_from(reference.full_item);
```
中文伪代码：

1. 本段承担候选选择。
2. 若 prefix 有效，复制纯值并查询独立首页 D 错误；事实未齐返回 deferred，证明终止则直接返回前缀。否则需要 full；full 捕获失败时报告当时保存的错误，成功则复制 full。
3. 子函数职责：copy_from 防止选择修改原候选；observer_try_apply_first_split_data_error 用匹配 WB 的采样上界和独立 D.fire 历史证明错误，不抄 WB 异常作为 expected。

首页缺 WB、实际上下文待归并或 D 历史未齐会延后；已到水位且证明不存在首页错误才能继续 full。后页参考缺失不能由晚实际 PA 反推补齐。

### 5.5 后页 NC/MMIO 的观测完成判断

抽象功能描述：后页翻译故障与实际 NC/MMIO 优先级判定只等待证据完整，不重新翻译、不使用写回异常位决定期望。

源码位置：`mem_ut/ver/ut/memblock/env/src/memblock_rm/memblock_rm.sv`，函数/对象：`observer_select_commit_reference`。功能简析：下面片段用于核对该对象的输入边界、状态变化和返回条件。

```systemverilog
    if (item.kind==RM_LS_KIND_LOAD && item.split_translation_fault) begin
        // 中文注释：先等独立WB和split生产水位；尚未归并不能解释成“没有NC/MMIO事实”。
        split_rob_key='{flag:item.rob.flag,value:MEMBLOCK_ROB_VALUE_W'(item.rob.value)};
        if (!ro.read_dut_load_instance_for_rm(item.uid,split_rob_key,item.dynamic_epoch,split_load_view) ||
            !split_load_view.valid || !split_load_view.rob_valid || !split_load_view.rob_flag_valid ||
            split_load_view.rob_flag!==split_rob_key.flag || split_load_view.rob_value!==split_rob_key.value ||
            split_load_view.sample_seq==0 || split_load_view.replay_inst || split_load_view.flush_pipe ||
            !ro.is_split_observation_complete_for_rm(split_load_view.sample_seq)) begin
            deferred=1;return 0;
        end
        split_view='0;provenance='0;
        if (ro.try_read_later_split_load_response_for_rm(item.uid,item.dynamic_epoch,
            '{flag:item.rob.flag,value:MEMBLOCK_ROB_VALUE_W'(item.rob.value)},item.split_high_vpn,split_view) &&
            split_view.valid && (split_view.nc||split_view.mmio)) begin
            bit proven;
            proven=!split_view.l2_request_observed;
            if (!proven && ro.try_read_completed_later_split_provenance_for_rm(
                item.uid,item.dynamic_epoch,
                '{flag:item.rob.flag,value:MEMBLOCK_ROB_VALUE_W'(item.rob.value)},
                item.split_high_vpn,item.split_s2xlate,provenance)) begin
                proven=provenance.valid && provenance.entry_generation==item.split_generation &&
                    provenance.response_token==split_view.response_token &&
                    provenance.response_sample_seq>split_view.l2_request_sample_seq;
            end
            if (!proven) begin deferred=1;return 0;end
            item.expected_exception='0;item.expected_exception[4]=1;
        end
    end
```
中文伪代码：

1. 本段承担后页实际证据优先级核实。
2. 先取得匹配 Load WB，要求身份合法且不是 replay/flush；未到 split producer 的 WB 水位时延后。水位已到后读取后页响应；若 NC/MMIO 且曾发 L2 request，必须验证 completed token/sample/generation，未齐继续等待。证明成立把派生异常置为地址未对齐，否则保持提交时已算翻译异常。
3. 子函数职责：read_dut_load_instance_for_rm 给独立 WB 身份/时刻；is_split_observation_complete_for_rm 只查实际处理水位；两个 later split API 只给实际响应和运输证据。

该分支明确限于 Load，Store 不等待不存在的 Load WB。原子被动 STD/pdest 未齐同样 deferred；沿原 1ns 单消费者及 256poll 预算等待，不新增调度层。

### 5.6 PMM 参考同次捕获

抽象功能描述：对 PMM 的架构 masked 地址用公共控制独立求参考，并把比较结论留在纯派生 item。

源码位置：`mem_ut/ver/ut/memblock/env/src/memblock_rm/memblock_rm.sv`，函数/对象：`observer_check_pmm_arch_reference`。功能简析：下面片段用于核对该对象的输入边界、状态变化和返回条件。

```systemverilog
    for(int unsigned i=0;i<checked_bytes;i++) begin
        masked_va=item.effective_fullva+64'(i);masked_vpn=masked_va[63:12];
        if(!reference_loaded || loaded_vpn!=masked_vpn) begin
            if(!ro.resolve_shared_tlb_entry_for_rm(masked_vpn,shared_context,
                                                    reference,context_v)) begin
                // 首参考缺失时保留原payload真正覆盖两地址时已有的证明；
                // 已消费前页后缺后页则本次完整证明必然不足。
                if(reference_loaded) item.pmm_reference_result=RM_PMM_REFERENCE_MISSING;
                return;
            end
```
中文伪代码：

1. 本段承担masked 地址公共参考。
2. 按有效 fullva 加字节偏移形成 masked VPN；本次页未载入或 VPN 改变时查公共表。首参考缺失保留原有范围证明边界，后页缺失明确记参考不足后退出；后续计算 masked PA/权限/异常并与实现地址派生比较。
3. 子函数职责：resolve_shared_tlb_entry_for_rm 在回调内完成独立查询，不读 issue PMM 页副本；PMA/PMP 沿原访问上下文合同。

prefix 只对实际首页候选覆盖范围计算 PMM，full 同次捕获完整范围；后台仅选择结果，不在环境切换后重新做 PMM。

### 5.7 原构造入口收敛

抽象功能描述：顺序消费者只能选择同步回调留下的参考；缺事件是合同错误，不能偷偷延后捕获。

源码位置：`mem_ut/ver/ut/memblock/env/src/memblock_rm/memblock_rm.sv`，函数/对象：`observer_build_commit_item_with_observation`。功能简析：下面片段用于核对该对象的输入边界、状态变化和返回条件。

```systemverilog
function bit memblock_rm::observer_build_commit_item_with_observation(
    memblock_rm_readonly_api::main_transaction_view_t main_view,
    memblock_rm_readonly_api::status_view_t status_view,
    output rm_ls_program_item_t item,
    output bit deferred
);
    deferred=0; item=null;
    if (!commit_reference_by_uid.exists(main_view.uid)) begin
        ls_model.set_error(RM_LS_ERR_TLB_CONTEXT_NOT_READY,
            $sformatf("uid=%0d 已提交但缺同步参考事件",main_view.uid));
        return 0;
    end
    return observer_select_commit_reference(commit_reference_by_uid[main_view.uid],item,deferred);
endfunction
```
中文伪代码：

1. 本段承担强制同步捕获合同。
2. 先清输出；按主表 UID 查参考 map。没有则设置“已提交但缺同步事件”错误并失败；有则交给候选选择函数。
3. 子函数职责：observer_select_commit_reference 仅选纯结果并等待 actual，不回查公共翻译输入。

observer_process_current_commit 保留顺序 cursor，处理完一条才删除其参考；CHECK_STORE 把快照句柄转存到待比较状态，比较结束清空。缺真实 WB 的原消费错误路径同样删除本条参考，避免泄漏。

### 5.8 消费后移交 marker 与清参考

抽象功能描述：原顺序消费者在指令比较结束后保存待检查 marker 身份并释放该 UID 的候选，只推进 RM 自有状态，不影响框架控制。

源码位置：`mem_ut/ver/ut/memblock/env/src/memblock_rm/memblock_rm.sv`，函数：`observer_process_current_commit`。功能简析：以下为比较完成后的引用归属分支，实际 Store 比较仍由下一次后台调用执行。

```systemverilog
    if (compare_result && main_view.check_store) begin
        observer_check_store_pending = 1'b1;
        observer_check_store_checkpoint=commit_reference_by_uid[uid_before].event_item.checkpoint;
        observer_check_store_dynamic_epoch=commit_reference_by_uid[uid_before].event_item.dynamic_epoch;
        observer_check_store_uid = uid_before;
        observer_check_store_rob = commit_rob;
        observer_check_store_wait_logged = 1'b0;
        `uvm_info("RM_LS_FINAL_STORE",
                  $sformatf("check_store marker accepted uid=%0d ROB=%0d/%0d; schedule Store-table comparison",
                            uid_before, commit_rob.flag, commit_rob.value),
                  UVM_LOW)
    end
    if (ls_model.current_uid!=uid_before) commit_reference_by_uid.delete(uid_before);
```
中文伪代码：

1. 本段负责把 CHECK_STORE 的固定实际快照从单条参考转入待比较状态，并回收已经消费的候选。
2. 指令比较成功且是 marker 时，置 RM 待比较标记，保存 checkpoint、dynamic、UID 和 ROB，清等待日志状态并记录诊断；游标确实推进后删除该 UID 的参考。普通指令不建立 marker 状态。
3. 后续 `observer_check_final_store` 只消费固定快照；完成后原 pending 分支清待比较标记和句柄。`commit_reference_by_uid.delete` 不触碰公共映射或真实 token。

后台 `observer_poll_process` 每次先服务实际 path facts，再处理当前提交，然后延后 1ns；候选 deferred 和原 actual 等待都沿既有有限预算，未新增第二消费 owner。

## 6. 提交接口、六个发布点与引用交付

功能特性：框架只发布“已经批准提交”的事实。旧 freeze 位置替换为同步通知，通知后关闭 UID 的 WAITING 翻译候选，真实 outstanding token 继续按其生命周期完成，不因 ROB 提交直接取消 token。

| 提交位置 | 新的顺序 | 保留职责 |
|---|---|---|
| 直接 normal commit | rob_commit -> 通知 -> 关闭 WAITING -> 原退休 | LSQ 映射/提交计数 |
| 直接 control commit | rob_commit/lsq_deq -> 通知 -> control retire | 控制 audit 与 barrier |
| 直接 fault commit | rob_commit -> 通知 -> 关闭 WAITING -> quiesce | fault head 与 redirect |
| frame normal 列表 | 每 UID rob_commit -> 通知 -> 关闭 WAITING -> retire | frame 既定顺序与 older commit |
| frame control | rob_commit/lsq_deq -> 通知 -> retire | control watermark |
| frame fault | 先记录 fault-address frame，rob_commit -> 通知 -> 关闭 WAITING -> quiesce | 地址归属和原恢复链 |

上述均位于 `lsq_commit_handler.sv`。事件含 UID/ROB/dynamic/reset、三个 issue epoch、replay、commit sample、kind 和可选实际 checkpoint；接口无 ready/ack，框架不读取 RM 结果决定提交。

### 6.1 通知及引用转交

抽象功能描述：common 在 status 身份回收前同步交付事实，并在返回后释放生产侧快照引用。

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq_help/common_data_transaction.sv`，函数/对象：`publish_commit_event`。功能简析：下面片段用于核对该对象的输入边界、状态变化和返回条件。

```systemverilog
        commit_observer.on_commit(event_item);
        if (event_item.checkpoint!=null) begin
            if (store_checkpoint_source==null) begin
                `uvm_fatal("STORE_CHECKPOINT","delivered checkpoint has no source")
                return;
            end
            store_checkpoint_source.release_delivered(status_v.control_owner);
            status_v.store_checkpoint=null;
            event_item.checkpoint=null;
        end
```
中文伪代码：

1. 本段承担快照所有权移交。
2. 同步调用观察者；若事件携带快照，则必须存在 source，否则 fatal。调用 source.release_delivered 关闭生产侧缓存，清 status 和局部事件句柄。RM 在回调内复制的事件句柄成为后续比较持有者。
3. 子函数职责：on_commit 即时计算派生参考；release_delivered 只核对 owner 并释放 source 引用，不查询 RM 进度。

reset_all_tables 只调用 source.reset_runtime 清运行缓存，不丢 env 连接；status.reset 清自身快照。没有新的回调确认握手。

### 6.2 单向值事件与抽象接口

抽象功能描述：抽象接口使 common 在不依赖 RM class 的条件下交付提交身份和可选实际快照；具体实现由 env 静态安装。

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq_help/memblock_commit_observer.sv`，对象：`memblock_commit_event_t/memblock_commit_observer`。功能简析：事件采用非 packed struct 承载 class 句柄，观察方法不返回 ready 或检查许可。

```systemverilog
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
```
中文伪代码：

1. 本组定义为提交边界提供按值身份字段和一个可选只读快照引用。
2. common 在 rob_commit 置位后填写 UID、ROB、执行代次、采样和提交类别；调用接收者的 void 方法，在同一仿真时间内完成观察，再执行原退休。
3. `on_commit` 的 RM 实现只转发同步捕获，soft 实现只接收人工事实；两者均不提供框架放行条件。快照类持有 data/valid/corrupt 的 packed 行值，`read_byte` 仅查询该固定边界。

`status_transaction` 新增一个 checkpoint 句柄，reset 置 null；source 运行缓存也在 common reset 中清空，但两个绑定连接保留。

## 7. CHECK_STORE 固定实际边界

功能特性：实际比较边界由原控制协议和实际事实完成决定；后台晚比较不会读到年轻 overlay。原 done-low 只证明 L2 flush 协议阶段完成，新 source 还要求双实际生产者处理同一 sample、排空和写 batch 为空。稳定 corrupt 是需要比较的实际证据，不能作为无限等待条件。

### 7.1 实际双生产水位

抽象功能描述：DCache 与 Uncache 在各自处理本 sample 实际握手及历史之后发布完成水位，为快照边界提供事实依据。

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq_help/mem_base_sequence.sv`，函数/对象：`dcache_mem__access_base_sequence::body`。功能简析：下面片段用于核对该对象的输入边界、状态变化和返回条件。

```systemverilog
        service_l2_flush(sampled_l2_flush_en);
        // 中文注释：本sample全部已采样握手及flush状态已归并，发布实际生产水位。
        // 同拍新写仍在batch中；checkpoint另查batch空，不能由水位提前提交它。
        dcache_history_reset_epoch = memblock_sync_pkg::get_l2tlb_current_reset_epoch();
        dcache_history_sample_watermark = edge_sample;
```
中文伪代码：

1. 本段承担DCache 实际生产完成发布。
2. 先处理本拍已采握手并推进 flush，随后记当前 reset 和 edge sample。写 batch 仍由原机制自然结算，不能因发布水位主动提交。
3. 子函数职责：service_l2_flush 沿既有 L2 flush 状态推进；get_l2tlb_current_reset_epoch 使旧 reset 水位不可用。

Uncache 对称地在 A/D 归并及服务之后、非 reset 条件下发布水位；两个 clear_runtime_state 和 clear_shared_memory_state 清相应水位/reset。

### 7.2 排空与固定快照

抽象功能描述：source 只读实际结构，在完整边界复制 overlay；单 owner 只捕获一次，未交付换 owner 报错。

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq_help/mem_base_sequence.sv`，函数/对象：`memblock_shared_store_checkpoint_source::try_capture`。功能简析：下面片段用于核对该对象的输入边界、状态变化和返回条件。

```systemverilog
        reset_epoch = memblock_sync_pkg::get_l2tlb_current_reset_epoch();
        if (!owner.valid || boundary_sample == 0 || reset_epoch == 0) return 0;
        if (mem_access_base_sequence::dcache_history_reset_epoch != reset_epoch ||
            mem_access_base_sequence::uncache_history_reset_epoch != reset_epoch ||
            mem_access_base_sequence::dcache_history_sample_watermark != boundary_sample ||
            mem_access_base_sequence::uncache_history_sample_watermark != boundary_sample) return 0;
        if (!mem_access_base_sequence::peek_dcache_aggregate_snapshot(aggregate) ||
            !aggregate.published || !aggregate.owner_valid || !aggregate.observer_ready ||
            aggregate.resident_line_count != 0 || aggregate.pending_writeback_count != 0 ||
            mem_access_base_sequence::dcache_incomplete_fragment_line_count != 0 ||
            aggregate.c_assembly_pending ||
            mem_access_base_sequence::dcache_write_batch.size() != 0 ||
            mem_access_base_sequence::uncache_write_batch.size() != 0) return 0;
```
中文伪代码：

1. 本段承担快照捕获门槛。
2. owner/sample/reset 无效时返回未齐；两个 producer 的 reset 必须当前且 sample 严格等于边界。DCache aggregate 必须发布且 observer 可读，resident/writeback/fragment/assembly 均排空，两个写 batch 为空后才允许复制。
3. 子函数职责：peek_dcache_aggregate_snapshot 提供实际缓存结构摘要，仅读取；本段不调用 shared batch commit，也不读取 RM 状态。



### 7.3 packed 值复制

抽象功能描述：把边界实际内存和 corrupt 固定为只读值，不把 live 关联数组句柄交给 RM。

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq_help/mem_base_sequence.sv`，函数/对象：`memblock_shared_store_checkpoint_source::try_capture`。功能简析：下面片段用于核对该对象的输入边界、状态变化和返回条件。

```systemverilog
        // 中文注释：packed值逐行复制；corrupt-only行也保留，不引用live数组。
        foreach (mem_access_base_sequence::write_overlay_mem[key])
            cached_checkpoint.data_by_line[key] = mem_access_base_sequence::write_overlay_mem[key];
        foreach (mem_access_base_sequence::write_overlay_byte_valid[key])
            cached_checkpoint.valid_by_line[key] = mem_access_base_sequence::write_overlay_byte_valid[key];
        foreach (mem_access_base_sequence::write_overlay_corrupt_byte_mask[key])
            cached_checkpoint.corrupt_by_line[key] = mem_access_base_sequence::write_overlay_corrupt_byte_mask[key];
        cached_checkpoint.complete = 1;
        checkpoint = cached_checkpoint;
        return 1;
    endfunction
```
中文伪代码：

1. 本段承担固定实际值。
2. 分别遍历 overlay data、valid mask 和 corrupt mask，把各行 packed 值复制到新 checkpoint；corrupt-only 行也复制。完成后置 complete，返回同一 owner 缓存句柄。
3. 子函数职责：release_delivered 在交付后核对 owner 并清缓存；has_pending 只供结束审计；reset_runtime 释放运行引用。

复制只在控制边界发生，允许低频遍历实际已有行；没有新增每拍全 UID 扫描。checkpoint.read_byte 检查 PA 域并按 valid/corrupt 返回，普通 Store 不 fallback 到 live/backing。

### 7.4 原控制协议与实际快照衔接

抽象功能描述：CHECK_STORE 在原 done-low 与生命周期预检查通过之后等待实际边界，再沿原 control commit 流程前进。

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq_help/memblock_control_barrier_service.sv`，函数/对象：`service_check_store_control`。功能简析：下面片段用于核对该对象的输入边界、状态变化和返回条件。

```systemverilog
                // 中文注释：done-low只证明原控制协议完成；实际producer完整sample和
                // batch自然提交后才固定边界。这里只等实际事实，不等RM比较或游标。
                if (data.store_checkpoint_source == null) begin
                    `uvm_fatal(get_type_name(), "CHECK_STORE requires an actual checkpoint source")
                    return;
                end
                if (!data.store_checkpoint_source.try_capture(status.control_owner,
                        memblock_sync_pkg::peek_current_dut_global_sample(), checkpoint)) return;
                status.store_checkpoint = checkpoint;
                status.control_state = MEMBLOCK_CONTROL_STATE_CONTROL_COMMIT_READY;
                status.last_event_cycle = memblock_sync_pkg::get_dispatch_service_cycle();
                data.record_control_lifecycle_event(audit_ticket);
```
中文伪代码：

1. 本段承担控制完成后的实际取样。
2. 缺 source 是静态配置错误并 fatal；source 尚未齐则保持当前控制状态返回。捕获成功保存 status 快照句柄，状态转 CONTROL_COMMIT_READY，记录当前服务时刻并提交原 audit。
3. 子函数职责：try_capture 只读取 producer 的排空和水位；record_control_lifecycle_event 仍维护原生命周期事实。

这里等的是实际内存边界，不能等 RM compare/cursor。原 CSR/fence 放行不新增 RM pending 条件。

### 7.5 最终 Store 比较身份与缺字节规则

抽象功能描述：RM 用本 marker 的固定实际快照比较此前累积 Store 结果，身份不符立即失败。

源码位置：`mem_ut/ver/ut/memblock/env/src/memblock_rm/memblock_rm.sv`，函数/对象：`observer_check_final_store`。功能简析：下面片段用于核对该对象的输入边界、状态变化和返回条件。

```systemverilog
    ready_view='0;
    if (observer_check_store_checkpoint==null || !observer_check_store_checkpoint.complete ||
        observer_check_store_checkpoint.uid!=check_store_uid ||
        observer_check_store_checkpoint.rob_key.flag!=check_store_rob.flag ||
        observer_check_store_checkpoint.rob_key.value!=check_store_rob.value ||
        observer_check_store_checkpoint.owner.uid!=check_store_uid ||
        observer_check_store_checkpoint.owner.dynamic_epoch!=observer_check_store_dynamic_epoch ||
        observer_check_store_checkpoint.dynamic_epoch!=observer_check_store_dynamic_epoch ||
        observer_check_store_checkpoint.reset_epoch!=observer_program_reset_epoch) begin
        complete=1;
        `uvm_error("RM_STORE_CHECKPOINT","CHECK_STORE缺少本标记的完整实际快照")
        return 0;
    end
```
中文伪代码：

1. 本段承担marker 快照身份核实。
2. 没有快照或不完整，UID、ROB、owner dynamic、checkpoint dynamic 或 reset 不匹配时，标记比较完成但失败并报错；全部匹配才开始逐 Store/SC obligation 比较。
3. 子函数职责：observer_read_checkpoint_byte 后续只从本快照读字节；compare_overlay_store_entry 沿原规则要求普通 Store 的 required byte 有效且不 corrupt。

SC no-write 保留原 absent/backing 判断以证明未写；普通 Store 缺实际字节不允许借 backing 掩盖。比较完成释放 RM 持有引用，框架控制不等待其返回。

结束审计分两侧：common 的 end_test_check 检查 source.has_pending 和每 UID status.store_checkpoint；RM 的 check_phase 检查顺序 cursor、待比较 marker/快照和 commit_reference map。它们只在结束阶段报告残余，不是 runtime drain gate。

## 8. 连接拓扑与 software-only 测试迁移

功能特性：真实入口使用真实观察者；人工构造事实的 soft 入口显式使用 fake sink。env connect 创建适配器、绑定 owner=rm 并安装实际 source；`seq_pkg.sv` 将新观察类型放在 dispatch 类型之后、status/common 之前，避免 package 依赖环。

### 8.1 env 静态绑定

抽象功能描述：连接期建立提交事实接收者和实际快照 source，早于真实业务 admission。

源码位置：`mem_ut/ver/ut/memblock/env/src/memblock_env.sv`，函数/对象：`connect_phase`。功能简析：下面片段用于核对该对象的输入边界、状态变化和返回条件。

```systemverilog
    // 中文注释：连接期建立类型化事实通道，早于任何真实dispatch admission。
    commit_observer = new();
    commit_observer.owner = this.rm;
    this.rm.observer_commit_binding = commit_observer;
    store_checkpoint_source = new();
    common_data_transaction::get().bind_commit_observer(commit_observer);
    common_data_transaction::get().bind_store_checkpoint_source(store_checkpoint_source);
```
中文伪代码：

1. 本段承担真实运行拓扑建立。
2. 创建适配器并指向已 build 的 RM；创建公共实际快照 source；把两个抽象句柄安装到 common。后续原 agent FIFO 接线继续执行。
3. 子函数职责：bind_commit_observer/bind_store_checkpoint_source 拒绝空句柄，保存连接；不建立 ready 或 RM 消费进度回路。

真实 dispatch service 开始时只检查这两个句柄非空，缺失 fatal；它不轮询 RM ready。

### 8.2 人工提交拓扑

抽象功能描述：纯软件测试接收人工提交事实，不要求不存在的真实 WB/总线；真实 DUT 入口继续绑定 RM。

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq/soft_test/soft_test_memblock_dispatch_smoke_sequence.sv`，函数/对象：`memblock_soft_commit_observer`。功能简析：下面片段用于核对该对象的输入边界、状态变化和返回条件。

```systemverilog
class memblock_soft_commit_observer extends memblock_commit_observer;
    int unsigned received;
    virtual function void on_commit(input memblock_commit_event_t event_item);
        received++;
    endfunction
endclass
```
中文伪代码：

1. 本段承担人工事实接收。
2. 每次 on_commit 仅增加计数，无参考计算和控制返回；基础 helper 创建它并绑定 common。dispatch_smoke、backend_cycle、dispatch_fault_smoke、pending_mmio 四个 body 明确调用 helper。
3. 子函数职责：bind_commit_observer 安装这次 soft 的接收者；继承自基础 smoke 的类复用 helper，include 顺序先定义后使用。

fake sink 只放在 soft 源文件和人工入口，不能替代真实 dispatch 的 RM 观察合同。

自测迁移及正确性检查：

| 自测对象 | 修改前 | 修改后及核对点 |
|---|---|---|
| `soft_test_rm_provenance_followup_sequence` 三个查询场景 | 通过 UID payload/issue history 解析 expected | 显式发布人工公共 CSR；验证 overwritten canonical generation/PF 优先；删除 live 后返回 miss，无历史 fallback，也无低层只读错误噪声 |
| `memblock_virtualization_rm_selftest_vseq::build_case` | 使用 UID 期望查询构造 item | 公共 CSR -> 候选纯计算 helper；无生产 fallback |
| PMM masked/range/crosspage/boundary 场景 | issue 保存 masked PTE | 当次公共 masked VPN 查询；覆盖进位和后页缺失边界 |
| `check_commit_reference_decoupling` | 无同步回调解耦专项 | 两 UID 连续提交，旧 cursor 不动且缺 WB 仍捕获年轻参考；改变公共 CSR 后消费年轻 item 保持原 PA/异常 |
| 同一专项的运行环境 | 仅 UID0 PMP setup、只保存 model 会遗漏身份 | 两 UID 分别 capture PMP；保存/恢复 model、observer_main_count、observer_program_reset_epoch 与主表 ready/count |
| `check_store_checkpoint_boundaries` | 无双 marker 固定边界专项 | 一 producer 水位落后必须未齐；两 marker 数据/corrupt 独立；普通 Store 缺 byte/corrupt 必须失败 |

以上专项源码只调用回调/helper 的部分不能替代六个真实 handler 和 DUT 端到端验证。对应 CSV 同步记录可独立说明用途的子场景，运行结果由主执行者填入。

### 8.3 提交候选的局部错误隔离

抽象功能描述：同步回调只为本条建立派生候选并保存本条失败原因，避免年轻提交改变较老比较的诊断状态。

源码位置：`mem_ut/ver/ut/memblock/env/src/memblock_rm/memblock_rm.sv`，函数/对象：`observer_on_commit`。功能简析：以下片段展示本次改变的输入、返回和状态副作用；调用者与子函数职责随紧邻中文伪代码说明。

```systemverilog
    saved_error=ls_model.last_error;saved_text=ls_model.last_error_text;
    saved_error_count=ls_model.error_count;
    hyperinst=memblock_op_behavior_util::is_guest_memory(reference.main_view.fu_type,
                                                        reference.main_view.fu_op_type);
    context_v='0;
    // 控制标记没有翻译责任，CSR/fence可能已经改变其公共环境。
    if (event_item.kind!=MEMBLOCK_COMMIT_CONTROL &&
        !ro.read_shared_mmu_context_for_rm(hyperinst,context_v)) begin
        reference.full_error=RM_LS_ERR_TLB_CONTEXT_NOT_READY;
        reference.full_error_text="提交时公共CSR缺失";
    end else begin
        reference.full_valid=observer_capture_reference_candidate(
            reference.main_view,reference.status_view,context_v,0,reference.full_item);
        if (!reference.full_valid) begin
            reference.full_error=ls_model.last_error;
            reference.full_error_text=ls_model.last_error_text;
        end
        // 首页结果单独计算；局部CSR/PTE在本次函数结束即丢弃。
        if (reference.full_item!=null && reference.full_item.split_prefix_bytes!=0) begin
            reference.prefix_valid=observer_capture_reference_candidate(
                reference.main_view,reference.status_view,context_v,1,reference.prefix_item);
            if (!reference.prefix_valid) begin
                reference.prefix_error=ls_model.last_error;
                reference.prefix_error_text=ls_model.last_error_text;
            end
        end
    end
    ls_model.last_error=saved_error;ls_model.last_error_text=saved_text;
    ls_model.error_count=saved_error_count;
    commit_reference_by_uid[event_item.uid]=reference;
```
中文伪代码：

1. 本段在当前提交时固定参考，不参与比较或顺序内存记账。
2. 保存共享临时错误槽；控制标记跳过翻译，其余访问缺公共控制则记录本条错误；否则计算 full，失败记原因。存在跨页前缀时再算 prefix 并分别记错，最后恢复原错误槽和计数，把本条结果存入 UID map。
3. 公共控制读取只取 monitor 基线；候选计算负责本次有限页面和权限推导。后台选择函数以后只读这份结果。



### 8.4 原子证据暂缺的消费等待

抽象功能描述：后台为原子比较补足独立 issue/STD/pdest 证据，保留提交时冻结的操作数与翻译参考。

源码位置：`mem_ut/ver/ut/memblock/env/src/memblock_rm/memblock_rm.sv`，函数/对象：`observer_select_commit_reference 原子分支`。功能简析：以下片段展示本次改变的输入、返回和状态副作用；调用者与子函数职责随紧邻中文伪代码说明。

```systemverilog
    if (item.kind==RM_LS_KIND_ATOMIC) begin
        bit [3:0] required_mask;
        required_mask=memblock_op_behavior_util::atomic_required_std_mask(reference.main_view.fu_op_type);
        item.atomic_first_issue_sample=observer_atomic_first_issue_sample.exists(item.uid)?observer_atomic_first_issue_sample[item.uid]:0;
        item.atomic_expected_pdest_valid=observer_atomic_sta_pdest_valid.exists(item.uid)?observer_atomic_sta_pdest_valid[item.uid]:'0;
        if (observer_atomic_sta_pdest_flat.exists(item.uid)) begin
            item.atomic_expected_pdest[0]=observer_atomic_sta_pdest_flat[item.uid][7:0];
            item.atomic_expected_pdest[1]=observer_atomic_sta_pdest_flat[item.uid][15:8];
        end
        if (!observer_atomic_std_checked_mask.exists(item.uid) ||
            (observer_atomic_std_checked_mask[item.uid]&required_mask)!=required_mask ||
            !item.atomic_expected_pdest_valid[0] || (item.size_bytes==16&&!item.atomic_expected_pdest_valid[1])) begin
            deferred=1;return 0;
        end
    end
```
中文伪代码：

1. 本段只处理已选择 full 候选的原子实际身份。
2. 从既有被动 map 复制首 issue sample、pdest 有效位及值；required STD 或必要 pdest 尚未齐则设置 deferred 返回，本轮不比较。
3. required_std_mask 解释指令需要哪些冻结 STD；外层顺序消费者按原 256 次预算重试，超过预算报错，不请求框架等待。



### 8.5 实际分段观察完成证明

抽象功能描述：后台用真实 WB 的采样上界判断分段事实是否已完整归并，缺事实时不猜后页 NC 不存在。

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq_help/memblock_rm_readonly_api.sv`，函数/对象：`is_split_observation_complete_for_rm`。功能简析：以下片段展示本次改变的输入、返回和状态副作用；调用者与子函数职责随紧邻中文伪代码说明。

```systemverilog
function bit memblock_rm_readonly_api::is_split_observation_complete_for_rm(
    input longint unsigned bound_load_sample);
    common_data_transaction data;
    return bound_load_sample>0 && try_get_common_data(data) &&
        data.split_observed_reset_epoch==memblock_sync_pkg::get_l2tlb_current_reset_epoch() &&
        data.split_observed_sample_seq>=bound_load_sample;
endfunction:is_split_observation_complete_for_rm
```
中文伪代码：

1. 本段只给 RM 提供实际生产进度。
2. 上界必须非零，公共 owner 已存在，split reset 必须当前，producer 水位必须达到该 WB sample；任一不符返回未完成。
3. try_get_common_data 只探测已有单例，不创建它；该 helper 不查询页表、UID 期望或框架控制许可。



### 8.6 候选值复制与期望副作用隔离

抽象功能描述：选择函数复制已有派生结果，再合并实际错误，防止一次重试改坏原候选。

源码位置：`mem_ut/ver/ut/memblock/env/src/memblock_rm/rm_ls_core.sv`，函数/对象：`rm_ls_program_item_t::copy_from 新增结果尾部`。功能简析：以下片段展示本次改变的输入、返回和状态副作用；调用者与子函数职责随紧邻中文伪代码说明。

```systemverilog
        split_prefix_bytes=source.split_prefix_bytes; split_translation_fault=source.split_translation_fault;
        split_high_vpn=source.split_high_vpn; split_s2xlate=source.split_s2xlate; split_generation=source.split_generation;
    endfunction
```
中文伪代码：

1. 本段随 copy_from 为新选择对象复制跨页派生元数据。
2. 保存前缀长度、后页故障、VPN、阶段与 generation 后结束复制；此前同函数逐值复制地址、权限、数据、原子和 CMO 字段。
3. 外层选择只改变新对象，已捕获 full/prefix 保持不变；没有复制 CSR/PTE class 句柄。



### 8.7 新事实类型与依赖顺序

抽象功能描述：前置类型为 common、status 和控制服务提供可声明的单向接口，实际 source 实现在 mem_access 完整类型之后。

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq_help/memblock_commit_observer.sv`，函数/对象：`memblock_commit_event_t`。功能简析：以下片段展示本次改变的输入、返回和状态副作用；调用者与子函数职责随紧邻中文伪代码说明。

```systemverilog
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
```
中文伪代码：

1. 本对象保存一次已批准提交的事实身份。
2. 发布者逐值填 UID、ROB、各代次、sample、kind 和可选快照句柄；观察者同步接收，不能写 ready/ack。因为包含 class 句柄，事件不声明 packed。
3. seq_pkg 在 dispatch 类型之后引入该定义；status/common 使用类型，env 绑定具体观察者，避免反向依赖 RM package。



### 8.8 快照生产侧结束审计

抽象功能描述：结束时报告未交付的实际快照，帮助发现标记未真实提交或引用未清理。

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq_help/common_data_transaction.sv`，函数/对象：`end_test_check 生产source审计`。功能简析：以下片段展示本次改变的输入、返回和状态副作用；调用者与子函数职责随紧邻中文伪代码说明。

```systemverilog
        // 中文注释：仅作结束审计，不参与运行期控制或RM放行。
        if (store_checkpoint_source!=null && store_checkpoint_source.has_pending())
            `uvm_error("STORE_CHECKPOINT", "program ended with an undelivered source checkpoint")
```
中文伪代码：

1. 本段在已有结束检查运行一次。
2. 已绑定 source 且仍持有缓存时报告未交付错误；随后原主表数量和逐 UID 审计继续，每个 status 的快照引用也要求为空。
3. has_pending 仅判断生产侧缓存是否非空，不等待 RM，也不阻止正常 admission/CSR/fence。



### 8.9 两 UID 提交参考与上下文变化专项

抽象功能描述：soft 专项直接验证年轻提交捕获独立于较老 actual 等待，以及后台消费不回读已改变公共环境。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/soft_test/memblock_virtualization_rm_selftest_vseq.sv`，函数/对象：`check_commit_reference_decoupling 核心断言`。功能简析：以下片段展示本次改变的输入、返回和状态副作用；调用者与子函数职责随紧邻中文伪代码说明。

```systemverilog
        expect_true(test_env.rm.ls_model.current_uid==0 &&
            test_env.rm.commit_reference_by_uid.exists(0) &&
            test_env.rm.commit_reference_by_uid.exists(1),"actual wait blocked younger reference capture");
        passed("commit_capture_while_older_actual_pending");
        csr.priv_dmode=1;csr.satp_mode=8;csr.satp_asid=19;
        publish_test_csr(csr);
        expect_true(test_env.rm.observer_build_commit_item_with_observation(
            test_env.rm.commit_reference_by_uid[1].main_view,
            test_env.rm.commit_reference_by_uid[1].status_view,item,deferred) && !deferred &&
            item.pa_by_byte[0]==64'h80001008 && item.expected_exception==0,
            "deferred comparison reread changed public CSR/PTE");
        passed("commit_reference_survives_context_change");
        test_env.rm.commit_reference_by_uid.delete();test_env.rm.ls_model=saved_model;
        test_env.rm.observer_main_count=saved_rm_count;
        test_env.rm.observer_program_reset_epoch=saved_rm_reset;
        data.main_table_by_uid=saved_main;data.status_by_uid=saved_status;
        data.main_trans_num=saved_count;data.main_table_ready=saved_ready;
    endfunction
```
中文伪代码：

1. 本段核对已在前面分别建立 PMA/PMP context 并调用 on_commit 的两条 Load。
2. 确认比较游标仍在 UID0 而两份参考均存在；发布新公共 CSR 后消费 UID1，要求仍得到原 bare PA 与零异常；最后删除测试参考并恢复 model、count、reset 和原主表。
3. expect_true 保留失败断言，publish_test_csr 走公共 raw 发布；本专项不替代真实 handler 和 DUT 仿真。



### 8.10 固定实际边界与普通 Store 检查强度

抽象功能描述：soft 专项确认旧快照不受年轻 overlay 改写影响，并确认普通成功 Store 缺 byte 或 corrupt 仍失败。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/soft_test/memblock_virtualization_rm_selftest_vseq.sv`，函数/对象：`check_store_checkpoint_boundaries 普通写断言`。功能简析：以下片段展示本次改变的输入、返回和状态副作用；调用者与子函数职责随紧邻中文伪代码说明。

```systemverilog
        expect_true(!model.compare_overlay_store_entry(store_entry,0,0,0,expected) &&
            model.last_error==RM_LS_ERR_OVERLAY_BYTE_MISSING,"missing byte fell back to backing");
        expect_true(!model.compare_overlay_store_entry(store_entry,1,1,128'h11,expected) &&
            model.last_error==RM_LS_ERR_OVERLAY_BYTE_CORRUPT,"stable corrupt passed comparison");
        passed("checkpoint_required_missing_corrupt_rejected");
```
中文伪代码：

1. 本段验证实际快照消费继续遵守原普通 Store 比较合同。
2. 缺 required byte 时必须给缺字节错误，corrupt 时必须给坏字节错误，两项通过后才记录子场景通过。
3. compare_overlay_store_entry 只核预期写效果与实际掩码/值；它不能用 backing 补普通写，SC no-write 仍走独立原路径。



### 8.11—8.19 补充自测的修改前后与调用关系

修改前，96场景专项已覆盖辅助计算和静态边界，但未直接经过真实提交回调验证full缺尾页/prefix选择、迟到实际事实及原消费者恢复。修改后新增11个CSV独立子场景，使用确定公共页、独立L2错误历史和人工被动观察，全部经过生产捕获/选择或原消费入口。正确性重点是：expected不从WB异常或实际VA反抄，公共miss不建表，暂缓不推进比较游标，证据齐后仍保持原权限/故障优先级。新增fixture不修改生产API，也不把软件注入等同真实DUT/control service仿真。

| 调用者 | 子函数 | 在补充流程中的职责 |
|---|---|---|
| `body` | `check_extra_commit_integration` | 在原专项末尾顺序执行新增11场景并恢复临时环境 |
| `check_extra_commit_integration` | `extra_publish_page` | 发布确定公共页或尾页PF，与WB实际异常来源分开 |
| 同上 | `extra_commit_event`、`observer_on_commit` | 组织执行身份，在同次调用读取公共输入并保存纯参考 |
| 同上 | `extra_publish_wb` | 在参考捕获之后注入迟到实际WB历史 |
| 同上 | `extra_publish_first_split_error` | 从独立L2 choice/token/beat通过原观察入口证明首页终止 |
| 同上 | `observer_select_commit_reference` | 对已捕获候选执行deferred或确定选择 |
| 同上 | `observer_process_current_commit` | 验证原顺序比较等待、恢复、递增和清理 |

### 8.11 补充提交事件的执行身份

抽象功能描述：补充专项将指定 UID 的当前执行身份组成提交值事件，供真实同步捕获入口核验；它不决定 ROB 是否允许提交，也不生成期望异常。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/soft_test/memblock_virtualization_rm_selftest_vseq.sv`，函数：`extra_commit_event`。功能简析：本段消费确定的软件输入或被动实际历史，验证同步计算与延后消费的边界。它属于软件专项，不驱动 DUT。

```systemverilog
    function memblock_commit_event_t extra_commit_event(input int uid);
        memblock_commit_event_t event_item;
        event_item.uid=uid;event_item.rob_key=data.status_by_uid[uid].get_rob_key();
        event_item.dynamic_epoch=data.status_by_uid[uid].dynamic_epoch;
        event_item.reset_epoch=memblock_sync_pkg::get_l2tlb_current_reset_epoch();
        event_item.load_issue_epoch=data.status_by_uid[uid].load_issue_epoch;
        event_item.sta_issue_epoch=data.status_by_uid[uid].sta_issue_epoch;
        event_item.std_issue_epoch=data.status_by_uid[uid].std_issue_epoch;
        event_item.replay_seq=data.status_by_uid[uid].replay_seq;
        event_item.commit_sample=50;event_item.kind=MEMBLOCK_COMMIT_FAULT;event_item.checkpoint=null;
        return event_item;
    endfunction
```
中文伪代码：

1. 本段承担补充提交事件的执行身份。
2. 建立局部事件；依次取 UID、ROB、动态与 reset 代次、Load/STA/STD issue 代次、replay 次数；固定提交采样50和fault事件类型，快照为空；返回该值供后续捕获。
3. 子函数职责：get_rob_key 把当前状态的标记和索引组成身份；get_l2tlb_current_reset_epoch 读取本轮 reset 代次，二者都不查询 RM 比较进度。

### 8.12 确定公共首页与尾页故障输入

抽象功能描述：专项为给定公共 CSR、VPN 和固定故障选择发布当前公共 S1 表项，使真实捕获可以从公共入口读取；它不从实际 WB 推导权限或故障。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/soft_test/memblock_virtualization_rm_selftest_vseq.sv`，函数：`extra_publish_page`。功能简析：本段消费确定的软件输入或被动实际历史，验证同步计算与延后消费的边界。它属于软件专项，不驱动 DUT。

```systemverilog
    function memblock_tlb_entry extra_publish_page(input mmu_csr_runtime_state csr,
        input bit [51:0] vpn,input bit fault);
        memblock_tlb_entry page;
        memblock_tlb_lookup_key_t key;
        key=csr.make_lookup_key(vpn,0);
        if(data.has_tlb_entry(key)) data.delete_live_tlb_entry_by_anchor_key(key,"extra selftest replace");
        page=new("extra_public_page");page.lookup_key=key;page.s2xlate=0;
        page.s1_stage_active=1;page.s1_translation_mode_at_build=8;
        page.s1_tag=vpn[37:3];page.s1_addr_low=vpn[2:0];
        page.s1_valididx[vpn[2:0]]=1;page.s1_pteidx[vpn[2:0]]=1;
        page.s1_entry_ppn_raw=41'h10000;page.s1_ppn_low[vpn[2:0]]=1;
        page.s1_pte_v=1;page.s1_pte_r=1;page.s1_pte_w=1;page.s1_pte_x=1;
        page.s1_pte_a=1;page.s1_pte_d=1;
        page.fault_effective_s1_pf=fault;
        page.entry_generation=data.allocate_tlb_entry_generation();
        page.payload_phase=memblock_tlb_entry::MEMBLOCK_TLB_PAYLOAD_FINALIZED;
        data.publish_live_tlb_entry(key,page,csr);return page;
    endfunction
```
中文伪代码：

1. 本段承担确定公共首页与尾页故障输入。
2. 按 CSR 和 VPN 生成键；旧键存在时删除，创建新的 finalized S1 映射。填写扇区tag/索引、PPN高低片段和V/R/W/X/A/D；基础故障位只来自参数fault。分配新generation后发布并返回页对象。测试VPN7ab1的首页映射到HPA页80001，尾页可故意缺失或设PF。
3. 子函数职责：make_lookup_key 只生成公共键；删除/发布函数更新本专项公共映射；allocate_tlb_entry_generation 分配运输匹配所需代次。RM查询仍只读，不在miss时建表。

### 8.13 延后写回实际证据注入

抽象功能描述：专项在同步参考已经形成后，将指定 UID 的实际 WB 记录放入原观察历史；它只模拟被动采集值，不改变已捕获的期望结果。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/soft_test/memblock_virtualization_rm_selftest_vseq.sv`，函数：`extra_publish_wb`。功能简析：本段消费确定的软件输入或被动实际历史，验证同步计算与延后消费的边界。它属于软件专项，不驱动 DUT。

```systemverilog
    function void extra_publish_wb(input memblock_rm_dut_writeback_observer observer,
        input int uid,input bit [23:0] exception_v);
        memblock_rm_dut_writeback_record_t wb;
        wb='0;wb.valid=1;wb.source_kind=1;wb.rob_valid=1;wb.rob_flag_valid=1;
        wb.rob_flag=data.status_by_uid[uid].robIdx_flag;wb.rob_value=data.status_by_uid[uid].robIdx_value;
        wb.owner_valid=1;wb.owner_uid=uid;wb.owner_dynamic_epoch=data.status_by_uid[uid].dynamic_epoch;
        wb.owner_issue_epoch=data.status_by_uid[uid].load_issue_epoch;
        wb.replay_inst_valid=1;wb.flush_pipe_valid=1;wb.exception_valid=1;
        wb.exception_vec=exception_v;wb.data_valid=exception_v==0;wb.sample_seq=40;wb.sample_cycle=40;
        observer.load_history_by_rob[{wb.rob_flag,wb.rob_value}].push_back(wb);
    endfunction
```
中文伪代码：

1. 本段承担延后写回实际证据注入。
2. 将WB记录清零，再设置有效、load来源、ROB及owner身份；记录replay/flush字段可用、固定实际异常向量与sample40。仅零异常时标记数据有效，最后按ROB放入历史队列。缺WB的第一次选择不会执行这里，因此能检查暂缓分支。
3. 子函数职责：本函数直接写入原WB观察者公开的软件fixture历史；后续read_load_instance仍按owner、issue与ROB过滤，实际exception不作为expected页表输入。

### 8.14 独立首页总线错误来源

抽象功能描述：专项由独立的 L2 错误选择和已完成响应历史，建立首页数据错误来源；它不将 WB exception 回填给参考。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/soft_test/memblock_virtualization_rm_selftest_vseq.sv`，函数：`extra_publish_first_split_error（choice/token）`。功能简析：本段消费确定的软件输入或被动实际历史，验证同步计算与延后消费的边界。它属于软件专项，不驱动 DUT。

```systemverilog
        line_pa=48'h80001fc0;
        mem_access_base_sequence::reset_l2_line_history();
        expect_true(mem_access_base_sequence::lookup_l2_line_choice(line_pa,12,10'h2a,2,
            MEMBLOCK_REQ_CPU_LOAD,1,denied_v ? mem_access_base_sequence::L2_D_ERROR_DENIED :
            mem_access_base_sequence::L2_D_ERROR_NONE,need,choice) && !need,"extra independent L2 choice");
        token=mem_access_base_sequence::begin_l2_response_history(line_pa,12,10'h2a,0,2,6,
            MEMBLOCK_REQ_CPU_LOAD,1,denied_v,denied_v,0);
        expect_true(token!=0,"extra independent L2 token");
        mem_access_base_sequence::publish_l2_response_beat_history(token,0,15);
        mem_access_base_sequence::publish_l2_response_beat_history(token,1,15);
        mem_access_base_sequence::complete_l2_response_history(token);
        transport='0;transport.valid=1;transport.token=token;transport.line_addr=line_pa;
        transport.generation=mem_access_base_sequence::l2_response_history_by_token[token].source_generation;
```
中文伪代码：

1. 本段承担独立首页总线错误来源。
2. 固定首页末尾所在cache line；清空专项L2历史；建立sample12、source2a的独立denied或正常选择，断言无需再随机。建立响应token并断言非零；发布两个sample15的beat并完成响应。把token、line及其generation组成实际运输标识。
3. 子函数职责：lookup_l2_line_choice 固定该line的错误选择；begin/publish/complete_l2_response_history 记录真实响应生命周期，resolve_delivered随后依据这些已交付beat查询错误，而不读取RM期望异常。

### 8.15 首页S2/S3实际观察归并

抽象功能描述：专项用原数据错误观察入口把独立运输错误归并到首页指令身份，并推进实际水位；它不直接写入最终首页错误事实。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/soft_test/memblock_virtualization_rm_selftest_vseq.sv`，函数：`extra_publish_first_split_error（observe_batch）`。功能简析：本段消费确定的软件输入或被动实际历史，验证同步计算与延后消费的边界。它属于软件专项，不驱动 DUT。

```systemverilog
        batch_v=rm_dcache_error_observer_soft_test::batch(19);test_env.rm.dcache_errors.observe_batch(batch_v);
        // 前拍来源仅供下一拍S2消费：重建夹具时清除旧运输，并显式固定采样与uop身份。
        test_env.rm.dcache_errors.forward_pending[0]='0;
        test_env.rm.dcache_errors.forward_pending[0].valid=1;
        test_env.rm.dcache_errors.forward_pending[0].sample=19;
        test_env.rm.dcache_errors.forward_pending[0].uop=0;
        test_env.rm.dcache_errors.forward_pending[0].owner='{valid:1,uid:0,epoch:77,rob:{key.flag,key.value},lq:8'h00};
        test_env.rm.dcache_errors.forward_pending[0].direct=
            test_env.rm.dcache_errors.resolve_delivered(transport,64'h80001ffc,19,0);
        batch_v=rm_dcache_error_observer_soft_test::batch(20);probe='0;
        probe.valid=1;probe.owner_valid=1;probe.op=0;probe.kind=cmo_path_agent_dec::CMO_PATH_LOAD_S2;probe.rob={key.flag,key.value};probe.lq=0;
        probe.qual=16'h003d;probe.raw=denied_v ? 2'b11 : 0;batch_v.events.push_back(probe);
        test_env.rm.dcache_errors.observe_batch(batch_v);
        // S2到S3必须连续采样；归档后再推进到WB水位40不会丢失首页事实。
        batch_v=rm_dcache_error_observer_soft_test::batch(21);probe='0;
        probe.valid=1;probe.owner_valid=1;probe.op=0;probe.kind=cmo_path_agent_dec::CMO_PATH_LOAD_S3;probe.rob={key.flag,key.value};probe.lq=0;
        probe.qual=16'h03c7;probe.addr=64'h80001ffc;probe.mask=16'hf000;
        batch_v.events.push_back(probe);test_env.rm.dcache_errors.observe_batch(batch_v);
        batch_v=rm_dcache_error_observer_soft_test::batch(40);test_env.rm.dcache_errors.observe_batch(batch_v);
    endfunction
```
中文伪代码：

1. 本段承担首页S2/S3实际观察归并。
2. 先以sample19空批次初始化观察者；整项清零forward后，安装UID0、动态代次77、sample19、uop0的来源，并从sample19截止前的已交付L2历史得到direct事实。随后依次送入owner_valid有效且op0的sample20 S2、sample21 S3地址和掩码；只读响应时刻同为21。再送sample40空批次推进水位；该缺口仅清临时运输，保留21已归档的首页事实。类型及S2/S3枚举使用显式package限定，适配tc_pkg的可见性。
3. 子函数职责：batch 构造同采样实际事件集合；resolve_delivered 验证token/line/generation和已交付时刻；observe_batch 走原S2/S3归并与水位推进，不覆写first_split_fact_by_owner或expected。

### 8.16 补充集成环境与PMP边界

抽象功能描述：专项保存原环境，建立两个可提交的确定访存身份以及明确允许的 PMP 区域，为后续真实捕获与消费准备输入；它不关闭权限模型。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/soft_test/memblock_virtualization_rm_selftest_vseq.sv`，函数：`check_extra_commit_integration（fixture）`。功能简析：本段消费确定的软件输入或被动实际历史，验证同步计算与延后消费的边界。它属于软件专项，不驱动 DUT。

```systemverilog
        saved_main=data.main_table_by_uid;saved_status=data.status_by_uid;saved_count=data.main_trans_num;
        data.main_trans_num=3;data.main_table_by_uid=new[3];data.status_by_uid=new[3];
        csr=new("shared_split_csr");csr.satp_mode=8;csr.priv_dmode=1;
        load_key='{flag:0,value:41};store_key='{flag:0,value:42};
        load_map=rob_order_util::rob_to_map_key(load_key);store_map=rob_order_util::rob_to_map_key(store_key);
        data.uid_by_active_rob[load_map]=0;data.uid_by_active_rob[store_map]=1;
        for(int i=0;i<3;i++) begin
            data.main_table_by_uid[i]=new($sformatf("shared_split_main_%0d",i));
            data.status_by_uid[i]=new($sformatf("shared_split_status_%0d",i));data.status_by_uid[i].reset(i);
            data.status_by_uid[i].active=1;data.status_by_uid[i].dynamic_epoch=7;
            data.status_by_uid[i].robIdx_value=MEMBLOCK_ROB_VALUE_W'(41+i);
            data.main_table_by_uid[i].robIdx_flag=0;
            data.main_table_by_uid[i].robIdx_value=MEMBLOCK_ROB_VALUE_W'(41+i);
            data.main_table_by_uid[i].fuType=i==1?MEMBLOCK_FUTYPE_STU:MEMBLOCK_FUTYPE_LDU;
            data.main_table_by_uid[i].fuOpType=i==1?MEMBLOCK_LSUOP_HSVH:MEMBLOCK_LSUOP_HLVH;
            data.main_table_by_uid[i].vaddr=64'h80001fff;
            first=new($sformatf("shared_split_first_%0d",i));first.init_context(i,52'h80001,0,0,csr,10);
            data.uid_tlb_record_by_uid[i]=first;
        end
        // 先建立已完成旧记录；它不在两个active cursor内，不能被新PTW反查选中。
        historical=new("shared_split_history");historical.uid=2;historical.dynamic_epoch=7;
        historical.split_vpn=52'h80002;historical.s2xlate=0;
        historical.state=memblock_later_split_tlb_record::MEMBLOCK_LATER_SPLIT_COMPLETED;
        data.later_split_tlb_record_by_uid[2]=historical;
        request_key=csr.make_lookup_key(52'h80002,0);
        for(int cancel_case=0;cancel_case<2;cancel_case++) begin
            data.later_split_tlb_record_by_uid.delete(0);data.later_split_tlb_record_by_uid.delete(1);
            data.active_load_later_split_valid=0;data.active_store_later_split_valid=0;
            data.observe_later_split_tlb_sample(1,load_key,64'h80002000,1,1,0,load_key,64'h80002000,1,38'h80002,0,20);
            data.observe_later_split_store_tlb_sample(1,store_key,64'h80002000,1,1,store_key,64'h80002000,1,38'h80002,0,20);
            owner=data.bind_later_split_l2_request_token(request_key,100+cancel_case,21);
            expect_true(owner!=null && data.later_split_owners_by_token[100+cancel_case].size()==2 &&
                data.later_split_tlb_record_by_uid[0].response_token==100+cancel_case &&
                data.later_split_tlb_record_by_uid[1].response_token==100+cancel_case &&
                historical.state==memblock_later_split_tlb_record::MEMBLOCK_LATER_SPLIT_COMPLETED,"Load/Store shared token binding or history isolation failed");
            if(cancel_case) begin
                data.cancel_later_split_l2_token(101,"shared token selftest");
                expect_true(data.later_split_tlb_record_by_uid[0].state==memblock_later_split_tlb_record::MEMBLOCK_LATER_SPLIT_CANCELED &&
                    data.later_split_tlb_record_by_uid[1].state==memblock_later_split_tlb_record::MEMBLOCK_LATER_SPLIT_CANCELED &&
                    !data.later_split_owners_by_token.exists(101),"shared token cancel did not release both owners");passed("split_shared_token_cancel");
            end else begin
                response_v=new("shared_split_response");response_v.lookup_key=request_key;
                response_v.entry_generation=123;response_v.s1_stage_active=1;response_v.s1_translation_mode_at_build=8;
                response_v.s1_addr_low=2;response_v.s1_pteidx[2]=1;response_v.s1_valididx[2]=1;
                data.complete_later_split_l2_response(owner,100,request_key,request_key,123,response_v,30);
                expect_true(data.later_split_tlb_record_by_uid[0].state==memblock_later_split_tlb_record::MEMBLOCK_LATER_SPLIT_COMPLETED &&
                    data.later_split_tlb_record_by_uid[1].state==memblock_later_split_tlb_record::MEMBLOCK_LATER_SPLIT_COMPLETED &&
                    data.later_split_tlb_record_by_uid[0].response_sample_seq==30 &&
                    data.later_split_tlb_record_by_uid[1].response_sample_seq==30,"single completion did not fan out to both owners");passed("split_shared_token_complete");
            end
        end
        for(int i=0;i<3;i++)begin data.uid_tlb_record_by_uid.delete(i);data.later_split_tlb_record_by_uid.delete(i);end
        data.uid_by_active_rob.delete(load_map);data.uid_by_active_rob.delete(store_map);
        data.active_load_later_split_valid=0;data.active_store_later_split_valid=0;
        data.main_table_by_uid=saved_main;data.status_by_uid=saved_status;data.main_trans_num=saved_count;
    endfunction

    // 抽象职责：构造被动WB历史值，验证ROB复用不能跨UID/代次/issue/采样界限取得旧值。
    function void check_wb_identity();
        memblock_rm_dut_writeback_observer observer;
        memblock_rm_dut_writeback_record_t record_v,result_v;
        memblock_rob_key_t key;
        key='{flag:0,value:23};observer=new("rm_selftest_wb");record_v='0;
        record_v.valid=1;record_v.owner_valid=1;record_v.owner_uid=0;record_v.owner_dynamic_epoch=7;
        record_v.owner_issue_epoch=3;record_v.replay_inst_valid=1;record_v.flush_pipe_valid=1;
        record_v.sample_seq=100;record_v.sample_flush_epoch=2;
        observer.load_history_by_rob[{key.flag,key.value}].push_back(record_v);
        expect_true(observer.read_load_instance(0,key,7,3,1,2,100,result_v),"matching WB rejected");
        expect_true(!observer.read_load_instance(1,key,7,3,1,2,100,result_v) &&
            !observer.read_load_instance(0,key,8,3,1,2,100,result_v) &&
            !observer.read_load_instance(0,key,7,4,1,2,100,result_v) &&
            !observer.read_load_instance(0,key,7,3,1,3,100,result_v) &&
            !observer.read_load_instance(0,key,7,3,1,2,101,result_v),"old WB identity accepted");passed("wb_instance_filter");
    endfunction

    // 抽象职责：让正式地址责任服务先等待再消费S+2，负例只捕获预期报告，不重新提交数据。
    function void check_address_obligation();
        memblock_backend_cycle_frame_t frame;
        rm_ls_program_item_t item;
        memblock_virtualization_rm_expected_report catcher;
        int unsigned before_commits;
        frame=new();frame.uid=0;frame.rob_key=data.status_by_uid[0].get_rob_key();frame.dynamic_epoch=7;
        frame.issue_epoch=3;frame.replay_seq=2;frame.transport.reset_epoch=4;frame.transport.frame_id=9;
        frame.input_sample=100;frame.target_sample=102;frame.address_required=1;frame.address_status=memblock_backend_cycle_frame_t::WAITING;
        data.backend_fault_address_by_uid[0]=frame;
        item=new(0);item.dynamic_epoch=7;item.rob.flag=frame.rob_key.flag;item.rob.value=frame.rob_key.value;
        item.address_inputs_valid=1;item.reset_epoch=4;item.issue_epoch=3;item.replay_seq=2;
        item.expected_exception[21]=1;item.expected_address_valid=1;item.expected_vaddr=0;
        item.expected_gpaddr_valid=1;item.expected_gpaddr=0;item.expected_vs_nonleaf=1;
        before_commits=test_env.rm.ls_model.consumed_commit_count;
        test_env.rm.observer_pending_address.push_back(item);test_env.rm.observer_service_exception_addresses();
        expect_true(test_env.rm.observer_pending_address.size()==1,"pending address consumed early");
        frame.address_captured=1;frame.address_status=memblock_backend_cycle_frame_t::CAPTURED;
        frame.address.sample_seq=102;frame.address.vaddr=0;frame.address.gpaddr=0;frame.address.is_for_vs_non_leaf=1;
        test_env.rm.observer_service_exception_addresses();
        expect_true(test_env.rm.observer_pending_address.size()==0 && test_env.rm.ls_model.consumed_commit_count==before_commits,"S+2 zero address lost or committed twice");passed("address_late_s_plus_2_zero");
        frame.address.sample_seq=101;test_env.rm.observer_pending_address.push_back(item);
        catcher=new("RM_EXCEPTION_ADDRESS_MISMATCH");uvm_report_cb::add(null,catcher);
        test_env.rm.observer_service_exception_addresses();uvm_report_cb::delete(null,catcher);
        expect_true(catcher.caught==1 && test_env.rm.observer_pending_address.size()==0,"wrong address sample accepted");passed("address_sample_reject");
        frame.address.sample_seq=102;frame.address.gpaddr=1;test_env.rm.observer_pending_address.push_back(item);
        catcher=new("RM_EXCEPTION_ADDRESS_MISMATCH");uvm_report_cb::add(null,catcher);
        test_env.rm.observer_service_exception_addresses();uvm_report_cb::delete(null,catcher);
        expect_true(catcher.caught==1,"wrong GPA accepted");passed("address_gpa_reject");
        data.backend_fault_address_by_uid.delete(0);
    endfunction

    // 抽象职责：真实同步提交捕获不依赖比较游标，公共环境变化后仍消费原派生结果。
    function void check_commit_reference_decoupling();
        main_control_transaction saved_main[];
        status_transaction saved_status[];
        int unsigned saved_count;
        bit saved_ready;
        int unsigned saved_rm_count;
        longint unsigned saved_rm_reset;
        memblock_pma_pmp_model pmp;
        rm_ls_model_t saved_model;
        memblock_commit_event_t event_item;
        rm_ls_program_item_t item;
        mmu_csr_runtime_state csr;
        bit deferred;
        saved_main=data.main_table_by_uid;saved_status=data.status_by_uid;
        saved_count=data.main_trans_num;saved_ready=data.main_table_ready;
        saved_rm_count=test_env.rm.observer_main_count;
        saved_rm_reset=test_env.rm.observer_program_reset_epoch;
        pmp=memblock_pma_pmp_model::get();
        saved_model=test_env.rm.ls_model;test_env.rm.ls_model=new();
        test_env.rm.commit_reference_by_uid.delete();
        data.main_trans_num=2;data.main_table_ready=1;
        data.main_table_by_uid=new[2];data.status_by_uid=new[2];
        csr=new("decoupled_bare_csr");csr.priv_dmode=3;
        publish_test_csr(csr);
        for(int uid=0;uid<2;uid++) begin
            data.main_table_by_uid[uid]=new("decoupled_main");
            data.main_table_by_uid[uid].uid=uid;
            data.main_table_by_uid[uid].fuType=MEMBLOCK_FUTYPE_LDU;
            data.main_table_by_uid[uid].fuOpType=MEMBLOCK_LSUOP_LD;
            data.main_table_by_uid[uid].op_class=MEMBLOCK_OP_CLASS_INT_LOAD;
            data.main_table_by_uid[uid].src_0=64'h80001000+64'(uid*8);
            data.main_table_by_uid[uid].vaddr=data.main_table_by_uid[uid].src_0;
            data.main_table_by_uid[uid].robIdx_value=MEMBLOCK_ROB_VALUE_W'(uid+1);
            data.status_by_uid[uid]=new("decoupled_status");
            data.status_by_uid[uid].reset(uid);
            data.status_by_uid[uid].robIdx_value=MEMBLOCK_ROB_VALUE_W'(uid+1);
            data.status_by_uid[uid].dynamic_epoch=7;
            data.status_by_uid[uid].rob_commit=1;
            event_item.uid=uid;event_item.rob_key=data.status_by_uid[uid].get_rob_key();
            event_item.dynamic_epoch=7;
            event_item.reset_epoch=memblock_sync_pkg::get_l2tlb_current_reset_epoch();
            event_item.load_issue_epoch=data.status_by_uid[uid].load_issue_epoch;
            event_item.sta_issue_epoch=0;event_item.std_issue_epoch=0;event_item.replay_seq=0;
            event_item.commit_sample=100+uid;event_item.kind=MEMBLOCK_COMMIT_NORMAL;event_item.checkpoint=null;
            // 比较仍在最老UID且没有WB，年轻提交必须立即捕获。
            expect_true(pmp.capture_uid_context(uid,7,3,0,0,0,0,0,100+uid),"decoupled UID PMP context missing");
            test_env.rm.observer_on_commit(event_item);
        end
        expect_true(test_env.rm.ls_model.current_uid==0 &&
            test_env.rm.commit_reference_by_uid.exists(0) &&
            test_env.rm.commit_reference_by_uid.exists(1),"actual wait blocked younger reference capture");
        passed("commit_capture_while_older_actual_pending");
        csr.priv_dmode=1;csr.satp_mode=8;csr.satp_asid=19;
        publish_test_csr(csr);
        expect_true(test_env.rm.observer_build_commit_item_with_observation(
            test_env.rm.commit_reference_by_uid[1].main_view,
            test_env.rm.commit_reference_by_uid[1].status_view,item,deferred) && !deferred &&
            item.pa_by_byte[0]==64'h80001008 && item.expected_exception==0,
            "deferred comparison reread changed public CSR/PTE");
        passed("commit_reference_survives_context_change");
        test_env.rm.commit_reference_by_uid.delete();test_env.rm.ls_model=saved_model;
        test_env.rm.observer_main_count=saved_rm_count;
        test_env.rm.observer_program_reset_epoch=saved_rm_reset;
        data.main_table_by_uid=saved_main;data.status_by_uid=saved_status;
        data.main_trans_num=saved_count;data.main_table_ready=saved_ready;
    endfunction

    // 抽象职责：真实source只在两个生产者处理同拍后捕获，两个标记分别持有不可变实际值。
    function void check_store_checkpoint_boundaries();
        memblock_shared_store_checkpoint_source source;
        memblock_store_checkpoint first,second;
        memblock_control_owner_t owner;
        mem_access_base_sequence::dcache_aggregate_snapshot_t saved_aggregate;
        longint unsigned saved_dc_sample,saved_uc_sample,saved_dc_reset,saved_uc_reset,reset_v;
        mem_access_base_sequence::mem_line_addr_t line_key;
        byte unsigned value_v;
        bit valid_v,corrupt_v;
        rm_ls_model_t model;
        rm_ls_program_item_t store_item;
        rm_ls_store_cache_entry_t store_entry;
        bit [127:0] expected;
        source=new();line_key=38'h3fffffff00;
        expect_true(!mem_access_base_sequence::write_overlay_mem.exists(line_key),"checkpoint test line collision");
        saved_aggregate=mem_access_base_sequence::dcache_aggregate_snapshot;
        saved_dc_sample=mem_access_base_sequence::dcache_history_sample_watermark;
        saved_uc_sample=mem_access_base_sequence::uncache_history_sample_watermark;
        saved_dc_reset=mem_access_base_sequence::dcache_history_reset_epoch;
        saved_uc_reset=mem_access_base_sequence::uncache_history_reset_epoch;
        reset_v=memblock_sync_pkg::get_l2tlb_current_reset_epoch();
        expect_true(reset_v!=0,"checkpoint test requires initialized runtime reset identity");
        owner='{default:'0};owner.valid=1;owner.uid=0;owner.dynamic_epoch=data.status_by_uid[0].dynamic_epoch;
        mem_access_base_sequence::dcache_aggregate_snapshot='0;
        mem_access_base_sequence::dcache_aggregate_snapshot.published=1;
        mem_access_base_sequence::dcache_aggregate_snapshot.owner_valid=1;
        mem_access_base_sequence::dcache_aggregate_snapshot.observer_ready=1;
        mem_access_base_sequence::dcache_history_reset_epoch=reset_v;
        mem_access_base_sequence::uncache_history_reset_epoch=reset_v;
        mem_access_base_sequence::dcache_history_sample_watermark=100;
        mem_access_base_sequence::uncache_history_sample_watermark=99;
        expect_true(!source.try_capture(owner,100,first),"incomplete dual-producer boundary accepted");
        passed("checkpoint_waits_both_producers");
        mem_access_base_sequence::write_overlay_mem[line_key]='0;
        mem_access_base_sequence::write_overlay_mem[line_key][7:0]=8'h11;
        mem_access_base_sequence::write_overlay_byte_valid[line_key]=1;
        mem_access_base_sequence::uncache_history_sample_watermark=100;
        expect_true(source.try_capture(owner,100,first) && source.has_pending(),"complete actual boundary missing");
        source.release_delivered(owner);
        mem_access_base_sequence::write_overlay_mem[line_key][7:0]=8'h22;
        mem_access_base_sequence::write_overlay_corrupt_byte_mask[line_key]=1;
        mem_access_base_sequence::dcache_aggregate_snapshot.observed_corrupt_line_count=1;
        mem_access_base_sequence::dcache_history_sample_watermark=101;
        mem_access_base_sequence::uncache_history_sample_watermark=101;
        expect_true(source.try_capture(owner,101,second),"stable corrupt incorrectly blocked source");
        expect_true(first.read_byte({line_key,10'b0},value_v,valid_v,corrupt_v) &&
            valid_v && !corrupt_v && value_v==8'h11,"first marker changed with younger overlay");
        expect_true(second.read_byte({line_key,10'b0},value_v,valid_v,corrupt_v) &&
            valid_v && corrupt_v && value_v==8'h22,"second marker lost corrupt actual");
        passed("checkpoint_two_markers_immutable_corrupt");
        source.release_delivered(owner);expect_true(!source.has_pending(),"source retained delivered checkpoint");
        model=new();expect_true(model.configure(1),"checkpoint store model configure");
        store_item=new(0);store_item.valid=1;store_item.kind=RM_LS_KIND_STORE;
        store_item.op=MEMBLOCK_LSUOP_SB;store_item.size_bytes=1;
        store_item.translation_valid=1;store_item.pa_valid_mask=1;store_item.store_byte_mask=1;
        store_item.store_data=8'h11;store_item.pa_by_byte[0]={line_key,10'b0};
        expect_true(model.add_item(store_item) && model.commit(store_item.rob) &&
            model.read_expected_store_entry(0,store_entry),"required store effect setup");
        expect_true(!model.compare_overlay_store_entry(store_entry,0,0,0,expected) &&
            model.last_error==RM_LS_ERR_OVERLAY_BYTE_MISSING,"missing byte fell back to backing");
        expect_true(!model.compare_overlay_store_entry(store_entry,1,1,128'h11,expected) &&
            model.last_error==RM_LS_ERR_OVERLAY_BYTE_CORRUPT,"stable corrupt passed comparison");
        passed("checkpoint_required_missing_corrupt_rejected");
        mem_access_base_sequence::write_overlay_mem.delete(line_key);
        mem_access_base_sequence::write_overlay_byte_valid.delete(line_key);
        mem_access_base_sequence::write_overlay_corrupt_byte_mask.delete(line_key);
        mem_access_base_sequence::dcache_aggregate_snapshot=saved_aggregate;
        mem_access_base_sequence::dcache_history_sample_watermark=saved_dc_sample;
        mem_access_base_sequence::uncache_history_sample_watermark=saved_uc_sample;
        mem_access_base_sequence::dcache_history_reset_epoch=saved_dc_reset;
        mem_access_base_sequence::uncache_history_reset_epoch=saved_uc_reset;
    endfunction

    // 抽象职责：补充软件集成fixture，以真实公共页及被动事实入口验证同步捕获/延后选择。
    function memblock_commit_event_t extra_commit_event(input int uid);
        memblock_commit_event_t event_item;
        event_item.uid=uid;event_item.rob_key=data.status_by_uid[uid].get_rob_key();
        event_item.dynamic_epoch=data.status_by_uid[uid].dynamic_epoch;
        event_item.reset_epoch=memblock_sync_pkg::get_l2tlb_current_reset_epoch();
        event_item.load_issue_epoch=data.status_by_uid[uid].load_issue_epoch;
        event_item.sta_issue_epoch=data.status_by_uid[uid].sta_issue_epoch;
        event_item.std_issue_epoch=data.status_by_uid[uid].std_issue_epoch;
        event_item.replay_seq=data.status_by_uid[uid].replay_seq;
        event_item.commit_sample=50;event_item.kind=MEMBLOCK_COMMIT_FAULT;event_item.checkpoint=null;
        return event_item;
    endfunction

    // 抽象职责：构造独立、确定且已发布的普通S1页输入；不从DUT异常倒推页表。
    function memblock_tlb_entry extra_publish_page(input mmu_csr_runtime_state csr,
        input bit [51:0] vpn,input bit fault);
        memblock_tlb_entry page;
        memblock_tlb_lookup_key_t key;
        key=csr.make_lookup_key(vpn,0);
        if(data.has_tlb_entry(key)) data.delete_live_tlb_entry_by_anchor_key(key,"extra selftest replace");
        page=new("extra_public_page");page.lookup_key=key;page.s2xlate=0;
        page.s1_stage_active=1;page.s1_translation_mode_at_build=8;
        page.s1_tag=vpn[37:3];page.s1_addr_low=vpn[2:0];
        page.s1_valididx[vpn[2:0]]=1;page.s1_pteidx[vpn[2:0]]=1;
        page.s1_entry_ppn_raw=41'h10000;page.s1_ppn_low[vpn[2:0]]=1;
        page.s1_pte_v=1;page.s1_pte_r=1;page.s1_pte_w=1;page.s1_pte_x=1;
        page.s1_pte_a=1;page.s1_pte_d=1;
        page.fault_effective_s1_pf=fault;
        page.entry_generation=data.allocate_tlb_entry_generation();
        page.payload_phase=memblock_tlb_entry::MEMBLOCK_TLB_PAYLOAD_FINALIZED;
        data.publish_live_tlb_entry(key,page,csr);return page;
    endfunction

    // 抽象职责：构造已采集WB值历史，异常是待比较actual，不参与expected计算。
    function void extra_publish_wb(input memblock_rm_dut_writeback_observer observer,
        input int uid,input bit [23:0] exception_v);
        memblock_rm_dut_writeback_record_t wb;
        wb='0;wb.valid=1;wb.source_kind=1;wb.rob_valid=1;wb.rob_flag_valid=1;
        wb.rob_flag=data.status_by_uid[uid].robIdx_flag;wb.rob_value=data.status_by_uid[uid].robIdx_value;
        wb.owner_valid=1;wb.owner_uid=uid;wb.owner_dynamic_epoch=data.status_by_uid[uid].dynamic_epoch;
        wb.owner_issue_epoch=data.status_by_uid[uid].load_issue_epoch;
        wb.replay_inst_valid=1;wb.flush_pipe_valid=1;wb.exception_valid=1;
        wb.exception_vec=exception_v;wb.data_valid=exception_v==0;wb.sample_seq=40;wb.sample_cycle=40;
        observer.load_history_by_rob[{wb.rob_flag,wb.rob_value}].push_back(wb);
    endfunction

    // 抽象职责：首页错误来源来自独立L2冻结选择/beat历史，再经真实S2/S3观察入口归档。
    function void extra_publish_first_split_error(input memblock_rob_key_t key,
        input bit denied_v);
        mem_access_base_sequence::l2_d_error_line_record_t choice;
        rm_dcache_error_observer::transport_t transport;
        cmo_path_agent_pkg::cmo_path_agent_xaction batch_v;
        cmo_path_agent_dec::cmo_path_probe_t probe;
        longint unsigned token;
        bit need;
        bit [47:0] line_pa;
        line_pa=48'h80001fc0;
        mem_access_base_sequence::reset_l2_line_history();
        expect_true(mem_access_base_sequence::lookup_l2_line_choice(line_pa,12,10'h2a,2,
            MEMBLOCK_REQ_CPU_LOAD,1,denied_v ? mem_access_base_sequence::L2_D_ERROR_DENIED :
            mem_access_base_sequence::L2_D_ERROR_NONE,need,choice) && !need,"extra independent L2 choice");
        token=mem_access_base_sequence::begin_l2_response_history(line_pa,12,10'h2a,0,2,6,
            MEMBLOCK_REQ_CPU_LOAD,1,denied_v,denied_v,0);
        expect_true(token!=0,"extra independent L2 token");
        mem_access_base_sequence::publish_l2_response_beat_history(token,0,15);
        mem_access_base_sequence::publish_l2_response_beat_history(token,1,15);
        mem_access_base_sequence::complete_l2_response_history(token);
        transport='0;transport.valid=1;transport.token=token;transport.line_addr=line_pa;
        transport.generation=mem_access_base_sequence::l2_response_history_by_token[token].source_generation;
        batch_v=rm_dcache_error_observer_soft_test::batch(19);test_env.rm.dcache_errors.observe_batch(batch_v);
        // 前拍来源仅供下一拍S2消费：重建夹具时清除旧运输，并显式固定采样与uop身份。
        test_env.rm.dcache_errors.forward_pending[0]='0;
        test_env.rm.dcache_errors.forward_pending[0].valid=1;
        test_env.rm.dcache_errors.forward_pending[0].sample=19;
        test_env.rm.dcache_errors.forward_pending[0].uop=0;
        test_env.rm.dcache_errors.forward_pending[0].owner='{valid:1,uid:0,epoch:77,rob:{key.flag,key.value},lq:8'h00};
        test_env.rm.dcache_errors.forward_pending[0].direct=
            test_env.rm.dcache_errors.resolve_delivered(transport,64'h80001ffc,19,0);
        batch_v=rm_dcache_error_observer_soft_test::batch(20);probe='0;
        probe.valid=1;probe.owner_valid=1;probe.op=0;probe.kind=cmo_path_agent_dec::CMO_PATH_LOAD_S2;probe.rob={key.flag,key.value};probe.lq=0;
        probe.qual=16'h003d;probe.raw=denied_v ? 2'b11 : 0;batch_v.events.push_back(probe);
        test_env.rm.dcache_errors.observe_batch(batch_v);
        // S2到S3必须连续采样；归档后再推进到WB水位40不会丢失首页事实。
        batch_v=rm_dcache_error_observer_soft_test::batch(21);probe='0;
        probe.valid=1;probe.owner_valid=1;probe.op=0;probe.kind=cmo_path_agent_dec::CMO_PATH_LOAD_S3;probe.rob={key.flag,key.value};probe.lq=0;
        probe.qual=16'h03c7;probe.addr=64'h80001ffc;probe.mask=16'hf000;
        batch_v.events.push_back(probe);test_env.rm.dcache_errors.observe_batch(batch_v);
        batch_v=rm_dcache_error_observer_soft_test::batch(40);test_env.rm.dcache_errors.observe_batch(batch_v);
    endfunction

    // 抽象职责：真实on_commit计算候选后，延后注入实际证据并调用生产选择/原顺序消费。
    function void check_extra_commit_integration();
        main_control_transaction saved_main[];
        status_transaction saved_status[];
        int unsigned saved_count,saved_rm_count;
        bit saved_ready,saved_mismatch;
        longint unsigned saved_rm_reset,saved_split_sample,saved_split_reset,reset_v;
        rm_ls_model_t saved_model;
        rm_dcache_error_observer saved_errors;
        memblock_rm_dut_writeback_observer saved_wb,observer;
        memblock_pma_pmp_model saved_pmp,pmp;
        mmu_csr_runtime_state csr,changed;
        memblock_tlb_entry first_page,tail_page;
        memblock_tlb_lookup_key_t first_key,tail_key;
        memblock_rob_key_t key;
        memblock_rob_map_key_t map_key;
        memblock_uid_t saved_owner;
        bit owner_present,deferred,selected;
        rm_ls_program_item_t item;
        rm_commit_reference reference;
        memblock_later_split_tlb_record later;
        memblock_backend_cycle_frame_t address_frame;
        memblock_commit_event_t event_item;
        bit [51:0] vpn;
        saved_main=data.main_table_by_uid;saved_status=data.status_by_uid;
        saved_count=data.main_trans_num;saved_ready=data.main_table_ready;
        saved_model=test_env.rm.ls_model;saved_errors=test_env.rm.dcache_errors;
        saved_rm_count=test_env.rm.observer_main_count;saved_rm_reset=test_env.rm.observer_program_reset_epoch;
        saved_mismatch=test_env.rm.observer_mismatch_reported;
        saved_split_sample=data.split_observed_sample_seq;saved_split_reset=data.split_observed_reset_epoch;
        saved_wb=memblock_rm_readonly_api::m_dut_writeback_observer;
        saved_pmp=data.pma_pmp_model;pmp=new("extra_pmp");pmp.reset_and_init_v2_profile();
        pmp.apply_csr_write(12'h3b0,64'h00003fffffffffff,1);pmp.apply_csr_write(12'h3a0,64'h0f,2);
        data.pma_pmp_model=pmp;reset_v=memblock_sync_pkg::get_l2tlb_current_reset_epoch();
        vpn=52'h7ab1;key='{flag:0,value:111};map_key={key.flag,key.value};
        owner_present=data.uid_by_active_rob.exists(map_key);if(owner_present)saved_owner=data.uid_by_active_rob[map_key];
        data.main_trans_num=2;data.main_table_ready=1;
        data.main_table_by_uid=new[2];data.status_by_uid=new[2];
        csr=new("extra_csr");csr.priv_dmode=1;csr.satp_mode=8;csr.satp_asid=16'h7a;
        csr.hd_misalign_ld_enable=1;first_key=csr.make_lookup_key(vpn,0);tail_key=csr.make_lookup_key(vpn+1,0);
        for(int uid=0;uid<2;uid++) begin
            data.main_table_by_uid[uid]=new("extra_main");data.main_table_by_uid[uid].uid=uid;
            data.main_table_by_uid[uid].fuType=MEMBLOCK_FUTYPE_LDU;
            data.main_table_by_uid[uid].fuOpType=MEMBLOCK_LSUOP_LD;
            data.main_table_by_uid[uid].op_class=MEMBLOCK_OP_CLASS_INT_LOAD;
            data.main_table_by_uid[uid].src_0={vpn,12'hffc};data.main_table_by_uid[uid].vaddr={vpn,12'hffc};
            data.main_table_by_uid[uid].robIdx_value=MEMBLOCK_ROB_VALUE_W'(111+uid);
            data.status_by_uid[uid]=new("extra_status");data.status_by_uid[uid].reset(uid);
            data.status_by_uid[uid].robIdx_value=MEMBLOCK_ROB_VALUE_W'(111+uid);
            data.status_by_uid[uid].dynamic_epoch=77;data.status_by_uid[uid].rob_commit=1;
            expect_true(pmp.capture_uid_context(uid,77,1,0,0,0,0,0,10),"extra PMP context");
        end
        data.uid_by_active_rob[map_key]=0;
```
中文伪代码：

1. 本段承担补充集成环境与PMP边界。
2. 保存主表、RM模型/计数/reset/错误观察者、split水位、WB与PMP引用；创建并按V2初始化PMP，再写TOR允许区域。记录临时ROB映射旧owner，建立两条跨页LD、S态satp8/ASID7a/允许非对齐上下文、ROB111/112、动态代次77和rob_commit。对每个UID捕获原PMP访问身份；最后将ROB111绑定UID0供首页观察归属。
3. 子函数职责：reset_and_init_v2_profile/apply_csr_write 建立正常权限输入；capture_uid_context 保存原有PMP访问身份供RM使用，失败立即断言。saved字段供函数结束恢复，整个fixture为零时间函数。

### 8.17 真实提交形成候选与延后选择

抽象功能描述：专项通过真实提交回调建立完整与首页候选，再分别补 WB、水位和后页实际运输证据，检验同一参考从暂缓到确定选择的过程；它不在延后时重算公共翻译。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/soft_test/memblock_virtualization_rm_selftest_vseq.sv`，函数：`check_extra_commit_integration（split）`。功能简析：本段消费确定的软件输入或被动实际历史，验证同步计算与延后消费的边界。它属于软件专项，不驱动 DUT。

```systemverilog
        for(int scenario=0;scenario<3;scenario++) begin
            test_env.rm.ls_model=new();test_env.rm.commit_reference_by_uid.delete();
            test_env.rm.dcache_errors=new();observer=new("extra_wb");
            memblock_rm_readonly_api::m_dut_writeback_observer=observer;
            data.status_by_uid[0].first_split_access='{default:'0};
            data.later_split_tlb_record_by_uid.delete(0);
            first_page=extra_publish_page(csr,vpn,0);
            if(data.has_tlb_entry(tail_key))data.delete_live_tlb_entry_by_anchor_key(tail_key,"extra absent tail");
            if(scenario==2)tail_page=extra_publish_page(csr,vpn+1,1);
            publish_test_csr(csr);event_item=extra_commit_event(0);test_env.rm.observer_on_commit(event_item);
            reference=test_env.rm.commit_reference_by_uid[0];
            if(scenario<2) begin
                expect_true(reference.prefix_valid && !reference.full_valid &&
                    reference.full_error==RM_LS_ERR_TLB_ENTRY_NOT_READY,"actual commit did not retain prefix/missing full");
                if(scenario==0)passed("commit_split_missing_tail_captured");
            end else expect_true(reference.full_valid && reference.full_item.split_translation_fault,
                "tail fault was not captured at real commit");
            selected=test_env.rm.observer_select_commit_reference(reference,item,deferred);
            expect_true(!selected && deferred,"missing passive WB did not defer selector");
            if(scenario==0)passed("commit_split_late_wb_deferred");
            extra_publish_wb(observer,0,scenario==0 ? 24'h20 : 24'h2000);
            data.split_observed_reset_epoch=reset_v;data.split_observed_sample_seq=39;
            selected=test_env.rm.observer_select_commit_reference(reference,item,deferred);
            expect_true(!selected && deferred,"lagging split producer did not defer selector");
            if(scenario==0)passed("commit_split_late_watermark_deferred");
            data.split_observed_sample_seq=40;
            if(scenario==0) begin
                data.status_by_uid[0].active=1;
                data.observe_first_split_request_sample(1,key,{vpn,12'hffc},10,reset_v);
                data.observe_first_split_data_sample(1,key,{vpn,12'hffc},1,20,reset_v);
                data.observe_first_split_response_sample(1,key,{vpn,12'hffc},0,0,0,21,reset_v);
                extra_publish_first_split_error(key,1);
                selected=test_env.rm.observer_select_commit_reference(reference,item,deferred);
                expect_true(selected && !deferred && item.expected_dcache_denied && item.expected_exception[5] &&
                    item.pa_valid_mask==16'h000f && !data.has_tlb_entry(tail_key),"first D error did not select captured prefix");
                passed("commit_split_missing_tail_prefix_success");
            end else if(scenario==1) begin
                selected=test_env.rm.observer_select_commit_reference(reference,item,deferred);
                expect_true(!selected && !deferred && test_env.rm.ls_model.last_error==RM_LS_ERR_TLB_ENTRY_NOT_READY,
                    "required missing tail was not a settled error");passed("commit_split_required_tail_missing_rejected");
            end else begin
                later=new("extra_later");later.uid=0;later.dynamic_epoch=77;later.rob_key=key;
                later.split_vaddr={vpn+52'd1,12'b0};later.split_vpn=vpn+1;later.s2xlate=0;
                later.split_fire_sample_seq=31;later.lu1_request_sample_seq=31;later.lu1_ptw_sample_seq=32;
                later.l2_request_sample_seq=33;later.response_token=99001;
                later.mabuf_response_sample_seq=39;later.mabuf_response_vaddr=later.split_vaddr;
                later.mabuf_response_nc=1;later.state=memblock_later_split_tlb_record::MEMBLOCK_LATER_SPLIT_WAIT_RESPONSE;
                later.request_lookup_key=tail_key;later.entry_anchor_key=tail_key;
                data.later_split_tlb_record_by_uid[0]=later;
                selected=test_env.rm.observer_select_commit_reference(reference,item,deferred);
                expect_true(!selected && deferred,"late NC provenance did not defer");passed("commit_split_nc_provenance_deferred");
                later.payload.copy_from(tail_page);later.entry_generation=tail_page.entry_generation;
                later.response_sample_seq=38;later.state=memblock_later_split_tlb_record::MEMBLOCK_LATER_SPLIT_COMPLETED;
                selected=test_env.rm.observer_select_commit_reference(reference,item,deferred);
                expect_true(selected && !deferred && item.expected_exception==24'h10,
                    "settled NC did not override captured page fault");passed("commit_split_nc_provenance_settled");
            end
        end
```
中文伪代码：

1. 本段承担真实提交形成候选与延后选择。
2. 依次执行三组输入，每组重建RM与WB观察者、清首页上下文及后页记录，发布确定首页。前两组保持尾页缺失，第三组发布尾页PF；发布公共CSR后同步on_commit。前两组必须得到prefix有效、full缺TLB_ENTRY_NOT_READY，第三组必须捕获后页翻译故障。先缺WB选择必须defer；补sample40的WB但split水位39仍defer。水位到40后，第一组补首页请求10、数据20、响应21和独立L2错误，要求选prefix、AF及4字节PA且尾页仍不存在；第二组无首页终止，必须settled为原缺页错误；第三组NC已被观察但运输WAIT_RESPONSE时defer，补匹配payload/generation、response38和COMPLETED后，要求NC非对齐异常覆盖已捕获PF。
3. 子函数职责：observer_on_commit 同次完成公共查表与纯候选保存；observer_select_commit_reference 只据独立实际事实选已捕获候选。observe_first_split_* 经原接口记录访问时刻，extra_publish_first_split_error构造独立数据错误。expect_true 保留每个边界，passed仅登记独立子场景，均不放宽生产比较。

### 8.18 原子STD及目的寄存器迟到

抽象功能描述：专项确认 AMO 的冻结 STD 在提交时已保存，而被动 STD/目的寄存器证据可以延后补齐；它不把被动证据当作期望数据。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/soft_test/memblock_virtualization_rm_selftest_vseq.sv`，函数：`check_extra_commit_integration（atomic）`。功能简析：本段消费确定的软件输入或被动实际历史，验证同步计算与延后消费的边界。它属于软件专项，不驱动 DUT。

```systemverilog
        test_env.rm.ls_model=new();test_env.rm.commit_reference_by_uid.delete();
        data.main_table_by_uid[0].fuType=MEMBLOCK_FUTYPE_MOU;
        data.main_table_by_uid[0].fuOpType=MEMBLOCK_LSUOP_AMOADD_D;
        data.main_table_by_uid[0].op_class=MEMBLOCK_OP_CLASS_AMO;
        data.main_table_by_uid[0].src_0=64'h80001000;data.main_table_by_uid[0].vaddr=64'h80001000;
        data.main_table_by_uid[0].std_data_override_valid[0]=1;data.main_table_by_uid[0].std_data_override[0]=64'h1234;
        changed=new("extra_atomic_csr");changed.priv_dmode=3;publish_test_csr(changed);
        test_env.rm.observer_atomic_std_checked_mask.delete(0);test_env.rm.observer_atomic_sta_pdest_valid.delete(0);
        event_item=extra_commit_event(0);test_env.rm.observer_on_commit(event_item);
        reference=test_env.rm.commit_reference_by_uid[0];
        expect_true(reference.full_valid && reference.full_item.atomic_operand[63:0]==64'h1234,"atomic frozen STD not captured");
        selected=test_env.rm.observer_select_commit_reference(reference,item,deferred);
        expect_true(!selected && deferred,"atomic missing passive STD/pdest did not defer");passed("commit_atomic_passive_evidence_deferred");
        test_env.rm.observer_atomic_std_checked_mask[0]=1;test_env.rm.observer_atomic_sta_pdest_valid[0]=1;
        test_env.rm.observer_atomic_sta_pdest_flat[0]=16'h002a;
        selected=test_env.rm.observer_select_commit_reference(reference,item,deferred);
        expect_true(selected && !deferred && item.atomic_expected_pdest[0]==8'h2a && item.atomic_operand[63:0]==64'h1234,
            "atomic late passive evidence did not settle frozen reference");passed("commit_atomic_passive_evidence_settled");
        test_env.rm.observer_atomic_std_checked_mask.delete(0);test_env.rm.observer_atomic_sta_pdest_valid.delete(0);
        test_env.rm.observer_atomic_sta_pdest_flat.delete(0);
```
中文伪代码：

1. 本段承担原子STD及目的寄存器迟到。
2. 建立AMOADD.D和固定地址80001000，将独立STD override设为1234，发布裸M态公共CSR。删除被动STD/pdest map后调用真实提交捕获，必须得到有效full且operand保持1234；第一次选择defer。补被动checked mask和pdest2a后重新选择，必须settled且operand仍为1234，随后删除临时原子证据。
3. 子函数职责：publish_test_csr走公共CSR发布；extra_commit_event/observer_on_commit形成参考；observer_select_commit_reference只在被动原子证据齐后补充实际目的寄存器字段。expect_true核验独立STD未被覆盖。

### 8.19 原顺序消费在公共环境改变后恢复

抽象功能描述：专项让两条指令先同步捕获，再让较老实际证据暂缺；公共页已删除及ASID已改变后，仍由原后台消费者顺序完成比较并释放责任。它没有运行真实CSR/fence控制service。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/soft_test/memblock_virtualization_rm_selftest_vseq.sv`，函数：`check_extra_commit_integration（ordered与恢复）`。功能简析：本段消费确定的软件输入或被动实际历史，验证同步计算与延后消费的边界。它属于软件专项，不驱动 DUT。

```systemverilog
        test_env.rm.ls_model=new();test_env.rm.commit_reference_by_uid.delete();test_env.rm.observer_mismatch_reported=0;
        observer=new("extra_ordered_wb");memblock_rm_readonly_api::m_dut_writeback_observer=observer;
        data.status_by_uid[0].active=0;data.status_by_uid[0].first_split_access='{default:'0};
        data.later_split_tlb_record_by_uid.delete(0);
        for(int uid=0;uid<2;uid++) begin
            data.main_table_by_uid[uid].fuType=MEMBLOCK_FUTYPE_LDU;
            data.main_table_by_uid[uid].fuOpType=MEMBLOCK_LSUOP_LD;
            data.main_table_by_uid[uid].op_class=MEMBLOCK_OP_CLASS_INT_LOAD;
            data.main_table_by_uid[uid].src_0={vpn,12'hffc};data.main_table_by_uid[uid].vaddr={vpn,12'hffc};
            data.status_by_uid[uid].exception_vec=24'h2000;
            publish_test_csr(csr);event_item=extra_commit_event(uid);test_env.rm.observer_on_commit(event_item);
        end
        expect_true(!test_env.rm.observer_process_current_commit() && test_env.rm.ls_model.current_uid==0 &&
            test_env.rm.commit_reference_by_uid.exists(1),"late older actual blocked younger capture or advanced cursor");
        passed("commit_ordered_actual_wait_preserves_younger");
        changed=new("extra_changed_context");changed.priv_dmode=1;changed.satp_mode=8;changed.satp_asid=16'h7b;
        publish_test_csr(changed);
        data.delete_live_tlb_entry_by_anchor_key(first_key,"extra environment changed");
        data.delete_live_tlb_entry_by_anchor_key(tail_key,"extra environment changed");
        data.split_observed_sample_seq=40;data.split_observed_reset_epoch=reset_v;
        for(int uid=0;uid<2;uid++) begin
            extra_publish_wb(observer,uid,24'h2000);
            reference=test_env.rm.commit_reference_by_uid[uid];
            address_frame=new();address_frame.uid=uid;address_frame.rob_key=data.status_by_uid[uid].get_rob_key();
            address_frame.dynamic_epoch=77;address_frame.issue_epoch=data.status_by_uid[uid].load_issue_epoch;
            address_frame.replay_seq=data.status_by_uid[uid].replay_seq;address_frame.transport.reset_epoch=reset_v;
            address_frame.input_sample=50;address_frame.target_sample=52;address_frame.address.sample_seq=52;
            address_frame.address_required=1;address_frame.address_captured=1;
            address_frame.address_status=memblock_backend_cycle_frame_t::CAPTURED;
            expect_true(reference.full_item.expected_vaddr=={vpn+52'd1,12'b0},
                "captured split tail PF address differs from independent next-page boundary");
            address_frame.address.vaddr={vpn+52'd1,12'b0};
            data.backend_fault_address_by_uid[uid]=address_frame;
            expect_true(test_env.rm.observer_process_current_commit() && test_env.rm.ls_model.current_uid==uid+1,
                "late actual did not resume original ordered consumer after context deletion");
            data.backend_fault_address_by_uid.delete(uid);
        end
        expect_true(test_env.rm.commit_reference_by_uid.num()==0 && test_env.rm.observer_pending_address.size()==0,
            "ordered delayed consumption leaked reference/address");passed("commit_ordered_actual_resume_without_public_pages");
        if(data.has_tlb_entry(first_key))data.delete_live_tlb_entry_by_anchor_key(first_key,"extra cleanup");
        if(data.has_tlb_entry(tail_key))data.delete_live_tlb_entry_by_anchor_key(tail_key,"extra cleanup");
        data.later_split_tlb_record_by_uid.delete(0);data.uid_tlb_record_by_uid.delete(0);data.uid_tlb_record_by_uid.delete(1);
        if(owner_present)data.uid_by_active_rob[map_key]=saved_owner;else data.uid_by_active_rob.delete(map_key);
        data.main_table_by_uid=saved_main;data.status_by_uid=saved_status;data.main_trans_num=saved_count;data.main_table_ready=saved_ready;
        data.split_observed_sample_seq=saved_split_sample;data.split_observed_reset_epoch=saved_split_reset;
        data.pma_pmp_model=saved_pmp;memblock_rm_readonly_api::m_dut_writeback_observer=saved_wb;
        test_env.rm.ls_model=saved_model;test_env.rm.dcache_errors=saved_errors;
        test_env.rm.observer_main_count=saved_rm_count;test_env.rm.observer_program_reset_epoch=saved_rm_reset;
        test_env.rm.observer_mismatch_reported=saved_mismatch;test_env.rm.observer_first_split_wait_count=0;
        mem_access_base_sequence::reset_l2_line_history();
    endfunction
```
中文伪代码：

1. 本段承担原顺序消费在公共环境改变后恢复。
2. 重建比较模型，清临时首页/后页事实，建立两条跨页尾页PF的主表与状态，并分别真实on_commit。首次原消费者必须返回等待、游标仍0且年轻参考存在。再发布ASID7b并删除原两页，将split水位推进40；依UID顺序补实际PF写回及sample52异常地址frame。实际VA固定取下一页起点，并独立断言captured expected同值；每次原消费者必须成功且游标递增到uid+1。完成后要求参考map及待比较地址均空，清理临时页/运输记录/ROB映射，恢复主表、PMP、WB、RM模型、计数、reset、水位和错误观察者，最后清专项L2历史。
3. 子函数职责：observer_process_current_commit走原比较链而不是直接调用辅助比较；backend_fault_address_by_uid模拟已归属的异常地址帧。delete_live_tlb_entry_by_anchor_key使晚消费无公共旧页可查；restore赋值恢复原引用，不构成生产reset路径。


## 9. 与 plan 不一致的实现

本轮静态核对未发现刻意改变正式功能合同的实现。以下是 `IMPLEMENTATION_DELTA` 名称/落点差异，不改变控制独立或公共翻译参考原则；应与正式 plan 的实现状态补充交叉读取。

| 差异编号 | 计划抽象名/描述 | 实际实现 | 影响与审查 |
|---|---|---|---|
| IMPLEMENTATION_DELTA-01 | `observer_capture_commit_reference` | `observer_on_commit` + `observer_capture_reference_candidate` | 捕获外壳/纯候选计算分离，仍在同次同步调用完成 |
| IMPLEMENTATION_DELTA-02 | 共用一次程序初始化 | `observer_ensure_program_initialized` | 前台/后台共用，未开始工作时沿原 reset 边界重建；不增加运行中 reset 能力 |
| IMPLEMENTATION_DELTA-03 | 后台选择适用参考 | `observer_select_commit_reference`，旧 build 入口转发 | 仍无 late CSR/PTE 查询，沿用原消费循环 |
| IMPLEMENTATION_DELTA-04 | 实际快照 source 抽象 | `memblock_shared_store_checkpoint_source` 位于 mem_base_sequence | 类型接口在 seq_pkg 早声明，生产实现靠近实际内存，不引入 RM 类型依赖 |

未实现旧方案的 RM prefix-consumed/service/cursor gate；旧耦合草案不能与本实现叠加。保留访问身份和 token 记录不等于保留 UID expected 历史。

## 10. plan 未说明但实现补充的细节

| 差异编号 | 实际函数/字段 | 补充原因与结果 |
|---|---|---|
| IMPLEMENTATION_DELTA-05 | `is_split_observation_complete_for_rm(bound_load_sample)` | 只读实际 split producer reset/sample 水位；防止缺响应被误解释为不存在；不作框架放行 gate |
| IMPLEMENTATION_DELTA-06 | `observer_try_apply_first_split_data_error` 与 atomic 被动证据 deferred | 缺匹配 WB/STD/pdest 暂缓后台选择，复用原预算，不能过早报确定错误 |
| IMPLEMENTATION_DELTA-07 | CHECK_STORE 同步事件和最终比较的完整身份核对 | 快照本体 uid/rob_key 与 owner/dynamic/reset 双核验，防止同 marker 错代次 |
| IMPLEMENTATION_DELTA-08 | 四个 soft fake sink 入口 | 人工提交缺真实实际证据时维持原测试边界；生产真实入口合同继续严格 |
| IMPLEMENTATION_DELTA-09 | `rm_ls_program_item_t::copy_from` | 选择复制候选纯值，避免实际 D 错误选择修改原捕获内容；无 CSR/PTE 长期持有 |
| IMPLEMENTATION_DELTA-10 | `end_test_check/check_phase` 残余审计 | 只在结束报告 source/status/reference/marker 未交付或未消费；不增加控制耦合 |
| 执行补充第10项（074） | `service_real_dispatch_flow()`公共启动合同 | 原worker/拓扑/mode三步从generic body移入，覆盖真实派生入口；详见11.11，不放宽地址检查 |
| 执行补充第11项（102） | DTLB请求输入路径及局部返回来源初始化 | 12文件54处同义改名，7份局部defaults补21处来源0；顶层两处同步适配，live返回与pfRefresh默认不变；详见11.12 |
| IMPLEMENTATION_DELTA-12 / 执行补充第12项 | DTLB默认size与`cross_probe()`片段大小 | 波形确认上游size未知使lastVa/prepf/PF变X；8份defaults按真实7口补56条size0，cross有能力分支补1条size2；详见11.13，原比较不变 |

## 11. 文档同步、独立 review 与验证边界

本次配套文档包括公共翻译/CSR、fence/control、CHECK_STORE、`fault_exception_flow.md`、`dcache_sbuffer_memory_responder_flow.md` 和新 RM 解耦 flow；L2TLB 规则与 AGENTS 入口同步强调 UID 回填服务于剩余运输/实际归属。正式文档位于 `AI_DOC/mem_ut_flow_doc/`，测试清单位于 `AI_DOC/seq/`；旧 coupling/UID snapshot 描述应以本 plan 和最新实现替换。git diff 中仅空行清理由对应文件实际职责覆盖，不单列行为修改。

独立静态 review 原始记录位于工作会话临时目录 `~/.tmp/public_translation_plan_20261124/`：`integration_api_review.md`、`integration_framework_review.md`、`integration_rm_review.md`、`integration_rm_postfix_review.md`（第二轮源码复审 PASS）和 `integration_main_review.md`。这些为会话证据，长期结论以本 review、正式 plan 和正式执行记录为准，不依赖临时路径存在才能理解实现。

已实际做过：源码调用链核查、旧 UID expected API 删除闭包检索、copy_from 字段核对、extern/实现静态配对、`git diff --check`，Main 集成第二轮静态复核通过。首轮独立 RM review 的首页/后页证据未齐风险及 checkpoint ROB 身份风险已按第5/7章修正；第二轮已读取当前修复源码，三项必须修改均闭环，源码复审 PASS；此结论不代表仿真结果。

### 11.1 已确认运行结果

本轮使用 `eda-sim` 流程并按项目 Makefile 在 eda01 执行；mode 为 `shared_ctx_decoupled_20261124`。生产代码第5轮完整 VCS 编译成功；补充自测后的最终完整编译及217项检查也已通过，见下表，日志 `/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124/compile5.log`，前四轮结果不替代最终结果。

| 检查 | 结果 | 证据 |
|---|---|---|
| 最终远端完整编译 | PASS | `compile5.log`，编译/链接结束，无 Error |
| `basicTest / virtual_base_sequence`，seed6112401 | PASS，UVM_ERROR/FATAL 均0 | 同临时根 `base_run.log` |
| `memblock_virtualization_rm_selftest_vseq / default`，seed6112402 | PASS，96场景、191检查，UVM_ERROR/FATAL均0 | 同临时根 `virt_soft_1/summary.log`、`results.tsv`、最终日志；remote_unknown_jobs=0 |
| 最终扩展自测重新编译及 seed6112432 | PASS，107场景、217检查，controller rc=0，UVM_ERROR/FATAL均0，remote_unknown_jobs=0 | 同临时根 `virt_soft_extra_3/summary.log`、`results.tsv`、`status/compile.final.log` 和最终seed日志 |
| 原失败 seed1682102589，10000主表项 | PASS，controller rc=0，summary/results PASS，UVM_ERROR/FATAL均0，remote_unknown_jobs=0 | 同临时根 `original_seed_1`，2026-11-24 17:28:41收敛 |
| 后续框架/PMM/PBMT/原子/CMO专项与全量回归 | 尚待完成 | 专项结果同临时根 `special_results.tsv`；全量执行清单为 `basic_campaign_20261124/inventory.json` |

框架最终独立审查由 `/root/decouple_commit_audit` 完成，报告 `/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124/integration_framework_independent_review.md`，结论 PASS；已实际读取六提交点、两路sample生产、source结构排空/稳定corrupt、common引用交付与reset/end审计。该PASS为源码复审，不代替仿真。

RM 软件专项两项预期错误由测试 catcher 吸收，不能把这些预期错误当成生产比较放宽。全量百seed目标未完成前，回归不标记 `COMPLETE`。

### 11.2 本轮文档与新增自测覆盖审计

新增自测后，CSV共107场景，最终完整编译及seed6112432已全部通过（217检查）；此前96场景/191检查结果另保留作历史证据。新增场景与`extra_*`关键源码已经第8.11—8.19节展开。2026-11-24逐块审计本文件的源码为连续原文、每块后5行内有中文伪代码；本轮20个SV修改文件均列入第3章索引。最终块数量与一致性检查结果记入当轮执行记录。

| plan要求 | 新增直接断言场景 | 当前验证边界 |
|---|---|---|
| 同步形成full缺尾页/prefix有效 | `commit_split_missing_tail_captured` | 真实on_commit已运行并通过 |
| WB及split水位迟到 | `commit_split_late_wb_deferred`、`commit_split_late_watermark_deferred` | 先缺WB，再水位39小于WB40，均要求defer |
| 独立首页D错误允许免尾页 | `commit_split_missing_tail_prefix_success` | 独立L2历史经S2/S3观察归并，选择prefix且尾页不存在 |
| 确实需要尾页时缺公共页必须失败 | `commit_split_required_tail_missing_rejected` | 水位齐、无首页终止，保留原缺页错误 |
| 后页NC运输来源迟到 | `commit_split_nc_provenance_deferred`、`commit_split_nc_provenance_settled` | WAIT_RESPONSE到匹配COMPLETED/generation/token，未覆写expected |
| 原子STD/pdest迟到 | `commit_atomic_passive_evidence_deferred`、`commit_atomic_passive_evidence_settled` | 冻结STD保持1234，实际证据齐后才settle |
| 年轻捕获独立、原顺序消费者恢复 | `commit_ordered_actual_wait_preserves_younger`、`commit_ordered_actual_resume_without_public_pages` | 先等老WB，改公共ASID并删页，再按UID0/1顺序实际消费 |

补充专项仍由软件直接发布CSR和被动历史，没有通过真实control service让CSR/fence在RM等待时放行；该项由独立框架源码review支撑，不扩大宣称为本fixture运行覆盖。首轮补充编译发现package可见性问题，已显式限定类型/枚举；独立复审还要求actual异常VA取独立常量，已修正并单独断言expected。修复后静态复审PASS；新增场景最终运行已通过，主执行者逐一匹配107场景日志与CSV。后续真实DUT随机覆盖不能替代这些边界断言。

### 11.3 补充集成自测最终运行结果

2026-11-24 17:51:27，`virt_soft_extra_3` 最终完整编译及seed6112432控制器以rc=0结束，summary与逐seed结果均PASS，remote_unknown_jobs=0。日志逐项记录全部107个场景PASS，217项检查通过；新增11个场景的CSV已同步通过。前两轮仅fixture编译错误（package可见性、无效page.fault成员）均已修复，不改生产比较合同。actual异常地址由独立页边界常量提供，另断言expected，禁止相互反抄。独立静态复审已关闭以上问题。

本专项直接覆盖原候选选择器及原顺序消费者在actual延后后恢复；公共环境变化由fixture发布，不声称运行真实control service。17项真实/框架专项和全campaign结果另行维护，尚未完成前不宣称全部回归通过。

### 11.4 软件提交拓扑专项修复

抽象功能描述：RM原顺序消费入口只消费当前仍发送给本RM的提交事实。人工fake sink场景由原框架断言判定，不触发RM程序初始化；已经产生的RM责任仍接受原终场审计。

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq_help/memblock_rm_readonly_api.sv`，函数：`is_commit_observer_bound_for_rm()`。

```systemverilog
function bit memblock_rm_readonly_api::is_commit_observer_bound_for_rm(
    input memblock_commit_observer expected);
    common_data_transaction data;
    return expected!=null && try_get_common_data(data) && data.commit_observer==expected;
endfunction:is_commit_observer_bound_for_rm
```
中文伪代码：调用者传env建立的真实观察者身份；没有合法对象或公共状态时返回假；否则精确比较当前提交接收者对象，只返回布尔事实，不创建或修改公共状态。

源码位置：`mem_ut/ver/ut/memblock/env/src/memblock_env.sv`，函数：`connect_phase()`。

```systemverilog
    commit_observer = new();
    commit_observer.owner = this.rm;
    this.rm.observer_commit_binding = commit_observer;
```
中文伪代码：env创建真实观察者并关联本RM，将同一对象交给RM保存身份；随后原逻辑绑定公共提交口，不创建第二接收对象，也不引入RM比较许可。

源码位置：`mem_ut/ver/ut/memblock/env/src/memblock_rm/memblock_rm.sv`，函数：`observer_process_current_commit()`。

```systemverilog
    observer_service_exception_addresses();
    if (!ro.is_commit_observer_bound_for_rm(observer_commit_binding)) return 0;
    if (!ro.framework_ready_for_rm()) return 1'b0;
```
中文伪代码：先继续处理已有异常地址责任，再检查当前提交接收者是否为本RM；人工sink绑定时结束本次消费，避免初始化人工小程序。真实绑定时执行原主表/身份/缺事件和比较逻辑；被动path归并和终场check_phase均保持。

本修复属于执行中补充第6项，专项077原seed6112411暴露；独立责任分类和实现复审均PASS，属于RM adapter兼容问题，无RTL责任证据。初次失败在291.300ns，后续身份错误为派生；原日志保留。修复后原seed、107场景和真实10000请求仍须按最终新日志验收。

### 11.5 原有软件恢复断言适配

抽象功能描述：CBO人工异常恢复专项同时验证私有故障token收口与已发布Store异常类别保持。已归档后端方案要求无新异常/reset时类别保持，故原自测要求清0已经过期；生产代码不变。

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq/soft_test/soft_test_memblock_pending_mmio_directed_sequence.sv`，函数：`run_cbo_fault_observed_redirect_coverage_scenario()`。

```systemverilog
    if (commit_handler.fault_head_redirect_intent_pending ||
        commit_handler.fault_head_waiting ||
        !commit_handler.latched_is_store_exception ||
        commit_handler.commit_cursor_uid != 1 ||
        data.active_redirect.valid || data.has_pending_redirect_drive() ||
        data.exception_event_q.size() != 0) begin
        `uvm_fatal(get_type_name(),
                   "applied redirect did not retire fault intent or preserve Store exception category")
    end
```
中文伪代码：先完成原故障队首同步收口，再逐项检查intent、等待token、cursor和redirect队列为空；此Store/CBO故障要求最近类别仍为1，否则fatal。只改正旧期待，不清生产保持值、不放宽其余状态检查。

独立责任分类与最小方案review为PASS，证据`soft_redirect_failure_review.md`；原seed6112411在拓扑修复后走到315.300ns暴露此旧期待。该fixture没有地址frame时ready本来为真，不伪造CAPTURED地址。此项为执行中补充第7项，修复后需原seed重新编译验证。


### 11.6 Uncache guard 人工场景的局部 sample 修复

抽象功能描述：`run_uncache_redirect_window_guard_scenario()`在人工创建的owner窗口中检查Uncache未完成及D排空后的保护边界，最后通过正式cancel应用入口回退资源。本场景使用生命周期函数的sample参数核验软件判定，不承担DUT取消数量或真实shadow恢复时序验收。

修改前，该场景在人工分配、未向DUT发送对应访存/redirect的前提下，真实等待约17拍且只搬运monitor快照、不对账；415.300ns积累到15条，超过原14条上限。直接补对账还缺shadow凭证且人工取消量不等于DUT实际量。修改后删除只有本场景调用的专用等待helper，原窗口创建到R+1保留；局部逻辑sample传入原生命周期及窗口API，未推进DUT全局计数。所有10个fatal断言、A/D发布、6次窗口服务和正式cancel应用均保留，未清除快照或修改生产容量。

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq/soft_test/soft_test_memblock_pending_mmio_directed_sequence.sv`，task：`run_uncache_redirect_window_guard_scenario()`。函数功能简析：从基础窗口超时点开始，以明确的逻辑采样位置核验未排空、同D拍、保护期末和严格跨过保护期四种状态，再完成正式资源回退。

```systemverilog
    // 跨越基础 hold sample 后 outstanding 仍无超时；窗口和 admission 必须继续冻结。
    logical_sample = data.redirect_deleted_owner_expire_sample + 8;
    data.service_redirect_deleted_owner_window(logical_sample, 1'b0);
    if (data.cancel_record_q[record_idx].software_count_finalized ||
        !data.redirect_deleted_owner_window_pending() ||
        !enq.lsq_allocating_admission_blocked()) begin
        `uvm_fatal(get_type_name(),
                   "Uncache outstanding did not retain redirect window/admission freeze")
    end

    d_sample = logical_sample;
    memblock_sync_pkg::publish_sbuffer_uncache_d_complete(4'h3, d_sample);
    memblock_sync_pkg::get_sbuffer_uncache_lifecycle(
        outstanding_mask, last_a_sample, last_d_sample, last_drain_sample);
    if (outstanding_mask != '0 || last_a_sample != a_sample ||
        last_d_sample != d_sample || last_drain_sample != d_sample) begin
        `uvm_fatal(get_type_name(),
                   "Uncache D drain was not published with exact lifecycle provenance")
    end
    data.service_redirect_deleted_owner_window(d_sample, 1'b0);
    if (data.cancel_record_q[record_idx].software_count_finalized ||
        !data.redirect_deleted_owner_window_pending() ||
        !enq.lsq_allocating_admission_blocked()) begin
        `uvm_fatal(get_type_name(),
                   "Uncache D drain sample prematurely released redirect window")
    end

    logical_sample = d_sample + post_drain_hold_samples;
    data.service_redirect_deleted_owner_window(logical_sample, 1'b0);
    if (data.cancel_record_q[record_idx].software_count_finalized ||
        !data.redirect_deleted_owner_window_pending() ||
        !enq.lsq_allocating_admission_blocked()) begin
        `uvm_fatal(get_type_name(),
                   "Uncache post-drain hold boundary prematurely released redirect window")
    end

    logical_sample = d_sample + post_drain_hold_samples + 1;
    data.service_redirect_deleted_owner_window(logical_sample, 1'b0);
    if (!data.cancel_record_q[record_idx].software_count_finalized ||
        !data.redirect_deleted_owner_window_pending()) begin
        `uvm_fatal(get_type_name(),
                   "post-drain sample did not finalize cancel count while retaining unapplied window")
    end
    enq.apply_pending_lsq_cancels();
    data.service_redirect_deleted_owner_window(logical_sample, 1'b0);
    if (data.redirect_deleted_owner_window_pending()) begin
        `uvm_fatal(get_type_name(),
                   "applied cancel did not release Uncache-protected owner window")
    end
```
中文伪代码：本段验证人工Uncache窗口的保护判定与资源应用顺序。先将局部位置设为原到期点之后8个sample，要求outstanding仍能阻止固定取消量，并继续阻止新分配。接着以这个位置发布人工D完成，读取生命周期确认mask清零且最后D与排空位置一致；同D位置服务后仍不得释放。将局部位置推进到D后保护期边界，再次要求窗口与分配冻结保持；严格跨过该边界一个sample后，要求取消量已经固定但尚未应用的窗口仍存在。最后执行正式取消资源应用，再服务同一逻辑位置，窗口必须释放，否则fatal。这里的发布/查询API只维护软件生命周期；窗口服务读取该生命周期并固定取消量；enq入口负责既有LSQ资源回退，不构造monitor取消快照或shadow凭证。

独立责任分类与最小方案review：`/root/decouple_commit_audit`，报告`/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124/soft_cancel_depth_review.md`；主agent逐项比对原断言、调用次数、后续reset清理及生产窗口函数，静态复核PASS。当前正在重新编译并执行原seed6112411；本结论不代替运行结果。此项为执行中补充第8项，不改变核心公共参考与控制解耦方案。


### 11.7 最终源码运行增量

077原seed6112411已在`soft_topology_retest_3`完整重编译并PASS，controller rc=0、UVM_ERROR/FATAL=0、remote_unknown_jobs=0，前述软件拓扑、类别保持和guard三处首错均消失。随后同一编译产物执行`virt_soft_final_1` seed6112433，107个独立场景/217检查全部PASS，已逐一匹配CSV和日志并更新状态。原seed10000请求和17项专项仍在执行，不能把部分结果称为全campaign完成。


### 11.8 最终guard及临时回归门禁复审

`/root/decouple_boundary_audit`对guard、11.6和完整42个SV片段独立复审PASS，报告`/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124/soft_cancel_final_independent_review.md`。全部片段是当前连续源码，片段后5行内有对应中文伪代码。静态PASS不扩大为全回归成功。

临时campaign脚本仅把原seed门禁和040结果CSV路径改用最终源码证据`original_seed_final_1`，保留原`original_seed_1`日志。其余seed/manifest/参数和20800计数不变，原seed只贡献1个正式名额。主agent实际核对两行diff并在独立临时目录重跑6项门禁负例，全部通过；旧目录即使PASS也拒绝，最新目录unknown非0及17专项不全仍拒绝。报告`campaign_latest_gate_implementation.md`和`campaign_latest_gate_main_review.md`，不向生产证据写人工PASS。


### 11.9 最终原seed与专项首错事实

`original_seed_final_1`的原seed1682102589已完整PASS，实际MAIN_TRANS_NUM=10000，controller rc=0、UVM_ERROR/FATAL=0、remote_unknown_jobs=0。最终专项000、077通过；078 seed6112412在200.100ns触发CSR_MAPPING_FENCE的owner/state/payload严格检查，调度器已停止后续，控制器退出且remote_unknown_jobs=0。当前PAUSED_ANALYSIS，独立责任分类进行中，不推断RTL责任。原始失败目录`special_final/078_6112412`保持。

### 11.10 维护 fence 软件输入适配及原 seed 复测

抽象功能描述：`check_hs_mapping_fence_protocol()`为同一个CSR控制动作构造合法的全范围HS维护输入，并核验错误身份拒绝、延后失效和屏障释放；它是局部软件协议自测，不代表DUT真实事件。

修改前文字伪代码：从全零值构造维护输入，设置有效、全地址、全ID和HS阶段；遗漏flushPipe，导致合法owner也被生产预约检查拒绝，错误owner负例同时受到两个非法条件影响。

修改后文字伪代码：构造相同输入时增加必需的flushPipe=1，再仅改变owner代次执行原负例。继续执行原合法预约、提前sendover拒绝、错误事件/reset/payload拒绝、C4前保持/C4后失效、原owner/audit保持、重复消费拒绝和最终放行检查。生产预约和失效函数均保持原检查。

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq/soft_test/soft_test_rm_provenance_followup_sequence.sv`，函数：`check_hs_mapping_fence_protocol()`。功能简析：本段为正负例建立唯一合法payload基准，错误owner只改变动作代次。

```systemverilog
    payload = '{default:'0};
    payload.valid = 1'b1;
    payload.ignore_addr = 1'b1;
    payload.ignore_id = 1'b1;
    payload.flushPipe = 1'b1;
    payload.target_stage = MEMBLOCK_SFENCE_TARGET_HS_S1;
    wrong_owner = owner;
    wrong_owner.action_generation++;
```
中文伪代码：先清局部payload，再依次指定有效、忽略地址、忽略ID、流水线冲刷与HS翻译阶段；最后复制原owner并仅增加动作代次，交给后续原预约函数核验错误身份。这里没有等待、循环、公共状态写入或真实DUT接口操作。

此项为执行中补充第9项。独立责任分类与方案review见`soft078_failure_review.md`，独立实现review见`soft078_implementation_review.md`，评审者/root/decouple_commit_audit。主agent复核函数除新增一行外与HEAD一致，17项断言与2个预期错误检查保留。2026-11-24 19:00:39，原seed6112412在`soft078_retest_1`完整重新编译并通过：controller rc=0，summary/results PASS，UVM_ERROR/FATAL=0，remote_unknown_jobs=0，原完成信息出现。旧失败目录保留；后续最终专项使用全新`special_final_2`目录，不能把此单seed成功扩大为全campaign完成。


### 11.11 真实派生入口的后端帧初始化覆盖

抽象功能描述：`service_real_dispatch_flow()`在开放真实dispatch之前保证观察接口与后端帧运输初始化齐备，所有直接调用该入口的generic/manual/manual control/PBMT路径使用同一合同。

修改前文字伪代码：generic body建表后开启后端帧，再调用公共service；覆盖body的真实专项直接进入service，没有开启帧，异常数据已消费而地址事件缺失。

修改后文字伪代码：generic body只建表并调用service；公共service在绑定检查之后、fork与首个negedge之前执行原三步初始化，随后进入原主循环。无新参数、owner、时序等待或RM门禁。

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq/memblock_main_dispatch_auto_build_main_table_base_sequence.sv`，`service_real_dispatch_flow()`：

```systemverilog
        `uvm_fatal("COMMIT_OBSERVER_BIND", "real dispatch requires commit observer and actual checkpoint source before admission")
    if (!seq_csr_common::get_lsqcommit_seq_en() || !seq_csr_common::get_redirect_seq_en()) begin
        `uvm_fatal("BACKEND_FRAME", "real dispatch requires LSQ commit and redirect transport workers")
    end
    memblock_backend_cycle_scheduler::get().check_topology();
    memblock_sync_pkg::backend_cycle_mode = 1;
```
中文伪代码：绑定缺失先fatal；worker缺失再fatal；随后核验已有scheduler拓扑并将原backend_cycle_mode置1。这些检查只确认静态启动合同，在任何真实服务推进前完成，不读取RM状态。

此项对应执行中补充第10项；独立责任分类、波形与方案review均PASS，详见`failure074_static_review.md`、`failure074_wave_review.md`、`failure074_proposal_review.md`。独立实现review`failure074_implementation_review.md`通过；原074 seed6112418完整重新编译复测`real074_retest_1`通过，controller0、summary/results PASS、UVM0、unknown0。UID0 frame3/sample45地址责任PASS，PBMT B故障/C成功及原phase12审计保持。最终全套以final_runner_v3的新证据验收。


### 11.12 102 专项 DTLB 输入接口适配闭包

本节对应正式plan“执行中补充第11项”。源码片段已包含第11.13章后来补入的相邻size初始化，以保持当前连续原文；54处改名与21处返回来源仍是本节所审查的第11项范围。功能特性是使已有DTLB专项的输入驱动与本轮实际编译接口一致；不改变RM公共CSR查表、提交回调、后台比较或框架控制放行。

修改前逻辑：旧fixture将请求来源写到`req_bits_isPrefetch`，而本轮实际模块已将同义输入命名为`req_bits_fromHwPrefetch`。原102 seed6112424在493.300ns初始化输入时即force失败，尚未执行交叉矩阵；完整debug重新编译仍复现相同首错。局部人工PTW返回还未明确驱动新增返回来源位，不能依赖没有有效上游返回时的寄存器值。

修改后逻辑：八份defaults各更新LD四口及PF两口共48处，两个动态文件共4处，0101/0102顶层各1处，总计12文件54处同义路径改名；七份局部defaults各为三组返回补来源0，共21处。Store没有请求预取来源位，不添加虚构输入。live defaults只改请求名，继续让原responder及真实filter产生返回来源。`pfRefresh_enable`沿用`dut_inst.sv`已初始化的确定值1；不为过测关闭该功能。

权威来源：本轮`shared_ctx_decoupled_20261124/log/*compile*`的`Parsing design file`指向`/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/RTL/XiangShan/build/rtl`。应核验其中`TLBNonBlock.sv`、`TLBNonBlock_1.sv`、`TLBNonBlock_2.sv`及`MemBlock.sv`，不得以当前worktree旧`build/rtl`链接代替。顶层`MemBlock.sv:1137/24066`和当前`dut_inst.sv:1091/3183`也是新名，所以两处顶层驱动包含在闭包中。

正确性检查：所有新路径仍为真实input，值和驱动时刻不变；没有替换LoadUnit内部合法的`isPrefetch`。原`drive()`继续先执行force，失败仍fatal，成功后将真实新路径放入`driven_paths`；`cleanup()`仍在整体reset后逐项release，不跳过旧错误。局部返回来源0只属于已经自行拥有PTW返回的初始化块，live路径零新增response force。修改发生在有限专项初始化和显式驱动阶段，不新增每拍全表扫描。

以下分文件列出全部改动。每个源码块均为当前源码连续原文；局部默认按单个模块输入初始化块拆分，动态请求按原helper分支拆分。未显示的原初始化字段和检查保持原样。

#### 11.12.1 `memblock_dtlb_0102_pipeline_vseq.sv`

修改前文字伪代码：流水beat选择L2查询分支时，用旧顶层来源路径写1，再拉高valid。修改后文字伪代码：同一分支、相同地址及命令下改用新顶层来源路径写1；原valid、节拍和后续观察不变。

抽象功能描述：该分支在原流水压力节拍中把已确定的地址和命令送入真实顶层L2查询口，结果继续由原流水观察逻辑核验。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb_0102/memblock_dtlb_0102_pipeline_vseq.sv`，函数/初始化块：`drive_beat()的l2_query分支`，行145。功能简析：输入来自当前beat的address/cmd，唯一修改为来源输入路径，valid和其它字段的原设置顺序保持。

```systemverilog
                "l2_query": begin
                    drive("top_tb.io_l2_tlb_req_req_bits_vaddr",address);
                    drive("top_tb.io_l2_tlb_req_req_bits_cmd",cmd);
                    drive("top_tb.io_l2_tlb_req_req_bits_kill",0);
                    drive("top_tb.io_l2_tlb_req_req_bits_no_translate",0);
                    drive("top_tb.io_l2_tlb_req_req_bits_fromHwPrefetch",1);
                    drive("top_tb.io_l2_tlb_req_req_valid",1);
                end
```
中文伪代码：

1. 本段承担drive_beat()的l2_query分支的真实请求输入驱动职责。
2. 进入l2_query分支后，依次驱动当前地址、命令、kill=0和no_translate=0，再将新来源字段写1，最后拉高请求valid；退出该分支后沿原drive_beat外层流程继续，不增加等待、不修改expected_cmd或remaining_addresses。
3. 子函数职责：`drive()`对给定真实输入执行force并登记新路径，失败保留原fatal；登记的路径由原`cleanup()`逐项release。本段不更改公共CSR/PTE，也不读取RM消费进度。

#### 11.12.2 `dtlb_0103_0105_input_defaults.svh`

文件职责：为LD、Store、PF三组局部模块建立确定输入，随后由原专项自行生成匹配PTW返回。修改前每个LD/PF请求使用旧来源字段；修改后使用新字段，每组局部返回增加来源0。

抽象功能描述：该初始化块在专项启动时为group0对应真实DTLB模块准备输入；同时为自行构造的PTW返回提供确定来源。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb_0103_0105/dtlb_0103_0105_input_defaults.svh`，函数/初始化块：`group0输入初始化块`，行11。功能简析：本段覆盖该组全部本次改动，保留相邻原输入赋值和顺序。

```systemverilog
    drive({unit_path,".io_requestor_0_req_bits_kill"},0);
    drive({unit_path,".io_requestor_0_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_0_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_0_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_0_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_0_req_kill"},0);
    drive({unit_path,".io_requestor_1_req_valid"},0);
    drive({unit_path,".io_requestor_1_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_1_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_1_req_bits_size"},0);
    drive({unit_path,".io_requestor_1_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_1_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_1_req_bits_kill"},0);
    drive({unit_path,".io_requestor_1_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_1_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_1_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_1_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_1_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_1_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_1_req_kill"},0);
    drive({unit_path,".io_requestor_2_req_valid"},0);
    drive({unit_path,".io_requestor_2_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_2_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_2_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_2_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_2_req_bits_size"},0);
    drive({unit_path,".io_requestor_2_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_2_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_2_req_bits_kill"},0);
    drive({unit_path,".io_requestor_2_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_2_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_2_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_2_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_2_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_2_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_2_req_kill"},0);
    drive({unit_path,".io_requestor_3_req_valid"},0);
    drive({unit_path,".io_requestor_3_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_3_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_3_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_3_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_3_req_bits_size"},0);
    drive({unit_path,".io_requestor_3_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_3_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_3_req_bits_kill"},0);
    drive({unit_path,".io_requestor_3_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_3_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_3_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_3_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_3_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_3_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_redirect_valid"},0);
    drive({unit_path,".io_redirect_bits_robIdx_flag"},0);
    drive({unit_path,".io_redirect_bits_robIdx_value"},0);
    drive({unit_path,".io_redirect_bits_level"},0);
    drive({unit_path,".io_ptw_resp_valid"},0);
    drive({unit_path,".io_ptw_resp_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_ptw_resp_bits_s2xlate"},0);
```
中文伪代码：

1. 本段承担group0输入初始化块的默认输入初始化职责。
2. 依原顺序初始化该组4个请求口：每到来源字段时，向新名字fromHwPrefetch写0，随后继续设置原no_translate及相邻输入；相邻请求cmd后的size=0是第11.13章补充的单字节基线，仍按原端口顺序设置；旧名字不再被force。请求字段之后仍先保持redirect与返回valid为0，再将本组人工返回来源明确写0，随后继续原s2xlate等返回初始化；后续匹配人工返回由原函数驱动。
3. 子函数职责：`drive()`对给定真实输入执行force并登记新路径，失败保留原fatal；登记的路径由原`cleanup()`逐项release。本段不更改公共CSR/PTE，也不读取RM消费进度。

抽象功能描述：该初始化块在专项启动时为group1对应真实DTLB模块准备输入；同时为自行构造的PTW返回提供确定来源。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb_0103_0105/dtlb_0103_0105_input_defaults.svh`，函数/初始化块：`group1输入初始化块`，行70。功能简析：本段覆盖该组全部本次改动，保留相邻原输入赋值和顺序。

```systemverilog
    drive({unit_path,".io_ptw_resp_valid"},0);
    drive({unit_path,".io_ptw_resp_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_ptw_resp_bits_s2xlate"},0);
```
中文伪代码：

1. 本段承担group1输入初始化块的默认输入初始化职责。
2. 先将本模块返回valid置0，再将新增的返回来源明确置0，然后继续初始化翻译阶段字段。Store模块没有请求来源位，因此本组只增加返回来源基线；后续原匹配返回valid拉高时沿用该确定值。
3. 子函数职责：`drive()`对给定真实输入执行force并登记新路径，失败保留原fatal；登记的路径由原`cleanup()`逐项release。本段不更改公共CSR/PTE，也不读取RM消费进度。

抽象功能描述：该初始化块在专项启动时为group2对应真实DTLB模块准备输入；同时为自行构造的PTW返回提供确定来源。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb_0103_0105/dtlb_0103_0105_input_defaults.svh`，函数/初始化块：`group2输入初始化块`，行230。功能简析：本段覆盖该组全部本次改动，保留相邻原输入赋值和顺序。

```systemverilog
    drive({unit_path,".io_requestor_0_req_bits_kill"},0);
    drive({unit_path,".io_requestor_0_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_0_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_0_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_0_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_1_req_valid"},0);
    drive({unit_path,".io_requestor_1_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_1_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_1_req_bits_kill"},0);
    drive({unit_path,".io_requestor_1_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_1_req_bits_no_translate"},0);
    drive({unit_path,".io_redirect_valid"},0);
    drive({unit_path,".io_redirect_bits_robIdx_flag"},0);
    drive({unit_path,".io_redirect_bits_robIdx_value"},0);
    drive({unit_path,".io_redirect_bits_level"},0);
    drive({unit_path,".io_ptw_resp_valid"},0);
    drive({unit_path,".io_ptw_resp_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_ptw_resp_bits_s2xlate"},0);
```
中文伪代码：

1. 本段承担group2输入初始化块的默认输入初始化职责。
2. 依原顺序初始化该组2个请求口：每到来源字段时，向新名字fromHwPrefetch写0，随后继续设置原no_translate及相邻输入；相邻请求cmd后的size=0是第11.13章补充的单字节基线，仍按原端口顺序设置；旧名字不再被force。请求字段之后仍先保持redirect与返回valid为0，再将本组人工返回来源明确写0，随后继续原s2xlate等返回初始化；后续匹配人工返回由原函数驱动。
3. 子函数职责：`drive()`对给定真实输入执行force并登记新路径，失败保留原fatal；登记的路径由原`cleanup()`逐项release。本段不更改公共CSR/PTE，也不读取RM消费进度。

#### 11.12.3 `memblock_dtlb_0101_source_vseq.sv`

修改前文字伪代码：单笔L2查询在旧来源路径写1，随后发请求并检查响应。修改后文字伪代码：同一位置写当前顶层新路径，随后继续原检查、valid撤销和两拍等待。

抽象功能描述：该helper从顶层L2查询输入发起一笔真实请求，并沿原一拍响应检查完成查询；不创建指令提交。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb_0101/memblock_dtlb_0101_source_vseq.sv`，函数/初始化块：`drive_l2_query()`，行195。功能简析：输入为读写命令选择，副作用为真实顶层请求force、响应核验及原撤销等待。

```systemverilog
    task drive_l2_query(input bit write_cmd);
        drive("top_tb.io_l2_tlb_req_req_bits_vaddr", write_cmd ? 'h80005000 : 'h80004000);
        drive("top_tb.io_l2_tlb_req_req_bits_cmd", write_cmd);
        drive("top_tb.io_l2_tlb_req_req_bits_kill", 0);
        drive("top_tb.io_l2_tlb_req_req_bits_fromHwPrefetch", 1);
        drive("top_tb.io_l2_tlb_req_req_bits_no_translate", 0);
        drive("top_tb.io_l2_tlb_req_req_valid", 1);
        check_response("inner_dtlb_prefetch_tlb_prefetch", 1, write_cmd, -1,
                       write_cmd ? 50'h80005000 : 50'h80004000);
        drive("top_tb.io_l2_tlb_req_req_valid", 0);
        cycles(2);
    endtask
```
中文伪代码：

1. 本段承担drive_l2_query()的真实请求输入驱动职责。
2. 先按write_cmd选择地址，再依次驱动命令、kill=0、新来源字段=1及no_translate=0；最后拉高valid。调用check_response按原预取DTLB第1口核验命令、地址和响应；检查结束后撤销valid，cycles(2)沿真实时钟等待两拍。check_response保留原错误判定与计数，cycles不提供RM许可。
3. 子函数职责：`drive()`对给定真实输入执行force并登记新路径，失败保留原fatal；登记的路径由原`cleanup()`逐项release。本段不更改公共CSR/PTE，也不读取RM消费进度。

#### 11.12.4 `dtlb_0306_0307_input_defaults.svh`

文件职责：为LD、Store、PF三组局部模块建立确定输入，随后由原专项自行生成匹配PTW返回。修改前每个LD/PF请求使用旧来源字段；修改后使用新字段，每组局部返回增加来源0。

抽象功能描述：该初始化块在专项启动时为group0对应真实DTLB模块准备输入；同时为自行构造的PTW返回提供确定来源。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0306-0307/dtlb_0306_0307_input_defaults.svh`，函数/初始化块：`group0输入初始化块`，行45。功能简析：本段覆盖该组全部本次改动，保留相邻原输入赋值和顺序。

```systemverilog
    drive({unit_path,".io_requestor_0_req_bits_kill"},0);
    drive({unit_path,".io_requestor_0_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_0_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_0_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_0_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_0_req_kill"},0);
    drive({unit_path,".io_requestor_1_req_valid"},0);
    drive({unit_path,".io_requestor_1_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_1_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_1_req_bits_size"},0);
    drive({unit_path,".io_requestor_1_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_1_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_1_req_bits_kill"},0);
    drive({unit_path,".io_requestor_1_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_1_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_1_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_1_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_1_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_1_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_1_req_kill"},0);
    drive({unit_path,".io_requestor_2_req_valid"},0);
    drive({unit_path,".io_requestor_2_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_2_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_2_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_2_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_2_req_bits_size"},0);
    drive({unit_path,".io_requestor_2_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_2_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_2_req_bits_kill"},0);
    drive({unit_path,".io_requestor_2_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_2_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_2_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_2_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_2_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_2_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_2_req_kill"},0);
    drive({unit_path,".io_requestor_3_req_valid"},0);
    drive({unit_path,".io_requestor_3_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_3_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_3_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_3_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_3_req_bits_size"},0);
    drive({unit_path,".io_requestor_3_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_3_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_3_req_bits_kill"},0);
    drive({unit_path,".io_requestor_3_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_3_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_3_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_3_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_3_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_3_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_redirect_valid"},0);
    drive({unit_path,".io_redirect_bits_robIdx_flag"},0);
    drive({unit_path,".io_redirect_bits_robIdx_value"},0);
    drive({unit_path,".io_redirect_bits_level"},0);
    drive({unit_path,".io_ptw_resp_valid"},0);
    drive({unit_path,".io_ptw_resp_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_ptw_resp_bits_s2xlate"},0);
```
中文伪代码：

1. 本段承担group0输入初始化块的默认输入初始化职责。
2. 依原顺序初始化该组4个请求口：每到来源字段时，向新名字fromHwPrefetch写0，随后继续设置原no_translate及相邻输入；相邻请求cmd后的size=0是第11.13章补充的单字节基线，仍按原端口顺序设置；旧名字不再被force。请求字段之后仍先保持redirect与返回valid为0，再将本组人工返回来源明确写0，随后继续原s2xlate等返回初始化；后续匹配人工返回由原函数驱动。
3. 子函数职责：`drive()`对给定真实输入执行force并登记新路径，失败保留原fatal；登记的路径由原`cleanup()`逐项release。本段不更改公共CSR/PTE，也不读取RM消费进度。

抽象功能描述：该初始化块在专项启动时为group1对应真实DTLB模块准备输入；同时为自行构造的PTW返回提供确定来源。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0306-0307/dtlb_0306_0307_input_defaults.svh`，函数/初始化块：`group1输入初始化块`，行104。功能简析：本段覆盖该组全部本次改动，保留相邻原输入赋值和顺序。

```systemverilog
    drive({unit_path,".io_ptw_resp_valid"},0);
    drive({unit_path,".io_ptw_resp_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_ptw_resp_bits_s2xlate"},0);
```
中文伪代码：

1. 本段承担group1输入初始化块的默认输入初始化职责。
2. 先将本模块返回valid置0，再将新增的返回来源明确置0，然后继续初始化翻译阶段字段。Store模块没有请求来源位，因此本组只增加返回来源基线；后续原匹配返回valid拉高时沿用该确定值。
3. 子函数职责：`drive()`对给定真实输入执行force并登记新路径，失败保留原fatal；登记的路径由原`cleanup()`逐项release。本段不更改公共CSR/PTE，也不读取RM消费进度。

抽象功能描述：该初始化块在专项启动时为group2对应真实DTLB模块准备输入；同时为自行构造的PTW返回提供确定来源。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0306-0307/dtlb_0306_0307_input_defaults.svh`，函数/初始化块：`group2输入初始化块`，行334。功能简析：本段覆盖该组全部本次改动，保留相邻原输入赋值和顺序。

```systemverilog
    drive({unit_path,".io_requestor_0_req_bits_kill"},0);
    drive({unit_path,".io_requestor_0_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_0_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_0_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_0_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_1_req_valid"},0);
    drive({unit_path,".io_requestor_1_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_1_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_1_req_bits_kill"},0);
    drive({unit_path,".io_requestor_1_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_1_req_bits_no_translate"},0);
    drive({unit_path,".io_redirect_valid"},0);
    drive({unit_path,".io_redirect_bits_robIdx_flag"},0);
    drive({unit_path,".io_redirect_bits_robIdx_value"},0);
    drive({unit_path,".io_redirect_bits_level"},0);
    drive({unit_path,".io_ptw_resp_valid"},0);
    drive({unit_path,".io_ptw_resp_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_ptw_resp_bits_s2xlate"},0);
```
中文伪代码：

1. 本段承担group2输入初始化块的默认输入初始化职责。
2. 依原顺序初始化该组2个请求口：每到来源字段时，向新名字fromHwPrefetch写0，随后继续设置原no_translate及相邻输入；相邻请求cmd后的size=0是第11.13章补充的单字节基线，仍按原端口顺序设置；旧名字不再被force。请求字段之后仍先保持redirect与返回valid为0，再将本组人工返回来源明确写0，随后继续原s2xlate等返回初始化；后续匹配人工返回由原函数驱动。
3. 子函数职责：`drive()`对给定真实输入执行force并登记新路径，失败保留原fatal；登记的路径由原`cleanup()`逐项release。本段不更改公共CSR/PTE，也不读取RM消费进度。

#### 11.12.5 `dtlb_0201_0204_input_defaults.svh`

文件职责：为LD、Store、PF三组局部模块建立确定输入，随后由原专项自行生成匹配PTW返回。修改前每个LD/PF请求使用旧来源字段；修改后使用新字段，每组局部返回增加来源0。

抽象功能描述：该初始化块在专项启动时为group0对应真实DTLB模块准备输入；同时为自行构造的PTW返回提供确定来源。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0201-0204/dtlb_0201_0204_input_defaults.svh`，函数/初始化块：`group0输入初始化块`，行45。功能简析：本段覆盖该组全部本次改动，保留相邻原输入赋值和顺序。

```systemverilog
    drive({unit_path,".io_requestor_0_req_bits_kill"},0);
    drive({unit_path,".io_requestor_0_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_0_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_0_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_0_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_0_req_kill"},0);
    drive({unit_path,".io_requestor_1_req_valid"},0);
    drive({unit_path,".io_requestor_1_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_1_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_1_req_bits_size"},0);
    drive({unit_path,".io_requestor_1_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_1_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_1_req_bits_kill"},0);
    drive({unit_path,".io_requestor_1_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_1_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_1_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_1_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_1_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_1_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_1_req_kill"},0);
    drive({unit_path,".io_requestor_2_req_valid"},0);
    drive({unit_path,".io_requestor_2_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_2_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_2_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_2_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_2_req_bits_size"},0);
    drive({unit_path,".io_requestor_2_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_2_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_2_req_bits_kill"},0);
    drive({unit_path,".io_requestor_2_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_2_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_2_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_2_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_2_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_2_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_2_req_kill"},0);
    drive({unit_path,".io_requestor_3_req_valid"},0);
    drive({unit_path,".io_requestor_3_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_3_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_3_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_3_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_3_req_bits_size"},0);
    drive({unit_path,".io_requestor_3_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_3_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_3_req_bits_kill"},0);
    drive({unit_path,".io_requestor_3_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_3_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_3_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_3_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_3_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_3_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_redirect_valid"},0);
    drive({unit_path,".io_redirect_bits_robIdx_flag"},0);
    drive({unit_path,".io_redirect_bits_robIdx_value"},0);
    drive({unit_path,".io_redirect_bits_level"},0);
    drive({unit_path,".io_ptw_resp_valid"},0);
    drive({unit_path,".io_ptw_resp_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_ptw_resp_bits_s2xlate"},0);
```
中文伪代码：

1. 本段承担group0输入初始化块的默认输入初始化职责。
2. 依原顺序初始化该组4个请求口：每到来源字段时，向新名字fromHwPrefetch写0，随后继续设置原no_translate及相邻输入；相邻请求cmd后的size=0是第11.13章补充的单字节基线，仍按原端口顺序设置；旧名字不再被force。请求字段之后仍先保持redirect与返回valid为0，再将本组人工返回来源明确写0，随后继续原s2xlate等返回初始化；后续匹配人工返回由原函数驱动。
3. 子函数职责：`drive()`对给定真实输入执行force并登记新路径，失败保留原fatal；登记的路径由原`cleanup()`逐项release。本段不更改公共CSR/PTE，也不读取RM消费进度。

抽象功能描述：该初始化块在专项启动时为group1对应真实DTLB模块准备输入；同时为自行构造的PTW返回提供确定来源。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0201-0204/dtlb_0201_0204_input_defaults.svh`，函数/初始化块：`group1输入初始化块`，行104。功能简析：本段覆盖该组全部本次改动，保留相邻原输入赋值和顺序。

```systemverilog
    drive({unit_path,".io_ptw_resp_valid"},0);
    drive({unit_path,".io_ptw_resp_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_ptw_resp_bits_s2xlate"},0);
```
中文伪代码：

1. 本段承担group1输入初始化块的默认输入初始化职责。
2. 先将本模块返回valid置0，再将新增的返回来源明确置0，然后继续初始化翻译阶段字段。Store模块没有请求来源位，因此本组只增加返回来源基线；后续原匹配返回valid拉高时沿用该确定值。
3. 子函数职责：`drive()`对给定真实输入执行force并登记新路径，失败保留原fatal；登记的路径由原`cleanup()`逐项release。本段不更改公共CSR/PTE，也不读取RM消费进度。

抽象功能描述：该初始化块在专项启动时为group2对应真实DTLB模块准备输入；同时为自行构造的PTW返回提供确定来源。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0201-0204/dtlb_0201_0204_input_defaults.svh`，函数/初始化块：`group2输入初始化块`，行334。功能简析：本段覆盖该组全部本次改动，保留相邻原输入赋值和顺序。

```systemverilog
    drive({unit_path,".io_requestor_0_req_bits_kill"},0);
    drive({unit_path,".io_requestor_0_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_0_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_0_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_0_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_1_req_valid"},0);
    drive({unit_path,".io_requestor_1_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_1_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_1_req_bits_kill"},0);
    drive({unit_path,".io_requestor_1_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_1_req_bits_no_translate"},0);
    drive({unit_path,".io_redirect_valid"},0);
    drive({unit_path,".io_redirect_bits_robIdx_flag"},0);
    drive({unit_path,".io_redirect_bits_robIdx_value"},0);
    drive({unit_path,".io_redirect_bits_level"},0);
    drive({unit_path,".io_ptw_resp_valid"},0);
    drive({unit_path,".io_ptw_resp_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_ptw_resp_bits_s2xlate"},0);
```
中文伪代码：

1. 本段承担group2输入初始化块的默认输入初始化职责。
2. 依原顺序初始化该组2个请求口：每到来源字段时，向新名字fromHwPrefetch写0，随后继续设置原no_translate及相邻输入；相邻请求cmd后的size=0是第11.13章补充的单字节基线，仍按原端口顺序设置；旧名字不再被force。请求字段之后仍先保持redirect与返回valid为0，再将本组人工返回来源明确写0，随后继续原s2xlate等返回初始化；后续匹配人工返回由原函数驱动。
3. 子函数职责：`drive()`对给定真实输入执行force并登记新路径，失败保留原fatal；登记的路径由原`cleanup()`逐项release。本段不更改公共CSR/PTE，也不读取RM消费进度。

#### 11.12.6 `memblock_dtlb_0701_0705_vseq.sv`

修改前文字伪代码：LD variant和两口PF抑制窗口向旧来源路径写入预取属性。修改后文字伪代码：同条件、同值、同时刻使用新路径；redirect、late kill、GPF抑制和PTW/owner检查保持原合同。

抽象功能描述：该helper把本次variant转换成真实请求来源及原redirect/kill时序，让原响应检查区分合法预取和取消。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0701-0705/memblock_dtlb_0701_0705_vseq.sv`，函数/初始化块：`query07()来源及取消分支`，行59。功能简析：修改仅为LD来源输入路径；其余variant条件和等待位置保持。

```systemverilog
        if(g==0)drive($sformatf("%s.io_requestor_%0d_req_bits_fromHwPrefetch",u,p),variant==3);
        if(variant==5)redirect07(g,1,9'h010);
        @(posedge clock_vif.clk);@(negedge clock_vif.clk);
        drive($sformatf("%s.io_requestor_%0d_req_valid",u,p),0);
        if(variant==5)redirect07(g,0);
        if(variant==4)redirect07(g,1,9'h010);
        if(g==0&&p<3)drive($sformatf("%s.io_requestor_%0d_req_kill",u,p),variant==6);
```
中文伪代码：

1. 本段承担query07()来源及取消分支的真实请求输入驱动职责。
2. 仅LD组按variant是否为3设置新来源位；variant5先发送原redirect，然后跨posedge到negedge撤销请求valid并撤销该redirect。variant4在此时发送原redirect；LD前3口继续按variant6设置late kill，随后等原响应采样沿。redirect07只驱动原取消输入，未增加RM条件。
3. 子函数职责：`drive()`对给定真实输入执行force并登记新路径，失败保留原fatal；登记的路径由原`cleanup()`逐项release。本段不更改公共CSR/PTE，也不读取RM消费进度。

抽象功能描述：该函数以两路真实PF请求核验既有GPF命中时的GPA续查抑制，沿原检查观察实际行为。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0701-0705/memblock_dtlb_0701_0705_vseq.sv`，函数/初始化块：`pf_suppression07()请求循环`，行240。功能简析：新来源名字用于两个PF端口，既有GPF、PTW、owner检查均保留。

```systemverilog
            target_request(2,p,50'h80000000,0,0,0);drive($sformatf("%s.io_requestor_%0d_req_bits_fromHwPrefetch",u,p),1);
            @(posedge clock_vif.clk);@(negedge clock_vif.clk);drive($sformatf("%s.io_requestor_%0d_req_valid",u,p),0);
            @(posedge clock_vif.clk);expect07("PF_GPF_HIT",$sformatf("%s._entries_io_r_resp_%0d_bits_hit",u,p),1,1);
            if(actual_exception($sformatf("%s.io_requestor_%0d_resp",u,p))!==6'h04)`uvm_error("DTLB07_PF_GPF","missing genuine prefetch GPF")
            expect07("PF_SUPPRESS",{u,".need_gpa_wire"},1,0);expect07("PF_NO_PTW",$sformatf("%s.io_ptw_req_%0d_valid",u,p),1,0);
            @(negedge clock_vif.clk);expect07("PF_NO_OWNER",{u,".need_gpa"},1,0);requests_07++;
```
中文伪代码：

1. 本段承担pf_suppression07()请求循环的真实请求输入驱动职责。
2. 每个PF端口先由target_request构造原地址请求并将新来源位置1，跨原采样沿后撤销valid；下一采样沿必须命中真实表项且异常仍为原GPF。随后要求need_gpa_wire和PTW valid均为0，再在原negedge确认没有owner并增加requests_07。expect07读取真实信号并执行原比较；actual_exception取得原异常位，不生成期望页表。
3. 子函数职责：`drive()`对给定真实输入执行force并登记新路径，失败保留原fatal；登记的路径由原`cleanup()`逐项release。本段不更改公共CSR/PTE，也不读取RM消费进度。

#### 11.12.7 `dtlb_0401_0402_input_defaults.svh`

文件职责：为LD、Store、PF三组局部模块建立确定输入，随后由原专项自行生成匹配PTW返回。修改前每个LD/PF请求使用旧来源字段；修改后使用新字段，每组局部返回增加来源0。

抽象功能描述：该初始化块在专项启动时为group0对应真实DTLB模块准备输入；同时为自行构造的PTW返回提供确定来源。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0401-0402/dtlb_0401_0402_input_defaults.svh`，函数/初始化块：`group0输入初始化块`，行45。功能简析：本段覆盖该组全部本次改动，保留相邻原输入赋值和顺序。

```systemverilog
    drive({unit_path,".io_requestor_0_req_bits_kill"},0);
    drive({unit_path,".io_requestor_0_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_0_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_0_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_0_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_0_req_kill"},0);
    drive({unit_path,".io_requestor_1_req_valid"},0);
    drive({unit_path,".io_requestor_1_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_1_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_1_req_bits_size"},0);
    drive({unit_path,".io_requestor_1_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_1_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_1_req_bits_kill"},0);
    drive({unit_path,".io_requestor_1_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_1_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_1_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_1_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_1_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_1_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_1_req_kill"},0);
    drive({unit_path,".io_requestor_2_req_valid"},0);
    drive({unit_path,".io_requestor_2_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_2_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_2_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_2_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_2_req_bits_size"},0);
    drive({unit_path,".io_requestor_2_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_2_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_2_req_bits_kill"},0);
    drive({unit_path,".io_requestor_2_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_2_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_2_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_2_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_2_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_2_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_2_req_kill"},0);
    drive({unit_path,".io_requestor_3_req_valid"},0);
    drive({unit_path,".io_requestor_3_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_3_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_3_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_3_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_3_req_bits_size"},0);
    drive({unit_path,".io_requestor_3_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_3_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_3_req_bits_kill"},0);
    drive({unit_path,".io_requestor_3_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_3_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_3_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_3_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_3_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_3_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_redirect_valid"},0);
    drive({unit_path,".io_redirect_bits_robIdx_flag"},0);
    drive({unit_path,".io_redirect_bits_robIdx_value"},0);
    drive({unit_path,".io_redirect_bits_level"},0);
    drive({unit_path,".io_ptw_resp_valid"},0);
    drive({unit_path,".io_ptw_resp_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_ptw_resp_bits_s2xlate"},0);
```
中文伪代码：

1. 本段承担group0输入初始化块的默认输入初始化职责。
2. 依原顺序初始化该组4个请求口：每到来源字段时，向新名字fromHwPrefetch写0，随后继续设置原no_translate及相邻输入；相邻请求cmd后的size=0是第11.13章补充的单字节基线，仍按原端口顺序设置；旧名字不再被force。请求字段之后仍先保持redirect与返回valid为0，再将本组人工返回来源明确写0，随后继续原s2xlate等返回初始化；后续匹配人工返回由原函数驱动。
3. 子函数职责：`drive()`对给定真实输入执行force并登记新路径，失败保留原fatal；登记的路径由原`cleanup()`逐项release。本段不更改公共CSR/PTE，也不读取RM消费进度。

抽象功能描述：该初始化块在专项启动时为group1对应真实DTLB模块准备输入；同时为自行构造的PTW返回提供确定来源。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0401-0402/dtlb_0401_0402_input_defaults.svh`，函数/初始化块：`group1输入初始化块`，行104。功能简析：本段覆盖该组全部本次改动，保留相邻原输入赋值和顺序。

```systemverilog
    drive({unit_path,".io_ptw_resp_valid"},0);
    drive({unit_path,".io_ptw_resp_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_ptw_resp_bits_s2xlate"},0);
```
中文伪代码：

1. 本段承担group1输入初始化块的默认输入初始化职责。
2. 先将本模块返回valid置0，再将新增的返回来源明确置0，然后继续初始化翻译阶段字段。Store模块没有请求来源位，因此本组只增加返回来源基线；后续原匹配返回valid拉高时沿用该确定值。
3. 子函数职责：`drive()`对给定真实输入执行force并登记新路径，失败保留原fatal；登记的路径由原`cleanup()`逐项release。本段不更改公共CSR/PTE，也不读取RM消费进度。

抽象功能描述：该初始化块在专项启动时为group2对应真实DTLB模块准备输入；同时为自行构造的PTW返回提供确定来源。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0401-0402/dtlb_0401_0402_input_defaults.svh`，函数/初始化块：`group2输入初始化块`，行334。功能简析：本段覆盖该组全部本次改动，保留相邻原输入赋值和顺序。

```systemverilog
    drive({unit_path,".io_requestor_0_req_bits_kill"},0);
    drive({unit_path,".io_requestor_0_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_0_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_0_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_0_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_1_req_valid"},0);
    drive({unit_path,".io_requestor_1_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_1_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_1_req_bits_kill"},0);
    drive({unit_path,".io_requestor_1_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_1_req_bits_no_translate"},0);
    drive({unit_path,".io_redirect_valid"},0);
    drive({unit_path,".io_redirect_bits_robIdx_flag"},0);
    drive({unit_path,".io_redirect_bits_robIdx_value"},0);
    drive({unit_path,".io_redirect_bits_level"},0);
    drive({unit_path,".io_ptw_resp_valid"},0);
    drive({unit_path,".io_ptw_resp_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_ptw_resp_bits_s2xlate"},0);
```
中文伪代码：

1. 本段承担group2输入初始化块的默认输入初始化职责。
2. 依原顺序初始化该组2个请求口：每到来源字段时，向新名字fromHwPrefetch写0，随后继续设置原no_translate及相邻输入；相邻请求cmd后的size=0是第11.13章补充的单字节基线，仍按原端口顺序设置；旧名字不再被force。请求字段之后仍先保持redirect与返回valid为0，再将本组人工返回来源明确写0，随后继续原s2xlate等返回初始化；后续匹配人工返回由原函数驱动。
3. 子函数职责：`drive()`对给定真实输入执行force并登记新路径，失败保留原fatal；登记的路径由原`cleanup()`逐项release。本段不更改公共CSR/PTE，也不读取RM消费进度。

#### 11.12.8 `dtlb_0301_0305_input_defaults.svh`

文件职责：为LD、Store、PF三组局部模块建立确定输入，随后由原专项自行生成匹配PTW返回。修改前每个LD/PF请求使用旧来源字段；修改后使用新字段，每组局部返回增加来源0。

抽象功能描述：该初始化块在专项启动时为group0对应真实DTLB模块准备输入；同时为自行构造的PTW返回提供确定来源。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0301-0305/dtlb_0301_0305_input_defaults.svh`，函数/初始化块：`group0输入初始化块`，行45。功能简析：本段覆盖该组全部本次改动，保留相邻原输入赋值和顺序。

```systemverilog
    drive({unit_path,".io_requestor_0_req_bits_kill"},0);
    drive({unit_path,".io_requestor_0_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_0_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_0_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_0_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_0_req_kill"},0);
    drive({unit_path,".io_requestor_1_req_valid"},0);
    drive({unit_path,".io_requestor_1_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_1_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_1_req_bits_size"},0);
    drive({unit_path,".io_requestor_1_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_1_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_1_req_bits_kill"},0);
    drive({unit_path,".io_requestor_1_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_1_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_1_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_1_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_1_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_1_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_1_req_kill"},0);
    drive({unit_path,".io_requestor_2_req_valid"},0);
    drive({unit_path,".io_requestor_2_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_2_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_2_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_2_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_2_req_bits_size"},0);
    drive({unit_path,".io_requestor_2_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_2_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_2_req_bits_kill"},0);
    drive({unit_path,".io_requestor_2_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_2_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_2_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_2_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_2_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_2_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_2_req_kill"},0);
    drive({unit_path,".io_requestor_3_req_valid"},0);
    drive({unit_path,".io_requestor_3_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_3_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_3_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_3_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_3_req_bits_size"},0);
    drive({unit_path,".io_requestor_3_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_3_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_3_req_bits_kill"},0);
    drive({unit_path,".io_requestor_3_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_3_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_3_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_3_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_3_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_3_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_redirect_valid"},0);
    drive({unit_path,".io_redirect_bits_robIdx_flag"},0);
    drive({unit_path,".io_redirect_bits_robIdx_value"},0);
    drive({unit_path,".io_redirect_bits_level"},0);
    drive({unit_path,".io_ptw_resp_valid"},0);
    drive({unit_path,".io_ptw_resp_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_ptw_resp_bits_s2xlate"},0);
```
中文伪代码：

1. 本段承担group0输入初始化块的默认输入初始化职责。
2. 依原顺序初始化该组4个请求口：每到来源字段时，向新名字fromHwPrefetch写0，随后继续设置原no_translate及相邻输入；相邻请求cmd后的size=0是第11.13章补充的单字节基线，仍按原端口顺序设置；旧名字不再被force。请求字段之后仍先保持redirect与返回valid为0，再将本组人工返回来源明确写0，随后继续原s2xlate等返回初始化；后续匹配人工返回由原函数驱动。
3. 子函数职责：`drive()`对给定真实输入执行force并登记新路径，失败保留原fatal；登记的路径由原`cleanup()`逐项release。本段不更改公共CSR/PTE，也不读取RM消费进度。

抽象功能描述：该初始化块在专项启动时为group1对应真实DTLB模块准备输入；同时为自行构造的PTW返回提供确定来源。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0301-0305/dtlb_0301_0305_input_defaults.svh`，函数/初始化块：`group1输入初始化块`，行104。功能简析：本段覆盖该组全部本次改动，保留相邻原输入赋值和顺序。

```systemverilog
    drive({unit_path,".io_ptw_resp_valid"},0);
    drive({unit_path,".io_ptw_resp_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_ptw_resp_bits_s2xlate"},0);
```
中文伪代码：

1. 本段承担group1输入初始化块的默认输入初始化职责。
2. 先将本模块返回valid置0，再将新增的返回来源明确置0，然后继续初始化翻译阶段字段。Store模块没有请求来源位，因此本组只增加返回来源基线；后续原匹配返回valid拉高时沿用该确定值。
3. 子函数职责：`drive()`对给定真实输入执行force并登记新路径，失败保留原fatal；登记的路径由原`cleanup()`逐项release。本段不更改公共CSR/PTE，也不读取RM消费进度。

抽象功能描述：该初始化块在专项启动时为group2对应真实DTLB模块准备输入；同时为自行构造的PTW返回提供确定来源。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0301-0305/dtlb_0301_0305_input_defaults.svh`，函数/初始化块：`group2输入初始化块`，行334。功能简析：本段覆盖该组全部本次改动，保留相邻原输入赋值和顺序。

```systemverilog
    drive({unit_path,".io_requestor_0_req_bits_kill"},0);
    drive({unit_path,".io_requestor_0_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_0_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_0_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_0_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_1_req_valid"},0);
    drive({unit_path,".io_requestor_1_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_1_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_1_req_bits_kill"},0);
    drive({unit_path,".io_requestor_1_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_1_req_bits_no_translate"},0);
    drive({unit_path,".io_redirect_valid"},0);
    drive({unit_path,".io_redirect_bits_robIdx_flag"},0);
    drive({unit_path,".io_redirect_bits_robIdx_value"},0);
    drive({unit_path,".io_redirect_bits_level"},0);
    drive({unit_path,".io_ptw_resp_valid"},0);
    drive({unit_path,".io_ptw_resp_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_ptw_resp_bits_s2xlate"},0);
```
中文伪代码：

1. 本段承担group2输入初始化块的默认输入初始化职责。
2. 依原顺序初始化该组2个请求口：每到来源字段时，向新名字fromHwPrefetch写0，随后继续设置原no_translate及相邻输入；相邻请求cmd后的size=0是第11.13章补充的单字节基线，仍按原端口顺序设置；旧名字不再被force。请求字段之后仍先保持redirect与返回valid为0，再将本组人工返回来源明确写0，随后继续原s2xlate等返回初始化；后续匹配人工返回由原函数驱动。
3. 子函数职责：`drive()`对给定真实输入执行force并登记新路径，失败保留原fatal；登记的路径由原`cleanup()`逐项release。本段不更改公共CSR/PTE，也不读取RM消费进度。

#### 11.12.9 `dtlb_0403_0407_input_defaults.svh`

文件职责：为LD、Store、PF三组局部模块建立确定输入，随后由原专项自行生成匹配PTW返回。修改前每个LD/PF请求使用旧来源字段；修改后使用新字段，每组局部返回增加来源0。

抽象功能描述：该初始化块在专项启动时为group0对应真实DTLB模块准备输入；同时为自行构造的PTW返回提供确定来源。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0403-0407/dtlb_0403_0407_input_defaults.svh`，函数/初始化块：`group0输入初始化块`，行45。功能简析：本段覆盖该组全部本次改动，保留相邻原输入赋值和顺序。

```systemverilog
    drive({unit_path,".io_requestor_0_req_bits_kill"},0);
    drive({unit_path,".io_requestor_0_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_0_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_0_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_0_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_0_req_kill"},0);
    drive({unit_path,".io_requestor_1_req_valid"},0);
    drive({unit_path,".io_requestor_1_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_1_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_1_req_bits_size"},0);
    drive({unit_path,".io_requestor_1_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_1_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_1_req_bits_kill"},0);
    drive({unit_path,".io_requestor_1_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_1_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_1_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_1_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_1_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_1_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_1_req_kill"},0);
    drive({unit_path,".io_requestor_2_req_valid"},0);
    drive({unit_path,".io_requestor_2_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_2_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_2_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_2_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_2_req_bits_size"},0);
    drive({unit_path,".io_requestor_2_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_2_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_2_req_bits_kill"},0);
    drive({unit_path,".io_requestor_2_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_2_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_2_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_2_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_2_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_2_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_2_req_kill"},0);
    drive({unit_path,".io_requestor_3_req_valid"},0);
    drive({unit_path,".io_requestor_3_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_3_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_3_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_3_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_3_req_bits_size"},0);
    drive({unit_path,".io_requestor_3_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_3_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_3_req_bits_kill"},0);
    drive({unit_path,".io_requestor_3_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_3_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_3_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_3_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_3_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_3_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_redirect_valid"},0);
    drive({unit_path,".io_redirect_bits_robIdx_flag"},0);
    drive({unit_path,".io_redirect_bits_robIdx_value"},0);
    drive({unit_path,".io_redirect_bits_level"},0);
    drive({unit_path,".io_ptw_resp_valid"},0);
    drive({unit_path,".io_ptw_resp_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_ptw_resp_bits_s2xlate"},0);
```
中文伪代码：

1. 本段承担group0输入初始化块的默认输入初始化职责。
2. 依原顺序初始化该组4个请求口：每到来源字段时，向新名字fromHwPrefetch写0，随后继续设置原no_translate及相邻输入；相邻请求cmd后的size=0是第11.13章补充的单字节基线，仍按原端口顺序设置；旧名字不再被force。请求字段之后仍先保持redirect与返回valid为0，再将本组人工返回来源明确写0，随后继续原s2xlate等返回初始化；后续匹配人工返回由原函数驱动。
3. 子函数职责：`drive()`对给定真实输入执行force并登记新路径，失败保留原fatal；登记的路径由原`cleanup()`逐项release。本段不更改公共CSR/PTE，也不读取RM消费进度。

抽象功能描述：该初始化块在专项启动时为group1对应真实DTLB模块准备输入；同时为自行构造的PTW返回提供确定来源。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0403-0407/dtlb_0403_0407_input_defaults.svh`，函数/初始化块：`group1输入初始化块`，行104。功能简析：本段覆盖该组全部本次改动，保留相邻原输入赋值和顺序。

```systemverilog
    drive({unit_path,".io_ptw_resp_valid"},0);
    drive({unit_path,".io_ptw_resp_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_ptw_resp_bits_s2xlate"},0);
```
中文伪代码：

1. 本段承担group1输入初始化块的默认输入初始化职责。
2. 先将本模块返回valid置0，再将新增的返回来源明确置0，然后继续初始化翻译阶段字段。Store模块没有请求来源位，因此本组只增加返回来源基线；后续原匹配返回valid拉高时沿用该确定值。
3. 子函数职责：`drive()`对给定真实输入执行force并登记新路径，失败保留原fatal；登记的路径由原`cleanup()`逐项release。本段不更改公共CSR/PTE，也不读取RM消费进度。

抽象功能描述：该初始化块在专项启动时为group2对应真实DTLB模块准备输入；同时为自行构造的PTW返回提供确定来源。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0403-0407/dtlb_0403_0407_input_defaults.svh`，函数/初始化块：`group2输入初始化块`，行334。功能简析：本段覆盖该组全部本次改动，保留相邻原输入赋值和顺序。

```systemverilog
    drive({unit_path,".io_requestor_0_req_bits_kill"},0);
    drive({unit_path,".io_requestor_0_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_0_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_0_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_0_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_1_req_valid"},0);
    drive({unit_path,".io_requestor_1_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_1_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_1_req_bits_kill"},0);
    drive({unit_path,".io_requestor_1_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_1_req_bits_no_translate"},0);
    drive({unit_path,".io_redirect_valid"},0);
    drive({unit_path,".io_redirect_bits_robIdx_flag"},0);
    drive({unit_path,".io_redirect_bits_robIdx_value"},0);
    drive({unit_path,".io_redirect_bits_level"},0);
    drive({unit_path,".io_ptw_resp_valid"},0);
    drive({unit_path,".io_ptw_resp_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_ptw_resp_bits_s2xlate"},0);
```
中文伪代码：

1. 本段承担group2输入初始化块的默认输入初始化职责。
2. 依原顺序初始化该组2个请求口：每到来源字段时，向新名字fromHwPrefetch写0，随后继续设置原no_translate及相邻输入；相邻请求cmd后的size=0是第11.13章补充的单字节基线，仍按原端口顺序设置；旧名字不再被force。请求字段之后仍先保持redirect与返回valid为0，再将本组人工返回来源明确写0，随后继续原s2xlate等返回初始化；后续匹配人工返回由原函数驱动。
3. 子函数职责：`drive()`对给定真实输入执行force并登记新路径，失败保留原fatal；登记的路径由原`cleanup()`逐项release。本段不更改公共CSR/PTE，也不读取RM消费进度。

#### 11.12.10 `memblock_dtlb_0403_0407_vseq.sv`

修改前文字伪代码：PMP预取Hyper/HLVX窗口在旧请求来源位上先置1、检查后清0。修改后文字伪代码：set/clear同时改为新路径，原请求构造、时钟沿、PMP比较和窗口计数不变。

抽象功能描述：该分支在已配置映射和权限的原窗口中构造预取属性请求，核验其PMP身份、命令与地址。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0403-0407/memblock_dtlb_0403_0407_vseq.sv`，函数/初始化块：`pmp_matrix()预取Hyper/HLVX分支`，行126。功能简析：新名字只替代原set/clear的输入路径，原两个时钟沿、比较及计数不变。

```systemverilog
                    target_request(g,p,va,0,1,1);drive({q,"_bits_fromHwPrefetch"},1);
                    @(posedge clock_vif.clk);@(negedge clock_vif.clk);drive({q,"_valid"},0);
                    @(posedge clock_vif.clk);compare_result("04.07_prefetch_Hyper_HLVX",g,p,va,0,0,0,0);
                    if(read_hdl($sformatf("%s.io_pmpMode_%0d",u,p),2)!==uvm_hdl_data_t'(3)||
                       read_hdl($sformatf("%s.io_pmp_%0d_bits_cmd",u,p),3)!==uvm_hdl_data_t'(7)||
                       read_hdl($sformatf("%s.io_pmp_%0d_bits_addr",u,p),48)!==uvm_hdl_data_t'(pa))
                        `uvm_error("DTLB0407_PMP","prefetch Hyper/HLVX handoff differs")
                    @(negedge clock_vif.clk);drive({q,"_bits_fromHwPrefetch"},0);windows_new++;
```
中文伪代码：

1. 本段承担pmp_matrix()预取Hyper/HLVX分支的真实请求输入驱动职责。
2. 先由target_request构造真实hyperinst/HLVX请求，再把新来源字段置1。按原posedge/negedge顺序撤销valid，下一posedge调用compare_result比较翻译结果；随后要求PMP身份为M、命令为原预期7、地址为既定PA，任何不符仍报错。最后在negedge将同一新来源字段清0，并增加原窗口计数。target_request只写原请求，compare_result保留原严格检查。
3. 子函数职责：`drive()`对给定真实输入执行force并登记新路径，失败保留原fatal；登记的路径由原`cleanup()`逐项release。本段不更改公共CSR/PTE，也不读取RM消费进度。

#### 11.12.11 `dtlb_0501_0504_input_defaults.svh`

文件职责：为LD、Store、PF三组局部模块建立确定输入，随后由原专项自行生成匹配PTW返回。修改前每个LD/PF请求使用旧来源字段；修改后使用新字段，每组局部返回增加来源0。

抽象功能描述：该初始化块在专项启动时为group0对应真实DTLB模块准备输入；同时为自行构造的PTW返回提供确定来源。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0501-0504/dtlb_0501_0504_input_defaults.svh`，函数/初始化块：`group0输入初始化块`，行45。功能简析：本段覆盖该组全部本次改动，保留相邻原输入赋值和顺序。

```systemverilog
    drive({unit_path,".io_requestor_0_req_bits_kill"},0);
    drive({unit_path,".io_requestor_0_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_0_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_0_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_0_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_0_req_kill"},0);
    drive({unit_path,".io_requestor_1_req_valid"},0);
    drive({unit_path,".io_requestor_1_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_1_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_1_req_bits_size"},0);
    drive({unit_path,".io_requestor_1_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_1_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_1_req_bits_kill"},0);
    drive({unit_path,".io_requestor_1_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_1_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_1_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_1_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_1_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_1_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_1_req_kill"},0);
    drive({unit_path,".io_requestor_2_req_valid"},0);
    drive({unit_path,".io_requestor_2_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_2_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_2_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_2_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_2_req_bits_size"},0);
    drive({unit_path,".io_requestor_2_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_2_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_2_req_bits_kill"},0);
    drive({unit_path,".io_requestor_2_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_2_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_2_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_2_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_2_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_2_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_2_req_kill"},0);
    drive({unit_path,".io_requestor_3_req_valid"},0);
    drive({unit_path,".io_requestor_3_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_3_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_3_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_3_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_3_req_bits_size"},0);
    drive({unit_path,".io_requestor_3_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_3_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_3_req_bits_kill"},0);
    drive({unit_path,".io_requestor_3_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_3_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_3_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_3_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_3_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_3_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_redirect_valid"},0);
    drive({unit_path,".io_redirect_bits_robIdx_flag"},0);
    drive({unit_path,".io_redirect_bits_robIdx_value"},0);
    drive({unit_path,".io_redirect_bits_level"},0);
    drive({unit_path,".io_ptw_resp_valid"},0);
    drive({unit_path,".io_ptw_resp_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_ptw_resp_bits_s2xlate"},0);
```
中文伪代码：

1. 本段承担group0输入初始化块的默认输入初始化职责。
2. 依原顺序初始化该组4个请求口：每到来源字段时，向新名字fromHwPrefetch写0，随后继续设置原no_translate及相邻输入；相邻请求cmd后的size=0是第11.13章补充的单字节基线，仍按原端口顺序设置；旧名字不再被force。请求字段之后仍先保持redirect与返回valid为0，再将本组人工返回来源明确写0，随后继续原s2xlate等返回初始化；后续匹配人工返回由原函数驱动。
3. 子函数职责：`drive()`对给定真实输入执行force并登记新路径，失败保留原fatal；登记的路径由原`cleanup()`逐项release。本段不更改公共CSR/PTE，也不读取RM消费进度。

抽象功能描述：该初始化块在专项启动时为group1对应真实DTLB模块准备输入；同时为自行构造的PTW返回提供确定来源。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0501-0504/dtlb_0501_0504_input_defaults.svh`，函数/初始化块：`group1输入初始化块`，行104。功能简析：本段覆盖该组全部本次改动，保留相邻原输入赋值和顺序。

```systemverilog
    drive({unit_path,".io_ptw_resp_valid"},0);
    drive({unit_path,".io_ptw_resp_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_ptw_resp_bits_s2xlate"},0);
```
中文伪代码：

1. 本段承担group1输入初始化块的默认输入初始化职责。
2. 先将本模块返回valid置0，再将新增的返回来源明确置0，然后继续初始化翻译阶段字段。Store模块没有请求来源位，因此本组只增加返回来源基线；后续原匹配返回valid拉高时沿用该确定值。
3. 子函数职责：`drive()`对给定真实输入执行force并登记新路径，失败保留原fatal；登记的路径由原`cleanup()`逐项release。本段不更改公共CSR/PTE，也不读取RM消费进度。

抽象功能描述：该初始化块在专项启动时为group2对应真实DTLB模块准备输入；同时为自行构造的PTW返回提供确定来源。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0501-0504/dtlb_0501_0504_input_defaults.svh`，函数/初始化块：`group2输入初始化块`，行334。功能简析：本段覆盖该组全部本次改动，保留相邻原输入赋值和顺序。

```systemverilog
    drive({unit_path,".io_requestor_0_req_bits_kill"},0);
    drive({unit_path,".io_requestor_0_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_0_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_0_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_0_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_1_req_valid"},0);
    drive({unit_path,".io_requestor_1_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_1_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_1_req_bits_kill"},0);
    drive({unit_path,".io_requestor_1_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_1_req_bits_no_translate"},0);
    drive({unit_path,".io_redirect_valid"},0);
    drive({unit_path,".io_redirect_bits_robIdx_flag"},0);
    drive({unit_path,".io_redirect_bits_robIdx_value"},0);
    drive({unit_path,".io_redirect_bits_level"},0);
    drive({unit_path,".io_ptw_resp_valid"},0);
    drive({unit_path,".io_ptw_resp_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_ptw_resp_bits_s2xlate"},0);
```
中文伪代码：

1. 本段承担group2输入初始化块的默认输入初始化职责。
2. 依原顺序初始化该组2个请求口：每到来源字段时，向新名字fromHwPrefetch写0，随后继续设置原no_translate及相邻输入；相邻请求cmd后的size=0是第11.13章补充的单字节基线，仍按原端口顺序设置；旧名字不再被force。请求字段之后仍先保持redirect与返回valid为0，再将本组人工返回来源明确写0，随后继续原s2xlate等返回初始化；后续匹配人工返回由原函数驱动。
3. 子函数职责：`drive()`对给定真实输入执行force并登记新路径，失败保留原fatal；登记的路径由原`cleanup()`逐项release。本段不更改公共CSR/PTE，也不读取RM消费进度。

#### 11.12.12 `dtlb_0501_0504_live_defaults.svh`

文件职责：为live专项建立请求输入基线，PTW返回由唯一既有responder驱动。修改前每个LD/PF请求使用旧来源字段；修改后使用新字段，不新增任何返回来源force。

抽象功能描述：该初始化块在专项启动时为group0对应真实DTLB模块准备输入；只拥有请求及既有控制输入，不拥有PTW返回。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0501-0504/dtlb_0501_0504_live_defaults.svh`，函数/初始化块：`group0输入初始化块`，行38。功能简析：本段覆盖该组全部本次改动，保留相邻原输入赋值和顺序。

```systemverilog
    drive({unit_path,".io_requestor_0_req_bits_kill"},0);
    drive({unit_path,".io_requestor_0_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_0_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_0_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_0_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_0_req_kill"},0);
    drive({unit_path,".io_requestor_1_req_valid"},0);
    drive({unit_path,".io_requestor_1_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_1_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_1_req_bits_size"},0);
    drive({unit_path,".io_requestor_1_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_1_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_1_req_bits_kill"},0);
    drive({unit_path,".io_requestor_1_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_1_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_1_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_1_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_1_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_1_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_1_req_kill"},0);
    drive({unit_path,".io_requestor_2_req_valid"},0);
    drive({unit_path,".io_requestor_2_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_2_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_2_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_2_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_2_req_bits_size"},0);
    drive({unit_path,".io_requestor_2_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_2_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_2_req_bits_kill"},0);
    drive({unit_path,".io_requestor_2_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_2_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_2_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_2_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_2_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_2_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_2_req_kill"},0);
    drive({unit_path,".io_requestor_3_req_valid"},0);
    drive({unit_path,".io_requestor_3_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_3_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_3_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_3_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_3_req_bits_size"},0);
    drive({unit_path,".io_requestor_3_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_3_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_3_req_bits_kill"},0);
    drive({unit_path,".io_requestor_3_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_3_req_bits_no_translate"},0);
```
中文伪代码：

1. 本段承担group0输入初始化块的默认输入初始化职责。
2. 依原顺序初始化该组4个请求口：每到来源字段时，向新名字fromHwPrefetch写0，随后继续设置原no_translate及相邻输入；相邻请求cmd后的size=0是第11.13章补充的单字节基线，仍按原端口顺序设置；旧名字不再被force。本块不设置任何PTW返回字段；后续来源来自真实请求/filter返回，不能用局部0覆盖。
3. 子函数职责：`drive()`对给定真实输入执行force并登记新路径，失败保留原fatal；登记的路径由原`cleanup()`逐项release。本段不更改公共CSR/PTE，也不读取RM消费进度。

抽象功能描述：该初始化块在专项启动时为group2对应真实DTLB模块准备输入；只拥有请求及既有控制输入，不拥有PTW返回。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0501-0504/dtlb_0501_0504_live_defaults.svh`，函数/初始化块：`group2输入初始化块`，行189。功能简析：本段覆盖该组全部本次改动，保留相邻原输入赋值和顺序。

```systemverilog
    drive({unit_path,".io_requestor_0_req_bits_kill"},0);
    drive({unit_path,".io_requestor_0_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_0_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_0_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_0_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_1_req_valid"},0);
    drive({unit_path,".io_requestor_1_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_1_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_1_req_bits_kill"},0);
    drive({unit_path,".io_requestor_1_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_1_req_bits_no_translate"},0);
```
中文伪代码：

1. 本段承担group2输入初始化块的默认输入初始化职责。
2. 依原顺序初始化该组2个请求口：每到来源字段时，向新名字fromHwPrefetch写0，随后继续设置原no_translate及相邻输入；相邻请求cmd后的size=0是第11.13章补充的单字节基线，仍按原端口顺序设置；旧名字不再被force。本块不设置任何PTW返回字段；后续来源来自真实请求/filter返回，不能用局部0覆盖。
3. 子函数职责：`drive()`对给定真实输入执行force并登记新路径，失败保留原fatal；登记的路径由原`cleanup()`逐项release。本段不更改公共CSR/PTE，也不读取RM消费进度。

#### 11.12.13 调用关系、独立复审与运行状态

| 调用/状态 | 本次职责及边界 |
|---|---|
| 各专项`body()`或`clear_inputs()`引入defaults | 在原启动阶段初始化真实DTLB输入；局部返回与live返回继续互斥拥有 |
| `drive_l2_query/drive_beat/pmp_matrix/query07/pf_suppression07` | 原输入、原时钟与原检查保留，只定位当前同义请求字段 |
| 父类`drive()`与`cleanup()` | force失败仍fatal，成功保存新路径，整体reset后逐项release；无fallback探测 |
| 公共RM与提交通知 | 没有新增调用、状态、ready/ack或放行依赖；102首错发生在局部初始化，不归为RM或RTL功能错误 |

独立权威接口与方案复审`failure102_top_closure_review.md`为PASS；再次核验`failure102_authoritative_recheck_20261125.md`也确认最终54+21闭包。精确修改清单为临时证据`failure102_applied_changes.json`，长期修改职责和源码依据已完整写入本节。旧版“仅直接DTLB改名52处、顶层保留”的初稿不能作为当前执行范围。

原seed6112424的完整重新编译与复测目录为`real102_retest_1`；该轮消除旧路径后暴露size未知，现由第11.13章补充修复，**102最终运行仍未预签PASS**。必须实际完成原48 probes、48 refills、24 matrices及8项初始化检查，且UVM_ERROR/FATAL为0、远端未知任务为0；随后继续原专项与全回归。第11章和第13章此前的final_1/final_2结果仅证明其记录时刻的源码；新接口适配之后的整体最终结果由后续独立证据更新，不以这些历史成功代替当前验收。


### 11.13 102 请求 size 的确定基线与交叉页片段

本节为`IMPLEMENTATION_DELTA-12`，对应正式plan“执行中补充第12项”；它是回归中确认的专项输入完整性修复，不是执行前plan已有的RM功能，也不引入RM对框架控制的依赖。

功能特性：当专项绕过真实来源模块并接管DTLB请求时，也必须给访问宽度提供确定值。单地址翻译查询用size=0表示1字节；双页cross在有能力端口显式size=2表示页内4字节片段。

修改前文字伪代码：defaults初始化请求地址、命令及其它控制，却未设置实际存在的size；cross随后拉高checkfullva，真实上游未运行导致size=xxx，DTLB以未知宽度计算lastVa，格式预故障prepf继而把PF输出变X。读取异常函数保留真实四态，不能通过掩码或清0修复。

修改后文字伪代码：八份defaults按LD四口、Store两口、PF第0口的真实能力，在原cmd后增加size=0，共56行；cross_probe在原非PF1能力分支内、fullva之前覆盖size=2，共1行。PF第1口没有size/fullva输入，保持不驱动。继续原请求有效、真实响应、权限/PBMT/PA/fullva/ROB检查与全部计数。

独立波形证据：原seed6112424的`debug102_2`显示LD3从2863.300ns请求时size=xxx、EffectiveVa确定、prepf=x0，2865.800ns有效响应PF变X；PF0在4843.300ns及4845.800ns呈同样因果链。日志在后续采样沿报告X不等于collector晚采错误。具体只读取证报告为`failure102_permission_wave_review.md`，独立最小方案`failure102_size_proposal_review.md`为PASS；本节不重新分析或修改RTL。

正确性检查：56条默认0符合现有单地址参考；例如0201场景把Sv39最高合法字节视为合法起始地址，不应无依据改成8字节越界请求。cross第一片段0x90000ffc覆盖该页最后4字节，第二片段0x90001000查询后页映射；两笔fullva继续保留共同original_va，与原故障指针/ROB配对合同一致，不声称第二片段fullva变成其vaddr。其它真实consumer的16字节mask/alignedType和自然来源0101/0102的真实size不受这些局部defaults接管。

以下每文件分别给出全部新size语句所在的连续块；七份局部defaults仍自行拥有PTW返回，live defaults仍只接管请求。

#### 11.13.1 `dtlb_0103_0105_input_defaults.svh`

文件职责：在局部专项原初始化阶段为已接管请求提供完整输入。修改前七个真实size依赖未运行上游；修改后各设0，默认值只作用于本专项，后续有明确大小的请求可覆盖；原局部匹配PTW返回流程保持。

抽象功能描述：该块在原专项初始化时，为group0已接管的4个真实请求口指定单字节访问宽度；不改变翻译返回所有权。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb_0103_0105/dtlb_0103_0105_input_defaults.svh`，函数/初始化块：`group0请求初始化块`，行7。功能简析：本段提供明确的访问宽度输入，后续原地址预检查及响应比较继续使用真实DUT结果。

```systemverilog
    drive({unit_path,".io_requestor_0_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_0_req_bits_size"},0);
    drive({unit_path,".io_requestor_0_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_0_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_0_req_bits_kill"},0);
    drive({unit_path,".io_requestor_0_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_0_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_0_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_0_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_0_req_kill"},0);
    drive({unit_path,".io_requestor_1_req_valid"},0);
    drive({unit_path,".io_requestor_1_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_1_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_1_req_bits_size"},0);
    drive({unit_path,".io_requestor_1_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_1_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_1_req_bits_kill"},0);
    drive({unit_path,".io_requestor_1_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_1_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_1_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_1_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_1_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_1_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_1_req_kill"},0);
    drive({unit_path,".io_requestor_2_req_valid"},0);
    drive({unit_path,".io_requestor_2_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_2_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_2_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_2_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_2_req_bits_size"},0);
    drive({unit_path,".io_requestor_2_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_2_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_2_req_bits_kill"},0);
    drive({unit_path,".io_requestor_2_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_2_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_2_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_2_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_2_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_2_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_2_req_kill"},0);
    drive({unit_path,".io_requestor_3_req_valid"},0);
    drive({unit_path,".io_requestor_3_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_3_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_3_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_3_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_3_req_bits_size"},0);
```
中文伪代码：

1. 本段负责group0请求初始化块的访问宽度基线。
2. 按端口顺序先写原cmd，再紧接着给同一端口size写0，随后继续原相邻请求字段；对本组4个实际具备size的口分别执行。这些值使普通单地址查询的末地址等于起始地址，非法起始地址仍由原checkfullva和严格异常比较发现。
3. 子函数职责：`drive()`向声明输入force所给值，成功路径登记到原清理列表，失败仍fatal；`cleanup()`在原整体reset边界后release这些size输入。没有新增等待、公共状态扫描或RM放行条件。

抽象功能描述：该块在原专项初始化时，为group1已接管的2个真实请求口指定单字节访问宽度；不改变翻译返回所有权。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb_0103_0105/dtlb_0103_0105_input_defaults.svh`，函数/初始化块：`group1请求初始化块`，行138。功能简析：本段提供明确的访问宽度输入，后续原地址预检查及响应比较继续使用真实DUT结果。

```systemverilog
    drive({unit_path,".io_requestor_0_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_0_req_bits_size"},0);
    drive({unit_path,".io_requestor_0_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_0_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_1_req_valid"},0);
    drive({unit_path,".io_requestor_1_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_1_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_1_req_bits_size"},0);
```
中文伪代码：

1. 本段负责group1请求初始化块的访问宽度基线。
2. 按端口顺序先写原cmd，再紧接着给同一端口size写0，随后继续原相邻请求字段；对本组2个实际具备size的口分别执行。这些值使普通单地址查询的末地址等于起始地址，非法起始地址仍由原checkfullva和严格异常比较发现。
3. 子函数职责：`drive()`向声明输入force所给值，成功路径登记到原清理列表，失败仍fatal；`cleanup()`在原整体reset边界后release这些size输入。没有新增等待、公共状态扫描或RM放行条件。

抽象功能描述：该块在原专项初始化时，为group2已接管的1个真实请求口指定单字节访问宽度；不改变翻译返回所有权。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb_0103_0105/dtlb_0103_0105_input_defaults.svh`，函数/初始化块：`group2请求初始化块`，行226。功能简析：本段提供明确的访问宽度输入，后续原地址预检查及响应比较继续使用真实DUT结果。

```systemverilog
    drive({unit_path,".io_requestor_0_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_0_req_bits_size"},0);
```
中文伪代码：

1. 本段负责group2请求初始化块的访问宽度基线。
2. 按端口顺序先写原cmd，再紧接着给同一端口size写0，随后继续原相邻请求字段；对本组1个实际具备size的口分别执行。PF第1口无size字段，不添加不存在的驱动；这些值使普通单地址查询的末地址等于起始地址，非法起始地址仍由原checkfullva和严格异常比较发现。
3. 子函数职责：`drive()`向声明输入force所给值，成功路径登记到原清理列表，失败仍fatal；`cleanup()`在原整体reset边界后release这些size输入。没有新增等待、公共状态扫描或RM放行条件。

#### 11.13.2 `dtlb_0306_0307_input_defaults.svh`

文件职责：在局部专项原初始化阶段为已接管请求提供完整输入。修改前七个真实size依赖未运行上游；修改后各设0，默认值只作用于本专项，后续有明确大小的请求可覆盖；原局部匹配PTW返回流程保持。

抽象功能描述：该块在原专项初始化时，为group0已接管的4个真实请求口指定单字节访问宽度；不改变翻译返回所有权。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0306-0307/dtlb_0306_0307_input_defaults.svh`，函数/初始化块：`group0请求初始化块`，行41。功能简析：本段提供明确的访问宽度输入，后续原地址预检查及响应比较继续使用真实DUT结果。

```systemverilog
    drive({unit_path,".io_requestor_0_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_0_req_bits_size"},0);
    drive({unit_path,".io_requestor_0_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_0_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_0_req_bits_kill"},0);
    drive({unit_path,".io_requestor_0_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_0_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_0_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_0_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_0_req_kill"},0);
    drive({unit_path,".io_requestor_1_req_valid"},0);
    drive({unit_path,".io_requestor_1_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_1_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_1_req_bits_size"},0);
    drive({unit_path,".io_requestor_1_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_1_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_1_req_bits_kill"},0);
    drive({unit_path,".io_requestor_1_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_1_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_1_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_1_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_1_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_1_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_1_req_kill"},0);
    drive({unit_path,".io_requestor_2_req_valid"},0);
    drive({unit_path,".io_requestor_2_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_2_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_2_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_2_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_2_req_bits_size"},0);
    drive({unit_path,".io_requestor_2_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_2_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_2_req_bits_kill"},0);
    drive({unit_path,".io_requestor_2_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_2_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_2_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_2_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_2_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_2_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_2_req_kill"},0);
    drive({unit_path,".io_requestor_3_req_valid"},0);
    drive({unit_path,".io_requestor_3_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_3_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_3_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_3_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_3_req_bits_size"},0);
```
中文伪代码：

1. 本段负责group0请求初始化块的访问宽度基线。
2. 按端口顺序先写原cmd，再紧接着给同一端口size写0，随后继续原相邻请求字段；对本组4个实际具备size的口分别执行。这些值使普通单地址查询的末地址等于起始地址，非法起始地址仍由原checkfullva和严格异常比较发现。
3. 子函数职责：`drive()`向声明输入force所给值，成功路径登记到原清理列表，失败仍fatal；`cleanup()`在原整体reset边界后release这些size输入。没有新增等待、公共状态扫描或RM放行条件。

抽象功能描述：该块在原专项初始化时，为group1已接管的2个真实请求口指定单字节访问宽度；不改变翻译返回所有权。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0306-0307/dtlb_0306_0307_input_defaults.svh`，函数/初始化块：`group1请求初始化块`，行207。功能简析：本段提供明确的访问宽度输入，后续原地址预检查及响应比较继续使用真实DUT结果。

```systemverilog
    drive({unit_path,".io_requestor_0_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_0_req_bits_size"},0);
    drive({unit_path,".io_requestor_0_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_0_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_1_req_valid"},0);
    drive({unit_path,".io_requestor_1_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_1_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_1_req_bits_size"},0);
```
中文伪代码：

1. 本段负责group1请求初始化块的访问宽度基线。
2. 按端口顺序先写原cmd，再紧接着给同一端口size写0，随后继续原相邻请求字段；对本组2个实际具备size的口分别执行。这些值使普通单地址查询的末地址等于起始地址，非法起始地址仍由原checkfullva和严格异常比较发现。
3. 子函数职责：`drive()`向声明输入force所给值，成功路径登记到原清理列表，失败仍fatal；`cleanup()`在原整体reset边界后release这些size输入。没有新增等待、公共状态扫描或RM放行条件。

抽象功能描述：该块在原专项初始化时，为group2已接管的1个真实请求口指定单字节访问宽度；不改变翻译返回所有权。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0306-0307/dtlb_0306_0307_input_defaults.svh`，函数/初始化块：`group2请求初始化块`，行330。功能简析：本段提供明确的访问宽度输入，后续原地址预检查及响应比较继续使用真实DUT结果。

```systemverilog
    drive({unit_path,".io_requestor_0_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_0_req_bits_size"},0);
```
中文伪代码：

1. 本段负责group2请求初始化块的访问宽度基线。
2. 按端口顺序先写原cmd，再紧接着给同一端口size写0，随后继续原相邻请求字段；对本组1个实际具备size的口分别执行。PF第1口无size字段，不添加不存在的驱动；这些值使普通单地址查询的末地址等于起始地址，非法起始地址仍由原checkfullva和严格异常比较发现。
3. 子函数职责：`drive()`向声明输入force所给值，成功路径登记到原清理列表，失败仍fatal；`cleanup()`在原整体reset边界后release这些size输入。没有新增等待、公共状态扫描或RM放行条件。

#### 11.13.3 `dtlb_0201_0204_input_defaults.svh`

文件职责：在局部专项原初始化阶段为已接管请求提供完整输入。修改前七个真实size依赖未运行上游；修改后各设0，默认值只作用于本专项，后续有明确大小的请求可覆盖；原局部匹配PTW返回流程保持。

抽象功能描述：该块在原专项初始化时，为group0已接管的4个真实请求口指定单字节访问宽度；不改变翻译返回所有权。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0201-0204/dtlb_0201_0204_input_defaults.svh`，函数/初始化块：`group0请求初始化块`，行41。功能简析：本段提供明确的访问宽度输入，后续原地址预检查及响应比较继续使用真实DUT结果。

```systemverilog
    drive({unit_path,".io_requestor_0_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_0_req_bits_size"},0);
    drive({unit_path,".io_requestor_0_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_0_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_0_req_bits_kill"},0);
    drive({unit_path,".io_requestor_0_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_0_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_0_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_0_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_0_req_kill"},0);
    drive({unit_path,".io_requestor_1_req_valid"},0);
    drive({unit_path,".io_requestor_1_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_1_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_1_req_bits_size"},0);
    drive({unit_path,".io_requestor_1_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_1_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_1_req_bits_kill"},0);
    drive({unit_path,".io_requestor_1_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_1_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_1_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_1_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_1_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_1_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_1_req_kill"},0);
    drive({unit_path,".io_requestor_2_req_valid"},0);
    drive({unit_path,".io_requestor_2_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_2_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_2_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_2_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_2_req_bits_size"},0);
    drive({unit_path,".io_requestor_2_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_2_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_2_req_bits_kill"},0);
    drive({unit_path,".io_requestor_2_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_2_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_2_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_2_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_2_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_2_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_2_req_kill"},0);
    drive({unit_path,".io_requestor_3_req_valid"},0);
    drive({unit_path,".io_requestor_3_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_3_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_3_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_3_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_3_req_bits_size"},0);
```
中文伪代码：

1. 本段负责group0请求初始化块的访问宽度基线。
2. 按端口顺序先写原cmd，再紧接着给同一端口size写0，随后继续原相邻请求字段；对本组4个实际具备size的口分别执行。这些值使普通单地址查询的末地址等于起始地址，非法起始地址仍由原checkfullva和严格异常比较发现。
3. 子函数职责：`drive()`向声明输入force所给值，成功路径登记到原清理列表，失败仍fatal；`cleanup()`在原整体reset边界后release这些size输入。没有新增等待、公共状态扫描或RM放行条件。

抽象功能描述：该块在原专项初始化时，为group1已接管的2个真实请求口指定单字节访问宽度；不改变翻译返回所有权。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0201-0204/dtlb_0201_0204_input_defaults.svh`，函数/初始化块：`group1请求初始化块`，行207。功能简析：本段提供明确的访问宽度输入，后续原地址预检查及响应比较继续使用真实DUT结果。

```systemverilog
    drive({unit_path,".io_requestor_0_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_0_req_bits_size"},0);
    drive({unit_path,".io_requestor_0_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_0_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_1_req_valid"},0);
    drive({unit_path,".io_requestor_1_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_1_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_1_req_bits_size"},0);
```
中文伪代码：

1. 本段负责group1请求初始化块的访问宽度基线。
2. 按端口顺序先写原cmd，再紧接着给同一端口size写0，随后继续原相邻请求字段；对本组2个实际具备size的口分别执行。这些值使普通单地址查询的末地址等于起始地址，非法起始地址仍由原checkfullva和严格异常比较发现。
3. 子函数职责：`drive()`向声明输入force所给值，成功路径登记到原清理列表，失败仍fatal；`cleanup()`在原整体reset边界后release这些size输入。没有新增等待、公共状态扫描或RM放行条件。

抽象功能描述：该块在原专项初始化时，为group2已接管的1个真实请求口指定单字节访问宽度；不改变翻译返回所有权。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0201-0204/dtlb_0201_0204_input_defaults.svh`，函数/初始化块：`group2请求初始化块`，行330。功能简析：本段提供明确的访问宽度输入，后续原地址预检查及响应比较继续使用真实DUT结果。

```systemverilog
    drive({unit_path,".io_requestor_0_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_0_req_bits_size"},0);
```
中文伪代码：

1. 本段负责group2请求初始化块的访问宽度基线。
2. 按端口顺序先写原cmd，再紧接着给同一端口size写0，随后继续原相邻请求字段；对本组1个实际具备size的口分别执行。PF第1口无size字段，不添加不存在的驱动；这些值使普通单地址查询的末地址等于起始地址，非法起始地址仍由原checkfullva和严格异常比较发现。
3. 子函数职责：`drive()`向声明输入force所给值，成功路径登记到原清理列表，失败仍fatal；`cleanup()`在原整体reset边界后release这些size输入。没有新增等待、公共状态扫描或RM放行条件。

#### 11.13.4 `dtlb_0401_0402_input_defaults.svh`

文件职责：在局部专项原初始化阶段为已接管请求提供完整输入。修改前七个真实size依赖未运行上游；修改后各设0，默认值只作用于本专项，后续有明确大小的请求可覆盖；原局部匹配PTW返回流程保持。

抽象功能描述：该块在原专项初始化时，为group0已接管的4个真实请求口指定单字节访问宽度；不改变翻译返回所有权。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0401-0402/dtlb_0401_0402_input_defaults.svh`，函数/初始化块：`group0请求初始化块`，行41。功能简析：本段提供明确的访问宽度输入，后续原地址预检查及响应比较继续使用真实DUT结果。

```systemverilog
    drive({unit_path,".io_requestor_0_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_0_req_bits_size"},0);
    drive({unit_path,".io_requestor_0_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_0_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_0_req_bits_kill"},0);
    drive({unit_path,".io_requestor_0_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_0_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_0_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_0_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_0_req_kill"},0);
    drive({unit_path,".io_requestor_1_req_valid"},0);
    drive({unit_path,".io_requestor_1_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_1_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_1_req_bits_size"},0);
    drive({unit_path,".io_requestor_1_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_1_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_1_req_bits_kill"},0);
    drive({unit_path,".io_requestor_1_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_1_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_1_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_1_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_1_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_1_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_1_req_kill"},0);
    drive({unit_path,".io_requestor_2_req_valid"},0);
    drive({unit_path,".io_requestor_2_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_2_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_2_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_2_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_2_req_bits_size"},0);
    drive({unit_path,".io_requestor_2_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_2_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_2_req_bits_kill"},0);
    drive({unit_path,".io_requestor_2_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_2_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_2_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_2_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_2_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_2_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_2_req_kill"},0);
    drive({unit_path,".io_requestor_3_req_valid"},0);
    drive({unit_path,".io_requestor_3_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_3_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_3_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_3_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_3_req_bits_size"},0);
```
中文伪代码：

1. 本段负责group0请求初始化块的访问宽度基线。
2. 按端口顺序先写原cmd，再紧接着给同一端口size写0，随后继续原相邻请求字段；对本组4个实际具备size的口分别执行。这些值使普通单地址查询的末地址等于起始地址，非法起始地址仍由原checkfullva和严格异常比较发现。
3. 子函数职责：`drive()`向声明输入force所给值，成功路径登记到原清理列表，失败仍fatal；`cleanup()`在原整体reset边界后release这些size输入。没有新增等待、公共状态扫描或RM放行条件。

抽象功能描述：该块在原专项初始化时，为group1已接管的2个真实请求口指定单字节访问宽度；不改变翻译返回所有权。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0401-0402/dtlb_0401_0402_input_defaults.svh`，函数/初始化块：`group1请求初始化块`，行207。功能简析：本段提供明确的访问宽度输入，后续原地址预检查及响应比较继续使用真实DUT结果。

```systemverilog
    drive({unit_path,".io_requestor_0_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_0_req_bits_size"},0);
    drive({unit_path,".io_requestor_0_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_0_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_1_req_valid"},0);
    drive({unit_path,".io_requestor_1_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_1_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_1_req_bits_size"},0);
```
中文伪代码：

1. 本段负责group1请求初始化块的访问宽度基线。
2. 按端口顺序先写原cmd，再紧接着给同一端口size写0，随后继续原相邻请求字段；对本组2个实际具备size的口分别执行。这些值使普通单地址查询的末地址等于起始地址，非法起始地址仍由原checkfullva和严格异常比较发现。
3. 子函数职责：`drive()`向声明输入force所给值，成功路径登记到原清理列表，失败仍fatal；`cleanup()`在原整体reset边界后release这些size输入。没有新增等待、公共状态扫描或RM放行条件。

抽象功能描述：该块在原专项初始化时，为group2已接管的1个真实请求口指定单字节访问宽度；不改变翻译返回所有权。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0401-0402/dtlb_0401_0402_input_defaults.svh`，函数/初始化块：`group2请求初始化块`，行330。功能简析：本段提供明确的访问宽度输入，后续原地址预检查及响应比较继续使用真实DUT结果。

```systemverilog
    drive({unit_path,".io_requestor_0_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_0_req_bits_size"},0);
```
中文伪代码：

1. 本段负责group2请求初始化块的访问宽度基线。
2. 按端口顺序先写原cmd，再紧接着给同一端口size写0，随后继续原相邻请求字段；对本组1个实际具备size的口分别执行。PF第1口无size字段，不添加不存在的驱动；这些值使普通单地址查询的末地址等于起始地址，非法起始地址仍由原checkfullva和严格异常比较发现。
3. 子函数职责：`drive()`向声明输入force所给值，成功路径登记到原清理列表，失败仍fatal；`cleanup()`在原整体reset边界后release这些size输入。没有新增等待、公共状态扫描或RM放行条件。

#### 11.13.5 `dtlb_0301_0305_input_defaults.svh`

文件职责：在局部专项原初始化阶段为已接管请求提供完整输入。修改前七个真实size依赖未运行上游；修改后各设0，默认值只作用于本专项，后续有明确大小的请求可覆盖；原局部匹配PTW返回流程保持。

抽象功能描述：该块在原专项初始化时，为group0已接管的4个真实请求口指定单字节访问宽度；不改变翻译返回所有权。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0301-0305/dtlb_0301_0305_input_defaults.svh`，函数/初始化块：`group0请求初始化块`，行41。功能简析：本段提供明确的访问宽度输入，后续原地址预检查及响应比较继续使用真实DUT结果。

```systemverilog
    drive({unit_path,".io_requestor_0_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_0_req_bits_size"},0);
    drive({unit_path,".io_requestor_0_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_0_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_0_req_bits_kill"},0);
    drive({unit_path,".io_requestor_0_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_0_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_0_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_0_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_0_req_kill"},0);
    drive({unit_path,".io_requestor_1_req_valid"},0);
    drive({unit_path,".io_requestor_1_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_1_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_1_req_bits_size"},0);
    drive({unit_path,".io_requestor_1_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_1_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_1_req_bits_kill"},0);
    drive({unit_path,".io_requestor_1_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_1_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_1_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_1_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_1_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_1_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_1_req_kill"},0);
    drive({unit_path,".io_requestor_2_req_valid"},0);
    drive({unit_path,".io_requestor_2_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_2_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_2_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_2_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_2_req_bits_size"},0);
    drive({unit_path,".io_requestor_2_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_2_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_2_req_bits_kill"},0);
    drive({unit_path,".io_requestor_2_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_2_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_2_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_2_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_2_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_2_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_2_req_kill"},0);
    drive({unit_path,".io_requestor_3_req_valid"},0);
    drive({unit_path,".io_requestor_3_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_3_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_3_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_3_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_3_req_bits_size"},0);
```
中文伪代码：

1. 本段负责group0请求初始化块的访问宽度基线。
2. 按端口顺序先写原cmd，再紧接着给同一端口size写0，随后继续原相邻请求字段；对本组4个实际具备size的口分别执行。这些值使普通单地址查询的末地址等于起始地址，非法起始地址仍由原checkfullva和严格异常比较发现。
3. 子函数职责：`drive()`向声明输入force所给值，成功路径登记到原清理列表，失败仍fatal；`cleanup()`在原整体reset边界后release这些size输入。没有新增等待、公共状态扫描或RM放行条件。

抽象功能描述：该块在原专项初始化时，为group1已接管的2个真实请求口指定单字节访问宽度；不改变翻译返回所有权。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0301-0305/dtlb_0301_0305_input_defaults.svh`，函数/初始化块：`group1请求初始化块`，行207。功能简析：本段提供明确的访问宽度输入，后续原地址预检查及响应比较继续使用真实DUT结果。

```systemverilog
    drive({unit_path,".io_requestor_0_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_0_req_bits_size"},0);
    drive({unit_path,".io_requestor_0_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_0_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_1_req_valid"},0);
    drive({unit_path,".io_requestor_1_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_1_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_1_req_bits_size"},0);
```
中文伪代码：

1. 本段负责group1请求初始化块的访问宽度基线。
2. 按端口顺序先写原cmd，再紧接着给同一端口size写0，随后继续原相邻请求字段；对本组2个实际具备size的口分别执行。这些值使普通单地址查询的末地址等于起始地址，非法起始地址仍由原checkfullva和严格异常比较发现。
3. 子函数职责：`drive()`向声明输入force所给值，成功路径登记到原清理列表，失败仍fatal；`cleanup()`在原整体reset边界后release这些size输入。没有新增等待、公共状态扫描或RM放行条件。

抽象功能描述：该块在原专项初始化时，为group2已接管的1个真实请求口指定单字节访问宽度；不改变翻译返回所有权。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0301-0305/dtlb_0301_0305_input_defaults.svh`，函数/初始化块：`group2请求初始化块`，行330。功能简析：本段提供明确的访问宽度输入，后续原地址预检查及响应比较继续使用真实DUT结果。

```systemverilog
    drive({unit_path,".io_requestor_0_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_0_req_bits_size"},0);
```
中文伪代码：

1. 本段负责group2请求初始化块的访问宽度基线。
2. 按端口顺序先写原cmd，再紧接着给同一端口size写0，随后继续原相邻请求字段；对本组1个实际具备size的口分别执行。PF第1口无size字段，不添加不存在的驱动；这些值使普通单地址查询的末地址等于起始地址，非法起始地址仍由原checkfullva和严格异常比较发现。
3. 子函数职责：`drive()`向声明输入force所给值，成功路径登记到原清理列表，失败仍fatal；`cleanup()`在原整体reset边界后release这些size输入。没有新增等待、公共状态扫描或RM放行条件。

#### 11.13.6 `dtlb_0403_0407_input_defaults.svh`

文件职责：在局部专项原初始化阶段为已接管请求提供完整输入。修改前七个真实size依赖未运行上游；修改后各设0，默认值只作用于本专项，后续有明确大小的请求可覆盖；原局部匹配PTW返回流程保持。

抽象功能描述：该块在原专项初始化时，为group0已接管的4个真实请求口指定单字节访问宽度；不改变翻译返回所有权。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0403-0407/dtlb_0403_0407_input_defaults.svh`，函数/初始化块：`group0请求初始化块`，行41。功能简析：本段提供明确的访问宽度输入，后续原地址预检查及响应比较继续使用真实DUT结果。

```systemverilog
    drive({unit_path,".io_requestor_0_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_0_req_bits_size"},0);
    drive({unit_path,".io_requestor_0_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_0_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_0_req_bits_kill"},0);
    drive({unit_path,".io_requestor_0_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_0_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_0_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_0_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_0_req_kill"},0);
    drive({unit_path,".io_requestor_1_req_valid"},0);
    drive({unit_path,".io_requestor_1_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_1_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_1_req_bits_size"},0);
    drive({unit_path,".io_requestor_1_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_1_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_1_req_bits_kill"},0);
    drive({unit_path,".io_requestor_1_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_1_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_1_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_1_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_1_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_1_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_1_req_kill"},0);
    drive({unit_path,".io_requestor_2_req_valid"},0);
    drive({unit_path,".io_requestor_2_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_2_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_2_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_2_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_2_req_bits_size"},0);
    drive({unit_path,".io_requestor_2_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_2_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_2_req_bits_kill"},0);
    drive({unit_path,".io_requestor_2_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_2_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_2_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_2_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_2_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_2_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_2_req_kill"},0);
    drive({unit_path,".io_requestor_3_req_valid"},0);
    drive({unit_path,".io_requestor_3_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_3_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_3_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_3_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_3_req_bits_size"},0);
```
中文伪代码：

1. 本段负责group0请求初始化块的访问宽度基线。
2. 按端口顺序先写原cmd，再紧接着给同一端口size写0，随后继续原相邻请求字段；对本组4个实际具备size的口分别执行。这些值使普通单地址查询的末地址等于起始地址，非法起始地址仍由原checkfullva和严格异常比较发现。
3. 子函数职责：`drive()`向声明输入force所给值，成功路径登记到原清理列表，失败仍fatal；`cleanup()`在原整体reset边界后release这些size输入。没有新增等待、公共状态扫描或RM放行条件。

抽象功能描述：该块在原专项初始化时，为group1已接管的2个真实请求口指定单字节访问宽度；不改变翻译返回所有权。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0403-0407/dtlb_0403_0407_input_defaults.svh`，函数/初始化块：`group1请求初始化块`，行207。功能简析：本段提供明确的访问宽度输入，后续原地址预检查及响应比较继续使用真实DUT结果。

```systemverilog
    drive({unit_path,".io_requestor_0_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_0_req_bits_size"},0);
    drive({unit_path,".io_requestor_0_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_0_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_1_req_valid"},0);
    drive({unit_path,".io_requestor_1_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_1_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_1_req_bits_size"},0);
```
中文伪代码：

1. 本段负责group1请求初始化块的访问宽度基线。
2. 按端口顺序先写原cmd，再紧接着给同一端口size写0，随后继续原相邻请求字段；对本组2个实际具备size的口分别执行。这些值使普通单地址查询的末地址等于起始地址，非法起始地址仍由原checkfullva和严格异常比较发现。
3. 子函数职责：`drive()`向声明输入force所给值，成功路径登记到原清理列表，失败仍fatal；`cleanup()`在原整体reset边界后release这些size输入。没有新增等待、公共状态扫描或RM放行条件。

抽象功能描述：该块在原专项初始化时，为group2已接管的1个真实请求口指定单字节访问宽度；不改变翻译返回所有权。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0403-0407/dtlb_0403_0407_input_defaults.svh`，函数/初始化块：`group2请求初始化块`，行330。功能简析：本段提供明确的访问宽度输入，后续原地址预检查及响应比较继续使用真实DUT结果。

```systemverilog
    drive({unit_path,".io_requestor_0_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_0_req_bits_size"},0);
```
中文伪代码：

1. 本段负责group2请求初始化块的访问宽度基线。
2. 按端口顺序先写原cmd，再紧接着给同一端口size写0，随后继续原相邻请求字段；对本组1个实际具备size的口分别执行。PF第1口无size字段，不添加不存在的驱动；这些值使普通单地址查询的末地址等于起始地址，非法起始地址仍由原checkfullva和严格异常比较发现。
3. 子函数职责：`drive()`向声明输入force所给值，成功路径登记到原清理列表，失败仍fatal；`cleanup()`在原整体reset边界后release这些size输入。没有新增等待、公共状态扫描或RM放行条件。

#### 11.13.7 `dtlb_0501_0504_input_defaults.svh`

文件职责：在局部专项原初始化阶段为已接管请求提供完整输入。修改前七个真实size依赖未运行上游；修改后各设0，默认值只作用于本专项，后续有明确大小的请求可覆盖；原局部匹配PTW返回流程保持。

抽象功能描述：该块在原专项初始化时，为group0已接管的4个真实请求口指定单字节访问宽度；不改变翻译返回所有权。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0501-0504/dtlb_0501_0504_input_defaults.svh`，函数/初始化块：`group0请求初始化块`，行41。功能简析：本段提供明确的访问宽度输入，后续原地址预检查及响应比较继续使用真实DUT结果。

```systemverilog
    drive({unit_path,".io_requestor_0_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_0_req_bits_size"},0);
    drive({unit_path,".io_requestor_0_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_0_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_0_req_bits_kill"},0);
    drive({unit_path,".io_requestor_0_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_0_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_0_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_0_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_0_req_kill"},0);
    drive({unit_path,".io_requestor_1_req_valid"},0);
    drive({unit_path,".io_requestor_1_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_1_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_1_req_bits_size"},0);
    drive({unit_path,".io_requestor_1_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_1_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_1_req_bits_kill"},0);
    drive({unit_path,".io_requestor_1_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_1_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_1_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_1_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_1_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_1_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_1_req_kill"},0);
    drive({unit_path,".io_requestor_2_req_valid"},0);
    drive({unit_path,".io_requestor_2_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_2_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_2_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_2_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_2_req_bits_size"},0);
    drive({unit_path,".io_requestor_2_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_2_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_2_req_bits_kill"},0);
    drive({unit_path,".io_requestor_2_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_2_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_2_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_2_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_2_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_2_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_2_req_kill"},0);
    drive({unit_path,".io_requestor_3_req_valid"},0);
    drive({unit_path,".io_requestor_3_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_3_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_3_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_3_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_3_req_bits_size"},0);
```
中文伪代码：

1. 本段负责group0请求初始化块的访问宽度基线。
2. 按端口顺序先写原cmd，再紧接着给同一端口size写0，随后继续原相邻请求字段；对本组4个实际具备size的口分别执行。这些值使普通单地址查询的末地址等于起始地址，非法起始地址仍由原checkfullva和严格异常比较发现。
3. 子函数职责：`drive()`向声明输入force所给值，成功路径登记到原清理列表，失败仍fatal；`cleanup()`在原整体reset边界后release这些size输入。没有新增等待、公共状态扫描或RM放行条件。

抽象功能描述：该块在原专项初始化时，为group1已接管的2个真实请求口指定单字节访问宽度；不改变翻译返回所有权。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0501-0504/dtlb_0501_0504_input_defaults.svh`，函数/初始化块：`group1请求初始化块`，行207。功能简析：本段提供明确的访问宽度输入，后续原地址预检查及响应比较继续使用真实DUT结果。

```systemverilog
    drive({unit_path,".io_requestor_0_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_0_req_bits_size"},0);
    drive({unit_path,".io_requestor_0_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_0_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_1_req_valid"},0);
    drive({unit_path,".io_requestor_1_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_1_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_1_req_bits_size"},0);
```
中文伪代码：

1. 本段负责group1请求初始化块的访问宽度基线。
2. 按端口顺序先写原cmd，再紧接着给同一端口size写0，随后继续原相邻请求字段；对本组2个实际具备size的口分别执行。这些值使普通单地址查询的末地址等于起始地址，非法起始地址仍由原checkfullva和严格异常比较发现。
3. 子函数职责：`drive()`向声明输入force所给值，成功路径登记到原清理列表，失败仍fatal；`cleanup()`在原整体reset边界后release这些size输入。没有新增等待、公共状态扫描或RM放行条件。

抽象功能描述：该块在原专项初始化时，为group2已接管的1个真实请求口指定单字节访问宽度；不改变翻译返回所有权。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0501-0504/dtlb_0501_0504_input_defaults.svh`，函数/初始化块：`group2请求初始化块`，行330。功能简析：本段提供明确的访问宽度输入，后续原地址预检查及响应比较继续使用真实DUT结果。

```systemverilog
    drive({unit_path,".io_requestor_0_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_0_req_bits_size"},0);
```
中文伪代码：

1. 本段负责group2请求初始化块的访问宽度基线。
2. 按端口顺序先写原cmd，再紧接着给同一端口size写0，随后继续原相邻请求字段；对本组1个实际具备size的口分别执行。PF第1口无size字段，不添加不存在的驱动；这些值使普通单地址查询的末地址等于起始地址，非法起始地址仍由原checkfullva和严格异常比较发现。
3. 子函数职责：`drive()`向声明输入force所给值，成功路径登记到原清理列表，失败仍fatal；`cleanup()`在原整体reset边界后release这些size输入。没有新增等待、公共状态扫描或RM放行条件。

#### 11.13.8 `dtlb_0501_0504_live_defaults.svh`

文件职责：在live专项原初始化阶段为已接管请求提供完整输入。修改前七个真实size依赖未运行上游；修改后各设0，默认值只作用于本专项，后续有明确大小的请求可覆盖；PTW返回仍由原有唯一responder拥有。

抽象功能描述：该块在原专项初始化时，为group0已接管的4个真实请求口指定单字节访问宽度；不改变翻译返回所有权。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0501-0504/dtlb_0501_0504_live_defaults.svh`，函数/初始化块：`group0请求初始化块`，行34。功能简析：本段提供明确的访问宽度输入，后续原地址预检查及响应比较继续使用真实DUT结果。

```systemverilog
    drive({unit_path,".io_requestor_0_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_0_req_bits_size"},0);
    drive({unit_path,".io_requestor_0_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_0_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_0_req_bits_kill"},0);
    drive({unit_path,".io_requestor_0_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_0_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_0_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_0_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_0_req_kill"},0);
    drive({unit_path,".io_requestor_1_req_valid"},0);
    drive({unit_path,".io_requestor_1_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_1_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_1_req_bits_size"},0);
    drive({unit_path,".io_requestor_1_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_1_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_1_req_bits_kill"},0);
    drive({unit_path,".io_requestor_1_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_1_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_1_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_1_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_1_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_1_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_1_req_kill"},0);
    drive({unit_path,".io_requestor_2_req_valid"},0);
    drive({unit_path,".io_requestor_2_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_2_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_2_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_2_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_2_req_bits_size"},0);
    drive({unit_path,".io_requestor_2_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_2_req_bits_hlvx"},0);
    drive({unit_path,".io_requestor_2_req_bits_kill"},0);
    drive({unit_path,".io_requestor_2_req_bits_fromHwPrefetch"},0);
    drive({unit_path,".io_requestor_2_req_bits_no_translate"},0);
    drive({unit_path,".io_requestor_2_req_bits_pmp_addr"},0);
    drive({unit_path,".io_requestor_2_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_2_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_2_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_2_req_kill"},0);
    drive({unit_path,".io_requestor_3_req_valid"},0);
    drive({unit_path,".io_requestor_3_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_3_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_3_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_3_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_3_req_bits_size"},0);
```
中文伪代码：

1. 本段负责group0请求初始化块的访问宽度基线。
2. 按端口顺序先写原cmd，再紧接着给同一端口size写0，随后继续原相邻请求字段；对本组4个实际具备size的口分别执行。这些值使普通单地址查询的末地址等于起始地址，非法起始地址仍由原checkfullva和严格异常比较发现。
3. 子函数职责：`drive()`向声明输入force所给值，成功路径登记到原清理列表，失败仍fatal；`cleanup()`在原整体reset边界后release这些size输入。没有新增等待、公共状态扫描或RM放行条件。

抽象功能描述：该块在原专项初始化时，为group1已接管的2个真实请求口指定单字节访问宽度；不改变翻译返回所有权。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0501-0504/dtlb_0501_0504_live_defaults.svh`，函数/初始化块：`group1请求初始化块`，行131。功能简析：本段提供明确的访问宽度输入，后续原地址预检查及响应比较继续使用真实DUT结果。

```systemverilog
    drive({unit_path,".io_requestor_0_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_0_req_bits_size"},0);
    drive({unit_path,".io_requestor_0_req_bits_hyperinst"},0);
    drive({unit_path,".io_requestor_0_req_bits_frm_mabuf"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_flag"},0);
    drive({unit_path,".io_requestor_0_req_bits_debug_robIdx_value"},0);
    drive({unit_path,".io_requestor_1_req_valid"},0);
    drive({unit_path,".io_requestor_1_req_bits_vaddr"},0);
    drive({unit_path,".io_requestor_1_req_bits_fullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_checkfullva"},0);
    drive({unit_path,".io_requestor_1_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_1_req_bits_size"},0);
```
中文伪代码：

1. 本段负责group1请求初始化块的访问宽度基线。
2. 按端口顺序先写原cmd，再紧接着给同一端口size写0，随后继续原相邻请求字段；对本组2个实际具备size的口分别执行。这些值使普通单地址查询的末地址等于起始地址，非法起始地址仍由原checkfullva和严格异常比较发现。
3. 子函数职责：`drive()`向声明输入force所给值，成功路径登记到原清理列表，失败仍fatal；`cleanup()`在原整体reset边界后release这些size输入。没有新增等待、公共状态扫描或RM放行条件。

抽象功能描述：该块在原专项初始化时，为group2已接管的1个真实请求口指定单字节访问宽度；不改变翻译返回所有权。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0501-0504/dtlb_0501_0504_live_defaults.svh`，函数/初始化块：`group2请求初始化块`，行185。功能简析：本段提供明确的访问宽度输入，后续原地址预检查及响应比较继续使用真实DUT结果。

```systemverilog
    drive({unit_path,".io_requestor_0_req_bits_cmd"},0);
    drive({unit_path,".io_requestor_0_req_bits_size"},0);
```
中文伪代码：

1. 本段负责group2请求初始化块的访问宽度基线。
2. 按端口顺序先写原cmd，再紧接着给同一端口size写0，随后继续原相邻请求字段；对本组1个实际具备size的口分别执行。PF第1口无size字段，不添加不存在的驱动；这些值使普通单地址查询的末地址等于起始地址，非法起始地址仍由原checkfullva和严格异常比较发现。
3. 子函数职责：`drive()`向声明输入force所给值，成功路径登记到原清理列表，失败仍fatal；`cleanup()`在原整体reset边界后release这些size输入。没有新增等待、公共状态扫描或RM放行条件。

#### 11.13.9 `memblock_dtlb_0306_0307_vseq.sv`

文件职责：`cross_probe()`发出两页各自的真实查询并比较PA、权限、PBMT及共同原始fullva/ROB归属。修改前没有访问宽度覆盖；修改后仅在已存在的非PF1能力分支中补4字节大小，其它输入与检查不变。

抽象功能描述：该helper在cross矩阵中对单个页内片段发真实请求，核验其映射与共同原始指针/ROB归属；不模拟一次完整八字节交易的LSU流水。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/dtlb/0306-0307/memblock_dtlb_0306_0307_vseq.sv`，函数/初始化块：`cross_probe()`，行91。功能简析：本段提供明确的访问宽度输入，后续原地址预检查及响应比较继续使用真实DUT结果。

```systemverilog
    task cross_probe(input int g,input int p,input bit [49:0] va,input bit [63:0] original_va,
                     input bit [47:0] expected_pa,input bit deny_permission,input bit [1:0] pbmt);
        string u,q,rsp;logic [5:0] exception,expected_exception;logic [47:0] hit;
        u=unit_name(g);q=$sformatf("%s.io_requestor_%0d_req",u,p);rsp=$sformatf("%s.io_requestor_%0d_resp",u,p);
        drive({q,"_bits_vaddr"},va);drive({q,"_bits_cmd"},g==1?1:0);
        if(!(g==2&&p==1))begin
            // 相邻页分别查询4字节片段；PF1没有size/fullva输入，不接管不存在的端口。
            drive({q,"_bits_size"},2);
            drive({q,"_bits_fullva"},original_va);drive({q,"_bits_checkfullva"},1);
            drive({q,"_bits_hyperinst"},0);drive({q,"_bits_debug_robIdx_flag"},0);
            drive({q,"_bits_debug_robIdx_value"},8'h40);
        end
        drive({q,"_valid"},1);@(posedge clock_vif.clk);
        @(negedge clock_vif.clk);drive({q,"_valid"},0);@(posedge clock_vif.clk);
        hit=hit_vector(g,p);expected_exception=deny_permission?(g==1?6'h02:6'h01):0;exception=actual_exception(rsp);
        if($isunknown(hit)||$countones(hit)!=1||read_hdl({rsp,"_valid"})!==uvm_hdl_data_t'(1)||
           read_hdl({rsp,"_bits_miss"})!==uvm_hdl_data_t'(0)||
           read_hdl({indexed(u,"req_out",p),"_vaddr"},50)!==uvm_hdl_data_t'(va)||
           read_hdl({indexed(u,"req_out",p),"_cmd"},3)!==uvm_hdl_data_t'(g==1?1:0))
            `uvm_error("DTLB030607_RESPONSE",$sformatf("g=%0d p=%0d va=%0h hit=%0h",g,p,va,hit))
        if(exception!==expected_exception||read_hdl({rsp,"_bits_pbmt_0"},2)!==uvm_hdl_data_t'(pbmt))
            `uvm_error("DTLB030607_PERMISSION",$sformatf("g=%0d p=%0d expected_fault=%0h actual_fault=%0h expected_pbmt=%0h actual_pbmt=%0h",g,p,expected_exception,exception,pbmt,read_hdl({rsp,"_bits_pbmt_0"},2)))
        if(read_hdl({rsp,"_bits_paddr_0"},48)!==uvm_hdl_data_t'(expected_pa))
            `uvm_error("DTLB030607_PA",$sformatf("g=%0d p=%0d va=%0h expected=%0h actual=%0h",g,p,va,expected_pa,read_hdl({rsp,"_bits_paddr_0"},48)))
        if(fullva_output(g,p)&&read_hdl({rsp,"_bits_fullva"},64)!==uvm_hdl_data_t'(original_va))
            `uvm_error("DTLB030607_FULLVA","cross-page original fullva changed")
        if(!(g==2&&p==1)&&
           (read_hdl({indexed(u,"req_out",p),"_debug_robIdx_flag"})!==uvm_hdl_data_t'(0)||
            read_hdl({indexed(u,"req_out",p),"_debug_robIdx_value"},8)!==uvm_hdl_data_t'(8'h40)))
            `uvm_error("DTLB030607_ROB","cross-page full ROB association changed")
        probes++;target_checks++;
        `uvm_info("DTLB030607_SAMPLE",$sformatf("CROSS g=%0d p=%0d va=%0h original=%0h pa=%0h excp=%0h pbmt=%0d",g,p,va,original_va,expected_pa,exception,pbmt),UVM_LOW)
        @(negedge clock_vif.clk);cycles(2);
    endtask
```
中文伪代码：

1. 本段负责cross_probe()的访问宽度基线。
2. 先按group和port构造真实请求与响应路径，驱动本片段vaddr及原load/store命令。非PF1口显式写size=2，再保持original_va为fullva、checkfullva=1及原hyperinst/ROB输入；PF1跳过整段不存在的能力。拉高valid并跨原两个采样沿，读取真实hit、异常和预期权限，依次检查唯一命中、valid/miss、命令和vaddr、权限与PBMT、PA、原始fullva以及完整ROB；任何不符仍报原错误。最后增加原probes/target_checks，打印原记录并等待原两拍。hit_vector取得真实命中向量，actual_exception保留实际四态异常，read_hdl读取原输入位宽，cycles沿原时钟等待；均未屏蔽未知值。
3. 子函数职责：`drive()`向声明输入force所给值，成功路径登记到原清理列表，失败仍fatal；`cleanup()`在原整体reset边界后release这些size输入。没有新增等待、公共状态扫描或RM放行条件。

#### 11.13.10 调用与验收边界

各专项原`body()/clear_inputs()`引入八份defaults，对实际存在的七个size完成初始化；只有cross矩阵的`cross_probe()`在请求真正发出前覆盖四字节片段大小。所有新增输入继续由父类`drive()/cleanup()`记账和释放，没有新增sequence、driver、owner或软件门禁；自然来源0101/0102不使用这些defaults，继续由真实producer生成size。

本次源码精确清单为9文件、56条size0与1条有能力guard的size2；修改前备份`size_before`只作临时审查证据。公共canonical页表、CSR、RM参考/actual比较、异常读取和现有48 probes/48 refills/24 matrices/8初始化规模均未变。

原102在请求改名后仍有size未知首错，故`real102_retest_1`不能被当作102最终通过证据。size修复已由/root/decouple_commit_audit独立实现review通过，原seed6112424完整重新编译与运行`real102_retest_2`已PASS：48请求/48返回/24矩阵/8初始化全部完成，controller0、UVM_ERROR/FATAL0、remote_unknown_jobs0。实现报告`failure102_size_implementation_review.md`。后续还需沿原专项及全回归矩阵核验共享defaults使用者，不能只消除首个X就宣布全部完成。


## 12. 风险边界及结论

- 当前前提仍是旧业务真实提交后才改变 CSR/fence 环境。同步回调必须位于 rob_commit 置位后、身份回收及后续控制改变前；新增提交路径也必须发布事实。
- 参考捕获是零仿真时间函数；实际证据选择可晚到，但只影响 RM 后台。超过原等待预算应报错，不能改成放宽比较或恢复 UID 页表副本。
- 公共页表查询 miss 不创建映射；被证明未执行后页的 prefix 可免后页参考，否则 full 缺页是明确失败。
- CHECK_STORE snapshot 是 class 承载的 packed 值副本；生产交付后双方遵守只读合同，不能再写入。快照可长期持有，但不引用 live overlay。
- 低频 marker 深复制实际现存行、结束审计遍历状态属于有界功能边界；本次没有引入每拍扫描全主表的推进机制。

实现已形成可编译验证的完整代码链；是否完成交付需由最终编译、独立复审和运行验收共同决定。静态 review 不替代仿真结果。


## 13. 历史轮次证据索引（最新统一状态见13.1）

下表保留2026-11-24各轮编译产物的已记录状态，并补充2026-11-25的102接口适配验收边界。前文历次证据保留用于复现，旧“正在执行/待验证”均指各节记录时刻；新增改动后的最终结果不能由旧产物替代。

| 验证 | 最新结果目录 | 状态与范围 |
|---|---|---|
| 完整重编译及078原seed6112412 | `soft078_retest_1` | PASS；controller0、UVM0、unknown0 |
| 107独立场景/217检查，seed6112433 | `virt_soft_final_2` | PASS；107名字与CSV逐一匹配 |
| 原seed1682102589，MAIN_TRANS_NUM=10000 | `original_seed_final_2` | PASS；10000条提交比较，controller0/UVM0/unknown0 |
| 17项专项原seed | `special_final_2` | 前8项PASS；074异常地址责任缺失暂停，原参数debug稳定复现 |
| 102原seed6112424接口与size复测 | `real102_retest_2` | PASS；完整重编译、48/48/24/8完成，controller0/UVM0/unknown0；旧失败保留 |
| 208组百seed正式回归 | `basic_campaign_20261124/decoupled_resume_plan` | 尚未release；目标20800次，待跑20799次 |

上述目录均在`/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124`，正式回归目录除外，位于`/nfs/home/lixiangrui/.tmp/basic_campaign_20261124`。最终静态复审`final_static_audit_v2.md`由/root/public_plan_review完成：六提交点、控制解耦、删除闭包及43块连续源码/20源文件索引PASS。临时campaign仅两处目录改用final_2，独立`campaign_latest_gate_v2_independent_review.md`与主agent六项隔离检查PASS，不改变名额、seed、参数或strict验收。


### 13.1 2026-11-25最新编译与验收批次

2026-11-25最终v4验收：同一最新源码编译产物的107独立场景/217检查自测、原seed1682102589的10000主表项以及17项原参数专项全部实际PASS（19/19）；controller rc=0、summary/results PASS、UVM_ERROR/FATAL=0、remote_unknown_jobs=0。原102在real102_retest_2完整重编译通过48/48/24/8。独立final_static_audit_v4为PASS，覆盖33源文件、97连续说明块。

本次仅完成实现与19项专项验收；正式208组×100名额=20800次尚未完成，原seed只计040组1次，剩余20799次仍须按原manifest恢复。不得把本状态标成整个正式campaign的COMPLETE；8个既定RTL关联排除项保持。

| 验证 | 当前证据 | 结果 |
|---|---|---|
| 同一最新编译产物前置 | `real102_retest_2` | 完整重编译及102原seed PASS，48/48/24/8 |
| 软件独立场景 | `virt_soft_final_4` seed6112433 | PASS，107场景/217检查 |
| 原失败真实请求 | `original_seed_final_4` seed1682102589 | PASS，10000主表项 |
| 17项原参数专项 | `special_final_4` | 17/17 PASS |
| 最终源码复核 | `final_static_audit_v4.md` | PASS，33源文件、97连续块 |
| 正式百seed回归 | `basic_campaign_20261124/decoupled_resume_plan` | 20800目标尚未完成，20799待恢复 |

第11章及13章此前各轮“当前/正在/待验证”均为对应历史时刻；原始失败、未修改RTL与独立责任证据保留。源码未在最终v4运行后改变，收尾只同步文档与CSV。两个review不自动归档。
