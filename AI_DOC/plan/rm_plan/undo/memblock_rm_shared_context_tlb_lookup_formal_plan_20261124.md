# RM 公共 CSR 与公共页表实时查询正式方案

> 替代关系（2026-11-24）：本文为历史控制耦合方案，不再作为coding依据。最终执行[公共上下文与控制解耦正式方案](memblock_rm_shared_context_decoupled_formal_plan_20261124.md)，已通过三位subagent第二轮独立复审。下文历史PASS仅针对原稿；其中RM前缀门禁、主/后台owner切换和CHECK_STORE等待RM释放均不实施。

状态：独立评审 PASS，无必须修改项，可进入 coding；未 coding、未仿真。日期：2026-11-24。
版本：V2，分支 `mem_ut_uvm_v2`，源码基线 `15101253e2874df71a3e8590d930a901d778a4d4`。
范围：RM 参考输入重构，以及保证输入有效所需的公共服务顺序调整。不新增 DUT 接口或测试参数。
独立评审：[评审与问题闭环记录](../../rm_review_doc/undo/memblock_rm_shared_context_tlb_lookup_review_20261124.md)。三位 subagent 二轮通过，CHECK_STORE 释放补充条件另经第三轮通过，主 agent 已最终复核。

## 1. 定位、专有名词与抽象功能说明

本方案在现有测试框架内实现：**提交事实落地后，RM 用公共 CSR 和 VPN 只读查询公共原始页表，完成旧指令处理，再允许 CSR/fence 改变其参考环境。** 不再通过 UID 寻找期望 PTE 或历史 CSR。UID 继续识别指令、实际观测及提交顺序。

| 名词 | 当前含义、代码落点 | 示例 |
|---|---|---|
| RM / expected / actual | 参考模型、独立期望及 DUT 实际事实；`memblock_rm`、`rm_ls_program_item_t` 和只读观测接口 | 公共 PTE 算出 PF，再与 WB 异常比较 |
| UID / ROB | 主表逻辑编号和 DUT 重排缓冲身份；`status_transaction` | UID120 的写回须匹配本次 ROB |
| CSR / runtime latest | monitor 发布的运行期控制真值；`mmu_csr_state` 及已有 latest 发布通路 | 切换 SPVP 后以监测到的值为准 |
| snapshot | 局部只读副本或运输副本；本方案不再保留每 UID 的期望页表快照 | 一次零时间 RM 构造只复制一次公共 CSR |
| VPN / GVPN / PPN | 虚拟页号、Guest 物理页号、物理页号 | VA 的低 12 位为页内偏移 |
| GVA / GPA / HPA | Guest 虚拟地址、Guest 物理地址、最终机器物理地址 | HSV 经两阶段翻译写 HPA |
| canonical / live / raw | 公共唯一原始映射、当前有效映射及原始字段；`tlb_entry_by_key` | 同一 generation 的 PPN/PTE 不重随机 |
| generation / anchor | 映射版本及范围映射的保存键；`entry_generation/lookup_key` | 两个 VPN 命中一个超页 anchor |
| exact / range / global | 精确、范围和跨 ASID 的全局映射匹配；已有范围桶 | global 仍受阶段和 VMID 约束 |
| ASID / VMID / s2xlate | 地址空间、虚拟机和翻译路径选择；`make_lookup_key()` | allStage 同时使用 VS ASID 与 VMID |
| sector / superpage / NAPOT | 扇区页、超页和连续自然对齐页；现有 raw matcher 与 PPN 合成 | sector 的 PPN 低位由 VPN 选择 |
| token / fire / responder | 一次真实 `valid && ready` 请求的独立运输身份、握手及响应模型 | 相同 key 的两次 fire 仍有两个 token |
| C-2 / C0 / C4 / sample | 响应看到的延迟 CSR、fence 观测拍、四拍后失效点及全局采样编号 | C4 删除公共映射 |
| PBMT / PBMTE / overlay | 页表内存类型、CSR 使能和确定性故障叠加 | 非零 PBMT 在使能关闭时产生 PF/GPF |
| PF / AF / GPF / GAF | 页故障、访问故障、Guest 页故障和 Guest 访问故障 | 基础故障由建表时一次选择 |
| prefix / cursor / cutoff | 已连续消费的前缀、首个未消费 UID、控制操作之前的上界 | `current_uid >= control_uid` 表示旧指令已消费 |
| owner / service / callback | 唯一推进者、服务调用及类型化回调 | 主 service 推进 RM，后台不重复推进 |
| barrier / drain / deferred | 控制屏障、排空及证据暂未齐的等待 | 跨页实际响应未齐时保留控制屏障 |
| epoch / replay / redirect / flush | 执行代次、重放、重定向和冲刷 | 被冲刷实例的旧 WB 不影响重发实例 |
| WB / LDA / STA / STD / LSQ | 写回、Load 地址数据、Store 地址、Store 数据及访存队列 | HSV 地址与冻结 STD 数据分别处理 |
| PMM / MXR / SUM / dmode / SPVP | 指针掩码、读执行权限扩展、S 访问 U 页使能、普通有效访存身份和特殊访存身份选择 | HLV 使用 SPVP，普通 Load 使用 dmode |
| PMA / PMP | 物理属性与物理权限模型；保留已有访问时上下文 | 不把 PMA/PMP 改成未经证明的 current 查询 |
| AMO / CMO / LR / SC | 原子操作、缓存维护、保留读取和条件存储 | SC 失败不能更新内存 |
| NC / MMIO / committed overlay | 不可缓存、设备访问及提交写数据覆盖层 | 普通 Store 与 HSV 共用 HPA 数据状态 |
| soft / legacy / topology | 软件自测、兼容入口及启动拓扑 | 无主 dispatch service 时仍有唯一 RM 轮询者 |
| watermark / getGpa | 观测生产水位及 Guest 异常补充 GPA 请求 | 保留实际证据生产合同，不用其选择期望 PTE |

新增函数名均为计划名称，coding 按本文落地；已有函数名均对应当前源码。每个展开实现的函数在下文先描述抽象职责，再写控制流。

## 2. 主流程

```mermaid
flowchart TD
    A[monitor 发布 CSR 和实际访存事实] --> B[现有主 service 消费 WB / commit / fault 地址]
    B --> C[service_committed_prefix 零时间处理连续已提交 UID]
    C --> D[一次取得公共 CSR 局部值]
    D --> E{地址前置异常或 Bare?}
    E -->|是| F[沿用前置异常或物理直通模型]
    E -->|否| G[VPN + CSR + 操作属性只读查公共 raw 页表]
    G --> H[原 RM 推导权限 PBMT HPA GPA 和数据期望]
    F --> I[原 RM commit / compare 单次推进 current_uid]
    H --> I
    I --> J{旧 prefix 已到控制 cutoff?}
    J -->|否| K[继续 monitor / responder 下一 sample 重试]
    J -->|是| L[原 CSR / fence 控制执行]
    L --> M[monitor 确认 CSR 生效 或 fence C4 失效完成]
    M --> N[原屏障释放 后续请求开放]
    K --> A
```

整体文字伪代码：

```text
1. 继续用 monitor 发布运行期 CSR、写回、总线响应和异常地址事实。
2. 真实主流程先按现有 reset 优先规则处理 reset，再完成当前批次的提交和恢复语义。
3. 在控制操作服务之前，通过唯一 RM 回调服务已提交前缀。
   每条 RM item 只读一次公共 CSR，按操作属性求翻译路径，再按不同 VPN 查公共原始表。
   地址前置异常及直通访问不要求表项；需要的页不存在则报告缺参考，不随机创建。
4. 复用既有 RM 权限、数据、异常、原子和缓存维护判断，已比较指令只提交一次。
   若实际证据未齐，停止当前前缀，保留原 monitor/responder 继续运行。
5. 控制 UID 前的 RM 游标未到位时，既有控制状态保持等待；到位才允许第一次副作用。
6. CSR 由原 monitor 反馈生效；fence 按原 C0/C4 完成。控制正常结束后，原框架放行后续请求。
```

## 3. 数据权威、接口和最小改动边界

### 3.1 唯一公共上下文和页表

复用 `common_data_transaction::mmu_csr_state`；CSR monitor 的独立 runtime latest 和 semantic raw 通路仍共享同一序号、幂等更新这一对象。RM 使用有效 latest 更新后的公共镜像，不能从 plus 静态配置恢复真值。首份有效 monitor 值出现前不开放访存。

复用 `tlb_entry_by_key` 和现有范围、global、parent 索引。key 保持 VPN/ASID/VMID/s2xlate，不追加 UID、root PPN 或 `csr_update_seq`。同根/ASID 复用时仍执行既有映射维护。CSR 改变不等于全表清空；正常失效仍由真实 fence 决定。

基础 PF/AF/GPF/GAF 随新映射一次随机，保留原权重选择、active stage 收敛、PTE 合法化、only-S2 越界和 PPN reuse 顺序。命中同一 generation 不改写其 PTE、PBMT、PPN 或基础故障。RM 不能调用 `get_or_create_*`。

### 3.2 新增的最小接口

| 对象 | 接口/字段 | 语义及生命周期 |
|---|---|---|
| 公共只读 API | `read_shared_mmu_context_for_rm(hyperinst, context)` | 无 UID；返回本次局部公共控制值，`s2xlate` 按操作属性推导 |
| 公共只读 API | `resolve_shared_tlb_entry_for_rm(vpn[51:0], context, entry)` | 无 UID；精确或范围命中原始表，填 request/anchor/generation；不创建、不回写 |
| 公共抽象服务类型 | `memblock_rm_commit_service` | 在 `seq_pkg` 中、`common_data_transaction` 前声明，无 RM 实现依赖 |
| 服务虚函数 | `service_committed_prefix()`、`prefix_consumed(cutoff)` | 前者由唯一 owner 推进 RM；后者只读原 `current_uid` 和 CHECK_STORE pending，不隐式推进 |
| common | 一个服务 handle，以及现有拓扑下的唯一调用者标记 | env 连接时绑定，主流程开始前选择调用者；不是第二进度表 |
| RM | 现有等待分支的绝对时间起点 | 从首次 deferred 算 256ns，恢复或换 UID 清除；防止调用次数改变超时 |

不新增运行期 plus/cfg、每 UID CSR/PTE 表、第二页表、第二 RM 游标、ack 队列或轮询状态机。不修改 driver/monitor/interface 信号。

### 3.3 局部值与实际身份

一次 RM item 构造中的 CSR、raw entry 和派生页结果只存在于零时间调用局部，不登记成长期 UID 页表。既有 RM item 可保留已经计算出的 HPA、权限、异常、GPA 和数据期望，用于之后与实际证据比较。

UID/ROB/dynamic epoch/issue epoch/replay/reset/sample、主表操作数及冻结 STD、实际后页和异常地址观测仍保留。现有 UID TLB record 如仍供调度、getGpa、PMA/PMP 或运输诊断使用，继续存在；RM 不读其 CSR/PTE 作为期望来源。`read_dut_load_instance_for_rm()` 的首发 sample 仍可从记录的标量字段读取，不复制整页或 CSR。

## 4. 公共只读查询流程

### 4.1 `read_shared_mmu_context_for_rm()`：取得本次公共控制值

抽象功能描述：RM 开始构造一条已提交访存时，由该接口提供当前公共 CSR 的局部只读视图。接口不接收 UID、不查页、不推进任何控制操作。

输入：主表解码得到的 `hyperinst`。输出：复用的 `tlb_request_context_view_t` 中控制字段及翻译路径；访问身份的 ROB/代次不放入该公共控制接口。

源码级伪代码：

```text
context = 空
若无有效 runtime latest 或处于 reset: 返回 NOT_READY
按已有序号幂等应用 latest 到公共 mmu_csr_state；不得消费其他订阅者的队列
get_mmu_csr_snapshot: 只复制当前公共控制字段到本次局部 csr
复制 satp/vsatp/hgatp、priv、SPVP、PMM、MXR/SUM、PBMTE、misalign/debug 等原字段
context.is_hypervisor_inst = hyperinst
context.s2xlate = csr.expected_s2xlate(hyperinst)
context.valid = 1
返回 READY
```

中文文字伪代码：先检查 monitor 已建立有效上下文，不能把 `get_mmu_csr_snapshot()` 自动 reset 出的全零对象当作有效 CSR。按原统一序号刷新公共镜像，再复制一次局部值；特殊访存属性由主表的 fuType/fuOpType 联合解码提供。后续每页查询都使用这份局部控制，函数中不等待，也不因 PTE 缺失重取另一份 CSR。

### 4.2 `resolve_shared_tlb_entry_for_rm()`：查公共原始映射

抽象功能描述：RM 用本次公共控制和需要翻译的 VPN 查询现存映射，得到可独立推导期望的原始页内容。该接口只读，不影响 responder 生命周期和随机序列。

输入：完整 52 位 VPN、4.1 的局部 context。输出：原 `tlb_entry_view_t`、独立 `page_context` 内 request/anchor 信息和命中/缺失结果；`context` 为只读输入，不兼作输出。

源码级伪代码：

```text
page_context = context 的局部值；由 context 重建本次局部 csr 值
request_key = csr.make_lookup_key(vpn, s2xlate)
复用 find_existing_l2tlb_entry_by_req_with_snapshot 的 exact -> range 查找
  将 finder 的 VPN 形参由 38 位扩为 52 位；responder 的 38 位输入显式零扩展
  保留 find_tlb_range_hit_by_req 的 global/VMID、sector、超页、NAPOT 和 overlap 规则
未命中: 返回 MISSING；不得随机补页、读 completed cache 或回退 UID 历史
命中: copy_tlb_entry 把 canonical 字段复制到本次局部 view
在输出 page_context 记录 request key、anchor key、generation 和命中类型
不修改调用者保存的一次构造公共 context；后续每页以它创建新的 page_context
按现有 derive_tlb_request_fields 求普通成功翻译所需 PPN；fault 时派生无效不抹掉 raw 字段
返回 FOUND
```

中文文字伪代码：完整 VA 在完成 PMM 和前置检查前保持 64 位，不能为了适应现有 38 位 finder 提前截断。真正模拟 DUT 查询的 VPN 由现有地址规则产生；PMM 的独立架构地址查询保留完整所需宽度。查找仍使用既有有限范围桶，不全表搜索。基础故障可能使普通 PPN 派生无效，GPF 仍需保留 raw S1 sector，交给专用地址算法处理。缺少预期所需页为明确的参考缺失，不能等未来 token 把旧 UID 的期望补回来。

### 4.3 PBMT：保留公共基础故障，按 CSR 确定性推导

抽象功能描述：既有 `observer_eval_pbmt_fault_overlay()` 在 RM 每页权限计算时，从公共 raw entry 和本次公共 CSR 推导 PF/GPF 增量。既有 `apply_pbmt_response_overlay()` 继续在响应选择时处理运输副本；两者均无随机化。

源码级伪代码：

```text
基础故障 = canonical 的 fault_effective 四个位；保留原建表单故障选择结果
compute_pbmt_fault_overlay:
  s2xlate=0: S1 用 mPBMTE
  s2xlate=1: S1 用 hPBMTE
  s2xlate=2: S2 用 mPBMTE
  s2xlate=3: S1 用 hPBMTE，S2 用 mPBMTE
  active stage 的 PBMT 非零且适用 PBMTE=0 -> 对应 force PF/GPF
RM 在局部权限/故障计算中使用 基础故障 + force 位
responder 仍在 select_due_response 使用响应 sample 的 C-2 CSR，冻结 token response
不把 force 位回写 canonical；不将全部 fault_raw 位直接 OR 成基础故障
```

中文文字伪代码：原 `fill_faults()` 已在新映射构建时完成一次随机，不存在需要取消的“返回时再次随机”。PBMT 是当前使能状态的派生规则；若把关闭使能产生的 PF 永久写回公共表，打开使能也无法恢复。故保持公共基础表稳定，复用现有纯值 helper 在需要时计算。这保留同一 generation 在 PBMTE 切换前后分别故障和成功的严格专项，也保留响应可见 C-2 合同。普通串行业务在访问至 RM 消费期间 CSR 稳定，因此 RM 公共值与其响应适用值一致；L2 运输专用测试仍可独立改变 CSR 测试延迟时序。

## 5. RM 消费与控制顺序

### 5.1 `service_committed_prefix()`：唯一、零时间、有界推进

抽象功能描述：本服务把已落地的提交事实交给现有 RM 顺序模型，连续处理可立即判定的指令。它只拥有 RM 状态，不驱动 CSR、fence 或 DUT。

类型接入：在 `seq_pkg` 中先定义抽象服务类。RM 文件内以 `typedef class memblock_rm` 前置声明，再定义持有 RM handle 的服务实现，extern 方法在 RM 完整类之后定义；env `connect_phase` 通过明确 handle 绑定到 common。禁止 seq include env、层次字符串查找和环形 package 依赖。

源码级伪代码：

```text
service_committed_prefix():
  observer_service_path_facts: 消费当前已发布的实际总线/CMO证据
  observer_service_exception_addresses: 比较已排队且期望固定的故障地址
  初始化 RM 配置（复用现有 main_count 验证），取得本次主表 count 上界
  repeat 最多 main_count - 本次起始 current_uid + 1 次:
    before = ls_model.current_uid
    void'(observer_process_current_commit())
      仍由原函数判断 rob_commit、CMO fault terminal 和证据完整性
    若 current_uid == before: 立即停止本轮
    若 current_uid >= main_count: 停止本轮
  不使用 observer_process_current_commit 的 bool 作为循环条件

prefix_consumed(cutoff):
  RM 尚未配置: 仅 cutoff=0 返回 true；非零返回 false
  若 current_uid < cutoff: 返回 false
  若 observer_check_store_pending 且 observer_check_store_uid < cutoff: 返回 false
  返回 true；不推进游标，不清错误
```

中文文字伪代码：先汇入已发布的实际证据，然后沿既有顺序游标处理。某条指令即使返回失败也可能已经完成一次错误记账并推进游标，是否继续只看游标是否改变；到表尾返回 true 的旧语义不能造成死循环。遇未提交、等待实际证据、最终 Store 比较未齐，或原阻塞错误导致游标不前进时，本轮停止，下一次有时序的服务继续。已错误记账且游标前进的比较失败保留原错误报告，允许服务继续消费已提交前缀；回归仍按原规则首错联停，不额外建立错误状态或清错。复杂度与本轮实际推进的前缀长度成正比，不扫描未来主表。

服务绑定 handle 在 env 连接期建立；普通数据 reset 不清该连接。调用者标记按主 service 进入/退出登记，reset 的既有 early-return 不转移调用权；真实业务已 admission 后的 runtime reset 仍按原支持边界处理。

真实主流程在当前 commit batch、fault/redirect 以及地址采样服务后、`control_barrier_service.service_once()` 前调用此服务。`service_real_dispatch_flow()` 开始前显式登记主调用者，结束前完成最后一次服务并释放登记；主调用者有效期间 `observer_poll_process()` 不推进 commit。无主调用者的 legacy/soft 路径保留原轮询，但调用同一个服务函数，不再每次只消费一个 UID。调用者选择是拓扑事实，不新增用户开关。

主循环退出后若仍有地址、Store 或 actual 尾部责任，后台轮询在主调用者释放后继续服务；原 `check_phase` 的未消费程序、Store 和异常地址检查仍生效。不得通过暂停后台把尾部比较丢掉。

现有三类 256 次等待（首段、actual evidence、atomic WB）改为从各分支首次等待起算的 **256ns 绝对时限**。同 UID 在同时间多次调用不消耗额外预算；恢复、换 UID 或 reset 清起点。修改 `observer_atomic_wb_wait_pending()` 的配套 soft 测试，不保留依赖调用次数的判定。

### 5.2 `rm_prefix_consumed()`：统一访问服务的只读入口

抽象功能描述：common 为各控制 producer 提供同一套服务绑定与前缀判定合同，避免启动期和软件自测自行绕过门禁。该函数不选择调用者，不执行 RM，不修改公共 CSR。

源码级伪代码：

```text
rm_prefix_consumed(cutoff):
  若 cutoff=0 且尚未开放真实 RM 业务: 返回 true
  若 service handle 为空:
    若真实主表访存业务已开放 或 cutoff!=0: fatal 必要服务未绑定，返回 false
    否则返回 true
  返回 service.prefix_consumed(cutoff)
```

中文文字伪代码：启动期没有旧访问需要保护，允许零前缀通过；真实业务在开放 admission 前必须由 env 完成唯一服务绑定。存在非零旧前缀时不能因为 handle 为空跳过检查。绑定后是否已消费由 RM 原游标与原 Store pending 状态确定，不把主调用者未运行解释为 RM 不存在。真实访存是否开放复用现有主表/dispatch 启动事实，不添加可关闭保护的 plus 参数。直接构造 RM 程序的 soft 测试须显式建立相同服务和公共 CSR；只测试 L2 运输且没有 RM 程序的拓扑使用零 cutoff，不伪造非零前缀。

### 5.3 控制开始前检查旧前缀

抽象功能描述：现有 `service_active_control_barrier()` 在开始控制操作前确认旧指令已经由 RM 消费，保证之后修改公共环境不会改变旧期望。它复用既有控制等待态，不新增状态机。`csr_old_context_drained()` 负责 worker 副作用前的同一旧环境排空判定；`release_control_barrier_after_terminal()` 负责控制完成后开放后续访问，CHECK_STORE 还须保护最终效果比较边界。

源码级伪代码：

```text
WAIT_OLDER_ROB_COMMIT:
  保留原 active redirect/backend frame/fault address/commit cursor 条件
  若 !data.rm_prefix_consumed(control_uid): return，仍处于原等待态
  原 bind_control_owner -> 原 CSR/fence/check_store 分支
其他状态: 沿用原 worker、monitor 生效和 C0/C4
release_control_barrier_after_terminal(uid):
  保留原终态、owner、残余队列检查
  若当前控制为 CHECK_STORE 且 !data.rm_prefix_consumed(uid+1): return，保留屏障
  原生命周期审计及 active_control_barrier_valid 清除
csr_old_context_drained(owner):
  在原 active ROB/LSQ/issue/backend 队列排空条件上，增加同一 rm_prefix_consumed(owner.uid)
```

中文文字伪代码：控制只需等待编号小于自身的指令，不等待控制 UID 自己提交，否则 CSR/fence 与 RM 会互相等待。CHECK_STORE 的 flush/drain 先按原控制执行；该控制 UID 提交后才设置 RM 最终 Store 检查，故前置条件不能要求该标记自身已完成 RM。后一个控制必须等待这个最终比较：即使 `current_uid` 已到控制 UID，只要较老 `observer_check_store_pending` 未清，前缀判定仍返回 false。该比较依赖的 Store flush 已由前一个标记完成，不依赖后一个 CSR 改变。

CHECK_STORE 的屏障释放还须等 `rm_prefix_consumed(uid+1)`，保证标记已被 RM 消费且它自己的最终比较 pending 已清，才允许后续普通 Store admission；只在下一个 CSR/fence 前等待不足以保护该比较边界。原 CHECK_STORE flush 和 L2 完成已经发生，RM 仅等其观测排空，故该释放条件不与自身控制动作互等。CSR/fence 的屏障释放保持原逻辑，不要求它们自己的 RM 消费再完成。

两处门禁分别保护控制开始和 worker 真正副作用入口，通过 common 的同一只读入口读取原 RM 游标及既有 Store pending，不维护第二份进度。RM deferred 时不关闭 responder、monitor 或既有故障恢复；它只延迟后续环境改变。异常地址期望已经计算并保存在原队列的 item 中，晚到 actual 地址不重新查询新 CSR。

### 5.4 所有副作用生产入口适配

抽象功能描述：各现有 CSR/fence producer 在发送会改变参考环境的第一笔 transaction 前，复用同一旧前缀条件。它们不直接推进 RM，也不改物理响应生效时点。

| 入口 | cutoff 与等待位置 | 保留行为 |
|---|---|---|
| 普通 CSR 控制 | `service_active_control_barrier` 中为控制 UID | 原 admission、worker、monitor 生效 |
| `memblock_dynamic_csr_change_sequence` special | `csr_old_context_drained(owner)`，cutoff=owner.uid | 原 mapping maintenance steps、真实 C0/C4 |
| 同类 `run_legacy()` | 首次 `start_item(tr)` 前先等 `csr_old_context_drained(action.owner)` | 原 changed pulse、传播等待和 sendover |
| 普通 SFENCE/HFENCE/HINVAL | 原控制开始前，cutoff=控制 UID | 原四范围、ID、C0/C4、ready hold |
| CSR 内部 mapping fence | 沿用同一个 CSR owner 已通过的前缀 | 不再引入独立控制 UID |
| `memblock_l2tlb_pbmt_toggle_csr_sequence` | B terminal 之后、发布 `PBMT_RF_B_TERMINAL` 及启用 PBMTE 之前，等待 `data.rm_prefix_consumed(1)` | B/C 相同 canonical generation、不同 PBMTE 和原表不变 |
| 启动期静态 Sv39/PMM/CSR | 访存 admission 开放之前，cutoff=0 | 保留初始传播及首份 monitor ready |
| 无真实提交流量的 L2 运输/soft 测试 | 其自身编排明确无尚待 RM 消费的真实访问 | 保留 pending token、C-2 和乱序/取消专项 |

等待使用既有有时序循环和 no-progress 诊断，不能在零时间函数中忙等。独立真实场景的有效 fence 统一走现有 control worker；手工派生场景若直接发送 fence，发送前必须在场景内保持已有后续 issue 关闭并等待已发射前缀的排空及 RM 消费。不为此新增隐藏 driver gate，也不自动把已发射未提交访问视为已消费。

`apply_due_sfence_invalidate()` 仍严格在 C4 删除映射，不能为了 RM 缺参考推迟 C4。主 service 开头原有的 CSR/fence 事件服务保持；之所以安全，是相关 producer 在 C0/CSR 改变之前就已消费旧前缀。reset 仍优先取消旧运行状态，不能先用跨 reset 的页表服务 RM。当前已 admission 后的 runtime reset 支持边界不扩张，沿用原明确诊断。

## 6. RM 各条路径迁移

### 6.1 `observer_build_commit_item_with_observation()`

抽象功能描述：既有构造函数在已提交 UID 上，把主表操作、公共翻译输入及独立实际观测转换成原 RM item。只替换预期 CSR/PTE 的来源，保留原数据模型和实际事实核验。

源码级伪代码：

```text
读取原 main/status/STD 和操作解码；保留地址/数据分离及身份合法性检查
取得一次 read_shared_mmu_context_for_rm(hyperinst)
访问实例的 ROB/代次/sample 从既有实际身份字段读，不能借此查询 PTE/CSR
按原地址合同重建 raw fullva、DUT 请求 vaddr、request_valid/checkfullva/size/cmd
  标量与 HLV/HLVX/HSV 的 raw 地址来自主表，特殊访存 imm=0
  AMO/CMO 保留已有地址、宽度、例外和命令合同，只把 CSR/PTE 来源改公共
按 SPVP/dmode、Guest 属性、MXR/SUM 和 PMM 做原前置检查
  前置 AF/PF/GPF 已确定: 构造原异常 item，无需查页
  Bare/物理直通: 保留 identity PA 和 PMA/PMP
其余访问:
  每个不同请求 VPN 调 resolve_shared_tlb_entry_for_rm；同页字节复用局部结果
  缺页: 明确 RM_TLB_REFERENCE_MISSING，不能回退/新建/等待后续 UID
  保留原阶段权限、PBMT、HPA、PMA/PMP、misalign 和总线错误优先级
跨页实际执行/NC/MMIO、低段错误优先级继续查 UID actual 记录
按原模型保存独立 expected，提交及数据比较仍由原 ls_model 完成
```

中文文字伪代码：首先保留已有主表和冻结 STD 数据，避免 HSV 把地址当写数据。公共上下文仅决定这次怎么解释地址和权限，不替代真实执行身份。PMM 先对完整原地址做既有掩码、扩展和越界检查，再决定需查哪些页。不同页分别只读查表，同页字节不反复查。权限和异常优先级复用原模型，包含 HLVX 执行权限、VS MXR、有效身份及 AMO/CMO 的专用规则。普通 Load、HLV、HSV 和原子访问相同 HPA 时继续共享 committed overlay 与 backing，不建立 Guest 独立数据内存。

删除本函数对 `read_tlb_request_context_for_rm(uid,...)`、`resolve_tlb_entry_for_rm(uid,...)` 的调用。后页 `try_read_completed_later_split_response_for_rm()` 不再提供期望 payload；现有只服务运输来源诊断的段落迁到纯诊断接口，原 actual `try_read_later_split_load_response_for_rm()` 等继续决定真实后页 NC/MMIO 和优先级。不能以公共表存在为“后页实际执行”的证明。

### 6.2 PMM 独立架构地址与 Guest 异常地址

抽象功能描述：`observer_check_pmm_arch_reference(item, input tlb_request_context_view_t context)` 用同一公共 CSR 对掩码后的独立架构 VPN 求参考；`observer_compute_guest_fault_address()` 从公共 raw S1 内容求 GPA/nonleaf。两者输出期望，不从 DUT 实际地址反推映射。

源码级伪代码：

```text
PMM:
  原函数声明/定义增加只读 context 入参；原构造函数调用点传入其唯一局部公共 context
  保留原实现请求地址和独立架构 effective_fullva 两路几何
  原 entry 范围足够: 按既有 level/NAPOT 算 masked 地址 PPN
  范围不足: 从传入 context 建局部 page_context，以 masked VPN 只读查询公共表
  查询返回的 request/anchor/派生字段只更新 page_context，不修改原 context，不重读 latest
  缺失: 保留 PMM_ADDRESS_REFERENCE_MISSING，不能随机补页
  存在: 计算架构 PA、权限及 PBMT，保持 MATCH/MISMATCH/MISSING 分类
Guest GPF:
  only-S2: GPA 来自该故障子访问有效地址
  allStage: 用原 S1 sector、V/R/W/X、level、PPN-low、NAPOT、VS mode
  leaf 拼页内 offset；fake/nonleaf 拼对应 VPN 索引乘 8，置 nonleaf
  expected 写入原 item，之后只等实际 backend 地址帧
```

中文文字伪代码：PMM 不是只取消高位异常，还要维持原独立架构地址责任。新方案允许读取当前稳定公共表中已经存在的 masked 页，不要求该页必须在 issue 时冻结；但绝不为比较临时随机创建，也不使用 DUT PA/GPA 建参考。Guest 地址沿用原 raw S1 专用算法，不能因为普通 `derive_tlb_request_fields()` 在 fault 时无 PA 就跳过 GPA 比较。跨页必须选真正故障子访问的 VA。`vaddr/gpaddr/isForVSnonLeafPTE` 的实际值仍按已有 fault frame、UID、ROB、执行代次和指定采样时刻获取。

### 6.3 提交后的 UID 翻译候选收口

抽象功能描述：`lsq_commit_handler` 在原提交位置关闭本次已经提交的 UID 翻译候选，避免其继续等待只为旧 RM 回填的页内容。真实 L2 token 的完成与取消仍由 responder 独立负责。

源码级伪代码：

```text
原四个 freeze_access_reference_for_rm(uid/frame.uid) 位置:
  改用已有 cancel_waiting_uid_tlb_record_for_uid(uid, "committed_without_uid_expected_page")
  helper 仅对 WAITING 候选 mark_canceled 并从 waiting 索引移除
  保留记录中的 issue sample、身份及已有实际/运输字段；不删除 token
  原 rob_commit、退休及 fault 恢复照常继续
release:
  仍先要求 admission closed、outstanding token=0、barrier queue=0
  原 unbound 候选取消和 WAITING 残留审计保留
  accepted = completed + canceled + outstanding 的运输记账不放宽
```

中文文字伪代码：原冻结点本来位于确定提交的控制流内，改为关闭仅用于候选匹配的等待状态，不把它伪装成真实 L2 请求取消。某 UID 能提交，说明它的执行结果已经由后端接受；之后重复 key 的响应仍正常完成运输，但无需再向该 UID 回填期望页。关闭候选不删除实际证据，RM 继续用记录的标量身份和其他实际 API 核验。GPF 的 getGpa 补充仍发生在该指令提交前，保留原专用分支；后页实际观测及迟到异常地址的独立队列不受影响。这样保留终场 WAITING 错误诊断，同时消除“token 已排空但已提交 UID 仍等页”的旧合同。

## 7. 删除与保留清单、源码落点

以下路径以 `mem_ut/ver/ut/memblock/` 为基准。

| 文件 | 必须修改或检查内容 |
|---|---|
| `seq/base_seq_help/memblock_rm_readonly_api.sv` | 新增无 UID 公共 context/page API；删除 RM 页表查询的 snapshot/UID fallback；保留实际观测、PMA/PMP 和纯值 PBMT helper |
| `seq/base_seq_help/common_data_transaction.sv` | finder VPN 扩宽；服务 handle；复用 prefix 条件；删除 `rm_access_snapshot_by_uid`、`freeze_access_reference_for_rm/get_rm_access_snapshot` 及仅为其存在的代码 |
| `seq/base_seq_help/memblock_tlb_entry.sv` 等实际声明文件 | 删除无剩余使用者的 `memblock_rm_access_snapshot_t`；UID transport record 若仍有实际/调度用途保留，不整体重写 |
| `seq/base_seq_help/lsq_commit_handler.sv` | 四处 commit/fault 冻结调用改为关闭本次 UID 翻译候选，见 6.3；原 commit/redirect 次序不变 |
| `seq/base_seq_help/memblock_control_barrier_service.sv` | 原 WAIT_OLDER_ROB_COMMIT 增加同一 RM prefix 条件；common 的 CHECK_STORE release 等自身最终比较 |
| `seq/base_seq/memblock_main_dispatch_auto_build_main_table_base_sequence.sv` | 主调用者生命周期；batch 后 control 前服务；退出时交回尾部服务 |
| `seq/base_seq/memblock_dynamic_csr_change_sequence.sv` | special 和 legacy 首次副作用前共用旧上下文排空条件 |
| `seq/virtual_sequence/memblock_l2tlb_pbmt_toggle_csr_sequence.sv` | B 消费后再启用 CSR；不改变专项阶段含义 |
| `seq/seq_pkg.sv`、待新增 `seq/base_seq_help/memblock_rm_commit_service.sv` | 抽象类型 include 顺序，无 package 环依赖 |
| `env/src/memblock_rm/memblock_rm.sv`、`env/src/memblock_env.sv` | 具体服务和绑定、唯一调用者、局部公共查询、等待时限 |
| 相关 soft/selftest 文件 | 以公共语义替换旧 UID 页表快照断言，保留执行身份及运输核验 |

执行 coding 时以 `rg` 的全部使用者为删除闭包：仅由 RM expected 使用的旧冻结/页复制彻底删除；若 UID record 内字段仍供调度、PMA/PMP、GPF/getGpa、split 实际观测、PPN history 或专项 audit 使用则保留，并注明运输/观测职责。禁止留下“仅兼容旧 RM”的历史页表回退。`capture_pmm_arch_reference_on_issue()`、UID record 内 `pmm_arch_reference[2]` 及其构造/copy/reset 调用在迁移自测后无其他用途，必须一并删除，不能继续每次 issue 复制两页而 RM 已不使用。

`read_access_translation_snapshot_for_rm`、`read_pmm_arch_reference_for_rm` 和旧 UID resolve/context API 的测试全部迁移。`read_translation_snapshot_for_rm` 若读取的是 RM 自有的已计算结果，保留其只读诊断职责，不能因名称相似删除。`read_tlb_entry_for_rm(key)` 可保留为公共 raw view 低层复制函数。

## 8. 验证、验收与文档同步

本轮不执行以下 coding 验证；实现时必须完成。

1. 静态检查：全部 RM 预期页查询无 UID 入参；无 snapshot/UID/completed fallback；readonly miss 不改变公共表、generation、随机状态和 token 账本；完整 VPN 不被隐式截断；package 无循环；`git diff --check`。
2. 框架自测：同 key 多 UID、已 WB 旧访问遇同 VPN 新 token、精确/范围/global/ASID/VMID、两阶段、sector/NAPOT、miss 不建表、C4 后旧页 miss/新 generation、CSR 更新的公共值。旧“清表后仍读 UID 历史页”的断言改为新公共合同。
3. 调度自测：一批多条 commit 零时间有界消费；deferred 不推进控制；bool=true 且游标不动不会循环；CHECK_STORE pending 阻止后续普通 Store admission，完成后释放且前后控制不互等；包含标记后立即普通 Store、实际 drain 晚于标记 terminal 两个子场景；无主 service 的 legacy、主 service 退出后的 actual 尾部、三类 256ns 超时及 reset 边界。
4. 保留并迁移 `memblock_virtualization_rm_selftest_vseq`、`soft_test_l2tlb_pbmt_csr_gate_sequence`、RM PBMT 和 atomic WB 等现有相关自测。UID/ROB/replay/reset 拒绝旧 actual 的测试继续存在，不能连同页表快照断言一并删掉。
5. 真实 DUT 专项：普通/FP Load、Store、HLV/HLVX/HSV、SPVP/dmode、MXR/SUM、PMM、跨页低高段异常、PF/AF/GPF/非叶 GPA、NC/MMIO、AMO/CMO、PPN reuse 别名、动态 CSR/fence 四范围和严格 PBMT B/C。保持原场景规模与成功/故障目标。
6. 原失败复测：dispatch smoke，seed `1682102589`，10000 请求，确认 UID120 后来的同 VPN token 不再造成 RM 缺参考；同时确认不是放宽异常或跳过比较。通过专项后才按当前回归规则恢复原 campaign；已知两类 RTL 缺陷仍按原排除清单处理，不在此修 RTL。
7. 新增或拆分可独立判定子场景时同步 `AI_DOC/seq` 的真实/soft 两类 CSV。编译、专项、回归必须按现有远端规则，方案评审通过不能写成仿真通过。

完成标准：上述能力全部保留；RM 不再依赖 UID 页表/CSR 快照；公共输入改变前旧前缀已消费；无新页表模型/第二消费游标；无运行期全主表扫描；真实 response C-2、fence C4、token 乱序/取消和 fault 地址取样合同均保持。

coding 后同步受影响的 RM 虚拟化/PMM、PBMT、L2TLB、dispatch 和控制 flow/plan/review。尤其更新 L2TLB 规则中的“UID 回填供 RM 取页”表述，保留仍存在的运输/观测用途；按项目规则同步相关长期入口。旧缺陷 E1 保护方案由本方案替代，不叠加实现 WB 水位保护。未完成实现和验证前 plan 保持 `undo`，回归维持原暂停状态。

## 9. 与初步 plan 差异说明

本章仅供评审，coding 依据为前文。

| 修改对象 | 修改前文字伪代码 | 修改后文字伪代码 | 功能影响 |
|---|---|---|---|
| RM 页查询 | UID -> 已冻结 CSR/PTE 或 UID candidate -> 期望 | 公共 CSR + VPN + 操作属性 -> 只读 canonical -> 期望 | 同 VPN 后续 token 不再破坏旧 UID 的期望输入 |
| 提交边界 | commit 前冻结每 UID 页；后台每 1ns 消费一条 | commit batch 后单点零时间推进前缀；控制前读同一游标 | 不增加每 UID 保存和 UID/L2 请求强绑定 |
| E1 已 WB 保护方案 | 同拍 WB 水位保护 issue-hit，再冻结给 RM | 删除 RM 冻结依赖，旧页由公共表与控制顺序保证 | 不实现额外 WB producer 水位，仅保留原实际事件合同 |
| PBMT 讨论项 | 拟将最终 PF/GPF 请求时固化公共表 | 建表基础故障一次固定；响应 C-2 与 RM 各自纯值推导 | 严格 PBMTE 切换、原表稳定及运输时序不削减 |
| PMM 独立参考 | masked 页必须 issue 时冻结 | 同一稳定公共 CSR 下只读现存 masked 映射 | 缺参考仍诊断；不借 DUT 地址或随机补建 |
| UID 观测 | 页表期望与实际身份混在冻结副本 | expected 页来源公共；UID actual、PMA/PMP 和运输身份保留 | 保留 replay、异常地址及后页实际优先级 |

新增公共查询和服务函数的抽象职责、源码级与中文伪代码见第 4、5 章；修改构造和地址 helper 的前后控制流见第 6 章。与“RM 一定在 ROB 提交时已同步完成”的理论假设相比，本方案明确补齐当前源码的实际调用顺序；使用原游标和原控制等待态保证该语义，不另建通知握手机制。
