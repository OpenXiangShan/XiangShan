# RM 公共上下文查询与控制解耦正式方案

状态：coding、文档及基础/专项验收完成，独立review PASS；正式20800次campaign尚未完成，后续按原manifest恢复。本实现plan归档do不代表全campaign完成。更新日期：2026-11-25。
版本：V2；主分支 `mem_ut_uvm_v2`；源码基线 `15101253e2874df71a3e8590d930a901d778a4d4`。
执行 worktree：`/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/.codex_memblock_rm_shared_context_20261124`。
范围：RM参考构造、只读查表、提交事实通知及CHECK_STORE实际观测边界；包含当前回归触发并经独立review的074/102及size测试夹具适配。不修改RTL、DUT接口定义或运行期参数。
本方案替代旧公共方案中“等待 RM 消费前缀后才允许 CSR/fence/屏障释放”的设计。
旧稿仅作本地历史文件名记录：`memblock_rm_shared_context_tlb_lookup_formal_plan_20261124.md`，不是本实现的必读依赖，旧控制耦合不实施。
独立评审：[本轮评审与问题闭环](../../rm_review_doc/undo/memblock_rm_shared_context_decoupled_review_20261124.md)。

## 1. 定位、专有名词与抽象功能说明

本方案是 RM 与观测接口重构。框架拥有激励、顺序提交、恢复、CSR/fence 和排空控制；RM 拥有参考推导和正确性比较。框架单向发布真实提交事实，RM 在零时间通知中立即从公共环境计算翻译参考；实际证据和顺序比较允许延后，不能阻止其他已经提交的指令取得参考。控制路径不读取 RM 游标、检查结果或等待状态。

| 术语 | 本方案含义及代码落点 | 示例 |
|---|---|---|
| RM / expected / actual | 参考模型、独立期望、实际观测；`memblock_rm` 和 `rm_ls_program_item_t` | 公共页表算出 PF，再与 WB 比较 |
| UID / ROB / batch | 主表编号、重排缓冲身份和一次批准的顺序提交批次 | UID10、11 同批按顺序提交 |
| commit / terminal / cursor | 提交事实、资源生命周期终态和 RM 顺序比较位置 | 已提交不代表 RM 已比较完成 |
| CSR / runtime latest / snapshot | monitor 发布的有效控制真值及一次局部副本；`mmu_csr_state` | SPVP 生效以 monitor 为准 |
| canonical / live / raw / generation / anchor | 公共原始映射、有效表、原始字段、映射版本和范围保存键；`tlb_entry_by_key` | 两个 VPN 命中同一超页 |
| VPN / GVPN / PPN / GVA / GPA / HPA | 虚拟页号、Guest 物理页号、物理页号及各阶段地址 | HSV 最终写 HPA |
| ASID / VMID / s2xlate | 地址空间、虚拟机及翻译路径选择 | 两阶段翻译同时选 VS ASID 与 VMID |
| exact / range / global / sector / superpage / NAPOT | 精确、范围、全局、扇区、超页和连续自然对齐页的既有匹配语义 | 保留有限范围索引 |
| fire / token / responder | 真实握手、每次握手的运输身份和 L2TLB 响应模型 | 同 key 两次 fire 保留两个 token |
| callback / sink / event | 零时间通知、仅接收通知的观察接口和不可变提交事实 | `on_commit(event)` 无返回许可 |
| reference plan / segment | 本条访问已经计算的参考结果集合和候选访问片段 | 首页结果及必要的后页候选，不保存 PTE |
| deferred / pending / watermark | 比较延后、待处理责任及实际观测生产水位 | WB 已到而同拍总线观测尚未归并 |
| checkpoint / overlay / backing | 固定边界的实际内存快照、实际写覆盖层和初始化基础数据 | 后续 Store 不改变旧 CHECK_STORE 快照 |
| owner / epoch / sample | 责任身份、执行或复位代次及采样编号 | 同 UID 重发不能混用旧实际证据 |
| barrier / drain / legacy / topology | 框架屏障、排空、兼容入口和运行拓扑 | 旧访问排空后 CSR 切换不等 RM |
| replay / redirect / flush / WB / LSQ | 重放、重定向、冲刷、写回及访存队列 | 未提交的冲刷实例不生成提交参考 |
| LDA / STA / STD | Load 写回、Store 地址及 Store 数据通路 | HSV 地址与 STD 数据独立 |
| PMM / SPVP / dmode / MXR / SUM | 指针掩码、特殊访存身份、普通有效访存身份及权限控制 | HLV 用 SPVP，普通 Load 用 dmode |
| PBMT / PBMTE / C-2 / C0 / C4 | 内存类型及使能、响应适用的延迟 CSR、fence 观测与四拍失效边界 | 不为 RM 推迟 C4 |
| PF / AF / GPF / GAF / nonleaf / getGpa | 页故障、访问故障、Guest 故障、非叶页表访问及补充 GPA 请求 | GPF 的期望 GPA 由原始 S1 独立推导 |
| PMA / PMP / NC / MMIO | 物理属性、物理权限、不可缓存和设备访问 | 保留访问时权限与实际路径观测 |
| AMO / CMO / LR / SC | 原子、缓存维护、保留读取和条件存储 | SC 失败不写内存 |
| soft / CHECK_STORE | 框架自测和 Store 最终效果检查标记 | 同一程序可有多个检查边界 |

新增名称均为计划接口；已有名称以当前源码为准。后续函数章节先给抽象职责，再给控制流。控制独立指不存在 RM 到框架控制的反馈；同步通知带来计算调用关系，但不建立时序握手或放行依赖。

## 2. 主流程

```mermaid
flowchart TD
    A[monitor 发布 CSR / WB / 总线事实] --> B[现有后端批准并应用顺序提交]
    B --> C[每条提交设置 rob_commit 后立即 publish_commit_event]
    C --> D[RM on_commit 零时间只读公共 CSR 和 VPN 页表]
    D --> E[保存派生 reference plan 或明确参考错误]
    E --> F[返回框架 原退休 / fault 恢复 / 提交游标继续]
    F --> G[原排空条件满足后执行 CSR / fence]
    G --> H[monitor 生效 / C4 失效 原屏障释放]
    E --> I[RM 后台按原顺序游标取参考及实际证据]
    I --> J{实际证据齐全?}
    J -->|否| I
    J -->|是| K[选择候选异常 / 数据比较 / 单次记账]
    L[CHECK_STORE 原 flushSb 和 L2 排空] --> M[实际生产者确认 drain / 观测边界]
    M --> N[零时间冻结实际 overlay checkpoint]
    N --> B
    N --> O[RM 后续用固定 checkpoint 比较 不读 live]
```

函数调用 Flow 图整体文字伪代码：

```text
1. 框架按原 monitor、后端同拍帧和顺序提交规则批准提交。
2. 在每条 status.rob_commit 由零变一的已批准位置，立即发布身份完整的提交事件。
   观察接口同步通知 RM；RM 立即取得一次公共 CSR，并只读查询本条所需公共页表。
   计算地址、权限、PBMT 和异常地址候选；缺参考保存明确错误或未选候选缺失标记。
   无等待、无返回 ready、无根据 RM 结果撤回提交。
3. 框架照常退休、关闭 UID 翻译候选和恢复 fault；CSR/fence 按自身排空条件推进。
   不查询 RM 的 current_uid、pending、比较成功或失败。
4. RM 后台只按顺序消费已捕获结果。缺实际证据则本次停止比较，下一次有时序轮询重试。
   后续提交通知仍能为其他 UID 取得参考；比较重试不能再次查公共 CSR 或页表。
5. CHECK_STORE 在原排空步骤完成后，由实际内存生产者确认可读边界并冻结稀疏 overlay。
   快照就绪是框架实际事务完成条件，独立于 RM；随后照常提交标记、释放屏障。
   RM 到该标记时使用对应快照完成 Store/SC 最终效果比较，然后释放只读引用。
```

顺序例子：UID10 已提交、RM 比较等待；UID11 随后提交且参考已经捕获；UID12 满足旧访问排空后切换 CSR。不存在 UID10 未提交而 UID11 已提交。

## 3. 数据权威与最小接口

### 3.1 公共 CSR、页表和基础故障

沿用唯一 `common_data_transaction::mmu_csr_state` 和 `tlb_entry_by_key`。CSR monitor latest 与 semantic raw 共享原序号幂等更新；首份有效 CSR 前不开放访存。key 保持 VPN/ASID/VMID/s2xlate，不增加 UID、root PPN 或 CSR 序号；根/ASID 复用仍按既有维护，不把任意 CSR 更新解释为清表。

新映射 `fill_faults()` 只随机一次基础 PF/AF/GPF/GAF，保留权重、优先级、阶段收敛、PTE 合法化、only-S2 越界和 PPN reuse。同 generation 不改写公共 PTE、PPN、PBMT 或基础故障。RM 查询不得调用随机建表接口。

### 3.2 新增对象及生命周期

| 对象/接口 | 输入、内容、所有者和清理 |
|---|---|
| `memblock_commit_observer` 抽象接口 | 在 `seq_pkg` 中紧随 `memblock_dispatch_types.sv`、先于status/common声明；虚函数 `void on_commit(memblock_commit_event_t event)`；无 RM 类型依赖、无 ready/ack |
| `memblock_commit_event_t` | 非packed struct或值对象，只含事实：UID、ROB、dynamic/reset/issue epoch、replay、commit sample、提交种类及可选checkpoint class handle；不得将含class handle的事件声明为packed struct；不含期望或PTE |
| common 的 observer handle、`publish_commit_event()` | env connect 绑定一个只接收事实的实现；连接不随普通数据 reset 清除；真实 dispatch admission 前确认必需连接已建立，禁止运行中等待绑定 |
| `read_shared_mmu_context_for_rm(hyperinst, context)` | 无 UID，提供一次调用内公共控制值；不承担执行身份查询 |
| `resolve_shared_tlb_entry_for_rm(vpn[51:0], context, entry, page_context)` | 无 UID，只读原始表；context 为输入，page_context 独立输出 |
| RM 的 `commit_reference_by_uid` | 只存本次已提交执行实例的派生 reference plan、必要冻结操作数及诊断；不含 CSR/PTE 或其 class handle；比较消费后删除 |
| `memblock_store_checkpoint` | 只读实际 overlay 行数据、有效及 corrupt 掩码，附 owner/reset/UID/代次/sample/drain 身份；实际生产者构造，事件传递，RM 比较后释放 |

不新增 plus/cfg、RM 前缀门禁、第二期望页表、RM 控制许可或框架到 RM 的进度查询。UID 派生结果存储不是 UID 查页：每条提交只在当前公共环境中算一次，后续不使用 UID 找旧 CSR/PTE。

### 3.3 派生结果必须覆盖的内容

`reference plan` 复用/拆分现有 `rm_ls_program_item_t`，冻结主表及 STD 操作数、指令解码、执行身份和访问几何；每个候选片段保存地址有效掩码、HPA、PBMT、权限结果、前置/翻译/PMA-PMP 故障、适用 VA/GPA/nonleaf、PMM 独立比较结论及缺失状态。标量/当前原子最大 16 字节，普通几何最多跨两页；CMO 保持原专用地址合同。主访问最多两页，PMM 独立 masked 架构参考另最多两页，总上界为两组各两页，不以“仅两页”限制全部独立责任。

实际 NC/MMIO、低段数据错误等尚未齐时，不提前定死最终异常优先级。将首页终止和继续后页两种候选的已计算结果保存，稍后只做选择及总线故障合并，不保留 raw entry/CSR 用于重算。

后页公共项不存在可暂记为“候选缺失”，而非当场报告整条错误。后续证明首页独立故障已终止访问时，不要求该后页存在；实际证明必须访问后页却候选缺失时，报告参考缺失，禁止事后补查、随机建表或读取 UID/completed 历史页。首页必要参考缺失立即记录错误，不影响已批准提交。

UID actual、PMA/PMP 的既有访问时参考、getGpa、split 和总线身份记录继续保留；这些不作为 expected 页表来源。PMM、异常地址独立检查不得用 DUT 实际 PA/GPA 反推期望。

## 4. 公共只读查询与派生参考

### 4.1 `read_shared_mmu_context_for_rm()`

抽象功能描述：RM 在收到本条提交事实时取得本次计算适用的公共控制视图。它不等待 monitor、不查页、不改变框架调度。

源码级伪代码：

```text
context = 空
若 reset 或尚无有效 runtime latest：返回 NOT_READY
按原共享序号幂等应用 monitor latest，不消费其他订阅者队列
从公共 mmu_csr_state 复制一次控制字段到局部 csr
复制 priv/SPVP、PMM/MXR/SUM/PBMTE、satp/vsatp/hgatp 等原所需字段
按主表联合解码的 hyperinst 调 csr.expected_s2xlate(hyperinst)
返回有效局部 context
```

中文文字伪代码：先确认真实 monitor 基线存在，再刷新并复制公共镜像；自动创建的全零 CSR 对象不算有效。特殊访存属性来自 fuType/fuOpType 联合解码，执行身份和采样信息另取实际标量记录。本函数未就绪时由 RM 固定记录缺参考，不等待未来上下文。

### 4.2 `resolve_shared_tlb_entry_for_rm()`

抽象功能描述：RM 使用本条局部公共控制和完整 VPN，只读查找现存公共映射，为当前候选计算提供原始局部输入。它不创建映射、不改变随机状态或 token 生命周期。

源码级伪代码：

```text
由只读 context 重建局部 csr，page_context 初始化为 context
用 csr.make_lookup_key(vpn, s2xlate) 构造请求 key
复用 find_existing_l2tlb_entry_by_req_with_snapshot 的 exact -> range/global 查找
  finder VPN 由 38 位扩成 52 位；responder 38 位输入显式零扩展
未命中：返回 MISSING，不回退 completed 或 UID 历史
命中：显式复制 canonical 到局部 entry，填独立 page_context 的 request/anchor/generation
用原 derive_tlb_request_fields 求成功路径派生 PPN；故障不清 raw S1
返回 FOUND；本次计算结束后不保留 entry/context
```

中文文字伪代码：先构建 key，再复用有限范围桶与 global、VMID、sector、超页和 NAPOT 规则。保持原 64 位地址至 PMM/前置检查完成；不能提前截断只为匹配接口。每个不同 VPN 查询一次，同页字节复用局部结果。故障下普通 PPN 无效也要保留本次 GPA 算法所需 raw 字段，但不能存入长期结果。

### 4.3 `observer_capture_commit_reference()`

抽象功能描述：RM 在提交回调中为本条执行实例产生不依赖未来公共环境的派生参考。其结果与 RM 顺序比较游标无关，不进行 committed overlay 的顺序写记账。

源码级伪代码：

```text
读取当前主表、状态和冻结 STD；校验事件执行身份，保留本次所需标量
分类普通/FP Load、Store、HLV/HLVX/HSV、AMO、CMO 或无翻译控制标记
无翻译标记：保存 OTHER 派生项及可选 checkpoint，立即返回
取得一次公共 context；缺必要输入则保存明确错误结果并返回
按主表 raw 地址及实际 request_fullva/request_valid/checkfullva 标量重建原地址合同
用 SPVP/dmode、PMM、MXR/SUM 计算前置异常；前置已终止则不查页
Bare 保持物理直通；分页只读查询必要首页及可能后页，计算候选结果
  每页用公共 raw + context 计算权限、PBMT、HPA、PMA/PMP、VA/GPA/nonleaf
  后页缺失保存候选 MISSING，不根据当前未归并 actual 决定是否必须报错
PMM masked 架构地址若需独立页，仍用同一 context 只读查询并保存结论
保存派生结果与冻结操作数；丢弃所有局部 CSR/PTE
```

中文文字伪代码：本函数只处理通知携带的这一条，不沿 `current_uid` 扫描，前一条等待不影响本条计算。HSV 使用 src_0 地址、imm=0，数据使用冻结 STD；普通 Store 保留原数据入口语义。AMO STD、pdest 或 CMO 实际事实如果尚未归并，将其校验移至后续证据阶段，不得阻止当前翻译计算。读取实际执行几何只用于确定本条访问身份和路径，不能抄实际异常作为期望。PMA/PMP 保留原 sample/代次合同，所需控制派生在回调内完成。

### 4.4 PBMT、PMM 与 Guest 异常地址

抽象功能描述：既有纯值 helper 在捕获阶段用同一局部公共控制推导权限及异常地址，输出可延后比较的结果；responder 的运输时序独立保持。

源码级伪代码：

```text
PBMT：基础 fault_effective 保持原单故障选择；不把 fault_raw 全部 OR
s2xlate 0/1/2/3 分别用 S1m / S1h / S2m / S1h+S2m 的 PBMTE
active stage PBMT 非零而使能关闭：局部 force PF/GPF，不回写 canonical
responder 仍在响应选择时采用响应 sample 的 C-2 CSR 并冻结 token response
PMM：observer_check_pmm_arch_reference 增加局部 context 输入
  用原地址掩码和扩展；masked VPN 范围不足则只读查公共 masked 页
  保存 MATCH/MISMATCH/MISSING 及架构 PA，禁止用 actual PA 建参考
GPF：observer_compute_guest_fault_address 用当前 raw S1 的 level/sector/NAPOT
  only-S2 从故障子访问有效地址求 GPA；两阶段分别推 leaf/fake/nonleaf 地址
  每个候选保存适用 VA/GPA/nonleaf，后续只选择，不能重读公共控制
```

中文文字伪代码：PBMT 是当前使能的确定性增量，不能永久写回公共表，否则后续使能无法恢复。普通串行真实业务从访问至提交参考捕获期间保持公共上下文稳定；纯 L2 运输专项允许独立测试 C-2，不强行等 RM。PMM 不仅屏蔽高位异常，还保持独立架构地址证明。故障地址的 actual 继续由原 fault head、ROB、代次和指定采样边界关联。

## 5. 提交事件接入与控制独立

### 5.1 `publish_commit_event()` 与 `on_commit()`

抽象功能描述：common 在真实提交已获批准且身份尚未回收时发布事实；RM 观察实现接收并计算参考。通知不判断提交资格，不返回检查许可，不修改 DUT 输入或框架控制状态。

源码级伪代码：

```text
publish_commit_event(uid, kind, checkpoint):
  从当前 status 构造复制值事件，绑定 ROB/代次/commit sample
  observer.on_commit(event)：同步零时间调用，不含等待，不按其错误撤销提交
on_commit(event):
  复用提交producer的已批准/applied和资格守卫保证一次通知；未消费map已有同实例时不重算
  已消费后的重复事件视为publisher基础生命周期错误，不走重新公共查页补捕获
  observer_capture_commit_reference：计算本条派生结果，含错误也保存；使用本地错误结果，不污染其他UID的比较状态
  在 RM 私有 map 登记；捕获错误的code/text随本UID结果保存，不覆盖老UID正在比较的ls_model.last_error
  不读取前一条是否比较完成，不消耗后台等待预算
```

中文文字伪代码：env connect 绑定具体观察实现，抽象类型在 common 之前声明以避免 seq/env package 环依赖。实现可前置声明 RM class，再在完整类后定义转发方法。事件回调没有时序控制语句；不能 enqueue 一个仅含 UID 的待捕获任务等后台再查询公共环境。未绑定属于真实业务启动配置错误，admission 前报告，不在运行期建立 ready 等待。通知顺序来自唯一顺序提交producer；若需诊断已消费重复事件，使用原提交事实或受原debug开关控制的审计，不新增第二顺序比较游标。没有真实提交的纯运输拓扑不伪造回调。

### 5.2 真实发布点

抽象功能描述：`lsq_commit_handler` 在已批准提交的所有路径统一发布事实，然后沿用原退休和恢复行为。它不改变原同拍后端输入组合、提交顺序或冲刷范围。

| 源码函数/分支 | 发布位置及顺序 |
|---|---|
| `mark_rob_commit_uid()` | 原 freeze 删除；设置 rob_commit 和时间后通知，先于 `try_retire_committed_uid()` |
| `mark_fault_rob_commit_uid()` | 设置 rob_commit 后通知，先于 quiesce/候选关闭和退休；地址 actual 可晚到 |
| `mark_control_rob_commit_uid()` | 设置提交标记后通知，先于 control retire；CHECK_STORE 必须携已冻结快照 |
| `apply_sampled_backend_cycle()` 普通批次 | 每个已批准 UID 按顺序设置提交后通知，先于各自退休；不在 batch 全结束后补捕获 |
| 同函数 control 分支 | 与直接 control 提交同一通知合同 |
| 同函数 fault 分支 | 与直接 fault 同一合同；原地址 frame 入队、fault token 和恢复顺序保持 |

源码级伪代码：

```text
保持原资格/preflight；未批准不通知
对已批准的每条 UID：
  设置 status.rob_commit=1，记录原时间
  publish_commit_event：只发布事实并同步捕获该 UID 的参考
  原 freeze 处的等待候选改为 cancel_waiting_uid_tlb_record_for_uid
  原 LSQ/退休/fault quiesce/控制及游标更新继续
frame.applied 防止同帧重复应用；实际 token 仍独立完成
```

中文文字伪代码：原四处 `freeze_access_reference_for_rm()` 不再保存历史页；通知必须位于会清理身份/实际标量的动作之前。候选关闭只针对 WAITING 的 UID 匹配索引，不删 record 身份、首发 sample 或真实 token。GPF 的 getGpa 提交前回填、迟到异常地址队列保持。coding 用 `rg` 复核全部 `rob_commit` 设置点；构建/reset 的清零不是事件，soft 手工提交须显式发布事实，不保留轮询补捕获通路。

### 5.3 CSR/fence 各入口

抽象功能描述：原 `service_active_control_barrier()`、`csr_old_context_drained()`、动态 CSR worker 和屏障释放仍仅使用框架活动资源、后端事实和控制完成条件。它们不参与 RM 检查。

源码级伪代码：

```text
普通控制：保留 WAIT_OLDER_ROB_COMMIT 和原框架排空条件
special/legacy CSR：保留 csr_old_context_drained 与原首次副作用顺序
HFENCE/HINVAL/SFENCE：按原地址/ID范围发出，C4 按期删除公共映射
CHECK_STORE：只增加第7章的实际排空/快照完成条件，不等待比较
release_control_barrier_after_terminal：保持原框架终态/owner/队列条件
PBMT B/C专项：B 原 terminal 后切换；B 的提交通知已捕获旧参考
启动期：保持首份有效CSR基线；无旧访存参考需等待
```

中文文字伪代码：所有真实 CSR/fence 场景在旧访问生命周期排空后才改变环境；顺序提交通知已经在其之前返回。CSR 内部维护 fence 沿用同一 owner；不推迟 C4 或 responder C-2。原控制等待仅为 DUT/框架事务，没有 `rm_prefix_consumed`、RM service owner 选择或 RM ack。手工真实访存场景同样必须保持原先的上下文串行合同；纯运输测试不按真实 RM 程序处理。

## 6. RM 顺序比较与等待

### 6.1 `observer_process_current_commit()`

抽象功能描述：后台 RM 按既有顺序游标消费提交时已经得到的派生参考，结合实际证据完成原数据、异常、原子和缓存维护检查。它不再承担公共环境查询。

源码级伪代码：

```text
服务已固定期望的异常地址尾部；通过6.3共用helper初始化RM程序，NOT_READY正常延后
若有 CHECK_STORE 比较待处理：用对应 checkpoint 完成比较，不读 live
读取 current_uid 的提交状态和已捕获 reference plan
未提交：返回；已提交缺事件：报告事件合同错误，不轮询构造参考
CMO fault：保留既有 terminal 条件；不取消提前捕获的翻译结果
汇入截至提交/WB边界的实际路径事实；尚未到观测水位则返回，下一轮重试
由 reference plan 选择低段终止/后页候选；缺必需候选才报参考缺失
沿用 original actual 采集、低段数据错误、NC/MMIO、PMA/PMP和异常优先级
一次 add_item/commit 完成顺序数据模型记账、Store overlay及异常比较
若游标推进：CHECK_STORE的checkpoint先移交原observer_check_store_pending配套handle，
  再删除本UID reference；故障地址只保留固定expected item至actual到齐
CHECK_STORE 在本标记处先完成固定快照比较，再允许 RM 自身游标消费后续效果
```

中文文字伪代码：将 `observer_build_commit_item_with_observation()` 拆成第4章的即时参考捕获和本章的证据选择/最终 item 构造。后者只能读取派生结果、冻结操作数、现有历史 actual，不能调用公共 CSR/PTE 接口。实际事实的独立来源、原 denied/corrupt、跨页优先级、缺 WB 报错语义、SC no-write、AMO/CMO effect 保持，不抄 WB 异常决定期望。

现有 `observer_try_apply_first_split_data_error()` 仅在消费阶段用独立总线证据决定是否选择首页终止候选；其 deferred 不丢弃已算参考。`observer_capture_load_backing()`/atomic 仍读取初始化 backing 而非 live overlay；保留其初始化数据稳定合同。committed overlay 的期望侧只由既有顺序模型更新，回调不提前应用年轻 Store。

### 6.2 `observer_poll_process()` 与生命周期

抽象功能描述：RM 唯一后台顺序消费者持续汇入实际事实并推进已可判定的比较；提交回调只负责参考捕获，因此不存在两个比较调用者竞争。

源码级伪代码：

```text
每次现有1ns轮询：
  observer_service_path_facts：只消费已发布完整sample的被动总线/CMO批次
  observer_process_current_commit：按原单条顺序消费
  保持1ns时序等待；主dispatch不调用比较、不登记RM service owner
复位：清本次派生map/比较pending/快照引用；连接handle保持
结束：check_phase审计未消费提交参考、Store checkpoint、异常地址和原程序游标
```

中文文字伪代码：后台保留原频率，不因提交批次新增轮询加速机制；参考捕获与比较的职责分开，且回调不含阻塞操作。新增共用零时间 `observer_ensure_program_initialized()`：首次捕获或首次轮询均用它验证 main_count 并配置原模型，已配置时只验证不清空；不得由晚启动的轮询初始化删除已捕获结果。保留三类原有 256 次等待预算及原每 1ns 一次的消费频率；提交回调不调用比较或消耗等待次数，不引入主 service 加速轮询。诊断沿用原错误规则；不清错、不跳过比较以换取控制前进。

### 6.3 `observer_ensure_program_initialized()`

抽象功能描述：提交观察者与后台比较共用一次程序初始化，使先到的提交参考不被后台启动覆盖。函数只配置 RM 自有程序，不控制框架时序。

源码级伪代码：

```text
读现有framework view，检查主表ready、main_count和reset身份
尚未配置：调用ls_model.configure(main_count)，建立原游标/等待初值，返回成功
已经配置：验证main_count/当前运行身份相同，不清map、pending或游标，返回成功
主表尚未ready：返回NOT_READY，不配置、不报错
已经配置后计数/运行身份冲突：返回ERROR，保留原状态，不重建程序
```

中文文字伪代码：`on_commit` 在保存本条派生参考前调用本函数，后台初次轮询也复用它。helper区分READY/NOT_READY/ERROR：后台在正常启动未ready时静默延后1ns；真实提交回调遇NOT_READY则固定记录必要合同错误，因为真实提交不能早于主表建立；ERROR按原错误流程报告。已配置时只作原模型必要的身份验证，不能执行原初始化块中的清空动作。普通 reset 按原支持边界显式清 RM 数据并开启新运行；env连接不随之丢失。纯soft构造程序在测试setup中提供同一主表/计数，禁止默认空程序吞掉真实提交通知。

## 7. CHECK_STORE 实际边界

### 7.1 `capture_store_checkpoint()`

抽象功能描述：实际内存生产者在 CHECK_STORE 的 Store 排空边界冻结实际写结果，供之后的检查读取。它不询问 RM 要比较哪些地址，也不等待 RM 返回。

源码级伪代码：

```text
CHECK_STORE 原 flushSb -> SB empty -> L2 ASSERT/done-high -> RELEASE/done-low 完成
保持现有后续 admission 屏障，等待实际生产者自身的可读/排空事实
控制service通过source尝试取得当前完整sample边界；确认两路producer已完成本拍且无待提交写batch
capture_store_checkpoint(owner, sample, drain_epoch)：
  新建快照对象，复制 write_overlay_mem / byte_valid / corrupt 三个稀疏表
  复制覆盖 valid 或 corrupt 的全部行，不受RM expected地址集合影响
  标记完整、保存owner/reset/UID/动态代次/sample/drain身份；此后只读
同步返回完整checkpoint；原控制记录release completion后进入CONTROL_COMMIT_READY
标记提交事件传只读handle，原控制退休并释放屏障，不等RM消费
```

中文文字伪代码：保留既有 `get_dcache_overlay_readiness_for_rm()` 对其他调用者的语义；checkpoint source直接读取实际aggregate构造结构排空事实，不由框架调用RM类获得readiness。checkpoint采用独立的实际结构排空谓词，不要求旧read_ready中“corrupt计数为零”的数据无错条件；还需共享内存生产者将该sample的写入、NC/MMIO完成和分片全部应用。不能用 L2 done-low 单独代替观测完成，不能复制尚在变化的 live map 后再靠 RM 检查补救。source包装实际事实层：两个producer先各自在本拍事实服务末尾发布水位，控制service调用source时只在两路水位齐后同步冻结；若调用较早则本轮返回未完成，下轮重试。因此不依赖同拍UVM task执行先后，不另建producer请求队列。

每个 CHECK_STORE 仅冻结一次，主循环轮询只查询 owner 键的完成事实，不能反复复制全表。单次成本与当前实际稀疏 overlay 行数成正比；这是低频边界事件，不是每拍/每 UID 扫描。避免新增写历史版本系统或 copy-on-write。多个未消费边界各持有独立快照，比较后释放；不得用固定数量覆盖旧快照。采用一次性引用移交：source首次捕获后仅为当前owner缓存，control状态持有同一只读handle；真实提交事件同步交给RM保存后，框架立即清source该owner缓存、control状态及临时event引用，再执行原退休/释放。清理只表示事实已交付，不等RM ack；RM成为唯一长期持有者，最终比较或本运行reset清掉后GC可回收。没有绑定真实观察者属于启动配置错误；soft假观察者自行承担已接收引用。check_phase检查RM残余，框架结束审计未交付的owner快照。原支持的 reset 清对应旧 epoch 快照；实际 admission 后 runtime reset 不扩张原支持边界。

### 7.2 实际生产水位和类型依赖

抽象功能描述：实际内存事实层为框架提供与 RM 无关的边界完成证明。DCache 与 Uncache 各自发布本拍事实处理完毕的位置，由共同的只读 helper 判断是否可冻结。

源码级伪代码：

```text
Uncache：复用现有 uncache_history_sample_watermark；reset清零，完成本拍A/D事实后更新
DCache：新增 dcache_history_sample_watermark，在本拍A/B/C/D/E、service_l2_flush、
  shared batch/aggregate相关处理结束且下一send item可能阻塞之前更新为edge_sample
两个水位同时保存/验证当前reset epoch
在service_check_store_control的WAIT_L2_FLUSH_IDLE分支确认本owner新鲜done-low后：
  保留原lifecycle precheck，取当前已发布全局sample S
  调source.try_capture(owner,S,out checkpoint)，未齐直接返回并保持该等待态
  source对同owner已捕获快照直接返回原handle；首次捕获按以下条件检查：
  要求两个实际producer水位均等于S（同一CSR sample锚点，不取不同时刻字段拼成边界）
  要求实际结构排空：aggregate已published、owner_valid、observer_ready，resident_line_count=0、
    pending_writeback_count=0、dcache_incomplete_fragment_line_count=0、无c_assembly_pending
  允许稳定observed_corrupt_line_count非零；corrupt掩码进入快照由RM按原规则检查
  要求dcache_write_batch和uncache_write_batch均为空
  若尚未齐则返回未完成，保持框架原控制屏障，下一次control service取新S重试
  若齐则同步复制三份overlay map并返回owner绑定handle
  control保存handle、记录原release completion并进入CONTROL_COMMIT_READY
禁止在快照helper中主动调用commit_shared_mem_write_batch
```

中文文字伪代码：现有 `begin_shared_mem_sample($time)` 只在物理采样时刻变化时提交上一时刻的写 batch。本拍新接受的写留在原 batch，必须由下一 sample 的原流程自然提交；快照不能提前提交改变同拍读写语义。两个水位齐且 batch 空时，当前值覆盖全部本边界已处理的实际写，不受两个 producer 的 delta 执行先后影响。DCache分片/resident/pending继续由实际aggregate和原fragment计数判断，不能仅凭done-low宣称结构排空。稳定corrupt数据不是运输仍未完成：允许其入快照，由RM明确比较失败；否则把corrupt计数纳入控制等待将永久挡住标记，无法报告检查错误。

类型落点：`memblock_store_checkpoint` 值对象在 common 和 control service 前声明，其局部 packed typedef 明确采用与现有 `mem_access_base_sequence` 相同的位宽：行键38位、行数据8192位、掩码1024位；这些类型当前定义在后者类内，不能误称来自 `memblock_dec`，也不能在前置文件引用尚未定义的类。快照字段为三份packed值关联数组，不引用live类句柄；复制时使用位宽相同的值赋值。原 `memblock_commit_observer.sv` 可同文件声明checkpoint及轻量抽象 `memblock_store_checkpoint_source`，后者只提供实际 `try_capture(owner, boundary_sample, out checkpoint)`，无RM依赖。`mem_access_base_sequence` 定义之后提供具体source包装实际水位、aggregate和map拷贝；env connect将source绑定到common。control service通过该类型化source取得实际快照，避免其在seq_pkg较早include时直接引用后定义的mem_access类。source只返回实际事务完成事实，不是RM ready；同owner完成后复用同一不可变handle，不重复拷贝。

当前两 responder 在真实 CHECK_STORE 拓扑均启动，禁止将缺少必要 producer 的0水位解释为完成。纯软件自测可绑定提供明确完成事实的source；不运行 CHECK_STORE 的拓扑无须建立此source。生产者自然完成退出时须保留最后水位及完成事实至当前program结束；运行期reset按原合同清除旧epoch。

### 7.3 `observer_check_final_store()`

抽象功能描述：RM 到 CHECK_STORE 标记时，将此前顺序 Store/SC 效果与该标记固定的实际快照比较。比较进度只影响 RM 内部消费。

源码级伪代码：

```text
取得本标记事件的完整checkpoint；缺失/身份不符报告合同错误，不回落live
按现有 expected Store entry / SC no-write obligation 遍历所需地址
从checkpoint读对应byte及valid/corrupt，保留原比较和错误报告
空overlay可以是合法完整快照，但普通成功Store/AMO写效果仍必须具有全部required byte且无corrupt，缺字节保持原RM_LS_ERR_OVERLAY_BYTE_MISSING
仅SC no-write obligation沿用原overlay absent/backing或双方absent规则；普通写禁止fallback backing
完成后清本标记pending及其checkpoint handle；继续RM后续顺序消费
```

中文文字伪代码：修改 `read_store_final_for_rm()` 的最终检查调用为显式 checkpoint 只读输入，其他诊断 live API 可保留但不能被此路径调用。RM 不再等当前 live readiness，也不因后续 Store 更新 live 数据而改变旧边界结论。快照完整只说明边界已固定，不代表缺失的Store效果合法；成功Store写值即使等于初始化backing，也必须证明实际写效果存在。实际快照不是 RM expected 内存：它来自原 responder 事实，绝不能用期望值填补实际缺失。

## 8. 删除与保留、源码落点

以下以 `mem_ut/ver/ut/memblock/` 为基准。

| 文件/对象 | 最终修改 |
|---|---|
| `seq/base_seq_help/common_data_transaction.sv` | 无UID公共查表、finder扩宽、事实观察接口绑定及发布；删除 RM 历史 snapshot；不新增 RM prefix gate |
| `seq/base_seq_help/memblock_rm_readonly_api.sv` | 公共只读 context/page API；实际执行标量身份独立保留；checkpoint只读API |
| `seq/base_seq_help/memblock_tlb_entry.sv` | 删除 `memblock_rm_access_snapshot_t` 及仅为 RM expected 存在的 PMM 页副本 |
| `seq/base_seq_help/lsq_commit_handler.sv` | 六类真实提交位置统一通知，四处freeze替换；提交资格、frame、redirect保持 |
| `seq/seq_pkg.sv`，待新增 `seq/base_seq_help/memblock_commit_observer.sv` | dispatch_types后、status/common前声明事实事件/观察接口；按现有mem类型include顺序定义checkpoint，必要时前置声明，避免package环 |
| `env/src/memblock_rm/memblock_rm.sv`、`rm_ls_core.sv` | 捕获派生reference plan与顺序比较拆分、结果生命周期、原等待预算、checkpoint消费 |
| `env/src/memblock_env.sv` | connect时绑定单向观察实现，无框架到RM进度查询 |
| `seq/base_seq_help/mem_base_sequence.sv` | 实际producer末尾发布水位，source同步冻结checkpoint与结构排空事实，不依赖RM |
| `seq/base_seq_help/memblock_control_barrier_service.sv` | CHECK_STORE消费实际checkpoint完成事实；CSR/fence不新增RM条件 |
| `seq/base_seq/memblock_dynamic_csr_change_sequence.sv`、PBMT toggle sequence、主dispatch | 检查原串行排空与通知覆盖；不新增RM等待/owner；必要的场景自测迁移 |
| 相关 soft/selftest | 手工提交显式发布事件；迁移旧UID snapshot断言，不保留后台补捕获 |

删除闭包以实际 `rg` 使用者为准：删除 `rm_access_snapshot_by_uid`、`freeze_access_reference_for_rm/get_rm_access_snapshot`、旧 RM UID context/resolve/snapshot API、`capture_pmm_arch_reference_on_issue()`、UID record 的 `pmm_arch_reference[2]` 及仅用于这些对象的构造/copy/reset/测试。禁止空壳兼容、fallback或双模式。

仍供调度、PMA/PMP、GPF/getGpa、split实际观测、PPN history、token运输和实际首发sample使用的UID record字段必须保留。`read_dut_load_instance_for_rm()`不再为期望复制整份页。后页 completed payload 不再提供 expected；独立actual split NC/MMIO继续保留。`read_translation_snapshot_for_rm()`若只读RM已经计算的结果，可保留诊断用途。

旧方案尚未coding，因此 `memblock_rm_commit_service`、`service_committed_prefix()`、`prefix_consumed()`、`rm_prefix_consumed()`及主/后台owner切换均不实现。`csr_old_context_drained()`与普通屏障释放不新增RM条件。

## 9. 验证、验收与文档同步

本节为执行前验收要求；本轮已获准 coding，实际执行状态见 implementation review。

1. 静态：expected查页无UID、无历史fallback、readonly miss不建表/不改随机和token账；VPN完整；派生map不含CSR/PTE；消费路径无公共环境读取；所有真实提交发布覆盖；package无环。
2. 解耦自测：UID10已提交但actual延后，UID11同/后批提交立即获得旧环境派生参考；UID12按原条件切CSR/fence，RM游标可仍在10；之后比较10/11仍使用原结果；无RM状态被框架读取。
3. 边界自测：首页错误导致未访问后页且公共后页缺失；必须访问后页而缺失报错；迟到低段错误/后页NC优先级；实际水位未到不误判；不靠WB异常选择期望。
4. CHECK_STORE：标记后立即普通Store覆盖同HPA、连续两个标记、空快照及普通成功Store缺byte即使值等于backing也必须失败、corrupt-only行、SC no-write、观测延后、DCache/Uncache delta顺序互换及最后一拍写batch未提交，旧边界比较仍正确；RM任意延后不阻止控制；快照只生成一次且无live fallback。
5. 迁移并保留 virtualization/PMM/PBMT/atomic WB 和 L2生命周期现有自测；reset/执行代次拒绝旧actual；exact/range/global/ASID/VMID/sector/NAPOT；只读miss；C4原时刻失效、新generation、完整masked VPN。
6. 真实DUT专项：普通/FP访存、HLV/HLVX/HSV、SPVP/dmode、MXR/SUM、PMM、两阶段/GPF/nonleaf、跨页、NC/MMIO、AMO/CMO、PPN reuse别名、动态CSR/fence四范围、严格PBMT B/C，保留原规模和成功/故障目标。
7. 原失败：dispatch smoke，seed `1682102589`，10000请求；确认UID120不再因后续同VPN token丢失期望，且比较未放宽。专项和实现review通过后按原规则恢复campaign，排除既定两类RTL问题；不修改RTL。
8. 远端重新编译和仿真按项目规则；新增独立子场景同步真实/soft CSV。方案PASS不代表实现或仿真PASS。

完成标准：完整保留权限、异常地址、数据、PMM、跨页、AMO/CMO等检查；无UID期望CSR/PTE；框架不以RM状态作控制条件；参考捕获在公共环境变化前完成；比较重试不重查页；CHECK_STORE边界固定；C-2/C4/token运输和原故障恢复保持。

coding同步对应RM、虚拟化/PMM、L2TLB、dispatch/control/check_store flow及源码review。更新L2TLB规则中UID回填只为剩余运输/实际用途的表述，并按规则维护入口。旧E1 WB水位保护方案不叠加实现。未coding验证前保持undo，回归保持暂停。

## 与初步 plan 差异说明

本章仅供review，coding依据前文。

修改目的：取消框架对RM比较进度的控制依赖，同时保持公共环境变化前期望已确定。

| 对象 | 修改前逻辑行为 | 修改后逻辑行为 | 差异影响 |
|---|---|---|---|
| 提交通知 | batch后调用RM连续消费，遇actual等待停止 | 每条批准提交立即通知，只算本条翻译候选 | 顺序提交不等于比较完成；年轻已提交参考不被挡住 |
| CSR/fence | 查`prefix_consumed`，未消费保持控制等待 | 只看框架原排空，提交回调已取得参考 | 删除RM到控制的反馈 |
| 构造函数 | 公共CSR/PTE读取与actual选择混在一起，重试重算 | `observer_capture_commit_reference`当场算；消费时只选择派生结果 | 不保存历史CSR/PTE，不在新环境重查旧访问 |
| 后页缺失 | 构造失败或等actual后再查页 | 捕获候选缺失，实际证明需要时才报错 | 保留首页终止语义，不随机补页 |
| CHECK_STORE | 标记提交后等RM最终比较，再释放屏障 | 实际事实层固定边界快照后原控制释放，RM稍后比较快照 | 增加实际快照，删除RM release gate |
| 后台比较 | 主service与后台互斥切换推进 | 保留唯一后台轮询，回调仅捕获参考 | 无第二比较owner或进度表 |
| PBMT/PMM/候选关闭 | 基础fault固定、PBMT确定性、公共masked页、token独立 | 保持上述合理规则 | 无参数变化；旧UID expected链彻底删除 |

新增函数详细职责及按执行顺序的伪代码分别见4.1、4.2、4.3、5.1、7.1、7.2，不增加差异章节专属实现。

修改函数前后文字伪代码：

```text
observer_build_commit_item_with_observation 原来：读取操作与STD，取得UID或旧稿公共context，
  循环查页并夹入实际首段错误/后页路径等待，最终构造item；deferred重试可再次查环境。
修改后：即时捕获函数先算全部适用派生候选并保存；原构造职责收敛为从这些结果选择最终item，
  只等独立actual，不再读取CSR/PTE；若必需候选缺失则明确报参考错误。

observer_process_current_commit 原来：读提交状态，调用混合构造，等actual后推进顺序模型。
修改后：读提交事件已捕获结果，按原顺序等actual/选择/记账；missing事件报告合同错误；
  游标推进后释放派生结果；故障地址尾部保留固定期望至完成。

service_check_store_control 原来：flushSb、L2完成后直接CONTROL_COMMIT_READY。
修改后：原排空结束后再消费实际producer的固定checkpoint完成事实才进入提交就绪；
  该事实不读取RM，也不代表RM比较通过。

observer_check_final_store 原来：等live readiness，读当前live overlay逐字节比较。
修改后：只读本标记固定checkpoint，保持原Store/SC比较，完成后释放引用。
```


## 执行中补充/修正（IMPLEMENTATION_DELTA）

[IMPLEMENTATION_DELTA] 来源：2026-11-24 coding 和独立源码 review。

1. 正式入口实际命名为 `observer_on_commit()`、`observer_capture_reference_candidate()`、`observer_select_commit_reference()`，分别负责同步提交捕获、局部公共翻译计算、延后实际证据选择；原方案占位函数名不保留兼容接口。语义与方案一致。
2. 新增只读 `is_split_observation_complete_for_rm(bound_load_sample)`，用独立分段生产水位和 reset 身份判断相关实际事实是否归并。首页匹配 WB、后页 NC 运输来源或原子被动 STD/pdest 暂缺时，复用原 256 次后台等待预算；不重查公共页表，不增加框架到 RM 的控制反馈。
3. 软件人工提交场景显式绑定 `memblock_soft_commit_observer`，真实 dispatch 在 admission 前检查 RM observer 和实际快照 source 均已连接。软件专项用真实公共 CSR 发布入口构造人工上下文，纯候选算法测试直接调用捕获 helper，真实提交通知另行专项验证。
4. source 的 `has_pending()` 与每 UID 的未交付 checkpoint 仅加入低频结束审计。CHECK_STORE 事件和最终比较均核验 checkpoint 本体的 UID、ROB、动态代次和 reset，生产侧交付后清引用。

5. 文档覆盖审计后补充 `check_extra_commit_integration()` 及四个 `extra_*` fixture helper，新增11个独立软件场景。通过真实同步提交捕获、独立L2 choice/token/beat、匹配WB及水位验证full缺后页/prefix选择、必须后页缺失、NC provenance及原子被动证据延后；两UID经原后台消费函数等待后，在公共ASID改变且原页删除时顺序完成。该专项人工改变公共环境，不声称覆盖真实control service放行；后者仍由静态独立review及真实专项/回归验证。初轮编译发现的fixture package限定、无效成员和actual VA反抄已修正，最终结果以新107场景日志为准。

6. 专项077暴露人工fake sink替换后RM仍自动消费人工小程序。增加只读绑定身份查询，env把同一真实observer句柄交RM；仅原自动顺序消费入口在绑定不属于本RM时返回等待。直接捕获/候选算法、被动事实和全部终场审计保留，不加参数、不放宽真实提交缺事件检查。该修复不改变框架控制条件；独立责任分类与方案review已通过。

7. 专项077继续暴露已归档后端类别保持合同的旧自测期待：CBO故障恢复后要求 `latched_is_store_exception=1`，修正原先要求清0的断言，其余intent/cursor/queue检查保留，不改生产恢复语义。独立责任分类及最小方案review通过。

8. 专项077的人工Uncache guard场景未向DUT发送对应访存/redirect，长时间真实等待且只采集取消快照会超出14条上限。独立责任分类及方案review通过后，仅将保护期验证改为局部逻辑sample传入原生命周期和窗口API，删除专用真实等待helper；保留10项严格断言、窗口创建、正式cancel资源应用及后续reset，不提高容量或丢弃快照。该软件场景不声称覆盖真实17拍取消对账。原seed6112411完整重编译复测已PASS，controller rc=0、UVM错误0、remote_unknown_jobs=0，证据soft_topology_retest_3。

9. 专项078暴露旧软件mapping fence输入遗漏必需的flushPipe字段。独立责任分类及方案review通过后，只在check_hs_mapping_fence_protocol的合法基准payload补flushPipe=1，保持全部owner/C0/C4/失效和收尾断言，不改生产检查；原seed6112412重新编译复测。该补充仅适配旧fixture，不改变公共查询和控制解耦方案。

10. 真实PBMT专项074复现派生body绕过generic后端帧初始化：经独立波形责任分类和最小方案review，将原worker检查、拓扑检查与mode开启三步移至公共`service_real_dispatch_flow()`，绑定核验之后、fork/首个negedge之前；generic body删重复块。覆盖generic/manual/manual control/PBMT真实入口，不增加参数或RM门禁，不改变严格异常地址检查。原seed6112418须重新编译复测。

11. 最终专项102暴露旧DTLB fixture使用isPrefetch输入名，实际编译独立RTL已为fromHwPrefetch。独立权威源码/原seeddebug和方案review后，12文件54处同义路径更新；7份local PTW默认每group补返回来源0共21处，live返回保持原owner，pfRefresh保持顶层确定1。与RM公共解耦无因果，属于当前回归必要适配，不修改RTL/激励时序/检查/数量；原seed6112424完整重编译复测。

以上是执行中明确化的接口与检查细节，不改变公共期望来源、真实 token 生命周期、原控制排空或后台比较所有权。对应代码位置和验证证据见本轮 implementation review；编译和专项结果以最终实际日志为准。

12. [IMPLEMENTATION_DELTA] 2026-11-25原102重编译消除旧HDL路径问题后，独立波形确认fixture漏驱动size使LD3/PF0末地址及PF为X。已在8份已接管request defaults中按真实7口能力补size=0，在cross_probe的有size能力分支补size=2，明确两个4字节页内片段；PF1无size不驱动。此为当前专项输入完整性修复，保持原地址/响应/全部检查及48/48/24/8规模，不改RTL或公共控制。独立方案review通过后已实施；原seed6112424完整重编译复测real102_retest_2通过，48请求/48返回/24矩阵/8初始化全部完成、UVM0/unknown0，独立实现review已PASS（failure102_size_implementation_review.md），最终专项另行跟踪。不得把本项当作执行前plan已有内容。


## 实现归档与最终专项验收（2026-11-25）

2026-11-25最终v4验收：同一最新源码编译产物的107独立场景/217检查自测、原seed1682102589的10000主表项以及17项原参数专项全部实际PASS（19/19）；controller rc=0、summary/results PASS、UVM_ERROR/FATAL=0、remote_unknown_jobs=0。原102在real102_retest_2完整重编译通过48/48/24/8。独立final_static_audit_v4为PASS，覆盖33源文件、97连续说明块。

本次仅完成实现与19项专项验收；正式208组×100名额=20800次尚未完成，原seed只计040组1次，剩余20799次仍须按原manifest恢复。不得把本状态标成整个正式campaign的COMPLETE；8个既定RTL关联排除项保持。

最新证据：`virt_soft_final_4`、`original_seed_final_4`、`special_final_4`，统一位于`~/.tmp/public_translation_plan_20261124`；`final_runner_v4_plan/complete.json`与19项outcomes逐一核验。历史失败与执行补充原文保留，不作为当前阻塞状态。

## 归档后正式回归补充（IMPLEMENTATION_DELTA，2026-11-25）

13. [IMPLEMENTATION_DELTA] 正式005固定3条取消场景在313.3ns复现快照depth15/bound14。独立review及
主agent NPI复核确认定向注入端仍写旧redirect队列，而backend模式只消费公共帧；真实redirect全程为0。
仅将`drive_directed_redirect_when_ready()`改为公共`submit_redirect_intent()`及自身accepted/canceled通知
消费；保留原主表、victim检查、非零取消检查、容量14、RM及RTL。方案和独立责任分类报告：
`~/.tmp/public_translation_plan_20261124/failure005_classification_proposal_review.md`。
这不是归档前原方案已有实现；属于本轮正式回归已授权测试框架适配修复，原两个seed fresh compile复测
与独立实现review均已PASS，独立动态review亦PASS；相邻专项完成后恢复005剩余98名额。既有600个PASS和旧失败证据保持，正式总数20800不变。
