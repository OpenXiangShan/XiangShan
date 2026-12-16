# MemBlock V2 剩余 Line 缺口的五级特性测试点与框架能力分析

日期：2026-12-10  
分析对象：MemBlock V2 `top_tb.U_MEMBLOCK` 剩余未覆盖 Line  
分析基线：2026-12-09 PASS 合并覆盖数据库、当前工作区中的 V2 UVM 测试框架源码

## 1. 结论

静态确认不可达行排除后，当前分析范围剩余 **7,188 条未覆盖 Line**，分母为 **167,821**，命中 **160,633**，实际 URG line 覆盖率为 **95.7169%（显示 95.72%）**。这些 Line 按场景编号归并为 **46 个场景组**，涉及 DTLB/PTW、LSQ、Sbuffer、DCache、Uncache、PMP/PMA、硬件预取、标量/AMO/Misalign 和 MemBlock 集成接口等功能域。

下文按五级结构组织测试点：

1. **一级：被测模块**——MemBlock。
2. **二级：功能域**——例如 LSQ、DCache、翻译与保护。
3. **三级：子功能**——例如 Load replay、MSHR 回填、Guest GPA 补取。
4. **四级：行为目标**——例如“匹配的 Store 数据到达后只解除对应 Load 等待”。
5. **五级：可执行测试点**——以覆盖缺口场景编号为稳定 ID，写清触发条件、检查结果和框架构造结论。

结论中的“当前支持”区分两件事：框架是否已有可驱动的事务通道，以及是否已有稳定构造该时序并检查目标行为的场景。当前多数行属于“通道和基础流程已有，缺少专用定向序列/检查”；不能把普通随机回归通过解释为这些细分条件已经验证。

## 2. 统计边界与判定方法

| 项目 | 数量/结果 |
|---|---:|
| 原始 `top_tb.U_MEMBLOCK` | 170,961 / 189,015，90.45% |
| 排除向量专属实例、`*_fcov`、`*_sva` 后 | 160,633 / 169,467，94.79% |
| 静态确认不可达并排除 | 1,646 条 Line |
| 本文剩余范围 | 160,633 / 167,821，未命中 7,188，95.7169% |
| 场景组 | 46 个编号 |

原始逐行描述来自 `memblock_line_uncovered_filtered.csv` 的“未场景分析”列，再移除已确认排除项。每个编号代表一组具有相同功能条件的行；表内描述按同一功能归并端口、way、队列槽、bank、字节位置等展开项，不把每个重复展开的硬件实例误当作独立功能。

框架能力依据当前 `tc/tc.f`、UVM agent 目录、real-dispatch 主流程、CSR/PMP/PMA、L2TLB sequence、已有 directed sequence 和接口连接核对。没有仿真新增场景，因此“建议方案”是构造与检查方案，不代表场景已命中或通过。

## 3. 当前框架能力分级

| 标记 | 结论含义 |
|---|---|
| **A：现有通道可构造** | 当前 agent/sequence 已能驱动必要事务；仍需按测试点组织定向刺激、设置可识别数据并补齐结果检查。 |
| **B：部分支持，需框架补强** | 主要 agent/数据模型存在，但目标端口、槽位、way、拍间关系或恢复顺序不能由当前通用随机流程稳定控制；需要定向 sequence、受控调度或公开配置入口。 |
| **C：当前主流程不可构造** | 当前 MemBlock UT 未接通所需输入/构型，或当前配置固定将输入绑为常量；需补接边界 agent、建立可选择的配置构型，或在模块边界定向测试。 |
| **D：疑似当前 RTL 不可达** | 现有逐行归因认为条件与状态互斥。不要通过非法 force 把它伪装成 DUT 主流程覆盖；应先复核是否应纳入不可达排除。 |

### 3.1 已有框架基础

- `memblock_dispatch_real_smoke_vseq` 已有 LSQ enqueue、issue、commit、L2TLB、DCache、Sbuffer、redirect、CSR 等真实流量的并行 owner；可复用为标量访存场景的事务骨架。
- `memblock_dispatch_base_sequence` 支持自动/手工主表、访存操作类型和地址策略；`issue_queue_scheduler`、`lsq_commit_handler`、异常/replay handler 已负责真实 issue、提交和恢复的共用调度。
- DCache、Sbuffer、L2TLB、CSR、fence、redirect、prefetch 等 agent 已在当前环境注册；PMP/PMA 模型和写入 sequence、动态 CSR 控制及一些 DTLB 专项 sequence 已存在。
- 当前 `tc/tc.f` 注册的常规 testcase 主要是 `basicTest`、smoke、DTLB 专项以及少数 soft/self-test；testcase/sequence 文件存在不等于当前默认回归已经启动它，也不等于每个缺口已有独立检查。
- 当前 agent 列表没有独立 Trace、MBIST、Frontend Bridge/TileLink A-D 总线完整对端 agent。CSR agent 中的 trigger 信号不是 MemBlock Trace agent，不能据此认定 Trace 记录路径已有真实输入覆盖。

## 4. 五级特性测试点

### 4.1 翻译与 PTW（一级 MemBlock → 二级 DTLB/PTW）

| 五级路径（三级 / 四级 / 五级） | 未覆盖规模 | 清晰测试点描述与检查点 | 框架结论与构造方案 |
|---|---:|---|---|
| 翻译缓存 / 预取 DTLB 回填与权限 / **T1** | 2,726 | 让真实硬件预取地址产生 TLB miss，再通过适用的 requestor/阶段返回有效映射；覆盖当前入口确实支持的 way、页级、PBMT/权限属性及 S1/G-stage 结果。检查 refill 只更新被选中的 way，tag、ASID/VMID、PPN、页级、权限、PBMT、VS/G 属性和 sector 字段成组正确，之后查询返回相应 hit/fault。阶段和故障类型必须按来源端口约束：PF0 不应假设能发起硬件预取 GPA 补取；PF1 是否可产生所需 S1/G-stage 组合要先通过真实请求观察确认，不能把所有阶段都视为端到端可构造。 | **B。** 已有 HWPF/DTLB 训练主序列、L2TLB responder 和 CSR 上下文，但主表映射构建未证明可指定预取 DTLB 的 refill way，也没有逐字段检查目标。新增一个预取 DTLB 定向场景：固定 PC/VA 模式，控制 miss→响应→refill→同地址重访；通过真实 L2TLB request/response 建表，不按 UID 静态冻结 TLB 项；为合法入口可达的 way/页级/阶段/属性提供有限场景参数，并在检查中按事务和 refill 事件核对字段。对 PF0 不构造硬件预取 GPA 补取；PF1 的阶段能力先观察真实 request 后确定。 |
| 翻译缓存 / 重叠映射多命中计数 / **T2** | 8 | 在 DTLB 查询端口分别建立两个同时匹配的映射，构造有效 raw multi-hit，同时保证过滤后无有效命中、没有 rejectedHit、计数器未饱和。检查对应端口计数加一；随后用单命中、被过滤、拒绝命中作对照，确认计数条件没有放宽。 | **B。** 当前页表映射通常保证同上下文唯一，不能稳定生成重叠有效表项。建议增加 DTLB 测试专用映射构建参数或白盒 entry fixture，只开放在 DTLB 专项 testcase；仍通过真实 lookup 端口触发，不能只直接改计数器。若架构/RTL 不允许合法重叠有效映射，则把多命中计数定义为模块边界测试并明确该用例不是系统页表行为。 |
| 翻译请求 / Guest GPA 补取、阶段匹配与等待者取消 / **T3** | 62 | 先产生带记录 ROB 身份的 GPA 补取等待，再送入匹配 VPN/stage 的 PTW/L2TLB 响应；区分不同端口、响应页级、VPN sector 选择和高低优先级覆盖。另一分支在等待 GPA 时送 redirect，分别比较更老、相等和更年轻 ROB key，检查仅被冲刷的等待 owner 被清除，未冲刷请求仍能完成。 | **B。** CSR、L2TLB 和 redirect 通道已存在，RM/sequence 已有上下文信息；但真实 `need_gpa` 等待窗口、响应端口优先级及 redirect 取消的拍间关系不能仅靠普通随机稳定命中。扩展 DTLB directed sequence：在首个响应留空时锁定目标事务，记录 VPN/stage/ROB key；随后分别送匹配/不匹配响应或 redirect；检查等待标记、GPA、页级和 owner 生命周期。 |
| 请求过滤 / DTLB Repeater 各槽响应匹配 / **T5** | 103 | 令 Load、Store 或 Prefetch filter 的指定槽保持等待状态，再回送 noS2/onlyS1/onlyS2/allStage 等合法阶段响应；改变 VPN、页级、valididx、sector 和端口优先级。检查只匹配的槽被更新，非匹配槽保持，valididx 仅激活响应覆盖的 sector，翻译阶段不同的等待请求不串配。 | **B。** L2TLB agent可响应真实请求，现有 DTLB 专项覆盖部分过滤行为；当前 sequence 不能保证目标 filter 槽和多响应冲突条件。补充 DTLB Repeater 场景建表入口与队列槽观察/事务检查；优先通过真实并发请求占用指定槽，不够稳定时在 Repeater 边界使用定向输入，保留 interface 协议合法性。 |
| 总线桥接 / PTW A/D 队列背压、握手和指针回卷 / **T6** | 11 | 使用真正 PTW 总线 A 请求和匹配 D 响应，分别让队列成功入队、满时背压、响应被消费；发送足够事务跨过队列深度边界。检查只有 `valid && ready` 时指针推进，A source 与 D source 对应，回卷时没有丢失、重复或错配。 | **C。** 当前 L2TLB agent替代 DTLB-L2TLB responder，不能等同于 PTW 下游总线对端；当前 env agent 清单也没有完整 PTW A/D responder。新增 PTW 总线边界 agent/sequence 或独立 bridge 单测。若目的只检查 queue 指针，使用合法 A/D 边界事务；若检查端到端 PTW，再添加真实 PTW endpoint 模型。 |

### 4.2 LSQ 与异常恢复（一级 MemBlock → 二级 LSQ）

| 五级路径 | 未覆盖规模 | 清晰测试点描述与检查点 | 框架结论与构造方案 |
|---|---:|---|---|
| Load replay / older Store 地址未就绪与严格等待 / **L1** | 1,221 | 让较年轻 Load 发现较老 Store 地址尚未就绪而进入 replay，分别构造 `loadWaitStrict=0/1`；随后只让被记录的 Store 地址就绪或推进 ready 窗口。检查 replay 项保存正确 SQ 环回位/索引和 strict 属性，解除等待只关联目标 Load/Store，不误放行其他项。 | **B。** LSQ enqueue/issue/commit 和 replay handler已有，随机依赖/地址冲突也有基础；但精确创建较老地址未就绪、指定 replay slot、区分 strict 和目标 SQ 的控制尚未形成逐场景覆盖。新增手工主表两笔依赖事务与受控 STD/STA 到达顺序，配合 replay handler 的事务归属检查。 |
| Load replay / 地址已知但 Store 数据未到 / **L2** | 310 | 先让较老 Store 地址与 Load 匹配，但延迟 STD 数据；使 Load 以对应 replay cause 入队，检查保存目标 SQ 的 flag/value。只发送该 Store 的数据时允许 Load 解除等待；发送另一 SQ 的数据不得解除。 | **B。** 有实际 STA/STD 两阶段接口和 replay/commit 维护，但当前通用随机序列不保证地址和数据严格分拍。新增单笔依赖 directed sequence，显式分开 STA、STD，并在数据有效前后检查 replay 状态与对应 Load 重放次数。 |
| 异常缓冲 / 最老异常选择与事务上下文保存 / **L3** | 264 | 同时保留多个异常候选，令候选 ROB key 有相同索引不同环回位、年龄相反、同年龄不同端口等关系；分别从 Load/Store 异常入口送入有效异常。检查比较使用完整 ROB key，最老项胜出，保存的 valid、uop、VA、GPA、异常类型和 VS 页表属性都属于胜出的同一候选。 | **B。** LSU异常/redirect/commit agent 和 handler存在，但一般主表主要发标量事务，不能保证多个端口同拍异常冲突及多字段候选可区分。增加异常缓冲 directed scenario，优先用真实 issue/DTLB/回写产生异常；若某个端口只有向量来源，再用该模块合法边界 xaction 驱动并单独标注端到端边界。 |
| Store/Load Queue / 向量队列提交归属检查 / **L5** | 65 | 对向量 Load/Store queue 的指定槽提交，分别测试同 ROB key 与同索引不同 wrap flag；只有完整 ROB key 精确匹配时才标记已提交，非匹配提交不能改变队列状态。 | **B/C。** 顶层有 `vecissue_agent` 和共享 LSQ commit 通道，但当前回归范围剔除了向量专属功能，且现有主要 sequence/testcase 不是向量指令生成器。若要覆盖共享队列入口，增加合法向量 issue/commit directed sequence；若依赖向量 Segment/VLQ 完整语义，则转入独立向量环境，不用标量事务冒充。 |
| LSQ 恢复 / redirect 取消入队和 CBO 状态推进 / **L6** | 4 | 一支让合法 redirect 淘汰同批入队 Load，检查取消数被按规定时序锁存、VLQ 指针修正且旧请求不重复提交；另一支让队首 CBO 等待 Sbuffer 排空，完成 CMO Request 握手后检查状态切到等待响应。 | **A/B。** redirect、CBO directed sequence、Sbuffer responder、commit handler 已具备，可构造主流程；需要为同批 enqueue/cancel 和 Sbuffer-empty 后 CMO response 两个边界补专用场景与终态检查，不能只验证 redirect 信号出现。 |

### 4.3 Sbuffer 数据与排队（一级 MemBlock → 二级 Sbuffer）

| 五级路径 | 未覆盖规模 | 清晰测试点描述与检查点 | 框架结论与构造方案 |
|---|---:|---|---|
| 数据阵列写入 / 第二写端口的槽、块和字节掩码 / **B1** | 976 | 同拍提交两笔可缓存 Store，让第二写输入实际选中目标槽；在一个 16B 块内只打开指定 byte（并覆盖整行写），使用可区分 Store 数据。检查下一拍只有 mask 允许的字节更新到正确槽/块，其他字节保持；按槽、块和字节展开检查。 | **B（刺激可构造，内部逐项检查需补强）。** `lsqcommit`、Sbuffer agent 和共享内存 overlay 已有，基本 Store 可以送入；当前主流程并不保证两笔同拍提交、第二写端口获选、目标槽与 byte mask 的组合。现有 Sbuffer agent 只连接并监测对外 TileLink A/D 接口，没有观察 SbufferData 内部写口、槽/块/字节写使能，因此共享内存最终值只能证明端到端存储效果，不能证明指定内部 Line 命中。增加双 Store 定向主表和确定性提交调度；若目标是逐项覆盖内部 Line，再增加只读内部事件观测与 checker。 |
| 数据阵列读出 / 多槽多块字节选择 / **B2** | 206 | 将不同花样写到多个 Sbuffer 槽和四个 16B 块，再触发按块/字节位置选择的组合读出；检查各路输出字节来自对应槽和块，并通过后续 Load forwarding 或 drain 到外存核验端到端数据。 | **B（端到端刺激可构造，内部选择 Line 检查需补强）。** Sbuffer agent、Load、memory responder具备；但 Sbuffer agent 不观测 `dataOut`、内部槽/块/字节选择。Load forwarding 或 drain 可以检查最终数据正确，不能单独证明内部每个读出选择 Line 已执行。新增 data-pattern sequence；如需覆盖这些内部 Line，增加只读内部事件观测与 checker，再用 Load/排空检查补充端到端效果，避免只读 debug 内部值。 |
| 队列冲突 / 同物理行旧 Store inflight 时新槽分配 / **B3** | 5 | 保持旧的同物理行 Store 仍处于 inflight，同时让另一 Store 分配新槽，覆盖第二写口未能覆盖该槽的情况；检查旧项等待 mask/状态保留，新项不得抢占旧项发送资格，旧项完成后新项才继续。 | **B（外部行为可测，内部等待掩码需补强）。** Sbuffer agent 和 real-dispatch 可驱动 Store/D 响应，但当前 agent 不观测 `waitInflightMask` 或槽状态。定向主流程可以控制 D 响应延迟，并检查旧事务未完成时新请求没有提前对外发送、旧事务完成后新事务才继续；若目标是确认内部等待掩码及特定槽状态 Line，还需增加只读内部事件观测与 checker。测试推进使用握手/队列事件，不使用固定时间猜测时序。 |

### 4.4 DCache、MSHR 与一致性（一级 MemBlock → 二级 DCache）

| 五级路径 | 未覆盖规模 | 清晰测试点描述与检查点 | 框架结论与构造方案 |
|---|---:|---|---|
| MSHR 合并 / 已分配 Load 后同物理行 Store 合并 / **D3** | 90 | 先让冷 Load/预取分配 MSHR，再在规定窗口让已提交同物理行 Store 命中该请求；改变 VA alias、低地址位和 full-line 覆盖属性。检查 MSHR 请求地址对齐到物理行，Store mask/data/full-line 属性合并正确，且未取消的请求身份和后续回填一致。 | **B。** DCache agent、LSQ commit、地址/翻译模型齐备；仍需精确 A 请求和 Store 对 MSHR 命中时间。增加 DCache/MSHR directed sequence，分别控制首个 miss、Store 到达拍和 D Grant；检查按 MSHR source/line 建立的最终数据，不依赖只看事务数量。 |
| DCache 控制单元 / 请求掩码和伪错误控制寄存器队列 / **D4** | 91 | 用不同 byte mask 的合法请求检查响应 mask 展开；再访问 DCache CtrlUnit 支持的 MMIO 地址窗口，写合法寄存器并等待内部响应。检查输入字段、控制寄存器、入队/出队指针、延迟门控和返回 source/data 与请求对应。 | **B。** CSR/PMP/PMA、DCache responder 和标量主表可用，但当前 generic 地址与 RM 不保证走 CtrlUnit 内部寄存器语义。新增固定 MMIO 地址范围的手工主表/特定 sequence，保证 PMP/PMA 放行并检查内部寄存器响应；地址不能只“靠随机”落入窗口。 |
| Probe 队列 / 槽分配、发送、匹配响应 / **D5** | 22 | 让指定 Probe 槽接收 B 请求、对 MainPipe 发出并等待同 source 响应；分别检查 B 请求被接收后进入等待态，匹配 response 后回到可分配状态，reservation 阻塞时不误发送。 | **B。** DCache agent有协议驱动入口，可能通过合法一致性事务触发；当前 real-smoke 的重点是 Load/Store 数据，不是 Probe 槽生命周期。增加响应 source 控制和 Probe directed scenario；如果 UVM agent不能产生上游 B/Probe，则扩展 DCache agent 协议覆盖，不直接 force 队列状态。 |
| Writeback 队列 / Release、ProbeAck 和 ReleaseAck 完成分流 / **D6** | 38 | 分别发送 voluntary Release 与 ProbeAck 类事务，覆盖 C 多拍完成后的两种路径；Release 等待匹配 ReleaseAck，ProbeAck 完成后可直接释放。检查 source、最后一拍、ACK 和槽回收一一对应。 | **B。** DCache agent存在，但当前 responder 序列需核实能否完整回送相应 ACK 与控制 C beat 数。添加写回事务定向 responder 选项和有限状态检查；按协议握手驱动，避免固定延迟代替 ACK 归属。 |
| DFT/MBIST / 阵列选择、激活和返回数据通路 / **D7** | 16 | 在支持 MBIST 的构型下选择 Data 阵列、阵列号或全阵列模式，激活 MBIST 并执行读写；检查目标捕获后随对应阵列控制流水传播，读数据和 ack 返回同一个目标阵列。 | **C。** 当前 MemBlock 的 MBIST 请求/读写使能连接为常量 0，且环境没有 MBIST agent；普通 LSU sequence无法到达。需增加 DFT/MBIST 接口 agent 和可选择的非零 MBIST 构型，或在 MemBlock 外侧单独做 DFT 边界测试。 |
| 错误注入与预取监控 / bank 选择和 counter filter 归属 / **D8** | 12 | 配置 DCache 伪错误目标 bank 后执行命中该 bank 的 Load，确认只选择目标 bank 注入；另让特定 Load lane 产生预取元数据事件，分配 CounterFilter 项，检查保存 set index 与来源端口一致。 | **B/C。** prefetch 与 DCache agent存在，但伪错误控制入口、bank 精准选择和监控事件的跨拍归属需要专项 stimulus。先确认 TB 是否可经 DCache 控制寄存器配置伪错误；可配置时做定向 MMIO+Load 场景，不可配置时扩展 control agent；CounterFilter 分支由真实预取事件触发并用 lane 标记核对。 |
| 原子一致性 / LR reservation 被 Writeback 失效 / **D9** | 1 | 执行 LR 建立 reservation，在 reservation 有效期间对同一物理块发生实际 Writeback 握手；检查 reservation 被清除，随后对该块执行 SC 时不再使用旧 reservation。 | **B。** generic 主表具有 LR/SC 类型和 DCache/Sbuffer responder，但默认 AMO 权重为 0，且缺少精确写回交叠调度。新增 LR→匹配地址写回→SC directed flow，显式打开 LR/SC、控制物理块和 Writeback timing，检查最终 SC 结果及 reservation 生命周期。 |

### 4.5 硬件预取（一级 MemBlock → 二级预取生成与仲裁）

| 五级路径 | 未覆盖规模 | 清晰测试点描述与检查点 | 框架结论与构造方案 |
|---|---:|---|---|
| Stride 训练 / 多级目标地址计算 / **H1** | 14 | 对固定 PC 按稳定 stride 访问冷 cache line，使训练进入有效预测；覆盖不同 stride 和多级目标索引，检查生成地址等于训练 VA 加对应步长倍数，并确认目标级 valid 与地址同拍配对。 | **A/B。** 已有 `memblock_dtlb_hwpf_training_vseq`/SMS training 地址模式和 real-dispatch 父流程，可构造基本训练。缺口在精准 stride 值/多级目标的逐项命中检查；扩展训练模式参数和 prefetch monitor 断言，区分“训练访问完成”和“预测请求真的发出”。 |
| PHT 预测 / footprint、tag 与跨 region 地址 / **H2** | 8 | 对固定 PC 重复训练同一 footprint，触发 PHT 对后续 region 的预测；检查目标 region hash/tag、同页 PPN 沿用和跨页 VA 生成，比较预测命中与未命中。 | **B。** 硬件预取训练主序列存在，但当前 fixed-UID PC/地址序列不能确认生成指定 footprint 或 PHT 命中。添加可控 PC 与 footprint training pattern、预测输出观察点；真实触发条件无法靠普通 load count 推断。 |
| 预取发送仲裁 / L1/L2 多输入候选与 lastGrant / **H3** | 24 | 让指定 L1 或 L2 仲裁输入产生有效候选，同时设置其他端口有效及前次 grant，覆盖轮转/优先级分支；检查获选端口、输出 valid、lastGrant 更新及未获选请求保持。 | **B。** `prefetch_agent` 和预取相关路径存在，但对每个 arbiter 输入建立同时候选和指定 lastGrant 的通用 sequence 未发现。增加预取仲裁 directed stimulus，在合法上游事件可生成候选时端到端触发；否则对仲裁器模块边界驱动合法候选向量，不把固定无效 sink 的分支混入此点。 |

### 4.6 Uncache 与标量执行（一级 MemBlock → 二级 Uncache/LoadUnit/AMO/Misalign）

| 五级路径 | 未覆盖规模 | 清晰测试点描述与检查点 | 框架结论与构造方案 |
|---|---:|---|---|
| Uncache 分配/合并 / 同地址 NC 请求与最低有效字节地址 / **U1** | 187 | 让两个 NC 请求在旧 A 未发出前进入同一 Uncache 项，分别改变物理地址低位、mask 和合并数据；检查合并后物理/虚拟起始地址由最低有效字节决定，mask/data 合并不丢字节，非同地址请求不合并。 | **A/B。** Uncache 请求由真实 LSU/PBMT/PMA 路径及 DCache agent模拟外部响应，RM已有 committed overlay；但同项分配/合并窗口需要专门请求间隔控制。新增两笔 NC directed transaction，使用不同字节 pattern并检查最终 Load/Store 结果。 |
| Uncache forwarding / 多槽候选和数据输出 / **U2** | 30 | 在多个 Uncache 槽建立活动 NC Store，触发 Load forward 查询；按 byte mask 选择每槽候选，检查输出数据来自匹配槽/字节且无匹配时从正常响应返回。 | **B。** LSQ/Uncache/LoadUnit主流程、DCache responder可用，但对目标槽建立和跨槽数据区分没有现成 directed case。扩展 memory responder控制 A 返回次序，指定槽/地址/byte pattern，并逐字节核对 Load 写回。 |
| Uncache D 响应 / denied 与 corrupt 字段保存 / **U3** | 30 | 先观察实际 A 请求使用 source N，再为同 source 返回有效 D，分别设置 denied、corrupt 和无错误；检查对应 Uncache 槽保存正确错误标记，异常归属同一请求，错误响应不被记成正常 Store/Load 成功。 | **A。** DCache/内存 responder 路径有真实请求与响应，异常/写回检查链存在。需补一个按已握手 source 定向注入 D error 的场景及错误检查；source 不应预先假定，必须从实际 A fire 记录。 |
| LoadUnit 数据旁路 / TL D beat 与 MSHR/地址匹配 / **S02** | 36 | 让冷 Load 分配 MSHR，再对同 source 返回带区分字节的 GrantData；控制目标 Load 回放到 lane 1/2。仅在 forward valid、D valid、MSHR 相同、beat 匹配时检查每个字节按 paddr 选择正确 64-bit word，并与最终 Load 写回一致。 | **B。** DCache responder、Load lane 和真实主流程齐备，但 lane 与 GrantData beat 的精确关联未被通用流量保证。新增 DCache responder 的 Hint/GrantData 受控序列及 lane 定向调度；将 match 失败作为反例，不能只检查响应数据存在。 |
| AMO replay / DCache 不可接收或回放 / **S03** | 2 | 让 AMO 请求遇到 MSHR not-ready 或 WBQ 冲突，令 MainPipe 返回有效 miss/replay；检查 AtomicsUnit 从等待状态回到可重发状态，同一 AMO 再送一次并只完成一次。 | **B。** AMO 操作模板可用但默认 AMO 权重为 0，DCache responder/AMO admission 屏障会改变冲突窗口。新增单一 AMO directed sequence，显式启用 AMO并控制 DCache ready/response；必要时在 AtomicsUnit 边界构造合法 replay response。 |
| AMO 状态互斥/重复分支 / **S04** | 17 | 当前行描述的条件要求 AtomicsUnit 同时处于互斥状态（例如等待 DCache 响应状态又进入等待 Sbuffer/新请求分支），现有逐行分析判定该路径不可达；不得用随机或非法 force 追求覆盖。 | **D（优先复核排除）。** 这 17 条仍在“剩余 7,188”中，但场景说明已将它们判为生成状态互斥，尚未被不可达排除脚本纳入。下一步应对 `AtomicsUnit.sv:441–458` 做独立静态/URG block 复核；若结论不变，应将这 17 条纳入排除清单并复跑 URG，再更新剩余总数。当前不提供定向刺激。 |
| AMO CAS.Q / STD1 低高 64 位数据路由 / **S05** | 4 | 发起 16B 对齐 CAS.Q，比较值和更新值使用完全不同的低/高 64-bit pattern；分别把低、高更新半字对应子操作送入 STD1，核对 `rs2_l/rs2_h` 选择，再用内存旧值相等/不等检查 CAS 结果。 | **C/B。** 当前 `issue_queue_scheduler` 把原子 STD 子操作固定路由到 STD0，无法让该合法输入进入 STD1；框架中没有现成 override。按已有分析增加原子专用 lane 分配策略（保留原子身份和 op 子编码），再补 CAS.Q directed sequence/check；若只测局部路由，允许合法 STD1 边界 xaction。 |
| Load Misalign / redirect 取消拆分中的旧请求 / **S06** | 3 | 发跨 16B 的 LD，等拆分缓冲持有两个子请求但暂扣响应；随后送比该 load 更老的合法 redirect。检查 buffer 回到空闲、未发送位图清零、旧子请求不写回；重新发射后可重新建立完整拆分请求。 | **A/B。** misalign enable、redirect、DCache responder 和事务主表都存在；需要精确暂停子请求和恢复测试。增加 directed flow，用 ROB age 与 request fire 驱动状态，不以延时拍数替代缓冲状态。 |
| Store Misalign / 跨页异常响应和 VA/GPA 归属 / **S08** | 5 | 发跨 4KiB 边界的 SD，首子请求正常、第二子请求产生目标翻译异常；等 StoreMisalignBuffer 收到同 ROB 的异常 split response。检查未发送位图、保存的故障子请求 VA/GPA、异常类型和后续不再写入；用与原始地址不同的故障 VA 验证地址来源。 | **B。** L2TLB/CSR、redirect、StoreUnit 和异常回收流程已有，但要按目标子页产生 fault 并等待对应返回需要 directed 页表/响应安排。新增跨页页表场景，利用 L2TLB 序列为第二页建立故障属性，监测真实异常响应归属；保留原 seed 专项回归之外，本场景未运行。 |
| Store Misalign / 翻译 miss replay 保持子请求位图 / **S09** | 2 | 一个子请求发生翻译 miss/replay 时，检查等待状态中的未发送位图保持；翻译回填后重放同一子请求，确认不重复发送已成功部分，也不清除尚未完成的部分。 | **A/B。** DTLB response、Store misalign buffer 和 replay 主流程都存在；需构造跨页 SD、只让一个子页 miss，并逐子请求追踪 valid。新增定向翻译 miss/回填 sequence；其中无状态更新的条件行应按原 URG 结果核验，不把“执行保持分支”等同于写状态。 |

### 4.7 PMP/PMA 保护（一级 MemBlock → 二级访问权限）

| 五级路径 | 未覆盖规模 | 清晰测试点描述与检查点 | 框架结论与构造方案 |
|---|---:|---|---|
| 访问保护 / PMP 高编号配置组写掩码与锁定 / **P1** | 97 | 通过 CSR 写入 PMP 配置组 1、2（条目 8–23），分别构造未锁、已锁条目和不同写掩码；检查只有可写的字节/字段更新，锁定项保持，再以目标 Load/Store 对照访问权限结果。 | **B。** CSR driver、PMP/PMA 抽象模型、CSR 配置序列已有，且支持 PMP 权限异常区域；但已有写计划主要集中在当前模型建模的低编号 entries，未证明 8–23 组在 DUT 接口和 RM 都能被检查。先核对 `distribute_csr` 对高 CSR 地址的完整传输，再增加高组写映射与锁定对照；不得只在 RM 内改表而不经过 CSR。 |

### 4.8 MemBlock 顶层集成与旁带（一级 MemBlock → 二级接口集成）

| 五级路径 | 未覆盖规模 | 清晰测试点描述与检查点 | 框架结论与构造方案 |
|---|---:|---|---|
| PTW 请求筛选 / Prefetch DTLB 端口 6/7 的页级比较 / **I01** | 8 | 由预取 DTLB requestor 0/1 产生实际 miss，按 noS2、onlyS1、onlyS2、allStage 等适用翻译阶段返回 level=0/1 映射；分别让两段高 VPN tag 匹配或只错一段，检查顶层 PTW 去重按阶段和页级使用正确高段比较。 | **B。** L2TLB agent和 Prefetch DTLB训练 sequence存在；但 requestor 0/1 到 MemBlock PTW 顶层 6/7 的准确连线/阶段编码及实际产生条件需以当前 `tb` 接口确认。先用现有端到端路径触发；若阶段不能从该入口合法产生，则改成筛选器边界定向测试，不声称顶层场景已覆盖。 |
| PTW 请求筛选 / 同 VPN 的进行中响应与新 miss 去重 / **I02** | 3 | 使新 PTW miss 与已登记、尚未完成的匹配响应重叠，检查 DTLB 内部是否先挡掉同阶段重复请求；若确有顶层 replay mask 更新，再核对对应 requestor 位，不能以每拍重写的旧值假定“bit变化”。 | **B。** L2TLB 请求和响应可受控，但要同时形成 wait/replay 窗口并区分 request stage。新增两笔关联事务和周期级响应控制；场景只在实际顶层向量发生有效变化时检查该位，否则把检查放在 DTLB 内部去重层，避免构造 DUT 不可能出现的顶层事件。 |
| WaitRob / GPF 等待 ROB 队首时的 requestor mask / **I03** | 4 | 让普通 Load 命中已缓存 GPF，但 ROB 较老请求暂时阻止目标到 pendingPtr；检查 WaitRob owner 与 requestor mask 被锁存，之后放行 older ROB、完成 GPA 补取并正确报告异常。分别覆盖四个 mask 位及合法入口限制。 | **B。** 当前 backend cycle/commit owner 和 DTLB GPF 路径存在，但需要锁住 ROB 队首并保持 GPF wait 窗口。增加明确的老/新 ROB 主表、GPF 映射及等待释放 sequence；requestor 3 若没有合法外部来源，不强造 event，只检查对应的设计定义/边界条件。 |
| 原子请求路由 / STA1 选择和反馈身份 / **I05** | 1 | 使用原子专用入口让 STA0 无请求、STA1 有合法请求且本拍没有旧原子完成；检查选择器获选 STA1、状态身份写入及反馈归属，原子结果仍按设计送到 LDA0。 | **C/B。** 当前 issue scheduler 将原子 STA 固定到 STA0，虽有 STA agent，但真实主流程不能构造 STA1。需扩展 atomic lane routing 的显式受控策略并添加 directed lane case；不能仅从普通 Store 的 STA1 测试推断原子 STA1 正确。 |
| 预取流水 / L3 sink=2 地址逐级保持 / **I06** | 5 | 在支持 L3 sink=2 的构型里产生合法 region/bitvec/翻译，连续发两笔可区分地址；检查各级 valid 对应拍更新正确地址，不同请求不串配，最终 48-bit 载荷高位补零规则正确。 | **C。** 当前 Stride/Stream 构型固定 sink=1，不能从当前生成预取流量生成 sink=2。优先增加明确开启 L3 sink 的配置 profile；若该硬件配置不在本 DUT feature set 内，则只在预取流水边界做合法输入定向测试，并把主构型标为不可达，不为随机主表增加无意义权重。 |
| 向量 Segment / 共享异常 VA、GPA 和 VS 页表属性 / **I07** | 3 | 通过 Segment Load/Store 的一个分段子操作产生异常，使用与 GVA 不同的 GPF GPA，并对比 VS non-leaf 与最终数据 GPF；检查顶层锁存的 VA/GPA/isForVSnonLeafPTE 来自同一个子操作。 | **C/B。** vecissue agent可见，但当前 suite不是向量 Segment 完整指令生成/响应环境，主分析范围也已剔除向量专属实例。需独立向量 Segment sequence 或 Segment 边界 driver，使用多个子请求区分故障实例；共享 MemBlock 错误地址输出的验证保留在跨模块测试中。 |
| Trace 旁带 / trap 字段锁存和非 trap 保持 / **I08** | 21 | 驱动 group0–2 的有效 Trace 记录，覆盖异常/中断 itype、cause、tval、priv、末条宽度、iaddr/ftqOffset；再发普通记录或 valid 空拍，检查 trap 字段只在合适记录更新、组别数据不串配。 | **C。** 当前 agent 目录无 Trace agent，LSU main table不能生成 Frontend Trace group payload。新增 Trace interface/transaction/monitor/driver及 `top_tb` 接线，或在更高层整核 Trace 环境验证；普通 CSR trigger 输入不能替代 Trace 输入。 |
| MBIST 旁带 / 阵列选择、返回 ack 和数据透传 / **I09** | 20 | 在非零 MBIST 构型选择可回读阵列，发读/写操作，等待 ack 和数据；检查 MemBlock 内部阵列返回、pipeline 输出和总线输出逐位一致并与选中目标相关。 | **C。** 现有 MemBlock MBIST 输入绑定 0，环境无 MBIST agent。需D7所述 DFT/MBIST边界 agent与非零配置；覆盖内部通路可从单阵列开始，再扩展全阵列/目标选择。 |
| CtrlUnit MMIO / 前端内部 A-D 队列入队、出队和回绕 / **I10** | 44 | 在 PMP/PMA 放行后向 CtrlUnit MMIO 窗口发合法读/写，触发内部 A/D 队列实际入队、消费和 wrap；检查指针只在对应 enqueue/dequeue 条件更新，A 请求与 D 返回身份匹配。 | **B。** CSR/PMP/PMA、DCache agent、LSU主流程存在；但普通内存 responder可能会把该地址当外部内存，且不一定启用内部 CtrlUnit 路径。增加专用地址 decode/responder选择和寄存器 transaction sequence；以内部 `do_enq/do_deq` 有效事件核验，不靠地址命中推断。 |
| Frontend Bridge / I-Cache A-D 缓冲握手及回绕 / **I11** | 138 | 从 Frontend 发真实取指请求，对端按 A source/size 返回匹配 D 数据；让两方向队列分别 enqueue/dequeue 并跨深度回卷，检查 valid/ready 握手、source、数据和读写指针不丢不重。 | **C。** 当前 env没有 Frontend Bridge/I-Cache A-D agent；memblock LSU testcase不能产生取指流量。新增前端桥协议 agent 与 `top_tb` 接口，或者在 Core/Frontend 独立环境验证；不应把 DCache LSU通道当作 I-Cache 请求替身。 |
| Backend-to-Top bypass / CLINT time 与 MSI payload 一级寄存 / **I12** | 4 | 在能驱动该输入的上游/边界环境中送两组不同 CLINTTime/MSI payload，中间插入 valid=0；检查输入 valid 时数据被捕获，输出 valid 延后一拍且 payload 与对应输入一致，空拍不覆盖有效保存值。 | **C：当前 memblock agent 不能驱动该输入。** `io_mem_to_ooo_ctrl_agent` 里的 CLINTTime/MSI transaction 字段只由 DUT 连接镜像到 interface，连接方向是 RTL→interface，且其 `send_pkt()` 为空；`backendToTopBypass_agent` 驱动的是 cpuCriticalError、cpuHalted、msiAck，不是 CLINTTime/MSI payload。需新增真正连接到上游输入侧的 driver/agent，或在更高层有权驱动该接口的整核环境验证；接通后再加 directed valid/invalid 间隔和一级延迟 checker。 |
| CSR 性能事件 / 事件选择器、使能、抑制与计数输入 / **I13** | 247 | 通过 CSR 控制通道写 mhpmevent3–31 等事件字段，分别设置 OF、MINH、S/VS/U inhibit、事件选择位和计数器使能；让匹配/不匹配事件发生，检查每个实例写使能与事件过滤行为。 | **B。** CSR agent有完整控制接口，CSR randomizer和高层模型可复用；但 MemBlock performance event input组合、计数器分组与各字段写入/生效的逐项检查未从当前通用 sequence得到保证。新增 CSR directed sweep 和 event pulse 检查；HPM 0–15 未接 LSU 选择器的项需保持为接口边界/连线核验，不能人为制造消费者不存在的事件。 |

## 5. 按场景编号索引的统计与优先级

| 优先级 | 五级测试点编号 | 未覆盖行数 | 主要目的 | 当前框架结论 |
|---|---|---:|---|---|
| P0 | T1 | 2,726 | 预取 DTLB 多 way refill、权限和属性 | B：真实流已有，way/属性定向控制与检查不足 |
| P0 | L1、L2、L3 | 1,795 | replay、严格等待、异常 owner 与完整上下文 | B：接口在，精确冲突/时序缺定向序列 |
| P0 | B1、B2、B3 | 1,187 | Sbuffer 多槽写入、读出和竞争 | B：刺激通道存在；内部写口/读口/等待状态不可见，逐项 Line 检查需只读观测与 checker |
| P0 | U1、U2、U3 | 247 | NC 合并、前递、D 错误归属 | A/B：端到端流在，缺受控同项/错误场景 |
| P1 | D3、D4、D5、D6、D8、D9 | 254 | MSHR、CtrlUnit、Probe/Release、错误注入和 LR/SC | B：DCache agent可用，事务次序和状态检查不足 |
| P1 | P1 | 97 | PMP 高编号条目写入与权限检查 | B：CSR/PMP模型在，高组 DUT/RM 对应未确认 |
| P1 | T3、T5、T2、I01–I03 | 188 | GPA 补取、Filter、PTW 去重和 WaitRob | B：翻译响应通道在，需多请求并发/精确事件控制 |
| P1 | S02、S03、S05、S06、S08、S09 | 52 | 数据旁路、AMO replay/CAS、misalign 恢复 | B/C：真实接口存在，但 lane/beat/页故障条件需定向构造 |
| P2 | H1、H2、H3 | 46 | Stride/PHT 训练和预取仲裁 | A/B：训练流存在，预测目标和仲裁条件需明确检查 |
| P2 | D7、I07–I11、T6、I05、I06 | 215 | DFT/Trace/Frontend/专用路由/L3 配置 | C：需扩展接口、构型或独立边界测试 |
| P0（先审阅） | S04 | 17 | AtomicsUnit 互斥状态分支 | D：疑似不可达，先复核并决定是否排除 |
| P2 | I12、I13、I10、L5、L6 | 364 | bypass、CSR性能事件、MMIO与共享队列恢复 | C：I12 当前无驱动入口；其余按具体入口补 directed sequence，向量共享功能需独立 suite |

说明：优先级表示减少主要功能覆盖缺口的建议顺序，不表示 safety/architectural importance 排序。由于不同场景行数反映硬件展开倍数，行数很大的 T1 代表多个 way/字段实例，并不意味着它比单一关键状态转移更重要。

## 6. 推荐的框架完善路径

### 6.1 优先复用现有真实主流程

先为 T1/T3/T5、L1/L2/L3、B1/B2、U1/U2/U3、D3/D5/D6、S02/S03/S06/S08/S09、P1、H1/H2/H3 等添加场景化 sequence，而不是新建一套仿真环境。每个 sequence 只控制必要变量：目标 UID/ROB、VA/PPA 映射、输入 lane/slot/way、response gap 和 data pattern；通过真实 agent handshake 产生 DUT 事件，由既有 RM/checker 检查事务最终效果。B1/B2/B3 若验收目标包含 SbufferData 内部写口、读口或等待掩码，还需增加只读内部事件观测与 checker；现有对外 Sbuffer agent 和内存 overlay 只支持刺激与端到端效果验证。

建议共用的构造能力：

1. **确定性主表事务模板**：支持指定操作、地址、ROB 顺序、关联 Load/Store、translation 属性和原子子操作，同时保留现有主表合法性检查。
2. **响应事件控制**：对 DCache/L2TLB/Sbuffer responder 按已观察到的真实请求身份延迟、选择回应端口并注入合法数据/错误，不能预先猜 source 或靠固定拍数配对。
3. **目标 lane/slot/way 受控入口**：优先通过合法请求顺序占据目标资源；只有资源本身无法由接口选择时才在 module boundary 做定向验证，并清楚标注层级边界。
4. **每点专属 checkpoint**：检查 handshake、资源状态转换、最终写回/内存 overlay、异常身份和 replay 次数；覆盖采样不能代替正确性检查。
5. **场景可调参数**：若要加 plusarg/cfg 参数，按 `memblock_parameter_management_rule.md` 分类；只把跨测试真正需要的控制参数提升为公开字段，场景固定常量留在 sequence 内。

### 6.2 对当前接口缺口采用独立边界测试

D7/I08/I09/I11/T6 需要当前 env 不具备的 MBIST、Trace、Frontend Bridge 或 PTW A/D endpoint。先判断它们属于本次 MemBlock LSU UVM 范围还是独立子系统范围；若纳入本框架，按完整 agent 规则新增 interface、transaction、driver、monitor、connect 和 testcase。若不纳入，应在报告中固定标记为“本环境没有输入通道”，不要把 line 排除误写成 RTL 不可达。

I06 先确认当前配置的 L3 sink 是否为产品构型。当前 Stream/Stride 对 sink=2 固定无有效来源，故不能通过提高请求随机权重解决；只在支持 L3 的构型打开入口，或用预取 pipeline 边界测试验证该级。

### 6.3 时序极难构造时采用定向用例

以下情况比随机权重更适合独立 directed sequence：Sbuffer 两写口同拍竞争（B1）、旧 Store inflight 时新槽分配（B3）、同一 MSHR 的冷 Load→Store 合并（D3）、Probe/Release 生命周期（D5/D6）、Uncache 同项合并（U1）、DCache D beat 精确回放到 lane（S02）、AMO replay/CAS.Q STD1（S03/S05）、跨页 misalign fault（S08）以及 WaitRob/GPA ownership（I03/T3）。

定向测试应以 `valid && ready`、source/ROB key、响应事件或状态握手推进，不应把固定 `#N`/固定周期延迟作为唯一时序保证；有意保持 outstanding 时，driver必须等待对应资源事件后再推进下一步。

## 7. 当前统计中需要重新审阅的不可达候选

当前过滤脚本的 1,646 条静态排除已由 URG 实际报告验证。本文逐行检查剩余 CSV 时发现，**S04 仍有 17 条 AtomicsUnit 行**，其“未场景分析”同样明确称为互斥状态下的重复生成分支，不可通过正常状态转换到达。它们未包含在现有 exclude 清单中，因此仍计入 7,188。

建议后续先独立复核 `AtomicsUnit.sv:441–458` 的状态条件及 URG block 映射；若确认和已排除的 S04 469/471/473 属于同一不可达状态冲突，应更新排除脚本、排除 manifest 并重跑 URG。**本次没有将这 17 条擅自排除，故本文统计仍保持已实际复算的 7,188 条。**

另有 I06 的 sink=2、D7/I09 的 MBIST、I08 的 Trace 等行，属于当前构型/测试接线无法产生目标输入；这与证明 RTL 条件在所有合法构型均不可达不同，因此仍保留为测试框架/配置范围缺口。

## 8. 结论

剩余 7,188 条 Line 不是 7,188 个独立功能。主要集中在 7 个工作包：预取 DTLB refill、LSQ replay/异常、Sbuffer 数据路径、Uncache 合并/转发、DCache/MSHR 与一致性、保护/预取控制、顶层旁带接口。当前框架对大部分访存主路径具备真实驱动底座，但要达到可重复、可判定的特性测试，仍需逐场景增加确定性事务关系、响应时序和结果检查。

Trace、MBIST、Frontend Bridge、PTW 总线桥接及 I12 的 CLINTTime/MSI 输入等少数缺口没有可用的输入驱动 agent，应按产品验证边界新增 agent 或拆到独立模块/整核环境；不能用 LSU 普通主表流量替代。S04 的 17 条互斥分支需进一步静态审阅后再决定是否从 coverage 分母排除。

## 9. 证据文件与源码入口

覆盖率分析及实际复算：

- [剩余 Line 明细 CSV](/nfs/home/lixiangrui/.tmp/coverage_all_20261209/urg_analysis.tEZhm9/memblock_line_uncovered_filtered.csv)
- [不可达排除复算结果](/nfs/home/lixiangrui/.tmp/coverage_all_20261209/urg_analysis.tEZhm9/unreachable_exclusion_result.md)
- [URG 复算报告](/nfs/home/lixiangrui/.tmp/coverage_all_20261209/urg_analysis.tEZhm9/filtered_unreachable_line_report)
- [覆盖率缺口初始分析](/nfs/home/lixiangrui/.tmp/coverage_all_20261209/urg_analysis.tEZhm9/initial_analysis.md)
- [逐行分析最终复核](/nfs/home/lixiangrui/.tmp/coverage_all_20261209/urg_analysis.tEZhm9/line_final_review.md)

主要框架入口：

- [真实访存流程 VSeq](../../../mem_ut/ver/ut/memblock/seq/virtual_sequence/memblock_dispatch_real_smoke_vseq.sv)
- [硬件预取训练 VSeq](../../../mem_ut/ver/ut/memblock/seq/virtual_sequence/memblock_dtlb_hwpf_training_vseq.sv)
- [动态 CSR 随机配置 VSeq](../../../mem_ut/ver/ut/memblock/seq/virtual_sequence/memblock_csr_random_config_vseq.sv)
- [DUT agent 连接清单](../../../mem_ut/ver/ut/memblock/env/src/memblock_env.sv)
- [当前 testcase 编译列表](../../../mem_ut/ver/ut/memblock/tc/tc.f)
- [sequence 参数默认配置](../../../mem_ut/ver/ut/memblock/seq/plus_cfg/default.cfg)
- [测试点拆分规则](../../project_management/flow/ut_module_testpoint_decomposition_rule.md)
- [功能覆盖建模准则](../../project_management/flow/mem_ut_functional_coverage_modeling_analysis_rule.md)
