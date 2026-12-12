# MemBlock V2 LSQ Replay 槽位 Line 补测方案（2026-12-12）

## 1. 术语与基线

- STA/STD：Store 地址/数据发射；LDA：Load 地址发射，V2 有三路。
- Replay：DUT 将暂时无法完成的 Load 放入独立的重发队列。槽号不是 LQ、SQ 或 ROB 的序号。
- UID 是验证环境的主表编号。首发代次（issue epoch）由 driver 的真实 `valid && ready` 握手续账建立；0 表示该 Load 尚未首次接收。
- 同拍组（cohort）：该专项中按固定 LDA0/1/2 顺序排列的一组三笔 Load。写回（WB）用于确认预热完成及 L2 Store 地址已到达 DUT；是否同拍由各顶层握手的真实时刻证明。
- 新分配 mask：同拍真正首次分配 Replay 的三个入口。以下二进制按 lane2、lane1、lane0 排列。外部 LDA 握手的 mask 仅用于定位，不作为目标证据。
- 起点：DUT `015cc225bb165353b4deab0673ba0fbfe4643587`，同排除文件 Line 164,915/166,934；L1 392、L2 296。直接对照 `urg_data_scalar.mDgyye/remaining_scalar_lines.csv` 的实例、行和覆盖项数。

## 2. 试点场景及实现

配置现有真实发射主表无法控制所有依赖指令同址及 STA/STD 的窗口，复用两类定向 sequence，只在场景本地扩展。共同条件：静态 Sv39、合法对齐可缓存地址、真实 LSQ/发射/提交、既有 RM/trigger/XZ 检查保持开启。定向配置复用 `cov_lsq_addr_wait_directed`；现有 2/14 笔调用保持旧行为，禁止改变公共调度默认、增加新 plusarg 或驱动内部状态。

|场景|触发步骤|观测及验收|
|---|---|---|
|L1 地址等待|较老同址 SD 在主表 0，保持原来延迟 64 的 2 笔对照；扩展模式让 STA 延迟 768、年轻 LD 分批先到。MDP wait=100、strict 分别 0/100，三路 LDA、固定 enq=3。|LD 等待同一真实 ROB/SQ key；实际 `cause[0]`、入口 mask、写到的槽、strict，最后 LD 读到 SD 的数据。|
|L2 数据等待|固定最老 LD 预热，同址 SD 保持原 STA 延迟 64；扩展模式将首次 STD 延迟拉到 1024，年轻 LD 在原 delay=256 后发。MDP wait/store set hit=0，三路 LDA、固定 enq=3。|实证 STA→LDA→STD，`cause[2]` 与实际 SQ key，最后年轻 LD 读到 STD override。|

`populate_wait_transactions()` 抽象职责：生成合法顺序和操作数已知的同址等待场景。继续通过 `get_main_trans_num()` 冻结实际负载，L1=2、L2=2 或 14 时保留旧节奏（L2 实际始终 14 笔）；试点 L1=32/68、L2=32/68，两类最大总量限制 68，避免触及 72 项 Load 容量；不改 `build_main_table()` 和一次收尾 flush。只构造 1 个真实 Store；所有年轻 LD 的 ROB key 由连续表序号生成，不拿 ROB 起始值模拟 SQ 环回。

伪代码：先写入原 Store（L2 另写入原 warmup），为扩大窗口设置两类对应 delay；循环写入年轻 LD，按256 个 issue service tick 及 `(load_index % 9 == 8)` 时多 6 tick 的小间隔（每笔自进入 issue queue 起计）制造批次边界，原规模保持旧值。固定规模以日志与手工表为准。

## 3. 逐行迭代

1. 先跑原 L1/L2 对照及 32/68 笔试点，以单次 PASS VDB 核对分配槽和写入块。跑基础和真实 dispatch smoke。
2. 若缺 `101/011`，先核查是端口没有提供候选，还是实际未分配。优先改变发射批次/重复分配相位。若需要填充，不让填充 Load 误带 L1 的 MDP 依赖；仍不行再另审场景专用 lane 选择和 SQ 环回序列，当前阶段不编码。
3. 逐项看 URG 及必要的只读波形；只并入正常退出、零 UVM ERROR/FATAL、确认 rc=0 的 PASS。失败、先前已覆盖、未达到条件、被授权排除分别计数。分母固定；没有静态证据和复核不得排除。

独立审查：`cfg_coverage` 同意实施 32/68 试点；已吸收 L2 双入口旧行为，验收分别核对 `needEnqueue` 与 `newEnqueue`。尾槽与非连续 mask 目前不足以由配置保证。

## 执行中补充（IMPLEMENTATION_DELTA）

32/68 笔三路和 68 笔双路变体实测后分别剩 L1 311、L2 234 项。独立评审 `cfg_coverage` 确认可在原 sequence 内提供 9 笔固定试点，沿用现有调度。要求 LDA=3、固定 enq=4、组内优先级打开且 global priority 过滤关闭。目标地址为 `0x80001000`（bank 0），填位地址为 `0x80001048`（bank 1），避免第二路因 bank 冲突而重发。

| 主表项 | 指令 | 首发延迟（试点，按进 issue queue 的时刻计） | 优先级 |
|---|---|---:|---:|
| 0 / 1 | LD 预热填位 / 目标地址 | 0 / 16 | 默认 |
| 2 / 3 | 两组各一笔填位 LD；均早于 SD，不受 L1 的 MDP 依赖 | 256 / 384 | 50 |
| 4 | 目标地址 SD | L1 STA 768；L2 STA 64、STD 1024 | 默认 |
| 5 / 6 | 第一组目标 LD | 255 / 255 | 90 / 10 |
| 7 / 8 | 第二组目标 LD | 383 / 382 | 90 / 10 |

每组需同拍三路 LDA 握手，填位完成，两笔目标均写入对应 cause；分开观察 `needEnqueue=101` 与 `newEnqueue=101`。表中相邻批次先按差 1 个 service tick 估计，若实际 admission 跨了更多 tick，用真实握手和波形校准。优先级只在同拍已就绪候选之间排序。使用同排除文件比较逐行差值，保留之前对照行为。

[IMPLEMENTATION_DELTA] 首批 261212040–042 功能均通过，真实握手未出现三路同时发射。第一组填位滞后 2 个 service tick；第二组填位与高优先目标分别比最早目标滞后 4 和 2 tick。保持主表及优先级不变，对应延迟改为 UID2=254、UID3=380、UID7=381，再验证三路握手和实际 Replay mask。



### [IMPLEMENTATION_DELTA] 9 笔试点改为按组共同就绪

**证据与修改目的。** 两轮 261212040–045 均正常结束，但没有 LDA2 握手。首轮 261212040 第一组为 1840.4 ns UID5/6、1850.4 ns UID2；第二轮 261212043 第一组翻转成 1836 ns UID2、1846 ns UID5/6，第二组 2476/2486/2496 ns 仍逐笔发送。旧时序使用各笔独立的队列延迟；只要某笔早就绪，原选择器就立即将它送出，因此相对延迟调整不能建立同一时刻的候选窗口。采用独立评审建议，仅对 9 笔用例用实际就绪条件集合，同时保留原 driver 的端口响应。

**实现前后。** 原 vseq 在静态 CSR 已确认后直接启动通用发射 sequence，每个服务周期由原 scheduler 分别挑选 Load、STA、STD。修改后，原 vseq 的发射任务仍在同一 CSR 门槛之后执行，普通场景调用原 producer；仅 9 笔选择专项子类。在公共发射 sequence 内提供 protected virtual 的候选选择入口，默认继续调用原 scheduler；握手驱动、等待 ready、每端口续账、全局 redirect/flush 及完成条件保留。主表仅把同组 delay 统一为 256 或 384，保留原来 L1 STA 768、L2 STA 64/STD 1024 的时窗；delay 给出最早可发时刻，不再承担精调对齐。

- **`memblock_dispatch_real_smoke_vseq::start_issue_dispatch_sequence()` 和 LSQ 场景覆盖方法：抽象职责**是在原 lintsissue sequencer 上启动唯一的发射 producer。普通场景创建原 sequence；9 笔用例创建专用子类。L2 场景给该子类传入等待 Store 地址的布尔值，由 L1/L2 继承关系决定，无全局参数或其他用例注册变更。
- **`memblock_issue_dispatch_base_sequence::select_dispatch_items()`：抽象职责**是在合法的发射 service 中给出三类候选，不驱动信号或写发射代次。默认把原 `issue_sched.select_issue_candidates()` 的结果交回 `send_issue_cycle()`；后者继续分配端口并按照真实握手记账。
- **`memblock_lsq_middle_fill_issue_sequence::select_dispatch_items()`：抽象职责**是按预热及写回条件，顺序调度两个试点组的首次发射。先使用父类候选，原样保留 STA/STD、预热 Load、历史上已真实接收的 Load；删除两组中尚未首发的 Load，避免被普通仲裁提前发出。预热 UID0/1 必须收到正常 Load WB；L2 额外确认 UID4 STA 正常 WB。以第一组 UID 的首发代次是否已非零决定当前组。请求 `collect_first_loads()` 返回组内当代合法候选，交给原端口分配器。完整组分别按 `5/2/6` 和 `7/3/8` 排列。若发生部分握手或内部重发，未接收者下轮继续按组剩余候选发送，已接收者继续由普通候选推进，由握手日志判断该批是否同拍。
- **`memblock_lsq_middle_fill_issue_sequence::collect_first_loads()`：抽象职责**是查找当前组每个未首发 UID 的合法队列项。从固定顺序遍历至多 3 个 UID，跳过已真实分配首发代次的 UID。在当前 Load issue queue（最多 8 项）按 UID 查找，并由既有 `is_issue_item_eligible()` 校验发射许可、执行代次、重发代次与 flush 状态；未找到任何一项就返回空组以便下一个服务周期重试。正常收尾仍由公开的 terminal/drain 条件控制，复用原无进展报错/专项超时。

**验证。** 先看专项候选日志和实际 driver 同一时钟沿 LDA0/1/2 的 `valid && ready`，不能用阻塞 xaction 的最终累积 mask 推断同拍；随后只读观察 Replay `needEnqueue=101`、`newEnqueue=101`、cause[0] 或 [2]、SQ flag/value、写入槽号和 ROB 数据。若覆盖条件未成立，正常功能通过也不记该目标命中。以这个试点为基础，再按已确认的单双次真实分配调 FreeList 相位，不能靠改变 ROB 初值推断 Replay slot。最近合并报告 `urg_sq.XFip0M` 对应 L1 剩 308、L2 剩 206；同排除口径的 PASS 逐行差值为最终依据。


### 专项结果与覆盖扩展

VCS 编译通过，261212046–050 五项全部 PASS（包含默认与 real dispatch smoke）。三个 9 笔 seed 的两组均有同一时刻的 LDA0、LDA1、LDA2 真实握手；在 Replay 入口处，约 15 ns 后两组分别在实际槽 2/3 和 4/5 观察到 `needEnqueue=101`、`newEnqueue=101`，填位 lane1 未入 Replay。目标 SQ flag/value 皆为 0/0；ROB flag/value 依次为 0/5、0/6 及 0/7、0/8。

| Seed | 场景 | 三路同拍发射（ns） | Replay 入队（ns） | 目标原因及 strict |
|---|---|---|---|---|
| 261212046 | L1 地址等待 | 1845.900 / 2490.900 | 1860.900 / 2505.900 | lane0/2 为 cause[0]，strict 均为 0 |
| 261212047 | L1 地址等待 | 1845.600 / 2490.600 | 1860.600 / 2505.600 | lane0/2 为 cause[0]，strict 均为 1 |
| 261212048 | L2 数据等待 | 1950.600 / 2595.600 | 1965.600 / 2610.600 | lane0/2 为 cause[2] |

原始及采样证据：`~/.tmp/atomic_sta1_coverage/lsq_cohort.c7pkDW/results/status`、`~/.tmp/atomic_sta1_coverage/lsq_cohort_wave.Xui3cP/cohort_fsdb_edges.tsv`。同排除口径合并 `urg_overlap_cohort.dwcaDb`，本试点使 Replay 缺口 514 → 506：L1 308 → 304，L2 206 → 202。

按生成 RTL 的 `needEnqueue` 外层分支、槽更新来源对 506 项核对：

| 剩余条件（从 lane2 到 lane0） | 项数 | 补测刺激 |
|---|---:|---|
| `101`，lane0 SQ 地址/数据索引分支 | 218 | 将已验证组重复发送，补齐 lane0 实际分配槽。 |
| `111`，lane0 SQ 地址/数据索引分支 | 132 | 三路全部为同一 Store 的等待 Load，按地址/数据等待分别跑。 |
| `011`，lane0 SQ 地址/数据索引分支 | 42 | 仅在 LDA0/1 同拍发同一 Store 的两个目标 Load。 |
| `1xx`，lane2 地址索引与 strict | 51 | 使用 `101` 或 `111`，轮换实际分配槽，地址等待同时保留 strict 两种配置。 |
| `11x`，lane1 地址索引 | 36 | 使用 `111`，记录 lane1 的槽。 |
| `01x`，lane1 地址索引与 strict | 24 | 使用 `011`，记录 lane1 的槽及 strict。 |
| `001`，lane0 槽 32 地址索引与 strict | 3 | 单路目标地址等待；前置真实分配使本笔分到槽 32。 |

建议先用 9 笔规模验证 `111` 和 `011` 确有相应 Replay mask，再分小批次拓展（例如每批 8 个同拍组）。各批通过原顶层通道等到已知的同批真实握手，到达 Replay 的流水线经过已有观察确认后再释放 Store；下一批使用真实写回和进度等待前一批腾出队列。每个新分配双入口前进 2，三入口前进 3；72 项深度下，分别用一次单入口新分配改变双入口的相位，三入口用 0/1/2 次单入口新分配改变起始相位。初始预热、实际回收顺序也会改变物理空槽和后续分配，须逐拍观察真实槽号，不能用主表号、ROB 或 SQ 编号推算。此处的 Replay 层级信号只用于采样证明；激励只使用现有顶层事务及外部可观察反馈。


### [IMPLEMENTATION_DELTA] 9 笔相邻入口试点

经评审先验证两个相邻入口组合，同一用例允许地址或数据等待，保持原有 `101` 独立入口。新用例为 `basicTest / memblock_lsq_adjacent_mask_line_vseq / cov_lsq_addr_wait_directed`，沿用原参数：固定发射宽度 3、固定入队宽度 4，`MAIN_TRANS_NUM=9` 和 `MDP_LOAD_WAIT_WT=100/0` 分别选择 L1/L2。只给 `basicTest` 补充新 vseq 入口；其子类放在已编译的现有 LSQ 文件，无公共配置、DUT 或 responder 变更。

**`memblock_lsq_adjacent_mask_line_main_sequence::populate_wait_transactions()` 的抽象职责**是构造两个相邻入队组及共同依赖。主表 UID0–2 三笔正常 Load 预热目标所在翻译和缓存行，UID3 是同址 SD；UID4/5/6 三笔均为等待目标，理论 mask `111`；UID7/8 是两笔等待目标，理论 mask `011`。使用旧 9 笔用例已验证的地址、数据及延迟窗口。L1 保持 STA 迟到；L2 由实际正常 STA 写回解开首次 Load 发射的等待，随后保持 STD 迟到。

**`memblock_lsq_middle_fill_issue_sequence::select_dispatch_items()` 的抽象职责**仍是按当前组真实可发候选安排首次发射。根据局部场景类型选择首组和次组 UID；预热门控按 2 笔（原入口）或 3 笔（相邻入口）处理，选择器继续按同一顺序映射到实际端口。L2 的等待对象随主表从 UID4 改为 UID3，仅影响新入口。两组首发、补发和优先级继续遵守原已有 driver，不从内部信号反向控制刺激。日志需区分 3 个和 2 个实际入口，不把两个端口的候选或双握手当成 Replay 命中。

验收：地址等待 strict=0/100，数据等待三项均仿真；分别在 FSDB 按时钟上升沿证明实际两组 `needEnqueue=newEnqueue=111/011`、cause/真实 SQ key、槽号、目标 ROB，检查 PASS 后再合并统计。没有这些试点结果前不编码高槽 sweep。


**实测结果。** Seed 261212051–053 编译一次后 3/3 PASS，零 UVM ERROR/FATAL。各 seed 的第一组 LDA0/1/2 同拍握手、第二组 LDA0/1 同拍握手；Replay 入队各在约 15 ns 后出现，均为真实首次分配。

| Seed | 原因、strict | 第一次顶层握手 → Replay 入队（ns） | 第二次顶层握手 → Replay 入队（ns） |
|---|---|---|---|
| 261212051 | C_MA、strict=0 | 1890.400 → 1905.400 | 2535.400 → 2550.400 |
| 261212052 | C_MA、strict=1 | 1850.700 → 1865.700 | 2495.700 → 2510.700 |
| 261212053 | C_FF | 1911.000 → 1926.000 | 2556.000 → 2571.000 |

两组 `needEnqueue` 与 `newEnqueue` 一致，依次为 `111`、`011`；第一组实际槽 3/4/5，ROB key 0/4、0/5、0/6；第二组实际槽 6/7，ROB key 0/7、0/8。各等待输入的 SQ key 都为 0/0。证据：`~/.tmp/atomic_sta1_coverage/lsq_adjacent.b7PevK/results/summary.log` 及 `~/.tmp/atomic_sta1_coverage/lsq_adjacent_wave.kPuR6A/adjacent_fsdb_edges.tsv`。仅合并认证 PASS，并使用与前轮相同的排除文件；累计由 165,603/166,934 增至 165,605/166,934，Replay 余项从 506 降到 504，全部新增 2 项均归 L2。逐行报告：`/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/urg_lsq_adjacent_scope.ZInVho/delta/line_delta.csv`。


### [IMPLEMENTATION_DELTA] 高槽补测：每批一条阻塞 Store

相邻入口试点已证明四种目标的前三种能经顶层构造。此前公共 `issue_queue_scheduler::route_all_ready_uids()` 每次只看终态前缀之后的 6 项，因此大批统一把填位放在 Store 前会阻塞目标进入候选队列。本方案每批最多 4 项，并用真实终态前缀推进，不改扫描边界。

每个 sweep 用例在最前面保留两笔与 101 试点一致的正常预热。后续按表重复，一个小批只有一个阻塞 Store。各批内的 UID 由固定主表顺序定义：

| 入口名后缀 | 每批主表顺序 | 组发射顺序 | 探测 `MAIN_TRANS_NUM` | 目标 `MAIN_TRANS_NUM` |
|---|---|---|---|---|
| `_101_vseq` | 填位 LD、SD、目标 LD0、目标 LD2 | 目标 LD0，填位，目标 LD2 | 18/20：4 批，无/有 1 个单笔批 | 142/144：35 批，无/有 1 个单笔批 |
| `_111_vseq` | SD、目标 LD0/1/2 | 目标 LD0、1、2 | 18/20/22：4 批，另有 0/1/2 个单笔批 | 98/100/102：24 批，另有 0/1/2 个单笔批 |
| `_011_vseq` | SD、目标 LD0/1 | 目标 LD0、1 | 14/16：4 批，无/有 1 个单笔批 | 107/109：35 批，无/有 1 个单笔批 |
| `_001_vseq` | SD、目标 LD0 | 目标 LD0 | 10：4 批 | 72：35 批 |

完整入口名为 `memblock_lsq_replay_slot_sweep{后缀}`，统一使用既有 `cov_lsq_addr_wait_directed`。原 9 笔试点继续使用已有入口。仅做 scenario 类型登记，不新增公共运行参数。已有 MDP wait=100/0 选择地址/数据等待，地址等待 strict 继续支持 0/100。单笔批使用真实 SD 依赖的目标 LD，放在目标成组批之前；它必须产生一次实际新分配才能达到预期相位。请求数包括预热和所有真实 Store/Load。

- **`memblock_lsq_replay_sweep_layout` 的抽象职责**是计算主表与发射共用的批边界。固定校验入口 mask 与由 `MAIN_TRANS_NUM` 选择的探测/完整表格；从 UID2 开始计算单笔批和正式批的起止 UID、阻塞 Store UID 与目标 mask。无运行时状态写入，不设公共查表。
- **`memblock_lsq_replay_sweep_main_sequence::populate_wait_transactions()` 的抽象职责**是按批构造任务表。先写两条已知地址预热 Load，再按 layout 逐批写入普通对齐可缓存的 Store 和等待 Load。101 的填位须早于当前 Store；其地址保持与目标不同、同页且不同 bank。每批目标与 Store 同址；依赖 ID 继续由原发射字段分配器挑最近的前序活跃 Store，不注入内部指针。
- **`memblock_lsq_replay_sweep_issue_sequence::select_dispatch_items()` 的抽象职责**是把任意时刻的真实激励限制在前缀当前批。调用通用候选选择器；预热期间只保留 UID0/1，等待其正常写回、终态。随后仅保留当前批 STA/STD 及已发 Load 的普通候选；未发组用固定顺序从现有 Load queue 查询，每项必须满足原 eligibility，包括当前代次，全部就绪才发。在 L1 屏蔽当前批 STA/STD，在 L2 保留 STA；只有当前 Store STA 正常真实写回后才放行当前组。在所有组 UID 已由真实 fire 建立 issue epoch 后，用外部 service 记时再留 8 个周期（试点实测进入 Replay 为 3 个 5 ns DUT 周期），才开放当前批受控 Store 片。下一批在当前批所有 UID 终态后才开放。此前 Store 已清 `active`，不会令下一批 101 的填位误带旧 Store 依赖；已经受理的重发仍保留原生命周期。缓存、LSQ 和 Store 资源均由原模型回收，只有原正常完成流程能结束用例。
- **证据和边界。** 主表构造只发生一次；发射只检查当前批最多 4 个 UID，使用现有 active issue queue，防止全表扫描或无界等待。已有 watchdog 负责失败诊断。逐 seed 核对顶层同拍、Replay 实际 mask/cause/SQ key，记录 lane/槽位。从真实 Allocate 波形及 URG 得到覆盖结果；最初两次预热以及 wrap 后空槽回收顺序需观测确认。只读观察不参与控制，不把槽号或内部 mask 反馈给刺激。

探测批次：`~/.tmp/atomic_sta1_coverage/lsq_sweep_probe.MBgBRE/tasks.json`，seed 261212060–067，专用编译 mode `scalar_sweep_MBgBRE`。覆盖四种组型，包含单笔相位前置和 L1/L2 两种依赖。VCS 编译 PASS，8/8 PASS，每组预期的 mask 及单笔前置真实新分配均已在波形证实。


完整组型 sweep：`~/.tmp/atomic_sta1_coverage/lsq_sweep_full.RjNnRW/results/summary.log`，seed 261212075–089，15/15 PASS；真值表 `~/.tmp/atomic_sta1_coverage/lsq_sweep_full_wave.lKNsTj/sweep_summary.tsv`。共用相同排除文件的 PASS 累计 `urg_lsq_sweep.xaYTnd` 达 166,098/166,934，较相邻入口后的 165,605 实增 493 项，Replay 余 504 → 11。`111` 及单路指定的槽 32 已覆盖；当前 11 项由以下少量低槽分支构成。

### [IMPLEMENTATION_DELTA] 补齐环回低槽

原 35 批已观察到 `101` 无前置单笔的最后一组为槽 71/0，`011` 无前置为 70/71，有前置为 71/0。用同逻辑多运行一组：101 无前置固定 146 项（新增 1 批），生成 MA 和 FF 两项；011 无前置固定 110 项（新增 1 批）验证 lane0 在槽 0 的 FF，011 带前置固定 112 项验证 lane0/1 在槽 1/2 的 MA 和 strict 更新。仅增加现有四批验证入口的三个受支持请求数；唯有对应波形和 PASS URG 都证实才结束本范围。


环回复测 seed 261212090–093 4/4 PASS、零 UVM ERROR/FATAL。wave 实际记录 101 的两种原因均在末次分配写入槽 1/2；011 在对应的 FF 与 MA 变体分别写入槽 0/1、1/2，和目标分支一致。PASS-only 合并 `urg_lsq_wrap.CEDiQr` 相较上一轮再增 11 项，最终 **LoadQueueReplay 19,712/19,712，L1/L2 均 0 项未命中**。使用同排除文件的阶段性全标量结果为 **166,109 / 166,934**；其他并发专项的后续合并另计。保留 `~/.tmp/atomic_sta1_coverage/lsq_sweep_wrap.gIidJR/results/summary.log`、`~/.tmp/atomic_sta1_coverage/lsq_sweep_wrap_wave.HJXPmp/sweep_summary.tsv` 和 `~/.tmp/atomic_sta1_coverage/urg_lsq_wrap.CEDiQr/delta/line_delta.csv`。

实现评审见 [Replay 实现评审](../../review_doc/undo/memblock_lsq_replay_slot_line_implementation_review_20261212.md)。
