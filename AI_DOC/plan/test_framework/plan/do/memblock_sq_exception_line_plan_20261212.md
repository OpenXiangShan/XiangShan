# MemBlock V2 Store 异常缓冲 L3 标量覆盖试点

## 1. 专有名词与抽象功能说明

| 名词 | 含义和示例 |
|---|---|
| ROB 队首 | 后端最老的活动指令，由 `pendingPtr.flag/value` 表示。本试点 MMIO Store 到队首后才能发总线事务。 |
| STA / STD | Store 的地址与数据发射通路，例如主表中的地址 `0x80001008` 与独立的固定写数据。 |
| PBMT / MMIO | 页表内存类型；本试点 PBMT=2 经 DTLB 使一笔普通 Store 使用外部 Uncache I/O 路径。 |
| A / D、source | TileLink 请求和响应通道；响应沿用 A 握手时登记的事务编号。 |
| PF / AF | 页故障和访问故障。本试点年轻 Store 因非规范地址产生 PF，老 Store 因 denied 应答产生 AF。 |
| L3 / Line | 本轮覆盖率表的异常缓冲场景编号及代码行覆盖率项目。 |

## 2. 边界和审查结论

DUT 来自 `../RTL/XiangShan`，提交 `015cc225bb165353b4deab0673ba0fbfe4643587`。L3 中 SQ 共有 117 项：89 项依赖向量候选，26 项可用标量构造，2 项共享代码在合法标量顺序下不可达。SQ 的 `storeAddrIn[0:3]` 接标量流水线，`[4:5]` 接向量异常，`[6]` 通过正常的 `mmioStout.fire` 得到 MMIO 异常。具体连接见 `StoreQueue.scala:233,517,588,1110`。初期只尝试 10 项：`StoreExceptionBuffer.sv:569,572,943–948,950,951`，现有排除范围和分母不变。

独立审查已验证两条普通 PF 无法达到缺失的右侧候选；必须用真正的非 NC MMIO Store。MMIO 只有在真实 ROB 队首时启动，已在缓冲中的年轻异常不能先得到 redirect。`536/570` 要求驻留的异常比队首 MMIO 更老，不人为制造。其他 16 个标量项将基于真实 STA 和 D 握手二次对齐，本试点不改公共 responder。

## 3. 激励实现

### 3.1 `build_main_table()`

抽象功能描述：通过已有的手工主表导入入口构造两条相互独立、年龄固定的对齐 Store，让地址、数据、ROB 索引和首发时序进入真实后端通路。

| 顺序 | 首轮 ROB | 环回 ROB | VA | STD | 首发 delay |
|---|---|---|---|---|---:|
| M | 0/0 | 0/159 | `0x80001008` | `0x12345678AABBCCDD` | 0 |
| F0 | 0/1 | 1/0 | `0x0000400080003000` | `0x0FEDCBA987654321` | 0 |

1. 校验请求数是 2，并要求固定 ROB 起点为 0 或当前实现的最后一个索引。起点复用已有 `MEMBLOCK_ROB_START_FIXED_VALUE` 参数。
2. 清空本地手工主表，按 M、F0 的逻辑顺序填入对齐 SD、`imm=0` 和本表绑定的 STD 数据。计算 ROB 指针时按 `MEMBLOCK_ROB_SIZE` 回绕；以顺序号作为手工主表的索引。
3. 由原导入函数生成真实 UID 并初始化状态表，再交回原编排及终态检查。

### 3.2 `start_main_dispatch_sequence()`

抽象功能描述：在原真实访存 vseq 内只替换主表生产者，其余 CSR、L2TLB、issue、commit、redirect 和总线应答继续由父类启动并回收。

通过现有 UVM 启动宏在虚拟 sequencer 启动新主表。新场景显式登记到 `seq_pkg.sv`、`seq.f` 和 `basicTest.sv` 的静态 CSR、L2TLB 所有权判定；静态 U 态 Sv39 启动配置保持 PMM=0。配置 `cov_sq_exception_line.cfg` 沿用原参数：PBMT2 固定、取消随机翻译错误、固定 Uncache denied=100、corrupt=0，D 使用 101–1000 拍的已有延时档位。两条均由常规 STA/STD 驱动；不产生内部激励或伪造队首。

## 4. 验证与验收

在 worktree 根目录运行下列命令，结果目录必须是 NFS 共享的空目录；复用覆盖率编译的其他批次可选相同 mode 改用 `--no-compile`。

```bash
source ../.envrc
cd mem_ut/ver/ut/memblock/sim
out=$(mktemp -d "$HOME/.tmp/atomic_sta1_coverage/sq_exception_line.XXXXXX")
../scripts/run_eda_regression.sh --tc basicTest \
  --ts memblock_sq_exception_line_vseq --cfg cov_sq_exception_line \
  --seed 261212340 --mode l3_sq_exception_line --jobs 1 --compile \
  --coverage --no-wave --monitor --record --verbosity UVM_LOW --timeout-ns 2000000 \
  --output-dir "$out"
```

对照运行使用 seed 261212341、`--plusarg +MEMBLOCK_ROB_START_FIXED_VALUE=159`。必要时使用相同输入重跑并打开波形。检查真实 M 请求的 A/D source、D opcode/denied、F0 的 STA 接收和 PF 驻留、`s2_valid_6 && reqValid && !reqSel_res_0_valid`、SQ 缓冲更新为较老的 M、正常异常 redirect 与年轻 Store 重新发射。只有原终态检查通过、原仿真正常退出且 URG 的目标行有新增命中，才计入覆盖率；仅 PASS 不代表场景闭环。精确同拍的两组需再经实际时序校准：无旧候选时 M 和 F0 同拍、有 F0 驻留时 M 和 F1 同拍。

## 5. RM 与覆盖率协同

本计划复用现有 RM、异常地址检查和外部写记账。注入 denied 的 D 并不意味着 responder 已接受的物理写被撤销；以已有总线账本检查。内部候选和仲裁信号只作为覆盖证据采样，不用于驱动。继续使用已有 URG 排除脚本，不新增覆盖模型。

## 6. 执行中补充：SQ 剩余 16 行与 LQ 18 行（IMPLEMENTATION_DELTA）

来源：双 Store 试点已通过 seed 261212340（普通索引）和 261212341（ROB 环回），目标 10 行全部命中。原始记录位于 `~/.tmp/atomic_sta1_coverage/sq_exception_line.hxMZF7/results`，覆盖报告位于 `~/.tmp/atomic_sta1_coverage/urg_sq.XFip0M`。后续计划仍属于原 L3 标量范围，分母和排除不变。

### 6.1 组合同拍候选

以下“同拍”按异常缓冲的比较级定义：SQ 是 `s2_valid_6` 与任意标量 `s2_valid[0:3]` 同时有效；LQ 是 `s2_enqueue_5` 与任意标量 `s2_enqueue[0:2]` 同时有效。它不是两个顶层写回同时有效。

| 场景 | 主表顺序（从老到新） | 比较级开始前的驻留记录 | 本拍期望 | 行 |
|---|---|---|---|---|
| SQ 无驻留 | M、F0；延迟 F0 | 无 | 右侧 MMIO AF M 比新来了的 F0 PF 更老，M 入寄存器 | `541,862–866` |
| SQ 有驻留 | M、F0、F1；F0 首发，延迟 F1 | F0 | M 比驻留 F0 和新到 F1 均老，M 覆盖驻留记录 | `535,538,849–854,856–857` |
| LQ 无驻留 | C、N、F；延迟 C 和 F | 无 | NC AF N 比本拍 F PF 老，N 入寄存器 | `616,796–801` |
| LQ 保留驻留 | C、E、N、F；第 2 轮 N 先发，E 的 PF 先驻留，延迟 C 和 F | E | E 的 ROB 早于 N 和 F，保留 E | `610,611,784,792` |
| LQ 更新驻留 | C、N、E、F；第 2 轮 N 先发，E 的 PF 先驻留，延迟 C 和 F | E | NC AF N 比 E 和 F 老，以 N 更新寄存器 | `610,613,784–790,792` |

M 继续使用试点 SD、PBMT2 I/O、原 VA/STD。F0 使用首轮 F0 的地址与数据，F1 是对齐 SD `VA=0x0000400080004000`，STD 固定为 `0xCAFE8ACE13572468`。F0/F1 的 PF 均来自非规范地址。

LQ 使用静态 U/Sv39 配置，`mPBMTE=1`、S1 PBMT1=100。N 是 `LD VA=0x80001008`，经外部 Uncache 收到 denied 后产生命中 LQ 端口 5 的 Load AF。E 与 F 是不同的非规范 VA 的对齐 LD（分别 `0x0000400080003000`、`0x0000400080004000`），期待 Load PF。C 是前置对齐 SD，`VA=0x0000400080002000`，固定 STD 数据、`std_delay_override_valid=1, std_delay_override=0`，STA 首次发射延时先取 320。C 在碰撞窗口中保持最老且不能提交，使 E/N 的异常先被记录而不提前引发 redirect。C 最后正常产生 Store PF，并走原框架冲刷及重新发射。首次试点只需要一个 NC 事务，不依赖多在途或响应乱序。普通及环回场景的索引从 `0` 或 `MEMBLOCK_ROB_SIZE-1/2` 计算，不能以 8 位端口宽度推断 ROB 深度为 256。

### 6.2 `build_main_table()` 与 `start_main_dispatch_sequence()`

抽象功能描述：以原真实发射编排运行小规模场景，按表固定指令年龄与地址，并为需要对齐的候选设置有限的首发延迟。

保持已通过的双 Store 入口不变。SQ 另提供一个同拍入口，通过已有 `MAIN_TRANS_NUM=2/3` 选择无/有驻留版本。LQ 的无驻留、保留驻留、更新驻留使用不同的 vseq 入口名称，复用同一主表 builder 和枚举；不复用其他控制参数表达场景选择。固定 ROB 起点仍使用原参数。和试点相同，所有事务使用已有指令模板、手工表导入、UID 分配和后端调度。各新增 vseq 都登记静态 CSR、L2TLB 所有权，避免重复启动默认 worker。

### 6.3 `sample_uncache_response_delay()`

抽象功能描述：为试点的真实已接纳 Uncache 事务选择有限而可复现的响应等待，方便把标量地址异常对齐到 MMIO/NC 候选。

先用专项 responder 子类把此 hook 的延时固定为 32 拍；只在各自 vseq 的 `sbuffer_seq` 实例启用该子类。生产父类继续在 A 握手冻结 response record，由原调度器形成 D，并按原握手关闭事务。不存在内部信号到用例的驱动依赖。原代码支持 `uvm_factory::set_inst_override_by_type` 的场景私有用法；可用当前 vseq 的 `get_full_name()+".sbuffer_seq"` 绑定一次，启动日志须实际显示派生 responder。若实例名未匹配，改用 vseq 已有的 `start_background_responders()` 虚函数直接启动该子类，保留三个 worker 的原退出流程。

新候选 F0/F1 的 SQ 首发先从延时 54 附近校准，LQ 的 F 先从 48 附近校准；两处均可用每 seed 一次的测试私有 `std::randomize` 在中心值上下 8 拍扫描，并记录实际选定值。原因：通过的 SQ seed 340 中 F0 首次 STA 在 565.3 ns、M 的 A 在 635.3 ns；原 D 计划到期和 M 的 WB 相差约 8.5 个周期。实际对齐仍以波形中两路候选的有效拍为准。若差距稳定，更新延时中心为“原 delay + D 候选拍 − 标量候选拍”。主表 delay 从各指令进入 issue queue 后起算；不同指令的入队偏移不能当成同一个参考时刻。不修改公共参数或 responder 类。

SQ 与 LQ 都固定正常页表权限及 1 拍 L2TLB 响应，保留原 redirect 和 RM。非规范 VA 的 PF 由 DTLB 本地判定，不过当前 RTL 仍可能发出实际 PTW 请求（seed 340 的 VPN `0x400080003` 已可见）；允许原 L2TLB responder 完成该请求，不以缺少/出现 PTW 请求判断测试通过。Store 的 D 必须为同 source 的 denied `AccessAck`、corrupt=0；Load 为同 source 的 denied `AccessAckData`、corrupt=1。两类 D 的 opcode、握手和 source 仍由原 responder 保证。

### 6.4 检查及独立审查结论

从顶层观察 LSQ 入队、STA/STD/LDA 的有效接收、Uncache A/D 的有效接收、ROB 初始及恢复标识、异常写回和原始 redirect；内部仅采样 `reqValid`、比较级候选、入选 ROB/uop 和地址寄存器。接口分别由现有 issue、SBuffer/Uncache、L2TLB、commit 和 redirect agent 处理，不需要新增 agent。现有 RM 继续验证 AF/PF、精确异常 VA、恢复后未退休指令以及 Uncache 实际已接纳写；被更老异常冲掉的执行实例只留下波形证据，不伪造 ROB fault 终态。若 NC 回流出现异常 VA 被覆盖，保留失败日志并按既有 W47/W48 特征区分；失败不得带入 URG 并集。

独立审查结论：上述 34 行均有合法标量激励路径，方案可进入 coding，实际命中尚需仿真校准。SQ `536/570` 仍不存在合法标量年龄组合：这两个分支要求比 MMIO 队首更老的 live Store 异常在缓冲中获胜；`StoreQueue.scala:849–855` 的 `pendingst/pendingPtr` 检查与原 `lsq_commit_handler.sv:491` 的队首匹配限制排除该条件。178 个向量依赖项不属于本施工范围。验收只接受原测试 PASS、候选重叠及报告目标行一致的结果。

### 6.5 SQ 执行结果

`memblock_sq_exception_overlap_line_vseq` 通过范围只作用于本 vseq 的实例覆盖，使用固定 32 拍 D 延时。条件取样采用每 seed 固定的 `late_sta_delay`（46–62），并提前发第二/第三笔的 STD，只调 STA 首发。首轮入口仍按原方式构造两条 SD，并继续用现有大延时应答。

真实试验 `~/.tmp/atomic_sta1_coverage/sq_overlap.5zNup1`：`basicTest / memblock_sq_exception_overlap_line_vseq / cov_sq_exception_line`，覆盖率开启、关闭波形，monitor/record 开启，6 并发。无驻留用原 cfg、261212350–359（每 seed 2 条）；有驻留用 `+MEMBLOCK_MAIN_TRANS_NUM=3`、261212360–369（每 seed 3 条）。20/20 PASS，UVM_ERROR/FATAL 均 0，结束日志保留真实 AF/PF 与 RM 异常地址通过记录。路径 `~/.tmp/atomic_sta1_coverage/urg_sq_overlap_probe.RkKD3t` 下分别用完整测试标识筛选出两组 PASS，在独立 URG 结果中确认：
- `sq_empty`：`541,862–866` 均为 1/1。
- `sq_resident`：`535,538,849–854,856–857` 均为 1/1。
这 16 行补齐 SQ 所有未覆盖且可合法从当前标量激励构造的行；`536/570` 与向量依赖仍按第 6.4 节保留。

### 6.6 LQ 初次执行与时序取证

`basicTest / memblock_lq_exception_{empty,keep,replace}_line_vseq / cov_lq_exception_line`，配置每 seed 3/4/4 笔，固定 D 等待 32 拍，以 261212400–429 各 10 个 seed 运行。控制器日志、冻结清单和逐 seed 完整日志见 `~/.tmp/atomic_sta1_coverage/lq_overlap.cZYuB0`；筛选 PASS 的逐组 URG 报告见 `~/.tmp/atomic_sta1_coverage/urg_lq_overlap_probe.eZmifB`。30/30 PASS，18 个目标项均未命中。

同一批次的保留/更新两组出现独立的先期行为：在 261212410 中，E 的非规范 VA 是 `0x0000400080003000`，首次与 N 同拍通过 LDA0/1 进入后出现实际外部 A（PA `0x80003000`）和 Load AF；在更老 C 的异常 redirect 后，E 重发得到预期 Load PF，最终 RM 通过。261212420 中也出现 E 的先期外部访问。初次接受的 E 不能作为原设计 PF 驻留的证据。该现象暂按未确认行为保存，需对照真实发射、DTLB 检查及 NC 回流才能归因。

为测量真实比较级拍差，按原配置/原 seed 开启一次独立波形批次：`~/.tmp/atomic_sta1_coverage/lq_overlap_wave.Yr2Fy6`，每组仅重跑 261212401/410/420，D 和发射延时保持初次试验值。确认需要调整的真实输入参数之后，再创建后续覆盖批次。

### 6.7 逐拍校准及第二轮激励调整

两次取证均使用原二进制逻辑、D 等待 32 拍。第二次只以 `+MEMBLOCK_LOAD_PIP_NUM_LIMIT=1` 改变首次发射，结果见 `~/.tmp/atomic_sta1_coverage/lq_wave_serial.s514sL`。六次波形仿真均 PASS。时间取自 `LqExceptionBuffer` 的候选有效位上升时刻，5 ns 为 1 拍；`req_uop_robIdx_value` 和 `s2_req_5_uop_robIdx_value` 用来区分计划内 N 与意外 E。

| 场景/种子 | 原 F / N 的 S2 时间 | 单 LDA F / N 的 S2 时间 | 驻留与结论 |
|---|---|---|---|
| 无驻留 / 261212401 | 850.900 / 860.900 ns | 850.900 / 860.900 ns | F 提前 2 拍，且 F 已先进入 req。实际 F delay=55，基准增加到 57。 |
| 保留驻留 / 261212410 | 800.100 / 1095.100 ns | 805.100 / 1090.100 ns | E 在两次均抢先走 NC，对应 port 5 分别为 865.100、860.100 ns；首个 PF 是 F，故原差值不可用于 N/F 校准。 |
| 更新驻留 / 261212420 | 805.400 / 865.400 ns | 810.400 / 860.400 ns | 单 LDA 时，E 在 580.400 ns 以 PF 正常驻留，N 无需等 E 的 NC 响应；F 提前 10 拍。实际 F delay=46，基准增加到 56。 |

建议第二轮保留单 LDA。在保留和更新两组让 N 的首次发射延时为 0、E 为 12，故即使 E 在 ROB 中较老，也让正常的 N 首先发射，不让非规范地址 E 成为启动后第一条投机 Load。32 拍的 D 等待维持 E 的 PF 先入缓冲的窗口。无驻留模式的 F 延时以 57 为中心，更新模式以 56 为中心；保留模式在唯一 N 恢复正常约 860 ns 的预计条件下，从 57 试起。各中心上下 3 拍扫描，由 seed 冻结一个取值。以波形中的候选脉冲和 URG 结果最终校正，不能由 WB 时间倒推候选命中。对有驻留组同时核对首次 E 在队首 C 的 Store 异常之前产生正常 Load PF（`0x2000`）及无 E 地址的 A 握手；若不符合，禁止拿到达位置偶然相同的行作为方案通过。

第 2 轮经独立审核批准。按上表调整发射顺序，不改变 ROB 年龄。审核和归属检查见 [第 2 轮独立审核](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/lq_phase2_independent_review.md)。

### 6.8 LQ 第二轮验收

第二轮 35/35 PASS，每 seed 3 或 4 笔。再以相同的冻结用例输入采集波形，35/35 PASS。按上升沿之前的比较级状态取样，核对下表中的 ROB flag/value 和 uopIdx（均为 0）：

| 情形 / seed | 同拍候选前的驻留 | 端口 0 的 PF / 端口 5 的 AF | 上升沿后的驻留 |
|---|---|---|---|
| 空 / 261212430 | 无 | 0/2 / 0/1 | 0/1 |
| 保留 / 261212446 | 0/1 的 PF | 0/3 / 0/2 | 0/1 |
| 替换 / 261212470 | 1/0 的 PF | 1/1 / 0/159 | 0/159 |

另外 261212432、261212471 重复观察到对应的空和替换。碰撞前仅看到 N 的外部 A 与匹配 source 的 denied D，端口 0/5 同拍为唯一有效比较候选，碰撞时没有 redirect。上述五个种子的身份单独筛选后，[逐场景 URG](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/urg_lq_wave_confirmed.zbd5IP/driver.log) 中 18 个唯一目标项全部 1/1。见[波形边沿摘录](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/lq_phase2_edges.KXmhIF/collision.tsv)。本计划覆盖 44 个可构造的标量项；178 个依赖向量、2 个合法标量顺序不可达的项目保留在固定分母。首轮 E 的先期外部 A 仍保留为未定性现象。
