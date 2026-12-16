# MemBlock V2 FSM 覆盖补测方案（2026-12-14）

首轮既有 cfg 试跑范围已通过独立评审。两处候选排除已通过静态证明和稳定 PASS VDB 的差分核验。[FSM 独立评审](/nfs/home/lixiangrui/.tmp/cov_closure_20261214/fsm_independent_review.md)

## 1. 术语和范围

| 专用术语 | 含义及落点 |
| --- | --- |
| FSM、URG、VDB | FSM 是 VCS 识别的状态对象及值迁移。URG 从 VDB 生成状态、迁移和命中报告，部分对象来自索引，如队列优先编码器 |
| `cfg`、`vseq`、`basicTest` | cfg 向运行期传参，vseq 调用发射和应答 sequence，`basicTest` 搭建真实 DUT 环境 |
| `lastGrant`、`fire` | 仲裁器最近授权的输入编号。fire 表示 valid 与 ready 同拍为真 |
| DTLB、L2TLB、VPN、Sv39 | DTLB 是一级数据翻译，L2TLB 对其提供下一层翻译，VPN 是虚拟页号，Sv39 是本轮使用的页表翻译模式 |
| NC、MMIO、PBMT | NC 是非缓存内存，MMIO 是设备映射访问，PBMT 为页表内存类型属性。不同类型经过不同请求/返回路径 |
| AMO、LR/SC、CAS.Q、Sbuffer | 原子读改写、保留读/条件写、双字比较交换和 Store 缓冲 |
| CBO、CMO、Probe、TileLink | 缓存块操作及其控制路径。Probe 是一致性请求。TileLink A/D 或 B/C/D 顺序承担请求、返回和一致性处理 |
| SMS、Stream/Stride、sink | 硬件预取来源和目标层级字段。当前 Stream/Stride 的有效 L2/L3 候选均指向 L2 |

限定 V2 `f2145ad6dd8cd2568711123c28ea5859ef1a60f6` 和标量 MemBlock UT。逐仓输入、证据与验收条件见[缺口分析](../../../../analysis/testcase_flow/memblock_v2_fsm_coverage_gap_20261214.md)。

## 2. 建立同版本基线

1. 等待父控制器退出和远端生命周期收敛。按 `summary.log`、`results.tsv`、`job_tasks.tsv`、稳定最终日志或合规证书核对 testcase、cfg、seed、RC、UVM 错误数、真实结束标记。
2. `urg -show availabletests` 与逐配置、逐 seed 的 VDB 测试名求严格匹配，同一 seed 必须唯一。生成仅含确认 PASS 的测试列表。没有 PASS 时保留 smoke 工具校验状态。
3. 用 `urg -metric fsm -show ratios -tests <PASS列表> -format text -dump full_exclusions fsm` 生成实例级比例、细目和签名模板。对每项命中保留测试归属，活跃或不稳定产物留作诊断。保存分母、状态计数及原始日志。
4. 以同版本 PASS 基线替换逐仓命中列，和历史只按实例路径、状态对象、编码、当前 RTL 守卫对比。识别到历史有而新池未跑的场景，优先调度已知可通过的原 cfg。既有未解决 RTL 失败 seed 保持独立证据。

## 3. 先复用 cfg，再验证真实通路

| 批次 | 输入构建和顺序 | 事务验收与跟踪 |
| --- | --- | --- |
| A1 原子 | 按 `tc_dispatch_real_amo_smoke`、`tc_dispatch_real_amoaddd_check_store`、`tc_dispatch_real_lrsc_success_check_store`、`tc_dispatch_real_sc_failure_check_store`、`tc_dispatch_real_casq_check_store`、`tc_dispatch_real_amo_misaligned_check_store` 核对初始有无，再用匹配的基本序列跑短样本。按请求类型先跑正常返回，再验证异常和合法 cache miss/replay。对 Sbuffer 等待，先合法提交一个 store，再发原子操作 | 记录实际 issue、DTLB 终态、Sbuffer drain、DCache request/response、原子结果。无 Sbuffer 占用证据时不把普通 AMO 用例记成等待路径 |
| C1 CBO | 复用 `memblock_dispatch_real_cbo_directed_vseq` 与 `tc_dispatch_real_cbo_{clean,flush,inval,mixed,cold_denied,cold_corrupt}.cfg`，固定每种 opcode 及冷/热地址各自的前置访问。cold isolated 项按既有清单传入 `MEMBLOCK_MAIN_TRANS_NUM=3` 与 `MEMBLOCK_CONTROL_WORKER_TOPOLOGY_MODE=0` | 依据同一 CMO 请求追踪 Req A、Resp D 和 LSQ 接收。失败保留 opcode、地址、ROB 和源 ID |
| C2 Probe 和写回 | 从 `tc_dispatch_real_l2cache_model` 复制候选运行设置，使用已声明 `MEMBLOCK_L2_PROBE_EN` 与 count 权重。一组访问建立真实可探测 line，另一组通过同组不同 tag 和脏 store 触发替换。逐步增加有效并发，限制在 handler/runtime 可承受窗口 | 每个 Probe B 与 ProbeAck C 对应。voluntary Release/ReleaseData C 与 ReleaseAck D 对应。以有效端口握手及观测的分配 entry 统计，不驱动 entry 索引 |
| N1/N2 MMIO 与 NC | 复用 strict NC 或 CBO.ZERO uncache preset。以 `MEMBLOCK_CSR_ENABLE_UNCACHE_OUTSTANDING_0_WT/1_WT` 固定两种 CSR 取值，使用合法 region 和已使能的解释方式区分 NC 与 IO。用 `MEMBLOCK_UNCACHE_RSP_DELAY_{ZERO,SMALL,MEDIUM,LARGE}_WT` 逐级拉开应答，再在支持的 NC 流启用非阻塞 issue。保留有序约束 | 记录 PBMT/地址、请求实际接收、A/D 以及 LSQ 消费。对索引先从小占用开始，递增队列占用并查找高索引及释放低索引后的迁移。重复测出资源限制时把条件和观察落表 |
| T1、P1 翻译和预取 | 复用已有 Sv39 可返回页和硬件训练配置。控制多个独立 VPN 同批到达，将 `MEMBLOCK_L2TLB_MAX_OUTSTANDING`、`MEMBLOCK_L2TLB_RESP_LONG_LATENCY` 与 delay 权重分组变化。SMS 和 Stream/Stride 分开训练，多 region 用同一合法访问模型生成 | 核对 Load、Store、Prefetch 各入口有效接收和应答事务归属。`RRArbiterInit_{5,6,7,9}` 按输出 valid 确认索引更新，`RRArbiterInit_8` 按输出 valid 与 ready 确认。Prefetch 实际 request 由其真实 monitor/接口或波形确认，软件发出的 prefetch 指令本身不足以证明硬件预取仲裁命中 |

首轮只使用既有 cfg 或提供给 runner 的冻结 cfg 配置副本。短 seed 通过后扩展同一配置。各组跑一个无压力对照和至少一个目标压力样本，保留独立 mode 和不可混淆的 cfg/effective plusargs。建议优先 A1、C1、C2、N1，随后 N2、T1、P1。风险等级由首轮真实结果调整。

### C2 已执行结果

1. `tc_dispatch_real_l2cache_model` 的 `2026121421–2026121423` 均严格 PASS，但波形没有可归属的 DCache A/B 请求，不能据此声明 Probe 或写回迁移命中。
2. 可缓存 PBMT=0 Load、Probe 开启且 `MEMBLOCK_L2_PROBE_PRE_START_WT=10000` 的 `2026121424` 严格 PASS。波形观察到真实 Probe B、ProbeAck C，`probeQueue.entries_0` 命中 `0→1→2→0`，`wb.entries_0` 命中非 voluntary `0→1→0`。
3. 同 cfg 加 384 笔 Store 的 `2026121425` 严格 PASS，但大量 Store 以 `0x8000` page fault 结束，未形成有效 C/D 请求，voluntary Release/ReleaseData 仍缺少证据。
4. 以上两批 PASS 的逐仓合并新增 28 条迁移和 15 个状态，累计达到 109 / 3,078 条迁移、121 / 283 个状态。逐仓结果、seed、cfg、有效 plusargs、日志和波形保存在 `/nfs/home/lixiangrui/.tmp/cov_closure_20261214/fsm/c2_short` 和 `/nfs/home/lixiangrui/.tmp/cov_closure_20261214/fsm/c2_cacheable`。
5. `2026121426` 在恢复权限后触发 `INT_WB_STA0_TRIGGER_PROVENANCE`。该失败样本不计入覆盖率，先保持 `PAUSED_ANALYSIS`。补充 FSDB 证据前，不将该现象登记为已确认 RTL 缺陷，也不修改 RTL 或验证框架。

## 4. 后备方案与改动边界

- 通用压力控制确有缺口时，优先在继承 `memblock_dispatch_real_smoke_vseq` 的场景对象中复用调度。 `start_main_dispatch_sequence()` 抽象职责是在现有 responder 和正常存储调度边界下启动目标访问模式，当前只识别为可覆盖入口。共用参数进入现有 plus/getter/default.cfg 管理链，读取冻结配置，默认行为保持现有设置。
- 需要控制具体事务序列时，创建专用 vseq，复用现有真实 dispatch/issue/commit、L2、L2TLB、uncache responder 与 top 监视接口。每组小窗口保留 transaction 标识和请求完成证据，遵循实际握手和权限。稀有 Probe 时序首先尝试既有模型的生命周期钩子，避免单为迁移增加绕过协议的通道。
- 若某个功能缺口已由真实 cfg 命中，直接归账。本方案中暂无必须修改的框架函数。后续经授权新增 cfg 或 vseq 才维护 `seq/seq_pkg.sv`、`seq/seq.f` 以及真实 DUT 测试清单中的相应入口。高频服务按实际活动窗口管理 pending，不逐拍扫描全部预先构建请求。
- C2 的下一步是固定合法可缓存 Store 地址和同组替换条件，观察真实脏线的 `Release/ReleaseData` 与 `ReleaseAck`。继续使用原检查、monitor、record 和波形，单独保存每个 seed 的稳定最终日志。失败样本先从 FSDB 追踪 UID 170 的 MAB enqueue 和最终地址，再按责任评审结果决定恢复补测或登记缺陷。

## 5. 验收与排除审查

- 每个新命中可回溯至严格 PASS 的稳定日志及运行时 cfg。按影响实例登记状态和迁移的前后数字。功能迁移应能从有效总线/agent 事件及对应内部被动波形对齐，组合索引同时记录分配使能。候选复位迁移可在独立 reset 场景判读工具是否可采样。
- L3 预取 240 条迁移、MemBlock 状态 2 与关联两条迁移作为首批精确候选，其余静态合并项按逐仓旁证待审。评审输入包含完整实例、对象和仓签名、当前生成 RTL 与不可达关系、恢复构型、候选与原覆盖的差分。获批后对同一 PASS VDB 复算，预期两处候选使迁移分母减 242、状态分母减 1，已命中数量保持。如果正式报告维持当前形状，迁移分母为 2,836，状态分母为 282。若差异偏离预期，先查 URG 表示与排除粒度。保留所有原始数据与排除前报告。
- 真实失败记录 testcase、cfg、seed、首错行及已冻结配置。按项目并发回归和 Buglist 规则确认责任，用同参数专项波形复核。RM 协同仅提供事务标识及链路事件。功能覆盖率协同仅提供采样入口，本方案不实现 RM 或功能覆盖率模型。
