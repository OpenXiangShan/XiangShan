# MemBlock V2 PMP/PMA 寄存器写入 Line 补测方案（2026-12-12）

状态：已实现并经专项仿真及 URG 核对闭合。

## 1. 目标与专有名词

| 术语 | 在本方案中的含义 | 落点与示例 |
|---|---|---|
| PMP / PMA | 物理内存保护 / 物理内存属性；本版各实现 32 项 | `top_tb.U_MEMBLOCK.inner_pmp` 中的两张表，例如配置项 8 |
| CSR / 分发写 | 后端通过 MemBlock 顶层端口发送的寄存器写入 | `io_ooo_to_mem_csrCtrl_distribute_csr_w_{valid,bits_addr,bits_data}` |
| NAPOT / TOR / OFF | 自然对齐的 2 的幂大小地址区间 / 上界匹配 / 禁用 | 取临时 4 KiB 页时用 `A=3`，恢复原启动配置时保留各自模式 |
| Bare / Sv39 | 不做页表翻译 / 39 位虚拟地址翻译 | 保持 Bare 可利用现有静态模式启动门控；原待命窗口结束后发布 Sv39，放行真实发射 |
| VSEQ / Driver / Monitor | 专项调度入口 / 实际驱动接口 / 被动采样接口 | `basicTest` 选择 VSEQ，现有 CSR agent 驱动并观察分发写 |
| RM / Line / URG | 独立参考模型 / 语句执行覆盖 / 覆盖报告工具 | RM 检查恢复后的访存；URG 逐项核对实际哪个寄存器更新被执行 |

补测 97 项，全部归属同一个 `inner_pmp` 实例：PMP 的高配置寄存器写入 3 项、配置写导致的掩码更新 32 项、地址写导致的掩码更新 16 项；PMA 对应 2、31、13 项。两套表在复位时均未设置锁位。源码对配置引起的掩码更新要求旧配置未锁定、新模式的 `A[1]=1`；已实现的地址写在未锁时会重算掩码。该方案通过真实写入覆盖上述语句，不把锁、权限优先级或软件 CSR 指令译码当成本轮验收目标。

## 2. Flow 与改动范围

`basicTest` 选择 `memblock_pma_pmp_line_vseq` → 复用静态 real-smoke 拓扑 → 主表初始化完成 → 建立恢复副本及写入清单 → 两表分别完成暂写和恢复 → 原静态 Sv39 初始化与等待 → 业务访存、检查及停止。

- 新增 `seq/virtual_sequence/memblock_pma_pmp_line_vseq.sv`，包含 VSEQ 和 CSR 事务序列。
- 在 `seq_pkg.sv` 和 `seq.f` 登记；在 `basicTest.sv` 的 `vseq_starts_l2tlb()` 及 `vseq_owns_static_mmu_csr()` 增加新场景。保持拓扑 `0`、动态 CSR/Fence 关闭；不登记为动态控制场景。
- 复用 `tc_dispatch_real_smoke` 配置，开启现有 L2TLB responder 和 PMA/PMP RM；不新增参数、不修改 RTL、driver、RM、发射策略或已有用例的默认行为。
- 核对源：生成的 `build/rtl/PMP.sv` 中复位配置、CSR 地址译码和掩码更新；`src/main/scala/xiangshan/backend/fu/PMP.scala`；`memblock_pma_pmp_model.sv` 的 V2 复位初始化、`read_entry()` 和 CSR 回放逻辑。

## 3. 实现细节

### 3.1 `build_pma_pmp_program()`

抽象功能描述：主表就绪后，按真实顶层寄存器定义建立一次专项写入清单。它只从现有模型复制值，既不更新模型也不采样 DUT 的结果。

1. 清理本序列私有清单。确认模型可读；父类已等待主表完成初始化，其重置路径已装入 V2 复位表，且专项是首笔 CSR 写的唯一来源。
2. 对 PMP、PMA 各读 32 项。在局部数组保留每项原 `addr_raw` 和原配置字节 `{L,C,Atomic,A,X,W,R}`；若表项不可读或已锁，结束专项并提示复位基线不匹配。每组 8 字节依索引由低字节到高字节组装为一个配置字。
3. PMP 使用地址基址 `0x3B0` 和配置基址 `0x3A0`；PMA 分别使用 `0x7C8` 和 `0x7C0`。对当前表先追加 32 笔对齐的 4 KiB 临时 NAPOT 地址编码，再追加 4 笔相隔 2 的配置字，每个字节写 `0x1F`（未锁、NAPOT、RWX）。
4. 追加当前表 4 笔原配置恢复，再追加 32 笔原地址恢复；地址恢复在最终模式下重算掩码。两表共 144 笔。该函数为零时序，全部原值均在任何专项写实际送出之前取样。

### 3.2 `configure_static_sv39_xaction()`

抽象功能描述：选择当前真实 CSR 事务的启动写入内容，并保持原有启动流程的放行边界。

1. 子类第一次构造事务时建立清单。只要还有专项写待发送，使用父类正常的 Bare 稳定配置作为该笔事务的基础，填入清单中的地址和数据，置分发写有效。每笔复用现有 CSR sequencer 和 driver。
2. 专项批次结束后，将去掉专项写数量的索引交回父类。父类依次执行原有 `pmpaddr0`/`pmpcfg0` 启动写、64 笔保持 Bare 的等待，随后发布 Sv39。父类等待 monitor 确认 Sv39 和数据态 U 后放行 issue 和 L2TLB。
3. 保留父类全局停止条件，退出后没有额外写入者。恢复后的最终软件基线是普通 real-smoke 状态（V2 PMA 复位表加原 PMP0 启动规则），与在临时配置下发射访存无关。

### 3.3 `require_real_smoke_sqr()` 与 `start_static_csr_sequence()`

抽象功能描述：构造专项的静态场景入口，在现有 CSR agent 上启动唯一的 CSR 生产者。

先执行父类的 sequencer 校验，再按已有初始化状态确认选择静态 Sv39、有 L2TLB responder 且可用 PMA/PMP RM。父类 task 只在静态模式调用本专项启动 hook；该 hook 使用 UVM 标准宏把专项 CSR sequence 启动到 `p_sequencer.csr_ctrl_sqr`。`basicTest` 通过场景登记屏蔽默认 CSR/Fence 生产者；相关代理、应答和结束检查继续由父类管理。

## 4. 验证与验收

| 顺序 | 条件与配置 | 验收 | 当前状态 |
|---|---|---|---|
| 1 | 专项 `basicTest/ts=memblock_pma_pmp_line_vseq/cfg=tc_dispatch_real_smoke`，固定种子 261212311，使用原 1 笔业务规模 | 正常完成编译仿真；真实 monitor 记录 PMP/PMA 顺序写入；确认最后写入后的 Bare 窗口内未发射 | PASS |
| 2 | 同一专项，种子 261212312，覆盖率开启；通过现有参数增加业务请求并混合 Load/Store | 确认恢复配置和原 PMP0 启动值；业务完成，RM 检查通过，未出现额外 AF；可只读查看 DUT 中的表项 | PASS |
| 3 | 使用同一排除规则合并通过的专项覆盖 | 按实例、源码行逐条比对，分别记录 PMP 51 / PMA 46 实际增量；本计划的静态可达性判断不计入结果 | +97；闭合 |
| 4 | 不选新专项，运行默认和原 real-smoke | 验证已有用例不启动 P1 写入程序，没有改变原 CSR/Fence 所有权 | PASS |

按最终配置比对址值、权限和用于匹配的掩码。静态对照已确认 V2 模型两表各 32 项的复位配置和地址与生成 RTL 一致。PMP 的 OFF/TOR 项在 RTL 复位时掩码为零，恢复地址会重算该寄存器；这两种模式均不消费 NAPOT 掩码，因此不要求它仍为复位零值。PMA 的恢复掩码与当前基线一致。

恢复正确性通过 CSR 真实输入、DUT 状态、访存输出及 URG 报告相互核验。恢复副本用于产生激励，不能作为 DUT 已经配置成功的证据。高优先级规则、权限拒绝与锁定如需验证，单独设计有明确允许/拒绝地址的用例；默认 PMP0 的宽 TOR 不能作为高号匹配规则已被使用的证据。

## 与初步 plan 差异说明

由「只写 PMP 高组，附加锁及权限例」调整为「通过同一 CSR agent 对 PMP 和 PMA 的所有条目执行可恢复的地址和配置写」。修正了 97 项的范围；单独增加在访存前还原两表、随后复用原启动流程的保护，不添加公共参数或额外的 RM 状态。

## 执行结果

专项 311/312 与默认/real-smoke 313/314 共 4/4 PASS；URG 确认目标 +97，剩 0。证据：~/.tmp/atomic_sta1_coverage/pma_pmp_line.rHw6Iw/results/results.tsv，urg_pma.llpIVi。此覆盖不外推为 32 条均被业务访存匹配。
