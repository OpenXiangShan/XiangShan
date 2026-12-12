# MemBlock V2 S05：CAS.Q 配对发射实现复查

## 1. 术语与抽象功能说明

| 术语 | 中文含义 | 对象与例子 |
| --- | --- | --- |
| CAS.Q | 128 位原子比较并交换 | 两片地址、四片数据 |
| STA / STD / slot | 地址物理通道 / 数据物理通道 / 逻辑标签 | 当地址走 STA1 时，逻辑标签 2 走 STD1，但标签仍为 2 |
| epoch | 动态执行代次 | 确保已失效的同 UID 采样不污染新执行 |
| RM / CHECK_STORE | 参考模型 / 最终内存效果检查 | 前者核对握手、写回，后者核对内存 |
| URG / Line | 覆盖率测量报告 / RTL 行级覆盖项 | 按 AtomicsUnit 实例报告各分片赋值行 |

## 2. 参数、发射调度与采样检查

### 2.1 `get_amo_std_pipe_index()`

抽象功能描述：给原子发射及采样校验提供一致的期望物理数据通道。

此前所有原子数据均固定 STD0。现在 `MEMBLOCK_AMOCAS_Q_PAIRED_STD_EN` 在启动时读取并校验，默认保留原行为，开启时仅 CAS.Q 使用配对。以下源码体现配对只依赖已冻结的地址通道和逻辑标签，与 payload 及动态状态无关：

```systemverilog
if (amocas_q_paired_std_en == 0 || fu_op_type != MEMBLOCK_LSUOP_AMOCAS_Q)
    return 0;
return slot[0] ? 1 - amo_sta_pipe_index : amo_sta_pipe_index;
```

### 2.2 `route_atomic_target_slots()`、`is_issue_item_state_eligible()` 和 `mark_atomic_issue_snapshot()`

抽象功能描述：入队阶段确定合法分片和物理端口；选片与实际握手阶段拒绝映射不符的项。三个入口各司其职，不重新计算操作数，也无需扫描其它 UID。

之前入队和两处合法性检查均将 STD 限死为 0；替换为同一选择规则后才可沿已有驱动通道捕获 STD1 握手。端口选定后存入 item，中间的持有、发射选择、逻辑 mask 及代次保持原样。选片校验保留端口上界（`item.issue_pipe_index < MEMBLOCK_DUT_STD_PIPE_NUM`）和精确队列项身份，真实发射仍要求该逻辑片未登记，两个地址片仍要求在同一 STA。记录 `ATOMIC_STD_FIRE` 只针对确认握手后的 STD1 分片。

### 2.3 `observer_atomic_std_sample_matches()`

抽象功能描述：在被动核对中判断真实数据握手是否对应冻结的原子片，按期望端口、标签、ROB 和数据核对。

此前比较要求 `pipe == 0`。现在采样入口按原子的操作类型和观察到的标签计算期望物理编号，比较入口要求 `slot < 4 && pipe == expected_pipe` 并保留剩余约束。动态执行代次、失效代次、标签掩码和冻结数据比较没有改变；soft testcase 保留 CAS.D 错端口/数据负例，补充 CAS.Q 正确 STD1、错误 STD0 两个判别样本。原有旧值写回和最终内存效果算法未变。DUT 没有原子 STD 写回，验收采用真实握手。

## 3. 与计划的差异

功能流无差异。两处实现细节补充：STD1 成功发射后输出可核对的 UID、ROB、标签和 issue epoch；既有被动比较自测增加开启配对后的正确与错误端口对照。

## 4. 运行证据

DUT 为 V2 `015cc225bb165353b4deab0673ba0fbfe4643587`。真实测试复用 `basicTest / memblock_dispatch_real_smoke_vseq / tc_dispatch_real_casq_check_store`，每个 seed 8 个业务主表项及末尾 1 个 CHECK_STORE。六个真实 DUT seed 均满足退出码 0、UVM ERROR/FATAL 为 0、出现 $finish 和测试通过标志。报告按完整用例身份过滤，只统计通过的真实 DUT 测试。

| 场景 | seed | STD1 实际握手逻辑标签 | AtomicsUnit.sv 600 / 604 / 608 / 612 |
| --- | --- | --- | --- |
| 默认对照 | 261212553 | 无 | 0 / 0 / 0 / 0 |
| 选 STA0 的配对 | 261212551、261212555 | 1、3 | 1 / 1 / 0 / 0 |
| 选 STA1 的配对 | 261212552、261212556 | 0、2 | 0 / 0 / 1 / 1 |
| STA1 配对且关闭 CAS prefill | 261212554 | 0、2 | 0 / 0 / 1 / 1 |
| 两组配对并集 | 以上四个配对 seed | 0、1、2、3 | 1 / 1 / 1 / 1 |

现有 RM 检查确认两组配对均有 `source=3`、16 字节的 CAS 成功内存效果，`CHECK_STORE` 比较通过。
关闭 prefill 的对照中，RM 的旧值写回比较通过，未生成成功写效果（`checked_effects=0`）；该对照未额外建立失败 CAS 的内存无写检查。

真实握手佐证示例：seed 261212551 的 UID2、ROB 0/2 先后从 STD1 发射标签 1、3，属于实际 `valid&&ready`；seed 261212552 的 UID4、ROB 0/4 从 STD1 发射标签 2、0，监视检查及最终写回均通过。实际报告实例为 `top_tb.U_MEMBLOCK.inner_atomicsUnit`。

软件自测 seed 261212557 在 `soft_test_tc_lsq_amo_admission` 出现 CSR 监视器 `RM_CACHE_ERROR_CONTROL`。用历史别名 `tc_lsq_amo_admission_soft`、同 seed 分别复跑 S05 当前二进制与 S05 前的 I11 二进制，两者均得到相同的 10 条 `cache_error_enable缺少有效采样身份或含X/Z`，未引入新的软测报错。该问题未在本项修改，也未将失败测试加入覆盖并集。

证据目录：

- 回归清单和稳定日志：`~/.tmp/atomic_sta1_coverage/s05_casq_pair.70Hzjs/results`。
- 逐例握手和覆盖：`~/.tmp/atomic_sta1_coverage/urg_s05_paired.W1uCkS/std1_fire.tsv`、`line_results.tsv`。
- 软件自测基线和复跑：`~/.tmp/atomic_sta1_coverage/s05_soft_alias.0E2oQd`。
