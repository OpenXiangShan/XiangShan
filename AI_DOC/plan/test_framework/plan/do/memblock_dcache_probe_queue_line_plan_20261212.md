# MemBlock V2 DCache ProbeQueue 高槽 Line 补测（2026-12-12）

> 执行版以第 6 节为准。原方案保留为第一轮 pilot 的历史记录。

## 1. 术语与抽象功能

| 术语 | 当前测试含义 | 对应实现 | 示例 |
|---|---|---|---|
| ProbeQueue / high slot | B 请求被 DCache 接受后暂存到 MainPipe 交付前的队列；目标高槽编号 6、7 | `ProbeQueue.entries_6/7` | 目标 22 条未命中指令行 |
| MainPipe | DCache 处理替换、Store、Probe 的管线 | `MainPipe.s3` | Probe 需要下游写回队列可接受才能完成其末段 |
| B Probe / C ProbeAck | 外部对端发起的缓存一致性请求、DUT 返回的结果 | `submit_probe()`、B hold、C capture | D5 每条 line 唯一；C 的 Probe owner 由已握手 B 的 source、C opcode 和 line 唯一定位到 token |
| WB entry / ReleaseAck | DUT 写回队列槽、对端对脏行 C 写回的确认 | D6 专项 `memblock_dcache_release_queue_line_responder` | 每个未完成 ReleaseAck 对应一个仍占用的 WB entry；D5 先建立 16 个 ReleaseAck owner，再由 Probe 占用余下 2 槽 |
| warmup | 先用合法 LD 填充后续被 Probe 的独立物理行 | 专项主表的前 16 项 | 使用 set32–47，避开压力 Store 的 set0–23 |
| service cycle | DCache 对端的拍计数 | `eligible_cycle` | 原 D6 ReleaseAck 延迟为 512 拍；D5 将其提高至 4096 拍，为建立拥塞和发送 Probe 批次留出窗口 |

## 2. 新场景的原因

`cov_dcache_probe_batch` 配置已完成 384 项试跑，D5 的 22 条缺口未变。单看配置里的 batch 数量不能推出 ProbeQueue 的使用槽。当前 RTL 的 `Probe.scala` 中槽从最低号空闲项开始分配，ProbeQueue 在 **MainPipe 入口实际握手** 时才归还对应槽；C 应答慢不会直接延长 ProbeQueue 槽寿命，需要由写回队列堵塞 MainPipe 尾部并继续接收新的 B 请求。单一 LR 保留只阻塞同一块，不能让验证端为同块复制多笔 Probe。

D6 波形曾观察到 18 个写回槽同时在用、两笔脏行 C 被端口反压；该历史观察说明此背压可能出现，但不能代替 D5 本次运行的触发证据。D5 专项使用 16 个真实 ReleaseAck owner 和加长的有限响应延迟保留大部分 WBQ entry，再从真实缓存副本发送 B 批次，并通过暂缓第一个仲裁输出的 Probe C，争取让两个 Probe WB entry 占用剩余槽位。C 通道仲裁可能锁住第一个未完成输出，第二个 Probe entry 不一定已成为可见 C.valid；实际槽占用必须由 pilot 波形确认。

## 3. 最终实现方案

实现由固定 testcase `basicTest`、新场景 `memblock_dcache_probe_queue_line_vseq`、新主序列 `memblock_dcache_probe_queue_line_main_sequence`、新 DCache responder `memblock_dcache_probe_queue_line_responder` 和新 cfg `cov_dcache_probe_queue_line.cfg` 组成；不增加 testcase、不改 RTL、不以层级 force 形成缓存驻留或队列占用。地址范围统一采用基线 `cov_dcache_release_queue_pressure.cfg` 的 `0x40000`；下文不再引用 `0x10000`。

- 主表与 cfg：新 cfg 以 `cov_dcache_release_queue_pressure.cfg` 为基线，固定 `MEMBLOCK_MAIN_TRANS_NUM=160`、`MEMBLOCK_MAIN_VADDR_BASE=0x80000000`、`MEMBLOCK_MAIN_VADDR_RANGE=0x40000`、`MEMBLOCK_PADDR_RANGE=0x40000`、静态 Sv39、关闭 CSR/fence 动态切换、关闭周期 flushSb（D5 终态仍由主序列显式请求一次 SBuffer drain）、关闭随机 Probe。前 16 项为 64B 对齐 LD，VA 为 `0x80000800+i*64`；后 144 项复用 D6 六轮、每轮 24 个 set 的 Store 地址和 STD 数据生成公式，ROB key 从 16 开始。L2TLB 页表、内存 responder、PMA/PMP 和真实 A/D/E 流程沿用 D6 cfg。
- D6 复用：从 `memblock_dcache_release_queue_line_main_sequence` 提取单个 Store round/set 填表 helper；D6 保持 144 项和原地址/数据/ROB key；D5 先放 16 个 warm LD，再调用 helper 填 key 16–159。D5 复用已有表导入、终态等待、SBuffer drain 和错误检查。
- Probe 建立：D5 responder 直接继承 `dcache_mem__access_base_sequence`，复用 D6 相同的 ReleaseAck 延迟逻辑，但将 `RELEASE_ACK_DELAY` 定义为本类自己的 `4096` service cycles；不继承 D6 responder，因为其当前 `localparam RELEASE_ACK_DELAY=512` 不可覆写。主序列完成 warmup 前不得建 batch；之后每个 service cycle 以有界 16-owner/16-line 检查判定是否满足：真实未完成 ReleaseAck owner 达到 16、最早到期至少还剩 48 拍、目标 16 条 line 均因真实 Grant/E 流程处于 `ACTIVE`、alias 有效且无同线 Probe、没有 stop/flush/drain。达到条件时一次性调用 `submit_probe()` 注册 16 个唯一 ToN Probe；ReleaseAck owner 上限 16 是测试 responder 容量事实，不等同于 DUT WBQ 容量，也不因注册 Probe 而减少。条件未满足时不部分注册并继续检查，但不重复打印同一原因。若主表进入 terminal/drain 前仍未满足，D5 报告 UVM error 且该 seed 不得被计为覆盖 PASS。
- D5 B/C 合成：复用公共 `service_probe_b_hold()`、`build_probe_b_xaction()`、`process_probe_b_fire()` 和 C owner/assembly。新增的父类扩展点由 D5 子类覆写：采样真实 C.fire 时校验 held snapshot；公共周期 item 即将发送时把当前有效 B hold 合入原 item，并按 D5 固定窗口覆写 Probe C.ready。默认 sequence 的扩展点为空操作，其他 DCache 场景周期行为不变。
- 状态生命周期：仅 D5 runtime 初始 setup 和 responder 的真实 reset 分支清除 `d5_batch_started`、C hold 计数与 held snapshot；`last_cycle_valid` 单独初始化不触碰这些字段。batch 一次成功注册后不可重发。stop prepare/stop、L2 flush 或 responder drain 开始时停止新增 Probe 并释放已有 C hold，剩余 B/C/D owner 由原公共 drain 收敛。
- 地址证据：配置 VA 区间内的 16 条暖行映射由实际 L2TLB seq、A/D/E 协议和 responder ACTIVE map 证明；集合号只用作避免压力 Store 同 set 替换的静态依据，不能代替 pilot 中真实 Grant/E 和 ACTIVE 检查。

## 3.1 执行前修订：建立可判定的背压窗口

第一轮独立审核确认 RTL 存在背压路径，但“有 16 笔尚未到期 ReleaseAck”既不等价于 WBQ 18/18，也不能保证 B 批次到达期间 MainPipe 持续受阻。本节将触发拆成“建立并确认背压窗口”和“在窗口内发送 Probe 批次”两个阶段，公共 responder 仍独占协议握手、token 和 owner 推进。

### 3.1.1 WBQ 占用触发条件

V2 RTL 的 WBQ 为 18 槽。D5 使用的 Release 流由 DCache WBQ 发出 C；完整 C 事务被 responder 接收后建立 ReleaseAck owner；对应 D 在 DUT 侧真实 `D.fire` 后，WB entry 才结束等待。专项内未完成 ReleaseAck owner 数量因此可作为占用证据，计数包括 `dcache_rsp_q` 中的记录与当前尚未 `D.fire` 的 `current_d_record`，排除已经 `D.fire` 的记录、Grant、CBOAck 和容量 reservation。专项不得混入其它主动 Release 流量。

只有同时满足以下条件才允许启动 Probe 批次：

1. 未完成 ReleaseAck owner 恰为 16，且每笔均由真实 C 完整握手建立；不得提高 `MEMBLOCK_DUT_DCACHE_A_MAX_OUTSTANDING`，该上限同时管理 DCache A outstanding、Grant sink 和 response owner。
2. 16 笔均未到期；最早到期记录距当前 `service_cycle` 至少 48 拍，覆盖 16 笔 B 请求逐拍接受、最长 16 拍 C.ready 暂缓和 16 拍协议/调度余量。实际计时以 responder 的 `eligible_cycle` 与 `service_cycle` 差值为准；任一 ReleaseAck 的 D.fire 若在目标两个 Probe WB entry 尚未建立前发生，pilot 判为未命中，不继续把当前批次宣称为拥塞场景。
3. 16 条目标缓存行均由真实 A/D/E 生命周期建立为 `ACTIVE`、alias 有效、无同线活动 Probe；地址唯一且与压力 Store 行不冲突。
4. 当前不在 reset、stop prepare、global stop、L2 flush 或 responder drain 阶段。

ReleaseAck 延迟常量由 512 增至 4096 service cycles，为 16 笔 C owner 建立和 Probe batch 提供时间余量。延迟只提供时间余量，**不作为 WBQ 已满的证据，也不保证两个 Probe WB entry 一定分配**。到期窗口不足、owner 计数不为 16 或目标行前置条件不满足时，不启动 batch，记录前置条件未达成并保留 pilot 波形。sequence 总超时仍为 20,000 service cycles；专项需确认 4096 拍延迟后所有 owner 可在总超时内排空。

16 个 ReleaseAck owner 对应 16 个仍等待真实 D.fire 的 WBQ entry；该关系以 DCache WB entry 在 ReleaseAck fire 前仍处于 `s_release_resp` 为依据。另有至多 2 个 WBQ 空槽可供 Probe 写回占用。专项在目标 B 批次期间对已识别的 Probe C 回复施加固定 16 个 DCache service cycle 的 ready 暂缓，同时继续驱动独立 B 通道。窗口从首个满足 Probe C owner 匹配条件的 C.valid sample 开始，首个 ready=0 item 计为第 1 拍。16 拍只是 pilot 假设：它覆盖 8 个 ProbeQueue entry、ProbeQueue 到 MainPipe 的选择寄存以及 MainPipe S1/S2/S3 的候选吸收窗口，但不构成两个 WB entry 已分配或 WBQ 已达 18/18 的保证。pilot 必须直接观测 WBQ 占用和 `entries_6/7` 的分配/释放；任一目标未达成则该 seed 不计覆盖，完成正常恢复和 drain 后结束，不延长窗口、不重发 batch，也不以 B stall 推断队列满。C.ready 延迟只针对已识别的 ProbeAck/Data；不得延迟 Release/ReleaseData 或其他 C owner。框架逐拍确认被暂缓 C payload 稳定；暂缓期间不记 C.fire、不建立 C assembly owner。

WBQ 反压和 ProbeQueue 槽占用不是同一个事件：WBQ 满先阻止 MainPipe S3 的 Probe 完成，但已进入 MainPipe 前端流水级的请求仍可暂存，ProbeQueue entry 只在 `ProbeQueue.io.pipe_req.fire`（Probe 请求进入 MainPipe）时释放。场景连续尝试发送 16 笔唯一 B；该批次长度覆盖 MainPipe 前端可吸收的请求及 8 个 ProbeQueue entry，但不保证实际分配到槽 6/7。`B.valid && !B.ready` 可能来自 `missQueue.io.probe.block`，不能作为“8 个 ProbeQueue entry 已满”的运行期判据。本方案不据此提前恢复 C.ready，也不读取 DUT 内部 ProbeQueue/MissQueue 状态。现有 responder 在 C.valid 时优先处理 C，因此 D5 需在同一 cycle xaction 独立合成稳定 B hold 与已确认的 Probe C.ready=0；16 拍结束或 stop/flush/drain 到来时停止覆盖 ready，下一周期恢复公共 C.ready arm，再由真实 C.fire 推进公共 owner。pilot 若看到 ReleaseAck D.fire 使 WBQ 提前腾槽，或 16 拍窗口结束时 entries 6/7 未同时完成真实分配，则安全收敛后报告未命中；不得通过人为推迟已到期响应、追加 Probe 或覆盖 DUT 信号来掩盖未命中。

### 3.1.2 两阶段 Probe 发送与回收

```text
阶段 A：沿用 D6 主表产生真实脏行替换；每笔 ReleaseAck 只在对应 C 完整 fire 后登记。
阶段 B：主表完成 warmup 后，每拍统计未完成 ReleaseAck owner，并检查至少 48 拍到期余量、目标行状态及 stop/flush 状态。
        未达到 16 个 ReleaseAck owner 或任一保护条件失败：不启动 Probe batch。
        全部满足：锁存一次 batch_started，逐笔 submit_probe() 登记 16 个不同 ACTIVE 行；B 通道逐拍发送，token 只在对应 B.fire 后进入已发送状态。
阶段 C：公共 body 在 sample/fire 边界负责获取 C payload、计算真实 C.fire、arm 和推进 owner；新增的 `adjust_dcache_cycle_xaction()` 只允许在无既有 C assembly 且本拍 C 是 ProbeAck/Data 时启动/维持暂缓。owner 归属通过以下条件同时确认：C opcode 为 ProbeAck 或 ProbeAckData；C line address 64B 对齐后唯一匹配 D5 batch 中状态为 `WAIT_C` 的 Probe record；C.source 等于对应 B 已握手记录的 source（本场景 B source 固定为 0）；size 为 cache line 大小；ProbeAckData 首 beat 的 param 对该 token 的 target capability 合法。上述字段匹配后，暂缓快照记录该 WAIT_C record 的 token、history token、line、source、opcode、size、param 和数据/掩码等实际 C payload。不能匹配到唯一 token、opcode 不符、source/line 不符或存在 Release C assembly 时不得暂缓，并作为 pilot 失败诊断。ProbeAckData 的首 beat 暂缓期间不建立 assembly；恢复 ready 后首 beat真实 fire 时由公共路径建立 token 绑定的 assembly，后续第二 beat 只由既有公共 assembly 消费，不再启动 D5 hold。held 期间每拍按完整 payload snapshot 检查稳定；不产生 C.fire、不创建 Probe C assembly owner。窗口到期或 stop/flush/drain 提前到来时，停止覆盖 C.ready，下一周期由父 body 重新 arm 当前有效 C 并驱动 ready=1，之后真实 C.fire 按公共路径推进 owner；若当拍公共 arm 指向非目标 C，则不改写该 arm。reset 扩展点清除 D5 私有计数及 snapshot，`last_cycle_valid` 单独初始化或一次 batch 完成不清除它们。
阶段 D：不再创建新 Probe；等待每个 Probe 的真实 C.fire（ProbeAckData 需完整两拍）并按 token/地址回收。
        ReleaseAck 仅由真实 D.fire 清 owner；最后复用原 flushSb 和 responder drain。
```

#### 3.1.2.1 D5 responder 扩展点与实现契约

父类 `dcache_mem__access_base_sequence::body()` 的采样变量是局部变量，子类 `send_dcache_xaction(rsp_xact)` 只能取得待发送 item，不能读取 `sampled_c_valid`、`sampled_req_xact` 或当前真实 C sample。因此 D5 不在子类覆写 `send_dcache_xaction()` 中采样 C，也不在那里判断 `c_fire`。为保持公共状态机和 C owner 唯一归属，测试框架只在该父类增加以下默认空操作虚拟扩展点，由父 `body()` 在拥有 sample/fire 局部变量的边界调用；所有既有 sequence 默认行为保持不变：

| 扩展点 | 父 `body()` 调用位置 | 参数和职责 |
|---|---|---|
| `on_dcache_cycle_sample(sampled_c_xact, sampled_c_valid, c_fire)` | 父 `body()` 已采集所有 channel 的 clocking-block 值、计算 `c_fire` 后，进入公共 D/C/E/B/A fire 状态推进前 | `sampled_c_xact` 是此 sample 的完整 C payload snapshot；仅当 C.valid 时非空。D5 在 hold active 时逐拍校验 C.valid/payload；若 `c_fire=1`，本 hook 只核验 D5 held snapshot 并清理私有快照，不推进公共 owner/assembly |
| `adjust_dcache_cycle_xaction(sampled_c_xact, sampled_c_valid, sampled_b_ready, inout cycle_xact)` | 父 `body()` 完成公共 C/A/B/D/E 选择、arm 和 `service_hint()` 之后，调用 `send_dcache_xaction(cycle_xact)` 之前 | 能访问本拍真实 C sample snapshot 和即将驱动的完整 xaction。D5 在此完成 Probe C ready 暂缓、公共 C arm 撤销/保留以及同帧 B payload 合成；不得自行记账 B/C fire |
| `on_dcache_runtime_reset()` | 父 `body()` 启动时完成初始 `clear_runtime_state()` 后，以及每个 `reset_active` 分支调用 `clear_runtime_state()` 后、发送 idle item 前 | 清除 D5 私有 batch/hold/snapshot/counter；不在 `last_cycle_valid` 单独清零时调用 |

父 `body()` 的本拍顺序固定如下，避免把上一驱动 item 的 ready 与本拍 C payload 错配：

1. 在同一个 `drv_cb` 边界读取 C.valid 原始值、C opcode 及全部 C payload；保留原始四态值用于既有 X/Z 检查。
2. 按现有 `get_hard_xz_check_en()` 规则检查 C.valid 等 channel valid/ready 是否为 X/Z。C.valid 只有在 `sampled_c_valid_raw === 1'b1` 时才形成有效 snapshot；若为 0，snapshot 为 null；若为 X/Z，报告既有 UVM error、`sampled_c_valid` 仍按现有四态归一规则为 0，snapshot 为 null，不以未知 valid 构造请求。
3. 对已知为 1 的 C.valid，立即且仅一次调用 `capture_dcache_c_xaction(sampled_c_xact)`。该 helper 保留现有 C data/corrupt X/Z 检查，并复制本拍 C 的完整 payload。后续 fire 判定、D5 采样 hook 和公共 C 处理分支都复用此 snapshot，不在同拍重复读取 vif 或重复捕获。
4. 使用上一驱动 item 的 C.ready 与本拍已归一的 `sampled_c_valid` 计算 `c_fire`，然后调用 `on_dcache_cycle_sample()`。hook 可先核验 D5 held snapshot，但不得推进公共 C owner/assembly。
5. 若 `c_fire`，公共路径检查已 arm 状态，以 `sampled_c_xact` 与 `armed_c_req_xact` 比较，再调用 `start_c_assembly()` 或 `consume_c_beat()`；若未 fire，则公共路径沿用原有 valid/arm 分支，只使用同一个 `sampled_c_xact`。

该顺序将本拍输入 payload 捕获放在 fire 判定之前，但 fire 仍只由“上一 item 的 ready + 本拍已知 valid”决定；捕获本身不代表握手。`sampled_c_xact` 的 valid/payload 均来自同一个 `drv_cb` 边界。新增扩展点只增加受控子类行为，不修改默认 sequence 的周期输出和握手决策。

新增状态及边界：

| 状态/参数 | 含义 | 创建、推进和清除时机 |
|---|---|---|
| `d5_batch_started` | 本次 runtime 已注册目标 16 笔 Probe，防止重复注册 | 满足门槛并成功注册整批后置位；只在完整 runtime reset 清零 |
| `d5_probe_c_hold_active` | 已对首个 ProbeAck/Data C 启动 16 拍 ready 暂缓 | 首次符合条件的 C.valid sample 时置位；`adjust_dcache_cycle_xaction()` 每次实际准备一个 ready=0 item 时递减；到期或 stop/flush/drain 时结束 |
| `d5_probe_c_hold_remaining` | 当前固定窗口尚余的 ready=0 item 数 | 初始化为 16；每个将提交的 ready=0 item 恰递减一次，不因 idle 或 C payload 暂停而重装；第16项提交后进入待恢复状态 |
| `d5_probe_c_held_snapshot` / `d5_probe_c_held_token` | 首次被暂缓 C beat 的完整稳定性基准及其唯一 Probe owner token | 首个 owner 匹配成功的 hold sample 捕获；后续每拍核对 C.valid、owner token 和所有有效 payload 字段；恢复后的真实 C.fire 经公共 C owner 唯一核验后清除 |

关键方法职责和逐拍顺序：

1. `count_pending_release_ack_owners()` 在 batch 建立检查时遍历 `dcache_rsp_q` 和至多一个 `current_d_record`，只数尚未观察到 D.fire 的 `DCACHE_PENDING_D_RELEASE_ACK`；这是有界 owner 队列扫描，不在每个 uid 或全主表上扫描。返回数量和最早 `eligible_cycle`，不修改 owner 或容量 reservation。
2. `d5_batch_preconditions_met()` 只在 `d5_batch_started==0` 时调用，要求上述 owner 数恰为 16、最早 owner 至少还有 48 个 service cycle 才到期、16 条 warm line 均为 `ACTIVE`/alias 有效且无同线 Probe，并且无 stop/flush/drain。目标 line 检查固定遍历 16 个地址。前置条件不满足时不注册任何 Probe；部分注册失败视为框架错误并 fatal，不能留下半批状态。
3. `on_dcache_cycle_sample()` 的唯一调用位置设在本拍 C snapshot 按前述顺序创建、五个 channel fire 计算完成之后，并紧邻原有 `if (d_fire)`/`if (e_fire)`/`if (c_fire)`推进块之前。当前 C.valid 为已知 1 时传入同拍 `sampled_c_xact`，为 0 或 X/Z 时传 null；X/Z 已由既有硬检查报告，不从 null snapshot 推断 payload。hook 先作 D5 私有稳定性检查。随后父 body 进入原 C.fire 分支，以已有 snapshot 与 `armed_c_req_xact` 比较，再调用 `start_c_assembly()` 或 `consume_c_beat()`，不再调用 capture helper。因此 held snapshot 比较发生在公共 owner 推进之前，且公共状态仍只推进一次。
4. 父 body 完成本拍公共 C/A/B/D/E 选择、arm 和 `service_hint()` 后，调用 `adjust_dcache_cycle_xaction(sampled_c_xact, sampled_c_valid, sampled_b_ready, cycle_xact)`。若尚未投入 batch，D5 检查前置条件并一次性通过 `submit_probe()` 登记 16 个目标；若存在 `probe_b_hold_valid`，复用 `build_probe_b_xaction()` 合入当前 item，不改 A/C/D/E。只有通过第 3.1.2 节的 C owner 匹配条件、且无既有 assembly 时才可覆盖 ready。撤销公共 C arm 前，必须确认被撤销 arm 对应的 address/source/opcode 与该唯一 token 完全一致；如公共 arm 对应其他 C owner，则不改写并报告专项协议冲突。D5 ready 覆写为 0 时同步撤销该 C arm，避免后续误判 fire。其余 hold sample 已由 `on_dcache_cycle_sample()` 核验；adjust hook 维持 ready=0 并递减一次窗口计数。该扩展点不推进 `c_assembly_owner`、`dcache_rsp_q`、Probe token 或响应 reservation。
5. 计数定义为**已提交到 driver 的 C.ready=0 DCache cycle item 数**，首个 ready 覆写帧计第 1 拍；计至第 16 帧后置为“窗口结束待恢复”，但不在同一帧打开 ready。下一次父 `body()` sample 仍由上一帧 ready=0 算出 `c_fire=0`；公共 C 分支重新 capture/arm 当前有效 C。D5 只在该重新 arm 与 held token 的地址/source/opcode 完全一致时允许恢复 ready=1；若 C.valid 撤销、payload 变化、owner 不同或真实 C.fire 无法在恢复路径匹配 held token，报 UVM fatal 并禁止把本 pilot 计作覆盖。stop/flush/drain 提前到达时走同一恢复步骤，不再覆盖 C.ready，禁止新 B launch；以正常 C.fire 和既有 drain 关闭 owner。若响应调度使 ReleaseAck D.fire 早于两个目标 WB entry 的建立，记录早释放证据；该 pilot 仅判未命中，执行正常 drain 后结束。
6. `d5_probe_c_held_snapshot` 是唯一 D5 payload 基准，不是 accepted snapshot。暂缓期每次 `sampled_c_valid` 及完整有效 C payload 必须与基准一致；C.valid 消失、payload 变化或恢复后真实 fire payload/token 不一致时报告 UVM fatal。ProbeAckData 后续 beat 在首 beat fire 后归公共 C assembly 管理，不重新开启 D5 暂缓窗口。

此扩展点只被 D5 responder 子类覆写；公共 `dcache_mem__access_base_sequence::body()` 增加默认空操作声明和调用，并把原三个 C 分支中的重复 `capture_dcache_c_xaction()` 改为复用 sample 起点创建的 `sampled_c_xact`，其他 sequence 的协议输出、arm 和 fire 决策保持原样。`on_dcache_runtime_reset()` 仅在 body 入口 setup 和 `reset_active` 分支清除公共运行状态后调用；不放进 `clear_runtime_state()`，因为该函数也会在构造阶段及 `last_cycle_valid` 重置路径使用。最终 implementation review 必须逐项确认扩展点相对于 sample、fire、公共 arm、`send_dcache_xaction()` 的真实调用顺序；若父流程调整导致顺序不符，应停止并更新 plan。

### 3.1.3 目标地址和主表

D5 主表共 160 项：前 16 项为对齐 Load，VA 为 `0x80000800 + i*64`，用于建立待 Probe 的独立缓存行；这 16 条暖行也是 B 批次的目标行；后 144 项复用 D6 的 6 round × 24 set Store 工作负载，ROB key 偏移 16，Store 地址、STD override 数据仍使用 D6 对应 round/set 的原公式。采用基线 cfg 的 `MEMBLOCK_MAIN_VADDR_BASE=0x80000000`、`MEMBLOCK_MAIN_VADDR_RANGE=0x40000`、`MEMBLOCK_PADDR_RANGE=0x40000`；16 个暖行均处于同一个 4KiB 页内。DCache 为 128 sets、64B line、8 banks、64-bit SRAM row；`DCacheSetOffset=6`，`DCacheAboveIndexOffset=13`，MainPipe 通过 `addr_to_dcache_set(vaddr)` 取 VA[12:6] 作为 set。因此暖行依次落在 set32–47；D6 压力 Store 的 VA `0x80000000 + round*0x4000 + set*0x40` 的低 13 位对应 set0–23，不会替换暖行。set 结论由同一 4KiB 页内 VA index 得出，不依赖未知的物理页号；但 16 个目标必须仍通过真实主表 Load 和 A/D/E 完成建立，不能仅以 VA 计算代替缓存行生命周期证据。cfg 的 Sv39 root PPN 来自 `MEMBLOCK_PADDR_BASE`，页表 responder 为这些普通地址提供可访问映射；仿真 pilot 还需检查 16 条 Load 均正常完成且 responder 中形成唯一 ACTIVE cache-line。若该运行前置条件不成立，不发 Probe batch。

### 3.1.4 逐拍验收证据

单 seed pilot 必须记录同一时间轴上的：16 笔 ReleaseAck owner 的 C 完成拍、source/line、到期拍及 D.fire 拍；触发时 owner 计数及最早到期余量；16 个 B 的 line/token、B.valid/ready/fire；每笔 B 对应的 ProbeQueue entry 编号与 `s_pipe_req` 持续区间；WBQ `io.wb.ready`、MainPipe S1/S2/S3 有效和 Probe request fire、entry 释放；Probe C 的唯一 token/address/source/opcode、C.ready hold 区间及恢复拍（ProbeAckData 两个 beat）；stop/flush/drain 恢复及最终 owner 收敛。pilot 需要逐时刻核对是否出现 16 个 ReleaseAck WB entry 加 2 个 Probe WB entry、WBQ 18/18、反压到 ProbeQueue B.ready 以及 entries 6/7 的真实分配和释放。未观测到任一目标即为 pilot 未命中，不允许推断为已达成；仅目标 source line 的 PASS VDB 明确命中 `entries_6/7` 才计覆盖。失败 seed 或未命中 seed 不计覆盖。

## 4. 验收及备选

先用一个 seed 和波形验证，然后再决定是否扩展 seed。触发门槛按第 3.1 节执行：必须是 16 笔真实未完成 ReleaseAck owner，并有至少 48 个 service cycle 的最早到期余量；首个已通过 token 归属确认的 ProbeAck/Data C.valid 后执行固定 16 拍 ready 暂缓，持续发送 B。该 16 拍仅为 pilot 参数，不保证占满 WBQ 或将反压传播到 ProbeQueue；需按波形确认。若未命中，停止该 seed 的覆盖尝试并正常恢复/排空，不在同一运行内随机延长或重复触发；只有基于新证据修订窗口/方案并重新 review 后才能调整。

在此前置条件成立的窗口内，按地址和协议 token 逐项核对 16 个唯一的 B 请求。B 发出前确认对应缓存行由先前 A/D/E 正常完成后建立为 ACTIVE，目标行与写回压力 Store 位于不同 set，不被后续 Store 替换；这项确认使用 responder 已有的缓存行生命周期记录，不通过层级写入制造驻留事实。随后被动观察 `ProbeQueue` entries 0–7 的 `B.fire` 分配、各 entry 状态、MainPipe 各级状态、`pipe_req.fire` 和槽释放时刻；槽 6、7 必须各自出现真实分配，并在 MainPipe 接收后释放。必须证明背压已越过 MainPipe 可吸收的流水请求，而不只是观察到 WBQ 满或 B 已握手。

同时检查 B payload 在 backpressure 期间稳定，B/C/D/E 各自按真实握手推进；每个 B owner 收到地址/source 匹配的真实 C ProbeAck/Data 并正确回收，随后既有 flushSb 和 responder drain 正常结束。检查 D6 原专项与默认 real-smoke 均 PASS；目标专项自身必须 PASS、UVM ERROR/FATAL 为零。只有 PASS seed 的 VDB 与固定排除文件合并后，逐实例 Line 明确新增 `ProbeQueue.entries_6/7` 目标行，才计覆盖。

若 WB 峰值或 B 速率不足，先从波形定位 MainPipe 进出、WB 可用槽和 B/C 握手关系。此版不修改公共节流；Probe C.ready 的局部暂缓是本专项已定义的协议策略，只能作用于已识别的 ProbeAck/Data C，不能作用于 Release/ReleaseData，且必须通过 held payload 稳定性检查和恢复后的真实 C.fire 完成回收。若固定 16 拍窗口不足以让目标 B 请求填满 ProbeQueue，先依据 pilot 调整固定窗口并复审 plan；不得改回使用 B stall 单独判定队列满，也不得以覆盖 DUT 信号或绕过公共记账补救。

## 5. Reviewer 补充的因果审查

前三轮独立审查分别指出：ReleaseAck owner 数不等于 WBQ 已满；当前 response owner 上限为 16，18 笔 ReleaseAck 不可达；`B.valid && !B.ready` 也可能来自 `missQueue.io.probe.block`。本轮修订明确采用 `0x40000` 地址范围、C token 归属字段及 ProbeAckData 两拍边界、48 拍最早到期余量和 16 拍 hold pilot 假设、早释放/未命中退出规则及 stop/flush/drain 恢复顺序。固定窗口仍须由 pilot 波形证实，不读取 ProbeQueue/MissQueue DUT 内部状态。独立 reviewer 需确认这些边界与源码/API/逐拍顺序一致；复审通过前不得 coding。pilot 未同时证明 WBQ/背压与 entries 6/7 实际分配时，不计覆盖。

## 6. 执行中补充与修正（IMPLEMENTATION_DELTA）

### 6.1 第一轮证据

- 原种子 261212531 的 16 条暖行均完成 A、两拍 GrantData 和 E 握手，且批次窗口前无同线释放。[暖行握手审计](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d5_pilot.l7CJVK/warm_handshake_audit.txt)
- 诊断版在 responder 第 6697 拍确认 16 个待回收 ReleaseAck，最早到期余量 3304 拍。暖 Load UID 12 已正常结束，但其 UID 翻译记录的派生、PTE 和 issue-hit 有效位均为 0，因此旧门槛未注册 B 批次。[诊断日志](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d5_gate.y8e9ay/results/status/seed_261212531.final.log:4390)
- 波形在 33,705.100 ns 观察到 WBQ 18/18，其中 17 槽等待 ReleaseAck，1 槽等待 C 通道排出。顶层 C 的两槽缓冲容纳在途 ReleaseData。旧 pilot 最后受 20,000 拍看门狗截断。
- 自然背压、独立的 C source 和两拍 ProbeAckData 方案已获复审通过。[独立复审](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d5_postpilot_review.md)

### 6.2 实施变更

- `get_warm_lines()` 的职责是查验预定暖行完成后形成的真实驻留。达到 owner 窗口后，检查 16 笔正常终态，再用本 cfg 的固定恒等映射确定预定 PA。每一行检查经真实 E 握手登记的 ACTIVE 状态、alias 和同线 Probe。地址由 16 个连续且唯一的 64B 偏移生成。
- `enqueue_dcache_response()` 的职责是建立有界自然背压。批次注册前的 ReleaseAck 追加 4096 拍。批次注册后新登记的响应使用父类正常到期时间。已有记录保留各自的原到期时间，公共调度与看门狗继续生效。
- `build_probe_b_xaction()` 的职责是按现有 B hold 驱动批次。保留公共 B source=0 和 alias，统一置 data[0]=1 请求数据。B 可与 C/D 同帧驱动。C.ready 使用公共 arm，旧版 16 拍暂缓由自然 WBQ 背压机制取代。
- `on_dcache_cycle_sample()` 的职责是记录真实 Probe C 握手。首拍查找物理行对应的唯一 WAIT_C 记录，次拍查找公共 assembly token。WB entry source 合法范围为 17–34。公共 C 路径验证 ToN 的 param、两拍字段及最终回收，并继续执行原数据写入和响应处理。
- 验收需核对 WBQ 满、MainPipe 受阻、内侧 B 真实分配、槽 6/7 的分配与释放、16 个 token 的两拍 C 及最终排空。自然拥塞中的 18 槽可以由 Release 占用。按照固定排除文件逐实例核对 22 个 Line 项。早期 ReleaseAck 导致槽 6/7 未分配的 seed 记录为未命中。
