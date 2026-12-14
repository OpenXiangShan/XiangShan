# MemBlock V2 DCache ProbeQueue 高槽 Line 实现评审

## 1. 术语与抽象功能说明

| 术语 | 当前含义 | 落点 | 实例 |
|---|---|---|---|
| owner | 一笔在途响应的唯一账目 | 公共响应队列和当前 D 帧 | 第 6697 拍有 16 笔待回收 ReleaseAck |
| batch / token | 一批探测及其中一条的唯一标识 | 公共 Probe 记录 | 16 条不同物理行 |
| ACTIVE | 已完成 E 握手的驻留行 | 公共缓存行表 | 暖行 0x80000800 |
| arm / fire | 等待接受的快照及真实握手 | 公共 C 采样及 ready/valid | 一个 ProbeAckData 需要两次 fire |
| WBQ / MainPipe | 写回队列及其上游流水线 | DCache | WBQ 18/18 时 S3 的 Probe 等待 |
| VDB / URG | 仿真覆盖数据库及其报告工具 | 固定排除的 Line 报告 | 槽 6 和槽 7 各新增 11 项 |

[关联计划](../../plan/do/memblock_dcache_probe_queue_line_plan_20261212.md)

## 2. 源码检查

| 函数或落点 | 抽象功能描述 | 新旧行为与调用关系 |
|---|---|---|
| D6 `add_pressure_store()`、`finish_pressure_main_table()` | 生成一笔压力 Store 并为真实发射准备主表 | 原 D6 内联建表抽成两个入口。D6 的 ROB 偏移为 0，D5 为 16。地址和 STD 图样仍由原轮次及组号生成。导入后沿用主表检查、计时和一次 flushSb。 |
| D5 `build_main_table()` | 提供固定暖行和压力 Store | 参数不符合场景则报错。先生成 16 笔不同 set 的 8B 对齐 Load，再调用 D6 helper 加入 144 笔 Store。 |
| `dcache_mem__access_base_sequence::body()` | 将真实采样转换为应答和握手推进 | 原各分支分别读取 C。现在已知 valid 且退出 reset 时统一采一次。计算五通道 fire 后先调用只读 hook，随后公共路径检查 arm 并装配真实 C。三个 C 选择分支复用同一快照。发送前允许专项补 B。reset 与启动调用私有状态清理 hook。 |
| D5 `enqueue_dcache_response()`、`process_d_fire()` | 建立 ReleaseAck 的调度窗口并记录回收 | 首批探测登记前入队的 ReleaseAck 延后 4096 拍。之后新建记录使用原排程。两处均调用父类完成真实入队和回收。 |
| D5 `count_pending_release_ack_owners()`、`get_warm_lines()`、`try_submit_d5_batch()` | 在有界窗口内选择真实驻留行并登记唯一批次 | 先查响应队列及当前 D 帧，再检查确有 16 个 owner 并留至少 48 拍。暖 Load 正常结束且各行存在于真实 E 建立的 ACTIVE 表后登记整批。部分登记失败报 fatal。 |
| D5 `build_probe_b_xaction()`、`adjust_dcache_cycle_xaction()` | 构造稳定 B 并与公共 C/D 并行 | 父方法负责 B hold 及 alias，子方法置请求数据位。进入 stop 或 flush 时阻止新批次。已有批次继续使用公共 B hold 推进。进入 stop 还未登记批次时报告一次错误。 |
| D5 `on_dcache_cycle_sample()`、`on_dcache_runtime_reset()` | 核验真实 Probe C 身份并初始化专项字段 | 实际 C.fire 后首拍查 WAIT_C 物理行，第二拍读取公共 assembly 的 token 和 beat。检查物理地址与写回 source 范围。父路径校验 param 和跨拍字段并关闭 owner。reset 清除批次标识和单次诊断状态。 |
| D5 `start_dcache_responder()`、`start_main_dispatch_sequence()` | 在真实 dispatch 流程启动专项序列 | 复用原 DCache sequencer 和主 virtual sequencer。由 `seq.f`、`seq_pkg.sv` 编译接入，`basicTest` 两处能力列表保留原 L2TLB 和 CSR 唯一启动关系。 |

抽象功能描述：`dcache_mem__access_base_sequence::body()` 在 driver 的采样边界保存外部 C 拍，向公共协议推进和专项观察提供同一数据。

源码位置为 `mem_ut/ver/ut/memblock/seq/base_seq_help/mem_base_sequence.sv`，以下片段显示采样及观察边界。

```systemverilog
if (!reset_active && sampled_c_valid) begin
    capture_dcache_c_xaction(sampled_c_xact);
end
```

中文伪代码：每轮先清空局部快照。退出复位且 C.valid 为已知 1 时，调用捕获方法采集 C 数据及协议字段，并沿用其四态检查。握手条件仍由上一驱动帧的 ready 与当前 valid 计算。真实 C.fire 时公共分支以该快照核验 arm 并推进首拍或次拍。

抽象功能描述：`memblock_dcache_probe_queue_line_responder::build_probe_b_xaction()` 从已经选择的公共 Probe 记录驱动本专项的 B 请求。

源码位置为 `mem_ut/ver/ut/memblock/seq/virtual_sequence/memblock_dcache_probe_queue_line_vseq.sv`，以下函数显示每一帧的一致请求编码。

```systemverilog
virtual function void build_probe_b_xaction(inout dcache_agent_agent_xaction cycle_xact);
    super.build_probe_b_xaction(cycle_xact);
    if (cycle_xact.auto_inner_dcache_client_out_b_valid)
        cycle_xact.auto_inner_dcache_client_out_b_bits_data[0] = 1'b1;
endfunction
```

中文伪代码：先使用父方法把当前 B hold 的地址、能力、alias 等字段填入本拍。B 有效时把 data 的最低位设为 1，请求返回数据。相同 hold 重发时复用同一记录与同一编码。

## 3. 验收

- 原种子 261212531 完成 160 项主表和正常排空。顶层和 DCache 内侧各 16 次 B.fire，16 个 Probe token 各收到两次真实 C.fire，48 笔 ReleaseAck 全部回收，UVM ERROR/FATAL 均为 0。[最终日志](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d5_natural.t6AICN/results/status/seed_261212531.final.log)
- WBQ 18/18 时观察到有效的 S3 Probe 等待。槽 6 在 33,745.100 ns 分配，50,560.100 ns 经 MainPipe 握手交付。槽 7 对应 33,750.100 ns 和 50,580.100 ns。两个分配均早于 50,225.100 ns 的首次顶层 ReleaseAck。[波形摘录](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d5_natural.t6AICN/high_slot_acceptance.txt)
- D6、真实 dispatch smoke、基础对照均 PASS，远端责任全部收敛。[对照结果](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d5_controls_final.oPR6ak/results/results.tsv)
- 固定分母下增加 22 项，槽 6/7 各 11 项。仿真结果、逐实例 Line 和波形分别核验。URG 报告了 testbench 根实例的覆盖对象数量差异，目标 DUT 实例的合并及新增已按差集逐项确认。[逐项证据](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d5_natural.t6AICN/d5_exact_hits.tsv)

## 4. 实现与 Plan 不一致项

执行中修订原暖行翻译门槛、人工 C.ready 窗口、C source 对应及 ReleaseAck 延迟范围。UID 12 的翻译有效位在批次窗口为 0，改用固定恒等映射和真实 ACTIVE 事实。写回槽源号区间是 17–34。自然拥塞已逐拍证明高槽分配，所以移除 16 拍人为暂缓。仅对批次前登记的 ReleaseAck 加长到期时间，已有记录保有其排程。详细条件和复审链接见计划第 6 节。

## 5. Plan 未说明但 Coding 落实的细节

公共采样钩子在 fire 推进前观察旧 token。D5 的 C 日志首拍使用唯一 WAIT_C 记录和 beat=0，第二拍从公共 assembly 读取 beat 和 token。两个日志随各自握手产生，公共处理负责校验及回收。首次独立评审因空上下文任务投递失败改用了完整上下文，实际通过的评审及 pilot 后复审结果均有留痕。
