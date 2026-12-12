# DCache 写回队列高槽 Line 补测实现评审（2026-12-12）

## 1. 术语与抽象功能说明

| 术语 | 本专项含义 | 代码落点 | 本轮示例 |
|---|---|---|---|
| set / tag | 一组可竞争的缓存位置及同组物理地址标记 | 顶层 A 的地址、DCache MainPipe | 24 组，每组 6 个 tag；四路缓存必须替换 |
| WB entry | 替换项从分配到响应完成期间占用的写回槽 | `entries_16/17` | 对应 C/D source 33/34 |
| ReleaseData / ReleaseAck | 脏行通过两拍 C 写回；D 返回同 source 的确认 | DCache 对端 | source 34 的 C 在 3380.6 ns 完成，D 在 5955.6 ns 返回 |
| responder service cycle | 对端自身的响应调度时钟计数 | `eligible_cycle` | 延后 512 拍只用于 ReleaseAck |
| real-smoke / 静态 Sv39 | 用真实 MemBlock 顶层 issue、commit 和 CSR 接口跑完整流程；在本场景保持翻译配置不变 | `basicTest` 和专项 vseq | 原 L2TLB responder 和 CSR 保持唯一启动者 |
| Store 检查 / flushSb | 原 RM 与共享内存比较、真实 Store Buffer 排空 | 主表终态检查和公共 flush 请求队列 | UID 终态后只发一次，无专用 CHECK_STORE marker |

关联方案：[实施方案](../../plan/do/memblock_dcache_release_queue_line_plan_20261212.md)；随机试点的评审仍见同目录的 cfg review。

## 2. 实现检查

### 2.1 专项主表和收尾

修改前由普通主表随机产生地址，不能确保每组发生足够的脏行替换，也不能单独验证固定场景的收尾。专项主表复用同一个真实 dispatch 循环。

抽象功能描述：`build_main_table()` 由公共主序列启动，向普通队列提供固定顺序的合法 Store；`all_transactions_terminal_done()` 在父类检查结束前提交一次排空请求。

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq/memblock_dcache_release_queue_line_main_sequence.sv`。以下片段证明地址和用于验证的写入数据各有来源，排空由真实终态触发。

```systemverilog
key = round_idx * SET_COUNT + set_idx;
st.robIdx_value = MEMBLOCK_ROB_VALUE_W'(key);
st.src_0 = 64'h8000_0000 + (64'(round_idx) << 14) + (64'(set_idx) << 6);
st.std_data_override_valid[0] = 1'b1;
st.std_data_override[0] = 64'hbacc_0000_0000_0000 | 64'(key);
apply_op_class_template(st, MEMBLOCK_LSUOP_SD);
set_manual_main_transaction(key, st);

if (!drain_requested && data.transaction_done()) begin
    drain_requested = 1;
    data.push_flushsb_request();
end
```

中文伪代码：先检查 144 项、静态模式和禁用周期排空；按轮和组循环，以顺序键设置 ROB 序号，以组号计算地址并通过 STD 入口填充独立数据。导入表并检查正常控制规则；零初始化一次性排空标志，记录超时起点。运行中全部业务项终态且未发送过时，置位标志后按公共队列发排空；达到 20000 个 service 周期则 fatal，正常时仍由父类推进原退出审核。Store 模板负责合法指令编码，主表导入负责 UID 和原地址/数据映射，排空由原 driver 实际驱动。

### 2.2 专项 DCache 响应及场景登记

修改前 real-smoke 直接在其后台 task 启动通用 DCache 对端，它的全局 D 计时同时影响 Grant 与 ReleaseAck。修改后后台 task 委托单个可继承入口，原默认对端无行为变化；专项对端只延后目标记录。

抽象功能描述：`start_dcache_responder()` 持有原 DCache sequencer 的唯一主动 producer；`enqueue_dcache_response()` 仅改变 C 完整成交后建立的 ReleaseAck 记录最早返回时间。

源码位置：`mem_ut/ver/ut/memblock/seq/virtual_sequence/memblock_dispatch_real_smoke_vseq.sv` 和同目录 `memblock_dcache_release_queue_line_vseq.sv`。以下片段证明实际延迟只写到目标记录。

```systemverilog
if (response_record.kind == DCACHE_PENDING_D_RELEASE_ACK)
    response_record.eligible_cycle += RELEASE_ACK_DELAY;
super.enqueue_dcache_response(response_record);
```

中文伪代码：公共 C 处理先完成预约转换、确定 source/地址并生成原 D 记录；若记录为 ReleaseAck 则在原最早周期上加 512；其它原样；统一调用父类入队，父类校验容量并按原先的条件仲裁返回。尚未到期的确认不会挡住已经到期的 Grant。未改变 C 收包、D 握手、E sink、SBuffer、RM 或 stop 审核。

`start_main_dispatch_sequence()` 将专项主表交给同一 virtual sequencer。新类经 `seq_pkg.sv` 依序编译、在 `seq.f` 登记，并由 `basicTest::vseq_starts_l2tlb()` 和 `vseq_owns_static_mmu_csr()` 各登记一次以保留既有双 owner 隔离规则。普通 vseq 继续创建并启动默认 producer，基础仿真和原 real-smoke 已验证。

## 3. 实现与方案的差异

- 标记于方案的执行中补充：此场景的 topology 禁止独立 `CHECK_STORE` 控制项。保留原逐 Store 语义检查、提交和收尾审核；终态时向原 flush 队列仅入队一次，不扩展拓扑。
- 专项的 20000 个 service 周期限时属于测试退出保护；它不改变 TileLink 时序。现有 16 个待响应记录无需扩容，未改变任何共享默认配置。

## 4. 结论和证据

| 验收 | 结果 |
|---|---|
| 实际 DUT | RTL `015cc225bb`，VCS 编译通过 |
| 专项及回归 | 定向 261212511–513 为 3/3 PASS；原 real-smoke 261212514、默认 basicTest 261212515 都 PASS；均确认 rc=0、零 UVM 错误 |
| 顶层事务 | 261212511 的 144 笔 A 分布为 24 组×6 个物理 tag；48 笔双拍 C ReleaseData 和 48 笔匹配 D ReleaseAck；source 33/34 各完成两次 |
| 队列与收尾 | WB 峰值 18/18、已完成 C 待确认峰值 16；无剩余 C/D；原 flushSb 完成，DCache 对端终态退出 |
| 同口径 Line | entry16 和 entry17 各由 29/48 增到 48/48，关闭 D6 的全部 38 条缺口 |

日志、波形明细和逐行报告路径见关联方案。随机 4000 项试点未计入结论。专项只验证当前标量 Line 缺口，不声称已完成 DCache 数据路径的功能覆盖率闭环。
