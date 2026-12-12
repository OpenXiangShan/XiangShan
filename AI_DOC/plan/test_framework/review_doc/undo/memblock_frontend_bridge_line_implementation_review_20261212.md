# MemBlock V2 前端桥 I11 实现复核（2026-12-12）

## 1. 术语与抽象功能说明

| 术语 | 本文含义 | 对应代码对象 | 示例 |
|---|---|---|---|
| A/D | 请求与其返回通道 | `frontend_bridge_agent_interface` 的四个边界 | Get 经 in_A/out_A 传送，数据经 out_D/in_D 传回 |
| source | 已接纳请求身份 | `frontend_bridge_a_t.source` 和 `frontend_bridge_d_t.source` | InstrUncache 固定为 0，响应完成后才可再次使用 |
| beat | 实际一次有效且被接收的数据拍 | `d_beats` / `observed_d_count` | ICache 64B 读的响应是两个 256b 数据拍 |
| 反压 | 接收端暂不允许握手 | `stall_a`、`stall_d` 选定的等待窗口 | ICacheCtrl D 出现后暂扣 ready 两拍，期间报文应保持 |
| Line | 逐实例 RTL 源码行覆盖率 | URG 中的 12 个 I11 FIFO 实例 | 同模块的两个 FIFO 各自计数 |

关联方案：`AI_DOC/plan/test_framework/plan/do/memblock_frontend_bridge_line_plan_20261212.md`。DUT：`015cc225bb165353b4deab0673ba0fbfe4643587`。本复核不是对取指缓存或 ECC 设备自身功能的验收。

## 2. 接线、默认行为及调用关系

修改前 `tb/dut_inst.sv` 将三组桥输入始终置零。修改后 `frontend_bridge_agent_connect.sv` 用现有 MemBlock 顶层端口和一个 interface 建立 88 个连接，删除对应 41 个 initial tie-off，保留各组物理位宽。脚本核对生成 RTL 的所有名称、方向、位宽及输入驱动唯一性；只有 ICacheCtrl 使用真实内侧 D ready，另两组在 RTL 中恒可接收。没有内部强制驱动，也没有让验证平台去转换 DUT 的数据。

抽象功能描述：`basicTest::build_phase()` 将已有 `VSEQ_MAIN` 选择变成这一个可选 agent 的建造条件；普通场景不创建 agent。随后 `memblock_env::build_phase()/connect_phase()` 创建 agent 并赋给虚拟 sequencer。未选场景由 interface 变量初始化保持全零，这与原先的输入值一致。agent 的 monitor 不写共享内存 RM，也不启用额外的共享后台处理。

## 3. 三段数据流与检查

抽象功能描述：`memblock_frontend_bridge_line_vseq::run_bridge()` 构造某个已知桥的三笔预期 Get；完成后只消费实际从接口采到的报文。它不绕过 driver 直接生成 DUT 输入。

- ICache 用 3 个真实 source 和 3 个按 64B 对齐的地址，每笔取两拍不同的 256b 数据。ICacheCtrl 读指定 MMIO 寄存器地址并用 64b 数据，InstrUncache 用 3 个按 8B 对齐的地址逐笔使用 source 0。用不同地址、source 和每拍数据避免交换仍误通过。ICache/InstrUncache 只有生成 RTL 可见的字段参与 D 比较。
- 源码支撑：`memblock_frontend_bridge_line_vseq.sv` 的 `start_item(item, -1, p_sequencer.frontend_bridge_sqr)`、`expected_d !== item.observed_d[beat]`。前者将事务送给实际 agent；后者拒绝错拍、错数据和 X/Z。

抽象功能描述：`frontend_bridge_agent_driver::transfer()` 单次处理一个两端的完整握手，计算出确切发送／接收拍数，使用同一 item 归还实际 A/D。它不创建寄存器或取指行为模型。

- 驱动只在下降沿更改报文，上升沿通过 `sample_cb` 的 `input #1step` 同时读取 reset、ready、valid 和数据。先核对外侧真实 A payload，再用实际 A 的 source 与 size 产生合法 D。两侧的 D 采样在同一循环中，避免反压窗口出队时漏采。
- 源码支撑：`if (!saw_in_a || vif.sample_cb.out_a[p] !== item.expected_a)` 阻断未被接纳或身份不一致的请求；`if (have_held_d && (...))` 验证反压期间的 D；每段设 64 拍超时、结束后检查 4 拍无额外有效 A/D。reset 在传输中被取样为非 1 时报告失败。

抽象功能描述：`frontend_bridge_agent_monitor::run_phase()/check_phase()` 被动记录四端握手事实。前者按桥累计 A/D，后者检查两端数量相等；逐笔字段由 driver/vseq 检查。本 agent 不消费其他访存事务。

## 4. 与计划不一致的实现

未改计划的端口、使能、激励范围和检查目标。

## 5. 计划未说明但实现补充的细节

- 使用 UVM 同一 request 对象回填实际 A/D，由 `item_done()` 与 `finish_item()` 交接；没有额外 response 队列。驱动所有权仍由单一 agent 保持。
- monitor 直接保留独立计数并记录握手，未新增可选的事件 analysis port，因为没有其他消费者。这样普通测试不运行任何新监控进程。
- 一次只保留一笔事务，最多两个响应拍；持续队列压力不在品类验收范围内。每组一笔外 A 反压，ICacheCtrl 另验 D 反压。

## 6. 验证

静态检查：`git diff --check`、Verible 语法检查、88 个接口逐名／位宽／方向比对通过。原远端流程编译 PASS。

| 入口 | 种子及业务量 | 结果 |
|---|---|---|
| `basicTest / memblock_frontend_bridge_line_vseq / default` | 261212511/512，各 9 笔和 12 拍 D | 2/2 PASS，核对 3 项子场景汇总和相应 A/D 握手 |
| `basicTest / memblock_dispatch_real_smoke_vseq / tc_dispatch_real_smoke` | 261212513，24 笔 | PASS；前端桥 agent 未启用 |

脚本退出码 0，最终日志 UVM_ERROR/FATAL 均为 0，无未收敛进程。用完整 test identity 只合并两个专项 PASS，12 个目标 FIFO 的未覆盖行全部命中：ICache 50/50、ICacheCtrl 44/44、InstrUncache 44/44，合计 **138/138**。现行标量排除清单未变。

- [控制器与最终日志](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/i11_bridge.aEoP7e/results)
- [逐行结果](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/i11_bridge.aEoP7e/i11_target_status.tsv)
- [专项 URG](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/i11_bridge.aEoP7e/i11_report/hierarchy.html)
