# MemBlock V2 S02：LoadUnit 的 GrantData 旁路激励方案

## 1. 术语

| 名称 | 含义 |
|---|---|
| Acquire / GrantData | DCache 通过 TileLink A 请求整行，对端通过 D 返回两个数据拍 |
| Hint | 对端通知 MemBlock 某个已请求的缓存行即将收到 GrantData |
| MSHR | 保存未填充缓存行的 miss 项；对端的 source 对应该项编号 |
| Replay / C_DM | 缓存 miss 的 Load 在 Replay 队列等待数据，C_DM 是这一等待原因 |
| isKeyword | 表明哪半行优先返回；D 的第一拍不一定是低半行 |

## 2. 首轮用例及改动原因

`cov_dcache_mshr_hint_mlp` 的已通过试跑没有覆盖 LoadUnit 1/2 的 36 项。现有对端选中一个 GrantData 时，在同一服务拍既发送 Hint 又开始送 D。整核 CoupledL2 的 Hint 先于数据；且 MemBlock 对 Hint 有寄存、Replay 有选择和发送流水级。在 LoadUnit 的 s1，要同时满足实际 replay、同 MSHR、D 有效、物理地址 bit5 匹配拍的半行位置，才会进入 `all_match`。只增加 Hint 频率不能保证这个条件。

保留现有 cfg 作为间隔 0 的对照。新专项 vseq 以已有 `start_dcache_responder()` 替换 DCache responder，默认配置和其他 testcase 无变化。第一轮沿用可缓存、禁止 fault/Probe/动态 CSR 的现有 cfg，用纯 LD、固定发射三个 lane、至少几个独立冷行。优先用固定间隔和 cfg 验证；需要调整落到对应 replay lane 时，再使用自然对齐的相邻半行 LD 定向编排。禁止通过首发 LDA 编号推断 replay lane，必须按真实 replay 握手辨认。

## 3. 计划修改

`service_dcache_response_scheduler()` 的抽象职责是从有资格发送的真实响应中选定唯一当前记录并保存发送顺序。专项覆写调用父类，识别本周期新装载的、确实产生了 Hint 的 GrantData；使用当前 service cycle 记录首拍可推出时间。复用既有 source、isKeyword、record、Hint 队列和响应账目，不另造记录。

`build_current_d_xaction()` 的抽象职责是将已选定记录编码到一次真实 D 驱动。专项覆写只在首次推出的计时窗口内不发 D；到期后完整调用父类。等待期间记录始终占用原预留的当前响应位，禁止重选；一旦 D.valid 首次为高，不再插入等待，按原握手推进 beat。非 GrantData、未发送 Hint 的记录保留父类时序。

`start_dcache_responder()` 的抽象职责是在原 DCache sequencer 启动专项派生 sequence。运行时按测试专用间隔选择 gap=0/2/3/4，读参只在初始化一次；后续若有证据表明实际顶层到 s1 需要更多拍，再按实际同源路径延长，不用内部触发作为驱动条件。

```text
scheduler:
  remember has_current_response, hint_queue_size
  call parent
  if newly_selected GrantData and Hint was enqueued:
    first_drive_cycle = service_cycle + configured_gap

build D:
  if selected first beat not yet published and service_cycle < first_drive_cycle:
    return with parent defaults
  call parent
```

落地仅涉及专项 vseq、现有文件清单/入口和用例登记。沿用已存在的 cfg，不为默认 responder 增加状态或全局参数。

## 4. 验证

1. 先捕捉小规模间隔对照波形。对每个真实 A source 核对 Hint 及两拍 D 的握手时间和顺序，并核对 D 经过 DUT 内部队列后的 s1 实际对齐。
2. 用实际 Replay 队列选择、lane1/2 的 s1 valid、MSHR ID、物理 bit5 和 D.half 验证目标分支；对同实例 `LoadUnit.sv:3394–3411` 做差集。读信号仅作证据。
3. 真实 Load 的数据/WB/退休继续由原 RM 检查。仿真 PASS、旁路发生和 36 项 Line 分别验收。若只中一条 lane，以波形中的实际分配槽和相位布置下一轮。
4. 首拍错相则调整 gap；若 miss 没进入 C_DM 等待，增加真实 A→Hint 延时预算；若进入队列但不落目标 lane，改定向分组而非加大随机用例规模。

## 5. 协同支持

本 plan 不实现 RM/checker/scoreboard 和功能覆盖组；复用已有用户侧数据比较及 VCS Line。报告沿用当前 DUT 与固定排除口径，仅合并身份认证的 PASS。
