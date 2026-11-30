# 已写回访存翻译参考保护方案

> 后续方案关系（2026-11-24）：本文保留为历史评审记录，后续 coding 改按[公共上下文与控制解耦正式方案](../../../rm_plan/undo/memblock_rm_shared_context_decoupled_formal_plan_20261124.md)。新方案已经独立评审通过，取消 RM 的每 UID 页表冻结依赖，不与本文 WB 水位保护叠加实现。本文历史 PASS 不代表新方案实现或仿真通过。

状态：独立方案第二轮 review PASS，无必须修改项；已 review 待 coding，尚未修改源码。日期：2026-11-24。版本：V2，`mem_ut_uvm_v2`。
关联缺陷：[W48 测试框架缺陷](../../../../buglist/rm/v2/rm_buglist_2026-W48_20261123.md)。

独立评审：/root/recent_bug_exclusions 的 E1 主线评审通过；/root/basic_regression_runner 正式 plan 第二轮
评审通过；主 agent 已完成最终复核。报告分别位于
`/nfs/home/lixiangrui/.tmp/basic_campaign_20261124/raw_wb_guard_review.md` 与
`/nfs/home/lixiangrui/.tmp/basic_campaign_20261124/formal_plan_review.md`。
回归状态 `PAUSED_AUTH`；方案通过不等于已经修复或完成仿真。

## 1. 专有名词与抽象功能说明

| 名词 | 本方案含义与代码落点 | 示例 |
|---|---|---|
| UID | 主表逻辑指令编号，`uid_tlb_record_by_uid` 的键 | UID120 |
| issue | DUT 实际接纳某次发射，建立本次 CSR 和翻译候选 | 最后一次 issue 保存 token244 |
| WB | 地址侧真实写回，不等于 ROB 提交 | Load 用 LDA；Store 用 STA，STD 不代表地址完成 |
| raw | monitor 已采到、尚未被语义处理器消费的事实 | `raw_int_wb_q` |
| semantic | adapter/handler 经过身份校验和冲刷仲裁后的状态更新 | `load_writeback/sta_writeback` |
| sample | CSR monitor 唯一编号的 DUT 采样边沿 | 后续请求 sample3986 |
| watermark | 某生产者已连续发布完哪个采样边沿，包括空拍 | 新增 WB 生产水位 |
| epoch | reset、动态执行、issue 和 replay 的代次，防止旧事件污染新执行 | 被冲刷重发后保护自动失效 |
| WAITING | 尚无本次新 L2 响应完成的 UID 候选，可能持有 issue-hit | 本例已写回却仍为 WAITING |
| issue-hit | issue 时复制的既有完成响应参考，并非 DUT hit 信号 | `issue_hit_payload` 与原 token/sample |
| snapshot | commit/fault 之前冻结的 RM 输入副本 | `rm_access_snapshot_by_uid` |
| fence | SFENCE/HFENCE/HINVAL 等翻译失效操作 | live 映射失效与旧执行参考寿命不同 |
| GPF/getGpa | Guest-page fault 及该异常的 GPA 补充请求 | 原专用刷新分支继续拥有补充行为 |
| drain | responder 已完成运输且待处理语义事实收敛 | 结束时不留下 WAITING 或 raw 项 |
| PMA/PMP | 物理内存属性和物理访问权限参考模型 | 沿用真实 issue/request 原捕获时点 |

本方案只修公共翻译参考的寿命，不计算 RM 期望，不改变 DUT 请求、响应、延迟和异常概率。
真实 miss 对未完成执行的 issue-hit 失效合同保持。已写回的执行保留自己的参考至原 commit/fault 冻结边界。

## 2. 目标流程

```mermaid
flowchart TD
    A[上升沿各 monitor 采样] --> B[WB monitor 发布全部 raw 与本拍完成水位]
    B --> C[L2 transport 确认同边沿生产者齐备]
    C --> D{UID 地址侧已完成?}
    D -->|semantic 已完成 或 同拍 raw WB 已观测| E[保护该执行的首页参考]
    D -->|尚未完成| F[保持原请求失效和响应回填]
    E --> G[下降沿原 batch 消费与 redirect 仲裁]
    F --> G
    G --> H[原 commit 或 fault 边界冻结参考]
    H --> I[原 redirect/reset/release 回收]
```

同拍 raw 只用于阻止不可逆的参考破坏，不使指令成为成功、异常或可提交；这些决定仍由原唯一语义消费者完成。
不把 WAITING 强制改 COMPLETED，不伪造新的 response 来源，不提前冻结整个 RM snapshot。

## 3. 状态与参数

不新增 runtime 参数、cfg、权重、DUT/interface 端口或第二个请求队列。

在 `memblock_sync_pkg` 的 `dispatch_raw_int_wb_t` 增加真实 `sample_seq` 和 `reset_epoch`，由现有 WB
monitor 采样时填写；在同 package 增加 WB producer 的 reset epoch 与连续 published sample 水位。
这些是运行期状态，不进入参数系统。物理 reset 清水位，下一有效采样边沿重新建立 baseline。

新水位只在已启动公共语义捕获的真实 scalar flow 中要求；未打开 capture 的 legacy、软件初始化或无 UID
拓扑不得因无 WB producer 进入永久 NOT_READY。打开 capture 并存在真实标量发射时，WB monitor 必须可用；
缺少必要生产者应在开放流量前报告拓扑错误，不用伪造水位补齐。

沿用 `load_writeback/sta_writeback` 表达语义完成。它们在重发/reset 时已经清除，无需再复制一份完成表。
沿用原 issue-hit 和普通 response payload，源类型仍分别为 1、2。保护期间不相互搬运，因此不改变来源语义。

## 4. monitor 与采样门禁

### 4.1 WB monitor 的 mon_data

抽象功能描述：现有 WB monitor 继续发布端口采样事实，并在该拍事实全部发布后证明本拍已完整采样。
它不查询 UID，不更新公共指令状态，不消费任何 raw 队列。

输入为原 LDA0/1/2、STA0/1、STD0/1 clocking block 样本及 CSR 唯一采样锚点。输出为原 raw 队列及水位。

源码级伪代码：

```text
每个有效 post-reset mon_cb:
    使用 wait_for_l2tlb_sample_anchor(本沿时间) 取得全局 sample
    按原 LDA/STA/STD 顺序构造 raw
    每个有效 raw 填 sample_seq 与 reset_epoch，按原 gate push
    所有端口处理完成后发布本 sample 的 WB producer 水位
物理 reset:
    清当前 producer baseline，不产生旧代有效 raw
```

中文文字伪代码：monitor 先等待同一个边沿的 CSR 编号就绪，使用既有有界 delta 等待机制，不跨时钟等待。
然后保持原顺序检查并发布七个端口的事实，在每条事实里保留同代采样编号。全部端口处理完成后，即使本拍
没有有效写回也推进水位。水位证明生产完整，不表示任一 UID 已经语义完成；reset 则使旧水位不可用于新代。

### 4.2 L2TLB driver 的 sample 生产对齐

抽象功能描述：现有 transport sample 生成器在同边沿确认必要生产者已经发布完整事实，再交给 responder
处理该边沿；它不改变 valid/ready、不新增响应等待周期。

输入为原 CSR/lifecycle 水位及新增 WB 水位，输出为原 immutable transport sample 的 ready 结论。

```text
沿用既有 bounded delta probe:
    等待本沿 CSR anchor 与原 producer 条件
    若本拓扑需要 WB 事实，再要求同 reset、本 sample WB published
    条件齐备才退出 probe
active 已握手 sample 在界限内未齐备:
    报明确 producer 同步错误；不得当成普通空拍跳过
```

中文文字伪代码：driver 在原同沿有界探测中一起检查 WB 水位；水位稍晚发布时只等待本边沿调度区域完成。
不能在 probe 已结束后简单加一个 NOT_READY 条件，否则会把已经发生的合法握手误报为未就绪。对尚未开放
的启动拓扑保留原等待行为；对 active 已握手样本缺少事实则直接报同步错误，不丢请求，也不改变下一拍调度。

## 5. 公共参考保护

### 5.1 address_reference_must_be_preserved（计划新增）

抽象功能描述：公共翻译参考的写入口在修改一个 UID 前，调用本 helper 判断该执行是否已有必须保留的
地址侧完成事实。它只读状态和本拍 raw，不做写回语义处理。

输入为 UID、当前首页 record、当前 sample/reset epoch；输出一个保护布尔值。

```text
要求 record 为 uid_tlb_record_by_uid[uid] 当前 handle、record_valid、record.uid == uid
按 main fuType/fuOpType 选择 scalar Load/STA；STD、AMO/CMO 返回不保护
从 status 读取当前 ROB、dynamic_epoch、target issue_epoch、replay_seq 与 target instance_flush_epoch
若 get_rm_access_snapshot 返回对象且其 uid/ROB/dynamic_epoch/target issue_epoch/replay_seq/reset_epoch 全部匹配:
    返回无需保护可变 record（已深复制；page_valid 缺失仍由原 RM 报错）
若真实 scalar 已 issue 且 rob_commit，但没有上述同身份 snapshot:
    报 freeze-before-commit 框架合同错误；不按已冻结放行
人工 soft 未真实 issue 沿用原路径
若当前地址 target 的 semantic real-WB 已置位:
    返回保护
否则先要求 status active，且非 terminal_done/flushed/issue_killed/redirect_pending，target 已 dispatched
在同当前物理 sample、同 reset 的 raw_int_wb_q 内按有界索引读取:
    按 source_kind 选择 Load/STA，核对 main fuType/fuOpType 与 lane 范围、完整 ROB
    record.uid_wait_start_sample_seq 非零且不晚于 raw.sample_seq
    instance_flush_epoch <= raw.sample_flush_epoch <= 当前 dispatch_flush_epoch
    raw 的身份/metadata 合法性与 adapter 既有判定一致；非法 metadata 不提供保护
    有相符完成事实则返回保护
返回不保护
```

中文文字伪代码：helper 首先确认查询对象属于当前执行，避免旧 record 错配到新 issue。已经提交并冻结的
实例不再依赖可变 record，因此允许原清理操作进行。快照页缺失仍保留原报错，不能靠后续 live 参考修补。未冻结实例若语义写回已经成立，立即保护；否则只看
本边沿尚未消费的 raw 队列，按地址端口、ROB、发射及 flush 身份匹配。只读查询不 pop、不附加 UID、不
生成成功或异常，不以 observed data/exception 数值挑选期望页面。record 本身没有 ROB/issue_epoch 字段，
不得凭空新增第二套身份表：真实发射由 `mark_issue_snapshot()` / 原 issue commit 路径调用
`register_uid_tlb_record_on_issue()`，其 context planner/commit 负责当前候选建立或合法复用；原 redirect/reissue
负责取消旧代。本 helper 复用这一不变量，并核对当前 handle 与 status，不声称 handle 每次 issue 都重新分配。
快照匹配在 common 内直接使用已有字段，不能反向依赖 RM readonly API；`rob_commit` 不能单独替代深复制。字段合法性沿用 adapter 的真实完成合同，
当前 V2 的 scalar LDA replayInst/flushPipe 非零仍由原 invariant 报错；普通 STA 的 flushPipe 也非法，
合法 CBO 专用路径已排除。保护不得把这些值解释成正常地址完成，不能吞掉原错误；trigger 沿用原配置与规则。
older redirect 后续覆盖该 raw 时，原语义 owner
仍清除被冲刷实例；短时保护不赋予它提交资格。

性能边界：每拍 raw 端口最多七条；真实 flow 原单 sample batch 不积压。查询只遍历这个有界队列和原
同 VPN 候选桶，不扫描全部主表。过期/跨 sample 队列按原采样合同报错，不静默扩大扫描上限。

### 5.2 请求标记入口

抽象功能描述：`mark_waiting_uid_records_on_request_fire()` 继续把真实请求来源关联到同 key 的等待候选，
但已完成且未冻结的执行不再属于该请求可修改的对象。

```text
执行原 sample、C-2 CSR、key、索引合法性核对
遍历原有界同 shape 候选:
    key 相符后，若 address_reference_must_be_preserved 返回真则跳过
    其余继续原 PMA plan 和 request 标记事务
原 request token、物理请求计数与 ready 不变
```

中文文字伪代码：真实请求仍得到独立 token。公共标记函数完成原上下文核验后，先判断每个候选是否已结束
地址执行；保护对象跳过其参考清除，其他未完成对象继续原 PMA 计划和请求失效动作。issue 已保存 PMA
上下文，跳过旧完成候选不重捕获或回滚物理事实。严格 PBMT 专用原子路径维持唯一归属，必须复查同一保护
边界：`resolve_and_plan_pbmt_rf_request_fire()` 在候选进入 PMA 计划及 token/audit 提交之前应用同一只读
判定，完成后 `commit_pbmt_rf_request_fire_prechecked()` 仍一次性提交，不能在提交中途新增失败或跳过分支。

### 5.3 普通响应入口

抽象功能描述：`complete_waiting_uid_records_by_response()` 继续把已实际返回的 response 回填给需要翻译
的等待实例；不覆盖已完成执行持有的命中参考。

```text
保持原 GPF getGpa 专用 COMPLETED 刷新分支及其原条件
对原 WAITING 普通候选:
    原 raw hit 条件不满足则跳过
    若保护 helper 返回真则跳过普通回填
    否则按原 copy_entry_fields/derive/mark_completed/索引删除回填
```

中文文字伪代码：实际响应仍在原边沿登记全局完成缓存、token、PPN history 和独立后页来源。普通首页候选
只有在尚需结果时才接收新 payload；已完成的执行保留原 issue-hit，随后按 source1 冻结。GPF 原专用补充
路径保持原职责，本缺陷没有证据要求改变其字段合同，不把普通保护当作禁止 getGpa 的开关。

### 5.4 fence 与 release 清理

抽象功能描述：同代翻译失效可以取消等待翻译的候选，却不能破坏已经完成且尚未冻结的执行参考。
物理 reset 和真正冲刷仍终止旧执行。

```text
cancel_waiting_uid_tlb_records_through_sample / release unbound cancel:
    保持原候选范围与 sample 条件
    对未冻结且保护 helper 为真的实例跳过清除
    对其余实例执行原 cancel 和索引删除
物理 reset / reset_all_tables:
    旧代失效，按原方式全部清理
redirect range:
    由既有唯一语义 owner 决定 killed 范围，照常清理并重发
```

中文文字伪代码：同代 fence/release 使用与请求、响应相同的只读保护判断。fence 的 anchor_sample 只定义原取消范围，
保护 helper 的 sample 必须另取当前物理采样编号；不能拿过去的 fence 截止编号过滤本拍 raw WB。它们只保留已经结束执行但尚待
提交冻结的参考，不保留新的 live 命中映射，也不保护真正未完成的 miss。物理 reset 不属于同代保留范围，
旧 raw、水位和参考一起失效。redirect 已经按真实 ROB 范围裁决旧执行，不能因保护取消该冲刷。

### 5.5 结束与冻结

抽象功能描述：原 commit/fault 时机继续冻结参考并回收资源；结束检查等待已采到的写回事实完成语义处理，
不能把短时保护误当成永久未完成翻译。

```text
commit/fault:
    保持原 freeze_access_reference_for_rm 调用位置和深复制
    未完成页仍报原缺参考，不回查 current/未来 response
release final audit（每个 release generation 至多桥接一次）:
    按原 global stop 合同：transaction_done、runtime_drain_complete 及 quiet 窗口之后才关闭 admission
    若当前 sample 尚有待唯一语义 owner 消费、会保护 WAITING 的 raw:
        首次：发布普通 inactive item，req_ready=0/resp_valid=0，保持 owner，不发布 final/drain_done
        下一 sample：必须完成原语义排空；同原因仍阻塞则报告 release drain 合同错误
    无 pending raw 后:
        同身份 snapshot 已发布，或原代已被 redirect/reset 取消：执行原 cancel/audit
        semantic 已 WB 但未 freeze：报告提前 release 的生命周期错误，不硬清、不无限等 commit
        其余真实 unresolved WAITING：保留原 fatal
    仅最终 audit 通过后 mark_l2tlb_response_drain_done 并发布 RELEASE_FINAL_INACTIVE
global stop/reset:
    保持 raw 队列排空条件，核验 producer 水位代次；无新增 pending 表
```

中文文字伪代码：提交阶段仍从同一执行已有 payload 或 issue-hit 复制，不改变 RM 检查入口。释放阶段若只是
本拍 raw 尚待原下降沿消费者处理，就桥接一次普通 inactive 运输，让唯一消费者完成原动作。
正常真实 flow 的 release 发生在全部业务终态和 runtime 排空之后，依据为
`common_data_transaction::request_global_stop_if_done()` 与 responder 中 `stopping` 后的 admission close。
所以不能假设任意 WB 下一拍都会 commit；若桥接后仍有 semantic 已完成但未冻结实例，说明该拓扑提前
release，应报生命周期错误。一次桥接标志为 responder 本 release generation 的局部状态，开启新 release
或物理 reset 时清除，不新增公共 pending 表。不能用扩超时或无限等待隐藏没有来源的 WAITING。已冻结
snapshot 允许原清理，snapshot 本身不受 fence/release 修改。

## 6. 文件范围与文档同步

实现预计涉及以下公共测试框架文件，不修改 RTL/Scala、RM 算法、主表生成或原 cfg：

- `common/memblock_common/src/memblock_sync_pkg.sv`：raw sample/reset、水位及只读 peek API。
- `agent/io_mem_to_ooo_int_wb_agent_agent/src/io_mem_to_ooo_int_wb_agent_agent_monitor.sv`：发布 raw 完成水位。
- `agent/L2tlb_agent_agent/src/L2tlb_agent_agent_driver.sv`：同沿 bounded probe 合并水位。
- `seq/base_seq_help/common_data_transaction.sv`：保护 helper 及 request/response/fence/release 调用点。
- `seq/base_seq/memblock_l2tlb_base_sequence.sv`：必要的 release 短时语义排空等待。
- 原 provenance/framework soft sequence：新增同 sample 和生命周期检查，保持原 miss 失效断言。

以上路径前缀均为 `mem_ut/ver/ut/memblock/`。获准 coding 后按 L2TLB 规则检查并同步原已完成方案和相关
框架 flow；测试子场景加入独立 soft CSV。当前仅创建方案，不提前修改上述源码。

## 7. 验收与恢复

1. 有界软件检查：已 WB 后的同 key request 和普通 response 不破坏参考；真正未 WB miss 继续清候选。
2. 同拍两种 producer 调度顺序、空 WB 拍、门禁未启用拓扑、reset 新代、older redirect 覆盖与同 UID 重发。
3. Store STD 先到不得保护地址；STA 正常及异常地址完成可以保护；late fault 不能错配新 issue。
4. 同拍 fence 到期、release 最后响应、GPF getGpa、后页翻译、strict PBMT 原路径保持。
5. 重新远端编译，以 basicTest/原 VSEQ/cfg、seed1682102589、10000 主表项和原 timeout 完成无波形原参数复测。
6. 原 seed PASS 后再恢复 9 个原 ABORTED seed 与 90 个未启动名额；保留结果目录，持续原首错联停。

不能以关闭 RM、降低异常概率、复用未来响应或仅 debug PASS 代替验收。完整 campaign 仍为 208 个组合各
100 seed，固定场景维持原规模，未完成不得标 COMPLETE。

## 8. RM 协同支持

本方案不实现 RM/checker/scoreboard。继续提供原来源 1/2 的冻结 CSR、页面、token、sample 和 generation；
保持缺参考报错。新增 raw 水位仅解决生产者事实完整性，不改变 expected 计算。

## 9. 与初步 plan 差异说明

本章只服务方案评审，coding 以第3至7节为准。本方案不新增或改变 plus/cfg 参数、默认值和权重。

修改目的：避免已完成地址执行、尚未提交冻结的参考被较年轻请求、响应或同代失效清除，同时覆盖上升沿
raw 先到、下降沿 semantic 后处理的窗口。保持真实 miss 的原 issue-hit 失效合同。

修改前文字伪代码：请求入口查找同 VPN、翻译阶段与 CSR key 的 WAITING 候选；候选通过原合法性检查后
进入 PMA plan，再由 `mark_request_fire()` 标记来源并清除 issue-hit。响应入口给匹配 WAITING 候选复制
payload 并标记完成。同代 fence 和 release 直接取消满足原范围条件的候选。仅给请求增加 semantic WB
过滤的初步方向无法覆盖同拍 raw，也没有保护其他参考写入口。

修改后文字伪代码：WB monitor 先发布本拍所有 raw，再推进完整水位；L2 driver 在原同沿有界探测中确认
该水位。请求在构建 PMA plan 前、普通响应在复制 payload 前、同代清理在取消前，都调用第5.1节的只读
保护 helper。helper 为真时仅跳过该 UID 的可变参考修改，物理 token/cache 和其他 UID 正常处理；返回假
则执行原流程。提交阶段继续深复制 source1/source2 的已有参考，原 redirect/reset 保持最终回收权。

新增函数 `address_reference_must_be_preserved()` 的抽象功能描述：在公共参考写入口判断某次执行的地址
参考是否仍应保留，不消费写回，也不授予提交资格。添加原因为 semantic 状态不能单独覆盖同拍观察窗口。
其详细文字伪代码为：先核对当前 record 的执行身份；已存在同身份完整冻结副本时允许清理；否则查询
当前地址 target 的语义写回，若成立则保护；仍未成立时只读本 sample/reset 的有界 raw 队列，按端口、
完整 ROB、已发射状态和 flush 代次范围寻找合法地址完成；找到返回保护，未找到返回不保护。快照身份
查询只读，raw peek 也只读，不调用带 tombstone/CBO 副作用的 adapter 转换；详细输入、边界见第5.1节。

修改函数的抽象职责和前后差异：`mon_data()` 原来只发布 raw，修改后在原发布末尾证明整拍完整；
`sample_previous_vif()` 原来等待 CSR 采样锚点，修改后在同一有界探测中确认必要 WB producer；
request/response/cancel 入口原来只按候选键和状态修改参考，修改后先应用只读保护，再保留原完整更新
事务；release 原来取消后立即审计，修改后按第5.5节处理当前 raw 的有限排空边界。各入口的抽象功能、
源码级控制流与中文顺序说明见第4、5节。

差异影响：新增采样水位和只读 helper，复用既有写回状态与冻结流程；同 VPN 桶和 raw 队列仍有界。
不新增永久历史副本，不把 WAITING 人为改为 response COMPLETED，不新增延后 UID 事件队列；GPF
专用补充、未 WB miss 失效和冲刷重发仍按原合同。方案通过独立评审后才可进入 coding 授权门禁。
