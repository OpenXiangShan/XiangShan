# RM 公共 CSR 与公共页表查询方案独立评审记录

> 历史评审说明（2026-11-24）：原稿已被控制解耦版本替代；最新结论见[解耦方案独立评审](memblock_rm_shared_context_decoupled_review_20261124.md)。本文保留原稿评审证据，不作为最终coding依据。

日期：2026-11-24。版本：V2，`mem_ut_uvm_v2`，源码基线 `15101253e2874df71a3e8590d930a901d778a4d4`。
评审对象：[正式方案](../../rm_plan/undo/memblock_rm_shared_context_tlb_lookup_formal_plan_20261124.md)。
当前状态：独立评审 PASS，无必须修改项，方案可 coding；未 coding、未仿真。

## 1. 专有名词与抽象功能说明

| 名词 | 本次含义及代码落点 | 示例 |
|---|---|---|
| RM / UID | 参考模型与逻辑指令编号；`memblock_rm/ls_model.current_uid` | UID120 的实际写回仍按 ROB 归属 |
| canonical / generation | 公共原始页表与映射版本；`tlb_entry_by_key/entry_generation` | 同版本不重随机 PPN/PTE |
| prefix / cutoff | 连续已消费前缀及控制前界限；原 RM 游标和 Store pending | 控制 UID6 等待更老访问 |
| CHECK_STORE / pending | 原最终 Store 比较标记及等待状态；`observer_check_store_pending` | 游标已前进，最终比较尚未结束 |
| context / page_context | 单条构造公共 CSR 局部值与每页输出局部值 | PMM masked 页不能改原请求上下文 |
| token / WAITING | 真实 L2 请求运输身份与 UID 翻译候选等待态 | 取消已提交候选不取消真实 token |
| actual / expected | DUT 实际证据与独立计算期望 | 后页 NC/MMIO 属实际证据 |
| C-2 / C4 | 原响应适用 CSR 时点与 fence 删除映射时点 | 不延迟 C4 等待 RM |
| PBMT / PMM | 页表内存类型与指针掩码 | PBMT 故障为 CSR 派生，PMM 保留独立地址责任 |
| deferred / owner | 证据等待与唯一消费者 | 主 service 推进期间后台不重复 commit |

本次评审判断方案能否直接对接当前源码，覆盖全功能并尽量少改动；不把方案通过写成实现或仿真通过。

## 2. 独立审查范围与证据

| 审查者 | 范围 | 最新结论及证据 |
|---|---|---|
| `/root/basic_regression_runner` | RM 所有页来源、提交消费、服务调用者、控制门禁、Store 边界和尾部 | 第二轮 PASS；`/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124/formal_review_round2.md` |
| `/root/recent_bug_exclusions` | 公共查表、PBMT、PMM、Guest 地址、候选与 token 生命周期 | 第二轮 PASS；`/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124/tlb_formal_review_round2.md` |
| `/root/public_plan_review` | 完整性、源码适配、最小结构及函数落点 | 第二轮 PASS，第三轮释放条件 PASS；`/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124/public_formal_review_round2.md`、`public_formal_review_round3.md` |
| 主 agent | 正式方案编写、源码复核、反馈落正文及最终检查 | 最终复核通过 |

初步审计报告为同临时目录的 `rm_audit.md`、`tlb_audit.md`、`public_review_precheck.md`。这些仅用于设计输入，未用旧 E1 的 PASS 替代本次独立正式评审。

## 3. 修改前后逻辑及问题关闭

### 3.1 公共查询替代 UID 期望页表

修改前：RM 从 `read_tlb_request_context_for_rm(uid)`、`resolve_tlb_entry_for_rm(uid)` 和冻结快照获取期望页；UID 候选参考会受之后同 VPN 请求的状态更新影响。

修改后：正式方案第4/6章通过无 UID 的公共控制、VPN 查询获取 raw 页；保留已有精确/范围/global/阶段索引、PMA/PMP 和实际身份，不重建页表或访问数据模型。

正确性检查：缺页不创建、不回退 completed/UID，不改变随机序列或 generation；保留地址前置异常和 Bare 直通；跨页按页复用同一局部 CSR；GPF 由 raw S1 sector 推导而非 DUT GPA 反推。

### 3.2 PBMT 与公共原始表

修改前：responder 在响应选择时按响应 sample 的 C-2 CSR 给 token 副本叠加故障，基础 raw 表不变；RM 取 UID 参考再判断。

修改后：运输 C-2 保持，RM 从公共基础页及稳定公共 CSR 独立求派生故障。未采用请求时永久固化最终 PBMT PF/GPF。

正确性检查：基础故障本来只在建表时随机；同 generation 在 PBMTE 切换后应可从故障恢复正常。写回原表或把四个 raw fault 全 OR 都会破坏原语义，正式方案明确禁止。

### 3.3 CHECK_STORE 与前缀消费

第一轮必须修改项：只看 `current_uid >= cutoff` 会漏过尚未结束的最终 Store 比较。

已落正文：第5.1节同时检查原 `observer_check_store_pending && observer_check_store_uid < cutoff`。控制自身开始前不等待自身未来比较；后一个控制等待更老 Store 责任。无第二游标或队列。

主 agent 追加的边界：第5.3节 CHECK_STORE 屏障释放还须等自身被 RM 消费且最终比较完成，再允许后续普通 Store admission。该条件最终独立复核结果见第5章。

### 3.4 类型、缺服务与消费错误

第一轮缺口：无业务/未配置/服务未绑定合同不够具体，原 bool 又混合返回“成功”和“不再有指令”。

已落正文：common 的统一入口区分零前缀启动和真实业务缺服务；真实业务开放前绑定抽象服务。服务按游标是否前进、有界连续处理，不用 bool 驱动循环；已记账并推进的错误允许原处理继续，原阻塞错误停在旧 UID。主调用者与后台互斥，退出后尾部服务恢复。三类超时按绝对 256ns，防止零时间调用耗完预算。

### 3.5 PMM 上下文与页输出隔离

第一轮必须修改项：PMM helper 原签名只有 item，不能靠“使用同份 CSR”的文字保证编码落点。

已落正文：第6.2节明确增加只读 context 入参，原调用点传本次唯一局部公共值；每页输出使用独立 page_context，不重读 latest、不改原请求。旧每 UID PMM 页复制按删除闭包清除。

### 3.6 提交候选与真实运输

主 agent 补齐：原四个 `freeze_access_reference_for_rm()` 位置改用现有 `cancel_waiting_uid_tlb_record_for_uid()` 关闭已提交候选。

正确性检查：既有 helper 只关闭 WAITING 并移除候选索引，保留记录身份与首发 sample；不操作真实 pending/driving token，不修改 accepted/completed/canceled 运输计数。getGpa 提交前分支、后页实际观测、异常地址独立责任保留。release 继续要求 admission 关闭、真实 token/barrier 排空并审计残余 WAITING。

第二轮独立源码复核已确认此修改必要且适配。公共表 reviewer 已更正首轮“不改变候选迁移”的旧表述，正式方案第6.3节为准。

## 4. 全功能与改动规模确认

- 复用一份 monitor CSR、一份公共 raw 表、已有范围索引和现有 RM 模型；不新增页表版本库、每 UID 期望快照、WB 保护水位、ack 队列或第二游标。
- 全部 RM 页来源迁移：首页、跨页、PMM 独立架构地址、AMO/CMO 与 Guest GPA/nonleaf；普通及 HLV/HLVX/HSV 权限和内存共享语义保留。
- 真实响应 token、乱序、延迟、取消、C-2 CSR 和 C4 删除不变；CSR special/legacy、严格 PBMT 场景及独立运输测试都写明兼容入口。
- UID 继续核验 ROB/执行代次/写回/STD/总线错误/后页实际/异常地址；PMA/PMP 仍保留原访问上下文。
- 高频服务只处理新增就绪前缀，每页复用结果，不引入每指令全主表或全页表扫描。
- 旧 UID 快照自测改为当前公共查询、失效和实际身份合同；不得靠旧 fallback 保留矛盾断言。

## 5. 最终补充审查与结论

最终补充独立评审：`/root/public_plan_review` 第三轮 PASS，无必须修改项，报告 `/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124/public_formal_review_round3.md`。

源码证明：`service_check_store_control()` 在 flushSb、SB empty、L2 ASSERT/done/RELEASE/done-low 完成后才让标记提交；RM 的最终 Store 比较只等待 Dcache aggregate drain，不要求 `active_control_barrier_valid` 清零。故 CHECK_STORE release 等 `rm_prefix_consumed(uid+1)` 能保护后续普通 Store admission，同时不与自身控制动作互等。此前只在下一控制前等待的条件已经扩展到标记自身的屏障释放。

主 agent 已复核公共查询输入输出、提交候选关闭、服务类型编译顺序和错误/尾部语义，完成中文、UTF-8、代码块、文档链接及差异格式检查。最终结论：**方案完整、适配当前测试框架，可 coding，无未关闭必须修改项。**

方案尚未实现，原回归仍暂停，未开展任何专项或回归仿真。实现后的代码 review、编译、原失败 seed 和全功能专项仍按正式方案验收。

## 6. 工作区范围

本次只新增公共方案和评审记录，并在新方案通过后给旧 E1 方案添加替代关系说明。先前 campaign 分析、Buglist 与两类 CSV 为已有未跟踪文档，不属于本次代码实现。本轮 `mem_ut/**`、RTL、脚本、cfg 均未修改，未 commit 或 push。
