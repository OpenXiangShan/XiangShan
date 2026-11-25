# RM 公共上下文与控制解耦方案评审记录

日期：2026-11-24。版本：V2；源码基线 `15101253e2874df71a3e8590d930a901d778a4d4`。
对象：[控制解耦正式方案](../../rm_plan/do/memblock_rm_shared_context_decoupled_formal_plan_20261124.md)。
状态：本文记录执行前方案评审，三位 subagent 第二轮复审 PASS。后续已 coding；实现复审和实际仿真结果见[实现 review](memblock_rm_shared_context_decoupled_implementation_review_20261124.md)，本页历史方案PASS不代替运行验收。

## 1. 专有名词与抽象功能说明

| 名词 | 中文含义、代码落点与示例 |
|---|---|
| callback / event | 提交零时间通知与已批准事实；`publish_commit_event/on_commit`，不返回控制许可 |
| reference plan | 提交时已算出的本条派生地址、权限和异常候选；RM私有结果，不保存CSR/PTE |
| actual / expected | 实际观测和独立期望；WB/总线事实与公共页表计算分别提供 |
| checkpoint / source | 固定实际内存快照及事实提供接口；CHECK_STORE后年轻写不能改变旧值 |
| watermark / sample / epoch | 实际生产水位、采样编号和执行/复位代次；DCache/Uncache同拍取证 |
| pending / cursor | RM尚待比较责任及原顺序游标；不作为框架放行条件 |
| overlay / backing | 实际写覆盖层和初始化基础数据；普通Store缺overlay不能fallback |
| PBMT / PMM / C-2 / C4 | 内存类型、指针掩码、响应CSR时点和fence失效时点；保持原合同 |

本评审判断方案是否适配当前源码、保留全部检查并尽量少改动，不代表实现或仿真验收。

## 2. 修改前后逻辑与职责

旧稿用RM连续消费前缀和`prefix_consumed`约束CSR/fence及CHECK_STORE屏障释放。当前源码的RM独立1ns轮询，实际证据可能延后，因此旧稿将RM比较进度引入激励控制。

新稿在六处已批准的真实提交入口同步捕获本条派生参考，之后框架仅按原排空条件继续；RM后台唯一顺序消费者等待actual并完成比较。CHECK_STORE改为框架实际结构排空后固定快照，提交事件单向移交给RM，无RM完成ack。

## 3. 独立审查范围与证据

临时审查证据根目录：`/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124/`。

| 审查者 | 范围 | 证据 |
|---|---|---|
| `/root/decouple_commit_audit` | 六提交入口、跨页候选、PMM、CMO、初始化、等待及删除闭包 | `decouple_commit_audit.md`、`decouple_formal_commit_round1.md`、`decouple_formal_commit_round2.md`；第二轮PASS |
| `/root/decouple_boundary_audit` | CHECK_STORE实际边界、两producer、corrupt、类型、CSR/fence/PBMT | `decouple_boundary_audit.md`、`decouple_formal_boundary_round1.md`、`decouple_formal_boundary_round2.md`；第二轮PASS |
| `/root/public_plan_review` | 整体功能、最小改动、原比较强度、生命周期与规则 | `decouple_formal_public_round1.md`、`decouple_formal_public_round2.md`；第二轮PASS |
| 主 agent | 源码交叉核对、正式稿编写、反馈落正文和最终检查 | 最终复核通过 |

## 4. 问题闭环

| 首轮问题 | 风险 | 已写入正式稿的修订 |
|---|---|---|
| 前置checkpoint误称使用memblock_dec内存类型 | 空package不提供类型，无法按稿编译 | 7.2前置局部同位宽packed typedef；source实现在mem_access后，含handle事件非packed |
| 原read_ready要求corrupt=0 | 稳定corrupt数据使屏障永久等不到比较 | 7.1/7.2独立实际结构排空允许corrupt，掩码进快照交RM报错 |
| producer触发与source同步调用两种说法 | 编码可能误增异步队列 | WAIT_L2_FLUSH_IDLE取当前S，双水位=S、batch空后source同步复制 |
| 普通Store absent被描述为允许backing代替 | 漏写值恰等于初值会误判通过 | 7.3普通成功Store/AMO仍要求全部有效byte；仅SC no-write保留原absent规则 |
| 后台正常启动未ready被视为错误 | 主表未构建时误报 | 6.3后台NOT_READY静默等，真实提交缺输入记录合同错误 |
| source/control引用未移交 | 快照一直被缓存而不能回收 | 7.1通知后框架清引用；RM唯一长期持有，标记pending接手到比较完成 |
| 第8章残留绝对等待 | 误增超时重构，扩大改动 | 保留原1ns单消费者和原256poll预算，callback不比较、不消耗预算 |

额外主动补齐：每UID捕获错误独立存放，不覆盖老UID比较错误；首次callback/后台共用初始化且不清先到结果；主访问两页与PMM架构独立两页分别有界；后页候选缺失仅在证明必须使用时报告；普通/SC两最终比较路径均禁止live fallback。

## 5. 关键控制流复核

### 5.1 提交事实通知

抽象功能描述：发布者仅在真实提交已经获批后通知观察者，通知不影响框架资格或放行。审查依据为`lsq_commit_handler`的legacy normal/fault/control及sampled normal/control/fault六分支。

```text
修改前：四处freeze保存UID页快照，设置提交后沿原退休/恢复继续，RM后台再取参考。
修改后：设置rob_commit后、retire/quiesce/cursor前同步通知，捕获本条派生结果；
  关闭UID等待候选但不取消真实token；原后端同拍帧与恢复继续。
正确性：被取消的preflight无通知；同批按顺序；参考捕获早于旧活动资源回收和控制副作用。
```

### 5.2 捕获与比较

抽象功能描述：即时捕获固定受公共环境影响的结果；顺序比较只消费固定结果和独立实际观测。

```text
修改前：混合构造函数查CSR/PTE，并可能等首段D-error/后页NC，重试会重新构造。
修改后：当场算完整候选，后续actual选首页终止或继续后页；不可等待后再查公共页。
正确性：前一UID比较等待不挡后UID参考；PTE缺失不创建；无旧UID页fallback。
```

### 5.3 CHECK_STORE

抽象功能描述：实际事实层固定内存边界；RM稍后保留原严格Store/SC检查。

```text
修改前：L2完成即可提交标记，RM以后等live readiness并读取当前overlay。
修改后：done-low之后source等双producer完整sample与结构排空，原batch自然提交后复制三表；
  提交事件移交handle并清框架引用，RM按旧边界比较；后续Store可继续进入。
正确性：source不读expected/RM进度；不主动提交本拍batch；正常写缺byte仍失败；SC沿原absent语义。
```

## 6. Plan 对齐检查

当前是正式方案评审，源码未实施，不声明实现与plan一致。新稿吸收旧稿合理公共查询、PBMT/PMM、Guest地址、UID实际身份与token独立规则，替换旧稿控制耦合设计；E1 WB参考水位方案不叠加实现。

### 实现与 Plan 不一致项

尚未 coding，不作实现对齐判定。后续必须完成implementation review、远端编译、专项及原失败seed复测。

### Plan 未说明但 Coding 落实的细节

尚无 coding。不得把本轮文档PASS写成实现或仿真PASS。

## 7. 工作区与验证缺口

本轮只新增正式解耦plan/review并同步对应旧方案替代入口；原campaign分析、buglist和两CSV保持原内容。`mem_ut/**`、RTL、脚本、cfg均无源码修改；未commit/push。新worktree仅同步文档，不触发编译/回归。回归仍保持暂停，待正式coding、实现review及专项通过后恢复。

## 8. 最终复核结论

提交侧、实际边界侧及整体三位独立审查者第二轮均明确PASS、无必须修改项。主agent重新核对六提交位置、只读查表和地址宽度、PMM/跨页条件缺页、PBMT C-2/C4、单比较调用者、正常Store缺字节强度、checkpoint移交/pending/清理闭包及前置类型顺序，未发现未关闭阻塞项。

最终结论：**方案完整且适配当前V2测试框架，可以coding。** 所有合理反馈已写回正文；无被拒绝的功能性review建议。保留原等待预算而未采用旧稿绝对时间改造，是因为新稿维持唯一1ns消费者，避免无必要扩大变更。

基础检查：UTF-8、Markdown代码块闭合、相对链接、行尾空白和git diff检查通过；两worktree内正式稿内容一致。源码、RTL、cfg及脚本均未修改。
