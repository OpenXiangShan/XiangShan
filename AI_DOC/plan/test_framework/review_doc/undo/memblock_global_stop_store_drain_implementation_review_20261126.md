# global stop 等待真实 Store 排空实现审阅

## 1. 术语与抽象功能说明

| 英文术语 | 本文中文含义 | 代码落点 | 例子 |
|---|---|---|---|
| global stop | 框架内部的最终停止许可，DUT不接收 | global_stop_requested | 提交后responder禁止新A请求 |
| prepare | 停止前允许真实尾流量继续的静默观察阶段 | global_stop_prepare_requested | 既有1us窗口 |
| responder | 对DUT真实memory请求作出响应的组件 | DCache/SBuffer sequence | A请求接收后发D响应 |
| sample | CSR monitor统一编号的DUT采样代次 | dut_sample_seq | ctrl电平必须来自同一编号 |
| latest observation | monitor最新逐拍事实 | control_sb_is_empty_observation | sample100 empty=0阻止退出 |
| raw ctrl | 只在特定控制事件时发布的稀疏记录 | dispatch_raw_ctrl_t | 不能用其更新的last_sb_is_empty证明当前排空 |
| owner | 请求与真实事务之间的所有权关联 | responder原有owner表 | stop不得清掉仍在DUT中的请求 |
| soft topology | 无真实memory responder的软件自测拓扑 | dispatch_real_smoke_active=0 | 继续原立即stop合同 |

## 2. 功能特性、修改前后与正确性检查

本次只修正框架的退出证明。原先软件主表、资源表已退休并且外部1us无活动即可批准stop；合法Store在DUT内部等DCache时，外部暂时静默会导致过早退出。原seed789476869在420.2ns已有Store internal req，1430.2ns出现外部A，1433.2ns框架停止，但sbIsEmpty始终为0。原fatal在1435.2ns揭露了这个问题。

修改后真实拓扑每次批准前先读取monitor当前sample的sbIsEmpty，确认有效、reset结束且empty为高，然后执行原静默窗口。若事实失效、过期或变低则撤销整个prepare并继续自然drain。纯软件拓扑在新增条件之前沿原分支返回，不受新条件约束。

| 检查条件 | 结果 | 正确性意义 |
|---|---|---|
| backend未ready或L2TLB reset active | 清prepare并返回 | 不用reset前事实 |
| getter无效或序号为0 | 清prepare并返回 | 未采样不能证明empty |
| 最新empty低 | 清prepare并返回 | Store尾请求可以继续 |
| 旧sample残留empty高 | 清prepare并返回 | 不误用过去的高电平 |
| 当前sample有效高 | 进入原prepare逻辑 | 允许启动或继续1us窗口 |
| prepare中empty再次变低 | 撤销已有时间戳 | 再次排空后重新观察完整窗口 |
| 软件拓扑 | 原立即stop | 无monitor的专项不挂死 |

未改变DUT激励、随机化、数据比较、owner合同、1us时长和post-stop fatal。sbIsEmpty高不是要求cache驻留数据全部写回backing memory；原responder最终握手与审计仍独立保留。没有增加RM状态依赖。

## 3. 修改函数与源码依据

### 3.1 request_global_stop_if_done

抽象功能描述：主dispatch完成服务归并后调用本函数，利用主表、框架资源及真实DUT存储排空事实决定是否批准退出。函数只控制框架准备/停止状态，不驱动DUT或回收真实请求。

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq_help/common_data_transaction.sv`，`request_global_stop_if_done()`；输入为现有公共完成状态和monitor事实，新增一个局部结构变量接收观察，生命周期限单次调用。以下新增分支位于软件拓扑直接停止之后、原prepare开始分支之前，证明真实拓扑不能跳过当前排空观察。

```systemverilog
        // 软件资源退休后，DUT StoreBuffer 仍可能等待 DCache 接收并产生尾请求。
        // 只使用 ctrl monitor 当前 sample 的真实 empty 事实；稀疏 raw ctrl 更新的
        // last_sb_is_empty 不能证明排空。未排空/重置/观察过期时撤销窗口并继续自然 drain。
        if (memblock_sync_pkg::reset_backend_done !== 1'b1 ||
            memblock_sync_pkg::l2tlb_reset_active() ||
            !memblock_sync_pkg::get_latest_control_sb_is_empty_observation(sb_empty_observation) ||
            !sb_empty_observation.level ||
            sb_empty_observation.observation_seq == 0 ||
            sb_empty_observation.sample_seq == 0 ||
            sb_empty_observation.sample_seq != memblock_sync_pkg::peek_current_dut_global_sample()) begin
            reset_global_stop_prepare();
            return;
        end
```
中文伪代码：本段为真实memory拓扑提供退出前的DUT排空证明。先检查backend reset是否完成和L2TLB reset是否结束，再读取最新观察；观察无效、empty为低、观察计数或sample为0、sample与当前统一编号不一致时，调用reset_global_stop_prepare撤销准备阶段并立即返回，responder继续正常运行。所有条件通过时落入原准备阶段，原窗口与deadline采样条件继续决定是否提交stop。getter只复制monitor事实；peek只读当前编号；reset_global_stop_prepare只清准备标记及三个时间戳，不删除请求或改变事务终态。

原函数前半保留：已stop立即返回；已完成但控制来源残留仍fatal；未完成或runtime未排空则撤销prepare并返回；无真实responder拓扑仍直接置stop。后半保留：未prepare时记录起点和清两个responder采样时间；已prepare时必须达到原1us且两个responder真实采样均跨deadline才置stop。

### 3.2 子函数和调用关系

| 调用者或子函数 | 抽象职责 | 输入及副作用 | 对退出决策的影响 |
|---|---|---|---|
| service_real_dispatch_flow | negedge推进真实dispatch服务 | 合并本拍monitor事实后检查主表完成 | ctrl的前posedge采样已发布 |
| all_transactions_terminal_done | 请求控制worker shutdown后询问公共停止状态 | 调用本函数，再返回stop位 | 继续原统一退出口 |
| transaction_done | 读取主表连续终态完成情况 | 不改DUT状态 | 主表未完成不能退出 |
| runtime_drain_complete | 判断框架队列和资源映射均已收敛 | queue size/map count及控制状态；不扫主表 | 软件资源未排空不能准备 |
| get_latest_control_sb_is_empty_observation | 复制最新真实empty事实 | 输出局部结构、返回valid，无状态写入 | 当前真实Store排空证明 |
| peek_current_dut_global_sample | 返回CSR monitor统一采样编号 | 无副作用 | 排除过期high |
| reset_global_stop_prepare | 撤销未提交退出准备 | 清prepare位、活动时间及两responder采样时间 | 后续重新经历完整窗口 |
| global_stop_prepare_responder_samples_settled | 检查两responder已采样跨越quiet deadline | 读取两时间戳；软件拓扑直接真 | 避免跨采样边界竞态 |

ctrl monitor的publish每个有效post-reset sample执行，即使电平不变也推进观察计数和sample。首个reset确认sample不发布，runtime reset清valid；新判断在无有效事实时等待。调用点于negedge，统一sample由前posedge CSR推进，故相等检查可达；物理reset分支原本也清prepare。`last_sb_is_empty`未被替换或删除，它继续服务原有控制协议，但本次退出决策没有借用该稀疏字段。

## 4. 性能、生命周期与验证

新增逻辑是每次结束判定中的O(1)只读检查，无队列扫描、全表扫描、新公共字段、参数、UID快照或所有权镜像。只有已有prepare状态被失效条件撤销，既有stop单向性不变。

责任分类和方案均经独立review通过，报告位于`/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124/failure034_dcache_stop_wave_review_20261126.md`和`/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124/failure034_stop_plan_independent_review_20261126.md`。实现独立review与动态review均通过，标记分别为FAILURE034_STOP_IMPLEMENTATION_REVIEW_PASS、FAILURE034_STOP_DYNAMIC_REVIEW_PASS，报告在同一证据目录。原seed789476869以原cfg、唯一精确factory override、固定2条、原timeout、UVM_LOW、无波形参数fresh compile通过。六项邻接034/035/006/037/038/077全部严格PASS；034两seed各2次RM比较、035为2次、006为7次、037及038各10000次全部PASS，077为35个软件合同子场景、0次RM访存比较。主端独立核对controller rc0、summary/results/config、UVM0和正常结束。完整700项编译输入SHA为2b138ddf8979e620a03712b86168ace02c9c59260f419e4465972729a8630e6c，原seedsummary SHA为37b69e85b68c09fac0e1608cc2f8b2598694f93c729bfee3387ea572575bf2f0，邻接manifest SHA为0c20f79b847b3ebed0c31dca1d283c1e2dc15a24aa6d8780f05947fc796291f0。原seed的prepare1508.2ns、stop2513.2ns，responder自然收尾；没有新增flush。无波形复测不声明直接读取修后所有握手或empty电平。边界条件逐项静态检查，不为15行改动加入生产测试入口。正式剩余回归需最终恢复清单独立review后启动。

固定2条主表没有CHECK_STORE；Store提交数据比较仍会标注DEFERRED_TO_CHECK_STORE，因此此场景只证明真实WB、自然尾请求drain和收尾，不宣称完成最终Store checkpoint数据比较。后续邻接有CHECK_STORE的场景负责相关通路。

## 5. Plan 对齐检查

检索`AI_DOC/plan/test_framework/plan/undo`、`do`和当前缺陷关联记录，未找到本次独立plan。本次以W48 Buglist“global stop 静默窗口遗漏真实 Store drain”中已独立review的最小方案为依据，不改动公共上下文既有plan。

### 实现与 Plan 不一致项

与上述Buglist方案未发现不一致；没有独立plan可作逐行对齐声明。

### Plan 未说明但 Coding 落实的细节

未增加方案以外的逻辑；局部变量、reset门禁、当前sample相等、软件旁路和失败清prepare均已在方案明确。

## 6. 工作区范围与非本次修改的逻辑分析

本主题覆盖唯一源码修改`common_data_transaction.sv`、W48 Buglist末章和本review。CSV状态变化是本回归联停进度记录；历史首034清单入口问题已单独提交e966。未跟踪的三个公共上下文旧路径plan/review副本为既有文档整理遗留，保留不动、不提交。无其他生产源码修改；仿真输出为ignored产物，按保护清单独立管理。后续提交前再次与git status逐项核对。
