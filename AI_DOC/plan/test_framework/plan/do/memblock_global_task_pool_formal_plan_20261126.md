# 多配置共享全局任务池最小实施 Plan

## 1. 术语与抽象功能说明

| 名词 | 本文中文含义 | 对象和示例 |
|---|---|---|
| task | 一条冻结测试配置及一组原seed | 036的cfg、MAIN10000和99个待跑原seed |
| job | 一个原seed对应的一次仿真及其现有远端生命周期 | `seed:924131043`，仍用原job/token/PGID/ACK/RC |
| controller | 持有mode锁并调度全部task的唯一进程 | 不能每cfg各开一个再绕锁 |
| global pool | 全部task共享的总并发名额 | limit50时036占7、037占43，总计50 |
| pending cursor | 只向前移动的待发位置 | 展平全部task原seed后，下一项不从头重扫 |
| active index | 对仍有远端责任job的有界索引 | 最多50个仿真，事实仍以OWNER_ACTIVE/REMOTE_PHASE为准 |
| frozen args | 启动前校验并固定的配置和用户覆盖 | 034精确instance override不泄漏到036 |
| first error | controller首先接收并持久记录的错误候选 | 标明task/seed/token，不冒称全机器物理最早 |
| terminal | 已确认退出且最终日志/结果已发布 | 不等同于launcher退出或RC刚可见 |
| campaign | 原20800 seed的持续回归及信用集合 | 021的100个RTL阻塞不能被多cfg调度消除 |
| final-only trigger | watcher停止后从完整最终日志补出的错误事件 | maybe_publish_final_trigger的最后错误必须先提交 |
| PASS certificate / receipt | 从真实PASS日志认证的证书及逐项删除凭据 | 日志缺失且无receipt不能计信用 |
| protection set | 历史失败、联停、专项、波形及活动现场的保护集合 | 新mode不得清理历史FAIL seed的过程日志 |

当前状态：2026-11-27 全局池功能coding、文档和必要验证已完成，独立最终验收无代码blocker。软件50项、真实20/50、身份集成2/2、原002/003各125及release4受审375文件清理均通过。campaign累计3137/20800，release6原004新fast replay RTL缺陷已确认，后续回归STOPPED_RTL_CONFIRMED；036的W47已知RTL失败及未完成邻接状态保持未授信。release5第二次受审清理375/375已完成，清理后独立信用来源审核及主端接受均通过。本文后续执行记录保留各历史时点，当前结论以本段及末尾最终验收为准。

## 2. 目标、不变量与最小范围

扩展现有`run_eda_regression.sh`，一个controller接收多个cfg任务，以唯一`--jobs`作为总上限；有空位立即补清单中的下一个未发seed，当前cfg只剩长尾时可发后续cfg。任何task达到错误阈值，全局停止新发并用现有协议终止全部活动job，先提交错误记录再发送TERM/KILL。

不变量：一个mode锁、一个编译产物、一份source/HEAD冻结、每seed独立token和framed协议、全task seed唯一、job参数固定、原请求规模不变、每seed最多计一次PASS、unknown不释放成新名额、初始与恢复清单均显式seed、默认保留全部新日志；仅第11章新mode经独立审核的严格PASS过程文件允许按精确清单清理。旧keep_all合同不被本方案覆盖。

第一版只支持所有task共享mode、wave/coverage/fcov、host、timeout、verbosity、monitor/record/error-limit。当前campaign完全满足。task只区分tc/ts/cfg、plus_file和用户plusargs及seeds。不做运行中动态改并发、自动资源调档、多mode资源池、任意per-task编译能力、多controller编排或远端协议V2。

保留单cfg旧CLI及其文件格式、错误码和默认jobs20。任务清单新模式可显式`--jobs 50`；50是全局值，不向各task展开50个controller。

## 3. 目前实现与准确修改落点

| 当前对象 | 旧职责/限制 | 本次处理 |
|---|---|---|
| 参数解析与单cfg冻结，run_eda_regression.sh约532–739 | 全局一份TC/TS/CFG/USER_PLUSARGS | 增清单入口，复用原校验冻结每task |
| `register_job`与数组，约842–860 | JOB_ORDER及原job事实表 | 增JOB_TASK与任务常量；job协议身份不变 |
| `create_managed_job`，约1353 | 从全局CFG/TS构造worker args | 用JOB_TASK取得不可变任务参数 |
| `active_jobs`/`pending_seed_exists`，约1574 | 高频全历史扫描 | 有界active索引和单调pending游标 |
| `observe_rc`、`probe_active_jobs`、monitor、owner写出 | 每次全扫JOB_ORDER | 在清单模式扫描活动索引，旧单cfg可同样复用 |
| `write_progress_records`，约1108 | 每次重写所有seed结果 | 清单模式仅短进度与逐seed事实；首错/最终物化全局，task投影最终一次 |
| `recompute_peak_live_from_intervals`，约1239 | 每ACK/RC全历史重算 | 清单模式最终/明确审计点一次重算，峰值活动数逐轮有界观察 |
| `handle_monitor_triggers`，约1194 | 整批首错提交后置停 | 复用，补task身份且全局一次首错 |
| `cleanup_controller`，约1698 | 全owner清理及稳定分类 | 复用，覆盖全部task活动job |
| Python campaign恢复器 | 每cfg子controller完成才下一cfg | 新临时版本一次提交所有task，按稳定seed结果归账 |

具体coding前先以最新源码函数名核位，不以本报告行号作为写入依据。当前源码摘要保存在前一资源报告JSON；本plan不预填未来新source/simv摘要。

## 4. 输入、冻结与输出格式

新增CLI：`--task-manifest <JSON>`。清单模式与`--tc/--ts/--cfg/--plus-file/--plusarg/--seed/--seeds/--count`测试选择参数互斥；全局mode/jobs等沿用CLI。未传清单时逐项保留旧行为。

JSON版本固定1，根对象只有schema_version与tasks；task精确字段：task_id、tc、ts、cfg、plus_file、seeds、plusargs。task_id是稳定CSV id（如036），合法名称唯一且显式拒绝`.`与`..`；seeds必须非空整数数组，范围沿用1..2147483646，跨task重复也拒绝；plusargs是字符串数组，沿用原key/value/保留key及重复key规则。明确拒绝JSON bool冒充int、浮点、小数/指数seed、空task、未知字段和含控制字符路径。最大任务数和总seed上限沿用当前100000整体限制，保证内存/输入有界。

新增小Python前处理`prepare_eda_task_manifest.py`，只用标准库读取JSON、验证结构并转为严格TSV和每task seeds/plusargs文本；它不启动SSH、不判仿真结果、不管理owner。路径相对JSON父目录解析，规范化后再交原Shell路径校验。TSV每字段均拒绝tab/newline/CR及其他控制字符，固定列数不可由输入破坏；task目录规范路径必须严格位于固定tasks根目录下，不接受等于根或逃逸。控制敏感字符沿用既有路径规则；所有subprocess均为结构化argv，不接收shell command，不执行eval。

输出目录为单全局root，包含tasks/<task_id>原格式config/frozen_plus_cfg/seeds/user/effective参数，以及全局规范化task_manifest.json、tasks.tsv、seeds.txt和job_tasks.tsv。每seed状态、ACK/RC/finalized、monitor、launcher及final日志仍使用现有全局status/monitor目录和唯一seed命名，避免改远端RPC身份。

全局results.tsv清单模式增加task_id/tc/ts/cfg列；单cfg模式保持原列。各task/results.tsv使用旧七列作为全局事实表投影，task/summary.log保留统计字段并明确parent_result/parent_rc/global_stop，不生成假的独立controller.rc。task投影只在全局安全收尾后一次生成；即使含PENDING也明确真实parent终态，不以task summary代替全局稳定性检查。过程中只查逐seed事实和短progress，不另写task实时结果层。

## 5. 函数与状态设计

### 5.1 `prepare_eda_task_manifest.main()`（新增、仅构建期）

抽象功能描述：把外部JSON变成可校验、可冻结的任务身份与参数文件，供现有Shell控制器使用。它不运行仿真、不维护结果或信用。

输入：用户JSON及新空输出目录。输出：规范化JSON、task TSV、每task seed和plusarg文本。

详细文字伪代码：先以严格结构读取JSON并拒绝重复JSON字段；检查版本及精确字段集合，再按输入顺序校验任务名（含拒绝`.`/`..`及规范task输出路径不逃逸）和整数seed，把每个seed加入同一个去重集合。逐task解析plus目录及plusarg文本，拒绝控制字符及未知字段，把合法数据写到临时目录；全部检查成功后原子发布规范化文件。返回成功只意味着输入结构齐备，cfg内容和effective参数继续由Shell的已有helper检查。失败返回本地输入错误，尚未启动任何远端作业。

### 5.2 `freeze_task_configs()`（新增、仅构建期）

抽象功能描述：在编译和仿真之前冻结全部task的真实cfg及effective参数，建立job到任务常量的固定映射。它不改变任何运行期结果。

输入：前处理输出和全局能力。输出：TASK_TC/TS/CFG/FROZEN_PLUS_FILE/CFG_HASH/USER_PLUSARGS及JOB_TASK等只读映射。

详细文字伪代码：按tasks.tsv顺序读取任务，对每task调用现有normalize_plus_file_dir、resolve_cfg_file和validate_cfg_plusargs完成路径与cfg合法性；复制只读cfg后调用现有Makefile eda_print_effective_plusargs按原优先级计算effective参数。逐条plusarg仍走原规则但使用局部去重集合，不能让上task的PLUSARG_SEEN残留。保存原格式task config及摘要，再按task seed顺序把job注册到全局SEED_JOB_ORDER并写JOB_TASK。所有task完成后才允许进入远端路径；中途失败整体拒绝启动。

单cfg模式不强制重排旧输出路径，仅构造一个内部默认task以共享参数选择代码；旧CLI最终config.txt与results列不改变。清单模式下全局TC/TS/CFG只作为compile代表task或全局显示值，不得成为仿真参数权威来源。

### 5.3 `create_managed_job()`（修改）

抽象功能描述：为给定job建立现有远端责任记录并启动该job所属task的真实命令。它不选择下一个任务、不计算PASS信用。

修改前文字伪代码：登记job后把owner置LAUNCHING并持久发布；从一套全局TC/TS/CFG/CFG_HASH/plusargs构造worker参数，SSH启动，等待匹配ACK或token发现，无法证明则记unknown。

修改后文字伪代码：先通过JOB_TASK取当前job任务常量到函数局部变量；compile job明确取第一task作为代表，runtime plusargs不传compile。之后明确先填TOKEN/PGID/REMOTE_PHASE=LAUNCHING及OWNER_ACTIVE=1，再把job追加ACTIVE_JOB_ORDER一次，然后调用只扫描ACTIVE的write_owner_manifest持久发布含该job/token的LAUNCHING责任；发布成功才允许SSH。发布失败保留owner和索引，沿原INFRA/STOP/quarantine处理，不把其删掉冒充空位。compile相同；stale owner仍由启动冷路径单独审计。原SSH/ACK恢复保持；构造worker args时只使用本job局部任务参数。日志名包含对应tc/ts/cfg、唯一seed和全局NOTE。远端worker仍逐参数收cfg/hash/plus_file/plusarg，不改协议。LAUNCHING加入活动索引必须早于owner持久发布以及SSH，避免清单漏项或迟到启动未占名额。

### 5.4 `next_pending_job()`与`refresh_active_jobs()`（新增，替换高频全扫描）

抽象功能描述：前者按冻结顺序选择尚未启动job，后者给monitor/RC/probe提供现有owner事实的有限活动视图。两者只维护索引，不新增job状态机或独立资源所有权。

新状态只需NEXT_PENDING_INDEX一个整数及ACTIVE_JOB_ORDER一个数组；不增加per-task活动数、第二套terminal标志或任意task状态枚举。RESULT_STATE/REMOTE_PHASE/OWNER_ACTIVE仍是唯一事实。

详细文字伪代码：next_pending_job从NEXT_PENDING_INDEX指向的冻结SEED_JOB_ORDER取下一项，校验仍PENDING/PENDING后返回并向前推进；如果遇已终结项只跳过一次，不回退。只有正式选择准备启动时推进，错误全局停止后不继续消费未发游标。

refresh_active_jobs每轮先取得现有ACTIVE_JOB_ORDER的局部快照，保留OWNER_ACTIVE=1的项并去掉已完整finalize且owner已清的项。create_managed_job在owner发布前把新job追加一次。刷新后压紧索引数组并按刷新后的长度计算占用，不能因Bash空洞漏项，也不能把OWNER_ACTIVE=0的陈旧索引长期计占位导致永久停发。会调用finalize/删索引的observe/probe/cleanup同样遍历局部快照；不新增延迟删除队列。若owner removal写出失败，原代码将OWNER_ACTIVE恢复1，该job继续留索引并全局停；如果REMOTE_UNKNOWN，则仍留索引、不允许补位。compile独立阶段最多额外1项，切到仿真前必须正常finalize清空。

全局占用数取有界活动索引长度，不维护第二份计数器。既有active_jobs对外过滤phase仍可保留原RPC语义；发射gate使用保守owner占用数，防止EXIT_CONFIRMED但稳定日志尚未完成就发新job。首版同一轮可暂时保守少发，不能超发。

### 5.5 现有高频服务与低频全表统计（修改）

抽象功能描述：让现有monitor、RC恢复、probe和owner文件持续覆盖所有活动job，同时把历史统计放到明确低频点。它们不改变远端状态判定条件。

observe_rc、probe_active_jobs、handle_monitor_triggers、write_owner_manifest在正常运行期改遍历活动索引；每个候选仍读取既有事实字段。stale owner audit发生启动前，其遗留owner列表仍按原全量检查；startup audit完成后再建立空活动索引，不能用当前新清单过滤历史owner。write_quarantine只遍历活动unknown候选即可，所有unknown仍原样保留。

peak_live从全部ACK/RC区间计算是结束或调试统计，清单模式移到最终收尾一次，避免每个ACK/RC排序17899条；peak_active用每轮活动视图观察。若首错需要提交阶段峰值，可在首错低频点重算。不能以此改变真实并发门槛。

### 5.6 `set_seed_state()`与`write_progress_records()`（修改，限制状态重复）

抽象功能描述：前者继续是最终结果唯一写入口，后者发布进度和结果投影。新增的只是可从既有状态重建的统计缓存，不建立第二套结果真相。

修改前文字伪代码：set_seed_state直接写RESULT_STATE和单seed状态文件；write_progress_records每次遍历全部JOB_ORDER统计并重写完整results/seed列表。

修改后文字伪代码：set_seed_state先取原RESULT_STATE，只有状态实际变化才从对应旧类别总计减1并给新类别加1，RESULT_STATE更新和seed state原子发布失败仍按原机制全局INFRA；终态仍可能因monitor由PASS转FAIL，因此不能只累加不扣减。全局仅六类结果计数缓存，初始化PENDING=N，任何重复调用不重复计；最终全表重算逐项与缓存一致后才发布summary。此缓存目的只为短progress O(1)，不直接作为campaign信用依据。

清单模式过程只写原每seed state、ACK/RC/finalized等事实及全局六类短progress，不建立dirty task集合、journal、per-task计数或新终态层，不周期物化17899行全表。完整全局results只在初始化（全部PENDING）、首错提交前和全局结束时写；task投影仅全局安全收尾一次生成。首错必须先生成含根因FAIL的全局results再写monitor_failure.committed，不能因节流略过。单cfg模式继续原实时results行为与旧列格式。

任务子表只是RESULT_STATE事实的最终输出投影，不是第二个调度者。最终全表一次按JOB_TASK归属生成179个task子表，不在每个task内部反复全扫17899job。若输出发布失败，沿用record_infra_failure/STOP_REQUESTED，不能出现根因记录不齐仍继续发新job。全局分类缓存仅由set_seed_state按旧新状态差值更新；状态文件原子发布失败必须进入STOP，不能只更新缓存掩盖持久状态失败。最终重算与缓存不符报告记录错误，不靠覆盖缓存伪造一致。

### 5.7 `handle_monitor_triggers()`与全局cleanup（修改）

抽象功能描述：接受任一task真实错误并全局冻结发射，完成稳定停机和全部task最终结果。它不在失败尚未收敛时恢复其他cfg。

修改前文字伪代码：读取trigger校验seed/token，标FAIL，写monitor_events、results、monitor_failure.committed，置STOP_REQUESTED，cleanup发送TERM/KILL并finalize。

修改后文字伪代码：相同验证后先从JOB_TASK取归属，把task_id/tc/ts/cfg写入事件；第一次接受错误时固化FIRST_ERROR_JOB，后到错误加入完整事件列表但不覆盖首错字段。完整发布根因FAIL、全局结果及commit标记后置全局stop。每个补发前以及ACK等待期间仍调用该函数，看到stop即结束补发。cleanup对全部活动索引使用原owner/token/PGID验证、TERM/PROBE/KILL、RC稳定窗口和日志分类；最后对所有任务发布结果，包括未发PENDING。全局首错不可只停当前cfg。

### 5.8 `finalize_exited_job()`与最终日志错误闭环（必要修改）

抽象功能描述：既有finalization在关闭本job责任之前，接收其最终错误并完成全局首错提交。此函数不递归触发其他job finalization，不因索引优化漏掉watcher未见的错误。

详细文字伪代码：沿原顺序停止watcher，稳定抓取完整最终日志，classify_seed_job，再调用maybe_publish_final_trigger补出最后错误。随后在OWNER_ACTIVE仍为1且job仍在ACTIVE时，同步调用handle_monitor_triggers（或精确消费该job等价入口）验证并提交最后trigger；该入口只写状态/根因/STOP，不递归finalize。仅最后trigger已被持久提交或已证明不存在时，才允许写finalized、发布owner removal并刷新/删除ACTIVE项。任何最后trigger/记录提交失败保留owner和索引，沿原infra/STOP处理。首错一旦置STOP，主循环不能先补后cfg再清理。handle_monitor_triggers内部调用的pool结果物化只能读取现有状态，不调用finalize/cleanup，避免本入口重入。

修改前文字伪代码：最终日志产生trigger，owner可先移除，原全JOB_ORDER扫描下一轮仍能读trigger。修改后文字伪代码：活动扫描无法再依赖已移除项，故在原责任结束前同步消费最后trigger；完成后才移交责任。此顺序解决final-only错误被索引删除漏检，不改变稳定日志或RC判断。

### 5.9 `check_pool_disk_budget()`（新增，仅周期采样）

抽象功能描述：在总池长期运行时限制新任务继续消耗即将耗尽的共享磁盘，同时允许已活动作业按原方式收尾。低空间关门不能伪装成UVM错误或自行删日志。

详细文字伪代码：首次填槽之前先取得可信可用bytes；之后每5秒读取SIM及OUTPUT各自文件系统的可用空间（同挂载可去重），以较小值缓存。低于本campaign50GiB门槛，或df/stat查询失败、空值、非法bytes，均永久关闭本轮补发并记录DISK_LOW/SPACE_QUERY_FAILED；不得把失败空值当门槛未启用继续运行。后续主循环只继续monitor/observe/probe/finalize，不启动新job。全部活动owner安全终结后直接退出主循环并统一最终物化，保留未发PENDING且返回非零，外层标PAUSED_INFRA；退出不能再要求pending为空，避免永久空转。期间若活动job真UVM错误/unknown，原全局STOP优先，按原联停清理。

不得把磁盘“禁止补位”与STOP_REQUESTED混同，一检测阈值就TERM全部已运行job。首版不支持空间回升后自动恢复发射，统一经过新恢复计划。第11章仅允许用户已有PASS清理授权范围内经新mode独立审核的精确过程文件删除；未审清理不得绕过本门槛。单cfg默认行为保持，新增磁盘门槛若提供为公共CLI必须有默认关闭和明确范围；本campaign显式50。

## 6. 外层campaign最小适配

另建临时全局池恢复器/全新plan与mode，不原地覆盖当前after036capture恢复器。继续复用历史2800认证，原036失败seed1197866210保留为已知RTL阻塞且不计信用；原待执行集合及021阻塞100全部保留、日志保护和source/compile/review门禁。

`build_pool_input()`抽象职责：将已审剩余组转换为清单，保持每组原tc/ts/cfg/plusargs/请求规模和seed顺序；一次调用现有controller，不每组产生子controller。

详细文字伪代码：读取旧manifest逐组比对config及原seed，生成JSON任务，冻结JSON及cfg摘要；把全局jobs设为审定20或50；调用controller后持续监控直到全局稳定发布结果。无真实最终manifest、review或fresh compile链拒绝执行。

`consume_pool_results()`抽象职责：认证全局稳定终态并把每个合法PASS seed准确计入原campaign和对应CSV，不以某task先后完成作为提交顺序。

详细文字伪代码：先检查全局controller已退出、所有远端owner已收敛、unknown0/产物未变/记录无故障；按job_tasks核对全部原seed唯一且任务配置一致。每seed只有完整PASS最终日志（或第11章经审核真实PASS证书及逐项receipt）、RC0、EXIT_CONFIRMED且UVM0才加入新信用集合，与历史/条件信用去重。全局rc1下仍可计其他task已完整PASS或本task稳定子PASS，但campaign状态保持PAUSED_ANALYSIS或PAUSED_INFRA。未发PENDING和ABORTED原seed保留以后原样恢复，不伪造每task controller.rc0。外层只在全局停止/结束时一次归账，避免为了实时信用新增状态文件竞态；运行中短progress可显示controller报告但不写已认证信用。

同一额外邻接seed若还属于待跑campaign（例如036原ABORTED专项），默认邻接不计信用且正式回归仍跑一次；若主端要提前计入，则必须正式从待跑清单减去并经集合审核，不能动态双计。

## 7. 并发档位与首轮资源合同

沿用前一资源快照：256逻辑CPU、available约702GiB、用户NFS约267GiB，常见VCS许可证余量足够尝试50。第一版默认20且允许显式50；正式运行前重新采样，不承诺快照资源预留。50必须通过混合短/慢cfg的ACK至RC区间验证peak_live≤50，观察RSS/IO/磁盘，不只看本地launcher数。

主仿真依然无波形、UVM_LOW、monitor/record，原固定场景保留实际规模。默认全日志保留；第11章独立受审合同是新mode严格PASS过程文件清理的唯一例外。低空间按5.9安全停止新发。50不改变请求数量或随机分布，也不能绕过根因专项与最终review。

## 8. 文件和实现顺序

1. 新增`scripts/prepare_eda_task_manifest.py`和前处理纯软件测试；先实现严格JSON到规范TSV/文件，不涉及SSH。
2. 修改`run_eda_regression.sh`输入/冻结及JOB_TASK参数选择；单cfg旧测试全部通过。
3. 增pending游标和活动索引；修改高频service遍历边界、进度发布和低频peak统计，复用原协议。
4. 补task归属/全局首错/稳定收尾/磁盘补发gate，完成fake fixture全局池测试。
5. 更新脚本使用说明和执行规则，新增独立soft/framework CSV条目；不改RM/UVM功能代码。
6. 新建临时全局池campaign恢复器和独立清单，完成原20800集合/信用/参数审核。
7. 新source/fresh compile、20少量混合真实smoke、50混合smoke；全部通过并独立review后才恢复剩余原seed大回归。

因为run_eda_regression.sh属于source_digest文件，改脚本即改变当前完整输入摘要。036 retest2 和 debug 均已稳定退出，邻接因已知 RTL 阻塞未执行并明确保留；必须确认无活动仿真后再改冻结源码；后续即使SV未变仍按新完整输入形成fresh compile/审核证据链。

## 9. 具有判定条件的测试清单

| 自测 | 必须观察到的结果 |
|---|---|
| JSON结构/重复key/bool seed/重复seed/越界/未知字段 | rc2，零远端entry调用，所有任务未启动 |
| 同名cfg不同plus_file、每task override | 各job trace的hash/effective参数正确且彼此不串 |
| 单cfg兼容 | 现有plus_file/fcov/identity_race/runtime优先级全部通过，旧文件列保持 |
| 全局limit2，A前两长短混合、B后续 | A尾任务仍活动时B开始，ACK/RC全局peak≤2 |
| limit20/50 fake压力 | 任意时刻LAUNCHING/owner数不超limit，不按task叠加 |
| 错误在A，B已活动，C待发 | 首错记录包含A身份，commit早于全局TERM；B稳定PASS或ABORTED，C未发PENDING |
| 两job同时错误 | 两FAIL都保留，FIRST_ERROR_JOB不被覆盖，不声称物理绝对最早 |
| RC迟到/缺失/错误token/PGID/ACK迟到 | 原identity_race分类及隔离完全保留；unknown不当空位 |
| SSH前owner发布顺序 | SSH前ACTIVE已含job，持久owner清单含相同job/token；写失败保留索引并全局INFRA |
| final-only错误 | watcher未见而最终日志含UVM_FATAL；owner移除前根因commit，commit早于全局TERM，后task未发保持PENDING |
| finalized或owner文件发布失败 | 全局INFRA，不提前释放slot继续补任务 |
| 重复set_seed_state和PASS转FAIL | 六类缓存与最终重算一致，无重复信用 |
| 179task/17899job性能 | 每轮monitor/RC/probe候选≤50；pending每项最多访问一次；无dirty/journal/每task计数；task最终投影一次；不每launch重写17899行 |
| task路径与TSV边界 | `.`/`..`、规范task路径逃逸及tab/newline/CR在SSH前拒绝 |
| 磁盘跌破50GiB/查询失败 | SIM/OUTPUT不同挂载取较小值，首次填槽有效；禁止新发、活动自然结束后非零且不因pending空转，原seed保留 |
| 新mode PASS清理合同 | 仅受审三类严格PASS过程文件；失败/联停/专项/FSDB/活动/symlink/跨mode拒绝；缺receipt不能计信用 |
| 全局rc1但他task全部PASS | 认证后信用准确计入，parent_rc1保留，campaign仍暂停 |
| 真实混合20再50 | 参数/原规模不变，cfg时间区间重叠，真实peak受限，日志完整、unknown0 |

mock测试复用现有fake_remote_entry和fake_ssh；新增测试不直连EDA。真实仿真只能由主端按规则启动。本轮未写临时原型，因为规则与状态落点已足够明确，避免原型产生第二套实现供错误复用。

## 10. 验收、review与风险

可coding验收条件：独立review无必须修改项；所有函数抽象职责/状态来源明确；单cfg兼容、全局池控制、参数隔离、错误联停、原seed信用及扫描边界均有测试判定。coding后要有完整implementation review、脚本自测和真实20/50证据，不能仅凭本plan称任务完成。

主要风险：Bash多维参数需要固定数组/文本引用而非临时改全局；新统计缓存必须支持已终态被monitor升级FAIL；first-error写出失败不能继续发射；长清单进度节流不得影响首错commit顺序；磁盘禁止补发必须不触发全局误TERM。均由上表针对测试约束，不新增泛化状态机或自愈机制。

## 11. 新mode严格PASS过程文件清理合同

本章吸收经独立审查闭环的清理补充。PASS证书、receipt、保护集含义见第1章；清理仅生成证据和删除受审过程文件，不运行EDA、不发送信号、不产生信用。新增专项安全helper暂名`prepare/apply_pass_cleanup`，独立代码落点由正式coding plan明确；不能复用旧helper放宽前缀直接删除。

### 11.1 存储前提与授权边界

036约1091UID已有约26MiB raw，10000访问可能数百MiB且多副本；17899seed可能超过当前约268GiB可用空间。这里只表达容量风险，需用实际混合smoke测得每seed大小核预算，不能把线性外推当实测峰值。

旧恢复器keep_all_pass_logs、旧release/helper/receipt继续原样有效。新pool mode可在用户已有“严格PASS仅保留结果、删除过程文件”的授权范围内，采用独立的新清理合同；每批实际清单必须先由subagent审核。不能把旧after_disk helper直接用于新mode，不能加一个绕过旧keep_all的字段私自删除。

默认保留；若空间预算无法覆盖长回归，需在正式启动大池前完成本合同及小批验收，或扩容。审核/清理跟不上时，磁盘门槛只关闭补发、现有活动自然收尾，不自行删文件。

### 11.2 证书与候选生成

抽象功能描述：`prepare_pass_cleanup_manifest()`在低频批次边界，为安全退出且finalized的PASS保存证据，产出精确文件清单。它不改变原结果状态或controller生命周期。

```text
只选RESULT=PASS、EXIT_CONFIRMED、rc0、UVM0、finalized有效且owner已移除的job
读取完整final日志，验证TEST_PASS/$finish及明确ERROR/FATAL=0、必要结束检查
删除前保存每seed证书：task/seed/job/token/PGID，ACK/RC/finalized摘要，
  cfg/effective/input/source/simv SHA，完整final SHA/size，必要结束检查/统计原文
保留config/effective/user/seeds、summary/results/state、ACK/RC/finalized和monitor事实
候选仅三类本新mode具体普通文件：raw、status final、launcher
记录canonical path/inode/size/mtime/hash及对应PASS证书，禁止目录glob
排除所有历史FAIL/ABORTED保护seed或路径、所有专项seed/目录、FSDB、活动及失败现场
原子冻结清单和SHA，交独立subagent审核，不能自行执行
```

中文文字伪代码：候选只来自实际通过且完整结果已持久化的job，不把FAIL、ABORTED、INFRA、INCOMPLETE、PENDING或REMOTE_UNKNOWN包装成可删。证书和必要结束检查在文件存在时生成并验证，不能删后靠summary补造。全局错误时立即停止新清理批，保留本次所有活动、失败和未审核现场；此前已合规删除的严格PASS仍由其证书与receipt审计。

### 11.3 经审清单执行

抽象功能描述：`apply_reviewed_pass_cleanup_manifest()`仅在新mode绑定的独立审核通过后删除清单文件，逐项保存receipt。它不能扩大候选范围、删除目录或更新campaign信用。

```text
验证manifest/helper/review/release SHA与新mode、source、pool清单绑定
每项重查普通文件且非symlink、路径限定、inode/size/mtime/hash完全相等
重查job仍严格PASS/finalized/owner不活跃、不在保护集合
若全局STOP/新FAIL/未知owner出现，停止尚未开始的删除，原联停优先
只unlink受审的三类具体文件；记录原hash/时间/证书引用
完整或部分receipt明确发布；中途失败不声称全清理
```

中文文字伪代码：helper没有通用rmtree、自动补清单或未审路径入口。任何身份变化立即拒绝；部分执行保留逐项凭据，可重查但不根据文件缺失推定成功。对非清单文件、状态、首错、ACK/RC和FSDB全部保持。每批以收敛task或有限PASS数量组成，controller不因等待清理review而改变job PASS判断；磁盘低时仍按既定关门规则停止补发。

### 11.4 结果认证与验收

pool validator在final仍存在时读完整原文；若正式receipt已删除，则必须同时验证PASS证书、原文件hash、独立受审manifest、逐项receipt及保留的ACK/RC/state/config一致性。未在receipt中的日志缺失属于INFRA/待审，不能泛化fallback。证书是原真实final的长期证明，不是跳过RM/checker的开关。

软件验收必须覆盖：三类严格PASS限定；FAIL/ABORTED/专项/FSDB/活动/symlink/跨mode拒绝；文件变化拒绝；全局错误后不新增删除；部分receipt不冒充全清理；无receipt的缺日志不能计信用。真实小批先校验删除前后seed/config/source/产物/结束检查/信用一致，再用于长回归。

新清理helper源码和每批确切manifest都需独立review。当前补充仅定义方案，未签清理许可、未删除任何文件。

## 12. 与初步 plan 差异说明

修改目的：相对第一轮草案及独立审查R1–R4，补齐活动索引与owner发布、final-only错误提交、输入路径/磁盘失败及新mode存储合同；同时采用最小状态建议，避免额外多task状态机和实时投影层。

修改前逻辑行为：新增ACTIVE但只要求其早于SSH，可能晚于只扫ACTIVE的owner发布；最终日志补trigger后可能先删ACTIVE，下一轮漏检错误。task名字未显式排除`.`/`..`，磁盘只读SIM且未明确查询失败/首次填槽/活动归零退出。过程维护dirty task定期投影和可选60秒全表快照，清理合同未并入主plan。

修改后逻辑行为：先填OWNER_ACTIVE和身份，再加入ACTIVE，再成功发布LAUNCHING owner，之后才SSH；finalization在责任仍有效时同步消费最终trigger，提交根因后才允许owner移除。task路径严格位于固定根且拒绝控制字符；首次填槽前及周期读取SIM/OUTPUT较小空间，查询失败永久关本轮补发，活动归零即退出。过程只短progress与原逐seed事实；首错/最终物化全局，task最终投影一次；只保留全局六类单点可重建计数，无dirty/journal/每task计数。新mode严格PASS先证书与确切清单独立review，再限定raw/final/launcher三类删除并逐项receipt；旧keep_all/历史失败/专项/FSDB保护不变。

涉及helper：create_managed_job、refresh_active_jobs、高频服务、set_seed_state、write_progress_records、handle_monitor_triggers、finalize_exited_job、check_pool_disk_budget及第11章cleanup/helper均在正文先给抽象职责，再展开详细文字伪代码；新输入转换器只做结构前处理。功能仍为单controller、全局20或50、空位补后cfg和首错全停；不新增UVM plus/cfg，不改DUT/RM或远端协议。

本正式版本已获用户明确 coding 授权。每批实际清理仍需要精确清单独立审核；真实回归仍受编译、专项、记录和原 seed 事实门禁约束。


## 执行中补充/修正（IMPLEMENTATION_DELTA）

[IMPLEMENTATION_DELTA] 2026-11-26：最终结果投影独立为 `scripts/project_eda_task_results.py`，仅在全局收尾读取一次总表，写各任务原七列结果及父批次状态；失败沿记录基础设施错误处理。没有新增调度者。

[IMPLEMENTATION_DELTA] 最终日志分类将逐条错误数与 ERROR/FATAL 摘要总数取较大值，使 watcher 关闭后才出现的摘要错误仍在 owner 有效时触发全局提交；既有单配置也获得同一修正。错误阈值不变。

[IMPLEMENTATION_DELTA] 清理落点为 `scripts/eda_pass_cleanup.py`，提供 prepare/apply/verify。首版只接受整批稳定 PASS 且取得同一 mode 排他锁，采用有限批次收尾后审核清理；不会在活动 controller 中删除日志。清单、release 及审核摘要对同一内容绑定；锁内重新核验 release/source/simv；raw 与 final 大小、SHA 必须相同；任务清单、seed、cfg、effective 参数和 ACK/RC 均相互核验。

[IMPLEMENTATION_DELTA] 删除采用同目录私有隔离后再核对原 inode/size/mtime/SHA，发现替换文件保留并尽量恢复，禁止覆盖新原路径。只删除已审核三个具体文件，保留逐项 receipt；中途错误不能宣称 COMPLETE，不自动续删。

[IMPLEMENTATION_DELTA] 当前 `memblock_dispatch_real_smoke_vseq` 的 end_test_check 成功不输出独立 END_CHECK 文本，但其返回后必定输出 UVM_LOW 的 `real dispatch smoke virtual sequence completed`。清理证书以该真实成功标记、TEST_PASS、finish 和 UVM0 联合认证；显式 END_CHECK 场景必须逐项明确 PASS。不能臆造 DUT 日志中不存在的字段，也不为清理改变 SV。其它没有明确成功证据的 sequence 保留全部日志。

[IMPLEMENTATION_DELTA] apply 前验证当前源码和 simv 与 release 一致；历史 verify 验证受审 source 清单及证书、receipt、保留事实，允许后续合法 coding/重新编译，不把后来工作区变化误认为过去证书失效。helper 自身版本仍需匹配受审版本。

早期阶段记录（已被下文最终验证覆盖，不代表当前状态）：调度与输入软件专项九项通过，JSON 校验九项通过，清理专项十四项通过；当时真实20专项正在运行，真实50、恢复消费者和最终归档尚未完成。各精确删除清单仍需独立审核，不因 helper 通过自动获准。


[IMPLEMENTATION_DELTA] 2026-11-26 清理第三轮：summary PASS但存在任意monitor trigger也拒绝；context把原config sim_dir及run_identity与release联合绑定，不能拷贝SIM换空锁。新增inactive()在持锁及每项删除前重查owner/owners/quarantine，中途新责任只形成部分receipt。必须有首个seed前的原运行身份，缺身份的旧20/50专项日志保留，禁止事后补证。

[IMPLEMENTATION_DELTA] 新增freeze_eda_run_identity.py，当前9项软件检查，验证外层提供的完整source清单和可执行simv/fingerprint，冻结原字节source副本及身份。跨EDA/本地NFS节点设备号不同，仅忽略跨节点st_dev比较，inode/size/mtime/ctime/hash仍检查。该身份不自动证明编译来源，外层fresh compile仍须独立绑定。

[IMPLEMENTATION_DELTA] runner source-manifest已从候选实际集成，并完成带身份fresh compile的2/2真实专项。仅task模式可选--source-manifest；持mode锁且seed前冻结，config保存sim_dir/source_manifest/run_identity_sha256；冻结或发布失败不得发seed。旧无身份软件专项及单配置路径继续保留，不能因此准许其日志清理。

当前新增软件覆盖50项：输入9、池12、清理20、身份9。真实20为25/25 PASS、peak_live20；真实50为55/55 PASS、peak_live50；带身份2/2 PASS。此阶段的正式恢复消费者复核尚未完成（最新结论见下文）；常规小批受审清理及最终归档仍未完成。


[IMPLEMENTATION_DELTA] 首错commit发布失败时unset对应TRIGGER_HANDLED，finalization必须重试持久提交；重试仍失败不允许释放owner或补发下一job，commit_publish注入通过。source helper新增原字符串canonical校验，拒绝重复分隔/点目录被Path规范化隐藏。最新证据pool_tests_run7.log为12场景、pool_identity_freeze_maincheck3.log为9项。

[IMPLEMENTATION_DELTA] 带身份集成批次fresh compile并冻结2718项source（含权威RTL），2/2 PASS；cleanup prepare成功但专项日志全保留，未执行真实清理。早期阶段记录：当时临时恢复消费者非smoke结束标记及job_tasks核验仍在补齐，双节点clock误判修复不等于最终独立review已通过；正式剩余回归未开始。


[IMPLEMENTATION_DELTA] 旧runtime_parameter_priority专项确认存在HEAD基线问题：未修改HEAD测试把输入cfg目录与output目录设为同一路径，runner按空目录合同直接拒绝；仅在临时副本拆分目录后，当前runner与HEAD runner均报 `runner default masked cfg verbosity`。这是既有失败，不是本轮池修改引入；本轮不顺带修改生产参数优先级，旧单cfg默认语义保持。临时测试改动已撤回，原test git diff为零。证据为pool_legacy_runtime_final.log、pool_legacy_runtime_head_baseline_20261126.log、pool_legacy_runtime_corrected_20261126.log。plus_file 49cfg、fcov和identity专项已经通过；不能把runtime项写PASS，风险继续明确保留。

[IMPLEMENTATION_DELTA] 早期阶段记录（已被下文最新验证覆盖）：临时恢复consumer数据自测当时239项通过、failures/errors0、无EDA或删除；证据C/consumer_data_selftest_20261126_1795686126569259624/selftest_report.json。当时固定场景结束标记及job_tasks补齐正在独立review；这是临时恢复器测试，不并入仓库50项软件CSV，也不表示正式回归已恢复。source/runner最后复核pool_final_retry_review_20261126.md现已完成，无code blocker，P2重试闭环；该结论不替代consumer独立review或真实普通小批清理验收。


[IMPLEMENTATION_DELTA] 最新受限执行状态：临时consumer最终242项软件自测PASS、errors/failures0，179组/106种ts的纯数据合同覆盖，独立review已通过并关闭两个blocker。完整最终答复位于E/pool_consumer_final_independent_review_20261126.md，详细过程保存在同名.log；不重造被codex -o最终答复覆盖的详细报告。90种ts仍无可读合法历史PASS样本，只具源码和纯数据证据，第一次真实运行必须保留日志，不能视为179组RTL通过。仓库soft CSV保持50项。

[IMPLEMENTATION_DELTA] 临时外层执行器18项软件自测、独立review仅放行显式--execute --max-batches 1，未放行默认144批自动执行。TERM转交/等待、Popen后进程记录失败可能丢失等待责任、可消费rc1统一PAUSED_ANALYSIS的分类偏差仍是已知非阻断边界；首批失败不自动跨失败恢复，基础设施暂停由主端依真实父结果标PAUSED_INFRA。详细范围见E/pool_executor_independent_review_detailed_snapshot_20261126.md。首批正常结束也仅PAUSED_BATCH_LIMIT，不是campaign COMPLETE。

[IMPLEMENTATION_DELTA] 已真实启动C/global_pool_execution_20261126_release1的001批，125seed=036剩99+037前26，总50并发。首批fresh compile已PASS，权威RTL显式绑定，正在填池/仿真；尚无仿真PASS结论，主端持续监控。仅首批获准，不自动进入002。生产source2718项与integrated freshcompile清单SHA完全一致f67b830a156beabd4cb08043b48ae792e3b246e332355c53de8f4b9145359c15。

[IMPLEMENTATION_DELTA] 全179task/17899seed输入dry-run rc0，45.277秒、零EDA；证据E/pool_full179_17899_dryrun_result_20261126.json。只证明全规模输入准备可用，不替代真实运行或每轮服务复杂度实测。真实清理尚未apply，专项和首次无历史样本场景日志全部保护。

[IMPLEMENTATION_DELTA] 非阻断P3：085–088请求说明中的“总表10010/10012/10016/10025”实为普通slots数量，完整总表还应加末尾CHECK_STORE一项，即10011/10013/10017/10026。本轮仅登记显示口径问题，不修改冻结manifest/参数/CSV，不改变原场景规模，后续由主端统一修正显示。


[IMPLEMENTATION_DELTA] 2026-11-26 首批正式恢复已稳定退出：release1原001批125seed，50总并发、peak_live50；结果1FAIL、49ABORTED、75PENDING、0PASS，unknown0、record0、simv_changed0，首错提交早于TERM。seed1086505115原参数带波形复现同一81649.900ns地址错误；主端及A路原FSDB复核指向W47已知NC回流覆盖，第二独立分类尚待完成。累计仍2800/20800；001全部125seed保留，尚未执行002，未删任何本次日志。

[IMPLEMENTATION_DELTA] 临时外层恢复器增加冻结连续批次窗口：`selected_window()`只负责验证原批次范围并返回原ID；默认first=1/count=1，拒绝越界而非截断。`project_release()`只把原144批投影到新release，首个实际选中批fresh compile；prepare保存selection，check重建同一预期投影，execute的窗口必须完全相等。原清单、task字节、cfg、seed和consumer保持原合同。release2只准备原002单批125seed（037剩74、038前51），运行前仍需新实现独立review。001125仍属于未授信原集合，不能将ABORTED/PENDING自动算已知RTL阻塞。

[IMPLEMENTATION_DELTA] `run_controller()`抽象职责是承担从Popen成功到真实退出的等待责任；修改前记录写失败或外层TERM可能提前结束等待，修改后临时捕获INT/TERM、记停止请求并向真实controller转交一次、继续wait；启动记录失败也先请求停止并wait，再返回原记录错误。execute先保存真实rc，记录错误走INFRA；rc0但收到停止仍阻止后批。rc1在已认证父事实出现INFRA/incomplete或dispatch_closed时分类PAUSED_INFRA，否则PAUSED_ANALYSIS。正常窗口用尽只表示PAUSED_BATCH_LIMIT，不推断campaign完成或RTL类别。26项软件自测通过，含真实本地子进程；尚无该新窗口真实仿真结果。


[IMPLEMENTATION_DELTA] 2026-11-26 两路独立原FSDB核查及主端复核均确认seed1086505115属于W47既有NC地址覆盖根因；稳定现场和十项B路断言已补原W47章节，未建重复缺陷。原001记录STOPPED_RTL_CONFIRMED，全部125原seed保持未授信。

[IMPLEMENTATION_DELTA] 临时执行器第一轮恢复源码review发现B1：run_controller返回字典早于finally恢复handler，恢复期间的停止事实可能遗漏；release2未启动并保留旧绑定，不能直接使用。已将stop_guard提升至整个execute_release，覆盖controller退出、认证、记账及下一批准备；每批准备前和Popen前查询同一停止事实。run_controller只负责当前真实进程一次转交与wait，复用release门禁；独立调用则自身建立门禁，返回结果在恢复后构造。execute_release_guarded只返回待发布参数，外层恢复处理器后再核最后stop并发布唯一结果，避免在恢复边界先冻结正常终态。29项软件测试PASS，新增consumer期间TERM、下一批source期间INT、局部恢复边界TERM；reviewer边界复现经修正为PAUSED_BY_USER。该修正正在独立复审。release3冻结first2/max1且尚未启动，不代表真实002通过。


[IMPLEMENTATION_DELTA] 2026-11-26 局部复审确认B1已关闭，另发现B2：公布process之后才清forwarded，信号交接可重复转交。仅把forwarded=False放到process公布前，保持公布后补转交；新增公布边界测试，30项软件自测PASS。release3不启动且保留旧绑定，新release4仍限定first2/max1，等待B2独立局部复核。该顺序保证信号handler一旦看到新process，其已置True的转交事实不会再被主流程清掉。


[IMPLEMENTATION_DELTA] B2独立局部复审通过，报告为 `/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124/pool_recovery_b2_review_20261126.md`；六项真实本地子进程INT/TERM交接均一次转交并wait。仅放行release4 first2/max1原002125seed。已启动fresh compile，未产生本批PASS信用；总计仍2800/20800，001125全部保留，原101known blocked不变。资源复核256核、available约795GiB、盘约212GiB，VCSRuntime_Net1024/19在用；50总并发、min-free50、monitor/record/error-limit1，无波形、UVM_LOW。旧release2/3未启动且不改绑定。


[IMPLEMENTATION_DELTA] 2026-11-26 原002受限窗口已完成：release4父controller rc0、125/125 PASS，peak_active/peak_live均50，FAIL/INFRA/incomplete/ABORTED/PENDING/unknown/record/simv_changed全部0；外层真实wait后consumer认证125项COMPLETE，执行器rc0并以PAUSED_BATCH_LIMIT收尾，未启动003。03774、03851原seed已认证，ACK/RC证明两配置确实重叠。累计2925/20800，仍17774原pending及101原阻塞未获PASS；原001125仍完整包含在remaining，含新确认W47失败，不丢ABORTED/PENDING。正式campaign状态PAUSED_ANALYSIS，受审窗口已用尽；后续跨release累计信用、下个窗口和长期PASS清理认证仍需完成，不能把单窗口rc0称全量COMPLETE。证据为 `/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124/pool_release4_final_acceptance_20261126.json` 与 `pool_release4_cross_cfg_overlap_20261126.json`。本轮没有apply新清理，没有归档plan或git提交；计划仍undo，保持未完成验收边界。


[IMPLEMENTATION_DELTA] 原002受审严格PASS清理完成：独立审核125证书/375具体raw、final、launcher，共61171977321bytes；apply rc0，receipt377行包含HEADER+375DELETED+COMPLETE，原helper.verify返回COMPLETE375/375。审核与凭据为E/pool_release4_cleanup_review_20261126.json、pool_release4_cleanup_receipt_20261126.jsonl、pool_release4_cleanup_verify_20261126.json。回收约56.97GiB，全部保留协议/config/results/证书和001失败/专项/FSDB。没有从receipt新增PASS。

[IMPLEMENTATION_DELTA] 临时跨release继承已按单前驱、平铺来源和I/N分离实现；新PASS仍完整日志一次认证，Reader记录实际读字节SHA，ledger成功落盘后才接受内存信用。349项交付软件检查为阶段证据；独立外审另跑107项并指出实际旧release1缺selection，fixture未保留旧形状。主端仅新增verify_deferred_failure，固定原release1路径及原execution/start/manifest/consumer SHA核对001零信用、原pending/blocked/任务不变；旧文件不改，不泛化容忍缺字段。5项真实旧形状与负例PASS，实际清理后verify_inherited_credit已PASS125、frontier2，兼容独立信用审核SHA540026f1dccff0db3bb5b93612be4ff3935daf8ea29043132dee63667575e06e。该补修仍在独立局部review；只准备first3/max1，不自动批准多窗口或尾批收敛。


[IMPLEMENTATION_DELTA] 2026-11-26 release5原003已完成125/125 PASS，父controller及外层真实wait均rc0，peak_active/peak_live50，全部非PASS/unknown/record/simv_changed计数0；consumer以完整日志认证并冻结evidence_binding，ledger持久接受I125/N125，总3050/20800。原038累计100/100、039为76/100；remaining原pending17649、blocked101，原001125完整保留未授信。受限窗口以PAUSED_BATCH_LIMIT收尾，不表示campaign完成；主端接受E/pool_release5_final_acceptance_20261126.json。后续来源审核、连续有限窗口review及本批精确清理清单仍独立处理，未修改RTL或checker，plan继续undo。


[IMPLEMENTATION_DELTA] 最终冻结SHA的独立长链12项及执行器47项软件测试全部通过，E/pool_chain_final_independent_review_20261126.md未发现first4/max2窗口代码blocker。放行仍以原003真实收尾及独立来源审核为前置，004 fresh compile、005须同source/simv/fingerprint且004完整成功；不将59方法加总到生产50项重复计数，不批准全144批或自动清理。新增恢复软件CSV逐方法登记77项，长链最终SHA整套独立PASS已更新。


[IMPLEMENTATION_DELTA] 原003新增125来源已独立审核：E/pool_release5_credit_review_20261126.json SHA6e29581b94a99e5f961cd7a2db2c474762a8a5b2ee228bdcbef352023318c050，核125完整final字节与首次consumer的646项evidence_binding一致，复用原002严格receipt；该审核不重新授信，原003cleanup=null、日志仍在。E/pool_release5_cross_cfg_overlap_20261126.json以125份ACK/RC确认两cfg真实交叉且peak50。本批清理manifest已有125证书/375候选共42612282662bytes，独立审查仍进行；首轮审核脚本误要求TEST CASE PASSED而实际TEST_PASS被原合同接受，仅审核脚本修正重跑，生产helper/manifest未修改且尚未删除。后续若清理，必须另建兼容来源审核，不改本原审核。


[IMPLEMENTATION_DELTA] 2026-11-27 功能最终验收：独立报告E/pool_final_plan_acceptance_review_20261126.md确认生产代码无blocker，功能归档无需等20800seed全部结束，也无需扩大范围将临时campaign脚本repo化。主端已刷新usage/execution及implementation review中呈当前式的旧待办。release4真实清理375/375已验证；release5第二次清理仍以实际receipt/verify及新增兼容来源审核为后继门禁，不由功能验收替代。全局池功能可以按执行规则归档和分离本地提交；campaign3050/20800、原001125与blocked101及旧runtime基线验证风险保留。

[IMPLEMENTATION_DELTA] 2026-11-27 功能提交0951c661d3已获独立提交范围复核：恰好17项目标，无SV/RM/cancel混入。release5 apply真实rc0，receipt377帧、375DELETED及COMPLETE，固定verify为COMPLETE375/375；空间约202GiB。新清理兼容信用审核SHA4a0e0e4ca2c9aee7a81a51686193b1fb5d43f62dd660f6cae1711392be5ba3eb通过，原002记录及原003非cleanup字段不变，累计仍3050。主端已接受并prepare/启动release6 first4/max2；004 fresh compile通过，正在发射原seed，005须004完整认证后才运行。此为后续回归进度，不改变功能归档或全campaign未完成边界。


后续回归收尾（2026-11-27）：release6原004父controller及外层真实wait均rc1；87 PASS、1 FAIL、37 ABORTED、0 PENDING，unknown/record_infra/simv_changed均0，首错提交早于TERM且owner已收敛。consumer完整认证87并持久ledger后，campaign累计3137/20800，未完成17663（其中既有blocked101）；原039累计100/100、041为63/100，042首seed1657842922异常地址不一致。005未启动，失败及联停现场全部保留，当前PAUSED_ANALYSIS。E/pool_release6_final_acceptance_20261127.json为主端收尾核验；独立debug使用原cfg/seed/业务plus/10000请求/UVM_LOW，仅增加波形和独立mode，尚未确认责任，不修改RTL或checker。


新RTL确认收尾（2026-11-27）：两路独立原FSDB review（global_pool_code_review不可变快照与独立codex exec B，脚本/导出不同）及主端第三路NPI一致确认cacheable fast replay异常VA丢失，区别于W47 NC入口。已登记AI_DOC/buglist/rtl/v2/rtl_buglist_2026-W48_20261123.md；最终状态STOPPED_RTL_CONFIRMED，累计3137/20800不变，005及后续未启动。原FAIL/ABORTED/专项/FSDB全部保留，RTL与checker未修改；E/pool042_final_classification_acceptance_20261127.json绑定三路证据。此前PAUSED_ANALYSIS为历史分析阶段。
