# memblock 回归认证时钟域最小修复实现 Review（2026-11-27）

## 1. 术语与抽象功能说明

| 英文术语 | 本文中的中文含义 | 对应代码对象或落点 | 场景示例 |
|---|---|---|---|
| consumer | 仿真结束后认证逐 seed 原始证据的消费者 | C/consume_global_pool_campaign_20261126.py | 日志 PASS 仍须认证后才能归账 |
| local frozen / frozen_epoch_ns | 控制节点冻结进程取得的时间，须为严格正整数 | run_identity.json；consume_locked/context | frozen 比远端 ACK 大600秒仍可合法 |
| ACK / RC | 远端同一作业的启动确认帧／退出结果帧 | status/seed_*.ack、*.rc | ACK=100、RC=100接受；RC=99拒绝 |
| NFS / mtime | 共享文件系统／文件修改时间，形成独立时间域 | identity.stat().st_mtime_ns、ACK mtime | identity=100、ACK=100接受；identity=101拒绝 |
| run_id / token / seed | 父运行标识／逐作业身份／随机种子 | config、summary、ACK/RC | consumer 拒绝其他父运行的 token |
| PID / PGID / SID | 进程号／进程组号／会话号 | ACK pid、pgid、sid | ACK 中三个值须为同一独立进程组 |
| SHA / source manifest / simv / fingerprint | 内容摘要／冻结源码清单／仿真产物／编译指纹 | config、run_identity、run_source_manifest | 原config绑定原身份完整字节SHA |
| helper / context / facts | 清理辅助程序／来源上下文核验／PASS事实收集 | eda_pass_cleanup.py | prepare先确认来源，再收集证书及候选文件 |
| Reader / finish | 稳定读取器／收尾再核验 | consumer.Reader | 读取后summary改变必须拒绝 |
| owner / quarantine / mode lock | 活动作业责任／未收敛责任记录／同模式互斥锁 | sim/.eda_regression/locks | 锁忙或owner未收敛不能认证 |
| fixture / subTest | 本轮人工测试目录／可单独判定的参数子场景 | ~/.tmp 下新目录；unittest | 0、负数、布尔等冻结值分别拒绝 |
| prepare / apply / verify / receipt | 生成清单／执行已审清单／核验凭据／逐项删除凭据 | helper各入口 | 本轮apply仅由单测操作自己的人工fixture |
| credit / campaign | 已认证信用／跨批回归整体 | C下历史账目 | 本轮软件通过不增加旧专项或普通名额 |
| AST / strict int | 语法树／类型必须恰为整数 | minimal_diff_check.json；type(x) is int | True虽可当1运算，仍须拒绝 |
| fresh compile | 按新来源重新编译并绑定产物 | 后续新批次的独立编译记录 | helper变更后新批次不能沿用旧source声明 |
| PAUSED_CERTIFICATION | 旧专项等待独立认证的状态 | 本次交接结论 | 原seed实际PASS事实保留，尚未正式授信 |

路径：W=`/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/.codex_memblock_rm_shared_context_20261124`；C=`/nfs/home/lixiangrui/.tmp/basic_campaign_20261124`；E=`/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124`；本轮审计目录 A=`/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124/pool047_clock_implementation_20261127_1795776228910134734`。旧专项P=`C/pool047_postfix_seed1429780015_20261127_retry2`（C按前述绝对路径展开）。后文 W/C/E/A 前缀按此展开。

抽象功能说明：本次修复为结束阶段的证据认证恢复正确的时钟域边界。输入仍是原身份、原config、逐seed协议和真实日志；对外结果仍是通过或拒绝。认证函数不生成DUT激励，不在本轮归账，也不为真实文件签发清理许可。

## 2. 结论、授权与范围

实现已完成，软件回归通过；**待主端独立实现review**。旧专项保持 **PAUSED_CERTIFICATION**。本文由实施端编写，不冒充独立review结论。

直接规格是 E/pool047_clock_review.md 第6章及用户2026-11-27本轮明确授权。责任已在 W/AI_DOC/buglist/rm/v2/rm_buglist_2026-W48_20261123.md 最后章登记为“测试框架／回归结果认证及清理证据校验”；V2依据用户指定路径、既有专项metadata和对应profile。HEAD为 `798f017baa392db444bd4087a0bc97a17f0e4902`，分支名 `codex/memblock-rm-shared-context-20261124`。

代码范围严格为四个文件：C下consumer及其测试，W下eda_pass_cleanup.py及其测试。文档范围为本review、E下交接和审计记录、专项soft/framework CSV、W48最后章的状态。SV、RTL、协议、runner、freeze helper、旧运行证据和campaign账目均未改写；没有EDA、真实cleanup apply、Git提交或spawn。

已先阅读授权、Buglist、并发回归执行及使用规则、CSV规则、框架逻辑规则、文档语言／分类及review编写规则；按V2已有责任登记处理，不启动RTL知识库流程。

## 3. 功能差异及正确性

| 对象 | 修改前逻辑 | 修改后逻辑 | 正确性依据 |
|---|---|---|---|
| validate_protocol | local frozen ≤ remote ACK ≤ remote RC | remote ACK ≤ remote RC | 两个进程时钟不再跨节点排序；远端倒序仍拒绝 |
| facts | local frozen ≤ remote ACK，且NFS identity ≤ ACK | 仅比较NFS identity ≤ ACK；远端排序保留在上文 | 只去掉错误左半段；不增加秒级容差 |
| facts中的run局部变量 | 每seed重复读取身份JSON供错误比较 | 删除这条无用读取 | context早已验证原身份；无新状态或旁路 |
| 上层合法性与来源绑定 | strict int >0、原config SHA和原运行/source/simv绑定 | 原逻辑保留 | 非法值测试从consume/prepare进入，不能用底层调用代替 |

典型例子：local frozen=700、remote ACK=100、remote RC=101、NFS identity=10、NFS ACK=11。旧比较在700≤100处误拒；新实现接纳。同样输入若NFS identity变12，或remote RC变99，仍拒绝。原pool047精确数值及实际PASS证据沿用独立方案review，不在本轮重新认证旧专项。

A/minimal_diff_check.json 对两份生产模块做了整模块AST对比：旧AST只应用本次两处删除及重复读取删除后，恰等于新AST。它同时证明上层字段检查、原config SHA/run_id/source/simv绑定、ACK/RC字段/终止帧/身份/PID-PGID-SID、终态、锁、controller收尾和Reader.finish均没有其他代码变动。两套测试中原有方法AST分别保留71、25个（包含初始化及辅助方法）。

## 4. consumer 修改与上层检查

### 4.1 validate_protocol：分别认证远端运行次序和NFS发布次序

抽象功能描述：该函数由validate_pass在PASS消费阶段调用，消费逐seed结果、原运行上下文和协议事实，返回唯一最终日志路径；失败阻止后续日志认证。它不单独承担运行身份来源或冻结字段类型检查，这些由consume_locked先完成。

源码位置：C/consume_global_pool_campaign_20261126.py，validate_protocol，390行。输入为Reader、结果目录、结果行、task、run及run_id；返回路径，Reader记录已读文件身份，无生产文件写入。保留run参数以避免接口重构。

下面完整函数支撑“仅去掉跨域比较，其他本函数门禁保留”的结论：

```python
def validate_protocol(reader, output, row, task, run, run_id):
    """抽象职责：校验已退出seed的保留协议和终态，返回唯一完整日志路径。"""
    seed = row['seed']; status = output / 'status'; base = status / ('seed_' + seed)
    require(row['remote_phase'] == 'EXIT_CONFIRMED' and row['rc'] == row['uvm_count'] == '0', 'PASS表记录不完整')
    ack_path = Path(str(base) + '.ack')
    rc_path = Path(str(base) + '.rc')
    ack = reader.keys(ack_path); rc = reader.keys(rc_path)
    require(reader.text(ack_path).endswith('end=ACK_END\n') and
            reader.text(rc_path).endswith('end=RC_END\n'), 'ACK/RC终止帧截断或顺序错误')
    require(set(ack) == {'protocol', 'job_id', 'token', 'pid', 'pgid', 'sid', 'started_at', 'started_epoch_ns', 'end'}, 'ACK字段不完整')
    require(set(rc) == {'protocol', 'job_id', 'token', 'pgid', 'rc', 'ended_at', 'ended_epoch_ns', 'end'}, 'RC字段不完整')
    for key in ('protocol', 'job_id', 'token', 'pgid'):
        require(ack[key] and ack[key] == rc[key], 'ACK/RC身份不匹配: ' + key)
    require(ack['protocol'] == 'EDA_REGRESSION_JOB_V1' and ack['job_id'] == 'seed:' + seed and
            ack['end'] == 'ACK_END' and rc['end'] == 'RC_END' and rc['rc'] == '0', '协议未正常完成')
    require(re.fullmatch(re.escape(run_id + '_seed_' + seed + '_') + r'[0-9]+', ack['token']), 'token不属于父run')
    require(re.fullmatch(r'[1-9][0-9]*', ack['pgid']) and int(ack['pgid']) > 1 and
            ack['pid'] == ack['pgid'] == ack['sid'], 'ACK不是独立进程组')
    require(ack['started_at'] and rc['ended_at'] and
            re.fullmatch(r'[1-9][0-9]*', ack['started_epoch_ns']) and
            re.fullmatch(r'[1-9][0-9]*', rc['ended_epoch_ns']), '协议时间缺失')
    # frozen的严格正整数检查由consume_locked保留；不跨节点比较进程时钟。
    # ACK/RC在同一远端时钟排序，运行前发布由同NFS域mtime及原身份绑定证明。
    require(int(ack['started_epoch_ns']) <= int(rc['ended_epoch_ns']), '协议时间次序不符')
    require(reader.seen[output/'run_identity.json'][3] <= reader.seen[ack_path][3], '运行身份晚于ACK')
    end = reader.keys(Path(str(base) + '.finalized'))
    require(end.get('job_id') == 'seed:' + seed and end.get('result_state') == 'PASS' and
            end.get('remote_phase') == 'EXIT_CONFIRMED' and end.get('committed_at'), 'finalized不完整')
    final = Path(str(base) + '.final.log')
    require(row['log'] == str(final), 'final log路径归属不符')
    return final
```

中文伪代码：

1. 本逻辑把逐seed表中的PASS声明与原协议终态对应起来，只有完整一致的协议才能进入真实日志检查。
2. 先取seed并形成status路径，确认远端已退出、RC和UVM计数为0。读取ACK和RC，确认末行终止帧及字段集合完整；逐一检查协议、job、token、PGID相等，再核验协议版本、seed和RC0。检查token属于当前run_id及seed；PID、PGID、SID必须相等且PGID大于1。确认文本时间和严格正数字串存在。
3. 只比较远端ACK开始不晚于远端RC结束，倒序立即拒绝；再比较Reader实际读取记录中的NFS身份mtime不晚于ACK，身份晚1ns也拒绝。相等均接受。随后读取finalized，核对job、PASS、退出确认和提交时间；结果表的日志路径必须恰是当前seed最终日志，成功返回该路径。
4. Reader.keys/text负责稳定读取与解析，并维护seen元数据；require失败抛ValueError，调用者不能继续授信。最后由外层Reader.finish再检查收尾期间证据未变化。没有局部墙钟采样、时间容差、身份补写或账目副作用。

### 4.2 consume_locked：保留冻结字段严格类型及原config SHA

抽象功能描述：consume在持共享模式锁并确认无活动责任后调用consume_locked，核验父结果及每项原身份和配置，返回认证集合及未完成原seed。它只读原事实，不修改历史账本。

源码位置：同consumer文件，consume_locked，468行；下列片段为原身份门禁，未修改。输入是Reader读出的原JSON字节和原config；失败中断后续协议消费。

```python
    run_raw = reader.read(output/'run_identity.json'); run = parse_json(run_raw)
    require(cfg.get('run_identity_sha256') == digest(run_raw), '父config未绑定运行身份')
    require(set(run) == {'schema_version', 'sim_dir', 'output_dir', 'mode', 'source_manifest_sha256', 'simv_sha256', 'frozen_epoch_ns'} and
            type(run['schema_version']) is int and run['schema_version'] == 1 and
            run['sim_dir'] == str(sim) and run['output_dir'] == str(output) and run['mode'] == mode and
            type(run['frozen_epoch_ns']) is int and run['frozen_epoch_ns'] > 0 and
            re.fullmatch(r'[0-9a-f]{64}', run['simv_sha256']), '运行身份无效')
```

中文伪代码：

1. 本段确保身份来自原config绑定的确切字节，并在逐seed协议检查前拒绝非法冻结值。
2. 用Reader读取run_identity原字节并解析JSON。先计算字节SHA，与原config的run_identity_sha256比较；相等后，要求身份字段集合、schema版本、sim/output/mode归属、冻结类型和值、simv摘要格式全部合法。冻结值必须type恰为int且大于0，布尔、字符串、浮点、容器、空值、0和负数均失败。
3. reader.read记录读取事实，parse_json负责严格JSON解析，digest仅计算原字节摘要，require失败阻止后续source和task核验。后续原source清单摘要、权威filelist、freeze helper、task/cfg/effective及完整日志门禁保持原实现；本段不依赖frozen与远端时间的大小关系。

## 5. 清理helper 修改与上层检查

### 5.1 facts：删除跨域判断及无用run读取

抽象功能描述：prepare先通过context确认来源并持原mode排他锁，再由facts收集严格PASS证书和确切三类候选路径。facts读取逐seed原事实并返回证书及列表，自身不删除文件。

源码位置：W/mem_ut/ver/ut/memblock/scripts/eda_pass_cleanup.py，facts，157行；修改片段从ACK/RC读取到NFS检查。输入为已验证结果目录和release；失败阻断清单生成，成功继续检查真实日志。

```python
        ack = keys(output/'status'/('seed_'+seed+'.ack'))
        rc = keys(output/'status'/('seed_'+seed+'.rc'))
        end = keys(output/'status'/('seed_'+seed+'.finalized'))
        state = keys(output/'status'/(seed+'.state'))
        require(end.get('result_state') == 'PASS' and end.get('remote_phase') == 'EXIT_CONFIRMED' and
                end.get('job_id') == 'seed:'+seed and state.get('state') == 'PASS', 'finalized/state不匹配')
        for key in ('protocol', 'job_id', 'token', 'pgid'):
            require(ack.get(key) and ack[key] == rc.get(key), 'ACK/RC身份不匹配')
        require(ack['protocol'] == 'EDA_REGRESSION_JOB_V1' and ack['job_id'] == 'seed:'+seed and
                ack.get('end') == 'ACK_END' and ack.get('pid') == ack['pgid'] == ack.get('sid') and rc.get('end') == 'RC_END' and rc.get('rc') == '0' and
                int(ack['pgid']) > 1 and int(rc['ended_epoch_ns']) >= int(ack['started_epoch_ns']), '协议未正常完成')
        # context保留frozen严格正整数检查；运行前发布只在同NFS域排序。
        require((output/'run_identity.json').stat().st_mtime_ns <= (output/'status'/('seed_'+seed+'.ack')).stat().st_mtime_ns,
                '运行身份晚于首次执行，不支持事后补造')
```

中文伪代码：

1. 本段为逐seed严格PASS收集提供协议和运行前发布依据，候选文件只有通过它和后续日志检查才能进入清单。
2. 先读取当前seed的ACK、RC、finalized和state，确认终态、job归属和PASS；逐字段确认协议、job、token、PGID非空且ACK/RC一致。再核验协议版本、seed、两种终止帧、PID-PGID-SID独立进程组关系、RC0及远端结束不早于开始。随后仅比较共享文件系统中的run_identity mtime不晚于ACK mtime，晚1ns立即拒绝；相等继续检查日志。
3. keys读取并解析原键值记录；int转换远端数值；stat取得同文件系统元数据；require失败抛错。删除的run局部变量原先只为错误跨域判断读取JSON，如今由上层已验证身份提供合法性基础，不引入替代缓存或共享状态。后续完整日志、结束审计、raw/final一致性、保护路径及文件身份检查保留。

### 5.2 context：保留上层正整数、config、source和simv绑定

抽象功能描述：prepare在收集事实前由context验证release与原运行身份，返回只读上下文；默认同时确认当前源码与产物。它不把新来源嫁接到旧结果，也不替代首seed前的freeze门禁。

源码位置：同helper文件，context，76行。以下原片段未修改，输入为release、原config及原身份路径，输出为通过检查后的上下文。

```python
    run_path = output/'run_identity.json'
    ordinary(run_path)
    require(config.get('run_identity_sha256') == digest(run_path), '缺少原运行冻结身份或摘要不符')
    run = load(run_path)
    require(set(run) == {'schema_version', 'sim_dir', 'output_dir', 'mode', 'source_manifest_sha256',
                         'simv_sha256', 'frozen_epoch_ns'}, '原运行身份字段不符')
    require(type(run['schema_version']) is int and run['schema_version'] == 1 and
            type(run['frozen_epoch_ns']) is int and run['frozen_epoch_ns'] > 0, '原运行冻结身份无效')
    require(run['sim_dir'] == str(sim) and run['output_dir'] == str(output) and run['mode'] == release['mode'] and
            run['source_manifest_sha256'] == release['source_manifest_sha256'] and
            run['simv_sha256'] == release['simv_sha256'], 'release与原运行构建身份不匹配')
    if not historical:
        require(digest(sim/release['mode']/'exec/simv') == release['simv_sha256'], 'simv已改变')
```

中文伪代码：

1. 本段把清理请求固定到原运行和构建来源，负责拒绝伪造的冻结值及身份替换。
2. 先核身份路径为独立普通文件，再核原config中的身份SHA与真实文件相等。读取JSON，要求确切字段集合；schema恰为整数1且冻结值恰为正整数。继续核sim、output、mode及source/simv摘要与release一致；非历史模式还须当前simv内容摘要相同。
3. ordinary验证规范普通独立文件，digest计算文件摘要，load读取JSON，require失败阻止prepare调用facts。前面的source清单摘要及当前源码核验照旧。prepare在持锁前后复查context的结构保持，实际清理由独立受审清单控制，本轮不批准真实apply。

## 6. 调用关系、状态和性能边界

| 阶段／函数 | 在本流程中的抽象职责 | 本轮处理 |
|---|---|---|
| consume | 核正式144批清单／路径合同，持共享mode锁并核inactive | 原实现保留 |
| consume_locked | 父controller收尾、运行身份、源码及task/seed归属认证 | 原实现保留 |
| validate_pass | 协议后读取完整日志和实际完成标记 | 原实现保留 |
| validate_protocol | 当前seed协议、远端排序和NFS发布排序 | 仅删除跨域比较 |
| Reader.finish | 再检查读过的文件及controller收尾稳定性 | 原测试保留并通过 |
| prepare → context → locked → context | 认证来源、持原锁并确认责任收敛 | 原实现保留 |
| facts | 严格PASS事实、证书和候选列表 | 删除跨域比较及一次无用读取 |
| apply / verify | 清单审核绑定、逐项执行／凭据认证 | 原实现及fixture测试保留；真实入口未调用 |
| runner / freeze | 首seed前发布运行身份与config，已有seed事实禁止补冻 | 源码未修改；freeze 9项及身份竞争假远端矩阵回归 |

这些是结束检查路径，每seed常数次时间比较；没有每拍或每事件扫描，既有逐seed结束扫描边界不变。没有新增状态生命周期、队列、配置、容差或超时；helper减少一次每seed JSON读取。

完整性边界：consumer仍严格检查ACK/RC字段集合和末行换行；helper既有keys解析不具备完全同等的末换行严格性，本轮没有改变协议解析。helper新增测试只宣称缺失／残缺终止帧和缺失时间字段被拒绝，不宣称仅删除末换行也被helper拒绝。两者的身份检查范围以原实现为准，没有增加未受审的协议能力。

## 7. 软件验证、CSV与环境限制

| 测试入口 | 实际执行方法数 | failures / errors / skips | 结果记录 |
|---|---:|---|---|
| `test_global_pool_campaign_v2_20261126.py` | 249 | 0 / 0 / 0 | `/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124/pool047_clock_implementation_20261127_1795776228910134734/suite_1.json` |
| `test_eda_pass_cleanup.py` | 31 | 0 / 0 / 0 | `/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124/pool047_clock_implementation_20261127_1795776228910134734/cleanup_verified.json` |
| `test_freeze_eda_run_identity.py` | 9 | 0 / 0 / 0 | `/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124/pool047_clock_implementation_20261127_1795776228910134734/freeze_final.json` |
| `test_pool_credit_inheritance_20261126.py` | 38 | 0 / 0 / 0 | `/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124/pool047_clock_implementation_20261127_1795776228910134734/credit_inheritance.json` |
| `test_pool_credit_sources_20261126.py` | 22 | 0 / 0 / 0 | `/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124/pool047_clock_implementation_20261127_1795776228910134734/credit_sources.json` |
| `test_pool_credit_long_chain_20261126.py` | 34 | 0 / 0 / 0 | `/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124/pool047_clock_implementation_20261127_1795776228910134734/credit_long_chain.json` |

六套Python最终共 **383项，失败0、错误0、跳过0**。长链入口使用模块发现，包含原LongChainTests的12项和ChainFixture继承的22项；这22项与sources套件重复执行，不能计为新增场景。A/credit_long_chain.json逐方法记录可核对。独立身份竞争Shell矩阵 **12个场景全部PASS，退出码0**（11个case函数，external_signal函数含完整／不完整两例），见A/identity_race.log。未做EDA。

新增7个consumer测试方法、11个helper测试方法；各参数子场景逐行登记于 `AI_DOC/seq/memblock_regression_clock_domain_soft_framework_testcases_20261127.csv`，共 **58行PASS**：55个新增子场景及3个复用的1ns拒绝边界。consumer24行、helper34行；CSV标准解析通过、名称无重复、仅soft_framework类别，证据列逐项链接实际JSON报告。

覆盖矩阵：local frozen比remote ACK小／大600秒均接受；NFS身份早1ns及相等接受，晚1ns拒绝；remote RC早1ns拒绝，相等接受。两套分别经完整上层入口拒绝None、False、True、字符串、浮点、列表、字典、0和负数；均重绑人工config SHA，保证命中字段合法性门禁。ACK/RC身份错配、PID/SID、终止帧和时间缺失负向场景，以及既有锁忙、owner/quarantine、controller RC排序、Reader.finish变化和首seed后拒绝冻结继续覆盖。

### 7.1 fixture范围及真实清理隔离

所有新人工数据在~/.tmp：consumer及信用回归沿用其按纳秒新建的C/consumer_data_selftest_*目录；cleanup使用~/.tmp/pass_cleanup_test.*；freeze使用~/.tmp/run_identity_test.*。TMPDIR显式设为A，Shell身份矩阵在A/identity_race_fixture副本运行，原测试、runner、Makefile和假远端脚本按字节复制，见identity_race_copy_bindings.json。副本内假ssh执行本地mock，未连接eda01，未运行VCS；原worktree的SIM、runner和freeze文件不改写。

临时驱动对cleanup apply增加路径断言：manifest/review/receipt只能来自~/.tmp/pass_cleanup_test.*。既有fixture删除和verify测试实际运行，真实专项目录及真实清理清单从未传入apply。CSV中的新增正向prepare只生成测试清单，不执行删除。

### 7.2 NFS首轮错误与后续重跑

首轮consumer249项通过；cleanup31项有7个ERROR、freeze9项有9个ERROR（包含teardown），日志保留于A/suite_2.log及suite_3.log。错误包含NFS删除后的.nfs占用、目录短暂非空，以及publish硬链接释放后st_nlink暂为2。独立人工探针在同目录复现链接数从2延迟回到1。

只在A/run_suite.py加入fixture范围内的删除后等待和EBUSY/ENOTEMPTY有限重试。第一次0.1秒等待后freeze9项通过，cleanup仍有2项在普通独立文件校验处见到延迟链接数，保留cleanup_final.log。最终针对人工publish的.new文件删除后等待1秒，其余fixture删除后等0.1秒，目录清理最多20次、每次0.1秒；cleanup最终31项全通过。没有重试认证断言、修改ordinary/identity/publish/verify或放宽st_nlink==1要求。此等待只存在本轮临时测试驱动，生产及仓库测试源码没有为NFS问题扩改。

### 7.3 历史helper SHA固定边界

consumer的CLEANUP_HELPER_SHA仍为旧值 `5df441a156afcc2f165df5cb6ca51618020115c420a8a8bc6b41a19a5a20165c`。本轮没有把它自动更新成新helper摘要。sources及long-chain回归在测试进程内把CLEANUP_HELPER路径指向A/eda_pass_cleanup.py.before，且先断言其原字节SHA恰等于固定值；其余生产信用代码、固定SHA及人工证据绑定逻辑全部照常执行。新helper本身由cleanup31项直接验证。

因此上述两套通过是“使用原受审版本副本的历史信用回归”，不能宣称当前默认路径的新helper已经兼容或正式接受旧清理证书。直接以新helper走原固定历史入口仍会被SHA门禁拒绝；这是保留的版本绑定。后续如何选择历史审核器副本或建立新版本认证路径，须由主端独立复核。本轮未修改信用账目，也未以测试的人工证书认证任何真实专项。

### 7.4 新增fixture绑定辅助方法

抽象功能描述：Tests.rebind_frozen在consumer人工数据准备后调整冻结值，供正向偏移与非法类型测试经过完整consume入口；输出是与测试身份匹配的原config摘要和稳定mtime，生产证据不参与。

源码位置：C/test_global_pool_campaign_v2_20261126.py，Tests.rebind_frozen。输入value为当前独立子场景的冻结值，副作用仅限本测试目录。下面片段说明非法类型测试不会先被config SHA错配掩盖。

```python
    def rebind_frozen(self, value):
        """只改本测试身份并重绑config摘要，确保经过上层合法性检查。"""
        path=self.output/'run_identity.json'; run=json.loads(path.read_text())
        run['frozen_epoch_ns']=value; put(path,run)
        change_keys(self.output/'config.txt',run_identity_sha256=C.digest(path.read_bytes()))
        self.stabilize()
```

中文伪代码：

1. 本方法把时钟域或字段类型输入注入本测试身份，使完整上层校验处理该值。
2. 读取本测试run_identity，替换frozen_epoch_ns并用put写回；计算修改后完整字节摘要，通过change_keys更新同测试config的身份SHA；最后stabilize给测试文件设置既定NFS排序。调用consume时，config SHA已匹配，合法偏移可进入协议核验，非法值在上层严格正整数门禁失败。
3. put只在本轮fixture写JSON，digest只算字节摘要，change_keys保留其他config键，stabilize只改本fixture元数据；不更改真实run，也不把底层validate_protocol单独调用当作上层字段测试。

抽象功能描述：CleanupTest.rebind_run在helper人工数据准备后重绑测试身份字段，供prepare经context检查冻结值和来源错配。它保留原NFS身份mtime，让字段合法性测试与发布时序测试各自具有明确输入。

源码位置：W/mem_ut/ver/ut/memblock/scripts/tests/test_eda_pass_cleanup.py，CleanupTest.rebind_run。输入values为人工字段覆盖，输出是测试身份、测试config及原mtime，无清理动作。

```python
    def rebind_run(self, **values):
        """修改人工身份并重绑原config，保留同NFS域的mtime边界。"""
        stamp=self.run_identity.stat().st_mtime_ns
        run=m.load(self.run_identity);run.update(values)
        self.run_identity.write_text(json.dumps(run))
        cfg=self.out/'config.txt';data=m.keys(cfg);data['run_identity_sha256']=m.digest(self.run_identity)
        cfg.write_text(''.join(k+'='+v+'\n' for k,v in data.items()))
        os.utime(self.run_identity,ns=(stamp,stamp))
```

中文伪代码：

1. 本方法为helper完整上层入口提供精确的身份变体，避免测试只停在摘要不一致。
2. 先保存本测试身份的mtime，读取JSON并合入覆盖字段，然后写回。读取同测试config并替换身份SHA，再写config，最后用os.utime恢复先前身份mtime；因此负向字段检查时原config已真实绑定新测试字节，NFS排序也保持合法。
3. load和keys读取人工JSON及config，digest计算更新后的身份摘要；写入和utime只作用于当前TemporaryDirectory，prepare随后按生产context检查。各独立参数子场景的输入与实际判定分别保存在58行CSV和JSON结果中。

## 8. SHA与保护证据

| 文件 | 修改前SHA256 | 修改后SHA256 |
|---|---|---|
| `C/consume_global_pool_campaign_20261126.py` | `7ac9a8cf49b5a59f3a73ba3028b9a8dd84f8082142d12010c2b42fcaf7283f08` | `b6c4ca60d7ad56daa9b99ef5f70f2bfa1e7c2cdd0faab10b99af73672f9e103f` |
| `C/test_global_pool_campaign_v2_20261126.py` | `0fc12dd6a68d1d43a281913b855d41160400911757e92e68d6e94f366b3fcaa8` | `6dace89c94a02ae6d476d9d9a240bd9f4013609cd9a8e36f0d77a37b188263be` |
| `mem_ut/ver/ut/memblock/scripts/eda_pass_cleanup.py` | `5df441a156afcc2f165df5cb6ca51618020115c420a8a8bc6b41a19a5a20165c` | `f01ee12dde4ada5af6e1c5a3cd58aea25899d0c0dda4739165941d4e144f37cc` |
| `mem_ut/ver/ut/memblock/scripts/tests/test_eda_pass_cleanup.py` | `ad5bd04e42477bed1c6e585a546c44542071da1729e4a5166cfb2822754fe4f0` | `b733e64839903022dadb7a283a9b8183a52cd27a85fb6c2df0b81de551e9aa33` |

A/before.json保存原目标和既有脏文件摘要、原Git状态；四份*.before保留原代码；source_after.json保存修后摘要；minimal_diff_check.json证明变更边界。137个保护文件（含旧专项、独立方案review、runner/freeze及C根原文件）SHA前后相等；不将这个有限集合声称为所有历史目录的全量审计。初始27个脏文件在文档写入前全部SHA不变；最终W48只改最后章状态与本轮验证补充，其前缀另作字节校验，其他脏文件最终仍应相等。

后续新批次必须冻结包含新helper的完整新source，建立fresh compile与simv/fingerprint绑定，再在首seed前发布新身份与原config。不能把本表新helper/source摘要写进旧run_identity、旧source清单、config或旧编译绑定。若主端用新只读认证器审旧专项，应明确原source/simv身份与新审核器版本，生成新增审计记录；不覆写旧证据。

## 9. 非本次修改的逻辑分析

初始git status已存A/before.json。下列原脏改未纳入本次功能正确性判定，且内容保留：

| 类别 | 原有文件／方向 | 处理 |
|---|---|---|
| 其他RM功能 | memblock_rm.sv、rm_dcache_error_observer.sv、soft_test_rm_uncache_error_observer.sv、memblock_rm_readonly_api.sv、memblock_rm_dut_writeback_observer.sv | 已有fast replay及普通MMIO STA方向，另行review |
| 其他框架逻辑 | soft_test_memblock_pending_mmio_directed_sequence.sv、common_data_transaction.sv、memblock_dispatch_types.sv、cmo_path_agent_connect.sv | 已有MMIO／取消或只读观测工作；不修改其SV或connect |
| 其他方案与文档 | AGENTS.md、redirect_flow.md、deferred/cancel/translation相关plan/review、rm_review_doc及本周/上周RTL Buglist、Buglist规则 | 原修改保留，不借本轮整理或归档 |
| 测试配置与清单 | basic_all_real_dut CSV、DCache/Uncache错误soft CSV、cancel_target_capture CSV | 原状态及内容保留；本轮另建时钟专项CSV |
| 本周RM Buglist | W48其他章，尤其原MMIO章 | 只允许最后时钟章状态补充；前缀字节保持 |
| 仿真／生成产物 | 本轮未新增真实产物 | 不运行EDA，不清理实际日志／FSDB |

未知或另行review的原修改不据本轮AST检查背书；本次AST对比只覆盖consumer及清理helper的受授权变更。

## 10. Plan 对齐检查

对应总plan：W/AI_DOC/plan/test_framework/plan/do/memblock_global_task_pool_formal_plan_20261126.md。其运行前冻结、原config/source/simv绑定、首seed门禁及严格PASS清理合同保留。本轮精确规格为E/pool047_clock_review.md第6章和当前用户范围；以下逐项对齐：

| 最小方案要求 | 实现／验证 |
|---|---|
| 只删除local frozen≤remote ACK | 两处生产AST差异恰为该删除；helper另删评审允许的无用run读取 |
| 保留上层strict int>0及原身份绑定 | 两上层原AST不变；两套非法值逐项经完整入口拒绝 |
| 保留remote ACK≤RC及NFS identity≤ACK | 两个相等边界接受，两个晚／倒序1ns边界拒绝 |
| 保留完整帧、身份、锁与收尾拒绝 | 原方法保留、新增截断及错配矩阵；consumer249及helper31通过 |
| 来源变更不得嫁接旧run | 新旧SHA分别记录；旧证据及固定历史helper SHA不更新 |
| 实现后独立review、旧专项认证、信用更新 | 本轮交付实现材料，后三项留主端；不预签通过 |

## 11. 实现与 Plan 不一致项

未发现生产代码实现与本次最小修复方案不一致项；当前coding行为与E/pool047_clock_review.md第6.1～6.3节保持一致。

范围上的未同步项：方案review第6.4节列出了旧usage规则、总plan和旧implementation review的文字修正。本轮用户明确限定交付文档并禁止改旧证据，因此这三份旧文档未改写。本review及handoff已明确正确时间域和旧描述遗漏；主端后续决定同步范围，本轮不声称这些历史说明已同步，也不移动或归档总plan。

## 12. Plan 未说明但 Coding 落实的细节

未发现Plan未说明但生产Coding额外落实的行为。frozen非法样例扩为9种、helper增加显式run身份错配矩阵、临时驱动的fixture路径断言／NFS收敛等待／原版本副本配置，均属于本轮验证和环境适配，已在第7章解释；未引入生产API、参数或状态变化，无需因此重写总plan。

主端剩余门禁：独立源码review，明确审核器版本及受审专项入口，然后再决定旧专项认证和信用。P的专项metadata不满足正式consume()144批合同；本轮没有取消此门禁，没有重新调用旧专项consume_locked认证，也没有启动任何新run。
