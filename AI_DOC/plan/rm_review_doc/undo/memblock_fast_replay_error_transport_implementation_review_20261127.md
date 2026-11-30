# MemBlock fast replay 错误参考运输实现独立 review

## 1. 术语与抽象功能说明

| 术语 | 当前含义与代码落点 | 示例 |
|---|---|---|
| owner / epoch / uop | UID、动态代次、完整ROB/LQ指针及微操作号；`owner_t`、`consumption_t.uop` | ROB复用或uop变化不能继承旧来源 |
| sample / batch | 统一逐拍序号及本拍完整探针集合；`sample_seq/events` | 完整空批次清空级，缺整批撤销跨缺口证明 |
| old / next | 拍初旧状态及拍末待提交状态 | 当前S3消费旧S2来源，本拍新S2留给下拍 |
| fast / fire / stall / kill | 快速重试、真实推进、停顿、取消 | S1停顿保持；S1推进清旧项并写S2 |
| base / final | 进入S3的已有贡献 / 再加当拍延迟hit的最终贡献 | fast仅运base，hit不进入该次fast负载 |
| raw / AF / HE / proven | 独立denied/corrupt、访问错误、硬件错误、来源证明完整 | 每来源先映射AF/HE再OR，缺来源不能证明clean |
| direct / MSHR / hit | D通道直转、未完成缓存请求条目转发、缓存命中延迟来源 | 新增转发来源不能借用旧fast的证明资格 |

抽象功能：`observer_service_path_facts()` 消费被动监控批次，调用 `observe_batch()` 运输独立错误来源并发布完成事实；后续查询接口向RM比较提供参考。connect只增加DUT到观察接口的身份和推进资格，不驱动DUT。

## 2. 结论与审查身份

**未发现阻止 fresh compile 和原seed专项验证的代码 blocker，可进入编译专项验证。** 这是静态审查结论；未执行soft test、编译、仿真、波形读取或清理，不代表修复已通过回归。

本轮按用户指定V2，审查当前实际git diff两个文件：

- `W/mem_ut/ver/ut/memblock/env/src/memblock_rm/rm_dcache_error_observer.sv`，下文简称observer。
- `W/mem_ut/ver/ut/memblock/tb/cmo_path_agent_connect.sv`，下文简称connect。

W=`/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/.codex_memblock_rm_shared_context_20261124`，HEAD=`798f017baa392db444bd4087a0bc97a17f0e4902`。基线为E下 `pool044_rm_fix_proposal.md` 最终执行基线及 `pool044_rm_fix_plan_rereview.md` 第3节。

权威R=`/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/RTL/XiangShan`，`kunminghu-v2`，HEAD=`f7e05ec27c6b9df47cb4cec69ab5149f5fb10858`。硬件判断使用R的生成RTL，未使用W/build/rtl。`R/build/rtl/LoadUnit.sv` SHA256=`d1b029990849b03f1979978651cf0332679f8a67eb992984908944bd885d788c`。

审查期间文件确有变动；已重新阅读最终diff和相关函数，包含新增reset代次/空S2断言及connect排版。交付身份如下；首次记录与最终记录不同，最终复读和交付前检查相同：

| 文件 | 首次记录SHA256 | 最终审查SHA256 |
|---|---|---|
| observer | `d861f31328786adbd250fb16e0bfcd09a617f13432dafc65f0b8fed642a45f58` | `df7ff24c2ad3f0e4dcfaf9db226dfad36b6154615de8224691ca242a69a3e7ea` |
| connect | `ae02119343f8329cfab80e387ecd51e0a6fff60a2c74a1d9680ae21a5c2e8ac2` | `199782f45aec271ebd8c5574593ad6000a522b8537f5dd745a6cdc786dcef02d` |

## 3. 核心正确性核对

修改前没有fast运输位置，S2暂存仅在新结果到来时覆盖，不能保存fast负载且可能滞留旧来源。修改后新增每lane两个物理位置，保留原S2暂存并管理有效期；三个容器均为过程态，由 `observe_batch()` 推进，reset清全部，release按精确UID/epoch清除。

| 检查点 | 当前实现、正确性与依据 |
|---|---|
| 双位置与同拍读写 | observer:514–540、681–740、884–890先清next，再读旧项计算，拍末统一提交。S2清旧→S1新入队→S3新入队，允许A/B相邻接受；没有单项容量或固定两拍淘汰。 |
| S1/S2有效、停顿、取消 | connect保持原 `s1_valid/s2_valid` 门控，增加真实fire/kill/fast属性。observer只保留完整匹配的停顿项；S1 fire默认清旧S1、普通执行清fast S2，kill不生成消费结果。与R/LoadUnit.sv:1253–1257、1378–1379、1482–1489、3328–3335一致。 |
| S3 qual[12]/[13] | connect:299–309及另两lane，分别直接取 `s3_ready`、展开当前S3 ROB的redirect判定，等价于R/LoadUnit.sv:1854–1860。observer:755–760只在未出队/未取消/未完成/未fast且匹配时保留旧来源，新S2优先；无S3事件则清空。注意R:3371–3378的S3 valid逐拍来自S2 valid，不能仅凭ready把S3当常规弹性队列；实现同时使用真实valid事件。 |
| S3 kill与新接受 | observer:763–767先独立保存qual[11]真实接受，再阻止被取消旧S3发布完成事实。**没有因S3kill取消新fast**；后续S1 kill负责新项取消。R:965、1000、1016–1021允许该接受，1360–1371处理随后S1取消。 |
| S3 base/final | observer:747–772从旧S2取得base；fast写base，完成路径复制后才合hit。与R:4570、4572的fast输出及1913–1923的最终输出边界一致，未把延迟hit错误或其缺证据运输回fast。 |
| 身份与证明 | `observe_owner()`校验当前ROB/LQ；`same_load_owner()/matches_load()`校验UID/epoch/ROB/LQ/uop。匹配时复制冻结owner，失配不搬旧raw；fast缺项、S3缺S2以proven=0继续，后续clean来源不能把0恢复成1。普通S1/S2不借fast历史。 |
| forward样本 | observer:658–676仍逐拍冻结SOURCE，703–715要求前一拍同owner/uop且来源valid/proven。R:3258–3262、3347–3366及MissQueue.sv:2781–2785的转发寄存逐拍更新，因此不能简单改成S1 fire时才更新。继承fast的证明资格不能证明新增direct/MSHR。 |
| 独立参考与AF/HE | `merge_load_origin()`对实际需要的独立来源AND证明、分别OR映射后AF/HE；`check_raw()`只交叉核验实际raw。新增逻辑未读取DUT exceptionVec来构造参考。 |
| 释放、缺批次与性能 | observer:131–144、154–190、489–497覆盖精确释放、reset和采样中断。每拍只遍历固定探针和三个lane，无主表/owner历史扫描，无新增正常退出超时。 |

以下片段支撑最重要的取消优先级判断。

抽象功能描述：`observe_batch()` 的S3分支把本次真实接受的来源送入S1，并决定是否发布旧执行的完成事实，两种结果可独立发生。

源码位置：observer:763–768，函数 `observe_batch()`。

```systemverilog
if(event_item.qual[11]) begin
    base.sample=tr.sample_seq;
    next_fast_s1[int'(event_item.port_id)]=base;
end
if(event_item.qual[13] || !completed) continue;
combined=base;
```
中文伪代码：本段负责运输新接受和过滤旧完成。先检查真实fast接受，成立就将base连同当前sample写入next S1；随后检查旧S3取消或尚未完成，成立则跳过该事件的剩余完成处理，否则复制base进入最终来源合并。本段没有子函数调用；S3kill不会撤销前面写入的新项。

`observe_owner()`提供当前只读归属，`same_load_owner()`比较冻结与当前归属，`matches_load()`再检查uop和探针指针；失败仅阻止来源继承。`merge_load_origin()`只合并来源并降低证明资格；`clear_active()/release_completed_owner()`结束相应生命周期。上述检查是独立参考成立的必要条件，不是需要debug开关的二次防御。

## 4. 软测覆盖与回归边界

新增四组测试均在 `run():1809–1812` 实际调用；入口 `soft_test_tc_rm_dcache_error` 会把返回失败升级为UVM_FATAL。静态可见断言覆盖：连续A/B、同拍旧S3/新S2、S1出队/新接受、base/final、缺来源、S1/S2停顿与kill优先级、身份各维错配、普通重发、空级/缺批次、精确release、reset及reset代次。现有soft CSV已新增六项，状态为待专项编译仿真，未冒用旧PASS。

**尚不能授信的覆盖，均不阻止先编译专项验证：**

1. `test_fast_base_lifetime():1275–1281` 连续只送S3事件、无S2事件，属于合成保持测试。权威RTL的S3 valid逐拍由S2 valid生成，因此它不能证明真实多拍S3停顿可达；`qual=0x083f` 的同时完成/接受也只是独立分支测试，不能泛称真实可达覆盖。
2. `test_fast_stall_kill():1331–1348` 先让S1为B、S2为A停顿，再用 `seed_forward(A,312,...)` 覆盖本来属于B的快照。它证明合并与拒绝资格；正向模式没有经真实SOURCE→独立token→forward快照构造，不能证明停顿后新增贡献整链。应在专项中关注lane0真实反压时的来源身份；本轮不从actual raw/exception补参考。
3. 夹具覆盖了生产 `observe_owner()`，新增身份错配测试不能替代真实readonly归属集成验证。现有split通过直接种入S2来源校验合并，prefetch部分通过直接种入完成事实校验查询；它们也不是两条路径的完整真实探针测试。

缺fast/base或有效新forward无独立来源，会使**该次执行**最终保留proven=0，不能靠等待或后续clean修复；这是有意拒绝无来源证明。`query():929–943` 在水位覆盖后返回结果并标未证明，不会因这些分支无限等待。未见完整来源、正常连续推进场景被无条件置0的缺陷；上述真实反压覆盖仍须验证，不能以夹具正向模式宣称已排除所有missing evidence。也未见同身份历史OR、当前新S2证明旧S3、或继承proven替代新增来源的过度证明。

原有风险：split现在不能复用首段已消费的S2 valid，软测已补第二段独立种入；真实两段/uop连接仍需专项。atomic的Main→Unit寄存、CSR控制及双来源合并未改，新增Load LQ校验不施加到atomic探针；prefetch继续按资格抑制同步AF/HE。三者旧soft测试仍被调用，但本轮均未执行，不授信历史PASS。

已执行：两文件 `git diff --check` 通过；三lane连接替换lane号后完全一致；138处新增LoadUnit信号引用在R实际实例模块中均存在。这不替代SV编译。

下一阶段先fresh compile并运行 `soft_test_tc_rm_dcache_error`，再按原testcase/cfg/effective plusargs，以seed **2112329272**、**10000**请求专项验证。seed **1008023184** 的已知RTL fullva缺陷保持检查，不计修复PASS。本轮未启动这些任务。

## 5. Plan对齐检查

对应基线为E的两份指定文档；另检索测试框架undo/do，未找到另一个同专项正式plan。

### 实现与Plan不一致项

未发现核心运输实现与最终修订基线不一致：双位置、出队清旧、新入队优先、base/final、冻结身份、缺证据和生命周期均已落实。**验证覆盖表述需收窄**：第4节的合成/植入测试不能等同于方案要求的真实来源链路覆盖；主端正式归档应记录该验证缺口，不能记为全部已验证。

### Plan未说明但Coding落实的细节

`qual[12]=s3_ready` 和 `qual[13]=当前S3 redirect取消` 将方案的S3生命周期要求具体化，硬件依据已在第3节核对；virtual身份夹具用于独立构造owner场景，生产实例仍执行原只读查询。两项均合理，建议主端归档时写明具体资格与夹具边界。

## 6. 非本次修改的逻辑分析

已对照当前git status。AGENTS、Buglist规则/周记录、redirect flow和既有plan属于文档维护；`common_data_transaction.sv`、`memblock_dispatch_types.sv`属于取消目标捕获；pending-MMIO directed sequence属于另一个soft专项；共享上下文/翻译保护/取消目标plan与review不在这次两文件范围。basic_all真实DUT清单与cancel soft清单不授信；本专项dcache soft CSV仅核对新增条目和待验证状态，正式归档由主端负责。未修改上述文件，未创建、移动或清理仿真/生成产物，未激活opt-in技能、未spawn、未更新RTL知识库。

本轮唯一写入为本文；结论只覆盖上表最终SHA对应源码。


## 7. 主端接收与验证跟踪

2026-11-27主端已读取完整独立报告并核对两份最终源码SHA，接受可进入专项编译结论；非宣称功能已验收。完整责任证据与执行基线见本周RM周文件最后一章、临时草案及独立复审。专项 `/nfs/home/lixiangrui/.tmp/basic_campaign_20261124/pool044_postfix_seed2112329272_20261127` 已在修改后重新冻结完整源码并使用原seed/原cfg/原业务参数、10000主表项重新编译；结果待补。soft_test_tc_rm_dcache_error尚待执行。

2026-11-27验证跟踪：原seed2112329272原参数10000完整PASS（controller rc0/unknown0/UVM0），soft_test_tc_rm_dcache_error seed666666完整PASS，结果分别为上述同根`pool044_postfix_seed2112329272_20261127/results`与`pool044_postfix_soft_20261127/results`。仅原seed及soft专项验收，批量尚未完成；第4节真实来源/反压覆盖限制仍保留。
