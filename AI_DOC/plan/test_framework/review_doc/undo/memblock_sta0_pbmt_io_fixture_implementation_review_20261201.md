# STA0主存背衬IO及软件夹具修复独立实现评审

日期：2026-12-01；独立reviewer：Codex CLI会话，原始输出/nfs/home/lixiangrui/.tmp/main_resume_20261201/implementation_review_cli.md。以下保留实际独立结论，移除只读沙箱无法自行写文件的交付说明；主端负责保存。正式方案来源为Buglist，未新建专项plan。

**独立实现评审通过，可以进入原 seed 专项验证。** V2 分支当前 diff 中的两个源码文件均符合正式方案，未发现阻塞项。源码 `git diff --check` 通过。本次未修改源码、未编译、未运行仿真。

## 1. 术语与抽象功能说明

| 术语 | 本次含义 | 代码落点及示例 |
|---|---|---|
| `STA0` | 多个 Store 生产者共用的第 0 路地址写回端口 | `raw.port_id == 0`。Store Queue 和跨界 Store 缓冲 `MAB` 都可从此写回 |
| `MONITOR` / `DIRECTED` | 实际请求侧带采样 / 人工预置来源 | `status.mmio_tag_source`。只有前者能作为本次新增的来源证据 |
| `UID` / `dynamic_epoch` | 一条事务的身份及其动态执行代次 | 同一 UID 重新执行后，旧代次的标记不能授权新写回 |
| `batch` / 水位 | 一拍的完整采样集合 / 观察器已处理到的采样号 | 第 22 拍无事件也要提交空集合，才能把水位从 21 连续推进到 22 |

## 2. 两个源码修改点

**STA0 来源检查。** `check_attached_int_wb_metadata` 在写回已归属 UID 后检查元数据。此次唯一可执行变化，是在原 `INT_WB_STA0_TRIGGER_PROVENANCE` 条件末尾增加 `!(data.uid_is_mmio_store(wb_event.uid) && status.mmio_tag_source == MEMBLOCK_MMIO_TAG_MONITOR)`。原有前提全部保留，即 trigger 检查开启、`trigger == 0`、无断点、非 CBO、两个 debug 位均为 0。只有公共查询确认当前实例具有有效 Store MMIO 标记，且来源为 `MONITOR`，才越过这一个报错点。仅有 `DIRECTED`、无标记或合法 Load 标记仍触发原 fatal。代次过期或种类位矛盾会由公共查询先报 `MMIO_TAG`，同样不会放行。查询按 UID 只读，没有新增状态或扫描。原始 trigger、写回归属、CBO/`flush_pipe` 检查及 pass/fault 路径均未改动。[来源判定](/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/XiangShan/mem_ut/ver/ut/memblock/seq/base_seq_help/dispatch_monitor_event_adapter.sv:1130) · [公共查询](/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/XiangShan/mem_ut/ver/ut/memblock/seq/base_seq_help/common_data_transaction.sv:1274)

**软件夹具。** `extra_publish_first_split_error` 向生产观察器提供首页错误的人工采样。第 19 拍建立来源、第 20 拍由 S2 消费、第 21 拍由 S3 归档的代码均保留。唯一可执行变化是把末尾单次 `batch(40)` 换成闭区间 `22..40` 的 19 次调用。每次 `batch(sample)` 都新建对象，循环没有加入事件，随后恰好调用一次 `observe_batch`。因此第 21 拍的探针不会重发，第 40 拍也没有重复。与 `HEAD` 比对，原 `expect_true` 检查保持一致，包括选中首页且无需等待、`expected_dcache_denied`、异常位 `[5]`、`pa_valid_mask == 16'h000f` 和尾页表项缺失。[夹具循环](/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/XiangShan/mem_ut/ver/ut/memblock/seq/virtual_sequence/soft_test/memblock_virtualization_rm_selftest_vseq.sv:905) · [原断言](/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/XiangShan/mem_ut/ver/ut/memblock/seq/virtual_sequence/soft_test/memblock_virtualization_rm_selftest_vseq.sv:995) · [空批次构造](/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/XiangShan/mem_ut/ver/ut/memblock/env/src/memblock_rm/rm_dcache_error_observer.sv:1229)

## 3. 生产检查与风险

| 检查 | 静态核对结果 |
|---|---|
| 采样缺口 | 已有水位后，若下一份新采样不等于 `watermark + 1`，生产观察器仍报 `RM_D_BUFFER_SAMPLE_GAP` 并调用 `clear_active()`，其中包括清除首页归档。夹具通过补齐输入满足合同。[生产缺口分支](/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/XiangShan/mem_ut/ver/ut/memblock/env/src/memblock_rm/rm_dcache_error_observer.sv:654) |
| 唯一 STA0 | 提交采样水位封闭后，同 ROB、UID、动态代次必须恰有一条 STA0。零条、多条均失败，消费后再出现同一实例的写回仍受重复审计。[唯一性与重复审计](/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/XiangShan/mem_ut/ver/ut/memblock/seq/base_seq_help/memblock_rm_dut_writeback_observer.sv:488) |
| 总线、异常与最终效果 | 生产 RM 仍要求唯一真实 Uncache 请求和可关联响应，核对事务身份、地址、字节掩码、有效字节数据及响应时间，再将 STA0 异常向量与独立期望作四态比较。后端接受的写仍须有生效记录，重复应用写效果仍会失败。[总线与写事件](/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/XiangShan/mem_ut/ver/ut/memblock/env/src/memblock_rm/rm_uncache_error_observer.sv:435) · [异常比较](/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/XiangShan/mem_ut/ver/ut/memblock/env/src/memblock_rm/memblock_rm.sv:2132) · [效果应用](/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/XiangShan/mem_ut/ver/ut/memblock/env/src/memblock_rm/rm_ls_core.sv:1727) |

**剩余风险是标记的证明范围和到达时序。** `MONITOR` 能证明当前实例出现过真实 MMIO **请求**。仅凭这个标记无法判定最终写回拍由哪个生产者占用 STA0。同拍仍先转换写回、后应用延迟控制事件。若标记到写回检查时尚未生效，适配器仍会保守报错。原例请求侧带比最终 STA0 早 120 ns，为该 seed 提供了时序依据，其他调度情形仍需实测。[正式方案](/nfs/home/lixiangrui/.tmp/main_resume_20261201/final_formal_plan_review.md)

## 4. Plan 对齐与验证判据

**实现与 Plan 不一致项：无。Plan 未说明但 Coding 额外落实的细节：无。** 对齐依据为正式方案、W49 末章与 W48 末节。工作区另有 W38 RTL 缺陷记录和回归交接文档，二者均非本次源码改动。[W49 来源合同](/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/XiangShan/AI_DOC/buglist/rm/v2/rm_buglist_2026-W49_20261130.md:553) · [W48 连续采样合同](/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/XiangShan/AI_DOC/buglist/rm/v2/rm_buglist_2026-W48_20261123.md:1014)

| 待验证场景 | 验收判据 |
|---|---|
| 真实 DUT `1889741136` | 重新编译，沿用原 cfg，完整通过 10000 个主表请求及最终 RM 检查。仅越过原首错 2403.400 ns 不足以判定通过 |
| MAB 负向 `1529478006`、`949912562` | 两个原 seed 均须继续命中 `INT_WB_STA0_TRIGGER_PROVENANCE`，保留已知 RTL 失败分类 |
| 软件夹具 `19301130` 与既有 gap 负向 | 前者须通过原首页异常、掩码和尾页缺失断言。后者故意跳拍时须继续检出 `RM_D_BUFFER_SAMPLE_GAP` |

## 5. 源码支撑与中文伪代码

### 5.1 合法请求来源

源码位置：mem_ut/ver/ut/memblock/seq/base_seq_help/dispatch_monitor_event_adapter.sv，check_attached_int_wb_metadata。

抽象功能描述：写回转换时，在真实WB已绑定当前UID后检查元数据是否合法；只读公共状态，不改变激励或提交状态。函数功能简析：读取raw、wb_event及当前status，为原来源判定增加monitor事实。

```systemverilog
!(data.uid_is_mmio_store(wb_event.uid) &&
  status.mmio_tag_source == MEMBLOCK_MMIO_TAG_MONITOR)
```
中文伪代码：该表达式位于既有fatal条件末端，负责判断当前Store是否缺少新增的合法请求来源。原trigger0、无断点、非CBO和两个debug位为0时，调用uid_is_mmio_store，以当前UID查询标记有效性、活跃实例、种类和代次；查询为真且来源MONITOR才使这一fatal条件为假。其余来源继续报原错误，公共查询发现内部非法标记仍报告原MMIO_TAG错误。查询不写状态。

调用关系：collect_monitor_event_batch收集写回；convert_raw_int_wb检查端口及原始元信息并附着当前身份；check_attached_int_wb_metadata读取主表和status执行来源判定；uid_is_mmio_store只读检查公共tag。控制侧apply_raw_ctrl_mmio_tags负责写tag，既有redirect/reissue负责清理。

### 5.2 连续空采样

源码位置：mem_ut/ver/ut/memblock/seq/virtual_sequence/soft_test/memblock_virtualization_rm_selftest_vseq.sv，extra_publish_first_split_error。

抽象功能描述：软件自测向生产observer提供连续完整的人工输入，使首页异常证据保留到WB查询水位；不驱动DUT。函数功能简析：在既有S3事件之后提供空样本，维持生产采样协议。

```systemverilog
for (int unsigned sample=22; sample<=40; sample++) begin
    batch_v=rm_dcache_error_observer_soft_test::batch(sample);
    test_env.rm.dcache_errors.observe_batch(batch_v);
end
```
中文伪代码：本循环承担从已归档21推进到WB40的连续采样功能。计数从22开始，到40为止，每次递增1；batch(sample)新建该拍无事件的对象并设置当前采样号，observe_batch接收完整样本、推进水位及正常流水线状态。没有重复发送21的S3事件，40只发送一次，所有原异常与首页/尾页断言仍由原调用者执行。

非本次修改的逻辑分析：Buglist三周记录、运行期开关plan补充及临时交接文档均为本次修复的证据和合同同步，不改变编译输入。RTL源码没有修改。2718项新旧源码摘要仅两个本review覆盖的SV文件不同。


## 6. 同轮NC/MMIO Store独立cfg修复

术语沿用首章；本节cfg是一次仿真选中的运行期参数文件，issue为真实DUT发射，不表示LSQ入队。

功能与修改前行为：`fcov_r6_store_attr_nc_mmio.cfg`未设置issue使能，独立运行不继承default，导致采用默认0；LSQ能入队，但issue worker返回，不会把请求送入DUT。

修改后行为：仅在`mem_ut/ver/ut/memblock/seq/seqlib/FCOV_1014/fcov_r6_store_attr_nc_mmio.cfg`顶部补中文说明和`+MEMBLOCK_DISPATCH_ISSUE_SEQ_EN=1`。Makefile展开选定cfg，plus解析后由seq_csr_common提供冻结配置，现有issue sequence进入真实发射循环。未新增函数或状态，也没有修改上述函数内部控制流。

正确性边界：与原冻结文件逐行比较只有两行新增；其余key/权重/规模/检查原样且无重复key。2718项输入只有本runtime cfg摘要改变，SV及原freshcompile simv不变；新冻结cfg/source/运行身份保留旧证据，原seed2109265344以10000请求、100000000ns超时专项完整PASS才能验收。

责任和方案独立review为`/nfs/home/lixiangrui/.tmp/main_resume_20261201/stall187_classification_plan_cli.md`；完整波形主端补证为`/nfs/home/lixiangrui/.tmp/main_resume_20261201/stall187_npi_full.jsonl`。独立实现review已通过，报告为`/nfs/home/lixiangrui/.tmp/main_resume_20261201/stall187_implementation_cli.md`。确认仅两行新增、无重复key、其余2717项及freshcompile simv一致，允许新身份复用；原seed专项已启动，结果待收敛。本节不替代真实完成证据，也不将诊断ABORTED计为PASS。


## 7. 已完成专项与正式回归验证状态

两个SV修改经freshcompile后，fix_probe2真实DUT原seed1889741136完整10000请求1452188.400ns结束并TEST_PASS，software-only原seed19301130完成217项检查；父controller rc0、2/2 PASS、unknown0。两个MAB原seed1529478006和949912562负向仍在原时刻命中原fatal，保留RTL阻塞；DCache gap软件自测提升至UVM_LOW获得严格PASS，生产gap检查未放宽。具体证据位于`/nfs/home/lixiangrui/.tmp/main_resume_20261201/fix_probe2/results`、`negative3/results`及`gap_negative/results`。

随后正式resume32已认证4PASS；首错2140121131经独立两轮review确认W38既有MAB trigger RTL。其余resume27稳定26PASS、1ABORTED，26PASS经独立认证归账，包含1889741136再次真实通过；唯一ABORTED为第6章遗漏issue的cfg。正式累计16543，不能把已有RTL失败或受控ABORTED写成PASS。第6章最小cfg修复原seed专项仍运行，待原10000完整终态验收。


第6章最终验收：原seed2109265344完整10000请求严格PASS，1450929.000ns正常结束；controller rc0、UVM_ERROR/FATAL0、unknown0、record_infra_failure0、simv_changed0。独立终态认证为`/nfs/home/lixiangrui/.tmp/main_resume_20261201/stall187_final_certification_cli.md`，核对全部2718项来源、原始与final日志和唯一名额，结论通过。第6章此前“待结果”均为历史过程状态；最终实现与受审最小方案一致，无额外coding。本轮选定34项31PASS、3已知RTL阻塞；累计16544PASS，campaign状态STOPPED_RTL_CONFIRMED。
