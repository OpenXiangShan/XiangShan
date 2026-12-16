# MemBlock 覆盖率闭环失败用例分类记录

> 2026-12-15 补测更新：DCacheCtrl 两项归 RM，其中 261212521 用已有修正复测通过，261211170 的窄读仍未支持。S05 和 S09 的首错归测试框架。详见[W51 责任记录](/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/.codex_atomic_sta1_20261211/AI_DOC/buglist/rm/v2/rm_buglist_2026-W51_20261214.md)。下文保留 12 月 14 日初筛结论。

**状态**：覆盖率闭环继续；未确认责任的失败保持 `PAUSED_ANALYSIS`，不计入 PASS 覆盖。  
**版本/分支**：V2 / `codex/atomic-sta1-20261211`  
**验证提交**：`eacc477820a0a1dc3eaf09b1b5ebe292f3564249`  
**RTL 提交**：`015cc225bb165353b4deab0673ba0fbfe4643587`  
**记录日期**：2026-12-14

## 判定口径

本记录按失败 seed 去重，不把联停产生的 `ABORTED` 作为独立根因。UVM/RM 报错只说明检查路径发现问题，不能直接等同 RTL 缺陷。证据不足时保留原始失败结果、日志、配置和波形（若有），不新增“已确认 RTL Bug”章节；FAIL 与 ABORTED 均不纳入 PASS-only 覆盖并集。调查与覆盖闭环并行，除非满足项目规则中的 `STOPPED_RTL_CONFIRMED` 条件，否则不因这些未决项停止其他覆盖场景。

## 失败清单与当前分类

| 用例 / seed | 首个失败现象 | 当前分类 | 覆盖处理 |
|---|---|---|---|
| `cov_sbuffer_revisit_inflight` / `261211209` | MAB 入队时 StoreTrigger 元数据丢失，后续 STA0 有效写回 trigger 错误；checker 报 `INT_WB_STA0_TRIGGER_PROVENANCE`。 | **已知 RTL 问题再次复现**，属于 W38 已有章节，不是新缺陷。 | FAIL 不计覆盖；W38 Buglist 章节已补充本轮逐拍证据。 |
| `cov_sbuffer_revisit_inflight` / `261211210` | `788.200ns` 报 `INT_WB_STA0_TRIGGER_PROVENANCE`，STA0 trigger 为 0 且无 breakpoint。 | **疑似同一已知 RTL 问题，单 seed 证据不足以单独确认**；没有找到该 seed 的波形或逐拍 MAB 入队证据。 | FAIL 不计覆盖；不另建 Buglist。可沿用 261211209 已确认归因作为候选，不宣称 210 已独立波形复核。 |
| `cov_store_misalign_second_page_replay` / `261212601` | 运行到 `100,000,000ns` 触发 `[PH_TIMEOUT]`；日志显示大量重复 STA 发射、tombstone 与 writeback 状态记录。 | **证据不足**。当前不能判断是 DUT 重放未收敛、sequence/responder 事件循环，还是 RM/环境状态未完成。 | FAIL 不计覆盖；seed 602/603 为联停 ABORTED，也不计覆盖。保持 `PAUSED_ANALYSIS`。 |
| `cov_dcachectrl_line` / `261212521` | 三项 DCacheCtrl 设备访问比较（含 SD）通过；随后 Uncache observer 报“内部 Store D 消费缺少外 D source generation”，结束时另报残留 owner。 | **RM/观察器关联候选，证据不足，非已确认 RTL bug**。独立 reviewer 认为更像专用内部 D 路径未被 observer 正确识别，但无波形无法证明首错事件身份。 | FAIL 不计覆盖。独立审核记录见 `/nfs/home/lixiangrui/.tmp/memblock_uncache_failure_review_20261214.md`。 |
| `dcache_ctrl_read` / `261211170` | UID0 Load `VA=0x8000001c` 翻译到 `PA=0x3802201c` 后，RM 报 Uncache D-error ledger 不可用；结束时 8 项未比较/未消费。 | **RM/配置集成候选，证据不足，非已确认 RTL bug**。日志没有说明访问实际走通用 Uncache 还是 DCacheCtrl 设备路径。 | FAIL 不计覆盖。独立审核记录见 `/nfs/home/lixiangrui/.tmp/memblock_uncache_failure_review_20261214.md`。 |
| `soft_test_tc_lsq_amo_admission` / `261212557` | `110.900–155.900ns` 连续 10 次 `RM_CACHE_ERROR_CONTROL`，指出 `cache_error_enable` 采样含 X/Z 或缺少身份；错误来自 `memblock_sync_pkg::publish_cache_error_control()`。 | **验证环境/soft-test 控制输入候选，责任未完全确认；没有 DUT 访存 mismatch 或 RTL assertion 证据**。该检查针对 CSR 输入采样，需确认 soft testcase 是否驱动了该接口，以及 CSR agent monitor 的复位/采样时序。 | FAIL 不计覆盖；不登记 RTL Bug。 |

## 关键证据与流程解释

### Uncache / DCacheCtrl 两项

`dcachectrl_line` 的设备模型分别在对应 ROB 写回处检查真实内部 A/D 与寄存器效果；日志记录 UID0 LD 和 UID1 SD 均通过。之后，通用 Uncache observer 在内部 D 消费阶段要求此前存在同 source 的外部 D generation。由于当前运行未开启波形，无法确认触发该检查的 ConsumeD 属于哪个 UID、source、slot、地址或设备事务，也无法确认 DCacheCtrl 特例识别条件为何没有接管该事件。因此最早可见错误是 RM observer 的归属/关联检查，而不是 DUT 已被证明的错误响应。

`dcache_ctrl_read` 的首错发生在 RM 对已提交 Load 应用 Uncache D-error 期望时。RM 查询不到该地址对应的 ledger，`not_ready=0`、`identity_mismatch=0`、`address_mismatch=0`；随后未比较计数增长是该首错的传播结果。地址落入 DCacheCtrl 设备窗口，但缺少请求与响应波形、运行时模型宏及设备模型选择记录，不能区分 RM ledger 缺项和配置/模型路径不匹配。

### S05 soft testcase

该 seed 由 `s05_soft` 任务使用 testcase `soft_test_tc_lsq_amo_admission`。日志最早错误不是 AMO 结果比较，而是在 CSR monitor 逐拍发布 `io_ooo_to_mem_csrCtrl_cache_error_enable` 时，公共同步包发现采样身份为零或输入含 X/Z。对应生产路径为 `csr_ctrl_agent_agent_monitor::mon_data()` 分配全局 sample 后调用 `publish_cache_error_control()`；测试错误不证明 DUT 对 AMO 的行为异常。当前可见日志只有错误信息，没有记录 X/Z 位值、CSR 接口驱动者及 reset epoch，因此尚不能确定是 soft test 未驱动 CSR、接线/force 未生效，还是监控采样落在复位边界。

### STA0 两个 seed

261211209 已由波形逐拍确认是 StoreUnit 到 MAB parent 入队时 trigger 元数据从 `None=0xf` 丢失，后续有效 STA0 写回携带错误 parent 字段；这是 W38 已有 RTL 缺陷的再次复现。261211210 只有同类 provenance checker 错误，尚无独立波形/请求身份因果链，故暂列同根因候选，不重复登记为新问题。详细历史流程与证据见 W38 Buglist 章节及 `memblock_scalar_line_closure_20261211.md`。

### S09 超时

`[PH_TIMEOUT]` 是运行超时分类，不是数据/异常 mismatch。日志体积很大且重复记录显示存在长期无进展活动，但仅凭大量重复计数不能判断是哪一层反复驱动。后续若继续分析，需围绕同一 split Store 子请求对齐 `req.fire`、L2TLB token 接受/完成、`need_replay`、StoreMisalignBuffer `curPtr/unSentStores` 与 ROB/epoch；在补足该因果链前维持 `PAUSED_ANALYSIS`，不要用延长 timeout 或替换 seed 将它变成 PASS。

## 补证与处置

- S09：保留原始日志；选择首个形成重复循环的 UID/ROB 和子请求，提取有限窗口事务身份与 replay 状态。若日志无法恢复首个循环起点，再对原 seed 做受控波形复现。
- DCacheCtrl 两项：优先补取原 seed 的内部 A/D、Uncache source、ConsumeD、slot、owner、sample_seq 和运行时 RM 宏证据；若需重跑，保持原 testcase/config/seed，只改变诊断波形/日志选项，并保存独立结果目录。
- S05：只需查明复位退出后 `cache_error_enable` 实际接口值和其驱动路径；若 soft test 本意不覆盖该 DUT 输入，应在责任 review 中确认这是测试框架隔离边界问题，而不是将检查降级掩盖 X/Z。
- STA0 261211210：只有在需要独立确认该 seed 的具体流程时才对原 seed 复现；不影响继续覆盖其他目标。
- 上述诊断工作均与已审核覆盖场景分开记账。只有 PASS 并经固定排除口径 URG 确认目标行新增后，才能计入覆盖闭环。

## 审核状态

- `cov_sbuffer_revisit_inflight` 261211209：已有独立责任分类及波形复核，确认属于 W38 已有 RTL 根因。
- `cov_dcachectrl_line` 261212521 与 `dcache_ctrl_read` 261211170：独立审核结论为证据不足；没有确认 RTL 问题，维持 `PAUSED_ANALYSIS`。
- S09 261212601、soft S05 261212557、STA0 261211210：当前记录仅做日志/源码初筛，尚无针对各自首错的可见独立责任分类结论；不登记 Buglist。
- 本文只记录分析和未决项；不修改 RTL、RM、测试框架，不改变已运行覆盖结果。
