# 最新 V2 RTL 82 个失败 seed 回归与错误分析报告

- 生成日期：2026-12-11。
- 最终状态：`STOPPED_RTL_CONFIRMED`；全部 82 个原 seed 已完成终端分类，未发现环境或 RM 责任失败。
- 权威 RTL：`/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/RTL/XiangShan_latest_v2_20261210`，HEAD `f2145ad6dd8cd2568711123c28ea5859ef1a60f6`。
- 验证 worktree：`/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/.codex_coverage_all_20261209`，归档目录 `/nfs/home/lixiangrui/.tmp/v2dut.nrM0eWtp/archive/.codex_coverage_all_20261209`，分支 `codex/coverage-all-20261209`，基线 `08e8cda5f167eb38e46f11a05fe855133f8baeb7`。
- 证据根目录：`/nfs/home/lixiangrui/.tmp/coverage_all_20261209/latest_v2_retest_20261210`。
- 用户最新授权边界：取消环境修改和 RM coding 权限；本次最终回归未再修改环境/RM/RTL 源码。

## 执行方式

前三轮依次修正了新独立 RTL 的远端路径传递和 4 处功能覆盖率绑定接口；round_003 fresh compile 通过，后续轮次复用同一编译产物。对剩余 61 个 seed 使用 `--no-monitor` 和 `--jobs 100`，每个 seed 运行到自身结束；round_009 实际峰值活跃 59，`peak_live=47`。所有轮次最终均为 `remote_unknown_jobs=0`。

编译输入冻结清单含 2738 项，SHA 在运行前后复核未变化；2009 个解析 RTL 文件全部来自上述新独立 RTL 目录。round_009 的 19 个 PASS 均满足 RC 0、`EXIT_CONFIRMED`、sequence completed、`TEST_PASS`、`$finish`、UVM error/fatal 0。

## 总结果

| 类别 | 数量 | 状态 |
|---|---:|---|
| 总 seed | 82 | 全部有终态 |
| PASS | 22 | 严格验收通过 |
| FAIL | 60 | 均有日志和 FSDB，根因已归类 |
| 环境/RM/INFRA/INCOMPLETE | 0 | 最终轮无此类责任 |

| 失败类别 | 数量 | 结论 |
|---|---:|---|
| W38 StoreMisalignBuffer trigger 元数据错误 | 57 | 历史 RTL bug 在最新 RTL 上仍未解除 |
| W50 跨 16B LD 低分片异常 VA 对齐 | 1 | 历史 RTL bug 在最新 RTL 上仍未解除 |
| W50 非终结迟到异常占位 | 2 | 新确认 RTL bug；corrupt→HWE 和 denied→AF 两种注入均触发 |

## PASS seed

| seed | task | 结果轮次 |
|---|---|---:|
| `25470419` | `case_043` | round_009 |
| `39021225` | `case_043` | round_009 |
| `123153787` | `case_043` | round_009 |
| `166672091` | `case_042` | round_009 |
| `256454284` | `case_044` | round_004 |
| `426870217` | `case_042` | round_009 |
| `495946290` | `case_043` | round_009 |
| `585538500` | `case_043` | round_009 |
| `652919525` | `case_043` | round_009 |
| `816517206` | `case_042` | round_009 |
| `882985521` | `case_042` | round_009 |
| `948879651` | `case_045` | round_008 |
| `1038138569` | `case_043` | round_009 |
| `1052127981` | `case_042` | round_009 |
| `1058228994` | `case_042` | round_009 |
| `1061969982` | `case_042` | round_009 |
| `1186321921` | `case_045` | round_009 |
| `1199921562` | `case_042` | round_009 |
| `1218652225` | `case_042` | round_009 |
| `1771405773` | `case_043` | round_009 |
| `1772650859` | `case_045` | round_008 |
| `2008840288` | `case_043` | round_009 |

严格 PASS 审计：`/nfs/home/lixiangrui/.tmp/coverage_all_20261209/latest_v2_retest_20261210/round009_pass_audit.json`。

## 57 个 W38 Store trigger 失败

这 57 个 seed 的首错都是 `INT_WB_STA0_TRIGGER_PROVENANCE`。抽检和全组核对均表现为：普通标量跨 16B Store 的有效 MAB 接收及最终 STA0 写回触发 `trigger=0`，同拍 MemTrigger action 为 `f`（None），没有 breakpoint、uncache、CBO、MMIO 或 NC 来源。父请求在 MAB 中保存了错误的早期 trigger，子拆分完成后没有回填 parent。

根因源码：

- `/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/RTL/XiangShan_latest_v2_20261210/src/main/scala/xiangshan/mem/pipeline/StoreUnit.scala:405` 将计算结果写入 `s1_out`。
- 同文件 `:440` 的 MAB enqueue 仍使用早期 `s1_in`，遗漏已经计算的 trigger action。
- `/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/RTL/XiangShan_latest_v2_20261210/src/main/scala/xiangshan/mem/lsqueue/StoreMisalignBuffer.scala:598` 最终写回复用 parent `req.uop`。

| seed | task | 首错时间/ns |
|---|---|---:|
| `3419886` | `case_205` | 2123.700 |
| `70503564` | `case_206` | 3348.100 |
| `81715284` | `case_196` | 85808.000 |
| `101690124` | `case_021` | 928.000 |
| `187576814` | `case_179` | 12642.700 |
| `222275541` | `case_206` | 12258.500 |
| `243070523` | `case_021` | 839.300 |
| `248406982` | `case_205` | 2177.800 |
| `293331384` | `case_179` | 10513.100 |
| `302823557` | `case_204` | 151023.000 |
| `310180288` | `case_204` | 121733.400 |
| `379961602` | `case_021` | 862.600 |
| `420551478` | `case_205` | 803.000 |
| `449290854` | `case_205` | 2658.200 |
| `467966575` | `case_021` | 733.000 |
| `472457201` | `case_179` | 768.500 |
| `523428839` | `case_179` | 732.700 |
| `564816163` | `case_196` | 17147.700 |
| `594604440` | `case_205` | 758.100 |
| `622295403` | `case_196` | 130503.900 |
| `705630408` | `case_206` | 28078.400 |
| `753857479` | `case_196` | 10202.800 |
| `813063468` | `case_204` | 344977.800 |
| `830997983` | `case_179` | 12208.400 |
| `877953646` | `case_196` | 180223.400 |
| `897569626` | `case_196` | 6218.700 |
| `921173491` | `case_204` | 821183.200 |
| `1035997253` | `case_021` | 3597.600 |
| `1038237702` | `case_196` | 121608.400 |
| `1049498220` | `case_206` | 3783.200 |
| `1050082005` | `case_205` | 1633.300 |
| `1122742631` | `case_206` | 3268.200 |
| `1256621840` | `case_021` | 652.700 |
| `1305943494` | `case_196` | 32287.800 |
| `1314809080` | `case_206` | 14770.650 |
| `1335842032` | `case_206` | 2340.500 |
| `1355946399` | `case_196` | 215273.300 |
| `1411109312` | `case_205` | 2273.500 |
| `1435001872` | `case_205` | 732.200 |
| `1489875760` | `case_204` | 1096448.300 |
| `1490548110` | `case_204` | 1904278.100 |
| `1509800746` | `case_204` | 682725.550 |
| `1516587528` | `case_179` | 9148.100 |
| `1534821712` | `case_021` | 792.600 |
| `1566934366` | `case_021` | 803.800 |
| `1582668975` | `case_206` | 21617.800 |
| `1614594501` | `case_204` | 869998.400 |
| `1621680021` | `case_206` | 17267.600 |
| `1623624957` | `case_205` | 882.700 |
| `1707789077` | `case_179` | 823.000 |
| `1870269970` | `case_179` | 818.200 |
| `1899855702` | `case_021` | 1882.700 |
| `1922677161` | `case_205` | 767.700 |
| `1988082340` | `case_179` | 767.300 |
| `2032805366` | `case_206` | 3568.200 |
| `2054577150` | `case_179` | 708.000 |
| `2072584490` | `case_196` | 77732.900 |

证据：round_005 的 8 个失败及 round_006 的 5 个失败已逐 seed 独立核对；round_007 的 5 个失败均完成主端波形审计；round_009 的 38 个 W38 失败已批量提取 MAB/STA0 信号，late-time outlier `1355946399` 另以窄时间窗补证。汇总证据在 `round_005_sta_wave_audit.json`、`round_006_sta_wave_audit.json`、`round_007_sta_wave_audit.json`、`round_009_sta_wave_audit.json` 和 `seed1355946399_window.csv`。

## W50 跨 16B LD 低分片异常 VA 失败

seed `1534152315` 在 142774.200 ns 首报 UID706：原 LD 低分片应上报 `0x8a31f83d`，实际上报 `0x8a31f83c`。窄窗波形显示 MAB 母请求 `req_fullva=0x8a31f83d`，低分片 payload 也一直保留 `0x8a31f83d`；分片有效返回值及后续异常缓冲/顶层输出却已是 `0x8a31f83c`。

这与已登记的 W50 低片异常的机制一致：内部对齐取数地址覆盖了异常路径应使用的原访问地址。责任源码仍位于 `/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/RTL/XiangShan_latest_v2_20261210/src/main/scala/xiangshan/mem/pipeline/LoadUnit.scala:780`、`:1024`；MAB 构造在 `/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/RTL/XiangShan_latest_v2_20261210/src/main/scala/xiangshan/mem/lsqueue/LoadMisalignBuffer.scala:431`。

证据：`/nfs/home/lixiangrui/.tmp/coverage_all_20261209/latest_v2_retest_20261210/seed1534152315_low_split.csv`、`round_009/status/seed_1534152315.final.log`。额外定向诊断 seed `302823557` 已在 hard X/Z 开启下独立复现同根，两轮 review 见 `low_split_latest_review_a.md` 和 `low_split_latest_review_b.md`。

## W50 非终结迟到异常占位

### seed 1301893402：corrupt→HWE

357860.600 ns，ROB0/2/UID2242 的 fast replay 因 DCache 不 ready 被取消：`safe_writeback=0`、`ldout.valid=0`、`final_exception=0`，但 delayed corrupt 仍把 HWE 送到有效 `lsq.ldin`。异常缓冲随后保存该 ROB 和 VA；同一 Load 正常重放写回并提交后，旧记录仍存在，年轻 UID2243 在 357948.600 ns 误报 old VA `0x8847fbc0`，期望 `0x856db940`。

### seed 1210796862：denied→AF

1329805.700 ns，ROB0/97/UID8151 的 fast replay 因 DCache 不 ready 和 bank conflict 被取消：`safe_writeback=0`、`ldout.valid=0`、`final_exception=0`，但 delayed denied 仍把 AF 送到有效 `lsq.ldin`。异常缓冲在 1329810.700 ns 接收该未终结记录，1329815.700 ns 完成保存；同一 Load 在 1329835.700 ns 正常写回并提交。1329880.700 ns UID8153 的 redirect 只能清除自身及更年轻项，不能清除更老的 ROB0/97。1329893.700 ns 起 10 个不同 fault 均误报 old VA `0x8f8e1b80`，代表期望值为 `0x8e534e00`。

两轮独立 review 均确认 denied 与 corrupt 属同一资格缺陷：`LoadUnit.scala:1615` 保留 canceled fast replay 的 LQ replay 入口，但 `:1666`、`:1667` 的 delayed denied/corrupt 合成没有使用终结写回资格，`:1728` 又把带异常的 uop 赋给 LQ 输入；`LoadExceptionBuffer.scala:55`、`:89` 因而建立持久异常项，只按 redirect 清理。`pendingPtrNext` 已验证能正常推进，redirect 也确实到达缓冲；问题不是 RM 采样或 ROB 指针适配。

独立证据：`seed121_review_a.log`、`seed121_review_b.log`、`latest_fail_review_a.md`、`latest_fail_review_b.md`、`seed1210796862_window.csv`、`seed1210796862_source_exceptions.csv`。

## 旧 W48 fast replay fullva bug 的新版结果

| seed | 新版结果 | 与 W48 fullva bug 的关系 |
|---|---|---|
| `1301893402` | FAIL | 局部 fast replay fullva 路径正确，但被 W50 非终结异常占位提前阻塞 |
| `585538500` | PASS | 严格通过 |
| `256454284` | PASS | 严格通过 |
| `1772650859` | PASS | 重跑后 RC 0 严格通过 |
| `1614594501` | FAIL | 被 W38 Store trigger 提前阻塞，未观察到 W48 fullva 错误 |

因此，新版本未再复现 W48 的“同请求 fast replay 取年轻请求 TLB fullva”机制；但这 5 个 seed 中有 2 个仍因其他已确认 RTL bug 失败，不能把全部 seed 宣称 PASS。

## 责任与修复边界

- 57 个 W38 失败为 StoreUnit→MAB parent trigger 元数据错误。
- 1 个 W50 失败为 LoadMisalignBuffer 低片内部对齐地址覆盖异常 VA。
- 2 个 W50 失败为 LoadUnit delayed denied/corrupt 异常资格错误导致 LQ 异常缓冲非终结占位。
- 没有证据支持 RM、driver/monitor、pendingPtrNext 适配、ROB 环形指针或远端基础设施责任。
- 用户已取消环境与 RM coding 权限，本报告没有修改相关代码。RTL 也未修改。

## 结论

82 个原 seed 已全部完成仿真测试：22 PASS、60 FAIL。60 个 FAIL 全部归入三项已确认 RTL 缺陷，最终 campaign 状态为 `STOPPED_RTL_CONFIRMED`。当前需要由 RTL owner 修复 W38 trigger 元数据、W50 低片异常 VA 和 W50 非终结异常占位；修复后应使用对应原 seed 和原业务参数重新编译复测。
