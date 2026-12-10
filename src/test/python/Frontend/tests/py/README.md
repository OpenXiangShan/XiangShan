# Frontend Python 测试目录

## 目录与入口

| 位置 | 范围 |
| --- | --- |
| `translation/` | 地址翻译、权限、PTW 时序、上下文切换和随机场景 |
| `uncache/` | InstrUncache 端口边界和 PBMT.NC 路径 |
| `mmio/` | MMIO 属性、边界、控制流、流控、flush 和 fault |
| `bpu/` | 分支控制流和 RAS 场景 |
| `ifu/` | 取指异常和 Trigger 场景 |
| `ibuffer/` | 指令交付、压缩指令展开和背压 |
| `vtype/` | 向量配置跟踪、提交和恢复 |
| `frontend/` | WFI、redirect、flush 和跨模块恢复 |
| `bin_trace/` | bin-trace shell runner 的 pytest 入口 |
| `icache/` | ICache 定向、随机和单元测试 |
| `environment/` | 不依赖真实 DUT 的环境、模型及场景生成单测 |
| `jiabowen/` | 尚保留原目录的 IFU/BPU 集成和覆盖用例 |
| `<模块或功能>/support.py` | 与对应功能场景耦合的准备和观察 helper |
| `support/` | 跨目录复用的 DUT、翻译和 uncache helper |

新增 Python 用例按模块或功能归类；环境和模型单测放入 `environment/`。
父级 `tests/conftest.py` 提供路径初始化，DUT 和环境 fixture 由 `Frontend_api` / `Frontend_env` 导出。
`bin_trace/test_bin_trace_dut.py::test_bin_trace` 是 shell runner 使用的入口，
通过 `scripts/run_bin_trace_pipeline.sh` 或 `scripts/run_bin_trace_suite.sh` 执行。
用例和参数以当前 pytest 收集结果为准。

测试文件、函数和 helper 按功能、场景或检查目标命名，不把指令数、请求数、
seed、具体地址、延迟等可调取值写进名称；这些信息保留在参数和运行记录中。
跨页、跨 beat、fault 来源和恢复路径等影响预期行为的语义条件仍应明确。

## Helper 维护

优先复用 `env/` 和 `support/` 中的已有能力。
`dut_support.py` 提供通用信号查找和有界等待，`translation_scenarios.py`、
`translation_faults.py` 和 `uncache_scenarios.py` 提供对应场景的公共准备与检查。
具体 pytest 测试、场景期望及单文件 helper 保留在所属模块。
跨文件复用使用普通场景函数，pytest marker 放在测试入口上。

测试模块本地读取 `TB_ENABLE_DUT_TESTS`，保持各入口的 DUT gate。
移动或复用 helper 时核对返回值、随机调用顺序、reset/时钟副作用、observer
注册顺序、采样阶段、超时和断言语义。

## 可复现随机回归

在仓库根目录运行 smoke 或 nightly。runner 调用
`run_pytest_with_log.sh`，启用 DUT 测试，并为日志和运行产物分配独立目录。
nightly 会继续执行剩余 seed，任一 seed 失败时最终返回非零。

```bash
src/test/python/Frontend/scripts/run_random_regression_suite.sh smoke
src/test/python/Frontend/scripts/run_random_regression_suite.sh nightly
```

- `TB_SEED` 控制使用 `scenario_rng()` 的场景。pytest 自动提供相对 Frontend
  根目录的测试文件、函数和参数组合身份；seed 由该身份、局部场景标签、base seed
  和 ordinal 稳定派生。用例不再手写完整 key，普通激励直接使用 `scenario_rng()`，
  独立随机流仅传 `pc`、`timing`、`recovery` 等标签。
- `TB_RANDOM_NIGHTLY_SEEDS` 指定 nightly 的 seed 列表，选择和默认值见 runner
  的 `--help`。
- translation stream 使用独立的 `TB_TRANSLATION_RANDOM_SEED`，以及
  `TB_TRANSLATION_RANDOM_COUNT` 和 `TB_TRANSLATION_RANDOM_START_ORDINAL`。
  runner 的 nightly seed 列表只传给 `TB_SEED`，translation seed 需单独设置。
  每个 ordinal 保留原权限/异常探测，并补充相同翻译配置下的独立正常交付阶段，
  实际比较 2048～3072 条随机 RVC/RVI 的 PC、编码、长度、顺序和异常位，
  同时施加分段背压与随机 PTW 时序。阶段间复位，不作为无复位恢复流；
  `.translation-stream.json` 保存已完成阶段及实际比较数量。
- `env/support/random_regression.py` 的 `record_scenario()` 自动组成完整 key，
  记录测试身份、局部标签、派生 seed、ordinal、参数哈希和用例提供的参数。
  生成与记录必须使用相同标签和 ordinal；fixture 将这些记录纳入运行 metadata。
- 有波形产物路径的用例会在每次记录计划时同步写入 `.scenarios.jsonl`，
  fixture 结束时独立写入 `.run.json`。这两个文件不依赖功能覆盖率或 INFO 日志，
  前者保留驱动前的随机计划，后者记录用例结果、初始化和检查摘要。
- 场景标识按功能和行为组织，不包含个人目录前缀。
  测试改名、参数 ID 或标签变更会改变同一基础 seed 的激励，历史记录需使用对应版本重放。
  离线调用须通过 `env.support.random_regression.scenario_test_context()` 显式绑定测试身份，
  不从调用栈或缺省全局身份推断。

随机化时保留会改变异常类型、fault PC、请求顺序、跨 beat/跨页性质或恢复行为
的各个语义场景。场景内的地址、载荷和延迟可由 seed 派生，修改前后逐项核对
触发条件和可观察预期。

VType 一般随机流使用单一行为入口，不按随机样本序号重复列出测试。
每次必含两种立即数配置指令及各自保留位非法形式之间的全部相邻转换，
随机化编码、配置顺序、指令间隔和背压，逐条检查几千条实际接收的指令及 VType 状态。
特定反馈、同拍优先级和恢复专项独立保留。

## 随机流程与专项检查

MMIO 请求、响应和恢复阶段由连续随机流组合验证，关键条件每次必测。
跨页翻译、权限、backend 门控及自然 checker redirect 等独立检查保留专项入口。

地址合法性与高位边界共 19 个测试点、32 个参数场景：合法边界入口为
`translation/test_address_translation_normal.py::test_address_boundary_legal_fetch`；
非规范地址、越界和跨界 RVI 入口在 `translation/test_address_translation_fault.py`。
这些场景共用 `TranslationScenarioBuilder`、cfVec/GPA 采样和异常 FTQ 身份检查，
跨界 RVI 复用现有跨页指令生成器。仅高 GPA 反压与恢复保留在
`translation/test_address_translation_boundaries.py`。地址通过低地址 JALR 的
source-bound redirect 进入；51 位目标由公共 backend 接口驱动。
各场景在波形旁保存 `.address-boundary.json`，用于核对预检、翻译响应、异常归属及交付。

| 场景 | 保留入口 | 合并的原入口 |
| --- | --- | --- |
| MMIO 连续请求流程 | `mmio/test_mmio_fetch_boundary.py::test_mmio_fetch_stream` | 接管相邻长度、尾部 RVC、A 背压、单拍/跨 8B 响应、异常优先级、控制流分类，以及未握手请求和提交等待的 redirect 取消检查 |
| 页尾首拍异常、补半与 half 状态 | `mmio/test_mmio_fetch_boundary.py::test_mmio_page_tail_first_beat_fault_preserves_resend_contract` | 独立保留复位后首条跨页 RVI 的 corrupt、denied、corrupt+denied 三种条件；denied-only 检查重新取页并完成拼接，corrupt 检查不产生 half 状态 |
| 页尾 RVI 拼接、半指令保持及 redirect 恢复 | `uncache/test_instr_uncache_port_boundaries.py::test_uncache_page_tail_rvi_need_resend_rechecks_next_page` | `test_mmio_page_tail_rvi_rechecks_next_page_before_delivery`、`test_mmio_page_tail_rvi_preserves_half_pc_data_and_state` |
| 非 MMIO 的 PBMT.NC 取指 | `uncache/test_instr_uncache_port_boundaries.py::test_uncache_pbmt_nc_non_mmio_uses_uncache_path` | `test_pbmt_nc_non_mmio_enters_uncache_send_path` |
| 后端取指异常重定向及恢复 | `frontend/test_redirect_flush_recovery_scenarios.py::test_rfr_s01_fault_redirect_main_fetch_recovery` | `test_backend_fault_redirect_recovery` |
| 页尾 RVC 交付与后续 PC 推进 | `uncache/test_instr_uncache_port_boundaries.py::test_uncache_page_tail_rvc_does_not_fetch_next_page_before_delivery` | `test_mmio_page_tail_rvc_delivers_before_next_page_fetch`；保留交付前不取下一页、多周期等待无 half 状态，以及下一页 RVC 交付检查 |
| MMIO 提交门控、响应预留槽与接收边沿 | `mmio/test_mmio_fetch_flow_control.py::test_mmio_commit_gate_stream` | 合并 IBuffer 非空阻塞、backend 非空而 IBuffer 为空时的阻塞、无 cfVec 时 canAccept 下降三种流程；保留 WAIT_LAST_COMMIT、emptyAfter、SEND_REQ、TL-A 顺序及 canAccept 上升时 cfVec 有效检查 |
| PBMT.NC 与 MMIO PMA 的两种提交门控 | `uncache/test_instr_uncache_port_boundaries.py::test_uncache_pbmt_nc_mmio_pma_second_fetch_waits_commit` | `test_pmp_mmio_with_pbmt_nc_waits_for_mmio_commit_order`；轮换 backendEmpty 阻塞和 canAccept 阻塞，保留翻译属性、无新请求、无提交及恢复检查 |
| WFI 阻塞、未握手请求撤回与提交门控 | `uncache/test_instr_uncache_port_boundaries.py::test_uncache_wfi_blocks_new_acquire_and_refill_not_safe` | `test_uncache_wfi_during_a_ready_backpressure_retracts_unaccepted_request`、`test_uncache_wfi_during_mmio_commit_gate_blocks_next_request`；保留初始 WFI、pending response 的 wfiSafe、A 请求撤回和两级门控检查 |
| flush 取消未握手的跨 8B 补取与跨页补半 | `mmio/test_mmio_fetch_flush.py::test_mmio_flush_cancels_unaccepted_8b_resend` | `test_mmio_flush_cancels_unaccepted_page_half_recheck`；两种边界均逐轮检查未握手、旧指令不交付、resending/half 清除及恢复 |
| redirect 丢弃已接受请求的正常响应 | `mmio/test_mmio_fetch_response_handoff.py::test_mmio_backend_redirect_wins_over_uncache_response` | `test_uncache_pending_response_flushed_by_redirect`、`test_mmio_d_response_coincides_with_ifu_flush`；覆盖请求刚接受、响应前随机时刻、D 与 flush 同拍、SEND_RESP 及 uncacheFinish 五个窗口，检查 redirect 抑制响应交付及旧路径不交付 |

MMIO 提交门控流每次执行 32～48 轮，随机混合三种门控；每轮释放后连续完成
64～96 条混合 RVC/RVI 指令，至少核对 2049 条实际接收的指令及对应请求和响应。
每种门控保留独立的首发参数场景，后续轮次不复位。IBuffer 和 backend 门控的
短/长响应与短/长保持四种组合每次必测，无 cfVec 时的 canAccept 下降安排在长响应窗口。
只在门控检查窗口采样内部状态，连续段仍始终检查实际交付及公共协议、指令 checker。
最终逐条核对 PC、指令、长度及完整请求/响应地址顺序，背压期间持续 valid 不重复计数。
波形旁 `.flow.json` 保存 seed、完整计划、逐轮时序、实际交付和完成统计。

PBMT.NC 与 MMIO PMA 门控入口执行 32～48 轮，每两轮必测两种门控，
每次释放后完成 64～96 条随机 RVC/RVI 指令，至少比较 2049 条实际接收指令及等量请求/响应。
程序允许多页非连续物理映射，逐笔核对物理请求地址及 NC/MMIO 属性；门控轮次间不复位。
WFI 入口保持现有 32～48 轮、至少 33 笔请求和响应，不属于本次改造范围。

NC 混合流检查 2048～3072 条实际接收的随机 RVC/RVI 指令，保证四种相邻长度转换，
随机化分段背压和响应延迟；每条指令比较 PC、展开编码、长度和异常，
多页物理请求以及跨 beat/page RVI 的补取逐笔核对。
MMIO 非尾部 RVI 流在 8～12 个不同页面间以程序 JAL 衔接，每页随机 256～384 条 RVI，
保证 0/2/4 字节偏移，逐条核对指令及对应请求窗口，至少检查 2048 条目标 RVI。

补取取消入口执行 32～48 轮，覆盖跨 8B 和跨页补半两种边界；正常响应丢弃执行
40～48 轮，覆盖请求刚接受、响应前随机时刻、D 与 flush 同拍、SEND_RESP 及 uncacheFinish 五个窗口。
每次执行必测各窗口或边界与恢复入口 0/2/4/6 字节偏移、恢复流包含或不包含跨 8B RVI 的全部组合，
组合顺序、源地址、响应延迟及指令载荷随机。补取请求 valid 后的背压保持为 0～20 周期。
每轮使用独立的两页地址区间，完成 64～96 条混合 RVC/RVI 恢复指令，逐条比较实际接收的指令，
逐笔比较请求/响应地址顺序，跨 8B RVI 的补取也纳入期望请求。
每个入口至少比较 2048 条恢复指令并完成 2080 笔请求和响应。
每轮恢复后收齐已接受事务的响应，再复位进入下一轮，以保留原用例的初始化条件；
旧路径被 IFU 丢弃的响应单独归属，不能算作恢复指令的请求。逐轮参数、恢复指令及程序载荷哈希随 seed 一并记录。
flush 与 D 同拍、补取状态与 flush 重叠的检查统一在 pre-drive 相位读取实时 flush 别名，
避免将 agent 新驱动的 D 与尚未重新求值的内部信号组合为同拍证据。

`test_mmio_fetch_stream` 每个实例仅初始化一次，完成 32～48 轮取指与恢复。
每轮有至少 64 条连续混合 RVC/RVI 前缀和一个目标事务，至少实际比较 2048 条指令；单拍、跨 8B 的正常/错误响应，以及
提交等待中的取消条件均按 seed 打乱，每次执行保证覆盖全部规定模式。
前缀保证四种相邻长度组合与 0/2/4/6 字节偏移的全部 16 种组合，指令长度、RVI 立即数、
地址、逐笔响应延迟、零/短/长 A 背压及交付等待均由 seed 决定。

首笔未握手请求的取消安排在首次交付前，保留原有初始化条件；首条实际交付指令保留 RVC、RVI、
branch、JAL 和 JALR 五种条件，同一个后续流程覆盖所有请求阶段。正常片段用程序中的 JAL
衔接到下一片段，并以有效 CFI 的 FTQ 来源执行重定向，提交等待取消则使用尚未提交的普通指令来源。
错误响应逐项检查异常 PC 和 denied/corrupt 优先级；
异常处理期间保持 backend busy，安静窗口保持 A ready，以检查没有非法补取，之后由异常来源的
FTQ 身份发起 trap-handler redirect，继续取指。当前 backend 模型会记录背压期间持续 valid 的
cfVec，source-bound redirect 的异常源、CFI 和提交等待源保持不加交付背压，以满足唯一来源约束；
普通指令的交付背压继续随机，错误响应及其 A 通道背压和响应延迟也继续随机。
取消后的旧 A payload 若仍需排空，逐笔单独归属并禁止交付。最终核对完整的正常指令、异常和请求/响应序列，
逐个检查尾部 RVC 先交付再请求下一 beat，最后还需完成一段恢复指令流。seed、所有阶段参数及载荷哈希统一记录。

跨页首发涉及半指令交接及独立的 FTQ 提交边界，保留专项入口，不在该连续流中插入人工重取。
跨页正常拼接与恢复继续由 `test_uncache_page_tail_rvi_need_resend_rechecks_next_page` 等专项用例检查。

## 混合取指异常与恢复

`translation/test_fetch_fault_mixed_stream.py::test_fetch_fault_mixed_stream`
在同一次初始化后执行 IAF、IPF、IGPF 的三种单类、三种两类和一种三类组合。
七种组合每次都执行，组合顺序、各组合 32～48 次异常的排列、正常 RVC/RVI 指令间隔、
编码、PTW 延迟及请求背压、ICache 命中和缺失时序、后端保持及恢复延迟由 `TB_SEED` 派生。
每种组合包含所有有序异常转换，包括同类重复；每笔事务只触发一种异常。

通过条件按后端实际接收的指令计数：每种组合至少比较 1024 条正常指令，
全部组合至少 7168 条，最后再比较 1024 条连续恢复指令。每次异常检查精确 PC、异常位、
PTW 响应来源；IGPF 还检查 GPA 写入和 FTQ 身份。恢复使用异常来源的 FTQ 身份发起
trap-handler redirect，轮次间不复位。单阶段翻译 oracle 不用于整段混合流，
该用例逐笔核对实际交付，保留公共 PTW、指令和恢复检查；生成的程序长度和预取请求不代替完成量。

波形旁的 `.fault-mix.json` 保存 seed、完整计划、实际交付、逐轮异常和恢复、PTW 响应、
请求统计、复位次数及各组合已检查指令数。此入口不替代跨页、首发和同拍等独立定向条件。
