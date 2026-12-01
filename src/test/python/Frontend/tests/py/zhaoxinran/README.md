# Zhaoxinran Frontend 测试目录

## 目录与入口

| 位置 | 范围 |
| --- | --- |
| `translation/` | 地址翻译、权限、PTW 时序、上下文切换和随机场景 |
| `uncache/` | InstrUncache 端口边界和 PBMT.NC 路径 |
| `mmio/` | MMIO 属性、边界、控制流、流控、flush 和 fault |
| 根目录 | bin-trace、控制流、异常、跨域恢复、VType 及相关单测 |
| `support/` | 与本目录场景耦合的准备和观察 helper |
| `../support/` | 跨目录复用的 DUT、翻译和 uncache helper |

父级 `tests/conftest.py` 为这些目录提供 fixture。
`test_bin_trace_dut.py::test_bin_trace` 是 shell runner 使用的入口。
用例和参数以当前 pytest 收集结果为准。

## Helper 维护

优先复用 `env/` 和 `../support/` 中的已有能力。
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

- `TB_SEED` 控制使用 `scenario_rng()` 的场景，seed 由 base seed、scenario key
  和 ordinal 稳定派生。
- `TB_RANDOM_NIGHTLY_SEEDS` 指定 nightly 的 seed 列表，选择和默认值见 runner
  的 `--help`。
- translation stream 使用独立的 `TB_TRANSLATION_RANDOM_SEED`，以及
  `TB_TRANSLATION_RANDOM_COUNT` 和 `TB_TRANSLATION_RANDOM_START_ORDINAL`。
  runner 的 nightly seed 列表只传给 `TB_SEED`，translation seed 需单独设置。
- `env/support/random_regression.py` 的 `record_scenario()` 记录派生 seed、
  ordinal、参数哈希和用例提供的参数。fixture 将这些记录纳入运行 metadata。

随机化时保留会改变异常类型、fault PC、请求顺序、跨 beat/跨页性质或恢复行为
的各个语义场景。场景内的地址、载荷和延迟可由 seed 派生，修改前后逐项核对
触发条件和可观察预期。

## 合并后的场景入口

共用同一激励流程和检查项的用例集中到以下入口；语义参数逐项执行，地址和
延迟继续由已有 seed 派生。首拍 denied-only 的 resend 行为单独保留。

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
| 跨 8B 正常 RVI 及第二拍异常 | `mmio/test_mmio_fetch_boundary.py::test_mmio_cross_8b_second_beat_response_modes` | `test_mmio_cross_8b_clean_rvi_requests_next_beat_and_delivers`、`test_uncache_resend_second_beat_fault_reports_exception`；保留 clean、corrupt、denied、corrupt+denied 四种参数 |
| 跨 8B 首拍 fault | `mmio/test_mmio_fetch_boundary.py::test_mmio_cross_8b_first_beat_fault_reports_without_resend` | `test_uncache_resend_first_beat_corrupt_suppresses_resend`、`test_uncache_resend_first_beat_combined_fault_suppresses_resend` |
| 页尾 RVI 拼接、半指令保持及 redirect 恢复 | `uncache/test_instr_uncache_port_boundaries.py::test_uncache_page_tail_rvi_need_resend_rechecks_next_page` | `test_mmio_page_tail_rvi_rechecks_next_page_before_delivery`、`test_mmio_page_tail_rvi_preserves_half_pc_data_and_state` |
| 非 MMIO 的 PBMT.NC 取指 | `uncache/test_instr_uncache_port_boundaries.py::test_uncache_pbmt_nc_non_mmio_uses_uncache_path` | `test_pbmt_nc_non_mmio_enters_uncache_send_path` |
| 后端取指异常重定向及恢复 | `test_redirect_flush_recovery_scenarios.py::test_rfr_s01_fault_redirect_recovery_three_fetches` | `test_backend_fault_redirect_recovery` |
| 首笔及后续 MMIO 请求背压、握手与交付 | `mmio/test_mmio_fetch_boundary.py::test_mmio_tl_a_backpressure_holds_request_until_accepted` | `test_uncache_a_ready_backpressure_holds_request`、`test_mmio_send_req_a_fire_enters_wait_resp_without_duplicate_request`、`test_mmio_send_req_with_ibuffer_ready_drives_tl_a` |
| 单 beat MMIO 响应异常 | `mmio/test_mmio_fetch_boundary.py::test_mmio_single_beat_d_response_fault_is_reported` | `test_uncache_response_fault_reports_dut_exception`；保留 corrupt-only、denied-only、corrupt+denied 三种参数 |
| 页尾首拍异常、补半与 half 状态 | `mmio/test_mmio_fetch_boundary.py::test_mmio_page_tail_first_beat_fault_preserves_resend_contract` | `test_uncache_page_tail_fault_does_not_create_half_state`；保留 corrupt、denied、corrupt+denied 三种参数，corrupt 场景检查不产生 half 状态 |
| 页尾 RVC 交付与后续 PC 推进 | `uncache/test_instr_uncache_port_boundaries.py::test_uncache_page_tail_rvc_does_not_fetch_next_page_before_delivery` | `test_mmio_page_tail_rvc_delivers_before_next_page_fetch`；保留交付前不取下一页、多周期等待无 half 状态，以及下一页 RVC 交付检查 |
| MMIO 响应预留槽、IBuffer 背压及提交门控 | `mmio/test_mmio_fetch_flow_control.py::test_mmio_wait_last_commit_holds_request_while_ibuffer_is_nonempty` | `test_mmio_backend_can_accept_rise_coincides_with_cfvec_valid`、`test_mmio_response_uses_reserved_ibuffer_slot_under_backend_pressure`、`test_uncache_mmio_commit_order_waits_last_commit` |
| backend 非空阻塞及清空后的请求释放 | `mmio/test_mmio_fetch_flow_control.py::test_mmio_wait_last_commit_keeps_request_when_backend_nonempty_and_ibuffer_empty` | `test_mmio_empty_release_enters_send_req_before_tl_a`；保留 WAIT_LAST_COMMIT、emptyAfter、SEND_REQ 和 TL-A 的顺序检查 |
| PBMT.NC 与 MMIO PMA 的两种提交门控 | `uncache/test_instr_uncache_port_boundaries.py::test_uncache_pbmt_nc_mmio_pma_second_fetch_waits_commit` | `test_pmp_mmio_with_pbmt_nc_waits_for_mmio_commit_order`；轮换 backendEmpty 阻塞和 canAccept 阻塞，保留翻译属性、无新请求、无提交及恢复检查 |
| WFI 阻塞、未握手请求撤回与提交门控 | `uncache/test_instr_uncache_port_boundaries.py::test_uncache_wfi_blocks_new_acquire_and_refill_not_safe` | `test_uncache_wfi_during_a_ready_backpressure_retracts_unaccepted_request`、`test_uncache_wfi_during_mmio_commit_gate_blocks_next_request`；保留初始 WFI、pending response 的 wfiSafe、A 请求撤回和两级门控检查 |
| flush 取消未握手的跨 8B 补取与跨页补半 | `mmio/test_mmio_fetch_flush.py::test_mmio_flush_cancels_unaccepted_8b_resend` | `test_mmio_flush_cancels_unaccepted_page_half_recheck`；两种边界均逐轮检查未握手、旧指令不交付、resending/half 清除及恢复 |
| redirect 丢弃已接受请求的正常响应 | `mmio/test_mmio_fetch_response_handoff.py::test_mmio_backend_redirect_wins_over_uncache_response` | `test_uncache_pending_response_flushed_by_redirect`；覆盖请求刚接受、响应前随机时刻、D 与 flush 同拍和 SEND_RESP 四个窗口，检查 redirect 抑制响应交付及旧路径不交付 |
| 8B 尾部 RVC 无补取及后续 PC 推进 | `mmio/test_mmio_fetch_boundary.py::test_mmio_adjacent_rvc_rvi_stream_preserves_pc_progress` | `test_mmio_rvc_at_8b_tail_advances_by_2b_without_second_beat`；RVC 首发实例从 8B 尾部启动，流中逐个检查尾部 RVC 交付早于下一 beat 请求 |

MMIO 的 IBuffer 背压和 backend 非空两个流控入口每次执行 32～48 轮阻塞与释放，并完成至少 33 笔请求和响应。
每轮使用随机响应延迟和保持周期，每四轮覆盖短/长响应与短/长背压的四种组合；指令流混合 RVC 与
不跨 8B 的 RVI，并随机化 RVI 载荷和起始地址。seed、逐轮参数及完整预期指令流
由 `record_scenario()` 记录。检查按每轮事务划分观察窗口，最后逐条核对实际接收的
PC、指令、长度和请求/响应地址顺序；背压下持续 valid 的指令不重复计为接收。

PBMT.NC 门控和 WFI 入口也各执行 32～48 轮、至少完成 33 笔请求和响应。
PBMT.NC 每两轮必测两种门控，WFI 每三轮必测未完成响应、A 通道背压和提交门控；
各组内部顺序、响应延迟和保持周期由 seed 随机化。两个入口均逐条比较实际接收的
指令及请求/响应地址顺序。这是当前合并阶段的激励规模，后续随机回归仍需扩大
跨 seed 的事务量和场景组合。

补取取消和正常响应丢弃入口各执行 32～48 轮。补取取消覆盖跨 8B 和跨页补半两种边界，
正常响应丢弃覆盖请求刚接受、响应前随机时刻、D 与 flush 同拍及 SEND_RESP 四个窗口。
每次执行必测各窗口或边界与恢复入口 0/2/4/6 字节偏移、恢复流包含或不包含跨 8B RVI 的全部组合，
组合顺序、源地址、响应延迟及指令载荷随机。补取请求 valid 后的背压保持为 0～20 周期。
每轮使用独立的两页地址区间，完成 6～10 条混合 RVC/RVI 恢复指令，逐条比较实际接收的指令，
逐笔比较请求/响应地址顺序，跨 8B RVI 的补取也纳入期望请求。每个入口至少完成 224 笔请求和响应。
每轮恢复后收齐已接受事务的响应，再复位进入下一轮，以保留原用例的初始化条件；
旧路径被 IFU 丢弃的响应单独归属，不能算作恢复指令的请求。逐轮参数、恢复指令及程序载荷哈希随 seed 一并记录。
flush 与 D 同拍、补取状态与 flush 重叠的检查统一在 pre-drive 相位读取实时 flush 别名，
避免将 agent 新驱动的 D 与尚未重新求值的内部信号组合为同拍证据。

相邻 RVC/RVI 的 PC 推进入口和 TL-A 背压入口各执行一条中途不复位的混合指令流。
每条流含 32～48 组随机片段，保证四种相邻长度组合与 0/2/4/6 字节起始偏移的全部 16 种组合，
片段顺序、后续指令长度、RVI 立即数和程序位置由 seed 随机化，每个实例至少核对 130 条指令。
所有指令保留在同一页内，跨 8B RVI 的第二拍请求计入期望序列；原有跨页专项入口继续独立验证。
相邻指令用例逐笔变化响应延迟，背压用例还对每笔首拍和补取请求施加随机保持时间，
检查 valid、地址及属性在背压期间保持稳定，放行后只握手一次且响应晚于请求。
最终逐条比较实际接受的 PC、指令和长度，并逐笔核对完整的请求/响应地址序列。
RVC 首发实例固定保留 8B 尾部启动条件，RVI 首发偏移由 seed 从 0/2/4/6 字节中选择。
两种流程都逐个检查尾部 RVC 在下一 beat 请求前交付，PC 按 2 字节推进且不产生补取；
该检查由完整指令/请求序列及交付和请求的周期顺序共同保证。
