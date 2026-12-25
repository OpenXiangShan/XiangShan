# jiabowen 设计验证入口

从仓库根使用 pytest 8.2+ 的参数文件。个人设计批不要直接传整个目录：目录中还保留模型、工具、反例和设计源码合同测试。清单不改公共 pytest 行为，不授权执行 DUT。

|入口|用途|验收|
|---|---|---|
|[refresh-abi.args](refresh-abi.args)|每个新设计版本一次，Verilator，关闭 DUT|读当前信号清单、生成 RTL 和源码，核对 ICache、双块、预解码、重定向、异常、Trigger、IBuffer 接口。不可代替 SDK 真实可读性检查。|
|[refresh-dut.args](refresh-dut.args)|静态检查后的小批实测|依次检查复位清零、顺序 PC、双块背压下载荷稳定与唯一握手、错误预测恢复、Cacheable/NC/MMIO 路径切换。首败停，跳过不能算通过。|
|[coverage.args](coverage.args)|日常面向测试点的设计回归|只选真实 DUT 且声明 funcov_bins 或 funcov_tps 的节点，排除 funcov_closure_pending 和无条件 skip。每个映射仍需与当前测试点和 pilot 核对。|
|[dut.args](dut.args)|完整个人 DUT 盘点或经审定的扩展回归|用公共 --frontend-dut-only 选择，含未标注对照、诊断、能力探测及待支持项。常规执行另加 -m "not funcov_closure_pending and not skip"。|

只检查选择结果，不运行仿真：

```bash
J=src/test/python/Frontend/tests/py/jiabowen
TB_FRONTEND_SIM=verilator TB_ENABLE_DUT_TESTS=0 python -m pytest -q --collect-only "@$J/refresh-abi.args"
TB_FRONTEND_SIM=verilator TB_ENABLE_DUT_TESTS=1 python -m pytest -q --collect-only "@$J/refresh-dut.args"
TB_FRONTEND_SIM=verilator TB_ENABLE_DUT_TESTS=1 python -m pytest -q --collect-only "@$J/coverage.args"
TB_FRONTEND_SIM=verilator TB_ENABLE_DUT_TESTS=1 python -m pytest -q --collect-only "@$J/dut.args"
```

- 换版先核对 manifest、设计源码、默认 build-frontend/rtl 和 pylib-verilator 对应同版。部分检查直接读默认链接；仅设置 manifest 路径不能切换它们。个人冒烟不替代[公共构建验收](../../../scripts/DUT_BUILD_WORKFLOW.md)。
- 真实运行由 coord 审核选集、授权并串行执行，使用独立产物根。三个 DUT 入口是重叠集合，不依次全跑。相同设计、测试、环境、配置和 seed 下已有合格证据时，按完整 nodeid 从计划中扣除已验节点。禁止将已有证据记作新增实测。
- 修改 checker、采样器、映射或工具时按依赖跑相关离线测试；涉及设计语义的源码合同按模块变化复核。混合文件按节点选择，不按文件后缀裁剪。新增关键负例保留，但不随 DUT seed 重跑。
- 无条件跳过的 miss_hit-0 仍在完整清单中。恢复第一个请求 miss、第二个请求 hit 的驻留控制并验证后，去掉该参数的 skip 即可重新入选。不要排除 skipif，常规 DUT 节点用它检查开关；运行时的跳过仍须单列。
- 新增设计场景应绑定有效叶测试点或功能 bin；对照参数单独标识，不继承正例命中。检查实际激励、事务身份、时序、结果和禁止行为，留存运行证据。仅有标记、波形或 pytest PASS 不算正式功能覆盖命中。

## 每日随机回归

在个人目录增加随机 DUT 测试时，在测试函数里直接调用 `scenario_rng(label)` 和 `record_scenario(...)`。用返回的 rng 改变指令、地址、反压或故障位置，记录足以重放的参数。若调用封装在 helper 中，测试函数命名为 `test_daily_random_*`，helper 同样要记录场景。用 `funcov_tps` 或 `funcov_bins` 标明目标。生成清单时逐参数收集，排除静态 skip、布尔真 skipif、xfail 和待关闭用例。仅有固定 seed 或环境默认抖动的定向用例保留在换版和专项回归。

在仓库根使用 mcpgateway Python。日期默认按北京时间，默认每天 3 轮，seed 为年月日加两位轮次。同日重放沿用原表。以下命令只生成清单，输出目录须为新目录。

```bash
export TMPDIR="$HOME/.tmp"
J=src/test/python/Frontend/tests/py/jiabowen
OUT="$PWD/.cache/daily-random/20261225-01"
python -B "$J/daily_random.py" --date 2026-12-25 --output "$OUT"
```

`plan.csv` 每行是一对 nodeid 和 TB_SEED，另含用例文件 SHA256 与目标。`nodes.args` 从 Frontend 目录使用，适合 pytest 收集核对。每次排期重新生成，核对选例增减。新用例丢失、跳过、同 seed 参数变化或换 seed 后只有随机数值本身变化时逐项复查。

W4 确认版本和批次，W6 按表串行执行。同一批固定 DUT manifest、验证基线和用例文件。每行使用独立进程、运行目录和 TB_RUN_ID，保留 CHECK_RECORD.json、case/waveform.run.json、case/waveform.scenarios.jsonl、JUnit、日志和波形。跑失败时按原版本、节点和 TB_SEED 在新目录复现。保留第一次失败和未跑项。每日汇总以实际观测的场景组合、独立失败及可复现 seed 为主。

将 W6 单节点运行目录作为 `--results` 的独立参数。下例的 RUNS 为本批运行目录的父目录。汇总核对 W6 结果、测试身份、随机参数与 seed。返回值 0 表示表内均通过，1 表示有失败或缺跑，2 表示输入错误或混版。结果用于回归盘点，正式功能覆盖单独验收。

```bash
python -B "$J/daily_random.py" --output "$OUT" --results "${RUNS:?}"/*/ > "$OUT/results.csv"
```

两条 IBuffer 用例会从逐拍记录提取组合。反压按已有有效槽数、实际补槽数和输入握手分组。异常边界按写 bank、唯一非法指令位置和整批是否跨越 48 项队尾分组。用场景中的 `illegal_pcs` 匹配每条输入 PC；出现多个非法 PC 的批次不计入单异常组合，因为队列只标记首个异常。

令 `start` 为写指针在队列内的下标，`n` 为本批有效条数，`pos` 为从 0 开始的异常序号。表中 `wrap` 指 `start + n > 48`。复核 029 时另看 `start + pos >= 48`，并核对首异常指针的 flag 和下标。例如从 39 写入 10 条时，末条在 0，序号 8 的异常仍在 47。

`new_in_batch` 按表内 seed 顺序对同一节点去重，第一条以空集为基线。跨日增量要对同版历史组合取差集。其他节点暂留空，实际场景统计可按用例补充。
