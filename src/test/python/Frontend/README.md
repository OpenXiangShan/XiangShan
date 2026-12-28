# Frontend Python Verification Environment

`src/test/python/Frontend/` 是面向 Frontend 真实 DUT 的 Python 验证环境目录。

这里和 `MemBlock/` 的组织目标一致: 根目录提供稳定入口，真实验证实现放在职责清晰的子目录中。当前 Frontend 的主要差异是，toffee 环境主体已经沉到 `env/`，因此根目录更多承担 facade 角色，而不是再复制一层实现。

## 目录说明

### 根目录

- `Frontend_api.py`
  - 顶层 DUT/API 入口。
  - 暴露 `create_dut`、`dut` 以及公共 `api_Frontend_*` helper。
- `Frontend_env.py`
  - 顶层环境入口。
  - 暴露 `FrontendEnv`、`env`、`full_env`。
- `conftest.py`
  - 负责路径初始化、`data/` 目录准备，以及 VCS batch pytest 的 session
    级 DUT finalization。
- `README.md`
  - 当前文件，作为 Frontend Python 验证目录入口说明。

### 子目录

- `env/`
  - Frontend toffee 验证环境主实现层。
  - 包含 bundles、agents、monitors、model、sequences、fixtures 和 API。
- `rm/`
  - 参考模型入口：[rm/README.md](rm/README.md)。
- `tests/`
  - 当前可见的 Frontend pytest 用例集合。
  - Python 用例按模块或功能组织，目录与入口见 [tests/py/README.md](tests/py/README.md)。
  - `tests/conftest.py`、`tests/asm_cases/generate_cases.py` 和
    `tests/asm_cases/generated/` 保持共享。
- `webui/`
  - Web UI 服务端与静态资源。
- `build-frontend/artifacts/`
  - 当前默认运行产物根目录；每次 invocation 使用独立 `<run_id>/` 保存日志、波形、
    code coverage 和 funcov 报告。
- `scripts/`
  - Frontend 目录下的 shell 脚本入口。
  - 包含 `run_pytest_with_log.sh`、`run_web_console.sh`、
    `run_bin_trace_pipeline.sh`、`run_bin_trace_suite.sh`、`fst_to_fsdb.sh`、
    `gen_coverage_html.sh` 和 `report_raw_code_coverage.py`。
- `tools/`
  - Frontend 目录下的 Python 工具入口。
  - 包含 `run_dut_with_bin_trace.py`、
    `nemu_bin_to_golden_trace.py` 和
    `nemu_log_to_golden_trace.py`。

## 分层约定

- 根目录负责稳定导入入口，不重复实现 `env/` 内逻辑。
- `env/runtime/fixtures.py` 是 DUT fixture 与环境装配的真实实现位置。
- `env/runtime/frontend_init.py` 是所有 Frontend 用例初始化操作的公共执行位置。
- `env/api/__init__.py` 是公共 `api_Frontend_*` helper 的真实实现位置。
- `env/api/request_apis.py` 是 API 下层请求式 helper 的真实实现位置。
- `env/core/frontend_env.py` 是 `FrontendEnv` 的真实实现位置。
- `env/runtime/dut_factory.py` 负责真实 DUT 构造。
- `env/nemu/trace_pipeline.py` 负责从 bin 驱动 NEMU trace 生成。
- `env/funcov/sv/` 实现 SV 功能覆盖率，统计和 HIT 审计使用 VCS `Frontend.vdb` 中的 covergroup 结果；详细源码职责见
  `env/funcov/README.md`，建模和证据规则见 `docs/03_funcov_model/skills.md`。
- `env/monitors/` 承担 monitor 侧数据结构和 DUT 观测逻辑。
- `env/bundles/`、coverage 和启动控制里出现的信号名，必须以当前生成出来的 DUT 接口为准。
  不允许长期保留已经不在 DUT 中出现的历史信号；缺失信号要么从 bundle/coverage 中删除，要么被明确建模为可选信号。

## 公共初始化

所有使用 `env` / `full_env` fixture 的用例，统一经
`env/runtime/frontend_init.py` 中的 `initialize_frontend()` 初始化。
`FrontendInitConfig` 描述每个用例需要的入口地址、复位周期、环境配置和准备操作。
共享的是初始化代码；每个用例仍单独创建环境、内存、Agent 和检查器状态。

fixture 先装配环境、时钟回调、检查器和覆盖率，再执行初始化计划。默认计划保持
Bare 模式、`0x80000000` 入口和 20 个复位周期。入口和复位周期的优先级为：
计划显式参数 > `TB_RESET_VECTOR` / `TB_RESET_CYCLES` > `EnvConfig.sequence`。
地址须为非负、半字对齐，复位周期须为非负。

初始化操作分为三个有明确时序的阶段：

1. `before_reset`：在执行复位前准备程序、Agent 参数和内存属性。
2. `before_release`：复位周期结束后、释放复位之前配置页表、CSR、权限或启用检查器。
3. `after_reset`：释放复位并推进一个周期后执行后续准备。

有首个活动时钟边沿要求的配置应放在 `before_release` 或更早阶段。
PMP/PMA 的分布式 CSR 写入需要 DUT 时钟，若需跨复位后保留权限配置，应放在
`before_release` 或 `after_reset`，按对应场景的原有时序选择。

用例通过 pytest 的间接参数指定计划，例如：

```python
import pytest

from env.core.transactions import ProgramImage
from env.runtime.frontend_init import (
    ConfigureAgent, FrontendInitConfig, LoadProgram, MapPage,
)
from env.support.env_config import SV39_ENV_CONFIG


def fetch_init_config():
    return FrontendInitConfig(
        env_config=SV39_ENV_CONFIG,
        reset_vector=0x40000000,
        before_release=(
            MapPage(0x40000, 0x80001, {"r": 1, "x": 1}),
            LoadProgram(ProgramImage(b"\x13\x00\x00\x00" * 256, 0x80001000)),
            ConfigureAgent("icache", {"miss_latency": 8}),
        ),
    )


@pytest.mark.parametrize("frontend_init_config", [fetch_init_config], indirect=True)
def test_fetch(env):
    env.step(1000)
    assert env.monitor.observations
    assert not env.get_errors()
```

`frontend_init_config` 同时接受 `FrontendInitConfig` 实例和无参数工厂。
`LoadProgramFile`、`LoadGoldenTrace`、`ClearPageTable`、`SetMemoryRegion`、
`WritePmp`、`WritePma`、`WriteCsr`、`SetBackendPolicy`、`ConfigureTrigger` 和
`PrepareTranslationScenario` 提供其他场景需要的准备操作。共享计划加载 golden trace
时使用 `LoadGoldenTrace(path=...)` 或 `factory=...`，每次初始化获取独立 trace cursor。
`AttachGoldenTrace` 用于保留用例本地 trace 对象身份。

对于随机程序或多子场景，用例可选择 `FrontendInitConfig(defer=True)`，让 fixture
完成环境装配并保持复位、不推进时钟，再在数据生成后调用同一个公共入口：

```python
from env.runtime.frontend_init import initialize_frontend


@pytest.mark.parametrize(
    "frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True,
)
def test_generated_stream(env):
    payload = b"\x13\x00\x00\x00" * 256  # 可以替换为用例生成的程序
    initialize_frontend(env, FrontendInitConfig(
        env_config=env.config,
        before_reset=(LoadProgram(ProgramImage(payload, 0x80000000)),),
    ))
    env.step(1000)
    assert env.monitor.observations
    assert not env.get_errors()
```

已启动环境的热身或动态重配置使用同一文件中的
`run_initialization_steps(env, steps)`，不会隐式再次复位。`env.initialize()` 和原有
程序/trace 加载 API 保留兼容，并转发到公共模块。`env.reset()` 仍可作为测试运行期的
复位刺激使用。

`env.init_result` 保存最近一次启动结果，`env.init_history` 保存各次启动的阶段、周期
和完成状态，并写入运行元数据；动态准备记录保存在 `env.init_preparation_history`。
初始化失败会保留部分执行记录并抛出原异常。再次初始化不重复装配时钟回调，也不
隐式清空已有错误或累计覆盖率。

## ICache D 通道 back to back

`ICacheConfig.back_to_back_rate`（默认 `0.2`）控制每笔响应开始时，随机选择下一笔
连续返回的概率。也可以在测试中配置：

```python
env.icache_agent.configure(
    hit_latency=1, miss_latency=20, miss_rate=0.1, seed=1,
    back_to_back_rate=0.2,
)
```

抽中后，下一笔已接收的请求可以跳过原来的响应延迟，紧接当前笔最后一个 beat 返回，
形成 `请求0.beat0 → 请求0.beat1 → 请求1.beat0 → 请求1.beat1`。
未抽中时沿用原来的延迟和 FIFO 顺序，仍可能自然形成连续响应。
若衔接周期没有下一笔请求，本次选择失效，后续请求恢复正常延迟；当前笔不会等待下一笔。
随机选择使用由 `seed` 初始化的独立随机源，保持原有 hit/miss 随机序列。

## ICache ECC 注入 API

从 `Frontend_api` 导入。先让目标 cacheline 驻留，再注入并安排下一次取指。

```python
from Frontend_api import (
    api_Frontend_inject_icache_ecc_ctrl,
    api_Frontend_inject_icache_ecc_sram,
)

# 直写 bank 3，默认翻转 parity 位。指定 bit_mask=1 << 2 可翻转最低数据位。
mutation = api_Frontend_inject_icache_ecc_sram(env, paddr, target="data", bank=3)
# 通过 TileLink 让 ICacheCtrlUnit 注入 Meta ECC，并等待硬件返回完成状态。
control = api_Frontend_inject_icache_ecc_ctrl(env, paddr, target="meta")
```

两条路径都支持 `target="meta"` 和 `target="data"`。SRAM 路径立即返回写入记录，Data 的 `bit_mask` 对应原始 66 位 SRAM word，其中 bit 0 是 padding、bit 1 是 parity、bit 2–65 是数据。需要恢复时可调用 `env.icache_ecc_agent.restore_all()`。CtrlUnit 路径按行注入，`max_cycles` 包含 TileLink 握手和状态轮询，硬件拒绝时抛出 `RuntimeError`，超时抛出 `TimeoutError`。

## 阅读建议

如果是首次接触当前环境，建议按以下顺序阅读：

1. `README.md`
2. `Frontend_api.py`
3. `Frontend_env.py`
4. `env/core/frontend_env.py`
5. `env/api/__init__.py`
6. `env/runtime/fixtures.py`
7. `tests/py/environment/test_layout_import_compat.py`
8. `tests/py/bin_trace/test_bin_trace_dut.py`
9. `tests/py/bpu/test_multi_branch.py`

## 常用脚本

- `scripts/fst_to_fsdb.sh`
  - 用法: `src/test/python/Frontend/scripts/fst_to_fsdb.sh <input.fst> [output.fsdb]`
  - 若不传 `output.fsdb`，默认在输入文件同目录下生成同名 `.fsdb`
  - 用于 FST 波形；frontend 默认构建产物是 `.fst`
  - 若显式执行 `make verilog FRONTEND_WAVEFORM_FORMAT=vcd` 或 `make frontend FRONTEND_WAVEFORM_FORMAT=vcd`，则 frontend pylib 会改为生成 `.vcd`
  - 一旦 `build-frontend/.waveform_format.verilator` 已记录为 `vcd`，后续不带参数的 `make frontend` 会沿用 `vcd`；只有显式指定 `FRONTEND_WAVEFORM_FORMAT=fst` 才会切回 `.fst`
  - 中间 `.vcd` 放在临时目录，脚本结束后自动清理
- `scripts/gen_coverage_html.sh`
  - 用法: `src/test/python/Frontend/scripts/gen_coverage_html.sh [--ignore-file FILE] [--omit-file FILE] <input.dat ... | input_dir> [output_dir]`
  - 必须显式指定输入文件或目录，合并前核对 DUT 版本兼容性
  - 单个 `.dat` 默认输出到同目录下的 `<stem>.genhtml/`
  - 目录输入默认输出到该目录下的 `coverage.genhtml/`，多个 `.dat` 默认输出到首个输入文件同目录下的 `coverage.genhtml/`
  - 会自动生成 `merged.info` 并调用 `genhtml --ignore-errors range --filter missing`
  - HTML 行号左侧的 `[ + ]` / `[ - ]` 来自 `merged.info` 里的 `BRDA` 记录，但不一定都是 RTL `if/else` branch。`verilator_coverage -write-info` 会把部分 raw coverage point 转成 lcov `BRDA`；例如端口声明行 `output io_phr_444` 左侧两个 `+`，原始 `.dat` 中对应的是 `t=toggle` 的 `io_phr_444:0->1` 和 `io_phr_444:1->0`。遇到端口、wire、reg 声明行出现 `[ + + ]` 时，应回查 raw `.dat` 的 `t=` 和 `o=` 字段，不要直接解释成代码分支。
  - `src/test/python/Frontend/scripts/gen_coverage_html.sh build-frontend/artifacts/<run_id>/coverage`
- `Frontend.ignore`
  - 用于 `toffee_test.reporter.set_line_coverage` 的 line coverage waive。
  - `scripts/gen_coverage_html.sh` 也会默认读取该文件，并把文件级 pattern 转成 `genhtml --exclude`。
  - 当前只 waive 已评审的 MBIST/DFT 文件，保留 SRAM 和 frontend 功能 RTL。
  - 可用 `TB_LINE_COVERAGE_IGNORE=/path/to/file.ignore` 覆盖默认 ignore 文件。
- `Frontend.omit`
  - 用于按源码文本正则 waive 行级覆盖率。
  - `scripts/gen_coverage_html.sh` 默认按每行正则过滤 `lcov` 记录后生成 HTML。
  - pytest teardown 阶段会把每行正则展开成当前 `build-frontend/rtl/*.sv` 的行号范围，再传给 toffee。
  - 当前只 waive 已评审的 MBIST/DFT wiring 行，包括 `io_dft`、`inner_bd`、`inner_childBd`、`childBd`、`boreChildrenBd`、`sigFromSrams`。
  - 可用 `TB_LINE_COVERAGE_OMIT=/path/to/file.omit` 覆盖默认 omit 文件。
  - 可用 `TB_ENABLE_TOFFEE_LINE_COVERAGE=0` 关闭 pytest teardown 阶段的 toffee line coverage 上报。
  - Toffee 功能采样和 HTML 报告默认均关闭。`TB_ENABLE_FUNCTIONAL_COVERAGE=1` 启用旧版采样和 JSON 输出，`TB_ENABLE_TOFFEE_HTML_REPORT=1` 启用 `run_pytest_with_log.sh` 的 HTML 报告。两者均不控制 SV covergroup。
  - 新增 SV 覆盖点只需在测试点主表维护 `TP_ID` 和 SV 映射。旧试点表保留在原路径，供 Toffee、历史审计和固定文件哈希的回放使用。
- `scripts/report_raw_code_coverage.py`
  - 用法: `python src/test/python/Frontend/scripts/report_raw_code_coverage.py --data-dir build-frontend/artifacts/<run_id>/coverage`
  - 合并指定同版本 run/suite 的 `.dat`，按 raw 覆盖点输出总 `line/branch/expr/toggle` 覆盖率
  - 使用 `--json-output <path> --run-id <run_id>` 固化机器可读 summary；suite 默认写入 `build-frontend/artifacts/suites/<YYYYMMDD>/<HHMMSS>_<suite_id>/report/code_coverage_summary.json`
  - 同时给出 `ifu_strict`、`ifu_core`、`icache`、`bpu`、`tlb_pmp`、`fault_path` 的 raw line 覆盖率拆分
- `scripts/run_baremode_asm_suite.sh`
  - 每次启动固定写入 `build-frontend/artifacts/suites/<YYYYMMDD>/<HHMMSS>_<suite_id>/`；其中 `cases/<case_stem>/` 是单个用例的独立目录，`report/` 是 suite 汇总。`TB_SUITE_DATE`、`TB_SUITE_TIME` 可用于受控复现，已存在的 suite 目录会直接拒绝，避免覆盖或混写证据。
  - 脚本保留的 Toffee 汇总不参与功能覆盖率分析和验收。
  - raw code coverage summary 独立生成，不得视为 Frontend HIT 签核证据。
- `scripts/asm_to_jsonl.sh`
  - 用法: `src/test/python/Frontend/scripts/asm_to_jsonl.sh <case.S> [bin_path] [trace_jsonl_path]`
  - 默认把 `.S` 链接到 `0x10001000`，按 NEMU memory base `0x10000000`
    在最终 `.bin` 前补 `0x1000` 字节 0
  - 默认输出 `.bin` 到 `tests/asm_cases/generated/<case>.bin`，输出 golden trace 到
    `build-frontend/artifacts/<run_id>/inputs/<case>.trace.jsonl`
  - 通过现有 `tools/nemu_bin_to_golden_trace.py` 调用 NEMU 并转换 trace；
    raw NEMU log 默认写到 `build-frontend/artifacts/<run_id>/inputs/<case>.nemu.log`
  - 可用 `NEMU_EXEC=/path/to/riscv64-nemu-interpreter` 手动指定 NEMU；
    默认使用 `ready-to-run/riscv64-nemu-interpreter`
  - bin-trace 验证支持 `vsetvli`、`vsetivli` 和 `vsetvl` 指令。
  - 向量配置指令的 trace 行可携带 `vtype_after`（NEMU 执行后的原始 CSR 值）。
    生成该字段需要使用包含 `frontend_vtype` 日志的 NEMU 构建，并开启
    `CONFIG_RVV`、`CONFIG_DEBUG` 和 `CONFIG_TRACE_INST`。`vsetvl` 缺少该结果时，trace 转换会报错。
    `run_bin_trace_pipeline.sh` 使用 `TB_NEMU_EXEC=/path/to/riscv64-nemu-interpreter`
    指定这样的可执行文件
  - 最终 `.bin` 已经是 NEMU 可跑格式，不生成 `_padded` 文件名

## 常用工具

- `tools/nemu_bin_to_golden_trace.py`
  - 路径: `src/test/python/Frontend/tools/nemu_bin_to_golden_trace.py`
- `tools/nemu_log_to_golden_trace.py`
  - 路径: `src/test/python/Frontend/tools/nemu_log_to_golden_trace.py`
- `tools/run_dut_with_bin_trace.py`
  - 路径: `src/test/python/Frontend/tools/run_dut_with_bin_trace.py`

## 运行入口

- 构建 Verilator 版 Frontend Python DUT：

```bash
make frontend-verilator
```

- 构建 VCS 版 Frontend Python DUT：

```bash
make frontend-vcs \
  FRONTEND_VCS_HOME=/path/to/vcs \
  FRONTEND_VERDI_HOME=/path/to/verdi
```

`make frontend` 默认构建 Verilator 版；`make frontend-vcs` 固定使用 VCS
和 FSDB 波形。两套产物分别保留在
`build-frontend/pylib-verilator/Frontend/` 和
`build-frontend/pylib-vcs/Frontend/`。跑测试时用 `TB_FRONTEND_SIM=verilator`
或 `TB_FRONTEND_SIM=vcs` 选择。

两个目标都会先使用 `BUILD_DIR=build-frontend` 调用 `verilog`，按需将 RTL
直接生成到 `build-frontend/rtl/`，且不修改其中的 `Frontend.sv`。Picker 均以
`Frontend` 为 source top，使用只包含 DUT RTL 的 `build-frontend/full-rtl-picker.f`。
VCS 通过 `-f build-frontend/frontend-funcov.f` 额外加载功能覆盖率模块和 bind 文件。
Makefile 根据这些 SV 文件中的模块声明生成 `build-frontend/frontend-cm-hier.cfg`，
通过 `-cm_hier` 将这些模块排除在 line、cond、fsm、tgl、branch 统计之外，
保留 covergroup 采样和原有 assertion 配置。新配置在重新构建 VCS DUT 后生效。
重建前会将已有的 Frontend.vdb 复制到 `build-frontend/frontend-vdb-backup.XXXXXXXX/`，
备份失败会中止清理。VCS 构建清单同时记录 funcov SV 和排除配置的哈希。

### Backend model 模式

Backend 行为模式由 testcase/environment 的 `BackendConfig.backend_mode` 配置，不使用命令行
环境变量：

- `auto_python`：普通 Python testcase 的默认模式；环境自动维护 backend queue、resolve、
  commit 等行为，testcase 仍可显式构造所需刺激。
- `manual_python`：Python testcase 手动控制关键 backend 动作；模型保留 queue 和合法性检查，
  不自动排 golden wrong-path redirect。
- `auto_bin`：bin-trace 模式；加载 golden trace 时由 `set_golden_trace()` 切换，使用 golden
  trace 自动处理 mismatch 和 fetch-fault recovery，并禁止额外显式注入与自动策略竞争。

Python testcase 需要非默认模式时，通过 `EnvConfig(backend=BackendConfig(...))` 配置，或在
场景 setup 中调用 `env.backend_model.set_backend_mode(...)`。

### TB 运行参数

公共配置是 [config/frontend.ini](config/frontend.ini)。同名参数的优先级为
**非空环境变量（包括 `0`） > 专项 INI > 公共 INI > 程序默认值**。
每份文件内，`[common]` 只放通用环境设置，当前模式优先级最高。公共脚本不依赖本地配置。
只写单行字面量，不加引号，不做 Shell 展开。开关用 `0` / `1`，注释单独占一行。
未设置的选项继续自动选择，例如 VCS 波形开关、bin 超时、随机起始 seed。

- `[common]`：所有入口的通用设置，Web 控制台只读取这一段。
- `[pytest]`：直接运行 pytest 或独立 pytest wrapper。
- `[regression]`：三种回归模式共用的策略，覆盖 `[common]`，可被具体回归模式覆盖。
- `[full]`、`[smoke]`、`[nightly]`：随机回归的三种模式，不再套用 `[pytest]`。
- `[trace]`：bin 和汇编回放。nightly 的随机程序先继承本轮设置，生成器指定的程序 seed、地址等优先。

本地 `.local/run-vcs-bin.sh` 自动选用同目录的 `run-vcs-bin.ini`；
`.local/frontend-vcs-pytest.sh` 和 `.local/run-vcs-regression.sh` 自动选用
`frontend-vcs-pytest.ini`。显式指定 `TB_CONFIG=/path/to/local.ini` 会替换自动选择的专项文件，
仍继承公共配置。公共 INI 中启用的仿真器、日志、DUT 覆盖率及 bin 套件失败策略由脚本直接读取，
调整时修改值，不要删除对应配置项。

公共 pytest 的环境日志默认 `INFO`、终端日志默认 `WARNING`，公共回放两者均为 `INFO`。
本地 VCS 回归和 bin 回放在各自的专项 INI 中用 `TB_LOG_LEVEL=WARNING` 同时覆盖两项。
同层单独设置 `TB_ENV_LOG_LEVEL` 或 `TB_LOG_CLI_LEVEL` 时以单项为准；非 trace 模式下，
显式设置环境日志级别而未指定终端级别时，终端跟随环境级别。

用例专属参数不放在运行模板中，默认值由用例提供，按需用环境变量覆盖。
例如，翻译随机流和 PMP/PMA 混合用例默认各跑 6 笔，下面将请求数改为 12：

```bash
TB_TRANSLATION_RANDOM_COUNT=12 src/test/python/Frontend/scripts/run_random_regression_suite.sh smoke
```

每次实际运行 pytest 时，主进程在本轮产物目录写 `run_config.ini`，记录运行参数和
本轮 seed（包括默认派生的 backend、icache、ptw seed），不保存整组 nightly seed 列表。
nightly 快照保留每类程序数，轮数设为 1。可用 `TB_CONFIG=/path/to/run_config.ini`
配合原模式重跑一轮（旧版 nightly 快照需加 `--rounds 1`）。
运行目录、外部工具、许可证和构建身份不进 INI，仍由环境或脚本指定。

### 测试入口

- non-DUT 默认回归入口：

```bash
src/test/python/Frontend/scripts/run_pytest_with_log.sh
```

- DUT 集成回归入口：

```bash
TB_ENABLE_DUT_TESTS=1 src/test/python/Frontend/scripts/run_pytest_with_log.sh
```

标准回归默认排除标记为 `funcov_closure_pending` 的当前不可达覆盖率闭环用例。
夜间可达性检查使用下列命令保留并执行这些 strict-xfail 用例；若 DUT 变化使其
意外通过，pytest 会以 XPASS 失败提示移除 pending 标记并正式修正用例。

```bash
TB_ENABLE_DUT_TESTS=1 TB_INCLUDE_FUNCOV_CLOSURE_PENDING=1 \
  src/test/python/Frontend/scripts/run_pytest_with_log.sh
```

- 随机回归默认从整个 `tests/` 收集直接或间接使用 Frontend DUT fixture 的用例，
  默认跑一轮，`nightly` 的 `TB_RANDOM_NIGHTLY_ROUNDS` 默认 3 轮，每轮在 DUT 用例后追加
  四类随机汇编程序，`TB_RANDOM_PROGRAMS_PER_FAMILY` 默认每类 4 个。两项均为正整数。
  `smoke` 跑快速子集。各模式均可用 `--rounds N` 指定轮数。
  `--jobs N` 限制同时执行的轮数，优先于环境变量和 `[regression]` 的 `TB_RANDOM_JOBS`，默认 1。
  并发时每轮仍先跑 pytest 再跑随机汇编，完整输出保存到该轮产物目录的 `round.log`。
  终端显示各轮起止和结果，每 5 分钟列出仍在运行的轮次。VCS 多轮并发需开启 DUT 覆盖率以隔离 VDB。

```bash
TB_SEED=100 src/test/python/Frontend/scripts/run_random_regression_suite.sh --rounds 5
src/test/python/Frontend/scripts/run_random_regression_suite.sh smoke
TB_FRONTEND_SIM=vcs src/test/python/Frontend/scripts/run_random_regression_suite.sh nightly --rounds 10 --jobs 4
```

示例的五轮 seed 依次为 100 到 104。每轮单独保存产物，某轮失败后继续执行剩余轮次，
最终返回失败。标准回归的 pending 筛选和专项用例的输入条件同样适用。完整参数见 `--help`。

默认模式（不传模式参数）和 `nightly` 每次启动时随机选择一个起始 seed，`smoke` 默认从
`42` 开始。各模式每轮加一。设置 `TB_SEED` 可指定起始值，也可用 `TB_RANDOM_NIGHTLY_SEEDS="9 2"`
指定 nightly 的各轮 seed。列表优先于 `TB_SEED`，不能与 `--rounds` 同用。
失败时，按日志中的 `replay` 命令可在相同环境下单独重跑该轮。

`nightly` 从每轮 seed 派生程序和时序 seed，使用 RISC-V GCC/binutils、NEMU 和当前 DUT 逐个回放。
每轮的 `random_campaign/campaign.json` 记录结果，`sources/` 保存汇编，`cases/` 保存各程序的
bin、trace、时序和覆盖率。`--collect-only` 仅收集 pytest 用例。

运行 VCS 前先加载仿真环境。可通过以下环境变量传入外部可执行文件的路径：

- `TB_VCS_PYTEST_RUNNER` 接收 pytest 参数，默认使用仓库的 `run_pytest_with_log.sh`。
- `TB_VCS_MERGE_CAMPAIGN_VDB` 指定外部合并程序，接收本轮 `random_campaign` 目录。启用 VCS 覆盖率时，
  nightly 随机汇编回放结束并生成 `campaign.json` 后，退出码为 0 或 1 都会调用它，由它筛选和合并有效 VDB。
  回放或合并任一失败，本轮仍记为失败。
- 未指定上述程序时，`TB_VCS_MERGE_VDB` 和 `TB_VCS_UPDATE_VDB` 配套使用。随机程序全部通过后，前者接收
  `--no-report --output-vdb <输出路径> <输入 VDB 列表>`，后者接收合并后的 `random_campaign/Frontend.vdb` 路径。

地址翻译随机回归入口为 `tests/py/translation/test_translation_random_regression_dut.py`，
包含预期产生 translation fault 的场景。

DUT 批量回归必须看到 pytest final summary 和预期用例数量，不能只看退出码。

- bin trace 列表回归入口：

```bash
src/test/python/Frontend/scripts/run_bin_trace_suite.sh \
  ready-to-run/cfi_mix_case.bin \
  ready-to-run/cfi_random_5inst_case.bin
```

bin 列表必须通过命令行参数或 `--list-file <path>` 显式提供；不要上传默认
active list。长时间运行的大 case 只在需要时手动加入本次命令或本地 list file。

- bin trace 单 case 入口：

```bash
src/test/python/Frontend/scripts/run_bin_trace_pipeline.sh ready-to-run/<case>.bin
```

bin runner 会为 DUT 阶段使用 `TB_PYTEST_TIMEOUT_SECS`；NEMU trace 生成默认
按有限程序执行至完成，不单独设置固定超时。若基础设施不稳定或需要限制
整个 pipeline，可按该 case 的实测总耗时自行增加外层 `timeout`，不要把固定
秒数当作所有 bin 的通用上限。

- 如果需要限定调试窗口，可额外设置 `TB_TRACE_TARGET_CURSOR=<index>`。
  到达该 cursor 只表示该窗口内未发现错误，不是完整 bin-trace 回归通过证据。

- 详细测试参数、bin-trace 环境变量、runtime bound、artifact 规则和
  shell runner 使用约束，统一见 `docs/agents/frontend-verification.md`。

## 覆盖率闭环

功能覆盖率证明目标场景被激励；checker、assertion、monitor 或 trace 对比证明
DUT 行为正确；代码覆盖率用于发现 RTL 空洞，三者不能互相替代。

功能覆盖率建模、报告边界、HIT 审计和人工 `CLOSED` 的唯一规则见
`src/test/python/Frontend/docs/03_funcov_model/skills.md`。Verilator `.dat` 的汇总和 HTML 入口见上文
`scripts/report_raw_code_coverage.py` 与 `scripts/gen_coverage_html.sh`。

## 文档分工

- 目录结构、入口分层和当前实现定位，以当前 README 为准。
- frontend harness contract、bin-trace 运行要求和提交约束，统一见
  `docs/agents/frontend-verification.md`。
- 测试点驱动的功能覆盖率建模、回归、版本门禁和反标规范，统一见
  `src/test/python/Frontend/docs/03_funcov_model/skills.md`。
- DUT / monitor / env mismatch 的分析方法，统一见
  `docs/agents/frontend-debugging.md`。
