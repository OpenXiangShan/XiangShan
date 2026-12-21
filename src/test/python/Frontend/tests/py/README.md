# Frontend Python 测试

## DUT 用例与功能覆盖率

用例负责施加激励，按事务进度或预定周期结束。通过与否由独立的功能检查、协议检查和超时等决定。
不要读取覆盖结果来等待、重试、跳过或判定用例，也不要把覆盖点条件改写成等价的 DUT 断言。
`funcov_bins` 和 `funcov_tps` 仅标注设计意图。用例通过时目标 bin 可以未命中，覆盖闭环单独查看 SV funcov 报告。

## 目录

| 目录 | 范围 |
| --- | --- |
| `translation/` | 翻译、权限、PTW、上下文切换和混合取指异常 |
| `uncache/` | InstrUncache 端口边界和 PBMT.NC 路径 |
| `mmio/` | MMIO 取指、流控、边界、flush 和 fault |
| `bpu/` | 分支控制流和 RAS |
| `ifu/` | 取指异常和 Trigger |
| `ibuffer/` | 指令交付、压缩指令展开和背压 |
| `vtype/` | 向量配置跟踪、提交和恢复 |
| `frontend/` | WFI、redirect、flush 和跨模块恢复 |
| `bin_trace/` | bin 与 golden trace 回放入口 |
| `icache/` | ICache 定向、随机和单元测试 |
| `environment/` | 不依赖真实 DUT 的环境、模型和生成器单测 |
| `jiabowen/` | IFU/BPU 集成和覆盖用例 |
| `support/`、各模块 `support.py` | 跨模块和模块内共享 helper |

新增用例按功能归类；模型单测放入 `environment/`。

## 运行

环境准备和初始化见 [Frontend README](../../README.md)。在仓库根目录指定用例执行：

```bash
TB_FRONTEND_SIM=verilator TB_ENABLE_DUT_TESTS=1 \
  src/test/python/Frontend/scripts/run_pytest_with_log.sh \
  src/test/python/Frontend/tests/py/bpu/test_multi_branch.py::test_multi_branch_random_positions
```

模型单测可用 `python -m pytest 文件.py::test_name`。
bin 回放使用 `scripts/run_bin_trace_pipeline.sh` 或 `scripts/run_bin_trace_suite.sh`，
脚本路径以 Frontend 目录为基准。随机回归参数见 `scripts/run_random_regression_suite.sh --help`，
仅在明确授权后执行回归。

## 随机化与产物

- `TB_SEED` 为基础 seed。pytest 自动提供测试文件、函数和参数组合身份，
  `scenario_rng()` 使用默认标签，独立随机流只传 `pc`、`timing` 等局部标签；禁止个人目录前缀。
- 翻译随机流单独使用 `TB_TRANSLATION_RANDOM_SEED`、`TB_TRANSLATION_RANDOM_COUNT`
  和 `TB_TRANSLATION_RANDOM_START_ORDINAL`。翻译默认使用本轮 `TB_SEED`。
  Backend、ICache 和 PTW 默认从本轮 `TB_SEED` 分别派生 32 位 seed，可用
  `TB_BACKEND_RANDOM_SEED`、`TB_ICACHE_RANDOM_SEED`、`TB_PTW_RANDOM_SEED` 覆盖。
  随机回归脚本对显式设置的 `TB_TRANSLATION_RANDOM_SEED` 和 `TB_BACKEND_RANDOM_SEED` 各自逐轮加一。
- `record_scenario()` 与生成时使用相同标签和 ordinal，保存身份、seed 和激励参数。
  波形旁的 `.scenarios.jsonl` 保存计划，`.run.json` 保存结果及检查摘要，不依赖功能覆盖率。
- 测试改名、参数 ID 或标签变更会改变随机序列；历史记录需用对应版本重放。
  离线调用通过 `env.support.random_regression.scenario_test_context()` 显式绑定测试身份。

## 维护约定

- 名称描述行为，不包含由参数控制的数量、seed、具体地址或延迟。
- 优先复用 `env/`、`support/` 和模块 helper；pytest marker 留在测试入口。
- 长流按实际接收并检查的指令或请求计数，不能以生成量或预取量代替。
- 首发、跨页、同拍、异常身份和恢复等专项不能被普通随机流替代。
  合并流程时保留初始化条件、采样阶段和原有断言。
