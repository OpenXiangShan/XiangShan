# top-down 分析工具 ([English](#Top-down-Analysis-Tool))

本目录集成了 top-down 分析所需要的工具。在使用 [env-scripts](https://github.com/OpenXiangShan/env-scripts) 脚本完成 checkpoint 的运行后，可以使用本目录下的工具进行 top-down 分析。

## 使用方法

Top-down 分析工具目录结构如下：

```shell
# tree top-down
top-down
├── check_metadata.py
├── configs.py
├── draw.py
├── README.md
├── resources
│   └── spec06_rv64gcb_o2_20m.json
├── top_down.py
└── utils.py
```

### TopDown 元数据

L1/L2 分组定义在 `TopDownCounters`（`src/main/scala/xiangshan/TopDownCounters.scala`）。JSON 由 mill 生成到 `out/topdown-metadata.json`，不入库。`top_down.py` 必须通过 `--metadata` 读取与运行日志对应的元数据，由 `configs.build_targets()` 构造 dispatch 匹配表；`-j/--json` 仍是 SimPoint 权重文件。

原始和加权 CSV 的前若干列包含元数据中全部计数器，使用 `name` 作为列名，按 `priority` 升序排列。日志匹配同样使用 `name`；`display_name` 不用于 CSV 列名。辅助计数器保持原名并置于其后，最后是 IPC/CPI、采样点或 coverage 等辅助字段。元数据版本、重复名称和 priority 会被校验；缺失元数据要求的计数器或 ROB 指令/周期计数时提取失败，不补零。其他辅助事件沿用警告和补零行为，缺项时不能据此使用 Intel/ROB 图。

加权公式和 CSV 事件名保持不变，不自动映射 aliases。`configs.build_rename_maps()` 根据元数据生成映射， `draw.py` 的 rename 和绘图循环继续使用这些映射。两个入口均要求 `--metadata`；构造映射时，任何计数器的 `l1_group` / `l2_group` 缺失、空白或不是字符串，都会报出计数器名称和字段。

```shell
mill topdownMeta.exportMetadata
mill topdownMeta.checkMetadata
python3 scripts/top-down/check_metadata.py
```

### top_down.py 使用方法

`top_down.py` 是 Top-down 分析的主程序，用法如下：

```shell
# python top_down.py --help
usage: generate top-down results

optional arguments:
  -h, --help            show this help message and exit
  -b BASE_STAT_DIR, --base-stat-dir BASE_STAT_DIR
                        base stat output directory (required)
  -r REF_STAT_DIR, --ref-stat-dir REF_STAT_DIR
                        ref stat output directory (optional)
  -j JSON, --json JSON  SimPoint weights file (required)
  --metadata METADATA   TopDown counter metadata JSON file (required)
  --draw GROUP [GROUP ...]
                        total, L1 names, custom (default: all hierarchical plots)
  --base-issue BASE_ISSUE
                        base issue width (required when both --base-stat-dir and --ref-stat-dir are provided)
  --ref-issue REF_ISSUE
                        ref issue width (required when both --base-stat-dir and --ref-stat-dir are provided)
  --base-label BASE_LABEL
                        label prefix for base (default: BASE)
  --ref-label REF_LABEL
                        label prefix for ref (default: REF)
```

使用示例如下：

```shell
# python top_down.py -b <...>/SPEC06_EmuTasks_1021_0.3_c157cf -j resources/spec06_rv64gcb_o2_20m.json --metadata /path/to/topdown-metadata.json
# python top_down.py -b <...>/base_perf_report -r <...>/ref_perf_report -j <...>/checkpoint.json --base-issue 6 --ref-issue 8 --base-label Base --ref-label Feature1 --metadata /path/to/topdown-metadata.json
```

### 分类、参数与输出

两个入口都支持 `--draw total frontend core`，名称不区分大小写并去重。只有包含至少两个不同 L2 分类的 L1 才会生成分解图；即使通过 `--draw` 显式指定，只有一个 L2 的 L1 也会被跳过。省略 `--draw` 时，默认绘制 `total` 和所有符合条件的 L1 分解图。当前元数据默认输出：

```text
results/
├── result_total.png
├── result_frontend.png
├── result_badspec.png
├── result_misc.png
├── result_core.png
├── result_load.png
└── result_store.png
```

`total` 按 L1 汇总全部事件；L1 图只取该组事件再按 L2 求和，不混合不同 L1 下同名 L2。`base`、`freelist`、`privileged` 只有一个 L2，显式选择时提示跳过。未知名称警告并跳过；全部跳过时不绘图、不回退到旧图，主入口仍生成 CSV。

`custom` 仅显式选择时绘制，例如 `--draw total custom`。文件名统一为 `result_<小写组名>.png`，单图也一样。纵轴为 `slots`，直接合并输入计数，不归一化为 100%；加权 CSV 对应加权槽位数。`NoStall` 不替换成 `commitInstr`，`BadSpecInst` 不再增加差额。

`NoStall` 是 Rename→Dispatch 握手成功槽位，`Base.Retiring` 的分类名不意味着退休指令数。`SpecialInsts` 是序列化损失槽位；`FusionBubble` 是融合位置记账。绝对高度受运行长度影响，不应仅凭柱高判断性能。

原始 CSV 仍为 `results_base.csv` / `results_ref.csv`，加权 CSV 仍为 `results-weighted_base.csv` / `results-weighted_ref.csv`，没有 REF 输入时不生成 REF CSV。绘图仅在内存中整理数据，不重写输入 CSV。输出位于当前工作目录的 `results/`，同名文件会被覆盖，旧图不会自动删除；保留历史时在新的分析目录运行。

### configs.py 和原绘图方式

- `build_targets()` 继续负责日志匹配；`build_rename_maps()` 负责自动分类、校验及图形选择，返回 `(图名, rename_map)` 列表。
- `xs_custom_rename_map` 内容保留：`Merge组名` 表示合并，普通字符串表示重命名，`None` 保留原名。`Insts`、`Cycles` 等辅助列沿用原绘图代码在绘制前移除。
- `benchmark_list`、`INT_ONLY`、`FP_ONLY`、SPEC 列表和原 CPI 排序保持不变。
- 原内嵌 rename 函数、表格整理、8×5 图幅、柱宽、BASE/REF 并排、颜色/纹理、图例、标题、SPEC 横轴和 200 DPI 保存方式保留。分类改变可导致数据、图例和对应颜色变化。
- 旧手写 maps 与 `xx_ANALYSE` 开关保留，但新入口以 metadata 和 `--draw` 选择图形。Intel/ROB 历史函数和分支保留，不纳入本次 CLI 图集。
- L1 名称用于小写 CLI 名称和文件名，限定字母数字、下划线、连字符且以字母数字开头；拒绝大小写冲突及 `total`、`custom`、`intel_topdown`、`robhead` 保留名。

本次不修改已有跨 issue width 缩放：除 `commitInstr` 外的数值列（含 `cpi` / `coverage`）仍会缩放，跨宽度比较尚未验证。原绘图最多绘制 30 个分量的限制也保留；当前分层图最多 10 项。原批量解析的 `threading.Semaphore` 不能限制跨进程并发，在共享服务器应使用外部串行包装或有真实 worker 限制的版本。

### draw.py 独立重绘

只需要已有加权 CSV 与匹配的元数据，不重新解析日志，也不需要权重 JSON：

```shell
python3 /path/to/XiangShan/scripts/top-down/draw.py \
  -b /path/to/results-weighted_base.csv -r '' \
  --metadata /path/to/topdown-metadata.json --draw total core

python3 /path/to/XiangShan/scripts/top-down/draw.py \
  -b /path/to/base.csv -r /path/to/ref.csv \
  --metadata /path/to/topdown-metadata.json \
  --base-label Base --ref-label Feature1 --draw custom
```

`-b/-r` 默认值仍为 `results/results-weighted_base.csv` 和 `results/results-weighted_ref.csv`；存在的文件会被读取，使用 `-r ''` 可明确排除默认 REF 文件。新增必填 `-m/--metadata` 和可选 `--draw`。`--issue-width` 保留供历史分析接口使用，不会对新的分层图再次缩放；主入口 `--base-issue/--ref-issue` 仍用于既有加权缩放。Python 调用形式为 `draw(csv_paths, labels, issue_width, analyse_jobs)`，其中 `analyse_jobs` 来自 `configs.build_rename_maps(metadata, requested)`；不提供 maps 时明确报错，空列表表示不画图。完整参数见 `--help`。

---

# <div id="Top-down-Analysis-Tool">Top-down Analysis Tool</div>

This directory contains analysis tool for top-down. After running checkpoints by using [env-scripts](https://github.com/OpenXiangShan/env-scripts), you may use the tool to analyze top-down counters.

## Usage

The directory structure of the Top-down analysis tool is shown below:

```shell
# tree top-down
top-down
├── check_metadata.py
├── configs.py
├── draw.py
├── README.md
├── resources
│   └── spec06_rv64gcb_o2_20m.json
├── top_down.py
└── utils.py
```

### TopDown metadata

L1/L2 grouping is defined on `TopDownCounters` (`src/main/scala/xiangshan/TopDownCounters.scala`). mill writes `out/topdown-metadata.json`; it is not checked in. `top_down.py` requires `--metadata` pointing to metadata matching the logs. `configs.build_targets()` generates dispatch patterns; `-j/--json` remains the SimPoint weights file.

Raw and weighted CSVs start with all metadata counters, named by `name` and sorted by ascending `priority`. Log matching also uses `name`; `display_name` is not used for CSV columns. Auxiliary counters retain their names and follow the metadata counters, followed by IPC/CPI, point identifiers or coverage fields. Invalid metadata versions, duplicate names and invalid priorities are rejected. Missing metadata counters or ROB instruction/cycle counters fail extraction instead of becoming zero. Other auxiliary events retain the existing warning and zero-fill behavior; Intel/ROB plots are not valid when required inputs are missing.

Weighting formulas and CSV event names remain unchanged; aliases are not mapped. `configs.build_rename_maps()` generates maps in the existing format for the original rename and drawing loops. Both entry points require `--metadata`. Missing, blank or non-string `l1_group` / `l2_group` fields fail map construction with the counter name and field in the error.

```shell
mill topdownMeta.exportMetadata
mill topdownMeta.checkMetadata
python3 scripts/top-down/check_metadata.py
```

### How to use top_down.py

`top_down.py` is the main entry of the Top-down analysis tool. Its usage is as follows:

```shell
# python top_down.py --help
usage: generate top-down results

optional arguments:
  -h, --help            show this help message and exit
  -b BASE_STAT_DIR, --base-stat-dir BASE_STAT_DIR
                        base stat output directory (required)
  -r REF_STAT_DIR, --ref-stat-dir REF_STAT_DIR
                        ref stat output directory (optional)
  -j JSON, --json JSON  SimPoint weights file (required)
  --metadata METADATA   TopDown counter metadata JSON file (required)
  --draw GROUP [GROUP ...]
                        total, L1 names, custom (default: all hierarchical plots)
  --base-issue BASE_ISSUE
                        base issue width (required when both --base-stat-dir and --ref-stat-dir are provided)
  --ref-issue REF_ISSUE
                        ref issue width (required when both --base-stat-dir and --ref-stat-dir are provided)
  --base-label BASE_LABEL
                        label prefix for base (default: BASE)
  --ref-label REF_LABEL
                        label prefix for ref (default: REF)
```

Example commands:

```shell
# python top_down.py -b <...>/SPEC06_EmuTasks_1021_0.3_c157cf -j resources/spec06_rv64gcb_o2_20m.json --metadata /path/to/topdown-metadata.json
# python top_down.py -b <...>/base_perf_report -r <...>/ref_perf_report -j <...>/checkpoint.json --base-issue 6 --ref-issue 8 --base-label Base --ref-label Feature1 --metadata /path/to/topdown-metadata.json
```

### Groups, selection and outputs

Both entry points accept `--draw total frontend core`. Names are case-insensitive and deduplicated. An L1 breakdown is plotted only if the L1 contains at least two distinct L2 groups. Selecting an L1 with only one L2 group via `--draw` still skips that plot. Omitting `--draw` plots `total` and all eligible L1 breakdowns: currently `total`, `frontend`, `badspec`, `misc`, `core`, `load`, `store`.

The total plot sums all events by L1. Each L1 plot selects only that parent's events and sums by L2; equal L2 names under different parents remain separate. Single-L2 groups (`base`, `freelist`, `privileged`) skip with a message. Unknown names warn and skip. If nothing remains, no image is produced and no legacy fallback is used; the main entry still writes CSVs.

`custom` is drawn only when explicitly selected, e.g. `--draw total custom`. All filenames use `results/result_<lowercase-group>.png`, including single-plot requests. The y-axis is `slots`: direct sums of CSV counts, or weighted slot counts, without percentage normalization. `NoStall` is not replaced by `commitInstr`, and no difference is added to `BadSpecInst`.

`NoStall` counts Rename→Dispatch handshake slots; the `Base.Retiring` metadata label does not make it a retired-instruction count. `SpecialInsts` counts serialization loss slots; `FusionBubble` accounts for fusion positions. Absolute heights depend on run length and are not by themselves performance scores.

Raw and weighted CSV filenames are unchanged; REF CSVs are only written with REF input. Drawing transforms data in memory without rewriting the input CSV. Output is relative to the current working directory. Use a fresh analysis directory to preserve results: matching filenames are overwritten and stale images are not removed.

### Configuration and existing rendering

- `build_targets()` handles log patterns; `build_rename_maps()` validates groups, builds maps and selects `(plot name, rename map)` pairs.
- `xs_custom_rename_map` remains unchanged: `MergeGroup` adds to a group, other strings rename, and `None` keeps the source name. Existing drawing code drops bookkeeping columns such as `Insts` and `Cycles` before rendering.
- Keep `benchmark_list`, `INT_ONLY`, `FP_ONLY`, SPEC lists and CPI ordering.
- Retain the original nested rename function, dataframe preparation, 8×5 figure size, bar widths, adjacent BASE/REF bars, colors/hatches, legend, title, SPEC x-axis and 200 DPI save settings. Group changes naturally affect data, legends and assigned colors.
- Legacy maps and `xx_ANALYSE` switches remain, but new entry points select plots using metadata and `--draw`. Intel/ROB functions and branches remain outside this CLI plot set.
- Lowercase L1 names become CLI names and filenames; names must start with an ASCII letter/digit and contain only letters, digits, underscores or hyphens. Case collisions and reserved tags `total`, `custom`, `intel_topdown`, `robhead` are rejected.

Existing cross-issue-width scaling is unchanged: all numeric fields except `commitInstr`, including `cpi` and `coverage`, are scaled. Cross-width comparisons remain unverified. The existing 30-component rendering limit is retained; current hierarchical plots use at most 10 components. The existing `threading.Semaphore` does not bound multiprocessing concurrency; use an external serial wrapper or a version with a real worker limit on shared servers.

### Standalone draw.py

Existing weighted CSVs and matching metadata suffice; no log parsing or weights JSON is needed:

```shell
python3 /path/to/XiangShan/scripts/top-down/draw.py \
  -b /path/to/results-weighted_base.csv -r '' \
  --metadata /path/to/topdown-metadata.json --draw total core

python3 /path/to/XiangShan/scripts/top-down/draw.py \
  -b /path/to/base.csv -r /path/to/ref.csv \
  --metadata /path/to/topdown-metadata.json \
  --base-label Base --ref-label Feature1 --draw custom
```

The existing default BASE/REF paths are retained; present files are selected. Use `-r ''` to exclude the default REF file. `-m/--metadata` is required and `--draw` is optional. `--issue-width` remains available for the historical analysis interface and does not rescale hierarchical plots. Main-entry `--base-issue/--ref-issue` retain their existing weighting role. Python callers use `draw(csv_paths, labels, issue_width, analyse_jobs)` with maps from `configs.build_rename_maps(metadata, requested)`. Missing maps raise an error; an empty list draws nothing. See `--help` for all arguments.
