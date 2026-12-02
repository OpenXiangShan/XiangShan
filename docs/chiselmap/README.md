# ChiselMap 使用指南

ChiselMap 是香山仿真中的轻量统计工具。它按 key 在 C++ 中即时累加数据，仿真结束后导出 CSV/TXT，并可自动生成便于浏览的 HTML 报告。

## 构建

构建支持与运行采集由两个开关控制：

- `WITH_CHISELMAP=1`：构建/生成阶段包含 ChiselMap 支持。普通仿真默认开启；RELEASE、FPGA 和 VCS 构建会关闭。
- `--dump-chiselmap`：运行阶段打开本次仿真的统计与导出。默认关闭。

在 XiangShan 仓库根目录构建仿真器：

```bash
make emu CONFIG=MinimalConfig EMU_THREADS=8 \
  NOOP_HOME="$PWD" NEMU_HOME=../NEMU -j8
```

这里假设 NEMU 位于 XiangShan 仓库的同级目录；如果实际位置不同，请把 `NEMU_HOME` 改为对应路径。只有构建 ChiselMap 支持被显式关闭时，才需要加 `WITH_CHISELMAP=1`。若构建环境无法直接访问依赖仓库，可按本机网络配置在 `make` 前使用代理工具。

构建完成后，运行 `build/emu` 时仍需传入 `--dump-chiselmap` 才会采集数据。

## 运行

下面以 microbench 为例，将前 1000 条指令作为 warmup，并将整次仿真的周期上限设为 10000 周期（包含 warmup 阶段）：

```bash
mkdir -p build/chiselmap-results
build/emu \
  -i ready-to-run/microbench.bin \
  --diff ready-to-run/riscv64-nemu-interpreter-so \
  --dump-chiselmap \
  --chiselmap-prefix build/chiselmap-results/microbench \
  -W 1000 \
  -C 10000
```

参数说明：

- `--dump-chiselmap`：打开本次运行的统计与结果导出；省略时不会更新 map，也不会生成报告。
- `--chiselmap-prefix`：设置 CSV、TXT 和 HTML 共用的文件名前缀。
- `-W 1000`：设置 warmup 指令数。到达 warmup 边界时单独导出 warmup 统计并清空累计 map，之后开始正式统计。
- `-C 10000`：设置本次仿真的总周期上限，包含 warmup 阶段；它不是 warmup 结束后的额外周期数。

warmup 边界清空的是 ChiselMap 的累计结果。边界前进入流水线、边界后才提交的指令，仍可能把跨边界的延迟记入正式统计；需要严格隔离该类样本时，应在解释结果时考虑这一点。

`-I`、`-C` 等数值参数使用整数，不支持 `1M` 这样的后缀写法。镜像、参考模型路径和 warmup 大小应按实际测试调整。

## 查看结果

对前面的示例，正式结果以 `build/chiselmap-results/microbench` 为前缀，例如：

```text
microbench.html
microbench.hart0_PC.csv
microbench.hart0_PCLatency.csv
microbench.hart0_PCLatency.txt
```

warmup 结果使用 `microbench.warmup` 前缀，例如 `microbench.warmup.html`。仿真会先写 CSV/TXT，再调用 Python 脚本生成 HTML；HTML 是独立文件，可用浏览器直接打开。HTML 生成失败时，CSV/TXT 原始数据仍然可用。

查看交互报告时，请在文件管理器中找到生成的 `.html` 文件，双击用默认浏览器打开；也可以右键选择 Chrome、Firefox 等浏览器。如果你在 VS Code 中打开后只看到 HTML 源码，说明文件被当作文本查看了，请改用浏览器打开。报告的数据和样式都嵌在 HTML 文件中，不需要同时打开 CSV，也不需要启动本地服务器。

**建议优先使用 HTML 报告查看结果**：它支持在统计表和核心之间切换、搜索 PC、按列排序和分页，能更直观地浏览热点。需要脚本处理或核对完整原始字段时，再使用同目录下的 CSV/TXT 文件。

自动生成 HTML 需要 Python 3，并要求运行时 `NOOP_HOME` 所指向的 XiangShan 源码目录中保留 `scripts/chiselmap-report.py` 和 `scripts/chiselmap-report.html`。

若已有 CSV 需要重新生成报告，可在 XiangShan 仓库根目录运行：

```bash
python3 scripts/chiselmap-report.py build/chiselmap-results/microbench
```

## 统计口径与限制

- `PC` 按压缩 ROB 的代表槽位统计提交次数，不等同于精确架构指令数。
- `PCRobHead` 统计首个提交 entry 的代表 PC。
- `PCRobBlock` 统计队头 entry 等待写回的周期。当前 V3 中，`PCRobBlock` 和 `PCRobUopBlock` 使用相同判定，不能作为两类独立开销相加。
- `PCLatency` 按 PC 累计代表槽位各阶段时间差，并记录各阶段有效样本数。平均值应使用对应阶段的有效样本数；没有有效样本不表示耗时为零。
- 多条指令的驻留时间可能重叠，因此延迟累计值不等于程序运行时间，也不等于 TIP 的逐周期时间分摊结果。

CSV 表头是字段定义的依据；处理数据时请按列名读取，不要假设字段排列与 Scala Bundle 声明顺序一致。
