# ChiselMap User Guide

ChiselMap collects lightweight profiling data in XiangShan simulations. It aggregates values by key in C++ as the simulation runs, exports CSV and TXT files, and can generate a standalone interactive HTML report.

## Build

- `WITH_CHISELMAP=1` includes ChiselMap instrumentation in the build. Regular Verilator builds through `make emu` enable it by default. Standalone `make sim-verilog` accepts an explicit `WITH_CHISELMAP=1`. RELEASE, FPGA, and VCS builds disable instrumentation.
- `--dump-chiselmap` enables collection and export for an individual simulation run. It is off by default.

Build the simulator from the XiangShan repository root:

```bash
make emu CONFIG=MinimalConfig EMU_THREADS=8 \
  NOOP_HOME="$PWD" NEMU_HOME=../NEMU -j8
```

This command assumes NEMU is next to XiangShan. Set `NEMU_HOME` to its actual location if needed. Add `WITH_CHISELMAP=1` for an ordinary simulation build only if the build setting was explicitly turned off. If your network requires a proxy to reach build dependencies, use your local proxy setup.

## Run

The following microbench example uses the first 1,000 instructions for warmup and caps the entire simulation at 10,000 cycles, including warmup:

```bash
build/emu \
  -i ready-to-run/microbench.bin \
  --diff ready-to-run/riscv64-nemu-interpreter-so \
  --dump-chiselmap \
  --chiselmap-prefix build/chiselmap-results/microbench \
  -W 1000 \
  -C 10000
```

- `--dump-chiselmap` turns on map updates and export for this run.
- `--chiselmap-prefix` sets the output location and name prefix. With no override, EMU creates a new `build/chiselmap-results/chiselmap.run.<unique-suffix>` directory relative to the working directory. Pass a different prefix to organize or relocate the results.
- `-W 1000` sets the warmup instruction count. At the boundary, EMU exports the warmup aggregates separately and starts the measurement phase with empty maps.
- `-C 10000` sets the cycle limit for the entire run, including warmup.

An instruction that entered the pipeline before the warmup boundary and committed afterward can still contribute a latency that spans the boundary. Keep this in mind when interpreting measurements of a specific interval.

If writing the warmup CSV or TXT fails, EMU keeps the warmup snapshot while collecting measurement data in empty maps. At exit, it attempts the final export first and then retries the warmup export once. If the retry fails, the log identifies the incomplete warmup output.

Numeric options such as `-I` and `-C` take integers without suffixes such as `1M`. Adjust the workload image, reference model path, and warmup length to suit your run.

## View results

At startup, EMU prints `ChiselMap output directory:` followed by the run's directory. The example above might produce:

```text
build/chiselmap-results/microbench.run.ABC123/
  microbench.html
  microbench.hart0_PC.csv
  microbench.hart0_PCLatency.csv
  microbench.hart0_PCLatency.txt
  microbench.warmup.html
```

If the run reaches the warmup boundary, its warmup files share the same directory and use the `microbench.warmup` prefix. Running the same command again creates a new directory, so you can open both reports side by side. EMU writes CSV and TXT before invoking the HTML generator. The raw files remain available if HTML generation fails.

**Use the interactive HTML report for browsing results.** Open the `.html` file in a browser by double-clicking it in your file manager or choosing **Open with**. If VS Code shows the HTML source, open the file in a browser instead. The data and styles are embedded in the report, so it opens directly from disk. Use the table and core selectors, PC search, sortable columns, and pagination to explore hotspots. Use the CSV or TXT files for scripting or checking the raw fields.

Automatic HTML generation requires Python 3 and the `scripts/chiselmap/chiselmap-report.py` and `scripts/chiselmap/chiselmap-report.html` files in the XiangShan checkout specified by `NOOP_HOME` at build time.

To rebuild the report, pass the actual file prefix inside the selected run directory:

```bash
python3 scripts/chiselmap/chiselmap-report.py build/chiselmap-results/microbench.run.ABC123/microbench
```

## Interpret the counters

- `PC` counts commits by representative slot in the compressed reorder buffer (ROB). These counts can differ from architectural instruction counts.
- `PCRobHead` counts the representative PC in the first committing ROB entry.
- `PCRobBlock` counts cycles during which the head entry is waiting for writeback. In V3, `PCRobBlock` and `PCRobUopBlock` use the same condition. Adding them would double-count those cycles.
- `PCLatency` sums stage timestamp differences by representative PC and records each stage's valid sample count. Divide by that stage's valid sample count to get an average. A stage with no valid samples has no measured average.
- Instructions can occupy the pipeline concurrently, so their latencies can overlap. The sum describes aggregate residency. See the [TIP attribution design](TIP/tip-attribution-design.md) for a separate method that apportions elapsed cycles.

Read CSV columns by name. The header defines the schema independently of the declaration order in a Scala Bundle.
