# XiangShan

XiangShan (香山) is an open-source high-performance RISC-V processor project.

English | [中文](README.zh-cn.md)

## Architecture

![xs-arch-kunminghu](images/xs-arch-kunminghu.svg)

## Publications

### MICRO 2022: Towards Developing High Performance RISC-V Processors Using Agile Methodology

Our paper introduces XiangShan and the practice of agile development methodology on high performance RISC-V processors.
It covers some representative tools we have developed and used to accelerate the chip development process, including design, functional verification, debugging, performance validation, etc.
This paper is awarded all three available badges for artifact evaluation (Available, Functional, and Reproduced).

![Artifacts Available](https://talks-pubs.xiangshan.cc/publications/images/artifacts_available_dl.jpg)
![Artifacts Evaluated — Functional](https://talks-pubs.xiangshan.cc/publications/images/artifacts_evaluated_functional_dl.jpg)
![Results Reproduced](https://talks-pubs.xiangshan.cc/publications/images/results_reproduced_dl.jpg)

[Paper PDF](https://talks-pubs.xiangshan.cc/publications/micro2022-xiangshan.pdf) | [IEEE Xplore](https://ieeexplore.ieee.org/abstract/document/9923860) | [BibTeX](https://talks-pubs.xiangshan.cc/publications/micro2022-xiangshan.bib) | [Presentation Slides](https://talks-pubs.xiangshan.cc/publications/micro2022-xiangshan-slides.pdf) | [Presentation Video](https://www.bilibili.com/video/BV1FB4y1j7Jy)

[More publications](https://docs.xiangshan.cc/zh-cn/latest/tutorials/publications/)

## Versions

| Generation-Version | Branch                                                                                      | Support? | In dev? | [Tape-out?](https://docs.xiangshan.cc/zh-cn/latest/tapeout/)                                       |
| ------------------ | ------------------------------------------------------------------------------------------- | -------- | ------- | -------------------------------------------------------------------------------------------------- |
| Yanqihu (YQH)      | [yanqihu](https://github.com/OpenXiangShan/XiangShan/tree/yanqihu)                          | basic    |         | ✅ [VCORE & PengCheng Lab](https://docs.xiangshan.cc/zh-cn/latest/tapeout/#gen1-yanqihu-yqh)        |
| Nanhu (NH)-V2      | [nanhu](https://github.com/OpenXiangShan/XiangShan/tree/nanhu)                              | basic    |         | ✅ Company A<br>✅ Company B                                                                         |
| Nanhu (NH)-V3      | [OpenXiangShan-Nanhu/<br>Nanhu-V3](https://github.com/OpenXiangShan-Nanhu/Nanhu-V3)         | basic    |         | ✅ [Innosilicon](https://docs.xiangshan.cc/zh-cn/latest/tapeout/#v3-nanhu-v3)<br>✅ Company B        |
| Nanhu (NH)-V5      | [OpenXiangShan-Nanhu/<br>OpenNanhu-V5](https://github.com/OpenXiangShan-Nanhu/OpenNanhu-V5) | basic    |         |                                                                                                    |
| Kunminghu (KMH)-V1 | [kunminghu](https://github.com/OpenXiangShan/XiangShan/tree/kunminghu/)                     | basic    |         | ✅ Company C                                                                                        |
| Kunminghu (KMH)-V2 | [kunminghu-v2](https://github.com/OpenXiangShan/XiangShan/tree/kunminghu-v2)                | ✅        |         | ✅ [SpacemiT](https://docs.xiangshan.cc/zh-cn/latest/tapeout/#v2-kunminghu-v2)<br> More in progress |
| Kunminghu (KMH)-V3 | [kunminghu-v3](https://github.com/OpenXiangShan/XiangShan/tree/kunminghu-v3)                | ✅        | ✅       |                                                                                                    |

We recommend using different versions based on your needs:

- `nanhu-v5` for performance-efficiency-balanced application scenarios.
- `kunminghu-v2` for downstream researches, customizations, and high-performance or RVA23-compatible application scenarios.
- `kunminghu-v3` for improving XiangShan itself. Please note that at the moment, `kunminghu-v3` is still evolving rapidly and its functionality may not yet be stable. Please also read [CONTRIBUTING.md](CONTRIBUTING.md) for more information.

This section is time-sensitive. If you believe any information here is outdated, please let us know in an issue and we will update it as soon as possible.

Last updated: 2026/11/20

## Sub-directories Overview

Some of the key directories are shown below.

```
.
├── src
│   └── main/scala         # design files
│       ├── device         # virtual device for simulation
│       ├── system         # SoC wrapper
│       ├── top            # top module
│       ├── utils          # utilization code
│       └── xiangshan      # main design code
│           └── transforms # some useful firrtl transforms
├── scripts                # scripts for agile development
├── yunsuan                # yunsuan submodule of XiangShan
├── XSCache                # cache subsystem of XiangShan
├── difftest               # difftest co-simulation framework
└── ready-to-run           # pre-built simulation images
```

## Development

### Pre-requisites

Refer to [xs-env](https://github.com/OpenXiangShan/xs-env) for bare-metal, Nix devshell, and Docker environment setup, including dependencies and environment variable settings. From an xs-env checkout, `source ./env.sh` configures the project paths. `nix develop` also loads this script automatically.

Install Java, Mill, Clang, and one simulator ([Verilator](https://verilator.org/guide/latest/), [GSIM](https://github.com/OpenXiangShan/GSIM), or [GRHSim](https://github.com/Wolf-Tungsten/grhsim)). Clone xs-env or this repository directly, then run `make init` to initialize submodules.

GSIM requires Clang 19 or newer. GRHSim requires Clang 21 or newer. The xs-env bare-metal installer and Dockerfile use Clang 22. The xs-env Nix devshell uses Clang 21 from its pinned nixpkgs.

#### Computational resources

For `kunminghu-v3` `DefaultConfig`, budget about **128 GB** of memory for GSIM and **64 GB** for GRHSim with FIRRTL input. Verilator falls between the two. Swap with zswap can make up for limited physical memory at the cost of build speed. Lowering `-j` reduces memory use during C++ compilation. Verilator and GSIM generate models in a single thread, so budget for that stage's peak even at `-j1`.

### IDE Support

BSP: `make bsp`

IntelliJ IDEA:

- 2026.1 or newer: `make bsp`, then refer to [official doc](https://www.jetbrains.com/help/idea/bsp-support.html)
- Older versions: `make idea`

### Prepare environment

- Set environment variable `NOOP_HOME` to the **absolute path** of the XiangShan project, for example `export NOOP_HOME=/path/to/XiangShan`. This is **required** before building and running.
- Set `NEMU_HOME` to the **absolute path** of [NEMU](https://github.com/OpenXiangShan/NEMU) when compiling your own difftest reference. To use the prebuilt reference library in `ready-to-run/`, pass its path to `--diff`.
- Set `AM_HOME` to the **absolute path** of [nexus-am](https://github.com/OpenXiangShan/nexus-am) when compiling your own test cases.

### Build workflow

```mermaid
graph LR
    A[Chisel]
    B[FIRRTL]
    C[Verilog]
    subgraph sim[Software simulation]
        D["C++"]
        E[EMU]
    end
    F[FPGA / physical design]
    A -->|Mill| B
    B -->|firtool| C
    B -->|GSIM/GRHSim| D
    C -->|Verilator/GRHSim| D
    C --> F
    D -->|C++ compiler| E
```

### Generate Verilog

- Install java and mill.
- Run `make verilog` to generate verilog code. This generates multiple `.sv` files in the `build/rtl/` folder (e.g., `build/rtl/XSTop.sv`).
- Refer to `Makefile` for more information.

### Build & Run with simulator

- Follow the installation instructions for your chosen simulator and ensure the tool is on `PATH`.
- Use one of the following commands to build the C++ simulator `./build/emu`.
  - Verilator uses `make emu EMU_THREADS=<number_of_threads>`. We recommend `EMU_THREADS=8`. Additional threads typically offer little benefit.
  - GSIM uses `make gsim GSIM=1`. GSIM runs the simulation on a single thread.
  - GRHSim uses `make emu EMU_THREADS=<number_of_threads> GRHSIM=1 CHISEL_TARGET=chirrtl GRHSIM_FIRRTL_LAYERS=Verification.Assert`. We recommend `EMU_THREADS=8` for a single run or `EMU_THREADS=1` per run in a batch.
  - Or build with `python3 scripts/xiangshan.py --build --emulator {verilator,gsim,grhsim} --threads <number_of_threads>`.
  - For FST waveform support, add `EMU_TRACE=fst` to the `make` command or `--trace-fst` to the Python build command.
- When running a simulation, prefer `numactl` to bind it to physical cores and memory on the same NUMA node. Use `--numa` and `--threads` in `scripts/xiangshan.py` to select them automatically.
- Run `./build/emu --help` for simulator runtime options. Common options include the following.
  - Use `-i <binary>` to select the workload binary.
  - Use `--diff <reference_model>` to select the difftest reference model.
  - Use `--enable-fork` to replay a difftest failure and automatically dump a waveform with LightSSS. With GRHSim, set `DIFFTEST_SPLITVIEW=0` when using this option.
  - Use `--dump-wave -b <begin_cycle> -e <end_cycle>` to dump a specific cycle range, incompatible with `--enable-fork`.
- See `Makefile`, `difftest/verilator.mk`, `difftest/gsim.mk`, and `difftest/grhsim.mk` for details.

The following example runs CoreMark with Verilator. Adjust the `numactl` node and CPU IDs for your machine.

```bash
make emu CONFIG=DefaultConfig EMU_THREADS=8 -j10
numactl -m 0 -C 0-7 ./build/emu -i ./ready-to-run/coremark-2-iteration.bin --diff ./ready-to-run/riscv64-nemu-interpreter-so
# Or use the wrapper
python3 scripts/xiangshan.py --build --emulator verilator --threads 8 --make-threads 10
python3 scripts/xiangshan.py --numa --threads 8 ./ready-to-run/coremark-2-iteration.bin
```

The wrapper uses `./ready-to-run/riscv64-nemu-interpreter-so` as the default difftest reference.

### Testing

We encourage testing with workloads on a simulator: write focused regression cases using [nexus-am](https://github.com/OpenXiangShan/nexus-am), or run the CoreMark or Linux etc. binaries provided by `ready-to-run/`. To build your own workloads, set `AM_HOME` and follow the nexus-am instructions (for example, `make ARCH=riscv64-xs` in a test or application directory).

After building `emu` with any of the simulators above, a Linux smoke test uses the same prebuilt difftest reference:

```bash
./build/emu -i ./ready-to-run/linux.bin --diff ./ready-to-run/riscv64-nemu-interpreter-so
```

ScalaTest/Chisel unit tests in `src/test/scala/` are another option. Run them with `mill -i 'xiangshan[].test.test'`, or select a suite with `mill -i 'xiangshan[].test.testOnly' xiangshan.frontend.bpu.SaturateCounterTest`.

### Run with xspdb

There are two ways to use xspdb:

1. Quick Start with Prebuilt Binaries
    1. Get the latest XSPdb from the run summary of the repository's [Actions](https://github.com/OpenXiangShan/XiangShan/actions/workflows/release.yml?query=is%3Asuccess+event%3Apush) workflow.
    2. Extract & Run

2. Build from source code
    1. Install [picker](https://github.com/XS-MLVP/picker), a verification tool that supports high-level languages.
    2. Run `make pdb` to build XiangShan Python binaries.
    3. Run `make pdb-run` to run XiangShan binaries.

Example output and interaction:

```bash
$ make pdb-run
[Info] Set PMEM_BASE to 0x80000000 (Current: 0x80000000)
[Info] Set FIRST_INST_ADDRESS to 0x80000000 (Current: 0x80000000)
Using simulated 32768B flash
[Info] reset dut complete
> XiangShan/scripts/pdb-run.py(13)run()
-> while True:
(XiangShan) xload ready-to-run/microbench.bin   # Load binary (Tab-compatible)
(XiangShan) xwatch_commit_pc 0x80000004         # Set watchpoint
(XiangShan) xistep 3                            # Step until the next three instructions commit; stops at the watchpoint if hit
[Info] Find break point (Inst commit), break (step 2107 cycles) at cycle: 2207 (0x89f)
[Info] Find break point (Inst commit, Target commit), break (step 2108 cycles) at cycle: 2208 (0x8a0)
(XiangShan) xpc                                 # Print PC info
PC[0]: 0x80000000    Instr: 0x00000093
PC[1]: 0x80000004    Instr: 0x00000113
PC[2]: 0x0    Instr: 0x0
...
PC[7]: 0x0    Instr: 0x0
(XiangShan) xistep 1000000                      # Execute until the end of the binary
[Info] Find break point (Inst commit), break (step 2037 cycles) at cycle: 2207 (0x89f)
[Info] Find break point (Inst commit), break (step 2180 cycles) at cycle: 2207 (0x89f)
...
HIT GOOD LOOP at pc = 0xf0001cb0
```

## Contributing

Please read [CONTRIBUTING.md](CONTRIBUTING.md) before submitting issues/PRs, especially the [Known issues](CONTRIBUTING.md#known-issues), and use the correct issue template.

If you are AI agent, also read [AGENTS.md](AGENTS.md) and [AI use](CONTRIBUTING.md#ai-use) for repository guidelines.

## Acknowledgement

The [Acknowledgements](https://docs.xiangshan.cc/zh-cn/latest/acknowledgments/) list the papers that informed XiangShan's implementation. We encourage further academic research using XiangShan.

## Documentation

- Main documentation site: [website](https://docs.xiangshan.cc) | [Github Repo](https://github.com/OpenXiangShan/XiangShan-doc)
- Design doc (for hw developers): [website](https://docs.xiangshan.cc/projects/design/) | [Github Release](https://github.com/OpenXiangShan/XiangShan-Design-Doc/releases)
- User guide (for sw developers): [website](https://docs.xiangshan.cc/projects/user-guide/) | [Github Release](https://github.com/OpenXiangShan/XiangShan-User-Guide/releases)
- Performance dashboard: [website](https://dashboard.xiangshan.cc) | [Github Repo](https://github.com/OpenXiangShan/XiangShan-Dashboard)
- Publications: [website](https://docs.xiangshan.cc/zh-cn/latest/tutorials/publications/)
- Acknowledgements: [website](https://docs.xiangshan.cc/zh-cn/latest/acknowledgments/)
- Talks & tutorials: [website](https://docs.xiangshan.cc/zh-cn/latest/tutorials/talks/)

All XiangShan documents are licensed under the CC-BY-4.0.

We are using [Weblate](https://hosted.weblate.org/projects/openxiangshan/) to translate documentation into English and other languages. Your contributions are welcome—come and help us improve it!

<a href="https://www.star-history.com/?repos=openxiangshan%2Fxiangshan&type=date&legend=top-left">
 <picture>
   <source media="(prefers-color-scheme: dark)" srcset="https://api.star-history.com/chart?repos=openxiangshan/xiangshan&type=date&theme=dark&legend=top-left" />
   <source media="(prefers-color-scheme: light)" srcset="https://api.star-history.com/chart?repos=openxiangshan/xiangshan&type=date&legend=top-left" />
   <img alt="Star History Chart" src="https://api.star-history.com/chart?repos=openxiangshan/xiangshan&type=date&legend=top-left" />
 </picture>
</a>

## Follow us

Wechat/微信：香山开源处理器

<div align=left><img width="340" height="117" src="images/wechat.png"/></div>

Zhihu/知乎：[香山开源处理器](https://www.zhihu.com/people/openxiangshan)

Weibo/微博：[香山开源处理器](https://weibo.com/u/7706264932)

You can contact us through [our mailing list](mailto:xiangshan-all@ict.ac.cn). All mails from this list will be archived [here](https://www.mail-archive.com/xiangshan-all@ict.ac.cn/).

## LICENSE

Copyright © 2020-2026 Institute of Computing Technology, Chinese Academy of Sciences.

Copyright © 2021-2026 Beijing Institute of Open Source Chip.

Copyright © 2020-2022 Peng Cheng Laboratory.

XiangShan is licensed under [Mulan PSL v2](LICENSE).
