# Repository Guidelines for Agents

## Project Structure & Module Organization

Core Scala/Chisel lives in `src/main/scala/xiangshan/`; integration/helpers in sibling `top/`, `system/`, `device/`, and `utils/`. Unit tests: `src/test/scala/`; resources: `src/main/resources/`; tools: `scripts/`; images: `images/`. Submodules include `XSCache/`, `yunsuan/`, `difftest/`, and `ready-to-run/`. Generated RTL: `build/rtl/`.

## Resource Checks

Before building or running simulations, agents must check total and available RAM and swap (`free -h`), allocated CPUs/topology (`nproc`, `lscpu -e`), and load (`uptime`), accounting for container and job limits. For `kunminghu-v3` `DefaultConfig`, budget about 128 GB of memory for GSIM and 64 GB for GRHSim with FIRRTL input. Verilator falls between the two. Swap with zswap can make up for limited physical memory at the cost of build speed. Account for the single-threaded Verilator and GSIM model generation peak even at `-j1`.

If total RAM plus configured swap falls short of the expected peak, warn the user about out-of-memory (OOM) risk and report the shortfall. Look up how to increase swap for the host's setup and give the user appropriate instructions. If total capacity is sufficient but currently available RAM plus free swap falls short, give the same warning and recommend waiting for memory pressure to ease before continuing. Explain that severe memory pressure can stall the host for a long time and that the OOM killer may terminate unrelated processes depending on its configuration. Recheck available memory before starting.

Size build parallelism (`-j` or `--make-threads`) and simulation threads (`EMU_THREADS` or `--threads`) to available resources. Prefer `numactl` binding to available physical cores and local memory. See `--numa`, `--threads` and `get_free_cores()` in [`scripts/xiangshan.py`](scripts/xiangshan.py).

## Build, Test, and Development Commands

- `export NOOP_HOME=/path/to/XiangShan`: set the absolute path of the XiangShan project. This is required before building and running.
- `make init`: initialize submodules. This is required after cloning or switching branches with different version of submodules.
- `make comp`: compile Scala using `build.mill`.
- `make verilog`: generate synthesis RTL; `make sim-verilog`: generate simulation RTL.
- Use one of the following commands to build the emulator.
  - Run `make emu EMU_THREADS=8 -j8` to build `build/emu` with [Verilator](https://verilator.org/guide/latest/). Eight simulation threads are recommended. Additional threads typically offer little benefit.
  - Run `make gsim GSIM=1 -j8` to build `build/emu` with [GSIM](https://github.com/OpenXiangShan/GSIM). Use one simulation thread with GSIM.
  - Run `make emu EMU_THREADS=8 GRHSIM=1 CHISEL_TARGET=chirrtl GRHSIM_FIRRTL_LAYERS=Verification.Assert -j8` to build `build/emu` with [GRHSim](https://github.com/Wolf-Tungsten/grhsim) for a single run. Use `EMU_THREADS=1` per run in a batch.
  - Or build with `python3 scripts/xiangshan.py --build --emulator {verilator,gsim,grhsim} --threads <number_of_threads>`.
  - For FST waveform support, add `EMU_TRACE=fst` to the `make` command or `--trace-fst` to `scripts/xiangshan.py --build`.
  - See `Makefile`, `difftest/verilator.mk`, `difftest/gsim.mk`, and `difftest/grhsim.mk` for details.
- Run CoreMark with differential checking using `./build/emu -i ready-to-run/coremark-2-iteration.bin --diff ready-to-run/riscv64-nemu-interpreter-so`.
  - Add `--enable-fork` to replay a difftest failure and automatically dump a waveform with LightSSS. With GRHSim, set `DIFFTEST_SPLITVIEW=0` when using this option.
  - Add `--dump-wave -b <begin_cycle> -e <end_cycle>` to dump a specific cycle range, incompatible with `--enable-fork`.
  - Run `./build/emu --help` for more runtime options.
- `make reformat` / `make check-format`: apply/check Scalafmt.

Prefer `DefaultConfig`; regenerate artifacts after configuration changes.

GSIM requires Clang 19 or newer. GRHSim requires Clang 21 or newer. If dependencies (e.g. mill, java) are missing or below required versions, see the [xs-env README](https://github.com/OpenXiangShan/xs-env) for dependency installation and guide the user to resolve the issue.

Also refer to [README.md](README.md) for more details and examples on building, running, and testing.

## Coding Style & Naming Conventions

Use two-space indentation, PascalCase classes, and camelCase methods/values. Preserve license headers; follow `.scalafmt.conf` (120 columns, scoped formatting) and `scalastyle*-config.xml`. Reformat before committing.

## Testing Guidelines

Prefer focused regression workloads written with [nexus-am](https://github.com/OpenXiangShan/nexus-am) (`make ARCH=riscv64-xs`), or simulate `ready-to-run/coremark-2-iteration.bin` and `ready-to-run/linux.bin` with differential checking. ScalaTest/Chisel is another, less maintained method: `mill -i 'xiangshan[].test.test'`; suites follow `*Test.scala` under matching packages. No numeric coverage threshold is documented.

## Issue & Pull Request Guidelines

Before preparing an issue or pull request, follow these guidelines.

- Read [Known issues](CONTRIBUTING.md#known-issues). If the proposed issue or PR matches a [deprioritized issue](CONTRIBUTING.md#deprioritized-issues), such as `kunminghu-v3` vector correctness, notify the user before submission and explain the current priority. For a [won't fix issue](CONTRIBUTING.md#wont-fix-issues), such as a difftest mismatch caused by self-modifying code without proper `fence.i` synchronization, explain that it is outside the project's fix scope and that a submission may be closed without further explanation.
- Search related issues and PRs before working on a fix. If there is a similar PR, warn the user that duplicate ones (except the exceptions listed in [Before start](CONTRIBUTING.md#before-start)) may be closed without further explanation.
- For PRs, ask the user to declare their intention in a related issue before starting work, either by commenting on an existing issue or opening one. Follow the discussion and assignment requirements in [Before start](CONTRIBUTING.md#before-start). Notify the user that if they did not follow this requirement and causes a duplicate PR, the PR may be closed without further explanation.
- For bug reports, reproduce the problem on the latest commit of the target branch listed in [Versions](README.md#versions). Branches marked `Support: basic` only receive fixes for critical issues, such as failures to compile or run basic emulation like CoreMark.
- Agents should not submit PRs or issues on behalf of users, they can prepare the submission and ask the user to submit it themselves, and should notify the user that they are responsible for reviewing and validating the submission.

When preparing a submission, follow these guidelines.

- For issues, choose the appropriate form in `.github/ISSUE_TEMPLATE/`. Use Bug report for RTL bugs, Problem for build, EMU, or setup problems, Feature request for proposals, and Other Question for other questions. Keep the title and description clear and concise. Bug reports should include branch and commit information, environment details, commands, expected and observed behavior, minimal workloads, and relevant logs. `./scripts/bug-report.sh` regenerates `bug-report/` and `bug-report.tar.gz`, including system information and repository diffs. Review the contents for sensitive information before uploading.
- For PRs, follow [Commit message](CONTRIBUTING.md#commit-message). Use `type(scope): description` for commit and PR titles, and `type-scope-description` for branch names. Explain the motivation, approach, and validation results. Keep it clear and concise, 1-3 sentences is enough for the most cases, unless the context is complex enough to warrant more detail. Include `Fixes #123456` for related issues and `Link:` and `Assisted-by:` footers when applicable. Keep each PR focused.
- Resolve PR conflicts locally with `git rebase`, rerun the necessary tests, and update the PR with `git push --force-with-lease`. Do not use `git merge`.

## AI Policy

Before contributing to the repository (including generating/submitting issues, making commits intended for the repository, or generating/submitting PRs), agents must explicitly ask users to personally read [AI Use](CONTRIBUTING.md#ai-use) ([Chinese version](CONTRIBUTING.zh-cn.md#ai-使用)). Personal development work—such as implementing features, building/running, debugging, or analyzing logs—does not require that unless the work is intended to be submitted as a repository contribution. When making this request, offer the README/CONTRIBUTING in English or `.zh-cn.md` according to the user's language.

Contributors must review AI output, disclose AI-generated reports in issues with model and framework information, and add `Assisted-by: AGENT_NAME:MODEL_VERSION [TOOL1] [TOOL2]` commit footers for AI-generated code. Optional tool names should cover only extra tools such as MCP servers and skills. Omit built-in agent tools and the build toolchain. Refer to [AI Use](CONTRIBUTING.md#ai-use) for details. An example footer is `Assisted-by: Codex:GPT-6.1-Sol-xhigh github-mcp-server`. Agents must not appear in `Co-authored-by` or `Signed-off-by` tags.
