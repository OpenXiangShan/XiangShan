# Repository Guidelines for Agents

## Project Structure & Module Organization

Core Scala/Chisel lives in `src/main/scala/xiangshan/`; integration/helpers in sibling `top/`, `system/`, `device/`, and `utils/`. Unit tests: `src/test/scala/`; resources: `src/main/resources/`; tools: `scripts/`; images: `images/`. Submodules include `XSCache/`, `yunsuan/`, `difftest/`, and `ready-to-run/`. Generated RTL: `build/rtl/`.

## Resource Checks

Before building or running simulations, agents must check available RAM/swap (`free -h`), allocated CPUs/topology (`nproc`, `lscpu -e`), and load (`uptime`), accounting for container/job limits. Building `kunminghu-v3` `DefaultConfig` needs about 128 GB RAM; 64 GB RAM + 64 GB swap with zswap also works, slightly slower. `-j` controls parallel Clang compilation; single-threaded Verilator/GSIM model generation still needs ~100 GB memory. Treat this as a hard minimum even at `-j1`. Size build parallelism and simulation threads to available resources. Prefer `numactl` binding to available physical cores and local memory; see [`scripts/xiangshan.py`](scripts/xiangshan.py), `--numa`, and `--threads`.

## Build, Test, and Development Commands

- `export NOOP_HOME=/path/to/XiangShan`: set the absolute path of the XiangShan project. This is required before building and running.
- `make init`: initialize submodules. This is required after cloning or switching branches with different version of submodules.
- `make comp`: compile Scala using `build.mill`.
- `make verilog`: generate synthesis RTL; `make sim-verilog`: generate simulation RTL.
- `make emu -j8`: build with [Verilator](https://verilator.org/guide/latest/).
- `make gsim GSIM=1 -j8`: build `build/emu` with [GSIM](https://github.com/OpenXiangShan/GSIM); retain `GSIM=1` for its difftest configuration.
- Also see `Makefile`, `difftest/verilator.mk`, and `difftest/gsim.mk` for details.
- `./build/emu -i ready-to-run/coremark-2-iteration.bin --diff ready-to-run/riscv64-nemu-interpreter-so`: run CoreMark with differential checking.
- `./build/emu --help` for more runtime options.
- `make reformat` / `make check-format`: apply/check Scalafmt.

Prefer `DefaultConfig`; regenerate artifacts after configuration changes.

If dependencies (e.g. mill, java, verilator) are missing, refer to [xs-env](https://github.com/OpenXiangShan/xs-env)'s README and its `install-scripts` directory for installation.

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
