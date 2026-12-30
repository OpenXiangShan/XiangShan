# Contributing to XiangShan

English | [中文](CONTRIBUTING.zh-cn.md)

## Table of Contents

- [Contributing to XiangShan](#contributing-to-xiangshan)
  - [Table of Contents](#table-of-contents)
  - [Before contributing](#before-contributing)
  - [Bug Report](#bug-report)
    - [Known issues](#known-issues)
      - [Deprioritized issues](#deprioritized-issues)
      - [Won't fix issues](#wont-fix-issues)
  - [Feature Request](#feature-request)
  - [Pull Request](#pull-request)
    - [Before start](#before-start)
    - [Commit message](#commit-message)
    - [Review/CI Process](#reviewci-process)
  - [Build and Usage Problems](#build-and-usage-problems)
  - [Other Question](#other-question)
  - [AI Use](#ai-use)

## Before contributing

First of all, thank you for your interest in and support for XiangShan. Before opening an issue or submitting a pull request, we recommend that you complete the following checks:

- Read the relevant documents and manuals, such as the [XiangShan design documents](https://docs.xiangshan.cc/projects/design/en) and the [RISC-V ISA Manual](https://github.com/riscv/riscv-isa-manual).
- Read the [Versions](README.md#versions) section for the maintenance and development status of XiangShan branches.
  - For `Support: basic` branches, we only address critical issues, such as failures to compile or run basic emulation. Other bug fixes and new features are outside the support scope.
  - For `Support: ✅` branches, we will accept bug fixes.
  - For `In dev: ✅` branches, we will accept both feature requests and bug fixes. Please also check the [Known issues](#known-issues) section for the current priorities of the branch.
- Search existing issues, especially the FAQ and example issues under the [`type: example`](https://github.com/OpenXiangShan/XiangShan/issues?q=sort%3Aupdated-desc%20state%3Aclosed%20label%3A%22type%3A%20example%22) label.
- We accept reports in either Chinese or English; however, for broader international collaboration, English is recommended.
- We accept content assisted by AI tools, but there are conditions. Please read the [AI Use](#ai-use) section carefully.
- We primarily use [GitHub Issues](https://github.com/OpenXiangShan/XiangShan/issues) and [Pull Requests](https://github.com/OpenXiangShan/XiangShan/pulls) to receive contributions and answer questions. If you prefer not to disclose information publicly, you can also contact us via the mailing list at [all@xiangshan.cc](mailto:all@xiangshan.cc).

## Bug Report

If you find a **bug in XiangShan RTL** (for example, a difftest failure), please use the [`Bug report` template](https://github.com/OpenXiangShan/XiangShan/issues/new?template=1-bug_report.yaml).

Please fill in the issue template as completely and accurately as possible, including the branch, commit, observed behavior, environment, test workload, and other requested information. This helps us locate the problem and provide feedback more efficiently.

You can use `./scripts/bug-report.sh` to generate the required attachments. This script collects system information, including the operating system, memory size, and toolchain versions. Please review the contents of `bug-report.tar.gz` before uploading it to ensure that no sensitive information is included.

As required in issue templates, please try your best to find if there is already an issue or PR that describes/addresses the same problem. Please comment on the existing issue or PR to provide your finding/idea, rather than opening a new one. Any duplicate issues will be closed without further explanation.

We also welcome pull requests that fix bugs. Please refer to the [Pull Request](#pull-request) section below.

### Known issues

#### Deprioritized issues

The `kunminghu-v3` main branch is under rapid development. At the moment, our primary focus is functional correctness for the RVA23 profile and performance. The following areas are currently not among our highest priorities. You are still welcome to report related issues, but we may not be able to address them immediately.

- Side-channel security issues, such as timing attacks. Please consider reporting them as a [Feature Request](#feature-request) rather than a bug report.
- Configurability. We cannot guarantee stable compilation or execution for every parameter combination. Please use `DefaultConfig` whenever possible for testing.
- Vector unit correctness. The vector unit in `kunminghu-v3` has been fully reworked, and our current focus is performance improvement. Functional issues may still exist in some corner cases. If you encounter one, please first confirm that it is still reproducible on the latest mainline and check whether there is already a pending PR that addresses it.

#### Won't fix issues

- Compiler issues. We have observed occasional internal compiler errors (ICEs) with Clang 19 and 21, and cases where Clang 19 miscompiles code, causing unexpected program behavior. Try disabling optimizations with `-O0` or disabling SLP vectorization with `-fno-slp-vectorize`, or consider reporting the issue to the compiler community. See also [OpenXiangShan/difftest#968](https://github.com/OpenXiangShan/difftest/pull/968).
- Self-modifying code without `fence.i` synchronization. Modifying code without the required synchronization may cause expected difftest failures. This is because the XiangShan RTL ICache uses software-managed coherence and requires explicit synchronization with the `fence.i` instruction, while NEMU does not implement a cache hierarchy and directly accesses memory for both stores and instruction fetches. Do not report such failures as bugs.
  - Similarly, modifying the page-table entry for the current instruction page may cause difftest failures even when followed by `sfence.vma`. The RTL guarantees that subsequent instructions use the updated mapping. Instructions executed between the page-table change and completion of `sfence.vma`, including `sfence.vma` itself, may use either the updated mapping, as NEMU does, or the old mapping. A difftest failure caused by this difference is expected. Please do not report such failures as bugs.

This section is time-sensitive. If you believe any of the information here is outdated, please let us know in an issue and we will update it as soon as possible.

Last updated: 2026/12/16

## Feature Request

If you would like to propose a **new feature, design improvement, or process enhancement**, please use the [`Feature request` template](https://github.com/OpenXiangShan/XiangShan/issues/new?template=2-feature_request.yaml).

We also welcome pull requests that implement new features. Please refer to the [Pull Request](#pull-request) section below.

## Pull Request

### Before start

1. Search existing PRs to see whether the same problem has already been or is being addressed.
   1. If so, please add your information to the existing PR.
   2. If you believe the existing PR does not solve the problem appropriately, you may submit your own PR after discussing it with the community. Link to the existing PR with `Supersede #123456` on a separate line and explain why your solution is better.
2. Before starting work, discuss it with us and the community in a related issue to avoid duplicated work.
   1. If an issue already exists and not assigned, comment on it to let us know you are working on it.
   2. If the issue is assigned to someone else, discuss it with them and reach an agreement before submitting a PR.
   3. Otherwise, open an issue and select the "I plan to submit a PR" option in the template.
      1. For bug fixes, use a [Bug report issue](#bug-report).
      2. For new features, use a [Feature request issue](#feature-request).
3. Duplicate PRs that do not meet these criteria will be closed without further explanation. Repeated violations may lead to further action, including blocking the contributor.
4. Please run `make reformat` before committing to automatically format the code.
5. Please keep each commit / PR focused on a single topic. Avoid mixing multiple unrelated changes in the same PR.
   1. A PR may include the main functional change together with necessary preparatory refactoring (such as reorganizing port structures), but please split them into separate commits to make review easier.
6. Please configure your Git `user.name` and `user.email` to match your GitHub account. A GitHub-provided anonymous email address is also acceptable.
   1. Please refer to the [official documentation](https://docs.github.com/en/account-and-profile/how-tos/email-preferences/setting-your-commit-email-address).
   2. Run `git config user.{name,email}` to check your current configuration.
   3. If you need to change your configuration, run `git config user.name "Your Name"` and `git config user.email "your.email@example.com"`.

### Commit message

This repository generally follows [conventional commits](https://www.conventionalcommits.org/en/v1.0.0/). Commit messages and PR titles should follow the `type(scope): description` format, and the description should clearly explain what changed and why.

Common `type` values include, but are not limited to:

- `feat`: introduce a new feature.
- `fix`: fix a functional or performance-related bug.
- `perf`: performance tuning. Note that performance features usually belong to `feat`, and performance bug fixes usually belong to `fix`. Use `perf` only for a limited set of cases such as parameter tuning.
- `area` / `timing` / `power`: targeted PPA optimizations.
- `build` / `ci` / `chore`: build system changes, CI updates, or miscellaneous maintenance.
- `docs`: documentation updates.
- `style`: non-functional style-only changes, such as formatting, indentation, or line breaks.
- `refactor`: code restructuring, such as signal renaming or port organization changes.
- `test`: test-related changes.
- `submodule`: submodule updates.

Branch names are also recommended to follow the `type-scope-description` format. The repository `labeler` uses branch name prefixes to automatically add labels to PRs, which helps maintainers triage them more quickly.

In addition, please describe your changes sufficiently in the commit message and the PR description:

- Include the motivation for the change and its expected effect.
- If the PR is related to one or more issues, put `Fixes #ISSUE_NUMBER` on a separate line so that GitHub can automatically link and close them.
- If there is additional information, such as online discussions, technical reports, papers, or other external references, add it at the end with a `Link:` tag.
- If AI tools were used to assist in generating content, follow the requirements in the [AI Use](#ai-use) section and add an `Assisted-by:` tag at the end.
- You may also use other footer tags such as `Signed-off-by` or `Co-authored-by` when appropriate.

A complete example of a commit message:

```text
fix(some-module): fix some bug

The original design has a bug that blabla.

This commit fixes that by doing blabla.

Fixes #123456

Link: url.to.related.information
Assisted-by: Some-AI-Agent:Model-Version Some-MCP-TOOL
Co-authored-by: Another Author <another.author@example.com>
```

### Review/CI Process

We recommend creating a `Draft Pull Request` first, and converting it to `Ready for review` only after rebasing onto the latest mainline, completing self-testing, and getting CI to pass.

PRs from external contributors may not be able to trigger CI automatically. In that case, you can refer to [CODEOWNERS](.github/CODEOWNERS) and `@` the relevant maintainers for help triggering it manually.

Once the PR is marked ready, we will start the review process; until then, you can continue refining it.

If other PRs are merged during review and cause conflicts, resolve them locally with `git rebase`, rerun the necessary tests, and update your PR with `git push --force-with-lease`. Avoid merge commits from `git merge` or GitHub’s web-based conflict resolver.

## Build and Usage Problems

If you encounter **build failures, EMU runtime issues, environment setup problems, or usage workflow problems**, please use the [`Problem` template](https://github.com/OpenXiangShan/XiangShan/issues/new?template=3-problem.yaml).

If you believe the issue comes from a specific environment repository or external tool, please consider filing the issue directly in the corresponding repository, for example:

- [GSIM](https://github.com/OpenXiangShan/GSIM/issues)
- [GRHSim](https://github.com/Wolf-Tungsten/grhsim/issues)
- [NEMU](https://github.com/OpenXiangShan/NEMU/issues)
- [difftest](https://github.com/OpenXiangShan/difftest/issues)
- [xs-env and Docker-based development environment](https://github.com/OpenXiangShan/xs-env/issues)

## Other Question

If your question does not fit into any of the categories above, please use the [`Other Question` template](https://github.com/OpenXiangShan/XiangShan/issues/new?template=4-other_question.yaml).

## AI Use

We encourage responsible use of AI to improve collaboration efficiency. Please keep the following in mind:

- Contributors are responsible for the final content they submit.
- Please manually review any AI-generated code, documentation, tests, or conclusions.
- Please ensure that the submitted content follows project conventions and passes the necessary build, test, and review processes.

In addition, please disclose the use and scope of AI in the following situations:

- No extra disclosure is needed when AI is only used for simple auxiliary tasks such as translation, language polishing, or inline completion.
- If AI is used to generate a complete bug report or similar textual content, please state that in the issue body.
- If AI is used to generate complete code, please add an `Assisted-by: AGENT_NAME:MODEL_VERSION [TOOL1] [TOOL2]` tag at the end of the commit message:
  - `AGENT_NAME`: the AI tool, framework, or agent name, such as Claude or Copilot.
  - `MODEL_VERSION`: the model name and version, such as GPT-4 or GPT-3.5.
  - `[TOOL]`: extra tools used (e.g. MCP, skills), leave empty if not used.
    - The square brackets indicate optional values. Omit the brackets in the commit message.
    - List only extra tools. Omit built-in agent tools such as `exec_command`, `apply_patch`, and `web_search`, and build tools such as `make`, `mill`, `clang`, and `verilator`.
  - Example: `Assisted-by: Codex:GPT-6.1-Sol-xhigh github-mcp-server`.
- AI agents must not appear in `Co-authored-by` or `Signed-off-by` tags.
