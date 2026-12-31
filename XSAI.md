# 昆明湖 V3 接入 XSAISubSys

基线为 `7eaad7f099`。V3 负责译码接入、执行代理、ROB 提交和重定向、扩展 CSR 权限、访存异常与 PTW。XSAISubSys 提供 AMU 译码条目、DU、提交队列、矩阵状态和 CUTE 后端。每个核通过 BundleBridge 将 DuExtensionIO 接到对应 Tile 的 CuteMatrixSubsystem。

| CONFIG | CPU | 后端 | 同步寄存器 |
| --- | --- | --- | --- |
| XsaiMinimalMatrixConfig | Minimal，512 KiB 双 bank L2 | CUTE | 16 |
| XsaiCute128VerifyConfig | Minimal | CUTE | 16 |
| XsaiVerifyConfig | Minimal | CUTE | 32 |
| XsaiKunminghuConfig | Default | CUTE | 32 |
| MinimalConfig | Minimal | 不启用矩阵插件 | 无 |

## 依赖和初始化

在新 worktree 根目录运行。Mill 使用 XSAICache 构建所有配置。XSAISubSys 固定在 006df14，内部 CUTE 为 ba71886。XSAICache 为 6007915，difftest 为 9bb9635。初始化只检出 XSAISubSys 所需的 CUTE，避免递归检出独立工程的依赖。

```bash
export NOOP_HOME="$PWD"
export JAVA_HOME=/usr/lib/jvm/java-21-openjdk-amd64
export PATH="$JAVA_HOME/bin:$PATH"
make init
# 当前实验分支需要这份本地补丁。已应用时跳过。
patch_file="$PWD/scripts/xsai/fault-meta.patch"
git -C XSAISubSys apply --reverse --check "$patch_file" 2>/dev/null || git -C XSAISubSys apply "$patch_file"
mill -i -j 12 'xiangshan[xiangshan].compile'
```

`make init` 通过 `scripts/xsai/apply-patches.sh` 给 XSAICache 应用 `cache.patch`，以适配 V3 预取接口。异常元数据实验使用单独的 `fault-meta.patch`，不改变通用初始化脚本。XSAISubSys 从 `freechips.rocketchip.diplomacy` 导入 `LazyModule` 和 `LazyModuleImp`，香山使用该包中的实现，Rocket 使用该包提供的兼容别名。

## 差分事件延迟

`CuteMatrixSubsystem` 将 `amuCtrlDelay` 直接传给 `CuteBackend` 的 `DiffAmuCtrlEvent` 探针。该参数只影响差分采样，不改变矩阵命令的握手和执行时序。Rocket 使用默认值，香山在 `XsaiCorePlugin` 中显式传参。

| 调用方 | mcfgDelay | msyncDelay | amuCtrlDelay |
| --- | ---: | ---: | ---: |
| Rocket 默认 | 0 | 1 | 1 |
| 香山 V3 CUTE | 2 | 3 | 3 |

## 整核差分

```bash
make emu -j32 CHISEL_VERSION=xiangshan CONFIG=XsaiMinimalMatrixConfig DISABLE_PERF=1 DISABLE_ALWAYSDB=1 JVM_XMX=96G
```

参考模型应启用 AME，最小矩阵配置对应 TLEN 65536 位、TRLEN 512 位、MSYNC 16。

## 综合 RTL

```bash
for cfg in XsaiKunminghuConfig MinimalConfig XsaiVerifyConfig; do
  make verilog CHISEL_VERSION=xiangshan CONFIG="$cfg" BUILD_DIR="build/$cfg" JVM_XMX=96G || exit 1
done
```

切换配置时使用独立的输出目录。修改子模块源码后也要重新生成 RTL。

## 接口约定和覆盖范围

- ROB tag 从高到低为回绕位、条目号、后槽位标志。提交有效按 isCommit 和每路 commitValid 同时判定，提交 PC 来自基线的 diffCommitPc。
- 通过基线的 `extCsrAddrs` 注册 13 个矩阵 CSR。NewCSR 负责地址检查、访问权限和写数据对齐。配置类操作保持非推测执行。
- 默认配置下，香山接入层将 DU 的 `mstatusMsOff`、`vsstatusMsOff` 和矩阵权限输入 `virtMode` 固定为低，忽略 `setMs`。矩阵指令和矩阵 CSR 无需软件预先开启 MS。地址翻译仍使用核内 TLB 的实际虚拟化状态。
- 默认配置下，核内 mstatus、sstatus、vsstatus 保持基线行为。矩阵操作不会更新 MS 或 SD，也不会因 MS 关闭触发首次使用异常。依赖 MS 保存和恢复矩阵上下文的软件、多任务共享矩阵单元和虚拟机隔离均需另行验证。参考模型若在 minit 或显式写入状态寄存器时更新 MS，可能出现差分不一致。
- 地址翻译只覆盖每条矩阵指令的首地址。跨页缓冲区需要物理连续，未逐页检查权限。翻译错误地址随 DU 的异常响应延迟一拍。
- 原生矩阵通道用 AmeIndex 标识请求，读数据经矩阵端口返回，写确认走 TL-D。

## 通用 MMU 接口与 ExtTLB

香山通过 `XiangShanMmuAdapter` 对接 XSAISubSys 的 `MmuIO`，负责 PTW 请求与权限检查。DU 内的 `MmuUnit` 负责缓存翻译结果。

| 香山配置 | bypassMmu | extTlbEntries | 行为 |
| --- | --- | ---: | --- |
| SingleAddrUTlb(16)（默认） | false | 16 | 按 4 KiB 虚拟页和读写类型缓存 |
| External | false | 0 | 每次请求宿主翻译 |
| BarePA | true | 0 | 直接截取物理地址，不请求宿主 |

`io.sfence` 有效或 `io.csr` 变化时，适配器拉高 `flush`，清空 ExtTLB 并重试仍有效的翻译。只有在非虚拟化、非调试、普通 Sv39、无 PMM/MBMC/MMPT、有效地址未变且翻译成功时，适配器才通过 `allowExtTlbRefill` 授权回填。

- 在异常元数据实验前，13 项测试分进程均通过。合跑通过 12 项，第二次展开 CUTE 时触发 SramProto 缓存问题。默认与开启 MS 的真实 CUTE GEMM 分别用时 2603 和 2604 周期。XsaiVerifyConfig 生成 SystemVerilog 成功，确认包含 CUTEV2Top、XiangShanMmuAdapter 和带 16 项 ExtTLB 的 MmuUnit。本次未重跑整核差分。
- 更新前的验证记录中，独立目录 `XsaiVerifyConfig` RTL 生成确认包含 `CUTEV2Top`、`MmuUnit`（原 `XsaiMmuBridge`）与 `XiangShanMmuAdapter`；`XsaiMinimalMatrixConfig` 整核 GEMM 差分通过（`HIT GOOD TRAP at pc = 0x800000cc`，115,119 指令，64,184 周期）。

## 可选翻译异常元数据实验

`XsaiHost.duParams` 统一设置旁路、ExtTLB 项数和异常元数据位宽。香山的分页配置从 `XiangShanFaultMeta` 推导出 129 位，包含 VA、GPA 和 VS 非叶 PTE 标志。BarePA 与 Rocket 默认使用零位。元数据只经过适配器响应、MmuUnit 和 DU 的执行响应，不进入 ExtTLB、提交队列或 CUTE 的追踪接口。

适配器在返回翻译结果时提供元数据。DU 接受故障时同时保存异常类型和元数据，下一拍在 `s_fault` 返回，abort 会抑制响应。成功请求的执行响应中元数据为零。原来的适配器地址旁路已移除，代价是 DU 内增加一组故障寄存器。

### 双宿主验证结果

- 香山 `7eaad7f099` 加本地接入代码，`XsaiVerifyConfig` 生成 SystemVerilog 成功。`DecoupledUnit.sv` 新增 129 位 `faultMetaReg`，适配器的三组旁路寄存器合并为 129 位 `data_faultMeta`。12 项 DU、CSR、MMU 测试和 3 项 CUTE 测试分进程通过。默认和开启 MS 的 GEMM 分别用时 2603、2604 周期。
- Rocket `08a180c61` 的宿主源码保持原样，使用 `make sim-verilog CONFIG=xsai` 分别生成 XSAISubSys `006df14` 和本地原型的 RTL。两组各 717 个 .sv 文件，忽略行尾源码位置注释和断言消息内的 Scala 行号后逐文件相同。该结论限于此次配置与工具链。
- 本地结果位于 `build/xsai-faultmeta/`。对照结果为 `compare.log`，测试日志为 `final-du.log`、`delay.log`、`gemm.log`、`gemm-ms.log`。本实验未做整核差分、逻辑综合或时序分析。

## 实验配置 XsaiMinimalMatrixMsConfig

该配置打开 `XsaiParams.enableMs`，仅支持 StrictRobHead。每个 hart 的 XSAI 插件在 `MatrixContextStatus` 中维护两组 2 位寄存器。模块由 XSCoreImp 的插件钩子实例化，位于香山 CSR 模块外，仍在核心硬件层次内。XSAISubSys 子库接口不变。

- NewCSR 允许单个插件在三个 status CSR 的预留位 [31:25] 中注册不重叠的位域，也允许向 SD 贡献只读置位信号。读数据、CSRRS/CSRRC 所用的 regOut、Trace 和 Difftest 使用同一合并函数。写入复用原生权限检查和 VS 地址映射后的写端口。
- XSAI 使用 [26:25]。mstatus 与 sstatus 共享宿主状态，vsstatus 存放客体状态。复位均为 Off。软件写入跨越 Off 边界时请求刷新流水线，同拍软件写入优先于 DU 更新。Dirty 与原生 SD 按位或。
- 宿主 Off 时矩阵 CSR 访问和普通矩阵指令触发非法指令异常。宿主已开启、V=1 且客体 Off 时触发虚拟指令异常。原生 CSR 异常优先。VS 模式访问矩阵 CSR 还需开启 mstateen0.C 和 hstateen0.C。沿用 AMU 的 minit 特例，允许从 Off 初始化。客体 minit 将客体置 Initial、宿主置 Dirty。该策略允许客体通过 minit 开启矩阵，不能用作虚拟机隔离机制。
- 测试程序可先执行 `.word 0x0000002b`（minit）再访问矩阵 CSR。原常开配置的 NEMU 库不适用于此配置的状态差分。异步命令跨上下文切换的归属及系统软件保存恢复尚未验证。

生成实验 RTL

```bash
export NOOP_HOME="$PWD"
out=build/xsai-fields
mkdir -p "$out"
make verilog CHISEL_VERSION=xiangshan CONFIG=XsaiMinimalMatrixMsConfig BUILD_DIR="$out" JVM_XMX=96G
```

### 原型验证结果

- 已生成 XsaiMinimalMatrixMsConfig 的 XSTop RTL。直接连接生成的 NewCSR 和 MatrixContextStatus，使用 Verilator 检查读改写、异常优先级、Off 切换刷新，以及 mret 进入 VS 后的 sstatus 映射和虚拟指令异常。该测试用激励模拟 DU 的 setMs，结果保存在 `build/xsai-fields/result.log`。
- 真实 DU + CUTE 的 64×128×64 GEMM 在常开和插件 MS 两种配置下均通过全部 8192 个结果校验，分别为 2603 和 2604 周期。后者多执行一次 minit。该测试不包含香山流水线，尚未运行实验配置的整核 GEMM、推理和差分测试。

## 移除 MS 维护后的验证记录

- 3 个套件共 10 项通过。真实 CUTE 的 64×128×64 INT8 GEMM 用时 2603 周期。
- XsaiMinimalMatrixConfig 整核自检无需初始化 MS。msaten 和 mcsr 交叉读写、矩阵配置回读及 16,384 个 INT32 结果全部通过，共 64,184 周期。
- 用户态测试直接链接 Stories15M 非 RVV 构建的 `ggml_ame_gemm_tile_i8_i32_bT`，在裸机 U 模式检查 64×64 个输出，共 12,825 周期。尚未验证完整 Linux 推理。
- 两个整核测试均通过程序自检和 NEMU 差分。原有动态库在矩阵操作时置位 MS 和 SD，导致差分失败。用 NEMU `81708c96` 当前源码和相同配置从干净目录重新编译后通过。此次重编的库和测试日志保存在本机 `build/xsai-no-ms/`。

## 之前含 MS 维护逻辑的版本验证记录

- 参数化前，Mill 运行 3 个套件，11 项全部通过。真实 CUTE 的 64×128×64 INT8 GEMM 用时 2603 周期，结果为 INT32。
- 当时生成了三组 XSTop，其中 XsaiKunminghuConfig 包含 CUTEV2Top，MinimalConfig 未实例化矩阵引擎。旧版 XsaiVerifyConfig 使用的模拟后端现已移除。这里只检查 RTL 生成和模块组成，未进行逻辑综合和时序分析。
- 整核仿真使用 XsaiMinimalMatrixConfig、Verilator 和 CPU MMA 校验进程。请保留 build/emu 旁的 difftest-mma-worker。若生成其他配置覆盖了 build/generated-src，需要按仿真配置重新生成接口，并同时重编模拟器与校验进程。上述 verilog 命令使用独立 BUILD_DIR 隔离生成文件。
- 两项 NEMU 差分分开运行，均命中 HIT GOOD TRAP。自检为 115,112 条指令、108,966 周期，nexus-am ame-gemm 为 329,045 条指令、275,512 周期，且打印 GEMM Test passed!。日志保存在 build/xsai-gemm.log 和 build/ame-gemm.log。
- ame-gemm 出现一次 CROB-STUCK。Rob.scala 在无提交计数达到 14999 时打印诊断，队头 PC 0x8000033a 对应 macquire sync1, a0。该次同步等待最终结束，程序通过结果检查。尚未分析等待时间在计算和访存之间的分布。
- 参数化后，真实 CUTE 的两项测试均通过，覆盖 1 拍默认值、3 拍覆盖值和真实 CUTE GEMM（2603 周期）。使用 Rocket 工程的编译依赖单独编译了修改后的两个子系统文件和原有 CuteMatrixPort，确认调用方使用默认 1 拍。此次未重跑整核差分。
