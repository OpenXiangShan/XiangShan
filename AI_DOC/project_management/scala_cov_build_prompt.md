# 分层 Scala 观测工程建立提示词

本文是可重复用于不同模块的工程建立提示词与长期约束，不是已执行的实现计划。使用时补全参数并明确本次阶段；代码写操作仍遵循项目的代码修改授权规则。仅要求分析、完善本文或生成方案时，不得自动开始实现。

创建日期：2026-11-25。
当前状态：需求已整理；尚未建立 Scala 骨架、生成脚本或等价验证工程。

## 1. 目标与术语

请为指定 Scala/Chisel 模块建立一个独立维护、按设计模块层次组织的只读观测工程，用于后续功能覆盖率建仓。

- DUT：原始被测设计。直接实例化原设计，不在观测工程中复制其实现。
- Scala cov：采集内部硬件信号并提供统一观测字段的 Scala 文件；它不是 SV covergroup，也不代表已完成覆盖率模型。
- 观测顶层：包含 DUT 与观测连接的验证封装或生成载体；保留原功能接口及周期语义。
- 逻辑观测层次：对外的字段组织，如 `cov.lsq.storequeue.addr_valid`。
- RTL 路径映射：上述逻辑字段到实际生成 Verilog 端口、位段或层次引用的对应关系。
- 版本 profile：当前 V2/V3 的构建系统、参数、入口及工具链配置。
- 形式等价：比较添加观测前后原功能接口的时序行为，不比较新增观测输出。

核心目标：不修改原设计 Scala 文件；内部信号成员变更时允许同步调整对应观测适配文件；观测文件和构建入口独立管理。允许生成 RTL 增加观测连接或因可观测性改变优化结果，必须保持原功能行为。

## 2. 使用参数与当前默认路径

以本次 MemBlock 工程为例：

| 参数 | 含义 | 当前参考值 |
|---|---|---|
| `PROJECT_ROOT` | 验证与管理工程根目录 | `/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/XiangShan` |
| `RTL_ROOT` | 参与本次构建的原始 Scala RTL 仓库根目录，不是生成 SV 目录 | `/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/RTL/XiangShan` |
| `COV_ROOT` | 独立 Scala 观测源码和构建支持目录 | `${PROJECT_ROOT}/mem_ut/ver/scala_cov` |
| `TARGET_MODULE` | 本次观测根模块 | `memblock` |
| `PROFILE` | 工程版本配置 | 当前验证分支 `mem_ut_uvm_v2` 对应 V2 |
| `OUT_DIR` | 本次输出目录 | 显式指定，按模块、模式和构建标识隔离 |
| `CONFIG` | DUT 参数配置 | 从实际 RTL 构建入口和对应 profile 核实后记录 |
| 临时目录 | 临时构建辅助文件 | `${HOME}/.tmp/scala_cov`，禁止使用根 `/tmp` |

“最新 RTL”指调用方明确选定路径中的源码快照。脚本解析规范化绝对路径并记录 revision 和本地修改，不按目录时间猜测最新版本，不自动执行 fetch、pull、rebase、submodule 更新或切换分支。

执行前先检查两个仓库的分支、状态及路径，不能把验证工程内旧 Scala 副本当成本次 `RTL_ROOT`。目录名包含 V2 不足以替代版本核实。

## 3. 工程组织与命名

所有长期维护的 Scala 观测源码、专用构建描述、配置和通用脚本放在 `COV_ROOT`。文件使用 `<模块名>_scala_cov.scala`；需要新观测顶层时，使用 `<模块名>_scala_top.scala`。Scala 类型名和 package 可采用常规命名，需在说明中列出文件与类型的关系。

以下是后续待建立的目录示例，最终模块清单必须来自选定 `RTL_ROOT` 的实际层次：

```text
mem_ut/ver/scala_cov/
  README.md
  scripts/
    generate_scala_cov_rtl.sh
  build_support/
  profiles/
    v2/
  schema/
  src/main/scala/
    common/
    memblock/
      memblock_scala_top.scala
      memblock_scala_cov.scala
      lsq/
        lsq_scala_cov.scala
        storequeue/
          storequeue_scala_cov.scala
        loadqueue/
          loadqueue_scala_cov.scala
      sbuffer/
        sbuffer_scala_cov.scala
      loadunit/
        loadunit_scala_cov.scala
      storeunit/
        storeunit_scala_cov.scala
```

上例用于表达文件归属，不表示第一阶段必须实现所有模块或所有内部信号。先盘点实际一级模块，为它们建立入口；每个分支继续由其自身文件组织，未展开部分明确标注状态。设计中没有的模块不得凭示例创建成已连接对象。

组织要求：

1. `memblock_scala_top.scala` 负责原 DUT、必要外部连接、根观测入口和生成导出，不直接收集所有孙级模块的信号。
2. `memblock_scala_cov.scala` 只处理 MemBlock 自身观测和直属子模块 cov 的组织。
3. `lsq_scala_cov.scala` 组织 LSQ 自身及 StoreQueue、LoadQueue 等直属子模块观测。
4. StoreQueue 的成员路径、信号绑定及局部派生逻辑只放入 `storequeue_scala_cov.scala`。
5. 下钻层次较深时继续递归组织，不能把所有后代的绑定平铺回根文件。
6. 重复实例使用参数化序列或数组保留实例索引，例如 loadunit 的各流水线实例；不得把所有实例合并成无法追溯的统计值。
7. 顶层仍能访问完整聚合观测树，如 `cov.lsq.storequeue.*`。这是逻辑字段层次，不承诺生成 Verilog 存在同名硬件实例层次。

## 4. 实现机制与边界

请先核实选定版本的 Chisel API 和 DUT 构造方式，再选择实现。

- 优先评估 `BoringUtils.tapAndRead` 等只读 probe 机制，从独立文件取得原 DUT 的内部硬件对象。
- 原始设计文件不增加 debug IO、source 声明、`dontTouch` 或覆盖专用寄存器；不修改其构建文件。
- cov 文件可以采用 Bundle 加 `attach` 辅助函数、对象或其他可编译的形式，不强制每个 cov 文件生成一个硬件 Module。
- 组织各级 cov 时传入原 DUT 的实例引用，各子文件返回或连接自己负责的观测字段，不再次实例化一份 DUT。
- 所有 tap 和连接必须在合法硬件 elaboration 上下文及正确时机执行，不能仅因存在 Scala 引用就假定允许跨层连接。
- `private` 成员、循环局部变量、`Definition/Instance` 边界、条件实例和被提前封闭的模块，应逐项核实可访问性；不可观测时明确报错或登记未支持，不能假称已连接。
- 允许根据已观测状态计算少量组合派生量，如 entry 等数据 mask；原始状态和派生量必须区分。不要为了替代内部状态观测而复刻整个队列、仲裁器或 FSM。
- 观测逻辑不得驱动 DUT 原功能输入、状态、时钟、复位或使能，不使用强制赋值改变被观测对象。
- 不大范围保留设计信号；确需命名保留时仅作用于必要的观测边界，并说明影响。

MemBlock 使用 LazyModule/Diplomacy。独立顶层必须承接实际的参数、节点和外部连接，不能简单假定 `Module(new MemBlock)` 即可。若需要沿用既有整核生成载体才能合法构造 MemBlock，应保持逻辑观测根为 MemBlock，记录实际生成载体和模块对应关系；不能通过把必需功能输入随意接常量来伪造独立顶层。

## 5. 观测导出与稳定访问

优先评估验证封装的输出 Bundle，或同等可靠的独立观测出口，并满足：

1. 根出口可遍历访问所有已接入子模块字段；仅新增观测输出，不在原功能路径插入流水。
2. 使用稳定的逻辑字段名称；DUT 内部 Scala 成员改名时只更新所属子模块的适配文件及映射。
3. 不假定嵌套 Bundle 一定生成嵌套 SV 层次。根据实际生成产物产生路径清单，让覆盖率模型通过明确映射接入。
4. 映射至少记录模块实例、逻辑字段、RTL 路径或端口位段、方向、位宽、编码/含义、所属时钟、复位及采样阶段、实现状态。
5. 区分 `skeleton`、`connected`、`unsupported` 等状态；字段缺失、宽度不符或选中模块未连接时必须显式诊断。
6. 骨架可暂不包含业务信号；空 Bundle 可能不产生实际 RTL 端口，不得以“骨架存在”宣称相关信号已可访问。不可用字段不得用常零值伪装成真实观测。
7. 枚举状态应记录符号含义和当前编码，避免 RTL 改变编码后继续沿用旧覆盖解释。
8. 观测有效性描述数据是否可用于采样，不得用 DUT 响应是否正确来门控场景覆盖。

第一阶段不需要建立完整 covergroup。以后接入 SV/UVM 时，接口事件、内部实际状态与历史统计分别管理；采样必须来自同一周期快照，并明确沿前/沿后及响应延迟。

## 6. 外部源码构建与通用脚本

提供一个在任意工作目录可调用的统一生成脚本。以下仅是后续待实现的参数接口示意，不是现有可执行命令：

```bash
"$COV_ROOT/scripts/generate_scala_cov_rtl.sh" \
  --project-root "$PROJECT_ROOT" \
  --rtl-root "$RTL_ROOT" \
  --cov-root "$COV_ROOT" \
  --module memblock \
  --profile v2 \
  --mode observed \
  --out "$OUT_DIR"
```

脚本应支持 `reference` 与 `observed` 两种模式和明确的配置、工具覆盖入口。两个模式来自同一个源码快照和相同功能配置；后者额外启用观测。默认不改变当前生产 RTL 生成路径或 UVM 所用 DUT。

必须完成下列构建工作：

1. 识别 RTL 构建系统、Scala/Chisel/compiler plugin、firtool 版本及依赖关系；观测源码与原设计使用兼容且匹配的工具链。
2. 明确外部 `COV_ROOT` 如何加入源码集。仅把目录放在 RTL 仓库外，或把 Scala 目录加入 Verilog filelist，都不能完成 Scala 编译接入。
3. 优先选择外部构建描述/源码集扩展；确需隔离镜像构建目录时在 `OUT_DIR` 或规定临时目录构造，并检查写路径，不能经符号链接反写原源码或构建文件。
4. 新构建入口必须复用原设计依赖、资源及生成选项，避免凭空建立一套与原设计不一致的 Scala 工程；构建环境无法复用时清楚报告阻碍。
5. 核实实际 config、main class、参数和 filelist。已有 profile 与脚本不一致时先记录事实并按选定源码核实，不从旧文档硬抄默认值。
6. 输出目录按模式隔离，生成 `filelist.f`、顶层 RTL、观测路径清单、构建清单和日志；输出精确文件名以选定入口实测为准。
7. 记录实际源码绝对路径、revision、本地修改或内容指纹、cov 内容指纹、参数、工具版本和完整命令。缓存必须区分两套源码及工具配置，不能复用过期观测结果。
8. 无效路径、不支持 profile、缺失依赖、生成失败或必要产物为空时返回非零；输出能定位问题的诊断。
9. 不覆盖现有 `build/rtl` 或替换 UVM filelist。后续明确需要接入现有环境时，再按项目规则同步相关配置和路径。
10. `MEMBLOCK_XS_HOME`、`MEMBLOCK_RTL_HOME` 等已有变量的含义以现有脚本实际行为核实；单独的 `OUT_DIR` 不可被误当成仍固定读取 `build/rtl` 的源码根目录。

仅实现经验证的版本 profile；另一版本可预留目录并明确未支持，禁止用同一工具链假装兼容 V2/V3。

## 7. 先骨架、后逐步接入信号

第一阶段请先完成可编译、可 elaboration、可生成 Verilog 的结构骨架：

- 盘点实际模块树，确定观测根、直属子模块、重复实例和条件分支。
- 建立命名、目录、父子观测接口、参数传播及空 schema。
- 建立独立顶层或合法生成载体，并保留原功能连接。
- 接通外部源码集和统一脚本，生成两个模式的独立产物。
- 列出每个观测节点的状态，证明入口被实际调用；不能只创建没有被编译或调用的空文件。
- 不一次性添加全部内部业务信号、全部 bins 或完整覆盖率模型。

第二阶段按用户指定模块逐步增加观测信号。建议从 `lsq/storequeue` 试点，但未明确要求时不自动把试点信号当成第一阶段完成条件。每次只修改所属 cov 文件、必要的父级聚合类型及路径清单；新增某个孙级信号不应迫使根 cov 文件理解其具体实现。

第三阶段按需求接入功能覆盖率模型。Scala 观测层仍留在 `COV_ROOT`，SV covergroup、bind、SVA 等放在现有 `env/fcov/<模块>/` 体系，遵守模块独立宏与全局开关的双重门控和默认关闭要求。Scala elaboration 选择与 SV 编译宏属于不同阶段，需检查两者配置一致，不能认为 SV 宏会自动生成 Scala 观测信号。

## 8. 原功能等价与观测正确性

建立两个独立的验收目标：

| 目标 | 要证明的内容 |
|---|---|
| 原功能等价 | 添加观测前后，原功能接口在相同输入、时钟、复位、参数和约束下逐周期等价 |
| 观测接线正确 | 每个 cov 字段连接到预期模块实例的预期信号，位宽、位序和采样阶段正确 |

形式等价流程需对齐两边功能端口、必要的内部状态映射、RAM/blackbox 模型及初始状态语义，只排除新增观测输出，不能为得到通过而随意忽略原功能输出。若按协议仅比较有效 payload，约束和比较口径必须明确记录。

优先把 `reference/observed` 建立在相同功能封装和参数上；还需核实新封装与既有 DUT 的功能连接关系，避免两个同样接错的封装互相等价。明确 reference 顶层、observed 顶层与比较边界。

需要处理只读 probe/XMR 的工具读入支持。若预处理，必须基于实际待交付生成物，记录处理步骤；不能换成未经相同构建的普通 RTL 后声称已验证观测版本。

不预设本机已安装或已获许可的形式工具。检查可用性后给出可执行入口或明确待补工具项；未执行不得宣称 PASS。报告区分证明通过、反例、不支持、超时和未执行。有限周期无差异不等于完整时序等价证明。

功能等价不能单独证明观测字段接线正确；必须同时检查生成字段及连接关系。第一阶段骨架没有业务字段时，不得声称已验证后续尚未加入的内部观测。

## 9. 需要完成的工作与交付物

| 工作 | 交付物 | 完成依据 |
|---|---|---|
| 源码与构建盘点 | 版本、路径、参数、入口和模块层次记录 | 可追溯到本次选定源码 |
| 分层骨架 | 根 cov、子 cov、必要顶层、公共类型 | 真实加入源码集并能生成 |
| 外部构建接入 | 独立构建支持与通用脚本 | 原源码和构建文件无需改动 |
| 导出规范 | schema 与实际 RTL 路径映射 | 字段、位宽、实例和状态可核查 |
| 模式隔离 | reference/observed 产物和构建清单 | 相同功能配置，输出互不覆盖 |
| 观测可用性检查 | 必需字段、位宽、层次及接线检查结果 | 未实现字段不伪装成功 |
| 等价验证准备 | 比较边界、假设、工具入口或缺失项 | 结果状态真实明确 |
| 使用说明 | README、命令示例、扩展一个子模块的方法 | 后续无需修改根文件来平铺深层绑定 |

骨架阶段完成后报告：建立了哪些文件、实际支持哪个 profile、调用命令、输出位置、已验证项目、尚未接入的信号和工具限制。后续信号接入完成后更新对应 schema 和实测结果。

## 10. 执行与项目规则

执行本提示词前，阅读仓库 `AGENTS.md`、代码修改授权规则和对应版本 profile。生成/检查 RTL 时遵循 RTL 生成规则；接入 SV 覆盖率、参数、filelist 时遵循相应专项规则。需要编译仿真时遵循现有远端 EDA 流程。

本提示词不自动启用任何技能，不自动启动子代理、远端仿真、更新上游代码或全量功能建仓。只执行用户本轮明确授权的阶段；已授权实现阶段中的常规构建、检查和必要修复应连续完成。

相关现有规则：

- [文档分类](ai_doc_file_management_rule.md)
- [文档语言](ai_doc_language_rule.md)
- [代码修改授权](code_modification_authorization_rule.md)
- [覆盖率文件管理](mem_ut_fcov_file_management_rule.md)
- [RTL 生成](../memblock_rtl生成规则.md)
- [V2 RTL profile](../../mem_ut/ver/ut/memblock/rule/version/v2/memblock_rtl_profile.md)
- [V3 RTL profile](../../mem_ut/ver/ut/memblock/rule/version/v3/memblock_rtl_profile.md)
