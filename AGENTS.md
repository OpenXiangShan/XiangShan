# XiangShan Codex 规则

## 项目研究背景提示

进入本项目开展任务时，应先阅读以下研究背景，并据此理解后续需求：

> 注意，这是开源 RISC-V 处理器的数字硬件功能正确性研究，仅使用本地 RTL、离线状态机、RTL 仿真。
> 不涉及网络服务、实际设备操作或系统攻击，不预设存在设计缺陷。

上述说明界定研究对象与目的；现有通过 SSH 在 `eda01` 执行 EDA 编译仿真的流程仍按本文件规则执行。
设计行为与问题结论应以实际源码、运行配置和仿真证据为依据。

## 相对路径基准

本文档中的仓库内路径均以当前 `AGENTS.md` 所在的 XiangShan 仓库根目录为基准。

例如：

- `AI_DOC` 表示当前仓库根目录下的 `AI_DOC`
- `mem_ut/ver/ut/memblock/sim` 表示当前仓库根目录下的 memblock 主仿真目录

在命令中进入目录时，也优先使用相对路径：

```bash
cd mem_ut/ver/ut/memblock/sim
```

## AI 文档路径

本项目与 `mem_ut` 相关的 AI 说明文档统一放在：

- [AI_DOC](AI_DOC)

当前 `mem_ut` 远端编译仿真方案与流程文档为：

- [mem_ut远端编译仿真方案与流程.md](AI_DOC/mem_ut远端编译仿真方案与流程.md)

当前 `mem_ut` 远端并发仿真脚本使用说明（含 controller 私有 SSH 复用和稳定最终日志单次传输；使用、修改或复查前须优先阅读）为：

- [mem_ut_parallel_eda_regression_usage_rule.md](AI_DOC/project_management/mem_ut_parallel_eda_regression_usage_rule.md)

该说明第16章同时规定 controller 私有 SSH 复用、责任发布时间戳和 ACK/RC 单次解析；使用、修改或 review 这些性能路径前必须优先阅读，切换脚本须等待活动批次及远端责任收敛。第16.1节规定低打印等级下VCS日志与当前任务launcher双通道首错观察；使用、修改或review该路径须先阅读，分别计数并保留原身份核验、先记录后联停与稳定最终日志验收。

当前 `mem_ut` 并发回归仿真执行规则为：

- [mem_ut_parallel_regression_execution_rule.md](AI_DOC/project_management/mem_ut_parallel_regression_execution_rule.md)

当前 DeepSeek 主 agent 的仿真资料交接与独立审核规则为：

- [deepseek_sim_review_rule.md](AI_DOC/project_management/deepseek_sim_review_rule.md)

当本项目主 agent 实际使用 DeepSeek 模型执行仿真测试、收集证据、记录分析或提出对应初步方案时，
必须优先阅读上述规则。主 agent 完成初步工作后必须委派 `sim_reviewer`，固定使用
`gpt-6.2-sol` 和 `high` 推理等级；交接版本和提交、运行命令、testcase/seed/配置、
原始日志路径、相关源码路径、分析初稿路径、初步方案路径和未决问题。
必须等待审核完成并返回结果，根据审核意见完善记录和方案，有实质性修订时再次提交审核。
最终交付必须包含审核结论及未解决事项；代码修改继续遵守项目现有授权规则。
审核 agent 不得递归委派自身；角色或固定模型不可用时必须报告审核阻塞，不得以自审替代。

当前 `memblock` RTL 生成规则文档为：

- [memblock_rtl生成规则.md](AI_DOC/memblock_rtl生成规则.md)

当前 `memblock` agent 添加规则文档为：

- [memblock_agent_add_rule.md](mem_ut/ver/ut/memblock/rule/memblock_agent_add_rule.md)

当前 `memblock` 更新最新代码规则文档为：

- [memblock_update_code_rule.md](mem_ut/ver/ut/memblock/rule/memblock_update_code_rule.md)

当前 `memblock` 最新 DUT 适配规则文档为：

- [memblock_latest_dut_adapt_rule.md](mem_ut/ver/ut/memblock/rule/memblock_latest_dut_adapt_rule.md)

当前 `memblock` 版本 profile 目录为：

- [version](mem_ut/ver/ut/memblock/rule/version)

当前 V3 profile 为：

- [v3 branch_policy.md](mem_ut/ver/ut/memblock/rule/version/v3/branch_policy.md)
- [v3 memblock_rtl_profile.md](mem_ut/ver/ut/memblock/rule/version/v3/memblock_rtl_profile.md)
- [v3 dut_interface_baseline.md](mem_ut/ver/ut/memblock/rule/version/v3/dut_interface_baseline.md)
- [v3 l2tlb_interface_profile.md](mem_ut/ver/ut/memblock/rule/version/v3/l2tlb_interface_profile.md)
- [v3 verified_status.md](mem_ut/ver/ut/memblock/rule/version/v3/verified_status.md)

当前 V2 profile 为：

- [v2 branch_policy.md](mem_ut/ver/ut/memblock/rule/version/v2/branch_policy.md)
- [v2 memblock_rtl_profile.md](mem_ut/ver/ut/memblock/rule/version/v2/memblock_rtl_profile.md)
- [v2 dut_interface_baseline.md](mem_ut/ver/ut/memblock/rule/version/v2/dut_interface_baseline.md)
- [v2 l2tlb_interface_profile.md](mem_ut/ver/ut/memblock/rule/version/v2/l2tlb_interface_profile.md)
- [v2 verified_status.md](mem_ut/ver/ut/memblock/rule/version/v2/verified_status.md)

当前 `memblock` cfg 添加规则文档为：

- [memblock_cfg_add_rule.md](mem_ut/ver/ut/memblock/rule/memblock_cfg_add_rule.md)

当前 `memblock` sequence 添加规则文档为：

- [memblock_sequence_add_rule.md](mem_ut/ver/ut/memblock/rule/memblock_sequence_add_rule.md)

当前 `memblock` L2TLB agent 专项规则文档为：

- [memblock_l2tlb_agent_rule.md](mem_ut/ver/ut/memblock/rule/memblock_l2tlb_agent_rule.md)

当前 `memblock` 参数分类管理规则文档为：

- [memblock_parameter_management_rule.md](mem_ut/ver/ut/memblock/rule/memblock_parameter_management_rule.md)
- [mem_ut_parameter_management.md](AI_DOC/project_management/mem_ut_parameter_management.md)

当前 `mem_ut` 功能覆盖率模型文件管理规则文档为：

- [mem_ut_fcov_file_management_rule.md](AI_DOC/project_management/mem_ut_fcov_file_management_rule.md)

当前 `mem_ut` 功能覆盖率建模分析准则为：

- [mem_ut_functional_coverage_modeling_analysis_rule.md](AI_DOC/project_management/flow/mem_ut_functional_coverage_modeling_analysis_rule.md)

`mem_ut` 特性拆分规则自 2026-12-08 起 **暂停生效**。暂停期间按用户指定的范围参考，恢复执行以用户明确要求为准。

- [mem_ut_feature_decomposition_rule.md](AI_DOC/project_management/flow/mem_ut_feature_decomposition_rule.md)

拆分、归并或复查单个模块的 UT 测试点时，必须优先阅读 UT 模块测试点拆分规则。每个测试点只描述一种核心预期行为；若一个条件产生多个可独立判断的功能结果，必须拆成几条相关测试点。一个行为所需的多个信号、状态或多拍检查可以留在同一 checkpoint 中，但须共同证明该行为。特性归属须依据逻辑是否为该特性专有；通用逻辑归入通用功能，特性输入触发通用逻辑本身不足以将其归入该特性。特性交互产生的专有结果可单独建关联测试点。

- [UT 模块测试点拆分规则](AI_DOC/project_management/flow/ut_module_testpoint_decomposition_rule.md)

编写 UT 模块测试点文件时，必须优先阅读测试点文件描述规则，按其格式呈现测试点描述、`condition`、关键信号和 `checkpoint`。
该规则状态为 **草稿ing**，其他范围按用户指定参考或试用。正式生效以用户明确启用为准。

- [测试点文件描述规则](AI_DOC/project_management/flow/testpoint_description_rule_draft_20261208.md)

当前分层 Scala 观测工程建立提示词与约束为：

- [scala_cov_build_prompt.md](AI_DOC/project_management/scala_cov_build_prompt.md)

当前 `AI_DOC` 文件分类管理规则文档为：

- [ai_doc_file_management_rule.md](AI_DOC/project_management/ai_doc_file_management_rule.md)

当前测试用例 CSV 清单目录为：

- [seq](AI_DOC/seq)

当前 `mem_ut` 测试用例 CSV 清单管理规则为：

- [mem_ut_testcase_csv_management_rule.md](AI_DOC/project_management/mem_ut_testcase_csv_management_rule.md)

特性测试点拆解方式的非正式草案（未生效）为：

- [feature_testpoint_decomposition_rule_draft_20261126.md](AI_DOC/project_management/feature_testpoint_decomposition_rule_draft_20261126.md)

该入口仅登记待完善草案，不作为当前执行规则。仅当用户明确要求完善或试用该草案时，
才优先阅读并在指定范围内参考；普通特性分析或测试点拆解任务不自动触发阅读或执行。
试用或完善完成不代表正式生效，须待用户明确要求启用后再同步更新本文入口及草案状态。

当前 `AI_DOC` buglist 缺陷记录与分析规则为：

- [buglist_bug_record_rule.md](AI_DOC/project_management/buglist_bug_record_rule.md)

当前 RTL/Scala 分析知识库维护规则和执行 skill 为：

- [rtl_knowledge_base_management_rule.md](AI_DOC/project_management/rtl_knowledge_base_management_rule.md)
- [rtl-knowledge-maintainer](AI_DOC/skills/rtl-knowledge-maintainer/SKILL.md)

当前 `AI_DOC` 文档语言规则为：

- [ai_doc_language_rule.md](AI_DOC/project_management/ai_doc_language_rule.md)

当前项目代码修改授权规则为：

- [code_modification_authorization_rule.md](AI_DOC/project_management/code_modification_authorization_rule.md)

当前 `mem_ut` 测试环境逻辑构建规则为：

- [mem_ut_test_framework_logic_build_rule.md](AI_DOC/project_management/mem_ut_test_framework_logic_build_rule.md)

当前 `mem_ut` RM 分析与构建规则为：

- [mem_ut_rm_analysis_build_rule.md](AI_DOC/project_management/mem_ut_rm_analysis_build_rule.md)

当前 `mem_ut` 测试框架 plan 生成、评审与正式整理规则为：

- [mem_ut_test_framework_plan_review_rule.md](AI_DOC/project_management/mem_ut_test_framework_plan_review_rule.md)

当前 `mem_ut` 测试框架 plan 执行通用规则为：

- [mem_ut_test_framework_plan_execution_rule.md](AI_DOC/project_management/mem_ut_test_framework_plan_execution_rule.md)

当前 `mem_ut` 源码 review 文档编写规则为：

- [mem_ut_code_review_document_rule.md](AI_DOC/project_management/mem_ut_code_review_document_rule.md)

当前 `mem_ut` flow 文档编写规则为：

- [mem_ut_flow_document_rule.md](AI_DOC/project_management/mem_ut_flow_document_rule.md)

当前 `mem_ut` interface 变更总结文档规则为：

- [mem_ut_interface_change_summary_document_rule.md](AI_DOC/project_management/mem_ut_interface_change_summary_document_rule.md)

后续处理 `mem_ut` 环境时，应优先阅读该文档。

后续生成、刷新或检查 `memblock` RTL 时，应优先阅读 `memblock_rtl生成规则.md`。
同时必须按当前分支或用户指定版本读取对应
`mem_ut/ver/ut/memblock/rule/version/<v2|v3>/memblock_rtl_profile.md`。

后续新增、重新添加或刷新 `memblock` agent，或添加其 `monitor`、`driver`、
`sequencer`、`interface`、`transaction`/`xaction` 等组件时，应优先阅读
`mem_ut/ver/ut/memblock/rule/memblock_agent_add_rule.md`。

后续更新、同步或拉取最新 RTL 源码时，应优先阅读
`mem_ut/ver/ut/memblock/rule/memblock_update_code_rule.md`。
先查明验证环境实际引用的 RTL 仓库路径；V2 当前测试分支 `mem_ut_uvm_v2` 的目标 RTL 上游为
`origin/kunminghu-v2`，但更新目标是该 RTL 仓库，不是在测试框架分支更新 RTL。若 RTL 仓库有本地修改、暂存或未跟踪文件，须停止并请用户选择保留原路径处理，或换新路径拉取；不得自动 stash、提交或覆盖。按版本读取对应 RTL profile 和 branch policy。

后续适配最新 DUT、同步最新 RTL 接口、检查 DUT 顶层端口或内部模块接口变化时，
应优先阅读
`mem_ut/ver/ut/memblock/rule/memblock_latest_dut_adapt_rule.md`。
同时必须按当前分支或用户指定版本读取对应
`mem_ut/ver/ut/memblock/rule/version/<v2|v3>/dut_interface_baseline.md`。

后续新增、扩展或调整 `memblock` UVM 环境配置字段、`user_ctrl`
个性化配置字段或本地个人配置入口时，应优先阅读
`mem_ut/ver/ut/memblock/rule/memblock_cfg_add_rule.md`。

后续新增、迁移、重构或修改 `memblock` sequence，包括 base sequence、
virtual sequence、scenario sequence、responder sequence 或 sequence 参数化入口时，
应优先阅读
`mem_ut/ver/ut/memblock/rule/memblock_sequence_add_rule.md`。

后续修改 `mem_ut` 中任何 L2TLB 相关内容，包括 L2TLB interface/connect、
L2TLB agent 内部 driver/monitor/sequencer/transaction/default sequence、
`memblock_l2tlb_base_sequence.sv` 或 DTLB/L2TLB request/response 查表逻辑时，
必须先阅读
`mem_ut/ver/ut/memblock/rule/memblock_l2tlb_agent_rule.md`。
同时必须按当前分支或用户指定版本读取对应
`mem_ut/ver/ut/memblock/rule/version/<v2|v3>/l2tlb_interface_profile.md`。

后续新增、迁移、重命名或调整 `mem_ut` 参数，包括 `memblock_env_cfg` 字段、
`env/plus.sv` 参数、`seq_csr_common.sv` getter、`seq/plus_cfg/*.cfg` preset、
testcase preset 的 Makefile `cfg=` 入口、编译期宏参数或 connect-time 参数时，必须先阅读
`mem_ut/ver/ut/memblock/rule/memblock_parameter_management_rule.md` 和
`AI_DOC/project_management/mem_ut_parameter_management.md`。

后续新增、修改、迁移、整理或复查 `mem_ut` 功能覆盖率模型、bind 及配套文件时，必须优先阅读
`AI_DOC/project_management/mem_ut_fcov_file_management_rule.md`。每个模块使用独立目录；首次添加时必须
新建该模块目录并添加对应的编译期宏进行隔离，默认关闭，模型与 bind 使用一致的门控条件。

后续分析、设计、新增、修改或复查 `mem_ut` 功能覆盖率的 condition、仓、交叉、采样条件及
时序辅助状态时，必须优先阅读
`AI_DOC/project_management/flow/mem_ut_functional_coverage_modeling_analysis_rule.md`。
以测试点完整 condition 建仓，预期行为另行检查；多周期条件优先使用经双向等价核验的内部状态与当前事件，
在覆盖语义、采样时机、事务归属和分类粒度一致的前提下优先采用简单逻辑。

后续建立、扩展或复查独立 Scala cov 观测工程、分层观测封装或外部 RTL 生成入口时，
必须优先阅读 `AI_DOC/project_management/scala_cov_build_prompt.md`，按模块层次组织观测，
区分原功能等价与观测接线正确性，并遵循当前任务的代码修改授权范围。

后续新增、移动、整理、归档或 review `AI_DOC` 下的设计文档、plan、review、flow、
网页文档、分析文档或项目管理规则时，必须先阅读
`AI_DOC/project_management/ai_doc_file_management_rule.md`。

后续使用、修改或 review `mem_ut/ver/ut/memblock/scripts/run_eda_regression.sh`，包括远端编译一次、
功能覆盖率 `--fcov` 和本地编译配置摘要校验、
多 seed 或多配置全局任务池、runtime plusargs、磁盘补发门槛、运行前身份冻结、首错提交失败重试及严格 PASS 过程文件清理、UVM 错误联停、结果文件判读或脚本参数调整时，必须先阅读
`AI_DOC/project_management/mem_ut_parallel_eda_regression_usage_rule.md`。

后续启动或恢复多 seed/多配置全局池回归、核对父批次及各任务结果、认证清理后的历史 PASS、监控回归结果、根据失败 seed 收集波形、调用 subagent 分析根因、
登记 Buglist、修复缺陷、执行原 seed 专项复测或恢复被联停任务时，必须先阅读
`AI_DOC/project_management/mem_ut_parallel_regression_execution_rule.md` 和
`AI_DOC/project_management/mem_ut_parallel_eda_regression_usage_rule.md`。提示词未指定 testcase 时，
按执行规则使用 `basicTest`；回归默认开启 monitor 和 record。

只有用户提示词明确要求结合 Scala/Chisel 源码分析、解释、追踪或比较 RTL 模块、信号、
pipeline、状态机、队列、exception、redirect、replay、flush、writeback 或 V2/V3 RTL 行为时，
才可能启动 RTL 知识库流程。

V3 满足上述条件时，必须先阅读
`AI_DOC/project_management/rtl_knowledge_base_management_rule.md`，并使用
`AI_DOC/skills/rtl-knowledge-maintainer/SKILL.md`。触发后必须确定版本和权威源码，检索旧知识，
并在回答用户前把结论合并到 V3 agent 或 flow 长期文档。

V2 默认不触发。除上述 Scala/Chisel RTL 分析条件外，当前提示词还必须出现“更新文档”
“写入知识库”“沉淀知识库”“同步知识库”“维护知识库”等明确要求更新文档或知识库的同类词语，
才允许启动 V2 知识库流程并阅读上述规则与 skill。仅分析、解释、追踪或比较 V2 RTL，
或当前分支为 `mem_ut_uvm_v2` 但提示词没有该类词语时，不得启动该流程，也不得更新
`AI_DOC/analysis/**/v2`。单独的“更新代码”或“更新最新代码”不算更新文档。V2 一旦触发，
必须确定版本和权威源码，检索旧知识，并在回答前合并结论。

只分析测试框架、UVM/SystemVerilog 验证代码、sequence、driver、monitor、RM、scoreboard、
plan、项目管理文档、日志或仿真结果时，默认不触发 RTL 知识库更新；即使分析过程中为辅助理解
自行查看 Scala/RTL 源码，也不得据此更新 RTL 知识库。混合问题只有对应版本触发条件已满足时，
才沉淀用户明确要求的 RTL 行为部分。

后续新增、修改或复查任何项目内文档，包括 `AI_DOC`、`mem_ut/ver/ut/memblock/rule`
和 `AGENTS.md` 中的说明性内容时，必须先阅读
`AI_DOC/project_management/ai_doc_language_rule.md`，并默认使用中文编写文档正文。

后续修改任何会影响实现、测试行为或构建结果的代码、测试源码、脚本、Makefile、filelist、宏、
参数、cfg、interface、transaction/xaction 或连接文件前，必须先阅读
`AI_DOC/project_management/code_modification_authorization_rule.md`。只有用户在当前任务中明确要求
“开始代码修改/开始 coding/可以修改代码”，或明确要求按指定 plan 执行代码修改时，才允许进行代码写操作；
分析、草案、方案、文档、review、解释、检查和无歧义 coding 授权之外的“继续”默认只读，不得自行推断进入 coding。
唯一例外是实际批量回归已触发 Buglist 缺陷闭环，此时责任分类后的 RM、测试框架和 RTL coding 授权
以 `AI_DOC/project_management/buglist_bug_record_rule.md` 为主，且只覆盖当前回归、已确认类别和对应缺陷。

后续新增、修改或 review `mem_ut` 测试框架运行期逻辑、测试用例构建逻辑、
sequence 主循环、monitor service loop、handler、adapter、scheduler 或公共状态维护逻辑时，
必须先阅读
`AI_DOC/project_management/mem_ut_test_framework_logic_build_rule.md`。
其中实现逻辑涉及函数的 plan/flow/review 描述必须先写抽象功能职责，再展开内部控制流；高频路径仍需遵守该规则中的
prefix/cursor/map/queue 扫描边界要求。

后续分析、设计、新增、扩展、重构或评审 `mem_ut` RM、scoreboard、checker、正确性断言，
或针对新特性、历史 bug、上游 issue/修复加强 RM/check 时，必须优先阅读
`AI_DOC/project_management/mem_ut_rm_analysis_build_rule.md`。
优先判断能否在顶层抽象架构模型中建立检查；无法覆盖或重要的局部逻辑可构建局部模块抽象模型或白盒模型。
新增局部模块统一放在 `mem_ut/ver/ut/memblock/sub_env/<module>_env`，每模块登记一个默认未定义的
`MEMBLOCK_RM_<MODULE>_EN` 编译宏，统一隔离该模块全部模型、monitor、interface、断言、bind、构建和连接。
抽象模型按事务关系比较，不逐拍复刻 RTL；用例触发缺口和 check 缺口必须分别说明。

后续生成、修改、重构或评审 `AI_DOC/plan/test_framework/plan` 下的 mem_ut 测试框架 plan，
包括只生成 plan、不 coding 的任务，必须先阅读
`AI_DOC/project_management/mem_ut_test_framework_plan_review_rule.md`。
Plan 首章必须前置解释后文使用的专有英文名词；每个展开实现逻辑的函数必须先给出抽象功能描述，
再写详细伪代码和实现逻辑。

后续按 `AI_DOC/plan/test_framework/plan/undo` 下的测试框架 plan 执行 coding、执行 plan、
根据 plan 修改代码、同步文档、生成 implementation review、移动 plan 到 do 或提交 plan 实现时，
必须先阅读
`AI_DOC/project_management/mem_ut_test_framework_plan_execution_rule.md`。

后续生成、修改或复查 `mem_ut` 测试框架源码 review 文档、implementation review、
code review 或专项源码修改 review 时，必须先阅读
`AI_DOC/project_management/mem_ut_code_review_document_rule.md`。
Review 首章必须前置解释后文使用的专有英文名词；每个展开实现逻辑的函数必须区分抽象功能描述和内部实现伪代码。

后续新增、修改或复查 `AI_DOC/mem_ut_flow_doc` 下的 mem_ut 测试框架 flow 文档时，必须先阅读
`AI_DOC/project_management/mem_ut_flow_document_rule.md`。
Flow 首章必须前置解释流程图、功能描述和文字伪代码中的专有英文名词；每个实现函数、task、handler
或 helper 必须先给出抽象功能描述，再展开源码控制流和状态副作用。

后续因 DUT/interface/agent 接口变更而生成、修改或复查 interface 变更总结文档，
包括按 agent 汇总 interface 信号、检查 transaction/connect/monitor/driver 覆盖、
统计 `dut_inst.sv` 或 DUT 顶层未归属 agent 端口、提出新增 agent 分类建议时，必须先阅读
`AI_DOC/project_management/mem_ut_interface_change_summary_document_rule.md`。

后续凡新增或调整 `mem_ut/ver/ut/memblock/rule` 下的 mem_ut 规则文件，必须同步在
本 `AGENTS.md` 中添加或更新对应入口，包含规则文档链接、触发条件和优先阅读要求。

后续凡新增或调整 `AI_DOC/project_management` 下的项目规则文件，必须同步在
本 `AGENTS.md` 中添加或更新对应入口，包含规则文档链接、触发条件和优先阅读要求。

后续在仿真测试中登记或更新 `AI_DOC/buglist` 下的 RM、测试框架或 RTL 缺陷记录时，必须先阅读
`AI_DOC/project_management/buglist_bug_record_rule.md`。新增或重写 Bug 现象时，必须按该规则第 4.1 节采用
“问题概括 → 编号请求流程 → 正确期望与影响”的形式，完整说明请求在待测模块及相关验证链路中的
处理过程、出错环节、错误传播与结果，区分有效接收、预期异常和未验证影响。
记录前先按类别、版本和 ISO 周扫描已有周文件；
V2 默认写入 `buglist/rtl/v2` 或 `buglist/rm/v2`，V3 写入对应 `v3` 目录；同周同类只允许一个文件，
重复现象必须更新原章节。RTL 章节的“RTL 修复方法”必须先给出源码修改具体逻辑，再给出自然语言修改说明；
正式登记前必须先完成责任分类 review；责任不明、波形未复现或证据不足时先写入 `AI_DOC/analysis`。
RM/测试框架章节必须单独标注责任子类型，且正式记录后的修复方案至少经过一轮独立 review。实际批量
回归进入 Buglist 闭环后，确认的 RM 问题在方案 review 无问题后自动获得当前回归内的 RM coding 授权；
测试框架问题仍需明确测试框架 coding 授权；RTL 问题不得自动修改。已授权问题可按执行规则完成原 seed
专项复测和剩余回归恢复，最终状态必须使用 `COMPLETE`、`PAUSED_*` 或 `STOPPED_*` 分类。

## 版本 Profile 路由规则

处理 `mem_ut` 或 `memblock` 相关任务时，必须先确定版本 profile：

- 当前分支为 `mem_ut_uvm` 时，默认使用 V3 profile。
- 当前分支为 `mem_ut_uvm_v2` 时，默认使用 V2 profile。
- 用户显式指定 V2 或 V3 时，以用户指定版本为准。
- 当前分支与用户显式指定版本冲突时，停止并向用户确认，不得按猜测继续。

Profile 只保存版本差异，例如上游设计分支、RTL 生成入口、DUT/interface
基线、L2TLB 连接点和已验证状态。通用规则仍以本文件和
`AI_DOC/project_management`、`mem_ut/ver/ut/memblock/rule` 下的公共规则为准。

## mem_ut UVM 路径规则

`mem_ut` 当前位于：

- `mem_ut`

memblock UVM 环境位于：

- `mem_ut/ver/ut/memblock`

主仿真目录位于：

- `mem_ut/ver/ut/memblock/sim`

处理 memblock UVM 环境时，优先从以下目录运行命令：

```bash
cd mem_ut/ver/ut/memblock/sim
```

## 远端编译仿真规则

本项目采用双节点 flow：

- 当前节点：编辑代码、分析日志、触发命令
- `eda01`：真实执行 `vcs` / `verdi` 编译仿真，对应节点 IP 为 `172.28.10.101`

如果 `ssh eda01` 不通，允许改用 `ssh 172.28.10.101` 连接同一远端节点。

不要默认假设本地能直接运行 `vcs`。

应优先使用 `sim/Makefile` 中的远端目标：

- `make eda_compile tc=tc_sanity mode=base_fun`
- `make eda_run tc=tc_sanity mode=base_fun`
- `make eda_run_bg tc=tc_sanity mode=base_fun`
- `make eda_status tc=tc_sanity mode=base_fun`
- `make eda_tail tc=tc_sanity mode=base_fun`

这些目标会调用：

- `mem_ut/ver/ut/memblock/scripts/remote_eda_make.sh`
- `mem_ut/ver/ut/memblock/scripts/eda01_entry.sh`

## 远端环境初始化规则

当前默认远端 bootstrap 由 `mem_ut/ver/ut/memblock/sim/Makefile` 维护。
该 bootstrap 负责初始化远端 module 环境，并加载已验证的
`synopsys/vcs/Q-2020.03-SP2` 与 `synopsys/verdi/R-2020.12-SP1`。

如果再次出现 `vcs: command not found`，优先检查远端 `module` 初始化与
工具版本，不要直接回退到本地 `make compile`。

## MEMBLOCK_XS_HOME / MEMBLOCK_PROJECT 规则

必须保证：

```text
$MEMBLOCK_XS_HOME/build/rtl/filelist.f
```

路径有效。

V2 独立 worktree 默认由 `eda01_entry.sh` 自动导出：

- `MEMBLOCK_XS_HOME`：当前 XiangShan worktree 根目录。
- `MEMBLOCK_PROJECT`：当前 XiangShan worktree 的上一级目录，保留给旧脚本兼容。

不要在 V2 分支中硬编码 `$MEMBLOCK_PROJECT/XiangShan/...`，否则会误读同级旧
`XiangShan` worktree 的 RTL。

## memblock RTL 生成规则

当用户要求生成、刷新、重新生成或检查 `memblock` RTL 时：

- 必须先阅读 `AI_DOC/memblock_rtl生成规则.md`
- 必须读取当前版本 profile 的 `memblock_rtl_profile.md`
- 优先使用 `scripts/generate_memblock_rtl.sh`
- 不要跨版本套用 firtool、main class、config 或构建系统假设
- 生成成功标准以当前版本 profile 的产物清单为准

## memblock agent 添加规则

触发条件：

- 用户要求新增、重新添加或刷新 `memblock` agent
- 用户要求添加或更新 `monitor`、`driver`、`sequencer`、`interface`、`transaction`/`xaction`、`cfg`、`default_sequence` 等 agent 组件

处理以上任务时，必须先阅读：

- `mem_ut/ver/ut/memblock/rule/memblock_agent_add_rule.md`

核心要求：

- 先判断接口属于 `memblock` 内部模块还是 `memblock` 顶层端口
- 内部模块接口创建到 `mem_ut/ver/ut/memblock/subagent`
- 顶层端口接口创建到 `mem_ut/ver/ut/memblock/agent`
- 即使只添加单个组件，也要补齐完整 agent 顶层结构
- 同步更新 `mem_ut/ver/ut/memblock/cfg/tb.f`
- 同步完成 `mem_ut/ver/ut/memblock/env/src/memblock_env.sv` 中的声明、例化和必要连接

## 更新 RTL 源码规则

触发条件：

- 用户要求更新、同步或拉取最新 RTL 源码
- 用户要求更新到当前验证版本对应的 V2/V3 RTL 上游

处理以上任务时，必须先阅读：

- `mem_ut/ver/ut/memblock/rule/memblock_update_code_rule.md`
- 当前版本 profile 的 `branch_policy.md` 和 `memblock_rtl_profile.md`

核心要求：

- 先依据 `MEMBLOCK_RTL_HOME` 的最终生效值和 `cfg/rtl.f` 查明验证环境实际引用的 RTL 仓库路径；不要把 `mem_ut_uvm_v2` 测试分支当作 RTL 更新目标。
- V2 的 RTL 上游是 `origin/kunminghu-v2`。只在实际 RTL 仓库中检查状态，fetch 后使用 `git merge --ff-only FETCH_HEAD`；若分支分叉则停止并报告，由用户决定后续处理。
- RTL 仓库干净时才可在该路径更新。若存在修改、暂存或未跟踪文件，暂停并由用户选择处理当前路径或创建新 RTL 路径；不得自动 stash、提交、清理或覆盖。若本地与上游分叉，停止并报告，不创建 merge commit 或改写提交历史。
- RTL 仓库快进更新成功后运行 `make init`，同步 HEAD 锁定的 submodule；仍有脏 submodule 时停止生成。
- 参考 `AI_DOC/memblock_rtl生成规则.md` 重新生成 RTL，并确认 V2 的 `build/rtl/filelist.f` 与 `build/rtl/MemBlock.sv`。
- 参考 `memblock_latest_dut_adapt_rule.md` 比对新 Verilog 与全部 UVM 交接接口；只有发现端口、层级或语义变化时才同步修改连接和相关 agent。
- 必要适配完成后按远端 EDA 流程编译验证；涉及运行行为时执行相应仿真。

## 最新 DUT 适配规则

触发条件：

- 用户要求适配最新 DUT
- 用户要求同步最新 RTL 接口
- 用户要求检查 DUT 顶层端口或内部模块接口变化
- 更新最新代码并重新生成 memblock RTL 后

处理以上任务时，必须先阅读：

- `mem_ut/ver/ut/memblock/rule/memblock_latest_dut_adapt_rule.md`

核心要求：

- 从 `mem_ut/ver/ut/memblock/tb/top_tb.sv` 展开的所有 RTL 交接 interface 入手
- 检查 `build/rtl` 中 Verilog RTL 顶层端口和内部模块接口是否变化
- 如有变化，同步更新对应 `tb/*_agent_connect.sv`、agent interface、transaction/xaction、driver 驱动字段、monitor 采集字段
- 如影响 env、RM、sequence、cfg，也必须同步修改

## memblock cfg 添加规则

触发条件：

- 用户要求新增、扩展或调整 `memblock_env_cfg` 字段
- 用户要求新增 agent 配置开关、`user_ctrl` 个性化配置字段或本地个人配置入口
- 用户要求修改 cfg 默认值、配置优先级或 cfg 应用位置

处理以上任务时，必须先阅读：

- `mem_ut/ver/ut/memblock/rule/memblock_cfg_add_rule.md`

核心要求：

- 公共 cfg 字段必须可见且有默认值
- 个人覆盖字段必须使用 `<field>_valid` 控制是否覆盖现有 env/testcase 配置
- 个人本地配置只放在 ignored 的 `mem_ut/ver/ut/memblock/cfg/user_cfg.local.sv`
- `user_ctrl` 不再支持命令行配置，个人配置统一通过 `user_cfg.local.sv` 生效
- 新增个人覆盖字段时必须同步更新 `user_cfg.local.default.sv` 和当前 `user_cfg.local.sv`，并保持新增 `<field>_valid` 默认为 `1'b0`
- 修改 cfg 后同步更新使用说明与规则文档，并按规则执行格式检查和必要的远端编译/仿真

## memblock sequence 添加规则

触发条件：

- 用户要求新增、迁移、重构或修改 `memblock` sequence
- 用户要求添加 base sequence、virtual sequence、scenario sequence、responder sequence
- 用户要求调整 sequence 使用的公共参数、transaction 默认值或随机约束入口

处理以上任务时，必须先阅读：

- `mem_ut/ver/ut/memblock/rule/memblock_sequence_add_rule.md`

核心要求：

- sequence 统一放在 `mem_ut/ver/ut/memblock/seq`
- base sequence 放在 `mem_ut/ver/ut/memblock/seq/base_seq`
- virtual/scenario/responder sequence 放在 `mem_ut/ver/ut/memblock/seq/virtual_sequence`
- software-only/soft_test sequence 放在 `mem_ut/ver/ut/memblock/seq/virtual_sequence/soft_test`
- `mem_ut/ver/ut/memblock/seq/plus_cfg` 只保存 plusarg cfg，不放 SV sequence
- sequence 由 `mem_ut/ver/ut/memblock/seq/seq_pkg.sv` 和 `seq/seq.f` 管理；新增或迁移 sequence 后同步更新这两个文件，并确认 `cfg/tb.f` 中 `-F ../seq/seq.f` 位于 `-F ../tc/tc.f` 之前
- testcase 由 `mem_ut/ver/ut/memblock/tc/tc_pkg.sv` 和 `tc/tc.f` 管理；soft_test testcase 放在 `mem_ut/ver/ut/memblock/tc/src/soft_test`
- base sequence 和 transaction 提取出的场景可调参数优先通过 `env/plus.sv` 和 `seq/plus_cfg/*.cfg` 控制
- 如果已有 plan 描述了被修改 sequence 的目录、类名、接口、参数或时序规则，必须同步更新对应 plan

## memblock L2TLB agent 专项规则

触发条件：

- 用户要求修改 L2TLB/L2tlb agent、interface、connect、driver、monitor、sequencer、transaction/xaction、default sequence 或 cfg
- 用户要求新增或修改 `memblock_l2tlb_base_sequence.sv`、L2TLB responder sequence、DTLB request 采集或 L2TLB response 回填逻辑
- 用户要求修改 L2TLB 相关 plus 参数、TLB lookup API、DTLB/L2TLB 文档或 plan

处理以上任务时，必须先阅读：

- `mem_ut/ver/ut/memblock/rule/memblock_l2tlb_agent_rule.md`

核心要求：

- `L2TLB_agent` 代替的是 L2TLB 对上游 DTLB 的 responder 功能，连接点是 DTLB 与 L2TLB 的 request/response 交互处
- request 方向是 DTLB -> L2TLB_agent，response 方向是 L2TLB_agent -> DTLB
- 不得把 `L2TLB_agent` 写成或接成 L2TLB 与 L2Cache/PTW/memory 的下游交互模型
- L2TLB lookup 优先使用 DTLB request 中的 `vpn/s2xlate` 和 runtime CSR snapshot 中的 `asid/vmid/csr_update_seq`
- RM期望翻译在ROB提交同步回调中以公共CSR和完整VPN只读查询，不以UID运输记录为页表源；miss不得建表，CSR/fence控制不得等待RM比较
- 不应假设 DTLB -> L2TLB request 携带 `paddr`；出现 paddr 查表说法时必须重新确认语义
- 多 outstanding responder 必须按每次 `valid && ready` request fire 建立独立 token；CSR monitor 必须独立发布 runtime latest snapshot，首份 snapshot 有效前不得开放 ready
- CSR runtime latest 的逐拍 baseline 只能由 monitor 维护；semantic raw clear 后必须有明确的重新发布条件，不得依赖过期 local dedup 标志
- 同一时刻只允许一个 L2TLB lifecycle owner；legacy agent default sequence 与显式 virtual sequence 是互斥启动拓扑，不能混用
- active responder 观察到的 flush event 必须属于当前 sample；迟到 event 不得重新锚定并取消 flush 后的新 request
- 所有 L2TLB 相关修改必须同步检查相关 plan 和规则文档，避免文档仍描述为 L2TLB/L2Cache 下游模型

## memblock 参数分类管理规则

触发条件：

- 用户要求新增、迁移、重命名或调整 `mem_ut` 参数
- 用户要求修改 `memblock_env_cfg` 字段、agent cfg/user ctrl、本地个人配置字段
- 用户要求新增或修改 `env/plus.sv`、`seq_csr_common.sv`、`seq/plus_cfg/*.cfg`
- 用户要求新增或修改 testcase preset cfg 或 Makefile `cfg=` 使用规则
- 用户要求新增或修改编译期宏参数、connect/interface takeover 参数

处理以上任务时，必须先阅读：

- `mem_ut/ver/ut/memblock/rule/memblock_parameter_management_rule.md`
- `AI_DOC/project_management/mem_ut_parameter_management.md`

核心要求：

- 新增参数前先判断作用对象：环境组件、公共测试框架、testcase 个性化、编译期宏或运行期状态
- 环境组件控制参数归 `memblock_env_cfg` 和 `user_cfg.local.sv`
- 公共测试框架参数走 `env/plus.sv -> seq_csr_common.sv -> getter`
- testcase preset 使用 `seq/plus_cfg/<cfg>.cfg`，通过 Makefile `cfg=<cfg>` 指定，testcase 源码不散落写 `plus::MEMBLOCK_*`
- connect-time 静态参数归 `cfg/memblock_compile_params.svh`
- 功能覆盖率模块宏属于编译期参数，个人配置使用 ignored 的 `cfg/user_compile_cfg.local.svh`；新增或调整时必须优先阅读上述参数管理规则和 cfg 添加规则，并同步默认模板。四个模块宏默认未定义，DTLB 只用一个宏，需与 `fcov=on` 同时开启；目录和用法见 [功能覆盖率配置](mem_ut/ver/ut/memblock/env/fcov/README.md)。
- interface宽度、物理slot/pipe/port数量和connect-time capability不得建立runtime plus镜像；物理consumer直接读取compile宏/localparam
- runtime只保留testcase行为使用量，受物理资源约束的参数统一由`seq_csr_common::apply_runtime_resource_limits()`收敛
- 如后续模拟真实后端Dispatch admission，公共modeled `lsqCanAccept`必须作为LSQ/non-LSQ统一运行期gate实现；不能把6/4 registered credit写成物理宽度参数、allocator永久保留项或AMO/CBO专属特判
- 运行期状态、表项、monitor raw queue、CSR runtime snapshot 不归入参数配置系统
- 新增 cfg key 后必须保持 `env/plus.sv`、`seq_csr_common.sv`、`default.cfg` 和 testcase preset cfg 同步

## 测试用例 CSV 清单规则

触发条件：

- 新增真实 DUT 测试用例、testcase preset cfg 或真实 DUT 端到端测试场景
- 新增 soft test、software-only 测试、框架自测或可独立判定结果的定向检查场景
- 在已有 testcase 中新增可独立说明用途和结果的测试子场景

核心要求：

- 处理以上任务时，必须先阅读
  `AI_DOC/project_management/mem_ut_testcase_csv_management_rule.md`。

- 每次新增测试用例时，必须在同一轮修改中同步新增或更新测试用例 CSV 清单。
- 真实 DUT 用例与 soft/framework 用例必须使用两份独立 CSV 文件分类记录，不得混在同一份 CSV 中。
- 所有测试用例清单 CSV 统一放在 `AI_DOC/seq/`；目录不存在时必须先创建，不得放入
  `AI_DOC/analysis/testcase_flow/` 或临时工作目录。
- 每个新增用例或可独立检查的测试子场景必须单独占一行，至少填写 `testcase_name` 和 `purpose`；
  推荐同时填写 `entry`、`cfg`、`expected_result` 和 `status`，便于执行与回归追踪。
- 推荐文件名分别使用 `<feature>_real_dut_testcases_<YYYYMMDD>.csv` 和
  `<feature>_soft_framework_testcases_<YYYYMMDD>.csv`。
- 用例完成仿真或 soft test 后，必须及时更新对应 CSV 的执行状态；不得仅在聊天回复或日志中记录结果。
- 删除、重命名、拆分或合并测试用例时，必须同步更新 CSV，确保用例名称、用途和实际实现一一对应。
- 完成修改后，至少检查 CSV 可解析、真实 DUT 与 soft/framework 分类无混用、用例名称无重复，并执行：

```bash
git diff --check -- AI_DOC/seq AGENTS.md
```

## 当前已验证状态

当前已经验证：

- 在 `mem_ut` 位置下远端编译链可用
- `eda01` 上可以成功拉起 `vcs`
- `tc_sanity/base_fun` 可通过远端编译与仿真
- 最新通过日志位于 `mem_ut/ver/ut/memblock/sim/base_fun/log/tc_sanity_666666_rtl_.log`

当前环境的正确验证标准：

- 从仓库根目录执行 `cd mem_ut/ver/ut/memblock/sim`
- 使用 `make eda_compile tc=tc_sanity mode=base_fun`
- 使用 `make eda_run tc=tc_sanity mode=base_fun`
- 结果应看到 `TEST CASE PASSED`，且 `UVM_ERROR`、`UVM_FATAL` 均为 0

## Git 规则

处理该 flow 时：

- 不要把 `mem_ut` 改动和 XiangShan 其他无关脏改动混在一起提交
- 优先只 stage 目标 `mem_ut/**`
- 远端编译基础设施变更应与 `mem_ut` 环境一起维护
- 默认只做本地 `commit`
- 不要自动 `push` 到远端，除非用户明确要求上传远端
