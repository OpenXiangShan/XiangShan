# MemBlock 功能测试点 CSV 汇总与复核记录

日期：2026-11-30。版本：V2，分支 `mem_ut_uvm_v2`。

正式清单：[memblock_feature_testpoints_20261130.csv](memblock_feature_testpoints_20261130.csv)。CSV 按确认的 11 列格式导出；一级和二级特性使用独立标题行，功能描述放在备注列。源功能树的正式叶子全部逐 ID 保留，LSQ 已复核样例作为 CSV 前缀。

## 覆盖范围与完整性

- 正式功能叶：2379 项，14 个一级特性、90 个二级特性；当前层级最深为四级，第五级留空。
- CSV 共 2483 行数据记录，其中含 104 行一级/二级标题行；11 列，UTF-8 BOM。
- 按来源分组：LSQ 70 项；标量访存 827 项；地址翻译与保护 838 项；向量访存及预取 644 项（向量 489、预取 155）。
- 其余 57 条源记录维持明确排除状态，不混入正式功能叶。所有正式功能 ID 与 `memblock_feature_testpoints.json` 的 `functional_testpoints` 一一对应，无缺项、重复或额外 ID。
- 每叶保留主要 IO 条件、独立 checkpoint、备注、观察位置及采样/有效条件。4399 个实际实例采集项逐项保留；多实例各自使用相关复位门控，跨接口条件保留真实参与边界。

## 独立复核

| 分组 | 项数 | Reviewer | 结果 |
|---|---:|---|---|
| LSQ 入队、出队与容量管理 | 70 | `module_scalar` | PASS |
| 标量访存与跨模块交接 | 827 | `module_infrastructure`、`module_vector` | PASS |
| 地址翻译与访问保护 | 838 | `module_vector` | PASS |
| 向量访存与预取 | 644 | `module_scalar` | PASS |

复核着重检查功能项遗漏、表达可读性、条件所引用的 Verilog 端口/位选/实例路径是否存在，以及 checkpoint 是否对应当前测试点。重点关闭了提示事件语义混用、SQ 与 Sbuffer/Uncache 前递规则混用、跨模块直连字段未逐项比较、AMO/LR/SC/CAS 宽度与副作用混淆、排空报告寄存边界混淆，以及 splitStoreReq 检查不存在的 size/data 字段等问题。具体逐组结果见本目录对应 review 文件及临时审计记录；机器可读静态审计见 [CSV 静态审计](csv_static_audit.json)。

## 固定输入与结果哈希

| 对象 | SHA-256 |
|---|---|
| 源功能 JSON `memblock_feature_testpoints.json` | `ae9a43fabc52a0ea3829721442c21da36fd8836f6a0b2c7f81b795dd4481f3b2` |
| 最终 CSV `memblock_feature_testpoints_20261130.csv` | `a337ee55b780793581accb0c29eb0fe02e577bf942d533d083c1f149b3c2b384` |

分组审查的精确输入哈希记录于各自复核结果：标量 `19c4818c0782a1380744dec6d1fd8af9191534eda6989d560ebaea9d249d1f8f`，翻译 `cea1b23e09206dd1aac4f1a63cfe917fa3f3e930ad84f6f8e7d2a537ebbb9662`，向量与预取 `ccbd78ae04668dbc9f2a81ffab9d53c7668acf5eac14d1989c68a254082997df`。LSQ 原样保留已通过复核的 CSV 内容。

分组 PASS、reviewer、精确输入哈希及最终CSV哈希另汇总于 [机器可读复核清单](csv_review_manifest.json)。

## 验证边界

本次完成源功能 ID 对照、CSV round-trip/结构校验、条件与生成 Verilog 端口及位选静态核验、观察路径核验和独立语义 review。未实现 covergroup、checker 或 RM，也未运行仿真、动态覆盖或形式可达性证明；因此 PASS 表示文档与静态接口复核通过，不代表运行时已命中或 DUT 动态行为已验证。
