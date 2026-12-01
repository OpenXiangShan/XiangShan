# PMPChecker_12 翻译与保护 IO 特性

版本：V2；分支 mem_ut_uvm_v2；日期：2026-11-29。使用当前物理地址、访问命令、权限模式及 PMP/PMA 表，计算读写执行许可与区域属性。当前配置用一级寄存后输出，因此正式场景只分析输入或纯输入可计算的范围关系。

## 功能边界与来源

- Scala 主要来源：`src/main/scala/xiangshan/backend/fu/PMP.scala:193-246,405-461,563-624; src/main/scala/xiangshan/backend/fu/PMA.scala:212-219`。
- 生成 Verilog 准则：`build/rtl/PMPChecker_12.sv`，SHA-256：`326d920cb9d2e529960c4508023c5f1db63a5cbd4c859d98f48515c3d128b154`。
- MemBlock 一级实例：`inner_pmp_checkers_0`（`build/rtl/MemBlock.sv:25380`）、`inner_pmp_checkers_1`（`build/rtl/MemBlock.sv:25874`）、`inner_pmp_checkers_2`（`build/rtl/MemBlock.sv:26368`）、`inner_pmp_checkers_3`（`build/rtl/MemBlock.sv:26862`）、`inner_pmp_checkers_4`（`build/rtl/MemBlock.sv:27356`）、`inner_pmp_checkers_5`（`build/rtl/MemBlock.sv:27850`）、`inner_pmp_checkers_6`（`build/rtl/MemBlock.sv:28344`）、`inner_pmp_checkers_7`（`build/rtl/MemBlock.sv:28839`）。

只分析这些模块自己的 IO；不读其内部寄存器、状态机或二级端口。正式条件是当前时钟沿更新前 IO 组合，均显式排除 reset；未知值不计命中。valid-only 接口只称请求/报告出现，不补造 ready。条件和预期行为分列，命中不代表实现正确。

## 编码与合法性

TlbCmd：read=0、write=1、exec=2、atom_read=4、atom_write=5、read_exec=7，定义见 MMUBundle.scala:416–433。s2xlate=0 普通地址空间、1 仅 VS、2 仅 G、3 两阶段，见 MMUConst.scala:141–144。PBMT=0 采用 PMA、1 NC、2 IO，3 保留。页表 level=0/1/2/3 是 4 KiB/2 MiB/1 GiB/512 GiB 层级，异常和阶段有效性仍须独立检查。PMP/PMA A=0 关闭、1 TOR、3 NAPOT；当前 4 KiB 粒度不保留 NA4。

跨拍正确性由独立 checker 关联。没有用历史 valid 门控当前结果，也没有把当前 CSR 输入当作已经延迟生效的事务上下文。非法/配置裁剪场景不进入正向动态覆盖分母。

## 响应检查边界

输入 io_req_valid 没有 ready；输出 io_resp_ld/st/instr/mmio/atomic 没有 resp_valid。leaveHitMux=true（MemBlock.scala:800），有效请求采样后下一拍产生对应结果。结果可保持到下一次请求，不能用当前 io_req_valid 与当前 io_resp_* 声称同事务。本清单没有独立“响应拒绝已发生”仓；应由后续时序 checker 对已接收输入计算期望结果。ld/st/instr 是拒绝标志；mmio 是区域不可缓存分类；atomic 是区域支持原子的正属性，不能把五位都叫异常。

8 个实例 0..3 对应 load TLB 四路，4..5 对应 store，6..7 对应预取。LR/SC-AMO 分类适用于实例 0 的原子共享路径及实例 7 的外部合同；HLVX 适用 load 0..2 及外部实例 7；exec=2 仅适用于外部 l2_tlb_req 对应的实例 7，实例 3 实际连接 L1 预取只读路径。其他共享配置条件按每实例实际输入分别采集，不强制对不可达命令做全交叉。

## 命令与权限环境

| 稳定编号 | 通俗特性 | 完整当前 IO condition | 预期行为（单独检查） | 边界 |
|---|---|---|---|---|
| PMPC-CMD0 | 读检查请求出现 | `!reset && (io_req_valid && io_req_bits_cmd == 3'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 实例 0 为 load/原子/分段共享；1/2 为普通 load 及软件读写预取；3 为 L1 预取（只读）；4/5 为 store（含按读权限处理的 CBO）；6 为 SMS 预取（只读）；7 对应外部 l2_tlb_req，支持其端口合同允许的合法命令。本行 instances 只列适用实例。 |
| PMPC-CMD1 | 写检查请求出现 | `!reset && (io_req_valid && io_req_bits_cmd == 3'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 实例 0 为 load/原子/分段共享；1/2 为普通 load 及软件读写预取；3 为 L1 预取（只读）；4/5 为 store（含按读权限处理的 CBO）；6 为 SMS 预取（只读）；7 对应外部 l2_tlb_req，支持其端口合同允许的合法命令。本行 instances 只列适用实例。 |
| PMPC-CMD2 | 执行检查请求出现 | `!reset && (io_req_valid && io_req_bits_cmd == 3'd2)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 实例 0 为 load/原子/分段共享；1/2 为普通 load 及软件读写预取；3 为 L1 预取（只读）；4/5 为 store（含按读权限处理的 CBO）；6 为 SMS 预取（只读）；7 对应外部 l2_tlb_req，支持其端口合同允许的合法命令。本行 instances 只列适用实例。 |
| PMPC-CMD4 | LR检查请求出现 | `!reset && (io_req_valid && io_req_bits_cmd == 3'd4)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 实例 0 为 load/原子/分段共享；1/2 为普通 load 及软件读写预取；3 为 L1 预取（只读）；4/5 为 store（含按读权限处理的 CBO）；6 为 SMS 预取（只读）；7 对应外部 l2_tlb_req，支持其端口合同允许的合法命令。本行 instances 只列适用实例。 |
| PMPC-CMD5 | SC/AMO检查请求出现 | `!reset && (io_req_valid && io_req_bits_cmd == 3'd5)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 实例 0 为 load/原子/分段共享；1/2 为普通 load 及软件读写预取；3 为 L1 预取（只读）；4/5 为 store（含按读权限处理的 CBO）；6 为 SMS 预取（只读）；7 对应外部 l2_tlb_req，支持其端口合同允许的合法命令。本行 instances 只列适用实例。 |
| PMPC-CMD7 | HLVX 读且执行检查请求出现 | `!reset && (io_req_valid && io_req_bits_cmd == 3'd7)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 实例 0 为 load/原子/分段共享；1/2 为普通 load 及软件读写预取；3 为 L1 预取（只读）；4/5 为 store（含按读权限处理的 CBO）；6 为 SMS 预取（只读）；7 对应外部 l2_tlb_req，支持其端口合同允许的合法命令。本行 instances 只列适用实例。 |
| PMPC-MODE0 | U 模式检查输入 | `!reset && (io_req_valid && io_check_env_mode == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PMPC-MODE1 | S 模式检查输入 | `!reset && (io_req_valid && io_check_env_mode == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PMPC-MODE3 | M 模式检查输入 | `!reset && (io_req_valid && io_check_env_mode == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PMPC-DEBUG0 | debug=0 检查环境输入 | `!reset && (io_req_valid && io_check_env_debug == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PMPC-DEBUG1 | debug=1 检查环境输入 | `!reset && (io_req_valid && io_check_env_debug == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PMPC-M-PMP0-L0 | M 模式有效访问且首项 PMP L=0 | `!reset && (io_req_valid && io_check_env_mode == 3 && io_check_env_pmp_0_cfg_l == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只记录 M 模式和首项锁定位输入，未加入地址匹配时不声称该项决定权限；L=0 不代表所有模式下权限拒绝。 |
| PMPC-M-PMP0-L1 | M 模式有效访问且首项 PMP L=1 | `!reset && (io_req_valid && io_check_env_mode == 3 && io_check_env_pmp_0_cfg_l == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只记录 M 模式和首项锁定位输入，未加入地址匹配时不声称该项决定权限；L=0 不代表所有模式下权限拒绝。 |

## 输入配置分类

| 稳定编号 | 通俗特性 | 完整当前 IO condition | 预期行为（单独检查） | 边界 |
|---|---|---|---|---|
| PMPC-PMP0-A0 | 有效检查时 pmp 第 0 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pmp_0_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP0-A1 | 有效检查时 pmp 第 0 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pmp_0_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP0-A3 | 有效检查时 pmp 第 0 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pmp_0_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP1-A0 | 有效检查时 pmp 第 1 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pmp_1_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP1-A1 | 有效检查时 pmp 第 1 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pmp_1_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP1-A3 | 有效检查时 pmp 第 1 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pmp_1_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP2-A0 | 有效检查时 pmp 第 2 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pmp_2_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP2-A1 | 有效检查时 pmp 第 2 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pmp_2_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP2-A3 | 有效检查时 pmp 第 2 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pmp_2_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP3-A0 | 有效检查时 pmp 第 3 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pmp_3_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP3-A1 | 有效检查时 pmp 第 3 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pmp_3_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP3-A3 | 有效检查时 pmp 第 3 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pmp_3_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP4-A0 | 有效检查时 pmp 第 4 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pmp_4_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP4-A1 | 有效检查时 pmp 第 4 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pmp_4_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP4-A3 | 有效检查时 pmp 第 4 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pmp_4_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP5-A0 | 有效检查时 pmp 第 5 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pmp_5_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP5-A1 | 有效检查时 pmp 第 5 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pmp_5_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP5-A3 | 有效检查时 pmp 第 5 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pmp_5_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP6-A0 | 有效检查时 pmp 第 6 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pmp_6_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP6-A1 | 有效检查时 pmp 第 6 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pmp_6_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP6-A3 | 有效检查时 pmp 第 6 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pmp_6_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP7-A0 | 有效检查时 pmp 第 7 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pmp_7_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP7-A1 | 有效检查时 pmp 第 7 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pmp_7_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP7-A3 | 有效检查时 pmp 第 7 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pmp_7_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP8-A0 | 有效检查时 pmp 第 8 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pmp_8_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP8-A1 | 有效检查时 pmp 第 8 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pmp_8_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP8-A3 | 有效检查时 pmp 第 8 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pmp_8_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP9-A0 | 有效检查时 pmp 第 9 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pmp_9_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP9-A1 | 有效检查时 pmp 第 9 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pmp_9_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP9-A3 | 有效检查时 pmp 第 9 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pmp_9_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP10-A0 | 有效检查时 pmp 第 10 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pmp_10_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP10-A1 | 有效检查时 pmp 第 10 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pmp_10_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP10-A3 | 有效检查时 pmp 第 10 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pmp_10_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP11-A0 | 有效检查时 pmp 第 11 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pmp_11_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP11-A1 | 有效检查时 pmp 第 11 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pmp_11_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP11-A3 | 有效检查时 pmp 第 11 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pmp_11_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP12-A0 | 有效检查时 pmp 第 12 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pmp_12_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP12-A1 | 有效检查时 pmp 第 12 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pmp_12_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP12-A3 | 有效检查时 pmp 第 12 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pmp_12_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP13-A0 | 有效检查时 pmp 第 13 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pmp_13_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP13-A1 | 有效检查时 pmp 第 13 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pmp_13_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP13-A3 | 有效检查时 pmp 第 13 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pmp_13_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP14-A0 | 有效检查时 pmp 第 14 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pmp_14_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP14-A1 | 有效检查时 pmp 第 14 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pmp_14_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP14-A3 | 有效检查时 pmp 第 14 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pmp_14_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP15-A0 | 有效检查时 pmp 第 15 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pmp_15_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP15-A1 | 有效检查时 pmp 第 15 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pmp_15_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP15-A3 | 有效检查时 pmp 第 15 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pmp_15_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP16-A0 | 有效检查时 pmp 第 16 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pmp_16_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP16-A1 | 有效检查时 pmp 第 16 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pmp_16_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP16-A3 | 有效检查时 pmp 第 16 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pmp_16_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP17-A0 | 有效检查时 pmp 第 17 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pmp_17_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP17-A1 | 有效检查时 pmp 第 17 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pmp_17_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP17-A3 | 有效检查时 pmp 第 17 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pmp_17_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP18-A0 | 有效检查时 pmp 第 18 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pmp_18_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP18-A1 | 有效检查时 pmp 第 18 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pmp_18_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP18-A3 | 有效检查时 pmp 第 18 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pmp_18_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP19-A0 | 有效检查时 pmp 第 19 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pmp_19_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP19-A1 | 有效检查时 pmp 第 19 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pmp_19_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP19-A3 | 有效检查时 pmp 第 19 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pmp_19_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP20-A0 | 有效检查时 pmp 第 20 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pmp_20_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP20-A1 | 有效检查时 pmp 第 20 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pmp_20_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP20-A3 | 有效检查时 pmp 第 20 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pmp_20_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP21-A0 | 有效检查时 pmp 第 21 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pmp_21_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP21-A1 | 有效检查时 pmp 第 21 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pmp_21_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP21-A3 | 有效检查时 pmp 第 21 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pmp_21_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP22-A0 | 有效检查时 pmp 第 22 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pmp_22_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP22-A1 | 有效检查时 pmp 第 22 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pmp_22_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP22-A3 | 有效检查时 pmp 第 22 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pmp_22_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP23-A0 | 有效检查时 pmp 第 23 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pmp_23_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP23-A1 | 有效检查时 pmp 第 23 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pmp_23_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP23-A3 | 有效检查时 pmp 第 23 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pmp_23_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP24-A0 | 有效检查时 pmp 第 24 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pmp_24_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP24-A1 | 有效检查时 pmp 第 24 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pmp_24_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP24-A3 | 有效检查时 pmp 第 24 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pmp_24_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP25-A0 | 有效检查时 pmp 第 25 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pmp_25_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP25-A1 | 有效检查时 pmp 第 25 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pmp_25_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP25-A3 | 有效检查时 pmp 第 25 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pmp_25_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP26-A0 | 有效检查时 pmp 第 26 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pmp_26_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP26-A1 | 有效检查时 pmp 第 26 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pmp_26_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP26-A3 | 有效检查时 pmp 第 26 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pmp_26_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP27-A0 | 有效检查时 pmp 第 27 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pmp_27_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP27-A1 | 有效检查时 pmp 第 27 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pmp_27_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP27-A3 | 有效检查时 pmp 第 27 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pmp_27_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP28-A0 | 有效检查时 pmp 第 28 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pmp_28_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP28-A1 | 有效检查时 pmp 第 28 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pmp_28_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP28-A3 | 有效检查时 pmp 第 28 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pmp_28_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP29-A0 | 有效检查时 pmp 第 29 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pmp_29_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP29-A1 | 有效检查时 pmp 第 29 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pmp_29_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP29-A3 | 有效检查时 pmp 第 29 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pmp_29_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP30-A0 | 有效检查时 pmp 第 30 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pmp_30_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP30-A1 | 有效检查时 pmp 第 30 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pmp_30_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP30-A3 | 有效检查时 pmp 第 30 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pmp_30_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP31-A0 | 有效检查时 pmp 第 31 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pmp_31_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP31-A1 | 有效检查时 pmp 第 31 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pmp_31_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMP31-A3 | 有效检查时 pmp 第 31 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pmp_31_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA0-A0 | 有效检查时 pma 第 0 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pma_0_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA0-A1 | 有效检查时 pma 第 0 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pma_0_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA0-A3 | 有效检查时 pma 第 0 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pma_0_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA1-A0 | 有效检查时 pma 第 1 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pma_1_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA1-A1 | 有效检查时 pma 第 1 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pma_1_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA1-A3 | 有效检查时 pma 第 1 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pma_1_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA2-A0 | 有效检查时 pma 第 2 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pma_2_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA2-A1 | 有效检查时 pma 第 2 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pma_2_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA2-A3 | 有效检查时 pma 第 2 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pma_2_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA3-A0 | 有效检查时 pma 第 3 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pma_3_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA3-A1 | 有效检查时 pma 第 3 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pma_3_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA3-A3 | 有效检查时 pma 第 3 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pma_3_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA4-A0 | 有效检查时 pma 第 4 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pma_4_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA4-A1 | 有效检查时 pma 第 4 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pma_4_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA4-A3 | 有效检查时 pma 第 4 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pma_4_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA5-A0 | 有效检查时 pma 第 5 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pma_5_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA5-A1 | 有效检查时 pma 第 5 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pma_5_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA5-A3 | 有效检查时 pma 第 5 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pma_5_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA6-A0 | 有效检查时 pma 第 6 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pma_6_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA6-A1 | 有效检查时 pma 第 6 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pma_6_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA6-A3 | 有效检查时 pma 第 6 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pma_6_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA7-A0 | 有效检查时 pma 第 7 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pma_7_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA7-A1 | 有效检查时 pma 第 7 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pma_7_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA7-A3 | 有效检查时 pma 第 7 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pma_7_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA8-A0 | 有效检查时 pma 第 8 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pma_8_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA8-A1 | 有效检查时 pma 第 8 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pma_8_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA8-A3 | 有效检查时 pma 第 8 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pma_8_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA9-A0 | 有效检查时 pma 第 9 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pma_9_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA9-A1 | 有效检查时 pma 第 9 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pma_9_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA9-A3 | 有效检查时 pma 第 9 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pma_9_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA10-A0 | 有效检查时 pma 第 10 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pma_10_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA10-A1 | 有效检查时 pma 第 10 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pma_10_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA10-A3 | 有效检查时 pma 第 10 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pma_10_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA11-A0 | 有效检查时 pma 第 11 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pma_11_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA11-A1 | 有效检查时 pma 第 11 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pma_11_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA11-A3 | 有效检查时 pma 第 11 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pma_11_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA12-A0 | 有效检查时 pma 第 12 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pma_12_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA12-A1 | 有效检查时 pma 第 12 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pma_12_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA12-A3 | 有效检查时 pma 第 12 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pma_12_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA13-A0 | 有效检查时 pma 第 13 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pma_13_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA13-A1 | 有效检查时 pma 第 13 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pma_13_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA13-A3 | 有效检查时 pma 第 13 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pma_13_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA14-A0 | 有效检查时 pma 第 14 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pma_14_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA14-A1 | 有效检查时 pma 第 14 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pma_14_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA14-A3 | 有效检查时 pma 第 14 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pma_14_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA15-A0 | 有效检查时 pma 第 15 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pma_15_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA15-A1 | 有效检查时 pma 第 15 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pma_15_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA15-A3 | 有效检查时 pma 第 15 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pma_15_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA16-A0 | 有效检查时 pma 第 16 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pma_16_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA16-A1 | 有效检查时 pma 第 16 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pma_16_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA16-A3 | 有效检查时 pma 第 16 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pma_16_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA17-A0 | 有效检查时 pma 第 17 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pma_17_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA17-A1 | 有效检查时 pma 第 17 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pma_17_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA17-A3 | 有效检查时 pma 第 17 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pma_17_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA18-A0 | 有效检查时 pma 第 18 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pma_18_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA18-A1 | 有效检查时 pma 第 18 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pma_18_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA18-A3 | 有效检查时 pma 第 18 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pma_18_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA19-A0 | 有效检查时 pma 第 19 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pma_19_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA19-A1 | 有效检查时 pma 第 19 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pma_19_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA19-A3 | 有效检查时 pma 第 19 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pma_19_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA20-A0 | 有效检查时 pma 第 20 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pma_20_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA20-A1 | 有效检查时 pma 第 20 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pma_20_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA20-A3 | 有效检查时 pma 第 20 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pma_20_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA21-A0 | 有效检查时 pma 第 21 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pma_21_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA21-A1 | 有效检查时 pma 第 21 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pma_21_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA21-A3 | 有效检查时 pma 第 21 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pma_21_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA22-A0 | 有效检查时 pma 第 22 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pma_22_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA22-A1 | 有效检查时 pma 第 22 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pma_22_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA22-A3 | 有效检查时 pma 第 22 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pma_22_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA23-A0 | 有效检查时 pma 第 23 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pma_23_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA23-A1 | 有效检查时 pma 第 23 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pma_23_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA23-A3 | 有效检查时 pma 第 23 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pma_23_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA24-A0 | 有效检查时 pma 第 24 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pma_24_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA24-A1 | 有效检查时 pma 第 24 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pma_24_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA24-A3 | 有效检查时 pma 第 24 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pma_24_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA25-A0 | 有效检查时 pma 第 25 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pma_25_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA25-A1 | 有效检查时 pma 第 25 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pma_25_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA25-A3 | 有效检查时 pma 第 25 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pma_25_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA26-A0 | 有效检查时 pma 第 26 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pma_26_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA26-A1 | 有效检查时 pma 第 26 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pma_26_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA26-A3 | 有效检查时 pma 第 26 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pma_26_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA27-A0 | 有效检查时 pma 第 27 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pma_27_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA27-A1 | 有效检查时 pma 第 27 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pma_27_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA27-A3 | 有效检查时 pma 第 27 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pma_27_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA28-A0 | 有效检查时 pma 第 28 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pma_28_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA28-A1 | 有效检查时 pma 第 28 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pma_28_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA28-A3 | 有效检查时 pma 第 28 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pma_28_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA29-A0 | 有效检查时 pma 第 29 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pma_29_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA29-A1 | 有效检查时 pma 第 29 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pma_29_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA29-A3 | 有效检查时 pma 第 29 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pma_29_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA30-A0 | 有效检查时 pma 第 30 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pma_30_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA30-A1 | 有效检查时 pma 第 30 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pma_30_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA30-A3 | 有效检查时 pma 第 30 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pma_30_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA31-A0 | 有效检查时 pma 第 31 项模式 A=0 | `!reset && (io_req_valid && io_check_env_pma_31_cfg_a == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA31-A1 | 有效检查时 pma 第 31 项模式 A=1 | `!reset && (io_req_valid && io_check_env_pma_31_cfg_a == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |
| PMPC-PMA31-A3 | 有效检查时 pma 第 31 项模式 A=3 | `!reset && (io_req_valid && io_check_env_pma_31_cfg_a == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅记录检查时配置表的状态，不声称请求地址命中该项。 |

## 地址与配置关系

| 稳定编号 | 通俗特性 | 完整当前 IO condition | 预期行为（单独检查） | 边界 |
|---|---|---|---|---|
| PMPC-PMP0-TOR-R0 | 地址命中首项 pmp TOR 范围，配置 r=0 | `!reset && (io_req_valid && (io_req_bits_addr < 48'h38020000 \|\| io_req_bits_addr > 48'h38020fff \|\| io_check_env_debug) && (io_check_env_pmp_0_cfg_a == 1 && io_req_bits_addr < {io_check_env_pmp_0_addr[45:10],12'b0}) && io_check_env_pmp_0_cfg_r == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 地址命中首项几何范围，并满足 debug 区域额外匹配门控；首项没有更低编号优先项。4 KiB 粒度下 compare_addr={addr[45:10],12'b0}，NAPOT 用 mask 忽略区域低位。本行只覆盖匹配输入及配置字段，不等于最终拒绝：M 模式解锁绕过、PMP/PMA 合并及命令读写属性仍参与最终结果。 |
| PMPC-PMP0-TOR-R1 | 地址命中首项 pmp TOR 范围，配置 r=1 | `!reset && (io_req_valid && (io_req_bits_addr < 48'h38020000 \|\| io_req_bits_addr > 48'h38020fff \|\| io_check_env_debug) && (io_check_env_pmp_0_cfg_a == 1 && io_req_bits_addr < {io_check_env_pmp_0_addr[45:10],12'b0}) && io_check_env_pmp_0_cfg_r == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 地址命中首项几何范围，并满足 debug 区域额外匹配门控；首项没有更低编号优先项。4 KiB 粒度下 compare_addr={addr[45:10],12'b0}，NAPOT 用 mask 忽略区域低位。本行只覆盖匹配输入及配置字段，不等于最终拒绝：M 模式解锁绕过、PMP/PMA 合并及命令读写属性仍参与最终结果。 |
| PMPC-PMP0-TOR-W0 | 地址命中首项 pmp TOR 范围，配置 w=0 | `!reset && (io_req_valid && (io_req_bits_addr < 48'h38020000 \|\| io_req_bits_addr > 48'h38020fff \|\| io_check_env_debug) && (io_check_env_pmp_0_cfg_a == 1 && io_req_bits_addr < {io_check_env_pmp_0_addr[45:10],12'b0}) && io_check_env_pmp_0_cfg_w == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 地址命中首项几何范围，并满足 debug 区域额外匹配门控；首项没有更低编号优先项。4 KiB 粒度下 compare_addr={addr[45:10],12'b0}，NAPOT 用 mask 忽略区域低位。本行只覆盖匹配输入及配置字段，不等于最终拒绝：M 模式解锁绕过、PMP/PMA 合并及命令读写属性仍参与最终结果。 |
| PMPC-PMP0-TOR-W1 | 地址命中首项 pmp TOR 范围，配置 w=1 | `!reset && (io_req_valid && (io_req_bits_addr < 48'h38020000 \|\| io_req_bits_addr > 48'h38020fff \|\| io_check_env_debug) && (io_check_env_pmp_0_cfg_a == 1 && io_req_bits_addr < {io_check_env_pmp_0_addr[45:10],12'b0}) && io_check_env_pmp_0_cfg_w == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 地址命中首项几何范围，并满足 debug 区域额外匹配门控；首项没有更低编号优先项。4 KiB 粒度下 compare_addr={addr[45:10],12'b0}，NAPOT 用 mask 忽略区域低位。本行只覆盖匹配输入及配置字段，不等于最终拒绝：M 模式解锁绕过、PMP/PMA 合并及命令读写属性仍参与最终结果。 |
| PMPC-PMP0-TOR-X0 | 地址命中首项 pmp TOR 范围，配置 x=0 | `!reset && (io_req_valid && (io_req_bits_addr < 48'h38020000 \|\| io_req_bits_addr > 48'h38020fff \|\| io_check_env_debug) && (io_check_env_pmp_0_cfg_a == 1 && io_req_bits_addr < {io_check_env_pmp_0_addr[45:10],12'b0}) && io_check_env_pmp_0_cfg_x == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 地址命中首项几何范围，并满足 debug 区域额外匹配门控；首项没有更低编号优先项。4 KiB 粒度下 compare_addr={addr[45:10],12'b0}，NAPOT 用 mask 忽略区域低位。本行只覆盖匹配输入及配置字段，不等于最终拒绝：M 模式解锁绕过、PMP/PMA 合并及命令读写属性仍参与最终结果。 |
| PMPC-PMP0-TOR-X1 | 地址命中首项 pmp TOR 范围，配置 x=1 | `!reset && (io_req_valid && (io_req_bits_addr < 48'h38020000 \|\| io_req_bits_addr > 48'h38020fff \|\| io_check_env_debug) && (io_check_env_pmp_0_cfg_a == 1 && io_req_bits_addr < {io_check_env_pmp_0_addr[45:10],12'b0}) && io_check_env_pmp_0_cfg_x == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 地址命中首项几何范围，并满足 debug 区域额外匹配门控；首项没有更低编号优先项。4 KiB 粒度下 compare_addr={addr[45:10],12'b0}，NAPOT 用 mask 忽略区域低位。本行只覆盖匹配输入及配置字段，不等于最终拒绝：M 模式解锁绕过、PMP/PMA 合并及命令读写属性仍参与最终结果。 |
| PMPC-PMP0-NAPOT-R0 | 地址命中首项 pmp NAPOT 范围，配置 r=0 | `!reset && (io_req_valid && (io_req_bits_addr < 48'h38020000 \|\| io_req_bits_addr > 48'h38020fff \|\| io_check_env_debug) && (io_check_env_pmp_0_cfg_a == 3 && (io_req_bits_addr & ~io_check_env_pmp_0_mask) == ({io_check_env_pmp_0_addr[45:10],12'b0} & ~io_check_env_pmp_0_mask)) && io_check_env_pmp_0_cfg_r == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 地址命中首项几何范围，并满足 debug 区域额外匹配门控；首项没有更低编号优先项。4 KiB 粒度下 compare_addr={addr[45:10],12'b0}，NAPOT 用 mask 忽略区域低位。本行只覆盖匹配输入及配置字段，不等于最终拒绝：M 模式解锁绕过、PMP/PMA 合并及命令读写属性仍参与最终结果。 |
| PMPC-PMP0-NAPOT-R1 | 地址命中首项 pmp NAPOT 范围，配置 r=1 | `!reset && (io_req_valid && (io_req_bits_addr < 48'h38020000 \|\| io_req_bits_addr > 48'h38020fff \|\| io_check_env_debug) && (io_check_env_pmp_0_cfg_a == 3 && (io_req_bits_addr & ~io_check_env_pmp_0_mask) == ({io_check_env_pmp_0_addr[45:10],12'b0} & ~io_check_env_pmp_0_mask)) && io_check_env_pmp_0_cfg_r == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 地址命中首项几何范围，并满足 debug 区域额外匹配门控；首项没有更低编号优先项。4 KiB 粒度下 compare_addr={addr[45:10],12'b0}，NAPOT 用 mask 忽略区域低位。本行只覆盖匹配输入及配置字段，不等于最终拒绝：M 模式解锁绕过、PMP/PMA 合并及命令读写属性仍参与最终结果。 |
| PMPC-PMP0-NAPOT-W0 | 地址命中首项 pmp NAPOT 范围，配置 w=0 | `!reset && (io_req_valid && (io_req_bits_addr < 48'h38020000 \|\| io_req_bits_addr > 48'h38020fff \|\| io_check_env_debug) && (io_check_env_pmp_0_cfg_a == 3 && (io_req_bits_addr & ~io_check_env_pmp_0_mask) == ({io_check_env_pmp_0_addr[45:10],12'b0} & ~io_check_env_pmp_0_mask)) && io_check_env_pmp_0_cfg_w == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 地址命中首项几何范围，并满足 debug 区域额外匹配门控；首项没有更低编号优先项。4 KiB 粒度下 compare_addr={addr[45:10],12'b0}，NAPOT 用 mask 忽略区域低位。本行只覆盖匹配输入及配置字段，不等于最终拒绝：M 模式解锁绕过、PMP/PMA 合并及命令读写属性仍参与最终结果。 |
| PMPC-PMP0-NAPOT-W1 | 地址命中首项 pmp NAPOT 范围，配置 w=1 | `!reset && (io_req_valid && (io_req_bits_addr < 48'h38020000 \|\| io_req_bits_addr > 48'h38020fff \|\| io_check_env_debug) && (io_check_env_pmp_0_cfg_a == 3 && (io_req_bits_addr & ~io_check_env_pmp_0_mask) == ({io_check_env_pmp_0_addr[45:10],12'b0} & ~io_check_env_pmp_0_mask)) && io_check_env_pmp_0_cfg_w == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 地址命中首项几何范围，并满足 debug 区域额外匹配门控；首项没有更低编号优先项。4 KiB 粒度下 compare_addr={addr[45:10],12'b0}，NAPOT 用 mask 忽略区域低位。本行只覆盖匹配输入及配置字段，不等于最终拒绝：M 模式解锁绕过、PMP/PMA 合并及命令读写属性仍参与最终结果。 |
| PMPC-PMP0-NAPOT-X0 | 地址命中首项 pmp NAPOT 范围，配置 x=0 | `!reset && (io_req_valid && (io_req_bits_addr < 48'h38020000 \|\| io_req_bits_addr > 48'h38020fff \|\| io_check_env_debug) && (io_check_env_pmp_0_cfg_a == 3 && (io_req_bits_addr & ~io_check_env_pmp_0_mask) == ({io_check_env_pmp_0_addr[45:10],12'b0} & ~io_check_env_pmp_0_mask)) && io_check_env_pmp_0_cfg_x == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 地址命中首项几何范围，并满足 debug 区域额外匹配门控；首项没有更低编号优先项。4 KiB 粒度下 compare_addr={addr[45:10],12'b0}，NAPOT 用 mask 忽略区域低位。本行只覆盖匹配输入及配置字段，不等于最终拒绝：M 模式解锁绕过、PMP/PMA 合并及命令读写属性仍参与最终结果。 |
| PMPC-PMP0-NAPOT-X1 | 地址命中首项 pmp NAPOT 范围，配置 x=1 | `!reset && (io_req_valid && (io_req_bits_addr < 48'h38020000 \|\| io_req_bits_addr > 48'h38020fff \|\| io_check_env_debug) && (io_check_env_pmp_0_cfg_a == 3 && (io_req_bits_addr & ~io_check_env_pmp_0_mask) == ({io_check_env_pmp_0_addr[45:10],12'b0} & ~io_check_env_pmp_0_mask)) && io_check_env_pmp_0_cfg_x == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 地址命中首项几何范围，并满足 debug 区域额外匹配门控；首项没有更低编号优先项。4 KiB 粒度下 compare_addr={addr[45:10],12'b0}，NAPOT 用 mask 忽略区域低位。本行只覆盖匹配输入及配置字段，不等于最终拒绝：M 模式解锁绕过、PMP/PMA 合并及命令读写属性仍参与最终结果。 |
| PMPC-PMA0-TOR-R0 | 地址命中首项 pma TOR 范围，配置 r=0 | `!reset && (io_req_valid && (io_req_bits_addr < 48'h38020000 \|\| io_req_bits_addr > 48'h38020fff \|\| io_check_env_debug) && (io_check_env_pma_0_cfg_a == 1 && io_req_bits_addr < {io_check_env_pma_0_addr[45:10],12'b0}) && io_check_env_pma_0_cfg_r == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 地址命中首项几何范围，并满足 debug 区域额外匹配门控；首项没有更低编号优先项。4 KiB 粒度下 compare_addr={addr[45:10],12'b0}，NAPOT 用 mask 忽略区域低位。本行只覆盖匹配输入及配置字段，不等于最终拒绝：M 模式解锁绕过、PMP/PMA 合并及命令读写属性仍参与最终结果。 |
| PMPC-PMA0-TOR-R1 | 地址命中首项 pma TOR 范围，配置 r=1 | `!reset && (io_req_valid && (io_req_bits_addr < 48'h38020000 \|\| io_req_bits_addr > 48'h38020fff \|\| io_check_env_debug) && (io_check_env_pma_0_cfg_a == 1 && io_req_bits_addr < {io_check_env_pma_0_addr[45:10],12'b0}) && io_check_env_pma_0_cfg_r == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 地址命中首项几何范围，并满足 debug 区域额外匹配门控；首项没有更低编号优先项。4 KiB 粒度下 compare_addr={addr[45:10],12'b0}，NAPOT 用 mask 忽略区域低位。本行只覆盖匹配输入及配置字段，不等于最终拒绝：M 模式解锁绕过、PMP/PMA 合并及命令读写属性仍参与最终结果。 |
| PMPC-PMA0-TOR-W0 | 地址命中首项 pma TOR 范围，配置 w=0 | `!reset && (io_req_valid && (io_req_bits_addr < 48'h38020000 \|\| io_req_bits_addr > 48'h38020fff \|\| io_check_env_debug) && (io_check_env_pma_0_cfg_a == 1 && io_req_bits_addr < {io_check_env_pma_0_addr[45:10],12'b0}) && io_check_env_pma_0_cfg_w == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 地址命中首项几何范围，并满足 debug 区域额外匹配门控；首项没有更低编号优先项。4 KiB 粒度下 compare_addr={addr[45:10],12'b0}，NAPOT 用 mask 忽略区域低位。本行只覆盖匹配输入及配置字段，不等于最终拒绝：M 模式解锁绕过、PMP/PMA 合并及命令读写属性仍参与最终结果。 |
| PMPC-PMA0-TOR-W1 | 地址命中首项 pma TOR 范围，配置 w=1 | `!reset && (io_req_valid && (io_req_bits_addr < 48'h38020000 \|\| io_req_bits_addr > 48'h38020fff \|\| io_check_env_debug) && (io_check_env_pma_0_cfg_a == 1 && io_req_bits_addr < {io_check_env_pma_0_addr[45:10],12'b0}) && io_check_env_pma_0_cfg_w == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 地址命中首项几何范围，并满足 debug 区域额外匹配门控；首项没有更低编号优先项。4 KiB 粒度下 compare_addr={addr[45:10],12'b0}，NAPOT 用 mask 忽略区域低位。本行只覆盖匹配输入及配置字段，不等于最终拒绝：M 模式解锁绕过、PMP/PMA 合并及命令读写属性仍参与最终结果。 |
| PMPC-PMA0-TOR-X0 | 地址命中首项 pma TOR 范围，配置 x=0 | `!reset && (io_req_valid && (io_req_bits_addr < 48'h38020000 \|\| io_req_bits_addr > 48'h38020fff \|\| io_check_env_debug) && (io_check_env_pma_0_cfg_a == 1 && io_req_bits_addr < {io_check_env_pma_0_addr[45:10],12'b0}) && io_check_env_pma_0_cfg_x == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 地址命中首项几何范围，并满足 debug 区域额外匹配门控；首项没有更低编号优先项。4 KiB 粒度下 compare_addr={addr[45:10],12'b0}，NAPOT 用 mask 忽略区域低位。本行只覆盖匹配输入及配置字段，不等于最终拒绝：M 模式解锁绕过、PMP/PMA 合并及命令读写属性仍参与最终结果。 |
| PMPC-PMA0-TOR-X1 | 地址命中首项 pma TOR 范围，配置 x=1 | `!reset && (io_req_valid && (io_req_bits_addr < 48'h38020000 \|\| io_req_bits_addr > 48'h38020fff \|\| io_check_env_debug) && (io_check_env_pma_0_cfg_a == 1 && io_req_bits_addr < {io_check_env_pma_0_addr[45:10],12'b0}) && io_check_env_pma_0_cfg_x == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 地址命中首项几何范围，并满足 debug 区域额外匹配门控；首项没有更低编号优先项。4 KiB 粒度下 compare_addr={addr[45:10],12'b0}，NAPOT 用 mask 忽略区域低位。本行只覆盖匹配输入及配置字段，不等于最终拒绝：M 模式解锁绕过、PMP/PMA 合并及命令读写属性仍参与最终结果。 |
| PMPC-PMA0-NAPOT-R0 | 地址命中首项 pma NAPOT 范围，配置 r=0 | `!reset && (io_req_valid && (io_req_bits_addr < 48'h38020000 \|\| io_req_bits_addr > 48'h38020fff \|\| io_check_env_debug) && (io_check_env_pma_0_cfg_a == 3 && (io_req_bits_addr & ~io_check_env_pma_0_mask) == ({io_check_env_pma_0_addr[45:10],12'b0} & ~io_check_env_pma_0_mask)) && io_check_env_pma_0_cfg_r == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 地址命中首项几何范围，并满足 debug 区域额外匹配门控；首项没有更低编号优先项。4 KiB 粒度下 compare_addr={addr[45:10],12'b0}，NAPOT 用 mask 忽略区域低位。本行只覆盖匹配输入及配置字段，不等于最终拒绝：M 模式解锁绕过、PMP/PMA 合并及命令读写属性仍参与最终结果。 |
| PMPC-PMA0-NAPOT-R1 | 地址命中首项 pma NAPOT 范围，配置 r=1 | `!reset && (io_req_valid && (io_req_bits_addr < 48'h38020000 \|\| io_req_bits_addr > 48'h38020fff \|\| io_check_env_debug) && (io_check_env_pma_0_cfg_a == 3 && (io_req_bits_addr & ~io_check_env_pma_0_mask) == ({io_check_env_pma_0_addr[45:10],12'b0} & ~io_check_env_pma_0_mask)) && io_check_env_pma_0_cfg_r == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 地址命中首项几何范围，并满足 debug 区域额外匹配门控；首项没有更低编号优先项。4 KiB 粒度下 compare_addr={addr[45:10],12'b0}，NAPOT 用 mask 忽略区域低位。本行只覆盖匹配输入及配置字段，不等于最终拒绝：M 模式解锁绕过、PMP/PMA 合并及命令读写属性仍参与最终结果。 |
| PMPC-PMA0-NAPOT-W0 | 地址命中首项 pma NAPOT 范围，配置 w=0 | `!reset && (io_req_valid && (io_req_bits_addr < 48'h38020000 \|\| io_req_bits_addr > 48'h38020fff \|\| io_check_env_debug) && (io_check_env_pma_0_cfg_a == 3 && (io_req_bits_addr & ~io_check_env_pma_0_mask) == ({io_check_env_pma_0_addr[45:10],12'b0} & ~io_check_env_pma_0_mask)) && io_check_env_pma_0_cfg_w == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 地址命中首项几何范围，并满足 debug 区域额外匹配门控；首项没有更低编号优先项。4 KiB 粒度下 compare_addr={addr[45:10],12'b0}，NAPOT 用 mask 忽略区域低位。本行只覆盖匹配输入及配置字段，不等于最终拒绝：M 模式解锁绕过、PMP/PMA 合并及命令读写属性仍参与最终结果。 |
| PMPC-PMA0-NAPOT-W1 | 地址命中首项 pma NAPOT 范围，配置 w=1 | `!reset && (io_req_valid && (io_req_bits_addr < 48'h38020000 \|\| io_req_bits_addr > 48'h38020fff \|\| io_check_env_debug) && (io_check_env_pma_0_cfg_a == 3 && (io_req_bits_addr & ~io_check_env_pma_0_mask) == ({io_check_env_pma_0_addr[45:10],12'b0} & ~io_check_env_pma_0_mask)) && io_check_env_pma_0_cfg_w == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 地址命中首项几何范围，并满足 debug 区域额外匹配门控；首项没有更低编号优先项。4 KiB 粒度下 compare_addr={addr[45:10],12'b0}，NAPOT 用 mask 忽略区域低位。本行只覆盖匹配输入及配置字段，不等于最终拒绝：M 模式解锁绕过、PMP/PMA 合并及命令读写属性仍参与最终结果。 |
| PMPC-PMA0-NAPOT-X0 | 地址命中首项 pma NAPOT 范围，配置 x=0 | `!reset && (io_req_valid && (io_req_bits_addr < 48'h38020000 \|\| io_req_bits_addr > 48'h38020fff \|\| io_check_env_debug) && (io_check_env_pma_0_cfg_a == 3 && (io_req_bits_addr & ~io_check_env_pma_0_mask) == ({io_check_env_pma_0_addr[45:10],12'b0} & ~io_check_env_pma_0_mask)) && io_check_env_pma_0_cfg_x == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 地址命中首项几何范围，并满足 debug 区域额外匹配门控；首项没有更低编号优先项。4 KiB 粒度下 compare_addr={addr[45:10],12'b0}，NAPOT 用 mask 忽略区域低位。本行只覆盖匹配输入及配置字段，不等于最终拒绝：M 模式解锁绕过、PMP/PMA 合并及命令读写属性仍参与最终结果。 |
| PMPC-PMA0-NAPOT-X1 | 地址命中首项 pma NAPOT 范围，配置 x=1 | `!reset && (io_req_valid && (io_req_bits_addr < 48'h38020000 \|\| io_req_bits_addr > 48'h38020fff \|\| io_check_env_debug) && (io_check_env_pma_0_cfg_a == 3 && (io_req_bits_addr & ~io_check_env_pma_0_mask) == ({io_check_env_pma_0_addr[45:10],12'b0} & ~io_check_env_pma_0_mask)) && io_check_env_pma_0_cfg_x == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 地址命中首项几何范围，并满足 debug 区域额外匹配门控；首项没有更低编号优先项。4 KiB 粒度下 compare_addr={addr[45:10],12'b0}，NAPOT 用 mask 忽略区域低位。本行只覆盖匹配输入及配置字段，不等于最终拒绝：M 模式解锁绕过、PMP/PMA 合并及命令读写属性仍参与最终结果。 |
| PMPC-PMA0-NAPOT-C0 | 地址匹配首项 PMA NAPOT，c=0 | `!reset && (io_req_valid && (io_req_bits_addr < 48'h38020000 \|\| io_req_bits_addr > 48'h38020fff \|\| io_check_env_debug) && io_check_env_pma_0_cfg_a == 3 && (io_req_bits_addr & ~io_check_env_pma_0_mask) == ({io_check_env_pma_0_addr[45:10],12'b0} & ~io_check_env_pma_0_mask) && io_check_env_pma_0_cfg_c == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 地址命中首项几何范围，并满足 debug 区域额外匹配门控；首项没有更低编号优先项。4 KiB 粒度下 compare_addr={addr[45:10],12'b0}，NAPOT 用 mask 忽略区域低位。本行只覆盖匹配输入及配置字段，不等于最终拒绝：M 模式解锁绕过、PMP/PMA 合并及命令读写属性仍参与最终结果。 |
| PMPC-PMA0-NAPOT-C1 | 地址匹配首项 PMA NAPOT，c=1 | `!reset && (io_req_valid && (io_req_bits_addr < 48'h38020000 \|\| io_req_bits_addr > 48'h38020fff \|\| io_check_env_debug) && io_check_env_pma_0_cfg_a == 3 && (io_req_bits_addr & ~io_check_env_pma_0_mask) == ({io_check_env_pma_0_addr[45:10],12'b0} & ~io_check_env_pma_0_mask) && io_check_env_pma_0_cfg_c == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 地址命中首项几何范围，并满足 debug 区域额外匹配门控；首项没有更低编号优先项。4 KiB 粒度下 compare_addr={addr[45:10],12'b0}，NAPOT 用 mask 忽略区域低位。本行只覆盖匹配输入及配置字段，不等于最终拒绝：M 模式解锁绕过、PMP/PMA 合并及命令读写属性仍参与最终结果。 |
| PMPC-PMA0-NAPOT-ATOMIC0 | 地址匹配首项 PMA NAPOT，atomic=0 | `!reset && (io_req_valid && (io_req_bits_addr < 48'h38020000 \|\| io_req_bits_addr > 48'h38020fff \|\| io_check_env_debug) && io_check_env_pma_0_cfg_a == 3 && (io_req_bits_addr & ~io_check_env_pma_0_mask) == ({io_check_env_pma_0_addr[45:10],12'b0} & ~io_check_env_pma_0_mask) && io_check_env_pma_0_cfg_atomic == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 地址命中首项几何范围，并满足 debug 区域额外匹配门控；首项没有更低编号优先项。4 KiB 粒度下 compare_addr={addr[45:10],12'b0}，NAPOT 用 mask 忽略区域低位。本行只覆盖匹配输入及配置字段，不等于最终拒绝：M 模式解锁绕过、PMP/PMA 合并及命令读写属性仍参与最终结果。 |
| PMPC-PMA0-NAPOT-ATOMIC1 | 地址匹配首项 PMA NAPOT，atomic=1 | `!reset && (io_req_valid && (io_req_bits_addr < 48'h38020000 \|\| io_req_bits_addr > 48'h38020fff \|\| io_check_env_debug) && io_check_env_pma_0_cfg_a == 3 && (io_req_bits_addr & ~io_check_env_pma_0_mask) == ({io_check_env_pma_0_addr[45:10],12'b0} & ~io_check_env_pma_0_mask) && io_check_env_pma_0_cfg_atomic == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 地址命中首项几何范围，并满足 debug 区域额外匹配门控；首项没有更低编号优先项。4 KiB 粒度下 compare_addr={addr[45:10],12'b0}，NAPOT 用 mask 忽略区域低位。本行只覆盖匹配输入及配置字段，不等于最终拒绝：M 模式解锁绕过、PMP/PMA 合并及命令读写属性仍参与最终结果。 |

## 全部实际端口核对

本表来自生成模块头；字段存在不代表该实例所有可能取值都可达。功能条件只使用上表明确有效的 payload。

### PMPChecker_12

| 真实 Verilog 端口 | 方向 | 位宽 |
|---|---|---|
| `clock` | input | `1` |
| `reset` | input | `1` |
| `io_check_env_mode` | input | `[1:0]` |
| `io_check_env_debug` | input | `1` |
| `io_check_env_pmp_0_cfg_l` | input | `1` |
| `io_check_env_pmp_0_cfg_a` | input | `[1:0]` |
| `io_check_env_pmp_0_cfg_x` | input | `1` |
| `io_check_env_pmp_0_cfg_w` | input | `1` |
| `io_check_env_pmp_0_cfg_r` | input | `1` |
| `io_check_env_pmp_0_addr` | input | `[45:0]` |
| `io_check_env_pmp_0_mask` | input | `[47:0]` |
| `io_check_env_pmp_1_cfg_l` | input | `1` |
| `io_check_env_pmp_1_cfg_a` | input | `[1:0]` |
| `io_check_env_pmp_1_cfg_x` | input | `1` |
| `io_check_env_pmp_1_cfg_w` | input | `1` |
| `io_check_env_pmp_1_cfg_r` | input | `1` |
| `io_check_env_pmp_1_addr` | input | `[45:0]` |
| `io_check_env_pmp_1_mask` | input | `[47:0]` |
| `io_check_env_pmp_2_cfg_l` | input | `1` |
| `io_check_env_pmp_2_cfg_a` | input | `[1:0]` |
| `io_check_env_pmp_2_cfg_x` | input | `1` |
| `io_check_env_pmp_2_cfg_w` | input | `1` |
| `io_check_env_pmp_2_cfg_r` | input | `1` |
| `io_check_env_pmp_2_addr` | input | `[45:0]` |
| `io_check_env_pmp_2_mask` | input | `[47:0]` |
| `io_check_env_pmp_3_cfg_l` | input | `1` |
| `io_check_env_pmp_3_cfg_a` | input | `[1:0]` |
| `io_check_env_pmp_3_cfg_x` | input | `1` |
| `io_check_env_pmp_3_cfg_w` | input | `1` |
| `io_check_env_pmp_3_cfg_r` | input | `1` |
| `io_check_env_pmp_3_addr` | input | `[45:0]` |
| `io_check_env_pmp_3_mask` | input | `[47:0]` |
| `io_check_env_pmp_4_cfg_l` | input | `1` |
| `io_check_env_pmp_4_cfg_a` | input | `[1:0]` |
| `io_check_env_pmp_4_cfg_x` | input | `1` |
| `io_check_env_pmp_4_cfg_w` | input | `1` |
| `io_check_env_pmp_4_cfg_r` | input | `1` |
| `io_check_env_pmp_4_addr` | input | `[45:0]` |
| `io_check_env_pmp_4_mask` | input | `[47:0]` |
| `io_check_env_pmp_5_cfg_l` | input | `1` |
| `io_check_env_pmp_5_cfg_a` | input | `[1:0]` |
| `io_check_env_pmp_5_cfg_x` | input | `1` |
| `io_check_env_pmp_5_cfg_w` | input | `1` |
| `io_check_env_pmp_5_cfg_r` | input | `1` |
| `io_check_env_pmp_5_addr` | input | `[45:0]` |
| `io_check_env_pmp_5_mask` | input | `[47:0]` |
| `io_check_env_pmp_6_cfg_l` | input | `1` |
| `io_check_env_pmp_6_cfg_a` | input | `[1:0]` |
| `io_check_env_pmp_6_cfg_x` | input | `1` |
| `io_check_env_pmp_6_cfg_w` | input | `1` |
| `io_check_env_pmp_6_cfg_r` | input | `1` |
| `io_check_env_pmp_6_addr` | input | `[45:0]` |
| `io_check_env_pmp_6_mask` | input | `[47:0]` |
| `io_check_env_pmp_7_cfg_l` | input | `1` |
| `io_check_env_pmp_7_cfg_a` | input | `[1:0]` |
| `io_check_env_pmp_7_cfg_x` | input | `1` |
| `io_check_env_pmp_7_cfg_w` | input | `1` |
| `io_check_env_pmp_7_cfg_r` | input | `1` |
| `io_check_env_pmp_7_addr` | input | `[45:0]` |
| `io_check_env_pmp_7_mask` | input | `[47:0]` |
| `io_check_env_pmp_8_cfg_l` | input | `1` |
| `io_check_env_pmp_8_cfg_a` | input | `[1:0]` |
| `io_check_env_pmp_8_cfg_x` | input | `1` |
| `io_check_env_pmp_8_cfg_w` | input | `1` |
| `io_check_env_pmp_8_cfg_r` | input | `1` |
| `io_check_env_pmp_8_addr` | input | `[45:0]` |
| `io_check_env_pmp_8_mask` | input | `[47:0]` |
| `io_check_env_pmp_9_cfg_l` | input | `1` |
| `io_check_env_pmp_9_cfg_a` | input | `[1:0]` |
| `io_check_env_pmp_9_cfg_x` | input | `1` |
| `io_check_env_pmp_9_cfg_w` | input | `1` |
| `io_check_env_pmp_9_cfg_r` | input | `1` |
| `io_check_env_pmp_9_addr` | input | `[45:0]` |
| `io_check_env_pmp_9_mask` | input | `[47:0]` |
| `io_check_env_pmp_10_cfg_l` | input | `1` |
| `io_check_env_pmp_10_cfg_a` | input | `[1:0]` |
| `io_check_env_pmp_10_cfg_x` | input | `1` |
| `io_check_env_pmp_10_cfg_w` | input | `1` |
| `io_check_env_pmp_10_cfg_r` | input | `1` |
| `io_check_env_pmp_10_addr` | input | `[45:0]` |
| `io_check_env_pmp_10_mask` | input | `[47:0]` |
| `io_check_env_pmp_11_cfg_l` | input | `1` |
| `io_check_env_pmp_11_cfg_a` | input | `[1:0]` |
| `io_check_env_pmp_11_cfg_x` | input | `1` |
| `io_check_env_pmp_11_cfg_w` | input | `1` |
| `io_check_env_pmp_11_cfg_r` | input | `1` |
| `io_check_env_pmp_11_addr` | input | `[45:0]` |
| `io_check_env_pmp_11_mask` | input | `[47:0]` |
| `io_check_env_pmp_12_cfg_l` | input | `1` |
| `io_check_env_pmp_12_cfg_a` | input | `[1:0]` |
| `io_check_env_pmp_12_cfg_x` | input | `1` |
| `io_check_env_pmp_12_cfg_w` | input | `1` |
| `io_check_env_pmp_12_cfg_r` | input | `1` |
| `io_check_env_pmp_12_addr` | input | `[45:0]` |
| `io_check_env_pmp_12_mask` | input | `[47:0]` |
| `io_check_env_pmp_13_cfg_l` | input | `1` |
| `io_check_env_pmp_13_cfg_a` | input | `[1:0]` |
| `io_check_env_pmp_13_cfg_x` | input | `1` |
| `io_check_env_pmp_13_cfg_w` | input | `1` |
| `io_check_env_pmp_13_cfg_r` | input | `1` |
| `io_check_env_pmp_13_addr` | input | `[45:0]` |
| `io_check_env_pmp_13_mask` | input | `[47:0]` |
| `io_check_env_pmp_14_cfg_l` | input | `1` |
| `io_check_env_pmp_14_cfg_a` | input | `[1:0]` |
| `io_check_env_pmp_14_cfg_x` | input | `1` |
| `io_check_env_pmp_14_cfg_w` | input | `1` |
| `io_check_env_pmp_14_cfg_r` | input | `1` |
| `io_check_env_pmp_14_addr` | input | `[45:0]` |
| `io_check_env_pmp_14_mask` | input | `[47:0]` |
| `io_check_env_pmp_15_cfg_l` | input | `1` |
| `io_check_env_pmp_15_cfg_a` | input | `[1:0]` |
| `io_check_env_pmp_15_cfg_x` | input | `1` |
| `io_check_env_pmp_15_cfg_w` | input | `1` |
| `io_check_env_pmp_15_cfg_r` | input | `1` |
| `io_check_env_pmp_15_addr` | input | `[45:0]` |
| `io_check_env_pmp_15_mask` | input | `[47:0]` |
| `io_check_env_pmp_16_cfg_l` | input | `1` |
| `io_check_env_pmp_16_cfg_a` | input | `[1:0]` |
| `io_check_env_pmp_16_cfg_x` | input | `1` |
| `io_check_env_pmp_16_cfg_w` | input | `1` |
| `io_check_env_pmp_16_cfg_r` | input | `1` |
| `io_check_env_pmp_16_addr` | input | `[45:0]` |
| `io_check_env_pmp_16_mask` | input | `[47:0]` |
| `io_check_env_pmp_17_cfg_l` | input | `1` |
| `io_check_env_pmp_17_cfg_a` | input | `[1:0]` |
| `io_check_env_pmp_17_cfg_x` | input | `1` |
| `io_check_env_pmp_17_cfg_w` | input | `1` |
| `io_check_env_pmp_17_cfg_r` | input | `1` |
| `io_check_env_pmp_17_addr` | input | `[45:0]` |
| `io_check_env_pmp_17_mask` | input | `[47:0]` |
| `io_check_env_pmp_18_cfg_l` | input | `1` |
| `io_check_env_pmp_18_cfg_a` | input | `[1:0]` |
| `io_check_env_pmp_18_cfg_x` | input | `1` |
| `io_check_env_pmp_18_cfg_w` | input | `1` |
| `io_check_env_pmp_18_cfg_r` | input | `1` |
| `io_check_env_pmp_18_addr` | input | `[45:0]` |
| `io_check_env_pmp_18_mask` | input | `[47:0]` |
| `io_check_env_pmp_19_cfg_l` | input | `1` |
| `io_check_env_pmp_19_cfg_a` | input | `[1:0]` |
| `io_check_env_pmp_19_cfg_x` | input | `1` |
| `io_check_env_pmp_19_cfg_w` | input | `1` |
| `io_check_env_pmp_19_cfg_r` | input | `1` |
| `io_check_env_pmp_19_addr` | input | `[45:0]` |
| `io_check_env_pmp_19_mask` | input | `[47:0]` |
| `io_check_env_pmp_20_cfg_l` | input | `1` |
| `io_check_env_pmp_20_cfg_a` | input | `[1:0]` |
| `io_check_env_pmp_20_cfg_x` | input | `1` |
| `io_check_env_pmp_20_cfg_w` | input | `1` |
| `io_check_env_pmp_20_cfg_r` | input | `1` |
| `io_check_env_pmp_20_addr` | input | `[45:0]` |
| `io_check_env_pmp_20_mask` | input | `[47:0]` |
| `io_check_env_pmp_21_cfg_l` | input | `1` |
| `io_check_env_pmp_21_cfg_a` | input | `[1:0]` |
| `io_check_env_pmp_21_cfg_x` | input | `1` |
| `io_check_env_pmp_21_cfg_w` | input | `1` |
| `io_check_env_pmp_21_cfg_r` | input | `1` |
| `io_check_env_pmp_21_addr` | input | `[45:0]` |
| `io_check_env_pmp_21_mask` | input | `[47:0]` |
| `io_check_env_pmp_22_cfg_l` | input | `1` |
| `io_check_env_pmp_22_cfg_a` | input | `[1:0]` |
| `io_check_env_pmp_22_cfg_x` | input | `1` |
| `io_check_env_pmp_22_cfg_w` | input | `1` |
| `io_check_env_pmp_22_cfg_r` | input | `1` |
| `io_check_env_pmp_22_addr` | input | `[45:0]` |
| `io_check_env_pmp_22_mask` | input | `[47:0]` |
| `io_check_env_pmp_23_cfg_l` | input | `1` |
| `io_check_env_pmp_23_cfg_a` | input | `[1:0]` |
| `io_check_env_pmp_23_cfg_x` | input | `1` |
| `io_check_env_pmp_23_cfg_w` | input | `1` |
| `io_check_env_pmp_23_cfg_r` | input | `1` |
| `io_check_env_pmp_23_addr` | input | `[45:0]` |
| `io_check_env_pmp_23_mask` | input | `[47:0]` |
| `io_check_env_pmp_24_cfg_l` | input | `1` |
| `io_check_env_pmp_24_cfg_a` | input | `[1:0]` |
| `io_check_env_pmp_24_cfg_x` | input | `1` |
| `io_check_env_pmp_24_cfg_w` | input | `1` |
| `io_check_env_pmp_24_cfg_r` | input | `1` |
| `io_check_env_pmp_24_addr` | input | `[45:0]` |
| `io_check_env_pmp_24_mask` | input | `[47:0]` |
| `io_check_env_pmp_25_cfg_l` | input | `1` |
| `io_check_env_pmp_25_cfg_a` | input | `[1:0]` |
| `io_check_env_pmp_25_cfg_x` | input | `1` |
| `io_check_env_pmp_25_cfg_w` | input | `1` |
| `io_check_env_pmp_25_cfg_r` | input | `1` |
| `io_check_env_pmp_25_addr` | input | `[45:0]` |
| `io_check_env_pmp_25_mask` | input | `[47:0]` |
| `io_check_env_pmp_26_cfg_l` | input | `1` |
| `io_check_env_pmp_26_cfg_a` | input | `[1:0]` |
| `io_check_env_pmp_26_cfg_x` | input | `1` |
| `io_check_env_pmp_26_cfg_w` | input | `1` |
| `io_check_env_pmp_26_cfg_r` | input | `1` |
| `io_check_env_pmp_26_addr` | input | `[45:0]` |
| `io_check_env_pmp_26_mask` | input | `[47:0]` |
| `io_check_env_pmp_27_cfg_l` | input | `1` |
| `io_check_env_pmp_27_cfg_a` | input | `[1:0]` |
| `io_check_env_pmp_27_cfg_x` | input | `1` |
| `io_check_env_pmp_27_cfg_w` | input | `1` |
| `io_check_env_pmp_27_cfg_r` | input | `1` |
| `io_check_env_pmp_27_addr` | input | `[45:0]` |
| `io_check_env_pmp_27_mask` | input | `[47:0]` |
| `io_check_env_pmp_28_cfg_l` | input | `1` |
| `io_check_env_pmp_28_cfg_a` | input | `[1:0]` |
| `io_check_env_pmp_28_cfg_x` | input | `1` |
| `io_check_env_pmp_28_cfg_w` | input | `1` |
| `io_check_env_pmp_28_cfg_r` | input | `1` |
| `io_check_env_pmp_28_addr` | input | `[45:0]` |
| `io_check_env_pmp_28_mask` | input | `[47:0]` |
| `io_check_env_pmp_29_cfg_l` | input | `1` |
| `io_check_env_pmp_29_cfg_a` | input | `[1:0]` |
| `io_check_env_pmp_29_cfg_x` | input | `1` |
| `io_check_env_pmp_29_cfg_w` | input | `1` |
| `io_check_env_pmp_29_cfg_r` | input | `1` |
| `io_check_env_pmp_29_addr` | input | `[45:0]` |
| `io_check_env_pmp_29_mask` | input | `[47:0]` |
| `io_check_env_pmp_30_cfg_l` | input | `1` |
| `io_check_env_pmp_30_cfg_a` | input | `[1:0]` |
| `io_check_env_pmp_30_cfg_x` | input | `1` |
| `io_check_env_pmp_30_cfg_w` | input | `1` |
| `io_check_env_pmp_30_cfg_r` | input | `1` |
| `io_check_env_pmp_30_addr` | input | `[45:0]` |
| `io_check_env_pmp_30_mask` | input | `[47:0]` |
| `io_check_env_pmp_31_cfg_l` | input | `1` |
| `io_check_env_pmp_31_cfg_a` | input | `[1:0]` |
| `io_check_env_pmp_31_cfg_x` | input | `1` |
| `io_check_env_pmp_31_cfg_w` | input | `1` |
| `io_check_env_pmp_31_cfg_r` | input | `1` |
| `io_check_env_pmp_31_addr` | input | `[45:0]` |
| `io_check_env_pmp_31_mask` | input | `[47:0]` |
| `io_check_env_pma_0_cfg_c` | input | `1` |
| `io_check_env_pma_0_cfg_atomic` | input | `1` |
| `io_check_env_pma_0_cfg_a` | input | `[1:0]` |
| `io_check_env_pma_0_cfg_x` | input | `1` |
| `io_check_env_pma_0_cfg_w` | input | `1` |
| `io_check_env_pma_0_cfg_r` | input | `1` |
| `io_check_env_pma_0_addr` | input | `[45:0]` |
| `io_check_env_pma_0_mask` | input | `[47:0]` |
| `io_check_env_pma_1_cfg_c` | input | `1` |
| `io_check_env_pma_1_cfg_atomic` | input | `1` |
| `io_check_env_pma_1_cfg_a` | input | `[1:0]` |
| `io_check_env_pma_1_cfg_x` | input | `1` |
| `io_check_env_pma_1_cfg_w` | input | `1` |
| `io_check_env_pma_1_cfg_r` | input | `1` |
| `io_check_env_pma_1_addr` | input | `[45:0]` |
| `io_check_env_pma_1_mask` | input | `[47:0]` |
| `io_check_env_pma_2_cfg_c` | input | `1` |
| `io_check_env_pma_2_cfg_atomic` | input | `1` |
| `io_check_env_pma_2_cfg_a` | input | `[1:0]` |
| `io_check_env_pma_2_cfg_x` | input | `1` |
| `io_check_env_pma_2_cfg_w` | input | `1` |
| `io_check_env_pma_2_cfg_r` | input | `1` |
| `io_check_env_pma_2_addr` | input | `[45:0]` |
| `io_check_env_pma_2_mask` | input | `[47:0]` |
| `io_check_env_pma_3_cfg_c` | input | `1` |
| `io_check_env_pma_3_cfg_atomic` | input | `1` |
| `io_check_env_pma_3_cfg_a` | input | `[1:0]` |
| `io_check_env_pma_3_cfg_x` | input | `1` |
| `io_check_env_pma_3_cfg_w` | input | `1` |
| `io_check_env_pma_3_cfg_r` | input | `1` |
| `io_check_env_pma_3_addr` | input | `[45:0]` |
| `io_check_env_pma_3_mask` | input | `[47:0]` |
| `io_check_env_pma_4_cfg_c` | input | `1` |
| `io_check_env_pma_4_cfg_atomic` | input | `1` |
| `io_check_env_pma_4_cfg_a` | input | `[1:0]` |
| `io_check_env_pma_4_cfg_x` | input | `1` |
| `io_check_env_pma_4_cfg_w` | input | `1` |
| `io_check_env_pma_4_cfg_r` | input | `1` |
| `io_check_env_pma_4_addr` | input | `[45:0]` |
| `io_check_env_pma_4_mask` | input | `[47:0]` |
| `io_check_env_pma_5_cfg_c` | input | `1` |
| `io_check_env_pma_5_cfg_atomic` | input | `1` |
| `io_check_env_pma_5_cfg_a` | input | `[1:0]` |
| `io_check_env_pma_5_cfg_x` | input | `1` |
| `io_check_env_pma_5_cfg_w` | input | `1` |
| `io_check_env_pma_5_cfg_r` | input | `1` |
| `io_check_env_pma_5_addr` | input | `[45:0]` |
| `io_check_env_pma_5_mask` | input | `[47:0]` |
| `io_check_env_pma_6_cfg_c` | input | `1` |
| `io_check_env_pma_6_cfg_atomic` | input | `1` |
| `io_check_env_pma_6_cfg_a` | input | `[1:0]` |
| `io_check_env_pma_6_cfg_x` | input | `1` |
| `io_check_env_pma_6_cfg_w` | input | `1` |
| `io_check_env_pma_6_cfg_r` | input | `1` |
| `io_check_env_pma_6_addr` | input | `[45:0]` |
| `io_check_env_pma_6_mask` | input | `[47:0]` |
| `io_check_env_pma_7_cfg_c` | input | `1` |
| `io_check_env_pma_7_cfg_atomic` | input | `1` |
| `io_check_env_pma_7_cfg_a` | input | `[1:0]` |
| `io_check_env_pma_7_cfg_x` | input | `1` |
| `io_check_env_pma_7_cfg_w` | input | `1` |
| `io_check_env_pma_7_cfg_r` | input | `1` |
| `io_check_env_pma_7_addr` | input | `[45:0]` |
| `io_check_env_pma_7_mask` | input | `[47:0]` |
| `io_check_env_pma_8_cfg_c` | input | `1` |
| `io_check_env_pma_8_cfg_atomic` | input | `1` |
| `io_check_env_pma_8_cfg_a` | input | `[1:0]` |
| `io_check_env_pma_8_cfg_x` | input | `1` |
| `io_check_env_pma_8_cfg_w` | input | `1` |
| `io_check_env_pma_8_cfg_r` | input | `1` |
| `io_check_env_pma_8_addr` | input | `[45:0]` |
| `io_check_env_pma_8_mask` | input | `[47:0]` |
| `io_check_env_pma_9_cfg_c` | input | `1` |
| `io_check_env_pma_9_cfg_atomic` | input | `1` |
| `io_check_env_pma_9_cfg_a` | input | `[1:0]` |
| `io_check_env_pma_9_cfg_x` | input | `1` |
| `io_check_env_pma_9_cfg_w` | input | `1` |
| `io_check_env_pma_9_cfg_r` | input | `1` |
| `io_check_env_pma_9_addr` | input | `[45:0]` |
| `io_check_env_pma_9_mask` | input | `[47:0]` |
| `io_check_env_pma_10_cfg_c` | input | `1` |
| `io_check_env_pma_10_cfg_atomic` | input | `1` |
| `io_check_env_pma_10_cfg_a` | input | `[1:0]` |
| `io_check_env_pma_10_cfg_x` | input | `1` |
| `io_check_env_pma_10_cfg_w` | input | `1` |
| `io_check_env_pma_10_cfg_r` | input | `1` |
| `io_check_env_pma_10_addr` | input | `[45:0]` |
| `io_check_env_pma_10_mask` | input | `[47:0]` |
| `io_check_env_pma_11_cfg_c` | input | `1` |
| `io_check_env_pma_11_cfg_atomic` | input | `1` |
| `io_check_env_pma_11_cfg_a` | input | `[1:0]` |
| `io_check_env_pma_11_cfg_x` | input | `1` |
| `io_check_env_pma_11_cfg_w` | input | `1` |
| `io_check_env_pma_11_cfg_r` | input | `1` |
| `io_check_env_pma_11_addr` | input | `[45:0]` |
| `io_check_env_pma_11_mask` | input | `[47:0]` |
| `io_check_env_pma_12_cfg_c` | input | `1` |
| `io_check_env_pma_12_cfg_atomic` | input | `1` |
| `io_check_env_pma_12_cfg_a` | input | `[1:0]` |
| `io_check_env_pma_12_cfg_x` | input | `1` |
| `io_check_env_pma_12_cfg_w` | input | `1` |
| `io_check_env_pma_12_cfg_r` | input | `1` |
| `io_check_env_pma_12_addr` | input | `[45:0]` |
| `io_check_env_pma_12_mask` | input | `[47:0]` |
| `io_check_env_pma_13_cfg_c` | input | `1` |
| `io_check_env_pma_13_cfg_atomic` | input | `1` |
| `io_check_env_pma_13_cfg_a` | input | `[1:0]` |
| `io_check_env_pma_13_cfg_x` | input | `1` |
| `io_check_env_pma_13_cfg_w` | input | `1` |
| `io_check_env_pma_13_cfg_r` | input | `1` |
| `io_check_env_pma_13_addr` | input | `[45:0]` |
| `io_check_env_pma_13_mask` | input | `[47:0]` |
| `io_check_env_pma_14_cfg_c` | input | `1` |
| `io_check_env_pma_14_cfg_atomic` | input | `1` |
| `io_check_env_pma_14_cfg_a` | input | `[1:0]` |
| `io_check_env_pma_14_cfg_x` | input | `1` |
| `io_check_env_pma_14_cfg_w` | input | `1` |
| `io_check_env_pma_14_cfg_r` | input | `1` |
| `io_check_env_pma_14_addr` | input | `[45:0]` |
| `io_check_env_pma_14_mask` | input | `[47:0]` |
| `io_check_env_pma_15_cfg_c` | input | `1` |
| `io_check_env_pma_15_cfg_atomic` | input | `1` |
| `io_check_env_pma_15_cfg_a` | input | `[1:0]` |
| `io_check_env_pma_15_cfg_x` | input | `1` |
| `io_check_env_pma_15_cfg_w` | input | `1` |
| `io_check_env_pma_15_cfg_r` | input | `1` |
| `io_check_env_pma_15_addr` | input | `[45:0]` |
| `io_check_env_pma_15_mask` | input | `[47:0]` |
| `io_check_env_pma_16_cfg_c` | input | `1` |
| `io_check_env_pma_16_cfg_atomic` | input | `1` |
| `io_check_env_pma_16_cfg_a` | input | `[1:0]` |
| `io_check_env_pma_16_cfg_x` | input | `1` |
| `io_check_env_pma_16_cfg_w` | input | `1` |
| `io_check_env_pma_16_cfg_r` | input | `1` |
| `io_check_env_pma_16_addr` | input | `[45:0]` |
| `io_check_env_pma_16_mask` | input | `[47:0]` |
| `io_check_env_pma_17_cfg_c` | input | `1` |
| `io_check_env_pma_17_cfg_atomic` | input | `1` |
| `io_check_env_pma_17_cfg_a` | input | `[1:0]` |
| `io_check_env_pma_17_cfg_x` | input | `1` |
| `io_check_env_pma_17_cfg_w` | input | `1` |
| `io_check_env_pma_17_cfg_r` | input | `1` |
| `io_check_env_pma_17_addr` | input | `[45:0]` |
| `io_check_env_pma_17_mask` | input | `[47:0]` |
| `io_check_env_pma_18_cfg_c` | input | `1` |
| `io_check_env_pma_18_cfg_atomic` | input | `1` |
| `io_check_env_pma_18_cfg_a` | input | `[1:0]` |
| `io_check_env_pma_18_cfg_x` | input | `1` |
| `io_check_env_pma_18_cfg_w` | input | `1` |
| `io_check_env_pma_18_cfg_r` | input | `1` |
| `io_check_env_pma_18_addr` | input | `[45:0]` |
| `io_check_env_pma_18_mask` | input | `[47:0]` |
| `io_check_env_pma_19_cfg_c` | input | `1` |
| `io_check_env_pma_19_cfg_atomic` | input | `1` |
| `io_check_env_pma_19_cfg_a` | input | `[1:0]` |
| `io_check_env_pma_19_cfg_x` | input | `1` |
| `io_check_env_pma_19_cfg_w` | input | `1` |
| `io_check_env_pma_19_cfg_r` | input | `1` |
| `io_check_env_pma_19_addr` | input | `[45:0]` |
| `io_check_env_pma_19_mask` | input | `[47:0]` |
| `io_check_env_pma_20_cfg_c` | input | `1` |
| `io_check_env_pma_20_cfg_atomic` | input | `1` |
| `io_check_env_pma_20_cfg_a` | input | `[1:0]` |
| `io_check_env_pma_20_cfg_x` | input | `1` |
| `io_check_env_pma_20_cfg_w` | input | `1` |
| `io_check_env_pma_20_cfg_r` | input | `1` |
| `io_check_env_pma_20_addr` | input | `[45:0]` |
| `io_check_env_pma_20_mask` | input | `[47:0]` |
| `io_check_env_pma_21_cfg_c` | input | `1` |
| `io_check_env_pma_21_cfg_atomic` | input | `1` |
| `io_check_env_pma_21_cfg_a` | input | `[1:0]` |
| `io_check_env_pma_21_cfg_x` | input | `1` |
| `io_check_env_pma_21_cfg_w` | input | `1` |
| `io_check_env_pma_21_cfg_r` | input | `1` |
| `io_check_env_pma_21_addr` | input | `[45:0]` |
| `io_check_env_pma_21_mask` | input | `[47:0]` |
| `io_check_env_pma_22_cfg_c` | input | `1` |
| `io_check_env_pma_22_cfg_atomic` | input | `1` |
| `io_check_env_pma_22_cfg_a` | input | `[1:0]` |
| `io_check_env_pma_22_cfg_x` | input | `1` |
| `io_check_env_pma_22_cfg_w` | input | `1` |
| `io_check_env_pma_22_cfg_r` | input | `1` |
| `io_check_env_pma_22_addr` | input | `[45:0]` |
| `io_check_env_pma_22_mask` | input | `[47:0]` |
| `io_check_env_pma_23_cfg_c` | input | `1` |
| `io_check_env_pma_23_cfg_atomic` | input | `1` |
| `io_check_env_pma_23_cfg_a` | input | `[1:0]` |
| `io_check_env_pma_23_cfg_x` | input | `1` |
| `io_check_env_pma_23_cfg_w` | input | `1` |
| `io_check_env_pma_23_cfg_r` | input | `1` |
| `io_check_env_pma_23_addr` | input | `[45:0]` |
| `io_check_env_pma_23_mask` | input | `[47:0]` |
| `io_check_env_pma_24_cfg_c` | input | `1` |
| `io_check_env_pma_24_cfg_atomic` | input | `1` |
| `io_check_env_pma_24_cfg_a` | input | `[1:0]` |
| `io_check_env_pma_24_cfg_x` | input | `1` |
| `io_check_env_pma_24_cfg_w` | input | `1` |
| `io_check_env_pma_24_cfg_r` | input | `1` |
| `io_check_env_pma_24_addr` | input | `[45:0]` |
| `io_check_env_pma_24_mask` | input | `[47:0]` |
| `io_check_env_pma_25_cfg_c` | input | `1` |
| `io_check_env_pma_25_cfg_atomic` | input | `1` |
| `io_check_env_pma_25_cfg_a` | input | `[1:0]` |
| `io_check_env_pma_25_cfg_x` | input | `1` |
| `io_check_env_pma_25_cfg_w` | input | `1` |
| `io_check_env_pma_25_cfg_r` | input | `1` |
| `io_check_env_pma_25_addr` | input | `[45:0]` |
| `io_check_env_pma_25_mask` | input | `[47:0]` |
| `io_check_env_pma_26_cfg_c` | input | `1` |
| `io_check_env_pma_26_cfg_atomic` | input | `1` |
| `io_check_env_pma_26_cfg_a` | input | `[1:0]` |
| `io_check_env_pma_26_cfg_x` | input | `1` |
| `io_check_env_pma_26_cfg_w` | input | `1` |
| `io_check_env_pma_26_cfg_r` | input | `1` |
| `io_check_env_pma_26_addr` | input | `[45:0]` |
| `io_check_env_pma_26_mask` | input | `[47:0]` |
| `io_check_env_pma_27_cfg_c` | input | `1` |
| `io_check_env_pma_27_cfg_atomic` | input | `1` |
| `io_check_env_pma_27_cfg_a` | input | `[1:0]` |
| `io_check_env_pma_27_cfg_x` | input | `1` |
| `io_check_env_pma_27_cfg_w` | input | `1` |
| `io_check_env_pma_27_cfg_r` | input | `1` |
| `io_check_env_pma_27_addr` | input | `[45:0]` |
| `io_check_env_pma_27_mask` | input | `[47:0]` |
| `io_check_env_pma_28_cfg_c` | input | `1` |
| `io_check_env_pma_28_cfg_atomic` | input | `1` |
| `io_check_env_pma_28_cfg_a` | input | `[1:0]` |
| `io_check_env_pma_28_cfg_x` | input | `1` |
| `io_check_env_pma_28_cfg_w` | input | `1` |
| `io_check_env_pma_28_cfg_r` | input | `1` |
| `io_check_env_pma_28_addr` | input | `[45:0]` |
| `io_check_env_pma_28_mask` | input | `[47:0]` |
| `io_check_env_pma_29_cfg_c` | input | `1` |
| `io_check_env_pma_29_cfg_atomic` | input | `1` |
| `io_check_env_pma_29_cfg_a` | input | `[1:0]` |
| `io_check_env_pma_29_cfg_x` | input | `1` |
| `io_check_env_pma_29_cfg_w` | input | `1` |
| `io_check_env_pma_29_cfg_r` | input | `1` |
| `io_check_env_pma_29_addr` | input | `[45:0]` |
| `io_check_env_pma_29_mask` | input | `[47:0]` |
| `io_check_env_pma_30_cfg_c` | input | `1` |
| `io_check_env_pma_30_cfg_atomic` | input | `1` |
| `io_check_env_pma_30_cfg_a` | input | `[1:0]` |
| `io_check_env_pma_30_cfg_x` | input | `1` |
| `io_check_env_pma_30_cfg_w` | input | `1` |
| `io_check_env_pma_30_cfg_r` | input | `1` |
| `io_check_env_pma_30_addr` | input | `[45:0]` |
| `io_check_env_pma_30_mask` | input | `[47:0]` |
| `io_check_env_pma_31_cfg_c` | input | `1` |
| `io_check_env_pma_31_cfg_atomic` | input | `1` |
| `io_check_env_pma_31_cfg_a` | input | `[1:0]` |
| `io_check_env_pma_31_cfg_x` | input | `1` |
| `io_check_env_pma_31_cfg_w` | input | `1` |
| `io_check_env_pma_31_cfg_r` | input | `1` |
| `io_check_env_pma_31_addr` | input | `[45:0]` |
| `io_check_env_pma_31_mask` | input | `[47:0]` |
| `io_req_valid` | input | `1` |
| `io_req_bits_addr` | input | `[47:0]` |
| `io_req_bits_cmd` | input | `[2:0]` |
| `io_resp_ld` | output | `1` |
| `io_resp_st` | output | `1` |
| `io_resp_instr` | output | `1` |
| `io_resp_mmio` | output | `1` |
| `io_resp_atomic` | output | `1` |

## 静态状态

已完成本轮端口存在性、方向、位宽、枚举来源、有效门控、lane 和当前实例接线检查。条件不含历史状态或内部状态。module_vector 已完成本轮独立静态复查，实际修复记录见 `../module_review_translation.md`；未实现覆盖模型、未运行仿真，不宣称条件已命中。

## 独立复查与统一采样门控

本文件的正式条件在 `MemBlock.clock` 上升沿更新前采样；`MemBlock.reset==0` 且当前观察实例的 `reset==0`，参与表达式的端口没有 X/Z 时才记录。多实例分别采集，当前 IO 事件不解释为未记录的历史过程。

[本模块独立复查记录](../module_review_translation.md)。当前有效/排除条目以正式 catalog 和最终汇总为准；复查记录中的数量保留各轮核验时点。
