# PMP 翻译与保护 IO 特性

版本：V2；分支 mem_ut_uvm_v2；日期：2026-11-29。接收分布式 CSR 写，向访问检查器发布 32 项 PMP 保护配置和 32 项 PMA 区域属性配置。模块本身不判断某次访问是否违规。

## 功能边界与来源

- Scala 主要来源：`src/main/scala/xiangshan/backend/fu/PMP.scala:42-109,296-366; src/main/scala/xiangshan/backend/fu/util/CSRConst.scala:34-35`。
- 生成 Verilog 准则：`build/rtl/PMP.sv`，SHA-256：`08986bc13abffb9566f965fbb6e124d5c714d13c5786adb1b5d105bd4671c88f`。
- MemBlock 一级实例：`inner_pmp`（`build/rtl/MemBlock.sv:24891`）。

只分析这些模块自己的 IO；不读其内部寄存器、状态机或二级端口。正式条件是当前时钟沿更新前 IO 组合，均显式排除 reset；未知值不计命中。valid-only 接口只称请求/报告出现，不补造 ready。条件和预期行为分列，命中不代表实现正确。

## 编码与合法性

TlbCmd：read=0、write=1、exec=2、atom_read=4、atom_write=5、read_exec=7，定义见 MMUBundle.scala:416–433。s2xlate=0 普通地址空间、1 仅 VS、2 仅 G、3 两阶段，见 MMUConst.scala:141–144。PBMT=0 采用 PMA、1 NC、2 IO，3 保留。页表 level=0/1/2/3 是 4 KiB/2 MiB/1 GiB/512 GiB 层级，异常和阶段有效性仍须独立检查。PMP/PMA A=0 关闭、1 TOR、3 NAPOT；当前 4 KiB 粒度不保留 NA4。

跨拍正确性由独立 checker 关联。没有用历史 valid 门控当前结果，也没有把当前 CSR 输入当作已经延迟生效的事务上下文。非法/配置裁剪场景不进入正向动态覆盖分母。

## 配置写边界

PMP cfg 地址是 0x3a0/0x3a2/0x3a4/0x3a6；PMP addr 为 0x3b0..0x3cf。PMA cfg 是 0x7c0/0x7c2/0x7c4/0x7c6；PMA addr 为 0x7c8..0x7e7。每 cfg CSR 放 8 项，每项 8 位：L[7]、C[6]、atomic[5]、A[4:3]、X[2]、W[1]、R[0]；PMP 的 C/atomic 未输出，PMA 的 L 未输出但写入锁规则仍使用。配置字节的分类通过本次写入 data 位表达，不能把写入事件等同于配置已生效。

只用“第 0 项 cfg_r=0”不能证明某请求拒绝：还缺地址命中、优先级、模式、debug 及另一张表。范围和权限关系在 PMPChecker 的纯输入条件中表达。

## 地址配置写

| 稳定编号 | 通俗特性 | 完整当前 IO condition | 预期行为（单独检查） | 边界 |
|---|---|---|---|---|
| PMP-PMP-ADDR0 | 写 pmpaddr0 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMP-ADDR1 | 写 pmpaddr1 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMP-ADDR2 | 写 pmpaddr2 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3b2)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMP-ADDR3 | 写 pmpaddr3 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3b3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMP-ADDR4 | 写 pmpaddr4 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3b4)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMP-ADDR5 | 写 pmpaddr5 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3b5)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMP-ADDR6 | 写 pmpaddr6 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3b6)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMP-ADDR7 | 写 pmpaddr7 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3b7)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMP-ADDR8 | 写 pmpaddr8 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3b8)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMP-ADDR9 | 写 pmpaddr9 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3b9)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMP-ADDR10 | 写 pmpaddr10 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3ba)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMP-ADDR11 | 写 pmpaddr11 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3bb)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMP-ADDR12 | 写 pmpaddr12 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3bc)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMP-ADDR13 | 写 pmpaddr13 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3bd)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMP-ADDR14 | 写 pmpaddr14 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3be)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMP-ADDR15 | 写 pmpaddr15 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3bf)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMP-ADDR16 | 写 pmpaddr16 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3c0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMP-ADDR17 | 写 pmpaddr17 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3c1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMP-ADDR18 | 写 pmpaddr18 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3c2)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMP-ADDR19 | 写 pmpaddr19 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3c3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMP-ADDR20 | 写 pmpaddr20 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3c4)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMP-ADDR21 | 写 pmpaddr21 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3c5)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMP-ADDR22 | 写 pmpaddr22 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3c6)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMP-ADDR23 | 写 pmpaddr23 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3c7)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMP-ADDR24 | 写 pmpaddr24 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3c8)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMP-ADDR25 | 写 pmpaddr25 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3c9)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMP-ADDR26 | 写 pmpaddr26 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3ca)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMP-ADDR27 | 写 pmpaddr27 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3cb)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMP-ADDR28 | 写 pmpaddr28 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3cc)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMP-ADDR29 | 写 pmpaddr29 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3cd)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMP-ADDR30 | 写 pmpaddr30 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3ce)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMP-ADDR31 | 写 pmpaddr31 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3cf)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMA-ADDR0 | 写 pmaaddr0 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c8)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMA-ADDR1 | 写 pmaaddr1 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c9)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMA-ADDR2 | 写 pmaaddr2 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7ca)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMA-ADDR3 | 写 pmaaddr3 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7cb)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMA-ADDR4 | 写 pmaaddr4 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7cc)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMA-ADDR5 | 写 pmaaddr5 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7cd)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMA-ADDR6 | 写 pmaaddr6 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7ce)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMA-ADDR7 | 写 pmaaddr7 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7cf)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMA-ADDR8 | 写 pmaaddr8 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7d0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMA-ADDR9 | 写 pmaaddr9 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7d1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMA-ADDR10 | 写 pmaaddr10 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7d2)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMA-ADDR11 | 写 pmaaddr11 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7d3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMA-ADDR12 | 写 pmaaddr12 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7d4)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMA-ADDR13 | 写 pmaaddr13 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7d5)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMA-ADDR14 | 写 pmaaddr14 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7d6)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMA-ADDR15 | 写 pmaaddr15 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7d7)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMA-ADDR16 | 写 pmaaddr16 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7d8)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMA-ADDR17 | 写 pmaaddr17 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7d9)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMA-ADDR18 | 写 pmaaddr18 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7da)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMA-ADDR19 | 写 pmaaddr19 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7db)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMA-ADDR20 | 写 pmaaddr20 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7dc)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMA-ADDR21 | 写 pmaaddr21 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7dd)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMA-ADDR22 | 写 pmaaddr22 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7de)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMA-ADDR23 | 写 pmaaddr23 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7df)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMA-ADDR24 | 写 pmaaddr24 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7e0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMA-ADDR25 | 写 pmaaddr25 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7e1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMA-ADDR26 | 写 pmaaddr26 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7e2)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMA-ADDR27 | 写 pmaaddr27 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7e3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMA-ADDR28 | 写 pmaaddr28 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7e4)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMA-ADDR29 | 写 pmaaddr29 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7e5)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMA-ADDR30 | 写 pmaaddr30 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7e6)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |
| PMP-PMA-ADDR31 | 写 pmaaddr31 地址配置输入 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7e7)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 写输入出现不等于写后生效；锁定及 TOR 后继锁定规则另检。 |

## 保护与属性配置写

| 稳定编号 | 通俗特性 | 完整当前 IO condition | 预期行为（单独检查） | 边界 |
|---|---|---|---|---|
| PMP-PMP-CFG0-LOCK0 | 写 pmp 第 0 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a0 && io_distribute_csr_w_bits_data[7] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG0-LOCK1 | 写 pmp 第 0 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a0 && io_distribute_csr_w_bits_data[7] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG1-LOCK0 | 写 pmp 第 1 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a0 && io_distribute_csr_w_bits_data[15] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG1-LOCK1 | 写 pmp 第 1 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a0 && io_distribute_csr_w_bits_data[15] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG2-LOCK0 | 写 pmp 第 2 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a0 && io_distribute_csr_w_bits_data[23] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG2-LOCK1 | 写 pmp 第 2 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a0 && io_distribute_csr_w_bits_data[23] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG3-LOCK0 | 写 pmp 第 3 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a0 && io_distribute_csr_w_bits_data[31] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG3-LOCK1 | 写 pmp 第 3 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a0 && io_distribute_csr_w_bits_data[31] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG4-LOCK0 | 写 pmp 第 4 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a0 && io_distribute_csr_w_bits_data[39] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG4-LOCK1 | 写 pmp 第 4 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a0 && io_distribute_csr_w_bits_data[39] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG5-LOCK0 | 写 pmp 第 5 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a0 && io_distribute_csr_w_bits_data[47] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG5-LOCK1 | 写 pmp 第 5 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a0 && io_distribute_csr_w_bits_data[47] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG6-LOCK0 | 写 pmp 第 6 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a0 && io_distribute_csr_w_bits_data[55] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG6-LOCK1 | 写 pmp 第 6 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a0 && io_distribute_csr_w_bits_data[55] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG7-LOCK0 | 写 pmp 第 7 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a0 && io_distribute_csr_w_bits_data[63] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG7-LOCK1 | 写 pmp 第 7 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a0 && io_distribute_csr_w_bits_data[63] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG8-LOCK0 | 写 pmp 第 8 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a2 && io_distribute_csr_w_bits_data[7] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG8-LOCK1 | 写 pmp 第 8 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a2 && io_distribute_csr_w_bits_data[7] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG9-LOCK0 | 写 pmp 第 9 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a2 && io_distribute_csr_w_bits_data[15] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG9-LOCK1 | 写 pmp 第 9 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a2 && io_distribute_csr_w_bits_data[15] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG10-LOCK0 | 写 pmp 第 10 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a2 && io_distribute_csr_w_bits_data[23] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG10-LOCK1 | 写 pmp 第 10 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a2 && io_distribute_csr_w_bits_data[23] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG11-LOCK0 | 写 pmp 第 11 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a2 && io_distribute_csr_w_bits_data[31] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG11-LOCK1 | 写 pmp 第 11 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a2 && io_distribute_csr_w_bits_data[31] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG12-LOCK0 | 写 pmp 第 12 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a2 && io_distribute_csr_w_bits_data[39] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG12-LOCK1 | 写 pmp 第 12 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a2 && io_distribute_csr_w_bits_data[39] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG13-LOCK0 | 写 pmp 第 13 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a2 && io_distribute_csr_w_bits_data[47] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG13-LOCK1 | 写 pmp 第 13 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a2 && io_distribute_csr_w_bits_data[47] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG14-LOCK0 | 写 pmp 第 14 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a2 && io_distribute_csr_w_bits_data[55] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG14-LOCK1 | 写 pmp 第 14 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a2 && io_distribute_csr_w_bits_data[55] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG15-LOCK0 | 写 pmp 第 15 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a2 && io_distribute_csr_w_bits_data[63] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG15-LOCK1 | 写 pmp 第 15 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a2 && io_distribute_csr_w_bits_data[63] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG16-LOCK0 | 写 pmp 第 16 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a4 && io_distribute_csr_w_bits_data[7] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG16-LOCK1 | 写 pmp 第 16 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a4 && io_distribute_csr_w_bits_data[7] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG17-LOCK0 | 写 pmp 第 17 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a4 && io_distribute_csr_w_bits_data[15] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG17-LOCK1 | 写 pmp 第 17 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a4 && io_distribute_csr_w_bits_data[15] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG18-LOCK0 | 写 pmp 第 18 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a4 && io_distribute_csr_w_bits_data[23] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG18-LOCK1 | 写 pmp 第 18 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a4 && io_distribute_csr_w_bits_data[23] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG19-LOCK0 | 写 pmp 第 19 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a4 && io_distribute_csr_w_bits_data[31] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG19-LOCK1 | 写 pmp 第 19 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a4 && io_distribute_csr_w_bits_data[31] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG20-LOCK0 | 写 pmp 第 20 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a4 && io_distribute_csr_w_bits_data[39] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG20-LOCK1 | 写 pmp 第 20 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a4 && io_distribute_csr_w_bits_data[39] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG21-LOCK0 | 写 pmp 第 21 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a4 && io_distribute_csr_w_bits_data[47] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG21-LOCK1 | 写 pmp 第 21 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a4 && io_distribute_csr_w_bits_data[47] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG22-LOCK0 | 写 pmp 第 22 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a4 && io_distribute_csr_w_bits_data[55] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG22-LOCK1 | 写 pmp 第 22 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a4 && io_distribute_csr_w_bits_data[55] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG23-LOCK0 | 写 pmp 第 23 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a4 && io_distribute_csr_w_bits_data[63] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG23-LOCK1 | 写 pmp 第 23 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a4 && io_distribute_csr_w_bits_data[63] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG24-LOCK0 | 写 pmp 第 24 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a6 && io_distribute_csr_w_bits_data[7] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG24-LOCK1 | 写 pmp 第 24 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a6 && io_distribute_csr_w_bits_data[7] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG25-LOCK0 | 写 pmp 第 25 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a6 && io_distribute_csr_w_bits_data[15] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG25-LOCK1 | 写 pmp 第 25 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a6 && io_distribute_csr_w_bits_data[15] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG26-LOCK0 | 写 pmp 第 26 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a6 && io_distribute_csr_w_bits_data[23] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG26-LOCK1 | 写 pmp 第 26 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a6 && io_distribute_csr_w_bits_data[23] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG27-LOCK0 | 写 pmp 第 27 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a6 && io_distribute_csr_w_bits_data[31] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG27-LOCK1 | 写 pmp 第 27 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a6 && io_distribute_csr_w_bits_data[31] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG28-LOCK0 | 写 pmp 第 28 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a6 && io_distribute_csr_w_bits_data[39] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG28-LOCK1 | 写 pmp 第 28 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a6 && io_distribute_csr_w_bits_data[39] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG29-LOCK0 | 写 pmp 第 29 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a6 && io_distribute_csr_w_bits_data[47] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG29-LOCK1 | 写 pmp 第 29 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a6 && io_distribute_csr_w_bits_data[47] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG30-LOCK0 | 写 pmp 第 30 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a6 && io_distribute_csr_w_bits_data[55] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG30-LOCK1 | 写 pmp 第 30 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a6 && io_distribute_csr_w_bits_data[55] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG31-LOCK0 | 写 pmp 第 31 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a6 && io_distribute_csr_w_bits_data[63] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFG31-LOCK1 | 写 pmp 第 31 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a6 && io_distribute_csr_w_bits_data[63] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMP-CFGCSR0-A0 | 写 pmp 配置组 0 首项 A=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a0 && io_distribute_csr_w_bits_data[4:3] == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | A=0 关闭、1 TOR、3 NAPOT；当前粒度为 4 KiB，不把 A=2 当成可维持的 NA4 配置。 |
| PMP-PMP-CFGCSR0-A1 | 写 pmp 配置组 0 首项 A=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a0 && io_distribute_csr_w_bits_data[4:3] == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | A=0 关闭、1 TOR、3 NAPOT；当前粒度为 4 KiB，不把 A=2 当成可维持的 NA4 配置。 |
| PMP-PMP-CFGCSR0-A3 | 写 pmp 配置组 0 首项 A=3 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a0 && io_distribute_csr_w_bits_data[4:3] == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | A=0 关闭、1 TOR、3 NAPOT；当前粒度为 4 KiB，不把 A=2 当成可维持的 NA4 配置。 |
| PMP-PMP-CFGCSR0-R0 | 写 pmp 配置组 0 首项 R=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a0 && io_distribute_csr_w_bits_data[0] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMP-CFGCSR0-R1 | 写 pmp 配置组 0 首项 R=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a0 && io_distribute_csr_w_bits_data[0] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMP-CFGCSR0-W0 | 写 pmp 配置组 0 首项 W=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a0 && io_distribute_csr_w_bits_data[1] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMP-CFGCSR0-W1 | 写 pmp 配置组 0 首项 W=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a0 && io_distribute_csr_w_bits_data[1] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMP-CFGCSR0-X0 | 写 pmp 配置组 0 首项 X=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a0 && io_distribute_csr_w_bits_data[2] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMP-CFGCSR0-X1 | 写 pmp 配置组 0 首项 X=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a0 && io_distribute_csr_w_bits_data[2] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMP-CFGCSR1-A0 | 写 pmp 配置组 1 首项 A=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a2 && io_distribute_csr_w_bits_data[4:3] == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | A=0 关闭、1 TOR、3 NAPOT；当前粒度为 4 KiB，不把 A=2 当成可维持的 NA4 配置。 |
| PMP-PMP-CFGCSR1-A1 | 写 pmp 配置组 1 首项 A=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a2 && io_distribute_csr_w_bits_data[4:3] == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | A=0 关闭、1 TOR、3 NAPOT；当前粒度为 4 KiB，不把 A=2 当成可维持的 NA4 配置。 |
| PMP-PMP-CFGCSR1-A3 | 写 pmp 配置组 1 首项 A=3 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a2 && io_distribute_csr_w_bits_data[4:3] == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | A=0 关闭、1 TOR、3 NAPOT；当前粒度为 4 KiB，不把 A=2 当成可维持的 NA4 配置。 |
| PMP-PMP-CFGCSR1-R0 | 写 pmp 配置组 1 首项 R=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a2 && io_distribute_csr_w_bits_data[0] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMP-CFGCSR1-R1 | 写 pmp 配置组 1 首项 R=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a2 && io_distribute_csr_w_bits_data[0] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMP-CFGCSR1-W0 | 写 pmp 配置组 1 首项 W=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a2 && io_distribute_csr_w_bits_data[1] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMP-CFGCSR1-W1 | 写 pmp 配置组 1 首项 W=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a2 && io_distribute_csr_w_bits_data[1] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMP-CFGCSR1-X0 | 写 pmp 配置组 1 首项 X=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a2 && io_distribute_csr_w_bits_data[2] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMP-CFGCSR1-X1 | 写 pmp 配置组 1 首项 X=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a2 && io_distribute_csr_w_bits_data[2] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMP-CFGCSR2-A0 | 写 pmp 配置组 2 首项 A=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a4 && io_distribute_csr_w_bits_data[4:3] == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | A=0 关闭、1 TOR、3 NAPOT；当前粒度为 4 KiB，不把 A=2 当成可维持的 NA4 配置。 |
| PMP-PMP-CFGCSR2-A1 | 写 pmp 配置组 2 首项 A=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a4 && io_distribute_csr_w_bits_data[4:3] == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | A=0 关闭、1 TOR、3 NAPOT；当前粒度为 4 KiB，不把 A=2 当成可维持的 NA4 配置。 |
| PMP-PMP-CFGCSR2-A3 | 写 pmp 配置组 2 首项 A=3 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a4 && io_distribute_csr_w_bits_data[4:3] == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | A=0 关闭、1 TOR、3 NAPOT；当前粒度为 4 KiB，不把 A=2 当成可维持的 NA4 配置。 |
| PMP-PMP-CFGCSR2-R0 | 写 pmp 配置组 2 首项 R=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a4 && io_distribute_csr_w_bits_data[0] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMP-CFGCSR2-R1 | 写 pmp 配置组 2 首项 R=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a4 && io_distribute_csr_w_bits_data[0] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMP-CFGCSR2-W0 | 写 pmp 配置组 2 首项 W=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a4 && io_distribute_csr_w_bits_data[1] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMP-CFGCSR2-W1 | 写 pmp 配置组 2 首项 W=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a4 && io_distribute_csr_w_bits_data[1] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMP-CFGCSR2-X0 | 写 pmp 配置组 2 首项 X=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a4 && io_distribute_csr_w_bits_data[2] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMP-CFGCSR2-X1 | 写 pmp 配置组 2 首项 X=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a4 && io_distribute_csr_w_bits_data[2] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMP-CFGCSR3-A0 | 写 pmp 配置组 3 首项 A=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a6 && io_distribute_csr_w_bits_data[4:3] == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | A=0 关闭、1 TOR、3 NAPOT；当前粒度为 4 KiB，不把 A=2 当成可维持的 NA4 配置。 |
| PMP-PMP-CFGCSR3-A1 | 写 pmp 配置组 3 首项 A=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a6 && io_distribute_csr_w_bits_data[4:3] == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | A=0 关闭、1 TOR、3 NAPOT；当前粒度为 4 KiB，不把 A=2 当成可维持的 NA4 配置。 |
| PMP-PMP-CFGCSR3-A3 | 写 pmp 配置组 3 首项 A=3 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a6 && io_distribute_csr_w_bits_data[4:3] == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | A=0 关闭、1 TOR、3 NAPOT；当前粒度为 4 KiB，不把 A=2 当成可维持的 NA4 配置。 |
| PMP-PMP-CFGCSR3-R0 | 写 pmp 配置组 3 首项 R=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a6 && io_distribute_csr_w_bits_data[0] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMP-CFGCSR3-R1 | 写 pmp 配置组 3 首项 R=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a6 && io_distribute_csr_w_bits_data[0] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMP-CFGCSR3-W0 | 写 pmp 配置组 3 首项 W=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a6 && io_distribute_csr_w_bits_data[1] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMP-CFGCSR3-W1 | 写 pmp 配置组 3 首项 W=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a6 && io_distribute_csr_w_bits_data[1] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMP-CFGCSR3-X0 | 写 pmp 配置组 3 首项 X=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a6 && io_distribute_csr_w_bits_data[2] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMP-CFGCSR3-X1 | 写 pmp 配置组 3 首项 X=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h3a6 && io_distribute_csr_w_bits_data[2] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMA-CFG0-LOCK0 | 写 pma 第 0 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c0 && io_distribute_csr_w_bits_data[7] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG0-LOCK1 | 写 pma 第 0 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c0 && io_distribute_csr_w_bits_data[7] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG1-LOCK0 | 写 pma 第 1 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c0 && io_distribute_csr_w_bits_data[15] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG1-LOCK1 | 写 pma 第 1 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c0 && io_distribute_csr_w_bits_data[15] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG2-LOCK0 | 写 pma 第 2 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c0 && io_distribute_csr_w_bits_data[23] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG2-LOCK1 | 写 pma 第 2 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c0 && io_distribute_csr_w_bits_data[23] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG3-LOCK0 | 写 pma 第 3 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c0 && io_distribute_csr_w_bits_data[31] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG3-LOCK1 | 写 pma 第 3 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c0 && io_distribute_csr_w_bits_data[31] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG4-LOCK0 | 写 pma 第 4 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c0 && io_distribute_csr_w_bits_data[39] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG4-LOCK1 | 写 pma 第 4 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c0 && io_distribute_csr_w_bits_data[39] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG5-LOCK0 | 写 pma 第 5 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c0 && io_distribute_csr_w_bits_data[47] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG5-LOCK1 | 写 pma 第 5 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c0 && io_distribute_csr_w_bits_data[47] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG6-LOCK0 | 写 pma 第 6 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c0 && io_distribute_csr_w_bits_data[55] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG6-LOCK1 | 写 pma 第 6 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c0 && io_distribute_csr_w_bits_data[55] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG7-LOCK0 | 写 pma 第 7 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c0 && io_distribute_csr_w_bits_data[63] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG7-LOCK1 | 写 pma 第 7 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c0 && io_distribute_csr_w_bits_data[63] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG8-LOCK0 | 写 pma 第 8 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c2 && io_distribute_csr_w_bits_data[7] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG8-LOCK1 | 写 pma 第 8 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c2 && io_distribute_csr_w_bits_data[7] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG9-LOCK0 | 写 pma 第 9 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c2 && io_distribute_csr_w_bits_data[15] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG9-LOCK1 | 写 pma 第 9 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c2 && io_distribute_csr_w_bits_data[15] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG10-LOCK0 | 写 pma 第 10 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c2 && io_distribute_csr_w_bits_data[23] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG10-LOCK1 | 写 pma 第 10 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c2 && io_distribute_csr_w_bits_data[23] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG11-LOCK0 | 写 pma 第 11 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c2 && io_distribute_csr_w_bits_data[31] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG11-LOCK1 | 写 pma 第 11 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c2 && io_distribute_csr_w_bits_data[31] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG12-LOCK0 | 写 pma 第 12 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c2 && io_distribute_csr_w_bits_data[39] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG12-LOCK1 | 写 pma 第 12 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c2 && io_distribute_csr_w_bits_data[39] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG13-LOCK0 | 写 pma 第 13 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c2 && io_distribute_csr_w_bits_data[47] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG13-LOCK1 | 写 pma 第 13 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c2 && io_distribute_csr_w_bits_data[47] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG14-LOCK0 | 写 pma 第 14 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c2 && io_distribute_csr_w_bits_data[55] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG14-LOCK1 | 写 pma 第 14 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c2 && io_distribute_csr_w_bits_data[55] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG15-LOCK0 | 写 pma 第 15 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c2 && io_distribute_csr_w_bits_data[63] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG15-LOCK1 | 写 pma 第 15 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c2 && io_distribute_csr_w_bits_data[63] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG16-LOCK0 | 写 pma 第 16 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c4 && io_distribute_csr_w_bits_data[7] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG16-LOCK1 | 写 pma 第 16 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c4 && io_distribute_csr_w_bits_data[7] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG17-LOCK0 | 写 pma 第 17 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c4 && io_distribute_csr_w_bits_data[15] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG17-LOCK1 | 写 pma 第 17 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c4 && io_distribute_csr_w_bits_data[15] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG18-LOCK0 | 写 pma 第 18 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c4 && io_distribute_csr_w_bits_data[23] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG18-LOCK1 | 写 pma 第 18 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c4 && io_distribute_csr_w_bits_data[23] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG19-LOCK0 | 写 pma 第 19 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c4 && io_distribute_csr_w_bits_data[31] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG19-LOCK1 | 写 pma 第 19 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c4 && io_distribute_csr_w_bits_data[31] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG20-LOCK0 | 写 pma 第 20 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c4 && io_distribute_csr_w_bits_data[39] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG20-LOCK1 | 写 pma 第 20 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c4 && io_distribute_csr_w_bits_data[39] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG21-LOCK0 | 写 pma 第 21 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c4 && io_distribute_csr_w_bits_data[47] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG21-LOCK1 | 写 pma 第 21 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c4 && io_distribute_csr_w_bits_data[47] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG22-LOCK0 | 写 pma 第 22 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c4 && io_distribute_csr_w_bits_data[55] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG22-LOCK1 | 写 pma 第 22 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c4 && io_distribute_csr_w_bits_data[55] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG23-LOCK0 | 写 pma 第 23 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c4 && io_distribute_csr_w_bits_data[63] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG23-LOCK1 | 写 pma 第 23 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c4 && io_distribute_csr_w_bits_data[63] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG24-LOCK0 | 写 pma 第 24 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c6 && io_distribute_csr_w_bits_data[7] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG24-LOCK1 | 写 pma 第 24 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c6 && io_distribute_csr_w_bits_data[7] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG25-LOCK0 | 写 pma 第 25 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c6 && io_distribute_csr_w_bits_data[15] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG25-LOCK1 | 写 pma 第 25 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c6 && io_distribute_csr_w_bits_data[15] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG26-LOCK0 | 写 pma 第 26 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c6 && io_distribute_csr_w_bits_data[23] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG26-LOCK1 | 写 pma 第 26 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c6 && io_distribute_csr_w_bits_data[23] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG27-LOCK0 | 写 pma 第 27 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c6 && io_distribute_csr_w_bits_data[31] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG27-LOCK1 | 写 pma 第 27 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c6 && io_distribute_csr_w_bits_data[31] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG28-LOCK0 | 写 pma 第 28 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c6 && io_distribute_csr_w_bits_data[39] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG28-LOCK1 | 写 pma 第 28 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c6 && io_distribute_csr_w_bits_data[39] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG29-LOCK0 | 写 pma 第 29 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c6 && io_distribute_csr_w_bits_data[47] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG29-LOCK1 | 写 pma 第 29 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c6 && io_distribute_csr_w_bits_data[47] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG30-LOCK0 | 写 pma 第 30 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c6 && io_distribute_csr_w_bits_data[55] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG30-LOCK1 | 写 pma 第 30 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c6 && io_distribute_csr_w_bits_data[55] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG31-LOCK0 | 写 pma 第 31 项配置且输入 L=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c6 && io_distribute_csr_w_bits_data[63] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFG31-LOCK1 | 写 pma 第 31 项配置且输入 L=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c6 && io_distribute_csr_w_bits_data[63] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 8 位配置按 L/C/atomic/A/X/W/R 编码，L 是本次写入值；已有锁定可能阻止更新。PMA 的 L 虽未输出仍参与写锁规则。 |
| PMP-PMA-CFGCSR0-A0 | 写 pma 配置组 0 首项 A=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c0 && io_distribute_csr_w_bits_data[4:3] == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | A=0 关闭、1 TOR、3 NAPOT；当前粒度为 4 KiB，不把 A=2 当成可维持的 NA4 配置。 |
| PMP-PMA-CFGCSR0-A1 | 写 pma 配置组 0 首项 A=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c0 && io_distribute_csr_w_bits_data[4:3] == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | A=0 关闭、1 TOR、3 NAPOT；当前粒度为 4 KiB，不把 A=2 当成可维持的 NA4 配置。 |
| PMP-PMA-CFGCSR0-A3 | 写 pma 配置组 0 首项 A=3 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c0 && io_distribute_csr_w_bits_data[4:3] == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | A=0 关闭、1 TOR、3 NAPOT；当前粒度为 4 KiB，不把 A=2 当成可维持的 NA4 配置。 |
| PMP-PMA-CFGCSR0-R0 | 写 pma 配置组 0 首项 R=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c0 && io_distribute_csr_w_bits_data[0] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMA-CFGCSR0-R1 | 写 pma 配置组 0 首项 R=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c0 && io_distribute_csr_w_bits_data[0] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMA-CFGCSR0-W0 | 写 pma 配置组 0 首项 W=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c0 && io_distribute_csr_w_bits_data[1] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMA-CFGCSR0-W1 | 写 pma 配置组 0 首项 W=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c0 && io_distribute_csr_w_bits_data[1] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMA-CFGCSR0-X0 | 写 pma 配置组 0 首项 X=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c0 && io_distribute_csr_w_bits_data[2] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMA-CFGCSR0-X1 | 写 pma 配置组 0 首项 X=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c0 && io_distribute_csr_w_bits_data[2] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMA-CFGCSR0-ATOMIC0 | 写 pma 配置组 0 首项 ATOMIC=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c0 && io_distribute_csr_w_bits_data[5] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMA-CFGCSR0-ATOMIC1 | 写 pma 配置组 0 首项 ATOMIC=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c0 && io_distribute_csr_w_bits_data[5] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMA-CFGCSR0-CACHEABLE0 | 写 pma 配置组 0 首项 CACHEABLE=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c0 && io_distribute_csr_w_bits_data[6] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMA-CFGCSR0-CACHEABLE1 | 写 pma 配置组 0 首项 CACHEABLE=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c0 && io_distribute_csr_w_bits_data[6] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMA-CFGCSR1-A0 | 写 pma 配置组 1 首项 A=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c2 && io_distribute_csr_w_bits_data[4:3] == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | A=0 关闭、1 TOR、3 NAPOT；当前粒度为 4 KiB，不把 A=2 当成可维持的 NA4 配置。 |
| PMP-PMA-CFGCSR1-A1 | 写 pma 配置组 1 首项 A=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c2 && io_distribute_csr_w_bits_data[4:3] == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | A=0 关闭、1 TOR、3 NAPOT；当前粒度为 4 KiB，不把 A=2 当成可维持的 NA4 配置。 |
| PMP-PMA-CFGCSR1-A3 | 写 pma 配置组 1 首项 A=3 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c2 && io_distribute_csr_w_bits_data[4:3] == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | A=0 关闭、1 TOR、3 NAPOT；当前粒度为 4 KiB，不把 A=2 当成可维持的 NA4 配置。 |
| PMP-PMA-CFGCSR1-R0 | 写 pma 配置组 1 首项 R=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c2 && io_distribute_csr_w_bits_data[0] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMA-CFGCSR1-R1 | 写 pma 配置组 1 首项 R=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c2 && io_distribute_csr_w_bits_data[0] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMA-CFGCSR1-W0 | 写 pma 配置组 1 首项 W=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c2 && io_distribute_csr_w_bits_data[1] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMA-CFGCSR1-W1 | 写 pma 配置组 1 首项 W=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c2 && io_distribute_csr_w_bits_data[1] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMA-CFGCSR1-X0 | 写 pma 配置组 1 首项 X=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c2 && io_distribute_csr_w_bits_data[2] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMA-CFGCSR1-X1 | 写 pma 配置组 1 首项 X=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c2 && io_distribute_csr_w_bits_data[2] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMA-CFGCSR1-ATOMIC0 | 写 pma 配置组 1 首项 ATOMIC=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c2 && io_distribute_csr_w_bits_data[5] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMA-CFGCSR1-ATOMIC1 | 写 pma 配置组 1 首项 ATOMIC=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c2 && io_distribute_csr_w_bits_data[5] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMA-CFGCSR1-CACHEABLE0 | 写 pma 配置组 1 首项 CACHEABLE=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c2 && io_distribute_csr_w_bits_data[6] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMA-CFGCSR1-CACHEABLE1 | 写 pma 配置组 1 首项 CACHEABLE=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c2 && io_distribute_csr_w_bits_data[6] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMA-CFGCSR2-A0 | 写 pma 配置组 2 首项 A=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c4 && io_distribute_csr_w_bits_data[4:3] == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | A=0 关闭、1 TOR、3 NAPOT；当前粒度为 4 KiB，不把 A=2 当成可维持的 NA4 配置。 |
| PMP-PMA-CFGCSR2-A1 | 写 pma 配置组 2 首项 A=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c4 && io_distribute_csr_w_bits_data[4:3] == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | A=0 关闭、1 TOR、3 NAPOT；当前粒度为 4 KiB，不把 A=2 当成可维持的 NA4 配置。 |
| PMP-PMA-CFGCSR2-A3 | 写 pma 配置组 2 首项 A=3 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c4 && io_distribute_csr_w_bits_data[4:3] == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | A=0 关闭、1 TOR、3 NAPOT；当前粒度为 4 KiB，不把 A=2 当成可维持的 NA4 配置。 |
| PMP-PMA-CFGCSR2-R0 | 写 pma 配置组 2 首项 R=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c4 && io_distribute_csr_w_bits_data[0] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMA-CFGCSR2-R1 | 写 pma 配置组 2 首项 R=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c4 && io_distribute_csr_w_bits_data[0] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMA-CFGCSR2-W0 | 写 pma 配置组 2 首项 W=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c4 && io_distribute_csr_w_bits_data[1] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMA-CFGCSR2-W1 | 写 pma 配置组 2 首项 W=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c4 && io_distribute_csr_w_bits_data[1] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMA-CFGCSR2-X0 | 写 pma 配置组 2 首项 X=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c4 && io_distribute_csr_w_bits_data[2] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMA-CFGCSR2-X1 | 写 pma 配置组 2 首项 X=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c4 && io_distribute_csr_w_bits_data[2] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMA-CFGCSR2-ATOMIC0 | 写 pma 配置组 2 首项 ATOMIC=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c4 && io_distribute_csr_w_bits_data[5] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMA-CFGCSR2-ATOMIC1 | 写 pma 配置组 2 首项 ATOMIC=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c4 && io_distribute_csr_w_bits_data[5] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMA-CFGCSR2-CACHEABLE0 | 写 pma 配置组 2 首项 CACHEABLE=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c4 && io_distribute_csr_w_bits_data[6] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMA-CFGCSR2-CACHEABLE1 | 写 pma 配置组 2 首项 CACHEABLE=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c4 && io_distribute_csr_w_bits_data[6] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMA-CFGCSR3-A0 | 写 pma 配置组 3 首项 A=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c6 && io_distribute_csr_w_bits_data[4:3] == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | A=0 关闭、1 TOR、3 NAPOT；当前粒度为 4 KiB，不把 A=2 当成可维持的 NA4 配置。 |
| PMP-PMA-CFGCSR3-A1 | 写 pma 配置组 3 首项 A=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c6 && io_distribute_csr_w_bits_data[4:3] == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | A=0 关闭、1 TOR、3 NAPOT；当前粒度为 4 KiB，不把 A=2 当成可维持的 NA4 配置。 |
| PMP-PMA-CFGCSR3-A3 | 写 pma 配置组 3 首项 A=3 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c6 && io_distribute_csr_w_bits_data[4:3] == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | A=0 关闭、1 TOR、3 NAPOT；当前粒度为 4 KiB，不把 A=2 当成可维持的 NA4 配置。 |
| PMP-PMA-CFGCSR3-R0 | 写 pma 配置组 3 首项 R=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c6 && io_distribute_csr_w_bits_data[0] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMA-CFGCSR3-R1 | 写 pma 配置组 3 首项 R=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c6 && io_distribute_csr_w_bits_data[0] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMA-CFGCSR3-W0 | 写 pma 配置组 3 首项 W=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c6 && io_distribute_csr_w_bits_data[1] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMA-CFGCSR3-W1 | 写 pma 配置组 3 首项 W=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c6 && io_distribute_csr_w_bits_data[1] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMA-CFGCSR3-X0 | 写 pma 配置组 3 首项 X=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c6 && io_distribute_csr_w_bits_data[2] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMA-CFGCSR3-X1 | 写 pma 配置组 3 首项 X=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c6 && io_distribute_csr_w_bits_data[2] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMA-CFGCSR3-ATOMIC0 | 写 pma 配置组 3 首项 ATOMIC=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c6 && io_distribute_csr_w_bits_data[5] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMA-CFGCSR3-ATOMIC1 | 写 pma 配置组 3 首项 ATOMIC=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c6 && io_distribute_csr_w_bits_data[5] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMA-CFGCSR3-CACHEABLE0 | 写 pma 配置组 3 首项 CACHEABLE=0 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c6 && io_distribute_csr_w_bits_data[6] == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |
| PMP-PMA-CFGCSR3-CACHEABLE1 | 写 pma 配置组 3 首项 CACHEABLE=1 | `!reset && (io_distribute_csr_w_valid && io_distribute_csr_w_bits_addr == 12'h7c6 && io_distribute_csr_w_bits_data[6] == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 这是写载荷分类；W 写为 1 且 R=0 的保留组合由写逻辑收敛，不能把输入值当作已发布配置。 |

## 全部实际端口核对

本表来自生成模块头；字段存在不代表该实例所有可能取值都可达。功能条件只使用上表明确有效的 payload。

### PMP

| 真实 Verilog 端口 | 方向 | 位宽 |
|---|---|---|
| `clock` | input | `1` |
| `reset` | input | `1` |
| `io_distribute_csr_w_valid` | input | `1` |
| `io_distribute_csr_w_bits_addr` | input | `[11:0]` |
| `io_distribute_csr_w_bits_data` | input | `[63:0]` |
| `io_pmp_0_cfg_l` | output | `1` |
| `io_pmp_0_cfg_a` | output | `[1:0]` |
| `io_pmp_0_cfg_x` | output | `1` |
| `io_pmp_0_cfg_w` | output | `1` |
| `io_pmp_0_cfg_r` | output | `1` |
| `io_pmp_0_addr` | output | `[45:0]` |
| `io_pmp_0_mask` | output | `[47:0]` |
| `io_pmp_1_cfg_l` | output | `1` |
| `io_pmp_1_cfg_a` | output | `[1:0]` |
| `io_pmp_1_cfg_x` | output | `1` |
| `io_pmp_1_cfg_w` | output | `1` |
| `io_pmp_1_cfg_r` | output | `1` |
| `io_pmp_1_addr` | output | `[45:0]` |
| `io_pmp_1_mask` | output | `[47:0]` |
| `io_pmp_2_cfg_l` | output | `1` |
| `io_pmp_2_cfg_a` | output | `[1:0]` |
| `io_pmp_2_cfg_x` | output | `1` |
| `io_pmp_2_cfg_w` | output | `1` |
| `io_pmp_2_cfg_r` | output | `1` |
| `io_pmp_2_addr` | output | `[45:0]` |
| `io_pmp_2_mask` | output | `[47:0]` |
| `io_pmp_3_cfg_l` | output | `1` |
| `io_pmp_3_cfg_a` | output | `[1:0]` |
| `io_pmp_3_cfg_x` | output | `1` |
| `io_pmp_3_cfg_w` | output | `1` |
| `io_pmp_3_cfg_r` | output | `1` |
| `io_pmp_3_addr` | output | `[45:0]` |
| `io_pmp_3_mask` | output | `[47:0]` |
| `io_pmp_4_cfg_l` | output | `1` |
| `io_pmp_4_cfg_a` | output | `[1:0]` |
| `io_pmp_4_cfg_x` | output | `1` |
| `io_pmp_4_cfg_w` | output | `1` |
| `io_pmp_4_cfg_r` | output | `1` |
| `io_pmp_4_addr` | output | `[45:0]` |
| `io_pmp_4_mask` | output | `[47:0]` |
| `io_pmp_5_cfg_l` | output | `1` |
| `io_pmp_5_cfg_a` | output | `[1:0]` |
| `io_pmp_5_cfg_x` | output | `1` |
| `io_pmp_5_cfg_w` | output | `1` |
| `io_pmp_5_cfg_r` | output | `1` |
| `io_pmp_5_addr` | output | `[45:0]` |
| `io_pmp_5_mask` | output | `[47:0]` |
| `io_pmp_6_cfg_l` | output | `1` |
| `io_pmp_6_cfg_a` | output | `[1:0]` |
| `io_pmp_6_cfg_x` | output | `1` |
| `io_pmp_6_cfg_w` | output | `1` |
| `io_pmp_6_cfg_r` | output | `1` |
| `io_pmp_6_addr` | output | `[45:0]` |
| `io_pmp_6_mask` | output | `[47:0]` |
| `io_pmp_7_cfg_l` | output | `1` |
| `io_pmp_7_cfg_a` | output | `[1:0]` |
| `io_pmp_7_cfg_x` | output | `1` |
| `io_pmp_7_cfg_w` | output | `1` |
| `io_pmp_7_cfg_r` | output | `1` |
| `io_pmp_7_addr` | output | `[45:0]` |
| `io_pmp_7_mask` | output | `[47:0]` |
| `io_pmp_8_cfg_l` | output | `1` |
| `io_pmp_8_cfg_a` | output | `[1:0]` |
| `io_pmp_8_cfg_x` | output | `1` |
| `io_pmp_8_cfg_w` | output | `1` |
| `io_pmp_8_cfg_r` | output | `1` |
| `io_pmp_8_addr` | output | `[45:0]` |
| `io_pmp_8_mask` | output | `[47:0]` |
| `io_pmp_9_cfg_l` | output | `1` |
| `io_pmp_9_cfg_a` | output | `[1:0]` |
| `io_pmp_9_cfg_x` | output | `1` |
| `io_pmp_9_cfg_w` | output | `1` |
| `io_pmp_9_cfg_r` | output | `1` |
| `io_pmp_9_addr` | output | `[45:0]` |
| `io_pmp_9_mask` | output | `[47:0]` |
| `io_pmp_10_cfg_l` | output | `1` |
| `io_pmp_10_cfg_a` | output | `[1:0]` |
| `io_pmp_10_cfg_x` | output | `1` |
| `io_pmp_10_cfg_w` | output | `1` |
| `io_pmp_10_cfg_r` | output | `1` |
| `io_pmp_10_addr` | output | `[45:0]` |
| `io_pmp_10_mask` | output | `[47:0]` |
| `io_pmp_11_cfg_l` | output | `1` |
| `io_pmp_11_cfg_a` | output | `[1:0]` |
| `io_pmp_11_cfg_x` | output | `1` |
| `io_pmp_11_cfg_w` | output | `1` |
| `io_pmp_11_cfg_r` | output | `1` |
| `io_pmp_11_addr` | output | `[45:0]` |
| `io_pmp_11_mask` | output | `[47:0]` |
| `io_pmp_12_cfg_l` | output | `1` |
| `io_pmp_12_cfg_a` | output | `[1:0]` |
| `io_pmp_12_cfg_x` | output | `1` |
| `io_pmp_12_cfg_w` | output | `1` |
| `io_pmp_12_cfg_r` | output | `1` |
| `io_pmp_12_addr` | output | `[45:0]` |
| `io_pmp_12_mask` | output | `[47:0]` |
| `io_pmp_13_cfg_l` | output | `1` |
| `io_pmp_13_cfg_a` | output | `[1:0]` |
| `io_pmp_13_cfg_x` | output | `1` |
| `io_pmp_13_cfg_w` | output | `1` |
| `io_pmp_13_cfg_r` | output | `1` |
| `io_pmp_13_addr` | output | `[45:0]` |
| `io_pmp_13_mask` | output | `[47:0]` |
| `io_pmp_14_cfg_l` | output | `1` |
| `io_pmp_14_cfg_a` | output | `[1:0]` |
| `io_pmp_14_cfg_x` | output | `1` |
| `io_pmp_14_cfg_w` | output | `1` |
| `io_pmp_14_cfg_r` | output | `1` |
| `io_pmp_14_addr` | output | `[45:0]` |
| `io_pmp_14_mask` | output | `[47:0]` |
| `io_pmp_15_cfg_l` | output | `1` |
| `io_pmp_15_cfg_a` | output | `[1:0]` |
| `io_pmp_15_cfg_x` | output | `1` |
| `io_pmp_15_cfg_w` | output | `1` |
| `io_pmp_15_cfg_r` | output | `1` |
| `io_pmp_15_addr` | output | `[45:0]` |
| `io_pmp_15_mask` | output | `[47:0]` |
| `io_pmp_16_cfg_l` | output | `1` |
| `io_pmp_16_cfg_a` | output | `[1:0]` |
| `io_pmp_16_cfg_x` | output | `1` |
| `io_pmp_16_cfg_w` | output | `1` |
| `io_pmp_16_cfg_r` | output | `1` |
| `io_pmp_16_addr` | output | `[45:0]` |
| `io_pmp_16_mask` | output | `[47:0]` |
| `io_pmp_17_cfg_l` | output | `1` |
| `io_pmp_17_cfg_a` | output | `[1:0]` |
| `io_pmp_17_cfg_x` | output | `1` |
| `io_pmp_17_cfg_w` | output | `1` |
| `io_pmp_17_cfg_r` | output | `1` |
| `io_pmp_17_addr` | output | `[45:0]` |
| `io_pmp_17_mask` | output | `[47:0]` |
| `io_pmp_18_cfg_l` | output | `1` |
| `io_pmp_18_cfg_a` | output | `[1:0]` |
| `io_pmp_18_cfg_x` | output | `1` |
| `io_pmp_18_cfg_w` | output | `1` |
| `io_pmp_18_cfg_r` | output | `1` |
| `io_pmp_18_addr` | output | `[45:0]` |
| `io_pmp_18_mask` | output | `[47:0]` |
| `io_pmp_19_cfg_l` | output | `1` |
| `io_pmp_19_cfg_a` | output | `[1:0]` |
| `io_pmp_19_cfg_x` | output | `1` |
| `io_pmp_19_cfg_w` | output | `1` |
| `io_pmp_19_cfg_r` | output | `1` |
| `io_pmp_19_addr` | output | `[45:0]` |
| `io_pmp_19_mask` | output | `[47:0]` |
| `io_pmp_20_cfg_l` | output | `1` |
| `io_pmp_20_cfg_a` | output | `[1:0]` |
| `io_pmp_20_cfg_x` | output | `1` |
| `io_pmp_20_cfg_w` | output | `1` |
| `io_pmp_20_cfg_r` | output | `1` |
| `io_pmp_20_addr` | output | `[45:0]` |
| `io_pmp_20_mask` | output | `[47:0]` |
| `io_pmp_21_cfg_l` | output | `1` |
| `io_pmp_21_cfg_a` | output | `[1:0]` |
| `io_pmp_21_cfg_x` | output | `1` |
| `io_pmp_21_cfg_w` | output | `1` |
| `io_pmp_21_cfg_r` | output | `1` |
| `io_pmp_21_addr` | output | `[45:0]` |
| `io_pmp_21_mask` | output | `[47:0]` |
| `io_pmp_22_cfg_l` | output | `1` |
| `io_pmp_22_cfg_a` | output | `[1:0]` |
| `io_pmp_22_cfg_x` | output | `1` |
| `io_pmp_22_cfg_w` | output | `1` |
| `io_pmp_22_cfg_r` | output | `1` |
| `io_pmp_22_addr` | output | `[45:0]` |
| `io_pmp_22_mask` | output | `[47:0]` |
| `io_pmp_23_cfg_l` | output | `1` |
| `io_pmp_23_cfg_a` | output | `[1:0]` |
| `io_pmp_23_cfg_x` | output | `1` |
| `io_pmp_23_cfg_w` | output | `1` |
| `io_pmp_23_cfg_r` | output | `1` |
| `io_pmp_23_addr` | output | `[45:0]` |
| `io_pmp_23_mask` | output | `[47:0]` |
| `io_pmp_24_cfg_l` | output | `1` |
| `io_pmp_24_cfg_a` | output | `[1:0]` |
| `io_pmp_24_cfg_x` | output | `1` |
| `io_pmp_24_cfg_w` | output | `1` |
| `io_pmp_24_cfg_r` | output | `1` |
| `io_pmp_24_addr` | output | `[45:0]` |
| `io_pmp_24_mask` | output | `[47:0]` |
| `io_pmp_25_cfg_l` | output | `1` |
| `io_pmp_25_cfg_a` | output | `[1:0]` |
| `io_pmp_25_cfg_x` | output | `1` |
| `io_pmp_25_cfg_w` | output | `1` |
| `io_pmp_25_cfg_r` | output | `1` |
| `io_pmp_25_addr` | output | `[45:0]` |
| `io_pmp_25_mask` | output | `[47:0]` |
| `io_pmp_26_cfg_l` | output | `1` |
| `io_pmp_26_cfg_a` | output | `[1:0]` |
| `io_pmp_26_cfg_x` | output | `1` |
| `io_pmp_26_cfg_w` | output | `1` |
| `io_pmp_26_cfg_r` | output | `1` |
| `io_pmp_26_addr` | output | `[45:0]` |
| `io_pmp_26_mask` | output | `[47:0]` |
| `io_pmp_27_cfg_l` | output | `1` |
| `io_pmp_27_cfg_a` | output | `[1:0]` |
| `io_pmp_27_cfg_x` | output | `1` |
| `io_pmp_27_cfg_w` | output | `1` |
| `io_pmp_27_cfg_r` | output | `1` |
| `io_pmp_27_addr` | output | `[45:0]` |
| `io_pmp_27_mask` | output | `[47:0]` |
| `io_pmp_28_cfg_l` | output | `1` |
| `io_pmp_28_cfg_a` | output | `[1:0]` |
| `io_pmp_28_cfg_x` | output | `1` |
| `io_pmp_28_cfg_w` | output | `1` |
| `io_pmp_28_cfg_r` | output | `1` |
| `io_pmp_28_addr` | output | `[45:0]` |
| `io_pmp_28_mask` | output | `[47:0]` |
| `io_pmp_29_cfg_l` | output | `1` |
| `io_pmp_29_cfg_a` | output | `[1:0]` |
| `io_pmp_29_cfg_x` | output | `1` |
| `io_pmp_29_cfg_w` | output | `1` |
| `io_pmp_29_cfg_r` | output | `1` |
| `io_pmp_29_addr` | output | `[45:0]` |
| `io_pmp_29_mask` | output | `[47:0]` |
| `io_pmp_30_cfg_l` | output | `1` |
| `io_pmp_30_cfg_a` | output | `[1:0]` |
| `io_pmp_30_cfg_x` | output | `1` |
| `io_pmp_30_cfg_w` | output | `1` |
| `io_pmp_30_cfg_r` | output | `1` |
| `io_pmp_30_addr` | output | `[45:0]` |
| `io_pmp_30_mask` | output | `[47:0]` |
| `io_pmp_31_cfg_l` | output | `1` |
| `io_pmp_31_cfg_a` | output | `[1:0]` |
| `io_pmp_31_cfg_x` | output | `1` |
| `io_pmp_31_cfg_w` | output | `1` |
| `io_pmp_31_cfg_r` | output | `1` |
| `io_pmp_31_addr` | output | `[45:0]` |
| `io_pmp_31_mask` | output | `[47:0]` |
| `io_pma_0_cfg_c` | output | `1` |
| `io_pma_0_cfg_atomic` | output | `1` |
| `io_pma_0_cfg_a` | output | `[1:0]` |
| `io_pma_0_cfg_x` | output | `1` |
| `io_pma_0_cfg_w` | output | `1` |
| `io_pma_0_cfg_r` | output | `1` |
| `io_pma_0_addr` | output | `[45:0]` |
| `io_pma_0_mask` | output | `[47:0]` |
| `io_pma_1_cfg_c` | output | `1` |
| `io_pma_1_cfg_atomic` | output | `1` |
| `io_pma_1_cfg_a` | output | `[1:0]` |
| `io_pma_1_cfg_x` | output | `1` |
| `io_pma_1_cfg_w` | output | `1` |
| `io_pma_1_cfg_r` | output | `1` |
| `io_pma_1_addr` | output | `[45:0]` |
| `io_pma_1_mask` | output | `[47:0]` |
| `io_pma_2_cfg_c` | output | `1` |
| `io_pma_2_cfg_atomic` | output | `1` |
| `io_pma_2_cfg_a` | output | `[1:0]` |
| `io_pma_2_cfg_x` | output | `1` |
| `io_pma_2_cfg_w` | output | `1` |
| `io_pma_2_cfg_r` | output | `1` |
| `io_pma_2_addr` | output | `[45:0]` |
| `io_pma_2_mask` | output | `[47:0]` |
| `io_pma_3_cfg_c` | output | `1` |
| `io_pma_3_cfg_atomic` | output | `1` |
| `io_pma_3_cfg_a` | output | `[1:0]` |
| `io_pma_3_cfg_x` | output | `1` |
| `io_pma_3_cfg_w` | output | `1` |
| `io_pma_3_cfg_r` | output | `1` |
| `io_pma_3_addr` | output | `[45:0]` |
| `io_pma_3_mask` | output | `[47:0]` |
| `io_pma_4_cfg_c` | output | `1` |
| `io_pma_4_cfg_atomic` | output | `1` |
| `io_pma_4_cfg_a` | output | `[1:0]` |
| `io_pma_4_cfg_x` | output | `1` |
| `io_pma_4_cfg_w` | output | `1` |
| `io_pma_4_cfg_r` | output | `1` |
| `io_pma_4_addr` | output | `[45:0]` |
| `io_pma_4_mask` | output | `[47:0]` |
| `io_pma_5_cfg_c` | output | `1` |
| `io_pma_5_cfg_atomic` | output | `1` |
| `io_pma_5_cfg_a` | output | `[1:0]` |
| `io_pma_5_cfg_x` | output | `1` |
| `io_pma_5_cfg_w` | output | `1` |
| `io_pma_5_cfg_r` | output | `1` |
| `io_pma_5_addr` | output | `[45:0]` |
| `io_pma_5_mask` | output | `[47:0]` |
| `io_pma_6_cfg_c` | output | `1` |
| `io_pma_6_cfg_atomic` | output | `1` |
| `io_pma_6_cfg_a` | output | `[1:0]` |
| `io_pma_6_cfg_x` | output | `1` |
| `io_pma_6_cfg_w` | output | `1` |
| `io_pma_6_cfg_r` | output | `1` |
| `io_pma_6_addr` | output | `[45:0]` |
| `io_pma_6_mask` | output | `[47:0]` |
| `io_pma_7_cfg_c` | output | `1` |
| `io_pma_7_cfg_atomic` | output | `1` |
| `io_pma_7_cfg_a` | output | `[1:0]` |
| `io_pma_7_cfg_x` | output | `1` |
| `io_pma_7_cfg_w` | output | `1` |
| `io_pma_7_cfg_r` | output | `1` |
| `io_pma_7_addr` | output | `[45:0]` |
| `io_pma_7_mask` | output | `[47:0]` |
| `io_pma_8_cfg_c` | output | `1` |
| `io_pma_8_cfg_atomic` | output | `1` |
| `io_pma_8_cfg_a` | output | `[1:0]` |
| `io_pma_8_cfg_x` | output | `1` |
| `io_pma_8_cfg_w` | output | `1` |
| `io_pma_8_cfg_r` | output | `1` |
| `io_pma_8_addr` | output | `[45:0]` |
| `io_pma_8_mask` | output | `[47:0]` |
| `io_pma_9_cfg_c` | output | `1` |
| `io_pma_9_cfg_atomic` | output | `1` |
| `io_pma_9_cfg_a` | output | `[1:0]` |
| `io_pma_9_cfg_x` | output | `1` |
| `io_pma_9_cfg_w` | output | `1` |
| `io_pma_9_cfg_r` | output | `1` |
| `io_pma_9_addr` | output | `[45:0]` |
| `io_pma_9_mask` | output | `[47:0]` |
| `io_pma_10_cfg_c` | output | `1` |
| `io_pma_10_cfg_atomic` | output | `1` |
| `io_pma_10_cfg_a` | output | `[1:0]` |
| `io_pma_10_cfg_x` | output | `1` |
| `io_pma_10_cfg_w` | output | `1` |
| `io_pma_10_cfg_r` | output | `1` |
| `io_pma_10_addr` | output | `[45:0]` |
| `io_pma_10_mask` | output | `[47:0]` |
| `io_pma_11_cfg_c` | output | `1` |
| `io_pma_11_cfg_atomic` | output | `1` |
| `io_pma_11_cfg_a` | output | `[1:0]` |
| `io_pma_11_cfg_x` | output | `1` |
| `io_pma_11_cfg_w` | output | `1` |
| `io_pma_11_cfg_r` | output | `1` |
| `io_pma_11_addr` | output | `[45:0]` |
| `io_pma_11_mask` | output | `[47:0]` |
| `io_pma_12_cfg_c` | output | `1` |
| `io_pma_12_cfg_atomic` | output | `1` |
| `io_pma_12_cfg_a` | output | `[1:0]` |
| `io_pma_12_cfg_x` | output | `1` |
| `io_pma_12_cfg_w` | output | `1` |
| `io_pma_12_cfg_r` | output | `1` |
| `io_pma_12_addr` | output | `[45:0]` |
| `io_pma_12_mask` | output | `[47:0]` |
| `io_pma_13_cfg_c` | output | `1` |
| `io_pma_13_cfg_atomic` | output | `1` |
| `io_pma_13_cfg_a` | output | `[1:0]` |
| `io_pma_13_cfg_x` | output | `1` |
| `io_pma_13_cfg_w` | output | `1` |
| `io_pma_13_cfg_r` | output | `1` |
| `io_pma_13_addr` | output | `[45:0]` |
| `io_pma_13_mask` | output | `[47:0]` |
| `io_pma_14_cfg_c` | output | `1` |
| `io_pma_14_cfg_atomic` | output | `1` |
| `io_pma_14_cfg_a` | output | `[1:0]` |
| `io_pma_14_cfg_x` | output | `1` |
| `io_pma_14_cfg_w` | output | `1` |
| `io_pma_14_cfg_r` | output | `1` |
| `io_pma_14_addr` | output | `[45:0]` |
| `io_pma_14_mask` | output | `[47:0]` |
| `io_pma_15_cfg_c` | output | `1` |
| `io_pma_15_cfg_atomic` | output | `1` |
| `io_pma_15_cfg_a` | output | `[1:0]` |
| `io_pma_15_cfg_x` | output | `1` |
| `io_pma_15_cfg_w` | output | `1` |
| `io_pma_15_cfg_r` | output | `1` |
| `io_pma_15_addr` | output | `[45:0]` |
| `io_pma_15_mask` | output | `[47:0]` |
| `io_pma_16_cfg_c` | output | `1` |
| `io_pma_16_cfg_atomic` | output | `1` |
| `io_pma_16_cfg_a` | output | `[1:0]` |
| `io_pma_16_cfg_x` | output | `1` |
| `io_pma_16_cfg_w` | output | `1` |
| `io_pma_16_cfg_r` | output | `1` |
| `io_pma_16_addr` | output | `[45:0]` |
| `io_pma_16_mask` | output | `[47:0]` |
| `io_pma_17_cfg_c` | output | `1` |
| `io_pma_17_cfg_atomic` | output | `1` |
| `io_pma_17_cfg_a` | output | `[1:0]` |
| `io_pma_17_cfg_x` | output | `1` |
| `io_pma_17_cfg_w` | output | `1` |
| `io_pma_17_cfg_r` | output | `1` |
| `io_pma_17_addr` | output | `[45:0]` |
| `io_pma_17_mask` | output | `[47:0]` |
| `io_pma_18_cfg_c` | output | `1` |
| `io_pma_18_cfg_atomic` | output | `1` |
| `io_pma_18_cfg_a` | output | `[1:0]` |
| `io_pma_18_cfg_x` | output | `1` |
| `io_pma_18_cfg_w` | output | `1` |
| `io_pma_18_cfg_r` | output | `1` |
| `io_pma_18_addr` | output | `[45:0]` |
| `io_pma_18_mask` | output | `[47:0]` |
| `io_pma_19_cfg_c` | output | `1` |
| `io_pma_19_cfg_atomic` | output | `1` |
| `io_pma_19_cfg_a` | output | `[1:0]` |
| `io_pma_19_cfg_x` | output | `1` |
| `io_pma_19_cfg_w` | output | `1` |
| `io_pma_19_cfg_r` | output | `1` |
| `io_pma_19_addr` | output | `[45:0]` |
| `io_pma_19_mask` | output | `[47:0]` |
| `io_pma_20_cfg_c` | output | `1` |
| `io_pma_20_cfg_atomic` | output | `1` |
| `io_pma_20_cfg_a` | output | `[1:0]` |
| `io_pma_20_cfg_x` | output | `1` |
| `io_pma_20_cfg_w` | output | `1` |
| `io_pma_20_cfg_r` | output | `1` |
| `io_pma_20_addr` | output | `[45:0]` |
| `io_pma_20_mask` | output | `[47:0]` |
| `io_pma_21_cfg_c` | output | `1` |
| `io_pma_21_cfg_atomic` | output | `1` |
| `io_pma_21_cfg_a` | output | `[1:0]` |
| `io_pma_21_cfg_x` | output | `1` |
| `io_pma_21_cfg_w` | output | `1` |
| `io_pma_21_cfg_r` | output | `1` |
| `io_pma_21_addr` | output | `[45:0]` |
| `io_pma_21_mask` | output | `[47:0]` |
| `io_pma_22_cfg_c` | output | `1` |
| `io_pma_22_cfg_atomic` | output | `1` |
| `io_pma_22_cfg_a` | output | `[1:0]` |
| `io_pma_22_cfg_x` | output | `1` |
| `io_pma_22_cfg_w` | output | `1` |
| `io_pma_22_cfg_r` | output | `1` |
| `io_pma_22_addr` | output | `[45:0]` |
| `io_pma_22_mask` | output | `[47:0]` |
| `io_pma_23_cfg_c` | output | `1` |
| `io_pma_23_cfg_atomic` | output | `1` |
| `io_pma_23_cfg_a` | output | `[1:0]` |
| `io_pma_23_cfg_x` | output | `1` |
| `io_pma_23_cfg_w` | output | `1` |
| `io_pma_23_cfg_r` | output | `1` |
| `io_pma_23_addr` | output | `[45:0]` |
| `io_pma_23_mask` | output | `[47:0]` |
| `io_pma_24_cfg_c` | output | `1` |
| `io_pma_24_cfg_atomic` | output | `1` |
| `io_pma_24_cfg_a` | output | `[1:0]` |
| `io_pma_24_cfg_x` | output | `1` |
| `io_pma_24_cfg_w` | output | `1` |
| `io_pma_24_cfg_r` | output | `1` |
| `io_pma_24_addr` | output | `[45:0]` |
| `io_pma_24_mask` | output | `[47:0]` |
| `io_pma_25_cfg_c` | output | `1` |
| `io_pma_25_cfg_atomic` | output | `1` |
| `io_pma_25_cfg_a` | output | `[1:0]` |
| `io_pma_25_cfg_x` | output | `1` |
| `io_pma_25_cfg_w` | output | `1` |
| `io_pma_25_cfg_r` | output | `1` |
| `io_pma_25_addr` | output | `[45:0]` |
| `io_pma_25_mask` | output | `[47:0]` |
| `io_pma_26_cfg_c` | output | `1` |
| `io_pma_26_cfg_atomic` | output | `1` |
| `io_pma_26_cfg_a` | output | `[1:0]` |
| `io_pma_26_cfg_x` | output | `1` |
| `io_pma_26_cfg_w` | output | `1` |
| `io_pma_26_cfg_r` | output | `1` |
| `io_pma_26_addr` | output | `[45:0]` |
| `io_pma_26_mask` | output | `[47:0]` |
| `io_pma_27_cfg_c` | output | `1` |
| `io_pma_27_cfg_atomic` | output | `1` |
| `io_pma_27_cfg_a` | output | `[1:0]` |
| `io_pma_27_cfg_x` | output | `1` |
| `io_pma_27_cfg_w` | output | `1` |
| `io_pma_27_cfg_r` | output | `1` |
| `io_pma_27_addr` | output | `[45:0]` |
| `io_pma_27_mask` | output | `[47:0]` |
| `io_pma_28_cfg_c` | output | `1` |
| `io_pma_28_cfg_atomic` | output | `1` |
| `io_pma_28_cfg_a` | output | `[1:0]` |
| `io_pma_28_cfg_x` | output | `1` |
| `io_pma_28_cfg_w` | output | `1` |
| `io_pma_28_cfg_r` | output | `1` |
| `io_pma_28_addr` | output | `[45:0]` |
| `io_pma_28_mask` | output | `[47:0]` |
| `io_pma_29_cfg_c` | output | `1` |
| `io_pma_29_cfg_atomic` | output | `1` |
| `io_pma_29_cfg_a` | output | `[1:0]` |
| `io_pma_29_cfg_x` | output | `1` |
| `io_pma_29_cfg_w` | output | `1` |
| `io_pma_29_cfg_r` | output | `1` |
| `io_pma_29_addr` | output | `[45:0]` |
| `io_pma_29_mask` | output | `[47:0]` |
| `io_pma_30_cfg_c` | output | `1` |
| `io_pma_30_cfg_atomic` | output | `1` |
| `io_pma_30_cfg_a` | output | `[1:0]` |
| `io_pma_30_cfg_x` | output | `1` |
| `io_pma_30_cfg_w` | output | `1` |
| `io_pma_30_cfg_r` | output | `1` |
| `io_pma_30_addr` | output | `[45:0]` |
| `io_pma_30_mask` | output | `[47:0]` |
| `io_pma_31_cfg_c` | output | `1` |
| `io_pma_31_cfg_atomic` | output | `1` |
| `io_pma_31_cfg_a` | output | `[1:0]` |
| `io_pma_31_cfg_x` | output | `1` |
| `io_pma_31_cfg_w` | output | `1` |
| `io_pma_31_cfg_r` | output | `1` |
| `io_pma_31_addr` | output | `[45:0]` |
| `io_pma_31_mask` | output | `[47:0]` |

## 静态状态

已完成本轮端口存在性、方向、位宽、枚举来源、有效门控、lane 和当前实例接线检查。条件不含历史状态或内部状态。module_vector 已完成本轮独立静态复查，实际修复记录见 `../module_review_translation.md`；未实现覆盖模型、未运行仿真，不宣称条件已命中。

## 独立复查与统一采样门控

本文件的正式条件在 `MemBlock.clock` 上升沿更新前采样；`MemBlock.reset==0` 且当前观察实例的 `reset==0`，参与表达式的端口没有 X/Z 时才记录。多实例分别采集，当前 IO 事件不解释为未记录的历史过程。

[本模块独立复查记录](../module_review_translation.md)。当前有效/排除条目以正式 catalog 和最终汇总为准；复查记录中的数量保留各轮核验时点。
