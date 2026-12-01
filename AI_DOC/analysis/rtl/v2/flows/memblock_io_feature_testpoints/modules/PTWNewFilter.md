# PTWNewFilter 翻译与保护 IO 特性

版本：V2；分支 mem_ut_uvm_v2；日期：2026-11-29。汇集 8 路数据侧页表查询，共享一个 L2TLB 请求出口；把返回路由到 load、store、预取组，并向 load 给出可重放提示。

## 功能边界与来源

- Scala 主要来源：`src/main/scala/xiangshan/cache/mmu/Repeater.scala:338-440; src/main/scala/xiangshan/mem/MemBlock.scala:694-794`。
- 生成 Verilog 准则：`build/rtl/PTWNewFilter.sv`，SHA-256：`2c3f389ad7f94ce03e20d6492615dc05265419c48e22e1006d09551b00f1b1f0`。
- MemBlock 一级实例：`inner_dtlbRepeater`（`build/rtl/MemBlock.sv:24070`）。

只分析这些模块自己的 IO；不读其内部寄存器、状态机或二级端口。正式条件是当前时钟沿更新前 IO 组合，均显式排除 reset；未知值不计命中。valid-only 接口只称请求/报告出现，不补造 ready。条件和预期行为分列，命中不代表实现正确。

## 编码与合法性

TlbCmd：read=0、write=1、exec=2、atom_read=4、atom_write=5、read_exec=7，定义见 MMUBundle.scala:416–433。s2xlate=0 普通地址空间、1 仅 VS、2 仅 G、3 两阶段，见 MMUConst.scala:141–144。PBMT=0 采用 PMA、1 NC、2 IO，3 保留。页表 level=0/1/2/3 是 4 KiB/2 MiB/1 GiB/512 GiB 层级，异常和阶段有效性仍须独立检查。PMP/PMA A=0 关闭、1 TOR、3 NAPOT；当前 4 KiB 粒度不保留 NA4。

跨拍正确性由独立 checker 关联。没有用历史 valid 门控当前结果，也没有把当前 CSR 输入当作已经延迟生效的事务上下文。非法/配置裁剪场景不进入正向动态覆盖分母。

## 实际路由边界

输入 0/1/2/3 属 load 组，4/5 属 store，6/7 属 prefetch。输入没有 ready；共享输出 io_ptw_req_0 有 ready。回填只保留 vector_0/4/6，而非八个独立 vector 位。hint 仅有 0/1/2 三个 load 请求 ID/full 与一个 resp.valid。sfence 只保留 valid，没有 addr/id/hv/hg，因此分类在 TLB 家族完成。内部去重、过滤队列满、等待项个数均不由当前 IO 唯一确定，不作为本层特性。

## 输入请求

| 稳定编号 | 通俗特性 | 完整当前 IO condition | 预期行为（单独检查） | 边界 |
|---|---|---|---|---|
| PTWF-IN0 | 页表过滤器通道 0 请求出现 | `!reset && (io_tlb_req_0_valid)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 0..3 load，4..5 store，6..7 prefetch；没有输入 ready，不能称已分配过滤项。 |
| PTWF-IN0-S0 | 通道 0 请求阶段编码 0 | `!reset && (io_tlb_req_0_valid && io_tlb_req_0_bits_s2xlate == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-IN0-S1 | 通道 0 请求阶段编码 1 | `!reset && (io_tlb_req_0_valid && io_tlb_req_0_bits_s2xlate == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-IN0-S2 | 通道 0 请求阶段编码 2 | `!reset && (io_tlb_req_0_valid && io_tlb_req_0_bits_s2xlate == 2'd2)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-IN0-S3 | 通道 0 请求阶段编码 3 | `!reset && (io_tlb_req_0_valid && io_tlb_req_0_bits_s2xlate == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-IN1 | 页表过滤器通道 1 请求出现 | `!reset && (io_tlb_req_1_valid)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 0..3 load，4..5 store，6..7 prefetch；没有输入 ready，不能称已分配过滤项。 |
| PTWF-IN1-S0 | 通道 1 请求阶段编码 0 | `!reset && (io_tlb_req_1_valid && io_tlb_req_1_bits_s2xlate == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-IN1-S1 | 通道 1 请求阶段编码 1 | `!reset && (io_tlb_req_1_valid && io_tlb_req_1_bits_s2xlate == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-IN1-S2 | 通道 1 请求阶段编码 2 | `!reset && (io_tlb_req_1_valid && io_tlb_req_1_bits_s2xlate == 2'd2)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-IN1-S3 | 通道 1 请求阶段编码 3 | `!reset && (io_tlb_req_1_valid && io_tlb_req_1_bits_s2xlate == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-IN2 | 页表过滤器通道 2 请求出现 | `!reset && (io_tlb_req_2_valid)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 0..3 load，4..5 store，6..7 prefetch；没有输入 ready，不能称已分配过滤项。 |
| PTWF-IN2-S0 | 通道 2 请求阶段编码 0 | `!reset && (io_tlb_req_2_valid && io_tlb_req_2_bits_s2xlate == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-IN2-S1 | 通道 2 请求阶段编码 1 | `!reset && (io_tlb_req_2_valid && io_tlb_req_2_bits_s2xlate == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-IN2-S2 | 通道 2 请求阶段编码 2 | `!reset && (io_tlb_req_2_valid && io_tlb_req_2_bits_s2xlate == 2'd2)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-IN2-S3 | 通道 2 请求阶段编码 3 | `!reset && (io_tlb_req_2_valid && io_tlb_req_2_bits_s2xlate == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-IN3 | 页表过滤器通道 3 请求出现 | `!reset && (io_tlb_req_3_valid)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 0..3 load，4..5 store，6..7 prefetch；没有输入 ready，不能称已分配过滤项。 |
| PTWF-IN3-S0 | 通道 3 请求阶段编码 0 | `!reset && (io_tlb_req_3_valid && io_tlb_req_3_bits_s2xlate == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-IN3-S1 | 通道 3 请求阶段编码 1 | `!reset && (io_tlb_req_3_valid && io_tlb_req_3_bits_s2xlate == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-IN3-S2 | 通道 3 请求阶段编码 2 | `!reset && (io_tlb_req_3_valid && io_tlb_req_3_bits_s2xlate == 2'd2)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-IN3-S3 | 通道 3 请求阶段编码 3 | `!reset && (io_tlb_req_3_valid && io_tlb_req_3_bits_s2xlate == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-IN4 | 页表过滤器通道 4 请求出现 | `!reset && (io_tlb_req_4_valid)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 0..3 load，4..5 store，6..7 prefetch；没有输入 ready，不能称已分配过滤项。 |
| PTWF-IN4-S0 | 通道 4 请求阶段编码 0 | `!reset && (io_tlb_req_4_valid && io_tlb_req_4_bits_s2xlate == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-IN4-S1 | 通道 4 请求阶段编码 1 | `!reset && (io_tlb_req_4_valid && io_tlb_req_4_bits_s2xlate == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-IN4-S2 | 通道 4 请求阶段编码 2 | `!reset && (io_tlb_req_4_valid && io_tlb_req_4_bits_s2xlate == 2'd2)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-IN4-S3 | 通道 4 请求阶段编码 3 | `!reset && (io_tlb_req_4_valid && io_tlb_req_4_bits_s2xlate == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-IN5 | 页表过滤器通道 5 请求出现 | `!reset && (io_tlb_req_5_valid)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 0..3 load，4..5 store，6..7 prefetch；没有输入 ready，不能称已分配过滤项。 |
| PTWF-IN5-S0 | 通道 5 请求阶段编码 0 | `!reset && (io_tlb_req_5_valid && io_tlb_req_5_bits_s2xlate == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-IN5-S1 | 通道 5 请求阶段编码 1 | `!reset && (io_tlb_req_5_valid && io_tlb_req_5_bits_s2xlate == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-IN5-S2 | 通道 5 请求阶段编码 2 | `!reset && (io_tlb_req_5_valid && io_tlb_req_5_bits_s2xlate == 2'd2)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-IN5-S3 | 通道 5 请求阶段编码 3 | `!reset && (io_tlb_req_5_valid && io_tlb_req_5_bits_s2xlate == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-IN6 | 页表过滤器通道 6 请求出现 | `!reset && (io_tlb_req_6_valid)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 0..3 load，4..5 store，6..7 prefetch；没有输入 ready，不能称已分配过滤项。 |
| PTWF-IN6-S0 | 通道 6 请求阶段编码 0 | `!reset && (io_tlb_req_6_valid && io_tlb_req_6_bits_s2xlate == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-IN6-S1 | 通道 6 请求阶段编码 1 | `!reset && (io_tlb_req_6_valid && io_tlb_req_6_bits_s2xlate == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-IN6-S2 | 通道 6 请求阶段编码 2 | `!reset && (io_tlb_req_6_valid && io_tlb_req_6_bits_s2xlate == 2'd2)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-IN6-S3 | 通道 6 请求阶段编码 3 | `!reset && (io_tlb_req_6_valid && io_tlb_req_6_bits_s2xlate == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-IN7 | 页表过滤器通道 7 请求出现 | `!reset && (io_tlb_req_7_valid)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 0..3 load，4..5 store，6..7 prefetch；没有输入 ready，不能称已分配过滤项。 |
| PTWF-IN7-S0 | 通道 7 请求阶段编码 0 | `!reset && (io_tlb_req_7_valid && io_tlb_req_7_bits_s2xlate == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-IN7-S1 | 通道 7 请求阶段编码 1 | `!reset && (io_tlb_req_7_valid && io_tlb_req_7_bits_s2xlate == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-IN7-S2 | 通道 7 请求阶段编码 2 | `!reset && (io_tlb_req_7_valid && io_tlb_req_7_bits_s2xlate == 2'd2)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-IN7-S3 | 通道 7 请求阶段编码 3 | `!reset && (io_tlb_req_7_valid && io_tlb_req_7_bits_s2xlate == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |

## 并发请求关系

| 稳定编号 | 通俗特性 | 完整当前 IO condition | 预期行为（单独检查） | 边界 |
|---|---|---|---|---|
| PTWF-PAIR0-1-SAME | 通道 0/1 同拍请求相同 VPN 与阶段 | `!reset && (io_tlb_req_0_valid && io_tlb_req_1_valid && io_tlb_req_0_bits_vpn == io_tlb_req_1_bits_vpn && io_tlb_req_0_bits_s2xlate == io_tlb_req_1_bits_s2xlate)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只覆盖输入地址/阶段相同，不能推断内部已合并，也不证明 ASID/VMID 之外的历史关系。 |
| PTWF-PAIR0-2-SAME | 通道 0/2 同拍请求相同 VPN 与阶段 | `!reset && (io_tlb_req_0_valid && io_tlb_req_2_valid && io_tlb_req_0_bits_vpn == io_tlb_req_2_bits_vpn && io_tlb_req_0_bits_s2xlate == io_tlb_req_2_bits_s2xlate)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只覆盖输入地址/阶段相同，不能推断内部已合并，也不证明 ASID/VMID 之外的历史关系。 |
| PTWF-PAIR1-2-SAME | 通道 1/2 同拍请求相同 VPN 与阶段 | `!reset && (io_tlb_req_1_valid && io_tlb_req_2_valid && io_tlb_req_1_bits_vpn == io_tlb_req_2_bits_vpn && io_tlb_req_1_bits_s2xlate == io_tlb_req_2_bits_s2xlate)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只覆盖输入地址/阶段相同，不能推断内部已合并，也不证明 ASID/VMID 之外的历史关系。 |
| PTWF-PAIR0-3-SAME | 通道 0/3 同拍请求相同 VPN 与阶段 | `!reset && (io_tlb_req_0_valid && io_tlb_req_3_valid && io_tlb_req_0_bits_vpn == io_tlb_req_3_bits_vpn && io_tlb_req_0_bits_s2xlate == io_tlb_req_3_bits_s2xlate)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只覆盖输入地址/阶段相同，不能推断内部已合并，也不证明 ASID/VMID 之外的历史关系。 |
| PTWF-PAIR1-3-SAME | 通道 1/3 同拍请求相同 VPN 与阶段 | `!reset && (io_tlb_req_1_valid && io_tlb_req_3_valid && io_tlb_req_1_bits_vpn == io_tlb_req_3_bits_vpn && io_tlb_req_1_bits_s2xlate == io_tlb_req_3_bits_s2xlate)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只覆盖输入地址/阶段相同，不能推断内部已合并，也不证明 ASID/VMID 之外的历史关系。 |
| PTWF-PAIR2-3-SAME | 通道 2/3 同拍请求相同 VPN 与阶段 | `!reset && (io_tlb_req_2_valid && io_tlb_req_3_valid && io_tlb_req_2_bits_vpn == io_tlb_req_3_bits_vpn && io_tlb_req_2_bits_s2xlate == io_tlb_req_3_bits_s2xlate)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只覆盖输入地址/阶段相同，不能推断内部已合并，也不证明 ASID/VMID 之外的历史关系。 |
| PTWF-PAIR0-4-SAME | 通道 0/4 同拍请求相同 VPN 与阶段 | `!reset && (io_tlb_req_0_valid && io_tlb_req_4_valid && io_tlb_req_0_bits_vpn == io_tlb_req_4_bits_vpn && io_tlb_req_0_bits_s2xlate == io_tlb_req_4_bits_s2xlate)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只覆盖输入地址/阶段相同，不能推断内部已合并，也不证明 ASID/VMID 之外的历史关系。 |
| PTWF-PAIR1-4-SAME | 通道 1/4 同拍请求相同 VPN 与阶段 | `!reset && (io_tlb_req_1_valid && io_tlb_req_4_valid && io_tlb_req_1_bits_vpn == io_tlb_req_4_bits_vpn && io_tlb_req_1_bits_s2xlate == io_tlb_req_4_bits_s2xlate)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只覆盖输入地址/阶段相同，不能推断内部已合并，也不证明 ASID/VMID 之外的历史关系。 |
| PTWF-PAIR2-4-SAME | 通道 2/4 同拍请求相同 VPN 与阶段 | `!reset && (io_tlb_req_2_valid && io_tlb_req_4_valid && io_tlb_req_2_bits_vpn == io_tlb_req_4_bits_vpn && io_tlb_req_2_bits_s2xlate == io_tlb_req_4_bits_s2xlate)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只覆盖输入地址/阶段相同，不能推断内部已合并，也不证明 ASID/VMID 之外的历史关系。 |
| PTWF-PAIR3-4-SAME | 通道 3/4 同拍请求相同 VPN 与阶段 | `!reset && (io_tlb_req_3_valid && io_tlb_req_4_valid && io_tlb_req_3_bits_vpn == io_tlb_req_4_bits_vpn && io_tlb_req_3_bits_s2xlate == io_tlb_req_4_bits_s2xlate)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只覆盖输入地址/阶段相同，不能推断内部已合并，也不证明 ASID/VMID 之外的历史关系。 |
| PTWF-PAIR0-5-SAME | 通道 0/5 同拍请求相同 VPN 与阶段 | `!reset && (io_tlb_req_0_valid && io_tlb_req_5_valid && io_tlb_req_0_bits_vpn == io_tlb_req_5_bits_vpn && io_tlb_req_0_bits_s2xlate == io_tlb_req_5_bits_s2xlate)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只覆盖输入地址/阶段相同，不能推断内部已合并，也不证明 ASID/VMID 之外的历史关系。 |
| PTWF-PAIR1-5-SAME | 通道 1/5 同拍请求相同 VPN 与阶段 | `!reset && (io_tlb_req_1_valid && io_tlb_req_5_valid && io_tlb_req_1_bits_vpn == io_tlb_req_5_bits_vpn && io_tlb_req_1_bits_s2xlate == io_tlb_req_5_bits_s2xlate)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只覆盖输入地址/阶段相同，不能推断内部已合并，也不证明 ASID/VMID 之外的历史关系。 |
| PTWF-PAIR2-5-SAME | 通道 2/5 同拍请求相同 VPN 与阶段 | `!reset && (io_tlb_req_2_valid && io_tlb_req_5_valid && io_tlb_req_2_bits_vpn == io_tlb_req_5_bits_vpn && io_tlb_req_2_bits_s2xlate == io_tlb_req_5_bits_s2xlate)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只覆盖输入地址/阶段相同，不能推断内部已合并，也不证明 ASID/VMID 之外的历史关系。 |
| PTWF-PAIR3-5-SAME | 通道 3/5 同拍请求相同 VPN 与阶段 | `!reset && (io_tlb_req_3_valid && io_tlb_req_5_valid && io_tlb_req_3_bits_vpn == io_tlb_req_5_bits_vpn && io_tlb_req_3_bits_s2xlate == io_tlb_req_5_bits_s2xlate)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只覆盖输入地址/阶段相同，不能推断内部已合并，也不证明 ASID/VMID 之外的历史关系。 |
| PTWF-PAIR4-5-SAME | 通道 4/5 同拍请求相同 VPN 与阶段 | `!reset && (io_tlb_req_4_valid && io_tlb_req_5_valid && io_tlb_req_4_bits_vpn == io_tlb_req_5_bits_vpn && io_tlb_req_4_bits_s2xlate == io_tlb_req_5_bits_s2xlate)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只覆盖输入地址/阶段相同，不能推断内部已合并，也不证明 ASID/VMID 之外的历史关系。 |
| PTWF-PAIR0-6-SAME | 通道 0/6 同拍请求相同 VPN 与阶段 | `!reset && (io_tlb_req_0_valid && io_tlb_req_6_valid && io_tlb_req_0_bits_vpn == io_tlb_req_6_bits_vpn && io_tlb_req_0_bits_s2xlate == io_tlb_req_6_bits_s2xlate)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只覆盖输入地址/阶段相同，不能推断内部已合并，也不证明 ASID/VMID 之外的历史关系。 |
| PTWF-PAIR1-6-SAME | 通道 1/6 同拍请求相同 VPN 与阶段 | `!reset && (io_tlb_req_1_valid && io_tlb_req_6_valid && io_tlb_req_1_bits_vpn == io_tlb_req_6_bits_vpn && io_tlb_req_1_bits_s2xlate == io_tlb_req_6_bits_s2xlate)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只覆盖输入地址/阶段相同，不能推断内部已合并，也不证明 ASID/VMID 之外的历史关系。 |
| PTWF-PAIR2-6-SAME | 通道 2/6 同拍请求相同 VPN 与阶段 | `!reset && (io_tlb_req_2_valid && io_tlb_req_6_valid && io_tlb_req_2_bits_vpn == io_tlb_req_6_bits_vpn && io_tlb_req_2_bits_s2xlate == io_tlb_req_6_bits_s2xlate)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只覆盖输入地址/阶段相同，不能推断内部已合并，也不证明 ASID/VMID 之外的历史关系。 |
| PTWF-PAIR3-6-SAME | 通道 3/6 同拍请求相同 VPN 与阶段 | `!reset && (io_tlb_req_3_valid && io_tlb_req_6_valid && io_tlb_req_3_bits_vpn == io_tlb_req_6_bits_vpn && io_tlb_req_3_bits_s2xlate == io_tlb_req_6_bits_s2xlate)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只覆盖输入地址/阶段相同，不能推断内部已合并，也不证明 ASID/VMID 之外的历史关系。 |
| PTWF-PAIR4-6-SAME | 通道 4/6 同拍请求相同 VPN 与阶段 | `!reset && (io_tlb_req_4_valid && io_tlb_req_6_valid && io_tlb_req_4_bits_vpn == io_tlb_req_6_bits_vpn && io_tlb_req_4_bits_s2xlate == io_tlb_req_6_bits_s2xlate)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只覆盖输入地址/阶段相同，不能推断内部已合并，也不证明 ASID/VMID 之外的历史关系。 |
| PTWF-PAIR5-6-SAME | 通道 5/6 同拍请求相同 VPN 与阶段 | `!reset && (io_tlb_req_5_valid && io_tlb_req_6_valid && io_tlb_req_5_bits_vpn == io_tlb_req_6_bits_vpn && io_tlb_req_5_bits_s2xlate == io_tlb_req_6_bits_s2xlate)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只覆盖输入地址/阶段相同，不能推断内部已合并，也不证明 ASID/VMID 之外的历史关系。 |
| PTWF-PAIR0-7-SAME | 通道 0/7 同拍请求相同 VPN 与阶段 | `!reset && (io_tlb_req_0_valid && io_tlb_req_7_valid && io_tlb_req_0_bits_vpn == io_tlb_req_7_bits_vpn && io_tlb_req_0_bits_s2xlate == io_tlb_req_7_bits_s2xlate)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只覆盖输入地址/阶段相同，不能推断内部已合并，也不证明 ASID/VMID 之外的历史关系。 |
| PTWF-PAIR1-7-SAME | 通道 1/7 同拍请求相同 VPN 与阶段 | `!reset && (io_tlb_req_1_valid && io_tlb_req_7_valid && io_tlb_req_1_bits_vpn == io_tlb_req_7_bits_vpn && io_tlb_req_1_bits_s2xlate == io_tlb_req_7_bits_s2xlate)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只覆盖输入地址/阶段相同，不能推断内部已合并，也不证明 ASID/VMID 之外的历史关系。 |
| PTWF-PAIR2-7-SAME | 通道 2/7 同拍请求相同 VPN 与阶段 | `!reset && (io_tlb_req_2_valid && io_tlb_req_7_valid && io_tlb_req_2_bits_vpn == io_tlb_req_7_bits_vpn && io_tlb_req_2_bits_s2xlate == io_tlb_req_7_bits_s2xlate)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只覆盖输入地址/阶段相同，不能推断内部已合并，也不证明 ASID/VMID 之外的历史关系。 |
| PTWF-PAIR3-7-SAME | 通道 3/7 同拍请求相同 VPN 与阶段 | `!reset && (io_tlb_req_3_valid && io_tlb_req_7_valid && io_tlb_req_3_bits_vpn == io_tlb_req_7_bits_vpn && io_tlb_req_3_bits_s2xlate == io_tlb_req_7_bits_s2xlate)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只覆盖输入地址/阶段相同，不能推断内部已合并，也不证明 ASID/VMID 之外的历史关系。 |
| PTWF-PAIR4-7-SAME | 通道 4/7 同拍请求相同 VPN 与阶段 | `!reset && (io_tlb_req_4_valid && io_tlb_req_7_valid && io_tlb_req_4_bits_vpn == io_tlb_req_7_bits_vpn && io_tlb_req_4_bits_s2xlate == io_tlb_req_7_bits_s2xlate)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只覆盖输入地址/阶段相同，不能推断内部已合并，也不证明 ASID/VMID 之外的历史关系。 |
| PTWF-PAIR5-7-SAME | 通道 5/7 同拍请求相同 VPN 与阶段 | `!reset && (io_tlb_req_5_valid && io_tlb_req_7_valid && io_tlb_req_5_bits_vpn == io_tlb_req_7_bits_vpn && io_tlb_req_5_bits_s2xlate == io_tlb_req_7_bits_s2xlate)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只覆盖输入地址/阶段相同，不能推断内部已合并，也不证明 ASID/VMID 之外的历史关系。 |
| PTWF-PAIR6-7-SAME | 通道 6/7 同拍请求相同 VPN 与阶段 | `!reset && (io_tlb_req_6_valid && io_tlb_req_7_valid && io_tlb_req_6_bits_vpn == io_tlb_req_7_bits_vpn && io_tlb_req_6_bits_s2xlate == io_tlb_req_7_bits_s2xlate)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只覆盖输入地址/阶段相同，不能推断内部已合并，也不证明 ASID/VMID 之外的历史关系。 |

## 共享页表交互

| 稳定编号 | 通俗特性 | 完整当前 IO condition | 预期行为（单独检查） | 边界 |
|---|---|---|---|---|
| PTWF-OUT-S0 | 共享页表输出接收阶段编码 0 | `!reset && (io_ptw_req_0_valid && io_ptw_req_0_ready && io_ptw_req_0_bits_s2xlate == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-OUT-S1 | 共享页表输出接收阶段编码 1 | `!reset && (io_ptw_req_0_valid && io_ptw_req_0_ready && io_ptw_req_0_bits_s2xlate == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-OUT-S2 | 共享页表输出接收阶段编码 2 | `!reset && (io_ptw_req_0_valid && io_ptw_req_0_ready && io_ptw_req_0_bits_s2xlate == 2'd2)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-OUT-S3 | 共享页表输出接收阶段编码 3 | `!reset && (io_ptw_req_0_valid && io_ptw_req_0_ready && io_ptw_req_0_bits_s2xlate == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-BACKPRESSURE | 共享页表请求遇到背压 | `!reset && (io_ptw_req_0_valid && !io_ptw_req_0_ready)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |

## 回填与提示

| 稳定编号 | 通俗特性 | 完整当前 IO condition | 预期行为（单独检查） | 边界 |
|---|---|---|---|---|
| PTWF-REFILL0 | 返回路由标记 load 组 | `!reset && (io_tlb_resp_valid && io_tlb_resp_bits_vector_0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只存在 vector_0/4/6，不能为其余 lane 编造向量路由位。 |
| PTWF-GPA0 | load 返回路由携带 getGpa 标志 | `!reset && (io_tlb_resp_valid && io_tlb_resp_bits_vector_0 && io_tlb_resp_bits_getGpa_0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-REFILL4 | 返回路由标记 store 组 | `!reset && (io_tlb_resp_valid && io_tlb_resp_bits_vector_4)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只存在 vector_0/4/6，不能为其余 lane 编造向量路由位。 |
| PTWF-GPA4 | store 返回路由携带 getGpa 标志 | `!reset && (io_tlb_resp_valid && io_tlb_resp_bits_vector_4 && io_tlb_resp_bits_getGpa_4)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-REFILL6 | 返回路由标记 prefetch 组 | `!reset && (io_tlb_resp_valid && io_tlb_resp_bits_vector_6)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只存在 vector_0/4/6，不能为其余 lane 编造向量路由位。 |
| PTWF-GPA6 | prefetch 返回路由携带 getGpa 标志 | `!reset && (io_tlb_resp_valid && io_tlb_resp_bits_vector_6 && io_tlb_resp_bits_getGpa_6)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-RESP-S0 | 有效广播返回阶段编码 0 | `!reset && (io_tlb_resp_valid && io_tlb_resp_bits_data_s2xlate == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-RESP-S1 | 有效广播返回阶段编码 1 | `!reset && (io_tlb_resp_valid && io_tlb_resp_bits_data_s2xlate == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-RESP-S2 | 有效广播返回阶段编码 2 | `!reset && (io_tlb_resp_valid && io_tlb_resp_bits_data_s2xlate == 2'd2)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-RESP-S3 | 有效广播返回阶段编码 3 | `!reset && (io_tlb_resp_valid && io_tlb_resp_bits_data_s2xlate == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-RESP-S1_PF | 有效广播返回报告 s1_pf | `!reset && (io_tlb_resp_valid && io_tlb_resp_bits_data_s1_pf)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-RESP-S1_AF | 有效广播返回报告 s1_af | `!reset && (io_tlb_resp_valid && io_tlb_resp_bits_data_s1_af)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-RESP-S2_GPF | 有效广播返回报告 s2_gpf | `!reset && (io_tlb_resp_valid && io_tlb_resp_bits_data_s2_gpf)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-RESP-S2_GAF | 有效广播返回报告 s2_gaf | `!reset && (io_tlb_resp_valid && io_tlb_resp_bits_data_s2_gaf)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-HINT-FULL0 | load hint 通道 0 报告 full | `!reset && (io_hint_req_0_full)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | full 是独立有效状态；裸 id 没有对应输入 valid，不能单独计为请求接收。 |
| PTWF-HINT-FULL1 | load hint 通道 1 报告 full | `!reset && (io_hint_req_1_full)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | full 是独立有效状态；裸 id 没有对应输入 valid，不能单独计为请求接收。 |
| PTWF-HINT-FULL2 | load hint 通道 2 报告 full | `!reset && (io_hint_req_2_full)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | full 是独立有效状态；裸 id 没有对应输入 valid，不能单独计为请求接收。 |
| PTWF-HINT-REPLAYALL0 | 有效 hint 返回 replay_all=0 | `!reset && (io_hint_resp_valid && io_hint_resp_bits_replay_all == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| PTWF-HINT-REPLAYALL1 | 有效 hint 返回 replay_all=1 | `!reset && (io_hint_resp_valid && io_hint_resp_bits_replay_all == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |

## 失效控制

| 稳定编号 | 通俗特性 | 完整当前 IO condition | 预期行为（单独检查） | 边界 |
|---|---|---|---|---|
| PTWF-FLUSH-IO_SFENCE_VALID | 收到 io_sfence_valid 失效通知 | `!reset && (io_sfence_valid)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 没有 sfence 详细字段端口；不编造 addr/id/hv/hg 分类。 |
| PTWF-FLUSH-IO_CSR_SATP_CHANGED | 收到 io_csr_satp_changed 失效通知 | `!reset && (io_csr_satp_changed)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 没有 sfence 详细字段端口；不编造 addr/id/hv/hg 分类。 |
| PTWF-FLUSH-IO_CSR_VSATP_CHANGED | 收到 io_csr_vsatp_changed 失效通知 | `!reset && (io_csr_vsatp_changed)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 没有 sfence 详细字段端口；不编造 addr/id/hv/hg 分类。 |
| PTWF-FLUSH-IO_CSR_HGATP_CHANGED | 收到 io_csr_hgatp_changed 失效通知 | `!reset && (io_csr_hgatp_changed)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 没有 sfence 详细字段端口；不编造 addr/id/hv/hg 分类。 |
| PTWF-FLUSH-IO_CSR_PRIV_VIRT_CHANGED | 收到 io_csr_priv_virt_changed 失效通知 | `!reset && (io_csr_priv_virt_changed)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 没有 sfence 详细字段端口；不编造 addr/id/hv/hg 分类。 |

## 全部实际端口核对

本表来自生成模块头；字段存在不代表该实例所有可能取值都可达。功能条件只使用上表明确有效的 payload。

### PTWNewFilter

| 真实 Verilog 端口 | 方向 | 位宽 |
|---|---|---|
| `clock` | input | `1` |
| `reset` | input | `1` |
| `io_sfence_valid` | input | `1` |
| `io_csr_satp_asid` | input | `[15:0]` |
| `io_csr_satp_changed` | input | `1` |
| `io_csr_vsatp_asid` | input | `[15:0]` |
| `io_csr_vsatp_changed` | input | `1` |
| `io_csr_hgatp_vmid` | input | `[15:0]` |
| `io_csr_hgatp_changed` | input | `1` |
| `io_csr_priv_virt_changed` | input | `1` |
| `io_tlb_req_0_valid` | input | `1` |
| `io_tlb_req_0_bits_vpn` | input | `[37:0]` |
| `io_tlb_req_0_bits_s2xlate` | input | `[1:0]` |
| `io_tlb_req_0_bits_getGpa` | input | `1` |
| `io_tlb_req_1_valid` | input | `1` |
| `io_tlb_req_1_bits_vpn` | input | `[37:0]` |
| `io_tlb_req_1_bits_s2xlate` | input | `[1:0]` |
| `io_tlb_req_1_bits_getGpa` | input | `1` |
| `io_tlb_req_2_valid` | input | `1` |
| `io_tlb_req_2_bits_vpn` | input | `[37:0]` |
| `io_tlb_req_2_bits_s2xlate` | input | `[1:0]` |
| `io_tlb_req_2_bits_getGpa` | input | `1` |
| `io_tlb_req_3_valid` | input | `1` |
| `io_tlb_req_3_bits_vpn` | input | `[37:0]` |
| `io_tlb_req_3_bits_s2xlate` | input | `[1:0]` |
| `io_tlb_req_3_bits_getGpa` | input | `1` |
| `io_tlb_req_4_valid` | input | `1` |
| `io_tlb_req_4_bits_vpn` | input | `[37:0]` |
| `io_tlb_req_4_bits_s2xlate` | input | `[1:0]` |
| `io_tlb_req_4_bits_getGpa` | input | `1` |
| `io_tlb_req_5_valid` | input | `1` |
| `io_tlb_req_5_bits_vpn` | input | `[37:0]` |
| `io_tlb_req_5_bits_s2xlate` | input | `[1:0]` |
| `io_tlb_req_5_bits_getGpa` | input | `1` |
| `io_tlb_req_6_valid` | input | `1` |
| `io_tlb_req_6_bits_vpn` | input | `[37:0]` |
| `io_tlb_req_6_bits_s2xlate` | input | `[1:0]` |
| `io_tlb_req_6_bits_getGpa` | input | `1` |
| `io_tlb_req_7_valid` | input | `1` |
| `io_tlb_req_7_bits_vpn` | input | `[37:0]` |
| `io_tlb_req_7_bits_s2xlate` | input | `[1:0]` |
| `io_tlb_req_7_bits_getGpa` | input | `1` |
| `io_tlb_resp_valid` | output | `1` |
| `io_tlb_resp_bits_data_s2xlate` | output | `[1:0]` |
| `io_tlb_resp_bits_data_s1_entry_tag` | output | `[34:0]` |
| `io_tlb_resp_bits_data_s1_entry_asid` | output | `[15:0]` |
| `io_tlb_resp_bits_data_s1_entry_vmid` | output | `[13:0]` |
| `io_tlb_resp_bits_data_s1_entry_n` | output | `1` |
| `io_tlb_resp_bits_data_s1_entry_pbmt` | output | `[1:0]` |
| `io_tlb_resp_bits_data_s1_entry_perm_d` | output | `1` |
| `io_tlb_resp_bits_data_s1_entry_perm_a` | output | `1` |
| `io_tlb_resp_bits_data_s1_entry_perm_g` | output | `1` |
| `io_tlb_resp_bits_data_s1_entry_perm_u` | output | `1` |
| `io_tlb_resp_bits_data_s1_entry_perm_x` | output | `1` |
| `io_tlb_resp_bits_data_s1_entry_perm_w` | output | `1` |
| `io_tlb_resp_bits_data_s1_entry_perm_r` | output | `1` |
| `io_tlb_resp_bits_data_s1_entry_level` | output | `[1:0]` |
| `io_tlb_resp_bits_data_s1_entry_v` | output | `1` |
| `io_tlb_resp_bits_data_s1_entry_ppn` | output | `[40:0]` |
| `io_tlb_resp_bits_data_s1_addr_low` | output | `[2:0]` |
| `io_tlb_resp_bits_data_s1_ppn_low_0` | output | `[2:0]` |
| `io_tlb_resp_bits_data_s1_ppn_low_1` | output | `[2:0]` |
| `io_tlb_resp_bits_data_s1_ppn_low_2` | output | `[2:0]` |
| `io_tlb_resp_bits_data_s1_ppn_low_3` | output | `[2:0]` |
| `io_tlb_resp_bits_data_s1_ppn_low_4` | output | `[2:0]` |
| `io_tlb_resp_bits_data_s1_ppn_low_5` | output | `[2:0]` |
| `io_tlb_resp_bits_data_s1_ppn_low_6` | output | `[2:0]` |
| `io_tlb_resp_bits_data_s1_ppn_low_7` | output | `[2:0]` |
| `io_tlb_resp_bits_data_s1_valididx_0` | output | `1` |
| `io_tlb_resp_bits_data_s1_valididx_1` | output | `1` |
| `io_tlb_resp_bits_data_s1_valididx_2` | output | `1` |
| `io_tlb_resp_bits_data_s1_valididx_3` | output | `1` |
| `io_tlb_resp_bits_data_s1_valididx_4` | output | `1` |
| `io_tlb_resp_bits_data_s1_valididx_5` | output | `1` |
| `io_tlb_resp_bits_data_s1_valididx_6` | output | `1` |
| `io_tlb_resp_bits_data_s1_valididx_7` | output | `1` |
| `io_tlb_resp_bits_data_s1_pteidx_0` | output | `1` |
| `io_tlb_resp_bits_data_s1_pteidx_1` | output | `1` |
| `io_tlb_resp_bits_data_s1_pteidx_2` | output | `1` |
| `io_tlb_resp_bits_data_s1_pteidx_3` | output | `1` |
| `io_tlb_resp_bits_data_s1_pteidx_4` | output | `1` |
| `io_tlb_resp_bits_data_s1_pteidx_5` | output | `1` |
| `io_tlb_resp_bits_data_s1_pteidx_6` | output | `1` |
| `io_tlb_resp_bits_data_s1_pteidx_7` | output | `1` |
| `io_tlb_resp_bits_data_s1_pf` | output | `1` |
| `io_tlb_resp_bits_data_s1_af` | output | `1` |
| `io_tlb_resp_bits_data_s2_entry_tag` | output | `[37:0]` |
| `io_tlb_resp_bits_data_s2_entry_vmid` | output | `[13:0]` |
| `io_tlb_resp_bits_data_s2_entry_n` | output | `1` |
| `io_tlb_resp_bits_data_s2_entry_pbmt` | output | `[1:0]` |
| `io_tlb_resp_bits_data_s2_entry_ppn` | output | `[37:0]` |
| `io_tlb_resp_bits_data_s2_entry_perm_d` | output | `1` |
| `io_tlb_resp_bits_data_s2_entry_perm_a` | output | `1` |
| `io_tlb_resp_bits_data_s2_entry_perm_g` | output | `1` |
| `io_tlb_resp_bits_data_s2_entry_perm_u` | output | `1` |
| `io_tlb_resp_bits_data_s2_entry_perm_x` | output | `1` |
| `io_tlb_resp_bits_data_s2_entry_perm_w` | output | `1` |
| `io_tlb_resp_bits_data_s2_entry_perm_r` | output | `1` |
| `io_tlb_resp_bits_data_s2_entry_level` | output | `[1:0]` |
| `io_tlb_resp_bits_data_s2_gpf` | output | `1` |
| `io_tlb_resp_bits_data_s2_gaf` | output | `1` |
| `io_tlb_resp_bits_vector_0` | output | `1` |
| `io_tlb_resp_bits_vector_4` | output | `1` |
| `io_tlb_resp_bits_vector_6` | output | `1` |
| `io_tlb_resp_bits_getGpa_0` | output | `1` |
| `io_tlb_resp_bits_getGpa_4` | output | `1` |
| `io_tlb_resp_bits_getGpa_6` | output | `1` |
| `io_ptw_req_0_ready` | input | `1` |
| `io_ptw_req_0_valid` | output | `1` |
| `io_ptw_req_0_bits_vpn` | output | `[37:0]` |
| `io_ptw_req_0_bits_s2xlate` | output | `[1:0]` |
| `io_ptw_resp_valid` | input | `1` |
| `io_ptw_resp_bits_s2xlate` | input | `[1:0]` |
| `io_ptw_resp_bits_s1_entry_tag` | input | `[34:0]` |
| `io_ptw_resp_bits_s1_entry_asid` | input | `[15:0]` |
| `io_ptw_resp_bits_s1_entry_vmid` | input | `[13:0]` |
| `io_ptw_resp_bits_s1_entry_n` | input | `1` |
| `io_ptw_resp_bits_s1_entry_pbmt` | input | `[1:0]` |
| `io_ptw_resp_bits_s1_entry_perm_d` | input | `1` |
| `io_ptw_resp_bits_s1_entry_perm_a` | input | `1` |
| `io_ptw_resp_bits_s1_entry_perm_g` | input | `1` |
| `io_ptw_resp_bits_s1_entry_perm_u` | input | `1` |
| `io_ptw_resp_bits_s1_entry_perm_x` | input | `1` |
| `io_ptw_resp_bits_s1_entry_perm_w` | input | `1` |
| `io_ptw_resp_bits_s1_entry_perm_r` | input | `1` |
| `io_ptw_resp_bits_s1_entry_level` | input | `[1:0]` |
| `io_ptw_resp_bits_s1_entry_v` | input | `1` |
| `io_ptw_resp_bits_s1_entry_ppn` | input | `[40:0]` |
| `io_ptw_resp_bits_s1_addr_low` | input | `[2:0]` |
| `io_ptw_resp_bits_s1_ppn_low_0` | input | `[2:0]` |
| `io_ptw_resp_bits_s1_ppn_low_1` | input | `[2:0]` |
| `io_ptw_resp_bits_s1_ppn_low_2` | input | `[2:0]` |
| `io_ptw_resp_bits_s1_ppn_low_3` | input | `[2:0]` |
| `io_ptw_resp_bits_s1_ppn_low_4` | input | `[2:0]` |
| `io_ptw_resp_bits_s1_ppn_low_5` | input | `[2:0]` |
| `io_ptw_resp_bits_s1_ppn_low_6` | input | `[2:0]` |
| `io_ptw_resp_bits_s1_ppn_low_7` | input | `[2:0]` |
| `io_ptw_resp_bits_s1_valididx_0` | input | `1` |
| `io_ptw_resp_bits_s1_valididx_1` | input | `1` |
| `io_ptw_resp_bits_s1_valididx_2` | input | `1` |
| `io_ptw_resp_bits_s1_valididx_3` | input | `1` |
| `io_ptw_resp_bits_s1_valididx_4` | input | `1` |
| `io_ptw_resp_bits_s1_valididx_5` | input | `1` |
| `io_ptw_resp_bits_s1_valididx_6` | input | `1` |
| `io_ptw_resp_bits_s1_valididx_7` | input | `1` |
| `io_ptw_resp_bits_s1_pteidx_0` | input | `1` |
| `io_ptw_resp_bits_s1_pteidx_1` | input | `1` |
| `io_ptw_resp_bits_s1_pteidx_2` | input | `1` |
| `io_ptw_resp_bits_s1_pteidx_3` | input | `1` |
| `io_ptw_resp_bits_s1_pteidx_4` | input | `1` |
| `io_ptw_resp_bits_s1_pteidx_5` | input | `1` |
| `io_ptw_resp_bits_s1_pteidx_6` | input | `1` |
| `io_ptw_resp_bits_s1_pteidx_7` | input | `1` |
| `io_ptw_resp_bits_s1_pf` | input | `1` |
| `io_ptw_resp_bits_s1_af` | input | `1` |
| `io_ptw_resp_bits_s2_entry_tag` | input | `[37:0]` |
| `io_ptw_resp_bits_s2_entry_vmid` | input | `[13:0]` |
| `io_ptw_resp_bits_s2_entry_n` | input | `1` |
| `io_ptw_resp_bits_s2_entry_pbmt` | input | `[1:0]` |
| `io_ptw_resp_bits_s2_entry_ppn` | input | `[37:0]` |
| `io_ptw_resp_bits_s2_entry_perm_d` | input | `1` |
| `io_ptw_resp_bits_s2_entry_perm_a` | input | `1` |
| `io_ptw_resp_bits_s2_entry_perm_g` | input | `1` |
| `io_ptw_resp_bits_s2_entry_perm_u` | input | `1` |
| `io_ptw_resp_bits_s2_entry_perm_x` | input | `1` |
| `io_ptw_resp_bits_s2_entry_perm_w` | input | `1` |
| `io_ptw_resp_bits_s2_entry_perm_r` | input | `1` |
| `io_ptw_resp_bits_s2_entry_level` | input | `[1:0]` |
| `io_ptw_resp_bits_s2_gpf` | input | `1` |
| `io_ptw_resp_bits_s2_gaf` | input | `1` |
| `io_hint_req_0_id` | output | `[3:0]` |
| `io_hint_req_0_full` | output | `1` |
| `io_hint_req_1_id` | output | `[3:0]` |
| `io_hint_req_1_full` | output | `1` |
| `io_hint_req_2_id` | output | `[3:0]` |
| `io_hint_req_2_full` | output | `1` |
| `io_hint_resp_valid` | output | `1` |
| `io_hint_resp_bits_id` | output | `[3:0]` |
| `io_hint_resp_bits_replay_all` | output | `1` |

## 静态状态

已完成本轮端口存在性、方向、位宽、枚举来源、有效门控、lane 和当前实例接线检查。条件不含历史状态或内部状态。module_vector 已完成本轮独立静态复查，实际修复记录见 `../module_review_translation.md`；未实现覆盖模型、未运行仿真，不宣称条件已命中。

## 独立复查与统一采样门控

本文件的正式条件在 `MemBlock.clock` 上升沿更新前采样；`MemBlock.reset==0` 且当前观察实例的 `reset==0`，参与表达式的端口没有 X/Z 时才记录。多实例分别采集，当前 IO 事件不解释为未记录的历史过程。

[本模块独立复查记录](../module_review_translation.md)。当前有效/排除条目以正式 catalog 和最终汇总为准；复查记录中的数量保留各轮核验时点。
