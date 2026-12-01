# TLBNonBlock 翻译与保护 IO 特性

版本：V2；分支 mem_ut_uvm_v2；日期：2026-11-29。接收数据访问的虚拟地址和权限属性，返回物理地址、PBMT 和翻译异常；缺失时请求页表补充，并交给 PMPChecker 检查物理地址。

## 功能边界与来源

- Scala 主要来源：`src/main/scala/xiangshan/cache/mmu/TLB.scala:48-100,431-459,555-603,804; src/main/scala/xiangshan/cache/mmu/MMUBundle.scala:416-433; src/main/scala/xiangshan/cache/mmu/MMUConst.scala:141-158`。
- 生成 Verilog 准则：`build/rtl/TLBNonBlock.sv`，SHA-256：`bb7f10afb71a1c93b85cabdcd627213749f09438da8761aa69a64d36a5fa0343`。
- MemBlock 一级实例：`inner_dtlb_ld_tlb_ld`（`build/rtl/MemBlock.sv:23191`）。

只分析这些模块自己的 IO；不读其内部寄存器、状态机或二级端口。正式条件是当前时钟沿更新前 IO 组合，均显式排除 reset；未知值不计命中。valid-only 接口只称请求/报告出现，不补造 ready。条件和预期行为分列，命中不代表实现正确。

## 编码与合法性

TlbCmd：read=0、write=1、exec=2、atom_read=4、atom_write=5、read_exec=7，定义见 MMUBundle.scala:416–433。s2xlate=0 普通地址空间、1 仅 VS、2 仅 G、3 两阶段，见 MMUConst.scala:141–144。PBMT=0 采用 PMA、1 NC、2 IO，3 保留。页表 level=0/1/2/3 是 4 KiB/2 MiB/1 GiB/512 GiB 层级，异常和阶段有效性仍须独立检查。PMP/PMA A=0 关闭、1 TOR、3 NAPOT；当前 4 KiB 粒度不保留 NA4。

跨拍正确性由独立 checker 关联。没有用历史 valid 门控当前结果，也没有把当前 CSR 输入当作已经延迟生效的事务上下文。非法/配置裁剪场景不进入正向动态覆盖分母。

## 一个家族与实际变体差异

共性特性以下只按 load 代表展开，避免重复三套覆盖目标。store/prefetch 使用自己的实际端口做适用映射，不能套用缺失字段。

| 真实类型 / 实例 | 请求 lane | 响应地址/异常差异 | 专用控制 |
|---|---|---|---|
| TLBNonBlock / inner_dtlb_ld_tlb_ld | 0、1、2、3 | lane 0..2 有 paddr_0/1、gpaddr_0/fullva/triggerVa；lane 3 只有 paddr_0。lane 0 有读写故障，lane 1/2/3 仅读故障 | req_kill 仅 lane 0..2；tlbreplay_0..3 存在 |
| TLBNonBlock_1 / inner_dtlb_st_tlb_st | 0、1 | 每 lane 只有 paddr_0；有 gpaddr_0/fullva/triggerVa，读写故障均保留 | 无 bits_kill/isPrefetch/no_translate/hlvx/req_kill，也无 tlbreplay |
| TLBNonBlock_2 / inner_dtlb_prefetch_tlb_prefetch | 0、1 | 每 lane 只有 paddr_0/PBMT/miss 和读 pf/gpf/af；无 gpaddr/fullva/triggerVa 输出 | 保留 bits_kill/isPrefetch/no_translate/hlvx；无 req_kill、tlbreplay、性能输出 |

三者请求地址 vaddr=50 位、fullva=64 位，物理地址输出 48 位；PTW VPN=38 位，s2xlate=2 位，CSR ASID/VMID 输入 16 位，而 PTW entry.vmid 是 14 位。store 的 request size 为 3 位且没有被裁剪；PMP 请求 size 则在所有变体均被裁剪。load 的 lane 0 可供原子/分段路径共享，lane 3 实际来自 L1Prefetcher。外部 l2_tlb_req 连接 prefetch 变体 lane 1，对应 PMPChecker 实例 7。实例接线证据：当前 MemBlock.sv:23425–23453、23931–23946；Scala 仅辅助理解。

差异端口、方向和位宽详见本文末三个变体的完整真实端口表。没有出现的 valid/ready 不得补造。

## 请求与地址属性

| 稳定编号 | 通俗特性 | 完整当前 IO condition | 预期行为（单独检查） | 边界 |
|---|---|---|---|---|
| TLB-L0-REQ | load 变体通道 0 出现翻译请求 | `!reset && (io_requestor_0_req_valid)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 此生成类型没有 req_ready，valid 只表示边界请求出现。 |
| TLB-L0-CMD0 | 通道 0 读翻译命令输入 | `!reset && (io_requestor_0_req_valid && io_requestor_0_req_bits_cmd == 3'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | cmd 编码来自 TlbCmd；通道 0 与 AtomicsUnit/Segment 共享，1/2 为普通 load 及读写预取。 |
| TLB-L0-CMD1 | 通道 0 写翻译命令输入 | `!reset && (io_requestor_0_req_valid && io_requestor_0_req_bits_cmd == 3'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | cmd 编码来自 TlbCmd；通道 0 与 AtomicsUnit/Segment 共享，1/2 为普通 load 及读写预取。 |
| TLB-L0-CMD4 | 通道 0 LR翻译命令输入 | `!reset && (io_requestor_0_req_valid && io_requestor_0_req_bits_cmd == 3'd4)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | cmd 编码来自 TlbCmd；通道 0 与 AtomicsUnit/Segment 共享，1/2 为普通 load 及读写预取。 |
| TLB-L0-CMD5 | 通道 0 SC/AMO翻译命令输入 | `!reset && (io_requestor_0_req_valid && io_requestor_0_req_bits_cmd == 3'd5)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | cmd 编码来自 TlbCmd；通道 0 与 AtomicsUnit/Segment 共享，1/2 为普通 load 及读写预取。 |
| TLB-L0-NO_TRANSLATE | 通道 0 要求直接物理地址处理 | `!reset && (io_requestor_0_req_valid && io_requestor_0_req_bits_no_translate)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只描述本拍输入属性；不把它等同于后续内部处理结果。 |
| TLB-L0-ISPREFETCH | 通道 0 带预取属性 | `!reset && (io_requestor_0_req_valid && io_requestor_0_req_bits_isPrefetch)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只描述本拍输入属性；不把它等同于后续内部处理结果。 |
| TLB-L0-CHECKFULLVA | 通道 0 要求完整虚拟地址检查 | `!reset && (io_requestor_0_req_valid && io_requestor_0_req_bits_checkfullva)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只描述本拍输入属性；不把它等同于后续内部处理结果。 |
| TLB-L0-HYPERINST | 通道 0 带 hypervisor 显式访问属性 | `!reset && (io_requestor_0_req_valid && io_requestor_0_req_bits_hyperinst)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只描述本拍输入属性；不把它等同于后续内部处理结果。 |
| TLB-L0-HLVX | 通道 0 带 HLVX 执行权限属性 | `!reset && (io_requestor_0_req_valid && io_requestor_0_req_bits_hlvx)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只描述本拍输入属性；不把它等同于后续内部处理结果。 |
| TLB-L0-FRM_MABUF | 通道 0 来自跨界访问缓冲 | `!reset && (io_requestor_0_req_valid && io_requestor_0_req_bits_frm_mabuf)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只描述本拍输入属性；不把它等同于后续内部处理结果。 |
| TLB-L0-KILL | 通道 0 请求自身携带取消属性 | `!reset && (io_requestor_0_req_valid && io_requestor_0_req_bits_kill)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只描述本拍输入属性；不把它等同于后续内部处理结果。 |
| TLB-L0-SIZE0 | 通道 0 输入大小编码 0 | `!reset && (io_requestor_0_req_valid && io_requestor_0_req_bits_size == 3'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 普通访问对应 1 字节；原子请求的 size 使用其上游约定，不据此推断原子操作宽度。 |
| TLB-L0-SIZE1 | 通道 0 输入大小编码 1 | `!reset && (io_requestor_0_req_valid && io_requestor_0_req_bits_size == 3'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 普通访问对应 2 字节；原子请求的 size 使用其上游约定，不据此推断原子操作宽度。 |
| TLB-L0-SIZE2 | 通道 0 输入大小编码 2 | `!reset && (io_requestor_0_req_valid && io_requestor_0_req_bits_size == 3'd2)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 普通访问对应 4 字节；原子请求的 size 使用其上游约定，不据此推断原子操作宽度。 |
| TLB-L0-SIZE3 | 通道 0 输入大小编码 3 | `!reset && (io_requestor_0_req_valid && io_requestor_0_req_bits_size == 3'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 普通访问对应 8 字节；原子请求的 size 使用其上游约定，不据此推断原子操作宽度。 |
| TLB-L1-REQ | load 变体通道 1 出现翻译请求 | `!reset && (io_requestor_1_req_valid)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 此生成类型没有 req_ready，valid 只表示边界请求出现。 |
| TLB-L1-CMD0 | 通道 1 读翻译命令输入 | `!reset && (io_requestor_1_req_valid && io_requestor_1_req_bits_cmd == 3'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | cmd 编码来自 TlbCmd；通道 0 与 AtomicsUnit/Segment 共享，1/2 为普通 load 及读写预取。 |
| TLB-L1-CMD1 | 通道 1 写翻译命令输入 | `!reset && (io_requestor_1_req_valid && io_requestor_1_req_bits_cmd == 3'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | cmd 编码来自 TlbCmd；通道 0 与 AtomicsUnit/Segment 共享，1/2 为普通 load 及读写预取。 |
| TLB-L1-NO_TRANSLATE | 通道 1 要求直接物理地址处理 | `!reset && (io_requestor_1_req_valid && io_requestor_1_req_bits_no_translate)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只描述本拍输入属性；不把它等同于后续内部处理结果。 |
| TLB-L1-ISPREFETCH | 通道 1 带预取属性 | `!reset && (io_requestor_1_req_valid && io_requestor_1_req_bits_isPrefetch)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只描述本拍输入属性；不把它等同于后续内部处理结果。 |
| TLB-L1-CHECKFULLVA | 通道 1 要求完整虚拟地址检查 | `!reset && (io_requestor_1_req_valid && io_requestor_1_req_bits_checkfullva)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只描述本拍输入属性；不把它等同于后续内部处理结果。 |
| TLB-L1-HYPERINST | 通道 1 带 hypervisor 显式访问属性 | `!reset && (io_requestor_1_req_valid && io_requestor_1_req_bits_hyperinst)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只描述本拍输入属性；不把它等同于后续内部处理结果。 |
| TLB-L1-HLVX | 通道 1 带 HLVX 执行权限属性 | `!reset && (io_requestor_1_req_valid && io_requestor_1_req_bits_hlvx)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只描述本拍输入属性；不把它等同于后续内部处理结果。 |
| TLB-L1-FRM_MABUF | 通道 1 来自跨界访问缓冲 | `!reset && (io_requestor_1_req_valid && io_requestor_1_req_bits_frm_mabuf)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只描述本拍输入属性；不把它等同于后续内部处理结果。 |
| TLB-L1-KILL | 通道 1 请求自身携带取消属性 | `!reset && (io_requestor_1_req_valid && io_requestor_1_req_bits_kill)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只描述本拍输入属性；不把它等同于后续内部处理结果。 |
| TLB-L1-SIZE0 | 通道 1 输入大小编码 0 | `!reset && (io_requestor_1_req_valid && io_requestor_1_req_bits_size == 3'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 普通访问对应 1 字节；原子请求的 size 使用其上游约定，不据此推断原子操作宽度。 |
| TLB-L1-SIZE1 | 通道 1 输入大小编码 1 | `!reset && (io_requestor_1_req_valid && io_requestor_1_req_bits_size == 3'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 普通访问对应 2 字节；原子请求的 size 使用其上游约定，不据此推断原子操作宽度。 |
| TLB-L1-SIZE2 | 通道 1 输入大小编码 2 | `!reset && (io_requestor_1_req_valid && io_requestor_1_req_bits_size == 3'd2)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 普通访问对应 4 字节；原子请求的 size 使用其上游约定，不据此推断原子操作宽度。 |
| TLB-L1-SIZE3 | 通道 1 输入大小编码 3 | `!reset && (io_requestor_1_req_valid && io_requestor_1_req_bits_size == 3'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 普通访问对应 8 字节；原子请求的 size 使用其上游约定，不据此推断原子操作宽度。 |
| TLB-L2-REQ | load 变体通道 2 出现翻译请求 | `!reset && (io_requestor_2_req_valid)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 此生成类型没有 req_ready，valid 只表示边界请求出现。 |
| TLB-L2-CMD0 | 通道 2 读翻译命令输入 | `!reset && (io_requestor_2_req_valid && io_requestor_2_req_bits_cmd == 3'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | cmd 编码来自 TlbCmd；通道 0 与 AtomicsUnit/Segment 共享，1/2 为普通 load 及读写预取。 |
| TLB-L2-CMD1 | 通道 2 写翻译命令输入 | `!reset && (io_requestor_2_req_valid && io_requestor_2_req_bits_cmd == 3'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | cmd 编码来自 TlbCmd；通道 0 与 AtomicsUnit/Segment 共享，1/2 为普通 load 及读写预取。 |
| TLB-L2-NO_TRANSLATE | 通道 2 要求直接物理地址处理 | `!reset && (io_requestor_2_req_valid && io_requestor_2_req_bits_no_translate)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只描述本拍输入属性；不把它等同于后续内部处理结果。 |
| TLB-L2-ISPREFETCH | 通道 2 带预取属性 | `!reset && (io_requestor_2_req_valid && io_requestor_2_req_bits_isPrefetch)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只描述本拍输入属性；不把它等同于后续内部处理结果。 |
| TLB-L2-CHECKFULLVA | 通道 2 要求完整虚拟地址检查 | `!reset && (io_requestor_2_req_valid && io_requestor_2_req_bits_checkfullva)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只描述本拍输入属性；不把它等同于后续内部处理结果。 |
| TLB-L2-HYPERINST | 通道 2 带 hypervisor 显式访问属性 | `!reset && (io_requestor_2_req_valid && io_requestor_2_req_bits_hyperinst)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只描述本拍输入属性；不把它等同于后续内部处理结果。 |
| TLB-L2-HLVX | 通道 2 带 HLVX 执行权限属性 | `!reset && (io_requestor_2_req_valid && io_requestor_2_req_bits_hlvx)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只描述本拍输入属性；不把它等同于后续内部处理结果。 |
| TLB-L2-FRM_MABUF | 通道 2 来自跨界访问缓冲 | `!reset && (io_requestor_2_req_valid && io_requestor_2_req_bits_frm_mabuf)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只描述本拍输入属性；不把它等同于后续内部处理结果。 |
| TLB-L2-KILL | 通道 2 请求自身携带取消属性 | `!reset && (io_requestor_2_req_valid && io_requestor_2_req_bits_kill)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只描述本拍输入属性；不把它等同于后续内部处理结果。 |
| TLB-L2-SIZE0 | 通道 2 输入大小编码 0 | `!reset && (io_requestor_2_req_valid && io_requestor_2_req_bits_size == 3'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 普通访问对应 1 字节；原子请求的 size 使用其上游约定，不据此推断原子操作宽度。 |
| TLB-L2-SIZE1 | 通道 2 输入大小编码 1 | `!reset && (io_requestor_2_req_valid && io_requestor_2_req_bits_size == 3'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 普通访问对应 2 字节；原子请求的 size 使用其上游约定，不据此推断原子操作宽度。 |
| TLB-L2-SIZE2 | 通道 2 输入大小编码 2 | `!reset && (io_requestor_2_req_valid && io_requestor_2_req_bits_size == 3'd2)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 普通访问对应 4 字节；原子请求的 size 使用其上游约定，不据此推断原子操作宽度。 |
| TLB-L2-SIZE3 | 通道 2 输入大小编码 3 | `!reset && (io_requestor_2_req_valid && io_requestor_2_req_bits_size == 3'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 普通访问对应 8 字节；原子请求的 size 使用其上游约定，不据此推断原子操作宽度。 |
| TLB-L3-REQ | load 变体通道 3 出现翻译请求 | `!reset && (io_requestor_3_req_valid)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | load 变体 lane 3 来自 L1Prefetcher，不是外部 l2_tlb_req。此生成类型没有 req_ready，valid 只表示边界请求出现。 |
| TLB-L3-CMD0 | 通道 3 读翻译命令输入 | `!reset && (io_requestor_3_req_valid && io_requestor_3_req_bits_cmd == 3'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | load 变体 lane 3 来自 L1Prefetcher，不是外部 l2_tlb_req。cmd 编码来自 TlbCmd；通道 0 与 AtomicsUnit/Segment 共享，1/2 为普通 load 及读写预取。 |
| TLB-L3-ISPREFETCH | 通道 3 带预取属性 | `!reset && (io_requestor_3_req_valid && io_requestor_3_req_bits_isPrefetch)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | load 变体 lane 3 来自 L1Prefetcher，不是外部 l2_tlb_req。只描述本拍输入属性；不把它等同于后续内部处理结果。 |
| TLB-L3-SIZE3 | 通道 3 输入大小编码 3 | `!reset && (io_requestor_3_req_valid && io_requestor_3_req_bits_size == 3'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | load 变体 lane 3 来自 L1Prefetcher，不是外部 l2_tlb_req。普通访问对应 8 字节；原子请求的 size 使用其上游约定，不据此推断原子操作宽度。 |

## 取消与刷新

| 稳定编号 | 通俗特性 | 完整当前 IO condition | 预期行为（单独检查） | 边界 |
|---|---|---|---|---|
| TLB-L0-CANCEL | 通道 0 独立 req_kill 控制置位 | `!reset && (io_requestor_0_req_kill)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 独立取消控制与 bits_kill 不同；不与当前新请求拼成同一事务。 |
| TLB-L1-CANCEL | 通道 1 独立 req_kill 控制置位 | `!reset && (io_requestor_1_req_kill)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 独立取消控制与 bits_kill 不同；不与当前新请求拼成同一事务。 |
| TLB-L2-CANCEL | 通道 2 独立 req_kill 控制置位 | `!reset && (io_requestor_2_req_kill)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 独立取消控制与 bits_kill 不同；不与当前新请求拼成同一事务。 |
| TLB-CHANGE-SATP | satp 地址空间变化通知 | `!reset && (io_csr_satp_changed)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| TLB-CHANGE-VSATP | vsatp 地址空间变化通知 | `!reset && (io_csr_vsatp_changed)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| TLB-CHANGE-HGATP | hgatp 地址空间变化通知 | `!reset && (io_csr_hgatp_changed)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| TLB-SFENCE-00 | SFENCE 输入：指定地址、指定 ASID | `!reset && (io_sfence_valid && !io_sfence_bits_hv && !io_sfence_bits_hg && io_sfence_bits_rs1 == 1'b0 && io_sfence_bits_rs2 == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | rs1/rs2 位表示源寄存器为 x0，而非寄存器编号；虚拟化状态下实现可扩大刷新地址范围，检查另做。 |
| TLB-SFENCE-01 | SFENCE 输入：指定地址、所有 ASID | `!reset && (io_sfence_valid && !io_sfence_bits_hv && !io_sfence_bits_hg && io_sfence_bits_rs1 == 1'b0 && io_sfence_bits_rs2 == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | rs1/rs2 位表示源寄存器为 x0，而非寄存器编号；虚拟化状态下实现可扩大刷新地址范围，检查另做。 |
| TLB-SFENCE-10 | SFENCE 输入：所有地址、指定 ASID | `!reset && (io_sfence_valid && !io_sfence_bits_hv && !io_sfence_bits_hg && io_sfence_bits_rs1 == 1'b1 && io_sfence_bits_rs2 == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | rs1/rs2 位表示源寄存器为 x0，而非寄存器编号；虚拟化状态下实现可扩大刷新地址范围，检查另做。 |
| TLB-SFENCE-11 | SFENCE 输入：所有地址、所有 ASID | `!reset && (io_sfence_valid && !io_sfence_bits_hv && !io_sfence_bits_hg && io_sfence_bits_rs1 == 1'b1 && io_sfence_bits_rs2 == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | rs1/rs2 位表示源寄存器为 x0，而非寄存器编号；虚拟化状态下实现可扩大刷新地址范围，检查另做。 |
| TLB-HV-0 | HFENCE.VVMA 输入，rs2 标志=0 | `!reset && (io_sfence_valid && io_sfence_bits_hv && !io_sfence_bits_hg && io_sfence_bits_rs2 == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | VVMA 本实现不按指定地址细分实际清除范围，不能仅凭 rs1 声称局部失效。 |
| TLB-HV-1 | HFENCE.VVMA 输入，rs2 标志=1 | `!reset && (io_sfence_valid && io_sfence_bits_hv && !io_sfence_bits_hg && io_sfence_bits_rs2 == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | VVMA 本实现不按指定地址细分实际清除范围，不能仅凭 rs1 声称局部失效。 |
| TLB-HG-0 | HFENCE.GVMA 输入，rs2 标志=0 | `!reset && (io_sfence_valid && io_sfence_bits_hg && !io_sfence_bits_hv && io_sfence_bits_rs2 == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | VVMA 本实现不按指定地址细分实际清除范围，不能仅凭 rs1 声称局部失效。 |
| TLB-HG-1 | HFENCE.GVMA 输入，rs2 标志=1 | `!reset && (io_sfence_valid && io_sfence_bits_hg && !io_sfence_bits_hv && io_sfence_bits_rs2 == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | VVMA 本实现不按指定地址细分实际清除范围，不能仅凭 rs1 声称局部失效。 |
| TLB-FLUSHPIPE0 | 失效请求携带 flushPipe=0 | `!reset && (io_sfence_valid && io_sfence_bits_flushPipe == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | flushPipe=0 与=1 的流水处理不同；具体取消时序由 checker 检查。 |
| TLB-FLUSHPIPE1 | 失效请求携带 flushPipe=1 | `!reset && (io_sfence_valid && io_sfence_bits_flushPipe == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | flushPipe=0 与=1 的流水处理不同；具体取消时序由 checker 检查。 |
| TLB-VIRT-CHANGE | 虚拟化状态变化通知 | `!reset && (io_csr_priv_virt_changed)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| TLB-REDIRECT | redirect 与通道 0 请求同拍 | `!reset && (io_redirect_valid && io_requestor_0_req_valid)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 仅并发；不比较 ROB 年龄就不命名为该请求被取消。 |

## 翻译响应

| 稳定编号 | 通俗特性 | 完整当前 IO condition | 预期行为（单独检查） | 边界 |
|---|---|---|---|---|
| TLB-L0-MISS0 | 通道 0 响应报告 miss=0 | `!reset && (io_requestor_0_resp_valid && io_requestor_0_resp_bits_miss == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | miss=0 包含直通与已有翻译，不一概称为 TLB 表命中。 |
| TLB-L0-MISS1 | 通道 0 响应报告 miss=1 | `!reset && (io_requestor_0_resp_valid && io_requestor_0_resp_bits_miss == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | miss=0 包含直通与已有翻译，不一概称为 TLB 表命中。 |
| TLB-L0-PBMT0 | 通道 0 非 miss 响应报告PMA 默认属性 | `!reset && (io_requestor_0_resp_valid && !io_requestor_0_resp_bits_miss && io_requestor_0_resp_bits_pbmt_0 == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | PBMT=3 保留，不作为合法正向目标。 |
| TLB-L0-PBMT1 | 通道 0 非 miss 响应报告NC 非缓存 | `!reset && (io_requestor_0_resp_valid && !io_requestor_0_resp_bits_miss && io_requestor_0_resp_bits_pbmt_0 == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | PBMT=3 保留，不作为合法正向目标。 |
| TLB-L0-PBMT2 | 通道 0 非 miss 响应报告IO 设备 | `!reset && (io_requestor_0_resp_valid && !io_requestor_0_resp_bits_miss && io_requestor_0_resp_bits_pbmt_0 == 2'd2)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | PBMT=3 保留，不作为合法正向目标。 |
| TLB-L0-PF_LD | 通道 0 有效响应报告 读页故障 | `!reset && (io_requestor_0_resp_valid && io_requestor_0_resp_bits_excp_0_pf_ld)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | pf=一阶段页故障，gpf=客户机页故障，af=访问故障；本行是输出报告事件。 |
| TLB-L0-GPF_LD | 通道 0 有效响应报告 读客户机页故障 | `!reset && (io_requestor_0_resp_valid && io_requestor_0_resp_bits_excp_0_gpf_ld)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | pf=一阶段页故障，gpf=客户机页故障，af=访问故障；本行是输出报告事件。 |
| TLB-L0-AF_LD | 通道 0 有效响应报告 读访问故障 | `!reset && (io_requestor_0_resp_valid && io_requestor_0_resp_bits_excp_0_af_ld)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | pf=一阶段页故障，gpf=客户机页故障，af=访问故障；本行是输出报告事件。 |
| TLB-L0-PF_ST | 通道 0 有效响应报告 写页故障 | `!reset && (io_requestor_0_resp_valid && io_requestor_0_resp_bits_excp_0_pf_st)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | pf=一阶段页故障，gpf=客户机页故障，af=访问故障；本行是输出报告事件。 |
| TLB-L0-GPF_ST | 通道 0 有效响应报告 写客户机页故障 | `!reset && (io_requestor_0_resp_valid && io_requestor_0_resp_bits_excp_0_gpf_st)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | pf=一阶段页故障，gpf=客户机页故障，af=访问故障；本行是输出报告事件。 |
| TLB-L0-AF_ST | 通道 0 有效响应报告 写访问故障 | `!reset && (io_requestor_0_resp_valid && io_requestor_0_resp_bits_excp_0_af_st)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | pf=一阶段页故障，gpf=客户机页故障，af=访问故障；本行是输出报告事件。 |
| TLB-L0-GPA | 通道 0 有效响应标记 VS 非叶子页表访问 | `!reset && (io_requestor_0_resp_valid && io_requestor_0_resp_bits_isForVSnonLeafPTE)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | gpaddr 是同时存在的 64 位输出，地址正确性单独核对。 |
| TLB-L0-HYPER | 通道 0 有效响应标记 hypervisor 访问 | `!reset && (io_requestor_0_resp_valid && io_requestor_0_resp_bits_excp_0_isHyper)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| TLB-L1-MISS0 | 通道 1 响应报告 miss=0 | `!reset && (io_requestor_1_resp_valid && io_requestor_1_resp_bits_miss == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | miss=0 包含直通与已有翻译，不一概称为 TLB 表命中。 |
| TLB-L1-MISS1 | 通道 1 响应报告 miss=1 | `!reset && (io_requestor_1_resp_valid && io_requestor_1_resp_bits_miss == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | miss=0 包含直通与已有翻译，不一概称为 TLB 表命中。 |
| TLB-L1-PBMT0 | 通道 1 非 miss 响应报告PMA 默认属性 | `!reset && (io_requestor_1_resp_valid && !io_requestor_1_resp_bits_miss && io_requestor_1_resp_bits_pbmt_0 == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | PBMT=3 保留，不作为合法正向目标。 |
| TLB-L1-PBMT1 | 通道 1 非 miss 响应报告NC 非缓存 | `!reset && (io_requestor_1_resp_valid && !io_requestor_1_resp_bits_miss && io_requestor_1_resp_bits_pbmt_0 == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | PBMT=3 保留，不作为合法正向目标。 |
| TLB-L1-PBMT2 | 通道 1 非 miss 响应报告IO 设备 | `!reset && (io_requestor_1_resp_valid && !io_requestor_1_resp_bits_miss && io_requestor_1_resp_bits_pbmt_0 == 2'd2)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | PBMT=3 保留，不作为合法正向目标。 |
| TLB-L1-PF_LD | 通道 1 有效响应报告 读页故障 | `!reset && (io_requestor_1_resp_valid && io_requestor_1_resp_bits_excp_0_pf_ld)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | pf=一阶段页故障，gpf=客户机页故障，af=访问故障；本行是输出报告事件。 |
| TLB-L1-GPF_LD | 通道 1 有效响应报告 读客户机页故障 | `!reset && (io_requestor_1_resp_valid && io_requestor_1_resp_bits_excp_0_gpf_ld)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | pf=一阶段页故障，gpf=客户机页故障，af=访问故障；本行是输出报告事件。 |
| TLB-L1-AF_LD | 通道 1 有效响应报告 读访问故障 | `!reset && (io_requestor_1_resp_valid && io_requestor_1_resp_bits_excp_0_af_ld)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | pf=一阶段页故障，gpf=客户机页故障，af=访问故障；本行是输出报告事件。 |
| TLB-L1-GPA | 通道 1 有效响应标记 VS 非叶子页表访问 | `!reset && (io_requestor_1_resp_valid && io_requestor_1_resp_bits_isForVSnonLeafPTE)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | gpaddr 是同时存在的 64 位输出，地址正确性单独核对。 |
| TLB-L1-HYPER | 通道 1 有效响应标记 hypervisor 访问 | `!reset && (io_requestor_1_resp_valid && io_requestor_1_resp_bits_excp_0_isHyper)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| TLB-L2-MISS0 | 通道 2 响应报告 miss=0 | `!reset && (io_requestor_2_resp_valid && io_requestor_2_resp_bits_miss == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | miss=0 包含直通与已有翻译，不一概称为 TLB 表命中。 |
| TLB-L2-MISS1 | 通道 2 响应报告 miss=1 | `!reset && (io_requestor_2_resp_valid && io_requestor_2_resp_bits_miss == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | miss=0 包含直通与已有翻译，不一概称为 TLB 表命中。 |
| TLB-L2-PBMT0 | 通道 2 非 miss 响应报告PMA 默认属性 | `!reset && (io_requestor_2_resp_valid && !io_requestor_2_resp_bits_miss && io_requestor_2_resp_bits_pbmt_0 == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | PBMT=3 保留，不作为合法正向目标。 |
| TLB-L2-PBMT1 | 通道 2 非 miss 响应报告NC 非缓存 | `!reset && (io_requestor_2_resp_valid && !io_requestor_2_resp_bits_miss && io_requestor_2_resp_bits_pbmt_0 == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | PBMT=3 保留，不作为合法正向目标。 |
| TLB-L2-PBMT2 | 通道 2 非 miss 响应报告IO 设备 | `!reset && (io_requestor_2_resp_valid && !io_requestor_2_resp_bits_miss && io_requestor_2_resp_bits_pbmt_0 == 2'd2)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | PBMT=3 保留，不作为合法正向目标。 |
| TLB-L2-PF_LD | 通道 2 有效响应报告 读页故障 | `!reset && (io_requestor_2_resp_valid && io_requestor_2_resp_bits_excp_0_pf_ld)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | pf=一阶段页故障，gpf=客户机页故障，af=访问故障；本行是输出报告事件。 |
| TLB-L2-GPF_LD | 通道 2 有效响应报告 读客户机页故障 | `!reset && (io_requestor_2_resp_valid && io_requestor_2_resp_bits_excp_0_gpf_ld)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | pf=一阶段页故障，gpf=客户机页故障，af=访问故障；本行是输出报告事件。 |
| TLB-L2-AF_LD | 通道 2 有效响应报告 读访问故障 | `!reset && (io_requestor_2_resp_valid && io_requestor_2_resp_bits_excp_0_af_ld)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | pf=一阶段页故障，gpf=客户机页故障，af=访问故障；本行是输出报告事件。 |
| TLB-L2-GPA | 通道 2 有效响应标记 VS 非叶子页表访问 | `!reset && (io_requestor_2_resp_valid && io_requestor_2_resp_bits_isForVSnonLeafPTE)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | gpaddr 是同时存在的 64 位输出，地址正确性单独核对。 |
| TLB-L2-HYPER | 通道 2 有效响应标记 hypervisor 访问 | `!reset && (io_requestor_2_resp_valid && io_requestor_2_resp_bits_excp_0_isHyper)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| TLB-L3-MISS0 | 通道 3 响应报告 miss=0 | `!reset && (io_requestor_3_resp_valid && io_requestor_3_resp_bits_miss == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | load 变体 lane 3 来自 L1Prefetcher，不是外部 l2_tlb_req。miss=0 包含直通与已有翻译，不一概称为 TLB 表命中。 |
| TLB-L3-MISS1 | 通道 3 响应报告 miss=1 | `!reset && (io_requestor_3_resp_valid && io_requestor_3_resp_bits_miss == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | load 变体 lane 3 来自 L1Prefetcher，不是外部 l2_tlb_req。miss=0 包含直通与已有翻译，不一概称为 TLB 表命中。 |
| TLB-L3-PBMT0 | 通道 3 非 miss 响应报告PMA 默认属性 | `!reset && (io_requestor_3_resp_valid && !io_requestor_3_resp_bits_miss && io_requestor_3_resp_bits_pbmt_0 == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | load 变体 lane 3 来自 L1Prefetcher，不是外部 l2_tlb_req。PBMT=3 保留，不作为合法正向目标。 |
| TLB-L3-PBMT1 | 通道 3 非 miss 响应报告NC 非缓存 | `!reset && (io_requestor_3_resp_valid && !io_requestor_3_resp_bits_miss && io_requestor_3_resp_bits_pbmt_0 == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | load 变体 lane 3 来自 L1Prefetcher，不是外部 l2_tlb_req。PBMT=3 保留，不作为合法正向目标。 |
| TLB-L3-PBMT2 | 通道 3 非 miss 响应报告IO 设备 | `!reset && (io_requestor_3_resp_valid && !io_requestor_3_resp_bits_miss && io_requestor_3_resp_bits_pbmt_0 == 2'd2)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | load 变体 lane 3 来自 L1Prefetcher，不是外部 l2_tlb_req。PBMT=3 保留，不作为合法正向目标。 |
| TLB-L3-PF_LD | 通道 3 有效响应报告 读页故障 | `!reset && (io_requestor_3_resp_valid && io_requestor_3_resp_bits_excp_0_pf_ld)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | load 变体 lane 3 来自 L1Prefetcher，不是外部 l2_tlb_req。pf=一阶段页故障，gpf=客户机页故障，af=访问故障；本行是输出报告事件。 |
| TLB-L3-GPF_LD | 通道 3 有效响应报告 读客户机页故障 | `!reset && (io_requestor_3_resp_valid && io_requestor_3_resp_bits_excp_0_gpf_ld)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | load 变体 lane 3 来自 L1Prefetcher，不是外部 l2_tlb_req。pf=一阶段页故障，gpf=客户机页故障，af=访问故障；本行是输出报告事件。 |
| TLB-L3-AF_LD | 通道 3 有效响应报告 读访问故障 | `!reset && (io_requestor_3_resp_valid && io_requestor_3_resp_bits_excp_0_af_ld)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | load 变体 lane 3 来自 L1Prefetcher，不是外部 l2_tlb_req。pf=一阶段页故障，gpf=客户机页故障，af=访问故障；本行是输出报告事件。 |

## 页表交互

| 稳定编号 | 通俗特性 | 完整当前 IO condition | 预期行为（单独检查） | 边界 |
|---|---|---|---|---|
| TLB-L0-PTW0 | 通道 0 发出普通地址空间页表请求 | `!reset && (io_ptw_req_0_valid && io_ptw_req_0_bits_s2xlate == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | s2xlate 是实际页表请求输出分类，可证明真实阶段请求；不靠当前 CSR 输入推断已延迟的上下文。 |
| TLB-L0-PTW1 | 通道 0 发出仅 VS 阶段页表请求 | `!reset && (io_ptw_req_0_valid && io_ptw_req_0_bits_s2xlate == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | s2xlate 是实际页表请求输出分类，可证明真实阶段请求；不靠当前 CSR 输入推断已延迟的上下文。 |
| TLB-L0-PTW2 | 通道 0 发出仅 G 阶段页表请求 | `!reset && (io_ptw_req_0_valid && io_ptw_req_0_bits_s2xlate == 2'd2)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | s2xlate 是实际页表请求输出分类，可证明真实阶段请求；不靠当前 CSR 输入推断已延迟的上下文。 |
| TLB-L0-PTW3 | 通道 0 发出VS 与 G 两阶段页表请求 | `!reset && (io_ptw_req_0_valid && io_ptw_req_0_bits_s2xlate == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | s2xlate 是实际页表请求输出分类，可证明真实阶段请求；不靠当前 CSR 输入推断已延迟的上下文。 |
| TLB-L0-GETGPA | 通道 0 页表请求要求 GPA | `!reset && (io_ptw_req_0_valid && io_ptw_req_0_bits_getGpa)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| TLB-L0-REPLAY | 通道 0 TLB 重放通知置位 | `!reset && (io_tlbreplay_0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 有效性已由本输出自身逻辑表达；不推断内部等待原因。 |
| TLB-L1-PTW0 | 通道 1 发出普通地址空间页表请求 | `!reset && (io_ptw_req_1_valid && io_ptw_req_1_bits_s2xlate == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | s2xlate 是实际页表请求输出分类，可证明真实阶段请求；不靠当前 CSR 输入推断已延迟的上下文。 |
| TLB-L1-PTW1 | 通道 1 发出仅 VS 阶段页表请求 | `!reset && (io_ptw_req_1_valid && io_ptw_req_1_bits_s2xlate == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | s2xlate 是实际页表请求输出分类，可证明真实阶段请求；不靠当前 CSR 输入推断已延迟的上下文。 |
| TLB-L1-PTW2 | 通道 1 发出仅 G 阶段页表请求 | `!reset && (io_ptw_req_1_valid && io_ptw_req_1_bits_s2xlate == 2'd2)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | s2xlate 是实际页表请求输出分类，可证明真实阶段请求；不靠当前 CSR 输入推断已延迟的上下文。 |
| TLB-L1-PTW3 | 通道 1 发出VS 与 G 两阶段页表请求 | `!reset && (io_ptw_req_1_valid && io_ptw_req_1_bits_s2xlate == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | s2xlate 是实际页表请求输出分类，可证明真实阶段请求；不靠当前 CSR 输入推断已延迟的上下文。 |
| TLB-L1-GETGPA | 通道 1 页表请求要求 GPA | `!reset && (io_ptw_req_1_valid && io_ptw_req_1_bits_getGpa)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| TLB-L1-REPLAY | 通道 1 TLB 重放通知置位 | `!reset && (io_tlbreplay_1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 有效性已由本输出自身逻辑表达；不推断内部等待原因。 |
| TLB-L2-PTW0 | 通道 2 发出普通地址空间页表请求 | `!reset && (io_ptw_req_2_valid && io_ptw_req_2_bits_s2xlate == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | s2xlate 是实际页表请求输出分类，可证明真实阶段请求；不靠当前 CSR 输入推断已延迟的上下文。 |
| TLB-L2-PTW1 | 通道 2 发出仅 VS 阶段页表请求 | `!reset && (io_ptw_req_2_valid && io_ptw_req_2_bits_s2xlate == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | s2xlate 是实际页表请求输出分类，可证明真实阶段请求；不靠当前 CSR 输入推断已延迟的上下文。 |
| TLB-L2-PTW2 | 通道 2 发出仅 G 阶段页表请求 | `!reset && (io_ptw_req_2_valid && io_ptw_req_2_bits_s2xlate == 2'd2)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | s2xlate 是实际页表请求输出分类，可证明真实阶段请求；不靠当前 CSR 输入推断已延迟的上下文。 |
| TLB-L2-PTW3 | 通道 2 发出VS 与 G 两阶段页表请求 | `!reset && (io_ptw_req_2_valid && io_ptw_req_2_bits_s2xlate == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | s2xlate 是实际页表请求输出分类，可证明真实阶段请求；不靠当前 CSR 输入推断已延迟的上下文。 |
| TLB-L2-GETGPA | 通道 2 页表请求要求 GPA | `!reset && (io_ptw_req_2_valid && io_ptw_req_2_bits_getGpa)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| TLB-L2-REPLAY | 通道 2 TLB 重放通知置位 | `!reset && (io_tlbreplay_2)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 有效性已由本输出自身逻辑表达；不推断内部等待原因。 |
| TLB-L3-PTW0 | 通道 3 发出普通地址空间页表请求 | `!reset && (io_ptw_req_3_valid && io_ptw_req_3_bits_s2xlate == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | load 变体 lane 3 来自 L1Prefetcher，不是外部 l2_tlb_req。s2xlate 是实际页表请求输出分类，可证明真实阶段请求；不靠当前 CSR 输入推断已延迟的上下文。 |
| TLB-L3-PTW1 | 通道 3 发出仅 VS 阶段页表请求 | `!reset && (io_ptw_req_3_valid && io_ptw_req_3_bits_s2xlate == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | load 变体 lane 3 来自 L1Prefetcher，不是外部 l2_tlb_req。s2xlate 是实际页表请求输出分类，可证明真实阶段请求；不靠当前 CSR 输入推断已延迟的上下文。 |
| TLB-L3-PTW2 | 通道 3 发出仅 G 阶段页表请求 | `!reset && (io_ptw_req_3_valid && io_ptw_req_3_bits_s2xlate == 2'd2)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | load 变体 lane 3 来自 L1Prefetcher，不是外部 l2_tlb_req。s2xlate 是实际页表请求输出分类，可证明真实阶段请求；不靠当前 CSR 输入推断已延迟的上下文。 |
| TLB-L3-PTW3 | 通道 3 发出VS 与 G 两阶段页表请求 | `!reset && (io_ptw_req_3_valid && io_ptw_req_3_bits_s2xlate == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | load 变体 lane 3 来自 L1Prefetcher，不是外部 l2_tlb_req。s2xlate 是实际页表请求输出分类，可证明真实阶段请求；不靠当前 CSR 输入推断已延迟的上下文。 |
| TLB-L3-REPLAY | 通道 3 TLB 重放通知置位 | `!reset && (io_tlbreplay_3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | load 变体 lane 3 来自 L1Prefetcher，不是外部 l2_tlb_req。有效性已由本输出自身逻辑表达；不推断内部等待原因。 |

## 物理保护交接

| 稳定编号 | 通俗特性 | 完整当前 IO condition | 预期行为（单独检查） | 边界 |
|---|---|---|---|---|
| TLB-L0-PMP | 通道 0 发出 PMP 检查请求 | `!reset && (io_pmp_0_valid)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 按该通道 io_pmp_*_bits_addr/cmd 和 io_pmpMode_* 检查交接；不把本拍请求与下一拍 PMP 结果相交。 |
| TLB-L1-PMP | 通道 1 发出 PMP 检查请求 | `!reset && (io_pmp_1_valid)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 按该通道 io_pmp_*_bits_addr/cmd 和 io_pmpMode_* 检查交接；不把本拍请求与下一拍 PMP 结果相交。 |
| TLB-L2-PMP | 通道 2 发出 PMP 检查请求 | `!reset && (io_pmp_2_valid)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 按该通道 io_pmp_*_bits_addr/cmd 和 io_pmpMode_* 检查交接；不把本拍请求与下一拍 PMP 结果相交。 |
| TLB-L3-PMP | 通道 3 发出 PMP 检查请求 | `!reset && (io_pmp_3_valid)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | load 变体 lane 3 来自 L1Prefetcher，不是外部 l2_tlb_req。按该通道 io_pmp_*_bits_addr/cmd 和 io_pmpMode_* 检查交接；不把本拍请求与下一拍 PMP 结果相交。 |

## 配置输入与权限环境

| 稳定编号 | 通俗特性 | 完整当前 IO condition | 预期行为（单独检查） | 边界 |
|---|---|---|---|---|
| TLB-CFG-SATP0 | satp 输入配置为 Bare 时请求出现 | `!reset && (io_requestor_0_req_valid && io_csr_satp_mode == 4'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | CSR 在 TLB 内存在 fenceDelay；只覆盖输入配置和请求并发，不命名为本事务已经采用该模式。 |
| TLB-CFG-SATP8 | satp 输入配置为 Sv39 时请求出现 | `!reset && (io_requestor_0_req_valid && io_csr_satp_mode == 4'd8)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | CSR 在 TLB 内存在 fenceDelay；只覆盖输入配置和请求并发，不命名为本事务已经采用该模式。 |
| TLB-CFG-SATP9 | satp 输入配置为 Sv48 时请求出现 | `!reset && (io_requestor_0_req_valid && io_csr_satp_mode == 4'd9)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | CSR 在 TLB 内存在 fenceDelay；只覆盖输入配置和请求并发，不命名为本事务已经采用该模式。 |
| TLB-CFG-VSATP0 | vsatp 输入配置为 Bare 时请求出现 | `!reset && (io_requestor_0_req_valid && io_csr_vsatp_mode == 4'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | CSR 在 TLB 内存在 fenceDelay；只覆盖输入配置和请求并发，不命名为本事务已经采用该模式。 |
| TLB-CFG-VSATP8 | vsatp 输入配置为 Sv39 时请求出现 | `!reset && (io_requestor_0_req_valid && io_csr_vsatp_mode == 4'd8)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | CSR 在 TLB 内存在 fenceDelay；只覆盖输入配置和请求并发，不命名为本事务已经采用该模式。 |
| TLB-CFG-VSATP9 | vsatp 输入配置为 Sv48 时请求出现 | `!reset && (io_requestor_0_req_valid && io_csr_vsatp_mode == 4'd9)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | CSR 在 TLB 内存在 fenceDelay；只覆盖输入配置和请求并发，不命名为本事务已经采用该模式。 |
| TLB-CFG-HGATP0 | hgatp 输入配置为 Bare 时请求出现 | `!reset && (io_requestor_0_req_valid && io_csr_hgatp_mode == 4'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | CSR 在 TLB 内存在 fenceDelay；只覆盖输入配置和请求并发，不命名为本事务已经采用该模式。 |
| TLB-CFG-HGATP8 | hgatp 输入配置为 Sv39x4 时请求出现 | `!reset && (io_requestor_0_req_valid && io_csr_hgatp_mode == 4'd8)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | CSR 在 TLB 内存在 fenceDelay；只覆盖输入配置和请求并发，不命名为本事务已经采用该模式。 |
| TLB-CFG-HGATP9 | hgatp 输入配置为 Sv48x4 时请求出现 | `!reset && (io_requestor_0_req_valid && io_csr_hgatp_mode == 4'd9)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | CSR 在 TLB 内存在 fenceDelay；只覆盖输入配置和请求并发，不命名为本事务已经采用该模式。 |
| TLB-MODE0 | U 数据权限输入配置与请求并发 | `!reset && (io_requestor_0_req_valid && io_csr_priv_dmode == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| TLB-MODE1 | S 数据权限输入配置与请求并发 | `!reset && (io_requestor_0_req_valid && io_csr_priv_dmode == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| TLB-MODE3 | M 数据权限输入配置与请求并发 | `!reset && (io_requestor_0_req_valid && io_csr_priv_dmode == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| TLB-PRIV-MXR0 | mxr=0 输入配置与请求并发 | `!reset && (io_requestor_0_req_valid && io_csr_priv_mxr == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| TLB-PRIV-MXR1 | mxr=1 输入配置与请求并发 | `!reset && (io_requestor_0_req_valid && io_csr_priv_mxr == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| TLB-PRIV-SUM0 | sum=0 输入配置与请求并发 | `!reset && (io_requestor_0_req_valid && io_csr_priv_sum == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| TLB-PRIV-SUM1 | sum=1 输入配置与请求并发 | `!reset && (io_requestor_0_req_valid && io_csr_priv_sum == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| TLB-PRIV-VMXR0 | vmxr=0 输入配置与请求并发 | `!reset && (io_requestor_0_req_valid && io_csr_priv_vmxr == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| TLB-PRIV-VMXR1 | vmxr=1 输入配置与请求并发 | `!reset && (io_requestor_0_req_valid && io_csr_priv_vmxr == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| TLB-PRIV-VSUM0 | vsum=0 输入配置与请求并发 | `!reset && (io_requestor_0_req_valid && io_csr_priv_vsum == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| TLB-PRIV-VSUM1 | vsum=1 输入配置与请求并发 | `!reset && (io_requestor_0_req_valid && io_csr_priv_vsum == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| TLB-PRIV-VIRT0 | virt=0 输入配置与请求并发 | `!reset && (io_requestor_0_req_valid && io_csr_priv_virt == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| TLB-PRIV-VIRT1 | virt=1 输入配置与请求并发 | `!reset && (io_requestor_0_req_valid && io_csr_priv_virt == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| TLB-PRIV-DEBUG0 | debug=0 输入配置与请求并发 | `!reset && (io_requestor_0_req_valid && io_csr_priv_debug == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| TLB-PRIV-DEBUG1 | debug=1 输入配置与请求并发 | `!reset && (io_requestor_0_req_valid && io_csr_priv_debug == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| TLB-PMM-MSECCFG0 | mseccfg 指针屏蔽输入为关闭指针屏蔽时请求出现 | `!reset && (io_requestor_0_req_valid && io_csr_pmm_mseccfg == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 本拍输入配置条件；实际有效地址由模式与屏蔽规则检查，不将寄存器选择条件省略后声称实际屏蔽已生效。 |
| TLB-PMM-MSECCFG2 | mseccfg 指针屏蔽输入为屏蔽高 7 位时请求出现 | `!reset && (io_requestor_0_req_valid && io_csr_pmm_mseccfg == 2'd2)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 本拍输入配置条件；实际有效地址由模式与屏蔽规则检查，不将寄存器选择条件省略后声称实际屏蔽已生效。 |
| TLB-PMM-MSECCFG3 | mseccfg 指针屏蔽输入为屏蔽高 16 位时请求出现 | `!reset && (io_requestor_0_req_valid && io_csr_pmm_mseccfg == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 本拍输入配置条件；实际有效地址由模式与屏蔽规则检查，不将寄存器选择条件省略后声称实际屏蔽已生效。 |
| TLB-PMM-MENVCFG0 | menvcfg 指针屏蔽输入为关闭指针屏蔽时请求出现 | `!reset && (io_requestor_0_req_valid && io_csr_pmm_menvcfg == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 本拍输入配置条件；实际有效地址由模式与屏蔽规则检查，不将寄存器选择条件省略后声称实际屏蔽已生效。 |
| TLB-PMM-MENVCFG2 | menvcfg 指针屏蔽输入为屏蔽高 7 位时请求出现 | `!reset && (io_requestor_0_req_valid && io_csr_pmm_menvcfg == 2'd2)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 本拍输入配置条件；实际有效地址由模式与屏蔽规则检查，不将寄存器选择条件省略后声称实际屏蔽已生效。 |
| TLB-PMM-MENVCFG3 | menvcfg 指针屏蔽输入为屏蔽高 16 位时请求出现 | `!reset && (io_requestor_0_req_valid && io_csr_pmm_menvcfg == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 本拍输入配置条件；实际有效地址由模式与屏蔽规则检查，不将寄存器选择条件省略后声称实际屏蔽已生效。 |
| TLB-PMM-HENVCFG0 | henvcfg 指针屏蔽输入为关闭指针屏蔽时请求出现 | `!reset && (io_requestor_0_req_valid && io_csr_pmm_henvcfg == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 本拍输入配置条件；实际有效地址由模式与屏蔽规则检查，不将寄存器选择条件省略后声称实际屏蔽已生效。 |
| TLB-PMM-HENVCFG2 | henvcfg 指针屏蔽输入为屏蔽高 7 位时请求出现 | `!reset && (io_requestor_0_req_valid && io_csr_pmm_henvcfg == 2'd2)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 本拍输入配置条件；实际有效地址由模式与屏蔽规则检查，不将寄存器选择条件省略后声称实际屏蔽已生效。 |
| TLB-PMM-HENVCFG3 | henvcfg 指针屏蔽输入为屏蔽高 16 位时请求出现 | `!reset && (io_requestor_0_req_valid && io_csr_pmm_henvcfg == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 本拍输入配置条件；实际有效地址由模式与屏蔽规则检查，不将寄存器选择条件省略后声称实际屏蔽已生效。 |
| TLB-PMM-HSTATUS0 | hstatus 指针屏蔽输入为关闭指针屏蔽时请求出现 | `!reset && (io_requestor_0_req_valid && io_csr_pmm_hstatus == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 本拍输入配置条件；实际有效地址由模式与屏蔽规则检查，不将寄存器选择条件省略后声称实际屏蔽已生效。 |
| TLB-PMM-HSTATUS2 | hstatus 指针屏蔽输入为屏蔽高 7 位时请求出现 | `!reset && (io_requestor_0_req_valid && io_csr_pmm_hstatus == 2'd2)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 本拍输入配置条件；实际有效地址由模式与屏蔽规则检查，不将寄存器选择条件省略后声称实际屏蔽已生效。 |
| TLB-PMM-HSTATUS3 | hstatus 指针屏蔽输入为屏蔽高 16 位时请求出现 | `!reset && (io_requestor_0_req_valid && io_csr_pmm_hstatus == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 本拍输入配置条件；实际有效地址由模式与屏蔽规则检查，不将寄存器选择条件省略后声称实际屏蔽已生效。 |
| TLB-PMM-SENVCFG0 | senvcfg 指针屏蔽输入为关闭指针屏蔽时请求出现 | `!reset && (io_requestor_0_req_valid && io_csr_pmm_senvcfg == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 本拍输入配置条件；实际有效地址由模式与屏蔽规则检查，不将寄存器选择条件省略后声称实际屏蔽已生效。 |
| TLB-PMM-SENVCFG2 | senvcfg 指针屏蔽输入为屏蔽高 7 位时请求出现 | `!reset && (io_requestor_0_req_valid && io_csr_pmm_senvcfg == 2'd2)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 本拍输入配置条件；实际有效地址由模式与屏蔽规则检查，不将寄存器选择条件省略后声称实际屏蔽已生效。 |
| TLB-PMM-SENVCFG3 | senvcfg 指针屏蔽输入为屏蔽高 16 位时请求出现 | `!reset && (io_requestor_0_req_valid && io_csr_pmm_senvcfg == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 本拍输入配置条件；实际有效地址由模式与屏蔽规则检查，不将寄存器选择条件省略后声称实际屏蔽已生效。 |

## 页表返回

| 稳定编号 | 通俗特性 | 完整当前 IO condition | 预期行为（单独检查） | 边界 |
|---|---|---|---|---|
| TLB-REFILL-S0 | 收到阶段编码 0 的页表返回 | `!reset && (io_ptw_resp_valid && io_ptw_resp_bits_s2xlate == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| TLB-REFILL-S1 | 收到阶段编码 1 的页表返回 | `!reset && (io_ptw_resp_valid && io_ptw_resp_bits_s2xlate == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| TLB-REFILL-S2 | 收到阶段编码 2 的页表返回 | `!reset && (io_ptw_resp_valid && io_ptw_resp_bits_s2xlate == 2'd2)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| TLB-REFILL-S3 | 收到阶段编码 3 的页表返回 | `!reset && (io_ptw_resp_valid && io_ptw_resp_bits_s2xlate == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| TLB-REFILL-S1-LEVEL0 | 页表返回 S1 level=0（4 KiB层级） | `!reset && (io_ptw_resp_valid && io_ptw_resp_bits_s2xlate != 2'd2 && io_ptw_resp_bits_s1_entry_v && !io_ptw_resp_bits_s1_pf && !io_ptw_resp_bits_s1_af && (io_ptw_resp_bits_s1_entry_perm_r \|\| io_ptw_resp_bits_s1_entry_perm_x) && io_ptw_resp_bits_s1_entry_level == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只在该阶段真实参与、无该阶段页表故障并返回叶子项时解释 level/权限/PBMT；另一阶段可能仍有故障，不把它称为完整访问成功。 |
| TLB-REFILL-S1-LEVEL1 | 页表返回 S1 level=1（2 MiB层级） | `!reset && (io_ptw_resp_valid && io_ptw_resp_bits_s2xlate != 2'd2 && io_ptw_resp_bits_s1_entry_v && !io_ptw_resp_bits_s1_pf && !io_ptw_resp_bits_s1_af && (io_ptw_resp_bits_s1_entry_perm_r \|\| io_ptw_resp_bits_s1_entry_perm_x) && io_ptw_resp_bits_s1_entry_level == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只在该阶段真实参与、无该阶段页表故障并返回叶子项时解释 level/权限/PBMT；另一阶段可能仍有故障，不把它称为完整访问成功。 |
| TLB-REFILL-S1-LEVEL2 | 页表返回 S1 level=2（1 GiB层级） | `!reset && (io_ptw_resp_valid && io_ptw_resp_bits_s2xlate != 2'd2 && io_ptw_resp_bits_s1_entry_v && !io_ptw_resp_bits_s1_pf && !io_ptw_resp_bits_s1_af && (io_ptw_resp_bits_s1_entry_perm_r \|\| io_ptw_resp_bits_s1_entry_perm_x) && io_ptw_resp_bits_s1_entry_level == 2'd2)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只在该阶段真实参与、无该阶段页表故障并返回叶子项时解释 level/权限/PBMT；另一阶段可能仍有故障，不把它称为完整访问成功。 |
| TLB-REFILL-S1-LEVEL3 | 页表返回 S1 level=3（512 GiB层级） | `!reset && (io_ptw_resp_valid && io_ptw_resp_bits_s2xlate != 2'd2 && io_ptw_resp_bits_s1_entry_v && !io_ptw_resp_bits_s1_pf && !io_ptw_resp_bits_s1_af && (io_ptw_resp_bits_s1_entry_perm_r \|\| io_ptw_resp_bits_s1_entry_perm_x) && io_ptw_resp_bits_s1_entry_level == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只在该阶段真实参与、无该阶段页表故障并返回叶子项时解释 level/权限/PBMT；另一阶段可能仍有故障，不把它称为完整访问成功。 |
| TLB-REFILL-S1-R0 | 页表返回 S1 权限位 r=0 | `!reset && (io_ptw_resp_valid && io_ptw_resp_bits_s2xlate != 2'd2 && io_ptw_resp_bits_s1_entry_v && !io_ptw_resp_bits_s1_pf && !io_ptw_resp_bits_s1_af && (io_ptw_resp_bits_s1_entry_perm_r \|\| io_ptw_resp_bits_s1_entry_perm_x) && io_ptw_resp_bits_s1_entry_perm_r == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只在该阶段真实参与、无该阶段页表故障并返回叶子项时解释 level/权限/PBMT；另一阶段可能仍有故障，不把它称为完整访问成功。 |
| TLB-REFILL-S1-R1 | 页表返回 S1 权限位 r=1 | `!reset && (io_ptw_resp_valid && io_ptw_resp_bits_s2xlate != 2'd2 && io_ptw_resp_bits_s1_entry_v && !io_ptw_resp_bits_s1_pf && !io_ptw_resp_bits_s1_af && (io_ptw_resp_bits_s1_entry_perm_r \|\| io_ptw_resp_bits_s1_entry_perm_x) && io_ptw_resp_bits_s1_entry_perm_r == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只在该阶段真实参与、无该阶段页表故障并返回叶子项时解释 level/权限/PBMT；另一阶段可能仍有故障，不把它称为完整访问成功。 |
| TLB-REFILL-S1-W0 | 页表返回 S1 权限位 w=0 | `!reset && (io_ptw_resp_valid && io_ptw_resp_bits_s2xlate != 2'd2 && io_ptw_resp_bits_s1_entry_v && !io_ptw_resp_bits_s1_pf && !io_ptw_resp_bits_s1_af && (io_ptw_resp_bits_s1_entry_perm_r \|\| io_ptw_resp_bits_s1_entry_perm_x) && io_ptw_resp_bits_s1_entry_perm_w == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只在该阶段真实参与、无该阶段页表故障并返回叶子项时解释 level/权限/PBMT；另一阶段可能仍有故障，不把它称为完整访问成功。 |
| TLB-REFILL-S1-W1 | 页表返回 S1 权限位 w=1 | `!reset && (io_ptw_resp_valid && io_ptw_resp_bits_s2xlate != 2'd2 && io_ptw_resp_bits_s1_entry_v && !io_ptw_resp_bits_s1_pf && !io_ptw_resp_bits_s1_af && (io_ptw_resp_bits_s1_entry_perm_r \|\| io_ptw_resp_bits_s1_entry_perm_x) && io_ptw_resp_bits_s1_entry_perm_w == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只在该阶段真实参与、无该阶段页表故障并返回叶子项时解释 level/权限/PBMT；另一阶段可能仍有故障，不把它称为完整访问成功。 |
| TLB-REFILL-S1-X0 | 页表返回 S1 权限位 x=0 | `!reset && (io_ptw_resp_valid && io_ptw_resp_bits_s2xlate != 2'd2 && io_ptw_resp_bits_s1_entry_v && !io_ptw_resp_bits_s1_pf && !io_ptw_resp_bits_s1_af && (io_ptw_resp_bits_s1_entry_perm_r \|\| io_ptw_resp_bits_s1_entry_perm_x) && io_ptw_resp_bits_s1_entry_perm_x == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只在该阶段真实参与、无该阶段页表故障并返回叶子项时解释 level/权限/PBMT；另一阶段可能仍有故障，不把它称为完整访问成功。 |
| TLB-REFILL-S1-X1 | 页表返回 S1 权限位 x=1 | `!reset && (io_ptw_resp_valid && io_ptw_resp_bits_s2xlate != 2'd2 && io_ptw_resp_bits_s1_entry_v && !io_ptw_resp_bits_s1_pf && !io_ptw_resp_bits_s1_af && (io_ptw_resp_bits_s1_entry_perm_r \|\| io_ptw_resp_bits_s1_entry_perm_x) && io_ptw_resp_bits_s1_entry_perm_x == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只在该阶段真实参与、无该阶段页表故障并返回叶子项时解释 level/权限/PBMT；另一阶段可能仍有故障，不把它称为完整访问成功。 |
| TLB-REFILL-S1-U0 | 页表返回 S1 权限位 u=0 | `!reset && (io_ptw_resp_valid && io_ptw_resp_bits_s2xlate != 2'd2 && io_ptw_resp_bits_s1_entry_v && !io_ptw_resp_bits_s1_pf && !io_ptw_resp_bits_s1_af && (io_ptw_resp_bits_s1_entry_perm_r \|\| io_ptw_resp_bits_s1_entry_perm_x) && io_ptw_resp_bits_s1_entry_perm_u == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只在该阶段真实参与、无该阶段页表故障并返回叶子项时解释 level/权限/PBMT；另一阶段可能仍有故障，不把它称为完整访问成功。 |
| TLB-REFILL-S1-U1 | 页表返回 S1 权限位 u=1 | `!reset && (io_ptw_resp_valid && io_ptw_resp_bits_s2xlate != 2'd2 && io_ptw_resp_bits_s1_entry_v && !io_ptw_resp_bits_s1_pf && !io_ptw_resp_bits_s1_af && (io_ptw_resp_bits_s1_entry_perm_r \|\| io_ptw_resp_bits_s1_entry_perm_x) && io_ptw_resp_bits_s1_entry_perm_u == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只在该阶段真实参与、无该阶段页表故障并返回叶子项时解释 level/权限/PBMT；另一阶段可能仍有故障，不把它称为完整访问成功。 |
| TLB-REFILL-S1-A0 | 页表返回 S1 权限位 a=0 | `!reset && (io_ptw_resp_valid && io_ptw_resp_bits_s2xlate != 2'd2 && io_ptw_resp_bits_s1_entry_v && !io_ptw_resp_bits_s1_pf && !io_ptw_resp_bits_s1_af && (io_ptw_resp_bits_s1_entry_perm_r \|\| io_ptw_resp_bits_s1_entry_perm_x) && io_ptw_resp_bits_s1_entry_perm_a == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只在该阶段真实参与、无该阶段页表故障并返回叶子项时解释 level/权限/PBMT；另一阶段可能仍有故障，不把它称为完整访问成功。 |
| TLB-REFILL-S1-A1 | 页表返回 S1 权限位 a=1 | `!reset && (io_ptw_resp_valid && io_ptw_resp_bits_s2xlate != 2'd2 && io_ptw_resp_bits_s1_entry_v && !io_ptw_resp_bits_s1_pf && !io_ptw_resp_bits_s1_af && (io_ptw_resp_bits_s1_entry_perm_r \|\| io_ptw_resp_bits_s1_entry_perm_x) && io_ptw_resp_bits_s1_entry_perm_a == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只在该阶段真实参与、无该阶段页表故障并返回叶子项时解释 level/权限/PBMT；另一阶段可能仍有故障，不把它称为完整访问成功。 |
| TLB-REFILL-S1-D0 | 页表返回 S1 权限位 d=0 | `!reset && (io_ptw_resp_valid && io_ptw_resp_bits_s2xlate != 2'd2 && io_ptw_resp_bits_s1_entry_v && !io_ptw_resp_bits_s1_pf && !io_ptw_resp_bits_s1_af && (io_ptw_resp_bits_s1_entry_perm_r \|\| io_ptw_resp_bits_s1_entry_perm_x) && io_ptw_resp_bits_s1_entry_perm_d == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只在该阶段真实参与、无该阶段页表故障并返回叶子项时解释 level/权限/PBMT；另一阶段可能仍有故障，不把它称为完整访问成功。 |
| TLB-REFILL-S1-D1 | 页表返回 S1 权限位 d=1 | `!reset && (io_ptw_resp_valid && io_ptw_resp_bits_s2xlate != 2'd2 && io_ptw_resp_bits_s1_entry_v && !io_ptw_resp_bits_s1_pf && !io_ptw_resp_bits_s1_af && (io_ptw_resp_bits_s1_entry_perm_r \|\| io_ptw_resp_bits_s1_entry_perm_x) && io_ptw_resp_bits_s1_entry_perm_d == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只在该阶段真实参与、无该阶段页表故障并返回叶子项时解释 level/权限/PBMT；另一阶段可能仍有故障，不把它称为完整访问成功。 |
| TLB-REFILL-S1-G0 | 页表返回 S1 权限位 g=0 | `!reset && (io_ptw_resp_valid && io_ptw_resp_bits_s2xlate != 2'd2 && io_ptw_resp_bits_s1_entry_v && !io_ptw_resp_bits_s1_pf && !io_ptw_resp_bits_s1_af && (io_ptw_resp_bits_s1_entry_perm_r \|\| io_ptw_resp_bits_s1_entry_perm_x) && io_ptw_resp_bits_s1_entry_perm_g == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只在该阶段真实参与、无该阶段页表故障并返回叶子项时解释 level/权限/PBMT；另一阶段可能仍有故障，不把它称为完整访问成功。 |
| TLB-REFILL-S1-G1 | 页表返回 S1 权限位 g=1 | `!reset && (io_ptw_resp_valid && io_ptw_resp_bits_s2xlate != 2'd2 && io_ptw_resp_bits_s1_entry_v && !io_ptw_resp_bits_s1_pf && !io_ptw_resp_bits_s1_af && (io_ptw_resp_bits_s1_entry_perm_r \|\| io_ptw_resp_bits_s1_entry_perm_x) && io_ptw_resp_bits_s1_entry_perm_g == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只在该阶段真实参与、无该阶段页表故障并返回叶子项时解释 level/权限/PBMT；另一阶段可能仍有故障，不把它称为完整访问成功。 |
| TLB-REFILL-S1-PBMT0 | 页表返回 S1 PBMT=0 | `!reset && (io_ptw_resp_valid && io_ptw_resp_bits_s2xlate != 2'd2 && io_ptw_resp_bits_s1_entry_v && !io_ptw_resp_bits_s1_pf && !io_ptw_resp_bits_s1_af && (io_ptw_resp_bits_s1_entry_perm_r \|\| io_ptw_resp_bits_s1_entry_perm_x) && io_ptw_resp_bits_s1_entry_pbmt == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只在该阶段真实参与、无该阶段页表故障并返回叶子项时解释 level/权限/PBMT；另一阶段可能仍有故障，不把它称为完整访问成功。 |
| TLB-REFILL-S1-PBMT1 | 页表返回 S1 PBMT=1 | `!reset && (io_ptw_resp_valid && io_ptw_resp_bits_s2xlate != 2'd2 && io_ptw_resp_bits_s1_entry_v && !io_ptw_resp_bits_s1_pf && !io_ptw_resp_bits_s1_af && (io_ptw_resp_bits_s1_entry_perm_r \|\| io_ptw_resp_bits_s1_entry_perm_x) && io_ptw_resp_bits_s1_entry_pbmt == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只在该阶段真实参与、无该阶段页表故障并返回叶子项时解释 level/权限/PBMT；另一阶段可能仍有故障，不把它称为完整访问成功。 |
| TLB-REFILL-S1-PBMT2 | 页表返回 S1 PBMT=2 | `!reset && (io_ptw_resp_valid && io_ptw_resp_bits_s2xlate != 2'd2 && io_ptw_resp_bits_s1_entry_v && !io_ptw_resp_bits_s1_pf && !io_ptw_resp_bits_s1_af && (io_ptw_resp_bits_s1_entry_perm_r \|\| io_ptw_resp_bits_s1_entry_perm_x) && io_ptw_resp_bits_s1_entry_pbmt == 2'd2)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只在该阶段真实参与、无该阶段页表故障并返回叶子项时解释 level/权限/PBMT；另一阶段可能仍有故障，不把它称为完整访问成功。 |
| TLB-REFILL-S2-LEVEL0 | 页表返回 S2 level=0（4 KiB层级） | `!reset && (io_ptw_resp_valid && (io_ptw_resp_bits_s2xlate == 2'd2 \|\| io_ptw_resp_bits_s2xlate == 2'd3) && !io_ptw_resp_bits_s2_gpf && !io_ptw_resp_bits_s2_gaf && (io_ptw_resp_bits_s2_entry_perm_r \|\| io_ptw_resp_bits_s2_entry_perm_x) && io_ptw_resp_bits_s2_entry_level == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只在该阶段真实参与、无该阶段页表故障并返回叶子项时解释 level/权限/PBMT；另一阶段可能仍有故障，不把它称为完整访问成功。 |
| TLB-REFILL-S2-LEVEL1 | 页表返回 S2 level=1（2 MiB层级） | `!reset && (io_ptw_resp_valid && (io_ptw_resp_bits_s2xlate == 2'd2 \|\| io_ptw_resp_bits_s2xlate == 2'd3) && !io_ptw_resp_bits_s2_gpf && !io_ptw_resp_bits_s2_gaf && (io_ptw_resp_bits_s2_entry_perm_r \|\| io_ptw_resp_bits_s2_entry_perm_x) && io_ptw_resp_bits_s2_entry_level == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只在该阶段真实参与、无该阶段页表故障并返回叶子项时解释 level/权限/PBMT；另一阶段可能仍有故障，不把它称为完整访问成功。 |
| TLB-REFILL-S2-LEVEL2 | 页表返回 S2 level=2（1 GiB层级） | `!reset && (io_ptw_resp_valid && (io_ptw_resp_bits_s2xlate == 2'd2 \|\| io_ptw_resp_bits_s2xlate == 2'd3) && !io_ptw_resp_bits_s2_gpf && !io_ptw_resp_bits_s2_gaf && (io_ptw_resp_bits_s2_entry_perm_r \|\| io_ptw_resp_bits_s2_entry_perm_x) && io_ptw_resp_bits_s2_entry_level == 2'd2)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只在该阶段真实参与、无该阶段页表故障并返回叶子项时解释 level/权限/PBMT；另一阶段可能仍有故障，不把它称为完整访问成功。 |
| TLB-REFILL-S2-LEVEL3 | 页表返回 S2 level=3（512 GiB层级） | `!reset && (io_ptw_resp_valid && (io_ptw_resp_bits_s2xlate == 2'd2 \|\| io_ptw_resp_bits_s2xlate == 2'd3) && !io_ptw_resp_bits_s2_gpf && !io_ptw_resp_bits_s2_gaf && (io_ptw_resp_bits_s2_entry_perm_r \|\| io_ptw_resp_bits_s2_entry_perm_x) && io_ptw_resp_bits_s2_entry_level == 2'd3)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只在该阶段真实参与、无该阶段页表故障并返回叶子项时解释 level/权限/PBMT；另一阶段可能仍有故障，不把它称为完整访问成功。 |
| TLB-REFILL-S2-R0 | 页表返回 S2 权限位 r=0 | `!reset && (io_ptw_resp_valid && (io_ptw_resp_bits_s2xlate == 2'd2 \|\| io_ptw_resp_bits_s2xlate == 2'd3) && !io_ptw_resp_bits_s2_gpf && !io_ptw_resp_bits_s2_gaf && (io_ptw_resp_bits_s2_entry_perm_r \|\| io_ptw_resp_bits_s2_entry_perm_x) && io_ptw_resp_bits_s2_entry_perm_r == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只在该阶段真实参与、无该阶段页表故障并返回叶子项时解释 level/权限/PBMT；另一阶段可能仍有故障，不把它称为完整访问成功。 |
| TLB-REFILL-S2-R1 | 页表返回 S2 权限位 r=1 | `!reset && (io_ptw_resp_valid && (io_ptw_resp_bits_s2xlate == 2'd2 \|\| io_ptw_resp_bits_s2xlate == 2'd3) && !io_ptw_resp_bits_s2_gpf && !io_ptw_resp_bits_s2_gaf && (io_ptw_resp_bits_s2_entry_perm_r \|\| io_ptw_resp_bits_s2_entry_perm_x) && io_ptw_resp_bits_s2_entry_perm_r == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只在该阶段真实参与、无该阶段页表故障并返回叶子项时解释 level/权限/PBMT；另一阶段可能仍有故障，不把它称为完整访问成功。 |
| TLB-REFILL-S2-W0 | 页表返回 S2 权限位 w=0 | `!reset && (io_ptw_resp_valid && (io_ptw_resp_bits_s2xlate == 2'd2 \|\| io_ptw_resp_bits_s2xlate == 2'd3) && !io_ptw_resp_bits_s2_gpf && !io_ptw_resp_bits_s2_gaf && (io_ptw_resp_bits_s2_entry_perm_r \|\| io_ptw_resp_bits_s2_entry_perm_x) && io_ptw_resp_bits_s2_entry_perm_w == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只在该阶段真实参与、无该阶段页表故障并返回叶子项时解释 level/权限/PBMT；另一阶段可能仍有故障，不把它称为完整访问成功。 |
| TLB-REFILL-S2-W1 | 页表返回 S2 权限位 w=1 | `!reset && (io_ptw_resp_valid && (io_ptw_resp_bits_s2xlate == 2'd2 \|\| io_ptw_resp_bits_s2xlate == 2'd3) && !io_ptw_resp_bits_s2_gpf && !io_ptw_resp_bits_s2_gaf && (io_ptw_resp_bits_s2_entry_perm_r \|\| io_ptw_resp_bits_s2_entry_perm_x) && io_ptw_resp_bits_s2_entry_perm_w == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只在该阶段真实参与、无该阶段页表故障并返回叶子项时解释 level/权限/PBMT；另一阶段可能仍有故障，不把它称为完整访问成功。 |
| TLB-REFILL-S2-X0 | 页表返回 S2 权限位 x=0 | `!reset && (io_ptw_resp_valid && (io_ptw_resp_bits_s2xlate == 2'd2 \|\| io_ptw_resp_bits_s2xlate == 2'd3) && !io_ptw_resp_bits_s2_gpf && !io_ptw_resp_bits_s2_gaf && (io_ptw_resp_bits_s2_entry_perm_r \|\| io_ptw_resp_bits_s2_entry_perm_x) && io_ptw_resp_bits_s2_entry_perm_x == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只在该阶段真实参与、无该阶段页表故障并返回叶子项时解释 level/权限/PBMT；另一阶段可能仍有故障，不把它称为完整访问成功。 |
| TLB-REFILL-S2-X1 | 页表返回 S2 权限位 x=1 | `!reset && (io_ptw_resp_valid && (io_ptw_resp_bits_s2xlate == 2'd2 \|\| io_ptw_resp_bits_s2xlate == 2'd3) && !io_ptw_resp_bits_s2_gpf && !io_ptw_resp_bits_s2_gaf && (io_ptw_resp_bits_s2_entry_perm_r \|\| io_ptw_resp_bits_s2_entry_perm_x) && io_ptw_resp_bits_s2_entry_perm_x == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只在该阶段真实参与、无该阶段页表故障并返回叶子项时解释 level/权限/PBMT；另一阶段可能仍有故障，不把它称为完整访问成功。 |
| TLB-REFILL-S2-U1 | 页表返回 S2 权限位 u=1 | `!reset && (io_ptw_resp_valid && (io_ptw_resp_bits_s2xlate == 2'd2 \|\| io_ptw_resp_bits_s2xlate == 2'd3) && !io_ptw_resp_bits_s2_gpf && !io_ptw_resp_bits_s2_gaf && (io_ptw_resp_bits_s2_entry_perm_r \|\| io_ptw_resp_bits_s2_entry_perm_x) && io_ptw_resp_bits_s2_entry_perm_u == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只在该阶段真实参与、无该阶段页表故障并返回叶子项时解释 level/权限/PBMT；另一阶段可能仍有故障，不把它称为完整访问成功。 |
| TLB-REFILL-S2-A1 | 页表返回 S2 权限位 a=1 | `!reset && (io_ptw_resp_valid && (io_ptw_resp_bits_s2xlate == 2'd2 \|\| io_ptw_resp_bits_s2xlate == 2'd3) && !io_ptw_resp_bits_s2_gpf && !io_ptw_resp_bits_s2_gaf && (io_ptw_resp_bits_s2_entry_perm_r \|\| io_ptw_resp_bits_s2_entry_perm_x) && io_ptw_resp_bits_s2_entry_perm_a == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只在该阶段真实参与、无该阶段页表故障并返回叶子项时解释 level/权限/PBMT；另一阶段可能仍有故障，不把它称为完整访问成功。 |
| TLB-REFILL-S2-D0 | 页表返回 S2 权限位 d=0 | `!reset && (io_ptw_resp_valid && (io_ptw_resp_bits_s2xlate == 2'd2 \|\| io_ptw_resp_bits_s2xlate == 2'd3) && !io_ptw_resp_bits_s2_gpf && !io_ptw_resp_bits_s2_gaf && (io_ptw_resp_bits_s2_entry_perm_r \|\| io_ptw_resp_bits_s2_entry_perm_x) && io_ptw_resp_bits_s2_entry_perm_d == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只在该阶段真实参与、无该阶段页表故障并返回叶子项时解释 level/权限/PBMT；另一阶段可能仍有故障，不把它称为完整访问成功。 |
| TLB-REFILL-S2-D1 | 页表返回 S2 权限位 d=1 | `!reset && (io_ptw_resp_valid && (io_ptw_resp_bits_s2xlate == 2'd2 \|\| io_ptw_resp_bits_s2xlate == 2'd3) && !io_ptw_resp_bits_s2_gpf && !io_ptw_resp_bits_s2_gaf && (io_ptw_resp_bits_s2_entry_perm_r \|\| io_ptw_resp_bits_s2_entry_perm_x) && io_ptw_resp_bits_s2_entry_perm_d == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只在该阶段真实参与、无该阶段页表故障并返回叶子项时解释 level/权限/PBMT；另一阶段可能仍有故障，不把它称为完整访问成功。 |
| TLB-REFILL-S2-G0 | 页表返回 S2 权限位 g=0 | `!reset && (io_ptw_resp_valid && (io_ptw_resp_bits_s2xlate == 2'd2 \|\| io_ptw_resp_bits_s2xlate == 2'd3) && !io_ptw_resp_bits_s2_gpf && !io_ptw_resp_bits_s2_gaf && (io_ptw_resp_bits_s2_entry_perm_r \|\| io_ptw_resp_bits_s2_entry_perm_x) && io_ptw_resp_bits_s2_entry_perm_g == 1'b0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只在该阶段真实参与、无该阶段页表故障并返回叶子项时解释 level/权限/PBMT；另一阶段可能仍有故障，不把它称为完整访问成功。 |
| TLB-REFILL-S2-G1 | 页表返回 S2 权限位 g=1 | `!reset && (io_ptw_resp_valid && (io_ptw_resp_bits_s2xlate == 2'd2 \|\| io_ptw_resp_bits_s2xlate == 2'd3) && !io_ptw_resp_bits_s2_gpf && !io_ptw_resp_bits_s2_gaf && (io_ptw_resp_bits_s2_entry_perm_r \|\| io_ptw_resp_bits_s2_entry_perm_x) && io_ptw_resp_bits_s2_entry_perm_g == 1'b1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只在该阶段真实参与、无该阶段页表故障并返回叶子项时解释 level/权限/PBMT；另一阶段可能仍有故障，不把它称为完整访问成功。 |
| TLB-REFILL-S2-PBMT0 | 页表返回 S2 PBMT=0 | `!reset && (io_ptw_resp_valid && (io_ptw_resp_bits_s2xlate == 2'd2 \|\| io_ptw_resp_bits_s2xlate == 2'd3) && !io_ptw_resp_bits_s2_gpf && !io_ptw_resp_bits_s2_gaf && (io_ptw_resp_bits_s2_entry_perm_r \|\| io_ptw_resp_bits_s2_entry_perm_x) && io_ptw_resp_bits_s2_entry_pbmt == 2'd0)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只在该阶段真实参与、无该阶段页表故障并返回叶子项时解释 level/权限/PBMT；另一阶段可能仍有故障，不把它称为完整访问成功。 |
| TLB-REFILL-S2-PBMT1 | 页表返回 S2 PBMT=1 | `!reset && (io_ptw_resp_valid && (io_ptw_resp_bits_s2xlate == 2'd2 \|\| io_ptw_resp_bits_s2xlate == 2'd3) && !io_ptw_resp_bits_s2_gpf && !io_ptw_resp_bits_s2_gaf && (io_ptw_resp_bits_s2_entry_perm_r \|\| io_ptw_resp_bits_s2_entry_perm_x) && io_ptw_resp_bits_s2_entry_pbmt == 2'd1)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只在该阶段真实参与、无该阶段页表故障并返回叶子项时解释 level/权限/PBMT；另一阶段可能仍有故障，不把它称为完整访问成功。 |
| TLB-REFILL-S2-PBMT2 | 页表返回 S2 PBMT=2 | `!reset && (io_ptw_resp_valid && (io_ptw_resp_bits_s2xlate == 2'd2 \|\| io_ptw_resp_bits_s2xlate == 2'd3) && !io_ptw_resp_bits_s2_gpf && !io_ptw_resp_bits_s2_gaf && (io_ptw_resp_bits_s2_entry_perm_r \|\| io_ptw_resp_bits_s2_entry_perm_x) && io_ptw_resp_bits_s2_entry_pbmt == 2'd2)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | 只在该阶段真实参与、无该阶段页表故障并返回叶子项时解释 level/权限/PBMT；另一阶段可能仍有故障，不把它称为完整访问成功。 |
| TLB-REFILL-S1_PF | 页表返回携带 s1_pf | `!reset && (io_ptw_resp_valid && io_ptw_resp_bits_s1_pf)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| TLB-REFILL-S1_AF | 页表返回携带 s1_af | `!reset && (io_ptw_resp_valid && io_ptw_resp_bits_s1_af)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| TLB-REFILL-S2_GPF | 页表返回携带 s2_gpf | `!reset && (io_ptw_resp_valid && io_ptw_resp_bits_s2_gpf)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| TLB-REFILL-S2_GAF | 页表返回携带 s2_gaf | `!reset && (io_ptw_resp_valid && io_ptw_resp_bits_s2_gaf)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |
| TLB-REFILL-GETGPA | 页表返回携带 getGpa | `!reset && (io_ptw_resp_valid && io_ptw_resp_bits_getGpa)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 |  |

## 不可达或无有效语义的排除项

| 编号 | 原事件 | 排除原因 |
|---|---|---|
| TLB-L3-CMD1 | 通道 3 写翻译命令输入 | 当前 load 变体 lane 3 真实连接 L1Prefetcher；有效请求 cmd=0、size=3、isPrefetch=1，checkfullva/kill/no_translate=0；hyperinst/hlvx/frm_mabuf 为 DontCare 且生成有效请求时清零，原正向条件不可达。 |
| TLB-L3-NO_TRANSLATE | 通道 3 要求直接物理地址处理 | 当前 load 变体 lane 3 真实连接 L1Prefetcher；有效请求 cmd=0、size=3、isPrefetch=1，checkfullva/kill/no_translate=0；hyperinst/hlvx/frm_mabuf 为 DontCare 且生成有效请求时清零，原正向条件不可达。 |
| TLB-L3-CHECKFULLVA | 通道 3 要求完整虚拟地址检查 | 当前 load 变体 lane 3 真实连接 L1Prefetcher；有效请求 cmd=0、size=3、isPrefetch=1，checkfullva/kill/no_translate=0；hyperinst/hlvx/frm_mabuf 为 DontCare 且生成有效请求时清零，原正向条件不可达。 |
| TLB-L3-HYPERINST | 通道 3 带 hypervisor 显式访问属性 | 当前 load 变体 lane 3 真实连接 L1Prefetcher；有效请求 cmd=0、size=3、isPrefetch=1，checkfullva/kill/no_translate=0；hyperinst/hlvx/frm_mabuf 为 DontCare 且生成有效请求时清零，原正向条件不可达。 |
| TLB-L3-HLVX | 通道 3 带 HLVX 执行权限属性 | 当前 load 变体 lane 3 真实连接 L1Prefetcher；有效请求 cmd=0、size=3、isPrefetch=1，checkfullva/kill/no_translate=0；hyperinst/hlvx/frm_mabuf 为 DontCare 且生成有效请求时清零，原正向条件不可达。 |
| TLB-L3-FRM_MABUF | 通道 3 来自跨界访问缓冲 | 当前 load 变体 lane 3 真实连接 L1Prefetcher；有效请求 cmd=0、size=3、isPrefetch=1，checkfullva/kill/no_translate=0；hyperinst/hlvx/frm_mabuf 为 DontCare 且生成有效请求时清零，原正向条件不可达。 |
| TLB-L3-KILL | 通道 3 请求自身携带取消属性 | 当前 load 变体 lane 3 真实连接 L1Prefetcher；有效请求 cmd=0、size=3、isPrefetch=1，checkfullva/kill/no_translate=0；hyperinst/hlvx/frm_mabuf 为 DontCare 且生成有效请求时清零，原正向条件不可达。 |
| TLB-L3-SIZE0 | 通道 3 输入大小编码 0 | 当前 load 变体 lane 3 真实连接 L1Prefetcher；有效请求 cmd=0、size=3、isPrefetch=1，checkfullva/kill/no_translate=0；hyperinst/hlvx/frm_mabuf 为 DontCare 且生成有效请求时清零，原正向条件不可达。 |
| TLB-L3-SIZE1 | 通道 3 输入大小编码 1 | 当前 load 变体 lane 3 真实连接 L1Prefetcher；有效请求 cmd=0、size=3、isPrefetch=1，checkfullva/kill/no_translate=0；hyperinst/hlvx/frm_mabuf 为 DontCare 且生成有效请求时清零，原正向条件不可达。 |
| TLB-L3-SIZE2 | 通道 3 输入大小编码 2 | 当前 load 变体 lane 3 真实连接 L1Prefetcher；有效请求 cmd=0、size=3、isPrefetch=1，checkfullva/kill/no_translate=0；hyperinst/hlvx/frm_mabuf 为 DontCare 且生成有效请求时清零，原正向条件不可达。 |


## 16 字节向量请求补充

| 稳定编号 | 通俗特性 | 完整当前 IO condition | 预期行为（单独检查） | 边界 |
|---|---|---|---|---|
| TLB-L0-SIZE4 | 通道 0 输入 16 字节向量访问大小编码 4 | `!reset && (io_requestor_0_req_valid && io_requestor_0_req_bits_size == 3'd4)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | LoadUnit.scala:396 对向量访问使用 alignedType；连续地址向量片段 alignedType=4，是实际可达 16 字节大小。 |
| TLB-L1-SIZE4 | 通道 1 输入 16 字节向量访问大小编码 4 | `!reset && (io_requestor_1_req_valid && io_requestor_1_req_bits_size == 3'd4)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | LoadUnit.scala:396 对向量访问使用 alignedType；连续地址向量片段 alignedType=4，是实际可达 16 字节大小。 |
| TLB-L2-SIZE4 | 通道 2 输入 16 字节向量访问大小编码 4 | `!reset && (io_requestor_2_req_valid && io_requestor_2_req_bits_size == 3'd4)` | 协议、数据和事务归属由独立 checker 检查；本条件只统计场景发生。 | LoadUnit.scala:396 对向量访问使用 alignedType；连续地址向量片段 alignedType=4，是实际可达 16 字节大小。 |

## 无故障阶段字段的不可达组合

| 编号 | 原事件 | 排除原因 |
|---|---|---|
| TLB-REFILL-S2-U0 | 页表返回 S2 权限位 u=0 | G-stage 无故障叶子项必须 U=1 且 A=1；MMUBundle.scala:796-803 将 U=0 或 A=0 判为 gpf。该字段=0 与本行无 gpf 门控互斥，不能留作合法正向目标。 |
| TLB-REFILL-S2-A0 | 页表返回 S2 权限位 a=0 | G-stage 无故障叶子项必须 U=1 且 A=1；MMUBundle.scala:796-803 将 U=0 或 A=0 判为 gpf。该字段=0 与本行无 gpf 门控互斥，不能留作合法正向目标。 |

## 全部实际端口核对

本表来自生成模块头；字段存在不代表该实例所有可能取值都可达。功能条件只使用上表明确有效的 payload。

### TLBNonBlock

| 真实 Verilog 端口 | 方向 | 位宽 |
|---|---|---|
| `clock` | input | `1` |
| `reset` | input | `1` |
| `io_sfence_valid` | input | `1` |
| `io_sfence_bits_rs1` | input | `1` |
| `io_sfence_bits_rs2` | input | `1` |
| `io_sfence_bits_addr` | input | `[49:0]` |
| `io_sfence_bits_id` | input | `[15:0]` |
| `io_sfence_bits_flushPipe` | input | `1` |
| `io_sfence_bits_hv` | input | `1` |
| `io_sfence_bits_hg` | input | `1` |
| `io_csr_satp_mode` | input | `[3:0]` |
| `io_csr_satp_asid` | input | `[15:0]` |
| `io_csr_satp_changed` | input | `1` |
| `io_csr_vsatp_mode` | input | `[3:0]` |
| `io_csr_vsatp_asid` | input | `[15:0]` |
| `io_csr_vsatp_changed` | input | `1` |
| `io_csr_hgatp_mode` | input | `[3:0]` |
| `io_csr_hgatp_vmid` | input | `[15:0]` |
| `io_csr_hgatp_changed` | input | `1` |
| `io_csr_mbmc_BME` | input | `1` |
| `io_csr_mbmc_CMODE` | input | `1` |
| `io_csr_priv_mxr` | input | `1` |
| `io_csr_priv_sum` | input | `1` |
| `io_csr_priv_vmxr` | input | `1` |
| `io_csr_priv_vsum` | input | `1` |
| `io_csr_priv_virt` | input | `1` |
| `io_csr_priv_virt_changed` | input | `1` |
| `io_csr_priv_spvp` | input | `1` |
| `io_csr_priv_imode` | input | `[1:0]` |
| `io_csr_priv_dmode` | input | `[1:0]` |
| `io_csr_priv_debug` | input | `1` |
| `io_csr_pmm_mseccfg` | input | `[1:0]` |
| `io_csr_pmm_menvcfg` | input | `[1:0]` |
| `io_csr_pmm_henvcfg` | input | `[1:0]` |
| `io_csr_pmm_hstatus` | input | `[1:0]` |
| `io_csr_pmm_senvcfg` | input | `[1:0]` |
| `io_requestor_0_req_valid` | input | `1` |
| `io_requestor_0_req_bits_vaddr` | input | `[49:0]` |
| `io_requestor_0_req_bits_fullva` | input | `[63:0]` |
| `io_requestor_0_req_bits_checkfullva` | input | `1` |
| `io_requestor_0_req_bits_cmd` | input | `[2:0]` |
| `io_requestor_0_req_bits_hyperinst` | input | `1` |
| `io_requestor_0_req_bits_hlvx` | input | `1` |
| `io_requestor_0_req_bits_size` | input | `[2:0]` |
| `io_requestor_0_req_bits_kill` | input | `1` |
| `io_requestor_0_req_bits_isPrefetch` | input | `1` |
| `io_requestor_0_req_bits_no_translate` | input | `1` |
| `io_requestor_0_req_bits_pmp_addr` | input | `[47:0]` |
| `io_requestor_0_req_bits_frm_mabuf` | input | `1` |
| `io_requestor_0_req_bits_debug_robIdx_flag` | input | `1` |
| `io_requestor_0_req_bits_debug_robIdx_value` | input | `[7:0]` |
| `io_requestor_0_req_kill` | input | `1` |
| `io_requestor_0_resp_valid` | output | `1` |
| `io_requestor_0_resp_bits_paddr_0` | output | `[47:0]` |
| `io_requestor_0_resp_bits_paddr_1` | output | `[47:0]` |
| `io_requestor_0_resp_bits_gpaddr_0` | output | `[63:0]` |
| `io_requestor_0_resp_bits_fullva` | output | `[63:0]` |
| `io_requestor_0_resp_bits_triggerVa` | output | `[63:0]` |
| `io_requestor_0_resp_bits_pbmt_0` | output | `[1:0]` |
| `io_requestor_0_resp_bits_miss` | output | `1` |
| `io_requestor_0_resp_bits_isForVSnonLeafPTE` | output | `1` |
| `io_requestor_0_resp_bits_excp_0_vaNeedExt` | output | `1` |
| `io_requestor_0_resp_bits_excp_0_isHyper` | output | `1` |
| `io_requestor_0_resp_bits_excp_0_gpf_ld` | output | `1` |
| `io_requestor_0_resp_bits_excp_0_gpf_st` | output | `1` |
| `io_requestor_0_resp_bits_excp_0_pf_ld` | output | `1` |
| `io_requestor_0_resp_bits_excp_0_pf_st` | output | `1` |
| `io_requestor_0_resp_bits_excp_0_af_ld` | output | `1` |
| `io_requestor_0_resp_bits_excp_0_af_st` | output | `1` |
| `io_requestor_1_req_valid` | input | `1` |
| `io_requestor_1_req_bits_vaddr` | input | `[49:0]` |
| `io_requestor_1_req_bits_fullva` | input | `[63:0]` |
| `io_requestor_1_req_bits_checkfullva` | input | `1` |
| `io_requestor_1_req_bits_cmd` | input | `[2:0]` |
| `io_requestor_1_req_bits_hyperinst` | input | `1` |
| `io_requestor_1_req_bits_hlvx` | input | `1` |
| `io_requestor_1_req_bits_size` | input | `[2:0]` |
| `io_requestor_1_req_bits_kill` | input | `1` |
| `io_requestor_1_req_bits_isPrefetch` | input | `1` |
| `io_requestor_1_req_bits_no_translate` | input | `1` |
| `io_requestor_1_req_bits_pmp_addr` | input | `[47:0]` |
| `io_requestor_1_req_bits_frm_mabuf` | input | `1` |
| `io_requestor_1_req_bits_debug_robIdx_flag` | input | `1` |
| `io_requestor_1_req_bits_debug_robIdx_value` | input | `[7:0]` |
| `io_requestor_1_req_kill` | input | `1` |
| `io_requestor_1_resp_valid` | output | `1` |
| `io_requestor_1_resp_bits_paddr_0` | output | `[47:0]` |
| `io_requestor_1_resp_bits_paddr_1` | output | `[47:0]` |
| `io_requestor_1_resp_bits_gpaddr_0` | output | `[63:0]` |
| `io_requestor_1_resp_bits_fullva` | output | `[63:0]` |
| `io_requestor_1_resp_bits_triggerVa` | output | `[63:0]` |
| `io_requestor_1_resp_bits_pbmt_0` | output | `[1:0]` |
| `io_requestor_1_resp_bits_miss` | output | `1` |
| `io_requestor_1_resp_bits_isForVSnonLeafPTE` | output | `1` |
| `io_requestor_1_resp_bits_excp_0_vaNeedExt` | output | `1` |
| `io_requestor_1_resp_bits_excp_0_isHyper` | output | `1` |
| `io_requestor_1_resp_bits_excp_0_gpf_ld` | output | `1` |
| `io_requestor_1_resp_bits_excp_0_pf_ld` | output | `1` |
| `io_requestor_1_resp_bits_excp_0_af_ld` | output | `1` |
| `io_requestor_2_req_valid` | input | `1` |
| `io_requestor_2_req_bits_vaddr` | input | `[49:0]` |
| `io_requestor_2_req_bits_fullva` | input | `[63:0]` |
| `io_requestor_2_req_bits_checkfullva` | input | `1` |
| `io_requestor_2_req_bits_cmd` | input | `[2:0]` |
| `io_requestor_2_req_bits_hyperinst` | input | `1` |
| `io_requestor_2_req_bits_hlvx` | input | `1` |
| `io_requestor_2_req_bits_size` | input | `[2:0]` |
| `io_requestor_2_req_bits_kill` | input | `1` |
| `io_requestor_2_req_bits_isPrefetch` | input | `1` |
| `io_requestor_2_req_bits_no_translate` | input | `1` |
| `io_requestor_2_req_bits_pmp_addr` | input | `[47:0]` |
| `io_requestor_2_req_bits_frm_mabuf` | input | `1` |
| `io_requestor_2_req_bits_debug_robIdx_flag` | input | `1` |
| `io_requestor_2_req_bits_debug_robIdx_value` | input | `[7:0]` |
| `io_requestor_2_req_kill` | input | `1` |
| `io_requestor_2_resp_valid` | output | `1` |
| `io_requestor_2_resp_bits_paddr_0` | output | `[47:0]` |
| `io_requestor_2_resp_bits_paddr_1` | output | `[47:0]` |
| `io_requestor_2_resp_bits_gpaddr_0` | output | `[63:0]` |
| `io_requestor_2_resp_bits_fullva` | output | `[63:0]` |
| `io_requestor_2_resp_bits_triggerVa` | output | `[63:0]` |
| `io_requestor_2_resp_bits_pbmt_0` | output | `[1:0]` |
| `io_requestor_2_resp_bits_miss` | output | `1` |
| `io_requestor_2_resp_bits_isForVSnonLeafPTE` | output | `1` |
| `io_requestor_2_resp_bits_excp_0_vaNeedExt` | output | `1` |
| `io_requestor_2_resp_bits_excp_0_isHyper` | output | `1` |
| `io_requestor_2_resp_bits_excp_0_gpf_ld` | output | `1` |
| `io_requestor_2_resp_bits_excp_0_pf_ld` | output | `1` |
| `io_requestor_2_resp_bits_excp_0_af_ld` | output | `1` |
| `io_requestor_3_req_valid` | input | `1` |
| `io_requestor_3_req_bits_vaddr` | input | `[49:0]` |
| `io_requestor_3_req_bits_fullva` | input | `[63:0]` |
| `io_requestor_3_req_bits_checkfullva` | input | `1` |
| `io_requestor_3_req_bits_cmd` | input | `[2:0]` |
| `io_requestor_3_req_bits_hyperinst` | input | `1` |
| `io_requestor_3_req_bits_hlvx` | input | `1` |
| `io_requestor_3_req_bits_size` | input | `[2:0]` |
| `io_requestor_3_req_bits_kill` | input | `1` |
| `io_requestor_3_req_bits_isPrefetch` | input | `1` |
| `io_requestor_3_req_bits_no_translate` | input | `1` |
| `io_requestor_3_req_bits_pmp_addr` | input | `[47:0]` |
| `io_requestor_3_req_bits_frm_mabuf` | input | `1` |
| `io_requestor_3_req_bits_debug_robIdx_flag` | input | `1` |
| `io_requestor_3_req_bits_debug_robIdx_value` | input | `[7:0]` |
| `io_requestor_3_resp_valid` | output | `1` |
| `io_requestor_3_resp_bits_paddr_0` | output | `[47:0]` |
| `io_requestor_3_resp_bits_pbmt_0` | output | `[1:0]` |
| `io_requestor_3_resp_bits_miss` | output | `1` |
| `io_requestor_3_resp_bits_excp_0_gpf_ld` | output | `1` |
| `io_requestor_3_resp_bits_excp_0_pf_ld` | output | `1` |
| `io_requestor_3_resp_bits_excp_0_af_ld` | output | `1` |
| `io_redirect_valid` | input | `1` |
| `io_redirect_bits_robIdx_flag` | input | `1` |
| `io_redirect_bits_robIdx_value` | input | `[7:0]` |
| `io_redirect_bits_level` | input | `1` |
| `io_ptw_req_0_valid` | output | `1` |
| `io_ptw_req_0_bits_vpn` | output | `[37:0]` |
| `io_ptw_req_0_bits_s2xlate` | output | `[1:0]` |
| `io_ptw_req_0_bits_getGpa` | output | `1` |
| `io_ptw_req_1_valid` | output | `1` |
| `io_ptw_req_1_bits_vpn` | output | `[37:0]` |
| `io_ptw_req_1_bits_s2xlate` | output | `[1:0]` |
| `io_ptw_req_1_bits_getGpa` | output | `1` |
| `io_ptw_req_2_valid` | output | `1` |
| `io_ptw_req_2_bits_vpn` | output | `[37:0]` |
| `io_ptw_req_2_bits_s2xlate` | output | `[1:0]` |
| `io_ptw_req_2_bits_getGpa` | output | `1` |
| `io_ptw_req_3_valid` | output | `1` |
| `io_ptw_req_3_bits_vpn` | output | `[37:0]` |
| `io_ptw_req_3_bits_s2xlate` | output | `[1:0]` |
| `io_ptw_req_3_bits_getGpa` | output | `1` |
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
| `io_ptw_resp_bits_getGpa` | input | `1` |
| `io_pmp_0_valid` | output | `1` |
| `io_pmp_0_bits_addr` | output | `[47:0]` |
| `io_pmp_0_bits_cmd` | output | `[2:0]` |
| `io_pmp_1_valid` | output | `1` |
| `io_pmp_1_bits_addr` | output | `[47:0]` |
| `io_pmp_1_bits_cmd` | output | `[2:0]` |
| `io_pmp_2_valid` | output | `1` |
| `io_pmp_2_bits_addr` | output | `[47:0]` |
| `io_pmp_2_bits_cmd` | output | `[2:0]` |
| `io_pmp_3_valid` | output | `1` |
| `io_pmp_3_bits_addr` | output | `[47:0]` |
| `io_pmp_3_bits_cmd` | output | `[2:0]` |
| `io_pmpMode_0` | output | `[1:0]` |
| `io_pmpMode_1` | output | `[1:0]` |
| `io_pmpMode_2` | output | `[1:0]` |
| `io_pmpMode_3` | output | `[1:0]` |
| `io_tlbreplay_0` | output | `1` |
| `io_tlbreplay_1` | output | `1` |
| `io_tlbreplay_2` | output | `1` |
| `io_tlbreplay_3` | output | `1` |
| `io_robPendingPtr_flag` | input | `1` |
| `io_robPendingPtr_value` | input | `[7:0]` |
| `io_perf_0_value` | output | `[5:0]` |
| `io_perf_1_value` | output | `[5:0]` |

### TLBNonBlock_1

| 真实 Verilog 端口 | 方向 | 位宽 |
|---|---|---|
| `clock` | input | `1` |
| `reset` | input | `1` |
| `io_sfence_valid` | input | `1` |
| `io_sfence_bits_rs1` | input | `1` |
| `io_sfence_bits_rs2` | input | `1` |
| `io_sfence_bits_addr` | input | `[49:0]` |
| `io_sfence_bits_id` | input | `[15:0]` |
| `io_sfence_bits_flushPipe` | input | `1` |
| `io_sfence_bits_hv` | input | `1` |
| `io_sfence_bits_hg` | input | `1` |
| `io_csr_satp_mode` | input | `[3:0]` |
| `io_csr_satp_asid` | input | `[15:0]` |
| `io_csr_satp_changed` | input | `1` |
| `io_csr_vsatp_mode` | input | `[3:0]` |
| `io_csr_vsatp_asid` | input | `[15:0]` |
| `io_csr_vsatp_changed` | input | `1` |
| `io_csr_hgatp_mode` | input | `[3:0]` |
| `io_csr_hgatp_vmid` | input | `[15:0]` |
| `io_csr_hgatp_changed` | input | `1` |
| `io_csr_mbmc_BME` | input | `1` |
| `io_csr_mbmc_CMODE` | input | `1` |
| `io_csr_priv_mxr` | input | `1` |
| `io_csr_priv_sum` | input | `1` |
| `io_csr_priv_vmxr` | input | `1` |
| `io_csr_priv_vsum` | input | `1` |
| `io_csr_priv_virt` | input | `1` |
| `io_csr_priv_virt_changed` | input | `1` |
| `io_csr_priv_spvp` | input | `1` |
| `io_csr_priv_imode` | input | `[1:0]` |
| `io_csr_priv_dmode` | input | `[1:0]` |
| `io_csr_priv_debug` | input | `1` |
| `io_csr_pmm_mseccfg` | input | `[1:0]` |
| `io_csr_pmm_menvcfg` | input | `[1:0]` |
| `io_csr_pmm_henvcfg` | input | `[1:0]` |
| `io_csr_pmm_hstatus` | input | `[1:0]` |
| `io_csr_pmm_senvcfg` | input | `[1:0]` |
| `io_requestor_0_req_valid` | input | `1` |
| `io_requestor_0_req_bits_vaddr` | input | `[49:0]` |
| `io_requestor_0_req_bits_fullva` | input | `[63:0]` |
| `io_requestor_0_req_bits_checkfullva` | input | `1` |
| `io_requestor_0_req_bits_cmd` | input | `[2:0]` |
| `io_requestor_0_req_bits_hyperinst` | input | `1` |
| `io_requestor_0_req_bits_size` | input | `[2:0]` |
| `io_requestor_0_req_bits_frm_mabuf` | input | `1` |
| `io_requestor_0_req_bits_debug_robIdx_flag` | input | `1` |
| `io_requestor_0_req_bits_debug_robIdx_value` | input | `[7:0]` |
| `io_requestor_0_resp_valid` | output | `1` |
| `io_requestor_0_resp_bits_paddr_0` | output | `[47:0]` |
| `io_requestor_0_resp_bits_gpaddr_0` | output | `[63:0]` |
| `io_requestor_0_resp_bits_fullva` | output | `[63:0]` |
| `io_requestor_0_resp_bits_triggerVa` | output | `[63:0]` |
| `io_requestor_0_resp_bits_pbmt_0` | output | `[1:0]` |
| `io_requestor_0_resp_bits_miss` | output | `1` |
| `io_requestor_0_resp_bits_isForVSnonLeafPTE` | output | `1` |
| `io_requestor_0_resp_bits_excp_0_vaNeedExt` | output | `1` |
| `io_requestor_0_resp_bits_excp_0_isHyper` | output | `1` |
| `io_requestor_0_resp_bits_excp_0_gpf_ld` | output | `1` |
| `io_requestor_0_resp_bits_excp_0_gpf_st` | output | `1` |
| `io_requestor_0_resp_bits_excp_0_pf_ld` | output | `1` |
| `io_requestor_0_resp_bits_excp_0_pf_st` | output | `1` |
| `io_requestor_0_resp_bits_excp_0_af_ld` | output | `1` |
| `io_requestor_0_resp_bits_excp_0_af_st` | output | `1` |
| `io_requestor_1_req_valid` | input | `1` |
| `io_requestor_1_req_bits_vaddr` | input | `[49:0]` |
| `io_requestor_1_req_bits_fullva` | input | `[63:0]` |
| `io_requestor_1_req_bits_checkfullva` | input | `1` |
| `io_requestor_1_req_bits_cmd` | input | `[2:0]` |
| `io_requestor_1_req_bits_hyperinst` | input | `1` |
| `io_requestor_1_req_bits_size` | input | `[2:0]` |
| `io_requestor_1_req_bits_frm_mabuf` | input | `1` |
| `io_requestor_1_req_bits_debug_robIdx_flag` | input | `1` |
| `io_requestor_1_req_bits_debug_robIdx_value` | input | `[7:0]` |
| `io_requestor_1_resp_valid` | output | `1` |
| `io_requestor_1_resp_bits_paddr_0` | output | `[47:0]` |
| `io_requestor_1_resp_bits_gpaddr_0` | output | `[63:0]` |
| `io_requestor_1_resp_bits_fullva` | output | `[63:0]` |
| `io_requestor_1_resp_bits_triggerVa` | output | `[63:0]` |
| `io_requestor_1_resp_bits_pbmt_0` | output | `[1:0]` |
| `io_requestor_1_resp_bits_miss` | output | `1` |
| `io_requestor_1_resp_bits_isForVSnonLeafPTE` | output | `1` |
| `io_requestor_1_resp_bits_excp_0_vaNeedExt` | output | `1` |
| `io_requestor_1_resp_bits_excp_0_isHyper` | output | `1` |
| `io_requestor_1_resp_bits_excp_0_gpf_ld` | output | `1` |
| `io_requestor_1_resp_bits_excp_0_gpf_st` | output | `1` |
| `io_requestor_1_resp_bits_excp_0_pf_ld` | output | `1` |
| `io_requestor_1_resp_bits_excp_0_pf_st` | output | `1` |
| `io_requestor_1_resp_bits_excp_0_af_ld` | output | `1` |
| `io_requestor_1_resp_bits_excp_0_af_st` | output | `1` |
| `io_redirect_valid` | input | `1` |
| `io_redirect_bits_robIdx_flag` | input | `1` |
| `io_redirect_bits_robIdx_value` | input | `[7:0]` |
| `io_redirect_bits_level` | input | `1` |
| `io_ptw_req_0_valid` | output | `1` |
| `io_ptw_req_0_bits_vpn` | output | `[37:0]` |
| `io_ptw_req_0_bits_s2xlate` | output | `[1:0]` |
| `io_ptw_req_0_bits_getGpa` | output | `1` |
| `io_ptw_req_1_valid` | output | `1` |
| `io_ptw_req_1_bits_vpn` | output | `[37:0]` |
| `io_ptw_req_1_bits_s2xlate` | output | `[1:0]` |
| `io_ptw_req_1_bits_getGpa` | output | `1` |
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
| `io_ptw_resp_bits_getGpa` | input | `1` |
| `io_pmp_0_valid` | output | `1` |
| `io_pmp_0_bits_addr` | output | `[47:0]` |
| `io_pmp_0_bits_cmd` | output | `[2:0]` |
| `io_pmp_1_valid` | output | `1` |
| `io_pmp_1_bits_addr` | output | `[47:0]` |
| `io_pmp_1_bits_cmd` | output | `[2:0]` |
| `io_pmpMode_0` | output | `[1:0]` |
| `io_pmpMode_1` | output | `[1:0]` |
| `io_robPendingPtr_flag` | input | `1` |
| `io_robPendingPtr_value` | input | `[7:0]` |
| `io_perf_0_value` | output | `[5:0]` |
| `io_perf_1_value` | output | `[5:0]` |

### TLBNonBlock_2

| 真实 Verilog 端口 | 方向 | 位宽 |
|---|---|---|
| `clock` | input | `1` |
| `reset` | input | `1` |
| `io_sfence_valid` | input | `1` |
| `io_sfence_bits_rs1` | input | `1` |
| `io_sfence_bits_rs2` | input | `1` |
| `io_sfence_bits_addr` | input | `[49:0]` |
| `io_sfence_bits_id` | input | `[15:0]` |
| `io_sfence_bits_flushPipe` | input | `1` |
| `io_sfence_bits_hv` | input | `1` |
| `io_sfence_bits_hg` | input | `1` |
| `io_csr_satp_mode` | input | `[3:0]` |
| `io_csr_satp_asid` | input | `[15:0]` |
| `io_csr_satp_changed` | input | `1` |
| `io_csr_vsatp_mode` | input | `[3:0]` |
| `io_csr_vsatp_asid` | input | `[15:0]` |
| `io_csr_vsatp_changed` | input | `1` |
| `io_csr_hgatp_mode` | input | `[3:0]` |
| `io_csr_hgatp_vmid` | input | `[15:0]` |
| `io_csr_hgatp_changed` | input | `1` |
| `io_csr_mbmc_BME` | input | `1` |
| `io_csr_mbmc_CMODE` | input | `1` |
| `io_csr_priv_mxr` | input | `1` |
| `io_csr_priv_sum` | input | `1` |
| `io_csr_priv_vmxr` | input | `1` |
| `io_csr_priv_vsum` | input | `1` |
| `io_csr_priv_virt` | input | `1` |
| `io_csr_priv_virt_changed` | input | `1` |
| `io_csr_priv_spvp` | input | `1` |
| `io_csr_priv_imode` | input | `[1:0]` |
| `io_csr_priv_dmode` | input | `[1:0]` |
| `io_csr_priv_debug` | input | `1` |
| `io_csr_pmm_mseccfg` | input | `[1:0]` |
| `io_csr_pmm_menvcfg` | input | `[1:0]` |
| `io_csr_pmm_henvcfg` | input | `[1:0]` |
| `io_csr_pmm_hstatus` | input | `[1:0]` |
| `io_csr_pmm_senvcfg` | input | `[1:0]` |
| `io_requestor_0_req_valid` | input | `1` |
| `io_requestor_0_req_bits_vaddr` | input | `[49:0]` |
| `io_requestor_0_req_bits_fullva` | input | `[63:0]` |
| `io_requestor_0_req_bits_checkfullva` | input | `1` |
| `io_requestor_0_req_bits_cmd` | input | `[2:0]` |
| `io_requestor_0_req_bits_hyperinst` | input | `1` |
| `io_requestor_0_req_bits_hlvx` | input | `1` |
| `io_requestor_0_req_bits_size` | input | `[2:0]` |
| `io_requestor_0_req_bits_kill` | input | `1` |
| `io_requestor_0_req_bits_isPrefetch` | input | `1` |
| `io_requestor_0_req_bits_no_translate` | input | `1` |
| `io_requestor_0_req_bits_pmp_addr` | input | `[47:0]` |
| `io_requestor_0_req_bits_frm_mabuf` | input | `1` |
| `io_requestor_0_req_bits_debug_robIdx_flag` | input | `1` |
| `io_requestor_0_req_bits_debug_robIdx_value` | input | `[7:0]` |
| `io_requestor_0_resp_valid` | output | `1` |
| `io_requestor_0_resp_bits_paddr_0` | output | `[47:0]` |
| `io_requestor_0_resp_bits_pbmt_0` | output | `[1:0]` |
| `io_requestor_0_resp_bits_miss` | output | `1` |
| `io_requestor_0_resp_bits_excp_0_gpf_ld` | output | `1` |
| `io_requestor_0_resp_bits_excp_0_pf_ld` | output | `1` |
| `io_requestor_0_resp_bits_excp_0_af_ld` | output | `1` |
| `io_requestor_1_req_valid` | input | `1` |
| `io_requestor_1_req_bits_vaddr` | input | `[49:0]` |
| `io_requestor_1_req_bits_cmd` | input | `[2:0]` |
| `io_requestor_1_req_bits_kill` | input | `1` |
| `io_requestor_1_req_bits_isPrefetch` | input | `1` |
| `io_requestor_1_req_bits_no_translate` | input | `1` |
| `io_requestor_1_resp_valid` | output | `1` |
| `io_requestor_1_resp_bits_paddr_0` | output | `[47:0]` |
| `io_requestor_1_resp_bits_pbmt_0` | output | `[1:0]` |
| `io_requestor_1_resp_bits_miss` | output | `1` |
| `io_requestor_1_resp_bits_excp_0_gpf_ld` | output | `1` |
| `io_requestor_1_resp_bits_excp_0_pf_ld` | output | `1` |
| `io_requestor_1_resp_bits_excp_0_af_ld` | output | `1` |
| `io_redirect_valid` | input | `1` |
| `io_redirect_bits_robIdx_flag` | input | `1` |
| `io_redirect_bits_robIdx_value` | input | `[7:0]` |
| `io_redirect_bits_level` | input | `1` |
| `io_ptw_req_0_valid` | output | `1` |
| `io_ptw_req_0_bits_vpn` | output | `[37:0]` |
| `io_ptw_req_0_bits_s2xlate` | output | `[1:0]` |
| `io_ptw_req_0_bits_getGpa` | output | `1` |
| `io_ptw_req_1_valid` | output | `1` |
| `io_ptw_req_1_bits_vpn` | output | `[37:0]` |
| `io_ptw_req_1_bits_s2xlate` | output | `[1:0]` |
| `io_ptw_req_1_bits_getGpa` | output | `1` |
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
| `io_ptw_resp_bits_getGpa` | input | `1` |
| `io_pmp_0_valid` | output | `1` |
| `io_pmp_0_bits_addr` | output | `[47:0]` |
| `io_pmp_0_bits_cmd` | output | `[2:0]` |
| `io_pmp_1_valid` | output | `1` |
| `io_pmp_1_bits_addr` | output | `[47:0]` |
| `io_pmp_1_bits_cmd` | output | `[2:0]` |
| `io_pmpMode_0` | output | `[1:0]` |
| `io_pmpMode_1` | output | `[1:0]` |
| `io_robPendingPtr_flag` | input | `1` |
| `io_robPendingPtr_value` | input | `[7:0]` |

## 静态状态

已完成本轮端口存在性、方向、位宽、枚举来源、有效门控、lane 和当前实例接线检查。条件不含历史状态或内部状态。module_vector 已完成本轮独立静态复查，实际修复记录见 `../module_review_translation.md`；未实现覆盖模型、未运行仿真，不宣称条件已命中。

## 独立复查与统一采样门控

本文件的正式条件在 `MemBlock.clock` 上升沿更新前采样；`MemBlock.reset==0` 且当前观察实例的 `reset==0`，参与表达式的端口没有 X/Z 时才记录。多实例分别采集，当前 IO 事件不解释为未记录的历史过程。

[本模块独立复查记录](../module_review_translation.md)。当前有效/排除条目以正式 catalog 和最终汇总为准；复查记录中的数量保留各轮核验时点。
