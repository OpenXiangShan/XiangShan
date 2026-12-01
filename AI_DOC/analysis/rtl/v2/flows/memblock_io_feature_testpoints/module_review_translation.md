# 翻译与保护四模块独立静态复查

复查者：module_vector。日期：2026-11-29。对象为 confirmed_scope.md 中 TLBNonBlock 家族、PTWNewFilter、PMP、PMPChecker_12 及 translation_catalog.json。结论：本轮发现项已经修复并复核，无已知未关闭问题；静态复查通过，不代表动态覆盖命中或 DUT 功能正确。

## TLBNonBlock 家族

核验当前 RTL 模块头、MemBlock.sv 的逐 lane 接线、TLB.scala 翻译/权限/物理保护交接、MMUBundle.scala 的 TlbCmd/PBMT/页表字段定义。仍只保留 load 代表的一套共性特性；store/prefetch 差异由同份文档完整端口表说明。

发现并修复：

- load 变体 lane 3 不是外部 l2_tlb_req，而是 L1Prefetcher；外部请求实际连接 prefetch 变体 lane 1。依据 MemBlock.sv:23425-23453、23931-23946。修正文案，将 lane 3 的写命令、size=0/1/2、no_translate/checkfullva/kill、无实际有效值的 hyperinst/hlvx/frm_mabuf 目标标为 excluded。MutiLevelPrefetchFilter.sv:3966-4000 的有效请求采样只读 cmd=0、size=3，布尔相关位清零，排除有真实依据。
- 页表返回 level/权限/PBMT 原仅用整体 resp_valid，可能解释未参与阶段或 fake PTE 字段。42 条条件补真实阶段选择、该阶段无故障及叶子项约束；S1 还使用 entry_v。依据 MMUBundle.scala:1240-1249、TLB.scala:648-663。保留另一阶段故障的边界，不把它命名为完整访问成功。
- 补门控后 S2 U=0/A=0 与无 gpf 互斥，明确 excluded；MMUBundle.scala:796-803 在 G-stage 将这两个情况判故障。没有掩盖成未覆盖目标。
- 增补 lane 0/1/2 size=4 的 16 字节向量请求分类。LoadUnit.scala:396 从向量 alignedType 选择大小，VSplit 连续地址输出大小编码为 4。

确认：TlbCmd 0/1/4/5 请求分类与真实来源相符；HLVX 的最终 PMP 命令 7 在 TLB 转换而非伪造请求编码。SFENCE rs1/rs2 表示寄存器为 x0，1 表示所有地址/所有 ASID（Fence.scala:71-72），四种命名正确。不同 CSR 本拍输入仅命名配置与请求并发，不冒充已延迟生效上下文。响应 fault 由 resp_valid 门控；PBMT=3 保留排除。

## PTWNewFilter

核验八条输入请求来自 load 4 路、store 2 路、prefetch 2 路；输入无 ready，共享 PTW 输出有 ready。只有 vector_0/4/6 的真实返回路由位，各组 getGpa 只在整体返回与相应路由位有效时解释。重复 VPN/阶段条件只声称同拍输入相同，不声称已合并，不引入内部表项状态。

确认：请求阶段 0/1/2/3 编码正确，页故障/访问故障由整体有效返回门控，hint.full 是状态输出、hint 响应有有效标志。生成模块仅保留 sfence_valid，没有 rs1/rs2 地址字段，文档没有编造刷新细分条件。未发现需改 condition 的独立问题；将重复章节同类归并以便阅读。

## PMP

核验 CSR 写输入和当前配置输出的边界，PMP.scala:301-359 的 pmpCfgIndex 在 RV64 每 8 项递增 CSR 地址 2，因此 pmpcfg0/2/4/6 为 0x3a0/2/4/6；pmpaddr0..31 为 0x3b0..0x3cf。PmacfgBase=0x7c0、PmaaddrBase=0x7c8，见 CSRConst.scala:34-35。全部地址及配置字节位移逐项符合。

确认：L/C/atomic/A/X/W/R 位正确；锁定控制和 TOR 后继锁定会阻止写，文档只声称写输入而不保证已生效。CoarserGrain 将 A=2 收敛成 NAPOT，故不把 NA4 作为可维持输出。W=1/R=0 写载荷被硬件收敛，写入事件可以出现但不声称最终配置保留。没有把 cfg0_r=0 名为拒绝。无语义缺陷；将近百处重复标题归并成按接口功能分组，保持稳定编号与条件不变。

## PMPChecker_12

核验八实例真实接线和 PMP.scala:198-260、419-456 的范围、优先级、debug 区域、M 模式锁定绕过。当前 lgMaxSize=4 小于 PlatformGrain=12，大小不影响区域几何比较：compare_addr 为 {addr[45:10],12'b0}；首项 TOR 下界为 0；NAPOT 用本项 mask 忽略低位。首项无更低优先级项，但最终结果仍合并 PMP/PMA 和命令权限。

发现并修复：

- 外部 l2_tlb_req 对应实例 7，原 exec=2 仅列实例 3 错误。重新列各命令适用实例；实例 3/6 为 L1/SMS 预取只读；实例 0 原子/分段共享，1/2 load，4/5 store（CBO 可按读权限），7 依外部合同。
- 28 条首项 TOR/NAPOT 匹配条件补 debug 地址区间额外门控：addr 在 0x38020000..0x38020fff 时必须 debug=1。依据 PMPChecker_12.sv:1005-1006、1139-1143、1383-1388。此前只有几何范围不足以声称 RTL 实际匹配。

确认：r/w/x=0 条件仅命名匹配项配置字段，未声称必然拒绝；M 模式未锁 PMP 可绕过、debug 及另一张表仍参与。PMPChecker 输出没有 resp_valid，结果晚一拍并可保持，没有用本拍 request.valid 门控旧响应，没有将裸响应位建为事务拒绝场景。

## 整体校验与限制

逐条检查 JSON 条件的真实端口存在、实例模块类型、当前 IO 无历史/内部状态、reset 门控、稳定 ID 唯一性；Markdown 条件与 JSON 同步。git diff --check 通过。修改仅为四份模块说明与 translation_catalog.json，另写本复查记录及 vector_status.md；未改代码/脚本/构建。复查为静态源码分析，未运行仿真。
