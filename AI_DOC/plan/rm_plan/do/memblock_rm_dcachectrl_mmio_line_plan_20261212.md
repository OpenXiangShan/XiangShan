# MemBlock V2 DCacheCtrl 内部 MMIO 寄存器读写与 Line 补测方案

## 1. 术语

| 术语 | 含义 |
|---|---|
| DCacheCtrl | 数据缓存的内部控制设备，物理窗口从 `0x38022000` 开始。 |
| MMIO、A/D | MMIO 是按寄存器语义访问的地址空间。A 是设备接受的 TileLink 请求，D 是设备产生的应答；只在 valid 与 ready 同时成立时接收。 |
| ROB、epoch、sample | ROB key 含环回标记和值；epoch 区分复位或同 UID 的执行代次；sample 是框架的统一 DUT 采样编号。 |
| ESE | 控制寄存器的伪错误使能位。本轮读写覆盖保持该位为 0。 |
| LD/SD、STD、PA | 分别为 64 位读/写、Store 的独立数据操作数，以及翻译后的物理地址。 |

## 2. 缺口与范围

既有 seed `261211170` 证明正常 LD 经 DTLB/Uncache 到达内部寄存器，实际 LD 写回并提交。现有 RM 在 `0x3802201c` 查询外部 D 而报错；设备 D 在 DUT 内生成。激励采用真实顶层发射、CSR、LSQ 和缓存总线服务。保持现有排除及原有普通 MMIO、异常、DDR、NC、CMO 路径。第一阶段针对 D4 中设备寄存器/队列的 22 项与 I10 的 44 项；剩余 D4 伪错误流水线和 D8 不在本阶段验收范围。

独立审查证据：`~/.tmp/atomic_sta1_coverage/dcache_ctrl_phase1_independent_review.md`，复核了真实 A/D 连接、物理地址窗、写 mask、对应 Line、RM 水位和序列入口。基线 DUT 为 `015cc225bb165353b4deab0673ba0fbfe4643587`。

## 3. 激励和判定

- 建静态 Sv39/PBMT0 正常 4 KiB 映射，VA `0x80000000` 到 PA `0x38022000`。真实发射对齐 8B `LD(reset) → SD(data) → LD(readback)`；首个寄存器用 3 笔试跑，全部 10 个寄存器用 30 笔。每笔写全 mask，冻结独立 STD 数据，CTRL 保持 ESE=0，不跑异步注入。
- 设备实际 A/D 端口只读采样。A 绑定真实 pending ROB key，D 对应相同 local source/size，检查 reset/sample 边界。继续使用真实 LDA/STA 写回；A 的数据仅作为 actual，期望写数据始终来自冻结 STD。
- 使用独立的 10 项 64 位复位零状态，读时先核对设备 D，再按原架构格式化核对 LDA。Store 仅在真实 A/D、STA 与提交异常一致成功后发布设备写入。不得把结果写进 DDR table。
- 同一默认未定义的 `MEMBLOCK_RM_DCACHECTRL_EN` 隔离采样器、连接、局部模型和定向生成入口。只在正确物理窗口和冻结成功的 PMA/MMIO 路径启用设备分流。设备 A/D 缺失、身份错误、外部泄漏和比较结束有未消费响应均报错。
- 先跑 3 笔试点；再以两个不同种子跑全部 30 笔，并做普通 smoke、外部 MMIO fault 对照。仅真实完成且无 UVM error/fatal 的专项 seed 进入 URG；逐个核对目标项，保留原排除文件。

## 4. 实现锚点与伪代码

- `dcachectrl_monitor_pkg::publish` 的职责是将设备事务完整发布给 RM。每个样本先处理复位代次；A 握手时锁存头和实际载荷；D 握手时验证关联后发布；最后更新采样水位。被动模块不产生激励。
- `rm_dcachectrl_device::check` 的职责是将冻结架构操作与真实设备操作比较。等待已到 WB 的采样水位，验证已翻译的 PA、全宽访问、ROB、reset 和样本先后，核对 A 操作与独立 STD、D 状态和寄存器期望；不在此函数更新设备状态。
- `rm_dcachectrl_device::retire` 的职责是在公共架构比较完成后一次性消费证据。取队首已验证的设备事务；成功写执行时更新该寄存器，其他情况无副作用。
- 公共 RM 在 Load 应答及 backing 入口选择设备数据；在 Store WB 查询时使用设备水位替代该笔不存在的外部 D 水位，真实 WB 去重仍沿用；设备副作用在原比较成功后由局部模型发布。等待证据不会修改 ROB 提交状态。

## 5. 执行结果

状态：已完成首阶段。DUT 保持基线版本；不修改 RTL、覆盖排除或分母。运行与逐行签核见 [实施复查](../../rm_review_doc/do/memblock_rm_dcachectrl_mmio_line_implementation_review_20261212.md)。

## 6. 第二阶段零翻转掩码（2026-12-15）

补测对象为两条伪错误流水线、CTRL 计数与重载，以及数据阵列 bank0 的消费选择。持续模式在软件写零前保留使能，异或掩码固定为零。按[独立复核](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/dcachectrl_line.AVhmzD/phase2_independent_review.md)增加真实暖行访问，以验证下游排空。

- `build_pseudo_table()` 负责构造两段独立的控制窗口。11 笔模式固定首笔暖缓存，随后各执行写 DELAY=4、写 CTRL、读 CTRL、清 CTRL、读暖行。Tag 用 0x17，Data 用 0x1f。后两次暖行读取分别延迟 500、1200 拍。
- 设备观察器在 A/D 成对后建立窗口，按实际输入和输出握手检查 bank0、零掩码、背压期间有效和载荷稳定、关闭先于输出，以及前一路排空后才切换。RM 对照冻结的 STD 限定允许的使能写入，终态检查 8 次设备事务、两路完整握手、CTRL 清零与队列排空。
- 带波形的首轮和第二个专项 seed 通过。原寄存器、普通缓存、外部错误应答对照通过。新增 D4 69 和 D8 1 项，非零掩码注错效果另行验证。[时序](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/d4_handshakes.tsv) · [逐行记录](../../../analysis/testcase_flow/memblock_remaining_line_stimulus_20261212.md)
