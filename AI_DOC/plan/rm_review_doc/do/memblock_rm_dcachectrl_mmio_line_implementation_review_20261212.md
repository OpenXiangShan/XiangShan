# MemBlock V2 DCacheCtrl 内部 MMIO 与 Line 第一阶段实施复查

## 1. 术语和范围

DCacheCtrl 是缓存内部的控制寄存器设备。A/D 分别为真实 TileLink 请求/应答，valid 与 ready 同时成立时才采样。ROB key 确定当前顺序提交指令的槽及环回标记，epoch 与 sample 约束复位和采样顺序。ESE 是伪错误使能位，首阶段保持为 0。冻结的 STD 是判断 Store 写数据的独立依据。

对应 [实施方案](../../rm_plan/do/memblock_rm_dcachectrl_mmio_line_plan_20261212.md)。DUT 为 `015cc225bb165353b4deab0673ba0fbfe4643587`。原审核证据：`/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/dcache_ctrl_phase1_independent_review.md`。激励只使用外露的访存及后端接口，设备端没有驱动。

## 2. 变更与代码责任

- 原框架只从外部 Uncache 响应器取 MMIO 证据及普通 backing，设备的内部 D 不经过该响应器。新增编译期默认关闭的 DCacheCtrl 通路，区分独立设备寄存器和 DDR 内存状态。地址窗来自冻结翻译结果；仅接受模型支持的对齐 LD/SD 和 ESE=0 范围。
- `dcachectrl_monitor_pkg::publish` 发布设备事务事实。采样只复制真实 A/D，按本地 source/size 配对，与冻结的 ROB 和时间区间交叉确认。所有原监视器保持采样。
- `rm_dcachectrl_device::check` 检查访存身份、实际设备 A/D 和期望寄存器数据。校验顺序为复位代次与水位、冻结 PA/操作尺寸、全 mask 和真实 A/D、实际 ROB、读值或 STD 数据。原软件 LDA/STA 写回与异常比较照常执行。
- `rm_dcachectrl_device::retire` 消费一次通过架构比较的证据，并更新设备写效果。局部模型状态不作为 DDR overlay，也不控制 ROB 提交。
- `rm_uncache_error_observer::consume_dcachectrl_store` 核对设备 D 经缓冲后回到 Uncache 的真实消费。入口先检查在途实体槽的物理窗/普通 MMIO 类别；核对对应段的 ROB、PA、mask、STD 数据、干净应答和样本先后。只结清匹配段；普通外部响应仍按原 source/token 和通知协议检查。
- 首次试跑三笔自身架构比较均通过，但旧 Uncache Store 观察器仍等待同一笔的外 D。按实际内部 D 结清后，专项和外部错误应答对照共同通过。

## 3. VCS 与 URG

[VCS 实际结果](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/dcachectrl_line.AVhmzD/full/results.tsv)：`261212522/523` 各 30 笔（10 个寄存器逐一复位读、写、读回），`261212524` 24 笔普通缓存冒烟，`261212525` 2 笔外部 MMIO denied 及故障对照；4/4 PASS、无 UVM ERROR/FATAL。使用代码覆盖率，关闭波形和功能覆盖率。

[目标逐行表](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/dcachectrl_line.AVhmzD/dcachectrl_target_status.tsv) 仅纳入两个完整专项 PASS 的 URG 身份，核对 D4 的寄存器写与内部队列目标 22/22，I10 的四个 A/D 缓冲目标 44/44。原覆盖排除不变。D4 剩余 69 项涉及伪错误控制和数据流水线，需独立专项；本次读写覆盖不声称验证非零 ECC 注错。
