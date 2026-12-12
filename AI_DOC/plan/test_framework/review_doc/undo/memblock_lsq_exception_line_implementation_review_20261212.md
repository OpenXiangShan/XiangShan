# MemBlock V2 标量 LSQ 异常缓冲 Line 实现复核

## 1. 术语与抽象功能说明

| 术语 | 中文含义 | 代码落点 | 例子 |
|---|---|---|---|
| ROB key | 环回位、索引和微操作编号共同标记本次执行候选 | 异常缓冲比较级 | 环回前的 0/159 比环回后的 1/0 更老 |
| PF / AF | 页故障 / 访问故障 | STA/LDA、Uncache D 和后台异常 | 非规范 VA 的 PF 与真实 denied D 的 AF 可以同时入缓冲 |
| S2 | 异常缓冲的比较级 | LqExceptionBuffer / StoreExceptionBuffer | 候选同拍不要求后端写回同拍 |
| URG | 生成逐模块/实例代码覆盖报告 | 仿真后处理 | 同一源码行有多个分支时按报告的覆盖项计数 |

关联：[实施方案](../../plan/do/memblock_sq_exception_line_plan_20261212.md)。

## 2. 测试逻辑与核对

修改前的通用随机流量不能稳定制造同拍异常且准确控制入列年龄。新增五个场景入口只选择主表和对应对端；原 DTLB、LSQ、最终异常地址比较和 redirect 路径继续运行。核对重点是第一执行代次的候选、物理端口和 ROB 年龄，不用最终重发写回来反推候选。

### 2.1 主表生产者

抽象功能描述：SQ/LQ 的定向 builder 由真实发射 vseq 启动，输出年龄、操作数和首发延时固定或可重复的主表。

源码位置：`memblock/seq/base_seq/memblock_lq_exception_line_main_sequence.sv`，`build_main_table()`。这一段决定初始校准和三种比较情形的发射关系。

```systemverilog
count = (scenario_mode == LQ_EXCEPTION_EMPTY) ? 3 : 4;
nc_index = (scenario_mode == LQ_EXCEPTION_KEEP) ? 2 : 1;
overlap_center = (scenario_mode == LQ_EXCEPTION_REPLACE) ? 56 : 57;
```

中文伪代码：先按是否需要驻留确定 3/4 笔请求，保留组把 NC 置于老 PF 之后，其余组把 NC 置于待替换的 PF 之前；再选择年轻 PF 的延时扫描中心。后续校验固定 ROB 起点和请求数，按选定年龄与真实地址构造手工主表，由基类导入。SQ builder 同样使用手工主表，STD 提前就绪且与地址分开，单独调 STA 首发。两者均不修改通用数据或异常预期。

### 2.2 场景对端与接线

抽象功能描述：场景 responder 只选择已接纳外部 Uncache 请求的返回延时；请求、响应与回收由原协议服务。

源码位置：`memblock/seq/virtual_sequence/memblock_lq_exception_line_vseq.sv`，`sample_uncache_response_delay()`；SQ 同名 hook 在 SQ 组合 vseq。固定等待 32 拍通过仅当前场景的 responder 实例生效。三组 LQ 校准强制单 LDA，N 延时 0、E 延时 12、F 滑动，老 Store 阻塞提交；它们从顶层握手进入 DUT。新增入口在 `basicTest.sv` 同步标明 CSR、L2TLB 所有权，保留原后台线程收尾。

## 3. 与计划不一致的实现

没有改变原试点的路径、响应类型和检查合同。同拍场景的实际相位经第 6.7 节实施中补充后确定；LQ 最终的 delay 以该节为准，SQ 首轮未采用固定 32 拍，只有 SQ 组合场景采用。

## 4. 计划未说明但实现补充的细节

在总覆盖之外，对 5 个已由独立波形证实第一代次碰撞的 seed 重新筛选 URG。报告中有重复出现的分支源码行，计算唯一目标项时按实例、文件及行对应，而非三个列表简单相加。

## 5. 验证及边界

- SQ 22/22 PASS，标量目标 26/26。[同拍结果](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/urg_sq_overlap_probe.RkKD3t)。
- LQ 第二轮 35/35 PASS，使用同样输入的波形批次 35/35 PASS。[确认候选归属的独立报告](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/urg_lq_wave_confirmed.zbd5IP/driver.log) 覆盖 18/18。
- 现有原子、普通访存、前端桥均使用独立入口；本功能无新增默认启用激励。真实访存普通对照见本轮 Replay 与 I11 文档。
- 178 个向量依赖项与 2 个合法标量顺序不可达项不属于方案验收；保持原排除文件与分母。第一轮 E 的外部 A 保留，尚不足以登记 RTL 缺陷。
