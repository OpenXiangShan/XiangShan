# MemBlock V2 前端桥 I11 补覆盖实施方案（2026-12-12）

## 1. 术语与抽象功能说明

| 术语 | 本方案含义 | 使用举例 |
|---|---|---|
| 前端桥（FrontendBridge） | MemBlock 内跨前端与核外互连的三组流水缓冲 | 每组请求 A、响应 D 各串两级深度为 2 的 FIFO |
| A/D、Get、AccessAckData | TileLink 请求/响应通道；Get 是读请求，其正常响应携带读数据 | ICache 的 64B 请求需要两个 256b D 数据拍 |
| source、size、beat | 请求编号、以字节数的 log2 表示的大小、传输数据拍 | InstrUncache source=0、size=3，响应只有一个 64b 数据拍 |
| driver / monitor / vseq | 驱动/采样端口的组件与选择场景的 UVM 序列 | driver 经 agent interface 驱动两端，monitor 只观察，vseq 给出合法报文并核对结果 |
| backpressure（反压） | 接收方保持 ready=0，发送方需维持 valid 和当前报文 | ICache 外侧 A 可以暂停，内侧 D 没有可驱动 ready |

目标：在当前 V2 标量 Line 口径，为 I11 的 12 个 FIFO 实例补真实顶层流量。初始缺 138 个（icache 50、icachectrl 44、instr_uncache 44）。分析依据：`build/rtl/MemBlock.sv:81–168`、`build/rtl/{ICacheBuffer,ICacheCtrlBuffer,InstrUncacheBuffer}.sv`、`tb/dut_inst.sv` 现有默认置零；DUT 为 `015cc225bb165353b4deab0673ba0fbfe4643587`。保持现有排除，常量 payload 的连续赋值行以实测计数为准。

## 2. 范围与文件责任

| 目录／文件 | 修改与责任 |
|---|---|
| `agent/frontend_bridge_agent/` | 本任务新建一套顶层 agent：类型定义、interface、xaction、cfg、driver、monitor、sequencer、安全默认空 sequence、agent 顶层、package 和 filelist |
| `cfg/tb.f`、`tb/top_tb.sv`、`tb/dut_inst.sv`、新增 `tb/frontend_bridge_agent_connect.sv` | 本任务接入 agent、声明一个 interface、直接连接三组已存在的 MemBlock 顶层端口；用 interface 的已知安全默认值替换现有三组 initial tie-off 的重复驱动 |
| `env/memblock_env_pkg.sv`、`env/src/memblock_env.sv`、`env/src/memblock_env_cfg.sv`、`env/src/memblock_virtual_sequencer.sv` | 本任务接入 package、添加默认关闭的 agent cfg、按开关创建组件、将真实 sequencer 接到 vseq；无 RM/scoreboard 消费者 |
| 新增 `seq/virtual_sequence/memblock_frontend_bridge_line_vseq.sv` | 本任务构建三组有限事务并通过同一个 typed sequencer 运行 |
| `seq/seq_pkg.sv`、`seq/seq.f`、`tc/src/basicTest.sv` | 与并行工作协调；父任务 owner 可统一接入。basicTest 解析已有 `+VSEQ_MAIN` 后，仅对应本场景把 cfg.enabled 设 1；没有新增用户可调 plusargs、无 runtime 全局扫描 |

不修改 RTL、覆盖率脚本排除、RM、标准 Load/Store、CSR、L2TLB、redirect、DFC 总线 responder 的逻辑。其他场景不创建新 agent，避免监控额外运行。Agent 支持与默认 DRV idle 对等的全零输入；在不选择该 vseq 时，接口全零输入不被改写。新增 agent 配置字段不是 `user_ctrl` 个人覆盖项。

## 3. 接口与有限测试激励

一套 interface 内按三种桥编号分别持有 A 与 D 的请求端／对端可见字段。使用共享的 packed 类型描述协议字段（最大宽度 48b 地址、5b source、256b 数据、32b mask），由 connect 文件逐端口显式缩扩；窄字段越界在序列事务送出前校验。对生成 RTL 不存在的字段不构造 DUT 端口，接口映射记录合法固定值或置零；比较仅限对应端口可见位。桥每侧方向：`in_A` 与 `out_D` 为 TB 请求，`out_A` 与 `in_D` 为观测；只有 icachectrl 使用 `in_d_ready`。绑定到 `dut_inst.sv` 的顶层网络以普通 SV assign/端口连接实现，不使用 force。Reset 期间全零，工作阶段由唯一 driver 驱动，未选桥保持空闲。

| 子场景 | 合法 A 与 D |
|---|---|
| ICache | 串行 3 笔独立 64B 对齐 Get，如 0x80001000、0x80001040、0x80001080，source 0/1/2，size=6，固定旁带。每笔返回同 source/size 的 AccessAckData 两拍，按原顺序且每拍用明显不同的数据，未收完前不发下一笔 |
| ICacheCtrl | 串行 3 笔 8B 对齐 Get，使用公开寄存器地址 0x38022080/0x38022088 和 5b 合法 source，size=3、正确 mask。首批只测正常读、固定有区别的数据，避免写控制寄存器触发旁路功能；若已证实固定 A.data 行不命中，再审有明确寄存器语义的 ecciaddr Put |
| InstrUncache | 串行 3 笔独立 8B 对齐 Get，source=0、size=3，选择可走非缓存取指的已翻译内存地址；每笔一拍 AccessAckData，收完才能再次使用 source 0 |

通过延后 `out_a_ready` 数拍让已知有效的 A 等待；ICacheCtrl 可再短时延后 `in_d_ready`。ICache 和 InstrUncache 内侧 D 永远读取。协议要求 valid 已置位且未真正握手时保持对应拍的 valid/bits 固定；允许在一个合法 D 响应的首拍前等待，不以无关请求抖动制造行覆盖。

## 4. 函数与状态流

### `frontend_bridge_agent_driver::run_phase()` / `transfer()`

抽象功能描述：接收 vseq 选定的一笔请求，代理其两端真实握手；输出实际采到的 A 与 D 字段及拍数，发现超时、伪造/重复响应或身份错配立即结束用例。

1. 用 UVM sequence item 一次只领一笔，保留目的桥编号和本笔 payload。Reset 中保持已知 idle；等待 `reset_backend_done` 之外还检查实际 rst_n，传输中遇 reset 则失败而不复用旧事务。
2. 在下降沿设置驱动、在随后的上升沿用现有 clocking 语义（input #1step 或稳定的 posedge input 采样）确认 in_A。随后持续观测 out_A，经固定的短背压后握手，将实际 out_A 序列号及字段返回给用例；无 A owner 不发 D。
3. 输入 item 已描述独立的测试数据。根据已接纳 A 的 source/size（先与预期核对）确定响应归属，经 out_D handshake 逐拍推入，记录 in_D 实际握手。对 ICacheCtrl 短暂保持 D 接收暂停时仍允许 out_D 进入 FIFO；driver 单拍在循环中同时采样两个端点，防止竞态漏读已有效的 D。
4. 维护本笔最多 2 拍的小计数与固定数组，做分阶段超时和 2–4 拍 drain，统计返回拍、禁止提前/多余 D；整笔完成后使用 item_done 响应，清理选中桥状态。

### `frontend_bridge_agent_monitor::run_phase()`

抽象功能描述：仅在本 agent 启用时被动记录三组真实握手；产出简短 A/D 握手日志和计数供回归核对，不生成流量，也不重复比较参考内存。

按每个物理采样点遍历三个桥，仅在握手时记录方向、bridge、source 和 address 或数据摘要，除复位外不更改任何 DUT/TB 接口。可采用同一个薄 event xaction 类型供 analysis port；此轮无需接 RM。对有效输入/输出的 X/Z 或 valid 不稳定由 driver 的场景检查和持续等待状态检查报告。

### `memblock_frontend_bridge_line_vseq::body()`

抽象功能描述：通过虚拟 sequencer 的 frontend bridge agent 入口依次运行 9 笔独立的桥传输，不启动普通访存和控制 worker。

构造合法固定 A 及确定 D payload；UVM sequencer 返回已实际采样的 A/D 后，逐笔检验能观测的字段、数据及响应拍数，报告每组成功结束。没有寄存器模型与共享访存 memory overlay；本场景验证透明桥的一致转发。后续若有设备 RAM/ECC 次级场景，另写方案。

## 5. 检查及覆盖率验收

1. `git diff --check`，逐端口比对 `MemBlock.sv` 与连接（方向、位宽、未出现的 ready/字段），检查 agent 生命周期/enable/seq registration。禁止新建临时根目录在 /tmp。
2. 按 eda01 规则用 `basicTest / memblock_frontend_bridge_line_vseq` 跑覆盖率专项（每 seed 9 笔），默认无波，至少 2 个 seed；另跑原场景一个短 smoke 验证默认置零和回归不受影响。检查三组短场景摘要、9 次真实请求和 12 次响应数据拍、零错误退出。
3. 从通过项单独合并 URG，逐实例核查 36 个队列状态项及 102 个连续赋值项。若仍红，首先从常量字段、实例连接和采样确认，不修改协议值抵消工具观测问题；必要时原 seed 波形复测。只有真实行命中且 testcase PASS 的组才算闭环。

独立审查：批准进入 coding。握手和 reset 一律采样 input #1step，核对真实 A 地址/size/source 后才能发送 D；使用 case 比较报告 X/Z，并确认旧 tie-off 没有形成多写者。验收需两种子各 9 笔及原场景 smoke。

实施结果（2026-12-12）：VCS 编译成功，两个定向 seed 261212511/512 各真实接收 9 笔 A、12 拍 D，普通 smoke seed 261212513 处理 24 笔。3/3 PASS，UVM_ERROR/FATAL=0，远端全部收敛。仅两个专项 PASS VDB 的 URG 验证 ICache 50/50、ICacheCtrl 44/44、InstrUncache 44/44；I11 合计 138/138，排除文件不变。日志：/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/i11_bridge.aEoP7e/results；覆盖率逐行记录：/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/i11_bridge.aEoP7e/i11_target_status.tsv。
