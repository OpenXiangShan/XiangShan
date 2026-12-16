# V2 20261210 最新 DUT 必要适配方案

## 1. 术语与抽象功能说明

| 术语 | 当前含义与代码落点 | 示例 |
|---|---|---|
| RTL、DUT、V2 | 用户指定 f2145ad6 的生成 MemBlock 及其 V2 profile | 只读外部 build/rtl/MemBlock.sv |
| ROB、commit、redirect | 后端重排序队列、合法提交及冲刷恢复 | 正常提交推进出队位置，异常冲刷不把 redirect 目标当作出队指针 |
| projection、frame、tail | 公共后端结构中的字段投影、冻结主帧及紧邻尾拍 | 主帧 pending=10,next=12，尾拍两者=12 |
| scheduler、driver、monitor | 周期决定协调器、端口驱动者及实际输入采集者 | 相同公共采样编号核对整个投影 |
| UID、key、cursor、watermark | 指令编号、完整 flag/value、提交游标及最后提交位置 | ROB 大小160，0/159 的后继是1/0 |
| CSR、virt、dvirt、MPRV | 控制状态、当前虚拟化V、访存有效V及改变访存权限机制 | 当前框架不支持 MPRV，两个V相同 |
| raw、exception_vec、LDA0 | 原始写回记录、24位异常向量及第0路标量写回 | 任意新增异常位都进入既有异常处理 |

2026-12-10 在 `codex/coverage-all-20261209` 完成方案评审及接口初版。2026-12-16 以 `mem_ut_uvm_v2` 的 `7930598304` 为集成基线，沿用主线已有前端桥和原子 STA 通道选择逻辑。
V2 对应 `/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/RTL/XiangShan_latest_v2_20261210`，提交 `f2145ad6dd8cd2568711123c28ea5859ef1a60f6`。使用该目录的 `build/rtl/filelist.f` 和生成的 Verilog。DTLB 表示数据地址转换缓存，SFENCE 是对指定地址转换上下文执行的刷新操作，bind 将覆盖率采样点接到 DUT 信号。

## 2. 接口差异与范围

新增17端口：pendingPtrNext_flag/value 两个输入、priv_fenceVirt 一个输入、LDA0 exceptionVec 的0,1,2,8,9,10,11,12,14,16,17,18,20,22共14输出；无删除或位宽变化。
同步 dut_inst 声明、初值、实例连接；既有 LSQ commit、CSR control、integer WB agent 的 connect/interface/xaction/driver/monitor；公共后端 projection、scheduler、commit helper，以及 CSR/LSQ sequence 必需赋值。
沿用现有 agent、参数和结果判定。覆盖率模型及白盒输入的接口修订详见执行补充。

## 3. pendingPtrNext 推导与周期边界

上游 Rob.scala：pendingPtr=RegNext(deqPtr)，pendingPtrNext=RegNext(deqPtrVec_next.head)。NewRobDeqPtrWrapper 在合法正常提交时推进，异常输出/阻塞/非idle状态保持；外部 redirect 不把出队指针设为 redirect.robIdx。

抽象功能描述：lsq_commit_handler 的新 helper 根据已确认的普通提交列表或控制提交，给生产者提供提交后 ROB head；未提交与异常保持当前真实 modeled head。它只计算输入投影，不改变提交资格和业务状态。

```text
以 modeled_rob_deq_ptr 为有效head基线；无有效head时统一以 idle_rob_deq_ptr 为基线。helper与clear_lsqcommit_xaction均按此规则构造next及空闲pending；rebase不得覆盖idle_rob_deq_ptr。
普通列表非空则取最后提交 status ROB key 的环形后继。
否则存在合法 control 提交时取该 control key 的环形后继。
fault 不推进，redirect 只通过过滤掉被冲刷的提交项影响结果。
```
中文文字伪代码：先从有效modeled head或idle_rob_deq_ptr确定基线，再只对最终允许提交的正常列表或控制指令取后继。后继复用 rob_order_util::rob_advance，按160项环形队列翻转flag；不遍历主表，不用下一UID的未激活key，也不把 pendingPtr 的历史fault阻塞替代值当真实head。

抽象功能描述：build_cycle_frame 在原唯一后端协调器中冻结本周期两路代理共同运输的数据，并保证提交推进后的下一周期输入已经预装载。

```text
先运行原候选选择、rollback older列表过滤、fault override。
在列表最终确定后调用上述helper设置head.pending_next。
正常/控制提交导致推进时，生成紧邻tail；rollback仍强制tail。
tail.pending = head.pending_next；tail.pending_next保持不变；清scommit/redirect/pendingst/pendingMMIOld。
主帧取消不发布任何新指针；主尾帧沿原共同ready/epoch/实际采样核对协议处理。
```
中文文字伪代码：原恢复分类不变，在最终列表上计算下一head，避免使用被冲刷的预占列表。推进时预装载尾拍，保证无事务气泡不保留旧head。fault只保持，不因exception token推进；最终正常/控制提交完成后空闲输出为最终提交key的后继，避免重新回退到watermark本身。新增 idle_rob_deq_ptr 只保存空队列物理边界：构造/复位为0；正常/控制实际提交记为提交后继；finish_fault_head_terminal 在清token前记为fault key（不取后继）。fault结束导致modeled_head失效时使用该保持值；连续末尾fault和全fault均不被watermark覆盖或清零。watermark继续保留最后成功提交key的原义。

抽象功能描述：LSQ driver/monitor 将两个完整指针随原有输入一起驱动、缓存和采样，保持物理复位及帧边界的一致性。
驱动每个有效字段；reset清两个缓存；idle保持各自缓存；主帧推进由紧邻尾拍收敛；raw投影增加两个字段，原整投影严格比较自动覆盖，不改checker。
非backend旧路径仅允许software-only使用：send_lsqcommit_cycle入口发现 dispatch_real_smoke_active && !backend_cycle_mode 时在任何start_item之前fatal。所有真实主表flow原本已开启backend_cycle_mode，此约束明确禁止存在“已驱动后取消提交”的真实DUT竞争路径；software-only同样计算普通/控制决定的next，成功提交后发送收敛item。control提交必须使用实际返回值决定收敛，不使用候选布尔值。
fault等待与恢复阶段仅保持，不从redirect目标推进。现有框架为静态UID分配连续ROB key，finish_fault_head_terminal跳过fault UID并rebase下一status，属于软件异常恢复抽象，不是NewRobDeqPtrWrapper逐周期等价模型；只有原恢复门禁收敛后才可发布下一modeled head。本次不重构该既有静态ROB分配，但必须保留最终fault的物理边界，最终报告明确此限制。
历史store-fault对pendingPtr的阻塞替代语义保留，next仍反映真实head；无正常提交时不因该差异强行推进尾拍。

## 4. fenceVirt 与异常位

CSR wrapper中priv.virt=csrMod.io.tlb.dvirt，而priv.fenceVirt=csrMod.io.tlb.virt；NewCSR输出virt=V。
当前无MPRV支持的框架要求fenceVirt=priv_virt；xaction约束、CSR sequence赋值、driver实际字段与两类持有快照（CSR level hold及L2 flush hold）一致；手工配置在driver驱动前明确校验fenceVirt==priv_virt，不只依赖随机约束或事后monitor检查；monitor采集并检查该支持范围内的一致性，不扩展公共TLB查表模型。必须同步 memblock_csr_randomizer::apply_to_transaction、memblock_csr_config_state 默认构造、make_runtime_payload的priv_fence_virt赋值与pack_full_payload、dynamic CSR baseline重发布、所有过程赋值priv_virt的sequence；完整载荷两侧拼接顺序相同，MEMBLOCK_CSR_FULL_PAYLOAD_BITS从587改为588。dispatch_raw_csr_t增加priv_fence_virt，由monitor逐拍填写，empty构造清零，payload_changed比较包含该字段。DRV_RAND两者必须使用同一次随机结果；reset/idle/重发布保持成对一致。
LDA0新增14位补齐connect/interface/xaction的UVM复制比较打印及monitor的XZ和24位raw.exception_vec；DUT输出不由driver驱动，不更改既有异常处理规则。dispatch_monitor_event_adapter::check_raw_int_wb_capability 的LDA0物理端口掩码从24'hA8A0F8改为24'hFFFFFF，严格对应现有24个物理输出；LDA1/2与STA/STD掩码、capability检查谓词和异常结果判断全部保持。此为接口能力事实更新，不放宽checker结果判断。

## 5. 验收范围

按新 RTL 核对 1354 个顶层端口、全部交接路径和 17 个新增字段。枚举 ROB 环形后继，检查正常提交、控制提交、冲刷、异常及尾拍。对默认配置和启用四组功能覆盖率、代码覆盖率、波形的配置各自重新编译，执行基础、真实分派和 DTLB 定向用例。结果与边界见[实现复核](../../review_doc/do/memblock_v2_latest_dut_adapt_implementation_review_20261210.md)。

## 6. 关联文档

本次方案补充既有 `../do/memblock_v2_backend_cycle_frame_formal_plan_20261117.md` 和 `../do/memblock_virtualization_framework_support_formal_plan_20261117.md`，旧方案相关章节同步链接本适配约束。
端口归属、驱动及采样详见[接口矩阵](../../../../analysis/interface/v2/mem_ut_v2_latest_dut_interface_change_summary_20261210.md)。

## 7. 方案复审与逐拍静态验收

首次独立review指出5项缺口，均在以上第3、4节明确修订；完整报告保存于指定临时目录 adapt_plan_review.txt。

| 场景 | 主拍 pending / next | 紧邻尾拍与持续空闲 |
|---|---|---|
| 正常提交10、11 | 10 / 12 | 12 / 12，提交脉冲清零 |
| 控制提交0/159 | 0/159 / 1/0 | 1/0 / 1/0，不能退回watermark |
| 无提交/fault等待 | modeled head / modeled head；保留历史pending阻塞例外 | 不创建正常提交尾拍 |
| rollback含合法older10、11 | 10 / 12 | 12 / 12；不按redirect目标移动 |
| rollback无older | 当前head / 当前head | 两者保持，清redirect及提交脉冲 |
| 最后fault在1/7 | fault head / fault head | token回收后以idle_rob_deq_ptr保持1/7，不取1/8或0 |
| 连续末尾fault/全fault | 各fault发布及等待时不进行正常出队 | 最终保存最后fault真实key；中间恢复采用上述既有静态UID抽象 |
| 准备等待/取消/reset | 取消前不驱动候选；idle保持最后已驱动投影 | reset清cache、frame、idle_rob_deq_ptr，旧代次不得泄漏 |
| legacy真实DUT竞争 | 入口fatal | 不驱动任何推进后的next |

高频helper只读列表尾部/status及常量步长rob_advance；不引入全主表扫描、退出计数器或重复提交事件。

## 执行中补充/修正（IMPLEMENTATION_DELTA）

- LSQ agent安全default_sequence不再随机创建无后端来源的出队事务；默认body留空，由driver保持复位/最后合法投影。原dispatch子类已有自己的body，不受默认入口影响。这是新增指针必须有合法决定来源所需的边界收口。
- CSR monitor的无MPRV一致性约束限于MEMBLOCK_UT主动框架；被动整核观测可以看到真实MPRV下不同的V/dvirt，仍完整采集两字段。
- LSQ reset固定使用DRV_0合法基线；活跃idle仍保持两个独立缓存，不使用generic随机模式伪造ROB指针。

- 2026-12-16 复核发现 DTLB 白盒用例直接驱动内部端口。统一由 `drive_priv_virt` 在同一仿真时刻写入访存和刷新使用的 V 位，覆盖 7 个默认输入文件的 21 个初始化点、请求配置、虚拟化翻转和共享上下文配置。直接驱动限制与当前无 MPRV 场景一致。
- TLBFA 的刷新采样改接 `io_csr_priv_fenceVirt`。LoadUnit 覆盖接口与绑定统一使用 `fromHwPrefetch`，StoreMisalignBuffer 绑定改接实际 64 位写回地址。DTLB 命中向量按同一请求端口锁存值解释。
