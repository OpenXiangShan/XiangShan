# MemBlock V2 Branch 覆盖补测待评审方案

## 1. 专有名词与抽象功能说明

| 术语 | 含义和落点 |
|---|---|
| Branch 路径 | 指定实例中 RTL 条件分支的有效路径向量。简单情况为真或假，复杂情况如 `1,0,1`。 |
| URG、VDB、elfile | 从 VCS 数据库生成报告、取分支签名并按已审核文件试算精确排除。 |
| cfg、vseq、PASS 白名单 | 已冻结的运行参数、真实 DUT 测试序列及经控制器确认的测试集合。 |
| LSQ、Sbuffer、Cacheable | LSU 队列、Store 合并缓冲及普通可缓存访存，测试从合法请求端口驱动。 |
| ROB、source、replay、Hint | 请求身份、TileLink 回包身份、访存重发与 responder 预提示。 |
| CBO、CMO、CAS.Q、HLV/HSV | 缓存块操作及维护请求、双字比较交换、Hypervisor Load/Store。 |
| NC、PBMT、sink | 非缓存访问、页表内存类型、硬件预取目标层级字段。 |
| DTLB、CSR、RM | 数据地址翻译缓存、控制寄存器、参考行为检查。 |

以 V2 RTL `f2145ad6dd8cd2568711123c28ea5859ef1a60f6` 的 Branch 报告为基准。变更范围以用户授权为准。取证和具体向量见 [缺口分析](../../../../analysis/testcase_flow/memblock_branch_coverage_gaps_20261214.md)。

## 2. 冻结同版本范围

1. 父批次结算后由稳定结果、VDB availability、cfg、seed、UTC/本地时间和结果日志建立 PASS 白名单。URG 在相同数据单位下按实例输出，确认实际参与测试与白名单一致。
2. 以同版模板和逐路径清单复核候选项，保存原始范围和排除向量专属子树后的标量范围。基准继续使用现行 `inner_ptw` 编译排除。
3. 对首轮选择低成本的 BR-01、BR-04、BR-05。每组先短样本证明可合法接收，再扩展不同事务类型和并发，留存可回放的配置。BR-02、BR-06 的 cfg 首轮按准确压力及接收归属做探索。BR-03 复用已有真实虚拟化场景。

## 3. 按顶层激励开展测试

| 顺序 | 可复用入口与执行 | 方向验收 |
|---|---|---|
| BR-01 | 从 `tc_dispatch_real_multi_store_wb_smoke` 验证 Store/写回入口。再用主测试既有 runtime 权重、大小和合法地址范围覆盖同线不同 byte mask。根据观测决定是否提高有效并发。 | 观察 `write_byte_1032`、`write_byte_8`、Sbuffer 输入来源和写回。 |
| BR-04 | 使用 `basicTest`、`memblock_dispatch_real_cbo_directed_vseq` 和 `tc_dispatch_real_cbo_clean/flush/inval` 的存在配置。 | 记录当前请求 `_req_T`、请求 A 和应答 D 以及 LSQ 结束。 |
| BR-05 | 使用 `basicTest`、`memblock_dispatch_real_smoke_vseq` 和 `tc_dispatch_real_casq_check_store`。 | 记录合法 CAS.Q 输入和低半操作数选择，核对完成和目标真路径。 |
| BR-02 / BR-06 | 从现有可缓存 Load 运行配置选择同一冷线请求和延时回包。开启现有合法 Hint 入口，需要时加入单独跨 16B 访问及修复使能。 | 用实际 enqueue、source、ROB、分拆和完成对应证明分支条件。 |
| BR-03 | 使用已注册的 `memblock_pmm_s2_alias_real_vseq`，观察场景内固定的 HLVD 及实际选择的 Load lane。先校验真顶层入口及阶段。 | 观测目标 DTLB lane 的有效请求和 mode 选择。 |

需要多个通用事务有序进入时，先继承现有公共虚拟序列，复用正常发射、时间窗口和完成。专用条件由定向序列补充。新增或改动运行期公共逻辑时，在后续实现方案中列职责、配置落点和状态管理，并保持高频路径按当前活动事务工作。新增的激励经 agent 接入真实顶层，内部信号用于被动观测。

## 4. 排除验收

1. BR-07、BR-08、BR-09 按实际分支签名提交独立审阅，当前合计 7 条路径。先确认新基准仍未命中。复核前的输出和排除前数据保留。
2. 只从同版的实例模板选定路径，保持其他路径和 sibling 实例。使用报告级 `-excl_strict` 与同一测试集合试算。预期只移除已审项并保持原命中数，另单列向量范围。BR-10 须由台架范围确认后决定。
3. 对真实仿真失败保留原始日志、当前配置、失败事务身份和必要波形，按项目规则先做责任分类。每一条覆盖新增关联到合法 PASS 用例和相同构型的有效条件。输出未决项及继续复用 cfg 或开发定向用例的依据。

## 5. RM 协同支持

复用既有写回、异常和 TileLink 对应核查。保存 txn、地址、source、ROB 在各握手的关联记录。本方案无需实现 RM。

## 6. 功能覆盖率协同支持

复用合法事务和条件观察作为后续功能点输入。本方案无需实现覆盖率模型。
