# MemBlock V2 行覆盖闭环测试场景与测试点

2026-12-15 · DUT `015cc225bb165353b4deab0673ba0fbfe4643587` · 统计实例 `top_tb.U_MEMBLOCK`

本轮按原始缺口的 40 个场景编号追溯 7111 项 Line，提取 14 组场景、284 个测试点，包含恢复向量后待执行的 12 个测试点。第 1 节按场景查缺口，第 2 节按行为查条件与检查点，第 3 节记录排除前提，第 4 节按用例编号查入口、配置和 seed。

**合入已解释 FAIL 后，标量 Line 为 166726/166726，100%。** 2026-12-16 使用相同排除范围独立合并严格 PASS 数据，实测 **166720/166726（99.9964%）**。6 项缺口均在 StoreMisalignBuffer，仅由复现 W38 的失败用例触发，详见第 2.5 节。恢复本轮临时屏蔽的向量项后，含已解释 FAIL 的结果为 166726/166904。功能判定沿用每次运行的原结果。[严格 PASS 报告](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/line_final.OqRHd7/strict_pass/hierarchy.txt:10) · [6 项缺口](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/line_final.OqRHd7/strict_pass_delta/baseline_filtered_uncovered.csv) · [最终报告](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/line_final.OqRHd7/final/hierarchy.txt) · [恢复向量](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/line_final.OqRHd7/final_shared/hierarchy.txt) · [合并日志](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/line_final.OqRHd7/final.log)

## 1. 闭环范围与测试点索引

初始 159949/167060，历史排除 126 项后分母为 166934。本轮新增的不可达和临时向量排除共 208 项。最后 467 个缺口中，阶段表已记录 PASS 新增 241 项、仅 FAIL 新增 6 项。220 个余项经本轮排除剩下 12 项，261215913、916、917、919 依次新增 8、2、1、1 项。最后四例均正常结束且 UVM_ERROR 和 UVM_FATAL 为零。合并告警位于 top_tb 及其 u_dcachectrl_monitor，均在计分树外。[阶段逐行表](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/closure_lines_t2real.csv) · [定向前](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/line_final.OqRHd7/scope/hierarchy.txt) · [四例清单](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/line_final.OqRHd7/final.tests)

以下按实例、源文件、源码行统计。末轮列是原始缺口的子集。各行的 PASS 增量、仅 FAIL、原排除、不可达、临时向量相加等于原始缺口。相同硬件行为在不同槽位展开成多个 Line，同一测试点可有多个覆盖用例。[原始缺口](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/baseline_filtered_uncovered.csv) · [前期实测](memblock_scalar_line_closure_20261211.md) · [分批结果与复算命令](memblock_remaining_line_stimulus_20261212.md)

| 场景 | 原始缺口 | 末轮 467 项 | PASS 增量 | 仅 FAIL | 原排除 | 不可达 | 临时向量 | 测试点章节 |
|---|---:|---:|---:|---:|---:|---:|---:|---|
| B1 | 976 | 0 | 976 | 0 | 0 | 0 | 0 | 2.12 |
| B2 | 206 | 0 | 206 | 0 | 0 | 0 | 0 | 2.12 |
| B3 | 5 | 0 | 5 | 0 | 0 | 0 | 0 | 2.12 |
| D3 | 90 | 90 | 90 | 0 | 0 | 0 | 0 | 2.6 |
| D4 | 91 | 69 | 91 | 0 | 0 | 0 | 0 | 2.8 |
| D5 | 22 | 0 | 22 | 0 | 0 | 0 | 0 | 2.7 |
| D6 | 38 | 0 | 38 | 0 | 0 | 0 | 0 | 2.7 |
| D8 | 12 | 7 | 12 | 0 | 0 | 0 | 0 | 2.8、2.9 |
| D9 | 1 | 1 | 1 | 0 | 0 | 0 | 0 | 2.10 |
| H1 | 14 | 0 | 14 | 0 | 0 | 0 | 0 | 2.9 |
| H2 | 8 | 0 | 8 | 0 | 0 | 0 | 0 | 2.9 |
| H3 | 24 | 0 | 24 | 0 | 0 | 0 | 0 | 2.9 |
| I01 | 8 | 4 | 8 | 0 | 0 | 0 | 0 | 2.4 |
| I02 | 3 | 3 | 3 | 0 | 0 | 0 | 0 | 2.4 |
| I03 | 4 | 0 | 4 | 0 | 0 | 0 | 0 | 2.3 |
| I05 | 1 | 0 | 1 | 0 | 0 | 0 | 0 | 2.10 |
| I07 | 3 | 0 | 0 | 0 | 3 | 0 | 0 | 3（历史排除） |
| I10 | 44 | 0 | 44 | 0 | 0 | 0 | 0 | 2.8 |
| I11 | 138 | 0 | 138 | 0 | 0 | 0 | 0 | 2.13 |
| I13 | 247 | 0 | 247 | 0 | 0 | 0 | 0 | 2.13 |
| L1 | 1221 | 0 | 1221 | 0 | 0 | 0 | 0 | 2.11 |
| L2 | 310 | 0 | 310 | 0 | 0 | 0 | 0 | 2.11 |
| L3 | 264 | 180 | 44 | 0 | 40 | 2 | 178 | 2.11、2.14 |
| L5 | 65 | 0 | 0 | 0 | 65 | 0 | 0 | 3（历史排除） |
| L6 | 4 | 4 | 2 | 0 | 0 | 2 | 0 | 2.2 |
| P1 | 97 | 0 | 97 | 0 | 0 | 0 | 0 | 2.13 |
| S02 | 36 | 0 | 36 | 0 | 0 | 0 | 0 | 2.6 |
| S03 | 2 | 2 | 2 | 0 | 0 | 0 | 0 | 2.10 |
| S04 | 17 | 0 | 0 | 0 | 17 | 0 | 0 | 3（历史排除） |
| S05 | 4 | 0 | 4 | 0 | 0 | 0 | 0 | 2.10 |
| S06 | 3 | 3 | 3 | 0 | 0 | 0 | 0 | 2.5 |
| S08 | 5 | 5 | 0 | 5 | 0 | 0 | 0 | 2.5 |
| S09 | 2 | 1 | 0 | 1 | 1 | 0 | 0 | 2.5 |
| T1 | 2726 | 0 | 2726 | 0 | 0 | 0 | 0 | 2.9 |
| T2 | 8 | 8 | 8 | 0 | 0 | 0 | 0 | 2.1 |
| T3 | 62 | 50 | 36 | 0 | 0 | 26 | 0 | 2.1、2.3 |
| T5 | 103 | 40 | 103 | 0 | 0 | 0 | 0 | 2.4 |
| U1 | 187 | 0 | 187 | 0 | 0 | 0 | 0 | 2.12 |
| U2 | 30 | 0 | 30 | 0 | 0 | 0 | 0 | 2.12 |
| U3 | 30 | 0 | 30 | 0 | 0 | 0 | 0 | 2.12 |
| 合计 | 7111 | 467 | 6771 | 6 | 126 | 30 | 178 | — |

## 2. 场景、条件与检查点

除注明复位的检查外，均假设复位已解除。本拍指条件成立的采样沿，下一拍检查该沿更新后的状态。握手表示同一接口 valid 和 ready 同时为 1。下标 i、j、w 指本笔实际口、槽、way，字段省略的公共前缀沿用本组模块接口。

**证据读法**　“比对”表示用例或 RM 有相应比较，“波形”表示有时序记录。“行”和“组级”分别对应赋值行命中和整批用例的覆盖证据，checkpoint 列给出验收期望。仅有 Line 的内部寄存值、同一组中的具体种子归因仍需逐项采样才能确认。对照、失败、未执行项见第 4 节。

### 2.1 T2、T3　扇区重叠回填与多命中恢复

261215913 采用 Sv39、4 KiB 恒等映射，起点 0x80000000，窗口 256 KiB，L2TLB 固定延迟 32 拍。先让扇区内的 A 页单独回填。收到同扇区 B 页的真实请求后，响应器核对页号、权限和属性，保留 B 的 pteidx=0x02，把 valididx 从 0x02 扩为 0x03。单有效位重复检查没有挡住这次合并返回，A 同时存在于两个 way。Load 在偏移 0、0x1000 预热，随后访问 0x40、0x80、0xc0。Store 在偏移 0x8000、0x9000 预热，再写 0x8040、0x8080。尾笔 LD 在延迟 640 拍后读 0x40。顶层 L2 查询独立使用 0x80010040、0x80011040，顺序为 A、B、A、A。

261215916 对六个扇区同步发起 12 笔 LD 和 12 次 L2 预热查询，扇区基址为 0x80000000 加 k×0x8000，k 取 1 至 6。每隔 48 拍访问 A、B 中的下一页。后续 2304 笔 LD 在各扇区从 A 前一页起按 64 B 递增 192 笔，再按相反顺序走 192 笔，让 L1 硬件预取和 SMS 自然重访 A。仅折返的 261215914、915 未新增，单大页的 C103 只有一次回填。

下表计数行均在复位解除后采样。请求握手拍锁存匹配向量并屏蔽当拍回填写入路。响应拍的“有效冲突”指本口 portMultiHits_io_r_resp_i_valid_REG=1、原始多命中 portMultiHits_i_1=1、拒绝向量 _portMultiHits_rejectedHit_T_* 全零、io_r_resp_i_bits_hit_0=0、io_resetMultiHit=0，且本口计数 bit 4 为零。端口 0 的计数变量为 portMultiHits_multiHitCount，其余追加端口后缀。

| 编号 | 具体测试点 | condition | checkpoint | 覆盖用例与证据 |
|---|---|---|---|---|
| T2-01 | 需求 LD口 0 重访 A 时累计冲突 | TLBFA_1 的 0 口接收本扇区 A，响应拍满足有效冲突（portMultiHits_0_1=1）。 | 下一拍 portMultiHits_multiHitCount 等于响应拍旧值加 1。 | C104 行 17138 |
| T2-02 | 需求 LD口 1 重访 A 时累计冲突 | TLBFA_1 的 1 口接收本扇区 A，响应拍满足有效冲突（portMultiHits_1_1=1）。 | 下一拍 portMultiHits_multiHitCount_1 等于响应拍旧值加 1。 | C104 行 17145 |
| T2-03 | 需求 LD口 2 重访 A 时累计冲突 | TLBFA_1 的 2 口接收本扇区 A，响应拍满足有效冲突（portMultiHits_2_1=1）。 | 下一拍 portMultiHits_multiHitCount_2 等于响应拍旧值加 1。 | C104 行 17152 |
| T2-04 | SD口 0 重访 A 时累计冲突 | TLBFA_2 的 0 口接收本扇区 A，响应拍满足有效冲突（portMultiHits_0_1=1）。 | 下一拍 portMultiHits_multiHitCount 等于响应拍旧值加 1。 | C105 行 10586 |
| T2-05 | SD口 1 重访 A 时累计冲突 | TLBFA_2 的 1 口接收本扇区 A，响应拍满足有效冲突（portMultiHits_1_1=1）。 | 下一拍 portMultiHits_multiHitCount_1 等于响应拍旧值加 1。 | C105 行 10593 |
| T2-06 | 顶层 L2 查询口 1 重访 A 时累计冲突 | TLBFA_3 的 1 口接收本扇区 A，响应拍满足有效冲突（portMultiHits_1_1=1）。 | 下一拍 portMultiHits_multiHitCount_1 等于响应拍旧值加 1。 | C106 行 10597 |
| T2-07 | L1 硬件预取口 3 重访 A 时累计冲突 | TLBFA_1 的 3 口接收本扇区 A，响应拍满足有效冲突（portMultiHits_3_1=1）。 | 下一拍 portMultiHits_multiHitCount_3 等于响应拍旧值加 1。 | C107 行 17159 |
| T2-08 | SMS口 0 重访 A 时累计冲突 | TLBFA_3 的 0 口接收本扇区 A，响应拍满足有效冲突（portMultiHits_0_1=1）。 | 下一拍 portMultiHits_multiHitCount 等于响应拍旧值加 1。 | C108 行 10590 |
| T2-09 | L2 第三次查询遇到重叠项时返回未命中 | 端口 1 前两次查询 A、B 均未命中，两次回填完成后第三次查询 A（io_l2_tlb_req_req_valid=1）。 | 第三个有效响应的 bits_miss=1。 | C106 比对 |
| T2-10 | L2 冲突处理后再查 A 命中 | 第三个响应已报 miss，随后 A 的修复回填可见，第四次请求仍为 A（bits_vaddr=0x80010040）。 | 第四个有效响应的 bits_miss=0。 | C106 比对 |
| T2-11 | L2 第四次命中返回恒等地址 | 第四次 A 响应有效并命中（bits_miss=0），映射为恒等。 | 响应拍物理地址等于 0x80010040。 | C106 比对 |
| T3-01 | 预取阵列冲突触发等待页号清零 | TLBNonBlock_2 的预取查找报告多命中（_entries_io_multiHit=1，_readResult_T_52=1）。 | 下一拍 need_gpa_vpn=0，允许原值已为零。 | C106 行 1482 |
| T3-02 | 预取阵列冲突触发等待计数清零 | TLBNonBlock_2 收到本次多命中（_entries_io_multiHit=1），清除条件优先。 | 下一拍 need_gpa_count=0，允许原值已为零。 | C106 行 1718 |

### 2.2 L6　寄存冲刷与在途入队、MMIO 到 CBO 交接

261215917 关闭 L2TLB sequence，直接使用 redirect 和 lsqenq sequencer。顶层先送 ROB 0 的 level=0 冲刷，紧接着送 ROB 1 的标量 LD。MemBlock 寄存冲刷，入队直通，二者在 LSQ 相遇。该例没有主表，432.8 ns 为检查完成时间。

261215919 在静态 Sv39 下打开 mPBMTE，设 PBMT=IO、非阻塞发射、每拍三笔入队、翻译一拍返回。六笔中先向 0x80001000 发 SD，再向 0x80002000 发 CBO.CLEAN，后跟同线及异线年轻访存。768.3 ns 前笔写回，783.3 ns CBO 已接管，793.3 ns 形成等待与提交重叠。261215918 首笔走 Bare，C075 的混合配置也未补齐目标。

| 编号 | 具体测试点 | condition | checkpoint | 覆盖用例与证据 |
|---|---|---|---|---|
| L6-01 | 寄存冲刷覆盖年轻 LD 入队时锁存取消数 | 冲刷后一拍，入队口 0 的 req_0_valid=1、needAlloc_0=1、numLsElem=1、lastUop=1，ROB 1 年轻于 ROB 0，VirtualLoadQueue 的 _lastEnqCancel_T_8=1 且旧寄存值为 0。 | 下一拍 lastEnqCancel_next_r=1。 | C109 行 9252 |
| L6-02 | 单笔在途 LD 被冲刷时上报一个取消 | ROB 0 冲刷进入 LSQ 的同拍只有 ROB 1 的 LD 待入队（io_ooo_to_mem_enqLsq_needAlloc_0=1）。 | 用例随后采样 12 拍，io_mem_to_ooo_lqCancelCnt 至少一次为 1，所有样本均在 0、1 内。 | C109 比对 |
| L6-03 | 前笔提交抵达 CBO 等待拍时返回空闲 | StoreQueue 队首已切到 CBO（deqCanDoCbo=1），本拍 mmioState=4 且 scommit_next_r=1。 | 下一拍 mmioState=0。 | C110 波形及行 53051 |

### 2.3 T3、I03　两阶段翻译的 GPA 补取与冲刷

在 VU 下组合 VS Sv39 和 G 阶段 Sv39x4。C018 用 S2 GPF 权重 0 和 20 对照，261211175 出现五笔 GPF 写回。C053、C054 固定 S1 为可读写用户叶子，A、D、V 置位，X=0、PBMT=0，G 阶段 GPF 权重 30。C059、C060 用非阻塞 Store 及地址复用提高双口并发。C090 把 GPF 权重调至 100，等待 32 拍响应，补取结束后由自然异常重定向清除。主动自冲刷 accepted=0。C096 的四口清除同拍出现 63 次。

Load 侧为 TLBNonBlock，Store 侧为 TLBNonBlock_1。新建时要求请求有效、hasGpf 成立、need_gpa=0、fromHwPrefetch=0、canGetGpa 成立且无冲刷。下表的选中使能包含更高优先级入口让路的约束。匹配回复应按本实例等待 VPN 和 s2xlate 关联，最高口执行赋值不代表由该口发起需求。 C091 仅收窄 VA 后通过，未新增。C044 的失败发生于原 L2TLB 配置，合法 S1 组作为独立对照。

| 编号 | 具体测试点 | condition | checkpoint | 覆盖用例与证据 |
|---|---|---|---|---|
| T3-03 | Load 口 0 获准补取时保存所有者 | Load 口 0 新建 GPA 请求并胜出（_GEN_6=1，_GEN_15=_GEN_23=_GEN_30=0，_readResult_T_11、52、93、134 均为 0）。 | 下一拍 need_gpa_robidx_flag/value 等于 req_out_0_debug_robIdx_flag/value。 | C053、C054 组级 |
| T3-04 | Load 口 0 获准补取时保存等待页号 | Load 口 0 新建 GPA 请求并胜出（_GEN_6=1，_GEN_15=_GEN_23=_GEN_30=0，_readResult_T_11、52、93、134 均为 0）。 | 下一拍 need_gpa_vpn 等于 req_out_0_vaddr[49:12]。 | C053、C054 组级 |
| T3-05 | Load 口 0 获准补取时保存等待阶段 | Load 口 0 新建 GPA 请求并胜出（_GEN_6=1，_GEN_15=_GEN_23=_GEN_30=0，_readResult_T_11、52、93、134 均为 0）。 | 下一拍 need_gpa_s2xlate 等于 req_out_s2xlate_0。 | C053、C054 组级 |
| T3-06 | Store 口 0 获准补取时保存所有者 | Store 口 0 新建 GPA 请求并胜出（_GEN_6=1，_GEN_15=0，_readResult_T_11、52 均为 0）。 | 下一拍 need_gpa_robidx_flag/value 等于 req_out_0_debug_robIdx_flag/value。 | C053、C054 组级 |
| T3-07 | Store 口 0 获准补取时保存等待页号 | Store 口 0 新建 GPA 请求并胜出（_GEN_6=1，_GEN_15=0，_readResult_T_11、52 均为 0）。 | 下一拍 need_gpa_vpn 等于 req_out_0_vaddr[49:12]。 | C053、C054 组级 |
| T3-08 | Store 口 0 获准补取时保存等待阶段 | Store 口 0 新建 GPA 请求并胜出（_GEN_6=1，_GEN_15=0，_readResult_T_11、52 均为 0）。 | 下一拍 need_gpa_s2xlate 等于 req_out_s2xlate_0。 | C053、C054 组级 |
| T3-09 | Store 口 1 获准补取时保存所有者 | Store 口 1 新建 GPA 请求并胜出（_GEN_15=1，_readResult_T_11、52 均为 0）。 | 下一拍 need_gpa_robidx_flag/value 等于 req_out_1_debug_robIdx_flag/value。 | C059、C060 组级 |
| T3-10 | Store 口 1 获准补取时保存等待页号 | Store 口 1 新建 GPA 请求并胜出（_GEN_15=1，_readResult_T_11、52 均为 0）。 | 下一拍 need_gpa_vpn 等于 req_out_1_vaddr[49:12]。 | C059、C060 组级 |
| T3-11 | Store 口 1 获准补取时保存等待阶段 | Store 口 1 新建 GPA 请求并胜出（_GEN_15=1，_readResult_T_11、52 均为 0）。 | 下一拍 need_gpa_s2xlate 等于 req_out_s2xlate_1。 | C059、C060 组级 |
| T3-12 | Load 补取回复命中时保存 GVPN | Load 侧等待有效，匹配回复由最高口接收（_readResult_T_160=1，清除无效），S1 为正常 4 KiB 叶子。 | 下一拍 resp_gpa_gvpn 等于该叶映射产生的客户物理页号。 | C090、C092 组级 |
| T3-13 | Load 补取回复命中时保存页级 | Load 匹配回复有效（_readResult_T_160=1），本拍未被清除。 | 下一拍 resp_s1_level 等于 io_ptw_resp_bits_s1_entry_level。 | C090、C092 组级 |
| T3-14 | Load 合法可读叶子回复置叶标志 | Load 匹配回复有效（_readResult_T_160=1），清除无效，S1 的 entry_v=1、perm_r=1。 | 下一拍 resp_s1_isLeaf=1。 | C090、C092 组级 |
| T3-15 | Load 有效 PTE 回复清除假页表项标志 | Load 匹配回复有效（_readResult_T_160=1），清除无效，io_ptw_resp_bits_s1_entry_v=1。 | 下一拍 resp_s1_isFakePte=0。 | C090、C092 组级 |
| T3-16 | Store 补取回复命中时保存 GVPN | Store 侧等待有效，匹配回复由最高口接收（_readResult_T_78=1，清除无效），S1 为正常 4 KiB 叶子。 | 下一拍 resp_gpa_gvpn 等于该叶映射产生的客户物理页号。 | C053、C054 组级 |
| T3-17 | Store 补取回复命中时保存页级 | Store 匹配回复有效（_readResult_T_78=1），本拍未被清除。 | 下一拍 resp_s1_level 等于 io_ptw_resp_bits_s1_entry_level。 | C053、C054 组级 |
| T3-18 | Store 合法可读叶子回复置叶标志 | Store 匹配回复有效（_readResult_T_78=1），清除无效，S1 的 entry_v=1、perm_r=1。 | 下一拍 resp_s1_isLeaf=1。 | C053、C054 组级 |
| T3-19 | Store 有效 PTE 回复清除假页表项标志 | Store 匹配回复有效（_readResult_T_78=1），清除无效，io_ptw_resp_bits_s1_entry_v=1。 | 下一拍 resp_s1_isFakePte=0。 | C053、C054 组级 |
| T3-20 | Store 仍在等待时统计补取回复 | need_gpa=1，io_ptw_resp_valid=1，io_ptw_resp_bits_getGpa=1，未新建、未清除且计数未满。要求 _readResult_T_40、81、11、52 均为 0，need_gpa_wire=0。 | 下一拍 need_gpa_count=旧值+1。 | C053、C054 行 2149 |
| T3-21 | 自然异常冲刷命中 Load 所有者时释放归属 | need_gpa_robidx_valid=1，io_redirect_valid=1 且按 ROB 年龄冲刷该请求（_readResult_T_134=1）。 | 下一拍 need_gpa_robidx_valid=0。 | C090 波形 |
| T3-22 | 自然异常冲刷时清 Load 等待页号 | Load 保有匹配的 ROB，GPF 冲刷该项（io_redirect_valid=1，_readResult_T_134=1）。 | 下一拍 need_gpa_vpn=0。 | C090 行 3710 |
| I03-01 | 等待 ROB 的重放向量变化时同步采样 | MemBlock 的四位 _inner_dtlb_ld_tlb_ld_io_tlbreplayWaitRob_* 与旧寄存向量不同。 | 下一拍 inner_dtlb_ld0_tlbreplay_wait_rob_reg_r_0 至 _3 拼成的向量等于前拍输入。 | C018 行 7920–7926 |

### 2.4 T5、I01、I02　PTW 请求筛选与回包相位

C041、C042 用 768 笔训练和 64 拍翻译延迟积压请求。C045–C048 扩至 1 MiB、2048 笔、96 和 160 拍，补齐 Load 筛选器。C066、C067 用一笔延迟 640 拍的 LD 保持服务，越过启动屏障 48 拍后从顶层送四个读预取，VA=0x80008040+0x9000×i，i 从 0 到 3。首轮相邻冷请求间空一拍，首轮结束 256 拍后连续重查四笔。261215603 依次分配槽 7、6、5、4，way 依次为 0、32、16、40。C065 连拍试验首次复查仍 miss。

I02 利用普通 LD 和 HLV.D 在 VPN 0x80000 上制造阶段差异。C097–C102 依次试 5、7、9、15、19、21 拍。只有最后一例在 480.6 ns 对齐，485.6 ns 寄存位 0 拉高，490.6 ns 复原。其余两位保持零，三条赋值共用更新使能。 C093–C095 虽建立翻译请求，回复窗口内未形成重放。查询口的 bits_* 分别沿用 io_l2_tlb_req_req_* 和 io_l2_tlb_req_resp_* 前缀。

| 编号 | 具体测试点 | condition | checkpoint | 覆盖用例与证据 |
|---|---|---|---|---|
| T5-01 | Load 口 3 获配筛选槽 13 时保存请求 | PTWFilterEntry 的 enqvalid_3=1 且 _GEN_109=1，口 3 写入槽 13。 | 下一拍槽 13 的 vpn、s2xlate、getGpa、fromHwPrefetch 整组等于 io_tlb_req_3_bits 对应载荷。 | C009、C010 组级 |
| T5-02 | Load 口 3 获配筛选槽 12 时保存请求 | PTWFilterEntry 的 enqvalid_3=1 且 _GEN_108=1，口 3 写入槽 12。 | 下一拍槽 12 的 vpn、s2xlate、getGpa、fromHwPrefetch 整组等于 io_tlb_req_3_bits 对应载荷。 | C045–C048 组级 |
| T5-03 | 预取口 1 的第 1 个冷页请求占用槽 7 | PTWFilterEntry_1 接受该页（enqvalid_1=1），分配槽 7，s2xlate=0、getGpa=0、fromHwPrefetch=1。 | 下一拍槽 7 的 vpn_7、s2xlate_7、getGpa_7、fromHwPrefetch_7 与该笔请求一致。 | C066 分配波形、载荷 Line |
| T5-04 | 预取口 1 的第 2 个冷页请求占用槽 6 | PTWFilterEntry_1 接受该页（enqvalid_1=1），分配槽 6，s2xlate=0、getGpa=0、fromHwPrefetch=1。 | 下一拍槽 6 的 vpn_6、s2xlate_6、getGpa_6、fromHwPrefetch_6 与该笔请求一致。 | C066 分配波形、载荷 Line |
| T5-05 | 预取口 1 的第 3 个冷页请求占用槽 5 | PTWFilterEntry_1 接受该页（enqvalid_1=1），分配槽 5，s2xlate=0、getGpa=0、fromHwPrefetch=1。 | 下一拍槽 5 的 vpn_5、s2xlate_5、getGpa_5、fromHwPrefetch_5 与该笔请求一致。 | C066 分配波形、载荷 Line |
| T5-06 | 预取口 1 的第 4 个冷页请求占用槽 4 | PTWFilterEntry_1 接受该页（enqvalid_1=1），分配槽 4，s2xlate=0、getGpa=0、fromHwPrefetch=1。 | 下一拍槽 4 的 vpn_4、s2xlate_4、getGpa_4、fromHwPrefetch_4 与该笔请求一致。 | C066 分配波形、载荷 Line |
| T5-07 | noS2 返回覆盖槽 4 的 4 KiB 页时匹配 | 槽 4 有效，io_ptw_resp_valid=1，返回阶段为 0，S1 level=0，tag 与 vpn_4 一致且对应 valididx 置位。 | 本拍 PTWFilterEntry_1 的 ptwResp_EntryMatchVec 对应位为 1。 | C066、C067 组级 |
| I01-01 | 顶层 L2 冷查询通过翻译请求口 7 发出 | 首次请求有效（io_l2_tlb_req_req_valid=1，bits_cmd=0，bits_fromHwPrefetch=1），Sv39 下 miss 且没有可复用回包。 | 在对应 PTW 申请拍，口 7 有效并携带本次 VPN。 | C066、C067 行 7151、7162、7175、7183，仅 noS2 |
| T5-08 | 四个冷页首次查询时请求补填 | 请求进入口 1（bits_kill=0，bits_no_translate=0），当前 VPN 尚无有效翻译。 | 对应响应拍 bits_miss=1。 | C066、C067 比对 |
| T5-09 | 回填驻留后重查命中 | 该 VPN 已完成回填，间隔 256 拍后原样重发（bits_fromHwPrefetch=1）。 | 对应响应拍 bits_miss=0。 | C066、C067 比对 |
| T5-10 | 重查命中恒等页时返回原地址 | 命中有效（bits_miss=0），请求属于上述四个恒等页。 | 响应拍 bits_paddr_0 等于本笔 VA。 | C066、C067 比对 |
| I02-01 | 不同翻译阶段同页重叠时锁存口 0 重放 | Load PTW 口 0 对 VPN 0x80000 发 s2xlate=0 请求，同拍 inner_ptw_resp_v=1、inner_ptw_resp_next_vector_0=1、返回阶段为 2，inner_tlbreplay_0=1。 | 下一拍 inner_tlbreplay_reg_r_0=1。 | C102 波形及行 7897–7899 |
| I02-02 | 重叠撤销后一拍去掉口 0 重放 | 前拍已锁存 1，本拍 inner_tlbreplay_0=0，另两口也为 0。 | 下一拍 inner_tlbreplay_reg_r_0=0。 | C102 波形 |
| T5-11 | 预取口 0 获配槽 0 时保存请求 | PTWFilterEntry_1 中口 1 未选该槽，口 0 分配使能 _GEN_23=1。 | 下一拍槽 0 的 vpn、s2xlate、getGpa、fromHwPrefetch 整组等于 io_tlb_req_0_bits 对应载荷。 | C041、C042 组级 |
| T5-12 | 预取口 0 获配槽 1 时保存请求 | PTWFilterEntry_1 中口 1 未选该槽，口 0 分配使能 _GEN_24=1。 | 下一拍槽 1 的 vpn、s2xlate、getGpa、fromHwPrefetch 整组等于 io_tlb_req_0_bits 对应载荷。 | C041、C042 组级 |
| T5-13 | 预取口 0 获配槽 2 时保存请求 | PTWFilterEntry_1 中口 1 未选该槽，口 0 分配使能 _GEN_25=1。 | 下一拍槽 2 的 vpn、s2xlate、getGpa、fromHwPrefetch 整组等于 io_tlb_req_0_bits 对应载荷。 | C009、C010 组级 |
| T5-14 | 预取口 0 获配槽 3 时保存请求 | PTWFilterEntry_1 中口 1 未选该槽，口 0 分配使能 _GEN_26=1。 | 下一拍槽 3 的 vpn、s2xlate、getGpa、fromHwPrefetch 整组等于 io_tlb_req_0_bits 对应载荷。 | C009、C010 组级 |
| T5-15 | 筛选仲裁器接受候选 2 时记住胜者 | RRArbiterInit_12 的 io_out_ready=io_out_valid_0=1，ctrl_validMask_1=0，ctrl_validMask_2=1。 | 下一拍 ctrl_validMask_grantMask_lastGrant=2。 | C009、C010 行 107 |
| I01-02 | SMS 冷查询经翻译口 6 请求补填 | 预取口 0 的 SMS 查询未命中，_inner_dtlb_prefetch_tlb_prefetch_io_ptw_req_0_valid=1，当前无可复用回包。 | 本拍口 6 发出对应 VPN 的翻译请求。 | C009、C010 行 7053、7064、7077、7085 |
| T5-16 | 重查命中时返回普通内存属性 | 四个恒等页逐笔重查，响应有效且 bits_miss=0，S1 权限合法，PBMT=0。 | 本笔响应拍 bits_pbmt_0=0。 | C066、C067 比对 |
| T5-17 | 重查命中时无页故障 | 四个恒等页逐笔重查，响应有效且 bits_miss=0，S1 权限合法，PBMT=0。 | 本笔响应拍 bits_excp_0_pf_ld=0。 | C066、C067 比对 |
| T5-18 | 重查命中时无客户页故障 | 四个恒等页逐笔重查，响应有效且 bits_miss=0，S1 权限合法，PBMT=0。 | 本笔响应拍 bits_excp_0_gpf_ld=0。 | C066、C067 比对 |
| T5-19 | 重查命中时无访问故障 | 四个恒等页逐笔重查，响应有效且 bits_miss=0，S1 权限合法，PBMT=0。 | 本笔响应拍 bits_excp_0_af_ld=0。 | C066、C067 比对 |

### 2.5 S06、S08、S09　跨页拆分的终止、重放与冲刷

C068 每例 16 笔跨页 LD，S1 PF 权重 40，翻译一拍返回。C069 让已进入缓冲的队首跨行 LD 自身冲刷，655.9 ns 冲刷生效，660.9 ns 观察清零，745.9 ns 再入队，1613.9 ns 数据比较通过。早期 261212621 的年轻请求到队首前尚未进入缓冲。

跨页 SD 缩到一笔，保留相同 ROB 的第二子页 miss、重放和异常响应。C070、C071 的 261215811 和 C074 的 261215823 计入 W38 失败并集。C072、C073 和 261215824 在第一地址已报 AF，缺少第二子页窗口。StoreMisalignBuffer 中“有效子响应”指 bufferState=3、io_splitStoreResp_valid=1、响应 ROB 的 flag/value 等于驻留项（_GEN_15=1），且没有冲刷（_GEN_39=0）。 261215811 在 625.8、640.8 ns 对 0x83747000 两次要求重放，待发位图保持 2。261215823 在 650.5 ns 对 0x8853c000 返回异常。两例均出现 trigger 传播错误，数据提交结果未验收。[811 波形](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/s08_811.tsv) · [823 波形](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/s08_823.tsv)

| 编号 | 具体测试点 | condition | checkpoint | 覆盖用例与证据 |
|---|---|---|---|---|
| S06-01 | 第二子页 LD 报异常时结束待发集合 | LoadMisalignBuffer 等待响应（bufferState=3），第二子页 io_splitLoadResp_valid=1 且同 ROB（_GEN_64=1），hasException=1，flush=0。 | 下一拍 unSentLoads=0。 | C068 行 1021 |
| S06-02 | 队首拆分 LD 被自身冲刷时退回空闲 | 驻留 LD 有效（req_valid=1），同 ROB 的 redirect 包含自身（flush=1）。 | 下一拍 bufferState=0。 | C069 波形及行 1014 |
| S06-03 | 队首拆分 LD 被自身冲刷时撤销待发片 | 驻留 LD 有效且尚有待发片，同 ROB 自身冲刷到达（flush=1）。 | 下一拍 unSentLoads=0。 | C069 波形及行 1015 |
| S06-04 | 冲刷后的新 LD 重新执行时返回正确数据 | 同一逻辑访问在冲刷后重新入队（req_valid 再次为 1），新实例完成双片读取。 | 新实例写回时数据等于 RM 对该跨界字节范围的期望值。 | C069 比对 |
| S08-01 | SD 第二子页异常时清空待发集合 | 第二子页产生有效子响应并携带异常（hasException=1，_GEN_16=1）。 | 下一拍 unSentStores=0。 | C074 的 261215823 仅 FAIL 行 800 |
| S08-02 | SD 第二子页异常时记录虚拟地址 | 第二子页产生有效子响应并携带异常（hasException=1，_GEN_16=1）。 | 下一拍 req_vaddr 等于 io_splitStoreResp_bits_vaddr。 | C074 的 261215823 仅 FAIL 行 1175 |
| S08-03 | SD 第二子页异常时记录扩展标志 | 第二子页产生有效子响应并携带异常（hasException=1，_GEN_16=1）。 | 下一拍 req_vaNeedExt 等于 io_splitStoreResp_bits_vaNeedExt。 | C074 的 261215823 仅 FAIL 行 1176 |
| S08-04 | SD 第二子页异常时记录客户物理地址 | 第二子页产生有效子响应并携带异常（hasException=1，_GEN_16=1）。 | 下一拍 req_gpaddr 等于 io_splitStoreResp_bits_gpaddr。 | C074 的 261215823 仅 FAIL 行 1177 |
| S08-05 | SD 第二子页异常时记录 VS 非叶标志 | 第二子页产生有效子响应并携带异常（hasException=1，_GEN_16=1）。 | 下一拍 req_isForVSnonLeafPTE 等于 io_splitStoreResp_bits_isForVSnonLeafPTE。 | C074 的 261215823 仅 FAIL 行 1178 |
| S09-01 | SD 子响应要求重放时保留待发片 | 有效子响应未进入终止分支（_GEN_16=0），io_splitStoreResp_bits_need_rep=1，_GEN_36=0，_GEN_41=1。 | 下一拍 unSentStores 保持旧位图，本次未消耗该片。 | C071 的 261215811 仅 FAIL 行 804 |
| S08-06 | 拆分 Store 写回时保留母请求触发器来源 | 原 StoreTrigger 的 triggerAction=0xf，第二子响应 trigger=0xf，MAB 对同一 ROB 写回握手（io_writeBack_valid=io_writeBack_ready=1）。 | 同拍 io_mem_to_ooo_writebackSta_0_bits_uop_trigger 应为无触发编码 0xf，实测为 0。 | C071、C074 W38 失败 |
| S08-07 | 无触发的 Store 进入 MAB 时传递最终动作 | StoreTrigger 的 triggerAction=0xf，同笔 StoreUnit0 到 MAB 的 io_enq_0_req_valid=io_enq_0_req_ready=1。 | 握手拍 io_enq_0_req_bits_uop_trigger 应为 0xf，实测为 0，随后母请求保存了 0。 | C071、C074 W38 失败 |

### 2.6 D3、S02　缓存缺失合并与 GrantData 旁路

D3 先读 0x80000000 预热翻译。延迟 100 拍的 SD 写偏移 0x40，延迟 188 拍的独立 LD 从 0x100 起占槽，延迟 220 拍的目标 LD 读 0x60，末笔 LD 延迟 480 拍检查 0x40。GrantData 额外延迟 64 拍。扫描 flushSb 相位 291 至 296，使 flush 后第 4 拍由 Load 分配、第 5 拍由已退休 Store 合并。下列九笔为 C064 的波形样本，列出实际槽、相位和 seed。合并拍均满足同块同 alias、io_miss_req_pipe_reg_merge=1、io_miss_req_pipe_reg_cancel=0、io_miss_req_pipe_reg_req_source=1（_GEN_9=1）。

S02 先以真实冷 Load 取得 MSHR，公共对端认领 GrantData 并排队 Hint 后仅推迟 D 首拍。补录用例 G01 扫描 MEMBLOCK_S02_HINT_GAP 为 0、2、3、4、5、6。LoadUnit 的“旁路匹配”指 S1 的 io_forward_mshr_valid_0=1、io_tl_d_channel_valid=1、s1_in_r_mshrid 等于 io_tl_d_channel_mshrid 且 io_tlb_resp_bits_paddr_0[5] 等于 io_tl_d_channel_last。两口各有 16 字节和两个状态位，共 36 项。 C043 等宽地址复用对照有三例通过、261214602 排空中止，合并增量为 0。C061 的冲刷早于 Store 退休，排空超时。C062、C063 的相位使 Store 先到，未命中。取数时把 D 拍从低到高分成四个 64 位字，以 io_tlb_resp_bits_paddr_0[4:3] 为字索引 k。 C004 的常规 Hint 压力对照未新增。

| 编号 | 具体测试点 | condition | checkpoint | 覆盖用例与证据 |
|---|---|---|---|---|
| D3-01 | 槽 3 接受紧随 Load 的 Store 时接管行地址 | 相位 291 下前拍槽 3 接到 source=0 的 Load，本拍该槽合并有效（_GEN_9=1）。 | 下一拍该 MissEntry 的 req_addr 等于 Store 地址按 64 B 对齐后的 0x80000040。 | C064 波形 261216001 |
| D3-02 | 槽 6 接受紧随 Load 的 Store 时接管行地址 | 相位 292 下前拍槽 6 接到 source=0 的 Load，本拍该槽合并有效（_GEN_9=1）。 | 下一拍该 MissEntry 的 req_addr 等于 Store 地址按 64 B 对齐后的 0x80000040。 | C064 波形 261216008 |
| D3-03 | 槽 7 接受紧随 Load 的 Store 时接管行地址 | 相位 293 下前拍槽 7 接到 source=0 的 Load，本拍该槽合并有效（_GEN_9=1）。 | 下一拍该 MissEntry 的 req_addr 等于 Store 地址按 64 B 对齐后的 0x80000040。 | C064 波形 261216015 |
| D3-04 | 槽 9 接受紧随 Load 的 Store 时接管行地址 | 相位 293 下前拍槽 9 接到 source=0 的 Load，本拍该槽合并有效（_GEN_9=1）。 | 下一拍该 MissEntry 的 req_addr 等于 Store 地址按 64 B 对齐后的 0x80000040。 | C064 波形 261216021 |
| D3-05 | 槽 10 接受紧随 Load 的 Store 时接管行地址 | 相位 294 下前拍槽 10 接到 source=0 的 Load，本拍该槽合并有效（_GEN_9=1）。 | 下一拍该 MissEntry 的 req_addr 等于 Store 地址按 64 B 对齐后的 0x80000040。 | C064 波形 261216028 |
| D3-06 | 槽 11 接受紧随 Load 的 Store 时接管行地址 | 相位 294 下前拍槽 11 接到 source=0 的 Load，本拍该槽合并有效（_GEN_9=1）。 | 下一拍该 MissEntry 的 req_addr 等于 Store 地址按 64 B 对齐后的 0x80000040。 | C064 波形 261216034 |
| D3-07 | 槽 12 接受紧随 Load 的 Store 时接管行地址 | 相位 294 下前拍槽 12 接到 source=0 的 Load，本拍该槽合并有效（_GEN_9=1）。 | 下一拍该 MissEntry 的 req_addr 等于 Store 地址按 64 B 对齐后的 0x80000040。 | C064 波形 261216040 |
| D3-08 | 槽 13 接受紧随 Load 的 Store 时接管行地址 | 相位 295 下前拍槽 13 接到 source=0 的 Load，本拍该槽合并有效（_GEN_9=1）。 | 下一拍该 MissEntry 的 req_addr 等于 Store 地址按 64 B 对齐后的 0x80000040。 | C064 波形 261216047 |
| D3-09 | 槽 14 接受紧随 Load 的 Store 时接管行地址 | 相位 295 下前拍槽 14 接到 source=0 的 Load，本拍该槽合并有效（_GEN_9=1）。 | 下一拍该 MissEntry 的 req_addr 等于 Store 地址按 64 B 对齐后的 0x80000040。 | C064 波形 261216053 |
| D3-10 | 部分写合并时记录非全覆盖 | 合并有效（_GEN_9=1），SD 的 io_miss_req_pipe_reg_req_full_overwrite=0。 | 下一拍所选槽 full_overwrite=0。 | C064 行 479 |
| D3-11 | 无同拍 Grant 的合并保存写入数据 | 所选槽 _GEN_9=1，当前无优先的 Grant 数据更新。 | 下一拍 refill_and_store_data_0 至 _7 拼接后等于输入 req_store_data 的 512 位，按低片在低位比较。 | C064 行 689–696 |
| D3-12 | 合并完成后同址 LD 读回新值 | 前述 Store 合并并完成缓存回填，末笔 LD 读取 0x80000040。 | 该笔写回值为 0xd3102718aa555aa5。 | C064 比对 |
| S02-01 | Load 口 1 在匹配 D 拍锁存旁路数据（地址 bit 3=0） | 口 1 的重放 LD 和有效 D 拍满足旁路匹配（all_match=1）。另要求 io_tlb_resp_bits_paddr_0[3]=0。 | 下一拍 s2_fwd_data_frm_d_chan_0 至 _7 取 D 字 k，_8 至 _15 取字 k+1。 | G01 行 3394–3409，bit 3 取值待逐项采样 |
| S02-02 | Load 口 1 在匹配 D 拍锁存旁路数据（地址 bit 3=1） | 口 1 的重放 LD 和有效 D 拍满足旁路匹配（all_match=1）。另要求 io_tlb_resp_bits_paddr_0[3]=1。 | 下一拍 s2_fwd_data_frm_d_chan_0 至 _7 取 D 字 k，_8 至 _15 重复字 k。 | G01 行 3394–3409，bit 3 取值待逐项采样 |
| S02-03 | Load 口 1 在匹配 D 拍锁存拒绝位 | 口 1 的重放 LD 和有效 D 拍满足旁路匹配（all_match=1）。 | 下一拍 s2_d_denied 等于 io_tl_d_channel_denied。 | G01 行 3394–3411，C004 对照 |
| S02-04 | Load 口 1 在匹配 D 拍锁存损坏位 | 口 1 的重放 LD 和有效 D 拍满足旁路匹配（all_match=1）。 | 下一拍 s2_d_corrupt 等于 io_tl_d_channel_corrupt。 | G01 行 3394–3411，C004 对照 |
| S02-05 | Load 口 2 在匹配 D 拍锁存旁路数据（地址 bit 3=0） | 口 2 的重放 LD 和有效 D 拍满足旁路匹配（all_match=1）。另要求 io_tlb_resp_bits_paddr_0[3]=0。 | 下一拍 s2_fwd_data_frm_d_chan_0 至 _7 取 D 字 k，_8 至 _15 取字 k+1。 | G01 行 3394–3409，bit 3 取值待逐项采样 |
| S02-06 | Load 口 2 在匹配 D 拍锁存旁路数据（地址 bit 3=1） | 口 2 的重放 LD 和有效 D 拍满足旁路匹配（all_match=1）。另要求 io_tlb_resp_bits_paddr_0[3]=1。 | 下一拍 s2_fwd_data_frm_d_chan_0 至 _7 取 D 字 k，_8 至 _15 重复字 k。 | G01 行 3394–3409，bit 3 取值待逐项采样 |
| S02-07 | Load 口 2 在匹配 D 拍锁存拒绝位 | 口 2 的重放 LD 和有效 D 拍满足旁路匹配（all_match=1）。 | 下一拍 s2_d_denied 等于 io_tl_d_channel_denied。 | G01 行 3394–3411，C004 对照 |
| S02-08 | Load 口 2 在匹配 D 拍锁存损坏位 | 口 2 的重放 LD 和有效 D 拍满足旁路匹配（all_match=1）。 | 下一拍 s2_d_corrupt 等于 io_tl_d_channel_corrupt。 | G01 行 3394–3411，C004 对照 |

### 2.7 D5、D6　Probe 和脏行写回的高槽占用

D5 先读暖 16 行，再用 144 笔 Store 产生替换。利用 ReleaseAck 自然积压形成背压，注入 16 个 Probe。C 首拍按行地址查等待中的 Probe token，后拍沿用 c_assembly_probe_token。C.source 属于写回编号 17–34，同笔两拍相同。ProbeEntry 两个实例各命中 96、98、100、104–107、144–147 共 11 项。D6 独立轮流写 24 组，每组六个 tag，完整脏行发出后延迟匹配 ReleaseAck，观察高槽回收。C003、C008 的普通压力未达到高槽目标。 C037 三个深队列压力用例均通过，高槽的直接证据见 C038。

| 编号 | 具体测试点 | condition | checkpoint | 覆盖用例与证据 |
|---|---|---|---|---|
| D5-01 | 高槽 6 接收 Probe 后保存请求 | entries_6 空闲（state=0），io_req_valid=1 且 io_req_ready=1。 | 下一拍槽内 req_addr、req_vaddr、req_param、req_needData 与该次握手的请求一致。 | C040 行 104–107 |
| D5-02 | 高槽 6 分配后转入待发 | entries_6 在 state=0 完成请求握手（_GEN=1）。 | 下一拍 state=1。 | C040 行 100 |
| D5-03 | 高槽 6 向 MainPipe 送出原请求 | 槽 6 持有待发 Probe（state=1，io_pipe_req_valid=1）。 | 本拍 io_pipe_req_bits 的地址、参数、need_data 和 id 对应该槽原请求。 | C040 行 144–147 |
| D5-04 | 高槽 6 请求被流水接收后等待反馈 | state=1，io_pipe_req_valid=1 且 io_pipe_req_ready=1。 | 下一拍槽 6 的 state=2。 | C040 行 98 |
| D5-05 | 高槽 6 收到同 ID 反馈后释放 | 槽 6 在 state=2，io_pipe_resp_valid=1 且 io_pipe_resp_bits_id=io_id。 | 下一拍 state=0。 | C040 行 96 |
| D5-06 | 高槽 7 接收 Probe 后保存请求 | entries_7 空闲（state=0），io_req_valid=1 且 io_req_ready=1。 | 下一拍槽内 req_addr、req_vaddr、req_param、req_needData 与该次握手的请求一致。 | C040 行 104–107 |
| D5-07 | 高槽 7 分配后转入待发 | entries_7 在 state=0 完成请求握手（_GEN=1）。 | 下一拍 state=1。 | C040 行 100 |
| D5-08 | 高槽 7 向 MainPipe 送出原请求 | 槽 7 持有待发 Probe（state=1，io_pipe_req_valid=1）。 | 本拍 io_pipe_req_bits 的地址、参数、need_data 和 id 对应该槽原请求。 | C040 行 144–147 |
| D5-09 | 高槽 7 请求被流水接收后等待反馈 | state=1，io_pipe_req_valid=1 且 io_pipe_req_ready=1。 | 下一拍槽 7 的 state=2。 | C040 行 98 |
| D5-10 | 高槽 7 收到同 ID 反馈后释放 | 槽 7 在 state=2，io_pipe_resp_valid=1 且 io_pipe_resp_bits_id=io_id。 | 下一拍 state=0。 | C040 行 96 |
| D5-11 | 暖行 Probe 完成时形成完整数据应答 | B 请求已被接收，C 首拍按行匹配等待 token，后拍沿用该 token，ProbeAckData 两拍 C.source 一致且均握手。 | 第二拍结束时该 token 正好组装两拍数据。 | C040 比对 |
| D6-01 | 写回槽 16 获配时记录脏行身份 | WritebackEntry_15 的槽 16 收到自发带数据替换（alloc=1，io_req_bits_voluntary=1，io_req_bits_hasData=1）。 | 下一拍 req_addr 等于本次被替换的物理行地址。 | C038 组级 |
| D6-02 | 槽 16 末拍 ReleaseData 发出后等待确认 | 槽 16 的 state=1，req_voluntary=req_hasData=1，C.source=33，r_counter=1 且 _GEN=1。 | 下一拍 state=2。 | C038 组级 |
| D6-03 | 槽 16 收到 ReleaseAck 后释放 | 槽 16 的 state=2，D.source=33 的应答路由到本槽（io_mem_grant_valid=1）。 | 下一拍 state=0。 | C038 行 117 |
| D6-04 | 写回槽 17 获配时记录脏行身份 | WritebackEntry_15 的槽 17 收到自发带数据替换（alloc=1，io_req_bits_voluntary=1，io_req_bits_hasData=1）。 | 下一拍 req_addr 等于本次被替换的物理行地址。 | C038 组级 |
| D6-05 | 槽 17 末拍 ReleaseData 发出后等待确认 | 槽 17 的 state=1，req_voluntary=req_hasData=1，C.source=34，r_counter=1 且 _GEN=1。 | 下一拍 state=2。 | C038 组级 |
| D6-06 | 槽 17 收到 ReleaseAck 后释放 | 槽 17 的 state=2，D.source=34 的应答路由到本槽（io_mem_grant_valid=1）。 | 下一拍 state=0。 | C038 行 117 |
| D6-07 | 高槽 16 分配后进入发送态 | 槽 16 空闲（state=0），本拍 alloc=1。 | 下一拍 state=1。 | C038 组级 |
| D6-08 | 高槽 16 接受第 1 拍脏数据时切换拍计数 | 槽 16 在 state=1，req_hasData=1，r_counter=0，本拍 _GEN=1。 | 下一拍 r_counter=1。 | C038 组级 |
| D6-09 | 高槽 16 接受第 2 拍脏数据时切换拍计数 | 槽 16 在 state=1，req_hasData=1，r_counter=1，本拍 _GEN=1。 | 下一拍 r_counter=0。 | C038 组级 |
| D6-10 | 高槽 17 分配后进入发送态 | 槽 17 空闲（state=0），本拍 alloc=1。 | 下一拍 state=1。 | C038 组级 |
| D6-11 | 高槽 17 接受第 1 拍脏数据时切换拍计数 | 槽 17 在 state=1，req_hasData=1，r_counter=0，本拍 _GEN=1。 | 下一拍 r_counter=1。 | C038 组级 |
| D6-12 | 高槽 17 接受第 2 拍脏数据时切换拍计数 | 槽 17 在 state=1，req_hasData=1，r_counter=1，本拍 _GEN=1。 | 下一拍 r_counter=0。 | C038 组级 |

### 2.8 D4、I10、D8　内部设备访问与零翻转流水

C039 通过真实 LD、SD 按 8 B 步长访问 CTRL、DELAY 和 8 个 MASK 寄存器，每个寄存器按读、写、读排列。内部设备的 A、D 经两级深度队列，比较按设备事务和原 ROB 关联。C016 的早期环境等待外部 D，后来由内部设备模型处理。

C055 启用 MEMBLOCK_RM_DCACHECTRL_EN，先读 VA 0xd7fde000 暖 PA 0x80000000，设备 VA 0x90000000 映射 PA 0x38022000。两段依次写 DELAY=4、写 CTRL、读 CTRL、关闭 CTRL、读暖行。第一段 CTRL=0x17 选择通路 0，第二段 0x1f 选择通路 1。每例 11 笔，设备比较 8 次。只选 bank 0，全部翻转掩码为零。该配置验证控制流和消费，非零 ECC 翻转未验证。 C057、C058 分别用普通缓存访问、外部 MMIO denied 检查设备模型启用后的对照路径，两例均通过。

| 编号 | 具体测试点 | condition | checkpoint | 覆盖用例与证据 |
|---|---|---|---|---|
| D4-01 | 复位后首次设备读取返回初值 | 内部 A 接受目标寄存器 Get（auto_in_a_valid=1、auto_in_a_ready=1），此前无该地址写入。 | 对应 D 握手拍读数据等于该寄存器的复位期望。 | C039 比对 |
| D4-02 | 已写设备寄存器读回最近数据 | CTRL 关闭注入，目标寄存器全字节写完成后同址重新 Get（A.mask=0xff）。 | 对应 D 读响应数据等于按上次有效 STD 建立的设备期望。 | C039、C056 比对 |
| I10-01 | 内部 A 队列入队到末槽时回卷 | Queue2_TLBundleA_29 的 wrap=1 且 do_enq=1。 | 下一拍 wrap=0。 | C039 组级 |
| I10-02 | 内部 A 队列出队到末槽时回卷 | Queue2_TLBundleA_29 的 wrap_1=1 且 do_deq=1。 | 下一拍 wrap_1=0。 | C039 组级 |
| I10-03 | 内部 D 队列入队到末槽时回卷 | Queue2_TLBundleD_32 的 wrap=1 且 do_enq=1。 | 下一拍 wrap=0。 | C039 组级 |
| I10-04 | 内部 D 队列出队到末槽时回卷 | Queue2_TLBundleD_32 的 wrap_1=1 且 do_deq=1。 | 下一拍 wrap_1=0。 | C039 组级 |
| D4-03 | 持续模式延时未满时递减计数 | CtrlUnit 未写 DELAY，ctrlRegs_0[0]=1、ctrlRegs_0[2]=1，counterRegs_0 非零。 | 下一拍 counterRegs_0 减 1。 | C055 行 184 |
| D4-04 | 通路 0 持续模式接受后保留使能 | CTRL=0x17，计数到零，pseudoError_gen_0_valid=1 且对应 io_in_ready=1，当拍无 CTRL 写入。 | 下一拍 ctrlRegs_0[0]=1。 | C055 行 177 |
| D4-05 | 通路 0 持续模式接受后重装延时 | CTRL=0x17，counterRegs_0=0，_GEN_0=1，delayRegs_0=4，当拍无 DELAY 写入。 | 下一拍 counterRegs_0=4。 | C055 行 188 |
| D4-06 | 通路 0 接收 bank 0 的零翻转载荷 | CtrlUnitPseudoErrorPipelineConnect0 的 io_in_valid=io_in_ready=1，八路 valid 组成 0x01，mask 全零。 | 下一拍 data_0 至 data_7 的 valid 和 mask 组成与输入相同的载荷。 | C055 行 127–142 |
| D4-07 | 通路 0 关闭后向暖行读交付已接收载荷 | 通路 0 已存入上述载荷，CTRL 关断后暖行读使流水输出被消费（io_out_valid=1，io_rightOutFire=1）。 | 消费拍 io_out_bits_* 仍为仅 bank 0 有效的零掩码载荷。 | C055 波形及行 185–200 |
| D4-08 | 通路 1 持续模式接受后保留使能 | CTRL=0x1f，计数到零，pseudoError_gen_1_valid=1 且对应 io_in_ready=1，当拍无 CTRL 写入。 | 下一拍 ctrlRegs_0[0]=1。 | C055 行 175 |
| D4-09 | 通路 1 持续模式接受后重装延时 | CTRL=0x1f，counterRegs_0=0，_GEN_1=1，delayRegs_0=4，当拍无 DELAY 写入。 | 下一拍 counterRegs_0=4。 | C055 行 186 |
| D4-10 | 通路 1 接收 bank 0 的零翻转载荷 | CtrlUnitPseudoErrorPipelineConnect1 的 io_in_valid=io_in_ready=1，八路 valid 组成 0x01，mask 全零。 | 下一拍 data_0 至 data_7 的 valid 和 mask 组成与输入相同的载荷。 | C055 行 127–142 |
| D4-11 | 通路 1 关闭后向暖行读交付已接收载荷 | 通路 1 已存入上述载荷，CTRL 关断后暖行读使流水输出被消费（io_out_valid=1，io_rightOutFire=1）。 | 消费拍 io_out_bits_* 仍为仅 bank 0 有效的零掩码载荷。 | C055 波形及行 185–200 |
| D8-01 | 数据阵列只选择 bank 0 时构成单热向量 | BankedDataArray 输入 io_pseudo_error_bits_0_valid=1，其余七路 valid=0。 | 同拍 _GEN_19=0x01。 | C055 行 1590 |

### 2.9 T1、H1、H2、H3、D8　硬件预取训练和质量窗口

C009、C010 保持 PC 索引和标签稳定，分别训练步长和 SMS。C041、C042、C045–C052 用不同翻译延迟拉大在途窗口。C050、C052 的 512 拍组均命中 RRArbiterInit_7 的第 514 行。C079–C081 固定合法读写权限后观察有效性统计。C085 先交替发 2400 笔冷 LD 与 PREFETCH.R，再用一笔 LD 和 1599 笔同址预取积累迟到命中，最后一笔 LD 延迟 210000 拍以保留恢复窗口。

C087 将四页内每页的六位行号按位逆序访问，共 256 个冷行，每组一笔 LD 后接七笔同址预取，预取延迟 5 拍。两个 total_prefetch_cnt=1000 的窗口末，late_miss_prefetch_cnt 为 644 和 294。C086 单口对照峰值 85。下表的计数器集中在 PrefetcherMonitor，所有阈值按采样沿之前的寄存值判定。 C076–C078 使用默认权限，部分训练因预期页故障中断。C082 长流的窗口末迟到未命中峰值仅为 2。C083、C084 软件预取对照未到恢复计数阈值。

| 编号 | 具体测试点 | condition | checkpoint | 覆盖用例与证据 |
|---|---|---|---|---|
| T1-01 | 硬件预取回填时保存来源 | TLBFA_3 选中空闲回填 way w，写有效且 io_w_bits_data_fromHwPrefetch=1。 | 下一拍 entries_w_entryFromHwPrefetch=1。 | C009、C010 组级 |
| T1-02 | 预取页回填时保存翻译 | TLBFA_3 接受有效的 4 KiB noS2 预取页回填（io_w_valid=1，选中 way w）。 | 下一拍 entries_w 的 tag 和 PPN 对应此次回填映射。 | C009、C010 组级 |
| H1-01 | 有效步长训练生成 L1 候选 | StrideMetaArray 在 s2_valid_last_REG=1 时持有 s2_vaddr 和 s2_stride。 | 下一拍 L1 候选的 region 与单热 bit_vec 定位到 s2_vaddr 加 4×s2_stride 的行。 | C009 组级 |
| H1-02 | 有效步长训练生成 L2 候选 | StrideMetaArray 在 s2_valid_last_REG=1 时持有 s2_vaddr 和 s2_stride。 | 下一拍 L2 候选的 region 与单热 bit_vec 定位到 s2_vaddr 加 32×s2_stride 的行。 | C009 组级 |
| H2-01 | SMS 命中后邻区时保存预测位图 | PatternHistoryTable 的 s3_incr_region_valid=1，对应方向历史已移位。 | 下一拍 s4_pf_gen_incr_region_region_bits 等于高侧移位结果 [29:15] 前补 0。 | C010 组级 |
| H2-02 | SMS 命中前邻区时保存预测位图 | PatternHistoryTable 的 s3_decr_region_valid=1，对应方向历史已移位。 | 下一拍 s4_pf_gen_decr_region_region_bits 等于低侧移位结果 [14:0] 后补 0。 | C010 组级 |
| D8-02 | Load 口 2 分配到统计槽 0 时保存缓存位置 | CounterFilter 接受口 2（canAlloc_2=1，_GEN_32=1）。 | 下一拍 entries_0_idx 和 entries_0_way 共同指向 io_ld_in_2_bits 的 idx、way。 | C009、C010、C045–C048 组级 |
| D8-03 | Load 口 2 分配到统计槽 12 时保存缓存位置 | CounterFilter 接受口 2（canAlloc_2=1，_GEN_56=1）。 | 下一拍 entries_12_idx 和 entries_12_way 共同指向 io_ld_in_2_bits 的 idx、way。 | C009、C010、C045–C048 组级 |
| D8-04 | 预取来源表口 2 写 way 3 时保存索引 | L1PrefetchSourceArray 当前写选择有效（s0_way_wen_3_2=1）。 | 下一拍 s1_way_waddr_3_2_r 等于 io_write_2_bits_idx。 | C009、C010、C045–C048 组级 |
| D8-05 | 有效性窗口满时清除有效预取计数 | good_prefetch_cnt 与 bad_prefetch_cnt 之和为 1000（validity_reset=1）。 | 下一拍 good_prefetch_cnt=0。 | C079–C081 行 122 |
| D8-06 | 有效性窗口满时清除无效预取计数 | good_prefetch_cnt 与 bad_prefetch_cnt 之和为 1000（validity_reset=1）。 | 下一拍 bad_prefetch_cnt=0。 | C079–C081 行 123 |
| D8-07 | 迟到命中超限时降低使能 | late_hit_prefetch_cnt=1000、late_miss_prefetch_cnt≤199，timely_reset=1。 | 下一拍 enable=0。 | C085 波形 |
| D8-08 | 退避计时达到阈值后清零 | back_off_cnt=100000（back_off_reset=1）。 | 下一拍 back_off_cnt=0。 | C085 行 130 |
| D8-09 | 退避结束且无新抑制时恢复 | enable=0，back_off_reset=1，timely_reset=0，trigger_disable=0。 | 下一拍 enable=1。 | C085 波形 |
| D8-10 | 迟到未命中超过 199 时按有效性门控使能 | total_prefetch_cnt=1000 且 late_miss_prefetch_cnt>199（timely_reset=1）。 | 下一拍 enable 等于前拍 trigger_disable 取反与 _enable_T 的逻辑与。 | C087 行 102 |
| D8-11 | 迟到命中超限时降低置信度 | late_hit_prefetch_cnt=1000、late_miss_prefetch_cnt≤199，timely_reset=1。 | 下一拍 confidence=0。 | C085 波形 |
| D8-12 | 低置信度计时达到阈值后清零 | low_conf_cnt=200000（conf_reset=1）。 | 下一拍 low_conf_cnt=0。 | C085 行 134 |
| D8-13 | 低置信度结束且无新抑制时恢复 | confidence=0，conf_reset=1，timely_reset=0，trigger_disable=0。 | 下一拍 confidence=1。 | C085 波形 |
| D8-14 | 迟到未命中超过 199 时按有效性门控置信度 | total_prefetch_cnt=1000 且 late_miss_prefetch_cnt>199（timely_reset=1）。 | 下一拍 confidence 等于前拍 trigger_disable 取反与 _confidence_T 的逻辑与。 | C087 行 103 |
| H3-01 | 仲裁器 5 选中候选 1 时记录胜者 | RRArbiterInit_5 的 io_out_valid_0=1，ctrl_validMask_1=1。 | 下一拍 ctrl_validMask_grantMask_lastGrant=1。 | C041、C042 组级 |
| H3-02 | 仲裁器 5 选中候选 2 时记录胜者 | RRArbiterInit_5 的 io_out_valid_0=1，ctrl_validMask_1=0，ctrl_validMask_2=1。 | 下一拍 ctrl_validMask_grantMask_lastGrant=2。 | C009、C010 组级 |
| H3-03 | 仲裁器 5 选中候选 3 时记录胜者 | RRArbiterInit_5 的 io_out_valid_0=1，ctrl_validMask_1 至 _2 均为 0，ctrl_validMask_3=1。 | 下一拍 ctrl_validMask_grantMask_lastGrant=3。 | C009、C010 组级 |
| H3-04 | 仲裁器 5 选中候选 4 时记录胜者 | RRArbiterInit_5 的 io_out_valid_0=1，ctrl_validMask_1 至 _3 均为 0，ctrl_validMask_4=1。 | 下一拍 ctrl_validMask_grantMask_lastGrant=4。 | C009、C010 组级 |
| H3-05 | 仲裁器 5 选中候选 5 时记录胜者 | RRArbiterInit_5 的 io_out_valid_0=1，ctrl_validMask_1 至 _4 均为 0，ctrl_validMask_5=1。 | 下一拍 ctrl_validMask_grantMask_lastGrant=5。 | C009、C010 组级 |
| H3-06 | 仲裁器 5 选中候选 6 时记录胜者 | RRArbiterInit_5 的 io_out_valid_0=1，ctrl_validMask_1 至 _5 均为 0，ctrl_validMask_6=1。 | 下一拍 ctrl_validMask_grantMask_lastGrant=6。 | C009、C010 组级 |
| H3-07 | 仲裁器 5 选中候选 7 时记录胜者 | RRArbiterInit_5 的 io_out_valid_0=1，ctrl_validMask_1 至 _6 均为 0，ctrl_validMask_7=1。 | 下一拍 ctrl_validMask_grantMask_lastGrant=7。 | C009、C010 组级 |
| H3-08 | 仲裁器 5 选中候选 9 时记录胜者 | RRArbiterInit_5 的 io_out_valid_0=1，ctrl_validMask_1 至 _8 均为 0，ctrl_validMask_9=1。 | 下一拍 ctrl_validMask_grantMask_lastGrant=9。 | C009、C010 组级 |
| H3-09 | 仲裁器 5 选中候选 11 时记录胜者 | RRArbiterInit_5 的 io_out_valid_0=1，ctrl_validMask_1 至 _10 均为 0，ctrl_validMask_11=1。 | 下一拍 ctrl_validMask_grantMask_lastGrant=11。 | C009、C010 组级 |
| H3-10 | 仲裁器 5 选中候选 13 时记录胜者 | RRArbiterInit_5 的 io_out_valid_0=1，ctrl_validMask_1 至 _12 均为 0，ctrl_validMask_13=1。 | 下一拍 ctrl_validMask_grantMask_lastGrant=13。 | C009、C010 组级 |
| H3-11 | 仲裁器 5 选中候选 15 时记录胜者 | RRArbiterInit_5 的 io_out_valid_0=1，ctrl_validMask_1 至 _14 均为 0，ctrl_validMask_15=1。 | 下一拍 ctrl_validMask_grantMask_lastGrant=15。 | C009、C010 组级 |
| H3-12 | 仲裁器 6 选中候选 1 时记录胜者 | RRArbiterInit_6 的 io_out_valid_0=1，ctrl_validMask_1=1。 | 下一拍 ctrl_validMask_grantMask_lastGrant=1。 | C041、C042 组级 |
| H3-13 | 仲裁器 6 选中候选 2 时记录胜者 | RRArbiterInit_6 的 io_out_valid_0=1，ctrl_validMask_1=0，ctrl_validMask_2=1。 | 下一拍 ctrl_validMask_grantMask_lastGrant=2。 | C009、C010 组级 |
| H3-14 | 仲裁器 6 选中候选 3 时记录胜者 | RRArbiterInit_6 的 io_out_valid_0=1，ctrl_validMask_1 至 _2 均为 0，ctrl_validMask_3=1。 | 下一拍 ctrl_validMask_grantMask_lastGrant=3。 | C041、C042 组级 |
| H3-15 | 仲裁器 6 选中候选 4 时记录胜者 | RRArbiterInit_6 的 io_out_valid_0=1，ctrl_validMask_1 至 _3 均为 0，ctrl_validMask_4=1。 | 下一拍 ctrl_validMask_grantMask_lastGrant=4。 | C009、C010 组级 |
| H3-16 | 仲裁器 6 选中候选 6 时记录胜者 | RRArbiterInit_6 的 io_out_valid_0=1，ctrl_validMask_1 至 _5 均为 0，ctrl_validMask_6=1。 | 下一拍 ctrl_validMask_grantMask_lastGrant=6。 | C009、C010 组级 |
| H3-17 | 仲裁器 6 选中候选 7 时记录胜者 | RRArbiterInit_6 的 io_out_valid_0=1，ctrl_validMask_1 至 _6 均为 0，ctrl_validMask_7=1。 | 下一拍 ctrl_validMask_grantMask_lastGrant=7。 | C009、C010 组级 |
| H3-18 | 仲裁器 7 选中候选 1 时记录胜者 | RRArbiterInit_7 的 io_out_valid_0=1，ctrl_validMask_1=1。 | 下一拍 ctrl_validMask_grantMask_lastGrant=1。 | C050、C052 行 514 |
| H3-19 | 仲裁器 7 选中候选 2 时记录胜者 | RRArbiterInit_7 的 io_out_valid_0=1，ctrl_validMask_1=0，ctrl_validMask_2=1。 | 下一拍 ctrl_validMask_grantMask_lastGrant=2。 | C045–C048 组级 |
| H3-20 | 仲裁器 7 选中候选 3 时记录胜者 | RRArbiterInit_7 的 io_out_valid_0=1，ctrl_validMask_1 至 _2 均为 0，ctrl_validMask_3=1。 | 下一拍 ctrl_validMask_grantMask_lastGrant=3。 | C045–C048 组级 |
| H3-21 | 仲裁器 7 选中候选 5 时记录胜者 | RRArbiterInit_7 的 io_out_valid_0=1，ctrl_validMask_1 至 _4 均为 0，ctrl_validMask_5=1。 | 下一拍 ctrl_validMask_grantMask_lastGrant=5。 | C045–C048 组级 |
| H3-22 | 仲裁器 7 选中候选 6 时记录胜者 | RRArbiterInit_7 的 io_out_valid_0=1，ctrl_validMask_1 至 _5 均为 0，ctrl_validMask_6=1。 | 下一拍 ctrl_validMask_grantMask_lastGrant=6。 | C009、C010 组级 |
| H3-23 | 仲裁器 8 选中候选 2 时记录胜者 | RRArbiterInit_8 的 io_out_valid_0=1，io_out_ready=1，ctrl_validMask_1=0，ctrl_validMask_2=1。 | 下一拍 ctrl_validMask_grantMask_lastGrant=2。 | C009、C010 组级 |
| H3-24 | 仲裁器 9 选中候选 2 时记录胜者 | RRArbiterInit_9 的 io_out_valid_0=1，ctrl_validMask_1=0，ctrl_validMask_2=1。 | 下一拍 ctrl_validMask_grantMask_lastGrant=2。 | C009、C010 组级 |
| H1-03 | S3 有效时向 S4 传递 L2 预取候选 | StrideMetaArray 的 s3_valid_last_REG=1。 | 下一拍 s4_l2_pf_req_bits 的 region、bit_vec 与原 S3 候选一致。 | C009 组级 |
| H2-03 | SMS 后邻区跨页时要求重译 | s3_incr_region_valid=1，s3_incr_region_vaddr[2] 与 s3_region_vaddr[2] 不同。 | 下一拍 s4_pf_gen_incr_region_paddr_valid=0。 | C010 组级，分支取值待采样 |
| H2-04 | SMS 后邻区同页时复用物理页 | s3_incr_region_valid=1，s3_incr_region_vaddr[2] 与 s3_region_vaddr[2] 相同。 | 下一拍 s4_pf_gen_incr_region_paddr_valid=1。 | C010 组级，分支取值待采样 |
| H2-05 | SMS 前邻区跨页时要求重译 | s3_decr_region_valid=1，s3_decr_region_vaddr[2] 与 s3_region_vaddr[2] 不同。 | 下一拍 s4_pf_gen_decr_region_paddr_valid=0。 | C010 组级，分支取值待采样 |
| H2-06 | SMS 前邻区同页时复用物理页 | s3_decr_region_valid=1，s3_decr_region_vaddr[2] 与 s3_region_vaddr[2] 相同。 | 下一拍 s4_pf_gen_decr_region_paddr_valid=1。 | C010 组级，分支取值待采样 |
| T1-03 | 预取条目在单阶段翻译发生页故障时参与清理 | entries_w_s2xlate=0，entries_w_entryFromHwPrefetch=1 且 entries_w_perm_pf=1。 | 同拍 hwPrefetchPfVec_w=1。 | C009、C010 组级 |
| T1-04 | 预取 4 KiB 回填时保存扇区有效位 | TLBFA_3 的 io_w_valid=1，noS2、S1 level=0、N=0，实际写使能选中 way w。 | 下一拍 entries_w_valididx 等于对应 S1 有效页位图。 | C009、C010 组级 |
| T1-05 | 预取 4 KiB 回填时保存PTE 选择位 | TLBFA_3 的 io_w_valid=1，noS2、S1 level=0、N=0，实际写使能选中 way w。 | 下一拍 entries_w_pteidx 等于对应 S1 请求页选择位图。 | C009、C010 组级 |
| T1-06 | 预取 4 KiB 回填时保存各页 PPN 低位 | TLBFA_3 的 io_w_valid=1，noS2、S1 level=0、N=0，实际写使能选中 way w。 | 下一拍 entries_w_ppn_low 等于对应 S1 各页物理页号低三位。 | C009、C010 组级 |
| T1-07 | 预取 4 KiB 回填时保存翻译阶段 | TLBFA_3 的 io_w_valid=1，noS2、S1 level=0、N=0，实际写使能选中 way w。 | 下一拍 entries_w_s2xlate 等于io_w_bits_data_s2xlate。 | C009、C010 组级 |
| T1-08 | 预取 4 KiB 回填时保存读权限 | TLBFA_3 的 io_w_valid=1，noS2、S1 level=0、N=0，实际写使能选中 way w。 | 下一拍 entries_w_perm_r 等于io_w_bits_data_s1_entry_perm_r。 | C009、C010 组级 |
| T1-09 | 预取 4 KiB 回填时保存内存属性 | TLBFA_3 的 io_w_valid=1，noS2、S1 level=0、N=0，实际写使能选中 way w。 | 下一拍 entries_w_pbmt 等于io_w_bits_data_s1_entry_pbmt。 | C009、C010 组级 |

### 2.10 I05、S05、S03、D9　原子操作发射、重试与预留失效

先切换 STA 发射口，再用 CAS.Q 配对模式将四个 64 位片段分两组送到 STD1。STA0 配对覆盖片 1、3，STA1 配对覆盖片 0、2。C035 关闭配对，C036 关闭预填，后者没有额外检查比较失败后的内存。

替换专项从 0x80000000 起每隔 0x4000 取一页，共八页，先读偏移 0x40 再错开 32 拍读偏移 0。C088 将 ReleaseAck 延迟 512 拍，观察到 101 次原子重试，4540.2 ns 最后一次重试，4625.2 ns 收到正常响应。C089 使用正常对端，1900.1 ns 建立预留，2070.1 ns 同址写回时计数为 29，2075.1 ns 失效，2080.1 ns 清零。

| 编号 | 具体测试点 | condition | checkpoint | 覆盖用例与证据 |
|---|---|---|---|---|
| I05-01 | STA1 单独发出原子地址时切换原子通路 | STA0 无竞争，inner_st_atomics_1=1，_inner_atomicsUnit_io_out_valid=0。 | 下一拍 MemBlock 的 inner_state=2。 | A02 行 8026，A01 对照 |
| I05-02 | STA1 发出 CAS.Q 两个地址片时返回对应反馈 | 同一 CAS.Q 的片 0 和片 2 依次经 STA1 握手（valid=ready=1）。 | 每次慢反馈均在 STA1 匹配刚才接受的片和 ROB。 | A03 波形 |
| I05-03 | 非对齐 AMO 走 STA1 时报告异常 | STA1 接受非自然对齐 AMO 请求（inner_st_atomics_1=1）。 | 同 ROB 异常写回向量为 0x40。 | A04 比对 |
| S05-01 | CAS.Q 的片 0 走 STD1 时写入 rd_l | AtomicsUnit 本拍 io_storeDataIn_1_valid=1 且 io_storeDataIn_1_bits_uop_fuOpType[8:6]=0。 | 下一拍 rd_l 等于本拍 io_storeDataIn_1_bits_data。 | C034 行 608 |
| S05-02 | CAS.Q 的片 1 走 STD1 时写入 rs2_l | AtomicsUnit 本拍 io_storeDataIn_1_valid=1 且 io_storeDataIn_1_bits_uop_fuOpType[8:6]=1。 | 下一拍 rs2_l 等于本拍 io_storeDataIn_1_bits_data。 | C033 行 600 |
| S05-03 | CAS.Q 的片 2 走 STD1 时写入 rd_h | AtomicsUnit 本拍 io_storeDataIn_1_valid=1 且 io_storeDataIn_1_bits_uop_fuOpType[8:6]=2。 | 下一拍 rd_h 等于本拍 io_storeDataIn_1_bits_data。 | C034 行 612 |
| S05-04 | CAS.Q 的片 3 走 STD1 时写入 rs2_h | AtomicsUnit 本拍 io_storeDataIn_1_valid=1 且 io_storeDataIn_1_bits_uop_fuOpType[8:6]=3。 | 下一拍 rs2_h 等于本拍 io_storeDataIn_1_bits_data。 | C033 行 604 |
| S03-01 | 等待响应时收到 miss 重放返回请求态 | AtomicsUnit 的 state=5，io_dcache_resp_valid=1，bits_miss=bits_replay=1。 | 下一拍 state=4。 | C088 波形及行 439、440 |
| S03-02 | 重试完成后 AMOADD 只生效一次 | 同地址原值 0xd8dfea71e6e3fb49，加数 0x1234，先经历重放，最终 io_dcache_resp_valid=1 且 miss=0。 | UID 17 读回 0xd8dfea71e6e40d7d。 | C088 比对 |
| D9-01 | 同址写回使有效预留失效 | LR.D 锁定 0x80000000，写回握手地址匹配，下一拍 MainPipe 的 io_invalid_resv_set=1 且 _GEN_3=0。 | 失效信号采样后一拍 lrsc_count=0。 | C089 波形及行 1504 |
| D9-02 | 预留失效后 SC 返回失败 | 同址 SC.D 到达时 lrsc_count=0，中间没有新 LR。 | 2245.1 ns 该 SC 写回值为 1。 | C089 波形 |
| D9-03 | 失败的 SC 保留原数据 | 同址 SC.D 返回 1，此后到 UID 21 读之间无其他写。 | UID 21 返回 0xd8dfea71e6e3fb49。 | C089 比对 |

### 2.11 L1、L2、L3　Replay 分配与标量异常仲裁

地址等待场景先滞后老 SD 的 STA，数据等待场景先预热、发 STA，再让三路年轻同址 LD 早于 STD 到达。C019 的 12 笔 LD 最终均读到 0x0fedcba987654321。C023 的 046–048 在实际入队掩码 101 下分配到 2/3、4/5。C024 的 111、011 对应槽 3/4/5、6/7。C025 调整空槽相位，C026 继续推进到环回低槽。下表 i 为该拍实际入队口，j 为它获配的 Replay 槽。newEnqueue 由 newEnqueue_2 至 _0 拼接，blockSqIdx 比较 flag 和 value 两部分。

SQ 把较老 MMIO denied 与年轻 Store PF 对齐，覆盖已有异常及空缓冲。LQ 先延迟一笔更老的 SD 320 拍，NC Load 固定等待 32 拍 D 应答，让非规范 VA 的 LD 产生 PF，调整末笔 LD 到达时刻。年龄以 ROB 的 flag、value 组合判断，驻留有效 reqValid 已扣除当拍冲刷。 C002 受阻于排空，C017 降压后通过但数据依赖无增量。C013 仅制造 PF 和 ROB 环回，未对齐仲裁候选。

| 编号 | 具体测试点 | condition | checkpoint | 覆盖用例与证据 |
|---|---|---|---|---|
| L1-01 | 地址未到时保存 strict=0 | LoadQueueReplay 的 newEnqueue_i=1，io_enq_i_bits_rep_info_cause_0=1 且 io_enq_i_bits_uop_loadWaitStrict=0。 | 下一拍 strict_j=0。 | C011、C023、C024 组级 |
| L1-02 | 地址未到时保存 strict=1 | LoadQueueReplay 的 newEnqueue_i=1，io_enq_i_bits_rep_info_cause_0=1 且 io_enq_i_bits_uop_loadWaitStrict=1。 | 下一拍 strict_j=1。 | C011、C023、C024 组级 |
| L1-03 | 地址依赖入队时记录阻塞 Store | newEnqueue_i=1，io_enq_i_bits_rep_info_cause_0=1。 | 下一拍 blockSqIdx_j 等于该口 addr_inv_sq_idx。 | C011、C012、C015、C023–C026 组级 |
| L2-01 | 数据依赖入队时记录阻塞 Store | 老 STA 有效，STD 尚未到，newEnqueue_i=1 且 io_enq_i_bits_rep_info_cause_2=1。 | 下一拍 blockSqIdx_j 等于该口 data_inv_sq_idx。 | C019、C023–C026 组级 |
| L2-02 | 迟到 STD 解阻后年轻 LD 读到正确值 | 同一 SD 的数据就绪，先前 cause_2=1 的同址 LD 重发，期间无其他同址写。 | 逐笔写回均等于 0x0fedcba987654321。 | C019 比对 |
| L1-04 | 地址等待以 101 入队时按有效口分配 | 有效 LD 均为 cause_0=1，实际 newEnqueue=101，空槽充足。 | 下一拍仅本批2个新条目接收对应有效口的 ROB，逐一按分配索引比对。 | C023 组级 |
| L1-05 | 地址等待以 111 入队时按有效口分配 | 有效 LD 均为 cause_0=1，实际 newEnqueue=111，空槽充足。 | 下一拍仅本批3个新条目接收对应有效口的 ROB，逐一按分配索引比对。 | C024 组级 |
| L1-06 | 地址等待以 011 入队时按有效口分配 | 有效 LD 均为 cause_0=1，实际 newEnqueue=011，空槽充足。 | 下一拍仅本批2个新条目接收对应有效口的 ROB，逐一按分配索引比对。 | C024 组级 |
| L1-07 | 地址等待以 001 入队时按有效口分配 | 有效 LD 均为 cause_0=1，实际 newEnqueue=001，空槽充足。 | 下一拍仅本批1个新条目接收对应有效口的 ROB，逐一按分配索引比对。 | C025 组级 |
| L3-01 | 同轮时老 MMIO 异常替换年轻 Store PF | StoreExceptionBuffer 的 reqValid=1，s2_valid_6=1，MMIO denied 较老，两者 flag 一致且 MMIO 序号较小，无其他候选。 | 下一拍 req_uop_robIdx 指向该 MMIO Store。 | C027 组级 |
| L3-02 | 环回时老 MMIO 异常替换年轻 Store PF | StoreExceptionBuffer 的 reqValid=1，s2_valid_6=1，MMIO denied 较老，ROB 159 在前、翻转 flag 的 0 在后，无其他候选。 | 下一拍 req_uop_robIdx 指向该 MMIO Store。 | C027 组级 |
| L3-03 | SQ 无驻留时同拍选中较老 denied | StoreExceptionBuffer 的 MMIO s2_valid_6=1，同拍另有年轻标量 PF 参加仲裁，reqValid=0，denied 最老。 | 下一拍驻留 req_uop_robIdx 指向 denied 请求。 | C028 组级 |
| L3-04 | SQ 有年轻 PF 驻留时同拍选中较老 denied | StoreExceptionBuffer 的 MMIO s2_valid_6=1，同拍另有年轻标量 PF 参加仲裁，reqValid=1，denied 最老。 | 下一拍驻留 req_uop_robIdx 指向 denied 请求。 | C028 组级 |
| L3-05 | LQ 无驻留时同拍选中较老 denied | LqExceptionBuffer 的 NC s2_enqueue_5=1，同拍另有年轻标量 PF 参加仲裁，reqValid=0，denied 最老。 | 下一拍驻留 req_uop_robIdx 指向 denied 请求。 | C032 组级 |
| L3-06 | LQ 有年轻 PF 驻留时同拍选中较老 denied | LqExceptionBuffer 的 NC s2_enqueue_5=1，同拍另有年轻标量 PF 参加仲裁，reqValid=1，denied 最老。 | 下一拍驻留 req_uop_robIdx 指向 denied 请求。 | C032 组级 |
| L3-07 | 已有更老 Load PF 时保留驻留异常 | reqValid=1，s2_enqueue_5=1，同拍有另一标量 PF，驻留 PF 早于两个新候选。 | 下一拍 req_uop_robIdx 保持原 PF 的 ROB。 | C032 组级 |

### 2.12 B1、B2、B3、U1、U2、U3　缓存写缓冲与非缓存多在途

C001 用 4000 笔密集 Store 配合 4096 拍周期排空，再用 256 笔和 512 拍周期对照。C020 改变槽占用和行内偏移，C007 让同一物理行在旧槽发出后重访。整行 CBO.ZERO 的功能效果需另行验证。

C021 打开 NC 多在途，拉长响应等待。第一笔经过内部 A 握手等 D，第二笔同址在 waitSame 驻留，第三笔在原 D 前进入合并窗口。混入异址请求轮转槽位，261212309 实际 A.source 达到 15。以下 j 为实际槽号，b 为一个确定字节。 NC 的 D 端在本模块仅以 valid 和 source 识别响应。合并时 resOffset 为 resMask 最低有效位的下标。写数据检查假设本槽未同时接收优先的读回复。

| 编号 | 具体测试点 | condition | checkpoint | 覆盖用例与证据 |
|---|---|---|---|---|
| B1-01 | 次写口命中目标字节时以该口数据更新 | SbufferData 槽 0、块 1、字节 5 被次口选中（write_byte_1045=1）。 | 下一拍 data_0_1_5 等于 line_write_buffer_data_0_1[47:40]，其他字节按对应使能展开。 | C001、C020 组级 |
| B1-02 | 仅主写口选中目标字节时写入主口数据 | 槽 0、块 1、字节 5 满足 write_byte_1045=0 且 write_byte_21=1。 | 下一拍 data_0_1_5 等于 line_write_buffer_data_0[47:40]。 | C001、C020 组级 |
| B2-01 | 高槽命中读出时返回保存字节 | 槽 15、块 3 已写入，读出 data_15_3_15 时无新覆盖。 | 本拍 io_dataOut_15_3_15 等于该槽保存的字节。 | C001 行 23817 |
| B3-01 | 首口新分配槽 15 时登记同线在途项 | accessValid=1、canMerge_0=0、firstInsertVec[15]=1、sameBlockInflightMask 非零，次口不写该槽。 | 下一拍 waitInflightMask_15 等于原在途掩码。 | C007、C020 组级 |
| U1-01 | 同址 NC 合并时扩大有效字节集合 | Uncache 接受可合并请求（e0_fire=e0_canMerge=1，e0_mergeIdx=j）。 | 下一拍 entries_j_mask 等于旧 mask 与 io_lsq_req_bits_mask 按位并集。 | C021 组级 |
| U1-02 | NC 合并覆盖字节时采用新数据 | e0_fire=e0_canMerge=1，e0_mergeIdx=j，io_lsq_req_bits_mask[b]=1。 | 下一拍 entries_j_data 的字节 b 等于新请求该字节。 | C021 组级 |
| U1-03 | NC 合并未选中字节时保留原数据 | e0_fire=e0_canMerge=1，e0_mergeIdx=j，io_lsq_req_bits_mask[b]=0。 | 下一拍 entries_j_data 的字节 b 等于旧数据该字节。 | C021 组级 |
| U2-01 | NC 前递候选有效时保存候选载荷 | Uncache 槽 j 入选前递候选（f0_validMask_j=1）。 | 下一拍 f1_fwdMaskCandidates_r_j 和 f1_fwdDataCandidates_r_j 组成的载荷与槽 j 原值相符。 | C021 组级 |
| U3-01 | 高槽收到匹配 D 时登记 denied | Uncache 的 D 响应有效（auto_client_out_d_valid=1，auto_client_out_d_bits_source=j）。 | 下一拍 entries_j_resp_denied 等于 auto_client_out_d_bits_denied，按实际值比较。 | C021 组级 |
| U3-02 | 高槽收到匹配 D 时登记 corrupt | Uncache 的 D 响应有效（auto_client_out_d_valid=1，auto_client_out_d_bits_source=j）。 | 下一拍 entries_j_resp_corrupt 等于 auto_client_out_d_bits_corrupt，按实际值比较。 | C021 组级 |
| U3-03 | 非缓存 Load 收到拒绝时报告访问故障 | auto_client_out_d_valid=1，D.source 匹配原 A.source，denied=1、corrupt=0。 | 原 Load 异常写回报告访问故障，异常 VA 对应该请求。 | C005 对照 |
| U3-04 | 非缓存 Load 收到损坏标志时报告硬件错误 | auto_client_out_d_valid=1，D.source 匹配原 A.source，corrupt=1、denied=0。 | 原 Load 异常写回报告 HWE，异常 VA 对应该请求。 | C006 对照 |
| B2-02 | 槽 12 四块末字节按块号组成读出向量 | Sbuffer 组合读出槽 12，块 k 的 _dataModule_io_dataOut_12_k_15 为该块末字节，k 从 0 到 3。 | 同拍 _GEN_648[k] 等于对应块的字节 15。 | C001 行 10711 |
| U1-04 | 新分配的 NC 写槽保存输入数据 | 以槽 1 为例，新分配 _GEN_7=1，合并 _GEN=0，无对应 D 读回复。 | 下一拍 entries_1_data 等于 io_lsq_req_bits_data。 | C021 组级 |
| U1-05 | 合并后按最早有效字节更新物理地址 | e0_fire=e0_canMerge=1，e0_mergeIdx=j，合并后 resMask 非零。 | 下一拍 entries_j_addr 的低三位等于 resOffset，高位保持原槽地址。 | C021 组级 |
| U1-06 | 合并后按最早有效字节更新虚拟地址 | e0_fire=e0_canMerge=1，e0_mergeIdx=j，合并后 resMask 非零。 | 下一拍 entries_j_vaddr 的低三位等于 resOffset，高位保持原槽地址。 | C021 组级 |
| U1-07 | NC 读槽收到匹配 D 时保存返回值 | auto_client_out_d_valid=1，auto_client_out_d_bits_source=j 且 entries_j_cmd=0。 | 下一拍 entries_j_data 等于 auto_client_out_d_bits_data。 | C021 组级 |

### 2.13 I11、I13、P1　前端桥接与 CSR 分发

C029–C031 同一批实验分别观察 ICache、ICacheCtrl 和 InstrUncache。三条通路各自逐笔完成再发下一笔。ICache 使用三笔不同 source 的 64 B 对齐 Get，外 A 暂缓接收。ICacheCtrl 用三笔 8 B 读，施加 A 和 D 背压。非缓存取指用三笔 8 B 串行请求，source 0 在响应结束后重用。Queue2 的 do_enq、do_deq 为实际入、出队，wrap、wrap_1 为写、读指针。

C014 经 CSR agent 对 mhpmevent3–26 先置位再清零。C022 暂写并恢复 PMP、PMA 高组，在恢复映射后访存。寄存器检查按真实分发写使能采样。 D 数据按 port_id、请求序号和 beat 生成。PMP 暂写基址 0x81000000，PMA 暂写基址 0x82000000，各项用 4 KiB NAPOT 编码，先恢复配置再恢复地址。

| 编号 | 具体测试点 | condition | checkpoint | 覆盖用例与证据 |
|---|---|---|---|---|
| I11-01 | ICache 的 A 队列写到末槽后回卷 | ICache 的 A 队列当前 wrap=1，do_enq=1。 | 下一拍 wrap=0。 | C029 组级 |
| I11-02 | ICache 的 A 队列读到末槽后回卷 | ICache 的 A 队列当前 wrap_1=1，do_deq=1。 | 下一拍 wrap_1=0。 | C029 组级 |
| I11-03 | ICache 的 D 队列写到末槽后回卷 | ICache 的 D 队列当前 wrap=1，do_enq=1。 | 下一拍 wrap=0。 | C029 组级 |
| I11-04 | ICache 的 D 队列读到末槽后回卷 | ICache 的 D 队列当前 wrap_1=1，do_deq=1。 | 下一拍 wrap_1=0。 | C029 组级 |
| I11-05 | ICache 已接收 Get 时返回匹配数据 | ICache 的 64 B Get 已在外 A 握手，匹配 source 的 D 在内侧被接收（valid=ready=1）。 | 逐拍检查 item.observed_d[beat].data 等于该笔 item.d_data[beat]。 | C029 比对 |
| I11-06 | ICacheCtrl 的 A 队列写到末槽后回卷 | ICacheCtrl 的 A 队列当前 wrap=1，do_enq=1。 | 下一拍 wrap=0。 | C030 组级 |
| I11-07 | ICacheCtrl 的 A 队列读到末槽后回卷 | ICacheCtrl 的 A 队列当前 wrap_1=1，do_deq=1。 | 下一拍 wrap_1=0。 | C030 组级 |
| I11-08 | ICacheCtrl 的 D 队列写到末槽后回卷 | ICacheCtrl 的 D 队列当前 wrap=1，do_enq=1。 | 下一拍 wrap=0。 | C030 组级 |
| I11-09 | ICacheCtrl 的 D 队列读到末槽后回卷 | ICacheCtrl 的 D 队列当前 wrap_1=1，do_deq=1。 | 下一拍 wrap_1=0。 | C030 组级 |
| I11-10 | ICacheCtrl 已接收 Get 时返回匹配数据 | ICacheCtrl 的 8 B Get 已在外 A 握手，匹配 source 的 D 在内侧被接收（valid=ready=1）。 | 逐拍检查 item.observed_d[beat].data 等于该笔 item.d_data[beat]。 | C030 比对 |
| I11-11 | InstrUncache 的 A 队列写到末槽后回卷 | InstrUncache 的 A 队列当前 wrap=1，do_enq=1。 | 下一拍 wrap=0。 | C031 组级 |
| I11-12 | InstrUncache 的 A 队列读到末槽后回卷 | InstrUncache 的 A 队列当前 wrap_1=1，do_deq=1。 | 下一拍 wrap_1=0。 | C031 组级 |
| I11-13 | InstrUncache 的 D 队列写到末槽后回卷 | InstrUncache 的 D 队列当前 wrap=1，do_enq=1。 | 下一拍 wrap=0。 | C031 组级 |
| I11-14 | InstrUncache 的 D 队列读到末槽后回卷 | InstrUncache 的 D 队列当前 wrap_1=1，do_deq=1。 | 下一拍 wrap_1=0。 | C031 组级 |
| I11-15 | InstrUncache 已接收 Get 时返回匹配数据 | InstrUncache 的 8 B Get 已在外 A 握手，匹配 source 的 D 在内侧被接收（valid=ready=1）。 | 逐拍检查 item.observed_d[beat].data 等于该笔 item.d_data[beat]。 | C031 比对 |
| I11-16 | ICacheCtrl 内侧 D 遇背压时保持载荷 | ICacheCtrl 的 D.valid=1、D.ready=0。 | 下一拍继续提供原 source 和数据，持续到接收。 | C030 比对 |
| I13-01 | 性能事件 CSR 置位后保存溢出标志 | 对应 perfEventsModule 的 w_wen=1，w_wdata[63:58]=0x3f。 | 下一拍 reg_OF=1。 | C014 组级 |
| I13-02 | 性能事件 CSR 清零后保存溢出标志 | 对应 perfEventsModule 的 w_wen=1，w_wdata[63:58]=0。 | 下一拍 reg_OF=0。 | C014 组级 |
| P1-01 | PMP 高组未锁定时更新读权限 | PMP 的 wen_reg_last_REG_10=1，pmpMapping_cfgMerged_1[7]=0。 | 下一拍 pmpMapping_cfgMerged_1[0] 等于写入的 wdata_reg[0]。 | C022 行 1617 |
| P1-02 | PMA 最末项进入掩码模式时重算匹配范围 | wen_reg_last_REG_47=1，pmaMapping_cfgMerged_3[63]=0，cfgMerged_3_cfgVec_1_7_a[1]=1。 | 下一拍 pmaMapping_mask_31 高位为地址编码与其加一后取反的按位与，低两位为 11。 | C022 行 3297 |
| I13-03 | 性能事件写入 MINH=1 时更新禁止位 | w_wen=1，w_wdata[62]=1。 | 下一拍 reg_MINH=1。 | C014 组级 |
| I13-04 | 性能事件写入 MINH=0 时更新禁止位 | w_wen=1，w_wdata[62]=0。 | 下一拍 reg_MINH=0。 | C014 组级 |
| I13-05 | 性能事件写入 SINH=1 时更新禁止位 | w_wen=1，w_wdata[61]=1。 | 下一拍 reg_SINH=1。 | C014 组级 |
| I13-06 | 性能事件写入 SINH=0 时更新禁止位 | w_wen=1，w_wdata[61]=0。 | 下一拍 reg_SINH=0。 | C014 组级 |
| I13-07 | 性能事件写入 UINH=1 时更新禁止位 | w_wen=1，w_wdata[60]=1。 | 下一拍 reg_UINH=1。 | C014 组级 |
| I13-08 | 性能事件写入 UINH=0 时更新禁止位 | w_wen=1，w_wdata[60]=0。 | 下一拍 reg_UINH=0。 | C014 组级 |
| I13-09 | 性能事件写入 VSINH=1 时更新禁止位 | w_wen=1，w_wdata[59]=1。 | 下一拍 reg_VSINH=1。 | C014 组级 |
| I13-10 | 性能事件写入 VSINH=0 时更新禁止位 | w_wen=1，w_wdata[59]=0。 | 下一拍 reg_VSINH=0。 | C014 组级 |
| I13-11 | 性能事件写入 VUINH=1 时更新禁止位 | w_wen=1，w_wdata[58]=1。 | 下一拍 reg_VUINH=1。 | C014 组级 |
| I13-12 | 性能事件写入 VUINH=0 时更新禁止位 | w_wen=1，w_wdata[58]=0。 | 下一拍 reg_VUINH=0。 | C014 组级 |
| I13-13 | 性能事件写零时更新 EVENT0 | w_wen=1，w_wdata[9:0]=0。 | 下一拍 reg_EVENT0=0。 | C014 组级 |
| I13-14 | 性能事件写零时更新 EVENT1 | w_wen=1，w_wdata[19:10]=0。 | 下一拍 reg_EVENT1=0。 | C014 组级 |
| I13-15 | 性能事件写零时更新 EVENT2 | w_wen=1，w_wdata[29:20]=0。 | 下一拍 reg_EVENT2=0。 | C014 组级 |
| I13-16 | 性能事件写零时更新 EVENT3 | w_wen=1，w_wdata[39:30]=0。 | 下一拍 reg_EVENT3=0。 | C014 组级 |
| I13-17 | 性能事件写零时更新 OPTYPE0 | w_wen=1，w_wdata[44:40]=0。 | 下一拍 reg_OPTYPE0=0。 | C014 组级 |
| I13-18 | 性能事件写零时更新 OPTYPE1 | w_wen=1，w_wdata[49:45]=0。 | 下一拍 reg_OPTYPE1=0。 | C014 组级 |
| I13-19 | 性能事件写零时更新 OPTYPE2 | w_wen=1，w_wdata[54:50]=0。 | 下一拍 reg_OPTYPE2=0。 | C014 组级 |
| P1-03 | PMP 第 15 项切换到 NAPOT 时更新掩码 | wen_reg_last_REG_10=1，wen_reg_last_REG_43=0，pmpMapping_cfgMerged_1[63]=0，cfgMerged_1_cfgVec_7_a[1]=1。 | 下一拍 pmpMapping_mask_15 对应 4 KiB 区间的低 12 位掩码。 | C022 组级 |
| P1-04 | PMA 高组未锁定时更新读权限 | wen_reg_last_REG_47=1，pmaMapping_cfgMerged_3[7]=0。 | 下一拍 pmaMapping_cfgMerged_3[0] 等于 wdata_reg[0]。 | C022 组级 |
| P1-05 | PMP 暂写结束后恢复原映射 | PMP 的恢复配置已生效，原地址逐项写回并完成最后一次 CSR 分发（对应 wen_reg_last_REG 有效）。 | 写流水结束后 pmpMapping 的 cfgMerged 与 addr 应还原到暂写前对应表的快照。 | C022 组级，快照值待逐项采样 |
| P1-06 | PMA 暂写结束后恢复原映射 | PMA 的恢复配置已生效，原地址逐项写回并完成最后一次 CSR 分发（对应 wen_reg_last_REG 有效）。 | 写流水结束后 pmaMapping 的 cfgMerged 与 addr 应还原到暂写前对应表的快照。 | C022 组级，快照值待逐项采样 |

### 2.14 L3　向量异常候选的恢复验收

标量环境下 LqExceptionBuffer 的候选 3、4 和 StoreExceptionBuffer 的候选 4、5 缺少向量输入。每个模块临时排除 45 个 Block 共 89 项。下列为恢复后需要定向检查的选择行为。只让列出的候选有效，所有候选已通过异常筛选和 redirect 过滤，reqValid 表示有效驻留项。

| 编号 | 具体测试点 | condition | checkpoint | 覆盖用例与证据 |
|---|---|---|---|---|
| L3-08 | LqExceptionBuffer 仅向量口 3 有效时选中该口 | 本拍 s2_enqueue_3=1，reqValid=0，其余候选为 0。 | 下一拍 req_uop_robIdx 等于 s2_req_3_uop_robIdx。 | 临时排除，暂无用例 |
| L3-09 | LqExceptionBuffer 仅向量口 4 有效时选中该口 | 本拍 s2_enqueue_4=1，reqValid=0，其余候选为 0。 | 下一拍 req_uop_robIdx 等于 s2_req_4_uop_robIdx。 | 临时排除，暂无用例 |
| L3-10 | LqExceptionBuffer 双向量候选中口 3 的 ROB 更老时胜出 | s2_enqueue_3=s2_enqueue_4=1，reqValid=0，两个 ROB 同 flag，口 3 的 value 更小。 | 下一拍 req_uop_robIdx 指向口 3。 | 临时排除，暂无用例 |
| L3-11 | LqExceptionBuffer 双向量候选中口 4 的 ROB 更老时胜出 | s2_enqueue_3=s2_enqueue_4=1，reqValid=0，两个 ROB 同 flag，口 4 的 value 更小。 | 下一拍 req_uop_robIdx 指向口 4。 | 临时排除，暂无用例 |
| L3-12 | LqExceptionBuffer 同 ROB 双向量候选中口 3 的微操作更早时胜出 | s2_enqueue_3=s2_enqueue_4=1，reqValid=0，ROB 完全相同，口 3 的 uopIdx 更小。 | 下一拍检查保存的异常地址来自口 3，用不同地址区分两片。 | 临时排除，暂无用例 |
| L3-13 | LqExceptionBuffer 同 ROB 双向量候选中口 4 的微操作更早时胜出 | s2_enqueue_3=s2_enqueue_4=1，reqValid=0，ROB 完全相同，口 4 的 uopIdx 更小。 | 下一拍检查保存的异常地址来自口 4，用不同地址区分两片。 | 临时排除，暂无用例 |
| L3-14 | StoreExceptionBuffer 仅向量口 4 有效时选中该口 | 本拍 s2_valid_4=1，reqValid=0，其余候选为 0。 | 下一拍 req_uop_robIdx 等于 s2_req_4_uop_robIdx。 | 临时排除，暂无用例 |
| L3-15 | StoreExceptionBuffer 仅向量口 5 有效时选中该口 | 本拍 s2_valid_5=1，reqValid=0，其余候选为 0。 | 下一拍 req_uop_robIdx 等于 s2_req_5_uop_robIdx。 | 临时排除，暂无用例 |
| L3-16 | StoreExceptionBuffer 双向量候选中口 4 的 ROB 更老时胜出 | s2_valid_4=s2_valid_5=1，reqValid=0，两个 ROB 同 flag，口 4 的 value 更小。 | 下一拍 req_uop_robIdx 指向口 4。 | 临时排除，暂无用例 |
| L3-17 | StoreExceptionBuffer 双向量候选中口 5 的 ROB 更老时胜出 | s2_valid_4=s2_valid_5=1，reqValid=0，两个 ROB 同 flag，口 5 的 value 更小。 | 下一拍 req_uop_robIdx 指向口 5。 | 临时排除，暂无用例 |
| L3-18 | StoreExceptionBuffer 同 ROB 双向量候选中口 4 的微操作更早时胜出 | s2_valid_4=s2_valid_5=1，reqValid=0，ROB 完全相同，口 4 的 uopIdx 更小。 | 下一拍检查保存的异常地址来自口 4，用不同地址区分两片。 | 临时排除，暂无用例 |
| L3-19 | StoreExceptionBuffer 同 ROB 双向量候选中口 5 的微操作更早时胜出 | s2_valid_4=s2_valid_5=1，reqValid=0，ROB 完全相同，口 5 的 uopIdx 更小。 | 下一拍检查保存的异常地址来自口 5，用不同地址区分两片。 | 临时排除，暂无用例 |

## 3. 排除依据与复核条件

当前 30 项在合法 V2 标量接线和时序下不可达。下表给出重新审查这些结论的反例条件，覆盖用例栏列出可观察邻近行为的对照。RTL 或输入协议变化时重新验证前提。

| 具体测试点 | condition | checkpoint | 覆盖用例与状态 |
|---|---|---|---|
| L3 队首 MMIO 异常参与仲裁时无法保有更老异常 | StoreExceptionBuffer 的 s2_valid_6=1，MMIO 已到 ROB 头。 | 同拍不存在 reqValid=1 且 ROB 更老的驻留项。更老异常先处理会冲刷该年轻请求。 | C027、C028 对照，536、570 排除 2 项 |
| T3 Load 低口共享清除时被最高口遮蔽 | 四口都是合法非取指命令，清除条件相同，_readResult_T_134=1。 | 同拍仅最高优先级 VPN 清零分支可选中。 | C090、C096 对照 |
| T3 Load 匹配回复由最高口处理 | need_gpa=1，等待阶段和 VPN 匹配，清除无效。_readResult_T_37、78、119、160 同值，新建要求 need_gpa=0。 | 同拍低口回复写使能无法胜出。页级选择还受口 3 的 fromHwPrefetch=1 限制，口 3 无法新建。 | C090、C092 对照，与上一行及口 3 新建合计 18 项 |
| T3 Store 两口同步清除时高口优先 | 两口清除条件相同，_readResult_T_52=1。 | 口 1 已选清零，口 0 的清零分支无法选中。 | C053、C054 对照，1941 已命中，保留计分 |
| T3 Store 匹配回复被高口接收 | need_gpa=1，未清除，_readResult_T_37=_readResult_T_78=1。 | 本拍口 0 回复保存分支无法选中。 | C059、C060 对照，仅回复保存分支排除 4 项 |
| T3 预取口无法新建 GPA | SMS 和顶层 L2 的合法预取均置 fromHwPrefetch=1，新建要求该位为 0。 | 复位后 need_gpa 保持 0，两个新建入口无法保存 VPN。 | C106、C108 对照，1484、1488 排除 |
| T3 预取补取计数无法增长 | 复位后始终无 GPA 所有者（need_gpa=0）。 | 本拍计数自增使能为 0。 | C106 对照，1720 排除 |
| T3 预取同步清除时口 0 被遮蔽 | 多命中使两口同拍清除（_readResult_T_52=1）。 | 1482 优先命中，1486 无法选中。 | C106 对照，1486 排除 |
| L6 CBO 队首阻止普通 MMIO 发请求 | StoreQueue 的 deqCanDoCbo=1，mmioState=1。 | io_uncache_req_valid_0 被门控，mmioDoReq=0。 | C110 对照，53040 排除 |
| L6 CBO 等待期间不存在滞留的普通 MMIO 回复 | deqCanDoCbo=1，mmioState=2，CMO 应答未选中。前笔普通 MMIO 已收到回复并写回才让出队首。 | 此时不能再次收到前笔非 NC Uncache 应答。 | C110 对照，53044 排除 |

T3 的 18 项位于 TLBNonBlock.sv 的 3712、3718、3722、3731、3741、3751、4151、4153、4154、4157、4165、4168、4175、4178、4184、4187、4193、4196 行。Store 的 4 项位于 TLBNonBlock_1.sv 的 1948、2173、2181、2184 行。两侧页级选择分别枚举 64、32 组输入。此前已排除的 126 项包括 L3 向量专用锁存 40、L5 向量提交反馈 65、I07 向量 Segment 3、S04 合法响应下 miss 与 replay 相等导致互斥的 17 项，以及 S09 状态 1 与 3 互斥的 1 项。

[Makefile 配置](../../../mem_ut/ver/ut/memblock/cfg/extern_cfg.mk) 加载[原范围](../../../mem_ut/ver/ut/memblock/cfg/vcs_mk/line_baseline.elfile)、[不可达 26 个 Block](../../../mem_ut/ver/ut/memblock/cfg/vcs_mk/line_unreachable.elfile)和[向量 90 个 Block](../../../mem_ut/ver/ut/memblock/cfg/vcs_mk/line_vector.elfile)。line_exclude_vector=0 只恢复本轮向量依赖的 178 项。[逐块证据](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d4_zero.hQVI6L/../l3_exclusion_audit.ufuMae/block_audit.csv)

## 4. 覆盖用例索引

C001–C110 依照[真实 DUT 用例清单](../../seq/memblock_line_closure_real_dut_testcases_20261211.csv)的记录顺序。所有入口的 tc 均为 basicTest，表中给出 ts 和 cfg 或配置摘要，花括号表示多个入口。seed 范围共用左端前缀。各批增量使用当时的比较基线，存在交集。重复 seed 需同时匹配 ts、cfg 和批次。C037 以[最终结果](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/d6_pressure.FlaOhw/results/results.tsv)更新运行状态，C044 用实际首错 seed 补足空白。

| 编号 | 场景 | testcase_name | ts | 配置摘要 | 实际 seed | 当批结果 |
|---|---|---|---|---|---|---|
| C001 | B1/B2 | `cov_sbuffer_dual_store` | `memblock_dispatch_real_smoke_vseq` | cov_sbuffer_dual_store | 261211101（4000项） 261211112（256项） | PASS，周期排空。独立+990/+224 |
| C002 | L1/L2 | `cov_lsq_replay_stdep` | `memblock_dispatch_real_smoke_vseq` | cov_lsq_replay_stdep | 261211121（384项） 261211137（128项） | 受阻，terminal 后仍等待 flushSb empty。无 PASS |
| C003 | D5（兼看 D6） | `cov_dcache_probe_batch` | `memblock_dispatch_real_smoke_vseq` | cov_dcache_probe_batch | 261211122 | PASS，384项。独立+241，D5/D6目标+0 |
| C004 | S02 | `cov_dcache_mshr_hint_mlp` | `memblock_dispatch_real_smoke_vseq` | cov_dcache_mshr_hint_mlp | 261211139 | 128 笔变体 PASS，增量 0，后续见 G01 |
| C005 | U3 | `cov_uncache_d_denied` | `memblock_dispatch_real_smoke_vseq` | cov_uncache_d_denied | 261211205 261211206 | 2/2 PASS。独立+0 |
| C006 | U3 | `cov_uncache_d_corrupt` | `memblock_dispatch_real_smoke_vseq` | cov_uncache_d_corrupt | 261211207 261211208 | 2/2 PASS。独立+0 |
| C007 | B3 | `cov_sbuffer_revisit_inflight` | `memblock_dispatch_real_smoke_vseq` | cov_sbuffer_revisit_inflight | 261211209（原参数，W38） 261211210（原参数，同报错待复核） 261211124（现配置） | 旧配置 2 FAIL。现配置参数 384 项 PASS，独立+239 |
| C008 | D6 | `cov_dcache_release_queue_pressure` | `memblock_dispatch_real_smoke_vseq` | cov_dcache_release_queue_pressure | 261211125 | PASS，384项。独立+304，D6目标+0 |
| C009 | T1/T5/H1/H2/H3/I01 | `cov_dtlb_hwpf_stream_same_pc_index` | `memblock_dtlb_hwpf_training_vseq` | cov_dtlb_hwpf_stream_same_pc_index | 261211135 261211141（正式cfg） 261211142（PF） 261211143（level=1） 261211151（2048项） 261211152（2048项/PF） 261211153（2048项/混合页级） | 等效运行参数 PASS。独立新增 389 项。原 VDB 使用既有训练 cfg 名和 plusarg 覆盖。 正式 cfg 名复跑 PASS。PF/level=1 变体均 PASS。 扩大训练窗口的 3 个变体均 PASS。双方并集合计补齐 T1。 |
| C010 | T1/T5/H1/H2/H3/I01 | `cov_dtlb_hwpf_sms_same_pc_index` | `memblock_dtlb_sms_training_vseq` | cov_dtlb_hwpf_sms_same_pc_index | 261211136 261211144（正式cfg） 261211145（PF） 261211146（level=1） 261211154（2048项） 261211155（2048项/PF） 261211156（2048项/混合页级） | 等效运行参数 PASS。独立新增 804 项。原 VDB 使用既有训练 cfg 名和 plusarg 覆盖。 正式 cfg 名复跑 PASS。PF/level=1 变体均 PASS。 扩大训练窗口的 3 个变体均 PASS。双方并集合计补齐 T1。 |
| C011 | L1 | `cov_lsq_addr_wait_directed` | `memblock_lsq_addr_wait_line_vseq` | cov_lsq_addr_wait_directed | 261211161 261211162 | 2/2 PASS。L1 +3 |
| C012 | L1 | `cov_lsq_replay_cacheable` | `memblock_dispatch_real_smoke_vseq` | cov_sbuffer_dual_store | 261211163 261211164 | 261211164 PASS、L1 +323。261211163 等待排空后 ABORTED |
| C013 | L3 | `cov_lsq_fault_load_only_rob_wrap` | `memblock_dispatch_real_smoke_vseq` | cov_sbuffer_dual_store | 261211165 | PASS、L3 +0 |
| C014 | I13 | `cov_csr_perf_event_line` | `memblock_csr_perf_event_line_vseq` | cov_lsq_addr_wait_directed | 261211166 | PASS、I13 +247，缺口归零 |
| C015 | L1 | `cov_lsq_high_replay` | `memblock_dispatch_real_smoke_vseq` | cov_sbuffer_dual_store | 261211167 261211168 261211169 | 261211169 PASS、L1 +503。261211167/168 等待排空后 ABORTED |
| C016 | D4/I10 | `cov_dcache_ctrl_read` | `memblock_dispatch_real_smoke_vseq` | cov_sbuffer_dual_store | 261211170 | 诊断 FAIL，RM 等待外部 D 账本。覆盖不合入 |
| C017 | L2 | `cov_lsq_std_pressure` | `memblock_dispatch_real_smoke_vseq` | cov_sbuffer_dual_store | 261211171 261211172 | 261211172 PASS、净增 0。261211171 等待排空后 ABORTED |
| C018 | T3/I03 | `cov_guest_translation_gpf` | `memblock_csr_random_config_vseq` | tc_memblock_csr_random_config | 261211174 261211175 | 2/2 PASS。T3 +12、I03 +4 |
| C019 | L2 | `cov_lsq_data_wait_directed` | `memblock_lsq_data_wait_line_vseq` | cov_lsq_addr_wait_directed | 261211173 | PASS。L2 +14 |
| C020 | B1/B3 | `cov_sbuffer_slots` | `memblock_dispatch_real_smoke_vseq` | cov_sbuffer_dual_store / cov_sbuffer_revisit_inflight | 261212301–306 | 6/6 PASS。B1 +135、B3 +1，闭合 |
| C021 | U1/U2/U3 | `cov_nc_outstanding_slots` | `memblock_nc_outstanding_line_vseq` | cov_uncache_d_denied + 运行参数 | 261212307–309 261212320–323 | 7/7 PASS。U1/U2/U3 全闭合 |
| C022 | P1 | `cov_pma_pmp_table_write` | `memblock_pma_pmp_line_vseq` | tc_dispatch_real_smoke | 261212311 261212312 | 2/2 PASS。P1 +97，闭合 |
| C023 | L1/L2 | `cov_lsq_replay_slots` | `memblock_lsq_addr_wait_line_vseq / memblock_lsq_data_wait_line_vseq` | cov_lsq_addr_wait_directed + 运行参数 | 261212003–010 261212020–028 261212040–045 261212046–048 | 专项 PASS。本轮 L1 +88/剩 304，L2 +94/剩 202 |
| C024 | L1/L2 | `cov_lsq_replay_adjacent_masks` | `memblock_lsq_adjacent_mask_line_vseq` | cov_lsq_addr_wait_directed + 运行参数 | 261212051–053 | 3/3 PASS。L2 +2 |
| C025 | L1/L2 | `cov_lsq_replay_full_sweep` | `memblock_lsq_replay_slot_sweep_{101;111;011;001}_vseq` | cov_lsq_addr_wait_directed + 运行参数 | 261212060–067 261212075–089 | 23/23 PASS。Replay +493/剩11 |
| C026 | L1/L2 | `cov_lsq_replay_wrap_slots` | `memblock_lsq_replay_slot_sweep_{101;011}_vseq` | cov_lsq_addr_wait_directed + 运行参数 | 261212090–093 | 4/4 PASS。Replay +11/闭合 |
| C027 | L3 | `cov_sq_fault_older_replaces` | `memblock_sq_exception_line_vseq` | cov_sq_exception_line | 261212340 261212341 | 2/2 PASS。L3 +10，后续仲裁仍开放 |
| C028 | L3 | `cov_sq_fault_simultaneous` | `memblock_sq_exception_overlap_line_vseq` | cov_sq_exception_line + MAIN_TRANS_NUM=2/3 | 261212350–369 | 20/20 PASS，SQ 本批 16 项，另有 2 项不可达 |
| C029 | I11 | `cov_i11_frontend_icache` | `memblock_frontend_bridge_line_vseq` | default | 261212511 261212512 | 2/2 PASS。I11 ICache +50 |
| C030 | I11 | `cov_i11_frontend_icachectrl` | `memblock_frontend_bridge_line_vseq` | default | 261212511 261212512 | 2/2 PASS。I11 ICacheCtrl +44 |
| C031 | I11 | `cov_i11_frontend_instr_uncache` | `memblock_frontend_bridge_line_vseq` | default | 261212511 261212512 | 2/2 PASS。I11 InstrUncache +44 |
| C032 | L3 | `cov_lq_fault_simultaneous` | `memblock_lq_exception_{empty;keep;replace}_line_vseq` | cov_lq_exception_line + 固定请求数与ROB起点 | 261212430 261212432 261212446 261212470 261212471（波形确认） | 35/35 PASS，所列 5 个波形样本的独立并集 18/18 |
| C033 | S05 | `cov_casq_paired_std1_sta0` | `memblock_dispatch_real_smoke_vseq` | tc_dispatch_real_casq_check_store + 运行参数 | 261212551 261212555 | 2/2 PASS。600/604 |
| C034 | S05 | `cov_casq_paired_std1_sta1` | `memblock_dispatch_real_smoke_vseq` | tc_dispatch_real_casq_check_store + 运行参数 | 261212552 261212556 | 2/2 PASS。608/612 |
| C035 | S05 | `cov_casq_paired_std1_default` | `memblock_dispatch_real_smoke_vseq` | tc_dispatch_real_casq_check_store + 运行参数 | 261212553 | 1/1 PASS。目标 0/4 |
| C036 | S05 | `cov_casq_paired_std1_no_prefill` | `memblock_dispatch_real_smoke_vseq` | tc_dispatch_real_casq_check_store + 运行参数 | 261212554 | 1/1 PASS。608/612 |
| C037 | D6 | `cov_dcache_release_queue_deep` | `memblock_dispatch_real_smoke_vseq` | cov_dcache_release_queue_deep | 261212501–503 | 3/3 PASS，高槽闭环证据见 C038 |
| C038 | D6 | `cov_dcache_release_queue_fixed_sets` | `memblock_dcache_release_queue_line_vseq` | cov_dcache_release_queue_deep + 运行参数 | 261212511–513 | 3/3 PASS。D6 新增 38/38，两槽均 48/48 |
| C039 | D4/I10 | `cov_dcachectrl_line` | `memblock_dcachectrl_line_vseq` | cov_dcachectrl_line | 261212522 261212523 | 2/2 PASS，D4 首批 22 项，I10 新增 44 项 |
| C040 | D5 | `cov_dcache_probe_queue_line` | `memblock_dcache_probe_queue_line_vseq` | cov_dcache_probe_queue_line | 261212531 | PASS，D5 新增 22 项 |
| C041 | T5/H3 | `cov_dtlb_hwpf_sms_long_latency_line` | `memblock_dispatch_real_smoke_vseq` | cov_dtlb_hwpf_sms_same_pc_index + L2TLB 长延迟 64 拍 | 261214611 261214612 | 2026-12-14 2/2 PASS。两组并集 T5 +18 H3 +3 |
| C042 | T5/H3 | `cov_dtlb_hwpf_stream_long_latency_line` | `memblock_dispatch_real_smoke_vseq` | cov_dtlb_hwpf_stream_same_pc_index + L2TLB 长延迟 64 拍 | 261214613 261214614 | 2026-12-14 2/2 PASS。两组并集 T5 +18 H3 +3 |
| C043 | D3 | `cov_dcache_mshr_equal_width_reuse_line` | `memblock_dispatch_real_smoke_vseq` | cov_dcache_mshr_hint_mlp + 等宽 LD/SD | 261214601 261214603 261214604 | 2026-12-14 3 PASS，261214602 排空中止，覆盖 +0 |
| C044 | T3 | `cov_guest_gpf_long_delay_line` | `memblock_csr_random_config_vseq` | tc_memblock_csr_random_config + Guest Sv39/Sv39x4 + GPF 与回包延迟对照 | 261214624 | 261214624 FAIL，其余 3 个联停，合法权限对照见 C053、C054 |
| C045 | T5/H3/D8 | `cov_dtlb_hwpf_sms_wide_96_line` | `memblock_dtlb_sms_training_vseq` | cov_dtlb_hwpf_sms_same_pc_index + 1 MiB + 96 拍 | 261214631 | 2026-12-14 PASS，四组并集 +14 |
| C046 | T5/H3/D8 | `cov_dtlb_hwpf_sms_wide_160_line` | `memblock_dtlb_sms_training_vseq` | cov_dtlb_hwpf_sms_same_pc_index + 1 MiB + 160 拍 | 261214632 | 2026-12-14 PASS，四组并集 +14 |
| C047 | T5/H3/D8 | `cov_dtlb_hwpf_stream_wide_96_line` | `memblock_dtlb_hwpf_training_vseq` | cov_dtlb_hwpf_stream_same_pc_index + 1 MiB + 96 拍 | 261214633 | 2026-12-14 PASS，四组并集 +14 |
| C048 | T5/H3/D8 | `cov_dtlb_hwpf_stream_wide_160_line` | `memblock_dtlb_hwpf_training_vseq` | cov_dtlb_hwpf_stream_same_pc_index + 1 MiB + 160 拍 | 261214634 | 2026-12-14 PASS，四组并集 +14 |
| C049 | T5/H3 | `cov_dtlb_hwpf_sms_pressure_256_line` | `memblock_dtlb_sms_training_vseq` | cov_dtlb_hwpf_sms_same_pc_index + 1 MiB + 256 拍 + 4096 项 | 261214641 | 2026-12-14 PASS。目标 Line +0 |
| C050 | T5/H3 | `cov_dtlb_hwpf_sms_pressure_512_line` | `memblock_dtlb_sms_training_vseq` | cov_dtlb_hwpf_sms_same_pc_index + 1 MiB + 512 拍 + 4096 项 | 261214642 | 2026-12-14 PASS。H3 +1 |
| C051 | T5/H3 | `cov_dtlb_hwpf_stream_pressure_256_line` | `memblock_dtlb_hwpf_training_vseq` | cov_dtlb_hwpf_stream_same_pc_index + 1 MiB + 256 拍 + 4096 项 | 261214643 | 2026-12-14 PASS。目标 Line +0 |
| C052 | T5/H3 | `cov_dtlb_hwpf_stream_pressure_512_line` | `memblock_dtlb_hwpf_training_vseq` | cov_dtlb_hwpf_stream_same_pc_index + 1 MiB + 512 拍 + 4096 项 | 261214644 | 2026-12-14 PASS。H3 +1 |
| C053 | T3 | `cov_guest_gpf_legal_line` | `memblock_csr_random_config_vseq` | tc_memblock_csr_random_config + VU Sv39/Sv39x4 + 固定合法 S1 + GPF 权重30 | 261215311 261215312 | 2026-12-15 2/2 PASS 两组共新增17 |
| C054 | T3 | `cov_guest_gpf_legal_long_line` | `memblock_csr_random_config_vseq` | 同固定合法 S1 配置 + L2TLB 延迟32拍 | 261215313 261215314 | 2026-12-15 2/2 PASS 两组共新增17 |
| C055 | D4/D8 | `cov_dcachectrl_zero_line` | `memblock_dcachectrl_line_vseq` | cov_dcachectrl_line + VA基址90000000 + VA和PA范围48000000 + 11笔 | 261215401 261215402 | 2026-12-15 2/2 PASS D4 69/69 D8 +1 |
| C056 | D4 | `cov_dcachectrl_readback_control` | `memblock_dcachectrl_line_vseq` | cov_dcachectrl_line | 261215403 | 2026-12-15 PASS 对照 |
| C057 | D4 | `cov_dcachectrl_cacheable_control` | `memblock_dispatch_real_smoke_vseq` | tc_dispatch_real_smoke + 24笔 | 261215404 | 2026-12-15 PASS 对照 |
| C058 | D4 | `cov_dcachectrl_denied_control` | `memblock_sq_exception_line_vseq` | cov_sq_exception_line | 261215405 | 2026-12-15 PASS 对照 |
| C059 | T3 | `cov_guest_gpf_store_dual_line` | `memblock_csr_random_config_vseq` | tc_memblock_csr_random_config + VU 合法 S1 + Store + 非阻塞发射 | 261215321 261215322 | 2026-12-15 2/2 PASS 并发两组共新增1 |
| C060 | T3 | `cov_guest_gpf_reuse_line` | `memblock_csr_random_config_vseq` | tc_memblock_csr_random_config + VU 合法 S1 + Load地址复用 + 延迟32拍 | 261215323 261215324 | 2026-12-15 2/2 PASS 并发两组共新增1 |
| C061 | D3 | `cov_dcache_store_merge_pilot` | `memblock_dcache_store_merge_line_vseq` | cov_dcache_probe_queue_line + d3pilot.json | 261215501 | 2026-12-15 501 超时，排空时序未收敛 |
| C062 | D3 | `cov_dcache_store_merge_cal` | `memblock_dcache_store_merge_line_vseq` | cov_dcache_probe_queue_line + d3cal.json | 261215502 | 2026-12-15 502 PASS +0 |
| C063 | D3 | `cov_dcache_store_merge_early` | `memblock_dcache_store_merge_line_vseq` | cov_dcache_probe_queue_line + d3test.json | 261215503–511 | 2026-12-15 503–511 全 PASS +0 |
| C064 | D3 | `cov_dcache_store_merge_scan` | `memblock_dcache_store_merge_line_vseq` | cov_dcache_probe_queue_line + scanA.json | 261216001–054 | 2026-12-15 54/54 PASS +90 |
| C065 | T5/I01 | `cov_l2_query_contiguous` | `memblock_l2_query_line_vseq` | cov_dcache_probe_queue_line + t5pilot0.json | 261215601 | 2026-12-15 601 首页复查 miss，驻留假设失败 |
| C066 | T5/I01 | `cov_l2_query_spaced` | `memblock_l2_query_line_vseq` | cov_dcache_probe_queue_line + queryfix.json | 261215603 | 2026-12-15 603 PASS，三例并集 +44 |
| C067 | T5/I01 | `cov_l2_query_recheck` | `memblock_l2_query_line_vseq` | cov_dcache_probe_queue_line + querycheck.json | 261215601 261215602 | 2026-12-15 601/602 PASS，三例并集 +44 |
| C068 | S06 | `cov_split_ld_second_page` | `memblock_dispatch_real_smoke_vseq` | cov_load_misalign_second_page_fault + s06page.json | 261215801 261215802 261215803 261215804 | 2026-12-15 4/4 PASS +1 |
| C069 | S06 | `cov_split_ld_self_redirect` | `memblock_load_split_redirect_vseq` | cov_load_misalign_fault_flush + split.json | 261215841 | 2026-12-15 841 PASS +2 |
| C070 | S08/S09 | `cov_split_store_page` | `memblock_dispatch_real_smoke_vseq` | cov_store_misalign_second_page_replay + s08one.json | 261215811 261215812 | 811 复现 W38，812 rc=125，813–818 联停。811 波形复跑见 C071 |
| C071 | S08/S09 | `cov_split_store_repro` | `memblock_dispatch_real_smoke_vseq` | cov_store_misalign_second_page_replay + s08repro.json | 261215811 | 2026-12-15 811 W38 波形复现，辅助统计 |
| C072 | S08/S09 | `cov_split_store_io` | `memblock_dispatch_real_smoke_vseq` | cov_store_misalign_second_page_replay + s08io.json | 261215821 | 2026-12-15 821 PASS 首地址 AF +0 |
| C073 | S08/S09 | `cov_split_store_mixed` | `memblock_dispatch_real_smoke_vseq` | cov_store_misalign_second_page_replay + s08mix.json | 261215822 | 2026-12-15 822 PASS 首地址 AF +0 |
| C074 | S08/S09 | `cov_split_store_mix4` | `memblock_dispatch_real_smoke_vseq` | cov_store_misalign_second_page_replay + s08mix4.json | 261215823 261215824 261215825 | 823、825 复现 W38，仅 823 计入，824 PASS 增量 0，826 联停 |
| C075 | L6 | `cov_cbo_clean_pbmt_mix` | `memblock_dispatch_real_cbo_directed_vseq` | tc_dispatch_real_cbo_clean + l6cbo.json | 261215831 261215832 261215833 261215834 | 2026-12-15 4/4 PASS +0 |
| C076 | D8 | `cov_d8train_stream1` | `memblock_dtlb_hwpf_training_vseq` | cov_dtlb_hwpf_stream_same_pc_index + d8train.json | 261215701 | 2026-12-15 PASS +0 |
| C077 | D8 | `cov_d8train_stream4` | `memblock_dtlb_hwpf_training_vseq` | cov_dtlb_hwpf_stream_same_pc_index + d8train.json | 261215702 | 2026-12-15 PASS +0 |
| C078 | D8 | `cov_d8train_sms4` | `memblock_dtlb_sms_training_vseq` | cov_dtlb_hwpf_sms_same_pc_index + d8train.json | 261215703 | 2026-12-15 PASS +0 |
| C079 | D8 | `cov_d8legal_stream1` | `memblock_dtlb_hwpf_training_vseq` | cov_dtlb_hwpf_stream_same_pc_index + d8legal.json | 261215711 | 2026-12-15 PASS 三例并集 +2 |
| C080 | D8 | `cov_d8legal_stream4` | `memblock_dtlb_hwpf_training_vseq` | cov_dtlb_hwpf_stream_same_pc_index + d8legal.json | 261215712 | 2026-12-15 PASS 三例并集 +2 |
| C081 | D8 | `cov_d8legal_sms4` | `memblock_dtlb_sms_training_vseq` | cov_dtlb_hwpf_sms_same_pc_index + d8legal.json | 261215713 | 2026-12-15 PASS 三例并集 +2 |
| C082 | D8 | `cov_stream_32k_line` | `memblock_dtlb_hwpf_training_vseq` | cov_dtlb_hwpf_stream_same_pc_index + d8long.json | 261215721 | 2026-12-15 721 PASS +0 |
| C083 | D8 | `cov_swpf_0_line` | `memblock_dispatch_real_mmu_sv39_pbmt0_non_nc_vseq` | cov_dtlb_hwpf_stream_same_pc_index + swpf.json | 261215731 | 2026-12-15 PASS +0 |
| C084 | D8 | `cov_swpf_1_line` | `memblock_dispatch_real_mmu_sv39_pbmt0_non_nc_vseq` | cov_dtlb_hwpf_stream_same_pc_index + swpf.json | 261215732 | 2026-12-15 PASS +0 |
| C085 | D8 | `cov_prefetch_window_line` | `memblock_prefetch_window_line_vseq` | cov_dtlb_hwpf_stream_same_pc_index + window.json | 261215741 | 2026-12-15 741 PASS +2 |
| C086 | D8 | `cov_prefetch_window_single_lane` | `memblock_prefetch_window_line_vseq` | cov_dtlb_hwpf_stream_same_pc_index + windowB.json | 261215742 | 2026-12-15 742 PASS 峰值 85 增量 0 |
| C087 | D8 | `cov_prefetch_late_line` | `memblock_prefetch_late_line_vseq` | cov_dtlb_hwpf_stream_same_pc_index + late.json | 261215743 | 2026-12-15 743 PASS 两个窗口 644 和 294 新增 2 |
| C088 | S03 | `cov_atomic_replacement_line` | `memblock_atomic_replacement_line_vseq` | cov_dcache_probe_queue_line + repl_atomic.json | 261215851 | 2026-12-15 851 PASS 重试 101 次 新增 2 |
| C089 | D9 | `cov_lr_replacement_line` | `memblock_lr_replacement_line_vseq` | cov_dcache_probe_queue_line + repl_lr.json | 261215852 | 2026-12-15 852 PASS 新增 1 |
| C090 | T3 | `cov_gpa_line_natural_redirect` | `memblock_gpa_redirect_vseq` | tc_memblock_csr_random_config + VU Sv39/Sv39x4 + GPF=100 + L2TLB 32 cycles | 261215861 | 2026-12-15 861 PASS。专项自提交 redirect accepted=0。自然异常冲刷覆盖 T3 +4 |
| C091 | T3 | `cov_gpa_page_csr_control` | `memblock_csr_random_config_vseq` | tc_memblock_csr_random_config + MAIN_VADDR_RANGE=1000，仅限制 VA 范围 | 261215862 | 2026-12-15 862 修正配置后 PASS。Line 增量 0 |
| C092 | T3 | `cov_gpa_stride_line` | `memblock_gpa_redirect_vseq` | tc_memblock_csr_random_config + 同页步长 LD + GPF=100 + L2TLB 32 cycles | 261215863 | 2026-12-15 863 PASS。四行与 861 重叠。端口3命令为 0 |
| C093 | I02 | `cov_tlb_stage_replay_line` | `memblock_tlb_replay_stage_vseq` | tc_memblock_csr_random_config + HS Sv39 / HLV.D G-stage + 同 VPN + 32 拍 | 261215871 | 2026-12-15 871 首轮 4 拍配置启动前失败。32 拍修正后 PASS，replay 位全 0，Line 增量 0 |
| C094 | I02 | `cov_tlb_stage_replay_latency_line` | `memblock_tlb_replay_stage_vseq` | HS Sv39 + HLV.D G-stage + 同 VPN + 128 笔 + 256 拍 | 261215872 | 2026-12-15 872 PASS。4 个 PTW 回复周期无 Load PTW 请求，replay 位全 0，增量 0 |
| C095 | I02 | `cov_tlb_stage_replay_pressure_line` | `memblock_tlb_replay_stage_vseq` | HS Sv39 + HLV.D G-stage + 同 VPN + 512 笔 + 256 拍 | 261215873 | 2026-12-15 873 PASS。4 个 PTW 回复周期无 Load PTW 请求，replay 位全 0，增量 0 |
| C096 | T3 | `cov_gpa_nonblocking_line` | `memblock_gpa_redirect_vseq` | tc_memblock_csr_random_config + VU Sv39/Sv39x4 + GPF=100 + 32 拍 + 非阻塞发射 | 261215874 | 2026-12-15 PASS，四口同时清除 63 次，增量 0 |
| C097 | I02 | `cov_tlb_stage_replay_5c_line` | `memblock_tlb_replay_stage_vseq` | tc_memblock_csr_random_config + HS Sv39 + HLV.D G-stage + L2TLB 5 拍 | 261215881 | 2026-12-15 PASS，回包时三口请求均无效 |
| C098 | I02 | `cov_tlb_stage_replay_7c_line` | `memblock_tlb_replay_stage_vseq` | tc_memblock_csr_random_config + HS Sv39 + HLV.D G-stage + L2TLB 7 拍 | 261215882 | 2026-12-15 PASS，回包时三口请求均无效 |
| C099 | I02 | `cov_tlb_stage_replay_9c_line` | `memblock_tlb_replay_stage_vseq` | tc_memblock_csr_random_config + HS Sv39 + HLV.D G-stage + L2TLB 9 拍 | 261215883 | 2026-12-15 PASS，回包时三口请求均无效 |
| C100 | I02 | `cov_tlb_stage_replay_15c_line` | `memblock_tlb_replay_stage_vseq` | tc_memblock_csr_random_config + HS Sv39 + HLV.D G-stage + L2TLB 15 拍 | 261215884 | 2026-12-15 PASS，回包时三口请求均无效 |
| C101 | I02 | `cov_tlb_stage_replay_19c_line` | `memblock_tlb_replay_stage_vseq` | tc_memblock_csr_random_config + HS Sv39 + HLV.D G-stage + L2TLB 19 拍 | 261215885 | 2026-12-15 PASS，回包时三口请求均无效 |
| C102 | I02 | `cov_tlb_stage_replay_21c_line` | `memblock_tlb_replay_stage_vseq` | tc_memblock_csr_random_config + HS Sv39 + HLV.D G-stage + L2TLB 21 拍 | 261215886 | 2026-12-15 PASS，端口 0 重叠，独立差分新增 3 项 |
| C103 | T2 | `cov_t2_ld_large_page_line` | `memblock_dispatch_real_smoke_vseq` | tc_dispatch_real_mmu_sv39_smoke + 2 MiB + S1 level 1 + 32 拍 + 非阻塞 LD | 261215891 | 2026-12-15 CSR 两次配置检查失败，原 seed 静态 Sv39 PASS，9 个 VPN 只触发 1 次回填，增量 0 |
| C104 | T2 | `cov_sector_line_ld` | `memblock_sector_line_vseq` | cov_dcache_probe_queue_line + 10 笔 + 32 拍 | 261215913 | 2026-12-15 PASS 新增 3 项 |
| C105 | T2 | `cov_sector_line_st` | `memblock_sector_line_vseq` | cov_dcache_probe_queue_line + 10 笔 + 32 拍 | 261215913 | 2026-12-15 PASS 新增 2 项 |
| C106 | T2、T3 | `cov_sector_line_l2` | `memblock_sector_line_vseq` | cov_dcache_probe_queue_line + 10 笔 + 32 拍 | 261215913 | 2026-12-15 PASS 新增 3 项 |
| C107 | T2 | `cov_sector_training_ld_hwpf` | `memblock_sector_training_vseq` | cov_dtlb_hwpf_sms_same_pc_index + 2316 笔 + 扇区预热 | 261215916 | 2026-12-15 PASS 新增 TLBFA_1.sv 17159 |
| C108 | T2 | `cov_sector_training_sms` | `memblock_sector_training_vseq` | cov_dtlb_hwpf_sms_same_pc_index + 2316 笔 + 扇区预热 | 261215916 | 2026-12-15 PASS 新增 TLBFA_3.sv 10590 |
| C109 | L6 | `cov_lq_cancel_inflight` | `memblock_lq_cancel_line_vseq` | tc_dispatch_real_mmu_sv39_smoke + L2TLB_SEQ_EN=0 | 261215917 | 2026-12-15 PASS 新增 VirtualLoadQueue.sv 9252 |
| C110 | L6 | `cov_sq_mmio_to_cbo_wait` | `memblock_dispatch_real_cbo_directed_vseq` | tc_dispatch_real_cbo_clean + 静态 Sv39 + PBMT IO + 非阻塞 | 261215919 | 2026-12-15 PASS 新增 StoreQueue.sv 53051 |

### 4.1 其他专项入口和对照

| 编号 | 用例与入口 | 配置 | seed 与结果 |
|---|---|---|---|
| G01 | memblock_dcache_grant_forward_line_vseq | cov_dcache_mshr_hint_mlp，按 seed 末位设置 Hint 间隔 | 261212570、572–576 共 6 个 PASS，累计 S02 消除 36 项 |
| A01 | amoadd_sta0_line_control，memblock_dispatch_real_smoke_vseq | tc_dispatch_real_amoaddd_check_store，默认 STA0 | 363706809 PASS，目标增量 0 |
| A02 | amoadd_sta1_line_i05，同 A01 入口 | 同 A01，MEMBLOCK_AMO_STA_PIPE_INDEX=1 | 20505005 PASS，I05 命中 |
| A03 | casq_both_sta1，同 A01 入口 | tc_dispatch_real_casq_check_store，STA1 | 666666 PASS |
| A04 | amo_misaligned_sta1，同 A01 入口 | tc_dispatch_real_amo_misaligned_check_store，STA1 | 1472279988 PASS |

[STA 专项清单](../../seq/memblock_amo_sta_lane_real_dut_testcases_20261211.csv) · [S02 运行结果](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/s02_grant_forward.oGNaoE/results/results.tsv) · [累计差分](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/urg_current_plus_s02_s06_clean.hsxMGP/delta.log) · [早期拆分失败记录](memblock_s06_s09_line_closure_failure_analysis_20261214.md) · [W38 记录](../../buglist/rtl/v2/rtl_buglist_2026-W38_20260914.md)

### 4.2 最后四例的原始证据

| seed | 实际入口和观察对象 | 原始记录 |
|---|---|---|
| 261215913 | [扇区回包及主表](../../../mem_ut/ver/ut/memblock/seq/base_seq/memblock_sector_line_main_sequence.sv)和[L2 查询](../../../mem_ut/ver/ut/memblock/seq/virtual_sequence/memblock_sector_line_vseq.sv) | [运行日志](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/line_final.OqRHd7/261215913.log) |
| 261215916 | [六扇区训练](../../../mem_ut/ver/ut/memblock/seq/virtual_sequence/memblock_dtlb_hwpf_training_vseq.sv) | [运行日志](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/line_final.OqRHd7/261215916.log) |
| 261215917 | [单笔入队取消](../../../mem_ut/ver/ut/memblock/seq/virtual_sequence/memblock_lq_cancel_line_vseq.sv) | [运行日志](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/line_final.OqRHd7/261215917.log) |
| 261215919 | [CBO 主表](../../../mem_ut/ver/ut/memblock/seq/base_seq/memblock_main_dispatch_cbo_directed_sequence.sv) | [运行日志](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/line_final.OqRHd7/261215919.log) · [时序](/nfs/home/lixiangrui/.tmp/atomic_sta1_coverage/line_final.OqRHd7/261215919.txt) |
