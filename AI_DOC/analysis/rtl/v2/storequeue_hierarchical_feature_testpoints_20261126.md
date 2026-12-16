# V2 StoreQueue 特性分层测试点

| 项目 | 内容 |
|---|---|
| 整理日期 | 2026-11-26 |
| 目标版本 | V2，当前分支 mem_ut_uvm_v2 |
| 原始文档 | [StoreQueue 功能特性测试点追踪矩阵](storequeue_functional_feature_testpoints_20261014.md) |
| 功能说明 | [StoreQueue 功能特性](storequeue_functional_features_20261014.md) |
| 更新日期 | 2026-12-15 |
| 验证环境 | mem_ut_uvm_v2，验证仓 08e8cda5f1，cfg/rtl.f 引用 MEMBLOCK_RTL_HOME/build/rtl/filelist.f |
| 本次 DUT | 015cc225bb165353b4deab0673ba0fbfe4643587，[StoreQueue.scala](../../../../../RTL/XiangShan/src/main/scala/xiangshan/mem/lsqueue/StoreQueue.scala) 和 [StoreQueueData.scala](../../../../../RTL/XiangShan/src/main/scala/xiangshan/mem/lsqueue/StoreQueueData.scala) |
| 生成件 | StoreQueue.sv，SHA-256 为 394d808e59f8d98caf5b1d76089ccc49be5b062a92a1e5e3c25552a462bb262c |
| 本文定位 | 按功能列出 StoreQueue 的第三级测试场景、覆盖条件和预期检查 |
| 单模块 UT 复查依据 | [UT 模块测试点拆分规则](../../../project_management/flow/ut_module_testpoint_decomposition_rule.md)和[测试点文件描述规则（草稿ing）](../../../project_management/flow/testpoint_description_rule_draft_20261208.md)，本轮范围为全篇 |

**阅读方式**

一级是特性，二级是功能小类，二级下表格的每一行是具体的第三级测试点。
第三级直接给出场景。覆盖条件用于识别场景是否发生，预期检查用于核对设计行为。
正文按 StoreQueue 本模块职责分组。第 12 章汇总配置限制、接口约束和遗漏复核去向。

**术语与检查边界**

| 术语 | 本文含义 |
|---|---|
| entry / slot / flow | 队列条目 / 物理槽位 / 一条向量或拆分事务中的执行片段 |
| owner / token / generation | 事务归属 / 检查器保存的事务记录 / 同一物理位置复用前后的代次 |
| live | 当前已分配且身份仍有效，未被取消或被其他代次复用 |
| prefix | 从头部开始、遇到首个不满足条件的位置即停止的连续前缀 |
| lane / fire | 接口通道 / 一次有效握手；Valid-only 在 valid 有效沿采样，Decoupled 在 valid&&ready 时采样 |
| S1 / S2 / MAB | 地址输入阶段 / 后一拍属性补充阶段 / StoreMisalignBuffer 非对齐缓冲 |
| DataBuffer / SBuffer | SQ 读取结果缓冲 / 下游 Store 缓冲 |
| NC / MMIO / CMO | 不可缓存事务 / 内存映射 I/O / 缓存维护操作 |
| SAF / HWE / BEU | Store Access Fault / hardwareError / 总线错误上报路径 |
| T / T+1 / T+2 | T 在更新沿之前采样，T+1 为该沿更新后的可见值，T+2 再过一拍 |

## 功能覆盖率建模需要检测的信号组合

各测试点的 `condition` 描述场景发生的条件，`checkpoint` 给出预期检查。新增列描述覆盖模型需要采样的信号、取值及跨拍关系。同拍条件在同一采样拍求值，跨拍条件按通道、完整指针和事务代次配对。场景的命中和预期检查的结果分别记录。

| 缩写 | 信号来源 |
|---|---|
| `E[i]`、`S1[i]`、`S2[i]`、`D[i]`、`M[i]`、`VF[i]` | 依次为 `io.enq.req(i)`、`io.storeAddrIn(i)`、`io.storeAddrInRe(i)`、`io.storeDataIn(i)`、`io.storeMaskIn(i)`、`io.vecFeedback(i)`。表中可省略 `bits` 中间层。S2 无独立 valid，使用同通道前一拍的合法非 miss S1 和本拍 `updateAddrValid` |
| `F[i]`、`DBE[i]`、`SB[i]` | 依次为 `io.forward(i)`、`dataBuffer.io.enq(i)` 和 `io.sbuffer(i)` |
| `UC`、`ACK`、`RESP`、`CM`、`WB` | `UC=io.uncache`，`ACK=UC.idResp`，`RESP` 指 `UC.resp` 的接收事件，`CM.req/resp` 对应 `io.cmoOpReq/io.cmoOpResp`，`WB=io.mmioStout`。NC 应答按模式和合法事务归属配对。常量化的 ready 以生成件为准 |
| `Fv` | `vecExceptionFlag`，记录仍需屏蔽后续 Flow 写入的向量指令 |
| `BR`、`ER`、`flush` | 依次为 `io.brqRedirect`、`io.exceptionRedirect` 和 `io.flushSbuffer` |

正常入队、扫描和回填沿用各节的共同条件。内部状态、跨模块事件和源端事务记录按实际构建选择采样位置。构建选项和接口输入约束见第 12 章。表中的表达式使用 Scala 信号及上述缩写，建模前需核验其生成层次、有效性与采样拍。

**统一采样约束**

1. 正常输入必须属于当前 live owner；同 slot 不同 generation 的迟到事件由 driver/monitor/RM 检查，不假定所有 RTL 接收方均自动过滤。
2. storeAddrInRe 必须关联前一拍同 lane、合法 non-miss S1；无 update 资格时不消费无关负载。
3. 前递慢速 mask/data 和三类 invalid 对应前一拍 query；fast 信号能否观察按实际构建决定。
4. stAddrReadyVec/stDataReadyVec 是源 bitmap 的 T+1；ready pointer 按寄存器本身时刻观察。
5. sqDeq、sqEmpty、force_write 对应各自源条件 T+1；原文标准生成 RTL 的 perf[0..7] 对应源事件 T+2。
6. ExceptionBuffer 先过源寄存器再参与保持与最老仲裁；exceptionAddr 无独立 valid，只在已知异常生命周期中检查完整元数据。
7. 双 lane 顺序为 (lane0,lane1)，SB 的 ready 由下游提供，合法前缀依次记为 00、10、11。该限制仅用于有序通道，独立端口可单独有效。
8. 复位后只比较具有复位定义的控制状态；uop、RAM、异常地址及无 valid 限定的提交身份负载不强制为零。
9. 同一批 NC 在途事务使用稳定的 `uncacheOutstanding` 配置，并按已发出的请求驱动合法 Ack 和最终响应。

10. R0、R1 为当前 rdataPtrExt 两读位，C、D 为 cmtPtrExt(0)、deqPtrExt(0)。allvalid=addrvalid && datavalid。DBO 为 dataBuffer.io.deq。k 为跟踪槽号。条件和信号组合与所在节的公共条件共同生效，逐行指定的变化优先。
11. 每条只检查表中指定的行为。若某次握手本身是检查目标，用其前置资格和 ready 建仓。检查后续状态时可用该次握手定位事务。错误位按 (denied,corrupt) 排列。

**特性索引**

本文共列出 526 个末级测试点。第 12 章和附录不计点。

| 一级编号 | 特性 | 最终测试点数量 |
|---|---|---|
| 1 | 入队与资源管理 | 22 |
| 2 | 队列指针管理 | 73 |
| 3 | 地址、数据与 Mask 回填 | 37 |
| 4 | Store-to-Load 数据前递 | 36 |
| 5 | 提交、缓存写出与完成状态管理 | 53 |
| 6 | 非对齐与跨边界写出 | 42 |
| 7 | MMIO 事务管理 | 43 |
| 8 | NC 事务管理 | 55 |
| 9 | CMO 与 CBO.zero 管理 | 65 |
| 10 | 异常、向量反馈与重定向恢复 | 65 |
| 11 | WFI、状态输出与观测 | 35 |

## 1. 入队与资源管理

依据为 StoreQueue.scala 第 255–293、364–423、1542–1561 行。

### 1.1 复位

复位释放后先保持空闲。只检查有复位定义的状态，空队列输出见 §11.2。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 1.1.1 | 复位后所有条目处于未分配状态 | 完成复位且不发送入队请求 | 所有 `allocated=0`，不存在有效条目 | reset 释放，所有 E[i].valid=0 |  |
| 1.1.2 | 复位后条目生命周期控制位恢复初值 | 完成复位且不发送回填或反馈 | 复位后每槽 completed、addrvalid、datavalid、committed、pending、nc、mmio、memBackTypeMM、unaligned、cross16Byte、isVec、vecLastFlow、vecMbCommit、hasException、waitStoreS2 均为 0，保留 prefetch 的构建也检查其为 0 | reset 释放，所有 S1.valid、D.valid、M.valid、VF.valid=0，S2.updateAddrValid=0 |  |
| 1.1.3 | 复位后六类队列指针恢复定义的初值 | 完成复位且无推进事件 | 复位后 enqPtrExt、cmtPtrExt、rdataPtrExt、deqPtrExt 各路为 (flag=0,value=路号)，两就绪指针为 (0,0) | reset 释放，E[i].valid=0、commitCount=0、sqReadCnt=0、sqDeqCnt=0、BR.valid=0，地址和数据扫描首项均不就绪 |  |

### 1.2 入队区间与末 Flow 标记

正常入队满足上游容量约束，各路 E[i] 为 io.enq.req(i)，分配起点取请求的 sqIdx，长度取 numLsElem。按完整指针界定左闭右开区间，隔离其他分配和释放。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 1.2.1 | 单路标量 Store 分配一个条目 | 单路标量请求有效且 `numLsElem=1` | T+1 仅目标槽 allocated=1，保存该路 uop | 合法入队窗中仅一路 E[i].valid=1，非向量 Store 且 numLsElem=1 |  |
| 1.2.2 | 同拍多路标量 Store 各占一个条目 | 多路标量请求同拍有效，各路 `numLsElem=1` | T+1 各路 sqIdx 指定的单槽分别保存本路 uop，分配范围与请求并集相同 | 合法入队窗中至少两路 E[i].valid=1，同拍均为标量 Store 且各 numLsElem=1 |  |
| 1.2.3 | 同拍多路向量 Store 按各自 Flow 数分配 | 多路向量请求同拍有效，各路 Flow 数合法 | T+1 各路从 sqIdx 起连续 numLsElem 个槽归本路 uop，分配范围与请求并集相同 | 合法入队窗中至少两路 E[i].valid=1，同拍均为向量 Store 且各 numLsElem 合法 |  |
| 1.2.4 | 标量与向量混合入队按实际 Flow 数分配 | 同拍同时出现标量和向量请求 | T+1 标量各占一槽，向量各占 numLsElem 槽，分配范围与请求并集相同 | 合法入队窗中同拍存在标量 E[i].valid 和向量 E[j].valid，i≠j |  |
| 1.2.5 | 最后一个向量 Uop 仅标记区间最后 Flow | 向量 `numLsElem>1` 且 `lastUop=1` | 分配多个条目，仅区间最后条目 `vecLastFlow=1` | 合法向量 E[i].valid 且 numLsElem>1、lastUop=1 |  |
| 1.2.6 | 非最后向量 Uop 不标记最后 Flow | 向量 `numLsElem>1` 且 `lastUop=0` | 分配多个条目，该区间各条目 `vecLastFlow=0` | 合法向量 E[i].valid 且 numLsElem>1、lastUop=0 |  |
| 1.2.7 | 分配区间跨越队列末端时正确环回 | 入队区间跨过最后物理 slot | T+1 末段和起始段的分配并集恰好等于该路环形区间 | 合法 E[i].valid，分配区间实际覆盖首尾两侧。用 sqIdx.value+numLsElem>StoreQueueSize 判定 |  |
| 1.2.8 | 向量区间恰到槽 55 时按上界分配 | 单路向量末 Uop 的区间止于物理末槽，槽 0 原为空 | T+1 分配范围截止于 55，槽 0 仍为空 | E.valid=1，isVStore=1，sqIdx.value+numLsElem=56，lastUop=1，allocated[0]=0 |  |
| 1.2.9 | 向量末 Uop 恰到槽 55 时标记末槽 | 末 Uop 上界恰好环回 0 | T+1 区间内仅 vecLastFlow[55]=1 | E.valid=1，isVStore=1，lastUop=1，sqIdx.value+numLsElem=56 |  |
| 1.2.10 | 无效路夹在两条有效请求之间时分配连续 | 两条标量请求的起点相邻，中间路无效且带非零残留长度 | T+1 仅分配两条有效请求的相邻槽 | E[i..i+2].valid=(1,0,1)，numLsElem=(1,k,1)，k>0，起点 P、P+1 |  |

### 1.3 容量与强制写出

E=StoreQueueSize−LSQStEnqWidth，validCount 为首尾距离。强制写出看 A=PopCount(allocated)，U、L 分别为 ForceWriteUpper、ForceWriteLower。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 1.3.1 | 入队占用量小于等于阈值时允许入队 | `validCount<=E`，包含等于阈值的边界 | T 拍 sqFull=0 | validCount≤E，单独采 validCount=E |  |
| 1.3.2 | 入队占用量大于阈值时通知上游停止入队 | `validCount>E`，包含 `E+1` | T 拍 sqFull=1 | validCount>E，单独采 validCount=E+1 |  |
| 1.3.3 | 达到高水位时开启强制写出 | `A>=U` | T+1 的 `force_write=1` | PopCount(allocated)≥U |  |
| 1.3.4 | 高低水位之间已开启的强制写出保持开启 | 当前 `force_write=1` 且 `L<=A<U` | T+1 继续保持 `force_write=1` | L≤PopCount(allocated)<U 且 io.force_write=1 |  |
| 1.3.5 | 高低水位之间未开启的强制写出保持关闭 | 当前 `force_write=0` 且 `L<=A<U` | T+1 继续保持 `force_write=0` | L≤PopCount(allocated)<U 且 io.force_write=0 |  |
| 1.3.6 | 低于低水位时关闭强制写出 | `A<L` | T+1 的 `force_write=0`；不将其与 `sqFull` 等同 | PopCount(allocated)<L |  |

### 1.4 槽位复用

不同代使用可区分的身份与负载。初始化状态包括新 uop、类型和末片信息，allocated=waitStoreS2=1，completed、addrvalid、datavalid、committed、pending、nc、mmio、unaligned、cross16Byte、vecMbCommit、hasException 及保留的 prefetch 为 0。memBackTypeMM 等待本代 S2。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 1.4.1 | 出队槽重新分配时初始化本代状态 | 出队后的空槽 k 首次接收新请求 | T+1 槽 k 与本节初始化状态一致 | 先前 allocated&&completed 且在释放前缀，T allocated[k]=0，E.valid=1，区间覆盖 k |  |
| 1.4.2 | 取消槽重新分配时初始化本代状态 | 取消后的空槽 k 首次接收新请求 | T+1 槽 k 与本节初始化状态一致 | 先前 needCancel=1，T allocated[k]=0，E.valid=1，区间覆盖 k |  |
| 1.4.3 | 复用后 S2 更新本代内存属性 | 新旧 memBackTypeMM 相反，本代 S2 有写资格 | T+1 memBackTypeMM[k] 等于本代 S2 输入 | 同槽换代，T−1 S1.fire&&!miss，T S2.updateAddrValid=1，memBackTypeMM≠旧值 |  |

## 2. 队列指针管理

依据为 StoreQueue.scala 第 319–360、430–493、1180–1185、1495–1535 行。

### 2.1 生命周期指针推进

比较完整指针 (flag,value)，正常推进和环回分别检查。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 2.1.1 | 入队时按实际数量推进指针 | 入队量为 n，首路在当前环内推进 | T+1 各路 enqPtrExt 按环形指针加 n，首路 flag 保持 | BR=0，无恢复，n=enqNumber>0，enqPtrExt(0).value+n<56 |  |
| 2.1.2 | 提交时按实际数量推进指针 | 提交量为 n，首路在当前环内推进 | T+1 各路 cmtPtrExt 按环形指针加 n，首路 flag 保持 | BR=0，无恢复，n=commitCount>0，cmtPtrExt(0).value+n<56 |  |
| 2.1.3 | 读取时按实际数量推进指针 | 读取量为 n，首路在当前环内推进 | T+1 各路 rdataPtrExt 按环形指针加 n，首路 flag 保持 | BR=0，无恢复，n=sqReadCnt>0，rdataPtrExt(0).value+n<56 |  |
| 2.1.4 | 出队时按实际数量推进指针 | 出队量为 n，首路在当前环内推进 | T+1 各路 deqPtrExt 按环形指针加 n，首路 flag 保持 | BR=0，无恢复，n=sqDeqCnt>0，deqPtrExt(0).value+n<56 |  |
| 2.1.5 | 入队跨末槽时翻转代次 | 入队量为 n，首路越过末槽 | T+1 各路 enqPtrExt 按环形指针加 n，首路 flag 翻转 | BR=0，无恢复，n=enqNumber>0，enqPtrExt(0).value+n≥56 |  |
| 2.1.6 | 提交跨末槽时翻转代次 | 提交量为 n，首路越过末槽 | T+1 各路 cmtPtrExt 按环形指针加 n，首路 flag 翻转 | BR=0，无恢复，n=commitCount>0，cmtPtrExt(0).value+n≥56 |  |
| 2.1.7 | 读取跨末槽时翻转代次 | 读取量为 n，首路越过末槽 | T+1 各路 rdataPtrExt 按环形指针加 n，首路 flag 翻转 | BR=0，无恢复，n=sqReadCnt>0，rdataPtrExt(0).value+n≥56 |  |
| 2.1.8 | 出队跨末槽时翻转代次 | 出队量为 n，首路越过末槽 | T+1 各路 deqPtrExt 按环形指针加 n，首路 flag 翻转 | BR=0，无恢复，n=sqDeqCnt>0，deqPtrExt(0).value+n≥56 |  |

### 2.2 物理释放前缀

Q[i]=allocated[deq+i] && completed[deq+i]。按 T 拍的 deqPtrExt 定位原槽，隔离并发取消、分配。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 2.2.1 | 释放资格为 00 时释放 0 项 | 队头连续两槽的释放资格依次为 00 | T 拍 sqDeqCnt=0 | Q=(0,0) |  |
| 2.2.2 | 释放资格为 01 时释放 0 项 | 队头连续两槽的释放资格依次为 01 | T 拍 sqDeqCnt=0 | Q=(0,1) |  |
| 2.2.3 | 释放资格为 10 时释放 1 项 | 队头连续两槽的释放资格依次为 10 | T 拍 sqDeqCnt=1 | Q=(1,0) |  |
| 2.2.4 | 释放资格为 11 时释放 2 项 | 队头连续两槽的释放资格依次为 11 | T 拍 sqDeqCnt=2 | Q=(1,1) |  |
| 2.2.5 | 释放 1 项后清除原槽状态 | 实际释放前缀长度为 1 | T+1 原前缀内各槽 allocated=completed=0 | sqDeqCnt=1，保留 deqPtrExt |  |
| 2.2.6 | 释放 2 项后清除原槽状态 | 实际释放前缀长度为 2 | T+1 原前缀内各槽 allocated=completed=0 | sqDeqCnt=2，保留 deqPtrExt |  |

### 2.3 读取前缀与下一拍读头

DBE 表示 DataBuffer 入队接口，DBO 为其出队接口。DBE.fire、sqNeedDeq=1 且完整 sqPtr 命中读位，才计入该位的普通读取完成。读位 1 需要读位 0 先满足。每个读位只计一次，跨片、MMIO、NC 的专用条件分别见第 6、7、8 章。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 2.3.1 | 普通交接 0 项时读取计数为 0 | 从 A 起有 0 个不同条目交接 | T 拍 sqReadCnt=0 | A/B/C 连续且负载互异，普通 DBE.fire=(0,0)，握手项 sqNeedDeq=1、sqPtr 按序匹配，无其他完成 |  |
| 2.3.2 | 交接 0 项后读头负载取自 A | 从 A 开始交接 0 项，三项均已写稳 | T+1 首路 PAddr、VAddr、Data、Mask 对应 A | A/B/C 连续且负载互异，普通 DBE.fire=(0,0)，握手项 sqNeedDeq=1、sqPtr 按序匹配，无其他完成，阵列无并发写 |  |
| 2.3.3 | 普通交接 1 项时读取计数为 1 | 从 A 起有 1 个不同条目交接 | T 拍 sqReadCnt=1 | A/B/C 连续且负载互异，普通 DBE.fire=(1,0)，握手项 sqNeedDeq=1、sqPtr 按序匹配，无其他完成 |  |
| 2.3.4 | 交接 1 项后读头负载取自 B | 从 A 开始交接 1 项，三项均已写稳 | T+1 首路 PAddr、VAddr、Data、Mask 对应 B | A/B/C 连续且负载互异，普通 DBE.fire=(1,0)，握手项 sqNeedDeq=1、sqPtr 按序匹配，无其他完成，阵列无并发写 |  |
| 2.3.5 | 普通交接 2 项时读取计数为 2 | 从 A 起有 2 个不同条目交接 | T 拍 sqReadCnt=2 | A/B/C 连续且负载互异，普通 DBE.fire=(1,1)，握手项 sqNeedDeq=1、sqPtr 按序匹配，无其他完成 |  |
| 2.3.6 | 交接 2 项后读头负载取自 C | 从 A 开始交接 2 项，三项均已写稳 | T+1 首路 PAddr、VAddr、Data、Mask 对应 C | A/B/C 连续且负载互异，普通 DBE.fire=(1,1)，握手项 sqNeedDeq=1、sqPtr 按序匹配，无其他完成，阵列无并发写 |  |

### 2.4 重定向计数与指针恢复

BR 为 brqRedirect.valid。以单次 BR 为 T，随后两拍暂停新入队。C、D 分别表示 T 拍 cmtPtrExt(0)、deqPtrExt(0)，D′=D+sqDeqCnt。槽位取消资格见 §10.7。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 2.4.1 | 仅取消队内条目时返回取消总数 | 队内应取消 a 项，同拍应取消 b 个 Flow，a>0，b=0 | T+2 sqCancelCnt=a | BR=1，a 按未提交活动槽 needFlush 计，b 按 E.valid&&needFlush 的 numLsElem 求和，a>0，b=0 |  |
| 2.4.2 | 仅取消同拍申请时返回取消总数 | 队内应取消 a 项，同拍应取消 b 个 Flow，a=0，b>0 | T+2 sqCancelCnt=b | BR=1，a 按未提交活动槽 needFlush 计，b 按 E.valid&&needFlush 的 numLsElem 求和，a=0，b>0 |  |
| 2.4.3 | 同时取消队内条目及同拍申请时返回取消总数 | 队内应取消 a 项，同拍应取消 b 个 Flow，a>0，b>0 | T+2 sqCancelCnt=a+b | BR=1，a 按未提交活动槽 needFlush 计，b 按 E.valid&&needFlush 的 numLsElem 求和，a>0，b>0 |  |
| 2.4.4 | BR 同拍先计入全部有效申请 | 同拍有被取消的申请，申请总数为 n | T+1 enqPtrExt 按 n 前进 | BR=1，存在 E.valid&&needFlush，n=Σ有效 numLsElem |  |
| 2.4.5 | BR 后首拍保持分配尾 | 重定向后首拍停止入队 | T+2 enqPtrExt 等于 T+1 值 | T BR=1，T+1 E.valid 全 0 |  |
| 2.4.6 | BR 后按总取消数回退分配尾 | 同次重定向累计取消 k 项 | T+3 enqPtrExt 等于 T+2 值减 k，按完整指针回退 | T BR=1，队内及同拍预期取消总数 k>0，T+1、T+2 无入队 |  |
| 2.4.7 | C 在 D 之后时地址就绪指针恢复至 C | BR 命中，C 在 D 之后，常规扫描与恢复目标可区分 | T+1 addrReadyPtrExt=C | BR=1，isAfter(C,D)=1，采样 D、sqDeqCnt、C 及扫描窗口 |  |
| 2.4.8 | C 未晚于 D时地址就绪指针恢复至 D′ | BR 命中，C 未晚于 D，常规扫描与恢复目标可区分 | T+1 addrReadyPtrExt=D′ | BR=1，isAfter(C,D)=0，采样 D、sqDeqCnt、C 及扫描窗口 |  |
| 2.4.9 | C 在 D 之后时数据就绪指针恢复至 C | BR 命中，C 在 D 之后，常规扫描与恢复目标可区分 | T+1 dataReadyPtrExt=C | BR=1，isAfter(C,D)=1，采样 D、sqDeqCnt、C 及扫描窗口 |  |
| 2.4.10 | C 未晚于 D时数据就绪指针恢复至 D′ | BR 命中，C 未晚于 D，常规扫描与恢复目标可区分 | T+1 dataReadyPtrExt=D′ | BR=1，isAfter(C,D)=0，采样 D、sqDeqCnt、C 及扫描窗口 |  |
| 2.4.11 | BR 与数据补跳并发时恢复优先 | 当前数据指针落在含非对齐项的释放范围，恢复目标与补跳终点不同 | T+1 dataReadyPtrExt=C | BR=1，unalignedCanMove=1，isAfter(C,D)=1，C≠D′ |  |

### 2.5 地址就绪指针与单槽位图

从 addrReadyPtrExt 开始扫描，每拍至多检查 4 项。扫描要求 allocated=1 且完整指针未到 enqPtrExt(0)，就绪条件为 addrvalid、mmio、vecMbCommit 任一为 1。位图独立按槽采样，向量替代路径额外要求 isVec=1。常规扫描隔离 BR 和出队补跳。

`stAddrReadySqPtr` 输出连续地址就绪进度，供 LoadQueueRAW 判断是否需要跟踪更老的 Store。LoadQueueReplay 的非严格地址等待还可通过目标槽的就绪位解除。详见 [LoadQueueRAW](../../../../../RTL/XiangShan/src/main/scala/xiangshan/mem/lsqueue/LoadQueueRAW.scala#L118) 和 [LoadQueueReplay](../../../../../RTL/XiangShan/src/main/scala/xiangshan/mem/lsqueue/LoadQueueReplay.scala#L311)。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 2.5.1 | 连续 0 项地址就绪时推进 0 项 | 扫描头与紧邻项均为未就绪的普通对齐项 | T+1 addrReadyPtrExt 加 0 | BR=0，sqDeqCnt=0，扫描头至尾距离≥2，前两项均不满足本节就绪条件 |  |
| 2.5.2 | 连续 1 项地址就绪时推进 1 项 | 普通对齐项从扫描头连续就绪 1 项，下一项未就绪 | T+1 addrReadyPtrExt 加 1 | BR=0，扫描头至尾距离>1，前 1 项满足本节条件，第 2 项不满足，未环回 |  |
| 2.5.3 | 连续 2 项地址就绪时推进 2 项 | 普通对齐项从扫描头连续就绪 2 项，下一项未就绪 | T+1 addrReadyPtrExt 加 2 | BR=0，扫描头至尾距离>2，前 2 项满足本节条件，第 3 项不满足，未环回 |  |
| 2.5.4 | 连续 3 项地址就绪时推进 3 项 | 普通对齐项从扫描头连续就绪 3 项，下一项未就绪 | T+1 addrReadyPtrExt 加 3 | BR=0，扫描头至尾距离>3，前 3 项满足本节条件，第 4 项不满足，未环回 |  |
| 2.5.5 | 连续 4 项地址就绪时推进 4 项 | 普通对齐项从扫描头连续就绪 4 项，下一项未就绪 | T+1 addrReadyPtrExt 加 4 | BR=0，扫描头至尾距离>4，前 4 项满足本节条件，第 5 项不满足，未环回 |  |
| 2.5.6 | 连续 5 项地址就绪时推进 4 项 | 普通对齐项从扫描头连续就绪 5 项，下一项未就绪 | T+1 addrReadyPtrExt 加 4 | BR=0，扫描头至尾距离>5，前 5 项满足本节条件，第 6 项不满足，未环回 |  |
| 2.5.7 | 到达分配尾时停止地址扫描 | 两项连续就绪后到达完整入队尾 | T+1 addrReadyPtrExt 等于 T 拍入队尾 | BR=0，addrReadyPtrExt+2=enqPtrExt(0)，前两项就绪 |  |
| 2.5.8 | 地址扫描跨末槽时环回 | 扫描头位于 55，仅该项就绪 | T+1 addrReadyPtrExt 回到 0 并翻转 flag | BR=0，addrReadyPtrExt.value=55，连续前缀=1，未到尾 |  |
| 2.5.9 | 前项阻塞时后续普通项仍置地址就绪位 | 扫描头 A 未就绪，紧随的 B 为普通项 | T+1 stAddrReadyVec[B]=1 | BR=0，A、B 活动且未到尾，addrReadyPtrExt=A，A 不满足条件，B.unaligned=0，B 满足 addrvalid=1，mmio=isVec=0 |  |
| 2.5.10 | MMIO 项单独满足地址条件时推进一项 | 首项为MMIO 项，次项未就绪 | T+1 addrReadyPtrExt 前进一项 | BR=0，首项已分配未到尾，unaligned=0，mmio=1，addrvalid=isVec=0，次项未就绪 | 仅限能建立该 S2 历史的 SQ 边界，见第 12 章 |
| 2.5.11 | 前项阻塞时后续MMIO 项仍置地址就绪位 | 扫描头 A 未就绪，紧随的 B 为MMIO 项 | T+1 stAddrReadyVec[B]=1 | BR=0，A、B 活动且未到尾，addrReadyPtrExt=A，A 不满足条件，B.unaligned=0，B 满足 mmio=1，addrvalid=isVec=0 | 仅限能建立该 S2 历史的 SQ 边界，见第 12 章 |
| 2.5.12 | 向量反馈项单独满足地址条件时推进一项 | 首项为向量反馈项，次项未就绪 | T+1 addrReadyPtrExt 前进一项 | BR=0，首项已分配未到尾，unaligned=0，isVec=vecMbCommit=1，addrvalid=mmio=0，次项未就绪 |  |
| 2.5.13 | 前项阻塞时后续向量反馈项仍置地址就绪位 | 扫描头 A 未就绪，紧随的 B 为向量反馈项 | T+1 stAddrReadyVec[B]=1 | BR=0，A、B 活动且未到尾，addrReadyPtrExt=A，A 不满足条件，B.unaligned=0，B 满足 isVec=vecMbCommit=1，addrvalid=mmio=0 |  |
| 2.5.14 | 取消就绪项后第 1 拍地址位图保留旧位 | 后项 B 原已就绪，BR 取消 B 后未复用 | T+1 stAddrReadyVec[B]=1 | BR=1，B.allocated=1，B.committed=0，B.needFlush=1，B 满足地址就绪条件，T+1 无重分配 |  |
| 2.5.15 | 取消就绪项后第 2 拍地址位图清零 | 后项 B 原已就绪，BR 取消 B 后未复用 | T+2 stAddrReadyVec[B]=0 | BR=1，B.allocated=1，B.committed=0，B.needFlush=1，B 满足地址就绪条件，T+1 无重分配 |  |
| 2.5.16 | 后项已就绪时前项地址就绪位保持为零 | A 停在扫描头，B 已就绪 | T+1 stAddrReadyVec[A]=0 | BR=0，A、B 连续活动且未到尾，addrReadyPtrExt=A，A.addrvalid=A.mmio=A.isVec=0，B 满足本节扫描就绪条件 | B 的就绪来源见本节第 9、11、13 项 |
| 2.5.17 | 后项已就绪时地址扫描停在前项 | 扫描头 A 未就绪，紧邻的 B 已就绪 | T+1 addrReadyPtrExt=A | BR=0，sqDeqCnt=0，A、B 连续活动且未到尾，addrReadyPtrExt=A，A.addrvalid=A.mmio=A.isVec=0，B 满足本节扫描就绪条件 | B 的就绪来源见本节第 9、11、13 项 |

### 2.6 数据就绪指针与单槽位图

从 dataReadyPtrExt 开始扫描，每拍至多检查 4 项。扫描要求 allocated=1 且完整指针未到 enqPtrExt(0)，就绪条件为 addrvalid && (datavalid 或 mmio) 成立，或 vecMbCommit=1，且两条路径均要求 unaligned=0。位图独立按槽采样，向量替代路径额外要求 isVec=1。常规扫描隔离 BR 和出队补跳。补跳检测两个出队位置的 unaligned，目标必须落在实际释放前缀内。

`stDataReadySqPtr` 输出连续数据就绪进度。例如 SQ3 仍缺数据时，SQ5 可先置位 `stDataReadyVec[5]`。正在等 SQ5 的 Load 可以据此重新执行。数据指针越过 SQ5 或 SQ 为空也能解除该等待。重新查询时仍按第 4 章检查实际前递资格。详见 [LoadQueueReplay](../../../../../RTL/XiangShan/src/main/scala/xiangshan/mem/lsqueue/LoadQueueReplay.scala#L310)。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 2.6.1 | 连续 0 项数据就绪时推进 0 项 | 扫描头与紧邻项均为未就绪的普通对齐项 | T+1 dataReadyPtrExt 加 0 | BR=0，sqDeqCnt=0，扫描头至尾距离≥2，前两项均不满足本节就绪条件 |  |
| 2.6.2 | 连续 1 项数据就绪时推进 1 项 | 普通对齐项从扫描头连续就绪 1 项，下一项未就绪 | T+1 dataReadyPtrExt 加 1 | BR=0，扫描头至尾距离>1，前 1 项满足本节条件，第 2 项不满足，未环回 |  |
| 2.6.3 | 连续 2 项数据就绪时推进 2 项 | 普通对齐项从扫描头连续就绪 2 项，下一项未就绪 | T+1 dataReadyPtrExt 加 2 | BR=0，扫描头至尾距离>2，前 2 项满足本节条件，第 3 项不满足，未环回 |  |
| 2.6.4 | 连续 3 项数据就绪时推进 3 项 | 普通对齐项从扫描头连续就绪 3 项，下一项未就绪 | T+1 dataReadyPtrExt 加 3 | BR=0，扫描头至尾距离>3，前 3 项满足本节条件，第 4 项不满足，未环回 |  |
| 2.6.5 | 连续 4 项数据就绪时推进 4 项 | 普通对齐项从扫描头连续就绪 4 项，下一项未就绪 | T+1 dataReadyPtrExt 加 4 | BR=0，扫描头至尾距离>4，前 4 项满足本节条件，第 5 项不满足，未环回 |  |
| 2.6.6 | 连续 5 项数据就绪时推进 4 项 | 普通对齐项从扫描头连续就绪 5 项，下一项未就绪 | T+1 dataReadyPtrExt 加 4 | BR=0，扫描头至尾距离>5，前 5 项满足本节条件，第 6 项不满足，未环回 |  |
| 2.6.7 | 到达分配尾时停止数据扫描 | 两项连续就绪后到达完整入队尾 | T+1 dataReadyPtrExt 等于 T 拍入队尾 | BR=0，dataReadyPtrExt+2=enqPtrExt(0)，前两项就绪 |  |
| 2.6.8 | 数据扫描跨末槽时环回 | 扫描头位于 55，仅该项就绪 | T+1 dataReadyPtrExt 回到 0 并翻转 flag | BR=0，dataReadyPtrExt.value=55，连续前缀=1，未到尾 |  |
| 2.6.9 | 前项阻塞时后续普通项仍置数据就绪位 | 扫描头 A 未就绪，紧随的 B 为普通项 | T+1 stDataReadyVec[B]=1 | BR=0，A、B 活动且未到尾，dataReadyPtrExt=A，A 不满足条件，B.unaligned=0，B 满足 addrvalid=datavalid=1，mmio=isVec=0 |  |
| 2.6.10 | MMIO 项单独满足数据条件时推进一项 | 首项为MMIO 项，次项未就绪 | T+1 dataReadyPtrExt 前进一项 | BR=0，首项已分配未到尾，unaligned=0，mmio=addrvalid=1，datavalid=isVec=0，次项未就绪 |  |
| 2.6.11 | 前项阻塞时后续MMIO 项仍置数据就绪位 | 扫描头 A 未就绪，紧随的 B 为MMIO 项 | T+1 stDataReadyVec[B]=1 | BR=0，A、B 活动且未到尾，dataReadyPtrExt=A，A 不满足条件，B.unaligned=0，B 满足 mmio=addrvalid=1，datavalid=isVec=0 |  |
| 2.6.12 | 向量反馈项单独满足数据条件时推进一项 | 首项为向量反馈项，次项未就绪 | T+1 dataReadyPtrExt 前进一项 | BR=0，首项已分配未到尾，unaligned=0，isVec=vecMbCommit=1，addrvalid=mmio=0，次项未就绪 |  |
| 2.6.13 | 前项阻塞时后续向量反馈项仍置数据就绪位 | 扫描头 A 未就绪，紧随的 B 为向量反馈项 | T+1 stDataReadyVec[B]=1 | BR=0，A、B 活动且未到尾，dataReadyPtrExt=A，A 不满足条件，B.unaligned=0，B 满足 isVec=vecMbCommit=1，addrvalid=mmio=0 |  |
| 2.6.14 | 非对齐后项的数据就绪位为零 | 首项未就绪，后项仅受非对齐限制 | T+1 stDataReadyVec[B]=0 | BR=0，A、B 活动，dataReadyPtrExt=A，A 未就绪，B.allvalid=1，B.unaligned=1 |  |
| 2.6.15 | 非对齐读项阻止常规数据扫描 | 首项地址和数据齐备但未对齐 | T+1 dataReadyPtrExt 保持 | BR=0，sqDeqCnt=0，扫描头已分配，allvalid=unaligned=1 |  |
| 2.6.16 | 单项释放时数据指针补跳至释放后队头 | 数据指向出队位 0 的非对齐项，释放 1 项 | T+1 dataReadyPtrExt=D+1 | BR=0，D=deqPtrExt(0)，dataReadyPtrExt=D+0，该项 unaligned=1，sqDeqCnt=1，未环回 |  |
| 2.6.17 | 双项释放首位时数据指针补跳至释放后队头 | 数据指向出队位 0 的非对齐项，释放 2 项 | T+1 dataReadyPtrExt=D+2 | BR=0，D=deqPtrExt(0)，dataReadyPtrExt=D+0，该项 unaligned=1，sqDeqCnt=2，未环回 |  |
| 2.6.18 | 双项释放次位时数据指针补跳至释放后队头 | 数据指向出队位 1 的非对齐项，释放 2 项 | T+1 dataReadyPtrExt=D+2 | BR=0，D=deqPtrExt(0)，dataReadyPtrExt=D+1，该项 unaligned=1，sqDeqCnt=2，未环回 |  |
| 2.6.19 | 次位尚未释放时数据指针保持 | 数据指向出队位 1 的非对齐项，释放 1 项 | T+1 dataReadyPtrExt=D+1 | BR=0，D=deqPtrExt(0)，dataReadyPtrExt=D+1，该项 unaligned=1，sqDeqCnt=1，未环回 |  |
| 2.6.20 | 非对齐补跳跨末槽时环回 | 释放指针和数据指针同时指向槽 55 的非对齐项 | T+1 dataReadyPtrExt 回到 0 并翻转 flag | BR=0，dataReadyPtrExt=deqPtrExt(0)，value=55，unaligned[55]=1，sqDeqCnt=1 |  |
| 2.6.21 | 取消就绪项后第 1 拍数据位图保留旧位 | 后项 B 原已就绪，BR 取消 B 后未复用 | T+1 stDataReadyVec[B]=1 | BR=1，B.allocated=1，B.committed=0，B.needFlush=1，B 满足数据就绪条件，T+1 无重分配 |  |
| 2.6.22 | 取消就绪项后第 2 拍数据位图清零 | 后项 B 原已就绪，BR 取消 B 后未复用 | T+2 stDataReadyVec[B]=0 | BR=1，B.allocated=1，B.committed=0，B.needFlush=1，B 满足数据就绪条件，T+1 无重分配 |  |
| 2.6.23 | 后项已就绪时前项数据就绪位保持为零 | A 停在扫描头，B 已就绪 | T+1 stDataReadyVec[A]=0 | BR=0，A、B 连续活动且未到尾，dataReadyPtrExt=A，A.addrvalid=1，A.datavalid=A.mmio=A.isVec=A.unaligned=0，B 满足本节扫描就绪条件 | B 的就绪来源见本节第 9、11、13 项 |
| 2.6.24 | 后项已就绪时数据扫描停在前项 | 扫描头 A 未就绪，紧邻的 B 已就绪 | T+1 dataReadyPtrExt=A | BR=0，sqDeqCnt=0，A、B 连续活动且未到尾，dataReadyPtrExt=A，A.addrvalid=1，A.datavalid=A.mmio=A.isVec=A.unaligned=0，B 满足本节扫描就绪条件 | B 的就绪来源见本节第 9、11、13 项 |
| 2.6.25 | MMIO 无有效地址时数据扫描保持 | 首项仅有 MMIO 属性，缺少有效地址 | T+1 dataReadyPtrExt 保持 | BR=0，首项已分配且未到尾，mmio=1，addrvalid=vecMbCommit=unaligned=unalignedCanMove=0 | 仅在上游历史允许该组合时采样 |

## 3. 地址、数据与 Mask 回填

依据为 StoreQueue.scala 第 512–647，StoreQueueData.scala 132–201 行。

### 3.1 S1 地址回填

S1=storeAddrIn，M=isFrmMisAlignBuf，U=updateAddrValid。地址 CAM 保存 VA、PA、Mask 和整行标记。下列各点隔离对同槽的其他写入。MAB 最后片和异常片以相同的 M、U、miss 资格检查。 双路场景均设 U=1，按活动槽分别核对 VA、PA、Mask 及整行标记。各路的地址有效位按 §3.1.1 和 §3.1.8 检查，Uop 归属按 §3.1.9 检查。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 3.1.1 | 普通地址允许更新时置地址有效 | S1 命中，目标原地址无效，允许更新 | T+1 addrvalid[k]=1 | S1.fire=1，sqIdx=k，miss=0，M=0，U=1，addrvalid[k]=0 |  |
| 3.1.2 | 普通地址禁止更新时保持地址无效 | S1 命中，目标原地址无效，禁止更新 | T+1 addrvalid[k]=0 | S1.fire=1，sqIdx=k，miss=0，M=0，U=0，addrvalid[k]=0 |  |
| 3.1.3 | MAB 回流允许更新时置地址有效 | S1 命中，目标原地址无效，允许更新 | T+1 addrvalid[k]=1 | S1.fire=1，sqIdx=k，miss=0，M=1，U=1，addrvalid[k]=0 |  |
| 3.1.4 | MAB 回流禁止更新时保持地址无效 | S1 命中，目标原地址无效，禁止更新 | T+1 addrvalid[k]=0 | S1.fire=1，sqIdx=k，miss=0，M=1，U=0，addrvalid[k]=0 |  |
| 3.1.5 | 普通命中时地址 CAM 更新为本路输入 | 普通命中，输入与旧记录可区分 | T+1 两个 CAM 的目标槽均更新为本路输入 | S1.fire，sqIdx=k，M=0，miss=0 |  |
| 3.1.6 | 普通 miss时地址 CAM 保持原值 | 普通 miss，输入与旧记录可区分 | T+1 两个 CAM 的目标槽均保持原值 | S1.fire，sqIdx=k，M=0，miss=1 |  |
| 3.1.7 | MAB 回流时地址 CAM 保留首次地址记录 | MAB 回流，输入与旧记录可区分 | T+1 两个 CAM 的目标槽均保留首次地址记录 | S1.fire，sqIdx=k，M=1，miss=0 |  |
| 3.1.8 | S1 miss 时地址仍无效 | 目标原地址无效，当前请求 miss | T+1 addrvalid[k]=0 | S1.fire，miss=1，addrvalid[k]=0 |  |
| 3.1.9 | S1 接收时更新目标 Uop | 本代地址请求携带更新的 Uop 信息 | T+1 槽 k 的保留 Uop 字段取自 S1 | S1.fire=1，sqIdx=k，输入身份可区分 |  |
| 3.1.10 | 对齐请求登记对应拆分类型 | 首次地址回填，按边界信息分类 | T+1 (unaligned,cross16Byte)=(0,0) | S1.fire，M=0，isMisalign=0 |  |
| 3.1.11 | 非对齐且块内请求登记对应拆分类型 | 首次地址回填，按边界信息分类 | T+1 (unaligned,cross16Byte)=(1,0) | S1.fire，M=0，isMisalign=1，misalignWith16Byte=1 |  |
| 3.1.12 | 跨 16B请求登记对应拆分类型 | 首次地址回填，按边界信息分类 | T+1 (unaligned,cross16Byte)=(1,1) | S1.fire，M=0，isMisalign=1，misalignWith16Byte=0 |  |
| 3.1.13 | 两路 S1 同拍有效且均未 miss 时，两个槽各存本 lane 地址 | S1 双路写不同槽，两路输入和旧地址互异 | T+1 两槽各保存本路地址 | S1.fire=(1,1)，M=(0,0)，sqIdx 不同，miss=(0,0) |  |
| 3.1.14 | lane0 S1 有效但 miss 时，只屏蔽 lane0 的地址写入 | S1 双路写不同槽，两路输入和旧地址互异 | T+1 通道 0 对应的目标保持原值，另一路写入自身地址 | S1.fire=(1,1)，M=(0,0)，sqIdx 不同，miss=(1,0) |  |
| 3.1.15 | lane1 S1 有效但 miss 时，只屏蔽 lane1 的地址写入 | S1 双路写不同槽，两路输入和旧地址互异 | T+1 通道 1 的目标保持原值，另一路写入自身地址 | S1.fire=(1,1)，M=(0,0)，sqIdx 不同，miss=(0,1) |  |

### 3.2 S2 属性更新

S2=storeAddrInRe。按同一路 T−1 的 S1 关联槽 k，T 检查更新资格，T+1 观察寄存结果。属性组为 pending、mmio、memBackTypeMM、hasException、waitStoreS2，保留预取链的构建再检查 prefetch。隔离同槽其他写。

`mmio` 标识事务类型，`pending` 标记待处理状态，`memBackTypeMM=1` 表示主存后备。有效更新将 `addrvalid` 写为其旧值与 `S2.hasException` 的逻辑或。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 3.2.1 | 前拍命中且本拍允许更新时写入条目属性 | 前拍命中且本拍允许更新，原值与有效输入可区分 | T+1 属性组依次为 S2.mmio、S2.mmio、S2.memBackTypeMM、S2.hasException、0，预取位取 S2.miss | T−1 S1.fire=1，miss=0，T S2.updateAddrValid=1 |  |
| 3.2.2 | 前拍 S1 无效时保持条目属性 | 前拍 S1 无效，原值与有效输入可区分 | T+1 该路未改写属性组 | T−1 S1.fire=0，T S2.updateAddrValid=1 | 无资格时只检查保持，独立门控组合按 SQ 接口适用 |
| 3.2.3 | 前拍 S1 miss时保持条目属性 | 前拍 S1 miss，原值与有效输入可区分 | T+1 该路未改写属性组 | T−1 S1.fire=1，miss=1，T S2.updateAddrValid=1 | 无资格时只检查保持，独立门控组合按 SQ 接口适用 |
| 3.2.4 | 本拍禁止 S2 更新时保持条目属性 | 本拍禁止 S2 更新，原值与有效输入可区分 | T+1 该路未改写属性组 | T−1 S1.fire=1，miss=0，T S2.updateAddrValid=0 | 无资格时只检查保持，独立门控组合按 SQ 接口适用 |
| 3.2.5 | S2 异常补置地址有效 | 合法 S2 更新，原地址尚未有效 | T+1 addrvalid[k]=1 | T−1 S1.fire&&!miss，T S2.updateAddrValid=1，addrvalid[k]=0，S2.hasException=1 | 需能形成该回填历史 |
| 3.2.6 | 正常 S2 保持已有地址有效 | 合法 S2 更新，原地址已有效 | T+1 addrvalid[k]=1 | T−1 S1.fire&&!miss，T S2.updateAddrValid=1，addrvalid[k]=1，S2.hasException=0 |  |

### 3.3 数据与 Mask 写入

Data、Mask 分别取 storeDataIn、storeMaskIn。T 接收，T+1 进入阵列写级，T+2 检查存储结果。bank 取槽号低 log₂(StoreQueueNWriteBanks) 位，row 取其余高位。同类双写使用不同端口，异槽输入与原值可区分。 异槽写隔离其他同槽写入，数据有效位按 §3.3.9 和 §3.3.10 分别核对。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 3.3.1 | 数据先到且 Mask 后到时分别保存 | 同一槽 T 收数据，T+1 收掩码 | T+3 目标槽的数据与掩码成对归属本代请求 | T Data.fire，T+1 Mask.fire，完整 sqIdx 相同 |  |
| 3.3.2 | Mask 先到且数据后到时分别保存 | 同一槽 T+1 收数据，T 收掩码 | T+3 目标槽的数据与掩码成对归属本代请求 | T+1 Data.fire，T Mask.fire，完整 sqIdx 相同 |  |
| 3.3.3 | 数据与 Mask 同拍到达时正确配对 | 同一槽 T 收数据，T 收掩码 | T+2 目标槽的数据与掩码成对归属本代请求 | T Data.fire，T Mask.fire，完整 sqIdx 相同 |  |
| 3.3.4 | SB 字节数据按访问宽度复制写入 | 标量操作为 SB，合法数据写入 | T+2 取输入 data 低 8 位重复填充到 VLEN 位后保存，不将高位旧数据作为有效字节来源 | 合法 D.valid，标量且 D.bits.uop.fuOpType 对应 SB |  |
| 3.3.5 | SH 半字数据按访问宽度复制写入 | 标量操作为 SH，合法数据写入 | T+2 取输入 data 低 16 位重复填充到 VLEN 位后保存，不将高位旧数据作为有效字节来源 | 合法 D.valid，标量且 D.bits.uop.fuOpType 对应 SH |  |
| 3.3.6 | SW 字数据按访问宽度复制写入 | 标量操作为 SW，合法数据写入 | T+2 取输入 data 低 32 位重复填充到 VLEN 位后保存，不将高位旧数据作为有效字节来源 | 合法 D.valid，标量且 D.bits.uop.fuOpType 对应 SW |  |
| 3.3.7 | SD 双字数据按访问宽度复制写入 | 标量操作为 SD，合法数据写入 | T+2 取输入 data 低 64 位重复填充到 VLEN 位后保存，不将高位旧数据作为有效字节来源 | 合法 D.valid，标量且 D.bits.uop.fuOpType 对应 SD |  |
| 3.3.8 | 向量数据保持输入布局 | `FuType.isVStore` 为真，合法向量 data 写入 | T+2 保存向量原布局，不走标量复制格式化 | 合法 D.valid 且 FuType.isVStore(D.bits.uop.fuType) |  |
| 3.3.9 | 数据写级目标仍在队时置数据有效 | 数据接收后一拍槽 k 仍被占用 | T+2 datavalid[k]=1 | T Data.fire，sqIdx=k，datavalid[k]=0，T+1 allocated[k]=1 |  |
| 3.3.10 | 单独写 Mask 时数据仍无效 | 目标尚无数据，前后无数据写入 | T+2 datavalid[k]=0 | Mask.fire，datavalid[k]=0，T−1 至 T+1 无同槽 Data.fire |  |
| 3.3.11 | Data0、Data1 写不同 bank时按槽保存 | 两路写不同槽，目标位于不同 bank | T+2 两个目标各保存本通路的预期内容，未选字段保持 | T Data0、Data1 同拍 fire，k≠j，不同 bank |  |
| 3.3.12 | Data0、Data1 写同 bank 不同 row时按槽保存 | 两路写不同槽，目标位于同 bank 不同 row | T+2 两个目标各保存本通路的预期内容，未选字段保持 | T Data0、Data1 同拍 fire，k≠j，同 bank 不同 row |  |
| 3.3.13 | Mask0、Mask1 写不同 bank时按槽保存 | 两路写不同槽，目标位于不同 bank | T+2 两个目标各保存本通路的预期内容，未选字段保持 | T Mask0、Mask1 同拍 fire，k≠j，不同 bank |  |
| 3.3.14 | Mask0、Mask1 写同 bank 不同 row时按槽保存 | 两路写不同槽，目标位于同 bank 不同 row | T+2 两个目标各保存本通路的预期内容，未选字段保持 | T Mask0、Mask1 同拍 fire，k≠j，同 bank 不同 row |  |
| 3.3.15 | Data、Mask 写不同 bank时按槽保存 | 两路写不同槽，目标位于不同 bank | T+2 两个目标各保存本通路的预期内容，未选字段保持 | T Data、Mask 同拍 fire，k≠j，不同 bank |  |
| 3.3.16 | Data、Mask 写同 bank 不同 row时按槽保存 | 两路写不同槽，目标位于同 bank 不同 row | T+2 两个目标各保存本通路的预期内容，未选字段保持 | T Data、Mask 同拍 fire，k≠j，同 bank 不同 row |  |

## 4. Store-to-Load 数据前递

依据为 StoreQueue.scala 第 663–825，StoreQueueData.scala 75–82、247–268、346 行。

### 4.1 年龄窗口与地址匹配

F 为有效前递查询。先分别核对虚实地址 CAM 的 forwardMmask，再按年龄和有效位过滤。普通块按 16B 比较，整行按 64B 比较，本配置启用 StoreQueueForwardWithMask。 年龄窗口从物理出队头到查询边界之前。普通前递包含仍驻留 SQ 的合法 NC 条目，按相同规则验证其可见性。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 4.1.1 | 无地址匹配且无阻塞者时返回空前递 | query 年龄窗口内无有效匹配且无未就绪 blocker | T+1 forwardMask=0 | F.valid，年龄窗口内无有效地址匹配，也无地址依赖或数据阻塞候选 |  |
| 4.1.2 | 同 Flag 查询只搜索 Load 之前的老 Store | query 的 SQ flag 与 dequeue flag 相同 | 只搜索 dequeue 至 Load SQ 边界之前的连续区间，排除年轻 Store | F.valid && F.sqIdx.flag==deqPtrExt(0).flag，sqIdxMask 对应该查询边界 |  |
| 4.1.3 | 跨 Flag 查询正确拼接环形年龄窗口 | query 的 SQ flag 与 dequeue flag 不同 | 只搜索队列末段及起始段中的较老 Store，不把年轻项混入候选 | F.valid && F.sqIdx.flag!=deqPtrExt(0).flag，sqIdxMask 对应该查询边界 |  |
| 4.1.4 | 空闲槽残留数据不参加前递 | 已释放槽 k 保存旧地址和数据，查询匹配旧地址 | T+1 forwardMask=0 | F.valid，allocated[k]=0，Mask 有交集，其他槽均不命中 |  |
| 4.1.5 | 普通 Store 与查询位于同一 16B 块且 Mask 有交集时，判定命中 | 唯一活动候选与查询同块，Mask 交集非零 | T 拍该槽的地址匹配位为 1 | F.valid，addrvalid=1，lineflag=0，VA、PA 均同块，Mask 交集非零 |  |
| 4.1.6 | 普通 Store 与查询位于同一 16B 块但 Mask 无交集时，判定不命中 | 唯一活动候选与查询同块，Mask 交集为零 | T 拍该槽的地址匹配位为 0 | F.valid，addrvalid=1，lineflag=0，VA、PA 均同块，Mask 交集为零 |  |
| 4.1.7 | 普通 Store 与查询位于同一 64B 行但不同 16B 块时，判定不命中 | 唯一活动候选与查询同行异块，Mask 有交集 | T 拍该槽的地址匹配位为 0 | F.valid，addrvalid=1，lineflag=0，VA、PA 均同行异块，Mask 有交集 |  |
| 4.1.8 | 整行 Store 与查询位于同一 64B 行但不同 16B 块时，仍判定命中 | 唯一活动候选与查询同行异块 | T 拍该槽的地址匹配位为 1 | F.valid，addrvalid=1，lineflag=1，VA、PA 均同行异块 |  |
| 4.1.9 | 整行 Store 与查询位于不同 64B 行时，判定不命中 | 唯一活动候选与查询异行 | T 拍该槽的地址匹配位为 0 | F.valid，addrvalid=1，lineflag=1，VA、PA 均异行 |  |
| 4.1.10 | 复用槽新数据未到时屏蔽旧字节 | 复用后本代地址命中，旧槽残留非零 Mask | T+1 forwardMask=0 | F.valid，窗口内唯一命中项已换代，allocated=addrvalid=1，datavalid=unaligned=0，残留 Mask 与查询有交集 |  |

### 4.2 按字节选择前递数据

T 查询，T+1 检查慢速结果。候选需在年龄窗口内、已分配、地址数据均有效且 VA 命中。CAM 用 Mask 交集筛选普通候选，返回掩码取入选 Store 有效字节的并集。仅比较返回掩码有效的字节。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 4.2.1 | 单条 Store 与 Load 仅重叠一个字节时返回 Store 有效字节 | 唯一候选与 Load 仅重叠一个字节 | T+1 forwardMask=0x0003，有效字节取自该 Store | F.valid，同块，Store.mask=0x0003，F.mask=0x0002 |  |
| 4.2.2 | 单条 Store 与 Load 部分重叠时返回 Store 有效字节 | 唯一候选与 Load 部分重叠 | T+1 forwardMask=0x000F，有效字节取自该 Store | F.valid，同块，Store.mask=0x000F，F.mask=0x003C |  |
| 4.2.3 | 单条 Store 与 Load 完全覆盖时返回 Store 有效字节 | 唯一候选与 Load 完全覆盖 | T+1 forwardMask=0x000F，有效字节取自该 Store | F.valid，同块，Store.mask=0x000F，F.mask=0x000F |  |
| 4.2.4 | 多个 Store 覆盖不同字节时合并各字节数据 | 多个 ready Store 命中同一 Load 的互不重叠字节 | 每个 byte 来自其匹配 owner，结果可以由多个条目拼合 | F.valid，至少两个可前递候选的有效字节与 F.mask 分别相交，且这些交集互不重叠 |  |
| 4.2.5 | 多个 Store 覆盖同一字节时选择较年轻者 | 多个较老于 Load 的 ready Store 同时覆盖同一 byte | 该 byte 取年龄最近的匹配 Store，不取更老的旧值 | F.valid，匹配同一字节的多项位于同一环段，数据不同 |  |
| 4.2.6 | 跨环竞争同一字节时取年轻段最近项 | 两段均有命中，年轻段至少两项竞争同一字节 | T+1 该字节取自年轻段物理序号最大的命中项 | F.valid，differentFlag=1，两个窗口均有合格候选，年轻段同字节命中数≥2 |  |
| 4.2.7 | 复用槽回填后仅前递本代数据 | 旧槽换代，新旧地址和数据可区分 | T+1 返回掩码及对应字节取自新条目 | F.valid，仅本代 k 命中，allocated=allvalid=1，本代 Data、Mask 已写稳 |  |

### 4.3 数据未就绪与非对齐阻塞

以下均在 T 接收查询，T+1 检查慢速阻塞结果。首项正例按普通同块有交集和整行同行异块分别采样。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 4.3.1 | 地址命中但数据未就绪时报告数据阻塞 | 窗口内唯一阻塞项满足地址命中但数据未就绪 | T+1 dataInvalid=1，dataInvalidSqIdx 为该项完整指针 | F.valid，窗口内 allocated=1，addrvalid=1，VA 命中，datavalid=unaligned=0 |  |
| 4.3.2 | 非对齐项地址未命中时报告数据阻塞 | 窗口内唯一阻塞项满足非对齐项地址未命中 | T+1 dataInvalid=1，dataInvalidSqIdx 为该项完整指针 | F.valid，窗口内 allocated=1，unaligned=1，VA 未命中 |  |
| 4.3.3 | 数据阻塞跨环竞争时选择最近项 | 两段均有阻塞，年轻段存在多个阻塞项 | T+1 dataInvalidSqIdx 为年轻段最大槽号及对应 flag | F.valid，differentFlag=1，两段均有已分配、地址命中且缺数据的条目，年轻段至少两项 |  |
| 4.3.4 | 无数据阻塞时索引回退到查询边界 | 窗口内均对齐且数据齐备 | T+1 dataInvalid=0，dataInvalidSqIdx=F.uop.sqIdx | F.valid，窗口内 allvalid=1，unaligned=0 |  |
| 4.3.5 | 同块无重叠项缺数据时不触发阻塞 | 窗口内只有一项，地址有效但数据未到，同块无重叠 | T+1 dataInvalid=0 | F.valid，窗口内唯一项 allocated=addrvalid=1，unaligned=datavalid=0，lineflag=0，同一 16B 块，Mask 交集为空 |  |
| 4.3.6 | 同行异块普通项缺数据时不触发阻塞 | 窗口内只有一项，地址有效但数据未到，同行异块普通 | T+1 dataInvalid=0 | F.valid，窗口内唯一项 allocated=addrvalid=1，unaligned=datavalid=0，lineflag=0，同一 64B 行不同 16B 块，Mask 有交集 |  |
| 4.3.7 | 异行整行项缺数据时不触发阻塞 | 窗口内只有一项，地址有效但数据未到，异行整行 | T+1 dataInvalid=0 | F.valid，窗口内唯一项 allocated=addrvalid=1，unaligned=datavalid=0，lineflag=1，64B 行不同 |  |

### 4.4 地址依赖与 Store-Set 等待

LFSTEnable=1 时按 loadWaitBit 和完整 waitForRobIdx 选依赖项。T+1 核对阻塞响应，索引仅在阻塞有效时被消费。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 4.4.1 | 非严格等待命中未就绪地址时返回依赖阻塞者 | non-strict LFST wait 指向年龄窗口中的地址未就绪 Store | `addrInvalid=1`，按 mask2 优先、段内物理 index 最大项选择 blocker | F.valid && !F.uop.loadWaitStrict && F.uop.loadWaitBit，年龄窗口内有 waitForRobIdx 对应的地址未就绪槽 |  |
| 4.4.2 | 严格等待被任意较老的未就绪地址阻塞 | strict wait，年龄窗口有地址未就绪 Store，即使不是 LFST 指定 Store | `addrInvalid=1`，返回 query `sqIdx-1`，不按实际阻塞项 index 替代 | F.valid && F.uop.loadWaitStrict，年龄窗口内 hasInvalidAddr 为真，另含非指定依赖槽触发 |  |
| 4.4.3 | 关闭依赖等待时不报告地址阻塞 | 关闭依赖等待 | T+1 addrInvalid=0，addrInvalidSqIdx 回退 F.uop.sqIdx | F.valid，LFSTEnable=1，loadWaitStrict=0，loadWaitBit=0，ROB 匹配项地址无效 |  |
| 4.4.4 | 依赖项地址已就绪时不报告地址阻塞 | 窗口内存在等待目标，所有匹配项地址均已就绪 | T+1 addrInvalid=0，addrInvalidSqIdx 回退 F.uop.sqIdx | F.valid，LFSTEnable=1，loadWaitStrict=0，loadWaitBit=1，窗口内至少一项匹配 waitForRobIdx，全部匹配槽 allocated=addrvalid=1 |  |
| 4.4.5 | 等待目标未命中时不报告地址阻塞 | 等待目标未命中 | T+1 addrInvalid=0，addrInvalidSqIdx 回退 F.uop.sqIdx | F.valid，LFSTEnable=1，loadWaitStrict=0，loadWaitBit=1，窗口内无 ROB 匹配 |  |
| 4.4.6 | 严格等待且全部地址就绪时不报告地址阻塞 | 严格等待且全部地址就绪 | T+1 addrInvalid=0 | F.valid，loadWaitStrict=1，较老窗口内所有槽均 allocated=addrvalid=1 |  |

### 4.5 地址一致性与查询归属

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 4.5.1 | 仅 VA 命中时报告匹配失败 | 唯一虚实匹配差异满足仅 VA 命中 | T+1 matchInvalid=1 | F.valid，VA、PA 匹配位仅一槽不同，窗口内，allocated=addrvalid=1，VA 命中、PA 未命中 |  |
| 4.5.2 | 仅 PA 命中时报告匹配失败 | 唯一虚实匹配差异满足仅 PA 命中 | T+1 matchInvalid=1 | F.valid，VA、PA 匹配位仅一槽不同，窗口内，allocated=addrvalid=1，VA 未命中、PA 命中 |  |
| 4.5.3 | 仅窗口外有差异时不报告匹配失败 | 唯一虚实匹配差异满足仅窗口外有差异 | T+1 matchInvalid=0 | F.valid，VA、PA 匹配位仅一槽不同，窗口外，allocated=addrvalid=1 |  |
| 4.5.4 | 仅地址无效槽有差异时不报告匹配失败 | 唯一虚实匹配差异满足仅地址无效槽有差异 | T+1 matchInvalid=0 | F.valid，VA、PA 匹配位仅一槽不同，窗口内，allocated=1，addrvalid=0 |  |
| 4.5.5 | 三个前递端口同拍查询时结果独立 | 三端口同拍输入不同地址、年龄窗口及 blocker | 每路结果对应自己的 query，不共享错误 owner 或历史状态 | F[0..2].valid 同拍全为 1，地址、年龄窗口与阻塞设置可区分 |  |
| 4.5.6 | 同端口连续查询时逐拍返回各自结果 | 同一端口连续两拍查询不同 Store，命中掩码与数据不同 | T+1、T+2 的慢速前递负载依次对应首、次查询 | 同路 F.valid 连续为 1，两个 VA 对应不同的唯一合格项，无阻塞 |  |

## 5. 提交、缓存写出与完成状态管理

依据为 StoreQueue.scala 第 1143–1185、1213–1365，DatamoduleResultBuffer.scala 和 DCacheWrapper.scala 411 行。

### 5.1 提交资格与连续前缀

普通提交头已分配且未提交，mmioState=s_idle。ROB 边界 P 取 T−1 的 io.rob.pendingPtr。各阻塞点只改变列出的资格，隔离其他阻塞。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 5.1.1 | 标量等于 ROB 边界时允许提交 | 提交头为标量，等于 ROB 边界 | T commitVec(0)=1 | isVec=0，robIdx=P，waitStoreS2=0，needCancel=0 |  |
| 5.1.2 | 标量早于 ROB 边界时允许提交 | 提交头为标量，早于 ROB 边界 | T commitVec(0)=1 | isVec=0，robIdx 早于 P，waitStoreS2=0，needCancel=0 |  |
| 5.1.3 | 标量晚于 ROB 边界时阻止提交 | 提交头为标量，晚于 ROB 边界 | T commitVec(0)=0 | isVec=0，robIdx 晚于 P，waitStoreS2=0，needCancel=0 |  |
| 5.1.4 | 标量仍等 S2时阻止提交 | 提交头为标量，仍等 S2 | T commitVec(0)=0 | isVec=0，robIdx=P，waitStoreS2=1，needCancel=0 |  |
| 5.1.5 | 标量被 BR 取消时阻止提交 | 提交头为标量，被 BR 取消 | T commitVec(0)=0 | isVec=0，robIdx=P，needCancel=1，waitStoreS2=0 |  |
| 5.1.6 | 向量等待合并反馈时阻止提交 | 向量头满足 ROB 边界，S2 仍待更新 | T+1 committed=0 | isVec=1，robIdx=P，needCancel=0，waitStoreS2=1，vecMbCommit=0 |  |
| 5.1.7 | 向量收到合并反馈时允许提交 | 向量头满足 ROB 边界，S2 仍待更新 | T+1 committed=1 | isVec=1，robIdx=P，needCancel=0，waitStoreS2=1，vecMbCommit=1 |  |
| 5.1.8 | 提交前缀中间有缺口时只提交首项 | 8 项普通标量中 A、B、C 位于前三位，仅 B 等待 S2 | T commitVec 仅首位为 1，commitCount=1 | 8 项均已分配且 ROB 不晚于 P，waitStoreS2 仅索引 1 为 1，needCancel 全 0 |  |
| 5.1.9 | 连续全宽可提交时提交量达到上限 | 提交窗口每项均为就绪标量 | T commitVec 全 1，commitCount=CommitWidth=8 | 前 CommitWidth 项均 allocated=1，isVec=waitStoreS2=needCancel=0，robIdx 不晚于 P |  |
| 5.1.10 | 第 1 项等待 S2 时提交前 0 项 | 8 项均为普通标量，仅第 1 项等待 S2 | T commitVec 从首路起恰有 0 个连续 1，commitCount=0 | 8 项均已分配、未被取消且 ROB 不晚于 P，waitStoreS2 仅索引 0 为 1 |  |
| 5.1.11 | 第 3 项等待 S2 时提交前 2 项 | 8 项均为普通标量，仅第 3 项等待 S2 | T commitVec 从首路起恰有 2 个连续 1，commitCount=2 | 8 项均已分配、未被取消且 ROB 不晚于 P，waitStoreS2 仅索引 2 为 1 |  |
| 5.1.12 | 第 4 项等待 S2 时提交前 3 项 | 8 项均为普通标量，仅第 4 项等待 S2 | T commitVec 从首路起恰有 3 个连续 1，commitCount=3 | 8 项均已分配、未被取消且 ROB 不晚于 P，waitStoreS2 仅索引 3 为 1 |  |
| 5.1.13 | 第 5 项等待 S2 时提交前 4 项 | 8 项均为普通标量，仅第 5 项等待 S2 | T commitVec 从首路起恰有 4 个连续 1，commitCount=4 | 8 项均已分配、未被取消且 ROB 不晚于 P，waitStoreS2 仅索引 4 为 1 |  |
| 5.1.14 | 第 6 项等待 S2 时提交前 5 项 | 8 项均为普通标量，仅第 6 项等待 S2 | T commitVec 从首路起恰有 5 个连续 1，commitCount=5 | 8 项均已分配、未被取消且 ROB 不晚于 P，waitStoreS2 仅索引 5 为 1 |  |
| 5.1.15 | 第 7 项等待 S2 时提交前 6 项 | 8 项均为普通标量，仅第 7 项等待 S2 | T commitVec 从首路起恰有 6 个连续 1，commitCount=6 | 8 项均已分配、未被取消且 ROB 不晚于 P，waitStoreS2 仅索引 6 为 1 |  |
| 5.1.16 | 第 8 项等待 S2 时提交前 7 项 | 8 项均为普通标量，仅第 8 项等待 S2 | T commitVec 从首路起恰有 7 个连续 1，commitCount=7 | 8 项均已分配、未被取消且 ROB 不晚于 P，waitStoreS2 仅索引 7 为 1 |  |

### 5.2 普通缓存交接与背压

普通路径要求读位已分配、已提交、可缓存、对齐且无异常。单项场景次项无效。SB 表示 io.sbuffer。检查 DBE 握手时按上游资格建仓，检查 SB 握手时按已驻留记录和下游 ready 建仓。 §5.2.19 的首路 A 可按 §10.8 取向量异常场景。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 5.2.1 | 正常标量读头交接一条可写记录 | 单项齐备，首路就绪 | T DBE0.fire=1，交接记录 vecValid=1 | R0.allvalid=1，isVec=0，DBE0.ready=1 |  |
| 5.2.2 | 正常向量读头交接一条可写记录 | 单项齐备，首路就绪 | T DBE0.fire=1，交接记录 vecValid=1 | R0.allvalid=1，isVec=1，vecMbCommit=1，mask≠0，DBE0.ready=1，无匹配 Fv |  |
| 5.2.3 | 普通标量仅缺地址时等待交接 | 单项仅缺地址，首路就绪 | T DBE0.valid=0 | isVec=0，addrvalid=0，datavalid=1，DBE0.ready=1 | 受合法提交历史限制，见第 12 章 |
| 5.2.4 | 普通标量仅缺数据时等待交接 | 单项仅缺数据，首路就绪 | T DBE0.valid=0 | isVec=0，addrvalid=1，datavalid=0，DBE0.ready=1 |  |
| 5.2.5 | 复用槽写出本代负载 | 旧槽复用后本代普通标量数据齐备 | T DBE0 的地址、数据、Mask 均来自本代 | 新旧负载不同，R0 为复用槽，allvalid=1，DBE0.ready=1 |  |
| 5.2.6 | SB 有效 00、就绪 00 时交接 0 条 | 缓冲内有 0 条记录，下游可接 0 条 | T SB.fire=00 | DBO.valid=00，SB.ready=00 |  |
| 5.2.7 | SB 有效 00、就绪 10 时交接 0 条 | 缓冲内有 0 条记录，下游可接 1 条 | T SB.fire=00 | DBO.valid=00，SB.ready=10 |  |
| 5.2.8 | SB 有效 00、就绪 11 时交接 0 条 | 缓冲内有 0 条记录，下游可接 2 条 | T SB.fire=00 | DBO.valid=00，SB.ready=11 |  |
| 5.2.9 | SB 有效 10、就绪 00 时交接 0 条 | 缓冲内有 1 条记录，下游可接 0 条 | T SB.fire=00 | DBO.valid=10，SB.ready=00 |  |
| 5.2.10 | SB 有效 10、就绪 10 时交接 1 条 | 缓冲内有 1 条记录，下游可接 1 条 | T SB.fire=10 | DBO.valid=10，SB.ready=10 |  |
| 5.2.11 | SB 有效 10、就绪 11 时交接 1 条 | 缓冲内有 1 条记录，下游可接 2 条 | T SB.fire=10 | DBO.valid=10，SB.ready=11 |  |
| 5.2.12 | SB 有效 11、就绪 00 时交接 0 条 | 缓冲内有 2 条记录，下游可接 0 条 | T SB.fire=00 | DBO.valid=11，SB.ready=00 |  |
| 5.2.13 | SB 有效 11、就绪 10 时交接 1 条 | 缓冲内有 2 条记录，下游可接 1 条 | T SB.fire=10 | DBO.valid=11，SB.ready=10 |  |
| 5.2.14 | SB 有效 11、就绪 11 时交接 2 条 | 缓冲内有 2 条记录，下游可接 2 条 | T SB.fire=11 | DBO.valid=11，SB.ready=11 |  |
| 5.2.15 | 仅首条出队后原次条转到首路 | 缓冲含 A、B，首路出队且无补入 | T+1 SB0.valid=1，首路负载为 B | DBO.valid=11，SB.ready=10，DBE 无新记录 |  |
| 5.2.16 | 连续背压时保持待发记录 | 仅 A 驻留，连续两拍均受阻 | T+1 SB0 仍有效且负载为 A | T、T+1 SB.ready=00，T 缓冲仅 A，无新入队 |  |
| 5.2.17 | 连续背压解除后仅交接一次 | 单条 A 连续受阻后首次获准发送 | T 至 T+1 仅 T 接收一次 A | 前两拍 SB0.valid&&!ready，T、T+1 SB0.ready=1，无补入 |  |
| 5.2.18 | 正常向量单项交接时保留本代负载 | 向量数据齐备且无匹配异常标志 | T DBE0 的地址、数据、Mask 和完整 sqPtr 对应 R0 | 仅 R0 为活动读项，DBE0.fire，isVec=vecMbCommit=allvalid=1，Mask≠0，无匹配 Fv |  |
| 5.2.19 | 对齐双路交接时次路负载取自 B | 两项均对齐，B 为正常可写项，A 和 B 负载互异 | T DBE1 的地址、数据、Mask 和完整 sqPtr 对应 B | DBE.fire=11，R1=B，B.allvalid=1，B.hasException=0，A、B 已分配且已提交 | A 的异常状态按 §10.8 分仓 |

### 5.3 异常与向量无写交接

检查 SQ 输出的写许可 vecValid。无写记录继续走 §5.4 的完成和 §2.2 的释放路径。向量需 vecMbCommit=1，以下读头均已提交，DBE0.ready=1。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 5.3.1 | 标量异常且数据齐备时交接无写记录 | 对齐缓存读头满足标量异常且数据齐备 | T DBE0.fire=1 且该记录 vecValid=0 | isVec=0，hasException=allvalid=1，vecExceptionFlag.valid=0 |  |
| 5.3.2 | 标量异常且缺数据时交接无写记录 | 对齐缓存读头满足标量异常且缺数据 | T DBE0.fire=1 且该记录 vecValid=0 | isVec=0，hasException=1，datavalid=0，vecExceptionFlag.valid=0 |  |
| 5.3.3 | 向量本项异常时交接无写记录 | 对齐缓存读头满足向量本项异常 | T DBE0.fire=1 且该记录 vecValid=0 | isVec=hasException=allvalid=1，Mask≠0，vecExceptionFlag.valid=0 |  |
| 5.3.4 | 向量零掩码时交接无写记录 | 对齐缓存读头满足向量零掩码 | T DBE0.fire=1 且该记录 vecValid=0 | isVec=allvalid=1，Mask=0，hasException=0，vecExceptionFlag.valid=0 |  |
| 5.3.5 | 向量跳过回填且旧掩码非零时交接无写记录 | 对齐缓存读头满足向量跳过回填且旧掩码非零 | T DBE0.fire=1 且该记录 vecValid=0 | isVec=1，addrvalid=datavalid=hasException=0，残留 Mask≠0，vecExceptionFlag.valid=0 |  |
| 5.3.6 | 已有向量异常标志时首路交接无写记录 | 首路向量 A 自身正常，旧标志命中 A，允许次路并发 | T DBE0 交接记录 vecValid=0 | A.isVec=vecMbCommit=allvalid=1，Mask≠0，hasException=0，Fv.valid=1，Fv.ROB=A.ROB，DBE0.ready=1 |  |

### 5.4 缓存写出完成

仅检查完成状态，物理释放见 §2.2。使用 DBO 的 sqPtr.value 和驻留历史确认代次。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 5.4.1 | 普通末记录握手后完成原槽 | 正常单片可写记录命中槽 k，当前读头已改变 | T+1 completed[k]=1 | SB.fire，sqNeedDeq=1，wline=0，DBO.sqPtr.value=k，原 completed[k]=0，vecValid=1 |  |
| 5.4.2 | 标量异常无写末记录握手后完成原槽 | 缓存异常记录与 SB 握手，原槽 k 尚未完成 | T+1 completed[k]=1 | SB.fire，vecValid=0，sqNeedDeq=1，SB.wline=0，isVec=0，hasException=1，DBO 指向 k，completed[k]=0 | 后续物理释放见 §2.2 |
| 5.4.3 | 向量异常无写末记录握手后完成原槽 | 缓存异常记录与 SB 握手，原槽 k 尚未完成 | T+1 completed[k]=1 | SB.fire，vecValid=0，sqNeedDeq=1，SB.wline=0，isVec=1，hasException=1，DBO 指向 k，completed[k]=0 | 后续物理释放见 §2.2 |

### 5.5 写出属性传递

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 5.5.1 | 保留预取链时普通写出传递 Miss 提示 | 本代合法 S2 回填 miss，随后普通记录到达 SB | SB 有效拍 prefetch=1 | 同代 S2 有写资格且 miss=1，非拆分记录到达 DBO | 仅保留预取链的构建 |
| 5.5.2 | 整行记录写许可为 0 时输出 wline=0 | 普通整行记录到达出队口 | T SB.wline=0 | DBO.valid=1，DBO.wline=1，DBO.vecValid=0 | 无写整行组合需合法来源 |
| 5.5.3 | 整行记录写许可为 1 时输出 wline=1 | 普通整行记录到达出队口 | T SB.wline=1 | DBO.valid=1，DBO.wline=1，DBO.vecValid=1 | 无写整行组合需合法来源 |

### 5.6 满缓冲同拍出入

缓冲已满，驻留顺序 A、B。两个新读位 C、D 为可独立写出的普通标量，负载互异。 T 拍出口只展示原 A、B。T 拍 DBE.ready 与两路握手前缀一致，新接收项从下一拍可见。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 5.6.1 | 满缓冲同拍移出 0 条时接收 0 条 | 下游允许移出 0 条 | T DBE.fire=00 | 缓冲满，C/D 均 committed=allvalid=1，SB.ready=00 |  |
| 5.6.2 | 满缓冲移出 0 条后保持记录顺序 | 下游允许移出 0 条 | T+1 两路依次为 A、B | 缓冲满，C/D 均 committed=allvalid=1，SB.ready=00 |  |
| 5.6.3 | 满缓冲同拍移出 1 条时接收 1 条 | 下游允许移出 1 条 | T DBE.fire=10 | 缓冲满，C/D 均 committed=allvalid=1，SB.ready=10 |  |
| 5.6.4 | 满缓冲移出 1 条后保持记录顺序 | 下游允许移出 1 条 | T+1 两路依次为 B、C | 缓冲满，C/D 均 committed=allvalid=1，SB.ready=10 |  |
| 5.6.5 | 满缓冲同拍移出 2 条时接收 2 条 | 下游允许移出 2 条 | T DBE.fire=11 | 缓冲满，C/D 均 committed=allvalid=1，SB.ready=11 |  |
| 5.6.6 | 满缓冲移出 2 条后保持记录顺序 | 下游允许移出 2 条 | T+1 两路依次为 C、D | 缓冲满，C/D 均 committed=allvalid=1，SB.ready=11 |  |

## 6. 非对齐与跨边界写出

依据为 StoreQueue.scala 第 1201–1345、1492–1494 行。

### 6.1 非对齐交接与双片归属

R0 为已分配、已提交的非对齐读头。跨 16B 时用两路表示同一条目，低片在前。以下默认同页、数据地址齐备、无异常且 DBE.ready=11。偏移 o=VA[3:0]。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 6.1.1 | 非对齐标量未跨 16B 时交接单片 | 仅 R0 有效，标量满足交接条件 | T DBE.fire=10 | isVec=0，allvalid=1，cross16Byte=0，DBE.ready=11 |  |
| 6.1.2 | 非对齐标量跨 16B 时同时交接两片 | 仅 R0 有效，标量满足交接条件 | T DBE.fire=11 | isVec=0，allvalid=1，cross16Byte=1，DBE.ready=11 |  |
| 6.1.3 | 非对齐向量未跨 16B 时交接单片 | 仅 R0 有效，向量满足交接条件 | T DBE.fire=10 | isVec=1，vecMbCommit=1，allvalid=1，cross16Byte=0，DBE.ready=11 |  |
| 6.1.4 | 非对齐向量跨 16B 时同时交接两片 | 仅 R0 有效，向量满足交接条件 | T DBE.fire=11 | isVec=1，vecMbCommit=1，allvalid=1，cross16Byte=1，DBE.ready=11 |  |
| 6.1.5 | 块内非对齐写出时按单片规则传递地址 | 未跨 16B 的记录进入 DBE | T DBE0.addr、vaddr 取原 PA、VA 向下对齐到 16B | cross16Byte=0，unaligned=1，DBE0.fire，o≠0 |  |
| 6.1.6 | 块内非对齐写出时按单片规则传递数据 | 未跨 16B 的记录进入 DBE | T DBE0.data 为原数据左移 8o 位后取低 128 位 | cross16Byte=0，unaligned=1，DBE0.fire，o≠0 |  |
| 6.1.7 | 块内非对齐写出时按单片规则传递掩码 | 未跨 16B 的记录进入 DBE | T DBE0.mask 保持原值 | cross16Byte=0，unaligned=1，DBE0.fire，o≠0 |  |
| 6.1.8 | 跨 16B 且双路就绪为 00 时整组等待 | 满足其余交接条件，仅缓冲容量不足 | T DBE.fire=00 | cross16Byte=1，DBE.ready=00 |  |
| 6.1.9 | 跨 16B 且双路就绪为 10 时整组等待 | 满足其余交接条件，仅缓冲容量不足 | T DBE.fire=00 | cross16Byte=1，DBE.ready=10 |  |
| 6.1.10 | 跨 16B 交接时按双片规则生成源指针 | 同页拆分两片同时交接 | T 两路 sqPtr 均为 R0 完整指针 | cross16Byte=1，crossPageWithHit=0，DBE.fire=11，o≠0 |  |
| 6.1.11 | 跨 16B 交接时按双片规则生成释放标志 | 同页拆分两片同时交接 | T sqNeedDeq=(0,1) | cross16Byte=1，crossPageWithHit=0，DBE.fire=11，o≠0 |  |
| 6.1.12 | 跨 16B 交接时按双片规则生成整行标志 | 同页拆分两片同时交接 | T wline=(0,0) | cross16Byte=1，crossPageWithHit=0，DBE.fire=11，o≠0 |  |
| 6.1.13 | 跨 16B 交接时按双片规则生成预取提示 | 同页拆分两片同时交接 | T prefetch=(0,0) | cross16Byte=1，crossPageWithHit=0，DBE.fire=11，o≠0 | 仅保留预取链的构建 |
| 6.1.14 | 跨 16B 交接时按双片规则生成字节分布 | 同页拆分两片同时交接 | T 两路 Mask 为原 16 位 Mask 左移 o 后的低、高 16 位 | cross16Byte=1，crossPageWithHit=0，DBE.fire=11，o≠0 |  |
| 6.1.15 | 跨 16B 交接时按双片规则生成数据分布 | 同页拆分两片同时交接 | T 两路 data 为原 128 位数据左移 8o 后的低、高 128 位 | cross16Byte=1，crossPageWithHit=0，DBE.fire=11，o≠0 |  |
| 6.1.16 | 跨 16B 交接时按双片规则生成虚拟地址 | 同页拆分两片同时交接 | T 低片 VA 按 8B 向下对齐，高片取低片 VA+8 | cross16Byte=1，crossPageWithHit=0，DBE.fire=11，o≠0 |  |
| 6.1.17 | 跨 16B 交接时按双片规则生成同页物理地址 | 同页拆分两片同时交接 | T 低片 PA 按 8B 向下对齐，高片取低片 PA+8 | cross16Byte=1，crossPageWithHit=0，DBE.fire=11，o≠0 |  |

### 6.2 跨页许可与 MAB 回执

H=crossPageWithHit，G=crossPageCanDeq。doDeq=H && G && DBE0.fire。默认跨 16B、已提交且双路就绪。H=0 时使用本地计算地址。 异常场景的 R0 为已分配、已提交的可缓存非对齐标量。按 H、G 组合关联 §6.2.3、§6.2.5、§6.2.8 的地址和回执检查，读推进见 §6.3.1。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 6.2.1 | 正常跨页请求等许可时整组等待 | 无异常，命中当前读头，许可为 0 | T DBE.fire=00 | H=1，G=0，hasException=0，allvalid=1，DBE.ready=11 |  |
| 6.2.2 | 正常跨页请求获准时双片交接 | 无异常，命中当前读头，许可为 1 | T DBE.fire=11 | H=1，G=1，hasException=0，allvalid=1，DBE.ready=11 |  |
| 6.2.3 | 跨页获准时高片使用 MAB 物理地址 | MAB 地址与本地相邻地址不同 | T DBE1.addr=MAB.paddr | H=G=1，DBE.fire=11，MAB.paddr≠低片 PA+8 |  |
| 6.2.4 | 许可属于后项时当前同页高片使用本地地址 | A 在读头，MAB 为 B 提供不同地址 | T A 的 DBE1.addr 为 A 的 8B 对齐 PA 加 8 | H=0，G=1，DBE.fire=11，MAB 对应 B≠A |  |
| 6.2.5 | 许可命中且交接时回执 MAB | 许可命中且交接 | T doDeq=1 | H=1，G=1，DBE0.fire=1 |  |
| 6.2.6 | 许可命中但背压时不回执 MAB | 命中且许可已到，仅首路就绪 | T doDeq=0 | H=G=1，DBE.ready=10，DBE0.fire=0 |  |
| 6.2.7 | 许可未命中读头时不回执 MAB | 许可未命中读头 | T doDeq=0 | H=0，G=1，DBE0.fire=1 |  |
| 6.2.8 | 异常排空未获许可时不回执 MAB | 异常排空未获许可 | T doDeq=0 | H=1，G=0，DBE0.fire=1，hasException=1 |  |
| 6.2.9 | 正常项仍等许可时不回执 MAB | 正常项仍等许可 | T doDeq=0 | H=1，G=0，DBE0.fire=0，hasException=0 |  |
| 6.2.10 | 同页标量异常缺数据时双片无写排空 | 跨 16B 读头有异常、缺数据，同页 | T DBE.fire=11，两片 vecValid 均为 0 | H=0，G=0，isVec=0，hasException=1，datavalid=0，DBE.ready=11 |  |
| 6.2.11 | 跨页已获许可标量异常缺数据时双片无写排空 | 跨 16B 读头有异常、缺数据，跨页已获许可 | T DBE.fire=11，两片 vecValid 均为 0 | H=1，G=1，isVec=0，hasException=1，datavalid=0，DBE.ready=11 |  |
| 6.2.12 | 跨页未获许可标量异常缺数据时双片无写排空 | 跨 16B 读头有异常、缺数据，跨页未获许可 | T DBE.fire=11，两片 vecValid 均为 0 | H=1，G=0，isVec=0，hasException=1，datavalid=0，DBE.ready=11 |  |
| 6.2.13 | 收到同微操作的向量跨页匹配信息时，当前读头建立向量提交标志 | 首个读取位置是已分配的向量跨页条目。对应的 MAB 接口输入 `io.maControl.toStoreQueue.withSamePtr=1`，本拍没有匹配的向量 COMMIT/FLUSH 反馈。 | 下一拍 `vecMbCommit(rdataPtrExt(0).value)` 对应 T 拍槽位的值置 1。其他槽位各自按自身更新事件处理。 | T 拍采 `withSamePtr`、`rdataPtrExt(0)`、目标 `allocated/isVec` 和各路向量反馈，记录 T 拍目标的 `vecMbCommit=0`。 | `withSamePtr` 的匹配判定由 MAB 提供。 |
| 6.2.14 | 许可组合 00 时异常双片保留原源指针 | 跨 16B 标量异常缺数据，两片已交接 | T 两片 sqPtr 均为 R0 完整指针 | (H,G)=00，hasException=1，datavalid=0，DBE.fire=11 |  |
| 6.2.15 | 许可组合 00 时异常双片保留原结束标记 | 跨 16B 标量异常缺数据，两片已交接 | T sqNeedDeq=(0,1) | (H,G)=00，hasException=1，datavalid=0，DBE.fire=11 |  |
| 6.2.16 | 许可组合 11 时异常双片保留原源指针 | 跨 16B 标量异常缺数据，两片已交接 | T 两片 sqPtr 均为 R0 完整指针 | (H,G)=11，hasException=1，datavalid=0，DBE.fire=11 |  |
| 6.2.17 | 许可组合 11 时异常双片保留原结束标记 | 跨 16B 标量异常缺数据，两片已交接 | T sqNeedDeq=(0,1) | (H,G)=11，hasException=1，datavalid=0，DBE.fire=11 |  |
| 6.2.18 | 许可组合 10 时异常双片保留原源指针 | 跨 16B 标量异常缺数据，两片已交接 | T 两片 sqPtr 均为 R0 完整指针 | (H,G)=10，hasException=1，datavalid=0，DBE.fire=11 |  |
| 6.2.19 | 许可组合 10 时异常双片保留原结束标记 | 跨 16B 标量异常缺数据，两片已交接 | T sqNeedDeq=(0,1) | (H,G)=10，hasException=1，datavalid=0，DBE.fire=11 |  |

### 6.3 双片读推进与写出完成

以下隔离其他完成原因。检查双片顺序时使用 §5.2 的通用首路转移规则。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 6.3.1 | 高片进入缓冲时原条目仅贡献一个读位 | 同一源指针的低高片同时交接 | T sqReadCnt=1 | DBE.fire=11，sqPtr 均为 R0，sqNeedDeq=(0,1)，R1 无完成事件 |  |
| 6.3.2 | 双片等待且就绪为 00 时保持读头 | 跨 16B 读头仅因容量不足等待 | T+1 rdataPtrExt(0) 保持 | DBE.ready=00，普通跨 16B 读头具备其余资格 |  |
| 6.3.3 | 双片等待且就绪为 10 时保持读头 | 跨 16B 读头仅因容量不足等待 | T+1 rdataPtrExt(0) 保持 | DBE.ready=10，普通跨 16B 读头具备其余资格 |  |
| 6.3.4 | 两片同拍写出时按低高顺序交接 | 两路已驻留同一条目的双片，下游双路就绪 | T SB0、SB1 依次接收原低、高片 | DBO.valid=11，同槽连续两片，SB.ready=11 |  |
| 6.3.5 | 低片单独握手时原槽仍未完成 | 低片先交接，高片仍驻留 | T+1 completed[k]=0 | 同槽双片驻留，SB.ready=10，低片 sqNeedDeq=0，completed[k]=0 |  |
| 6.3.6 | 高片握手时原槽完成 | 同一双片组的末片交接 | T+1 completed[k]=1 | 高片 SB.fire，sqNeedDeq=1，wline=0，DBO.sqPtr.value=k |  |

## 7. MMIO 事务管理

依据为 StoreQueue.scala 第 841–918、1055–1089、1153–1165 行。

### 7.1 请求资格、响应与写回

普通标量 MMIO 从启动至 WB.fire 要求 R0=D。s_wait 按保存身份关联原事务。内部 scommit(T) 取 io.rob.scommit(T−1)。资格 K 为 pendingst=1、队头完整 ROB 等于 pendingPtr、allocated=pending=addrvalid=datavalid=1 且 hasException=0。T 采 K，T+1 使用寄存资格，T+2 观察请求态。单项阻塞时仅改变指定条件。UC 为 io.uncache，WB 为 io.mmioStout。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 7.1.1 | 复位后 MMIO 状态机为空闲 | 完成复位且不注入 MMIO | `mmioState=s_idle` | reset 释放，无 MMIO 请求刺激，采复位后的观察窗口 |  |
| 7.1.2 | MMIO 队头资格成立后进入请求态 | 空闲且前拍无有效资格，当前首次满足 K | T+2 mmioState=s_req | s_idle，T−1 K=0，T K=1，队头稳定 |  |
| 7.1.3 | MMIO 队头 pendingst=0 时保持空闲 | 仅 pendingst=0 阻止启动 | T+2 mmioState=s_idle | s_idle，T−1 K=0，T pendingst=0，K 其余项成立 |  |
| 7.1.4 | MMIO 队头 robIdx≠pendingPtr 时保持空闲 | 仅 robIdx≠pendingPtr 阻止启动 | T+2 mmioState=s_idle | s_idle，T−1 K=0，T robIdx≠pendingPtr，K 其余项成立 |  |
| 7.1.5 | MMIO 队头 datavalid=0 时保持空闲 | 仅 datavalid=0 阻止启动 | T+2 mmioState=s_idle | s_idle，T−1 K=0，T datavalid=0，K 其余项成立 |  |
| 7.1.6 | MMIO 队头 hasException=1 时保持空闲 | 仅 hasException=1 阻止启动 | T+2 mmioState=s_idle | s_idle，T−1 K=0，T hasException=1，K 其余项成立 |  |
| 7.1.7 | 普通 MMIO 请求有效时通知 ROB | 请求有效且下游暂未接收 | T storeMmio=1，storeMmioUop 的 ROB 槽号对应队头 | s_req，非 CBO，wfiReq=0，UC.req.ready=0 |  |
| 7.1.8 | MMIO 地址位 3 为 0 时发送低半负载 | 请求有效，两个半区的内容可区分 | T UC.req.data、mask 分别取低 64 位和低 8 位 | UC.req.valid，nc=0，普通MMIO，原 PA[3]=0，两半数据、Mask 不同 |  |
| 7.1.9 | MMIO 地址位 3 为 1 时发送高半负载 | 请求有效，两个半区的内容可区分 | T UC.req.data、mask 分别取高 64 位和高 8 位 | UC.req.valid，nc=0，普通MMIO，原 PA[3]=1，两半数据、Mask 不同 |  |
| 7.1.10 | MMIO 请求受阻时保持负载 | 请求有效，下游连续两拍未就绪 | T+1 UC.req 仍有效且保持原addr、vaddr、data、mask、id、ROB 身份 | s_req，UC.req.valid=1，T 至 T+1 ready=0，wfiReq=0，正常事务 |  |
| 7.1.11 | MMIO 请求首次握手后进入 s_resp | 请求首拍即被接收 | T+1 mmioState=s_resp | s_req 首拍，UC.req.fire，正常事务 |  |
| 7.1.12 | MMIO 请求解除背压后仅握手一次 | 请求持续受阻后首次就绪 | T 至 T+1 仅 T 接收该事务一次 | 前拍 UC.req.valid&&!ready，T 至 T+1 ready=1，s_req，wfiReq=0，正常事务 |  |
| 7.1.13 | MMIO 正常写回受阻时保持负载 | 正常写回有效，下游连续两拍未就绪 | T+1 WB 仍有效且保持原ROB、异常位、flushPipe=0、debug.isMMIO=!memBackTypeMM | s_wb，WB.valid=1，T 至 T+1 ready=0，wfiReq=0，正常事务 |  |
| 7.1.14 | MMIO 正常写回首次握手后进入 s_wait | 正常写回首拍即被接收 | T+1 mmioState=s_wait | s_wb 首拍，WB.fire，正常事务 |  |
| 7.1.15 | MMIO 正常写回解除背压后仅握手一次 | 正常写回持续受阻后首次就绪 | T 至 T+1 仅 T 接收该事务一次 | 前拍 WB.valid&&!ready，T 至 T+1 ready=1，s_wb，wfiReq=0，正常事务 |  |
| 7.1.16 | MMIO 请求握手清除槽位待发标记 | 普通 MMIO 满足 s_req，UC.req.fire，nc=0 | T+1 pending[D]=0 | s_req，UC.req.fire，nc=0 |  |
| 7.1.17 | MMIO 请求握手建立在途状态 | 普通 MMIO 满足 s_req，UC.req.fire，nc=0 | T+1 noPending=0 | s_req，UC.req.fire，nc=0 |  |
| 7.1.18 | MMIO 正常响应进入写回态 | 普通 MMIO 满足 s_resp，UC.resp.fire，nc=0，错误位 00 | T+1 mmioState=s_wb | s_resp，UC.resp.fire，nc=0，错误位 00 |  |
| 7.1.19 | MMIO 响应恢复空闲许可条件 | 普通 MMIO 满足 s_resp，UC.resp.fire，nc=0 | T+1 noPending=1 | s_resp，UC.resp.fire，nc=0 |  |
| 7.1.20 | MMIO 写回握手后完成队头 | 普通 MMIO 满足 WB.fire，D 为当前普通 MMIO | T+1 completed[D]=1 | WB.fire，D 为当前普通 MMIO |  |
| 7.1.21 | MMIO 写回握手后读指针推进一项 | 普通 MMIO 满足 WB.fire，R1 无读取完成 | T+1 rdataPtrExt(0)=T 拍 R0+1 | WB.fire，R1 无读取完成 |  |
| 7.1.22 | MMIO 等待提交时保持状态 | 普通 MMIO 满足 s_wait，内部 scommit=0 | T+1 mmioState=s_wait | s_wait，内部 scommit=0 |  |
| 7.1.23 | MMIO 收到提交后返回空闲 | 普通 MMIO 满足 s_wait，内部 scommit>0 | T+1 mmioState=s_idle | s_wait，内部 scommit>0 |  |
| 7.1.24 | MMIO 在 s_req 阶段未获提交许可时阻止提交 | 提交头满足其余条件，当前状态为 s_req | T commitCount=0 | mmioState=s_req，scommit=0，提交头有效且满足 ROB 边界 |  |
| 7.1.25 | MMIO 在 s_resp 阶段未获提交许可时阻止提交 | 提交头满足其余条件，当前状态为 s_resp | T commitCount=0 | mmioState=s_resp，scommit=0，提交头有效且满足 ROB 边界 |  |
| 7.1.26 | MMIO 在 s_wb 阶段未获提交许可时阻止提交 | 提交头满足其余条件，当前状态为 s_wb | T commitCount=0 | mmioState=s_wb，scommit=0，提交头有效且满足 ROB 边界 |  |
| 7.1.27 | MMIO 在 s_wait 阶段未获提交许可时阻止提交 | 提交头满足其余条件，当前状态为 s_wait | T commitCount=0 | mmioState=s_wait，scommit=0，提交头有效且满足 ROB 边界 |  |
| 7.1.28 | MMIO 获得提交许可后提交队头 | 写回已成功，C 指向仍在队的原 MMIO 槽 | T+1 按 T 拍 C 定位，committed[C]=1 | s_wait，scommit>0，C 命中原槽，allocated[C]=1，waitStoreS2=needCancel=0，robIdx 不晚于上拍 pendingPtr |  |
| 7.1.29 | MMIO 位于读位 0 时阻止该位普通写出 | 普通路径其余条件满足 | T DBE0.valid=0 | R0.mmio=1，已分配且 committed=allvalid=1，非拆分 | 仅适用于存在该提交窗口的事务 |
| 7.1.30 | MMIO 位于读位 1 时阻止该位普通写出 | 普通路径其余条件满足 | T DBE1.valid=0 | R1.mmio=1，已分配且 committed=allvalid=1，非拆分，R0 为普通项 | 仅适用于存在该提交窗口的事务 |
| 7.1.31 | MMIO 读头阻止后项普通写出 | 后项可独立写出 | T DBE1.valid=0 | R0.mmio=1，R1 为 committed=allvalid=1 的普通对齐项，非双片 | 需满足提交顺序 |
| 7.1.32 | 普通 MMIO 请求负载对应原队头 | 请求有效，原队头身份稳定 | T UC.req 的 addr、vaddr、robIdx、memBackTypeMM 来自原事务，id=R0.value | 普通 MMIO，s_req，UC.req.valid=1，nc=0，R0=D，跟踪原槽 |  |

### 7.2 错误响应与事务隔离

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 7.2.1 | MMIO 响应错误位 10 时写回 SAF | 等待当前请求响应，错误位为 10 | T+1 WB 有效，新增异常仅为 SAF | s_resp，UC.resp.fire，nc=0，普通 MMIO，(denied,corrupt)=10 |  |
| 7.2.2 | MMIO 响应错误位 01 时写回 HWE | 等待当前请求响应，错误位为 01 | T+1 WB 有效，新增异常仅为 HWE | s_resp，UC.resp.fire，nc=0，普通 MMIO，(denied,corrupt)=01 |  |
| 7.2.3 | MMIO 响应错误位 11 时写回 SAF | 等待当前请求响应，错误位为 11 | T+1 WB 有效，新增异常仅为 SAF | s_resp，UC.resp.fire，nc=0，普通 MMIO，(denied,corrupt)=11 |  |
| 7.2.4 | 异常 MMIO 写回后返回空闲 | 当前 WB 携带有效异常 | T+1 mmioState=s_idle | 普通 MMIO，WB.fire，StaCfg 异常非零 |  |
| 7.2.5 | MMIO 出错后新 MMIO 写回不继承旧异常 | 错误事务已结束，新事务正常响应 | 新事务 WB 有效拍 SAF=HWE=0 | 历史 MMIO 异常 WB.fire，新身份 MMIO 响应 fire，错误位 00 |  |
| 7.2.6 | MMIO 出错后新 CMO 写回不继承旧异常 | 错误事务已结束，新事务正常响应 | 新事务 WB 有效拍 SAF=HWE=0 | 历史 MMIO 异常 WB.fire，新身份 CMO 响应 fire，错误位 00 |  |

### 7.3 WFI 与重定向期间的 MMIO

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 7.3.1 | WFI 暂停未握手的普通 MMIO请求 | 已进入请求阶段，WFI 有效 | T mmioReq.valid=0 | 普通 MMIO，s_req，wfiReq=1 |  |
| 7.3.2 | WFI 解除后恢复普通 MMIO请求 | 前拍被 WFI 暂停，当前资格仍成立 | T mmioReq.valid=1，身份仍为原事务 | 普通 MMIO，s_req，wfiReq 从 1 变 0 |  |
| 7.3.3 | 普通 MMIO在 WFI 期间接收正常响应 | 请求早已握手，WFI 期间收到正常响应 | T+1 mmioState=s_wb | 普通 MMIO，s_resp，UC.resp.fire，nc=0，wfiReq=1，错误位 00 |  |
| 7.3.4 | 普通 MMIO在 WFI 期间完成正常写回 | 正常写回等待时下游就绪 | T+1 mmioState=s_wait | 普通 MMIO，s_wb，WB.ready=1，异常位全零，wfiReq=1 |  |
| 7.3.5 | BR 取消年轻项时已发 MMIO 继续等待 | 老 MMIO 正等待响应，BR 只命中年轻项 | T+1 mmioState=s_resp | BR=1，普通 MMIO，s_resp，UC.resp.valid=0，老项未命中 BR，存在年轻项 allocated=1、committed=0、needFlush=1 |  |

## 8. NC 事务管理

依据为 StoreQueue.scala 第 523–528、925–990、1175–1177、1214–1242、1445–1446 行。

### 8.1 NC 复位与属性回填

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 8.1.1 | 复位后 NC 状态机为空闲 | 完成复位且不注入 NC | `ncState=nc_idle` | reset 释放，无 NC 请求刺激，采复位后的观察窗口 |  |
| 8.1.2 | 地址更新获准时保存 nc=0 | S1 命中并允许更新，输入 NC 属性为 0 | T+1 nc[k]=0 | S1.fire，sqIdx=k，miss=0，updateAddrValid=1，S1.nc=0 |  |
| 8.1.3 | 地址更新获准时保存 nc=1 | S1 命中并允许更新，输入 NC 属性为 1 | T+1 nc[k]=1 | S1.fire，sqIdx=k，miss=0，updateAddrValid=1，S1.nc=1 |  |

### 8.2 NC 请求资格、负载与背压

准入条件 N 为 ncState=nc_idle，R0 的 allocated=nc=committed=allvalid=1，completed=isVec=hasException=mmio=0，且非 CBO。请求检查默认 WFI 无效、无 MMIO 或 CMO 抢占。Ack 指 UC.idResp.valid && nc，最终应答指 UC.resp.fire && nc。O 为稳定的 uncacheOutstanding。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 8.2.1 | NC 读头满足资格时进入请求态 | 普通标量首次满足 N | T+1 ncState=nc_req | N 成立，wfiReq=0 |  |
| 8.2.2 | NC 启动时锁存等待槽号 | R0 满足准入，槽号 k 与旧值不同 | T+1 ncWaitRespPtrReg=k | N 成立，R0.value=k，k≠旧值 |  |
| 8.2.3 | NC 读头 committed=0 时保持空闲 | 仅 committed=0 不满足 N | T+1 ncState=nc_idle | committed=0，N 其余条件成立 |  |
| 8.2.4 | NC 读头 datavalid=0 时保持空闲 | 仅 datavalid=0 不满足 N | T+1 ncState=nc_idle | datavalid=0，N 其余条件成立 |  |
| 8.2.5 | NC 读头 completed=1 时保持空闲 | 仅 completed=1 不满足 N | T+1 ncState=nc_idle | completed=1，N 其余条件成立 | 取 O=1 的 Ack 后读头尚未推进拍 |
| 8.2.6 | NC 请求有效时负载对应锁存事务 | 当前普通请求有效，R0 未换代 | T UC.req 的 addr、vaddr、robIdx、memBackTypeMM、id 对应原请求，id 取原槽号 | ncState=nc_req，wfiReq=0，UC.req.valid&&nc，保存 R0 历史 |  |
| 8.2.7 | NC 地址位 3 为 0 时发送低半负载 | 请求有效，两个半区的内容可区分 | T UC.req.data、mask 分别取低 64 位和低 8 位 | UC.req.valid，nc=1，普通NC，原 PA[3]=0，两半数据、Mask 不同 |  |
| 8.2.8 | NC 地址位 3 为 1 时发送高半负载 | 请求有效，两个半区的内容可区分 | T UC.req.data、mask 分别取高 64 位和高 8 位 | UC.req.valid，nc=1，普通NC，原 PA[3]=1，两半数据、Mask 不同 |  |
| 8.2.9 | NC 请求首拍就绪时进入 Ack 等待态 | 进入请求态首拍即握手 | T+1 ncState=nc_req_ack | 前拍满足 N，T UC.req.fire&&nc |  |
| 8.2.10 | NC 请求背压解除时进入 Ack 等待态 | 连续受阻后首次握手 | T+1 ncState=nc_req_ack | 此前有连续 ncReq.valid&&!ready，T UC.req.fire&&nc |  |
| 8.2.11 | NC 请求受阻时保持负载 | 连续两拍下游未就绪 | T+1 ncReq 仍有效且地址、数据、Mask、id 保持 | nc_req，连续两拍 wfiReq=0，UC.req.ready=0 |  |
| 8.2.12 | NC 请求发出后未收到 Ack 时继续等待 | 请求已握手，当前无 NC Ack | T+1 ncState=nc_req_ack | nc_req_ack，UC.idResp.valid=0 |  |
| 8.2.13 | 有效非 NC Ack 不触发 NC 完成 | 已发出的普通 MMIO 收到自身 Ack，NC 空闲 | T ncDeqTrigger=0 | O=1，nc_idle，UC.idResp.valid=1，bits.nc=0，无其他完成源 |  |

### 8.3 关闭 outstanding 时的应答与完成

O=0。用进入请求态时保存的槽号和在途历史关联响应。错误位顺序为 (denied,corrupt)。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 8.3.1 | 关闭 outstanding 时 Ack 使原请求进入最终应答等待态 | A 等待 Ack，最终应答尚未到达 | T+1 ncState=nc_resp | O=0，nc_req_ack，Ack(A)，UC.resp.valid=0，completed[A]=0 |  |
| 8.3.2 | 关闭 outstanding 时 Ack 使原请求保留未完成状态 | A 等待 Ack，最终应答尚未到达 | T+1 completed[A]=0 | O=0，nc_req_ack，Ack(A)，UC.resp.valid=0，completed[A]=0 |  |
| 8.3.3 | 关闭 outstanding 且最终响应未到时继续等待 | A 已收到 Ack，当前无响应 | T+1 ncState=nc_resp | O=0，nc_resp，UC.resp.valid=0 |  |
| 8.3.4 | 关闭 outstanding 时错误位 00 的最终响应结束等待 | 当前 NC 响应错误位为 00 | T+1 ncState=nc_idle | O=0，nc_resp，UC.resp.fire&&nc，错误位 00 |  |
| 8.3.5 | 关闭 outstanding 时错误位 10 的最终响应结束等待 | 当前 NC 响应错误位为 10 | T+1 ncState=nc_idle | O=0，nc_resp，UC.resp.fire&&nc，错误位 10 |  |
| 8.3.6 | 关闭 outstanding 时错误位 01 的最终响应结束等待 | 当前 NC 响应错误位为 01 | T+1 ncState=nc_idle | O=0，nc_resp，UC.resp.fire&&nc，错误位 01 |  |
| 8.3.7 | 关闭 outstanding 时错误位 11 的最终响应结束等待 | 当前 NC 响应错误位为 11 | T+1 ncState=nc_idle | O=0，nc_resp，UC.resp.fire&&nc，错误位 11 |  |
| 8.3.8 | 关闭 outstanding 时最终响应完成原槽 | 收到 A 的最终响应 | T+1 completed[A]=1 | O=0，nc_resp，UC.resp.fire&&nc，A=ncWaitRespPtrReg，原 completed[A]=0 |  |

### 8.4 开启 outstanding 时的 Ack 与迟到应答

O=1。Ack.mid 为 SQ 槽号，Uncache 的 sid 用于其内部关联。迟到响应按已握手事务历史注入，隔离其他完成源。 §8.4.10 和 §8.4.11 使用同一历程。A 已 Ack 并释放，B 为已发出的 MMIO。T 拍仅 A 的正常最终响应到达，按 §8.4.5 查完成触发。T+1 收到 B 自身正常响应，按 §7.1.18 和 §7.1.19 查 T+2 的 B 写回及许可条件。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 8.4.1 | 单笔 NC 收到 Ack 后退出 Ack 等待 | 仅 A 在途，Ack.mid 指向 A | T+1 ncState=nc_idle | O=1，nc_req_ack，Ack.mid=A，A 原未完成 |  |
| 8.4.2 | 单笔 NC 收到 Ack 后完成 mid 所属槽 | 仅 A 在途，Ack.mid 指向 A | T+1 completed[A]=1 | O=1，nc_req_ack，Ack.mid=A，A 原未完成 |  |
| 8.4.3 | A 最终响应未到时后继 B 可以发请求 | A 已 Ack 且读头推进至 B，T 拍 B 满足 N | T+1 UC.req.valid=1，nc=1 且 id=B.value | O=1，A 已 Ack 未响应，T R0=B 且 N 成立，T+1 wfiReq=0，出口无抢占 |  |
| 8.4.4 | A 最终响应未到时 B 的 Ack 仅完成 B | A 已 Ack，B 为新请求，槽号不同 | T 完成写使能仅命中 B | O=1，nc_req_ack，A 仍待最终响应，Ack.mid=B，A≠B，无其他完成 |  |
| 8.4.5 | 开启 outstanding 时迟到响应 00 不重复完成 | 已 Ack 的 A 返回错误位 00 的最终响应 | T ncDeqTrigger=0 | O=1，A 已 Ack，UC.resp.fire&&nc，错误位 00，无并发 NC Ack |  |
| 8.4.6 | 开启 outstanding 时迟到响应 10 不重复完成 | 已 Ack 的 A 返回错误位 10 的最终响应 | T ncDeqTrigger=0 | O=1，A 已 Ack，UC.resp.fire&&nc，错误位 10，无并发 NC Ack |  |
| 8.4.7 | 开启 outstanding 时迟到响应 01 不重复完成 | 已 Ack 的 A 返回错误位 01 的最终响应 | T ncDeqTrigger=0 | O=1，A 已 Ack，UC.resp.fire&&nc，错误位 01，无并发 NC Ack |  |
| 8.4.8 | 开启 outstanding 时迟到响应 11 不重复完成 | 已 Ack 的 A 返回错误位 11 的最终响应 | T ncDeqTrigger=0 | O=1，A 已 Ack，UC.resp.fire&&nc，错误位 11，无并发 NC Ack |  |
| 8.4.9 | 迟到响应与新 Ack 同拍时只完成新请求 | A 最终响应与 B 的 Ack 同拍，A、B 槽号不同 | T NC 完成写仅命中 B | O=1，UC.resp.fire&&nc 属 A，Ack.mid=B，A≠B | 并发需接口支持 |
| 8.4.10 | 迟到 NC 最终响应保持 MMIO 等待状态 | A 已 Ack，普通 MMIO 已发出且正在等待自身应答 | T+1 mmioState=s_resp | O=1，s_resp，noPending=0，UC.resp.fire&&nc 属于 A，无 CMO 响应 | SQ 接口隔离场景 |
| 8.4.11 | 迟到 NC 最终响应保留 MMIO 在途标记 | A 已 Ack，普通 MMIO 已发出且正在等待自身应答 | T+1 noPending=0 | O=1，s_resp，noPending=0，UC.resp.fire&&nc 属于 A，无 CMO 响应 | SQ 接口隔离场景 |

### 8.5 NC 异常完成与读取推进

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 8.5.1 | 标量 NC 异常提交时直接完成 | NC 异常条目本拍提交 | T+1 completed[k]=1 | nc=hasException=1，isVec=0，commitVec 命中 k |  |
| 8.5.2 | 标量 NC 异常读头不启动普通请求 | 异常项到达读头，当前状态机空闲 | T+1 ncState=nc_idle，原项未获请求资格 | nc_idle，R0 已分配，nc=hasException=1，isVec=0 |  |
| 8.5.3 | 对齐向量 NC 异常提交时直接完成 | NC 异常条目本拍提交 | T+1 completed[k]=1 | nc=hasException=1，isVec=1，commitVec 命中 k，unaligned=0，vecMbCommit=1 |  |
| 8.5.4 | 对齐向量 NC 异常读头不启动普通请求 | 异常项到达读头，当前状态机空闲 | T+1 ncState=nc_idle，原项未获请求资格 | nc_idle，R0 已分配，nc=hasException=1，isVec=1，unaligned=0 |  |
| 8.5.5 | NC 完成与跨 16B 高片交接命中同一 owner 时读指针只计一次 | 当前读头 A 为跨 16B 标量 NC 异常条目，地址和数据有效，且 `allocated=1`、`committed=1`、`completed=1`、`nc=1`、`hasException=1`。低、高片在同拍进入 DataBuffer，两片 `sqPtr` 均为 A，低片 `sqNeedDeq=0`、高片 `sqNeedDeq=1`；隔离其他读指针推进事件。 | T sqReadCnt=1 | R0=A，allocated=completed=nc=1，双片 DBE.fire=11，sqPtr 都为 A，sqNeedDeq=(0,1)，R1 无完成 | 双片排空与写屏蔽按第 6 章检查 |
| 8.5.6 | 连续 1 个已完成 NC 读位推进 1 项 | 从 R0 起恰有 1 项满足 NC 读取条件 | T+1 rdataPtrExt(0)=T 拍 R0+1 | 从 R0 起 allocated&&completed&&nc 前缀=1，无 DBE 或 WB 交接 | 双项可用已异常的 NC 提交构造 |
| 8.5.7 | 连续 2 个已完成 NC 读位推进 2 项 | 从 R0 起恰有 2 项满足 NC 读取条件 | T+1 rdataPtrExt(0)=T 拍 R0+2 | 从 R0 起 allocated&&completed&&nc 前缀=2，无 DBE 或 WB 交接 | 双项可用已异常的 NC 提交构造 |

### 8.6 NC 与 WFI

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 8.6.1 | WFI 有效时已具备资格的 NC 仍进入请求态 | 普通标量准入与 WFI 同拍 | T+1 ncState=nc_req | N 成立，wfiReq=1 |  |
| 8.6.2 | WFI 有效时暂停 NC 请求 | 原请求尚未握手，WFI 有效 | T ncReq.valid=0 | nc_req，wfiReq=1 |  |
| 8.6.3 | WFI 解除时恢复 NC 请求 | 原请求尚未握手，WFI 由高转低 | T ncReq.valid=1 | nc_req，前拍 wfiReq=1，T wfiReq=0 |  |
| 8.6.4 | NC 请求握手保持 noPending | 当前无其他 Pending，只有 NC 请求握手 | T+1 noPending=1 | noPending=1，UC.req.fire&&nc，无 CMO 握手 |  |

### 8.7 NC Difftest 事件

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 8.7.1 | 主存后备 NC 请求仅在合法握手时产生 Difftest 事件 | 启用 `EnableDifftest`，普通 NC 请求握手且 `memBackTypeMM=1`。 | NC 事件及 payload 对应该请求 owner，不以 valid 单独触发事件。 | `EnableDifftest=1 && ncReq.fire && ncReq.bits.memBackTypeMM`，关联同一请求的地址、数据和 Mask。 | 仅保留 NC Difftest 输出的构建 |

### 8.8 ncStall 与在途顺序

普通路径读位 0 看自身 nc，读位 1 看自身和前一位的 nc。前六项的两个读位均已分配、已提交、对齐且无异常。第 4 至 6 项中 B 为地址数据齐备的普通缓存后项。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 8.8.1 | 读位 0 为 NC 时阻止读位 0 普通交接 | 两读位仅 R0 为 NC，其余普通交接资格满足 | T DBE0.valid=0 | (R0.nc,R1.nc)=10，allvalid=11，DBE.ready=11，nc_idle |  |
| 8.8.2 | 读位 1 为 NC 时阻止读位 1 普通交接 | 两读位仅 R1 为 NC，其余普通交接资格满足 | T DBE1.valid=0 | (R0.nc,R1.nc)=01，allvalid=11，DBE.ready=11，nc_idle |  |
| 8.8.3 | 读位 0 为 NC 时阻止读位 1 普通交接 | 两读位仅 R0 为 NC，其余普通交接资格满足 | T DBE1.valid=0 | (R0.nc,R1.nc)=10，allvalid=11，DBE.ready=11，nc_idle |  |
| 8.8.4 | NC 最终应答等待期间阻止普通后项越过 | 关闭 outstanding，A 在读头等待最终响应，B 紧随 | T DBE1.valid=0 | O=0，nc_resp，R0=A，R1=B，DBE.ready=11，UC.resp.valid=0 |  |
| 8.8.5 | NC 最终应答到达当拍阻止普通后项越过 | 关闭 outstanding，A 在读头等待最终响应，B 紧随 | T DBE1.valid=0 | O=0，nc_resp，R0=A，R1=B，DBE.ready=11，UC.resp.fire&&nc |  |
| 8.8.6 | NC 读头移走后普通后项恢复交接 | T 拍 A 已完成，紧随的 B 即将成为读头 | T+1 DBE0.fire=1，sqPtr=B | R0 为已完成 NC，R1=B，B.committed=allvalid=1，T+1 DBE0.ready=1，无其他阻塞 |  |
| 8.8.7 | BR 取消年轻项时 NC 保持 nc_req_ack | 老 NC 已经发出，等待事件未到 | T+1 ncState=nc_req_ack | BR=1，老项未命中，ncState=nc_req_ack，UC.idResp.valid=0，存在年轻项 allocated=1、committed=0、needFlush=1 |  |
| 8.8.8 | BR 取消年轻项时 NC 保持 nc_resp | 老 NC 已经发出，等待事件未到 | T+1 ncState=nc_resp | BR=1，老项未命中，ncState=nc_resp，O=0，UC.resp.valid=0，存在年轻项 allocated=1、committed=0、needFlush=1 |  |

## 9. CMO 与 CBO.zero 管理

依据为 StoreQueue.scala 第 609–615、845–911、994–1053、1091–1108 行。

### 9.1 非零 CBO 排空与 CMO 请求

CM.req、CM.resp 分别表示 cmoOpReq、cmoOpResp，flush 表示 flushSbuffer。普通非零 CBO 使用 §7.1 的 K 进入 s_req，deqCanDoCbo=1。隔离 CBO.zero 排空脉冲。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 9.1.1 | 复位后 CBO 控制为空闲 | 复位释放后尚无请求 | cboFlushedSb、cboZeroValid、cboZeroWaitFlushSb、cboZeroOffset 均为 0 | 复位释放，无 CBO |  |
| 9.1.2 | 非零 CBO 未排空时请求排空 | 当前非零 CBO 满足 s_req，cboFlushedSb=0，flush.empty=0 | T flush.valid=1 | deqCanDoCbo=1，s_req，cboFlushedSb=0，flush.empty=0 |  |
| 9.1.3 | 非零 CBO 未排空时阻止命令发送 | 当前非零 CBO 满足 s_req，cboFlushedSb=0，flush.empty=0，wfiReq=0 | T CM.req.valid=0 | deqCanDoCbo=1，s_req，cboFlushedSb=0，flush.empty=0，wfiReq=0 |  |
| 9.1.4 | 非零 CBO 活动时关闭 UC 出口 | 当前非零 CBO 满足 deqCanDoCbo=1，s_req | T UC.req.valid=0 | deqCanDoCbo=1，s_req |  |
| 9.1.5 | 非零 CBO 采到排空时撤销排空请求 | 当前非零 CBO 满足 s_req，cboFlushedSb=0，flush.empty=1 | T flush.valid=0 | deqCanDoCbo=1，s_req，cboFlushedSb=0，flush.empty=1 |  |
| 9.1.6 | 非零 CBO 采到排空后锁存确认 | 当前非零 CBO 满足 s_req，cboFlushedSb=0，flush.empty=1 | T+1 cboFlushedSb=1 | deqCanDoCbo=1，s_req，cboFlushedSb=0，flush.empty=1 |  |
| 9.1.7 | 非零 CBO 确认排空后发送命令 | 当前非零 CBO 满足 s_req，cboFlushedSb=1，wfiReq=0 | T CM.req.valid=1，opcode 取 fuOpType 低两位，address 为行首 PA | deqCanDoCbo=1，s_req，cboFlushedSb=1，wfiReq=0 |  |
| 9.1.8 | 非零 CBO 请求背压时保留待发状态 | 当前非零 CBO 满足 CM.req.valid&&!ready | T+1 pending[D]=1 | deqCanDoCbo=1，CM.req.valid&&!ready |  |
| 9.1.9 | 非零 CBO 请求背压时保持命令 | 当前非零 CBO 满足 CM.req.valid&&!ready，下一拍无 WFI | T+1 CM.req 仍有效且负载不变 | deqCanDoCbo=1，CM.req.valid&&!ready，下一拍无 WFI |  |
| 9.1.10 | 非零 CBO 请求握手清待发标记 | 当前非零 CBO 满足 CM.req.fire | T+1 pending[D]=0 | deqCanDoCbo=1，CM.req.fire |  |
| 9.1.11 | 非零 CBO 请求握手建立在途状态 | 当前非零 CBO 满足 CM.req.fire | T+1 noPending=0 | deqCanDoCbo=1，CM.req.fire |  |
| 9.1.12 | 非零 CBO 请求握手进入应答等待 | 当前非零 CBO 满足 CM.req.fire | T+1 mmioState=s_resp | deqCanDoCbo=1，CM.req.fire |  |
| 9.1.13 | 非零 CBO 等待响应时开启接收 | 当前非零 CBO 满足 s_resp | T CM.resp.ready=1 | deqCanDoCbo=1，s_resp |  |
| 9.1.14 | 非零 CBO 请求阶段关闭响应接收 | 当前非零 CBO 满足 s_req | T CM.resp.ready=0 | deqCanDoCbo=1，s_req |  |
| 9.1.15 | 非零 CBO 响应后恢复许可条件 | 当前非零 CBO 满足 s_resp，CM.resp.fire | T+1 noPending=1 | deqCanDoCbo=1，s_resp，CM.resp.fire |  |
| 9.1.16 | 非零 CBO 正常响应进入写回 | 当前非零 CBO 满足 s_resp，CM.resp.fire，错误位 00 | T+1 mmioState=s_wb | deqCanDoCbo=1，s_resp，CM.resp.fire，错误位 00 |  |
| 9.1.17 | 非零 CBO 写回背压时保留写回 | 当前非零 CBO 满足 s_wb，WB.ready=0 | T+1 WB.valid=1，原 ROB、异常位及 flushPipe=1 保持 | deqCanDoCbo=1，s_wb，WB.ready=0 |  |
| 9.1.18 | 非零 CBO 正常写回后等待提交 | 当前非零 CBO 满足 WB.fire，StaCfg 异常为 0 | T+1 mmioState=s_wait | deqCanDoCbo=1，WB.fire，StaCfg 异常为 0 |  |
| 9.1.19 | 非零 CBO BR 取消年轻项时继续等待响应 | 当前非零 CBO 满足 BR=1，老项未命中，s_resp，CM.resp.valid=0 | T+1 mmioState=s_resp | deqCanDoCbo=1，BR=1，老项未命中，s_resp，CM.resp.valid=0，存在年轻项 allocated=1、committed=0、needFlush=1 |  |

### 9.2 CMO 错误与事务隔离

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 9.2.1 | CMO 响应错误位 10 时写回 SAF | 等待当前请求响应，错误位为 10 | T+1 WB 有效，新增异常仅为 SAF | deqCanDoCbo=1，s_resp，CM.resp.fire，(denied,corrupt)=10 |  |
| 9.2.2 | CMO 响应错误位 01 时写回 HWE | 等待当前请求响应，错误位为 01 | T+1 WB 有效，新增异常仅为 HWE | deqCanDoCbo=1，s_resp，CM.resp.fire，(denied,corrupt)=01 |  |
| 9.2.3 | CMO 响应错误位 11 时写回 SAF | 等待当前请求响应，错误位为 11 | T+1 WB 有效，新增异常仅为 SAF | deqCanDoCbo=1，s_resp，CM.resp.fire，(denied,corrupt)=11 |  |
| 9.2.4 | 异常 CMO 写回后返回空闲 | 携带有效异常的 CMO 写回被接收，WB.fire=1 | T+1 mmioState=s_idle | deqCanDoCbo=1，WB.fire，StaCfg 异常非零 |  |
| 9.2.5 | 错误 CMO 写回后原命令保持结束 | 错误写回后尚无新事务 | 后续空窗 CM.req.valid 持续为 0 | CMO 异常 WB.fire，随后两拍无新 K，原 pending=0 |  |
| 9.2.6 | CMO 出错后新 MMIO 写回不继承旧异常 | 错误事务已结束，新事务正常响应 | 新事务 WB 有效拍 SAF=HWE=0 | 历史 CMO 异常 WB.fire，新身份 MMIO 响应 fire，错误位 00 |  |
| 9.2.7 | CMO 出错后新 CMO 写回不继承旧异常 | 错误事务已结束，新事务正常响应 | 新事务 WB 有效拍 SAF=HWE=0 | 历史 CMO 异常 WB.fire，新身份 CMO 响应 fire，错误位 00 |  |

### 9.3 主存后备 CBO.zero 整行写与专用写回

Z 表示 cboZeroStout。整行交接 J 要求 SB.fire、vecValid=wline=1，DBO 所指槽已分配且 memBackTypeMM=1。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 9.3.1 | CBO.zero 回填时强制写零 | 非零数据输入命中 CBO.zero | T+2 原槽数据为全零 | Data.fire，fuOpType=cbo_zero，输入 data≠0 | 数据格式化适用于两条 CBO.zero 路径 |
| 9.3.2 | CBO.zero 整行交接后保存原身份 | 主存后备整行事务满足 J，槽号 k | T+1 cboZeroSqIdx.value=k，cboZeroUop 对应原记录 | J，槽号 k |  |
| 9.3.3 | CBO.zero 整行交接后请求排空 | 主存后备整行事务满足 J | T+1 flush.valid=1 | J |  |
| 9.3.4 | CBO.zero 整行握手后保持未完成 | 主存后备整行事务满足 J，原 completed[k]=0 | T+1 completed[k]=0 | J，原 completed[k]=0 |  |
| 9.3.5 | CBO.zero 等待排空时禁止专用写回 | 主存后备整行事务满足 cboZeroWaitFlushSb=1，flush.empty=0 | T Z.valid=0 | cboZeroWaitFlushSb=1，flush.empty=0 |  |
| 9.3.6 | CBO.zero 排空确认后提出专用写回 | 主存后备整行事务满足 cboZeroWaitFlushSb=cboZeroValid=1，flush.empty=1 | T+1 Z.valid=1 | cboZeroWaitFlushSb=cboZeroValid=1，flush.empty=1 |  |
| 9.3.7 | CBO.zero 专用写回受阻时保持身份 | 主存后备整行事务满足 Z.valid&&!ready | T+1 Z.valid=1 且 ROB 身份保持 | Z.valid&&!ready |  |
| 9.3.8 | CBO.zero 专用写回受阻时保留未完成状态 | 主存后备整行事务满足 Z.valid&&!ready，cboZeroSqIdx.value=k | T+1 completed[k]=0 | Z.valid&&!ready，cboZeroSqIdx.value=k |  |
| 9.3.9 | CBO.zero 专用写回握手时完成原槽 | 主存后备整行事务满足 Z.fire，cboZeroSqIdx.value=k | T+1 completed[k]=1 | Z.fire，cboZeroSqIdx.value=k |  |
| 9.3.10 | CBO.zero 专用写回握手后结束本次写回 | 主存后备整行事务满足 Z.fire，无新 J | T+1 Z.valid=0 | Z.fire，无新 J |  |

### 9.4 非缓存 CBO.zero 分段零写

普通非 NC 应答由 UC.resp.fire && !nc 识别。64B 行共 8 段，i 为响应前 cboZeroOffset。 以 S2.mmio=1 建立分段路径，S1.nc 按 NC 或 MMIO 属性分别覆盖。标记为 NC 的 CBO.zero 同样按这里的分段条件检查。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 9.4.1 | 分段零写首段使用行首地址 | 非缓存 CBO.zero 满足 s_req，首个 UC.req.valid | T addr、vaddr 分别为原 PA、VA 所在行首 | mmioIsCboZero=1，s_req，首个 UC.req.valid |  |
| 9.4.2 | 分段零写每段发送八字节零写 | 非缓存 CBO.zero 满足 UC.req.valid，i=0…7 分桶 | T data=0，mask=0xFF，地址为对应行首+8i | mmioIsCboZero=1，UC.req.valid，i=0…7 分桶 |  |
| 9.4.3 | 分段零写正常非末段响应推进偏移 | 非缓存 CBO.zero 满足 s_resp，非 NC 应答，错误位 00，i<7 | T+1 cboZeroOffset=i+1 | mmioIsCboZero=1，s_resp，非 NC 应答，错误位 00，i<7 |  |
| 9.4.4 | 分段零写正常非末段响应返回请求态 | 非缓存 CBO.zero 满足 s_resp，非 NC 应答，错误位 00，i<7 | T+1 mmioState=s_req | mmioIsCboZero=1，s_resp，非 NC 应答，错误位 00，i<7 |  |
| 9.4.5 | 分段零写正常末段响应进入写回 | 非缓存 CBO.zero 满足 s_resp，非 NC 应答，错误位 00，i=7 | T+1 mmioState=s_wb | mmioIsCboZero=1，s_resp，非 NC 应答，错误位 00，i=7 |  |
| 9.4.6 | 分段零写末段正常写回仅交接一次 | 非缓存 CBO.zero 满足 s_wb，WB.fire，异常为零，i 已回绕 | T+1 mmioState=s_wait，原 WB 已结束 | mmioIsCboZero=1，s_wb，WB.fire，异常为零，i 已回绕 |  |

### 9.5 非缓存 CBO.zero 首错终止

此前各段均正常，无更早错误。观察首错后的写回类型，另查后续分段停止。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 9.5.1 | CBO.zero 首段 响应错误位 10 时写回 SAF | 等待当前请求响应，错误位为 10 | T+1 WB 有效，新增异常仅为 SAF | mmioIsCboZero=1，s_resp，非 NC 应答，i=0，(denied,corrupt)=10 |  |
| 9.5.2 | CBO.zero 首段 响应错误位 01 时写回 HWE | 等待当前请求响应，错误位为 01 | T+1 WB 有效，新增异常仅为 HWE | mmioIsCboZero=1，s_resp，非 NC 应答，i=0，(denied,corrupt)=01 |  |
| 9.5.3 | CBO.zero 首段 响应错误位 11 时写回 SAF | 等待当前请求响应，错误位为 11 | T+1 WB 有效，新增异常仅为 SAF | mmioIsCboZero=1，s_resp，非 NC 应答，i=0，(denied,corrupt)=11 |  |
| 9.5.4 | CBO.zero 中间段 响应错误位 10 时写回 SAF | 等待当前请求响应，错误位为 10 | T+1 WB 有效，新增异常仅为 SAF | mmioIsCboZero=1，s_resp，非 NC 应答，1≤i≤6，(denied,corrupt)=10 |  |
| 9.5.5 | CBO.zero 中间段 响应错误位 01 时写回 HWE | 等待当前请求响应，错误位为 01 | T+1 WB 有效，新增异常仅为 HWE | mmioIsCboZero=1，s_resp，非 NC 应答，1≤i≤6，(denied,corrupt)=01 |  |
| 9.5.6 | CBO.zero 中间段 响应错误位 11 时写回 SAF | 等待当前请求响应，错误位为 11 | T+1 WB 有效，新增异常仅为 SAF | mmioIsCboZero=1，s_resp，非 NC 应答，1≤i≤6，(denied,corrupt)=11 |  |
| 9.5.7 | CBO.zero 末段 响应错误位 10 时写回 SAF | 等待当前请求响应，错误位为 10 | T+1 WB 有效，新增异常仅为 SAF | mmioIsCboZero=1，s_resp，非 NC 应答，i=7，(denied,corrupt)=10 |  |
| 9.5.8 | CBO.zero 末段 响应错误位 01 时写回 HWE | 等待当前请求响应，错误位为 01 | T+1 WB 有效，新增异常仅为 HWE | mmioIsCboZero=1，s_resp，非 NC 应答，i=7，(denied,corrupt)=01 |  |
| 9.5.9 | CBO.zero 末段 响应错误位 11 时写回 SAF | 等待当前请求响应，错误位为 11 | T+1 WB 有效，新增异常仅为 SAF | mmioIsCboZero=1，s_resp，非 NC 应答，i=7，(denied,corrupt)=11 |  |
| 9.5.10 | 分段零写首次报错后停止发段 | 非末段首次错误，后续未启动新事务 | T+1 至本次 WB 握手期间原事务无下一段 UC 请求 | mmioIsCboZero=1，s_resp，非 NC 应答，i<7，错误位非零 |  |

### 9.6 CMO、分段零写与 WFI

特殊事务握手和应答更新 noPending，wfiSafe 比 noPending 与 wfiReq 的组合条件晚一拍。 §9.6.10 的应答按正常非末、正常末段和 §9.5 的首错位置与错误位组合分别采样。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 9.6.1 | WFI 暂停未握手的非零 CBO请求 | 已进入请求阶段，WFI 有效 | T CM.req.valid=0 | deqCanDoCbo=cboFlushedSb=1，s_req，wfiReq=1 |  |
| 9.6.2 | WFI 解除后恢复非零 CBO请求 | 前拍被 WFI 暂停，当前资格仍成立 | T CM.req.valid=1，身份仍为原事务 | deqCanDoCbo=cboFlushedSb=1，s_req，wfiReq 从 1 变 0 |  |
| 9.6.3 | 非零 CBO在 WFI 期间接收正常响应 | 请求早已握手，WFI 期间收到正常响应 | T+1 mmioState=s_wb | deqCanDoCbo=1，s_resp，CM.resp.fire，wfiReq=1，错误位 00 |  |
| 9.6.4 | 非零 CBO在 WFI 期间完成正常写回 | 正常写回等待时下游就绪 | T+1 mmioState=s_wait | 非零 CBO，s_wb，WB.ready=1，异常位全零，wfiReq=1 |  |
| 9.6.5 | 分段零写请求发出后建立在途状态 | 非缓存 CBO.zero 满足 s_req，UC.req.fire，nc=0 | T+1 noPending=0 | mmioIsCboZero=1，s_req，UC.req.fire，nc=0 |  |
| 9.6.6 | 分段零写等待响应期间阻止 WFI | 非缓存 CBO.zero 满足 s_resp，noPending=0，wfiReq=1，无应答 | T+1 wfiSafe=0 | mmioIsCboZero=1，s_resp，noPending=0，wfiReq=1，无应答 |  |
| 9.6.7 | 分段零写非末段正常应答后恢复许可条件 | 非缓存 CBO.zero 满足 s_resp，非 NC 应答，i<7，错误位 00 | T+1 noPending=1 | mmioIsCboZero=1，s_resp，非 NC 应答，i<7，错误位 00 |  |
| 9.6.8 | 分段零写末段正常应答后恢复许可条件 | 非缓存 CBO.zero 满足 s_resp，非 NC 应答，i=7，错误位 00 | T+1 noPending=1 | mmioIsCboZero=1，s_resp，非 NC 应答，i=7，错误位 00 |  |
| 9.6.9 | 分段零写错误应答后恢复许可条件 | 非缓存 CBO.zero 满足 s_resp，非 NC 应答，错误位非零 | T+1 noPending=1 | mmioIsCboZero=1，s_resp，非 NC 应答，错误位非零 |  |
| 9.6.10 | 分段零写应答后持续 WFI 时获得许可 | 非缓存 CBO.zero 满足 s_resp，非 NC 应答，T 与 T+1 wfiReq=1 | T+2 wfiSafe=1 | mmioIsCboZero=1，s_resp，非 NC 应答，T 与 T+1 wfiReq=1 |  |
| 9.6.11 | 分段零写下一段受 WFI 暂停 | 非缓存 CBO.zero 满足 s_req，i>0，wfiReq=1 | T mmioReq.valid=0 | mmioIsCboZero=1，s_req，i>0，wfiReq=1 |  |
| 9.6.12 | 分段零写解除 WFI 后从新偏移继续 | 非缓存 CBO.zero 满足 s_req，i>0，wfiReq 从 1 变 0 | T mmioReq.valid=1，addr=行首 PA+8i | mmioIsCboZero=1，s_req，i>0，wfiReq 从 1 变 0 |  |
| 9.6.13 | 持续 WFI 下 CMO 应答后写回受阻时保持写回 | T 拍收到正常应答，WFI 持续至写回背压期间 | T+2 WB 仍有效，ROB 身份、异常位和 flushPipe=1 保持 | T deqCanDoCbo=1，s_resp，CM.resp.fire，错误位 00，T 至 T+2 wfiReq=1，T+1 WB.ready=0 | 同一应答沿的 noPending 见 §9.1.15 |

## 10. 异常、向量反馈与重定向恢复

依据为 StoreQueue.scala 第 73–143、517–520、587–591、1110–1114、1216–1225、1372–1415、1475–1504 行。

### 10.1 异常来源资格

ER 为异常缓冲收到的重定向。候选须通过 StaCfg 异常筛选并在输入、仲裁两拍均未被 ER 撤销。T 接收，T+1 仲裁，T+2 保存。检查获胜源有定义且本构建保留的 fullva、vaNeedExt、gpaddr、isHyper、isForVSnonLeafPTE 等字段。S2 要求同路前拍 S1.fire&&!miss，当前 updateAddrValid=1。VF 为 vecFeedback。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 10.1.1 | S1 端口 0 单独报告异常时保存该源 | 无旧记录，唯一异常来自 S1[0] | T+2 保存该源的身份和有效异常元数据 | S1[0] fire，miss=isvec=0，StaCfg 异常非零，两拍均未被 ER 过滤，S1.updateAddrValid 按 0、1 分仓 |  |
| 10.1.2 | S1 端口 1 单独报告异常时保存该源 | 无旧记录，唯一异常来自 S1[1] | T+2 保存该源的身份和有效异常元数据 | S1[1] fire，miss=isvec=0，StaCfg 异常非零，两拍均未被 ER 过滤，S1.updateAddrValid 按 0、1 分仓 |  |
| 10.1.3 | S2 端口 0 单独报告异常时保存该源 | 无旧记录，唯一异常来自 S2[0] | T+2 保存该源的身份和有效异常元数据 | S2[0] 合法更新，hasException=1，isvec=0，StaCfg 异常非零，两拍均未被 ER 过滤 |  |
| 10.1.4 | S2 端口 1 单独报告异常时保存该源 | 无旧记录，唯一异常来自 S2[1] | T+2 保存该源的身份和有效异常元数据 | S2[1] 合法更新，hasException=1，isvec=0，StaCfg 异常非零，两拍均未被 ER 过滤 |  |
| 10.1.5 | VF 端口 0 单独报告异常时保存该源 | 无旧记录，唯一异常来自 VF[0] | T+2 保存该源的身份和有效异常元数据 | VF[0] valid=1，feedback=FLUSH，StaCfg 异常非零，两拍均未被 ER 过滤 |  |
| 10.1.6 | VF 端口 1 单独报告异常时保存该源 | 无旧记录，唯一异常来自 VF[1] | T+2 保存该源的身份和有效异常元数据 | VF[1] valid=1，feedback=FLUSH，StaCfg 异常非零，两拍均未被 ER 过滤 |  |
| 10.1.7 | 特殊写回异常保存读头虚址 | 仅 WB 异常通过筛选 | T+2 exceptionAddr.vaddr 为 T 拍首路 VA，vaNeedExt=1 | WB.fire，StaCfg 异常非零，无旧记录和竞争源，两拍未命中 ER |  |
| 10.1.8 | 正常特殊事务写回不成为异常候选 | MMIO/CMO 正常成功写回且 StaCfg 选择出的异常为零 | 即使特殊写回 source valid，也不成为有效异常 candidate | WB.fire 且当前 MMIO/CMO 的 StaCfg 异常选择结果为零 |  |

### 10.2 异常年龄仲裁与保持

仲裁拍记为 T，T+1 保存获胜源整组元数据。获胜源用可区分的地址标识，只有有效源参与。完全同龄按输入序排列，依次为 S1、S2、VF、特殊 WB 和原保持项，同组低端口优先。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 10.2.1 | 不同 ROB的异常竞争时选择环形年龄最老者 | 至少两项有效新候选，候选 ROB 不同 | T+1 记录为环形年龄最老者的整组元数据 | T−1 多源有效，候选 ROB 不同，无 ER 和保持项 |  |
| 10.2.2 | 同 ROB 不同 Uop的异常竞争时选择uopIdx 最小者 | 至少两项有效新候选，ROB 相同、uopIdx 不同 | T+1 记录为uopIdx 最小者的整组元数据 | T−1 多源有效，ROB 相同、uopIdx 不同，无 ER 和保持项 |  |
| 10.2.3 | 完整身份相同的异常竞争时选择来源顺序最前者 | 至少两项有效新候选，ROB 和 uopIdx 均相同 | T+1 记录为来源顺序最前者的整组元数据 | T−1 多源有效，ROB 和 uopIdx 均相同，无 ER 和保持项 |  |
| 10.2.4 | 已有记录遇到更年轻的新异常时保持 | 相邻拍 A、B 先后进入，T 时已保存 A | T+1 保存 A 的整组元数据 | req_valid=1，T 新候选 B 比 A 年轻，无 ER |  |
| 10.2.5 | 已有记录遇到更老的新异常时替换 | 相邻拍 A、B 先后进入，T 时已保存 A | T+1 保存 B 的整组元数据 | req_valid=1，T 新候选 B 比 A 老，无 ER |  |
| 10.2.6 | 无新候选时连续保持旧异常 | 保持窗口内无 ER，改变无效源负载 | T+1 至 T+3 原有效异常元数据保持 | req_valid=1，连续三拍无有效候选，ER=0，输入负载变化 |  |

### 10.3 S2 异常与调试触发

以下均使用 §10.1 的 S2 更新资格。单一异常源用其地址检查归属。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 10.3.1 | S2 的断点异常位3有效时进入对应异常源 | 合法 S1 owner 后，S2 满足回填资格（前拍同 lane S1 valid 且 non-miss，本拍 updateAddrValid=1，isvec=0）且 hasException=1，顶层可见 exceptionVec[3]=1，af=0 | 该 S2 source 携带对应异常位进入 ExceptionBuffer 候选，身份与前一拍 S1 一致 | 合法 S2 更新，S2.isvec=0、hasException=1、uop.exceptionVec[3]=1、af=0，异常候选未被 ER 取消 |  |
| 10.3.2 | S2 的Store地址非对齐异常位6有效时进入对应异常源 | 合法 S1 owner 后，S2 满足回填资格（前拍同 lane S1 valid 且 non-miss，本拍 updateAddrValid=1，isvec=0）且 hasException=1，顶层可见 exceptionVec[6]=1，af=0 | 该 S2 source 携带对应异常位进入 ExceptionBuffer 候选，身份与前一拍 S1 一致 | 合法 S2 更新，S2.isvec=0、hasException=1、uop.exceptionVec[6]=1、af=0，异常候选未被 ER 取消 |  |
| 10.3.3 | S2 的Store页故障位15有效时进入对应异常源 | 合法 S1 owner 后，S2 满足回填资格（前拍同 lane S1 valid 且 non-miss，本拍 updateAddrValid=1，isvec=0）且 hasException=1，顶层可见 exceptionVec[15]=1，af=0 | 该 S2 source 携带对应异常位进入 ExceptionBuffer 候选，身份与前一拍 S1 一致 | 合法 S2 更新，S2.isvec=0、hasException=1、uop.exceptionVec[15]=1、af=0，异常候选未被 ER 取消 |  |
| 10.3.4 | S2 的硬件错误位19有效时进入对应异常源 | 合法 S1 owner 后，S2 满足回填资格（前拍同 lane S1 valid 且 non-miss，本拍 updateAddrValid=1，isvec=0）且 hasException=1，顶层可见 exceptionVec[19]=1，af=0 | 该 S2 source 携带对应异常位进入 ExceptionBuffer 候选，身份与前一拍 S1 一致 | 合法 S2 更新，S2.isvec=0、hasException=1、uop.exceptionVec[19]=1、af=0，异常候选未被 ER 取消 |  |
| 10.3.5 | S2 的Store客户机页故障位23有效时进入对应异常源 | 合法 S1 owner 后，S2 满足回填资格（前拍同 lane S1 valid 且 non-miss，本拍 updateAddrValid=1，isvec=0）且 hasException=1，顶层可见 exceptionVec[23]=1，af=0 | 该 S2 source 携带对应异常位进入 ExceptionBuffer 候选，身份与前一拍 S1 一致 | 合法 S2 更新，S2.isvec=0、hasException=1、uop.exceptionVec[23]=1、af=0，异常候选未被 ER 取消 |  |
| 10.3.6 | S2 的 Af 单独建立 Store Access Fault | 合法 S1 owner 后，S2 满足回填资格且 hasException=1、af=1 | 以独立 af 写入 SAF 位；不依赖顶层不存在的 Re exceptionVec[7] 输入 | 合法 S2 更新 && !S2.isvec && S2.hasException && S2.af，采样过程不被 ER 取消 |  |
| 10.3.7 | 仅 DebugMode 触发的标量交接无写记录 | 可缓存标量 Store 的触发类型为 `DebugMode`。合法 S2 `hasException=1`，S1/S2 的 `StaCfg` 异常位与 S2 `af` 均为 0，之后满足提交和排空资格。 | 对应 DBE 交接拍 vecValid=0 | 关联 S1 `uop.trigger`、S1/S2 的异常位、合法 S2 `hasException/af`、提交和对应缓存侧交接。 |  |
| 10.3.8 | 仅调试触发时异常缓冲无新增记录 | 调试触发引起 S2.hasException，异常向量为空 | T+2 req_valid=0 | T 合法 S2，DebugMode，hasException=1，af=0，S1、S2 的 StaCfg 位均为 0，无其他源或旧记录 |  |

### 10.4 向量反馈匹配

活动槽初始 vecMbCommit=0，无 withSamePtr 或其他反馈写入。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 10.4.1 | COMMIT 反馈置位唯一匹配项 | 一次反馈命中 1 个活动槽，另有不匹配项 | T+1 仅匹配集合的 vecMbCommit=1 | VF.valid，feedback=COMMIT，allocated 且 ROB、uopIdx 同时匹配的槽数为 1 |  |
| 10.4.2 | COMMIT 反馈置位同一微操作的多个 Flow | 一次反馈命中 2 个活动槽，另有不匹配项 | T+1 仅匹配集合的 vecMbCommit=1 | VF.valid，feedback=COMMIT，allocated 且 ROB、uopIdx 同时匹配的槽数为 2 |  |
| 10.4.3 | FLUSH 反馈置位唯一匹配项 | 一次反馈命中 1 个活动槽，另有不匹配项 | T+1 仅匹配集合的 vecMbCommit=1 | VF.valid，feedback=FLUSH，allocated 且 ROB、uopIdx 同时匹配的槽数为 1 |  |
| 10.4.4 | FLUSH 反馈置位同一微操作的多个 Flow | 一次反馈命中 2 个活动槽，另有不匹配项 | T+1 仅匹配集合的 vecMbCommit=1 | VF.valid，feedback=FLUSH，allocated 且 ROB、uopIdx 同时匹配的槽数为 2 |  |
| 10.4.5 | ROB 不匹配时保留未提交标志 | 目标活动槽与反馈的 ROB 不同 | T+1 vecMbCommit[k]=0 | VF.valid，COMMIT，allocated[k]=1，ROB 不同，uopIdx 相同 |  |
| 10.4.6 | Uop 不匹配时保留未提交标志 | 目标活动槽与反馈的 Uop 不同 | T+1 vecMbCommit[k]=0 | VF.valid，COMMIT，allocated[k]=1，ROB 相同，uopIdx 不同 |  |

### 10.5 向量异常标志的建立、清除与接替

Fv 表示 vecExceptionFlag。有效异常片要求来源 isVec=hasException=1 且 DBE.fire && sqNeedDeq。旧标志退出要求匹配其完整 ROB 的末 Flow 以 sqNeedDeq=1 交接。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 10.5.1 | 复位清空向量异常标志 | 复位后尚无交接 | Fv.valid=0 | 复位释放，无 DBE.fire |  |
| 10.5.2 | 非末异常片建立向量异常标志 | 只有首路有效异常片，且不是末片 | T+1 Fv 有效且 ROB 为该片所属指令 | Fv.valid=0，DBE.fire=10，首路有效异常，vecLastFlow=0 |  |
| 10.5.3 | 匹配末片自身异常为 0 时清除原标志 | 旧向量末片单独交接，无新指令接替 | T+1 Fv.valid=0 | Fv.valid=1，DBE.fire=10，首路匹配旧 ROB，vecLastFlow=sqNeedDeq=1，hasException=0 |  |
| 10.5.4 | 匹配末片自身异常为 1 时清除原标志 | 旧向量末片单独交接，无新指令接替 | T+1 Fv.valid=0 | Fv.valid=1，DBE.fire=10，首路匹配旧 ROB，vecLastFlow=sqNeedDeq=1，hasException=1 |  |
| 10.5.5 | 旧标志退出同拍遇到新向量非末异常片时接替标志 | A 的正常末片与不同 ROB 的 B 同拍交接 | T+1 Fv.valid=1 且 ROB 切换为 B | Fv 命中 A，双向量 DBE.fire=11，sqNeedDeq=11，A 为正常末片，B hasException=1，vecLastFlow=0 |  |
| 10.5.6 | 旧标志退出同拍遇到新向量正常片时清空标志 | A 的正常末片与不同 ROB 的 B 同拍交接 | T+1 Fv.valid=0 | Fv 命中 A，双向量 DBE.fire=11，sqNeedDeq=11，A 为正常末片，B hasException=0，vecLastFlow=0 |  |
| 10.5.7 | 旧标志退出同拍遇到新向量末异常片时清空标志 | A 的正常末片与不同 ROB 的 B 同拍交接 | T+1 Fv.valid=0 | Fv 命中 A，双向量 DBE.fire=11，sqNeedDeq=11，A 为正常末片，B hasException=1，vecLastFlow=1 |  |
| 10.5.8 | 异常末片与新非末异常同拍时标志归属后一路 | 旧 Fv 命中 A，A 自身也有异常，B 为另一指令的非末异常片 | T+1 Fv.valid=1，身份为 B | 双向量 DBE.fire=11，Q=11，完整 ROB 不同，Fv 命中 A，hasException=11，L=10 |  |

### 10.6 双路向量末片判定

L 为 vecLastFlow，Q 为 sqNeedDeq。双路握手且完整 ROB 相同，首路还需 L0=0 或 Q0=0 才属于同组。异组看第二路有效异常及末片，单路看首路。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 10.6.1 | 同组第二路末片标记为 0 时结束位为 0 | 同组第二路的 L 为 0 | T vecCommitLastFlow=0 | DBE.fire=11，同 ROB，L0=0，Q0=1，L1=0 |  |
| 10.6.2 | 单路首片末片标记为 0 时结束位为 0 | 单路首片的 L 为 0 | T vecCommitLastFlow=0 | DBE.fire=10，Q0=1，L0=0 |  |
| 10.6.3 | 异组第二路有效异常片末片标记为 0 时结束位为 0 | 异组第二路有效异常片的 L 为 0 | T vecCommitLastFlow=0 | DBE.fire=11，不同 ROB，第二路有效异常，L1=0 |  |
| 10.6.4 | 同组第二路末片标记为 1 时结束位为 1 | 同组第二路的 L 为 1 | T vecCommitLastFlow=1 | DBE.fire=11，同 ROB，L0=0，Q0=1，L1=1 |  |
| 10.6.5 | 单路首片末片标记为 1 时结束位为 1 | 单路首片的 L 为 1 | T vecCommitLastFlow=1 | DBE.fire=10，Q0=1，L0=1 |  |
| 10.6.6 | 异组第二路有效异常片末片标记为 1 时结束位为 1 | 异组第二路有效异常片的 L 为 1 | T vecCommitLastFlow=1 | DBE.fire=11，不同 ROB，第二路有效异常，L1=1 |  |
| 10.6.7 | 不同 ROB 且第二路无有效异常时结束 | 两条指令双路同时交接 | T vecCommitLastFlow=1 | DBE.fire=11，不同 ROB，第二路 hasException=0 |  |
| 10.6.8 | 向量末 Flow 拆成两片时仍归同组 | 同一向量末 Flow 跨 16B，低片不计释放 | T sameVecInst=1 | DBE.fire=11，同一向量指针，L=11，Q=01 |  |
| 10.6.9 | 拆分末 Flow 仅高片参与异常退出 | 两片同拍交接且 Fv 匹配该末 Flow | T 旧标志的退出条件仅高片命中 | Fv.valid=1，DBE.fire=11，同一向量末 Flow，ROB 匹配，Q=01 |  |
| 10.6.10 | 向量末片后复用同一 ROB 标签时判为异组 | A 为旧指令末片，B 复用相同完整 ROB 标签 | T sameVecInst=0，differentVecInst=1 | DBE.fire=11，A.isVec=1，L0=Q0=1，A、B 完整 ROB 相同且属于不同指令 | 仅限有合法复用历史的 SQ 边界 |

### 10.7 BR 取消与 ER 过滤

BR 取消已分配、未提交且 robIdx.needFlush(BR) 的槽。Fv 与 BR 取消判断独立。ER 只用于本节的异常记录检查。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 10.7.1 | BR 取消较年轻未提交项 | 活动目标为较年轻未提交项 | T+1 allocated=0，completed=0 | BR=1，allocated=1，committed=0，ROB 晚于 BR，隔离物理释放，Fv 按有无分仓 |  |
| 10.7.2 | BR 保留等龄 flushAfter 项 | 活动目标为等龄 flushAfter 项 | T+1 allocated=1 | BR=1，allocated=1，committed=0，ROB 相等，level=flushAfter，隔离物理释放，Fv 按有无分仓 |  |
| 10.7.3 | BR 取消等龄 flushItself 项 | 活动目标为等龄 flushItself 项 | T+1 allocated=0，completed=0 | BR=1，allocated=1，committed=0，ROB 相等，level=flushItself，隔离物理释放，Fv 按有无分仓 |  |
| 10.7.4 | BR 保留已提交老项 | 活动目标为已提交老项 | T+1 allocated=1 | BR=1，allocated=1，committed=1，ROB 早于 BR，隔离物理释放，Fv 按有无分仓 |  |
| 10.7.5 | 数据回填接收拍命中 BR 时取消原槽 | 目标在回填期间仍未提交，BR 取消目标 | T+1 allocated[k]=0 | T Data.fire 命中 k，T BR=1，allocated=1，committed=0，needFlush=1 |  |
| 10.7.6 | 数据回填写级命中 BR 时取消原槽 | 目标在回填期间仍未提交，BR 取消目标 | T+1 allocated[k]=0 | T−1 Data.fire 命中 k，T BR=1，allocated=1，committed=0，needFlush=1 |  |
| 10.7.7 | ER 撤销已保存异常 | 旧记录命中 ER，无新候选 | T+1 req_valid=0 | req_valid=1，旧 ROB.needFlush(ER)=1，无有效新候选 |  |
| 10.7.8 | ER 在输入拍过滤新异常 | 唯一异常源于 T 到达，在指定拍被撤销 | T+2 req_valid=0 | T 唯一合法 S1 异常，无旧记录，T ROB.needFlush(ER)=1 |  |
| 10.7.9 | ER 在仲裁拍过滤新异常 | 唯一异常源于 T 到达，在指定拍被撤销 | T+2 req_valid=0 | T 唯一合法 S1 异常，无旧记录，T ER=0，T+1 ROB.needFlush(ER)=1 |  |
| 10.7.10 | ER 清旧当拍保留未撤销的 S1 新异常 | T−1 唯一新源来自 S1，T 仅旧记录命中 ER | T+1 保存新源身份及其定义的元数据 | T−1 S1.fire，miss=isvec=0，StaCfg 异常非零且通过过滤，T ER 命中旧记录，未命中新源 |  |
| 10.7.11 | ER 清旧当拍保留未撤销的 S2 新异常 | T−1 唯一新源来自 S2，T 仅旧记录命中 ER | T+1 保存新源身份及其定义的元数据 | T−1 合法 S2 更新，hasException=1，isvec=0，StaCfg 异常非零且通过过滤，T ER 命中旧记录，未命中新源 |  |
| 10.7.12 | ER 清旧当拍保留未撤销的 VF 新异常 | T−1 唯一新源来自 VF，T 仅旧记录命中 ER | T+1 保存新源身份及其定义的元数据 | T−1 VF.valid，FLUSH，StaCfg 异常非零且通过过滤，T ER 命中旧记录，未命中新源 |  |
| 10.7.13 | 已提交项命中 BR 年龄范围时仍保留 | 隔离出队，已提交槽的身份命中 BR | T+1 allocated[k]=1 | BR=1，allocated=committed=1，ROB.needFlush(BR)=1，completed=0 | 仅作 SQ 边界隔离，整机须先确认可达 |

### 10.8 向量异常传播与末片隔离

A、B 为对齐可缓存的相邻读位，DBE.ready=11。B 自身无异常且已提交，allvalid=1，Mask 非零，向量项已获合并反馈。相同 ROB 标签跨指令复用仅按第 12 章的适用条件检查。 A、B 均 allocated=committed=1。按两项独立交接资格建仓，预期 DBE.fire=11。A 的屏蔽见 §5.3.3 和 §5.3.6，B 的负载归属见 §5.2.19。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 10.8.1 | A 自身异常对同指令后续向量屏蔽写入 | A 为非末向量，B 为同指令后续向量 | T DBE1 交接记录 vecValid=0 | A.isVec=1，A.vecLastFlow=0，A.hasException=1，Fv.valid=0，B.isVec=1，完整 ROB 相同 |  |
| 10.8.2 | A 自身异常对新向量保持写许可 | A 为末向量，B 为新向量 | T DBE1 交接记录 vecValid=1 | A.isVec=1，A.vecLastFlow=1，A.hasException=1，Fv.valid=0，B.isVec=1，完整 ROB 相同 | SQ 接口条件项，须有合法标签复用历史 |
| 10.8.3 | A 自身异常对新标量保持写许可 | A 为末向量，B 为新标量 | T DBE1 交接记录 vecValid=1 | A.isVec=1，A.vecLastFlow=1，A.hasException=1，Fv.valid=0，B.isVec=0，完整 ROB 相同 | SQ 接口条件项，须有合法标签复用历史 |
| 10.8.4 | 旧异常标志对同指令后续向量屏蔽写入 | A 为非末向量，B 为同指令后续向量 | T DBE1 交接记录 vecValid=0 | A.isVec=1，A.vecLastFlow=0，A.hasException=0，Fv.valid=1 且匹配 A，B.isVec=1，完整 ROB 相同 |  |
| 10.8.5 | 旧异常标志对新向量保持写许可 | A 为末向量，B 为新向量 | T DBE1 交接记录 vecValid=1 | A.isVec=1，A.vecLastFlow=1，A.hasException=0，Fv.valid=1 且匹配 A，B.isVec=1，完整 ROB 相同 | SQ 接口条件项，须有合法标签复用历史 |
| 10.8.6 | 旧异常标志对新标量保持写许可 | A 为末向量，B 为新标量 | T DBE1 交接记录 vecValid=1 | A.isVec=1，A.vecLastFlow=1，A.hasException=0，Fv.valid=1 且匹配 A，B.isVec=0，完整 ROB 相同 | SQ 接口条件项，须有合法标签复用历史 |

## 11. WFI、状态输出与观测

依据为 StoreQueue.scala 第 1047、1182–1185、1422–1446、1553–1581 行。

### 11.1 WFI 安全许可

WFI 是等待中断请求。wfiSafe 反映 noPending 与 wfiReq 的寄存结果。无 Pending 的正例包括 NC 请求已握手且外部事务仍在途的场景。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 11.1.1 | 复位后允许建立 WFI 许可 | 复位释放，尚无特殊事务 | noPending=1 | 复位释放，无 UC 或 CM 请求 |  |
| 11.1.2 | 无 Pending 时 WFI 在下一拍获得许可 | noPending=1 且 wfiReq=1 | T+1 wfiSafe=1，仅表示该许可条件成立 | noPending && io.wfi.wfiReq |  |
| 11.1.3 | MMIO Pending 未结束时 WFI 不获许可 | MMIO 已发请求且 noPending=0，wfiReq=1 | T+1 wfiSafe=0，直到 noPending 被对应合法事件恢复 | MMIO 事务已有 UC.req.fire，且本拍 !noPending && io.wfi.wfiReq |  |
| 11.1.4 | CMO Pending 未结束时 WFI 不获许可 | CMO 已发请求且 noPending=0，wfiReq=1 | T+1 wfiSafe=0，不能因普通 SQ 空标志提前许可 | CMO 事务已有 CM.req.fire，且本拍 !noPending && io.wfi.wfiReq |  |

### 11.2 状态输出与指针身份

指针接口按当前拍比较，Uop 信息仅在对应槽位已分配时检查。对推进、保持、环回和恢复后的稳定位置分别采样。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 11.2.1 | 队列由空转非空后更新空标志 | T 拍完整头尾首次不等 | T+1 sqEmpty=0 | enqPtrExt(0) 与 deqPtrExt(0) 相等条件由 1 变 0 |  |
| 11.2.2 | 队列由非空转空后更新空标志 | T 拍完整头尾首次相等 | T+1 sqEmpty=1 | enqPtrExt(0) 与 deqPtrExt(0) 相等条件由 0 变 1 |  |
| 11.2.3 | 复位后空队列延迟一拍报告空 | 释放复位的首拍没有入队 | T+1 sqEmpty=1 | T 复位释放，完整头尾相等，无入队 |  |
| 11.2.4 | 队头切换到标量时报告新类型 | 释放首项后下一项成为物理队头 | T+1 sqDeqIsVec=0 | T 两项已分配，sqDeqCnt=1，isVec=(1,0) |  |
| 11.2.5 | 队头切换到向量时报告新类型 | 释放首项后下一项成为物理队头 | T+1 sqDeqIsVec=1 | T 两项已分配，sqDeqCnt=1，isVec=(0,1) |  |
| 11.2.6 | 释放 0 项后报告出队数量 | 实际物理释放量为 0 | T+1 sqDeq=0 | T sqDeqCnt=0 |  |
| 11.2.7 | 释放 1 项后报告出队数量 | 实际物理释放量为 1 | T+1 sqDeq=1 | T sqDeqCnt=1 |  |
| 11.2.8 | 释放 2 项后报告出队数量 | 实际物理释放量为 2 | T+1 sqDeq=2 | T sqDeqCnt=2 |  |
| 11.2.9 | 队列位置可区分时输出正确的发射指针 | 当前完整尾指针与读头不同 | T stIssuePtr=enqPtrExt(0) | T 采 enqPtrExt(0)、R0、C，完整尾指针与读头不同 |  |
| 11.2.10 | 队列位置可区分时输出正确的提交指针 | 当前提交头与读头不同 | T sqCommitPtr=C | T 采 enqPtrExt(0)、R0、C，提交头与读头不同 |  |
| 11.2.11 | 队列位置可区分时输出正确的提交身份 | 当前allocated[C]=1 | T sqCommitRobIdx、sqCommitUopIdx 对应 uop[C] | T 采 enqPtrExt(0)、R0、C，allocated[C]=1 |  |
| 11.2.12 | 队列位置可区分时输出正确的MAB 读头身份 | 当前allocated[R0]=1 | T MAB.sqPtr=R0，保留的 uop 身份对应 R0 | T 采 enqPtrExt(0)、R0、C，allocated[R0]=1 |  |
| 11.2.13 | 队列位置可区分时输出正确的MAB 提交指针 | 当前R0≠C | T MAB.cmtPtr=C | T 采 enqPtrExt(0)、R0、C，R0≠C |  |

### 11.3 占用量性能分桶

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 11.3.1 | 占用低于四分之一时命中第一桶 | perfValidCount < StoreQueueSize/4 | 对应 stq_1_4_valid 源条件为真，生成 perf 输出按 T+2 对齐 | perfValidCount < StoreQueueSize/4 |  |
| 11.3.2 | 占用大于四分之一且不超过二分之一时命中第二桶 | StoreQueueSize/4 < perfValidCount <= StoreQueueSize/2 | stq_2_4_valid 在源条件 T+2 对应，不把恰等于四分之一纳入 | perfValidCount > StoreQueueSize/4 且 ≤ StoreQueueSize/2 |  |
| 11.3.3 | 占用大于二分之一且不超过四分之三时命中第三桶 | StoreQueueSize/2 < perfValidCount <= StoreQueueSize*3/4 | stq_3_4_valid 在 T+2 对应 | perfValidCount > StoreQueueSize/2 且 ≤ StoreQueueSize×3/4 |  |
| 11.3.4 | 占用大于四分之三时命中第四桶 | perfValidCount > StoreQueueSize*3/4 | stq_4_4_valid 在 T+2 对应 | perfValidCount > StoreQueueSize×3/4 |  |
| 11.3.5 | 五十六项配置的占用十四时保留分桶空洞 | StoreQueueSize=56，perfValidCount=14 | 四个 occupancy bucket 均不命中；记录当前比较式边界，不将其误判为第二桶 | StoreQueueSize=56 且 perfValidCount=14 |  |

### 11.4 MMIO 性能事件

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 11.4.1 | MMIO 非空闲活动产生对应性能事件 | mmioState 非 idle | perf[0] 在源条件 T+2 对应活动事件 | mmioState!=s_idle |  |
| 11.4.2 | MMIO 请求握手产生对应性能事件 | mmioDoReq 成立 | perf[1] 在源事件 T+2 对应请求 | mmioDoReq=1，对应 UC.req.fire && !UC.req.bits.nc |  |
| 11.4.3 | 标量特殊写回握手产生成功事件 | 标量写回被接收 | T+2 perf[2]=1 | T mmioStout.fire=1 |  |
| 11.4.4 | MMIO 写回背压产生阻塞性能事件 | 有效写回 valid 为一且 ready 为零 | perf[3] 在源事件 T+2 对应写回阻塞 | 采有效写回通道 WB.valid && !WB.ready |  |

### 11.5 调试构建专属计数

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 11.5.1 | Perf 构建逐拍累计在队区间长度 | 使用生成该 `XSPerfAccumulate` 的调试构建，使对应完整指针间的距离在运行中变化。 | `validEntryCnt` 的每拍累加量取该拍完整指针距离。 | 采 `distanceBetween(enqPtrExt(0), deqPtrExt(0))`，将有效观察窗口的逐拍距离求和后核对相应计数器增量。 |  |
| 11.5.2 | Perf 构建逐拍累计已提交但未回收区间长度 | 使用生成该 `XSPerfAccumulate` 的调试构建，使对应完整指针间的距离在运行中变化。 | `cmtEntryCnt` 的每拍累加量取该拍完整指针距离。 | 采 `distanceBetween(cmtPtrExt(0), deqPtrExt(0))`，将有效观察窗口的逐拍距离求和后核对相应计数器增量。 |  |
| 11.5.3 | Perf 构建逐拍累计未提交区间长度 | 使用生成该 `XSPerfAccumulate` 的调试构建，使对应完整指针间的距离在运行中变化。 | `nCmtEntryCnt` 的每拍累加量取该拍完整指针距离。 | 采 `distanceBetween(enqPtrExt(0), cmtPtrExt(0))`，将有效观察窗口的逐拍距离求和后核对相应计数器增量。 |  |
| 11.5.4 | Perf调试构建统计原始虚实地址匹配失败 | enablePerfPrint 构建，改变 vpmaskNotEqual，包括有、无有效 query 的采样周期 | vaddr_match_failed 累计 vpmaskNotEqual 源事件，不额外假定已由 query.valid 限定；标准 RTL 未生成该计数器时不计 closure | 构建使能 enablePerfPrint，采 vpmaskNotEqual，按前一拍同通道 F.valid=0/1 分开采样 |  |
| 11.5.5 | Perf调试构建只对有效查询统计真实匹配失败 | enablePerfPrint 构建，有效 query 的 T+1 满足 vpmaskNotEqual，故 vaddrMatchFailed=1 | vaddr_match_really_failed 累计 vaddrMatchFailed，而非所有原始不一致周期；遵守前一拍 query.valid 限定，不计标准 RTL closure | 构建使能 enablePerfPrint，前一拍同通道 F.valid=1 且本拍 vpmaskNotEqual=1 |  |

### 11.6 SQ 生成的 Difftest 事件

start、offset 仅在同代 Data.fire 已写入且 vecDebug 有定义的单位步长向量上核对。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 11.6.1 | 完整Difftest构建中普通Store事件关联正确Owner | 启用 EnableDifftest 且保留相关事件的 SQ 构建，普通 Store 合法进入 DataBuffer | 同拍 diffStore.pmaStore 对应交接通道的普通记录，diffInfo.uop 取该槽身份 | EnableDifftest=1，标量条目对应 DBE.fire，记录该条目和本次交接通道 |  |
| 11.6.2 | 完整Difftest构建中向量Store事件关联正确Flow | 启用 EnableDifftest 且保留相关事件的 SQ 构建，向量 flow 合法进入 DataBuffer | 同拍 diffStore.pmaStore 对应交接 Flow，diffInfo.uop 取该 Flow 身份，调试字段按本节条件检查 | EnableDifftest=1，向量片段对应 DBE.fire，记录片段和本次交接通道 |  |
| 11.6.3 | 主存后备MMIO请求仅在合法握手时产生Difftest事件 | EnableDifftest=1，mmioReq.fire 且 memBackTypeMM=1 | ncStore 事件来自该 MMIO owner，不混用并行 NC payload | EnableDifftest=1 && mmioReq.fire && mmioReq.bits.memBackTypeMM |  |
| 11.6.4 | CBO.inval 写回握手时产生 Difftest 失效事件 | 启用 `EnableDifftest`，主存后备 CBO.inval 通过 `WB.fire` 完成写回。 | 事件的 `valid` 与触发握手一致，`addr` 取该事务锁存的块地址（`cboMmioPAddr`），`coreid` 取 `io.hartId`。 | 采 `WB.fire && deqCanDoCbo` 和物理队头的 `fuOpType`。用写回和队头历史核对触发事务。 |  |

## 12. 接口与配置适用范围

- **生成件观测边界。** 本配置 SQ 深度 56，写出宽度 2。校验分配区间、sqFull、慢速前递和保留的标量 WB 字段。enq.resp、needAlloc、canAccept、lqCanAccept、sqDeqPtr、快速前递、S2.miss 至 prefetch 链、WB.data、WB.sqIdx、UC.resp.id、部分向量异常字段（vstart、vl）在本生成件已裁剪。分配索引计算由上游检查。DBE 入队可比较完整指针，驻留及出队以 value 和事务历史恢复代次。
- **配置限定。** 调试计数、预取和 Difftest 仅在保留对应逻辑的构建采样。向量 MMIO 写回固定无效，向量 MMIO 异常按缓存无写路径检查。向量 NC 只检查异常处置和相应的阻塞行为。NC 的置位与地址有效共用 S1 更新条件，同代活动项的 nc=1 且 addrvalid=0 排除出覆盖目标。
- **可达性。** MMIO 单独使地址就绪、仅缺地址的已提交普通标量、S2 补置地址、特殊门控独立取值、同完整 ROB 标签跨指令复用、晚到响应与其他事务并发等条件项，先依据上游历史确认可达性。仅能从 SQ 接口构造的隔离点单列统计。表内数量包括这些条件项，回归目标按实际配置筛选。
- **模块职责。** SQ 验证写许可、请求、握手和自身状态。SB 实际写入、Uncache 接手后的前递与错误上报、Load 重放、MAB 内部回收、上游重定向路由各归所属模块。错误 mid、在途切换模式、无有效事务的迟到输入按协议约束处理。只有控制位和有效身份带比较义务。

### 遗漏复核去向

下表沿用 2026-12-11 审查编号。候选项按行为合并、拆分或修正，索引只用于追溯。

| 审查组 | 主文档位置 | 处理结果 |
|---|---|---|
| N01、N02、N03、A02 | §2.3、§2.5、§2.6 | 补读头负载、单槽位图、取消延迟、扫描上限与补跳边界，区分前缀进度和单槽就绪 |
| N04、N05、A03 | §3.1–§3.3 | 补双路地址、不同 bank 和同 bank 异 row 写入、S2 地址补置。Data 与 Mask 在 T+2 检查 |
| N06、A04 | §4.1–§4.5 | 补块、行、跨环及等待阴性条件，修正单条 Store 掩码预期 |
| N07、N08、A05、A06 | §5.1–§5.3、§5.6 | 补满缓冲并发出入、提交边界和向量可写资格，复用原有提交及异常检查 |
| N09 | §8.8 | 原有 ncStall 归入 NC，补等待、响应当拍及读头移走后的交接 |
| N10、A07 | §6.1–§6.3、§10.6 | 补异常缺数据排空、双片身份、回执及向量末片判定 |
| N11、N12、R03 | §10.5、§10.6、§10.8 | 补末片隔离和旧标志退出时的接替。正常后继标量 vecValid=1 |
| N13、N14、A08 | §7.1、§8.2、§8.4 | 补 MMIO 负载选择、启动与写回，复用 NC 高低半选择，增加迟到应答隔离 |
| N15、R04 | §2.4、§10.7 | 补 ER 清旧保新，按完整 ROB 与 level 检查 BR 取消及恢复优先级 |
| A01、A13 | §1.2、§10.2、§10.4、§11.2 | 补末槽边界、异常保持、多个 Flow 匹配和各指针身份 |
| A09、A10、A11、R02 | §7.3、§9.1–§9.6、§11.1 | 补排空、专用写回和 WFI 边界，按非 NC 应答修正许可恢复时序 |
| A12 | §7.2、§10.1 | 补错误隔离和特殊写回有效地址字段 |
| R01 | §1.2、§3.1、§5.5、§12 | 合并等价 MAB 回流，区分当前生成件与可选构建，仅采用本次 DUT 基线 |

## 附录　整理与独立复核记录

| 日期 | 检查者 | 范围 | 结果 |
|---|---|---|---|
| 2026-11-26 | 主 agent 静态结构检查 | 原版拆解的层级结构、覆盖条件、预期检查与文档链接 | 历史记录：通过，共 330 个末级场景；不代表本轮整理后的数量 |
| 2026-11-26 | subagent：storequeue_coverage_review，第一轮 | 逐项核对条件、检查项、组合、时序及语义覆盖 | 未通过：发现向量末尾组合遗漏、错误 beat 条件不明确、MAB 回收时序缺失及异常回填描述不具体；已修订 |
| 2026-11-26 | subagent：storequeue_readability_review，第一轮 | 层级、末级拆分粒度、术语和检查项可判定性 | 未通过：要求拆开就绪指针恢复分支、区分匹配失败计数器、明确 MAB 清理、异常优先级、异常位名称及标量数据格式；已修订 |
| 2026-11-26 | subagent：storequeue_coverage_review，第二轮 | 原版拆解的测试点语义 | 历史记录：通过，前轮问题均关闭，原版 330 个末级场景的层级编号无重复 |
| 2026-11-26 | subagent：storequeue_readability_review，第二轮 | 原版拆解粒度、字段、具体条件与检查内容 | 历史记录：通过，前轮问题均关闭；原版 330 个末级场景的字段齐全 |
| 2026-12-14 | subagent：review_storequeue_nc_testpoints_retry | NC 专项归属、condition 唯一性、checkpoint 单一性及源码行为 | 通过；建议将原 8.5.6 的单项和双项连续前缀拆开，已修订为 8.5.6 与 8.5.7 |
| 2026-12-14 | 主 agent 静态结构检查 | 当日版本编号、数量及文档格式 | 通过，共 250 个末级测试点，编号唯一；第 8 章 35 项；`git diff --check` 通过 |
| 2026-12-15 | sq_merge_a、sq_merge_b、sq_merge_c 首轮独立复核 | 第 1–4、5–8、9–12 章及各组遗漏 | 补齐位图阴性、提交前缀、无写完成、跨页归属、迟到响应隔离、向量接替和 WFI 时序等检查 |
| 2026-12-15 | 同组三名审查人二轮独立复核 | V2 合并稿 526 项，其中 NC 55 项 | 各章复核通过，首轮问题全部关闭 |

本轮采用源码与文档静态复核。各测试点的仿真结果和覆盖率另行统计。
