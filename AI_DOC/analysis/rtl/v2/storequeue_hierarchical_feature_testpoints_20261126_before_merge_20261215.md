# V2 StoreQueue 特性分层测试点

| 项目 | 内容 |
|---|---|
| 整理日期 | 2026-11-26 |
| 目标版本 | V2，当前分支 mem_ut_uvm_v2 |
| 原始文档 | [StoreQueue 功能特性测试点追踪矩阵](storequeue_functional_feature_testpoints_20261014.md) |
| 功能说明 | [StoreQueue 功能特性](storequeue_functional_features_20261014.md) |
| 本次采用的模板 | [特性测试点拆解规则草案](../../../project_management/feature_testpoint_decomposition_rule_draft_20261126.md)，仅本次按用户要求试用，草案仍未生效 |
| 原文基线 | 原文日期 2026-10-14；原文核验 commit e3916a0cd92346930e4566373f4db2bb68a060a8 |
| 原文生成 RTL 记录 | build/rtl/StoreQueue.sv；原文 SHA-256 为 6f0d67c9422a70d268260b79ce3bc5ff40dc5b0748c7570e1f25d37b60cd1490 |
| 本文定位 | 按功能列出 StoreQueue 的第三级测试场景、覆盖条件和预期检查 |
| 单模块 UT 复查依据 | [UT 模块测试点拆分规则](../../../project_management/flow/ut_module_testpoint_decomposition_rule.md)和[测试点文件描述规则（草稿ing）](../../../project_management/flow/testpoint_description_rule_draft_20261208.md)，本轮范围为原 6.4 至第 12 章 |

**阅读方式**

一级是特性，二级是功能小类，二级下表格的每一行是具体的第三级测试点。
第三级直接给出场景。覆盖条件用于识别场景是否发生，预期检查用于核对设计行为。
各章“依据”中的源码位置继承原文定位，源码根目录为 `src/main/scala/xiangshan/mem/`，
LSQ 文件位于其 `lsqueue/`，StoreUnit 位于 `pipeline/`，DatamoduleResultBuffer 位于 `sbuffer/`。
本次不是对当前 HEAD、重新生成 RTL 或参数配置的完整重新签核；历史 review 不作为本次验证结论。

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
| T / T+1 / T+2 | 源条件采样时刻及后续一拍、两拍；在寄存器更新后观察，不混用其他源事件的时间原点 |

## 功能覆盖率建模需要检测的信号组合

各测试点的 `condition` 描述场景发生的条件，`checkpoint` 给出预期检查。新增列描述覆盖模型需要采样的信号、取值及跨拍关系。同拍条件在同一采样拍求值，跨拍条件按通道、完整指针和事务代次配对。场景的命中和预期检查的结果分别记录。

| 缩写 | 信号来源 |
|---|---|
| `E[i]`、`S1[i]`、`S2[i]`、`D[i]`、`M[i]`、`VF[i]` | 依次为 `io.enq.req(i)`、`io.storeAddrIn(i)`、`io.storeAddrInRe(i)`、`io.storeDataIn(i)`、`io.storeMaskIn(i)`、`io.vecFeedback(i)`。表中可省略 `bits` 中间层。S2 无独立 valid，使用同通道前一拍的合法非 miss S1 和本拍 `updateAddrValid` |
| `F[i]`、`DBE[i]`、`SB[i]` | 依次为 `io.forward(i)`、`dataBuffer.io.enq(i)` 和 `io.sbuffer(i)` |
| `UC`、`ACK`、`RESP`、`CM`、`WB` | `UC=io.uncache`，`ACK=UC.idResp`，`RESP` 指 `UC.resp` 的接收事件，`CM.req/resp` 对应 `io.cmoOpReq/io.cmoOpResp`，`WB=io.mmioStout`。NC 应答按模式和合法事务归属配对。常量化的 ready 以生成件为准 |
| `BR`、`ER`、`flush` | 依次为 `io.brqRedirect`、`io.exceptionRedirect` 和 `io.flushSbuffer` |

正常入队、扫描和回填沿用各节的共同条件。内部状态、跨模块事件和源端事务记录按实际构建选择采样位置。构建选项和接口输入约束见第 12 章。表中的表达式使用 Scala 信号及上述缩写，建模前需核验其生成层次、有效性与采样拍。

**统一采样约束**

1. 正常输入必须属于当前 live owner；同 slot 不同 generation 的迟到事件由 driver/monitor/RM 检查，不假定所有 RTL 接收方均自动过滤。
2. storeAddrInRe 必须关联前一拍同 lane、合法 non-miss S1；无 update 资格时不消费无关负载。
3. 前递慢速 mask/data 和三类 invalid 对应前一拍 query；fast 信号能否观察按实际构建决定。
4. stAddrReadyVec/stDataReadyVec 是源 bitmap 的 T+1；ready pointer 按寄存器本身时刻观察。
5. sqDeq、sqEmpty、force_write 对应各自源条件 T+1；原文标准生成 RTL 的 perf[0..7] 对应源事件 T+2。
6. ExceptionBuffer 先过源寄存器再参与保持与最老仲裁；exceptionAddr 无独立 valid，只在已知异常生命周期中检查完整元数据。
7. 双 lane 顺序为 (lane0,lane1)，允许前缀 (0,0)、(1,0)、(1,1)；(0,1) 属于协议非法。
8. 复位后只比较具有复位定义的控制状态；uop、RAM、异常地址及无 valid 限定的提交身份负载不强制为零。
9. 同一批 NC 在途事务使用稳定的 `uncacheOutstanding` 配置，并按已发出的请求驱动合法 Ack 和最终响应。

**特性索引**

| 一级编号 | 特性 | 最终测试点数量 |
|---|---|---:|
| 1 | 入队与资源管理 | 26 |
| 2 | 队列指针管理 | 37 |
| 3 | 地址、数据与 Mask 回填 | 18 |
| 4 | Store-to-Load 数据前递 | 15 |
| 5 | 提交、缓存写出与完成状态管理 | 25 |
| 6 | 非对齐与跨边界写出 | 8 |
| 7 | MMIO 事务管理 | 10 |
| 8 | NC 事务管理 | 35 |
| 9 | CMO 与 CBO.zero 管理 | 14 |
| 10 | 异常、向量反馈与重定向恢复 | 41 |
| 11 | WFI、状态输出与观测 | 23 |
| 12 | 接口与配置适用范围 | 0 |

本文共列出 250 个末级测试点。第 12 章为适用范围说明。


## 1. 入队与资源管理

依据：原文第 5 节；`StoreQueue.scala:255-423,1540-1562`，`LSQWrapper.scala:172-185`。

共同条件与说明：正常入队统一满足 SQ、LQ 均允许接收、请求未被 redirect 取消、区间合法且互不重叠。入队阈值 `E=StoreQueueSize-LSQStEnqWidth`；入队占用量为指针距离 `validCount`。强制写出使用已分配条目数 `A=PopCount(allocated)`，高低水位记为 `U=ForceWriteUpper`、`L=ForceWriteLower`，两种占用量不混用。


### 1.1 复位

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 1.1.1 | 复位后所有条目处于未分配状态 | 完成复位且不发送入队请求 | 所有 `allocated=0`，不存在有效条目 | reset 释放，所有 E[i].valid=0 | |
| 1.1.2 | 复位后条目生命周期控制位恢复初值 | 完成复位且不发送回填或反馈 | 具有复位定义的 `completed/addrvalid/datavalid/committed/pending` 等状态恢复初值 | reset 释放，所有 S1.valid、D.valid、M.valid、VF.valid=0，S2.updateAddrValid=0 | |
| 1.1.3 | 复位后六类队列指针恢复定义的初值 | 完成复位且无推进事件 | 入队、提交、读取、出队、地址就绪、数据就绪指针恢复初值，多 lane 指针保留定义的初始偏移 | reset 释放，E[i].valid=0、commitCount=0、sqReadCnt=0、sqDeqCnt=0、BR.valid=0，地址和数据扫描首项均不就绪 | |
| 1.1.4 | 复位后 MMIO 状态机为空闲 | 完成复位且不注入 MMIO | `mmioState=s_idle` | reset 释放，无 MMIO 请求刺激，采复位后的观察窗口 | |
| 1.1.5 | 复位后 NC 状态机为空闲 | 完成复位且不注入 NC | `ncState=nc_idle` | reset 释放，无 NC 请求刺激，采复位后的观察窗口 | |
| 1.1.6 | 复位后特殊事务和向量异常控制无活动标记 | 完成复位且无新事务 | `noPending=1`、`vecExceptionFlag.valid=0`，CBO 控制状态无活动 owner | reset 释放，无新事务，E[i].valid=0、UC.req.fire=0、CM.req.fire=0、VF.valid=0 | |
| 1.1.7 | 复位后队列空标志延迟一拍输出 | 复位后头尾完整指针相等且保持无请求 | `sqEmpty` 在空条件的 T+1 为 1 | reset 释放后，同拍头尾完整指针相等，E[i].valid=0 | |
| 1.1.8 | 未初始化负载不被当作有效事务消费 | 复位后观察未分配条目的 uop、地址、data、mask、`exceptionAddr` | 不要求无 valid 限定的负载为零；monitor 检查其未被作为有效事务消费 | reset 释放后，采未分配槽位的 allocated[k]=0，并记录该槽位的 RAM/微操作负载。exceptionAddr 另在无有效异常事务的窗口观察 | |


### 1.2 入队管理

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 1.2.1 | 单路标量 Store 分配一个条目 | 单路标量请求有效且 `numLsElem=1` | 分配一个 live entry，保存 uop，设置 `allocated=1` 并初始化本代控制位 | 合法入队窗中仅一路 E[i].valid=1，非向量 Store 且 numLsElem=1 | |
| 1.2.2 | 同拍多路标量 Store 各占一个条目 | 多路标量请求同拍有效，各路 `numLsElem=1` | 区间不重叠，返回指针按前序分配数量偏移 | 合法入队窗中至少两路 E[i].valid=1，同拍均为标量 Store 且各 numLsElem=1 | |
| 1.2.3 | 同拍多路向量 Store 按各自 Flow 数分配 | 多路向量请求同拍有效，各路 Flow 数合法 | 每路占用对应长度的连续区间，后续起点包含前序实际分配量 | 合法入队窗中至少两路 E[i].valid=1，同拍均为向量 Store 且各 numLsElem 合法 | |
| 1.2.4 | 标量与向量混合入队按实际 Flow 数分配 | 同拍同时出现标量和向量请求 | 标量占一项，向量占对应 Flow 数，各路返回指针与累计分配量一致 | 合法入队窗中同拍存在标量 E[i].valid 和向量 E[j].valid，i≠j | |
| 1.2.5 | 最后一个向量 Uop 仅标记区间最后 Flow | 向量 `numLsElem>1` 且 `lastUop=1` | 分配多个条目，仅区间最后条目 `vecLastFlow=1` | 合法向量 E[i].valid 且 numLsElem>1、lastUop=1 | |
| 1.2.6 | 非最后向量 Uop 不标记最后 Flow | 向量 `numLsElem>1` 且 `lastUop=0` | 分配多个条目，该区间各条目 `vecLastFlow=0` | 合法向量 E[i].valid 且 numLsElem>1、lastUop=0 | |
| 1.2.7 | 分配区间跨越队列末端时正确环回 | 入队区间跨过最后物理 slot | 队列末端和起始段均正确分配，上界指针 value 环回且 flag 翻转 | 合法 E[i].valid，分配区间实际覆盖首尾两侧。用 sqIdx.value+numLsElem>StoreQueueSize 判定 | |
| 1.2.8 | 不分配 SQ 的 Lane 不增加后续分配偏移 | 完整 LSQ 中构造稀疏 `needAlloc`，其后仍有需分配的请求 | `io.enq.resp` 只累计需分配 Lane 的 Flow 数，不受其他 Lane 的负载扰动 | 在 LSQ 接口采前序 lane 的 SQ needAlloc=0、后序 lane 的 SQ needAlloc=1 且请求有效。对比前序 lane 的 numLsElem 变化 | |


### 1.3 容量管理

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 1.3.1 | 入队占用量小于等于阈值时允许入队 | `validCount<=E`，包含等于阈值的边界 | `allowEnqueue=1`、`enq.canAccept=1`、`sqFull=0` | validCount≤E，单独采 validCount=E | |
| 1.3.2 | 入队占用量大于阈值时通知上游停止入队 | `validCount>E`，包含 `E+1` | `allowEnqueue=0`、`enq.canAccept=0`、`sqFull=1`；这是上游发送约束，不是内部自动丢弃门控 | validCount>E，单独采 validCount=E+1 | |
| 1.3.3 | 达到高水位时开启强制写出 | `A>=U` | T+1 的 `force_write=1` | PopCount(allocated)≥U | |
| 1.3.4 | 高低水位之间已开启的强制写出保持开启 | 当前 `force_write=1` 且 `L<=A<U` | T+1 继续保持 `force_write=1` | L≤PopCount(allocated)<U 且 io.force_write=1 | |
| 1.3.5 | 高低水位之间未开启的强制写出保持关闭 | 当前 `force_write=0` 且 `L<=A<U` | T+1 继续保持 `force_write=0` | L≤PopCount(allocated)<U 且 io.force_write=0 | |
| 1.3.6 | 低于低水位时关闭强制写出 | `A<L` | T+1 的 `force_write=0`；不将其与 `sqFull` 等同 | PopCount(allocated)<L | |


### 1.4 出队和复用entry项状态管理

沿同一物理槽位跟踪旧 Store 物理出队、槽位空闲、新 Store 入队分配。出队更新后，被释放槽位的 `allocated` 和 `completed` 清零。本组复用 §2.2.2、§2.2.3 的单条和双条释放检查。新 Store 的控制状态在重新分配的同一时钟沿初始化，随后由本代回填建立地址、数据和内存属性。按完整 SQ 指针和事务代次识别每个 Store，再按相同物理槽号关联两代事务。

依据：`StoreQueue.scala:338-353,381-414,512-646,663-704`。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 1.4.1 | 出队后空闲槽位的旧数据不参与 SQ 前递 | 旧 Store 已从槽位 `k` 物理出队，槽位尚未重分配且保留旧负载，合法 Load 查询与旧 Store 的地址和字节范围重叠 | 查询拍槽位 `k` 不进入 SQ 前递候选，慢速结果不包含该槽位贡献的数据或 Mask。其他有效条目的贡献按各自事务归属检查 | 用物理释放事件记录槽位 `k` 和旧事务，关联该事务的地址与 Mask 回填历史。在无后续分配的窗口采 `F.valid`、地址匹配和字节重叠，按同通道关联查询与结果 | |
| 1.4.2 | 槽位再次入队分配时初始化新条目状态 | 旧 Store 已物理出队，新请求合法命中同一空闲槽位 | T+1 写入新 `uop`，`allocated=1`、`waitStoreS2=1`，`completed/addrvalid/datavalid/committed/pending/nc/mmio/unaligned/cross16Byte/vecMbCommit/hasException/prefetch` 均为 0。常规回填随后建立本代状态 | 记录槽位 `k` 的前一次物理释放及其代次。T 拍采该槽位的下一次合法 `entryCanEnq`，由请求有效、未取消和分配区间命中确定，隔离同时影响该槽位的其他更新 | |
| 1.4.3 | 复用条目的内存属性由本代 S2 建立 | 槽位已重新分配，旧 `memBackTypeMM` 仍保留，本代 S2 尚未更新，随后本代合法 S2 提供与旧值不同的属性 | 新条目等待 S2 时旧属性可以残留。依赖该属性的有效操作在本代 S2 和自身资格均成立后使用本代属性，检查槽中属性与后续有效请求一致 | 关联同槽旧代 S2 记录、重新分配事件及本代首次合法 S2。用前一拍同通道合法非 miss S1 和本拍 `S2.updateAddrValid` 确认本代更新 | |
| 1.4.4 | 复用条目的地址、数据与 Mask 来自本代回填 | 槽位重新分配时仍有旧 RAM 负载，新 Store 延后合法回填，并提供可区别于旧事务的地址、数据或 Mask | 本代地址或数据尚无效时，该槽位不能提供有效前递字节。回填齐备后，用合法前递或写出核对可见的地址、数据及 Mask 属于本代。Mask 随对应写入事件核对 | 关联同槽两代的回填记录，分别采本代 S1、D、M 的有效写入及地址和数据的有效级。按地址、数据、Mask 分别保留至少一种新旧值可区分的场景 | |


## 2. 队列指针管理

依据：原文第 6 节；`StoreQueue.scala:279-360,381-414,426-496,598-635,1133-1184,1493-1557`。

共同条件与说明：所有指针比较均包含 flag 和 value。连续前缀是从当前头部开始、直到第一个不满足条件条目之前的连续区间；后续就绪条目不能跨过中间缺口。


### 2.1 生命周期指针推进

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 2.1.1 | 入队事件推进分配尾指针 | 仅构造合法 enqueue，无其他指针推进原因 | `enqPtrExt` 按分配量推进，其余指针不因该事件同步推进 | 正常入队窗口 enqNumber>0，隔离提交、读取、物理释放和 BR | |
| 2.1.2 | 提交事件推进提交指针 | 构造合法 commit，隔离其他推进原因 | `cmtPtrExt` 按连续提交数推进，不将提交等同物理释放 | commitCount>0，隔离入队、读取、物理释放和 BR | |
| 2.1.3 | 读取完成事件推进读取指针 | 构造合法 read-complete，隔离其他推进原因 | `rdataPtrExt` 按对应读取完成数推进，允许暂时领先物理出队指针 | sqReadCnt>0，隔离入队、提交、物理释放和 BR | |
| 2.1.4 | 物理释放事件推进出队指针 | 队头存在连续已完成条目 | `deqPtrExt` 按释放数推进，不以入队或提交数量替代 | readyDeqVec 从 lane0 起有一个或多个连续为 1 | |
| 2.1.5 | 分配尾指针越过最后 Slot 时翻转代次 | enqueue 使 `enqPtrExt` 穿越队列末端 | value 环回且 flag 翻转，前后代次不混淆 | 正常入队窗口 enqNumber>0 且 enqPtrExt(0).value+enqNumber≥StoreQueueSize | |
| 2.1.6 | 提交指针越过最后 Slot 时翻转代次 | commit 使 `cmtPtrExt` 穿越队列末端 | value 环回且 flag 翻转 | commitCount>0 且 cmtPtrExt(0).value+commitCount≥StoreQueueSize | |
| 2.1.7 | 读取指针越过最后 Slot 时翻转代次 | read-complete 使 `rdataPtrExt` 穿越队列末端 | value 环回且 flag 翻转 | sqReadCnt>0 且 rdataPtrExt(0).value+sqReadCnt≥StoreQueueSize | |
| 2.1.8 | 出队指针越过最后 Slot 时翻转代次 | dequeue 使 `deqPtrExt` 穿越队列末端 | value 环回且 flag 翻转 | sqDeqCnt>0 且 deqPtrExt(0).value+sqDeqCnt≥StoreQueueSize | |


### 2.2 出队指针管理

核对被释放槽位的状态时，以 T 拍的出队指针定位槽位，并隔离同时影响该槽位的其他更新。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 2.2.1 | 队头不满足释放条件时阻止出队 | 覆盖两种场景。① 前两条均不满足 `allocated && completed`。② 队头已分配但未完成，第二条已分配且已完成 | `sqDeqCnt=0`，出队指针保持，T+1 的 `sqDeq=0`。场景②另检查第二个槽位的 `allocated=1`、`completed=1` 保持 | T 拍分别采样 ① `readyDeqVec(0)=0 && readyDeqVec(1)=0`，② `allocated[队头]=1 && completed[队头]=0 && readyDeqVec(1)=1`。用 T 拍的 `deqPtrExt(1).value` 定位第二个槽位 | |
| 2.2.2 | 只有首条完成时释放一个条目并使其失效 | 仅队头满足释放条件，下一条不满足 | 出队指针前进 1。T+1 检查 `sqDeq=1`，且本次释放的槽位 `allocated=0`、`completed=0` | T 拍 `readyDeqVec(0)=1` 且 `readyDeqVec(1)=0`，以 `deqPtrExt(0).value` 记录被释放槽位 | |
| 2.2.3 | 连续两条完成时释放两个条目并使其失效 | 队头连续两条满足释放条件 | 出队指针前进 2。T+1 检查 `sqDeq=2`，且本次释放的两个槽位均为 `allocated=0`、`completed=0` | T 拍 `readyDeqVec(0)=1` 且 `readyDeqVec(1)=1`，记录两路 `deqPtrExt(i).value` | |


### 2.3 rdataPtrExt读指针管理

**备注**

`i` 是 SQ 的读取位置，`j` 是 DataBuffer 的入队通道。完整 `sqPtr` 包含槽位编号 `value` 和环回标志 `flag`，两个字段均相等才算匹配。

| 推进原因 | 本拍条件 | 适用位置 |
|---|---|---|
| DataBuffer 接收读取结果 | 存在一个入队通道 `j` 同时满足 `dataBuffer.io.enq(j).fire`、`dataBuffer.io.enq(j).bits.sqNeedDeq` 和 `dataBuffer.io.enq(j).bits.sqPtr === rdataPtrExt(i)`。 | 第一、第二个读取位置 |
| NC 条目已完成 | `k = rdataPtrExt(i).value` 指向的槽位同时满足 `allocated(k) && completed(k) && nc(k)`。 | 第一、第二个读取位置 |
| MMIO 写回被接收 | `io.mmioStout.fire=1` 或 `io.vecmmioStout.fire=1`。 | 第一个读取位置 |

第一项可推进时，第二项才计数。第一项未满足时指针保持，仅第一项满足时前进一格，两项都满足时前进两格。本拍按 `sqReadCnt = PopCount(readyReadGoVec)` 计算推进量，下一拍各 `rdataPtrExt(i)` 加上该推进量。[读取指针推进逻辑](../../../../src/main/scala/xiangshan/mem/lsqueue/StoreQueue.scala#L319)

例如，跨 16 字节的 Store（包括跨 4 KiB 页的情况）拆成低、高两片，两片都携带原条目的完整 `sqPtr`。低片的 `sqNeedDeq=0`，高片的 `sqNeedDeq=1`。高片进入 DataBuffer 的当拍，这笔 Store 对读取指针推进量贡献一格。[拆分片段的字段赋值](../../../../src/main/scala/xiangshan/mem/lsqueue/StoreQueue.scala#L1262)

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 2.3.1 | 两个不同连续条目同拍完成时读取指针前进二 | 两个完整 `sqPtr` 连续且 lane0/lane1 前缀合法 | `rdataPtrExt` 前进 2，不把两个 owner 错误合并 | 对相邻两个完整读取指针分别独立核对 DBE 结束记录。两项均满足且 owner 不同 | |
| 2.3.2 | 普通缓存请求的读取结果被 DataBuffer 接收后，按所属 SQ 条目推进读指针 | 普通缓存请求的读取记录发生 DataBuffer 入队握手，即 `enq.valid && enq.ready`，且记录的 `sqNeedDeq=1`、完整 `sqPtr` 与当前读取位置 `rdataPtrExt(i)` 匹配。推进第二个读取位置时，第一个读取位置也需满足推进条件 | 仅匹配的读取位置计数，不由 SBuffer 物理释放时刻替代 | DBE[j].fire && DBE[j].bits.sqNeedDeq && DBE[j].bits.sqPtr==rdataPtrExt(i)，使用完整指针 | |
| 2.3.3 | MMIO 请求的写回被接收后，推进读指针 | 当前 MMIO 请求的写回发生 `mmioStout.valid && mmioStout.ready` 握手，即 `mmioStout.fire`，写回身份与当前正在处理的 MMIO 请求匹配 | 读取前沿按特殊写回原因推进，物理释放仍按其自身条件执行 | WB.fire 且写回身份属于当前 MMIO owner | |
| 2.3.4 | 跨 16 字节非对齐 Store 的高片进入 DataBuffer 时，读取指针前进一格 | 当前读取位置是一笔正常可缓存、无异常的跨 16 字节非对齐 Store。分别覆盖同页和跨 4 KiB 页，跨页时高页地址已就绪（`crossPageWithHit=1` 且 `crossPageCanDeq=1`）。T 拍低、高片同拍进入 DataBuffer（`DBE[0].fire=1` 且 `DBE[1].fire=1`），隔离同拍其他读取推进事件。 | 本拍两片的完整 `sqPtr` 均等于原 `rdataPtrExt(0)`，低片 `sqNeedDeq=0`，高片 `sqNeedDeq=1`。`sqReadCnt=1`，T+1 拍的 `rdataPtrExt` 按完整环形指针前进一格。 | 采当前条目的 `allocated`、`committed`、`unaligned`、`cross16Byte`、`mmio`、`hasException`，关联高页许可和两路 `DBE.fire`。按同页跨 16B、跨 4 KiB 页分别建仓，记录 T 拍完整读取指针供下一拍比较。 | |
| 2.3.5 | 跨 16 字节非对齐 Store 的高片等待进入 DataBuffer 时，读取指针保持 | 当前读取位置是一笔正常可缓存、无异常的跨 16 字节非对齐 Store，隔离同拍其他读取推进事件。T 拍分仓覆盖两类等待。其余写出资格满足时，DataBuffer 双路未同时就绪（`DBE[1].ready=0`，分别覆盖同页和高页地址已就绪的跨页条目）。DataBuffer 双路均就绪且其余写出资格满足时，当前跨页条目等待高页地址（`crossPageWithHit=1`、`crossPageCanDeq=0`）。 | 本拍两片均未发生 DataBuffer 入队握手，`sqReadCnt=0`。T+1 拍 `rdataPtrExt` 的槽位编号和环回标志均保持。 | 采当前条目的 `allocated`、`committed`、`unaligned`、`cross16Byte`、`mmio`、`hasException`、两路 `DBE.ready` 和跨页匹配、许可，记录 T 拍完整读取指针供下一拍比较。 | 正常拆分的高片在有效时固定携带 `sqNeedDeq=1`，保持场景通过入队受阻构造。 |


### 2.4 Redirect 期间指针和状态维护管理

入队指针 `enqPtrExt` 按取消数量回退。地址就绪指针 `addrReadyPtrExt` 和数据就绪指针 `dataReadyPtrExt` 按提交指针与出队指针的相对位置恢复。被取消的条目清除占用状态，槽位重新分配时初始化新条目状态。

指针恢复以一次独立的 Redirect 为例，T0 表示 Redirect 有效的采样拍，T1、T2、T3 表示后续各拍的寄存器可见值。恢复期间按上游协议暂停发送新入队请求。物理出队指针 `deqPtrExt` 的释放条件见 §2.2。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 2.4.1 | 入队指针回退量计入 Redirect 取消的队内未提交条目 | T0 出现普通 Redirect（`BR.valid=1`、`vecExceptionFlag.valid=0`），取消年龄范围涉及在队未提交条目。覆盖有或无同拍被取消的入队请求，并检查年龄范围涉及的已提交条目被保留 | T1 检查被取消槽位的 `allocated=0、completed=0`。年龄范围内的已提交条目 `needCancel=0`，可继续按原事务排空。T2 的 `sqCancelCnt` 包含在队取消数和同拍被取消请求的申请数 | T0 采 `BR.valid`、各槽位 `allocated/committed`、完整 ROB 身份及 `needCancel`，记录已有条目取消数。组合场景另采各路 `E.valid`、`numLsElem` 和 `enqCancelValid`，对齐 T2 的取消数量输出 | |
| 2.4.2 | Redirect 与入队同拍时，入队指针按有效请求的申请总数推进，被取消的申请计入回退量 | T0 的 Redirect 与入队请求同拍有效，至少一路请求命中取消范围。覆盖标量、向量请求，以及同时取消队内已有条目的组合 | 命中取消范围的请求不形成有效条目，其申请条目数计入 T2 的 `sqCancelCnt`，向量按 Flow 数统计。T0 的有效请求申请总数仍计入入队指针的前进量，T1 可见该次前进结果 | T0 采 `BR.valid && E[i].valid`、请求的完整 ROB 身份、`enqCancelValid(i)`、`numLsElem` 和分配区间，记录本拍全部有效请求的申请数量及其中被取消的数量。结合原槽位状态核对被取消请求未产生有效分配 | |
| 2.4.3 | Redirect 后入队指针按取消数量恢复 | T0 出现 Redirect，记录 Redirect 前的入队指针、本拍有效请求申请数及两类取消数量。恢复窗口停发新请求，并覆盖取消已有条目、取消同拍请求及两者同时发生的情况 | T1 的入队指针等于 T0 指针加本拍有效请求申请数。T1 期间入队数量对指针的推进贡献为 0，T2 指针保持。T2 输出取消总数，T3 的入队指针等于 T2 指针减去该总数。回退使用完整环形指针，后续合法请求从恢复位置开始分配 | 采 T0 的 `enqPtrExt`、`enqNumber`、`needCancel` 和各路 `enqCancelNum`，关联 T1 的 `lastCycleRedirect`、T2 的 `lastlastCycleRedirect/redirectCancelCount` 与 T3 的 `enqPtrExt`；恢复结束后采后续合法入队的起始位置 | |
| 2.4.4 | Redirect 时提交指针大于出队指针，地址和数据就绪指针恢复到提交指针 | `BR.valid=1` 且 `isAfter(cmtPtrExt(0), deqPtrExt(0))=1` | T+1 的 `addrReadyPtrExt` 和 `dataReadyPtrExt` 均取 T 拍的 `cmtPtrExt(0)`。就绪位图按各自的一拍延迟核对 | T 拍采 `BR.valid` 和提交、出队完整指针，比较队列顺序并记录恢复位置 | |
| 2.4.5 | Redirect 时提交指针不大于出队指针，地址和数据就绪指针恢复到计入本拍释放量的出队位置 | `BR.valid=1` 且 `isAfter(cmtPtrExt(0), deqPtrExt(0))=0` | T+1 的 `addrReadyPtrExt` 和 `dataReadyPtrExt` 均取 T 拍的 `deqPtrExtNext(0)`，即 T 拍出队指针加本拍实际释放数 | T 拍采 `BR.valid`、提交和出队完整指针及 `sqDeqCnt`。覆盖本拍释放数为零和非零的情况 | |
| 2.4.6 | 数据回填期间 Redirect 取消目标条目时，清除槽位占用状态 | 以 SQ 收到数据的拍次为 T 拍（`io.storeDataIn(i).fire=1`），目标槽位为 `k`。Redirect 在 T 拍或 T+1 拍取消该条目（`needCancel(k)=1`），按取消拍次分仓。 | T 拍取消时，T+1 拍 `allocated(k)=0`，该次数据流水跳过 `datavalid` 置位。T+1 拍取消时，若边沿前 `allocated(k)=1`，该次数据流水仍置位 `datavalid(k)`，取消逻辑在同一边沿清除 `allocated(k)`。边沿后槽位已失效。 | T 拍采 `io.storeDataIn(i).fire` 和 `io.storeDataIn(i).bits.uop.sqIdx`。按同一条目关联 T 或 T+1 拍的 `needCancel(k)`，并采 T+1 拍的 `lastStWbIndex`、`allocated(k)` 和边沿更新后的 `datavalid(k)`。 | |
| 2.4.7 | 被 Redirect 取消的槽位重新分配时，初始化新条目状态 | 旧条目被 Redirect 取消（`needCancel(k)=1`）。指针恢复完成后，新 Store 合法分配到同一空闲槽位（槽位 `k` 的 `entryCanEnq=1`）。 | 分配后的下一拍写入新 `uop`，`allocated(k)=1` 且 `datavalid(k)=0`。 | 跟踪同一物理槽位的取消和后续 `entryCanEnq`，覆盖重新分配前 `datavalid(k)=1` 的情况，核对新旧条目身份并隔离同拍其他更新。 | |


### 2.5 addrReadyPtrExr指针管理

**指针作用：**

`addrReadyPtrExt` 记录 SQ 的连续地址就绪进度。正常扫描每拍最多跨过 4 个连续满足地址就绪条件的条目，遇到首个未就绪条目或入队尾指针时停止。SQ 通过 `stAddrReadySqPtr` 将这个进度传给 LoadQueue。

- **地址等待重发（`C_MA`）**。当指针越过 Load 等待的 SQ 位置 `blockSqIdx` 时，可以解除地址等待。非严格等待还可通过单项就绪位图 `stAddrReadyVec` 解阻。[地址等待解阻](../../../../src/main/scala/xiangshan/mem/lsqueue/LoadQueueReplay.scala#L306)
- **RAW 违例跟踪**。指针尚未到达 Load 的 SQ 边界 `uop.sqIdx` 时，有效查询需要为较老 Store 的潜在冲突申请跟踪项。指针到达或越过该边界后，新的查询无需为此分配，已有跟踪项可以释放。[跟踪项分配](../../../../src/main/scala/xiangshan/mem/lsqueue/LoadQueueRAW.scala#L115) · [跟踪项释放](../../../../src/main/scala/xiangshan/mem/lsqueue/LoadQueueRAW.scala#L175)
- **RAW 资源等待重发（`C_RAW`）**。RAW 队列有空位，或指针已到达或越过该 Load 的 SQ 边界时，等待中的 Load 可以参与重发仲裁。[RAW 资源解阻](../../../../src/main/scala/xiangshan/mem/lsqueue/LoadQueueReplay.scala#L362)

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 2.5.1 | 当前指向的条目不满足地址就绪条件时，地址就绪指针保持不变 | 扫描首项不满足地址就绪条件 | `addrReadyPtrExt` 不推进 | 正常扫描窗内，地址就绪扫描首项为 0 | |
| 2.5.2 | 从当前指针开始连续 1～4 个条目满足地址就绪条件时，地址就绪指针推进对应数量的条目 | 连续就绪长度 `n` 在 1 至 4，随后有缺口或到达尾部 | 本拍前沿只推进 `n`，不跨缺口 | 正常扫描窗内从 addrReadyPtrExt 起连续 n 项满足地址扫描资格，后一项不满足或到尾部，n=1..4 | |
| 2.5.3 | 从当前指针开始连续至少 5 个条目满足地址就绪条件时，地址就绪指针每拍最多推进 4 个条目 | 连续至少五项地址就绪 | 本拍最多推进 4，其余在后续扫描处理 | 正常扫描窗内由条目状态和尾指针确认至少五项符合地址扫描资格。第 5 项需单独取状态 | |
| 2.5.4 | 地址就绪指针跨过队列末项时，槽位编号环回到队列起始段并翻转环回标志 | 合法扫描使地址就绪指针环回 | T+1 的 `value` 为本拍 `value` 加连续就绪推进量再减去 `StoreQueueSize`，`flag` 翻转。T+1 的地址就绪位图按 T 拍源位图核对 | 正常地址扫描窗内，当前指针 `value` 加连续就绪推进量达到或越过 `StoreQueueSize` | |


### 2.6 dataReadyPtrExt指针管理

**指针作用：**

`dataReadyPtrExt` 记录 SQ 从当前扫描位置开始连续满足数据就绪条件的进度，主要用于唤醒因 Store 数据未就绪而前递失败的 Load。该指针通过 `stDataReadySqPtr` 输出，经 LSQWrapper 和 LoadQueue 传给 LoadQueueReplay。

当 Load 查询 SQ 时，如果匹配的 Store 地址已经有效但数据尚未到达，SQ 会返回 `dataInvalid=1` 和 `dataInvalidSqIdx`。对于因数据前递失败（`C_FF`）进入重发队列的 Load，LoadQueueReplay 将对应的 Store 指针记录在 `blockSqIdx(i)` 中，并使用以下逻辑判断是否可以解除数据等待。

```scala
dataNotBlockVec(i) :=
    isAfter(io.stDataReadySqPtr, blockSqIdx(i)) ||
    stDataReadyVec(blockSqIdx(i).value) ||
    io.sqEmpty
```

假设重发队列中的 Load 正在等待 SQ5 的 Store 数据，即 `blockSqIdx(i)=SQ5`。

- `isAfter(io.stDataReadySqPtr, blockSqIdx(i))` 判断数据就绪指针是否已经越过 SQ5。例如指针已推进到 SQ6，SQ5 已被连续就绪扫描越过，或者已经通过出队补跳越过，此时可以解除阻塞。指针比较同时考虑 flag 和 value，支持队列环回。
- `stDataReadyVec(blockSqIdx(i).value)` 判断 SQ5 对应的物理槽位是否满足单项数据就绪条件。例如 SQ3 尚未就绪，连续就绪指针仍停在 SQ3，但 SQ5 已经满足就绪条件，等待 SQ5 的 Load 可以提前解除阻塞。该位图由 SQ 单项就绪条件寄存后输出。
- `io.sqEmpty` 表示 SQ 已为空，原本阻塞 Load 的 Store 已经退出 SQ，Load 可以重新发起查询。

上述三个条件为 OR 关系。LoadQueueReplay 还将 `dataNotBlockVec` 与同拍收到对应 Store 数据的条件合并，经 `stDataDeqVec` 解除 `C_FF` 类型重发条目的 `blocking` 状态。随后由重发仲裁选择 Load 重新执行。

正常扫描使用 `addrvalid && (mmio || datavalid)` 或 `vecMbCommit` 作为就绪判断的一部分，同时要求条目已分配、对齐且指针未到入队尾部。普通 Store 要求地址和数据均有效，MMIO Store 在地址有效并完成 MMIO 属性识别后即可满足该扫描分支。结合 MMIO Load 和 Store 的 ROB 头执行约束，可以推断该特殊条件用于减少 MMIO 条目对 Load 重发就绪进度的阻塞。实际数据前递仍要求 `datavalid=1`，MMIO 写请求发起仍要求地址和数据都有效。Load 解除阻塞获得的是重新执行的资格，重新执行时仍需通过实际前递检查。

源码依据见 [StoreQueue 指针及位图更新](../../../../src/main/scala/xiangshan/mem/lsqueue/StoreQueue.scala#L456)、[LoadQueueReplay 数据等待解除](../../../../src/main/scala/xiangshan/mem/lsqueue/LoadQueueReplay.scala#L295)、[MMIO Store 请求条件](../../../../src/main/scala/xiangshan/mem/lsqueue/StoreQueue.scala#L849) 和 [MMIO Load 请求条件](../../../../src/main/scala/xiangshan/mem/lsqueue/LoadQueueUncache.scala#L122)。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 2.6.1 | 普通条目地址和数据均有效时推进指针前进 | 当前条目已分配、非对齐标志为零且 `addrvalid && datavalid` | 可计入数据就绪连续前缀 | 扫描当前槽 allocated && !unaligned && addrvalid && datavalid | |
| 2.6.2 | MMIO 地址有效时可替代数据有效推进指针前进 | 当前条目已分配且非对齐标志为零，`addrvalid=1`、`mmio=1`、`datavalid=0` | 该项满足数据就绪公式，不因缺少 datavalid 单独阻塞 | 扫描当前槽 allocated && !unaligned && addrvalid && mmio && !datavalid | |
| 2.6.3 | MMIO 地址无效时不能只凭 MMIO 标志推进指针前进 | 当前条目 `addrvalid=0`、`mmio=1`、`vecMbCommit=0` | 数据前沿停在该项 | 扫描当前槽 !addrvalid && mmio && !vecMbCommit | |
| 2.6.4 | 向量合并反馈提交后允许推进指针前进 | 已分配的向量条目 `vecMbCommit=1` 且非对齐标志为零 | 数据前沿按反馈就绪分支推进 | 扫描当前向量槽 allocated && isVec && vecMbCommit && !unaligned | 被向量掩码屏蔽的片段不发起地址和数据回填。合并反馈置位 `vecMbCommit` 后，数据就绪指针可跨过该槽位，避免一直等待不会到来的回填。 |
| 2.6.5 | 非对齐条目阻塞数据就绪指针常规推进 | 当前扫描项 `unaligned=1` 且尚未由 dequeue 补跳 | 正常扫描不越过该项 | 扫描当前位置 unaligned=1，尚未命中本拍数据指针的出队补跳条件 | |
| 2.6.6 | 数据就绪中间缺口阻塞后续已就绪条目 | 当前扫描项不满足数据就绪，后面条目已满足 | 前沿停在缺口，不跳到后续条目 | 正常数据扫描窗内首个不合格槽后至少还有一个合格槽，且均在尾指针之前 | |
| 2.6.7 | 非对齐条目位于实际释放组时指针按实际出队释放数推进 | 释放组含非对齐项，dataReadyPtr 命中组内位置 i 且 `sqDeqCnt>i` | 补跳 `sqDeqCnt-i`，不重复、不越过未释放项 | deqPtrExt 指向的组含 unaligned 槽，dataReadyPtrExt==deqPtrExt(i) 且 sqDeqCnt>i | |
| 2.6.8 | 数据就绪指针跨过队列末项时，槽位编号环回到队列起始段并翻转环回标志 | 合法扫描或出队补跳使数据就绪指针环回 | T+1 的 `value` 为本拍 `value` 加有效推进量再减去 `StoreQueueSize`，`flag` 翻转。T+1 的数据就绪位图按 T 拍源位图及对应槽位代次核对 | 正常扫描或出队补跳窗内，当前指针 `value` 加有效推进量达到或越过 `StoreQueueSize` | |


## 3. 地址、数据与 Mask 回填

依据：原文第 7 节；`StoreQueue.scala:497-648`，`StoreUnit.scala:418,513-550`。

共同条件与说明：正常回填都对应当前 live 条目。S1 为 Store 地址输入阶段，S2 为同 lane 下一拍属性补充；S2 没有独立 owner ID，检查器保存上一拍合法 S1 身份。MAB 为非对齐缓冲，回流地址不覆盖普通地址 CAM。


### 3.1 S1 地址回填

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 3.1.1 | 普通地址命中且允许更新时置地址有效 | 非 MAB 的 S1 `valid && !miss && updateAddrValid` | 写 VAddr/PAddr CAM，更新 uop、addrvalid、nc 和非对齐信息 | S1.valid && !S1.bits.isFrmMisAlignBuf && !S1.bits.miss && S1.bits.updateAddrValid | |
| 3.1.2 | 普通地址禁止更新有效位时不置地址就绪 | 非 MAB 的 S1 有效且 `!miss && updateAddrValid=0` | CAM 和非对齐元数据可按源码写入，但不得因此把条目标为地址就绪 | S1.valid && !S1.bits.isFrmMisAlignBuf && !S1.bits.miss && !S1.bits.updateAddrValid | |
| 3.1.3 | MAB 最后一段回流允许合法地址有效更新 | MAB 回流 final、无 miss，且上游 `updateAddrValid=1` | 按合法回填更新地址有效状态，不覆盖普通 CAM 和原非对齐状态 | S1.valid && S1.bits.isFrmMisAlignBuf && !S1.bits.miss && S1.bits.updateAddrValid，配对 StoreUnit 的 isFinalSplit=1 | |
| 3.1.4 | MAB 非最后段无异常回流不更新地址有效位 | MAB 回流 non-final、无 exception，`updateAddrValid=0` | 保持地址有效更新关闭，不覆盖普通 CAM/非对齐状态 | S1.valid && S1.bits.isFrmMisAlignBuf && !S1.bits.updateAddrValid，配对 StoreUnit 的 isFinalSplit=0 且无异常回流 | |
| 3.1.5 | MAB 拆分片段带异常返回且允许更新时，置位原 SQ 条目的地址有效位并保留原 Store 的起始地址 | MAB S1 回流 isFrmMisAlignBuf=1、携带 exception，且 valid=1、miss=0、updateAddrValid=1 | addrvalid 置一，nc 与 uop 按本次输入更新；普通 VAddr/PAddr CAM 与原 unaligned/cross16Byte 保持，不以 child 地址覆盖父事务地址 | S1.valid && S1.bits.isFrmMisAlignBuf && !S1.bits.miss && S1.bits.updateAddrValid，且该回流携带异常 | |
| 3.1.6 | S1 Miss 时不进行正常地址及 S2 回填 | S1 `valid=1 && miss=1` | CAM 写使能、addrvalid/nc 正常更新及正常 S2 owner 资格被抑制；uop 仍可更新，非 MAB 分支仍采样非对齐元数据，不能按整拍无副作用处理 | S1.valid && S1.bits.miss | |


### 3.2 S2 属性更新

**备注**

S2 回填时，SQ 将以下属性写入前一拍同通道 S1 锁存的槽位。

- `mmio` 和 `pending` 都取自 S2 的 `mmio`。前者标记条目走 MMIO 类处理，后者标记条目正在等待该处理。
- `memBackTypeMM` 表示地址对应的存储后端类型，`1` 为主存，`0` 为 I/O。
- `hasException` 记录 S2 报告的异常状态。该位为 `1` 时，SQ 同时置位条目的 `addrvalid`。
- `prefetch` 保存 S2 的 DCache miss 信息（`io.storeAddrInRe(i).miss`），供后续写出时的预取逻辑使用。

回填完成时，SQ 清零 `waitStoreS2`，表示该条目已收到 S2 属性。

以下条件按同一通道 `i` 采样。`io.storeAddrIn(i).fire` 在该 `Valid` 接口上等于 `io.storeAddrIn(i).valid`。MAB 背压与 TLB miss 引发的重发在 [StoreUnit 重发流程](flows/store_tlb_hit_replay_and_retry_flow.md) 中追踪，SQ 的补充观察点为该事务对应的 S2 写使能和槽位属性。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 3.2.1 | 前拍 S1 有效且无 TLB miss、本拍允许 S2 更新时，补充条目属性 | 同一通道前一拍收到有效的 S1 地址请求（`io.storeAddrIn(i).fire=1`），且地址翻译未发生 TLB miss（`io.storeAddrIn(i).bits.miss=0`）。本拍 S2 允许更新（`io.storeAddrInRe(i).updateAddrValid=1`）。 | T 拍 `storeAddrInFireReg=1`。核对 `stWbIndexReg` 等于 T−1 拍 S1 的 `sqIdx.value`，T+1 检查该槽位的 `pending`、`mmio`、`memBackTypeMM`、`hasException`、`prefetch` 按 S2 输入更新，`waitStoreS2` 清零 | 同通道采 T−1 拍 `io.storeAddrIn(i).fire=1`、`io.storeAddrIn(i).bits.miss=0`，T 拍 `io.storeAddrInRe(i).updateAddrValid=1` | |
| 3.2.2 | 前拍 S1 无效或发生 TLB miss，或本拍禁止 S2 更新时，保持条目属性 | 同一通道前一拍没有有效的 S1 地址请求（`fire=0`），或前一拍收到有效的 S1 请求但发生 TLB miss（`fire=1` 且 `bits.miss=1`），或本拍 S2 禁止更新（`updateAddrValid=0`）。 | T 拍 `storeAddrInFireReg=0`。隔离其他写入后，T+1 核对被跟踪槽位的 `pending`、`mmio`、`memBackTypeMM`、`hasException`、`prefetch` 和 `waitStoreS2` 保持原值。空闲拍检查同通道上一笔已完成 S2 补充且仍在队的槽位 | 分仓覆盖①前一拍 `io.storeAddrIn(i).fire=0` 且本拍 `io.storeAddrInRe(i).updateAddrValid=1`，②前一拍 `io.storeAddrIn(i).fire=1`、`io.storeAddrIn(i).bits.miss=1` 且本拍 `io.storeAddrInRe(i).updateAddrValid=1`，③前一拍 `io.storeAddrIn(i).fire=1`、`io.storeAddrIn(i).bits.miss=0` 且本拍 `io.storeAddrInRe(i).updateAddrValid=0`。①可用同通道前一笔 S2 补充完成后的空闲拍触发 | |


### 3.3 数据与 Mask 写入

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 3.3.1 | 数据先到且 Mask 后到时分别保存 | 同一 live owner 的 data 先到，mask 稍后到 | 独立写入；datavalid 只跟随 data 流水，最终消费前两者收敛到同一事务 | 同一合法事务的 D.valid(Td) 与 M.valid(Tm)，Td<Tm | |
| 3.3.2 | Mask 先到且数据后到时分别保存 | 同一 live owner 的 mask 先到，data 稍后到 | Mask 不单独置 datavalid，数据到达后按其流水设置有效 | 同一合法事务的 M.valid(Tm) 与 D.valid(Td)，Tm<Td | |
| 3.3.3 | 数据与 Mask 同拍到达时正确配对 | 同一 live owner 的 data/mask 同拍有效 | 两路独立写入同一 owner，消费时内容一致 | 同拍 D.valid && M.valid，两路目标为同一合法事务 | |
| 3.3.4 | SB 字节数据按访问宽度复制写入 | 标量操作为 SB，合法数据写入 | 取输入 data 低 8 位重复填充到 VLEN 位后保存，不将高位旧数据作为有效字节来源 | 合法 D.valid，标量且 D.bits.uop.fuOpType 对应 SB | |
| 3.3.5 | SH 半字数据按访问宽度复制写入 | 标量操作为 SH，合法数据写入 | 取输入 data 低 16 位重复填充到 VLEN 位后保存，不将高位旧数据作为有效字节来源 | 合法 D.valid，标量且 D.bits.uop.fuOpType 对应 SH | |
| 3.3.6 | SW 字数据按访问宽度复制写入 | 标量操作为 SW，合法数据写入 | 取输入 data 低 32 位重复填充到 VLEN 位后保存，不将高位旧数据作为有效字节来源 | 合法 D.valid，标量且 D.bits.uop.fuOpType 对应 SW | |
| 3.3.7 | SD 双字数据按访问宽度复制写入 | 标量操作为 SD，合法数据写入 | 取输入 data 低 64 位重复填充到 VLEN 位后保存，不将高位旧数据作为有效字节来源 | 合法 D.valid，标量且 D.bits.uop.fuOpType 对应 SD | |
| 3.3.8 | 向量数据保持输入布局 | `FuType.isVStore` 为真，合法向量 data 写入 | 保存向量原布局，不走标量复制格式化 | 合法 D.valid 且 FuType.isVStore(D.bits.uop.fuType) | |
| 3.3.9 | CBO.zero 数据强制保存为零 | 合法 data 写入且 `fuOpType=cbo_zero` | 数据模块写入全零，不受输入 data 旧值影响 | 合法 D.valid 且 D.bits.uop.fuOpType=cbo_zero | |
| 3.3.10 | 数据写入后的有效级置对应条目 datavalid | data fire 后到下一拍保持同一 live owner，`allocated(lastStWbIndex)=1` | 在下一拍数据有效级将对应 datavalid 寄存器置 1，按寄存器更新后观察 | D.valid(T)，T+1 的 lastStWbIndex 对应本次数据输入，allocated[k]=1 且事务代次相同 | |


## 4. Store-to-Load 数据前递

依据：原文第 8 节；`StoreQueue.scala:649-828`，`StoreQueueData.scala:140-268`。

共同条件与说明：前递指把较老 Store 尚未写入下游的数据直接提供给较年轻 Load。query 是一次查询；blocker 是阻止 Load 继续执行的 Store。以下慢速结果均与前一拍合法 query 对应。mask1/mask2 是环形年龄窗口的两个连续区段，不是任意稀疏候选集。前递逻辑不按 `nc` 属性筛除候选，通用前递场景应至少使用一个合法 `nc=1` 的 SQ entry 作为 owner 验证其可见性；此输入仍归入通用前递覆盖，不另计 NC 专属行为。


### 4.1 年龄窗口与未命中

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 4.1.1 | 无地址匹配且无阻塞者时返回空前递 | query 年龄窗口内无有效匹配且无未就绪 blocker | T+1 无 forwarding byte，dataInvalid、addrInvalid、matchInvalid 均为 0 | F.valid，年龄窗口内无有效地址匹配，也无地址依赖或数据阻塞候选 | |
| 4.1.2 | 同 Flag 查询只搜索 Load 之前的老 Store | query 的 SQ flag 与 dequeue flag 相同 | 只搜索 dequeue 至 Load SQ 边界之前的连续区间，排除年轻 Store | F.valid && F.sqIdx.flag==deqPtrExt(0).flag，sqIdxMask 对应该查询边界 | |
| 4.1.3 | 跨 Flag 查询正确拼接环形年龄窗口 | query 的 SQ flag 与 dequeue flag 不同 | 只搜索队列末段及起始段中的较老 Store，不把年轻项混入候选 | F.valid && F.sqIdx.flag!=deqPtrExt(0).flag，sqIdxMask 对应该查询边界 | |


### 4.2 按字节选择前递数据

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 4.2.1 | 单个 Store 只重叠一个字节时仅返回该字节 | 唯一 ready Store 与 Load 仅 1 byte overlap | T+1 的 mask 只包含该字节，data 对应 Store 原字节 | F.valid，年龄窗口仅一个可前递地址候选，与 F.mask 的有效字节交集恰为 1 | |
| 4.2.2 | 单个 Store 部分覆盖 Load 时返回重叠部分 | 唯一 ready Store 只覆盖 Load 所需字节的真子集 | T+1 mask/data 仅包含实际重叠部分 | F.valid，唯一候选与 F.mask 的交集非空且不等于 F.mask | |
| 4.2.3 | 单个 Store 完全覆盖 Load 时返回全部所需字节 | 唯一 ready Store 覆盖 Load 的全部有效字节 | T+1 mask 覆盖全部所需字节，data 正确 | F.valid，唯一候选与 F.mask 的交集等于非零 F.mask | |
| 4.2.4 | 多个 Store 覆盖不同字节时合并各字节数据 | 多个 ready Store 命中同一 Load 的互不重叠字节 | 每个 byte 来自其匹配 owner，结果可以由多个条目拼合 | F.valid，至少两个可前递候选的有效字节与 F.mask 分别相交，且这些交集互不重叠 | |
| 4.2.5 | 多个 Store 覆盖同一字节时选择较年轻者 | 多个较老于 Load 的 ready Store 同时覆盖同一 byte | 该 byte 取年龄最近的匹配 Store，不取更老的旧值 | F.valid，至少两个不同较老候选的有效字节与 F.mask 交集含同一字节 | |


### 4.3 数据未就绪与非对齐阻塞

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 4.3.1 | 地址命中但数据未就绪时报告数据阻塞 | 年龄窗口内有地址匹配且 datavalid 为零的 Store | T+1 `dataInvalid=1`；有 mask2 阻塞项时先选 mask2，段内选物理 index 最大项并恢复其完整指针 | F.valid，年龄窗口有 allocated && addrvalid && !datavalid 且虚地址匹配的槽 | |
| 4.3.2 | 年龄窗口内的非对齐 Store 触发重放阻塞 | 年龄窗口内存在 `allocated && unaligned` 条目 | T+1 `dataInvalid=1`，不要求该项地址 CAM 命中；blocker 同样遵守 mask2 优先及段内反向优先级，不建立非对齐成功前递 | F.valid，年龄窗口有 allocated && unaligned 的槽 | |


### 4.4 地址依赖与 Store-Set 等待

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 4.4.1 | 非严格等待命中未就绪地址时返回依赖阻塞者 | non-strict LFST wait 指向年龄窗口中的地址未就绪 Store | `addrInvalid=1`，按 mask2 优先、段内物理 index 最大项选择 blocker | F.valid && !F.uop.loadWaitStrict && F.uop.loadWaitBit，年龄窗口内有 waitForRobIdx 对应的地址未就绪槽 | |
| 4.4.2 | 非严格等待无地址阻塞项时返回查询边界 | query 为 non-strict 且不存在 addrInvalid mask 项 | `addrInvalid=0`，addrInvalidSqIdx 回退 query SQ pointer；无效 blocker 不作为真实依赖消费 | F.valid && !F.uop.loadWaitStrict，查询拍的 addrInvalidMask1 和 addrInvalidMask2 均为零 | |
| 4.4.3 | 严格等待被任意较老的未就绪地址阻塞 | strict wait，年龄窗口有地址未就绪 Store，即使不是 LFST 指定 Store | `addrInvalid=1`，返回 query `sqIdx-1`，不按实际阻塞项 index 替代 | F.valid && F.uop.loadWaitStrict，年龄窗口内 hasInvalidAddr 为真，另含非指定依赖槽触发 | |


### 4.5 地址一致性与流水归属

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 4.5.1 | 虚拟与物理地址候选不一致时报告匹配失败 | 同一 query 的有效年龄窗口中 VAddr/PAddr CAM 候选不一致 | T+1 `matchInvalid=1`，普通前递数据不作为架构结果使用 | F.valid(T) 且同一年龄窗口有效槽的虚、实 CAM 候选不一致，可用 T+1 的 vpmaskNotEqual 对齐 | |
| 4.5.3 | 三个前递端口同拍查询时结果独立 | 三端口同拍输入不同地址、年龄窗口及 blocker | 每路结果对应自己的 query，不共享错误 owner 或历史状态 | F[0..2].valid 同拍全为 1，地址、年龄窗口与阻塞设置可区分 | |


## 5. 提交、缓存写出与完成状态管理

依据：原文第 9 节；`StoreQueue.scala:1133-1184,1186-1361`，`DatamoduleResultBuffer.scala:48-85`。

共同条件与说明：commit 表示允许提交；DataBuffer 是读取结果缓冲；SBuffer 是下游 Store 缓冲。读取推进、下游接收、completed 置位、物理 dequeue 是不同事件。双 lane 组合按 `(lane0,lane1)` 表示，lane1 不越过 lane0。vecValid=0 表示可握手排空但不形成真实内存写。


### 提交 `committed` 状态管理

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 5.1.1 | 标量满足 ROB 边界且 S2 完成后允许提交 | 标量 head 已分配，满足 pending pointer 边界、未 cancel、S2 已完成，MMIO 状态允许 | `committed=1`，提交指针按连续前缀推进 | 当前提交槽 allocated、非 isVec、!waitStoreS2、!needCancel，ROB 不晚于上一拍 pendingPtr，且特殊事务状态允许提交 | |
| 5.1.2 | 向量尚未收到合并提交反馈时阻塞提交 | 向量已到提交边界但 `vecMbCommit=0` | 不提交该条目，不越过它推进提交前沿 | 当前向量槽 allocated 且 ROB 已到提交边界，但 vecMbCommit=0。隔离其他阻塞 | |
| 5.1.3 | 向量收到匹配合并反馈后允许提交 | 匹配 feedback 已置 `vecMbCommit=1`，其他提交条件满足 | 该向量条目进入连续提交前缀 | 已按 ROB/uopIdx 配对向量 VF，当前向量槽 allocated && vecMbCommit，且 ROB 边界、取消和特殊事务状态条件均允许提交 | |
| 5.1.4 | 提交前缀出现缺口时阻止后续条目越过 | 同一提交组内，从当前提交指针 `cmtPtrExt(0)` 起依次是三个相邻的未提交标量条目 A、B、C。三者均已分配（`allocated=1`）、满足 ROB 提交边界且未被取消（`needCancel=0`），MMIO 状态允许提交。A、C 已完成 S2 属性回填（`waitStoreS2=0`），B 仍在等待 S2（`waitStoreS2=1`）。 | 提交指针停在缺口，后续条目不得越过提交 | 同一提交组中有一项不具备独立提交资格，其后仍有具备独立资格的槽。资格不含前缀门控 | |
| 5.1.5 | MMIO 未到可释放阶段时阻塞普通提交 | MMIO FSM 非 idle，且不满足 wait 阶段的提交释放条件 | 普通 commit 不穿过未完成 MMIO，合法流下提交断言不触发 | mmioState!=s_idle 且不满足 mmioState==s_wait && 前一拍 scommit>0 | |


### 5.2 正常缓存写出sbuffer与背压处理

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 5.2.1 | 对齐可缓存标量提交后进入缓存写出路径 | 已提交、地址与数据有效、无 NC/MMIO 阻塞 | 按 owner 进入 DataBuffer，再从 SBuffer lane 发出，最终 completed 并物理释放 | 读取槽 allocated && committed && addrvalid && datavalid，当前及本路依赖的前槽无 mmio/nc 阻塞，选择对齐可缓存事务 | |
| 5.2.2 | 无有效请求或两路均不就绪时，不发生写出握手 | 本拍两路均无有效请求（`valid=00`，`ready` 取 `00`、`10` 或 `11`），或有有效请求但两路均不就绪（`valid` 取 `10` 或 `11`，`ready=00`）。 | 本拍两路 `fire` 均为 0，DataBuffer 不出队。若已有待发请求，下一拍检查原请求及其负载保持。 | 同拍采样两路 `SB[i].valid` 和 `SB[i].ready`，分别覆盖 `(00,00)`、`(00,10)`、`(00,11)`、`(10,00)`、`(11,00)`。 | 组合写作 `(valid, ready)`，每个两位值均按 `lane0`、`lane1` 排列。`(00,00)` 表示两路请求均无效且两路均不就绪。下同。 |
| 5.2.3 | 仅首路满足握手条件时，只交接首条请求 | 本拍首路请求有效且就绪（`SB[0].valid=1` 且 `SB[0].ready=1`），第二路请求无效或未就绪（`SB[1].valid=0` 或 `SB[1].ready=0`）。 | 本拍仅 `SB[0].fire=1`，DataBuffer 只出队首条。若本拍第二路已有有效请求，下一拍该请求成为首路待发请求，负载保持。 | 同拍采样两路 `SB[i].valid` 和 `SB[i].ready`，分别覆盖 `(10,10)`、`(10,11)`、`(11,10)`。 | |
| 5.2.4 | 两路均有效且就绪时，同拍交接两条请求 | 本拍两路请求均有效且两路均就绪（`valid=11` 且 `ready=11`）。 | 本拍两路 `fire` 均为 1，DataBuffer 按队列顺序出队两条。 | 同拍采样两路 `SB[i].valid` 和 `SB[i].ready`，覆盖 `(11,11)`。 | |
| 5.2.5 | 第二路有效或就绪时，第一路对应信号也必须为 1 | 分别观察本拍第二路请求有效（`SB[1].valid=1`）和第二路接收就绪（`SB[1].ready=1`）。 | 第二路有效时检查同拍 `SB[0].valid=1`。第二路就绪时检查同拍 `SB[0].ready=1`。 | `SB[1].valid=1` 和 `SB[1].ready=1` 分别建仓。 | `valid` 是 SQ 输出，`ready` 是 SBuffer 提供给 SQ 的输入。 |
| 5.2.6 | 读口 0 的 NC 条目不进入普通 DataBuffer 写出路径 | 常规非跨 16B 入队分支中，读口 0 条目满足普通写出其余资格，且 `nc(rdataPtrExt(0).value)=1`。 | `ncStall=1`，`DBE[0].valid=0`。 | 采读口 0 完整 SQ 指针、`allocated/committed/allvalid/nc/mmio/unaligned/cross16Byte` 和 `DBE[0].valid`，隔离其他完成原因。 | 这是普通缓存写出路径的通用门控场景，非 NC 专属数据处理。跨 16B 双片分支另按第 6 章检查。 |
| 5.2.7 | 读口 1 当前为 NC 时阻止该读口进入普通 DataBuffer | 常规非跨 16B 入队分支中，读口 0 为具备普通写出资格的非 NC Store，读口 1 满足其他写出资格且 `nc(ptr1)=1`、`nc(ptr0)=0`。 | `DBE[1].valid=0`，读口 1 的 NC 条目不进入普通写出路径。 | 采两路完整 SQ 指针和各自资格，确认 `nc(ptr1)=1`、`nc(ptr0)=0`，检查 `DBE[1].valid=0`。 | 这是普通缓存写出路径的通用门控场景。 |
| 5.2.8 | 读口 0 为 NC 时阻止读口 1 的普通 Store 越过队头 | 常规非跨 16B 入队分支中，读口 0 为 NC（`nc(ptr0)=1`），读口 1 为满足其他普通写出资格的非 NC Store（`nc(ptr1)=0`）。 | `ncStall=1`，`DBE[1].valid=0`，后项不越过 NC 队头进入普通写出路径。 | 采两路完整 SQ 指针、读口 0 的 NC 属性、读口 1 的普通写出资格及 `DBE[1].valid`。 | 这是普通缓存写出路径的通用顺序门控场景。 |
| 5.2.9 | 多拍背压解除后每个负载只发送一次 | SBuffer 对待发送项背压多拍，再恢复合法 ready | 背压期间 owner/payload 稳定，解除后各项只 fire 一次 | 同一待发送负载连续多拍 SB.valid && !SB.ready，随后对应通道 ready 恢复 | |


### 5.3 异常情况下写回处理

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 5.3.1 | 已提交的可缓存标量 Store 有异常时，允许与 SBuffer 握手并禁止数据写入 | 标量 cacheable 条目 `hasException=1` 且达到合法排空阶段 | DataBuffer/SBuffer 可用 `vecValid=0` 握手，真实 SBuffer writeReq 为零 | 标量可缓存槽 allocated && committed && hasException，已到合法排空位置 | |
| 5.3.2 | 已提交的向量 Store 字节掩码全为 0 时，禁止数据写入并允许条目出队 | 向量提交条件满足且 mask 全零 | `vecValid=0`，释放路径可前进，不产生真实写 | 目标是合法提交的向量槽且数据模块给该槽的有效字节掩码全零 | |
| 5.3.3 | 有异常的可缓存标量 Store 完成最后一次 SBuffer 握手后，按序释放 SQ 槽位 | 标量异常条目完成 no-write drain | 对应 entry 最终释放，内存无该条目写入副作用 | 标量异常条目有匹配的 SB.fire，vecValid=0，且对应最后交接记录 | |
| 5.3.4 | 有异常的向量 Store 完成无写握手后，按序释放对应 SQ 槽位 | 向量条目已满足提交及缓存侧交接条件。覆盖该条目自身有异常（`hasException=1`），以及同 ROB 较早片段的异常使该条目被屏蔽。对齐的自身异常场景使用 `nc=0`、`mmio=0` 和匹配的向量异常反馈。 | 该条目以 `vecValid=0` 与 SBuffer 交接，最后一条记录握手后按序释放对应 SQ 槽位。上述对齐的自身异常场景无对应的普通 UC 请求。 | 按完整 `sqPtr` 关联提交、`hasException` 或同 ROB 异常屏蔽条件、`SB.fire`、`vecValid` 和 `sqNeedDeq`。 | StoreUnit 若把向量 MMIO 地址转为异常，SQ 按自身异常这一仓处理。 |


### 5.4 队列完成 `completed` 状态管理

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 5.4.1 | 跨 16 字节边界的 Store 仅低地址片段与 SBuffer 握手时，原 SQ 条目保持未完成 | split low fragment 向 SBuffer fire，`sqNeedDeq=0` | 不因低半段单独置原 entry completed | SB.fire && !sqNeedDeq，缓冲记录的完整指针对应非对齐低片 | |
| 5.4.2 | 跨 16 字节边界的 Store 高地址片段与 SBuffer 握手时，标记原 SQ 条目完成 | split high fragment 向 SBuffer fire，`sqNeedDeq=1` 且非 wline | 只完成该 split store 的原始 owner | SB.fire && sqNeedDeq && !wline，缓冲记录的完整指针对应非对齐高片 | |
| 5.4.3 | 普通写出与 SBuffer 握手且满足完成条件（`sqNeedDeq=1`、`wline=0`）时，按 DataBuffer 保存的 `sqPtr` 标记对应 SQ 条目完成 | `fire && sqNeedDeq && !wline` | 仅 payload `sqPtr` 对应 entry 的 completed 置位，不以当前读头替代 owner | SB.fire && sqNeedDeq && !wline，记录对应负载的完整 sqPtr | |
| 5.4.6 | 标量 MMIO 写回握手时，标记当前队头的 MMIO 条目完成 | 当前 MMIO owner 的 `mmioStout.fire` | 对应 owner completed，读取和物理 dequeue 后续按各自事件推进 | WB.fire 且写回属于当前 MMIO 事务 | |
| 5.4.7 | CBO.zero 专用写回握手后才标记原 SQ 条目完成 | 主存后备的 CBO.zero 在 T 拍与 SBuffer 完成有效的整行写握手（`SB[i].fire=1`、`bits.wline=1`、`bits.vecValid=1`）。跟踪同一条目在 SBuffer 排空后的专用写回握手（U 拍 `io.cboZeroStout.fire=1`）。 | T+1 拍核对 `cboZeroSqIdx` 保存的是整行写请求的原 SQ 指针。从 T+1 拍到 U 拍握手前，原条目 `completed=0`。U+1 拍原条目 `completed=1`，同时清除 `cboZeroValid`。 | T 拍采样 `SB[i].fire`、`SB[i].bits.wline`、`SB[i].bits.vecValid`，记录 `dataBuffer.io.deq(i).bits.sqPtr` 和该槽的 `memBackTypeMM`。跟踪后续 `io.flushSbuffer.empty` 和 `io.cboZeroStout.fire`。 | |


### 5.5 写出属性传递

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 5.5.1 | S2 回填 DCache Miss 后，同一笔 Store 写出到 SBuffer 时携带预取提示（`prefetch=1`） | 本代 S2 采样 miss，随后条目合法进入 DataBuffer/SBuffer | entry prefetch 与输出 payload 对应，只在 owner/valid 成立时检查 | 合法 S2 更新且 S2.miss=1，随后同一代次条目合法进入 DataBuffer/SBuffer。S2.miss 需在保留信号的边界采样 | |
| 5.5.2 | Store 交给 SBuffer 时，根据地址回填时保存的整行写标志和写入有效位生成 `wline` | 普通条目携带合法 `wlineflag/rlineflag`，进入写出路径 | DataBuffer/SBuffer wline 属性与地址模块输出一致 | 条目合法进入写出路径时，关联原 S1 的 wlineflag 与地址读口的 rlineflag | |


## 6. 非对齐与跨边界写出

依据：原文第 10 节；`StoreQueue.scala:1198-1337`，`StoreUnit.scala:498-550`，`StoreMisalignBuffer.scala`。

读头是 `rdataPtrExt(0)` 指向的条目。跨 16 字节拆分时，低片和高片分别通过 `DBE[0]`、`DBE[1]` 进入 DataBuffer。`io.maControl.toStoreQueue.crossPageWithHit` 表示 MAB 中的跨页请求是否匹配当前读头，`crossPageCanDeq` 表示 MAB 是否已给出交接许可。SQ 通过 `io.maControl.toStoreMisalignBuffer.doDeq` 发出交接回执。下文的输入组合按 `(crossPageWithHit, crossPageCanDeq)` 排列。


### 6.1 非对齐与跨十六字节拆分及入队

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 6.1.1 | 非对齐 Store 未跨 16 字节边界时，向 DataBuffer 交接一条记录 | 读取位置 `i` 的条目已分配、已提交（`allocated=1`、`committed=1`），且非对齐但未跨 16 字节边界（`unaligned=1`、`cross16Byte=0`）。读头未进入跨 16 字节的双片处理分支。当前槽没有 MMIO 或 NC 阻塞（`mmioStall=0`、`ncStall=0`，第二路还检查前一读取槽）。标量条目须地址和数据均有效（`allvalid=1`）或自身已有异常（`hasException=1`）。向量条目也须满足二者之一，并且已有向量合并提交标志（`vecMbCommit=1`）。本拍对应的 DataBuffer 入队口就绪（`DBE[i].ready=1`）。 | 本拍 `DBE[i].fire=1`，该条目交接一条 `DataBufferEntry`。记录的物理地址和虚地址均向下对齐到 16 字节，数据按原虚地址低 4 位所指的字节偏移左移，Mask 取 SQ 中保存的值。记录携带匹配的完整 `sqPtr`，`sqNeedDeq=1`。异常屏蔽命中时，该记录的 `vecValid=0`，用于排空。 | 同拍采样读头分支条件、目标完整读指针、`allocated`、`committed`、`unaligned`、`cross16Byte`、`isVec`、`allvalid`、`hasException`、`vecMbCommit`、`mmioStall`、`ncStall` 和对应的 `DBE[i].ready`。按标量/向量及正常/异常分仓，记录写出负载和异常屏蔽条件供检查。 | `allvalid=addrvalid && datavalid`。向量有效写入还要求该条目的 Mask 非零且没有异常屏蔽。异常屏蔽包括条目自身异常、第二路按同 ROB 承接前项异常，以及匹配的 `vecExceptionFlag`。 |
| 6.1.2 | 同页内跨 16 字节且 DataBuffer 双路就绪时，按当前 Store 的地址拆分并交接两片DateEntry | 当前读头是同一 4 KiB 页内跨 16 字节的无异常可缓存 Store，已分配、已提交并满足拆分写出资格（`allocated=1`、`committed=1`、`unaligned=1`、`cross16Byte=1`，标量 `allvalid=1`，向量 `vecMbCommit=1`）。本拍两路 DataBuffer 入队口均就绪，MAB 跨页请求未命中，交接许可未给出（`crossPageWithHit=0`、`crossPageCanDeq=0`）。 | 低、高片本拍同时进入 DataBuffer，携带同一完整 `sqPtr`。数据和 Mask 按虚地址低 4 位移位后拆分。低片物理地址取 SQ 保存的物理地址按 8 字节向下对齐后的值，高片物理地址取低片地址加 8 字节。本拍 `doDeq=0`。 | 同拍采样完整读指针、读头的拆分与写出资格、两路 `DBE[i].ready=1` 和跨页输入组合 `(0,0)`。记录当前条目的虚地址、物理地址、数据和 Mask。 | |
| 6.1.3 | 跨 16 字节 Store 只有 DataBuffer 首路就绪时，低、高片均不入队 | 当前读头的 Store 需要跨 16 字节拆分（`unaligned=1`、`cross16Byte=1`），其余拆分写出条件均满足。DataBuffer 入队端仅首路就绪（`DBE[0].ready=1`、`DBE[1].ready=0`）。 | 本拍两路入队 `valid` 均为 0，两路均无握手（`DBE[0].fire=0`、`DBE[1].fire=0`）。低、高片等待双路同时就绪。 | 同拍采样读头的拆分与写出资格，以及 DataBuffer 两路入队 `ready`，按 `(lane0, lane1)=(1,0)` 采样。 | |


### 6.2 跨4K页拆分及入队

共同条件为当前读头是一笔无异常的可缓存标量 Store，已分配、已提交（`allocated=1`、`committed=1`），地址和数据均有效（`allvalid=1`），且需要跨 16 字节拆分（`unaligned=1`、`cross16Byte=1`）。同拍两路 DataBuffer 入队口均就绪（`DBE[0].ready=1`、`DBE[1].ready=1`）。

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 6.2.1 | 当前跨页 Store 尚未获得交接许可时，低、高片均等待入队databufferEntry | 在共同条件下，当前读头是跨 4 KiB 页的 Store。MAB 中的跨页请求匹配该条目，但本拍尚未给出交接许可（`crossPageWithHit=1`、`crossPageCanDeq=0`）。 | 本拍低、高片均不进入 DataBuffer（两路 `DBE[i].fire=0`），SQ 输出 `doDeq=0`。 | 同拍采样读头的分配、提交、地址与数据有效、无异常及跨 16 字节拆分状态，关联两路 `DBE[i].ready=1` 和跨页输入组合 `(1,0)`。 | |
| 6.2.2 | 当前跨页 Store 获得交接许可时，高片使用 MAB 提供的物理地址 可以入队databufferEntry| 在共同条件下，当前读头是跨 4 KiB 页的 Store，MAB 请求匹配且已给出交接许可（`crossPageWithHit=1`、`crossPageCanDeq=1`）。MAB 提供的高页物理地址与 SQ 低片物理地址加 8 字节不同。 | 低、高片本拍同时进入 DataBuffer。低片使用 SQ 保存的物理地址按 8 字节对齐后的值，高片使用 `io.maControl.toStoreQueue.paddr`。两片携带同一个完整 SQ 指针，SQ 在握手当拍输出 `doDeq=1`。 | 在共同条件下同拍采样跨页输入组合 `(1,1)`，记录完整读指针 `rdataPtrExt(0)`、SQ 保存的物理地址和 MAB 输入的 `paddr`。 | |
| 6.2.3 | 同页跨 16 字节的 Store A 在读头。MAB 已为 B 准备好许可，但 B 还没到读头 阻塞B databufferEntry入队| 在共同条件下，当前读头是同页跨 16 字节的 Store A。MAB 已为另一笔跨 4 KiB 页的 Store B 给出交接许可，但 B 还没到读头（`crossPageWithHit=0`、`crossPageCanDeq=1`）。B 的高页物理地址与 A 的预期高片物理地址不同。 | A 的低、高片本拍同时进入 DataBuffer，携带 A 的完整 `sqPtr`。A 的高片物理地址取 A 的低片地址加 8 字节。本拍 `doDeq=0`。 | 同拍采样共同条件、跨页输入组合 `(0,1)` 和 A 的完整读指针，记录 SQ 保存的 A 的物理地址和 MAB 输入的 B 的高页物理地址。 | |


### 6.3 写回 SBuffer 处理

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 6.3.1 | SBuffer 双路就绪时，跨 16 字节 Store 的低、高片同拍握手 | T 拍，同一笔跨 16 字节的可缓存 Store 的低片和高片已进入 DataBuffer，分别在首路和第二路待发（两路 `SB[i].valid=1`、`SB[i].bits.vecValid=1`）。分别覆盖同页内跨 16 字节和跨 4 KiB 页。SBuffer 两路均就绪（`(SB[0].ready, SB[1].ready)=(1,1)`）。 | T 拍低、高片分别在首路和第二路与 SBuffer 握手（`(SB[0].fire, SB[1].fire)=(1,1)`）。 | T 拍根据同一完整 `sqPtr` 和首路、第二路的 `sqNeedDeq=(0,1)` 配对低、高片，采两路的 `valid`、`vecValid` 和 `ready`，关联原 Store 的页边界类型。覆盖 `ready=(1,1)`。 | 这里采样 DataBuffer 到 SBuffer 的交接。6.1.2 和 6.1.3 采样 DataBuffer 入队端。 |
| 6.3.2 | SBuffer 仅首路就绪时，跨 16 字节 Store 的低片先握手，高片下一拍转到首路 | T 拍，同一笔跨 16 字节的可缓存 Store 的低片和高片已进入 DataBuffer，分别在首路和第二路待发（两路 `SB[i].valid=1`、`SB[i].bits.vecValid=1`）。分别覆盖同页内跨 16 字节和跨 4 KiB 页。SBuffer 仅首路就绪（`(SB[0].ready, SB[1].ready)=(1,0)`）。 | T 拍只有低片握手（`(SB[0].fire, SB[1].fire)=(1,0)`）。T+1 拍高片从首路待发（`SB[0].valid=1`），完整 `sqPtr`、`sqNeedDeq`、地址、数据和 Mask 与 T 拍第二路的高片一致。 | T 拍根据同一完整 `sqPtr` 和首路、第二路的 `sqNeedDeq=(0,1)` 配对低、高片，采两路的 `valid`、`vecValid` 和 `ready`，关联原 Store 的页边界类型。覆盖 `ready=(1,0)`，保存 T 拍第二路高片的负载供次拍核对。 | |


## 7. MMIO 事务管理

依据：原文第 11 节；`StoreQueue.scala:828-918,1070-1088`。

共同条件与说明：MMIO 是内存映射 I/O；SAF 表示 Store Access Fault，HWE 表示 hardwareError。正常 MMIO 事务从 ROB 头发起；以下 request/response/writeback 均归属同一已建立 owner。


### 7.1 请求、响应与提交完成

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 7.1.1 | 无异常的标量 MMIO 到 ROB 队头后发送请求，正常写回后等待提交 | 物理队头是回填齐备、无异常的普通标量 MMIO，且 `rob.pendingst=1`、`rob.pendingPtr` 等于队头 ROB 指针。应答合法且无错误。 | 状态按 `idle → req → resp → wb → wait` 推进。进入 `wait` 后，等到采到 `scommit>0` 才回到 `idle`。 | 采队头 `allocated/pending/addrvalid/datavalid/hasException` 和 ROB 队头条件，同一事务关联 `UC.req.fire`、非 NC `RESP`、`WB.fire` 与 `scommit`。 | `completed` 置位见 5.4.6。 |
| 7.1.2 | MMIO 请求受背压时保持地址和数据，解除后握手一次 | 普通 MMIO 请求已有效，Uncache 连续多拍未就绪（`UC.req.valid=1`、`UC.req.ready=0`），随后恢复就绪，期间 WFI 未请求。 | 背压期间 `mmioState=s_req`，请求的地址、数据、Mask 和身份保持。恢复后该条请求只握手一次并进入响应等待。 | 采 `mmioState`、`UC.req.valid/ready`、`bits.nc=0` 和请求负载。 | |
| 7.1.3 | MMIO 写回受背压时保持写回负载，解除后握手一次 | 标量 MMIO 已进入写回阶段（`mmioState=s_wb`），`WB.valid=1`、`WB.ready` 连续多拍为 0 后恢复。 | 保持写回身份、数据和异常位，同一笔写回只握手一次并退出 `s_wb`。 | 按同一条目采 `WB.valid/ready`、`WB.bits.uop` 和 `mmioState`。 | |


### 7.2 错误响应处理

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 7.2.1 | MMIO 响应仅 Denied 时按访问异常写回 | 普通 MMIO 正在等待响应，收到该请求的非 NC 响应（`RESP.fire=1`、`nc=0`、`denied=1`、`corrupt=0`）。 | 写回 Store Access Fault。`WB.fire` 后直接回到 `s_idle`。 | 采 `mmioState=s_resp`、`UC.resp.fire`、响应 `nc/denied/corrupt` 和随后匹配的写回。 | |
| 7.2.2 | MMIO 响应仅 Corrupt 时按硬件错误写回 | 普通 MMIO 正在等待响应，收到该请求的非 NC 响应（`RESP.fire=1`、`nc=0`、`denied=0`、`corrupt=1`）。 | 写回 hardwareError。`WB.fire` 后直接回到 `s_idle`。 | 采 `mmioState=s_resp`、`UC.resp.fire`、响应 `nc/denied/corrupt` 和随后匹配的写回。 | |
| 7.2.3 | MMIO 响应同时 Denied 和 Corrupt 时优先写回访问异常 | 普通 MMIO 正在等待响应，收到该请求的非 NC 响应（`RESP.fire=1`、`nc=0`、`denied=1`、`corrupt=1`）。 | 仅写回 Store Access Fault。`WB.fire` 后直接回到 `s_idle`。 | 采 `mmioState=s_resp`、`UC.resp.fire`、响应 `nc/denied/corrupt` 和随后匹配的写回。 | |


### 7.3 WFI 对特殊请求发起和排空的影响

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 7.3.1 | WFI 请求期间暂停尚未握手的普通 MMIO 请求 | 普通标量 MMIO 已到 `mmioState=s_req`，`io.wfi.wfiReq=1`，隔离其他请求。 | WFI 有效期间普通 MMIO 的 `UC.req.valid=0`，状态保留；解除 WFI 后原请求可以握手。 | 采 `mmioState`、`io.wfi.wfiReq`、`UC.req.valid/ready` 和 `UC.req.bits.nc=0`。 | |
| 7.3.2 | WFI 请求期间暂停尚未握手的非零 CBO 请求 | 主存后备非零 CBO 已排空 SBuffer、处于请求阶段，`io.wfi.wfiReq=1`，隔离其他请求。 | WFI 有效期间 `CM.req.valid=0`，状态保留；解除 WFI 后原 CBO 请求可以握手。 | 采 `deqCanDoCbo`、`cboFlushedSb`、`mmioState=s_req`、WFI 请求和 `CM.req.valid/ready`。 | |
| 7.3.3 | WFI 请求期间暂停尚未握手的 CBO.zero 下一段请求 | 非缓存 CBO.zero 已收到非末段正常响应，下一段请求尚未握手，`io.wfi.wfiReq=1`。 | WFI 有效期间下一段请求 valid 为 0，偏移保持；解除 WFI 后从原偏移继续。 | 采 `cboZeroOffset`、`mmioState=s_req`、`io.wfi.wfiReq` 和对应 UC/CM 请求 valid/ready。 | |
| 7.3.4 | 已握手的 MMIO 请求在 WFI 期间继续响应或写回 | 普通 MMIO 已完成请求握手，在响应等待或写回阶段拉高 `io.wfi.wfiReq`，分阶段提供合法响应或打开写回 ready。 | 响应可使状态进入 `s_wb`，写回握手可退出 `s_wb`，该笔请求不重新发出。 | 关联同一 `UC.req.fire`，按 `mmioState=s_resp`、`s_wb` 分仓，采 WFI 和对应响应或写回握手。 | |


## 8. NC 事务管理

依据：原文第 12 节，`StoreQueue.scala:301-310,523-529,919-990,1133-1184,1210-1237`。

共同条件与说明：NC 是不可缓存 Store。请求资格只针对当前读取头的已分配普通标量条目。`uncacheOutstanding=0` 时，StoreQueue 等待最终响应后完成条目；`uncacheOutstanding=1` 时，按 Ack 的 `mid` 完成 SQ 生命周期，之后外部事务仍可存在。跨 16B 双片生成、异常写入屏蔽和 `ncStall` 是 StoreQueue 通用路径行为，分别在第 6 章和第 5.2 节验证。此处只检查 NC 专有的属性、请求、响应、完成及其交互结果。


### 8.1 NC 属性保存

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 8.1.1 | 合法地址回填将 NC 属性保存到对应 SQ entry | 同一通道 `i` 的地址回填有效（`S1[i].fire=1`），允许更新地址属性（`S1[i].bits.updateAddrValid=1`），且无 TLB miss（`S1[i].bits.miss=0`），输入 `S1[i].bits.nc=1`。 | 对应 SQ entry 的 `nc=1`，owner 与 `uop.sqIdx` 一致。 | 关联同通道 S1 的 `fire/updateAddrValid/miss/nc`、完整 `sqPtr` 和下一拍目标 entry 的 `nc`。 | 通用地址与属性更新条件见 3.1。未满足回填资格时的属性保持由通用回填抑制点检查。 |


### 8.2 NC 请求资格、负载与请求背压

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 8.2.1 | 已提交且地址、数据齐备的普通标量 NC 读头进入请求态 | 当前读头合法且已分配、未完成、已提交、地址与数据有效（`allocated=1`、`completed=0`、`committed=1`、`addrvalid=1`、`datavalid=1`），并满足 `nc=1`、`isVec=0`、`hasException=0`、`mmio=0`、非 CBO，WFI 未请求。 | `ncState` 从 `nc_idle` 转入 `nc_req`，`ncReq.valid=1`。 | 采当前 `rdataPtrExt(0)` 对应槽位的上述状态、`ncState`、`io.wfi.wfiReq` 和内部 `ncReq.valid`。 | CBO.zero 等专用路径见第 9.4 节。 |
| 8.2.2 | NC Store 尚未提交时不启动 NC 请求 | 当前读头是已分配、未完成、地址和数据齐备的普通标量 NC Store，唯一不满足项为 `committed=0`。 | `ncState` 保持 `nc_idle`，该条目不产生 NC 请求。 | 采当前读头完整指针、`allocated=1`、`completed=0`、`committed=0`、`nc=1`、`allvalid=1`、`ncState` 和 UC 请求。 | |
| 8.2.3 | NC Store 地址尚未有效时不启动 NC 请求 | 当前读头是已分配、未完成、已提交的普通标量 NC Store，地址尚未有效（`addrvalid=0`），其余合法请求条件满足。 | `ncState` 保持 `nc_idle`，该条目不产生 NC 请求。 | 采当前读头完整指针、`allocated=1`、`completed=0`、`committed=1`、`nc=1`、`addrvalid=0`、`datavalid=1`、`ncState` 和 UC 请求。 | |
| 8.2.4 | NC Store 数据尚未有效时不启动 NC 请求 | 当前读头是已分配、未完成、已提交的普通标量 NC Store，数据尚未有效（`datavalid=0`），其余合法请求条件满足。 | `ncState` 保持 `nc_idle`，该条目不产生 NC 请求。 | 采当前读头完整指针、`allocated=1`、`completed=0`、`committed=1`、`nc=1`、`addrvalid=1`、`datavalid=0`、`ncState` 和 UC 请求。 | |
| 8.2.5 | outstanding Ack 已完成但读指针尚未推进的 NC owner 不重复发请求 | 合法 outstanding NC owner 收到 Ack 后的周期，`ncState=nc_idle`，当前读取头暂仍指向该 entry，且 `allocated=1`、`completed=1`、`nc=1`。 | 该 owner 不重新进入 `nc_req`，不重复发 NC 请求。 | 关联同一 owner 的 Ack、当前 `rdataPtrExt`、`completed/nc`、`ncState` 和内部 `ncReq.valid`。 | 仅检查 Ack 与读指针寄存更新之间的合法观察窗口。 |
| 8.2.6 | 普通 NC 请求 ready 时握手并进入 Ack 等待态 | `ncState=nc_req`、`io.wfi.wfiReq=0`、无 MMIO 请求占用共享出口（`mmioReq.valid=0`）、`io.uncache.req.ready=1`，且当前普通标量 NC 请求有效。 | `UC.req.fire=1`，状态进入 `nc_req_ack`。 | 关联同一 owner 的 `ncState`、`mmioReq.valid`、UC request valid/ready/fire 和请求的 NC 标记。 | |
| 8.2.7 | NC 请求物理地址位 3 为 0 时发送低半数据和 Mask | 合法普通标量 NC 请求握手（`UC.req.fire=1`、`UC.req.bits.nc=1`），无 MMIO 请求占用共享出口，`paddr[3]=0`，低半字节 Mask 有效，数据签名可区分。 | 请求的 64 位 data 和 8 位 mask 取自低半；PA、VA、ROB、`memBackTypeMM` 和 `id` 属于同一 NC owner。 | 采同一 owner 的 UC 请求握手、`mmioReq.valid=0`、物理地址位 3、输入 SQ data/mask、输出 data/mask 及请求身份字段。 | |
| 8.2.8 | NC 请求物理地址位 3 为 1 时发送高半数据和 Mask | 合法普通标量 NC 请求握手（`UC.req.fire=1`、`UC.req.bits.nc=1`），无 MMIO 请求占用共享出口，`paddr[3]=1`，高半字节 Mask 有效，数据签名可区分。 | 请求的 64 位 data 和 8 位 mask 取自高半；PA、VA、ROB、`memBackTypeMM` 和 `id` 属于同一 NC owner。 | 采同一 owner 的 UC 请求握手、`mmioReq.valid=0`、物理地址位 3、输入 SQ data/mask、输出 data/mask 及请求身份字段。 | |
| 8.2.9 | 普通 NC 请求受背压时保持请求有效和负载 | 普通标量 NC 请求已到 `nc_req`，无 MMIO 请求占用共享出口（`mmioReq.valid=0`），下游连续多拍未就绪（`UC.req.ready=0`），期间 WFI 未请求。 | 背压期间 `UC.req.valid=1`，状态保持 `nc_req`，同一 owner 的地址、数据、Mask、ROB 和 id 保持。 | 关联 `ncState`、`mmioReq.valid`、`UC.req.valid/ready` 和同一 owner 请求负载，跨连续多个采样拍比较。 | |
| 8.2.10 | 普通 NC 请求解除背压后握手并进入 Ack 等待态 | 同一 NC 请求在 `nc_req` 已受背压，随后 `mmioReq.valid=0`、`UC.req.ready=1` 且 WFI 未请求。 | 请求握手一次（`UC.req.fire=1`），状态进入 `nc_req_ack`。 | 关联同一 owner 背压期间与解除后的 valid/ready/fire、`mmioReq.valid`、请求 id 和 `ncState`。 | |
| 8.2.11 | WFI 请求期间暂停尚未握手的 NC 请求 | `ncState=nc_req` 且 NC 请求已具备资格，`io.wfi.wfiReq=1`，无 MMIO 请求占用共享出口。 | WFI 有效期间 `ncReq.valid=0`，状态保持 `nc_req`。 | 采 `ncState`、`io.wfi.wfiReq`、`mmioReq.valid`、`ncReq.valid` 和 UC ready。 | 与 MMIO/CBO 的 WFI 场景分开。 |


### 8.3 关闭 NC outstanding 时的应答与完成

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 8.3.1 | 关闭 outstanding 时，NC Ack 到达后仍等待最终响应 | 普通标量 NC 请求已握手，`io.uncacheOutstanding=0`，随后收到与请求匹配的合法 NC Ack。 | Ack 后状态进入 `nc_resp`，对应 SQ entry 尚未因 Ack 置 `completed`。 | 关联同一 owner 的 `UC.req.fire`、Ack 的 `mid/nc`、`ncState` 和 `completed`。 | |
| 8.3.2 | 关闭 outstanding 时，正常最终响应结束 NC 请求等待 | 前项 Ack 已收到，当前 NC owner 正等待最终响应，最终响应 `(denied,corrupt)=(0,0)`。 | 合法最终响应使 `ncState` 回到 `nc_idle`。 | 按请求 owner 关联 `ncState=nc_resp`、`UC.resp.fire`、`bits.nc=1`、`denied=0`、`corrupt=0`。 | |
| 8.3.3 | 关闭 outstanding 时，仅 Denied 的最终响应结束 NC 请求等待 | 当前 NC owner 正等待最终响应，最终响应 `(denied,corrupt)=(1,0)`。 | 合法最终响应使 `ncState` 回到 `nc_idle`。 | 按请求 owner 关联 `ncState=nc_resp`、`UC.resp.fire`、`bits.nc=1`、`denied=1`、`corrupt=0`。 | |
| 8.3.4 | 关闭 outstanding 时，仅 Corrupt 的最终响应结束 NC 请求等待 | 当前 NC owner 正等待最终响应，最终响应 `(denied,corrupt)=(0,1)`。 | 合法最终响应使 `ncState` 回到 `nc_idle`。 | 按请求 owner 关联 `ncState=nc_resp`、`UC.resp.fire`、`bits.nc=1`、`denied=0`、`corrupt=1`。 | |
| 8.3.5 | 关闭 outstanding 时 Denied 与 Corrupt 同时置位的最终响应结束 NC 请求等待 | 当前 NC owner 正等待最终响应，最终响应 `(denied,corrupt)=(1,1)`。 | 合法最终响应使 `ncState` 回到 `nc_idle`。 | 按请求 owner 关联 `ncState=nc_resp`、`UC.resp.fire`、`bits.nc=1`、`denied=1`、`corrupt=1`。 | |
| 8.3.6 | 关闭 outstanding 时最终响应按保存指针完成 NC owner | `io.uncacheOutstanding=0`，NC 请求已握手并登记 `ncWaitRespPtrReg`，收到该请求的最终 NC 响应。 | 只将 `ncWaitRespPtrReg` 对应 SQ entry 的 `completed` 置位。 | 关联请求 id、`ncWaitRespPtrReg`、`ncDoResp`、`ncPtr` 和目标槽位的 `completed`，隔离其他完成事件。 | 对应原 5.4.5。 |


### 8.4 开启 NC outstanding 时的 Ack 与完成

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 8.4.1 | 开启 outstanding 时，合法 NC Ack 使当前请求状态退出等待 | 普通 NC 请求已握手且 `ncState=nc_req_ack`，收到带 NC 标记的合法 Ack（`ACK.valid=1`、`ACK.bits.nc=1`）。 | Ack 后 `ncState` 回到 `nc_idle`。 | 采当前状态、同一请求的握手、Ack 的 NC 标记与身份。 | |
| 8.4.2 | 开启 outstanding 时，按 Ack 的 `mid` 完成对应 SQ entry | `io.uncacheOutstanding=1`，合法 NC Ack 的 `mid` 与已发请求 owner 匹配。 | 仅 Ack `mid` 对应槽位的 `completed` 置位。 | 采 `ACK.bits.mid`、`ncSlaveAckMid`、目标槽位及前后 `completed`，并关联合法请求 owner。 | 对应原 5.4.4。 |
| 8.4.3 | 前一笔 NC 最终响应未到时，Ack 后允许发出下一笔 NC | outstanding 模式下 NC A 已收到匹配 Ack，A 的最终响应尚未到；队列下一读头 B 是另一笔具备请求资格的 NC Store。 | A 的最终响应未到时，B 可以发出请求。 | 采 A/B 不同完整 `sqPtr` 或请求 id、A Ack、A response 尚未发生和 B `UC.req.fire`。 | 与 B 的 Ack 完成归属分别检查。 |
| 8.4.4 | 前一笔最终响应未到时，下一笔 NC 的 Ack 完成其自身 owner | 8.4.3 中 B 已发出请求，收到与 B owner 匹配的 Ack。 | 只完成 B 的 SQ entry，不改写 A 的完成归属。 | 采 A/B 不同 owner、B 请求握手、B Ack 的 `mid` 和 A/B 各自 `completed`。 | |
| 8.4.5 | 开启 outstanding 时正常最终响应不再次完成已 Ack 的 SQ entry | NC owner 已凭 Ack 完成，之后收到该 owner 的最终 NC response，`(denied,corrupt)=(0,0)`。 | 最终响应不再次置位或改写该 owner 的 `completed`。 | 关联先前 Ack 的 `mid`、最终响应身份、`io.uncacheOutstanding=1` 和完成位。 | |
| 8.4.6 | 开启 outstanding 时仅 Denied 的最终响应不再次完成 SQ entry | 已 Ack 完成的 NC owner 收到最终 NC response，`(denied,corrupt)=(1,0)`。 | 最终响应不再次置位或改写该 owner 的 `completed`。 | 关联先前 Ack 的 `mid`、最终响应身份、`io.uncacheOutstanding=1`、`denied=1`、`corrupt=0` 和完成位。 | |
| 8.4.7 | 开启 outstanding 时仅 Corrupt 的最终响应不再次完成 SQ entry | 已 Ack 完成的 NC owner 收到最终 NC response，`(denied,corrupt)=(0,1)`。 | 最终响应不再次置位或改写该 owner 的 `completed`。 | 关联先前 Ack 的 `mid`、最终响应身份、`io.uncacheOutstanding=1`、`denied=0`、`corrupt=1` 和完成位。 | |
| 8.4.8 | 开启 outstanding 时 Denied 与 Corrupt 同时置位的最终响应不再次完成 SQ entry | 已 Ack 完成的 NC owner 收到最终 NC response，`(denied,corrupt)=(1,1)`。 | 最终响应不再次置位或改写该 owner 的 `completed`。 | 关联先前 Ack 的 `mid`、最终响应身份、`io.uncacheOutstanding=1`、`denied=1`、`corrupt=1` 和完成位。 | |


### 8.5 NC 异常完成与读指针交互

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 8.5.1 | 标量 NC Store 提交时已有异常则直接标记完成 | 已分配标量 NC entry 带异常（`isVec=0`、`nc=1`、`hasException=1`），并在本拍获得提交资格。 | 下一拍对应槽位 `completed=1`。 | 以同一完整 `sqPtr` 关联 NC 属性、异常属性、标量类型和提交事件，采对应槽位的 `completed`。 | 从原 5.3.5 拆分。 |
| 8.5.2 | 已异常的标量 NC Store 不产生普通 NC 请求有效 | 标量 NC entry 满足异常提交完成条件。 | 该 owner 的 `ncReq.valid=0`。 | 关联同一 owner 的异常提交、NC 请求状态和 `ncReq.valid`，不依赖下游 ready。 | 与 8.5.1 为同一前置事务的不同预期行为，分别检查。 |
| 8.5.3 | 对齐向量 NC 异常提交后标记对应条目完成 | 对齐向量 entry 经合法回填为 `isVec=1`、`nc=1`、`mmio=0`、`hasException=1`，匹配向量反馈后获得提交资格，`withSamePtr=0`。 | 对应向量 SQ entry 的 `completed` 置位。 | 以完整 `sqPtr` 和 ROB/Uop 身份关联合法 S1/S2、匹配 VF、提交事件和 `completed`。 | 原 8.4.2 的完成行为，单独成点。 |
| 8.5.4 | 已异常的对齐向量 NC 不产生普通标量 NC 请求有效 | 与 8.5.3 相同的已提交向量 NC 异常 owner。 | 该 owner 不产生普通标量 NC 请求有效（`ncReq.valid=0`）。 | 关联向量 owner、`ncState` 和 `ncReq.valid`，不依赖下游 ready。 | 普通向量 NC 写请求能力未在本状态机支持范围内。 |
| 8.5.5 | NC 完成与跨 16B 高片交接命中同一 owner 时读指针只计一次 | 当前读头 A 为跨 16B 标量 NC 异常条目，地址和数据有效，且 `allocated=1`、`committed=1`、`completed=1`、`nc=1`、`hasException=1`。低、高片在同拍进入 DataBuffer，两片 `sqPtr` 均为 A，低片 `sqNeedDeq=0`、高片 `sqNeedDeq=1`；隔离其他读指针推进事件。 | 同一 A 同时满足 NC 完成和高片交接原因时，`readyReadGoVec` 只计一项，`rdataPtrExt` 只前进一格。 | 采 A 的完整指针、`allocated/completed/nc`、两路 DBE fire、两片 `sqPtr/sqNeedDeq` 和 `sqReadCnt`。 | 从原 2.3.1 移入。双片拆分和 `vecValid=0` 本身按第 6 章通用行为验证。 |
| 8.5.6 | 单个已完成 NC 读头使读取指针前进一项 | 仅当前读取位置 `rdataPtrExt(0)` 对应已分配、已完成 NC entry，下一位置不构成同拍连续完成前缀；隔离 DataBuffer 交接、MMIO 和其他读推进事件。 | `readyReadGoVec(0)=1`、`sqReadCnt=1`，下一拍 `rdataPtrExt` 前进一项。 | 采当前完整读取指针及其槽位 `allocated/completed/nc`，确认第二位置条件不成立，再检查 `readyReadGoVec`、`sqReadCnt` 和下一拍指针。 | 从原 2.3.4 的单项场景拆出。物理释放仍由第 2.2 节通用 dequeue 点检查。 |
| 8.5.7 | 两个连续已完成 NC entry 使读取指针前进两项 | `rdataPtrExt(0)` 与 `rdataPtrExt(1)` 指向不同的连续完整 SQ 指针，两个槽位均满足 `allocated && completed && nc`；隔离 DataBuffer 交接、MMIO 和其他读推进事件。 | `readyReadGoVec(0:1)=2'b11`、`sqReadCnt=2`，下一拍 `rdataPtrExt` 前进两项。 | 采两个连续完整读取指针及各自槽位的 `allocated/completed/nc`，确认两项均命中 NC 读取条件，再检查 `readyReadGoVec`、`sqReadCnt` 和下一拍指针。 | 从原 2.3.4 的双项连续前缀场景拆出。物理释放仍由第 2.2 节通用 dequeue 点检查。 |


### 8.6 NC 与 WFI 状态

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 8.6.1 | NC outstanding 尚未完成但 `noPending=1` 时不阻止 WFI 许可 | 存在未结束的普通 NC 请求，NC 生命周期尚未结束，同时 `noPending=1`、`io.wfi.wfiReq=1`。 | 下一拍 `wfiSafe=1`，体现 NC outstanding 本身不清除 `noPending`。 | 关联未完成 NC owner、其 Ack/最终响应尚未完成、`noPending`、`wfiReq` 和下一拍 `wfiSafe`。 | 从原 11.1.4 移入。该许可不代表外部事务已结束或 LSQ 全空。 |


### 8.7 NC Difftest 事件

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 8.7.1 | 主存后备 NC 请求仅在合法握手时产生 Difftest 事件 | 启用 `EnableDifftest`，普通 NC 请求握手且 `memBackTypeMM=1`。 | NC 事件及 payload 对应该请求 owner，不以 valid 单独触发事件。 | `EnableDifftest=1 && ncReq.fire && ncReq.bits.memBackTypeMM`，关联同一请求的地址、数据和 Mask。 | 从原 11.6.3 移入；仅适用于保留该 Difftest 输出的构建。 |

**范围边界**

- StoreQueue 的通用 Store-to-Load 前递见第 4 章。NC entry 可作为通用前递测试的合法输入场景，但该行为按通用前递归类，不重复建立 NC 专属功能点。
- Uncache buffer 接收 NC 请求后继续为 Load 前递属于 Uncache buffer 或跨模块 UT，不属于 StoreQueue 单模块测试点。
- 普通向量 NC 写请求不属于当前标量 `ncState` 的支持范围。只检查本节列出的向量 NC 异常完成行为，不把正常向量 NC 写请求设为成功预期。
- NC-tagged CBO.zero 使用 CBO.zero 专用事务路径，其分段写入归第 9.4 节检查，不计为普通 NC 写请求。


## 9. CMO 与 CBO.zero 管理

依据：原文第 13 节；`StoreQueue.scala:992-1132`；原文记录的修复 commit 为 `7aa145db8f`。

共同条件与说明：CMO 是缓存维护操作；non-zero CBO 走 CMO 请求；CBO.zero 是清零操作。主存后备指 `memBackTypeMM=1`，它与 NC/MMIO 属性并非同一位。§9.4–9.6 以合法的 SQ 输入建立非缓存零写路径（无异常，S2 `mmio=1` 使 `pending` 成立）。S1 `nc=1/0` 分别对应 NC/MMIO 入参。每段传输 8 字节，按响应顺序分为首段、中间段和末段。


### 9.1 非零 CBO 顺序与正常完成

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 9.1.1 | 主存后备的非零 CBO 遇到 SBuffer 非空时，请求先排空 | 无异常主存后备 CBO.clean/flush/inval 到达物理队头，SQ 进入请求阶段，SBuffer 尚未确认排空（`flush.empty=0`、`cboFlushedSb=0`）。 | SQ 输出 `flush.valid=1`。排空确认前 `CM.req.valid=0`。非零 CBO 使用 CMO 通道，`UC.req.valid=0`。 | 采 `deqCanDoCbo`、`mmioState=s_req`、`cboFlushedSb=0`、`flush.empty=0`。 | |
| 9.1.2 | 非零 CBO 采到 SBuffer 排空后，从 CMO 接口发出命令 | 主存后备非零 CBO 已到请求阶段，采到 `flush.empty=1`，WFI 未请求。覆盖此前 SBuffer 已空和经排空变为空。 | 下一拍排空记录 `cboFlushedSb=1`，排空请求结束。`CM.req` 给出对应操作码和块对齐物理地址。 | 采 `deqCanDoCbo`、`mmioState=s_req`、`cboFlushedSb=0`、`flush.empty=1` 和 `io.wfi.wfiReq=0`，按 CBO 操作分仓。 | |
| 9.1.3 | 非零 CBO 正常响应后写回，完成写回后等待提交 | 已发出的非零 CBO 收到正常响应（`CM.resp.fire=1`、`denied=0`、`corrupt=0`）。 | 进入 `s_wb`，输出当前条目的 `WB` 且 `uop.flushPipe=1`。写回握手后进入 `s_wait`，等到 `scommit>0` 才回到 `s_idle`。 | 关联同一 CBO 的 `CM.req.fire`、`CM.resp.fire`、`WB.fire` 和 `scommit`。 | |
| 9.1.4 | 非零 CBO 的请求或写回受背压时保留当前条目 | 分别在 CMO 请求阶段、正常响应后的写回阶段保持对应出口 `valid=1`、`ready=0` 多拍，随后恢复 ready。请求阶段 WFI 未请求。 | 请求受阻时保持操作码和地址，写回受阻时保持 ROB/SQ 身份及 `flushPipe`。各出口在解除背压后仅握手一次。 | 按 `CM.req.valid && !CM.req.ready`、`WB.valid && !WB.ready` 分仓，记录同一非零 CBO 的负载、连续等待和恢复事件。 | |


### 9.2 CMO 错误响应与异常隔离

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 9.2.1 | CMO 仅 Denied 时产生访问错误 | response denied=1、corrupt=0 | uncacheUop 置 SAF，写回后直接回 idle，不等待成功提交路径 | 活动非零 CBO 的 CM.resp.fire，denied=1、corrupt=0 | |
| 9.2.2 | CMO 仅 Corrupt 时产生硬件错误 | response corrupt=1、denied=0 | uncacheUop 置 HWE，写回后直接回 idle | 活动非零 CBO 的 CM.resp.fire，denied=0、corrupt=1 | |
| 9.2.3 | CMO 同时 Denied 与 Corrupt 时优先访问错误 | response denied=1、corrupt=1 | 只按 SAF 检查优先级，不按仅 corrupt 终点判断 | 活动非零 CBO 的 CM.resp.fire，denied=1、corrupt=1 | |
| 9.2.4 | 错误 CMO 后的正常 MMIO 不继承旧异常 | 前一 CMO error 已结束，下一事务为无错 MMIO | 新 owner exceptionVec 重新初始化，不泄漏旧 SAF/HWE | 前一 CBO 错误应答后已完成其 WB.fire，下一独立 MMIO 请求收到无错误 RESP | |
| 9.2.5 | 错误 CMO 后的正常 CMO 不继承旧异常 | 前一 CMO error 已结束，下一事务为无错 CMO | 新 owner exceptionVec 重新初始化，新事务按正常响应处理 | 前一 CBO 错误应答后已完成其 WB.fire，下一独立 CBO 收到无错误 CM.resp.fire | |


### 9.3 主存后备 CBO.zero 完成

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 9.3.1 | 主存后备 CBO.zero 整行写后请求排空，排空确认后才提出专用写回 | T 拍主存后备 CBO.zero 的整行写由 SBuffer 接收（`SB.fire && wline && vecValid`）。覆盖排空确认延后，以及确认后专用写回端口背压再解除。 | T+1 拍提出 `flush.valid`。采到 `flush.empty=1` 前 `io.cboZeroStout.valid=0`。之后输出原条目的专用写回，背压期间保持 ROB/SQ 身份。 | 采整行 `SB.fire`、DataBuffer 记录的完整 `sqPtr` 和该条目的 `memBackTypeMM`，关联后续 `flush.empty`、`io.cboZeroStout.valid/ready`。 | 槽位完成位和 `cboZeroValid` 的更新由 5.4.7 检查。 |


### 9.4 非缓存 CBO.zero 分段零写

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 9.4.1 | 非缓存 CBO.zero 从行首逐段写零，前面的正常响应使地址前进 | 普通 MMIO 请求状态机处理非缓存 CBO.zero。首段或中间段收到正常应答，之前各段正常完成。 | 请求 `nc=0`、`data=0`、`mask=0xff`。物理地址和虚地址从各自行首逐段加 8 字节。正常非末段应答后 `cboZeroOffset` 加一，回到 `s_req` 发下一段。普通 NC 状态机不负责这些零写。 | 交叉入口 `S1.nc=0/1` 和正常响应位置（首段/中间段），按同一条目的 `UC.req.fire` 与非 NC `RESP.fire` 配对。 | |
| 9.4.3 | 非缓存 CBO.zero 收到正常末段响应后只写回一次 | 非缓存 CBO.zero 的前序响应均正常，收到最后一段正常响应（`cboZeroOffset.andR=1`、`denied=0`、`corrupt=0`）。 | 末段请求使用行首加最后一段偏移，数据全零，Mask 为 `0xff`。正常末段应答后进入 `s_wb`，按原条目完成一次无异常 `WB.fire` 后进入 `s_wait`，等待 `scommit`。 | 按 `S1.nc=0/1` 分仓，关联同一条目的末段 `UC.req.fire`、最终非 NC `RESP.fire`、`cboZeroOffset`、`WB.fire` 与 `scommit`。 | |


### 9.5 非缓存 CBO.zero 出错后的写回

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 9.5.1 | 非缓存 CBO.zero 第一次收到错误响应时停止分段写入并报告异常 | 非缓存 CBO.zero 收到本行第一条错误响应，所有已完成的前序段响应正常。覆盖错误出现在首段、中间段和末段。 | 下一拍进入 `s_wb`，该行没有后续零写请求。有 Denied 时写回 Store Access Fault，仅 Corrupt 时写回 hardwareError。写回握手后直接回到 `s_idle`。 | 对同一条目交叉 `S1.nc=0/1`、首次错误段位置与 `(denied, corrupt)=(1,0)/(0,1)/(1,1)`，关联非 NC `RESP.fire` 和随后的 `WB.fire`。 | |


### 9.6 CBO.zero 的 NoPending 与 WFI 观察边界

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 9.6.1 | 非缓存 CBO.zero 正常或异常结束后，观察 WFI 许可保持阻塞 | 同一笔非缓存 CBO.zero 已发送零写请求并完成写回。正常路等 `scommit` 后提出 WFI，异常路写回后可直接提出。期间无普通 MMIO/CMO 响应恢复 `noPending`。 | 记录当前实现中零写请求将 `noPending` 清零，正常末段和错误结束均不恢复该位。WFI 请求的 T+1 及其持续窗口内 `wfiSafe=0`。 | 按 `S1.nc=0/1` 以及正常末段、首次错误位置和错误类型分仓。跟踪首个 `UC.req.fire` 至写回后的 `noPending`、`io.wfi.wfiReq` 和 `io.wfi.wfiSafe`。 | 本项记录现有 RTL 行为，系统对清零完成后的 WFI 预期待确认。 |


## 10. 异常、向量反馈与重定向恢复

依据：原文第 14 节；`StoreQueue.scala:68-145,230-246,516-518,564-588,1363-1417,1471-1533`。

共同条件与说明：StaCfg 是 Store 地址类异常选择集合；ExceptionBuffer 保存最老异常的地址元数据。VLS 指向量 Load/Store 异常。向量反馈的条目提交更新与异常源接收是两个独立接收路径，不能混为一个检查。


### 10.1 异常来源资格

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 10.1.1 | S1 端口 0 的标量异常可参与异常地址选择 | 仅 S1 端口 0 提供有效、非 miss 的标量 Store 异常。`StaCfg` 选出的异常非零，输入和一级寄存后的候选均不被 `ER` 取消。分别覆盖 S1 `updateAddrValid=0` 和 1。 | 两种 `updateAddrValid` 取值均保留异常候选资格。唯一候选经寄存和仲裁后保存其异常地址元数据。 | 采 `S1[0].fire`、`miss=0`、`isvec=0`、`updateAddrValid`、`StaCfg` 异常选择和两个采样窗口的 `ER`。 | S1 地址有效位自身的更新条件见 3.1。 |
| 10.1.2 | S1 端口 1 的标量异常可参与异常地址选择 | 仅 S1 端口 1 提供有效、非 miss 的标量 Store 异常。`StaCfg` 选出的异常非零，输入和一级寄存后的候选均不被 `ER` 取消。分别覆盖 S1 `updateAddrValid=0` 和 1。 | 两种 `updateAddrValid` 取值均保留异常候选资格。唯一候选经寄存和仲裁后保存其异常地址元数据。 | 采 `S1[1].fire`、`miss=0`、`isvec=0`、`updateAddrValid`、`StaCfg` 异常选择和两个采样窗口的 `ER`。 | S1 地址有效位自身的更新条件见 3.1。 |
| 10.1.3 | S2端口0单独产生合法Store异常候选 | 仅S2端口0提供有效且未被 redirect 过滤的请求，StaCfg 选择出的异常非零 | 该源成为 candidate，经过源寄存器与最老仲裁后保存对应异常元数据 | 唯一有效异常源来自 S2[0]，合法 S2 更新、非向量且 hasException=1，StaCfg 异常非零，采样过程不被 ER 取消 | |
| 10.1.4 | S2端口1单独产生合法Store异常候选 | 仅S2端口1提供有效且未被 redirect 过滤的请求，StaCfg 选择出的异常非零 | 该源成为 candidate，经过源寄存器与最老仲裁后保存对应异常元数据 | 唯一有效异常源来自 S2[1]，合法 S2 更新、非向量且 hasException=1，StaCfg 异常非零，采样过程不被 ER 取消 | |
| 10.1.5 | 向量FLUSH端口0单独产生合法Store异常候选 | 仅向量FLUSH端口0提供有效且未被 redirect 过滤的请求，StaCfg 选择出的异常非零 | 该源成为 candidate，经过源寄存器与最老仲裁后保存对应异常元数据 | 唯一有效异常源来自 VF[0].valid 且 feedback(FLUSH)=1，StaCfg 异常非零，采样过程不被 ER 取消 | |
| 10.1.6 | 向量FLUSH端口1单独产生合法Store异常候选 | 仅向量FLUSH端口1提供有效且未被 redirect 过滤的请求，StaCfg 选择出的异常非零 | 该源成为 candidate，经过源寄存器与最老仲裁后保存对应异常元数据 | 唯一有效异常源来自 VF[1].valid 且 feedback(FLUSH)=1，StaCfg 异常非零，采样过程不被 ER 取消 | |
| 10.1.7 | 特殊事务写回端口单独产生合法Store异常候选 | 仅特殊事务写回端口提供有效且未被 redirect 过滤的请求，StaCfg 选择出的异常非零 | 该源成为 candidate，经过源寄存器与最老仲裁后保存对应异常元数据 | 唯一有效异常源来自 WB.fire，StaCfg 异常非零，采样过程不被 ER 取消 | |
| 10.1.8 | 正常特殊事务写回不成为异常候选 | MMIO/CMO 正常成功写回且 StaCfg 选择出的异常为零 | 即使特殊写回 source valid，也不成为有效异常 candidate | WB.fire 且当前 MMIO/CMO 的 StaCfg 异常选择结果为零 | |


### 10.2 异常年龄仲裁与保持

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 10.2.1 | 同拍多个异常源选择 ROB 年龄最老者 | 多个源同拍有效，robIdx 不同且均未被过滤 | 按环形 ROB 年龄选择最老，不按物理端口顺序替代年龄 | 异常仲裁输入同拍至少两路有效，完整 robIdx 不同 | |
| 10.2.2 | 同一 ROB 的多个异常选择 UopIdx 最小者 | 多个源属于同一 robIdx，但 uopIdx 不同 | 选择 uopIdx 较小的异常 | 异常仲裁输入同拍至少两路有效，完整 robIdx 相同且 uopIdx 不同 | |
| 10.2.3 | 完全同身份异常按静态来源顺序确定 | 多个源的 robIdx 与 uopIdx 完全相同 | 相同 robIdx/uopIdx 时按 S1→S2→vector FLUSH→special writeback→held request 顺序优先，同组低索引优先；获选负载不混合 | 异常仲裁输入同拍至少两路有效，完整 robIdx、uopIdx 均相同，来源不同 | |
| 10.2.4 | 相邻拍异常仍保持全局最老记录 | 两拍相邻输入不同年龄异常 | 新老请求共同仲裁，最终保存年龄最老者 | 相邻两拍均有合法异常源事件，完整 ROB 年龄不同，且两次均通过 ER 过滤 | |
| 10.2.5 | 已保持的异常与新源竞争时不丢失最老者 | ExceptionBuffer 已有 held request，本拍又有 candidate | held request 与新源共同比较，最老有效异常保留 | 异常缓冲的 req_valid=1 且旧记录未被 ER 撤销，本拍另有经一级寄存和 ER 过滤的新候选 | |


### 10.3 S1、S2 与调试异常

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 10.3.3 | S2 的断点异常位3有效时进入对应异常源 | 合法 S1 owner 后，S2 满足回填资格（前拍同 lane S1 valid 且 non-miss，本拍 updateAddrValid=1，isvec=0）且 hasException=1，顶层可见 exceptionVec[3]=1，af=0 | 该 S2 source 携带对应异常位进入 ExceptionBuffer 候选，身份与前一拍 S1 一致 | 合法 S2 更新，S2.isvec=0、hasException=1、uop.exceptionVec[3]=1、af=0，异常候选未被 ER 取消 | |
| 10.3.4 | S2 的Store地址非对齐异常位6有效时进入对应异常源 | 合法 S1 owner 后，S2 满足回填资格（前拍同 lane S1 valid 且 non-miss，本拍 updateAddrValid=1，isvec=0）且 hasException=1，顶层可见 exceptionVec[6]=1，af=0 | 该 S2 source 携带对应异常位进入 ExceptionBuffer 候选，身份与前一拍 S1 一致 | 合法 S2 更新，S2.isvec=0、hasException=1、uop.exceptionVec[6]=1、af=0，异常候选未被 ER 取消 | |
| 10.3.5 | S2 的Store页故障位15有效时进入对应异常源 | 合法 S1 owner 后，S2 满足回填资格（前拍同 lane S1 valid 且 non-miss，本拍 updateAddrValid=1，isvec=0）且 hasException=1，顶层可见 exceptionVec[15]=1，af=0 | 该 S2 source 携带对应异常位进入 ExceptionBuffer 候选，身份与前一拍 S1 一致 | 合法 S2 更新，S2.isvec=0、hasException=1、uop.exceptionVec[15]=1、af=0，异常候选未被 ER 取消 | |
| 10.3.6 | S2 的硬件错误位19有效时进入对应异常源 | 合法 S1 owner 后，S2 满足回填资格（前拍同 lane S1 valid 且 non-miss，本拍 updateAddrValid=1，isvec=0）且 hasException=1，顶层可见 exceptionVec[19]=1，af=0 | 该 S2 source 携带对应异常位进入 ExceptionBuffer 候选，身份与前一拍 S1 一致 | 合法 S2 更新，S2.isvec=0、hasException=1、uop.exceptionVec[19]=1、af=0，异常候选未被 ER 取消 | |
| 10.3.7 | S2 的Store客户机页故障位23有效时进入对应异常源 | 合法 S1 owner 后，S2 满足回填资格（前拍同 lane S1 valid 且 non-miss，本拍 updateAddrValid=1，isvec=0）且 hasException=1，顶层可见 exceptionVec[23]=1，af=0 | 该 S2 source 携带对应异常位进入 ExceptionBuffer 候选，身份与前一拍 S1 一致 | 合法 S2 更新，S2.isvec=0、hasException=1、uop.exceptionVec[23]=1、af=0，异常候选未被 ER 取消 | |
| 10.3.8 | S2 的 Af 单独建立 Store Access Fault | 合法 S1 owner 后，S2 满足回填资格且 hasException=1、af=1 | 以独立 af 写入 SAF 位；不依赖顶层不存在的 Re exceptionVec[7] 输入 | 合法 S2 更新 && !S2.isvec && S2.hasException && S2.af，采样过程不被 ER 取消 | |
| 10.3.9 | 仅 DebugMode 触发的标量条目以禁止写入的方式释放 | 可缓存标量 Store 的触发类型为 `DebugMode`。合法 S2 `hasException=1`，S1/S2 的 `StaCfg` 异常位与 S2 `af` 均为 0，之后满足提交和排空资格。 | 该条目以 `vecValid=0` 与 SBuffer 交接，S1/S2 均不形成异常地址候选。 | 关联 S1 `uop.trigger`、S1/S2 的异常位、合法 S2 `hasException/af`、提交和对应缓存侧交接。 | |


### 10.4 向量提交与异常反馈

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 10.4.1 | 匹配的 COMMIT 反馈置向量提交标志 | vector COMMIT 的 robIdx/uopIdx 匹配 allocated live entry | 对应 vecMbCommit 置位，该 COMMIT 不形成异常源 | VF.valid && feedback(COMMIT)，目标条目 allocated，ROB 与 uopIdx 均匹配 | |
| 10.4.2 | 匹配的 FLUSH 反馈分别更新条目和异常候选 | vector FLUSH 匹配 live entry，携带合法 StaCfg exception | matching entry 可置 vecMbCommit，同时反馈负载独立进入异常源 | VF.valid && feedback(FLUSH)，目标条目为匹配的在队事务，StaCfg 异常非零 | |
| 10.4.3 | ROB 身份不匹配的反馈不提交当前条目 | feedback robIdx 与当前 live entry 不同 | 不置当前 entry 的 vecMbCommit；若为自身合法异常 FLUSH，其异常候选资格另判 | 有效 VF 与目标活动条目的完整 ROB 不同，记录其余身份字段 | |
| 10.4.4 | Uop 身份不匹配的反馈不提交当前条目 | feedback robIdx 相同但 uopIdx 不同 | 不置当前 entry 的 vecMbCommit；不将 entry 不匹配等同于异常源必被拒绝 | 有效 VF 与目标活动条目的完整 ROB 相同且 uopIdx 不同 | |
| 10.4.7 | 收到同微操作的向量跨页匹配信息时，当前读头建立向量提交标志 | 首个读取位置是已分配的向量跨页条目。对应的 MAB 接口输入 `io.maControl.toStoreQueue.withSamePtr=1`，本拍没有匹配的向量 COMMIT/FLUSH 反馈。 | 下一拍 `vecMbCommit(rdataPtrExt(0).value)` 对应 T 拍槽位的值置 1。其他槽位各自按自身更新事件处理。 | T 拍采 `withSamePtr`、`rdataPtrExt(0)`、目标 `allocated/isVec` 和各路向量反馈，记录 T 拍目标的 `vecMbCommit=0`。 | `withSamePtr` 的匹配判定由 MAB 提供。 |


### 10.5 向量异常标志生命周期

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 10.5.1 | 非最后异常 Flow 排空时建立向量异常标志 | 尚无 vecExceptionFlag，非最后 vector exception flow 满足 enq.fire&&sqNeedDeq，且本拍未同时结束该指令 | vecExceptionFlag 记录对应 ROB，后续同指令 flow 不形成真实写 | vecExceptionFlag.valid=0，匹配 DBE.fire && sqNeedDeq 的向量异常流不是末片，且 vecCommitLastFlow=0 | |
| 10.5.2 | 同 ROB 最后 Flow 无新增异常也能清除标志 | vecExceptionFlag 有效，同 ROB vecLastFlow 满足 enq.fire&&sqNeedDeq，最后 flow 自身无异常 | 清 vecExceptionFlag，不要求最后 flow 再带异常 | vecExceptionFlag.valid=1，DBE.fire && sqNeedDeq 对应同 ROB 末片，该槽 hasException=0 | |
| 10.5.3 | 同 ROB 最后 Flow 带异常排空后清除标志 | vecExceptionFlag 有效，同 ROB vecLastFlow 带异常并完成有效排空 | 清除该指令的异常标志，不将旧标志泄漏给后续指令 | vecExceptionFlag.valid=1，DBE.fire && sqNeedDeq 对应同 ROB 末片，该槽 hasException=1 | |


### 10.6 双路向量末尾判定

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 10.6.1 | 双路同ROB且第二路LastFlow为0时判定结束状态 | 两路 DataBuffer enq 均 fire，robIdx 相等，lane1 vecLastFlow=0 | vecCommitLastFlow=0，按第二路是否最后 Flow 判定，不仅看 lane0 | 两路 DBE.fire 同拍为 1，完整 ROB 相同，vecCommitHasExceptionLastFlow(1)=0 | |
| 10.6.2 | 双路同ROB且第二路LastFlow为1时判定结束状态 | 两路 DataBuffer enq 均 fire，robIdx 相等，lane1 vecLastFlow=1 | vecCommitLastFlow=1，按第二路是否最后 Flow 判定，不仅看 lane0 | 两路 DBE.fire 同拍为 1，完整 ROB 相同，vecCommitHasExceptionLastFlow(1)=1 | |
| 10.6.3 | 双路属于不同 ROB，第二路无有效向量异常时判定已到末尾 | 两个 DataBuffer 入队口均握手、完整 ROB 指针不同，第二路 `vecCommitHasExceptionValid=0`。 | 本拍 `vecCommitLastFlow=1`。 | 采两路 `DBE.fire`、对应条目的完整 ROB 指针和第二路 `vecCommitHasExceptionValid`、`vecCommitHasExceptionLastFlow`。第二路 `LastFlow` 分别取 0 和 1。 | 有效向量异常条件为第二路条目 `isVec && hasException && DBE.fire && sqNeedDeq`。 |
| 10.6.4 | 双路属于不同 ROB，第二路非末 Flow 时判定尚未结束 | 两个 DataBuffer 入队口均握手、完整 ROB 指针不同，第二路为有效的向量异常结束记录且 `vecLastFlow=0`。 | 本拍 `vecCommitLastFlow=0`。 | 采两路 `DBE.fire`、对应条目的完整 ROB 指针和第二路 `vecCommitHasExceptionValid`、`vecCommitHasExceptionLastFlow`。 | 有效向量异常条件为第二路条目 `isVec && hasException && DBE.fire && sqNeedDeq`。 |
| 10.6.5 | 双路属于不同 ROB，第二路是末 Flow 时判定已到末尾 | 两个 DataBuffer 入队口均握手、完整 ROB 指针不同，第二路为有效的向量异常结束记录且 `vecLastFlow=1`。 | 本拍 `vecCommitLastFlow=1`。 | 采两路 `DBE.fire`、对应条目的完整 ROB 指针和第二路 `vecCommitHasExceptionValid`、`vecCommitHasExceptionLastFlow`。 | 有效向量异常条件为第二路条目 `isVec && hasException && DBE.fire && sqNeedDeq`。 |
| 10.6.6 | 只有首路排空且LastFlow为0时判定结束状态 | lane0 enq.fire=1、lane1 enq.fire=0，lane0 vecLastFlow=0 | vecCommitLastFlow=0，只由实际 fire 的 lane0 判定 | DBE.fire=(1,0)，lane0 的 LastFlow=0 | |
| 10.6.7 | 只有首路排空且LastFlow为1时判定结束状态 | lane0 enq.fire=1、lane1 enq.fire=0，lane0 vecLastFlow=1 | vecCommitLastFlow=1，只由实际 fire 的 lane0 判定 | DBE.fire=(1,0)，lane0 的 LastFlow=1 | |


### 10.7 向量异常与 Redirect 过滤

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 10.7.3 | 向量异常标志有效时，Redirect 取消严格更年轻的未提交条目 | 已建立 `vecExceptionFlag.valid=1`，`BR.valid=1`。目标是已分配、未提交条目，其完整 ROB 指针在环形顺序上大于 `BR.bits.robIdx`。 | `needCancel=1`，下一拍清除目标槽位的 `allocated` 和 `completed`。普通 Redirect 计数见 2.4.1。 | 采 `vecExceptionFlag.valid`、`BR.valid`、目标 `allocated/committed` 和完整 ROB 指针比较 `isAfter`。 | |
| 10.7.6 | 异常 Redirect 清除旧异常地址记录，分支 Redirect 保留同 ROB 向量片段 | 向量异常标志有效，已有异常地址记录，同 ROB 还存在已分配且未提交的待排空片段。T 拍 `ER` 命中旧异常记录，同时 `BR` 指向该 ROB、使用 `flushAfter`。 | 旧异常记录退出仲裁。无其他候选时，下一拍异常缓冲的 `req_valid=0`。同 ROB 待排空片段的 `needCancel=0`，可继续交接。 | 同拍采 `io.brqRedirect`、`io.exceptionRedirect` 的 valid、完整 ROB 指针和 level，关联 `vecExceptionFlag.valid`、旧记录 `req_valid`、在队条目 `allocated/committed` 以及更新前后的状态。 |  |
| 10.7.7 | 异常候选在输入拍或寄存后命中异常 Redirect 时不参与仲裁 | 向一个异常输入端口提供合法且可识别的候选。分仓一为 T 拍输入时 `ER` 命中，分仓二为 T 拍通过并在 T+1 拍命中 `ER`。隔离其他异常候选。 | T 拍命中时不成为有效寄存候选。T+1 拍命中时寄存候选被挡在仲裁外。未命中 ER 的旧记录继续保留。若原先无记录，`req_valid` 保持 0。 | 采对应 `exceptionBuffer.io.storeAddrIn`、`ER` 及完整 ROB 指针，按命中 T/T+1 分仓，关联 `s1_valid`、`s2_valid` 和 `req_valid`。 | |


### 10.9 Redirect 与外部事务排空

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 10.9.1 | Redirect 取消较年轻的投机条目时，已发出的 MMIO 继续处理 | 原 MMIO 已完成非 NC `UC.req.fire`，正在等待响应或其后续事件。此时 `BR` 命中较年轻且未提交的在队条目，原请求条目在取消范围外。 | 年轻条目失效。原条目按非 NC 响应进入写回，合法写回握手后按自身结果退出或等待提交。 | 关联原条目的非 NC `UC.req.fire`、`BR.valid` 和年轻槽位的 `needCancel`，随后采原事务对应的响应或写回。 | |
| 10.9.2 | Redirect 取消较年轻的投机条目时，已发出的非零 CBO 继续处理 | 原非零 CBO 已完成 `CM.req.fire`，正在等待响应或其后续事件。此时 `BR` 命中较年轻且未提交的在队条目，原请求条目在取消范围外。 | 年轻条目失效。原条目按 `CM.resp.fire` 进入写回，合法写回握手后按自身结果退出或等待提交。 | 关联原条目 `CM.req.fire`、`BR.valid` 和年轻槽位的 `needCancel`，随后采原事务对应的响应或写回。 | |
| 10.9.3 | Redirect 取消较年轻的投机条目时，已发出的 NC 继续处理 | 原 NC 已完成 `UC.req.fire && UC.req.bits.nc`，正在等待响应或其后续事件。此时 `BR` 命中较年轻且未提交的在队条目，原请求条目在取消范围外。 | 年轻条目失效。原条目继续等待自身的 Ack 或最终响应，按当前模式完成。 | 关联原条目 `UC.req.fire && UC.req.bits.nc`、`BR.valid` 和年轻槽位的 `needCancel`，随后采原事务对应的响应或写回。 | |


## 11. WFI、状态输出与观测

依据：原文第 15 节；`StoreQueue.scala:1045-1068,1419-1460,1540-1580` 及原文记录的生成 RTL。

共同条件与说明：WFI 是等待中断请求；wfiSafe 由 noPending 许可产生，不能解释为整个 LSQ 已空。性能与 Difftest 信号受构建条件限制。


### 11.1 WFI 安全许可

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 11.1.1 | 无 Pending 时 WFI 在下一拍获得许可 | noPending=1 且 wfiReq=1 | T+1 wfiSafe=1，仅表示该许可条件成立 | noPending && io.wfi.wfiReq | |
| 11.1.2 | MMIO Pending 未结束时 WFI 不获许可 | MMIO 已发请求且 noPending=0，wfiReq=1 | T+1 wfiSafe=0，直到 noPending 被对应合法事件恢复 | MMIO 事务已有 UC.req.fire，且本拍 !noPending && io.wfi.wfiReq | |
| 11.1.3 | CMO Pending 未结束时 WFI 不获许可 | CMO 已发请求且 noPending=0，wfiReq=1 | T+1 wfiSafe=0，不能因普通 SQ 空标志提前许可 | CMO 事务已有 CM.req.fire，且本拍 !noPending && io.wfi.wfiReq | |


### 11.2 状态输出拍间关联

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 11.2.2 | 队列空标志在头尾完整指针变为相等或不等后的下一拍更新 | 运行中以首次合法入队和最后一项物理释放，分别构造完整头尾指针从相等变为不等、从不等变为相等。 | T+1 的 `sqEmpty` 等于 T 拍完整头尾指针的相等结果。 | 采 `enqPtrExt(0)` 与 `deqPtrExt(0)` 的 `value/flag`，覆盖两个方向的变化与次拍输出。 | |
| 11.2.4 | 出队侧向量标志反映当前物理队头类型 | 当前物理队头已分配，分别排列标量后接向量、向量后接标量，依次释放前一项。 | 在前后两个队头有效的拍次，`sqDeqIsVec` 分别等于当前 `deqPtr` 指向槽位的 `isVec`。 | 采 `deqPtrExt(0)`、当前槽位 `allocated/isVec` 及 `sqDeqIsVec`，覆盖队头类型双向切换。 | `sqDeq` 报告上一拍的物理释放量，见 2.2。 |


### 11.3 占用量性能分桶

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 11.3.1 | 占用低于四分之一时命中第一桶 | perfValidCount < StoreQueueSize/4 | 对应 stq_1_4_valid 源条件为真，生成 perf 输出按 T+2 对齐 | perfValidCount < StoreQueueSize/4 | |
| 11.3.2 | 占用大于四分之一且不超过二分之一时命中第二桶 | StoreQueueSize/4 < perfValidCount <= StoreQueueSize/2 | stq_2_4_valid 在源条件 T+2 对应，不把恰等于四分之一纳入 | perfValidCount > StoreQueueSize/4 且 ≤ StoreQueueSize/2 | |
| 11.3.3 | 占用大于二分之一且不超过四分之三时命中第三桶 | StoreQueueSize/2 < perfValidCount <= StoreQueueSize*3/4 | stq_3_4_valid 在 T+2 对应 | perfValidCount > StoreQueueSize/2 且 ≤ StoreQueueSize×3/4 | |
| 11.3.4 | 占用大于四分之三时命中第四桶 | perfValidCount > StoreQueueSize*3/4 | stq_4_4_valid 在 T+2 对应 | perfValidCount > StoreQueueSize×3/4 | |
| 11.3.5 | 五十六项配置的占用十四时保留分桶空洞 | StoreQueueSize=56，perfValidCount=14 | 四个 occupancy bucket 均不命中；记录当前比较式边界，不将其误判为第二桶 | StoreQueueSize=56 且 perfValidCount=14 | |


### 11.4 MMIO 性能事件

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 11.4.1 | MMIO 非空闲活动产生对应性能事件 | mmioState 非 idle | perf[0] 在源条件 T+2 对应活动事件 | mmioState!=s_idle | |
| 11.4.2 | MMIO 请求握手产生对应性能事件 | mmioDoReq 成立 | perf[1] 在源事件 T+2 对应请求 | mmioDoReq=1，对应 UC.req.fire && !UC.req.bits.nc | |
| 11.4.3 | MMIO 写回握手产生成功性能事件 | 合法 mmioStout/vecmmioStout fire，按实际支持端口 | perf[2] 在源事件 T+2 对应写回成功 | 采已实现的标量或向量 MMIO 写回 valid && ready。当前生成件使用标量写回 | |
| 11.4.4 | MMIO 写回背压产生阻塞性能事件 | 有效写回 valid 为一且 ready 为零 | perf[3] 在源事件 T+2 对应写回阻塞 | 采有效写回通道 WB.valid && !WB.ready | |


### 11.5 调试构建专属计数

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 11.5.1 | Perf 构建逐拍累计在队区间长度 | 使用生成该 `XSPerfAccumulate` 的调试构建，使对应完整指针间的距离在运行中变化。 | `validEntryCnt` 的每拍累加量取该拍完整指针距离。 | 采 `distanceBetween(enqPtrExt(0), deqPtrExt(0))`，将有效观察窗口的逐拍距离求和后核对相应计数器增量。 | |
| 11.5.2 | Perf 构建逐拍累计已提交但未回收区间长度 | 使用生成该 `XSPerfAccumulate` 的调试构建，使对应完整指针间的距离在运行中变化。 | `cmtEntryCnt` 的每拍累加量取该拍完整指针距离。 | 采 `distanceBetween(cmtPtrExt(0), deqPtrExt(0))`，将有效观察窗口的逐拍距离求和后核对相应计数器增量。 | |
| 11.5.3 | Perf 构建逐拍累计未提交区间长度 | 使用生成该 `XSPerfAccumulate` 的调试构建，使对应完整指针间的距离在运行中变化。 | `nCmtEntryCnt` 的每拍累加量取该拍完整指针距离。 | 采 `distanceBetween(enqPtrExt(0), cmtPtrExt(0))`，将有效观察窗口的逐拍距离求和后核对相应计数器增量。 | |
| 11.5.4 | Perf调试构建统计原始虚实地址匹配失败 | enablePerfPrint 构建，改变 vpmaskNotEqual，包括有、无有效 query 的采样周期 | vaddr_match_failed 累计 vpmaskNotEqual 源事件，不额外假定已由 query.valid 限定；标准 RTL 未生成该计数器时不计 closure | 构建使能 enablePerfPrint，采 vpmaskNotEqual，按前一拍同通道 F.valid=0/1 分开采样 | |
| 11.5.5 | Perf调试构建只对有效查询统计真实匹配失败 | enablePerfPrint 构建，有效 query 的 T+1 满足 vpmaskNotEqual，故 vaddrMatchFailed=1 | vaddr_match_really_failed 累计 vaddrMatchFailed，而非所有原始不一致周期；遵守前一拍 query.valid 限定，不计标准 RTL closure | 构建使能 enablePerfPrint，前一拍同通道 F.valid=1 且本拍 vpmaskNotEqual=1 | |


### 11.6 SQ 生成的 Difftest 事件

| 三级编号 | 具体测试点 | condition | checkpoint | 功能覆盖率建模需检测的信号组合 | 备注 |
|---|---|---|---|---|---|
| 11.6.1 | 完整Difftest构建中普通Store事件关联正确Owner | 启用 EnableDifftest 且保留相关事件的 SQ 构建，普通 Store 合法进入 DataBuffer | pmaStore 与 diffInfo.uop/start/offset 关联实际 DataBuffer owner；不声称 standalone PIN 可见 | EnableDifftest=1，标量条目对应 DBE.fire，记录该条目和本次交接通道 | |
| 11.6.2 | 完整Difftest构建中向量Store事件关联正确Flow | 启用 EnableDifftest 且保留相关事件的 SQ 构建，向量 flow 合法进入 DataBuffer | pmaStore 及向量 start/offset、uop 对应当前 flow | EnableDifftest=1，向量片段对应 DBE.fire，记录片段和本次交接通道 | |
| 11.6.3 | 主存后备MMIO请求仅在合法握手时产生Difftest事件 | EnableDifftest=1，mmioReq.fire 且 memBackTypeMM=1 | ncStore 事件来自该 MMIO owner，不混用并行 NC payload | EnableDifftest=1 && mmioReq.fire && mmioReq.bits.memBackTypeMM | |
| 11.6.4 | CBO.inval 写回握手时产生 Difftest 失效事件 | 启用 `EnableDifftest`，主存后备 CBO.inval 通过 `WB.fire` 完成写回。 | 事件的 `valid` 与触发握手一致，`addr` 取该事务锁存的块地址（`cboMmioPAddr`），`coreid` 取 `io.hartId`。 | 采 `WB.fire && deqCanDoCbo` 和物理队头的 `fuOpType`。用写回和队头历史核对触发事务。 |  |


## 12. 接口与配置适用范围

- 向量 MMIO 写回端口的 `valid` 固定为 0。StoreUnit 报回的向量 MMIO 异常按 5.3.4 检查。对齐的向量 NC 异常完成行为见 8.5.3–8.5.4。
- 非对齐 Store 对 Load 前递的阻塞见 4.3.2。
- 向量异常处理要求 `EnsbufferWidth=2`，由 Scala 构建时检查。
- MAB 取消状态、Uncache/MemBlock 的 NC 错误上报、上一级的 Redirect 改写和路由，按信号生产模块的验证范围处理。
- SQ 单模块的合法激励须建立请求、响应、数据或反馈的事务归属。在途模式切换、错误 Ack `mid`、已取消事务的迟到输入由接口协议检查处理。

本章为适用范围说明。


## 附录：整理与独立复核记录

| 日期 | 检查者 | 范围 | 结果 |
|---|---|---|---|
| 2026-11-26 | 主 agent 静态结构检查 | 原版拆解的层级结构、覆盖条件、预期检查与文档链接 | 历史记录：通过，共 330 个末级场景；不代表本轮整理后的数量 |
| 2026-11-26 | subagent：storequeue_coverage_review，第一轮 | 逐项核对条件、检查项、组合、时序及语义覆盖 | 未通过：发现向量末尾组合遗漏、错误 beat 条件不明确、MAB 回收时序缺失及异常回填描述不具体；已修订 |
| 2026-11-26 | subagent：storequeue_readability_review，第一轮 | 层级、末级拆分粒度、术语和检查项可判定性 | 未通过：要求拆开就绪指针恢复分支、区分匹配失败计数器、明确 MAB 清理、异常优先级、异常位名称及标量数据格式；已修订 |
| 2026-11-26 | subagent：storequeue_coverage_review，第二轮 | 原版拆解的测试点语义 | 历史记录：通过，前轮问题均关闭，原版 330 个末级场景的层级编号无重复 |
| 2026-11-26 | subagent：storequeue_readability_review，第二轮 | 原版拆解粒度、字段、具体条件与检查内容 | 历史记录：通过，前轮问题均关闭；原版 330 个末级场景的字段齐全 |
| 2026-12-14 | subagent：review_storequeue_nc_testpoints_retry | NC 专项归属、condition 唯一性、checkpoint 单一性及源码行为 | 通过；建议将原 8.5.6 的单项和双项连续前缀拆开，已修订为 8.5.6 与 8.5.7 |
| 2026-12-14 | 主 agent 静态结构检查 | 本轮编号、数量及文档格式 | 通过，共 250 个末级测试点，编号唯一；第 8 章 35 项；`git diff --check` 通过 |

本文只记录测试目标，不代表已新增 testcase、执行 VCS 仿真或命中功能覆盖率。原文记录的历史 review 与动态结果均不等同本次已经重新验证。
