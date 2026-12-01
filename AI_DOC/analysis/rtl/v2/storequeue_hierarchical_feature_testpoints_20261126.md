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
| 本文定位 | 对指定原文重新分类、拆解和解释；保留原始编号及其观察层级、分类，不替换原文 |

**阅读方式**

一级是特性，二级是功能小类，二级下表格的每一行是具体的第三级测试点。
第三级直接给出场景，不再增加第四级；`condition` 写产生条件，`checkpoint` 写检查内容和判定标准。
原始编号列允许重复，表示原文的一条复合测试点拆成了多个具体场景，而不是多个新原始编号。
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

观察层级：PIN 为 StoreQueue 顶层可见；BIND 需要内部信号；RM 需要检查器事务跟踪；
FULL 需要完整 MemBlock/相关模块；SOURCE 受源码或特殊构建条件限制。
分类沿用正向、正向异常、修复回归、协议非法、未支持和源码观察边界。
BIND/RM/FULL/SOURCE 场景不能宣称只在 standalone 顶层端口已经完成覆盖。

**统一采样约束**

1. 正常输入必须属于当前 live owner；同 slot 不同 generation 的迟到事件由 driver/monitor/RM 检查，不假定所有 RTL 接收方均自动过滤。
2. storeAddrInRe 必须关联前一拍同 lane、合法 non-miss S1；无 update 资格时不消费无关负载。
3. 前递慢速 mask/data 和三类 invalid 对应前一拍 query；fast 信号能否观察按实际构建决定。
4. stAddrReadyVec/stDataReadyVec 是源 bitmap 的 T+1；ready pointer 按寄存器本身时刻观察。
5. sqDeq、sqEmpty、force_write 对应各自源条件 T+1；原文标准生成 RTL 的 perf[0..7] 对应源事件 T+2。
6. ExceptionBuffer 先过源寄存器再参与保持与最老仲裁；exceptionAddr 无独立 valid，只在已知异常生命周期中检查完整元数据。
7. 双 lane 顺序为 (lane0,lane1)，允许前缀 (0,0)、(1,0)、(1,1)；(0,1) 属于协议非法。
8. 复位后只比较具有复位定义的控制状态；uop、RAM、异常地址及无 valid 限定的提交身份负载不强制为零。
9. 事务范围内的 uncacheOutstanding 保持稳定；cache_error_enable 在目标错误事件前稳定并考虑 MemBlock 内 CSR 两拍延迟。

**特性索引**

| 一级编号 | 特性 | 最终测试点数量 |
|---|---|---:|
| 1 | 入队与资源管理 | 32 |
| 2 | 指针与就绪前沿管理 | 35 |
| 3 | 地址、数据与 Mask 回填 | 25 |
| 4 | Store-to-Load 数据前递 | 17 |
| 5 | 提交、缓存写出与完成回收 | 28 |
| 6 | 非对齐、跨边界与重放处理 | 15 |
| 7 | MMIO 事务管理 | 9 |
| 8 | NC 事务管理 | 28 |
| 9 | CMO 与 CBO.zero 管理 | 53 |
| 10 | 异常、向量反馈与重定向恢复 | 56 |
| 11 | WFI、状态输出与观测 | 26 |
| 12 | 支持范围与协议排除 | 6 |

原文共 139 个编号，本文拆解为 330 个最终测试点。后附原始编号到新编号的完整映射。


## 1. 入队与资源管理

依据：原文第 5 节；`StoreQueue.scala:255-423,1540-1562`，`LSQWrapper.scala:172-185`。

共同条件与说明：正常入队统一满足 SQ、LQ 均允许接收、请求未被 redirect 取消、区间合法且互不重叠。入队阈值 `E=StoreQueueSize-LSQStEnqWidth`；入队占用量为指针距离 `validCount`。强制写出使用已分配条目数 `A=PopCount(allocated)`，高低水位记为 `U=ForceWriteUpper`、`L=ForceWriteLower`，两种占用量不混用。


### 1.1 复位

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 1.1.1 | 复位后所有条目处于未分配状态 | 完成复位且不发送入队请求 | 所有 `allocated=0`，不存在有效条目 | SQ-RST-01 | 正向 | `PIN+BIND` |
| 1.1.2 | 复位后条目生命周期控制位恢复初值 | 完成复位且不发送回填或反馈 | 具有复位定义的 `completed/addrvalid/datavalid/committed/pending` 等状态恢复初值 | SQ-RST-01 | 正向 | `PIN+BIND` |
| 1.1.3 | 复位后六类队列指针恢复定义的初值 | 完成复位且无推进事件 | 入队、提交、读取、出队、地址就绪、数据就绪指针恢复初值，多 lane 指针保留定义的初始偏移 | SQ-RST-01 | 正向 | `PIN+BIND` |
| 1.1.4 | 复位后 MMIO 状态机为空闲 | 完成复位且不注入 MMIO | `mmioState=s_idle` | SQ-RST-01 | 正向 | `PIN+BIND` |
| 1.1.5 | 复位后 NC 状态机为空闲 | 完成复位且不注入 NC | `ncState=nc_idle` | SQ-RST-01 | 正向 | `PIN+BIND` |
| 1.1.6 | 复位后特殊事务和向量异常控制无活动标记 | 完成复位且无新事务 | `noPending=1`、`vecExceptionFlag.valid=0`，CBO 控制状态无活动 owner | SQ-RST-01 | 正向 | `PIN+BIND` |
| 1.1.7 | 复位后队列空标志延迟一拍输出 | 复位后头尾完整指针相等且保持无请求 | `sqEmpty` 在空条件的 T+1 为 1 | SQ-RST-01 | 正向 | `PIN+BIND` |
| 1.1.8 | 未初始化负载不被当作有效事务消费 | 复位后观察未分配条目的 uop、地址、data、mask、`exceptionAddr` | 不要求无 valid 限定的负载为零；monitor 检查其未被作为有效事务消费 | SQ-RST-02 | 源码观察边界 | `RM+BIND` |


### 1.2 入队管理

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 1.2.1 | 单路标量 Store 分配一个条目 | 单路标量请求有效且 `numLsElem=1` | 分配一个 live entry，保存 uop，设置 `allocated=1` 并初始化本代控制位 | SQ-ENQ-01 | 正向 | `FULL+BIND` |
| 1.2.2 | 同拍多路标量 Store 各占一个条目 | 多路标量请求同拍有效，各路 `numLsElem=1` | 区间不重叠，返回指针按前序分配数量偏移 | SQ-ENQ-02 | 正向 | `FULL+BIND` |
| 1.2.3 | 同拍多路向量 Store 按各自 Flow 数分配 | 多路向量请求同拍有效，各路 Flow 数合法 | 每路占用对应长度的连续区间，后续起点包含前序实际分配量 | SQ-ENQ-02 | 正向 | `FULL+BIND` |
| 1.2.4 | 标量与向量混合入队按实际 Flow 数分配 | 同拍同时出现标量和向量请求 | 标量占一项，向量占对应 Flow 数，各路返回指针与累计分配量一致 | SQ-ENQ-02 | 正向 | `FULL+BIND` |
| 1.2.5 | 最后一个向量 Uop 仅标记区间最后 Flow | 向量 `numLsElem>1` 且 `lastUop=1` | 分配多个条目，仅区间最后条目 `vecLastFlow=1` | SQ-ENQ-03 | 正向 | `BIND` |
| 1.2.6 | 非最后向量 Uop 不标记最后 Flow | 向量 `numLsElem>1` 且 `lastUop=0` | 分配多个条目，该区间各条目 `vecLastFlow=0` | SQ-ENQ-03 | 正向 | `BIND` |
| 1.2.7 | 分配区间跨越队列末端时正确环回 | 入队区间跨过最后物理 slot | 队列末端和起始段均正确分配，上界指针 value 环回且 flag 翻转 | SQ-ENQ-04 | 正向 | `FULL+BIND` |
| 1.2.8 | 不分配 SQ 的 Lane 不增加后续分配偏移 | 完整 LSQ 中构造稀疏 `needAlloc`，其后仍有需分配的请求 | `io.enq.resp` 只累计需分配 Lane 的 Flow 数，不受其他 Lane 的负载扰动 | SQ-ENQ-05 | 正向 | `FULL` |


### 1.3 容量管理

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 1.3.1 | 入队占用量小于等于阈值时允许入队 | `validCount<=E`，包含等于阈值的边界 | `allowEnqueue=1`、`enq.canAccept=1`、`sqFull=0` | SQ-ENQ-06 | 正向 | `PIN+FULL+SOURCE` |
| 1.3.2 | 入队占用量大于阈值时通知上游停止入队 | `validCount>E`，包含 `E+1` | `allowEnqueue=0`、`enq.canAccept=0`、`sqFull=1`；这是上游发送约束，不是内部自动丢弃门控 | SQ-ENQ-06 | 正向 | `PIN+FULL+SOURCE` |
| 1.3.3 | 达到高水位时开启强制写出 | `A>=U` | T+1 的 `force_write=1` | SQ-ENQ-07 | 正向 | `PIN+BIND` |
| 1.3.4 | 高低水位之间已开启的强制写出保持开启 | 当前 `force_write=1` 且 `L<=A<U` | T+1 继续保持 `force_write=1` | SQ-ENQ-07 | 正向 | `PIN+BIND` |
| 1.3.5 | 高低水位之间未开启的强制写出保持关闭 | 当前 `force_write=0` 且 `L<=A<U` | T+1 继续保持 `force_write=0` | SQ-ENQ-07 | 正向 | `PIN+BIND` |
| 1.3.6 | 低于低水位时关闭强制写出 | `A<L` | T+1 的 `force_write=0`；不将其与 `sqFull` 等同 | SQ-ENQ-07 | 正向 | `PIN+BIND` |


### 1.4 条目初始化与复用

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 1.4.1 | 重用物理条目时初始化本代生命周期 | 旧条目已释放，本代合法请求再次分配该 slot | `allocated=1`、`waitStoreS2=1`；完成、地址/数据有效、提交、pending、NC/MMIO、非对齐、向量提交、异常及 prefetch 控制位清零 | SQ-ENQ-01 | 正向 | `FULL+BIND` |
| 1.4.2 | 旧内存属性不决定复用条目的本代行为 | 新条目已分配但尚未完成本代 S2，slot 保留旧 `memBackTypeMM` | 不要求分配时清零该字段；只在本代合法 S2 和有效条件建立后消费 | SQ-ENQ-10 | 正向 | `BIND+RM` |
| 1.4.3 | 旧 RAM 负载不被复用条目提前消费 | 新条目地址、数据或 mask 尚未回填，RAM 中仍有旧负载 | 旧内容不构成本代有效事务，消费以本代写入和有效状态为依据 | SQ-ENQ-10 | 正向 | `BIND+RM` |
| 1.4.4 | 上一代迟到地址回填被检查器判为非法 | 条目取消或复用后收到旧代次地址事务 | monitor/RM 按 generation 报错，不计正常回填覆盖 | SQ-ENQ-09 | 协议非法 | `RM` |
| 1.4.5 | 上一代迟到数据回填被检查器判为非法 | 条目取消或复用后收到旧代次数据事务 | monitor/RM 报错，不将旧数据作为本代合法回填，不预设 RTL 自动隔离 | SQ-ENQ-09 | 协议非法 | `RM` |
| 1.4.6 | 上一代迟到 Mask 回填被检查器判为非法 | 条目取消或复用后收到旧代次 Mask 事务 | monitor/RM 报错，不将旧 Mask 计入本代事务 | SQ-ENQ-09 | 协议非法 | `RM` |
| 1.4.7 | 上一代迟到向量反馈被检查器判为非法 | 条目取消或复用后收到旧代次 feedback | monitor/RM 报错，不将其作为本代提交反馈 | SQ-ENQ-09 | 协议非法 | `RM` |


### 1.5 入队协议约束

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 1.5.1 | 两路分配区间重叠时报告协议错误 | 两个有效且未取消的请求声明重叠区间 | driver/RM 报区间冲突，不计正常覆盖，不预设硬件自动检测全部重叠 | SQ-ENQ-08 | 协议非法 | `FULL+RM` |
| 1.5.2 | 请求索引与预期分配起点不一致时报告错误 | 有效且未取消请求的 `sqIdx.value` 与尾指针加前序分配量不一致 | 对应 `XSError` 或 driver/RM 报分配身份错误 | SQ-ENQ-08 | 协议非法 | `FULL+RM` |
| 1.5.3 | SQ 禁止接收时仍发送请求则报告错误 | `enq.canAccept=0`，仍发送有效且未取消的入队请求 | 命中接收合同检查；不以硬件是否写入条目判为成功 | SQ-ENQ-08 | 协议非法 | `FULL+RM` |


## 2. 指针与就绪前沿管理

依据：原文第 6 节；`StoreQueue.scala:279-360,426-496,1133-1184,1493-1557`。

共同条件与说明：所有指针比较均包含 flag 和 value。连续前缀是从当前头部开始、直到第一个不满足条件条目之前的连续区间；后续就绪条目不能跨过中间缺口。


### 2.1 生命周期指针推进

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 2.1.1 | 入队事件推进分配尾指针 | 仅构造合法 enqueue，无其他指针推进原因 | `enqPtrExt` 按分配量推进，其余指针不因该事件同步推进 | SQ-PTR-01 | 正向 | `BIND+PIN` |
| 2.1.2 | 提交事件推进提交指针 | 构造合法 commit，隔离其他推进原因 | `cmtPtrExt` 按连续提交数推进，不将提交等同物理释放 | SQ-PTR-01 | 正向 | `BIND+PIN` |
| 2.1.3 | 读取完成事件推进读取指针 | 构造合法 read-complete，隔离其他推进原因 | `rdataPtrExt` 按对应读取完成数推进，允许暂时领先物理出队指针 | SQ-PTR-01 | 正向 | `BIND+PIN` |
| 2.1.4 | 物理释放事件推进出队指针 | 队头存在连续已完成条目 | `deqPtrExt` 按释放数推进，不以入队或提交数量替代 | SQ-PTR-01 | 正向 | `BIND+PIN` |
| 2.1.5 | 分配尾指针越过最后 Slot 时翻转代次 | enqueue 使 `enqPtrExt` 穿越队列末端 | value 环回且 flag 翻转，前后代次不混淆 | SQ-PTR-02 | 正向 | `BIND+PIN` |
| 2.1.6 | 提交指针越过最后 Slot 时翻转代次 | commit 使 `cmtPtrExt` 穿越队列末端 | value 环回且 flag 翻转 | SQ-PTR-02 | 正向 | `BIND+PIN` |
| 2.1.7 | 读取指针越过最后 Slot 时翻转代次 | read-complete 使 `rdataPtrExt` 穿越队列末端 | value 环回且 flag 翻转 | SQ-PTR-02 | 正向 | `BIND+PIN` |
| 2.1.8 | 出队指针越过最后 Slot 时翻转代次 | dequeue 使 `deqPtrExt` 穿越队列末端 | value 环回且 flag 翻转 | SQ-PTR-02 | 正向 | `BIND+PIN` |


### 2.2 物理出队前缀

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 2.2.1 | 队头未完成时本拍不释放条目 | 队头不满足 `allocated && completed` | `sqDeqCnt=0`，出队指针保持，T+1 的 `sqDeq=0` | SQ-PTR-03 | 正向 | `PIN+BIND` |
| 2.2.2 | 只有首条完成时本拍释放一个条目 | 仅队头满足释放条件，下一条不满足 | 出队指针前进 1，T+1 的 `sqDeq=1` | SQ-PTR-03 | 正向 | `PIN+BIND` |
| 2.2.3 | 连续两条完成时本拍释放两个条目 | 队头连续两条满足释放条件 | 出队指针前进 2，T+1 的 `sqDeq=2` | SQ-PTR-03 | 正向 | `PIN+BIND` |
| 2.2.4 | 第二条已完成也不能越过未完成队头释放 | lane1 对应条目 completed，lane0 对应条目未完成 | 不释放 lane1，保持队头顺序 | SQ-PTR-04 | 正向 | `BIND` |


### 2.3 读取完成归属与去重

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 2.3.1 | 同一条目同时满足两种读取完成原因时只计一次 | 同一完整 `sqPtr` 同拍命中 DataBuffer 读取完成和 NC 完成 | 对应 `readyReadGoVec` 只占一位，读取指针只前进 1 | SQ-PTR-05 | 修复回归 | `BIND` |
| 2.3.2 | 两个不同连续条目同拍完成时读取指针前进二 | 两个完整 `sqPtr` 连续且 lane0/lane1 前缀合法 | `rdataPtrExt` 前进 2，不把两个 owner 错误合并 | SQ-PTR-06 | 正向 | `BIND` |
| 2.3.3 | 普通 DataBuffer 入队完成推进正确读取 Owner | DataBuffer `enq.fire && sqNeedDeq`，完整 `sqPtr` 匹配当前读取组 | 仅匹配的读取位置计数，不由 SBuffer 物理释放时刻替代 | SQ-PTR-07 | 正向 | `BIND+RM` |
| 2.3.4 | NC 完成推进正确读取 Owner | 当前读取位置为已分配、已完成的 NC 条目 | `rdataPtrExt` 按 NC 完成前缀推进，不直接等同 `deqPtrExt` | SQ-PTR-07 | 正向 | `BIND+RM` |
| 2.3.5 | MMIO 写回完成推进读取前沿 | 当前合法 MMIO owner 的 `mmioStout.fire` | 读取前沿按特殊写回原因推进，物理释放仍按其自身条件执行 | SQ-PTR-07 | 正向 | `BIND+RM` |


### 2.4 Redirect 后分配尾恢复

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 2.4.1 | Redirect 当拍统计已有条目与当拍请求的取消量 | T0 redirect 命中已有投机条目及当拍入队 | 取消数涵盖两部分，不漏计当拍请求 | SQ-PTR-08 | 正向 | `PIN+BIND` |
| 2.4.2 | Redirect 后第一拍不按新入队数继续推进尾指针 | T0 已发生 redirect，观察 T1 恢复窗口 | T1 不将新 enqueue 数计入尾指针推进 | SQ-PTR-08 | 正向 | `PIN+BIND` |
| 2.4.3 | Redirect 后第二拍输出取消数并恢复尾指针 | 从 T0 redirect 跟踪至 T2 | `sqCancelCnt` 在 T2 对应原取消数，`enqPtrExt` 按恢复规则回退 | SQ-PTR-08 | 正向 | `PIN+BIND` |


### 2.5 地址就绪扫描

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 2.5.1 | 地址就绪前缀为空时前沿保持 | 扫描首项不满足地址就绪条件 | `addrReadyPtrExt` 不推进 | SQ-RDY-01 | 正向 | `PIN+BIND` |
| 2.5.2 | 地址就绪前缀长度一至四时按长度推进 | 连续就绪长度 `n` 在 1 至 4，随后有缺口或到达尾部 | 本拍前沿只推进 `n`，不跨缺口 | SQ-RDY-01 | 正向 | `PIN+BIND` |
| 2.5.3 | 地址就绪前缀超过四项时每拍仍最多推进四 | 连续至少五项地址就绪 | 本拍最多推进 4，其余在后续扫描处理 | SQ-RDY-01 | 正向 | `PIN+BIND` |


### 2.6 数据就绪扫描与非对齐补跳

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 2.6.1 | 普通条目地址和数据均有效时推进数据前沿 | 当前条目已分配、非对齐标志为零且 `addrvalid && datavalid` | 可计入数据就绪连续前缀 | SQ-RDY-02 | 正向 | `PIN+BIND` |
| 2.6.2 | MMIO 地址有效时可替代数据有效参与前沿判断 | 当前条目已分配且非对齐标志为零，`addrvalid=1`、`mmio=1`、`datavalid=0` | 该项满足数据就绪公式，不因缺少 datavalid 单独阻塞 | SQ-RDY-02 | 正向 | `PIN+BIND` |
| 2.6.3 | MMIO 地址无效时不能只凭 MMIO 标志推进 | 当前条目 `addrvalid=0`、`mmio=1`、`vecMbCommit=0` | 数据前沿停在该项 | SQ-RDY-02 | 正向 | `PIN+BIND` |
| 2.6.4 | 向量合并反馈提交后允许进入就绪前缀 | 已分配的向量条目 `vecMbCommit=1` 且非对齐标志为零 | 数据前沿按反馈就绪分支推进 | SQ-RDY-02 | 正向 | `PIN+BIND` |
| 2.6.5 | 非对齐条目阻塞正常数据就绪扫描 | 当前扫描项 `unaligned=1` 且尚未由 dequeue 补跳 | 正常扫描不越过该项 | SQ-RDY-02 | 正向 | `PIN+BIND` |
| 2.6.6 | 数据就绪中间缺口阻塞后续已就绪条目 | 当前扫描项不满足数据就绪，后面条目已满足 | 前沿停在缺口，不跳到后续条目 | SQ-RDY-02 | 正向 | `PIN+BIND` |
| 2.6.7 | 非对齐条目位于实际释放组时按剩余释放数补跳 | 释放组含非对齐项，dataReadyPtr 命中组内位置 i 且 `sqDeqCnt>i` | 补跳 `sqDeqCnt-i`，不重复、不越过未释放项 | SQ-RDY-05 | 正向 | `BIND` |


### 2.7 就绪前沿环回与恢复

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 2.7.1 | 地址就绪前沿跨队列末端时保持正确代次 | 合法扫描使地址就绪指针环回 | value、flag 正确，T+1 地址就绪 bitmap 按对应源状态比较 | SQ-RDY-03 | 正向 | `PIN+BIND` |
| 2.7.2 | 数据就绪前沿跨队列末端时保持正确代次 | 合法扫描或补跳使数据就绪指针环回 | value、flag 正确，T+1 数据就绪 bitmap 不与其他代次混淆 | SQ-RDY-03 | 正向 | `PIN+BIND` |
| 2.7.3 | Redirect 时提交前沿晚于出队前沿则恢复到提交指针 | redirect.valid=1 且 isAfter(cmtPtrExt(0),deqPtrExt(0))=1 | 地址和数据就绪指针均恢复为 cmtPtrExt(0)，寄存 Vec 仍按各自 T+1 源状态核对 | SQ-RDY-04 | 正向 | `PIN+BIND` |
| 2.7.4 | Redirect 时提交前沿不晚于出队前沿则恢复到下一出队指针 | redirect.valid=1 且 isAfter(cmtPtrExt(0),deqPtrExt(0))=0 | 地址和数据就绪指针均恢复为 deqPtrExtNext(0)，包含本拍合法释放量，不误用旧 deqPtrExt(0) | SQ-RDY-04 | 正向 | `PIN+BIND` |
| 2.7.5 | Redirect 相邻拍观察就绪 Bitmap 时不发生错拍比较 | ready 条件在 redirect 前后变化，连续采样指针与 Vec | 指针按实际寄存器时刻比较，Vec 对应源 bitmap 的 T+1 | SQ-RDY-04 | 正向 | `PIN+BIND` |


## 3. 地址、数据与 Mask 回填

依据：原文第 7 节；`StoreQueue.scala:497-648`，`StoreUnit.scala:418,513-550`。

共同条件与说明：正常回填都对应当前 live 条目。S1 为 Store 地址输入阶段，S2 为同 lane 下一拍属性补充；S2 没有独立 owner ID，检查器保存上一拍合法 S1 身份。MAB 为非对齐缓冲，回流地址不覆盖普通地址 CAM。


### 3.1 S1 地址回填

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 3.1.1 | 普通地址命中且允许更新时置地址有效 | 非 MAB 的 S1 `valid && !miss && updateAddrValid` | 写 VAddr/PAddr CAM，更新 uop、addrvalid、nc 和非对齐信息 | SQ-WB-01 | 正向 | `BIND` |
| 3.1.2 | 普通地址禁止更新有效位时不置地址就绪 | 非 MAB 的 S1 有效且 `!miss && updateAddrValid=0` | CAM 和非对齐元数据可按源码写入，但不得因此把条目标为地址就绪 | SQ-WB-02 | 正向 | `BIND` |
| 3.1.3 | MAB 最后一段回流允许合法地址有效更新 | MAB 回流 final、无 miss，且上游 `updateAddrValid=1` | 按合法回填更新地址有效状态，不覆盖普通 CAM 和原非对齐状态 | SQ-WB-03 | 正向 | `FULL+BIND` |
| 3.1.4 | MAB 非最后段无异常回流不更新地址有效位 | MAB 回流 non-final、无 exception，`updateAddrValid=0` | 保持地址有效更新关闭，不覆盖普通 CAM/非对齐状态 | SQ-WB-03 | 正向 | `FULL+BIND` |
| 3.1.5 | MAB 异常回流允许地址更新时置有效且保留原 CAM | MAB S1 回流 isFrmMisAlignBuf=1、携带 exception，且 valid=1、miss=0、updateAddrValid=1 | addrvalid 置一，nc 与 uop 按本次输入更新；普通 VAddr/PAddr CAM 与原 unaligned/cross16Byte 保持，不以 child 地址覆盖父事务地址 | SQ-WB-03 | 正向 | `FULL+BIND` |
| 3.1.6 | S1 Miss 时不进行正常地址及 S2 回填 | S1 `valid=1 && miss=1` | CAM 写使能、addrvalid/nc 正常更新及正常 S2 owner 资格被抑制；uop 仍可更新，非 MAB 分支仍采样非对齐元数据，不能按整拍无副作用处理 | SQ-WB-04 | 正向 | `BIND` |


### 3.2 S2 属性补充与重发

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 3.2.1 | 合法 S1 后一拍允许 S2 更新时补充属性 | 前一拍同 lane 有合法 non-miss S1，本拍 `updateAddrValid=1` | 更新 pending、mmio、memBackTypeMM、hasException、prefetch，清 `waitStoreS2` | SQ-WB-05 | 正向 | `BIND+RM` |
| 3.2.2 | S2 不允许更新时保持等待与原属性 | 合法 replay 或空操作周期中 `updateAddrValid=0` | 不清 waitStoreS2，不更新 pending/MMIO/exception，未消费负载视为无关值 | SQ-WB-06 | 正向 | `BIND+RM` |
| 3.2.3 | MAB 背压导致重发时只在成功拍产生一次 S2 更新 | 请求因 MAB not-ready 重放，随后重发成功 | 重放拍不产生普通 stout/S2 副作用，成功拍仅回填一次 | SQ-WB-07 | 修复回归 | `FULL+BIND` |
| 3.2.4 | TLB 重放后只在成功拍产生一次 S2 更新 | 地址请求因 TLB replay 重放，随后成功 | 重放拍无普通 stout/S2 副作用，不重复设置属性或写回 | SQ-WB-07 | 修复回归 | `FULL+BIND` |
| 3.2.5 | 没有前一拍 S1 身份却请求 S2 更新时报错 | 当前 S2 update 有效，但检查器找不到前一拍同 lane 合法 S1 token | adapter/RM 报无 owner 错误，不计正常回填 | SQ-WB-08 | 协议非法 | `RM` |
| 3.2.6 | S2 关联的事务身份或代次错误时报错 | 有前一拍 S1，但 adapter 将 S2 关联到不同 identity/generation | adapter/RM 报关联错误，不假定无 ID 的 S2 硬件自动验证身份 | SQ-WB-08 | 协议非法 | `RM` |


### 3.3 数据与 Mask 写入

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 3.3.1 | 数据先到且 Mask 后到时分别保存 | 同一 live owner 的 data 先到，mask 稍后到 | 独立写入；datavalid 只跟随 data 流水，最终消费前两者收敛到同一事务 | SQ-WB-09 | 正向 | `BIND+RM` |
| 3.3.2 | Mask 先到且数据后到时分别保存 | 同一 live owner 的 mask 先到，data 稍后到 | Mask 不单独置 datavalid，数据到达后按其流水设置有效 | SQ-WB-09 | 正向 | `BIND+RM` |
| 3.3.3 | 数据与 Mask 同拍到达时正确配对 | 同一 live owner 的 data/mask 同拍有效 | 两路独立写入同一 owner，消费时内容一致 | SQ-WB-09 | 正向 | `BIND+RM` |
| 3.3.4 | SB 字节数据按访问宽度复制 | 标量操作为 SB，合法数据写入 | 取输入 data 低 8 位重复填充到 VLEN 位后保存，不将高位旧数据作为有效字节来源 | SQ-WB-10 | 正向 | `BIND+FULL` |
| 3.3.5 | SH 半字数据按访问宽度复制 | 标量操作为 SH，合法数据写入 | 取输入 data 低 16 位重复填充到 VLEN 位后保存，不将高位旧数据作为有效字节来源 | SQ-WB-10 | 正向 | `BIND+FULL` |
| 3.3.6 | SW 字数据按访问宽度复制 | 标量操作为 SW，合法数据写入 | 取输入 data 低 32 位重复填充到 VLEN 位后保存，不将高位旧数据作为有效字节来源 | SQ-WB-10 | 正向 | `BIND+FULL` |
| 3.3.7 | SD 双字数据按访问宽度复制 | 标量操作为 SD，合法数据写入 | 取输入 data 低 64 位重复填充到 VLEN 位后保存，不将高位旧数据作为有效字节来源 | SQ-WB-10 | 正向 | `BIND+FULL` |
| 3.3.8 | 向量数据保持输入布局 | `FuType.isVStore` 为真，合法向量 data 写入 | 保存向量原布局，不走标量复制格式化 | SQ-WB-10 | 正向 | `BIND+FULL` |
| 3.3.9 | CBO.zero 数据强制保存为零 | 合法 data 写入且 `fuOpType=cbo_zero` | 数据模块写入全零，不受输入 data 旧值影响 | SQ-WB-10 | 正向 | `BIND+FULL` |
| 3.3.10 | 数据写入后的有效级置对应条目 datavalid | data fire 后到下一拍保持同一 live owner，`allocated(lastStWbIndex)=1` | 在下一拍数据有效级将对应 datavalid 寄存器置 1，按寄存器更新后观察 | SQ-WB-11 | 正向 | `BIND+RM` |


### 3.4 写入冲突与迟到数据

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 3.4.1 | 多个 Writer 同拍写同一条目时报告冲突 | 同拍多个 writer 目标为同一 live entry | driver 或对应 assertion 报冲突，不计正常写入 | SQ-WB-12 | 协议非法 | `RM+BIND` |
| 3.4.2 | 数据有效流水跨越取消窗口时报告非法输入 | data fire 后到有效级更新前旧 owner 被 cancel | driver/RM 报生命周期错误，不将延迟 datavalid 视为合法新回填 | SQ-WB-13 | 协议非法 | `RM+BIND` |
| 3.4.3 | 数据有效流水跨越 Slot 复用时报告非法输入 | data fire 后同一 slot 被另一代 owner 复用 | driver/RM 报 generation 错误；RTL 此路径没有 generation 比较，不能期待自动隔离污染 | SQ-WB-13 | 协议非法 | `RM+BIND` |


## 4. Store-to-Load 数据前递

依据：原文第 8 节；`StoreQueue.scala:649-828`，`StoreQueueData.scala:140-268`。

共同条件与说明：前递指把较老 Store 尚未写入下游的数据直接提供给较年轻 Load。query 是一次查询；blocker 是阻止 Load 继续执行的 Store。以下慢速结果均与前一拍合法 query 对应。mask1/mask2 是环形年龄窗口的两个连续区段，不是任意稀疏候选集。


### 4.1 年龄窗口与未命中

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 4.1.1 | 无地址匹配且无阻塞者时返回空前递 | query 年龄窗口内无有效匹配且无未就绪 blocker | T+1 无 forwarding byte，dataInvalid、addrInvalid、matchInvalid 均为 0 | SQ-FWD-01 | 正向 | `PIN+RM` |
| 4.1.2 | 同 Flag 查询只搜索 Load 之前的老 Store | query 的 SQ flag 与 dequeue flag 相同 | 只搜索 dequeue 至 Load SQ 边界之前的连续区间，排除年轻 Store | SQ-FWD-02 | 正向 | `PIN+RM` |
| 4.1.3 | 跨 Flag 查询正确拼接环形年龄窗口 | query 的 SQ flag 与 dequeue flag 不同 | 只搜索队列末段及起始段中的较老 Store，不把年轻项混入候选 | SQ-FWD-02 | 正向 | `PIN+RM` |


### 4.2 按字节选择前递数据

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 4.2.1 | 单个 Store 只重叠一个字节时仅返回该字节 | 唯一 ready Store 与 Load 仅 1 byte overlap | T+1 的 mask 只包含该字节，data 对应 Store 原字节 | SQ-FWD-03 | 正向 | `PIN+RM` |
| 4.2.2 | 单个 Store 部分覆盖 Load 时返回重叠部分 | 唯一 ready Store 只覆盖 Load 所需字节的真子集 | T+1 mask/data 仅包含实际重叠部分 | SQ-FWD-03 | 正向 | `PIN+RM` |
| 4.2.3 | 单个 Store 完全覆盖 Load 时返回全部所需字节 | 唯一 ready Store 覆盖 Load 的全部有效字节 | T+1 mask 覆盖全部所需字节，data 正确 | SQ-FWD-03 | 正向 | `PIN+RM` |
| 4.2.4 | 多个 Store 覆盖不同字节时合并各字节数据 | 多个 ready Store 命中同一 Load 的互不重叠字节 | 每个 byte 来自其匹配 owner，结果可以由多个条目拼合 | SQ-FWD-04 | 正向 | `PIN+RM` |
| 4.2.5 | 多个 Store 覆盖同一字节时选择较年轻者 | 多个较老于 Load 的 ready Store 同时覆盖同一 byte | 该 byte 取年龄最近的匹配 Store，不取更老的旧值 | SQ-FWD-04 | 正向 | `PIN+RM` |


### 4.3 数据未就绪与非对齐阻塞

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 4.3.1 | 地址命中但数据未就绪时报告数据阻塞 | 年龄窗口内有地址匹配且 datavalid 为零的 Store | T+1 `dataInvalid=1`；有 mask2 阻塞项时先选 mask2，段内选物理 index 最大项并恢复其完整指针 | SQ-FWD-05 | 正向 | `PIN+BIND` |
| 4.3.2 | 年龄窗口内的非对齐 Store 触发重放阻塞 | 年龄窗口内存在 `allocated && unaligned` 条目 | T+1 `dataInvalid=1`，不要求该项地址 CAM 命中；blocker 同样遵守 mask2 优先及段内反向优先级，不建立非对齐成功前递 | SQ-FWD-06 | 正向 | `PIN+BIND` |


### 4.4 地址依赖与 Store-Set 等待

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 4.4.1 | 非严格等待命中未就绪地址时返回依赖阻塞者 | non-strict LFST wait 指向年龄窗口中的地址未就绪 Store | `addrInvalid=1`，按 mask2 优先、段内物理 index 最大项选择 blocker | SQ-FWD-07 | 正向 | `PIN+RM` |
| 4.4.2 | 非严格等待无地址阻塞项时返回查询边界 | query 为 non-strict 且不存在 addrInvalid mask 项 | `addrInvalid=0`，addrInvalidSqIdx 回退 query SQ pointer；无效 blocker 不作为真实依赖消费 | SQ-FWD-07 | 正向 | `PIN+RM` |
| 4.4.3 | 严格等待被任意较老的未就绪地址阻塞 | strict wait，年龄窗口有地址未就绪 Store，即使不是 LFST 指定 Store | `addrInvalid=1`，返回 query `sqIdx-1`，不按实际阻塞项 index 替代 | SQ-FWD-08 | 正向 | `PIN+BIND` |


### 4.5 地址一致性与流水归属

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 4.5.1 | 虚拟与物理地址候选不一致时报告匹配失败 | 同一 query 的有效年龄窗口中 VAddr/PAddr CAM 候选不一致 | T+1 `matchInvalid=1`，普通前递数据不作为架构结果使用 | SQ-FWD-09 | 正向 | `PIN+BIND` |
| 4.5.2 | 同一端口连续查询时慢速结果分别关联原请求 | 同一 port 在 T、T+1 发出不同 query | T+1、T+2 结果分别匹配各自 token，不串用地址、mask、数据或 blocker | SQ-FWD-10 | 正向 | `PIN+RM` |
| 4.5.3 | 三个前递端口同拍查询时结果独立 | 三端口同拍输入不同地址、年龄窗口及 blocker | 每路结果对应自己的 query，不共享错误 owner 或历史状态 | SQ-FWD-11 | 正向 | `PIN+RM` |
| 4.5.4 | 未导出的快速前递信号不声明为顶层直接覆盖 | 尝试在 standalone 顶层观察 Scala fast 输出 | 只可用 full-MemBlock proxy 或适当内部观察，不将未暴露信号记作 PIN 已覆盖 | SQ-FWD-12 | 源码观察边界 | `FULL+SOURCE` |


## 5. 提交、缓存写出与完成回收

依据：原文第 9 节；`StoreQueue.scala:1133-1184,1186-1361`，`DatamoduleResultBuffer.scala:48-85`。

共同条件与说明：commit 表示允许提交；DataBuffer 是读取结果缓冲；SBuffer 是下游 Store 缓冲。读取推进、下游接收、completed 置位、物理 dequeue 是不同事件。双 lane 组合按 `(lane0,lane1)` 表示，lane1 不越过 lane0。vecValid=0 表示可握手排空但不形成真实内存写。


### 5.1 ROB 提交资格

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 5.1.1 | 标量满足 ROB 边界且 S2 完成后允许提交 | 标量 head 已分配，满足 pending pointer 边界、未 cancel、S2 已完成，MMIO 状态允许 | `committed=1`，提交指针按连续前缀推进 | SQ-CMT-01 | 正向 | `PIN+BIND` |
| 5.1.2 | 向量尚未收到合并提交反馈时阻塞提交 | 向量已到提交边界但 `vecMbCommit=0` | 不提交该条目，不越过它推进提交前沿 | SQ-CMT-02 | 正向 | `BIND+FULL` |
| 5.1.3 | 向量收到匹配合并反馈后允许提交 | 匹配 feedback 已置 `vecMbCommit=1`，其他提交条件满足 | 该向量条目进入连续提交前缀 | SQ-CMT-02 | 正向 | `BIND+FULL` |
| 5.1.4 | 提交前缀出现缺口时阻止后续条目越过 | 中间条目不满足提交条件而其后条目满足 | 提交指针停在缺口，后续条目不得越过提交 | SQ-CMT-03 | 正向 | `BIND` |
| 5.1.5 | MMIO 未到可释放阶段时阻塞普通提交 | MMIO FSM 非 idle，且不满足 wait 阶段的提交释放条件 | 普通 commit 不穿过未完成 MMIO，合法流下提交断言不触发 | SQ-CMT-04 | 正向 | `BIND` |


### 5.2 正常缓存写出与背压

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 5.2.1 | 对齐可缓存标量提交后进入缓存写出路径 | 已提交、地址与数据有效、无 NC/MMIO 阻塞 | 按 owner 进入 DataBuffer，再从 SBuffer lane 发出，最终 completed 并物理释放 | SQ-SB-01 | 正向 | `PIN+BIND+FULL` |
| 5.2.2 | 两路 Ready 均为零时不发生缓存写出握手 | 有待发送 payload，`ready=(0,0)` | 两路均不 fire，未消费 owner 和 payload 保持 | SQ-SB-02 | 正向 | `PIN+BIND` |
| 5.2.3 | 只有首路 Ready 时仅允许首路握手 | `ready=(1,0)` 且对应有效请求存在 | 最多 lane0 fire，lane1 不越过首路 | SQ-SB-02 | 正向 | `PIN+BIND` |
| 5.2.4 | 两路 Ready 均为一且两路有效时允许双路握手 | `ready=(1,1)`、`valid=(1,1)` | 两路可同拍 fire，lane1 fire 必伴随 lane0 fire | SQ-SB-02 | 正向 | `PIN+BIND` |
| 5.2.5 | 只有首路有效时不构造第二路事务 | `valid=(1,0)`，ready 满足合法前缀 | 仅消费 lane0 对应 owner，不生成 lane1 虚假完成 | SQ-SB-02 | 正向 | `PIN+BIND` |
| 5.2.6 | 两路均无有效负载时不生成写出事务 | `valid=(0,0)` | 不因 ready 为高生成 fire 或 completed | SQ-SB-02 | 正向 | `PIN+BIND` |
| 5.2.7 | 只开放第二路的非法前缀被报告 | 驱动非法 ready/valid 前缀 `(0,1)` | 对应前缀 assertion 或 driver 检查报错，不计正向覆盖 | SQ-SB-03 | 协议非法 | `PIN` |
| 5.2.8 | 多拍背压解除后每个负载只发送一次 | SBuffer 对待发送项背压多拍，再恢复合法 ready | 背压期间 owner/payload 稳定，解除后各项只 fire 一次 | SQ-SB-04 | 正向 | `PIN+RM` |


### 5.3 异常与无有效字节排空

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 5.3.1 | 可缓存标量异常通过无写握手排空 | 标量 cacheable 条目 `hasException=1` 且达到合法排空阶段 | DataBuffer/SBuffer 可用 `vecValid=0` 握手，真实 SBuffer writeReq 为零 | SQ-SB-05 | 正向异常 | `FULL+BIND` |
| 5.3.2 | 已提交的全零 Mask 向量条目排空但不写内存 | 向量提交条件满足且 mask 全零 | `vecValid=0`，释放路径可前进，不产生真实写 | SQ-SB-06 | 正向 | `FULL+BIND` |
| 5.3.3 | 标量异常排空后释放对应资源 | 标量异常条目完成 no-write drain | 对应 entry 最终释放，内存无该条目写入副作用 | SQ-SB-12 | 正向异常 | `FULL+BIND` |
| 5.3.4 | 向量异常排空后释放对应资源 | 向量异常 flow 完成 no-write drain | 释放目标 flow，内存无该 flow 的真实写 | SQ-SB-12 | 正向异常 | `FULL+BIND` |
| 5.3.5 | NC 异常在提交时直接标记完成 | commit 当拍对应条目 `nc && hasException` | `completed` 直接置位，不发送普通 NC request | SQ-SB-13 | 正向异常 | `BIND+PIN` |


### 5.4 完成事件与 Owner 归属

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 5.4.1 | 跨十六字节低半段握手不完成原条目 | split low fragment 向 SBuffer fire，`sqNeedDeq=0` | 不因低半段单独置原 entry completed | SQ-SB-07 | 正向 | `BIND+FULL` |
| 5.4.2 | 跨十六字节高半段握手才完成原条目 | split high fragment 向 SBuffer fire，`sqNeedDeq=1` 且非 wline | 只完成该 split store 的原始 owner | SQ-SB-07 | 正向 | `BIND+FULL` |
| 5.4.3 | 普通 SBuffer 握手按负载中的 SQ 指针完成条目 | `fire && sqNeedDeq && !wline` | 仅 payload `sqPtr` 对应 entry 的 completed 置位，不以当前读头替代 owner | SQ-SB-08 | 正向 | `BIND+RM` |
| 5.4.4 | Outstanding NC 按 Ack 中的 Mid 完成 | outstanding 模式收到合法 NC idResp | 只置当前 ack mid 对应 owner 的 completed | SQ-SB-09 | 正向 | `BIND+RM` |
| 5.4.5 | Non-outstanding NC 按锁存 Owner 完成 | non-outstanding 模式收到合法最终 NC response | 只完成 `ncWaitRespPtrReg` 对应 owner，不按新读头误归属 | SQ-SB-09 | 正向 | `BIND+RM` |
| 5.4.6 | MMIO 写回握手完成当前特殊事务 | 当前 MMIO owner 的 `mmioStout.fire` | 对应 owner completed，读取和物理 dequeue 后续按各自事件推进 | SQ-SB-10 | 正向 | `BIND+RM` |
| 5.4.7 | CBO.zero 独立写回完成保存的原始条目 | `cboZeroStout.fire` | 仅保存的 `cboZeroSqIdx` 对应条目 completed，并清 `cboZeroValid` | SQ-SB-11 | 正向 | `BIND+RM` |


### 5.5 写出属性传递

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 5.5.1 | S2 的 DCache Miss 标记传递到缓存写出负载 | 本代 S2 采样 miss，随后条目合法进入 DataBuffer/SBuffer | entry prefetch 与输出 payload 对应，只在 owner/valid 成立时检查 | SQ-SB-14 | 正向 | `BIND+FULL` |
| 5.5.2 | 普通写的行属性从地址模块传播到输出 | 普通条目携带合法 `wlineflag/rlineflag`，进入写出路径 | DataBuffer/SBuffer wline 属性与地址模块输出一致 | SQ-SB-15 | 正向 | `BIND+FULL` |
| 5.5.3 | CBO.zero 整行写不按普通 SBuffer 握手完成 | CBO.zero payload 的 `wline=1` 且 SBuffer fire | 不套用普通 `!wline` completed 分支，等待专属 flush/writeback 完成路径 | SQ-SB-15 | 正向 | `BIND+FULL` |


## 6. 非对齐、跨边界与重放处理

依据：原文第 10 节；`StoreQueue.scala:1198-1337`，`StoreUnit.scala:498-550`，`StoreMisalignBuffer.scala`。

共同条件与说明：cross16 表示跨 16 字节边界；跨 4KB 页时，高页物理地址由匹配父事务的 MAB 提供。SQ head 与 MAB parent 匹配是消费跨页信息的前提。


### 6.1 十六字节内与跨十六字节拆分

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 6.1.1 | 非对齐但未跨十六字节时生成单条写出记录 | `unaligned=1 && cross16Byte=0`，其他写出条件满足 | 生成一个 16B 对齐 record，data 按低地址移位，`sqNeedDeq=1` | SQ-MA-01 | 正向 | `BIND+FULL` |
| 6.1.2 | 跨十六字节且双路可接收时生成完整低高片段 | `unaligned=1 && cross16Byte=1`，两路 DataBuffer enq.ready 均为一 | 形成 low/high 两条记录，data/mask 拆分正确，二者关联同一原始 sqPtr | SQ-MA-02 | 正向 | `BIND+FULL` |
| 6.1.3 | 跨十六字节只有首路可接收时等待 | cross16 条目满足其余条件但仅 lane0 enq.ready 为一 | 不只发送半条逻辑 Store，等待双 lane 接收条件 | SQ-MA-03 | 正向 | `BIND` |
| 6.1.4 | 同一拆分条目双重完成原因不重复推进读取指针 | 同一 split owner 同拍命中两个读取完成原因 | 用完整 sqPtr 去重，读取指针仅前进 1 | SQ-MA-08 | 修复回归 | `BIND` |


### 6.2 跨页地址协作

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 6.2.1 | 高页地址未就绪时跨页正常事务保持等待 | parent 匹配、跨 4KB、无异常绕过，`crossPageCanDeq=0` | 不发送正常 pair，不消费高页 PAddr，`doDeq=0` | SQ-MA-04 | 正向 | `PIN+BIND+FULL` |
| 6.2.2 | 高页地址就绪后使用 MAB 完整物理地址 | parent 匹配、跨页且 `crossPageCanDeq=1`，双 lane 满足握手 | high lane 使用 MAB 提供的完整 PAddr；合法 pair fire 后 `doDeq=1` | SQ-MA-05 | 正向 | `PIN+BIND+FULL` |
| 6.2.3 | MAB 的就绪信息不能被其他父事务使用 | MAB ready，但当前 SQ head 并非该 MAB parent | 不错误套用其高页地址，也不释放该 MAB owner | SQ-MA-06 | 正向 | `PIN+RM` |


### 6.3 非对齐请求重放与地址属性边界

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 6.3.1 | MAB 无空闲接收能力时不产生成功回填 | 非对齐请求遇到 MAB not-ready，随后重发 | 本次 updateAddrValid 为零，SQ 无 S2 副作用，成功重发后仅更新一次 | SQ-MA-07 | 修复回归 | `FULL+BIND` |
| 6.3.2 | TLB 重放时不产生成功回填 | 非对齐请求发生 TLB replay，随后重发 | 本次 updateAddrValid 为零，成功前不产生普通 S2 更新 | SQ-MA-07 | 修复回归 | `FULL+BIND` |
| 6.3.3 | MAB 子请求实际为 MMIO 时走当前异常收敛路径 | 标量 MAB child 地址分类为 MMIO | 不建立普通 MMIO 成功 sink；按 StoreUnit/MAB 的异常路径观察，不改写为正常成功支持 | SQ-MA-09 | 源码观察边界 | `FULL` |
| 6.3.4 | MAB 子请求实际为 NC 时走当前异常收敛路径 | 标量 MAB child 地址分类为 NC | 不建立普通 NC 成功 sink，保留源码观察边界分类 | SQ-MA-09 | 源码观察边界 | `FULL` |


### 6.4 MAB 取消与撤销

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 6.4.1 | 请求阶段取消 MAB Owner 后清除遗留状态 | MAB 处于 req 阶段发生合法 cancel/revoke；redirect 命中当前 req owner，或 s2_needRevoke=1 | 下一拍 bufferState=s_idle、req_valid=0、curPtr=0、unSentStores=0、unWriteStores=0；globalException/globalUncache/isCrossPage/globalMMIO/globalNC/globalMemBackTypeMM 清零；crossPageCanDeq=0、crossPageWithHit=0、withSamePtr=0，splitStoreReq.valid 与 scalar/vector writeBack.valid 均为零；doDeq 是 SQ 产生的控制，旧 parent 不再构成有效跨页许可；取消当拍外部终点仍需按 redirect/revoke 规则过滤，不承诺组合 valid 同拍归零 | SQ-MA-10 | 正向 | `FULL+BIND` |
| 6.4.2 | 响应阶段取消 MAB Owner 后清除遗留状态 | MAB 处于 resp 阶段发生合法 cancel/revoke；redirect 命中当前 req owner，或 s2_needRevoke=1 | 下一拍 bufferState=s_idle、req_valid=0、curPtr=0、unSentStores=0、unWriteStores=0；globalException/globalUncache/isCrossPage/globalMMIO/globalNC/globalMemBackTypeMM 清零；crossPageCanDeq=0、crossPageWithHit=0、withSamePtr=0，splitStoreReq.valid 与 scalar/vector writeBack.valid 均为零；doDeq 是 SQ 产生的控制，旧 parent 不再构成有效跨页许可；取消当拍外部终点仍需按 redirect/revoke 规则过滤，不承诺组合 valid 同拍归零 | SQ-MA-10 | 正向 | `FULL+BIND` |
| 6.4.3 | 写回阶段取消 MAB Owner 后不遗留终点写回 | MAB 处于 wb 阶段发生合法 cancel/revoke；redirect 命中当前 req owner，或 s2_needRevoke=1 | 下一拍 bufferState=s_idle、req_valid=0、curPtr=0、unSentStores=0、unWriteStores=0；globalException/globalUncache/isCrossPage/globalMMIO/globalNC/globalMemBackTypeMM 清零；crossPageCanDeq=0、crossPageWithHit=0、withSamePtr=0，splitStoreReq.valid 与 scalar/vector writeBack.valid 均为零；doDeq 是 SQ 产生的控制，旧 parent 不再构成有效跨页许可；取消当拍外部终点仍需按 redirect/revoke 规则过滤，不承诺组合 valid 同拍归零 | SQ-MA-10 | 正向 | `FULL+BIND` |
| 6.4.4 | 阻塞阶段取消 MAB Owner 后不保留旧跨页许可 | MAB 处于 block 阶段发生合法 cancel/revoke；redirect 命中当前 req owner，或 s2_needRevoke=1 | 下一拍 bufferState=s_idle、req_valid=0、curPtr=0、unSentStores=0、unWriteStores=0；globalException/globalUncache/isCrossPage/globalMMIO/globalNC/globalMemBackTypeMM 清零；crossPageCanDeq=0、crossPageWithHit=0、withSamePtr=0，splitStoreReq.valid 与 scalar/vector writeBack.valid 均为零；doDeq 是 SQ 产生的控制，旧 parent 不再构成有效跨页许可；取消当拍外部终点仍需按 redirect/revoke 规则过滤，不承诺组合 valid 同拍归零 | SQ-MA-10 | 正向 | `FULL+BIND` |


## 7. MMIO 事务管理

依据：原文第 11 节；`StoreQueue.scala:828-918,1070-1088`。

共同条件与说明：MMIO 是内存映射 I/O；SAF 表示 Store Access Fault，HWE 表示 hardwareError。正常 MMIO 事务从 ROB 头发起；以下 request/response/writeback 均归属同一已建立 owner。


### 7.1 请求、响应与提交完成

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 7.1.1 | 无异常标量 MMIO 到 ROB 头后完成完整生命周期 | 地址/数据 ready、无异常且 ROB head/pending 条件满足，响应正常 | `idle→req→resp→wb→wait→idle`；成功写回后等待 scommit，不能提前当作普通 Store 提交 | SQ-MMIO-01 | 正向 | `PIN+BIND+FULL` |
| 7.1.2 | MMIO 请求背压时不重复发起事务 | req 阶段 request ready 连续为零再恢复 | owner/payload 保持，恢复后 request 只 fire 一次 | SQ-MMIO-02 | 正向 | `PIN+RM` |
| 7.1.3 | MMIO 写回背压时不重复完成事务 | wb 阶段 mmioStout.ready 连续为零再恢复 | 保持当前写回 owner/payload，恢复后仅完成一次 | SQ-MMIO-02 | 正向 | `PIN+RM` |


### 7.2 错误响应处理

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 7.2.1 | MMIO 仅 Denied 时产生访问错误并直接退出写回 | 当前 response fire，`denied=1 && corrupt=0` | uncacheUop 置 SAF，写回 fire 后回 idle，不等待 scommit | SQ-MMIO-03 | 正向异常 | `PIN+BIND+FULL` |
| 7.2.2 | MMIO 仅 Corrupt 时产生硬件错误并直接退出写回 | 当前 response fire，`corrupt=1 && denied=0` | uncacheUop 置 HWE，写回后回 idle | SQ-MMIO-04 | 正向异常 | `PIN+BIND+FULL` |
| 7.2.3 | MMIO 同时 Denied 与 Corrupt 时优先访问错误 | 当前 response fire，`denied=1 && corrupt=1` | 按 SAF 终点检查，不额外按仅 corrupt 的 HWE 路径判断 | SQ-MMIO-05 | 正向异常 | `PIN+BIND+FULL` |


### 7.3 WFI 对请求发起和排空的影响

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 7.3.1 | 请求尚未握手时 WFI 阻止 MMIO 新请求 | FSM 在 req，request 尚未 fire，此时 `wfiReq=1` | mmioReq.valid 被抑制，FSM 保持 req | SQ-MMIO-06 | 正向 | `PIN+BIND` |
| 7.3.2 | 请求已经握手后 WFI 不丢弃响应与写回 | request 已 fire，事务位于 resp 或 wb 时请求 WFI | 已建立事务继续按合法 response/writeback 排空，不重新发请求 | SQ-MMIO-06 | 正向 | `PIN+BIND` |


### 7.4 向量 MMIO 异常转换

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 7.4.1 | 向量地址分类为 MMIO 后按访问异常排空 | 向量实际地址为 MMIO，随后收到 matching vector feedback | StoreUnit 转 SAF，vecmmioStout.valid 恒为零，matching feedback 后以 vecValid=0 经 DataBuffer/SBuffer 排空，不形成真实写 | SQ-MMIO-07 | 正向异常 | `FULL+PIN+BIND` |


## 8. NC 事务管理

依据：原文第 12 节；`StoreQueue.scala:919-990`，以及原文引用的 Uncache/MemBlock error 路径。

共同条件与说明：NC 是不可缓存 Store。non-outstanding 模式等待最终响应；outstanding 模式以 NC idResp 的 ack 完成 SQ 生命周期，之后外部事务仍可存在。mid 是 ack 返回的条目索引；检查器还保存完整 owner 和 generation。BEU 是总线错误上报路径。


### 8.1 Non-outstanding 生命周期

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 8.1.1 | 非并行模式收到最终响应后完成原 NC Owner | 标量 NC 已提交、allvalid、无异常、非 MMIO/CBO，uncacheOutstanding=0 | `idle→req→req_ack→resp→idle`，最终 response 按锁存 owner 完成 | SQ-NC-01 | 正向 | `PIN+BIND+FULL` |
| 8.1.2 | NC 请求背压时保持同一请求直到一次握手 | req 阶段 ncReq 的下游 ready 拉低多拍后恢复 | owner、id、地址、data、mask 保持，request 仅 fire 一次 | SQ-NC-02 | 正向 | `PIN+RM` |


### 8.2 Outstanding 完成与多事务归属

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 8.2.1 | 并行模式合法 NC Ack 完成对应 Mid 条目 | uncacheOutstanding=1，收到 `idResp.valid && idResp.nc` 且 owner 有效 | 以 ack mid 对应 owner 完成 SQ 条目，FSM 回 idle，不等待最终 response | SQ-NC-03 | 正向 | `PIN+BIND+RM` |
| 8.2.2 | 并行模式连续两笔 NC 的 Ack 不串 Owner | 连续至少两笔 NC 已建立，各有独立 mid/generation | RM 分别跟踪，各 ack 只完成对应 token | SQ-NC-04 | 正向 | `PIN+RM` |
| 8.2.3 | Ack 后旧最终响应迟到不再次完成新条目 | 旧 NC 已被 ack 完成，随后旧 final response 到达，期间可有新 owner | 检查器消化旧 token，不重复完成新 owner；错误另走 BEU | SQ-NC-05 | 正向 | `FULL+RM` |
| 8.2.4 | 非 NC Ack 不推进 NC 完成状态 | `idResp.valid=1 && idResp.nc=0` | 不推进 NC FSM 或 NC completion；可归属 MMIO/CBO.zero，不按 NC 消费 | SQ-NC-06 | 正向 | `PIN+BIND` |


### 8.3 最终响应与总线错误上报

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 8.3.1 | 非并行NC 的无错误响应在错误上报开关为0时不触发 BEU 错误事件 | 当前模式 uncacheOutstanding=0，合法 final response 的 denied=0、corrupt=0，cache_error_enable=0 | 不产生该响应引起的 ROB store exception 或 BEU 错误上报，完成归属仍由当前模式决定 | SQ-NC-07 | 源码观察边界 | `FULL+RM` |
| 8.3.2 | 非并行NC 的无错误响应在错误上报开关为1时不触发 BEU 错误事件 | 当前模式 uncacheOutstanding=0，合法 final response 的 denied=0、corrupt=0，cache_error_enable=1 | 不产生该响应引起的 ROB store exception 或 BEU 错误上报，完成归属仍由当前模式决定 | SQ-NC-07 | 源码观察边界 | `FULL+RM` |
| 8.3.3 | 非并行NC 的仅Denied响应在错误上报开关为0时抑制 BEU 上报 | 当前模式 uncacheOutstanding=0，合法 final response 的 denied=1、corrupt=0，cache_error_enable=0 | SQ 不形成 ROB store exception；cache_error_enable 关闭时相应 BEU 上报被 gate 抑制 | SQ-NC-07 | 源码观察边界 | `FULL+RM` |
| 8.3.4 | 非并行NC 的仅Denied响应在错误上报开关为1时产生 BEU 上报 | 当前模式 uncacheOutstanding=0，合法 final response 的 denied=1、corrupt=0，cache_error_enable=1 | SQ 不形成 ROB store exception；错误按 Uncache error→MemBlock BEU 路径上报，遵守源 error 事件到 BEU 的 T+2 | SQ-NC-07 | 源码观察边界 | `FULL+RM` |
| 8.3.5 | 非并行NC 的仅Corrupt响应在错误上报开关为0时抑制 BEU 上报 | 当前模式 uncacheOutstanding=0，合法 final response 的 denied=0、corrupt=1，cache_error_enable=0 | SQ 不形成 ROB store exception；cache_error_enable 关闭时相应 BEU 上报被 gate 抑制 | SQ-NC-07 | 源码观察边界 | `FULL+RM` |
| 8.3.6 | 非并行NC 的仅Corrupt响应在错误上报开关为1时产生 BEU 上报 | 当前模式 uncacheOutstanding=0，合法 final response 的 denied=0、corrupt=1，cache_error_enable=1 | SQ 不形成 ROB store exception；错误按 Uncache error→MemBlock BEU 路径上报，遵守源 error 事件到 BEU 的 T+2 | SQ-NC-07 | 源码观察边界 | `FULL+RM` |
| 8.3.7 | 非并行NC 的Denied与Corrupt同时响应在错误上报开关为0时抑制 BEU 上报 | 当前模式 uncacheOutstanding=0，合法 final response 的 denied=1、corrupt=1，cache_error_enable=0 | SQ 不形成 ROB store exception；cache_error_enable 关闭时相应 BEU 上报被 gate 抑制 | SQ-NC-07 | 源码观察边界 | `FULL+RM` |
| 8.3.8 | 非并行NC 的Denied与Corrupt同时响应在错误上报开关为1时产生 BEU 上报 | 当前模式 uncacheOutstanding=0，合法 final response 的 denied=1、corrupt=1，cache_error_enable=1 | SQ 不形成 ROB store exception；错误按 Uncache error→MemBlock BEU 路径上报，遵守源 error 事件到 BEU 的 T+2 | SQ-NC-07 | 源码观察边界 | `FULL+RM` |
| 8.3.9 | 并行NC 的无错误响应在错误上报开关为0时不触发 BEU 错误事件 | 当前模式 uncacheOutstanding=1，合法 final response 的 denied=0、corrupt=0，cache_error_enable=0 | 不产生该响应引起的 ROB store exception 或 BEU 错误上报，完成归属仍由当前模式决定 | SQ-NC-07 | 源码观察边界 | `FULL+RM` |
| 8.3.10 | 并行NC 的无错误响应在错误上报开关为1时不触发 BEU 错误事件 | 当前模式 uncacheOutstanding=1，合法 final response 的 denied=0、corrupt=0，cache_error_enable=1 | 不产生该响应引起的 ROB store exception 或 BEU 错误上报，完成归属仍由当前模式决定 | SQ-NC-07 | 源码观察边界 | `FULL+RM` |
| 8.3.11 | 并行NC 的仅Denied响应在错误上报开关为0时抑制 BEU 上报 | 当前模式 uncacheOutstanding=1，合法 final response 的 denied=1、corrupt=0，cache_error_enable=0 | SQ 不形成 ROB store exception；cache_error_enable 关闭时相应 BEU 上报被 gate 抑制 | SQ-NC-07 | 源码观察边界 | `FULL+RM` |
| 8.3.12 | 并行NC 的仅Denied响应在错误上报开关为1时产生 BEU 上报 | 当前模式 uncacheOutstanding=1，合法 final response 的 denied=1、corrupt=0，cache_error_enable=1 | SQ 不形成 ROB store exception；错误按 Uncache error→MemBlock BEU 路径上报，遵守源 error 事件到 BEU 的 T+2 | SQ-NC-07 | 源码观察边界 | `FULL+RM` |
| 8.3.13 | 并行NC 的仅Corrupt响应在错误上报开关为0时抑制 BEU 上报 | 当前模式 uncacheOutstanding=1，合法 final response 的 denied=0、corrupt=1，cache_error_enable=0 | SQ 不形成 ROB store exception；cache_error_enable 关闭时相应 BEU 上报被 gate 抑制 | SQ-NC-07 | 源码观察边界 | `FULL+RM` |
| 8.3.14 | 并行NC 的仅Corrupt响应在错误上报开关为1时产生 BEU 上报 | 当前模式 uncacheOutstanding=1，合法 final response 的 denied=0、corrupt=1，cache_error_enable=1 | SQ 不形成 ROB store exception；错误按 Uncache error→MemBlock BEU 路径上报，遵守源 error 事件到 BEU 的 T+2 | SQ-NC-07 | 源码观察边界 | `FULL+RM` |
| 8.3.15 | 并行NC 的Denied与Corrupt同时响应在错误上报开关为0时抑制 BEU 上报 | 当前模式 uncacheOutstanding=1，合法 final response 的 denied=1、corrupt=1，cache_error_enable=0 | SQ 不形成 ROB store exception；cache_error_enable 关闭时相应 BEU 上报被 gate 抑制 | SQ-NC-07 | 源码观察边界 | `FULL+RM` |
| 8.3.16 | 并行NC 的Denied与Corrupt同时响应在错误上报开关为1时产生 BEU 上报 | 当前模式 uncacheOutstanding=1，合法 final response 的 denied=1、corrupt=1，cache_error_enable=1 | SQ 不形成 ROB store exception；错误按 Uncache error→MemBlock BEU 路径上报，遵守源 error 事件到 BEU 的 T+2 | SQ-NC-07 | 源码观察边界 | `FULL+RM` |


### 8.4 异常条目直接完成

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 8.4.1 | NC 已有异常时提交直接完成且不发请求 | commit 时 `nc && hasException` | entry direct completed，无普通 ncReq | SQ-NC-09 | 正向异常 | `PIN+BIND` |
| 8.4.2 | 向量地址分类为 NC 时不进入标量 NC 状态机 | 向量实际为 NC，matching feedback 后达到 commit | NC FSM 因 isVec 不启动；nc&&hasException 在提交时直接完成，不走 DataBuffer/SBuffer，且不要求 vecExceptionFlag 参与 | SQ-NC-10 | 正向异常 | `FULL+BIND` |


### 8.5 NC 响应协议约束

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 8.5.1 | NC Ack 携带错误 Mid 时报告 Owner 错误 | 有 NC token，但返回 mid 指向其他 owner | RM 报响应合同错误，不把静默 slot 更新当成功 | SQ-NC-08 | 协议非法 | `RM+BIND` |
| 8.5.2 | 没有活动 Owner 的 NC 响应被报告 | 收到没有对应已建立事务的 NC ack/response | RM 报无 owner 错误，不计正向覆盖 | SQ-NC-08 | 协议非法 | `RM+BIND` |
| 8.5.3 | 上一代 NC 响应不能归到复用后的条目 | mid 相同但 response token 属于旧 generation | RM 报旧代次响应错误，不将其计作本代 completion | SQ-NC-08 | 协议非法 | `RM+BIND` |
| 8.5.4 | NC 事务中途切换 Outstanding 模式时报告错误 | 某 NC token 尚未结束时改变 uncacheOutstanding | RM 报模式合同错误，不混用 ack 与 final response 完成规则 | SQ-NC-08 | 协议非法 | `RM+BIND` |


## 9. CMO 与 CBO.zero 管理

依据：原文第 13 节；`StoreQueue.scala:992-1132`；原文记录的修复 commit 为 `7aa145db8f`。

共同条件与说明：CMO 是缓存维护操作；non-zero CBO 走 CMO 请求；CBO.zero 是清零操作。main-memory-backed 表示以主存为后备；actual NC/MMIO 指实际地址属性。beat 是整行零写中的一次分拍传输，first/middle/last 分别为首拍、中间拍、末拍，按实际配置确定拍数。


### 9.1 非零 CBO 顺序与正常完成

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 9.1.1 | SBuffer 非空时先 Flush 再发 CMO | non-zero CBO 到 head，SBuffer 起初非空 | 先请求 flush；empty 之前不发 CMO request | SQ-CMO-01 | 正向 | `PIN+BIND+FULL` |
| 9.1.2 | SBuffer 清空后才允许当前 CMO 请求 | 当前 CBO 等待 flush，随后 empty 成立 | 记录已 flush 后，在合法 req 阶段发送该 owner 的 CMO 请求 | SQ-CMO-01 | 正向 | `PIN+BIND+FULL` |
| 9.1.3 | CMO 正常响应后写回并等待提交 | 当前 cmoOpResp 正常 fire | `resp.fire→wb→mmioStout.fire→wait→scommit→idle`，不把正常写回当异常源 | SQ-CMO-02 | 正向 | `PIN+BIND+FULL` |


### 9.2 CMO 错误响应与异常隔离

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 9.2.1 | CMO 仅 Denied 时产生访问错误 | response denied=1、corrupt=0 | uncacheUop 置 SAF，写回后直接回 idle，不等待成功提交路径 | SQ-CMO-03 | 正向异常 | `PIN+BIND+FULL` |
| 9.2.2 | CMO 仅 Corrupt 时产生硬件错误 | response corrupt=1、denied=0 | uncacheUop 置 HWE，写回后直接回 idle | SQ-CMO-04 | 正向异常 | `PIN+BIND+FULL` |
| 9.2.3 | CMO 同时 Denied 与 Corrupt 时优先访问错误 | response denied=1、corrupt=1 | 只按 SAF 检查优先级，不按仅 corrupt 终点判断 | SQ-CMO-05 | 正向异常 | `PIN+BIND+FULL` |
| 9.2.4 | 错误 CMO 后的正常 MMIO 不继承旧异常 | 前一 CMO error 已结束，下一事务为无错 MMIO | 新 owner exceptionVec 重新初始化，不泄漏旧 SAF/HWE | SQ-CMO-06 | 修复回归 | `BIND+FULL` |
| 9.2.5 | 错误 CMO 后的正常 CMO 不继承旧异常 | 前一 CMO error 已结束，下一事务为无错 CMO | 新 owner exceptionVec 重新初始化，新事务按正常响应处理 | SQ-CMO-06 | 修复回归 | `BIND+FULL` |


### 9.3 主存后备 CBO.zero 完成

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 9.3.1 | 主存后备 CBO.zero 经整行写和 Flush 后完成 | main-memory-backed CBO.zero 进入合法 SBuffer 路径 | SBuffer line write 后请求 flush，empty 后由 cboZeroStout 写回；不能提前按普通 Store 完成 | SQ-CMO-07 | 正向 | `PIN+BIND+FULL` |


### 9.4 NC 或 MMIO 后备 CBO.zero 正常分拍

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 9.4.1 | 实际NC属性的CBO.zero在首拍正常响应时按零写流程推进 | actual NC，整笔事务无错误，观察首拍的 request/response fire | 本拍零数据、全有效字节及地址偏移正确，复用 MMIO FSM，普通 NC FSM 不启动；响应后继续下一拍 | SQ-CMO-08 | 正向 | `PIN+BIND+RM` |
| 9.4.2 | 实际NC属性的CBO.zero在中间拍正常响应时按零写流程推进 | actual NC，整笔事务无错误，观察中间拍的 request/response fire | 本拍零数据、全有效字节及地址偏移正确，复用 MMIO FSM，普通 NC FSM 不启动；响应后继续下一拍 | SQ-CMO-08 | 正向 | `PIN+BIND+RM` |
| 9.4.3 | 实际NC属性的CBO.zero在末拍正常响应时按零写流程推进 | actual NC，整笔事务无错误，观察末拍的 request/response fire | 末拍零写响应完成后进入写回，整行只完成一次，普通 NC FSM 不启动 | SQ-CMO-08 | 正向 | `PIN+BIND+RM` |
| 9.4.4 | 实际MMIO属性的CBO.zero在首拍正常响应时按零写流程推进 | actual MMIO，整笔事务无错误，观察首拍的 request/response fire | 本拍零数据、全有效字节及地址偏移正确，复用 MMIO FSM，普通 NC FSM 不启动；响应后继续下一拍 | SQ-CMO-08 | 正向 | `PIN+BIND+RM` |
| 9.4.5 | 实际MMIO属性的CBO.zero在中间拍正常响应时按零写流程推进 | actual MMIO，整笔事务无错误，观察中间拍的 request/response fire | 本拍零数据、全有效字节及地址偏移正确，复用 MMIO FSM，普通 NC FSM 不启动；响应后继续下一拍 | SQ-CMO-08 | 正向 | `PIN+BIND+RM` |
| 9.4.6 | 实际MMIO属性的CBO.zero在末拍正常响应时按零写流程推进 | actual MMIO，整笔事务无错误，观察末拍的 request/response fire | 末拍零写响应完成后进入写回，整行只完成一次，普通 NC FSM 不启动 | SQ-CMO-08 | 正向 | `PIN+BIND+RM` |


### 9.5 NC 或 MMIO 后备 CBO.zero 错误分拍

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 9.5.1 | 实际NC零写在首拍仅Denied时转异常写回 | actual NC CBO.zero，错误明确发生于首拍，前序拍正常且无更早错误，本拍 denied=1、corrupt=0 | 本错误拍转 s_wb，不继续后续零写拍；SAF 优先 | SQ-CMO-09 | 正向异常 | `PIN+BIND+RM` |
| 9.5.2 | 实际NC零写在首拍仅Corrupt时转异常写回 | actual NC CBO.zero，错误明确发生于首拍，前序拍正常且无更早错误，本拍 denied=0、corrupt=1 | 本错误拍转 s_wb，不继续后续零写拍；仅置 HWE 路径 | SQ-CMO-09 | 正向异常 | `PIN+BIND+RM` |
| 9.5.3 | 实际NC零写在首拍Denied与Corrupt同时时转异常写回 | actual NC CBO.zero，错误明确发生于首拍，前序拍正常且无更早错误，本拍 denied=1、corrupt=1 | 本错误拍转 s_wb，不继续后续零写拍；SAF 优先 | SQ-CMO-09 | 正向异常 | `PIN+BIND+RM` |
| 9.5.4 | 实际NC零写在中间拍仅Denied时转异常写回 | actual NC CBO.zero，错误明确发生于中间拍，前序拍正常且无更早错误，本拍 denied=1、corrupt=0 | 本错误拍转 s_wb，不继续后续零写拍；SAF 优先 | SQ-CMO-09 | 正向异常 | `PIN+BIND+RM` |
| 9.5.5 | 实际NC零写在中间拍仅Corrupt时转异常写回 | actual NC CBO.zero，错误明确发生于中间拍，前序拍正常且无更早错误，本拍 denied=0、corrupt=1 | 本错误拍转 s_wb，不继续后续零写拍；仅置 HWE 路径 | SQ-CMO-09 | 正向异常 | `PIN+BIND+RM` |
| 9.5.6 | 实际NC零写在中间拍Denied与Corrupt同时时转异常写回 | actual NC CBO.zero，错误明确发生于中间拍，前序拍正常且无更早错误，本拍 denied=1、corrupt=1 | 本错误拍转 s_wb，不继续后续零写拍；SAF 优先 | SQ-CMO-09 | 正向异常 | `PIN+BIND+RM` |
| 9.5.7 | 实际NC零写在末拍仅Denied时转异常写回 | actual NC CBO.zero，错误明确发生于末拍，前序拍正常且无更早错误，本拍 denied=1、corrupt=0 | 本错误拍转 s_wb，不继续后续零写拍；SAF 优先 | SQ-CMO-09 | 正向异常 | `PIN+BIND+RM` |
| 9.5.8 | 实际NC零写在末拍仅Corrupt时转异常写回 | actual NC CBO.zero，错误明确发生于末拍，前序拍正常且无更早错误，本拍 denied=0、corrupt=1 | 本错误拍转 s_wb，不继续后续零写拍；仅置 HWE 路径 | SQ-CMO-09 | 正向异常 | `PIN+BIND+RM` |
| 9.5.9 | 实际NC零写在末拍Denied与Corrupt同时时转异常写回 | actual NC CBO.zero，错误明确发生于末拍，前序拍正常且无更早错误，本拍 denied=1、corrupt=1 | 本错误拍转 s_wb，不继续后续零写拍；SAF 优先 | SQ-CMO-09 | 正向异常 | `PIN+BIND+RM` |
| 9.5.10 | 实际MMIO零写在首拍仅Denied时转异常写回 | actual MMIO CBO.zero，错误明确发生于首拍，前序拍正常且无更早错误，本拍 denied=1、corrupt=0 | 本错误拍转 s_wb，不继续后续零写拍；SAF 优先 | SQ-CMO-09 | 正向异常 | `PIN+BIND+RM` |
| 9.5.11 | 实际MMIO零写在首拍仅Corrupt时转异常写回 | actual MMIO CBO.zero，错误明确发生于首拍，前序拍正常且无更早错误，本拍 denied=0、corrupt=1 | 本错误拍转 s_wb，不继续后续零写拍；仅置 HWE 路径 | SQ-CMO-09 | 正向异常 | `PIN+BIND+RM` |
| 9.5.12 | 实际MMIO零写在首拍Denied与Corrupt同时时转异常写回 | actual MMIO CBO.zero，错误明确发生于首拍，前序拍正常且无更早错误，本拍 denied=1、corrupt=1 | 本错误拍转 s_wb，不继续后续零写拍；SAF 优先 | SQ-CMO-09 | 正向异常 | `PIN+BIND+RM` |
| 9.5.13 | 实际MMIO零写在中间拍仅Denied时转异常写回 | actual MMIO CBO.zero，错误明确发生于中间拍，前序拍正常且无更早错误，本拍 denied=1、corrupt=0 | 本错误拍转 s_wb，不继续后续零写拍；SAF 优先 | SQ-CMO-09 | 正向异常 | `PIN+BIND+RM` |
| 9.5.14 | 实际MMIO零写在中间拍仅Corrupt时转异常写回 | actual MMIO CBO.zero，错误明确发生于中间拍，前序拍正常且无更早错误，本拍 denied=0、corrupt=1 | 本错误拍转 s_wb，不继续后续零写拍；仅置 HWE 路径 | SQ-CMO-09 | 正向异常 | `PIN+BIND+RM` |
| 9.5.15 | 实际MMIO零写在中间拍Denied与Corrupt同时时转异常写回 | actual MMIO CBO.zero，错误明确发生于中间拍，前序拍正常且无更早错误，本拍 denied=1、corrupt=1 | 本错误拍转 s_wb，不继续后续零写拍；SAF 优先 | SQ-CMO-09 | 正向异常 | `PIN+BIND+RM` |
| 9.5.16 | 实际MMIO零写在末拍仅Denied时转异常写回 | actual MMIO CBO.zero，错误明确发生于末拍，前序拍正常且无更早错误，本拍 denied=1、corrupt=0 | 本错误拍转 s_wb，不继续后续零写拍；SAF 优先 | SQ-CMO-09 | 正向异常 | `PIN+BIND+RM` |
| 9.5.17 | 实际MMIO零写在末拍仅Corrupt时转异常写回 | actual MMIO CBO.zero，错误明确发生于末拍，前序拍正常且无更早错误，本拍 denied=0、corrupt=1 | 本错误拍转 s_wb，不继续后续零写拍；仅置 HWE 路径 | SQ-CMO-09 | 正向异常 | `PIN+BIND+RM` |
| 9.5.18 | 实际MMIO零写在末拍Denied与Corrupt同时时转异常写回 | actual MMIO CBO.zero，错误明确发生于末拍，前序拍正常且无更早错误，本拍 denied=1、corrupt=1 | 本错误拍转 s_wb，不继续后续零写拍；SAF 优先 | SQ-CMO-09 | 正向异常 | `PIN+BIND+RM` |


### 9.6 CBO.zero 的 NoPending 与 WFI 观察边界

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 9.6.1 | 实际NC零写正常结束后记录WFI仍被阻塞的源码行为 | actual NC CBO.zero 全部拍正常完成且随后请求 WFI，未有其他事务恢复 noPending | 正常 CBO.zero response 分支不恢复 noPending；即使 FSM 经写回和 scommit 回 idle，noPending 仍为零且 wfiSafe 可保持阻塞；仅作源码观察边界 | SQ-CMO-10 | 源码观察边界 | `BIND+FULL` |
| 9.6.2 | 实际MMIO零写正常结束后记录WFI仍被阻塞的源码行为 | actual MMIO CBO.zero 全部拍正常完成且随后请求 WFI，未有其他事务恢复 noPending | 正常 CBO.zero response 分支不恢复 noPending；即使 FSM 经写回和 scommit 回 idle，noPending 仍为零且 wfiSafe 可保持阻塞；仅作源码观察边界 | SQ-CMO-10 | 源码观察边界 | `BIND+FULL` |
| 9.6.3 | 实际NC零写在首拍仅Denied后记录WFI阻塞 | actual NC CBO.zero 在首拍 denied=1、corrupt=0，随后 wfiReq=1，未有其他恢复 noPending 的事件 | error beat 提前进入 s_wb，但不恢复 noPending；核对 noPending=0 及 wfiSafe 阻塞，不将其当作已签署的正常 WFI 完成功能 | SQ-CMO-11 | 源码观察边界 | `BIND+FULL` |
| 9.6.4 | 实际NC零写在首拍仅Corrupt后记录WFI阻塞 | actual NC CBO.zero 在首拍 denied=0、corrupt=1，随后 wfiReq=1，未有其他恢复 noPending 的事件 | error beat 提前进入 s_wb，但不恢复 noPending；核对 noPending=0 及 wfiSafe 阻塞，不将其当作已签署的正常 WFI 完成功能 | SQ-CMO-11 | 源码观察边界 | `BIND+FULL` |
| 9.6.5 | 实际NC零写在首拍Denied与Corrupt同时后记录WFI阻塞 | actual NC CBO.zero 在首拍 denied=1、corrupt=1，随后 wfiReq=1，未有其他恢复 noPending 的事件 | error beat 提前进入 s_wb，但不恢复 noPending；核对 noPending=0 及 wfiSafe 阻塞，不将其当作已签署的正常 WFI 完成功能 | SQ-CMO-11 | 源码观察边界 | `BIND+FULL` |
| 9.6.6 | 实际NC零写在中间拍仅Denied后记录WFI阻塞 | actual NC CBO.zero 在中间拍 denied=1、corrupt=0，随后 wfiReq=1，未有其他恢复 noPending 的事件 | error beat 提前进入 s_wb，但不恢复 noPending；核对 noPending=0 及 wfiSafe 阻塞，不将其当作已签署的正常 WFI 完成功能 | SQ-CMO-11 | 源码观察边界 | `BIND+FULL` |
| 9.6.7 | 实际NC零写在中间拍仅Corrupt后记录WFI阻塞 | actual NC CBO.zero 在中间拍 denied=0、corrupt=1，随后 wfiReq=1，未有其他恢复 noPending 的事件 | error beat 提前进入 s_wb，但不恢复 noPending；核对 noPending=0 及 wfiSafe 阻塞，不将其当作已签署的正常 WFI 完成功能 | SQ-CMO-11 | 源码观察边界 | `BIND+FULL` |
| 9.6.8 | 实际NC零写在中间拍Denied与Corrupt同时后记录WFI阻塞 | actual NC CBO.zero 在中间拍 denied=1、corrupt=1，随后 wfiReq=1，未有其他恢复 noPending 的事件 | error beat 提前进入 s_wb，但不恢复 noPending；核对 noPending=0 及 wfiSafe 阻塞，不将其当作已签署的正常 WFI 完成功能 | SQ-CMO-11 | 源码观察边界 | `BIND+FULL` |
| 9.6.9 | 实际NC零写在末拍仅Denied后记录WFI阻塞 | actual NC CBO.zero 在末拍 denied=1、corrupt=0，随后 wfiReq=1，未有其他恢复 noPending 的事件 | error beat 提前进入 s_wb，但不恢复 noPending；核对 noPending=0 及 wfiSafe 阻塞，不将其当作已签署的正常 WFI 完成功能 | SQ-CMO-11 | 源码观察边界 | `BIND+FULL` |
| 9.6.10 | 实际NC零写在末拍仅Corrupt后记录WFI阻塞 | actual NC CBO.zero 在末拍 denied=0、corrupt=1，随后 wfiReq=1，未有其他恢复 noPending 的事件 | error beat 提前进入 s_wb，但不恢复 noPending；核对 noPending=0 及 wfiSafe 阻塞，不将其当作已签署的正常 WFI 完成功能 | SQ-CMO-11 | 源码观察边界 | `BIND+FULL` |
| 9.6.11 | 实际NC零写在末拍Denied与Corrupt同时后记录WFI阻塞 | actual NC CBO.zero 在末拍 denied=1、corrupt=1，随后 wfiReq=1，未有其他恢复 noPending 的事件 | error beat 提前进入 s_wb，但不恢复 noPending；核对 noPending=0 及 wfiSafe 阻塞，不将其当作已签署的正常 WFI 完成功能 | SQ-CMO-11 | 源码观察边界 | `BIND+FULL` |
| 9.6.12 | 实际MMIO零写在首拍仅Denied后记录WFI阻塞 | actual MMIO CBO.zero 在首拍 denied=1、corrupt=0，随后 wfiReq=1，未有其他恢复 noPending 的事件 | error beat 提前进入 s_wb，但不恢复 noPending；核对 noPending=0 及 wfiSafe 阻塞，不将其当作已签署的正常 WFI 完成功能 | SQ-CMO-11 | 源码观察边界 | `BIND+FULL` |
| 9.6.13 | 实际MMIO零写在首拍仅Corrupt后记录WFI阻塞 | actual MMIO CBO.zero 在首拍 denied=0、corrupt=1，随后 wfiReq=1，未有其他恢复 noPending 的事件 | error beat 提前进入 s_wb，但不恢复 noPending；核对 noPending=0 及 wfiSafe 阻塞，不将其当作已签署的正常 WFI 完成功能 | SQ-CMO-11 | 源码观察边界 | `BIND+FULL` |
| 9.6.14 | 实际MMIO零写在首拍Denied与Corrupt同时后记录WFI阻塞 | actual MMIO CBO.zero 在首拍 denied=1、corrupt=1，随后 wfiReq=1，未有其他恢复 noPending 的事件 | error beat 提前进入 s_wb，但不恢复 noPending；核对 noPending=0 及 wfiSafe 阻塞，不将其当作已签署的正常 WFI 完成功能 | SQ-CMO-11 | 源码观察边界 | `BIND+FULL` |
| 9.6.15 | 实际MMIO零写在中间拍仅Denied后记录WFI阻塞 | actual MMIO CBO.zero 在中间拍 denied=1、corrupt=0，随后 wfiReq=1，未有其他恢复 noPending 的事件 | error beat 提前进入 s_wb，但不恢复 noPending；核对 noPending=0 及 wfiSafe 阻塞，不将其当作已签署的正常 WFI 完成功能 | SQ-CMO-11 | 源码观察边界 | `BIND+FULL` |
| 9.6.16 | 实际MMIO零写在中间拍仅Corrupt后记录WFI阻塞 | actual MMIO CBO.zero 在中间拍 denied=0、corrupt=1，随后 wfiReq=1，未有其他恢复 noPending 的事件 | error beat 提前进入 s_wb，但不恢复 noPending；核对 noPending=0 及 wfiSafe 阻塞，不将其当作已签署的正常 WFI 完成功能 | SQ-CMO-11 | 源码观察边界 | `BIND+FULL` |
| 9.6.17 | 实际MMIO零写在中间拍Denied与Corrupt同时后记录WFI阻塞 | actual MMIO CBO.zero 在中间拍 denied=1、corrupt=1，随后 wfiReq=1，未有其他恢复 noPending 的事件 | error beat 提前进入 s_wb，但不恢复 noPending；核对 noPending=0 及 wfiSafe 阻塞，不将其当作已签署的正常 WFI 完成功能 | SQ-CMO-11 | 源码观察边界 | `BIND+FULL` |
| 9.6.18 | 实际MMIO零写在末拍仅Denied后记录WFI阻塞 | actual MMIO CBO.zero 在末拍 denied=1、corrupt=0，随后 wfiReq=1，未有其他恢复 noPending 的事件 | error beat 提前进入 s_wb，但不恢复 noPending；核对 noPending=0 及 wfiSafe 阻塞，不将其当作已签署的正常 WFI 完成功能 | SQ-CMO-11 | 源码观察边界 | `BIND+FULL` |
| 9.6.19 | 实际MMIO零写在末拍仅Corrupt后记录WFI阻塞 | actual MMIO CBO.zero 在末拍 denied=0、corrupt=1，随后 wfiReq=1，未有其他恢复 noPending 的事件 | error beat 提前进入 s_wb，但不恢复 noPending；核对 noPending=0 及 wfiSafe 阻塞，不将其当作已签署的正常 WFI 完成功能 | SQ-CMO-11 | 源码观察边界 | `BIND+FULL` |
| 9.6.20 | 实际MMIO零写在末拍Denied与Corrupt同时后记录WFI阻塞 | actual MMIO CBO.zero 在末拍 denied=1、corrupt=1，随后 wfiReq=1，未有其他恢复 noPending 的事件 | error beat 提前进入 s_wb，但不恢复 noPending；核对 noPending=0 及 wfiSafe 阻塞，不将其当作已签署的正常 WFI 完成功能 | SQ-CMO-11 | 源码观察边界 | `BIND+FULL` |


## 10. 异常、向量反馈与重定向恢复

依据：原文第 14 节；`StoreQueue.scala:68-145,230-246,1363-1417,1471-1533`，`LSQWrapper.scala:187-190`，`MemBlock.scala:401-410`。

共同条件与说明：StaCfg 是 Store 地址类异常选择集合；ExceptionBuffer 保存最老异常的地址元数据。VLS 指向量 Load/Store 异常。向量反馈的条目提交更新与异常源接收是两个独立接收路径，不能混为一个检查。


### 10.1 异常来源资格

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 10.1.1 | S1端口0单独产生合法Store异常候选 | 仅S1端口0提供有效且未被 redirect 过滤的请求，StaCfg 选择出的异常非零 | 该源成为 candidate，经过源寄存器与最老仲裁后保存对应异常元数据 | SQ-EXC-01 | 正向异常 | `BIND+FULL` |
| 10.1.2 | S1端口1单独产生合法Store异常候选 | 仅S1端口1提供有效且未被 redirect 过滤的请求，StaCfg 选择出的异常非零 | 该源成为 candidate，经过源寄存器与最老仲裁后保存对应异常元数据 | SQ-EXC-01 | 正向异常 | `BIND+FULL` |
| 10.1.3 | S2端口0单独产生合法Store异常候选 | 仅S2端口0提供有效且未被 redirect 过滤的请求，StaCfg 选择出的异常非零 | 该源成为 candidate，经过源寄存器与最老仲裁后保存对应异常元数据 | SQ-EXC-01 | 正向异常 | `BIND+FULL` |
| 10.1.4 | S2端口1单独产生合法Store异常候选 | 仅S2端口1提供有效且未被 redirect 过滤的请求，StaCfg 选择出的异常非零 | 该源成为 candidate，经过源寄存器与最老仲裁后保存对应异常元数据 | SQ-EXC-01 | 正向异常 | `BIND+FULL` |
| 10.1.5 | 向量FLUSH端口0单独产生合法Store异常候选 | 仅向量FLUSH端口0提供有效且未被 redirect 过滤的请求，StaCfg 选择出的异常非零 | 该源成为 candidate，经过源寄存器与最老仲裁后保存对应异常元数据 | SQ-EXC-01 | 正向异常 | `BIND+FULL` |
| 10.1.6 | 向量FLUSH端口1单独产生合法Store异常候选 | 仅向量FLUSH端口1提供有效且未被 redirect 过滤的请求，StaCfg 选择出的异常非零 | 该源成为 candidate，经过源寄存器与最老仲裁后保存对应异常元数据 | SQ-EXC-01 | 正向异常 | `BIND+FULL` |
| 10.1.7 | 特殊事务写回端口单独产生合法Store异常候选 | 仅特殊事务写回端口提供有效且未被 redirect 过滤的请求，StaCfg 选择出的异常非零 | 该源成为 candidate，经过源寄存器与最老仲裁后保存对应异常元数据 | SQ-EXC-01 | 正向异常 | `BIND+FULL` |
| 10.1.8 | 正常特殊事务写回不成为异常候选 | MMIO/CMO 正常成功写回且 StaCfg 选择出的异常为零 | 即使特殊写回 source valid，也不成为有效异常 candidate | SQ-EXC-01 | 正向异常 | `BIND+FULL` |


### 10.2 异常年龄仲裁与保持

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 10.2.1 | 同拍多个异常源选择 ROB 年龄最老者 | 多个源同拍有效，robIdx 不同且均未被过滤 | 按环形 ROB 年龄选择最老，不按物理端口顺序替代年龄 | SQ-EXC-02 | 正向异常 | `BIND+RM` |
| 10.2.2 | 同一 ROB 的多个异常选择 UopIdx 最小者 | 多个源属于同一 robIdx，但 uopIdx 不同 | 选择 uopIdx 较小的异常 | SQ-EXC-02 | 正向异常 | `BIND+RM` |
| 10.2.3 | 完全同身份异常按静态来源顺序确定 | 多个源的 robIdx 与 uopIdx 完全相同 | 相同 robIdx/uopIdx 时按 S1→S2→vector FLUSH→special writeback→held request 顺序优先，同组低索引优先；获选负载不混合 | SQ-EXC-02 | 正向异常 | `BIND+RM` |
| 10.2.4 | 相邻拍异常仍保持全局最老记录 | 两拍相邻输入不同年龄异常 | 新老请求共同仲裁，最终保存年龄最老者 | SQ-EXC-02 | 正向异常 | `BIND+RM` |
| 10.2.5 | 已保持的异常与新源竞争时不丢失最老者 | ExceptionBuffer 已有 held request，本拍又有 candidate | held request 与新源共同比较，最老有效异常保留 | SQ-EXC-02 | 正向异常 | `BIND+RM` |


### 10.3 S1、S2 与调试异常

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 10.3.1 | S1 禁止地址有效更新时仍可产生异常候选 | 非 vector S1 non-miss，合法 StaCfg exception 非零，updateAddrValid=0 | S1 异常仍可入候选，但不把条目标成普通 address-ready | SQ-EXC-03 | 正向异常 | `BIND+FULL` |
| 10.3.2 | S1 允许地址有效更新时同时保留异常候选 | 非 vector S1 non-miss，合法 StaCfg exception 非零，updateAddrValid=1 | 地址更新与异常候选资格分别正确处理 | SQ-EXC-03 | 正向异常 | `BIND+FULL` |
| 10.3.3 | S2 的断点异常位3有效时进入对应异常源 | 合法 S1 owner 后，S2 满足回填资格（前拍同 lane S1 valid 且 non-miss，本拍 updateAddrValid=1，isvec=0）且 hasException=1，顶层可见 exceptionVec[3]=1，af=0 | 该 S2 source 携带对应异常位进入 ExceptionBuffer 候选，身份与前一拍 S1 一致 | SQ-EXC-04 | 正向异常 | `BIND+FULL` |
| 10.3.4 | S2 的Store地址非对齐异常位6有效时进入对应异常源 | 合法 S1 owner 后，S2 满足回填资格（前拍同 lane S1 valid 且 non-miss，本拍 updateAddrValid=1，isvec=0）且 hasException=1，顶层可见 exceptionVec[6]=1，af=0 | 该 S2 source 携带对应异常位进入 ExceptionBuffer 候选，身份与前一拍 S1 一致 | SQ-EXC-04 | 正向异常 | `BIND+FULL` |
| 10.3.5 | S2 的Store页故障位15有效时进入对应异常源 | 合法 S1 owner 后，S2 满足回填资格（前拍同 lane S1 valid 且 non-miss，本拍 updateAddrValid=1，isvec=0）且 hasException=1，顶层可见 exceptionVec[15]=1，af=0 | 该 S2 source 携带对应异常位进入 ExceptionBuffer 候选，身份与前一拍 S1 一致 | SQ-EXC-04 | 正向异常 | `BIND+FULL` |
| 10.3.6 | S2 的硬件错误位19有效时进入对应异常源 | 合法 S1 owner 后，S2 满足回填资格（前拍同 lane S1 valid 且 non-miss，本拍 updateAddrValid=1，isvec=0）且 hasException=1，顶层可见 exceptionVec[19]=1，af=0 | 该 S2 source 携带对应异常位进入 ExceptionBuffer 候选，身份与前一拍 S1 一致 | SQ-EXC-04 | 正向异常 | `BIND+FULL` |
| 10.3.7 | S2 的Store客户机页故障位23有效时进入对应异常源 | 合法 S1 owner 后，S2 满足回填资格（前拍同 lane S1 valid 且 non-miss，本拍 updateAddrValid=1，isvec=0）且 hasException=1，顶层可见 exceptionVec[23]=1，af=0 | 该 S2 source 携带对应异常位进入 ExceptionBuffer 候选，身份与前一拍 S1 一致 | SQ-EXC-04 | 正向异常 | `BIND+FULL` |
| 10.3.8 | S2 的 Af 单独建立 Store Access Fault | 合法 S1 owner 后，S2 满足回填资格且 hasException=1、af=1 | 以独立 af 写入 SAF 位；不依赖顶层不存在的 Re exceptionVec[7] 输入 | SQ-EXC-04 | 正向异常 | `BIND+FULL` |
| 10.3.9 | 纯 DebugMode 触发时无写排空并在后端检查调试陷入 | S1 trigger 为 DebugMode，S2 hasException=1，但 exceptionVec/af 均为零 | SQ no-write drain，不强制 ExceptionBuffer 更新；在 ROB/CSR 检查 debug trap | SQ-EXC-05 | 正向异常 | `FULL` |
| 10.3.10 | 已提交标量缓存异常排空后释放资源 | scalar cacheable exception 已提交并按合法路径排空 | entry 最终释放，不形成真实内存写，异常终点按后端生命周期检查 | SQ-EXC-06 | 正向异常 | `FULL+BIND` |


### 10.4 向量提交与异常反馈

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 10.4.1 | 匹配的 COMMIT 反馈置向量提交标志 | vector COMMIT 的 robIdx/uopIdx 匹配 allocated live entry | 对应 vecMbCommit 置位，该 COMMIT 不形成异常源 | SQ-VEC-01 | 正向 | `BIND+FULL` |
| 10.4.2 | 匹配的 FLUSH 反馈分别更新条目和异常候选 | vector FLUSH 匹配 live entry，携带合法 StaCfg exception | matching entry 可置 vecMbCommit，同时反馈负载独立进入异常源 | SQ-VEC-02 | 正向异常 | `BIND+FULL` |
| 10.4.3 | ROB 身份不匹配的反馈不提交当前条目 | feedback robIdx 与当前 live entry 不同 | 不置当前 entry 的 vecMbCommit；若为自身合法异常 FLUSH，其异常候选资格另判 | SQ-VEC-03 | 协议非法 | `RM+BIND` |
| 10.4.4 | Uop 身份不匹配的反馈不提交当前条目 | feedback robIdx 相同但 uopIdx 不同 | 不置当前 entry 的 vecMbCommit；不将 entry 不匹配等同于异常源必被拒绝 | SQ-VEC-03 | 协议非法 | `RM+BIND` |
| 10.4.5 | SQ 索引错误但 ROB/Uop 碰撞时由检查器报错 | feedback sqIdx 错误，但 robIdx/uopIdx 碰撞 live entry | RM 报身份合同错误；RTL 此处不校验 sqIdx，不能期待自动隔离 | SQ-VEC-04 | 协议非法 | `RM+BIND` |
| 10.4.6 | 旧代次反馈与当前 ROB/Uop 碰撞时由检查器报错 | feedback 来自旧 generation，但 robIdx/uopIdx 碰撞当前 live entry | RM 报旧代次反馈，不把可能的 vecMbCommit 更新当作合法覆盖 | SQ-VEC-04 | 协议非法 | `RM+BIND` |


### 10.5 向量异常标志生命周期

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 10.5.1 | 非最后异常 Flow 排空时建立向量异常标志 | 尚无 vecExceptionFlag，非最后 vector exception flow 满足 enq.fire&&sqNeedDeq，且本拍未同时结束该指令 | vecExceptionFlag 记录对应 ROB，后续同指令 flow 不形成真实写 | SQ-VEC-05 | 正向异常 | `BIND+FULL` |
| 10.5.2 | 同 ROB 最后 Flow 无新增异常也能清除标志 | vecExceptionFlag 有效，同 ROB vecLastFlow 满足 enq.fire&&sqNeedDeq，最后 flow 自身无异常 | 清 vecExceptionFlag，不要求最后 flow 再带异常 | SQ-VEC-05 | 正向异常 | `BIND+FULL` |
| 10.5.3 | 同 ROB 最后 Flow 带异常排空后清除标志 | vecExceptionFlag 有效，同 ROB vecLastFlow 带异常并完成有效排空 | 清除该指令的异常标志，不将旧标志泄漏给后续指令 | SQ-VEC-05 | 正向异常 | `BIND+FULL` |


### 10.6 双路向量末尾判定

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 10.6.1 | 双路同ROB且第二路LastFlow为0时判定结束状态 | 两路 DataBuffer enq 均 fire，robIdx 相等，lane1 vecLastFlow=0 | vecCommitLastFlow=0，按第二路是否最后 Flow 判定，不仅看 lane0 | SQ-VEC-06 | 正向 | `BIND` |
| 10.6.2 | 双路同ROB且第二路LastFlow为1时判定结束状态 | 两路 DataBuffer enq 均 fire，robIdx 相等，lane1 vecLastFlow=1 | vecCommitLastFlow=1，按第二路是否最后 Flow 判定，不仅看 lane0 | SQ-VEC-06 | 正向 | `BIND` |
| 10.6.3 | 双路不同ROB且第二路无异常时不依赖其LastFlow判定结束 | 两路 DataBuffer enq 均 fire、robIdx 不同，lane1 exceptionValid=0，vecLastFlow 任意（0/1均覆盖） | vecCommitLastFlow=1；第二路无异常时两个 LastFlow 取值具有同一结果，不漏掉 vecLastFlow=1 | SQ-VEC-06 | 正向 | `BIND` |
| 10.6.4 | 双路不同ROB且第二路异常为1和LastFlow为0时判定结束状态 | 两路 enq 均 fire、robIdx 不同，lane1 exceptionValid=1、vecLastFlow=0 | vecCommitLastFlow=0，对应是否仍有第二条指令的异常 Flow 未排空 | SQ-VEC-06 | 正向 | `BIND` |
| 10.6.5 | 双路不同ROB且第二路异常为1和LastFlow为1时判定结束状态 | 两路 enq 均 fire、robIdx 不同，lane1 exceptionValid=1、vecLastFlow=1 | vecCommitLastFlow=1，对应是否仍有第二条指令的异常 Flow 未排空 | SQ-VEC-06 | 正向 | `BIND` |
| 10.6.6 | 只有首路排空且LastFlow为0时判定结束状态 | lane0 enq.fire=1、lane1 enq.fire=0，lane0 vecLastFlow=0 | vecCommitLastFlow=0，只由实际 fire 的 lane0 判定 | SQ-VEC-06 | 正向 | `BIND` |
| 10.6.7 | 只有首路排空且LastFlow为1时判定结束状态 | lane0 enq.fire=1、lane1 enq.fire=0，lane0 vecLastFlow=1 | vecCommitLastFlow=1，只由实际 fire 的 lane0 判定 | SQ-VEC-06 | 正向 | `BIND` |


### 10.7 Redirect 的条目取消边界

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 10.7.1 | 普通 Redirect 取消命中的未提交年轻条目 | 无向量异常标志，普通 redirect 使未 committed entry 满足 needFlush | 取消该 entry，按 T0/T1/T2 恢复规则回退尾指针 | SQ-REDIR-01 | 正向 | `PIN+BIND` |
| 10.7.2 | 普通 Redirect 保留已提交条目 | redirect 年龄范围涉及某已 committed entry | 不取消该已提交 entry，后续按原 owner 排空 | SQ-REDIR-01 | 正向 | `PIN+BIND` |
| 10.7.3 | 向量异常标志有效时只取消严格更年轻的条目 | vecExceptionFlag 有效，未提交 entry 的 ROB 严格晚于 redirect ROB | 命中严格年龄取消条件，不使用会误删 faulting flow 的边界 | SQ-REDIR-02 | 正向 | `BIND+FULL` |
| 10.7.4 | 向量异常标志有效时保留同 ROB 必需 Flow | vecExceptionFlag 有效，未提交 entry 与 redirect ROB 相同 | 不按严格更年轻条件取消，保留 faulting vector 指令必需的排空 flow | SQ-REDIR-02 | 正向 | `BIND+FULL` |
| 10.7.5 | VLS 异常对队列和异常缓冲使用各自 Redirect | 发生合法 VLS exception redirect | SQ/MAB 接收 flushAfterRedirect，ExceptionBuffer 接收原始 brqRedirect/flush，不能用一份改写 redirect 覆盖两类接收方 | SQ-REDIR-03 | 正向 | `FULL+BIND` |
| 10.7.6 | VLS 恢复同时清旧异常地址并保留必要 Flow | 同 ROB 的旧 ExceptionBuffer request 与待排空 SQ flow 并存，发生 VLS redirect | 清除旧异常地址记录，SQ 同时保留必须排空的 faulting flow | SQ-REDIR-04 | 修复回归 | `FULL+BIND` |


### 10.8 Redirect 后迟到输入约束

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 10.8.1 | Redirect后迟到S2事务被检查器判为非法 | redirect 取消旧 owner 后 adapter 仍注入其S2 token | RM 报 stale identity/generation，排除正常覆盖；这些 receiver 没有统一的硬件代次隔离保证 | SQ-REDIR-05 | 协议非法 | `RM+BIND` |
| 10.8.2 | Redirect后迟到data事务被检查器判为非法 | redirect 取消旧 owner 后 adapter 仍注入其data token | RM 报 stale identity/generation，排除正常覆盖；这些 receiver 没有统一的硬件代次隔离保证 | SQ-REDIR-05 | 协议非法 | `RM+BIND` |
| 10.8.3 | Redirect后迟到mask事务被检查器判为非法 | redirect 取消旧 owner 后 adapter 仍注入其mask token | RM 报 stale identity/generation，排除正常覆盖；这些 receiver 没有统一的硬件代次隔离保证 | SQ-REDIR-05 | 协议非法 | `RM+BIND` |
| 10.8.4 | Redirect后迟到vector feedback事务被检查器判为非法 | redirect 取消旧 owner 后 adapter 仍注入其vector feedback token | RM 报 stale identity/generation，排除正常覆盖；这些 receiver 没有统一的硬件代次隔离保证 | SQ-REDIR-05 | 协议非法 | `RM+BIND` |


### 10.9 Redirect 与外部事务排空

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 10.9.1 | Redirect不把已发出的MMIO事务重归属新条目 | 原MMIO request 已 fire，事务尚待 response/writeback 时发生 redirect | 按该通道 FSM 和原 owner 排空，不把外部响应关联到复用后的新 SQ entry | SQ-REDIR-06 | 正向 | `FULL+RM` |
| 10.9.2 | Redirect不把已发出的CMO事务重归属新条目 | 原CMO request 已 fire，事务尚待 response/writeback 时发生 redirect | 按该通道 FSM 和原 owner 排空，不把外部响应关联到复用后的新 SQ entry | SQ-REDIR-06 | 正向 | `FULL+RM` |
| 10.9.3 | Redirect不把已发出的NC事务重归属新条目 | 原NC request 已 fire，事务尚待 response/writeback 时发生 redirect | 按该通道 FSM 和原 owner 排空，不把外部响应关联到复用后的新 SQ entry | SQ-REDIR-06 | 正向 | `FULL+RM` |
| 10.9.4 | Redirect 命中 MAB req阶段Owner后下一拍清空控制状态 | MAB 位于 req 阶段，req_valid=1 且当前 req.uop.robIdx.needFlush(redirect)=1，或对应 s2_needRevoke=1 | 下一拍 bufferState=s_idle、req_valid=0、curPtr=0、unSentStores=0、unWriteStores=0；globalException/globalUncache/isCrossPage/globalMMIO/globalNC/globalMemBackTypeMM 清零；crossPageCanDeq=0、crossPageWithHit=0、withSamePtr=0，splitStoreReq.valid 与 scalar/vector writeBack.valid 均为零；取消当拍若已有外部终点请求，由 ROB/VMergeBuffer/异常缓冲按身份和 redirect 过滤，不仅凭 SQ slot 释放推断已回收 | SQ-REDIR-07 | 正向 | `FULL+BIND` |
| 10.9.5 | Redirect 命中 MAB resp阶段Owner后下一拍清空控制状态 | MAB 位于 resp 阶段，req_valid=1 且当前 req.uop.robIdx.needFlush(redirect)=1，或对应 s2_needRevoke=1 | 下一拍 bufferState=s_idle、req_valid=0、curPtr=0、unSentStores=0、unWriteStores=0；globalException/globalUncache/isCrossPage/globalMMIO/globalNC/globalMemBackTypeMM 清零；crossPageCanDeq=0、crossPageWithHit=0、withSamePtr=0，splitStoreReq.valid 与 scalar/vector writeBack.valid 均为零；取消当拍若已有外部终点请求，由 ROB/VMergeBuffer/异常缓冲按身份和 redirect 过滤，不仅凭 SQ slot 释放推断已回收 | SQ-REDIR-07 | 正向 | `FULL+BIND` |
| 10.9.6 | Redirect 命中 MAB wb阶段Owner后下一拍清空控制状态 | MAB 位于 wb 阶段，req_valid=1 且当前 req.uop.robIdx.needFlush(redirect)=1，或对应 s2_needRevoke=1 | 下一拍 bufferState=s_idle、req_valid=0、curPtr=0、unSentStores=0、unWriteStores=0；globalException/globalUncache/isCrossPage/globalMMIO/globalNC/globalMemBackTypeMM 清零；crossPageCanDeq=0、crossPageWithHit=0、withSamePtr=0，splitStoreReq.valid 与 scalar/vector writeBack.valid 均为零；取消当拍若已有外部终点请求，由 ROB/VMergeBuffer/异常缓冲按身份和 redirect 过滤，不仅凭 SQ slot 释放推断已回收 | SQ-REDIR-07 | 正向 | `FULL+BIND` |
| 10.9.7 | Redirect 命中 MAB block阶段Owner后下一拍清空控制状态 | MAB 位于 block 阶段，req_valid=1 且当前 req.uop.robIdx.needFlush(redirect)=1，或对应 s2_needRevoke=1 | 下一拍 bufferState=s_idle、req_valid=0、curPtr=0、unSentStores=0、unWriteStores=0；globalException/globalUncache/isCrossPage/globalMMIO/globalNC/globalMemBackTypeMM 清零；crossPageCanDeq=0、crossPageWithHit=0、withSamePtr=0，splitStoreReq.valid 与 scalar/vector writeBack.valid 均为零；取消当拍若已有外部终点请求，由 ROB/VMergeBuffer/异常缓冲按身份和 redirect 过滤，不仅凭 SQ slot 释放推断已回收 | SQ-REDIR-07 | 正向 | `FULL+BIND` |


## 11. WFI、状态输出与观测

依据：原文第 15 节；`StoreQueue.scala:1045-1068,1419-1460,1540-1580` 及原文记录的生成 RTL。

共同条件与说明：WFI 是等待中断请求；wfiSafe 由 noPending 许可产生，不能解释为整个 LSQ 已空。性能与 Difftest 信号受构建条件限制。BEU 的 T+2 以 Uncache error 源事件为基准，不直接把 final response fire 当作计时零点。


### 11.1 WFI 安全许可

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 11.1.1 | 无 Pending 时 WFI 在下一拍获得许可 | noPending=1 且 wfiReq=1 | T+1 wfiSafe=1，仅表示该许可条件成立 | SQ-OBS-01 | 正向 | `PIN+BIND` |
| 11.1.2 | MMIO Pending 未结束时 WFI 不获许可 | MMIO 已发请求且 noPending=0，wfiReq=1 | T+1 wfiSafe=0，直到 noPending 被对应合法事件恢复 | SQ-OBS-01 | 正向 | `PIN+BIND` |
| 11.1.3 | CMO Pending 未结束时 WFI 不获许可 | CMO 已发请求且 noPending=0，wfiReq=1 | T+1 wfiSafe=0，不能因普通 SQ 空标志提前许可 | SQ-OBS-01 | 正向 | `PIN+BIND` |
| 11.1.4 | NC Outstanding 本身不等同 WFI 阻塞条件 | 存在 NC outstanding，但 noPending=1，wfiReq=1 | T+1 wfiSafe 可为一；NC 生命周期不修改 noPending，不宣称 LSQ/外部事务全空 | SQ-OBS-01 | 正向 | `PIN+BIND` |


### 11.2 状态输出拍间关联

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 11.2.1 | 出队数量输出对应前一拍源计数 | sqDeqCnt 在相邻周期变化 | sqDeq 按 T+1 对应源计数，不用同拍 sqDeqIsVec/head sideband 误分类 | SQ-OBS-02 | 正向 | `PIN+BIND` |
| 11.2.2 | 队列空输出对应前一拍指针相等条件 | 头尾完整指针的相等关系在相邻周期变化 | sqEmpty 按源空条件 T+1 采样 | SQ-OBS-02 | 正向 | `PIN+BIND` |
| 11.2.3 | 强制写出输出对应前一拍水位及历史状态 | allocated 数量跨越水位，连续采样 force_write | T+1 与水位滞回公式一致，不按同拍占用量直接比较 | SQ-OBS-02 | 正向 | `PIN+BIND` |


### 11.3 占用量性能分桶

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 11.3.1 | 占用低于四分之一时命中第一桶 | perfValidCount < StoreQueueSize/4 | 对应 stq_1_4_valid 源条件为真，生成 perf 输出按 T+2 对齐 | SQ-OBS-03 | 正向 | `PIN+BIND` |
| 11.3.2 | 占用大于四分之一且不超过二分之一时命中第二桶 | StoreQueueSize/4 < perfValidCount <= StoreQueueSize/2 | stq_2_4_valid 在源条件 T+2 对应，不把恰等于四分之一纳入 | SQ-OBS-03 | 正向 | `PIN+BIND` |
| 11.3.3 | 占用大于二分之一且不超过四分之三时命中第三桶 | StoreQueueSize/2 < perfValidCount <= StoreQueueSize*3/4 | stq_3_4_valid 在 T+2 对应 | SQ-OBS-03 | 正向 | `PIN+BIND` |
| 11.3.4 | 占用大于四分之三时命中第四桶 | perfValidCount > StoreQueueSize*3/4 | stq_4_4_valid 在 T+2 对应 | SQ-OBS-03 | 正向 | `PIN+BIND` |
| 11.3.5 | 五十六项配置的占用十四时保留分桶空洞 | StoreQueueSize=56，perfValidCount=14 | 四个 occupancy bucket 均不命中；记录当前比较式边界，不将其误判为第二桶 | SQ-OBS-04 | 源码观察边界 | `PIN+BIND` |


### 11.4 MMIO 性能事件

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 11.4.1 | MMIO 非空闲活动产生对应性能事件 | mmioState 非 idle | perf[0] 在源条件 T+2 对应活动事件 | SQ-OBS-05 | 正向 | `PIN+RM` |
| 11.4.2 | MMIO 请求握手产生对应性能事件 | mmioDoReq 成立 | perf[1] 在源事件 T+2 对应请求 | SQ-OBS-05 | 正向 | `PIN+RM` |
| 11.4.3 | MMIO 写回握手产生成功性能事件 | 合法 mmioStout/vecmmioStout fire，按实际支持端口 | perf[2] 在源事件 T+2 对应写回成功 | SQ-OBS-05 | 正向 | `PIN+RM` |
| 11.4.4 | MMIO 写回背压产生阻塞性能事件 | 有效写回 valid 为一且 ready 为零 | perf[3] 在源事件 T+2 对应写回阻塞 | SQ-OBS-05 | 正向 | `PIN+RM` |


### 11.5 调试构建专属计数

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 11.5.1 | Perf调试构建统计有效条目数量 | enablePerfPrint 构建，改变有效 entry 数 | validEntryCnt 与内部有效占用源一致；标准 standalone 未生成时不要求命中 | SQ-OBS-06 | 源码观察边界 | `BIND+SOURCE` |
| 11.5.2 | Perf调试构建统计已提交条目数量 | enablePerfPrint 构建，改变 committed entry 数 | cmtEntryCnt 与提交至出队边界距离一致 | SQ-OBS-06 | 源码观察边界 | `BIND+SOURCE` |
| 11.5.3 | Perf调试构建统计未提交条目数量 | enablePerfPrint 构建，改变 non-committed entry 数 | nCmtEntryCnt 与入队至提交边界距离一致 | SQ-OBS-06 | 源码观察边界 | `BIND+SOURCE` |
| 11.5.4 | Perf调试构建统计原始虚实地址匹配失败 | enablePerfPrint 构建，改变 vpmaskNotEqual，包括有、无有效 query 的采样周期 | vaddr_match_failed 累计 vpmaskNotEqual 源事件，不额外假定已由 query.valid 限定；标准 RTL 未生成该计数器时不计 closure | SQ-OBS-06 | 源码观察边界 | `BIND+SOURCE` |
| 11.5.5 | Perf调试构建只对有效查询统计真实匹配失败 | enablePerfPrint 构建，有效 query 的 T+1 满足 vpmaskNotEqual，故 vaddrMatchFailed=1 | vaddr_match_really_failed 累计 vaddrMatchFailed，而非所有原始不一致周期；遵守前一拍 query.valid 限定，不计标准 RTL closure | SQ-OBS-06 | 源码观察边界 | `BIND+SOURCE` |


### 11.6 Difftest 专属事件

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 11.6.1 | 完整Difftest构建中普通Store事件关联正确Owner | EnableDifftest=1 的 full-top，普通 Store 合法进入 DataBuffer | pmaStore 与 diffInfo.uop/start/offset 关联实际 DataBuffer owner；不声称 standalone PIN 可见 | SQ-OBS-07 | 源码观察边界 | `FULL+SOURCE` |
| 11.6.2 | 完整Difftest构建中向量Store事件关联正确Flow | EnableDifftest=1 的 full-top，向量 flow 合法进入 DataBuffer | pmaStore 及向量 start/offset、uop 对应当前 flow | SQ-OBS-07 | 源码观察边界 | `FULL+SOURCE` |
| 11.6.3 | 主存后备NC请求仅在合法握手时产生Difftest事件 | EnableDifftest=1，ncReq.fire 且 memBackTypeMM=1 | ncStore 事件及 payload 对应请求 owner，不以 valid 单独计事件 | SQ-OBS-08 | 源码观察边界 | `FULL+SOURCE` |
| 11.6.4 | 主存后备MMIO请求仅在合法握手时产生Difftest事件 | EnableDifftest=1，mmioReq.fire 且 memBackTypeMM=1 | ncStore 事件来自该 MMIO owner，不混用并行 NC payload | SQ-OBS-08 | 源码观察边界 | `FULL+SOURCE` |
| 11.6.5 | CBO.inval完成写回时产生对应Difftest事件 | EnableDifftest=1，合法 CBO.inval 的 mmioStout.fire | CMO inval event 地址和 owner 正确；不计入 standalone RTL 已覆盖 | SQ-OBS-08 | 源码观察边界 | `FULL+SOURCE` |


## 12. 支持范围与协议排除

依据：原文第 16 节；支持限制沿用原文，不引入额外成功路径。


### 12.1 当前未支持的正常路径

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 12.1.1 | 向量MMIO不建立正常成功写回覆盖 | 尝试构造 vector MMIO 正常成功下发 | vecmmioStout.valid 固定为零；只覆盖实际地址分类后的异常转换，不建立成功 sink | SQ-LIMIT-01 | 未支持 | `PIN+FULL` |
| 12.1.2 | 向量NC不建立正常成功请求覆盖 | 尝试构造 vector NC 正常成功下发 | NC FSM 要求非向量；只覆盖异常/direct-complete，不建立正常成功 sink | SQ-LIMIT-02 | 未支持 | `BIND+FULL` |
| 12.1.3 | 非对齐Store不建立直接前递成功覆盖 | Load 年龄窗口中存在需要处理的非对齐 Store | 以 replay/dataInvalid 保证正确性，不建立非对齐直接 forwarding 成功 bin | SQ-LIMIT-03 | 未支持 | `PIN+BIND` |
| 12.1.4 | 非双路SBuffer配置不列入当前向量异常支持范围 | 尝试使用 EnsbufferWidth!=2 处理当前 vector exception 逻辑 | 源码 require(EnsbufferWidth==2)，作为参数支持排除项，不作为可运行正向测试 | SQ-LIMIT-04 | 未支持 | `SOURCE` |


### 12.2 无身份迟到事务排除

| 三级编号 | 具体测试点 | condition | checkpoint | 原始编号 | 分类 | 观察层级 |
|---|---|---|---|---|---|---|
| 12.2.1 | 无Owner的迟到响应不得填充正向覆盖 | response 到达但找不到合法 owner/generation | RM 报协议非法，不放宽匹配条件接受响应 | SQ-LIMIT-05 | 协议非法 | `RM` |
| 12.2.2 | 无Owner的迟到写回不得填充正向覆盖 | writeback 到达但找不到合法 owner/generation | RM 报协议非法，不将旧写回当新事务完成 | SQ-LIMIT-05 | 协议非法 | `RM` |


## 附录 A：原始测试点映射

本表逐一列出原文编号的拆解位置；对应关系检查只能证明原编号未缺失，具体语义是否完整另由独立 review 核对。

| 原始编号 | 新三级编号 |
|---|---|
| SQ-RST-01 | 1.1.1、1.1.2、1.1.3、1.1.4、1.1.5、1.1.6、1.1.7 |
| SQ-RST-02 | 1.1.8 |
| SQ-ENQ-01 | 1.2.1、1.4.1 |
| SQ-ENQ-02 | 1.2.2、1.2.3、1.2.4 |
| SQ-ENQ-03 | 1.2.5、1.2.6 |
| SQ-ENQ-04 | 1.2.7 |
| SQ-ENQ-05 | 1.2.8 |
| SQ-ENQ-06 | 1.3.1、1.3.2 |
| SQ-ENQ-07 | 1.3.3、1.3.4、1.3.5、1.3.6 |
| SQ-ENQ-08 | 1.5.1、1.5.2、1.5.3 |
| SQ-ENQ-09 | 1.4.4、1.4.5、1.4.6、1.4.7 |
| SQ-ENQ-10 | 1.4.2、1.4.3 |
| SQ-PTR-01 | 2.1.1、2.1.2、2.1.3、2.1.4 |
| SQ-PTR-02 | 2.1.5、2.1.6、2.1.7、2.1.8 |
| SQ-PTR-03 | 2.2.1、2.2.2、2.2.3 |
| SQ-PTR-04 | 2.2.4 |
| SQ-PTR-05 | 2.3.1 |
| SQ-PTR-06 | 2.3.2 |
| SQ-PTR-07 | 2.3.3、2.3.4、2.3.5 |
| SQ-PTR-08 | 2.4.1、2.4.2、2.4.3 |
| SQ-RDY-01 | 2.5.1、2.5.2、2.5.3 |
| SQ-RDY-02 | 2.6.1、2.6.2、2.6.3、2.6.4、2.6.5、2.6.6 |
| SQ-RDY-03 | 2.7.1、2.7.2 |
| SQ-RDY-04 | 2.7.3、2.7.4、2.7.5 |
| SQ-RDY-05 | 2.6.7 |
| SQ-WB-01 | 3.1.1 |
| SQ-WB-02 | 3.1.2 |
| SQ-WB-03 | 3.1.3、3.1.4、3.1.5 |
| SQ-WB-04 | 3.1.6 |
| SQ-WB-05 | 3.2.1 |
| SQ-WB-06 | 3.2.2 |
| SQ-WB-07 | 3.2.3、3.2.4 |
| SQ-WB-08 | 3.2.5、3.2.6 |
| SQ-WB-09 | 3.3.1、3.3.2、3.3.3 |
| SQ-WB-10 | 3.3.4、3.3.5、3.3.6、3.3.7、3.3.8、3.3.9 |
| SQ-WB-11 | 3.3.10 |
| SQ-WB-12 | 3.4.1 |
| SQ-WB-13 | 3.4.2、3.4.3 |
| SQ-FWD-01 | 4.1.1 |
| SQ-FWD-02 | 4.1.2、4.1.3 |
| SQ-FWD-03 | 4.2.1、4.2.2、4.2.3 |
| SQ-FWD-04 | 4.2.4、4.2.5 |
| SQ-FWD-05 | 4.3.1 |
| SQ-FWD-06 | 4.3.2 |
| SQ-FWD-07 | 4.4.1、4.4.2 |
| SQ-FWD-08 | 4.4.3 |
| SQ-FWD-09 | 4.5.1 |
| SQ-FWD-10 | 4.5.2 |
| SQ-FWD-11 | 4.5.3 |
| SQ-FWD-12 | 4.5.4 |
| SQ-CMT-01 | 5.1.1 |
| SQ-CMT-02 | 5.1.2、5.1.3 |
| SQ-CMT-03 | 5.1.4 |
| SQ-CMT-04 | 5.1.5 |
| SQ-SB-01 | 5.2.1 |
| SQ-SB-02 | 5.2.2、5.2.3、5.2.4、5.2.5、5.2.6 |
| SQ-SB-03 | 5.2.7 |
| SQ-SB-04 | 5.2.8 |
| SQ-SB-05 | 5.3.1 |
| SQ-SB-06 | 5.3.2 |
| SQ-SB-07 | 5.4.1、5.4.2 |
| SQ-SB-08 | 5.4.3 |
| SQ-SB-09 | 5.4.4、5.4.5 |
| SQ-SB-10 | 5.4.6 |
| SQ-SB-11 | 5.4.7 |
| SQ-SB-12 | 5.3.3、5.3.4 |
| SQ-SB-13 | 5.3.5 |
| SQ-SB-14 | 5.5.1 |
| SQ-SB-15 | 5.5.2、5.5.3 |
| SQ-MA-01 | 6.1.1 |
| SQ-MA-02 | 6.1.2 |
| SQ-MA-03 | 6.1.3 |
| SQ-MA-04 | 6.2.1 |
| SQ-MA-05 | 6.2.2 |
| SQ-MA-06 | 6.2.3 |
| SQ-MA-07 | 6.3.1、6.3.2 |
| SQ-MA-08 | 6.1.4 |
| SQ-MA-09 | 6.3.3、6.3.4 |
| SQ-MA-10 | 6.4.1、6.4.2、6.4.3、6.4.4 |
| SQ-MMIO-01 | 7.1.1 |
| SQ-MMIO-02 | 7.1.2、7.1.3 |
| SQ-MMIO-03 | 7.2.1 |
| SQ-MMIO-04 | 7.2.2 |
| SQ-MMIO-05 | 7.2.3 |
| SQ-MMIO-06 | 7.3.1、7.3.2 |
| SQ-MMIO-07 | 7.4.1 |
| SQ-NC-01 | 8.1.1 |
| SQ-NC-02 | 8.1.2 |
| SQ-NC-03 | 8.2.1 |
| SQ-NC-04 | 8.2.2 |
| SQ-NC-05 | 8.2.3 |
| SQ-NC-06 | 8.2.4 |
| SQ-NC-07 | 8.3.1、8.3.2、8.3.3、8.3.4、8.3.5、8.3.6、8.3.7、8.3.8、8.3.9、8.3.10、8.3.11、8.3.12、8.3.13、8.3.14、8.3.15、8.3.16 |
| SQ-NC-08 | 8.5.1、8.5.2、8.5.3、8.5.4 |
| SQ-NC-09 | 8.4.1 |
| SQ-NC-10 | 8.4.2 |
| SQ-CMO-01 | 9.1.1、9.1.2 |
| SQ-CMO-02 | 9.1.3 |
| SQ-CMO-03 | 9.2.1 |
| SQ-CMO-04 | 9.2.2 |
| SQ-CMO-05 | 9.2.3 |
| SQ-CMO-06 | 9.2.4、9.2.5 |
| SQ-CMO-07 | 9.3.1 |
| SQ-CMO-08 | 9.4.1、9.4.2、9.4.3、9.4.4、9.4.5、9.4.6 |
| SQ-CMO-09 | 9.5.1、9.5.2、9.5.3、9.5.4、9.5.5、9.5.6、9.5.7、9.5.8、9.5.9、9.5.10、9.5.11、9.5.12、9.5.13、9.5.14、9.5.15、9.5.16、9.5.17、9.5.18 |
| SQ-CMO-10 | 9.6.1、9.6.2 |
| SQ-CMO-11 | 9.6.3、9.6.4、9.6.5、9.6.6、9.6.7、9.6.8、9.6.9、9.6.10、9.6.11、9.6.12、9.6.13、9.6.14、9.6.15、9.6.16、9.6.17、9.6.18、9.6.19、9.6.20 |
| SQ-EXC-01 | 10.1.1、10.1.2、10.1.3、10.1.4、10.1.5、10.1.6、10.1.7、10.1.8 |
| SQ-EXC-02 | 10.2.1、10.2.2、10.2.3、10.2.4、10.2.5 |
| SQ-EXC-03 | 10.3.1、10.3.2 |
| SQ-EXC-04 | 10.3.3、10.3.4、10.3.5、10.3.6、10.3.7、10.3.8 |
| SQ-EXC-05 | 10.3.9 |
| SQ-EXC-06 | 10.3.10 |
| SQ-VEC-01 | 10.4.1 |
| SQ-VEC-02 | 10.4.2 |
| SQ-VEC-03 | 10.4.3、10.4.4 |
| SQ-VEC-04 | 10.4.5、10.4.6 |
| SQ-VEC-05 | 10.5.1、10.5.2、10.5.3 |
| SQ-VEC-06 | 10.6.1、10.6.2、10.6.3、10.6.4、10.6.5、10.6.6、10.6.7 |
| SQ-REDIR-01 | 10.7.1、10.7.2 |
| SQ-REDIR-02 | 10.7.3、10.7.4 |
| SQ-REDIR-03 | 10.7.5 |
| SQ-REDIR-04 | 10.7.6 |
| SQ-REDIR-05 | 10.8.1、10.8.2、10.8.3、10.8.4 |
| SQ-REDIR-06 | 10.9.1、10.9.2、10.9.3 |
| SQ-REDIR-07 | 10.9.4、10.9.5、10.9.6、10.9.7 |
| SQ-OBS-01 | 11.1.1、11.1.2、11.1.3、11.1.4 |
| SQ-OBS-02 | 11.2.1、11.2.2、11.2.3 |
| SQ-OBS-03 | 11.3.1、11.3.2、11.3.3、11.3.4 |
| SQ-OBS-04 | 11.3.5 |
| SQ-OBS-05 | 11.4.1、11.4.2、11.4.3、11.4.4 |
| SQ-OBS-06 | 11.5.1、11.5.2、11.5.3、11.5.4、11.5.5 |
| SQ-OBS-07 | 11.6.1、11.6.2 |
| SQ-OBS-08 | 11.6.3、11.6.4、11.6.5 |
| SQ-LIMIT-01 | 12.1.1 |
| SQ-LIMIT-02 | 12.1.2 |
| SQ-LIMIT-03 | 12.1.3 |
| SQ-LIMIT-04 | 12.1.4 |
| SQ-LIMIT-05 | 12.2.1、12.2.2 |

## 附录 B：整理与独立复核记录

| 日期 | 检查者 | 范围 | 结果 |
|---|---|---|---|
| 2026-11-26 | 主 agent 静态结构检查 | 原始编号映射、层级编号唯一性、condition/checkpoint、分类与观察层级继承、文档链接 | 通过：139/139 个原编号已映射，共 330 个末级场景；编号无重复、字段无缺失，分类和观察层级继承一致，链接有效 |
| 2026-11-26 | subagent：storequeue_coverage_review，第一轮 | 逐原编号核对条件、检查项、组合、时序及语义覆盖 | 未通过：发现向量末尾组合遗漏、错误 beat 条件不明确、MAB 回收时序缺失及异常回填描述不具体；已修订 |
| 2026-11-26 | subagent：storequeue_readability_review，第一轮 | 层级、末级拆分粒度、术语和检查项可判定性 | 未通过：要求拆开就绪指针恢复分支、区分匹配失败计数器、明确 MAB 清理、异常优先级、异常位名称及标量数据格式；已修订 |
| 2026-11-26 | subagent：storequeue_coverage_review，第二轮 | 复核首轮问题及修订后的完整映射和语义 | 通过：前轮问题均关闭；指定原文范围内未发现剩余遗漏或影响理解的问题；139/139 个原编号完整映射，330 个末级编号无重复 |
| 2026-11-26 | subagent：storequeue_readability_review，第二轮 | 复核拆解粒度、字段、具体条件与检查内容 | 通过：前轮问题均关闭；三级场景条件及检查内容明确，无需增加第四级；330 个最终点覆盖原文 139/139 个编号，字段无缺失 |

本文只记录测试目标，不代表已新增 testcase、执行 VCS 仿真或命中功能覆盖率。原文记录的历史 review 与动态结果均不等同本次已经重新验证。
