# Compound BOP

**摘要**：当前探索了一套 Compound BOP 机制用来代替香山现有的 PBOP + VBOP。Compound BOP 每次训练最多测试两个 offset，每个 Student 槽有 2048 个 FilterTable Set。主路覆盖率门限取 33%，补充路独有覆盖率门限取 3%，打开 secondChance 机制，issue gate 取 14。完整 RTL SPEC CPU2006 0.3c 相对原始双 BOP，总分由 **23.957358 变为 23.952021 分/GHz（−0.022%）**，BOP 预取请求减少 **6.126%**。按本文列明的表、队列与控制状态计算，相比 PBOP + VBOP 节省 **2.5435 KiB（45.29%）**。

## 背景

L2 收到训练地址 X 后，Best Offset Prefetcher（BOP）尝试预取 X 加上某个偏移（offset）的缓存行。原始双 BOP 已把偏移按大小分给两套 Teacher–Student 学习器。PBOP 在物理地址空间寻找页内短偏移，VBOP 在虚拟地址空间寻找更远、可跨页的偏移。Teacher 轮询所有候选，Student 保存少数历次好候选，通过预测地址与后续需求的匹配情况重新选择。

两套学习器各自保留最近请求表（RR）、延迟队列、覆盖位图和训练入口，各自决定是否发请求。两种偏移即使数值不同，也可能覆盖同一段需求流。独立的 PBOP Student 能估计自己的覆盖，却看不到对方（VBOP）已经覆盖了哪些需求。将两者接到同一个 L2 出口，既要承担重复的存储，又可能付出多一次仲裁、翻译或下级请求的代价。

融合的目标复用已有的组件，降低整体面积开销，同时保留短偏移和长偏移各自解决问题的能力，保证预取的覆盖率。

## 动机与差异化训练

最简单的思路为：将 PBOP 的 offsetList 合并到 VBOP 中，利用 VBOP 的 student 评估多个 offset 覆盖率的特性，加入 degree 参数，即发送预取时选取覆盖率最高的 n 个 offset。想要利用 VBOP 简单替代 PBOP + VBOP，最直接能想到的思路就是使用 degree-2，以期待这两个 offset 能够带来和原始 PBOP + VBOP 一样的覆盖率。

但 degree-2 方案相比原始的双 BOP 覆盖率下降非常严重。以 `bwaves_13153` 为例，原始双 BOP 主要配合使用 +32（V） 和 +2（P）。早期简单合并的 degree-2 方案一次也没发出这两个 offset，转而选择 +8、+10、+5 等中间距离。主要是由以下描述的 offset 重叠与 PV 两个 list 差异化的问题导致的。

如果两个偏移预测的需求高度重合，例如顺序访问模式下 VBOP 发 128，PBOP 发 16，可以考虑只让 VBOP 发送。反之如果重合度不高，可以考虑让 PBOP 和 VBOP 一起发送来获得更高的覆盖率。GEM5 记录的十个敏感切片中，PBOP 与 VBOP 经常能够学到各自不相互覆盖的 offset 模式，**指示我们需要考虑 offset 选取时不能只看单一 offset 自身的覆盖率，也应该结合考虑多个 offset 之间不重叠的覆盖率。**

简单地将 PBOP offset 和 VBOP offset 合并为一个整体，并复用所有原有 VBOP 的逻辑，会导致所有短 offset（PBOP 的 offsetList）也经过 300 拍的 delayQueue 才更新 student FilterTable（在原始 PBOP 中并没有这样的要求），使得预取覆盖率就从 **75.66% 降至 72.58%**（按切片权重）。这说明 PBOP 的短 offset 和 VBOP 的长 offset 具备不同的特性，应该差异化对待：

- **PBOP 优先覆盖页内机会。** 相邻 demand 间隔可能很短，即使预取没赶在 demand 前填入 L2，也可能已经开始取数据，即使是 late prefetch，也确实降低了一部分 demand 访存延迟。PBOP 的短 offsetList 可以寻找这样的机会，追求页内覆盖率最大化。
- **VBOP 同时追求及时性与覆盖。** 大偏移可更早发起请求，也可能走错方向。V Student 等基地址经过 300 cycle DelayQueue 后才把预测目标计入覆盖表。后来的 demand 若仍能命中，说明这个候选在训练中的及时性不错。VBOP 的大 offsetList 让它有能力追求更高的及时性，且有不错的覆盖率

PBOP 和 VBOP 虽然主体思路和训练逻辑是一致的，仍然有一些细节上的区别，例如 PBOP 的 student 不接入 300 cycle delayQueue 的延迟、PBOP 与 VBOP 的 badScore 也不相同，所以后续的设计中，虽然整体融合为一个 BOP，但针对 PBOP 和 VBOP 的两个 offsetList，具体的操作仍然需要有细微的区分，不能直接简单地消除这个差异。

## 方案

### 整体架构

![Compound BOP 架构图](images/compound-bop-architecture.svg)

Compound BOP 将原来两套 BOP 中功能相同的部分合并，包括训练入口、Teacher、RR Table 和 DelayQueue。PBOP 与 VBOP 的 offsetList 都由同一个 Teacher 扫描，使用同一个 RR Table 计算 score。Student 也共用一套 FilterTable 访问逻辑，但每个候选 offset 仍然保存自己的预测记录。

合并后仍然保留 P 和 V 两组 offset。P 组对应原 PBOP 的短 offset，V 组对应原 VBOP 的长 offset。两组 offset 的主要区别体现在 Student 训练时机上。P 组在收到当前训练地址后立即记录预测地址，V 组则在训练地址经过 300 cycle DelayQueue 后再记录预测地址。DelayQueue 中成熟的地址同时用于更新 RR Table。这样可以保留 PBOP 对 late prefetch 的覆盖能力，同时要求 VBOP 选出的长 offset 具备一定的及时性。P 和 V 都使用 VA 训练，也都允许产生跨页预取。

每个 phase 结束时，Student 根据每个 offset 的覆盖率选出 primary，并在另一组 offset 中判断是否需要选出 extra。

由于 V 组在 Student 中接入的是 DelayQueue 的训练，因此有 300 cycle Student 中的 FilterTable 是看不到 V 的训练更新，导致最终评估出来的 V 组的覆盖率基本都会比 P 组低，直接按照最高覆盖率确定 primary 会对 V 组产生不公平的情况。于是加入了 secondChance 机制，用于处理 P offset 覆盖率较高，但 V offset 可能具有更好及时性的情况。最终选出的一个或两个 offset 经过各自的 issue gate 后生成预取请求。

### Teacher 训练

Teacher 将 P 和 V 的 offsetList 合并成一张候选表，并为每个 offset 保留所属的 P/V 标记。对于训练地址 X，Teacher 查询 RR Table 中是否出现过 X-O。如果查询命中，offset O 的 score 加一。

当前共有 72 个 V offset 和 37 个 P offset。RR Table 分成 4 个 bank，每个训练请求最多测试 `maxTestNum=2` 个 offset。如果两个 offset 访问同一个 bank，本次只测试第一个，第二个留到后续训练请求继续测试。这样不需要增加 RR Table 的读端口，也能够在没有 bank 冲突时提高 Teacher 的扫描速度。

所有 offset 扫描一次称为一个 round。一个 phase 最多进行 33 个 round，如果最高 score 提前达到 24，也可以在当前 round 结束后提前结束 phase。phase 结束时，Teacher 分别检查 P 组和 V 组中 score 最高的 offset。P 组最高 score 大于 0、V 组最高 score 大于 2 时，才将对应 offset 送入 Student 候选池。Teacher 同时保留全局最高 score 的 offset。Student 没有选出有效 primary 时，只有全局最高 score 大于 2，才使用这个 offset 作为备选方案，否则本次训练没有可选的预取 offset。

### Student 训练

Student 中保留 2 个 V 候选槽和 6 个 P 候选槽。Teacher 每个 phase 选出的 P/V offset 会更新到对应的候选槽中。P 和 V 分开保存候选，是为了避免数量更多的短 offset 将长 offset 全部替换掉。

每个候选槽都有一份 2048 项的 FilterTable。对于候选 offset i，Student 将预测地址写入对应的 FilterTable，后续 demand 命中该位置时，认为 offset i 覆盖了这次 demand。P 候选使用当前训练地址生成预测地址，V 候选使用经过 DelayQueue 的训练地址生成预测地址。

Student 统计两类信息。

- `C(i)` 表示 offset i 覆盖的 demand 数量。
- `M(j|i)` 表示 offset i 没有覆盖，但 offset j 能够覆盖的 demand 数量。

`C(i)` 用于选择 primary。`M(j|i)` 用于判断已经选择 i 以后，再发送 j 能够增加多少覆盖率。两个统计都使用当前 phase 的训练请求数量 N 作为分母。

FilterTable 使用 hash 后的地址索引，两个不同地址可能落到同一个位置。因此 Student 有时会把没有预测到的 demand 也统计为命中。当前每个候选使用 2048 项 FilterTable，primary 阈值设置为 33%，用来过滤覆盖率较低以及主要由 hash 冲突产生的候选。

### Primary 和 extra 的选择

phase 结束时，Student 先比较所有有效候选的 `C(i)`，选取覆盖率最高的 offset i。只有 `C(i)/N >= 33%` 时，offset i 才可以成为 primary。如果所有候选都没有达到 33%，则检查 Teacher 的备选 offset，其 score 大于 2 时选择这个 offset，否则本次不选择 offset。

primary 选出后，extra 只从另一组 offset 中选择。

- primary 属于 P 组时，在 V 组中选择 `M(j|i)` 最大的 offset。
- primary 属于 V 组时，在 P 组中选择 `M(j|i)` 最大的 offset。

只有 `M(j|i)/N >= 3%` 时，offset j 才会被选为 extra。这个判断关注的是 extra 能够增加的覆盖率，而不是 extra 自身的覆盖率。两个 offset 即使各自覆盖率都很高，如果它们覆盖的是同一批 demand，也只会选出 primary。选中的 primary 和 extra 还要分别通过 P/V issue gate，之后才会生成预取请求。

### secondChance

只按照覆盖率选择 primary 时，P offset 更容易胜出。P 组不经过 DelayQueue，能够统计到更多距离较近的 demand。V offset 即使能够更早发出预取，也可能因为和 P offset 覆盖的 demand 高度重合，作为 extra 时无法达到 3% 的额外覆盖率。

secondChance 用来重新判断这种情况。当 primary 属于 P 组时，先找到 V 组中自身覆盖率最高的 Vbest。Vbest 满足以下两个条件时，将 Vbest 改为 primary。这里检查的是 Vbest 自身作为 P 组的 extra 时的覆盖情况。

- `C(Vbest)/N >= 33%`
- `M(Vbest|P)/N < 3%`

第二个条件主要是说，P 的 primary offset 能够大量覆盖 V 的 extra Vbest offset，此时若无 secondChance，V 的 Vbest offset 会被过滤掉，可以联想流式访存场景，V 总是会被过滤掉，最终退化为 P 一直在发。但是我们仍然需要 V 的及时性，所以这里即给了 Vbest offset 一个“第二次”机会，只要它自身的覆盖率高于 33%，即可获得 secondChance 成为 primary。这里的设计给 V 的 secondChance 条件比较宽松，更好的做法应该是根据 V 的实际及时性预取表现来判断到底要不要给 secondChance，但本方案还没有考虑这种复杂性。

翻转后，原来的 P primary 成为 extra，再使用反方向的 `M(P|Vbest)` 判断 P 是否还能额外覆盖 3% 的 demand。如果达到 3%，同时发送 V 和 P，否则只发送 V。

例如一个 phase 有 100 次 demand。P 覆盖 57 次，Vbest 覆盖 55 次，其中 54 次重合。如果选择 P 作为 primary，V 只能增加 1 次覆盖，因此无法作为 extra。如果选择 V 作为 primary，P 还能增加 3 次覆盖，此时发送 V 和 P。若 P 只能增加 2 次覆盖，则最终只发送 V。

### Offset 更新与预取发送

每个 phase 结束时，Teacher 产生新的 P/V 候选，Student 使用刚结束 phase 的覆盖率更新候选槽。相同 offset 已经在候选池中时继续保留，新 offset 优先进入空槽。没有空槽时，先替换 confidence 最低的候选。confidence 相同时，再比较上一 phase 的覆盖率。下一 phase 使用更新后的候选重新统计覆盖率。

P 和 V 各有一个 issue gate，用来避免某一组 Teacher 长期无法找到有效 offset 时仍持续发送预取。issue gate 的取值范围为 0 到 15。Teacher 在一个 phase 找到有效 offset 时，计数减 1，否则加 2。只有计数小于 14 时，该组 offset 才允许发送。

通过 primary、extra、secondChance 和 issue gate 后，P/V 分别进入 8 项请求 buffer。目标地址未跨页时直接使用当前物理页号，跨页时通过 TLB 和 PMP 检查。两个 offset 产生相同目标时只保留 primary。BOP 流量统计使用最终从请求 buffer 发出并被 L2 接受的预取请求数量。

### 主要参数

| 模块 | 参数 | 当前设置 |
|---|---|---|
| offset | 缓存行大小、offset 位宽 | 64 B、9 bit 有符号数 |
| P offsetList | 页内短 offset | 37 项，包含 ±1、±2、±3、±4、±5、±6、±8、±9、±10、±12、±15、±16、±18、±20、±24、±25、±27、±30 和 −32 |
| V offsetList | 长 offset | 72 项，范围 −256 到 +250，包含 +32 |
| Teacher | RR Table、bank、每次测试数 | 256 项、4 bank、`maxTestNum=2` |
| Teacher phase | round、score | `roundMax=33`、`scoreMax=24` |
| Student 候选 | V/P 候选槽 | V 2 项、P 6 项 |
| DelayQueue | 深度、延迟 | 16 项、300 cycle，用于更新 RR Table 和 V Student 训练 |
| FilterTable | 每个候选的表项 | 2048 项 |
| 选择阈值 | primary、extra | 33%、3% |
| secondChance | 是否打开 | 打开 |
| issue gate | 发出阈值 | 14 |
| 请求 buffer | V/P 深度 | 各 8 项 |

## GEM5 实验

### 完整 SPEC CPU2006 结果

早期先在 GEM5 上验证 Compound BOP 是否能够代替 PBOP + VBOP。原始双 BOP 的 SPEC CPU2006 分数为 22.930199。初始 Compound BOP 的分数为 22.948302，相对提升 0.0789%，BOP 预取请求减少 5.40%。这说明合并结构本身不会必然造成性能下降，但 offset 的训练和选择参数仍然需要继续调整。

在 16 个敏感切片上进行参数搜索后，选出两组配置回到完整 0.3c 测试。`trial_0168` 使用单测试配置，分数为 22.952753。`trial_0149` 使用双测试配置，分数为 22.971454，相对原始双 BOP 提升 0.1799%。两组配置除了每次测试的 offset 数量，还同时调整了 round、score 和 Student 参数，因此这组结果比较的是两套完整配置。RTL 最终采用表现更好的 `trial_0149` 参数，其中 `maxTestNum=2`。

| 配置 | SPEC2006/GHz | 相对原始双 BOP |
|---|---:|---:|
| 原始双 BOP | 22.930199 | 基准 |
| 初始 Compound BOP | 22.948302 | +0.0789% |
| `trial_0168`，单测试配置 | 22.952753 | +0.0984% |
| `trial_0149`，双测试配置 | 22.971454 | +0.1799% |

### FilterTable 和 phase 长度探索

`maxTestNum` 会改变完成一个 round 所需要的训练请求数量。每次测试更多 offset 时，Teacher 更快结束 round 和 phase，Student 用来统计覆盖率的训练请求也会减少。FilterTable 中写入的地址数量和 hash 冲突率会随之变化，因此同一个 primary 阈值在不同 phase 长度下并不完全等价。

在 6 个敏感切片上，以 `maxTestNum=2`、每个候选 2048 项 FilterTable、primary 33% 为基准，得到以下结果。

| maxTestNum | FilterTable 项数 | primary 阈值 | IPC 变化 | BOP 请求变化 |
|---:|---:|---:|---:|---:|
| 2 | 2048 | 33% | 基准 | 基准 |
| 2 | 1024 | 33% | +0.043% | −0.34% |
| 4 | 2048 | 33% | +0.199% | −29.48% |
| 4 | 2048 | 25% | +0.266% | −14.20% |
| 4 | 2048 | 20% | +0.133% | −1.80% |
| 4 | 1024 | 33% | +0.360% | −12.99% |
| 4 | 1024 | 25% | −0.080% | −3.43% |

这些短切片结果没有显示一个对所有配置都适用的 primary 阈值。增加 `maxTestNum` 后，保持 33% 会显著减少预取请求。降低阈值可以恢复一部分请求，但不同切片对流量和性能的反应不一致。FilterTable 减半也会改变 hash 冲突率，不能只根据表面积选择阈值。

phase 长度决定何时重新训练和更换 offset。较短的 phase 能更快跟随 pattern 变化，但也会减少 Student 评估每个候选的样本数量。

## RTL 实验

RTL 实验代码位于 [XSCache `codex/compound-bop-delivery` 分支](https://github.com/OpenXiangShan/XSCache/tree/codex/compound-bop-delivery)。

完整 RTL 实验使用 SPEC CPU2006 gcc16 0.3c，共包含 55 个输入和 145 个切片。性能按照各切片权重计算。BOP 流量同样先在每个输入内部按切片权重归一化，再将所有输入的结果相加。统计对象是 BOP 出口实际被 L2 接受的预取请求。

| 方案 | SPEC2006/GHz | 性能相对双 BOP | BOP 预取请求 | 流量相对双 BOP |
|---|---:|---:|---:|---:|
| 原始双 BOP | 23.957358 | 基准 | 15,858,681.7 | 基准 |
| Compond 非 FIFO，primary 3% extra 0% | 23.958088 | +0.003% | 15,711,997.7 | −0.925% |
| Compond 非 FIFO，primary 3% extra 3% | 23.854882 | −0.428% | 12,055,306.7 | −23.983% |
| **Compond 非 FIFO，primary 33% extra 3%** | **23.952021** | **−0.022%** | **14,887,247.6** | **−6.126%** |
| Compond 非 FIFO，primary 38% extra 3% | 23.904555 | −0.220% | 14,250,421.6 | −10.141% |
| Compond 非 FIFO，primary 43% extra 3% | 23.905435 | −0.217% | 13,632,905.6 | −14.035% |
| Teacher test FIFO，primary 33% | 23.913079 | −0.185% | 14,687,353.5 | −7.386% |
| Teacher test FIFO，primary 33%，FilterTable 1024 项 | 23.847686 | −0.458% | 15,433,789.1 | −2.679% |

本次 0.3c 回归中，33% primary 阈值配置相对原始双 BOP 的 SPEC CPU2006 分数变化为 −0.022%，BOP 预取请求减少 6.126%。将 primary 阈值提高到 38% 或 43% 可以继续降低流量，但这两组回归中的性能下降扩大到约 0.22%。

FIFO 机制指的是 Teacher scoreTable 在 test score 时，如果当前 cycle 因为 RR bank 冲突而没有发出的，就使用一个 FIFO 来保存这些 test 请求，等下一个 cycle 再 test，使每个训练请求能够完成更多数量的 offset test。它将 6 个短切片中每个 round 所需的训练请求从约 63.4 个降到 55.0 个，但完整 0.3c 的分数下降 0.185%。继续将 FilterTable 从 2048 项减半到 1024 项后，性能和流量都没有改善。因此最终选择不使用 Teacher test FIFO，并保留 2048 项 FilterTable。

## 硬件开销

以下结果按照 RTL 实验中最优结果对应的配置中保存的表项、队列和状态位进行估算。不计入组合逻辑、SRAM 外围、时钟树和布线，最终物理面积和时序仍需要通过综合确认。

| 结构 | 原始双 BOP（bit / KiB） | 33% Compound BOP（bit / KiB） |
|---|---:|---:|
| RR Table 的 tag 与 valid | 6,656 / 0.8125 | 3,328 / 0.4062 |
| Student FilterTable | 32,768 / 4.0000 | 16,384 / 2.0000 |
| FilterTable 行 valid | 512 / 0.0625 | 256 / 0.0312 |
| Teacher offset score | 545 / 0.0665 | 545 / 0.0665 |
| Teacher 控制状态 | 94 / 0.0115 | 55 / 0.0067 |
| Student 候选池 | 500 / 0.0610 | 288 / 0.0352 |
| extra 覆盖率计数 | 0 / 0.0000 | 288 / 0.0352 |
| 样本计数、已选 offset 和 issue gate | 52 / 0.0063 | 44 / 0.0054 |
| DelayQueue | 1,744 / 0.2129 | 966 / 0.1179 |
| 训练队列 | 1,234 / 0.1506 | 617 / 0.0753 |
| 请求 buffer | 1,902 / 0.2322 | 2,400 / 0.2930 |
| **合计** | **46,007 / 5.6161** | **25,171 / 3.0726** |

存储位节省主要来自两部分。共享 RR Table 减少 3328 bit，Student FilterTable 和行 valid 减少 16,640 bit。Compound BOP 新增了 extra 覆盖率统计，并为 P 和 V 各保留 8 项请求 buffer，因此请求 buffer 相比原始双 BOP 增加 498 bit。

33% 对应版本中，表内存储结构合计减少 20,836 bit，即每个 L2 BOP 实例减少 2.5435 KiB，下降 45.29%。这个比例表示 RTL 存储位的估算结果，不等同于综合后的物理面积比例。

## 结论

Compound BOP 共享了原 PBOP 和 VBOP 中重复的 Teacher、RR Table、DelayQueue 和 FilterTable，同时保留 P/V offsetList 在 Student 训练时机上的区别。primary 根据 offset 自身覆盖率选择，extra 根据它在 primary 之外还能覆盖多少 demand 决定，secondChance 用来避免长 offset 因为和短 offset 高度重合而失去发送机会。

当前最终配置使用 `maxTestNum=2`、每个候选 2048 项 FilterTable、primary 33%、extra 3%，打开 secondChance，不使用 Teacher test FIFO。本次完整 RTL SPEC CPU2006 0.3c 回归中，分数相对原始双 BOP 变化为 −0.022%，BOP 预取请求减少 6.126%。按 33% CI 对应 RTL 的存储位估算，每个实例减少 2.5435 KiB，下降 45.29%。
