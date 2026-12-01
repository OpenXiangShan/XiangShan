# 公共队列组独立静态复查记录

日期：2026-11-29；版本：V2；工作树分支：`mem_ut_uvm_v2`。本轮是作者完成之后的独立复查，只修改分析文档和修正目录，未修改Scala、RTL、UVM、脚本或构建文件。

## 范围与核验方法

复查 `LsqWrapper`、`LoadQueue`、`StoreQueue`、`Sbuffer`、`DCacheWrapper`、`Uncache` 六份模块文件和原 `scalar_catalog.json` 对应560条记录，包括原有552条有效、8条排除。逐项按实际当前Verilog模块端口核对名称、方向、位宽、位选，再按Scala的赋值、父级实际接线和合法事务路径核对中文含义、有效门控、可达性及事务归属。

`valid`表示事件出现，只有存在真实`ready`时才以`valid && ready`表示接收。当前输入不能与缺少响应有效位的旧响应拼接；不能用当前队首属性解释寄存后的历史出队计数。顶层MemBlock reset与被观察模块自身reset均为0才采集，排除未知值。覆盖条件与数据/协议正确性的独立检查分别描述。

共享 `scalar_catalog.json` 未由本reviewer直接改写。333条原记录的改动字段已交付 `common_queues_fixes.json`，6条新增记录交付 `common_queues_additions.json`；六份Markdown已按这些改动同步。主agent合并两份文件后，六模块应为566条：545条有效、21条排除。

## 真实发现与关闭情况

|发现|原问题及修正|静态依据|
|---|---|---|
|分配事件过度声称完成|LSQ入口仅有有效分配申请，redirect还可取消；将LSQ-01与LSQ-02改为申请出现，不把它们称为完成分配。区分needAlloc[0]的load和[1]的store。|LSQWrapper.scala:172–184；VirtualLoadQueue.scala:95–105；StoreQueue.scala:370–390；生成LsqWrapper.sv实际无enq.canAccept端口。|
|store发布年龄过度声称|LoadQueue职责和四个store地址/数据发布条目去掉“较老”。只用valid不能证明该store相对某一load的年龄关系。|LoadQueue.scala:317–320；LSQWrapper.scala:234–235实际直连发布入口。|
|出队计数与向量类型错拍|SQ_DEQ_VEC原称“报告向量store出队”；计数是RegNext结果，类型来自当前已推进的队首，两者并非同批。保留原ID并排除正向分母，未以同拍代理条件冒充原场景。LQ/SQ数量条目统一改成“出队数量报告”。|StoreQueue.scala:340–353、1184；StoreQueue.sv:40553、53306、59698–59699；VirtualLoadQueue.scala:145–153。|
|向量反馈名称缺乏语义|feedback_0是FLUSH清理标志，0表示未要求清理、1表示要求清理；不称为Cache命中。StoreQueue实际保留feedback_1即COMMIT，新增2路×2值共4条。LoadQueue无bit1，不补造。|VecBundle.scala:171–180、229–230；VMergeBuffer.scala:119–121；StoreQueue.sv:293–310；LoadQueue.sv:73、88。|
|不支持的向量NC返回仍被计分|LSQ与LQ的ncOut属性分类中，isvec=1、is128bit=1共12条排除。当前合法路径向量uncache置访问故障，标量NC未对齐置异常；UncacheBuffer不接受带异常报告，不能生成这些返回。有效执行报告ldin或replay仍可携带这些属性，未连带排除。|LoadUnit.scala:606、731–734、1225–1229、1350、1425；LoadQueueUncache.scala:362–365；VSplit.scala:469只发布active flow。|
|vecValid被误读为向量类型|Sbuffer接收vecValid=0片段还可来自标量异常，不统称“无效向量空操作”。CLASS与相关SQ行改成“允许/抑制实际字节写入”。wline只称整行写标志，只有含vecValid条件才称有效整行写。|StoreQueue.scala:1261、1321–1333；Sbuffer.scala:471–481。|
|SQ满被误读为物理全满|sqFull表示下一批分配admission不足，界限为StoreQueueSize-LSQStEnqWidth。LSQ-19既有6条保持排除，但不再单凭此条件断言非法；redirect取消仍需完整协议核验。|StoreQueue.scala:293、369、420、1562；LsqWrapper.sv输出io_sqFull真实存在。|
|重放原因只有数字、CLASS名称只有字段|将LSQ/LQ共66个原因条目按11种实际原因给出中文名称；逐lane保留。CLASS按标量/向量、PBMT MMIO、NC、128位访问标志、完整store转发、实际字节写入、整行标志分别解释。未标记MMIO/NC不被错误命名为“可缓存成功”。|LoadQueueReplay.scala:37–77；LoadUnit.scala:1261–1277、1439–1448、1625–1641。|
|s2_mq_nack名称过窄|原“miss队列拒绝”还可能包括取消、写回冲突、B转T权限升级占位失败；改为缺失或权限升级路径重试报告。|dcache/loadpipe/LoadPipe.scala:530。|
|miss=0被误读为成功|DCache load0的valid且miss=0只表示没报告缓存行缺失，还可能同时要求其他重试；改为“读取响应未报告缓存行缺失”。|LoadPipe.scala:465–472，miss与replay独立产生。|
|异步错误含义过宽|Uncache busError只在store对应D返回denied/corrupt时上报，改名为非缓存store总线错误。load错误仍由有效LSQ响应观察。|Uncache.scala:477–479；Uncache.sv:4500–4503。|
|两路输入只留一总仓|SB-02原备注建议按同/不同行分类但没有独立目标，补充2个有效写片段同拍接收的同一行/不同行条件。没有宣称内部合并已经完成。|Sbuffer.scala:320–322；当前64字节行，实际addr[47:6]比较。|
|编码与名称可读性|将原子命令数字改为交换、LR、SC、加/逻辑/大小比较、32/64/128位比较交换；将CMO 0/1/2解释为清洁/刷新/失效。StoreQueue提交数量明确为标量store。|CacheConstants.scala:27–57；AtomicsUnit.scala:500–526；package.scala:590–594；StoreQueue.scala:174、844。|

## 六模块结论

|模块|复查后记录|结论与关键边界|
|---|---|---|
|LsqWrapper|177：165有效、12排除|通过。needAlloc分路、load/store回填、有效顺序查询、重放出口、Sbuffer/Uncache/CMO交接均对应真实端口；无虚构ready。原6个admission负面点与6个NC返回属性点排除。|
|LoadQueue|174：168有效、6排除|通过。允许本任务显式展开的二级边界，仅观察该模块外部IO；store发布不推断年龄，计数不推断同事务；6个NC返回属性点排除。|
|StoreQueue|88：87有效、1排除|通过。补4个COMMIT反馈分类，正确区分FLUSH；跨页控制只按本地报告命名；错拍向量出队原始目标排除。|
|Sbuffer|34：34有效|通过。vecValid与wline含义正确；补两路同/不同行2条；满、空、排空输出保留其寄存报告含义。|
|DCacheWrapper|65：63有效、2排除|通过。load0有resp_valid，load1/2缺该位的裸miss仍排除；延迟错误位自带有效门控但不与本拍resp_valid强绑；MSHR有效结果与对应位同拍可组合。|
|Uncache|28：28有效|通过。真实D接口无ready，不补造；ID映射以自身valid采集；响应有真实ready；转发查询只统计当前输入。|

## 静态检查与边界

- 合并修正后的566个ID唯一，全部保留原ID；6个新增ID唯一。
- 所有condition引用均在对应生成Verilog模块端口声明中存在；位选和比较位宽合法。
- 所有本地condition均无prev、内部寄存器/FSM、历史模板、省略表达式或虚构ready。
- 六份模块文件包含各自全部ID和完全一致的条件；新增端口已加入文档的真实端口方向/位宽表。
- 实际父级接线核对：MemBlock内四个直接实例引用的正式条件端口没有常量绑死；LQ/SQ的分配valid确由父级needAlloc门控。Uncache响应经过真实PipelineRegModule_6，其ready不能因LsqWrapper内部ready为常量而被错误删除。
- `git diff --check`通过；修正目录和模块正文无替换字符，说明性正文为中文。

本轮六模块独立静态review通过，无已知未关闭项。没有运行动态仿真，没有实现覆盖模型，也不声称所有可达条件已在波形中命中。现有少量独立属性分类可能与通用事件重复，保留稳定ID用于测试点追溯，不将重复记录解释成不同事务数量。静态排除针对当前合法生成配置，不改变RTL接口确实存在这一事实。

## 主agent跨模块合并复核补充

将LoadUnit已排除的cause5不可达事实沿实际直连传播至LSQ和LQ，额外排除LSQ-04_01_{0,1,2}_5_0、LQ_CAUSE_{0,1,2}_5共6条。证据：LoadUnit.sv:1870-1889无cause5分支，1915、4439产生恒0输出；MemBlock和LsqWrapper逐lane直连。原566条计数是本组初次review时快照，当前以catalog_audit和正式catalog为准。2026-11-29由module_vector独立核实并关闭：逐一读取生成LoadUnit.sv优先编码，所有可选11位结果的位5均为0，且后续只与有效门控相与；MemBlock.sv:21104–21105、21252–21253、21400–21401逐lane直连LSQ，LsqWrapper.sv:2335–2336、2476–2477、2617–2618继续直连LoadQueue，链路没有其他注入源。六条正式catalog状态均已为excluded，与上游不可达事实一致。仅作静态确认，无未关闭项，未运行仿真。

## 最终合并状态

本文保留审查当时的交付记录和数量快照；所列修正与新增已全部合并至正式源 catalog，不再等待合并。最终分母与关闭状态见 [复查总记录](review_summary.md)，后续修订以最终树复查记录为准。
