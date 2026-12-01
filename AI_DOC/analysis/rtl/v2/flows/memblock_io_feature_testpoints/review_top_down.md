# 自顶向下特性分解独立复查

日期：2026-11-29；版本：V2；审查者：module_vector。对象是 `memblock_top_down.md`、`top_down_mapping.json`，输入五个catalog冻结为2449条：2392 active、57 excluded。先审已就绪的本方向，再读取另一方向，未参与作者原始顶层分析。

## 结论与方法

修正后独立静态复查通过，没有未关闭的实质发现。12个一级特性由请求接入、读写、翻译保护、依赖重放、跨界、原子、缓存、维护、非缓存排空、异常、向量与预取职责形成，向量与预取各自独立，未把24模块名称当一级功能。103个典型叶子分布全部一级，均4级，最大5级约束满足；2392个有效源ID各有一次主归属。

逐例把完整层次condition还原为源catalog表达式核对，允许补采样复位门控及冗余括号，不允许改变功能表达式。顶层、直接实例和唯一例外LQ/SQ的真实端口、实例适用范围、位宽和分级reset均核对。真实模块直连可称当前交接；流水分隔、历史reservation、CAS收齐和前后阶段事务归属仍为独立正确性检查，不被同拍valid冒充。

## 发现、修正与依据

|原问题|修正|依据及意义|
|---|---|---|
|LDU_CACHE_CMD_2/3明确预取命令仍主归标量|移入预取；普通读命令与裸Cache请求归共享Cache服务|CacheConstants.scala:27–33、LoadUnit.scala:408–412。裸请求可混合普通读、向量片段或预取；只有明确命令时认预取。|
|SMA非空、redirect并发因toVecSplit名称误归向量|非空归公共跨界，redirect并发归异常清理|StoreMisalignBuffer.scala:199的empty只是!req_valid，并不包含isvec；接口名字不等于事务类型。|
|STU-01裸标量store/HSV/CBO共同入口被当维护专属|移回读写入口功能，保留共享入口边界|StoreUnit的stin真实入口承载多类操作，具体CBO编码另有独立目标。裸fire不能区分CBO。|
|转发、快速重试、回滚和L2提示散入标量交付|按实际事件移到依赖/重放|LoadUnit当前查询、fast_rep、rollback及LQ hint是供数和重新执行接口；不把请求报告命名为结果完成。|
|NC/MMIO字段及返回仍散入标量|归非缓存/设备；取消数量与延后redirect归异常；Sbuffer片段流控归队列/资源|条件仍沿用源定义，没有通过重新分类增加类型判断。明确共享执行报告不能冒称标量独占。|
|PTW input6来自SMS但遗漏预取专题|5条input6当前条件归预取；input7和组6返回保持共享翻译|MemBlock.sv:23897–23946及PTWNewFilter父层接线：input7源于外部l2_tlb_req，可以非预取；不能只按prefetch组名判定。|
|功能source_ids含示例跨引用，正文计数与主归属混用|重算每节唯一主归属计数；示例允许交叉引用但不重复计分母|primary_ownership对2392 ID一一覆盖；features.source_ids用于解释功能范围，不能当事务数。|
|原子顶层结果出口表述易与store地址写回混同|正文明确原子结果走读写回口0、地址写回口1直连StoreUnit_1|MemBlock.scala:523–529和MemBlock.sv:16227–16241；动作字段来源不混淆。|

共61条主归属经review调整，详细原/新归属保存在mapping.review_adjustments。保留此方向“从后端职责向内部落脚”的组织，不强制改成另一方向的分支名称。共享128位、普通执行报告和PMP/TLB仍按本地可见事实解释，未用vecValid或模块名制造向量身份。

103个典型条件统一按源表达式精确展开完整路径，补顶层及所有相关本地reset；这不是新行为条件。叶子名称与源定义一致，没有引入尚未命中的动态结论。旧X_ATOMIC_DRAIN、LDU cause5及下游六个cause5目标均excluded，不在正向映射。正文乱码已检查清除。

## 静态检查与动态边界

五catalog SHA-256与冻结快照一致；全部源ID真实active；primary_ownership无缺失、无重复；103例逐端口/实例、复位门控及条件语义比对通过；Markdown条件与JSON一致。向量专属口、isvec=1、16字节SIZE4和预取标记分组核对通过；PMP/PTW共享保护不称标量独占。目录格式检查通过。

这是静态特性与观察边界复查，没有运行仿真、实现covergroup、验证命中率或执行正确性checker。当前IO命中只能证明定义的接口事件或属性，不证明完整历史过程已经正确完成。
