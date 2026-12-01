# 最终特性树独立复查：执行、顶层与跨模块语义

日期：2026-11-29；版本：V2；审查者：module_scalar。对象：`memblock_feature_testpoints.md`、`memblock_feature_testpoints.json`。本轮没有修改五份源catalog、RTL、UVM或构建脚本。

## 审查范围与结论

独立逐条比对scalar、top、cross三份源清单对应的1035条active最终行，并核对38条excluded在最终排除表完整登记。最终树共14个一级特性、2392条active、57条excluded；每个active恰好一个最终叶子，全部4级，分母没有因为修订扩张。生成采集条件按源表达式逐实例展开，并加入顶层及真实本地reset门控；组合MemExeUnit没有本地reset，不补造端口。

发现并关闭以下输出映射、功能归类与可读性问题。当前执行、顶层、跨模块范围静态复查通过；主agent重渲染时必须读取修复文件，避免覆盖已经关闭的问题。源catalog条件均保留原值。

## 实质发现与关闭

|发现|处理与关闭状态|证据|
|---|---|---|
|9条L1Prefetcher条件使用真实IO `stride_train_0/1/2_valid` 或 `pf_ctrl_enable`，最终JSON只给io_/auto_/reset加层次，留下裸端口名|已直接把9条capture_conditions补为真实完整路径，并写入`final_review_fixes.json`；Markdown的I10局部条件及别名本身正确。已通知主agent修生成器按真实端口全集展开。|`L1Prefetcher.sv`真实端口、`rtl_inventory.json`、`L1PF-STRIDE-L0/1/2-EN0/1`与`L1PF-LOCAL-OFF-L0/1/2`。这不是增加内部信号。|
|7条错误报告落入写通路排空与休眠，但其condition没有排空/休眠限定|已移到“异常、重定向与调试/总线与缓存错误报告/共享错误通知及独立延迟错误位”，条件不变；最终md/json及`final_path_overrides.json`同步。|`TOP_ERROR_dcache/uncache`、`DCACHEWRAPPER_23`、`DCACHEWRAPPER_25_L0/L1/L2`、`UNCACHE_18`。写通路排空与休眠22→15，异常61→68。|
|2条MemExeUnit SQ flag取值0/1共享模糊名称“带回绕位”，易被误读为发生回绕事件|已分别命名为“接收SQ索引回绕标志flag=0/1的数据请求”，明确只是当前字段值，不表示本拍指针翻转；写入两份修复文件并同步md/json。|`STD-05_01_0_0_0/1`；`MemExeUnit.sv`的SQ索引flag输入，源condition分别比较0/1。|
|顶层读写回裸valid未直接说明共享结果来源，读特性名称可能诱导纯标量解读|已补三条TOP_LD_WB说明：口0可来自AtomicsUnit；口1可来自LoadMisalignBuffer；口2为LoadUnit_2；均不单独证明普通标量load完成。读一级职责正文补共享Cache/执行报告可服务标量、向量和预取。|`MemBlock.scala:523–552`：AtomicWBPort覆盖、MisalignWBPort选择和LoadUnit连接；生成`MemBlock.sv`实际接线。|

修复持久文件：`final_path_overrides.json`保存9条路径/叶名覆盖，`final_review_fixes.json`保存字段与9条完整采集表达式覆盖。主agent重渲染完成后仍需再跑全量静态检查，确认这些修复没有被生成器覆盖。

## 重点语义复核

- 读访问与数据供给保留共享服务含义。裸DCache读req/resp、128位标志、LQ/LSQ报告不自动判为纯标量；显式isvec=1和vecldin/vecldout等专用接口进入向量一级。`vecValid`为实际字节写使能，不是向量类型。
- 预取软件操作编码、LoadUnit硬件请求/训练、TLB load变体lane3及PTW input6单列预取；普通共享PMP/PTW报告保持共享翻译保护，不能从组名推断预取事务归属。
- 原子`flush_sbuffer.valid && empty`已明确excluded。`AtomicsUnit.sv:877–879`给valid加`!empty`，不恢复不可达`AMO-05`或`X_ATOMIC_DRAIN`；`AMO_STORE_PATH_EMPTY`只表示当前输入报告空，不冒充历史排空完成。
- Sbuffer→DCache store、LSQ→DCache CMO及响应、LSQ replay→对应LoadUnit、LoadUnit full_fwd→LSQ、向量split→merge申请均按真实直连当前事件组合；不存在流水隔离两端强行同拍配对。X_L1PF_LOAD_REQUEST保持excluded。
- `X_STORE_SB_BLOCK`只表示LSQ请求与共享Sbuffer入口同拍背压。Sbuffer入口0还可由分段向量驱动，未断言B.payload一定属于Q。
- `full_fwd`只表示本load所需mask被覆盖且无SQ dataInvalid；不能解释为16字节全部由store转发。无有效响应标志的SQ/Sbuffer前递返回不与当前query.valid硬拼。
- 顶层sfence rs1/rs2为是否x0的Bool；1表示全部地址/ID，0指定。hv/hg=00、10、01分别为SFENCE.VMA、HFENCE.VVMA、HFENCE.GVMA，11不列合法操作。redirect level0为flushAfter，level1包含自身。
- store数据写回只是非AMO数据微操作接收；store执行hit=1只表示本轮不要求重试。提交、写回、Cache接受各自定义，没有串成“完整写内存成功”。
- 顶层writebackSta0的trigger=0仅采动作编码：MMIO回填可能常量0，不能证明真实断点；writebackSta1直连StoreUnit1。原子实际结果经读写回口0，已在补充边界中澄清。
- 顶层sbIsEmpty为寄存汇总报告；Sbuffer和Uncache同拍empty可作为独立当前状态，不与顶层报告强拼当拍等价。休眠请求与安全报告、缓存维护、缓存一致性交互各自一级功能清楚。

## 静态检查与动态边界

逐条核对1035条目标active的局部condition与源catalog完全一致；逐实际实例的完整expression重新生成比对通过。跨模块按references展开并逐module reset门控，源实例适用范围无扩张。38条目标excluded与源集合完全相同。全量2392条ID、57排除条目以及最大深度检查通过。

没有运行仿真、没有动态命中证据、没有实现covergroup或正确性checker。本审查只能确认文档当前IO事件、层次和边界的静态一致性。

## 重渲染后关闭确认

主agent按真实端口全集修复了路径生成，并在生成阶段应用final_review_fixes与final_path_overrides。已重新核对最终文件：9条stride_train/pf_ctrl完整路径无裸端口；7条错误报告全部归异常；2条flag名称精确；3条共享写回说明和读一级共享服务职责保留。1035条指定active的局部条件与逐实例完整表达式重新逐项比对无差异，38条对应excluded未遗漏。全量2392 active、57 excluded、4412逐实例采集项、最大4级保持不变，final_static_audit错误数为0。

上述修复在重渲染后全部关闭，无未关闭实质发现。本结论仍仅为静态review，不代表动态命中或功能正确性已验证。
