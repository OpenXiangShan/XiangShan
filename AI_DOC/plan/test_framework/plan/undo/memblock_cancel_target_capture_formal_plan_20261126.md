# 长延迟取消对账精确目标保存方案

## 1. 专有名词与抽象功能说明

- record：一次redirect的取消对账记录；最多5条，由公共data唯一维护。
- target：实际redirect monitor采样R之后既定R+3的完整取消计数快照。
- baseline：最近一次target确定的实际held取消计数；每个非target采样必须与它相等。
- finalized：相关晚到出队及真实Uncache保护结束后，软件取消数已经固定。
- observed_valid：软件取消数与精确target实际比较通过；不等同于target已经到达。
- shadow：LSQ分配指针的现有时序模型；本次不修改其恢复或分配规则。
- redirect / anchor：实际冲刷输入及其monitor采样锚点R；由redirect monitor发布，不能仅凭驱动意图确定。
- sample / watermark：统一DUT采样编号及已接收的最大编号；用于精确定位目标和超期检查。
- owner / deferred：LSQ资源所属动态实例及等待联合预检的出队事实；可影响软件取消数，因此窗口结束前不能提前固定。
- Uncache：非缓存总线请求；真实A请求已接收而D返回未完成期间保持保护。
- snapshot / captured：某个实际采样保存的完整控制信息，以及目标证据已保存状态；新增target_snapshot_valid只表示证据到达。
- deadline：原目标允许到达的最后采样水位；目标缺失时独立于软件数固定状态报错。
- fixture / catcher：隔离软件测试的人工状态构造及局部预期错误捕获器；不能用于吞掉真实DUT回归报错。
- UID / epoch：主表请求编号及同一请求的动态执行代次；本修复不新增按UID扫描或状态。
- fault SQ candidate：故障Store在SQ中可能取消或正常出队的待归属资源；原helper在软件数固定后解析。
- replay / CHECK_STORE：原动态重执行和Store最终效果比较入口；均不由本修复改变。

状态：方案独立复审通过，进入实现。责任分类见 failure036_cancel_snapshot_wave_review_20261126.md（FRAMEWORK_CLASSIFICATION_WAVE_REVIEW_PASS），方案复审见 failure036_target_capture_plan_pre_review_20261126.md 第7章，未发现必须修改项。范围仅两份生产源码和必要的已有软件专项扩展，不修改RTL、运行配置、激励随机或容量。

## 2. 旧行为及问题

service_cancel_reconcile在精确target到达但软件数未固定时停止消费；后续每拍快照堆在target后面。真实Uncache允许0..1000拍延迟及背压，而本地历史容量14。合法等待引发溢出。不能扩大容量、缩短响应延迟、提前固定软件数、忽略溢出或丢掉held检查。

## 3. 唯一新增状态

memblock_dispatch_types.sv的memblock_cancel_reconcile_t增加bit target_snapshot_valid，零初始化，随record释放而销毁；只有service_cancel_reconcile在精确sample相等时置1。沿用observed_cancel_lq_count/sq_count保存target实际计数，捕获后不得覆盖。observed_valid仍只在最终计数比较通过后置1。

原observed计数字段此前在比较通过后写入，现在提前在target到达时写入；因此读者必须区分target_snapshot_valid与observed_valid。现有调试打印可增加captured位，其他读取均审查。无新配置或第二份队列。

## 4. 修改函数

### 4.1 find_oldest_snapshot_pending_record_index

抽象功能描述：对账service用于寻找下一笔仍需要精确采样证据的redirect。它只查询最多5条记录，不产生驱动或生命周期副作用。

替换旧find_oldest_observation_pending_record_index，原调用点仅service内两处。按队列顺序返回valid、anchor有效且target_snapshot_valid为0的第一条，否则-1。最终软件比较改为后述独立有界循环，不再用此helper代表比较完成度。

### 4.2 service_cancel_reconcile

抽象功能描述：主service唯一调用入口，持续接收实际采样并在软件数固定后完成对账。目标采样的捕获与软件比较各自推进，保持原软件资源恢复顺序。

最终执行顺序：

```text
绑定实际anchor，维持原anchor deadline和shadow restore deadline检查。
逐个处理本地快照队首：
  找最早尚未捕获target的已anchor记录。
  无此记录：有未anchor记录则暂停等待；否则校验baseline后弹出快照。
  有记录且sample小于target：校验baseline后弹出。
  sample大于target：报missing exact target fatal。
  sample等于target：把lq/sq保存到该record，置target_snapshot_valid；
     以该实际target更新held baseline，弹出快照，继续消费。
按record有界顺序处理最终比较：
  跳过无效、无anchor、已observed记录。
  若尚未捕获target或软件数未固定，停止最终比较循环，保留记录。
  先用make_empty_raw_cancel_snapshot初始化仅供原resolve_fault_sq_candidate_from_snapshot使用的局部snapshot，
     使用该record已保存的target sample/lq/sq，valid/complete置1。
  先调用原fault SQ候选归属解析，再做原软件与DUT计数比较。
  不等则原fatal；相等才置observed_valid，递增原统计一次。
  最终比较不再更新held baseline，不覆盖已保存target。
检查所有已anchor且尚未捕获target的记录：
  watermark超过原deadline则报missed target deadline；与finalized无关。
最后调用原cleanup_completed_cancel_records。
```

中文文字伪代码：此函数先接收本拍真实anchor，保留原对输入到达和指针恢复的时序约束。快照按实际sample先后消费：没有可能归属的记录时按held水平检查；有记录时必须精确到原定target，不能用更晚采样代替。精确target仅保存一次，同时把它作为后续held水平的参照。因此等待软件数期间不再积累周期性历史，而每拍的非法跳变仍立即报错。随后在最多5条记录中按顺序处理软件数已固定的比较：原fault SQ helper负责区分故障SQ取消或正常出队，只有该归属解析和原计数检查通过后才记录比较完成；未固定则保留过程态等下一拍。最后对尚未收到target的记录保持deadline及原资源清理条件。被保留的旧record不会用自身target覆盖更新的baseline。

## 5. 生命周期不变项

- owner窗口、Uncache真实source mask、deferred出队处理、software_count_finalized和software_applied条件保持。
- shadow仍在原sample消费自己的模型计数；此次不引用DUT计数反填软件期望。
- fault SQ候选只能在软件数已固定时由原helper处理；捕获本身不修改故障资源或pending取消数。
- cleanup仍要求software_applied、observed_valid、shadow_restore_consumed及原fault/owner条件。
- has_pending_cancel_reconcile仍用observed_valid，不能在仅captured时释放控制屏障。
- 多record按target采样顺序更新baseline；最终比较按record顺序，不能重复统计。
- 原history/raw/record容量和严格递增、完整性、范围检查不变。

## 6. 验收

1. 独立审查无遗漏后实现；原seed1197866210原cfg、MAIN10000、timeout100000000、LOW/no-wave fresh compile专项PASS。
2. 独立代码review，核对所有observed计数字段读取及helper调用。
3. 已有077软件专项增加独立子场景：target早于finalize、连续超过14拍held快照每拍reconcile不积累；末尾finalize比较并释放；一次非法held跳变仍能被原检查捕获，最终软件计数不匹配仍fatal。必要时用现有report catcher，但不能吞生产fatal。
4. 覆盖原fixture delayed-deq、Uncache guard、多record/零取消量、漏target拒绝等相关既有场景；每个可独立判定子场景更新soft CSV。
5. 原seed通过后，原036的其他原seed至少邻接专项，再新计划独立review恢复未完成回归，保持总20800与历史PASS信用不变。

## 7. 软件专项与实施边界（独立预审吸收）

局部快照是已有精确目标计数传给原helper的临时适配对象，不向monitor发布，也不构成新的采样。原helper仅读取sq_cancel_count；其余字段由既有empty helper初始化，明确填入保存的target sample、lq/sq、valid/complete。没有captured证据不能比较。

新增软件专项在既有077入口内实现，每个子场景重置公共data，人工record默认零初始化并明确anchor与shadow恢复已完成；不能修改真实gate制造重叠。子场景至少包含：延迟100拍仍每拍消费且比较统计只增加一次；两个record target依次为2/1与0/0、延迟比较不回退baseline；精确target缺失拒绝；非target held改变拒绝；最终软件数不匹配拒绝；fault SQ候选target等于普通数+1的取消归属及target等于普通数且SQ已deq的正常归属。负向检查catcher仅在单次预期调用期间匹配精确报告ID和原因，并核对捕获一次；检查后重置数据，不能保留fatal后的污染状态。

原077既有Uncache owner保护测试继续不变，以确认guard、admission冻结和最后D后的保护边界。其他fixture仍经真实公共对账入口；新增fixture专有构造不得进入生产helper。

## 当前实施与验证状态（2026-11-26）

两份生产源码及077软件专项扩展已完成，独立静态review通过。最终完整输入SHA为`6db9435d8d263bf8c1ec97a59e19abd73c5f4bb74ddabc8e328a1104233074e6`。软件preflight2经过fresh compile，42个场景严格PASS，七项新检查各通过一次，16个局部预期fatal全部精确捕获，UVM_ERROR/FATAL均0。

原seed retest2经过fresh compile，越过原取消积压首错后，在1253098.800ns UID5307遇到另一异常VA不匹配而稳定联停；经两路独立波形复核，确认为W47已知NC回流异常地址覆盖RTL缺陷，当前失败批次`STOPPED_RTL_CONFIRMED`，尚不能认定本方案动态验收全部通过。证据目录为`/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124/failure036_capture_retest2`，完整summary/results/monitor/最终日志保留；未知任务0、产物未变、原seed未增加PASS信用。独立debug已同点复现，A/B复核报告分别为`/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124/failure036_va_wave_independent_review_A_20261126.md`、`/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124/failure036_va_wave_independent_review_B_20261126.md`。未修改RTL或放宽检查；原seed仍FAIL。邻接、完整动态验收、plan归档及本地实现提交仍未完成，不能沿用要求原seed PASS的旧恢复器放行。

## 与初步 plan 差异说明

本次整理不改变已复审草案的功能行为、实现逻辑、函数/helper或参数。相对旧源码，修改目的是把精确事实保存与等待软件取消数固定分开，避免合法长等待使周期队列溢出。

修改前文字伪代码：查找最早尚未observed的已锚定记录，精确target到达但软件数尚未固定时停止消费；后续周期采样全部积压；软件数固定后才解析故障SQ、比较、保存实际数、更新held并删除目标。

修改后文字伪代码：查找最早尚未captured的记录，精确target到达即保存并更新held，后续非目标继续校验并删除；独立有界记录遍历等待软件数固定后，用原helper解析故障SQ并比较保存的数，通过后才置observed和统计，不再更新held。

差异影响：新增唯一captured位，旧helper按目标证据需求替换，保留既有软件apply/owner/shadow和屏障。容量、配置及随机响应均不变。077软件专项函数只在其自身类中构造人工记录并调用正式对账入口，输出独立子场景判定；所有测试专用状态在每个场景reset，负向catcher在预期单次调用后立即移除。
