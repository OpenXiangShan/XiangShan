# 最终树独立复查：来源完整性与采集表达式

日期：2026-11-29；版本：V2；审查角色：module_infrastructure。范围是最终 `memblock_feature_testpoints.md/json` 的全量来源、实例、端口与门控、翻译保护归属以及中文可读性。未修改五份冻结源目录，也未并写其他reviewer正在处理的最终两文件。

## 当前结论

本轮负责的来源完整性、实例集合、局部条件保真、全部真实端口核验及中文显示复核通过。此前9条非io前缀端口漏展开、84个场景名称和14个末级路径名称问题均已合并修复，并以不限端口前缀的独立审计重新全量核验，未发现遗留问题。未做动态仿真，不宣称条件已命中。

## 全量核验结果

- 五源目录共2449条；2392个active来源ID在最终树恰好各出现一次，57个excluded独立保留，没有交集、重复或遗漏。
- 14个一级特性、2392条路径均为4级，不超过5级；一级及二三级按子功能和场景组织，未把24模块名重复作为一级。
- 最终按实际适用实例展开4412个采集项；逐项与源目录instances集合核对一致，未把PMPChecker或共享LoadUnit任意扩展到其他实例。
- scope_map共39个观察对象：MemBlock顶层与38个实际模块实例，类型数为25（24正式模块加顶层）。LQ/SQ是唯一额外二级观察点；全部类型与MemBlock.sv/LsqWrapper.sv实际例化匹配。
- 所有condition_local与来源condition逐字一致。对4412个expression独立重建顶层门控、本地门控及实例替换后比较；已展开的24447处真实端口引用存在，位选合法；检查不限io_/auto_前缀，覆盖pf_ctrl_enable及stride_train_0/1/2_valid，且移除完整限定路径与Verilog常量后无任何裸标识符遗留。未增加预期检查作为覆盖门控。
- MemBlock.reset为0且涉及模块reset为0的门控均存在；MemExeUnit没有模块reset，仅使用顶层门控。相同实例重复!reset只是冗余，不改变布尔语义。
- Markdown中2392条有效行与57条排除行各出现一次，条件字符串与JSON局部条件一致；每个一级计数与实际分支叶子数一致。
- 跨模块16个正式组合引用的references与源目录一致；只展开已复查的真实直连/当前共现条件。错误历史组合X_L1PF_LOAD_REQUEST和不可达X_ATOMIC_DRAIN仍在排除表。

## 真实发现与修正交付

|发现|影响及处理|状态|
|---|---|---|
|9个不带io_前缀端口未展开|L1PF-LOCAL-OFF-L0/L1/L2中的pf_ctrl_enable，L1PF-STRIDE-L0/L1/L2-EN0/EN1中的stride_train_0/1/2_valid在原生成器仅替换io_/auto_前缀时被漏过。它们是L1Prefetcher模块真实输入，必须补完整MemBlock.inner_l1PrefetcherOpt路径。源目录与MD局部表达式本身正确。special reviewer先发现并已提供final_review_fixes_special.json，本reviewer独立以“所有裸标识符”检查再次确认仅这9条。|已合并，独立全量复核通过。|
|84个name不够通俗|最终path多数已把异常位数字转成中文，但name和MD“精确场景说明”仍沿用“异常位3/4/…”或pf_ld/gpf_ld等编码，14个最终末级路径还残留故障缩写。已输出final_review_fixes_capture.json（84个name）与final_path_overrides_capture.json（14个末级名称）。只改中文显示，不改采集条件、层级、来源ID或功能归属。|已合并，独立全量复核通过。|

第二项编码转换按package.scala:825–848确认：3断点、4读地址未对齐、5读访问故障、6写地址未对齐、7写访问故障、13读页故障、15写页故障、19硬件错误、21读客户机页故障、23写客户机页故障。TLB命名中的pf/gpf/af分别解释页故障、客户机页故障和访问故障；只说明有效报告携带标志，未声称独立正确性检查通过。

## 翻译与保护重点复核

translation_catalog共835条有效记录，最终806条归共享地址翻译与访问保护、26条归预取、3条归向量。共享事件没有冒充全部标量；load TLB lane3专属L1预取事件共18条归预取，lane0/1/2 size4三条归向量。PTW输入6的SMS预取5条归预取，输入7为外部l2_tlb_req、与其他组混合返回及其他共享事件保留共享翻译。

PMPChecker八个实例的请求命令适用范围逐项核对：读0为0–7；写1为0/1/2/4/5/7；执行2仅7；LR4和SC/AMO5为0/7；HLVX7为0/1/2/7。其余配置/输入范围条件按源目录实例集合保留，未限制成“只有原子实例才能看atomic配置位”。实例3/6分别接L1/SMS预取只读请求，实例7接外部l2_tlb_req，不混淆为load变体lane3。

实际依据：MemBlock.scala:1226–1249，MemBlock.sv:23427–23455的load lane3接L1Prefetcher、23931–23946的prefetch lane1接外部请求、25380–29327八个PMPChecker连接；TLBNonBlock.sv:4733/4739/4745/4751将HLVX转为命令7。所有PMP当前输入几何范围、权限字段条件保留源定义及debug区域门控；没有把延后一拍、无resp_valid的响应拼到当前请求上。

PMP的280条CSR写输入仅命名写入事件，不保证已生效或绕过锁定；PMPChecker的首项TOR/NAPOT+r/w/x/c/atomic组合只命名当前输入匹配及配置属性，不直接宣称最终拒绝。相关边界与源模块文档一致。

## 复核方法与边界

独立脚本以当前生成RTL模块头建立全端口表，以真实父层实例名映射类型，逐ID比较源目录、逐实例重建采样表达式，并检查MD唯一性与分支计数。首轮仅匹配io_/auto_/reset无法覆盖所有合法端口前缀；最终复核直接按每个模块全部真实端口名替换源条件，并验证全部限定路径中的末段端口存在、位选合法，再去除所有限定路径与Verilog常量后检查任何裸标识符。该修正检查了全部4412个表达式，9处漏展开已关闭。

本review只对冻结源条件到最终树的保真、范围与采集负责；源条件语义已经分别独立review，此处对重点翻译保护重新核对接线和命令限制，但不声称逐拍动态可达性验证。84个name及14个末级名称已逐条与补丁核对，编码仅在稳定ID和真实端口名中保留；Markdown中的精确场景说明已同步。`git diff --check -- AI_DOC AGENTS.md mem_ut/ver/ut/memblock/rule`通过。

最终复核状态：`REVIEW_FINAL_CAPTURE_COMPLETE`。独立全量审计结果为0项错误，审计对象JSON的SHA-256为`c8d3197fec41b546c842bbf87d3867dad5f4bb6a60c6cb2b1e1c20bfcfe668bb`；若最终条件或来源集合再次变化，应重新运行审计。
