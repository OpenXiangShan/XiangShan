# 模块间当前IO组合独立复查

审查者：module_scalar；日期：2026-11-29。范围：cross_catalog.json。本次只核验同拍接口场景，不建立历史事务跟踪。

## 结论

静态review通过。原16条已逐条检查；补齐两个向量拆分口1后共18条，16条active、2条excluded。所有引用路径为当前MemBlock直接实例，端口存在、方向/位宽匹配，当前条件中没有历史算子或内部状态。每行增加io_evidence，保存实际实例端口及父模块接线。没有未修正项。未运行仿真。

## 逐条核验与修复

|组合|生成接线与功能意义|结论／修复|
|---|---|---|
|X_STORE_SB_BLOCK|Q.sbuffer_0.ready与B.in_0.ready同网；B.in_0.valid是Q.valid与segment.valid之或|收紧命名为“LSQ请求与共享Sbuffer入口同拍受背压”。有明确共享入口背压传播意义；不把B payload当成Q同一事务。|
|X_SB_DCACHE_ACCEPT|B.dcache.req的valid/ready与C.lsu.store.req同网|可直接证明边界同拍交接，不拼接历史响应。|
|X_CMO_ACCEPT|Q和C的cmoOpReq同网，命令/地址一起直连|合法维护请求交接，检查数据正确性另列。|
|X_CMO_ERROR|C.cmoOpResp和Q响应ready/valid同网，错误位属于当前有效响应|合法错误响应交接，不用后续处理成功作为门控。|
|X_VLSplitImp_MERGE|vlSplit_0请求直连vlMerge.fromSplit_0，vlSplit_1直连fromSplit_1|原口0成立；新增X_VLSplitImp_MERGE_L1补齐实际口1，避免旁注替代。|
|X_VSSplitImp_MERGE|vsSplit_0直连vsMerge_0.fromSplit_0，vsSplit_1直连vsMerge_1.fromSplit_0|原口0成立；新增X_VSSplitImp_MERGE_L1补齐另一个实例。|
|X_ATOMIC_DRAIN|A.empty接inner__14，后者为B.empty&&U.empty；A.valid还包含!A.empty门控|合并common执行组复查发现后，修正为excluded。原条件valid&&empty不可达；不保留为正向目标。|
|X_DRAIN_BOTH_PENDING|B和U的flush.valid同为一个寄存的合并请求；至少一方empty为0|有明确共享排空等待意义，不能由该条件归因哪种指令发起。|
|X_DRAIN_BOTH_EMPTY|相同排空窗口内两通路empty均为1|与前项构成排空状态类别；不与顶层迟一拍sbIsEmpty强拼。|
|X_LD_REPLAY_INPUT_0/1/2|每条Q.replay_i.valid/ready均与LoadUnit_i.replay.valid/ready同网|逐lane真实直连；可称本拍交接，不推断历史重试原因解除。|
|X_LD_FORWARD_REPORT_0/1/2|LoadUnit_i.lsq.ldin.valid及full_fwd逐lane直接连Q.ldu.ldin_i|三路均成立。full_fwd报告请求所需字节被掩码覆盖且SQ数据无失效；不证明数值正确，不追溯供数方。|
|X_L1PF_LOAD_REQUEST|L1Prefetcher和LoadUnit预取入口之间含Pipeline深度1寄存|保持excluded。两端同时valid不能证明当前同一个请求交接，各端独立事件已保留。|

## 复核依据

- MemBlock.scala:1003逐lane重放，1222–1223维护请求/响应，1534–1540共享Sbuffer入口，1615/1636向量拆分到合并项，1777写缓冲到Cache，1785/1791–1792排空组合。
- LoadUnit.scala:1401给出full_fwd的请求掩码语义；没有误称“所有16字节均转发”。
- MemBlock.sv中全部命名连接与rtl_bindings逐项一致。跨模块条件仅引用允许边界的实际IO；接线网名只作证据，不加入正式condition。

## 主agent合并后的交叉复核修正

common执行组复核确认AMO-05与X_ATOMIC_DRAIN使用相同不可达valid且empty组合，主agent同步排除X_ATOMIC_DRAIN。向量四个交接名字同步收紧为“合并申请”，不声称redirect后一定建立条目。2026-11-29由module_vector再次对照AtomicsUnit.sv:877–879及VMergeBuffer.scala:141–145独立核实并关闭：X_ATOMIC_DRAIN确已excluded，valid且empty恒不成立；四条向量条件只证明合并申请接口交接，不能替代redirect筛除后的实际分配。复查同时发现suggested_path末级仍残留“分配”旧名，已与name同步改为“合并申请”，两条lane1的notes也同步修正。无未关闭项，本小范围结论仍仅为静态核验。
