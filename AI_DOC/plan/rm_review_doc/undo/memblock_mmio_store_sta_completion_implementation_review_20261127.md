# 普通 MMIO Store 唯一 STA0 完成最小修复实现 Review

日期：2026-11-27。版本：V2。状态：独立源码复核发现的 R1 已完成最小代码修正，登记合同的实现项已关闭；修后独立复核、fresh compile 和动态验收仍待主端完成。本文件不表示编译、soft 仿真或原 seed 已通过。

## 1. 术语与抽象功能说明

| 英文术语 | 当前文档中的中文含义 | 对应代码对象或落点 | 使用场景/示例 |
|---|---|---|---|
| RM / DUT | 参考模型 / 待测硬件 | `memblock_rm` / MemBlock | 本轮只改参考模型取实际证据的逻辑 |
| MMIO / NC / CMO | 同步非缓存访问 / 非同步非缓存访问 / 缓存维护操作 | `uncache_path`、`uncache_nc_path`、`RM_LS_KIND_CMO` | 仅普通同步MMIO Store换查询入口 |
| STA0 / WB / lane | Store地址完成端口0 / 写回 / 物理端口编号 | `source_kind=2,lane=0` | IQ重放反馈不能当最终STA0 |
| UID / dynamic_epoch / owner | 主表编号 / 动态重建代数 / 采样时冻结归属 | `owner_uid/owner_dynamic_epoch/owner_valid` | 同UID但代数4和5不能借用 |
| ROB / SQ / flag | 重排序资源 / Store队列资源 / 环形身份标志 | 完整ROB、SQ key | ROB0/3与1/3分别索引 |
| raw / actual / expected / payload | 原始记录 / 实际结果 / 独立期望 / 记录携带的值 | `completion`、`exception_vec`、`item.expected_exception` | X异常原样保留并作四态不等比较 |
| sample / C / watermark | 全局采样号 / 冻结提交号 / 完整处理至的采样水位 | `sample_seq`、`event_item.commit_sample`、`sample_watermark` | C20水位19等待；水位20后不能拿21补交 |
| reset / epoch | 运行复位 / 运行或执行的代数 | `reset_epoch`、`sample_reset_epoch` | 旧运行原始记录不能认证新运行 |
| flush / redirect / replay / attempt | 清流水线 / 重定向 / 重放 / 一次发射尝试 | `sample_flush_epoch`、`sta_instance_flush_epoch` | 年轻redirect令全局标签前进，老Store仍可完成 |
| pending / terminal / cursor | 等证据 / 已消费完成摘要 / RM比较游标 | `pending`、`mmio_terminal_by_rob`、`current_uid` | 游标前进后仍审计额外STA0 |
| active map / live owner / ownerless | 当拍资源映射 / 当拍活跃归属 / 采样未冻结归属 | `uid_by_active_rob`、`owner_valid=0` | 历史不能套用现在的资源映射 |
| token / A / D / consume | 独立响应令牌 / 请求接受 / 外响应接受 / 内部消费 | Uncache segment与独立历史 | 内部消费15、STA14应拒绝；同sample15允许 |
| debugMMIO / NCIO / flushPipe | 实际调试分类 / 非同步访问位 / 清流水线位 | WB原始元信息 | 普通MMIO的后两位确定0，debugMMIO已知0也合法 |
| PBMT / PMA | 页表内存类型 / 物理属性分类 | 独立翻译和路径事实 | 不能机械要求debugMMIO为1 |
| catcher / report ID | 定向报告接收器 / 报告标识 | `rm_uncache_expected_report_catcher` | 只捕获指定ID并核对次数，不吞其它UVM错误 |
| soft / fresh compile / SHA256 | 软件构造事件自测 / 新源码重新编译 / 文件内容摘要 | 自测入口、主端后续编译、交接表 | 静态检查不是仿真PASS |

抽象功能描述：普通MMIO Store提交比较从已冻结动态owner的原始STA0历史取唯一完成，以原Uncache响应和写事实认证期望，再经原核心提交比较。成功后保存原选择记录与冻结提交身份，持续检查可观察的额外完成。本轮不推导硬件原attempt，也不改变驱动、提交或响应节奏。

## 2. 输入、授权、范围与修改前后

用户本轮明确授权实施pool047复审后的RM最小修复，指定四份源码和必要CSV，允许更新W48最后章节及生成本review/交接。分支为 `codex/memblock-rm-shared-context-20261124`，按用户指定采用V2；未切分支。修改前已运行 `git status --short`，四份授权源码原无diff。

直接执行基线为 `/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124/pool047_rm_fix_proposal_v2.md`（含第二轮审定澄清）及 `/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124/pool047_rm_fix_plan_rereview.md`。两份分类为同目录的 `pool047_classification_a.md`、`pool047_classification_b.md`，均确认原首错属于RM实际完成筛选。

已读代码授权、逻辑构建、代码注释、源码review、CSV、中文文档和文档分类规则；W缺少RM规则，按指定从同级 `XiangShan/AI_DOC/project_management/mem_ut_rm_analysis_build_rule.md` 读取。未启用opt-in技能、未启动V2 RTL知识库流程。

修改前，普通MMIO复用CMO查询，要求记录采样全局flush标签等于该请求STA实例标签。原pool047的年轻redirect使标签变化，已存在的合法STA0被拒绝；缺证据一直轮询。修改后，普通MMIO有专属入口：三方水位覆盖冻结C后统计同ROB全部冻结同UID/dynamic记录，恰一条再核元信息、sample、独立响应和异常。CMO原API和豁免仍独立存在。

| 文件（相对仓库根） | 本轮职责 |
|---|---|
| `mem_ut/ver/ut/memblock/seq/base_seq_help/memblock_rm_dut_writeback_observer.sv` | 完整采样水位、MMIO查询/元信息检查/成功摘要/历史及实时审计 |
| `mem_ut/ver/ut/memblock/seq/base_seq_help/memblock_rm_readonly_api.sv` | 三方水位查询适配、原记录登记透传 |
| `mem_ut/ver/ut/memblock/env/src/memblock_rm/memblock_rm.sv` | 冻结提交身份核对、改调用入口、成功段登记及暂存清理 |
| `mem_ut/ver/ut/memblock/env/src/memblock_rm/soft_test_rm_uncache_error_observer.sv` | 实际生产helper组合正负测试并接入run |
| `AI_DOC/seq/memblock_uncache_error_soft_framework_testcases_20261111.csv` | 原49个加R1新增3个，共52个子场景，各一行且均待执行 |
| `AI_DOC/buglist/rm/v2/rm_buglist_2026-W48_20261123.md` | 只更新pool047最后章的方案/状态，保留原证据 |

## 3. 新状态、所有权和性能

`sample_watermark`只由WB的run在同一锚点全部7个lane处理后发布，空拍也推进；`sample_reset_epoch`记录其运行身份。`clear_history()`清水位、MMIO摘要及错误计数。它们不是全局当前sample或WB累计条数的别名。

`mmio_terminal_by_rob`以完整物理ROB为key，最多512项，保存原完成、C、reset和无归属审计段是否开放。比较成功登记，随后每条STA0直接索引审计；新owner成功登记替换单个key，reset全部删除。`ownerless_audit_open`初始1；看到选中完成之后的明确新owner记录，或实时当拍active map明确新owner后变0。变0只豁免后续无归属旧段审计，不豁免已经冻结同owner的重复。`mmio_late_error_count`由报告函数递增、reset清零。

`observer_mmio_selected_by_uid`是RM暂存的原记录+C/reset，由捕获且独立异常比较成功后写入，核心提交成功段读取并登记，消费或运行身份变化时删除。当前提交逐项处理，正常最多一项；不按UID遍历主表，也不运输期望页表或硬件attempt。

查询为同ROB局部历史H的一次扫描；登记先在该局部历史验证全字段四态相等原记录存在，找到后排序并补查一次，时间约O(H log H)，临时空间O(H)；实时审计为单key读取和必要的当拍map查询。不新增每拍主表或全WB历史扫描。原始历史累计到reset，H不是严格固定活跃窗口；本轮只保证摘要受物理ROB空间约束，不声称所有历史存储有固定容量。

## 4. WB生产、选择与成功后审计


### 4.1 完整水位与reset

抽象功能描述：生产run在全部lane采样结束后发布本拍已经封闭的证据；软件自测调用相同发布函数。它不负责产生任何WB或提交许可。

源码：`mem_ut/ver/ut/memblock/seq/base_seq_help/memblock_rm_dut_writeback_observer.sv:494`，`publish_sample_watermark()`。

```systemverilog
function void publish_sample_watermark(input longint unsigned sample);
        sample_reset_epoch=memblock_sync_pkg::get_l2tlb_current_reset_epoch();
        sample_watermark=sample;
    endfunction
```
中文伪代码：把当前运行reset身份和调用者传入的完整sample保存在observer。生产调用点在LDA0/1/2、STA0/1、STD0/1全部处理之后，因此无WB空拍仍发布。clear_history删除历史、CMO和MMIO摘要，清错误计数与水位，并重新记录当前reset；run原有reset检测和采样调度保留。查询只能读这个已处理边界，不能用全局当前sample替代。


生产接入片段（`run()`最后两个lane及新增发布）：

```systemverilog
            sample_and_enqueue(RM_WB_SOURCE_STD, 0);
            sample_and_enqueue(RM_WB_SOURCE_STD, 1);
            publish_sample_watermark(edge_sample);
```
中文伪代码：既有采样流程依次保存两个STD端口，确认包括此前LDA和STA在内的全部端口都已处理，再以同一锚点edge_sample发布水位；即使所有端口无效，也执行这一步，不以WB数量决定是否推进。

`sample_and_enqueue()`仍通过原sample_lane保留四态payload和采样当拍owner。只新增调用 `audit_mmio_sta0(record)`，位于原CMO审计之后、原历史入队之前；没有给STA增加当前issue/replay标签或重写raw owner。原valid为X/Z时不建记录的采样合同不变。


### 4.2 原始元信息

抽象功能描述：新MMIO查询在唯一性成立之后验证实际记录是否可用于比较，登记时复用相同合同。它不生成独立异常期望。

源码：`mem_ut/ver/ut/memblock/seq/base_seq_help/memblock_rm_dut_writeback_observer.sv:444`，`mmio_sta0_metadata_matches()`。

```systemverilog
function bit mmio_sta0_metadata_matches(input writeback_record_t record,
        input memblock_uid_t uid, input memblock_rob_key_t rob_key,
        input int unsigned dynamic_epoch, input longint unsigned commit_sample);
        return record.valid && record.source_kind==RM_WB_SOURCE_STA && record.lane==0 &&
            record.rob_valid && record.rob_flag_valid && !record.rob_value_only_without_flag &&
            record.rob_flag===rob_key.flag && record.rob_value===rob_key.value &&
            record.owner_valid && record.owner_uid==uid && record.owner_dynamic_epoch==dynamic_epoch &&
            record.sample_seq!=0 && record.sample_seq<=commit_sample &&
            record.exception_valid && record.trigger_valid && record.flush_pipe_valid && record.debug_valid &&
            record.flush_pipe===1'b0 && record.debug_is_ncio===1'b0 &&
            !$isunknown(record.debug_is_mmio);
    endfunction
```
中文伪代码：核对valid、STA来源、lane0、完整ROB存在且不只有value，并用四态相等核对ROB flag/value；核对冻结owner UID和动态代数，sample非零且不晚于C。随后检查异常、trigger、flush及debug元信息存在；flushPipe和NCIO必须确定0，debugMMIO只要求已知。异常向量不筛掉X，保留给主RM的四态比较。坏元信息返回失败，不另找一条好payload掩盖它。


### 4.3 全数唯一选择与封闭边界

抽象功能描述：只读API为已冻结提交动态实例查询同ROB原始STA0；输出唯一原记录、是否继续等待和诊断原因，不改变历史或owner。

源码：`mem_ut/ver/ut/memblock/seq/base_seq_help/memblock_rm_dut_writeback_observer.sv:459`，`read_mmio_sta0_by_rob()`。

```systemverilog
function bit read_mmio_sta0_by_rob(input memblock_rob_key_t rob_key,
        input memblock_uid_t uid, input int unsigned dynamic_epoch,
        input longint unsigned commit_sample, input longint unsigned reset_epoch,
        output writeback_record_t record, output bit pending, output string detail);
        bit [MEMBLOCK_ROB_VALUE_W:0] key;
        int unsigned match_count;
        record='0; pending=0; detail=""; match_count=0; key={rob_key.flag,rob_key.value};
        if(commit_sample==0 || reset_epoch!=memblock_sync_pkg::get_l2tlb_current_reset_epoch()) begin
            detail="MMIO Store冻结提交/reset身份无效"; return 0;
        end
        if(reset_epoch!=sample_reset_epoch || sample_watermark<commit_sample) begin
            pending=1; detail="等待MMIO Store完整WB采样水位"; return 0;
        end
        if(sta0_history_by_rob.exists(key)) begin
            foreach(sta0_history_by_rob[key][i]) begin
                if(sta0_history_by_rob[key][i].owner_valid &&
                   sta0_history_by_rob[key][i].owner_uid==uid &&
                   sta0_history_by_rob[key][i].owner_dynamic_epoch==dynamic_epoch) begin
                    record=sta0_history_by_rob[key][i]; match_count++;
                end
            end
        end
        // 不按C、响应消费号、flush或异常筛掉早期/额外记录；C后第二条同样重复。
        if(match_count!=1) begin
            detail=match_count==0 ? "MMIO Store封闭提交边界缺少同owner STA0" : "MMIO Store最终STA0重复";
            return 0;
        end
        if(!mmio_sta0_metadata_matches(record,uid,rob_key,dynamic_epoch,commit_sample)) begin
            detail="MMIO Store STA0元信息无效或晚于冻结提交"; return 0;
        end
        return 1;
    endfunction
```
中文伪代码：先清输出，检查C非零且请求reset等于当前运行，不符立即失败。WB水位运行身份尚未追上或水位低于C时仅置pending返回。随后只扫描该完整ROB局部历史，所有owner有效且UID/dynamic相同的记录均计数，不看flush、响应消费号、sample是否晚于C或异常。零条报告封闭边界缺失，多条报告重复；恰一条才调用元信息函数，晚于C与坏元信息严格失败。成功返回该原值；不取最新、不贴当前status，不增加floor API。


### 4.4 每条STA0增量审计

抽象功能描述：原始采样路径对每条STA0调用本函数，成功登记也用它回放局部历史；它对可区分的额外完成报告错误，不改变激励或公共owner。

源码：`mem_ut/ver/ut/memblock/seq/base_seq_help/memblock_rm_dut_writeback_observer.sv:507`，`audit_mmio_sta0()`。

```systemverilog
function void audit_mmio_sta0(input writeback_record_t record, input bit historical=0);
        bit [MEMBLOCK_ROB_VALUE_W:0] key;
        mmio_terminal_audit_t terminal_v;
        common_data_transaction data;
        memblock_uid_t live_uid;
        status_transaction live_status;
        if(!record.valid || record.source_kind!=RM_WB_SOURCE_STA || record.lane!=0 ||
           !record.rob_valid || !record.rob_flag_valid || $isunknown({record.rob_flag,record.rob_value})) return;
        key={record.rob_flag,record.rob_value};
        if(!mmio_terminal_by_rob.exists(key)) return;
        terminal_v=mmio_terminal_by_rob[key];
        if(terminal_v.reset_epoch!=memblock_sync_pkg::get_l2tlb_current_reset_epoch()) return;
        // 已冻结同owner的额外记录最先判错：不能被当前新owner或历史交接豁免。
        if(record.owner_valid && record.owner_uid==terminal_v.completion.owner_uid &&
           record.owner_dynamic_epoch==terminal_v.completion.owner_dynamic_epoch) begin
            report_mmio_audit_error($sformatf("已消费MMIO重复STA0 uid=%0d epoch=%0d rob=%0d/%0d selected=%0d extra=%0d C=%0d",
                record.owner_uid,record.owner_dynamic_epoch,record.rob_flag,record.rob_value,
                terminal_v.completion.sample_seq,record.sample_seq,terminal_v.commit_sample));
            return;
        end
        // 更早ownerless无可靠生命周期上界，不追溯补贴UID；明确列为接口可观测边界。
        if(record.sample_seq<=terminal_v.completion.sample_seq) return;
        if(record.owner_valid) terminal_v.ownerless_audit_open=0;
        else if(!historical) begin
            data=common_data_transaction::m_inst;
            if(data!=null && data.lookup_active_uid_by_rob(
                '{flag:record.rob_flag,value:record.rob_value},live_uid)) begin
                live_status=data.get_status(live_uid);
                if(live_status!=null && (live_uid!=terminal_v.completion.owner_uid ||
                   live_status.dynamic_epoch!=terminal_v.completion.owner_dynamic_epoch))
                    terminal_v.ownerless_audit_open=0;
            end
        end
        mmio_terminal_by_rob[key]=terminal_v;
        if(!record.owner_valid && terminal_v.ownerless_audit_open)
            report_mmio_audit_error($sformatf("已消费MMIO后无owner STA0来源未证明 rob=%0d/%0d sample=%0d C=%0d",
                record.rob_flag,record.rob_value,record.sample_seq,terminal_v.commit_sample));
    endfunction
```
中文伪代码：只处理完整ROB已知的有效STA0，按物理key取摘要并核对reset。首先，记录已冻结为摘要同UID/dynamic时直接调用report_mmio_audit_error，哪怕当前map已换、新owner记录已出现或额外记录sample较早，也不豁免。其它owner或无owner记录若不晚于选中完成，只保留观测边界而不追溯归属。后续明确新owner记录关闭无归属审计段；仅实时调用可再用当拍active map辅助关闭，历史模式绝不查当前map解释过去。保存段状态，若记录仍无owner且段开放则报告来源未证明；段关闭后的新输出不误算旧重复。


### 4.5 报告及计数

抽象功能描述：增量审计的唯一MMIO额外完成报告出口，提供指定ID和独立计数供正式失败及soft定向核验。

源码：`mem_ut/ver/ut/memblock/seq/base_seq_help/memblock_rm_dut_writeback_observer.sv:499`，`report_mmio_audit_error()`。

```systemverilog
virtual function void report_mmio_audit_error(input string detail);
        mmio_late_error_count++;
        `uvm_error("RM_MMIO_LATE_COMPLETION",detail)
    endfunction
```
中文伪代码：先递增mmio_late_error_count，再发布RM_MMIO_LATE_COMPLETION错误。普通MMIO不调用CMO报告或fault后normal豁免；真实运行不安装catcher。软件负例只定向捕获此ID，并同时核对报告次数和计数。


### 4.6 成功摘要与登记前补查

抽象功能描述：主RM比较成功后提交原选中记录和冻结C/reset，登记被动审计摘要并补查登记前已经保存的局部尾拍。它不按当前status重新挑WB。

源码：`mem_ut/ver/ut/memblock/seq/base_seq_help/memblock_rm_dut_writeback_observer.sv`，`mark_mmio_completion_consumed()`。

```systemverilog
function bit mark_mmio_completion_consumed(input writeback_record_t completion,
        input longint unsigned commit_sample, input longint unsigned reset_epoch);
        bit [MEMBLOCK_ROB_VALUE_W:0] key;
        mmio_terminal_audit_t terminal_v;
        writeback_record_q_t history;
        bit completion_seen;
        if(reset_epoch!=memblock_sync_pkg::get_l2tlb_current_reset_epoch() ||
           reset_epoch!=sample_reset_epoch || sample_watermark<commit_sample ||
           !mmio_sta0_metadata_matches(completion,completion.owner_uid,
               '{flag:completion.rob_flag,value:completion.rob_value},completion.owner_dynamic_epoch,commit_sample)) return 0;
        key={completion.rob_flag,completion.rob_value};
        if(mmio_terminal_by_rob.exists(key) &&
           mmio_terminal_by_rob[key].completion.owner_uid==completion.owner_uid &&
           mmio_terminal_by_rob[key].completion.owner_dynamic_epoch==completion.owner_dynamic_epoch) return 0;
        // 登记必须以同ROB历史中全字段四态相等的原记录为证据；缺失不得创建或替换摘要。
        if(!sta0_history_by_rob.exists(key)) return 0;
        history=sta0_history_by_rob[key];
        completion_seen=0;
        foreach(history[i]) begin
            if(history[i]===completion) begin completion_seen=1; break; end
        end
        if(!completion_seen) return 0;
        terminal_v='0; terminal_v.completion=completion; terminal_v.commit_sample=commit_sample;
        terminal_v.reset_epoch=reset_epoch; terminal_v.ownerless_audit_open=1;
        mmio_terminal_by_rob[key]=terminal_v;
        completion_seen=0;
        history.sort() with (item.sample_seq);
        foreach(history[i]) begin
            if(!completion_seen && history[i]===completion) completion_seen=1;
            else audit_mmio_sta0(history[i],1);
        end
        return 1;
    endfunction
```
中文伪代码：先验证运行reset、WB水位和传入记录元信息，同owner重复登记仍返回0；再按完整ROB取原始局部历史。历史缺失或没有任何全字段四态相等的completion立即返回0，此时没有写入或替换摘要，也没有调用审计。找到原记录后才保存原completion/C/reset并打开无归属审计段；将局部副本按sample排序，重新清零completion_seen，只跳过第一次四态相等的选中记录，其余记录逐条调用audit_mmio_sta0(history[i],1)。该历史审计保持冻结owner、同owner重复优先和新owner交接规则，不读取当前map。


正确性例子：STA14和18、消费15时必须报两条重复，不能用响应下界删14；只有14时新查询保留14，原响应检查再拒绝。STA18加21且C20时仍重复；只有21时为晚交。选中18之后无归属19、新owner21时，补查19报错，再交接21；若旧owner重复22仍报告，后续无归属23不误报新段。

功能特性与修改前后：独立代码复核 R1 指出原实现先写摘要、找不到原记录仍返回1，可能覆盖同ROB旧摘要。本次将存在性校验放在任何摘要赋值之前；`completion_seen`先用于认证存在，再清零用于只跳过一条原记录。没有新增字段、重选当前status或扩大查询边界。正确性检查由第6.10a节的三个负例及既有同sample重复场景表达，尚未运行。


## 5. 只读API与主RM接入


### 5.1 三方封闭适配

抽象功能描述：普通MMIO提交比较以冻结UID/ROB/dynamic/C/reset调用本入口，结合路径与独立响应水位取得实际完成；不读取当前status来构造actual。

源码：`mem_ut/ver/ut/memblock/seq/base_seq_help/memblock_rm_readonly_api.sv:723`，`read_dut_mmio_store_writeback_for_rm()`。

```systemverilog
function bit memblock_rm_readonly_api::read_dut_mmio_store_writeback_for_rm(input memblock_uid_t uid,
    input memblock_rob_key_t key, input int unsigned dynamic_epoch,
    input longint unsigned commit_sample, input longint unsigned reset_epoch,
    input longint unsigned path_watermark, output dut_writeback_view_t view,
    output bit pending, output string detail);
    view='0; pending=0; detail=""; void'(get());
    if(commit_sample==0 || reset_epoch!=memblock_sync_pkg::get_l2tlb_current_reset_epoch()) begin
        detail="MMIO Store冻结提交/reset身份无效"; return 0;
    end
    if(path_watermark<commit_sample || mem_access_base_sequence::uncache_history_sample_watermark<commit_sample) begin
        pending=1; detail="等待MMIO Store提交边界路径/独立响应水位"; return 0;
    end
    return m_dut_writeback_observer.read_mmio_sta0_by_rob(key,uid,dynamic_epoch,
        commit_sample,reset_epoch,view,pending,detail);
endfunction
```
中文伪代码：清输出并取得已有只读单例。C为0或reset非当前运行时失败；路径或独立响应水位小于C时仅pending，不把C改成现在。两方齐后调用WB专属查询，后者再检查完整WB水位及全部候选。这个入口不调用check_until清理错误、不生成窗口，也不改任何原Uncache通知/解析行为。


### 5.2 原记录登记透传

抽象功能描述：主RM成功段把捕获阶段保留的原记录与冻结C/reset传给WB审计，接口只写RM自有消费摘要。

源码：`mem_ut/ver/ut/memblock/seq/base_seq_help/memblock_rm_readonly_api.sv:740`，`mark_dut_mmio_completion_consumed_for_rm()`。

```systemverilog
function bit memblock_rm_readonly_api::mark_dut_mmio_completion_consumed_for_rm(input dut_writeback_view_t completion,
    input longint unsigned commit_sample, input longint unsigned reset_epoch);
    void'(get());
    return m_dut_writeback_observer.mark_mmio_completion_consumed(completion,commit_sample,reset_epoch);
endfunction
```
中文伪代码：确保只读单例存在，原样把三个参数交给mark_mmio_completion_consumed并返回结果。没有read_status、read_cmo或其它重新选择调用，所以status动态身份后来变化也不会把新WB替代原完成。


### 5.3 冻结提交与独立异常捕获

抽象功能描述：主RM在构造提交item后获取实际完成，普通MMIO分支核验提交事件身份并与独立响应比较；CMO和Load仍使用其原分支。

源码：`mem_ut/ver/ut/memblock/env/src/memblock_rm/memblock_rm.sv:2109`，`observer_capture_commit_actual()`。

```systemverilog
    if (item.kind == RM_LS_KIND_STORE && item.uncache_path &&
        !item.uncache_nc_path && item.expected_exception==0) begin
        memblock_rm_readonly_api::dut_writeback_view_t store_view;
        rm_commit_reference reference;
        bit pending;
        string detail;
        observer_mmio_selected_by_uid.delete(item.uid);
        if(!commit_reference_by_uid.exists(item.uid)) begin
            ls_model.set_error(RM_LS_ERR_EXCEPTION_MISMATCH,"MMIO Store缺少冻结提交事件"); return 0;
        end
        reference=commit_reference_by_uid[item.uid];
        // C只来自同步提交事实，等待证据不能移动C；当前status不参与选择或重标raw记录。
        if(reference==null || reference.event_item.uid!=item.uid || main_view.uid!=item.uid ||
           reference.event_item.dynamic_epoch!=item.dynamic_epoch ||
           reference.event_item.rob_key!=memblock_rob_key_t'{flag:main_view.rob_idx_flag,value:main_view.rob_idx_value} ||
           reference.event_item.rob_key!=memblock_rob_key_t'{flag:item.rob.flag,value:MEMBLOCK_ROB_VALUE_W'(item.rob.value)} ||
           reference.event_item.reset_epoch!=item.reset_epoch ||
           reference.event_item.reset_epoch!=observer_program_reset_epoch ||
           reference.event_item.reset_epoch!=memblock_sync_pkg::get_l2tlb_current_reset_epoch()) begin
            ls_model.set_error(RM_LS_ERR_EXCEPTION_MISMATCH,"MMIO Store冻结提交身份不一致"); return 0;
        end
        if (!ro.read_dut_mmio_store_writeback_for_rm(item.uid,reference.event_item.rob_key,
            item.dynamic_epoch,reference.event_item.commit_sample,reference.event_item.reset_epoch,
            uncache_errors.path_watermark,store_view,pending,detail)) begin
            observer_pending_evidence=pending;
            ls_model.set_error(pending ? RM_LS_ERR_D_ERROR_NOT_READY : RM_LS_ERR_EXCEPTION_MISMATCH,detail);
            return 0;
        end
        if(!uncache_errors.apply_store_expectation(item,store_view.sample_seq,detail)) begin
            observer_pending_evidence=uncache_errors.observation_pending();
            ls_model.set_error(RM_LS_ERR_D_ERROR_NOT_READY,detail); return 0;
        end
        if(store_view.exception_vec !== item.expected_exception) begin
            ls_model.set_error(RM_LS_ERR_EXCEPTION_MISMATCH,"MMIO Store STA0异常与独立响应不匹配"); return 0;
        end
        observer_mmio_selected_by_uid[item.uid]='{completion:store_view,
            commit_sample:reference.event_item.commit_sample,reset_epoch:reference.event_item.reset_epoch};
    end
```
中文伪代码：进入普通同步MMIO且前置期望异常为0的Store分支时，先删本UID旧暂存；缺提交事件立即错误。取已同步捕获的reference，逐一核对event UID与main UID、dynamic、main/item完整ROB、item/reset、RM运行reset及当前运行reset。随后用event固定C/reset和原Uncache路径水位调用新API；只在pending为1时允许原有限等待，其它失败设置严格异常不匹配。选中后继续原apply_store_expectation：由原独立token/D/consume、地址、mask、data、denied/corrupt及写生效事实更新期望；其原错误与query_pending不清除。再用!==比较原始异常，成功才把原选中record/C/reset写入暂存。前置翻译异常仍走原路径；响应新置异常后仍可登记，不能再用expected_exception==0作登记资格。


### 5.4 核心比较成功后登记

抽象功能描述：既有主RM提交流程在ls_model.commit成功后登记MMIO消费摘要，使比较游标离开后仍有人审计尾拍；不改变提交放行。

源码：`mem_ut/ver/ut/memblock/env/src/memblock_rm/memblock_rm.sv:2830`，`observer_process_current_commit()`。

```systemverilog
    // 只在核心比较成功后登记先前选中的原记录；响应异常可能已改expected_exception，不能据此漏登记。
    if(compare_result && observer_mmio_selected_by_uid.exists(item.uid)) begin
        if(!ro.mark_dut_mmio_completion_consumed_for_rm(observer_mmio_selected_by_uid[item.uid].completion,
            observer_mmio_selected_by_uid[item.uid].commit_sample,observer_mmio_selected_by_uid[item.uid].reset_epoch))
            `uvm_error("RM_MMIO_DUPLICATE_COMPLETION","MMIO提交后终态审计注册失败")
    end
    if(ls_model.current_uid!=uid_before) begin
        observer_mmio_selected_by_uid.delete(item.uid);
```
中文伪代码：本段位于原核心commit及原CMO成功登记之后。核心返回成功且暂存存在时，仅把暂存的原记录、C/reset交只读登记API；登记失败发布RM_MMIO_DUPLICATE_COMPLETION。游标已经消费当前项时删除暂存，再继续原异常地址与参考释放流程。核心失败不会登记；Uncache此前UVM错误不会因本段成功而被清除或变成整条链通过。原CMO成功段逐字保留。


### 5.5 暂存初始化与reset清理

抽象功能描述：原提交捕获和后台消费共用的初始化入口额外清理运行身份已变化的MMIO暂存；其原程序配置及错误规则保留。

源码：`mem_ut/ver/ut/memblock/env/src/memblock_rm/memblock_rm.sv:267`，`observer_ensure_program_initialized()`。

```systemverilog
    ro=memblock_rm_readonly_api::get();
    if (observer_program_reset_epoch!=memblock_sync_pkg::get_l2tlb_current_reset_epoch())
        observer_mmio_selected_by_uid.delete();
    if (!ro.framework_ready_for_rm() ||
        !ro.read_framework_context_for_rm(framework_view) || !framework_view.valid ||
        !framework_view.main_table_ready || framework_view.main_trans_num==0) return 0;
```
中文伪代码：取得只读单例后，若RM保存的运行reset不同于当前运行，先删除MMIO暂存，再执行原framework就绪检查和原配置逻辑。因此framework尚未ready时也不留下可消费的旧选择。build_phase在原commit_reference清理位置同时删除暂存；正常消费清理则由主提交成功/已消费段完成。


关键复用子函数说明：原 `apply_store_expectation()`仍调用 `check_until()`推进真实被动链，水位不足设置自身pending，唯一segment及完整ROB/SQ绑定后检查token、D和内部consume不晚于实际完成，再核地址/mask/有效数据、响应异常和接受写的生效时间。链错误原样由 `fail()`递增计数并发 `RM_UNCACHE_ERROR`。`ls_model.commit()`继续独立核对提交ROB/异常并应用已认证写效果；本次只在其成功后附加审计登记，没有给它新增控制接口。

## 6. Soft组合测试与用例清单

入口保持 `soft_test_tc_rm_uncache_error` → `rm_uncache_error_soft_test_t.run()`。既有CMO入口 `soft_test_tc_rm_cmo_request` 留给主端执行；本轮未改CMO自测源码。52项pool047 CSV细分了循环内每个可独立判定子场景（原49项加R1新增3项），状态均待执行。原17行历史状态未重写，不能将旧103 checks PASS解释为新测试已执行。


### 6.1 原始记录构造

抽象功能描述：自测为新查询构造端口同形的值型actual输入，独立于原响应链生成；不是从期望异常复制结果。

源码：`mem_ut/ver/ut/memblock/env/src/memblock_rm/soft_test_rm_uncache_error_observer.sv:342`，`mmio_sta_record()`。

```systemverilog
function memblock_rm_readonly_api::dut_writeback_view_t mmio_sta_record(input longint unsigned sample);
        memblock_rm_readonly_api::dut_writeback_view_t record;
        record='0; record.valid=1; record.source_kind=2; record.lane=0;
        record.rob_valid=1; record.rob_flag_valid=1; record.rob_value=3;
        record.owner_valid=1; record.owner_uid=0; record.owner_dynamic_epoch=4;
        record.exception_valid=1; record.trigger_valid=1; record.flush_pipe_valid=1; record.debug_valid=1;
        record.debug_is_mmio=1; record.sample_seq=sample; record.sample_flush_epoch=9;
        return record;
    endfunction
```
中文伪代码：清零记录后设置有效STA0、完整ROB0/3、owner0/dynamic4、必要元信息和给定sample，debugMMIO为1。异常默认0，故障测试显式改实际异常。此helper不改任何status；其四态字段保留后续注入X的能力。


### 6.2 独立链与WB实例准备

抽象功能描述：每个子场景重建现有真实helper组合的Uncache请求/响应事实和专用WB observer，隔离上一个子场景的摘要。

源码：`mem_ut/ver/ut/memblock/env/src/memblock_rm/soft_test_rm_uncache_error_observer.sv:353`，`setup_mmio_sta()`。

```systemverilog
function void setup_mmio_sta(input bit denied=0);
        longint unsigned token;
        setup(0); token=segment_case(0,denied,1,0); finish_watermark(20);
        memblock_rm_readonly_api::m_dut_writeback_observer=new("mmio_sta_soft_wb");
        memblock_rm_readonly_api::m_dut_writeback_observer.publish_sample_watermark(20);
    endfunction
```
中文伪代码：先调用原setup(false)建立owner、真实SQ enqueue；segment_case建立真实SQ请求、分配、独立A/token/接受写、外D及内部consume，finish_watermark推进至20并运行原检查。然后给只读API安装新的生产WB observer，并通过相同水位发布函数封闭20。denied参数由独立响应事实产生期望，WB异常不由此函数合成。


### 6.3 自测读取适配

抽象功能描述：给各子场景统一传递固定C、当前reset及真实observer路径水位，所有候选与元信息逻辑由生产API执行。

源码：`mem_ut/ver/ut/memblock/env/src/memblock_rm/soft_test_rm_uncache_error_observer.sv:361`，`read_mmio_sta()`。

```systemverilog
function bit read_mmio_sta(input longint unsigned commit_sample,
        output memblock_rm_readonly_api::dut_writeback_view_t selected,
        output bit pending, output string detail);
        memblock_rm_readonly_api ro;
        ro=memblock_rm_readonly_api::get();
        return ro.read_dut_mmio_store_writeback_for_rm(0,'{flag:0,value:3},4,commit_sample,
            memblock_sync_pkg::get_l2tlb_current_reset_epoch(),observer.path_watermark,selected,pending,detail);
    endfunction
```
中文伪代码：取得只读单例，以固定owner0/dynamic4/ROB0/3和调用者C查询，路径水位取真实observer，返回原selected/pending/detail。不取最新、不另写一个测试版选择器，也不清错误。


### 6.4 完整正向比较

抽象功能描述：组合执行生产新查询、原独立响应认证、四态异常、真实核心提交和原记录成功登记，为正向用例提供实际判定。

源码：`mem_ut/ver/ut/memblock/env/src/memblock_rm/soft_test_rm_uncache_error_observer.sv:372`，`compare_mmio_sta()`。

```systemverilog
function bit compare_mmio_sta(input longint unsigned commit_sample, output string detail);
        memblock_rm_readonly_api ro;
        memblock_rm_readonly_api::dut_writeback_view_t selected;
        rm_ls_program_item_t item;
        rm_ls_model_t model;
        bit pending;
        byte unsigned value;
        ro=memblock_rm_readonly_api::get(); item=make_item(0); item.translation_valid=1;
        item.reset_epoch=memblock_sync_pkg::get_l2tlb_current_reset_epoch();
        if(!read_mmio_sta(commit_sample,selected,pending,detail)) return 0;
        if(!observer.apply_store_expectation(item,selected.sample_seq,detail)) return 0;
        if(selected.exception_vec !== item.expected_exception) begin detail="MMIO STA0四态异常不匹配"; return 0; end
        model=new();
        if(!model.configure(1) || !model.add_item(item) || !model.commit(item.rob,selected.exception_vec)) begin
            detail=model.last_error_text; return 0;
        end
        expect_true(model.current_uid==1 && model.consumed_commit_count==1 && item.uncache_effect_applied,
            "MMIO核心提交未消费一次独立写效果");
        expect_true(model.read_expected_memory_byte(64'h80001000,value) && value==8'h11,
            "MMIO真实核心未记录已接受写字节");
        return ro.mark_dut_mmio_completion_consumed_for_rm(selected,commit_sample,item.reset_epoch);
    endfunction
```
中文伪代码：创建独立指令item并补齐翻译有效和当前reset；以相同C取得原selected，失败立即返回。调用原apply_store_expectation，失败原样返回；实际异常与期望四态不等则拒绝。创建真实rm_ls_model，configure/add_item/commit失败返回真实错误；成功必须消费恰一次、应用写效果且期望内存首字节确为0x11，最后仅登记同selected/C/reset。不会在测试里预置核心PASS或终态。


### 6.5 年轻redirect与同拍响应

抽象功能描述：正向组合检查无redirect及跨一次/多次年轻redirect的冻结标签，并验证消费同sample完成和独立denied仍可比较。

源码：`mem_ut/ver/ut/memblock/env/src/memblock_rm/soft_test_rm_uncache_error_observer.sv:398`，`check_mmio_sta_redirect_and_consume()`。

```systemverilog
        for(int redirects=0;redirects<3;redirects++) begin
            setup_mmio_sta(); record=mmio_sta_record(18);
            // 代表无redirect/一次/多次年轻redirect的冻结标签，不调用主动redirect驱动。
            data.status_by_uid[0].sta_instance_flush_epoch_valid=1;
            data.status_by_uid[0].sta_instance_flush_epoch=7;
            record.sample_flush_epoch=7+redirects;
            record.debug_is_mmio=redirects==2 ? 0 : 1;
            memblock_rm_readonly_api::m_dut_writeback_observer.sta0_history_by_rob[9'd3].push_back(record);
            expect_true(compare_mmio_sta(20,detail),$sformatf("合法MMIO跨年轻redirect数%0d失败：%s",redirects,detail));
            expect_true(observer.error_count==0 &&
                memblock_rm_readonly_api::m_dut_writeback_observer.mmio_terminal_by_rob[9'd3].completion===record,
                "MMIO登记未保留唯一原始完成");
        end
```
中文伪代码：分别构造实例flush7而raw标签7/8/9，第三种实际debugMMIO为0；各次只入一条sample18，真实组合比较必须成功、原链无错误且摘要逐字段等于原记录。这里仅模拟已冻结标签，不声称驱动了DUT redirect。同dynamic重放2次但只保留一条真实STA，完整组合仍通过；不读取最新issue补贴raw。另建独立denied链，STA异常AF、sample15与内部消费15同拍，仍须通过同一完整组合，避免擅自增加一拍下界。


### 6.6 水位、缺失、提前、重复、晚交

抽象功能描述：对固定C20构造不同证据到达情况，确认新API只在未封闭时pending，封闭后严格判定而非补交。

源码：`mem_ut/ver/ut/memblock/env/src/memblock_rm/soft_test_rm_uncache_error_observer.sv:422`，`check_mmio_sta_closed_boundary()`。

```systemverilog
        for(int producer=0;producer<3;producer++) begin
            setup_mmio_sta(); record=mmio_sta_record(18);
            memblock_rm_readonly_api::m_dut_writeback_observer.sta0_history_by_rob[9'd3].push_back(record);
            case(producer)
                0: memblock_rm_readonly_api::m_dut_writeback_observer.publish_sample_watermark(19);
                1: observer.path_watermark=19;
                2: mem_access_base_sequence::uncache_history_sample_watermark=19;
            endcase
            expect_true(!read_mmio_sta(20,selected,pending,detail) && pending,"未封闭C却认证MMIO完成");
            memblock_rm_readonly_api::m_dut_writeback_observer.publish_sample_watermark(20);
            observer.path_watermark=20; mem_access_base_sequence::uncache_history_sample_watermark=20;
            expect_true(read_mmio_sta(20,selected,pending,detail) && !pending && selected.sample_seq==18,
                "水位齐后未按原C选择原始记录");
        end
```
中文伪代码：依次仅把WB、路径、独立响应水位降为19，查询必须pending；推进三方到20后必须仍选择sample18。清历史但水位20时立即缺失失败，再加唯一21仍晚交失败。唯一14要先被新查询保留，再由原consume15检查拒绝。最后分别给14增加18和21，均必须报告重复，验证响应前候选及C后额外记录不被删掉。


### 6.7 身份与元信息负例

抽象功能描述：独立改变实际归属、完整ROB及必要元信息，确认缺证据与坏证据不能完成该UID，四态异常仍走实际比较。

源码：`mem_ut/ver/ut/memblock/env/src/memblock_rm/soft_test_rm_uncache_error_observer.sv:462`，`check_mmio_sta_identity_and_metadata()`。

```systemverilog
        for(int identity=0;identity<4;identity++) begin
            setup_mmio_sta(); record=mmio_sta_record(18);
            case(identity)
                0: record.owner_uid=1;
                1: record.owner_dynamic_epoch=5;
                2: record.rob_flag=1;
                3: record.owner_valid=0;
            endcase
            memblock_rm_readonly_api::m_dut_writeback_observer.sta0_history_by_rob[
                {record.rob_flag,record.rob_value}].push_back(record);
            expect_true(!read_mmio_sta(20,selected,pending,detail) && !pending,"不同owner/dynamic/ROBflag或无owner被借用");
        end
```
中文伪代码：循环四种只有不同UID、dynamic、ROB flag和无owner的记录，固定查询全部拒绝且非pending。再循环19种valid/source/lane、ROB存在性/仅value/值X/flagX/错value、异常/trigger/flush/debug存在性、flush1/X、NCIO1/X、MMIOX和sample0，故意把损坏记录放在查询key，元信息合同必须直接拒绝。另放异常X，查询必须保留X，完整比较在四态异常阶段失败；不同reset查询严格拒绝。CSV对每个分支各一行。


### 6.8 成功后与登记前尾拍

抽象功能描述：验证普通MMIO完成后所有可区分额外STA0都被审计，并检验延迟登记的历史时序和原选择保真。

源码：`mem_ut/ver/ut/memblock/env/src/memblock_rm/soft_test_rm_uncache_error_observer.sv:520`，`check_mmio_sta_terminal_audit()`。

```systemverilog
        for(int kind=0;kind<4;kind++) begin
            setup_mmio_sta(kind==3); record=mmio_sta_record(18);
            if(kind==3) record.exception_vec[7]=1;
            memblock_rm_readonly_api::m_dut_writeback_observer.sta0_history_by_rob[9'd3].push_back(record);
            expect_true(compare_mmio_sta(20,detail),"MMIO审计前真实组合比较失败");
            tail=record; tail.sample_seq=21;
            if(kind==1) tail.exception_vec[7]=1;
            if(kind==2) begin
                tail.owner_valid=0; data.uid_by_active_rob.delete(); data.status_by_uid[0].active=0;
            end
            if(kind==3) tail.exception_vec=0;
            catcher=new("RM_MMIO_LATE_COMPLETION"); uvm_report_cb::add(null,catcher);
            memblock_rm_readonly_api::m_dut_writeback_observer.audit_mmio_sta0(tail);
            uvm_report_cb::delete(null,catcher);
            expect_true(catcher.caught==1 && memblock_rm_readonly_api::m_dut_writeback_observer.mmio_late_error_count==1,
                "MMIO额外完成被误用CMO尾拍豁免");
        end
```
中文伪代码：四次完整比较后分别注入正常重复、fault重复、退休ownerless及fault后normal；只捕获RM_MMIO_LATE_COMPLETION，必须报告一次且计数1。再先选择18、乱序保存新owner21和ownerless19，并把当前status改成新dynamic；登记必须按sample先报19一次且摘要仍等于原selected。另加同sample完全相同副本，登记仅能跳过一次原记录，必须报第二条。最后历史先新owner19再旧owner21及ownerless22，必须只报旧owner21一次，后续实时ownerless不再误报旧段。


### 6.9 原链错误不被清除

抽象功能描述：以实际原apply检查产生错误，验证新查询不清除、吞掉或改成pending，也不在比较失败时登记。

源码：`mem_ut/ver/ut/memblock/env/src/memblock_rm/soft_test_rm_uncache_error_observer.sv:581`，`check_mmio_sta_chain_error_preserved()`。

```systemverilog
function void check_mmio_sta_chain_error_preserved();
        memblock_rm_readonly_api::dut_writeback_view_t record,selected;
        rm_uncache_expected_report_catcher catcher;
        rm_uncache_error_observer::segment_id_t id_v;
        bit pending;
        string detail;
        setup_mmio_sta(); record=mmio_sta_record(18);
        memblock_rm_readonly_api::m_dut_writeback_observer.sta0_history_by_rob[9'd3].push_back(record);
        id_v=observer.segments_by_owner[64'd4][0];
        // 改坏已冻结真实请求的数据，让原apply实际报告，而非直接植入错误计数。
        observer.segment_by_id[id_v].request.data[7:0]=8'hff;
        catcher=new("RM_UNCACHE_ERROR"); uvm_report_cb::add(null,catcher);
        expect_true(!compare_mmio_sta(20,detail) && !observer.observation_pending(),"原链数据错误被改为pending或成功");
        uvm_report_cb::delete(null,catcher);
        expect_true(catcher.caught==1 && observer.error_count==1,"原RM_UNCACHE_ERROR报告或计数丢失");
        expect_true(read_mmio_sta(20,selected,pending,detail) && observer.error_count==1,
            "新只读查询清除了原链错误");
        expect_true(memblock_rm_readonly_api::m_dut_writeback_observer.mmio_terminal_by_rob.num()==0,
            "独立响应比较失败仍登记MMIO终态");
    endfunction
```
中文伪代码：建立正常真实请求/响应及唯一WB后，改坏被冻结segment请求的首字节；完整比较必须在原apply处失败且非pending。只捕获RM_UNCACHE_ERROR，确认恰一次及observer错误计数1。再做新只读查询，允许实际证据选择成功但原错误计数仍1，终态摘要仍为空。这证明“查询成功”不等于原链错误获得豁免。


### 6.10 新owner接管及reset

抽象功能描述：成功后检查明确新owner的正常输出不会误算旧尾拍，并验证单ROB摘要替换、重复登记和reset清理。

源码：`mem_ut/ver/ut/memblock/env/src/memblock_rm/soft_test_rm_uncache_error_observer.sv:632`，`check_mmio_sta_takeover_and_reset()`。

```systemverilog
        memblock_rm_readonly_api::m_dut_writeback_observer.clear_history();
        expect_true(memblock_rm_readonly_api::m_dut_writeback_observer.sample_watermark==0 &&
            memblock_rm_readonly_api::m_dut_writeback_observer.mmio_terminal_by_rob.num()==0 &&
            memblock_rm_readonly_api::m_dut_writeback_observer.mmio_late_error_count==0,
            "reset未清MMIO水位/摘要/计数");
        expect_true(!read_mmio_sta(20,selected,pending,detail) && pending,"reset后旧水位借证");
        memblock_rm_readonly_api::m_dut_writeback_observer.publish_sample_watermark(20);
        expect_true(!read_mmio_sta(20,selected,pending,detail) && !pending,"reset后旧历史借证");
        memblock_rm_readonly_api::m_dut_writeback_observer.audit_mmio_sta0(record);
        expect_true(memblock_rm_readonly_api::m_dut_writeback_observer.mmio_late_error_count==0,"reset旧摘要残留误报");
    endfunction
```
中文伪代码：旧实例先走完整组合，随后新UID1/dynamic5的真实值型STA21使旧无归属段关闭，再审计ownerless22不能报旧重复。把水位推进25并保存新owner原记录，调用同一生产API按新UID查询，再以该选中记录登记，摘要仍只一项；同owner重复登记必须失败。clear_history之后水位、摘要、计数为0，查询先pending，空拍推进后旧完成仍缺失，审计旧record不应被旧摘要误报。


### 6.10a R1登记必须有原始证据的负例

抽象功能描述：`check_mmio_sta_registration_requires_raw()`由soft的`run()`调用，使用生产只读登记API核验缺失原记录时的返回值、摘要和审计副作用，提供三个独立待运行子场景。

修改前没有覆盖“传入记录不存在”的负例。修改后，空历史传入合法元信息必须返回0且无摘要；有原历史时，把未参与元信息筛选的`data[0]`从X改为0，仍必须因全字段四态不等而拒绝；最后经真实组合先建立旧摘要，再尝试登记历史中不存在的新owner，旧摘要整体必须四态不变，审计计数保持0。

源码位置：`mem_ut/ver/ut/memblock/env/src/memblock_rm/soft_test_rm_uncache_error_observer.sv`，函数`check_mmio_sta_registration_requires_raw()`，旧摘要保护断言：

```systemverilog
        saved_terminal=wb.mmio_terminal_by_rob[9'd3];
        modified=record; modified.owner_uid=1; modified.owner_dynamic_epoch=5; modified.sample_seq=19;
        expect_true(!ro.mark_dut_mmio_completion_consumed_for_rm(modified,20,
            memblock_sync_pkg::get_l2tlb_current_reset_epoch()) &&
            wb.mmio_terminal_by_rob.num()==1 && wb.mmio_terminal_by_rob[9'd3]===saved_terminal &&
            wb.mmio_late_error_count==0,
            "缺失原始完成的失败登记覆盖或改动了旧摘要");
```
中文伪代码：保存真实组合成功登记后的完整摘要，构造相同ROB而UID/动态代数及sample不同的新完成，不把它放入历史。生产登记API必须返回0；摘要数量仍为1且整个摘要与保存值四态相等，补查错误计数仍为0。没有预置成功摘要或吞掉任何UVM错误。

调用关系：`run()`新增调用该检查函数；其前两个分支直接调用生产`mark_dut_mmio_completion_consumed_for_rm()`透传至WB `mark_mmio_completion_consumed()`，第三个分支先经`compare_mmio_sta()`合法建立摘要再调用同一入口。三个CSV独立条目见`pool047_mmio_sta_mark_*`，均待执行。既有takeover/reset已在新owner查询/登记前push原始record，本次保留并补注其必要性；原同sample完全相同副本的报告次数断言保持，仍只允许跳过一条。

### 6.11 自测调用接入

抽象功能描述：既有soft testcase的唯一入口继续运行原自测，并接入全部新场景；运行结束恢复只读API原WB句柄。

源码：`mem_ut/ver/ut/memblock/env/src/memblock_rm/soft_test_rm_uncache_error_observer.sv:644`，`run()`。

```systemverilog
function void run();
        memblock_rm_dut_writeback_observer saved_wb;
        saved_wb=memblock_rm_readonly_api::m_dut_writeback_observer;
        check_zero_success_and_partial(); check_zero_stop_negative(); check_zero_late_after_terminal_negative(); check_mmio_and_nc_scope(); check_notification_delay_enable(); check_variable_buffer_consumption(); check_source_reuse_and_reset(); check_sq_reuse_same_sample();
        check_merged_nc_one_notification(); check_notification_events();
        check_mmio_sta_redirect_and_consume(); check_mmio_sta_closed_boundary();
        check_mmio_sta_identity_and_metadata(); check_mmio_sta_terminal_audit();
        check_mmio_sta_registration_requires_raw();
        check_mmio_sta_chain_error_preserved(); check_mmio_sta_takeover_and_reset();
        memblock_rm_readonly_api::m_dut_writeback_observer=saved_wb;
        `uvm_info("RM_UNCACHE_ERROR_SOFT",$sformatf("%0d checks PASS",checks),UVM_LOW)
    endfunction
```
中文伪代码：保存原静态WB observer句柄；依次保留原zero/MMIO/NC/通知/source/SQ等测试，随后调用七个新检查函数，它们再调用四个新helper及生产API。结束恢复原句柄，最后才输出实际checks计数。新增测试没有成为未调用的孤立函数；本轮不调用run，打印PASS只是运行时路径，不是本review结论。


## 7. 正确性自查与待验收边界

已执行：目标diff人工核对、`git diff --check`、CSV标准解析/69行唯一性/全soft分类/52行新增待执行、七个新检查函数接入run的文本核对、函数和括号的基本文本检查。原实施静态记录为 `/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124/pool047_implementation_static_checks.json`，R1修后对应 `/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124/pool047_r1_static_checks.json`；两轮证据分别保留。

以HEAD逐函数文本对比，原CMO选择/消费登记/审计/报告、Load三种查询、原sample_lane、主RM CMO捕获/响应期望等函数体保持不变；`rm_uncache_error_observer.sv`整文件逐字节等于HEAD。该检查只证明保留原实现，不代表这些功能已经重新仿真通过。

本轮没有EDA、没有运行soft、没有fresh compile或原seed复测，也没有spawn、删除日志、Git提交或push。文本括号/调用检查不能替代SystemVerilog编译。所有52个pool047子场景CSV状态待执行；原历史PASS条目不构成本次验收。

主端待执行：R1修后独立源码复核；`soft_test_tc_rm_uncache_error`新旧组合与 `soft_test_tc_rm_cmo_request`原合同fresh compile运行；按pool047原配置 `basicTest / memblock_dispatch_real_smoke_vseq / tc_dispatch_real_smoke_flushsb / seed1429780015 / +MEMBLOCK_MAIN_TRANS_NUM=10000`、原timeout和其余冻结参数重新编译专项。保留原FAIL和波形身份，不能用debug或本静态检查增加PASS；原49 ABORTED/75 PENDING在主端验收前不得据此恢复。

固有边界：STA0无硬件UID/SQ/token，owner来自采样当拍active map。若隐藏旧输出在新owner活跃时到达且所有可见身份、时序和payload都恰与新合法输出相同，当前裸ROB端口无法区分；本轮不声称证明原attempt或补足全部伪装旧来源。没有可靠生命周期边界的更早ownerless不补贴UID；只有可区分的错owner、重复、提前、晚交、异常或元信息错误受到本合同检查。valid为X不建记录仍沿用原诊断合同。

## 8. Plan 对齐检查

查找过 `AI_DOC/plan/test_framework/plan/undo`、`do`和 `AI_DOC/plan/rm_plan`，未找到pool047专项仓库内正式plan。本次直接按用户指定的E下v2审定方案执行；相关基础方案为 `AI_DOC/plan/rm_plan/do/memblock_nonvector_d_error_path_classification_plan_20261110.md`，其真实响应与STA完成责任延续。没有将本次方案冒写为整个基础plan重新验收通过。

| 审定合同 | 本轮实现落点 | 静态对齐结论 |
|---|---|---|
| 不设floor、同owner全计数且C后额外也不能筛掉 | `read_mmio_sta0_by_rob`先计数再验sample | 对齐 |
| 冻结C及UID/dynamic/完整ROB/reset | 主RM冻结reference核对与暂存 | 对齐 |
| WB全部lane后空拍水位，三方封闭C | run末发布、API双水位、observer WB水位 | 对齐 |
| 复用原apply/check_until与通知错误 | 原文件逐字节保留，组合负例定向核验 | 静态对齐、动态待验 |
| 完整元信息、flush/NCIO确定0、MMIO已知可0、异常X保留 | 元信息函数及主RM四态比较 | 对齐 |
| 成功后登记原记录而非重选status | RM暂存透传，mark先认证局部原始历史存在 | R1已修正，待独立复核 |
| 登记前按sample补查、旧owner重复优先、实时逐STA0 | 局部排序回放与audit | 对齐 |
| CMO及Load原合同、有限性能和固有盲区 | 原函数体保留、物理ROB摘要、本文边界 | 对齐 |
| 软件正负测试与逐场景CSV | 七个新检查函数、52行 | 已接入，全部待运行 |

### 8.1 实现与 Plan 不一致项

原实施自查未发现不一致的表述已由独立代码复核 R1 更正：原mark缺少原记录存在性前置条件。本次已将该条件落实到任何摘要写入之前，登记合同的实现项已关闭；修后独立复核与动态验证尚未完成，不能据此签署review通过。未执行的soft、fresh compile、独立代码复核及原seed复测明确待主端完成，不写成已验收。第一版方案的响应下界被第二轮审定正式撤销，本次没有恢复它。

### 8.2 Plan 未说明但 Coding 落实的细节

工程细节是使用 `ownerless_audit_open` 保存明确新owner交接后的无归属段状态，以及同sample完全相同原记录只跳过一次。它们具体实现审定要求，未增加对外合同。局部历史复制后排序以保证补查顺序；新helper分成元信息、只读查询、登记与审计，便于soft复用生产逻辑。上述字段、循环和关键源码已在第3、4、6章给出并紧跟中文伪代码，不新增主动状态机或接口；不要求修改审定方案即可review。

## 9. 非本次修改的逻辑分析

初始脏改清单及内容摘要保存在 `/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124/pool047_implementation_baseline.json`。原实施修改集合限于第2章列出的四份源码、CSV、W48最后章、本review以及E下交接/检查产物；R1本轮仅改两份SV、CSV、本review和E下交接/检查产物，其余文件以R1基线作逐字节保留核对；没有回滚、覆盖、暂存或提交无关文件。

| 类别 | 初始已存在方向/文件 | 本轮判断 |
|---|---|---|
| 文档/规则整理 | AGENTS、Buglist规则、W47/W48 RTL Buglist、redirect flow、cancel既有plan与未跟踪plan/review | 保留原样，不对其全部diff签正确性结论 |
| 其他RM | `rm_dcache_error_observer.sv`、fast replay/shared context相关文档 | 属于DCache错误运输或公共参考上下文，另行review |
| 其他框架 | `common_data_transaction.sv`、`memblock_dispatch_types.sv` | 公共取消/状态维护，只使用现存接口，未修改 |
| 其他定向测试 | `soft_test_memblock_pending_mmio_directed_sequence.sv` | 既有pending-MMIO激励功能，未纳入本次修改 |
| 被动连接 | `tb/cmo_path_agent_connect.sv` | 既有采样变化，未触碰connect |
| 测试配置/记录 | basic_all、dcache_error及cancel CSV | 其他任务执行记录，未改配置或其PASS信用 |
| 本周RM周文件 | W48前序全部章节 | 只更新pool047最后章，前序字节内容保留 |
| 仿真/生成产物 | 既有build/rtl和原日志/波形 | 不生成、不清理、不重新认证全部运行输入 |
| 未知/其它后续变化 | 初始清单以外的外部修改 | 不推定为本轮结果，需要其自身审查 |

交接记录列出最终文件SHA256、主要逻辑、soft入口和主端待编译边界。状态为“实现已交接、待验证”，不表示回归COMPLETE。

## 10. R1修正结案与R2结果解释（2026-11-27）

R1状态：**最小代码修正已落实，登记合同的实现项关闭；修后独立复核、编译和仿真待执行**。依据为E下`pool047_code_review.md`，本轮不改写该独立报告，不自称独立review通过。代码仅修改WB的mark和soft新增检查/调用，takeover只加必要注释；CSV增加3行，总69行，其中52个pool047子场景均待执行。W48和其它原有脏文件本轮保持原样。

R2为非阻断说明，主RM源码和局部PASS日志语义保留。局部PASS仅表示ROB/data/exception核心比较阶段成功；登记失败或历史补查产生的UVM错误仍必须使完整测试判失败，不能用局部PASS抵消错误或认定终态审计通过。soft定向捕获预期错误的规则保持原合同。

最终SHA256见下表及E下`pool047_r1_fix_handoff.md`；本表不包含本文自身，避免循环摘要。原实施的全部源码、CSV和Buglist当前身份另在更新后的`pool047_implementation_handoff.md`列出。只执行文本/CSV/内容保留检查，不运行EDA或soft，不启动子代理、不删除日志、不提交或推送Git。

| 文件（W相对路径） | 最终SHA256 |
|---|---|
| `mem_ut/ver/ut/memblock/seq/base_seq_help/memblock_rm_dut_writeback_observer.sv` | `a6830e9d7e5898f0ac20d8c217f50eb47dd29d90790cb28fe3be2ad14d6516c7` |
| `mem_ut/ver/ut/memblock/seq/base_seq_help/memblock_rm_readonly_api.sv` | `2a4c385c325dfb4da06b8bee8604b6889755b005d77db938c8c3edd2de301b7f` |
| `mem_ut/ver/ut/memblock/env/src/memblock_rm/memblock_rm.sv` | `92c84f9d7fc0c0648f0ba7e7d51ff9e5cb3de706179259477defc694c13e8e27` |
| `mem_ut/ver/ut/memblock/env/src/memblock_rm/soft_test_rm_uncache_error_observer.sv` | `9babb4a2a978fdf2372f1abd952bdf458b71abb2dca75c17f2d272cafff28b16` |
| `AI_DOC/seq/memblock_uncache_error_soft_framework_testcases_20261111.csv` | `550815d9fffbacbc318ef3b3daefcbead7e4fdb251a15a49f317bbf0b185bf82` |
| `AI_DOC/buglist/rm/v2/rm_buglist_2026-W48_20261123.md` | `c497f5d2eb80569e6446614b2e9584945fbca8007624321293dc262d37630784` |
