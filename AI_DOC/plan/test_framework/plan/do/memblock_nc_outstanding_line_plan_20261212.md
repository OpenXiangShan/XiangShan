# MemBlock V2 NC 多在途 Line 补测方案（2026-12-12）

## 1. 术语与目标

NC 指页表 PBMT=1 的非缓存访问；PBMTE 允许 RTL 使用 PBMT。多在途指通过 `uncache_write_outstanding_enable` 允许多笔访问同时占用 Uncache 项。A/D 分别是顶层 TileLink 请求/响应，source 标识匹配关系。U2 检查高号 NC Store 作为前递候选，U3 检查高号项保存 D 的属性。U1 的合并须另验旧 A 发送前的合法窗口，本方案仅观察附带命中。

## 2. 改动边界与激励

静态 Sv39 writer 支持 PBMTE，但把 outstanding 绑为 0；初始随机 CSR writer 可设 outstanding，但没有本场景需要的 PBMTE 组合。采用场景专用子类，不改公共字段、默认行为、RM、调度或 D responder。使用现有 `cov_uncache_d_denied` 的 PBMTE=1、S1 PBMT=1 和静态 CSR 模式，将故障率先清零，延长 D 延迟以提升高槽驻留。

- `memblock_nc_outstanding_line_csr_sequence::configure_static_sv39_xaction()` 抽象职责：继续生成静态 Sv39 的同一完整 CSR transaction，只对专项把 outstanding 置 1。先调用父类；然后核实 mPBMTE=1 并设置对应顶层字段；仍由父类原 agent 发布，保留原 PMP 初始化及镜像等待。
- `memblock_nc_outstanding_line_vseq::start_static_csr_sequence()` 抽象职责：为本场景选择唯一静态 CSR producer。用 UVM factory 在原 `p_sequencer.csr_ctrl_sqr` 启动该子类。新增一个 SV 文件并登记 `seq_pkg.sv` 与 `seq.f`；不新增 testcase 或 plusarg。
- 短试：64 笔合规 NC Load（261212307）；随后 96/128 笔 Load/Store（261212308/309）分别拉长 D 延迟并增加 Store 比例；触发故障的用例在无错数据与归属通过后单独审定。若 end check 暴露当前多在途采集缺口，保留原证据，单独履行缺陷分析。

## 3. 验收

确认 CSR monitor 与实际 CSR 模式、仅由真实 miss 回包产生 NC、至少观察 source=1 的 A 到匹配 D。分别以内部只读槽状态和实际 Line 校验 U2 前递候选、U3 高号槽响应字段是否写入。用例通过、覆盖率命中分别记录；不存在高号槽或 RM 未通过时，不能把 Line 判为闭合。基础冒烟保持通过。

独立审查：`sta_tests` 同意试点；须将新 VSEQ 加入 `basicTest.sv` 的 `vseq_starts_l2tlb()` 和 `vseq_owns_static_mmu_csr()`，避免 responder 缺失或 agent 双重驱动。保持 topology=0 和无动态 CSR/fence。

## 执行结果

307–309 及 320–323 共 7/7 PASS；source=15 和实际高槽占用得到观察。U1 新增 187、U2/U3 各新增 30，均闭合。证据：~/.tmp/atomic_sta1_coverage/nc_slots.bAsAKy/results/results.tsv、lsq_middle_nc.lptxcT/results/results.tsv，urg_middle.FeW7jo。
