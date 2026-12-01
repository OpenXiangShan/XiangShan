# 用户确认的分析范围

更新日期：2026-11-29；V2，当前工作树 `mem_ut_uvm_v2`。本文件取代此前 51 类型全部展开的分工。

- 共24份正式模块分析：16个公共访存/队列/翻译/保护模块、6个向量模块、2个预取模块。
- 三种 TLBNonBlock 只分析一个家族，采用实际 `TLBNonBlock` load 变体作为主代表；在同一份文档列出 store/prefetch 实际接口差异，不能假设完全相同，也不再分成3份或3套特性。
- 按用户要求额外展开 `LsqWrapper` 下的 `LoadQueue`、`StoreQueue`。这是本次唯一二级模块边界例外；不再下钻其子模块。
- 排除 `PTWRepeaterNB`、`L2TLBWrapper`。保留 `PTWNewFilter`。
- 其余互连/桥接、流水、复位、性能计数和 MBIST 暂不分析；包含 FrontendBridge。
- 向量访存、预取分别单独分析，在最终 MemBlock 树中各自作为一级特性，不能混进标量分支。用户“所有预期”按上下文理解为“所有预取”。
- 每个condition必须只用允许边界的当前IO信号组合，具有精确有效门控。禁止prev或内部状态成为正式condition；难以组合覆盖的原始拆分重拆为可直接界定的IO抽象场景；不把代理条件当原始历史场景已覆盖。正确性预期单列。
- 原始75实例/51类型 inventory仅记录层次事实，不是本次覆盖分母。排除模块初稿已移到用户临时目录备份，不作为交付。

## 正式模块文件

- `modules/LoadUnit.md`
- `modules/StoreUnit.md`
- `modules/MemExeUnit.md`
- `modules/LoadMisalignBuffer.md`
- `modules/StoreMisalignBuffer.md`
- `modules/AtomicsUnit.md`
- `modules/LsqWrapper.md`
- `modules/LoadQueue.md`
- `modules/StoreQueue.md`
- `modules/Sbuffer.md`
- `modules/DCacheWrapper.md`
- `modules/Uncache.md`
- `modules/TLBNonBlock.md`
- `modules/PTWNewFilter.md`
- `modules/PMP.md`
- `modules/PMPChecker_12.md`
- `modules/VLSplitImp.md`
- `modules/VSSplitImp.md`
- `modules/VLMergeBufferImp.md`
- `modules/VSMergeBufferImp.md`
- `modules/VSegmentUnit.md`
- `modules/VfofBuffer.md`
- `modules/SMSPrefetcher.md`
- `modules/L1Prefetcher.md`
