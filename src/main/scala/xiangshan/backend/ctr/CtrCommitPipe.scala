/***************************************************************************************
* Copyright (c) 2020-2021 Institute of Computing Technology, Chinese Academy of Sciences
* Copyright (c) 2020-2021 Peng Cheng Laboratory
*
* XiangShan is licensed under Mulan PSL v2.
* You can use this software according to the terms and conditions of the Mulan PSL v2.
* You may obtain a copy of Mulan PSL v2 at:
*          http://license.coscl.org.cn/MulanPSL2
*
* THIS SOFTWARE IS PROVIDED ON AN "AS IS" BASIS, WITHOUT WARRANTIES OF ANY KIND,
* EITHER EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO NON-INFRINGEMENT,
* MERCHANTABILITY OR FIT FOR A PARTICULAR PURPOSE.
*
* See the Mulan PSL v2 for more details.
***************************************************************************************/

package xiangshan.backend.ctr

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility._
import xiangshan.XSModule
import xiangshan.backend.rename.CompressType
import xiangshan.backend.trace.{Itype, Trace}
import xiangshan.frontend.ftq.{FtqPtr, FtqToCtrlIO}

class CtrCommitPipe(implicit p: Parameters) extends XSModule with HasCircularQueuePtrHelper {
  val io = IO(new Bundle {
    val rob = Flipped(new RobToCtrIO)
    val fromFtq = Input(new FtqToCtrlIO)
    val frontendCommit = Input(Valid(new FtqPtr))
    val traceOldestFtqIdx = Input(Valid(new FtqPtr))
    val commitToFtq = Output(Valid(new FtqPtr))
    val fromCsr = Input(new CsrToCtrCommitIO)
    val toCsr = Output(new CtrCommitToCsrIO)
  })

  private val depth = ctrParams.commitQueueSize
  private val width = ctrParams.writeWidth
  // One commit cycle can retire at most 2 * RobCommitWidth transfers (CC pairs).
  // At the exact minimum depth == 2 * RobCommitWidth, blockCommit stalls ROB as
  // soon as reserved > 0 while headPeek still drains any pending tail; larger
  // depths (default 32) keep slack to avoid stalling.
  require(depth >= 2 * RobCommitWidth)

  private val numPcMemWrite = MaxPredictionNum
  // Register-backed PC table so any queued entry whose FTQ slot is about to be
  // overwritten (e.g. flush-self redirect or cross-block RVI replay) captures
  // the pre-overwrite base PC before the write takes effect.
  private val pcMem = Reg(Vec(FtqSize, UInt((VAddrBits - 1).W)))
  private val pcMemWen = Wire(Vec(numPcMemWrite, Bool()))
  private val pcMemWaddr = Wire(Vec(numPcMemWrite, UInt(log2Up(FtqSize).W)))
  private val pcMemWdata = Wire(Vec(numPcMemWrite, UInt((VAddrBits - 1).W)))
  private val pcMemOldPc = Wire(Vec(numPcMemWrite, UInt((VAddrBits - 1).W)))
  for (p <- 0 until numPcMemWrite) {
    pcMemWen(p) := GatedValidRegNext(io.fromFtq.wen(p))
    pcMemWaddr(p) := RegEnable(io.fromFtq.ftqIdx(p), io.fromFtq.wen(p))
    pcMemWdata(p) := RegEnable(io.fromFtq.startPc(p).unGuard.toUInt(VAddrBits - 1, 1), io.fromFtq.wen(p))
    pcMemOldPc(p) := pcMem(pcMemWaddr(p))
    when(pcMemWen(p)) {
      pcMem(pcMemWaddr(p)) := pcMemWdata(p)
    }
  }

  private def matchOverwrite(idx: FtqPtr): (Bool, UInt) = {
    val hits = (0 until numPcMemWrite).map(p => pcMemWen(p) && pcMemWaddr(p) === idx.value)
    (hits.reduce(_ || _), PriorityMux(hits, pcMemOldPc))
  }

  // A trap in the latter slot preserves the older former slot through walk.
  // Account for its transfer in the pre-trap CSR context. Its eventual normal
  // retirement still supplies a successor PC, but must not create a second record.
  private val observed = WireInit(io.rob.commits)
  when(io.rob.trapRetiresFormer) {
    observed.head.valid := true.B
    observed.head.latterItype := Itype.None
  }
  when(io.rob.replayedFormer) {
    observed.head.formerItype := Itype.None
    observed.head.latterItype := Itype.None
  }

  // Sample retire data, its successor observation and its CSR context on the same edge.
  private val commits = RegNext(observed, 0.U.asTypeOf(observed))
  private val peek = RegNext(io.rob.headPeek, 0.U.asTypeOf(io.rob.headPeek))
  private val active = RegNext(io.fromCsr.ctrActive, false.B)
  private val sext = RegNext(io.fromCsr.instrAddrTransType.shouldBeSext)

  private def jump(itype: UInt): Bool =
    itype === Itype.Taken || (itype >= Itype.UninferableCall && itype <= Itype.OtherInferableJump)

  private def formerJump(e: RobCommitCtrEntry): Bool =
    (CompressType.isCS(e.entryPairType) || CompressType.isCC(e.entryPairType)) && jump(e.formerItype)

  private def latterJump(e: RobCommitCtrEntry): Bool = !CompressType.isCS(e.entryPairType) && jump(e.latterItype)

  private def pcLoc(ftqIdx: FtqPtr, ftqOffset: UInt, isRVC: Bool): CtrPcLoc = {
    val loc = Wire(new CtrPcLoc)
    loc.ftqIdx := ftqIdx
    loc.ftqOffset := ftqOffset
    loc.isRVC := isRVC
    loc
  }

  private val candidates = commits.zipWithIndex.flatMap { case (e, i) =>
    val formerPc = pcLoc(e.ftqIdx, e.ftqOffset, e.slotHeadRvcMask(0))
    val latterPc = pcLoc(e.latterTracePc.ftqIdx, e.latterTracePc.endOffset, e.slotHeadRvcMask(1))

    val former = Wire(Valid(new CtrQueueEntry))
    former.valid := active && e.valid && formerJump(e)
    former.bits.src := formerPc
    former.bits.tgt := latterPc
    former.bits.srcPcSaved := false.B
    former.bits.srcBase := 0.U
    former.bits.tgtPcSaved := false.B
    former.bits.tgtBase := 0.U
    former.bits.itype := e.formerItype
    former.bits.shouldBeSext := sext
    former.bits.pendingTarget := false.B

    val latter = Wire(Valid(new CtrQueueEntry))
    latter.valid := active && e.valid && latterJump(e)
    latter.bits.src := Mux(CompressType.isNotNORMAL(e.entryPairType), latterPc, formerPc)
    latter.bits.tgt := formerPc
    latter.bits.srcPcSaved := false.B
    latter.bits.srcBase := 0.U
    latter.bits.tgtPcSaved := false.B
    latter.bits.tgtBase := 0.U
    latter.bits.itype := e.latterItype
    latter.bits.shouldBeSext := sext
    // ROB commits are a prefix. Even an ordinary next instruction supplies the target.
    commits.lift(i + 1) match {
      case Some(next) =>
        latter.bits.tgt := pcLoc(next.ftqIdx, next.ftqOffset, next.slotHeadRvcMask(0))
        latter.bits.pendingTarget := !next.valid
      case None =>
        latter.bits.pendingTarget := true.B
    }
    Seq(former, latter)
  }

  private val entries = Reg(Vec(depth, new CtrQueueEntry))
  private val head = RegInit(0.U(log2Ceil(depth).W))
  private val tail = RegInit(0.U(log2Ceil(depth).W))
  private val count = RegInit(0.U(log2Ceil(depth + 1).W))
  private val enqMask = candidates.map(_.valid)
  private val enqCount = PopCount(enqMask)
  private val enqSlots = candidates.indices.map(i => if (i == 0) tail else tail + PopCount(enqMask.take(i)))
  private val prevTail = tail - 1.U
  private val pending = count =/= 0.U && entries(prevTail).pendingTarget
  private val first = commits.head
  private val completeTail = pending && (first.valid || peek.canPeek)

  for (i <- 0 until depth) {
    val hit = enqSlots.zip(enqMask).map { case (slot, valid) => valid && slot === i.U }
    when(hit.reduce(_ || _)) {
      val cand = Mux1H(hit, candidates.map(_.bits))
      val (srcHit, oldSrc) = matchOverwrite(cand.src.ftqIdx)
      val (tgtHit, oldTgt) = matchOverwrite(cand.tgt.ftqIdx)
      entries(i) := cand
      entries(i).srcPcSaved := srcHit
      entries(i).srcBase := oldSrc
      entries(i).tgtPcSaved := !cand.pendingTarget && tgtHit
      entries(i).tgtBase := oldTgt
    }.elsewhen(completeTail && prevTail === i.U) {
      // Only an entry already present before this cycle may consume the peek.
      val resolvedTgtFtqIdx = Mux(first.valid, first.ftqIdx, peek.ftqIdx)
      val (srcHit, oldSrc) = matchOverwrite(entries(i).src.ftqIdx)
      val (tgtHit, oldTgt) = matchOverwrite(resolvedTgtFtqIdx)
      entries(i).tgt.ftqIdx := resolvedTgtFtqIdx
      entries(i).tgt.ftqOffset := Mux(first.valid, first.ftqOffset, peek.ftqOffset)
      entries(i).tgt.isRVC := Mux(first.valid, first.slotHeadRvcMask(0), peek.isRVC)
      entries(i).pendingTarget := false.B
      when(!entries(i).srcPcSaved && srcHit) {
        entries(i).srcPcSaved := true.B
        entries(i).srcBase := oldSrc
      }
      entries(i).tgtPcSaved := tgtHit
      entries(i).tgtBase := oldTgt
    }.otherwise {
      val (srcHit, oldSrc) = matchOverwrite(entries(i).src.ftqIdx)
      val (tgtHit, oldTgt) = matchOverwrite(entries(i).tgt.ftqIdx)
      when(!entries(i).srcPcSaved && srcHit) {
        entries(i).srcPcSaved := true.B
        entries(i).srcBase := oldSrc
      }
      when(!entries(i).pendingTarget && !entries(i).tgtPcSaved && tgtHit) {
        entries(i).tgtPcSaved := true.B
        entries(i).tgtBase := oldTgt
      }
    }
  }

  private def rawPC(base: UInt, loc: CtrPcLoc): UInt =
    Cat(base, 0.U(1.W)) + SignExt((loc.ftqOffset << 1) -& Mux(loc.isRVC, 0.U, 2.U), VAddrBits)

  private val deq = (0 until width).map { w =>
    val entry = entries(head + w.U)
    val valid = count > w.U && !entry.pendingTarget
    // Sampling pcMem before the clock edge naturally preserves the pre-overwrite
    // base PC if pcMemWen overwrites the same ftqIdx on this exact cycle.
    val srcBase = Mux(entry.srcPcSaved, entry.srcBase, pcMem(entry.src.ftqIdx.value))
    val tgtBase = Mux(entry.tgtPcSaved, entry.tgtBase, pcMem(entry.tgt.ftqIdx.value))

    val s1Valid = RegNext(valid, false.B)
    val s1Src = RegEnable(entry.src, valid)
    val s1Tgt = RegEnable(entry.tgt, valid)
    val s1Itype = RegEnable(entry.itype, valid)
    val s1ShouldBeSext = RegEnable(entry.shouldBeSext, valid)
    val s1SrcBase = RegEnable(srcBase, valid)
    val s1TgtBase = RegEnable(tgtBase, valid)
    val src = rawPC(s1SrcBase, s1Src)
    val tgt = rawPC(s1TgtBase, s1Tgt)
    def extend(pc: UInt): UInt = Mux(s1ShouldBeSext, SignExt(pc, XLEN), ZeroExt(pc, XLEN))
    val record = Wire(new CtrPushBundle)
    record.sourcePC := extend(src)
    record.targetPC := extend(tgt)
    record.itype := s1Itype
    io.toCsr.push(w).valid := RegNext(s1Valid, false.B)
    io.toCsr.push(w).bits := RegEnable(record, s1Valid)
    (valid, s1Valid)
  }

  private val deqCount = PopCount(deq.map(_._1))
  tail := tail + enqCount
  head := head + deqCount
  count := count + enqCount - deqCount

  // The registered commit group has already retired and owns these slots.
  private val reserved = count +& enqCount
  // A latter-slot exception can report one irrevocable former even when
  // retirement is blocked. Since depth >= 2 * RobCommitWidth >= 2, a full queue
  // always has a resolved head ready to dequeue (deqCount >= 1) and its slot
  // can be safely reused on this edge.
  assert(reserved <= depth.U +& deqCount)
  io.rob.blockCommit := reserved > (depth - 2 * RobCommitWidth).U || io.fromCsr.trapCtrPending
  io.rob.trapCtrPending := io.fromCsr.trapCtrPending

  private def needed(group: Vec[RobCommitCtrEntry], enabled: Bool): ValidIO[FtqPtr] = {
    val result = Wire(Valid(new FtqPtr))
    val hits = group.map(e => e.valid && (formerJump(e) || latterJump(e)))
    val srcFtqIdxs = group.map(e =>
      Mux(CompressType.isNotNORMAL(e.entryPairType) && !formerJump(e), e.latterTracePc.ftqIdx, e.ftqIdx)
    )
    result.valid := enabled && hits.reduce(_ || _)
    result.bits := PriorityMux(hits, srcFtqIdxs)
    result
  }
  private val current = needed(observed, io.fromCsr.ctrActive)
  private val ingress = needed(commits, active)
  private val oldestQueued = Wire(Valid(new FtqPtr))
  oldestQueued.valid := count =/= 0.U
  oldestQueued.bits := entries(head).src.ftqIdx

  io.toCsr.pipeDrained := !current.valid && !ingress.valid && !oldestQueued.valid &&
    !deq.map(_._2).reduce(_ || _) && !io.toCsr.push.map(_.valid).reduce(_ || _)

  // Reuse the shared monotonic FTQ commit clamp across CTR (including its two
  // ingress cycles) and Trace so neither consumer loses an unread block.
  io.commitToFtq := Trace.clampFtqCommit(
    frontendCommit = io.frontendCommit.valid,
    robCommitFtqPtr = io.frontendCommit.bits,
    holds = Seq(current, ingress, oldestQueued, io.traceOldestFtqIdx)
  )
  private val initialPtr = FtqPtr(true.B, (FtqSize - 1).U)
  private val robLastCommittedFtqPtr = RegEnable(io.frontendCommit.bits, initialPtr, io.frontendCommit.valid)

  XSPerfHistogram("ctr_commit_jump_hist", enqCount, true.B, 0, 5)
  XSPerfHistogram("ctr_deq_width_hist", deqCount, true.B, 0, width + 1)
  XSPerfHistogram("ctr_queue_occ_hist", count, true.B, 0, depth + 1)
  XSPerfAccumulate("ctr_block_commit", io.rob.blockCommit)
  XSPerfAccumulate("ctr_ftq_commit_clamped", isAfter(robLastCommittedFtqPtr, io.commitToFtq.bits))
  XSPerfAccumulate("ctr_pending_target_cycles", pending)
}
