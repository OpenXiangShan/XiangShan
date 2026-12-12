/***************************************************************************************
 * Copyright (c) 2024 Beijing Institute of Open Source Chip (BOSC)
 * Copyright (c) 2020-2024 Institute of Computing Technology, Chinese Academy of Sciences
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

package xiangshan.backend.rob

import org.chipsalliance.cde.config.Parameters
import chisel3._
import chisel3.util._
import utils._
import xiangshan._
import xiangshan.backend.Bundles._
import xiangshan.backend.decode.isa.bitfield.XSInstBitFields
import xiangshan.backend.fu.FuType
import xiangshan.backend.fu.vector.Bundles.{Nf, VLmul, VSew}
import xiangshan.backend.rename.CompressType
import xiangshan.backend.trace._
import xiangshan.frontend.ftq.FtqPtr
import xiangshan.tracertl.TracertlInfo

class RobEntryBundle(implicit p: Parameters) extends XSBundle {
  val valid = Bool()

  val entryPairType = CompressType()

  // Remaining writeback uops per slot. Unpaired entries have no latter uops.
  val formerNumWb = UInt(FormerNumWbWidth.W)
  val latterNumWb = UInt(LatterNumWbWidth.W)
  val realDestSize = UInt(log2Up(MaxUopSize + 1).W)
  val complexSlotHasDest = UInt(1.W)

  val vls = Bool()
  val interruptSafe = Bool()
  val ftqIdx = new FtqPtr
  val ftqOffset = UInt(FetchBlockInstOffsetWidth.W)
  val slotHeadRvcMask = UInt(2.W)
  val predTaken = Bool()
  val needVTB = Bool()

  // The entry-wide encoding also supplies the instruction count for the retirement counter.
  val traceBlockInPipe = new TracePipe(IretireWidthEncoded)
  // Retain the former slot independently so it can survive a latter-slot squash.
  val formerTraceBlockInPipe = new TracePipe(IretireWidthEncoded)
  val latterTracePc = new TraceSlotPc
  val slotNeedFlush = UInt(2.W)

  def isWritebacked: Bool = !formerNumWb.orR && !latterNumWb.orR

  def connectEnq(robEnq: EnqRobUop, youngestTrace: TracePipe): Unit = {
    this.valid := true.B
    this.entryPairType := robEnq.entryPairType
    this.formerNumWb := robEnq.formerNumWb
    this.latterNumWb := robEnq.latterNumWb
    this.complexSlotHasDest := robEnq.complexSlotHasDest
    this.vls := robEnq.isVectorMemory
    this.interruptSafe := robEnq.interruptSafe
    this.ftqIdx := robEnq.ftqPtr
    this.ftqOffset := robEnq.ftqOffset
    this.slotHeadRvcMask := robEnq.slotHeadRvcMask
    this.predTaken := robEnq.predTaken
    this.needVTB := robEnq.isVset
    val paired = CompressType.isNotNORMAL(robEnq.entryPairType)
    this.traceBlockInPipe.iretire := robEnq.traceBlockInPipe.iretire
    this.traceBlockInPipe.itype := Mux(paired, robEnq.latterTraceItype, youngestTrace.itype)
    this.traceBlockInPipe.ilastsize := Mux(paired, robEnq.latterTraceIlastsize, youngestTrace.ilastsize)
    this.formerTraceBlockInPipe := Mux(paired, robEnq.traceBlockInPipe, youngestTrace)
    this.formerTraceBlockInPipe.iretire := robEnq.formerTraceIretire
    this.latterTracePc := robEnq.latterTracePc
    this.slotNeedFlush := robEnq.slotNeedFlush
  }

  // Apply the same updates to the stored entry and to data bypassed into the dequeue group.
  def updateTrace(current: RobEntryBundle, formerTaken: Bool, latterTaken: Bool, squashLatter: Bool): Unit = {
    val former = current.formerTraceBlockInPipe
    val lastIsFormer = CompressType.isNORMAL(current.entryPairType) || squashLatter
    when(squashLatter) {
      this.traceBlockInPipe := former
    }
    when(current.valid && formerTaken && Itype.isNonTaken(former.itype)) {
      this.formerTraceBlockInPipe.itype := Itype.Taken
    }
    val lastItype = Mux(squashLatter, former.itype, current.traceBlockInPipe.itype)
    when(current.valid && Mux(lastIsFormer, formerTaken, latterTaken) && Itype.isNonTaken(lastItype)) {
      this.traceBlockInPipe.itype := Itype.Taken
    }
  }
}

/**
 * Functional per-slot information kept by the ROB for exception handling and
 * performance accounting.  This used to live in a debug-named copy of the full
 * enqueue uop; only these fields are actually required by the RTL.
 */
class RobSlotInfo(implicit p: Parameters) extends XSBundle {
  val commitType = CommitType()
  val fuType = FuType()
  val fuOpType = FuOpType()
  val tracertlInfo = TracertlInfo()

  def isVectorMemory: Bool = FuType.isLoadStore(fuType) && LSUOpType.isVecMemOp(fuOpType)

  def isHls: Bool = (fuType === FuType.ldu.U && LSUOpType.isHlv(fuOpType)) ||
    (fuType === FuType.stu.U && LSUOpType.isHsv(fuOpType))
}

class RobCommitEntryBundle(implicit p: Parameters) extends XSBundle {
  val valid = Bool()
  val allWritebacked = Bool()
  val entryPairType = CompressType()
  val realDestSize = UInt(log2Up(MaxUopSize + 1).W)
  val interruptSafe = Bool()
  val slotHeadRvcMask = UInt(2.W)
  val predTaken = Bool()
  val needVTB = Bool()
  val isVls = Bool()
  val vls = Bool()
  val ftqIdx = new FtqPtr
  val ftqOffset = UInt(FetchBlockInstOffsetWidth.W)

  val slotNeedFlush = UInt(2.W)
  // trace
  val traceBlockInPipe = new TracePipe(IretireWidthEncoded)
  val formerTraceIretire = UInt(IretireWidthEncoded.W)
  // debug_begin
  val noCompressReason = OptionWrapper(backendParams.debugEn, UInt(2.W))
  val rfWen = OptionWrapper(backendParams.debugEn, Bool())
  val commitType = OptionWrapper(backendParams.debugEn, CommitType())
  val debug_pc = OptionWrapper(backendParams.debugEn, UInt(VAddrBits.W))
  val basicDebug = OptionWrapper(backendParams.basicDebugEn, new BasicDebugInfo)
  val debug_otherPdest = OptionWrapper(backendParams.basicDebugEn, Vec(7, UInt(PhyRegIdxWidth.W)))
  val debug_fuType = OptionWrapper(backendParams.debugEn, FuType())
  // debug_end

  def connectCommitEntry(
    robEntry: RobEntryBundle,
    allWritebacked: Bool
  ): Unit = {
    this.valid := robEntry.valid
    this.allWritebacked := allWritebacked
    this.entryPairType := robEntry.entryPairType
    this.realDestSize := robEntry.realDestSize
    this.interruptSafe := robEntry.interruptSafe
    this.needVTB := robEntry.needVTB
    this.slotHeadRvcMask := robEntry.slotHeadRvcMask
    this.predTaken := robEntry.predTaken
    this.isVls := robEntry.vls
    this.vls := robEntry.vls // TODO: it is Duplicate
    this.ftqIdx := robEntry.ftqIdx
    this.ftqOffset := robEntry.ftqOffset
    this.slotNeedFlush := robEntry.slotNeedFlush
    this.traceBlockInPipe := robEntry.traceBlockInPipe
    this.formerTraceIretire := robEntry.formerTraceBlockInPipe.iretire
  }

  def connectCommitDebug(debug: RobCommitDebugBundle): Unit = {
    this.noCompressReason.foreach(_ := debug.noCompressReason.get)
    this.rfWen.foreach(_ := debug.rfWen.get)
    this.commitType.foreach(_ := debug.commitType.get)
    this.debug_pc.foreach(_ := debug.debug_pc.get)
    this.basicDebug.foreach(_ := debug.basicDebug.get)
    this.debug_fuType.foreach(_ := debug.debug_fuType.get)
  }
}

class RobDeqEntryBundle(implicit p: Parameters) extends RobCommitEntryBundle {
  val formerTraceItype = Itype()
  val formerTraceIlastsize = Ilastsize()
  val latterTracePc = new TraceSlotPc

  override def connectCommitEntry(robEntry: RobEntryBundle, allWritebacked: Bool): Unit = {
    super.connectCommitEntry(robEntry, allWritebacked)
    formerTraceItype := robEntry.formerTraceBlockInPipe.itype
    formerTraceIlastsize := robEntry.formerTraceBlockInPipe.ilastsize
    latterTracePc := robEntry.latterTracePc
  }

  def traceBlocks(commit: Bool, entryHalfWords: UInt, formerHalfWords: UInt): Vec[Valid[TraceBlock]] = {
    val blocks = Wire(Vec(TraceCommitWidth / CommitWidth, Valid(new TraceBlock(false, IretireWidthCommited))))
    val first = blocks.head
    first.valid := commit
    first.bits.fromSlot(ftqIdx, ftqOffset, slotHeadRvcMask(0),
      formerTraceItype, formerHalfWords, formerTraceIlastsize)
    if (EnableRobCompression) {
      val second = blocks(1)
      second.valid := commit && CompressType.isNotNORMAL(entryPairType)
      second.bits.fromSlot(latterTracePc.ftqIdx, latterTracePc.endOffset, slotHeadRvcMask(1),
        traceBlockInPipe.itype, entryHalfWords - formerHalfWords, traceBlockInPipe.ilastsize)
    }
    blocks
  }
}

class RobExceptionInfo(exceptList: Seq[Int]=ExceptionNO.all)(implicit p: Parameters) extends XSBundle {
  // val valid = Bool()
  val robIdx = new RobPtr
  val ftqPtr = new FtqPtr
  val ftqOffset = UInt(FetchBlockInstOffsetWidth.W)
  val isRVC = Bool()
  // set 1 if there is 1 exists in excpVec
  val hasExcp = Bool()
  // This signal is valid iff currentValid is true
  // 0: is execute exception, 1: is fetch exception
  val isEnqExcp = Bool()
  val excpVec = ExceptSparseVec(exceptList)
  val satpFlushFirstFetchFault = Bool()
  val isFetchMalAddr = Bool()
  val flushPipe = Bool()
  val satpFlush = Bool()
  val isVset = Bool()
  val replayInst = Bool() // redirect to that inst itself
  val crossPageIPFFix = Bool()
  val trigger = TriggerAction()
  // if vstart is udpated by vector unit
  val vstartEn = Bool()
  val vstart = UInt(XLEN.W)
  val vuopIdx = UopIdx()
  val isVecLoad = Bool()
  val isVlm = Bool()
  val isStrided = Bool()
  val isIndexed = Bool()
  val isWhole = Bool()
  val nf = Nf()
  val vsew = VSew()
  val veew = VSew()
  val vlmul = VLmul()

  def has_excp = excpVec.orR || flushPipe || replayInst
  def not_commit = excpVec.orR || replayInst
}

class RobFlushPcInfo(implicit p: Parameters) extends XSBundle {
  val formerLen = UInt(log2Ceil(RenameWidth * 4 + 1).W)
  val flushIsRVC = Bool()
}

class BasicDebugInfo(implicit p: Parameters) extends XSBundle {
  val ldest = UInt(LogicRegsWidth.W)
  val pdest = UInt(PhyRegIdxWidth.W)
  val vd = UInt(LogicRegsWidth.W)
  val fpWen = Bool()
  val vecWen = Bool()
  val v0Wen = Bool()
  val eliminatedMove = Bool()
  val isXSTrap = Bool()

  def connectBasicDebug(robEnq: EnqRobUop): Unit = {
    this.ldest := robEnq.ldest
    this.pdest := robEnq.pdest
    this.vd := robEnq.debug.map(_.instr.asTypeOf(new XSInstBitFields).VD).getOrElse(0.U)
    this.fpWen := robEnq.fpWen
    this.vecWen := robEnq.vecWen
    this.v0Wen := robEnq.v0Wen
    this.eliminatedMove := robEnq.isMove
    this.isXSTrap := robEnq.isXSTrap
  }
}

// Entry metadata sampled with the dequeue row for logs and simulation counters.
class RobCommitDebugBundle(implicit p: Parameters) extends XSBundle {
  // debug_begin
  val noCompressReason = OptionWrapper(backendParams.debugEn, UInt(2.W))
  val rfWen = OptionWrapper(backendParams.debugEn, Bool())
  val commitType = OptionWrapper(backendParams.debugEn, CommitType())
  val debug_pc = OptionWrapper(backendParams.debugEn, UInt(VAddrBits.W))
  val basicDebug = OptionWrapper(backendParams.basicDebugEn, new BasicDebugInfo)
  val debug_fuType = OptionWrapper(backendParams.debugEn, FuType())
  // debug_end
}

class RobEntryDebugBundle(implicit p: Parameters) extends XSBundle {
  val commit = new RobCommitDebugBundle
  val debug_vecWen = OptionWrapper(backendParams.debugEn, Bool())
  val debug_v0Wen = OptionWrapper(backendParams.debugEn, Bool())
  val topdownIssued = OptionWrapper(backendParams.debugEn, Bool())
  val topdownCanceled = OptionWrapper(backendParams.debugEn, Bool())
  val topdownRobHead = OptionWrapper(backendParams.debugEn, Bool())
  val topdownIdealIssue = OptionWrapper(backendParams.debugEn, Bool())
  val topdownIssueTime = OptionWrapper(backendParams.debugEn, UInt(XLEN.W))
  val topdownLastIssueTime = OptionWrapper(backendParams.debugEn, UInt(XLEN.W))
  val topdownRobHeadTime = OptionWrapper(backendParams.debugEn, UInt(XLEN.W))
  val topdownIdealIssueTime = OptionWrapper(backendParams.debugEn, UInt(XLEN.W))
  val topdownCancelSource = OptionWrapper(backendParams.debugEn, IQCancelSource())
  val topdownCancelTimeVec = OptionWrapper(backendParams.debugEn, Vec(IQCancelSource.num, UInt(XLEN.W)))
  val topdownCancelTimeFixVec = OptionWrapper(backendParams.debugEn, Vec(IQCancelSource.num, UInt(XLEN.W)))

  def connectEnq(robEnq: EnqRobUop): Unit = {
    this.commit.noCompressReason.foreach(_ := robEnq.noCompressReason)
    this.commit.rfWen.foreach(_ := robEnq.rfWen)
    this.commit.commitType.foreach(_ := robEnq.commitType)
    this.commit.basicDebug.foreach(_.connectBasicDebug(robEnq))
    this.commit.debug_fuType.foreach(_ := robEnq.fuType)
    this.debug_vecWen.foreach(_ := robEnq.vecWen)
    this.debug_v0Wen.foreach(_ := robEnq.v0Wen)
    robEnq.debug.foreach { debug =>
      this.commit.debug_pc.foreach(_ := debug.pc)
    }
    this.topdownIssued.foreach(_ := false.B)
    this.topdownCanceled.foreach(_ := false.B)
    this.topdownRobHead.foreach(_ := false.B)
    this.topdownIdealIssue.foreach(_ := false.B)
    this.topdownIssueTime.foreach(_ := 0.U)
    this.topdownLastIssueTime.foreach(_ := 0.U)
    this.topdownRobHeadTime.foreach(_ := 0.U)
    this.topdownIdealIssueTime.foreach(_ := 0.U)
    this.topdownCancelSource.foreach(_ := IQCancelSource.none)
    this.topdownCancelTimeVec.foreach(_.foreach(_ := 0.U))
    this.topdownCancelTimeFixVec.foreach(_.foreach(_ := 0.U))
  }
}
