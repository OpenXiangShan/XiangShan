// Copyright (c) 2024-2025 Beijing Institute of Open Source Chip (BOSC)
// Copyright (c) 2020-2025 Institute of Computing Technology, Chinese Academy of Sciences
// Copyright (c) 2020-2021 Peng Cheng Laboratory
//
// XiangShan is licensed under Mulan PSL v2.
// You can use this software according to the terms and conditions of the Mulan PSL v2.
// You may obtain a copy of Mulan PSL v2 at:
//          https://license.coscl.org.cn/MulanPSL2
//
// THIS SOFTWARE IS PROVIDED ON AN "AS IS" BASIS, WITHOUT WARRANTIES OF ANY KIND,
// EITHER EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO NON-INFRINGEMENT,
// MERCHANTABILITY OR FIT FOR A PARTICULAR PURPOSE.
//
// See the Mulan PSL v2 for more details.

package xiangshan.frontend.ftq

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility.HasCircularQueuePtrHelper
import utils.EnumUInt
import xiangshan.Redirect
import xiangshan.frontend.FtqFetchRequest
import xiangshan.frontend.GuardedPc
import xiangshan.frontend.GuardedPcInit
import xiangshan.frontend.Pc
import xiangshan.frontend.TopdownBundle
import xiangshan.frontend.TwoPrefetchCase
import xiangshan.frontend.bpu.BpuMeta
import xiangshan.frontend.bpu.BpuPerfMeta
import xiangshan.frontend.bpu.BranchAttribute
import xiangshan.frontend.bpu.BranchInfo
import xiangshan.frontend.bpu.HalfAlignHelper
import xiangshan.frontend.icache.ICacheCacheLineHelper
import xiangshan.frontend.icache.ICacheDataHelper
import xiangshan.frontend.icache.PrefetchReqBundle
import xiangshan.frontend.icache.PrefetchSource

class FtqEntry(implicit p: Parameters) extends FtqBundle {
  val startPc:     GuardedPc = GuardedPc()
  val taken:       Bool      = Bool()
  val endPosition: UInt      = UInt(CfiPositionWidth.W)
}

// Indexed by FTQ slot. The wrap flag and position identify the corrected branch within the live block.
class ResidualCorrection(implicit p: Parameters) extends FtqBundle {
  val flag     = Bool()
  val position = UInt(CfiPositionWidth.W)
  val isBr     = Bool()

  def matches(branch: BranchInfo): Bool =
    position === branch.cfiPosition && Mux(isBr, branch.attribute.isConditional, branch.attribute.needIttage)
}

class MetaEntry(implicit p: Parameters) extends FtqBundle {
  val meta        = new BpuMeta
  val paddingBits = if (meta.getWidth % 4 != 0) Some(UInt((4 - meta.getWidth % 4).W)) else None
}

object ResolveSource extends EnumUInt(2) {
  def Backend: UInt = 0.U(width.W)
  def Ifu:     UInt = 1.U(width.W)
}

class ResolveEntry(implicit p: Parameters) extends FtqBundle {
  val ftqIdx:  FtqPtr = new FtqPtr
  val flushed: Bool   = Bool()
  val startPc: Pc     = Pc()
  // TODO: Reconsider branch number
  val branches: Vec[Valid[BranchInfo]] = Vec(ResolveEntryBranchNumber, Valid(new BranchInfo))
  // used for bptrace & other debug proposes
  val debug_source: UInt = ResolveSource()
}

class PrefetchQueueEntry(implicit p: Parameters) extends FtqBundle {
  val vAddr:  GuardedPc      = GuardedPc()
  val source: PrefetchSource = new PrefetchSource
}

class FtqRead[T <: Data](private val gen: T)(implicit p: Parameters) extends FtqBundle {
  val valid  = Output(Bool())
  val ptr    = Output(new FtqPtr)
  val offset = Output(UInt(FetchBlockInstOffsetWidth.W))
  val data   = Input(gen)
  def apply(valid: Bool, ptr: FtqPtr, offset: UInt) = {
    this.valid  := valid
    this.ptr    := ptr
    this.offset := offset
    this.data
  }
}

class BpuFlushInfo(implicit p: Parameters) extends FtqBundle with HasCircularQueuePtrHelper {
  val s2 = Valid(new FtqPtr)
  val s3 = Valid(new FtqPtr)

  def stage(idx: Int): Valid[FtqPtr] = {
    require(idx >= 2 && idx <= 3)
    idx match {
      case 2 => s2
      case 3 => s3
    }
  }

  private def shouldFlushBy(src: Valid[FtqPtr], idxToFlush: FtqPtr, valid: Bool): Bool =
    valid && src.valid && !isAfter(src.bits, idxToFlush)

  def shouldFlushByStage2(idx: FtqPtr, valid: Bool): Bool = shouldFlushBy(s2, idx, valid)
  def shouldFlushByStage3(idx: FtqPtr, valid: Bool): Bool = shouldFlushBy(s3, idx, valid)
}

class FtqToCtrlIO(implicit p: Parameters) extends FtqBundle {
  // write to backend pc mem, one port per prediction block, as Bpu can enqueue several blocks in one cycle
  val wen:     Vec[Bool]      = Output(Vec(MaxPredictionNum, Bool()))
  val ftqIdx:  Vec[UInt]      = Output(Vec(MaxPredictionNum, UInt(FtqPtr.width.W)))
  val startPc: Vec[GuardedPc] = Output(Vec(MaxPredictionNum, GuardedPc()))
}

class NonCfiInfo(implicit p: Parameters) extends FtqBundle {
  val hasRedirect: Bool = Bool()
  val cfiPosition: UInt = UInt(CfiPositionWidth.W)
}

class PerfMeta(implicit p: Parameters) extends FtqBundle {
  val bpuPerf: BpuPerfMeta = new BpuPerfMeta

  // Whether a position is a Control-Flow Instruction
  val isCfi:   Vec[Bool]            = Vec(FetchBlockInstNum, Bool())
  val cfiAttr: Vec[BranchAttribute] = Vec(FetchBlockInstNum, new BranchAttribute)

  // This block mispredicted
  // no matter how many mispredictions happened before, count correct-path only
  val mispredict:           Bool       = Bool()
  val mispredictBranchInfo: BranchInfo = new BranchInfo()
  val nonCfiInfo:           NonCfiInfo = new NonCfiInfo()
}

class FtqToPrefetchBundle(implicit p: Parameters) extends FtqBundle {
  val req:             Vec[PrefetchReqBundle] = Vec(MaxPrefetchReqNum, new PrefetchReqBundle)
  val twoPrefetchCase: TwoPrefetchCase        = new TwoPrefetchCase
}

class FtqToMainPipeBundle(implicit p: Parameters) extends FtqBundle {
  val req:     Vec[FtqFetchRequest] = Vec(MaxFetchReqNum, new FtqFetchRequest)
  val topdown: TopdownBundle        = new TopdownBundle
}

class FtqPrefetchReq(implicit p: Parameters) extends FtqBundle with ICacheCacheLineHelper {
  val startVAddr:    GuardedPc      = GuardedPc()
  val nextLineVAddr: GuardedPc      = GuardedPc()
  val isCrossLine:   Bool           = Bool()
  val vSetIdx:       Vec[UInt]      = Vec(PortNumber, UInt(idxBits.W))
  val source:        PrefetchSource = new PrefetchSource

  def vPageNumber: UInt = startVAddr(GuardedVAddrBits - 1, PageOffsetWidth)

  def fromFtqEntry(entry: FtqEntry): FtqPrefetchReq = {
    startVAddr    := entry.startPc
    nextLineVAddr := entry.startPc + blockBytes.U
    isCrossLine   := super.isCrossLine(startVAddr, entry.endPosition)
    vSetIdx       := VecInit(get_idx(startVAddr), get_idx(startVAddr) + 1.U)
    source        := PrefetchSource.Fdip
    this
  }

  def fromPrefetchQueueEntry(entry: PrefetchQueueEntry): FtqPrefetchReq = {
    startVAddr    := entry.vAddr
    nextLineVAddr := DontCare
    isCrossLine   := false.B
    vSetIdx       := VecInit(get_idx(startVAddr), DontCare)
    source        := entry.source
    this
  }
}

class FtqFetchReq(implicit p: Parameters) extends FtqBundle with ICacheDataHelper {
  val startVAddr:    GuardedPc = GuardedPc()
  val nextLineVAddr: GuardedPc = GuardedPc()
  val taken:         Bool      = Bool()
  val endPosition:   UInt      = UInt(CfiPositionWidth.W)
  val bankSel:       Vec[UInt] = Vec(PortNumber, UInt(DataBanks.W))
  val vSetIdx:       Vec[UInt] = Vec(PortNumber, UInt(idxBits.W))

  def size: UInt = (endPosition +& 1.U) - startVAddr(FetchBlockAlignWidth - 1, instOffsetBits)

  def vPageNumber: UInt = startVAddr(GuardedVAddrBits - 1, PageOffsetWidth)

  def fromFtqEntry(entry: FtqEntry): FtqFetchReq = {
    startVAddr    := entry.startPc
    nextLineVAddr := entry.startPc + blockBytes.U
    taken         := entry.taken
    endPosition   := entry.endPosition
    bankSel       := getBankSel(startVAddr, endPosition)
    vSetIdx       := VecInit(get_idx(startVAddr), get_idx(startVAddr) + 1.U)
    this
  }
}
