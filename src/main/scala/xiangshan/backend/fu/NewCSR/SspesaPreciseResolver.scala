package xiangshan.backend.fu.NewCSR

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import xiangshan._
import utility._
import xiangshan.backend.fu.NewCSR.SspesaModule.PreciseReq
import xiangshan.backend.rob.Rob._
import xiangshan.backend.fu.NewCSR.SspesaModule.SspesaPcWrite
import xiangshan.frontend.GuardedPc

class SspesaPreciseResolver(implicit p: Parameters) extends XSModule {
  import SspesaPreciseResolver._
  val in  = IO(Input(new In))
  val out = IO(Output(new Out))

  val mem = Reg(Vec(HistoryDepth, new SspesaCommitRow))

  val validVec = RegInit(VecInit(Seq.fill(HistoryDepth)(false.B)))

  val ptr = RegInit(0.U(PtrWidth.W))

  require(HistoryDepth >= 3, "The T-2 count read must not alias the current history write")
  ptr := Mux(ptr === (HistoryDepth - 1).U, 0.U, ptr + 1.U)

  validVec(ptr) := in.commit.valid

  when(in.commit.valid) {
    mem(ptr) := in.commit.bits
  }

  val history = Wire(Valid(new SspesaCommitRow))

  history.valid := validVec(ptr)
  history.bits  := mem(ptr)

  val countWidth = log2Ceil(RobCommitWidth * RenameWidth + 1)
  require(RobCommitWidth * RenameWidth <= 64, "The overflow index is six bits")

  // T-2: read the counts two cycles ahead and compute the first prefix level.
  // The ring advances even on bubbles and its depth need not be a power of two.
  val wrapAt = (HistoryDepth - 2).U
  val countPtr = Mux(ptr >= wrapAt, ptr - wrapAt, ptr + 2.U)
  val countEntries = mem(countPtr).entries
  val countReadValid = validVec(countPtr)
  val countsValid = RegNext(countReadValid, false.B)

  // Both boundaries are relative to the start of the pair. Only odd entries
  // need the extra carry bit (two full entries can retire 16 instructions).
  val localBounds = countEntries.zipWithIndex.map { case (entry, i) =>
    def pairEnd(count: UInt): UInt =
      if (i % 2 == 0) count else countEntries(i - 1).instrCount +& count

    val formerEnd = RegEnable(pairEnd(entry.formerCount), countReadValid)
    val entryEnd  = RegEnable(pairEnd(entry.instrCount), countReadValid)
    (formerEnd.pad(countWidth), entryEnd.pad(countWidth))
  }

  // T-1: merge pairs and larger groups, starting at distance 2.
  val bounds = (1 until log2Ceil(RobCommitWidth)).foldLeft(localBounds) { case (prev, level) =>
    val distance = 1 << level
    val groupSize = distance * 2

    (0 until RobCommitWidth).map { i =>
      if ((i & distance) != 0) {
        val leftEnd = (i / groupSize) * groupSize + distance - 1

        val base = prev(leftEnd)._2

        val formerEnd = base + prev(i)._1
        val entryEnd  = base + prev(i)._2

        (formerEnd, entryEnd)
      } else {
        prev(i)
      }
    }
  }

  val nextSlotEnd = VecInit(bounds.flatMap { case (formerEnd, entryEnd) => Seq(formerEnd, entryEnd) })
  val slotEnd = RegEnable(nextSlotEnd, countsValid)

  // T: history.valid masks stale boundaries on bubbles. FTQ and RVC data still use the current row.
  val entries = history.bits.entries
  val historyValid = history.valid

  val k = in.preciseReq.bits.instrIdx

  val jWidth = math.max(1, log2Ceil(RenameWidth))
  val slotStarts = 0.U(countWidth.W) +: slotEnd.toSeq.dropRight(1)

  // Bounds are exclusive. Equal adjacent bounds represent an empty slot.
  val beforeEnd = VecInit(slotEnd.map(end => k < end))

  val slotHit = VecInit((0 until RobCommitWidth * 2).map { i =>
    if (i == 0) {
      beforeEnd(i)
    } else {
      beforeEnd(i) && !beforeEnd(i - 1)
    }
  })

  val slotFtqIdxVec = entries.flatMap { entry =>
    Seq(entry.formerFtqIdx, entry.latterFtqIdx)
  }

  val selectedFtqIdx = Mux1H(slotHit, slotFtqIdxVec)

  val slotRvcMaskVec = entries.flatMap { entry =>
    Seq(entry.instrRvcMask, entry.instrRvcMask >> entry.formerCount)
  }
  val selectedStart = Mux1H(slotHit, slotStarts)
  val selectedRvcMask = Mux1H(slotHit, slotRvcMaskVec)

  val slotFtqOffsetVec = entries.flatMap { entry =>
    Seq(entry.formerFtqOffset, entry.latterFtqOffset)
  }

  // Correct each slot's last-halfword offset in parallel with slotHit.
  // Keep the borrow through the mux for a 32-bit instruction spanning blocks.
  val firstByteVec = slotFtqOffsetVec.zip(slotRvcMaskVec).map { case (offset, mask) =>
    (offset << instOffsetBits) -& Mux(mask(0), 0.U, 2.U)
  }
  val firstByte = Mux1H(slotHit, firstByteVec)
  val select = Wire(Valid(new SspesaPcInfo))
  select.valid := in.preciseReq.valid && historyValid && slotHit.asUInt.orR
  select.bits.ftqIdx := selectedFtqIdx
  select.bits.byteOffset := SignExt(firstByte, select.bits.byteOffset.getWidth)

  when (history.valid) {
    for (entry <- entries) {
      assert(entry.formerCount <= entry.instrCount && entry.instrCount <= RenameWidth.U)
    }
  }
  when (in.preciseReq.valid) {
    assert(historyValid && k < slotEnd.last, "Backend 38 and ROB history are misaligned")
    assert(PopCount(slotHit) === 1.U)
    assert(k - selectedStart < RenameWidth.U)
  }

  private val pcMem = Module(new SyncDataModuleTemplate(GuardedPc(), FtqSize, 1, MaxPredictionNum,
    "sspesaPC", hasRen = true))
  for (i <- in.write.indices) {
    val delayed = (0 until LocalPcWriteDelay).foldLeft(in.write(i)) { (prev, _) =>
      val next = Wire(chiselTypeOf(prev))
      next.valid := RegNext(prev.valid, false.B)
      next.bits := RegEnable(prev.bits, prev.valid)
      next
    }
    pcMem.io.wen(i) := delayed.valid
    pcMem.io.waddr(i) := delayed.bits.addr
    pcMem.io.wdata(i) := delayed.bits.data
  }
  pcMem.io.ren.get(0) := select.valid
  pcMem.io.raddr(0) := select.bits.ftqIdx

  // Capture only the winning slot's metadata alongside the PC read address.
  private val offset = RegEnable(select.bits.byteOffset, select.valid)
  private val kLo = RegEnable(k(jWidth - 1, 0), select.valid)
  private val startLo = RegEnable(selectedStart(jWidth - 1, 0), select.valid)
  private val rvcMask = RegEnable(selectedRvcMask, select.valid)

  // T+1: compute the intra-slot distance in parallel with the PC table read.
  // The difference fits in jWidth bits even when the low bits wrap.
  private val j = kLo - startLo
  private val preceding = VecInit((0 until RenameWidth).map(i => i.U < j)).asUInt
  private val precedingRvc = rvcMask & preceding
  private val r = PopCount(precedingRvc)
  private val slotDelta = (j << 2) - (r << 1)
  out.pc.valid := RegNext(select.valid, false.B)
  out.pc.bits := pcMem.io.rdata(0).toUInt + SignExt(offset, GuardedVAddrBits) + slotDelta
}

object SspesaPreciseResolver {
  // Rob commit to HPerfMonitor input
  val CommitCountDelay  = 1
  val RobPerfDelay      = 1
  val CtrlPerfDelay     = 1
  // HPerfMonitor internal pipeline
  val EventSelectDelay  = 1
  val EventCombineDelay = 1
  val HpcOutputDelay    = 1
  val HpmOutputDelay    = 1

  val HpmDelay       = EventSelectDelay + EventCombineDelay + HpcOutputDelay + HpmOutputDelay
  val EventDelay     = CommitCountDelay + RobPerfDelay + CtrlPerfDelay + HpmDelay

  // CtrlBlock to NewCSR
  val CtrlToCsrDelay = 1

  // Local commit history
  val HistoryDepth   = EventDelay - CtrlToCsrDelay
  val PcReadDelay    = 0
  val PcWriteDelay   = EventDelay + PcReadDelay
  val LocalPcWriteDelay = PcWriteDelay - CtrlToCsrDelay
  val PtrWidth       = log2Ceil(HistoryDepth)

  def isPrecise38(event: UInt): Bool = {
    // HPerfCounter first combines (0,1) and (2,3), then combines their results.
    def preservesCount(op: UInt): Bool =
      op === OPTYPE.OR.asUInt || op === OPTYPE.XOR.asUInt || op === OPTYPE.ADD.asUInt
    def only(i: Int): Bool = event(39, 0) === (BigInt(38) << (10 * i)).U
    preservesCount(event(54, 50)) && (
      ((only(0) || only(1)) && preservesCount(event(44, 40))) ||
      ((only(2) || only(3)) && preservesCount(event(49, 45)))
    )
  }

  class In(implicit p: Parameters) extends XSBundle {
    val commit     = Valid(new SspesaCommitRow)
    val preciseReq = Valid(new PreciseReq)
    val write      = Vec(MaxPredictionNum, Valid(new SspesaPcWrite))
  }

  class Out(implicit p: Parameters) extends XSBundle {
    val pc = Valid(UInt(GuardedVAddrBits.W))
  }

  class SspesaPcInfo(implicit p: Parameters) extends XSBundle {
    val ftqIdx = UInt(log2Ceil(FtqSize).W)
    val byteOffset = UInt((math.max(FetchBlockInstOffsetWidth + instOffsetBits, log2Ceil(RenameWidth) + 2) + 2).W)
  }
}
