package xiangshan.mem.prefetch.temporal

import chisel3._
import chisel3.util._
import xiangshan.mem.prefetch.PrefetchSRAM
import xiangshan.mem.prefetch.temporal.TemporalPolicy._

private[prefetch] object TemporalPoolRef {
  val SlotBits = log2Ceil(CompactSlots + 1)
  val Invalid = (1 << SlotBits) - 1
}

private[prefetch] class TemporalPoolRef extends Bundle {
  val slot = UInt(TemporalPoolRef.SlotBits.W)
  val compact = Bool()
  // Completed records have 9 to 12 targets.
  val lengthCode = UInt(log2Ceil(TemporalAddress.RecordLength - MinimumRecordLength + 1).W)
  def length: UInt = lengthCode +& MinimumRecordLength.U
  def validSlot: Bool = slot =/= TemporalPoolRef.Invalid.U
}

/** The two single-port banks store signed offsets or full physical lines.
  * A released slot links to the next free slot in its first word.
  */
private[prefetch] class TemporalRecordPools(
  lineBits: Int,
  aliasBits: Int,
  compactSlots: Int,
  fullSlots: Int
) extends Module {
  import TemporalAddress.RecordLength

  require(lineBits >= CompactOffsetBits && aliasBits >= 1)
  require(compactSlots > 1 && compactSlots < TemporalPoolRef.Invalid)
  require(fullSlots > 1 && fullSlots < TemporalPoolRef.Invalid)
  private val lineType = new TemporalLine(lineBits, aliasBits)
  val io = IO(new Bundle {
    val requestFromMeta = Flipped(Decoupled(new Bundle {
      val install = Bool()
      val previous = new TemporalPoolRef
      val trigger = UInt(lineBits.W)
      val length = UInt(log2Ceil(RecordLength + 1).W)
      val targets = Vec(RecordLength, lineType.cloneType)
    }))
    // For an install, fire authorizes both the payload write and any release.
    val resultToMeta = Decoupled(new Bundle {
      val success = Bool()
      val payloadRef = new TemporalPoolRef
      val targets = Vec(RecordLength, lineType.cloneType)
    })
  })

  private val compactRow = Vec(RecordLength, new TemporalLine(CompactOffsetBits, aliasBits))
  private val fullRow = Vec(RecordLength, lineType.cloneType)
  private val compact = Module(new PrefetchSRAM(compactRow, compactSlots))
  private val full = Module(new PrefetchSRAM(fullRow, fullSlots))
  private val compactHead = RegInit(TemporalPoolRef.Invalid.U(TemporalPoolRef.SlotBits.W))
  private val fullHead = RegInit(TemporalPoolRef.Invalid.U(TemporalPoolRef.SlotBits.W))
  private val compactNext = RegInit(0.U(log2Ceil(compactSlots + 1).W))
  private val fullNext = RegInit(0.U(log2Ceil(fullSlots + 1).W))
  private val s1_ready = Wire(Bool())

  // s0 chooses a bank and a slot. A payload query or a free-list pop
  // obtains its read port on the same edge as request acceptance.
  private val s0_request = io.requestFromMeta.bits
  private val s0_valid = io.requestFromMeta.fire
  private val s0_offsets = s0_request.targets.map(target => target.line.zext - s0_request.trigger.zext)
  private val s0_encodable = s0_offsets.zipWithIndex.map { case (delta, index) =>
    index.U >= s0_request.length || (delta >= CompactOffsetMin.S && delta <= CompactOffsetMax.S)
  }.reduce(_ && _)
  private val compactReleased = compactHead =/= TemporalPoolRef.Invalid.U
  private val fullReleased = fullHead =/= TemporalPoolRef.Invalid.U
  private val s0_reuseCompact = s0_request.previous.validSlot && s0_request.previous.compact
  private val s0_reuseFull = s0_request.previous.validSlot && !s0_request.previous.compact
  private val s0_selectCompact = s0_encodable && (s0_reuseCompact || compactReleased || compactNext < compactSlots.U)
  private val s0_reuse = Mux(s0_selectCompact, s0_reuseCompact, s0_reuseFull)
  private val s0_freeHead = Mux(s0_selectCompact, compactHead, fullHead)
  private val s0_released = Mux(s0_selectCompact, compactReleased, fullReleased)
  private val s0_next = Mux(s0_selectCompact, compactNext, fullNext)
  private val s0_available = s0_selectCompact || s0_reuseFull || fullReleased || fullNext < fullSlots.U
  private val s0_ref = Wire(new TemporalPoolRef)
  private val s0_needsPop = s0_request.install && s0_available && !s0_reuse && s0_released
  private val s0_needsRead = !s0_request.install || s0_needsPop
  private val s0_readCompact = Mux(s0_request.install, s0_selectCompact, s0_request.previous.compact)
  private val s0_readSlot = Mux(s0_request.install, s0_freeHead, s0_request.previous.slot)
  private val s0_read = io.requestFromMeta.valid && s1_ready && s0_needsRead

  s0_ref.slot := Mux(s0_reuse, s0_request.previous.slot, Mux(s0_released, s0_freeHead, s0_next))
  s0_ref.compact := s0_selectCompact
  s0_ref.lengthCode := s0_request.length - MinimumRecordLength.U
  compact.io.r(s0_read && s0_readCompact, s0_readSlot)
  full.io.r(s0_read && !s0_readCompact, s0_readSlot)
  io.requestFromMeta.ready := s1_ready &&
    (!s0_needsRead || Mux(s0_readCompact, compact.io.r.req.ready, full.io.r.req.ready))
  when(s0_valid) {
    when(s0_request.install) {
      assert(s0_request.length >= MinimumRecordLength.U && s0_request.length <= RecordLength.U)
    }.otherwise {
      assert(s0_request.previous.validSlot)
      assert(s0_request.previous.slot < Mux(s0_request.previous.compact, compactSlots.U, fullSlots.U))
    }
  }

  // s1 holds the synchronous return or prepared installation until Meta
  // accepts it. A younger request cannot choose a slot before the free
  // list or bump pointer update of the current installation.
  private val s1_nextValid = Wire(Bool())
  private val s1_valid = RegNext(s1_nextValid, false.B)
  private val s1_request = RegEnable(s0_request, s0_valid)
  private val s1_ref = RegEnable(s0_ref, s0_valid)
  private val s1_available = RegEnable(s0_available, s0_valid)
  private val s1_pop = RegEnable(s0_needsPop, s0_valid)
  private val s1_reuse = RegEnable(s0_reuse, s0_valid)
  private val s1_retire = io.resultToMeta.fire
  private val s1_compactReturn = RegNext(compact.io.r.req.fire, false.B)
  private val s1_fullReturn = RegNext(full.io.r.req.fire, false.B)
  private val s1_compactRaw = compact.io.r.resp.data.head
  private val s1_fullRaw = full.io.r.resp.data.head
  private val s1_savedCompact = RegEnable(s1_compactRaw, s1_compactReturn && !s1_retire)
  private val s1_savedFull = RegEnable(s1_fullRaw, s1_fullReturn && !s1_retire)
  private val s1_compactRow = Mux(s1_compactReturn, s1_compactRaw, s1_savedCompact)
  private val s1_fullRow = Mux(s1_fullReturn, s1_fullRaw, s1_savedFull)
  private val s1_install = s1_retire && s1_request.install && s1_available
  private val s1_release = s1_install && s1_request.previous.validSlot && !s1_reuse
  private val s1_releaseCompact = s1_release && s1_request.previous.compact
  private val s1_releaseFull = s1_release && !s1_request.previous.compact
  private val s1_writeCompact = (s1_install && s1_ref.compact) || s1_releaseCompact
  private val s1_writeFull = (s1_install && !s1_ref.compact) || s1_releaseFull
  private val s1_compactPayload = Wire(Vec(RecordLength, new TemporalLine(CompactOffsetBits, aliasBits)))
  private val s1_fullPayload = WireInit(s1_request.targets)

  s1_ready := !s1_valid || (s1_retire && !s1_request.install)
  s1_nextValid := s0_valid || (s1_valid && !s1_retire)
  for (i <- 0 until RecordLength) {
    s1_compactPayload(i).line := s1_request.targets(i).line - s1_request.trigger
    s1_compactPayload(i).alias := s1_request.targets(i).alias
  }
  when(s1_releaseCompact) { s1_compactPayload.head.line := compactHead }
  when(s1_releaseFull) { s1_fullPayload.head.line := fullHead }
  // A release always goes to the bank opposite the installed payload.
  compact.io.w(s1_writeCompact, s1_compactPayload, Mux(s1_releaseCompact, s1_request.previous.slot, s1_ref.slot),
    1.U(1.W))
  full.io.w(s1_writeFull, s1_fullPayload, Mux(s1_releaseFull, s1_request.previous.slot, s1_ref.slot),
    1.U(1.W))
  when(s1_writeCompact) { assert(compact.io.w.req.ready) }
  when(s1_writeFull) { assert(full.io.w.req.ready) }

  when(s1_install && !s1_reuse) {
    when(s1_ref.compact) {
      when(s1_pop) { compactHead := s1_compactRow.head.line }.otherwise { compactNext := compactNext + 1.U }
    }.otherwise {
      when(s1_pop) { fullHead := s1_fullRow.head.line }.otherwise { fullNext := fullNext + 1.U }
    }
  }
  when(s1_releaseCompact) { compactHead := s1_request.previous.slot }
  when(s1_releaseFull) { fullHead := s1_request.previous.slot }

  io.resultToMeta.valid := s1_valid
  io.resultToMeta.bits.payloadRef := Mux(s1_request.install && s1_available, s1_ref, s1_request.previous)
  io.resultToMeta.bits.success := !s1_request.install || s1_available
  for (i <- 0 until RecordLength) {
    val target = io.resultToMeta.bits.targets(i)
    val decoded = s1_request.trigger + s1_compactRow(i).line.asSInt.pad(lineBits).asUInt
    target.line := Mux(s1_request.previous.compact, decoded, s1_fullRow(i).line)
    target.alias := Mux(s1_request.previous.compact, s1_compactRow(i).alias, s1_fullRow(i).alias)
  }
  when(s1_request.install) { io.resultToMeta.bits.targets := 0.U.asTypeOf(io.resultToMeta.bits.targets) }
}
