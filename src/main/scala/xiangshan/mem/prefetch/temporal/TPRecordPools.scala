package xiangshan.mem.prefetch.temporal

import chisel3._
import chisel3.util._
import xiangshan.mem.prefetch.PrefetchSRAM
import xiangshan.mem.prefetch.temporal.TPPolicy._

private[prefetch] object TPPoolRef {
  val slotBits = log2Ceil(defaultCompactSlots + 1)
  val invalidSlot = (1 << slotBits) - 1
}

private[prefetch] class TPPoolRef extends Bundle {
  val slot = UInt(TPPoolRef.slotBits.W)
  val compact = Bool()
  val lengthCode = UInt(log2Ceil(TPAddress.maxRecordLength - minimumRecordLength + 1).W)
  def length: UInt = lengthCode +& minimumRecordLength.U
  def validSlot: Bool = slot =/= TPPoolRef.invalidSlot.U
}

private[prefetch] class TPPayloadEviction extends Bundle {
  val ref = new TPRecordRef
  val location = UInt(TPPoolRef.slotBits.W)
}

private[prefetch] class TPPayloadPort(lineBits: Int, aliasBits: Int, remote: Boolean = false,
    asynchronousEvictions: Boolean = false) extends Bundle {
  require(!asynchronousEvictions || remote)
  val requestFromMeta = Flipped(Decoupled(new Bundle {
    val install = Bool()
    val previous = new TPPoolRef
    val trigger = UInt(lineBits.W)
    val length = UInt(log2Ceil(TPAddress.maxRecordLength + 1).W)
    val targets = Vec(TPAddress.maxRecordLength, new TPLine(lineBits, aliasBits))
    val owner = Option.when(remote)(new TPRecordRef)
  }))
  val resultToMeta = Decoupled(new Bundle {
    val success = Bool()
    val ref = new TPPoolRef
    val targets = Vec(TPAddress.maxRecordLength, new TPLine(lineBits, aliasBits))
    val evictedOwner = Option.when(remote)(Valid(new TPPayloadEviction))
  })
  val evictionToMeta = Option.when(asynchronousEvictions)(Decoupled(new TPPayloadEviction))
}

/** The two single-port banks store signed offsets or full physical lines.
  * A released slot links to the next free slot in its first word.
  */
private[prefetch] class TPRecordPools(
  lineBits: Int,
  aliasBits: Int,
  compactSlots: Int,
  fullSlots: Int
) extends Module {
  import TPAddress.maxRecordLength

  require(lineBits >= compactOffsetBits && aliasBits >= 1)
  require(compactSlots > 1 && compactSlots < TPPoolRef.invalidSlot)
  require(fullSlots > 1 && fullSlots < TPPoolRef.invalidSlot)
  private val lineType = new TPLine(lineBits, aliasBits)
  val io = IO(new TPPayloadPort(lineBits, aliasBits))

  private val compact = Module(new PrefetchSRAM(new TPLine(compactOffsetBits, aliasBits), set = compactSlots,
    way = maxRecordLength))
  private val full = Module(new PrefetchSRAM(lineType.cloneType, set = fullSlots, way = maxRecordLength))
  private val compactHead = RegInit(TPPoolRef.invalidSlot.U(TPPoolRef.slotBits.W))
  private val fullHead = RegInit(TPPoolRef.invalidSlot.U(TPPoolRef.slotBits.W))
  private val compactNext = RegInit(0.U(log2Ceil(compactSlots + 1).W))
  private val fullNext = RegInit(0.U(log2Ceil(fullSlots + 1).W))
  private val s1_ready = Wire(Bool())

  // s0 chooses a bank and a slot. A payload query or a free-list pop
  // obtains its read port on the same edge as request acceptance.
  private val s0_request = io.requestFromMeta.bits
  private val s0_valid = io.requestFromMeta.fire
  private val s0_offsets = s0_request.targets.map(target => target.line.zext - s0_request.trigger.zext)
  private val s0_encodable = s0_offsets.zipWithIndex.map { case (delta, index) =>
    index.U >= s0_request.length || (delta >= compactOffsetMin.S && delta <= compactOffsetMax.S)
  }.reduce(_ && _)
  private val compactReleased = compactHead =/= TPPoolRef.invalidSlot.U
  private val fullReleased = fullHead =/= TPPoolRef.invalidSlot.U
  private val s0_reuseCompact = s0_request.previous.validSlot && s0_request.previous.compact
  private val s0_reuseFull = s0_request.previous.validSlot && !s0_request.previous.compact
  private val s0_selectCompact = s0_encodable && (s0_reuseCompact || compactReleased || compactNext < compactSlots.U)
  private val s0_reuse = Mux(s0_selectCompact, s0_reuseCompact, s0_reuseFull)
  private val s0_freeHead = Mux(s0_selectCompact, compactHead, fullHead)
  private val s0_released = Mux(s0_selectCompact, compactReleased, fullReleased)
  private val s0_next = Mux(s0_selectCompact, compactNext, fullNext)
  private val s0_available = s0_selectCompact || s0_reuseFull || fullReleased || fullNext < fullSlots.U
  private val s0_ref = Wire(new TPPoolRef)
  private val s0_needsPop = s0_request.install && s0_available && !s0_reuse && s0_released
  private val s0_needsRead = !s0_request.install || s0_needsPop
  private val s0_readCompact = Mux(s0_request.install, s0_selectCompact, s0_request.previous.compact)
  private val s0_readSlot = Mux(s0_request.install, s0_freeHead, s0_request.previous.slot)
  private val s0_read = io.requestFromMeta.valid && s1_ready && s0_needsRead

  s0_ref.slot := Mux(s0_reuse, s0_request.previous.slot, Mux(s0_released, s0_freeHead, s0_next))
  s0_ref.compact := s0_selectCompact
  s0_ref.lengthCode := s0_request.length - minimumRecordLength.U
  compact.io.r(s0_read && s0_readCompact, s0_readSlot)
  full.io.r(s0_read && !s0_readCompact, s0_readSlot)
  io.requestFromMeta.ready := s1_ready &&
    (!s0_needsRead || Mux(s0_readCompact, compact.io.r.req.ready, full.io.r.req.ready))
  when(s0_valid) {
    when(s0_request.install) {
      assert(s0_request.length >= minimumRecordLength.U && s0_request.length <= maxRecordLength.U)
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
  private val s1_compactRaw = compact.io.r.resp.data
  private val s1_fullRaw = full.io.r.resp.data
  private val s1_savedCompact = RegEnable(s1_compactRaw, s1_compactReturn && !s1_retire)
  private val s1_savedFull = RegEnable(s1_fullRaw, s1_fullReturn && !s1_retire)
  private val s1_compactRow = Mux(s1_compactReturn, s1_compactRaw, s1_savedCompact)
  private val s1_fullRow = Mux(s1_fullReturn, s1_fullRaw, s1_savedFull)
  // Accepting an install result authorizes both the payload write and any release.
  private val s1_install = s1_retire && s1_request.install && s1_available
  private val s1_release = s1_install && s1_request.previous.validSlot && !s1_reuse
  private val s1_releaseCompact = s1_release && s1_request.previous.compact
  private val s1_releaseFull = s1_release && !s1_request.previous.compact
  private val s1_writeCompact = (s1_install && s1_ref.compact) || s1_releaseCompact
  private val s1_writeFull = (s1_install && !s1_ref.compact) || s1_releaseFull
  private val s1_compactPayload = Wire(Vec(maxRecordLength, new TPLine(compactOffsetBits, aliasBits)))
  private val s1_fullPayload = WireInit(s1_request.targets)

  s1_ready := !s1_valid || (s1_retire && !s1_request.install)
  s1_nextValid := s0_valid || (s1_valid && !s1_retire)
  for (i <- 0 until maxRecordLength) {
    s1_compactPayload(i).line := s1_request.targets(i).line - s1_request.trigger
    s1_compactPayload(i).alias := s1_request.targets(i).alias
  }
  when(s1_releaseCompact) { s1_compactPayload.head.line := compactHead }
  when(s1_releaseFull) { s1_fullPayload.head.line := fullHead }
  // A release always goes to the bank opposite the installed payload.
  compact.io.w(s1_writeCompact, s1_compactPayload, Mux(s1_releaseCompact, s1_request.previous.slot, s1_ref.slot),
    Fill(maxRecordLength, true.B))
  full.io.w(s1_writeFull, s1_fullPayload, Mux(s1_releaseFull, s1_request.previous.slot, s1_ref.slot),
    Fill(maxRecordLength, true.B))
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
  io.resultToMeta.bits.ref := Mux(s1_request.install && s1_available, s1_ref, s1_request.previous)
  io.resultToMeta.bits.success := !s1_request.install || s1_available
  for (i <- 0 until maxRecordLength) {
    val target = io.resultToMeta.bits.targets(i)
    val decoded = s1_request.trigger + s1_compactRow(i).line.asSInt.pad(lineBits).asUInt
    target.line := Mux(s1_request.previous.compact, decoded, s1_fullRow(i).line)
    target.alias := Mux(s1_request.previous.compact, s1_compactRow(i).alias, s1_fullRow(i).alias)
  }
  when(s1_request.install) { io.resultToMeta.bits.targets := 0.U.asTypeOf(io.resultToMeta.bits.targets) }
}
