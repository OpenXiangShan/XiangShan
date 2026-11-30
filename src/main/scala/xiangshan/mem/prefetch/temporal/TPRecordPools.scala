package xiangshan.mem.prefetch.temporal

import xiangshan.mem.prefetch.temporal.TPPolicy._
import chisel3._
import chisel3.util._
import xiangshan.mem.prefetch.PrefetchSRAM

private[prefetch] object TPPoolRef {
  val slotBits = log2Ceil(defaultCompactSlots + 1)
  val invalidSlot = (1 << slotBits) - 1
}

private[prefetch] class TPPoolRef extends Bundle {
  val slot = UInt(TPPoolRef.slotBits.W)
  val compact = Bool()
  // Completed records have 9 to 12 targets.
  val lengthCode = UInt(log2Ceil(TPAddress.maxRecordLength - minimumRecordLength + 1).W)
  def length: UInt = lengthCode +& minimumRecordLength.U
  def validSlot: Bool = slot =/= TPPoolRef.invalidSlot.U
}

/** Compact (signed 16-bit line offsets) and full (physical line numbers) SRAMs.
  * Each slot stores the target aliases alongside the offsets or line numbers.
  * An unused slot links to the next released slot in its first word.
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
  val io = IO(new Bundle {
    val request = Flipped(Decoupled(new Bundle {
      val install = Bool()
      val previous = new TPPoolRef
      val trigger = UInt(lineBits.W)
      val length = UInt(log2Ceil(maxRecordLength + 1).W)
      val targets = Vec(maxRecordLength, lineType.cloneType)
    }))
    val response = Decoupled(new Bundle {
      val success = Bool()
      val ref = new TPPoolRef
      val targets = Vec(maxRecordLength, lineType.cloneType)
    })
  })

  private val compact = Module(new PrefetchSRAM(new TPLine(compactOffsetBits, aliasBits), set = compactSlots,
    way = maxRecordLength))
  private val full = Module(new PrefetchSRAM(lineType.cloneType, set = fullSlots, way = maxRecordLength))
  private val compactHead = RegInit(TPPoolRef.invalidSlot.U(TPPoolRef.slotBits.W))
  private val fullHead = RegInit(TPPoolRef.invalidSlot.U(TPPoolRef.slotBits.W))
  private val compactNext = RegInit(0.U(log2Ceil(compactSlots + 1).W))
  private val fullNext = RegInit(0.U(log2Ceil(fullSlots + 1).W))

  private val s0_request = io.request.bits
  private val s1_nextValid = Wire(Bool())
  private val s1_valid = RegNext(s1_nextValid, false.B)
  private val s1_request = RegEnable(s0_request, io.request.fire)
  private val results = Module(new Queue(chiselTypeOf(io.response.bits), resultQueueDepth))
  io.response <> results.io.deq
  private val s1_retire = s1_valid && results.io.enq.ready
  s1_nextValid := io.request.fire || (s1_valid && !s1_retire)
  // Allocation changes a free-list head or bump pointer at retirement.
  // A younger allocation must see that update before choosing its slot.
  private val s1_ready = !s1_valid || (s1_retire && !s1_request.install)

  private val deltas = s0_request.targets.map(target => target.line.zext - s0_request.trigger.zext)
  private val encodable = deltas.zipWithIndex.map { case (delta, index) =>
    index.U >= s0_request.length || (delta >= compactOffsetMin.S && delta <= compactOffsetMax.S)
  }.reduce(_ && _)
  private val compactReleased = compactHead =/= TPPoolRef.invalidSlot.U
  private val fullReleased = fullHead =/= TPPoolRef.invalidSlot.U
  private val reuseCompact = s0_request.previous.validSlot && s0_request.previous.compact
  private val reuseFull = s0_request.previous.validSlot && !s0_request.previous.compact
  private val selectCompact = encodable && (reuseCompact || compactReleased || compactNext < compactSlots.U)
  private val reuse = Mux(selectCompact, reuseCompact, reuseFull)
  private val freeHead = Mux(selectCompact, compactHead, fullHead)
  private val released = Mux(selectCompact, compactReleased, fullReleased)
  private val next = Mux(selectCompact, compactNext, fullNext)
  private val allocSlot = Mux(reuse, s0_request.previous.slot, Mux(released, freeHead, next))
  private val available = selectCompact || reuseFull || fullReleased || fullNext < fullSlots.U

  private val s0_ref = Wire(new TPPoolRef)
  s0_ref.slot := allocSlot
  s0_ref.compact := selectCompact
  s0_ref.lengthCode := s0_request.length - minimumRecordLength.U
  private val needsPop = s0_request.install && available && !reuse && released
  private val needsRead = !s0_request.install || needsPop
  private val pop = io.request.fire && needsPop
  private val s1_ref = RegEnable(s0_ref, io.request.fire)
  private val s1_available = RegEnable(available, io.request.fire)
  private val s1_pop = RegEnable(pop, io.request.fire)
  private val s1_reuse = RegEnable(reuse, io.request.fire)
  private val write = s1_retire && s1_request.install && s1_available
  private val free = write && s1_request.previous.validSlot && !s1_reuse
  private val readCompact = Mux(s0_request.install, selectCompact, s0_request.previous.compact)
  private val readSlot = Mux(s0_request.install, freeHead, s0_request.previous.slot)

  // Releases always cross banks. Commit both writes together so readers
  // cannot observe an allocated record before its previous slot is released.
  private val compactFree = free && s1_request.previous.compact
  private val fullFree = free && !s1_request.previous.compact
  private val compactWrite = (write && s1_ref.compact) || compactFree
  private val fullWrite = (write && !s1_ref.compact) || fullFree
  private val compactW = Wire(Vec(maxRecordLength, new TPLine(compactOffsetBits, aliasBits)))
  private val fullW = WireInit(s1_request.targets)
  for (i <- 0 until maxRecordLength) {
    compactW(i).line := s1_request.targets(i).line - s1_request.trigger
    compactW(i).alias := s1_request.targets(i).alias
  }
  when(compactFree) { compactW.head.line := compactHead }
  when(fullFree) { fullW.head.line := fullHead }
  private val requestRead = io.request.valid && s1_ready && needsRead
  compact.io.r(requestRead && readCompact, readSlot)
  full.io.r(requestRead && !readCompact, readSlot)
  io.request.ready := s1_ready && (!needsRead || Mux(readCompact, compact.io.r.req.ready, full.io.r.req.ready))
  compact.io.w(compactWrite, compactW, Mux(compactFree, s1_request.previous.slot, s1_ref.slot), Fill(maxRecordLength, true.B))
  full.io.w(fullWrite, fullW, Mux(fullFree, s1_request.previous.slot, s1_ref.slot), Fill(maxRecordLength, true.B))
  when(compactWrite || fullWrite) { assert(compact.io.w.req.ready && full.io.w.req.ready) }
  private val compactR = compact.io.r.req.fire
  private val fullR = full.io.r.req.fire
  private val rawCompact = compact.io.r.resp.data
  private val rawFull = full.io.r.resp.data
  private val compactFresh = RegNext(compactR, false.B)
  private val fullFresh = RegNext(fullR, false.B)
  private val compactRead = WireInit(RegEnable(rawCompact, compactFresh))
  when(compactFresh) { compactRead := rawCompact }
  private val fullRead = WireInit(RegEnable(rawFull, fullFresh))
  when(fullFresh) { fullRead := rawFull }
  assert(!(compactR && compactWrite))
  assert(!(fullR && fullWrite))
  when(io.request.fire) {
    when(s0_request.install) {
      assert(s0_request.length >= minimumRecordLength.U && s0_request.length <= maxRecordLength.U)
    }.otherwise {
      assert(s0_request.previous.validSlot)
      assert(s0_request.previous.slot < Mux(s0_request.previous.compact, compactSlots.U, fullSlots.U))
    }
  }
  when(write && !s1_reuse) {
    when(s1_ref.compact) {
      when(s1_pop) { compactHead := compactRead.head.line }.otherwise { compactNext := compactNext + 1.U }
    }.otherwise {
      when(s1_pop) { fullHead := fullRead.head.line }.otherwise { fullNext := fullNext + 1.U }
    }
  }
  when(compactFree) { compactHead := s1_request.previous.slot }
  when(fullFree) { fullHead := s1_request.previous.slot }

  results.io.enq.valid := s1_valid
  results.io.enq.bits.ref := Mux(s1_request.install && s1_available, s1_ref, s1_request.previous)
  results.io.enq.bits.success := !s1_request.install || s1_available
  for (i <- 0 until maxRecordLength) {
    val target = results.io.enq.bits.targets(i)
    val decoded = s1_request.trigger + compactRead(i).line.asSInt.pad(lineBits).asUInt
    target.line := Mux(s1_request.previous.compact, decoded, fullRead(i).line)
    target.alias := Mux(s1_request.previous.compact, compactRead(i).alias, fullRead(i).alias)
  }
  when(s1_request.install) { results.io.enq.bits.targets := 0.U.asTypeOf(results.io.enq.bits.targets) }
}
