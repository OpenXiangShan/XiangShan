package xiangshan.mem.prefetch.temporal

import chisel3._
import chisel3.util._
import xiangshan.mem.prefetch.PrefetchSRAM

private[prefetch] object TemporalPoolRef {
  val SlotBits = 15
  val Invalid = (1 << SlotBits) - 1
}

private[prefetch] class TemporalPoolRef extends Bundle {
  val slot = UInt(TemporalPoolRef.SlotBits.W)
  val compact = Bool()
  // Completed records have 9 to 12 targets.
  val lengthCode = UInt(2.W)
  def length: UInt = lengthCode +& TemporalPolicy.MinimumRecordLength.U
  def validSlot: Bool = slot =/= TemporalPoolRef.Invalid.U
}

/** Compact (signed 16-bit line offsets) and full (physical line numbers) SRAMs.
  * Each slot stores the target aliases alongside the offsets or line numbers.
  * An unused slot links to the next released slot in its first word.
  */
private[prefetch] class TemporalRecordPools(
  lineBits: Int,
  aliasBits: Int,
  compactSlots: Int,
  fullSlots: Int
) extends Module {
  import TemporalAddress.RecordLength
  import TemporalPolicy._

  require(lineBits >= CompactOffsetBits && aliasBits >= 1)
  require(compactSlots > 1 && compactSlots < TemporalPoolRef.Invalid)
  require(fullSlots > 1 && fullSlots < TemporalPoolRef.Invalid)
  private val lineType = new TemporalLine(lineBits, aliasBits)
  val io = IO(new Bundle {
    val request = Flipped(Decoupled(new Bundle {
      val install = Bool()
      val previous = new TemporalPoolRef
      val trigger = UInt(lineBits.W)
      val length = UInt(log2Ceil(RecordLength + 1).W)
      val targets = Vec(RecordLength, lineType.cloneType)
    }))
    val response = Decoupled(new Bundle {
      val success = Bool()
      val reference = new TemporalPoolRef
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

  private val s0_request = io.request.bits
  private val s1_nextValid = Wire(Bool())
  private val s1_valid = RegNext(s1_nextValid, false.B)
  private val s1_request = RegEnable(s0_request, io.request.fire)
  private val results = Module(new Queue(chiselTypeOf(io.response.bits), ResultQueueDepth))
  io.response <> results.io.deq
  private val s1_retire = s1_valid && results.io.enq.ready
  s1_nextValid := io.request.fire || (s1_valid && !s1_retire)
  // Allocation changes a free-list head or bump pointer at retirement.
  // A younger allocation must see that update before choosing its slot.
  private val s1_ready = !s1_valid || (s1_retire && !s1_request.install)

  private val deltas = s0_request.targets.map(target => target.line.zext - s0_request.trigger.zext)
  private val encodable = deltas.zipWithIndex.map { case (delta, index) =>
    index.U >= s0_request.length || (delta >= CompactOffsetMin.S && delta <= CompactOffsetMax.S)
  }.reduce(_ && _)
  private val compactReleased = compactHead =/= TemporalPoolRef.Invalid.U
  private val fullReleased = fullHead =/= TemporalPoolRef.Invalid.U
  private val reuseCompact = s0_request.previous.validSlot && s0_request.previous.compact
  private val reuseFull = s0_request.previous.validSlot && !s0_request.previous.compact
  private val selectCompact = encodable && (reuseCompact || compactReleased || compactNext < compactSlots.U)
  private val reuse = Mux(selectCompact, reuseCompact, reuseFull)
  private val freeHead = Mux(selectCompact, compactHead, fullHead)
  private val released = Mux(selectCompact, compactReleased, fullReleased)
  private val next = Mux(selectCompact, compactNext, fullNext)
  private val allocSlot = Mux(reuse, s0_request.previous.slot, Mux(released, freeHead, next))
  private val available = selectCompact || reuseFull || fullReleased || fullNext < fullSlots.U

  private val s0_ref = Wire(new TemporalPoolRef)
  s0_ref.slot := allocSlot
  s0_ref.compact := selectCompact
  s0_ref.lengthCode := s0_request.length - 9.U
  private val needsFreeList = s0_request.install && available && !reuse && released
  private val needsRead = !s0_request.install || needsFreeList
  private val s1_ref = RegEnable(s0_ref, io.request.fire)
  private val s1_available = RegEnable(available, io.request.fire)
  private val s1_pop = RegEnable(needsFreeList, io.request.fire)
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
  private val compactW = Wire(Vec(RecordLength, new TemporalLine(CompactOffsetBits, aliasBits)))
  private val fullW = WireInit(s1_request.targets)
  for (i <- 0 until RecordLength) {
    compactW(i).line := s1_request.targets(i).line - s1_request.trigger
    compactW(i).alias := s1_request.targets(i).alias
  }
  when(compactFree) { compactW.head.line := compactHead }
  when(fullFree) { fullW.head.line := fullHead }
  private val readValid = io.request.valid && s1_ready && needsRead
  compact.io.r(readValid && readCompact, readSlot)
  full.io.r(readValid && !readCompact, readSlot)
  io.request.ready := s1_ready && (!needsRead || Mux(readCompact, compact.io.r.req.ready, full.io.r.req.ready))

  private val compactAddr = Mux(compactFree, s1_request.previous.slot, s1_ref.slot)
  private val fullAddr = Mux(fullFree, s1_request.previous.slot, s1_ref.slot)
  compact.io.w(compactWrite, compactW, compactAddr, 1.U(1.W))
  full.io.w(fullWrite, fullW, fullAddr, 1.U(1.W))
  private val compactR = compact.io.r.req.fire
  private val fullR = full.io.r.req.fire
  private val rawCompact = compact.io.r.resp.data.head
  private val rawFull = full.io.r.resp.data.head
  private val compactFresh = RegNext(compactR, false.B)
  private val fullFresh = RegNext(fullR, false.B)
  private val compactRead = WireInit(RegEnable(rawCompact, compactFresh))
  when(compactFresh) { compactRead := rawCompact }
  private val fullRead = WireInit(RegEnable(rawFull, fullFresh))
  when(fullFresh) { fullRead := rawFull }
  when(compactWrite) { assert(compact.io.w.req.fire) }
  when(fullWrite) { assert(full.io.w.req.fire) }
  assert((compactR || fullR) === (io.request.fire && needsRead))
  when(io.request.fire) {
    when(s0_request.install) {
      assert(s0_request.length >= MinimumRecordLength.U && s0_request.length <= RecordLength.U)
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
  results.io.enq.bits.reference := Mux(s1_request.install && s1_available, s1_ref, s1_request.previous)
  results.io.enq.bits.success := !s1_request.install || s1_available
  for (i <- 0 until RecordLength) {
    val target = results.io.enq.bits.targets(i)
    val decoded = s1_request.trigger + compactRead(i).line.asSInt.pad(lineBits).asUInt
    target.line := Mux(s1_request.previous.compact, decoded, fullRead(i).line)
    target.alias := Mux(s1_request.previous.compact, compactRead(i).alias, fullRead(i).alias)
  }
  when(s1_request.install) { results.io.enq.bits.targets := 0.U.asTypeOf(results.io.enq.bits.targets) }
}
