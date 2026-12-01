package xiangshan.mem.prefetch.temporal

import chisel3._
import chisel3.util._
import xiangshan.mem.prefetch.PrefetchSRAM

private[prefetch] object TemporalMetaOp extends ChiselEnum {
  val Query, Install, Feedback = Value
}

private[xiangshan] class TemporalRecordRef extends Bundle {
  val slot = UInt(TemporalPolicy.DirectorySlotBits.W)
  val generation = UInt(TemporalPolicy.RecordGenerationBits.W)
}

/** Directory queries can overlap. Publish an installed entry after its payload is ready. */
private[prefetch] class TemporalMeta(
  lineBits: Int,
  aliasBits: Int,
  sets: Int = TemporalPolicy.MetaSets,
  ways: Int = TemporalPolicy.MetaWays,
  compactSlots: Int = TemporalPolicy.CompactSlots,
  fullSlots: Int = TemporalPolicy.FullSlots
) extends Module {
  import TemporalAddress._
  import TemporalPolicy._
  import TemporalMetaOp._

  require(sets > 1 && ways > 1 && isPow2(ways) && sets * ways <= (1 << DirectorySlotBits))
  private val setBits = log2Ceil(sets)
  private val wayBits = log2Ceil(ways)
  private val implicitBits = Integer.numberOfTrailingZeros(sets)
  require(implicitBits < lineBits && implicitBits <= 10)

  val io = IO(new Bundle {
    val request = Flipped(Decoupled(new Bundle {
      val op = TemporalMetaOp()
      val record = new TemporalRecord(lineBits, aliasBits, PcBits)
      val allowReplay = Bool()
      val reference = new TemporalRecordRef
      val priority = UInt(2.W)
    }))
    val response = Decoupled(new Bundle {
      val hit = Bool()
      val success = Bool()
      val record = new TemporalRecord(lineBits, aliasBits, PcBits)
      val reference = new TemporalRecordRef
    })
    // Negative membership uses only directory valid bits; there is no second SRAM read.
    val earlyPC = Input(UInt(PcBits.W))
    val earlyTrigger = Input(UInt(lineBits.W))
    val setPopulated = Output(Bool())
    val generationWrap = Decoupled(UInt(RecordGenerationBits.W))
  })

  private class Entry extends Bundle {
    val pc = UInt(PcBits.W)
    val tag = UInt((lineBits - implicitBits).W)
    val roles = UInt(2.W)
    val kind = UInt(2.W)
    val payload = new TemporalPoolRef
    val generation = UInt(TemporalPolicy.RecordGenerationBits.W)
    val rrpv = UInt(2.W)
  }

  private val pool = Module(new TemporalRecordPools(lineBits, aliasBits, compactSlots, fullSlots))
  private val directory = Module(new PrefetchSRAM(new Entry, sets, ways))
  private val valid = RegInit(VecInit(Seq.fill(sets)(0.U(ways.W))))
  private val populated = VecInit(valid.map(_.orR))
  private val earlySet = Wire(UInt(setBits.W))
  earlySet := metaHash(io.earlyPC, io.earlyTrigger) % sets.U
  io.setPopulated := populated(earlySet)
  private val results = Module(new Queue(chiselTypeOf(io.response.bits), ResultQueueDepth))
  io.response <> results.io.deq
  private val readSet = Wire(UInt(setBits.W))
  readSet := Mux(io.request.bits.op === Feedback, io.request.bits.reference.slot >> wayBits,
    metaHash(io.request.bits.record.pc, io.request.bits.record.trigger) % sets.U)
  private val s0_nextValid = Wire(Bool())
  private val s0_valid = RegNext(s0_nextValid, false.B)
  private val s0_request = RegEnable(io.request.bits, io.request.fire)
  private val s0_set = RegEnable(readSet, io.request.fire)
  private val s0_fire = Wire(Bool())
  private val s1_nextValid = Wire(Bool())
  private val s1_valid = RegNext(s1_nextValid, false.B)
  private val s1_request = RegEnable(s0_request, s0_fire)
  private val s1_set = RegEnable(s0_set, s0_fire)
  private val s1_key = s1_request.record
  private val s1_tag = s1_key.trigger(lineBits - 1, implicitBits)

  // After inspection, only a payload fetch or a directory mutation holds this
  // transaction slot. Ordinary misses and suppressed hits retire every cycle.
  private val s2_nextValid = Wire(Bool())
  private val s2_valid = RegNext(s2_nextValid, false.B)
  private val s2_start = Wire(Bool())
  private val s2_request = RegEnable(s1_request, s2_start)
  private val s2_set = RegEnable(s1_set, s2_start)
  private val commit = Wire(Bool())
  private val writeRow = Wire(Vec(ways, new Entry))
  directory.io.w(commit, writeRow, s2_set, Fill(ways, true.B))
  private val raw = directory.io.r.resp.data
  private val fresh = RegNext(directory.io.r.req.fire, false.B)
  private val s0_row = WireInit(RegEnable(raw, fresh))
  when(fresh) { s0_row := raw }
  private val s1_row = RegEnable(s0_row, s0_fire)
  private val s1_hits = VecInit(s1_row.zipWithIndex.map { case (entry, i) =>
    valid(s1_set)(i) && entry.pc === s1_key.pc && entry.tag === s1_tag
  })
  private val s1_hit = s1_hits.asUInt.orR
  private val empty = ~valid(s1_set)
  private val maxPriority = s1_row.map(_.rrpv).reduce((a, b) => Mux(a >= b, a, b))
  private val oldest = VecInit(s1_row.map(_.rrpv === maxPriority)).asUInt
  private val s1_way = Mux(s1_request.op === Feedback, s1_request.reference.slot(wayBits - 1, 0),
    Mux(s1_hit, OHToUInt(s1_hits), Mux(empty.orR, PriorityEncoder(empty), PriorityEncoder(oldest))))
  private val s1_entry = s1_row(s1_way)
  private val s1_present = valid(s1_set)(s1_way)
  private val s1_old = s1_hit && (s1_request.op === Install || (s1_request.op === Query && s1_request.allowReplay))
  private val s1_current = s1_present && s1_request.reference.generation === s1_entry.generation
  private val s1_slow = s1_request.op === Install || s1_old || (s1_request.op === Feedback && s1_current)
  private val s1_result = WireDefault(0.U.asTypeOf(io.response.bits))
  s1_result.record := s1_key
  s1_result.reference.slot := Cat(s1_set, s1_way)
  s1_result.reference.generation := Mux(s1_present, s1_entry.generation, 0.U)
  s1_result.hit := s1_hit && s1_request.op =/= Feedback
  s1_result.success := s1_request.op === Feedback && s1_current
  when(s1_old) {
    s1_result.record.roles := s1_entry.roles | s1_key.roles
    s1_result.record.kind := s1_entry.kind
  }

  private val s1_ready = !s1_valid || (!s1_slow && results.io.enq.ready)
  s0_fire := s0_valid && !s2_valid && s1_ready
  s0_nextValid := io.request.fire || (s0_valid && !s0_fire)
  // A directory mutation must retire before any later read can snapshot its row.
  private val mutationPending = RegInit(false.B)
  private val readEligible = (!s0_valid || s0_fire) && !mutationPending
  directory.io.r(io.request.valid && readEligible, readSet)
  io.request.ready := readEligible && directory.io.r.req.ready
  when(io.request.fire && io.request.bits.op =/= Query) { mutationPending := true.B }
  private val s1_retire = s1_valid && Mux(s1_slow, !s1_old || pool.io.request.ready, results.io.enq.ready)
  s2_start := s1_retire && s1_slow
  s1_nextValid := s0_fire || (s1_valid && !s1_retire)
  when(io.request.fire && io.request.bits.op === Feedback) {
    assert(io.request.bits.reference.slot < (sets * ways).U)
  }

  private val s1_aging = s1_request.op === Install && !s1_hit && !empty.orR
  private val prepared = WireInit(s1_row)
  when(s1_aging) {
    for (i <- 0 until ways) { prepared(i).rrpv := s1_row(i).rrpv + (3.U - maxPriority) }
  }
  when(!s1_present) {
    prepared(s1_way).payload.slot := TemporalPoolRef.Invalid.U
    prepared(s1_way).generation := 0.U
  }
  when(s1_request.op === Feedback) { prepared(s1_way).rrpv := s1_request.priority }
  private val s2_row = RegEnable(prepared, s2_start)
  private val s2_way = RegEnable(s1_way, s2_start)
  private val s2_aging = RegEnable(s1_aging, s2_start)
  private val s2_result = RegEnable(s1_result, s2_start)
  private val s2_entry = s2_row(s2_way)

  private val oldReturned = Wire(Bool())
  private val allocated = Wire(Bool())
  private val allocate = Wire(Bool())
  private val needAllocate = RegNext((s2_start && s1_request.op === Install && !s1_old) ||
    (oldReturned && s2_request.op === Install) || (allocate && !pool.io.request.ready), false.B)
  allocate := needAllocate
  pool.io.request.valid := (s1_valid && s1_old) || allocate
  pool.io.request.bits.install := allocate
  pool.io.request.bits.previous := Mux(allocate, s2_entry.payload, s1_entry.payload)
  private val poolKey = Mux(allocate, s2_request.record, s1_key)
  pool.io.request.bits.trigger := poolKey.trigger
  pool.io.request.bits.length := poolKey.length
  pool.io.request.bits.targets := poolKey.targets

  private val waitOldNext = Wire(Bool())
  private val waitOld = RegNext(waitOldNext, false.B)
  private val waitAllocNext = Wire(Bool())
  private val waitAlloc = RegNext(waitAllocNext, false.B)
  waitOldNext := (s2_start && s1_old) || (waitOld && !oldReturned)
  waitAllocNext := (pool.io.request.fire && allocate) || (waitAlloc && !allocated)
  pool.io.response.ready := waitOld || waitAlloc
  oldReturned := waitOld && pool.io.response.fire
  allocated := waitAlloc && pool.io.response.fire
  private val payload = pool.io.response.bits
  private val sameTargets = payload.targets.zip(s2_request.record.targets).zipWithIndex.map {
    case ((old, replacement), i) => i.U >= s2_request.record.length || old.line === replacement.line
  }.reduce(_ && _)
  private val samePayload = RegEnable(payload.reference.length === s2_request.record.length && sameTargets,
    oldReturned && s2_request.op === Install)
  private val s2_hadOld = RegEnable(s1_old, s2_start)
  private val reuse = s2_hadOld && samePayload
  private val allocation = RegEnable(payload.reference, allocated)
  private val allocationOK = RegEnable(payload.success, allocated)
  private val oldData = RegEnable(payload, oldReturned && s2_request.op === Query)

  // The directory becomes visible only after any pool write/release and wrap notification.
  private val wrapNext = Wire(Bool())
  private val wrapPending = RegNext(wrapNext, false.B)
  private val wraps = allocated && payload.success && !reuse && s2_entry.generation.andR
  wrapNext := wraps || (wrapPending && !io.generationWrap.fire)
  io.generationWrap.valid := wrapPending
  io.generationWrap.bits := s2_result.reference.slot
  private val finishNext = Wire(Bool())
  private val finish = RegNext(finishNext, false.B)
  finishNext := (s2_start && s1_request.op === Feedback) || (oldReturned && s2_request.op === Query) ||
    (allocated && !wraps) || io.generationWrap.fire || (finish && !results.io.enq.ready)
  private val retire = finish && results.io.enq.ready
  s2_nextValid := s2_start || (s2_valid && !retire)
  when((s1_retire && !s1_slow && s1_request.op =/= Query) || (retire && s2_request.op =/= Query)) {
    mutationPending := false.B
  }
  private val installed = s2_request.op === Install && allocationOK
  commit := retire && (s2_request.op === Feedback || installed || (s2_request.op === Install && s2_aging))
  writeRow := s2_row
  when(installed) {
    val entry = writeRow(s2_way)
    entry.pc := s2_request.record.pc
    entry.tag := s2_request.record.trigger(lineBits - 1, implicitBits)
    entry.roles := s2_request.record.roles
    entry.kind := s2_request.record.kind
    entry.payload := allocation
    when(!reuse) {
      entry.generation := s2_entry.generation + 1.U
      entry.rrpv := 2.U
    }
    when(retire) { valid(s2_set) := valid(s2_set) | UIntToOH(s2_way, ways) }
  }

  results.io.enq.valid := (s1_valid && !s1_slow) || finish
  results.io.enq.bits := Mux(finish, s2_result, s1_result)
  when(finish && s2_request.op === Query) {
    results.io.enq.bits.success := true.B
    results.io.enq.bits.record.length := oldData.reference.length
    results.io.enq.bits.record.targets := oldData.targets
  }
  when(finish && s2_request.op === Install) {
    results.io.enq.bits.success := allocationOK
    when(allocationOK && !reuse) { results.io.enq.bits.reference.generation := s2_entry.generation + 1.U }
  }
  when(commit) { assert(directory.io.w.req.fire) }
  assert(!(commit && io.request.fire))
}
