package xiangshan.mem.prefetch.temporal

import chisel3._
import chisel3.util._
import utility.ReplacementPolicy
import xiangshan.mem.prefetch.PrefetchSRAM
import xiangshan.mem.prefetch.temporal.TPPolicy._

private[prefetch] class TPTrainingLoad(lineBits: Int, aliasBits: Int) extends Bundle {
  val pc = UInt(TPAddress.hashedPCBits.W)
  val target = new TPLine(lineBits, aliasBits)
  val roles = UInt(roleBits.W)
  val kind = UInt(kindBits.W)
  val bypassSampler = Bool()
}

/** Filter (s0–s2) and Sampler (s3–s5) use consecutive stage numbers for
  * the unstalled path. The FIFO lets the two components stall independently.
  */
private[prefetch] class TPTraining(lineBits: Int, aliasBits: Int,
  samplerSets: Int, samplerWays: Int) extends Module {
  import TPAddress._

  private val filterIndexBits = log2Ceil(filterSets)
  private val samplerIndexBits = log2Ceil(samplerSets)

  val io = IO(new Bundle {
    val loadFromEngine = Flipped(Decoupled(new TPTrainingLoad(lineBits, aliasBits)))
    val pairToRecorder = Decoupled(new TPPair(lineBits, aliasBits))
    val filterMissToEngine = Valid(UInt(hashedPCBits.W))
    val samplerDiscardToEngine = Valid(UInt(hashedPCBits.W))
    val bypassToEngine = Output(Bool())
    val unchangedToEngine = Output(Bool())
  })

  private class FilterEntry extends Bundle {
    val tagPC = UInt((hashedPCBits - filterIndexBits).W)
    val last = new TPLine(lineBits, aliasBits)
    val count = UInt(countBits.W)
    val epoch = UInt(epochBits.W)
    val roles = UInt(roleBits.W)
  }
  private class SamplerEntry extends Bundle {
    val baseTag = UInt((lineBits - samplerIndexBits).W)
    val pc = UInt(hashedPCBits.W)
    val target = new TPLine(lineBits, aliasBits)
    val stability = UInt(stabilityBits.W)
    val roles = UInt(roleBits.W)
  }

  private val filterTable = Module(new PrefetchSRAM(new FilterEntry, set = filterSets, way = filterWays))
  private val filterValid = RegInit(VecInit(Seq.fill(filterSets)(0.U(filterWays.W))))
  private val filterReplacement = ReplacementPolicy.fromString("setplru", filterWays, filterSets)
  private val samplerTable = Module(new PrefetchSRAM(new SamplerEntry, set = samplerSets, way = samplerWays))
  private val samplerValid = RegInit(VecInit(Seq.fill(samplerSets)(0.U(samplerWays.W))))
  private val samplerReplacement = ReplacementPolicy.fromString("setplru", samplerWays, samplerSets)

  private val s1_ready = Wire(Bool())
  private val s2_ready = Wire(Bool())
  private val s3_ready = Wire(Bool())
  private val s4_ready = Wire(Bool())
  private val s5_ready = Wire(Bool())
  private val s0_filterRAW = Wire(Bool())
  private val s3_samplerRAW = Wire(Bool())
  private val filterCached = RegInit(false.B)
  private val filterCachedSet = Reg(UInt(filterIndexBits.W))
  private val filterCachedRow = Reg(Vec(filterWays, new FilterEntry))
  private val samplerCached = RegInit(false.B)
  private val samplerCachedSet = Reg(UInt(samplerIndexBits.W))
  private val samplerCachedRow = Reg(Vec(samplerWays, new SamplerEntry))
  private val s0_filterForward = Wire(Bool())
  private val s0_filterForwardRow = Wire(Vec(filterWays, new FilterEntry))
  private val s3_samplerForward = Wire(Bool())
  private val s3_samplerForwardRow = Wire(Vec(samplerWays, new SamplerEntry))

  // s0 accepts a load with a forwarded row or an accepted Filter read.
  private val s0_load = io.loadFromEngine.bits
  private val s0_filterSet = placementPC(s0_load.pc)(filterIndexBits - 1, 0)
  private val s0_filterEligible = s1_ready && !s0_filterRAW
  private val s0_valid = io.loadFromEngine.fire
  private val acceptedLoads = RegInit(0.U(sampleCountBits.W))
  private val nextAcceptedLoads = acceptedLoads + 1.U
  private val s0_epoch = nextAcceptedLoads(sampleCountBits - 1, epochIntervalBits)

  when(s0_valid) { acceptedLoads := nextAcceptedLoads }
  filterTable.io.r(io.loadFromEngine.valid && s0_filterEligible && !s0_filterForward, s0_filterSet)
  io.loadFromEngine.ready := s0_filterEligible && (s0_filterForward || filterTable.io.r.req.ready)

  // s1 compares the synchronous return. Save it if s2 cannot take the result.
  private val s1_nextValid = Wire(Bool())
  private val s1_valid = RegNext(s1_nextValid, false.B)
  private val s1_advance = s1_valid && s2_ready
  private val s1_load = RegEnable(s0_load, s0_valid)
  private val s1_filterSet = RegEnable(s0_filterSet, s0_valid)
  private val s1_epoch = RegEnable(s0_epoch, s0_valid)
  private val s1_filterReturn = RegNext(filterTable.io.r.req.fire, false.B)
  private val s1_filterForward = RegEnable(s0_filterForward, s0_valid)
  private val s1_filterForwardRow = RegEnable(s0_filterForwardRow, s0_valid && s0_filterForward)
  private val s1_filterSaved = RegEnable(filterTable.io.r.resp.data, s1_filterReturn && !s1_advance)
  private val s1_filterRow = Mux(s1_filterForward, s1_filterForwardRow,
    Mux(s1_filterReturn, filterTable.io.r.resp.data, s1_filterSaved))
  private val s1_filterTag = s1_load.pc(hashedPCBits - 1, filterIndexBits)
  private val s1_filterValidWays = filterValid(s1_filterSet)
  private val s1_filterHits = VecInit(s1_filterRow.zipWithIndex.map { case (entry, way) =>
    s1_filterValidWays(way) && entry.tagPC === s1_filterTag
  })
  private val s1_filterHit = s1_filterHits.asUInt.orR
  private val s1_filterEmpty = ~s1_filterValidWays
  private val s1_filterVictim = Mux(s1_filterEmpty.orR,
    PriorityEncoder(s1_filterEmpty), filterReplacement.way(s1_filterSet))
  private val s1_filterWay = Mux(s1_filterHit, OHToUInt(s1_filterHits), s1_filterVictim)
  private val s1_filterTableEntry = s1_filterRow(s1_filterWay)
  private val s1_count = Mux(s1_filterTableEntry.epoch === s1_epoch,
    s1_filterTableEntry.count, s1_filterTableEntry.count >> 1)
  private val s1_roles = Mux(s1_filterHit, s1_filterTableEntry.roles | s1_load.roles, s1_load.roles)
  private val s1_filterUpdate = Wire(new FilterEntry)
  private val s1_pair = Wire(chiselTypeOf(io.pairToRecorder.bits))

  s1_ready := !s1_valid || s1_advance
  s1_nextValid := s0_valid || (s1_valid && !s1_advance)
  s1_filterUpdate.tagPC := s1_filterTag
  s1_filterUpdate.last := s1_load.target
  s1_filterUpdate.count := Mux(s1_filterHit, s1_count + !s1_count.andR, 0.U)
  s1_filterUpdate.epoch := s1_epoch
  s1_filterUpdate.roles := s1_roles
  s1_pair.pc := s1_load.pc
  s1_pair.roles := s1_roles
  s1_pair.kind := s1_load.kind
  s1_pair.base := s1_filterTableEntry.last
  s1_pair.target := s1_load.target

  private val s1_updatedFilterRow = WireInit(s1_filterRow)
  s1_updatedFilterRow(s1_filterWay) := s1_filterUpdate
  private val s0_fromFilterCompare = s1_valid && s1_filterSet === s0_filterSet
  s0_filterForward := s0_fromFilterCompare || (filterCached && filterCachedSet === s0_filterSet)
  s0_filterForwardRow := Mux(s0_fromFilterCompare, s1_updatedFilterRow, filterCachedRow)
  // Logical updates are ordered at comparison. The following stage owns
  // the irrevocable SRAM write and the matching Sampler enqueue.
  when(s1_advance) {
    assert(PopCount(s1_filterHits) <= 1.U)
    filterCached := true.B
    filterCachedSet := s1_filterSet
    filterCachedRow := s1_updatedFilterRow
    filterValid(s1_filterSet) := filterValid(s1_filterSet) | UIntToOH(s1_filterWay, filterWays)
    filterReplacement.access(s1_filterSet, s1_filterWay)
  }

  // s2 writes the Filter and queues a hit together. A blocked enqueue
  // holds the whole stage, including its write, until it can commit once.
  private class SamplerRequest extends Bundle {
    val pair = new TPPair(lineBits, aliasBits)
    val count = UInt(countBits.W)
    val bypass = Bool()
  }
  private val samplerRequestQueue = Module(new Queue(new SamplerRequest, samplerRequestQueueDepth, pipe = true))
  private val s2_nextValid = Wire(Bool())
  private val s2_valid = RegNext(s2_nextValid, false.B)
  private val s2_filterSet = RegEnable(s1_filterSet, s1_advance)
  private val s2_filterWay = RegEnable(s1_filterWay, s1_advance)
  private val s2_filterHit = RegEnable(s1_filterHit, s1_advance)
  private val s2_filterUpdate = RegEnable(s1_filterUpdate, s1_advance)
  private val s2_pair = RegEnable(s1_pair, s1_advance)
  private val s2_count = RegEnable(s1_count, s1_advance)
  private val s2_bypass = RegEnable(s1_load.bypassSampler, s1_advance)
  private val s2_samplerEnq = samplerRequestQueue.io.enq

  filterTable.io.w(s2_valid && (!s2_filterHit || s2_samplerEnq.ready),
    s2_filterUpdate, s2_filterSet, UIntToOH(s2_filterWay, filterWays))
  private val s2_filterWrite = filterTable.io.w.req.fire
  s2_samplerEnq.valid := s2_valid && s2_filterHit && filterTable.io.w.req.ready
  s2_samplerEnq.bits.pair := s2_pair
  s2_samplerEnq.bits.count := s2_count
  s2_samplerEnq.bits.bypass := s2_bypass
  s2_ready := !s2_valid || s2_filterWrite
  s2_nextValid := s1_advance || (s2_valid && !s2_filterWrite)
  s0_filterRAW := ((s1_valid && s1_filterSet === s0_filterSet) ||
    (s2_valid && s2_filterSet === s0_filterSet)) && !s0_filterForward
  assert(s2_samplerEnq.fire === (s2_filterWrite && s2_filterHit))
  io.filterMissToEngine.valid := s2_filterWrite && !s2_filterHit
  io.filterMissToEngine.bits := s2_pair.pc

  // s3 starts a Sampler access only after the single port grants the read.
  // Bypasses share this FIFO so their output cannot overtake ordinary hits.
  private val s3_sample = samplerRequestQueue.io.deq
  private val s3_pair = s3_sample.bits.pair
  private val s3_count = s3_sample.bits.count
  private val s3_bypass = s3_sample.bits.bypass
  private val s3_samplerSet = s3_pair.base.line(samplerIndexBits - 1, 0)
  s3_ready := s4_ready && !s3_samplerRAW && (s3_samplerForward || samplerTable.io.r.req.ready)
  samplerTable.io.r(s3_sample.valid && s4_ready && !s3_bypass && !s3_samplerRAW && !s3_samplerForward, s3_samplerSet)
  s3_sample.ready := Mux(s3_bypass, s4_ready, s3_ready)
  private val s3_advance = s3_sample.fire
  io.bypassToEngine := s3_advance && s3_bypass

  // s4 compares the Sampler return. Forward the pair in-order, including
  // on a bypass, which carries no meaningful Sampler row or replacement way.
  private val s4_nextValid = Wire(Bool())
  private val s4_valid = RegNext(s4_nextValid, false.B)
  private val s4_advance = s4_valid && s5_ready
  private val s4_pair = RegEnable(s3_pair, s3_advance)
  private val s4_count = RegEnable(s3_count, s3_advance)
  private val s4_bypass = RegEnable(s3_bypass, s3_advance)
  private val s4_samplerSet = RegEnable(s3_samplerSet, s3_advance)
  private val s4_samplerReturn = RegNext(samplerTable.io.r.req.fire, false.B)
  private val s4_samplerForward = RegEnable(s3_samplerForward, s3_advance)
  private val s4_samplerForwardRow = RegEnable(s3_samplerForwardRow, s3_advance && s3_samplerForward && !s3_bypass)
  private val s4_samplerSaved = RegEnable(samplerTable.io.r.resp.data, s4_samplerReturn && !s4_advance)
  private val s4_samplerRow = Mux(s4_samplerForward, s4_samplerForwardRow,
    Mux(s4_samplerReturn, samplerTable.io.r.resp.data, s4_samplerSaved))
  private val s4_samplerTag = s4_pair.base.line(lineBits - 1, samplerIndexBits)
  private val s4_samplerValidWays = samplerValid(s4_samplerSet)
  private val s4_samplerHits = VecInit(s4_samplerRow.zipWithIndex.map { case (entry, way) =>
    s4_samplerValidWays(way) && entry.baseTag === s4_samplerTag
  })
  private val s4_samplerHit = s4_samplerHits.asUInt.orR
  private val s4_samplerEmpty = ~s4_samplerValidWays
  private val s4_samplerVictim = Mux(s4_samplerEmpty.orR,
    PriorityEncoder(s4_samplerEmpty), samplerReplacement.way(s4_samplerSet))
  private val s4_samplerWay = Mux(s4_samplerHit, OHToUInt(s4_samplerHits), s4_samplerVictim)
  private val s4_samplerTableEntry = s4_samplerRow(s4_samplerWay)
  private val s4_sameTarget = s4_samplerTableEntry.target.line === s4_pair.target.line
  private val s4_matchingPair = s4_samplerHit && s4_sameTarget && s4_samplerTableEntry.pc === s4_pair.pc
  private val s4_record = (s4_samplerHit && (s4_matchingPair || s4_samplerTableEntry.stability.orR)) ||
    s4_count >= recordThreshold.U
  private val s4_unchanged = s4_samplerTableEntry.stability.andR && s4_matchingPair &&
    s4_samplerTableEntry.roles === s4_pair.roles && s4_samplerTableEntry.target.alias === s4_pair.target.alias
  private val s4_samplerUpdate = Wire(new SamplerEntry)

  s4_ready := !s4_valid || s4_advance
  s4_nextValid := s3_advance || (s4_valid && !s4_advance)
  s4_samplerUpdate.baseTag := s4_samplerTag
  s4_samplerUpdate.pc := s4_pair.pc
  s4_samplerUpdate.target := s4_pair.target
  s4_samplerUpdate.roles := s4_pair.roles
  s4_samplerUpdate.stability := Mux(s4_samplerHit,
    Mux(s4_matchingPair, s4_samplerTableEntry.stability + !s4_samplerTableEntry.stability.andR,
      s4_samplerTableEntry.stability - (!s4_sameTarget && s4_samplerTableEntry.stability.orR)), 0.U)

  private val s4_samplerNeedsWrite = (!s4_samplerHit || s4_record) && !s4_unchanged
  private val s4_updatedSamplerRow = WireInit(s4_samplerRow)
  when(s4_samplerNeedsWrite) { s4_updatedSamplerRow(s4_samplerWay) := s4_samplerUpdate }
  private val s3_fromSamplerCompare = s4_valid && !s4_bypass && s4_samplerSet === s3_samplerSet
  s3_samplerForward := s3_fromSamplerCompare || (samplerCached && samplerCachedSet === s3_samplerSet)
  s3_samplerForwardRow := Mux(s3_fromSamplerCompare, s4_updatedSamplerRow, samplerCachedRow)
  when(s4_advance && !s4_bypass) {
    assert(PopCount(s4_samplerHits) <= 1.U)
    samplerCached := true.B
    samplerCachedSet := s4_samplerSet
    samplerCachedRow := s4_updatedSamplerRow
    when(s4_samplerNeedsWrite) {
      samplerValid(s4_samplerSet) := samplerValid(s4_samplerSet) | UIntToOH(s4_samplerWay, samplerWays)
    }
    samplerReplacement.access(s4_samplerSet, s4_samplerWay)
  }

  // s5 retires a discard or delivers a pair. The physical Sampler write
  // and reporting occur once here; logical row and PLRU updates occur in s4.
  private val s5_nextValid = Wire(Bool())
  private val s5_valid = RegNext(s5_nextValid, false.B)
  private val s5_pair = RegEnable(s4_pair, s4_advance)
  private val s5_emit = RegEnable(s4_bypass || s4_record, s4_advance)
  private val s5_bypass = RegEnable(s4_bypass, s4_advance)
  private val s5_samplerSet = RegEnable(s4_samplerSet, s4_advance)
  private val s5_samplerWay = RegEnable(s4_samplerWay, s4_advance)
  private val s5_samplerUpdate = RegEnable(s4_samplerUpdate, s4_advance && !s4_bypass)
  private val s5_samplerUnchanged = RegEnable(s4_unchanged, s4_advance)
  private val s5_samplerNeedsWrite = RegEnable(s4_samplerNeedsWrite, s4_advance)
  private val s5_retire = s5_valid && (!s5_emit || io.pairToRecorder.ready)
  private val s5_samplerTouch = s5_retire && !s5_bypass
  private val s5_samplerWrite = s5_samplerTouch && s5_samplerNeedsWrite

  s5_ready := !s5_valid || s5_retire
  s5_nextValid := s4_advance || (s5_valid && !s5_retire)
  s3_samplerRAW := ((s4_valid && !s4_bypass && s4_samplerSet === s3_samplerSet) ||
    (s5_valid && !s5_bypass && s5_samplerSet === s3_samplerSet)) && !s3_samplerForward

  samplerTable.io.w(s5_samplerWrite, s5_samplerUpdate, s5_samplerSet, UIntToOH(s5_samplerWay, samplerWays))
  when(s5_samplerWrite) {
    assert(samplerTable.io.w.req.ready)
  }

  io.pairToRecorder.valid := s5_valid && s5_emit
  io.pairToRecorder.bits := s5_pair
  io.samplerDiscardToEngine.valid := s5_retire && !s5_emit
  io.samplerDiscardToEngine.bits := s5_pair.pc
  io.unchangedToEngine := s5_samplerTouch && s5_samplerUnchanged
}
