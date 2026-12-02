package xiangshan.mem.prefetch

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility.PerfCounterOptionsKey
import utility.ReplacementPolicy
import utility.XORFold
import utility.XSPerfAccumulate
import utility.XSPerfLevel
import utility.XSPerfSeqAccumulate

/** Samples native L2 targets even while the issuing PC's deep prefetches are disabled. */
class StreamTargetProbe(pcBits: Int, regionHashBits: Int)(implicit p: Parameters) extends Module {
  val io = IO(new Bundle {
    val flush        = Input(Bool())
    val regionAlloc  = Input(Bool())
    val visit        = Flipped(Valid(UInt(regionHashBits.W)))
    val visitMiss    = Input(Bool())
    val inheritPc    = Input(UInt(pcBits.W))
    val allowInherit = Output(Bool())
    val issuePc      = Input(UInt(pcBits.W))
    val candidate    = Flipped(Valid(UInt(regionHashBits.W)))
    val allowDeep    = Output(Bool())
  })

  private val sets      = 8
  private val ways      = 4
  private val numProbes = 32
  private val epochBits = 11
  private val window    = 1536
  private val tagBits   = 10
  require(window + numProbes < (1 << epochBits))

  private class PcEntry extends Bundle {
    val valid    = Bool()
    val tag      = UInt(tagBits.W)
    val score    = UInt(4.W)
    val inflight = UInt(2.W)
  }
  private class Probe extends Bundle {
    val target = UInt(regionHashBits.W)
    val owner  = UInt(log2Ceil(sets * ways).W)
    val birth  = UInt(epochBits.W)
  }

  private val pcs    = RegInit(VecInit(Seq.fill(sets)(VecInit(Seq.fill(ways)(0.U.asTypeOf(new PcEntry))))))
  private val probes = Reg(Vec(numProbes, new Probe))
  private val live   = RegInit(VecInit(Seq.fill(numProbes)(false.B)))
  private val plru   = ReplacementPolicy.fromString("setplru", ways, sets)

  // Keep PC bit 1 so compressed load instructions can train independently.
  private def pcSet(pc: UInt): UInt = {
    val h = pc >> 1
    (h ^ (h >> 3) ^ (h >> 14))(2, 0)
  }
  private def pcTag(pc: UInt): UInt = XORFold(pc >> 4, tagBits)
  private def matches(entries: Vec[PcEntry], tag: UInt): UInt =
    VecInit(entries.map(e => e.valid && e.tag === tag)).asUInt
  private def allow(entries: Vec[PcEntry], hits: UInt): Bool =
    !(hits & VecInit(entries.map(_.score < 8.U)).asUInt).orR

  private val inheritSet = pcs(pcSet(io.inheritPc))
  io.allowInherit := allow(inheritSet, matches(inheritSet, pcTag(io.inheritPc)))
  private val set     = pcSet(io.issuePc)
  private val tag     = pcTag(io.issuePc)
  private val entries = pcs(set)
  private val hits    = matches(entries, tag)
  private val pcHit   = hits.orR
  io.allowDeep := allow(entries, hits)

  private val invalidWays = VecInit(entries.map(e => !e.valid)).asUInt
  private val victim      = Mux(invalidWays.orR, PriorityEncoder(invalidWays), plru.way(set))
  private val way         = Mux(pcHit, OHToUInt(hits), victim)
  private val owner       = Cat(set, way)

  private val epoch     = RegInit(0.U(epochBits.W))
  private val nextEpoch = epoch + io.regionAlloc
  epoch := nextEpoch
  private val random = RegInit(1.U(16.W))
  when(io.candidate.valid) {
    random := (random >> 1) ^ Mux(random(0), "hb400".U(16.W), 0.U)
  }

  private val expired = VecInit(probes.zip(live).map { case (p, valid) =>
    valid && (epoch - p.birth) >= window.U
  })
  private val visited = VecInit(probes.indices.map { i =>
    io.visit.valid && live(i) && !expired(i) && probes(i).target === io.visit.bits
  }).asUInt
  private val hit      = visited.orR
  private val retire   = hit || expired.asUInt.orR
  private val retiring = Mux(hit, OHToUInt(visited), PriorityEncoder(expired.asUInt))
  private val free     = ~live.asUInt
  private val vacant   = PriorityEncoder(free)
  // A target already visited on the admission edge cannot supply evidence of future reachability.
  private val visitingTarget = io.visit.valid && io.visit.bits === io.candidate.bits
  private val duplicate = visitingTarget ||
    probes.zip(live).map { case (p, valid) => valid && p.target === io.candidate.bits }.reduce(_ || _)
  private val sample  = io.candidate.valid && random(3, 0) === 0.U
  private val atLimit = pcHit && entries(way).inflight >= 2.U
  private val insert  = sample && !retire && !atLimit && !duplicate && free.orR

  // A pending expiry excludes all inserts. Each grant then removes a live probe,
  // so even a simultaneous batch drains before the 11-bit age can wrap.
  private val writeOwner = Mux(retire, probes(retiring).owner, owner)
  private val entry      = pcs(writeOwner(4, 2))(writeOwner(1, 0))
  private def liveFor(slot: UInt): Vec[Bool] = VecInit(probes.indices.map(i => live(i) && probes(i).owner === slot))
  private val victimProbes = liveFor(owner)
  when(io.flush) {
    live.foreach(_ := false.B)
    pcs.foreach(_.foreach(_.inflight := 0.U))
  }.elsewhen(retire) {
    live(retiring) := false.B
    assert(entry.valid && entry.inflight =/= 0.U)
    entry.inflight := entry.inflight - 1.U
    entry.score := Mux(
      hit,
      Mux(entry.score >= 13.U, 15.U, entry.score + 2.U),
      Mux(entry.score === 0.U, 0.U, entry.score - 1.U)
    )
  }.elsewhen(insert) {
    when(!pcHit) {
      // Cancel every old owner reference before the same set/way is reused.
      for (i <- probes.indices) {
        when(victimProbes(i))(live(i) := false.B)
      }
      entry.valid := true.B
      entry.tag   := tag
      entry.score := 9.U
    }
    entry.inflight := Mux(pcHit, entry.inflight + 1.U, 1.U)
    plru.access(set, way)
    live(vacant)          := true.B
    probes(vacant).target := io.candidate.bits
    probes(vacant).owner  := owner
    probes(vacant).birth  := nextEpoch
  }

  // These observers only elaborate in performance builds. Remember the decision at
  // admission: a different probe may change the owner's score before this one hits.
  private val perf = p(PerfCounterOptionsKey)
  if (perf.enablePerfPrint && perf.perfLevel <= XSPerfLevel.NORMAL) {
    val sampledWhileGated = Reg(Vec(numProbes, Bool()))
    val admitted          = !io.flush && insert
    val credited          = !io.flush && hit
    val debited           = !io.flush && retire && !hit
    when(admitted)(sampledWhileGated(vacant) := !io.allowDeep)
    val gatedHit = credited && sampledWhileGated(retiring)
    XSPerfAccumulate("stream_probe_sample", !io.flush && sample, XSPerfLevel.NORMAL)
    XSPerfSeqAccumulate(
      "stream_probe_sample",
      !io.flush && sample,
      Seq(
        ("busy", retire),
        ("limit", atLimit),
        ("duplicate", duplicate),
        ("full", !free.orR),
        ("insert", true.B)
      ),
      XSPerfLevel.NORMAL,
      withPriority = true
    )
    XSPerfAccumulate("stream_probe_hit", credited, XSPerfLevel.NORMAL)
    XSPerfAccumulate("stream_probe_timeout", debited, XSPerfLevel.NORMAL)
    XSPerfAccumulate(
      "stream_probe_cancel_replace",
      Mux(admitted && !pcHit, PopCount(victimProbes), 0.U),
      XSPerfLevel.NORMAL
    )
    XSPerfAccumulate("stream_probe_cancel_flush", Mux(io.flush, PopCount(live), 0.U), XSPerfLevel.NORMAL)
    XSPerfAccumulate("stream_probe_close", debited && entry.score === 8.U, XSPerfLevel.NORMAL)
    XSPerfAccumulate(
      "stream_probe_reopen",
      credited && (entry.score === 6.U || entry.score === 7.U),
      XSPerfLevel.NORMAL
    )
    XSPerfAccumulate("stream_probe_gated_insert", admitted && !io.allowDeep, XSPerfLevel.NORMAL)
    XSPerfAccumulate("stream_probe_gated_hit_miss", gatedHit && io.visitMiss, XSPerfLevel.NORMAL)
    XSPerfAccumulate("stream_probe_gated_hit_pfhit", gatedHit && !io.visitMiss, XSPerfLevel.NORMAL)
  }

  for (s <- 0 until sets; w <- 0 until ways) {
    val actual = PopCount(liveFor((s * ways + w).U))
    assert(
      pcs(s)(w).inflight === actual && (pcs(s)(w).valid || actual === 0.U),
      s"PC[$s][$w] inflight mismatch with live probes"
    )
  }
}
