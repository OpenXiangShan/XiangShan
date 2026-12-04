/***************************************************************************************
 * Copyright (c) 2026 Beijing Institute of Open Source Chip
 * XiangShan is licensed under Mulan PSL v2.
 * http://license.coscl.org.cn/MulanPSL2
 * THIS SOFTWARE IS PROVIDED ON AN "AS IS" BASIS, WITHOUT WARRANTIES OF ANY KIND.
 ***************************************************************************************/
package xiangshan.mem.prefetch

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility.XORFold
import utility.XSPerfAccumulate

class SingleHistorySource(vaBits: Int) extends Bundle {
  val pc     = UInt(vaBits.W)
  val region = UInt(15.W)
}

class SingleHistoryCandidate(vaBits: Int) extends SingleHistorySource(vaBits) {
  val decreasing = Bool()
  val targets    = Vec(2, UInt(15.W))
  val bitmaps    = Vec(2, UInt(16.W))
}

class SingleHistoryEntry extends Bundle {
  val valid           = Bool()
  val tag             = UInt(14.W)
  val length          = UInt(10.W)
  val shrinkLength    = UInt(10.W)
  val confidence      = UInt(2.W)
  val confirmations   = UInt(2.W)
  val overruns        = UInt(2.W)
  val open            = Bool()
  val clean           = Bool()
  val streamDirection = UInt(2.W)  // 0 unknown, 1 forward, 2 backward
  val head            = UInt(15.W)
  val span            = UInt(10.W) // inclusive Region count; all ones means unbounded
}

/** S0 observes all accepted accesses of resident PCs. Only a native S2 candidate
  * can admit a PC. Both lookups read pre-edge state; allocation follows the S0 PLRU touch.
  */
class StreamSingleHistory(vaBits: Int)(implicit p: Parameters) extends Module {
  val io = IO(new Bundle {
    val train     = Flipped(Valid(new SingleHistorySource(vaBits)))
    val candidate = Flipped(Valid(new SingleHistoryCandidate(vaBits)))
    val flush     = Input(Bool())
    val allow     = Output(Vec(2, Bool()))
    val inspect   = Output(new SingleHistoryEntry) // candidate lookup, for verification
    val hit       = Output(Bool())
    val earlyOwner = Valid(UInt(6.W))
    val allocatedOwner = Valid(UInt(6.W))
  })
  private val table = RegInit(VecInit(Seq.fill(64)(0.U.asTypeOf(new SingleHistoryEntry))))
  private val plru  = RegInit(VecInit(Seq.fill(16)(0.U(3.W))))
  require(table.getWidth + plru.getWidth == 566 * 8)

  private def pcSet(pc: UInt): UInt = ((pc >> 1) ^ (pc >> 5) ^ (pc >> 16))(3, 0)
  private def pcTag(pc: UInt): UInt = XORFold(pc(vaBits - 1, 5), 14)
  private def matches(set: UInt, tag: UInt): UInt = VecInit((0 until 4).map { w =>
    val e = table(Cat(set, w.U(2.W)))
    e.valid && e.tag === tag
  }).asUInt
  private def touch(tree: UInt, way: UInt): UInt =
    Cat(!way(1), Mux(way(1), !way(0), tree(1)), Mux(way(1), tree(0), !way(0)))

  private val train  = io.train.bits
  private val cand   = io.candidate.bits
  private val tSet   = pcSet(train.pc)
  private val tHits  = matches(tSet, pcTag(train.pc))
  private val tWay   = OHToUInt(tHits)
  private val tIndex = Cat(tSet, tWay)
  private val old    = table(tIndex)
  private val update = !io.flush && io.train.valid && tHits.orR
  private val cSet   = pcSet(cand.pc)
  private val cTag   = pcTag(cand.pc)
  private val cHits  = matches(cSet, cTag)
  private val live   = table(Cat(cSet, OHToUInt(cHits)))
  private val issue  = io.candidate.valid
  private val admit  = issue && !io.flush && !cHits.orR
  private val free   = VecInit((0 until 4).map(w => !table(Cat(cSet, w.U(2.W))).valid)).asUInt
  private val tTree  = touch(plru(tSet), tWay)
  private val cTree  = Mux(update && tSet === cSet, tTree, plru(cSet))
  private val victim = Cat(cTree(2), Mux(cTree(2), cTree(1), cTree(0)))
  private val cWay   = Mux(free.orR, PriorityEncoder(free), victim)

  private val gap          = (train.region - old.head).asSInt
  private val unknown      = old.streamDirection === 0.U
  private val down         = Mux(unknown, gap < 0.S, old.streamDirection === 2.U)
  private val step         = Mux(down, -gap, gap)
  private val forward      = step === 1.S || step === 2.S
  private val inside       = forward || gap === 0.S || (!unknown && step === -1.S && old.span >= 3.U)
  private val close        = update && old.open && !inside
  private val complete     = close && old.clean && old.span >= 2.U
  private val advance      = update && old.open && forward
  private val sum          = old.span +& Mux(step === 2.S, 2.U, 1.U)
  private val inf          = 1023.U(10.W)
  private val span         = Mux(sum >= inf, inf, sum(9, 0))
  private val expand       = advance && old.confidence.orR && span > (old.length +& 1.U)
  private val stableLength = old.span <= (old.length +& 1.U)
  private val nearPrevious = old.span <= (old.shrinkLength +& 1.U) && old.shrinkLength <= (old.span +& 1.U)
  private val confirm      = old.confirmations.orR && nearPrevious
  private val shrinkLength = Mux(confirm && old.shrinkLength > old.span, old.shrinkLength, old.span)
  private val commitShrink = confirm && old.confirmations === Mux(old.overruns.orR, 3.U, 1.U)
  private val rejectShrink = old.overruns === 2.U && old.span < 64.U
  private val nextOverruns = Mux(old.overruns < 2.U, old.overruns + 1.U, old.overruns)
  private val next         = WireDefault(old)

  when(!old.open || !inside) {
    next.head            := train.region
    next.span            := 1.U
    next.streamDirection := 0.U
    next.open            := true.B
    next.clean           := true.B
  }.elsewhen(forward) {
    next.head            := train.region
    next.span            := span
    next.streamDirection := Mux(down, 2.U, 1.U)
    when(expand) {
      next.confidence    := 0.U
      next.overruns      := nextOverruns
      next.confirmations := 0.U
      next.length        := span
    }.elsewhen(span === inf || (!old.confidence.orR && old.length.orR && span > old.length)) {
      next.length := span
    }
  }

  when(complete) {
    when(!old.length.orR || !stableLength) {
      next.length                                              := old.span
      next.confidence                                          := 1.U
      next.confirmations                                       := 0.U
      when(old.length.orR && old.confidence.orR)(next.overruns := nextOverruns)
    }.elsewhen(old.span >= old.length) {
      next.length        := old.span
      next.confidence    := Mux(old.confidence.andR, old.confidence, old.confidence + 1.U)
      next.confirmations := 0.U
    }.otherwise {
      when(!old.confidence.orR)(next.confidence := 1.U)
      when(rejectShrink) {
        next.confirmations := 0.U
      }.otherwise {
        next.shrinkLength  := shrinkLength
        next.confirmations := Mux(confirm, old.confirmations + 1.U, 1.U)
        when(commitShrink) {
          next.length        := shrinkLength
          next.confidence    := 1.U
          next.confirmations := 0.U
        }
      }
    }
  }

  // The current training access can close or extend a segment. Expose its updated
  // frontier, and invalidate an S0 owner if S2 reassigns that slot on the same edge.
  io.allocatedOwner.valid := admit
  io.allocatedOwner.bits := Cat(cSet, cWay)
  io.earlyOwner.bits := tIndex
  io.earlyOwner.valid := update && !(admit && Cat(cSet, cWay) === tIndex) &&
    next.confidence.orR && (next.length === inf || next.length >= (next.span +& 5.U))

  when(update) {
    table(tIndex) := next
    plru(tSet)    := tTree
  }
  when(admit) {
    val fresh = WireDefault(0.U.asTypeOf(new SingleHistoryEntry))
    fresh.valid := true.B
    fresh.tag   := cTag
    fresh.head  := cand.region
    fresh.span  := 1.U
    fresh.open  := true.B
    // The first observed region can be in the middle of a segment.
    table(Cat(cSet, cWay)) := fresh
    plru(cSet)             := touch(cTree, cWay)
  }
  when(io.flush) {
    table.foreach { e => e.open := false.B; e.clean := false.B }
  }

  private val offset = live.span - 1.U
  private val start  = Mux(live.streamDirection === 2.U, live.head + offset, live.head - offset)
  private val applyHistory = !io.flush && cHits.orR && live.open && live.confidence.orR &&
    live.length =/= inf && live.span =/= inf
  io.hit     := cHits.orR
  io.inspect := live
  for (i <- 0 until 2) {
    val target = cand.targets(i)
    val dist   = Mux(cand.decreasing, start - target, target - start).asSInt
    io.allow(i) := !applyHistory || (dist >= 0.S && dist.asUInt < live.length)
    val blocked = issue && !io.allow(i)
    val prefix  = s"history_l${i + 2}_"
    XSPerfAccumulate(prefix + "candidate_groups", issue)
    XSPerfAccumulate(prefix + "candidate_blocks", Mux(issue, PopCount(cand.bitmaps(i)), 0.U))
    XSPerfAccumulate(prefix + "blocked_groups", blocked)
    XSPerfAccumulate(prefix + "allowed_blocks", Mux(issue && io.allow(i), PopCount(cand.bitmaps(i)), 0.U))
    XSPerfAccumulate(prefix + "blocked_blocks", Mux(blocked, PopCount(cand.bitmaps(i)), 0.U))
    XSPerfAccumulate(
      prefix + "paused_groups",
      issue && cHits.orR && live.open && !live.confidence.orR && live.length.orR
    )
  }
  XSPerfAccumulate("history_train", io.train.valid && !io.flush)
  XSPerfAccumulate("history_seed", complete && !old.length.orR)
  XSPerfAccumulate("history_allocate", admit)
  XSPerfAccumulate("history_capacity_censor", admit && !free.orR)
  XSPerfAccumulate("history_same_set_update_alloc", update && admit && tSet === cSet)
  XSPerfAccumulate("history_complete", complete)
  XSPerfAccumulate("history_split", close)
  XSPerfAccumulate("history_live_expand", expand)
  XSPerfAccumulate("history_inf_entry", advance && span === inf && old.span =/= inf)
  XSPerfAccumulate("history_resume", complete && !old.confidence.orR && old.length.orR)
  XSPerfAccumulate("history_short_commit", complete && old.span < old.length && !rejectShrink && commitShrink)
}
