package xiangshan.mem.prefetch

import chisel3._
import chisel3.util._

/** One independent instance per source. Sampling is indexed by eligible
  * opportunities, never by waiting cycles or attempts to service a job.
  */
private[prefetch] object L2HintBudget {
  val tierBits = 2
  private val blockBits = 5
  private val phaseStride = 7

  private def sample(opportunity: Bool): Bool = {
    val index = RegInit(0.U(blockBits.W))
    val phase = RegInit(((1 << blockBits) - 1).U(blockBits.W))
    when(opportunity) {
      index := index + 1.U
      when(index.andR) { phase := phase + phaseStride.U }
    }
    index === phase
  }

  def tail(tier: UInt, opportunity: Bool): UInt = {
    val allow = sample(opportunity && tier === 0.U)
    VecInit(allow.asUInt, 2.U, 4.U, 8.U)(tier)
  }

  // Count is the prefix to inspect, including the sampled field. Earlier
  // fields seed deduplication only and do not enter the translation path.
  def scan(tier: UInt, opportunity: Bool, available: UInt): (UInt, Bool) = {
    val low = tier === 0.U
    val allow = sample(opportunity && low)
    val cursor = RegInit(0.U(2.W))
    when(opportunity && low && allow) { cursor := cursor + 1.U }
    val offset = MuxLookup(available, cursor)(Seq(
      1.U -> 0.U, 2.U -> cursor(0).asUInt, 3.U -> Mux(cursor === 3.U, 0.U, cursor)))
    val limit = VecInit(0.U, 1.U, 2.U, 4.U)(tier)
    val count = Mux(low, Mux(allow, offset +& 1.U, 0.U), Mux(available < limit, available, limit))
    (count, low)
  }
}
