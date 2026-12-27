package xiangshan.mem.prefetch

import chisel3._
import chisel3.util._

private[prefetch] class HintChooseRequest extends Bundle {
  val row = UInt(6.W)
  val lane = Bool()
}

private[prefetch] class HintDecision(generationBits: Int = 15) extends Bundle {
  val allowed = Bool()
  val tier = UInt(2.W)
  val probe = Bool()
  val portRejected = Bool()
  val generation = UInt(generationBits.W)
}

private[prefetch] class HintSettleRequest(generationBits: Int = 15) extends Bundle {
  val row = UInt(6.W)
  val lane = Bool()
  val generation = UInt(generationBits.W)
  val reward = SInt(3.W)
}

private[prefetch] class HintSettleResult(settleSlots: Int) extends Bundle {
  private val countBits = log2Ceil(settleSlots + 1)
  val written = UInt(countBits.W)
  val stale = UInt(countBits.W)
  val portRejected = UInt(countBits.W)
  val saturated = UInt(countBits.W)
}

/** Independent 64-row cooperative Hint table. Field, Edge and Shortcut keep
  * their shared eight-entry controls, so Hint state cannot be displaced by a
  * shared-table collision. A single write port arbitrates feedback ahead of
  * probe advances; a rejected probe does not increment.
  */
private[prefetch] class HintControl(
  generationBits: Int = 15,
  settleSlots: Int = 16
) extends Module {
  require(generationBits > 0)
  require(settleSlots > 0)
  private val rows = 64
  private class Row extends Bundle {
    val generation = UInt(generationBits.W)
    val score = Vec(2, SInt(3.W))
    val probe = Vec(2, UInt(4.W))
  }

  val io = IO(new Bundle {
    val clear = Input(Bool())
    val invalidate = Flipped(Valid(UInt(6.W)))
    val choose0 = Flipped(Valid(new HintChooseRequest))
    val choose1 = Flipped(Valid(new HintChooseRequest))
    val settle = Flipped(Vec(settleSlots, Valid(new HintSettleRequest(generationBits))))
    val decision0 = Valid(new HintDecision(generationBits))
    val decision1 = Valid(new HintDecision(generationBits))
    val settleResult = Valid(new HintSettleResult(settleSlots))
  })

  private val state = RegInit(0.U.asTypeOf(Vec(rows, new Row)))
  // `clear` is a level from the cooperation wrapper while disabled.  Advance
  // row generations only on its first cycle so a long disable does not wrap
  // generations while no decisions can be made.
  private val clearPrev = RegInit(false.B)
  clearPrev := io.clear
  private val clearEvent = io.clear && !clearPrev

  private def tierOf(row: UInt): UInt = {
    val score0 = state(row).score(0)
    val score1 = state(row).score(1)
    Mux(score0 < (-1).S, 0.U, Mux(score1 >= 2.S, 2.U, 1.U))
  }

  // Several owners can finish in the same cycle. The table has one write
  // port, so stale references are counted separately and the first live
  // request wins the port; every other live request is a real port rejection.
  private val settleRowGone = VecInit(io.settle.map { request =>
    io.clear || (io.invalidate.valid && io.invalidate.bits === request.bits.row)
  })
  private val settleRefValid = VecInit(io.settle.zip(settleRowGone).map { case (request, gone) =>
    request.valid && !gone && state(request.bits.row).generation === request.bits.generation
  })
  private val settleStaleMask = VecInit(io.settle.zip(settleRefValid).map { case (request, valid) =>
    request.valid && !valid
  })
  private val settleAny = settleRefValid.asUInt.orR
  private val settleClaimOH = PriorityEncoderOH(settleRefValid.asUInt)
  private val settleChosen = Wire(new HintSettleRequest(generationBits))
  settleChosen := 0.U.asTypeOf(settleChosen)
  for (i <- 0 until settleSlots) {
    when(settleClaimOH(i)) { settleChosen := io.settle(i).bits }
  }
  private val settleClaimsPort = settleAny

  private val valid0 = io.choose0.valid && !io.clear &&
    !(io.invalidate.valid && io.invalidate.bits === io.choose0.bits.row)
  private val valid1 = io.choose1.valid && !io.clear &&
    !(io.invalidate.valid && io.invalidate.bits === io.choose1.bits.row)
  private val tier0 = tierOf(io.choose0.bits.row)
  private val tier1 = tierOf(io.choose1.bits.row)
  private val direct0 = tier0 > io.choose0.bits.lane
  private val direct1 = tier1 > io.choose1.bits.lane
  private val needPort0 = valid0 && !direct0
  private val needPort1 = valid1 && !direct1
  private val claim0 = needPort0 && !settleClaimsPort
  private val claim1 = needPort1 && !settleClaimsPort && !claim0
  private val probeNext0 = state(io.choose0.bits.row).probe(io.choose0.bits.lane) + 1.U
  private val probeNext1 = state(io.choose1.bits.row).probe(io.choose1.bits.lane) + 1.U
  private val probeWrap0 = probeNext0 === 0.U
  private val probeWrap1 = probeNext1 === 0.U

  io.decision0.valid := io.choose0.valid
  io.decision0.bits.allowed := valid0 && (direct0 || (claim0 && probeWrap0))
  io.decision0.bits.tier := tier0
  io.decision0.bits.probe := claim0 && probeWrap0
  io.decision0.bits.portRejected := needPort0 && !claim0
  io.decision0.bits.generation := state(io.choose0.bits.row).generation

  io.decision1.valid := io.choose1.valid
  io.decision1.bits.allowed := valid1 && (direct1 || (claim1 && probeWrap1))
  io.decision1.bits.tier := tier1
  io.decision1.bits.probe := claim1 && probeWrap1
  io.decision1.bits.portRejected := needPort1 && !claim1
  io.decision1.bits.generation := state(io.choose1.bits.row).generation

  private val settleScore = state(settleChosen.row).score(settleChosen.lane)
  private val requested = settleScore.pad(4) + settleChosen.reward.pad(4)
  private val clamped = Mux(requested < (-4).S, (-4).S,
    Mux(requested > 3.S, 3.S, requested))
  private val settleCountBits = log2Ceil(settleSlots + 1)
  private val settleValidCount = PopCount(settleRefValid)
  io.settleResult.valid := io.settle.map(_.valid).reduce(_ || _)
  io.settleResult.bits.written := settleAny.asUInt
  io.settleResult.bits.stale := PopCount(settleStaleMask)
  io.settleResult.bits.portRejected := settleValidCount - settleAny.asUInt
  io.settleResult.bits.saturated := Mux(settleAny && requested =/= clamped,
    1.U(settleCountBits.W), 0.U)

  for (i <- 0 until rows) {
    val rowInvalid = io.invalidate.valid && io.invalidate.bits === i.U
    val settleHere = settleAny && settleChosen.row === i.U
    val choose0Here = claim0 && io.choose0.bits.row === i.U
    val choose1Here = claim1 && io.choose1.bits.row === i.U
    when(io.clear) {
      when(clearEvent) {
        val reset = WireDefault(0.U.asTypeOf(new Row))
        reset.generation := state(i).generation + 1.U
        state(i) := reset
      }
    }.elsewhen(rowInvalid) {
      val reset = WireDefault(0.U.asTypeOf(new Row))
      reset.generation := state(i).generation + 1.U
      state(i) := reset
    }.otherwise {
      when(settleHere) {
        state(i).score(settleChosen.lane) := clamped(2, 0).asSInt
      }
      for (lane <- 0 until 2) {
        when((choose0Here && io.choose0.bits.lane === lane.U) ||
          (choose1Here && io.choose1.bits.lane === lane.U)) {
          state(i).probe(lane) := state(i).probe(lane) + 1.U
        }
      }
    }
  }
}
