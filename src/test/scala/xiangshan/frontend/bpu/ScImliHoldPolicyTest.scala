package xiangshan.frontend.bpu

import chisel3._
import chisel3.util._
import chisel3.simulator.EphemeralSimulator._
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import top.DefaultConfig
import utility.{LogUtilsOptions, LogUtilsOptionsKey, PerfCounterOptions, PerfCounterOptionsKey, XSPerfLevel}
import xiangshan.{DebugOptionsKey, XSCoreParamsKey, XSTileKey}
import xiangshan.frontend.bpu.history.commonhr.{CommonHR, CommonHRModule}

/** Test the production register and its recovery snapshots with real conditional-hit metadata. */
class ScImliHoldPolicyHarness(implicit p: Parameters) extends CommonHRModule {
  val io = IO(new Bundle {
    val capture = Input(Bool())
    val s1Fire = Input(Bool())
    val s1HasCond = Input(Bool())
    val s1BackwardTaken = Input(Bool())
    val s2Fire = Input(Bool())
    val s2Override = Input(Bool())
    val s3Fire = Input(Bool())
    val s3Override = Input(Bool())
    val taken = Input(Bool())
    val conditional = Input(Bool())
    val backward = Input(Bool())
    val condHit = Input(Bool())
    val condPosition = Input(UInt(CfiPositionWidth.W))
    val redirect = Input(Bool())
    val redirectBase = Input(UInt(ImliHistoryLength.W))
    val history = Output(UInt(ImliHistoryLength.W))
    val resolveHistory = Output(UInt(ImliHistoryLength.W))
  })
  private val history = Module(new CommonHR)
  history.io.stageCtrl := 0.U.asTypeOf(history.io.stageCtrl)
  history.io.stageCtrl.s0_fire := io.capture
  history.io.stageCtrl.s1_fire := io.s1Fire
  history.io.stageCtrl.s2_fire := io.s2Fire
  history.io.stageCtrl.s3_fire := io.s3Fire
  history.io.s1_imliTaken := io.s1BackwardTaken
  history.io.s1_imliHasCond.foreach(_ := io.s1HasCond)
  history.io.s0_startPc.get.addr := (0x1000 / 2).U
  history.io.s2Update := 0.U.asTypeOf(history.io.s2Update)
  history.io.s3Update := 0.U.asTypeOf(history.io.s3Update)
  history.io.s2Update.startPc.addr := (0x1000 / 2).U
  history.io.s3Update.startPc.addr := (0x1000 / 2).U
  history.io.s2Update.isOverride := io.s2Override
  history.io.s3Update.isOverride := io.s3Override
  // Slot0 is the selected branch at position4; slot1 can be an earlier/later conditional.
  history.io.s2Update.positions(0) := 4.U
  history.io.s2Update.positions(1) := io.condPosition
  history.io.s2Update.condHitMask(0) := io.conditional
  history.io.s2Update.condHitMask(1) := io.condHit
  history.io.s3Update.firstTakenBranchOH(0) := io.taken
  for (prediction <- Seq(history.io.s2Update.prediction, history.io.s3Update.prediction)) {
    prediction.taken := io.taken
    prediction.cfiPosition := 4.U
    prediction.attribute.branchType := Mux(io.conditional,
      BranchAttribute.BranchType.Conditional, BranchAttribute.BranchType.None)
    prediction.target.addr := Mux(io.backward, (0x0f00 / 2).U, (0x1200 / 2).U)
  }
  history.io.s2Update.targets(0).addr := Mux(io.backward, (0x0f00 / 2).U, (0x1200 / 2).U)
  history.io.redirect := 0.U.asTypeOf(history.io.redirect)
  history.io.redirect.valid := io.redirect
  history.io.redirect.meta.imli := io.redirectBase
  history.io.redirect.meta.hitMask(1) := io.condHit
  history.io.redirect.meta.position(1) := io.condPosition
  history.io.redirect.meta.attribute(1).branchType := BranchAttribute.BranchType.Conditional
  history.io.redirect.cfiPc.addr := (0x1008 / 2).U
  history.io.redirect.target.addr := Mux(io.backward, (0x1000 / 2).U, (0x1200 / 2).U)
  history.io.redirect.taken := io.taken
  history.io.redirect.attribute.branchType := Mux(io.conditional,
    BranchAttribute.BranchType.Conditional, BranchAttribute.BranchType.None)
  io.history := history.io.s0_imli
  io.resolveHistory := history.io.s3ResolveMeta.imli
}

class ScImliHoldPolicyTest extends AnyFlatSpec {
  private def parameters(hold: Boolean): Parameters = {
    val defaults = new DefaultConfig
    val core = defaults(XSTileKey).head
    defaults.alterPartial {
      case XSCoreParamsKey => core.copy(frontendParameters = core.frontendParameters.copy(
        bpuParameters = core.frontendParameters.bpuParameters.copy(
          commonHRParameters = core.frontendParameters.bpuParameters.commonHRParameters.copy(
            HoldImliWithoutConditional = hold
          )
        )
      ))
      case LogUtilsOptionsKey => LogUtilsOptions(enableDebug = false, enablePerf = false, fpgaPlatform = false)
      case PerfCounterOptionsKey => PerfCounterOptions(
        enablePerfPrint = false, enablePerfDB = false, perfLevel = XSPerfLevel.NORMAL, perfDBHartID = 0
      )
      case DebugOptionsKey => defaults(DebugOptionsKey).copy(EnablePerfDebug = false, EnableChiselDB = false)
    }
  }

  private def idle(dut: ScImliHoldPolicyHarness): Unit = {
    dut.io.capture.poke(false.B)
    dut.io.s1Fire.poke(false.B)
    dut.io.s1HasCond.poke(false.B)
    dut.io.s1BackwardTaken.poke(false.B)
    dut.io.s2Fire.poke(false.B)
    dut.io.s2Override.poke(false.B)
    dut.io.s3Fire.poke(false.B)
    dut.io.s3Override.poke(false.B)
    dut.io.taken.poke(false.B)
    dut.io.conditional.poke(false.B)
    dut.io.backward.poke(false.B)
    dut.io.condHit.poke(false.B)
    dut.io.condPosition.poke(2.U)
    dut.io.redirect.poke(false.B)
    dut.io.redirectBase.poke(0.U)
  }

  private def seed(dut: ScImliHoldPolicyHarness, value: Int = 8): Unit = {
    idle(dut)
    dut.reset.poke(true.B)
    dut.clock.step(4)
    dut.reset.poke(false.B)
    dut.io.redirect.poke(true.B)
    dut.io.redirectBase.poke((value - 1).U)
    dut.io.taken.poke(true.B)
    dut.io.conditional.poke(true.B)
    dut.io.backward.poke(true.B)
    dut.io.history.expect(value.U)
    dut.clock.step()
    idle(dut)
    dut.clock.step(2)
    dut.io.history.expect(value.U)
  }

  behavior of "SC no-conditional IMLI policy"

  for (hold <- Seq(false, true)) {
    it should s"handle S1 hold=$hold and retain prediction snapshots" in {
      implicit val p: Parameters = parameters(hold)
      simulate(new ScImliHoldPolicyHarness) { dut =>
        for ((hasCond, backwardTaken, expected) <- Seq(
          (false, false, if (hold) 8 else 0), (true, false, 0), (true, true, 9)
        )) {
          seed(dut)
          dut.clock.step(3)
          dut.io.history.expect(8.U)
          dut.io.capture.poke(true.B)
          dut.clock.step()
          idle(dut)
          dut.io.s1Fire.poke(true.B)
          dut.io.s1HasCond.poke(hasCond.B)
          dut.io.s1BackwardTaken.poke(backwardTaken.B)
          dut.io.history.expect(expected.U)
          dut.clock.step()
          idle(dut)
          dut.io.s2Fire.poke(true.B)
          dut.clock.step()
          idle(dut)
          dut.io.resolveHistory.expect(8.U)
          dut.io.history.expect(expected.U)
        }
        seed(dut, 255)
        dut.io.capture.poke(true.B)
        dut.clock.step()
        idle(dut)
        dut.io.s1Fire.poke(true.B)
        dut.io.s1HasCond.poke(true.B)
        dut.io.s1BackwardTaken.poke(true.B)
        dut.io.history.expect(255.U)
      }
    }
  }

  for (stage <- Seq(2, 3)) {
    it should s"recover S$stage's saved value and count only traversed conditionals" in {
      implicit val p: Parameters = parameters(true)
      simulate(new ScImliHoldPolicyHarness) { dut =>
        // Taken jumps with no earlier conditional hold; earlier not-taken
        // conditionals reset. A conditional after the taken jump is not traversed.
        for ((taken, conditional, backward, hit, position, expected) <- Seq(
          (false, false, false, false, 2, 8),
          (false, false, false, true, 2, 0),
          (true, false, false, false, 2, 8),
          (true, false, false, true, 2, 0),
          (true, false, false, true, 6, 8),
          (true, true, false, false, 2, 0),
          (true, true, true, false, 2, 9)
        )) {
          seed(dut)
          dut.io.capture.poke(true.B)
          dut.clock.step()
          idle(dut)
          dut.io.s1Fire.poke(true.B)
          dut.io.s1HasCond.poke(true.B)
          dut.io.s1BackwardTaken.poke(true.B)
          dut.clock.step() // Current speculative state9; saved block state8.
          idle(dut)
          dut.io.history.expect(9.U)
          dut.io.taken.poke(taken.B)
          dut.io.conditional.poke(conditional.B)
          dut.io.backward.poke(backward.B)
          dut.io.condHit.poke(hit.B)
          dut.io.condPosition.poke(position.U)
          dut.io.s2Fire.poke(true.B)
          if (stage == 3) {
            dut.clock.step()
            dut.io.s2Fire.poke(false.B)
            dut.io.s3Fire.poke(true.B)
            dut.io.s3Override.poke(true.B)
          } else {
            dut.io.s2Override.poke(true.B)
          }
          dut.io.history.expect(expected.U)
          dut.clock.step()
          idle(dut)
          dut.io.history.expect(expected.U)
        }
      }
    }
  }

  it should "restore redirect metadata and reset only for an executed conditional" in {
    implicit val p: Parameters = parameters(true)
    simulate(new ScImliHoldPolicyHarness) { dut =>
      for ((conditional, backward, hit, position, expected) <- Seq(
        (false, false, false, 2, 8), (false, false, true, 2, 0),
        (false, false, true, 6, 8), (true, false, false, 2, 0),
        (true, true, false, 2, 9)
      )) {
        seed(dut, 20)
        dut.io.redirectBase.poke(8.U)
        dut.io.redirect.poke(true.B)
        dut.io.taken.poke(true.B)
        dut.io.conditional.poke(conditional.B)
        dut.io.backward.poke(backward.B)
        dut.io.condHit.poke(hit.B)
        dut.io.condPosition.poke(position.U)
        dut.io.history.expect(expected.U)
        dut.clock.step()
        idle(dut)
        dut.clock.step(2)
        dut.io.history.expect(expected.U)
      }
    }
  }
}
