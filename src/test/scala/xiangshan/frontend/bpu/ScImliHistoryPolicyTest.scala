// Copyright (c) 2026 Beijing Institute of Open Source Chip (BOSC)
// Copyright (c) 2026 Institute of Computing Technology, Chinese Academy of Sciences
// SPDX-License-Identifier: MulanPSL-2.0

package xiangshan.frontend.bpu

import chisel3._
import chisel3.simulator.EphemeralSimulator._
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import top.DefaultConfig
import utility.LogUtilsOptions
import utility.LogUtilsOptionsKey
import utility.PerfCounterOptions
import utility.PerfCounterOptionsKey
import utility.XSPerfLevel
import xiangshan.DebugOptionsKey
import xiangshan.XSCoreParamsKey
import xiangshan.XSTileKey
import xiangshan.frontend.bpu.history.commonhr.CommonHR
import xiangshan.frontend.bpu.history.commonhr.CommonHRModule

/** Exercise the production history register and stage snapshots, without SC table models. */
class ScImliHistoryPolicyHarness(implicit p: Parameters) extends CommonHRModule {
  val io = IO(new Bundle {
    val seedValid = Input(Bool())
    val seedBase = Input(UInt(ImliHistoryLength.W))
    val capture = Input(Bool())
    val s1Fire = Input(Bool())
    val s1BackwardTaken = Input(Bool())
    val s2Fire = Input(Bool())
    val s2Override = Input(Bool())
    val s3Fire = Input(Bool())
    val s3Override = Input(Bool())
    val predictionImli = Output(UInt(ImliHistoryLength.W))
    val resolveImli = Output(UInt(ImliHistoryLength.W))
  })
  private val history = Module(new CommonHR)
  history.io.stageCtrl := 0.U.asTypeOf(history.io.stageCtrl)
  history.io.stageCtrl.s0_fire := io.capture
  history.io.stageCtrl.s1_fire := io.s1Fire
  history.io.stageCtrl.s2_fire := io.s2Fire
  history.io.stageCtrl.s3_fire := io.s3Fire
  history.io.s1_imliTaken := io.s1BackwardTaken
  history.io.s2Update := 0.U.asTypeOf(history.io.s2Update)
  history.io.s3Update := 0.U.asTypeOf(history.io.s3Update)
  history.io.s2Update.isOverride := io.s2Override
  history.io.s3Update.isOverride := io.s3Override
  history.io.s2Update.startPc.addr := (0x1000 / 2).U
  history.io.s3Update.startPc.addr := (0x1000 / 2).U
  history.io.s0_startPc.get.addr := (0x1000 / 2).U
  // Seed through the real redirect path, including its saved prediction metadata.
  history.io.redirect := 0.U.asTypeOf(history.io.redirect)
  history.io.redirect.valid := io.seedValid
  history.io.redirect.meta.imli := io.seedBase
  history.io.redirect.attribute.branchType := BranchAttribute.BranchType.Conditional
  history.io.redirect.taken := true.B
  history.io.redirect.cfiPc.addr := (0x1100 / 2).U
  history.io.redirect.target.addr := (0x1000 / 2).U
  io.predictionImli := history.io.s0_imli
  io.resolveImli := history.io.s3ResolveMeta.imli
}

class ScImliHistoryPolicyTest extends AnyFlatSpec {
  private val defaults = new DefaultConfig
  private implicit val params: Parameters = defaults.alterPartial {
    case XSCoreParamsKey => defaults(XSTileKey).head
    case LogUtilsOptionsKey => LogUtilsOptions(enableDebug = false, enablePerf = false, fpgaPlatform = false)
    case PerfCounterOptionsKey => PerfCounterOptions(
      enablePerfPrint = false, enablePerfDB = false, perfLevel = XSPerfLevel.NORMAL, perfDBHartID = 0
    )
    case DebugOptionsKey => defaults(DebugOptionsKey).copy(EnablePerfDebug = false, EnableChiselDB = false)
  }

  behavior of "SC production IMLI history policy"

  it should "separate idle cycles from S1 reset and preserve the prediction snapshot" in {
    simulate(new ScImliHistoryPolicyHarness) { dut =>
      def idle(): Unit = {
        dut.io.seedValid.poke(false.B)
        dut.io.seedBase.poke(0.U)
        dut.io.capture.poke(false.B)
        dut.io.s1Fire.poke(false.B)
        dut.io.s1BackwardTaken.poke(false.B)
        dut.io.s2Fire.poke(false.B)
        dut.io.s2Override.poke(false.B)
        dut.io.s3Fire.poke(false.B)
        dut.io.s3Override.poke(false.B)
      }
      def seed(base: Int, expected: Int): Unit = {
        idle()
        dut.io.seedBase.poke(base.U)
        dut.io.seedValid.poke(true.B)
        dut.io.predictionImli.expect(expected.U)
        dut.clock.step()
        idle()
        dut.clock.step(2) // Complete redirect recovery before a new prediction.
        dut.io.predictionImli.expect(expected.U)
      }
      idle()
      dut.reset.poke(true.B)
      dut.clock.step(4)
      dut.reset.poke(false.B)
      seed(7, 8)
      dut.clock.step(3)
      dut.io.predictionImli.expect(8.U) // No prediction event: retain history.
      dut.io.capture.poke(true.B)
      dut.clock.step()
      idle()
      dut.io.s1Fire.poke(true.B)
      // The interface has no hasConditional bit. A no-conditional prediction
      // and a conditional-not-taken prediction both drive this same false bit.
      dut.io.predictionImli.expect(0.U)
      dut.clock.step()
      idle()
      dut.io.s2Fire.poke(true.B)
      dut.clock.step()
      idle()
      dut.io.resolveImli.expect(8.U) // Training metadata still describes prediction time.
      dut.io.predictionImli.expect(0.U)

      seed(7, 8)
      dut.io.capture.poke(true.B)
      dut.clock.step()
      idle()
      dut.io.s1Fire.poke(true.B)
      dut.io.s1BackwardTaken.poke(true.B)
      dut.io.predictionImli.expect(9.U)
      dut.clock.step()
      idle()
      dut.io.predictionImli.expect(9.U)

      seed(255, 255)
      dut.io.capture.poke(true.B)
      dut.clock.step()
      idle()
      dut.io.s1Fire.poke(true.B)
      dut.io.s1BackwardTaken.poke(true.B)
      dut.io.predictionImli.expect(255.U)
      dut.clock.step()
      idle()
      dut.io.predictionImli.expect(255.U)
    }
  }

  for (stage <- Seq(2, 3)) {
    it should s"reset a non-backward conditional-free override at S$stage" in {
      simulate(new ScImliHistoryPolicyHarness) { dut =>
        dut.io.seedValid.poke(false.B)
        dut.io.seedBase.poke(7.U)
        dut.io.capture.poke(false.B)
        dut.io.s1Fire.poke(false.B)
        dut.io.s1BackwardTaken.poke(false.B)
        dut.io.s2Fire.poke(false.B)
        dut.io.s2Override.poke(false.B)
        dut.io.s3Fire.poke(false.B)
        dut.io.s3Override.poke(false.B)
        dut.reset.poke(true.B)
        dut.clock.step(4)
        dut.reset.poke(false.B)
        dut.io.seedValid.poke(true.B)
        dut.clock.step()
        dut.io.seedValid.poke(false.B)
        dut.clock.step(2)
        dut.io.capture.poke(true.B)
        dut.clock.step()
        dut.io.capture.poke(false.B)
        // Advance only the saved history snapshots; no speculative S1 event.
        dut.io.s1Fire.poke(true.B)
        dut.io.s1BackwardTaken.poke(true.B)
        dut.clock.step()
        dut.io.s1Fire.poke(false.B)
        if (stage == 3) {
          dut.io.s2Fire.poke(true.B)
          dut.clock.step()
          dut.io.s2Fire.poke(false.B)
        }
        if (stage == 2) {
          dut.io.s2Fire.poke(true.B)
          dut.io.s2Override.poke(true.B)
        } else {
          dut.io.s3Fire.poke(true.B)
          dut.io.s3Override.poke(true.B)
        }
        dut.io.predictionImli.expect(0.U)
        dut.clock.step()
        dut.io.s2Override.poke(false.B)
        dut.io.s3Override.poke(false.B)
        dut.io.s2Fire.poke(false.B)
        dut.io.s3Fire.poke(false.B)
        dut.io.predictionImli.expect(0.U)
      }
    }
  }
}
