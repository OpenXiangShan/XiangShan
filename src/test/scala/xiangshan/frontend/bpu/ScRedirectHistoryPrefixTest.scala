// Copyright (c) 2026 Beijing Institute of Open Source Chip (BOSC)
// SPDX-License-Identifier: MulanPSL-2.0

package xiangshan.frontend.bpu

import chisel3._
import chisel3.simulator.EphemeralSimulator._
import chisel3.util.Valid
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import top.{DefaultConfig, ScImliHoldTraceConfig, ScRedirectHistoryTraceConfig, ScStateTraceConfig, ScTrainingBoundaryTraceConfig}
import utility.{LogUtilsOptions, LogUtilsOptionsKey, PerfCounterOptions, PerfCounterOptionsKey, XSPerfLevel}
import xiangshan.{DebugOptionsKey, XSCoreParamsKey, XSTileKey}
import xiangshan.frontend.bpu.history.commonhr.{CommonHR, CommonHRModule, CommonHRRecoveryTrace}

/** Drive canonical conditional-hit metadata through the real redirect recovery. */
class ScRedirectHistoryPrefixHarness(implicit p: Parameters) extends CommonHRModule {
  val io = IO(new Bundle {
    val redirect = Input(Bool())
    val taken = Input(Bool())
    val conditional = Input(Bool())
    val backward = Input(Bool())
    val position = Input(UInt((CfiPositionWidth + 1).W))
    val metadataStart = Input(UInt(VAddrBits.W))
    val backendStart = Input(UInt(VAddrBits.W))
    val hitMask = Input(Vec(NumBtbResultEntries, Bool()))
    val positions = Input(Vec(NumBtbResultEntries, UInt(CfiPositionWidth.W)))
    val globalBase = Input(UInt(GhrHistoryLength.W))
    val backwardBase = Input(UInt(BWHistoryLength.W))
    val globalRecovered = Output(UInt(GhrHistoryLength.W))
    val backwardRecovered = Output(UInt(BWHistoryLength.W))
    val recovery = Output(Valid(new CommonHRRecoveryTrace))
  })
  private val history = Module(new CommonHR)
  history.io.stageCtrl := 0.U.asTypeOf(history.io.stageCtrl)
  history.io.s1_imliTaken := false.B
  history.io.s1_imliHasCond.foreach(_ := false.B)
  history.io.s2Update := 0.U.asTypeOf(history.io.s2Update)
  history.io.s3Update := 0.U.asTypeOf(history.io.s3Update)
  history.io.s0_startPc.get.addr := (0x2000 / 2).U
  history.io.redirect := 0.U.asTypeOf(history.io.redirect)
  history.io.redirect.valid := io.redirect
  history.io.redirect.taken := io.taken
  history.io.redirect.attribute.branchType := Mux(io.conditional,
    BranchAttribute.BranchType.Conditional, BranchAttribute.BranchType.None)
  history.io.redirect.cfiPc.addr := (0x1000 / 2).U + io.position
  history.io.redirect.target.addr := Mux(io.backward, (0x1000 / 2).U, (0x1200 / 2).U)
  history.io.redirect.meta.ghr := io.globalBase
  history.io.redirect.meta.bw := io.backwardBase
  history.io.redirect.meta.predictionStartPc.foreach(_.addr := io.metadataStart >> instOffsetBits)
  history.io.redirect.meta.hitMask := io.hitMask
  history.io.redirect.meta.position := io.positions
  history.io.redirect.meta.attribute.foreach(_.branchType := BranchAttribute.BranchType.Conditional)
  history.io.redirect.debug_scIdentity.foreach { identity =>
    identity.predictionId := 12345.U
    identity.startPc := io.backendStart
    identity.rootPc := 0x1000.U + (io.position << 1)
    identity.fromIfu := 0.U
    identity.isRvc := 1.U
  }
  io.globalRecovered := history.io.s0_commonHR.ghr
  io.backwardRecovered := history.io.s0_commonHR.bw
  io.recovery := history.io.recoveryTrace.get
}

class ScRedirectHistoryPrefixTest extends AnyFlatSpec {
  private val defaults = new DefaultConfig
  private def parameters(recover: Boolean): Parameters = defaults.alterPartial {
    case XSCoreParamsKey =>
      val core = defaults(XSTileKey).head
      core.copy(frontendParameters = core.frontendParameters.copy(
        bpuParameters = core.frontendParameters.bpuParameters.copy(
          commonHRParameters = core.frontendParameters.bpuParameters.commonHRParameters.copy(
            RecoverRedirectConditionalPrefix = recover),
          scParameters = core.frontendParameters.bpuParameters.scParameters.copy(EnableScTrace = true)
        )))
    case LogUtilsOptionsKey => LogUtilsOptions(enableDebug = false, enablePerf = false, fpgaPlatform = false)
    case PerfCounterOptionsKey => PerfCounterOptions(
      enablePerfPrint = false, enablePerfDB = false, perfLevel = XSPerfLevel.NORMAL, perfDBHartID = 0)
    case DebugOptionsKey => defaults(DebugOptionsKey).copy(EnablePerfDebug = false, EnableChiselDB = false)
  }

  behavior of "SC global/backward history recovery at an accepted redirect"

  it should "default off and isolate the new recovery configuration" in {
    for (config <- Seq(defaults, new ScStateTraceConfig, new ScTrainingBoundaryTraceConfig, new ScImliHoldTraceConfig)) {
      assert(!config(XSTileKey).head.frontendParameters.bpuParameters.commonHRParameters.RecoverRedirectConditionalPrefix)
    }
    val isolated = new ScRedirectHistoryTraceConfig
    val bpu = isolated(XSTileKey).head.frontendParameters.bpuParameters
    assert(bpu.commonHRParameters.RecoverRedirectConditionalPrefix)
    assert(!bpu.commonHRParameters.HoldImliWithoutConditional)
    assert(!isolated(XSTileKey).head.frontendParameters.ftqParameters.FilterRedirectedTraining)
    assert(!bpu.scParameters.UniformTrainingThreshold && bpu.scParameters.SelectionThresholdScale == 1)
  }

  for (recover <- Seq(false, true)) {
    it should s"recover conditional-prefix=$recover and retain exact redirect telemetry" in {
      implicit val params: Parameters = parameters(recover)
      simulate(new ScRedirectHistoryPrefixHarness) { dut =>
        // Metadata masks are already conditional-only and deduplicated by the BPU.
        val directed = Seq(
          ("not-taken with predicted suffix", Seq(2, 4, 6), 4, false, true, false, 0x1000, 0x1000),
          ("not-taken missing root", Seq(2), 4, false, true, false, 0x1000, 0x1000),
          ("not-taken last hit control", Seq(2, 4), 4, false, true, false, 0x1000, 0x1000),
          ("forward taken control", Seq(2, 4, 6), 4, true, true, false, 0x1000, 0x1000),
          ("backward taken control", Seq(2, 4, 6), 4, true, true, true, 0x1000, 0x1000),
          ("unconditional taken control", Seq(2, 6), 4, true, false, false, 0x1000, 0x1000),
          ("second-half root taken", Seq(2, 4, 16, 20), 16, true, true, true, 0x1000, 0x1000),
          ("second-half root not-taken", Seq(2, 4, 16, 20), 16, false, true, false, 0x1000, 0x1000),
          ("different backend coordinate", Seq(2, 10, 21), 20, false, true, false, 0x1000, 0x1020),
          ("later non-control redirect", Seq(2, 28, 30), 40, false, false, false, 0x1000, 0x1020),
          ("before metadata window", Seq(2, 8), 4, false, false, false, 0x1020, 0x1000),
          ("all ten prediction slots", (0 until 10).map(_ * 2), 31, false, true, false, 0x1000, 0x1000)
        )
        val random = new scala.util.Random(0x5c1234)
        val randomized = (0 until 256).map { i =>
          val positions = random.shuffle((0 until 32).toList).take(random.nextInt(11)).sorted
          (s"random $i", positions, 1 + random.nextInt(63),
            random.nextBoolean(), random.nextBoolean(), random.nextBoolean(),
            0x1000 + random.nextInt(3) * 32, 0x1000 + random.nextInt(3) * 32)
        }
        for ((name, positions, root, taken, conditional, backward, metadataStart, backendStart) <- directed ++ randomized) {
          withClue(name + ": ") {
            dut.io.redirect.poke(false.B)
            dut.io.taken.poke(taken.B)
            dut.io.conditional.poke(conditional.B)
            dut.io.backward.poke(backward.B)
            dut.io.position.poke(root.U)
            dut.io.metadataStart.poke(metadataStart.U)
            dut.io.backendStart.poke(backendStart.U)
            dut.io.globalBase.poke(11.U)
            dut.io.backwardBase.poke(5.U)
            for (i <- 0 until dut.io.hitMask.length) {
              dut.io.hitMask(i).poke((i < positions.length).B)
              dut.io.positions(i).poke(positions.lift(i).getOrElse(0).U)
            }
            dut.reset.poke(true.B)
            dut.clock.step(4)
            dut.reset.poke(false.B)
            dut.io.recovery.valid.expect(false.B)
            dut.io.redirect.poke(true.B)
            dut.clock.step()
            dut.io.redirect.poke(false.B)
            // The trace and recovery must use the saved event, not live inputs.
            dut.io.globalBase.poke(31.U)
            dut.io.backwardBase.poke(3.U)
            dut.io.position.poke(0.U)
            dut.io.taken.poke((!taken).B)
            val metadataPosition = math.max(0, math.min(32, (0x1000 + 2 * root - (metadataStart & ~31)) / 2))
            val backendPosition = ((0x1000 + 2 * root - (backendStart & ~31)) / 2) & 31
            val prefixShifts = positions.count(_ < metadataPosition) + (if (conditional) 1 else 0)
            val legacyNumLess = positions.count(_ < (root & 15))
            val legacyShifts = if (taken) legacyNumLess + (if (conditional) 1 else 0) else positions.length
            val shifts = if (recover) prefixShifts else legacyShifts
            val globalMask = (1 << dut.io.globalRecovered.getWidth) - 1
            val backwardMask = (1 << dut.io.backwardRecovered.getWidth) - 1
            val globalBit = if (conditional && taken) 1 else 0
            val backwardBit = if (conditional && taken && backward) 1 else 0
            val expectedGlobal = ((11 << shifts) | globalBit) & globalMask
            val expectedBackward = ((5 << shifts) | backwardBit) & backwardMask
            assert(dut.io.globalRecovered.peek().litValue == expectedGlobal,
              s"$name root=$root hits=$positions taken=$taken conditional=$conditional recover=$recover")
            dut.io.globalRecovered.expect(expectedGlobal.U)
            dut.io.backwardRecovered.expect(expectedBackward.U)
            dut.io.recovery.valid.expect(true.B)
            dut.io.recovery.bits.predictionId.expect(12345.U)
            dut.io.recovery.bits.rootPc.expect((0x1000 + 2 * root).U)
            dut.io.recovery.bits.startPc.expect(backendStart.U)
            dut.io.recovery.bits.metadataStartPc.expect(metadataStart.U)
            dut.io.recovery.bits.position.expect((if (recover) metadataPosition else root & 15).U)
            dut.io.recovery.bits.canonicalPosition.expect(backendPosition.U)
            dut.io.recovery.bits.metadataPosition.expect(metadataPosition.U)
            dut.io.recovery.bits.cfiEndPc.expect((0x1000 + 2 * root).U)
            dut.io.recovery.bits.isRvc.expect(1.U)
            dut.io.recovery.bits.fromIfu.expect(0.U)
            dut.io.recovery.bits.prefixEnabled.expect((if (recover) 1 else 0).U)
            dut.io.recovery.bits.numLess.expect((if (recover) positions.count(_ < metadataPosition) else legacyNumLess).U)
            dut.io.recovery.bits.canonicalNumLess.expect(positions.count(_ < backendPosition).U)
            dut.io.recovery.bits.metadataNumLess.expect(positions.count(_ < metadataPosition).U)
            dut.io.recovery.bits.legacyNumLess.expect(legacyNumLess.U)
            dut.io.recovery.bits.numHit.expect(positions.length.U)
            dut.io.recovery.bits.actualShift.expect(shifts.U)
            dut.io.recovery.bits.prefixShift.expect(prefixShifts.U)
            dut.io.recovery.bits.beforeGhr.expect(11.U)
            dut.io.recovery.bits.beforeBw.expect(5.U)
            dut.io.recovery.bits.afterGhr.expect(expectedGlobal.U)
            dut.io.recovery.bits.afterBw.expect(expectedBackward.U)
            dut.io.recovery.bits.legacyGhr.expect((((11 << legacyShifts) | globalBit) & globalMask).U)
            dut.io.recovery.bits.legacyBw.expect((((5 << legacyShifts) | backwardBit) & backwardMask).U)
            dut.clock.step()
            dut.io.recovery.valid.expect(false.B)
            dut.clock.step()
          }
        }
      }
    }
  }
}
