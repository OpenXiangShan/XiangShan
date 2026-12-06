// Copyright (c) 2026 Beijing Institute of Open Source Chip (BOSC)
// SPDX-License-Identifier: MulanPSL-2.0
package xiangshan.frontend.bpu

import chisel3._
import chisel3.simulator.EphemeralSimulator._
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import top.{DefaultConfig, ScMidWeakSelectionTraceConfig}
import xiangshan.{XSCoreParamsKey, XSTileKey}

class ScMidWeakSelectionTest extends AnyFlatSpec {
  private val defaults = new DefaultConfig
  private def configuration: Parameters = defaults.alterPartial {
    case XSCoreParamsKey =>
      val core = defaults(XSTileKey).head
      core.copy(frontendParameters = core.frontendParameters.copy(
        bpuParameters = core.frontendParameters.bpuParameters.copy(
          scParameters = core.frontendParameters.bpuParameters.scParameters.copy(
            SelectionThresholdScale = 2, SelectionScaleOnlyMidWeak = true
          )
        )
      ))
  }

  behavior of "SC medium/weak-only selection gate"

  it should "keep high confidence native and preserve native training/filtering at every confidence" in {
    implicit val params: Parameters = configuration
    simulate(new ScSelectionPolicyHarness) { dut =>
      for (raw <- Seq(832, 840, 1130, 8064); confidence <- 0 until 3) {
        val nativeGate = raw / (1 << (4 + confidence))
        val selectedGate = (raw * (if (confidence == 0) 1 else 2)) / (1 << (4 + confidence))
        for (magnitude <- Seq(0, nativeGate, nativeGate + 1, selectedGate, selectedGate + 1).distinct;
             sum <- Seq(magnitude, -magnitude).distinct;
             actual <- Seq(false, true); tage <- Seq(false, true);
             mode <- 0 until 4) {
          val provider = mode != 1
          val candidate = mode != 2
          val enable = mode != 3
          val eligible = provider && candidate
          val sc = sum >= 0
          val nativeSelection = eligible && enable && math.abs(sum) > nativeGate
          val selected = eligible && enable && math.abs(sum) > selectedGate
          val aboveTraining = !eligible || math.abs(sum) > nativeGate
          val read = eligible && (!(nativeSelection && sc == actual) ||
            !(nativeSelection && provider && sc == tage))
          val applied = eligible && (sc != actual || !aboveTraining)
          dut.io.sum.poke(sum.S)
          dut.io.rawThreshold.poke(raw.U)
          dut.io.confidence.poke(confidence.U)
          dut.io.providerValid.poke(provider.B)
          dut.io.candidate.poke(candidate.B)
          dut.io.enable.poke(enable.B)
          dut.io.actualTaken.poke(actual.B)
          dut.io.tageTaken.poke(tage.B)
          dut.io.predictionFire.poke(true.B)
          dut.clock.step()
          dut.io.predictionFire.poke(false.B)
          dut.io.gate.expect(selectedGate.U)
          dut.io.selected.expect(selected.B)
          dut.io.capturedSelected.expect(selected.B)
          dut.io.capturedTrainingSelection.expect(nativeSelection.B)
          dut.io.aboveTraining.expect(aboveTraining.B)
          dut.io.readNeeded.expect(read.B)
          dut.io.applied.expect(applied.B)
        }
      }
    }
  }

  it should "hold different selection and training snapshots across stalled medium-confidence predictions" in {
    implicit val params: Parameters = configuration
    simulate(new ScSelectionPolicyHarness) { dut =>
      dut.io.sum.poke(27.S)
      dut.io.rawThreshold.poke(840.U)
      dut.io.confidence.poke(1.U)
      dut.io.providerValid.poke(true.B)
      dut.io.candidate.poke(true.B)
      dut.io.enable.poke(true.B)
      dut.io.actualTaken.poke(true.B)
      dut.io.tageTaken.poke(true.B)
      dut.io.predictionFire.poke(true.B)
      dut.clock.step()
      dut.io.predictionFire.poke(false.B)
      dut.io.capturedSelected.expect(false.B)
      dut.io.capturedTrainingSelection.expect(true.B)
      dut.io.aboveTraining.expect(true.B)
      dut.io.readNeeded.expect(false.B)
      dut.io.sum.poke((-1009).S)
      dut.io.rawThreshold.poke(8064.U)
      dut.io.confidence.poke(2.U)
      dut.io.providerValid.poke(false.B)
      dut.io.enable.poke(false.B)
      dut.clock.step(3)
      dut.io.capturedSelected.expect(false.B)
      dut.io.capturedTrainingSelection.expect(true.B)
      dut.io.aboveTraining.expect(true.B)
      dut.io.readNeeded.expect(false.B)
      dut.io.applied.expect(false.B)
      dut.io.sum.poke(53.S)
      dut.io.rawThreshold.poke(840.U)
      dut.io.confidence.poke(0.U)
      dut.io.providerValid.poke(true.B)
      dut.io.enable.poke(true.B)
      dut.io.predictionFire.poke(true.B)
      dut.clock.step()
      dut.io.gate.expect(52.U)
      dut.io.capturedSelected.expect(true.B)
      dut.io.capturedTrainingSelection.expect(true.B)
    }
  }

  it should "inherit exactly the certified control policies in the full trace configuration" in {
    val config = new ScMidWeakSelectionTraceConfig
    val cores = config(XSTileKey)
    assert(cores.nonEmpty)
    cores.foreach { core =>
      val frontend = core.frontendParameters
      val sc = frontend.bpuParameters.scParameters
      val history = frontend.bpuParameters.commonHRParameters
      assert(sc.SelectionThresholdScale == 2 && sc.SelectionScaleOnlyMidWeak)
      assert(!sc.UniformTrainingThreshold && !sc.FilterUnneededTrainingReads)
      assert(sc.WriteBufferSize == 4 && !sc.ReuseDrainedWriteBufferEntry && !sc.ForwardDrainedWriteBufferEntry)
      assert(sc.EnableScTrace && frontend.ftqParameters.FilterRedirectedTraining)
      assert(!history.HoldImliWithoutConditional && !history.RecoverRedirectConditionalPrefix)
    }
  }
}
