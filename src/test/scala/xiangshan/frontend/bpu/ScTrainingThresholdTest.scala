// Copyright (c) 2026 Beijing Institute of Open Source Chip (BOSC)
// Copyright (c) 2026 Institute of Computing Technology, Chinese Academy of Sciences
// SPDX-License-Identifier: MulanPSL-2.0

package xiangshan.frontend.bpu

import chisel3._
import chisel3.simulator.EphemeralSimulator._
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import top.DefaultConfig
import xiangshan.XSCoreParamsKey
import xiangshan.XSTileKey
import xiangshan.frontend.bpu.sc.Helpers
import xiangshan.frontend.bpu.sc.ScModule

class ScTrainingPolicyHarness(implicit p: Parameters) extends ScModule with Helpers {
  val io = IO(new Bundle {
    val sum = Input(SInt(12.W))
    val rawThreshold = Input(UInt(13.W))
    val selectionGate = Input(UInt(13.W))
    val providerValid = Input(Bool())
    val candidate = Input(Bool())
    val actualTaken = Input(Bool())
    val tageTaken = Input(Bool())
    val selected = Output(Bool())
    val aboveTraining = Output(Bool())
    val readNeeded = Output(Bool())
    val applied = Output(Bool())
  })
  private val eligible = io.candidate && io.providerValid
  private val scPred = io.sum >= 0.S
  private val aboveSelection = aboveThreshold(io.sum, io.selectionGate)
  io.selected := eligible && aboveSelection
  io.aboveTraining := Mux(eligible, aboveTrainingThreshold(io.sum, io.rawThreshold, aboveSelection), true.B)
  io.readNeeded := trainingReadNeeded(eligible, io.selected, scPred, io.actualTaken,
    io.tageTaken, io.providerValid, io.aboveTraining)
  io.applied := eligible && io.readNeeded && (scPred =/= io.actualTaken || !io.aboveTraining)
}

class ScTrainingThresholdTest extends AnyFlatSpec {
  private val defaults = new DefaultConfig
  private def configuration(uniform: Boolean): Parameters = defaults.alterPartial {
    case XSCoreParamsKey =>
      val core = defaults(XSTileKey).head
      core.copy(frontendParameters = core.frontendParameters.copy(
        bpuParameters = core.frontendParameters.bpuParameters.copy(
          scParameters = core.frontendParameters.bpuParameters.scParameters.copy(UniformTrainingThreshold = uniform)
        )
      ))
  }

  behavior of "SC prediction and training thresholds"

  for (uniform <- Seq(false, true)) {
    it should s"preserve required training reads with uniform=$uniform" in {
      implicit val params: Parameters = configuration(uniform)
      simulate(new ScTrainingPolicyHarness) { dut =>
        dut.io.rawThreshold.poke(832.U) // base=104, uniform training boundary=52
        def check(sum: Int, gate: Int, actual: Boolean, tage: Boolean,
                  selected: Boolean, nativeUpdate: Boolean, uniformUpdate: Boolean,
                  provider: Boolean = true, candidate: Boolean = true): Unit = {
          dut.io.sum.poke(sum.S)
          dut.io.selectionGate.poke(gate.U)
          dut.io.providerValid.poke(provider.B)
          dut.io.candidate.poke(candidate.B)
          dut.io.actualTaken.poke(actual.B)
          dut.io.tageTaken.poke(tage.B)
          dut.clock.step()
          dut.io.selected.expect(selected.B)
          val update = if (uniform) uniformUpdate else nativeUpdate
          dut.io.applied.expect(update.B)
          if (update) dut.io.readNeeded.expect(true.B)
        }
        // Correct and already selected, but still below the uniform training
        // boundary. The old front filter would incorrectly suppress these reads.
        check(20, 13, true, true, true, false, true)
        check(-20, 13, false, false, true, false, true)
        check(30, 26, true, true, true, false, true)
        // Strict selection and strict-less training have different equality behavior.
        check(52, 52, true, true, false, true, false)
        check(-52, 52, false, false, false, true, false)
        // Wrong predictions train even with a large margin.
        check(200, 52, false, true, true, true, true)
        check(-200, 52, true, false, true, true, true)
        check(54, 52, true, true, true, false, false)
        check(8, 13, true, true, false, true, true)
        check(0, 13, true, true, false, true, true)
        check(24, 13, true, true, false, false, false, provider = false)
        check(24, 13, true, true, false, false, false, candidate = false)
      }
    }
  }
}
