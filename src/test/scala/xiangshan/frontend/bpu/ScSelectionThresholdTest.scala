// Copyright (c) 2026 Beijing Institute of Open Source Chip (BOSC)
// Copyright (c) 2026 Institute of Computing Technology, Chinese Academy of Sciences
// SPDX-License-Identifier: MulanPSL-2.0

package xiangshan.frontend.bpu

import chisel3._
import chisel3.util._
import chisel3.simulator.EphemeralSimulator._
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import top.DefaultConfig
import xiangshan.XSCoreParamsKey
import xiangshan.XSTileKey
import xiangshan.frontend.bpu.sc.{Helpers, ScMeta, ScModule}

class ScSelectionPolicyHarness(implicit p: Parameters) extends ScModule with Helpers {
  val io = IO(new Bundle {
    val sum = Input(SInt(12.W))
    val rawThreshold = Input(UInt(13.W))
    val confidence = Input(UInt(2.W)) // 0=high, 1=mid, 2=weak
    val providerValid = Input(Bool())
    val candidate = Input(Bool())
    val enable = Input(Bool())
    val predictionFire = Input(Bool())
    val actualTaken = Input(Bool())
    val tageTaken = Input(Bool())
    val gate = Output(UInt(13.W))
    val selected = Output(Bool())
    val capturedSelected = Output(Bool())
    val capturedTrainingSelection = Output(Bool())
    val aboveTraining = Output(Bool())
    val readNeeded = Output(Bool())
    val applied = Output(Bool())
  })
  private val nativeGate = MuxLookup(io.confidence, io.rawThreshold >> 4)(Seq(
    1.U -> (io.rawThreshold >> 5), 2.U -> (io.rawThreshold >> 6)
  ))
  private val selectedGate = MuxLookup(io.confidence, selectionThreshold(io.rawThreshold, 4))(Seq(
    1.U -> selectionThreshold(io.rawThreshold, 5), 2.U -> selectionThreshold(io.rawThreshold, 6)
  ))
  private val eligible = io.providerValid && io.candidate
  private val nativeConfidence = eligible && aboveThreshold(io.sum, nativeGate)
  private val selected = eligible && aboveThreshold(io.sum, selectedGate) && io.enable
  private val predicted = WireInit(0.U.asTypeOf(new ScMeta))
  predicted.scPred(0) := io.sum >= 0.S
  predicted.tagePredValid(0) := eligible
  predicted.useScPred(0) := selected
  predicted.trainingUseScPred.foreach(_(0) := nativeConfidence && io.enable)
  predicted.sumAboveThres(0) := Mux(eligible,
    aboveTrainingThreshold(io.sum, io.rawThreshold, nativeConfidence), true.B)
  private val saved = RegEnable(predicted, io.predictionFire)
  private val trainingSelection = saved.trainingUseScPred.getOrElse(saved.useScPred)(0)
  private val read = trainingReadNeeded(saved.tagePredValid(0), trainingSelection, saved.scPred(0),
    io.actualTaken, io.tageTaken, saved.tagePredValid(0), saved.sumAboveThres(0))
  io.gate := selectedGate
  io.selected := selected
  io.capturedSelected := saved.useScPred(0)
  io.capturedTrainingSelection := trainingSelection
  io.aboveTraining := saved.sumAboveThres(0)
  io.readNeeded := read
  io.applied := read && (saved.scPred(0) =/= io.actualTaken || !saved.sumAboveThres(0))
}

class ScSelectionThresholdTest extends AnyFlatSpec {
  private val defaults = new DefaultConfig
  private def configuration(scale: Int): Parameters = defaults.alterPartial {
    case XSCoreParamsKey =>
      val core = defaults(XSTileKey).head
      core.copy(frontendParameters = core.frontendParameters.copy(
        bpuParameters = core.frontendParameters.bpuParameters.copy(
          scParameters = core.frontendParameters.bpuParameters.scParameters.copy(SelectionThresholdScale = scale)
        )
      ))
  }

  behavior of "SC selection-only threshold scaling"

  for (scale <- Seq(1, 2)) {
    it should s"retain native training and read filtering with selection scale=$scale" in {
      implicit val params: Parameters = configuration(scale)
      simulate(new ScSelectionPolicyHarness) { dut =>
        def check(sum: Int, raw: Int, confidence: Int, actual: Boolean, tage: Boolean,
                  provider: Boolean = true, candidate: Boolean = true, enable: Boolean = true): Unit = {
          val shift = Seq(4, 5, 6)(confidence)
          val nativeGate = raw >> shift
          val selectedGate = (raw * scale) >> shift
          val eligible = provider && candidate
          val sc = sum >= 0
          val originalSelected = eligible && enable && math.abs(sum) > nativeGate
          val selected = eligible && enable && math.abs(sum) > selectedGate
          val aboveTraining = !eligible || math.abs(sum) > nativeGate
          val read = eligible && (!(originalSelected && sc == actual) ||
            !(originalSelected && provider && sc == tage))
          val applied = read && (sc != actual || !aboveTraining)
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
          dut.io.capturedTrainingSelection.expect(originalSelected.B)
          dut.io.aboveTraining.expect(aboveTraining.B)
          dut.io.readNeeded.expect(read.B)
          dut.io.applied.expect(applied.B)
          assert(applied == (eligible && (sc != actual || !aboveTraining)))
        }
        for (raw <- Seq(832, 840, 1130, 8064); confidence <- 0 until 3) {
          val nativeGate = raw >> Seq(4, 5, 6)(confidence)
          val selectedGate = (raw * scale) >> Seq(4, 5, 6)(confidence)
          for (magnitude <- Seq(0, nativeGate, nativeGate + 1, selectedGate, selectedGate + 1).distinct;
               sum <- Seq(magnitude, -magnitude).distinct;
               actual <- Seq(false, true); tage <- Seq(false, true)) {
            check(sum, raw, confidence, actual, tage)
          }
        }
        check(53, 840, 0, true, true, provider = false)
        check(-53, 840, 0, false, false, candidate = false)
        check(53, 840, 0, true, true, enable = false)
        check(-106, 840, 0, true, false, enable = false)
      }
    }
  }

  it should "hold the original read-selection snapshot across prediction stalls" in {
    implicit val params: Parameters = configuration(2)
    simulate(new ScSelectionPolicyHarness) { dut =>
      dut.io.sum.poke(53.S)
      dut.io.rawThreshold.poke(840.U)
      dut.io.confidence.poke(0.U)
      dut.io.providerValid.poke(true.B)
      dut.io.candidate.poke(true.B)
      dut.io.enable.poke(true.B)
      dut.io.actualTaken.poke(true.B)
      dut.io.tageTaken.poke(true.B)
      dut.io.predictionFire.poke(true.B)
      dut.clock.step()
      dut.io.predictionFire.poke(false.B)
      // Native selection is true at 53>52; scaled selection is false at 53<=105.
      // Reusing the scaled decision in the old front filter would add a read.
      dut.io.capturedSelected.expect(false.B)
      dut.io.capturedTrainingSelection.expect(true.B)
      dut.io.readNeeded.expect(false.B)
      dut.io.sum.poke((-1009).S)
      dut.io.rawThreshold.poke(8064.U)
      dut.io.providerValid.poke(false.B)
      dut.io.enable.poke(false.B)
      dut.clock.step(3)
      dut.io.capturedSelected.expect(false.B)
      dut.io.capturedTrainingSelection.expect(true.B)
      dut.io.aboveTraining.expect(true.B)
      dut.io.readNeeded.expect(false.B)
      dut.io.applied.expect(false.B)
    }
  }
}
