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

class ScTrainingReadFilterTest extends AnyFlatSpec {
  private val defaults = new DefaultConfig
  private def configuration(filtered: Boolean): Parameters = defaults.alterPartial {
    case XSCoreParamsKey =>
      val core = defaults(XSTileKey).head
      core.copy(frontendParameters = core.frontendParameters.copy(
        bpuParameters = core.frontendParameters.bpuParameters.copy(
          scParameters = core.frontendParameters.bpuParameters.scParameters.copy(
            FilterUnneededTrainingReads = filtered
          )
        )
      ))
  }

  behavior of "SC training reads without an update contribution"

  for (filtered <- Seq(false, true)) {
    it should s"preserve native update participation with filtered=$filtered" in {
      implicit val params: Parameters = configuration(filtered)
      simulate(new ScTrainingPolicyHarness) { dut =>
        var unnecessaryReads = 0
        for {
          raw <- Seq(832, 1130)
          shift <- Seq(4, 5, 6)
          gate = raw >> shift
          sum <- Seq(-200, -gate - 1, -gate, -1, 0, 1, gate, gate + 1, 200).distinct
          provider <- Seq(false, true)
          candidate <- Seq(false, true)
          actual <- Seq(false, true)
          tage <- Seq(false, true)
        } {
          dut.io.rawThreshold.poke(raw.U)
          dut.io.selectionGate.poke(gate.U)
          dut.io.sum.poke(sum.S)
          dut.io.providerValid.poke(provider.B)
          dut.io.candidate.poke(candidate.B)
          dut.io.actualTaken.poke(actual.B)
          dut.io.tageTaken.poke(tage.B)
          val sc = sum >= 0
          val selected = provider && candidate && math.abs(sum) > gate
          val necessary = provider && candidate && (sc != actual || math.abs(sum) <= gate)
          dut.io.selected.expect(selected.B)
          dut.io.applied.expect(necessary.B)
          if (filtered) {
            dut.io.readNeeded.expect(necessary.B)
          } else if (necessary) {
            dut.io.readNeeded.expect(true.B)
          }
          // Correct, confidently selected SC against the provider requires no
          // update, but the original front filter still requests a table read.
          if (selected && sc == actual && sc != tage) {
            dut.io.readNeeded.expect((!filtered).B)
            unnecessaryReads += 1
          }
        }
        assert(unnecessaryReads > 0, "The test must cover actual removed reads")
      }
    }
  }
}
