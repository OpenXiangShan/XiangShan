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
import xiangshan.DFTOptionsKey
import xiangshan.DebugOptionsKey
import xiangshan.XSCoreParamsKey
import xiangshan.XSTileKey
import xiangshan.frontend.bpu.sc.ScTable

/** Regression for training from a stale SRAM value while a counter write is buffered. */
class ScTableTrainingForwardingTest extends AnyFlatSpec {
  private val defaultConfig = new DefaultConfig
  private implicit val config: Parameters = defaultConfig.alterPartial {
    case LogUtilsOptionsKey => LogUtilsOptions(enableDebug = false, enablePerf = false, fpgaPlatform = false)
    case PerfCounterOptionsKey => PerfCounterOptions(
      enablePerfPrint = false, enablePerfDB = false, perfLevel = XSPerfLevel.NORMAL, perfDBHartID = 0
    )
    case XSCoreParamsKey => defaultConfig(XSTileKey).head
    case DFTOptionsKey => defaultConfig(DFTOptionsKey).copy(EnableMbist = false, EnableSramCtl = false)
    case DebugOptionsKey => defaultConfig(DebugOptionsKey).copy(EnablePerfDebug = false, EnableChiselDB = false)
  }

  behavior of "SC training reads"

  for ((numSets, numWays) <- Seq((8, 8), (128, 32))) {
    it should s"forward blocked writes in a $numSets-set $numWays-way table" in {
      simulate(new ScTable(numSets, numWays, "forwardingRegression", 0)) { dut =>
        dut.io.predictReadReq.valid.poke(false.B)
        dut.io.predictReadReq.bits.setIdx.poke((numSets - 1).U)
        dut.io.predictReadReq.bits.bankMask.poke(1.U)
        dut.io.trainReadReq.valid.poke(false.B)
        dut.io.trainReadReq.bits.setIdx.poke((numSets - 1).U)
        dut.io.trainReadReq.bits.bankMask.poke(1.U)
        dut.io.update.valid.poke(false.B)
        dut.io.update.setIdx.poke((numSets - 1).U)
        dut.io.update.bankMask.poke(1.U)
        for (way <- 0 until numWays) {
          dut.io.update.wayMask(way).poke((way == 0).B)
          dut.io.update.entryVec(way).ctr.value.poke(1.S)
        }
        dut.reset.poke(true.B)
        dut.clock.step(4)
        dut.reset.poke(false.B)
        dut.clock.step(numSets + 12)
        dut.io.sramResetDone.expect(true.B)

        // Keep the single SRAM port busy so the counter=1 write stays buffered.
        dut.io.predictReadReq.valid.poke(true.B)
        dut.io.update.valid.poke(true.B)
        dut.clock.step()
        dut.io.update.valid.poke(false.B)
        dut.clock.step(3)

        // The next training read must start from 1, or its increment overwrites
        // the pending 1 with another 1 rather than accumulating to 2.
        dut.io.predictReadReq.valid.poke(false.B)
        dut.io.trainReadReq.valid.poke(true.B)
        dut.clock.step()
        dut.io.trainReadResp(0).ctr.value.expect(1.S)

        // Forward a second increment immediately, including the current write port.
        dut.io.update.entryVec(0).ctr.value.poke(2.S)
        dut.io.update.valid.poke(true.B)
        dut.io.trainReadResp(0).ctr.value.expect(2.S)
        dut.clock.step()
        dut.io.update.valid.poke(false.B)
        dut.io.trainReadResp(0).ctr.value.expect(2.S)

        // Merge the highest way without hiding the already buffered way 0.
        dut.io.update.wayMask(0).poke(false.B)
        dut.io.update.wayMask(numWays - 1).poke(true.B)
        dut.io.update.entryVec(numWays - 1).ctr.value.poke((-3).S)
        dut.io.update.valid.poke(true.B)
        dut.clock.step()
        dut.io.update.valid.poke(false.B)
        dut.io.trainReadResp(0).ctr.value.expect(2.S)
        dut.io.trainReadResp(numWays - 1).ctr.value.expect((-3).S)
        dut.io.trainReadResp(numWays / 2).ctr.value.expect(0.S)

        // Pending data from bank 0 must not leak into bank 1.
        dut.io.trainReadReq.bits.bankMask.poke(2.U)
        dut.clock.step()
        dut.io.trainReadResp(0).ctr.value.expect(0.S)

        // Predictions also observe pending updates and hold their response on stalls.
        dut.io.trainReadReq.valid.poke(false.B)
        dut.io.predictReadReq.valid.poke(true.B)
        dut.clock.step()
        dut.io.predictReadResp(0).ctr.value.expect(2.S)
        dut.io.predictReadResp(numWays - 1).ctr.value.expect((-3).S)
        dut.io.predictReadReq.valid.poke(false.B)
        dut.io.trainReadReq.valid.poke(true.B)
        dut.io.trainReadReq.bits.bankMask.poke(2.U)
        dut.clock.step(3)
        dut.io.predictReadResp(0).ctr.value.expect(2.S)
        dut.io.predictReadResp(numWays - 1).ctr.value.expect((-3).S)

        // Once the bank drains, a normal SRAM read retains the accumulated value.
        dut.io.trainReadReq.valid.poke(false.B)
        dut.clock.step(8)
        dut.io.trainReadReq.valid.poke(true.B)
        dut.io.trainReadReq.bits.bankMask.poke(1.U)
        dut.clock.step()
        dut.io.trainReadResp(0).ctr.value.expect(2.S)
        dut.io.trainReadResp(numWays - 1).ctr.value.expect((-3).S)
      }
    }
  }
}
