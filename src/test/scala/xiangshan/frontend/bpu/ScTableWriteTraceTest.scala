// Copyright (c) 2026 Beijing Institute of Open Source Chip (BOSC)
// Copyright (c) 2026 Institute of Computing Technology, Chinese Academy of Sciences
// SPDX-License-Identifier: MulanPSL-2.0

package xiangshan.frontend.bpu

import chisel3._
import chisel3.simulator.EphemeralSimulator._
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import top.ScStateTraceConfig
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

/** Distinguish dirty data loss from a full miss whose victim drains successfully. */
class ScTableWriteTraceTest extends AnyFlatSpec {
  private val defaultConfig = new ScStateTraceConfig
  private val core = defaultConfig(XSTileKey).head
  private implicit val config: Parameters = defaultConfig.alterPartial {
    case LogUtilsOptionsKey => LogUtilsOptions(enableDebug = false, enablePerf = false, fpgaPlatform = false)
    case PerfCounterOptionsKey => PerfCounterOptions(
      enablePerfPrint = false, enablePerfDB = false, perfLevel = XSPerfLevel.NORMAL, perfDBHartID = 0
    )
    // One slot makes a simultaneous victim drain deterministic. The ordinary
    // four-slot datapath remains covered by ScTableTrainingForwardingTest.
    case XSCoreParamsKey => core.copy(frontendParameters = core.frontendParameters.copy(
      bpuParameters = core.frontendParameters.bpuParameters.copy(
        scParameters = core.frontendParameters.bpuParameters.scParameters.copy(WriteBufferSize = 1)
      )
    ))
    case DFTOptionsKey => defaultConfig(DFTOptionsKey).copy(EnableMbist = false, EnableSramCtl = false)
    case DebugOptionsKey => defaultConfig(DebugOptionsKey).copy(EnablePerfDebug = false, EnableChiselDB = false)
  }

  behavior of "SC physical table traces"

  for ((numSets, numWays) <- Seq((8, 8), (128, 32))) {
    it should s"identify real discards and successful drains in a $numSets-set $numWays-way table" in {
      simulate(new ScTable(numSets, numWays, s"writeTraceRegression$numWays", 0) {
        override protected def sramSuffix: String = s"bpu_sc_write_trace_regression$numWays"
      }) { dut =>
        val events = dut.io.writeTrace.get
        val bank0 = events(0).bits
        dut.io.predictReadReq.valid.poke(false.B)
        dut.io.predictReadReq.bits.setIdx.poke(0.U)
        dut.io.predictReadReq.bits.bankMask.poke(1.U)
        dut.io.trainReadReq.valid.poke(false.B)
        dut.io.trainReadReq.bits.setIdx.poke(0.U)
        dut.io.trainReadReq.bits.bankMask.poke(1.U)
        dut.io.update.valid.poke(false.B)
        dut.io.update.setIdx.poke(0.U)
        dut.io.update.bankMask.poke(1.U)
        for (way <- 0 until numWays) {
          dut.io.update.wayMask(way).poke((way == 0).B)
          dut.io.update.entryVec(way).ctr.value.poke(2.S)
        }
        dut.reset.poke(true.B)
        dut.clock.step(4)
        dut.reset.poke(false.B)
        dut.clock.step(numSets + 12)
        dut.io.sramResetDone.expect(true.B)
        events(0).valid.expect(false.B)
        events(1).valid.expect(false.B)

        // Block SRAM draining and accumulate two masked lanes in the same slot.
        dut.io.predictReadReq.valid.poke(true.B)
        dut.io.update.valid.poke(true.B)
        bank0.update.valid.expect(true.B)
        bank0.full.expect(false.B)
        bank0.discarded.valid.expect(false.B)
        events(1).valid.expect(false.B)
        dut.clock.step()
        dut.io.update.wayMask(0).poke(false.B)
        dut.io.update.wayMask(numWays - 1).poke(true.B)
        dut.io.update.entryVec(numWays - 1).ctr.value.poke((-3).S)
        bank0.full.expect(true.B)
        bank0.fullMiss.expect(false.B)
        bank0.discarded.valid.expect(false.B)
        dut.clock.step()

        // Drain the old value=2 while accepting a same-row update to value=3.
        dut.io.predictReadReq.valid.poke(false.B)
        dut.io.update.wayMask(0).poke(true.B)
        dut.io.update.wayMask(numWays - 1).poke(false.B)
        dut.io.update.entryVec(0).ctr.value.poke(3.S)
        bank0.drain.valid.expect(true.B)
        bank0.drain.bits.setIdx.expect(0.U)
        bank0.drain.bits.wayData.get(0).expect(2.U)
        bank0.update.bits.wayData.get(0).expect(3.U)
        bank0.fullMiss.expect(false.B)
        bank0.discarded.valid.expect(false.B)
        dut.clock.step()

        // A blocked full miss really discards the new value=3, with its merged mask.
        dut.io.predictReadReq.valid.poke(true.B)
        dut.io.update.setIdx.poke(1.U)
        dut.io.update.entryVec(0).ctr.value.poke(7.S)
        bank0.fullMiss.expect(true.B)
        bank0.readBlockedDrain.expect(true.B)
        bank0.drain.valid.expect(false.B)
        bank0.discarded.valid.expect(true.B)
        bank0.discarded.bits.setIdx.expect(0.U)
        bank0.discarded.bits.wayMask.get(0).expect(true.B)
        bank0.discarded.bits.wayMask.get(numWays - 1).expect(true.B)
        bank0.discarded.bits.wayData.get(0).expect(3.U)
        bank0.discarded.bits.wayData.get(numWays - 1).expect(61.U)
        dut.clock.step()

        // The resulting 2 -> 3 -> 2 rollback reproduces the measured signature.
        dut.io.update.valid.poke(false.B)
        dut.io.predictReadReq.valid.poke(false.B)
        dut.io.trainReadReq.valid.poke(true.B)
        dut.clock.step()
        dut.io.trainReadResp(0).ctr.value.expect(2.S)
        dut.io.trainReadResp(numWays - 1).ctr.value.expect((-3).S)
        dut.io.trainReadReq.bits.bankMask.poke(2.U)
        dut.clock.step()
        dut.io.trainReadResp(0).ctr.value.expect(0.S)
        dut.io.trainReadReq.valid.poke(false.B)
        dut.clock.step(3)

        // Replacing a clean shadow entry loses no pending data.
        dut.io.predictReadReq.valid.poke(true.B)
        dut.io.update.valid.poke(true.B)
        dut.io.update.setIdx.poke(2.U)
        dut.io.update.entryVec(0).ctr.value.poke(5.S)
        bank0.full.expect(false.B)
        bank0.fullMiss.expect(false.B)
        bank0.discarded.valid.expect(false.B)
        dut.clock.step()

        // A full miss can drain its own victim in this cycle, so it is not a loss.
        dut.io.predictReadReq.valid.poke(false.B)
        dut.io.update.setIdx.poke(3.U)
        dut.io.update.entryVec(0).ctr.value.poke(6.S)
        bank0.full.expect(true.B)
        bank0.fullMiss.expect(true.B)
        bank0.drain.valid.expect(true.B)
        bank0.drain.bits.setIdx.expect(2.U)
        bank0.drain.bits.wayData.get(0).expect(5.U)
        bank0.update.bits.setIdx.expect(3.U)
        bank0.discarded.valid.expect(false.B)
        dut.clock.step()
        dut.io.update.valid.poke(false.B)
        dut.clock.step(3)
        dut.io.trainReadReq.valid.poke(true.B)
        dut.io.trainReadReq.bits.setIdx.poke(2.U)
        dut.io.trainReadReq.bits.bankMask.poke(1.U)
        dut.clock.step()
        dut.io.trainReadResp(0).ctr.value.expect(5.S)
        dut.io.trainReadReq.bits.setIdx.poke(3.U)
        dut.clock.step()
        dut.io.trainReadResp(0).ctr.value.expect(6.S)
      }
    }
  }
}
