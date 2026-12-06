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

class ScTableEvictedDrainReadTest extends AnyFlatSpec {
  private val defaultConfig = new ScStateTraceConfig
  private val core = defaultConfig(XSTileKey).head
  behavior of "SC read responses during victim drain and replacement"

  for (reuse <- Seq(false, true); port <- Seq("predict", "train"); replace <- Seq(false, true)) {
    it should s"forward the latest value to $port with reuse=$reuse and replace=$replace" in {
      implicit val config: Parameters = defaultConfig.alterPartial {
        case LogUtilsOptionsKey => LogUtilsOptions(enableDebug = false, enablePerf = false, fpgaPlatform = false)
        case PerfCounterOptionsKey => PerfCounterOptions(
          enablePerfPrint = false, enablePerfDB = false, perfLevel = XSPerfLevel.NORMAL, perfDBHartID = 0
        )
        case XSCoreParamsKey => core.copy(frontendParameters = core.frontendParameters.copy(
          bpuParameters = core.frontendParameters.bpuParameters.copy(
            scParameters = core.frontendParameters.bpuParameters.scParameters.copy(
              WriteBufferSize = 1, ReuseDrainedWriteBufferEntry = reuse, ForwardDrainedWriteBufferEntry = true
            )
          )
        ))
        case DFTOptionsKey => defaultConfig(DFTOptionsKey).copy(EnableMbist = false, EnableSramCtl = false)
        case DebugOptionsKey => defaultConfig(DebugOptionsKey).copy(EnablePerfDebug = false, EnableChiselDB = false)
      }
      simulate(new ScTable(8, 8, s"evictedDrainRead${reuse}${port}$replace", 0) {
        override protected def sramSuffix: String = s"bpu_sc_evicted_drain_read_${reuse}_${port}_$replace"
      }) { dut =>
        dut.io.predictReadReq.valid.poke(false.B)
        dut.io.predictReadReq.bits.setIdx.poke(0.U)
        dut.io.predictReadReq.bits.bankMask.poke(1.U)
        dut.io.trainReadReq.valid.poke(false.B)
        dut.io.trainReadReq.bits.setIdx.poke(0.U)
        dut.io.trainReadReq.bits.bankMask.poke(1.U)
        dut.io.update.valid.poke(false.B)
        dut.io.update.setIdx.poke(0.U)
        dut.io.update.bankMask.poke(1.U)
        for (way <- 0 until 8) {
          dut.io.update.wayMask(way).poke((way == 0).B)
          dut.io.update.entryVec(way).ctr.value.poke(3.S)
        }
        dut.reset.poke(true.B)
        dut.clock.step(4)
        dut.reset.poke(false.B)
        dut.clock.step(20)
        dut.io.sramResetDone.expect(true.B)

        // Queue value=3 while SRAM still contains zero, then request a training read.
        dut.io.predictReadReq.valid.poke(true.B)
        dut.io.update.valid.poke(true.B)
        dut.clock.step()
        dut.io.update.valid.poke(false.B)
        dut.io.predictReadReq.valid.poke((port == "predict").B)
        dut.io.trainReadReq.valid.poke((port == "train").B)
        dut.clock.step()
        val response = if (port == "predict") dut.io.predictReadResp else dut.io.trainReadResp
        response(0).ctr.value.expect(3.S)

        // A replacement removes set0 from nextEntries while its SRAM response
        // predates the drain. A same-set update must instead override the drain.
        dut.io.trainReadReq.valid.poke(false.B)
        dut.io.predictReadReq.valid.poke(false.B)
        dut.io.update.valid.poke(true.B)
        dut.io.update.setIdx.poke((if (replace) 1 else 0).U)
        dut.io.update.entryVec(0).ctr.value.poke(4.S)
        val trace = dut.io.writeTrace.get(0).bits
        trace.drain.valid.expect(true.B)
        trace.drain.bits.setIdx.expect(0.U)
        trace.drain.bits.wayData.get(0).expect(3.U)
        trace.discarded.valid.expect(false.B)
        trace.fullMiss.expect(replace.B)
        response(0).ctr.value.expect((if (replace) 3 else 4).S)
      }
    }
  }
}
