// Copyright (c) 2026 Beijing Institute of Open Source Chip (BOSC)
// Copyright (c) 2026 Institute of Computing Technology, Chinese Academy of Sciences
// SPDX-License-Identifier: MulanPSL-2.0

package xiangshan.frontend.bpu

import chisel3._
import chisel3.simulator.EphemeralSimulator._
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import top.ScUniformDrainReuseTraceConfig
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

class ScTableBufferCapacityTest extends AnyFlatSpec {
  private val base = new ScUniformDrainReuseTraceConfig
  private val core = base(XSTileKey).head

  behavior of "SC write-buffer capacity during continuous bank reads"

  for (entries <- Seq(4, 8); (sets, ways) <- Seq((8, 8), (128, 32))) {
    it should s"retain $entries of eight blocked updates with $entries entries in a $sets-set $ways-way table" in {
      implicit val config: Parameters = base.alterPartial {
        case LogUtilsOptionsKey => LogUtilsOptions(enableDebug = false, enablePerf = false, fpgaPlatform = false)
        case PerfCounterOptionsKey => PerfCounterOptions(
          enablePerfPrint = false, enablePerfDB = false, perfLevel = XSPerfLevel.NORMAL, perfDBHartID = 0
        )
        case XSCoreParamsKey => core.copy(frontendParameters = core.frontendParameters.copy(
          bpuParameters = core.frontendParameters.bpuParameters.copy(
            scParameters = core.frontendParameters.bpuParameters.scParameters.copy(WriteBufferSize = entries)
          )
        ))
        case DFTOptionsKey => base(DFTOptionsKey).copy(EnableMbist = false, EnableSramCtl = false)
        case DebugOptionsKey => base(DebugOptionsKey).copy(EnablePerfDebug = false, EnableChiselDB = false)
      }
      simulate(new ScTable(sets, ways, s"bufferCapacity${entries}_${sets}_$ways", 0) {
        override protected def sramSuffix: String = s"bpu_sc_capacity_${entries}_${sets}_$ways"
      }) { dut =>
        dut.io.predictReadReq.valid.poke(false.B)
        dut.io.predictReadReq.bits.bankMask.poke(1.U)
        dut.io.predictReadReq.bits.setIdx.poke(0.U)
        dut.io.trainReadReq.valid.poke(false.B)
        dut.io.trainReadReq.bits.bankMask.poke(1.U)
        dut.io.trainReadReq.bits.setIdx.poke(0.U)
        dut.io.update.valid.poke(false.B)
        dut.io.update.bankMask.poke(1.U)
        dut.io.update.setIdx.poke(0.U)
        for (way <- 0 until ways) {
          dut.io.update.wayMask(way).poke((way == 0 || way == ways - 1).B)
          dut.io.update.entryVec(way).ctr.value.poke(0.S)
        }
        dut.reset.poke(true.B)
        dut.clock.step(4)
        dut.reset.poke(false.B)
        dut.clock.step(sets + 12)
        dut.io.sramResetDone.expect(true.B)

        // Native prediction reads prevent every bank0 SRAM drain while eight
        // different rows receive updates. Both masked ways must stay together.
        dut.io.predictReadReq.valid.poke(true.B)
        dut.io.update.valid.poke(true.B)
        var discards = 0
        for (set <- 0 until 8) {
          dut.io.update.setIdx.poke(set.U)
          dut.io.update.entryVec(0).ctr.value.poke((set + 1).S)
          dut.io.update.entryVec(ways - 1).ctr.value.poke((-(set + 1)).S)
          val trace = dut.io.writeTrace.get(0).bits
          trace.drain.valid.expect(false.B)
          if (trace.discarded.valid.peek().litToBoolean) discards += 1
          dut.clock.step()
        }
        assert(discards == 8 - entries)
        dut.io.update.valid.poke(false.B)
        dut.io.predictReadReq.valid.poke(false.B)
        dut.io.trainReadReq.valid.poke(true.B)
        val retained = scala.collection.mutable.Set.empty[Int]
        for (set <- 0 until 8) {
          dut.io.trainReadReq.bits.setIdx.poke(set.U)
          dut.clock.step()
          val value = dut.io.trainReadResp(0).ctr.value.peek().litValue.toInt
          if (value != 0) retained += set
          dut.io.trainReadResp(0).ctr.value.expect((if (value == 0) 0 else set + 1).S)
          dut.io.trainReadResp(ways - 1).ctr.value.expect((if (value == 0) 0 else -(set + 1)).S)
          dut.io.trainReadResp(ways / 2).ctr.value.expect(0.S)
        }
        assert(retained.size == entries)
        if (entries == 8) assert(retained.toSet == (0 until 8).toSet)

        // Releasing the read port must persist every retained row into SRAM.
        dut.io.trainReadReq.valid.poke(false.B)
        val drained = scala.collection.mutable.Set.empty[Int]
        for (_ <- 0 until entries + 2) {
          val drain = dut.io.writeTrace.get(0).bits.drain
          if (drain.valid.peek().litToBoolean) {
            val set = drain.bits.setIdx.peek().litValue.toInt
            drain.bits.wayData.get(0).expect((set + 1).U)
            drain.bits.wayData.get(ways - 1).expect((64 - set - 1).U)
            drained += set
          }
          dut.clock.step()
        }
        assert(drained.toSet == retained.toSet)
        dut.io.trainReadReq.valid.poke(true.B)
        for (set <- 0 until 8) {
          dut.io.trainReadReq.bits.setIdx.poke(set.U)
          dut.clock.step()
          dut.io.trainReadResp(0).ctr.value.expect((if (retained(set)) set + 1 else 0).S)
          dut.io.trainReadResp(ways - 1).ctr.value.expect((if (retained(set)) -(set + 1) else 0).S)
        }
        dut.io.trainReadReq.bits.bankMask.poke(2.U)
        dut.clock.step()
        dut.io.trainReadResp(0).ctr.value.expect(0.S)
        dut.io.trainReadResp(ways - 1).ctr.value.expect(0.S)
      }
    }
  }
}
