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
import xiangshan.frontend.bpu.sc.ScTableSramWriteReq

class WriteBufferDrainReuseTest extends AnyFlatSpec {
  private val defaultConfig = new DefaultConfig
  private implicit val config: Parameters = defaultConfig.alterPartial {
    case LogUtilsOptionsKey => LogUtilsOptions(enableDebug = false, enablePerf = false, fpgaPlatform = false)
    case PerfCounterOptionsKey => PerfCounterOptions(
      enablePerfPrint = false, enablePerfDB = false, perfLevel = XSPerfLevel.NORMAL, perfDBHartID = 0
    )
    case XSCoreParamsKey => defaultConfig(XSTileKey).head
    case DebugOptionsKey => defaultConfig(DebugOptionsKey).copy(EnablePerfDebug = false, EnableChiselDB = false)
  }

  behavior of "SC write-buffer drain-slot reuse"

  for (reuse <- Seq(false, true)) {
    it should s"preserve available capacity with reuse=$reuse in a four-slot buffer" in {
      simulate(new WriteBuffer(
        new ScTableSramWriteReq(8, 8), numEntries = 4, numPorts = 1, numWays = 8,
        hasWayMask = true, numLookupPorts = 1, reuseDrainedEntry = reuse
      )) { dut =>
        val written = scala.collection.mutable.Map.empty[Int, Int]
        val write = dut.io.write(0)
        val drain = dut.io.read(0)
        val lookup = dut.io.lookup(0)
        write.valid.poke(false.B)
        write.bits.setIdx.poke(0.U)
        drain.ready.poke(false.B)
        lookup.valid.poke(false.B)
        lookup.bits.setIdx.poke(0.U)
        for (way <- 0 until 8) {
          write.bits.wayMask.get(way).poke((way == 0).B)
          write.bits.wayData.get(way).poke(0.U)
          lookup.bits.wayMask.get(way).poke(false.B)
          lookup.bits.wayData.get(way).poke(0.U)
        }
        dut.reset.poke(true.B)
        dut.clock.step(4)
        dut.reset.poke(false.B)

        // Fill all slots without allowing an SRAM drain.
        write.valid.poke(true.B)
        for (index <- 0 until 4) {
          write.bits.setIdx.poke(index.U)
          write.bits.wayData.get(0).poke((index + 1).U)
          dut.clock.step()
        }
        dut.io.full(0).expect(true.B)

        // Drain slot zero, then refill it while blocked. PLRU now selects a
        // different slot than the priority drain would select on the next miss.
        write.valid.poke(false.B)
        drain.ready.poke(true.B)
        drain.valid.expect(true.B)
        drain.bits.setIdx.expect(0.U)
        written(0) = drain.bits.wayData.get(0).peek().litValue.toInt
        dut.clock.step()
        drain.ready.poke(false.B)
        write.valid.poke(true.B)
        write.bits.setIdx.poke(4.U)
        write.bits.wayData.get(0).poke(5.U)
        dut.io.full(0).expect(false.B)
        dut.clock.step()

        // A full miss can reuse the slot just drained, preserving the other
        // dirty victim. Legacy mode loses set two despite having that capacity.
        write.bits.setIdx.poke(5.U)
        write.bits.wayData.get(0).poke(6.U)
        drain.ready.poke(true.B)
        dut.io.full(0).expect(true.B)
        dut.io.overwrite(0).expect(true.B)
        drain.bits.setIdx.expect(4.U)
        drain.bits.wayData.get(0).expect(5.U)
        written(4) = 5
        dut.clock.step()
        write.valid.poke(false.B)
        for (_ <- 0 until 5) {
          if (drain.valid.peek().litToBoolean) {
            written(drain.bits.setIdx.peek().litValue.toInt) = drain.bits.wayData.get(0).peek().litValue.toInt
          }
          dut.clock.step()
        }
        drain.valid.expect(false.B)
        val expected = (0 until 6).map(index => index -> (index + 1)).toMap
        assert(written.toMap == (if (reuse) expected else expected - 2))
        lookup.valid.poke(true.B)
        lookup.bits.setIdx.poke(2.U)
        dut.io.lookupResp(0).valid.expect(reuse.B)
        if (reuse) dut.io.lookupResp(0).bits.wayData.get(0).expect(3.U)

        // With no drain and every slot dirty, the original non-backpressured
        // overflow policy still applies in both modes.
        lookup.valid.poke(false.B)
        drain.ready.poke(false.B)
        write.valid.poke(true.B)
        for (index <- 0 until 4) {
          write.bits.setIdx.poke(index.U)
          write.bits.wayData.get(0).poke((index + 11).U)
          dut.clock.step()
        }
        dut.io.full(0).expect(true.B)
        write.bits.setIdx.poke(6.U)
        write.bits.wayData.get(0).poke(17.U)
        dut.io.overwrite(0).expect(true.B)
        dut.clock.step()
        write.valid.poke(false.B)
        drain.ready.poke(true.B)
        val pending = (0 until 4).map { _ =>
          drain.valid.expect(true.B)
          val set = drain.bits.setIdx.peek().litValue.toInt
          drain.bits.wayData.get(0).expect((set + 11).U)
          dut.clock.step()
          set
        }
        drain.valid.expect(false.B)
        assert(pending.distinct.size == 4 && pending.contains(6))
      }
    }
  }
}
