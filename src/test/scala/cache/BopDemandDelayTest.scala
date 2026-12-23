// SPDX-License-Identifier: MulanPSL-2.0
package cache

import chisel3._
import chisel3.experimental.UnlocatableSourceInfo
import chisel3.simulator.scalatest.ChiselSim
import freechips.rocketchip.diplomacy.AddressSet
import freechips.rocketchip.diplomacy.TransferSizes
import freechips.rocketchip.tilelink._
import org.chipsalliance.cde.config.Config
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import utility.MemReqSource
import utility.PerfCounterOptions
import utility.PerfCounterOptionsKey
import utility.XSPerfLevel
import xscache.coupledL2.L1Param
import xscache.coupledL2.L2Param
import xscache.coupledL2.L2ParamKey
import xscache.coupledL2.prefetch._

private class DemandSampleHarness(implicit p: Parameters) extends Module {
  val feedback = IO(Input(new PrefetchFeedbackBundle))
  val sample   = IO(Output(new BopDemandSample))
  sample.observe(feedback)
}

class BopDemandDelayTest extends AnyFlatSpec with ChiselSim {
  implicit private val params: Parameters = new Config((_, _, _) => {
    case L2ParamKey =>
      L2Param(clientCaches = Seq(L1Param(vaddrBitsOpt = Some(44))), prefetch = Seq(BOPParameters()))
    case xscache.common.BankBitsKey => 2
    case xscache.coupledL2.EdgeInKey =>
      val master = TLMasterParameters.v1(name = "L1")
      val slave  = TLSlaveParameters.v1(Seq(AddressSet(0, (BigInt(1) << 48) - 1)), supportsGet = TransferSizes(1, 64))
      new TLEdgeIn(
        TLMasterPortParameters.v1(Seq(master)),
        TLSlavePortParameters.v1(Seq(slave), 32),
        Parameters.empty,
        UnlocatableSourceInfo
      )
    case PerfCounterOptionsKey => PerfCounterOptions(false, false, XSPerfLevel.VERBOSE, 0)
  })

  "Dynamic-C" should "filter directory lookups independently of completed CPU misses" in {
    simulate(new DemandSampleHarness) { dut =>
      val dir  = dut.feedback.dirResult
      val data = dut.feedback.dataRefill
      dir.valid.poke(true.B)
      dir.bits.replacerInfo.channel.poke(1.U)
      dir.bits.meta.prefetch.get.poke(true.B)
      dir.bits.meta.prefetchSrc.get.poke(PfSource.BOP.id.U)
      for (
        src <- Seq(
          MemReqSource.CPULoadData,
          MemReqSource.CPUStoreData,
          MemReqSource.CPUAtomicData,
          MemReqSource.L1DataPrefetch,
          MemReqSource.Prefetch2L2BOP,
          MemReqSource.PTW,
          MemReqSource.CPUInst
        )
      ) {
        val cpu = Set(MemReqSource.CPULoadData, MemReqSource.CPUStoreData, MemReqSource.CPUAtomicData).contains(src)
        dir.bits.replacerInfo.reqSource.poke(src.id.U)
        dir.bits.hit.poke(false.B)
        dut.sample.miss.expect(cpu.B)
        dut.sample.bopHit.expect(false.B)
        dir.bits.hit.poke(true.B)
        dut.sample.miss.expect(false.B)
        dut.sample.bopHit.expect(cpu.B)
      }
      dir.bits.replacerInfo.reqSource.poke(MemReqSource.CPULoadData.id.U)
      dir.bits.meta.prefetchSrc.get.poke(PfSource.SMS.id.U)
      dut.sample.bopHit.expect(false.B)
      dir.bits.meta.prefetchSrc.get.poke(PfSource.BOP.id.U)
      dir.bits.meta.prefetch.get.poke(false.B)
      dut.sample.bopHit.expect(false.B)
      dir.bits.hit.poke(false.B)
      dir.bits.replacerInfo.channel.poke(2.U)
      dut.sample.miss.expect(false.B)
      dir.bits.replacerInfo.channel.poke(1.U)
      dir.valid.poke(false.B)
      dut.sample.miss.expect(false.B)

      data.bits.latency.poke(173.U)
      for (valid <- Seq(false, true); demand <- Seq(false, true); clean <- Seq(false, true)) {
        data.valid.poke(valid.B)
        data.bits.isDemand.poke(demand.B)
        data.bits.isCleanCpuMiss.poke(clean.B)
        dut.sample.refill.valid.expect((valid && demand && clean).B)
      }
      dut.sample.refill.bits.expect(173.U)
    }
  }

  it should "apply hysteresis, the EWMA and all nine delay levels at phase boundaries" in {
    simulate(new BopDelayPolicy) { dut =>
      val io = dut.io
      io.mode.poke(3.U)
      io.csr.poke(0.U)
      io.refillLatency.poke(176.U)
      io.miss.poke(false.B)
      io.train.poke(false.B)
      io.phaseEnd.poke(false.B)

      def clearSamples(): Unit =
        for (sample <- io.demand) {
          sample.miss.poke(false.B)
          sample.bopHit.poke(false.B)
          sample.refill.valid.poke(false.B)
          sample.refill.bits.poke(0.U)
        }

      def resetPolicy(): Unit = {
        clearSamples()
        dut.reset.poke(true.B)
        dut.clock.step(2)
        dut.reset.poke(false.B)
        io.delay.expect(300.U)
        io.dynamic.expect(false.B)
      }

      // One training acceptance per phase. Directory traffic keeps arriving
      // while training is stalled, including on the phase-end cycle.
      def phase(misses: Int, hits: Int, latencies: Seq[Int] = Seq(100)): Unit = {
        val old = io.delay.peek().litValue
        io.train.poke(true.B)
        dut.clock.step()
        io.train.poke(false.B)
        val total = misses + hits
        for (base <- 0 until math.max(total, 1) by io.demand.size) {
          val last = base + io.demand.size >= total
          for ((sample, bank) <- io.demand.zipWithIndex) {
            val index = base + bank
            sample.miss.poke((index < misses).B)
            sample.bopHit.poke((index >= misses && index < total).B)
            if (last && bank < latencies.size) {
              sample.refill.valid.poke(true.B)
              sample.refill.bits.poke(latencies(bank).U)
            }
          }
          io.phaseEnd.poke(last.B)
          io.delay.expect(old.U)
          dut.clock.step()
        }
        io.phaseEnd.poke(false.B)
        clearSamples()
      }

      resetPolicy()
      phase(3, 7)
      io.delay.expect(300.U)
      io.dynamic.expect(false.B)
      io.demand(3).refill.valid.poke(true.B)
      io.demand(3).refill.bits.poke(140.U)
      dut.clock.step()
      clearSamples()
      phase(1, 2, Seq.empty)
      // The closed phase seeded 100. An early refill of 140 updates it to
      // 102.5, rounded to 103. K = 5 gives a reduction of 123 cycles.
      io.delay.expect(177.U)
      resetPolicy()
      phase(1, 2, Seq(80, 240, 250)) // 80 -> 90 -> 100 in bank order
      io.dynamic.expect(true.B)
      io.delay.expect(175.U)
      for (m <- 32 to 48) {
        phase(m, 128 - m)
        val k = math.round(8 * (8.0 * m / 128 - 2))
        io.dynamic.expect(true.B)
        io.delay.expect((300 - 25 * k).U)
      }
      phase(1, 4)
      io.dynamic.expect(false.B)
      phase(3, 7)
      io.dynamic.expect(false.B)
      phase(1, 2)
      io.dynamic.expect(true.B)
      phase(0, 0)
      io.delay.expect(300.U)
      io.dynamic.expect(false.B)
      phase(3, 7)
      io.delay.expect(225.U)
      phase(1, 0, Seq.empty)
      io.delay.expect(300.U)
      io.dynamic.expect(false.B)
      phase(1, 0, Seq(84))
      io.delay.expect(99.U)
      phase(1, 2, Seq(99))
      io.delay.expect(174.U) // round 5 * (300 - 99) / 8 to 126
      io.csr.poke(657.U)
      for (mode <- 0 to 3) {
        io.mode.poke(mode.U)
        io.dynamic.expect(false.B)
        io.delay.expect(657.U)
      }
      io.csr.poke(0.U)
      io.delay.expect(174.U)
      resetPolicy()
      phase(1, 0, Seq(1))
      io.delay.expect(64.U)
      phase(1, 0, Seq(65535))
      io.delay.expect(300.U)

      io.mode.poke(0.U)
      io.delay.expect(0.U)
      io.mode.poke(1.U)
      io.delay.expect(176.U)
      io.mode.poke(2.U)
      io.delay.expect(0.U)
      io.miss.poke(true.B)
      phase(0, 0)
      io.delay.expect(176.U)
    }
  }
}
