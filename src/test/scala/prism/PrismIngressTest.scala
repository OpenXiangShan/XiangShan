package prism

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import xscache.prism._

class PrismIngressTest extends AnyFlatSpec with ChiselSim {
  behavior of "PrismIngress"

  it should "retain the sampling cutoff through full FIFOs and release it between older and newer observations" in {
    simulate(new PrismIngress(depth = 2)) { dut =>
      dut.io.resetFilter.poke(false.B)
      dut.io.capture.poke(true.B)
      dut.io.startSampling.poke(false.B)
      dut.io.startBefore.poke(false.B)
      dut.io.samplingStart.ready.poke(false.B)
      dut.io.event.ready.poke(false.B)
      for (bank <- 0 until 4) {
        dut.io.llcLoad(bank).poke(false.B)
        dut.io.llcHit(bank).poke(false.B)
        dut.io.demand(bank).valid.poke(true.B)
        dut.io.demand(bank).bits.pc.poke((0x1000 + bank * 4).U)
        dut.io.demand(bank).bits.block.poke((16 + bank).U)
        dut.io.demand(bank).bits.hit.poke(false.B)
        dut.io.demand(bank).bits.useful.poke(false.B)
        dut.io.demand(bank).bits.fetch.poke(false.B)
        dut.io.demand(bank).bits.late.poke(false.B)
        dut.io.mergedDemand(bank).valid.poke(false.B)
        dut.io.eviction(bank).valid.poke(true.B)
        dut.io.eviction(bank).bits.poke((32 + bank).U)
      }
      dut.clock.step(2)
      dut.io.startSampling.poke(true.B)
      dut.io.demandDropped.expect(4.U)
      dut.io.evictionDropped.expect(4.U)
      dut.clock.step()
      dut.io.startSampling.poke(false.B)
      for (bank <- 0 until 4) {
        dut.io.demand(bank).valid.poke(false.B)
        dut.io.eviction(bank).valid.poke(false.B)
      }
      dut.io.event.ready.poke(true.B)
      var lastSequence = BigInt(-1)
      for (index <- 0 until 16) {
        dut.io.event.valid.expect(true.B)
        dut.io.samplingStart.valid.expect(false.B)
        val sequence = dut.io.event.bits.event.sequence.peek().litValue
        assert(sequence > lastSequence)
        lastSequence = sequence
        dut.io.demand(0).valid.poke((index == 4).B)
        dut.clock.step()
      }
      dut.io.demand(0).valid.poke(false.B)
      dut.io.samplingStart.valid.expect(true.B)
      val cutoff = dut.io.samplingStart.bits.peek().litValue
      assert((cutoff & 15) == 15 && cutoff > lastSequence)
      dut.io.event.valid.expect(false.B)
      dut.clock.step(8)
      dut.io.samplingStart.bits.expect(cutoff.U)
      dut.io.samplingStart.ready.poke(true.B)
      dut.clock.step()
      dut.io.samplingStart.valid.expect(false.B)
      dut.io.event.valid.expect(true.B)
      assert(dut.io.event.bits.event.sequence.peek().litValue > cutoff)
      dut.clock.step()
      dut.io.empty.expect(true.B)
      dut.io.capture.poke(false.B)
      dut.io.demand(0).valid.poke(true.B)
      dut.io.eviction(0).valid.poke(true.B)
      dut.io.demandAccepted.expect(0.U)
      dut.clock.step()
      dut.io.empty.expect(true.B)
    }
  }

  it should "start before observations captured in the reset sampling cycle" in {
    simulate(new PrismIngress(depth = 2)) { dut =>
      dut.io.resetFilter.poke(false.B)
      dut.io.capture.poke(true.B)
      dut.io.startSampling.poke(true.B)
      dut.io.startBefore.poke(true.B)
      dut.io.samplingStart.ready.poke(false.B)
      dut.io.event.ready.poke(true.B)
      for (bank <- 0 until 4) {
        dut.io.llcLoad(bank).poke(false.B)
        dut.io.llcHit(bank).poke(false.B)
        dut.io.demand(bank).valid.poke((bank == 0).B)
        dut.io.demand(bank).bits.pc.poke(0x1000.U)
        dut.io.demand(bank).bits.block.poke(4.U)
        dut.io.mergedDemand(bank).valid.poke(false.B)
        dut.io.eviction(bank).valid.poke(false.B)
      }
      dut.clock.step()
      dut.io.startSampling.poke(false.B)
      dut.io.demand(0).valid.poke(false.B)
      dut.io.samplingStart.valid.expect(true.B)
      dut.io.event.valid.expect(false.B)
      dut.io.samplingStart.ready.poke(true.B)
      dut.clock.step()
      dut.io.event.valid.expect(true.B)
      dut.clock.step()
      dut.io.empty.expect(true.B)
    }
  }

  it should "capture ordinary and merged demands in order across wraparound and overflow" in {
    simulate(new PrismDemandQueue(depth = 4)) { dut =>
      dut.io.out.ready.poke(false.B)
      for (port <- 0 until 2) {
        dut.io.in(port).valid.poke(false.B)
        dut.io.in(port).bits.event.pc.poke((0x1000 + port * 4).U)
        dut.io.in(port).bits.event.block.poke((100 + port).U)
        dut.io.in(port).bits.event.hit.poke((port == 0).B)
        dut.io.in(port).bits.event.useful.poke(false.B)
        dut.io.in(port).bits.event.eviction.poke(false.B)
        dut.io.in(port).bits.event.sequence.poke(port.U)
        dut.io.in(port).bits.sample.useful.poke(false.B)
        dut.io.in(port).bits.sample.llcLoadPrefix.poke(0.U)
        dut.io.in(port).bits.sample.llcHitPrefix.poke(0.U)
        dut.io.in(port).bits.fetch.poke(false.B)
        dut.io.in(port).bits.late.poke((port == 1).B)
      }
      dut.clock.step()
      for (port <- 0 until 2) dut.io.in(port).valid.poke(true.B)
      dut.io.accepted.expect(2.U)
      dut.io.dropped.expect(0.U)
      dut.clock.step()
      dut.io.out.bits.event.sequence.expect(0.U)
      for (port <- 0 until 2) dut.io.in(port).bits.event.sequence.poke((2 + port).U)
      dut.clock.step()
      dut.io.out.bits.event.sequence.expect(0.U)
      dut.io.accepted.expect(0.U)
      dut.io.dropped.expect(2.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      // With one free slot, the ordinary request wins and the merge is counted as dropped.
      for (port <- 0 until 2) dut.io.in(port).bits.event.sequence.poke((4 + port).U)
      dut.io.accepted.expect(1.U)
      dut.io.dropped.expect(1.U)
      dut.io.out.bits.event.sequence.expect(1.U)
      dut.io.out.bits.late.expect(true.B)
      dut.clock.step()
      for (port <- 0 until 2) dut.io.in(port).valid.poke(false.B)
      for (sequence <- Seq(2, 3, 4)) {
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.event.sequence.expect(sequence.U)
        dut.io.out.bits.late.expect((sequence == 3).B)
        dut.clock.step()
      }
      dut.io.out.valid.expect(false.B)
      dut.io.in(1).valid.poke(true.B)
      dut.io.in(1).bits.event.sequence.poke(6.U)
      dut.io.accepted.expect(1.U)
      dut.clock.step()
      dut.io.in(1).valid.poke(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.event.sequence.expect(6.U)
      dut.io.out.bits.late.expect(true.B)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
    }
  }

  it should "merge bank events in order and invalidate through the last dropped eviction" in {
    simulate(new PrismIngress(depth = 2)) { dut =>
      dut.io.resetFilter.poke(false.B)
      dut.io.capture.poke(true.B)
      dut.io.startSampling.poke(false.B)
      dut.io.startBefore.poke(false.B)
      dut.io.samplingStart.ready.poke(true.B)
      dut.io.event.ready.poke(false.B)
      for (bank <- 0 until 4) {
        dut.io.demand(bank).valid.poke(false.B)
        dut.io.mergedDemand(bank).valid.poke(false.B)
        dut.io.mergedDemand(bank).bits.pc.poke(0.U)
        dut.io.mergedDemand(bank).bits.block.poke(0.U)
        dut.io.mergedDemand(bank).bits.hit.poke(false.B)
        dut.io.mergedDemand(bank).bits.useful.poke(false.B)
        dut.io.mergedDemand(bank).bits.fetch.poke(false.B)
        dut.io.mergedDemand(bank).bits.late.poke(false.B)
        dut.io.eviction(bank).valid.poke(false.B)
        dut.io.demand(bank).bits.pc.poke((0x1000 + bank * 4).U)
        dut.io.demand(bank).bits.block.poke((16 + bank).U)
        dut.io.demand(bank).bits.hit.poke(true.B)
        dut.io.demand(bank).bits.useful.poke((bank == 0).B)
        dut.io.demand(bank).bits.fetch.poke((bank == 1).B)
        dut.io.demand(bank).bits.late.poke(false.B)
        dut.io.eviction(bank).bits.poke((32 + bank).U)
        dut.io.llcLoad(bank).poke(true.B)
        dut.io.llcHit(bank).poke((bank < 2).B)
      }
      dut.clock.step()
      for (bank <- 0 until 4) {
        dut.io.demand(bank).valid.poke(true.B)
        dut.io.eviction(bank).valid.poke(true.B)
      }
      dut.io.demandAccepted.expect(4.U)
      dut.clock.step()
      val firstSequence = dut.io.event.bits.event.sequence.peek().litValue
      val firstHits = dut.io.event.bits.sample.llcHitPrefix.peek().litValue
      val firstLoads = dut.io.event.bits.sample.llcLoadPrefix.peek().litValue
      dut.clock.step()
      dut.io.event.bits.event.sequence.expect(firstSequence.U)
      dut.io.demandDropped.expect(4.U)
      dut.io.evictionDropped.expect(4.U)
      dut.io.clearFilterThrough.valid.expect(true.B)
      val cutoff = dut.io.clearFilterThrough.bits.peek().litValue
      assert((cutoff & 15) == 14 && cutoff > firstSequence)
      dut.clock.step()
      for (bank <- 0 until 4) {
        dut.io.demand(bank).valid.poke(false.B)
        dut.io.eviction(bank).valid.poke(false.B)
        dut.io.llcLoad(bank).poke(false.B)
        dut.io.llcHit(bank).poke(false.B)
      }
      dut.io.event.ready.poke(true.B)
      for (index <- 0 until 16) {
        dut.io.event.valid.expect(true.B)
        dut.io.event.bits.event.sequence.expect((firstSequence + index * 2).U)
        dut.io.event.bits.event.eviction.expect((index % 2 == 1).B)
        if (index % 2 == 0) {
          val round = index / 8
          dut.io.event.bits.sample.llcHitPrefix.expect((firstHits + round * 2).U)
          dut.io.event.bits.sample.llcLoadPrefix.expect((firstLoads + round * 4).U)
        }
        dut.clock.step()
      }
      dut.io.event.valid.expect(false.B)
      dut.io.resetFilter.poke(true.B)
      dut.io.clearFilterThrough.valid.expect(true.B)
      assert((dut.io.clearFilterThrough.bits.peek().litValue & 15) == 15)
      dut.clock.step()
      dut.io.resetFilter.poke(false.B)
      dut.io.clearFilterThrough.valid.expect(false.B)
    }
  }
}
