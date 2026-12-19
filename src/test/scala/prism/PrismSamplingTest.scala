package prism

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import xscache.prism._

class PrismSamplingTest extends AnyFlatSpec with ChiselSim {
  behavior of "PrismSampling"

  it should "abort the untrained closing demand exactly once when resize fails" in {
    simulate(new PrismSampling(interval = 8, windowLength = 1)) { dut =>
      dut.io.restart.poke(false.B)
      dut.io.start.valid.poke(true.B)
      dut.io.start.bits.poke(true.B)
      dut.io.demand.valid.poke(false.B)
      dut.io.proceed.ready.poke(false.B)
      dut.io.resize.ready.poke(false.B)
      dut.io.resized.valid.poke(false.B)
      dut.io.resized.bits.poke(false.B)
      dut.io.complete.valid.poke(false.B)
      dut.io.complete.bits.sequence.poke(1.U)
      dut.io.complete.bits.failed.poke(true.B)
      dut.io.complete.bits.markovAccepted.poke(3.U)
      dut.io.complete.bits.eviction.poke(false.B)
      dut.io.complete.bits.aborted.poke(false.B)
      dut.clock.step()
      dut.io.start.valid.poke(false.B)
      dut.io.demand.bits.useful.poke(false.B)
      dut.io.demand.bits.llcHitPrefix.poke(0.U)
      dut.io.demand.bits.llcLoadPrefix.poke(0.U)
      dut.io.demand.valid.poke(true.B)
      dut.clock.step()
      dut.io.demand.valid.poke(false.B)
      dut.io.proceed.valid.expect(true.B)
      dut.io.proceed.ready.poke(true.B)
      dut.clock.step()
      dut.io.proceed.ready.poke(false.B)
      dut.io.complete.valid.poke(true.B)
      dut.clock.step()
      dut.io.complete.valid.poke(false.B)
      dut.io.demand.bits.llcHitPrefix.poke(2.U)
      dut.io.demand.bits.llcLoadPrefix.poke(4.U)
      dut.io.demand.valid.poke(true.B)
      dut.clock.step()
      dut.io.demand.valid.poke(false.B)
      var cycles = 0
      while (!dut.io.resize.valid.peek().litToBoolean && cycles < 100) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 100)
      dut.io.resize.ready.poke(true.B)
      dut.clock.step()
      dut.io.resize.ready.poke(false.B)
      dut.clock.step(3)
      dut.io.resized.valid.poke(true.B)
      dut.io.abort.expect(true.B)
      dut.io.proceed.valid.expect(false.B)
      dut.clock.step()
      dut.io.resized.valid.poke(false.B)
      dut.io.abort.expect(false.B)
      dut.io.fault.expect(true.B)
      dut.io.demand.ready.expect(false.B)
      dut.io.allocation.markovWays.expect(8.U)
      dut.io.allocation.patWays.expect(0.U)
      dut.clock.step(5)
      dut.io.proceed.valid.expect(false.B)
    }
  }

  it should "close before current training and wait for every requested allocation" in {
    simulate(new PrismSampling(interval = 8, windowLength = 3)) { dut =>
      dut.io.restart.poke(false.B)
      dut.io.start.valid.poke(false.B)
      dut.io.start.bits.poke(true.B)
      dut.io.demand.valid.poke(false.B)
      dut.io.proceed.ready.poke(false.B)
      dut.io.complete.valid.poke(false.B)
      dut.io.complete.bits.sequence.poke(0.U)
      dut.io.complete.bits.failed.poke(false.B)
      dut.io.complete.bits.markovAccepted.poke(0.U)
      dut.io.complete.bits.eviction.poke(false.B)
      dut.io.complete.bits.aborted.poke(false.B)
      dut.io.resize.ready.poke(false.B)
      dut.io.resized.valid.poke(false.B)
      dut.io.resized.bits.poke(true.B)
      dut.clock.step()
      dut.io.start.valid.poke(true.B)
      dut.io.start.ready.expect(true.B)
      dut.clock.step()
      dut.io.start.valid.poke(false.B)

      var index = 0
      val snapshots = collection.mutable.ArrayBuffer.empty[Seq[BigInt]]
      def demand(useful: Boolean, failed: Boolean, queued: Int): Unit = {
        dut.io.demand.ready.expect(true.B)
        dut.io.demand.valid.poke(true.B)
        dut.io.demand.bits.useful.poke(useful.B)
        dut.io.demand.bits.llcHitPrefix.poke((index * 2).U)
        dut.io.demand.bits.llcLoadPrefix.poke((index * 4).U)
        dut.clock.step()
        dut.io.demand.valid.poke(false.B)
        var wait = 0
        while (!dut.io.proceed.valid.peek().litToBoolean && wait < 30) {
          if (dut.io.window.valid.peek().litToBoolean) {
            snapshots += Seq(dut.io.window.bits.llcHits, dut.io.window.bits.llcLoads,
              dut.io.window.bits.useful, dut.io.window.bits.queued, dut.io.window.bits.failed).map(_.peek().litValue)
          }
          if (dut.io.resize.valid.peek().litToBoolean) {
            dut.io.resize.bits.markovWays.expect(1.U)
            dut.io.resize.bits.patWays.expect(2.U)
            dut.clock.step(3)
            dut.io.resize.valid.expect(true.B)
            dut.io.resize.ready.poke(true.B)
            dut.clock.step()
            dut.io.resize.ready.poke(false.B)
            dut.io.proceed.valid.expect(false.B)
            dut.clock.step(3)
            dut.io.proceed.valid.expect(false.B)
            dut.io.resized.valid.poke(true.B)
            dut.clock.step()
            dut.io.resized.valid.poke(false.B)
          } else dut.clock.step()
          wait += 1
        }
        assert(wait < 30)
        dut.io.proceed.ready.poke(true.B)
        dut.clock.step()
        dut.io.proceed.ready.poke(false.B)
        dut.io.complete.valid.poke(true.B)
        dut.io.complete.bits.failed.poke(failed.B)
        dut.io.complete.bits.markovAccepted.poke(queued.U)
        dut.clock.step()
        dut.io.complete.valid.poke(false.B)
        index += 1
      }

      // Four useful decisions enter a three-access window. The fourth prediction is outside it.
      demand(false, true, 3)
      demand(false, false, 3)
      demand(false, false, 3)
      demand(true, true, 6)
      assert(snapshots.toSeq == Seq(Seq(6, 12, 1, 9, 1).map(BigInt(_))))
      dut.io.failedCount.expect(1.U)
      dut.io.sampling.expect(false.B)
      dut.io.allocation.markovWays.expect(1.U)
      dut.io.allocation.patWays.expect(2.U)
      // Failures in the gap survive reopening and enter the next window.
      for (_ <- 0 until 4) demand(false, true, 0)
      demand(false, false, 3)
      dut.io.sampling.expect(true.B)
      dut.io.failedCount.expect(5.U)
      demand(false, false, 3)
      demand(false, false, 3)
      demand(true, false, 6)
      assert(snapshots(1) == Seq(6, 12, 1, 9, 5).map(BigInt(_)))
    }
  }
}
