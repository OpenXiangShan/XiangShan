package icp

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import xscache.coupledL2.utils.OverwriteQueue

class IcpOverwriteQueueTest extends AnyFlatSpec with ChiselSim {
  behavior of "OverwriteQueue"

  it should "retain the empty stalled payload and report exactly the overwritten head" in {
    simulate(new OverwriteQueue(UInt(8.W), 2, hasFlow = true)) { dut =>
      dut.io.enq.valid.poke(false.B)
      dut.io.enq.bits.poke(0.U)
      dut.io.deq.ready.poke(false.B)
      dut.clock.step()
      dut.io.enq.valid.poke(true.B)
      dut.io.enq.bits.poke(10.U)
      dut.io.deq.valid.expect(true.B)
      dut.io.deq.bits.expect(10.U)
      dut.io.overwritten.valid.expect(false.B)
      dut.clock.step()
      dut.io.enq.bits.poke(20.U)
      dut.io.deq.bits.expect(10.U)
      dut.clock.step()
      dut.io.enq.bits.poke(30.U)
      dut.io.overwritten.valid.expect(true.B)
      dut.io.overwritten.bits.expect(10.U)
      dut.clock.step()
      dut.io.deq.ready.poke(true.B)
      dut.io.enq.bits.poke(40.U)
      dut.io.deq.bits.expect(20.U)
      dut.io.overwritten.valid.expect(false.B)
      dut.clock.step()
      dut.io.enq.valid.poke(false.B)
      dut.io.deq.bits.expect(30.U)
      dut.clock.step()
      dut.io.deq.bits.expect(40.U)
      dut.clock.step()
      dut.io.deq.valid.expect(false.B)
      dut.io.enq.valid.poke(true.B)
      dut.io.enq.bits.poke(50.U)
      dut.io.deq.bits.expect(50.U)
      dut.io.overwritten.valid.expect(false.B)
      dut.clock.step()
      dut.io.enq.valid.poke(false.B)
      dut.io.deq.valid.expect(false.B)
    }
  }
}
