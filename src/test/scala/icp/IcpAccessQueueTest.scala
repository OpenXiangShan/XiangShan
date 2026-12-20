package icp

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import xiangshan.mem.prefetch.icp._

class IcpAccessQueueTest extends AnyFlatSpec with ChiselSim {
  behavior of "IcpAccessQueue"

  it should "retain source order, lock stalled heads and count only overflowing observations" in {
    simulate(new IcpAccessQueue(Seq(1, 2, 1))) { dut =>
      def zero(data: Data): Unit = data match {
        case value: Bool => value.poke(false.B)
        case value: UInt => value.poke(0.U)
        case value: Aggregate => value.getElements.foreach(zero)
      }
      def clearInputs(): Unit = zero(dut.io.in)
      def offer(source: Int, lane: Int, pc: Int, timestamp: BigInt): Unit = {
        val port = dut.io.in(source)(lane)
        port.valid.poke(true.B)
        port.bits.pc.poke(pc.U)
        port.bits.timestamp.poke(timestamp.U)
      }
      def take(pc: Int): Unit = {
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.pc.expect(pc.U)
        dut.io.out.ready.poke(true.B)
        dut.clock.step()
      }
      clearInputs()
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      offer(0, 0, 10, 10)
      offer(1, 0, 50, 5)
      offer(1, 1, 60, 6)
      offer(2, 0, 51, 5)
      dut.clock.step()
      clearInputs()
      dut.io.out.bits.pc.expect(50.U)
      dut.clock.step()
      offer(0, 0, 1, 0)
      dut.clock.step()
      clearInputs()
      dut.io.out.bits.pc.expect(50.U)
      take(50)
      take(51)
      take(60)
      take(10)
      take(1)
      dut.io.out.valid.expect(false.B)

      dut.io.out.ready.poke(false.B)
      offer(0, 0, 2, 2)
      offer(2, 0, 3, BigInt("fffffffe", 16))
      dut.clock.step()
      clearInputs()
      take(3)
      take(2)

      dut.io.out.ready.poke(false.B)
      for (batch <- 0 until 3) {
        offer(1, 0, 100 + batch * 2, batch * 2)
        offer(1, 1, 101 + batch * 2, batch * 2 + 1)
        dut.clock.step()
      }
      dut.io.dropped(1).expect(2.U)
      offer(1, 0, 106, 6)
      offer(1, 1, 107, 7)
      take(100)
      clearInputs()
      dut.io.dropped(1).expect(3.U)
      Seq(101, 102, 103, 106).foreach(take)
      dut.io.out.valid.expect(false.B)
      dut.io.dropped(0).expect(0.U)
      dut.io.dropped(2).expect(0.U)
    }
  }
}
