package icp

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import xscache.icp.IcpOwnerArray

class IcpOwnerArrayTest extends AnyFlatSpec with ChiselSim {
  behavior of "IcpOwnerArray"

  it should "bind ownership to the selected way, forward writes and clear old groups on flush" in {
    simulate(new IcpOwnerArray(4, 4)) { dut =>
      dut.io.read.valid.poke(false.B)
      dut.io.read.bits.poke(0.U)
      dut.io.write.valid.poke(false.B)
      dut.io.write.bits.set.poke(0.U)
      dut.io.write.bits.wayOH.poke(0.U)
      dut.io.write.bits.owned.poke(false.B)
      dut.io.flush.poke(false.B)
      dut.clock.step()

      def read(set: Int, expected: Int): Unit = {
        dut.io.read.valid.poke(true.B)
        dut.io.read.bits.poke(set.U)
        dut.clock.step()
        dut.io.read.valid.poke(false.B)
        dut.io.row.expect(expected.U)
      }
      def write(set: Int, way: Int, owned: Boolean): Unit = {
        dut.io.write.valid.poke(true.B)
        dut.io.write.bits.set.poke(set.U)
        dut.io.write.bits.wayOH.poke((1 << way).U)
        dut.io.write.bits.owned.poke(owned.B)
        dut.clock.step()
        dut.io.write.valid.poke(false.B)
      }

      read(1, 0)
      write(1, 2, true)
      read(1, 4)
      dut.io.read.valid.poke(true.B)
      dut.io.read.bits.poke(1.U)
      write(1, 0, true)
      dut.io.read.valid.poke(false.B)
      dut.io.row.expect(5.U)
      write(1, 2, false)
      read(1, 1)
      dut.io.flush.poke(true.B)
      dut.clock.step()
      dut.io.flush.poke(false.B)
      read(1, 0)
      write(1, 3, true)
      read(1, 8)
      read(2, 0)
    }
  }
}
