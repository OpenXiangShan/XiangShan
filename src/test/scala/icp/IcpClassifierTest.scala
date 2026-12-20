package icp

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import xiangshan.mem.prefetch.icp.IcpClassifier

class IcpClassifierTest extends AnyFlatSpec with ChiselSim {
  behavior of "IcpClassifier"

  it should "close each level on its last qualifying event and hold a stalled epoch" in {
    simulate(new IcpClassifier(epochLength = 8)) { dut =>
      dut.io.flush.poke(false.B)
      dut.io.access.valid.poke(false.B)
      dut.io.candidates.ready.poke(false.B)
      dut.io.access.bits.offset.poke(0.U)
      dut.io.access.bits.lgSize.poke(3.U)
      dut.io.access.bits.context.poke(5.U)
      dut.io.access.bits.transaction.poke(2.U)
      dut.io.access.bits.timestamp.poke(0.U)
      def access(pc: Int, level: Boolean, miss: Boolean, useful: Boolean = false): Unit = {
        dut.io.access.bits.pc.poke(pc.U)
        dut.io.access.bits.level.poke(level.B)
        dut.io.access.bits.miss.poke(miss.B)
        dut.io.access.bits.firstBasicHit.poke(useful.B)
        dut.io.access.valid.poke(true.B)
        dut.io.access.ready.expect(true.B)
        dut.clock.step()
        dut.io.access.valid.poke(false.B)
      }
      def result(pc: Int, level: Boolean, successor: Boolean, friendly: Boolean): Unit = {
        dut.clock.step(2)
        dut.io.candidates.valid.expect(true.B)
        dut.io.candidates.bits.pc.expect(pc.U)
        dut.io.candidates.bits.level.expect(level.B)
        dut.io.candidates.bits.context.expect(5.U)
        dut.io.candidates.bits.successor.expect(successor.B)
        dut.io.candidates.bits.friendly.expect(friendly.B)
        dut.io.candidates.bits.last.expect(true.B)
      }

      for (_ <- 0 until 7) access(0x1000, level = true, miss = true)
      for (_ <- 0 until 12) access(0x1000, level = true, miss = false)
      dut.io.completed(1).expect(0.U)
      access(0x1000, level = true, miss = false, useful = true)
      result(0x1000, level = true, successor = false, friendly = true)
      // A new L1 epoch must not change an already presented L2 payload.
      for (_ <- 0 until 8) access(0x2000, level = false, miss = true)
      result(0x1000, level = true, successor = false, friendly = true)
      dut.io.candidates.ready.poke(true.B)
      dut.clock.step()
      dut.io.candidates.ready.poke(false.B)
      result(0x2000, level = false, successor = true, friendly = false)
      dut.io.candidates.ready.poke(true.B)
      dut.clock.step()
      dut.io.candidates.ready.poke(false.B)
      dut.clock.step(2)
      dut.io.candidates.valid.expect(false.B)
      dut.io.completed(0).expect(1.U)
      dut.io.completed(1).expect(1.U)
      dut.io.flush.poke(true.B)
      dut.clock.step()
      dut.io.flush.poke(false.B)
      dut.io.completed(0).expect(0.U)
      dut.io.completed(1).expect(0.U)
    }
  }

  it should "include the 4096th event in the production-sized window" in {
    simulate(new IcpClassifier) { dut =>
      dut.io.flush.poke(false.B)
      dut.io.access.valid.poke(true.B)
      dut.io.candidates.ready.poke(false.B)
      dut.io.access.bits.pc.poke(0x3000.U)
      dut.io.access.bits.level.poke(false.B)
      dut.io.access.bits.offset.poke(0.U)
      dut.io.access.bits.lgSize.poke(3.U)
      dut.io.access.bits.context.poke(1.U)
      dut.io.access.bits.transaction.poke(1.U)
      dut.io.access.bits.timestamp.poke(0.U)
      dut.io.access.bits.miss.poke(true.B)
      dut.io.access.bits.firstBasicHit.poke(false.B)
      dut.clock.step(4095)
      dut.io.completed(0).expect(0.U)
      dut.clock.step()
      dut.io.access.valid.poke(false.B)
      dut.clock.step(2)
      dut.io.completed(0).expect(1.U)
      dut.io.candidates.valid.expect(true.B)
      dut.io.candidates.bits.pc.expect(0x3000.U)
      dut.io.candidates.bits.successor.expect(true.B)
    }
  }
}
