package icp

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import xscache.icp._

class IcpFillTrackerTest extends AnyFlatSpec with ChiselSim {
  behavior of "IcpFillTracker"

  it should "retain served targets and extract signed values until each target terminates" in {
    simulate(new IcpFillTracker(4, capturePorts = 2, fillPorts = 1, slots = 2, source = 0)) { dut =>
      def zero(data: Data): Unit = data match {
        case value: Bool => value.poke(false.B)
        case value: UInt => value.poke(0.U)
        case value: Aggregate => value.getElements.foreach(zero)
      }
      zero(dut.io.capture)
      zero(dut.io.fill)
      zero(dut.io.extract.bits)
      dut.io.extract.valid.poke(false.B)
      dut.io.descriptor.ready.poke(false.B)
      dut.io.value.ready.poke(false.B)
      dut.io.flush.poke(false.B)
      dut.clock.step()
      for (pair <- 0 until 2) {
        for (port <- 0 until 2) {
          val capture = dut.io.capture(port)
          capture.valid.poke(true.B)
          capture.bits.allocate.poke((pair == 0 && port == 0).B)
          capture.bits.generation.poke(1.U)
          capture.bits.line.poke(100.U)
          capture.bits.context.poke(7.U)
          capture.bits.transaction.poke(9.U)
          capture.bits.target.valid.poke(true.B)
          capture.bits.target.pcTag.poke((pair * 2 + port + 10).U)
          capture.bits.target.offset.poke((pair * 16 + port * 8).U)
          capture.bits.target.sizeValid.poke(true.B)
          capture.bits.target.demand.poke(true.B)
        }
        dut.clock.step()
      }
      dut.io.capture(0).bits.allocate.poke(false.B)
      dut.io.capture(1).valid.poke(false.B)
      dut.clock.step()
      dut.io.capture(0).valid.poke(false.B)
      dut.io.droppedTargets.expect(1.U)

      val bytes = (0 until 64).map(i => if (i == 1) 0x81 else i)
      val line = bytes.zipWithIndex.foldLeft(BigInt(0)) { case (value, (byte, index)) =>
        value | (BigInt(byte) << (8 * index))
      }
      dut.io.fill(0).valid.poke(true.B)
      dut.io.fill(0).bits.generation.poke(1.U)
      dut.io.fill(0).bits.line.poke(100.U)
      dut.io.fill(0).bits.data.poke(line.U)
      dut.io.fill(0).bits.usable.poke(true.B)
      dut.clock.step()
      dut.io.fill(0).valid.poke(false.B)
      var savedGeneration = BigInt(0)
      var savedSlot = BigInt(0)
      for (target <- 0 until 4) {
        var waits = 0
        while (!dut.io.descriptor.valid.peek().litToBoolean && waits < 20) {
          dut.clock.step()
          waits += 1
        }
        assert(waits < 20)
        dut.io.descriptor.bits.pcTag.expect((10 + target).U)
        dut.io.descriptor.bits.token.target.expect(target.U)
        savedGeneration = dut.io.descriptor.bits.token.generation.peek().litValue
        savedSlot = dut.io.descriptor.bits.token.slot.peek().litValue
        dut.clock.step(3)
        dut.io.descriptor.bits.pcTag.expect((10 + target).U)
        dut.io.descriptor.ready.poke(true.B)
        dut.clock.step()
        dut.io.descriptor.ready.poke(false.B)

        val request = dut.io.extract.bits
        request.token.source.poke(0.U)
        request.token.slot.poke(savedSlot.U)
        request.token.generation.poke(savedGeneration.U)
        request.token.target.poke(target.U)
        request.token.context.poke(7.U)
        request.token.transaction.poke(9.U)
        request.contextId.poke(target.U)
        request.contextGeneration.poke(2.U)
        val selected = target match {
          case 0 => Seq(1)
          case 1 => Seq(8, 16)
          case 2 => Seq.empty[Int]
          case 3 => Seq(63)
        }
        request.mask.poke(selected.map(BigInt(1) << _).foldLeft(BigInt(0))(_ | _).U)
        val size = if (target == 0) 0 else 3
        request.lgSize.poke(size.U)
        request.signed.poke((target == 0).B)
        request.cancel.poke(false.B)
        dut.io.extract.valid.poke(true.B)
        dut.io.extract.ready.expect(true.B)
        dut.clock.step()
        dut.io.extract.valid.poke(false.B)
        val legal = selected.filter(offset => offset + (1 << size) <= 64)
        val expected = if (legal.isEmpty) Seq((BigInt(0), false)) else legal.map { offset =>
          val raw = (line >> (offset * 8)) & ((BigInt(1) << ((1 << size) * 8)) - 1)
          val value = if (target == 0) (BigInt(1) << 64) - 127 else raw
          (value, true)
        }
        for (((value, valid), index) <- expected.zipWithIndex) {
          dut.io.value.valid.expect(true.B)
          dut.io.value.bits.value.expect(value.U)
          dut.io.value.bits.valueValid.expect(valid.B)
          dut.io.value.bits.last.expect((index == expected.size - 1).B)
          dut.io.value.bits.contextId.expect(target.U)
          dut.clock.step(2)
          dut.io.value.bits.value.expect(value.U)
          dut.io.value.ready.poke(true.B)
          dut.clock.step()
          dut.io.value.ready.poke(false.B)
        }
        dut.io.value.valid.expect(false.B)
      }
      dut.io.descriptor.valid.expect(false.B)
      dut.io.droppedFills.expect(0.U)
    }
  }
}
