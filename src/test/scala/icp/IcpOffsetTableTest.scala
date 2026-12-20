package icp

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import xiangshan.mem.prefetch.icp._

class IcpOffsetTableTest extends AnyFlatSpec with ChiselSim {
  behavior of "IcpOffsetTable"

  it should "preserve level identity, decay saturated rows and apply a strict ten-percent threshold" in {
    simulate(new IcpOffsetTable) { dut =>
      dut.io.context.poke(9.U)
      dut.io.flush.poke(false.B)
      dut.io.request.valid.poke(false.B)
      dut.io.result.ready.poke(false.B)
      dut.clock.step()
      var requestId = 0
      def command(operation: UInt, pc: Int = 0x1000, level: Boolean = false,
                  offset: Int = 0, size: Int = 0, reset: Boolean = false): (Boolean, BigInt) = {
        dut.io.request.valid.poke(true.B)
        dut.io.request.bits.operation.poke(operation)
        dut.io.request.bits.pc.poke(pc.U)
        dut.io.request.bits.level.poke(level.B)
        dut.io.request.bits.offset.poke(offset.U)
        dut.io.request.bits.lgSize.poke(size.U)
        dut.io.request.bits.resetCounts.poke(reset.B)
        dut.io.request.bits.context.poke(9.U)
        dut.io.request.bits.requestId.poke(requestId.U)
        dut.io.request.ready.expect(true.B)
        dut.clock.step()
        dut.io.request.valid.poke(false.B)
        dut.clock.step()
        dut.io.result.valid.expect(true.B)
        dut.io.result.bits.context.expect(9.U)
        dut.io.result.bits.requestId.expect(requestId.U)
        dut.io.result.bits.cancelled.expect(false.B)
        val result = (dut.io.result.bits.hit.peek().litToBoolean, dut.io.result.bits.mask.peek().litValue)
        dut.clock.step(2)
        dut.io.result.valid.expect(true.B)
        dut.io.result.bits.mask.expect(result._2.U)
        dut.io.result.ready.poke(true.B)
        dut.clock.step()
        dut.io.result.ready.poke(false.B)
        requestId += 1
        result
      }
      assert(!command(IcpOffsetOp.query)._1)
      command(IcpOffsetOp.allocate)
      assert(command(IcpOffsetOp.query) == ((true, BigInt(0))))
      for (offset <- 0 until 10) command(IcpOffsetOp.observe, offset = offset)
      assert(command(IcpOffsetOp.query)._2 == 0) // Every count is exactly ten percent.
      command(IcpOffsetOp.observe, offset = 0)
      assert(command(IcpOffsetOp.query)._2 == 1)
      for (_ <- 0 until 13) command(IcpOffsetOp.observe, offset = 0)
      command(IcpOffsetOp.observe, offset = 1)
      command(IcpOffsetOp.observe, offset = 0) // Fifteen triggers decay of all 64 counters.
      assert(command(IcpOffsetOp.query)._2 == 3)
      assert(!command(IcpOffsetOp.query, level = true)._1)
      command(IcpOffsetOp.allocate, level = true)
      command(IcpOffsetOp.observe, level = true, offset = 63)
      assert(command(IcpOffsetOp.query, level = true, size = 0)._2 == (BigInt(1) << 63))
      assert(command(IcpOffsetOp.query, level = true, size = 3)._2 == 0)
      command(IcpOffsetOp.invalidate)
      assert(!command(IcpOffsetOp.query)._1)
      assert(command(IcpOffsetOp.query, level = true)._1)
      command(IcpOffsetOp.allocate, level = true, reset = true)
      assert(command(IcpOffsetOp.query, level = true)._2 == 0)
      for (pc <- 0 until 33) command(IcpOffsetOp.allocate, pc = 0x2000 + pc * 4)
      assert(!command(IcpOffsetOp.query, pc = 0x2000)._1)
      assert(command(IcpOffsetOp.query, pc = 0x2004)._1)
      dut.io.flush.poke(true.B)
      dut.clock.step()
      dut.io.flush.poke(false.B)
      assert(!command(IcpOffsetOp.query, pc = 0x2004)._1)
    }
  }
}
