package xiangshan.mem.prefetch

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

class PrefetchSRAMTest extends AnyFlatSpec with ChiselScalatestTester {
  it should "prioritize writes and preserve masked ways across wide synchronous reads" in {
    test(new PrefetchSRAM(UInt(521.W), set = 4, way = 2)) { dut =>
      val read = dut.io.r.req
      val write = dut.io.w.req
      read.valid.poke(false.B)
      write.valid.poke(false.B)
      dut.clock.step()

      def writeRow(set: Int, wayMask: Int, word0: BigInt, word1: BigInt): Unit = {
        write.bits.setIdx.poke(set.U)
        write.bits.waymask.get.poke(wayMask.U)
        write.bits.data(0).poke(word0.U)
        write.bits.data(1).poke(word1.U)
        write.valid.poke(true.B)
        write.ready.expect(true.B)
        dut.clock.step()
        write.valid.poke(false.B)
      }

      val low = (BigInt(1) << 520) | 15
      val high = (BigInt(1) << 400) | 19
      val replacement = (BigInt(1) << 480) | 51
      writeRow(1, 3, low, high)
      read.bits.setIdx.poke(1.U)
      read.valid.poke(true.B)
      read.ready.expect(true.B)
      dut.clock.step()
      dut.io.r.resp.data(0).expect(low.U)
      dut.io.r.resp.data(1).expect(high.U)

      // The pending read of row 1 waits for a write to another row and then
      // for a write to its own row. The returned row must include that update.
      write.valid.poke(true.B)
      read.ready.expect(false.B)
      writeRow(2, 3, high, low)
      write.valid.poke(true.B)
      read.ready.expect(false.B)
      writeRow(1, 2, low, replacement)
      read.ready.expect(true.B)
      dut.clock.step()
      dut.io.r.resp.data(0).expect(low.U)
      dut.io.r.resp.data(1).expect(replacement.U)
      read.bits.setIdx.poke(2.U)
      dut.clock.step()
      dut.io.r.resp.data(0).expect(high.U)
      dut.io.r.resp.data(1).expect(low.U)
    }
  }
}
