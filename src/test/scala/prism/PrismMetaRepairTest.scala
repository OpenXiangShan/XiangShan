package prism

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import xscache.prism.PrismMetaLine

class PrismMetaRepairTest extends AnyFlatSpec with ChiselSim {
  behavior of "PRISM metadata ECC repair"

  private def encodeShared(pat: Boolean): BigInt = {
    val targetLowWidth = if (pat) 24 else 26
    val tagWidth = if (pat) 48 else 24
    val fields = collection.mutable.ArrayBuffer[(BigInt, Int)](
      (BigInt(0), 1), (BigInt(0x1234), tagWidth - 8), (BigInt(3), 42 - targetLowWidth))
    for (index <- 0 until 12) {
      fields += ((BigInt(index), 8))
      fields += ((BigInt(index * 65), targetLowWidth))
      if (pat) fields += ((BigInt(index % 2), 1))
      fields += ((BigInt(1), 1))
      fields += ((BigInt(index % 4), 2))
    }
    var information = BigInt(0)
    var offset = 0
    for ((value, width) <- fields) {
      information |= value << offset
      offset += width
    }
    def segment(data: BigInt): BigInt = {
      var stored = BigInt(0)
      var dataIndex = 0
      for (position <- 1 to 255 if (position & (position - 1)) != 0) {
        if (data.testBit(dataIndex)) stored = stored.setBit(position - 1)
        dataIndex += 1
      }
      for (parity <- Seq(1, 2, 4, 8, 16, 32, 64, 128)) {
        val count = (1 to 255).count(position => (position & parity) != 0 && stored.testBit(position - 1))
        if ((count & 1) != 0) stored = stored.setBit(parity - 1)
      }
      if ((stored.bitCount & 1) != 0) stored = stored.setBit(255)
      stored
    }
    segment(information & ((BigInt(1) << 247) - 1)) | (segment(information >> 247) << 256)
  }

  for (pat <- Seq(false, true)) {
    it should s"repair the old ${if (pat) "PAT" else "Markov"} codeword when a logical update overflows" in {
      simulate(new PrismMetaLine) { dut =>
        val encoded = encodeShared(pat)
        val targetLowWidth = if (pat) 24 else 26
        val key = (BigInt(0x123400) << (if (pat) 16 else 18)) | 4
        dut.io.command.valid.poke(false.B)
        dut.io.result.ready.poke(false.B)
        dut.io.read.ready.poke(false.B)
        dut.io.readResult.valid.poke(false.B)
        dut.io.write.ready.poke(false.B)
        dut.io.markovWays.poke(8.U)
        dut.io.patWays.poke(2.U)
        dut.clock.step()
        for ((bit, token) <- Seq(0, 2, 128, 254, 255, 256, 258, 384, 510, 511).zipWithIndex) {
          dut.io.command.bits.key.poke(key.U)
          dut.io.command.bits.target.poke((BigInt(7) << targetLowWidth).U)
          dut.io.command.bits.pat.poke(pat.B)
          dut.io.command.bits.update.poke(true.B)
          dut.io.command.bits.skip.poke(false.B)
          dut.io.command.bits.suppress.poke(false.B)
          dut.io.command.bits.insertRrpv.poke(2.U)
          dut.io.command.bits.epoch.poke(9.U)
          dut.io.command.bits.token.poke(token.U)
          dut.io.command.valid.poke(true.B)
          dut.io.command.ready.expect(true.B)
          dut.clock.step()
          dut.io.command.valid.poke(false.B)
          dut.io.read.valid.expect(true.B)
          dut.clock.step(2)
          dut.io.read.ready.poke(true.B)
          dut.clock.step()
          dut.io.read.ready.poke(false.B)
          dut.io.readResult.bits.valid.poke(true.B)
          dut.io.readResult.bits.bits.poke((encoded ^ (BigInt(1) << bit)).U)
          dut.io.readResult.bits.corrected.poke(false.B)
          dut.io.readResult.bits.corrupt.poke(false.B)
          dut.io.readResult.valid.poke(true.B)
          dut.io.readResult.ready.expect(true.B)
          dut.clock.step()
          dut.io.readResult.valid.poke(false.B)
          dut.io.readResult.bits.bits.poke(0.U)
          dut.clock.step()
          dut.io.write.valid.expect(true.B)
          dut.io.write.bits.bits.expect(encoded.U)
          val savedSet = dut.io.write.bits.address.set.peek().litValue
          val savedWay = dut.io.write.bits.address.way.peek().litValue
          dut.clock.step(5)
          dut.io.write.valid.expect(true.B)
          dut.io.write.bits.bits.expect(encoded.U)
          dut.io.write.bits.address.set.expect(savedSet.U)
          dut.io.write.bits.address.way.expect(savedWay.U)
          dut.io.result.valid.expect(false.B)
          dut.io.write.ready.poke(true.B)
          dut.clock.step()
          dut.io.write.ready.poke(false.B)
          dut.io.write.valid.expect(false.B)
          dut.io.result.valid.expect(true.B)
          dut.io.result.bits.encodeReject.expect(true.B)
          dut.io.result.bits.accepted.expect(false.B)
          dut.io.result.bits.changed.expect(false.B)
          dut.io.result.bits.corrected.expect(true.B)
          dut.io.result.bits.corrupt.expect(false.B)
          dut.io.result.bits.hit.expect(true.B)
          dut.io.result.bits.target.expect((BigInt(3) << targetLowWidth).U)
          dut.io.result.bits.token.expect(token.U)
          dut.clock.step(3)
          dut.io.result.bits.encodeReject.expect(true.B)
          dut.io.result.ready.poke(true.B)
          dut.clock.step()
          dut.io.result.ready.poke(false.B)
        }
      }
    }
  }
}
