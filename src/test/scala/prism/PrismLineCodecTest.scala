package prism

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import xscache.prism.PrismLineCodec

class PrismLineCodecTest extends AnyFlatSpec with ChiselSim {
  behavior of "PrismLineCodec"

  for (pat <- Seq(false, true)) {
    it should s"preserve ${if (pat) "PAT" else "Markov"} fields, reject overflow and correct ECC" in {
      simulate(new PrismLineCodec(pat)) { dut =>
        val fullSlots = if (pat) 5 else 7
        val prefixShift = if (pat) 24 else 26
        val tagWidth = if (pat) 48 else 24
        def reference(records: Seq[(BigInt, BigInt, Int, Boolean)], shared: Boolean): BigInt = {
          val fields = collection.mutable.ArrayBuffer.empty[(BigInt, Int)]
          fields += ((if (shared) BigInt(0) else BigInt(1), 1))
          if (shared) {
            fields += ((records.head._1 >> 8, tagWidth - 8))
            fields += ((records.head._2 >> prefixShift, 42 - prefixShift))
          }
          for ((tag, target, age, upper) <- records) {
            fields += ((if (shared) tag & 255 else tag, if (shared) 8 else tagWidth))
            fields += ((if (shared) target & ((BigInt(1) << prefixShift) - 1) else target,
              if (shared) prefixShift else 42))
            if (pat) fields += ((if (upper) BigInt(1) else BigInt(0), 1))
            fields += ((BigInt(1), 1))
            fields += ((BigInt(age), 2))
          }
          var information = BigInt(0)
          var offset = 0
          for ((value, width) <- fields) {
            information |= value << offset
            offset += width
          }
          def hamming(data: BigInt): BigInt = {
            var result = BigInt(0)
            var index = 0
            for (position <- 1 to 255 if (position & (position - 1)) != 0) {
              if (data.testBit(index)) result = result.setBit(position - 1)
              index += 1
            }
            for (check <- Seq(1, 2, 4, 8, 16, 32, 64, 128)) {
              val ones = (1 to 255).count(position =>
                (position & check) != 0 && result.testBit(position - 1))
              if (ones % 2 != 0) result = result.setBit(check - 1)
            }
            if (result.bitCount % 2 != 0) result = result.setBit(255)
            result
          }
          hamming(information & ((BigInt(1) << 247) - 1)) | (hamming(information >> 247) << 256)
        }
        def input(records: Seq[(BigInt, BigInt, Int, Boolean)]): Unit = {
          for (i <- 0 until 12) {
            val present = i < records.size
            val record = if (present) records(i) else (BigInt(0), BigInt(0), 0, false)
            dut.io.records(i).valid.poke(present.B)
            dut.io.records(i).tag.poke(record._1.U)
            dut.io.records(i).target.poke(record._2.U)
            dut.io.records(i).rrpv.poke(record._3.U)
            dut.io.records(i).upperSet.poke(record._4.B)
          }
        }
        def check(records: Seq[(BigInt, BigInt, Int, Boolean)]): Unit = {
          for (i <- 0 until 12) {
            dut.io.decoded(i).valid.expect((i < records.size).B)
            if (i < records.size) {
              dut.io.decoded(i).tag.expect(records(i)._1.U)
              dut.io.decoded(i).target.expect(records(i)._2.U)
              dut.io.decoded(i).rrpv.expect(records(i)._3.U)
              dut.io.decoded(i).upperSet.expect((pat && records(i)._4).B)
            }
          }
        }
        dut.io.stored.poke(0.U)
        val shared = (0 until 12).map(i =>
          ((BigInt(0x1234) << 8) + i, (BigInt(3) << prefixShift) + i * 65, i % 4, i % 2 != 0))
        input(shared)
        dut.io.encodeAccepted.expect(true.B)
        dut.io.encodedShared.expect(true.B)
        val encoded = dut.io.encoded.peek().litValue
        assert(encoded == reference(shared, shared = true))
        dut.io.stored.poke(encoded.U)
        check(shared)
        dut.io.corrected.expect(false.B)
        dut.io.uncorrectable.expect(false.B)
        for (bit <- 0 until 512) {
          dut.io.stored.poke((encoded ^ (BigInt(1) << bit)).U)
          dut.io.corrected.expect(true.B)
          dut.io.uncorrectable.expect(false.B)
          dut.io.repairedBits.expect(encoded.U)
          check(shared)
        }
        for (base <- Seq(0, 16, 128, 256, 320, 510)) {
          dut.io.stored.poke((encoded ^ (BigInt(3) << base)).U)
          dut.io.uncorrectable.expect(true.B)
          for (i <- 0 until 12) dut.io.decoded(i).valid.expect(false.B)
        }
        val full = (0 until fullSlots).map(i =>
          ((BigInt(i + 1) << 12) + i, (BigInt(i + 1) << prefixShift) + i, i % 4, i % 2 != 0))
        input(full)
        dut.io.encodeAccepted.expect(true.B)
        dut.io.encodedShared.expect(false.B)
        assert(dut.io.encoded.peek().litValue == reference(full, shared = false))
        dut.io.stored.poke(dut.io.encoded.peek().litValue.U)
        check(full)
        input(full :+ (BigInt(0xfffff), BigInt(1) << 40, 2, true))
        dut.io.encodeAccepted.expect(false.B)
        input(Seq.empty)
        dut.io.encodeAccepted.expect(true.B)
        dut.io.stored.poke(dut.io.encoded.peek().litValue.U)
        check(Seq.empty)
      }
    }
  }
}
