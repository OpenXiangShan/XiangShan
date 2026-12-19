package prism

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import xscache.openLLC.{OpenLLCParam, OpenLLCParamKey, PrismMetaBank}

class PrismMetaBankTest extends AnyFlatSpec with ChiselSim {
  behavior of "PrismMetaBank"

  private implicit val parameters: Parameters = Parameters.empty.alterPartial {
    case OpenLLCParamKey => OpenLLCParam(ways = 16, sets = 4, banks = 4, fullAddressBits = 48,
      prism = Some(xscache.prism.PrismParams(moduleTestGeometry = true)))
  }

  it should "store metadata in the data array and preserve ordinary port arbitration" in {
    simulate(new PrismMetaBank) { dut =>
      dut.io.command.valid.poke(false.B)
      dut.io.result.ready.poke(false.B)
      dut.io.clear.valid.poke(false.B)
      dut.io.clear.bits.bank.poke(0.U)
      dut.io.clear.bits.set.poke(0.U)
      dut.io.clear.bits.way.poke(15.U)
      dut.io.normalRead.valid.poke(false.B)
      dut.io.normalRead.bits.set.poke(0.U)
      dut.io.normalRead.bits.way.poke(0.U)
      dut.io.normalWrite.valid.poke(false.B)
      dut.io.normalWrite.bits.set.poke(0.U)
      dut.io.normalWrite.bits.way.poke(0.U)
      for (beat <- 0 until 2) dut.io.normalWriteData.data(beat).data.poke(0.U)
      dut.io.markovWays.poke(8.U)
      dut.io.patWays.poke(2.U)
      dut.clock.step(5)
      dut.io.initialized.expect(true.B)

      def waitFor(condition: => Boolean): Unit = {
        var waited = 0
        while (!condition && waited < 80) {
          dut.clock.step()
          waited += 1
        }
        assert(condition, s"transaction did not finish in $waited cycles")
      }

      def start(key: BigInt, target: BigInt, update: Boolean, token: Int, pat: Boolean = false,
                skip: Boolean = false, suppress: Boolean = false): Unit = {
        dut.io.command.bits.key.poke(key.U)
        dut.io.command.bits.target.poke(target.U)
        dut.io.command.bits.pat.poke(pat.B)
        dut.io.command.bits.update.poke(update.B)
        dut.io.command.bits.skip.poke(skip.B)
        dut.io.command.bits.suppress.poke(suppress.B)
        dut.io.command.bits.insertRrpv.poke(2.U)
        dut.io.command.bits.epoch.poke(7.U)
        dut.io.command.bits.token.poke(token.U)
        dut.io.command.valid.poke(true.B)
        waitFor(dut.io.command.ready.peek().litToBoolean)
        dut.clock.step()
        dut.io.command.valid.poke(false.B)
      }

      def finish(hit: Boolean, target: BigInt, changed: Boolean, token: Int): Unit = {
        waitFor(dut.io.result.valid.peek().litToBoolean)
        dut.io.result.bits.hit.expect(hit.B)
        dut.io.result.bits.target.expect(target.U)
        dut.io.result.bits.changed.expect(changed.B)
        dut.io.result.bits.corrupt.expect(false.B)
        dut.io.result.bits.epoch.expect(7.U)
        dut.io.result.bits.token.expect(token.U)
        val savedTarget = dut.io.result.bits.target.peek().litValue
        val savedToken = dut.io.result.bits.token.peek().litValue
        dut.clock.step(3)
        assert(dut.io.result.bits.target.peek().litValue == savedTarget)
        assert(dut.io.result.bits.token.peek().litValue == savedToken)
        dut.io.result.ready.poke(true.B)
        dut.clock.step()
        dut.io.result.ready.poke(false.B)
      }

      val key = (BigInt(0x1234) << 18) | 4
      val target = BigInt(0x7654321)
      start(key, 0, update = false, token = 1)
      finish(hit = false, target = 0, changed = false, token = 1)
      start(key, target, update = true, token = 2)
      finish(hit = false, target = 0, changed = true, token = 2)

      // An ordinary read owns each contested read cycle. Its response is unchanged.
      val ordinary = Seq(BigInt("123456789abcdef", 16), BigInt("fedcba987654321", 16))
      dut.io.normalWrite.valid.poke(true.B)
      for (beat <- 0 until 2) dut.io.normalWriteData.data(beat).data.poke(ordinary(beat).U)
      dut.clock.step()
      dut.io.normalWrite.valid.poke(false.B)
      dut.io.normalRead.valid.poke(true.B)
      start(key, 0, update = false, token = 3)
      dut.clock.step(8)
      dut.io.metadataRead.expect(false.B)
      dut.io.result.valid.expect(false.B)
      for (beat <- 0 until 2) dut.io.normalReadData.data(beat).data.expect(ordinary(beat).U)
      dut.io.normalRead.valid.poke(false.B)
      finish(hit = true, target = target, changed = false, token = 3)

      // Recurrent training succeeds even when non-recurrent updates are suppressed.
      start(key, target, update = true, token = 4, suppress = true)
      waitFor(dut.io.result.valid.peek().litToBoolean)
      dut.io.result.bits.recurrent.expect(true.B)
      finish(hit = true, target = target, changed = true, token = 4)
      start(key, target + 1, update = true, token = 5, suppress = true)
      finish(hit = true, target = target, changed = false, token = 5)

      // Shared PAT aliases retain the resident upper-set bit and replace their target.
      val patKey = (BigInt(0x12345678) << 16) | 8
      dut.io.patWays.poke(1.U)
      start(patKey, target, update = true, token = 6, pat = true)
      finish(hit = false, target = 0, changed = true, token = 6)
      start(patKey | (BigInt(1) << 15), target + 5, update = true, token = 7, pat = true)
      finish(hit = true, target = target, changed = true, token = 7)
      start(patKey, 0, update = false, token = 8, pat = true)
      finish(hit = true, target = target + 5, changed = true, token = 8)

      // Releasing a metadata line makes a subsequent expansion start empty.
      dut.io.clear.bits.set.poke(1.U)
      dut.io.clear.valid.poke(true.B)
      waitFor(dut.io.clear.ready.peek().litToBoolean)
      dut.clock.step()
      dut.io.clear.valid.poke(false.B)
      waitFor(dut.io.clearDone.peek().litToBoolean)
      dut.clock.step()
      start(key, 0, update = false, token = 9)
      finish(hit = false, target = 0, changed = false, token = 9)
    }
  }
}
