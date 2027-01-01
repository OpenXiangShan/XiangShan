// SPDX-License-Identifier: MulanPSL-2.0
package xscache.coupledL2.prefetch

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import top.DefaultConfig
import xiangshan.XSTileKey
import xscache.common.BankBitsKey
import xscache.coupledL2.BopOrigin
import xscache.coupledL2.L2ParamKey

class BopPcFilterTest extends AnyFlatSpec with ChiselSim {
  private val config = new DefaultConfig
  private val core   = config(XSTileKey).head
  implicit private val params: Parameters = config.alterPartial {
    case L2ParamKey                    => core.L2CacheParamsOpt.get
    case BankBitsKey                   => 2
    case utility.PerfCounterOptionsKey => utility.PerfCounterOptions(false, false, utility.XSPerfLevel.NORMAL, 0)
  }

  "BopQualityTable" should "apply K10 hysteresis and decay, and bypass secondary bank conflicts" in {
    simulate(new BopQualityTable) { dut =>
      val io = dut.io
      io.keys(0).poke(1.U)
      io.keys(1).poke(65.U)
      io.candidates.poke(3.U)
      io.feedback.valid.poke(true.B)
      io.feedback.bits.owner.poke(65.U)
      io.feedback.bits.useful.poke(false.B)
      dut.clock.step(7)
      io.blocked.expect(0.U)
      dut.clock.step()
      io.blocked.expect(2.U)
      io.keys(0).poke(5.U)
      io.conflict.expect(true.B)
      io.blocked.expect(0.U)
      io.keys(0).poke(1.U)
      io.feedback.bits.useful.poke(true.B)
      dut.clock.step()
      io.blocked.expect(2.U)
      dut.clock.step()
      io.blocked.expect(0.U)
      io.feedback.bits.useful.poke(false.B)
      dut.clock.step(15)
      io.blocked.expect(0.U)
      dut.clock.step()
      io.blocked.expect(2.U)
      dut.clock.step(6)
      // 30 unused, 2 useful decay to 15 and 1. One positive now reopens.
      io.feedback.bits.useful.poke(true.B)
      dut.clock.step()
      io.blocked.expect(0.U)

      // At U=51, 10*U+4 must not wrap to 2 and block a highly useful key.
      io.feedback.bits.owner.poke(1.U)
      dut.clock.step(64 + 27)
      io.feedback.bits.useful.poke(false.B)
      dut.clock.step(2)
      io.blocked.expect(0.U)
    }
  }

  "BopShadowTable" should "settle colliding targets once, including the load on the deadline" in {
    simulate(new BopShadowTable) { dut =>
      val io = dut.io
      io.creditL1.poke(true.B)
      io.lookups.foreach { l =>
        l.line.poke(0.U)
        l.load.poke(false.B)
        l.store.poke(false.B)
        l.l1pf.poke(false.B)
      }
      // All five targets map to set 1. Keep the first owner on a duplicate
      // and discard the fifth distinct target when the set fills.
      val lines = (0 until 5).map(i => (i << 6) ^ i ^ 1)
      io.sample.valid.poke(true.B)
      for ((index, owner) <- Seq(0, 0, 1, 2, 3, 4).zipWithIndex) {
        val line = lines(index)
        io.sample.bits.target.poke((line ^ (line >> 6)).U)
        io.sample.bits.owner.poke(owner.U)
        dut.clock.step()
      }
      io.sample.valid.poke(false.B)
      io.lookups.foreach(_.load.poke(true.B))
      dut.clock.step(1055)
      io.lookups(2).load.poke(false.B)
      io.lookups(3).load.poke(false.B)
      dut.clock.step()
      // At count 4222, the first two banks reach 4224. Later matches are too late.
      io.lookups(2).store.poke(true.B)
      io.lookups(3).l1pf.poke(true.B)
      io.lookups.zip(lines.take(4)).foreach { case (l, line) => l.line.poke(line.U) }
      dut.clock.step()
      for (owner <- Seq(0, 2, 3, 4)) {
        io.feedback.valid.expect(true.B)
        io.feedback.bits.owner.expect(owner.U)
        io.feedback.bits.useful.expect((owner < 3).B)
        dut.clock.step()
      }
      io.feedback.valid.expect(false.B)

      // Insert at load 8188, in bucket 31. Its deadline is load 12160
      // (3968 after wrap), 993 cycles away at four loads per cycle.
      dut.reset.poke(true.B)
      dut.clock.step()
      dut.reset.poke(false.B)
      io.lookups.foreach { l =>
        l.line.poke(0.U)
        l.load.poke(true.B)
        l.store.poke(false.B)
        l.l1pf.poke(false.B)
      }
      dut.clock.step(2047)
      io.lookups.foreach(_.load.poke(false.B))
      io.sample.valid.poke(true.B)
      io.sample.bits.target.poke(1.U)
      io.sample.bits.owner.poke(7.U)
      dut.clock.step()
      io.sample.valid.poke(false.B)
      io.lookups.foreach(_.load.poke(true.B))
      dut.clock.step(992)
      io.feedback.valid.expect(false.B)
      dut.clock.step()
      io.feedback.valid.expect(true.B)
      io.feedback.bits.owner.expect(7.U)
      io.feedback.bits.useful.expect(false.B)
      dut.clock.step()
      io.feedback.valid.expect(false.B)
    }
  }

  "BopPcFilter" should "keep observing suppressed candidates and recover from L1 prefetch hits" in {
    simulate(new BopPcFilter) { dut =>
      val io = dut.io
      io.enable.poke(true.B)
      io.creditL1.poke(true.B)
      io.origin.poke(BopOrigin.load)
      io.pc.poke(0x7a19a.U)
      io.offsets(0).poke(-5.S)
      io.offsets(1).poke(2.S)
      io.targets(1).poke(0.U)
      io.lookups.foreach { l =>
        l.line.poke(0.U)
        l.load.poke(false.B)
        l.store.poke(false.B)
        l.l1pf.poke(false.B)
      }
      // Repeated predictions of one line coalesce into one observation.
      def predict(line: Int): Unit = {
        io.targets(0).poke(line.U)
        io.candidates.poke(1.U)
        dut.clock.step(512)
        io.candidates.poke(0.U)
      }
      (1 to 8).foreach(predict)
      io.lookups.foreach(_.load.poke(true.B))
      dut.clock.step(1056 + 8)
      io.lookups.foreach(_.load.poke(false.B))
      io.candidates.poke(3.U)
      io.blocked.expect(1.U)
      io.origin.poke(BopOrigin.unknown)
      io.blocked.expect(0.U)
      io.origin.poke(BopOrigin.load)
      io.offsets(0).poke(5.S)
      io.blocked.expect(0.U)
      io.offsets(0).poke(-5.S)
      for (line <- Seq(9, 10)) {
        predict(line)
        io.lookups(0).l1pf.poke(true.B)
        io.lookups(0).line.poke(line.U)
        dut.clock.step(2)
        io.lookups(0).l1pf.poke(false.B)
        io.candidates.poke(1.U)
        io.blocked.expect((if (line == 9) 1 else 0).U)
      }
    }
  }
}
