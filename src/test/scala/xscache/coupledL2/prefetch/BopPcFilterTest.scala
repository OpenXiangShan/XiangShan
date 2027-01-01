// SPDX-License-Identifier: MulanPSL-2.0
package xscache.coupledL2.prefetch

import chisel3._
import chisel3.experimental.UnlocatableSourceInfo
import chisel3.simulator.scalatest.ChiselSim
import freechips.rocketchip.diplomacy.{AddressSet, TransferSizes}
import freechips.rocketchip.tilelink._
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import top.DefaultConfig
import xiangshan.XSTileKey
import xscache.common.BankBitsKey
import xscache.coupledL2.{BopOrigin, EdgeInKey, L2ParamKey}

class BopPcFilterTest extends AnyFlatSpec with ChiselSim {
  private val config = new DefaultConfig
  private val core   = config(XSTileKey).head
  private lazy val edge = new TLEdgeIn(
    TLMasterPortParameters.v1(Seq(TLMasterParameters.v1("dcache"))),
    TLSlavePortParameters.v1(
      Seq(TLSlaveParameters.v1(address = Seq(AddressSet(0, (1L << 40) - 1)), supportsGet = TransferSizes(1, 64))),
      beatBytes = 32
    ),
    config,
    UnlocatableSourceInfo
  )
  implicit private val params: Parameters = config.alterPartial {
    case L2ParamKey                    => core.L2CacheParamsOpt.get
    case BankBitsKey                   => 2
    case EdgeInKey                     => edge
    case utility.PerfCounterOptionsKey => utility.PerfCounterOptions(false, false, utility.XSPerfLevel.NORMAL, 0)
  }

  private def sampledSets(bank: Int): Seq[Int] =
    (0 until 1024).filter(s => ((s ^ (s >> 6) ^ (91 * bank)) & 127) == 0)

  private def idle(e: BopSampleEvents): Unit = {
    e.line.set.poke(0.U)
    e.line.way.poke(0.U)
    e.line.clear.poke(false.B)
    e.line.unused.poke(false.B)
    e.line.install.valid.poke(false.B)
    e.line.install.bits.poke(0.U)
    e.line.load.poke(false.B)
    e.line.store.poke(false.B)
    e.line.l1pf.poke(false.B)
    e.merge.valid.poke(false.B)
    e.merge.bits.poke(0.U)
    e.mergeL1.poke(false.B)
  }

  "BopQualityTable" should "saturate at 1 and 63, re-probe and replace only on feedback" in {
    simulate(new BopQualityTable) { dut =>
      val io = dut.io
      def update(key: Int, good: Boolean, n: Int): Unit = {
        io.feedback.bits.owner.poke(key.U)
        io.feedback.bits.useful.poke(good.B)
        dut.clock.step(n)
      }
      // Three tags with the same mixed set and a different set in the same bank.
      val a = 0
      val b = 0x104
      val c = 0x208
      io.keys(0).poke(a.U)
      io.keys(1).poke(b.U)
      io.candidates.poke(3.U)
      io.feedback.valid.poke(true.B)
      update(b, false, 7)
      io.blocked.expect(0.U)
      update(b, false, 1)
      io.blocked.expect(2.U)
      io.keys(0).poke(4.U)
      io.conflict.expect(true.B)
      io.blocked.expect(0.U)
      io.candidates.poke(2.U)
      io.blocked.expect(2.U)
      io.keys(0).poke(a.U)
      io.candidates.poke(3.U)
      update(b, true, 1)
      io.blocked.expect(0.U)
      update(b, false, 60)
      update(b, true, 3)
      io.blocked.expect(2.U)
      update(b, true, 1)
      io.blocked.expect(0.U)
      update(b, true, 8)
      update(b, false, 30)
      io.blocked.expect(0.U)
      update(b, false, 1)
      io.blocked.expect(2.U)
      update(a, false, 8)
      io.blocked.expect(3.U)
      update(b, false, 1)
      io.feedback.valid.poke(false.B)
      io.candidates.poke(1.U)
      dut.clock.step(3)
      io.feedback.valid.poke(true.B)
      io.candidates.poke(3.U)
      update(c, false, 8)
      io.blocked.expect(2.U)
      io.keys(0).poke(c.U)
      io.blocked.expect(3.U)
      update(a, true, 1)
      io.blocked.expect(1.U)
    }
  }

  "BopSampleTable" should "resolve a physical way once and serialize simultaneous merges and evictions" in {
    simulate(new BopSampleTable) { dut =>
      val io = dut.io
      io.creditL1.poke(true.B)
      io.events.foreach(idle)
      def check(owner: Int, good: Boolean): Unit = {
        io.feedback.valid.expect(true.B)
        io.feedback.bits.owner.expect(owner.U)
        io.feedback.bits.useful.expect(good.B)
        dut.clock.step()
      }
      for ((event, bank) <- io.events.zipWithIndex) {
        event.line.set.poke(sampledSets(bank)(7).U)
        event.line.way.poke(bank.U)
        event.line.clear.poke(true.B)
        event.line.install.valid.poke(true.B)
        event.line.install.bits.poke(bank.U)
      }
      dut.clock.step()
      for ((event, bank) <- io.events.zipWithIndex) {
        event.line.unused.poke(true.B)
        event.line.install.bits.poke((bank + 8).U)
        event.merge.valid.poke(true.B)
        event.merge.bits.poke((bank + 4).U)
      }
      dut.clock.step()
      io.events.foreach(idle)
      dut.clock.step()
      for (bank <- 0 until 4) {
        check(bank, false)
        check(bank + 4, true)
      }
      io.feedback.valid.expect(false.B)
      val line = io.events(0).line
      val set = sampledSets(0)(7)
      line.load.poke(true.B)
      line.set.poke((set ^ 1).U)
      dut.clock.step()
      line.set.poke(set.U)
      line.way.poke(1.U)
      dut.clock.step()
      line.way.poke(0.U)
      dut.clock.step(2)
      check(8, true)
      line.load.poke(false.B)
      line.clear.poke(true.B)
      line.unused.poke(true.B)
      dut.clock.step(3)
      io.feedback.valid.expect(false.B)

      // Invalidation retires the sample without negative feedback.
      val e = io.events(1)
      e.line.way.poke(1.U)
      e.line.set.poke(sampledSets(1)(7).U)
      e.line.clear.poke(true.B)
      dut.clock.step()
      e.line.clear.poke(false.B)
      e.line.store.poke(true.B)
      dut.clock.step(3)
      io.feedback.valid.expect(false.B)
      io.creditL1.poke(false.B)
      val pf = io.events(2).line
      pf.way.poke(2.U)
      pf.set.poke(sampledSets(2)(7).U)
      pf.l1pf.poke(true.B)
      dut.clock.step(3)
      io.feedback.valid.expect(false.B)
      pf.l1pf.poke(false.B)
      pf.store.poke(true.B)
      dut.clock.step(2)
      check(10, true)
    }
  }

  "BopPcFilter" should "probe sampled sets, defer cross-page decisions and reopen after a useful hit" in {
    simulate(new BopPcFilter) { dut =>
      val io = dut.io
      io.enable.poke(true.B)
      io.creditL1.poke(true.B)
      io.origin.poke(BopOrigin.load)
      io.pc.poke(0x7a19a.U)
      io.candidates.poke(3.U)
      io.offsets(0).poke(-5.S)
      io.offsets(1).poke(2.S)
      io.targets.foreach { target =>
        target.valid.poke(true.B)
        target.bits.poke(0.U)
      }
      io.events.foreach(idle)
      // Same PC and offsets as the software fold. L1 already carries the
      // folded region PC, so only the origin salt is applied at L2.
      io.owners(0).bits.expect(0x5eb7.U)
      io.owners(1).bits.expect(0x9e71.U)
      io.origin.poke(BopOrigin.stream)
      io.pc.poke(0xdf73.U)
      io.owners(0).bits.expect(0x5ea2.U)
      io.origin.poke(BopOrigin.stride)
      io.owners(1).bits.expect(0x9e5b.U)
      io.origin.poke(BopOrigin.load)
      io.pc.poke(0x7a19a.U)
      val key = io.owners(0).bits.peek().litValue
      val line = io.events(0).line
      line.clear.poke(true.B)
      line.install.valid.poke(true.B)
      line.install.bits.poke(key.U)
      dut.clock.step()
      line.unused.poke(true.B)
      dut.clock.step(8)
      idle(io.events(0))
      dut.clock.step(2)
      for (bank <- 0 until 4) {
        val selected = sampledSets(bank).toSet
        assert(selected.size == 8)
        for (set <- 0 until 1024) {
          io.targets(0).bits.poke(((set << 2) | bank).U)
          io.blocked.expect((if (selected(set)) 0 else 1).U)
          io.owners(0).valid.expect(selected(set).B)
        }
      }
      io.targets(0).valid.poke(false.B)
      io.deferred.expect(1.U)
      io.blocked.expect(0.U)
      io.targets(0).valid.poke(true.B)
      io.targets(0).bits.poke(4.U)
      io.origin.poke(BopOrigin.unknown)
      io.blocked.expect(0.U)
      io.owners(0).valid.expect(false.B)
      io.origin.poke(BopOrigin.load)
      io.offsets(0).poke(5.S)
      io.blocked.expect(0.U)
      io.offsets(0).poke(-5.S)
      io.blocked.expect(1.U)
      io.enable.poke(false.B)
      io.blocked.expect(0.U)
      io.enable.poke(true.B)
      line.l1pf.poke(true.B)
      dut.clock.step(3)
      io.blocked.expect(0.U)

      // A merge alone can recover a blocked key without a resident line.
      line.l1pf.poke(false.B)
      line.clear.poke(true.B)
      line.install.valid.poke(true.B)
      line.install.bits.poke(key.U)
      dut.clock.step()
      line.unused.poke(true.B)
      dut.clock.step(10)
      idle(io.events(0))
      dut.clock.step(2)
      io.blocked.expect(1.U)
      val merge = io.events(3)
      merge.merge.valid.poke(true.B)
      merge.merge.bits.poke(key.U)
      merge.mergeL1.poke(true.B)
      io.creditL1.poke(false.B)
      dut.clock.step(3)
      io.blocked.expect(1.U)
      merge.mergeL1.poke(false.B)
      dut.clock.step()
      idle(merge)
      dut.clock.step(2)
      io.blocked.expect(0.U)
    }
  }

  "PrefetchReqBuffer" should "check the translated set and preserve a coalesced permitted request" in {
    def buffer = {
      utility.Constantin.init(false)
      try new PrefetchReqBuffer
      finally utility.Constantin.init(true)
    }
    simulate(buffer) { dut =>
      val io = dut.io
      io.out.ready.poke(true.B)
      io.in.foreach(_.valid.poke(false.B))
      val in = io.in(0)
      in.bits.needT.poke(false.B)
      in.bits.source.poke(0.U)
      in.bits.issueOffset.poke(2.S)
      in.bits.paddrNoOffset.valid.poke(false.B)
      in.bits.paddrNoOffset.bits.poke(0.U)
      in.bits.owner.get.valid.poke(true.B)
      in.bits.owner.get.bits.poke(0xabcd.U)
      val tlb = io.tlbReq
      tlb.req.ready.poke(true.B)
      tlb.resp.valid.poke(false.B)
      tlb.resp.bits.miss.poke(false.B)
      tlb.resp.bits.pbmt.poke(0.U)
      val excp = tlb.resp.bits.excp.head
      excp.pf.ld.poke(false.B)
      excp.gpf.ld.poke(false.B)
      excp.af.ld.poke(false.B)
      tlb.pmp_resp.mmio.poke(false.B)
      tlb.pmp_resp.ld.poke(false.B)

      def translate(vline: Int, pline: Int, coalesce: Boolean, sampled: Boolean): Unit = {
        in.valid.poke(true.B)
        in.bits.vaddrNoOffset.poke(vline.U)
        in.bits.deferred.get.poke(true.B)
        dut.clock.step()
        in.valid.poke(coalesce.B)
        in.bits.deferred.get.poke(false.B)
        dut.clock.step()
        in.valid.poke(false.B)
        dut.clock.step()
        tlb.req.valid.expect(true.B)
        dut.clock.step()
        tlb.resp.valid.poke(true.B)
        tlb.resp.bits.paddr.head.poke((pline << 6).U)
        dut.clock.step()
        tlb.resp.valid.poke(false.B)
        dut.clock.step()
        io.out.valid.expect((sampled || coalesce).B)
        if (sampled || coalesce) {
          io.out.bits.bopOwner.get.valid.expect(sampled.B)
          io.out.bits.bopOwner.get.bits.expect(0xabcd.U)
        }
        dut.clock.step()
        io.out.valid.expect(false.B)
      }
      translate(64, 0, coalesce = false, sampled = true)
      translate(128, 64, coalesce = false, sampled = false)
      translate(192, 64, coalesce = true, sampled = false)
    }
  }
}
