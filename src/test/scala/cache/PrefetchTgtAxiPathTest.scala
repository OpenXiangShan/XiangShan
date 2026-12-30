/***************************************************************************************
 * Copyright (c) 2026 Beijing Institute of Open Source Chip (BOSC)
 *
 * XiangShan is licensed under Mulan PSL v2.
 * You can use this software according to the terms and conditions of the Mulan PSL v2.
 * You may obtain a copy of Mulan PSL v2 at:
 *          http://license.coscl.org.cn/MulanPSL2
 *
 * THIS SOFTWARE IS PROVIDED ON AN "AS IS" BASIS, WITHOUT WARRANTIES OF ANY KIND,
 * EITHER EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO NON-INFRINGEMENT,
 * MERCHANTABILITY OR FIT FOR A PARTICULAR PURPOSE.
 *
 * See the Mulan PSL v2 for more details.
 ***************************************************************************************/

package cache

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import freechips.rocketchip.amba.axi4._
import freechips.rocketchip.diplomacy.{AddressSet, IdRange, LazyModule, LazyModuleImp, TransferSizes}
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import zhujiang.{HasZhuJiangAXI4Bridge, PrefetchTgtField, PrefetchTgtKey}
import zhujiang.axi.{AxiParams, ExtAxiBundle}

/** Exercise the real request-field negotiation and adapters, not a copied marker mapping. */
class PrefetchTgtAxiPathHarness(implicit p: Parameters) extends LazyModule {
  val master = AXI4MasterNode(Seq(AXI4MasterPortParameters(
    masters = Seq(AXI4MasterParameters(
      name = "prefetchtgt-path-test", id = IdRange(0, 65), aligned = true, maxFlight = Some(1)
    )),
    requestFields = Seq(PrefetchTgtField())
  )))
  val slave = AXI4SlaveNode(Seq(AXI4SlavePortParameters(
    slaves = Seq(AXI4SlaveParameters(
      address = Seq(AddressSet(BigInt(0), (BigInt(1) << 48) - 1)),
      supportsRead = TransferSizes(1, 64),
      supportsWrite = TransferSizes(1, 64)
    )),
    beatBytes = 32,
    requestKeys = Seq(PrefetchTgtKey)
  )))

  // Data flow is master -> deinterleaver -> yanker -> indexer -> buffer -> slave.
  // Eight bits exercise the same non-narrowing branch as the root's fourteen,
  // without constructing 16384 indexer master descriptions in a unit test.
  slave := AXI4Buffer() := AXI4IdIndexer(8) := AXI4UserYanker() := AXI4Deinterleaver(64) := master

  override lazy val module = new PrefetchTgtAxiPathHarnessImp(this)
}

// The helper belongs on LazyModuleImp, just as on the actual integrated master.
class PrefetchTgtAxiPathHarnessImp(outer: PrefetchTgtAxiPathHarness)
    extends LazyModuleImp(outer) with HasZhuJiangAXI4Bridge {
  private val (source, _) = outer.master.out.head
  private val (sink, _) = outer.slave.in.head
  require(source.params.idBits == 7)
  require(sink.params.idBits == 8)
  require(source.aw.bits.user.lift(PrefetchTgtKey).isDefined, "Master did not negotiate PrefetchTgt")
  require(sink.aw.bits.user.lift(PrefetchTgtKey).isDefined, "An intermediate adapter lost PrefetchTgt")
  require(sink.params.echoFields.isEmpty && sink.params.responseFields.isEmpty)

  val io = IO(new Bundle {
    val zj = Flipped(new ExtAxiBundle(AxiParams(addrBits = 48, idBits = 7, userBits = 1, dataBits = 256)))
    val memory = new AXI4Bundle(sink.params)
  })
  connectZJToAXI4(io.zj, source)
  io.memory <> sink
}

class PrefetchTgtAxiPathTest extends AnyFlatSpec with ChiselSim {
  behavior of "PrefetchTgt through the actual ZhuJiang AXI diplomacy path"

  it should "preserve hint and normal markers, physical addresses, IDs, W order and routed B under stalls" in {
    implicit val p: Parameters = Parameters.empty
    simulate(LazyModule(new PrefetchTgtAxiPathHarness).module) { d =>
      d.io.zj.awvalid.poke(false.B)
      d.io.zj.wvalid.poke(false.B)
      d.io.zj.arvalid.poke(false.B)
      d.io.zj.bready.poke(false.B)
      d.io.zj.rready.poke(true.B)
      d.io.zj.awid.poke(0.U)
      d.io.zj.awaddr.poke(0.U)
      d.io.zj.awlen.poke(0.U)
      d.io.zj.awsize.poke(5.U)
      d.io.zj.awburst.poke(1.U)
      d.io.zj.awlock.poke(0.U)
      d.io.zj.awcache.poke(0.U)
      d.io.zj.awprot.poke(0.U)
      d.io.zj.awqos.poke(0.U)
      d.io.zj.awregion.poke(0.U)
      d.io.zj.awuser.poke(0.U)
      d.io.zj.wdata.poke(0.U)
      d.io.zj.wstrb.poke(0.U)
      d.io.zj.wlast.poke(1.U)
      d.io.zj.wuser.poke(0.U)
      d.io.zj.arid.poke(0.U)
      d.io.zj.araddr.poke(0.U)
      d.io.zj.arlen.poke(0.U)
      d.io.zj.arsize.poke(5.U)
      d.io.zj.arburst.poke(1.U)
      d.io.zj.arlock.poke(0.U)
      d.io.zj.arcache.poke(0.U)
      d.io.zj.arprot.poke(0.U)
      d.io.zj.arqos.poke(0.U)
      d.io.zj.arregion.poke(0.U)
      d.io.zj.aruser.poke(0.U)
      d.io.memory.aw.ready.poke(false.B)
      d.io.memory.w.ready.poke(false.B)
      d.io.memory.ar.ready.poke(true.B)
      d.io.memory.b.valid.poke(false.B)
      d.io.memory.b.bits.id.poke(0.U)
      d.io.memory.b.bits.resp.poke(0.U)
      d.io.memory.r.valid.poke(false.B)
      d.io.memory.r.bits.id.poke(0.U)
      d.io.memory.r.bits.data.poke(0.U)
      d.io.memory.r.bits.resp.poke(0.U)
      d.io.memory.r.bits.last.poke(true.B)
      d.clock.step(2)

      def noRead(): Unit = {
        d.io.memory.ar.valid.expect(false.B)
        d.io.zj.rvalid.expect(false.B)
      }

      def sendWrite(id: Int, addr: BigInt, hint: Boolean, data: BigInt): Unit = {
        val strb = if (hint) BigInt(0) else (BigInt(1) << 32) - 1
        d.io.zj.awid.poke(id.U)
        d.io.zj.awaddr.poke(addr.U)
        d.io.zj.awuser.poke((if (hint) 1 else 0).U)
        d.io.zj.wdata.poke(data.U)
        d.io.zj.wstrb.poke(strb.U)
        var sourceAwDone = false
        var sourceWDone = false
        var sinkAwDone = false
        var sinkWDone = false
        var awStalls = 0
        var wStalls = 0
        var awWasStalled = false
        var wWasStalled = false
        var cycle = 0
        while (!(sourceAwDone && sourceWDone && sinkAwDone && sinkWDone) && cycle < 80) {
          // The hint sends W first; normal writes send AW first. Neither channel
          // waits for the other channel's handshake, and both hold their payload.
          val awValid = !sourceAwDone && cycle >= (if (hint) 3 else 0)
          val wValid = !sourceWDone && cycle >= (if (hint) 0 else 3)
          val awReady = cycle >= 12
          val wReady = cycle >= 16
          d.io.zj.awvalid.poke(awValid.B)
          d.io.zj.wvalid.poke(wValid.B)
          d.io.memory.aw.ready.poke(awReady.B)
          d.io.memory.w.ready.poke(wReady.B)
          noRead()
          d.io.zj.bvalid.expect(false.B)
          if (awWasStalled) d.io.memory.aw.valid.expect(true.B)
          if (wWasStalled) d.io.memory.w.valid.expect(true.B)
          if (d.io.memory.aw.valid.peek().litToBoolean) {
            d.io.memory.aw.bits.user(PrefetchTgtKey).expect(hint.B)
            d.io.memory.aw.bits.id.expect(id.U)
            d.io.memory.aw.bits.addr.expect(addr.U)
            d.io.memory.aw.bits.len.expect(0.U)
            d.io.memory.aw.bits.size.expect(5.U)
            d.io.memory.aw.bits.burst.expect(1.U)
            d.io.memory.aw.bits.lock.expect(0.U)
            d.io.memory.aw.bits.cache.expect(0.U)
            d.io.memory.aw.bits.prot.expect(0.U)
            d.io.memory.aw.bits.qos.expect(0.U)
            if (awReady) {
              assert(!sinkAwDone, "Duplicate downstream AW")
              sinkAwDone = true
            } else awStalls += 1
          }
          if (d.io.memory.w.valid.peek().litToBoolean) {
            d.io.memory.w.bits.data.expect(data.U)
            d.io.memory.w.bits.strb.expect(strb.U)
            d.io.memory.w.bits.last.expect(true.B)
            if (wReady) {
              assert(!sinkWDone, "Duplicate downstream W")
              sinkWDone = true
            } else wStalls += 1
          }
          awWasStalled = d.io.memory.aw.valid.peek().litToBoolean && !awReady
          wWasStalled = d.io.memory.w.valid.peek().litToBoolean && !wReady
          if (awValid && d.io.zj.awready.peek().litToBoolean) sourceAwDone = true
          if (wValid && d.io.zj.wready.peek().litToBoolean) sourceWDone = true
          d.clock.step()
          cycle += 1
        }
        assert(sourceAwDone && sourceWDone && sinkAwDone && sinkWDone, s"Write ID $id did not drain")
        assert(awStalls >= 3 && wStalls >= 3, "The test must actually exercise AW and W backpressure")
        d.io.zj.awvalid.poke(false.B)
        d.io.zj.wvalid.poke(false.B)
        d.clock.step(2)
        d.io.memory.aw.valid.expect(false.B)
        d.io.memory.w.valid.expect(false.B)
      }

      // Retain all three transactions until B; a later normal AW must not inherit
      // the marker. Include both endpoints of the ordinary ID range [0, 64).
      sendWrite(64, BigInt("123480001240", 16), hint = true, data = BigInt(0))
      sendWrite(0, BigInt("234580004080", 16), hint = false, data = BigInt("0123456789abcdef", 16))
      sendWrite(63, BigInt("3456800080c0", 16), hint = false, data = BigInt("fedcba9876543210", 16))

      def returnB(id: Int, resp: Int): Unit = {
        d.io.memory.b.bits.id.poke(id.U)
        d.io.memory.b.bits.resp.poke(resp.U)
        var sinkDone = false
        var sourceDone = false
        var stalled = 0
        var bWasStalled = false
        var cycle = 0
        while (!sourceDone && cycle < 80) {
          d.io.memory.b.valid.poke((!sinkDone).B)
          d.io.zj.bready.poke((cycle >= 10).B)
          noRead()
          d.io.memory.aw.valid.expect(false.B)
          d.io.memory.w.valid.expect(false.B)
          if (bWasStalled) d.io.zj.bvalid.expect(true.B)
          if (d.io.zj.bvalid.peek().litToBoolean) {
            d.io.zj.bid.expect(id.U)
            d.io.zj.bresp.expect(resp.U)
            d.io.zj.buser.expect(0.U)
            if (cycle >= 10) sourceDone = true else stalled += 1
          }
          bWasStalled = d.io.zj.bvalid.peek().litToBoolean && cycle < 10
          if (!sinkDone && d.io.memory.b.ready.peek().litToBoolean) sinkDone = true
          d.clock.step()
          cycle += 1
        }
        assert(sinkDone && sourceDone, s"B for ID $id did not return to the external master")
        assert(stalled >= 3, "The returned B must be checked while stalled")
        d.io.memory.b.valid.poke(false.B)
        d.io.zj.bready.poke(false.B)
        d.clock.step(2)
        d.io.zj.bvalid.expect(false.B)
      }

      // Different IDs may return out of AW order; the reserved hint ID must not
      // be truncated to zero or steal the normal transaction's response slot.
      returnB(0, 0)
      returnB(64, 0)
      returnB(63, 2)
      d.clock.step(4)
      d.io.zj.bvalid.expect(false.B)
      d.io.memory.aw.valid.expect(false.B)
      d.io.memory.w.valid.expect(false.B)
      noRead()
    }
  }
}
