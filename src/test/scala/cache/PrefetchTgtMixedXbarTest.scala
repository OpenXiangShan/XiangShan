package cache

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import freechips.rocketchip.amba.axi4._
import freechips.rocketchip.diplomacy.{AddressSet, IdRange, LazyModule, LazyModuleImp, TransferSizes}
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import zhujiang.{HasZhuJiangAXI4Bridge, PrefetchTgtField, PrefetchTgtKey}
import zhujiang.axi.{AxiParams, ExtAxiBundle}

class PrefetchTgtMixedXbarHarness(implicit p: Parameters) extends LazyModule {
  val marked = AXI4MasterNode(Seq(AXI4MasterPortParameters(
    masters = Seq(AXI4MasterParameters("marked", IdRange(0, 65), aligned = true, maxFlight = Some(1))),
    requestFields = Seq(PrefetchTgtField())
  )))
  val plain = AXI4MasterNode(Seq(AXI4MasterPortParameters(
    masters = Seq(AXI4MasterParameters("plain", IdRange(0, 1), aligned = true, maxFlight = Some(1)))
  )))
  val bus = LazyModule(new AXI4Xbar)
  val memory = AXI4SlaveNode(Seq(AXI4SlavePortParameters(
    slaves = Seq(AXI4SlaveParameters(address = Seq(AddressSet(0x80000000L, 0xffffL)),
      supportsRead = TransferSizes(1, 64), supportsWrite = TransferSizes(1, 64))),
    beatBytes = 32, requestKeys = Seq(PrefetchTgtKey)
  )))
  val peripheral = AXI4SlaveNode(Seq(AXI4SlavePortParameters(
    slaves = Seq(AXI4SlaveParameters(address = Seq(AddressSet(0x40000000L, 0xffffL)),
      supportsRead = TransferSizes(1, 64), supportsWrite = TransferSizes(1, 64))), beatBytes = 32
  )))
  bus.node := marked
  bus.node := plain
  memory := bus.node
  peripheral := bus.node
  override lazy val module = new PrefetchTgtMixedXbarHarnessImp(this)
}

class PrefetchTgtMixedXbarHarnessImp(outer: PrefetchTgtMixedXbarHarness)
    extends LazyModuleImp(outer) with HasZhuJiangAXI4Bridge {
  private val (marked, _) = outer.marked.out.head
  private val (plain, _) = outer.plain.out.head
  private val (memPort, _) = outer.memory.in.head
  private val (periPort, _) = outer.peripheral.in.head
  require(marked.aw.bits.user.lift(PrefetchTgtKey).isDefined)
  require(plain.aw.bits.user.lift(PrefetchTgtKey).isEmpty)
  require(memPort.aw.bits.user.lift(PrefetchTgtKey).isDefined)
  require(periPort.aw.bits.user.lift(PrefetchTgtKey).isEmpty)
  val io = IO(new Bundle {
    val marked = Flipped(new ExtAxiBundle(AxiParams(addrBits = 32, idBits = 7, userBits = 1, dataBits = 256)))
    val plain = Flipped(new ExtAxiBundle(AxiParams(addrBits = 32, idBits = 1, userBits = 1, dataBits = 256)))
    val memory = new AXI4Bundle(memPort.params)
    val peripheral = new AXI4Bundle(periPort.params)
  })
  connectZJToAXI4(io.marked, marked)
  connectZJToAXI4(io.plain, plain)
  io.memory <> memPort
  io.peripheral <> periPort
}

class PrefetchTgtMixedXbarTest extends AnyFlatSpec with ChiselSim {
  private def idleSource(p: ExtAxiBundle): Unit = {
    p.awvalid.poke(false.B); p.wvalid.poke(false.B); p.arvalid.poke(false.B)
    p.bready.poke(true.B); p.rready.poke(true.B)
    p.awid.poke(0.U); p.awaddr.poke(0.U); p.awlen.poke(0.U); p.awsize.poke(5.U)
    p.awburst.poke(1.U); p.awlock.poke(0.U); p.awcache.poke(0.U); p.awprot.poke(0.U)
    p.awqos.poke(0.U); p.awregion.poke(0.U); p.awuser.poke(0.U)
    p.wdata.poke(0.U); p.wstrb.poke(0.U); p.wlast.poke(1.U); p.wuser.poke(0.U)
    p.arid.poke(0.U); p.araddr.poke(0.U); p.arlen.poke(1.U); p.arsize.poke(5.U)
    p.arburst.poke(1.U); p.arlock.poke(0.U); p.arcache.poke(0.U); p.arprot.poke(0.U)
    p.arqos.poke(0.U); p.arregion.poke(0.U); p.aruser.poke(0.U)
  }
  private def idleSink(p: AXI4Bundle): Unit = {
    p.aw.ready.poke(true.B); p.w.ready.poke(true.B); p.ar.ready.poke(true.B)
    p.b.valid.poke(false.B); p.b.bits.id.poke(0.U); p.b.bits.resp.poke(0.U)
    p.r.valid.poke(false.B); p.r.bits.id.poke(0.U); p.r.bits.data.poke(0.U)
    p.r.bits.resp.poke(0.U); p.r.bits.last.poke(false.B)
  }

  behavior of "heterogeneous AXI4 optional prefetch fields"
  it should "default absent markers to false and discard unrequested fields without losing marked memory traffic" in {
    implicit val p: Parameters = Parameters.empty
    simulate(LazyModule(new PrefetchTgtMixedXbarHarness).module) { d =>
      idleSource(d.io.marked); idleSource(d.io.plain)
      idleSink(d.io.memory); idleSink(d.io.peripheral)
      for ((source, sink, address, id, marker) <- Seq(
        (d.io.marked, d.io.memory, BigInt(0x80001000L), 64, true),
        (d.io.plain, d.io.memory, BigInt(0x80002000L), 0, false),
        (d.io.marked, d.io.peripheral, BigInt(0x40001000L), 1, true)
      )) {
        source.awaddr.poke(address.U); source.awid.poke(id.U)
        source.awuser.poke((if (marker) 1 else 0).U); source.awvalid.poke(true.B)
        var ticks = 0
        while (!source.awready.peek().litToBoolean && ticks < 20) { d.clock.step(); ticks += 1 }
        source.awready.expect(true.B)
        sink.aw.valid.expect(true.B); sink.aw.bits.addr.expect(address.U)
        sink.aw.bits.user.lift(PrefetchTgtKey).foreach(_.expect(marker.B))
        d.clock.step(); source.awvalid.poke(false.B)
        source.wvalid.poke(true.B)
        ticks = 0
        while (!source.wready.peek().litToBoolean && ticks < 20) { d.clock.step(); ticks += 1 }
        source.wready.expect(true.B); sink.w.valid.expect(true.B)
        d.clock.step(); source.wvalid.poke(false.B)
      }
      // AR must remain unmarked for both classes of source, even though the
      // marked master negotiated the field for its AW envelope transport.
      for ((source, id) <- Seq((d.io.marked, 2), (d.io.plain, 0))) {
        source.arid.poke(id.U); source.araddr.poke("h80003000".U)
        source.arvalid.poke(true.B)
        var ticks = 0
        while (!source.arready.peek().litToBoolean && ticks < 20) { d.clock.step(); ticks += 1 }
        source.arready.expect(true.B)
        d.io.memory.ar.valid.expect(true.B)
        d.io.memory.ar.bits.user(PrefetchTgtKey).expect(false.B)
        d.clock.step(); source.arvalid.poke(false.B)
      }
    }
  }
}
