package xiangshan.mem.prefetch

import chisel3._
import chisel3.util._
import chisel3.simulator.scalatest.ChiselSim
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import top.ArgParser
import utility.MemReqSource
import xiangshan.{XSCoreParamsKey, XSTileKey}
import xiangshan.mem.prefetch.lldp._
import xscache.coupledL2.prefetch.PfSource

/** Real miss/refill, replay, arbitration and translation FSM with a one-cycle identity TLB. */
private class LLDPScanHarness(implicit p: Parameters) extends PrefetchModule {
  val io = IO(new Bundle {
    val train = Input(Bool())
    val miss = Input(Bool())
    val refill = Input(Bool())
    val offset = Input(UInt(6.W))
    val bytes = Input(UInt(512.W))
    val flush = Input(Bool())
    val mode = Input(UInt(2.W))
    val base = Input(UInt(64.W))
    val l2Ready = Input(Bool())
    val deny = Input(Bool())
    val l1 = Valid(UInt(PAddrBits.W))
    val l2 = Valid(UInt(PAddrBits.W))
    val l2Source = Output(UInt(PfSource.pfSourceBits.W))
    val bind = Output(Bool())
    val translated = Valid(UInt(64.W))
  })
  private val pf = Module(new L1LLDPPrefetcher).io
  pf.enable := true.B
  pf.translationFlush := io.flush
  pf.dependenceToTP.ready := true.B
  pf.train := 0.U.asTypeOf(pf.train)
  pf.train.head.valid := io.train
  private val dep = pf.train.head.bits
  private val bfs = io.mode === 0.U
  private val pointer = io.mode === 2.U
  dep.producer := 16.U + io.mode
  dep.consumer := 32.U
  dep.consumerType.size := 3.U
  dep.base.valid := !pointer
  dep.base.bits := io.base
  dep.descriptor.length := Mux(bfs, 3.U, Mux(pointer, 1.U, 2.U))
  dep.descriptor.steps.head.op := Mux(bfs, LLDPReplayOp.Shr, LLDPReplayOp.ShAdd)
  dep.descriptor.steps.head.immediate := Mux(bfs, 6.S, 2.S)
  dep.descriptor.steps.last.op := LLDPReplayOp.ShAdd
  dep.descriptor.steps.last.immediate := 3.S
  pf.prefetch := 0.U.asTypeOf(pf.prefetch)
  pf.demand := 0.U.asTypeOf(pf.demand)
  pf.demand.head.valid := io.miss
  private val demand = pf.demand.head.bits
  demand.info.pc := dep.producer
  demand.info.dataType.size := Mux(pointer, 3.U, 2.U)
  demand.info.dataType.sext := true.B
  demand.load.missAccepted.get := true.B
  demand.load.mshr.get := 1.U
  demand.load.paddr := "h80000000".U | io.offset
  pf.refill := 0.U.asTypeOf(pf.refill)
  pf.refill.valid := io.refill
  pf.refill.bits.readable := true.B
  pf.refill.bits.paddr := "h80000000".U
  pf.refill.bits.mshr := 1.U
  pf.refill.bits.data := io.bytes
  pf.tlb.req.ready := true.B
  pf.tlb.resp.valid := RegNext(pf.tlb.req.fire, false.B)
  pf.tlb.resp.bits := 0.U.asTypeOf(pf.tlb.resp.bits)
  pf.tlb.resp.bits.paddr.head := RegEnable(pf.tlb.req.bits.fullva(PAddrBits - 1, 0), pf.tlb.req.fire)
  io.translated.valid := pf.tlb.req.fire
  io.translated.bits := pf.tlb.req.bits.fullva
  pf.pmp := 0.U.asTypeOf(pf.pmp)
  pf.pmp.mmio := io.deny
  pf.request.ready := true.B
  pf.l2Request.ready := io.l2Ready
  io.l1.valid := pf.request.valid
  io.l1.bits := pf.request.bits.paddr
  io.l2.valid := pf.l2Request.valid
  io.l2.bits := pf.l2Request.bits.addr
  io.l2Source := PfSource.fromMemReqSource(pf.l2Request.bits.source)
  when(pf.l2Request.valid) {
    assert(!pf.request.valid && MemReqSource.isL2Prefetch(pf.l2Request.bits.source))
    assert(!pf.request.bits.coopOwner.get.valid)
  }
  private val joint = pf.cooperation.get
  joint.grant.valid := true.B
  joint.grant.bits := 43.U
  joint.fieldReplay.valid := false.B
  joint.fieldReplay.bits := 0.U.asTypeOf(joint.fieldReplay.bits)
  io.bind := joint.bind.valid
}

class LLDPScanTest extends AnyFlatSpec with ChiselSim {
  "LLDP forward scan" should "send only distinct extra fields to L2 without crossing a line or training TP" in {
    val base = ArgParser.parse(Array("--config", "DefaultConfig", "--disable-perf"))._1
    implicit val config: Parameters = base.alterPartial { case XSCoreParamsKey => base(XSTileKey).head }
    simulate(new LLDPScanHarness) { dut =>
      val io = dut.io
      val origin = BigInt("80004000", 16)
      io.train.poke(false.B)
      io.miss.poke(false.B)
      io.refill.poke(false.B)
      io.flush.poke(false.B)
      io.offset.poke(0.U)
      io.bytes.poke(0.U)
      io.mode.poke(0.U)
      io.deny.poke(false.B)
      io.base.poke(origin.U)
      io.l2Ready.poke(true.B)
      def learn(mode: Int): Unit = {
        io.mode.poke(mode.U)
        io.train.poke(true.B)
        dut.clock.step(3)
        io.train.poke(false.B)
        dut.clock.step(3)
      }
      var binds = 0
      def tick(): Unit = {
        if (io.bind.peek().litToBoolean) binds += 1
        dut.clock.step()
      }
      def refill(offset: Int, width: Int, values: Seq[BigInt]): Unit = {
        val data = values.zipWithIndex.map { case (v, i) =>
          (v & ((BigInt(1) << (8 * width)) - 1)) << (8 * (offset + i * width))
        }.sum
        io.bytes.poke(data.U)
        io.offset.poke(offset.U)
        io.miss.poke(true.B)
        tick()
        io.miss.poke(false.B)
        io.refill.poke(true.B)
        tick()
        io.refill.poke(false.B)
        io.bytes.poke(0.U)
      }
      def checkBatch(primaries: Seq[Int], extras: Seq[Int]): Unit = {
        var l1 = List.empty[BigInt]
        var l2 = List.empty[BigInt]
        var translations = 0
        for (_ <- 0 until 50 + 5 * extras.size) {
          if (io.translated.valid.peek().litToBoolean) translations += 1
          if (io.l1.valid.peek().litToBoolean) l1 :+= io.l1.bits.peek().litValue
          if (io.l2.valid.peek().litToBoolean) {
            io.l2Source.expect(PfSource.LLDPScan.id.U)
            l2 :+= io.l2.bits.peek().litValue
          }
          tick()
        }
        assert(l1 == primaries.map(origin + _))
        assert(l2 == extras.map(origin + _))
        assert(binds == primaries.size)
        assert(translations == extras.size + primaries.size)
        binds = 0
      }
      def check(primary: Int, extras: Seq[Int]): Unit = checkBatch(Seq(primary), extras)
      learn(0)
      refill(16, 4, Seq(512, 1024, 1536, 2048, 2560, 3072))
      check(64, Seq(128, 192, 256, 320))
      refill(52, 4, Seq(1024, 1536, 2048))
      check(128, Seq(192, 256))
      refill(60, 4, Seq(2048))
      check(256, Seq.empty)
      refill(0, 4, Seq(512, 513, 1024, 1025, 0))
      check(64, Seq(128, 0))
      learn(1)
      refill(44, 4, Seq(0, -64, -32, -16, 16))
      check(0, Seq(-256, -128, -64, 64))
      // Replace the inferred SH2ADD base with a scan blocked at the L2 port.
      io.l2Ready.poke(false.B)
      refill(0, 4, Seq(0, 16, 32, 48, 64))
      dut.clock.step(20)
      io.l2.valid.expect(true.B)
      io.base.poke((origin + 4096).U)
      learn(1)
      io.l2Ready.poke(true.B)
      for (_ <- 0 until 24) {
        io.l2.valid.expect(false.B)
        dut.clock.step()
      }
      io.base.poke(origin.U)
      binds = 0
      learn(2)
      refill(40, 8, Seq(origin, origin + 128, origin + 256))
      check(0, Seq(128, 256))
      // Interleave a second primary before the first batch finishes. Both
      // scans must deduplicate against their own primary and history only.
      refill(0, 8, Seq(origin, origin + 64, origin, origin + 128, origin + 64))
      refill(0, 8, Seq(origin + 64, origin, origin + 64, origin + 128, origin))
      checkBatch(Seq(0, 64), Seq(64, 128, 0, 128))

      // A blocked send must be stable, then disappear on translation flush.
      io.l2Ready.poke(false.B)
      refill(24, 8, Seq(origin, origin + 64, origin + 128, origin + 192, origin + 256))
      dut.clock.step(20)
      for (_ <- 0 until 3) {
        io.l2.valid.expect(true.B)
        io.l2.bits.expect((origin + 64).U)
        dut.clock.step()
      }
      io.flush.poke(true.B)
      io.l2.valid.expect(false.B)
      dut.clock.step()
      io.flush.poke(false.B)
      io.l2Ready.poke(true.B)
      io.deny.poke(true.B)
      refill(48, 8, Seq(origin, origin + 64))
      var checks = 0
      for (_ <- 0 until 32) {
        if (io.translated.valid.peek().litToBoolean) checks += 1
        io.l1.valid.expect(false.B)
        io.l2.valid.expect(false.B)
        dut.clock.step()
      }
      assert(checks == 2)
    }
  }

  it should "retain the original L1 replay with degree zero" in {
    val base = ArgParser.parse(Array("--config", "DefaultConfig", "--disable-perf"))._1
    val tile = base(XSTileKey).head
    implicit val config: Parameters = base.alterPartial {
      case XSCoreParamsKey => tile.copy(prefetcher = tile.prefetcher.map {
        case params: L1LLDPParams => params.copy(scanDegree = 0)
        case other => other
      })
    }
    simulate(new LLDPScanHarness) { dut =>
      val io = dut.io
      io.train.poke(true.B)
      io.miss.poke(false.B)
      io.refill.poke(false.B)
      io.flush.poke(false.B)
      io.offset.poke(0.U)
      io.mode.poke(1.U)
      io.bytes.poke((BigInt(16) << 32).U)
      io.base.poke("h80004000".U)
      io.l2Ready.poke(true.B)
      io.deny.poke(false.B)
      dut.clock.step(3)
      io.train.poke(false.B)
      dut.clock.step(3)
      io.miss.poke(true.B)
      dut.clock.step()
      io.miss.poke(false.B)
      io.refill.poke(true.B)
      dut.clock.step()
      io.refill.poke(false.B)
      var requests = 0
      for (_ <- 0 until 32) {
        io.l2.valid.expect(false.B)
        if (io.l1.valid.peek().litToBoolean) {
          io.l1.bits.expect("h80004000".U)
          requests += 1
        }
        dut.clock.step()
      }
      assert(requests == 1)
    }
  }
}
