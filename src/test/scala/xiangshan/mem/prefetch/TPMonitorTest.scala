package xiangshan.mem.prefetch

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import chisel3.util.{Decoupled, PopCount}
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import top.ArgParser
import xiangshan.{XSCoreParamsKey, XSTileKey}
import xiangshan.cache.{PrefetchHitFilter, SourceMetaWriteReq}
import xiangshan.mem.prefetch.temporal._

private class TPHitHarness(implicit p: Parameters) extends Module {
  private val policy = new TPMonitorParam
  private val monitor = Module(new TPMonitor(policy))
  val io = IO(new Bundle {
    val writes = Flipped(Vec(monitor.io.info.loadinfo.size, Decoupled(new SourceMetaWriteReq)))
    val unused = Input(Bool())
    val hits = Output(UInt(3.W))
    val enable = Output(Bool())
  })
  val duplicates = PrefetchHitFilter.duplicates(io.writes.toSeq)
  monitor.io.dynamic := true.B
  monitor.io.info := 0.U.asTypeOf(monitor.io.info)
  for ((w, i) <- io.writes.zipWithIndex) {
    w.ready := true.B
    monitor.io.info.loadinfo(i).hit_pf_in_cache := w.valid && !duplicates(i)
    monitor.io.info.loadinfo(i).hit_source := policy.L1_HW_PREFETCH_TEMPORAL
  }
  monitor.io.info.replinfo.pf_useless := io.unused
  monitor.io.info.replinfo.pf_source_useless := policy.L1_HW_PREFETCH_TEMPORAL
  io.hits := PopCount(monitor.io.info.loadinfo.map(_.hit_pf_in_cache))
  io.enable := monitor.io.enable
}

class TPMonitorTest extends AnyFlatSpec with ChiselSim {
  behavior of "L1 TP accuracy backoff"

  private def testParams: Parameters = {
    val base = ArgParser.parse(Array("--config", "DefaultConfig", "--disable-perf"))._1
    base.alterPartial { case XSCoreParamsKey => base(XSTileKey).head }
  }

  it should "ignore stale ways on idle lanes and back off at 800 unused TP lines per 1000 outcomes" in {
    implicit val config: Parameters = testParams
    simulate(new TPHitHarness) { dut =>
      val io = dut.io
      io.unused.poke(false.B)
      for (w <- io.writes) {
        w.valid.poke(false.B)
        w.bits.idx.poke(2.U)
        w.bits.way_en.poke(1.U)
      }
      val a = io.writes(0)
      val b = io.writes(1)
      b.valid.poke(true.B)
      io.hits.expect(1.U)
      a.valid.poke(true.B)
      io.hits.expect(1.U)
      a.bits.idx.poke(1.U)
      io.hits.expect(2.U)
      a.bits.idx.poke(2.U)
      a.bits.way_en.poke(2.U)
      io.hits.expect(2.U)
      a.valid.poke(false.B)
      a.bits.way_en.poke(1.U)
      // 201 hits and 799 unused lines must finish a healthy window.
      dut.clock.step(201)
      b.valid.poke(false.B)
      io.unused.poke(true.B)
      dut.clock.step(799)
      io.enable.expect(true.B)
      // Even 800 unused lines cannot pause TP before the window closes.
      dut.clock.step(800)
      io.enable.expect(true.B)
      io.unused.poke(false.B)
      b.valid.poke(true.B)
      dut.clock.step(199)
      io.enable.expect(true.B)
      dut.clock.step()
      io.enable.expect(false.B)
      b.valid.poke(false.B)
      dut.clock.step(99999)
      io.enable.expect(false.B)
      dut.clock.step()
      io.enable.expect(true.B)
    }
  }

  it should "count only TP outcomes, carry parallel hits, and reopen after a fixed pause" in {
    implicit val config: Parameters = testParams
    val policy = new TPMonitorParam {
      override val VALIDITY_CHECK_INTERVAL = 10
      override val DISABLE_THRESHOLD = 9
      override val BACK_OFF_INTERVAL = 4
    }
    simulate(new TPMonitor(policy)) { dut =>
      val io = dut.io
      io.dynamic.poke(true.B)
      def sample(hits: Int = 0, unused: Boolean = false, store: Boolean = false,
        source: UInt = policy.L1_HW_PREFETCH_TEMPORAL): Unit = {
        for ((l, i) <- io.info.loadinfo.zipWithIndex) {
          l.hit_pf_in_cache.poke((i < hits).B)
          l.hit_source.poke(source)
        }
        val repl = io.info.replinfo
        repl.hit_pf_in_cache.poke(store.B)
        repl.hit_pf_source_in_cache.poke(source)
        repl.pf_useless.poke(unused.B)
        repl.pf_source_useless.poke(source)
        dut.clock.step()
      }
      for (_ <- 0 until 10) sample(unused = true, source = policy.L1_HW_PREFETCH_LLDP)
      io.enable.expect(true.B)
      for (_ <- 0 until 8) sample(unused = true)
      sample(hits = 2, store = true) // Two close this healthy window, one starts the next.
      io.enable.expect(true.B)
      for (_ <- 0 until 9) sample(unused = true)
      for (_ <- 0 until 4) {
        io.enable.expect(false.B)
        sample(unused = true) // Late outcomes cannot prolong the pause.
      }
      io.enable.expect(true.B)
      for (_ <- 0 until 9) sample(unused = true)
      io.enable.expect(true.B)
      sample(hits = 1)
      io.enable.expect(false.B)
      io.dynamic.poke(false.B)
      for (_ <- 0 until 10) {
        io.enable.expect(true.B)
        sample(unused = true)
      }
      io.dynamic.poke(true.B)
      io.enable.expect(true.B)
      for (_ <- 0 until 8) sample(unused = true)
      sample(hits = 1, unused = true)
      io.enable.expect(false.B)
    }
  }

  it should "discard pending TP requests and release each cooperative owner once across backoff" in {
    implicit val config: Parameters = testParams
    simulate(new TPSender) { dut =>
      val io = dut.io
      val joint = io.joint.get
      val tlb = io.tlb
      val line = 0x80000000L >> 6
      io.flush.poke(false.B)
      io.pause.poke(false.B)
      io.native.valid.poke(false.B)
      io.request.ready.poke(false.B)
      tlb.req.ready.poke(true.B)
      tlb.resp.valid.poke(false.B)
      tlb.resp.bits.miss.poke(false.B)
      tlb.resp.bits.excp.head.pf.ld.poke(false.B)
      tlb.resp.bits.excp.head.af.ld.poke(false.B)
      tlb.resp.bits.excp.head.gpf.ld.poke(false.B)
      io.pmp.ld.poke(false.B)
      io.pmp.mmio.poke(false.B)
      def enqueue(id: Int): Unit = {
        val q = joint.candidate
        q.valid.poke(true.B)
        q.bits.id.poke(id.U)
        q.bits.target.line.poke((line + id).U)
        q.bits.target.alias.poke(0.U)
        q.ready.expect(true.B)
        dut.clock.step()
        q.valid.poke(false.B)
      }
      def drop(ids: Int*): Unit = {
        io.request.valid.expect(false.B)
        tlb.req.valid.expect(false.B)
        val released = joint.drop.filter(_.valid.peek().litToBoolean).map(_.bits.peek().litValue.toInt)
        assert(released.sorted == ids.sorted)
        dut.clock.step()
      }
      enqueue(1)
      tlb.req.valid.expect(true.B)
      enqueue(2)
      tlb.resp.valid.poke(true.B)
      enqueue(3)
      tlb.resp.valid.poke(false.B)
      tlb.req.valid.expect(true.B)
      enqueue(4)
      // Owner 1 is stalled at the L1 output, 2 awaits DTLB and 3/4 are queued.
      io.request.valid.expect(true.B)
      io.request.bits.coopOwner.get.bits.expect(1.U)
      io.pause.poke(true.B)
      io.request.ready.poke(true.B)
      joint.candidate.ready.expect(false.B)
      io.native.ready.expect(false.B)
      drop(1, 2)
      io.pause.poke(false.B) // Even an early override must finish draining.
      drop(3)
      drop(4)
      drop()
      io.paused.expect(false.B)
      tlb.resp.valid.poke(true.B) // Canceled response for owner 2.
      drop()
      tlb.resp.valid.poke(false.B)
      drop()
      enqueue(5)
      tlb.req.valid.expect(true.B)
      dut.clock.step()
      tlb.resp.valid.poke(true.B)
      dut.clock.step()
      tlb.resp.valid.poke(false.B)
      io.pause.poke(true.B)
      drop(5) // Paused during the PMP cycle.
      io.pause.poke(false.B)
      io.native.valid.poke(true.B)
      io.native.bits.coopOwner.get.valid.poke(false.B)
      io.native.bits.target.line.poke(line.U)
      io.native.bits.target.alias.poke(0.U)
      io.native.ready.expect(true.B)
      dut.clock.step()
      io.native.valid.poke(false.B)
      tlb.req.valid.expect(true.B)
      dut.clock.step()
      tlb.resp.valid.poke(true.B)
      dut.clock.step()
      tlb.resp.valid.poke(false.B)
      dut.clock.step()
      io.request.valid.expect(true.B)
      io.request.bits.paddr.expect("h80000000".U)
      io.request.bits.coopOwner.get.valid.expect(false.B)
      dut.clock.step()
      drop()
    }
  }
}
