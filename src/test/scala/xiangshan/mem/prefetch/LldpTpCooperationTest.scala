package xiangshan.mem.prefetch

import chisel3._
import chisel3.util._
import chisel3.simulator.scalatest.ChiselSim
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import top.ArgParser
import xiangshan.{XSCoreParamsKey, XSTileKey}
import xiangshan.mem.prefetch.temporal._

/** One LLDT pair (PCs 16 and 32), one cache way and one MSHR. Drive the
  * actual handshakes rather than writing the predictor's internal state.
  */
private class CooperationHarness(implicit p: Parameters) extends PrefetchModule {
  private val lineBits = PAddrBits - blockOffBits
  val io = IO(new Bundle {
    val enable = Input(Bool())
    val invalidate = Input(Bool())
    val ambiguous = Input(Bool())
    val bind = Input(Bool())
    val grant = Valid(UInt(12.W))
    val id = Input(UInt(12.W))
    val alloc = Input(Bool())
    val duplicate = Input(Bool())
    val resident = Input(Bool())
    val isTP = Input(Bool())
    val send = Input(Bool())
    val fill = Input(Bool())
    val read = Input(Bool())
    val merge = Input(Bool())
    val release = Input(Bool())
    val query = Input(Bool())
    val peek = Input(Bool())
    val pc = Input(UInt(VAddrBits.W))
    val line = Input(UInt(lineBits.W))
    val target = Input(UInt(lineBits.W))
    val second = Input(UInt(lineBits.W))
    val length = Input(UInt(4.W))
    val miss = Input(Bool())
    val data = Input(Bool())
    val field = Input(UInt(9.W))
    val stall = Input(Bool())
    val candidate = Valid(UInt(lineBits.W))
    val owner = Output(UInt(12.W))
    val lookup = Valid(UInt(lineBits.W))
    val lookupHit = Output(Bool())
    val replay = Valid(UInt(64.W))
    val relaxed = Output(Bool())
  })
  private val dut = Module(new LldpTpCooperation)
  dut.io.enable := io.enable
  private val ll = dut.io.lldp
  private val tp = dut.io.tp
  private val cache = dut.io.cache
  private val addr = io.target << blockOffBits
  cache := 0.U.asTypeOf(cache)
  cache.result.valid := io.alloc || io.duplicate || io.resident
  cache.result.bits.owner.valid := !io.resident
  cache.result.bits.owner.bits := io.id
  cache.result.bits.allocated := io.alloc
  cache.result.bits.cacheHit := io.resident
  cache.result.bits.duplicate := io.duplicate || io.resident
  cache.result.bits.paddr := addr
  cache.result.bits.vaddr := addr
  cache.result.bits.consumer := 32.U
  cache.result.bits.isTP := io.isTP
  cache.alloc(0).valid := io.alloc
  cache.sent(0).valid := io.send
  cache.sent(0).bits.paddr := addr
  cache.install.valid := io.fill
  cache.install.bits.readable := true.B
  cache.install.bits.paddr := addr
  cache.install.bits.vaddr := addr
  cache.install.bits.way := 1.U
  cache.loads(0).valid := io.read || io.merge
  cache.loads(0).bits.hit := io.read
  cache.loads(0).bits.missAccepted := io.merge
  cache.loads(0).bits.way := 1.U
  cache.loads(0).bits.paddr := addr
  cache.loads(0).bits.vaddr := addr
  cache.loads(0).bits.pc := io.pc

  ll.relations := 0.U.asTypeOf(ll.relations)
  for (i <- 0 until 2) {
    ll.relations(i).valid := (if (i == 0) !io.invalidate else io.ambiguous)
    ll.relations(i).bits.producerPC := (16 + i).U
    ll.relations(i).bits.consumerPC := 32.U
    ll.relations(i).bits.current := true.B
  }
  ll.invalidate.valid := io.invalidate
  ll.invalidate.bits := 0.U
  ll.bind.valid := io.bind
  ll.bind.bits := 0.U.asTypeOf(ll.bind.bits)
  ll.bind.bits.training := true.B
  ll.bind.bits.origin := io.line
  ll.bind.bits.field := io.field
  io.grant := ll.grant
  ll.drop.valid := io.release
  ll.drop.bits := io.id
  ll.fieldReplay.ready := !io.stall
  io.replay.valid := ll.fieldReplay.valid
  io.replay.bits := ll.fieldReplay.bits.bytes
  io.relaxed := ll.fieldReplay.bits.lane

  tp.peek.ready := true.B
  io.lookup.valid := tp.peek.valid
  io.lookup.bits := tp.peek.bits.line
  io.lookupHit := tp.peek.bits.resident
  tp.drop := 0.U.asTypeOf(tp.drop)
  tp.candidate.ready := true.B
  io.candidate.valid := tp.candidate.valid
  io.candidate.bits := tp.candidate.bits.target.line
  io.owner := tp.candidate.bits.id
  tp.result.valid := io.query
  private val q = tp.result.bits
  q := 0.U.asTypeOf(q)
  q.line := io.line
  q.pc := io.pc
  q.miss := io.miss
  q.producer := io.pc === 16.U
  q.peek := io.peek
  q.resident := io.peek && io.data
  q.fieldValid := true.B
  q.field := io.field
  q.tpData.valid := io.data
  q.tpData.bits := "hfedcba9876543210".U
  q.hit := io.length.orR
  q.replay := !io.peek && io.length.orR
  q.length := io.length
  q.targets(7).line := io.target
  q.targets(4).line := io.second
  q.targets(11).line := io.second + 1.U
}

class LldpTpCooperationTest extends AnyFlatSpec with ChiselSim {
  behavior of "LLDP and TP cooperation"

  it should "sample only accepted weak roleless hits and restore proven streams" in {
    simulate(new TPRoleless) { dut =>
      val io = dut.io
      io.enable.poke(true.B)
      io.accepted.poke(true.B)
      io.hit.poke(true.B)
      io.conf.roles.poke(0.U)
      io.conf.sentEvidence.poke(0.U)
      io.conf.timeliness.poke(32.U)
      for (_ <- 0 until 7) {
        io.skip.expect(true.B)
        dut.clock.step()
      }
      io.accepted.poke(false.B)
      dut.clock.step(2)
      io.accepted.poke(true.B)
      io.stats.sampled.expect(true.B)
      io.skip.expect(false.B)
      dut.clock.step()
      io.skip.expect(true.B)
      io.conf.sentEvidence.poke(3.U)
      io.conf.timeliness.poke(34.U)
      io.stats.restored.expect(true.B)
      io.skip.expect(false.B)
      io.conf.sentEvidence.poke(8.U)
      io.conf.timeliness.poke(40.U)
      io.stats.protectedHit.expect(true.B)
      io.stats.restored.expect(false.B)
      io.conf.sentEvidence.poke(0.U)
      io.conf.roles.poke(1.U)
      io.skip.expect(false.B)
      io.conf.roles.poke(0.U)
      io.hit.poke(false.B)
      io.skip.expect(false.B)
      io.hit.poke(true.B)
      io.enable.poke(false.B)
      io.skip.expect(false.B)
    }
  }

  it should "train from sends, replay fields, predict both edge directions and suppress stale candidates" in {
    val base = ArgParser.parse(Array("--config", "DefaultConfig", "--disable-perf"))._1
    implicit val config: Parameters = base.alterPartial { case XSCoreParamsKey => base(XSTileKey).head }
    simulate(new CooperationHarness) { dut =>
      val io = dut.io
      def step(n: Int = 1): Unit = dut.clock.step(n)
      def pulse(flag: Bool): Unit = {
        flag.poke(true.B)
        step()
        flag.poke(false.B)
      }
      def clear(): Unit = {
        io.enable.poke(false.B)
        step(2)
        io.grant.valid.expect(false.B)
        io.candidate.valid.expect(false.B)
        io.enable.poke(true.B)
        step()
      }
      def bind(origin: Int): Unit = {
        io.line.poke(origin.U)
        io.grant.valid.expect(true.B)
        io.id.poke(io.grant.bits.peek())
        pulse(io.bind)
      }
      def train(origin: Int, target: Int, rejected: Boolean = false): Unit = {
        bind(origin)
        io.target.poke(target.U)
        io.isTP.poke(false.B)
        if (rejected) pulse(io.duplicate)
        else {
          io.send.poke(true.B)
          pulse(io.alloc)
          io.send.poke(false.B)
        }
        step()
        io.lookup.valid.expect((!rejected).B)
        if (!rejected) {
          io.lookup.bits.expect(target.U)
          io.lookupHit.expect(false.B)
        }
        step()
      }
      def query(pc: Int, line: Int, miss: Boolean = true, data: Boolean = false,
                peek: Boolean = false, length: Int = 0): Unit = {
        io.pc.poke(pc.U)
        io.line.poke(line.U)
        io.miss.poke(miss.B)
        io.data.poke(data.B)
        io.peek.poke(peek.B)
        io.length.poke(length.U)
        pulse(io.query)
      }
      def expectTarget(line: Int): Unit = {
        io.candidate.valid.expect(true.B)
        io.candidate.bits.expect(line.U)
        io.id.poke(io.owner.peek())
        step()
      }
      def noTarget(): Unit = {
        io.candidate.valid.expect(false.B)
        step()
      }
      Seq(io.invalidate, io.ambiguous, io.bind, io.alloc, io.duplicate, io.resident, io.isTP,
        io.send, io.fill, io.read, io.merge, io.release, io.query, io.peek, io.miss, io.data,
        io.stall).foreach(_.poke(false.B))
      io.field.poke(196.U)
      io.pc.poke(16.U)
      io.line.poke(0.U)
      io.target.poke(0.U)
      io.second.poke(0.U)
      io.id.poke(0.U)
      io.length.poke(0.U)
      clear()
      train(100, 90, rejected = true)
      train(100, 90)
      query(16, 100)
      noTarget()
      train(100, 90)
      query(16, 100, length = 8) // native record already covers line 90
      noTarget()
      query(16, 100)
      expectTarget(90)
      pulse(io.release)
      query(16, 100)
      noTarget()
      query(16, 100, miss = false, data = true)
      step()
      io.replay.valid.expect(true.B)
      io.replay.bits.expect("hfedcba9876543210".U)
      io.relaxed.expect(false.B)
      io.stall.poke(true.B)
      step(2)
      io.replay.valid.expect(true.B)
      io.invalidate.poke(true.B)
      io.replay.valid.expect(false.B)
      step()
      io.invalidate.poke(false.B)
      io.stall.poke(false.B)
      query(16, 100)
      noTarget()
      query(16, 100, miss = false, data = true)
      step()
      io.replay.valid.expect(false.B)

      clear()
      for (line <- Seq(100, 120, 140)) train(line, line - 10)
      query(16, 5) // negative signed target cannot wrap around
      noTarget()
      query(16, 170)
      expectTarget(160)
      pulse(io.release)
      io.field.poke(200.U)
      query(16, 170)
      noTarget()
      for (i <- 1 to 16) {
        query(16, 170, miss = false, data = true)
        step()
        io.replay.valid.expect((i == 16).B)
      }
      io.relaxed.expect(true.B)
      step()

      clear()
      for (_ <- 1 to 2) {
        query(16, 200)
        noTarget()
        query(32, 300)
        noTarget()
      }
      query(16, 200)
      noTarget()
      query(32, 300)
      expectTarget(200)
      pulse(io.release)
      step(4)
      query(16, 200)
      expectTarget(300)
      io.isTP.poke(true.B)
      io.target.poke(300.U)
      pulse(io.alloc)
      pulse(io.send)
      pulse(io.fill)
      pulse(io.read) // first reader is PC 16, the predicted consumer was PC 32
      io.pc.poke(32.U)
      pulse(io.read)
      step(65)
      query(16, 200, length = 8)
      noTarget()
      // Neither read should have earned credit. Two duplicates should
      // suppress this direction at the next training visit.
      for (i <- 0 to 2) {
        io.target.poke(200.U)
        query(32, 300, length = 8)
        noTarget()
        io.target.poke(300.U)
        query(16, 200)
        if (i < 2) {
          expectTarget(300)
          pulse(io.duplicate)
          step(65)
        } else noTarget()
      }

      clear()
      io.isTP.poke(false.B)
      io.target.poke(500.U)
      pulse(io.resident)
      step()
      io.lookup.valid.expect(true.B)
      io.lookup.bits.expect(500.U)
      io.lookupHit.expect(true.B)
      io.ambiguous.poke(true.B)
      io.target.poke(600.U)
      io.second.poke(700.U)
      query(32, 500, peek = true, length = 12)
      noTarget()
      io.ambiguous.poke(false.B)
      for (resident <- Seq(true, false)) {
        clear()
        for (i <- 0 to 16) {
          io.target.poke((600 + i).U)
          query(32, 500, data = resident, peek = true, length = 12)
          expectTarget(600 + i)
          if (i == 16) expectTarget(if (resident) 701 else 700)
          else io.candidate.valid.expect(false.B)
          pulse(io.release)
          step(3)
        }
      }

      // A real send, a readable fill and its first reader earn +2. Two
      // duplicates then leave score 0. A second read must not earn credit.
      clear()
      io.isTP.poke(true.B)
      def hint(line: Int): Unit = {
        io.target.poke(line.U)
        io.second.poke(line.U)
        query(32, 500, peek = true, length = 8)
      }
      hint(800)
      expectTarget(800)
      pulse(io.alloc)
      pulse(io.send)
      pulse(io.fill)
      pulse(io.read)
      pulse(io.read)
      step(2)
      for (i <- 1 to 4) {
        hint(800 + i)
        expectTarget(800 + i)
        pulse(io.duplicate)
        step(3)
      }
      for (_ <- 1 until 16) {
        hint(805)
        noTarget()
      }
      hint(805)
      expectTarget(805)
      clear()
      // A demand merging before send is charged once, when the send occurs.
      hint(900)
      expectTarget(900)
      pulse(io.alloc)
      pulse(io.merge)
      pulse(io.send)
      pulse(io.fill)
      pulse(io.read)
      step(2)
      hint(901)
      expectTarget(901)
      pulse(io.duplicate)
      step(4)
      hint(902)
      noTarget()

      clear()
      for (i <- 0 until 16) bind(100 + i)
      io.grant.valid.expect(false.B)
      pulse(io.release)
      io.grant.valid.expect(true.B)

      // A recycled slot must ignore the delayed drop for its previous owner.
      clear()
      bind(100)
      val oldTag = io.id.peek()
      pulse(io.release)
      bind(100)
      val newTag = io.id.peek()
      assert(newTag.litValue != oldTag.litValue)
      io.id.poke(oldTag)
      pulse(io.release)
      io.id.poke(newTag)
      io.isTP.poke(false.B)
      io.target.poke(110.U)
      pulse(io.alloc)
      io.lookup.valid.expect(false.B)
      step(3)
      io.lookup.valid.expect(false.B)
      pulse(io.send)
      step()
      io.lookup.valid.expect(true.B)
      step()
      train(100, 110)
      query(16, 100)
      expectTarget(110)

      // An in-flight training binding must also die with the LLDT rule.
      clear()
      bind(100)
      pulse(io.alloc)
      pulse(io.invalidate)
      pulse(io.send)
      step(2)
      train(100, 110)
      query(16, 100)
      noTarget()

      // A native TP send alone blocks the same physical target for 64 cycles.
      clear()
      io.isTP.poke(true.B)
      io.target.poke(600.U)
      io.send.poke(true.B)
      pulse(io.alloc)
      io.send.poke(false.B)
      step(2)
      hint(600)
      noTarget()
      step(64)
      hint(600)
      expectTarget(600)
    }
  }
}
