package xiangshan.mem.prefetch.temporal

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

private class TwoHartTP extends Module {
  private val engines = Seq.fill(2)(Module(new TPEngine(24, 2, 39, 32, 8, 16, 4, 8, 2, 8, 2)))
  val io = IO(Vec(engines.size, chiselTypeOf(engines.head.io)))
  engines.zip(io).foreach { case (engine, port) => engine.io <> port }
}

class TPEngineTest extends AnyFlatSpec with ChiselScalatestTester {
  it should "replay the same trigger, PC hash and ordered targets as the gem5 engine" in {
    test(new TPEngine(24, 2, 39, 32, 8, 16, 4, 8, 2, 8, 2)) { dut =>
      dut.io.flush.poke(false.B)
      val load = dut.io.load
      val candidate = dut.io.candidate
      val role = dut.io.role
      load.valid.poke(false.B)
      role.valid.poke(false.B)
      dut.io.feedback.valid.poke(false.B)
      dut.io.generationWrap.ready.poke(true.B)
      candidate.ready.poke(true.B)

      val observed = scala.collection.mutable.ArrayBuffer.empty[(Int, Int)]
      var sample = -1
      def step(): Unit = {
        if (candidate.valid.peek().litToBoolean) {
          candidate.bits.owner.pc.expect(10304.U)
          observed += ((sample, candidate.bits.target.line.peek().litValue.toInt))
        }
        dut.clock.step()
      }

      for (mask <- Seq(1, 2)) {
        role.ready.expect(true.B)
        role.bits.pc.poke(0x1002.U)
        role.bits.roles.poke(mask.U)
        role.valid.poke(true.B)
        step()
        role.valid.poke(false.B)
        for (_ <- 0 until 6) { step() }
      }

      def observe(i: Int, offset: Int): Unit = {
        sample = i
        load.bits.pc.poke(0x1002.U)
        load.bits.kind.poke(2.U)
        load.bits.target.line.poke((512 + offset).U)
        load.bits.target.alias.poke((offset % 4).U)
        load.valid.poke(true.B)
        var waited = 0
        while (!load.ready.peek().litToBoolean && waited < 96) {
          step()
          waited += 1
        }
        load.ready.expect(true.B)
        step()
        load.valid.poke(false.B)
      }

      // The standalone gem5 vector sees its first replay on zero-based sample 32.
      for (i <- 0 to 32) { observe(i, i % 16) }
      for (_ <- 0 until 96) { step() }
      assert(observed.toSeq == (513 to 524).map(line => (32, line)))

      // Issuing the first record puts this PC below the issue threshold.
      observed.clear()
      for (i <- 33 to 96) { observe(i, 0) }
      for (_ <- 0 until 96) { step() }
      assert(observed.toSeq == (513 to 524).map(line => (96, line)))
    }
  }

  it should "retain per-hart records across a translation flush and isolate identical PCs on two harts" in {
    test(new TwoHartTP) { dut =>
      val bases = Seq(512, 768)
      val observed = Seq.fill(2)(scala.collection.mutable.ArrayBuffer.empty[Int])
      def step(): Unit = {
        for ((port, hart) <- dut.io.zipWithIndex if port.candidate.valid.peek().litToBoolean) {
          port.candidate.bits.owner.pc.expect(10304.U)
          observed(hart) += port.candidate.bits.target.line.peek().litValue.toInt
        }
        dut.clock.step()
      }
      for (port <- dut.io) {
        port.flush.poke(false.B)
        port.role.valid.poke(false.B)
        port.feedback.valid.poke(false.B)
        port.generationWrap.ready.poke(true.B)
        port.candidate.ready.poke(true.B)
        port.load.valid.poke(false.B)
        port.load.bits.pc.poke(0x1002.U)
        port.load.bits.kind.poke(2.U)
        port.load.bits.target.alias.poke(0.U)
      }
      def send(i: Int): Unit = {
        for ((port, hart) <- dut.io.zipWithIndex) {
          port.load.bits.target.line.poke((bases(hart) + i % 16).U)
          port.load.valid.poke(true.B)
        }
        val pending = scala.collection.mutable.Set(0, 1)
        var cycles = 0
        while (pending.nonEmpty && cycles < 128) {
          val accepted = pending.filter(h => dut.io(h).load.ready.peek().litToBoolean).toList
          step()
          accepted.foreach { h => dut.io(h).load.valid.poke(false.B); pending -= h }
          cycles += 1
        }
        assert(pending.isEmpty)
      }
      for (i <- 0 until 32) {
        send(i)
        for (_ <- 0 until 32) { step() }
      }
      assert(observed.forall(_.isEmpty))
      dut.io(0).flush.poke(true.B)
      step()
      dut.io(0).flush.poke(false.B)
      send(32)
      for (_ <- 0 until 128) { step() }
      for ((base, hart) <- bases.zipWithIndex) {
        assert(observed(hart).toSeq == (1 to 12).map(base + _))
      }
    }
  }
}
