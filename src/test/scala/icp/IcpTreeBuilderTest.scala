package icp

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import scala.collection.mutable
import xiangshan.mem.prefetch.icp._

class IcpTreeBuilderTest extends AnyFlatSpec with ChiselSim {
  case class Install(context: BigInt, tree: BigInt, sequence: BigInt, last: Boolean)

  class Driver(dut: IcpTreeBuilder) {
    def zero(data: Data): Unit = data match {
      case value: Bool => value.poke(false.B)
      case value: UInt => value.poke(0.U)
      case value: Aggregate => value.getElements.foreach(zero)
    }
    zero(dut.io.retire.bits)
    zero(dut.io.candidates.bits)
    zero(dut.io.installed.bits)
    dut.io.retire.valid.poke(false.B)
    dut.io.candidates.valid.poke(false.B)
    dut.io.installed.valid.poke(false.B)
    dut.io.install.ready.poke(false.B)
    dut.io.flush.poke(false.B)
    dut.io.context.poke(1.U)
    dut.clock.step()

    def waitUntil(condition: => Boolean): Unit = {
      var cycles = 0
      while (!condition && cycles < 40) {
        dut.clock.step()
        cycles += 1
      }
      assert(condition)
    }
    def values(data: Data): Seq[BigInt] = data match {
      case value: UInt => Seq(value.peek().litValue)
      case value: Aggregate => value.getElements.flatMap(values).toSeq
    }
    def candidates(context: Int): Unit = {
      for ((pc, last) <- Seq((0x1000, false), (0x2000, true))) {
        dut.io.candidates.bits.pc.poke(pc.U)
        dut.io.candidates.bits.context.poke(context.U)
        dut.io.candidates.bits.successor.poke(last.B)
        dut.io.candidates.bits.friendly.poke(true.B)
        dut.io.candidates.bits.last.poke(last.B)
        dut.io.candidates.valid.poke(true.B)
        waitUntil(dut.io.candidates.ready.peek().litToBoolean)
        dut.clock.step()
        dut.io.candidates.valid.poke(false.B)
      }
    }
    def build(context: Int): Unit = {
      for (start <- 0 until 128 by 8) {
        zero(dut.io.retire.bits)
        dut.io.retire.bits.context.poke(context.U)
        for (lane <- 0 until 8) {
          val position = start + lane
          val record = dut.io.retire.bits.records(lane)
          record.valid.poke(true.B)
          record.pc.poke((if (position < 3) Seq(0x1000, 0x1004, 0x2000)(position) else 0x3000 + position * 4).U)
          if (position < 3) {
            record.instruction.op.poke(if (position == 1) IcpOp.add else IcpOp.load)
            record.instruction.usesImmediate.poke(true.B)
            record.instruction.immediate.poke(8.U)
            record.destinationValid.poke(true.B)
            record.destination.poke((position + 1).U)
            if (position > 0) {
              record.source(0).poke(position.U)
              record.sourceValid(0).poke(true.B)
            }
          }
        }
        dut.io.retire.valid.poke(true.B)
        waitUntil(dut.io.retire.ready.peek().litToBoolean)
        dut.clock.step()
        dut.io.retire.valid.poke(false.B)
      }
      waitUntil(dut.io.install.valid.peek().litToBoolean)
    }
    def accept(): Install = {
      waitUntil(dut.io.install.valid.peek().litToBoolean)
      val request = dut.io.install.bits
      val identity = Install(request.context.peek().litValue, request.treeId.peek().litValue,
        request.sequence.peek().litValue, request.last.peek().litToBoolean)
      dut.io.install.ready.poke(true.B)
      dut.clock.step()
      dut.io.install.ready.poke(false.B)
      identity
    }
    def acknowledge(identity: Install): Unit = {
      dut.io.installed.valid.poke(true.B)
      dut.io.installed.bits.context.poke(identity.context.U)
      dut.io.installed.bits.treeId.poke(identity.tree.U)
      dut.io.installed.bits.sequence.poke(identity.sequence.U)
      dut.io.installed.bits.last.poke(identity.last.B)
      dut.io.installed.bits.cancelled.poke(false.B)
      dut.io.installed.ready.expect(true.B)
      dut.clock.step()
      dut.io.installed.valid.poke(false.B)
    }
    def finish(): Unit = {
      val first = accept()
      assert(!first.last && first.sequence == 1)
      acknowledge(first)
      val last = accept()
      assert(last.last && last.sequence == 2 && last.tree == first.tree)
      acknowledge(last)
    }
  }

  behavior of "IcpTreeBuilder"

  it should "forward producers within a retirement group and install only ancestors of useful loads" in {
    simulate(new IcpTreeBuilder) { dut =>
      def zero(data: Data): Unit = data match {
        case value: Bool => value.poke(false.B)
        case value: UInt => value.poke(0.U)
        case value: Aggregate => value.getElements.foreach(zero)
      }
      zero(dut.io.retire.bits)
      zero(dut.io.candidates.bits)
      zero(dut.io.installed.bits)
      dut.io.retire.valid.poke(false.B)
      dut.io.candidates.valid.poke(false.B)
      dut.io.installed.valid.poke(false.B)
      dut.io.install.ready.poke(false.B)
      dut.io.flush.poke(false.B)
      dut.io.context.poke(1.U)
      dut.clock.step()
      val edges = mutable.ArrayBuffer.empty[(BigInt, BigInt, Boolean, Boolean)]
      var acknowledgement: Option[(BigInt, BigInt, Boolean)] = None
      var cycle = 0
      def tick(): Unit = {
        dut.io.install.ready.poke((cycle % 4 == 3).B)
        dut.io.installed.valid.poke(acknowledgement.nonEmpty.B)
        acknowledgement.foreach { case (tree, sequence, last) =>
          dut.io.installed.bits.context.poke(1.U)
          dut.io.installed.bits.treeId.poke(tree.U)
          dut.io.installed.bits.sequence.poke(sequence.U)
          dut.io.installed.bits.last.poke(last.B)
          dut.io.installed.bits.cancelled.poke(false.B)
        }
        if (acknowledgement.nonEmpty && dut.io.installed.ready.peek().litToBoolean) acknowledgement = None
        if (dut.io.install.valid.peek().litToBoolean && dut.io.install.ready.peek().litToBoolean) {
          val request = dut.io.install.bits
          edges += ((request.fromPc.peek().litValue, request.toPc.peek().litValue,
            request.first.peek().litToBoolean, request.last.peek().litToBoolean))
          acknowledgement = Some((request.treeId.peek().litValue,
            request.sequence.peek().litValue, request.last.peek().litToBoolean))
        }
        dut.clock.step()
        cycle += 1
      }
      def candidate(pc: Int, successor: Boolean, friendly: Boolean, last: Boolean): Unit = {
        dut.io.candidates.bits.pc.poke(pc.U)
        dut.io.candidates.bits.context.poke(1.U)
        dut.io.candidates.bits.successor.poke(successor.B)
        dut.io.candidates.bits.friendly.poke(friendly.B)
        dut.io.candidates.bits.last.poke(last.B)
        dut.io.candidates.valid.poke(true.B)
        dut.io.candidates.ready.expect(true.B)
        tick()
        dut.io.candidates.valid.poke(false.B)
      }
      candidate(0x1000, successor = false, friendly = true, last = false)
      candidate(0x2000, successor = true, friendly = false, last = true)

      def group(start: Int, unsupported: Boolean = false): Unit = {
        while (!dut.io.retire.ready.peek().litToBoolean) tick()
        zero(dut.io.retire.bits)
        dut.io.retire.bits.context.poke(1.U)
        for (lane <- 0 until 8) {
          val position = start + lane
          val record = dut.io.retire.bits.records(lane)
          record.valid.poke(true.B)
          record.pc.poke((0x3000 + position * 4).U)
          if (position < 3) {
            record.pc.poke(Seq(0x1000, 0x1004, 0x2000)(position).U)
            record.instruction.op.poke(if (position == 1) {
              if (unsupported) IcpOp.unsupported else IcpOp.add
            } else IcpOp.load)
            record.instruction.usesImmediate.poke(true.B)
            record.instruction.immediate.poke(8.U)
            record.destinationValid.poke(true.B)
            record.destination.poke((position + 1).U)
            if (position > 0) {
              record.source(0).poke(position.U)
              record.sourceValid(0).poke(true.B)
            }
          }
        }
        dut.io.retire.valid.poke(true.B)
        tick()
        dut.io.retire.valid.poke(false.B)
      }
      for (start <- 0 until 128 by 8) group(start)
      for (_ <- 0 until 100) tick()
      assert(edges.toSeq == Seq((BigInt(0x1000), BigInt(0x1004), true, false),
        (BigInt(0x1004), BigInt(0x2000), false, true)))
      dut.io.trees.expect(1.U)
      dut.io.limitCommits.expect(1.U)
      edges.clear()
      for (start <- 0 until 128 by 8) group(start, unsupported = true)
      for (_ <- 0 until 100) tick()
      assert(edges.isEmpty)
      dut.io.trees.expect(2.U)
      dut.io.limitCommits.expect(2.U)
    }
  }

  it should "alternate retirement and candidate updates at an empty boundary" in {
    simulate(new IcpTreeBuilder) { dut =>
      def zero(data: Data): Unit = data match {
        case value: Bool => value.poke(false.B)
        case value: UInt => value.poke(0.U)
        case value: Aggregate => value.getElements.foreach(zero)
      }
      zero(dut.io.retire.bits)
      zero(dut.io.candidates.bits)
      zero(dut.io.installed.bits)
      dut.io.retire.valid.poke(false.B)
      dut.io.candidates.valid.poke(false.B)
      dut.io.installed.valid.poke(false.B)
      dut.io.install.ready.poke(false.B)
      dut.io.flush.poke(false.B)
      dut.io.context.poke(1.U)
      dut.clock.step()

      dut.io.retire.bits.context.poke(1.U)
      dut.io.retire.bits.records(0).valid.poke(true.B)
      dut.io.retire.valid.poke(true.B)
      dut.io.candidates.bits.context.poke(1.U)
      dut.io.candidates.bits.pc.poke("h1000".U)
      dut.io.candidates.bits.last.poke(true.B)
      dut.io.candidates.valid.poke(true.B)

      val accepted = mutable.ArrayBuffer.empty[String]
      for (_ <- 0 until 12) {
        if (dut.io.retire.ready.peek().litToBoolean) accepted += "retire"
        if (dut.io.candidates.ready.peek().litToBoolean) accepted += "candidate"
        dut.clock.step()
      }

      assert(accepted.take(4).toSeq == Seq("retire", "candidate", "retire", "candidate"))
    }
  }

  it should "finish the published tree at a final-ack gap and allow the next clean tree" in {
    simulate(new IcpTreeBuilder) { dut =>
      val driver = new Driver(dut)
      import driver._
      candidates(1)
      build(1)
      acknowledge(accept())
      val last = accept()
      assert(last.last)
      zero(dut.io.retire.bits)
      dut.io.retire.bits.context.poke(1.U)
      dut.io.retire.bits.records(0).valid.poke(true.B)
      dut.io.retire.bits.records(0).gap.poke(true.B)
      dut.io.retire.valid.poke(true.B)
      dut.io.retire.ready.expect(false.B)
      acknowledge(last)
      dut.io.retire.ready.expect(true.B)
      dut.clock.step()
      dut.io.retire.valid.poke(false.B)
      dut.clock.step()
      build(1)
      finish()
      dut.io.trees.expect(2.U)
      dut.io.limitCommits.expect(2.U)
    }
  }

  it should "cancel only the flushed install transaction and preserve its held request and acknowledgement" in {
    simulate(new IcpTreeBuilder) { dut =>
      val driver = new Driver(dut)
      import driver._
      candidates(1)
      for ((phase, index) <- Seq("send", "wait", "last-ack").zipWithIndex) {
        val context = index + 1
        build(context)
        val before = values(dut.io.install.bits)
        val outstanding = if (phase == "send") None else {
          val first = accept()
          if (phase == "last-ack") {
            acknowledge(first)
            Some(accept())
          } else Some(first)
        }
        dut.io.context.poke((context + 1).U)
        dut.io.flush.poke(true.B)
        if (phase == "last-ack") {
          acknowledge(outstanding.get)
        } else {
          dut.clock.step(2)
          if (phase == "send") {
            dut.io.install.valid.expect(true.B)
            assert(values(dut.io.install.bits) == before)
          }
        }
        dut.io.flush.poke(false.B)
        if (phase != "last-ack") acknowledge(outstanding.getOrElse(accept()))
        dut.clock.step(2)
        dut.io.install.valid.expect(false.B)
        candidates(context + 1)
      }
      build(4)
      finish()
      dut.io.install.valid.expect(false.B)
    }
  }
}
