package icp

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import xiangshan.mem.prefetch.icp._

class IcpJournalTest extends AnyFlatSpec with ChiselSim {
  case class Instruction(
    pc: Int,
    entry: Int,
    former: Boolean = true,
    flag: Boolean = false,
    logical: Int = 0,
    destination: Int = 0,
    source0: Int = 0,
    source1: Int = 0,
    pair: Boolean = false,
    move: Boolean = false,
    first: Boolean = true,
    last: Boolean = true,
    fusion: Boolean = false,
    slotMask: Option[Int] = None
  )
  case class Identity(index: BigInt, generation: BigInt)
  case class Record(pc: BigInt, gap: Boolean, released: Option[BigInt],
                    destination: Option[BigInt], values: Option[(BigInt, BigInt)])

  class Driver(private val dut: IcpJournal) {
    def zero(data: Data): Unit = data match {
      case value: Bool => value.poke(false.B)
      case value: UInt => value.poke(0.U)
      case value: Aggregate => value.getElements.foreach(zero)
    }
    def initialize(): Unit = {
      zero(dut.io.rename)
      zero(dut.io.commit)
      zero(dut.io.begin)
      zero(dut.io.execute)
      zero(dut.io.redirect)
      dut.io.collisionMask.poke(0.U)
      dut.io.enable.poke(true.B)
      dut.io.context.poke(1.U)
      dut.io.contextFlush.poke(true.B)
      dut.io.retire.ready.poke(false.B)
      dut.clock.step()
      dut.io.contextFlush.poke(false.B)
      dut.io.commit(0).valid.poke(true.B)
      dut.clock.step()
      zero(dut.io.commit)
    }
    def rename(instructions: Seq[Instruction]): Seq[Option[Identity]] = {
      zero(dut.io.rename)
      for ((instruction, lane) <- instructions.zipWithIndex) {
        val port = dut.io.rename(lane)
        val event = port.bits
        port.valid.poke(true.B)
        event.position.entry.poke(instruction.entry.U)
        event.position.flag.poke(instruction.flag.B)
        event.position.former.poke(instruction.former.B)
        val mask = instructions.zipWithIndex.filter { case (other, _) =>
          other.entry == instruction.entry && other.former == instruction.former && other.flag == instruction.flag
        }.map { case (_, index) => 1 << index }.sum
        event.slotMask.poke(instruction.slotMask.getOrElse(mask).U)
        event.first.poke(instruction.first.B)
        event.last.poke(instruction.last.B)
        event.fusionHead.poke(instruction.fusion.B)
        event.descriptor.pc.poke(instruction.pc.U)
        event.descriptor.instruction.op.poke(if (instruction.pair) IcpOp.add else IcpOp.load)
        event.descriptor.source(0).poke(instruction.source0.U)
        event.descriptor.source(1).poke(instruction.source1.U)
        event.descriptor.sourceValid(0).poke((instruction.source0 != 0).B)
        event.descriptor.sourceValid(1).poke((instruction.source1 != 0).B)
        event.descriptor.logicalDestination.poke(instruction.logical.U)
        event.descriptor.destination.poke(instruction.destination.U)
        event.descriptor.destinationWrite.poke((instruction.logical != 0).B)
        event.descriptor.move.poke(instruction.move.B)
        event.descriptor.needPair.poke(instruction.pair.B)
      }
      val assigned = instructions.indices.map { lane =>
        val port = dut.io.assigned(lane)
        Option.when(port.valid.peek().litToBoolean)(Identity(port.bits.index.peek().litValue,
          port.bits.generation.peek().litValue))
      }
      dut.clock.step()
      zero(dut.io.rename)
      assigned
    }
    def commit(entry: Int, count: Int, paired: Boolean = false, flag: Boolean = false): Unit = {
      dut.io.commit(0).valid.poke(true.B)
      dut.io.commit(0).bits.position.entry.poke(entry.U)
      dut.io.commit(0).bits.position.flag.poke(flag.B)
      dut.io.commit(0).bits.position.former.poke(true.B)
      dut.io.commit(0).bits.paired.poke(paired.B)
      dut.io.commit(0).bits.architecturalCount.poke(count.U)
      dut.clock.step()
      zero(dut.io.commit)
    }
    def commitEntries(entries: Seq[(Int, Int)]): Unit = {
      zero(dut.io.commit)
      for (((entry, count), lane) <- entries.zipWithIndex) {
        val port = dut.io.commit(lane)
        port.valid.poke(true.B)
        port.bits.position.entry.poke(entry.U)
        port.bits.position.former.poke(true.B)
        port.bits.architecturalCount.poke(count.U)
      }
    }
    def observeExecution(events: Seq[(Identity, Int, Int)], begin: Seq[Identity] = Seq.empty): Unit = {
      zero(dut.io.execute)
      zero(dut.io.begin)
      for (((identity, first, second), port) <- events.zipWithIndex) {
        dut.io.execute(port).valid.poke(true.B)
        dut.io.execute(port).bits.identity.index.poke(identity.index.U)
        dut.io.execute(port).bits.identity.generation.poke(identity.generation.U)
        dut.io.execute(port).bits.value(0).poke(first.U)
        dut.io.execute(port).bits.value(1).poke(second.U)
      }
      for ((identity, port) <- begin.zipWithIndex) {
        dut.io.begin(port).valid.poke(true.B)
        dut.io.begin(port).bits.index.poke(identity.index.U)
        dut.io.begin(port).bits.generation.poke(identity.generation.U)
      }
      dut.clock.step()
      zero(dut.io.execute)
      zero(dut.io.begin)
    }
    def redirect(entry: Int, former: Boolean, flushSelf: Boolean, flag: Boolean = false): Unit = {
      dut.io.redirect.valid.poke(true.B)
      dut.io.redirect.bits.position.entry.poke(entry.U)
      dut.io.redirect.bits.position.former.poke(former.B)
      dut.io.redirect.bits.position.flag.poke(flag.B)
      dut.io.redirect.bits.flushSelf.poke(flushSelf.B)
      dut.clock.step()
      zero(dut.io.redirect)
    }
    def records(): Seq[Record] = {
      dut.io.retire.bits.records.filter(_.valid.peek().litToBoolean).map { record =>
        val values = Option.when(record.valueValid(0).peek().litToBoolean)(
          (record.value(0).peek().litValue, record.value(1).peek().litValue))
        assert(record.valueValid(0).peek().litToBoolean == record.valueValid(1).peek().litToBoolean)
        Record(record.pc.peek().litValue, record.gap.peek().litToBoolean,
          Option.when(record.releasedValid.peek().litToBoolean)(record.released.peek().litValue),
          Option.when(record.destinationValid.peek().litToBoolean)(record.destination.peek().litValue), values)
      }.toSeq
    }
    def waitForGroup(): Unit = {
      var cycles = 0
      while (!dut.io.retire.valid.peek().litToBoolean && cycles < 20) {
        dut.clock.step()
        cycles += 1
      }
      assert(dut.io.retire.valid.peek().litToBoolean)
    }
    def consume(): Seq[Record] = {
      waitForGroup()
      val result = records()
      dut.io.retire.ready.poke(true.B)
      dut.clock.step()
      dut.io.retire.ready.poke(false.B)
      dut.io.integrityErrors.expect(0.U)
      result
    }
    initialize()
  }

  behavior of "IcpJournal"

  it should "expand compressed slots and release only the final architectural alias" in {
    simulate(new IcpJournal(IcpJournalParameters(entries = 32, robEntries = 8))) { dut =>
      val driver = new Driver(dut)
      import driver._
      val instructions = Seq(
        Instruction(0x1000, 0, logical = 1, destination = 9),
        Instruction(0x1004, 0, logical = 2, destination = 9, source0 = 9, move = true),
        Instruction(0x1008, 0, logical = 1, destination = 10, source0 = 9, source1 = 3, pair = true),
        Instruction(0x100c, 0, logical = 2, destination = 9, source0 = 9, move = true),
        Instruction(0x1010, 0, logical = 2, destination = 11, source0 = 9),
        Instruction(0x1014, 0, logical = 3, destination = 12, source1 = 9, pair = true),
        Instruction(0x1018, 0, logical = 1, destination = 13),
        Instruction(0x101c, 0, logical = 3, destination = 0, move = true)
      )
      val identities = rename(instructions).map(_.get)
      assert(identities.map(_.index) == (0 until 8).map(BigInt(_)))
      assert(identities.map(_.generation).distinct.size == 1)
      observeExecution(Seq((identities(2), 9, 3), (identities(5), 0, 9)))
      commit(0, 8)
      observeExecution(Seq((identities(2), 19, 3))) // C1 forwards the newest actual ALU observation.
      val before = records()
      observeExecution(Seq((identities(2), 99, 99))) // Already captured snapshots retain their values.
      assert(records() == before)
      val result = consume()
      assert(result.map(_.pc) == instructions.map(instruction => BigInt(instruction.pc)))
      assert(result.forall(!_.gap))
      assert(result(2).values.contains((BigInt(19), BigInt(3))))
      assert(result(5).values.contains((BigInt(0), BigInt(9))))
      assert(result(2).released.isEmpty && result(3).released.isEmpty)
      assert(result(4).released.contains(BigInt(9)))
      assert(result(6).released.contains(BigInt(10)))
      assert(result(7).released.contains(BigInt(12)))
      assert(result(7).destination.isEmpty)
      dut.io.lateExecutions.expect(1.U)
    }
  }

  it should "preserve fusion and split gaps at retirement and discard speculative killed gaps" in {
    simulate(new IcpJournal(IcpJournalParameters(entries = 32, robEntries = 8))) { dut =>
      val driver = new Driver(dut)
      import driver._
      rename(Seq(Instruction(0x2000, 0), Instruction(0x2004, 0, fusion = true),
        Instruction(0x200c, 0), Instruction(0x2010, 0, former = false, last = false)))
      rename(Seq(Instruction(0x2010, 0, former = false, first = false)))
      commit(0, 5, paired = true)
      val first = consume()
      assert(first.map(_.pc) == Seq(BigInt(0x2000), BigInt(0x200c)))
      assert(first.map(_.gap) == Seq(false, true))
      rename(Seq(Instruction(0x2020, 1)))
      commit(1, 1)
      assert(consume().map(_.gap) == Seq(true))
      rename(Seq(Instruction(0x2030, 2), Instruction(0x2034, 2, former = false, fusion = true)))
      redirect(2, former = true, flushSelf = false)
      commit(2, 1)
      assert(consume().map(_.gap) == Seq(false))
      rename(Seq(Instruction(0x2040, 3)))
      commit(3, 1)
      assert(consume().map(_.gap) == Seq(false))
    }
  }

  it should "preserve one architectural gap for same-cycle split uops with distinct compression masks" in {
    simulate(new IcpJournal(IcpJournalParameters(entries = 32, robEntries = 8))) { dut =>
      val driver = new Driver(dut)
      import driver._
      val identities = rename(Seq(
        Instruction(0x2100, 0, last = false, slotMask = Some(1)),
        Instruction(0x2100, 0, first = false, last = false, slotMask = Some(2)),
        Instruction(0x2100, 0, first = false, slotMask = Some(4)),
        Instruction(0x2104, 1, slotMask = Some(8))
      ))
      assert(identities.take(3).forall(_.isEmpty))
      assert(identities(3).nonEmpty)
      commit(0, 1)
      commit(1, 1)
      val result = consume()
      assert(result.map(_.pc) == Seq(BigInt(0x2104)))
      assert(result.map(_.gap) == Seq(true))
      dut.io.allocated.expect(1.U)
      dut.io.droppedInstructions.expect(1.U)
      rename(Seq(Instruction(0x2108, 2)))
      commit(2, 1)
      assert(consume().map(_.gap) == Seq(false))
    }
  }

  it should "roll back all four half-entry boundaries across the non-power-of-two ROB" in {
    simulate(new IcpJournal(IcpJournalParameters(entries = 32, robEntries = 10))) { dut =>
      val driver = new Driver(dut)
      import driver._
      for ((former, self, survivors) <- Seq((true, true, 0), (true, false, 1),
        (false, true, 1), (false, false, 2))) {
        initialize()
        val identities = rename(Seq(Instruction(0x3000, 9),
          Instruction(0x3004, 9, former = false), Instruction(0x3008, 0, flag = true))).map(_.get)
        redirect(9, former, self)
        dut.io.live.expect(survivors.U)
        observeExecution(Seq((identities(2), 77, 88)))
        if (survivors > 0) {
          commit(9, survivors, paired = survivors == 2)
          assert(consume().map(_.pc) == Seq(0x3000, 0x3004).take(survivors).map(BigInt(_)))
        }
        rename(Seq(Instruction(0x3010, 0, flag = true)))
        commit(0, 1, flag = true)
        assert(consume().map(_.gap) == Seq(false))
      }
    }
  }

  it should "bound snapshot credit and preserve the stalled group through overflow and ring reuse" in {
    simulate(new IcpJournal(IcpJournalParameters(entries = 16, robEntries = 8, generationBits = 2))) { dut =>
      val driver = new Driver(dut)
      import driver._
      rename((0 until 8).map(index => Instruction(0x4000 + index * 4, 0)))
      rename((0 until 8).map(index => Instruction(0x4100 + index * 4, 1)))
      dut.io.live.expect(16.U)
      commit(0, 8)
      dut.io.returning.expect(8.U)
      dut.io.held.expect(8.U)
      assert(rename((0 until 8).map(index => Instruction(0x4200 + index * 4, 2))).forall(_.isEmpty))
      waitForGroup()
      val stalled = records()
      commit(1, 8)
      commit(2, 8)
      assert(records() == stalled)
      val reused = rename((0 until 8).map(index => Instruction(0x4300 + index * 4, 3))).map(_.get)
      assert(reused.map(_.index) == (0 until 8).map(BigInt(_)))
      assert(records() == stalled)
      assert(consume().map(_.pc) == (0 until 8).map(index => BigInt(0x4000 + index * 4)))
      commit(3, 8)
      val retained = consume()
      assert(retained.map(_.pc) == (0 until 8).map(index => BigInt(0x4100 + index * 4)))
      assert(retained.forall(!_.gap))
      assert(consume().map(_.gap) == Seq(true) ++ Seq.fill(7)(false))
      dut.io.droppedInstructions.expect(8.U)

      dut.io.collisionMask.poke(8.U)
      val partial = rename((0 until 8).map(index => Instruction(0x4400 + index * 4, 4)))
      assert(partial.map(_.nonEmpty) == Seq(true, true, true, false, false, false, false, false))
      dut.io.collisionMask.poke(0.U)
      commit(4, 8)
      assert(consume().map(_.gap) == Seq.fill(3)(false))
      rename(Seq(Instruction(0x4500, 5)))
      commit(5, 1)
      assert(consume().map(_.gap) == Seq(true))
      dut.io.live.expect(0.U)
    }
  }

  it should "discard superseded operand values when one bank receives more than three executions" in {
    simulate(new IcpJournal(IcpJournalParameters(entries = 64, robEntries = 16))) { dut =>
      val driver = new Driver(dut)
      import driver._
      val identities = (0 until 6).map { entry =>
        rename((0 until 8).map(lane => Instruction(0x5000 + entry * 0x100 + lane * 4,
          entry, pair = true))).map(_.get).head
      }
      observeExecution(Seq((identities(3), 90, 90)))
      observeExecution(identities.zipWithIndex.map { case (identity, index) => (identity, index + 10, index + 20) })
      dut.io.droppedValues.expect(3.U)
      for (entry <- 0 until 6) {
        commit(entry, 8)
        val result = consume()
        assert(result.size == 8 && result.forall(!_.gap))
        val expected = Option.when(entry < 3)((BigInt(entry + 10), BigInt(entry + 20)))
        assert(result.head.values == expected)
      }
      val repeated = rename(Seq(Instruction(0x6000, 6, pair = true))).head.get
      observeExecution(Seq((repeated, 1, 2), (repeated, 3, 4)))
      observeExecution(Seq((repeated, 5, 6)), begin = Seq(repeated))
      commit(6, 1)
      assert(consume().head.values.isEmpty)
      val current = rename(Seq(Instruction(0x6100, 7, pair = true))).head.get
      observeExecution(Seq((current, 7, 8)))
      commit(7, 1)
      observeExecution(Seq.empty, begin = Seq(current))
      assert(consume().head.values.isEmpty)
    }
  }

  it should "retain compressed retirement bursts until snapshot credit returns" in {
    simulate(new IcpJournal(IcpJournalParameters(entries = 64, robEntries = 8))) { dut =>
      val driver = new Driver(dut)
      import driver._
      for (entry <- 0 until 3) {
        rename((0 until 8).map(lane => Instruction(0x7000 + entry * 32 + lane * 4, entry)))
      }
      for (lane <- 0 until 2) {
        dut.io.commit(lane).valid.poke(true.B)
        dut.io.commit(lane).bits.position.entry.poke(lane.U)
        dut.io.commit(lane).bits.position.former.poke(true.B)
        dut.io.commit(lane).bits.architecturalCount.poke(8.U)
      }
      dut.clock.step()
      zero(dut.io.commit)
      commit(2, 8)
      waitForGroup()
      val stalled = records()
      dut.clock.step(4)
      assert(records() == stalled)
      val result = (0 until 3).flatMap(_ => consume())
      assert(result.map(_.pc) == (0 until 24).map(index => BigInt(0x7000 + index * 4)))
      assert(result.forall(!_.gap))
      dut.io.droppedInstructions.expect(0.U)
      dut.io.delivered.expect(24.U)
      dut.io.integrityErrors.expect(0.U)
    }
  }

  it should "read the production eight-bank memories across the 512-entry wrap" in {
    simulate(new IcpJournal) { dut =>
      val driver = new Driver(dut)
      import driver._
      for (entry <- 0 until 64) {
        val identities = rename((0 until 8).map(lane => Instruction(0x10000 + entry * 32 + lane * 4, entry)))
        assert(identities.forall(_.nonEmpty))
      }
      dut.io.live.expect(512.U)
      dut.io.tail.expect(0.U)
      for (entry <- 0 until 64) {
        commit(entry, 8)
        assert(consume().map(_.pc) == (0 until 8).map(lane => BigInt(0x10000 + entry * 32 + lane * 4)))
      }
      val wrapped = rename((0 until 8).map(lane => Instruction(0x20000 + lane * 4, 64)))
      assert(wrapped.map(_.get.index) == (0 until 8).map(BigInt(_)))
      commit(64, 8)
      assert(consume().forall(!_.gap))
      dut.io.allocated.expect(520.U)
      dut.io.delivered.expect(520.U)
    }
  }

  it should "preserve deferred gaps and zero bits across partial credits and repeated ring wraps" in {
    simulate(new IcpJournal(IcpJournalParameters(entries = 128, robEntries = 16))) { dut =>
      val driver = new Driver(dut)
      import driver._
      var nextPc = 0x30000
      for ((count, batch) <- Seq(9, 18, 64, 64, 18, 64, 64).zipWithIndex) {
        val instructions = (0 until count).map { index =>
          // One missing architectural instruction falls beyond the direct-read prefix.
          Instruction(nextPc + index * 4, index / 8, fusion = batch == 1 && index == 9)
        }
        for (group <- instructions.grouped(8)) assert(rename(group).forall(_.nonEmpty) == !group.exists(_.fusion))
        commitEntries(instructions.grouped(8).zipWithIndex.map { case (group, entry) => (entry, group.size) }.toSeq)
        dut.clock.step()
        zero(dut.io.commit)
        waitForGroup()
        val stalled = records()
        dut.clock.step(3)
        assert(records() == stalled)
        val expected = instructions.filterNot(_.fusion)
        val actual = scala.collection.mutable.ArrayBuffer.empty[Record]
        while (actual.size < expected.size) actual ++= consume()
        assert(actual.map(_.pc).toSeq == expected.map(instruction => BigInt(instruction.pc)))
        assert(actual.map(_.gap).toSeq == expected.map(instruction => batch == 1 && instruction.pc == nextPc + 40))
        dut.io.integrityErrors.expect(0.U)
        nextPc += 0x1000
      }
      dut.io.droppedInstructions.expect(1.U)
      dut.io.live.expect(0.U)
    }
  }

  it should "freeze deferred values after the original execution cutoff and preserve them through redirect" in {
    simulate(new IcpJournal(IcpJournalParameters(entries = 64, robEntries = 8))) { dut =>
      val driver = new Driver(dut)
      import driver._
      rename((0 until 3).map(index => Instruction(0x8000 + index * 4, 0)))
      val identities = (0 until 18).grouped(8).zipWithIndex.flatMap { case (indices, entry) =>
        rename(indices.map(index => Instruction(0x8100 + index * 4, entry + 1, pair = true))).map(_.get)
      }.toSeq
      rename((0 until 8).map(index => Instruction(0x8200 + index * 4, 4)))
      observeExecution(Seq((identities(5), 31, 32), (identities(6), 51, 52)))
      commit(0, 3)
      dut.clock.step()
      waitForGroup()
      val stalled = records()
      commitEntries(Seq((1, 8), (2, 8), (3, 2)))
      observeExecution(Seq((identities(8), 21, 22)))
      zero(dut.io.commit)
      dut.io.returning.expect(5.U)
      observeExecution(Seq((identities(0), 11, 12), (identities(5), 41, 42)))
      observeExecution(Seq((identities(0), 99, 99), (identities(5), 99, 99), (identities(7), 99, 99)),
        begin = Seq(identities(6)))
      redirect(4, former = true, flushSelf = true)
      assert(records() == stalled)
      assert(consume().map(_.pc) == (0 until 3).map(index => BigInt(0x8000 + index * 4)))
      val actual = scala.collection.mutable.ArrayBuffer.empty[Record]
      while (actual.size < 18) actual ++= consume()
      assert(actual.map(_.pc).toSeq == (0 until 18).map(index => BigInt(0x8100 + index * 4)))
      assert(actual.forall(!_.gap))
      val expected = Map(0 -> (11, 12), 5 -> (41, 42), 6 -> (51, 52), 8 -> (21, 22))
      for ((record, index) <- actual.zipWithIndex) {
        assert(record.values == expected.get(index).map { case (first, second) => (BigInt(first), BigInt(second)) })
      }
      dut.io.lateExecutions.expect(3.U)
      dut.io.droppedInstructions.expect(0.U)
      dut.io.droppedValues.expect(0.U)

      rename((0 until 8).map(index => Instruction(0x8300 + index * 4, 5)))
      rename((0 until 8).map(index => Instruction(0x8400 + index * 4, 6)))
      commitEntries(Seq((5, 8), (6, 8)))
      dut.clock.step()
      zero(dut.io.commit)
      dut.io.context.poke(2.U)
      dut.io.contextFlush.poke(true.B)
      dut.clock.step()
      dut.io.contextFlush.poke(false.B)
      dut.io.retire.valid.expect(false.B)
      commit(0, 1)
      rename(Seq(Instruction(0x8500, 0)))
      commit(0, 1)
      val fresh = consume()
      assert(fresh.map(_.pc) == Seq(BigInt(0x8500)))
      assert(fresh.forall(!_.gap))
      dut.io.retire.valid.expect(false.B)
    }
  }
}
