package icp

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import scala.collection.mutable
import xiangshan.mem.prefetch.icp._

class IcpReplayTest extends AnyFlatSpec with ChiselSim {
  behavior of "IcpReplay"

  it should "preserve FIFO order under backpressure and stop arithmetic graph cycles at depth sixteen" in {
    simulate(new IcpReplay) { dut =>
      def zero(data: Data): Unit = data match {
        case value: Bool => value.poke(false.B)
        case value: UInt => value.poke(0.U)
        case value: Aggregate => value.getElements.foreach(zero)
      }
      zero(dut.io.seed.bits)
      zero(dut.io.graphResult.bits)
      zero(dut.io.sourceResult.bits)
      dut.io.seed.valid.poke(false.B)
      dut.io.graphResult.valid.poke(false.B)
      dut.io.sourceResult.valid.poke(false.B)
      dut.io.graph.ready.poke(false.B)
      dut.io.source.ready.poke(true.B)
      dut.io.candidate.ready.poke(false.B)
      dut.io.context.poke(1.U)
      dut.io.transaction.poke(2.U)
      dut.io.flush.poke(false.B)
      dut.clock.step()

      def edge(target: IcpGraphEdge, pc: Int, op: UInt, immediate: Int): Unit = {
        zero(target)
        target.valid.poke(true.B)
        target.pc.poke(pc.U)
        target.instruction.op.poke(op)
        target.instruction.usesImmediate.poke(true.B)
        target.instruction.immediate.poke(immediate.U)
      }
      def seed(twoEdges: Boolean): Unit = {
        zero(dut.io.seed.bits)
        dut.io.seed.bits.origin.context.poke(1.U)
        dut.io.seed.bits.origin.transaction.poke(2.U)
        dut.io.seed.bits.origin.demand.poke(true.B)
        dut.io.seed.bits.value.poke(100.U)
        edge(dut.io.seed.bits.edges(0), 0x2000, IcpOp.add, 2)
        if (twoEdges) edge(dut.io.seed.bits.edges(1), 0x3000, IcpOp.load, 8)
        dut.io.seed.valid.poke(true.B)
        dut.io.seed.ready.expect(true.B)
        dut.clock.step()
        dut.io.seed.valid.poke(false.B)
      }
      var pending: Option[BigInt] = None
      var cycle = 0
      var queries = 0
      val candidates = mutable.ArrayBuffer.empty[(BigInt, BigInt)]
      def tick(loop: Boolean): Unit = {
        dut.io.graph.ready.poke((cycle % 5 != 0).B)
        dut.io.candidate.ready.poke((cycle % 7 >= 3).B)
        dut.io.graphResult.valid.poke(pending.nonEmpty.B)
        pending.foreach { id =>
          zero(dut.io.graphResult.bits)
          dut.io.graphResult.bits.context.poke(1.U)
          dut.io.graphResult.bits.transaction.poke(2.U)
          dut.io.graphResult.bits.requestId.poke(id.U)
          dut.io.graphResult.bits.hit.poke(true.B)
          if (loop) edge(dut.io.graphResult.bits.row.edges(0), 0x2000, IcpOp.add, 2)
          else edge(dut.io.graphResult.bits.row.edges(0), 0x4000, IcpOp.load, 16)
        }
        if (pending.nonEmpty && dut.io.graphResult.ready.peek().litToBoolean) pending = None
        if (dut.io.graph.valid.peek().litToBoolean && dut.io.graph.ready.peek().litToBoolean) {
          assert(pending.isEmpty)
          pending = Some(dut.io.graph.bits.requestId.peek().litValue)
          dut.io.graph.bits.pc.expect(0x2000.U)
          queries += 1
        }
        if (dut.io.candidate.valid.peek().litToBoolean && dut.io.candidate.ready.peek().litToBoolean) {
          candidates += ((dut.io.candidate.bits.pc.peek().litValue, dut.io.candidate.bits.address.peek().litValue))
          dut.io.candidate.bits.destination.expect(2.U)
        }
        dut.clock.step()
        cycle += 1
      }
      seed(twoEdges = true)
      for (_ <- 0 until 100) tick(loop = false)
      assert(candidates.toSeq == Seq((BigInt(0x3000), BigInt(108)), (BigInt(0x4000), BigInt(118))))
      assert(queries == 1 && pending.isEmpty)
      candidates.clear()
      queries = 0
      seed(twoEdges = false)
      for (_ <- 0 until 300) tick(loop = true)
      assert(queries == 15 && pending.isEmpty && candidates.isEmpty)
      dut.io.dropped.expect(0.U)
      dut.io.noConfidence.expect(0.U)
    }
  }
}
