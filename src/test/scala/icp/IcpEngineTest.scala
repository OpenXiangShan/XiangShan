package icp

import chisel3._
import chisel3.util._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import xscache.icp._
import xiangshan.mem.prefetch.icp._

class IcpEngineHarness extends Module {
  val io = IO(new Bundle {
    val access = Flipped(Decoupled(new IcpAccess))
    val install = Flipped(Decoupled(new IcpInstallEdge))
    val installed = Decoupled(new IcpInstallResult)
    val observe = Input(Vec(8, Valid(new IcpSourceObservation)))
    val capture = Flipped(Vec(2, Valid(new IcpTargetCapture(4))))
    val fill = Flipped(Vec(1, Valid(new IcpCompletedFill(4))))
    val prediction = Decoupled(new IcpPrediction)
    val learningFlush = Input(Bool())
    val requestFlush = Input(Bool())
    val context = Input(UInt(8.W))
    val transaction = Input(UInt(8.W))
    val activeFills = Output(UInt(4.W))
    val installedEdges = Output(UInt(64.W))
  })
  val engine = Module(new IcpEngine)
  val source = Module(new IcpSourceTable)
  val tracker = Module(new IcpFillTracker(4, 2, 1, 4, 0))
  engine.io.access <> io.access
  engine.io.install <> io.install
  io.installed <> engine.io.installed
  engine.io.candidates.ready := true.B
  source.io.allocate <> engine.io.sourceAllocate
  source.io.query <> engine.io.source
  engine.io.sourceResult <> source.io.result
  source.io.observe := io.observe
  source.io.context := io.context
  source.io.flush := io.learningFlush
  tracker.io.capture := io.capture
  tracker.io.fill := io.fill
  tracker.io.flush := io.learningFlush || io.requestFlush
  engine.io.descriptor <> tracker.io.descriptor
  tracker.io.extract <> engine.io.extract
  engine.io.value <> tracker.io.value
  io.prediction <> engine.io.prediction
  engine.io.context := io.context
  engine.io.transaction := io.transaction
  engine.io.learningFlush := io.learningFlush
  engine.io.requestFlush := io.requestFlush
  io.activeFills := engine.io.activeFills
  io.installedEdges := engine.io.installedEdges
}

class IcpEngineTest extends AnyFlatSpec with ChiselSim {
  behavior of "IcpEngine"

  it should "replay actual local fill data through learned edges and preserve demand versus basic destination" in {
    simulate(new IcpEngineHarness) { dut =>
      def zero(data: Data): Unit = data match {
        case value: Bool => value.poke(false.B)
        case value: UInt => value.poke(0.U)
        case value: Aggregate => value.getElements.foreach(zero)
      }
      zero(dut.io.access.bits)
      zero(dut.io.install.bits)
      zero(dut.io.observe)
      zero(dut.io.capture)
      zero(dut.io.fill)
      dut.io.access.valid.poke(false.B)
      dut.io.install.valid.poke(false.B)
      dut.io.installed.ready.poke(true.B)
      dut.io.prediction.ready.poke(false.B)
      dut.io.learningFlush.poke(false.B)
      dut.io.requestFlush.poke(false.B)
      dut.io.context.poke(1.U)
      dut.io.transaction.poke(2.U)
      dut.clock.step()
      def waitUntil(test: => Boolean): Unit = {
        var cycles = 0
        while (!test && cycles < 300) {
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 300)
      }
      def install(index: Int, from: Int, target: Int, operation: UInt,
                  immediate: Int = 0, external: Boolean = false): Unit = {
        zero(dut.io.install.bits)
        val edge = dut.io.install.bits
        edge.context.poke(1.U)
        edge.treeId.poke(4.U)
        edge.sequence.poke(index.U)
        edge.first.poke((index == 0).B)
        edge.last.poke((index == 2).B)
        edge.fromPc.poke(from.U)
        edge.fromInstruction.op.poke((if (index == 0) IcpOp.load else IcpOp.add))
        edge.fromInstruction.lgSize.poke(2.U)
        edge.fromFriendly.poke(true.B)
        edge.toPc.poke(target.U)
        edge.toInstruction.op.poke(operation)
        edge.toInstruction.immediate.poke(immediate.U)
        edge.toInstruction.usesImmediate.poke((!external).B)
        edge.external.poke(external.B)
        dut.io.install.valid.poke(true.B)
        waitUntil(dut.io.install.ready.peek().litToBoolean)
        dut.clock.step()
        dut.io.install.valid.poke(false.B)
        waitUntil(dut.io.installed.valid.peek().litToBoolean)
        dut.io.installed.bits.cancelled.expect(false.B)
        dut.clock.step()
      }
      install(0, 0x1000, 0x2000, IcpOp.shl, immediate = 2)
      install(1, 0x2000, 0x3000, IcpOp.add, external = true)
      install(2, 0x3000, 0x4000, IcpOp.load)
      dut.io.installedEdges.expect(3.U)
      for (_ <- 0 until 2) {
        dut.io.observe(0).valid.poke(true.B)
        dut.io.observe(0).bits.pc.poke(0x3000.U)
        dut.io.observe(0).bits.context.poke(1.U)
        dut.io.observe(0).bits.value(1).poke(0x4000.U)
        dut.io.observe(0).bits.valueValid(1).poke(true.B)
        dut.clock.step()
      }
      dut.io.observe(0).valid.poke(false.B)
      val pc = BigInt(0x1000)
      val tag = (4 until 64 by 6).map(low => (pc >> low) & 63).foldLeft(BigInt(0))(_ ^ _).toInt << 4
      def fill(generation: Int, demand: Boolean): Unit = {
        val capture = dut.io.capture(0)
        capture.valid.poke(true.B)
        capture.bits.allocate.poke(true.B)
        capture.bits.generation.poke(generation.U)
        capture.bits.line.poke((100 + generation).U)
        capture.bits.context.poke(1.U)
        capture.bits.transaction.poke(2.U)
        capture.bits.target.valid.poke(true.B)
        capture.bits.target.pcTag.poke(tag.U)
        capture.bits.target.offset.poke(4.U)
        capture.bits.target.lgSize.poke(2.U)
        capture.bits.target.sizeValid.poke(demand.B)
        capture.bits.target.demand.poke(demand.B)
        dut.clock.step()
        capture.valid.poke(false.B)
        dut.io.fill(0).valid.poke(true.B)
        dut.io.fill(0).bits.generation.poke(generation.U)
        dut.io.fill(0).bits.line.poke((100 + generation).U)
        dut.io.fill(0).bits.usable.poke(true.B)
        dut.io.fill(0).bits.data.poke((BigInt(9) << 32).U)
        dut.clock.step()
        dut.io.fill(0).valid.poke(false.B)
      }
      fill(1, demand = true)
      waitUntil(dut.io.prediction.valid.peek().litToBoolean)
      dut.io.prediction.bits.address.expect(0x4024.U)
      dut.io.prediction.bits.pc.expect(0x4000.U)
      dut.io.prediction.bits.destination.expect(2.U)
      dut.clock.step(4)
      dut.io.prediction.bits.address.expect(0x4024.U)
      dut.io.prediction.ready.poke(true.B)
      dut.clock.step()
      dut.io.prediction.ready.poke(false.B)
      dut.io.access.bits.pc.poke(0x1000.U)
      dut.io.access.bits.offset.poke(4.U)
      dut.io.access.bits.lgSize.poke(2.U)
      dut.io.access.bits.context.poke(1.U)
      dut.io.access.bits.transaction.poke(2.U)
      dut.io.access.valid.poke(true.B)
      waitUntil(dut.io.access.ready.peek().litToBoolean)
      dut.clock.step()
      dut.io.access.valid.poke(false.B)
      dut.clock.step(15)
      fill(2, demand = false)
      waitUntil(dut.io.prediction.valid.peek().litToBoolean)
      dut.io.prediction.bits.address.expect(0x4024.U)
      dut.io.prediction.bits.destination.expect(0.U)
      dut.io.prediction.ready.poke(true.B)
      dut.clock.step()
      waitUntil(dut.io.activeFills.peek().litValue == 0)
      dut.io.learningFlush.poke(true.B)
      dut.clock.step()
      dut.io.learningFlush.poke(false.B)
      dut.io.context.poke(2.U)
      fill(3, demand = true)
      dut.clock.step(60)
      dut.io.prediction.valid.expect(false.B)
      dut.io.activeFills.expect(0.U)
    }
  }
}
