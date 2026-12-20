package icp

import chisel3._
import chisel3.util._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import xiangshan.mem.prefetch.icp._

class IcpGraphHarness extends Module {
  val io = IO(new Bundle {
    val install = Flipped(Decoupled(new IcpInstallEdge))
    val installed = Decoupled(new IcpInstallResult)
    val query = Flipped(Decoupled(new IcpGraphQuery))
    val result = Decoupled(new IcpGraphResult)
    val sourceReady = Input(Bool())
    val source = Valid(new IcpSourceKey)
    val flush = Input(Bool())
  })
  val graph = Module(new IcpGraph)
  val offsets = Module(new IcpOffsetTable)
  graph.io.install <> io.install
  io.installed <> graph.io.installed
  graph.io.query <> io.query
  io.result <> graph.io.result
  offsets.io.request <> graph.io.offset
  graph.io.offsetResult <> offsets.io.result
  graph.io.source.ready := io.sourceReady
  io.source.valid := graph.io.source.valid
  io.source.bits := graph.io.source.bits
  graph.io.flush := io.flush
  graph.io.context := 1.U
  offsets.io.flush := io.flush
  offsets.io.context := 1.U
}

class IcpGraphTest extends AnyFlatSpec with ChiselSim {
  behavior of "IcpGraph"

  it should "share edge capacity between levels, clear displaced roots and reject tag ambiguity" in {
    simulate(new IcpGraphHarness) { dut =>
      def zero(data: Data): Unit = data match {
        case value: Bool => value.poke(false.B)
        case value: UInt => value.poke(0.U)
        case value: Aggregate => value.getElements.foreach(zero)
      }
      zero(dut.io.install.bits)
      zero(dut.io.query.bits)
      dut.io.install.valid.poke(false.B)
      dut.io.query.valid.poke(false.B)
      dut.io.installed.ready.poke(false.B)
      dut.io.result.ready.poke(false.B)
      dut.io.sourceReady.poke(true.B)
      dut.io.flush.poke(false.B)
      dut.clock.step()
      def install(from: Int, target: Int, level: Boolean = false, friendly: Boolean = true,
                  first: Boolean = true, last: Boolean = true, external: Boolean = false): Unit = {
        zero(dut.io.install.bits)
        dut.io.install.valid.poke(true.B)
        dut.io.install.bits.fromPc.poke(from.U)
        dut.io.install.bits.toPc.poke(target.U)
        dut.io.install.bits.fromInstruction.op.poke(IcpOp.load)
        dut.io.install.bits.fromInstruction.lgSize.poke(3.U)
        dut.io.install.bits.toInstruction.op.poke(IcpOp.add)
        dut.io.install.bits.fromFriendly.poke(friendly.B)
        dut.io.install.bits.level.poke(level.B)
        dut.io.install.bits.first.poke(first.B)
        dut.io.install.bits.last.poke(last.B)
        dut.io.install.bits.context.poke(1.U)
        dut.io.install.bits.external.poke(external.B)
        dut.io.install.ready.expect(true.B)
        dut.clock.step()
        dut.io.install.valid.poke(false.B)
        var waited = 0
        while (!dut.io.installed.valid.peek().litToBoolean && waited < 100) {
          dut.clock.step()
          waited += 1
        }
        assert(waited < 100)
        dut.io.installed.bits.cancelled.expect(false.B)
        dut.io.installed.ready.poke(true.B)
        dut.clock.step()
        dut.io.installed.ready.poke(false.B)
      }
      def query(pc: Int, tag: Option[Int] = None, level: Boolean = false)(check: IcpGraphResult => Unit): Unit = {
        dut.io.query.bits.pc.poke(pc.U)
        dut.io.query.bits.tag.poke(tag.getOrElse(0).U)
        dut.io.query.bits.matchTag.poke(tag.nonEmpty.B)
        dut.io.query.bits.level.poke(level.B)
        dut.io.query.bits.context.poke(1.U)
        dut.io.query.valid.poke(true.B)
        dut.io.query.ready.expect(true.B)
        dut.clock.step()
        dut.io.query.valid.poke(false.B)
        dut.io.result.valid.expect(true.B)
        check(dut.io.result.bits)
        dut.clock.step(3)
        check(dut.io.result.bits)
        dut.io.result.ready.poke(true.B)
        dut.clock.step()
        dut.io.result.ready.poke(false.B)
      }
      install(0x1000, 0x2000, first = true, last = false)
      dut.io.query.ready.expect(false.B)
      install(0x1000, 0x3000, level = true, first = false, last = true)
      query(0x1000) { result =>
        result.hit.expect(true.B)
        result.row.root(0).expect(true.B)
        result.row.root(1).expect(true.B)
      }
      install(0x1000, 0x2000)
      install(0x1000, 0x4000, friendly = false)
      query(0x1000) { result =>
        result.row.root(0).expect(true.B)
        result.row.root(1).expect(false.B)
        result.row.friendly(0).expect(false.B)
        result.row.edges(0).pc.expect(0x2000.U)
        result.row.edges(0).count.expect(2.U)
        result.row.edges(1).pc.expect(0x4000.U)
      }
      for (_ <- 0 until 260) install(0x1000, 0x2000)
      query(0x1000) { _.row.edges(0).count.expect(255.U) }
      val tag = (0x1000 >> 4) ^ (0x1000 >> 10)
      query(0, Some((tag & 63) << 4)) { _.hit.expect(true.B) }
      install(0x1410, 0x5000)
      query(0, Some((tag & 63) << 4)) { result =>
        result.hit.expect(false.B)
        result.alias.expect(true.B)
      }
      query(0x1410) { _.hit.expect(true.B) }
      dut.io.flush.poke(true.B)
      dut.clock.step()
      dut.io.flush.poke(false.B)
      query(0x1000) { _.hit.expect(false.B) }
    }
  }
}
