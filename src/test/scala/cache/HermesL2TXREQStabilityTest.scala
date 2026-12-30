package cache

import chisel3._
import chisel3.util._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import org.chipsalliance.cde.config.Parameters
import utility.{TwoLevelRRArbiter, PerfCounterOptionsKey, PerfCounterOptions, XSPerfLevel}
import xscache.coupledL2.TXREQMerge
import xscache.chi.{Decoupled2LCredit, LinkStates}

class HermesL2TestReq extends Bundle {
  val addr = UInt(40.W)
  val txnID = UInt(12.W)
  val opcode = UInt(7.W)
  val source = UInt(8.W)
  val payload = UInt(32.W)
}

class HermesL2TXREQHarness extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Vec(4, Decoupled(new HermesL2TestReq)))
    val out = Decoupled(new HermesL2TestReq)
    val outBits = Output(UInt((40 + 12 + 7 + 8 + 32).W))
  })
  val arb = Module(new TwoLevelRRArbiter(new HermesL2TestReq, 3))
  arb.io.in <> io.in.take(3)
  val normal = Wire(Decoupled(new HermesL2TestReq))
  normal <> arb.io.out
  normal.bits.txnID := MuxLookup(arb.io.chosen, arb.io.out.bits.txnID)(Seq(
    1.U -> ("h800".U | arb.io.out.bits.txnID(10, 0)),
    2.U -> ("h400".U | arb.io.out.bits.txnID(9, 0))
  ))
  val hint = Wire(Decoupled(new HermesL2TestReq))
  hint <> io.in(3)
  hint.bits.txnID := "h7ff".U
  io.out <> TXREQMerge(normal, Some(hint))
  io.outBits := Cat(io.out.bits.getElements.map(_.asUInt))
}

class HermesL2PhysicalTXREQHarness extends Module {
  implicit val p: Parameters = Parameters.empty.alterPartial {
    case PerfCounterOptionsKey => PerfCounterOptions(false, false, XSPerfLevel.CRITICAL, 0)
  }
  val io = IO(new Bundle {
    val in = Flipped(Vec(4, Decoupled(new HermesL2TestReq)))
    val credit = Input(Bool())
    val physicalValid = Output(Bool())
    val physicalBits = Output(UInt((40 + 12 + 7 + 8 + 32).W))
    val selectedBits = Output(UInt((40 + 12 + 7 + 8 + 32).W))
  })
  val source = Module(new HermesL2TXREQHarness)
  source.io.in <> io.in
  val link = Module(new Decoupled2LCredit(new HermesL2TestReq))
  link.io.in <> source.io.out
  link.io.state.state := LinkStates.RUN
  link.io.out.lcrdv := io.credit
  io.physicalValid := link.io.out.flitv
  io.physicalBits := link.io.out.flit
  io.selectedBits := source.io.outBits
}

class HermesL2TXREQStabilityTest extends AnyFlatSpec with ChiselSim {
  private def init(in: Vec[DecoupledIO[HermesL2TestReq]]): Unit = {
    for (i <- 0 until 4) {
      in(i).valid.poke(false.B)
      in(i).bits.addr.poke((0x80001000L + i * 64).U)
      in(i).bits.txnID.poke((i + 1).U)
      in(i).bits.opcode.poke((i + 10).U)
      in(i).bits.source.poke(i.U)
      in(i).bits.payload.poke((100 + i).U)
    }
  }
  behavior of "zero-stage L2 TXREQ merge"
  it should "retain the hint at its source and prioritize normal rewritten requests until actual fire" in {
    simulate(new HermesL2TXREQHarness) { c =>
      init(c.io.in)
      c.io.out.ready.poke(false.B)
      c.io.in(3).valid.poke(true.B)
      c.io.out.bits.txnID.expect("h7ff".U)
      c.io.in(3).ready.expect(false.B)
      c.clock.step(2)
      c.io.in(0).valid.poke(true.B)
      c.io.out.bits.txnID.expect(1.U)
      c.io.in(0).ready.expect(false.B)
      c.clock.step(2)
      c.io.in(2).valid.poke(true.B)
      c.io.out.bits.txnID.expect("h403".U)
      c.clock.step(2)
      c.io.out.ready.poke(true.B)
      c.io.in(2).ready.expect(true.B)
      c.io.in(3).ready.expect(false.B)
      c.clock.step()
      c.io.in(2).valid.poke(false.B)
      c.io.out.bits.txnID.expect(1.U)
      c.clock.step()
      c.io.in(0).valid.poke(false.B)
      c.io.out.bits.txnID.expect("h7ff".U)
      c.io.in(3).ready.expect(true.B)
      c.clock.step()
      c.io.in(3).valid.poke(false.B)
      c.io.out.valid.expect(false.B)
    }
  }
  it should "not add a normal TXREQ pipeline stage when the receiver is ready" in {
    simulate(new HermesL2TXREQHarness) { c =>
      init(c.io.in)
      c.io.out.ready.poke(true.B)
      c.io.in(0).valid.poke(true.B)
      c.io.out.valid.expect(true.B)
      c.io.out.bits.txnID.expect(1.U)
      c.io.in(0).ready.expect(true.B)
      c.clock.step()
      c.io.in(0).valid.poke(false.B)
      c.io.out.valid.expect(false.B)
    }
  }
  it should "capture the correct physical CHI flit only when a real link credit permits fire" in {
    simulate(new HermesL2PhysicalTXREQHarness) { c =>
      init(c.io.in)
      c.io.credit.poke(false.B)
      c.io.in(3).valid.poke(true.B)
      c.clock.step(2)
      c.io.physicalValid.expect(false.B)
      c.io.in(3).ready.expect(false.B)
      c.io.in(0).valid.poke(true.B)
      c.clock.step(2)
      c.io.physicalValid.expect(false.B)
      for (source <- Seq(0, 2, 3)) {
        if (source == 2) c.io.in(2).valid.poke(true.B)
        c.io.credit.poke(true.B)
        c.clock.step()
        c.io.credit.poke(false.B)
        c.io.in(source).ready.expect(true.B)
        val expected = c.io.selectedBits.peek().litValue
        c.clock.step()
        c.io.in(source).valid.poke(false.B)
        c.io.physicalValid.expect(true.B)
        c.io.physicalBits.expect(expected.U)
        c.clock.step(2)
        c.io.physicalValid.expect(false.B)
      }
    }
  }
}
