package prism

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import xiangshan.{TlbCsrBundle, XSCoreParameters, XSCoreParamsKey}
import xiangshan.mem.prefetch.prism.PrismPc

class PrismPcHarness extends Module {
  implicit val p: Parameters = Parameters.empty.alterPartial {
    case XSCoreParamsKey => XSCoreParameters()
  }
  val io = IO(new Bundle {
    val pc = Input(UInt(50.W))
    val imode = Input(UInt(2.W))
    val satp = Input(UInt(4.W))
    val vsatp = Input(UInt(4.W))
    val instructionVirtual = Input(Bool())
    val dataVirtual = Input(Bool())
    val full = Output(UInt(64.W))
    val isRvc = Input(Bool())
    val loadPc = Output(UInt(64.W))
  })
  val csr = WireInit(0.U.asTypeOf(new TlbCsrBundle))
  csr.priv.imode := io.imode
  csr.satp.mode := io.satp
  csr.vsatp.mode := io.vsatp
  csr.priv.fenceVirt := io.instructionVirtual
  csr.priv.virt := io.dataVirtual
  io.full := PrismPc.expand(io.pc, csr)
  io.loadPc := PrismPc.expand(PrismPc.instructionStart(io.pc, io.isRvc), csr)
}

class PrismPcTest extends AnyFlatSpec with ChiselSim {
  behavior of "PRISM original PC"
  it should "restore the instruction translation mode and ignore the data MPRV mode" in {
    simulate(new PrismPcHarness) { dut =>
      dut.io.imode.poke(1.U)
      dut.io.isRvc.poke(true.B)
      dut.io.satp.poke(8.U)
      dut.io.vsatp.poke(9.U)
      dut.io.instructionVirtual.poke(false.B)
      dut.io.dataVirtual.poke(true.B)
      val mask64 = (BigInt(1) << 64) - 1
      val low39 = (BigInt(1) << 38) | 0x1234
      dut.io.pc.poke(low39.U)
      dut.io.full.expect((low39 | (mask64 ^ ((BigInt(1) << 39) - 1))).U)
      dut.io.instructionVirtual.poke(true.B)
      val low48 = (BigInt(1) << 47) | 0x5678
      dut.io.pc.poke(low48.U)
      dut.io.full.expect((low48 | (mask64 ^ ((BigInt(1) << 48) - 1))).U)
      dut.io.vsatp.poke(0.U)
      dut.io.full.expect(low48.U)
      dut.io.imode.poke(3.U)
      dut.io.instructionVirtual.poke(false.B)
      dut.io.pc.poke(low39.U)
      dut.io.full.expect(low39.U)
      for ((last, rvc, expected) <- Seq(
        (BigInt(0x80001002L), false, BigInt(0x80001000L)),
        (BigInt(0x80001002L), true, BigInt(0x80001002L)),
        (BigInt(0x80001040L), false, BigInt(0x8000103eL)),
        (BigInt(0x80002000L), false, BigInt(0x80001ffeL)))) {
        dut.io.pc.poke(last.U)
        dut.io.isRvc.poke(rvc.B)
        dut.io.loadPc.expect(expected.U)
      }
      dut.io.imode.poke(1.U)
      dut.io.satp.poke(8.U)
      dut.io.pc.poke(((BigInt(1) << 39) - 2).U)
      dut.io.isRvc.poke(false.B)
      dut.io.loadPc.expect((mask64 - 3).U)
    }
  }
}
