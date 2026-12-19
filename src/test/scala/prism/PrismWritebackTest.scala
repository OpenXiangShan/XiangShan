package prism

import chisel3._
import chisel3.util._
import chisel3.simulator.scalatest.ChiselSim
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import xscache.chi.{CHIIssue, HasCHIOpcodes, Issue}
import xscache.openLLC._

class PrismWritebackHarness(implicit val p: Parameters) extends Module with HasCHIOpcodes {
  val io = IO(new Bundle {
    val start = Input(Bool())
    val startReady = Output(Bool())
    val requestReady = Input(Bool())
    val requestValid = Output(Bool())
    val requestId = Output(UInt(12.W))
    val requestAllowRetry = Output(Bool())
    val requestPCrdType = Output(UInt(4.W))
    val response = Input(Bool())
    val combined = Input(Bool())
    val compOnly = Input(Bool())
    val ready = Input(Bool())
    val dataValid = Output(Bool())
    val beat = Output(UInt(2.W))
    val data = Output(UInt(256.W))
    val target = Output(UInt(12.W))
    val dbid = Output(UInt(12.W))
    val done = Output(Bool())
    val finish = Input(Bool())
  })
  val writeback = Module(new PrismWriteback)
  val txdat = Module(new TXDAT)
  writeback.io.bank := 2.U
  writeback.io.nodeID := 2.U
  writeback.io.victim.valid := io.start
  writeback.io.victim.bits := 0.U.asTypeOf(writeback.io.victim.bits)
  writeback.io.victim.bits.set := 3.U
  writeback.io.victim.bits.way := 7.U
  writeback.io.victim.bits.tag := 0x1234.U
  writeback.io.victim.bits.epoch := 9.U
  writeback.io.victim.bits.data.data(0).data := "h12345678".U
  writeback.io.victim.bits.data.data(1).data := "habcdef01".U
  io.startReady := writeback.io.victim.ready
  writeback.io.request.ready := io.requestReady
  io.requestValid := writeback.io.request.valid
  io.requestId := writeback.io.request.bits.txnID
  io.requestAllowRetry := writeback.io.request.bits.allowRetry
  io.requestPCrdType := writeback.io.request.bits.pCrdType
  writeback.io.response.valid := io.response
  writeback.io.response.bits := 0.U.asTypeOf(writeback.io.response.bits)
  writeback.io.response.bits.txnID := io.requestId
  writeback.io.response.bits.opcode := Mux(io.compOnly, Comp, Mux(io.combined, CompDBIDResp, DBIDResp))
  writeback.io.response.bits.dbID := 0x35.U
  writeback.io.response.bits.srcID := 0.U
  writeback.io.response.bits.tgtID := 2.U
  writeback.io.externalRequest.valid := RegNext(writeback.io.request.fire, false.B)
  writeback.io.externalRequest.bits := RegEnable(writeback.io.request.bits.toCHIREQBundle(),
    writeback.io.request.fire)
  txdat.io.task <> writeback.io.data
  txdat.io.dat.ready := io.ready
  writeback.io.externalData.valid := RegNext(txdat.io.dat.fire, false.B)
  writeback.io.externalData.bits := RegEnable(txdat.io.dat.bits, txdat.io.dat.fire)
  io.dataValid := txdat.io.dat.valid
  io.beat := txdat.io.dat.bits.dataID
  io.data := txdat.io.dat.bits.data
  io.target := txdat.io.dat.bits.tgtID
  io.dbid := txdat.io.dat.bits.txnID
  io.done := writeback.io.complete.valid
  writeback.io.complete.ready := io.finish
}

class PrismWritebackTest extends AnyFlatSpec with ChiselSim {
  private implicit val parameters: Parameters = Parameters.empty.alterPartial {
    case CHIIssue => Issue.Eb
    case OpenLLCParamKey => OpenLLCParam(ways = 16, sets = 8, banks = 4, fullAddressBits = 48)
  }
  behavior of "PrismWriteback"

  it should "retain the victim until external last beat and Comp both arrive" in {
    simulate(new PrismWritebackHarness) { dut =>
      dut.io.start.poke(false.B)
      dut.io.requestReady.poke(false.B)
      dut.io.response.poke(false.B)
      dut.io.combined.poke(true.B)
      dut.io.compOnly.poke(false.B)
      dut.io.ready.poke(false.B)
      dut.io.finish.poke(false.B)
      dut.clock.step()

      for (combined <- Seq(true, false)) {
        dut.io.startReady.expect(true.B)
        dut.io.start.poke(true.B)
        dut.clock.step()
        dut.io.start.poke(false.B)
        dut.io.requestValid.expect(true.B)
        dut.io.requestAllowRetry.expect(true.B)
        dut.io.requestPCrdType.expect(0.U)
        val id = dut.io.requestId.peek().litValue
        dut.clock.step(3)
        dut.io.requestId.expect(id.U)
        dut.io.requestReady.poke(true.B)
        dut.clock.step()
        dut.io.requestReady.poke(false.B)
        dut.clock.step()
        dut.io.combined.poke(combined.B)
        dut.io.response.poke(true.B)
        dut.clock.step()
        dut.io.response.poke(false.B)
        dut.clock.step(2)
        dut.io.dataValid.expect(true.B)
        dut.io.target.expect(0.U)
        dut.io.dbid.expect(0x35.U)
        dut.io.beat.expect(0.U)
        dut.io.data.expect("h12345678".U)
        dut.io.done.expect(false.B)
        dut.io.ready.poke(true.B)
        dut.clock.step()
        dut.io.ready.poke(false.B)
        dut.io.beat.expect(2.U)
        dut.io.data.expect("habcdef01".U)
        dut.clock.step(5)
        dut.io.done.expect(false.B)
        dut.io.startReady.expect(false.B)
        dut.io.ready.poke(true.B)
        dut.clock.step()
        dut.io.ready.poke(false.B)
        dut.io.done.expect(false.B)
        dut.clock.step()
        dut.io.done.expect(combined.B)
        if (!combined) {
          dut.io.compOnly.poke(true.B)
          dut.io.response.poke(true.B)
          dut.clock.step()
          dut.io.response.poke(false.B)
          dut.io.compOnly.poke(false.B)
        }
        dut.io.done.expect(true.B)
        dut.clock.step(3)
        dut.io.done.expect(true.B)
        dut.io.finish.poke(true.B)
        dut.clock.step()
        dut.io.finish.poke(false.B)
      }
    }
  }
}
