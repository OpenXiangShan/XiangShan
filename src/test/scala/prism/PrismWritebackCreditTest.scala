package prism

import chisel3._
import chisel3.util._
import chisel3.simulator.scalatest.ChiselSim
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import utility.{PerfCounterOptions, PerfCounterOptionsKey, XSPerfLevel}
import xscache.chi._
import xscache.openLLC._
import xscache.prism._

class PrismWritebackCreditHarness(implicit p: Parameters) extends Module {
  val io = IO(new Bundle {
    val start = Input(Bool())
    val startReady = Output(Bool())
    val reqCredit = Input(Bool())
    val datCredit = Input(Bool())
    val response = Flipped(Valid(new CHIRSP))
    val injectRequest = Flipped(Valid(new CHIREQ))
    val injectData = Flipped(Valid(new CHIDAT))
    val request = Valid(new CHIREQ)
    val data = Valid(new CHIDAT)
    val localRequest = Output(Bool())
    val requestId = Output(UInt(12.W))
    val localData = Output(Bool())
    val rejected = Output(UInt(64.W))
    val done = Output(Bool())
    val error = Output(Bool())
    val finish = Input(Bool())
  })
  val writeback = Module(new PrismWriteback)
  val txreq = Module(new TXREQ)
  val txdat = Module(new TXDAT)
  val link = Module(new SNLinkMonitor)
  val requestQueue = Module(new Queue(new Task, 1))
  writeback.io.bank := 1.U
  writeback.io.nodeID := 2.U
  writeback.io.victim.valid := io.start
  writeback.io.victim.bits := 0.U.asTypeOf(writeback.io.victim.bits)
  writeback.io.victim.bits.tag := 0x1234.U
  writeback.io.victim.bits.set := 3.U
  writeback.io.victim.bits.way := 7.U
  writeback.io.victim.bits.epoch := 9.U
  writeback.io.victim.bits.data.data(0).data := "h12345678".U
  writeback.io.victim.bits.data.data(1).data := "habcdef01".U
  io.startReady := writeback.io.victim.ready
  requestQueue.io.enq <> writeback.io.request
  txreq.io.task <> requestQueue.io.deq
  txdat.io.task <> writeback.io.data
  link.io.in.tx.req <> txreq.io.req
  link.io.in.tx.dat <> txdat.io.dat
  link.io.in.rx.rsp.ready := true.B
  link.io.in.rx.dat.ready := true.B
  link.io.nodeID := 2.U
  link.io.out.rxsactive := true.B
  link.io.out.tx.linkactiveack := true.B
  link.io.out.rx.linkactivereq := true.B
  link.io.out.tx.req.lcrdv := io.reqCredit
  link.io.out.tx.dat.lcrdv := io.datCredit
  link.io.out.rx.rsp.flitv := false.B
  link.io.out.rx.rsp.flitpend := false.B
  link.io.out.rx.rsp.flit := 0.U
  link.io.out.rx.dat.flitv := false.B
  link.io.out.rx.dat.flitpend := false.B
  link.io.out.rx.dat.flit := 0.U
  io.request.valid := link.io.out.tx.req.flitv
  io.request.bits := PrismChiFlit.unpack(link.io.out.tx.req.flit, new CHIREQ)
  io.data.valid := link.io.out.tx.dat.flitv
  io.data.bits := PrismChiFlit.unpack(link.io.out.tx.dat.flit, new CHIDAT)
  writeback.io.externalRequest.valid := io.request.valid || io.injectRequest.valid
  writeback.io.externalRequest.bits := Mux(io.injectRequest.valid, io.injectRequest.bits, io.request.bits)
  writeback.io.externalData.valid := io.data.valid || io.injectData.valid
  writeback.io.externalData.bits := Mux(io.injectData.valid, io.injectData.bits, io.data.bits)
  writeback.io.response := io.response
  io.localRequest := writeback.io.request.fire
  io.requestId := writeback.io.request.bits.txnID
  io.localData := writeback.io.data.fire
  io.rejected := writeback.io.rejected
  io.done := writeback.io.complete.valid
  io.error := writeback.io.complete.bits.error
  writeback.io.complete.ready := io.finish
}

class PrismWritebackCreditTest extends AnyFlatSpec with ChiselSim {
  private implicit val parameters: Parameters = Parameters.empty.alterPartial {
    case CHIIssue => Issue.Eb
    case PerfCounterOptionsKey => PerfCounterOptions(false, false, XSPerfLevel.NORMAL, 0)
    case OpenLLCParamKey => OpenLLCParam(ways = 16, sets = 8, banks = 4, fullAddressBits = 48)
  }
  behavior of "PRISM SN writeback credit completion"

  it should "wait for physical request and both credited data flits while rejecting unrelated or duplicate responses" in {
    simulate(new PrismWritebackCreditHarness) { dut =>
      dut.io.start.poke(false.B)
      dut.io.reqCredit.poke(false.B)
      dut.io.datCredit.poke(false.B)
      dut.io.response.valid.poke(false.B)
      dut.io.injectRequest.valid.poke(false.B)
      dut.io.injectData.valid.poke(false.B)
      dut.io.finish.poke(false.B)
      dut.clock.step(5)
      def response(combined: Boolean, comp: Boolean = false, src: Int = 0, tgt: Int = 2,
                   dbid: Int = 17, error: Int = 0, opcode: Int = 0): Unit = {
        dut.io.response.bits.txnID.poke(dut.io.requestId.peek().litValue.U)
        val selectedOpcode = if (opcode != 0) opcode else if (comp) 4 else if (combined) 5 else 6
        dut.io.response.bits.opcode.poke(selectedOpcode.U)
        dut.io.response.bits.srcID.poke(src.U)
        dut.io.response.bits.tgtID.poke(tgt.U)
        dut.io.response.bits.dbID.poke(dbid.U)
        dut.io.response.bits.respErr.poke(error.U)
        dut.io.response.valid.poke(true.B)
        dut.clock.step()
        dut.io.response.valid.poke(false.B)
      }
      def badRequest(allowRetry: Boolean, pCrdType: Int): Unit = {
        dut.io.injectRequest.bits.txnID.poke(dut.io.requestId.peek().litValue.U)
        dut.io.injectRequest.bits.srcID.poke(2.U)
        dut.io.injectRequest.bits.tgtID.poke(0.U)
        dut.io.injectRequest.bits.opcode.poke(0x1d.U)
        dut.io.injectRequest.bits.addr.poke(((BigInt(0x1234) << 11) | (3 << 8) | 64).U)
        dut.io.injectRequest.bits.size.poke(6.U)
        dut.io.injectRequest.bits.allowRetry.poke(allowRetry.B)
        dut.io.injectRequest.bits.pCrdType.poke(pCrdType.U)
        dut.io.injectRequest.valid.poke(true.B)
        dut.clock.step()
        dut.io.injectRequest.valid.poke(false.B)
      }
      def badData(id: Int, src: Int = 2, data: BigInt = BigInt("12345678", 16),
                  be: BigInt = BigInt("ffffffff", 16)): Unit = {
        dut.io.injectData.bits.opcode.poke(3.U)
        dut.io.injectData.bits.txnID.poke(17.U)
        dut.io.injectData.bits.srcID.poke(src.U)
        dut.io.injectData.bits.tgtID.poke(0.U)
        dut.io.injectData.bits.dataID.poke(id.U)
        dut.io.injectData.bits.be.poke(be.U)
        dut.io.injectData.bits.data.poke(data.U)
        dut.io.injectData.valid.poke(true.B)
        dut.clock.step()
        dut.io.injectData.valid.poke(false.B)
      }
      var rejects = BigInt(0)
      for (responseOrder <- Seq("combined", "dbid-first", "comp-first"); error <- Seq(0, 2)) {
        val combined = responseOrder == "combined"
        val compFirst = responseOrder == "comp-first"
        dut.io.startReady.expect(true.B)
        dut.io.start.poke(true.B)
        dut.clock.step()
        dut.io.start.poke(false.B)
        dut.io.localRequest.expect(true.B)
        dut.clock.step(5)
        dut.io.request.valid.expect(false.B)
        badRequest(allowRetry = false, pCrdType = 0)
        badRequest(allowRetry = true, pCrdType = 1)
        rejects += 2
        response(combined = true)
        rejects += 1
        dut.io.rejected.expect(rejects.U)
        dut.io.localData.expect(false.B)
        dut.io.reqCredit.poke(true.B)
        dut.clock.step()
        dut.io.reqCredit.poke(false.B)
        var cycles = 0
        while (!dut.io.request.valid.peek().litToBoolean && cycles < 20) {
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 20)
        dut.io.request.bits.srcID.expect(2.U)
        dut.io.request.bits.tgtID.expect(0.U)
        dut.io.request.bits.txnID.expect(dut.io.requestId.peek())
        dut.io.request.bits.size.expect(6.U)
        dut.io.request.bits.allowRetry.expect(true.B)
        dut.io.request.bits.pCrdType.expect(0.U)
        dut.clock.step()
        response(combined = true, src = 1)
        response(combined = true, tgt = 1)
        response(combined = true, dbid = 65)
        response(combined = true, opcode = 3)
        response(combined = true, opcode = 7)
        rejects += 5
        dut.io.rejected.expect(rejects.U)
        if (compFirst) response(combined = false, comp = true, error = error)
        response(combined, error = error)
        dut.clock.step(3)
        dut.io.data.valid.expect(false.B)
        dut.io.done.expect(false.B)
        response(combined = true, dbid = 18)
        rejects += 1
        badData(1)
        badData(3)
        badData(0, src = 3)
        badData(0, data = 1)
        badData(0, be = 1)
        rejects += 5
        dut.io.rejected.expect(rejects.U)
        for (beat <- 0 until 2) {
          dut.io.datCredit.poke(true.B)
          dut.clock.step()
          dut.io.datCredit.poke(false.B)
          cycles = 0
          while (!dut.io.data.valid.peek().litToBoolean && cycles < 20) {
            dut.clock.step()
            cycles += 1
          }
          assert(cycles < 20)
          dut.io.data.bits.srcID.expect(2.U)
          dut.io.data.bits.tgtID.expect(0.U)
          dut.io.data.bits.txnID.expect(17.U)
          dut.io.data.bits.dataID.expect((beat * 2).U)
          dut.io.data.bits.data.expect((if (beat == 0) BigInt("12345678", 16) else BigInt("abcdef01", 16)).U)
          dut.io.done.expect(false.B)
          dut.clock.step()
          if (beat == 0) {
            badData(0)
            rejects += 1
            dut.io.rejected.expect(rejects.U)
            dut.clock.step(5)
            dut.io.done.expect(false.B)
          }
        }
        dut.io.done.expect((combined || compFirst).B)
        if (responseOrder == "dbid-first") response(combined = false, comp = true, error = error)
        dut.io.done.expect(true.B)
        dut.io.error.expect((error != 0).B)
        dut.clock.step(3)
        dut.io.done.expect(true.B)
        dut.io.finish.poke(true.B)
        dut.clock.step()
        dut.io.finish.poke(false.B)
      }
    }
  }
}
