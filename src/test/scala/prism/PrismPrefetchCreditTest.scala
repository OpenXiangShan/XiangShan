package prism

import chisel3._
import chisel3.reflect.DataMirror
import chisel3.simulator.scalatest.ChiselSim
import chisel3.util._
import chisel3.util.experimental.BoringUtils
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import utility.MemReqSource
import xscache.chi._
import xscache.coupledL2._
import xscache.coupledL2.prefetch._
import xscache.prism._

/** Exercise the production prefetch queues, Slice and credit converter in one clock domain. */
class PrismPrefetchCreditHarness(implicit val p: Parameters) extends Module {
  val io = IO(new Bundle {
    val candidate = Flipped(Decoupled(new PrefetchReq))
    val permission = Input(new PrismPermission)
    val holdHint = Input(Bool())
    val requestCredit = Input(Bool())
    val responseCredit = Input(Bool())
    val response = Flipped(Decoupled(new CHIRSP))
    val data = Flipped(Decoupled(new CHIDAT))
    val request = Valid(new CHIREQ)
    val committed = Output(Bool())
    val cancelled = Output(Bool())
    val hint = Output(Bool())
    val overwritten = Output(Bool())
    val creditGranted = Output(Bool())
    val allocated = Output(UInt(4.W))
    val idle = Output(Bool())
  })
  def tieInputs(data: Data): Unit = data match {
    case aggregate: Aggregate => aggregate.getElements.foreach(tieInputs)
    case leaf if DataMirror.directionOf(leaf) == ActualDirection.Input => leaf := 0.U.asTypeOf(leaf)
    case _ =>
  }
  val prefetcher = Module(new Prefetcher)
  val slice = Module(new Slice)
  val link = Module(new LinkMonitor)
  tieInputs(prefetcher.io)
  tieInputs(prefetcher.pfCtrlFromCore)
  tieInputs(prefetcher.pfFeedbackVec)
  tieInputs(slice.io)
  prefetcher.hartId := 0.U
  prefetcher.io.prism.get <> io.candidate
  prefetcher.io.prismPermissionEpoch.get := io.permission.epoch
  prefetcher.io.prismKill.get := io.permission.kill
  prefetcher.io.stash_txreq.ready := true.B
  prefetcher.io.tlb_req.req.ready := true.B
  prefetcher.io.req.foreach(_.ready := true.B)
  slice.io.prefetch.get.req.valid := prefetcher.io.req(0).valid && !io.holdHint
  slice.io.prefetch.get.req.bits := prefetcher.io.req(0).bits
  prefetcher.io.req(0).ready := slice.io.prefetch.get.req.ready && !io.holdHint
  prefetcher.io.train(0) <> slice.io.prefetch.get.train
  prefetcher.io.resp(0) <> slice.io.prefetch.get.resp
  slice.io_prismPermission.get := io.permission
  slice.io.sliceId := 0.U
  slice.io.l1Hint.ready := true.B
  slice.io.error.ready := true.B
  slice.io.in.b.ready := true.B
  slice.io.in.d.ready := true.B
  link.io.in.tx.req <> slice.io.out.tx.req
  link.io.in.tx.rsp <> slice.io.out.tx.rsp
  link.io.in.tx.dat <> slice.io.out.tx.dat
  slice.io.out.rx.snp <> link.io.in.rx.snp
  slice.io.out.rx.dat <> link.io.in.rx.dat
  link.io.nodeID := 0.U
  link.io.exitco.foreach(_ := false.B)
  link.io.out.rxsactive := true.B
  link.io.out.syscoack := true.B
  link.io.out.tx.linkactiveack := true.B
  link.io.out.rx.linkactivereq := true.B
  link.io.out.tx.req.lcrdv := io.requestCredit
  link.io.out.tx.rsp.lcrdv := io.responseCredit
  link.io.out.tx.dat.lcrdv := false.B
  link.io.out.rx.snp.flitv := false.B
  link.io.out.rx.snp.flitpend := false.B
  link.io.out.rx.snp.flit := 0.U
  val responsePeer = Module(new Decoupled2LCredit(new CHIRSP))
  val dataPeer = Module(new Decoupled2LCredit(new CHIDAT))
  responsePeer.io.in <> io.response
  dataPeer.io.in <> io.data
  responsePeer.io.state := LinkState(LinkStates.RUN)
  dataPeer.io.state := LinkState(LinkStates.RUN)
  link.io.out.rx.rsp <> responsePeer.io.out
  link.io.out.rx.dat <> dataPeer.io.out

  // Use the same two-stage credit holding and query matching as CoupledL2.
  val incoming = link.io.in.rx.rsp
  val isGrant = incoming.valid && incoming.bits.opcode === 7.U
  val creditQueue = Module(new Queue(new CHIRSP, slice.io_pCrd.length - 2))
  val creditHead = Module(new Queue(new CHIRSP, 2))
  creditQueue.io.enq.valid := RegNext(isGrant, false.B)
  creditQueue.io.enq.bits := RegNext(incoming.bits)
  creditHead.io.enq <> creditQueue.io.deq
  val matches = VecInit(slice.io_pCrd.map { port =>
    port.query.valid && creditHead.io.deq.valid &&
      port.query.bits.srcID === creditHead.io.deq.bits.srcID &&
      port.query.bits.pCrdType === creditHead.io.deq.bits.pCrdType
  })
  val grants = PriorityEncoderOH(matches.asUInt)
  slice.io_pCrd.zipWithIndex.foreach { case (port, index) => port.grant := grants(index) }
  creditHead.io.deq.ready := matches.asUInt.orR
  when(creditQueue.io.enq.valid) { assert(creditQueue.io.enq.ready) }
  slice.io.out.rx.rsp.valid := incoming.valid && !isGrant
  slice.io.out.rx.rsp.bits := incoming.bits
  incoming.ready := isGrant || slice.io.out.rx.rsp.ready
  io.creditGranted := grants.orR

  link.io.prismIn.get.origin := slice.io_prismOrigin.get
  link.io.prismIn.get.address := slice.io.out.tx.req.bits.addr
  link.io.prismIn.get.transaction := slice.io.out.tx.req.bits.txnID
  link.io.prismIn.get.source := 0.U
  io.request.valid := link.io.out.tx.req.flitv
  io.request.bits := PrismChiFlit.unpack(link.io.out.tx.req.flit, new CHIREQ)
  io.committed := BoringUtils.bore(slice.txreq.io.prismCommit.get.valid)
  io.cancelled := BoringUtils.bore(slice.txreq.io.prismCancel.get.valid)
  io.hint := slice.io.prefetch.get.req.fire
  val overwritten = BoringUtils.bore(prefetcher.pftQueue(0).io.overwritten.get)
  io.overwritten := overwritten.valid
  io.allocated := PopCount(BoringUtils.bore(slice.mshrCtl.io.msInfo).map(_.valid))
  io.idle := prefetcher.io.prismIdle.get && slice.io_prismIdle.get
}

class PrismPrefetchCreditTest extends AnyFlatSpec with ChiselSim {
  private implicit val parameters: Parameters = PrismL2TestParameters(trace = true)
  behavior of "PRISM prefetch cancellation at the real CHI credit boundary"

  it should "drain overwritten and stale queues, cancel before credit and complete a committed protocol retry" in {
    utility.Constantin.init(false)
    simulate(new PrismPrefetchCreditHarness) { dut =>
      def zero(data: Data): Unit = data match {
        case value: Bool => value.poke(false.B)
        case value: UInt => value.poke(0.U)
        case aggregate: Aggregate => aggregate.getElements.foreach(zero)
      }
      zero(dut.io.candidate.bits)
      zero(dut.io.response.bits)
      zero(dut.io.data.bits)
      dut.io.candidate.valid.poke(false.B)
      dut.io.response.valid.poke(false.B)
      dut.io.data.valid.poke(false.B)
      dut.io.permission.epoch.poke(0.U)
      dut.io.permission.kill.poke(false.B)
      dut.io.holdHint.poke(true.B)
      dut.io.requestCredit.poke(false.B)
      dut.io.responseCredit.poke(false.B)
      var hints = 0
      var commits = 0
      var cancels = 0
      var overwrites = 0
      var grants = 0
      val requests = collection.mutable.ArrayBuffer.empty[(BigInt, BigInt, Boolean)]
      def step(cycles: Int = 1): Unit = for (_ <- 0 until cycles) {
        if (dut.io.hint.peek().litToBoolean) hints += 1
        if (dut.io.committed.peek().litToBoolean) commits += 1
        if (dut.io.cancelled.peek().litToBoolean) cancels += 1
        if (dut.io.overwritten.peek().litToBoolean) overwrites += 1
        if (dut.io.creditGranted.peek().litToBoolean) grants += 1
        if (dut.io.request.valid.peek().litToBoolean) {
          requests += ((dut.io.request.bits.addr.peek().litValue,
            dut.io.request.bits.txnID.peek().litValue, dut.io.request.bits.allowRetry.peek().litToBoolean))
        }
        dut.clock.step()
      }
      def until(condition: => Boolean): Unit = {
        var cycles = 0
        while (!condition && cycles < 500) {
          step()
          cycles += 1
        }
        assert(cycles < 500, s"credit path did not progress: hints=$hints commits=$commits cancels=$cancels requests=$requests")
      }
      def candidate(sequence: Int, epoch: Int, address: BigInt): Unit = {
        zero(dut.io.candidate.bits)
        dut.io.candidate.bits.tag.poke((address >> 9).U)
        dut.io.candidate.bits.set.poke(((address >> 6) & 7).U)
        dut.io.candidate.bits.pfSource.poke(MemReqSource.Prefetch2L2PRISM.id.U)
        dut.io.candidate.bits.prismSource.get.poke(1.U)
        dut.io.candidate.bits.prismPermissionEpoch.get.poke(epoch.U)
        dut.io.candidate.bits.prismTicket.get.permissionEpoch.poke(epoch.U)
        dut.io.candidate.bits.prismTicket.get.sequence.poke(sequence.U)
        dut.io.candidate.valid.poke(true.B)
        until(dut.io.candidate.ready.peek().litToBoolean)
        step()
        dut.io.candidate.valid.poke(false.B)
      }
      def response(opcode: Int, id: BigInt): Unit = {
        zero(dut.io.response.bits)
        dut.io.response.bits.opcode.poke(opcode.U)
        dut.io.response.bits.txnID.poke(id.U)
        dut.io.response.bits.srcID.poke(2.U)
        dut.io.response.bits.pCrdType.poke(3.U)
        dut.io.response.valid.poke(true.B)
        until(dut.io.response.ready.peek().litToBoolean)
        step()
        dut.io.response.valid.poke(false.B)
      }
      step(40)
      for (sequence <- 1 to 40) candidate(sequence, 0, BigInt(0x80000000L) + sequence * 256)
      assert(overwrites > 0)
      assert(hints == 0 && commits == 0 && requests.isEmpty)
      dut.io.holdHint.poke(false.B)
      dut.io.permission.kill.poke(true.B)
      step()
      dut.io.permission.epoch.poke(1.U)
      dut.io.permission.kill.poke(false.B)
      until(dut.io.idle.peek().litToBoolean)
      assert(hints == 0 && commits == 0 && requests.isEmpty)

      candidate(41, 1, BigInt(0x90000000L))
      until(dut.io.allocated.peek().litValue == 1)
      step(10)
      assert(commits == 0 && requests.isEmpty)
      dut.io.permission.kill.poke(true.B)
      dut.io.requestCredit.poke(true.B)
      step()
      dut.io.requestCredit.poke(false.B)
      dut.io.permission.epoch.poke(2.U)
      dut.io.permission.kill.poke(false.B)
      until(dut.io.idle.peek().litToBoolean)
      assert(cancels == 1 && commits == 0 && requests.isEmpty)

      val address = BigInt(0xa0000000L)
      candidate(42, 2, address)
      until(requests.nonEmpty)
      val id = requests.head._2
      assert(requests.toSeq == Seq((address, id, true)))
      assert(commits == 1)
      dut.io.permission.kill.poke(true.B)
      step()
      dut.io.permission.epoch.poke(3.U)
      dut.io.permission.kill.poke(false.B)
      response(3, id)
      step(5)
      assert(requests.size == 1)
      response(7, 0)
      until(grants == 1)
      step(8)
      assert(requests.size == 1 && commits == 1 && cancels == 1)
      dut.io.requestCredit.poke(true.B)
      step()
      dut.io.requestCredit.poke(false.B)
      until(requests.size == 2)
      assert(requests.last == ((address, id, false)))
      assert(commits == 1 && cancels == 1)
      for (beat <- 0 until 2) {
        zero(dut.io.data.bits)
        dut.io.data.bits.opcode.poke(4.U)
        dut.io.data.bits.txnID.poke(id.U)
        dut.io.data.bits.dbID.poke(17.U)
        dut.io.data.bits.homeNID.poke(2.U)
        dut.io.data.bits.srcID.poke(2.U)
        dut.io.data.bits.resp.poke(1.U)
        dut.io.data.bits.dataID.poke((beat * 2).U)
        dut.io.data.bits.dataCheck.foreach(_.poke("hffffffff".U))
        dut.io.data.valid.poke(true.B)
        until(dut.io.data.ready.peek().litToBoolean)
        step()
        dut.io.data.valid.poke(false.B)
      }
      dut.io.responseCredit.poke(true.B)
      step()
      dut.io.responseCredit.poke(false.B)
      until(dut.io.allocated.peek().litValue == 0 && dut.io.idle.peek().litToBoolean)
      step(8)
      assert(requests.size == 2 && commits == 1 && cancels == 1 && grants == 1)
      println(s"real Prefetcher/Slice/LinkMonitor hints=$hints overwrites=$overwrites commits=$commits cancels=$cancels requests=${requests.size} retries=$grants")
    }
  }
}
