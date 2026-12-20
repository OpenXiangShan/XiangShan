package xiangshan.mem.prefetch.icp

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility._
import xiangshan._
import xiangshan.backend.fu.PMPRespBundle
import xiangshan.cache.mmu._
import xiangshan.mem.prefetch.PrefetcherParams
import xscache.icp._

case class IcpPrefetchParams() extends PrefetcherParams {
  override def name = "ICP"
}

class IcpPrefetchRequest(implicit p: Parameters) extends XSBundle {
  val address = UInt(PAddrBits.W)
  val destination = UInt(2.W)
  val origin = new IcpOrigin
}

/** One DTLB transaction owns the response and the following registered PMP result. */
class IcpPrefetchIssue(completionPorts: Int = 1, inflightEntries: Int = 32)(implicit p: Parameters) extends XSModule {
  require(isPow2(inflightEntries) && inflightEntries >= 2 && inflightEntries < 4096)
  private val slotBits = log2Ceil(inflightEntries)
  private val generationBits = 12 - slotBits
  val io = IO(new Bundle {
    val prediction = Flipped(Decoupled(new IcpPrediction))
    val request = Decoupled(new IcpPrefetchRequest)
    val control = Input(new IcpCacheControl)
    val tlb = new TlbRequestIO(nRespDups = 2)
    val pmp = Flipped(new PMPRespBundle)
    val completed = Input(Vec(completionPorts, Valid(new IcpCompletion)))
    val busy = Output(Bool())
    val outstanding = Output(UInt(log2Ceil(inflightEntries + 1).W))
  })

  val entries = Reg(Vec(8, new IcpPrediction))
  val count = RegInit(0.U(4.W))
  val idle :: send :: waitTlb :: checkPmp :: reserve :: emit :: Nil = Enum(6)
  val state = RegInit(idle)
  val active = Reg(new IcpPrediction)
  val cancelled = RegInit(false.B)
  val retries = RegInit(0.U(7.W))
  val response = Reg(chiselTypeOf(io.tlb.resp.bits))
  val live = RegInit(VecInit(Seq.fill(inflightEntries)(false.B)))
  val generation = RegInit(VecInit(Seq.fill(inflightEntries)(0.U(generationBits.W))))
  val liveRequest = Reg(Vec(inflightEntries, new IcpPrefetchRequest))
  val slot = Reg(UInt(slotBits.W))
  val requestId = Reg(UInt(12.W))
  val current = active.origin.context === io.control.context &&
    active.origin.transaction === io.control.transaction && io.control.enable &&
    !io.control.flush && !cancelled

  val pop = state === idle && count.orR
  val duplicate = (0 until 8).map(index => index.U < count &&
    entries(index).address(63, 6) === io.prediction.bits.address(63, 6) &&
    entries(index).destination === io.prediction.bits.destination &&
    entries(index).origin.context === io.prediction.bits.origin.context &&
    entries(index).origin.transaction === io.prediction.bits.origin.transaction).reduce(_ || _) ||
    (state =/= idle && active.address(63, 6) === io.prediction.bits.address(63, 6) &&
      active.destination === io.prediction.bits.destination &&
      active.origin.context === io.prediction.bits.origin.context &&
      active.origin.transaction === io.prediction.bits.origin.transaction)
  val inputCurrent = io.control.enable && !io.control.flush &&
    io.prediction.bits.origin.context === io.control.context &&
    io.prediction.bits.origin.transaction === io.control.transaction
  val space = count < 8.U || pop
  io.prediction.ready := true.B
  val insert = io.prediction.fire && inputCurrent && !duplicate && space
  val remaining = count - pop
  when(pop) {
    active := entries(0)
    cancelled := entries(0).origin.context =/= io.control.context ||
      entries(0).origin.transaction =/= io.control.transaction || !io.control.enable || io.control.flush
    retries := 0.U
    state := Mux(entries(0).origin.context === io.control.context &&
      entries(0).origin.transaction === io.control.transaction && io.control.enable &&
      !io.control.flush, send, idle)
    for (index <- 0 until 7) { entries(index) := entries(index + 1) }
  }
  when(insert) { entries(remaining(2, 0)) := io.prediction.bits }
  count := remaining + insert

  val virtualLine = Cat(active.address(63, 6), 0.U(6.W))
  io.tlb.req.valid := state === send
  io.tlb.req.bits := 0.U.asTypeOf(io.tlb.req.bits)
  io.tlb.req.bits.vaddr := virtualLine
  io.tlb.req.bits.fullva := virtualLine
  io.tlb.req.bits.checkfullva := true.B
  io.tlb.req.bits.cmd := TlbCmd.read
  io.tlb.req.bits.size := 6.U
  io.tlb.req.bits.isPrefetch := true.B
  io.tlb.req.bits.debug.pc := active.pc
  io.tlb.req.bits.debug.isFirstIssue := retries === 0.U
  io.tlb.req_kill := false.B
  io.tlb.resp.ready := true.B
  when(io.tlb.req.fire) { state := waitTlb }
  when(io.tlb.resp.fire && state === waitTlb) {
    response := io.tlb.resp.bits
    state := checkPmp
  }
  val lineInMemory = PmemRanges.map(range => range.cover(response.paddr.head) &&
    range.cover(response.paddr.head + 63.U)).reduce(_ || _)
  val refused = !lineInMemory || response.excp.head.pf.ld || response.excp.head.gpf.ld ||
    response.excp.head.af.ld || Pbmt.isUncache(response.pbmt.head) || io.pmp.ld || io.pmp.mmio
  when(state === checkPmp) {
    when(!current) {
      state := idle
    }.elsewhen(response.miss) {
      when(retries === 64.U) {
        state := idle
      }.otherwise {
        retries := retries + 1.U
        state := send
      }
    }.elsewhen(refused) {
      state := idle
    }.otherwise {
      state := reserve
    }
  }

  val physicalLine = Cat(response.paddr.head(PAddrBits - 1, 6), 0.U(6.W))
  val physicalDuplicate = (0 until inflightEntries).map(index => live(index) &&
    liveRequest(index).address === physicalLine && liveRequest(index).destination === active.destination &&
    liveRequest(index).origin.context === active.origin.context &&
    liveRequest(index).origin.transaction === active.origin.transaction).reduce(_ || _)
  val freeSlots = VecInit(live.map(!_)).asUInt
  val freeSlot = PriorityEncoder(freeSlots)
  when(state === reserve) {
    when(!current || physicalDuplicate) {
      state := idle
    }.elsewhen(freeSlots.orR) {
      slot := freeSlot
      requestId := Cat(generation(freeSlot), freeSlot)
      state := emit
    }
  }

  io.request.valid := state === emit
  io.request.bits.address := physicalLine
  io.request.bits.destination := active.destination
  io.request.bits.origin := 0.U.asTypeOf(new IcpOrigin)
  io.request.bits.origin.pc := active.pc
  io.request.bits.origin.pcValid := true.B
  io.request.bits.origin.lgSize := active.lgSize
  io.request.bits.origin.sizeValid := true.B
  io.request.bits.origin.context := active.origin.context
  io.request.bits.origin.transaction := active.origin.transaction
  io.request.bits.origin.icp := true.B
  io.request.bits.origin.destination := active.destination
  io.request.bits.origin.requestId := requestId
  io.request.bits.origin.virtualAddress := virtualLine
  when(io.request.fire) { state := idle }
  when(io.request.fire && current) {
    assert(!live(slot))
    live(slot) := true.B
    liveRequest(slot) := io.request.bits
    generation(slot) := generation(slot) + 1.U
  }
  for (completion <- io.completed) {
    val index = completion.bits.requestId(slotBits - 1, 0)
    val matches = live(index) && liveRequest(index).origin.requestId === completion.bits.requestId &&
      liveRequest(index).origin.context === completion.bits.context &&
      liveRequest(index).origin.transaction === completion.bits.transaction
    when(completion.valid) {
      assert(matches, "ICP completion has no live request")
      when(matches) { live(index) := false.B }
    }
  }
  when(io.control.flush || !io.control.enable) { cancelled := true.B }
  io.busy := count.orR || state =/= idle
  io.outstanding := PopCount(live)

  XSPerfAccumulate("icp_prediction", io.prediction.fire)
  XSPerfAccumulate("icp_prediction_duplicate", io.prediction.fire && inputCurrent && duplicate)
  XSPerfAccumulate("icp_prediction_full", io.prediction.fire && inputCurrent && !duplicate && !space)
  XSPerfAccumulate("icp_translation_request", io.tlb.req.fire)
  XSPerfAccumulate("icp_translation_retry", state === checkPmp && current && response.miss && retries < 64.U)
  XSPerfAccumulate("icp_translation_exhausted", state === checkPmp && current && response.miss && retries === 64.U)
  XSPerfAccumulate("icp_translation_refused", state === checkPmp && current && !response.miss && refused)
  XSPerfAccumulate("icp_translation_success", state === checkPmp && current && !response.miss && !refused)
  XSPerfAccumulate("icp_physical_duplicate", state === reserve && current && physicalDuplicate)
  XSPerfAccumulate("icp_request_table_full", state === reserve && current && !physicalDuplicate && !freeSlots.orR)
  XSPerfAccumulate("icp_request_accepted", io.request.fire && current)
  XSPerfAccumulate("icp_request_completed", PopCount(io.completed.map(_.valid)))
}
