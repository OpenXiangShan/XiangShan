package xiangshan.mem.prefetch

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import xiangshan._
import xiangshan.backend.fu.PMPRespBundle
import xiangshan.cache.mmu._
import xiangshan.mem.L1PrefetchReq

class SoftwarePrefetchHint(implicit p: Parameters) extends XSBundle {
  val addr = UInt(XLEN.W)
  val write = Bool()
}

class SoftwarePrefetchInput(implicit p: Parameters) extends XSBundle {
  val req = Valid(new SoftwarePrefetchHint)
  val flush = Bool()
}

object SoftwarePrefetcher {
  def shareTlb(hwTlb: TlbRequestIO, swTlb: TlbRequestIO, shared: TlbRequestIO)(implicit p: Parameters): Unit = {
    // The response and kill belong to the request accepted one cycle earlier.
    val tlbArb = Module(new Arbiter(new TlbReq, 2))
    tlbArb.io.in(0) <> hwTlb.req
    tlbArb.io.in(1) <> swTlb.req
    shared.req <> tlbArb.io.out
    val swResp = RegNext(swTlb.req.fire, false.B)
    shared.req_kill := Mux(swResp, swTlb.req_kill, hwTlb.req_kill)
    shared.resp.ready := Mux(swResp, swTlb.resp.ready, hwTlb.resp.ready)
    hwTlb.resp.valid := shared.resp.valid && !swResp
    swTlb.resp.valid := shared.resp.valid && swResp
    hwTlb.resp.bits := shared.resp.bits
    swTlb.resp.bits := shared.resp.bits
  }
}

class SoftwarePrefetcher(implicit p: Parameters) extends PrefetchModule {
  val io = IO(new Bundle {
    val in = Input(new SoftwarePrefetchInput)
    val tlb = new TlbRequestIO(nRespDups = 2)
    val pmp = Flipped(new PMPRespBundle)
    val out = Decoupled(new L1PrefetchReq)
  })

  val flush = io.in.flush
  val pending = Module(new Queue(new SoftwarePrefetchHint, 2, hasFlush = true))
  pending.io.flush.get := flush
  pending.io.enq.valid := io.in.req.valid && !flush
  pending.io.enq.bits := io.in.req.bits

  val hint = pending.io.deq
  val req = io.tlb.req
  req.valid := hint.valid && !flush
  hint.ready := req.ready && !flush
  req.bits := 0.U.asTypeOf(new TlbReq)
  req.bits.vaddr := hint.bits.addr(VAddrBits - 1, 0)
  req.bits.fullva := hint.bits.addr
  req.bits.checkfullva := true.B
  req.bits.fromHwPrefetch := true.B
  req.bits.cmd := Mux(hint.bits.write, TlbCmd.write, TlbCmd.read)
  io.tlb.req_kill := flush
  io.tlb.resp.ready := true.B

  val s1Write = RegEnable(hint.bits.write, req.fire)
  val resp = io.tlb.resp.bits
  val excp = resp.excp.head
  val s1Fault = Mux(s1Write,
    excp.pf.st || excp.gpf.st || excp.af.st,
    excp.pf.ld || excp.gpf.ld || excp.af.ld)
  val s1Hit = io.tlb.resp.valid && !resp.miss && !s1Fault && !Pbmt.isUncache(resp.pbmt.head) && !flush

  val s2Valid = RegNext(s1Hit, false.B)
  val s2Write = RegEnable(s1Write, s1Hit)
  val s2Fault = io.pmp.mmio || Mux(s2Write, io.pmp.st, io.pmp.ld)
  val translated = Module(new Queue(new L1PrefetchReq, 2, flow = true, hasFlush = true))
  translated.io.flush.get := flush
  val enq = translated.io.enq
  enq.valid := s2Valid && !s2Fault && !flush
  enq.bits.paddr := RegEnable(resp.paddr.head, s1Hit)
  enq.bits.vaddr := RegEnable(resp.fullva(VAddrBits - 1, 0), s1Hit)
  enq.bits.confidence := 1.U
  enq.bits.is_store := s2Write
  enq.bits.is_software := true.B
  enq.bits.pf_source.value := L1_HW_PREFETCH_NULL
  io.out <> translated.io.deq
  io.out.valid := translated.io.deq.valid && !flush
}
