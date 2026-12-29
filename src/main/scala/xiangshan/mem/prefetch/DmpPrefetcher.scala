package xiangshan.mem.prefetch

import org.chipsalliance.cde.config.Parameters
import chisel3._
import chisel3.util._
import utility._
import xiangshan._
import xiangshan.cache.mmu._
import xiangshan.mem._
import xiangshan.mem.L1PrefetchSource

/**
  * C-DDP: Backend-Criticality-Guided Data-Dependent (pointer) Prefetcher.
  *
  * mode 0 : profile only. All learning / profiling logic runs, but no TLB / L1 / L2 request is ever issued,
  *          so the core is functionally and timing-wise identical to the baseline (D0 + stage-1 profiling).
  * mode 1 : D1, simple pointer-value prefetch. A producer load PC that has been observed to feed a
  *          dereference triggers a prefetch of the line containing the returned value (delta = 0).
  * mode 2 : D2, struct-offset aware. Same trigger as D1, but prefetches value + learned field offset(s).
  * mode 3 : D3, D2 + criticality gating (learn only from critical consumers: L1 miss / hit on a DMP-prefetched
  *          line / PC recently blocking the ROB head) + 2-bit confidence (trigger at conf >= 2, decay on
  *          non-critical dereferences).
  * mode 4 : D3v2, fixed criticality gating (criticality gates allocation & promotion, NO self-defeating L1-hit
  *          confidence decay, trigConf = 1) + L2PFQ congestion throttling + compact 256-entry Mini-TLB.
  * mode 5 : D5, production candidate: 512-entry Mini-TLB + confirmed dual struct-offset (conf1 >= 2) +
  *          criticality-gated allocation without hit decay (trigConf = 2) + epoch-based adaptive L1/L2 placement (12.5%).
  * mode 6 : D6, same as D5 but tuned L1 adaptive threshold (6.25% = 16/256, re-enable 3/32) so mcf_6753/9639
  *          keep full L1+L2 speedups while mcf_12886 (0.3%) stays L2-only; intended to replace L2 CDP.
  */
case class DmpParams(mode: Int = 5, enableL1: Boolean = true, vpnCacheSize: Int = 512) extends PrefetcherParams {
  override def name: String = "Dmp"
  override def tlbPlace = TLBPlace.dtlb_pf
}

class DmpLoadDataIn(implicit p: Parameters) extends XSBundle {
  val valid = Bool()
  val pc = UInt(VAddrBits.W)
  val vaddr = UInt(VAddrBits.W)
  val paddr = UInt(PAddrBits.W)
  val data = UInt(XLEN.W)
  val atRobHead = Bool()
}

class DmpPrefetcher(params: DmpParams)(implicit p: Parameters) extends BasePrefecher
  with HasL1PrefetchSourceParameter {
  val ld_data_in = IO(Input(Vec(LD_TRAIN_WIDTH, new DmpLoadDataIn)))
  val l2PfqBusy = IO(Input(Bool()))

  private val mode = params.mode
  private val issueEn = mode != 0
  private val critGate = mode >= 3
  private val noHitDecay = mode >= 4
  private val adaptiveL1 = mode >= 5
  private val confirmOff1 = mode >= 5
  private val trigConf = if (mode == 3 || mode >= 5) 2 else 1

  private val W = LD_TRAIN_WIDTH
  private val recentBufSize = 64
  private val idxBufSize = 16
  private val pcTableSize = 256
  private val pcIdxBits = log2Ceil(pcTableSize)
  private val pcTagBits = 12
  private val critSize = 256
  private val critIdxBits = log2Ceil(critSize)
  private val indSize = 64
  private val indIdxBits = log2Ceil(indSize)
  private val indShifts = Seq(2, 3, 4)
  private val maxDelta = 256
  private val filterSize = 32
  private val vpnCacheSize = params.vpnCacheSize
  private val vpnIdxBits = log2Ceil(vpnCacheSize)
  private val ppnBits = PAddrBits - 12
  private val vpnTagBits = VAddrBits - 12 - vpnIdxBits

  private def pcIdx(pc: UInt): UInt = pc(pcIdxBits + 1, 2) ^ pc(pcIdxBits + 11, 12)
  private def pcTag(pc: UInt): UInt = pc(pcTagBits + 11, 12) ^ pc(pcTagBits + 1, 2)
  private def critIdx(pc: UInt): UInt = pc(critIdxBits + 1, 2) ^ pc(critIdxBits + 9, 10)
  private def indIdx(pc: UInt): UInt = pc(indIdxBits + 1, 2) ^ pc(indIdxBits + 7, 8)
  private def vpnIdx(va: UInt): UInt = va(12 + vpnIdxBits - 1, 12)
  private def vpnTag(va: UInt): UInt = va(VAddrBits - 1, 12 + vpnIdxBits)
  private def blk(va: UInt): UInt = va(VAddrBits - 1, 6)

  // ------------------------------------------------------------------------------------------------------------------
  // Tables
  // ------------------------------------------------------------------------------------------------------------------
  class RecentPtrEntry extends Bundle {
    val valid = Bool()
    val pcIdx = UInt(pcIdxBits.W)
    val pcTag = UInt(pcTagBits.W)
    val ptr = UInt(VAddrBits.W)
  }
  class PtrPcEntry extends Bundle {
    val valid = Bool()
    val tag = UInt(pcTagBits.W)
    val offset0 = UInt(8.W)
    val offset1 = UInt(8.W)
    val hasOff1 = Bool()
    val conf1 = UInt(2.W)
    val conf = UInt(2.W)
  }
  class CritEntry extends Bundle {
    val valid = Bool()
    val tag = UInt(6.W)
    val ctr = UInt(2.W)
  }
  class IndEntry extends Bundle {
    val valid = Bool()
    val tag = UInt(8.W)
    val base = Vec(indShifts.size, UInt(VAddrBits.W))
  }
  class VpnCacheEntry extends Bundle {
    val valid = Bool()
    val tag = UInt(vpnTagBits.W)
    val ppn = UInt(ppnBits.W)
  }

  private val recentBuf = RegInit(VecInit(Seq.fill(recentBufSize)(0.U.asTypeOf(new RecentPtrEntry))))
  private val recentPtr = RegInit(0.U(log2Ceil(recentBufSize).W))
  private val idxBuf = RegInit(VecInit(Seq.fill(idxBufSize)(0.U(VAddrBits.W))))
  private val idxBufValid = RegInit(VecInit(Seq.fill(idxBufSize)(false.B)))
  private val idxPtr = RegInit(0.U(log2Ceil(idxBufSize).W))
  private val pcTable = RegInit(VecInit(Seq.fill(pcTableSize)(0.U.asTypeOf(new PtrPcEntry))))
  private val critTable = RegInit(VecInit(Seq.fill(critSize)(0.U.asTypeOf(new CritEntry))))
  private val indTable = RegInit(VecInit(Seq.fill(indSize)(0.U.asTypeOf(new IndEntry))))
  private val vpnCache = RegInit(VecInit(Seq.fill(vpnCacheSize)(0.U.asTypeOf(new VpnCacheEntry))))
  private val pfFilter = RegInit(VecInit(Seq.fill(filterSize)(0.U((VAddrBits - 6).W))))
  private val pfFilterValid = RegInit(VecInit(Seq.fill(filterSize)(false.B)))
  private val pfFilterPtr = RegInit(0.U(log2Ceil(filterSize).W))

  // ------------------------------------------------------------------------------------------------------------------
  // Producer side: scalar integer load write-back (value returned to the register file)
  // ------------------------------------------------------------------------------------------------------------------
  // Pointer-like: user canonical, non-zero, 8B aligned, same 256MB region as the producer's own address.
  private def isPtrLike(data: UInt, vaddr: UInt): Bool = {
    val upperZero = data(XLEN - 1, VAddrBits) === 0.U
    val nonSmall = data(VAddrBits - 1, 16).orR
    val aligned = data(2, 0) === 0.U
    val sameRegion = data(VAddrBits - 1, 28) === vaddr(VAddrBits - 1, 28)
    upperZero && nonSmall && aligned && sameRegion
  }
  private def isIdxLike(data: UInt): Bool = data(XLEN - 1, 24) === 0.U

  // Mini VPN->PPN cache trained by every completed demand load (no DTLB port contention).
  for (i <- 0 until W) {
    val ld = ld_data_in(i)
    when(io.enable && ld.valid) {
      vpnCache(vpnIdx(ld.vaddr)).valid := true.B
      vpnCache(vpnIdx(ld.vaddr)).tag := vpnTag(ld.vaddr)
      vpnCache(vpnIdx(ld.vaddr)).ppn := ld.paddr(PAddrBits - 1, 12)
    }
  }

  // Criticality table: load PCs that recently completed while blocking the ROB head.
  for (i <- 0 until W) {
    val ld = ld_data_in(i)
    when(io.enable && ld.valid && ld.atRobHead) {
      val e = critTable(critIdx(ld.pc))
      e.valid := true.B
      e.tag := ld.pc(critIdxBits + 7, critIdxBits + 2)
      e.ctr := 3.U
    }
  }
  private def critLookup(pc: UInt): Bool = {
    val e = critTable(critIdx(pc))
    e.valid && e.tag === pc(critIdxBits + 7, critIdxBits + 2) && e.ctr =/= 0.U
  }

  val ptrLikeVec = VecInit(ld_data_in.map(x => io.enable && x.valid && isPtrLike(x.data, x.vaddr)))
  val idxLikeVec = VecInit(ld_data_in.map(x => io.enable && x.valid && isIdxLike(x.data)))

  // Insert all pointer-like values (up to W per cycle) into the recent pointer ring buffer.
  for (i <- 0 until W) {
    val off = PopCount(ptrLikeVec.take(i))
    when(ptrLikeVec(i)) {
      val slot = recentPtr + off
      recentBuf(slot).valid := true.B
      recentBuf(slot).pcIdx := pcIdx(ld_data_in(i).pc)
      recentBuf(slot).pcTag := pcTag(ld_data_in(i).pc)
      recentBuf(slot).ptr := ld_data_in(i).data(VAddrBits - 1, 0)
    }
  }
  recentPtr := recentPtr + PopCount(ptrLikeVec)

  for (i <- 0 until W) {
    val off = PopCount(idxLikeVec.take(i))
    when(idxLikeVec(i)) {
      idxBuf(idxPtr + off) := ld_data_in(i).data(VAddrBits - 1, 0)
      idxBufValid(idxPtr + off) := true.B
    }
  }
  idxPtr := idxPtr + PopCount(idxLikeVec)

  // ------------------------------------------------------------------------------------------------------------------
  // Consumer side: first-issue demand loads from the S3 training port (pc / vaddr / L1 miss / prefetch source)
  // ------------------------------------------------------------------------------------------------------------------
  val cValid = Wire(Vec(W, Bool()))
  val cMiss = Wire(Vec(W, Bool()))
  val cCrit = Wire(Vec(W, Bool()))
  val cFwd = Wire(Vec(W, Bool()))
  val cExact = Wire(Vec(W, Bool()))
  val cSameLine = Wire(Vec(W, Bool()))
  val cNeg = Wire(Vec(W, Bool()))
  val cInd = Wire(Vec(W, Bool()))
  val cHitIdx = Wire(Vec(W, UInt(log2Ceil(recentBufSize).W)))
  val cDelta = Wire(Vec(W, UInt(8.W)))

  for (i <- 0 until W) {
    val c = io.ld_in(i)
    val va = c.bits.vaddr
    cValid(i) := io.enable && c.valid
    cMiss(i) := c.bits.miss
    val critPc = critLookup(c.bits.pc)
    cCrit(i) := c.bits.miss || c.bits.metaSource === L1_HW_PREFETCH_DMP || critPc

    val fwdVec = VecInit(recentBuf.map { e =>
      e.valid && va >= e.ptr && (va - e.ptr) < maxDelta.U
    })
    val exactVec = VecInit(recentBuf.zip(fwdVec).map { case (e, f) => f && (va - e.ptr) < 8.U })
    val sameLineVec = VecInit(recentBuf.zip(fwdVec).map { case (e, f) => f && blk(va) === blk(e.ptr) })
    val negVec = VecInit(recentBuf.map { e => e.valid && va < e.ptr && (e.ptr - va) <= maxDelta.U })
    cFwd(i) := cValid(i) && fwdVec.asUInt.orR
    cExact(i) := cValid(i) && exactVec.asUInt.orR
    cSameLine(i) := cValid(i) && sameLineVec.asUInt.orR
    cNeg(i) := cValid(i) && !fwdVec.asUInt.orR && negVec.asUInt.orR
    cHitIdx(i) := PriorityEncoder(fwdVec)
    cDelta(i) := (va - recentBuf(cHitIdx(i)).ptr)(7, 0)

    // Indirect array A[B[i]]: vaddr - (idx << s) equals the per-consumer-PC base learned last time.
    val ie = indTable(indIdx(c.bits.pc))
    val iTag = c.bits.pc(indIdxBits + 9, indIdxBits + 2)
    val iHitTag = ie.valid && ie.tag === iTag
    val indHit = indShifts.zipWithIndex.map { case (s, k) =>
      idxBuf.zip(idxBufValid).map { case (v, ok) => ok && (va - (v << s)(VAddrBits - 1, 0)) === ie.base(k) }
        .reduce(_ || _)
    }.reduce(_ || _)
    cInd(i) := cValid(i) && iHitTag && indHit
  }

  // Indirect-table training: one consumer per cycle (prefer misses), learn base against the newest index value.
  val indTrainVec = VecInit((0 until W).map(i => cValid(i) && cMiss(i) && !cInd(i)))
  when(indTrainVec.asUInt.orR) {
    val s = PriorityEncoder(indTrainVec)
    val c = io.ld_in(s)
    val e = indTable(indIdx(c.bits.pc))
    val newest = idxBuf(idxPtr - 1.U)
    e.valid := true.B
    e.tag := c.bits.pc(indIdxBits + 9, indIdxBits + 2)
    indShifts.zipWithIndex.foreach { case (sh, k) => e.base(k) := c.bits.vaddr - (newest << sh)(VAddrBits - 1, 0) }
  }

  // Criticality decay: a first-issue L1 hit (not on a DMP line) of a PC decrements its criticality counter.
  for (i <- 0 until W) {
    val c = io.ld_in(i)
    val e = critTable(critIdx(c.bits.pc))
    when(cValid(i) && !c.bits.miss && c.bits.metaSource =/= L1_HW_PREFETCH_DMP &&
      e.valid && e.tag === c.bits.pc(critIdxBits + 7, critIdxBits + 2) && e.ctr =/= 0.U &&
      !ld_data_in.map(x => x.valid && x.atRobHead).reduce(_ || _)) {
      e.ctr := e.ctr - 1.U
    }
  }

  // ------------------------------------------------------------------------------------------------------------------
  // Learning (producer PC -> field offset delta), one event per cycle
  // ------------------------------------------------------------------------------------------------------------------
  val learnVec = VecInit((0 until W).map(i => cFwd(i)))
  val learnCritVec = VecInit((0 until W).map(i => cFwd(i) && cCrit(i)))
  val anyLearn = learnVec.asUInt.orR
  val selLearn = Mux(learnCritVec.asUInt.orR, PriorityEncoder(learnCritVec), PriorityEncoder(learnVec))
  val lEntryIdx = recentBuf(cHitIdx(selLearn)).pcIdx
  val lEntryTag = recentBuf(cHitIdx(selLearn)).pcTag
  val lOff = cDelta(selLearn)
  val lCrit = if (critGate) cCrit(selLearn) else true.B
  when(anyLearn) {
    val e = pcTable(lEntryIdx)
    when(e.valid && e.tag === lEntryTag) {
      when(lCrit) {
        e.conf := Mux(e.conf === 3.U, 3.U, e.conf + 1.U)
        when(lOff(7, 6) =/= e.offset0(7, 6)) {
          when(e.hasOff1 && lOff(7, 6) === e.offset1(7, 6)) {
            e.conf1 := Mux(e.conf1 === 3.U, 3.U, e.conf1 + 1.U)
            e.offset1 := lOff
          }.otherwise {
            e.offset1 := lOff
            e.hasOff1 := true.B
            e.conf1 := 1.U
          }
        }.otherwise {
          e.offset0 := lOff
        }
      }.elsewhen(!noHitDecay.B) {
        e.conf := Mux(e.conf === 0.U, 0.U, e.conf - 1.U)
      }
    }.elsewhen(lCrit) {
      e.valid := true.B
      e.tag := lEntryTag
      e.offset0 := lOff
      e.offset1 := 0.U
      e.hasOff1 := false.B
      e.conf1 := 0.U
      e.conf := 1.U
    }
  }

  // ------------------------------------------------------------------------------------------------------------------
  // Trigger: pointer-like value returned by a learned producer PC
  // ------------------------------------------------------------------------------------------------------------------
  val trigVec = VecInit((0 until W).map { i =>
    val ld = ld_data_in(i)
    val e = pcTable(pcIdx(ld.pc))
    val farEnough = {
      val a = blk(ld.data(VAddrBits - 1, 0))
      val b = blk(ld.vaddr)
      Mux(a >= b, a - b, b - a) > 2.U
    }
    ptrLikeVec(i) && farEnough && e.valid && e.tag === pcTag(ld.pc) && e.conf >= trigConf.U
  })
  val anyTrig = trigVec.asUInt.orR
  val selTrig = PriorityEncoder(trigVec)
  val tLd = ld_data_in(selTrig)
  val tEntry = pcTable(pcIdx(tLd.pc))
  val tPtr = tLd.data(VAddrBits - 1, 0)
  val tVA0 = if (mode >= 2) tPtr + ZeroExt(tEntry.offset0, VAddrBits) else tPtr
  val tVA1 = tPtr + ZeroExt(tEntry.offset1, VAddrBits)
  val off1Ready = if (confirmOff1) tEntry.hasOff1 && (tEntry.conf1 >= 2.U) else tEntry.hasOff1
  val tHas1 = (mode >= 2).B && off1Ready && blk(tVA1) =/= blk(tVA0)

  val secValid = RegInit(false.B)
  val secVAddr = RegInit(0.U(VAddrBits.W))
  when(anyTrig && tHas1) {
    secValid := true.B
    secVAddr := tVA1
  }.elsewhen(secValid) {
    secValid := false.B
  }

  val genValid = anyTrig || secValid
  val genVAddr = Mux(anyTrig, tVA0, secVAddr)
  val genBlk = blk(genVAddr)
  val inFilter = pfFilterValid.zip(pfFilter).map { case (v, b) => v && b === genBlk }.reduce(_ || _)

  val reqQueue = Module(new Queue(UInt(VAddrBits.W), 16))
  val throttle = (mode == 4).B && l2PfqBusy
  reqQueue.io.enq.valid := issueEn.B && genValid && !inFilter && !throttle
  reqQueue.io.enq.bits := Cat(genBlk, 0.U(6.W))
  when(reqQueue.io.enq.fire) {
    pfFilterValid(pfFilterPtr) := true.B
    pfFilter(pfFilterPtr) := genBlk
    pfFilterPtr := pfFilterPtr + 1.U
  }

  // ------------------------------------------------------------------------------------------------------------------
  // Translation: mini VPN cache first, DTLB (prefetch port, no fault, drop on miss) as fall-back
  // ------------------------------------------------------------------------------------------------------------------
  class PfOut extends Bundle {
    val paddr = UInt(PAddrBits.W)
    val vaddr = UInt(VAddrBits.W)
  }
  val pfOutQueue = Module(new Queue(new PfOut, 16))

  val deqValid = reqQueue.io.deq.valid && (pfOutQueue.io.count < 12.U)
  val deqVAddr = reqQueue.io.deq.bits
  val vEntry = vpnCache(vpnIdx(deqVAddr))
  val miniHit = deqValid && vEntry.valid && vEntry.tag === vpnTag(deqVAddr)
  val needDtlb = deqValid && !miniHit
  reqQueue.io.deq.ready := miniHit || (needDtlb && io.tlb_req.req.ready)

  io.tlb_req.req.valid := needDtlb
  io.tlb_req.req.bits := DontCare
  io.tlb_req.req.bits.vaddr := deqVAddr
  io.tlb_req.req.bits.cmd := TlbCmd.read
  io.tlb_req.req.bits.no_translate := false.B
  io.tlb_req.req.bits.size := 3.U
  io.tlb_req.req.bits.kill := false.B
  io.tlb_req.req.bits.isPrefetch := true.B
  io.tlb_req.req_kill := false.B
  io.tlb_req.resp.ready := true.B

  val s2_valid = RegNext(needDtlb && io.tlb_req.req.ready, false.B)
  val s2_vaddr = RegEnable(deqVAddr, needDtlb && io.tlb_req.req.ready)
  val s2_tlb_valid = s2_valid && io.tlb_req.resp.valid
  val s3_valid = RegNext(s2_tlb_valid, false.B)
  val s3_vaddr = RegEnable(s2_vaddr, s2_tlb_valid)
  val s3_resp = RegEnable(io.tlb_req.resp.bits, s2_tlb_valid)
  val s3_pmp = io.pmp_resp
  val s3_ok = s3_valid && !s3_resp.miss &&
    !s3_resp.excp.head.pf.ld && !s3_resp.excp.head.gpf.ld && !s3_resp.excp.head.af.ld &&
    !s3_pmp.mmio && !Pbmt.isUncache(s3_resp.pbmt.head) && !s3_pmp.ld
  val s3_paddr = Cat(s3_resp.paddr.head(PAddrBits - 1, 6), 0.U(6.W))
  when(s3_ok) {
    vpnCache(vpnIdx(s3_vaddr)).valid := true.B
    vpnCache(vpnIdx(s3_vaddr)).tag := vpnTag(s3_vaddr)
    vpnCache(vpnIdx(s3_vaddr)).ppn := s3_resp.paddr.head(PAddrBits - 1, 12)
  }

  pfOutQueue.io.enq.valid := miniHit || s3_ok
  pfOutQueue.io.enq.bits.paddr := Mux(miniHit, Cat(vEntry.ppn, deqVAddr(11, 6), 0.U(6.W)), s3_paddr)
  pfOutQueue.io.enq.bits.vaddr := Mux(miniHit, deqVAddr, s3_vaddr)

  // Epoch-based adaptive L1/L2 target placement (mode >= 5):
  // Default sends to L2 always; L1 injection is enabled when epoch useful-hit rate >= 12.5% (>=32/256),
  // otherwise L2-only with 1-in-8 L1 probing (re-enables when >= 6/32 probes hit).
  val usefulL1Now = PopCount((0 until W).map(i => cValid(i) && io.ld_in(i).bits.metaSource === L1_HW_PREFETCH_DMP))
  val l1AdaptOn = RegInit(true.B)
  val epochCnt = RegInit(0.U(8.W))
  val epochHit = RegInit(0.U(9.W))
  val sendL1Now = if (!params.enableL1) false.B
    else if (!adaptiveL1) true.B
    else l1AdaptOn || (epochCnt(2, 0) === 0.U)

  val l1ThreshOn = if (mode >= 6) 16.U else 32.U
  val l1ThreshProbe = if (mode >= 6) 3.U else 6.U
  when(io.enable && adaptiveL1.B) {
    val nextHit = Mux(epochHit + usefulL1Now > 511.U, 511.U, epochHit + usefulL1Now)
    when(pfOutQueue.io.deq.fire) {
      when(epochCnt === 255.U) {
        l1AdaptOn := Mux(l1AdaptOn, nextHit >= l1ThreshOn, nextHit >= l1ThreshProbe)
        epochCnt := 0.U
        epochHit := 0.U
      }.otherwise {
        epochCnt := epochCnt + 1.U
        epochHit := nextHit
      }
    }.otherwise {
      epochHit := nextHit
    }
  }

  io.l1_req.valid := pfOutQueue.io.deq.valid && sendL1Now
  io.l1_req.bits.paddr := pfOutQueue.io.deq.bits.paddr
  io.l1_req.bits.vaddr := pfOutQueue.io.deq.bits.vaddr
  io.l1_req.bits.confidence := 0.U
  io.l1_req.bits.is_store := false.B
  io.l1_req.bits.pf_source.value := L1_HW_PREFETCH_DMP
  io.l2_req.valid := pfOutQueue.io.deq.valid
  io.l2_req.bits.addr := pfOutQueue.io.deq.bits.paddr
  io.l2_req.bits.source := MemReqSource.Prefetch2L2Stride.id.U
  io.l3_req.valid := false.B
  io.l3_req.bits := DontCare
  pfOutQueue.io.deq.ready := Mux(sendL1Now, io.l1_req.ready || io.l2_req.ready, io.l2_req.ready)

  // ------------------------------------------------------------------------------------------------------------------
  // Performance counters (stage-1 profiling + prefetcher behaviour)
  // ------------------------------------------------------------------------------------------------------------------
  private def cnt(v: Seq[Bool]): UInt = PopCount(v)
  val missV = (0 until W).map(i => cValid(i) && cMiss(i))
  val critV = (0 until W).map(i => cValid(i) && cCrit(i))
  XSPerfAccumulate("prof_ld_total", cnt(cValid))
  XSPerfAccumulate("prof_ld_miss", cnt(missV))
  XSPerfAccumulate("prof_ld_crit", cnt(critV))
  XSPerfAccumulate("prof_ld_ptr_cov", cnt(cFwd))
  XSPerfAccumulate("prof_miss_ptr_cov", cnt((0 until W).map(i => missV(i) && cFwd(i))))
  XSPerfAccumulate("prof_miss_ptr_exact", cnt((0 until W).map(i => missV(i) && cExact(i))))
  XSPerfAccumulate("prof_miss_ptr_sameline", cnt((0 until W).map(i => missV(i) && cSameLine(i))))
  XSPerfAccumulate("prof_miss_ptr_offline", cnt((0 until W).map(i => missV(i) && cFwd(i) && !cSameLine(i))))
  XSPerfAccumulate("prof_miss_ptr_neg", cnt((0 until W).map(i => missV(i) && cNeg(i))))
  XSPerfAccumulate("prof_miss_ind_cov", cnt((0 until W).map(i => missV(i) && cInd(i))))
  XSPerfAccumulate("prof_miss_ind_only", cnt((0 until W).map(i => missV(i) && cInd(i) && !cFwd(i))))
  XSPerfAccumulate("prof_miss_any_cov", cnt((0 until W).map(i => missV(i) && (cInd(i) || cFwd(i)))))
  XSPerfAccumulate("prof_crit_ptr_cov", cnt((0 until W).map(i => critV(i) && cFwd(i))))
  XSPerfAccumulate("prof_wb_ptrlike", cnt(ptrLikeVec))
  XSPerfAccumulate("prof_wb_robhead", cnt(ld_data_in.map(x => io.enable && x.valid && x.atRobHead)))

  XSPerfAccumulate("dmp_learn_evt", anyLearn)
  XSPerfAccumulate("dmp_learn_crit", anyLearn && cCrit(selLearn))
  XSPerfAccumulate("dmp_trigger", anyTrig)
  XSPerfAccumulate("dmp_trigger_sec", secValid)
  XSPerfAccumulate("dmp_gen_filtered", genValid && inFilter)
  XSPerfAccumulate("dmp_pf_enq", reqQueue.io.enq.fire)
  XSPerfAccumulate("dmp_mini_tlb_hit", miniHit)
  XSPerfAccumulate("dmp_dtlb_hit", s3_valid && !s3_resp.miss)
  XSPerfAccumulate("dmp_dtlb_miss", s3_valid && s3_resp.miss)
  XSPerfAccumulate("dmp_l1_fire", io.l1_req.fire)
  XSPerfAccumulate("dmp_l2_fire", io.l2_req.fire)
  XSPerfAccumulate("dmp_l1_adapt_on", io.enable && l1AdaptOn)
  XSPerfAccumulate("dmp_useful_l1", usefulL1Now)
}
