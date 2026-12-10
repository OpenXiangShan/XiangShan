/***************************************************************************************
* Copyright (c) 2024 Beijing Institute of Open Source Chip (BOSC)
* Copyright (c) 2020-2024 Institute of Computing Technology, Chinese Academy of Sciences
* Copyright (c) 2020-2021 Peng Cheng Laboratory
*
* XiangShan is licensed under Mulan PSL v2.
* You can use this software according to the terms and conditions of the Mulan PSL v2.
* You may obtain a copy of Mulan PSL v2 at:
*          http://license.coscl.org.cn/MulanPSL2
*
* THIS SOFTWARE IS PROVIDED ON AN "AS IS" BASIS, WITHOUT WARRANTIES OF ANY KIND,
* EITHER EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO NON-INFRINGEMENT,
* MERCHANTABILITY OR FIT FOR A PARTICULAR PURPOSE.
*
* See the Mulan PSL v2 for more details.
***************************************************************************************/

package xiangshan.mem

import org.chipsalliance.cde.config.Parameters
import chisel3._
import chisel3.util._
import freechips.rocketchip.util._
import utils._
import utility._
import xiangshan._
import xiangshan.backend.Bundles.DynInst
import xiangshan.backend.fu.FuType._
import xiangshan.mem.Bundles._
import xiangshan.cache._
import difftest._
import xscache.coupledL2.L2PrefetchRecv

/** Elaboration-time configuration of the sbuffer early hint.
  *
  * `enable` turns hint generation on/off and `margin` is the number of
  * store-buffer entries below the pressure threshold at which hints start
  * (0 also disables it). It is a plain object in the mem subsystem so that
  * changing it only touches this file; it is not platform-specific.
  *
  * Whether the L1-to-L2 prefetch sideband exists is decided separately from
  * the L1D/L2 presence (it also carries the hardware prefetches), so the hint
  * hardware is only gated by this knob and by the margin fitting the buffer.
  */
object SbufferEarlyHintConfig {
  val enable: Boolean = true
  val margin: Int = 4

  def effectiveMargin(storeBufferSize: Int): Int =
    if (enable && margin > 0 && margin < storeBufferSize) margin else 0
}

class SbufferEarlyHint(implicit p: Parameters) extends XSBundle {
  val paddr = UInt(PAddrBits.W)
}

class SbufferEarlyHintSideband(implicit p: Parameters) extends XSModule {
  val io = IO(new Bundle {
    val hint = Flipped(Decoupled(new SbufferEarlyHint))
    val readPrefetch = Input(new L2PrefetchRecv)
    val out = Output(new L2PrefetchRecv)
  })

  val hint = Queue(io.hint, 1)
  hint.ready := !io.readPrefetch.addr_valid
  io.out := io.readPrefetch
  when(hint.fire) {
    io.out.addr_valid := true.B
    io.out.addr := hint.bits.paddr
    io.out.pf_source := MemReqSource.NoWhere.id.U
    io.out.needT := true.B
  }

  XSPerfAccumulate("early_hint_sideband_sent", hint.fire)
  XSPerfAccumulate("early_hint_sideband_wait", hint.valid && !hint.ready)
}

class SbufferFlushBundle extends Bundle {
  val valid = Output(Bool())
  val isCmo = Output(Bool())
  val empty = Input(Bool())
}

trait HasSbufferConst extends HasXSParameter {
  val EvictCycles = 1 << 20
  val SbufferReplayDelayCycles = 16
  require(isPow2(EvictCycles))
  val EvictCountBits = log2Up(EvictCycles+1)
  val MissqReplayCountBits = log2Up(SbufferReplayDelayCycles) + 1

  // dcache write hit resp has 2 sources
  // refill pipe resp and main pipe resp (fixed:only main pipe resp)
  // val NumDcacheWriteResp = 2 // hardcoded
  val NumDcacheWriteResp = 1 // hardcoded
  val NumMaskFlush = NumDcacheWriteResp + (if (dcacheParameters.enableStoreOffload) 1 else 0)

  val SbufferIndexWidth: Int = log2Up(StoreBufferSize)
  // paddr = ptag + offset
  val CacheLineBytes: Int = CacheLineSize / 8
  val CacheLineWords: Int = CacheLineBytes / DataBytes
  val OffsetWidth: Int = log2Up(CacheLineBytes)
  val WordsWidth: Int = log2Up(CacheLineWords)
  val PTagWidth: Int = PAddrBits - OffsetWidth
  val VTagWidth: Int = VAddrBits - OffsetWidth
  val WordOffsetWidth: Int = PAddrBits - WordsWidth

  val CacheLineVWords: Int = CacheLineBytes / VDataBytes
  val VWordsWidth: Int = log2Up(CacheLineVWords)
  val VWordWidth: Int = log2Up(VDataBytes)
  val VWordOffsetWidth: Int = PAddrBits - VWordWidth
}

class SbufferOffloadState extends Bundle {
  // The entry has been selected as a full-line Store Offload candidate.
  val owned = Bool()
  // The entry has been classified and is waiting for descriptor arbitration.
  val ready = Bool()
  // The offload transaction has been sent and is waiting for its completion response.
  val waitAck = Bool()
}

class SbufferEntryState (implicit p: Parameters) extends SbufferBundle {
  val state_valid    = Bool() // this entry is active
  val state_inflight = Bool() // sbuffer is trying to write this entry to dcache
  val w_timeout = Bool() // with timeout resp, waiting for resend store pipeline req timeout
  val w_sameblock_inflight = Bool() // same cache block dcache req is inflight
  val storeOffload = Option.when(dcacheParameters.enableStoreOffload)(new SbufferOffloadState)

  def isInvalid(): Bool = !state_valid
  def isValid(): Bool = state_valid
  def isActive(): Bool = state_valid && !state_inflight
  def isInflight(): Bool = state_inflight
  def isDcacheReqCandidate(): Bool = state_valid && !state_inflight && !w_sameblock_inflight
}

class SbufferBundle(implicit p: Parameters) extends XSBundle with HasSbufferConst

class DataWriteReq(implicit p: Parameters) extends SbufferBundle {
  // univerisal writemask
  val wvec = UInt(StoreBufferSize.W)
  // 2 cycle update
  val mask = UInt((VLEN/8).W)
  val data = UInt(VLEN.W)
  val vwordOffset = UInt(VWordOffsetWidth.W)
  val wline = Bool() // write full cacheline
}

class MaskFlushReq(implicit p: Parameters) extends SbufferBundle {
  // univerisal writemask
  val wvec = UInt(StoreBufferSize.W)
}

class SbufferData(implicit p: Parameters) extends XSModule with HasSbufferConst {
  val io = IO(new Bundle(){
    // update data and mask when alloc or merge
    val writeReq = Vec(EnsbufferWidth, Flipped(ValidIO(new DataWriteReq)))
    // clean mask when deq
    val maskFlushReq = Vec(NumMaskFlush, Flipped(ValidIO(new MaskFlushReq)))
    val dataOut = Output(Vec(StoreBufferSize, Vec(CacheLineVWords, Vec(VDataBytes, UInt(8.W)))))
    val maskOut = Output(Vec(StoreBufferSize, Vec(CacheLineVWords, Vec(VDataBytes, Bool()))))
  })

  val data = Reg(Vec(StoreBufferSize, Vec(CacheLineVWords, Vec(VDataBytes, UInt(8.W)))))
  // val mask = Reg(Vec(StoreBufferSize, Vec(CacheLineWords, Vec(DataBytes, Bool()))))
  val mask = RegInit(
    VecInit(Seq.fill(StoreBufferSize)(
      VecInit(Seq.fill(CacheLineVWords)(
        VecInit(Seq.fill(VDataBytes)(false.B))
      ))
    ))
  )

  // 2 cycle line mask clean
  for(line <- 0 until StoreBufferSize){
    val line_mask_clean_flag = GatedValidRegNext(
      io.maskFlushReq.map(a => a.valid && a.bits.wvec(line)).reduce(_ || _)
    )
    line_mask_clean_flag.suggestName("line_mask_clean_flag_"+line)
    when(line_mask_clean_flag){
      for(word <- 0 until CacheLineVWords){
        for(byte <- 0 until VDataBytes){
          mask(line)(word)(byte) := false.B
        }
      }
    }
  }

  // 2 cycle data / mask update
  for(i <- 0 until EnsbufferWidth) {
    val req = io.writeReq(i)
    for(line <- 0 until StoreBufferSize){
      val sbuffer_in_s1_line_wen = req.valid && req.bits.wvec(line)
      val sbuffer_in_s2_line_wen = GatedValidRegNext(sbuffer_in_s1_line_wen)
      val line_write_buffer_data = RegEnable(req.bits.data, sbuffer_in_s1_line_wen)
      val line_write_buffer_wline = RegEnable(req.bits.wline, sbuffer_in_s1_line_wen)
      val line_write_buffer_mask = RegEnable(req.bits.mask, sbuffer_in_s1_line_wen)
      val line_write_buffer_offset = RegEnable(req.bits.vwordOffset(VWordsWidth-1, 0), sbuffer_in_s1_line_wen)
      sbuffer_in_s1_line_wen.suggestName("sbuffer_in_s1_line_wen_"+line)
      sbuffer_in_s2_line_wen.suggestName("sbuffer_in_s2_line_wen_"+line)
      line_write_buffer_data.suggestName("line_write_buffer_data_"+line)
      line_write_buffer_wline.suggestName("line_write_buffer_wline_"+line)
      line_write_buffer_mask.suggestName("line_write_buffer_mask_"+line)
      line_write_buffer_offset.suggestName("line_write_buffer_offset_"+line)
      for(word <- 0 until CacheLineVWords){
        for(byte <- 0 until VDataBytes){
          val write_byte = sbuffer_in_s2_line_wen && (
            line_write_buffer_mask(byte) && (line_write_buffer_offset === word.U) ||
            line_write_buffer_wline
          )
          when(write_byte){
            data(line)(word)(byte) := line_write_buffer_data(byte*8+7, byte*8)
            mask(line)(word)(byte) := true.B
          }
        }
      }
    }
  }

  // 1 cycle line mask clean
  // for(i <- 0 until EnsbufferWidth) {
  //   val req = io.writeReq(i)
  //   when(req.valid){
  //     for(line <- 0 until StoreBufferSize){
  //       when(
  //         req.bits.wvec(line) &&
  //         req.bits.cleanMask
  //       ){
  //         for(word <- 0 until CacheLineWords){
  //           for(byte <- 0 until DataBytes){
  //             mask(line)(word)(byte) := false.B
  //             val debug_last_cycle_write_byte = RegNext(req.valid && req.bits.wvec(line) && (
  //               req.bits.mask(byte) && (req.bits.wordOffset(WordsWidth-1, 0) === word.U) ||
  //               req.bits.wline
  //             ))
  //             assert(!debug_last_cycle_write_byte)
  //           }
  //         }
  //       }
  //     }
  //   }
  // }

  io.dataOut := data
  io.maskOut := mask
}

class Sbuffer(
  earlyHintMarginOverride: Option[Int] = None
)(implicit p: Parameters)
  extends DCacheModule
    with HasSbufferConst
    with HasPerfEvents {
  // The early-hint margin lives in the mem subsystem; an override is only used
  // by the directed unit test, which instantiates Sbuffer directly.
  val hintMargin = earlyHintMarginOverride
    .getOrElse(SbufferEarlyHintConfig.effectiveMargin(StoreBufferSize))
  require(hintMargin >= 0 && hintMargin < StoreBufferSize,
    s"Sbuffer early hint margin ($hintMargin) must be in [0, StoreBufferSize($StoreBufferSize))")
  // TODO: Define how Store Offload coexists with store prefetching.
  require(!EnableStoreOffload || !(EnableStorePrefetchAtIssue || EnableStorePrefetchAtCommit ||
    EnableStorePrefetchSMS || EnableStorePrefetchSPB),
    "Store Offload currently requires store prefetching to be disabled")

  val io = IO(new Bundle() {
    val storeOffloadBusy = Output(Bool())
    val hartId = Input(UInt(hartIdLen.W))
    val in = Flipped(new SbufferWriteIO)  //Todo: store logic only support Width == 2 now
    val dcache = Flipped(new DCacheToSbufferIO)
    val earlyHint = Option.when(hintMargin > 0)(Decoupled(new SbufferEarlyHint))
    val forward = Vec(LoadPipelineWidth, Flipped(new SbufferForward))
    val sqempty = Input(Bool())
    val physicalStoreQueueFull = Input(Bool())
    val sbempty = Output(Bool())
    val sbFull  = Output(Bool())
    val mshr_store_empty = Input(Bool()) // sbuffer-flush must flush all store entries in mshr as well
    val flush = Flipped(new SbufferFlushBundle)
    val csrCtrl = Flipped(new CustomCSRCtrlIO)
    val store_prefetch = Vec(StorePipelineWidth, DecoupledIO(new StorePrefetchReq)) // to dcache
    val memSetPattenDetected = Input(Bool())
    val force_write = Input(Bool())
    val diffStore = Input(new DiffStoreIO)
    val diffStoreOffset = Option.when(env.EnableDifftest)(Input(Vec(EnsbufferWidth, UInt(log2Ceil(RenameWidth + 1).W))))
    val diffStorePreCommit = Option.when(env.EnableDifftest)(Input(Vec(EnsbufferWidth, Bool())))
  })

  val dataModule = Module(new SbufferData)
  dataModule.io.writeReq <> DontCare
  val prefetcher = Module(new StorePfWrapper())
  val writeReq = dataModule.io.writeReq

  val ptag = Reg(Vec(StoreBufferSize, UInt(PTagWidth.W)))
  val vtag = Reg(Vec(StoreBufferSize, UInt(VTagWidth.W)))
  val ntl = Reg(Vec(StoreBufferSize, Bool()))
  val debug_mask = Reg(Vec(StoreBufferSize, Vec(CacheLineWords, Vec(DataBytes, Bool()))))
  val waitInflightMask = Reg(Vec(StoreBufferSize, UInt(StoreBufferSize.W)))
  val data = dataModule.io.dataOut
  val mask = dataModule.io.maskOut
  val stateVec = RegInit(VecInit(Seq.fill(StoreBufferSize)(0.U.asTypeOf(new SbufferEntryState))))
  val cohCount = RegInit(VecInit(Seq.fill(StoreBufferSize)(0.U(EvictCountBits.W))))
  val missqReplayCount = RegInit(VecInit(Seq.fill(StoreBufferSize)(0.U(MissqReplayCountBits.W))))

  val sbuffer_out_s0_fire = Wire(Bool())

  val storeOffloadEnabled = if (EnableStoreOffload) {
    Constantin.createRecord(s"StoreOffloadEnable_${p(XSCoreParamsKey).HartId}", initValue = true)
  } else {
    false.B
  }

  val storeOffloadLLCEnabled = WireDefault(false.B)
  if (cfg.enableStoreOffloadLLC) {
    storeOffloadLLCEnabled := Constantin.createRecord(
      s"StoreOffloadLLCEnable_${p(XSCoreParamsKey).HartId}", initValue = true)
  }

  private val storeOffloadEnterThreshold = 4
  private val storeOffloadExitThreshold = 8
  private val storeOffloadLLCThreshold = 4096
  val posStoreOffload = Option.when(EnableStoreOffload)(RegInit(0.U(64.W)))
  val negStoreOffload = Option.when(EnableStoreOffload)(RegInit(0.U(64.W)))
  val storeOffloadActive = posStoreOffload.map { pos =>
    storeOffloadEnabled && pos >= storeOffloadEnterThreshold.U
  }.getOrElse(false.B)

  /*
       idle --[flush]   --> drain   --[buf empty]--> idle
            --[buf full]--> replace --[dcache resp]--> idle
  */
  // x_drain_all: drain store queue and sbuffer
  // x_drain_sbuffer: drain sbuffer only, block store queue to sbuffer write
  val x_idle :: x_replace :: x_drain_all :: x_drain_sbuffer :: Nil = Enum(4)
  def needDrain(state: UInt): Bool =
    state(1)
  val sbuffer_state = RegInit(x_idle)

  // ---------------------- Store Enq Sbuffer ---------------------

  def getPTag(pa: UInt): UInt =
    pa(PAddrBits - 1, PAddrBits - PTagWidth)

  def getVTag(va: UInt): UInt =
    va(VAddrBits - 1, VAddrBits - VTagWidth)

  def getWord(pa: UInt): UInt =
    pa(PAddrBits-1, 3)

  def getVWord(pa: UInt): UInt =
    pa(PAddrBits-1, 4)

  def getWordOffset(pa: UInt): UInt =
    pa(OffsetWidth-1, 3)

  def getVWordOffset(pa: UInt): UInt =
    pa(OffsetWidth-1, 4)

  def getAddr(ptag: UInt): UInt =
    Cat(ptag, 0.U((PAddrBits - PTagWidth).W))

  def getByteOffset(offect: UInt): UInt =
    Cat(offect(OffsetWidth - 1, 3), 0.U(3.W))

  def isOneOf(key: UInt, seq: Seq[UInt]): Bool =
    if(seq.isEmpty) false.B else Cat(seq.map(_===key)).orR

  def widthMap[T <: Data](f: Int => T) = (0 until StoreBufferSize) map f

  // sbuffer entry count

  val plru = new ValidPseudoLRU(StoreBufferSize)
  val accessIdx = Wire(Vec(EnsbufferWidth + 1, Valid(UInt(SbufferIndexWidth.W))))

  val candidateVec = VecInit(stateVec.map(s => s.isDcacheReqCandidate()))

  val replaceAlgoIdx = plru.way(candidateVec.reverse)._2
  val replaceAlgoNotDcacheCandidate = !stateVec(replaceAlgoIdx).isDcacheReqCandidate()

  assert(!(candidateVec.asUInt.orR && replaceAlgoNotDcacheCandidate), "we have way to select, but replace algo selects invalid way")

  val replaceIdx = replaceAlgoIdx
  plru.access(accessIdx)

  //-------------------------cohCount-----------------------------
  // insert and merge: cohCount=0
  // every cycle cohCount+=1
  // if cohCount(EvictCountBits-1)==1, evict
  val cohTimeOutMask_wire = VecInit(widthMap(i => cohCount(i) >= io.csrCtrl.sbufferTimeout && stateVec(i).isActive()))
  val cohTimeOutMask = RegInit(VecInit(Seq.fill(StoreBufferSize)(false.B)))
  cohTimeOutMask := cohTimeOutMask_wire
  val (cohTimeOutIdx, cohHasTimeOut) = PriorityEncoderWithFlag(cohTimeOutMask)
  val cohTimeOutOH = PriorityEncoderOH(cohTimeOutMask)
  val missqReplayTimeOutMask = VecInit(widthMap(i => missqReplayCount(i)(MissqReplayCountBits - 1) && stateVec(i).w_timeout))
  val (missqReplayTimeOutIdxGen, missqReplayHasTimeOutGen) = PriorityEncoderWithFlag(missqReplayTimeOutMask)
  val missqReplayHasTimeOut = GatedValidRegNext(missqReplayHasTimeOutGen) && !GatedValidRegNext(sbuffer_out_s0_fire)
  val missqReplayTimeOutIdx = RegEnable(missqReplayTimeOutIdxGen, missqReplayHasTimeOutGen)

  //-------------------------sbuffer enqueue-----------------------------

  // Now sbuffer enq logic is divided into 3 stages:

  // sbuffer_in_s0:
  // * read data and meta from store queue
  // * store them in 2 entry fifo queue

  // sbuffer_in_s1:
  // * read data and meta from fifo queue
  // * update sbuffer meta (vtag, ptag, flag)
  // * prevent that line from being sent to dcache (add a block condition)
  // * prepare cacheline level write enable signal, RegNext() data and mask

  // sbuffer_in_s2:
  // * use cacheline level buffer to update sbuffer data and mask
  // * remove dcache write block (if there is)

  val activeMask = VecInit(stateVec.map(s => s.isActive()))
  val validMask  = VecInit(stateVec.map(s => s.isValid()))
  val drainIdx = PriorityEncoder(activeMask)

  val inflightMask = VecInit(stateVec.map(s => s.isInflight()))

  val inptags = io.in.req.map(in => getPTag(in.bits.addr))
  val invtags = io.in.req.map(in => getVTag(in.bits.vaddr))
  val sameTag = inptags(0) === inptags(1) && io.in.req(0).valid && io.in.req(1).valid && io.in.req(0).bits.vecValid && io.in.req(1).bits.vecValid
  val firstWord = getVWord(io.in.req(0).bits.addr)
  val secondWord = getVWord(io.in.req(1).bits.addr)
  // merge condition
  val mergeMask = Wire(Vec(EnsbufferWidth, Vec(StoreBufferSize, Bool())))
  val mergeIdx = mergeMask.map(PriorityEncoder(_)) // avoid using mergeIdx for better timing
  val canMerge = mergeMask.map(ParallelOR(_))
  val mergeVec = mergeMask.map(_.asUInt)

  for(i <- 0 until EnsbufferWidth){
    mergeMask(i) := widthMap(j =>
      inptags(i) === ptag(j) && activeMask(j)
    )
    assert(!(PopCount(mergeMask(i).asUInt) > 1.U && io.in.req(i).fire && io.in.req(i).bits.vecValid))
  }

  // insert (enqueue) scenario:
  // -- if even bank is more empty, the first req inserted into even bank, the second inserted into odd bank
  // -- if the first or second req can be merged into an existing line, it is merged
  // -- if the first and second req are in the same line, they can be inserted or merged into the same entry
  val invalidMask = VecInit(stateVec.map(s => s.isInvalid()))
  val earlyHinted = io.earlyHint.map { _ =>
    val hinted = RegInit(VecInit(Seq.fill(StoreBufferSize)(false.B)))
    // `hintHistory(j)` records that the line currently stored in entry j's ptag has
    // already been hinted. Unlike `hinted`, it is NOT cleared when the entry becomes
    // invalid: when the same line is written again later (possibly into another
    // entry), the new entry inherits the state and does not send a second hint.
    // A slot is recycled only when it is allocated for a different line.
    val hintHistory = RegInit(VecInit(Seq.fill(StoreBufferSize)(false.B)))
    for ((sent, invalid) <- hinted.zip(invalidMask)) {
      when(invalid) {
        sent := false.B
      }
    }
    (hinted, hintHistory)
  }
  val evenInvalidMask = GetEvenBits(invalidMask.asUInt)
  val oddInvalidMask = GetOddBits(invalidMask.asUInt)

  // set only the first one to one, example: 10011010 -> 00000010
  def setFirstOneOH(in: UInt):(UInt, Bool) = { // return (result, isAllZero)
    val size = in.getWidth
    if (size == 1) { (in, !in(0)) } else {
      val hi = setFirstOneOH(in(size - 1, size / 2))
      val lo = setFirstOneOH(in(size / 2 - 1, 0))
      val outHi = Mux(lo._2, hi._1, 0.U)
      (Cat(outHi, lo._1), hi._2 && lo._2)
    }
  }

  val setFirstOneEven = setFirstOneOH(evenInvalidMask)
  val setFirstOneOdd = setFirstOneOH(oddInvalidMask)
  val (evenRawInsertVec, evenCanInsert) = (setFirstOneEven._1, !setFirstOneEven._2)
  val (oddRawInsertVec, oddCanInsert) = (setFirstOneOdd._1, !setFirstOneOdd._2)
  val evenInsertVec = GetEvenBits.reverse(evenRawInsertVec)
  val oddInsertVec = GetOddBits.reverse(oddRawInsertVec)

  val firstInsertEven = PopCount(evenInvalidMask) >= PopCount(oddInvalidMask)
  val secondInsertEven = !firstInsertEven
  val firstInsertVec = Mux(firstInsertEven, evenInsertVec, oddInsertVec)
  val secondInsertVec = Mux(sameTag, firstInsertVec, Mux(secondInsertEven, evenInsertVec, oddInsertVec))
  val firstCanInsert = Mux(firstInsertEven, evenCanInsert, oddCanInsert)
  val secondCanInsert = Mux(sameTag, firstCanInsert, Mux(secondInsertEven, evenCanInsert, oddCanInsert)) &&
                       (EnsbufferWidth >= 2).B

  val enqAllowed = sbuffer_state =/= x_drain_sbuffer
  io.in.req(0).ready := (firstCanInsert || canMerge(0)) && enqAllowed
  io.in.req(1).ready := (secondCanInsert || canMerge(1)) && io.in.req(0).ready

  // this group of signals are only for debug or assert
  val evenRawInsertIdx = PriorityEncoderWithFlag(evenInvalidMask)._1
  val oddRawInsertIdx = PriorityEncoderWithFlag(oddInvalidMask)._1
  val evenInsertIdx = Cat(evenRawInsertIdx, 0.U(1.W))
  val oddInsertIdx = Cat(oddRawInsertIdx, 1.U(1.W))
  val firstInsertIdx = Mux(firstInsertEven, evenInsertIdx, oddInsertIdx)
  val secondInsertIdx = Mux(sameTag, firstInsertIdx, Mux(secondInsertEven, evenInsertIdx, oddInsertIdx))

  val forward_need_uarch_drain = WireInit(false.B)
  val merge_need_uarch_drain = WireInit(false.B)
  val do_uarch_drain = GatedValidRegNext(forward_need_uarch_drain) || GatedValidRegNext(GatedValidRegNext(merge_need_uarch_drain))
  XSPerfAccumulate("do_uarch_drain", do_uarch_drain)

  for (i <- 0 until EnsbufferWidth) {
    // train
    if (EnableStorePrefetchSPB) {
      prefetcher.io.sbuffer_enq(i).valid := io.in.req(i).fire && io.in.req(i).bits.vecValid
      prefetcher.io.sbuffer_enq(i).bits := DontCare
      prefetcher.io.sbuffer_enq(i).bits.vaddr := io.in.req(i).bits.vaddr
    } else {
      prefetcher.io.sbuffer_enq(i).valid := false.B
      prefetcher.io.sbuffer_enq(i).bits := DontCare
    }

    // prefetch req
    if (EnableStorePrefetchAtCommit) {
      if (EnableAtCommitMissTrigger) {
        io.store_prefetch(i).valid := prefetcher.io.prefetch_req(i).valid || (io.in.req(i).fire && io.in.req(i).bits.vecValid && io.in.req(i).bits.prefetch)
      } else {
        io.store_prefetch(i).valid := prefetcher.io.prefetch_req(i).valid || (io.in.req(i).fire && io.in.req(i).bits.vecValid)
      }
      io.store_prefetch(i).bits.paddr := DontCare
      io.store_prefetch(i).bits.vaddr := Mux(prefetcher.io.prefetch_req(i).valid, prefetcher.io.prefetch_req(i).bits.vaddr, io.in.req(i).bits.vaddr)
      prefetcher.io.prefetch_req(i).ready := io.store_prefetch(i).ready
    } else {
      if (EnableStorePrefetchSPB) {
        io.store_prefetch(i) <> prefetcher.io.prefetch_req(i)
      } else {
        io.store_prefetch(i) <> DontCare
        prefetcher.io.prefetch_req(i) <> DontCare
      }
    }
    io.store_prefetch zip prefetcher.io.prefetch_req drop 2 foreach (x => x._1 <> x._2)
  }
  prefetcher.io.memSetPattenDetected := io.memSetPattenDetected

  def wordReqToBufLine( // allocate a new line in sbuffer
    req: DCacheWordReq,
    reqNtl: Bool,
    reqptag: UInt,
    reqvtag: UInt,
    insertIdx: UInt,
    insertVec: UInt,
    wordOffset: UInt
  ): Unit = {
    assert(UIntToOH(insertIdx) === insertVec)
    val samePtagVec = VecInit(widthMap(entryIdx => ptag(entryIdx) === reqptag))
    val sameBlockInflightMask = VecInit(widthMap(entryIdx => samePtagVec(entryIdx) && inflightMask(entryIdx))).asUInt
    assert(!(PopCount(sameBlockInflightMask) > 1.U))
    // Suppress the hint if this line was already hinted by any sbuffer entry,
    // including entries that are in flight or already retired (see `hintHistory`).
    val inheritHint = earlyHinted.map { case (_, history) =>
      (history.asUInt & samePtagVec.asUInt).orR
    }
    (0 until StoreBufferSize).map(entryIdx => {
      when(insertVec(entryIdx)){
        stateVec(entryIdx).state_valid := true.B
        stateVec(entryIdx).w_sameblock_inflight := sameBlockInflightMask.orR // set w_sameblock_inflight when a line is first allocated
        earlyHinted.zip(inheritHint).foreach { case ((hinted, history), inherit) =>
          hinted(entryIdx) := inherit
          history(entryIdx) := inherit
        }
        when(sameBlockInflightMask.orR){
          waitInflightMask(entryIdx) := sameBlockInflightMask
        }
        cohCount(entryIdx) := 0.U
        // missqReplayCount(insertIdx) := 0.U
        ptag(entryIdx) := reqptag
        vtag(entryIdx) := reqvtag // update vtag if a new sbuffer line is allocated
        ntl(entryIdx) := reqNtl
      }
    })
  }

  def mergeWordReq( // merge write req into an existing line
    req: DCacheWordReq,
    reqNtl: Bool,
    reqptag: UInt,
    reqvtag: UInt,
    mergeIdx: UInt,
    mergeVec: UInt,
    wordOffset: UInt
  ): Unit = {
    assert(UIntToOH(mergeIdx) === mergeVec)
    (0 until StoreBufferSize).map(entryIdx => {
      when(mergeVec(entryIdx)) {
        cohCount(entryIdx) := 0.U
        // merge updates ntl from the newly merged store (non-ntl clears the flag)
        ntl(entryIdx) := reqNtl
        // missqReplayCount(entryIdx) := 0.U
        // check if vtag is the same, if not, trigger sbuffer flush
        when(reqvtag =/= vtag(entryIdx)) {
          merge_need_uarch_drain := true.B
        }
      }
    })
  }

  for(((in, vwordOffset), i) <- io.in.req.zip(Seq(firstWord, secondWord)).zipWithIndex){
    writeReq(i).valid := in.fire && in.bits.vecValid
    writeReq(i).bits.vwordOffset := vwordOffset
    writeReq(i).bits.mask := in.bits.mask
    writeReq(i).bits.data := in.bits.data
    writeReq(i).bits.wline := in.bits.wline
    val debug_insertIdx = if(i == 0) firstInsertIdx else secondInsertIdx
    val insertVec = if(i == 0) firstInsertVec else secondInsertVec
    assert(!((PopCount(insertVec) > 1.U) && in.fire && in.bits.vecValid))
    val insertIdx = OHToUInt(insertVec)
    val accessValid = in.fire && in.bits.vecValid
    accessIdx(i).valid := RegNext(accessValid)
    accessIdx(i).bits := RegEnable(Mux(canMerge(i), mergeIdx(i), insertIdx), accessValid)

    XSDebug(accessValid && canMerge(i), p"merge req $i to line [${mergeIdx(i)}]\n")
    XSDebug(accessValid && !canMerge(i), p"insert req $i to line[$insertIdx]\n")
    when(accessValid){
      when(canMerge(i)){
        writeReq(i).bits.wvec := mergeVec(i)
        mergeWordReq(in.bits, in.bits.ntl, inptags(i), invtags(i), mergeIdx(i), mergeVec(i), vwordOffset)
      }.otherwise({
        writeReq(i).bits.wvec := insertVec
        wordReqToBufLine(in.bits, in.bits.ntl, inptags(i), invtags(i), insertIdx, insertVec, vwordOffset)
        assert(debug_insertIdx === insertIdx)
      })
    }
    // XSDebug of mergeWordReq
    (0 until StoreBufferSize).map(entryIdx => {
      XSDebug(
        accessValid && canMerge(i) &&
          mergeVec(i)(entryIdx) && invtags(i) =/= vtag(entryIdx),
        "reqvtag =/= sbufvtag req(vtag %x ptag %x) sbuffer(vtag %x ptag %x)\n",
        invtags(i) << OffsetWidth,
        inptags(i) << OffsetWidth,
        vtag(entryIdx) << OffsetWidth,
        ptag(entryIdx) << OffsetWidth
      )
    })
  }


  for(i <- 0 until StoreBufferSize){
    XSDebug(stateVec(i).isValid(),
      p"[$i] timeout:${cohCount(i)(EvictCountBits-1)} state:${stateVec(i)}\n"
    )
  }

  for((req, i) <- io.in.req.zipWithIndex){
    XSDebug(req.fire && req.bits.vecValid,
      p"accept req [$i]: " +
        p"addr:${Hexadecimal(req.bits.addr)} " +
        p"mask:${Binary(shiftMaskToLow(req.bits.addr,req.bits.mask))} " +
        p"data:${Hexadecimal(shiftDataToLow(req.bits.addr,req.bits.data))}\n"
    )
    XSDebug(req.valid && !req.ready,
      p"req [$i] blocked by sbuffer\n"
    )
  }

  // for now, when enq, trigger a prefetch (if EnableAtCommitMissTrigger)
  require(EnsbufferWidth <= StorePipelineWidth)

  // ---------------------- Send Dcache Req ---------------------

  val sbuffer_empty = Cat(invalidMask).andR
  // All_flush completion must also wait until store misses in MSHR are drained.
  val sbuffer_mshr_empty = sbuffer_empty && io.mshr_store_empty
  val inReq_empty = !Cat(io.in.req.map(_.valid)).orR
  val cmo_empty = sbuffer_mshr_empty && inReq_empty
  val all_empty = cmo_empty && io.sqempty
  val drainAllDone = Mux(io.flush.isCmo, cmo_empty, all_empty)
  val threshold = Wire(UInt(5.W)) // RegNext(io.csrCtrl.sbuffer_threshold +& 1.U)
  threshold := Constantin.createRecord(s"StoreBufferThreshold_${p(XSCoreParamsKey).HartId}", initValue = 9)
  val base = Wire(UInt(5.W))
  base := Constantin.createRecord(s"StoreBufferBase_${p(XSCoreParamsKey).HartId}", initValue = 1)
  val ActiveCount = PopCount(activeMask)
  val ValidCount = PopCount(validMask)
  val forceThreshold = Mux(io.force_write, threshold - base, threshold)
  val do_eviction = GatedValidRegNext(ActiveCount >= forceThreshold || ActiveCount === (StoreBufferSize-1).U || ValidCount === (StoreBufferSize).U, init = false.B)
  require((StoreBufferThreshold + 1) <= StoreBufferSize)

  XSDebug(p"ActiveCount[$ActiveCount]\n")

  io.sbempty := GatedValidRegNext(cmo_empty)
  io.sbFull  := GatedValidRegNext(ValidCount === (StoreBufferSize).U)
  io.flush.empty := GatedValidRegNext(all_empty)
  // lru.io.flush := sbuffer_state === x_drain_all && empty
  switch(sbuffer_state){
    is(x_idle){
      when(io.flush.valid){
        sbuffer_state := x_drain_all
      }.elsewhen(do_uarch_drain){
        sbuffer_state := x_drain_sbuffer
      }.elsewhen(do_eviction){
        sbuffer_state := x_replace
      }
    }
    is(x_drain_all){
      when(drainAllDone){
        sbuffer_state := x_idle
      }
    }
    is(x_drain_sbuffer){
      when(io.flush.valid){
        sbuffer_state := x_drain_all
      }.elsewhen(sbuffer_empty){
        sbuffer_state := x_idle
      }
    }
    is(x_replace){
      when(io.flush.valid){
        sbuffer_state := x_drain_all
      }.elsewhen(do_uarch_drain){
        sbuffer_state := x_drain_sbuffer
      }.elsewhen(!do_eviction){
        sbuffer_state := x_idle
      }
    }
  }
  XSDebug(p"sbuffer state:${sbuffer_state} do eviction:${do_eviction} empty:${all_empty} cmo_empty:${cmo_empty}\n")

  def noSameBlockInflight(idx: UInt): Bool = {
    // stateVec(idx) itself must not be s_inflight
    !Cat(widthMap(i => inflightMask(i) && ptag(idx) === ptag(i))).orR
  }

  def genSameBlockInflightMask(ptag_in: UInt): UInt = {
    val mask = VecInit(widthMap(i => inflightMask(i) && ptag_in === ptag(i))).asUInt // quite slow, use it with care
    assert(!(PopCount(mask) > 1.U))
    mask
  }

  def haveSameBlockInflight(ptag_in: UInt): Bool = {
    genSameBlockInflightMask(ptag_in).orR
  }

  // ---------------------------------------------------------------------------
  // sbuffer to dcache pipeline
  // ---------------------------------------------------------------------------

  // Now sbuffer deq logic is divided into 2 stages:

  // sbuffer_out_s0:
  // * read data and meta from sbuffer
  // * RegNext() them
  // * set line state to inflight

  // sbuffer_out_s1:
  // * send write req to dcache

  // sbuffer_out_extra:
  // * receive write result from dcache
  // * update line state

  val sbuffer_out_s1_ready = Wire(Bool())

  // Store Offload candidates
  // Avoid selecting entries written this cycle; prior writes complete before S1 reads data/mask.
  val storeOffloadStableFull = VecInit(widthMap { i =>
    val updating = writeReq.map(w => w.valid && w.bits.wvec(i)).reduce(_ || _)
    stateVec(i).isDcacheReqCandidate() && mask(i).asUInt.andR && !updating
  })

  val storeOffloadArb = Module(new RRArbiter(UInt(SbufferIndexWidth.W), StoreBufferSize))
  for (i <- 0 until StoreBufferSize) {
    storeOffloadArb.io.in(i).valid := storeOffloadActive && storeOffloadStableFull(i)
    storeOffloadArb.io.in(i).bits := i.U
  }

  // ---------------------------------------------------------------------------
  // sbuffer_out_s0
  // ---------------------------------------------------------------------------

  val need_drain = needDrain(sbuffer_state)
  val need_replace = do_eviction || (sbuffer_state === x_replace)

  val storeOffloadValid = !need_drain && !cohHasTimeOut && !need_replace && storeOffloadArb.io.out.valid
  val sbuffer_out_s0_evictionIdx = Mux(missqReplayHasTimeOut,
    missqReplayTimeOutIdx,
    Mux(need_drain,
      drainIdx,
      Mux(cohHasTimeOut, cohTimeOutIdx, Mux(storeOffloadValid, storeOffloadArb.io.out.bits, replaceIdx))
    )
  )

  // If there is a inflight dcache req which has same ptag with sbuffer_out_s0_evictionIdx's ptag,
  // current eviction should be blocked.
  val sbuffer_out_s0_valid = missqReplayHasTimeOut ||
    stateVec(sbuffer_out_s0_evictionIdx).isDcacheReqCandidate() &&
    (need_drain || cohHasTimeOut || need_replace || storeOffloadValid)
  assert(!(
    stateVec(sbuffer_out_s0_evictionIdx).isDcacheReqCandidate() &&
    !noSameBlockInflight(sbuffer_out_s0_evictionIdx)
  ))
  val sbuffer_out_s0_cango = sbuffer_out_s1_ready
  sbuffer_out_s0_fire := sbuffer_out_s0_valid && sbuffer_out_s0_cango

  io.earlyHint.zip(earlyHinted).foreach { case (hint, (hinted, hintHistory)) =>
    // The margin comes from the mem-local SbufferEarlyHintConfig (or the
    // directed unit test's override), checked above.
    val margin = hintMargin.U
    // forceThreshold may exceed the pool size (it comes from the CSR/Constantin
    // threshold, independent of StoreBufferSize), clamp the pressure window to
    // the entries that actually exist in this buffer.
    val maxThreshold = (StoreBufferSize - 1).U
    val replaceThreshold = Mux(forceThreshold < maxThreshold, forceThreshold, maxThreshold)
    val earlyThreshold = Mux(replaceThreshold > margin, replaceThreshold - margin, 1.U)
    val underPressure = ActiveCount >= earlyThreshold || ValidCount === StoreBufferSize.U

    val unhinted = VecInit(widthMap(idx => candidateVec(idx) && !hinted(idx)))
    val hasData = VecInit(mask.map(_.asUInt.orR))
    val fullLine = VecInit(mask.map(_.asUInt.andR))
    val fullCandidates = VecInit(widthMap(idx => unhinted(idx) && fullLine(idx)))
    val newEviction = sbuffer_out_s0_valid && !missqReplayHasTimeOut
    val victim = sbuffer_out_s0_evictionIdx
    val hintVictim = newEviction && unhinted(victim) && hasData(victim)
    val hintReplacement = unhinted(replaceIdx) && hasData(replaceIdx)
    val speculate = !need_drain && !io.flush.valid && !do_uarch_drain
    val hintIdx = Mux(hintVictim, victim, Mux(hintReplacement, replaceIdx, PriorityEncoder(fullCandidates)))
    hint.valid := margin.orR && underPressure && (hintVictim || speculate && (hintReplacement || fullCandidates.asUInt.orR))
    hint.bits.paddr := getAddr(ptag(hintIdx))
    // A block is hinted at most once per sbuffer record lifetime: the target is
    // always an unhinted, data-holding dcache-request candidate, and the successor
    // of a hinted line inherits both `hinted` and `hintHistory` on allocation.
    assert(!hint.fire || unhinted(hintIdx), "sbuffer early hint sent twice for the same entry")
    assert(!hint.fire || hasData(hintIdx), "sbuffer early hint sent for an entry without data")
    when(hint.fire) {
      hinted(hintIdx) := true.B
      hintHistory(hintIdx) := true.B
    }

    XSPerfSeqAccumulate("early_hint", hint.fire, Seq(
      "full_line" -> fullLine(hintIdx),
      "partial_line" -> !fullLine(hintIdx)
    ))
    val evictingNew = sbuffer_out_s0_fire && newEviction
    XSPerfSeqAccumulate("early_hint", evictingNew, Seq(
      "evictions" -> true.B,
      "evictions_hinted" -> (hinted(victim) || hint.fire && hintIdx === victim)
    ))
  }

  // Update Store Offload ownership
  val sbuffer_out_s0_timeout = !missqReplayHasTimeOut && !need_drain && cohHasTimeOut
  storeOffloadArb.io.out.ready := sbuffer_out_s0_fire && storeOffloadValid && !missqReplayHasTimeOut
  val sbuffer_out_s0_storeOffload = if (EnableStoreOffload) {
    val storeOffload = stateVec(sbuffer_out_s0_evictionIdx).storeOffload.get
    // A timeout starts a new training window. Replays keep their original ownership.
    val selectStoreOffload = storeOffloadActive && !sbuffer_out_s0_timeout &&
      storeOffloadStableFull(sbuffer_out_s0_evictionIdx)
    when(sbuffer_out_s0_fire && selectStoreOffload) {
      storeOffload.owned := true.B
    }
    storeOffload.owned || selectStoreOffload
  } else {
    false.B
  }

  // ---------------------------------------------------------------------------
  // sbuffer_out_s1
  // ---------------------------------------------------------------------------

  // TODO: use EnsbufferWidth
  val shouldWaitWriteFinish = GatedValidRegNext(VecInit((0 until EnsbufferWidth).map{i =>
    (writeReq(i).bits.wvec.asUInt & UIntToOH(sbuffer_out_s0_evictionIdx).asUInt).orR &&
    writeReq(i).valid
  }).asUInt.orR)
  // block dcache write if read / write hazard
  val blockDcacheWrite = shouldWaitWriteFinish

  val sbuffer_out_s1_valid = RegInit(false.B)
  sbuffer_out_s1_ready := io.dcache.req.ready && !blockDcacheWrite || !sbuffer_out_s1_valid
  val sbuffer_out_s1_fire = io.dcache.req.fire

  // when sbuffer_out_s1_fire, send dcache req stored in pipeline reg to dcache
  when(sbuffer_out_s1_fire){
    sbuffer_out_s1_valid := false.B
  }
  // when sbuffer_out_s0_fire, read dcache req data and store them in a pipeline reg
  when(sbuffer_out_s0_cango){
    sbuffer_out_s1_valid := sbuffer_out_s0_valid
  }
  when(sbuffer_out_s0_fire){
    stateVec(sbuffer_out_s0_evictionIdx).state_inflight := true.B
    stateVec(sbuffer_out_s0_evictionIdx).w_timeout := false.B
    // stateVec(sbuffer_out_s0_evictionIdx).s_pipe_req := true.B
  }
  XSDebug(sbuffer_out_s0_fire, p"$sbuffer_out_s0_evictionIdx will be sent to Dcache\n")

  XSDebug(p"need drain:$need_drain cohHasTimeOut: $cohHasTimeOut need replace:$need_replace\n")
  XSDebug(p"drainIdx:$drainIdx tIdx:$cohTimeOutIdx replIdx:$replaceIdx " +
    p"blocked:${!noSameBlockInflight(sbuffer_out_s0_evictionIdx)} v:${activeMask(sbuffer_out_s0_evictionIdx)}\n")
  XSDebug(p"sbuffer_out_s0_valid:$sbuffer_out_s0_valid evictIdx:$sbuffer_out_s0_evictionIdx dcache ready:${io.dcache.req.ready}\n")
  // Note: if other dcache req in the same block are inflight,
  // the lru update may not accurate
  accessIdx(EnsbufferWidth).valid :=
    need_replace && !need_drain && !cohHasTimeOut && !missqReplayHasTimeOut && sbuffer_out_s0_cango && activeMask(replaceIdx)
  accessIdx(EnsbufferWidth).bits := replaceIdx
  val sbuffer_out_s1_evictionIdx = RegEnable(sbuffer_out_s0_evictionIdx, sbuffer_out_s0_fire)
  val sbuffer_out_s1_evictionPTag = RegEnable(ptag(sbuffer_out_s0_evictionIdx), sbuffer_out_s0_fire)
  val sbuffer_out_s1_evictionVTag = RegEnable(vtag(sbuffer_out_s0_evictionIdx), sbuffer_out_s0_fire)

  io.dcache.req.valid := sbuffer_out_s1_valid && !blockDcacheWrite
  io.dcache.req.bits := DontCare
  io.dcache.req.bits.cmd   := MemoryOpConstants.M_XWR
  io.dcache.req.bits.addr  := getAddr(sbuffer_out_s1_evictionPTag)
  io.dcache.req.bits.vaddr := getAddr(sbuffer_out_s1_evictionVTag)
  io.dcache.req.bits.data  := data(sbuffer_out_s1_evictionIdx).asUInt
  io.dcache.req.bits.mask  := mask(sbuffer_out_s1_evictionIdx).asUInt
  io.dcache.req.bits.id := sbuffer_out_s1_evictionIdx
  io.dcache.req.bits.ntl := ntl(sbuffer_out_s1_evictionIdx)
  io.dcache.req.bits.storeOffload := RegEnable(sbuffer_out_s0_storeOffload, false.B, sbuffer_out_s0_fire)

  XSDebug(sbuffer_out_s1_fire,
    p"send buf [$sbuffer_out_s1_evictionIdx] to Dcache, req fire\n"
  )

  // update sbuffer status according to dcache resp source

  def id_to_sbuffer_id(id: UInt): UInt = {
    require(id.getWidth >= log2Up(StoreBufferSize))
    id(log2Up(StoreBufferSize)-1, 0)
  }

  if (EnableStoreOffload) {
    val pos = posStoreOffload.get
    val neg = negStoreOffload.get
    val replay = RegEnable(missqReplayHasTimeOut, false.B, sbuffer_out_s0_fire)
    val timeout = RegEnable(sbuffer_out_s0_timeout, false.B, sbuffer_out_s0_fire)

    // Sample the final mask after any merge at S0. A replay carries the previous decision.
    val observe = sbuffer_out_s1_fire && !replay
    val fullLine = io.dcache.req.bits.mask.andR
    val posBefore = Mux(timeout, 0.U, pos)
    val negBefore = Mux(timeout, 0.U, neg)
    val exitStoreOffload = observe && !fullLine && negBefore === (storeOffloadExitThreshold - 1).U
    val acceptedByL1 = io.dcache.hit_resps.map { resp =>
      resp.fire && stateVec(id_to_sbuffer_id(resp.bits.id)).storeOffload.get.owned
    }.reduce(_ || _)
    val sentPut = io.dcache.storeOffload.get.sent.map(_.valid).reduce(_ || _)

    when(!storeOffloadEnabled || (sbuffer_state === x_drain_all && drainAllDone) || exitStoreOffload) {
      pos := 0.U
      neg := 0.U
    }.otherwise {
      when(observe) {
        pos := Mux(fullLine, posBefore + 1.U, posBefore)
        neg := Mux(fullLine, negBefore, negBefore + 1.U)
      }
      // A timeout sample belongs to the next window, even if an older store is accepted this cycle.
      when((acceptedByL1 || sentPut) && !(observe && timeout)) {
        neg := 0.U
      }
    }
  }

  // hit resp
  io.dcache.hit_resps.map(resp => {
    val dcache_resp_id = resp.bits.id
    when (resp.fire) {
      // Clear Store Offload ownership when DCache accepts the request.
      stateVec(id_to_sbuffer_id(dcache_resp_id)).storeOffload.foreach(_.owned := false.B)
      stateVec(dcache_resp_id).state_inflight := false.B
      stateVec(dcache_resp_id).state_valid := false.B
      assert(!resp.bits.replay)
      assert(stateVec(dcache_resp_id).state_inflight === true.B)
    }

    // Update w_sameblock_inflight flag is delayed for 1 cycle
    //
    // When a new req allocate a new line in sbuffer, sameblock_inflight check will ignore
    // current dcache.hit_resps. Then, in the next cycle, we have plenty of time to check
    // if the same block is still inflight
    (0 until StoreBufferSize).map(i => {
      when(
        stateVec(i).w_sameblock_inflight &&
        stateVec(i).state_valid &&
        GatedValidRegNext(resp.fire) &&
        waitInflightMask(i) === UIntToOH(RegEnable(id_to_sbuffer_id(dcache_resp_id), resp.fire))
      ){
        stateVec(i).w_sameblock_inflight := false.B
      }
    })
  })

  io.dcache.hit_resps.zip(dataModule.io.maskFlushReq).map{case (resp, maskFlush) => {
    maskFlush.valid := resp.fire
    maskFlush.bits.wvec := UIntToOH(resp.bits.id)
  }}

  // Store Offload request handler
  /**
   * Store Offload request handling logic
   *
   * This section manages the lifecycle of Store Offload requests, including:
   * 1. Confirming Store Offload requests from the MainPipe.
   * 2. Sending Store Offload requests to StoreOffloadSender for memory channel access.
   * 3. Updating the state of Store Offload requests based on memory channel responses.
   *
   */

  io.storeOffloadBusy := false.B
  io.dcache.storeOffload.foreach { storeOffload =>
    // WFI drains descriptors accepted by a sender through AccessAck. Earlier entries stay local.
    io.storeOffloadBusy := storeOffload.read.map(_.valid).reduce(_ || _) ||
      stateVec.map(_.storeOffload.get.waitAck).reduce(_ || _)

    // Handle the confirmed Store Offload request from MainPipe
    val classifiedId = id_to_sbuffer_id(storeOffload.classified.bits)
    val classifiedOffloadState = stateVec(classifiedId).storeOffload.get
    when(storeOffload.classified.valid) {
      assert(stateVec(classifiedId).isInflight() && classifiedOffloadState.owned)
      assert(mask(classifiedId).asUInt.andR)
      assert(!classifiedOffloadState.ready && !classifiedOffloadState.waitAck)
      classifiedOffloadState.ready := true.B
    }

    // Sending Store Offload requests to the memory channels
    val preferLLC = if (cfg.enableStoreOffloadLLC) {
      storeOffloadEnabled && storeOffloadLLCEnabled && posStoreOffload.get >= storeOffloadLLCThreshold.U
    } else {
      false.B
    }

    for (ch <- 0 until numMemChannels) {
      // Arbiter Logic
      val descriptors = Module(new RRArbiter(new StoreOffloadRequest, StoreBufferSize))
      for (i <- 0 until StoreBufferSize) {
        val entryOffload = stateVec(i).storeOffload.get
        val channel = if (numMemChannels > 1 && channelSelByAddr) ptag(i)(memChannelBits - 1, 0) else 0.U
        descriptors.io.in(i).valid := entryOffload.ready && channel === ch.U
        descriptors.io.in(i).bits.id := i.U
        descriptors.io.in(i).bits.paddr := getAddr(ptag(i))
        descriptors.io.in(i).bits.vaddr := getAddr(vtag(i))
        // The sender latches the current policy when it accepts the descriptor.
        descriptors.io.in(i).bits.preferLLC := preferLLC
        when(descriptors.io.in(i).fire) { entryOffload.ready := false.B }
      }

      // Sending the selected Store Offload request to the corresponding memory channel
      storeOffload.send(ch) <> descriptors.io.out

      val read = storeOffload.read(ch).bits
      storeOffload.data(ch) := data(id_to_sbuffer_id(read.id)).asUInt
        .asTypeOf(Vec(blockBytes / (l1BusDataWidth / 8), UInt(l1BusDataWidth.W)))(read.beat)

      // Update state
      val sentOffload = stateVec(id_to_sbuffer_id(storeOffload.sent(ch).bits)).storeOffload.get
      when(storeOffload.sent(ch).valid) {
        assert(sentOffload.owned)
        sentOffload.waitAck := true.B
      }
    }

    // Handling the completion of a Store Offload request and updating the corresponding state
    storeOffload.done.ready := true.B
    val done = storeOffload.done
    val doneId = id_to_sbuffer_id(done.bits.id)
    storeOffload.donePAddr := getAddr(ptag(doneId))
    val doneState = stateVec(doneId)
    val doneOffload = doneState.storeOffload.get   // for BEU report

    val completed = done.fire && !done.bits.denied

    when(done.fire) {
      assert(done.bits.id < StoreBufferSize.U)
      assert(doneOffload.owned && doneState.isInflight())
      assert(doneOffload.waitAck || storeOffload.sent.map(s => s.valid && s.bits === done.bits.id).reduce(_ || _))
      doneOffload := 0.U.asTypeOf(new SbufferOffloadState)
      doneState.state_inflight := false.B
      doneState.state_valid := false.B
      doneState.w_timeout := false.B
    }
    for (i <- 0 until StoreBufferSize) {
      when(stateVec(i).w_sameblock_inflight && stateVec(i).state_valid &&
        RegNext(done.fire, false.B) && waitInflightMask(i) ===
          UIntToOH(RegEnable(doneId, done.fire), StoreBufferSize)) {
        stateVec(i).w_sameblock_inflight := false.B
      }
    }
    dataModule.io.maskFlushReq.last.valid := done.fire
    dataModule.io.maskFlushReq.last.bits.wvec := UIntToOH(doneId, StoreBufferSize)

    XSPerfAccumulate("store_offload_classified", storeOffload.classified.valid)
    XSPerfAccumulate("store_offload_completed", completed)
    XSPerfAccumulate("store_offload_denied", done.fire && done.bits.denied)
  }

  // replay resp
  val replay_resp_id = io.dcache.replay_resp.bits.id
  when (io.dcache.replay_resp.fire) {
    missqReplayCount(replay_resp_id) := 0.U
    stateVec(replay_resp_id).w_timeout := true.B
    // waiting for timeout
    assert(io.dcache.replay_resp.bits.replay)
    assert(stateVec(replay_resp_id).state_inflight === true.B)
  }

  // TODO: reuse cohCount
  (0 until StoreBufferSize).map(i => {
    when(stateVec(i).w_timeout && stateVec(i).state_inflight && !missqReplayCount(i)(MissqReplayCountBits-1)) {
      missqReplayCount(i) := missqReplayCount(i) + 1.U
    }
    when(activeMask(i) && !cohTimeOutMask(i)){
      cohCount(i) := cohCount(i)+1.U
    }
  })

  if (env.EnableDifftest) {
    // hit resp
    io.dcache.hit_resps.zipWithIndex.map{case (resp, index) => {
      val difftest = DifftestModule(new DiffSbufferEvent, delay = 1)
      val dcache_resp_id = resp.bits.id
      difftest.coreid := io.hartId
      difftest.index  := 1.U + index.U
      difftest.valid  := resp.fire && !resp.bits.miss
      difftest.addr   := getAddr(ptag(dcache_resp_id))
      difftest.data   := data(dcache_resp_id).asTypeOf(Vec(CacheLineBytes, UInt(8.W)))
      difftest.mask   := mask(dcache_resp_id).asUInt
    }}

    // Store Offload completion
    if (EnableStoreOffload) {
      val done = io.dcache.storeOffload.get.done
      val doneId = id_to_sbuffer_id(done.bits.id)
      val difftest = DifftestModule(new DiffSbufferEvent, delay = 1)
      difftest.coreid := io.hartId
      difftest.index := (1 + NumDcacheWriteResp).U
      difftest.valid := done.fire && !done.bits.denied
      difftest.addr := getAddr(ptag(doneId))
      difftest.data := data(doneId).asTypeOf(Vec(CacheLineBytes, UInt(8.W)))
      difftest.mask := mask(doneId).asUInt
    }
  }

  // ---------------------- Load Data Forward ---------------------
  val mismatch = Wire(Vec(LoadPipelineWidth, Bool()))
  XSPerfAccumulate("vaddr_match_failed", mismatch(0) || mismatch(1))
  for ((forward, i) <- io.forward.zipWithIndex) {
    val s0ReqValid = forward.s0Req.valid
    val s0Req = forward.s0Req.bits
    val s1ReqValid = RegNext(s0ReqValid)
    val s1Req = RegEnable(s0Req, s0ReqValid)
    val s1Paddr = forward.s1Req.paddr
    val s1Kill = forward.s1Kill
    val s2RespValid = forward.s2Resp.valid
    val s2Resp = forward.s2Resp.bits
    val vtag_matches = VecInit(widthMap(w => vtag(w) === getVTag(s1Req.vaddr)))
    // ptag_matches uses paddr from dtlb, which is far from sbuffer
    val ptag_matches = VecInit(widthMap(w => RegEnable(ptag(w), s1ReqValid) === RegEnable(getPTag(s1Paddr), s1ReqValid)))
    val tag_matches = vtag_matches
    val tag_mismatch = RegNext(s1ReqValid) && VecInit(widthMap(w =>
      GatedValidRegNext(vtag_matches(w)) =/= ptag_matches(w) && GatedValidRegNext((activeMask(w) || inflightMask(w)))
    )).asUInt.orR && !RegEnable(s1Kill, s1ReqValid)
    mismatch(i) := tag_mismatch
    when (tag_mismatch) {
      forward_need_uarch_drain := true.B
    }
    XSDebug(
      tag_mismatch,
      "forward tag mismatch: pmatch %x vmatch %x vaddr %x paddr %x\n",
      RegNext(ptag_matches.asUInt),
      RegNext(vtag_matches.asUInt),
      RegNext(s1Req.vaddr),
      RegNext(s1Paddr)
    )
    val valid_tag_matches = widthMap(w => tag_matches(w) && activeMask(w))
    val inflight_tag_matches = widthMap(w => tag_matches(w) && inflightMask(w))
    val line_offset_mask = UIntToOH(getVWordOffset(s1Paddr))

    val valid_tag_match_reg = valid_tag_matches.map(RegEnable(_, false.B, s1ReqValid))
    val inflight_tag_match_reg = inflight_tag_matches.map(RegEnable(_, false.B, s1ReqValid))
    val forward_mask_candidate_reg = RegEnable(
      VecInit(mask.map(entry => entry(getVWordOffset(s1Paddr)))),
      s1ReqValid
    )
    val forward_data_candidate_reg = RegEnable(
      VecInit(data.map(entry => entry(getVWordOffset(s1Paddr)))),
      s1ReqValid
    )

    val selectedValidMask = Mux1H(valid_tag_match_reg, forward_mask_candidate_reg)
    val selectedValidData = Mux1H(valid_tag_match_reg, forward_data_candidate_reg)
    selectedValidMask.suggestName("selectedValidMask_"+i)
    selectedValidData.suggestName("selectedValidData_"+i)

    val selectedInflightMask = Mux1H(inflight_tag_match_reg, forward_mask_candidate_reg)
    val selectedInflightData = Mux1H(inflight_tag_match_reg, forward_data_candidate_reg)
    selectedInflightMask.suggestName("selectedInflightMask_"+i)
    selectedInflightData.suggestName("selectedInflightData_"+i)

    // currently not being used
    val selectedInflightMaskFast = Mux1H(line_offset_mask, Mux1H(inflight_tag_matches, mask).asTypeOf(Vec(CacheLineVWords, Vec(VDataBytes, Bool()))))
    val selectedValidMaskFast = Mux1H(line_offset_mask, Mux1H(valid_tag_matches, mask).asTypeOf(Vec(CacheLineVWords, Vec(VDataBytes, Bool()))))

    s2Resp.matchInvalid := tag_mismatch // paddr / vaddr cam result does not match

    if (EnableStoreOffload) {
      // Only full lines become owned by Store Offload. Capture the entry ID with the forwarding data.
      val s1StoreOffloadEntryOH = VecInit(widthMap(w =>
        inflight_tag_matches(w) && stateVec(w).storeOffload.get.owned
      )).asUInt
      val s2StoreOffloadEntryOH = RegEnable(s1StoreOffloadEntryOH, 0.U(StoreBufferSize.W), s1ReqValid)
      s2Resp.cancelDCacheMiss := s2RespValid && !tag_mismatch && s2StoreOffloadEntryOH.orR
    } else {
      s2Resp.cancelDCacheMiss := false.B
    }

    for (j <- 0 until VDataBytes) {
      s2Resp.forwardMask(j) := false.B
      s2Resp.forwardData(j) := DontCare

      // valid entries have higher priority than inflight entries
      when(selectedInflightMask(j)) {
        s2Resp.forwardMask(j) := true.B
        s2Resp.forwardData(j) := selectedInflightData(j)
      }
      when(selectedValidMask(j)) {
        s2Resp.forwardMask(j) := true.B
        s2Resp.forwardData(j) := selectedValidData(j)
      }
    }
    s2RespValid := RegNext(s1ReqValid)
  }

  for (i <- 0 until StoreBufferSize) {
    XSDebug("sbf entry " + i + " : ptag %x vtag %x valid %x active %x inflight %x w_timeout %x\n",
      ptag(i) << OffsetWidth,
      vtag(i) << OffsetWidth,
      stateVec(i).isValid(),
      activeMask(i),
      inflightMask(i),
      stateVec(i).w_timeout
    )
  }

  /*
  *
  **********************************************************
  *      -------------                   -------------     *
  *      | XiangShan |                   |    NEMU   |     *
  *      -------------                   -------------     *
  *            |                               |           *
  *            V                               V           *
  *          -----                           -----         *
  *          | Q |                           | Q |         *
  *          | U |                           | U |         *
  *          | E |                           | E |         *
  *          | U |                           | U |         *
  *          | E |                           | E |         *
  *          |   |                           |   |         *
  *          -----                           -----         *
  *            |                               |           *
  *            |        --------------         |           *
  *            |>>>>>>>>|  DIFFTEST  |<<<<<<<<<|           *
  *                     --------------                     *
  **********************************************************
  */

  io.diffStore := DontCare
  if (env.EnableDifftest) {
    var diffStoreEventCount: Int = 0
    val VecMemFLOWMaxNumber = 16
    val WlineMaxNumber = blockWords

    // To align with 'nemu', we need:
    //  For 'unit-store' and 'whole' vector store instr, we re-split here,
    //  and for the res, we do nothing.
    for (i <- 0 until EnsbufferWidth) {
      diffStoreEventCount += 1

      val uop              = io.diffStore.diffInfo(i).uop

      val isVse           = LSUOpType.isUStride(uop.fuOpType)
      val isVsm           = LSUOpType.isMasked(uop.fuOpType)
      val isVsr           = LSUOpType.isWhole(uop.fuOpType)

      // log2(eew) - 3
      // 0: eew = 8
      // 3: eew = 64
      val log2eewM3       = LSUOpType.vecElemSize(uop.fuOpType)
      // EEB = EEW / 8 = 2^(log2(EEW) - 3)
      val EEB             = (1.U << log2eewM3).asUInt //Only when VLEN=128 effective element byte
      val EEW         = (EEB << 3.U).asUInt
      val nf              = 0.U

      val isSegment       = nf =/= 0.U && !isVsm
      val isVSLine        = (isVse || isVsm || isVsr) && !isSegment
      val isWline         = io.diffStore.cacheableStore(i).bits.wline

      // The number of stores generated by a uop theroy.
      // No other vector instructions need to be considered.
      val flow            = Mux(
                              isVSLine,
                              (16.U >> log2eewM3).asUInt,
                              0.U
                            )

      val rawData         = io.diffStore.cacheableStore(i).bits.data
      val rawAddr         = io.diffStore.cacheableStore(i).bits.addr
      val rawMask         = io.diffStore.cacheableStore(i).bits.mask

      // A common difftest interface for scalar and vector instr
      val difftestCommon = DifftestModule(new DiffStoreEvent, delay = 2, dontCare = true)

      val storeCommitValid = io.diffStore.cacheableStore(i).fire && rawMask.orR && io.diffStore.cacheableStore(i).bits.vecValid
      difftestCommon.coreid       := io.hartId
      difftestCommon.index        := i.U
      difftestCommon.valid        := storeCommitValid

      difftestCommon.wLine        := isWline
      difftestCommon.vecNeedSplit := isVSLine
      difftestCommon.eew          := EEB
      difftestCommon.offset       := io.diffStore.diffInfo(i).offset

      difftestCommon.pc           := io.diffStore.diffInfo(i).uop.pc
      difftestCommon.robidx       := io.diffStore.diffInfo(i).uop.robIdx.value
      difftestCommon.storeOffset  := io.diffStoreOffset.get(i)
      difftestCommon.preCommit    := io.diffStorePreCommit.get(i)

      difftestCommon.addr     := rawAddr
      difftestCommon.data     := rawData(63, 0)
      difftestCommon.highData := rawData(127, 64)
      difftestCommon.mask     := rawMask

      assert(!storeCommitValid || rawData === 0.U || !isWline, "wline only supports whole zero write now")
    }
    println("PMA Store: diffStoreEventCount = " + diffStoreEventCount)

    // the event that nc store to main memory
    val ncmmStoreEvent = DifftestModule(new DiffStoreEvent, delay = 2, dontCare = true)
    val dataMask = Cat((0 until DCacheWordBytes).reverse.map(i => Fill(8, io.diffStore.ncStore.bits.mask(i))))
    ncmmStoreEvent.coreid := io.hartId
    ncmmStoreEvent.index := diffStoreEventCount.U
    ncmmStoreEvent.valid := io.diffStore.ncStore.valid && io.diffStore.ncStore.bits.memBackTypeMM
    ncmmStoreEvent.addr := Cat(io.diffStore.ncStore.bits.addr(PAddrBits - 1, DCacheWordOffset), 0.U(DCacheWordOffset.W)) // aligned to 8 bytes
    ncmmStoreEvent.data := io.diffStore.ncStore.bits.data & dataMask // data align
    ncmmStoreEvent.highData := 0.U
    ncmmStoreEvent.mask := io.diffStore.ncStore.bits.mask
    ncmmStoreEvent.wLine := 0.U
    ncmmStoreEvent.vecNeedSplit := 0.U
    ncmmStoreEvent.eew := 0.U
    ncmmStoreEvent.offset := 0.U
    ncmmStoreEvent.pc := io.diffStore.diffInfo(0).uop.pc
    ncmmStoreEvent.robidx := io.diffStore.diffInfo(0).uop.robIdx.value
    ncmmStoreEvent.storeOffset := io.diffStoreOffset.get(0)
    ncmmStoreEvent.preCommit := io.diffStorePreCommit.get(0)
  }


  val perf_valid_entry_count = RegNext(PopCount(VecInit(stateVec.map(s => !s.isInvalid())).asUInt))
  XSPerfHistogram("util", perf_valid_entry_count, true.B, 0, StoreBufferSize, 1)
  XSPerfAccumulate("sbuffer_req_valid", PopCount(VecInit(io.in.req.map(_.valid)).asUInt))
  XSPerfAccumulate("sbuffer_req_fire", PopCount(VecInit(io.in.req.map(_.fire)).asUInt))
  XSPerfAccumulate("sbuffer_req_fire_vecinvalid", PopCount(VecInit(io.in.req.map(data => data.fire && !data.bits.vecValid)).asUInt))
  XSPerfAccumulate("sbuffer_merge", PopCount(VecInit(io.in.req.zipWithIndex.map({case (in, i) => in.fire && canMerge(i)})).asUInt))
  XSPerfAccumulate("sbuffer_newline", PopCount(VecInit(io.in.req.zipWithIndex.map({case (in, i) => in.fire && !canMerge(i)})).asUInt))
  XSPerfAccumulate("dcache_req_valid", io.dcache.req.valid)
  XSPerfAccumulate("dcache_req_fire", io.dcache.req.fire)
  XSPerfAccumulate("sbuffer_idle", sbuffer_state === x_idle)
  XSPerfAccumulate("sbuffer_flush", sbuffer_state === x_drain_sbuffer)
  XSPerfAccumulate("sbuffer_replace", sbuffer_state === x_replace)
  XSPerfAccumulate("evenCanInsert", evenCanInsert)
  XSPerfAccumulate("oddCanInsert", oddCanInsert)
  XSPerfAccumulate("mainpipe_resp_valid", io.dcache.main_pipe_hit_resp.fire)
  //XSPerfAccumulate("refill_resp_valid", io.dcache.refill_hit_resp.fire)
  XSPerfAccumulate("replay_resp_valid", io.dcache.replay_resp.fire)
  XSPerfAccumulate("coh_timeout", cohHasTimeOut)
  XSPerfAccumulate("sbuffer_imbalanced_stall", io.in.req.head.valid && !firstCanInsert && secondCanInsert && io.physicalStoreQueueFull)

  // val (store_latency_sample, store_latency) = TransactionLatencyCounter(io.lsu.req.fire, io.lsu.resp.fire)
  // XSPerfHistogram("store_latency", store_latency, store_latency_sample, 0, 100, 10)
  // XSPerfAccumulate("store_req", io.lsu.req.fire)

  val perfEvents = Seq(
    ("sbuffer_req_valid ", PopCount(VecInit(io.in.req.map(_.valid)).asUInt)                                                                ),
    ("sbuffer_req_fire  ", PopCount(VecInit(io.in.req.map(_.fire)).asUInt)                                                               ),
    ("sbuffer_merge     ", PopCount(VecInit(io.in.req.zipWithIndex.map({case (in, i) => in.fire && canMerge(i)})).asUInt)                ),
    ("sbuffer_newline   ", PopCount(VecInit(io.in.req.zipWithIndex.map({case (in, i) => in.fire && !canMerge(i)})).asUInt)               ),
    ("dcache_req_valid  ", io.dcache.req.valid                                                                                         ),
    ("dcache_req_fire   ", io.dcache.req.fire                                                                                        ),
    ("sbuffer_idle      ", sbuffer_state === x_idle                                                                                    ),
    ("sbuffer_flush     ", sbuffer_state === x_drain_sbuffer                                                                           ),
    ("sbuffer_replace   ", sbuffer_state === x_replace                                                                                 ),
    ("mpipe_resp_valid  ", io.dcache.main_pipe_hit_resp.fire                                                                         ),
    //("refill_resp_valid ", io.dcache.refill_hit_resp.fire                                                                            ),
    ("replay_resp_valid ", io.dcache.replay_resp.fire                                                                                ),
    ("coh_timeout       ", cohHasTimeOut                                                                                               ),
    ("sbuffer_1_4_valid ", (perf_valid_entry_count < (StoreBufferSize.U/4.U))                                                          ),
    ("sbuffer_2_4_valid ", (perf_valid_entry_count > (StoreBufferSize.U/4.U)) & (perf_valid_entry_count <= (StoreBufferSize.U/2.U))    ),
    ("sbuffer_3_4_valid ", (perf_valid_entry_count > (StoreBufferSize.U/2.U)) & (perf_valid_entry_count <= (StoreBufferSize.U*3.U/4.U))),
    ("sbuffer_full_valid", (perf_valid_entry_count > (StoreBufferSize.U*3.U/4.U)))
  )
  generatePerfEvent()

}
