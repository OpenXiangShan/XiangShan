package xiangshan.mem.prefetch

import chisel3._
import chisel3.util._
import freechips.rocketchip.util._
import org.chipsalliance.cde.config.Parameters
import utility._
import xiangshan._
import xiangshan.backend.fu.PMPRespBundle
import xiangshan.cache.HasDCacheParameters
import xiangshan.cache.mmu._
import xiangshan.mem.{L1PrefetchReq, L1PrefetchSource}

case class StreamStrideParams() extends PrefetcherParams{
  override def name = "StreamStride"
  override def tlbPlace = TLBPlace.dtlb_ld
}

// only for region type of prefetch
trait HasL1PrefetchHelper extends HasCircularQueuePtrHelper with HasDCacheParameters {
  // region related
  val REGION_SIZE = 1024
  val PAGE_OFFSET = 12
  val BLOCK_OFFSET = log2Up(dcacheParameters.blockBytes)
  val BIT_VEC_WITDH = REGION_SIZE / dcacheParameters.blockBytes
  val REGION_BITS = log2Up(BIT_VEC_WITDH)
  val REGION_TAG_OFFSET = BLOCK_OFFSET + REGION_BITS
  val REGION_TAG_BITS = VAddrBits - BLOCK_OFFSET - REGION_BITS

  // hash related
  val VADDR_HASH_WIDTH = 5
  val BLK_ADDR_RAW_WIDTH = 10
  val HASH_TAG_WIDTH = VADDR_HASH_WIDTH + BLK_ADDR_RAW_WIDTH

  // capacity related
  val MLP_L1_SIZE = 16
  val MLP_L2_SIZE = 16
  val MLP_L3_SIZE = 16
  val MLP_DDR_SIZE = 16
  val MLP_L2_OFFSET = MLP_L1_SIZE
  val MLP_L3_OFFSET = MLP_L1_SIZE + MLP_L2_SIZE
  val MLP_DDR_OFFSET = MLP_L1_SIZE + MLP_L2_SIZE + MLP_L3_SIZE
  val MLP_SIZE = MLP_DDR_OFFSET + MLP_DDR_SIZE

  // vaddr: |       region tag        |  region bits  | block offset |
  def get_region_tag(vaddr: UInt) = {
    require(vaddr.getWidth == VAddrBits)
    vaddr(vaddr.getWidth - 1, REGION_TAG_OFFSET)
  }

  def get_region_bits(vaddr: UInt) = {
    require(vaddr.getWidth == VAddrBits)
    vaddr(REGION_TAG_OFFSET - 1, BLOCK_OFFSET)
  }

  def block_addr(x: UInt): UInt = {
    x(x.getWidth - 1, BLOCK_OFFSET)
  }

  def vaddr_hash(x: UInt): UInt = {
    val width = VADDR_HASH_WIDTH
    val low = x(width - 1, 0)
    val mid = x(2 * width - 1, width)
    val high = x(3 * width - 1, 2 * width)
    low ^ mid ^ high
  }

  def pc_hash_tag(x: UInt): UInt = {
    val low = x(BLK_ADDR_RAW_WIDTH - 1, 0)
    val high = x(BLK_ADDR_RAW_WIDTH - 1 + 3 * VADDR_HASH_WIDTH, BLK_ADDR_RAW_WIDTH)
    val high_hash = vaddr_hash(high)
    Cat(high_hash, low)
  }

  def block_hash_tag(x: UInt): UInt = {
    val blk_addr = block_addr(x)
    val low = blk_addr(BLK_ADDR_RAW_WIDTH - 1, 0)
    val high = blk_addr(BLK_ADDR_RAW_WIDTH - 1 + 3 * VADDR_HASH_WIDTH, BLK_ADDR_RAW_WIDTH)
    val high_hash = vaddr_hash(high)
    Cat(high_hash, low)
  }

  def region_hash_tag(region_tag: UInt): UInt = {
    val low = region_tag(BLK_ADDR_RAW_WIDTH - 1, 0)
    val high = region_tag(BLK_ADDR_RAW_WIDTH - 1 + 3 * VADDR_HASH_WIDTH, BLK_ADDR_RAW_WIDTH)
    val high_hash = vaddr_hash(high)
    Cat(high_hash, low)
  }

  def region_to_block_addr(region_tag: UInt, region_bits: UInt): UInt = {
    Cat(region_tag, region_bits)
  }

  def get_candidate_oh(x: UInt): UInt = {
    require(x.getWidth == PAddrBits)
    UIntToOH(x(REGION_BITS + BLOCK_OFFSET - 1, BLOCK_OFFSET))
  }

  def toBinary(n: Int): String = n match {
    case 0|1 => s"$n"
    case _   => s"${toBinary(n/2)}${n%2}"
  }
}

// get prefetch train reqs from pipelines
// filter by cache line address, send out train req up to 1 req/cycle
class TrainFilter(size: Int, name: String, hasLoadTrain: Boolean=true, hasStoreTrain: Boolean=false)(implicit p: Parameters) extends XSModule with HasL1PrefetchHelper {
  val io = IO(new Bundle() {
    // control
    val enable = Input(Bool()) // FIXME lyq: some doubts about the functionality of enable
    val flush = Input(Bool())
    // train input: from ldu, stu

    val ldTrainOpt = if (hasLoadTrain) {
      Some(Flipped(Vec(backendParams.LdExuCnt, ValidIO(new TrainReqBundle()))))
    } else None
    val stTrainOpt = if (hasStoreTrain) {
       Some(Flipped(Vec(backendParams.StaExuCnt, ValidIO(new TrainReqBundle()))))
    } else None
    // filter output
    val trainReq = DecoupledIO(new TrainReqBundle())
  })

  class Ptr(implicit p: Parameters) extends CircularQueuePtr[Ptr]( p => size ){}

  val entries = Reg(Vec(size, new TrainReqBundle))
  val valids = RegInit(VecInit(Seq.fill(size){ (false.B) }))

  // enq
  val enqLen = (if(hasLoadTrain) backendParams.LdExuCnt else 0) + (if(hasStoreTrain) backendParams.StaExuCnt else 0)
  require(size >= enqLen)

  val enqPtrExt = RegInit(VecInit((0 until enqLen).map(_.U.asTypeOf(new Ptr))))
  val deqPtrExt = RegInit(0.U.asTypeOf(new Ptr))
  val deqPtr = WireInit(deqPtrExt.value)

  val ldReorderOpt = io.ldTrainOpt.map { ldTrain =>
    HwSort(
      VecInit(ldTrain.map { case x => DataWithPtr(x.valid, x.bits, x.bits.robIdx) })
    )((a, b) => a.isBeforeSlot(b))
  }
  val stReorderOpt = io.stTrainOpt.map { stTrain =>
    HwSort(
      VecInit(stTrain.map { case x => DataWithPtr(x.valid, x.bits, x.bits.robIdx) })
    )((a, b) => a.isBeforeSlot(b))
  }
  val ldReorderBufferedOpt = ldReorderOpt.map(reorder => RegNext(reorder, 0.U.asTypeOf(reorder)))
  val stReorderBufferedOpt = stReorderOpt.map(reorder => RegNext(reorder, 0.U.asTypeOf(reorder)))
  val reqs = ldReorderBufferedOpt.map(_.map(_.bits)).getOrElse(Seq.empty) ++
    stReorderBufferedOpt.map(_.map(_.bits)).getOrElse(Seq.empty)
  val reqsValid = ldReorderBufferedOpt.map(_.map(_.valid)).getOrElse(Seq.empty) ++
    stReorderBufferedOpt.map(_.map(_.valid)).getOrElse(Seq.empty)

  val needAlloc = Wire(Vec(enqLen, Bool()))
  val canAlloc = Wire(Vec(enqLen, Bool()))

  for(i <- (0 until enqLen)) {
    val req = reqs(i)
    val reqValid = reqsValid(i)
    val index = PopCount(needAlloc.take(i))
    val allocPtr = enqPtrExt(index)
    val entry_match = Cat(entries.zip(valids).map {
      case(e, v) => v && block_hash_tag(e.vaddr) === block_hash_tag(req.vaddr)
    }).orR
    val prev_enq_match = if(i == 0) false.B else Cat(reqs.zip(reqsValid).take(i).map {
      case(pre, pre_v) => pre_v && block_hash_tag(pre.vaddr) === block_hash_tag(req.vaddr)
    }).orR

    needAlloc(i) := reqValid && !entry_match && !prev_enq_match
    canAlloc(i) := needAlloc(i) && allocPtr >= deqPtrExt && io.enable

    when(canAlloc(i)) {
      valids(allocPtr.value) := true.B
      entries(allocPtr.value) := req
    }
  }
  val allocNum = PopCount(canAlloc)

  enqPtrExt.foreach{case x => when(canAlloc.asUInt.orR) {x := x + allocNum} }

  // deq
  io.trainReq.valid := false.B
  io.trainReq.bits := DontCare
  valids.zip(entries).zipWithIndex.foreach {
    case((valid, entry), i) => {
      when(deqPtr === i.U) {
        io.trainReq.valid := valid && io.enable
        io.trainReq.bits := entry
      }
    }
  }

  when(io.trainReq.fire) {
    valids(deqPtr) := false.B
    deqPtrExt := deqPtrExt + 1.U
  }

  when(RegNext(io.flush)) {
    valids.foreach {case valid => valid := false.B}
    (0 until enqLen).map {case i => enqPtrExt(i) := i.U.asTypeOf(new Ptr)}
    deqPtrExt := 0.U.asTypeOf(new Ptr)
  }

  XSPerfAccumulate(s"${name}_train_filter_full", PopCount(valids) === size.U)
  XSPerfAccumulate(s"${name}_train_filter_half", PopCount(valids) >= (size / 2).U)
  XSPerfAccumulate(s"${name}_train_filter_empty", PopCount(valids) === 0.U)
  XSPerfAccumulate(s"${name}_train_filter_enq_valid", PopCount(reqsValid))
  XSPerfAccumulate(s"${name}_train_filter_enq_fire", allocNum)
  XSPerfAccumulate(s"${name}_train_filter_deq", io.trainReq.fire)
  val raw_enq_pattern = Cat(reqsValid)
  val filtered_enq_pattern = Cat(needAlloc)
  val actual_enq_pattern = Cat(canAlloc)
  for(i <- 0 until (1 << enqLen)) {
    XSPerfAccumulate(s"${name}_train_filter_raw_enq_pattern_${toBinary(i)}", raw_enq_pattern === i.U)
    XSPerfAccumulate(s"${name}_train_filter_filtered_enq_pattern_${toBinary(i)}", filtered_enq_pattern === i.U)
    XSPerfAccumulate(s"${name}_train_filter_actual_enq_pattern_${toBinary(i)}", actual_enq_pattern === i.U)
  }
}

class MLPReqFilterBundle(implicit p: Parameters) extends XSBundle with HasL1PrefetchHelper {
  val tag = UInt(HASH_TAG_WIDTH.W)
  val region = UInt(REGION_TAG_BITS.W)
  val bit_vec = UInt(BIT_VEC_WITDH.W)
  val sent_vec = UInt(BIT_VEC_WITDH.W)
  val is_vaddr = Bool()
  val source = new L1PrefetchSource()
  val debug_va_region = UInt(REGION_TAG_BITS.W)
  val confidence = UInt(1.W)
  val isDdr = Bool()

  def reset(index: Int) = {
    tag := region_hash_tag(index.U)
    region := index.U
    bit_vec := 0.U
    sent_vec := 0.U
    is_vaddr := false.B
    source.value := L1_HW_PREFETCH_NULL
    debug_va_region := 0.U
    confidence := 0.U
    isDdr := false.B
  }

  def tag_match(valid1: Bool, valid2: Bool, new_tag: UInt): Bool = {
    require(new_tag.getWidth == HASH_TAG_WIDTH)
    (tag === new_tag) && valid1 && valid2
  }

  def update(update_bit_vec: UInt) = {
    bit_vec := bit_vec | update_bit_vec
    assert(PopCount(update_bit_vec) >= 1.U, "valid bits in update vector should greater than one")
  }

  def can_send_pf(valid: Bool): Bool = {
    can_send_pf(valid, sent_vec)
  }

  def can_send_pf(valid: Bool, forward_sent_vec: UInt): Bool = {
    !is_vaddr && (bit_vec & ~forward_sent_vec).orR && valid
  }

  def may_be_replace(valid: Bool): Bool = {
    // either invalid or has sent out all reqs out
    !valid || RegNext(valid) && RegNext(PopCount(sent_vec) === BIT_VEC_WITDH.U)
  }

  def get_pf_paddr(forward_sent_vec: UInt): UInt = {
    require(PAddrBits <= VAddrBits)
    require((region.getWidth + REGION_BITS + BLOCK_OFFSET) == VAddrBits)

    val candidate = PriorityEncoder(bit_vec & ~forward_sent_vec).asTypeOf(UInt(REGION_BITS.W))
    Cat(region, candidate, 0.U(BLOCK_OFFSET.W))
  }

  def get_pf_vaddr(forward_sent_vec: UInt): UInt = {
    val candidate = PriorityEncoder(bit_vec & ~forward_sent_vec).asTypeOf(UInt(REGION_BITS.W))
    Cat(debug_va_region, candidate, 0.U(BLOCK_OFFSET.W))
  }

  def get_tlb_va(): UInt = {
    require((region.getWidth + REGION_TAG_OFFSET) == VAddrBits)
    Cat(region, 0.U(REGION_TAG_OFFSET.W))
  }

  def fromStreamPrefetchReqBundle(x : StreamPrefetchReqBundle): MLPReqFilterBundle = {

    val res = Wire(new MLPReqFilterBundle)
    res.tag := region_hash_tag(x.region)
    res.region := x.region
    res.bit_vec := x.bit_vec
    res.sent_vec := 0.U
    res.is_vaddr := true.B
    res.source := x.source
    res.debug_va_region := x.region
    res.confidence := x.confidence
    res.isDdr := x.isDdr

    res
  }

  def invalidate() = {
    // disable sending pf req
    sent_vec := ~(0.U(BIT_VEC_WITDH.W))
    // disable sending tlb req
    is_vaddr := false.B
  }
}

// there are 5 independent pipelines inside
// 1. prefetch enqueue
// 2. tlb request
// 3. actual l1 prefetch
// 4. actual l2 prefetch
// 5. actual l3 prefetch
class MutiLevelPrefetchFilter(implicit p: Parameters) extends XSModule with HasL1PrefetchHelper {
  val io = IO(new XSBundle {
    val enable = Input(Bool())
    val flush = Input(Bool())
    val l1_prefetch_req = Flipped(ValidIO(new StreamPrefetchReqBundle))
    val l2_prefetch_req = Flipped(ValidIO(new StreamPrefetchReqBundle))
    val l3_prefetch_req = Flipped(ValidIO(new StreamPrefetchReqBundle))
    val ddr_prefetch_req = Flipped(ValidIO(new StreamPrefetchReqBundle))
    val tlb_req = new TlbRequestIO(nRespDups = 2)
    val pmp_resp = Flipped(new PMPRespBundle())
    val l1_req = DecoupledIO(new L1PrefetchReq())
    val l2_pf_addr = DecoupledIO(new L2PrefetchReq())
    val l3_pf_addr = DecoupledIO(new L3PrefetchReq())
    val ddr_pf_addr = DecoupledIO(new L3PrefetchReq())
    val ddrPending = Output(Bool())
    val l2PfqBusy = Input(Bool())
  })

  val l1_array = Reg(Vec(MLP_L1_SIZE, new MLPReqFilterBundle))
  val l2_array = Reg(Vec(MLP_L2_SIZE, new MLPReqFilterBundle))
  val l3_array = Reg(Vec(MLP_L3_SIZE, new MLPReqFilterBundle))
  // DDR owns its request and sent state; only the translation port is shared.
  val ddr_array = Reg(Vec(MLP_DDR_SIZE, new MLPReqFilterBundle))
  val l1_valids = RegInit(VecInit(Seq.fill(MLP_L1_SIZE)(false.B)))
  val l2_valids = RegInit(VecInit(Seq.fill(MLP_L2_SIZE)(false.B)))
  val l3_valids = RegInit(VecInit(Seq.fill(MLP_L3_SIZE)(false.B)))
  val ddr_valids = RegInit(VecInit(Seq.fill(MLP_DDR_SIZE)(false.B)))

  def _invalid(e: MLPReqFilterBundle, v: Bool): Unit = {
    v := false.B
    e.invalidate()
  }

  private def updateFilterEntry(
      entry: MLPReqFilterBundle,
      valid: Bool,
      alloc: Bool,
      update: Bool,
      req: MLPReqFilterBundle
  ): Unit = {
    when(alloc) {
      valid := true.B
      entry := req
    }.elsewhen(update) {
      entry.update(update_bit_vec = req.bit_vec)
    }
  }

  private def connectTlbReq(req: DecoupledIO[TlbReq], entry: MLPReqFilterBundle, valid: Bool): Unit = {
    req.valid := valid
    req.bits.vaddr := entry.get_tlb_va()
    req.bits.cmd := TlbCmd.read
    req.bits.isPrefetch := true.B
    req.bits.size := 3.U
    req.bits.kill := false.B
    req.bits.no_translate := false.B
    req.bits.fullva := 0.U
    req.bits.checkfullva := false.B
    req.bits.memidx := DontCare
    req.bits.debug := DontCare
    req.bits.hlvx := DontCare
    req.bits.hyperinst := DontCare
    req.bits.pmp_addr := DontCare
    req.bits.frm_mabuf := DontCare
  }

  val l1_replacement = new ValidPseudoLRU(MLP_L1_SIZE)
  val l2_replacement = new ValidPseudoLRU(MLP_L2_SIZE)
  val l1_tlb_req_arb = Module(new TwoLevelRRArbiter(new TlbReq, MLP_L1_SIZE))
  val l2_tlb_req_arb = Module(new TwoLevelRRArbiter(new TlbReq, MLP_L2_SIZE))
  val l3_tlb_req_arb = Module(new TwoLevelRRArbiter(new TlbReq, MLP_L3_SIZE))
  val ddr_tlb_req_arb = Module(new TwoLevelRRArbiter(new TlbReq, MLP_DDR_SIZE))
  val l1_pf_req_arb = Module(new TwoLevelRRArbiter(new Bundle {
    val req = new L1PrefetchReq
    val debug_vaddr = UInt(VAddrBits.W)
  }, MLP_L1_SIZE))
  val l2_pf_req_arb = Module(new TwoLevelRRArbiter(new Bundle {
    val req = new L2PrefetchReq
    val debug_vaddr = UInt(VAddrBits.W)
  }, MLP_L2_SIZE))

  val l1_opt_replace_vec = VecInit(l1_array.zip(l1_valids).map{case (e, v) => e.may_be_replace(v)})
  val l2_opt_replace_vec = VecInit(l2_array.zip(l2_valids).map{case (e, v) => e.may_be_replace(v)})
  // if we have something to replace, then choose it, otherwise follow the plru manner
  val l1_real_replace_vec = Mux(Cat(l1_opt_replace_vec).orR, l1_opt_replace_vec, VecInit(Seq.fill(MLP_L1_SIZE)(true.B)))
  val l2_real_replace_vec = Mux(Cat(l2_opt_replace_vec).orR, l2_opt_replace_vec, VecInit(Seq.fill(MLP_L2_SIZE)(true.B)))

  // l1 pf req enq
  // s0: hash tag match
  val s0_l1_can_accept = Wire(Bool())
  val s0_l1_valid = io.l1_prefetch_req.valid && s0_l1_can_accept
  val s0_l1_region = io.l1_prefetch_req.bits.region
  val s0_l1_region_hash = region_hash_tag(s0_l1_region)
  val s0_l1_match_vec = l1_array.zip(l1_valids).map{ case (e, v) => e.tag_match(v, s0_l1_valid, s0_l1_region_hash)}
  val s0_l1_hit = VecInit(s0_l1_match_vec).asUInt.orR
  val s0_l1_index = Wire(UInt(log2Up(MLP_L1_SIZE).W))
  val s0_l1_prefetch_req = (new MLPReqFilterBundle).fromStreamPrefetchReqBundle(io.l1_prefetch_req.bits)

  s0_l1_index := Mux(s0_l1_hit, OHToUInt(VecInit(s0_l1_match_vec).asUInt), l1_replacement.way(l1_real_replace_vec.reverse)._2)

  when(s0_l1_valid) {
    l1_replacement.access(s0_l1_index)
  }

  assert(!s0_l1_valid || PopCount(VecInit(s0_l1_match_vec)) <= 1.U, "req region should match no more than 1 entry")

  XSPerfAccumulate("s0_l1_enq_fire", s0_l1_valid)
  XSPerfAccumulate("s0_l1_enq_valid", io.l1_prefetch_req.valid)
  XSPerfAccumulate("s0_l1_cannot_enq", io.l1_prefetch_req.valid && !s0_l1_can_accept)

  // s1: alloc or update
  val s1_l1_valid = RegNext(s0_l1_valid)
  val s1_l1_region = RegEnable(s0_l1_region, s0_l1_valid)
  val s1_l1_region_hash = RegEnable(s0_l1_region_hash, s0_l1_valid)
  val s1_l1_hit = RegEnable(s0_l1_hit, s0_l1_valid)
  val s1_l1_index = RegEnable(s0_l1_index, s0_l1_valid)
  val s1_l1_prefetch_req = RegEnable(s0_l1_prefetch_req, s0_l1_valid)
  val s1_l1_alloc = s1_l1_valid && !s1_l1_hit
  val s1_l1_update = s1_l1_valid && s1_l1_hit
  s0_l1_can_accept := !(s1_l1_valid && s1_l1_alloc && (s0_l1_region_hash === s1_l1_region_hash))

  updateFilterEntry(
    l1_array(s1_l1_index),
    l1_valids(s1_l1_index),
    s1_l1_alloc,
    s1_l1_update,
    s1_l1_prefetch_req
  )

  XSPerfAccumulate("s1_l1_enq_valid", s1_l1_valid)
  XSPerfAccumulate("s1_l1_enq_alloc", s1_l1_alloc)
  XSPerfAccumulate("s1_l1_enq_update", s1_l1_update)
  XSPerfAccumulate("l1_hash_conflict", s0_l1_valid && RegNext(s1_l1_valid) && (s0_l1_region =/= RegNext(s1_l1_region)) && (s0_l1_region_hash === RegNext(s1_l1_region_hash)))
  XSPerfAccumulate("s1_l1_enq_evict_useful_entry", s1_l1_alloc && l1_array(s1_l1_index).can_send_pf(l1_valids(s1_l1_index)))

  // l2 pf req enq
  // s0: hash tag match
  val s0_l2_input_valid = io.l2_prefetch_req.valid
  val s0_l2_can_accept = Wire(Bool())
  val s0_l2_valid = s0_l2_input_valid && s0_l2_can_accept
  val s0_l2_region = io.l2_prefetch_req.bits.region
  val s0_l2_region_hash = region_hash_tag(s0_l2_region)
  val s0_l2_match_vec = l2_array.zip(l2_valids).map{ case (e, v) => e.tag_match(v, s0_l2_valid, s0_l2_region_hash) }
  val s0_l2_hit = VecInit(s0_l2_match_vec).asUInt.orR
  val s0_l2_index = Wire(UInt(log2Up(MLP_L2_SIZE).W))
  val s0_l2_prefetch_req = (new MLPReqFilterBundle).fromStreamPrefetchReqBundle(io.l2_prefetch_req.bits)

  s0_l2_index := Mux(
    s0_l2_hit,
    OHToUInt(VecInit(s0_l2_match_vec).asUInt),
    l2_replacement.way(l2_real_replace_vec.reverse)._2
  )

  when(s0_l2_valid) {
    l2_replacement.access(s0_l2_index)
  }

  assert(!s0_l2_valid || PopCount(VecInit(s0_l2_match_vec)) <= 1.U, "req region should match no more than 1 entry")

  XSPerfAccumulate("s0_l2_enq_fire", s0_l2_valid)
  XSPerfAccumulate("s0_l2_enq_valid", s0_l2_input_valid)
  XSPerfAccumulate("s0_l2_cannot_enq", s0_l2_input_valid && !s0_l2_can_accept)

  // s1: alloc or update
  val s1_l2_valid = RegNext(s0_l2_valid)
  val s1_l2_region = RegEnable(s0_l2_region, s0_l2_valid)
  val s1_l2_region_hash = RegEnable(s0_l2_region_hash, s0_l2_valid)
  val s1_l2_hit = RegEnable(s0_l2_hit, s0_l2_valid)
  val s1_l2_index = RegEnable(s0_l2_index, s0_l2_valid)
  val s1_l2_prefetch_req = RegEnable(s0_l2_prefetch_req, s0_l2_valid)
  val s1_l2_alloc = s1_l2_valid && !s1_l2_hit
  val s1_l2_update = s1_l2_valid && s1_l2_hit
  s0_l2_can_accept := !(s1_l2_valid && s1_l2_alloc && (s0_l2_region_hash === s1_l2_region_hash))

  updateFilterEntry(
    l2_array(s1_l2_index),
    l2_valids(s1_l2_index),
    s1_l2_alloc,
    s1_l2_update,
    s1_l2_prefetch_req
  )

  XSPerfAccumulate("s1_l2_enq_valid", s1_l2_valid)
  XSPerfAccumulate("s1_l2_enq_alloc", s1_l2_alloc)
  XSPerfAccumulate("s1_l2_enq_update", s1_l2_update)
  val l2_hash_conflict =
    s0_l2_valid &&
      RegNext(s1_l2_valid) &&
      (s0_l2_region =/= RegNext(s1_l2_region)) &&
      (s0_l2_region_hash === RegNext(s1_l2_region_hash))
  XSPerfAccumulate("l2_hash_conflict", l2_hash_conflict)
  XSPerfAccumulate(
    "s1_l2_enq_evict_useful_entry",
    s1_l2_alloc && l2_array(s1_l2_index).can_send_pf(l2_valids(s1_l2_index))
  )

  private case class LowerFilterState(
      s0Valid: Bool,
      s0Hit: Bool,
      s0Index: UInt,
      s1Alloc: Bool,
      s1Index: UInt
  )

  private def enqueueLowerFilter(
      name: String,
      input: ValidIO[StreamPrefetchReqBundle],
      array: Vec[MLPReqFilterBundle],
      valids: Vec[Bool]
  ): LowerFilterState = {
    val replacement = new ValidPseudoLRU(array.length)
    val preferred = VecInit(array.zip(valids).map { case (e, v) => e.may_be_replace(v) })
    val replaceable = Mux(preferred.asUInt.orR, preferred, VecInit(Seq.fill(array.length)(true.B)))
    val canAccept = Wire(Bool())
    val valid = input.valid && canAccept
    val regionHash = region_hash_tag(input.bits.region)
    val matches = VecInit(array.zip(valids).map { case (e, v) => e.tag_match(v, valid, regionHash) })
    val hit = matches.asUInt.orR
    val index = Wire(UInt(log2Ceil(array.length).W))
    index := Mux(hit, OHToUInt(matches), replacement.way(replaceable.reverse)._2)
    val nextValid = RegNext(valid, false.B)
    val nextHit = RegEnable(hit, valid)
    val nextIndex = RegEnable(index, valid)
    val nextHash = RegEnable(regionHash, valid)
    val nextRegion = RegEnable(input.bits.region, valid)
    val nextReq = RegEnable((new MLPReqFilterBundle).fromStreamPrefetchReqBundle(input.bits), valid)
    val alloc = nextValid && !nextHit
    canAccept := !(alloc && regionHash === nextHash)
    when(valid) {
      replacement.access(index)
    }
    assert(!valid || PopCount(matches) <= 1.U, "Lower filter must match at most one entry")
    updateFilterEntry(array(nextIndex), valids(nextIndex), alloc, nextValid && nextHit, nextReq)
    XSPerfAccumulate(s"s0_${name}_enq_fire", valid)
    XSPerfAccumulate(s"s0_${name}_enq_valid", input.valid)
    XSPerfAccumulate(s"s0_${name}_cannot_enq", input.valid && !canAccept)
    XSPerfAccumulate(s"s1_${name}_enq_valid", nextValid)
    XSPerfAccumulate(s"s1_${name}_enq_alloc", alloc)
    XSPerfAccumulate(s"s1_${name}_enq_update", nextValid && nextHit)
    val hashConflict = valid && RegNext(nextValid, false.B) &&
      input.bits.region =/= RegNext(nextRegion) && regionHash === RegNext(nextHash)
    XSPerfAccumulate(s"${name}_hash_conflict", hashConflict)
    XSPerfAccumulate(
      s"s1_${name}_enq_evict_useful_entry",
      alloc && array(nextIndex).can_send_pf(valids(nextIndex))
    )
    LowerFilterState(valid, hit, index, alloc, nextIndex)
  }

  private val l3Filter = enqueueLowerFilter("l3", io.l3_prefetch_req, l3_array, l3_valids)
  private val ddrFilter = enqueueLowerFilter("ddr", io.ddr_prefetch_req, ddr_array, ddr_valids)
  private val ddrQueued = WireDefault(false.B)
  io.ddrPending := ddrQueued || io.ddr_prefetch_req.valid || RegNext(ddrFilter.s0Valid, false.B) ||
    ddr_array.zip(ddr_valids).map { case (entry, valid) =>
      valid && (entry.bit_vec & ~entry.sent_vec).orR
    }.reduce(_ || _)
  val s0_l3_region = io.l3_prefetch_req.bits.region
  val s0_l3_valid = l3Filter.s0Valid
  val s0_l3_hit = l3Filter.s0Hit
  val s0_l3_index = l3Filter.s0Index
  val s1_l3_alloc = l3Filter.s1Alloc
  val s1_l3_index = l3Filter.s1Index
  val s1_ddr_alloc = ddrFilter.s1Alloc
  val s1_ddr_index = ddrFilter.s1Index

  // stream pf debug db here
  // Hit:
  // now seens only pending = (region_bits & ~filter_bits) are the peeding request
  // if a PfGen comes, new added request can be new_req = PfGen.region_bits & ~(pending)
  // Alloc:
  // new_req = PfGen.region_bits
  val stream_pf_trace_debug_table = ChiselDB.createTable("StreamPFTrace" + p(XSCoreParamsKey).HartId.toString, new StreamPFTraceInEntry, basicDB = false)
  for (i <- 0 until BIT_VEC_WITDH) {
    // l1 enq log
    val hit_entry = l1_array(s0_l1_index)
    val new_req = Mux(
      s0_l1_hit,
      io.l1_prefetch_req.bits.bit_vec & ~(hit_entry.bit_vec),
      io.l1_prefetch_req.bits.bit_vec
    )
    val log_enable = s0_l1_valid && new_req(i) && isFromStream(io.l1_prefetch_req.bits.source.value)
    val log_data = Wire(new StreamPFTraceInEntry)

    log_data.TriggerPC := io.l1_prefetch_req.bits.trigger_pc
    log_data.TriggerVaddr := io.l1_prefetch_req.bits.trigger_va
    log_data.PFVaddr := Cat(s0_l1_region, i.U(REGION_BITS.W), 0.U(log2Up(dcacheParameters.blockBytes).W))

    stream_pf_trace_debug_table.log(
      data = log_data,
      en = log_enable,
      site = "StreamPFTrace",
      clock = clock,
      reset = reset
    )
  }
  for (i <- 0 until BIT_VEC_WITDH) {
    // l2 enq log
    val hit_entry = l2_array(s0_l2_index)
    val new_req = Mux(
      s0_l2_hit,
      io.l2_prefetch_req.bits.bit_vec & ~(hit_entry.bit_vec),
      io.l2_prefetch_req.bits.bit_vec
    )
    val log_enable = s0_l2_valid && new_req(i) && isFromStream(io.l2_prefetch_req.bits.source.value)
    val log_data = Wire(new StreamPFTraceInEntry)

    log_data.TriggerPC := io.l2_prefetch_req.bits.trigger_pc
    log_data.TriggerVaddr := io.l2_prefetch_req.bits.trigger_va
    log_data.PFVaddr := Cat(s0_l2_region, i.U(REGION_BITS.W), 0.U(log2Up(dcacheParameters.blockBytes).W))

    stream_pf_trace_debug_table.log(
      data = log_data,
      en = log_enable,
      site = "StreamPFTrace",
      clock = clock,
      reset = reset
    )
  }
  for (i <- 0 until BIT_VEC_WITDH) {
    // l3 enq log
    val hit_entry = l3_array(s0_l3_index)
    val new_req = Mux(
      s0_l3_hit,
      io.l3_prefetch_req.bits.bit_vec & ~(hit_entry.bit_vec),
      io.l3_prefetch_req.bits.bit_vec
    )
    val log_enable = s0_l3_valid && new_req(i) && isFromStream(io.l3_prefetch_req.bits.source.value)
    val log_data = Wire(new StreamPFTraceInEntry)

    log_data.TriggerPC := io.l3_prefetch_req.bits.trigger_pc
    log_data.TriggerVaddr := io.l3_prefetch_req.bits.trigger_va
    log_data.PFVaddr := Cat(s0_l3_region, i.U(REGION_BITS.W), 0.U(log2Up(dcacheParameters.blockBytes).W))

    stream_pf_trace_debug_table.log(
      data = log_data,
      en = log_enable,
      site = "StreamPFTrace",
      clock = clock,
      reset = reset
    )
  }

  // tlb req
  // s0: arb all tlb reqs
  val s0_tlb_fire_vec = VecInit(
    l1_tlb_req_arb.io.in.map(_.fire) ++ l2_tlb_req_arb.io.in.map(_.fire) ++
      l3_tlb_req_arb.io.in.map(_.fire) ++ ddr_tlb_req_arb.io.in.map(_.fire)
  )
  val s1_tlb_fire_vec = GatedValidRegNext(s0_tlb_fire_vec)
  val s2_tlb_fire_vec = GatedValidRegNext(s1_tlb_fire_vec)
  val s3_tlb_fire_vec = GatedValidRegNext(s2_tlb_fire_vec)
  val not_tlbing_vec = VecInit((0 until MLP_SIZE).map{case i =>
    !s1_tlb_fire_vec(i) && !s2_tlb_fire_vec(i) && !s3_tlb_fire_vec(i)
  })
  for(i <- 0 until MLP_L1_SIZE) {
    val l1_evict = s1_l1_alloc && (s1_l1_index === i.U)
    connectTlbReq(
      l1_tlb_req_arb.io.in(i),
      l1_array(i),
      l1_valids(i) && l1_array(i).is_vaddr && not_tlbing_vec(i) && !l1_evict
    )
  }
  for(i <- 0 until MLP_L2_SIZE) {
    val l2_evict = s1_l2_alloc && (s1_l2_index === i.U)
    val l2_need_tlb = l2_valids(i) && l2_array(i).is_vaddr
    connectTlbReq(
      l2_tlb_req_arb.io.in(i),
      l2_array(i),
      l2_need_tlb && not_tlbing_vec(i + MLP_L2_OFFSET) && !l2_evict
    )
  }
  for(i <- 0 until MLP_L3_SIZE) {
    val l3_evict = s1_l3_alloc && (s1_l3_index === i.U)
    val l3_need_tlb = l3_valids(i) && l3_array(i).is_vaddr
    connectTlbReq(
      l3_tlb_req_arb.io.in(i),
      l3_array(i),
      l3_need_tlb && not_tlbing_vec(i + MLP_L3_OFFSET) && !l3_evict
    )
  }
  for (i <- 0 until MLP_DDR_SIZE) {
    val evict = s1_ddr_alloc && s1_ddr_index === i.U
    connectTlbReq(
      ddr_tlb_req_arb.io.in(i),
      ddr_array(i),
      ddr_valids(i) && ddr_array(i).is_vaddr && not_tlbing_vec(i + MLP_DDR_OFFSET) && !evict
    )
  }
  val tlb_req_arb = Module(new RRArbiterInit(new TlbReq, 4))
  tlb_req_arb.io.in(0) <> l1_tlb_req_arb.io.out
  tlb_req_arb.io.in(1) <> l2_tlb_req_arb.io.out
  tlb_req_arb.io.in(2) <> l3_tlb_req_arb.io.out
  tlb_req_arb.io.in(3) <> ddr_tlb_req_arb.io.out
  assert(PopCount(s0_tlb_fire_vec) <= 1.U, "s0_tlb_fire_vec should be one-hot or empty")

  // s1: send out the req
  val s1_tlb_req_valid = GatedValidRegNext(tlb_req_arb.io.out.valid)
  val s1_tlb_req_bits = RegEnable(tlb_req_arb.io.out.bits, tlb_req_arb.io.out.valid)
  val s1_tlb_req_index = RegEnable(OHToUInt(s0_tlb_fire_vec.asUInt), tlb_req_arb.io.out.valid)
  val s1_l1_tlb_evict = s1_l1_alloc && (s1_l1_index === s1_tlb_req_index)
  val s1_l2_tlb_evict = s1_l2_alloc && ((s1_l2_index + MLP_L2_OFFSET.U) === s1_tlb_req_index)
  val s1_l3_tlb_evict = s1_l3_alloc && ((s1_l3_index + MLP_L3_OFFSET.U) === s1_tlb_req_index)
  val s1_ddr_tlb_evict = s1_ddr_alloc && ((s1_ddr_index + MLP_DDR_OFFSET.U) === s1_tlb_req_index)
  val s1_tlb_evict = s1_l1_tlb_evict || s1_l2_tlb_evict || s1_l3_tlb_evict || s1_ddr_tlb_evict
  io.tlb_req.req.valid := s1_tlb_req_valid && !s1_tlb_evict
  io.tlb_req.req.bits := s1_tlb_req_bits
  io.tlb_req.req_kill := false.B
  tlb_req_arb.io.out.ready := true.B

  XSPerfAccumulate("s1_tlb_req_sent", io.tlb_req.req.valid)
  XSPerfAccumulate("s1_tlb_req_evict", s1_tlb_req_valid && s1_tlb_evict)

  // s2: get response from tlb
  val s2_tlb_resp_valid = io.tlb_req.resp.valid
  val s2_tlb_resp = io.tlb_req.resp.bits
  val s2_tlb_update_index = RegEnable(s1_tlb_req_index, s1_tlb_req_valid)
  val s2_l1_tlb_evict = s1_l1_alloc && (s1_l1_index === s2_tlb_update_index)
  val s2_l2_tlb_evict = s1_l2_alloc && ((s1_l2_index + MLP_L2_OFFSET.U) === s2_tlb_update_index)
  val s2_l3_tlb_evict = s1_l3_alloc && ((s1_l3_index + MLP_L3_OFFSET.U) === s2_tlb_update_index)
  val s2_ddr_tlb_evict = s1_ddr_alloc && ((s1_ddr_index + MLP_DDR_OFFSET.U) === s2_tlb_update_index)
  val s2_tlb_evict = s2_l1_tlb_evict || s2_l2_tlb_evict || s2_l3_tlb_evict || s2_ddr_tlb_evict

  // s3: get pmp response form PMPChecker
  val s3_tlb_resp_valid = RegNext(s2_tlb_resp_valid)
  val s3_tlb_resp = RegEnable(s2_tlb_resp, s2_tlb_resp_valid)
  val s3_tlb_update_index = RegEnable(s2_tlb_update_index, s2_tlb_resp_valid)
  val s3_l1_tlb_evict = s1_l1_alloc && (s1_l1_index === s3_tlb_update_index)
  val s3_l2_tlb_evict = s1_l2_alloc && ((s1_l2_index + MLP_L2_OFFSET.U) === s3_tlb_update_index)
  val s3_l3_tlb_evict = s1_l3_alloc && ((s1_l3_index + MLP_L3_OFFSET.U) === s3_tlb_update_index)
  val s3_ddr_tlb_evict = s1_ddr_alloc && ((s1_ddr_index + MLP_DDR_OFFSET.U) === s3_tlb_update_index)
  val s3_alloc_evict = s3_l1_tlb_evict || s3_l2_tlb_evict || s3_l3_tlb_evict || s3_ddr_tlb_evict
  val s3_tlb_evict = RegNext(s2_tlb_evict) || s3_alloc_evict
  val s3_pmp_resp = io.pmp_resp
  val s3_update_valid = s3_tlb_resp_valid && !s3_tlb_evict && !s3_tlb_resp.miss
  val s3_drop = s3_update_valid && (
    // page/access fault
    s3_tlb_resp.excp.head.pf.ld || s3_tlb_resp.excp.head.gpf.ld || s3_tlb_resp.excp.head.af.ld ||
    // uncache
    s3_pmp_resp.mmio || Pbmt.isUncache(s3_tlb_resp.pbmt.head) ||
    // pmp access fault
    s3_pmp_resp.ld
  )
  val s3_paddr_region = Cat(
    0.U((VAddrBits - PAddrBits).W),
    s3_tlb_resp.paddr.head(s3_tlb_resp.paddr.head.getWidth - 1, REGION_TAG_OFFSET)
  )
  val s3_tlb_update_valid = s3_tlb_resp_valid && !s3_tlb_evict
  val s3_update_l1 = s3_tlb_update_index < MLP_L1_SIZE.U
  val s3_update_l2 = s3_tlb_update_index >= MLP_L2_OFFSET.U && s3_tlb_update_index < MLP_L3_OFFSET.U
  val s3_update_l3 = s3_tlb_update_index >= MLP_L3_OFFSET.U && s3_tlb_update_index < MLP_DDR_OFFSET.U
  val s3_update_ddr = s3_tlb_update_index >= MLP_DDR_OFFSET.U
  val s3_l1_update_index = s3_tlb_update_index(log2Ceil(MLP_L1_SIZE) - 1, 0)
  val s3_l2_update_index = (s3_tlb_update_index - MLP_L2_OFFSET.U)(log2Ceil(MLP_L2_SIZE) - 1, 0)
  val s3_l3_update_index = (s3_tlb_update_index - MLP_L3_OFFSET.U)(log2Ceil(MLP_L3_SIZE) - 1, 0)
  val s3_ddr_update_index = (s3_tlb_update_index - MLP_DDR_OFFSET.U)(log2Ceil(MLP_DDR_SIZE) - 1, 0)

  when(s3_tlb_update_valid && s3_update_l1) {
    l1_array(s3_l1_update_index).is_vaddr := s3_tlb_resp.miss

    when(!s3_tlb_resp.miss) {
      l1_array(s3_l1_update_index).region := s3_paddr_region
      when(s3_drop) {
        _invalid(l1_array(s3_l1_update_index), l1_valids(s3_l1_update_index))
      }
    }
  }
  when(s3_tlb_update_valid && s3_update_l2) {
    l2_array(s3_l2_update_index).is_vaddr := s3_tlb_resp.miss

    when(!s3_tlb_resp.miss) {
      l2_array(s3_l2_update_index).region := s3_paddr_region
      when(s3_drop) {
        _invalid(l2_array(s3_l2_update_index), l2_valids(s3_l2_update_index))
      }
    }
  }
  when(s3_tlb_update_valid && s3_update_l3) {
    l3_array(s3_l3_update_index).is_vaddr := s3_tlb_resp.miss

    when(!s3_tlb_resp.miss) {
      l3_array(s3_l3_update_index).region := s3_paddr_region
      when(s3_drop) {
        _invalid(l3_array(s3_l3_update_index), l3_valids(s3_l3_update_index))
      }
    }
  }
  when(s3_tlb_update_valid && s3_update_ddr) {
    ddr_array(s3_ddr_update_index).is_vaddr := s3_tlb_resp.miss
    when(!s3_tlb_resp.miss) {
      ddr_array(s3_ddr_update_index).region := s3_paddr_region
      when(s3_drop) {
        _invalid(ddr_array(s3_ddr_update_index), ddr_valids(s3_ddr_update_index))
      }
    }
  }
  io.tlb_req.resp.ready := true.B

  XSPerfAccumulate("s3_tlb_resp_valid", s3_tlb_resp_valid)
  XSPerfAccumulate("s3_tlb_resp_evict", s3_tlb_resp_valid && s3_tlb_evict)
  XSPerfAccumulate("s3_tlb_resp_alloc_evict", s3_tlb_resp_valid && s3_alloc_evict)
  XSPerfAccumulate("s3_tlb_resp_miss", s3_tlb_resp_valid && !s3_tlb_evict && s3_tlb_resp.miss)
  XSPerfAccumulate("s3_tlb_resp_updated", s3_update_valid)
  XSPerfAccumulate("s3_tlb_resp_page_fault", s3_update_valid && s3_tlb_resp.excp.head.pf.ld)
  XSPerfAccumulate("s3_tlb_resp_guestpage_fault", s3_update_valid && s3_tlb_resp.excp.head.gpf.ld)
  XSPerfAccumulate("s3_tlb_resp_access_fault", s3_update_valid && s3_tlb_resp.excp.head.af.ld)
  XSPerfAccumulate("s3_tlb_resp_pmp_access_fault", s3_update_valid && s3_pmp_resp.ld)
  XSPerfAccumulate("s3_tlb_resp_uncache", s3_update_valid && (Pbmt.isUncache(s3_tlb_resp.pbmt.head) || s3_pmp_resp.mmio))

  // l1 pf
  val s1_pf_valid = RegInit(false.B)
  val s1_l1_pf_chosen_oh = RegInit(0.U(MLP_L1_SIZE.W))
  val s1_l1_pf_candidate_oh = RegInit(0.U(BIT_VEC_WITDH.W))

  // s0: generate prefetch req paddr per entry, arb them
  val s0_pf_fire_vec = VecInit((0 until MLP_L1_SIZE).map{case i => l1_pf_req_arb.io.in(i).fire})
  val s1_pf_fire_vec = GatedValidRegNext(s0_pf_fire_vec)

  val s0_pf_fire = l1_pf_req_arb.io.out.fire
  val s0_pf_index = l1_pf_req_arb.io.chosen
  val s0_pf_candidate_oh = get_candidate_oh(l1_pf_req_arb.io.out.bits.req.paddr)

  for(i <- 0 until MLP_L1_SIZE) {
    val evict = s1_l1_alloc && (s1_l1_index === i.U)
    val issue_forward_sent_vec = Mux(s1_pf_valid && s1_l1_pf_chosen_oh(i), s1_l1_pf_candidate_oh, 0.U)
    val forward_sent_vec = l1_array(i).sent_vec | issue_forward_sent_vec
    l1_pf_req_arb.io.in(i).valid := l1_array(i).can_send_pf(l1_valids(i), forward_sent_vec) && !evict
    l1_pf_req_arb.io.in(i).bits.req.paddr := l1_array(i).get_pf_paddr(forward_sent_vec)
    l1_pf_req_arb.io.in(i).bits.req.vaddr := l1_array(i).get_pf_vaddr(forward_sent_vec)
    l1_pf_req_arb.io.in(i).bits.req.confidence := l1_array(i).confidence
    l1_pf_req_arb.io.in(i).bits.req.is_store := false.B
    l1_pf_req_arb.io.in(i).bits.req.pf_source := l1_array(i).source
    l1_pf_req_arb.io.in(i).bits.debug_vaddr := l1_array(i).get_pf_vaddr(forward_sent_vec)
  }


  assert(PopCount(s0_pf_fire_vec) <= 1.U, "s0_pf_fire_vec should be one-hot or empty")

  // s1: send out to dcache and update sent_vec
  val s1_pf_bits = RegEnable(l1_pf_req_arb.io.out.bits, l1_pf_req_arb.io.out.fire)
  val s1_pf_index = RegEnable(s0_pf_index, l1_pf_req_arb.io.out.fire)
  val s1_pf_can_go = io.l1_req.ready
  val s1_pf_fire = s1_pf_valid && s1_pf_can_go

  when(l1_pf_req_arb.io.out.fire) {
    s1_l1_pf_chosen_oh := l1_pf_req_arb.io.chosenOH
    s1_l1_pf_candidate_oh := s0_pf_candidate_oh
  }

  when(s1_pf_can_go) {
    s1_pf_valid := false.B
  }

  when(l1_pf_req_arb.io.out.fire) {
    s1_pf_valid := true.B
  }

  val in_pmem = PmemRanges.map(_.cover(s1_pf_bits.req.paddr)).reduce(_ || _)
  io.l1_req.valid := s1_pf_valid && in_pmem && io.enable
  io.l1_req.bits := s1_pf_bits.req
  assert(
    !io.l1_req.valid || io.l1_req.bits.paddr(PAGE_OFFSET - 1, 0) === io.l1_req.bits.vaddr(PAGE_OFFSET - 1, 0),
    "L1 prefetch request paddr/vaddr page offset mismatch"
  )

  l1_pf_req_arb.io.out.ready := s1_pf_can_go || !s1_pf_valid

  for (i <- 0 until MLP_L1_SIZE) {
    val evict = s1_l1_alloc && (s1_l1_index === i.U)
    when(s1_pf_fire && s1_l1_pf_chosen_oh(i) && !evict) {
      l1_array(i).sent_vec := l1_array(i).sent_vec | s1_l1_pf_candidate_oh
    }
  }

  XSPerfAccumulate("s1_pf_valid", s1_pf_valid)
  XSPerfAccumulate("s1_pf_block_by_pipe_unready", s1_pf_valid && !io.l1_req.ready)
  XSPerfAccumulate("s1_pf_fire", s1_pf_fire)

  // l2 pf
  val s1_l2_pf_valid = RegNext(l2_pf_req_arb.io.out.valid, false.B)
  val s1_l2_pf_fire = s1_l2_pf_valid && io.l2_pf_addr.ready
  val s1_l2_pf_chosen_oh = RegInit(0.U(MLP_L2_SIZE.W))
  val s1_l2_pf_candidate_oh = RegInit(0.U(BIT_VEC_WITDH.W))

  // s0: generate prefetch req paddr per entry, arb them, sent out
  l2_pf_req_arb.io.out.ready := io.l2_pf_addr.ready

  for(i <- 0 until MLP_L2_SIZE) {
    val evict = s1_l2_alloc && (s1_l2_index === i.U)
    val issue_forward_sent_vec = Mux(s1_l2_pf_valid && s1_l2_pf_chosen_oh(i), s1_l2_pf_candidate_oh, 0.U)
    val forward_sent_vec = l2_array(i).sent_vec | issue_forward_sent_vec
    l2_pf_req_arb.io.in(i).valid := l2_array(i).can_send_pf(l2_valids(i), forward_sent_vec) && !evict
    l2_pf_req_arb.io.in(i).bits.req.addr := l2_array(i).get_pf_paddr(forward_sent_vec)
    l2_pf_req_arb.io.in(i).bits.req.source := MuxLookup(l2_array(i).source.value, MemReqSource.Prefetch2L2Unknown.id.U)(Seq(
      L1_HW_PREFETCH_STRIDE -> MemReqSource.Prefetch2L2Stride.id.U,
      L1_HW_PREFETCH_STREAM -> MemReqSource.Prefetch2L2Stream.id.U
    ))
    l2_pf_req_arb.io.in(i).bits.debug_vaddr := l2_array(i).get_pf_vaddr(forward_sent_vec)
  }

  // s1: send out to l2 and update sent_vec
  when(l2_pf_req_arb.io.out.valid) {
    s1_l2_pf_chosen_oh := l2_pf_req_arb.io.chosenOH
    s1_l2_pf_candidate_oh := get_candidate_oh(l2_pf_req_arb.io.out.bits.req.addr)
  }
  io.l2_pf_addr.valid := s1_l2_pf_valid
  io.l2_pf_addr.bits := RegEnable(l2_pf_req_arb.io.out.bits.req, l2_pf_req_arb.io.out.valid)

  for (i <- 0 until MLP_L2_SIZE) {
    val evict = s1_l2_alloc && (s1_l2_index === i.U)
    val issue_sent_vec = Mux(s1_l2_pf_fire && s1_l2_pf_chosen_oh(i), s1_l2_pf_candidate_oh, 0.U)
    when(issue_sent_vec.orR && !evict) {
      l2_array(i).sent_vec := l2_array(i).sent_vec | issue_sent_vec
    }
  }

  val stream_out_debug_table = ChiselDB.createTable("StreamPFTraceOut" + p(XSCoreParamsKey).HartId.toString, new StreamPFTraceOutEntry, basicDB = false)
  val l1_debug_data = Wire(new StreamPFTraceOutEntry)
  val l2_debug_data = Wire(new StreamPFTraceOutEntry)
  l1_debug_data.PFVaddr := l1_pf_req_arb.io.out.bits.debug_vaddr
  l2_debug_data.PFVaddr := l2_pf_req_arb.io.out.bits.debug_vaddr

  stream_out_debug_table.log(
    data = l1_debug_data,
    en = l1_pf_req_arb.io.out.fire && isFromStream(l1_pf_req_arb.io.out.bits.req.pf_source.value),
    site = "StreamPFTraceOut",
    clock = clock,
    reset = reset
  )
  stream_out_debug_table.log(
    data = l2_debug_data,
    en = l2_pf_req_arb.io.out.fire && (l2_pf_req_arb.io.out.bits.req.source === MemReqSource.Prefetch2L2Stream.id.U),
    site = "StreamPFTraceOut",
    clock = clock,
    reset = reset
  )

  private def issueLowerFilter(
      name: String,
      isDdr: Boolean,
      array: Vec[MLPReqFilterBundle],
      valids: Vec[Bool],
      state: LowerFilterState,
      output: DecoupledIO[L3PrefetchReq]
  ): Unit = {
    val arb = Module(new TwoLevelRRArbiter(new L3PrefetchReq, array.length))
    val flushing = io.flush || RegNext(io.flush, false.B)
    val queue = withReset(reset.asBool || flushing) {
      Module(new Queue(new L3PrefetchReq, entries = 2))
    }
    if (isDdr) { ddrQueued := queue.io.count =/= 0.U }
    queue.io.enq <> arb.io.out
    output <> queue.io.deq
    output.valid := queue.io.deq.valid && !flushing
    queue.io.deq.ready := output.ready && !flushing
    for (i <- array.indices) {
      val evict = state.s1Alloc && state.s1Index === i.U
      arb.io.in(i).valid := array(i).can_send_pf(valids(i)) && !evict && !flushing
      arb.io.in(i).bits.addr := array(i).get_pf_paddr(array(i).sent_vec)
      arb.io.in(i).bits.isDdr := isDdr.B
      arb.io.in(i).bits.source := MuxLookup(array(i).source.value, MemReqSource.Prefetch2L3Unknown.id.U)(Seq(
        L1_HW_PREFETCH_STRIDE -> MemReqSource.Prefetch2L3Stride.id.U,
        L1_HW_PREFETCH_STREAM -> MemReqSource.Prefetch2L3Stream.id.U
      ))
      when(arb.io.in(i).fire) {
        array(i).sent_vec := array(i).sent_vec | get_candidate_oh(arb.io.in(i).bits.addr)
      }
    }
    XSPerfAccumulate(s"${name}_filter_output_fire", output.fire)
  }

  issueLowerFilter("l3", false, l3_array, l3_valids, l3Filter, io.l3_pf_addr)
  issueLowerFilter("ddr", true, ddr_array, ddr_valids, ddrFilter, io.ddr_pf_addr)

  // reset meta to avoid muti-hit problem
  for(i <- 0 until MLP_L1_SIZE) {
    when(RegNext(io.flush)) {
      l1_valids(i) := false.B
    }
  }
  for(i <- 0 until MLP_L2_SIZE) {
    when(RegNext(io.flush)) {
      l2_valids(i) := false.B
    }
  }
  for(i <- 0 until MLP_L3_SIZE) {
    when(RegNext(io.flush)) {
      l3_valids(i) := false.B
    }
  }

  for (i <- 0 until MLP_DDR_SIZE) {
    when(RegNext(io.flush)) {
      ddr_valids(i) := false.B
    }
  }

  XSPerfAccumulate("l2_prefetche_queue_busby", io.l2PfqBusy)
  XSPerfHistogram("filter_active", PopCount(VecInit(
    l1_array.zip(l1_valids).map{ case (e, v) => e.can_send_pf(v) } ++
    l2_array.zip(l2_valids).map{ case (e, v) => e.can_send_pf(v) } ++
    l3_array.zip(l3_valids).map{ case (e, v) => e.can_send_pf(v) } ++
    ddr_array.zip(ddr_valids).map{ case (e, v) => e.can_send_pf(v) }
    ).asUInt), true.B, 0, MLP_SIZE, 1)
  XSPerfHistogram(
    "l1_filter_active",
    PopCount(VecInit(l1_array.zip(l1_valids).map{ case (e, v) => e.can_send_pf(v)}).asUInt),
    true.B,
    0,
    MLP_L1_SIZE,
    1
  )
  XSPerfHistogram(
    "l2_filter_active",
    PopCount(VecInit(l2_array.zip(l2_valids).map{ case (e, v) => e.can_send_pf(v)}).asUInt),
    true.B,
    0,
    MLP_L2_SIZE,
    1
  )
  XSPerfHistogram(
    "l3_filter_active",
    PopCount(VecInit(l3_array.zip(l3_valids).map{ case (e, v) => e.can_send_pf(v)}).asUInt),
    true.B,
    0,
    MLP_L3_SIZE,
    1
  )
}

class L1Prefetcher(implicit p: Parameters) extends BasePrefecher with HasStreamPrefetchHelper with HasStridePrefetchHelper {
  val ddr_req = IO(DecoupledIO(new L2PrefetchReq()))
  val pf_ctrl = IO(Input(Vec(L1PrefetcherNum, new PrefetchControlBundle)))
  val stride_train = IO(Flipped(Vec(backendParams.LduCnt + backendParams.HyuCnt, ValidIO(new TrainReqBundle()))))
  val l2PfqBusy = IO(Input(Bool()))
  val strideEnable = IO(Input(Bool()))
  val strideFdbkDegree = IO(Input(UInt(DEGREE_WIDTH.W)))
  val streamEnable = IO(Input(Bool()))
  val streamFdbkDegree = IO(Input(UInt(DEGREE_WIDTH.W)))
  val snPrefetchBlocked = IO(Input(Bool()))
  val snPrefetchRetry = IO(Input(Bool()))
  val snPrefetchRetryEpoch = IO(Input(Bool()))
  val retryGenerated = IO(Output(Bool()))
  val retryPending = IO(Output(Bool()))

  val stride_train_filter = Module(new TrainFilter(STRIDE_FILTER_SIZE, "stride"))
  val stride_meta_array = Module(new StrideMetaArray)
  val stream_train_filter = Module(new TrainFilter(STREAM_FILTER_SIZE, "stream"))
  val stream_bit_vec_array = Module(new StreamBitVectorArray)
  val pf_queue_filter = Module(new MutiLevelPrefetchFilter)
  val streamDdrEnable = Constantin.createRecord(
    s"streamDdrPrefetchEnable${p(XSCoreParamsKey).HartId}", initValue = false
  )

  // for now, if the stream is disabled, train and prefetch process will continue, without sending out and reqs
  // Stream 0, Stride 1
  val stream_pf_ctrl = pf_ctrl(0)
  val stride_pf_ctrl = pf_ctrl(1)

  stream_train_filter.io.ldTrainOpt.get.zipWithIndex.foreach {
    case (ld_in, i) => {
      ld_in.valid := io.ld_in(i).valid && streamEnable
      ld_in.bits := io.ld_in(i).bits
    }
  }
  stream_train_filter.io.enable := streamEnable
  stream_train_filter.io.flush := stream_pf_ctrl.flush

  stride_train_filter.io.ldTrainOpt.get.zipWithIndex.foreach {
    case (ld_in, i) => {
      ld_in.valid := stride_train(i).valid && strideEnable
      ld_in.bits := stride_train(i).bits
    }
  }
  stride_train_filter.io.enable := strideEnable
  stride_train_filter.io.flush := stride_pf_ctrl.flush

  stream_bit_vec_array.io.enable := streamEnable
  stream_bit_vec_array.io.fdbkDegree := streamFdbkDegree
  stream_bit_vec_array.io.ddrEnable := io.enable && streamEnable && streamDdrEnable && stream_pf_ctrl.enable
  stream_bit_vec_array.io.snPrefetchBlocked := snPrefetchBlocked
  stream_bit_vec_array.io.snPrefetchRetry := snPrefetchRetry
  stream_bit_vec_array.io.snPrefetchRetryEpoch := snPrefetchRetryEpoch
  retryGenerated := stream_bit_vec_array.io.retryGenerated
  retryPending := stream_bit_vec_array.io.retryPending || pf_queue_filter.io.ddrPending
  stream_bit_vec_array.io.flush := stream_pf_ctrl.flush
  stream_bit_vec_array.io.dynamic_depth := stream_pf_ctrl.dynamic_depth
  stream_bit_vec_array.io.confidence := stream_pf_ctrl.confidence
  stream_bit_vec_array.io.train_req <> stream_train_filter.io.trainReq

  stride_meta_array.io.enable := strideEnable
  stride_meta_array.io.fdbkDegree := strideFdbkDegree
  stride_meta_array.io.flush := stride_pf_ctrl.flush
  stride_meta_array.io.dynamic_depth := 0.U
  stride_meta_array.io.confidence := stride_pf_ctrl.confidence
  stride_meta_array.io.train_req <> stride_train_filter.io.trainReq
  stride_meta_array.io.stream_lookup_req <> stream_bit_vec_array.io.stream_lookup_req
  stride_meta_array.io.stream_lookup_resp <> stream_bit_vec_array.io.stream_lookup_resp

  // stream has higher priority than stride
  val stream_pf_valid1 = stream_bit_vec_array.io.l1_prefetch_req.valid && stream_pf_ctrl.enable && streamEnable
  val stride_pf_valid1 = stride_meta_array.io.l1_prefetch_req.valid && stride_pf_ctrl.enable && strideEnable
  pf_queue_filter.io.l1_prefetch_req.valid := stream_pf_valid1 || stride_pf_valid1
  pf_queue_filter.io.l1_prefetch_req.bits := Mux(
    stream_pf_valid1,
    stream_bit_vec_array.io.l1_prefetch_req.bits,
    stride_meta_array.io.l1_prefetch_req.bits
  )

  val stream_pf_valid2 = stream_bit_vec_array.io.l2_prefetch_req.valid && stream_pf_ctrl.enable && streamEnable
  val stride_pf_valid2 = stride_meta_array.io.l2_prefetch_req.valid && stride_pf_ctrl.enable && strideEnable
  pf_queue_filter.io.l2_prefetch_req.valid := stream_pf_valid2 || stride_pf_valid2
  pf_queue_filter.io.l2_prefetch_req.bits := Mux(
    stream_pf_valid2,
    stream_bit_vec_array.io.l2_prefetch_req.bits,
    stride_meta_array.io.l2_prefetch_req.bits
  )
  val streamDdrPrefetchValid = stream_bit_vec_array.io.ddr_prefetch_req.valid &&
    stream_pf_ctrl.enable && streamEnable && streamDdrEnable
  val streamL3PrefetchValid =
    stream_bit_vec_array.io.l3_prefetch_req.valid && stream_pf_ctrl.enable && streamEnable
  pf_queue_filter.io.l3_prefetch_req.valid := streamL3PrefetchValid
  pf_queue_filter.io.l3_prefetch_req.bits := stream_bit_vec_array.io.l3_prefetch_req.bits
  pf_queue_filter.io.ddr_prefetch_req.valid := streamDdrPrefetchValid
  pf_queue_filter.io.ddr_prefetch_req.bits := stream_bit_vec_array.io.ddr_prefetch_req.bits
  XSPerfAccumulate("stream_ddr_filter_input", streamDdrPrefetchValid)

  io.l1_req.valid := pf_queue_filter.io.l1_req.valid && io.enable
  io.l1_req.bits := pf_queue_filter.io.l1_req.bits

  pf_queue_filter.io.l1_req.ready := io.l1_req.ready
  pf_queue_filter.io.tlb_req <> io.tlb_req
  pf_queue_filter.io.pmp_resp := io.pmp_resp
  pf_queue_filter.io.enable := io.enable

  pf_queue_filter.io.flush := pf_ctrl.map(_.flush).reduce(_ || _)
  pf_queue_filter.io.l2PfqBusy := l2PfqBusy

  val l2_in_pmem = PmemRanges.map(_.cover(pf_queue_filter.io.l2_pf_addr.bits.addr)).reduce(_ || _)
  io.l2_req.valid := pf_queue_filter.io.l2_pf_addr.valid && l2_in_pmem && io.enable
  io.l2_req.bits := pf_queue_filter.io.l2_pf_addr.bits
  pf_queue_filter.io.l2_pf_addr.ready := io.l2_req.ready

  val l3_in_pmem = PmemRanges.map(_.cover(pf_queue_filter.io.l3_pf_addr.bits.addr)).reduce(_ || _)
  val l3_can_send = pf_queue_filter.io.l3_pf_addr.valid && l3_in_pmem && io.enable
  io.l3_req.valid := l3_can_send
  io.l3_req.bits := pf_queue_filter.io.l3_pf_addr.bits
  pf_queue_filter.io.l3_pf_addr.ready := io.l3_req.ready

  val ddr_in_pmem = PmemRanges.map(_.cover(pf_queue_filter.io.ddr_pf_addr.bits.addr)).reduce(_ || _)
  val ddr_can_send = pf_queue_filter.io.ddr_pf_addr.valid && ddr_in_pmem && io.enable && streamDdrEnable
  ddr_req.valid := ddr_can_send
  ddr_req.bits.addr := pf_queue_filter.io.ddr_pf_addr.bits.addr
  ddr_req.bits.source := MemReqSource.Prefetch2L2Stream.id.U
  pf_queue_filter.io.ddr_pf_addr.ready := !streamDdrEnable || ddr_req.ready

  XSPerfAccumulate("stream_ddr_candidate", pf_queue_filter.io.ddr_pf_addr.valid && ddr_in_pmem && io.enable)
  XSPerfAccumulate("stream_ddr_enqueued", ddr_can_send && ddr_req.ready)
  XSPerfAccumulate("stream_ddr_sent", ddr_req.fire)
  XSPerfAccumulate("l1_pf_issue_fire", io.l1_req.fire)
  XSPerfAccumulate("l2_pf_issue_fire", io.l2_req.fire)
  XSPerfAccumulate("l3_pf_issue_fire", io.l3_req.fire)
}
