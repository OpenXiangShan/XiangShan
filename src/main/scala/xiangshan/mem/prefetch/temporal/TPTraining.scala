package xiangshan.mem.prefetch.temporal

import xiangshan.mem.prefetch.temporal.TPPolicy._
import chisel3._
import chisel3.util._
import xiangshan.mem.prefetch.PrefetchTableRead
import xiangshan.mem.prefetch.PrefetchSRAM
import utility.ReplacementPolicy

/** Synchronous set-associative training table with lowest-empty-way allocation and tree PLRU. */
private[prefetch] class TPTrainingTable[T <: Data, K <: Data](
  sets: Int,
  ways: Int,
  entry: T,
  key: K,
  matches: (T, K) => Bool
) extends Module {
  val io = IO(new Bundle {
    val read = Flipped(Decoupled(new Bundle {
      val set = UInt(log2Ceil(sets).W)
      val key = keyType
    }))
    val hit = Output(Bool())
    val selectedEntry = Output(entry.cloneType)
    val fetch = Input(Bool())
    val mayWrite = Input(Bool())
    val advance = Output(Bool())
    val resultValid = Output(Bool())
    val retire = Input(Bool())
    val touch = Input(Bool())
    val write = Flipped(Valid(entry.cloneType))
  })

  private def keyType: K = key.cloneType
  private val valid = RegInit(VecInit(Seq.fill(sets)(0.U(ways.W))))
  private val replace = ReplacementPolicy.fromString("setplru", ways, sets)
  private val mem = Module(new PrefetchSRAM(entry.cloneType, set = sets, way = ways))
  private val readPipe = Module(new PrefetchTableRead(log2Ceil(sets), Vec(ways, entry.cloneType)))
  readPipe.io.request.valid := io.read.valid
  readPipe.io.request.bits := io.read.bits.set
  io.read.ready := readPipe.io.request.ready
  readPipe.io.fetch := io.fetch
  readPipe.io.mayWrite := io.mayWrite
  readPipe.io.write := io.write.valid
  readPipe.io.result.ready := io.retire
  io.advance := readPipe.io.advance
  io.resultValid := readPipe.io.result.valid
  private val s0_key = RegEnable(io.read.bits.key, io.read.fire)
  private val readKey = RegEnable(s0_key, io.advance)
  private val addr = readPipe.io.resultSet
  private val row = readPipe.io.result.bits
  mem.io.r(readPipe.io.port.valid, readPipe.io.port.bits)
  readPipe.io.port.ready := mem.io.r.req.ready
  readPipe.io.raw := mem.io.r.resp.data
  private val hits = VecInit(row.zipWithIndex.map { case (value, way) => valid(addr)(way) && matches(value, readKey) })
  private val mask = ~valid(addr)
  private val victim = Mux(mask.orR, PriorityEncoder(mask), replace.way(addr))
  private val way = Mux(io.hit, OHToUInt(hits), victim)
  io.hit := hits.asUInt.orR
  io.selectedEntry := row(way)
  when(io.retire) { assert(io.resultValid) }
  when(io.touch || io.write.valid) { assert(io.retire) }
  when(io.touch) {
    replace.access(addr, way)
  }
  mem.io.w(io.write.valid, io.write.bits, addr, UIntToOH(way, ways))
  assert(!(mem.io.r.req.fire && mem.io.w.req.fire))
  when(io.write.valid) {
    assert(mem.io.w.req.ready)
    valid(addr) := valid(addr) | UIntToOH(way, ways)
  }
}

private[prefetch] class TPTrainingLoad(lineBits: Int, aliasBits: Int) extends Bundle {
  val pc = UInt(TPAddress.hashedPCBits.W)
  val target = new TPLine(lineBits, aliasBits)
  val roles = UInt(roleBits.W)
  val kind = UInt(kindBits.W)
  val bypassSampler = Bool()
}

/** Filter and Sampler of the production gem5 TP. Metadata lookup and Conf are handled separately. */
private[prefetch] class TPTraining(lineBits: Int, aliasBits: Int,
  samplerSets: Int, samplerWays: Int) extends Module {
  import TPAddress._

  private val filterIndexBits = log2Ceil(filterSets)
  private val baseIndexBits = log2Ceil(samplerSets)

  val io = IO(new Bundle {
    val load = Flipped(Decoupled(new TPTrainingLoad(lineBits, aliasBits)))
    val pair = Decoupled(new TPPair(lineBits, aliasBits))
    val filterMiss = Valid(UInt(hashedPCBits.W))
    val samplerDiscard = Valid(UInt(hashedPCBits.W))
    val bypass = Output(Bool())
    val unchanged = Output(Bool())
  })

  private class FilterKey extends Bundle {
    val tagPC = UInt((hashedPCBits - filterIndexBits).W)
  }
  private class FilterEntry extends Bundle {
    val key = new FilterKey
    val last = new TPLine(lineBits, aliasBits)
    val count = UInt(countBits.W)
    val epoch = UInt(epochBits.W)
    val roles = UInt(roleBits.W)
  }
  private class SamplerKey extends Bundle {
    val baseTag = UInt((lineBits - baseIndexBits).W)
  }
  private class SamplerEntry extends Bundle {
    val key = new SamplerKey
    val pc = UInt(hashedPCBits.W)
    val target = new TPLine(lineBits, aliasBits)
    val stability = UInt(stabilityBits.W)
    val roles = UInt(roleBits.W)
  }

  private val filter = Module(new TPTrainingTable(
    filterSets, filterWays, new FilterEntry, new FilterKey, (entry: FilterEntry, key: FilterKey) =>
      entry.key.tagPC === key.tagPC
  ))
  private val sampler = Module(new TPTrainingTable(
    samplerSets, samplerWays, new SamplerEntry, new SamplerKey, (entry: SamplerEntry, key: SamplerKey) =>
      entry.key.baseTag === key.baseTag
  ))

  private val s1_valid = filter.io.resultValid
  private val s0_load = RegEnable(io.load.bits, io.load.fire)
  private val s1_load = RegEnable(s0_load, filter.io.advance)
  private val accepted = RegInit(0.U(sampleCountBits.W))
  private val nextAccepted = accepted + 1.U
  private val s0_epoch = RegEnable(nextAccepted(sampleCountBits - 1, epochIntervalBits), io.load.fire)
  private val s1_epoch = RegEnable(s0_epoch, filter.io.advance)
  when(io.load.fire) { accepted := nextAccepted }

  private val s2_valid = sampler.io.resultValid
  private val s3_nextValid = Wire(Bool())
  private val s3_valid = RegNext(s3_nextValid, false.B)
  private val s3_ready = !s3_valid || io.pair.ready
  private val s2_emit = Wire(Bool())
  private val s2_retire = s2_valid && (!s2_emit || s3_ready)

  private val s1_old = filter.io.selectedEntry
  private val s1_count = Mux(s1_old.epoch === s1_epoch, s1_old.count, s1_old.count >> 1)
  private val s1_roles = Mux(filter.io.hit, s1_old.roles | s1_load.roles, s1_load.roles)
  private val s1_sample = filter.io.hit && !s1_load.bypassSampler
  private val s1_retire = s1_valid && (!filter.io.hit || sampler.io.read.ready)
  private val s1_forward = s1_retire && filter.io.hit
  filter.io.read.valid := io.load.valid
  filter.io.fetch := true.B
  filter.io.mayWrite := true.B
  io.load.ready := filter.io.read.ready
  filter.io.read.bits.set := placementPC(io.load.bits.pc)(filterIndexBits - 1, 0)
  filter.io.read.bits.key.tagPC := io.load.bits.pc(hashedPCBits - 1, filterIndexBits)
  filter.io.retire := s1_retire
  filter.io.touch := s1_retire
  filter.io.write.valid := s1_retire
  filter.io.write.bits.key.tagPC := s1_load.pc(hashedPCBits - 1, filterIndexBits)
  filter.io.write.bits.last := s1_load.target
  filter.io.write.bits.count := Mux(filter.io.hit, s1_count + !s1_count.andR, 0.U)
  filter.io.write.bits.epoch := s1_epoch
  filter.io.write.bits.roles := s1_roles

  private val s1_pair = Wire(chiselTypeOf(io.pair.bits))
  s1_pair.pc := s1_load.pc
  s1_pair.roles := s1_roles
  s1_pair.kind := s1_load.kind
  s1_pair.base := s1_old.last
  s1_pair.target := s1_load.target
  sampler.io.read.valid := s1_valid && filter.io.hit
  sampler.io.fetch := s1_sample
  sampler.io.mayWrite := s1_sample
  sampler.io.read.bits.set := s1_old.last.line(baseIndexBits - 1, 0)
  sampler.io.read.bits.key.baseTag := s1_old.last.line(lineBits - 1, baseIndexBits)
  io.bypass := s1_forward && !s1_sample

  // Bypass and normal samples traverse the same retire stage to preserve order.
  private val samplePair = RegEnable(s1_pair, s1_forward)
  private val sampleCount = RegEnable(s1_count, s1_forward)
  private val sampleRead = RegEnable(s1_sample, s1_forward)
  private val s2_pair = RegEnable(samplePair, sampler.io.advance)
  private val s2_count = RegEnable(sampleCount, sampler.io.advance)
  private val s2_sample = RegEnable(sampleRead, sampler.io.advance)
  private val s2_old = sampler.io.selectedEntry
  private val sameTarget = s2_old.target.line === s2_pair.target.line
  private val matchingPair = sampler.io.hit && sameTarget && s2_old.pc === s2_pair.pc
  private val record = (sampler.io.hit && (matchingPair || s2_old.stability.orR)) || s2_count >= recordThreshold.U
  private val stable = s2_old.stability.andR && matchingPair && s2_old.roles === s2_pair.roles &&
    s2_old.target.alias === s2_pair.target.alias
  s2_emit := !s2_sample || record
  io.filterMiss.valid := s1_retire && !filter.io.hit
  io.filterMiss.bits := s1_load.pc
  io.samplerDiscard.valid := s2_retire && !s2_emit
  io.samplerDiscard.bits := s2_pair.pc
  io.unchanged := s2_retire && s2_sample && stable
  sampler.io.retire := s2_retire
  sampler.io.touch := s2_retire && s2_sample
  sampler.io.write.valid := sampler.io.touch && (!sampler.io.hit || record) && !stable
  sampler.io.write.bits.key.baseTag := s2_pair.base.line(lineBits - 1, baseIndexBits)
  sampler.io.write.bits.pc := s2_pair.pc
  sampler.io.write.bits.target := s2_pair.target
  sampler.io.write.bits.roles := s2_pair.roles
  sampler.io.write.bits.stability := Mux(sampler.io.hit,
    Mux(matchingPair, s2_old.stability + !s2_old.stability.andR,
      s2_old.stability - (!sameTarget && s2_old.stability.orR)), 0.U)

  private val s2_forward = s2_retire && s2_emit
  s3_nextValid := s2_forward || (s3_valid && !io.pair.ready)
  io.pair.valid := s3_valid
  io.pair.bits := RegEnable(s2_pair, s2_forward)
}
