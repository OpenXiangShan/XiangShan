package xiangshan.mem.prefetch

import xiangshan.mem.prefetch.LLDPPolicy._
import chisel3._
import chisel3.util._

private[prefetch] class LLDPAddressKey(inputPCBits: Int, paddrBits: Int) extends Bundle {
  val producer = UInt(inputPCBits.W)
  val consumer = UInt(inputPCBits.W)
  val producerAddress = UInt(paddrBits.W)
  val ruleGeneration = UInt(ownerGenerationBits.W)
}

private[xiangshan] class LLDPAddressRef(indexBits: Int = defaultAddressIndexBits) extends Bundle {
  val index = UInt(indexBits.W)
  val generation = UInt(ownerGenerationBits.W)
}

private[xiangshan] object LLDPAddressOutcome extends ChiselEnum {
  val Useful, Merged, Late, Unused, Dropped = Value
}

private[xiangshan] class LLDPAddressFeedback(indexBits: Int = defaultAddressIndexBits) extends Bundle {
  val ref = new LLDPAddressRef(indexBits)
  val outcome = LLDPAddressOutcome()
}

private[prefetch] class LLDPAddressTarget(paddrBits: Int, aliasBits: Int) extends Bundle {
  val paddr = UInt(paddrBits.W)
  val alias = UInt(aliasBits.W)
}

private[prefetch] class LLDPAddressSample(inputPCBits: Int, paddrBits: Int, aliasBits: Int)
    extends Bundle {
  val key = new LLDPAddressKey(inputPCBits, paddrBits)
  val target = new LLDPAddressTarget(paddrBits, aliasBits)
}

/** Byte-address Sampler and MetaTable from the v3.4.2 LLDP. */
private[prefetch] class LLDPAddressPredictor(
  inputPCBits: Int,
  paddrBits: Int,
  aliasBits: Int,
  sets: Int = defaultAddressSets
) extends Module {
  require(sets >= 2 && isPow2(sets) && sets <= (1 << scanIntervalBits))

  private val indexBits = log2Ceil(sets)
  private def keyType = new LLDPAddressKey(inputPCBits, paddrBits)
  private def sampleType = new LLDPAddressSample(inputPCBits, paddrBits, aliasBits)

  val io = IO(new Bundle {
    val train = Flipped(Decoupled(sampleType))
    val lookup = Flipped(Decoupled(keyType))
    val candidate = Valid(new Bundle {
      val target = new LLDPAddressTarget(paddrBits, aliasBits)
      val ref = new LLDPAddressRef(indexBits)
    })
    val admit = Input(Bool())
    val feedback = Flipped(Decoupled(new LLDPAddressFeedback(indexBits)))
    val clearOwners = Input(Bool())
    val observe = Input(UInt(4.W))
    val promoted = Output(Bool())
    val blocked = Output(Bool())
    val staleFeedback = Output(Bool())
  })

  private class SamplerEntry extends Bundle {
    val sample = sampleType
    val stable = UInt(confidenceBits.W)
    val sincePromotion = UInt(confidenceBits.W)
    val rrpv = UInt(samplePriorityBits.W)
  }
  private class MetaEntry extends Bundle {
    val sample = sampleType
    val generation = UInt(ownerGenerationBits.W)
    val train = UInt(confidenceBits.W)
    val quality = UInt(confidenceBits.W)
    val tokens = UInt(tokenBits.W)
    val deadline = UInt(batchBits.W)
  }

  private val sampleValid = RegInit(VecInit.fill(sets)(0.U(2.W)))
  private val busy = RegInit(VecInit.fill(sets)(false.B))
  private val metaValid = RegInit(VecInit.fill(sets)(false.B))
  private val sampler = Module(new PrefetchSRAM(new SamplerEntry, set = sets, way = 2))
  private val meta = Module(new PrefetchSRAM(new MetaEntry, set = sets))
  private val generation = RegInit(0.U(ownerGenerationBits.W))
  private val epoch = RegInit(0.U(scanEpochBits.W))
  private val nextEpoch = epoch + io.observe
  private val nextBatch = nextEpoch(scanEpochBits - 1, scanIntervalBits)
  private val scanPending = RegInit(false.B)
  private val scanIndex = RegInit(0.U(indexBits.W))
  private val scanBatch = Reg(UInt(batchBits.W))
  private val ageDeadline = epoch(scanEpochBits - 1, scanIntervalBits) + epoch(scanIntervalBits - 1, 0).orR + ageBatches.U
  epoch := nextEpoch
  when(nextBatch =/= epoch(scanEpochBits - 1, scanIntervalBits)) {
    scanPending := true.B
    scanIndex := 0.U
    scanBatch := nextBatch
  }

  private def index(address: UInt): UInt = (address ^ (address >> 6))(indexBits - 1, 0)
  private def metaIndex(key: LLDPAddressKey): UInt = index(key.producerAddress ^ key.producer ^ key.consumer)

  private def sameKey(a: LLDPAddressKey, b: LLDPAddressKey): Bool =
    a.producer === b.producer && a.consumer === b.consumer &&
      a.producerAddress === b.producerAddress

  private def increase(value: UInt): UInt = value + !value.andR
  private def add(value: UInt, amount: UInt): UInt = {
    val sum = value +& amount
    Mux(sum(value.getWidth), Fill(value.getWidth, true.B), sum(value.getWidth - 1, 0))
  }
  private def sub(value: UInt, amount: UInt): UInt = Mux(value > amount, value - amount, 0.U)

  private object MetaOp extends ChiselEnum {
    val Lookup, Feedback, Promote, Age = Value
  }
  private val promotions = Module(new Queue(sampleType, eventQueueDepth))
  private val samplePipe = Module(new PrefetchTableRead(indexBits, Vec(2, new SamplerEntry)))
  private val s1_valid = samplePipe.io.result.valid
  private val s0_train = RegEnable(io.train.bits, io.train.fire)
  private val train = RegEnable(s0_train, samplePipe.io.advance)
  private val sampleSet = samplePipe.io.resultSet
  private val s1_retire = Wire(Bool())
  samplePipe.io.request.valid := io.train.valid
  samplePipe.io.request.bits := index(io.train.bits.key.producerAddress)
  io.train.ready := samplePipe.io.request.ready
  samplePipe.io.fetch := true.B
  samplePipe.io.mayWrite := true.B
  samplePipe.io.write := s1_retire
  samplePipe.io.result.ready := s1_retire
  sampler.io.r(samplePipe.io.port.valid, samplePipe.io.port.bits)
  samplePipe.io.port.ready := sampler.io.r.req.ready
  samplePipe.io.raw := sampler.io.r.resp.data

  // Sampler updates and Meta operations can run concurrently. All four
  // Meta clients take turns on the read port, including the aging scan.
  private val arb = Module(new RRArbiter(new Bundle {
    val op = MetaOp()
    val set = UInt(indexBits.W)
  }, 4))
  private def client(i: Int, valid: Bool, op: MetaOp.Type, set: UInt): Bool = {
    arb.io.in(i).valid := valid
    arb.io.in(i).bits.op := op
    arb.io.in(i).bits.set := set
    arb.io.in(i).ready
  }
  io.lookup.ready := client(0, io.lookup.valid, MetaOp.Lookup, metaIndex(io.lookup.bits))
  io.feedback.ready := client(1, io.feedback.valid, MetaOp.Feedback, io.feedback.bits.ref.index)
  promotions.io.deq.ready := client(2, promotions.io.deq.valid, MetaOp.Promote, metaIndex(promotions.io.deq.bits.key))
  private val scanReady = client(3, scanPending, MetaOp.Age, scanIndex)
  private val metaPipe = Module(new PrefetchTableRead(indexBits, new MetaEntry))
  metaPipe.io.request.valid := arb.io.out.valid
  metaPipe.io.request.bits := arb.io.out.bits.set
  arb.io.out.ready := metaPipe.io.request.ready
  metaPipe.io.fetch := true.B
  metaPipe.io.mayWrite := true.B
  metaPipe.io.result.ready := true.B
  private val s2_valid = metaPipe.io.result.valid
  private val metaSet = metaPipe.io.resultSet
  private val s1_op = RegEnable(arb.io.out.bits.op, arb.io.out.fire)
  private val s2_op = RegEnable(s1_op, metaPipe.io.advance)
  private val s1_lookup = RegEnable(io.lookup.bits, io.lookup.fire)
  private val lookup = RegEnable(s1_lookup, metaPipe.io.advance)
  private val s1_feedback = RegEnable(io.feedback.bits, io.feedback.fire)
  private val feedback = RegEnable(s1_feedback, metaPipe.io.advance)
  private val s1_promote = RegEnable(promotions.io.deq.bits, promotions.io.deq.fire)
  private val promoteSample = RegEnable(s1_promote, metaPipe.io.advance)
  private val s1_batch = RegEnable(scanBatch, scanReady && scanPending)
  private val s2_batch = RegEnable(s1_batch, metaPipe.io.advance)
  when(scanReady && scanPending && nextBatch === epoch(scanEpochBits - 1, scanIntervalBits)) {
    scanPending := !scanIndex.andR
    scanIndex := scanIndex + 1.U
  }

  private val updatedSamples = Wire(Vec(2, new SamplerEntry))
  private val sampleRow = samplePipe.io.result.bits
  private val sampleWays = sampleValid(sampleSet)
  private val hits = VecInit(sampleRow.zipWithIndex.map { case (entry, way) =>
    sampleWays(way) && sameKey(entry.sample.key, train.key)
  }).asUInt
  private val victim = Mux(!sampleWays.andR, Mux(sampleWays(0), 1.U, 0.U),
    (sampleRow(1).rrpv >= sampleRow(0).rrpv).asUInt)
  private val way = Mux(hits.orR, OHToUInt(hits), victim)
  private val oldSample = sampleRow(way)
  private val rebind = oldSample.sample.key.ruleGeneration =/= train.key.ruleGeneration
  private val sameTarget = oldSample.sample.target.paddr === train.target.paddr
  private val mismatch = oldSample.stable - oldSample.stable.orR
  private val confirmed = increase(oldSample.stable)
  private val promoteNow = hits.orR && !rebind && sameTarget &&
    (confirmed === promotionThreshold.U || (confirmed > promotionThreshold.U && oldSample.sincePromotion.andR))

  private val updatedSample = Wire(new SamplerEntry)
  updatedSample.sample := train
  updatedSample.stable := 1.U
  updatedSample.rrpv := oldestSample.U
  updatedSample.sincePromotion := 0.U
  when(hits.orR && rebind) {
    updatedSample.rrpv := insertedSample.U
  }
  when(hits.orR && !rebind) {
    updatedSample.stable := Mux(sameTarget, confirmed, Mux(mismatch.orR, mismatch, 1.U))
    updatedSample.rrpv := Mux(sameTarget, 0.U, oldestSample.U)
    updatedSample.sincePromotion := Mux(promoteNow, 0.U, oldSample.sincePromotion + sameTarget)
    when(!sameTarget && mismatch.orR) {
      updatedSample.sample.target := oldSample.sample.target
    }
  }
  private val age = !hits.orR && sampleWays.andR
  private val ageDelta = oldestSample.U - oldSample.rrpv
  for (i <- updatedSamples.indices) {
    val previousSample = WireInit(sampleRow(i))
    when(age) {
      previousSample.rrpv := sampleRow(i).rrpv + ageDelta
    }
    updatedSamples(i) := Mux(way === i.U, updatedSample, previousSample)
  }

  private val metaWrite = WireDefault(false.B)
  private val nextMeta = Wire(new MetaEntry)
  meta.io.r(metaPipe.io.port.valid, metaPipe.io.port.bits)
  metaPipe.io.port.ready := meta.io.r.req.ready
  metaPipe.io.raw := meta.io.r.resp.data.head
  metaPipe.io.write := metaWrite
  private val oldMeta = metaPipe.io.result.bits
  meta.io.w(metaWrite, nextMeta, metaSet, 1.U(1.W))
  assert(!(meta.io.r.req.fire && meta.io.w.req.fire))
  when(metaWrite) { assert(meta.io.w.req.ready) }
  nextMeta := oldMeta
  private val lookupHit = metaValid(metaSet) && sameKey(oldMeta.sample.key, lookup) &&
    oldMeta.sample.key.ruleGeneration === lookup.ruleGeneration
  private val eligible = oldMeta.train >= trainThreshold.U && oldMeta.quality >= qualityThreshold.U && oldMeta.tokens.orR && !busy(metaSet)
  io.candidate.valid := s2_valid && s2_op === MetaOp.Lookup && lookupHit && eligible
  io.candidate.bits.target := oldMeta.sample.target
  io.candidate.bits.ref.index := metaSet
  io.candidate.bits.ref.generation := generation + 1.U
  io.blocked := s2_valid && s2_op === MetaOp.Lookup && lookupHit && !eligible
  io.promoted := s2_valid && s2_op === MetaOp.Promote
  private val ownerMatches = !io.clearOwners && metaValid(metaSet) && busy(metaSet) && oldMeta.generation === feedback.ref.generation
  io.staleFeedback := s2_valid && s2_op === MetaOp.Feedback && !ownerMatches

  s1_retire := s1_valid && (!promoteNow || promotions.io.enq.ready)
  promotions.io.enq.valid := s1_valid && promoteNow
  promotions.io.enq.bits := train
  sampler.io.w(s1_retire, updatedSamples, sampleSet, 3.U(2.W))
  assert(!(sampler.io.r.req.fire && sampler.io.w.req.fire))
  when(s1_retire) {
    assert(sampler.io.w.req.ready)
    sampleValid(sampleSet) := sampleWays | UIntToOH(way, 2)
  }
  when(s2_valid) {
    switch(s2_op) {
      is(MetaOp.Promote) {
        metaWrite := true.B
        when(metaValid(metaSet) && sameKey(oldMeta.sample.key, promoteSample.key) &&
          oldMeta.sample.key.ruleGeneration === promoteSample.key.ruleGeneration) {
          when(oldMeta.sample.target.paddr === promoteSample.target.paddr) {
            nextMeta.sample.target.alias := promoteSample.target.alias
            nextMeta.train := increase(oldMeta.train)
            nextMeta.deadline := ageDeadline
          }.otherwise {
            nextMeta.train := sub(oldMeta.train, trainPenalty.U)
            nextMeta.tokens := 0.U
          }
        }.otherwise {
          generation := generation + 1.U
          nextMeta.sample := promoteSample
          nextMeta.generation := generation + 1.U
          nextMeta.train := trainThreshold.U
          nextMeta.quality := initialQuality.U
          nextMeta.tokens := initialTokens.U
          busy(metaSet) := false.B
          nextMeta.deadline := ageDeadline
          metaValid(metaSet) := true.B
        }
      }
      is(MetaOp.Lookup) {
        when(io.candidate.valid && io.admit) {
          generation := generation + 1.U
          metaWrite := true.B
          nextMeta.generation := generation + 1.U
          nextMeta.tokens := oldMeta.tokens - 1.U
          busy(metaSet) := true.B
        }
      }
      is(MetaOp.Feedback) {
        when(ownerMatches) {
          metaWrite := true.B
          busy(metaSet) := false.B
          switch(feedback.outcome) {
            is(LLDPAddressOutcome.Useful) {
              nextMeta.quality := add(oldMeta.quality, qualityStep.U)
              nextMeta.tokens := add(oldMeta.tokens, usefulTokens.U)
            }
            is(LLDPAddressOutcome.Merged) {
              nextMeta.quality := increase(oldMeta.quality)
              nextMeta.tokens := increase(oldMeta.tokens)
            }
            is(LLDPAddressOutcome.Late) {
              nextMeta.tokens := sub(oldMeta.tokens, 1.U)
            }
            is(LLDPAddressOutcome.Unused) {
              nextMeta.quality := sub(oldMeta.quality, qualityStep.U)
              nextMeta.tokens := 0.U
              when(oldMeta.quality <= qualityStep.U) {
                metaValid(metaSet) := false.B
              }
            }
            is(LLDPAddressOutcome.Dropped) {
              nextMeta.tokens := increase(oldMeta.tokens)
            }
          }
        }
      }
      is(MetaOp.Age) {
        when(metaValid(metaSet) && oldMeta.deadline === s2_batch) {
          metaWrite := true.B
          nextMeta.train := sub(oldMeta.train, 1.U)
          nextMeta.deadline := s2_batch + ageBatches.U
          busy(metaSet) := false.B
          when(oldMeta.train <= 1.U) {
            metaValid(metaSet) := false.B
          }
        }
      }
    }
  }
  when(io.clearOwners) { busy.foreach(_ := false.B) }
}
