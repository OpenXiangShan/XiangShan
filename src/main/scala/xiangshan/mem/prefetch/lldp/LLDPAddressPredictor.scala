package xiangshan.mem.prefetch.lldp

import xiangshan.mem.prefetch.lldp.LLDPPolicy._
import chisel3._
import chisel3.util._
import xiangshan.mem.prefetch.PrefetchSRAM

/** LLDPT key for a producer address under a particular dependence rule. */
private[prefetch] class LLDPAddressKey(inputPCBits: Int, paddrBits: Int) extends Bundle {
  val producer = UInt(inputPCBits.W)
  val consumer = UInt(inputPCBits.W)
  val producerAddress = UInt(paddrBits.W)
  val ruleGeneration = UInt(ownerGenerationBits.W)
}

/** LLDPT Meta entry identity carried by its issued prediction. */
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
/** LLDPT physical-address sampler, Meta table and prediction policy. */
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
    val trainFromLoadQueue = Flipped(Decoupled(sampleType))
    val lookupFromDependenceTable = Flipped(Decoupled(keyType))
    val candidateToPrefetcher = Valid(new Bundle {
      val target = new LLDPAddressTarget(paddrBits, aliasBits)
      val ref = new LLDPAddressRef(indexBits)
    })
    val admitFromPrefetcher = Input(Bool())
    val feedbackFromOwners = Flipped(Decoupled(new LLDPAddressFeedback(indexBits)))
    val clearOwnersFromPrefetcher = Input(Bool())
    val observationsFromPrefetcher = Input(UInt(4.W))
    val promotionToPrefetcher = Output(Bool())
    val blockedToPrefetcher = Output(Bool())
    val staleFeedbackToPrefetcher = Output(Bool())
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

  private val samplerWays = 2
  private val sampleValid = RegInit(VecInit.fill(sets)(0.U(samplerWays.W)))
  private val busy = RegInit(VecInit.fill(sets)(false.B))
  private val metaValid = RegInit(VecInit.fill(sets)(false.B))
  private val sampler = Module(new PrefetchSRAM(new SamplerEntry, set = sets, way = samplerWays))
  private val meta = Module(new PrefetchSRAM(new MetaEntry, set = sets))
  private val generation = RegInit(0.U(ownerGenerationBits.W))
  private val epoch = RegInit(0.U(scanEpochBits.W))
  private val nextEpoch = epoch + io.observationsFromPrefetcher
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
  private val metaPromotionQueue = Module(new Queue(sampleType, eventQueueDepth))
  private val s1_samplerReady = Wire(Bool())
  private val s2_samplerReady = Wire(Bool())
  private val s0_samplerSameSet = Wire(Bool())

  // Sampler s0 issues a read only on the incoming training handshake.
  private val s0_sample = io.trainFromLoadQueue.bits
  private val s0_samplerSet = index(s0_sample.key.producerAddress)
  private val s0_samplerEligible = s1_samplerReady && !s0_samplerSameSet
  private val s0_samplerValid = io.trainFromLoadQueue.fire
  sampler.io.r(io.trainFromLoadQueue.valid && s0_samplerEligible, s0_samplerSet)
  io.trainFromLoadQueue.ready := s0_samplerEligible && sampler.io.r.req.ready

  // Sampler s1 compares the live macro return and prepares the entire row.
  // Capture the return while the promotion FIFO holds up s2.
  private val s1_nextSamplerValid = Wire(Bool())
  private val s1_samplerValid = RegNext(s1_nextSamplerValid, false.B)
  private val s1_samplerAdvance = s1_samplerValid && s2_samplerReady
  private val s1_sample = RegEnable(s0_sample, s0_samplerValid)
  private val s1_samplerSet = RegEnable(s0_samplerSet, s0_samplerValid)
  private val s1_samplerReturn = RegNext(s0_samplerValid, false.B)
  private val s1_savedSamplerRow = RegEnable(sampler.io.r.resp.data, s1_samplerReturn && !s1_samplerAdvance)
  private val s1_samplerRow = Mux(s1_samplerReturn, sampler.io.r.resp.data, s1_savedSamplerRow)
  private val s1_samplerWays = sampleValid(s1_samplerSet)
  private val s1_hits = VecInit(s1_samplerRow.zipWithIndex.map { case (entry, way) =>
    s1_samplerWays(way) && sameKey(entry.sample.key, s1_sample.key)
  }).asUInt
  private val s1_hit = s1_hits.orR
  private val s1_victim = Mux(!s1_samplerWays.andR, Mux(s1_samplerWays(0), 1.U, 0.U),
    (s1_samplerRow(1).rrpv >= s1_samplerRow(0).rrpv).asUInt)
  private val s1_samplerWay = Mux(s1_hit, OHToUInt(s1_hits), s1_victim)
  private val s1_samplerEntry = s1_samplerRow(s1_samplerWay)
  private val s1_rebind = s1_samplerEntry.sample.key.ruleGeneration =/= s1_sample.key.ruleGeneration
  private val s1_sameTarget = s1_samplerEntry.sample.target.paddr === s1_sample.target.paddr
  private val s1_mismatch = s1_samplerEntry.stable - s1_samplerEntry.stable.orR
  private val s1_confirmed = increase(s1_samplerEntry.stable)
  private val s1_promote = s1_hit && !s1_rebind && s1_sameTarget &&
    (s1_confirmed === promotionThreshold.U ||
      (s1_confirmed > promotionThreshold.U && s1_samplerEntry.sincePromotion.andR))
  private val s1_samplerUpdate = Wire(new SamplerEntry)
  private val s1_samplerAge = !s1_hit && s1_samplerWays.andR
  private val s1_samplerAgeDelta = oldestSample.U - s1_samplerEntry.rrpv
  private val s1_samplerNextRow = WireInit(s1_samplerRow)

  s1_samplerReady := !s1_samplerValid || s1_samplerAdvance
  s1_nextSamplerValid := s0_samplerValid || (s1_samplerValid && !s1_samplerAdvance)
  s1_samplerUpdate.sample := s1_sample
  s1_samplerUpdate.stable := 1.U
  s1_samplerUpdate.rrpv := oldestSample.U
  s1_samplerUpdate.sincePromotion := 0.U
  when(s1_hit && s1_rebind) {
    s1_samplerUpdate.rrpv := insertedSample.U
  }
  when(s1_hit && !s1_rebind) {
    s1_samplerUpdate.stable := Mux(s1_sameTarget, s1_confirmed, Mux(s1_mismatch.orR, s1_mismatch, 1.U))
    s1_samplerUpdate.rrpv := Mux(s1_sameTarget, 0.U, oldestSample.U)
    s1_samplerUpdate.sincePromotion := Mux(s1_promote, 0.U, s1_samplerEntry.sincePromotion + s1_sameTarget)
    when(!s1_sameTarget && s1_mismatch.orR) {
      s1_samplerUpdate.sample.target := s1_samplerEntry.sample.target
    }
  }
  when(s1_samplerAge) {
    for (i <- 0 until samplerWays) {
      s1_samplerNextRow(i).rrpv := s1_samplerRow(i).rrpv + s1_samplerAgeDelta
    }
  }
  s1_samplerNextRow(s1_samplerWay) := s1_samplerUpdate
  when(s1_samplerAdvance) { assert(PopCount(s1_hits) <= 1.U) }

  // Sampler s2 commits the row and any promotion together.
  private val s2_nextSamplerValid = Wire(Bool())
  private val s2_samplerValid = RegNext(s2_nextSamplerValid, false.B)
  private val s2_samplerSet = RegEnable(s1_samplerSet, s1_samplerAdvance)
  private val s2_samplerWay = RegEnable(s1_samplerWay, s1_samplerAdvance)
  private val s2_samplerNextRow = RegEnable(s1_samplerNextRow, s1_samplerAdvance)
  private val s2_promote = RegEnable(s1_promote, s1_samplerAdvance)
  private val s2_promoteSample = RegEnable(s1_sample, s1_samplerAdvance)
  private val s2_samplerRetire = s2_samplerValid && (!s2_promote || metaPromotionQueue.io.enq.ready)

  s2_samplerReady := !s2_samplerValid || s2_samplerRetire
  s2_nextSamplerValid := s1_samplerAdvance || (s2_samplerValid && !s2_samplerRetire)
  s0_samplerSameSet := (s1_samplerValid && s1_samplerSet === s0_samplerSet) ||
    (s2_samplerValid && s2_samplerSet === s0_samplerSet)
  metaPromotionQueue.io.enq.valid := s2_samplerValid && s2_promote
  metaPromotionQueue.io.enq.bits := s2_promoteSample
  sampler.io.w(s2_samplerRetire, s2_samplerNextRow, s2_samplerSet, Fill(samplerWays, true.B))
  when(s2_samplerRetire) {
    assert(sampler.io.w.req.ready)
    sampleValid(s2_samplerSet) := sampleValid(s2_samplerSet) | UIntToOH(s2_samplerWay, samplerWays)
  }

  // Meta s0 arbitrates prediction, feedback, promotion and background aging.
  private val arbiter = Module(new RRArbiter(new Bundle {
    val op = MetaOp()
    val set = UInt(indexBits.W)
  }, 4))
  private def metaClient(i: Int, valid: Bool, op: MetaOp.Type, set: UInt): Bool = {
    arbiter.io.in(i).valid := valid
    arbiter.io.in(i).bits.op := op
    arbiter.io.in(i).bits.set := set
    arbiter.io.in(i).ready
  }
  io.lookupFromDependenceTable.ready := metaClient(0, io.lookupFromDependenceTable.valid, MetaOp.Lookup, metaIndex(io.lookupFromDependenceTable.bits))
  io.feedbackFromOwners.ready := metaClient(1, io.feedbackFromOwners.valid, MetaOp.Feedback, io.feedbackFromOwners.bits.ref.index)
  metaPromotionQueue.io.deq.ready := metaClient(2, metaPromotionQueue.io.deq.valid, MetaOp.Promote, metaIndex(metaPromotionQueue.io.deq.bits.key))
  private val scanReady = metaClient(3, scanPending, MetaOp.Age, scanIndex)
  private val s0_metaCommand = arbiter.io.out
  private val s0_metaSameSet = Wire(Bool())
  private val s0_metaValid = s0_metaCommand.fire
  meta.io.r(s0_metaCommand.valid && !s0_metaSameSet, s0_metaCommand.bits.set)
  s0_metaCommand.ready := !s0_metaSameSet && meta.io.r.req.ready
  when(scanReady && scanPending && nextBatch === epoch(scanEpochBits - 1, scanIntervalBits)) {
    scanPending := !scanIndex.andR
    scanIndex := scanIndex + 1.U
  }

  // Meta s1 receives the row and holds the matching client arguments.
  // Since s2 always retires, the SRAM return needs no saved copy.
  private val s1_metaValid = RegNext(s0_metaValid, false.B)
  private val s1_metaCommand = RegEnable(s0_metaCommand.bits, s0_metaValid)
  private val s1_lookup = RegEnable(io.lookupFromDependenceTable.bits, io.lookupFromDependenceTable.fire)
  private val s1_feedback = RegEnable(io.feedbackFromOwners.bits, io.feedbackFromOwners.fire)
  private val s1_promotion = RegEnable(metaPromotionQueue.io.deq.bits, metaPromotionQueue.io.deq.fire)
  private val s1_scanBatch = RegEnable(scanBatch, scanReady && scanPending)
  private val s1_metaRow = meta.io.r.resp.data.head
  s0_metaSameSet := s1_metaValid && s1_metaCommand.set === s0_metaCommand.bits.set

  // Meta s2 returns a candidate or applies the update. Only an accepted
  // candidate consumes a token and creates an owner.
  private val s2_metaValid = RegNext(s1_metaValid, false.B)
  private val s2_metaCommand = RegEnable(s1_metaCommand, s1_metaValid)
  private val s2_op = s2_metaCommand.op
  private val s2_metaSet = s2_metaCommand.set
  private val s2_lookup = RegEnable(s1_lookup, s1_metaValid)
  private val s2_feedback = RegEnable(s1_feedback, s1_metaValid)
  private val s2_promotion = RegEnable(s1_promotion, s1_metaValid)
  private val s2_scanBatch = RegEnable(s1_scanBatch, s1_metaValid)
  private val s2_metaEntry = RegEnable(s1_metaRow, s1_metaValid)
  private val s2_metaWrite = WireDefault(false.B)
  private val s2_metaUpdate = WireInit(s2_metaEntry)
  private val s2_lookupHit = metaValid(s2_metaSet) && sameKey(s2_metaEntry.sample.key, s2_lookup) &&
    s2_metaEntry.sample.key.ruleGeneration === s2_lookup.ruleGeneration
  private val s2_eligible = s2_metaEntry.train >= trainThreshold.U && s2_metaEntry.quality >= qualityThreshold.U &&
    s2_metaEntry.tokens.orR && !busy(s2_metaSet)
  private val s2_ownerMatches = !io.clearOwnersFromPrefetcher && metaValid(s2_metaSet) && busy(s2_metaSet) &&
    s2_metaEntry.generation === s2_feedback.ref.generation

  io.candidateToPrefetcher.valid := s2_metaValid && s2_op === MetaOp.Lookup && s2_lookupHit && s2_eligible && !io.clearOwnersFromPrefetcher
  io.candidateToPrefetcher.bits.target := s2_metaEntry.sample.target
  io.candidateToPrefetcher.bits.ref.index := s2_metaSet
  io.candidateToPrefetcher.bits.ref.generation := generation + 1.U
  io.blockedToPrefetcher := s2_metaValid && s2_op === MetaOp.Lookup && s2_lookupHit && !s2_eligible
  io.promotionToPrefetcher := s2_metaValid && s2_op === MetaOp.Promote
  io.staleFeedbackToPrefetcher := s2_metaValid && s2_op === MetaOp.Feedback && !s2_ownerMatches
  meta.io.w(s2_metaWrite, s2_metaUpdate, s2_metaSet, 1.U)
  when(s2_metaWrite) { assert(meta.io.w.req.ready) }

  when(s2_metaValid) {
    switch(s2_op) {
      is(MetaOp.Promote) {
        s2_metaWrite := true.B
        when(metaValid(s2_metaSet) && sameKey(s2_metaEntry.sample.key, s2_promotion.key) &&
          s2_metaEntry.sample.key.ruleGeneration === s2_promotion.key.ruleGeneration) {
          when(s2_metaEntry.sample.target.paddr === s2_promotion.target.paddr) {
            s2_metaUpdate.sample.target.alias := s2_promotion.target.alias
            s2_metaUpdate.train := increase(s2_metaEntry.train)
            s2_metaUpdate.deadline := ageDeadline
          }.otherwise {
            s2_metaUpdate.train := sub(s2_metaEntry.train, trainPenalty.U)
            s2_metaUpdate.tokens := 0.U
          }
        }.otherwise {
          generation := generation + 1.U
          s2_metaUpdate.sample := s2_promotion
          s2_metaUpdate.generation := generation + 1.U
          s2_metaUpdate.train := trainThreshold.U
          s2_metaUpdate.quality := initialQuality.U
          s2_metaUpdate.tokens := initialTokens.U
          busy(s2_metaSet) := false.B
          s2_metaUpdate.deadline := ageDeadline
          metaValid(s2_metaSet) := true.B
        }
      }
      is(MetaOp.Lookup) {
        when(io.candidateToPrefetcher.valid && io.admitFromPrefetcher) {
          generation := generation + 1.U
          s2_metaWrite := true.B
          s2_metaUpdate.generation := generation + 1.U
          s2_metaUpdate.tokens := s2_metaEntry.tokens - 1.U
          busy(s2_metaSet) := true.B
        }
      }
      is(MetaOp.Feedback) {
        when(s2_ownerMatches) {
          s2_metaWrite := true.B
          busy(s2_metaSet) := false.B
          switch(s2_feedback.outcome) {
            is(LLDPAddressOutcome.Useful) {
              s2_metaUpdate.quality := add(s2_metaEntry.quality, qualityStep.U)
              s2_metaUpdate.tokens := add(s2_metaEntry.tokens, usefulTokens.U)
            }
            is(LLDPAddressOutcome.Merged) {
              s2_metaUpdate.quality := increase(s2_metaEntry.quality)
              s2_metaUpdate.tokens := increase(s2_metaEntry.tokens)
            }
            is(LLDPAddressOutcome.Late) {
              s2_metaUpdate.tokens := sub(s2_metaEntry.tokens, 1.U)
            }
            is(LLDPAddressOutcome.Unused) {
              s2_metaUpdate.quality := sub(s2_metaEntry.quality, qualityStep.U)
              s2_metaUpdate.tokens := 0.U
              when(s2_metaEntry.quality <= qualityStep.U) {
                metaValid(s2_metaSet) := false.B
              }
            }
            is(LLDPAddressOutcome.Dropped) {
              s2_metaUpdate.tokens := increase(s2_metaEntry.tokens)
            }
          }
        }
      }
      is(MetaOp.Age) {
        when(metaValid(s2_metaSet) && s2_metaEntry.deadline === s2_scanBatch) {
          s2_metaWrite := true.B
          s2_metaUpdate.train := sub(s2_metaEntry.train, 1.U)
          s2_metaUpdate.deadline := s2_scanBatch + ageBatches.U
          busy(s2_metaSet) := false.B
          when(s2_metaEntry.train <= 1.U) {
            metaValid(s2_metaSet) := false.B
          }
        }
      }
    }
  }
  when(io.clearOwnersFromPrefetcher) { busy.foreach(_ := false.B) }
}
