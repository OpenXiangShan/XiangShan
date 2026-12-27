package xiangshan.mem.prefetch.temporal

import chisel3._
import chisel3.util._
import freechips.rocketchip.util.PseudoLRU
import xiangshan.mem.prefetch.temporal.TPPolicy._

private[prefetch] object TPConfOp extends ChiselEnum {
  val Touch, Mark, Issued, Feedback = Value
}

/** Identity of one physical Confidence entry.  The generation advances only
  * when the entry is allocated/reallocated; wrapEpoch makes short-generation
  * experiments immune to ABA after the generation counter wraps.
  */
private[xiangshan] class TPConfIdentity extends Bundle {
  val valid = Bool()
  val set = UInt(TPConfidence.confIndexBits.W)
  val way = UInt(confWayBits.W)
  val generation = UInt(confGenerationBits.W)
  val wrapEpoch = UInt(confWrapEpochBits.W)
}

private[xiangshan] class TPConfProbeStats extends Bundle {
  val requested = UInt(32.W)
  val bonusApplied = UInt(32.W)
  val recovered = UInt(32.W)
  val identityMismatch = UInt(32.W)
}

private[prefetch] class TPConfUpdate extends Bundle {
  val op = TPConfOp()
  val pc = UInt(TPAddress.hashedPCBits.W)
  val roles = UInt(roleBits.W)
  val issued = UInt(log2Ceil(TPAddress.maxRecordLength + 1).W)
  val legacyUseful = Bool()
  val legacyTimely = Bool()
  val sent = Bool()
  val useful = Bool()
  val timely = Bool()
  // Explicit probe-bonus request and the Conf identity captured by the
  // original query.  Never infer the bonus from the legacy feedback bits.
  val probeBonus = Bool()
  val expectedConf = new TPConfIdentity
}

private[prefetch] class TPConfResult extends Bundle {
  val roles = UInt(roleBits.W)
  val issue = UInt(scoreBits.W)
  val meta = UInt(scoreBits.W)
  val canBypassSampler = Bool()
  val sentEvidence = UInt(evidenceBits.W)
  val timeliness = UInt(scoreBits.W)
  val degree = UInt(degreeBits.W)
  val installConfidence = TPInstallConfidence()
  val conf = new TPConfIdentity
}

private[prefetch] object TPConfidence {
  val numSets = 64
  val lookupPorts = 2
  val updatePorts = confUpdatePorts
  val confIndexBits = log2Ceil(numSets)

  // hashPC already folds the low halfword PC bits into bits 13 and up.
  // Folding them back here would map every load in a 64-byte block to one set.
  // The XOR mask is wholly in the tag, so (tag, set) still identifies the hashed PC.
  def confSet(pc: UInt): UInt = (pc ^ (pc >> 7))(confIndexBits - 1, 0)
}

private[prefetch] class TPConfidence(
  ways: Int,
  generationBits: Int = confGenerationBits,
  wrapEpochBits: Int = confWrapEpochBits
) extends Module {
  import TPAddress._
  import TPConfOp._
  import TPConfidence._

  require(ways >= 1 && ways <= (1 << confWayBits))
  require(generationBits >= 2 && generationBits <= confGenerationBits)
  require(wrapEpochBits >= 1 && wrapEpochBits <= confWrapEpochBits)
  private val wayBits = math.max(1, log2Ceil(ways))

  private val roleIndexBits = log2Ceil(roleTableSets)

  val io = IO(new Bundle {
    val lookupPCFromEngine = Input(Vec(lookupPorts, UInt(hashedPCBits.W)))
    val lookupToEngine = Output(Vec(lookupPorts, new TPConfResult))
    val updateFromEngine = Flipped(Vec(updatePorts, Valid(new TPConfUpdate)))
    val issuedMissToEngine = Output(UInt(log2Ceil(updatePorts + 1).W))
    val allocationEvents = Output(Vec(updatePorts, Valid(new TPConfIdentity)))
    val generationWrapEvents = Output(Vec(updatePorts, Bool()))
    val probeStats = Output(new TPConfProbeStats)
  })

  private class Confidence extends Bundle {
    val tagPC = UInt((hashedPCBits - confIndexBits).W)
    val issue = UInt(scoreBits.W)
    val meta = UInt(scoreBits.W)
    val usefulness = UInt(scoreBits.W)
    val timeliness = UInt(scoreBits.W)
    val sentEvidence = UInt(evidenceBits.W)
    val generation = UInt(generationBits.W)
    val wrapEpoch = UInt(wrapEpochBits.W)
  }
  private class RoleEntry extends Bundle {
    val tagPC = UInt((hashedPCBits - roleIndexBits).W)
    val roles = UInt(roleBits.W)
  }

  private val policy = new PseudoLRU(ways)
  private val entries = Reg(Vec(numSets, Vec(ways, new Confidence)))
  private val validWays = RegInit(VecInit.fill(numSets)(0.U(ways.W)))
  private val replacement = RegInit(VecInit.fill(numSets)(0.U((policy.nBits max 1).W)))
  private val roles = RegInit(VecInit.fill(roleTableSets)(0.U.asTypeOf(new RoleEntry)))

  private def roleSet(pc: UInt): UInt = pc(roleIndexBits - 1, 0)
  private def roleTag(pc: UInt): UInt = pc(hashedPCBits - 1, roleIndexBits)
  private def confTag(pc: UInt): UInt = pc(hashedPCBits - 1, confIndexBits)
  private def matchingRoles(entry: RoleEntry, pc: UInt): UInt =
    Mux(entry.tagPC === roleTag(pc), entry.roles, 0.U)

  private def freshEntry(pc: UInt): Confidence = {
    val entry = Wire(new Confidence)
    entry.tagPC := confTag(pc)
    entry.issue := initialScore.U
    entry.meta := initialScore.U
    entry.usefulness := initialScore.U
    entry.timeliness := initialScore.U
    entry.sentEvidence := 0.U
    entry.generation := 0.U
    entry.wrapEpoch := 0.U
    entry
  }

  private def matchingWays(row: Vec[Confidence], valid: UInt, pc: UInt): UInt =
    VecInit(row.zipWithIndex.map { case (entry, way) => valid(way) && entry.tagPC === confTag(pc) }).asUInt


  // Both lookups use the register values at the start of the cycle.
  for (port <- 0 until lookupPorts) {
    val pc = io.lookupPCFromEngine(port)
    val set = confSet(pc)
    val row = entries(set)
    val hits = matchingWays(row, validWays(set), pc)
    val currentRoles = matchingRoles(roles(roleSet(pc)), pc)
    val current = Mux(hits.orR, Mux1H(hits, row), freshEntry(pc))
    val hitWay = Mux(hits.orR, OHToUInt(hits), 0.U(wayBits.W))
    val result = io.lookupToEngine(port)
    result.roles := currentRoles
    result.issue := current.issue
    result.meta := current.meta
    result.sentEvidence := current.sentEvidence
    result.timeliness := current.timeliness
    result.degree := dynamicReplayDegree(current.usefulness, current.sentEvidence)
    val enoughEvidence = current.sentEvidence >= bypassEvidence.U
    val high = enoughEvidence &&
      current.usefulness >= bypassUsefulness.U && current.timeliness >= bypassTimeliness.U
    val low = enoughEvidence &&
      current.usefulness <= lowReplacementUsefulness.U && current.timeliness <= lowReplacementTimeliness.U
    result.canBypassSampler := high
    result.installConfidence := Mux(high, TPInstallConfidence.High,
      Mux(low, TPInstallConfidence.Low, TPInstallConfidence.Normal))
    result.conf.valid := hits.orR
    result.conf.set := set
    result.conf.way := hitWay.pad(confWayBits)
    result.conf.generation := current.generation.pad(confGenerationBits)
    result.conf.wrapEpoch := current.wrapEpoch.pad(confWrapEpochBits)
  }


  private def decrease(value: UInt, amount: UInt): UInt = Mux(value >= amount, value - amount, 0.U)
  private def increase(value: UInt, amount: UInt): UInt = {
    val sum = value +& amount
    Mux(sum(value.getWidth), Fill(value.getWidth, true.B), sum(value.getWidth - 1, 0))
  }
  private def satIncrement(value: UInt, amount: UInt): UInt = {
    val width = value.getWidth
    val sum = value +& amount
    Mux(sum(width), Fill(width, true.B), sum(width - 1, 0))
  }

  private case class Update(
    set: UInt, enabled: Bool, way: UInt, data: Confidence, write: Bool,
    valid: UInt, plru: UInt, roleIndex: UInt, role: RoleEntry, mark: Bool, issuedMiss: Bool,
    allocation: Bool, generationWrap: Bool, allocationIdentity: TPConfIdentity,
    probeRequested: Bool, bonusApplied: Bool, recovered: Bool, identityMismatch: Bool
  )

  // Fold simultaneous writes in increasing port order. Each affected set
  // sees previous writes to that set, including new tags and PLRU touches.
  // Saturation is applied after each operation. Role collisions use the
  // same port order even when the confidence sets differ.
  private val updates = io.updateFromEngine.foldLeft(Seq.empty[Update]) { (prior, request) =>
    val op = request.bits.op
    val pc = request.bits.pc
    val set = confSet(pc)
    val index = roleSet(pc)
    val sameSet = prior.map(update => update.enabled && update.set === set)
    val row = VecInit(entries(set).zipWithIndex.map { case (entry, way) =>
      prior.zip(sameSet).foldLeft(entry) { case (previous, (update, same)) =>
        Mux(same && update.write && update.way === way.U, update.data, previous)
      }
    })
    val valid = prior.zip(sameSet).foldLeft(validWays(set)) { case (previous, (update, same)) =>
      Mux(same, update.valid, previous)
    }
    val plru = prior.zip(sameSet).foldLeft(replacement(set)) { case (previous, (update, same)) =>
      Mux(same, update.plru, previous)
    }
    val previousRole = prior.foldLeft(roles(index)) { (previous, update) =>
      Mux(update.mark && update.roleIndex === index, update.role, previous)
    }
    val mark = request.valid && op === Mark
    val role = Wire(new RoleEntry)
    role.tagPC := roleTag(pc)
    role.roles := matchingRoles(previousRole, pc) | Mux(op === Mark, request.bits.roles, 0.U)

    val hits = matchingWays(row, valid, pc)
    val hit = hits.orR
    // The replay may have outlived its Conf entry. A late charge only
    // changes the matching PC and must not allocate or touch a new owner.
    val issuedMiss = request.valid && op === Issued && !hit
    val empty = ~valid
    val victim = if (ways > 1) Mux(empty.orR, PriorityEncoder(empty), policy.get_replace_way(plru)) else 0.U
    val hitWay = if (ways > 1) OHToUInt(hits) else 0.U
    val way = if (ways > 1) Mux(hit, hitWay, victim) else 0.U
    val write = op =/= Touch || !hit
    val nextValid = valid | UIntToOH(way, ways)
    val nextPLRU = if (ways > 1) policy.get_next_state(plru, way) else plru
    val previousEntry = row(way)
    val current = Mux(hit, Mux1H(hits, row), freshEntry(pc))
    val data = WireInit(current)
    val event = request.bits
    val allocation = request.valid && !issuedMiss && !hit
    // Entries are intentionally not reset as an array.  The first allocation
    // into an invalid physical way must therefore define both identity fields
    // explicitly instead of consuming their uninitialised contents.
    val previousGeneration = previousEntry.generation
    val generationAtMax = valid(way) && previousGeneration.andR
    val allocatedGeneration = Mux(!valid(way), 1.U(generationBits.W),
      Mux(generationAtMax, 0.U(generationBits.W), previousGeneration + 1.U))
    val allocatedWrapEpoch = Mux(!valid(way), 0.U(wrapEpochBits.W),
      Mux(generationAtMax, previousEntry.wrapEpoch + 1.U, previousEntry.wrapEpoch))
    when(allocation) {
      data.generation := allocatedGeneration
      data.wrapEpoch := allocatedWrapEpoch
    }

    switch(op) {
      is(Issued) {
        data.issue := decrease(current.issue, (event.issued +& (issueCostDivisor - 1).U) / issueCostDivisor.U)
        val metaCost = (metaCostNumerator.U * event.issued +& (metaCostDivisor - 1).U) / metaCostDivisor.U
        data.meta := decrease(current.meta, metaCost)
      }
      is(Feedback) {
        val baseIssue = increase(current.issue, event.legacyUseful)
        val identityMatch = hit && event.expectedConf.valid &&
          event.expectedConf.set === set &&
          event.expectedConf.way === way.pad(confWayBits) &&
          event.expectedConf.generation === current.generation.pad(confGenerationBits) &&
          event.expectedConf.wrapEpoch === current.wrapEpoch.pad(confWrapEpochBits)
        val bonus = event.probeBonus && identityMatch && baseIssue < initialScore.U
        data.issue := Mux(bonus, baseIssue + 1.U, baseIssue)
        data.meta := increase(current.meta, event.legacyTimely)
        data.sentEvidence := increase(current.sentEvidence, event.sent)
        data.usefulness := increase(decrease(current.usefulness, event.sent), Mux(event.useful, usefulReward.U, 0.U))
        data.timeliness := increase(decrease(current.timeliness, event.sent), Mux(event.timely, usefulReward.U, 0.U))
      }
    }

    val allocationIdentity = Wire(new TPConfIdentity)
    allocationIdentity.valid := allocation
    allocationIdentity.set := set
    allocationIdentity.way := way.pad(confWayBits)
    allocationIdentity.generation := data.generation.pad(confGenerationBits)
    allocationIdentity.wrapEpoch := data.wrapEpoch.pad(confWrapEpochBits)
    val probeRequested = request.valid && op === Feedback && event.probeBonus
    val bonusApplied = request.valid && op === Feedback && event.probeBonus &&
      hit && event.expectedConf.valid &&
      event.expectedConf.set === set &&
      event.expectedConf.way === way.pad(confWayBits) &&
      event.expectedConf.generation === current.generation.pad(confGenerationBits) &&
      event.expectedConf.wrapEpoch === current.wrapEpoch.pad(confWrapEpochBits) &&
      increase(current.issue, event.legacyUseful) < initialScore.U
    val recovered = bonusApplied && (increase(current.issue, event.legacyUseful) + 1.U === initialScore.U)
    val identityMismatch = request.valid && op === Feedback && event.probeBonus &&
      !(hit && event.expectedConf.valid &&
        event.expectedConf.set === set &&
        event.expectedConf.way === way.pad(confWayBits) &&
        event.expectedConf.generation === current.generation.pad(confGenerationBits) &&
        event.expectedConf.wrapEpoch === current.wrapEpoch.pad(confWrapEpochBits))

    when(request.valid) { assert(PopCount(hits) <= 1.U) }
    when(mark) { assert(event.roles.orR) }
    prior :+ Update(set, request.valid && !issuedMiss, way, data, write,
      nextValid, nextPLRU, index, role, mark, issuedMiss,
      allocation, allocation && generationAtMax, allocationIdentity,
      probeRequested, bonusApplied, recovered, identityMismatch)
  }
  io.issuedMissToEngine := PopCount(updates.map(_.issuedMiss))
  io.allocationEvents := VecInit(updates.map { update =>
    val event = Wire(Valid(new TPConfIdentity))
    event.valid := update.allocation
    event.bits := update.allocationIdentity
    event
  })
  io.generationWrapEvents := VecInit(updates.map(_.generationWrap))
  private val probeRequested = updates.map(_.probeRequested).foldLeft(false.B)(_ || _)
  private val probeApplied = updates.map(_.bonusApplied).foldLeft(false.B)(_ || _)
  private val probeRecovered = updates.map(_.recovered).foldLeft(false.B)(_ || _)
  private val probeMismatch = updates.map(_.identityMismatch).foldLeft(false.B)(_ || _)
  private val requestedCount = RegInit(0.U(32.W))
  private val appliedCount = RegInit(0.U(32.W))
  private val recoveredCount = RegInit(0.U(32.W))
  private val mismatchCount = RegInit(0.U(32.W))
  when(probeRequested) { requestedCount := satIncrement(requestedCount, 1.U) }
  when(probeApplied) { appliedCount := satIncrement(appliedCount, 1.U) }
  when(probeRecovered) { recoveredCount := satIncrement(recoveredCount, 1.U) }
  when(probeMismatch) { mismatchCount := satIncrement(mismatchCount, 1.U) }
  io.probeStats.requested := requestedCount
  io.probeStats.bonusApplied := appliedCount
  io.probeStats.recovered := recoveredCount
  io.probeStats.identityMismatch := mismatchCount

  // Each register sees the last update to its own way or set. The forwarded
  // valid masks and PLRU values already include every earlier write.
  for (update <- updates) {
    when(update.enabled) {
      when(update.write) { entries(update.set)(update.way) := update.data }
      validWays(update.set) := update.valid
      replacement(update.set) := update.plru
    }
    when(update.mark) { roles(update.roleIndex) := update.role }
  }
}
