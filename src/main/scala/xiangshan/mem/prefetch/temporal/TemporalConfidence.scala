package xiangshan.mem.prefetch.temporal

import chisel3._
import chisel3.util._
import freechips.rocketchip.util.PseudoLRU
import xiangshan.mem.prefetch.temporal.TemporalPolicy._

private[prefetch] object TemporalConfOp extends ChiselEnum {
  val Touch, Mark, Issued, Feedback = Value
}

private[prefetch] class TemporalConfUpdate extends Bundle {
  val op = TemporalConfOp()
  val pc = UInt(TemporalAddress.PcBits.W)
  val roles = UInt(RoleBits.W)
  val issued = UInt(log2Ceil(TemporalAddress.RecordLength + 1).W)
  val legacyUseful = Bool()
  val legacyTimely = Bool()
  val sent = Bool()
  val useful = Bool()
  val timely = Bool()
}

private[prefetch] class TemporalConfResult extends Bundle {
  val roles = UInt(RoleBits.W)
  val issue = UInt(ScoreBits.W)
  val meta = UInt(ScoreBits.W)
  val canBypassSampler = Bool()
  val installConfidence = TemporalInstallConfidence()
}

private[prefetch] object TemporalConfidence {
  val numSets = ConfSets
  val lookupPorts = 2
  val updatePorts = 6
}

private[prefetch] class TemporalConfidence(ways: Int) extends Module {
  import TemporalAddress._
  import TemporalConfOp._
  import TemporalConfidence._

  private val confIndexBits = log2Ceil(numSets)
  private val roleIndexBits = log2Ceil(RoleSets)

  val io = IO(new Bundle {
    val lookupPCFromEngine = Input(Vec(lookupPorts, UInt(PcBits.W)))
    val lookupToEngine = Output(Vec(lookupPorts, new TemporalConfResult))
    val updateFromEngine = Flipped(Vec(updatePorts, Valid(new TemporalConfUpdate)))
    val issuedMissToEngine = Output(UInt(log2Ceil(updatePorts + 1).W))
  })

  private class Confidence extends Bundle {
    val tagPC = UInt((PcBits - confIndexBits).W)
    val issue = UInt(ScoreBits.W)
    val meta = UInt(ScoreBits.W)
    val dependent = Bool()
    val usefulness = UInt(ScoreBits.W)
    val timeliness = UInt(ScoreBits.W)
    val sentEvidence = UInt(EvidenceBits.W)
  }
  private class RoleEntry extends Bundle {
    val tagPC = UInt((PcBits - roleIndexBits).W)
    val roles = UInt(RoleBits.W)
  }

  private val policy = new PseudoLRU(ways)
  private val entries = Reg(Vec(numSets, Vec(ways, new Confidence)))
  private val validWays = RegInit(VecInit.fill(numSets)(0.U(ways.W)))
  private val replacement = RegInit(VecInit.fill(numSets)(0.U((policy.nBits max 1).W)))
  private val roles = RegInit(VecInit.fill(RoleSets)(0.U.asTypeOf(new RoleEntry)))

  private def confSet(pc: UInt): UInt = placementPC(pc)(confIndexBits - 1, 0)
  private def roleSet(pc: UInt): UInt = pc(roleIndexBits - 1, 0)
  private def roleTag(pc: UInt): UInt = pc(PcBits - 1, roleIndexBits)
  private def confTag(pc: UInt): UInt = pc(PcBits - 1, confIndexBits)
  private def matchingRoles(entry: RoleEntry, pc: UInt): UInt =
    Mux(entry.tagPC === roleTag(pc), entry.roles, 0.U)

  private def freshEntry(pc: UInt, role: UInt): Confidence = {
    val entry = Wire(new Confidence)
    entry.tagPC := confTag(pc)
    entry.issue := InitialScore.U
    entry.meta := InitialScore.U
    entry.dependent := role.orR
    entry.usefulness := InitialScore.U
    entry.timeliness := InitialScore.U
    entry.sentEvidence := 0.U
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
    val current = Mux(hits.orR, Mux1H(hits, row), freshEntry(pc, currentRoles))
    val result = io.lookupToEngine(port)
    result.roles := currentRoles
    result.issue := current.issue
    result.meta := current.meta
    val enoughEvidence = current.sentEvidence >= BypassEvidence.U
    val high = enoughEvidence &&
      current.usefulness >= BypassUsefulness.U && current.timeliness >= BypassTimeliness.U
    val low = enoughEvidence &&
      current.usefulness <= lowReplacementUsefulness.U && current.timeliness <= lowReplacementTimeliness.U
    result.canBypassSampler := high
    result.installConfidence := Mux(high, TemporalInstallConfidence.High,
      Mux(low, TemporalInstallConfidence.Low, TemporalInstallConfidence.Normal))
  }

  private def decrease(value: UInt, amount: UInt): UInt = Mux(value >= amount, value - amount, 0.U)
  private def increase(value: UInt, amount: UInt): UInt = {
    val sum = value +& amount
    Mux(sum(value.getWidth), Fill(value.getWidth, true.B), sum(value.getWidth - 1, 0))
  }

  private case class Update(
    set: UInt, enabled: Bool, way: UInt, data: Confidence, write: Bool,
    valid: UInt, plru: UInt, roleIndex: UInt, role: RoleEntry, mark: Bool, issuedMiss: Bool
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
    val way = if (ways > 1) Mux(hit, OHToUInt(hits), victim) else 0.U
    val write = op =/= Touch || !hit
    val nextValid = valid | UIntToOH(way, ways)
    val nextPLRU = if (ways > 1) policy.get_next_state(plru, way) else plru
    val current = Mux(hit, Mux1H(hits, row), freshEntry(pc, role.roles))
    val data = WireInit(current)
    val event = request.bits

    switch(op) {
      is(Mark) {
        data.dependent := current.dependent || event.roles.orR
      }
      is(Issued) {
        data.issue := decrease(current.issue, (event.issued +& (IssueCostDivisor - 1).U) / IssueCostDivisor.U)
        val metaCost = (MetaCostNumerator.U * event.issued +& (MetaCostDivisor - 1).U) / MetaCostDivisor.U
        data.meta := decrease(current.meta, metaCost)
      }
      is(Feedback) {
        data.issue := increase(current.issue, event.legacyUseful)
        data.meta := increase(current.meta, event.legacyTimely)
        data.sentEvidence := increase(current.sentEvidence, event.sent)
        data.usefulness := increase(decrease(current.usefulness, event.sent), Mux(event.useful, UsefulReward.U, 0.U))
        data.timeliness := increase(decrease(current.timeliness, event.sent), Mux(event.timely, UsefulReward.U, 0.U))
      }
    }

    when(request.valid) { assert(PopCount(hits) <= 1.U) }
    when(mark) { assert(event.roles.orR) }
    prior :+ Update(set, request.valid && !issuedMiss, way, data, write,
      nextValid, nextPLRU, index, role, mark, issuedMiss)
  }
  io.issuedMissToEngine := PopCount(updates.map(_.issuedMiss))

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
