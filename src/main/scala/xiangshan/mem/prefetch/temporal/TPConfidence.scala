package xiangshan.mem.prefetch.temporal

import chisel3._
import chisel3.util._
import freechips.rocketchip.util.PseudoLRU
import xiangshan.mem.prefetch.temporal.TPPolicy._

private[prefetch] object TPConfOp extends ChiselEnum {
  val Touch, Mark, Issued, Feedback = Value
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
}

private[prefetch] class TPConfResult extends Bundle {
  val roles = UInt(roleBits.W)
  val issue = UInt(scoreBits.W)
  val meta = UInt(scoreBits.W)
  val canBypassSampler = Bool()
  val sentEvidence = UInt(evidenceBits.W)
  val timeliness = UInt(scoreBits.W)
  val installConfidence = TPInstallConfidence()
}

private[prefetch] object TPConfidence {
  val numSets = 64
  val lookupPorts = 2
  val updatePorts = 6
  val confIndexBits = log2Ceil(numSets)

  // hashPC already folds the low halfword PC bits into bits 13 and up.
  // Folding them back here would map every load in a 64-byte block to one set.
  // The XOR mask is wholly in the tag, so (tag, set) still identifies the hashed PC.
  def confSet(pc: UInt): UInt = (pc ^ (pc >> 7))(confIndexBits - 1, 0)
}

private[prefetch] class TPConfidence(ways: Int) extends Module {
  import TPAddress._
  import TPConfOp._
  import TPConfidence._

  private val roleIndexBits = log2Ceil(roleTableSets)

  val io = IO(new Bundle {
    val lookupPCFromEngine = Input(Vec(lookupPorts, UInt(hashedPCBits.W)))
    val lookupToEngine = Output(Vec(lookupPorts, new TPConfResult))
    val updateFromEngine = Flipped(Vec(updatePorts, Valid(new TPConfUpdate)))
    val issuedMissToEngine = Output(UInt(log2Ceil(updatePorts + 1).W))
  })

  private class Confidence extends Bundle {
    val tagPC = UInt((hashedPCBits - confIndexBits).W)
    val issue = UInt(scoreBits.W)
    val meta = UInt(scoreBits.W)
    val usefulness = UInt(scoreBits.W)
    val timeliness = UInt(scoreBits.W)
    val sentEvidence = UInt(evidenceBits.W)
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
    val result = io.lookupToEngine(port)
    result.roles := currentRoles
    result.issue := current.issue
    result.meta := current.meta
    result.sentEvidence := current.sentEvidence
    result.timeliness := current.timeliness
    val enoughEvidence = current.sentEvidence >= bypassEvidence.U
    val high = enoughEvidence &&
      current.usefulness >= bypassUsefulness.U && current.timeliness >= bypassTimeliness.U
    val low = enoughEvidence &&
      current.usefulness <= lowReplacementUsefulness.U && current.timeliness <= lowReplacementTimeliness.U
    result.canBypassSampler := high
    result.installConfidence := Mux(high, TPInstallConfidence.High,
      Mux(low, TPInstallConfidence.Low, TPInstallConfidence.Normal))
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
    val current = Mux(hit, Mux1H(hits, row), freshEntry(pc))
    val data = WireInit(current)
    val event = request.bits

    switch(op) {
      is(Issued) {
        data.issue := decrease(current.issue, (event.issued +& (issueCostDivisor - 1).U) / issueCostDivisor.U)
        val metaCost = (metaCostNumerator.U * event.issued +& (metaCostDivisor - 1).U) / metaCostDivisor.U
        data.meta := decrease(current.meta, metaCost)
      }
      is(Feedback) {
        data.issue := increase(current.issue, event.legacyUseful)
        data.meta := increase(current.meta, event.legacyTimely)
        data.sentEvidence := increase(current.sentEvidence, event.sent)
        data.usefulness := increase(decrease(current.usefulness, event.sent), Mux(event.useful, usefulReward.U, 0.U))
        data.timeliness := increase(decrease(current.timeliness, event.sent), Mux(event.timely, usefulReward.U, 0.U))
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
