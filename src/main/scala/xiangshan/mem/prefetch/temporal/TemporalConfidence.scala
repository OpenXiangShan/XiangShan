package xiangshan.mem.prefetch.temporal

import chisel3._
import chisel3.util._

private[prefetch] object TemporalConfOp extends ChiselEnum {
  val Lookup, Touch, Mark, Issued, Feedback = Value
}

private[prefetch] class TemporalConfRequest extends Bundle {
  val op = TemporalConfOp()
  val pc = UInt(TemporalAddress.PcBits.W)
  val roles = UInt(TemporalPolicy.RoleBits.W)
  val issued = UInt(log2Ceil(TemporalAddress.RecordLength + 1).W)
  val legacyUseful = Bool()
  val legacyTimely = Bool()
  val sent = Bool()
  val useful = Bool()
  val timely = Bool()
}

private[prefetch] object TemporalConfidence {
  val Sets = TemporalPolicy.ConfSets
}

private[prefetch] class TemporalConfidence(ways: Int) extends Module {
  import TemporalAddress._
  import TemporalConfOp._
  import TemporalPolicy._

  private val confSets = TemporalConfidence.Sets
  private val confIndexBits = log2Ceil(confSets)
  private val roleIndexBits = log2Ceil(RoleSets)

  val io = IO(new Bundle {
    val request = Flipped(Decoupled(new TemporalConfRequest))
    val response = Decoupled(new Bundle {
      val roles = UInt(TemporalPolicy.RoleBits.W)
      val issue = UInt(ScoreBits.W)
      val meta = UInt(ScoreBits.W)
      val canBypassSampler = Bool()
    })
  })

  private class Key extends Bundle {
    val pcTag = UInt((PcBits - confIndexBits).W)
  }
  private class Confidence extends Bundle {
    val key = new Key
    val issue = UInt(ScoreBits.W)
    val meta = UInt(ScoreBits.W)
    val dependent = Bool()
    val usefulness = UInt(ScoreBits.W)
    val timeliness = UInt(ScoreBits.W)
    val sentEvidence = UInt(EvidenceBits.W)
  }
  private class RoleEntry extends Bundle {
    val pcTag = UInt((PcBits - roleIndexBits).W)
    val roles = UInt(TemporalPolicy.RoleBits.W)
  }

  private val table = Module(new TemporalTrainingTable(
    confSets, ways, new Confidence, new Key, (entry: Confidence, key: Key) =>
      entry.key.pcTag === key.pcTag
  ))
  private val roles = RegInit(VecInit(Seq.fill(RoleSets)(0.U.asTypeOf(new RoleEntry))))
  private val s1_valid = table.io.resultValid
  private val s0_request = RegEnable(io.request.bits, io.request.fire)
  private val s1_request = RegEnable(s0_request, table.io.advance)
  private val s2_nextValid = Wire(Bool())
  private val s2_valid = RegNext(s2_nextValid, false.B)
  private val s2_ready = !s2_valid || io.response.ready
  private val s1_retire = s1_valid && s2_ready
  s2_nextValid := s1_retire || (s2_valid && !io.response.ready)
  private val roleSet = s1_request.pc(roleIndexBits - 1, 0)
  private val roleTag = s1_request.pc(PcBits - 1, roleIndexBits)
  private val roleMatch = roles(roleSet).pcTag === roleTag
  private val priorRoles = Mux(roleMatch, roles(roleSet).roles, 0.U)
  private val currentRoles = priorRoles | Mux(s1_request.op === Mark, s1_request.roles, 0.U)

  private def decrease(value: UInt, amount: UInt): UInt = Mux(value >= amount, value - amount, 0.U)
  private def increase(value: UInt, amount: UInt): UInt = {
    val sum = value +& amount
    Mux(sum(value.getWidth), Fill(value.getWidth, true.B), sum(value.getWidth - 1, 0))
  }

  io.request.ready := table.io.read.ready
  io.response.valid := s2_valid
  table.io.read.valid := io.request.valid
  table.io.fetch := true.B
  table.io.mayWrite := io.request.bits.op =/= Lookup
  table.io.read.bits.set := placementPC(io.request.bits.pc)(confIndexBits - 1, 0)
  table.io.read.bits.key.pcTag := io.request.bits.pc(PcBits - 1, confIndexBits)
  table.io.retire := s1_retire
  table.io.touch := s1_retire && s1_request.op =/= Lookup
  table.io.write.valid := table.io.touch && (s1_request.op =/= Touch || !table.io.hit)

  private val default = Wire(new Confidence)
  default.key.pcTag := s1_request.pc(PcBits - 1, confIndexBits)
  default.issue := InitialScore.U
  default.meta := InitialScore.U
  default.dependent := currentRoles.orR
  default.usefulness := InitialScore.U
  default.timeliness := InitialScore.U
  default.sentEvidence := 0.U
  private val current = Mux(table.io.hit, table.io.selectedEntry, default)
  private val next = WireInit(current)
  table.io.write.bits := next

  switch(s1_request.op) {
    is(Mark) {
      next.dependent := current.dependent || s1_request.roles.orR
    }
    is(Issued) {
      next.issue := decrease(current.issue, (s1_request.issued +& (IssueCostDivisor - 1).U) >> IssueCostShift)
      next.meta := decrease(current.meta, (MetaCostNumerator.U * s1_request.issued +& (MetaCostDivisor - 1).U) / MetaCostDivisor.U)
    }
    is(Feedback) {
      next.issue := increase(current.issue, s1_request.legacyUseful)
      next.meta := increase(current.meta, s1_request.legacyTimely)
      next.sentEvidence := increase(current.sentEvidence, s1_request.sent)
      next.usefulness := increase(decrease(current.usefulness, s1_request.sent), Mux(s1_request.useful, UsefulReward.U, 0.U))
      next.timeliness := increase(decrease(current.timeliness, s1_request.sent), Mux(s1_request.timely, UsefulReward.U, 0.U))
    }
  }

  when(s1_retire && s1_request.op === Mark) {
    assert(s1_request.roles.orR)
    roles(roleSet).roles := currentRoles
    roles(roleSet).pcTag := roleTag
  }
  private val result = Wire(chiselTypeOf(io.response.bits))
  result.roles := currentRoles
  result.issue := current.issue
  result.meta := current.meta
  result.canBypassSampler := current.sentEvidence >= BypassEvidence.U &&
    current.usefulness >= BypassUsefulness.U && current.timeliness >= BypassTimeliness.U
  io.response.bits := RegEnable(result, s1_retire)
}
