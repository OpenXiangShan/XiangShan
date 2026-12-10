// Copyright (c) 2024-2025 Beijing Institute of Open Source Chip (BOSC)
// Copyright (c) 2020-2025 Institute of Computing Technology, Chinese Academy of Sciences
// Copyright (c) 2020-2021 Peng Cheng Laboratory
//
// XiangShan is licensed under Mulan PSL v2.
// You can use this software according to the terms and conditions of the Mulan PSL v2.
// You may obtain a copy of Mulan PSL v2 at:
//          https://license.coscl.org.cn/MulanPSL2
//
// THIS SOFTWARE IS PROVIDED ON AN "AS IS" BASIS, WITHOUT WARRANTIES OF ANY KIND,
// EITHER EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO NON-INFRINGEMENT,
// MERCHANTABILITY OR FIT FOR A PARTICULAR PURPOSE.
//
// See the Mulan PSL v2 for more details.

package xiangshan.frontend.bpu.mbtb

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility.ValidHold
import utility.XSPerfAccumulate
import utility.XSPerfHistogram
import utility.XSPerfRolling
import utility.XSPerfSeqAccumulate
import xiangshan.frontend.GuardedPc
import xiangshan.frontend.Pc
import xiangshan.frontend.bpu.BranchInfo
import xiangshan.frontend.bpu.Prediction
import xiangshan.frontend.bpu.StageCtrl

class MainBtbAlignBank(
    alignIdx: Int,
    mirrorOf: Option[MainBtbAlignBank] = None
)(implicit p: Parameters) extends MainBtbModule with Helpers {
  class MainBtbAlignBankIO extends Bundle {
    class Read extends Bundle {
      class Req extends Bundle {
        // NOTE: this startPc is not from Bpu top, it's calculated in MainBtb top
        // i.e. (VecInit.tabulate(NumAlignBanks)(startPc + _ * alignSize))(alignIdx) rotated right by startAlignIdx
        val startPc:       GuardedPc = new GuardedPc
        val posHigherBits: UInt      = UInt(AlignBankIdxLen.W)
        val crossPage:     Bool      = Bool()
      }

      class Resp extends Bundle {
        // one VBTB result per align bank
        val predictions: Vec[Valid[Prediction]] = Vec(NumWay + 1, Valid(new Prediction))
        val metas:       Vec[MainBtbMetaEntry]  = Vec(NumWay + 1, new MainBtbMetaEntry)
      }
      // don't need Valid or Decoupled here, AlignBank's pipeline is coupled with top, so we use stageCtrl to control
      val req: Req = Input(new Req)

      val resp: Resp = Output(new Resp)

      val s1_positions: Vec[UInt] = Output(Vec(NumWay + 1, UInt(CfiPositionWidth.W)))
    }

    class Write extends Bundle {
      class Req extends Bundle {
        val needWrite: Bool = Bool()
        // similar to Read.Req.startPc, calculated in MainBtb top
        val startPc:  Pc                     = new Pc
        val branches: Vec[Valid[BranchInfo]] = Vec(ResolveEntryBranchNumber, Valid(new BranchInfo))
        // SRAM metadata followed by the VBTB entry actually exposed during prediction.
        val meta:          Vec[MainBtbMetaEntry] = Vec(NumWay + 1, new MainBtbMetaEntry)
        val posHigherBits: UInt                  = UInt(AlignBankIdxLen.W)
        // mispredictBranch is actually Mux1H(branches.map(b => b.valid && b.mispredict), b.bits),
        // but we still pass it through a port anyway,
        // perhaps in the future we can move this Mux1H to prior stages for better timing.
        val mispredictInfo: Valid[BranchInfo] = Valid(new BranchInfo)
      }

      val req: Valid[Req] = Flipped(Valid(new Req))
    }

    val enable:        Bool      = Input(Bool())
    val sramResetDone: Bool      = Output(Bool())
    val stageCtrl:     StageCtrl = Input(new StageCtrl)

    val read:  Read                  = new Read
    val write: Write                 = new Write
    val trace: MainBtbAlignBankTrace = Output(new MainBtbAlignBankTrace)

    // Final s3_vbtbTaken, used to touch the replacer accurately.
    val s3_vbtbTaken: Bool = Input(Bool())

    // fast path of train pc, used to read replacer in advance for better timing
    val t0_startPc: Pc = Input(new Pc)

    // A training event that carries no meta of its own reads the entries back instead. The read shares the arrays'
    // single port with prediction, so it is refused while prediction holds the bank it needs.
    val t0_trainRead:          Bool                  = Input(Bool())
    val t0_trainPosHigherBits: UInt                  = Input(UInt(AlignBankIdxLen.W))
    val t0_trainCrossPage:     Bool                  = Input(Bool())
    val t0_trainReadConflict:  Bool                  = Output(Bool())
    val t1_rereadMeta:         Vec[MainBtbMetaEntry] = Output(Vec(NumWay + 1, new MainBtbMetaEntry))
  }

  val io: MainBtbAlignBankIO = IO(new MainBtbAlignBankIO)

  // alias
  private val r = io.read
  private val w = io.write

  private val internalBanks: Seq[MainBtbInternalBank] = Seq.tabulate(NumInternalBanks) { bankIdx =>
    Module(new MainBtbInternalBank(alignIdx, bankIdx, mirrorOf.map(_.internalBanks(bankIdx))))
  }

  private val replacer = Module(new MainBtbReplacer)

  // One fully-associative VBTB and replacer is shared by all internal banks of
  // this align bank. Each entry carries the originating internal-bank index.
  private val victimBtb: VictimBtb = Module(new VictimBtb(mirrorOf.map(_.victimBtb)))
  private val vbtbEntries   = victimBtb.io.trainEntry.entries
  private val vbtbValidMask = VecInit(vbtbEntries.map(_.entry.valid))

  victimBtb.io.enable       := io.enable
  victimBtb.io.stageCtrl    := io.stageCtrl
  victimBtb.io.s3_vbtbTaken := io.s3_vbtbTaken

  io.sramResetDone := internalBanks.map(_.io.sramResetDone).reduce(_ && _)

  /* *** s0 ***
   * send read req to internal banks (srams)
   */
  private val s0_fire             = io.stageCtrl.s0_fire && io.enable
  private val s0_startPc          = r.req.startPc
  private val s0_posHigherBits    = r.req.posHigherBits
  private val s0_crossPage        = r.req.crossPage
  private val s0_setIdx           = getSetIndex(s0_startPc)
  private val s0_internalBankIdx  = getInternalBankIndex(s0_startPc)
  private val s0_internalBankMask = UIntToOH(s0_internalBankIdx, NumInternalBanks)
  private val s0_alignBankIdx     = getAlignBankIndex(s0_startPc)

  // mainBtb top is responsible for sending the correct startPc to alignBanks,
  // so here we should always see getAlignBankIndex(s0_startPc) == physical alignIdx.
  assert(!s0_fire || s0_alignBankIdx === alignIdx.U, "MainBtbAlignBank alignIdx mismatch")

  // A training read only has to keep out of the bank prediction reads this cycle: s1 keeps its own copy of what it
  // read, so a later read of the same bank cannot change a prediction under way.
  private val t0_trainSetIdx   = getSetIndex(io.t0_startPc)
  private val t0_trainBankMask = UIntToOH(getInternalBankIndex(io.t0_startPc), NumInternalBanks)
  private val t0_trainReadFire = io.stageCtrl.t0_fire && io.t0_trainRead
  io.t0_trainReadConflict := io.t0_trainRead && s0_fire && (t0_trainBankMask & s0_internalBankMask).orR
  assert(!(t0_trainReadFire && io.t0_trainReadConflict), "a training read was let through onto a busy bank")

  internalBanks.zipWithIndex.foreach { case (b, i) =>
    val predictRead = s0_fire && s0_internalBankMask(i)
    b.io.read.req.valid       := predictRead || t0_trainReadFire && t0_trainBankMask(i)
    b.io.read.req.bits.setIdx := Mux(predictRead, s0_setIdx, t0_trainSetIdx)
  }

  // what the training read found, in the same form a prediction's meta takes
  private val t1_trainBankMask  = RegEnable(t0_trainBankMask, t0_trainReadFire)
  private val t1_trainTag       = RegEnable(getTag(io.t0_startPc), t0_trainReadFire)
  private val t1_trainPosHigher = RegEnable(io.t0_trainPosHigherBits, t0_trainReadFire)
  // the victim btb is looked up at the same pc, as a prediction would have looked it up
  victimBtb.io.trainLookup.startPc       := RegEnable(io.t0_startPc, t0_trainReadFire)
  victimBtb.io.trainLookup.posHigherBits := t1_trainPosHigher
  victimBtb.io.trainLookup.crossPage     := RegEnable(io.t0_trainCrossPage, t0_trainReadFire)
  io.t1_rereadMeta.last                  := victimBtb.io.trainLookup.meta
  private val t1_rereadEntries  = Mux1H(t1_trainBankMask, internalBanks.map(_.io.read.resp.entries))
  private val t1_rereadCounters = Mux1H(t1_trainBankMask, internalBanks.map(_.io.read.resp.counters))
  io.t1_rereadMeta.take(NumWay).zip(t1_rereadEntries.zip(t1_rereadCounters)).foreach { case (meta, (e, c)) =>
    meta.rawHit    := e.valid && e.tag === t1_trainTag
    meta.position  := Cat(t1_trainPosHigher, e.position)
    meta.attribute := e.attribute
    meta.counter   := c
  }

  /* *** s1 ***
   * receive read resp from internal banks
   * select 1 internal bank's resp
   * check entries hit
   * filter-out unneeded entries
   */
  private val s1_fire              = Wire(Bool())
  private val s1_startPc           = RegEnable(s0_startPc, s0_fire)
  private val s1_posHigherBits     = RegEnable(s0_posHigherBits, s0_fire)
  private val s1_crossPage         = RegEnable(s0_crossPage, s0_fire)
  private val s1_internalBankMask  = RegEnable(s0_internalBankMask, s0_fire)
  private val s1_tag               = getTag(s1_startPc)
  private val s1_alignedInstOffset = getAlignedInstOffset(s1_startPc)

  // The array answers once, in the cycle after the read; a stalled s1 goes on from its own copy, since a training read
  // may have reused the array in between.
  private val s1_respCycle = RegNext(s0_fire, init = false.B)
  private val s1_respEntries = Mux1H(
    s1_internalBankMask,
    internalBanks.map(_.io.read.resp.entries)
  )
  private val s1_respCounters = Mux1H(
    s1_internalBankMask,
    internalBanks.map(_.io.read.resp.counters)
  )
  private val s1_heldEntries  = RegEnable(s1_respEntries, s1_respCycle)
  private val s1_heldCounters = RegEnable(s1_respCounters, s1_respCycle)
  private val s1_rawEntries   = Mux(s1_respCycle, s1_respEntries, s1_heldEntries)
  private val s1_rawCounters  = Mux(s1_respCycle, s1_respCounters, s1_heldCounters)

  // send rawHit for training
  private val s1_rawHitMask = VecInit(s1_rawEntries.map(e => e.valid && e.tag === s1_tag))

  // NOTE: when we calculate startPc in MainBtb top, we have selected whether lower bits should be masked
  //       (see s0_startPcVec)
  //       so here, if this alignBank is not the first alignBank of the fetch block, we'll get s1_alignedInstOffset = 0
  //       and, we'll do a (e.position >= 0) check later, which is always true
  private val s1_predictions = VecInit((s1_rawEntries zip s1_rawCounters zip s1_rawHitMask).map {
    case ((e, c), rawHit) =>
      val pred = Wire(Valid(new Prediction))
      // filter out branches before alignedInstOffset
      // also filter out all entries if crossPage to satisfy Ifu/ICache's requirement
      val hit = rawHit && e.position >= s1_alignedInstOffset && !s1_crossPage
      pred.valid            := hit
      pred.bits.cfiPosition := Cat(s1_posHigherBits, e.position)
      pred.bits.target      := getFullTarget(s1_startPc, e.targetLowerBits, e.targetCarry)
      pred.bits.attribute   := e.attribute
      pred.bits.taken       := c.isPositive
      pred
  })

  victimBtb.io.read.req.startPc       := s1_startPc
  victimBtb.io.read.req.posHigherBits := s1_posHigherBits
  victimBtb.io.read.req.crossPage     := s1_crossPage

  r.s1_positions := VecInit(s1_predictions.map(_.bits.cfiPosition) :+ victimBtb.io.read.resp.s1_position)

  /* *** s2 ***
   * send resp to top
   * generate metadata for training
   */
  private val s2_fire = Wire(Bool())

  // redirect/override flushing is handled by Bpu top-level valid; only the
  // io.enable 0 -> 1 freeze needs local tracking (stale s2 prediction).
  private val s1_valid = ValidHold(s0_fire, s1_fire, !io.enable)
  private val s2_valid = ValidHold(s1_fire, s2_fire, !io.enable)
  s1_fire := io.stageCtrl.s1_fire && s1_valid
  s2_fire := io.stageCtrl.s2_fire && s2_valid

  private val s2_startPc          = RegEnable(s1_startPc, s1_fire)
  private val s2_internalBankMask = RegEnable(s1_internalBankMask, s1_fire)
  // Only the positions are needed in s2 for MainBtb/VBTB duplicate detection.
  private val s2_rawPositions   = RegEnable(VecInit(s1_rawEntries.map(_.position)), s1_fire)
  private val s2_rawCounters    = RegEnable(s1_rawCounters, s1_fire)
  private val s2_rawHitMask     = RegEnable(s1_rawHitMask, s1_fire)
  private val s2_predictions    = RegEnable(s1_predictions, s1_fire)
  private val s2_vbtbPrediction = victimBtb.io.read.resp.s2_prediction
  private val s2_vbtbMeta       = victimBtb.io.read.resp.s2_meta
  private val s2_vbtbSelected   = s2_vbtbMeta.rawHit

  private val s2_setIdx = getSetIndex(s2_startPc)

  // send resp
  private val s2_gatedPredictions = VecInit((s2_predictions :+ s2_vbtbPrediction).map { prediction =>
    val gated = Wire(Valid(new Prediction))
    gated.valid := prediction.valid && s2_valid
    gated.bits  := prediction.bits
    gated
  })
  r.resp.predictions := s2_gatedPredictions

  r.resp.metas.take(NumWay).zipWithIndex.foreach { case (meta, i) =>
    meta.rawHit    := s2_rawHitMask(i) && io.enable
    meta.attribute := s2_predictions(i).bits.attribute
    meta.position  := s2_predictions(i).bits.cfiPosition
    meta.counter   := s2_rawCounters(i)
  }

  r.resp.metas.last := s2_vbtbMeta

  // Keep the hit mask aligned directly with the MainBtb predictions.
  private val s2_hitMask = VecInit(s2_predictions.map(_.valid && s2_valid))
  victimBtb.io.s2_mainBtbHitMask   := s2_hitMask
  victimBtb.io.s2_mainBtbPositions := s2_rawPositions

  /* *** t0 ***
   * read replacer in advance for better timing
   */
  private val t0_fire    = io.stageCtrl.t0_fire && io.enable
  private val t0_startPc = io.t0_startPc

  replacer.io.train.t0_setIdx := getReplacerSetIndex(t0_startPc)
  replacer.io.train.t0_fire   := t0_fire

  private val t0_victimMask = replacer.io.train.t0_victim

  /* *** t1 ***
   * send write req to internal banks (srams)
   */
  private val t1_fire             = w.req.valid
  private val t1_needWrite        = w.req.bits.needWrite
  private val t1_startPc          = w.req.bits.startPc
  private val t1_branches         = w.req.bits.branches
  private val t1_meta             = w.req.bits.meta.take(NumWay)
  private val t1_vbtbMeta         = w.req.bits.meta.last
  private val t1_posHigherBits    = w.req.bits.posHigherBits
  private val t1_mispredictInfo   = w.req.bits.mispredictInfo
  private val t1_setIdx           = getSetIndex(t1_startPc)
  private val t1_internalBankIdx  = getInternalBankIndex(t1_startPc)
  private val t1_internalBankMask = UIntToOH(t1_internalBankIdx, NumInternalBanks)
  private val t1_alignBankIdx     = getAlignBankIndex(t1_startPc)
  private val t1_victimMask       = RegEnable(t0_victimMask, t0_fire)

  /* *** update entry *** */
  // NOTE: the original rawHit result can be multi-hit (i.e. multiple rawHit && position match), so PriorityEncoderOH
  private val t1_hitMask = PriorityEncoderOH(VecInit(t1_meta.map(_.hit(t1_mispredictInfo.bits))).asUInt)
  private val t1_hit     = t1_hitMask.orR

  private val t1_vbtbRawHitMask = getVictimBtbRawHitMask(vbtbEntries, t1_startPc)
  private val t1_vbtbHitMask = VecInit((t1_vbtbRawHitMask zip vbtbEntries).map { case (rawHit, e) =>
    rawHit && Cat(t1_posHigherBits, e.entry.position) === t1_mispredictInfo.bits.cfiPosition
  }).asUInt
  // A VBTB identity (internalBankIdx + setIdx + tag + position) must be unique.
  // The hit mask is used directly so the normal path does not pay for priority-encoder logic;
  // assert reports any duplicated physical entries before downstream Mux1H users consume it.
  assert(
    !t1_fire || !t1_mispredictInfo.valid || PopCount(t1_vbtbHitMask) <= 1.U,
    "VBTB exact match should be one-hot"
  )
  private val t1_vbtbHit = t1_vbtbHitMask.orR

  // A resident VBTB entry may have been hidden by an earlier-position entry.
  // Only repair in place if this branch was actually exposed during prediction
  // and is still resident; otherwise let the mispredict allocate in MainBtb.
  private val t1_vbtbPredHit      = t1_vbtbMeta.hit(t1_mispredictInfo.bits)
  private val t1_vbtbTrainInPlace = t1_vbtbHit && t1_vbtbPredHit

  // A not-taken conditional resolve carries the sequential next PC, not the
  // branch target. Train its counters without rewriting the entry payload.
  // Keep non-conditional updates enabled so IFU can invalidate false BTB hits
  // with attribute=None and taken=false.
  private val t1_canWriteEntry = !t1_mispredictInfo.bits.attribute.isConditional || t1_mispredictInfo.bits.taken

  private val t1_entryNeedWrite = t1_needWrite && !t1_vbtbTrainInPlace &&
    t1_mispredictInfo.valid && t1_canWriteEntry && (
      // 1. not hit, always write a new entry, use mbtb replacer's victim way.
      !t1_hit ||
        // 2. hit, do write only if:
        //   a. it's an OtherIndirect-type branch (to update target and play the role of Ittage's base table).
        t1_mispredictInfo.bits.attribute.needIttage ||
        //   b. attribute changed, probably indicating a software self-modification.
        t1_mispredictInfo.bits.attribute =/= Mux1H(t1_hitMask, t1_meta.map(_.attribute))
    )
  // Use hit wayMask if hit, else use replacer's victim way
  private val t1_entryWayMask = Mux(t1_hit, t1_hitMask, t1_victimMask)

  private val t1_entry = Wire(new MainBtbEntry)
  t1_entry.tag             := getTag(t1_startPc)
  t1_entry.attribute       := t1_mispredictInfo.bits.attribute
  t1_entry.position        := t1_mispredictInfo.bits.cfiPosition
  t1_entry.targetLowerBits := getTargetLowerBits(t1_mispredictInfo.bits.target)
  t1_entry.targetCarry.foreach(_ := getTargetCarry(t1_startPc, t1_mispredictInfo.bits.target))

  // similar to s0 case
  assert(!t1_fire || t1_alignBankIdx === alignIdx.U, "MainBtbAlignBank alignIdx mismatch")

  internalBanks.zipWithIndex.foreach { case (b, i) =>
    b.io.writeEntry.req.valid        := t1_fire && t1_entryNeedWrite && t1_internalBankMask(i)
    b.io.writeEntry.req.bits.setIdx  := t1_setIdx
    b.io.writeEntry.req.bits.wayMask := t1_entryWayMask
    b.io.writeEntry.req.bits.entry   := t1_entry
    b.io.writeEntry.req.bits.hit     := t1_hit
  }

  // Repair the VBTB payload only when the branch is being trained in place.
  private val t1_vbtbEntryNeedUpdate = t1_needWrite && t1_vbtbTrainInPlace &&
    t1_mispredictInfo.valid && t1_canWriteEntry && (
      t1_mispredictInfo.bits.attribute.needIttage ||
        !(t1_mispredictInfo.bits.attribute === Mux1H(t1_vbtbHitMask, vbtbEntries.map(_.entry.attribute)))
    )

  /* *** update counter *** */
  private val t1_newCounters    = Wire(Vec(NumWay, TakenCounter()))
  private val t1_counterWayMask = Wire(Vec(NumWay, Bool()))

  t1_meta.zipWithIndex.foreach { case (meta, i) =>
    val hitMask = t1_branches.map { branch =>
      branch.valid && branch.bits.attribute.isConditional && meta.position === branch.bits.cfiPosition
    }
    val actualTaken = Mux1H(hitMask, t1_branches.map(_.bits.taken))

    val entryOverridden = t1_entryNeedWrite && t1_entryWayMask(i)

    t1_counterWayMask(i) := entryOverridden || hitMask.reduce(_ || _)
    t1_newCounters(i)    := Mux(entryOverridden, TakenCounter.WeakPositive, meta.counter.getUpdate(actualTaken))
  }
  private val t1_actualTakenMask = VecInit(t1_meta.map { meta =>
    val hitMask = t1_branches.map(branch =>
      branch.valid && meta.position === branch.bits.cfiPosition && meta.rawHit && branch.bits.taken
    )
    hitMask.reduce(_ || _)
  })
  private val t1_actualTakenOH = PriorityEncoderOH(t1_actualTakenMask.asUInt)

  private val t1_replacerSetIdx = getReplacerSetIndex(t1_startPc)
  // update replacer -- Allocation touch and training touch are co-timed and share the same replacer interface.
  replacer.io.train.t1_touch.valid        := t1_fire && (t1_entryNeedWrite || t1_actualTakenMask.reduce(_ || _))
  replacer.io.train.t1_touch.bits.setIdx  := t1_replacerSetIdx
  replacer.io.train.t1_touch.bits.wayMask := Mux(t1_entryNeedWrite, t1_entryWayMask, t1_actualTakenOH)

  // write counter anytime when needed
  private val t1_counterNeedWrite = t1_counterWayMask.reduce(_ || _)

  internalBanks.zipWithIndex.foreach { case (b, i) =>
    b.io.writeCounter.req.valid         := t1_fire && t1_counterNeedWrite && t1_internalBankMask(i)
    b.io.writeCounter.req.bits.setIdx   := t1_setIdx
    b.io.writeCounter.req.bits.wayMask  := t1_counterWayMask.asUInt
    b.io.writeCounter.req.bits.counters := t1_newCounters
  }

  // update vbtb counters
  private val t1_vbtbNewCounters       = Wire(Vec(NumVictimBtbWays, TakenCounter()))
  private val t1_vbtbCounterWayMask    = Wire(Vec(NumVictimBtbWays, Bool()))
  private val t1_vbtbCounterNeedUpdate = t1_vbtbCounterWayMask.reduce(_ || _)

  vbtbEntries.zipWithIndex.foreach { case (e, i) =>
    // Train direction only when both the resident entry and resolved branch are conditional.
    // A type mismatch must not decrement an unchanged unconditional-jump counter.
    val hitMask = t1_branches.map { branch =>
      t1_vbtbRawHitMask(i) && e.entry.attribute.isConditional &&
      branch.valid && branch.bits.attribute.isConditional &&
      Cat(t1_posHigherBits, e.entry.position) === branch.bits.cfiPosition
    }
    val actualTaken = Mux1H(hitMask, t1_branches.map(_.bits.taken))
    // Payload repairs, including type changes, always reset the counter independently of hitMask.
    val entryOverridden = t1_vbtbEntryNeedUpdate && t1_vbtbHitMask(i)
    t1_vbtbCounterWayMask(i) := hitMask.reduce(_ || _) || entryOverridden
    t1_vbtbNewCounters(i)    := Mux(entryOverridden, TakenCounter.WeakPositive, e.counter.getUpdate(actualTaken))
  }

  // Update the shared VBTB entry and counters selected by the current training request.
  private val t1_victimNeedTrain = t1_vbtbEntryNeedUpdate || t1_vbtbCounterNeedUpdate
  victimBtb.io.trainEntry.req.valid := t1_fire && t1_victimNeedTrain
  victimBtb.io.trainEntry.req.bits.entryWayMask := Mux(
    t1_vbtbEntryNeedUpdate,
    t1_vbtbHitMask,
    0.U(NumVictimBtbWays.W)
  )
  victimBtb.io.trainEntry.req.bits.counterWayMask := Mux(
    t1_vbtbCounterNeedUpdate,
    t1_vbtbCounterWayMask.asUInt,
    0.U(NumVictimBtbWays.W)
  )
  victimBtb.io.trainEntry.req.bits.entry    := t1_entry
  victimBtb.io.trainEntry.req.bits.counters := t1_vbtbNewCounters

  /* *** snapshot insertion *** */
  private val snapshotArbiter = Module(new RRArbiter(new MainBtbSnapshotResp, NumInternalBanks, initLastGrant = true))
  snapshotArbiter.io.in.zip(internalBanks).foreach { case (in, bank) => in <> bank.io.snapshot.resp }
  snapshotArbiter.io.out.ready := true.B
  private val snapshotWriteReqCount = PopCount(snapshotArbiter.io.in.map(_.valid))
  (1 to NumInternalBanks).foreach { count =>
    XSPerfAccumulate(s"vbtb_snapshot_${count}_banks_write", snapshotWriteReqCount === count.U)
  }
  victimBtb.io.snapshot.req.valid                := snapshotArbiter.io.out.valid
  victimBtb.io.snapshot.req.bits.setIdx          := snapshotArbiter.io.out.bits.setIdx
  victimBtb.io.snapshot.req.bits.internalBankIdx := snapshotArbiter.io.chosen
  victimBtb.io.snapshot.req.bits.evicted         := snapshotArbiter.io.out.bits.evicted
  victimBtb.io.snapshot.req.bits.incoming        := snapshotArbiter.io.out.bits.incoming

  /* *** multi-hit detection & flush *** */
  private val s2_multiHitMask = detectMultiHit(s2_hitMask, s2_predictions.map(_.bits.cfiPosition))

  internalBanks.zipWithIndex.foreach { case (b, i) =>
    b.io.flush.req.valid        := s2_fire && s2_multiHitMask.orR && s2_internalBankMask(i)
    b.io.flush.req.bits.setIdx  := s2_setIdx
    b.io.flush.req.bits.wayMask := s2_multiHitMask
  }

  // mainBTB trace bundle
  io.trace.needWrite := t1_fire && t1_entryNeedWrite
  io.trace.setIdx    := t1_setIdx
  io.trace.bankIdx   := t1_internalBankIdx
  io.trace.wayIdx    := PriorityEncoder(t1_entryWayMask.asUInt)
  io.trace.entry     := t1_entry
  XSPerfHistogram("multihit_count", PopCount(s2_multiHitMask), s2_fire, 0, NumWay)

  // VBTB performance counters. These are kept at align-bank scope so that
  // each counter corresponds to one fully-associative VBTB instance.
  private val vbtbPredReq = s2_fire && io.enable
  XSPerfAccumulate("vbtb_pred_req", vbtbPredReq)
  XSPerfAccumulate("vbtb_pred_hit", vbtbPredReq && s2_vbtbSelected)
  XSPerfAccumulate("vbtb_pred_miss", vbtbPredReq && !s2_vbtbSelected)
  XSPerfHistogram("vbtb_occupancy", PopCount(vbtbValidMask), true.B, 0, NumVictimBtbWays + 1)

  XSPerfAccumulate("vbtb_train_hit", t1_fire && t1_mispredictInfo.valid && t1_vbtbHit)
  XSPerfAccumulate("vbtb_train_miss", t1_fire && t1_mispredictInfo.valid && !t1_vbtbHit)
  XSPerfAccumulate("vbtb_entry_update", t1_fire && t1_vbtbEntryNeedUpdate)
  XSPerfAccumulate("vbtb_counter_update", t1_fire && t1_vbtbCounterNeedUpdate)

  XSPerfSeqAccumulate(
    "", // no common prefix is needed
    t1_fire && t1_mispredictInfo.valid,
    Seq(
      ("allocate", t1_entryNeedWrite),
      ("fixTarget", t1_hit && t1_mispredictInfo.bits.attribute.needIttage),
      ("fixAttribute", t1_hit && !(t1_mispredictInfo.bits.attribute === Mux1H(t1_hitMask, t1_meta.map(_.attribute))))
    )
  )

  XSPerfRolling("rolling_allocate", t1_fire && t1_mispredictInfo.valid && t1_entryNeedWrite, 10000, clock, reset)

  XSPerfAccumulate("updateCounter", Mux(t1_fire, PopCount(t1_counterWayMask), 0.U))
}
