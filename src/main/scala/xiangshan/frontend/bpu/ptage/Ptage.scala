// Copyright (c) 2024-2026 Beijing Institute of Open Source Chip (BOSC)
// Copyright (c) 2020-2026 Institute of Computing Technology, Chinese Academy of Sciences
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
package xiangshan.frontend.bpu.ptage

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility.XSPerfAccumulate
import utility.XSPerfHistogram
import xiangshan.frontend.GuardedPc
import xiangshan.frontend.PrunedAddr
import xiangshan.frontend.bpu.BasePredictor
import xiangshan.frontend.bpu.BasePredictorIO
import xiangshan.frontend.bpu.BranchAttribute
import xiangshan.frontend.bpu.FoldedHistoryInfo
import xiangshan.frontend.bpu.HasAheadPredictorIO
import xiangshan.frontend.bpu.HasFastTrainIO
import xiangshan.frontend.bpu.Prediction
import xiangshan.frontend.bpu.SaturateCounter
import xiangshan.frontend.bpu.history.phr.PhrAllFoldedHistories

/** pTAGE: the 2-taken fast predictor.
  *
  * An entry is keyed by the *previous* group's start pc and the folded path history, and answers "what follows that",
  * so a single read yields a whole prediction group. That is what buys the second block: predicting two blocks from
  * the current pc would need two layout lookups, which one cycle of single-ported sram cannot serve.
  *
  * Indexing a group ahead is also what shapes the pipeline. a0 issues the read one cycle before the rest of the
  * predictor starts on that group, so s0 and s1 land level with the other s1-path predictors and the group leaves at
  * the same time theirs does. The cost is that a0's address arrives late, on the loop back from s1's own next pc, so
  * a0 does one XOR and nothing more: the tag compare is pushed down to s0, and the entry stores next pc bits that are
  * used as an index directly, with no adder in the way.
  */
class Ptage(implicit p: Parameters) extends BasePredictor with HasPtageParameters with Helpers {
  class PtageIO(implicit p: Parameters) extends BasePredictorIO with HasAheadPredictorIO with HasFastTrainIO {
    // resident folded histories, one set of folds per table span
    val foldedHist: PhrAllFoldedHistories =
      Input(new PhrAllFoldedHistories(AllFoldedHistoryInfo))

    val prediction: PtagePrediction = Output(new PtagePrediction)
    val meta:       PtageMeta       = Output(new PtageMeta)

    // the entry behind blocks(1), valid with it
    val pairTag: PtagePairTag = Output(new PtagePairTag)
    // how a second block this predictor put out resolved
    val pairOutcome: Valid[PtagePairOutcome] = Input(Valid(new PtagePairOutcome))

    // the start pc of the group that precedes the one in the BPU's s1, invalid when that group is unknown
    val debug_bpuS1PredecessorPc: Option[Valid[GuardedPc]] =
      Option.when(!env.FPGAPlatform)(Input(Valid(GuardedPc())))
  }
  val io: PtageIO = IO(new PtageIO)

  println(f"Ptage:")
  println(f"  Size(table, bank, set): $NumTables * $NumBanks * $NumSets = $NumEntries")
  println(f"  Entry width: ${(new PtageEntry).getWidth} bits")
  println(f"  History spans: ${Spans.mkString(", ")}")
  println(f"  Pair confidence threshold: $PairConfThreshold")
  println(f"  Address fields:")
  addrFields.show(indent = 4)

  private val banks = Seq.tabulate(NumTables, NumBanks)((t, b) => Module(new PtageBank(t, b)))

  /* *** useful marks ***
   * A mark says an entry earned its place, and allocation passes marked entries over. They live here rather than in
   * the entry itself because the only way to stop the tables filling with permanently-protected entries is to let
   * every mark go at once, and a write port that spends its cycles on training cannot sweep an sram to do it.
   */
  private val usefulMarks = RegInit(0.U.asTypeOf(Vec(NumTables, Vec(NumBanks, Vec(NumSets, Bool())))))

  /* *** pair confidence ***
   * How many times in a row an entry's second block has turned out right, saturating at PairConfThreshold. A pair
   * held back is judged by s3's prediction of the next group; a pair that was put out is judged by the backend. Kept
   * beside the useful marks because it is written from somewhere the entry's own write port does not reach.
   */
  private val pairConf = RegInit(0.U.asTypeOf(Vec(NumTables, Vec(NumBanks, Vec(NumSets, UInt(PairConfWidth.W))))))
  private def confInc(c: UInt): UInt = Mux(c === PairConfThreshold.U, c, c + 1.U)

  io.sramResetDone := banks.flatten.map(_.io.sramResetDone).reduce(_ && _)
  // training only ever writes, and a write buffer absorbs whatever the sram cannot take, so it never back-pressures
  io.trainReady := true.B

  private val s0_fire = io.stageCtrl.s0_fire && io.enable
  private val s1_fire = io.stageCtrl.s1_fire && io.enable

  /* *** a0: issue the ahead read ***
   * The pc arriving now starts the group before the one this read answers for, which is exactly the key of the entry
   * that will be needed two cycles from here. Everything on this path is one XOR deep, because the pc itself is the
   * late signal, coming from the previous cycle's own prediction. On a correction cycle that pc is already the
   * corrected target and the history handed out is the one ahead of it, so the read issued then is keyed like any
   * other.
   */
  private val a0_startPc = io.startPc
  private val a0_bankIdx = getBankIndex(a0_startPc)
  // a redirect or an override abandons the path that the lookup now in s0
  private val a0_flush = io.redirect || io.bpuS2Override || io.bpuS3Override

  private def foldedFor(tableIdx: Int, width: Int): UInt = {
    val span = Spans(tableIdx)
    io.foldedHist.getHistWithInfo(new FoldedHistoryInfo(span, math.min(span, width))).foldedHist
  }

  private val a0_setIdx = VecInit(Seq.tabulate(NumTables) { t =>
    foldedFor(t, SetIdxWidth) ^ getSetIndexPc(a0_startPc)
  })

  banks.zipWithIndex.foreach { case (tableBanks, t) =>
    tableBanks.zipWithIndex.foreach { case (bank, b) =>
      bank.io.readReq.valid       := s0_fire && a0_bankIdx === b.U
      bank.io.readReq.bits.setIdx := a0_setIdx(t)
    }
  }

  /* *** s0: sram data returns, match tags ***
   * The tag compare sits here rather than in s1 so that s1 is left with only a priority select and a decode.
   *
   * The index had to be keyed on the previous group's pc, since it is needed a cycle before this one exists. The tag
   * does not: by now the predicted group's own start pc has arrived, so the entry can be tagged with where the group
   * actually starts rather than with where its predecessor did. An entry whose predecessor has since learned to jump
   * elsewhere then misses, instead of hitting and rebuilding its targets from the wrong base.
   */
  // the same pc a0 reads with, seen one cycle later: by now it starts the group this lookup predicts
  private val s0_startPc = io.startPc
  // Whether s0 holds a lookup keyed on the current path. A correction that arrives before the lookup moves on leaves
  // it keyed on the abandoned one, and so does any cycle the BPU advances while this predictor is disabled.
  private val s0_valid = RegInit(false.B)
  when(s0_fire)(s0_valid := true.B).elsewhen(a0_flush || !io.enable)(s0_valid := false.B)
  private val s0_entangled = s0_valid && !a0_flush

  private val s0_bankIdx = RegEnable(a0_bankIdx, s0_fire)
  private val s0_setIdx  = RegEnable(a0_setIdx, s0_fire)
  private val s0_tagFold = RegEnable(
    VecInit(Seq.tabulate(NumTables) { t =>
      // two folds of different widths, so that a tag does not simply repeat what the set index already says
      foldedFor(t, TagWidth) ^ (foldedFor(t, TagWidth - 1) << 1).asUInt
    }),
    s0_fire
  )

  private val s0_entry = VecInit(Seq.tabulate(NumTables) { t =>
    Mux1H(UIntToOH(s0_bankIdx, NumBanks), banks(t).map(_.io.readResp.entry))
  })
  private val s0_tag    = VecInit(Seq.tabulate(NumTables)(t => (s0_tagFold(t) ^ getTagPc(s0_startPc))(TagWidth - 1, 0)))
  private val s0_hitVec = VecInit(Seq.tabulate(NumTables)(t => s0_entry(t).valid && s0_entry(t).tag === s0_tag(t)))

  private val s0_useful   = VecInit(Seq.tabulate(NumTables)(t => usefulMarks(t)(s0_bankIdx)(s0_setIdx(t))))
  private val s0_pairConf = VecInit(Seq.tabulate(NumTables)(t => pairConf(t)(s0_bankIdx)(s0_setIdx(t))))

  /* *** s1: select a provider and decode the group *** */
  private val s1_entangled = RegEnable(s0_entangled, false.B, s0_fire)
  private val s1_startPc   = RegEnable(s0_startPc, s0_fire)
  private val s1_entry     = RegEnable(s0_entry, s0_fire)
  private val s1_hitVec    = RegEnable(s0_hitVec, s0_fire)
  private val s1_setIdx    = RegEnable(s0_setIdx, s0_fire)
  private val s1_tag       = RegEnable(s0_tag, s0_fire)
  private val s1_bankIdx   = RegEnable(s0_bankIdx, s0_fire)
  private val s1_useful    = RegEnable(s0_useful, s0_fire)
  private val s1_pairConf  = RegEnable(s0_pairConf, s0_fire)
  // the BPU moves on while this predictor is disabled, so what s1 holds is stale by the time it is enabled again
  when(!io.enable)(s1_entangled := false.B)

  // an entangled lookup must have been keyed by the start pc of the group that precedes the one it predicts
  private val s0_debugKeyPc = Option.when(!env.FPGAPlatform)(RegEnable(a0_startPc, s0_fire))
  private val s1_debugKeyPc = s0_debugKeyPc.map(RegEnable(_, s0_fire))
  s1_debugKeyPc.zip(io.debug_bpuS1PredecessorPc).foreach { case (keyPc, predecessor) =>
    when(s1_fire && s1_entangled) {
      assert(predecessor.valid && keyPc === predecessor.bits, "Ptage s1 lookup keyed by the wrong pc")
    }
  }

  // The longest history that hit provides the prediction, as in any TAGE: a longer history is a more specific
  // context, so where one matches it is the better answer.
  private def selectLongest(mask: Seq[Bool]): Valid[UInt] = {
    val sel = Wire(Valid(UInt(log2Ceil(NumTables).W)))
    sel.valid := mask.reduce(_ || _)
    sel.bits  := (NumTables - 1).U - PriorityEncoder(mask.reverse)
    sel
  }

  private val s1_provider      = selectLongest(s1_hitVec)
  private val s1_providerOH    = UIntToOH(s1_provider.bits, NumTables)
  private val s1_providerEntry = Mux1H(s1_providerOH, s1_entry)
  private val s1_providerConf  = Mux1H(s1_providerOH, s1_pairConf)

  // The alternate answer: the longest history that hit below the provider. A mark is only worth giving where the
  // provider said something the alternate did not; an entry that merely agrees with a shorter history holds no
  // context of its own.
  private val s1_altHitVec = VecInit(s1_hitVec.zipWithIndex.map { case (hit, t) =>
    hit && !(s1_provider.valid && s1_provider.bits === t.U)
  })
  private val s1_alt      = selectLongest(s1_altHitVec)
  private val s1_altEntry = Mux1H(UIntToOH(s1_alt.bits, NumTables), s1_entry)
  private val s1_providerDiffersFromAlt = s1_alt.valid && (
    s1_providerEntry.p1.taken =/= s1_altEntry.p1.taken ||
      s1_providerEntry.p1.cfiPosition =/= s1_altEntry.p1.cfiPosition
  )

  // The first block starts where this group starts; the second starts at the first's next pc, which is why that field
  // is not stored twice.
  private val s1_p1Target = getFullTarget(s1_startPc, s1_providerEntry.p1.nextPcLow, None)
  private val s1_p2Target = getFullTarget(s1_p1Target, s1_providerEntry.p2.nextPcLow, None)

  private val s1_p1Usable = io.enable && s1_entangled && s1_provider.valid
  // A first block can only be followed by another if the entry stored its target, so an indirect exit cannot be. A
  // call cannot be either: every block of a group carries the return stack state of the group's start, so a block
  // that pushes must end the group.
  private val s1_p2Offered =
    s1_p1Usable && s1_providerEntry.p2Valid &&
      s1_providerEntry.p1.taken &&
      !s1_providerEntry.p1.attribute.isIndirect && !s1_providerEntry.p1.attribute.hasPush &&
      // Only a conditional exit is ever learned as a second block. Checking it where the entry is used keeps a stale
      // or aliased entry from presenting anything else as one.
      s1_providerEntry.p2.attribute.isConditional
  // A second block that nothing checks before fetch has to be right on its own, since a wrong one costs a backend
  // redirect, so it is put out only once its pair has come out right PairConfThreshold times in a row.
  private val s1_pairConfident = s1_providerConf === PairConfThreshold.U
  private val s1_p2Usable      = s1_p2Offered && s1_pairConfident

  io.pairTag.table   := s1_provider.bits
  io.pairTag.bankIdx := s1_bankIdx
  io.pairTag.setIdx  := Mux1H(s1_providerOH, s1_setIdx)
  io.pairTag.conf    := s1_providerConf

  private def decode(block: PtageBlock, target: PrunedAddr): Prediction = {
    val prediction = Wire(new Prediction)
    prediction.taken       := block.taken
    prediction.cfiPosition := block.cfiPosition
    prediction.attribute   := block.attribute
    prediction.target      := target
    prediction
  }

  io.prediction.blocks(0).valid := s1_p1Usable
  io.prediction.blocks(0).bits  := decode(s1_providerEntry.p1, s1_p1Target)
  io.prediction.blocks(1).valid := s1_p2Usable
  io.prediction.blocks(1).bits  := decode(s1_providerEntry.p2, s1_p2Target)

  io.meta.setIdx                 := s1_setIdx
  io.meta.tag                    := s1_tag
  io.meta.bankIdx                := s1_bankIdx
  io.meta.usefulVec              := s1_useful
  io.meta.validVec               := VecInit(s1_entry.map(_.valid))
  io.meta.providerDiffersFromAlt := s1_providerDiffersFromAlt
  io.meta.provider               := s1_provider
  io.meta.p1                     := s1_providerEntry.p1
  io.meta.p2                     := s1_providerEntry.p2
  io.meta.p2Valid                := s1_providerEntry.p2Valid
  io.meta.p2Conf                 := s1_providerConf
  io.meta.entangled              := s1_entangled

  /* *** training ***
   * Driven by s3's verified result, so pTAGE learns what the high-level predictor concluded rather than waiting for
   * the backend. Nothing is read back here: every index, tag and counter the update needs travelled down the pipeline
   * with the group, so training never reconstructs a context that has since moved on, and the tables keep a write
   * port that only ever writes.
   */
  private val t0_valid   = io.fastTrain.get.valid && io.enable
  private val t0_train   = io.fastTrain.get.bits
  private val t0_meta    = t0_train.ptageMeta
  private val t0_branch  = t0_train.branch
  private val t0_startPc = t0_train.startPc
  private val t0_nextPc  = t0_branch.target

  // An entry can only describe a group whose next pc it is able to rebuild. A taken exit that jumps beyond the stored
  // low bits is not representable, so learning it would install a confidently wrong target; leaving it as a miss lets
  // the fallback answer instead. A return is the exception: its target comes from the return stack, not from here.
  private val t0_representable =
    !t0_branch.taken || getTargetUpper(t0_startPc) === getTargetUpper(t0_nextPc) || t0_branch.attribute.isReturn

  // Hold each verified group back by one training event. When the next one arrives we know whether it continues the
  // held group, and can therefore write a pair rather than a lone block.
  private val pending = RegInit(0.U.asTypeOf(Valid(new PtagePendingGroup)))

  private val t0_continuesPending =
    pending.valid && t0_valid &&
      pending.bits.taken && !pending.bits.attribute.isIndirect && !pending.bits.attribute.hasPush &&
      t0_startPc === pending.bits.nextPc &&
      // only a conditional exit may end a group's second block: anything else has no target the entry can rebuild
      t0_branch.attribute.isConditional && t0_representable

  // A group whose lookup was not entangled with its real predecessor belongs to no entry, so it is neither written
  // nor used as a second block.
  private val t0_holdable = t0_valid && t0_meta.entangled && t0_representable

  when(io.redirect || !io.enable) {
    pending.valid := false.B
  }.elsewhen(t0_valid) {
    pending.valid            := t0_holdable
    pending.bits.meta        := t0_meta
    pending.bits.cfiPosition := t0_branch.cfiPosition
    pending.bits.attribute   := t0_branch.attribute
    pending.bits.nextPc      := t0_nextPc
    pending.bits.taken       := t0_branch.taken

    pending.bits.hasSecondBlock := t0_train.hasSecondBlock
  }

  /* *** t0: decide what to write, and build it *** */
  private val t0_held     = pending.bits
  private val t0_heldMeta = t0_held.meta
  private val t0_heldHit  = t0_heldMeta.provider.valid

  // whether a stored block ends at the given exit: the same branch, in the same place
  private def endsAt(block: PtageBlock, cfiPosition: UInt, attribute: BranchAttribute): Bool =
    block.cfiPosition === cfiPosition && block.attribute.asUInt === attribute.asUInt

  private val t0_heldNextPcLow   = getEntryNextPc(t0_held.nextPc)
  private val t0_heldExitMatches = t0_heldHit && endsAt(t0_heldMeta.p1, t0_held.cfiPosition, t0_held.attribute)
  // The entry described the held group correctly: the same exit going to the same address. An entry that rebuilds the
  // wrong address counts as wrong, or it would be strengthened, earn a mark and hold its place while every predictor
  // that checks it goes on refusing it. Only the direction is left out, because that is what the counter is for.
  private val t0_heldCorrect = t0_heldExitMatches && t0_heldMeta.p1.nextPcLow === t0_heldNextPcLow

  // A wrong entry is handed to a longer history to tell the two contexts apart, so allocation looks above the
  // provider; a miss may go anywhere. A marked entry is passed over, and when every candidate is marked the
  // allocation fails, which is what the useful reset below counts.
  private val t0_allocMask = VecInit(Seq.tabulate(NumTables) { t =>
    val longerThanProvider = if (t == 0) !t0_heldHit else !t0_heldHit || t0_heldMeta.provider.bits < t.U
    longerThanProvider && !t0_heldMeta.usefulVec(t)
  })
  // an allocation takes the shortest history that is free, so a new context is learned as cheaply as possible
  private val t0_allocSel = {
    val sel = Wire(Valid(UInt(log2Ceil(NumTables).W)))
    sel.valid := t0_allocMask.reduce(_ || _)
    sel.bits  := PriorityEncoder(t0_allocMask)
    sel
  }

  // There is one write to spend per event, so the outcomes are exclusive. An entry that was right is strengthened. A
  // wrong one is normally given to a longer history, keeping both contexts represented, but an entry that was never
  // confident, or one no table will take over from, is corrected where it stands.
  private val t0_correctInPlace = t0_heldHit && (t0_heldMeta.p1.counter.isWeak || !t0_allocSel.valid)
  private val t0_strengthen     = pending.valid && t0_heldCorrect
  private val t0_correct        = pending.valid && !t0_heldCorrect && t0_correctInPlace
  private val t0_allocate       = pending.valid && !t0_heldCorrect && !t0_correctInPlace && t0_allocSel.valid
  private val t0_allocRefused   = pending.valid && !t0_heldCorrect && !t0_allocSel.valid
  private val t0_write          = t0_valid && (t0_strengthen || t0_correct || t0_allocate)

  private val t0_writeTable = Mux(t0_allocate, t0_allocSel.bits, t0_heldMeta.provider.bits)
  // only a strengthened entry keeps its counters, its mark and its standing; the other two install the group afresh
  private val t0_writeFresh = !t0_strengthen
  // a mark is earned where an entry was right about a group an alternate would have called differently
  private val t0_markEarned = t0_strengthen && t0_heldMeta.providerDiffersFromAlt

  private def weakCounter(taken: Bool): SaturateCounter =
    Mux(taken, PtageCounter.WeakPositive, PtageCounter.WeakNegative)

  private val t0_entry = Wire(new PtageEntry)
  t0_entry.valid := true.B
  t0_entry.tag   := t0_heldMeta.tag(t0_writeTable)

  t0_entry.p1.cfiPosition := t0_held.cfiPosition
  t0_entry.p1.attribute   := t0_held.attribute
  t0_entry.p1.nextPcLow   := t0_heldNextPcLow
  t0_entry.p1.counter := Mux(t0_writeFresh, weakCounter(t0_held.taken), t0_heldMeta.p1.counter.getUpdate(t0_held.taken))

  // A group that kept a second block consumed its own successor, so the next training event is the group after it and
  // no continuation can form. s3 kept the first block, so the stored pair is put back and reinforced instead of
  // dropped; only the backend can judge the second block.
  private val t0_heldPairConfirmed = t0_strengthen && t0_held.hasSecondBlock && t0_heldMeta.p2Valid

  // the next group is exactly the second block the provider stores
  private val t0_successorMatches = t0_heldHit && t0_heldMeta.p2Valid &&
    endsAt(t0_heldMeta.p2, t0_branch.cfiPosition, t0_branch.attribute) &&
    t0_heldMeta.p2.nextPcLow === getEntryNextPc(t0_nextPc)

  private val t0_keptP2 = WireInit(t0_heldMeta.p2)
  t0_keptP2.counter := t0_heldMeta.p2.counter.getUpdate(true.B)

  private val t0_successor = Wire(new PtageBlock)
  t0_successor.cfiPosition := t0_branch.cfiPosition
  t0_successor.attribute   := t0_branch.attribute
  t0_successor.nextPcLow   := getEntryNextPc(t0_nextPc)
  // a second block that replaces a different one starts from a weak counter, like any block installed afresh
  t0_successor.counter := Mux(
    t0_writeFresh || !t0_successorMatches,
    weakCounter(t0_branch.taken),
    t0_heldMeta.p2.counter.getUpdate(t0_branch.taken)
  )

  t0_entry.p2Valid := t0_continuesPending || t0_heldPairConfirmed
  t0_entry.p2      := Mux(t0_heldPairConfirmed, t0_keptP2, t0_successor)

  // A held pair rises when the entry stays right about its first block and the next group is the second block it
  // stores; anything else starts the count again. A pair that was put out keeps whatever the backend made of it.
  private val t0_confNext =
    Mux(t0_strengthen && t0_continuesPending && t0_successorMatches, confInc(t0_heldMeta.p2Conf), 0.U)

  private val t1_write = RegInit(0.U.asTypeOf(Valid(new PtageTrainWrite)))
  // The held group is dropped on a redirect. Its write is too, or it could restore a confidence that a misprediction
  // clears.
  t1_write.valid := t0_write && !io.redirect
  when(t0_valid && pending.valid) {
    t1_write.bits.table      := t0_writeTable
    t1_write.bits.bank       := t0_heldMeta.bankIdx
    t1_write.bits.setIdx     := t0_heldMeta.setIdx(t0_writeTable)
    t1_write.bits.entry      := t0_entry
    t1_write.bits.fresh      := t0_writeFresh
    t1_write.bits.markEarned := t0_markEarned
    t1_write.bits.conf.valid := !t0_heldPairConfirmed
    t1_write.bits.conf.bits  := t0_confNext
  }

  /* *** t1: hand the write to the banks, update the marks and the confidence ***
   * The write buffer inside a bank is the drain stage: it takes the request now and lands it on a cycle whose bank is
   * not busy serving a prediction.
   */
  banks.zipWithIndex.foreach { case (tableBanks, t) =>
    tableBanks.zipWithIndex.foreach { case (bank, b) =>
      bank.io.writeReq.valid       := t1_write.valid && t1_write.bits.table === t.U && t1_write.bits.bank === b.U
      bank.io.writeReq.bits.setIdx := t1_write.bits.setIdx
      bank.io.writeReq.bits.entry  := t1_write.bits.entry
    }
  }

  // The mark belongs to the place rather than to the entry, so an entry installed afresh loses the one its place held.
  private val t1_mark = usefulMarks(t1_write.bits.table)(t1_write.bits.bank)(t1_write.bits.setIdx)
  when(t1_write.valid) {
    when(t1_write.bits.fresh)(t1_mark := false.B).elsewhen(t1_write.bits.markEarned)(t1_mark := true.B)
  }

  private val t1_conf = pairConf(t1_write.bits.table)(t1_write.bits.bank)(t1_write.bits.setIdx)
  when(t1_write.valid && t1_write.bits.conf.valid)(t1_conf := t1_write.bits.conf.bits)
  // the backend's verdict wins over a pairing update to the same entry in the same cycle
  private val outcome     = io.pairOutcome.bits
  private val outcomeConf = pairConf(outcome.tag.table)(outcome.tag.bankIdx)(outcome.tag.setIdx)
  when(io.pairOutcome.valid) {
    outcomeConf := Mux(outcome.correct, confInc(outcomeConf), 0.U)
  }

  /* *** letting the marks go ***
   * Count sustained allocation pressure rather than a run of bad luck: up when an allocation found nowhere to go,
   * down when one succeeded. When the count says the tables have been full of marked entries for long enough, drop
   * every mark at once, the one being written this cycle included, and let the entries that still deserve one earn it
   * again. Clearing the count on every success instead would never let it reach the limit, since successes and
   * refusals interleave.
   */
  private val usefulResetCnt = RegInit(PtageUsefulResetCounter.Zero)
  private val t0_usefulReset = t0_valid && t0_allocRefused && usefulResetCnt.isSaturatePositive

  when(t0_usefulReset) {
    usefulResetCnt.resetZero()
    usefulMarks.foreach(_.foreach(_.foreach(_ := false.B)))
  }.elsewhen(t0_valid && t0_allocRefused) {
    usefulResetCnt.selfIncrease()
  }.elsewhen(t0_valid && t0_allocate) {
    usefulResetCnt.selfDecrease()
  }

  /* *** perf counters *** */
  XSPerfAccumulate("lookup_not_entangled", s1_fire && !s1_entangled)
  XSPerfAccumulate("pred_hit", s1_fire && s1_p1Usable)
  XSPerfAccumulate("pred_miss", s1_fire && !s1_p1Usable)
  XSPerfAccumulate("pred_two_blocks", s1_fire && s1_p2Usable)
  XSPerfAccumulate("pair_offered", s1_fire && s1_p2Offered)
  XSPerfAccumulate("pair_not_confident", s1_fire && s1_p2Offered && !s1_pairConfident)
  XSPerfHistogram("pair_conf_at_offer", s1_providerConf, s1_fire && s1_p2Offered, 0, PairConfThreshold + 1)
  Seq.tabulate(NumTables)(t =>
    XSPerfAccumulate(s"provider_table_$t", s1_fire && s1_provider.valid && s1_provider.bits === t.U)
  )

  XSPerfAccumulate("train_event", t0_valid)
  XSPerfAccumulate("train_not_entangled", t0_valid && !t0_meta.entangled)
  XSPerfAccumulate("train_paired", t0_valid && t0_continuesPending)
  XSPerfAccumulate("train_p2_kept", t0_write && t0_heldPairConfirmed)
  XSPerfAccumulate("train_p2_dropped", t0_write && t0_heldMeta.p2Valid && !t0_entry.p2Valid)
  XSPerfAccumulate("train_strengthen", t0_valid && t0_strengthen)
  XSPerfAccumulate("train_correct", t0_valid && t0_correct)
  XSPerfAccumulate("train_allocate", t0_valid && t0_allocate)
  XSPerfAccumulate("train_allocate_evicted", t0_valid && t0_allocate && t0_heldMeta.validVec(t0_allocSel.bits))
  XSPerfAccumulate("train_no_table_free", t0_valid && t0_allocRefused)
  XSPerfAccumulate(
    "train_right_exit_wrong_target",
    t0_valid && pending.valid && t0_heldExitMatches && t0_heldMeta.p1.nextPcLow =/= t0_heldNextPcLow
  )
  (0 until NumTables).foreach { t =>
    XSPerfAccumulate(s"train_allocate_table_$t", t0_valid && t0_allocate && t0_allocSel.bits === t.U)
  }
  XSPerfAccumulate("useful_mark_earned", t1_write.valid && t1_write.bits.markEarned)
  XSPerfAccumulate("useful_reset", t0_usefulReset)

  XSPerfAccumulate("pair_conf_raise", t1_write.valid && t1_write.bits.conf.valid && t1_write.bits.conf.bits =/= 0.U)
  XSPerfAccumulate("pair_conf_clear", t1_write.valid && t1_write.bits.conf.valid && t1_write.bits.conf.bits === 0.U)
  XSPerfAccumulate("pair_conf_backend_raise", io.pairOutcome.valid && outcome.correct)
  XSPerfAccumulate("pair_conf_backend_clear", io.pairOutcome.valid && !outcome.correct)
}
