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

package xiangshan.frontend.bpu.history.phr

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility.XSError
import utility.XSPerfAccumulate
import utility.XSWarn
import xiangshan.frontend.PrunedAddr
import xiangshan.frontend.bpu.Train

// PHR: Predicted History Register
class Phr(implicit p: Parameters) extends PhrModule with HasPhrParameters with Helpers {
  class PhrIO(implicit p: Parameters) extends PhrBundle with HasPhrParameters {
    val s0_foldedPhr: PhrAllFoldedHistories = Output(new PhrAllFoldedHistories(AllFoldedHistoryInfo))
    val s1_foldedPhr: PhrAllFoldedHistories = Output(new PhrAllFoldedHistories(AllFoldedHistoryInfo))
    // the meta each later block of the s1 group starts from, so a redirect inside that block can rebuild its history
    val s1_laterPhrMeta: Vec[PhrMeta]          = Output(Vec(MaxPredictionNum - 1, new PhrMeta))
    // the folded history each later block of the s1 group starts from, for a lookup made at that block
    val s1_laterFoldedPhr: Vec[PhrAllFoldedHistories] =
      Output(Vec(MaxPredictionNum - 1, new PhrAllFoldedHistories(AllFoldedHistoryInfo)))
    val s2_foldedPhr:    PhrAllFoldedHistories = Output(new PhrAllFoldedHistories(AllFoldedHistoryInfo))
    val s3_foldedPhr:    PhrAllFoldedHistories = Output(new PhrAllFoldedHistories(AllFoldedHistoryInfo))
    val phr:             UInt                  = Output(UInt(PhrHistoryLength.W))
    val phrMeta:         PhrMeta               = Output(new PhrMeta)
    val train:           PhrUpdate             = Input(new PhrUpdate)    // redirect from backend
    val s1Train:         S1Train               = Input(new S1Train)
    val commit:          Valid[Train]          = Input(Valid(new Train)) // trian bp data from reslove
    val oldFoldedPhr:    PhrAllFoldedHistories = Output(new PhrAllFoldedHistories(AllFoldedHistoryInfo))
    val trainFoldedPhr:  PhrAllFoldedHistories = Output(new PhrAllFoldedHistories(AllFoldedHistoryInfo))
    val toFastPhr:       PhrToFastPhr          = Output(new PhrToFastPhr)
  }
  val io: PhrIO = IO(new PhrIO)

  private val phr    = RegInit(0.U.asTypeOf(Vec(PhrHistoryLength, Bool())))
  private val phrPtr = RegInit(0.U.asTypeOf(new PhrPtr))

  // s1Train, s2 override and s3 override commit to the physical PHR one
  // cycle later. A redirect cancels any pending write; either override also
  // cancels pending writes from s1.
  private val pendingValid = RegInit(false.B)
  // what the pending update writes over the newest bits
  private val pendingBits = RegInit(0.U(TokenWidth.W))
  // how many taken blocks past the first it carries, which decides how many of those bits it actually rewrites
  private val pendingExtraBlocks = RegInit(0.U(log2Up(MaxPredictionNum).W))

  /** The bits an update rewrites: one whole path hash, plus one Shamt for every taken block beyond the first.
    *
    * Everything above that is history the pointer advance already places correctly, so rewriting it would put back a
    * value derived from the shifted window rather than leaving the window alone. A group that carried one block would
    * then move the history differently from a predictor that can only ever produce one block, even though the two saw
    * the same block.
    */
  private def writeMaskFor(extraBlocks: UInt): UInt =
    VecInit(Seq.tabulate(TokenWidth) { i =>
      if (i < PathHashWidth) true.B else extraBlocks > ((i - PathHashWidth) / Shamt).U
    }).asUInt

  // Read PHR through the logical view, including pending-write bypass.
  private def getPhr(ptr: PhrPtr): UInt =
    (Cat(phr.asUInt, phr.asUInt) >> (ptr.value + 1.U))(PhrHistoryLength - 1, 0)

  private def getRedirectPhr(phrMeta: PhrMeta): UInt = {
    val redirectErrorPhr = getPhr(phrMeta.phrPtr)
    Cat(redirectErrorPhr(PhrHistoryLength - 1, PathHashHighWidth), phrMeta.phrLowBits)
  }

  private val oldPhrValue = getPhr(phrPtr)
  // An update rewrites its own width of newest bits and re-indexes the rest, so bypassing it substitutes exactly the
  // bits it wrote and leaves the rest of the window standing.
  private val pendingWriteMask = writeMaskFor(pendingExtraBlocks)
  private val pendingPhrValue = Mux(
    pendingValid,
    Cat(
      oldPhrValue(PhrHistoryLength - 1, TokenWidth),
      (pendingBits & pendingWriteMask) | (oldPhrValue(TokenWidth - 1, 0) & (~pendingWriteMask).asUInt)
    ),
    oldPhrValue
  )

  /*
   * PHR train from redirect/s2_prediction/s3_prediction
   */

  private val s0_stall = io.train.s0_stall
  private val s1_valid = io.s1Train.valid
  private val s0_fire  = io.train.stageCtrl.s0_fire
  private val s1_fire  = io.train.stageCtrl.s1_fire
  private val s2_fire  = io.train.stageCtrl.s2_fire
  private val s3_fire  = io.train.stageCtrl.s3_fire

  private val histFoldedPhr = WireInit(0.U.asTypeOf(new PhrAllFoldedHistories(AllFoldedHistoryInfo))) // for diff
  private val s0_foldedPhr  = WireInit(0.U.asTypeOf(new PhrAllFoldedHistories(AllFoldedHistoryInfo)))
  private val s0_foldedPhrReg =
    RegEnable(s0_foldedPhr, 0.U.asTypeOf(new PhrAllFoldedHistories(AllFoldedHistoryInfo)), !s0_stall)
  private val s1_foldedPhrReg =
    RegEnable(s0_foldedPhr, 0.U.asTypeOf(new PhrAllFoldedHistories(AllFoldedHistoryInfo)), s0_fire)
  private val s2_foldedPhrReg =
    RegEnable(s1_foldedPhrReg, 0.U.asTypeOf(new PhrAllFoldedHistories(AllFoldedHistoryInfo)), s1_fire)
  private val s3_foldedPhrReg =
    RegEnable(s2_foldedPhrReg, 0.U.asTypeOf(new PhrAllFoldedHistories(AllFoldedHistoryInfo)), s2_fire)

  private val s0_phrPtr = WireInit(0.U.asTypeOf(new PhrPtr))
  private val s1_phrPtr = RegEnable(s0_phrPtr, 0.U.asTypeOf(new PhrPtr), s0_fire)

  private val phrValue      = pendingPhrValue
  private val s1_phrLowBits = pendingPhrValue(PathHashHighWidth - 1, 0)
  private val s1_phrMeta    = WireInit(0.U.asTypeOf(new PhrMeta))
  s1_phrMeta.phrPtr     := s1_phrPtr
  s1_phrMeta.phrLowBits := s1_phrLowBits
  s1_phrMeta.predFoldedHist.foreach(_ := s1_foldedPhrReg)
  private val s2_phrMeta = RegEnable(s1_phrMeta, 0.U.asTypeOf(new PhrMeta), s1_fire)
  private val s3_phrMeta = RegEnable(s2_phrMeta, 0.U.asTypeOf(new PhrMeta), s2_fire)

  private val redirectData    = WireInit(0.U.asTypeOf(new PhrUpdateData))
  private val s2_overrideData = Wire(new PhrUpdateData)
  private val s3_overrideData = Wire(new PhrUpdateData)
  s2_overrideData.fromUpdateStage(io.train.s2)
  s3_overrideData.fromUpdateStage(io.train.s3)
  private val s2_override = s2_overrideData.valid
  private val s3_override = s3_overrideData.valid

  private val redirectS0PhrPtr     = WireInit(0.U.asTypeOf(new PhrPtr))
  private val redirectS0PhrLowBits = WireInit(0.U(PathHashHighWidth.W))
  private val redirectS0FoldedPhr  = WireInit(0.U.asTypeOf(new PhrAllFoldedHistories(AllFoldedHistoryInfo)))
  private val redirectUpdate       = WireInit(0.U.asTypeOf(new PhrUpdateResult))
  private val s2S0PhrPtr           = WireInit(0.U.asTypeOf(new PhrPtr))
  private val s2S0PhrLowBits       = WireInit(0.U(PathHashHighWidth.W))
  private val s2S0FoldedPhr        = WireInit(0.U.asTypeOf(new PhrAllFoldedHistories(AllFoldedHistoryInfo)))
  private val s2Update             = WireInit(0.U.asTypeOf(new PhrUpdateResult))
  private val s3S0PhrPtr           = WireInit(0.U.asTypeOf(new PhrPtr))
  private val s3S0PhrLowBits       = WireInit(0.U(PathHashHighWidth.W))
  private val s3S0FoldedPhr        = WireInit(0.U.asTypeOf(new PhrAllFoldedHistories(AllFoldedHistoryInfo)))
  private val s3Update             = WireInit(0.U.asTypeOf(new PhrUpdateResult))
  private val s1S0PhrPtr           = WireInit(0.U.asTypeOf(new PhrPtr))
  private val s1S0PhrLowBits       = WireInit(0.U(PathHashHighWidth.W))
  private val s1S0FoldedPhr        = WireInit(0.U.asTypeOf(new PhrAllFoldedHistories(AllFoldedHistoryInfo)))
  private val redirectPhr          = WireInit(0.U(PhrHistoryLength.W))

  // Organize the input data into the structure required for PHR updates

  redirectData.valid   := io.train.redirect.valid
  redirectData.taken   := io.train.redirect.bits.taken
  redirectData.cfiPc   := io.train.redirect.bits.cfiPc.unGuard
  redirectData.target  := io.train.redirect.bits.target.unGuard
  redirectData.phrMeta := io.train.redirect.bits.meta.phr

  // s1 commits a whole prediction group, and the path history advances once per taken block. Each block contributes
  // its path hash, block i+1's sitting Shamt above block i's, which composes the group into one token: the bits to
  // XOR over the shifted history.
  private val s1_blockTaken = VecInit(io.s1Train.blocks.map(b => b.valid && b.bits.taken))
  private val s1_blockHash = VecInit(io.s1Train.blocks.zip(io.s1Train.blockStartPc).map { case (b, pc) =>
    pathHash(getCfiPcFromPosition(pc, b.bits.cfiPosition), b.bits.target.unGuard)
  })
  private val s1_numTaken = PopCount(s1_blockTaken)
  private val s1_token = io.s1Train.blocks.indices.foldLeft(0.U(TokenWidth.W)) { (acc, i) =>
    Mux(s1_blockTaken(i), ((acc << Shamt).asUInt ^ s1_blockHash(i))(TokenWidth - 1, 0), acc)
  }
  // one-hot over how many blocks the group advances by, so every shift below is a fixed one
  private val s1_insOH = Seq.tabulate(MaxPredictionNum + 1)(n => s1_numTaken === n.U)

  // whether the group moved the history at all; a group of purely not-taken blocks leaves it alone
  private val s1_groupTaken = s1_blockTaken.reduce(_ || _)

  // Compute all ShiftBits values and the high bits of the hash
  private val redirectHashComponents = getPathHashComponents(redirectData.cfiPc, redirectData.target)
  private val s2HashComponents       = getPathHashComponents(s2_overrideData.cfiPc, s2_overrideData.target)
  private val s3HashComponents       = getPathHashComponents(s3_overrideData.cfiPc, s3_overrideData.target)

  private val redirectShiftBits = redirectHashComponents._1
  private val redirectHashHigh  = redirectHashComponents._2
  private val s2ShiftBits       = s2HashComponents._1
  private val s2HashHigh        = s2HashComponents._2
  private val s3ShiftBits       = s3HashComponents._1
  private val s3HashHigh        = s3HashComponents._2

  // Compute all phrPtr and phrLowBits for updates
  redirectUpdate := getUpdatePtrs(redirectData, redirectHashHigh)
  s2Update       := getUpdatePtrs(s2_overrideData, s2HashHigh)
  s3Update       := getUpdatePtrs(s3_overrideData, s3HashHigh)

  redirectS0PhrPtr     := redirectUpdate.phrPtr
  redirectS0PhrLowBits := redirectUpdate.phrLowBits
  s2S0PhrPtr           := s2Update.phrPtr
  s2S0PhrLowBits       := s2Update.phrLowBits
  s3S0PhrPtr           := s3Update.phrPtr
  s3S0PhrLowBits       := s3Update.phrLowBits
  // The pointer and low bits after s1's history advances by insOH's count of taken blocks: the pointer moves once per
  // taken block, and the low bits become the shifted old ones XOR the token. Reconstructing a history from a meta
  // undoes exactly this, so a meta built any other way describes a history the lookup never saw.
  private def s1AdvancedPtr(insOH: Seq[Bool]): PhrPtr =
    Mux1H(insOH, Seq.tabulate(insOH.length)(n => s1_phrPtr - (n * Shamt).U))
  private def s1AdvancedLowBits(insOH: Seq[Bool], token: UInt): UInt =
    advanceWindow(s1_phrLowBits, token, insOH, PathHashHighWidth)

  s1S0PhrPtr     := s1AdvancedPtr(s1_insOH)
  s1S0PhrLowBits := s1AdvancedLowBits(s1_insOH, s1_token)

  phrPtr := MuxCase(
    phrPtr,
    Seq(
      redirectData.valid -> redirectS0PhrPtr,
      s3_override        -> s3S0PhrPtr,
      s2_override        -> s2S0PhrPtr,
      s1_valid           -> s1S0PhrPtr
    )
  )
  s0_phrPtr := MuxCase(
    phrPtr,
    Seq(
      redirectData.valid -> redirectS0PhrPtr,
      s3_override        -> s3S0PhrPtr,
      s2_override        -> s2S0PhrPtr,
      s1_valid           -> s1S0PhrPtr
    )
  )

  redirectPhr := getRedirectPhr(redirectData.phrMeta)
  redirectS0FoldedPhr := getNextFoldedPhr(
    redirectData,
    computeAllFoldedPhr(redirectPhr),
    redirectPhr,
    redirectHashHigh,
    redirectShiftBits
  )

  private val s2_oldestBits = Wire(new PhrAllFoldedHistoryOldestBits(AllFoldedHistoryInfo))
  private val s2_phr        = getRedirectPhr(s2_phrMeta)
  s2_oldestBits.read(VecInit(s2_phr.asBools), s2_phrMeta.phrPtr)
  private val s3_oldestBits =
    RegEnable(s2_oldestBits, 0.U.asTypeOf(new PhrAllFoldedHistoryOldestBits(AllFoldedHistoryInfo)), s2_fire)

  XSError(
    s2_fire && s2_override && s2_phrMeta.asUInt =/= io.train.s2.phrMeta.asUInt,
    "s2_phrMeta mismatch!\n"
  )
  XSError(
    s3_fire && s3_override && s3_phrMeta.asUInt =/= io.train.s3.phrMeta.asUInt,
    "s3_phrMeta mismatch!\n"
  )

  s2S0FoldedPhr := getNextFoldedPhr(
    s2_overrideData,
    s2_oldestBits,
    s2_foldedPhrReg,
    s2HashHigh,
    s2ShiftBits
  )

  s3S0FoldedPhr := getNextFoldedPhr(
    s3_overrideData,
    s3_oldestBits,
    s3_foldedPhrReg,
    s3HashHigh,
    s3ShiftBits
  )

  private val s3S0FoldedPhrTest = getNextFoldedPhr(
    s3_overrideData,
    s3_foldedPhrReg,
    getRedirectPhr(s3_overrideData.phrMeta),
    s3HashHigh,
    s3ShiftBits
  )
  XSError(
    s3_fire && s3_override && s3S0FoldedPhr.asUInt =/= s3S0FoldedPhrTest.asUInt,
    "s3 next folded PHR logic has inconsistency between two implementations!\n"
  )

  private val s1_oldestBits = Wire(new PhrAllFoldedHistoryOldestBits(AllFoldedHistoryInfo))
  s1_oldestBits.read(VecInit(pendingPhrValue.asBools), s1_phrPtr)
  private val s1_oldestBitsVec = s1_oldestBits.hist.map(_.bits)
  s1S0FoldedPhr := foldGroup(s1_foldedPhrReg, s1_oldestBitsVec, s1_token, s1_insOH)

  // The history as it stands where each later block of the s1 group starts: the same advance, stopped after the
  // blocks before it. A block exists only if every block before it was taken, so block n starts exactly n taken
  // blocks into the group and the advance is a fixed one.
  io.s1_laterPhrMeta.zipWithIndex.foreach { case (meta, i) =>
    val n     = i + 1
    val insOH = Seq.tabulate(MaxPredictionNum + 1)(k => (k == n).B)
    val prefix = s1_blockHash.take(n).foldLeft(0.U(TokenWidth.W))((acc, hash) =>
      ((acc << Shamt).asUInt ^ hash)(TokenWidth - 1, 0)
    )
    // the pointer and low bits that go with it, moved on exactly as an update would move them
    meta.phrPtr     := s1AdvancedPtr(insOH)
    meta.phrLowBits := s1AdvancedLowBits(insOH, prefix)
    io.s1_laterFoldedPhr(i) := foldGroup(s1_foldedPhrReg, s1_oldestBitsVec, prefix, insOH)
    meta.predFoldedHist.foreach(_ := io.s1_laterFoldedPhr(i))
  }

  // Every update is the same shape: shift the history by one Shamt per taken block and XOR the group's token over
  // the newest bits. A correction that lands on a not-taken block shifts nothing and simply restores the low bits its
  // meta carried. A correction always speaks for a single block, so its token is one path hash wide.
  private def writeBitsFor(base: UInt, taken: Bool, hash: UInt): UInt =
    Mux(taken, ((base << Shamt).asUInt ^ hash)(TokenWidth - 1, 0), base(TokenWidth - 1, 0))

  private val redirectWriteBits =
    writeBitsFor(redirectPhr, redirectData.taken, Cat(redirectHashHigh, redirectShiftBits))
  private val s2WriteBits =
    writeBitsFor(getRedirectPhr(s2_overrideData.phrMeta), s2_overrideData.taken, Cat(s2HashHigh, s2ShiftBits))
  private val s3WriteBits =
    writeBitsFor(getRedirectPhr(s3_overrideData.phrMeta), s3_overrideData.taken, Cat(s3HashHigh, s3ShiftBits))
  private val s1WriteBits = advanceWindow(pendingPhrValue(TokenWidth - 1, 0), s1_token, s1_insOH, TokenWidth)

  private val s1UpdateWins = s1_valid && s1_groupTaken && !redirectData.valid && !s3_override && !s2_override
  private val s2UpdateWins = s2_override && !redirectData.valid && !s3_override
  private val s3UpdateWins = s3_override && !redirectData.valid
  pendingValid := s3UpdateWins || s2UpdateWins || s1UpdateWins
  when(s3UpdateWins) {
    pendingBits        := s3WriteBits
    pendingExtraBlocks := 0.U
  }.elsewhen(s2UpdateWins) {
    pendingBits        := s2WriteBits
    pendingExtraBlocks := 0.U
  }.elsewhen(s1UpdateWins) {
    pendingBits        := s1WriteBits
    pendingExtraBlocks := Mux1H(s1_insOH, Seq.tabulate(MaxPredictionNum + 1)(n => math.max(n - 1, 0).U))
  }

  private val phrWriteValid = redirectData.valid || pendingValid
  private val phrWritePtr   = Mux(redirectData.valid, s0_phrPtr, phrPtr)
  private val phrWriteBits  = Mux(redirectData.valid, redirectWriteBits, pendingBits)
  // a redirect carries a single block, so it reaches one path hash; a group reaches as far as its taken blocks took it
  private val phrWriteMask = writeMaskFor(Mux(redirectData.valid, 0.U, pendingExtraBlocks))
  when(phrWriteValid) {
    for (i <- 0 until TokenWidth) {
      when(phrWriteMask(i)) {
        phr((phrWritePtr + (i + 1).U).value) := phrWriteBits(i)
      }
    }
  }

  /*
   * PHR folded history select
   */
  s0_foldedPhr := MuxCase(
    s0_foldedPhrReg,
    Seq(
      redirectData.valid          -> redirectS0FoldedPhr,
      s3_override                 -> s3S0FoldedPhr,
      s2_override                 -> s2S0FoldedPhr,
      (s1_valid && s1_groupTaken) -> s1S0FoldedPhr
    )
  )

  AllFoldedHistoryInfo.foreach { info =>
    histFoldedPhr.getHistWithInfo(info).foldedHist :=
      computeFoldedHist(phrValue, info.FoldedLength)(info.HistoryLength)
  }

  /*
   * bpu training folded phr compute
   */
  private val bpTrainValid  = io.commit.valid
  private val bpTrain       = io.commit.bits
  private val predictHist   = getRedirectPhr(bpTrain.meta.phr)
  private val metaPhrFolded = WireInit(0.U.asTypeOf(new PhrAllFoldedHistories(AllFoldedHistoryInfo)))
  AllFoldedHistoryInfo.foreach { info =>
    metaPhrFolded.getHistWithInfo(info).foldedHist :=
      computeFoldedHist(predictHist, info.FoldedLength)(info.HistoryLength)
  }
  private val oldFoldedPhr = MuxCase(
    s1_foldedPhrReg,
    Seq(
      redirectData.valid -> computeAllFoldedPhr(redirectPhr),
      s3_override        -> s3_foldedPhrReg,
      s2_override        -> s2_foldedPhrReg,
      s1_valid           -> s1_foldedPhrReg
    )
  )

  // The history a redirect restarts from. getRedirectPhr rebuilds the mispredicting block's own start history, so
  // that block's resolved outcome still has to be applied on top: a taken block shifts its path bits in and folds
  // its hash into the low bits, while a not-taken one only refreshes the low bits, which getRedirectPhr already did.
  io.toFastPhr.redirectPhr := Mux(
    redirectData.taken,
    Cat(redirectPhr(PhrHistoryLength - 1 - Shamt, PathHashHighWidth), redirectS0PhrLowBits, redirectShiftBits),
    redirectPhr
  )
  // a not-taken block leaves the history alone, so it contributes nothing to fold in
  io.toFastPhr.s1Token    := s1_token
  io.toFastPhr.s1NumTaken := s1_numTaken
  io.toFastPhr.s2PathHash := Mux(s2_overrideData.taken, Cat(s2HashHigh, s2ShiftBits), 0.U)
  io.toFastPhr.s3PathHash := Mux(s3_overrideData.taken, Cat(s3HashHigh, s3ShiftBits), 0.U)
  io.toFastPhr.debug_phr  := phrValue

  io.phrMeta        := s1_phrMeta
  io.phr            := phr.asUInt
  io.s0_foldedPhr   := s0_foldedPhr
  io.s1_foldedPhr   := s1_foldedPhrReg
  io.s2_foldedPhr   := s2_foldedPhrReg
  io.s3_foldedPhr   := s3_foldedPhrReg
  io.trainFoldedPhr := metaPhrFolded
  io.oldFoldedPhr   := oldFoldedPhr

  // TODO: Currently unavailable，waiting for ftq commit info
  // commit time phr checker
  if (EnableCommitGHistDiff) {
    val commitValid   = RegNext(io.commit.valid)
    val commit        = RegEnable(io.commit.bits, io.commit.valid)
    val commitHist    = RegInit(0.U.asTypeOf(Vec(PhrHistoryLength, Bool())))
    val commitHistPtr = RegInit(0.U.asTypeOf(new PhrPtr))

    // FIXME: getPhr logic has changed
    def getCommitHist(ptr: PhrPtr): UInt =
      (Cat(commitHist.asUInt, commitHist.asUInt) >> (ptr.value + 1.U))(PhrHistoryLength - 1, 0)

    def shiftCommitBits(pc: PrunedAddr): UInt =
      (((pc >> 1) ^ (pc >> 3)) ^ ((pc >> 5) ^ (pc >> 7)))(Shamt - 1, 0)

    val commitTaken = commit.branches(0).bits.taken
    val commitTakenPc = Mux(
      commitValid && commit.branches(0).bits.mispredict.asBools.reduce(_ || _),
      commit.startPc,
      getCfiPcFromPosition(commit.startPc, commit.branches(0).bits.cfiPosition)
    )
    val commitShiftBits = shiftCommitBits(commitTakenPc)

    when(commitValid && commitTaken) {
      commitHist(commitHistPtr.value)         := commitShiftBits(1)
      commitHist((commitHistPtr - 1.U).value) := commitShiftBits(0)
      commitHistPtr                           := commitHistPtr - 2.U
    }

    val commitTrueHist         = getCommitHist(commitHistPtr)
    val commitFDiffPredictFVec = WireInit(0.U.asTypeOf(Vec(AllFoldedHistoryInfo.size, Bool())))
    AllFoldedHistoryInfo.zipWithIndex foreach { case (info, i) =>
      val commitTrueFHist = computeFoldedHist(commitTrueHist, info.FoldedLength)(info.HistoryLength)
      val predictFHist    = computeFoldedHist(predictHist, info.FoldedLength)(info.HistoryLength)
      commitFDiffPredictFVec(i) := commitTrueFHist =/= predictFHist
      XSWarn(
        commitValid && commitFDiffPredictFVec(i),
        p"predict time ghist: ${predictFHist} is different from commit time: ${commitTrueFHist}\n"
      )
    }
    val predictFHist_diff_commitTrueFHist = commitValid && commitFDiffPredictFVec.reduce(_ || _)
    val predictHist_diff_commitHist =
      commitValid && predictHist(MaxHistLens - 1, 0) =/= commitTrueHist(MaxHistLens - 1, 0)
    val histFolded_diff_s0Folded = histFoldedPhr.asUInt =/= s0_foldedPhrReg.asUInt
    when(s0_fire) {
      assert(
        !histFolded_diff_s0Folded,
        f"The history of on-site folding is inconsistent with the updated results of folding history"
      )
    }

    XSPerfAccumulate(f"predictFHist_diff_commitTrueFHist", predictFHist_diff_commitTrueFHist)
    XSPerfAccumulate(f"predictHist_diff_commitHist", predictHist_diff_commitHist)
  }

  if (io.commit.bits.meta.phr.predFoldedHist.isDefined) {
    val debug_predFoldedHist = io.commit.bits.meta.phr.predFoldedHist.get
    require(
      debug_predFoldedHist.hist.length == metaPhrFolded.hist.length,
      "pred folded hist length mismatch"
    )
    val predictFHist_diff_trainFHist = io.commit.valid && debug_predFoldedHist.asUInt =/= metaPhrFolded.asUInt
    XSPerfAccumulate(f"predictFHist_diff_trainFHist", predictFHist_diff_trainFHist)
  }

  // TODO: remove dontTouch
  dontTouch(phrValue)
  dontTouch(histFoldedPhr)
}
