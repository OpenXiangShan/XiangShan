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

package xiangshan.frontend.bpu.history.commonhr

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility.XSError
import xiangshan.frontend.Pc
import xiangshan.frontend.bpu.StageCtrl

class CommonHR(implicit p: Parameters) extends CommonHRModule with Helpers {
  class CommonHRIO extends CommonHRBundle {
    val stageCtrl:      StageCtrl           = Input(new StageCtrl)
    val s1_imliTaken:   Bool                = Input(Bool())
    val s2Update:       S2Update            = Input(new S2Update)
    val s3Update:       Update              = Input(new Update)
    val redirect:       CommonHRRedirect    = Input(new CommonHRRedirect)
    val s0_imli:        UInt                = Output(UInt(ImliHistoryLength.W))
    val s0_commonHR:    CommonHREntry       = Output(new CommonHREntry)
    val s3DedupHitMask: Vec[Bool]           = Output(Vec(NumBtbResultEntries, Bool()))
    val s3ResolveMeta:  CommonHRResolveMeta = Output(new CommonHRResolveMeta)
    val s3RedirectHR:   CommonHREntry       = Output(new CommonHREntry)

    val s0_startPc: Option[Pc] = Some(Input(Pc())) // for debug
  }
  val io = IO(new CommonHRIO)

  // stage ctrl
  private val s0_fire = io.stageCtrl.s0_fire
  private val s1_fire = io.stageCtrl.s1_fire
  private val s2_fire = io.stageCtrl.s2_fire

  private val s2_override = io.s2Update.isOverride
  private val s3_override = io.s3Update.isOverride

  // common history register
  private val s0_imli                = WireInit(0.U(ImliHistoryLength.W))
  private val s1_imli                = RegEnable(s0_imli, s0_fire)
  private val s2_imli                = RegEnable(s1_imli, s1_fire)
  private val s3_imli                = RegEnable(s2_imli, s2_fire)
  private val imli                   = RegInit(0.U(ImliHistoryLength.W))
  private val s0_commonHR            = WireInit(0.U.asTypeOf(new CommonHREntry))
  private val s1_commonHR            = RegEnable(s0_commonHR, 0.U.asTypeOf(new CommonHREntry), s0_fire)
  private val s2_commonHR            = RegEnable(s1_commonHR, 0.U.asTypeOf(new CommonHREntry), s1_fire)
  private val s3_commonHR            = RegEnable(s2_commonHR, 0.U.asTypeOf(new CommonHREntry), s2_fire)
  private val commonHR               = RegInit(0.U.asTypeOf(new CommonHREntry))
  private val s3_commonHRResolveMeta = WireInit(0.U.asTypeOf(new CommonHRResolveMeta))

  private val r0_valid    = io.redirect.valid
  private val r1_valid    = RegNext(r0_valid, false.B)
  private val r1_commonHR = WireInit(0.U.asTypeOf(new CommonHREntry))

  /*
   * SC must train with the same history used for its S0 lookup.
   */
  s3_commonHRResolveMeta.valid := s3_commonHR.valid
  s3_commonHRResolveMeta.ghr   := s3_commonHR.ghr
  s3_commonHRResolveMeta.bw    := s3_commonHR.bw
  s3_commonHRResolveMeta.imli  := s3_imli

  io.s0_imli       := s0_imli
  io.s3ResolveMeta := s3_commonHRResolveMeta
  io.s0_commonHR   := s0_commonHR

  private val s2_update     = io.s2Update
  private val s2_prediction = s2_update.prediction
  private val s2_hitMask    = dedupHitPositions(s2_update.condHitMask, s2_update.positions)
  private val s2_numHit     = PopCount(s2_hitMask)
  private val s2_cfiPc      = getCfiPcFromPosition(s2_update.startPc, s2_prediction.cfiPosition)
  private val s2_bwTaken    = isBackwardBranch(s2_cfiPc, s2_prediction.target.unGuard)

  // Precompute shifts and backward bits before TAGE selects the first taken CFI.
  private val s2_shifts = s2_update.positions.zip(s2_update.condHitMask).map { case (pos, isCond) =>
    val numLess = PopCount(s2_update.positions.zip(s2_hitMask).map { case (otherPos, hit) =>
      hit && otherPos < pos
    })
    // The selected CFI is excluded from numLess, so the sum fits in its width.
    numLess + isCond.asUInt
  }
  private val s2_backwardCond = s2_update.positions.zipWithIndex.map { case (pos, i) =>
    val cfiPc = getCfiPcFromPosition(s2_update.startPc, pos)
    s2_update.condHitMask(i) && isBackwardBranch(cfiPc, s2_update.targets(i))
  }
  private val s2_firstTaken = s2_update.firstTakenBranchOH
  private val s2_shift      = Mux1H(s2_firstTaken.toSeq :+ !s2_prediction.taken, s2_shifts :+ s2_numHit)
  private val s2_ghrBit     = Mux1H(s2_firstTaken, s2_update.condHitMask)
  private val s2_bwBit      = Mux1H(s2_firstTaken, s2_backwardCond)

  // S3 overrides leave their own S2 update in history and kill the younger S2 block.
  // A backend redirect flushes S2 in R0, so there is also no S2 update in R1.
  private val s2Advance = s2_fire && !s3_override && !r0_valid && !r1_valid
  private val s2NextHR  = Wire(new CommonHREntry)
  s2NextHR.valid           := true.B
  s2NextHR.predStartPc.get := s2_update.startPc
  s2NextHR.ghr             := (commonHR.ghr << s2_shift)(GhrHistoryLength - 1, 0) | s2_ghrBit.asUInt
  s2NextHR.bw              := (commonHR.bw << s2_shift)(BWHistoryLength - 1, 0) | s2_bwBit.asUInt

  // Save the history immediately before this block's S2 update for redirect.
  // Its S0 lookup may have happened before an older block advanced history.
  io.s3RedirectHR   := RegEnable(commonHR, s2Advance)
  io.s3DedupHitMask := RegEnable(s2_hitMask, s2Advance)

  private val s3_update           = io.s3Update
  private val s3_prediction       = s3_update.prediction
  private val s3_taken            = s3_prediction.taken
  private val s3_firstTakenIsCond = s3_prediction.attribute.isConditional
  private val s3_cfiPc            = getCfiPcFromPosition(s3_update.startPc, s3_prediction.cfiPosition)
  private val s3_bwTaken          = isBackwardBranch(s3_cfiPc, s3_prediction.target.unGuard)

  /*
   * ghr/bw is not involved in prediction during redirect; used here as a placeholder
   */
  private val r0_taken    = io.redirect.taken
  private val r0_isCond   = io.redirect.attribute.isConditional
  private val r0_bwTaken  = isBackwardBranch(io.redirect.cfiPc, io.redirect.target)
  private val r0_commonHR = WireInit(0.U.asTypeOf(new CommonHREntry))
  r0_commonHR.valid           := false.B
  r0_commonHR.predStartPc.get := io.redirect.target
  r0_commonHR.ghr             := io.redirect.meta.ghr
  r0_commonHR.bw              := io.redirect.meta.bw

  /*
   * Perform GHR/BW calculation one cycle after the redirect occurs
   */

  // Redirect metadata already carries a deduplicated conditional hit mask.
  private val r1_redirect      = RegEnable(io.redirect, 0.U.asTypeOf(new CommonHRRedirect), io.redirect.valid)
  private val r1_s0StartPc     = RegEnable(io.s0_startPc.get, 0.U.asTypeOf(Pc()), io.redirect.valid)
  private val r1_metaGhr       = r1_redirect.meta.ghr
  private val r1_metaBW        = r1_redirect.meta.bw
  private val r1_oldPositions  = r1_redirect.meta.position
  private val r1_oldHits       = r1_redirect.meta.hitMask
  private val r1_taken         = r1_redirect.taken
  private val r1_isCond        = r1_redirect.attribute.isConditional
  private val r1_bwTaken       = isBackwardBranch(r1_redirect.cfiPc, r1_redirect.target)
  private val r1_takenPosition = getAlignedInstOffset(r1_redirect.cfiPc)
  private val r1_lessThanPc = r1_oldPositions.zip(r1_oldHits).map {
    case (pos, hit) => hit && (pos < r1_takenPosition)
  } // positions less than redirect branch pc
  private val r1_numLess = PopCount(r1_lessThanPc)
  private val r1_numHit  = PopCount(r1_oldHits)

  r1_commonHR.valid           := false.B
  r1_commonHR.predStartPc.get := r1_s0StartPc
  r1_commonHR.ghr             := getNewHR(r1_metaGhr, r1_numLess, r1_numHit, r1_taken, r1_isCond)(GhrHistoryLength)
  r1_commonHR.bw := getNewHR(r1_metaBW, r1_numLess, r1_numHit, r1_taken, r1_isCond, Option(r1_bwTaken && r1_taken))(
    BWHistoryLength
  )

  dontTouch(r1_valid)
  dontTouch(r1_commonHR)

  /*
   * Directly resume and update commonHR after redirection for debugging
   */
  private val debug_metaGhr      = io.redirect.meta.ghr
  private val debug_metaBW       = io.redirect.meta.bw
  private val debug_oldPositions = io.redirect.meta.position
  private val debug_oldCondHits = VecInit(io.redirect.meta.hitMask.zip(io.redirect.meta.attribute).map {
    case (hit, attr) => hit && attr.isConditional
  })
  private val debug_oldHits       = dedupHitPositions(debug_oldCondHits, debug_oldPositions)
  private val debug_taken         = io.redirect.taken
  private val debug_isCond        = io.redirect.attribute.isConditional
  private val debug_bwTaken       = isBackwardBranch(io.redirect.cfiPc, io.redirect.target)
  private val debug_takenPosition = getAlignedInstOffset(io.redirect.cfiPc)
  private val debug_lessThanPc = debug_oldPositions.zip(debug_oldHits).map {
    case (pos, hit) => hit && (pos < debug_takenPosition)
  } // positions less than redirect branch pc
  private val debug_numLess  = PopCount(debug_lessThanPc)
  private val debug_numHit   = PopCount(debug_oldHits)
  private val debug_commonHR = WireInit(0.U.asTypeOf(new CommonHREntry))
  debug_commonHR.valid           := false.B
  debug_commonHR.predStartPc.get := io.s0_startPc.get
  debug_commonHR.ghr := getNewHR(debug_metaGhr, debug_numLess, debug_numHit, debug_taken, debug_isCond)(
    GhrHistoryLength
  )
  debug_commonHR.bw := getNewHR(
    debug_metaBW,
    debug_numLess,
    debug_numHit,
    debug_taken,
    debug_isCond,
    Option(debug_bwTaken && debug_taken)
  )(
    BWHistoryLength
  )

  private val recoveredHR = WireInit(r1_commonHR)
  recoveredHR.valid := true.B
  when(r1_valid && !r0_valid) {
    commonHR := recoveredHR
  }.elsewhen(s2Advance) {
    commonHR := s2NextHR
  }

  // Preserve the redirect-cycle read gating and bypass the surviving S2 update to S0.
  s0_commonHR := MuxCase(
    0.U.asTypeOf(new CommonHREntry),
    Seq(r0_valid -> r0_commonHR, r1_valid -> r1_commonHR, s0_fire -> Mux(s2Advance, s2NextHR, commonHR))
  )

  // imli update
  private val s2_overrideImliTaken = s2_prediction.taken && s2_bwTaken && s2_prediction.attribute.isConditional

  when(r0_valid) {
    val r0_newImli = Mux(
      r0_taken && r0_bwTaken && r0_isCond,
      Mux(io.redirect.meta.imli.andR, io.redirect.meta.imli, io.redirect.meta.imli + 1.U),
      0.U
    )
    imli    := r0_newImli
    s0_imli := r0_newImli
  }.elsewhen(s3_override) {
    val s3_newImli = Mux(s3_taken && s3_bwTaken && s3_firstTakenIsCond, Mux(s3_imli.andR, s3_imli, s3_imli + 1.U), 0.U)
    imli    := s3_newImli
    s0_imli := s3_newImli
  }.elsewhen(s2_override) {
    val s2_newImli = Mux(
      s2_overrideImliTaken,
      Mux(s2_imli.andR, s2_imli, s2_imli + 1.U),
      0.U
    )
    imli    := s2_newImli
    s0_imli := s2_newImli
  }.elsewhen(s1_fire) {
    val s1_newImli = Mux(io.s1_imliTaken, Mux(s1_imli.andR, s1_imli, s1_imli + 1.U), 0.U)
    imli    := s1_newImli
    s0_imli := s1_newImli
  }.otherwise {
    s0_imli := imli
  }

  private val debugR1CommonHR = RegEnable(debug_commonHR, r0_valid)
  private val diffRedirectHR  = debugR1CommonHR.asUInt =/= r1_commonHR.asUInt
  XSError(r1_valid && diffRedirectHR, "redirect CommonHR mismatch")
  dontTouch(diffRedirectHR)

  if (EnableCommitGHistDiff) {
    val r1_lessThanPcUInt = VecInit(r1_lessThanPc).asUInt
    val ghrUInt           = commonHR.ghr.asUInt
    val bwUInt            = commonHR.bw.asUInt
    dontTouch(s2NextHR)
    dontTouch(r1_numLess)
    dontTouch(r1_commonHR)
    dontTouch(r1_lessThanPcUInt)
    dontTouch(ghrUInt)
    dontTouch(bwUInt)
  }
}
