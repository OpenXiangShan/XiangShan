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

package xiangshan.frontend.bpu

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utils.Duplicate
import utils.EnumUInt
import xiangshan.Resolve
import xiangshan.backend.decode.isa.predecode.PreDecodeInst
import xiangshan.frontend.GuardedPc
import xiangshan.frontend.Pc
import xiangshan.frontend.bpu.abtb.AheadBtbMeta
import xiangshan.frontend.bpu.history.commonhr.CommonHRMeta
import xiangshan.frontend.bpu.history.commonhr.CommonHRResolveMeta
import xiangshan.frontend.bpu.history.phr.PhrMeta
import xiangshan.frontend.bpu.ittage.IttageMeta
import xiangshan.frontend.bpu.mbtb.MainBtbMeta
import xiangshan.frontend.bpu.ras.RasCommitMeta
import xiangshan.frontend.bpu.ras.RasRedirectMeta
import xiangshan.frontend.bpu.sc.ScMeta
import xiangshan.frontend.bpu.tage.TageMeta
import xiangshan.frontend.bpu.utage.MicroTageMeta
import xiangshan.frontend.ftq.ResolveSource

/* *** public const & type *** */
class BranchAttribute extends Bundle {
  val branchType: UInt = BranchAttribute.BranchType()
  val rasAction:  UInt = BranchAttribute.RasAction()

  def isNone:        Bool = branchType === BranchAttribute.BranchType.None
  def isConditional: Bool = branchType === BranchAttribute.BranchType.Conditional
  def isDirect:      Bool = branchType === BranchAttribute.BranchType.Direct
  def isIndirect:    Bool = branchType === BranchAttribute.BranchType.Indirect

  def isOtherIndirect: Bool = isIndirect && rasAction === BranchAttribute.RasAction.None

  // NOTE: maybe we should check branchType === BranchAttribute.BranchType.Direct/Indirect,
  //       but as BranchAttribute.BranchType is declared as private,
  //       we should not able to create attribute with (Conditional, Push) or something like that.
  //       So, just check rasAction should be enough.
  def isCall:          Bool = rasAction === BranchAttribute.RasAction.Push
  def isReturn:        Bool = rasAction === BranchAttribute.RasAction.Pop
  def isReturnAndCall: Bool = rasAction === BranchAttribute.RasAction.PopAndPush

  // hasPop = isPop || isPushAndPop, hasPush = isPush || isPushAndPop
  def hasPop:  Bool = rasAction(BranchAttribute.RasAction.popBit)
  def hasPush: Bool = rasAction(BranchAttribute.RasAction.pushBit)

  def needIttage: Bool = isIndirect && !hasPop

  def =/=(that: BranchAttribute): Bool =
    this.branchType =/= that.branchType || this.rasAction =/= that.rasAction
}

object BranchAttribute {
  object BranchType extends EnumUInt(4) {
    // no branch
    def None: UInt = 0.U(width.W)
    // conditional branches: beq, bne, blt, bge, bltu, bgeu
    def Conditional: UInt = 1.U(width.W)
    // direct branches: j, jal
    def Direct: UInt = 2.U(width.W)
    // indirect branches: jr, jalr
    def Indirect: UInt = 3.U(width.W)
  }
  object RasAction extends EnumUInt(4) {
    def popBit:  Int = 0
    def pushBit: Int = 1
    // no action
    def None: UInt = 0.U(width.W)
    // special indirect branches: return/call, refer to risc-v spec Table3. Return-address stack prediction hints
    // return: jalr with rs1=x1/x5 and rd!=x1/x5
    def Pop: UInt = (1 << popBit).U(width.W)
    // call: jalr with rd=x1/x5 and rs1!=x1/x5; or rd=x1/x5 and rs1=rd. Or jal with rd=x1/x5
    def Push: UInt = (1 << pushBit).U(width.W)
    // return & call: jalr with rd=x1/x5 and rs1=x1/x5 and rs1!=rd
    def PopAndPush: UInt = ((1 << popBit) | (1 << pushBit)).U(width.W)

    def apply(pop: Bool, push: Bool): UInt = push ## pop
  }

  def apply(branchType: UInt, rasAction: UInt, canAssert: Bool = true.B): BranchAttribute = {
    // for some register, we allow X-state on init, so we assert only when canAssert (e.g. stage valid)
    when(canAssert) {
      BranchType.assertLegal(branchType)
      RasAction.assertLegal(rasAction)
    }
    val e = Wire(new BranchAttribute)
    e.branchType := branchType
    e.rasAction  := rasAction
    e
  }

  def decode(inst: UInt, canAssert: Bool = true.B): BranchAttribute = {
    def isRVC(inst: UInt): Bool = inst(1, 0) =/= 3.U

    def isLink(reg: UInt): Bool = reg === 1.U || reg === 5.U

    val branchType = ListLookup(inst, List(BranchType.None), PreDecodeInst.brTable).head

    // for jal/jalr, rd=inst(11, 7)
    // for c.jal/jalr, rd is always x1
    // for c.j/jr, rd is always x0
    // we can use inst(12) (funct4(0)) to distinguish c.jal/c.jalr (=1) and c.j/c.jr (=0)
    val rd = Mux(isRVC(inst), inst(12), inst(11, 7))
    // for jal/jalr, rs=inst(19, 15)
    // for c.jal/jalr, rs=inst(11, 7)
    // for c.j/jr, we don't have rs
    val rs = Mux(isRVC(inst), Mux(branchType === BranchType.Direct, 0.U, inst(11, 7)), inst(19, 15))

    // refer to risc-v spec Table3. Return-address stack prediction hints
    val hasPush =
      // we do not support RV32C here, and in RV64C, c.jal should be decoded as c.addiw, so we ask !RVC here
      branchType === BranchType.Direct && isLink(rd) && !isRVC(inst) ||
        branchType === BranchType.Indirect && isLink(rd)
    val hasPop =
      branchType === BranchType.Indirect && isLink(rs) && rd =/= rs

    val rasAction = Cat(hasPush, hasPop)

    apply(branchType, rasAction, canAssert)
  }

  def None:          BranchAttribute = apply(BranchType.None, RasAction.None)
  def Conditional:   BranchAttribute = apply(BranchType.Conditional, RasAction.None)
  def DirectCall:    BranchAttribute = apply(BranchType.Direct, RasAction.Push)
  def IndirectCall:  BranchAttribute = apply(BranchType.Indirect, RasAction.Push)
  def Return:        BranchAttribute = apply(BranchType.Indirect, RasAction.Pop)
  def ReturnAndCall: BranchAttribute = apply(BranchType.Indirect, RasAction.PopAndPush)
  def OtherDirect:   BranchAttribute = apply(BranchType.Direct, RasAction.None)
  def OtherIndirect: BranchAttribute = apply(BranchType.Indirect, RasAction.None)
}

class BpuPredictionSource extends Bundle {
  val s1Source:   UInt = BpuPredictionSource.Stage1()
  val s2Source:   UInt = BpuPredictionSource.Stage2()
  val s3Source:   UInt = BpuPredictionSource.Stage3()
  val s2Override: Bool = Bool()
  val s3Override: Bool = Bool()

  def s1Ubtb:        Bool = s1Source === BpuPredictionSource.Stage1.Ubtb
  def s1Abtb:        Bool = s1Source === BpuPredictionSource.Stage1.Abtb
  def s1Fallthrough: Bool = s1Source === BpuPredictionSource.Stage1.Fallthrough
  def s1UbtbUras:    Bool = s1Source === BpuPredictionSource.Stage1.UbtbUras
  def s1AbtbUras:    Bool = s1Source === BpuPredictionSource.Stage1.AbtbUras
  def s2Tage:        Bool = s2Source === BpuPredictionSource.Stage2.Tage
  def s2Mbtb:        Bool = s2Source === BpuPredictionSource.Stage2.Mbtb
  def s2Fallthrough: Bool = s2Source === BpuPredictionSource.Stage2.Fallthrough
  def s3Ras:         Bool = s3Source === BpuPredictionSource.Stage3.Ras
  def s3ITTage:      Bool = s3Source === BpuPredictionSource.Stage3.ITTage
  def s3Sc:          Bool = s3Source === BpuPredictionSource.Stage3.Sc
  def s3Tage:        Bool = s3Source === BpuPredictionSource.Stage3.Tage
  def s3Mbtb:        Bool = s3Source === BpuPredictionSource.Stage3.Mbtb
  def s3Fallthrough: Bool = s3Source === BpuPredictionSource.Stage3.Fallthrough
}

object BpuPredictionSource {
  object Stage1 extends EnumUInt(7) {
    def Ubtb:        UInt = 0.U(width.W)
    def Abtb:        UInt = 1.U(width.W)
    def UbtbUtage:   UInt = 2.U(width.W) // now utage must work with abtb, so this is unused and reserved
    def AbtbUtage:   UInt = 3.U(width.W)
    def Fallthrough: UInt = 4.U(width.W)
    // The BTB supplies the branch; micro-RAS supplies its return target.
    def UbtbUras: UInt = 5.U(width.W)
    def AbtbUras: UInt = 6.U(width.W)
  }
  object Stage2 extends EnumUInt(3) {
    def Tage:        UInt = 0.U(width.W)
    def Mbtb:        UInt = 1.U(width.W)
    def Fallthrough: UInt = 2.U(width.W)
  }
  object Stage3 extends EnumUInt(6) {
    def Ras:         UInt = 0.U(width.W)
    def ITTage:      UInt = 1.U(width.W)
    def Sc:          UInt = 2.U(width.W)
    def Tage:        UInt = 3.U(width.W)
    def Mbtb:        UInt = 4.U(width.W)
    def Fallthrough: UInt = 5.U(width.W)
  }
}

/* *** public *** */
// Csr -> Bpu
class BpuCtrl extends Bundle {
  // s1 predictor enable
  val ubtbEnable: Bool = Bool()
  val abtbEnable: Bool = Bool()
  // val utageEnable: Bool = Bool()
  // s3 predictor enable
  val mbtbEnable:   Bool = Bool()
  val tageEnable:   Bool = Bool()
  val scEnable:     Bool = Bool()
  val ittageEnable: Bool = Bool()
  val rasEnable:    Bool = Bool()
}
// for constantin
class BpuConstCtrl extends Bundle {
  val use:  Bool    = Bool()
  val ctrl: BpuCtrl = new BpuCtrl
}

// Bpu -> Ftq
class BpuPrediction(implicit p: Parameters) extends BpuBundle {
  val startPc:     GuardedPc = GuardedPc()
  val target:      GuardedPc = GuardedPc()
  val taken:       Bool      = Bool()
  val endPosition: UInt      = UInt(CfiPositionWidth.W)
  // override valid
  val s2Override: Bool = Bool()
  val s3Override: Bool = Bool()

  def fromStage(startPc: GuardedPc, prediction: Prediction): Unit = {
    this.startPc     := startPc
    this.target      := prediction.target
    this.taken       := prediction.taken
    this.endPosition := prediction.cfiPosition
  }
}

// Backend & Ftq -> Bpu
class BpuRedirect(implicit p: Parameters) extends BpuBundle {
  // BpuRedirect need the virtual address of the control flow instruction (cfiPc) instead of startPc in other bundles
  val cfiPc:     GuardedPc       = GuardedPc()
  val target:    GuardedPc       = GuardedPc()
  val taken:     Bool            = Bool()
  val attribute: BranchAttribute = new BranchAttribute
  val meta:      BpuRedirectMeta = new BpuRedirectMeta
}

class BranchInfo(implicit p: Parameters) extends BpuBundle with HalfAlignHelper {
  val target:      Pc              = Pc()
  val taken:       Bool            = Bool()
  val cfiPosition: UInt            = UInt(CfiPositionWidth.W)
  val attribute:   BranchAttribute = new BranchAttribute
  val mispredict:  Bool            = Bool()

  val debug_realCfiPc: Option[UInt] = Option.when(!env.FPGAPlatform)(UInt(VAddrBits.W))

  // backend resolve train s1/s3 predictor
  def fromResolve(resolve: Resolve): Unit = {
    this.taken       := resolve.taken
    this.target      := resolve.target
    this.cfiPosition := getAlignedPosition(resolve.pc, resolve.ftqOffset)._1
    this.attribute   := resolve.attribute
    this.mispredict  := resolve.mispredict

    if (!env.FPGAPlatform) {
      this.debug_realCfiPc.get := getRealCfiPcFromOffset(
        resolve.pc,
        resolve.ftqOffset,
        resolve.debug_isRVC.get
      )
    }
  }

  // s3 prediction train s1 predictor
  def fromPrediction(prediction: Prediction, hasOverride: Bool): Unit = {
    this.taken       := prediction.taken
    this.target      := prediction.target.unGuard // s1 training does not need guard bit
    this.cfiPosition := prediction.cfiPosition
    this.attribute   := prediction.attribute
    this.mispredict  := hasOverride
    // not available
    this.debug_realCfiPc.foreach(_ := DontCare)
  }
}

// Backend & Ftq -> Bpu
class BpuTrain(implicit p: Parameters) extends BpuBundle with HalfAlignHelper {
  val startPcVec: Duplicate[Vec[Pc]] =
    Duplicate(NumStartPcDuplicate, Vec(NumBtbAlignBanks, Pc()))
  val branches: Vec[Valid[BranchInfo]] = Vec(ResolveEntryBranchNumber, Valid(new BranchInfo))
  val meta:     BpuResolveMeta         = new BpuResolveMeta
  val perfMeta: BpuPerfMeta            = new BpuPerfMeta

  val debug_source: UInt = ResolveSource()

  def startPc: Pc = startPcVec.get.head // get one duplicate and use its head (startPc for first alignBank)

  // FTQ masks out all branches after the first mispredicted branch before sending training to BPU,
  // so branches.map(b => b.valid && b.bits.mispredict) is at-most-one-hot.
  def mispredictBranch: Valid[BranchInfo] =
    Mux1H(branches.map(b => (b.valid && b.bits.mispredict, b)))
}

// Bpu top -> predictors
class Train(NumStartPcVecDup: Int = 1)(implicit p: Parameters) extends BpuTrain {
  override val startPcVec: Duplicate[Vec[Pc]] =
    Duplicate(NumStartPcVecDup, Vec(NumBtbAlignBanks, Pc()))

  def fromBpuTrain(that: BpuTrain): Unit = {
    this.startPcVec := that.startPcVec // NOTE this ':=' is overloaded for fan-out balancing
    this.branches   := that.branches
    this.meta       := that.meta
    this.perfMeta   := that.perfMeta

    this.debug_source := that.debug_source
  }
}

// use s3 prediction to train s1 predictors
class FastTrain(implicit p: Parameters) extends BpuBundle {
  val startPc:   Pc            = Pc()
  val branch:    BranchInfo    = new BranchInfo
  val abtbMeta:  AheadBtbMeta  = new AheadBtbMeta
  val utageMeta: MicroTageMeta = new MicroTageMeta
}

// metadata for commit training (e.g. ras)
class BpuCommitMeta(implicit p: Parameters) extends BpuBundle {
  val ras:       RasCommitMeta   = new RasCommitMeta
  val attribute: BranchAttribute = new BranchAttribute
}

class BpuCommit(implicit p: Parameters) extends BpuBundle with HalfAlignHelper {
  val meta: BpuCommitMeta = new BpuCommitMeta
}

// metadata for redirect (e.g. speculative state recovery) & training (e.g. rasPtr, phr)
class BpuRedirectMeta(implicit p: Parameters) extends BpuBundle {
  val phr:          PhrMeta         = new PhrMeta
  val commonHRMeta: CommonHRMeta    = new CommonHRMeta
  val ras:          RasRedirectMeta = new RasRedirectMeta
}

// metadata for resolve training (e.g. tage, mainBtb)
class BpuResolveMeta(implicit p: Parameters) extends BpuBundle {
  val mbtb:     MainBtbMeta         = new MainBtbMeta
  val tage:     TageMeta            = new TageMeta
  val sc:       ScMeta              = new ScMeta
  val ittage:   IttageMeta          = new IttageMeta
  val phr:      PhrMeta             = new PhrMeta
  val commonHR: CommonHRResolveMeta = new CommonHRResolveMeta

  // val debug_utage: Option[MicroTageMeta] = Option.when(!env.FPGAPlatform)(new MicroTageMeta)
  val utage: MicroTageMeta = new MicroTageMeta
}

class BpuPerfMeta(implicit p: Parameters) extends BpuBundle {
  val bpId:         UInt                = UInt(XLEN.W)
  val scUsed:       UInt                = UInt(NumBtbResultEntries.W)
  val startPc:      Pc                  = new Pc
  val s1Prediction: Prediction          = new Prediction
  val s2Prediction: Prediction          = new Prediction
  val s3Prediction: Prediction          = new Prediction
  val mbtbMeta:     MainBtbMeta         = new MainBtbMeta
  val bpSource:     BpuPredictionSource = new BpuPredictionSource
  val rasEnable:    Bool                = Bool()
  // Performance-only history for commit attribution; debug_ names allow PD flows to mask these signals.
  val debug_directionContributions = Vec(NumBtbResultEntries, new BpuDirectionContribution)
  val debug_targetUsesRas:    Bool = Bool()
  val debug_targetUsesIttage: Bool = Bool()

  def bpPred: Prediction = MuxCase(
    s1Prediction,
    Seq(
      bpSource.s3Override -> s3Prediction,
      bpSource.s2Override -> s2Prediction
    )
  )

  def targetCounters: Seq[(String, Bool)] = {
    val previousPrediction = Mux(bpSource.s2Override, s2Prediction, s1Prediction)
    val fromS3             = bpSource.s3Override && !previousPrediction.sameTakenTarget(s3Prediction)
    val fromS2             = !fromS3 && bpSource.s2Override && !s1Prediction.sameTakenTarget(s2Prediction)
    val fromS1             = !fromS3 && !fromS2
    val s1UsesUras         = bpSource.s1UbtbUras || bpSource.s1AbtbUras
    Seq(
      "s1"        -> fromS1,
      "s1_Ubtb"   -> (fromS1 && bpSource.s1Ubtb),
      "s1_Abtb"   -> (fromS1 && !s1UsesUras && !bpSource.s1Ubtb),
      "s1_Uras"   -> (fromS1 && s1UsesUras),
      "s2"        -> fromS2,
      "s2_Mbtb"   -> fromS2,
      "s3"        -> fromS3,
      "s3_Ras"    -> (fromS3 && debug_targetUsesRas),
      "s3_ITTage" -> (fromS3 && !debug_targetUsesRas && debug_targetUsesIttage),
      "s3_Mbtb"   -> (fromS3 && !debug_targetUsesRas && !debug_targetUsesIttage)
    )
  }
}

// Performance-only candidates and comparisons; no encoded final owner is stored.
class BpuDirectionContribution(implicit p: Parameters) extends BpuBundle {
  val valid:          Bool = Bool()
  val cfiPosition:    UInt = UInt(CfiPositionWidth.W)
  val predictedTaken: Bool = Bool()
  val s1Candidate = new S1DirectionCandidate
  val matchesS1Direction: Bool = Bool()
  val matchesS2Direction: Bool = Bool()
  val s2Override:         Bool = Bool()
  val s2UsesFastTage:     Bool = Bool()
  val s3UsesSc:           Bool = Bool()
  val tageValid:          Bool = Bool()
  val tageTaken:          Bool = Bool()
  val scTaken:            Bool = Bool()

  def counters: Seq[(String, Bool)] = {
    val fromS1              = valid && matchesS1Direction && (!s2Override || matchesS2Direction)
    val fromS2              = valid && !fromS1 && matchesS2Direction
    val fromS3              = valid && !fromS1 && !fromS2
    val s1Ubtb              = fromS1 && s1Candidate.usesUbtb
    val s1Abtb              = fromS1 && !s1Candidate.usesUbtb && !s1Candidate.usesUtage
    val s1Utage             = fromS1 && s1Candidate.usesUtage
    val s2FastTage          = fromS2 && s2UsesFastTage
    val s2Mbtb              = fromS2 && !s2UsesFastTage
    val s3Sc                = fromS3 && s3UsesSc
    val s3Tage              = fromS3 && !s3UsesSc && tageValid
    val s3Mbtb              = fromS3 && !s3UsesSc && !tageValid
    val utageSameAsAbtbBase = s1Candidate.taken === s1Candidate.baseTaken
    val scSameAsTage        = scTaken === tageTaken
    Seq(
      "total"                     -> valid,
      "s1"                        -> fromS1,
      "s1_Ubtb"                   -> s1Ubtb,
      "s1_Abtb"                   -> s1Abtb,
      "s1_Utage"                  -> s1Utage,
      "s2"                        -> fromS2,
      "s2_FastTage"               -> s2FastTage,
      "s2_Mbtb"                   -> s2Mbtb,
      "s3"                        -> fromS3,
      "s3_Sc"                     -> s3Sc,
      "s3_Tage"                   -> s3Tage,
      "s3_Mbtb"                   -> s3Mbtb,
      "s1_Utage_sameAsAbtbBase"   -> (s1Utage && utageSameAsAbtbBase),
      "s1_Utage_diffFromAbtbBase" -> (s1Utage && !utageSameAsAbtbBase),
      "s3_Sc_sameAsTage"          -> (s3Sc && tageValid && scSameAsTage),
      "s3_Sc_diffFromTage"        -> (s3Sc && tageValid && !scSameAsTage),
      "s3_Sc_noTage"              -> (s3Sc && !tageValid)
    )
  }
}

// S1 branch data carried to S3 for direction contribution counters.
class S1DirectionCandidate(implicit p: Parameters) extends BpuBundle {
  val valid:       Bool            = Bool()
  val cfiPosition: UInt            = UInt(CfiPositionWidth.W)
  val attribute:   BranchAttribute = new BranchAttribute
  val taken:       Bool            = Bool()
  val baseTaken:   Bool            = Bool()
  val usesUbtb:    Bool            = Bool()
  val usesUtage:   Bool            = Bool()
}

object S1DirectionCandidate {
  def apply(
      prediction: Prediction,
      valid:      Bool,
      taken:      Bool,
      baseTaken:  Bool,
      usesUbtb:   Bool,
      usesUtage:  Bool
  )(implicit p: Parameters): S1DirectionCandidate = {
    val candidate = Wire(new S1DirectionCandidate)
    candidate.valid       := valid
    candidate.cfiPosition := prediction.cfiPosition
    candidate.attribute   := prediction.attribute
    candidate.taken       := taken
    candidate.baseTaken   := baseTaken
    candidate.usesUbtb    := usesUbtb
    candidate.usesUtage   := usesUtage
    candidate
  }
}

class BpuMeta(implicit p: Parameters) extends BpuBundle {
  val redirectMeta: BpuRedirectMeta = new BpuRedirectMeta
  val resolveMeta:  BpuResolveMeta  = new BpuResolveMeta
  val commitMeta:   BpuCommitMeta   = new BpuCommitMeta
}

/* *** internal const & type *** */
// TargetCarry is an attribute of partial target
// While lower part of target is recorded in predictor structure,
// Some more bits are need when a branch target is crossing the boundary of what lower partial target bits can record.
class TargetCarry extends Bundle {
  val value: UInt = TargetCarry.Value()

  def isFit:       Bool = value === TargetCarry.Value.Fit
  def isOverflow:  Bool = value === TargetCarry.Value.Overflow
  def isUnderflow: Bool = value === TargetCarry.Value.Underflow
}

object TargetCarry {
  private object Value extends EnumUInt(3) {
    def Fit:       UInt = 0.U(width.W)
    def Overflow:  UInt = 1.U(width.W)
    def Underflow: UInt = 2.U(width.W)
  }

  def apply(value: UInt): TargetCarry = {
    Value.assertLegal(value)
    val e = Wire(new TargetCarry)
    e.value := value
    e
  }

  def Fit:       TargetCarry = apply(Value.Fit)
  def Overflow:  TargetCarry = apply(Value.Overflow)
  def Underflow: TargetCarry = apply(Value.Underflow)
}

/* *** internal *** */
// used to sync sub-predictors
class StageCtrl(implicit p: Parameters) extends BpuBundle {
  // TODO: do we need ready / valid of each stage?
  val s0_fire: Bool = Bool()
  val s1_fire: Bool = Bool()
  val s2_fire: Bool = Bool()
  val s3_fire: Bool = Bool()

  val t0_fire: Bool = Bool()
}

// sub predictors -> Bpu top
class Prediction(implicit p: Parameters) extends BpuBundle {
  val cfiPosition: UInt            = UInt(CfiPositionWidth.W)
  val target:      GuardedPc       = GuardedPc()
  val attribute:   BranchAttribute = new BranchAttribute
  val taken:       Bool            = Bool()

  def targetLower: UInt = target(MaxBtbTargetWidth + instOffsetBits - 1, instOffsetBits)

  def onStagePath(position: UInt, branchTaken: Bool): Bool =
    Mux(branchTaken, taken && position === cfiPosition, !taken || position < cfiPosition)

  def sameTakenTarget(that: Prediction): Bool =
    taken && that.taken && cfiPosition === that.cfiPosition && target === that.target
}
