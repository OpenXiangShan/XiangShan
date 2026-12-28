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

package xiangshan.frontend.ifu

import chisel3._
import chisel3.util._
import freechips.rocketchip.util.SeqToAugmentedSeq
import math.pow
import org.chipsalliance.cde.config.Parameters
import utility.ParallelOR
import utility.ParallelPriorityEncoder
import utility.XSPerfAccumulate
import utils.SeqUtils.prefixOr
import xiangshan.ValidUndirectioned
import xiangshan.frontend.GuardedPc
import xiangshan.frontend.PreDecodeInfo
import xiangshan.frontend.ResidualPrediction
import xiangshan.frontend.bpu.BranchAttribute

class PredChecker(implicit p: Parameters) extends IfuModule {
  class PredCheckerIO extends IfuBundle {
    class PredCheckerReq(implicit p: Parameters) extends IfuBundle {
      val residual      = Vec(FetchPorts, new ResidualPrediction)
      val checkResidual = Bool()
      val brPosMatch    = Vec(IBufferEnqueueWidth, Bool())
      val instrVec:      Vec[Instruction]   = Vec(IBufferEnqueueWidth, new Instruction)
      val jumpOffsetVec: Vec[GuardedPc]     = Vec(IBufferEnqueueWidth, GuardedPc())
      val pdInfoVec:     Vec[PreDecodeInfo] = Vec(IBufferEnqueueWidth, new PreDecodeInfo)
      val instrPcVec:    Vec[GuardedPc]     = Vec(IBufferEnqueueWidth, GuardedPc())
    }

    class PredCheckerResp(implicit p: Parameters) extends IfuBundle {
      // to Ibuffer write port  (stage 1) ---- Output data is offset-adjusted for IBuffer enqueue.
      class S1Out(implicit p: Parameters) extends IfuBundle {
        val fixedInstrValid: Vec[Bool] = Vec(IBufferEnqueueWidth, Bool())
        val fixedTaken:      Vec[Bool] = Vec(IBufferEnqueueWidth, Bool())
      }
      // to Ftq write back port (stage 2) ---- Output data with offset removed for FTQ write-back
      class S2Out(implicit p: Parameters) extends IfuBundle {
        val checkerRedirect: Valid[PredCheckRedirect] = Valid(new PredCheckRedirect)
        val perfFaultType:   Vec[UInt]                = Vec(FetchPorts, PreDecodeFaultType())
      }
      val stage1Out: S1Out = new S1Out
      val stage2Out: S2Out = new S2Out
    }
    val req:  Valid[PredCheckerReq] = Flipped(ValidIO(new PredCheckerReq))
    val resp: PredCheckerResp       = Output(new PredCheckerResp)
    val residualTaken = Output(Vec(IBufferEnqueueWidth, Bool()))
  }

  val io: PredCheckerIO = IO(new PredCheckerIO)

  private val instrVec     = io.req.bits.instrVec
  private val endOffsetVec = VecInit(instrVec.map(_.endOffset))
  private val blockSel     = VecInit(instrVec.map(_.blockSel))
  private val instrValid   = VecInit(instrVec.map(_.valid))
  private val isPredTaken  = VecInit(instrVec.map(_.isPredTaken))
  private val invalidTaken = VecInit(instrVec.map(_.invalidTaken))

  private val pdInfoVec     = io.req.bits.pdInfoVec
  private val instrPcVec    = io.req.bits.instrPcVec
  private val jumpOffsetVec = io.req.bits.jumpOffsetVec

  private val jalFaultVec, jalrFaultVec, retFaultVec, notCfiTaken = Wire(Vec(IBufferEnqueueWidth, Bool()))

  /** Remask faults can occur alongside other faults, whereas other faults are mutually exclusive.
    * Therefore, for non-remask faults, a fixed fault mask must be used to ensure that only one fault
    * is detected and redirected to the FTQ.
    * The logic first checks for remask faults, and then applies the fixed range for a secondary check.
    */

  // Stage 1: detect remask fault
  /** first check: remask Fault */
  jalFaultVec := VecInit(pdInfoVec.zipWithIndex.map { case (pd, i) =>
    pd.brAttribute.isDirect && instrValid(i) && !isPredTaken(i)
  })
  jalrFaultVec := VecInit(pdInfoVec.zipWithIndex.map { case (pd, i) =>
    pd.brAttribute.isIndirect && !pd.brAttribute.hasPop && instrValid(i) && !isPredTaken(i)
  })
  retFaultVec := VecInit(pdInfoVec.zipWithIndex.map { case (pd, i) =>
    pd.brAttribute.hasPop && instrValid(i) && !isPredTaken(i)
  })
  notCfiTaken := VecInit(pdInfoVec.zipWithIndex.map { case (pd, i) =>
    instrValid(i) && pd.notCFI && isPredTaken(i)
  })

  private val hints = instrVec.map(instr => io.req.bits.residual(instr.blockSel || instr.isCrossBlockInstr))
  private val residualBr = VecInit(instrVec.indices.map { i =>
    hints(i).brTakenPos.valid && io.req.bits.brPosMatch(i) && pdInfoVec(i).isBr &&
      instrValid(i) && !isPredTaken(i) && !invalidTaken(i)
  })
  private val residualJalr = VecInit(instrVec.indices.map { i =>
    hints(i).jalrTarget.valid && jalrFaultVec(i) && !invalidTaken(i)
  })
  private val useBr   = residualBr.map(_ && ifuParameters.EnableResidualBr.B)
  private val useJalr = VecInit(residualJalr.map(_ && ifuParameters.EnableResidualJalr.B))

  private val remaskFault =
    VecInit((0 until IBufferEnqueueWidth).map(i =>
      jalFaultVec(i) || jalrFaultVec(i) || retFaultVec(i) || invalidTaken(i) || notCfiTaken(i) || useBr(i)
    ))
  // Timing optimization: prefixOr is implemented as a parallel prefix tree (recursive bisection),
  // which retains all valid instruction entries before the first fault occurs (including the fault position itself).
  private val maskFaultOrBefore = false.B +: prefixOr(remaskFault)

  dontTouch(remaskFault.asUInt)

  // keep entries before and including the first remask fault
  private val fixedRange = VecInit((0 until IBufferEnqueueWidth).map {
    i => instrValid(i) && !maskFaultOrBefore(i)
  }).asUInt

  private val fixedInstrValid = VecInit((0 until IBufferEnqueueWidth).map(i =>
    instrVec(i).valid && fixedRange(i)
  ))
  io.resp.stage1Out.fixedInstrValid := fixedInstrValid

  // Only the earliest surviving correction changes the prediction seen by the backend.
  io.residualTaken := instrVec.indices.map(i => fixedInstrValid(i) && (useBr(i) || useJalr(i)))
  private val brCandidates = residualBr.asUInt & fixedInstrValid.asUInt
  private val jalrFaults = jalrFaultVec.asUInt & fixedInstrValid.asUInt
  private val jalrCandidates = residualJalr.asUInt & jalrFaults
  private val checkResidual = io.req.valid && io.req.bits.checkResidual
  XSPerfAccumulate("residual_br_cond_match", Mux(checkResidual, PopCount(residualBr), 0.U))
  XSPerfAccumulate("residual_br_candidate", checkResidual && brCandidates.orR)
  XSPerfAccumulate("residual_jalr_fault", checkResidual && jalrFaults.orR)
  XSPerfAccumulate("residual_jalr_candidate", checkResidual && jalrCandidates.orR)

  private val fixedTakenVec = VecInit(pdInfoVec.zipWithIndex.map { case (pd, i) =>
    pd.brAttribute.isIndirect || pd.brAttribute.isDirect || (isPredTaken(i) && !pd.notCFI) || useBr(i)
  })
  io.resp.stage1Out.fixedTaken := fixedTakenVec

  private val mispredIdx = WireDefault(0.U.asTypeOf(ValidUndirectioned(UInt(log2Ceil(IBufferEnqueueWidth).W))))
  mispredIdx.valid := ParallelOR(remaskFault)
  mispredIdx.bits  := ParallelPriorityEncoder(remaskFault)

  private val seqTargets = VecInit(pdInfoVec.zipWithIndex.map { case (pd, i) =>
    instrPcVec(i) + Mux(pd.isRVC || invalidTaken(i), 2.U, 4.U)
  })

  private val jumpTargets = VecInit(pdInfoVec.zipWithIndex.map { case (pd, i) =>
    instrPcVec(i) + jumpOffsetVec(i)
  })

  private val fixedIsJump =
    instrValid(mispredIdx.bits) &&
      mispredIdx.valid &&
      (pdInfoVec(mispredIdx.bits).isJal || pdInfoVec(mispredIdx.bits).isBr)

  private val finalIsRVC             = instrVec(mispredIdx.bits).isRvc
  private val finalInvalidTaken      = invalidTaken(mispredIdx.bits)
  private val finalNotCfiTaken       = notCfiTaken(mispredIdx.bits)
  private val finalBlockSel          = instrVec(mispredIdx.bits).blockSel
  private val finalPc                = instrPcVec(mispredIdx.bits)
  private val finalAttribute         = pdInfoVec(mispredIdx.bits).brAttribute
  private val fixedTaken             = fixedTakenVec(mispredIdx.bits)
  private val finalIsCrossBlockInstr = instrVec(mispredIdx.bits).isCrossBlockInstr

  // The actual end of the prediction block is the instruction before invalidTaken.
  private val endOffset = endOffsetVec(mispredIdx.bits)

  private val mispredIdxNext             = RegEnable(mispredIdx, io.req.valid)
  private val finalIsRVCNext             = RegEnable(finalIsRVC, io.req.valid)
  private val finalAttributeNext         = RegEnable(finalAttribute, io.req.valid)
  private val invalidTakenNext           = RegEnable(finalInvalidTaken, io.req.valid)
  private val notCfiTakenNext            = RegEnable(finalNotCfiTaken, io.req.valid)
  private val jumpTargetsNext            = RegEnable(jumpTargets, io.req.valid)
  private val seqTargetsNext             = RegEnable(seqTargets, io.req.valid)
  private val fixedIsJumpNext            = RegEnable(fixedIsJump, io.req.valid)
  private val endOffsetNext              = RegEnable(endOffset, io.req.valid)
  private val finalPcNext                = RegEnable(finalPc, io.req.valid)
  private val fixedTakenNext             = RegEnable(fixedTaken, io.req.valid)
  private val finalBlockSelNext          = RegEnable(finalBlockSel, io.req.valid)
  private val finalIsCrossBlockInstrNext = RegEnable(finalIsCrossBlockInstr, io.req.valid)
  private val wbValid                    = RegNext(io.req.valid, init = false.B)

  private val useJalrNext = RegEnable(useJalr(mispredIdx.bits), io.req.valid)
  private val jalrTargetNext = RegEnable(
    io.req.bits.residual(finalBlockSel || finalIsCrossBlockInstr).jalrTarget.bits,
    io.req.valid
  )
  private val fixedTarget = Mux(
    useJalrNext,
    jalrTargetNext,
    Mux(fixedIsJumpNext, jumpTargetsNext(mispredIdxNext.bits), seqTargetsNext(mispredIdxNext.bits))
  )

  io.resp.stage2Out.checkerRedirect.valid          := mispredIdxNext.valid && wbValid
  io.resp.stage2Out.checkerRedirect.bits.target    := fixedTarget
  io.resp.stage2Out.checkerRedirect.bits.misIdx    := mispredIdxNext
  io.resp.stage2Out.checkerRedirect.bits.taken     := fixedTakenNext && mispredIdxNext.valid && wbValid
  io.resp.stage2Out.checkerRedirect.bits.isRVC     := finalIsRVCNext
  io.resp.stage2Out.checkerRedirect.bits.attribute := Mux(invalidTakenNext, BranchAttribute.None, finalAttributeNext)
  io.resp.stage2Out.checkerRedirect.bits.blockSel  := finalBlockSelNext
  io.resp.stage2Out.checkerRedirect.bits.isCrossBlockInstr := finalIsCrossBlockInstrNext
  io.resp.stage2Out.checkerRedirect.bits.invalidTaken      := invalidTakenNext
  io.resp.stage2Out.checkerRedirect.bits.notCfiTaken       := notCfiTakenNext
  io.resp.stage2Out.checkerRedirect.bits.mispredPc         := finalPcNext.unGuard
  // FIXME: Not a reliable block-end marker; special cases may have only half a branch predicted.(invalidTaken)
  io.resp.stage2Out.checkerRedirect.bits.endOffset := endOffsetNext

  // --------- These registers are only for performance debugging purposes ---------------------/
  private val jalFaultVecNext  = RegEnable(jalFaultVec, io.req.valid)
  private val jalrFaultVecNext = RegEnable(jalrFaultVec, io.req.valid)
  private val retFaultVecNext  = RegEnable(retFaultVec, io.req.valid)
  private val notCFITakenNext  = RegEnable(notCfiTaken, io.req.valid)
  private val residualBrNext   = RegEnable(VecInit(useBr)(mispredIdx.bits), io.req.valid)

  private val faultType = MuxCase(
    PreDecodeFaultType.NoFault,
    Seq(
      residualBrNext                       -> PreDecodeFaultType.ResidualBr,
      jalFaultVecNext(mispredIdxNext.bits)  -> PreDecodeFaultType.JalFault,
      jalrFaultVecNext(mispredIdxNext.bits) -> PreDecodeFaultType.JalrFault,
      retFaultVecNext(mispredIdxNext.bits)  -> PreDecodeFaultType.RetFault,
      notCFITakenNext(mispredIdxNext.bits)  -> PreDecodeFaultType.NotCfiFault,
      invalidTakenNext(mispredIdxNext.bits) -> PreDecodeFaultType.InvalidTaken
    )
  )

  io.resp.stage2Out.perfFaultType(0) := Mux(!finalBlockSelNext, faultType, PreDecodeFaultType.NoFault)
  io.resp.stage2Out.perfFaultType(1) := Mux(finalBlockSelNext, faultType, PreDecodeFaultType.NoFault)
}
