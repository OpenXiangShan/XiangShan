package xiangshan.backend.fu.NewCSR

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import xiangshan.frontend.GuardedPc
import xiangshan.backend.fu.NewCSR.SspesaPreciseResolver.EventDelay
import xiangshan.backend.fu.NewCSR.CSRConfig._
import xiangshan.backend.fu.NewCSR.CSRBundles.PrivState
import xiangshan.backend.fu.SspesaInfo
import utility._
import xiangshan._

class SspesaModule(implicit p: Parameters) extends XSModule {
  import SspesaModule._
  val in  = IO(Input(new In))
  val out = IO(Output(new Out))

  // T: both arbiters use the same delegation filter at overflow.
  private val hasLcofiReq = in.lcofiReqVec &
    Mux(in.menvcfgCDE, in.mcounterenHPM, Fill(perfCntNum, true.B))
  private val lcofiHasPending = Mux(
    in.midelegLCOFI,
    Mux(in.hidelegLCOFI, in.vsipLCOFIP, in.sipLCOFIP),
    in.mipLCOFIP,
  )

  // Global priority decides the sample ID and whether the precise PC may be used.
  private val canCapture     = hasLcofiReq.orR && !lcofiHasPending
  private val globalWinnerOH = PriorityEncoderOH(hasLcofiReq)
  private val sampleId       = (OHToUInt(globalWinnerOH) + 3.U)(4, 0)
  private val preciseWinner  = (globalWinnerOH(15, 8) & in.sspesaInfo.precise38Mask).orR
  private val preciseFire    = canCapture && preciseWinner

  // In parallel, select k using only counters 11..18. A lower-numbered
  // non-precise event still wins its group. Only preciseFire consumes k.
  private val backendWinnerOH = PriorityEncoderOH(hasLcofiReq(15, 8))
  // For a wrap with N <= 64, the zero-based index k = 2^64 - C - 1 = ~C[5:0].
  private val k = Mux1H(backendWinnerOH.asBools, in.backendCounterLo.map(x => ~x))
  when (preciseFire) {
    assert(backendWinnerOH === globalWinnerOH(15, 8), "Sspesa PC and sample ID select different counters")
  }

  // xRET changes privilege before commit. Both paths track this interval.
  private val xretStart   = RegNext(in.xretStart, false.B)
  private val trap        = RegNext(in.trap, false.B)
  private val xretPending = RegInit(false.B)
  when (xretStart) {
    xretPending := true.B
  }.elsewhen (in.sspesaInfo.hpmHeadCommit || trap) {
    xretPending := false.B
  }

  // Recover the R-cycle privilege at R+1 and align it with counter filtering at T-1.
  private val xretPriv   = RegEnable(in.privState, in.xretStart)
  private val commitPriv = Mux(xretPending, xretPriv, RegNext(in.privState))
  out.commitPriv := DelayN(commitPriv, EventDelay - 2)

  // Align the privilege used for counting at T-1 with the increment at T.
  // PRIV describes capture at T even if the causal instruction retired in another mode.
  private def encodePriv(state: PrivState): UInt = Cat(state.V.asUInt, state.PRVM.asUInt)
  private val sourcePriv = RegNext(encodePriv(out.commitPriv))

  // Non-precise attribution (ROB head, then last retired head).
  // Delay invalidation to match the synchronous head read. A boundary-cycle
  // response can serve that capture but cannot seed the next context's history.
  // T+1: carry the counter ID and privilege sampled at overflow.
  private val captureValid = RegNext(canCapture, false.B)
  private val captureId    = RegEnable(sampleId, canCapture)
  private val capturePriv  = RegEnable(encodePriv(in.privState), canCapture)
  private val captureSrcPriv = RegEnable(sourcePriv, preciseFire)

  private val invalidateHistory = RegNext(in.contextChanged || in.delegationChanged, false.B)
  private val head              = in.sspesaInfo.hpmSamplePC
  private val headUsable        = head.valid && !xretPending
  private val historyWrite      = headUsable && in.sspesaInfo.hpmHeadCommit
  private val lastRetiredPC     = RegEnable(head.bits, historyWrite)
  private val historyValid      = RegInit(false.B)
  when (invalidateHistory) {
    historyValid := false.B
  }.elsewhen (historyWrite) {
    historyValid := true.B
  }

  // T: send the local index and the global decision to the resolver together.
  private val preciseReq = Wire(Valid(new PreciseReq))
  preciseReq.valid         := preciseFire
  preciseReq.bits.instrIdx := k

  private val preciseResolver = Module(new SspesaPreciseResolver)
  preciseResolver.in.commit     := in.sspesaInfo.hpmCommit
  preciseResolver.in.preciseReq := preciseReq
  preciseResolver.in.write      := in.sspesaInfo.pcWrite

  // T+1: a response must belong to the preceding request.
  private val expectPrecise = RegNext(preciseReq.valid, false.B)
  private val response      = preciseResolver.out.pc
  private val preciseValid  = expectPrecise && response.valid
  assert(response.valid === expectPrecise, "Sspesa PC response is not aligned with its request")

  // T+1: the registered request also identifies the precise path for this capture.
  private val reference = !expectPrecise && headUsable
  private val history   = !expectPrecise && historyValid
  private val fallbackPc = Mux(reference, head.bits, Mux(history, lastRetiredPC, 0.U))
  private val fallbackType = Mux(reference, SamplePcType.Reference,
    Mux(history, SamplePcType.History, SamplePcType.Unavailable))

  // Shared resolution (T+1) and atomic CSR writeback (T+1).
  private val resolvedPc   = Mux(preciseValid, response.bits, fallbackPc)
  private val resolvedType = Mux(preciseValid, SamplePcType.Precise, fallbackType)

  out.data.valid        := captureValid
  out.data.bits.pc      := SignExt(resolvedPc, XLEN)
  out.data.bits.id      := captureId
  out.data.bits.priv    := capturePriv
  out.data.bits.pcType  := resolvedType.asUInt
  out.data.bits.srcPriv := Mux(preciseValid, captureSrcPriv, 0.U)
}

object SspesaModule {
  class In(implicit p: Parameters) extends XSBundle {
    val lcofiReqVec      = UInt(perfCntNum.W)
    val menvcfgCDE       = Bool()
    val mcounterenHPM    = UInt(perfCntNum.W)
    val midelegLCOFI     = Bool()
    val hidelegLCOFI     = Bool()
    val vsipLCOFIP       = Bool()
    val sipLCOFIP        = Bool()
    val mipLCOFIP        = Bool()
    val contextChanged   = Bool()
    val delegationChanged = Bool()
    val trap             = Bool()
    val xretStart        = Bool()
    val privState        = new PrivState
    val sspesaInfo       = new SspesaInfo
    val backendCounterLo = Vec(8, UInt(6.W))
  }

  class Out extends Bundle {
    val commitPriv = new PrivState
    val data       = Valid(new SspesaData)
  }

  class SspesaData extends Bundle {
    val pc     = UInt(XLEN.W)
    val id     = UInt(5.W)
    val priv   = UInt(3.W)
    val srcPriv = UInt(3.W)
    val pcType = UInt(2.W)
  }

  class PreciseReq extends Bundle {
    val instrIdx = UInt(6.W)
  }

  class SspesaPcWrite(implicit p: Parameters) extends XSBundle {
    val addr  = UInt(log2Ceil(FtqSize).W)
    val data  = GuardedPc()
  }
}
