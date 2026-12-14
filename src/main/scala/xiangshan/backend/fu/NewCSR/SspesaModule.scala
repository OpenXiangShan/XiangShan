package xiangshan.backend.fu.NewCSR

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import xiangshan.backend.fu.NewCSR.CSRConfig._
import xiangshan.backend.fu.NewCSR.CSRBundles.PrivState
import utility.SignExt
import xiangshan.XSBundle

object SspesaModule {
  class In(implicit p: Parameters) extends XSBundle {
    val lcofiReqVec    = UInt(perfCntNum.W)
    val menvcfgCDE     = Bool()
    val mcounterenHPM  = UInt(perfCntNum.W)
    val midelegLCOFI   = Bool()
    val hidelegLCOFI   = Bool()
    val vsipLCOFIP     = Bool()
    val sipLCOFIP      = Bool()
    val mipLCOFIP      = Bool()
    val contextChanged = Bool()
    val xretStart      = Bool()
    val privState      = new PrivState
    val hpmSamplePC    = Valid(UInt(GuardedVAddrBits.W))
    val hpmHeadCommit  = Bool()
  }

  class Out extends Bundle {
    val pc     = UInt(XLEN.W)
    val id     = UInt(5.W)
    val priv   = UInt(3.W)
    val pcType = UInt(2.W)
  }
}

class SspesaModule(implicit p: Parameters) extends Module {
  val in  = IO(Input(new SspesaModule.In))
  val out = IO(Output(Valid(new SspesaModule.Out)))

  // In delegated-counter mode, only delegated counters can update the shared sample CSRs.
  private val sspesaRequests = in.lcofiReqVec &
    Mux(in.menvcfgCDE, in.mcounterenHPM, Fill(perfCntNum, true.B))
  private val sspesaLcofiPending = Mux(
    in.midelegLCOFI,
    Mux(in.hidelegLCOFI, in.vsipLCOFIP, in.sipLCOFIP),
    in.mipLCOFIP,
  )
  private val sspesaCaptureFire = sspesaRequests.orR && !sspesaLcofiPending
  private val sspesaCounterIndex = PriorityEncoder(sspesaRequests)
  private val sspesaCntrId = (sspesaCounterIndex + 3.U)(4, 0)

  // T: sample the winning event and its context, independently of interrupt delivery.
  private val samplePriv = Cat(in.privState.V.asUInt, in.privState.PRVM.asUInt)

  // T+1: the synchronous head read and the capture token belong to the same cycle.
  private val captureValid   = RegNext(sspesaCaptureFire, false.B)
  private val captureId      = RegEnable(sspesaCntrId, sspesaCaptureFire)
  private val capturePriv    = RegEnable(samplePriv, sspesaCaptureFire)
  private val contextChanged = RegNext(in.contextChanged, false.B)
  private val head = in.hpmSamplePC

  private val xretStart      = RegNext(in.xretStart, false.B)
  private val xretPending    = RegInit(false.B)

  when (xretStart) {
    xretPending := true.B
  }.elsewhen(in.hpmHeadCommit) {
    xretPending := false.B
  }

  private val headUsable = head.valid && !xretPending
  private val historyWrite = headUsable && in.hpmHeadCommit
  private val lastRetiredPC = RegEnable(head.bits, historyWrite)
  private val historyValid = RegInit(false.B)

  // Invalidate after serving the old context's last sample. A late response
  // from the boundary cycle must not repopulate the new context's history.
  when (contextChanged) {
    historyValid := false.B
  }.elsewhen (historyWrite) {
    historyValid := true.B
  }

  private val address = Mux(headUsable, head.bits, Mux(historyValid, lastRetiredPC, 0.U))
  private val capturePc = SignExt(address, XLEN)
  private val captureType = Mux(headUsable, SamplePcType.Reference,
    Mux(historyValid, SamplePcType.History, SamplePcType.Unavailable))

  out.valid       := captureValid
  out.bits.pc     := capturePc
  out.bits.id     := captureId
  out.bits.priv   := capturePriv
  out.bits.pcType := captureType
}
