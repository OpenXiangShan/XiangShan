package xiangshan.backend.fu.NewCSR

import chisel3._
import chisel3.util._
import difftest._
import org.chipsalliance.cde.config.Parameters
import top.{ArgParser, Generator}
import utility._
import utils.OptionWrapper
import xiangshan.backend.fu.NewCSR.CSRBundles.{CSRCustomState, HasShadowStackEnvBundle, InterruptState, PrivState, RobCommitCSR}
import xiangshan.backend.fu.NewCSR.CSRDefines._
import xiangshan.backend.fu.NewCSR.CSREnumTypeImplicitCast._
import xiangshan.backend.fu.NewCSR.CSRFunc._
import xiangshan.backend.fu.NewCSR.CSREvents.{CSREvents, DretEventSinkBundle, EventUpdatePrivStateOutput, MNretEventSinkBundle, MretEventSinkBundle, SretEventSinkBundle, SretEventSDTSinkBundle,  TargetPCBundle, TrapEntryDEventSinkBundle, TrapEntryEventInput, TrapEntryHSEventSinkBundle, TrapEntryMEventSinkBundle, TrapEntryMNEventSinkBundle, TrapEntryVSEventSinkBundle}
import xiangshan.backend.fu.fpu.Bundles.Frm
import xiangshan.backend.fu.vector.Bundles.{Vl, Vstart, Vxrm, Vxsat}
import xiangshan.backend.fu.wrapper.CSRToDecode
import xiangshan._
import xiangshan.backend.fu.PerfCounterIO
import xiangshan.backend.fu.util.CSRConst
import xiangshan.backend.trace._
import xiangshan.backend.decode.isa.CSRs
import xiangshan.tracertl.{TracertlInfo, TraceRTLChoose}

import scala.collection.immutable.SeqMap

object CSRConfig {
  final val ASIDLEN = 16 // the length of ASID of XS implementation

  final val ASIDMAX = 16 // the max value of ASIDLEN defined by spec

  final val HIIDWidth = 12 // support Hvictl[27:16](IID)

  final val VMIDLEN = 14 // the length of VMID of XS implementation

  final val SDIDLEN = 6

  final val VMIDMAX = 14 // the max value of VMIDLEN defined by spec

  final val VaddrMaxWidth = 48 + 2 // support Sv39/Sv48/Sv39x4/Sv48x4

  final val InstWidth = 32

  final val XLEN = 64 // Todo: use XSParams

  final val VLEN = 128

  // Since we need macro to compute the width of CSR field, the input of macro should be the value that can be computed
  // at compile time. The log2Up function cannot be used as meta-programming function, so we use litral value here
  // log2Up(128 + 1), hold 0~128
  final val VlWidth = 8

  final val PAddrWidth = 48

  final val AddrWidthInPage = 12

  final val PMPAddrWidth = 48

  final val PMPOffBits = 2

  final val PMPAddrBits = PMPAddrWidth - PMPOffBits

  // perf
  final val perfCntNum = 29       // in Spec

  final val EXT_SSTC = true

  final val EXT_DBLTRP = true

  final val PPNLength = 44
  final val PPNLengthMpt = 44

  final val csrindSelectWidth = 12

}

class NewCSRInput(implicit p: Parameters) extends Bundle {
  val wen = Bool()
  val ren = Bool()
  val op = UInt(2.W)
  val addr = UInt(12.W)
  val src = UInt(64.W)
  val wdata = UInt(64.W)
  val mnret = Input(Bool())
  val mret = Input(Bool())
  val sret = Input(Bool())
  val dret = Input(Bool())
  val redirectFlush = Input(Bool())
  val tracertlInfo = TracertlInfo()
}

class NewCSROutput(implicit p: Parameters) extends Bundle {
  val EX_II = Bool()
  val EX_VI = Bool()
  val flushPipe = Bool()
  val rData = UInt(64.W)
  val regOut = UInt(64.W)
  // perf
  val isPerfCnt = Bool()
  // Zicfilp
  val retELP = OptionWrapper(p(XSCoreParamsKey).HasZicfilp, Bool())
}

class NewCSR(implicit val p: Parameters) extends Module
  with HasXSParameter
  with MachineLevel
  with SupervisorLevel
  with HypervisorLevel
  with VirtualSupervisorLevel
  with Unprivileged
  with CSRAIA
  with CSRIND
  with HasExternalInterruptBundle
  with HasNonMaskableIRPBundle
  with CSREvents
  with DebugLevel
  with CSRCustom
  with CSRPMP
  with CSRPMA
  with CSRDocDump
  with HasCriticalErrors
  with IpIeAliasConnect
  with DebugMMIO
{

  import CSRConfig._

  val io = IO(new Bundle {
    val fromTop = Input(new Bundle {
      val hartId = UInt(hartIdLen.W)
      val clintTime = Input(ValidIO(UInt(64.W)))
      val l2FlushDone = Input(Bool())
      val reset_mtvec = Option.when(enableResetMtvec)(Input(UInt(PAddrBits.W)))
      val criticalErrorState = Input(Bool())
    })
    val in = Flipped(DecoupledIO(new NewCSRInput))
    val trapInst = Input(ValidIO(UInt(InstWidth.W)))
    // Zicfilp
    val ZicfilpELP = OptionWrapper(HasZicfilp, Input(Bool()))
    val fromMem = Input(new Bundle {
      val excpVA  = UInt(XLEN.W)
      val excpGPA = UInt(XLEN.W)
      val excpIsForVSnonLeafPTE = Bool()
    })
    val fromRob = Input(new Bundle {
      val trap = ValidIO(new Bundle {
        val pc = UInt((VaddrMaxWidth+1).W)
        val pcGPA = UInt(PAddrBitsMax.W)
        val instr = Option.when(env.EnableDifftest || (env.AlwaysBasicDiff && env.FullBasicDiff))(UInt(InstWidth.W))
        val trapVec = UInt(64.W)
        val trigger = TriggerAction()
        val crossPageIPFFix = Bool()
        val interruptState = new InterruptState
        val isHls = Bool()
        val isFetchMalAddr = Bool()
        val ZicfilpELP = OptionWrapper(HasZicfilp, Bool())
        val isForVSnonLeafPTE = Bool()
        val satpFlushFirstFetchFault = Bool()
        val isFormer = Bool()
        val tracertlInfo = TracertlInfo()
      })
      val commit = Input(new RobCommitCSR)
      val diffCommitForTrap = Option.when(env.EnableDifftest || env.AlwaysBasicDiff)(Bool())
    })
    val diffArchEvent = Option.when(env.EnableDifftest || env.AlwaysBasicDiff)(Output(Valid(Bool())))
    val icountEvent = Input(Valid(new IcountEvent))

    val fromRename = Input(new Bundle {
      val diffVl = Option.when(backendParams.basicDebugEn)(Vl())
    })

    val fromVecExcpMod = Input(new Bundle {
      val busy = Bool()
    })

    val perf = Input(new PerfCounterIO)

    /** Output should be a DecoupledIO, since now CSR writing to integer register file might be blocked (by arbiter) */
    val out = DecoupledIO(new NewCSROutput)
    val status = Output(new Bundle {
      val privState = new PrivState
      val interruptState = new InterruptState
      val wfiEvent = Bool()
      // fp
      val fpState = new Bundle {
        val off = Bool()
        val frm = Frm()
      }
      // vec
      val vecState = new Bundle {
        val vstart = Vstart()
        val vxsat = Vxsat()
        val vxrm = Vxrm()
        val vcsr = UInt(XLEN.W)
        val vl = Vl()
        val vtype = UInt(XLEN.W)
        val vlenb = UInt(XLEN.W)
        val off = Bool()
      }
      val satp  = Valid(UInt(SatpMode.getWidth.W))
      val vsatp = Valid(UInt(SatpMode.getWidth.W))
      // debug
      val debugMode = Bool()
      // One-cycle entry pulse for Debug/RNMI/MN paths. Unlike debugMode, this
      // is asserted only on entry and is consumed by ArchZicfilp.
      val zicfilpEntryClear = OptionWrapper(HasZicfilp, Bool())
      val singleStepFlag = Bool()
      // trigger
      val frontendTrigger = new FrontendTdataDistributeIO()
      val memTrigger = new MemTdataDistributeIO()
      val icount = new IcountResponse
      // Instruction fetch address translation type
      val instrAddrTransType = new AddrTransType
      // trace
      val traceCSR = Output(new TraceCSR)
      // custom
      val custom = new CSRCustomState
      val criticalErrorState = Bool()
    })
    // tlb
    val tlb = Output(new Bundle {
      val satpASIDChanged = Bool()
      val vsatpASIDChanged = Bool()
      val hgatpVMIDChanged = Bool()
      val mmptSDIDChanged = Bool()
      val satp = new SatpBundle
      val vsatp = new SatpBundle
      val hgatp = new HgatpBundle
      val mbmc = new MbmcBundle
      val mmpt = Option.when(HasMptCheck) (new MmptBundle)
      val mxr = Bool()
      val sum = Bool()
      val vmxr = Bool()
      val vsum = Bool()
      val spvp = Bool()
      val imode = UInt(2.W)
      val dmode = UInt(2.W)
      val debug = Bool()
      val dvirt = Bool()
      val virt = Bool()
      val mPBMTE = Bool()
      val hPBMTE = Bool()
      val pfRefreshEnable = Bool()
      val pmm = new Bundle {
        val mseccfg = UInt(2.W)
        val menvcfg = UInt(2.W)
        val henvcfg = UInt(2.W)
        val hstatus = UInt(2.W)
        val senvcfg = UInt(2.W)
      }
      val SSEVec = new Bundle {
        val menvcfgSSE = Bool()
        val henvcfgSSE = Bool()
        val senvcfgSSE = Bool()
      }
    })

    val toDecode = new CSRToDecode

    val fetchMalTval = Input(UInt(XLEN.W))

    val oldSatpMode  = Input(UInt(SatpMode.getWidth.W))
    val oldVsatpMode = Input(UInt(SatpMode.getWidth.W))
    val oldPrivState = Input(new PrivState)

    val distributedWenLegal = Output(Bool())

    val trapTargetPc = ValidIO(new TargetPCBundle)
    val xretTargetPc = ValidIO(new TargetPCBundle)
  })

  val toAIA   = IO(Output(new CSRToAIABundle))
  val fromAIA = IO(Flipped(Output(new AIAToCSRBundle)))

  dontTouch(toAIA)
  dontTouch(fromAIA)
  dontTouch(io.fromTop.clintTime)

  /* Alias of input valid/ready */
  val valid = io.in.valid

  /* Alias of input signals */
  val wen   = io.in.bits.wen && valid
  val addr  = io.in.bits.addr
  val wdata = io.in.bits.wdata

  val ren   = io.in.bits.ren && valid
  val raddr = io.in.bits.addr

  // flush
  val redirectFlush = io.in.bits.redirectFlush

  val hasTrap = io.fromRob.trap.valid
  val trapVec = io.fromRob.trap.bits.trapVec
  val trapPC = io.fromRob.trap.bits.pc
  val trapPCGPA = io.fromRob.trap.bits.pcGPA
  val trapInterrupt = io.fromRob.trap.bits.interruptState
  val trapIsInterrupt = trapInterrupt.interruptVec.valid
  val trapIsCrossPageIPF = io.fromRob.trap.bits.crossPageIPFFix
  val trigger = io.fromRob.trap.bits.trigger
  val trapIsHls = io.fromRob.trap.bits.isHls
  val trapIsFetchMalAddr = io.fromRob.trap.bits.isFetchMalAddr
  val trapIsForVSnonLeafPTE = io.fromRob.trap.bits.isForVSnonLeafPTE
  val trapIsSatpFlushFirstFetchFault = io.fromRob.trap.bits.satpFlushFirstFetchFault
  val isRnmiTrap = hasTrap && trapIsInterrupt && trapInterrupt.nmi

  val oldSatpMode  = io.oldSatpMode
  val oldVsatpMode = io.oldVsatpMode
  val oldPrivState = io.oldPrivState
  val trapIsFormer = io.fromRob.trap.bits.isFormer

  // Debug interrupt
  val debugIntrEnable = RegInit(true.B) // debug interrupt will be handle only when debugIntrEnable
  val debugIntr = platformIRP.debugIP && debugIntrEnable

  // CSR Privilege State
  val PRVM = RegInit(PrivMode(1, 0), PrivMode.M)
  val V = RegInit(VirtMode(0), VirtMode.Off)
  val debugMode = RegInit(false.B)
  private val nextV = WireInit(VirtMode(0), VirtMode.Off)
  V := nextV
  // dcsr stopcount
  val debugModeStopCountNext = debugMode && dcsr.regOut.STOPCOUNT
  val debugModeStopTimeNext  = debugMode && dcsr.regOut.STOPTIME
  val debugModeStopCount = RegNext(debugModeStopCountNext)
  val unprivCountUpdate  = !debugModeStopCount && debugModeStopCountNext

  val criticalErrorStateInCSR = Wire(Bool())
  val criticalErrorState = RegEnable(true.B, false.B, io.fromTop.criticalErrorState || criticalErrorStateInCSR)
  // When cetrig is 1, resuming from DebugMode following an entry due to a critical
  // error will result in an immediate re-entry into Debug Mode due to the critical error.
  // Ensure that dpc remains unchanged when criticalErrorState causes a re-entry into dmode,
  // since the PC fetched from pcmem for updating dpc is random in this case.
  // This re-entry into Debug Mode will preempts the normal dret redirect.
  val ceReEntryDmode = criticalErrorState && dcsr.regOut.CETRIG
  val holdDpc = RegEnable(ceReEntryDmode, false.B, dretEvent.valid)

  private val privState = Wire(new PrivState)
  privState.PRVM := PRVM
  privState.V := V

  private val isModeM              = privState.isModeM
  private val (isModeHS, isModeHU) = (privState.isModeHS, privState.isModeHU)
  private val (isModeVS, isModeVU) = (privState.isModeVS, privState.isModeVU)

  val permitMod = Module(new CSRPermitModule)
  val sstcIRGen = Module(new SstcInterruptGen)
  val commidIdMod = Module(new CommitIDModule(40, hartIdLen))

  commidIdMod.io.hartId := io.fromTop.hartId
  val gitCommitSHA = WireInit(commidIdMod.io.commitID)
  val gitDirty     = WireInit(commidIdMod.io.dirty)
  dontTouch(gitCommitSHA)
  dontTouch(gitDirty)

  private val wenLegal = permitMod.io.out.hasLegalWen

  val legalSret  = permitMod.io.out.hasLegalSret
  val legalMret  = permitMod.io.out.hasLegalMret
  val legalMNret = permitMod.io.out.hasLegalMNret
  val legalDret  = permitMod.io.out.hasLegalDret

  // Zicfiss: whether enable shadow stack for current privilege mode.
  // M-mode does not activate Zicfiss.
  val enableZicfiss =
    isModeHS && menvcfg.regOut.SSE.asBool ||
    isModeHU && menvcfg.regOut.SSE.asBool && senvcfg.regOut.SSE.asBool ||
    isModeVS && menvcfg.regOut.SSE.asBool && henvcfg.regOut.SSE.asBool ||
    isModeVU && menvcfg.regOut.SSE.asBool && henvcfg.regOut.SSE.asBool && senvcfg.regOut.SSE.asBool
  dontTouch(enableZicfiss)

  private val wenLegalReg = GatedValidRegNext(wenLegal)

  // H_EXT_CTRL(hasHext): [CSR] 保留寄存器实例、映射及接口，在 CSRPermitModule 统一拒绝 H/VS 专用地址并禁止写副作用。
  // H_EXT_CTRL(hasHext): 地址分类含 H/VS bank、AIA/CSRIND 的 VS 项和 mtinst；mtval2 还用于双重异常，需保留该用途。
  var csrRwMap: SeqMap[Int, (CSRAddrWriteBundle[_], UInt)] =
    machineLevelCSRMap ++
    supervisorLevelCSRMap ++
    hypervisorCSRMap ++
    virtualSupervisorCSRMap ++
    unprivilegedCSRMap ++
    debugCSRMap ++
    aiaCSRMap ++
    customCSRMap ++
    indCSRMap ++
    pmpCSRMap ++
    pmaCSRMap

  val csrMods: Seq[CSRModule[_]] =
    machineLevelCSRMods ++
    supervisorLevelCSRMods ++
    hypervisorCSRMods ++
    virtualSupervisorCSRMods ++
    unprivilegedCSRMods ++
    debugCSRMods ++
    aiaCSRMods ++
    indCSRMods ++
    customCSRMods ++
    pmpCSRMods ++
    pmaCSRMods

  var csrOutMap: SeqMap[Int, UInt] =
    machineLevelCSROutMap ++
    supervisorLevelCSROutMap ++
    hypervisorCSROutMap ++
    virtualSupervisorCSROutMap ++
    unprivilegedCSROutMap ++
    debugCSROutMap ++
    aiaCSROutMap ++
    indCSROutMap ++
    customCSROutMap ++
    pmpCSROutMap ++
    pmaCSROutMap

  // interrupt
  val nmip = RegInit(new NonMaskableIRPendingBundle, (new NonMaskableIRPendingBundle).init)
  nmip.NMI_43 := nonMaskableIRP.NMI_43
  nmip.NMI_31 := nonMaskableIRP.NMI_31

  // H_EXT_CTRL(hasHext): [IRQ] 关闭 H 时隔离传给中断过滤器的 guest pending/enable、hideleg/hvictl 等输入，保留普通 M/S 中断。
  // H_EXT_CTRL(hasHext): 同时处理 mie/mip/mideleg 的 H 位及下面 AIA/定时器来源；仅清 V 不能屏蔽送往 HS 的 guest 中断。
  val intrMod = Module(new InterruptFilter)
  intrMod.io.in.privState := privState
  intrMod.io.in.mstatusMIE := mstatus.regOut.MIE.asBool
  intrMod.io.in.sstatusSIE := mstatus.regOut.SIE.asBool
  intrMod.io.in.vsstatusSIE := vsstatus.regOut.SIE.asBool
  intrMod.io.in.mip := mip.rdataFields
  intrMod.io.in.mie := mie.regOut
  intrMod.io.in.mideleg := mideleg.regOut
  intrMod.io.in.sip := sip.regOut
  intrMod.io.in.sie := sie.regOut
  intrMod.io.in.hip := hip.regOut
  intrMod.io.in.hie := hie.regOut
  intrMod.io.in.hideleg := hideleg.regOut
  intrMod.io.in.vsip := vsip.regOut
  intrMod.io.in.vsie := vsie.regOut
  intrMod.io.in.hvictl := hvictl.regOut
  intrMod.io.in.hstatus := hstatus.regOut
  intrMod.io.in.mtopei := mtopei.regOut
  intrMod.io.in.stopei := stopei.regOut
  intrMod.io.in.vstopei := vstopei.regOut
  intrMod.io.in.hviprio1 := hviprio1.regOut
  intrMod.io.in.hviprio2 := hviprio2.regOut
  intrMod.io.in.miprios := Cat(miregiprios.map(_.rdata).reverse)
  intrMod.io.in.hsiprios := Cat(siregiprios.map(_.rdata).reverse)
  // TraceRTL takes interrupts from the trace only.
  intrMod.io.in.mnstatusNMIE := TraceRTLChoose(mnstatus.regOut.NMIE.asBool, false.B)
  intrMod.io.in.nmi := nmip.asUInt.orR
  intrMod.io.in.nmiVec := nmip.asUInt
  intrMod.io.in.debugMode := debugMode
  intrMod.io.in.debugIntr := debugIntr
  intrMod.io.in.dcsr      := dcsr.regOut
  intrMod.io.in.platform.meip := platformIRP.MEIP
  intrMod.io.in.platform.seip := platformIRP.SEIP
  intrMod.io.in.fromAIA.meip := fromAIA.meip
  intrMod.io.in.fromAIA.seip := fromAIA.seip
  intrMod.io.in.fromAIA.noticePending := fromAIA.noticePending
  intrMod.io.in.mvienSEIE := mvien.regOut.SEIE.asBool
  intrMod.io.in.mvipSEIP := mvip.regOut.SEIP.asBool

  val trapHandleMod = Module(new TrapHandleModule)

  trapHandleMod.io.in.trapInfo.valid := hasTrap
  trapHandleMod.io.in.trapInfo.bits.trapVec := trapVec.asUInt
  trapHandleMod.io.in.trapInfo.bits.intrVec := trapInterrupt.interruptVec.bits
  trapHandleMod.io.in.trapInfo.bits.isInterrupt := trapIsInterrupt
  trapHandleMod.io.in.trapInfo.bits.irToHS := trapInterrupt.irToHS
  trapHandleMod.io.in.trapInfo.bits.irToVS := trapInterrupt.irToVS
  trapHandleMod.io.in.trapInfo.bits.virtualIRIsHvictlInject := trapInterrupt.virtualInterruptIsHvictlInject
  trapHandleMod.io.in.privState := privState
  trapHandleMod.io.in.mstatus  := mstatus.regOut
  trapHandleMod.io.in.sstatus   := mstatus.sstatus
  trapHandleMod.io.in.vsstatus := vsstatus.regOut
  trapHandleMod.io.in.mnstatus := mnstatus.regOut
  trapHandleMod.io.in.mideleg  := mideleg.regOut
  trapHandleMod.io.in.medeleg  := medeleg.regOut
  trapHandleMod.io.in.hideleg  := hideleg.regOut
  trapHandleMod.io.in.hedeleg  := hedeleg.regOut
  trapHandleMod.io.in.mvien := mvien.regOut
  trapHandleMod.io.in.hvien := hvien.regOut
  trapHandleMod.io.in.mtvec := mtvec.regOut
  trapHandleMod.io.in.stvec := stvec.regOut
  trapHandleMod.io.in.vstvec := vstvec.regOut

  val entryPrivState = trapHandleMod.io.out.entryPrivState
  val entryDebugMode = WireInit(false.B)
  val dbltrpToMN     = trapHandleMod.io.out.dbltrpToMN
  val hasDTExcp      = trapHandleMod.io.out.hasDTExcp

  val NumPMPReal = p(PMParameKey).NumPMPReal
  // PMP
  val pmpEntryMod = Module(new PMPEntryHandleModule)
  pmpEntryMod.io.in.rlb := Option.when(HasEpmp)(mseccfg.regOut.RLB.asBool).getOrElse(false.B)
  pmpEntryMod.io.in.pmpCfg  := pmpcfgs.map(_.regOut.asInstanceOf[PMPCfgBundle])
  pmpEntryMod.io.in.ren   := ren
  pmpEntryMod.io.in.wen   := wenLegalReg
  pmpEntryMod.io.in.addr  := addr
  pmpEntryMod.io.in.wdata := wdata

  // PMA
  val pmaEntryMod = Module(new PMAEntryHandleModule)
  pmaEntryMod.io.in.pmaCfg  := pmacfgs.map(_.regOut.asInstanceOf[PMACfgBundle])
  pmaEntryMod.io.in.ren   := ren
  pmaEntryMod.io.in.wen   := wenLegalReg
  pmaEntryMod.io.in.addr  := addr
  pmaEntryMod.io.in.wdata := wdata

  // Todo: all wen and wdata of CSRModule assigned in this for loop
  for ((id, (wBundle, _)) <- csrRwMap) {
    if (vsMapS.contains(id)) {
      // VS access CSR by S: privState.isModeVS && addrMappedToVS === sMapVS(id).U
      wBundle.wen := wenLegalReg && ((isModeVS && addr === vsMapS(id).U) || (!isModeVS && addr === id.U))
      wBundle.wdata := wdata
    } else if (sMapVS.contains(id)) {
      wBundle.wen := wenLegalReg && !isModeVS && addr === id.U
      wBundle.wdata := wdata
    } else {
      wBundle.wen := wenLegalReg && addr === id.U
      wBundle.wdata := wdata
    }
  }

  sireg.smcdelegSelect := siselect.regOut.ALL.asUInt
  sireg2.smcdelegSelect := siselect.regOut.ALL.asUInt

  (Seq(mcycle, minstret) ++ mhpmcounters).zipWithIndex.foreach { case (mod, i) =>
    mod match {
      case m: HasSiregCounterBundle =>
        sireg.fromMcounter(i) := m.toSireg
        m.fromSireg <> sireg.toMcounter(i)
      case _ =>
    }
  }

  (Seq(mcyclecfg, minstretcfg) ++ mhpmevents).zipWithIndex.foreach { case (mod, i) =>
    mod match {
      case m: HasSiregCfgBundle =>
        sireg2.fromMcfg(i) := m.toSireg2
        m.fromSireg2 <> sireg2.toMcfg(i)
      case _ =>
    }
  }

  mcountinhibit.fromScntinhibit := scountinhibit.toMcntinhibit
  scountinhibit.fromMcntinhibit := mcountinhibit.toScntinhibit

  private val writeFpLegal  = permitMod.io.out.hasLegalWriteFcsr
  private val writeVecLegal = permitMod.io.out.hasLegalWriteVcsr

  permitMod.io.in.csrAccess.ren := ren && valid
  permitMod.io.in.csrAccess.wen := wen
  permitMod.io.in.csrAccess.addr := addr

  permitMod.io.in.privState := privState
  permitMod.io.in.debugMode := debugMode

  permitMod.io.in.xRet.mnret := io.in.bits.mnret && valid
  permitMod.io.in.xRet.mret  := io.in.bits.mret  && valid
  permitMod.io.in.xRet.sret  := io.in.bits.sret  && valid
  permitMod.io.in.xRet.dret  := io.in.bits.dret  && valid

  permitMod.io.in.status.tsr := mstatus.regOut.TSR.asBool
  permitMod.io.in.status.vtsr := hstatus.regOut.VTSR.asBool

  permitMod.io.in.status.tvm  := mstatus.regOut.TVM.asBool
  permitMod.io.in.status.vtvm := hstatus.regOut.VTVM.asBool

  permitMod.io.in.status.vgein := hstatus.regOut.VGEIN.asUInt

  permitMod.io.in.xcounteren.mcounteren := mcounteren.rdata
  permitMod.io.in.xcounteren.hcounteren := hcounteren.rdata
  permitMod.io.in.xcounteren.scounteren := scounteren.rdata

  permitMod.io.in.xstateen.mstateen0 := mstateen0.rdata
  permitMod.io.in.xstateen.mstateen1 := mstateen1.rdata
  permitMod.io.in.xstateen.mstateen2 := mstateen2.rdata
  permitMod.io.in.xstateen.mstateen3 := mstateen3.rdata
  permitMod.io.in.xstateen.hstateen0 := hstateen0.rdata
  permitMod.io.in.xstateen.hstateen1 := hstateen1.rdata
  permitMod.io.in.xstateen.hstateen2 := hstateen2.rdata
  permitMod.io.in.xstateen.hstateen3 := hstateen3.rdata
  permitMod.io.in.xstateen.sstateen0 := sstateen0.rdata

  permitMod.io.in.xenvcfg.menvcfg := menvcfg.rdata
  permitMod.io.in.xenvcfg.henvcfg := henvcfg.rdata
  permitMod.io.in.xenvcfg.senvcfg.foreach(_ := senvcfg.rdata)

  permitMod.io.in.status.mstatusFSOff  :=  mstatus.regOut.FS === ContextStatus.Off
  permitMod.io.in.status.mstatusVSOff  :=  mstatus.regOut.VS === ContextStatus.Off
  permitMod.io.in.status.vsstatusFSOff := vsstatus.regOut.FS === ContextStatus.Off
  permitMod.io.in.status.vsstatusVSOff := vsstatus.regOut.VS === ContextStatus.Off

  permitMod.io.in.aia.miselect := miselect.rdata
  permitMod.io.in.aia.siselect := siselect.rdata
  permitMod.io.in.aia.vsiselect := vsiselect.rdata
  permitMod.io.in.aia.mvienSEIE := mvien.regOut.SEIE.asBool
  permitMod.io.in.aia.hvictlVTI := hvictl.regOut.VTI.asBool

  sstcIRGen.i.stime.valid := time.updated
  sstcIRGen.i.stime.bits  := time.stime
  sstcIRGen.i.vstime.valid := time.updated
  sstcIRGen.i.vstime.bits  := time.vstime
  sstcIRGen.i.stimecmp.wen := GatedValidRegNext(stimecmp.w.wen)
  sstcIRGen.i.stimecmp.rdata  := stimecmp.rdata
  sstcIRGen.i.vstimecmp.wen   := GatedValidRegNext(vstimecmp.w.wen)
  sstcIRGen.i.vstimecmp.rdata := vstimecmp.rdata
  sstcIRGen.i.menvcfg.wen   := GatedValidRegNext(menvcfg.w.wen)
  sstcIRGen.i.menvcfg.STCE  := menvcfg.regOut.STCE.asBool
  sstcIRGen.i.henvcfg.wen   := GatedValidRegNext(henvcfg.w.wen)
  sstcIRGen.i.henvcfg.STCE  := henvcfg.regOut.STCE.asBool
  sstcIRGen.i.htimedeltaWen := GatedValidRegNext(htimedelta.w.wen)

  miregiprios.foreach { mod =>
    mod.w.wen := mireg.w.wen && (miselect.regOut.ALL.asUInt === mod.addr.U)
    mod.w.wdata := wdata
  }

  siregiprios.foreach { mod =>
    mod.w.wen := sireg.w.wen && (siselect.regOut.ALL.asUInt === mod.addr.U)
    mod.w.wdata := wdata
  }

  siregiprios.foreach { mod =>
    mod match {
      case m: HasSiprios =>
        m.mideleg := mideleg.regOut
        m.mvien   := mvien.regOut
      case _ =>
    }
  }

  mhartid.hartid := this.io.fromTop.hartId
  mhartid.dmode  := debugMode
  mtvec.reset_mtvec.foreach(_ := this.io.fromTop.reset_mtvec.get)

  pmpcfgs.zipWithIndex.foreach { case (mod, i) =>
    mod.w.wen   := wenLegalReg && (addr === (CSRs.pmpcfg0 + i / 8 * 2).U)
    mod.w.wdata := pmpEntryMod.io.out.pmpCfgWData(8*((i%8)+1)-1,8*(i%8))
  }

  if (HasEpmp) {
    mseccfg.anyPmpLocked.get := pmpcfgs.map(_.regOut.asInstanceOf[PMPCfgBundle].L.asBool).foldLeft(false.B)(_ || _)
  }

  pmacfgs.zipWithIndex.foreach { case (mod, i) =>
    mod.w.wen   := wenLegalReg && (addr === (CSRConst.PmacfgBase + i / 8 * 2).U)
    mod.w.wdata := pmaEntryMod.io.out.pmaCfgWdata(8*((i%8)+1)-1,8*(i%8))
  }

  csrMods.foreach { mod =>
    mod match {
      case m: HypervisorBundle =>
        m.hstatus := hstatus.regOut
      case _ =>
    }
    mod match {
      case m: VirtualSupervisorBundle =>
        m.v := V.asUInt.asBool
        m.hgatp := hgatp.regOut
      case _ =>
    }
    mod match {
      case m: HasMachineDelegBundle =>
        m.mideleg := mideleg.regOut
        m.medeleg := medeleg.regOut
      case _ =>
    }
    mod match {
      case m: HasMachineCounterControlBundle =>
        m.mcountinhibit := mcountinhibit.regOut
      case _ =>
    }
    mod match {
      case m: HasMcounterenBundle =>
        m.mcounteren := mcounteren.regOut
      case _ =>
    }
    mod match {
      case m: HasExternalInterruptBundle =>
        m.platformIRP := this.platformIRP
        m.platformIRP.STIP  := sstcIRGen.o.STIP
        m.platformIRP.VSTIP := sstcIRGen.o.VSTIP
      case _ =>
    }
    mod match {
      case m: HasRobCommitBundle =>
        // Todo: move RegNext from ROB to CSR
        m.robCommit.instNum := io.fromRob.commit.instNum
        for (i <- 0 until 5) {
          m.robCommit.fflags(i)  := RegNext(io.fromRob.commit.fflags(i), false.B)
        }
        m.robCommit.fsDirty := GatedValidRegNext(io.fromRob.commit.fsDirty)
        m.robCommit.vsDirty := GatedValidRegNext(io.fromRob.commit.vsDirty)
        m.robCommit.vxsat   := RegNext(io.fromRob.commit.vxsat, false.B)
        m.robCommit.vtype   := RegNextWithEnable(io.fromRob.commit.vtype)
        m.robCommit.vstart  := RegNextWithEnable(io.fromRob.commit.vstart)
        m.writeFCSR         := writeFpLegal
        m.writeVCSR         := writeVecLegal
        m.isVirtMode        := V.asUInt.asBool
      case _ =>
    }
    mod match {
      case m: TrapEntryDEventSinkBundle =>
        m.trapToD := trapEntryDEvent.out
      case _ =>
    }
    mod match {
      case m: TrapEntryMEventSinkBundle =>
        m.trapToM := trapEntryMEvent.out
      case _ =>
    }
    mod match {
      case m: TrapEntryMNEventSinkBundle =>
        m.trapToMN := trapEntryMNEvent.out
      case _ =>
    }
    mod match {
      case m: TrapEntryHSEventSinkBundle =>
        m.trapToHS := trapEntryHSEvent.out
      case _ =>
    }
    mod match {
      case m: TrapEntryVSEventSinkBundle =>
        m.trapToVS := trapEntryVSEvent.out
      case _ =>
    }
    mod match {
      case m: MretEventSinkBundle =>
        m.retFromM := mretEvent.out
      case _ =>
    }
    mod match {
      case m: MNretEventSinkBundle =>
        m.retFromMN := mnretEvent.out
      case _ =>
    }
    mod match {
      case m: SretEventSinkBundle =>
        m.retFromS := sretEvent.out
      case _ =>
    }
    mod match {
      case m: SretEventSDTSinkBundle =>
        m.retFromSSDT := sretEvent.outSDT
      case _ =>
    }
    mod match {
      case m: DretEventSinkBundle =>
        m.retFromD := dretEvent.out
      case _ =>
    }
    mod match {
      case m: HasAIABundle =>
        m.aiaToCSR.rdata.valid := fromAIA.rdata.valid
        m.aiaToCSR.rdata.bits.data := fromAIA.rdata.bits.data
        m.aiaToCSR.rdata.bits.illegal := fromAIA.rdata.bits.illegal
        m.aiaToCSR.meip    := fromAIA.meip
        m.aiaToCSR.seip    := fromAIA.seip
        m.aiaToCSR.vseip   := fromAIA.vseip
        m.aiaToCSR.mtopei  := fromAIA.mtopei
        m.aiaToCSR.stopei  := fromAIA.stopei
        m.aiaToCSR.vstopei := fromAIA.vstopei
        m.aiaToCSR.noticePending := fromAIA.noticePending
      case _ =>
    }
    mod match {
      case m: HasInterruptFilterSink =>
        m.topIR.mtopi  := intrMod.io.out.mtopi
        m.topIR.stopi  := intrMod.io.out.stopi
        m.topIR.vstopi := intrMod.io.out.vstopi
      case _ =>
    }
    mod match {
      case m: HasPMPAddrSink =>
        m.addrRData := pmpEntryMod.io.out.pmpAddrRData
      case _ =>
    }
    mod match {
      case m: HasPMAAddrSink =>
        m.addrRData := pmaEntryMod.io.out.pmaAddrRData
      case _ =>
    }
    mod match {
      case m: HasMHPMSink =>
        // cycle from mcycle
        m.mHPM.cycle := mcycle.rdata
        // time from clint
        m.mHPM.time  := io.fromTop.clintTime
        // instret from minstret
        m.mHPM.instret := minstret.rdata
        // VS-Mode or VU-Mode
        m.v := privState.isVirtual
        m.nextV := nextV.isOneOf(VirtMode.On)
        m.htimedelta := htimedelta.rdata
        m.mHPM.hpmcounters.zip(mhpmcounters).map{
          case(counter, mcounter) => counter := mcounter.rdata
        }
      case _ =>
    }
    mod match {
      case m: HasMachineEnvBundle =>
        m.menvcfg := menvcfg.regOut
      case _ =>
    }
    mod match {
      case m: HasHypervisorEnvBundle =>
        m.menvcfg := menvcfg.regOut
      case _ =>
    }
    mod match {
      case m: HasVirtualSupervisorEnvBundle =>
        m.henvcfg := henvcfg.regOut
        m.menvcfg := menvcfg.regOut
      case _ =>
    }
    if (HasShadowStack) {
      mod match {
        case m: HasShadowStackEnvBundle =>
          m.menvcfg := menvcfg.regOut
          m.henvcfg := henvcfg.regOut
          m.privState := privState
        case _ =>
      }
    }
    mod match {
      case m: HasIpIeBundle =>
        m.mideleg := mideleg.regOut
        m.mip := mip.rdata
        m.mie := mie.regOut
        m.mvip := mvip.regOut
        m.mvien := mvien.regOut
        m.hideleg := hideleg.regOut
        m.hip := hip.regOut
        m.hie := hie.regOut
        m.hvien := hvien.regOut
        m.hvip := hvip.regOut
        m.sip := sip.regOut
        m.sie := sie.regOut
        m.vsip := vsip.regOut
        m.vsie := vsie.regOut
        m.hgeip := hgeip.regOut
        m.hgeie := hgeie.regOut
        m.hstatusVGEIN := hstatus.regOut.VGEIN
      case _ =>
    }
    mod match {
      case m: HasMhpmeventOfBundle =>
        m.ofVec := VecInit(mhpmevents.map{ event =>
          val mhpmevent = Wire(new MhpmeventBundle)
          mhpmevent := event.rdata
          mhpmevent.OF.asBool
        }).asUInt
        m.privState := privState
        m.mcounteren := mcounteren.rdata
        m.hcounteren := hcounteren.rdata
      case _ =>
    }
    mod match {
      case m: HasStateenBundle =>
        m.fromMstateen0 := mstateen0.regOut
        m.fromMstateen1 := mstateen1.regOut
        m.fromMstateen2 := mstateen2.regOut
        m.fromMstateen3 := mstateen3.regOut
        m.fromHstateen0 := hstateen0.regOut
        m.privState     := privState
      case _ =>
    }
    mod match {
      case m: HasDebugStopBundle =>
        m.debugModeStopCount := debugModeStopCount
        m.debugModeStopTime  := debugModeStopTimeNext
        m.unprivCountUpdate  := unprivCountUpdate
      case _ =>
    }
    mod match {
      case m: HasNmipBundle =>
        m.nmip := nmip.asUInt.orR
      case _ =>
    }
    mod match {
      case m: HasMachineFlushL2Bundle =>
        m.l2FlushDone := io.fromTop.l2FlushDone
      case _ =>
    }
  }

  trapEntryMNEvent.valid  := (isRnmiTrap || dbltrpToMN) && !entryDebugMode && !debugMode && mnstatus.regOut.NMIE
  trapEntryMEvent .valid  := hasTrap && entryPrivState.isModeM && !dbltrpToMN && !entryDebugMode && !debugMode && !isRnmiTrap && mnstatus.regOut.NMIE
  trapEntryHSEvent.valid  := hasTrap && entryPrivState.isModeHS && !entryDebugMode && !debugMode && !isRnmiTrap && mnstatus.regOut.NMIE
  trapEntryVSEvent.valid  := hasTrap && entryPrivState.isModeVS && !entryDebugMode && !debugMode && !isRnmiTrap && mnstatus.regOut.NMIE

  Seq(trapEntryMEvent, trapEntryMNEvent, trapEntryHSEvent, trapEntryVSEvent, trapEntryDEvent).foreach { eMod =>
    eMod.in match {
      case in: TrapEntryEventInput =>
        in.causeNO := trapHandleMod.io.out.causeNO
        in.trapPc := trapPC
        in.trapPcGPA := trapPCGPA // only used by trapEntryMEvent & trapEntryHSEvent
        in.trapInst := io.trapInst
        in.fetchMalTval := io.fetchMalTval
        in.isCrossPageIPF := trapIsCrossPageIPF
        in.isHls := trapIsHls
        in.isFetchMalAddr := trapIsFetchMalAddr
        in.trigger := trigger
        in.trapIsForVSnonLeafPTE := trapIsForVSnonLeafPTE
        in.hasDTExcp := hasDTExcp
        in.satpFlushFirstFetchFault := trapIsSatpFlushFirstFetchFault

        in.iMode.PRVM := Mux(trapIsSatpFlushFirstFetchFault, oldPrivState.PRVM, PRVM)
        in.iMode.V := Mux(trapIsSatpFlushFirstFetchFault, oldPrivState.V, V)
        in.ZicfilpELP.foreach { sink =>
          sink := Mux(hasTrap, io.fromRob.trap.bits.ZicfilpELP.get, io.ZicfilpELP.getOrElse(false.B))
        }
        // when NMIE is zero, force to behave as MPRV is zero
        in.dMode.PRVM := Mux(mstatus.regOut.MPRV.asBool && mnstatus.regOut.NMIE.asBool, mstatus.regOut.MPP, PRVM)
        in.dMode.V := V.asUInt.asBool || mstatus.regOut.MPRV && mnstatus.regOut.NMIE.asBool && (mstatus.regOut.MPP =/= PrivMode.M) && mstatus.regOut.MPV

        in.privState := privState
        in.mstatus := mstatus.regOut
        in.hstatus := hstatus.regOut
        in.sstatus := mstatus.sstatus
        in.vsstatus := vsstatus.regOut

        in.menvcfg := menvcfg.regOut
        in.henvcfg := henvcfg.regOut

        in.satp  := satp.regOut
        in.vsatp := vsatp.regOut
        in.hgatp := hgatp.regOut
        in.oldSatp  := Mux(trapIsSatpFlushFirstFetchFault,
                        Cat(oldSatpMode, 0.U((XLEN - SatpMode.getWidth).W)).asTypeOf(in.oldSatp),
                        satp.regOut)
        in.oldVsatp := Mux(trapIsSatpFlushFirstFetchFault,
                        Cat(oldVsatpMode, 0.U((XLEN - SatpMode.getWidth).W)).asTypeOf(in.oldVsatp),
                        vsatp.regOut)
        if (HasBitmapCheck) {
          in.mbmc := mbmc.get.regOut
        } else {
          in.mbmc := DontCare
        }
        in.mmpt.foreach(_ := mmpt.get.regOut)

        in.memExceptionVAddr := io.fromMem.excpVA
        in.memExceptionGPAddr := io.fromMem.excpGPA
        in.memExceptionIsForVSnonLeafPTE := io.fromMem.excpIsForVSnonLeafPTE

        in.virtualInterruptIsHvictlInject := trapInterrupt.virtualInterruptIsHvictlInject
        in.hvictlIID := trapInterrupt.interruptVec.bits
    }
  }

  mnretEvent.valid := legalMNret
  mnretEvent.in match {
    case in =>
      in.mstatus := mstatus.regOut
      in.vsstatus := vsstatus.regOut
      in.mnepc   := mnepc.regOut
      in.mnstatus:= mnstatus.regOut
      in.satp := satp.regOut
      in.vsatp := vsatp.regOut
      in.hgatp := hgatp.regOut
  }

  mretEvent.valid := legalMret
  mretEvent.in match {
    case in =>
      in.mstatus := mstatus.regOut
      in.vsstatus := vsstatus.regOut
      in.mepc := mepc.regOut
      in.satp := satp.regOut
      in.vsatp := vsatp.regOut
      in.hgatp := hgatp.regOut
  }

  sretEvent.valid := legalSret
  sretEvent.in match {
    case in =>
      in.privState := privState
      in.mstatus := mstatus.regOut
      in.hstatus := hstatus.regOut
      in.vsstatus := vsstatus.regOut
      in.sepc := sepc.regOut
      in.vsepc := vsepc.regOut
      in.satp := satp.regOut
      in.vsatp := vsatp.regOut
      in.hgatp := hgatp.regOut
  }

  dretEvent.valid := legalDret
  dretEvent.in match {
    case in =>
      in.dcsr := dcsr.regOut
      in.dpc  := dpc.regOut
      in.mstatus := mstatus.regOut
      in.vsstatus := vsstatus.regOut
      in.satp := satp.regOut
      in.vsatp := vsatp.regOut
      in.hgatp := hgatp.regOut
  }

  PRVM := MuxCase(
    PRVM,
    events.filter(_.out.isInstanceOf[EventUpdatePrivStateOutput]).map {
      x => x.out match {
        case xx: EventUpdatePrivStateOutput => (xx.privState.valid -> xx.privState.bits.PRVM)
      }
    }
  )

  // H_EXT_CTRL(hasHext): [STATE] 关闭 H 时内部 V 恒为 Off，统一阻止 trap/xRET 恢复 V；仅复位为 0 或屏蔽读回值不够。
  // H_EXT_CTRL(hasHext): MPV、SPV、MNPV、dcsr.V 的有效值也须为 0，包含硬件事件更新，保证返回目标/地址翻译选择一致。
  nextV := MuxCase(
    V,
    events.filter(_.out.isInstanceOf[EventUpdatePrivStateOutput]).map {
      x => x.out match {
        case xx: EventUpdatePrivStateOutput => (xx.privState.valid -> xx.privState.bits.V)
      }
    }
  )

  debugMode := MuxCase(
    debugMode,
    Seq(
      dretEvent.out.debugMode.valid -> dretEvent.out.debugMode.bits,
      trapEntryDEvent.out.debugMode.valid -> trapEntryDEvent.out.debugMode.bits
    )
  )

  debugIntrEnable := MuxCase(
    debugIntrEnable,
    Seq(
      dretEvent.out.debugIntrEnable.valid -> dretEvent.out.debugIntrEnable.bits,
      trapEntryDEvent.out.debugIntrEnable.valid -> trapEntryDEvent.out.debugIntrEnable.bits
    )
  )

  // perf
  val addrInPerfCnt = (wenLegal || ren) && (
    (addr >= CSRs.mcycle.U) && (addr <= CSRs.mhpmcounter31.U) ||
    (addr >= CSRs.cycle.U) && (addr <= CSRs.hpmcounter31.U) ||
    (addr === CSRs.sireg.U) && (Iselect.isInSmcdeleg(siselect.rdata))
  ) ||
  ren && (
    (addr === CSRs.vstopi.U) || (addr === CSRs.vstopei.U) ||
    (addr === CSRs.stopi.U) || (addr === CSRs.stopei.U) ||
    (addr === CSRs.mtopi.U) || (addr === CSRs.mtopei.U)
  )

  val resetSatp = WireInit(false.B)
  // flush
  if (HasBitmapCheck) {
    resetSatp := Cat(Seq(satp, vsatp, hgatp, mbmc.get).map(_.addr.U === addr)).orR && wenLegalReg // write to satp will cause the pipeline be flushed
  } else if (HasMptCheck) {
     resetSatp := Cat(Seq(satp, vsatp, hgatp, mmpt.get).map(_.addr.U === addr)).orR && wenLegalReg
  } else {
    resetSatp := Cat(Seq(satp, vsatp, hgatp).map(_.addr.U === addr)).orR && wenLegalReg // write to satp will cause the pipeline be flushed
  }

  val floatStatusOnOff = mstatus.w.wen && (
    mstatus.w.wdataFields.FS === ContextStatus.Off && mstatus.regOut.FS =/= ContextStatus.Off ||
    mstatus.w.wdataFields.FS =/= ContextStatus.Off && mstatus.regOut.FS === ContextStatus.Off
  ) || mstatus.wAliasSstatus.wen && (
    mstatus.wAliasSstatus.wdataFields.FS === ContextStatus.Off && mstatus.regOut.FS =/= ContextStatus.Off ||
    mstatus.wAliasSstatus.wdataFields.FS =/= ContextStatus.Off && mstatus.regOut.FS === ContextStatus.Off
  ) || vsstatus.w.wen && (
    vsstatus.w.wdataFields.FS === ContextStatus.Off && vsstatus.regOut.FS =/= ContextStatus.Off ||
    vsstatus.w.wdataFields.FS =/= ContextStatus.Off && vsstatus.regOut.FS === ContextStatus.Off
  )

  val vectorStatusOnOff = mstatus.w.wen && (
    mstatus.w.wdataFields.VS === ContextStatus.Off && mstatus.regOut.VS =/= ContextStatus.Off ||
    mstatus.w.wdataFields.VS =/= ContextStatus.Off && mstatus.regOut.VS === ContextStatus.Off
  ) || mstatus.wAliasSstatus.wen && (
    mstatus.wAliasSstatus.wdataFields.VS === ContextStatus.Off && mstatus.regOut.VS =/= ContextStatus.Off ||
    mstatus.wAliasSstatus.wdataFields.VS =/= ContextStatus.Off && mstatus.regOut.VS === ContextStatus.Off
  ) || vsstatus.w.wen && (
    vsstatus.w.wdataFields.VS === ContextStatus.Off && vsstatus.regOut.VS =/= ContextStatus.Off ||
    vsstatus.w.wdataFields.VS =/= ContextStatus.Off && vsstatus.regOut.VS === ContextStatus.Off
  )

  val triggerFrontendChange = Wire(Bool())
  val triggerBpGateChange = Wire(Bool())
  val icountConfigChange = Wire(Bool())

  val vstartChange = vstart.w.wen && (
    vstart.w.wdata === 0.U && vstart.regOut.vstart.asUInt =/= 0.U ||
    vstart.w.wdata =/= 0.U && vstart.regOut.vstart.asUInt === 0.U
  )

  // flush pipe when write frm and data > 4 or write fcsr and data[7:5] > 4 or write frm/fcsr and frm is reserved
  val frmIsReserved = fcsr.frm(2) && fcsr.frm(1, 0).orR
  val frmWdataReserved = fcsr.wAliasFfm.wdata(2) && fcsr.wAliasFfm.wdata(1, 0).orR
  val fcsrWdataReserved = fcsr.w.wdata(7) && fcsr.w.wdata(6, 5).orR
  val frmChange = fcsr.wAliasFfm.wen && (!frmIsReserved && frmWdataReserved || frmIsReserved && !frmWdataReserved) ||
    fcsr.w.wen && (!frmIsReserved && fcsrWdataReserved || frmIsReserved && !fcsrWdataReserved)

  // flush pipe when write xcontext.
  val writeContext = Cat(Seq(mcontext, hcontext, scontext).map(_.addr.U === addr)).orR && wenLegalReg

  // Zicfilp: younger instructions may already have been decoded with the old xLPE value.
  val zicfilpLPEChange = if (HasZicfilp) {
    Seq(
      mseccfg.w.wen && mseccfg.w.wdataFields.MLPE =/= mseccfg.regOut.MLPE,
      menvcfg.w.wen && menvcfg.w.wdataFields.LPE =/= menvcfg.regOut.LPE,
      henvcfg.w.wen && henvcfg.w.wdataFields.LPE =/= henvcfg.regOut.LPE,
      senvcfg.w.wen && senvcfg.w.wdataFields.LPE =/= senvcfg.regOut.LPE,
    ).reduce(_ || _)
  } else {
    false.B
  }

  val flushPipe = resetSatp ||
    triggerFrontendChange || triggerBpGateChange || icountConfigChange || floatStatusOnOff || vectorStatusOnOff ||
    vstartChange || frmChange || writeContext || zicfilpLPEChange

  /**
   * Look up id in vsMapS and sMapVS.
   * If id is in vsMapS, use vsMapS(id) when under VS mode,
   *                         id under other modes
   * Else If id is in sMapVS, use 0 when under VS mode,
   *                              id under modes except VS
   * Else, use id as read address
   * Use read address to look up rdata in csrRwMap
   */
  private val rdata = Mux1H(csrRwMap.map { case (id, (_, rdata)) =>
    if (vsMapS.contains(id)) {
      ((isModeVS && addr === vsMapS(id).U) || !isModeVS && addr === id.U) -> rdata
    } else if (sMapVS.contains(id)) {
      (!isModeVS && addr === id.U) -> rdata
    } else {
      (raddr === id.U) -> rdata
    }
  })

  private val rwMask = 0xc00
  private val csrOutMapFilter = csrOutMap.filter { case (id, _) => (id & rwMask) != rwMask }

  private val regOut = Mux1H(csrOutMapFilter.map { case (id, regOut) =>
    if (vsMapS.contains(id)) {
      ((isModeVS && addr === vsMapS(id).U) || !isModeVS && addr === id.U) -> regOut
    } else if (sMapVS.contains(id)) {
      (!isModeVS && addr === id.U) -> regOut
    } else {
      (raddr === id.U) -> regOut
    }
  })

  private val noCSRIllegal = (ren || wen) && Cat(csrRwMap.keys.toSeq.sorted.map(csrAddr => !(addr === csrAddr.U))).andR

  private val noCSRIllegalReg = RegEnable(noCSRIllegal, ren || wen)

  private val s_idle :: s_waitIMSIC :: s_finish :: Nil = Enum(3)

  /** the state machine of newCSR module */
  private val state = RegInit(s_idle)
  /** the next state of newCSR */
  private val stateNext = WireInit(state)
  state := stateNext

  /**
   * Asynchronous access operation of CSR. Check whether an access is asynchronous when read/write-enable is high.
   * AIA registers are designed to be access asynchronously, so newCSR will wait for response.
   **/
  private val asyncAccess = (wen || ren) && !(permitMod.io.out.EX_II || permitMod.io.out.EX_VI) && (
    mireg.addr.U === addr && miselect.inIMSICRange ||
    sireg.addr.U === addr && ((!V.asUInt.asBool && siselect.inIMSICRange) || (V.asUInt.asBool && vsiselect.inIMSICRange)) ||
    vsireg.addr.U === addr && vsiselect.inIMSICRange
  )

  /** State machine of newCSR */
  switch(state) {
    is(s_idle) {
      when(valid && redirectFlush) {
        stateNext := s_idle
      }.elsewhen(valid && asyncAccess) {
        stateNext := s_waitIMSIC
      }.elsewhen(valid) {
        stateNext := s_finish
      }
    }
    is(s_waitIMSIC) {
      when(redirectFlush) {
        stateNext := s_idle
      }.elsewhen(fromAIA.rdata.valid) {
        when(io.out.ready) {
          stateNext := s_idle
        }.otherwise {
          stateNext := s_finish
        }
      }
    }
    is(s_finish) {
      when(redirectFlush || io.out.ready) {
        stateNext := s_idle
      }
    }
  }


  // Todo: check IMSIC EX_II and EX_VI
  private val imsicIllegal = fromAIA.rdata.valid && fromAIA.rdata.bits.illegal
  private val imsic_EX_II = imsicIllegal && !V.asUInt.asBool
  private val imsic_EX_VI = imsicIllegal && V.asUInt.asBool

  /** Set io.in.ready when state machine is ready to receive a new request synchronously */
  io.in.ready := (state === s_idle)

  /**
   * Valid signal of newCSR output.
   * When in IDLE state, when input_valid is high, we set it.
   * When in waitIMSIC state, and the next state is IDLE, we set it.
   **/

  /** Data that have been read before,and should be stored because output not fired */
  val normalCSRValid = state === s_idle && valid && !asyncAccess
  val waitIMSICValid = state === s_waitIMSIC && fromAIA.rdata.valid
  val claimAIA = mtopei.w.wen | stopei.w.wen | vstopei.w.wen

  io.out.valid := (waitIMSICValid || state === s_finish) && !redirectFlush
  io.out.bits.EX_II := DataHoldBypass(Mux1H(Seq(
    normalCSRValid -> (permitMod.io.out.EX_II || noCSRIllegal),
    waitIMSICValid -> imsic_EX_II,
  )), false.B, normalCSRValid || waitIMSICValid)
  io.out.bits.EX_VI := DataHoldBypass(Mux1H(Seq(
    normalCSRValid -> permitMod.io.out.EX_VI,
    waitIMSICValid -> imsic_EX_VI,
  )), false.B, normalCSRValid || waitIMSICValid)
  io.out.bits.flushPipe := flushPipe
  io.out.bits.retELP.foreach { out =>
    def targetLPE(targetPrv: UInt, targetVirtual: Bool): Bool = MuxCase(false.B, Seq(
      (targetPrv === PrivMode.M.asUInt) -> mseccfg.regOut.MLPE.asBool,
      (targetPrv === PrivMode.S.asUInt && !targetVirtual) -> menvcfg.regOut.LPE.asBool,
      (targetPrv === PrivMode.S.asUInt && targetVirtual) -> henvcfg.regOut.LPE.asBool,
      (targetPrv === PrivMode.U.asUInt) -> senvcfg.regOut.LPE.asBool,
    ))

    val sretPELP = Mux(isModeVS, vsstatus.regOut.SPELP.asBool, mstatus.regOut.SPELP.asBool)
    val restoredELP = MuxCase(false.B, Seq(
      legalMNret -> (mnstatus.regOut.MNPELP.asBool && targetLPE(mnretEvent.out.privState.bits.PRVM.asUInt, mnretEvent.out.privState.bits.V.asBool)),
      legalMret  -> (mstatus.regOut.MPELP.asBool && targetLPE(mretEvent.out.privState.bits.PRVM.asUInt, mretEvent.out.privState.bits.V.asBool)),
      legalSret  -> (sretPELP && targetLPE(sretEvent.out.privState.bits.PRVM.asUInt, sretEvent.out.privState.bits.V.asBool)),
      legalDret  -> (dcsr.regOut.PELP.asBool && targetLPE(dretEvent.out.privState.bits.PRVM.asUInt, dretEvent.out.privState.bits.V.asBool)),
    ))
    out := DataHoldBypass(restoredELP, false.B, normalCSRValid)
  }

  /** Prepare read data for output */
  io.out.bits.rData := DataHoldBypass(
    Mux1H(Seq(
      (io.in.fire || claimAIA) -> rdata,
      fromAIA.rdata.valid -> fromAIA.rdata.bits.data
    )), 0.U(64.W), io.in.fire || fromAIA.rdata.valid || claimAIA)
  io.out.bits.regOut := regOut
  io.out.bits.isPerfCnt := DataHoldBypass(addrInPerfCnt, false.B, io.in.fire)

  io.status.privState := privState
  io.status.fpState.frm := fcsr.frm
  io.status.fpState.off := mstatus.regOut.FS === ContextStatus.Off
  io.status.vecState.vstart := vstart.rdata.asUInt
  io.status.vecState.vxsat := vcsr.vxsat
  io.status.vecState.vxrm := vcsr.vxrm
  io.status.vecState.vcsr := vcsr.rdata.asUInt
  io.status.vecState.vl := vl.rdata.asUInt
  io.status.vecState.vtype := vtype.rdata.asUInt // Todo: check correct
  io.status.vecState.vlenb := vlenb.rdata.asUInt
  io.status.vecState.off := mstatus.regOut.VS === ContextStatus.Off
  io.status.interruptState.interruptVec := intrMod.io.out.interruptVec
  io.status.interruptState.debug  := intrMod.io.out.debug
  io.status.interruptState.nmi    := intrMod.io.out.nmi
  io.status.interruptState.irToHS := intrMod.io.out.irToHS
  io.status.interruptState.irToVS := intrMod.io.out.irToVS
  io.status.interruptState.virtualInterruptIsHvictlInject := intrMod.io.out.virtualInterruptIsHvictlInject
  io.status.wfiEvent := debugIntr || nmip.asUInt.orR ||
                        (mtopi.regOut.IID.asUInt =/= 0.U) ||
                        (stopi.regOut.IID.asUInt =/= 0.U) ||
                        vstopi.regOut.asUInt.orR
  io.status.debugMode := debugMode
  io.status.singleStepFlag := !debugMode && dcsr.regOut.STEP
  io.status.satp.valid  := satp.w.wen
  io.status.satp.bits   := satp.regOut.MODE.asUInt
  io.status.vsatp.valid := vsatp.w.wen
  io.status.vsatp.bits  := vsatp.regOut.MODE.asUInt

  private val nonDebugTrapEventValid = Cat(Seq(trapEntryMEvent, trapEntryMNEvent, trapEntryHSEvent, trapEntryVSEvent).map(_.valid)).asUInt.orR
  private val delayedPcFromXtvec = RegEnable(trapHandleMod.io.out.pcFromXtvec, nonDebugTrapEventValid)
  private val nonDebugTrapTargetPc = Wire(new TargetPCBundle)
  nonDebugTrapTargetPc.pc        := delayedPcFromXtvec
  nonDebugTrapTargetPc.raiseIPF  := io.status.instrAddrTransType.checkPageFault(delayedPcFromXtvec)
  nonDebugTrapTargetPc.raiseIAF  := io.status.instrAddrTransType.checkAccessFault(delayedPcFromXtvec)
  nonDebugTrapTargetPc.raiseIGPF := io.status.instrAddrTransType.checkGuestPageFault(delayedPcFromXtvec)

  private val trapTargetUpdate = RegNext(nonDebugTrapEventValid, false.B) || trapEntryDEvent.out.targetPc.valid
  io.trapTargetPc.valid := trapTargetUpdate
  io.trapTargetPc.bits := DataHoldBypass(
    Mux(
      trapEntryDEvent.out.targetPc.valid,
      trapEntryDEvent.out.targetPc.bits,
      nonDebugTrapTargetPc,
    ),
    trapTargetUpdate
  )

  private val xretTargetUpdate = mnretEvent.out.targetPc.valid || mretEvent.out.targetPc.valid || sretEvent.out.targetPc.valid || dretEvent.out.targetPc.valid
  io.xretTargetPc.valid := xretTargetUpdate
  private val targetCeReEntryDmode = WireInit(0.U.asTypeOf(trapEntryDEvent.out.targetPc.bits))
  targetCeReEntryDmode.pc := DebugEntry.U

  io.xretTargetPc.bits := DataHoldBypass(
    Mux(ceReEntryDmode,
      targetCeReEntryDmode,
      Mux1H(Seq(
        mnretEvent.out.targetPc.valid -> mnretEvent.out.targetPc.bits,
        mretEvent.out.targetPc.valid  -> mretEvent.out.targetPc.bits,
        sretEvent.out.targetPc.valid  -> sretEvent.out.targetPc.bits,
        dretEvent.out.targetPc.valid  -> dretEvent.out.targetPc.bits,
      ))),
    xretTargetUpdate
  )

  // TraceRTL takes trap/xret targets from the trace instead of the modeled CSR state.
  if (env.TraceRTLMode) {
    def traceTargetPc(target: UInt): TargetPCBundle = {
      val out = WireInit(0.U.asTypeOf(new TargetPCBundle))
      out.pc := SignExt(target, XLEN)
      out
    }
    val traceTrapUpdate = RegNext(io.fromRob.trap.valid, false.B)
    io.trapTargetPc.valid := traceTrapUpdate
    io.trapTargetPc.bits := DataHoldBypass(
      RegEnable(traceTargetPc(io.fromRob.trap.bits.tracertlInfo.get.target), io.fromRob.trap.valid),
      traceTrapUpdate
    )
    io.xretTargetPc.bits := DataHoldBypass(
      Mux(ceReEntryDmode, targetCeReEntryDmode, traceTargetPc(io.in.bits.tracertlInfo.get.target)),
      xretTargetUpdate
    )
  }

  /**
   * debug_begin
   */
  val tdata1Selected = Wire(new Tdata1Bundle)
  tdata1Selected := tdata1.rdata
  val dmodeInSelectedTrigger = tdata1Selected.DMODE.asBool
  val triggerCanWrite = dmodeInSelectedTrigger && debugMode || !dmodeInSelectedTrigger
  val tdata1Update  = tdata1.w.wen && triggerCanWrite
  val tdata2Update  = tdata2.w.wen && triggerCanWrite
  val tdata3Update  = tdata3.w.wen && triggerCanWrite
  val tdata1Vec = tdata1RegVec.map{ mod => {
    val tdata1Wire = Wire(new Tdata1Bundle)
    tdata1Wire := mod.rdata
    tdata1Wire
  }}
  val tdata3Vec = tdata3RegVec.map{ mod => {
    val tdata3Wire = Wire(new Tdata3Bundle)
    tdata3Wire := mod.rdata
    tdata3Wire
  }}

  val triggerCanRaiseBpExp = !(privState.isModeM && !mstatus.regOut.MIE ||
    medeleg.regOut.EX_BP && privState.isModeHS && !mstatus.sstatus.SIE ||
    medeleg.regOut.EX_BP && hedeleg.regOut.EX_BP && privState.isModeVS && !vsstatus.regOut.SIE)

  // Native triggers also obey reentrancy protection in the handler mode.
  // Trap entry clears that mode's xIE, so action0 is allowed only when the
  // breakpoint goes to a higher privilege. RNMI retains MIE unchanged.
  val handlerCanRaiseBreakpoint = MuxCase(false.B, Seq(
    trapEntryMNEvent.valid -> mstatus.regOut.MIE.asBool,
    trapEntryHSEvent.valid -> !medeleg.regOut.EX_BP.asBool,
    trapEntryVSEvent.valid -> !(medeleg.regOut.EX_BP.asBool && hedeleg.regOut.EX_BP.asBool),
  ))

  // Match the trap while its source mode/context is still current. DecodeDebug
  // marks the handler's instructions before they split into uops.
  val trapTriggerMatcher = Module(new TrapTriggerMatcher)
  trapTriggerMatcher.in.trap.valid := hasTrap && nonDebugTrapEventValid
  trapTriggerMatcher.in.trap.bits := Mux1H(Seq(
    trapEntryMEvent.valid -> trapEntryMEvent.out.mcause.bits,
    trapEntryMNEvent.valid -> trapEntryMNEvent.out.mncause.bits,
    trapEntryHSEvent.valid -> trapEntryHSEvent.out.scause.bits,
    trapEntryVSEvent.valid -> trapEntryVSEvent.out.vscause.bits,
  ))
  trapTriggerMatcher.in.isNmi := isRnmiTrap
  trapTriggerMatcher.in.privState := privState
  trapTriggerMatcher.in.debugMode := debugMode
  trapTriggerMatcher.in.canRaiseBreakpoint := handlerCanRaiseBreakpoint
  trapTriggerMatcher.in.tdata1 := tdata1Vec
  trapTriggerMatcher.in.tdata2 := VecInit(tdata2RegVec.map(_.rdata))
  trapTriggerMatcher.in.tdata3 := tdata3Vec
  trapTriggerMatcher.in.scontext := scontext.regOut.ALL.asUInt
  trapTriggerMatcher.in.mhcontext := mcontext.regOut.HCONTEXT.asUInt
  trapTriggerMatcher.in.satpAsid := satp.regOut.ASID.asUInt
  trapTriggerMatcher.in.vsatpAsid := vsatp.regOut.ASID.asUInt
  trapTriggerMatcher.in.vmid := hgatp.regOut.VMID.asUInt

  val matchedTrapTriggerAction = trapTriggerMatcher.out.action
  io.toDecode.trapTrigger.valid := hasTrap
  // Convert architectural action0 to the pipeline's native-trigger BP code
  // before leaving CSR. DebugMode and None already use pipeline encodings.
  io.toDecode.trapTrigger.bits := Mux(
    matchedTrapTriggerAction === TrigAction.BreakpointExp.asUInt,
    Mux(handlerCanRaiseBreakpoint, TriggerAction.OtherTrigger, TriggerAction.None),
    matchedTrapTriggerAction)

  val debugMod = Module(new Debug)
  debugMod.io.in.trapInfo.valid            := hasTrap
  debugMod.io.in.trapInfo.bits.trapVec     := trapVec.asUInt
  debugMod.io.in.trapInfo.bits.isDebugIntr := trapInterrupt.debug
  debugMod.io.in.trapInfo.bits.isInterrupt := trapIsInterrupt
  debugMod.io.in.trapInfo.bits.trigger     := trigger
  debugMod.io.in.trapInfo.bits.criticalErrorState := criticalErrorState
  debugMod.io.in.privState                 := privState
  debugMod.io.in.debugMode                 := debugMode
  debugMod.io.in.dcsr                      := dcsr.regOut
  debugMod.io.in.tselect                   := tselect.regOut
  debugMod.io.in.tdata1Vec                 := tdata1Vec
  debugMod.io.in.tdata3Vec                 := tdata3Vec
  debugMod.io.in.tdata1Selected            := tdata1.rdata
  debugMod.io.in.tdata2Selected            := tdata2.rdata
  debugMod.io.in.scontext                  := scontext.regOut.ALL.asUInt
  debugMod.io.in.mhcontext                 := mcontext.regOut.HCONTEXT.asUInt
  debugMod.io.in.satpAsid                  := satp.regOut.ASID.asUInt
  debugMod.io.in.vsatpAsid                 := vsatp.regOut.ASID.asUInt
  debugMod.io.in.hgatpVmid                 := hgatp.regOut.VMID.asUInt
  debugMod.io.in.tdata1Update              := tdata1Update
  debugMod.io.in.tdata2Update              := tdata2Update
  debugMod.io.in.tdata3Update              := tdata3Update
  debugMod.io.in.tdata1Wdata               := wdata
  debugMod.io.in.triggerCanRaiseBpExp      := triggerCanRaiseBpExp

  val icountMod = Module(new IcountController)
  val modifyIcount = tdata1Update && tselect.rdata === 0.U &&
    (tdata1Vec.head.TYPE === Tdata1Type.Icount || wdata(63, 60) === Tdata1Type.Icount.asUInt)
  icountMod.in.tdata1 := tdata1Vec.head
  icountMod.in.priv := privState
  icountMod.in.contextMatch := debugMod.io.out.icountContextMatch
  icountMod.in.debugMode := debugMode
  icountMod.in.canRaiseBreakpoint := triggerCanRaiseBpExp
  icountMod.in.modifyIcount := modifyIcount
  icountMod.in.trap.valid := hasTrap
  icountMod.in.trap.bits.isInterrupt := trapIsInterrupt
  icountMod.in.trap.bits.breakpoint := trapVec(ExceptionNO.breakPoint)
  icountMod.in.trap.bits.trigger := trigger
  icountMod.in.trap.bits.toDebug := entryDebugMode
  icountMod.in.event <> io.icountEvent
  io.status.icount := icountMod.out.response
  icountConfigChange := modifyIcount || tdata3Update && tselect.rdata === 0.U && tdata1Vec.head.TYPE === Tdata1Type.Icount
  tdata1RegVec.zipWithIndex.foreach { case (mod: HasIcountUpdate, idx) =>
    mod.icountUpdate.valid := (idx == 0).B && icountMod.out.update.valid
    mod.icountUpdate.bits := icountMod.out.update.bits
  }

  entryDebugMode := debugMod.io.out.hasDebugTrap && !debugMode

  // RNMI and double-trap use the CSR trap machinery as well. Export the entry
  // event so ArchZicfilp can clear live ELP even when the entry is not exposed
  // as an ordinary ROB exception at the CtrlBlock boundary.
  io.status.zicfilpEntryClear.foreach { clear =>
    clear := entryDebugMode || isRnmiTrap || dbltrpToMN
  }

  trapEntryDEvent.valid                           := entryDebugMode
  trapEntryDEvent.in.hasDebugIntr                 := debugMod.io.out.hasDebugIntr
  trapEntryDEvent.in.debugMode                    := debugMode
  trapEntryDEvent.in.hasTrap                      := hasTrap
  trapEntryDEvent.in.hasSingleStep                := debugMod.io.out.hasSingleStep
  trapEntryDEvent.in.triggerEnterDebugMode        := debugMod.io.out.triggerEnterDebugMode
  trapEntryDEvent.in.hasDebugEbreakException      := debugMod.io.out.hasDebugEbreakException
  trapEntryDEvent.in.breakPoint                   := debugMod.io.out.breakPoint
  trapEntryDEvent.in.criticalErrorStateEnterDebug := debugMod.io.out.criticalErrorStateEnterDebug
  trapEntryDEvent.in.holdDpc                      := holdDpc

  for(idx <- 0 until TriggerNum) {
    val tdata1Pre = Wire(new Tdata1Bundle)
    val mcontrol6Pre = Wire(new Mcontrol6)
    tdata1Pre := (if (idx > 0) tdata1RegVec(idx - 1) else tdata1RegVec(idx)).rdata.asUInt
    mcontrol6Pre := tdata1Pre.DATA.asUInt
    val canWriteDmode = WireInit(false.B)
    canWriteDmode := (if (idx > 0) (Mux(tdata1Pre.isMcontrol6 && mcontrol6Pre.CHAIN.asBool, tdata1Pre.DMODE.asBool, true.B)) && debugMode else debugMode).asBool

    val tdata1Next = Wire(new Tdata1Bundle)
    tdata1Next := (if (idx < TriggerNum - 1) tdata1RegVec(idx + 1) else tdata1RegVec(idx)).rdata.asUInt
    val dmodeNextTrigger = WireInit(false.B)
    dmodeNextTrigger := (if (idx < TriggerNum - 1) tdata1Next.TYPE.isLegal && tdata1Next.DMODE.asBool else false.B)

    tdata1RegVec(idx) match {
      case m: HasTriggerBundle =>
        m.canWriteDmode := canWriteDmode
        m.chainable := debugMod.io.out.newTriggerChainIsLegal
        m.dmodeNextTrigger := dmodeNextTrigger
      case _ =>
    }
  }

  tdata1RegVec.zip(tdata2RegVec).zip(tdata3RegVec).zipWithIndex.map { case (((mod1, mod2), mod3), idx) => {
    mod1.w.wen    := tdata1Update && (tselect.rdata === idx.U)
    mod1.w.wdata  := wdata
    mod2.w.wen    := tdata2Update && (tselect.rdata === idx.U)
    mod2.w.wdata  := wdata
    mod3.w.wen    := tdata3Update && (tselect.rdata === idx.U)
    mod3.w.wdata  := wdata
  }}

  triggerFrontendChange := debugMod.io.out.triggerFrontendChange
  // The frontend applies triggerCanRaiseBpExp when instructions are fetched.
  // Refetch when CSR writes change the MIE/SIE gate of the current mode while fetch triggers are enabled.
  // Compare the effective write values: MDT/SDT can clear MIE/SIE even if their wdata bits do not change.
  val mstatusWriteMIE = mstatus.w.wdataFields.MIE && !mstatus.w.wdataFields.MDT
  // Match MstatusModule's alias write: with DTE=0, the stored SDT is retained and still clears SIE.
  val sstatusWriteSDT = Mux(menvcfg.regOut.DTE.asBool, mstatus.wAliasSstatus.wdataFields.SDT.asBool, mstatus.regOut.SDT.asBool)
  val sstatusWriteSIE = mstatus.wAliasSstatus.wdataFields.SIE && !sstatusWriteSDT
  val vsstatusWriteSDT = menvcfg.regOut.DTE && henvcfg.regOut.DTE && vsstatus.w.wdataFields.SDT
  val vsstatusWriteSIE = vsstatus.w.wdataFields.SIE && !vsstatusWriteSDT
  // Only the current mode's delegated breakpoint gate is affected by its interrupt enable.
  triggerBpGateChange := (debugMod.io.out.frontendTrigger.tEnableVec.asUInt.orR || tdata1Vec.head.TYPE === Tdata1Type.Icount) && (
    privState.isModeM && mstatus.w.wen && mstatusWriteMIE =/= mstatus.regOut.MIE.asBool ||
    privState.isModeHS && medeleg.regOut.EX_BP &&
      mstatus.wAliasSstatus.wen && sstatusWriteSIE =/= mstatus.regOut.SIE.asBool ||
    privState.isModeVS && medeleg.regOut.EX_BP && hedeleg.regOut.EX_BP &&
      vsstatus.w.wen && vsstatusWriteSIE =/= vsstatus.regOut.SIE.asBool
  )

  io.status.frontendTrigger := debugMod.io.out.frontendTrigger
  io.status.memTrigger      := debugMod.io.out.memTrigger

  mcontext.fromHcontext <> hcontext.toMcontext
  hcontext.fromMcontext <> mcontext.toHcontext
  /**
   * debug_end
   */

  // trace
  val privForTrace = Mux(debugMode,
    Priv.D,
    Mux1H(
      Seq(privState.isModeM, privState.isModeHS, privState.isModeVS, privState.isModeHU, privState.isModeVU),
      Seq(Priv.M,            Priv.HS,            Priv.VS,            Priv.HU,            Priv.VU)
    )
  )
  val xret = legalDret || legalMNret || legalMret || legalSret
  val currentPriv = privForTrace
  val lastPriv = RegEnable(privForTrace, Priv.M, (xret || io.fromRob.trap.valid))

  io.status.traceCSR.lastPriv       := lastPriv
  io.status.traceCSR.currentPriv    := privForTrace
  io.status.traceCSR.cause := Mux1H(
    Seq(privState.isModeM, privState.isModeHS, privState.isModeVS),
    Seq(mcause.rdata,      scause.rdata,       vscause.rdata)
  )
  io.status.traceCSR.tval  := Mux1H(
    Seq(privState.isModeM, privState.isModeHS, privState.isModeVS),
    Seq(mtval.rdata,       stval.rdata,        vstval.rdata)
  )
  io.status.traceCSR.mstatus  := mstatus.regOut.asUInt

  /**
   * perf_begin
   * perf number: 29 (frontend 8, ctrlblock 8, memblock 8, huancun 5)
   */
  val csrevents = mhpmevents.slice(24, 29).map(_.rdata)

  val hcEvents = Wire(Vec(numPCntHc * coreParams.L2NBanks, new PerfEvent))
  for (i <- 0 until numPCntHc * coreParams.L2NBanks) {
    hcEvents(i) := io.perf.perfEventsHc(i)
  }

  val hpmHc = HPerfMonitor(csrevents, hcEvents)
  val allPerfEvents = io.perf.perfEventsFrontend ++
    io.perf.perfEventsBackend ++
    io.perf.perfEventsLsu ++
    hpmHc.getPerf

  val countingEn        = RegInit(0.U.asTypeOf(Vec(perfCntNum, Bool())))
  val ofFromPerfCntVec  = Wire(Vec(perfCntNum, Bool()))
  val lcofiReqVec       = Wire(Vec(perfCntNum, Bool()))

  for(i <- 0 until perfCntNum) {
    mhpmcounters(i) match {
      case m: HasPerfCounterBundle =>
        m.countingEn        := countingEn(i)
        m.perf              := allPerfEvents(i)
        ofFromPerfCntVec(i) := m.toMhpmeventOF
      case _ =>
    }

    mhpmevents(i) match {
      case m: HasOfFromPerfCntBundle =>
        m.ofFromPerfCnt := ofFromPerfCntVec(i)
      case _ =>
    }

    val mhpmevent = Wire(new MhpmeventBundle)
    mhpmevent := mhpmevents(i).rdata
    lcofiReqVec(i) := ofFromPerfCntVec(i) && !mhpmevent.OF.asBool

    countingEn(i) := (privState.isModeM && !mhpmevent.MINH) ||
      (privState.isModeHS && !mhpmevent.SINH)  ||
      (privState.isModeHU && !mhpmevent.UINH)  ||
      (privState.isModeVS && !mhpmevent.VSINH) ||
      (privState.isModeVU && !mhpmevent.VUINH)
  }

  val lcofiReq = lcofiReqVec.asUInt.orR
  mip match {
    case m: HasLocalInterruptReqBundle =>
      m.lcofiReq := lcofiReq
    case _ =>
  }
  // Smcntrpmf extension
  mcycle match {
    case m: SmcntrpmfBundle =>
      m.countingEn := (privState.isModeM && !mcyclecfg.regOut.MINH) ||
        (privState.isModeHS && !mcyclecfg.regOut.SINH)  ||
        (privState.isModeHU && !mcyclecfg.regOut.UINH)  ||
        (privState.isModeVS && !mcyclecfg.regOut.VSINH) ||
        (privState.isModeVU && !mcyclecfg.regOut.VUINH)
    case _ =>
  }

  minstret match {
    case m: SmcntrpmfBundle =>
      m.countingEn := (privState.isModeM && !minstretcfg.regOut.MINH) ||
        (privState.isModeHS && !minstretcfg.regOut.SINH)  ||
        (privState.isModeHU && !minstretcfg.regOut.UINH)  ||
        (privState.isModeVS && !minstretcfg.regOut.VSINH) ||
        (privState.isModeVU && !minstretcfg.regOut.VUINH)
    case _ =>
  }
  /**
   * perf_end
   */

  /**
   * [[io.status.custom]] connection
   */
  io.status.custom.pfCtrl.l1I_pf_enable           := spfctl.regOut.L1I_PF_ENABLE.asBool
  io.status.custom.pfCtrl.l2_pf_enable            := spfctl.regOut.L2_PF_ENABLE.asBool
  io.status.custom.pfCtrl.l1D_pf_enable           := spfctl.regOut.L1D_PF_ENABLE.asBool
  io.status.custom.pfCtrl.l1D_pf_train_on_hit     := spfctl.regOut.L1D_PF_TRAIN_ON_HIT.asBool
  io.status.custom.pfCtrl.l1D_pf_enable_agt       := spfctl.regOut.L1D_PF_ENABLE_AGT.asBool
  io.status.custom.pfCtrl.l1D_pf_enable_pht       := spfctl.regOut.L1D_PF_ENABLE_PHT.asBool
  io.status.custom.pfCtrl.l1D_pf_active_threshold := spfctl.regOut.L1D_PF_ACTIVE_THRESHOLD.asUInt
  io.status.custom.pfCtrl.l1D_pf_active_stride    := spfctl.regOut.L1D_PF_ACTIVE_STRIDE.asUInt
  io.status.custom.pfCtrl.l1D_pf_stride_enable    := spfctl.regOut.L1D_PF_STRIDE_ENABLE.asBool
  io.status.custom.pfCtrl.l2_pf_store_only        := spfctl.regOut.L2_PF_STORE_ONLY.asBool
  io.status.custom.pfCtrl.l2_pf_recv_enable       := spfctl.regOut.L2_PF_RECV_ENABLE.asBool
  io.status.custom.pfCtrl.l2_pf_pbop_enable       := spfctl.regOut.L2_PF_PBOP_ENABLE.asBool
  io.status.custom.pfCtrl.l2_pf_vbop_enable       := spfctl.regOut.L2_PF_VBOP_ENABLE.asBool
  io.status.custom.pfCtrl.l2_pf_tp_enable         := spfctl.regOut.L2_PF_TP_ENABLE.asBool
  io.status.custom.pfCtrl.l2_pf_delay_latency     := spfctl.regOut.L2_PF_DELAY_LATENCY.asUInt
  io.status.custom.pfCtrl.l1D_pf_berti_enable     := spfctl.regOut.L1D_PF_BERTI_ENABLE.asBool
  io.status.custom.pfCtrl.l1D_pf_stream_enable    := spfctl.regOut.L1D_PF_STREAM_ENABLE.asBool
  io.status.custom.pfCtrl.l2_pf_cdp_enable        := spfctl.regOut.L2_PF_CDP_ENABLE.asBool

  io.status.custom.lvpredDisable          := slvpredctl.regOut.LVPRED_DISABLE.asBool
  io.status.custom.noSpecLoad            := slvpredctl.regOut.NO_SPEC_LOAD.asBool
  io.status.custom.storesetWaitStore     := slvpredctl.regOut.STORESET_WAIT_STORE.asBool
  io.status.custom.storesetNoFastWakeup := slvpredctl.regOut.STORESET_NO_FAST_WAKEUP.asBool
  io.status.custom.lvpredTimeout          := slvpredctl.regOut.LVPRED_TIMEOUT.asUInt

  io.status.custom.bpCtrl.ubtbEnable   := sbpctl.regOut.UBTB_ENABLE.asBool
  io.status.custom.bpCtrl.abtbEnable   := sbpctl.regOut.ABTB_ENABLE.asBool
  io.status.custom.bpCtrl.mbtbEnable   := sbpctl.regOut.MBTB_ENABLE.asBool
  io.status.custom.bpCtrl.tageEnable   := sbpctl.regOut.TAGE_ENABLE.asBool
  io.status.custom.bpCtrl.scEnable     := sbpctl.regOut.SC_ENABLE.asBool
  io.status.custom.bpCtrl.ittageEnable := sbpctl.regOut.ITTAGE_ENABLE.asBool
  io.status.custom.bpCtrl.rasEnable    := sbpctl.regOut.RAS_ENABLE.asBool
  if (HasBpuFlush) {
    io.status.custom.bpCtrl.bpuFlushEn       .get := sbpctl.regOut.BPU_FLUSH_EN       .get.asBool
    io.status.custom.bpCtrl.ubtbFlushEnable  .get := sbpctl.regOut.UBTB_FLUSH_ENABLE  .get.asBool
    io.status.custom.bpCtrl.abtbFlushEnable  .get := sbpctl.regOut.ABTB_FLUSH_ENABLE  .get.asBool
    io.status.custom.bpCtrl.mbtbFlushEnable  .get := sbpctl.regOut.MBTB_FLUSH_ENABLE  .get.asBool
    io.status.custom.bpCtrl.tageFlushEnable  .get := sbpctl.regOut.TAGE_FLUSH_ENABLE  .get.asBool
    io.status.custom.bpCtrl.scFlushEnable    .get := sbpctl.regOut.SC_FLUSH_ENABLE    .get.asBool
    io.status.custom.bpCtrl.ittageFlushEnable.get := sbpctl.regOut.ITTAGE_FLUSH_ENABLE.get.asBool
    io.status.custom.bpCtrl.rasFlushEnable   .get := sbpctl.regOut.RAS_FLUSH_ENABLE   .get.asBool
  }

  io.status.custom.sbufferTimeout                  := smblockctl.regOut.SBUFFER_TIMEOUT.asUInt
  io.status.custom.sbufferThreshold                := smblockctl.regOut.SBUFFER_THRESHOLD.asUInt
  io.status.custom.ldldVioCheckEnable            := smblockctl.regOut.LDLD_VIO_CHECK_ENABLE.asBool
  io.status.custom.softPrefetchEnable             := smblockctl.regOut.SOFT_PREFETCH_ENABLE.asBool
  io.status.custom.cacheErrorEnable               := smblockctl.regOut.CACHE_ERROR_ENABLE.asBool
  io.status.custom.uncacheWriteOutstandingEnable := smblockctl.regOut.UNCACHE_WRITE_OUTSTANDING_ENABLE.asBool
  io.status.custom.hdMisalignStEnable            := smblockctl.regOut.HD_MISALIGN_ST_ENABLE.asBool
  io.status.custom.hdMisalignLdEnable            := smblockctl.regOut.HD_MISALIGN_LD_ENABLE.asBool

  io.status.custom.fusionEnable           := srnctl.regOut.FUSION_ENABLE.asBool
  io.status.custom.highDensityRobCompressionEnable := srnctl.regOut.HIGH_DENSITY_ROB_COMPRESSION_ENABLE.asBool
  io.status.custom.wfiEnable              := srnctl.regOut.WFI_ENABLE.asBool && (!io.status.singleStepFlag) && !debugMode

  io.status.custom.powerDownEnable := mcorepwr.regOut.POWER_DOWN_ENABLE.asBool
  io.status.custom.commitStuckCheckEnable := mcorepwr.regOut.COMMIT_STUCK_CHECK_ENABLE.asBool

  io.status.custom.flushL2Enable := mflushpwr.regOut.FLUSH_L2_ENABLE.asBool

  io.status.instrAddrTransType.bare := privState.isModeM ||
    (!privState.isVirtual && satp.regOut.MODE === SatpMode.Bare) ||
    (privState.isVirtual && vsatp.regOut.MODE === SatpMode.Bare && hgatp.regOut.MODE === HgatpMode.Bare)
  io.status.instrAddrTransType.sv39 := !privState.isModeM && !privState.isVirtual && satp.regOut.MODE === SatpMode.Sv39 ||
    privState.isVirtual && vsatp.regOut.MODE === SatpMode.Sv39
  io.status.instrAddrTransType.sv48 := !privState.isModeM && !privState.isVirtual && satp.regOut.MODE === SatpMode.Sv48 ||
    privState.isVirtual && vsatp.regOut.MODE === SatpMode.Sv48
  io.status.instrAddrTransType.sv39x4 := privState.isVirtual && vsatp.regOut.MODE === SatpMode.Bare && hgatp.regOut.MODE === HgatpMode.Sv39x4
  io.status.instrAddrTransType.sv48x4 := privState.isVirtual && vsatp.regOut.MODE === SatpMode.Bare && hgatp.regOut.MODE === HgatpMode.Sv48x4
  assert(PopCount(io.status.instrAddrTransType.asUInt) === 1.U, "Exactly one inst trans type should be asserted")

  private val csrAccess = wenLegalReg || RegNext(ren)

  private val imsicAddrValid =
    csrAccess &&  addr === CSRs.mireg.U &&  miselect.inIMSICRange ||
    csrAccess &&  addr === CSRs.sireg.U && !isModeVS && siselect.inIMSICRange ||
    csrAccess && (addr === CSRs.sireg.U &&  isModeVS || addr === CSRs.vsireg.U) && vsiselect.inIMSICRange

  private val imsicAddr = Mux1H(Seq(
    (csrAccess &&  addr === CSRs.mireg.U) -> miselect.rdata,
    (csrAccess &&  addr === CSRs.sireg.U && !isModeVS) -> siselect.rdata,
    (csrAccess && (addr === CSRs.sireg.U &&  isModeVS || addr === CSRs.vsireg.U)) -> vsiselect.rdata,
  ))

  private val imsicAddrPrivState = Mux1H(Seq(
    (csrAccess &&  addr === CSRs.mireg.U) -> PrivState.ModeM,
    (csrAccess &&  addr === CSRs.sireg.U && !isModeVS) -> PrivState.ModeHS,
    (csrAccess && (addr === CSRs.sireg.U &&  isModeVS || addr === CSRs.vsireg.U)) -> PrivState.ModeVS,
  ))

  private val imsicWdataValid =
    mireg.w.wen  && miselect.inIMSICRange ||
    sireg.w.wen  && siselect.inIMSICRange ||
    vsireg.w.wen && vsiselect.inIMSICRange

  toAIA.addr.valid     := imsicAddrValid
  toAIA.addr.bits.addr := imsicAddr
  toAIA.addr.bits.prvm := imsicAddrPrivState.PRVM
  toAIA.addr.bits.v    := imsicAddrPrivState.V

  toAIA.wdata.valid := imsicWdataValid
  toAIA.wdata.bits.op := RegNext(io.in.bits.op)
  toAIA.wdata.bits.data := RegNext(io.in.bits.src)
  // H_EXT_CTRL(hasHext): [IRQ] 关闭 H 时 VGEIN、guest 地址 V 和 vsClaim 保持 0；M/S IMSIC 保留，guest files 裁剪见 wrapper/CSR.scala。
  toAIA.vgein := hstatus.regOut.VGEIN.asUInt
  toAIA.mClaim  := mtopei.w.wen
  toAIA.sClaim  := stopei.w.wen
  toAIA.vsClaim := vstopei.w.wen

  // tlb
  // H_EXT_CTRL(hasHext): [TLB] 本组 CSR→MMU 输出是统一控制入口：关闭 H 时清 vsatp/hgatp、对应 changed、virt/dvirt、vmxr/vsum、spvp。
  // H_EXT_CTRL(hasHext): 同步约束 hPBMTE、H PMM；保留 satp、普通 MPRV/MPP、MXR/SUM、M/S PMM、MPT/bitmap 和全部位宽。
  io.tlb.satpASIDChanged  := GatedValidRegNext(satp.w.wen  && satp .regOut.ASID =/=  satp.w.wdataFields.ASID)
  io.tlb.vsatpASIDChanged := GatedValidRegNext(vsatp.w.wen && vsatp.regOut.ASID =/= vsatp.w.wdataFields.ASID)
  io.tlb.hgatpVMIDChanged := GatedValidRegNext(hgatp.w.wen && hgatp.regOut.VMID =/= hgatp.w.wdataFields.VMID)
  io.tlb.mmptSDIDChanged := (if (HasMptCheck) GatedValidRegNext(mmpt.get.w.wen && mmpt.get.regOut.SDID =/= mmpt.get.w.wdataFields.SDID) else DontCare)
  io.tlb.satp := satp.rdata
  io.tlb.vsatp := vsatp.rdata
  io.tlb.hgatp := hgatp.rdata
  if (HasBitmapCheck) {
    io.tlb.mbmc := mbmc.get.rdata
  } else {
    io.tlb.mbmc := DontCare
  }
  io.tlb.mmpt.foreach(_ := mmpt.get.rdata)

  io.tlb.mxr  :=  mstatus.regOut.MXR.asBool
  io.tlb.sum  :=  mstatus.regOut.SUM.asBool
  io.tlb.vmxr := vsstatus.regOut.MXR.asBool
  io.tlb.vsum := vsstatus.regOut.SUM.asBool
  io.tlb.spvp :=  hstatus.regOut.SPVP.asBool

  io.tlb.imode := PRVM.asUInt
  // when NMIE is zero, force to behave as MPRV is zero
  io.tlb.dmode := Mux(
    (debugMode && dcsr.regOut.MPRVEN || !debugMode) && mstatus.regOut.MPRV && mnstatus.regOut.NMIE,
    mstatus.regOut.MPP.asUInt,
    PRVM.asUInt
  )
  io.tlb.dvirt := Mux(
    (debugMode && dcsr.regOut.MPRVEN || !debugMode) && mstatus.regOut.MPRV && mnstatus.regOut.NMIE && mstatus.regOut.MPP =/= PrivMode.M,
    mstatus.regOut.MPV.asUInt,
    V.asUInt
  )
  io.tlb.virt := V.asUInt.asBool
  io.tlb.debug := debugMode
  io.tlb.mPBMTE := RegNext(menvcfg.regOut.PBMTE.asBool)
  io.tlb.hPBMTE := RegNext(henvcfg.regOut.PBMTE.asBool)
  io.tlb.pfRefreshEnable := RegNext(smblockctl.regOut.PF_REFRESH_ENABLE.asBool)
  io.tlb.pmm.mseccfg := RegNext(mseccfg.regOut.PMM.asUInt)
  io.tlb.pmm.menvcfg := RegNext(menvcfg.regOut.PMM.asUInt)
  io.tlb.pmm.henvcfg := RegNext(henvcfg.regOut.PMM.asUInt)
  io.tlb.pmm.hstatus := RegNext(hstatus.regOut.HUPMM.asUInt)
  io.tlb.pmm.senvcfg := RegNext(senvcfg.regOut.PMM.asUInt)
  io.tlb.SSEVec.menvcfgSSE := (if (HasShadowStack) RegNext(menvcfg.regOut.SSE.asUInt) else DontCare)
  io.tlb.SSEVec.henvcfgSSE := (if (HasShadowStack) RegNext(henvcfg.regOut.SSE.asUInt) else DontCare)
  io.tlb.SSEVec.senvcfgSSE := (if (HasShadowStack) RegNext(senvcfg.regOut.SSE.asUInt) else DontCare)

  // Zicfilp
  io.toDecode.enableZicfilp.foreach { enable =>
    val modeLPE = MuxCase(false.B, Seq(
      isModeM  -> mseccfg.regOut.MLPE.asBool,
      isModeHS -> menvcfg.regOut.LPE.asBool,
      isModeVS -> henvcfg.regOut.LPE.asBool,
      (isModeHU || isModeVU) -> senvcfg.regOut.LPE.asBool,
    ))
    // Debug 期间 ELP 保持 NO_LP_EXPECTED，LPAD 按 no-op 执行；不改写任何 LPE CSR。
    // 这是 Decode/提交侧的有效使能。DRET 的 targetLPE 仍读取返回目标的原始 LPE 配置。
    enable := modeLPE && !debugMode
  }

  io.toDecode.illegalInst.mfence.foreach(_ := !isModeM)

  io.toDecode.illegalInst.sfenceVMA  := isModeHS && mstatus.regOut.TVM  || isModeHU
  io.toDecode.virtualInst.sfenceVMA  := isModeVS && hstatus.regOut.VTVM || isModeVU
  io.toDecode.illegalInst.sfencePart := isModeHU
  io.toDecode.virtualInst.sfencePart := isModeVU
  // H_EXT_CTRL(hasHext): [DECODE] 关闭 H 时 hfenceGVMA、hfenceVVMA、hlsv 三个非法指令信号恒为 true；对应 virtualInst 信号保持 false。
  // H_EXT_CTRL(hasHext): 现有译码同时覆盖 HLV/HLVX/HSV、HFENCE/HINVAL，可保留译码表；不要禁止普通 SFENCE/SINVAL。
  io.toDecode.illegalInst.hfenceGVMA := isModeHS && mstatus.regOut.TVM || isModeHU
  io.toDecode.illegalInst.hfenceVVMA := isModeHU
  io.toDecode.virtualInst.hfence     := isModeVS || isModeVU
  io.toDecode.illegalInst.hlsv       := isModeHU && !hstatus.regOut.HU
  io.toDecode.virtualInst.hlsv       := isModeVS || isModeVU
  io.toDecode.illegalInst.fsIsOff    := mstatus.regOut.FS === ContextStatus.Off || (isModeVS || isModeVU) && vsstatus.regOut.FS === ContextStatus.Off
  io.toDecode.illegalInst.vsIsOff    := mstatus.regOut.VS === ContextStatus.Off || (isModeVS || isModeVU) && vsstatus.regOut.VS === ContextStatus.Off
  io.toDecode.illegalInst.wfi        := isModeHU || !isModeM && mstatus.regOut.TW
  io.toDecode.virtualInst.wfi        := isModeVS && !mstatus.regOut.TW && hstatus.regOut.VTW || isModeVU && !mstatus.regOut.TW
  io.toDecode.illegalInst.wrsNto    := !isModeM && mstatus.regOut.TW
  io.toDecode.virtualInst.wrsNto    := privState.V && !mstatus.regOut.TW && hstatus.regOut.VTW
  io.toDecode.illegalInst.frm        := frmIsReserved
  // Zicfiss
  if(HasShadowStack) {
    io.toDecode.enableZicfiss.get := enableZicfiss

    // SSAMOSWAP has mode-specific exception classification. In M-mode the
    // instruction must proceed to the AMO/TLB path and fault as a shadow-
    // stack memory access, rather than being rejected during decode.
    io.toDecode.illegalInst.ssamoswap.get :=
      !isModeM && (
        !menvcfg.regOut.SSE.asBool ||
        (isModeHU && !senvcfg.regOut.SSE.asBool)
      )
    io.toDecode.virtualInst.ssamoswap.get :=
      menvcfg.regOut.SSE.asBool && (
        (isModeVS && !henvcfg.regOut.SSE.asBool) ||
        (isModeVU && (!henvcfg.regOut.SSE.asBool || !senvcfg.regOut.SSE.asBool))
      )
  }
  // Ref: The RISC-V Instruction Set Manual Volume I - 20.5. Control and Status Register State
  io.toDecode.illegalInst.cboZ       := !isModeM && !menvcfg.regOut.CBZE || isModeHU && !senvcfg.regOut.CBZE
  io.toDecode.virtualInst.cboZ       := menvcfg.regOut.CBZE && (
    isModeVS && !henvcfg.regOut.CBZE ||
    isModeVU && !(henvcfg.regOut.CBZE && senvcfg.regOut.CBZE)
  )
  io.toDecode.illegalInst.cboCF      := !isModeM && !menvcfg.regOut.CBCFE || isModeHU && !senvcfg.regOut.CBCFE
  io.toDecode.virtualInst.cboCF      := menvcfg.regOut.CBCFE && (
    isModeVS && !henvcfg.regOut.CBCFE ||
    isModeVU && !(henvcfg.regOut.CBCFE && senvcfg.regOut.CBCFE)
  )
  io.toDecode.illegalInst.cboI       :=
    !isModeM && menvcfg.regOut.CBIE === EnvCBIE.Off ||
    isModeHU && senvcfg.regOut.CBIE === EnvCBIE.Off
  io.toDecode.virtualInst.cboI       := menvcfg.regOut.CBIE =/= EnvCBIE.Off && (
    isModeVS && henvcfg.regOut.CBIE === EnvCBIE.Off ||
    isModeVU &&(henvcfg.regOut.CBIE === EnvCBIE.Off || senvcfg.regOut.CBIE === EnvCBIE.Off)
  )
  io.toDecode.special.cboI2F := !io.toDecode.illegalInst.cboI && !io.toDecode.virtualInst.cboI && (
    menvcfg.regOut.CBIE === EnvCBIE.Flush && !isModeM ||
    senvcfg.regOut.CBIE === EnvCBIE.Flush && (isModeHU || isModeVU) ||
    henvcfg.regOut.CBIE === EnvCBIE.Flush && (isModeVS || isModeVU)
  )
  // Rename
  io.toDecode.custom.fusionEnable := srnctl.regOut.FUSION_ENABLE.asBool
  io.toDecode.custom.highDensityRobCompressionEnable := srnctl.regOut.HIGH_DENSITY_ROB_COMPRESSION_ENABLE.asBool
  io.toDecode.custom.wfiEnable    := srnctl.regOut.WFI_ENABLE.asBool && (!io.status.singleStepFlag) && !debugMode
  io.toDecode.custom.commitStuckCheckEnable := mcorepwr.regOut.COMMIT_STUCK_CHECK_ENABLE.asBool
  io.toDecode.singlestep := io.status.singleStepFlag

  io.distributedWenLegal := wenLegalReg && !noCSRIllegalReg
  io.status.criticalErrorState := criticalErrorState && !dcsr.regOut.CETRIG.asBool

  val criticalErrors = Seq(
    // mnstatus.NMIE is not traced; its reset value would latch a false double trap in TraceRTL.
    ("csr_dbltrp_inMN", TraceRTLChoose(!mnstatus.regOut.NMIE && hasTrap && !(entryDebugMode || debugMode), false.B)),
  )
  criticalErrorStateInCSR := criticalErrors.map(criticalError => criticalError._2).reduce(_ || _).asBool
  generateCriticalErrors()

  // ---------------------------------------------------------------------------
  // CSR documentation export
  // ---------------------------------------------------------------------------

  if (env.DumpCSR) {
    dumpCSRDoc()
  }

  // ---------------------------------------------------------------------------
  // Difftest
  // ---------------------------------------------------------------------------

  // Always instantiate basic difftest modules.
  if (env.AlwaysBasicDiff || env.EnableDifftest) {
    // Hardware trap handling above is unchanged. Only the observation waits
    // for an older surviving former slot, or for vector exception recovery.
    val pendingTrap = RegInit(false.B)
    val pendingLatter = RegEnable(!trapIsFormer, hasTrap)
    val trapValid = pendingTrap && !io.fromVecExcpMod.busy &&
      (!pendingLatter || io.fromRob.diffCommitForTrap.get)
    when (hasTrap) {
      assert(!pendingTrap || trapValid, "An architectural event observation is already pending")
      pendingTrap := true.B
    }.elsewhen (trapValid) {
      pendingTrap := false.B
    }
    io.diffArchEvent.get.valid := trapValid
    io.diffArchEvent.get.bits := pendingLatter

    val hartId = io.fromTop.hartId
    val interrupt = trapHandleMod.io.out.causeNO.Interrupt.asBool
    val rawTrapNO = trapHandleMod.io.out.causeNO.ExceptionCode.asUInt
    val architecturalTrapNO = Mux(
      !interrupt && rawTrapNO === ExceptionNO.zicfissSoftwareCheck.U,
      ExceptionNO.softwareCheck.U,
      rawTrapNO
    )
    val trapNO = if (HasShadowStack) architecturalTrapNO else rawTrapNO
    val interruptNO = Mux(interrupt, trapNO, 0.U)
    val exceptionNO = Mux(!interrupt, trapNO, 0.U)
    val isSv39: Bool =
      (isModeHS || isModeHU) &&  satp.regOut.MODE === SatpMode.Sv39 ||
      (isModeVS || isModeVU) && vsatp.regOut.MODE === SatpMode.Sv39
    val isSv48: Bool =
      (isModeHS || isModeHU) &&  satp.regOut.MODE === SatpMode.Sv48 ||
      (isModeVS || isModeVU) && vsatp.regOut.MODE === SatpMode.Sv48
    val isBare = !isSv39 && !isSv48
    val sv39PC = SignExt(trapPC.take(39), XLEN)
    val sv48PC = SignExt(trapPC.take(48), XLEN)
    val barePC = ZeroExt(trapPC.take(PAddrBits), XLEN)
    // When enable virtual memory, the higher bit should fill with the msb of address of Sv39/Sv48/Sv57
    val exceptionPC = Mux1H(Seq(
      isSv39 -> sv39PC,
      isSv48 -> sv48PC,
      isBare -> barePC,
    ))

    val diffArchEvent = DifftestModule(new DiffArchEvent, delay = 3, dontCare = true)
    diffArchEvent.coreid := hartId
    diffArchEvent.valid := trapValid
    diffArchEvent.isLatter := pendingLatter
    diffArchEvent.interrupt := RegEnable(interruptNO, hasTrap)
    diffArchEvent.exception := RegEnable(exceptionNO, hasTrap)
    diffArchEvent.exceptionPC := RegEnable(exceptionPC, hasTrap)
    diffArchEvent.hasNMI := RegEnable(isRnmiTrap, hasTrap)
    diffArchEvent.virtualInterruptIsHvictlInject := RegEnable(trapInterrupt.virtualInterruptIsHvictlInject && interrupt, hasTrap)
    diffArchEvent.irToHS := RegEnable(trapInterrupt.irToHS, hasTrap)
    diffArchEvent.irToVS := RegEnable(trapInterrupt.irToVS, hasTrap)
    io.fromRob.trap.bits.instr.foreach { instr =>
      diffArchEvent.exceptionInst := RegEnable(instr, hasTrap)
    }

    val diffCriticalErrorEvent = DifftestModule(new DiffCriticalErrorEvent, delay = 4, dontCare = true)
    diffCriticalErrorEvent.valid := io.status.criticalErrorState && trapValid
    diffCriticalErrorEvent.coreid := hartId
    diffCriticalErrorEvent.criticalError := io.status.criticalErrorState

    val diffCSRState = DifftestModule(new DiffCSRState)
    diffCSRState.coreid         := hartId
    diffCSRState.privilegeMode  := privState.PRVM.asUInt
    diffCSRState.mstatus        := mstatus.rdata.asUInt
    diffCSRState.sstatus        := mstatus.sstatus.asUInt
    diffCSRState.mepc           := mepc.rdata.asUInt
    diffCSRState.sepc           := sepc.rdata.asUInt
    diffCSRState.mtval          := mtval.rdata.asUInt
    diffCSRState.stval          := stval.rdata.asUInt
    diffCSRState.mtvec          := mtvec.rdata.asUInt
    diffCSRState.stvec          := stvec.rdata.asUInt
    diffCSRState.mcause         := mcause.rdata.asUInt
    diffCSRState.scause         := scause.rdata.asUInt
    diffCSRState.satp           := satp.rdata.asUInt
    diffCSRState.mip            := mip.rdata.asUInt
    diffCSRState.mie            := mie.rdata.asUInt
    diffCSRState.mscratch       := mscratch.rdata.asUInt
    diffCSRState.sscratch       := sscratch.rdata.asUInt
    diffCSRState.mideleg        := mideleg.rdata.asUInt
    diffCSRState.medeleg        := medeleg.rdata.asUInt

    val diffDebugMode = DifftestModule(new DiffDebugMode)
    diffDebugMode.coreid    := hartId
    diffDebugMode.debugMode := debugMode
    diffDebugMode.dcsr      := dcsr.rdata.asUInt
    diffDebugMode.dpc       := dpc.rdata.asUInt
    diffDebugMode.dscratch0 := dscratch0.rdata.asUInt
    diffDebugMode.dscratch1 := dscratch1.rdata.asUInt

    val diffTriggerCSRState = DifftestModule(new DiffTriggerCSRState)
    diffTriggerCSRState.coreid    := hartId
    diffTriggerCSRState.tselect   := tselect.rdata
    diffTriggerCSRState.tdata1    := tdata1.rdata
    diffTriggerCSRState.tinfo     := tinfo.rdata

    val diffVecCSRState = DifftestModule(new DiffVecCSRState)
    diffVecCSRState.coreid := hartId
    diffVecCSRState.vstart := vstart.rdata.asUInt
    diffVecCSRState.vxsat := vcsr.vxsat.asUInt
    diffVecCSRState.vxrm := vcsr.vxrm.asUInt
    diffVecCSRState.vcsr := vcsr.rdata.asUInt
    diffVecCSRState.vl := DelayN(io.fromRename.diffVl.get, 2)
    diffVecCSRState.vtype := vtype.rdata.asUInt
    diffVecCSRState.vlenb := vlenb.rdata.asUInt

    val diffFpCSRState = DifftestModule(new DiffFpCSRState)
    diffFpCSRState.coreid := hartId
    diffFpCSRState.fcsr := fcsr.rdata.asUInt

    val diffHCSRState = DifftestModule(new DiffHCSRState)
    diffHCSRState.coreid      := hartId
    diffHCSRState.virtMode    := privState.V.asBool
    diffHCSRState.mtval2      := mtval2.rdata.asUInt
    diffHCSRState.mtinst      := mtinst.rdata.asUInt
    diffHCSRState.hstatus     := hstatus.rdata.asUInt
    diffHCSRState.hideleg     := hideleg.rdata.asUInt
    diffHCSRState.hedeleg     := hedeleg.rdata.asUInt
    diffHCSRState.hcounteren  := hcounteren.rdata.asUInt
    diffHCSRState.htval       := htval.rdata.asUInt
    diffHCSRState.htinst      := htinst.rdata.asUInt
    diffHCSRState.hgatp       := hgatp.rdata.asUInt
    diffHCSRState.vsstatus    := vsstatus.rdata.asUInt
    diffHCSRState.vstvec      := vstvec.rdata.asUInt
    diffHCSRState.vsepc       := vsepc.rdata.asUInt
    diffHCSRState.vscause     := vscause.rdata.asUInt
    diffHCSRState.vstval      := vstval.rdata.asUInt
    diffHCSRState.vsatp       := vsatp.rdata.asUInt
    diffHCSRState.vsscratch   := vsscratch.rdata.asUInt

    val meipReg = RegNext(platformIRP.MEIP, false.B)
    val mtipReg = RegNext(platformIRP.MTIP, false.B)
    val msipReg = RegNext(platformIRP.MSIP, false.B)
    val seipReg = RegNext(platformIRP.SEIP, false.B)
    val stipReg = RegNext(sstcIRGen.o.STIP, false.B)
    val vseipReg = RegNext(platformIRP.VSEIP, false.B)
    val hgeipVgeinReg = RegNext(hgeip.rdata.asUInt(hstatus.regOut.VGEIN.asUInt), false.B)
    val vstipReg = RegNext(sstcIRGen.o.VSTIP, false.B)
    val aiaMeipReg = RegNext(fromAIA.meip, false.B)
    val aiaSeipReg = RegNext(fromAIA.seip, false.B)
    val lcofiReqReg = RegNext(lcofiReq, false.B)

    val platformIRPMeipChange = !platformIRP.MEIP && meipReg || platformIRP.MEIP && !meipReg
    val platformIRPMtipChange = !platformIRP.MTIP && mtipReg || platformIRP.MTIP && !mtipReg
    val platformIRPMsipChange = !platformIRP.MSIP && msipReg || platformIRP.MSIP && !msipReg
    val platformIRPSeipChange = !platformIRP.SEIP && seipReg || platformIRP.SEIP && !seipReg
    val platformIRPStipChange = !sstcIRGen.o.STIP && stipReg || sstcIRGen.o.STIP && !stipReg
    val platformIRPVseipChange = !platformIRP.VSEIP &&  vseipReg ||
                                  platformIRP.VSEIP && !vseipReg ||
                                 !hgeip.rdata.asUInt(hstatus.regOut.VGEIN.asUInt) &&  hgeipVgeinReg ||
                                  hgeip.rdata.asUInt(hstatus.regOut.VGEIN.asUInt) && !hgeipVgeinReg
    val platformIRPVstipChange = !sstcIRGen.o.VSTIP && vstipReg || sstcIRGen.o.VSTIP && !vstipReg
    val fromAIAMeipChange = !fromAIA.meip && aiaMeipReg || fromAIA.meip && !aiaMeipReg
    val fromAIASeipChange = !fromAIA.seip && aiaSeipReg || fromAIA.seip && !aiaSeipReg
    val lcofiReqChange = !lcofiReq && lcofiReqReg || lcofiReq && !lcofiReqReg

    val diffNonRegInterruptPendingEvent = DifftestModule(new DiffNonRegInterruptPendingEvent)
    diffNonRegInterruptPendingEvent.coreid           := hartId
    diffNonRegInterruptPendingEvent.valid            := (platformIRPMeipChange || platformIRPMtipChange || platformIRPMsipChange ||
                                                        platformIRPSeipChange || platformIRPStipChange ||
                                                        platformIRPVseipChange || platformIRPVstipChange ||
                                                        fromAIAMeipChange || fromAIASeipChange ||
                                                        lcofiReqChange || RegNext(reset.asBool)) & !reset.asBool
    diffNonRegInterruptPendingEvent.platformIRPMeip  := platformIRP.MEIP
    diffNonRegInterruptPendingEvent.platformIRPMtip  := platformIRP.MTIP
    diffNonRegInterruptPendingEvent.platformIRPMsip  := platformIRP.MSIP
    diffNonRegInterruptPendingEvent.platformIRPSeip  := platformIRP.SEIP
    diffNonRegInterruptPendingEvent.platformIRPStip  := sstcIRGen.o.STIP
    diffNonRegInterruptPendingEvent.platformIRPVseip := platformIRP.VSEIP || hgeip.rdata.asUInt(hstatus.regOut.VGEIN.asUInt)
    diffNonRegInterruptPendingEvent.platformIRPVstip := sstcIRGen.o.VSTIP
    diffNonRegInterruptPendingEvent.fromAIAMeip := fromAIA.meip
    diffNonRegInterruptPendingEvent.fromAIASeip := fromAIA.seip
    diffNonRegInterruptPendingEvent.localCounterOverflowInterruptReq  := mip.regOut.LCOFIP.asBool

    val diffMhpmeventOverflowEvent = DifftestModule(new DiffMhpmeventOverflowEvent)
    diffMhpmeventOverflowEvent.coreid := hartId
    diffMhpmeventOverflowEvent.valid  := Cat(mhpmevents.zipWithIndex.map{ case (event, i) =>
      val ofFromPerfCntVecReg = RegNext(ofFromPerfCntVec(i), false.B)
      !ofFromPerfCntVec(i) && ofFromPerfCntVecReg || ofFromPerfCntVec(i) && !ofFromPerfCntVecReg
    }).orR
    diffMhpmeventOverflowEvent.mhpmeventOverflow := VecInit(mhpmevents.map(_.regOut.asInstanceOf[MhpmeventBundle].OF.asBool)).asUInt

    val mtopeiChange = RegNext(fromAIA.mtopei.asUInt) =/= fromAIA.mtopei.asUInt
    val stopeiChange = RegNext(fromAIA.stopei.asUInt) =/= fromAIA.stopei.asUInt
    val vstopeiChange = RegNext(vstopei.rdata) =/= vstopei.rdata
    val vgeinChange = RegNext(hstatus.regOut.VGEIN.asUInt) =/= hstatus.regOut.VGEIN.asUInt
    val hgeipChange = RegNext(fromAIA.vseip) =/= fromAIA.vseip

    val diffSyncAIAEvent = DifftestModule(new DiffSyncAIAEvent)
    diffSyncAIAEvent.coreid := hartId
    diffSyncAIAEvent.valid := mtopeiChange || stopeiChange || vstopeiChange || vgeinChange || hgeipChange
    diffSyncAIAEvent.mtopei := mtopei.rdata
    diffSyncAIAEvent.stopei := stopei.rdata
    diffSyncAIAEvent.vstopei := vstopei.rdata
    diffSyncAIAEvent.hgeip := hgeip.rdata

    val diffCustomMflushpwr = DifftestModule(new DiffSyncCustomMflushpwrEvent)
    diffCustomMflushpwr.coreid := hartId
    diffCustomMflushpwr.valid := RegNext(io.fromTop.l2FlushDone) =/= io.fromTop.l2FlushDone
    diffCustomMflushpwr.l2FlushDone := io.fromTop.l2FlushDone
  }
}

trait IpIeAliasConnect {
  self: NewCSR with MachineLevel with SupervisorLevel with VirtualSupervisorLevel with HypervisorLevel =>

  mip.fromMvip  := mvip.toMip
  mip.fromSip   := sip.toMip
  mip.fromVSip  := vsip.toMip
  mvip.fromMip  := mip.toMvip
  mvip.fromSip  := sip.toMvip
  mvip.fromVSip := vsip.toMvip
  hvip.fromMip  := mip.toHvip
  hvip.fromHip  := hip.toHvip
  hvip.fromVSip := vsip.toHvip

  mie.fromHie  := hie.toMie
  mie.fromSie  := sie.toMie
  mie.fromVSie := vsie.toMie
  sie.fromVSie := vsie.toSie
}

object NewCSRMain extends App {
  val (config, firrtlOpts, firtoolOpts) = ArgParser.parse(
    args :+ "--disable-always-basic-diff" :+ "--dump-fir" :+ "--fpga-platform" :+ "--target" :+ "verilog")

  val defaultConfig = config.alterPartial({
    // Get XSCoreParams and pass it to the "small module"
    case XSCoreParamsKey => config(XSTileKey).head
  })

  Generator.execute(
    firrtlOpts :+ "--full-stacktrace" :+ "--target-dir" :+ "backend",
    new NewCSR()(defaultConfig),
    firtoolOpts
  )

  println("done")
}
