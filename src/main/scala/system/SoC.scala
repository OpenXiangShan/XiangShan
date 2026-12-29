/***************************************************************************************
* Copyright (c) 2020-2021 Institute of Computing Technology, Chinese Academy of Sciences
* Copyright (c) 2020-2021 Peng Cheng Laboratory
*
* XiangShan is licensed under Mulan PSL v2.
* You can use this software according to the terms and conditions of the Mulan PSL v2.
* You may obtain a copy of Mulan PSL v2 at:
*          http://license.coscl.org.cn/MulanPSL2
*
* THIS SOFTWARE IS PROVIDED ON AN "AS IS" BASIS, WITHOUT WARRANTIES OF ANY KIND,
* EITHER EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO NON-INFRINGEMENT,
* MERCHANTABILITY OR FIT FOR A PARTICULAR PURPOSE.
*
* See the Mulan PSL v2 for more details.
***************************************************************************************/

package system

import aia.APLICParams
import org.chipsalliance.cde.config.{Field, Parameters}
import chisel3._
import chisel3.util._
import device.{AXI4MemEncrypt, DebugModule, DebugModuleIO, SYSCNT, SYSCNTConsts, SYSCNTParams, TIMER, TIMERConsts, TIMERParams, TLPMA, TLPMAIO}
import utility.{ReqSourceKey, TLClientsMerger, TLEdgeBuffer, TLLogger}
import xscache.coupledL2.L2Param
import xscache.chi.CHIIssue
import xscache.openLLC.OpenLLCParam
import freechips.rocketchip.amba.axi4._
import freechips.rocketchip.devices.debug.DebugModuleKey
import freechips.rocketchip.devices.tilelink._
import freechips.rocketchip.diplomacy.{AddressSet, IdRange, InModuleBody, LazyModule, LazyModuleImp, MemoryDevice, RegionType, SimpleDevice, TransferSizes}
import freechips.rocketchip.interrupts.{IntSourceNode, IntSourcePortSimple}
import freechips.rocketchip.regmapper.{RegField, RegFieldDesc, RegFieldGroup}
import freechips.rocketchip.tilelink._
import freechips.rocketchip.util.{AsyncQueueParams, AsyncQueueSource, AsyncBundle}
import top.{BusPerfMonitor, LLCType}
import zhujiang.ZJParameters
import xiangshan.backend.fu.{MemoryRange, PMAConfigEntry, PMAConst}
import xiangshan.{DebugOptionsKey, PMParameKey, XSTileKey}
import device.SYSCNTConsts.timeWidth

case object SoCParamsKey extends Field[SoCParameters]
case object CVMParamsKey extends Field[CVMParameters]

case class CVMParameters
(
  MEMENCRange: AddressSet = AddressSet(0x38030000L, 0xfff),
  KeyIDBits: Int = 0,
  MemencPipes: Int = 4,
  HasMEMencryption: Boolean = false,
  HasDelayNoencryption: Boolean = false, // Test specific
)

case class SoCParameters
(
  EnableILA: Boolean = false,
  PAddrBits: Int = 48,
  PmemRanges: Seq[MemoryRange] = Seq(MemoryRange(0x80000000L, 0x80000000000L)),
  PMAConfigs: Seq[PMAConfigEntry] = Seq(
    PMAConfigEntry(0x0L, range = 0x1000000000000L, a = 3),
    PMAConfigEntry(0x80000000000L, c = true, atomic = true, a = 1, x = true, w = true, r = true),
    PMAConfigEntry(0x80000000L, a = 1, w = true, r = true),
    PMAConfigEntry(0x3A000000L, a = 1),
    PMAConfigEntry(0x39002000L, a = 1, w = true, r = true),
    PMAConfigEntry(0x39000000L, a = 1, w = true, r = true),
    PMAConfigEntry(0x38021000L, a = 1, x = true, w = true, r = true),
    PMAConfigEntry(0x38020000L, a = 1, w = true, r = true),
    PMAConfigEntry(0x30050000L, a = 1, w = true, r = true), // FIXME: GPU space is cacheable?
    PMAConfigEntry(0x30010000L, a = 1, w = true, r = true),
    PMAConfigEntry(0x20000000L, a = 1, x = true, w = true, r = true),
    PMAConfigEntry(0x10000000L, a = 1, w = true, r = true),
    PMAConfigEntry(0)
  ),
  TIMERRange: AddressSet = AddressSet(0x38000000L, TIMERConsts.size - 1),
  SYSCNTRange: AddressSet = AddressSet(0x38040000L, SYSCNTConsts.size - 1),
  RERIRange: AddressSet = AddressSet(0x38010000L, 0xfff),
  PLICRange: AddressSet = AddressSet(0x3c000000L, PLICConsts.size(PLICConsts.maxMaxHarts) - 1),
  APLICRange: AddressSet = AddressSet(0x31100000L, 0x3ffff),
  PLLRange: AddressSet = AddressSet(0x3a000000L, 0xfff),
  UARTLiteForDTS: Boolean = true, // should be false in SimMMIO
  extIntrs: Int = 64,
  L3NBanks: Int = 4,
  LLC: LLCType.Value = LLCType.OpenLLC,
  OpenLLCParamsOpt: Option[OpenLLCParam] = None,
  ZhuJiangParams: ZJParameters = ZJParameters(),
  XSTopPrefix: Option[String] = None,
  NodeIDWidthList: Map[String, Int] = Map(
    "B" -> 7,
    "C" -> 9,
    "E.b" -> 11
  ),
  NumHart: Int = 64,
  NumIRFiles: Int = 7,
  NumIRSrc: Int = 256,
  UseXSNoCTop: Boolean = false,
  UseXSNoCDiffTop: Boolean = false,
  UseXSTileDiffTop: Boolean = false,
  IMSICUseTL: Boolean = false,
  SeperateBus: top.SeperatedBusType.Value = top.SeperatedBusType.NONE,
  SeperateDM: Boolean = false, // for non-XSNoCTop only, should work with SeperateBus
  SeperateBusRanges: Seq[AddressSet] = Seq(),
  IMSICBusType: device.IMSICBusType.Value = device.IMSICBusType.AXI,
  IMSICParams: aia.IMSICParams = aia.IMSICParams(
    imsicIntSrcWidth = 8,
    mAddr = 0x3A800000,
    sgAddr = 0x3B000000,
    geilen = 7,
    vgeinWidth = 6,
    iselectWidth = 12,
    EnableImsicAsyncBridge = true,
    HasTEEIMSIC = false
  ),
  APLICParams: APLICParams = aia.APLICParams(
    aplicIntSrcWidth = 6,
    imsicIntSrcWidth = 8,
    mDomainBaseAddr = 0x31100000L,
    sDomainBaseAddr = 0x31120000L,
    mDomainMemWidth = 15,
    sDomainMemWidth = 15,
    mBaseAddr = 0x3A800000L,
    sgBaseAddr = 0x3B000000L,
    membersNum = 64,
    groupsNum = 1,
    geilen = 7
  ),
  EnableCHIAsyncBridge: Option[AsyncQueueParams] = Some(AsyncQueueParams(depth = 16, sync = 3, safe = true)),
  EnableClintAsyncBridge: Option[AsyncQueueParams] = Some(AsyncQueueParams(depth = 8, sync = 3, safe = true)),
  SeperateBusAsyncBridge: Option[AsyncQueueParams] = Some(AsyncQueueParams(depth = 1, sync = 3, safe = true)),
  // when UsePrivateClint is true, private clint is used, Timer will be instanced and mtip is generated inside XSTileWrap
  // when UsePrivateClint is false, mtip is from soc.
  UsePrivateClint: Boolean = false,
  WFIClockGate: Boolean = false,
  EnablePowerDown: Boolean = false
){
  require(
    !IMSICParams.HasTEEIMSIC || (IMSICParams.HasTEEIMSIC && IMSICBusType == device.IMSICBusType.AXI),
    "HasTEEIMSIC only can be set true with IMSICBusType == AXI"
  )
  require(
    !UsePrivateClint || (SeperateBus != top.SeperatedBusType.NONE),
    "SeperateBus should not be None when UsePrivateClint is true"
  )
  // L3 configurations
  val L3InnerBusWidth = 256
  val L3BlockSize = 64
  // on chip network configurations
  val L3OuterBusWidth = 256
  val UARTLiteRange = AddressSet(0x40600000, if (UARTLiteForDTS) 0x3f else 0xf)
  val UART16550Range = AddressSet(0x310b0000L, 0x7f)
}

trait HasSoCParameter {
  implicit val p: Parameters

  val soc = p(SoCParamsKey)
  val cvm = p(CVMParamsKey)
  val debugOpts = p(DebugOptionsKey)
  val tiles = p(XSTileKey)
  val issue = p(CHIIssue)
  val isOpenLLC = soc.LLC == LLCType.OpenLLC
  val isZhuJiang = soc.LLC == LLCType.ZhuJiang

  if (isZhuJiang) {
    require(issue == xscache.chi.Issue.Eb, "LLC=ZhuJiang only supports CHI issue E.b or newer")
    require(
      soc.EnableCHIAsyncBridge.isEmpty,
      "LLC=ZhuJiang does not support EnableCHIAsyncBridge"
    )
    require(!soc.EnablePowerDown, "LLC=ZhuJiang does not support power-down flows")
    require(!soc.WFIClockGate, "LLC=ZhuJiang does not support WFI clock gating")
    require(
      !tiles.exists(_.L2CacheParamsOpt.exists(_.enableL2Flush)),
      "LLC=ZhuJiang does not support flushL2"
    )
    require(
      !tiles.exists(_.L2CacheParamsOpt.exists(l2 => l2.dataCheck.nonEmpty || l2.enablePoison)),
      "LLC=ZhuJiang requires CoupledL2 DataCheck and Poison disabled"
    )
  }

  val NumCores = tiles.size
  val EnableILA = soc.EnableILA

  // Parameters for trace extension
  val TraceGrpNum                 = tiles.head.traceParams.TraceGroupNum
  val TraceCauseWidth             = tiles.head.XLEN
  val TraceStatusWidth            = tiles.head.XLEN
  val TraceTvalWidth              = tiles.head.traceParams.IaddrWidth
  val TracePrivWidth              = tiles.head.traceParams.PrivWidth
  val TraceIaddrWidth             = tiles.head.traceParams.IaddrWidth
  val TraceItypeWidth             = tiles.head.traceParams.ItypeWidth
  val TraceIretireWidthCompressed = (tiles.head.RenameWidth * tiles.head.RobCommitWidth * 2).U.getWidth
  val TraceIlastsizeWidth         = tiles.head.traceParams.IlastsizeWidth

  // L3 configurations
  val L3InnerBusWidth = soc.L3InnerBusWidth
  val L3BlockSize = soc.L3BlockSize
  val L3NBanks = soc.L3NBanks

  // on chip network configurations
  val L3OuterBusWidth = soc.L3OuterBusWidth

  val NrExtIntr = soc.extIntrs

  val SetIpNumValidSize = soc.NumHart * soc.NumIRFiles

  val NumIRSrc = soc.NumIRSrc

  val SeperateDM = soc.SeperateDM
  val SeperateBus = soc.SeperateBus
  val SeperateBusRanges = soc.SeperateBusRanges

  val EnableCHIAsyncBridge = soc.EnableCHIAsyncBridge
  val EnableClintAsyncBridge = soc.EnableClintAsyncBridge
  val SeperateBusAsyncBridge = soc.SeperateBusAsyncBridge

  val UsePrivateClint = soc.UsePrivateClint
  val TIMERRange = soc.TIMERRange

  val WFIClockGate = soc.WFIClockGate
  val EnablePowerDown = soc.EnablePowerDown

  def HasMEMencryption = cvm.HasMEMencryption
  require((cvm.HasMEMencryption && (cvm.KeyIDBits > 0)) || (!cvm.HasMEMencryption),
    "HasMEMencryption must set with KeyIDBits > 0")
  require((cvm.KeyIDBits == 0) || tiles.head.HasBitmapCheck, "KeyIDBits > 0 must set with HasBitmapCheck")
}

trait HasPeripheralRanges {
  implicit val p: Parameters

  private def cvm = p(CVMParamsKey)
  private def soc = p(SoCParamsKey)
  private def dm = p(DebugModuleKey)
  private def pmParams = p(PMParameKey)
  private def numCores = p(XSTileKey).size

  private def mmpma = pmParams.mmpma
  private def imsicMRange(hartIndex: Int) = AddressSet(
    soc.IMSICParams.mAddr + (hartIndex.toLong << soc.IMSICParams.intFileMemWidth),
    (1L << soc.IMSICParams.intFileMemWidth) - 1
  )
  private def imsicSGRange(hartIndex: Int) = {
    val strideWidth = soc.IMSICParams.intFileMemWidth + log2Ceil(1 + soc.IMSICParams.geilen)
    AddressSet(
      soc.IMSICParams.sgAddr + (hartIndex.toLong << strideWidth),
      (1L << strideWidth) - 1
    )
  }
  private def imsicRanges = (0 until numCores).flatMap { i =>
    Seq(s"IMSIC_${i}_M" -> imsicMRange(i), s"IMSIC_${i}_SG" -> imsicSGRange(i))
  }.toMap

  def llcCapacityRange: Option[AddressSet] = Option.when(
    !p(top.UseExternalLLCKey) && (soc.LLC match {
      case LLCType.OpenLLC => soc.OpenLLCParamsOpt.exists(_.enableCapacity)
      case LLCType.ZhuJiang => soc.ZhuJiangParams.enableCapacity
    })
  )(AddressSet(0x38060000L, 0xffff))

  def llcBandwidthRange: Option[AddressSet] = Option.when(
    !p(top.UseExternalLLCKey) && p(CHIIssue) == xscache.chi.Issue.Eb && (soc.LLC match {
      case LLCType.OpenLLC => soc.OpenLLCParamsOpt.exists(_.enableBandwidth)
      case LLCType.ZhuJiang => soc.ZhuJiangParams.enableBandwidth
    })
  )(AddressSet(0x38070000L, 0xffff))

  def onChipPeripheralRanges: Map[String, AddressSet] = Map(
    "TIMER" -> soc.TIMERRange,
    "SYSCNT" -> soc.SYSCNTRange,
    "RERI"  -> soc.RERIRange,
    "PLIC"  -> soc.PLICRange,
    "APLIC" -> soc.APLICRange,
    "PLL"   -> soc.PLLRange,
    "UARTLITE" -> soc.UARTLiteRange,
    "UART16550" -> soc.UART16550Range,
    "DEBUG" -> dm.get.address,
    "MMPMA" -> AddressSet(mmpma.address, mmpma.mask)
  ) ++ imsicRanges ++ llcCapacityRange.map("LLC_QOS" -> _) ++ llcBandwidthRange.map("LLC_BW" -> _) ++ (
    if (cvm.HasMEMencryption)
      Map("MEMENC"  -> cvm.MEMENCRange)
    else
      Map()
  )

  def peripheralRange = onChipPeripheralRanges.values.foldLeft(Seq(AddressSet(0x0, 0x7fffffffL))) { (acc, x) =>
    acc.flatMap(_.subtract(x))
  }
}

class ILABundle extends Bundle {}


abstract class BaseSoC()(implicit p: Parameters) extends LazyModule with HasSoCParameter with HasPeripheralRanges {
  val bankedNode: Option[TLNode] = None
  val peripheralXbar: Option[TLXbar] = None
  val l3_xbar: Option[TLXbar] = None
  val l3_banked_xbar: Option[TLXbar] = None

  val soc_xbar = Some(AXI4Xbar())
}

// We adapt the following three traits from rocket-chip.
// Source: rocket-chip/src/main/scala/subsystem/Ports.scala
trait HaveSlaveAXI4Port {
  this: BaseSoC =>

  val idBits = 14

  val l3FrontendAXI4Node = AXI4MasterNode(Seq(AXI4MasterPortParameters(
    Seq(AXI4MasterParameters(
      name = "dma",
      id = IdRange(0, 1 << idBits)
    ))
  )))


  val dma = InModuleBody {
    l3FrontendAXI4Node.makeIOs()
  }
}

trait HaveAXI4MemPort {
  this: BaseSoC =>
  val device = new MemoryDevice
  // 48-bit physical address
  val memRange = AddressSet(0x00000000L, 0xffffffffffffL).subtract(AddressSet(0x0L, 0x7fffffffL))
  val memAXI4SlaveNode = AXI4SlaveNode(Seq(
    AXI4SlavePortParameters(
      slaves = Seq(
        AXI4SlaveParameters(
          address = memRange,
          regionType = RegionType.UNCACHED,
          executable = true,
          supportsRead = TransferSizes(1, L3BlockSize),
          supportsWrite = TransferSizes(1, L3BlockSize),
          interleavedId = Some(0),
          resources = device.reg("mem")
        )
      ),
      beatBytes = L3OuterBusWidth / 8,
      requestKeys = if (debugOpts.FPGAPlatform) Seq() else Seq(ReqSourceKey),
    )
  ))

  val mem_xbar = TLXbar()
  val l3_mem_pmu = BusPerfMonitor(name = "L3_Mem", enable = false, stat_latency = true)
  val axi4mem_node = AXI4IdentityNode()

  axi4mem_node :=
    soc_xbar.get
  val axi4memencrpty = Option.when(HasMEMencryption)(LazyModule(new AXI4MemEncrypt(cvm.MEMENCRange)))
  if (HasMEMencryption) {
    memAXI4SlaveNode :=
      AXI4Buffer() :=
      AXI4Buffer() :=
      AXI4Buffer() :=
      AXI4IdIndexer(idBits = 14) :=
      AXI4UserYanker() :=
      axi4memencrpty.get.node

    axi4memencrpty.get.node :=
      AXI4Deinterleaver(L3BlockSize) :=
      axi4mem_node
  } else {
    memAXI4SlaveNode :=
      AXI4Buffer() :=
      AXI4Buffer() :=
      AXI4Buffer() :=
      AXI4IdIndexer(idBits = 14) :=
      AXI4UserYanker() :=
      AXI4Deinterleaver(L3BlockSize) :=
      axi4mem_node
  }


  val memory = InModuleBody {
    memAXI4SlaveNode.makeIOs()
  }
}

trait HaveAXI4PeripheralPort { this: BaseSoC =>
  val uartLiteDevice = new SimpleDevice("serial", Seq("xilinx,uartlite"))
  val uartLiteParams = AXI4SlaveParameters(
    address = Seq(soc.UARTLiteRange),
    regionType = RegionType.UNCACHED,
    supportsRead = TransferSizes(1, 32),
    supportsWrite = TransferSizes(1, 32),
    resources = uartLiteDevice.reg
  )
  val uart16550Device = new SimpleDevice("serial", Seq("ns16550a"))
  val uart16550Params = AXI4SlaveParameters(
    address = Seq(soc.UART16550Range),
    regionType = RegionType.UNCACHED,
    supportsRead = TransferSizes(1, 32),
    supportsWrite = TransferSizes(1, 32),
    resources = uart16550Device.reg
  )
  val peripheralNode = AXI4SlaveNode(Seq(AXI4SlavePortParameters(
    Seq(AXI4SlaveParameters(
      address = peripheralRange,
      regionType = RegionType.UNCACHED,
      supportsRead = TransferSizes(1, 32),
      supportsWrite = TransferSizes(1, 32),
      interleavedId = Some(0)
    ), uartLiteParams, uart16550Params),
    beatBytes = 8
  )))

  val axi4peripheral_node = AXI4IdentityNode()
  val error_xbar = Some(TLXbar())

  peripheralNode :=
    AXI4UserYanker() :=
    AXI4IdIndexer(idBits = 2) :=
    AXI4Buffer() :=
    AXI4Buffer() :=
    AXI4Buffer() :=
    AXI4Buffer() :=
    AXI4UserYanker() :=
    // AXI4Deinterleaver(8) :=
    axi4peripheral_node

  val error = LazyModule(new TLError(
    params = DevNullParams(
      address = Seq(AddressSet(0x1000000000000L, 0xffffffffffffL)),
      maxAtomic = 8,
      maxTransfer = 64),
    beatBytes = 8
  ))
  error.node := error_xbar.get
  axi4peripheral_node :=
    AXI4Deinterleaver(8) :=
    TLToAXI4() :=
    error_xbar.get :=
    TLBuffer.chainNode(2, Some("llc_to_peripheral_buffer")) :=
    TLFIFOFixer() :=
    TLWidthWidget(L3OuterBusWidth / 8) :=
    AXI4ToTL() :=
    AXI4UserYanker() :=
    soc_xbar.get

  val peripheral = InModuleBody {
    peripheralNode.makeIOs()
  }

}

class MemMisc()(implicit p: Parameters) extends BaseSoC
  with HaveAXI4MemPort
  with PMAConst
  with HaveAXI4PeripheralPort
{

  val device_xbar = Some(TLXbar())
  device_xbar.foreach(_ := error_xbar.get)

  // instant syscnt
  val syscnt = (LazyModule(new SYSCNT(SYSCNTParams(soc.SYSCNTRange.base), 8)))
  //  val clint = LazyModule(new CLINT(CLINTParams(soc.CLINTRange.base), 8))

  syscnt.node := device_xbar.get

//  clint.node := device_xbar.get

  class IntSourceNodeToModule(val num: Int)(implicit p: Parameters) extends LazyModule {
    val sourceNode = IntSourceNode(IntSourcePortSimple(num, ports = 1, sources = 1))
    class IntSourceNodeToModuleImp(wrapper: LazyModule) extends LazyModuleImp(wrapper) {
      val in = IO(Input(Vec(num, Bool())))
      in.zip(sourceNode.out.head._1).foreach{ case (i, s) => s := i }
    }
    lazy val module = new IntSourceNodeToModuleImp(this)
  }

  val plic = LazyModule(new TLPLIC(PLICParams(soc.PLICRange.base), 8))
  val plicSource = LazyModule(new IntSourceNodeToModule(NrExtIntr))
  val aplic = LazyModule(new aia.AXI4APLIC(soc.APLICParams))

  plic.intnode := plicSource.sourceNode
  plic.node := device_xbar.get
  aplic.fromCPU :=
    TLToAXI4() :=
    TLFragmenter(4, 8, holdFirstDeny = true) :=
    TLWidthWidget(8) :=
    device_xbar.get

  val pll_node = TLRegisterNode(
    address = Seq(soc.PLLRange),
    device = new SimpleDevice("pll_ctrl", Seq()),
    beatBytes = 8,
    concurrency = 1
  )
  pll_node := device_xbar.get

  // instance timer
  val timer = LazyModule(new TIMER(TIMERParams(IsSelfTest = true, soc.TIMERRange.base), 8))
  val debugModule = LazyModule(new DebugModule(NumCores)(p))
  private val hasSeperateBus = SeperateBus != top.SeperatedBusType.NONE
  val SepTLXbarOpt = Option.when(hasSeperateBus)(TLXbar())
  if (SeperateDM) {
    debugModule.debug.node := SepTLXbarOpt.get
  } else {
    debugModule.debug.node := device_xbar.get
  }
  debugModule.debug.dmInner.dmInner.sb2tlOpt.foreach { sb2tl =>
    error_xbar.get := sb2tl.node
  }
  if(hasSeperateBus){
    timer.node := SepTLXbarOpt.get
  } else{
    timer.node := device_xbar.get
  }

  val pma = LazyModule(new TLPMA)
  pma.node := TLBuffer.chainNode(4) := device_xbar.get
  if (HasMEMencryption) {
    axi4memencrpty.get.ctrl_node := TLToAPB() := device_xbar.get
  }

  class SoCMiscImp(wrapper: LazyModule) extends LazyModuleImp(wrapper) {

    val debug_module_io = IO(new DebugModuleIO(NumCores))
    val ext_intrs = IO(Input(UInt(NrExtIntr.W)))
    val rtc_clock = IO(Input(Clock()))
    val rtc_reset = IO(Input(Reset()))
    val bus_clock = IO(Input(Clock()))
    val bus_reset = IO(Input(Reset()))
    val pll0_lock = IO(Input(Bool()))
    val pll0_ctrl = IO(Output(Vec(6, UInt(32.W))))
    val cacheable_check = IO(new TLPMAIO)
    val clintTime = IO(EnableClintAsyncBridge match {
      case Some(param) => new AsyncBundle(UInt(64.W), param)
      case None => (ValidIO(UInt(64.W)))
    })
    val scntIO = IO(new Bundle {
      val update_en = Input(Bool())
      val update_value = Input(UInt(timeWidth.W))
      val stop_en = Input(Bool())
    })
    debugModule.module.io <> debug_module_io

    // sync external interrupts
    require(plicSource.module.in.length == ext_intrs.getWidth)
    require(aplic.module.intSrcs.length <= ext_intrs.getWidth)
    val extIntrsSync = Wire(Vec(ext_intrs.getWidth, Bool()))
    for ((sync_intr, interrupt) <- extIntrsSync.zip(ext_intrs.asBools)) {
      val ext_intr_sync = RegInit(0.U(3.W))
      ext_intr_sync := Cat(ext_intr_sync(1, 0), interrupt)
      sync_intr := ext_intr_sync(2)
    }
    plicSource.module.in.zip(extIntrsSync).foreach { case (plic_in, interrupt) => plic_in := interrupt }
    aplic.module.intSrcs.zip(extIntrsSync).foreach { case (aplic_in, interrupt) => aplic_in := interrupt }

    pma.module.io <> cacheable_check

    if (HasMEMencryption) {
      val cnt = Counter(true.B, 8)._1
      axi4memencrpty.get.module.io.random_val := axi4memencrpty.get.module.io.random_req && cnt(2).asBool
      axi4memencrpty.get.module.io.random_data := cnt(0).asBool
    }
    // positive edge sampling of the lower-speed rtc_clock
//    val rtcTick = RegInit(0.U(3.W))
//    rtcTick := Cat(rtcTick(1, 0), rtc_clock)
//    clint.module.io.rtcTick := rtcTick(1) && !rtcTick(2)

    val pll_ctrl_regs = Seq.fill(6){ RegInit(0.U(32.W)) }
    val pll_lock = RegNext(next = pll0_lock, init = false.B)

    // timer instance
    EnableClintAsyncBridge match {
      case Some(param) =>
        withClockAndReset(rtc_clock, rtc_reset) {
          val time_source = Module(new AsyncQueueSource(UInt(64.W), param))
          time_source.io.enq.valid := syscnt.module.io.time.valid
          time_source.io.enq.bits := syscnt.module.io.time.bits
          clintTime <> time_source.io.async
        }
      case None =>
        clintTime <> syscnt.module.io.time
    }
    timer.module.io.time <> syscnt.module.io.time
    timer.module.io.hartId := 0.U

    // instance syscnt
    syscnt.module.rtc_clock := rtc_clock
    syscnt.module.rtc_reset := rtc_reset
    syscnt.module.bus_clock := bus_clock
    syscnt.module.bus_reset := bus_reset
    syscnt.module.io.update_en := scntIO.update_en
    syscnt.module.io.update_value := scntIO.update_value
    syscnt.module.io.stop_en := scntIO.stop_en

    pll0_ctrl <> VecInit(pll_ctrl_regs)

    pll_node.regmap(
      0x000 -> RegFieldGroup(
        "Pll", Some("PLL ctrl regs"),
        pll_ctrl_regs.zipWithIndex.map{
          case (r, i) => RegField(32, r, RegFieldDesc(
            s"PLL_ctrl_$i",
            desc = s"PLL ctrl register #$i"
          ))
        } :+ RegField.r(32, Cat(0.U(31.W), pll_lock), RegFieldDesc(
          "PLL_lock",
          "PLL lock register"
        ))
      )
    )
  }

  lazy val module = new SoCMiscImp(this)
}

class SoCMisc()(implicit p: Parameters) extends MemMisc
  with HaveSlaveAXI4Port
