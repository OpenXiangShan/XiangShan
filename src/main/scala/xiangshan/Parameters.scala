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

package xiangshan

import chisel3._
import chisel3.util._
import device.reri.{ErrorRecordInfoParam, ErrorRecordInterfaceParam, ErrorRecordType}
import xscache.coupledL2._
import xscache.chi._
import freechips.rocketchip.tile.MaxHartIdBits
import org.chipsalliance.cde.config.{Field, Parameters}
import system.{CVMParamsKey, SoCParamsKey}
import xiangshan.backend.BackendParams
import xiangshan.backend.BackendV2SchdParams
import xiangshan.backend.datapath.RdConfig._
import xiangshan.backend.datapath.WakeUpConfig
import xiangshan.backend.datapath.WbConfig._
import xiangshan.backend.exu.ExeUnitParams
import xiangshan.backend.fu.FuConfig._
import xiangshan.backend.issue._
import xiangshan.backend.regfile._
import xiangshan.backend.trace._
import xiangshan.cache.DCacheParameters
import xiangshan.cache.mmu.{L2TLBParameters, TLBParameters}
import xiangshan.cache.wpu.WPUParameters
import xiangshan.frontend._
import xiangshan.mem.prefetch._
import scala.math.{max, pow}

case object XSTileKey extends Field[Seq[XSCoreParameters]]

case object XSCoreParamsKey extends Field[XSCoreParameters]

case class XSCoreParameters
(
  HasPrefetch: Boolean = false,
  HartId: Int = 0,
  XLEN: Int = 64,
  VLEN: Int = 128,
  ELEN: Int = 64,
  HSXLEN: Int = 64,
  HasMptCheck: Boolean = false, //enable mpt
  HasBitmapCheck: Boolean = true,
  HasMExtension: Boolean = true,
  HasCExtension: Boolean = true,
  HasHExtension: Boolean = true,
  HasDiv: Boolean = true,
  HasDCache: Boolean = true,
  AddrBits: Int = 64,
  PAddrBitsMax: Int = 56,   // The bits of physical address from Sv39/Sv48/Sv57 virtual address translation.
  VAddrBitsSv39: Int = 39,
  GPAddrBitsSv39x4: Int = 41,
  VAddrBitsSv48: Int = 48,
  GPAddrBitsSv48x4: Int = 50,
  HasFPU: Boolean = true,
  HasVPU: Boolean = true,
  HasCustomCSRCacheOp: Boolean = true,
  AsidLength: Int = 16,
  SdidLength: Int = 6,
  VmidLength: Int = 14,
  EnableTlbDebug: Boolean = false,
  EnableClockGate: Boolean = true,
  EnableJal: Boolean = false,
  EnableSv48: Boolean = true,
  EnableCommitGHistDiff: Boolean = true,
  CacheLineSize: Int = 512,
  DecodeWidth: Int = 8,
  RenameWidth: Int = 8,
  CommitWidth: Int = 8,
  RobCommitWidth: Int = 8,
  RabCommitWidth: Int = 8,
  MaxUopSize: Int = 8,
  EnableRobCompression: Boolean = true,
  EnableRenameSnapshot: Boolean = true,
  RenameSnapshotNum: Int = 4,
  // TODO: New frontend parameters system below. Replace the old parameters above during development.
  frontendParameters: FrontendParameters = FrontendParameters(),
  EnableLoadFastWakeUp: Boolean = true, // NOTE: not supported now, make it false
  IntLogicRegs: Int = 32,
  FpLogicRegs: Int = 32,
  VecStdLogicRegs: Int = 32,
  VecInnerLogicRegs: Int = 15,
  V0LogicRegs: Int = 1, // V0
  VlLogicRegs: Int = 1, // Vl
  V0_IDX: Int = 0,
  Vl_IDX: Int = 0,
  NRPhyRegs: Int = 192,
  VirtualLoadQueueSize: Int = 120,
  LoadQueueRARSize: Int = 96,
  LoadQueueRAWSize: Int = 56, // NOTE: make sure that LoadQueueRAWSize is power of 2.
  RollbackGroupSize: Int = 8,
  LoadQueueReplaySize: Int = 36,
  LoadDependenceScoreBoardWidth: Int = 4,
  LoadUncacheBufferSize: Int = 16,
  LoadQueueNWriteBanks: Int = 8, // NOTE: make sure that LoadQueueRARSize/LoadQueueRAWSize is divided by LoadQueueNWriteBanks
  StoreQueuePhysicalSize: Int = 64, // preferably a power of 2
  StoreQueueMultiple: Int = 2, // preferably a power of 2
  StoreQueueSnapshotInterval: Int = 1, // must a power of 2
  SQUnalignQueueSize: Int = 2,
  VlsQueueSize: Int = 8,
  RobSize: Int = 160,
  RedirectWriteBackDelay: Int = 1, // Zero bypasses the redirect writeback queue.
  RabSize: Int = 352,
  VTypeBufferSize: Int = 64, // used to reorder vtype
  IssueQueueSize: Int = 20,
  IssueQueueCompEntrySize: Int = 12,
  EnableBackendV2Config: Boolean = false,
  EnableDispatchIQBalanceOpt: Boolean = true,
  intPreg: PregParams = IntPregParams(
    numEntries = 224,
    numBank    = 4,
    numRead    = None,
    numWrite   = None,
  ),
  fpPreg: PregParams = FpPregParams(
    numEntries = 256,
    numBank    = 1,
    numRead    = None,
    numWrite   = None,
  ),
  vfPreg: VfPregParams = VfPregParams(
    numEntries = 128,
    numBank    = 1,
    numRead    = None,
    numWrite   = None,
  ),
  v0Preg: V0PregParams = V0PregParams(
    numEntries = 22,
    numBank    = 1,
    numRead    = None,
    numWrite   = None,
  ),
  vlPreg: VlPregParams = VlPregParams(
    numEntries = 32,
    numBank    = 1,
    numRead    = None,
    numWrite   = None,
  ),
  IntRegCacheSize: Int = 24,
  MemRegCacheSize: Int = 12,
  intSchdVlWbPort: Int = 0,
  vfSchdVlWbPort: Int = 1,
  /**
    * NOTE:
    *   1. The prefetch priority is from high to low according to the order in the Seq.
    *   2. Add BertiParams() will enable Berti and Stride will be closed by default.
    *      If you want to enable both Berti and Stride prefetcher,
    *      please set constant "modeStrideBerti" in PrefetcherWrapper.scala to "bothOn".
    *      TODO: separate Stream and Stride prefetcher in the future.
    */
  prefetcher: Seq[PrefetcherParams] = Seq(StreamStrideParams(), BertiParams(), SMSParams()),
  modeStrideBerti: Int = 0b01, // 00 bothOff, 01 strideOnBertiOff, 10 strideOffBertiOn, 11 bothOn
  IfuRedirectNum: Int = 1,
  LoadPipelineWidth: Int = 3,
  StorePipelineWidth: Int = 2,
  VecLoadPipelineWidth: Int = 2,
  VecStorePipelineWidth: Int = 2,
  VecMemSrcInWidth: Int = 2,
  VecMemInstWbWidth: Int = 1,
  VecMemDispatchWidth: Int = 1,
  VecMemDispatchMaxNumber: Int = 16,
  VecMemUnitStrideMaxFlowNum: Int = 2,
  VecMemLSQEnqIteratorNumberSeq: Seq[Int] = Seq(16, 16, 16, 16, 16, 16),
  StoreBufferSize: Int = 16,
  StoreBufferThreshold: Int = 9,
  EnsbufferWidth: Int = 2,
  LoadDependencyWidth: Int = 2,
  // ============ VLSU ============
  VlMergeBufferSize: Int = 16,
  VsMergeBufferSize: Int = 16,
  UopWritebackWidth: Int = 2,
  VLUopWritebackWidth: Int = 2,
  VSUopWritebackWidth: Int = 1,
  VSegmentBufferSize: Int = 8,
  // ==============================
  UncacheBufferSize: Int = 16,
  EnableLoadToLoadForward: Boolean = false,
  EnableFastForward: Boolean = true,
  EnableLdVioCheckAfterReset: Boolean = true,
  EnableSoftPrefetchAfterReset: Boolean = true,
  EnableCacheErrorAfterReset: Boolean = true,
  EnableAccurateLoadError: Boolean = false,
  EnableUncacheWriteOutstanding: Boolean = false,
  EnableHardwareStoreMisalign: Boolean = true,
  EnableHardwareLoadMisalign: Boolean = true,
  EnableStorePrefetchAtIssue: Boolean = false,
  EnableStorePrefetchAtCommit: Boolean = false,
  EnableAtCommitMissTrigger: Boolean = true,
  EnableStorePrefetchSMS: Boolean = false,
  EnableStorePrefetchSPB: Boolean = false,
  HasCMO: Boolean = true,
  MMUAsidLen: Int = 16, // max is 16, 0 is not supported now
  MMUVmidLen: Int = 14,
  ReSelectLen: Int = 7, // load replay queue replay select counter len
  iwpuParameters: WPUParameters = WPUParameters(
    enWPU = false,
    algoName = "mmru",
    isICache = true,
  ),
  dwpuParameters: WPUParameters = WPUParameters(
    enWPU = false,
    algoName = "mmru",
    enCfPred = false,
    isICache = false,
  ),
  itlbParameters: TLBParameters = TLBParameters(
    name = "itlb",
    fetchi = true,
    useDmode = false,
    NWays = 48,
  ),
  itlbPortNum: Int = 1, // ICache does not support cross-page fetch in V3, we need only 1 port
  ipmpPortNum: Int = 2, // ICache(PrefetchPipe + MainPipe)
  ldtlbParameters: TLBParameters = TLBParameters(
    name = "ldtlb",
    NWays = 48,
    outReplace = false,
    lgMaxSize = 4
  ),
  sttlbParameters: TLBParameters = TLBParameters(
    name = "sttlb",
    NWays = 48,
    outReplace = false,
    lgMaxSize = 4
  ),
  hytlbParameters: TLBParameters = TLBParameters(
    name = "hytlb",
    NWays = 48,
    outReplace = false,
    lgMaxSize = 4
  ),
  pftlbParameters: TLBParameters = TLBParameters(
    name = "pftlb",
    NWays = 48,
    outReplace = false,
    lgMaxSize = 4
  ),
  l2ToL1tlbParameters: TLBParameters = TLBParameters(
    name = "l2tlb",
    NWays = 48,
    outReplace = false,
  ),
  refillBothTlb: Boolean = false,
  btlbParameters: TLBParameters = TLBParameters(
    name = "btlb",
    NWays = 48,
  ),
  l2tlbParameters: L2TLBParameters = L2TLBParameters(),
  NumPerfCounters: Int = 16,
  dcacheParametersOpt: Option[DCacheParameters] = Some(DCacheParameters(
    tagECC = Some("secded"),
    dataECC = Some("secded"),
    replacer = Some("setplru"),
    nMissEntries = 16,
    nProbeEntries = 8,
    nReleaseEntries = 18,
    nMaxPrefetchEntry = 6,
    enableTagEcc = true,
    enableDataEcc = true
  )),
  L2CacheParamsOpt: Option[L2Param] = Some(L2Param(
    name = "l2",
    ways = 8,
    sets = 1024, // default 512KB L2
    prefetch = Seq(xscache.coupledL2.prefetch.PrefetchReceiverParams(), xscache.coupledL2.prefetch.BOPParameters(),
      xscache.coupledL2.prefetch.TPParameters()),
  )),
  L2NBanks: Int = 1,
  softTLB: Boolean = false, // dpi-c l1tlb debug only
  softPTW: Boolean = false, // dpi-c l2tlb debug only
  softPTWDelay: Int = 1,
  wfiResume: Boolean = true,
  hartIDDmodeWidth: Int = -1, // only for Customization
  enableResetMtvec: Boolean = false, // only for Customization
){
  def ISABase = "rv64i"
  def ISAExtensions = Seq(
    // single letter extensions, in canonical order
    "i", "m", "a", "f", "d", "c", "b", "v", "h",
    // multi-letter extensions, sorted alphanumerically
    "sdext", "sdtrig", "sha", "shcounterenw", "shgatpa", "shlcofideleg", "shtvala", "shvsatpa", "shvstvala",
    "shvstvecd", "smaia", "smcdeleg", "smcntrpmf", "smcsrind", "smdbltrp", "smmpm", "smnpm", "smrnmi", "smstateen",
    "ss1p13", "ssaia", "ssccfg", "ssccptr", "sscofpmf", "sscounterenw", "sscsrind", "ssdbltrp", "ssnpm",
    "sspm", "ssstateen", "ssstrict", "sstc", "sstvala", "sstvecd", "ssu64xl", "supm", "sv39",
    "sv48", "svade", "svbare", "svinval", "svnapot", "svpbmt", "za64rs", "zabha", "zacas", "zama16b", "zawrs", "zba",
    "zbb", "zbc", "zbkb", "zbkc", "zbkx", "zbs", "zcb", "zcmop", "zfa", "zfh", "zfhmin", "zic64b",
    "zicbom", "zicbop", "zicboz", "ziccamoa", "ziccamoc", "ziccif", "zicclsm", "ziccrse", "zicntr", "zicond",
    "zicsr", "zifencei", "zihintntl", "zihintpause", "zihpm", "zimop", "zkn", "zknd", "zkne", "zknh",
    "zksed", "zksh", "zkt", "zvbb", "zvfh", "zvfhmin", "zvkt", "zvl128b", "zvl32b", "zvl64b"
  )

  def vlWidth = log2Up(VLEN) + 1

  def VecLogicRegs = VecStdLogicRegs + VecInnerLogicRegs

  /*
    Top-Down, ExecutionStall used
  */
  def fewUops = 4

  /**
   * the minimum element length of vector elements
   */
  val minVecElen: Int = 8

  /**
   * the maximum number of elements in vector register
   */
  val maxElemPerVreg: Int = VLEN / minVecElen

  val RegCacheSize = IntRegCacheSize + MemRegCacheSize
  val RegCacheIdxWidth = log2Up(RegCacheSize)

  // Group endpoints by physical port. Each (port, priority) pair sets priority independently of tuple position.
  // SrcN names the EXU source slot. An RF qualifier distinguishes alternatives in the same slot.

  // List all integer and floating-point read ports so moving a source only changes two rows.
  private val (alu0Src0, std0IntSrc0)        = (IntRD(0, 0), IntRD(0, 1))
  private val (alu0Src1, bju0Src0)           = (IntRD(1, 0), IntRD(1, 1))
  private val (alu1Src0, std1IntSrc0)        = (IntRD(2, 0), IntRD(2, 1))
  private val (alu1Src1, bju1Src0)           = (IntRD(3, 0), IntRD(3, 1))
  private val alu2Src0                       = IntRD(4, 0)
  private val (alu2Src1, bju2Src0)           = (IntRD(5, 0), IntRD(5, 1))
  private val (alu3Src0, sta0Src0)           = (IntRD(6, 0), IntRD(6, 1))
  private val (ldu0Src0, alu3Src1, bju0Src1) = (IntRD(7, 0), IntRD(7, 1), IntRD(7, 2))
  private val (alu4Src0, sta1Src0)           = (IntRD(8, 0), IntRD(8, 1))
  private val (ldu1Src0, alu4Src1, bju1Src1) = (IntRD(9, 0), IntRD(9, 1), IntRD(9, 2))
  private val alu5Src0                       = IntRD(10, 0)
  private val (ldu2Src0, alu5Src1, bju2Src1) = (IntRD(11, 0), IntRD(11, 1), IntRD(11, 2))

  private val alu0IntWb               = IntWB(0, 0)
  private val alu1IntWb               = IntWB(1, 0)
  private val alu2IntWb               = IntWB(2, 0)
  private val (alu3IntWb, fex0IntWb)  = (IntWB(3, 0), IntWB(3, 1))
  private val (alu4IntWb, vfex0IntWb) = (IntWB(4, 0), IntWB(4, 1))
  private val alu5IntWb               = IntWB(5, 0)
  private val ldu0IntWb               = IntWB(6, 0)
  private val ldu1IntWb               = IntWB(7, 0)
  private val ldu2IntWb               = IntWB(8, 0)

  private val fex0Src0                  = FpRD(0, 0)
  private val fex0Src1                  = FpRD(1, 0)
  private val fex0Src2                  = FpRD(2, 0)
  private val fex1Src0                  = FpRD(3, 0)
  private val fex1Src1                  = FpRD(4, 0)
  private val fex1Src2                  = FpRD(5, 0)
  private val fex2Src0                  = FpRD(6, 0)
  private val fex2Src1                  = FpRD(7, 0)
  private val fex2Src2                  = FpRD(8, 0)
  private val fex3Src0                  = FpRD(9, 0)
  private val fex3Src1                  = FpRD(10, 0)
  private val fex3Src2                  = FpRD(11, 0)
  private val (std0FpSrc0, vfex0FpSrc0) = (FpRD(12, 0), FpRD(12, 1))
  private val (std1FpSrc0, vfex1FpSrc0) = (FpRD(13, 0), FpRD(13, 1))

  private val (fex0FpWb, alu2FpWb)  = (FpWB(0, 0), FpWB(0, 1))
  private val fex1FpWb              = FpWB(1, 0)
  private val fex2FpWb              = FpWB(2, 0)
  private val fex3FpWb              = FpWB(3, 0)
  private val ldu0FpWb              = FpWB(4, 0)
  private val ldu1FpWb              = FpWB(5, 0)
  private val (ldu2FpWb, vfex0FpWb) = (FpWB(6, 0), FpWB(6, 0))

  private val ldu0VfWb  = VfWB(0, 0)
  private val ldu1VfWb  = VfWB(1, 0)
  private val ldu2VfWb  = VfWB(2, 0)
  private val vfex0VfWb = VfWB(3, 0)
  private val vfex1VfWb = VfWB(4, 0)
  private val vfex2VfWb = VfWB(5, 0)
  private val vfex3VfWb = VfWB(6, 0)

  val intSchdParams = {
    implicit val schdType: SchedulerType = IntScheduler()
    SchdBlockParams(Seq(
      IssueBlockParams(Seq(
        ExeUnitParams("ALU0", Seq(AluCfg, CsrCfg, FenceCfg, LinkCfg), Seq(alu0IntWb), Seq(Seq(alu0Src0), Seq(alu0Src1)), true, 2),
        ExeUnitParams("BJU0", Seq(BrhCfg, NJmpCfg), Seq(), Seq(Seq(bju0Src0), Seq(bju0Src1)))
      ), numEntries = 18, numEnq = 2, numComp = 10),
      IssueBlockParams(Seq(
        ExeUnitParams("ALU1", Seq(AluCfg, DivCfg), Seq(alu1IntWb), Seq(Seq(alu1Src0), Seq(alu1Src1)), true, 2),
        ExeUnitParams("BJU1", Seq(BrhCfg, NJmpCfg), Seq(), Seq(Seq(bju1Src0), Seq(bju1Src1)))
      ), numEntries = 18, numEnq = 2, numComp = 10),
      IssueBlockParams(Seq(
        ExeUnitParams(
          "ALU2",
          Seq(AluCfg, I2fCfg),
          Seq(alu2IntWb, alu2FpWb),
          Seq(Seq(alu2Src0), Seq(alu2Src1)),
          true,
          2,
        ),
        ExeUnitParams("BJU2", Seq(BrhCfg, NJmpCfg), Seq(), Seq(Seq(bju2Src0), Seq(bju2Src1)))
      ), numEntries = 18, numEnq = 2, numComp = 10),
      IssueBlockParams(Seq(
        ExeUnitParams(
          "ALU3",
          Seq(AluCfg, BkuCfg, VSetCfg),
          Seq(alu3IntWb),
          Seq(Seq(alu3Src0), Seq(alu3Src1)),
          true,
          2,
          vlRD = VlRD(9, 0),
          vlWB = VlWB(intSchdVlWbPort, 0),
        )
      ), numEntries = IssueQueueSize, numEnq = 2, numComp = IssueQueueCompEntrySize),
      IssueBlockParams(Seq(
        ExeUnitParams("ALU4", Seq(AluCfg, MulCfg), Seq(alu4IntWb), Seq(Seq(alu4Src0), Seq(alu4Src1)), true, 2)
      ), numEntries = IssueQueueSize, numEnq = 2, numComp = IssueQueueCompEntrySize),
      IssueBlockParams(Seq(
        ExeUnitParams("ALU5", Seq(AluCfg, MulCfg), Seq(alu5IntWb), Seq(Seq(alu5Src0), Seq(alu5Src1)), true, 2)
      ), numEntries = IssueQueueSize, numEnq = 2, numComp = IssueQueueCompEntrySize),
      IssueBlockParams(Seq(
        ExeUnitParams(
          "LDU0",
          Seq(LduCfg),
          Seq(ldu0IntWb, ldu0FpWb, ldu0VfWb),
          Seq(Seq(ldu0Src0)),
          true,
          2,
          vlRD = VlRD(4, 0),
          v0WB = V0WB(4, 0),
          v0RD = V0RD(4, 0),
        ),
      ), numEntries = 20, numEnq = 2, numComp = 12),
      IssueBlockParams(Seq(
        ExeUnitParams(
          "LDU1",
          Seq(LduCfg),
          Seq(ldu1IntWb, ldu1FpWb, ldu1VfWb),
          Seq(Seq(ldu1Src0)),
          true,
          2,
          vlRD = VlRD(5, 0),
          v0WB = V0WB(5, 0),
          v0RD = V0RD(5, 0),
        ),
      ), numEntries = 20, numEnq = 2, numComp = 12),
      IssueBlockParams(Seq(
        ExeUnitParams(
          "LDU2",
          Seq(LduCfg),
          Seq(ldu2IntWb, ldu2FpWb, ldu2VfWb),
          Seq(Seq(ldu2Src0)),
          true,
          2,
          vlRD = VlRD(6, 0),
          v0WB = V0WB(6, 0),
          v0RD = V0RD(6, 0),
        ),
      ), numEntries = 20, numEnq = 2, numComp = 12),
      IssueBlockParams(Seq(
        ExeUnitParams(
          "STA0",
          Seq(StaCfg, MouCfg),
          Seq(FakeIntWB()),
          Seq(Seq(sta0Src0)),
          vlRD = VlRD(7, 0),
          v0RD = V0RD(7, 0),
        ),
      ), numEntries = 16, numEnq = 2, numComp = 12),
      IssueBlockParams(Seq(
        ExeUnitParams(
          "STA1",
          Seq(StaCfg, MouCfg),
          Seq(FakeIntWB()),
          Seq(Seq(sta1Src0)),
          vlRD = VlRD(8, 0),
          v0RD = V0RD(8, 0),
        ),
      ), numEntries = 16, numEnq = 2, numComp = 12),
      IssueBlockParams(Seq(
        ExeUnitParams("STD0", Seq(StdCfg, MoudCfg), Seq(), Seq(Seq(std0IntSrc0, std0FpSrc0))),
      ), numEntries = 16, numEnq = 2, numComp = 12),
      IssueBlockParams(Seq(
        ExeUnitParams("STD1", Seq(StdCfg, MoudCfg), Seq(), Seq(Seq(std1IntSrc0, std1FpSrc0))),
      ), numEntries = 16, numEnq = 2, numComp = 12),
    ),
      numPregs = intPreg.numEntries,
      numDeqOutside = 0,
      schdType = schdType,
      rfDataWidth = intPreg.dataCfg.dataWidth,
    )
  }

  val fpSchdParams = {
    implicit val schdType: SchedulerType = FpScheduler()
    SchdBlockParams(Seq(
      // FcmpCfg and FcvtCfg must be in the same ExuUnit because they both need to write to the integer register file.
      IssueBlockParams(Seq(
        ExeUnitParams(
          "FEX0",
          Seq(FaluCfg, FmulCfg, FcvtCfg, FcmpCfg),
          Seq(fex0FpWb, fex0IntWb),
          Seq(Seq(fex0Src0), Seq(fex0Src1), Seq(fex0Src2)),
        ),
      ), numEntries = 20, numEnq = 2, numComp = 18),
      IssueBlockParams(Seq(
        ExeUnitParams("FEX1", Seq(FaluCfg, FmulCfg, FdivCfg), Seq(fex1FpWb), Seq(Seq(fex1Src0), Seq(fex1Src1), Seq(fex1Src2))),
      ), numEntries = 20, numEnq = 2, numComp = 18),
      IssueBlockParams(Seq(
        ExeUnitParams("FEX2", Seq(FaluCfg, FmulCfg, FdivCfg), Seq(fex2FpWb), Seq(Seq(fex2Src0), Seq(fex2Src1), Seq(fex2Src2))),
      ), numEntries = 20, numEnq = 2, numComp = 18),
      IssueBlockParams(Seq(
        ExeUnitParams("FEX3", Seq(FaluCfg, FmulCfg), Seq(fex3FpWb), Seq(Seq(fex3Src0), Seq(fex3Src1), Seq(fex3Src2))),
      ), numEntries = 20, numEnq = 2, numComp = 18),
    ),
      numPregs = fpPreg.numEntries,
      numDeqOutside = 0,
      schdType = schdType,
      rfDataWidth = fpPreg.dataCfg.dataWidth,
    )
  }

  val vecSchdParams = {
    implicit val schdType: SchedulerType = VecScheduler()
    SchdBlockParams(Seq(
      IssueBlockParams(Seq(
        ExeUnitParams(
          "VFEX0",
          Seq(VialuCfg, VimacCfg, VmoveCfg, VfcvtCfg, VfmacCfg),
          Seq(vfex0VfWb, vfex0IntWb, vfex0FpWb),
          Seq(Seq(VfRD(0, 0), vfex0FpSrc0), Seq(VfRD(1, 0)), Seq(VfRD(2, 0))),
          vlRD = VlRD(0, 0),
          v0WB = V0WB(0, 0),
          v0RD = V0RD(0, 0),
        ),
      ), numEntries = 16, numEnq = 2, numComp = 14),
      IssueBlockParams(Seq(
        ExeUnitParams(
          "VFEX1",
          Seq(VialuCfg, VidivCfg, VfmacCfg, VfdivCfg),
          Seq(vfex1VfWb),
          Seq(Seq(VfRD(3, 0), vfex1FpSrc0), Seq(VfRD(4, 0)), Seq(VfRD(5, 0))),
          vlRD = VlRD(1, 0),
          v0WB = V0WB(1, 0),
          v0RD = V0RD(1, 0),
        ),
      ), numEntries = 16, numEnq = 2, numComp = 14),
      IssueBlockParams(Seq(
        ExeUnitParams(
          "VFEX2",
          Seq(VialuCfg),
          Seq(vfex2VfWb),
          Seq(Seq(VfRD(6, 0)), Seq(VfRD(7, 0)), Seq(VfRD(8, 0))),
          vlRD = VlRD(2, 0),
          v0WB = V0WB(2, 0),
          v0RD = V0RD(2, 0),
        ),
      ), numEntries = 16, numEnq = 2, numComp = 14),
      IssueBlockParams(Seq(
        ExeUnitParams(
          "VFEX3",
          Seq(VialuCfg),
          Seq(vfex3VfWb),
          Seq(Seq(VfRD(9, 0)), Seq(VfRD(10, 0)), Seq(VfRD(11, 0))),
          vlRD = VlRD(3, 0),
          v0WB = V0WB(3, 0),
          v0RD = V0RD(3, 0),
        ),
      ), numEntries = 16, numEnq = 2, numComp = 14),
      IssueBlockParams(Seq(
        ExeUnitParams(
          "VSTD0",
          Seq(VStdCfg),
          Seq(),
          Seq(Seq(VfRD(12, 0))),
        )
      ), numEntries = 16, numEnq = 2, numComp = 14),
      IssueBlockParams(Seq(
        ExeUnitParams(
          "VSTD1",
          Seq(VStdCfg),
          Seq(),
          Seq(Seq(VfRD(13, 0))),
        )
      ), numEntries = 16, numEnq = 2, numComp = 14),
    ),
      numPregs = vfPreg.numEntries,
      numDeqOutside = 0,
      schdType = schdType,
      rfDataWidth = vfPreg.dataCfg.dataWidth,
    )
  }

  def PregIdxWidthMax = intPreg.addrWidth max vfPreg.addrWidth

  def iqWakeUpParams = {
    Seq(
      WakeUpConfig(
        Seq("ALU0", "ALU1", "ALU2", "ALU3", "ALU4", "ALU5", "LDU0", "LDU1", "LDU2") ->
        Seq("ALU0", "ALU1", "ALU2", "ALU3", "ALU4", "ALU5", "LDU0", "LDU1", "LDU2", "STA0", "STA1", "STD0", "STD1", "BJU0", "BJU1", "BJU2")
      ),
      WakeUpConfig(
        Seq("FEX0", "FEX1", "FEX2", "FEX3") ->
        Seq("FEX0", "FEX1", "FEX2", "FEX3")
      ),
      // TODO load wakeup to fp delay 1 cycle
      WakeUpConfig(
        Seq("LDU0", "LDU1", "LDU2") ->
        Seq("FEX0", "FEX1", "FEX2", "FEX3")
      ),
      // TODO fp wakeup to std delay 1 cycle
      WakeUpConfig(
        Seq("FEX0", "FEX1", "FEX2", "FEX3") ->
        Seq("STD0", "STD1")
      ),
    ).flatten
  }

  def fakeIntPreg = FakeIntPregParams(intPreg.numEntries, intPreg.numBank, intPreg.numRead, intPreg.numWrite)

  val backendParams: BackendParams = backend.BackendParams(
    Map(
      IntScheduler() -> (if (EnableBackendV2Config) backend.BackendV2SchdParams.intSchdParams else intSchdParams),
      FpScheduler()  -> (if (EnableBackendV2Config) backend.BackendV2SchdParams.fpSchdParams else fpSchdParams),
      VecScheduler() -> (if (EnableBackendV2Config) backend.BackendV2SchdParams.vecSchdParams else vecSchdParams),
    ),
    Seq(
      intPreg,
      fpPreg,
      vfPreg,
      v0Preg,
      vlPreg,
      fakeIntPreg
    ),
    (if (EnableBackendV2Config) backend.BackendV2SchdParams.iqWakeUpParams else iqWakeUpParams),
  )

  // Parameters for trace extension.
  // Trace parameters is useful for XSTOP.
  val traceParams: TraceParams = new TraceParams(
    TraceGroupNum  = 3,
    IaddrWidth     = GPAddrBitsSv48x4,
    PrivWidth      = 3,
    ItypeWidth     = 4,
    IlastsizeWidth = 1,
  )

  val ErrorRecordInterfaceParam = new ErrorRecordInterfaceParam(
    errorSource = Seq(
      "dcache",
      "icache",
      "l2",
      "uncache"
    ),
    recordParams = Seq(
      ErrorRecordInfoParam("dcache-data", ErrorRecordType.CacheBlockDataError),
      ErrorRecordInfoParam("dcache-tag", ErrorRecordType.CacheAddressOrStateError),
      ErrorRecordInfoParam("icache-data", ErrorRecordType.CacheBlockDataError),
      ErrorRecordInfoParam("icache-tag", ErrorRecordType.CacheAddressOrStateError),
      ErrorRecordInfoParam("l2cache-data", ErrorRecordType.CacheBlockDataError),
      ErrorRecordInfoParam("l2cache-tag", ErrorRecordType.CacheAddressOrStateError),
      ErrorRecordInfoParam("uncache-denied", ErrorRecordType.InterconnectOther),
      ErrorRecordInfoParam("uncache-corrupt", ErrorRecordType.InterconnectDataError)
    )
  )
}

case object DebugOptionsKey extends Field[DebugOptions]

case class DebugOptions
(
  FPGAPlatform: Boolean = false,
  DumpCSR: Boolean = false,
  ResetGen: Boolean = false,
  EnableDifftest: Boolean = false,
  AlwaysBasicDiff: Boolean = true,
  FullBasicDiff: Boolean = false,
  EnableDebug: Boolean = false,
  EnablePerfDebug: Boolean = true,
  PerfLevel: String = "VERBOSE",
  EnableXMR: Boolean = true,
  SimMemSize: Long = 8190L * 1024 * 1024 * 1024, // same as PMA, (0x80000000L, 0x80000000000L)
  UseDRAMSim: Boolean = false,
  UseMCSim: Boolean = false,
  UseYuQuan: Boolean = false,
  EnableConstantin: Boolean = false,
  EnableChiselDB: Boolean = false,
  AlwaysBasicDB: Boolean = true,
  EnableRollingDB: Boolean = false,
  EnableSimFrontend: Boolean = false,
  TraceRTLMode: Boolean = false
)

case object DFTOptionsKey extends Field[DFTOptions]

case class DFTOptions
(
  EnableMbist: Boolean = true, // enable mbist default
  EnableSramCtl: Boolean = false,
)

trait HasXSParameter {

  implicit val p: Parameters

  def PAddrBits = p(SoCParamsKey).PAddrBits // PAddrBits is Phyical Memory addr bits
  def PmemRanges = p(SoCParamsKey).PmemRanges
  def KeyIDBits = p(CVMParamsKey).KeyIDBits
  final val PageOffsetWidth = 12
  def NodeIDWidth = p(SoCParamsKey).NodeIDWidthList(p(CHIIssue)) // NodeID width among NoC

  def coreParams = p(XSCoreParamsKey)
  def env = p(DebugOptionsKey)

  def ISABase = coreParams.ISABase
  def ISAExtensions = coreParams.ISAExtensions
  def XLEN = coreParams.XLEN
  def VLEN = coreParams.VLEN
  def VLENB = VLEN / 8
  def vOffsetBits = log2Up(VLENB) // bits-width to index offset inside a vector reg
  def ELEN = coreParams.ELEN
  def HSXLEN = coreParams.HSXLEN
  val minFLen = 32
  val fLen = 64
  def hartIdLen = p(MaxHartIdBits)
  def hartIDDmodeWidth = coreParams.hartIDDmodeWidth
  def enableResetMtvec = coreParams.enableResetMtvec
  val xLen = XLEN
  assert(!(HasMptCheck == true && HasBitmapCheck == true), "Conflicts: MPT and Bitmap can't be used together")
  def HasMptCheck = coreParams.HasMptCheck && !coreParams.HasBitmapCheck
  def HasBitmapCheck = coreParams.HasBitmapCheck

  /** prefetch config */
  def prefetcherSeq = coreParams.prefetcher
  def prefetcherNum = max(prefetcherSeq.size, 1) //TODO lyq: 1 for simpler code generation, but it's also ugly
  def PfNumInDtlbLD = prefetcherSeq.count(_.tlbPlace == TLBPlace.dtlb_ld)
  def PfNumInDtlbPF = prefetcherSeq.count(_.tlbPlace == TLBPlace.dtlb_pf) + 1 // 1 for l2 prefetch
  def hasSMS = coreParams.prefetcher.exists(_.isInstanceOf[SMSParams])
  def hasBerti = coreParams.prefetcher.exists(_.isInstanceOf[BertiParams])
  def hasStreamStride = coreParams.prefetcher.exists(_.isInstanceOf[StreamStrideParams])

  def HasMExtension = coreParams.HasMExtension
  def HasCExtension = coreParams.HasCExtension
  def HasHExtension = coreParams.HasHExtension
  def EnableSv48 = coreParams.EnableSv48
  def HasDiv = coreParams.HasDiv
  def HasDcache = coreParams.HasDCache
  def AddrBits = coreParams.AddrBits // AddrBits is used in some cases
  def PAddrBitsMax = coreParams.PAddrBitsMax
  def GPAddrBitsSv39x4 = coreParams.GPAddrBitsSv39x4
  def GPAddrBitsSv48x4 = coreParams.GPAddrBitsSv48x4
  def GPAddrBits = {
    if (EnableSv48)
      coreParams.GPAddrBitsSv48x4
    else
      coreParams.GPAddrBitsSv39x4
  }
  def VAddrBits = {
    if (HasHExtension) {
      if (EnableSv48)
        coreParams.GPAddrBitsSv48x4
      else
        coreParams.GPAddrBitsSv39x4
    } else {
      if (EnableSv48)
        coreParams.VAddrBitsSv48
      else
        coreParams.VAddrBitsSv39
    }
  } // VAddrBits is Virtual Memory addr bits

  def GuardedVAddrBits = VAddrBits + 1 // 1 extra guard bit for overflow/canonical check

  def SdidLength = coreParams.SdidLength
  def AsidLength = coreParams.AsidLength
  def VmidLength = coreParams.VmidLength
  def ReSelectLen = coreParams.ReSelectLen
  def AddrBytes = AddrBits / 8 // unused
  def DataBits = XLEN
  def DataBytes = DataBits / 8
  def QuadWordBits = DataBits * 2
  def QuadWordBytes = QuadWordBits / 8
  def VDataBytes = VLEN / 8
  def HasFPU = coreParams.HasFPU
  def HasVPU = coreParams.HasVPU
  def HasCustomCSRCacheOp = coreParams.HasCustomCSRCacheOp
  def EnableTlbDebug = coreParams.EnableTlbDebug
  def EnableCommitGHistDiff = coreParams.EnableCommitGHistDiff
  def EnableClockGate = coreParams.EnableClockGate

  def CacheLineSize = coreParams.CacheLineSize
  def CacheLineHalfWord = CacheLineSize / 16
  def FtqSize = coreParams.frontendParameters.ftqParameters.FtqSize
  def MaxPredictionNum = coreParams.frontendParameters.MaxPredictionNum
  def FetchBlockInstOffsetWidth: Int = log2Ceil(coreParams.frontendParameters.FetchBlockSize / instBytes)
  def backendParams: BackendParams = coreParams.backendParams
  def DecodeWidth = coreParams.DecodeWidth
  def RenameWidth = coreParams.RenameWidth
  def CommitWidth = coreParams.CommitWidth
  def RobCommitWidth = coreParams.RobCommitWidth
  def RabCommitWidth = coreParams.RabCommitWidth
  def MaxUopSize = coreParams.MaxUopSize
  def EnableRobCompression = coreParams.EnableRobCompression
  def EnableRenameSnapshot = coreParams.EnableRenameSnapshot
  def RenameSnapshotNum = coreParams.RenameSnapshotNum
  def EnableLoadFastWakeUp = coreParams.EnableLoadFastWakeUp
  def IntLogicRegs = coreParams.IntLogicRegs
  def FpLogicRegs = coreParams.FpLogicRegs
  def VecLogicRegs = coreParams.VecLogicRegs
  def VecStdLogicRegs = coreParams.VecStdLogicRegs
  def V0LogicRegs = coreParams.V0LogicRegs
  def VlLogicRegs = coreParams.VlLogicRegs
  def MaxLogicRegs = Set(IntLogicRegs, FpLogicRegs, VecLogicRegs, V0LogicRegs, VlLogicRegs).max
  def LogicRegsWidth = log2Ceil(MaxLogicRegs)
  def V0_IDX = coreParams.V0_IDX
  def Vl_IDX = coreParams.Vl_IDX
  def IntPhyRegs = coreParams.intPreg.numEntries
  def FpPhyRegs = coreParams.fpPreg.numEntries
  def VfPhyRegs = coreParams.vfPreg.numEntries
  def V0PhyRegs = coreParams.v0Preg.numEntries
  def VlPhyRegs = coreParams.vlPreg.numEntries
  def MaxPhyRegs = Seq(IntPhyRegs, FpPhyRegs, VfPhyRegs, V0PhyRegs, VlPhyRegs).max
  def IntPhyRegIdxWidth = log2Up(IntPhyRegs)
  def FpPhyRegIdxWidth = log2Up(FpPhyRegs)
  def VfPhyRegIdxWidth = log2Up(VfPhyRegs)
  def V0PhyRegIdxWidth = log2Up(V0PhyRegs)
  def VlPhyRegIdxWidth = log2Up(VlPhyRegs)
  def PhyRegIdxWidth = Seq(IntPhyRegIdxWidth, FpPhyRegIdxWidth, VfPhyRegIdxWidth, V0PhyRegIdxWidth, VlPhyRegIdxWidth).max
  def RobSize = coreParams.RobSize
  def RabSize = coreParams.RabSize
  def VTypeBufferSize = coreParams.VTypeBufferSize
  def IntRegCacheSize = coreParams.IntRegCacheSize
  def MemRegCacheSize = coreParams.MemRegCacheSize
  def RegCacheSize = coreParams.RegCacheSize
  def RegCacheIdxWidth = coreParams.RegCacheIdxWidth
  /**
   * the minimum element length of vector elements
   */
  def minVecElen: Int = coreParams.minVecElen

  /**
   * the maximum number of elements in vector register
   */
  def maxElemPerVreg: Int = coreParams.maxElemPerVreg

  def IntRefCounterWidth = log2Ceil(RobSize)
  def LSQEnqWidth = RenameWidth
  def LSQLdEnqWidth = LSQEnqWidth min backendParams.numLoadDp
  def LSQStEnqWidth = LSQEnqWidth min backendParams.numStoreDp
  def VirtualLoadQueueSize = coreParams.VirtualLoadQueueSize
  def LoadQueueRARSize = coreParams.LoadQueueRARSize
  def LoadQueueRAWSize = coreParams.LoadQueueRAWSize
  def RollbackGroupSize = coreParams.RollbackGroupSize
  val RAWlgSelectGroupSize = log2Ceil(RollbackGroupSize)
  val RAWTotalDelayCycles = scala.math.ceil(log2Ceil(LoadQueueRAWSize).toFloat / RAWlgSelectGroupSize).toInt + 1 - 2
  def LoadQueueReplaySize = coreParams.LoadQueueReplaySize
  def LoadDependenceScoreBoardWidth = coreParams.LoadDependenceScoreBoardWidth
  def LoadUncacheBufferSize = coreParams.LoadUncacheBufferSize
  def LoadQueueNWriteBanks = coreParams.LoadQueueNWriteBanks
  def StoreQueuePhysicalSize = coreParams.StoreQueuePhysicalSize
  def StoreQueueMultiple = coreParams.StoreQueueMultiple
  def StoreQueueSize = StoreQueuePhysicalSize * StoreQueueMultiple
  def StoreQueueSnapshotInterval = coreParams.StoreQueueSnapshotInterval
  def SQUnalignQueueSize = coreParams.SQUnalignQueueSize
  def StoreQueueForceWriteSbufferUpper = coreParams.StoreQueuePhysicalSize - 4
  def StoreQueueForceWriteSbufferLower = StoreQueueForceWriteSbufferUpper - 5
  def VirtualLoadQueueMaxStoreQueueSize = VirtualLoadQueueSize max StoreQueuePhysicalSize
  def VlsQueueSize = coreParams.VlsQueueSize

  def MemIQSizeMax = backendParams.intSchdParams.get.issueBlockParams.map(_.numEntries).max
  def IQSizeMax = backendParams.allSchdParams.map(_.issueBlockParams.map(_.numEntries).max).max

  def NumRedirect = backendParams.numRedirect
  def BackendRedirectNum = NumRedirect + 2 //2: ldReplay + Exception
  def FtqRedirectAheadNum = NumRedirect
  def IfuRedirectNum = coreParams.IfuRedirectNum
  def LoadPipelineWidth = coreParams.LoadPipelineWidth
  def StorePipelineWidth = coreParams.StorePipelineWidth
  def VecLoadPipelineWidth = coreParams.VecLoadPipelineWidth
  def VecStorePipelineWidth = coreParams.VecStorePipelineWidth
  def VecMemSrcInWidth = coreParams.VecMemSrcInWidth
  def VecMemInstWbWidth = coreParams.VecMemInstWbWidth
  def VecMemDispatchWidth = coreParams.VecMemDispatchWidth
  def VecMemDispatchMaxNumber = coreParams.VecMemDispatchMaxNumber
  def VecMemUnitStrideMaxFlowNum = coreParams.VecMemUnitStrideMaxFlowNum
  def VecMemLSQEnqIteratorNumberSeq = coreParams.VecMemLSQEnqIteratorNumberSeq
  def StoreBufferSize = coreParams.StoreBufferSize
  def StoreBufferThreshold = coreParams.StoreBufferThreshold
  def EnsbufferWidth = coreParams.EnsbufferWidth
  def LoadDependencyWidth = coreParams.LoadDependencyWidth
  def VlMergeBufferSize = coreParams.VlMergeBufferSize
  def VsMergeBufferSize = coreParams.VsMergeBufferSize
  def UopWritebackWidth = coreParams.UopWritebackWidth
  def VLUopWritebackWidth = coreParams.VLUopWritebackWidth
  def VSUopWritebackWidth = coreParams.VSUopWritebackWidth
  def VSegmentBufferSize = coreParams.VSegmentBufferSize
  def UncacheBufferSize = coreParams.UncacheBufferSize
  def UncacheBufferIndexWidth = log2Up(UncacheBufferSize)
  def EnableLoadToLoadForward = coreParams.EnableLoadToLoadForward
  def EnableFastForward = coreParams.EnableFastForward
  def EnableLdVioCheckAfterReset = coreParams.EnableLdVioCheckAfterReset
  def EnableSoftPrefetchAfterReset = coreParams.EnableSoftPrefetchAfterReset
  def EnableCacheErrorAfterReset = coreParams.EnableCacheErrorAfterReset
  def EnableUncacheWriteOutstanding = coreParams.EnableUncacheWriteOutstanding
  def EnableHardwareStoreMisalign = coreParams.EnableHardwareStoreMisalign
  def EnableHardwareLoadMisalign = coreParams.EnableHardwareLoadMisalign
  def EnableStorePrefetchAtIssue = coreParams.EnableStorePrefetchAtIssue
  def EnableStorePrefetchAtCommit = coreParams.EnableStorePrefetchAtCommit
  def EnableAtCommitMissTrigger = coreParams.EnableAtCommitMissTrigger
  def EnableStorePrefetchSMS = coreParams.EnableStorePrefetchSMS
  def EnableStorePrefetchSPB = coreParams.EnableStorePrefetchSPB
  def MissReqPortCount = {
    if (EnableStorePrefetchAtCommit || EnableStorePrefetchAtIssue || EnableStorePrefetchSPB) {
      1 + backendParams.LduCnt + backendParams.StaCnt
    } else {
      1 + backendParams.LduCnt
    }
  }
  def HasCMO = coreParams.HasCMO
  require(LoadPipelineWidth == backendParams.LdExuCnt, "LoadPipelineWidth must be equal exuParameters.LduCnt!")
  require(StorePipelineWidth == backendParams.StaCnt, "StorePipelineWidth must be equal exuParameters.StuCnt!")
  def Enable3Load3Store = (LoadPipelineWidth == 3 && StorePipelineWidth == 3)
  def asidLen = coreParams.MMUAsidLen
  def vmidLen = coreParams.MMUVmidLen
  def BTLBWidth = coreParams.LoadPipelineWidth + coreParams.StorePipelineWidth
  def refillBothTlb = coreParams.refillBothTlb
  def iwpuParam = coreParams.iwpuParameters
  def dwpuParam = coreParams.dwpuParameters
  def itlbParams = coreParams.itlbParameters
  def ldtlbParams = coreParams.ldtlbParameters
  def sttlbParams = coreParams.sttlbParameters
  def hytlbParams = coreParams.hytlbParameters
  def pftlbParams = coreParams.pftlbParameters
  def l2ToL1Params = coreParams.l2ToL1tlbParameters
  def btlbParams = coreParams.btlbParameters
  def l2tlbParams = coreParams.l2tlbParameters
  def NumPerfCounters = coreParams.NumPerfCounters

  def instBytes = if (HasCExtension) 2 else 4
  def instOffsetBits = log2Ceil(instBytes)

  def icacheCtrlEnabled = coreParams.frontendParameters.icacheParameters.EnableCtrlUnit
  def icacheCtrlAddress = coreParams.frontendParameters.icacheParameters.ctrlUnitParameters.Address // valid only when icacheCtrlEnabled is true

  def dcacheParameters = coreParams.dcacheParametersOpt.getOrElse(DCacheParameters())
  def numMemChannelsFromDcache = coreParams.dcacheParametersOpt.map(_.numMemChannels).getOrElse(1)

  // dcache block cacheline when lr for LRSCCycles - LRSCBackOff cycles
  // for constrained LR/SC loop
  def LRSCCycles = 64
  // for lr storm
  def LRSCBackOff = 8

  // cache hierarchy configurations
  def l1BusDataWidth = 256

  // load violation predict
  def ResetTimeMax2Pow = 20 //1078576
  def ResetTimeMin2Pow = 14 //1024
  // wait table parameters
  def WaitTableSize = 1024
  def MemPredPCWidth = log2Up(WaitTableSize)
  def LWTUse2BitCounter = true
  // store set parameters
  def SSITSize = WaitTableSize
  def LFSTSize = 64
  def SSIDWidth = log2Up(LFSTSize)
  def LFSTWidth = 2
  def strictResetPeriod = 8192
  def StoreSetEnable = true // LWT will be disabled if SS is enabled
  def LFSTEnable = true

  def PCntIncrStep: Int = 6
  def numPCntHc: Int = 17
  def numPCntPtw: Int = 19

  def numCSRPCntFrontend = 8
  def numCSRPCntCtrl     = 8
  def numCSRPCntLsu      = 8
  def numCSRPCntHc       = 5
  def printEventCoding   = true
  def maxCommitStuck = pow(2, 21).toInt

  // Vector load exception
  def maxMergeNumPerCycle = 4

  // Parameters for Sdtrig extension
  protected def TriggerNum = 4
  protected def TriggerChainMaxLength = 2

  // Parameters for Trace extension
  def TraceGroupNum          = coreParams.traceParams.TraceGroupNum
  def CauseWidth             = XLEN
  def TvalWidth              = coreParams.traceParams.IaddrWidth
  def PrivWidth              = coreParams.traceParams.PrivWidth
  def IaddrWidth             = coreParams.traceParams.IaddrWidth
  def ItypeWidth             = coreParams.traceParams.ItypeWidth
  def IretireWidthEncoded    = ((2 + RenameWidth + 1) * RenameWidth / 2).U.getWidth // 2 + 3 + ... + (RenameWidth + 1)
  def IretireWidthCommited   = (RenameWidth * 2).U.getWidth
  def IretireWidthCompressed = (RenameWidth * CommitWidth * 2).U.getWidth
  def IlastsizeWidth         = coreParams.traceParams.IlastsizeWidth

  def wfiResume              = coreParams.wfiResume
  def hasMbist               = p(DFTOptionsKey).EnableMbist
  def hasSramCtl             = p(DFTOptionsKey).EnableSramCtl
  def hasDFT                 = hasMbist || hasSramCtl
}
