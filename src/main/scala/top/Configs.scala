/***************************************************************************************
* Copyright (c) 2021-2025 Beijing Institute of Open Source Chip (BOSC)
* Copyright (c) 2020-2025 Institute of Computing Technology, Chinese Academy of Sciences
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

package top

import chisel3._
import chisel3.util._
import xiangshan._
import utils._
import utility._
import system._
import org.chipsalliance.cde.config._
import freechips.rocketchip.tile.{BusErrorUnit, BusErrorUnitParams, MaxHartIdBits, XLen}
import xiangshan.frontend.FrontendParameters
import xiangshan.frontend.bpu.BpuParameters
import xiangshan.frontend.bpu.TageTableInfo
import xiangshan.frontend.bpu.IttageTableInfo
import xiangshan.frontend.bpu.ScTableInfo
import xiangshan.frontend.bpu.MicroTageInfo
import xiangshan.frontend.bpu.mbtb.MainBtbParameters
import xiangshan.frontend.bpu.tage.TageParameters
import xiangshan.frontend.bpu.sc.ScParameters
import xiangshan.frontend.bpu.ittage.IttageParameters
import xiangshan.frontend.bpu.utage.MicroTageParameters
import xiangshan.frontend.bpu.ras.RasParameters
import xiangshan.frontend.ftq.FtqParameters
import xiangshan.frontend.icache.ICacheParameters
import xiangshan.frontend.ibuffer.IBufferParameters
import freechips.rocketchip.devices.debug._
import xscache.openLLC.OpenLLCParam
import zhujiang.ZJParameters
import freechips.rocketchip.diplomacy._
import xiangshan.backend.regfile._
import xiangshan.cache.DCacheParameters
import xiangshan.cache.mmu.{L2TLBParameters, TLBParameters}
import device.EnableJtag
import xscache.coupledL2._
import xscache.coupledL2.prefetch._
import xscache.common.DirtyField

case object EnableIommuKey extends Field[Boolean](false)

object LLCType extends Enumeration {
  val OpenLLC, ZhuJiang = Value
}

private[top] object CacheSizeParser {
  def toBytes(size: String): Int = size.toUpperCase.replace(" ", "") match {
    case s"${k}KB" => k.trim.toInt * 1024
    case s"${m}MB" => (m.trim.toDouble * 1024 * 1024).toInt
    case s"${g}GB" => (g.trim.toDouble * 1024 * 1024 * 1024).toInt
    case bytes => bytes.trim.toInt
  }
}

class BaseConfig(n: Int) extends Config((site, here, up) => {
  case XLen => 64
  case DebugOptionsKey => DebugOptions()
  case SoCParamsKey => SoCParameters()
  case CVMParamsKey => CVMParameters()
  case PMParameKey => PMParameters()
  case XSTileKey => Seq.tabulate(n){ i => XSCoreParameters(HartId = i) }
  case ExportDebug => DebugAttachParams(protocols = Set(JTAG))
  case DebugModuleKey => Some(DebugModuleParams(
    nAbstractDataWords = (if (site(XLen) == 32) 1 else if (site(XLen) == 64) 2 else 4),
    maxSupportedSBAccess = site(XLen),
    hasBusMaster = true,
    baseAddress = BigInt(0x38020000),
    nScratch = 2,
    crossingHasSafeReset = false,
    hasHartResets = true
  ))
  case JtagDTMKey => JtagDTMKey
  case MaxHartIdBits => log2Up(n) max 6
  case EnableJtag => true.B
  case DFTOptionsKey => DFTOptions()
})

class MinimalConfig(n: Int = 1) extends Config(
  OpenLLCConfig("4MB", ways = 8, banks = 4)
    ++ L2CacheConfig("128KB", inclusive = true, banks = 1, tp = false)
    ++ WithNKBL1D(32, ways = 4)
    ++ new BaseConfig(n).alter((site, here, up) => {
      case XSTileKey => up(XSTileKey).map(
        p => p.copy(
          DecodeWidth = 8,
          RenameWidth = 8,
          RobCommitWidth = 8,
          // FetchWidth = 4, // NOTE: make sure that FTQ SRAM width is not a prime number bigger than 256.
          VirtualLoadQueueSize = 24,
          LoadQueueRARSize = 24,
          LoadQueueRAWSize = 12,
          LoadQueueReplaySize = 24,
          LoadUncacheBufferSize = 8,
          LoadQueueNWriteBanks = 4, // NOTE: make sure that LoadQueue{RAR, RAW, Replay}Size is divided by LoadQueueNWriteBanks.
          RollbackGroupSize = 8,
          StoreQueuePhysicalSize = 16, // preferably a power of 2
          StoreQueueMultiple = 2, // preferably a power of 2
          StoreQueueSnapshotInterval = 1, // must a power of 2
          // ============ VLSU ============
          VlMergeBufferSize = 16,
          VsMergeBufferSize = 8,
          UopWritebackWidth = 2,
          // ==============================
          RobSize = 48,
          RabSize = 96,
          frontendParameters = FrontendParameters(
            FetchBlockSize = 32, // in bytes
            bpuParameters = BpuParameters(
              mbtbParameters = MainBtbParameters(
                NumEntries = 512,
                NumWay = 2,
                NumInternalBanks = 2,
                WriteBufferSize = 2
              ),
              tageParameters = TageParameters(
                TableInfos = Seq(
                  // Size, NumWays, HistoryLength
                  new TageTableInfo(1024, 2, 6),
                  new TageTableInfo(1024, 2, 9),
                  new TageTableInfo(1024, 2, 17),
                  new TageTableInfo(1024, 2, 31)
                ),
              ),
              utageParameters = MicroTageParameters(
                TableInfos = Seq(
                  new MicroTageInfo(512, 6, 6, 15),
                  new MicroTageInfo(512, 12, 6, 15)
                ),
              ),
              scParameters = ScParameters(
                PathTableInfos = Seq(
                  new ScTableInfo(128, 8)
                ),
                GlobalTableInfos = Seq(
                  new ScTableInfo(128, 8)
                ),
                BackwardTableInfos = Seq(
                  new ScTableInfo(128, 4)
                )
              ),
              ittageParameters = IttageParameters(
                TableInfos = Seq(
                  new IttageTableInfo(256, 4),
                  new IttageTableInfo(256, 8),
                  new IttageTableInfo(512, 16)
                ),
                TagWidth = 7
              ),
              rasParameters = RasParameters(
                CommitStackSize = 8,
                SpecQueueSize = 16
              ),
            ),
            ftqParameters = FtqParameters(
              FtqSize = 8,
            ),
            icacheParameters = ICacheParameters( // default 64B blockBytes, 4way, 256set (64KB ICache)
              nSets = 64, // override to 64set in MinimalConfig (16KB ICache)
            ),
            ibufferParameters = IBufferParameters(
              Size = 24,
            ),
          ),
          StoreBufferSize = 4,
          StoreBufferThreshold = 3,
          IssueQueueSize = 10,
          IssueQueueCompEntrySize = 4,
          intPreg = IntPregParams(
            numEntries = 64,
            numBank = 4,
            numRead = None,
            numWrite = None,
          ),
          fpPreg = FpPregParams(
            numEntries = 64,
            numBank = 1,
            numRead = None,
            numWrite = None,
          ),
          vfPreg = VfPregParams(
            numEntries = 160,
            numBank = 1,
            numRead = None,
            numWrite = None,
          ),
          dcacheParametersOpt = Some(DCacheParameters(
            nSets = 64, // 32KB DCache
            nWays = 8,
            tagECC = Some("secded"),
            dataECC = Some("secded"),
            replacer = Some("setplru"),
            nMissEntries = 4,
            nProbeEntries = 4,
            nReleaseEntries = 8,
            nMaxPrefetchEntry = 2,
            enableTagEcc = true,
            enableDataEcc = true,
            cacheCtrlAddressOpt = Some(AddressSet(0x38022000, 0x7f))
          )),
          itlbParameters = TLBParameters(
            name = "itlb",
            fetchi = true,
            useDmode = false,
            NWays = 4,
          ),
          ldtlbParameters = TLBParameters(
            name = "ldtlb",
            NWays = 4,
            outReplace = false,
            lgMaxSize = 4
          ),
          sttlbParameters = TLBParameters(
            name = "sttlb",
            NWays = 4,
            outReplace = false,
            lgMaxSize = 4
          ),
          hytlbParameters = TLBParameters(
            name = "hytlb",
            NWays = 4,
            outReplace = false,
            lgMaxSize = 4
          ),
          pftlbParameters = TLBParameters(
            name = "pftlb",
            NWays = 4,
            outReplace = false,
            lgMaxSize = 4
          ),
          btlbParameters = TLBParameters(
            name = "btlb",
            NWays = 4,
          ),
          l2tlbParameters = L2TLBParameters(
            l3Size = 4,
            l2Size = 4,
            l1nSets = 4,
            l1nWays = 4,
            l1ReservedBits = 1,
            l0nSets = 4,
            l0nWays = 8,
            l0ReservedBits = 0,
            spSize = 4,
          ),
          L2CacheParamsOpt = Some(L2Param(
            name = "L2",
            ways = 8,
            sets = 128,
            echoField = Seq(DirtyField()),
            prefetch = Nil,
            clientCaches = Seq(L1Param(
              "dcache",
              isKeywordBitsOpt = p.dcacheParametersOpt.get.isKeywordBitsOpt
            )),
          )),
          L2NBanks = 2,
          prefetcher = Nil // if L2 pf_recv_node does not exist, disable SMS prefetcher
        )
      )
      case SoCParamsKey =>
        up(SoCParamsKey).copy(
          OpenLLCParamsOpt = Some(OpenLLCParam(
            name = "LLC",
            ways = 8,
            sets = 2048,
            banks = 4,
            fullAddressBits = 48,
            clientCaches = Seq(L2Param())
          )),
          L3NBanks = 1
        )
    })
)

case class WithNKBL1D(n: Int, ways: Int = 8, numMemChannels: Int = 1) extends Config((site, here, up) => {
  case XSTileKey =>
    val sets = n * 1024 / ways / 64
    up(XSTileKey).map(_.copy(
      dcacheParametersOpt = Some(DCacheParameters(
        nSets = sets,
        nWays = ways,
        tagECC = Some("secded"),
        dataECC = Some("secded"),
        replacer = Some("setplru"),
        nMissEntries = 16,
        nProbeEntries = 8,
        nReleaseEntries = 18,
        nMaxPrefetchEntry = 6,
        numMemChannels = numMemChannels,
        enableTagEcc = true,
        enableDataEcc = true,
        cacheCtrlAddressOpt = Some(AddressSet(0x38022000, 0x7f))
      ))
    ))
})

case class L2CacheConfig
(
  size: String,
  ways: Int = 8,
  inclusive: Boolean = true,
  banks: Int = 1,
  tp: Boolean = true,
  nl: Boolean = false,
  cdp: Boolean = true,
  enablePC: Boolean = false, // Enable PC field for L1Param
  enableFlush: Boolean = false
) extends Config((site, here, up) => {
  case XSTileKey =>
    require(inclusive, "L2 must be inclusive")
    val nKB = size.toUpperCase() match {
      case s"${k}KB" => k.trim().toInt
      case s"${m}MB" => (m.trim().toDouble * 1024).toInt
    }
    val upParams = up(XSTileKey)
    val l2sets = nKB * 1024 / banks / ways / 64
    upParams.map(p => p.copy(
      L2CacheParamsOpt = Some(L2Param(
        name = "L2",
        ways = ways,
        sets = l2sets,
        clientCaches = Seq(L1Param(
          "dcache",
          sets = 2 * p.dcacheParametersOpt.get.nSets / banks,
          ways = p.dcacheParametersOpt.get.nWays + 2,
          aliasBitsOpt = p.dcacheParametersOpt.get.aliasBitsOpt,
          vaddrBitsOpt = Some(p.GPAddrBitsSv48x4 - log2Up(p.dcacheParametersOpt.get.blockBytes)),
          pcBitOpt = if (enablePC) Some(p.GPAddrBitsSv48x4) else None, // Enable PC field if needed
          isKeywordBitsOpt = p.dcacheParametersOpt.get.isKeywordBitsOpt
        )),
        reqField = Seq(utility.ReqSourceField()),
        echoField = Seq(DirtyField()),
        tagECC = Some("secded"),
        dataECC = Some("secded"),
        enableTagECC = true,
        enableDataECC = true,
        dataCheck = Some("oddparity"),
        enablePoison = true,
        prefetch = Seq(BOPParameters()) ++
          (if (tp) Seq(TPParameters()) else Nil) ++
          (if (nl) Seq(NLParameters()) else Nil) ++
          (if (cdp) Seq(CDPParameters()) else Nil) ++
          (if (p.prefetcher.nonEmpty) Seq(PrefetchReceiverParams()) else Nil),
        enableL2Flush = enableFlush,
        enablePerf = !site(DebugOptionsKey).FPGAPlatform && site(DebugOptionsKey).EnablePerfDebug,
        enableRollingDB = site(DebugOptionsKey).EnableRollingDB,
        enableMonitor = site(DebugOptionsKey).AlwaysBasicDB,
        elaboratedTopDown = !site(DebugOptionsKey).FPGAPlatform,
        hasMbist = site(DFTOptionsKey).EnableMbist,
        hasSramCtl = site(DFTOptionsKey).EnableSramCtl,
      )),
      L2NBanks = banks
    ))
})

case class OpenLLCConfig(size: String, ways: Int = 8, banks: Int = 1) extends Config((site, here, up) => {
  case SoCParamsKey =>
    val sizeInBytes = CacheSizeParser.toBytes(size)
    val sets = sizeInBytes / banks / ways / 64
    val tiles = site(XSTileKey)
    val clientDirBytes = tiles.map { t =>
      t.L2NBanks * t.L2CacheParamsOpt.map(_.toCacheParams.capacity).getOrElse(0)
    }.sum
    up(SoCParamsKey).copy(
      L3NBanks = banks,
      OpenLLCParamsOpt = Some(OpenLLCParam(
        name = "LLC",
        ways = ways,
        sets = sets,
        banks = banks,
        fullAddressBits = 48,
        clientCaches = tiles.map { core =>
          val l2params = core.L2CacheParamsOpt.get
          l2params.copy(
            sets = 2 * clientDirBytes / core.L2NBanks / l2params.ways / 64,
            ways = l2params.ways + 2
          )
        },
        enablePerf = !site(DebugOptionsKey).FPGAPlatform && site(DebugOptionsKey).EnablePerfDebug,
        elaboratedTopDown = !site(DebugOptionsKey).FPGAPlatform
      ))
    )
})

case class LLCConfig(llc: String) extends Config((site, here, up) => {
  case SoCParamsKey =>
    val llcType = LLCType.withName(llc)
    val soc = up(SoCParamsKey).copy(LLC = llcType)
    if (llcType == LLCType.ZhuJiang) {
      soc.copy(EnableCHIAsyncBridge = None)
    } else {
      soc
    }
  case XSTileKey if LLCType.withName(llc) == LLCType.ZhuJiang =>
    up(XSTileKey).map { tile =>
      tile.copy(L2CacheParamsOpt = tile.L2CacheParamsOpt.map(_.copy(
        dataCheck = None,
        enablePoison = false,
        bufferableNC = false,
        endpointOrderNC = true
      )))
    }
})

case class ZhuJiangConfig(size: String, ways: Int = 16) extends Config((site, here, up) => {
  case SoCParamsKey =>
    val soc = up(SoCParamsKey)
    soc.copy(ZhuJiangParams = soc.ZhuJiangParams.copy(
      cacheSizeInB = CacheSizeParser.toBytes(size),
      cacheWays = ways
    ))
})

class WithL3DebugConfig extends Config(
  OpenLLCConfig("256KB") ++ L2CacheConfig("64KB")
)

class MinimalL3DebugConfig(n: Int = 1) extends Config(
  new WithL3DebugConfig ++ new MinimalConfig(n)
) with DeprecatedConfigWarning

class DefaultL3DebugConfig(n: Int = 1) extends Config(
  new WithL3DebugConfig ++ new DefaultConfig(n)
) with DeprecatedConfigWarning

class WithFuzzer extends Config((site, here, up) => {
  case DebugOptionsKey => up(DebugOptionsKey).copy(
    EnablePerfDebug = false,
  )
  case SoCParamsKey => up(SoCParamsKey).copy(
    OpenLLCParamsOpt = up(SoCParamsKey).OpenLLCParamsOpt.map(_.copy(
      enablePerf = false,
    )),
  )
  case XSTileKey => up(XSTileKey).zipWithIndex.map{ case (p, i) =>
    p.copy(
      L2CacheParamsOpt = Some(up(XSTileKey)(i).L2CacheParamsOpt.get.copy(
        enablePerf = false,
      )),
    )
  }
})

class FrontendDebugConfig(n: Int = 1) extends Config(
  (new DefaultConfig(n)).alter((site, here, up) => {
    case XSTileKey => up(XSTileKey).map{ p => p.copy(
      frontendParameters = p.frontendParameters.copy(
        bpuParameters = p.frontendParameters.bpuParameters.copy(
          EnableBpTrace = true,
          utageParameters = p.frontendParameters.bpuParameters.utageParameters.copy(
            EnableTraceAndDebug = true,
          ),
          mbtbParameters = p.frontendParameters.bpuParameters.mbtbParameters.copy(
            EnableMainbtbTrace = true,
          ),
          tageParameters = p.frontendParameters.bpuParameters.tageParameters.copy(
            EnableTageTrace = true,
          ),
          scParameters = p.frontendParameters.bpuParameters.scParameters.copy(
            EnableScTrace = true,
          ),
        ),
        icacheParameters = p.frontendParameters.icacheParameters.copy(
          EnableTrace = true,
        ),
      )
    )}
    case DebugOptionsKey => up(DebugOptionsKey).copy(
      EnableChiselDB = true,
      EnableConstantin = true,
    )
  })
)

class BackendV2Config(n: Int = 1) extends Config(
  new DefaultConfig(n).alter((site, here, up) => {
    case XSTileKey => up(XSTileKey).map { p =>
      p.copy(
        EnableBackendV2Config = true,
        EnableDispatchIQBalanceOpt = false,
        frontendParameters = p.frontendParameters.copy(
          ibufferParameters = p.frontendParameters.ibufferParameters.copy(
            NumReadBank = 6
          )
        ),
        DecodeWidth = 6,
        RenameWidth = 6,
        RabCommitWidth = 6,
        RobSize = 208,
        RabSize = 256,
        intPreg = IntPregParams(
          numEntries = 224,
          numBank    = 1,
          numRead    = None,
          numWrite   = None,
        ),
        fpPreg = FpPregParams(
          numEntries = 192,
          numBank    = 1,
          numRead    = None,
          numWrite   = None,
        ),
        vfPreg = VfPregParams(
          numEntries = 128,
          numBank    = 1,
          numRead    = None,
          numWrite   = None,
        ),
        v0Preg = V0PregParams(
          numEntries = 22,
          numBank    = 1,
          numRead    = None,
          numWrite   = None,
        ),
        vlPreg = VlPregParams(
          numEntries = 32,
          numBank    = 1,
          numRead    = None,
          numWrite   = None,
        ),
      )
    }
  })
) with DeprecatedConfigWarning

class CVMCompile extends Config((site, here, up) => {
  case CVMParamsKey => up(CVMParamsKey).copy(
    KeyIDBits = 5,
    HasMEMencryption = true,
    HasDelayNoencryption = false
  )
  case XSTileKey => up(XSTileKey).map(_.copy(
    HasBitmapCheck = true))
})

class CVMTestCompile extends Config((site, here, up) => {
  case CVMParamsKey => up(CVMParamsKey).copy(
    KeyIDBits = 5,
    HasMEMencryption = true,
    HasDelayNoencryption = true
  )
  case XSTileKey => up(XSTileKey).map(_.copy(
    HasBitmapCheck =true))
})

class MinimalAliasDebugConfig(n: Int = 1) extends Config(
  OpenLLCConfig("512KB")
    ++ L2CacheConfig("256KB", inclusive = true)
    ++ WithNKBL1D(128)
    ++ new MinimalConfig(n)
) with DeprecatedConfigWarning

class MediumConfig(n: Int = 1) extends DefaultConfig(n) with DeprecatedConfigWarning

class FuzzConfig(dummy: Int = 0) extends Config(
  new WithFuzzer
    ++ new DefaultConfig(1)
) with DeprecatedConfigWarning

class DefaultConfig(n: Int = 1) extends Config(
  OpenLLCConfig("32MB", ways = 16, banks = 4)
    ++ ZhuJiangConfig("32MB", ways = 16)
    ++ L2CacheConfig("2MB", inclusive = true, banks = 4, tp = false)
    ++ WithNKBL1D(64, ways = 4, numMemChannels = 2)
    ++ new BaseConfig(n)
)

// DefaultConfig with only SC's prediction-state trace enabled.
class ScStateTraceConfig(n: Int = 1) extends Config(
  new DefaultConfig(n).alter((site, here, up) => {
    case XSTileKey => up(XSTileKey).map { p => p.copy(
      frontendParameters = p.frontendParameters.copy(
        bpuParameters = p.frontendParameters.bpuParameters.copy(
          scParameters = p.frontendParameters.bpuParameters.scParameters.copy(EnableScTrace = true)
        )
      )
    )}
  })
)

// Isolated SC training-policy experiment; the normal/default configurations keep the native rule.
class ScUniformTrainingTraceConfig(n: Int = 1) extends Config(
  new ScStateTraceConfig(n).alter((site, here, up) => {
    case XSTileKey => up(XSTileKey).map { p => p.copy(
      frontendParameters = p.frontendParameters.copy(
        bpuParameters = p.frontendParameters.bpuParameters.copy(
          scParameters = p.frontendParameters.bpuParameters.scParameters.copy(UniformTrainingThreshold = true)
        )
      )
    )}
  })
)

// Isolated experiment: retain a full buffer's other dirty entries when one slot drains.
class ScUniformDrainReuseTraceConfig(n: Int = 1) extends Config(
  new ScUniformTrainingTraceConfig(n).alter((site, here, up) => {
    case XSTileKey => up(XSTileKey).map { p => p.copy(
      frontendParameters = p.frontendParameters.copy(
        bpuParameters = p.frontendParameters.bpuParameters.copy(
          scParameters = p.frontendParameters.bpuParameters.scParameters.copy(
            ReuseDrainedWriteBufferEntry = true, ForwardDrainedWriteBufferEntry = true
          )
        )
      )
    )}
  })
)

// Isolate SC write-buffer capacity while retaining the same training and drain rules.
class ScEightEntryTraceConfig(n: Int = 1) extends Config(
  new ScUniformDrainReuseTraceConfig(n).alter((site, here, up) => {
    case XSTileKey => up(XSTileKey).map { p => p.copy(
      frontendParameters = p.frontendParameters.copy(
        bpuParameters = p.frontendParameters.bpuParameters.copy(
          scParameters = p.frontendParameters.bpuParameters.scParameters.copy(WriteBufferSize = 8)
        )
      )
    )}
  })
)

// Isolate a more conservative SC selection gate while retaining native training and buffering.
class ScConservativeSelectionTraceConfig(n: Int = 1) extends Config(
  new ScStateTraceConfig(n).alter((site, here, up) => {
    case XSTileKey => up(XSTileKey).map { p => p.copy(
      frontendParameters = p.frontendParameters.copy(
        bpuParameters = p.frontendParameters.bpuParameters.copy(
          scParameters = p.frontendParameters.bpuParameters.scParameters.copy(SelectionThresholdScale = 2)
        )
      )
    )}
  })
)

// Keep the native SC update rule; skip reads whose branch lanes contribute no update.
class ScReadFilteredTraceConfig(n: Int = 1) extends Config(
  new ScStateTraceConfig(n).alter((site, here, up) => {
    case XSTileKey => up(XSTileKey).map { p => p.copy(
      frontendParameters = p.frontendParameters.copy(
        bpuParameters = p.frontendParameters.bpuParameters.copy(
          scParameters = p.frontendParameters.bpuParameters.scParameters.copy(FilterUnneededTrainingReads = true)
        )
      )
    )}
  })
)

// Isolate GEM5's no-conditional IMLI hold policy; retain native SC training and buffering.
class ScImliHoldTraceConfig(n: Int = 1) extends Config(
  new ScStateTraceConfig(n).alter((site, here, up) => {
    case XSTileKey => up(XSTileKey).map { p => p.copy(
      frontendParameters = p.frontendParameters.copy(
        bpuParameters = p.frontendParameters.bpuParameters.copy(
          commonHRParameters = p.frontendParameters.bpuParameters.commonHRParameters.copy(
            HoldImliWithoutConditional = true
          )
        )
      )
    )}
  })
)

// Isolate accepted-redirect training boundaries; keep native SC policies.
class ScTrainingBoundaryTraceConfig(n: Int = 1) extends Config(
  new ScStateTraceConfig(n).alter((site, here, up) => {
    case XSTileKey => up(XSTileKey).map { p => p.copy(
      frontendParameters = p.frontendParameters.copy(
        ftqParameters = p.frontendParameters.ftqParameters.copy(FilterRedirectedTraining = true)
      )
    )}
  })
)

// Isolate conditional-prefix recovery for both outcomes at backend redirects.
class ScRedirectHistoryTraceConfig(n: Int = 1) extends Config(
  new ScStateTraceConfig(n).alter((site, here, up) => {
    case XSTileKey => up(XSTileKey).map { p => p.copy(
      frontendParameters = p.frontendParameters.copy(
        bpuParameters = p.frontendParameters.bpuParameters.copy(
          commonHRParameters = p.frontendParameters.bpuParameters.commonHRParameters.copy(
            RecoverRedirectConditionalPrefix = true
          )
        )
      )
    )}
  })
)


// One selection-policy change relative to the frozen accepted-boundary/load-PC control.
class ScMidWeakSelectionTraceConfig(n: Int = 1) extends Config(
  new ScTrainingBoundaryTraceConfig(n).alter((site, here, up) => {
    case XSTileKey => up(XSTileKey).map { p => p.copy(
      frontendParameters = p.frontendParameters.copy(
        bpuParameters = p.frontendParameters.bpuParameters.copy(
          scParameters = p.frontendParameters.bpuParameters.scParameters.copy(
            SelectionThresholdScale = 2, SelectionScaleOnlyMidWeak = true
          )
        )
      )
    )}
  })
)

class NoRobCompressionConfig(n: Int = 1) extends Config(
  new DefaultConfig(n).alter((site, here, up) => {
    case XSTileKey => up(XSTileKey).map(_.copy(EnableRobCompression = false))
  })
)

class CVMConfig(n: Int = 1) extends Config(
  new CVMCompile
    ++ new DefaultConfig(n)
) with DeprecatedConfigWarning

class CVMTestConfig(n: Int = 1) extends Config(
  new CVMTestCompile
    ++ new DefaultConfig(n)
) with DeprecatedConfigWarning

class XSNoCTopConfig(n: Int = 1) extends Config(
  (new DefaultConfig(n)).alter((site, here, up) => {
    case SoCParamsKey => up(SoCParamsKey).copy(UseXSNoCTop = true)
  })
)

class XSNoCTopMinimalConfig(n: Int = 1) extends Config(
  (new MinimalConfig(n)).alter((site, here, up) => {
    case SoCParamsKey => up(SoCParamsKey).copy(UseXSNoCTop = true)
  })
)

class XSNoCDiffTopConfig(n: Int = 1) extends Config(
  (new XSNoCTopConfig(n)).alter((site, here, up) => {
    case SoCParamsKey => up(SoCParamsKey).copy(UseXSNoCDiffTop = true)
  })
)

class XSNoCDiffTopMinimalConfig(n: Int = 1) extends Config(
  (new XSNoCTopConfig(n)).alter((site, here, up) => {
    case SoCParamsKey => up(SoCParamsKey).copy(UseXSNoCDiffTop = true)
  })
)

class FpgaDefaultConfig(n: Int = 1) extends Config(
  (OpenLLCConfig("3MB", banks = 1, ways = 6)
    ++ L2CacheConfig("1MB", inclusive = true, banks = 4)
    ++ WithNKBL1D(64, ways = 4)
    ++ new BaseConfig(n)).alter((site, here, up) => {
    case DebugOptionsKey => up(DebugOptionsKey).copy(
      AlwaysBasicDiff = false,
      AlwaysBasicDB = false
    )
  })
) with DeprecatedConfigWarning

class FpgaDiffDefaultConfig(n: Int = 1) extends Config(
  (OpenLLCConfig("3MB", banks = 1, ways = 6)
    ++ L2CacheConfig("1MB", inclusive = true, banks = 4, tp = false)
    ++ WithNKBL1D(64, ways = 4)
    ++ new BaseConfig(n)).alter((site, here, up) => {
    case DebugOptionsKey => up(DebugOptionsKey).copy(
      AlwaysBasicDiff = true,
      AlwaysBasicDB = false
    )
    case SoCParamsKey => up(SoCParamsKey).copy(
      UseXSTileDiffTop = true
    )
  })
) with DeprecatedConfigWarning

class FpgaDiffMinimalConfig(n: Int = 1) extends Config(
  (new MinimalConfig(n)).alter((site, here, up) => {
    case DebugOptionsKey => up(DebugOptionsKey).copy(
      AlwaysBasicDiff = true,
      AlwaysBasicDB = false
    )
    case SoCParamsKey => up(SoCParamsKey).copy(
      UseXSTileDiffTop = true
    )
  })
) with DeprecatedConfigWarning

trait DeprecatedConfigWarning {
  val className = this.getClass().getSimpleName()
  val parentClassName = this.getClass().getSuperclass().getSimpleName()
  Console.println(
    Console.WHITE ++ Console.BOLD ++ Console.MAGENTA_B ++ Console.BLINK ++
    s"[Warning] $className is deprecated. Use $parentClassName instead." ++
    Console.RESET
  )
  Thread.sleep(10000)
}
