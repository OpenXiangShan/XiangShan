// Copyright (c) 2024 Beijing Institute of Open Source Chip (BOSC)
// Copyright (c) 2020-2024 Institute of Computing Technology, Chinese Academy of Sciences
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

package xiangshan.frontend.icache

import chisel3._
import chisel3.util._
import freechips.rocketchip.tilelink.TLBundleA
import freechips.rocketchip.tilelink.TLEdgeOut
import org.chipsalliance.cde.config.Parameters
import utils.EnumUInt
import xiangshan.backend.fu.PMPReqBundle
import xiangshan.backend.fu.PMPRespBundle
import xiangshan.cache.mmu.Pbmt
import xiangshan.frontend.ExceptionType
import xiangshan.frontend.GuardedPc
import xiangshan.frontend.Pc
import xiangshan.frontend.PrunedAddr
import xiangshan.frontend.TopdownBundle
import xiangshan.frontend.ftq.FtqPtr

/* ***
 * Naming:
 * - I/O:
 *   - ICache inner use only: xxxBundle
 *   - Other modules use: ICacheXxxBundle, consider move to Bundles.scala
 * - Sram/register: xxxEntry
 *
 * Try avoiding directed Bundle, unless it's req-resp pair
 * *** */

// meta
class ICacheMetadata(implicit p: Parameters) extends ICacheBundle {
  val phyTag: UInt = UInt(tagBits.W)
  // each 2 bytes of data may be a Rvc instruction (i.e. data(1,0) === "b11".U)
  val maybeRvcMap: Option[UInt] = if (HasCExtension) Option(UInt(MaxInstNumPerBlock.W)) else None
}

object ICacheMetadata {
  def apply(phyTag: UInt, maybeRvcMap: UInt)(implicit p: Parameters): ICacheMetadata = {
    val meta = Wire(new ICacheMetadata)
    meta.phyTag := phyTag
    meta.maybeRvcMap.foreach(_ := maybeRvcMap)
    meta
  }
}

class ICacheMetaEntry(implicit p: Parameters) extends ICacheBundle {
  val meta: ICacheMetadata = new ICacheMetadata
  val code: UInt           = UInt(MetaEccBits.W)
}

class ICacheDataEntry(implicit p: Parameters) extends ICacheBundle {
  val data:    UInt = UInt(ICacheDataBits.W)
  val code:    UInt = UInt(DataEccBits.W)
  val padding: UInt = UInt(DataPaddingBits.W)
}

class MetaInfo(implicit p: Parameters) extends ICacheBundle {
  val waymask:     UInt = UInt(nWays.W)
  val maybeRvcMap: UInt = UInt(MaxInstNumPerBlock.W)
  val metaCodes:   UInt = UInt(MetaEccBits.W)
}

// Info describing how to align the raw per-line maybeRvcMap into the fetch coordinate.
// Naming convention:
//   maybeRvcMap        : raw per-cache-line map, bit i = 2-byte slot i of the line.
//   alignedMaybeRvcMap : map aligned to the fetch coordinate, bit 0 = the first fetched
//                        instruction slot of req0 (what the IFU consumes).
// "Shift" is reserved for the alignment operation/parameters (shiftNum,
// shouldShiftRight, shiftMaybeRvc); "Aligned" marks the resulting maps.
class MaybeRvcAlignInfo(implicit p: Parameters) extends ICacheBundle {
  // shift parameters of the alignment operation
  val shiftNum:         Vec[UInt] = Vec(MaxFetchLineNum, UInt(log2Ceil(MaxInstNumPerBlock).W))
  val shouldShiftRight: Bool      = Bool()
  // instruction ranges in the fetch coordinate
  val firstBlockRange: UInt = UInt(MaxInstNumPerBlock.W)
  val totalBlockRange: UInt = UInt(MaxInstNumPerBlock.W)
  // raw SRAM per-line maps, pre-aligned into the fetch coordinate (done in s0)
  val sramAlignedMaybeRvcMap: Vec[Vec[UInt]] = Vec(MaxFetchReqNum, Vec(PortNumber, UInt(MaxInstNumPerBlock.W)))
  // masks in the fetch coordinate, used to gate the aligned maps per cache line
  val alignedMaybeRvcMaskVec: Vec[Vec[UInt]] = Vec(MaxFetchReqNum, Vec(PortNumber, UInt(MaxInstNumPerBlock.W)))
  val takenCfiOffset:         Vec[UInt]      = Vec(MaxFetchReqNum, UInt(CfiPositionWidth.W))

  // shift-left flag of each maybeRvcMap, used by shiftConfig
  // each maybeRvcMap should: (extraShiftNum, shiftLeft)
  def shiftConfig: Seq[(Int, Bool)] = Seq(
    (0, false.B),
    (1, true.B),
    (0, !this.shouldShiftRight),
    (2, true.B)
  )
}

/* ***** Array write ***** */
// ICacheMissUnit <-> ICacheMetaArray
class MetaWriteBundle(implicit p: Parameters) extends ICacheBundle {
  class MetaWriteReqBundle(implicit p: Parameters) extends ICacheBundle with ICacheEccHelper {
    val entry:   ICacheMetaEntry = new ICacheMetaEntry
    val vSetIdx: UInt            = UInt(idxBits.W)
    val waymask: UInt            = UInt(nWays.W)

    def generate(
        phyTag:      UInt,
        maybeRvcMap: UInt,
        vSetIdx:     UInt,
        waymask:     UInt,
        poison:      Bool
    ): Unit = {
      this.entry.meta := ICacheMetadata(phyTag, maybeRvcMap)
      this.entry.code := encodeMetaEccByPort(this.entry.meta, poison)
      this.vSetIdx    := vSetIdx
      this.waymask    := waymask
    }
  }
  val req: DecoupledIO[MetaWriteReqBundle] = DecoupledIO(new MetaWriteReqBundle)
}

// ICacheMissUnit <-> ICacheDataArray
class DataWriteBundle(implicit p: Parameters) extends ICacheBundle {
  class DataWriteReqBundle(implicit p: Parameters) extends ICacheBundle with ICacheEccHelper {
    val entries: Vec[ICacheDataEntry] = Vec(DataBanks, new ICacheDataEntry)
    val vSetIdx: UInt                 = UInt(idxBits.W)
    val waymask: UInt                 = UInt(nWays.W)

    def generate(data: UInt, vSetIdx: UInt, waymask: UInt, poison: Bool): Unit = {
      (this.entries zip data.asTypeOf(Vec(DataBanks, UInt(ICacheDataBits.W)))).foreach { case (e, d) =>
        e.data    := d
        e.code    := encodeDataEccByBank(d, poison)
        e.padding := 0.U // for better SRAM area
      }
      this.vSetIdx := vSetIdx
      this.waymask := waymask
    }
  }
  val req: DecoupledIO[DataWriteReqBundle] = DecoupledIO(new DataWriteReqBundle)
}

/* ***** Array flush ***** */
// ICacheMainPipe <-> ICacheMetaArray
class MetaFlushBundle(implicit p: Parameters) extends ICacheBundle {
  class MetaFlushReqBundle(implicit p: Parameters) extends ICacheBundle {
    val vSetIdx: UInt = UInt(idxBits.W)
    val waymask: UInt = UInt(nWays.W)
  }
  val req: Vec[Valid[MetaFlushReqBundle]] = Vec(PortNumber, ValidIO(new MetaFlushReqBundle))
}

/* ***** Array read ***** */
class ArrayReadReqBundle(implicit p: Parameters) extends ICacheBundle {
  val vSetIdx:      Vec[UInt] = Vec(PortNumber, UInt(idxBits.W))
  val isDoubleLine: Bool      = Bool()
}

// ICachePrefetchPipe / ICacheCtrlUnit <-> ICacheMetaArray
class MetaReadBundle(implicit p: Parameters) extends ICacheBundle {
  class MetaReadReqBundle(implicit p: Parameters) extends ArrayReadReqBundle
  class MetaReadRespBundle(implicit p: Parameters) extends ICacheBundle {
    val entries: Vec[Vec[Valid[ICacheMetaEntry]]] = Vec(PortNumber, Vec(nWays, Valid(new ICacheMetaEntry)))
  }
  val req:  DecoupledIO[MetaReadReqBundle] = DecoupledIO(new MetaReadReqBundle)
  val resp: MetaReadRespBundle             = Input(new MetaReadRespBundle)
}

// ICacheMainPipe -> ICacheDataArray
class DataReadBundle(implicit p: Parameters) extends ICacheBundle {
  class DataReadReqBundle(implicit p: Parameters) extends ICacheBundle {
    val bankSel: Vec[UInt] = Vec(PortNumber, UInt(DataBanks.W))
    val waymask: Vec[UInt] = Vec(PortNumber, UInt(nWays.W))
    val vSetIdx: Vec[UInt] = Vec(PortNumber, UInt(idxBits.W))
  }
  class DataReadRespBundle(implicit p: Parameters) extends ICacheBundle {
    val datas: Vec[UInt] = Vec(DataBanks, UInt(ICacheDataBits.W))
    val codes: Vec[UInt] = Vec(DataBanks, UInt(DataEccBits.W))
  }

  val req:  DecoupledIO[Vec[Valid[DataReadReqBundle]]] = DecoupledIO(Vec(MaxFetchReqNum, Valid(new DataReadReqBundle)))
  val resp: Vec[DataReadRespBundle]                    = Input(Vec(MaxFetchReqNum, new DataReadRespBundle))
}

/* ***** Replacer ***** */
// ICacheMainPipe <-> ICacheReplacer
class ReplacerTouchBundle(implicit p: Parameters) extends ICacheBundle {
  class Req extends Bundle {
    val vSetIdx: UInt = UInt(idxBits.W)
    val way:     UInt = UInt(wayBits.W)
  }
  val req: Vec[Vec[Valid[Req]]] = Vec(MaxFetchReqNum, Vec(PortNumber, Valid(new Req)))
}

// ICacheMissUnit <-> ICacheReplacer
class ReplacerVictimBundle(implicit p: Parameters) extends ICacheBundle {
  class ReplacerVictimReqBundle(implicit p: Parameters) extends ICacheBundle {
    val vSetIdx: UInt = UInt(idxBits.W)
  }
  class ReplacerVictimRespBundle(implicit p: Parameters) extends ICacheBundle {
    val way: UInt = UInt(wayBits.W)
  }
  val req:  Valid[ReplacerVictimReqBundle] = ValidIO(new ReplacerVictimReqBundle)
  val resp: ReplacerVictimRespBundle       = Input(new ReplacerVictimRespBundle)
}

/* ***** MainPipe ***** */
// ICache(MainPipe) -> IFU
class ICacheRespBundle(implicit p: Parameters) extends ICacheBundle {
  val startVAddr:         Pc            = Pc()
  val data:               UInt          = UInt(blockBits.W)
  val maybeRvcMap:        UInt          = UInt(MaxInstNumPerBlock.W)
  val pAddr:              PrunedAddr    = PrunedAddr(PAddrBits)
  val exception:          ExceptionType = new ExceptionType
  val pmpMmio:            Bool          = Bool()
  val itlbPbmt:           UInt          = UInt(Pbmt.width.W)
  val isBackendException: Bool          = Bool()
  val perf_isCrossLine:   Bool          = Bool()
  /* NOTE: GPAddrBits(=50bit) is not enough for gpAddr here, refer to PR#3795
   * Sv48*4 only allows 50bit gpAddr, when software violates this requirement
   * it needs to fill the mtval2 register with the full XLEN(=64bit) gpAddr,
   * PAddrBitsMax(=56bit currently) is required for the frontend datapath due to the itlb ppn length limitation
   * (cases 56<x<=64 are handled by the backend datapath)
   */
  val gpAddr:            PrunedAddr = PrunedAddr(PAddrBitsMax)
  val isForVSnonLeafPTE: Bool       = Bool()
}

class ICacheMeta(implicit p: Parameters) extends ICacheBundle {
  val exception:          ExceptionType = new ExceptionType
  val pmpMmio:            Bool          = Bool()
  val hasSatpFlush:       Bool          = Bool()
  val isBackendException: Bool          = Bool()
  val isForVSnonLeafPTE:  Bool          = Bool()
  val itlbPbmt:           UInt          = UInt(Pbmt.width.W)
  val pAddr:              PrunedAddr    = PrunedAddr(PAddrBits)
  val gpAddr:             PrunedAddr    = PrunedAddr(PAddrBitsMax)

  def isUncache: Bool = pmpMmio || Pbmt.isUncache(itlbPbmt)
}

class FetchBlockInfo(implicit p: Parameters) extends ICacheBundle {
  val valid:            Bool               = Bool()
  val startVAddr:       GuardedPc          = GuardedPc()
  val ftqIdx:           FtqPtr             = new FtqPtr
  val takenCfiOffset:   Valid[UInt]        = Valid(UInt(CfiPositionWidth.W))
  val size:             UInt               = UInt(log2Ceil(FetchBlockInstNum + 1).W)
  val data:             UInt               = UInt(blockBits.W)
  val icacheMeta:       ICacheMeta         = new ICacheMeta
  val lineException:    Vec[ExceptionType] = Vec(PortNumber, new ExceptionType)
  val perf_isCrossLine: Bool               = Bool()

  def endIndex: UInt =
    startVAddr(log2Ceil(MaxInstNumPerBlock), instOffsetBits) + takenCfiOffset.bits
}

class MainPipeToIfuReq(implicit p: Parameters) extends ICacheBundle {
  val firstRange: UInt = UInt(FetchBlockInstNum.W)
  val totalRange: UInt = UInt(FetchBlockInstNum.W)
  // aligned to the fetch coordinate (bit 0 = the first fetched instruction slot)
  val maybeRvcMap: UInt                = UInt(MaxInstNumPerBlock.W)
  val info:        Vec[FetchBlockInfo] = Vec(FetchPorts, new FetchBlockInfo)
}

class MainPipeToIfuIO(implicit p: Parameters) extends ICacheBundle {
  val req:     DecoupledIO[MainPipeToIfuReq] = DecoupledIO(new MainPipeToIfuReq)
  val topdown: TopdownBundle                 = new TopdownBundle
  // for timing fix, sent 1 cycle after req is fired
  val corrupt: Vec[Vec[Bool]] = Vec(FetchPorts, Vec(PortNumber, Bool()))
}

class WayLookupToMainPipeBundle(implicit p: Parameters) extends ICacheBundle {
  val wayLookupInfo: Vec[Valid[WayLookupBundle]] = Vec(FetchPorts, Valid(new WayLookupBundle))
}

class MainPipeToWayLookupBundle(implicit p: Parameters) extends ICacheBundle {
  val realTwoFetchValid: Bool = Bool()
}

/* ***** PrefetchPipe ***** */
class PrefetchSource extends Bundle {
  val value: UInt = PrefetchSource.Value()

  def isFdip: Bool = value === PrefetchSource.Value.Fdip
  def isSw:   Bool = value === PrefetchSource.Value.Sw

  def inStream: Bool = isFdip // in instruction stream, i.e. should be sent to mainPipe\ifu\backend

  def getValidSeq: Seq[(String, Bool)] = PrefetchSource.Value.getValidSeq(value)
}

object PrefetchSource {
  object Value extends EnumUInt(2) {
    def Fdip: UInt = 0.U(width.W) // Fetch-directed instruction prefetch
    def Sw:   UInt = 1.U(width.W) // Zicbop prefetch.i
  }

  def apply(that: UInt): PrefetchSource = {
    val source = Wire(new PrefetchSource)
    source.value := that
    source
  }

  def Fdip: PrefetchSource = apply(Value.Fdip)
  def Sw:   PrefetchSource = apply(Value.Sw)
}

class PrefetchReqBundle(implicit p: Parameters) extends ICacheBundle {
  val startVAddr:       GuardedPc      = GuardedPc()
  val nextLineVAddr:    GuardedPc      = GuardedPc()
  val vSetIdx:          Vec[UInt]      = Vec(PortNumber, UInt(idxBits.W))
  val isCrossLine:      Bool           = Bool()
  val ftqIdx:           FtqPtr         = new FtqPtr
  val backendException: ExceptionType  = new ExceptionType
  val source:           PrefetchSource = new PrefetchSource
}

/* ***** ICacheWayLookup ***** */
/* WayLookupEntry is for internal storage, while WayLookupBundle is for interface
 * Notes:
 *   1. There must be a flush (caused by exception) after itlbException.hasException,
 *      so, we need only the first exception and the corresponding gpAddr / related info.
 *      To save area, we separate those signals from WayLookupEntry and store only once.
 */
class WayLookupEntry(implicit p: Parameters) extends ICacheBundle {
  val vSetIdx:     Vec[UInt] = Vec(PortNumber, UInt(idxBits.W))
  val waymask:     Vec[UInt] = Vec(PortNumber, UInt(nWays.W))
  val maybeRvcMap: Vec[UInt] = Vec(PortNumber, UInt(MaxInstNumPerBlock.W))
  val metaCodes:   Vec[UInt] = Vec(PortNumber, UInt(MetaEccBits.W))
  val pTag:        UInt      = UInt(tagBits.W)
  val isMmio:      Bool      = Bool()
  val itlbPbmt:    UInt      = UInt(Pbmt.width.W)

  val debug_ftqIdx:     Option[FtqPtr] = Option.when(!env.FPGAPlatform)(new FtqPtr)
  val debug_startVAddr: Option[Pc]     = Option.when(!env.FPGAPlatform)(Pc())

  def getMetaInfo(i: Int): MetaInfo = {
    val info = Wire(new MetaInfo)
    info.waymask     := waymask(i)
    info.maybeRvcMap := maybeRvcMap(i)
    info.metaCodes   := metaCodes(i)
    info
  }

  def updateMetaInfo(i: Int, info: MetaInfo): Unit = {
    waymask(i)     := info.waymask
    maybeRvcMap(i) := info.maybeRvcMap
    metaCodes(i)   := info.metaCodes
  }
}

class WayLookupExceptionEntry(implicit p: Parameters) extends ICacheBundle {
  val itlbException:     ExceptionType = new ExceptionType
  val gpAddr:            PrunedAddr    = PrunedAddr(PAddrBitsMax)
  val isForVSnonLeafPTE: Bool          = Bool()
}

class WayLookupBundle(implicit p: Parameters) extends ICacheBundle {
  val entry:          WayLookupEntry          = new WayLookupEntry
  val exceptionEntry: WayLookupExceptionEntry = new WayLookupExceptionEntry

  // for compatibility
  def vSetIdx:           Vec[UInt]     = entry.vSetIdx
  def waymask:           Vec[UInt]     = entry.waymask
  def maybeRvcMap:       Vec[UInt]     = entry.maybeRvcMap
  def metaCodes:         Vec[UInt]     = entry.metaCodes
  def pTag:              UInt          = entry.pTag
  def isMmio:            Bool          = entry.isMmio
  def itlbPbmt:          UInt          = entry.itlbPbmt
  def itlbException:     ExceptionType = exceptionEntry.itlbException
  def gpAddr:            PrunedAddr    = exceptionEntry.gpAddr
  def isForVSnonLeafPTE: Bool          = exceptionEntry.isForVSnonLeafPTE
}

// one fetch block to be written into ICacheWayLookup
class WayLookupWriteBlock(implicit p: Parameters) extends ICacheBundle {
  val entry:  WayLookupEntry = new WayLookupEntry
  val ftqIdx: FtqPtr         = new FtqPtr
}

// one enqueue request of ICachePrefetchPipe: up to FetchPorts fetch blocks, but only one exception entry,
// as the fetch blocks have the same exception and only the first one is stored
class WayLookupWriteBundle(implicit p: Parameters) extends ICacheBundle {
  val exceptionEntry: WayLookupExceptionEntry         = new WayLookupExceptionEntry
  val blocks:         Vec[Valid[WayLookupWriteBlock]] = Vec(FetchPorts, Valid(new WayLookupWriteBlock))
}

/* ***** Miss ***** */
// ICacheMainPipe / ICachePrefetchPipe -> MissUnit
class MissReqBundle(implicit p: Parameters) extends ICacheBundle {
  val blkPAddr: UInt = UInt((PAddrBits - blockOffBits).W)
  val vSetIdx:  UInt = UInt(idxBits.W)
}
// MissUnit -> ICacheMainPipe / ICachePrefetchPipe / ICacheWayLookup
class MissRespBundle(implicit p: Parameters) extends ICacheBundle {
  val blkPAddr:    UInt = UInt((PAddrBits - blockOffBits).W)
  val vSetIdx:     UInt = UInt(idxBits.W)
  val waymask:     UInt = UInt(nWays.W)
  val data:        UInt = UInt(blockBits.W)
  val maybeRvcMap: UInt = UInt(MaxInstNumPerBlock.W)
  val corrupt:     Bool = Bool()
  val denied:      Bool = Bool()
}

/* ***** Mshr ***** */
// ICacheMissUnit <-> Mshr
class MshrLookupBundle(implicit p: Parameters) extends ICacheBundle {
  class MshrLookupReqBundle(implicit p: Parameters) extends MissReqBundle
  class MshrLookupRespBundle(implicit p: Parameters) extends ICacheBundle {
    val hit: Bool = Bool()
  }
  val req:  Valid[MshrLookupReqBundle] = ValidIO(new MshrLookupReqBundle)
  val resp: MshrLookupRespBundle       = Input(new MshrLookupRespBundle)
}

// Mshr -> ICacheMissUnit
class MshrInfoBundle(implicit p: Parameters) extends ICacheBundle {
  val blkPAddr: UInt = UInt((PAddrBits - blockOffBits).W)
  val vSetIdx:  UInt = UInt(idxBits.W)
  val way:      UInt = UInt(wayBits.W)
}

// Mshr -> tilelink bus
class MshrAcquireBundle(edge: TLEdgeOut)(implicit p: Parameters) extends ICacheBundle {
  val acquire: TLBundleA = new TLBundleA(edge.bundle)
  val vSetIdx: UInt      = UInt(idxBits.W)
}

/* ***** Pmp ***** */
// ICacheMainPipe / ICachePrefetchPipe <-> Pmp
class PmpCheckBundle(implicit p: Parameters) extends ICacheBundle {
  val req:  Valid[PMPReqBundle] = ValidIO(new PMPReqBundle)
  val resp: PMPRespBundle       = Input(new PMPRespBundle)
}

/* ***** Perf ***** */
// to Ifu
class ICachePerfInfo(implicit p: Parameters) extends ICacheBundle {
  val hits:         Vec[Bool]     = Vec(PortNumber, Bool())
  val isDoubleLine: Bool          = Bool()
  val exception:    ExceptionType = new ExceptionType

  // single line request, port 0 is hit/miss
  def hit0NoReq1:  Bool = hits(0) && !isDoubleLine
  def miss0NoReq1: Bool = !hits(0) && !isDoubleLine
  // double line request, port 0/1 is hit/miss
  def hit0Hit1:   Bool = hits(0) && hits(1) && isDoubleLine
  def hit0Miss1:  Bool = hits(0) && !hits(1) && isDoubleLine
  def miss0Hit1:  Bool = !hits(0) && hits(1) && isDoubleLine
  def miss0Miss1: Bool = !hits(0) && !hits(1) && isDoubleLine
  // has exception
  def except: Bool = exception.hasException

  def hit0: Bool = hits(0)
  def hit1: Bool = hits(1) && isDoubleLine

  def hit: Bool = hits(0) && (!isDoubleLine || hits(1))
}

// inner MainPipe -> top
class MainPipePerfInfo(implicit p: Parameters) extends ICacheBundle {
  val rawHits:     Vec[Bool] = Vec(PortNumber, Bool())
  val pendingMiss: Bool      = Bool() // currently handling a miss
}

// inner PrefetchPipe -> top
class PrefetchPipePerfInfo(implicit p: Parameters) extends ICacheBundle {
  val bpuFlush:        Bool = Bool()
  val pendingItlbMiss: Bool = Bool()
  val pendingUpdate:   Bool = Bool()
}

// inner WayLookup -> top
class WayLookupPerfInfo(implicit p: Parameters) extends ICacheBundle {
  val empty:         Bool = Bool()
  val pendingUpdate: Bool = Bool()
}

class ICacheToFtqIO(implicit p: Parameters) extends ICacheBundle {
  val fromMainPipe: MainPipeToFtqBundle = Output(new MainPipeToFtqBundle)
}

object TwoFetchFailReason extends EnumUInt(4) {
  def NoMeta:           UInt = 0.U(width.W)
  def DataConflict:     UInt = 1.U(width.W)
  def HasMmio:          UInt = 2.U(width.W)
  def HasItlbException: UInt = 3.U(width.W)

  def apply(noMeta: Bool, dataConflict: Bool, hasMmio: Bool, hasItlbException: Bool): UInt =
    PriorityEncoder(Seq(noMeta, dataConflict, hasMmio, hasItlbException))
}

class MainPipeToFtqBundle(implicit p: Parameters) extends ICacheBundle {
  val realTwoFetchValid: Bool = Bool()

  val perf_twoFetchFailReason: UInt = TwoFetchFailReason()
}
