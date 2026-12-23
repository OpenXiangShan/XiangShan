/***************************************************************************************
* Copyright (c) 2024 Beijing Institute of Open Source Chip (BOSC)
* Copyright (c) 2020-2024 Institute of Computing Technology, Chinese Academy of Sciences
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

package xiangshan.cache.mmu

import chisel3._
import chisel3.util._
import utility._
import xiangshan._
import xiangshan.cache.MemoryOpConstants


case class TLBParameters
(
  name: String = "none",
  fetchi: Boolean = false, // TODO: remove it
  fenceDelay: Int = 2,
  useDmode: Boolean = true,
  NSets: Int = 1,
  NWays: Int = 2,
  Replacer: Option[String] = Some("plru"),
  Associative: String = "fa", // must be fa
  outReplace: Boolean = false,
  lgMaxSize: Int = 3
)

case class L2TLBParameters
(
  name: String = "l2tlb",
  // l3
  l3Size: Int = 16,
  l3Associative: String = "fa",
  l3Replacer: Option[String] = Some("plru"),
  // l2
  l2Size: Int = 16,
  l2Associative: String = "fa",
  l2Replacer: Option[String] = Some("plru"),
  // l1
  l1nSets: Int = 4,
  l1nWays: Int = 2,
  l1ReservedBits: Int = 2,
  l1Replacer: Option[String] = Some("setplru"),
  // l0
  l0nSets: Int = 64,
  l0nWays: Int = 4,
  l0ReservedBits: Int = 4,
  l0Replacer: Option[String] = Some("setplru"),
  // bc (bitmapcache)
  bcnSets: Int = 32,
  bcnWays: Int = 4,
  bcReservedBits: Int = 1,
  bcReplacer: Option[String] = Some("setplru"),
  // sp
  spSize: Int = 16,
  spReplacer: Option[String] = Some("plru"),
  // hash asid width
  hashAsidWidth: Int = 3,
  // hash vpn width
  hashVpnWidth: Int = 6,
  // filter
  ifilterSize: Int = 8,
  dfilterSize: Int = 32,
  // miss queue, add more entries than 'must require'
  // 0 for easier bug trigger, please set as big as u can, 8 maybe
  missqueueExtendSize: Int = 0,
  // llptw
  llptwsize: Int = 6,
  // number of L1TLB ports
  ptwWidth: Int = 2,
  // way size
  blockBytes: Int = 64,
  // prefetch
  enablePrefetch: Boolean = true,
  // ecc
  ecc: Option[String] = Some("secded"),
  // enable ecc
  enablePTWECC: Boolean = false
)

trait MPTCacheParam extends HasTlbConst {
  val perms16Len = 48 // length of the perms
  val mptSourceWidth = log2Ceil(mptClientIdBase + PtwWidth) // id len of the source
  val mptLevelLenOH = 4 // level number 4 length in OH
  val mptLevelLenUInt = 2 // level number 4 length in int
  val mptOff = 16 // mpt offset of PA
  val smmpt43PAddrBits = 43
  val smmpt52PAddrBits = 52
  // l3 8T
  val l3Size  = 1
  val mptL3TagLen = 5
  val l3Associative = "fa"
  val l3Replacer = "plru"
  // l2 4G
  val mptL2TagLen = mptL3TagLen + 9
  val l2Size = 1
  val l2Associative = "fa"
  val l2Replacer = "plru"
  // l1 32M
  val l1Size = 4
  val mptL1TagLen = mptL3TagLen + 9 * 2
  val l1Associative = "fa"
  val l1Replacer = "plru"
  // l0 64k
  val l0nSets = 32 // 5bits
  val l0nWays = 4
  val mptL0TagLen = mptL3TagLen + 9 * 3 - log2Up(l0nSets) // 32-5=27
  val l0Replacer = "setplru"
  // sp
  val spSize = 8
  val mptspTagLen = mptL3TagLen + 9 * 2
  val spAssociative = "fa"
  val spReplacer = "plru"


  // get set num from pa def; just some wires, 0 delay

  def geL0Set(ppn: UInt): UInt = {
    require(log2Up(l0nWays) == log2Down(l0nWays), "ways must be scala.math.power of 2")
    ppn(ppnLen - 1 - mptL0TagLen, ppnLen - mptL0TagLen - log2Up(l0nSets)) // (36-1-27,36-27-5)(8,4)
  }

  def switch0(switch: Bool, data: UInt, len: Int) = (Fill(len, switch) & data)
}
trait HasTlbConst extends HasXSParameter {
  val PtwWidth = l2tlbParams.ptwWidth
  // MPT source IDs: 
  //   [0, llptwsize) for LLPTW,
  //   llptwsize for PTW, llptwsize + 1 for HPTW,
  //   [mptClientIdBase, mptClientIdBase + PtwWidth) for TLB clients.
  val mptClientIdBase = l2tlbParams.llptwsize + 2

  val Level = if (EnableSv48) 3 else 2

  val mptLevelLEN = 4 // HasMptCheck param
  val offLen  = 12
  val ppnLen  = PAddrBits - offLen
  val vpnnLen = 9
  val extendVpnnBits = if (HasHExtension) 2 else 0
  val vpnLen  = VAddrBits - offLen // when opening H extention, vpnlen broaden two bits
  /*
    Sv39 page table entry
    +--+------+--------+----------------------+-----+--------+
    |63|62  61|60    54|53                  10|9   8|7      0|
    +--+------+--------+----------------------+-----+--------+
    |N | PBMT |Reserved|        PPNs          | RSW |  FALG  |
    +--+------+--------+----------------------+-----+--------+
  */
  val pteFlagLen = 8
  val pteRswLen = 2
  val ptePPNLen = 44
  val ptePaddrLen = 56
  val pteResLen = 7
  val ptePbmtLen = 2
  val pteNLen = 1
  val pteNapotBits = 4
  val ppnHignLen = ptePPNLen - ppnLen
  val gvpnLen = GPAddrBits - offLen

  val tlbcontiguous = 8
  val sectortlbwidth = log2Up(tlbcontiguous)
  val sectorppnLen = ppnLen - sectortlbwidth
  val sectorgvpnLen = gvpnLen - sectortlbwidth
  val sectorvpnLen = vpnLen - sectortlbwidth
  val sectorptePPNLen = ptePPNLen - sectortlbwidth

  val loadfiltersize = 16 // 4*3(LduCnt:2 + HyuCnt:1) + 4(prefetch:1)
  val storefiltersize = if (StorePipelineWidth >= 3) 16 else 8
  val prefetchfiltersize = 16

  val sramSinglePort = true

  val timeOutThreshold = 100000

  def noS2xlate = "b00".U
  def allStage = "b11".U
  def onlyStage1 = "b01".U
  def onlyStage2 = "b10".U

  // Select translation stages from virtual mode and the VS/G-stage page-table modes
  def getS2xlate(isVirt: Bool, vsatpMode: UInt, hgatpMode: UInt): UInt = {
    MuxCase(noS2xlate, Seq(
      !isVirt -> noS2xlate,
      (vsatpMode =/= 0.U && hgatpMode =/= 0.U) -> allStage,
      (vsatpMode === 0.U) -> onlyStage2,
      (hgatpMode === 0.U) -> onlyStage1
    ))
  }

  def noSfence = "b00".U
  def isSfence = "b01".U
  def isVSfence = "b10".U
  def isGSfence = "b11".U

  def Sv39 = "h8".U
  def Sv48 = "h9".U

  def Sv39x4 = "h8".U
  def Sv48x4 = "h9".U

  def PMLEN7  = "b10".U
  def PMLEN16 = "b11".U
  def MaxMaskedWidth = 16

  // TODO: unify NAPOT (64 KiB) into page level encoding to remove separate napot merging
  def mergeNapot(level1: UInt, napot1: Bool, level2: UInt, napot2: Bool): Bool = {
    (napot1 && level2 =/= 0.U) || (napot2 && level1 =/= 0.U) || (napot1 && napot2)
  }

  def get_pn(addr: UInt) = {
    require(addr.getWidth > offLen)
    addr(addr.getWidth-1, offLen)
  }
  def get_off(addr: UInt) = {
    require(addr.getWidth > offLen)
    addr(offLen-1, 0)
  }

  // Match vpn against tag at the given page level and NAPOT flag
  // Sector tags omit the low sectortlbwidth bits
  def vpnMatch(vpn: UInt, tag: UInt, level: UInt, napot: Bool, isSector: Boolean = false): Bool = {
    val dropBits = if (isSector) sectortlbwidth else 0
    val top = vpnnLen * Level
    require(vpn.getWidth > top && tag.getWidth + dropBits == vpn.getWidth)
    val matches = Wire(Vec(Level + 1, Bool()))
    matches(0) := Mux(napot,
      tag(vpnnLen - dropBits - 1, pteNapotBits - dropBits) === vpn(vpnnLen - 1, pteNapotBits),
      tag(vpnnLen - dropBits - 1, 0) === vpn(vpnnLen - 1, dropBits)
    )
    for (i <- 1 until Level) {
      val low = vpnnLen * i
      val high = low + vpnnLen - 1
      matches(i) := tag(high - dropBits, low - dropBits) === vpn(high, low)
    }
    matches(Level) := tag(tag.getWidth - 1, top - dropBits) === vpn(vpn.getWidth - 1, top)

    val levelMatches = Wire(Vec(Level + 1, Bool()))
    for (i <- 0 until Level) {
      levelMatches(i) := matches(i) || level >= (i + 1).U
    }
    levelMatches(Level) := matches(Level)
    levelMatches.asUInt.andR
  }

  // Expand a superpage or NAPOT PPN to 4 KiB granularity using low bits from vpn
  // When both inputs omit the low sector bits, set isSector = true
  def gen4kPPN(ppn: UInt, vpn: UInt, level: UInt, napot: Bool, isSector: Boolean = false): UInt = {
    val dropBits = if (isSector) sectortlbwidth else 0
    def replaceLowBits(bits: Int): UInt = {
      val lowBits = bits - dropBits
      require(lowBits < ppn.getWidth && lowBits <= vpn.getWidth)
      Cat(ppn(ppn.getWidth - 1, lowBits), vpn(lowBits - 1, 0))
    }

    val superpages = (1 until Level).reverse.map(i => i.U -> replaceLowBits(vpnnLen * i))
    val basePage = Mux(napot, replaceLowBits(pteNapotBits), ppn)
    MuxLookup(level, replaceLowBits(vpnnLen * Level))(superpages :+ (0.U -> basePage))
  }

  def getVpnn(vpn: UInt, idx: UInt): UInt = {
    MuxLookup(idx, 0.U)(Seq(
      0.U -> vpn(vpnnLen - 1, 0),
      1.U -> vpn(vpnnLen * 2 - 1, vpnnLen),
      2.U -> vpn(vpnnLen * 3 - 1, vpnnLen * 2),
      3.U -> vpn(vpnnLen * 4 - 1, vpnnLen * 3))
    )
  }

  def get_set_idx(vpn: UInt, nSets: Int): UInt = {
    require(nSets >= 1)
    vpn(log2Up(nSets)-1, 0)
  }

  def replaceWrapper(v: UInt, lruIdx: UInt): UInt = {
    val width = v.getWidth
    val emptyIdx = ParallelPriorityMux((0 until width).map( i => (!v(i), i.U(log2Up(width).W))))
    val full = Cat(v).andR
    Mux(full, lruIdx, emptyIdx)
  }

  def replaceWrapper(v: Seq[Bool], lruIdx: UInt): UInt = {
    replaceWrapper(VecInit(v).asUInt, lruIdx)
  }

  import scala.language.implicitConversions

  implicit def hptwresp_to_tlbperm(hptwResp: HptwResp): TlbPermBundle = {
    Wire(new TlbPermBundle(hasV = false)).applyS2(hptwResp)
  }

  implicit def ptwresp_to_tlbperm(ptwResp: PtwSectorResp): TlbPermBundle = {
    Wire(new TlbPermBundle()).apply(ptwResp)
  }
}

trait HasPtwConst extends HasTlbConst with MemoryOpConstants{
  val sourceWidth = { if (l2tlbParams.enablePrefetch) PtwWidth + 1 else PtwWidth}
  val prefetchID = PtwWidth

  val blockBits = l2tlbParams.blockBytes * 8

  val bPtwWidth = log2Up(PtwWidth)
  val bSourceWidth = log2Up(sourceWidth)
  // ptwl3: fully-associated
  val PtwL3TagLen = if (EnableSv48) vpnnLen + extendVpnnBits else 0
  // ptwl2: fully-associated
  val PtwL2TagLen = if (EnableSv48) vpnnLen * 2 + extendVpnnBits else vpnnLen + extendVpnnBits

  /* +-------+----------+-------------+
   * |  Tag  |  SetIdx  |  SectorIdx  |
   * +-------+----------+-------------+
   */
  // ptwl1: 8-way group-associated
  val PtwL1SetNum = l2tlbParams.l1nSets
  val PtwL1SectorSize = blockBits / XLEN
  val PtwL1IdxLen = log2Up(PtwL1SetNum * PtwL1SectorSize)
  val PtwL1SectorIdxLen = log2Up(PtwL1SectorSize)
  val PtwL1SetIdxLen = log2Up(PtwL1SetNum)
  val PtwL1TagLen = if (EnableSv48) vpnnLen * 3 - PtwL1IdxLen + extendVpnnBits else vpnnLen * 2 - PtwL1IdxLen + extendVpnnBits

  // ptwl0: 16-way group-associated
  val PtwL0SetNum = l2tlbParams.l0nSets
  val PtwL0SectorSize =  blockBits / XLEN
  val PtwL0IdxLen = log2Up(PtwL0SetNum * PtwL0SectorSize)
  val PtwL0SectorIdxLen = log2Up(PtwL0SectorSize)
  val PtwL0SetIdxLen = log2Up(PtwL0SetNum)
  val PtwL0TagLen = if (EnableSv48) vpnnLen * 4 - PtwL0IdxLen + extendVpnnBits else vpnnLen * 3 - PtwL0IdxLen + extendVpnnBits

  // super page, including 512GB, 1GB, 2MB page && Svnapot page
  val SPTagLen = if (EnableSv48) vpnnLen * 4 + extendVpnnBits else vpnnLen * 3 + extendVpnnBits

  // miss queue
  val MissQueueSize = l2tlbParams.ifilterSize + l2tlbParams.dfilterSize
  val MemReqWidth = if (HasBitmapCheck) 2 * (l2tlbParams.llptwsize + 1 + 1) else if (HasMptCheck) ((l2tlbParams.llptwsize + 3))
  else (l2tlbParams.llptwsize + 1 + 1)

  val mptcMemReqID = l2tlbParams.llptwsize + 2
  val HptwReqId = l2tlbParams.llptwsize + 1
  val FsmReqID = l2tlbParams.llptwsize
  val bMemID = log2Up(MemReqWidth)

  def dupBitmapPPN(ppn1: UInt, ppn2: UInt) : Bool = {
    ppn1(ppnLen-1, log2Up(XLEN)-1) === ppn2(ppnLen-1, log2Up(XLEN)-1)
  }

  def genPtwL1Idx(vpn: UInt) = {
    (vpn(vpnLen - 1, vpnnLen))(PtwL1IdxLen - 1, 0)
  }

  def genPtwL1SectorIdx(vpn: UInt) = {
    genPtwL1Idx(vpn)(PtwL1SectorIdxLen - 1, 0)
  }

  def genPtwL1SetIdx(vpn: UInt) = {
    genPtwL1Idx(vpn)(PtwL1SetIdxLen + PtwL1SectorIdxLen - 1, PtwL1SectorIdxLen)
  }

  def genPtwL0Idx(vpn: UInt) = {
    vpn(PtwL0IdxLen - 1, 0)
  }

  def dropL0SectorBits(vpn: UInt) = {
    vpn(vpn.getWidth-1, PtwL0SectorIdxLen)
  }

  def genPtwL0SetIdx(vpn: UInt) = {
    genPtwL0Idx(vpn)(PtwL0SetIdxLen + PtwL0SectorIdxLen - 1, PtwL0SectorIdxLen)
  }

  def MakeAddr(ppn: UInt, off: UInt) = {
    require(off.getWidth == 9)
    Cat(ppn, off, 0.U(log2Up(XLEN/8).W))
  }

  def MakeGPAddr(ppn: UInt, off: UInt) = {
    require(off.getWidth == 9 || off.getWidth == 11)
    (Cat(ppn, 0.U(offLen.W)) | Cat(off, 0.U(log2Up(XLEN / 8).W)))(GPAddrBits - 1, 0)
  }

  def getVpnn(vpn: UInt, idx: Int): UInt = {
    vpn(vpnnLen*(idx+1)-1, vpnnLen*idx)
  }

  def getGVpnn(vpn: UInt, idx: UInt, mode: UInt): UInt = {
    MuxLookup(idx, 0.U)(Seq(
      0.U -> vpn(vpnnLen - 1, 0),
      1.U -> vpn(vpnnLen * 2 - 1, vpnnLen),
      2.U -> Mux(mode === Sv48, vpn(vpnnLen * 3 - 1, vpnnLen * 2), vpn(vpnnLen * 3 + 1, vpnnLen * 2)),
      3.U -> vpn(vpnnLen * 4 + 1, vpnnLen * 3))
    )
  }

  def getVpnClip(vpn: UInt, level: Int) = {
    // level 2  /* vpnn2 */
    // level 1  /* vpnn2 * vpnn1 */
    // level 0  /* vpnn2 * vpnn1 * vpnn0*/
    vpn(vpnLen - 1, level * vpnnLen)
  }

  def get_next_line(vpn: UInt) = {
    Cat(dropL0SectorBits(vpn) + 1.U, 0.U(PtwL0SectorIdxLen.W))
  }

  def from_pre(source: UInt) = {
    (source === prefetchID.U)
  }

  def sel_data(data: UInt, index: UInt): UInt = {
    val inner_data = data.asTypeOf(Vec(data.getWidth / XLEN, UInt(XLEN.W)))
    inner_data(index)
  }

  // vpn1 and vpn2 is at same cacheline
  def dup(vpn1: UInt, vpn2: UInt): Bool = {
    dropL0SectorBits(vpn1) === dropL0SectorBits(vpn2)
  }


  def printVec[T <: Data](x: Seq[T]): Printable = {
    (0 until x.length).map(i => p"(${i.U})${x(i)} ").reduce(_+_)
  }
}
