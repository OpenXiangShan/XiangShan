/***************************************************************************************
 * Copyright (c) 2024-2025 Beijing Institute of Open Source Chip (BOSC)
 * Copyright (c) 2020-2025 Institute of Computing Technology, Chinese Academy of Sciences
 * Copyright (c) 2020-2021 Peng Cheng Laboratory
 * XiangShan is licensed under Mulan PSL v2.
 * You can use this software according to the terms and conditions of the Mulan PSL v2.
 * You may obtain a copy of Mulan PSL v2 at:
 *          https://license.coscl.org.cn/MulanPSL2
 * THIS SOFTWARE IS PROVIDED ON AN "AS IS" BASIS, WITHOUT WARRANTIES OF ANY KIND,
 * EITHER EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO NON-INFRINGEMENT,
 * MERCHANTABILITY OR FIT FOR A PARTICULAR PURPOSE.
 * See the Mulan PSL v2 for more details.
 ***************************************************************************************/

package xiangshan.mem

import chisel3._
import chisel3.util._
import difftest._
import difftest.common.DifftestMem
import org.chipsalliance.cde.config.Parameters
import top.ArgParser
import utility._
import xiangshan.ExceptionNO.{hardwareError, storeAccessFault}
import xiangshan._
import xiangshan.backend.Bundles._
import xiangshan.backend.exu.ExeUnitParams
import xiangshan.backend.fu.FuConfig.StaCfg
import xiangshan.backend.fu.FuType
import xiangshan.backend.rob.RobPtr
import xiangshan.cache.{DCacheWordReqWithVaddrAndPfFlag, MemoryOpConstants, UncacheWordIO}
import xiangshan.mem.Bundles.{SQForward, MmioMetaBundle}

class SqPtr(PhysicalSize: Int, Multiple: Int)(implicit p: Parameters) extends MultiFlagCircularQueuePtr[SqPtr](
  PhysicalSize,
  Multiple
) with HasMultiFlagCircularQueuePtrHelper {

  val entrySize = PhysicalSize * Multiple
  def this()(implicit p: Parameters) = this(p(XSCoreParamsKey).StoreQueuePhysicalSize, p(XSCoreParamsKey).StoreQueueMultiple)

  def withInPhysicalQueue[T <: SqPtr](startPtr: SqPtr): Bool = {
    withInPhysicalQueue(startPtr, this, PhysicalSize)
  }

  def needFlush(redirect: Valid[SqPtr]): Bool = {
    redirect.valid && isNotBefore(this, redirect.bits)
  }

  def distanceBetween[T <: SqPtr](right: T): UInt = distanceBetween(this, right)

  def isAfter[T <: SqPtr](right: T): Bool = isAfter(this, right)

  def isBefore[T <: SqPtr](right: T): Bool = isBefore(this, right)

  def isNotAfter[T <: SqPtr](right: T): Bool = isNotAfter(this, right)

  def isNotBefore[T <: SqPtr](right: T): Bool = isNotBefore(this, right)

  // `>` or `<` can't solve the rotate situation.
  // when rightPtr = first_flag: 1, second_flag: 0, value: 0, thisPtr = first_flag: 0, second_flag: 0, value: 0
  // thisPtr `>` rightPtr result is 1, does not make sense.
  def isRotateBy[T <: SqPtr](right: T): Bool = (this.first_flag ^ right.first_flag) && this.operation_value === right.operation_value
}

object SqPtr {
  def apply(first_f: Bool, second_f: UInt, v: UInt)(implicit p: Parameters): SqPtr = {
    val ptr = Wire(new SqPtr)
    ptr.first_flag := first_f
    ptr.second_flag := second_f
    ptr.value := v
    ptr
  }
}

// Unalign queue Ptr
class UqPtr(implicit p: Parameters) extends CircularQueuePtr[UqPtr](
  p => p(XSCoreParamsKey).SQUnalignQueueSize
){
}

object UqPtr {
  def apply(f: Bool, v: UInt)(implicit p: Parameters): UqPtr = {
    val ptr = Wire(new UqPtr)
    ptr.flag := f
    ptr.value := v
    ptr
  }
}

// Mmio queue Ptr
class MmioPtr(implicit p: Parameters) extends CircularQueuePtr[MmioPtr](
  p => p(XSCoreParamsKey).SQMmioQueueSize
){
}

object MmioPtr {
  def apply(f: Bool, v: UInt)(implicit p: Parameters): MmioPtr = {
    val ptr = Wire(new MmioPtr)
    ptr.flag := f
    ptr.value := v
    ptr
  }
}

class DataQueuePtr(implicit p: Parameters) extends CircularQueuePtr[DataQueuePtr](
  p => p(XSCoreParamsKey).EnsbufferWidth
){
}

object DataQueuePtr {
  def apply(f: Bool, v: UInt)(implicit p: Parameters): DataQueuePtr = {
    val ptr = Wire(new DataQueuePtr)
    ptr.flag := f
    ptr.value := v
    ptr
  }
}


// don't need to initial
class SQDataEntryBundle(implicit p: Parameters) extends MemBlockBundle {
  class UopInfo(implicit p: Parameters) extends MemBlockBundle {
    val uopIdx           = UopIdx()
  }
  val uop                      = new UopInfo

  val size                     = UInt(MemorySize.Size.width.W)
  // data storage
  val vaddr                    = UInt(VAddrBits.W)
  val paddrHigh                = UInt((PAddrBits - pageOffset).W) //don't need to storage low 12 bit, which is same as vaddr(11, 0)
  val byteMask                 = UInt((VLEN/8).W)
  def paddr :UInt              = Cat(paddrHigh, vaddr(pageOffset - 1, 0))
  val data                     = UInt(VLEN.W)

  def byteStart: UInt          = vaddr(log2Ceil(VLEN/8) - 1, 0)
  def byteEnd: UInt            = (byteStart +& MemorySize.ByteOffset(size)).ensuring(_.getWidth == (byteStart.getWidth + 1))
  // DefaultConfig: virtual address bits [49:12] (VAddrBits=50, pageOffset=12), the virtual page-number tag.
  def vaddrPageTag: UInt       = vaddr(VAddrBits - 1, pageOffset)
  // DefaultConfig: virtual address bits [11:4] (pageOffset=12, VLENB=16), the page-local 16B-word offset.
  def vaddrPageOffset: UInt    = vaddr(pageOffset - 1, log2Up(VLENB))

  val memoryType               = MemoryType()
  val cboType                  = CboType()
  val prefetch                 = Bool() //TODO: need it ?
  val isHyper                  = Bool()

  // debug signal
  val debugPaddr               = Option.when(debugEn)(UInt((PAddrBits).W))
  val debugVaddr               = Option.when(debugEn)(UInt((VAddrBits).W))
  val debugData                = Option.when(debugEn)(UInt((XLEN).W))
  // only use for unit-stride difftest
  val debugVecUnalignedStart   = Option.when(debugEn)(UInt((log2Up(XLEN)).W))
  val debugVecUnalignedOffset  = Option.when(debugEn)(UInt((log2Up(XLEN)).W))
  val debugUop                 = Option.when(debugEn)(new DynInst())

}

// need initial when reset
class SQCtrlEntryBundle(implicit p: Parameters) extends MemBlockBundle {
  val dataValid          = Bool()
  val addrValid          = Bool()

  val waitStoreS2        = Bool() //TODO: will be remove in the feature
  // vecInactive indicate storage a inactive vector element, it will not write to Sbuffer. written when vector split.
  val vecInactive        = Bool()
  val cross16Byte        = Bool()
  val hasException       = Bool()
  val committed          = Bool()
  val handleFinish       = Bool() // this signal is for deqPtr move, true.B indicate NC/MMIO/cbo request can deq

  val isCbo              = Bool() // Indicate if is cbo request, true is cbo request

  //debug information
  val unalignWithin16Byte = Option.when(debugEn)(Bool())

  def allValid: Bool     = dataValid && addrValid
}

class UnalignBufferEntry(implicit p: Parameters) extends MemBlockBundle {
  val paddrHigh          = UInt((PAddrBits - pageOffset).W)
  def paddr :UInt        = Cat(paddrHigh, 0.U(pageOffset.W))
  val sqIdx              = new SqPtr

  val debugRobIdx        = new RobPtr
}

class UnalignQueueForwardEntry(implicit p: Parameters) extends MemBlockBundle {
  val paddr = UInt(PAddrBits.W)
  val sqIdx = new SqPtr
}

class MmioBufferEntry(implicit p: Parameters) extends MemBlockBundle {
  val sqIdx              = new SqPtr
  val robIdx             = new RobPtr
  val mmioMeta           = new MmioMetaBundle
}

class WriteToSbufferReqEntry(implicit p: Parameters) extends MemBlockBundle {
  val addr         = UInt(PAddrBits.W)
  val prefetch     = Bool()
  val vecValid     = Bool() //TODO: need to remove.
  val wline        = Bool()
  val vaddr        = UInt(VAddrBits.W)
  val data         = UInt(VLEN.W)
  val mask         = UInt((VLEN/8).W)
  val deqPtrMove   = Bool()
}

abstract class PhysicalStoreQueueBase(implicit p: Parameters) extends LSQModule {

  def isMmio(in: UInt): Bool = {
    require(in.getWidth == MemoryType.width)
    MemoryType.isMMIO(in)
  }
  def isPbmtIO(in: UInt): Bool = {
    require(in.getWidth == MemoryType.width)
    MemoryType.isPbmtIO(in)
  }
  // is pbmt nc
  def isPbmtNC(in: UInt): Bool = {
    require(in.getWidth == MemoryType.width)
    MemoryType.isPbmtNC(in)
  }
  // is cacheable
  def isCacheable(in: UInt): Bool = {
    require(in.getWidth == MemoryType.width)
    MemoryType.isCacheable(in)
  }
  def isMemory(in: UInt): Bool = {
    require(in.getWidth == MemoryType.width)
    MemoryType.isMemoryRegion(in)
  }
  // is cbo zero
  def isCboZero(in: UInt): Bool = {
    require(in.getWidth == CboType.width)
    CboType.isCboZero(in)
  }

  def isCboClean(in: UInt): Bool = {
    require(in.getWidth == CboType.width)
    CboType.isCboClean(in)
  }

  def isCboFlush(in: UInt): Bool = {
    require(in.getWidth == CboType.width)
    CboType.isCboFlush(in)
  }

  def isCboInval(in: UInt): Bool = {
    require(in.getWidth == CboType.width)
    CboType.isCboInval(in)
  }

  /**
   * Circular Right Shift [step] byte
   * */
  def rotateByteRight(in: UInt, step: Int): UInt = {
    val maxLen = in.getWidth
    if(step == 0) in
    else Cat(in(step - 1, 0), in(maxLen - 1, step))
  }

  val param = staParams.head
  param.bindBackendParam(backendParams)

  val IssuePtrMoveStride = 4
  require(IssuePtrMoveStride >= 2)

  val PhysicalStoreQueueCommitSize = 4

  val DCacheLineBytes   = CacheLineSize / 8
  val DCacheLineVWords  = DCacheLineBytes / DCacheVWordBytes
  val DCacheLineVWordsOffset = log2Up(DCacheLineVWords)
  val VWordOffset            = log2Up(VLENB)

  private class ForwardModule(val param: ExeUnitParams)(implicit p: Parameters) extends LSQModule {
    val io = IO(new Bundle {
      val query           = Flipped(Vec(LoadPipelineWidth, new SQForward))
      val dataEntriesIn   = Vec(StoreQueuePhysicalSize, Input(new SQDataEntryBundle())) // from storeQueue data
      val ctrlEntriesIn   = Vec(StoreQueuePhysicalSize, Input(new SQCtrlEntryBundle())) // from storeQueue ctrl info
      val unalignEntriesIn = Vec(SQUnalignQueueSize, Input(new UnalignQueueForwardEntry))
      val unalignValidIn   = Vec(SQUnalignQueueSize, Input(Bool()))
      val ctrlInfo = new Bundle {
        val deqPtr = Input(new SqPtr())
        val physicalQueueUpper = Input(new SqPtr())
      }
    })

    /**
     * @param in The select vector
     * @return (result, multiHit)
     *
     *         result: The one-hot vec of first true.
     *
     *         multiHit: select vector is not one-hot.
     * @example
     *         in: b00010100
     *         -> lowHasOne: b11111000 => (result, multiHit): (b00000100, true.B)
     *
     *         in: b00000010
     *         -> lowHasOne: b11111100 => (result, multiHit): (b00000010, false.B)
     * */
    def findYoungest(in: UInt): (UInt, Bool) = {

      def onehotWithMulti(x: UInt): (UInt, Bool) = {
        val w = x.getWidth
        if (w == 1) {
          (x, false.B)
        } else {
          val highWidth = w / 2
          val lowWidth  = w - highWidth
          val high = x(w - 1, lowWidth)
          val low  = x(lowWidth - 1, 0)

          val (highOnehot, highMulti) = onehotWithMulti(high)
          val (lowOnehot,  lowMulti)  = onehotWithMulti(low)

          val highHasOne = high.orR
          val lowHasOne  = low.orR

          val multi = highMulti || lowMulti || (highHasOne && lowHasOne)

          val onehot = Mux(lowHasOne,
            Cat(0.U(highWidth.W), lowOnehot),
            Cat(highOnehot, 0.U(lowWidth.W))
          )

          (onehot, multi)
        }
      }

      onehotWithMulti(in)
    }

    /**
     * [Load Forward Query]
     *
     * Checks Store Queue for older stores that can forward data to the load.
     * Response becomes valid 2 cycles after request.
     *
     * Pipeline Overview:
     *   Stage 0: Prepare masks and address ranges
     *   Stage 1: Match stores and select youngest valid candidate
     *   Stage 2: Generate forwarded data and mask
     *
     * +----------+     +----------+     +----------+
     * | Stage 0  | --> | Stage 1  | --> | Stage 2  |
     * | (Cycle 0)|     | (Cycle 1)|     | (Cycle 2)|
     * +----------+     +----------+     +----------+
     */
    val s0DeqMask = UIntToMask(io.ctrlInfo.deqPtr.value, StoreQueuePhysicalSize)
    val s0PhysicalQueueUpperMask = UIntToMask(io.ctrlInfo.physicalQueueUpper.value, StoreQueuePhysicalSize)

    for (i <- 0 until LoadPipelineWidth) {
      // Stage breakdown:
      //   Stage 0:
      //     1. Generate load sqIdx mask
      //     2. Calculate byte start/end for load
      //   Stage 1:
      //     1. Match physical/virtual addresses
      //     2. Check byte range overlap
      //     3. Select youngest matching store
      //   Stage 2:
      //     1. Extract correct bytes from store data
      //     2. Generate final forwarded data and mask

      val addrValidVec = WireInit(VecInit((0 until StoreQueuePhysicalSize).map(j => io.ctrlEntriesIn(j).addrValid)))
      // if is cbo zero, it can forward; other cbo type's data is invalid.
      val dataValidVec = WireInit(VecInit((0 until StoreQueuePhysicalSize).map(j =>
        io.ctrlEntriesIn(j).dataValid && (isCboZero(io.dataEntriesIn(j).cboType) || !io.ctrlEntriesIn(j).isCbo))))
      val allValidVec  = WireInit(VecInit((0 until StoreQueuePhysicalSize).map(j =>
        io.ctrlEntriesIn(j).allValid)))

      /*================================================== Stage 0 ===================================================*/
      // Circular Queue Handling:
      //   Store Queue is circular (like a ring buffer). When deqPtr and sqIdx wrap around,
      //   we need to check two segments:
      //
      //   Case 1: same flag (no wrap)
      //              sqIdx            deqPtr
      //               |                |
      //               v                v
      //     +-----+-----+-----+-----+-----+-----+-----+-----+
      //     |  7  |  6  |  5  |  4  |  3  |  2  |  1  |  0  |
      //     +-----+-----+-----+-----+-----+-----+-----+-----+
      //               ^^^^^^^^^^^^^^^^
      //               deqPtr -> sqIdx (one segment)
      //
      //   Case 2: different flags (wrap around)
      //             deqPtr           sqIdx
      //               |                |
      //               v                v
      //     +-----+-----+-----+-----+-----+-----+-----+-----+
      //     |  7  |  6  |  5  |  4  |  3  |  2  |  1  |  0  |
      //     +-----+-----+-----+-----+-----+-----+-----+-----+
      //     ^^^^^^^^^                   ^^^^^^^^^^^^^^^^^^^
      //     end <- deqPtr        +      sqIdx <- 0
      //
      //   Implementation:
      //     ageMaskLow  = deqMask & forwardMask & differentFlag
      //     ageMaskHigh = ~deqMask & (differentFlag | forwardMask)
      //
      // Example: SQ size=8, deqPtr=6 (flag=0), sqIdx=3 (flag=1)
      //   differentFlag = true
      //   ageMaskLow  = 0b00001111 (bits 0-3)
      //   ageMaskHigh = 0b11000000 (bits 6-7)

      val s0Req              = io.query(i).s0Req
      val s0Valid            = s0Req.valid
      val s0DifferentFlag    = io.ctrlInfo.deqPtr.operation_flag =/= s0Req.bits.sqIdx.operation_flag //TODO: out of range load need to replay...?
      // The load's sqIdx out of physicalQueue's range.
      val s0LoadOutOfRange   = s0Req.bits.sqIdx > io.ctrlInfo.physicalQueueUpper
      // Decode both bounds in parallel so the range comparison is not in front of UIntToMask.
      val s0LoadMask          = UIntToMask(s0Req.bits.sqIdx.value, StoreQueuePhysicalSize)
      val s0ForwardMask       = Mux(s0LoadOutOfRange, s0PhysicalQueueUpperMask, s0LoadMask)

      // generate load byte start and end
      val s0LoadStart        = s0Req.bits.vaddr(VWordOffset - 1, 0)
      val s0ByteOffset       = MemorySize.ByteOffset(s0Req.bits.size)
      val s0LoadEnd          = (s0LoadStart +& s0ByteOffset).ensuring(_.getWidth == (s0LoadStart.getWidth + 1))

      // mdp info
      val s0LoadWaitBit    = s0Req.bits.loadWaitBit
      val s0LoadWaitStrict = s0Req.bits.loadWaitStrict
      val s0LoadSqIdx      = s0Req.bits.sqIdx
      val s0WaitSqIdx      = s0Req.bits.waitSqIdx

      val s0AgeMaskLow     = s0DeqMask & s0ForwardMask & VecInit(Seq.fill(StoreQueuePhysicalSize)(s0DifferentFlag)).asUInt
      val s0AgeMaskHigh    = (~s0DeqMask).asUInt & (VecInit(Seq.fill(StoreQueuePhysicalSize)(s0DifferentFlag)).asUInt | s0ForwardMask)

      val s1ForwardMask  = RegEnable(s0ForwardMask, s0Valid)
      val s1LoadVaddr    = RegEnable(s0Req.bits.vaddr(VAddrBits - 1, VWordOffset), s0Valid)
      val s1deqMask      = RegEnable(s0DeqMask, s0Valid)
      val s1LoadStart    = RegEnable(s0LoadStart, s0Valid)
      val s1LoadEnd      = RegEnable(s0LoadEnd, s0Valid)
      val s1LoadWaitStrict = RegEnable(s0LoadWaitStrict, s0Valid)
      val s1LoadSqIdx      = RegEnable(s0LoadSqIdx, s0Valid)
      val s1LoadWaitBit    = RegEnable(s0LoadWaitBit, s0Valid)
      val s1WaitSqIdx      = RegEnable(s0WaitSqIdx, s0Valid)
      val s1LoadOutOfRange = RegEnable(s0LoadOutOfRange, s0Valid)
      val s1UpperFlag      = RegEnable(io.ctrlInfo.physicalQueueUpper.operation_flag, s0Valid)

      val s1AgeMaskLow   = RegEnable(s0AgeMaskLow, s0Valid)
      val s1AgeMaskHigh  = RegEnable(s0AgeMaskHigh, s0Valid)
      val s1Kill         = io.query(i).s1Kill
      val s1Valid        = RegNext(s0Valid) && !s1Kill


      /*================================================== Stage 1 ===================================================*/
      // Matching Process:
      //
      //   Step 1: Virtual Address Match (high bits only)
      //     +-------+-----------------+--------+
      //     | Store | vaddr (high)    |  size  |
      //     +-------+-----------------+--------+
      //     |   0   | 0x100 (0x1000)  |   4B   |
      //     |   1   | 0x100 (0x1004)  |   2B   |
      //     |   2   | 0x200 (0x2000)  |   4B   |
      //     |   3   | 0x100 (0x1002)  |   4B   |
      //     +-------+-----------------+--------+
      //     Load vaddr = 0x1003 -> high=0x100 -> matches stores 0 and 3
      //
      //   Step 2: Byte Overlap Check
      //     Store 0: [0,3] vs Load [3,3] -> overlap (0<=3<=3)
      //     Store 3: [2,5] vs Load [3,3] -> overlap (2<=3<=5)
      //
      //   Step 3: Select Youngest Valid Store
      //     canForward = ageMask & overlap & vaddrMatch
      //     Example: canForward = 0b1001 (stores 0 and 3 match)
      //     findYoungest(Reverse(0b1001)) -> selects store 3 (index 3)

      val s1Req = io.query(i).s1Req
      val s1QueryPaddr = s1Req.paddr(PAddrBits - 1, VWordOffset)
      val byteRangeWidth = VWordOffset + 2
      // Keep the 16B offset comparison within the page. The page number is a tag,
      // so a cross-page store is handled by UnalignQueue instead of a long carry.
      val s1LoadVaddrTag    = s1LoadVaddr(s1LoadVaddr.getWidth - 1, pageOffset - VWordOffset)
      val s1LoadPageOffset  = s1LoadVaddr(pageOffset - VWordOffset - 1, 0)
      val s1VaddrTagMatchVec = WireInit(VecInit(io.dataEntriesIn.map { dataEntry =>
        dataEntry.vaddrPageTag === s1LoadVaddrTag
      }))
      val s1Same16BMatchVec = WireInit(VecInit(io.dataEntriesIn.map { dataEntry =>
        dataEntry.vaddrPageOffset === s1LoadPageOffset
      }))
      val s1Next16BMatchVec = WireInit(VecInit(io.dataEntriesIn.zip(io.ctrlEntriesIn).map { case (dataEntry, ctrlEntry) =>
        val storePageOffset = dataEntry.vaddrPageOffset
        ctrlEntry.cross16Byte &&
          (storePageOffset +& 1.U) === Cat(0.U(1.W), s1LoadPageOffset)
      }))
      val s1SameLineMatchVec = WireInit(VecInit(io.dataEntriesIn.map(dataEntry =>
        dataEntry.vaddr(VAddrBits - 1, DCacheLineOffset) ===
          s1LoadVaddr(s1LoadVaddr.getWidth - 1, DCacheLineOffset - VWordOffset)
      )))
      // Virtual address match (high bits only, ignore byte offset)
      val s1VaddrMatchVec  = VecInit(io.dataEntriesIn.zip(io.ctrlEntriesIn).zipWithIndex.map { case ((dataEntry, ctrlEntry), j) =>
        val storeIsCbo = ctrlEntry.isCbo
        val cboMatch = storeIsCbo && s1SameLineMatchVec(j)
        val normalMatch = (s1Same16BMatchVec(j) || s1Next16BMatchVec(j)) && s1VaddrTagMatchVec(j)

        (normalMatch || cboMatch) && ctrlEntry.addrValid
      }).asUInt

      // An UnalignQueue hit identifies the second page of an older cross-page store.
      // Gate the comparison with the allocation bit so uninitialized entries cannot
      // propagate X states into the forwarding decision.
      val s1UnalignQueueMatch = VecInit(io.unalignEntriesIn.zip(io.unalignValidIn).map {
        case (entry, valid) =>
            valid && entry.sqIdx.isBefore(s1LoadSqIdx) && entry.paddr(PAddrBits - 1, VWordOffset) === s1QueryPaddr
      }).asUInt.orR && s1Valid

      // Byte overlap check in the store-relative 16B coordinate space.
      val s1OverlapMask  = VecInit(io.dataEntriesIn.zip(io.ctrlEntriesIn).zipWithIndex.map { case ((dataEntry, ctrlEntry), j) =>
        val loadInNext16B   = s1Next16BMatchVec(j)
        val loadRangeStart  = Mux(loadInNext16B,
          s1LoadStart.pad(byteRangeWidth) + VLENB.U(byteRangeWidth.W), // mapping load to next 16B segment if cross 16B
          s1LoadStart.pad(byteRangeWidth)
        )
        val loadRangeEnd    = Mux(loadInNext16B,
          s1LoadEnd.pad(byteRangeWidth) + VLENB.U(byteRangeWidth.W), // mapping load to next 16B segment if cross 16B
          s1LoadEnd.pad(byteRangeWidth)
        )
        val storeRangeStart = dataEntry.byteStart.pad(byteRangeWidth)
        val storeRangeEnd   = dataEntry.byteEnd.pad(byteRangeWidth)

        storeRangeStart <= loadRangeEnd && storeRangeEnd >= loadRangeStart
      }).asUInt

      XSError((s1LoadEnd < s1LoadStart) && s1Valid, "ByteStart > ByteEnd!\n")

      // Two-step selection to handle circular queue segments
      val s1CanForwardLow = s1AgeMaskLow & s1OverlapMask & s1VaddrMatchVec
      val s1CanForwardHigh = s1AgeMaskHigh & s1OverlapMask & s1VaddrMatchVec
      val s1VaddrForward = s1CanForwardLow | s1CanForwardHigh
      val s1OverlapCandidateVec = (s1AgeMaskLow | s1AgeMaskHigh) &
        s1OverlapMask & addrValidVec.asUInt

      // find youngest entry, which is one-hot
      // Find youngest store (highest index = most recent)
      //   Reverse vector so we can find leftmost 1 (highest index)
      val (s1SelectLowOH, _)             = findYoungest(Reverse(s1CanForwardLow))
      val (s1ForwardHighOH, _)           = findYoungest(Reverse(s1CanForwardHigh))
      val s1SelectHighOH                 = s1ForwardHighOH & VecInit(Seq.fill(StoreQueuePhysicalSize)(!s1CanForwardLow.orR)).asUInt
      val s1SelectOH                     = Reverse(s1SelectLowOH | s1SelectHighOH) // index higher, mean it younger
      val s1SelectDataEntry              = Mux1H(s1SelectOH, io.dataEntriesIn)
      val s1SelectCtrlEntry              = Mux1H(s1SelectOH, io.ctrlEntriesIn)
      val s1DataInvalid                  = !(s1SelectOH & dataValidVec.asUInt).orR
      val (_, s1MultiMatch)              = findYoungest(s1CanForwardLow | s1CanForwardHigh) // don't care

      // MDP
      //                +-----------------------+
      //                | Search a SSID for the |
      //                |    load operation     |
      //                +-----------------------+
      //                           |
      //                           V
      //                 +-------------------+
      //                 | load wait strict? |
      //                 +-------------------+
      //                           |
      //                           V
      //               +----------------------+
      //            Set|                      |Clean
      //               V                      V
      //  +------------------------+   +------------------------------+
      //  | Waiting for all older  |   | Wait until the corresponding |
      //  |   stores operations    |   | older store operations       |
      //  +------------------------+   +------------------------------+

      val s1HasAddrInvalidVec  = (s1AgeMaskLow | s1AgeMaskHigh) & VecInit(addrValidVec.map(!_)).asUInt
      val s1StrictMdpWait      = s1LoadWaitStrict && (s1HasAddrInvalidVec.orR || s1LoadOutOfRange)

      val s1DataInvalidSqIdx   = Wire(new SqPtr)

      s1DataInvalidSqIdx.value := OHToUInt(s1SelectOH)
      s1DataInvalidSqIdx.operation_flag  = Mux(s1SelectLowOH.orR,
        s1UpperFlag,
        io.ctrlInfo.deqPtr.operation_flag
      )

      val s1SelectNext16BMatch = (s1SelectOH & s1Next16BMatchVec.asUInt).orR

      val s2SelectDataEntry   = RegEnable(s1SelectDataEntry, s1Valid)
      val s2SelectCtrlEntry   = RegEnable(s1SelectCtrlEntry, s1Valid)
      val s2DataInValid       = RegEnable(s1DataInvalid, s1Valid)
      val s2StrictMdpWait     = RegEnable(s1StrictMdpWait, s1Valid)
      val s2VaddrForward     = RegEnable(s1VaddrForward, s1Valid)
      val s2OverlapCandidateVec = RegEnable(s1OverlapCandidateVec, s1Valid)
      val s2SelectOH         = RegEnable(s1SelectOH, s1Valid)
      val s2LoadMaskEnd      = RegEnable(UIntToMask(MemorySize.CalculateSelectMask(s1LoadStart, s1LoadEnd), VLENB), s1Valid)
      val s2DataInvalidSqIdx = RegEnable(s1DataInvalidSqIdx, s1Valid)
      val s2LoadWaitStrict   = RegEnable(s1LoadWaitStrict, s1Valid)
      val s2LoadWaitBit      = RegEnable(s1LoadWaitBit, s1Valid)
      val s2WaitSqIdx        = RegEnable(s1WaitSqIdx, s1Valid)
      val s2OverlapMask      = RegEnable(s1OverlapMask, s1Valid)
      val s2WaitStrictSqIdx  = RegEnable(s1LoadSqIdx - 1.U, s1Valid)
      val s2MultiMatch       = RegEnable(s1MultiMatch, s1Valid)
      val s2LoadPaddr        = RegEnable(s1QueryPaddr, s1Valid)
      val s2UnalignQueueMatch = RegEnable(s1UnalignQueueMatch, s1Valid)
      val s2LoadStart        = RegEnable(s1LoadStart, s1Valid)
      val s2LoadEnd          = RegEnable(s1LoadEnd, s1Valid)
      val s2LoadInNext16B    = RegEnable(s1SelectNext16BMatch, s1Valid)
      val s2ForwardValid     = RegEnable(s1SelectOH.orR, s1Valid) // indicate whether forward is valid.
      val s2DeqPtr             = io.ctrlInfo.deqPtr
      val s2PhysicalQueueUpper = io.ctrlInfo.physicalQueueUpper
      val s2Valid              = RegNext(s1Valid)
      val s2MdpTargetRetired   = s2LoadWaitBit && s2WaitSqIdx.isBefore(s2DeqPtr)
      val s2MdpHitOutOfRange   = s2LoadWaitBit && s2WaitSqIdx.isNotBefore(s2PhysicalQueueUpper) &&
        !s2MdpTargetRetired
      val s2MdpHitInPhysical   = s2LoadWaitBit && s2WaitSqIdx.isNotBefore(s2DeqPtr) &&
        s2WaitSqIdx.isBefore(s2PhysicalQueueUpper)
      val s2PreciseMdpWait     = s2MdpHitInPhysical && !io.ctrlEntriesIn(s2WaitSqIdx.value).addrValid
      val s2NeedPreciseMdpWait = s2PreciseMdpWait || s2MdpHitOutOfRange
      // debug
      XSError(s1SelectOH.orR && !s1SelectCtrlEntry.addrValid && s1Valid, "forward select a invalid entry!\n")
      /*================================================== Stage 2 ===================================================*/

      // Data Generation Process:
      //     Original Store Data (byteStart=1, size=4B):
      //     +--------+--------+--------+--------+
      //     | 0x88   | 0x77   | 0x66   | 0x55   |  <- Memory (LE)
      //     +--------+--------+--------+--------+
      //       0x1004   0x1003   0x1002   0x1001
      //                                  ^^^^^^
      //                                    Store starts here
      //
      //
      //   Load at s2ByteSelectOffset=2 (loadStart=3, loadSize=1B):
      //     +--------+--------+--------+--------+
      //     | 0x66   | 0x55   | 0x88   | 0x77   |  <- rotateByteRight && ParallelLookUp
      //     +--------+--------+--------+--------+
      //                                  ^^^^
      //                                  Load needs this byte (0x77)

      val s2ByteSelectOffset    = s2LoadStart - s2SelectDataEntry.byteStart
      // Physical CAM result. It is intentionally computed for every queue
      // entry here; s2OverlapCandidateVec below restricts the comparison to
      // older, valid, overlapping stores from the original query.
      val s2PaddrMatchVec       = VecInit(io.dataEntriesIn.zip(io.ctrlEntriesIn).map { case (dataEntry, ctrlEntry) =>
        val storeIsCbo          = ctrlEntry.isCbo
        val same16BMatch        = dataEntry.paddr(PAddrBits - 1, VWordOffset) === s2LoadPaddr
        val next16BMatch        = ctrlEntry.cross16Byte && (dataEntry.paddr(PAddrBits - 1, VWordOffset) + 1.U) === s2LoadPaddr
        val sameLineMatch       = dataEntry.paddr(PAddrBits - 1, DCacheLineOffset) ===
          s2LoadPaddr(s2LoadPaddr.getWidth - 1, DCacheLineOffset - VWordOffset)

        same16BMatch || next16BMatch || (storeIsCbo && sameLineMatch)
      }).asUInt & s2OverlapCandidateVec

      val s2CboForwardFail      = s2SelectCtrlEntry.isCbo && !isCboZero(s2SelectDataEntry.cboType)

      // A virtual/physical CAM disagreement must cause replay.
      // Compare the masks only over the same older-store domain;
      // including younger or invalid queue entries would turn unrelated physical hits into replays.
      val s2PaddrNoMatch       = (s2PaddrMatchVec ^ s2VaddrForward).orR

      val s2SelectData         = (0 until VLENB).map(j =>
        j.U -> rotateByteRight(s2SelectDataEntry.data, j * 8)
      )
      val s2OutData            = ParallelLookUp(s2ByteSelectOffset, s2SelectData)

      val s2SelectMask         = (0 until VLENB).map(j =>
        j.U -> rotateByteRight(s2SelectDataEntry.byteMask, j)
      )
      val s2RotatedMask        = ParallelLookUp(s2ByteSelectOffset, s2SelectMask)
      // The byte rotation above is circular.  When the load starts after the
      // store, the useful part is the low portion of the rotated mask; when
      // it starts before the store, the useful part is the high portion.  The
      // other portion is data wrapped around from the opposite end of the
      // 16-byte word and must not be forwarded.
      // A right shift of an all-one mask directly gives the low portion with
      // length VLENB - offset, avoiding another subtract/decode chain here.
      val s2ForwardMaskBoundary = Fill(VLENB, true.B) >> s2ByteSelectOffset
      val s2ForwardMask        = Mux(
        s2LoadInNext16B || s2LoadStart >= s2SelectDataEntry.byteStart,
        s2ForwardMaskBoundary,
        ~s2ForwardMaskBoundary
      )
      val s2OutMask            = s2RotatedMask & s2ForwardMask & s2LoadMaskEnd

      val s2FullOverlap        = s2SelectDataEntry.byteStart <= s2LoadStart && s2SelectDataEntry.byteEnd >= s2LoadEnd
      // First condition: access extends beyond the lower log2Ceil(VLEN/8) bits.
      // Second condition: higher bits of the virtual address within the page offset are non-zero, indicating a potential cross-page access.
      val s2SafeForward        = !s2MultiMatch || s2FullOverlap

      //TODO: only use for 128-bit align forward, should revert when other forward source support rotate forward !!!!
      val s2FinalData          = s2OutData << (s2LoadStart * 8.U)
      val s2FinalMask          = s2OutMask << s2LoadStart

      val s1Resp = io.query(i).s1Resp
      val s2Resp = io.query(i).s2Resp
      s1Resp.valid := false.B //TODO: need it?
      s1Resp.bits := DontCare
//      s2Resp.bits.forwardData.zipWithIndex.map{case (sink, j) =>
//        sink := outData((j + 1) * 8 - 1, j * 8)}
//      s2Resp.bits.forwardMask.zipWithIndex.map{case (sink, j) =>
//        sink := outMask(j) && s2Valid} // TODO: FIX ME, when Resp.valid is false, do not use ByteMask!!
      s2Resp.bits.forwardData.zipWithIndex.map{case (sink, j) =>
        sink := s2FinalData((j + 1) * 8 - 1, j * 8)}
      s2Resp.bits.forwardMask.zipWithIndex.map{case (sink, j) =>
        sink := s2FinalMask(j) && s2ForwardValid} // TODO: FIX ME, when Resp.valid is false, do not use ByteMask!!
      s2Resp.bits.dataInvalid.valid := s2DataInValid && s2ForwardValid // select is valid
      s2Resp.bits.dataInvalid.bits  := s2DataInvalidSqIdx
      s2Resp.bits.addrInvalid.valid := Mux(s2LoadWaitStrict, s2StrictMdpWait, s2NeedPreciseMdpWait) // maby can't select a entry
      s2Resp.bits.addrInvalid.bits := Mux(s2LoadWaitStrict, s2WaitStrictSqIdx, s2WaitSqIdx)
      s2Resp.bits.forwardInvalid   := !s2SafeForward || s2CboForwardFail || s2UnalignQueueMatch // do not support cross page forward.
      s2Resp.bits.matchInvalid     := s2PaddrNoMatch && s2SafeForward // if multi match, let load replay.
      s2Resp.valid                 := s2Valid

      // Perf-only response fields
      val s2AgeMask = RegEnable(s1AgeMaskLow | s1AgeMaskHigh, s1Valid)
      val perfS2WaitStoreRetired = s2MdpTargetRetired
      val perfS2MdpHitVec = VecInit((0 until StoreQueuePhysicalSize).map(j =>
        s2MdpHitInPhysical && s2WaitSqIdx.value === j.U)).asUInt
      val perfS2MdpCandidate = Mux(s2LoadWaitStrict, s2AgeMask, s2AgeMask & perfS2MdpHitVec)
      val perfS2MdpSelectedAddrMatch = (perfS2MdpCandidate & s2OverlapMask & s2PaddrMatchVec &
        addrValidVec.asUInt & s2SelectOH).orR
      val perfS2MdpForwardMaskMatch = s2ForwardValid && s2FinalMask.orR

      s2Resp.bits.perfMdpAddrValid  := s2Valid && perfS2MdpCandidate.orR
      s2Resp.bits.perfMdpAddrStrict := s2LoadWaitStrict
      s2Resp.bits.perfMdpAddrHit    := perfS2MdpSelectedAddrMatch && perfS2MdpForwardMaskMatch
      s2Resp.bits.perfWaitStoreRetired := s2Valid && perfS2WaitStoreRetired

      if(debugEn) {
        dontTouch(io.query)
        dontTouch(s1OverlapMask)
        dontTouch(s1AgeMaskLow)
        dontTouch(s1AgeMaskHigh)
        dontTouch(s1CanForwardLow)
        dontTouch(s1CanForwardHigh)
        dontTouch(s1MultiMatch)
        dontTouch(s1SelectOH)
        dontTouch(s2OutMask)
        dontTouch(s2OutData)
        dontTouch(s2SafeForward)
        dontTouch(s2PaddrMatchVec)
        dontTouch(s2VaddrForward)
        dontTouch(s2OverlapCandidateVec)
        dontTouch(s1HasAddrInvalidVec)
        dontTouch(s2MdpHitOutOfRange)
      }
    }
  }

  /*
  * EnterSbufferQueue is a sequentially written data buffer for eliminating timing paths between the Sbuffer and StoreQueue.
  *
  * [NOTES]: Ideally, the n data at the StoreQueue head can be written into the Sbuffer, EnterSbufferQueue is a pipeline.
  *          However, when the sbuffer becomes unable to write the n data in a single cycle,
  *          the EnterSbufferQueue ensures that the n data are written into the Sbuffer in the correct order
  *          while they are in EnterSbufferQueue.
  *
  * The structure of StoreQueue write to Sbuffer are as shown below:
  *     +------------+                        +-------------------+
  *     | StoreQueue |                        |                   |
  *     +------------+                        |                   |
  *     |      .     |                        | EnterSbufferQueue |
  *     |      .     |                        |                   |
  *     |      .     |                        |                   |
  *     +------------+  [n = EnsbufferWidth]  +-------------------+               +-------------------+
  *     |   head n   | ---------------------->|      Entry n      | ------------> |                   |
  *     +------------+                        +-------------------+               |                   |
  *     |      .     |                        |         .         |               |                   |
  *     |      .     |                        |         .         |               |       Sbuffer     |
  *     |      .     |                        |         .         |               |                   |
  *     +------------+                        +-------------------+               |                   |
  *     |   head 0   |----------------------> |      Entry 0      | ------------> |                   |
  *     +------------+                        +-------------------+               +-------------------+
  * */
  private class EnterSbufferQueue(val param: ExeUnitParams)(implicit  p: Parameters) extends LSQModule {
    val io = IO(new Bundle {
      val fromDeqModule = Vec(EnsbufferWidth, Flipped(DecoupledIO(new WriteToSbufferReqEntry)))
      val toSbuffer     = new SbufferWriteIO
      val deqPtrMove    = Vec(EnsbufferWidth, Output(Bool()))
      val empty         = Output(Bool())
      val full          = Output(Bool())
      val freeCount     = Output(UInt(log2Ceil(EnsbufferWidth + 1).W))
    })
    def ToSbufferConnect(source: WriteToSbufferReqEntry, sink: DCacheWordReqWithVaddrAndPfFlag) = {
      sink          := WireInit(0.U.asTypeOf(new DCacheWordReqWithVaddrAndPfFlag)) // TODO: init here.
      sink.data     := source.data
      sink.mask     := source.mask
      sink.vaddr    := source.vaddr
      sink.wline    := source.wline
      sink.addr     := source.addr
      sink.vecValid := source.vecValid
      sink.prefetch := source.prefetch
      sink
    }

    private val enqWidth: Int  = io.fromDeqModule.length
    private val queueSize: Int = EnsbufferWidth

    private val entries    = Reg(Vec(queueSize, new WriteToSbufferReqEntry)) // no need to reset!
    private val allocated  = RegInit(VecInit(Seq.fill(queueSize)(false.B)))
    private val enqPtrVec  = RegInit(VecInit((0 until io.fromDeqModule.length).map(_.U.asTypeOf(new DataQueuePtr))))
    private val deqPtrVec  = RegInit(VecInit((0 until io.fromDeqModule.length).map(_.U.asTypeOf(new DataQueuePtr))))
    private val headEntry  = entries(deqPtrVec.head.value)

    private val empty      = enqPtrVec.head.value === deqPtrVec.head.value && enqPtrVec.head.flag === deqPtrVec.head.flag
    private val full       = enqPtrVec.head.value === deqPtrVec.head.value && enqPtrVec.head.flag =/= deqPtrVec.head.flag

    // enq
    private val canEnq    = io.fromDeqModule.map(_.fire)
    private val enqReq    = io.fromDeqModule.map(_.bits)

    enqPtrVec.zip(canEnq).zipWithIndex.map{case ((ptr, v), i) =>
      when(v) {
        entries(ptr.value) := enqReq(i)
      }
    }

    private val deqSameCycle   = WireInit(VecInit(Seq.fill(EnsbufferWidth)(false.B)))

    // if Sbuffer counsume i request, within the same cycle, i entries may enter new request.
    (0 until EnsbufferWidth).map {i =>
      deqSameCycle(i) := deqPtrVec.zipWithIndex.map{case (ptr, j) =>
        ptr.value === i.U && io.toSbuffer.req(j).fire
      }.reduce(_ || _)
    }

    /**
     * Update allocation status for each queue slot:
     *   - Enqueue sets allocated = true (higher priority)
     *   - Dequeue sets allocated = false (lower priority)
     *
     * Priority: Enqueue > Dequeue (allows same-cycle reuse)
     */
    (0 until queueSize).map{i =>
      val deqCancel = deqPtrVec.zipWithIndex.map{case (ptr, j) =>
        ptr.value === i.U && io.toSbuffer.req(j).fire
      }.reduce(_ || _)
      val enqSet    = enqPtrVec.zipWithIndex.map{case (ptr, j) =>
        ptr.value === i.U && io.fromDeqModule(j).fire
      }.reduce(_ || _)

      when(enqSet) { // enq has high priority.
        allocated(i) := true.B
      }.elsewhen(deqCancel) {
        allocated(i) := false.B
      }
    }

    //update enq pointer
    private val enqNum = PopCount(canEnq)
    enqPtrVec := VecInit(enqPtrVec.map(_ + enqNum))

    // deq
    private val doDeqNum = PopCount(io.toSbuffer.req.map(_.fire))
    deqPtrVec := VecInit(deqPtrVec.map(_ + doDeqNum))
    // When enqPtr.flag = 1, enqPtr.value = 0, deqPtr.flag=0, deqPtr.value = 0, the API '<'  fails to function correctly.
    XSError(enqPtrVec.head < deqPtrVec.head && !full, s"Something wrong in DataBufferQueue!\n")

    // connection
    for (i <- 0 until EnsbufferWidth) {
      // if port 0, it can be enter queue whenever possible. However, for other ports, enter queue requires that
      //  the port with the smaller sequencer number be ready.
      if(i == 0) {
        io.fromDeqModule(i).ready := !allocated(enqPtrVec(i).value) || deqSameCycle(enqPtrVec(i).value)
      }
      else {
        io.fromDeqModule(i).ready := (!allocated(enqPtrVec(i).value) || deqSameCycle(enqPtrVec(i).value)) && io.fromDeqModule(i - 1).ready
      }

    }

    for (i <- 0 until EnsbufferWidth) {
      ToSbufferConnect(entries(deqPtrVec(i).value), io.toSbuffer.req(i).bits)
      io.toSbuffer.req(i).valid := allocated(deqPtrVec(i).value)
      if(i > 0){
        XSError(io.toSbuffer.req(i).valid && !io.toSbuffer.req(i - 1).valid, s"low port is invalid, but ${i} port is valid!\n")
      }
    }

    io.freeCount := PopCount((~allocated.asUInt).asUInt)
    io.empty     := empty
    io.full      := full

    io.deqPtrMove.zipWithIndex.foreach{case (sink, i) =>
      sink := entries(deqPtrVec(i).value).deqPtrMove && io.toSbuffer.req(i).fire
    }

    if(debugEn) {
      dontTouch(deqSameCycle)
      dontTouch(enqPtrVec)
      dontTouch(deqPtrVec)
    }
  }

  private class DeqModule(val param: ExeUnitParams,
                          PhysicalQueuePtr: MultiFlagCircularQueuePtr[_]
                         )(implicit p: Parameters) extends LSQModule {
    val io = IO(new Bundle {
      val hartId           = Input(UInt(hartIdLen.W))
      //The head request of StoreQueue that will write to sbuffer. The rdataPtr point entries.
      val rdataDataEntries = Vec(EnsbufferWidth, Input(new SQDataEntryBundle))
      val rdataCtrlEntries = Vec(EnsbufferWidth, Input(new SQCtrlEntryBundle))
      //The head request of StoreQueue that will dequeue, The deqPtr point entries.
      val deqCtrlEntries  = Vec(EnsbufferWidth, Input(new SQCtrlEntryBundle))
      val deqDataEntries  = Vec(EnsbufferWidth, Input(new SQDataEntryBundle))

      val toUncacheBuffer = new UncacheWordIO
      val toDCache        = new ToCacheIO
      val toRob           = Output(new toRobIO)
      val writeToSbuffer  = new SbufferWriteIO
      val writeBack       = DecoupledIO(new MemToRob(param))
      val exceptionInfo   = ValidIO(new MemExceptionInfo)
      val sbufferCtrl     = new SbufferCtrlIO

      val deqPtrExtNext   = Output(Vec(EnsbufferWidth, new SqPtr))
      val rdataPtrMoveCnt  = Output(UInt(log2Ceil(EnsbufferWidth + 1).W))
      val sqDeqCnt        = Output(UInt(log2Ceil(EnsbufferWidth + 1).W))
      val rdataPtrExt     = Input(Vec(EnsbufferWidth, new SqPtr))
      val deqPtrExt       = Input(Vec(EnsbufferWidth, new SqPtr))
      val validCnt        = Input(UInt(log2Ceil(StoreQueueSize + 1).W))
      val fromVirtualStoreQueue = Flipped(new VirtualStoreQueueToPhysicalQueueIO(PhysicalQueuePtr))
      val fromUnalignQueue = Flipped(DecoupledIO(new Bundle {
        val paddr         = UInt(PAddrBits.W)
        val sqIdx         = new SqPtr
      }))
      val fromMmioQueue    = Flipped(DecoupledIO(new Bundle {
        val mmioMeta      = new MmioMetaBundle
        val sqIdx         = new SqPtr
        val isChannel1    = Bool()
      }))
      // for debug
      val diffStore       = Option.when(debugEn)(Flipped(new DiffStoreIO))
      // for perf
      val perfMmioBusy    = Output(Bool())
    })

    private object UncacheState extends ChiselEnum {
      val idle      = Value
      val sendReq   = Value
      val waitReqAck = Value // wait for idResp to make sure Uncache receives req
      val waitResp  = Value
      val writeback = Value
    }

    private object CboState extends ChiselEnum {
      val idle      = Value
      val writeZero = Value
      val flushSb   = Value
      val sendReq   = Value
      val waitResp  = Value
      val writeback = Value
    }

    private val dataQueue        = Module(new EnterSbufferQueue(param))

    private val dataEntries      = io.rdataDataEntries //The head request of StoreQueue that will write to sbuffer. The rdataPtr point entries.
    private val ctrlEntries      = io.rdataCtrlEntries
    private val deqCtrlEntries   = io.deqCtrlEntries //The deqPtr point entries
    private val deqDataEntries   = io.deqDataEntries
    private val headDataEntry    = dataEntries.head
    private val headCtrlEntry    = ctrlEntries.head
    private val headDeqPtr       = io.deqPtrExt.head
    private val headrdataPtr     = io.rdataPtrExt.head

    /*============================================ force write sbuffer ===============================================*/
    val ForceWriteUpper = Wire(UInt(log2Up(StoreQueuePhysicalSize + 1).W))
    ForceWriteUpper := Constantin.createRecord(s"ForceWriteUpper_${p(XSCoreParamsKey).HartId}", initValue = StoreQueueForceWriteSbufferUpper)
    val ForceWriteLower = Wire(UInt(log2Up(StoreQueuePhysicalSize + 1).W))
    ForceWriteLower := Constantin.createRecord(s"ForceWriteLower_${p(XSCoreParamsKey).HartId}", initValue = StoreQueueForceWriteSbufferLower)

    val valid_cnt = io.validCnt
    io.sbufferCtrl.req.forceWrite := RegNext(Mux(valid_cnt >= ForceWriteUpper,
      true.B,
      valid_cnt >= ForceWriteLower && io.sbufferCtrl.req.forceWrite),
      init = false.B)

    /*=========================================== Data and Mask Generate =============================================*/
    /**/

    private val outData        = Wire(Vec(EnsbufferWidth , UInt(VLEN.W)))
    private val outMask        = Wire(Vec(EnsbufferWidth , UInt((VLENB).W)))


    for (i <- 0 until EnsbufferWidth) {
      val selectOffset       = 0.U - dataEntries(i).vaddr(3, 0) // need to generate 0 align data and mask
      val selectData         = (0 until VLENB).map(j => // generate circular right shift byte data.
        j.U -> rotateByteRight(dataEntries(i).data, j * 8)
      )

      val byteMask           = dataEntries(i).byteMask
      val selectMsk          = (0 until VLENB).map(j => // generate circular right shift byte data.
        j.U -> rotateByteRight(byteMask, j)
      )

      outData(i)         := ParallelLookUp(selectOffset, selectData)
      outMask(i)         := ParallelLookUp(selectOffset, selectMsk)

    }

    // exception check
    private val hasHardwareError = RegInit(false.B)
    private val hasAccessFault   = RegInit(false.B)
    /*================================================================================================================*/
    /*================================================= CBO.FSM ======================================================*/
    /*                                           zero
    *                           + ----------------------------------- +
    *                           |                                     |
    *       clean/flush/inval   |                                     v
    *  idle ----------------> flushSb --> sednReq --> waitResp --> writeback
    *   |                       ^
    *   |   zero                |
    *   + -------> writeZero -- +
    * */
    /*================================================================================================================*/

    private val cboState: CboState.Type = RegInit(CboState.idle)
    private val cboStateNext: CboState.Type = WireInit(cboState)
    cboState := cboStateNext

    private val cboCanHandle = headCtrlEntry.allValid && !headCtrlEntry.hasException && headCtrlEntry.isCbo && headCtrlEntry.committed

    switch(cboState) {
      is(CboState.idle) {
        when(cboCanHandle) {
          cboStateNext := Mux(isCboZero(headDataEntry.cboType), CboState.writeZero, CboState.flushSb)
        }
      }
      is(CboState.writeZero) {
        when(dataQueue.io.fromDeqModule.head.fire) {
          cboStateNext := CboState.flushSb
        }
      }
      is(CboState.flushSb) {
        when(io.sbufferCtrl.resp.empty && dataQueue.io.empty) { // Ensure there are no in-flight request.
          cboStateNext := Mux(isCboZero(headDataEntry.cboType), CboState.writeback, CboState.sendReq)
        }
      }
      is(CboState.sendReq) {
        when(io.toDCache.req.fire) {
          cboStateNext := CboState.waitResp
        }
      }
      is(CboState.waitResp) {
        when(io.toDCache.resp.fire) {
          cboStateNext := CboState.writeback
        }
      }
      is(CboState.writeback) {
        when(io.writeBack.fire) {
          cboStateNext := CboState.idle
        }
      }
    }

    // cbo handle connection
    io.sbufferCtrl.req.flush     := cboState === CboState.flushSb

    io.toDCache.req.valid        := cboState === CboState.sendReq
    io.toDCache.req.bits.address := headDataEntry.paddr
    io.toDCache.req.bits.opcode  := headDataEntry.cboType
    io.toDCache.resp.ready       := cboState === CboState.waitResp

    /*================================================================================================================*/
    /*=============================================== MMIO/NC.FSM ====================================================*/
    /*
    *       + --------- +
    *       |    isNC   |
    *       v           |
    *     idel ---> sendReq ---> waitResp ---> writeback
    * */
    /*================================================================================================================*/
    private val uncacheState: UncacheState.Type = RegInit(UncacheState.idle)
    private val uncacheStateNext: UncacheState.Type = WireInit(uncacheState)
    uncacheState := uncacheStateNext

    private val isNC             = isPbmtNC(headDataEntry.memoryType)
    private val isMMIO           = isMmio(headDataEntry.memoryType) || isPbmtIO(headDataEntry.memoryType)
    private val isPBMTIO         = isPbmtIO(headDataEntry.memoryType)
    private val isMemoryRegion   = isMemory(headDataEntry.memoryType)
    private val uncacheCanHandle = !isCacheable(headDataEntry.memoryType) && !headCtrlEntry.isCbo &&
      headCtrlEntry.allValid && !headCtrlEntry.hasException && headCtrlEntry.committed
    private val mmioHeadMatch = io.fromMmioQueue.bits.sqIdx === headrdataPtr
    private val pendingSid = Reg(chiselTypeOf(io.toUncacheBuffer.idResp.bits.sid))
    private val isChannel1 = RegInit(false.B)

    switch(uncacheState) {
      is(UncacheState.idle) {
        when(uncacheCanHandle) {
          uncacheStateNext := UncacheState.sendReq
        }
      }
      is(UncacheState.sendReq) {
        when(io.toUncacheBuffer.req.fire) {
          isChannel1       := isMMIO && io.fromMmioQueue.bits.isChannel1
          uncacheStateNext := UncacheState.waitReqAck
        }
      }
      is(UncacheState.waitReqAck) {
        when(io.toUncacheBuffer.idResp.valid && !io.toUncacheBuffer.idResp.bits.is2lq) {
          assert(io.toUncacheBuffer.idResp.bits.mid === headrdataPtr.value, "rdataPtr mismatch with idResp")
          when(isNC) {
            uncacheStateNext := UncacheState.idle
          }.elsewhen(isChannel1) {
            pendingSid       := io.toUncacheBuffer.idResp.bits.sid
            uncacheStateNext := UncacheState.waitResp
          }.otherwise {
            uncacheStateNext := UncacheState.writeback
          }
        }
      }
      is(UncacheState.waitResp) {
        when(io.toUncacheBuffer.resp.fire && !io.toUncacheBuffer.resp.bits.is2lq && io.toUncacheBuffer.resp.bits.id === pendingSid){
          uncacheStateNext := UncacheState.writeback
        }
      }
      is(UncacheState.writeback) {
        when(io.writeBack.fire) {
          uncacheStateNext := UncacheState.idle
        }
      }
    }

    // requestor, to UncacheBuffer.
    private val brodenId = Wire(UInt(uncacheIdxBits.W))
    if(uncacheIdxBits > headrdataPtr.value.getWidth){
      brodenId := Cat(0.U((uncacheIdxBits - headrdataPtr.value.getWidth).W), headrdataPtr.value)
    }
    else {
      brodenId := headrdataPtr.value
    }
    io.toUncacheBuffer.req.valid              := uncacheState === UncacheState.sendReq && (!isMMIO || io.fromMmioQueue.valid && mmioHeadMatch)
    io.toUncacheBuffer.req.bits.cmd           := MemoryOpConstants.M_XWR
    io.toUncacheBuffer.req.bits.vaddr         := headDataEntry.vaddr
    io.toUncacheBuffer.req.bits.addr          := headDataEntry.paddr
    io.toUncacheBuffer.req.bits.data          := Mux(headDataEntry.vaddr(3), outData.head(VLEN - 1, 64), outData.head(63,0))
    io.toUncacheBuffer.req.bits.mask          := Mux(headDataEntry.vaddr(3), outMask.head(VLENB - 1 , 8), outMask.head(7,0))
    io.toUncacheBuffer.req.bits.robIdx        := io.fromVirtualStoreQueue.headRobIdx
    io.toUncacheBuffer.req.bits.memBackTypeMM := isMemoryRegion
    io.toUncacheBuffer.req.bits.nc            := isNC //TODO: remove it, why not use memBackTypeMM ?!
    io.toUncacheBuffer.req.bits.id            := brodenId

    io.fromMmioQueue.ready                    := uncacheState === UncacheState.sendReq && isMMIO && mmioHeadMatch && io.toUncacheBuffer.req.ready
    // resp
    io.toUncacheBuffer.resp.ready             := true.B
    io.toRob.mmioPrecommitAdvance             := isMMIO && uncacheState =/= UncacheState.writeback && uncacheStateNext === UncacheState.writeback

    //stout
    when(cboState === CboState.waitResp){
      hasHardwareError := io.toDCache.resp.fire && io.toDCache.resp.bits.corrupt
    }.elsewhen(cboState === CboState.writeback) {
      hasHardwareError := false.B
    }

    when(cboState === CboState.waitResp){
      hasAccessFault := io.toDCache.resp.fire && io.toDCache.resp.bits.denied
    }.elsewhen(cboState === CboState.writeback) {
      hasAccessFault := false.B
    }

    val writeBackValid = uncacheState === UncacheState.writeback || cboState === CboState.writeback
    val writeBackToRob = Wire(new MemToRob(staParams.head))
    writeBackToRob.robIdx := io.fromVirtualStoreQueue.headRobIdx
    writeBackToRob.exceptionVec.zeroInit()
    writeBackToRob.exceptionVec(hardwareError) := hasHardwareError
    writeBackToRob.exceptionVec(storeAccessFault) := hasAccessFault // override
    writeBackToRob.trigger.foreach(_ := DontCare)
    writeBackToRob.isRVC.foreach(_ := DontCare)
    writeBackToRob.sqIdx.foreach(_ := io.rdataPtrExt.head)
    // for difftest, ref will skip mmio store
    writeBackToRob.debugInfo := DontCare
    writeBackToRob.debugInfo.vaddr.foreach(_ := dataEntries.head.debugVaddr.get)
    writeBackToRob.debugInfo.paddr.foreach(_ := dataEntries.head.debugPaddr.get)
    writeBackToRob.debugInfo.isPerfCnt.foreach(_ := DontCare)
    writeBackToRob.debugInfo.debug_seqNum.foreach(_ := dataEntries.head.debugUop.get.debug_seqNum)
    writeBackToRob.debugInfo.perfDebugInfo.foreach(_ := dataEntries.head.debugUop.get.perfDebugInfo)
    writeBackToRob.debugInfo.isMMIO.foreach(_ := isMmio(dataEntries.head.memoryType) || isPbmtIO(dataEntries.head.memoryType))
    writeBackToRob.debugInfo.isNCIO.foreach(_ := isPbmtNC(dataEntries.head.memoryType))
    io.writeBack.valid := writeBackValid
    io.writeBack.bits := writeBackToRob

    io.exceptionInfo.valid             := writeBackValid
    io.exceptionInfo.bits.robIdx       := io.fromVirtualStoreQueue.headRobIdx
    io.exceptionInfo.bits.exceptionVec extendFrom writeBackToRob.exceptionVec
    // TODO: why not fullVaddr and why don't have gpaddr ?
    io.exceptionInfo.bits.vaddr        := dataEntries.head.vaddr
    io.exceptionInfo.bits.gpaddr       := 0.U.asTypeOf(io.exceptionInfo.bits.gpaddr)
    io.exceptionInfo.bits.isForVSnonLeafPTE := false.B
    io.exceptionInfo.bits.vaNeedExt    := true.B
    io.exceptionInfo.bits.uopIdx       := 0.U.asTypeOf(io.exceptionInfo.bits.uopIdx)
    io.exceptionInfo.bits.vl           := 0.U.asTypeOf(io.exceptionInfo.bits.vl)
    io.exceptionInfo.bits.vstart       := 0.U.asTypeOf(io.exceptionInfo.bits.vstart)
    io.exceptionInfo.bits.isHyper      := dataEntries.head.isHyper

    /*============================================ cacheable handle ==================================================*/
    /**
    * This section has three functions:
    * [1]. All aligned requestor will write to Sbuffer
    * [2]. All unaligned requestor will be splited, then write to Sbuffer
    * [3]. The cbo.zero will write zero to Sbuffer
    * */

    /*----------------------------------------------- Unalign Split --------------------------------------------------*/
    /* unalign write situation
    * [1]. effective bytes within 16B                  -----> shift to align with 16B
    *                                                    +--> cross Cacheline     --+
    *                                                    |                          v
    * [2]. effective bytes cross 16B, not cross page   --+    shift to align with 16B, split into two write request
    *                                                    |                          ^
    *                                                    +--> not cross Cacheline --+
    * [3]. effective bytes cross 16B, cross page       -----> shift to align with 16B, split into two write request
    *                                                          (second paddr is from Unalign Queue)
    *
    * The request of split will be write to Sbuffer through writeToSbuffer[0] and writeToSbuffer[1].
    */
    /*----------------------------------------------------------------------------------------------------------------*/

    private val unalignMask       = Wire(Vec(EnsbufferWidth , UInt((VLENB).W))) // select active bytes of split request
    private val writeSbufferData  = Wire(Vec(EnsbufferWidth , UInt(VLEN.W)))
    private val writeSbufferMask  = Wire(Vec(EnsbufferWidth , UInt((VLENB).W)))
    private val writeSbufferPaddr = Wire(Vec(EnsbufferWidth , UInt(PAddrBits.W)))
    private val writeSbufferVaddr = Wire(Vec(EnsbufferWidth , UInt(VAddrBits.W)))
    private val headCross16B      = headCtrlEntry.cross16Byte
    private val headIsCboZero     = headCtrlEntry.isCbo && isCboZero(headDataEntry.cboType)
    private val headCrossPage     = headrdataPtr === io.fromUnalignQueue.bits.sqIdx && io.fromUnalignQueue.valid

    // paddrHigh and vaddrHigh only for cross16Byte split
    private val paddrLow          = Cat(headDataEntry.paddr(headDataEntry.paddr.getWidth - 1, 4), 0.U(4.W))
    private val paddrHigh         = Cat(headDataEntry.paddr(headDataEntry.paddr.getWidth - 1, 4), 0.U(4.W)) + 16.U
    private val vaddrLow          = Cat(headDataEntry.vaddr(headDataEntry.vaddr.getWidth - 1, 4), 0.U(4.W))
    private val vaddrHigh         = Cat(headDataEntry.vaddr(headDataEntry.vaddr.getWidth - 1, 4), 0.U(4.W)) + 16.U

    for (i <- 0 until EnsbufferWidth) {
      unalignMask(i)         := Fill(VLENB, true.B) << dataEntries(i).vaddr(3, 0)
      // unalignWithin16Byte is for old unalign framework difftest, will be remove in the future.
      val unalignWithin16Byte = (if (debugEn) ctrlEntries(i).unalignWithin16Byte.get else false.B)
      if(i == 0) {
        writeSbufferData(i)  := outData(i)
        writeSbufferMask(i)  := outMask(i) & unalignMask(i)
        writeSbufferPaddr(i) := paddrLow
        writeSbufferVaddr(i) := vaddrLow
      } else if (i == 1) {
        writeSbufferData(i)  := Mux(headCross16B, outData(0), outData(i))
        writeSbufferMask(i)  := Mux(headCross16B, outMask(0) & (~unalignMask(0)).asUInt, outMask(i))
        writeSbufferPaddr(i) := Mux(headCrossPage,
          io.fromUnalignQueue.bits.paddr,
          Mux(headCross16B, paddrHigh, Cat(dataEntries(i).paddr(dataEntries(i).paddr.getWidth - 1, 4), 0.U(4.W))))
        // if unalign cross Page, it is must cross 16Byte
        writeSbufferVaddr(i) := Mux(headCross16B,
          vaddrHigh,
          Cat(dataEntries(i).vaddr(dataEntries(i).vaddr.getWidth - 1, 4), 0.U(4.W)))
      }
      else {
        writeSbufferData(i)  := outData(i)
        writeSbufferMask(i)  := outMask(i)
        writeSbufferPaddr(i) := Cat(dataEntries(i).paddr(dataEntries(i).paddr.getWidth - 1, 4), 0.U(4.W)) //align 128-bit
        writeSbufferVaddr(i) := Cat(dataEntries(i).vaddr(dataEntries(i).vaddr.getWidth - 1, 4), 0.U(4.W)) //align 128-bit
      }
    }

    /*---------------------------------------- Write to Sbuffer Interface --------------------------------------------*/
    private val writeSbufferWire = Wire(Vec(EnsbufferWidth, DecoupledIO(new WriteToSbufferReqEntry)))
    private val uncacheStall     = Wire(Vec(EnsbufferWidth, Bool()))
    private val unalignStall     = Wire(Vec(EnsbufferWidth, Bool()))
    private val cboStall         = Wire(Vec(EnsbufferWidth, Bool()))
    private val toSbufferValid   = Wire(Vec(EnsbufferWidth, Bool()))
    // cross16B will occupy two write port, so only need to use port 0 fire.
    private val cross16BDeqReg   = RegEnable(headCross16B, writeSbufferWire(0).fire)

    // when deq is MMIO/NC/CMO request, don't need to write sbuffer.
    for (i <- 0 until EnsbufferWidth) {
      val ctrlEntry = ctrlEntries(i)
      val dataEntry = dataEntries(i)

      if(i == 0) {
        uncacheStall(i) := !isCacheable(dataEntry.memoryType)
        // sq need to write zero to sbuffer && dataQueue is empty => write zero
        cboStall(i)     := ctrlEntry.isCbo && !(cboState === CboState.writeZero && dataQueue.io.empty)
      }
      else {
        uncacheStall(i) := !isCacheable(dataEntry.memoryType) || uncacheStall(i - 1)
        cboStall(i)     := ctrlEntry.isCbo || ctrlEntries(i - 1).isCbo || cboStall(i - 1)
      }
    }
    // generate to sbuffer valid
    /*
    * NOTE: [1] only two port of dataQueue is ready, the request of cross16B can write to dataQueue.
    *       [2] dataQueue.io.empty means dataQueue can enter two request at same time.
    *       [3] entry.committed contains entry.allocated && entry.allValid && !entry.hasException && isRobHead.
    */

    // toSbufferValid(0) use dataQueue.io.empty to judge unalign split valid, need to modify if  EnsbufferWifth > 2,
    // can use dataQueue.io.freeCount
    require(EnsbufferWidth == 2)

    for(i <- 0 until EnsbufferWidth) {
      val ctrlEntry = ctrlEntries(i)
      if(i == 0) {
        toSbufferValid(i) := !uncacheStall(i) && !cboStall(i) &&
          (!headCross16B || dataQueue.io.fromDeqModule(0).ready && dataQueue.io.fromDeqModule(1).ready) && // cross16B need 2 port ready
          !unalignStall(i) && ctrlEntry.committed && !ctrlEntry.vecInactive
        // [NOTE1]: entry.committed contains entry.allocated && entry.allValid && !entry.hasException && isRobHead.
        // [NOTE2]: here I use dataQueue.io.empty because EnsbufferWifth == 2, if EnsbufferWifth > 2, need to modify.

        unalignStall(i) := false.B // if first port is unalign, make it can write to sbuffer.
      }
      else if(i == 1) { // override port 1 to write second request of cross16B
        // Regarding writing to port 1's Sbuffer, only the following two scenarios permit writing:
        //  1. Port 0 write a unaligned request cross 16 bytes, preempting port 1's write port.
        //  2. Port 0 is ready, and the Sbuffer can process two write requests simultaneously.
        toSbufferValid(i) := !uncacheStall(i) && !cboStall(i) && !unalignStall(i) && ctrlEntry.committed && !ctrlEntry.vecInactive &&
          toSbufferValid(i - 1) || (headCross16B && toSbufferValid(0))
        // [NOTE]: entry.committed contains entry.allocated && entry.allValid && !entry.hasException && isRobHead.

        unalignStall(i) := ctrlEntry.cross16Byte && !headCross16B
      }
      else {
        toSbufferValid(i) := !uncacheStall(i) && !cboStall(i) && !unalignStall(i) && ctrlEntry.committed &&
          !ctrlEntry.vecInactive && toSbufferValid(i - 1)
        // [NOTE]: entry.committed contains entry.allocated && entry.allValid && !entry.hasException && isRobHead.

        unalignStall(i) := ctrlEntry.cross16Byte || headCross16B
      }
    }

    for(i <- 0 until EnsbufferWidth) {
      val port      = writeSbufferWire(i)
      val dataEntry = dataEntries(i)
      val ctrlEntry = ctrlEntries(i)

      port.bits.data     := writeSbufferData(i)
      port.bits.mask     := writeSbufferMask(i)
      port.bits.addr     := writeSbufferPaddr(i)
      port.bits.vaddr    := writeSbufferVaddr(i)

      port.bits.wline    := ctrlEntry.isCbo && isCboZero(dataEntry.cboType)
      port.bits.prefetch := dataEntry.prefetch
      port.bits.vecValid := true.B
      if (i == 0) {
        // if cross16B, only port 1 deqPtr move, else both port 0 and port 1 deqPtr move.
        // if is cbo.zero, shouldn't move Ptr when enter sbuffer.
        port.bits.deqPtrMove := !headCross16B && !headIsCboZero
      }
      else {
        port.bits.deqPtrMove := true.B
      }
      port.valid         := toSbufferValid(i)

      XSError(ctrlEntry.vecInactive && (ctrlEntry.addrValid || ctrlEntry.dataValid),
        s"inactive element should't have addrValid or dataValid! ${i}\n")
    }

    dataQueue.io.fromDeqModule.zip(writeSbufferWire).map{ case (sink, source) =>
      sink               <> source
    }

    io.writeToSbuffer    <> dataQueue.io.toSbuffer
    io.fromUnalignQueue.ready := headrdataPtr === io.fromUnalignQueue.bits.sqIdx && writeSbufferWire.head.fire

    /*============================================ deqPtr generate ===================================================*/
    /*
    * NOTE: A write request only contributes a SQ dequeue credit after it actually fires from EnterSbufferQueue to sbuffer.
    * deqPtr will move when [write to sbuffer / writeback / vector inactive element]
    * rdataPtr will move when [nc request fire / write to SQ2SBPipelineConnect_i / vector inactive element]
    * */
    /*
     * One credit represents one complete ordinary Store accepted by Sbuffer but not yet dequeued from SQ.
     * EnterSbufferQueue preserves the relative order of ordinary Stores, although NC/CBO/inactive entries
     * can intervene in SQ without passing through this FIFO. Credits therefore belong to the oldest
     * remaining ordinary Stores; a count is sufficient and no SQ index needs to be stored in the FIFO.
     *
     * dataQueue.io.deqPtrMove marks complete Stores, not individual fragments: a cross-16B Store produces
     * a credit only when its tail is accepted. CBO.zero produces no credit; its completion still requires
     * the CBO writeback after draining both the FIFO and Sbuffer.
     *
     * Unconsumed credits persist until the corresponding ordinary Stores dequeue. They can accumulate
     * beyond the FIFO depth, so the counter covers the physical SQ size. Redirects must not discard these
     * credits, since the completed FIFO requests belong to committed Stores.
     */
    private val sbufferCreditCount = RegInit(0.U(log2Ceil(StoreQueuePhysicalSize + 1).W))
    private val sbufferCreditIn = PopCount(dataQueue.io.deqPtrMove)
    private val deqUsesSbufferCredit = VecInit(deqCtrlEntries.zip(deqDataEntries).map { case (ctrl, data) =>
      isCacheable(data.memoryType) && !ctrl.isCbo && !ctrl.vecInactive
    })

    // deqCreditNeeded(i) counts ordinary Stores in slots [0, i], assuming the entire prefix dequeues.
    // For example, [ordinary, special] needs [1, 1] credits, while [special, ordinary] needs [0, 1].
    // Demand depends only on entry types, so all credit checks can run in parallel without waiting for
    // preceding dequeue decisions. The ready-prefix mask below rejects entries behind a blocked slot.
    // sbufferCreditReady(n) precomputes whether at least n registered credits are available.
    private val deqCreditNeeded = VecInit((0 until EnsbufferWidth).map { i =>
      PopCount(deqUsesSbufferCredit.take(i + 1))
    })
    private val sbufferCreditReady = VecInit((0 to EnsbufferWidth).map { count =>
      sbufferCreditCount >= count.U
    })
    private val deqReady = VecInit(deqCtrlEntries.zipWithIndex.map { case (ctrl, i) =>
      val finished = Mux(deqUsesSbufferCredit(i),
        sbufferCreditReady(deqCreditNeeded(i)),
        ctrl.handleFinish || ctrl.vecInactive)
      ctrl.committed && finished
    })

    // Only a continuous ready prefix may dequeue. Count credit consumption separately from dequeue count:
    // NC/MMIO/CBO and inactive entries may dequeue but consume no Sbuffer credit. For SQ [A, NC, B], if A
    // and B have completed, dequeuing [A, NC] consumes one of the two credits and retains the other for B.
    private val deqMask = VecInit((0 until EnsbufferWidth).map { i =>
      deqReady.take(i + 1).reduce(_ && _)
    })
    private val deqCount = PopCount(deqMask)
    private val sbufferCreditUsed = PopCount(deqMask.zip(deqUsesSbufferCredit).map { case (deq, usesCredit) =>
      deq && usesCredit
    })

    // Balance = previous credits + newly completed Stores - ordinary Stores dequeued this cycle.
    // Readiness uses only the previous registered balance: a handshake in cycle T becomes usable in T+1.
    // This replaces the old RegNext(deqPtrMove), preserving the one-cycle delay needed by forwarding;
    // bypassing sbufferCreditIn would retire entries too early, while delaying it again would add a cycle.
    private val sbufferCreditNext = (sbufferCreditCount +& sbufferCreditIn) - sbufferCreditUsed
    sbufferCreditCount := sbufferCreditNext
    XSError(sbufferCreditUsed > sbufferCreditCount, "Sbuffer dequeue credit underflow!\n")
    XSError(sbufferCreditNext > StoreQueuePhysicalSize.U, "Sbuffer dequeue credit overflow!\n")

    io.sqDeqCnt := deqCount
    io.deqPtrExtNext := io.deqPtrExt.map(_ + deqCount)

    // TODO: cbo.zereo shouldn't write zero to sbuffer, it should be managed by next level cache.
    private val pipelineConnectFireNum = Mux(headIsCboZero, 0.U,
      Mux(headCross16B,
        Cat(writeSbufferWire.head.fire, 0.U),
        Cat(writeSbufferWire.map(_.fire))))
    // nc/mmio/cbo deq
    val ncMove = uncacheState === UncacheState.waitReqAck && io.toUncacheBuffer.idResp.valid &&
      io.toUncacheBuffer.idResp.bits.nc && !io.toUncacheBuffer.idResp.bits.is2lq
    private val otherMove = ncMove || io.writeBack.fire

    // [NOTE]: when point a inactive entry, move pointer.
    private val rdataPtrVectorInactiveValid = WireInit(VecInit(Seq.fill(EnsbufferWidth)(false.B)))

    ctrlEntries.zip(dataEntries).zipWithIndex.map{case ((ctrl, data), i) =>
      rdataPtrVectorInactiveValid(i) := ctrl.committed && dataQueue.io.empty && ctrl.vecInactive
    }

    private val rdataPtrVectorInactiveMove = Cat(rdataPtrVectorInactiveValid.zipWithIndex.map{case (v, i) =>
      if(i == 0) v
      else v && (rdataPtrVectorInactiveValid(i - 1) || pipelineConnectFireNum(i - 1).asBool)
    })

    private val rdataMoveCnt = Cat(pipelineConnectFireNum, rdataPtrVectorInactiveMove, otherMove)

    io.rdataPtrMoveCnt        := PopCount(rdataMoveCnt)

    /*============================================ other connection ==================================================*/
    io.perfMmioBusy   := uncacheState =/= UncacheState.idle
    io.toRob.mmioBusy := uncacheState =/= UncacheState.idle
    io.sbufferCtrl.req.physicalStoreQueueFull := valid_cnt === StoreQueuePhysicalSize.U

    if(debugEn) {
      val deqCanDoCbo = deqCtrlEntries.head.allValid && !deqCtrlEntries.head.hasException && deqCtrlEntries.head.isCbo
      val diffStore = io.diffStore.get
      // commit cbo.inval to difftest
      val cmoInvalEvent = DifftestModule(new DiffCMOInvalEvent)
      cmoInvalEvent.coreid := io.hartId
      cmoInvalEvent.valid  := io.writeBack.fire && deqCanDoCbo && isCboInval(deqDataEntries.head.cboType)
      cmoInvalEvent.addr   := deqDataEntries.head.paddr

      // DiffStoreEvent happens when rdataPtr moves.
      // That is, pmsStore enter dataBuffer or ncStore enter Ubuffer
      (0 until EnsbufferWidth).foreach { i =>
        // when i = 0, the sqPtr is rdataPtr(0), which is rdataPtrExt(0), so it applies to NC as well.
        val ptr = io.rdataPtrExt(i).value
          if(i == 1) {
            val selectedUop = Mux(headCross16B, dataEntries.head.debugUop.get, dataEntries(i).debugUop.get)
            val selectedVaddr = Mux(headCross16B, dataEntries.head.vaddr, dataEntries(i).vaddr)
            diffStore.diffInfo(i).uop                     := selectedUop
            diffStore.diffInfo(i).start                   := Mux(headCross16B, dataEntries.head.debugVecUnalignedStart.get, dataEntries(i).debugVecUnalignedStart.get)
            val eew = LSUOpType.vecElemSize(selectedUop.fuOpType)
            diffStore.diffInfo(i).offset                  := MuxLookup(eew, 0.U(log2Up(XLEN).W))(Seq(
              0.U -> 0.U,
              1.U -> selectedVaddr(0),
              2.U -> selectedVaddr(1, 0),
              3.U -> selectedVaddr(2, 0)
            ))
          }
          else {
            diffStore.diffInfo(i).uop                     := dataEntries(i).debugUop.get
            diffStore.diffInfo(i).start                   := dataEntries(i).debugVecUnalignedStart.get
            val eew = LSUOpType.vecElemSize(dataEntries(i).debugUop.get.fuOpType)
            diffStore.diffInfo(i).offset                  := MuxLookup(eew, 0.U(log2Up(XLEN).W))(Seq(
              0.U -> 0.U,
              1.U -> dataEntries(i).vaddr(0),
              2.U -> dataEntries(i).vaddr(1, 0),
              3.U -> dataEntries(i).vaddr(2, 0)
            ))
          }

          diffStore.cacheableStore(i).valid               := writeSbufferWire(i).fire
          diffStore.cacheableStore(i).bits.addr           := writeSbufferWire(i).bits.addr
          diffStore.cacheableStore(i).bits.data           := writeSbufferWire(i).bits.data
          diffStore.cacheableStore(i).bits.mask           := writeSbufferWire(i).bits.mask
          diffStore.cacheableStore(i).bits.wline          := writeSbufferWire(i).bits.wline
          diffStore.cacheableStore(i).bits.vecValid       := writeSbufferWire(i).bits.vecValid
      }
      diffStore.ncStore.valid := io.toUncacheBuffer.req.fire && io.toUncacheBuffer.req.bits.nc
      diffStore.ncStore.bits := io.toUncacheBuffer.req.bits

      XSError(io.toUncacheBuffer.req.fire && io.toUncacheBuffer.req.bits.nc && headCross16B, "NC request should not cross 16B!\n")
      (1 until EnsbufferWidth).foreach(i => when(io.writeToSbuffer.req(i).fire) { assert(io.writeToSbuffer.req(i - 1).fire) })
    }

    /*=============================================== debug dontTouch =================================================*/
    if(debugEn) {
      dontTouch(toSbufferValid)
      dontTouch(writeSbufferData)
      dontTouch(writeSbufferMask)
      dontTouch(writeSbufferPaddr)
      dontTouch(writeSbufferVaddr)
      dontTouch(unalignMask)
      dontTouch(deqCount)
      dontTouch(outMask)
      dontTouch(outData)
      dontTouch(writeSbufferWire)
      dontTouch(sbufferCreditCount)
      dontTouch(sbufferCreditIn)
      dontTouch(sbufferCreditUsed)
      dontTouch(sbufferCreditReady)
      dontTouch(deqUsesSbufferCredit)
      dontTouch(deqCreditNeeded)
      dontTouch(deqReady)
      dontTouch(deqMask)
      dontTouch(rdataPtrVectorInactiveValid)
      dontTouch(rdataPtrVectorInactiveMove)
    }
  }
  /*==================================================================================================================*/
  /* UnalignQueue will save the second physical address of the oldest SQUnalignQueueSize crossPage unaligned requests.*/
  private class UnalignQueue(val param: ExeUnitParams)(implicit p: Parameters) extends LSQModule {
    val io = IO(new Bundle {
      val redirect       = Flipped(ValidIO(new SqPtr))
      val fromStaS1      = Vec(StorePipelineWidth, Flipped(DecoupledIO(new UnalignQueueIO)))
      val fromSQ = new Bundle {
        val addrReadyPtr = Input(new SqPtr)
      }
      val toDeqModule = DecoupledIO(new Bundle {
        val paddr        = UInt(PAddrBits.W)
        val sqIdx        = new SqPtr
      })
      val forwardEntries = Vec(SQUnalignQueueSize, Output(new UnalignQueueForwardEntry))
      val forwardValid   = Vec(SQUnalignQueueSize, Output(Bool()))
    })
    private val enqWidth: Int  = io.fromStaS1.length
    private val queueSize: Int = SQUnalignQueueSize

    private val entries    = Reg(Vec(queueSize, new UnalignBufferEntry())) // no need to reset!
    private val allocated  = RegInit(VecInit(Seq.fill(queueSize)(false.B)))
    private val enqPtr     = RegInit(0.U.asTypeOf(new UqPtr))
    private val deqPtr     = RegInit(0.U.asTypeOf(new UqPtr))
    private val needCancel = WireInit(VecInit(Seq.fill(queueSize)(false.B)))

    private val headEntry  = entries(deqPtr.value)

    private val empty      = enqPtr.value === deqPtr.value && enqPtr.flag === deqPtr.flag
    private val full       = enqPtr.value === deqPtr.value && enqPtr.flag =/= deqPtr.flag

    // enq
    private val canEnq     = io.fromStaS1.map{case port => port.fire} // one-hot, only second request of the unaligned need to enter.
    private val doEnq      = canEnq.reduce(_ || _)
    private val doEnqReq   = Mux1H(canEnq, io.fromStaS1.map(_.bits))

    when(doEnq) {
      entries(enqPtr.value).paddrHigh  := doEnqReq.paddr(PAddrBits - 1, PageOffsetWidth)
      entries(enqPtr.value).sqIdx      := doEnqReq.sqIdx

      if(debugEn) {
        entries(enqPtr.value).debugRobIdx     := doEnqReq.robIdx // for debug
        dontTouch(doEnqReq.robIdx)
      }
    }

    (0 until queueSize).map{i =>
      val deqCancel = i.U === deqPtr.value && io.toDeqModule.fire
      when(needCancel(i) || deqCancel) { // when redirect, unalignQueue not allow enqueue.
        allocated(i) := false.B
      }.elsewhen((i.U === enqPtr.value) && doEnq){
        allocated(i) := true.B
      }
    }

    // update pointer
    needCancel.zipWithIndex.map{case (sink, i) =>
      sink := entries(i).sqIdx.needFlush(io.redirect) && allocated(i)
    }

    private val redirectCount = PopCount(needCancel)

    when(io.redirect.valid) {
      enqPtr := enqPtr - redirectCount
    }.otherwise {
      when(doEnq) {
        enqPtr := enqPtr + 1.U
      }
    }

    when(io.toDeqModule.fire) {
      deqPtr := deqPtr + 1.U
    }
    // When enqPtr.flag = 1, enqPtr.value = 0, deqPtr.flag=0, deqPtr.value = 0, the API '<'  fails to function correctly.
    XSError(enqPtr < deqPtr && !full, s"Something wrong in UnalignQueue!\n")
    // connection
    io.toDeqModule.bits.paddr := headEntry.paddr
    io.toDeqModule.bits.sqIdx := headEntry.sqIdx
    io.toDeqModule.valid      := !empty
    io.forwardEntries.zip(entries).foreach { case (sink, source) =>
      sink.paddr := source.paddr
      sink.sqIdx := source.sqIdx
    }
    io.forwardValid := allocated

    io.fromStaS1.map{case sink =>
      sink.ready := !full && io.fromSQ.addrReadyPtr === sink.bits.sqIdx && !io.redirect.valid
    }

  }
  /*==================================================================================================================*/
  /* MmioQueue will save mmio channel, IO region and order.*/
  private class MmioQueue(val param: ExeUnitParams)(implicit p: Parameters) extends LSQModule {
    val io = IO(new Bundle {
      val redirect       = Flipped(ValidIO(new SqPtr))
      val mmioPrecommitPtr = Input(new RobPtr)
      val fromStaS2      = Vec(StorePipelineWidth, Flipped(DecoupledIO(new StoreMmioQueueIO)))
      val fromSQ = new Bundle {
        val addrReadyPtr = Input(new SqPtr)
      }
      val activeMmioScan = new ActiveMmioScanIO
      val toDeqModule    = DecoupledIO(new Bundle {
        val mmioMeta       = new MmioMetaBundle
        val sqIdx          = new SqPtr
        val isChannel1     = Bool()
      })
    })
    private val enqWidth: Int  = io.fromStaS2.length
    private val queueSize: Int = SQMmioQueueSize

    private val entries    = Reg(Vec(queueSize, new MmioBufferEntry())) // no need to reset!
    private val allocated  = RegInit(VecInit(Seq.fill(queueSize)(false.B)))
    private val enqPtr     = RegInit(0.U.asTypeOf(new MmioPtr))
    private val deqPtr     = RegInit(0.U.asTypeOf(new MmioPtr))
    private val needCancel = WireInit(VecInit(Seq.fill(queueSize)(false.B)))

    private val headEntry  = entries(deqPtr.value)

    private val empty      = enqPtr.value === deqPtr.value && enqPtr.flag === deqPtr.flag
    private val full       = enqPtr.value === deqPtr.value && enqPtr.flag =/= deqPtr.flag

    // enq
    private val canEnq     = io.fromStaS2.map{case port => port.fire} // one-hot
    private val doEnq      = canEnq.reduce(_ || _)
    private val doEnqReq   = Mux1H(canEnq, io.fromStaS2.map(_.bits))
    private val activeMmioEmpty = io.activeMmioScan.empty

    when(doEnq) {
      entries(enqPtr.value).mmioMeta := doEnqReq.mmioMeta
      entries(enqPtr.value).robIdx   := doEnqReq.robIdx
      entries(enqPtr.value).sqIdx    := doEnqReq.sqIdx
    }

    (0 until queueSize).map{i =>
      val deqCancel = i.U === deqPtr.value && io.toDeqModule.fire
      when(needCancel(i) || deqCancel) { // when redirect, MmioQueue not allow enqueue.
        allocated(i) := false.B
      }.elsewhen((i.U === enqPtr.value) && doEnq){
        allocated(i) := true.B
      }
    }

    // update pointer
    needCancel.zipWithIndex.map{case (sink, i) =>
      sink := entries(i).sqIdx.needFlush(io.redirect) && allocated(i)
    }

    private val redirectCount = PopCount(needCancel)

    when(io.redirect.valid) {
      enqPtr := enqPtr - redirectCount
    }.otherwise {
      when(doEnq) {
        enqPtr := enqPtr + 1.U
      }
    }

    when(io.toDeqModule.fire) {
      deqPtr := deqPtr + 1.U
    }
    // When enqPtr.flag = 1, enqPtr.value = 0, deqPtr.flag=0, deqPtr.value = 0, the API '<'  fails to function correctly.
    XSError(enqPtr < deqPtr && !full, s"Something wrong in MmioQueue!\n")

    private val isChannel1 = headEntry.mmioMeta.order && headEntry.mmioMeta.channel === 1.U
    private val scanPending = RegInit(false.B)
    private val mmioGranted = RegInit(false.B)
    private val headValid = !empty && allocated(deqPtr.value)
    private val headCancel = needCancel(deqPtr.value)
    private val setGrant = io.activeMmioScan.resp.fire && io.activeMmioScan.resp.bits.mmioCanSend

    private val canScan = !empty && allocated(deqPtr.value) && !needCancel(deqPtr.value) &&
                          headEntry.robIdx === io.mmioPrecommitPtr && !scanPending && !mmioGranted && (
                          !isChannel1 ||
                          activeMmioEmpty)

    when (io.activeMmioScan.req.fire) {
      scanPending := true.B
    }.elsewhen (io.activeMmioScan.resp.fire) {
      scanPending := false.B
    }

    when (io.toDeqModule.fire || needCancel(deqPtr.value)) {
      mmioGranted := false.B
    }.elsewhen (setGrant) {
      mmioGranted := true.B
    }

    when(io.activeMmioScan.resp.fire && scanPending && !empty && allocated(deqPtr.value) && !needCancel(deqPtr.value)) {
      assert(io.activeMmioScan.resp.bits.robIdx === headEntry.robIdx, "activeMmioScan mismatch with headEntry")
    }
    // connection
    io.activeMmioScan.req.bits.mmioMeta     := headEntry.mmioMeta
    io.activeMmioScan.req.bits.robIdx       := headEntry.robIdx
    io.activeMmioScan.req.bits.isLoad       := false.B
    io.activeMmioScan.req.valid             := canScan
    io.activeMmioScan.resp.ready            := true.B

    io.toDeqModule.bits.mmioMeta                  := headEntry.mmioMeta
    io.toDeqModule.bits.sqIdx                     := headEntry.sqIdx
    io.toDeqModule.bits.isChannel1                := isChannel1
    io.toDeqModule.valid                          := !empty && allocated(deqPtr.value) && !needCancel(deqPtr.value) && mmioGranted
    io.fromStaS2.map{case sink =>
      sink.ready := !full && io.fromSQ.addrReadyPtr === sink.bits.sqIdx && !io.redirect.valid
    }
  }

  val io = IO(new PhysicalStoreQueueIO(param))
  println("PhysicalStoreQueue: size:" + StoreQueuePhysicalSize)

  // entries define
  val dataEntries        = Reg(Vec(StoreQueuePhysicalSize, new SQDataEntryBundle())) // no need to reset
  val ctrlEntries        = RegInit(VecInit(Seq.fill(StoreQueuePhysicalSize)(0.U.asTypeOf(new SQCtrlEntryBundle)))) // need to reset

  // ptr define
  // when io.writeToSbuffer_i.fire or writeback.fire, deqPtr will move.
  //
  // It should be noted that the deqPtr move is a store request at the end of the store queue lifecycle,
  // whereas the rdataPtr move is not.
  //
  val deqPtrExt          = RegInit(VecInit((0 until EnsbufferWidth).map(_.U.asTypeOf(new SqPtr))))
  // Because deq need multi cycle, use rdataPtr to read and split next EnsbufferWidth entries.
  // when
  // 1. head[Ctrl & Data]entries write to pipeline that between StoreQueue and Sbuffer.
  // 2. nc send to uncacheBuffer.
  // it will be move.
  //
  // rdataPtr may be equal to deqPtr when [MMIO/CBO].
  val rdataPtrExt        = RegInit(VecInit((0 until EnsbufferWidth).map(_.U.asTypeOf(new SqPtr))))
  val commitPtrExt       = RegInit(VecInit((0 until PhysicalStoreQueueCommitSize).map(_.U.asTypeOf(new SqPtr))))
  val addrReadyPtr       = RegInit(0.U.asTypeOf(new SqPtr))
  val dataReadyPtr       = RegInit(0.U.asTypeOf(new SqPtr))
  // physical storequeue don't need enqPtr
  protected val enqPtr   = io.fromVirtualStoreQueue.physicalQueueEnqPtr.asInstanceOf[SqPtr]

  val validPtr           = Mux(addrReadyPtr.isBefore(dataReadyPtr), dataReadyPtr, addrReadyPtr)
  val validCount         = validPtr.distanceBetween(deqPtrExt.head)
  val virtualValidCount  = enqPtr.distanceBetween(deqPtrExt.head)
  val allowEnqueue       = RegNext(virtualValidCount) <= StoreQueueSize.U
  val needCancel         = Wire(Vec(StoreQueuePhysicalSize, Bool()))

  // the means of `head` is the next request that StoreQueue need to process.
  val rdataDataEntries    = rdataPtrExt.map{ case ptr =>
    dataEntries(ptr.value)
  }
  val rdataCtrlEntries    = rdataPtrExt.map{ case ptr =>
    ctrlEntries(ptr.value)
  }
  val deqCtrlEntries      = deqPtrExt.map{ case ptr =>
    ctrlEntries(ptr.value)
  }
  val deqDataEntries      = deqPtrExt.map{ case ptr =>
    dataEntries(ptr.value)
  }

  /*========================================== Module define & connection ============================================*/
  // use `private` to limit module connection within this module.

  private val forwardModule         = Module(new ForwardModule(param))
  private val deqModule             = Module(new DeqModule(param, new SqPtr))
  private val unalignQueue          = Module(new UnalignQueue(param))
  private val mmioQueue             = Module(new MmioQueue(param))

  val deqPtrExtNext = deqModule.io.deqPtrExtNext
  val sqDeqCnt      = deqModule.io.sqDeqCnt
  val mmioBusy      = deqModule.io.perfMmioBusy
  val diffStore     = deqModule.io.diffStore
  val rdataMoveCnt  = deqModule.io.rdataPtrMoveCnt
  val physicalQueueUpper = RegNext(deqPtrExtNext.head + StoreQueuePhysicalSize.U) // maybe have timing issue.

  // forward connection
  forwardModule.io.query           <> io.forward
  forwardModule.io.ctrlInfo.deqPtr := deqPtrExt.head
  forwardModule.io.ctrlInfo.physicalQueueUpper := physicalQueueUpper
  forwardModule.io.unalignEntriesIn.zip(unalignQueue.io.forwardEntries).foreach { case (sink, source) =>
    sink := source
  }
  forwardModule.io.unalignValidIn := unalignQueue.io.forwardValid
  dataEntries.zip(forwardModule.io.dataEntriesIn).foreach{ case (source, sink) =>
    sink := source
  }
  ctrlEntries.zip(forwardModule.io.ctrlEntriesIn).foreach { case (source, sink) =>
    sink := source
  }

  // deqModule connection
  deqModule.io.rdataCtrlEntries.zip(rdataCtrlEntries).foreach{ case (sink, source) =>
    sink := source
  }
  deqModule.io.rdataDataEntries.zip(rdataDataEntries).foreach{ case (sink, source) =>
    sink := source
  }
  deqModule.io.deqCtrlEntries.zip(deqCtrlEntries).foreach{ case (sink, source) =>
    sink := source
  }
  deqModule.io.deqDataEntries.zip(deqDataEntries).foreach{ case (sink, source) =>
    sink := source
  }
  deqModule.io.toUncacheBuffer  <> io.toUncacheBuffer
  deqModule.io.toDCache         <> io.toDCache
  deqModule.io.fromVirtualStoreQueue <> io.fromVirtualStoreQueue
  deqModule.io.toRob            <> io.toRob
  deqModule.io.writeToSbuffer   <> io.writeToSbuffer
  deqModule.io.hartId           := io.hartId
  io.writeBack                  <> deqModule.io.writeBack
  io.sbufferCtrl                <> deqModule.io.sbufferCtrl
  deqModule.io.fromUnalignQueue <> unalignQueue.io.toDeqModule
  deqModule.io.deqPtrExt        := deqPtrExt
  deqModule.io.rdataPtrExt      := rdataPtrExt
  deqModule.io.validCnt         := virtualValidCount
  io.exceptionInfo              := deqModule.io.exceptionInfo
  deqModule.io.fromMmioQueue    <> mmioQueue.io.toDeqModule
  io.activeMmioScan             <> mmioQueue.io.activeMmioScan

  // unalignQueue connection
  unalignQueue.io.redirect            := io.fromVirtualStoreQueue.redirectPtr
  unalignQueue.io.fromSQ.addrReadyPtr := addrReadyPtr
  unalignQueue.io.fromStaS1.zip(io.fromStoreUnit.unalignQueueReq).map{case (sink, source) =>
    sink <> source
  }

  // mmioQueue connection
  mmioQueue.io.redirect            := io.fromVirtualStoreQueue.redirectPtr
  mmioQueue.io.fromSQ.addrReadyPtr := addrReadyPtr
  mmioQueue.io.fromStaS2.zip(io.fromStoreUnit.mmioQueueReq).map{case (sink, source) =>
    sink <> source
  }
  mmioQueue.io.mmioPrecommitPtr    := io.mmioPrecommitPtr
}


class PhysicalStoreQueue(implicit p: Parameters) extends PhysicalStoreQueueBase with HasPerfEvents {

  private val virtualStoreQueueRedirect = GatedRegNext(io.fromVirtualStoreQueue.redirectPtr.asInstanceOf[Valid[SqPtr]])
  private val virtualStoreQueuePreCommitPtr = GatedRegNext(io.fromVirtualStoreQueue.preCommitPtr.asInstanceOf[Valid[SqPtr]])
  private val virtualStoreQueueRetiredPtr = GatedRegNext(io.fromVirtualStoreQueue.retiredPtr.asInstanceOf[SqPtr])

  // for set addrValid and dataValid to false
  val redirectNeedClean        = virtualStoreQueueRedirect.valid && physicalQueueUpper.isAfter(virtualStoreQueueRedirect.bits)
  val redirectKeepRangeStart   = deqPtrExt.head.value
  val redirectKeepRangeEnd     = virtualStoreQueueRedirect.bits.value

  for(i <- 0 until StoreQueuePhysicalSize) {

    // dequeue cancel
    val deqCancel = VecInit(deqPtrExt.zipWithIndex.map{case (ptr, j) =>
      ptr.value === i.U && sqDeqCnt > j.U
    }).asUInt.orR

    // Keep entries in [deqPtrExt.head, virtualStoreQueueRedirect.bits); cancel entries outside that range.
    val entryInRedirectKeepRange = Mux(
      redirectKeepRangeEnd < redirectKeepRangeStart,
      i.U >= redirectKeepRangeStart || i.U < redirectKeepRangeEnd,
      i.U >= redirectKeepRangeStart && i.U < redirectKeepRangeEnd
    )
    needCancel(i) := redirectNeedClean && !entryInRedirectKeepRange
    val ncFinish = io.toUncacheBuffer.idResp.valid && !io.toUncacheBuffer.idResp.bits.is2lq && isPbmtNC(dataEntries(i).memoryType)
    val handleFinishSet = rdataPtrExt.head.value === i.U && (io.writeBack.fire || ncFinish)

    /*================================================================================================================*/
    /*=============================================== sta ctrl =======================================================*/
    /*================================================================================================================*/
    /**
     *                                allocate entry when sta finish.
     *
     * In storeUnit stage 1, paddr is ready                --> set addrValid
     *                       unalign check is ready        --> set unaligned, cross16Byte
     * In storeUnit stage 2, PMP/PMA check result is ready --> set hasException, memoryType
     *                       dcache resp is ready          --> set prefetch
     * */

    /*======================================== staIn [sta Stage 1] ===================================================*/

    val staValidSetVec = VecInit(io.fromStoreUnit.storeAddrIn.map{case port =>
      val index        = port.bits.uop.sqIdx.value
      val setValid     = index === i.U && port.fire && !needCancel(i)
      setValid
    }) // one-hot select vec

    val selectBits     = Mux1H(staValidSetVec, io.fromStoreUnit.storeAddrIn.map(_.bits))

    val staSetValid    = staValidSetVec.reduce(_ || _)
    val addrValidSet   = io.fromStoreUnit.storeAddrIn.zipWithIndex.map { case (port, j) =>
      port.bits.isLastRequest && !port.bits.tlbMiss && staValidSetVec(j)
    }.reduce(_ || _)
    val cross16ByteSet = io.fromStoreUnit.storeAddrIn.zipWithIndex.map { case (port, j) =>
      port.bits.isUnalign && port.bits.cross16Byte && staValidSetVec(j)
    }.reduce(_ || _)
    val cboSetVec = io.fromStoreUnit.storeAddrIn.zipWithIndex.map { case (port, j) =>
      LSUOpType.isCboAll(port.bits.uop.fuOpType) && staValidSetVec(j)
    }
    val isCboSet = cboSetVec.reduce(_ || _)
    val isHyperSet = io.fromStoreUnit.storeAddrIn.zipWithIndex.map { case (port, j) =>
      port.bits.isHyper && staValidSetVec(j)
    }.reduce(_ || _)

    when(staSetValid) {
      ctrlEntries(i).addrValid    := addrValidSet // need hasException?
    }.elsewhen(deqCancel || needCancel(i)) {
      ctrlEntries(i).addrValid    := false.B
    }

    when(staSetValid) { // no need to clean when deq or cancel, because it will be set when set addrValid
      ctrlEntries(i).cross16Byte  := cross16ByteSet
      ctrlEntries(i).isCbo        := isCboSet
    } // don't need to set false for low power, it will be set every instruction.

    when(staSetValid) {
      ctrlEntries(i).handleFinish := false.B
    }.elsewhen(handleFinishSet) {
      ctrlEntries(i).handleFinish := true.B
    }

    when(staSetValid) {
      connectSamePort(dataEntries(i).uop, selectBits.uop)
    }

    io.fromStoreUnit.storeAddrIn.zipWithIndex.map{case (port, j) =>
      val index         = port.bits.uop.sqIdx.value
      val setValid      = cboSetVec(j)
      when(setValid) {
        dataEntries(i).cboType   := Mux1H(List(
          LSUOpType.isCboClean(port.bits.uop.fuOpType) -> CboType.clean,
          LSUOpType.isCboFlush(port.bits.uop.fuOpType) -> CboType.flush,
          LSUOpType.isCboInval(port.bits.uop.fuOpType) -> CboType.inval,
          LSUOpType.isCboZero(port.bits.uop.fuOpType) -> CboType.zero,
        ))
      }
    }

    when(staSetValid) {
      dataEntries(i).isHyper := isHyperSet
    }

    // XSError(ctrlEntries(i).addrValid && staSetValid &&
    //   (!selectBits.isLastRequest || !selectBits.cross16Byte), s"entry double allocate! index: ${i}\n")

    /*================================================================================================================*/
    /*============================================== vector ctrl =====================================================*/
    /*================================================================================================================*/

    // Todo[vector]: support vector non-continuous store
    // Set it always false because continuous store should not set it.
    ctrlEntries(i).vecInactive := false.B

    XSError(ctrlEntries(i).vecInactive && staSetValid, s"inactive vector element allocate! index: ${i}\n")

    if(debugEn) {
      val unalignWithin16BSet = io.fromStoreUnit.storeAddrIn.zipWithIndex.map { case (port, j) =>
        port.bits.isUnalign && !port.bits.cross16Byte && staValidSetVec(j)
      }.reduce(_ || _)
      when(staSetValid) {
        ctrlEntries(i).unalignWithin16Byte.foreach(_ := unalignWithin16BSet)
      }

      when(staSetValid){
        dataEntries(i).debugUop.get := selectBits.debugUop.get
      }
    }

    /*======================================= staInRe [sta Stage 2] ==================================================*/

    val staReValidVec = io.fromStoreUnit.storeAddrIn.zipWithIndex.map { case (port, j) =>
      RegNext(!port.bits.tlbMiss && staValidSetVec(j)) && !needCancel(i) //TODO: use valid of s1, will be remove in the future.
    } // at s2 stage of storeUnit

    val staReValid = io.fromStoreUnit.storeAddrInRe.zipWithIndex.map { case (port, j) =>
      staReValidVec(j) && port.isLastRequest && (!port.mmio || port.hasException || io.fromStoreUnit.mmioQueueReq(j).fire)
    }.reduce(_ || _) // at s2 stage of storeUnit

    val prefetchSet     = io.fromStoreUnit.storeAddrInRe.zipWithIndex.map { case (port, j) =>
      port.cacheMiss && staReValidVec(j)
    }.reduce(_ || _)
    val hasExceptionSet = io.fromStoreUnit.storeAddrInRe.zipWithIndex.map { case (port, j) =>
      port.hasException && staReValidVec(j)
    }.reduce(_ || _)
    val ncSet           = io.fromStoreUnit.storeAddrInRe.zipWithIndex.map { case (port, j) =>
      port.nc && staReValidVec(j)
    }.reduce(_ || _)
    val mmioSet         = io.fromStoreUnit.storeAddrInRe.zipWithIndex.map { case (port, j) =>
      port.mmio && staReValidVec(j)
    }.reduce(_ || _)
    val memBackTypeSet  = io.fromStoreUnit.storeAddrInRe.zipWithIndex.map { case (port, j) =>
      port.memBackTypeMM && staReValidVec(j)
    }.reduce(_ || _) // memBackTypeMM  = true.B means it is main memory region , false.B means it is IO region.

    when(staReValid) { // no need to clean when deq or cancel, because it will be used when waitStoreS2 == false
      dataEntries(i).prefetch := prefetchSet
    }//  don't need to set false for low power, it will be set every instruction.

    when(staSetValid) {
      ctrlEntries(i).waitStoreS2  := true.B
    }.elsewhen(staReValid) { // no need to clean when deq or cancel, because it will be set when set addrValid
      ctrlEntries(i).waitStoreS2  := false.B
    }

    // When any valid bit is true, this entry is in stage 2 and can update exception state.
    when(staReValidVec.reduce(_ || _)) {
      ctrlEntries(i).hasException := ctrlEntries(i).hasException || hasExceptionSet
    }.elsewhen(deqCancel || needCancel(i)) {
      ctrlEntries(i).hasException := false.B
    }

    when(staReValid) { // no need to clean when deq or cancel, because it will be used when waitStoreS2 == false
      /*
         cacheable:    "b000".U
         memoryPbmtNc: "b001".U
         memoryPbmtIo: "b010".U
         devicePbmtNc: "b101".U
         deviceIo:     "b111".U // device IO & pbmt device IO
      */
      dataEntries(i).memoryType := Cat(!memBackTypeSet, mmioSet, ncSet || !memBackTypeSet)
      /*
       * [NOTE]: To explain the logical operations above, the truth table is as follows:
       *
       * [NOTE]: The mmioSet means architectural MMIO. it contains (PMP/PMA).io and PBMT.io.
       * [NOTE]: The memBackTypeSet means PMP/PMA attributes. The signal of [memBackTypeMM] means request is main memory region.
       *
       *                                     +-----------------------------------+
       *                                     |                                   v
       *              |  memBackTypeSet | !memBackTypeSet | ncSet | mmioSet | memoryType[2] | memoryType[1] | memoryType[0] |
       * Cacheable    |       1         |       0         |   0   |    0    |       0       |       0       |       0       |
       * MemoryNC     |       1         |       0         |   1   |    0    |       0       |       0       |       1       |
       * MemoryPbmtIO |       1         |       0         |   0   |    1    |       0       |       1       |       0       |
       * DeviceNC     |       0         |       1         |   1   |    0    |       1       |       0       |       1       |
       * DevicePbmtIO |       0         |       1         |   0   |    1    |       1       |       1       |       1       |
       * IO           |       0         |       1         |   0   |    1    |       1       |       1       |       1       |
       *                                        |             |        |                            ^               ^
       *                                        |             |        +----------------------------+               |
       *                                        +----- or ----+                                                     |
       *                                               |                                                            |
       *                                               +------------------------------------------------------------+
       * */
    }//  don't need to set false for low power, it will be set every instruction.

    XSError(!mmioSet && !memBackTypeSet && !hasExceptionSet && staReValid, s"mmio not set but memBackTypeMM is zero! ${i}\n")

    /*================================================================================================================*/
    /*=============================================== std ctrl =======================================================*/
    /*================================================================================================================*/

    val dataValidSet = VecInit(io.storeDataIn.map{ case port =>
      val index = port.bits.sqIdx.value
      index === i.U && port.fire && !needCancel(i)
    }).asUInt.orR

    when(dataValidSet) {
      ctrlEntries(i).dataValid := true.B
    }.elsewhen(deqCancel || needCancel(i)) {
      ctrlEntries(i).dataValid := false.B
    }

    //TODO: vector element maybe set dataValid twice because of replay uop, which will be remove in the future.
    // XSError(ctrlEntries(i).dataValid && dataValidSet, s"[dataValid] double allocate! index: ${i}\n")
    XSError(!ctrlEntries(i).addrValid && !ctrlEntries(i).vecInactive && deqCancel, s"double deq! index: ${i}\n")

    // debug don't touch
    if(debugEn) {
      dontTouch(deqCancel)
      dontTouch(staSetValid)
      dontTouch(staReValid)
      dontTouch(prefetchSet)
      dontTouch(hasExceptionSet)
      dontTouch(ncSet)
      dontTouch(memBackTypeSet)
      dontTouch(physicalQueueUpper)
    }
  }

  /*=============================================== update ptr =======================================================*/

  /**
   * Update addr/dataReadyPtr when issue from rs
   */
  // update issuePtr

  val addrReadyLookupVec = (0 until IssuePtrMoveStride).map(addrReadyPtr + _.U)
  val addrReadyLookup = addrReadyLookupVec.map(ptr =>
      (ctrlEntries(ptr.value).addrValid && !ctrlEntries(ptr.value).waitStoreS2|| ctrlEntries(ptr.value).vecInactive) && ptr =/= physicalQueueUpper &&
        (!redirectNeedClean || ctrlEntries(ptr.value).committed) // wait flag clean. when entry was committed, it won't be cleaned by redirect.
  )
  val nextAddrReadyPtr = MuxCase(addrReadyPtr + PriorityEncoder(VecInit(addrReadyLookup.map(!_) :+ true.B)),
    Seq(
    (virtualStoreQueueRedirect.valid && addrReadyPtr.isNotBefore(virtualStoreQueueRedirect.bits)) -> virtualStoreQueueRedirect.bits
  ))
  addrReadyPtr := nextAddrReadyPtr

  XSError((addrReadyPtr > enqPtr) && !addrReadyPtr.isRotateBy(enqPtr) && !virtualStoreQueueRedirect.valid,
    s"addrReadyPtr shouldn't exceed enqPtr!\n")
  XSError(addrReadyPtr > physicalQueueUpper && !addrReadyPtr.isRotateBy(physicalQueueUpper) || addrReadyPtr < deqPtrExt.head,
    s"addrReadyPtr shouldn't exceed legal area!\n")
  val stAddrReadyVecWire = Wire(Vec(StoreQueuePhysicalSize, Bool()))
  (0 until StoreQueuePhysicalSize).map(i => {
    stAddrReadyVecWire(i) := (ctrlEntries(i).addrValid || ctrlEntries(i).vecInactive)
  })

  // enqPtr update
  val dataReadyLookupVec = (0 until IssuePtrMoveStride).map(dataReadyPtr + _.U)
  val dataReadyLookup = dataReadyLookupVec.map(ptr => //TODO: remove waitStoreS2 in the future
      (ctrlEntries(ptr.value).dataValid || ctrlEntries(ptr.value).vecInactive) && ptr =/= physicalQueueUpper &&
        (!redirectNeedClean || ctrlEntries(ptr.value).committed) // wait flag clean. when entry was committed, it won't be cleaned by redirect.
  )
  val nextDataReadyPtr = MuxCase(dataReadyPtr + PriorityEncoder(VecInit(dataReadyLookup.map(!_) :+ true.B)),
    Seq(
        (virtualStoreQueueRedirect.valid && dataReadyPtr.isNotBefore(virtualStoreQueueRedirect.bits)) -> virtualStoreQueueRedirect.bits
  ))
  dataReadyPtr := nextDataReadyPtr

  XSError((dataReadyPtr > enqPtr) && !dataReadyPtr.isRotateBy(enqPtr) && !virtualStoreQueueRedirect.valid,
    s"dataReadyPtr shouldn't exceed enqPtr!\n")
  XSError(dataReadyPtr > physicalQueueUpper && !dataReadyPtr.isRotateBy(physicalQueueUpper) || dataReadyPtr < deqPtrExt.head,
    s"dataReadyPtr shouldn't exceed legal area!\n")

  val stDataReadyVecWire = Wire(Vec(StoreQueuePhysicalSize, Bool()))
  (0 until StoreQueuePhysicalSize).map(i => {
    stDataReadyVecWire(i) := ctrlEntries(i).dataValid || ctrlEntries(i).vecInactive
  })

  // deqPtr logic
  deqPtrExt := deqPtrExtNext
  rdataPtrExt := rdataPtrExt.map(_ + rdataMoveCnt)

  XSError(deqPtrExt.head > rdataPtrExt.head, "deqPtr shouldn't exceed rdataPtr!\n")
  XSError((deqPtrExt.head > enqPtr) && !deqPtrExt.head.isRotateBy(enqPtr),   "deqPtr shouldn't exceed enqPtr!\n")
  /******************************************** store pipeline write **************************************************/
  for (i <- 0 until StorePipelineWidth) {
    val storeAddrIn   = io.fromStoreUnit.storeAddrIn(i)
    val storeAddrInRe = io.fromStoreUnit.storeAddrInRe(i)
    val stWbIdx       = storeAddrIn.bits.uop.sqIdx.value
    val byteStart     = storeAddrIn.bits.vaddr(VWordOffset - 1, 0)
    val byteOffset    = MemorySize.ByteOffset(storeAddrIn.bits.size)
    val isVecMemContinousOp = LSUOpType.isVecMemContinousOp(storeAddrIn.bits.uop.fuOpType)
    val byteMaskFromSize = UIntToMask(MemorySize.CalculateSelectMask(0.U, byteOffset), VLENB)

    // !isLastRequest && cross16Byte means it is first request of cross 16B unalign  --> save paddr
    //  isLastRequest && cross16Byte means it is second request of cross 16B unalign --> not save paddr
    // isLastRequest && !cross16Byte means it is normal request                       --> save paddr
    when(storeAddrIn.fire && (!storeAddrIn.bits.isLastRequest || !storeAddrIn.bits.cross16Byte)){
      // the second paddr of cross16Byte request will be write to unalign queue
      dataEntries(stWbIdx).vaddr     := storeAddrIn.bits.vaddr
      dataEntries(stWbIdx).paddrHigh := storeAddrIn.bits.paddr(PAddrBits - 1, PageOffsetWidth)
      // StoreQueue later rotates byteMask by address offset, so vector continuous stores keep it offset-free here.
      dataEntries(stWbIdx).byteMask  := Mux(
        isVecMemContinousOp,
        byteMaskFromSize,
        UIntToMask(MemorySize.CalculateSelectMask(byteStart, byteStart +& byteOffset), VLENB)
      )
      dataEntries(stWbIdx).size      := storeAddrIn.bits.size

      // debug singal
      if(debugEn) {
        dataEntries(stWbIdx).debugPaddr.get := storeAddrIn.bits.paddr
      }
    }
    XSError(byteStart +& byteOffset < byteStart && storeAddrIn.fire &&
    (!storeAddrIn.bits.isLastRequest || !storeAddrIn.bits.cross16Byte),
     "ByteStart > ByteEnd! at pipeline ${i}\n")
  }

  for (i <- 0 until StorePipelineWidth) {
    val storeDataIn   = io.storeDataIn(i)
    val stWbIdx       = storeDataIn.bits.sqIdx.value
    when(storeDataIn.fire){
      // if it's a cbo.zero, write zero.
      dataEntries(stWbIdx).data  := Mux(LSUOpType.isCboZero(storeDataIn.bits.fuOpType), 0.U, storeDataIn.bits.data)

      // debug signal
      if(debugEn) {
        dataEntries(stWbIdx).debugVecUnalignedStart.get  := io.storeDataIn(i).bits.vecDebug.get.start
        dataEntries(stWbIdx).debugVecUnalignedOffset.get := io.storeDataIn(i).bits.vecDebug.get.offset
      }
    }
  }

  /************************************************ commit logic ******************************************************/

  /*
  * If store have interrupt, do not to commit !!!!!!!!!
  * At present don't have this situation.
  * if is MMIO/NC/CBO, don't committed.
  * */
  val commitVec = WireDefault(VecInit(Seq.fill(PhysicalStoreQueueCommitSize)(false.B))) // default is false.B

  for (i <- 0 until PhysicalStoreQueueCommitSize) {
    val ptr = commitPtrExt(i).value
    val ctrlEntry = ctrlEntries(ptr)
    val dataEntry = dataEntries(ptr)
    /*
    * Currently three commit situation:
    * [1]. normal Scalar Store Commit:      (isRobHead || hasRetired) && noException && allValid --> move cmtPtr, set committed
    * [2]. activate Vector Store Commit:    (isRobHead || hasRetired) && noException && allValid --> move cmtPtr, set committed
    * [3]. inactivate Vector Store Commit:  vecInactive  --> move cmtPtr, set committed
    * */
    when((commitPtrExt(i).isBefore(virtualStoreQueuePreCommitPtr.bits) && virtualStoreQueuePreCommitPtr.valid ||
      commitPtrExt(i).isBefore(virtualStoreQueueRetiredPtr)) && commitPtrExt(i) =/= physicalQueueUpper &&
      !ctrlEntries(ptr).hasException && !ctrlEntries(ptr).waitStoreS2 && ctrlEntries(ptr).allValid ||
      ctrlEntries(ptr).vecInactive) {
      if(i == 0) {
        commitVec(i)               := true.B
      }
      else {
        commitVec(i)               := commitVec(i - 1)
      }
    } // commitVec default is false.B

    ctrlEntries(ptr).committed   := commitVec(i) || ctrlEntries(ptr).committed
  }

  val commitCount = PopCount(commitVec)
  commitPtrExt       := commitPtrExt.map(_ + commitCount)

  for (i <- 0 until EnsbufferWidth) {
    val ptr = deqPtrExt(i).value
    when(sqDeqCnt > i.U) {
      ctrlEntries(ptr).committed := false.B
    }
  }

  XSError(commitPtrExt.head < deqPtrExt.head || commitPtrExt.head < rdataPtrExt.head, "pointer update error!\n")
  XSError(commitPtrExt.head > physicalQueueUpper && !commitPtrExt.head.isRotateBy(physicalQueueUpper),
    "commitPtr overflow!\n")
  /************************************************* IO Assign ********************************************************/

  io.toLoadQueue.stAddrReadySqPtr := addrReadyPtr
  io.toLoadQueue.stDataReadySqPtr := dataReadyPtr

  io.toLoadQueue.stDataReadyVec := GatedValidRegNext(stDataReadyVecWire)
  io.toLoadQueue.stAddrReadyVec := GatedValidRegNext(stAddrReadyVecWire)

  io.sqDeqPtr := deqPtrExt.head
  io.physicalUpperSqIdx := physicalQueueUpper

  // Currently, storeQueue will always safe, no other uncommitted instructions may precede the wfi instruction.
  io.wfi.wfiSafe := true.B
  io.empty       := deqPtrExt.head === commitPtrExt.head && deqPtrExt.head === virtualStoreQueueRetiredPtr
  io.sqDeq.valid := RegNext(sqDeqCnt.orR)
  io.sqDeq.bits  := RegEnable(sqDeqCnt, sqDeqCnt.orR)

  /*=============================================== debug ============================================================*/
  if(debugEn) {
    dontTouch(enqPtr)
    dontTouch(deqPtrExt)
    dontTouch(dataEntries)
    dontTouch(commitVec)
    dontTouch(ctrlEntries)
  }

  for(i <- 0 until StorePipelineWidth) {
    val staPtr = io.fromStoreUnit.storeAddrIn(i).bits.uop.sqIdx
    val staValid = io.fromStoreUnit.storeAddrIn(i).valid
    val stdPtr = io.storeDataIn(i).bits.sqIdx
    val stdValid = io.storeDataIn(i).valid

    val notInPhysicalQueue = !staPtr.withInPhysicalQueue(deqPtrExt.head) && staValid ||
      !stdPtr.withInPhysicalQueue(deqPtrExt.head) && stdValid

    XSError(notInPhysicalQueue, s"out of range uop issue! index: ${i}\n")
  }

  /************************************************* Difftest *********************************************************/
  // Initialize when unenabled difftest.
  io.diffStore.foreach(_ := DontCare) //TODO: FIX ME!!
  // Consistent with the logic above.
  // Only the vector store difftest required signal is separated from the rtl code.
  val deqCanDoCbo = deqCtrlEntries.head.allValid && !deqCtrlEntries.head.hasException && deqCtrlEntries.head.isCbo

  if (debugEn) {
    io.diffStore.get := diffStore.get
  }

  /*********************************************** perf event *********************************************************/
  val entriesUtilization = PopCount(ctrlEntries.map(e => e.addrValid || e.dataValid))
  XSPerfHistogram("entries_util", entriesUtilization, true.B, 0, StoreQueuePhysicalSize, 1)

  io.full := !allowEnqueue
  XSPerfAccumulate("mmioCycle", (mmioBusy)) // lq is busy dealing with uncache req
  XSPerfAccumulate("mmioCnt", io.writeBack.fire && isMmio(rdataDataEntries.head.memoryType))
  XSPerfAccumulate("mmio_wb_success", io.writeBack.fire && isMmio(rdataDataEntries.head.memoryType))
  XSPerfAccumulate("mmio_wb_blocked", (io.writeBack.valid && !io.writeBack.ready && isMmio(rdataDataEntries.head.memoryType)))
  XSPerfAccumulate("validEntryCnt", enqPtr.distanceBetween(deqPtrExt.head))
  XSPerfAccumulate("cmtEntryCnt", commitPtrExt.head.distanceBetween(deqPtrExt.head))
  XSPerfAccumulate("nCmtEntryCnt", enqPtr.distanceBetween(commitPtrExt.head))
  io.forward.zipWithIndex.foreach { case (req, i) =>
    val loadOutOfRangeQuery = req.s0Req.valid && req.s0Req.bits.sqIdx.isNotBefore(physicalQueueUpper)
    XSPerfAccumulate(s"loadOutOfRangeQuery_${i}", loadOutOfRangeQuery)
  }

  // TODO: add more perf event
  /**  storeQueue head stall maybe have several causes:
   *   [1]. waiting for addr ready && data ready
   *   [2]. waiting for addr ready
   *   [3]. waiting for data ready
   *   [4]. waiting for virtual storeQueue commit
   *   [5]. waiting for sbuffer fire
   * */
  XSPerfAccumulate("storeQueue_head_stall_by_issue",   !io.empty && !ctrlEntries(deqPtrExt.head.value).dataValid && !ctrlEntries(deqPtrExt.head.value).addrValid)
  XSPerfAccumulate("storeQueue_head_stall_by_sta",     ctrlEntries(deqPtrExt.head.value).dataValid && !ctrlEntries(deqPtrExt.head.value).addrValid)
  XSPerfAccumulate("storeQueue_head_stall_by_std",     ctrlEntries(deqPtrExt.head.value).addrValid && !ctrlEntries(deqPtrExt.head.value).dataValid)
  XSPerfAccumulate("storeQueue_head_stall_by_vsq",     ctrlEntries(deqPtrExt.head.value).allValid && !ctrlEntries(deqPtrExt.head.value).committed)
  XSPerfAccumulate("storeQueue_head_stall_by_sbuffer", ctrlEntries(deqPtrExt.head.value).allValid && ctrlEntries(deqPtrExt.head.value).committed && !io.writeToSbuffer.req.head.fire)

  // write to sbuffer throughput perf event
  for (i <- 0 until EnsbufferWidth + 1) {
    val enable = rdataMoveCnt === i.U && !io.empty
    XSPerfAccumulate(s"sbuffer_write_throughput_${i}", enable)
  }

  // hardware performance monitor
  val perfEvents = Seq(
    ("mmioCycle      ", WireInit(io.toRob.mmioBusy)),
    ("mmioCnt        ", io.toUncacheBuffer.req.fire && !io.toUncacheBuffer.req.bits.nc),
    ("mmio_wb_success", io.writeBack.fire && isMmio(rdataDataEntries.head.memoryType)),
    ("mmio_wb_blocked", io.writeBack.valid && !io.writeBack.ready && isMmio(rdataDataEntries.head.memoryType)),
    ("physical_stq_1_4_valid  ", (validCount < (StoreQueuePhysicalSize.U/4.U))),
    ("physical_stq_2_4_valid  ", (validCount > (StoreQueuePhysicalSize.U/4.U)) & (validCount <= (StoreQueuePhysicalSize.U/2.U))),
    ("physical_stq_3_4_valid  ", (validCount > (StoreQueuePhysicalSize.U/2.U)) & (validCount <= (StoreQueuePhysicalSize.U*3.U/4.U))),
    ("physical_stq_4_4_valid  ", (validCount > (StoreQueuePhysicalSize.U*3.U/4.U))),
    ("virtual_stq_1_4_valid  ", (virtualValidCount < (StoreQueueSize.U/4.U))),
    ("virtual_stq_2_4_valid  ", (virtualValidCount > (StoreQueueSize.U/4.U)) & (virtualValidCount <= (StoreQueueSize.U/2.U))),
    ("virtual_stq_3_4_valid  ", (virtualValidCount > (StoreQueueSize.U/2.U)) & (virtualValidCount <= (StoreQueueSize.U*3.U/4.U))),
    ("virtual_stq_4_4_valid  ", (virtualValidCount > (StoreQueueSize.U*3.U/4.U))),
  )

  generatePerfEvent()
}

class StoreQueue(implicit p: Parameters) extends LSQModule with HasPerfEvents {
  private val PhysicalQueueSize = StoreQueuePhysicalSize
  private val MultipleSize = StoreQueueMultiple
  private val SnapshotInterval = StoreQueueSnapshotInterval

  val param = staParams.head
  param.bindBackendParam(backendParams)

  val io = IO(new StoreQueueIO(param))
  val virtualStoreQueue = Module(new VirtualStoreQueue(PhysicalQueueSize, MultipleSize, SnapshotInterval, new SqPtr))
  val physicalQueue = Module(new PhysicalStoreQueue)

  virtualStoreQueue.io.hartId := io.hartId
  physicalQueue.io.hartId := io.hartId

  io.toUncacheBuffer <> physicalQueue.io.toUncacheBuffer
  io.toDCache        <> physicalQueue.io.toDCache
  io.toRob           <> physicalQueue.io.toRob
  io.activeMmioScan  <> physicalQueue.io.activeMmioScan
  io.sbufferCtrl     <> physicalQueue.io.sbufferCtrl
  io.toLoadQueue     <> physicalQueue.io.toLoadQueue
  io.writeBack       <> physicalQueue.io.writeBack
  io.sqEmpty         := virtualStoreQueue.io.empty && physicalQueue.io.empty
  io.sqFull          := physicalQueue.io.full // If physicalQueue not full, virtualStoreQueue must not full.
  //TODO: will be remove in the future.
  io.sqDeq           := physicalQueue.io.sqDeq
  io.sqDeqPtr        := physicalQueue.io.sqDeqPtr

  io.physicalUpperSqIdx := physicalQueue.io.physicalUpperSqIdx

  io.writeToSbuffer  <> physicalQueue.io.writeToSbuffer
  io.forward         <> physicalQueue.io.forward
  io.wfi             <> physicalQueue.io.wfi
  io.exceptionInfo   := physicalQueue.io.exceptionInfo

  virtualStoreQueue.io.redirect   <> io.redirect
  virtualStoreQueue.io.fromRob    <> io.fromRob
  virtualStoreQueue.io.enq        <> io.enq
  physicalQueue.io.storeDataIn   <> io.storeDataIn
  physicalQueue.io.fromStoreUnit <> io.fromStoreUnit
  physicalQueue.io.fromVirtualStoreQueue <> virtualStoreQueue.io.toPhysicalQueue
  physicalQueue.io.mmioPrecommitPtr := io.fromRob.mmioPrecommitPtr

  virtualStoreQueue.io.fromPhysicalQueue.deqPtr := physicalQueue.io.sqDeqPtr
  virtualStoreQueue.io.fromPhysicalQueue.deqCount := physicalQueue.io.sqDeq
  io.diffStore.foreach(_ := physicalQueue.io.diffStore.get)
  io.toLsqEnqCtrl.sqRedirectPtr.foreach(_ := virtualStoreQueue.io.toPhysicalQueue.redirectPtr)
  io.toLsqEnqCtrl.sqDeq.foreach(_ := physicalQueue.io.sqDeq)
  io.toLsqEnqCtrl.sqRecoverStall.foreach(_ := virtualStoreQueue.io.sqRecoverStall)

  // perf
  val perfEvents = Seq(physicalQueue).flatMap(_.getPerfEvents)

  generatePerfEvent()
}

import top.Generator
object StoreQueueMain extends App {
  val (config, firrtlOpts, firtoolOpts) = ArgParser.parse(
    args :+ "--disable-always-basic-diff" :+ "--dump-fir" :+ "--fpga-platform" :+ "--target" :+ "verilog")

  val defaultConfig = config.alterPartial({
    // Get XSCoreParams and pass it to the "small module"
    case XSCoreParamsKey => config(XSTileKey).head
  })

  Generator.execute(
    firrtlOpts :+ "--full-stacktrace" :+ "--target-dir" :+ "storeQueue" :+ "--throw-on-first-error",
    new StoreQueue()(defaultConfig),
    firtoolOpts :+ "-O=release" :+ "--disable-annotation-unknown" :+ "--lowering-options=explicitBitcast,disallowLocalVariables,disallowPortDeclSharing,locationInfoStyle=none"
  )
//  emitVerilog(new NewStoreQueue()(defaultConfig), Array("--target-dir", "build/storeQueue", "--full-stacktrace"))

  println("done")
}
