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
*
*
* Acknowledgement
*
* This implementation is inspired by several key papers:
* [1] Fernando Latorre, Grigorios Magklis, Jose González, Pedro Chaparro, and Antonio González. "[Crob: implementing a
* large instruction window through compression.](https://doi.org/10.1007/978-3-642-19448-1_7)" Transactions on
* High-Performance Embedded Architectures and Compilers III: 115-134. Berlin, Heidelberg: Springer Berlin Heidelberg.
* 2011.
***************************************************************************************/

package xiangshan.backend.rename

import org.chipsalliance.cde.config.Parameters
import chisel3.Bundle
import xiangshan.backend.Bundles.DecodeOutUop
import xiangshan.XSModule
import chisel3._
import chisel3.util._
import xiangshan._
import xiangshan.backend.fu.FuType
import xiangshan.backend.decode.isa.bitfield.XSInstBitFields

object CompressType {
  def NORMAL = "b00".U // Complex/Simple/Simplesss
  def SC     = "b01".U // Simplesss + Complex
  def CS     = "b10".U // Complex + Simplesss
  def CC     = "b11".U // Complex + Complex

  def apply() = UInt(2.W)

  def isNORMAL(entryPairType: UInt): Bool = entryPairType === NORMAL
  def isCC(entryPairType: UInt): Bool = entryPairType === CC
  def isCS(entryPairType: UInt): Bool = entryPairType === CS
  def isSC(entryPairType: UInt): Bool = entryPairType === SC
  def isNotNORMAL(entryPairType: UInt): Bool = entryPairType =/= NORMAL

  def isLoadStore(commitType: UInt): Bool = commitType(1)
  def lsInstIsStore(commitType: UInt): Bool = commitType(0)
  def isStore(commitType: UInt): Bool = isLoadStore(commitType) && lsInstIsStore(commitType)
  def isBranch(commitType: UInt): Bool = commitType(0) && !commitType(1)
}

object NoCompressReason {
  def compressed        = "b00".U
  def noEnoughInstr     = "b01".U
  def flushedHalf       = "b10".U
  def cannotCompress    = "b11".U

  def apply() = UInt(2.W)
}

class CompressUnit(implicit p: Parameters) extends XSModule{
  val io = IO(new Bundle {
    val in = Vec(RenameWidth, Flipped(Valid(new DecodeOutUop)))
    // `in.valid` keeps architectural members that decode fusion later removes.
    // `actualValid` identifies the uops that are really emitted by Rename.
    val actualValid = Vec(RenameWidth, Input(Bool()))
    val forceNoCompress = Input(Bool())
    val out = new Bundle {
      val isEntryTailLane = Vec(RenameWidth, Output(Bool()))
      val isEntryHeadLane = Vec(RenameWidth, Output(Bool()))
      val formerSlotMask = Vec(RenameWidth, Output(UInt(RenameWidth.W)))
      val latterSlotMask = Vec(RenameWidth, Output(UInt(RenameWidth.W)))
      val entryPairType = Vec(RenameWidth, CompressType())
      val slotNeedFlush = Vec(RenameWidth, Output(UInt(2.W)))
      val interruptSafe = Vec(RenameWidth, Output(Bool()))
      val slotHeadRvcMask = Vec(RenameWidth, Output(UInt(2.W)))
      val complexSlotHasDest = Vec(RenameWidth, Output(UInt(1.W)))
      val noCompressReason = Vec(RenameWidth, NoCompressReason())
    }
  })

  val slotNeedsFlushVec = io.in.map { x =>
    x.valid && (x.bits.exceptionVec.orR || x.bits.flushPipe)
  }

  val allowInterruptsVec = io.in.map{ x =>
    !CommitType.isLoadStore(x.bits.commitType) && !FuType.isFence(x.bits.fuType) && !FuType.isCsr(x.bits.fuType) && !FuType.isVset(x.bits.fuType) && !FuType.isAMO(x.bits.fuType) && !FuType.isExtProxy(x.bits.fuType)
  }

  val isVectorInstrVec = VecInit(io.in.map { x =>
    // OP-V includes scalar-result vector operations and vset; OP-VE contains
    // vector crypto. Decode's legacy vlsInstr is not populated by the current
    // decoder, so identify vector memory from the architectural instruction.
    val inst = x.bits.instr.asTypeOf(new XSInstBitFields)
    inst.isVecArith || inst.isVecLoad || inst.isVecStore ||
      inst.OPCODE === "b1110111".U
  })
  val cannotCompressVec = VecInit(io.in.zip(isVectorInstrVec).map { case (x, isVectorInstr) =>
    // All vector instructions retain the mainline retirement/exception path.
    // Split instructions also keep its firstUop/lastUop allocation semantics.
    x.valid && (x.bits.debugSerial || x.bits.waitForward || x.bits.blockBackward ||
      isVectorInstr ||
      !x.bits.firstUop || !x.bits.lastUop)
  })

  for (i <- 0 until RenameWidth) {
    io.out.isEntryTailLane(i)      := false.B
    io.out.isEntryHeadLane(i)     := false.B
    io.out.formerSlotMask(i)       := 0.U
    io.out.latterSlotMask(i)       := 0.U
    io.out.entryPairType(i)        := CompressType.NORMAL
    io.out.slotNeedFlush(i)    := 0.U
    io.out.interruptSafe(i)        := true.B
    io.out.slotHeadRvcMask(i)      := 0.U
    io.out.complexSlotHasDest(i)   := 0.U
    io.out.noCompressReason(i)     := NoCompressReason.compressed
  }

  val validVec = VecInit(io.in.map(_.valid))
  val actualValidVec = VecInit(io.actualValid.zip(validVec).map { case (actual, arch) => actual && arch })
  // TODO: move it to decode
  val isCboVec = VecInit(io.in.map(x => x.valid && FuType.isStore(x.bits.fuType) && LSUOpType.isCboAll(x.bits.fuOpType)))
  val rawNoCompressTypeVec = VecInit(io.in.zip(isCboVec).zip(cannotCompressVec).zip(slotNeedsFlushVec).map { case (((x, isCbo), cannotCompress), slotNeedsFlush) =>
    x.valid && (io.forceNoCompress ||
      FuType.isCsr(x.bits.fuType) ||
      FuType.isFence(x.bits.fuType) ||
      FuType.isAMO(x.bits.fuType) ||
      FuType.isExtProxy(x.bits.fuType) ||
      isCbo ||
      cannotCompress ||
      slotNeedsFlush
    )
  })
  val noCompressTypeVec = rawNoCompressTypeVec
  val simpleVec = VecInit((0 until RenameWidth).map { i =>
    io.in(i).valid && io.in(i).bits.simple && !noCompressTypeVec(i)
  })
  val complexVec = VecInit((0 until RenameWidth).map(i =>
    validVec(i) && !noCompressTypeVec(i) && !simpleVec(i)
  ))

  val simpleStart = Wire(Vec(RenameWidth, Bool()))
  val tokenStart = Wire(Vec(RenameWidth, Bool()))
  val hasDestFromStart = VecInit(io.in.map(x => x.valid && (x.bits.rfWen || x.bits.fpWen)))
  val lastActualValid = Wire(Vec(RenameWidth, Bool()))
  val lastFtqPtr = Wire(Vec(RenameWidth, io.in(0).bits.ftqPtr.cloneType))
  val lastPredTaken = Wire(Vec(RenameWidth, Bool()))
  val ftqBoundaryBreak = Wire(Vec(RenameWidth, Bool()))

  for (i <- 0 until RenameWidth) {
    if (i == 0) {
      lastActualValid(i) := actualValidVec(i)
      lastFtqPtr(i) := io.in(i).bits.ftqPtr
      lastPredTaken(i) := io.in(i).bits.predTaken
      ftqBoundaryBreak(i) := false.B
    } else {
      // Track boundaries across emitted uops so a fused follower (actualValid = false)
      // stays attached to its fused head without shifting the entry's FTQ block.
      lastActualValid(i) := Mux(actualValidVec(i), true.B, lastActualValid(i - 1))
      lastFtqPtr(i) := Mux(actualValidVec(i), io.in(i).bits.ftqPtr, lastFtqPtr(i - 1))
      lastPredTaken(i) := Mux(actualValidVec(i), io.in(i).bits.predTaken, lastPredTaken(i - 1))
      ftqBoundaryBreak(i) := actualValidVec(i) && lastActualValid(i - 1) &&
        (io.in(i).bits.ftqPtr =/= lastFtqPtr(i - 1) || lastPredTaken(i - 1))
    }
    val prevSimple = if (i == 0) false.B else simpleVec(i - 1) && !ftqBoundaryBreak(i)
    simpleStart(i) := simpleVec(i) && !prevSimple
    tokenStart(i) := validVec(i) && (simpleStart(i) || complexVec(i) || noCompressTypeVec(i))
  }

  // Each lane contributes a unary Boolean transform to the open-pair state:
  // identity for non-starts, reset for no-compress starts and FTQ/predTaken breaks, and toggle otherwise.
  // Function composition is associative, so offsets 1/2/4 form a logarithmic prefix.
  var pairStatePrefix = (0 until RenameWidth).map { i =>
    val isPairableStart = tokenStart(i) && !noCompressTypeVec(i)
    (!noCompressTypeVec(i) && !ftqBoundaryBreak(i), isPairableStart)
  }
  for (distance <- Iterator.iterate(1)(_ << 1).takeWhile(_ < RenameWidth)) {
    val previousStage = pairStatePrefix
    pairStatePrefix = (0 until RenameWidth).map { i =>
      if (i < distance) {
        previousStage(i)
      } else {
        val earlier = previousStage(i - distance)
        val later = previousStage(i)
        (
          later._1 && earlier._1,
          (later._1 && earlier._2) ^ later._2
        )
      }
    }
  }
  val openPairBeforeLane = VecInit((0 until RenameWidth).map { i =>
    if (i == 0) false.B else pairStatePrefix(i - 1)._2 && !ftqBoundaryBreak(i)
  })
  val tokenIsSecondAtStart = VecInit((0 until RenameWidth).map { i =>
    tokenStart(i) && !noCompressTypeVec(i) && openPairBeforeLane(i)
  })

  val unsafeMaskBits = Cat(io.in.zip(allowInterruptsVec).map { case (in, allow) => in.valid && !allow }.reverse)
  val actualMaskBits = Cat(actualValidVec.reverse)
  val flushMaskBits = Cat(io.in.zip(slotNeedsFlushVec).map { case (in, flush) => in.valid && flush }.reverse)
  val rvcMaskBits = Cat(io.in.map(in => in.valid && in.bits.isRVC).reverse)

  // Work in physical lane order. A token spans adjacent simple lanes within one
  // FTQ/predTaken segment, or one complex/non-compressible lane. Invalid lanes can separate paired tokens.
  def sameToken(i: Int, j: Int): Bool = {
    if (i == j) validVec(i)
    else {
      val lo = i min j
      val hi = i max j
      simpleVec.slice(lo, hi + 1).reduce(_ && _) &&
        !VecInit(ftqBoundaryBreak.slice(lo + 1, hi + 1)).asUInt.orR
    }
  }

  // A continuation inherits its token start's pair phase.
  val secondAtLane = (0 until RenameWidth).map { i =>
    PriorityMux((0 to i).reverse.map(j => tokenStart(j) -> tokenIsSecondAtStart(j)) :+ (true.B -> false.B))
  }
  // A later actual lane belongs to the same entry if no token starts
  // between the lanes, or if the only such start opens the latter slot,
  // without crossing an FTQ/predTaken boundary.
  val sameEntry = (0 until RenameWidth).map { i =>
    (0 until RenameWidth).map { j =>
      val lo = i min j
      val hi = i max j
      val starts = tokenStart.slice(lo + 1, hi + 1)
      if (starts.isEmpty) true.B
      else {
        val anyStart = VecInit(starts).asUInt.orR
        val anySolo = VecInit(noCompressTypeVec.slice(lo + 1, hi + 1)).asUInt.orR
        val anyBoundaryBreak = VecInit(ftqBoundaryBreak.slice(lo + 1, hi + 1)).asUInt.orR
        val multiple = PopCount(starts) > 1.U
        !anyBoundaryBreak && (!anyStart || (pairStatePrefix(lo)._2 && !anySolo && !multiple))
      }
    }
  }
  val same = (0 until RenameWidth).map(i => VecInit((0 until RenameWidth).map(j => sameToken(i, j))).asUInt)

  for (i <- 0 until RenameWidth) {
    val former = VecInit((0 until RenameWidth).map { j =>
      val inFormer = if (j < i) !same(i)(j) || !secondAtLane(i) else if (j > i) same(i)(j) && !secondAtLane(i)
                     else !secondAtLane(i)
      validVec(j) && sameEntry(i)(j) && inFormer
    }).asUInt
    val latter = VecInit((0 until RenameWidth).map { j =>
      val inLatter = if (j > i) !same(i)(j) || secondAtLane(i) else if (j < i) same(i)(j) && secondAtLane(i)
                     else secondAtLane(i)
      validVec(j) && sameEntry(i)(j) && inLatter
    }).asUInt
    val members = former | latter
    val actual = VecInit(sameEntry(i)).asUInt & actualMaskBits
    val hasLatter = latter.orR
    val formerComplex = (former & complexVec.asUInt).orR
    val latterComplex = (latter & complexVec.asUInt).orR
    when(actualValidVec(i)) {
      io.out.isEntryHeadLane(i) := (if (i == 0) true.B else !actual(i - 1, 0).orR)
      io.out.isEntryTailLane(i) := (if (i == RenameWidth - 1) true.B else !actual(RenameWidth - 1, i + 1).orR)
      io.out.formerSlotMask(i) := former
      io.out.latterSlotMask(i) := latter
      io.out.entryPairType(i) := Mux(!hasLatter, CompressType.NORMAL,
        Mux(formerComplex === latterComplex, CompressType.CC, Mux(formerComplex, CompressType.CS, CompressType.SC)))
      io.out.slotNeedFlush(i) := Cat((latter & flushMaskBits).orR, (former & flushMaskBits).orR)
      io.out.interruptSafe(i) := !(members & unsafeMaskBits).orR
      io.out.slotHeadRvcMask(i) := Cat((PriorityEncoderOH(latter) & rvcMaskBits).orR,
        (PriorityEncoderOH(former) & rvcMaskBits).orR)
      io.out.complexSlotHasDest(i) := (Mux(formerComplex, former, latter) & complexVec.asUInt & hasDestFromStart.asUInt).orR
      io.out.noCompressReason(i) := Mux(hasLatter || PopCount(former) > 1.U, NoCompressReason.compressed,
        Mux(noCompressTypeVec(i), NoCompressReason.cannotCompress, NoCompressReason.noEnoughInstr))
      for (j <- 0 until RenameWidth) {
        when(actual(j)) {
          assert(
            io.in(j).bits.ftqPtr === io.in(i).bits.ftqPtr,
            "compressed ROB entry must not merge emitted uops across FTQ blocks"
          )
          if (j < i) {
            assert(
              !io.in(j).bits.predTaken,
              "compressed ROB entry must not merge emitted uops past a predicted-taken instruction"
            )
          }
        }
      }
    }
  }
}
