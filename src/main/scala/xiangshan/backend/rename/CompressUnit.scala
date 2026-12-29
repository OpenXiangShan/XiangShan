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
  // Keep backward branches and direct jumps in their own ROB entries. A fusion head
  // must stay with the following lane that was cleared by the fusion decoder.
  val noCompressTypeVec = VecInit((0 until RenameWidth).map { i =>
    val uop = io.in(i).bits
    val backwardBranch = FuType.isBrh(uop.fuType) && uop.instr(31)
    val directJump = FuType.isJump(uop.fuType) && JumpOpType.jumpUopisj(uop.fuOpType)
    val fusionHead = if (i + 1 < RenameWidth) validVec(i + 1) && !io.actualValid(i + 1) else false.B
    rawNoCompressTypeVec(i) ||
      (actualValidVec(i) && !fusionHead && !uop.fpWen && (backwardBranch || directJump))
  })
  val simpleVec = VecInit((0 until RenameWidth).map { i =>
    io.in(i).valid && io.in(i).bits.simple && !noCompressTypeVec(i)
  })
  val complexVec = VecInit((0 until RenameWidth).map(i =>
    validVec(i) && !noCompressTypeVec(i) && !simpleVec(i)
  ))

  val simpleStart = Wire(Vec(RenameWidth, Bool()))
  val tokenStart = Wire(Vec(RenameWidth, Bool()))
  val hasDestFromStart = VecInit(io.in.map(x => x.valid && (x.bits.rfWen || x.bits.fpWen)))

  for (i <- 0 until RenameWidth) {
    val prevSimple = if (i == 0) false.B else simpleVec(i - 1)
    simpleStart(i) := simpleVec(i) && !prevSimple
    tokenStart(i) := validVec(i) && (simpleStart(i) || complexVec(i) || noCompressTypeVec(i))
  }

  // Each lane contributes a unary Boolean transform to the open-pair state:
  // identity for non-starts, reset for no-compress starts, and toggle otherwise.
  // Function composition is associative, so offsets 1/2/4 form a logarithmic prefix.
  var pairStatePrefix = (0 until RenameWidth).map { i =>
    val isPairableStart = tokenStart(i) && !noCompressTypeVec(i)
    (!noCompressTypeVec(i), isPairableStart)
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
    if (i == 0) false.B else pairStatePrefix(i - 1)._2
  })
  val tokenIsSecondAtStart = VecInit((0 until RenameWidth).map { i =>
    tokenStart(i) && !noCompressTypeVec(i) && openPairBeforeLane(i)
  })

  val unsafeMaskBits = Cat(io.in.zip(allowInterruptsVec).map { case (in, allow) => in.valid && !allow }.reverse)
  val actualMaskBits = Cat(actualValidVec.reverse)
  val validMaskBits = Cat(validVec.reverse)
  val rvcMaskBits = Cat(io.in.map(in => in.valid && in.bits.isRVC).reverse)

  // For every valid lane this is exactly the old per-lane phase result: an open pair
  // is the first slot, while a closed pair on a non-solo lane is the second slot.
  // Simple continuations preserve the pair state and inherit the same slot.
  val secondAtLane = VecInit((0 until RenameWidth).map { i =>
    !pairStatePrefix(i)._2 && !noCompressTypeVec(i)
  })
  val secondMask = Cat(secondAtLane.reverse)

  // Every lane starts an entry iff it starts a token and is not the second slot
  // of an already-open pair.  The symmetric upper-triangle recurrence computes
  // the shared interval OR once for each (i, j) pair.
  val entryHeadVec = VecInit((0 until RenameWidth).map { i =>
    tokenStart(i) && !tokenIsSecondAtStart(i)
  })
  val entryHeadBetween = Wire(Vec(RenameWidth, Vec(RenameWidth, Bool())))
  for (i <- 0 until RenameWidth) {
    entryHeadBetween(i)(i) := false.B
    var anyEntryHead = false.B
    for (j <- (i + 1) until RenameWidth) {
      anyEntryHead = anyEntryHead || entryHeadVec(j)
      entryHeadBetween(i)(j) := anyEntryHead
      entryHeadBetween(j)(i) := anyEntryHead
    }
  }
  val sameEntryMask = VecInit((0 until RenameWidth).map { i =>
    VecInit((0 until RenameWidth).map { j => !entryHeadBetween(i)(j) }).asUInt
  })

  for (i <- 0 until RenameWidth) {
    val mask = sameEntryMask(i)
    val former = mask & validMaskBits & ~secondMask
    val latter = mask & validMaskBits & secondMask
    val members = former | latter
    val actual = mask & actualMaskBits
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
      // A flushed lane is forced no-compress, hence it is always a former solo slot.
      io.out.slotNeedFlush(i) := Cat(false.B, slotNeedsFlushVec(i))
      io.out.interruptSafe(i) := !(members & unsafeMaskBits).orR
      io.out.slotHeadRvcMask(i) := Cat((PriorityEncoderOH(latter) & rvcMaskBits).orR,
        (PriorityEncoderOH(former) & rvcMaskBits).orR)
      io.out.complexSlotHasDest(i) := (Mux(formerComplex, former, latter) & complexVec.asUInt & hasDestFromStart.asUInt).orR
      io.out.noCompressReason(i) := Mux(hasLatter || PopCount(former) > 1.U, NoCompressReason.compressed,
        Mux(noCompressTypeVec(i), NoCompressReason.cannotCompress, NoCompressReason.noEnoughInstr))
    }
  }
}
