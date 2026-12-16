// Copyright (c) 2024-2025 Beijing Institute of Open Source Chip (BOSC)
// Copyright (c) 2020-2025 Institute of Computing Technology, Chinese Academy of Sciences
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

package xiangshan.frontend.ifu

import chisel3._
import chisel3.util._
import utility.SignExt
import xiangshan.backend.fu.NewCSR.TrigMatch
import xiangshan.frontend.GuardedPc
import xiangshan.frontend.GuardedPcInit
import xiangshan.frontend.PrunedAddr
import xiangshan.frontend.PrunedAddrInit
import xiangshan.frontend.bpu.BranchAttribute

trait PreDecodeHelper extends HasIfuParameters {
  def isRVC(inst: UInt): Bool = inst(1, 0) =/= 3.U

  def getJalOffset(inst: UInt, isRvc: Bool): PrunedAddr = {
    val rvcOffset = Cat(inst(12), inst(8), inst(10, 9), inst(6), inst(7), inst(2), inst(11), inst(5, 3), 0.U(1.W))
    val rviOffset = Cat(inst(31), inst(19, 12), inst(20), inst(30, 21), 0.U(1.W))
    val maxWidth  = rviOffset.getWidth
    PrunedAddrInit(SignExt(Mux(isRvc, SignExt(rvcOffset, maxWidth), SignExt(rviOffset, maxWidth)), GuardedVAddrBits))
  }

  def getBrOffset(inst: UInt, isRvc: Bool): PrunedAddr = {
    val rvcOffset = Cat(inst(12), inst(6, 5), inst(2), inst(11, 10), inst(4, 3), 0.U(1.W))
    val rviOffset = Cat(inst(31), inst(7), inst(30, 25), inst(11, 8), 0.U(1.W))
    val maxWidth  = rviOffset.getWidth
    PrunedAddrInit(SignExt(Mux(isRvc, SignExt(rvcOffset, maxWidth), SignExt(rviOffset, maxWidth)), GuardedVAddrBits))
  }
}

trait IfuHelper extends HasIfuParameters with PreDecodeHelper {
  private object ShiftType {
    val NoShift     = 0.U(2.W)
    val ShiftRight1 = 1.U(2.W)
    val ShiftRight2 = 2.U(2.W)
    val ShiftRight3 = 3.U(2.W)
  }

  def mergeInstrRange(needMerge: Bool, firstRange: UInt, secondRange: UInt, firstSize: UInt): UInt =
    Mux(needMerge, (secondRange << firstSize) | firstRange, firstRange)

  def getTotalEndPos(fetchBlock: Vec[FetchBlock]): UInt = {
    val firstEndPos = fetchBlock(0).takenCfiOffset.bits
    Mux(fetchBlock(1).valid, fetchBlock(0).size + fetchBlock(1).takenCfiOffset.bits, firstEndPos)
  }

  def genPredMask(
      firstFlag:  Bool,
      firstIdx:   UInt,
      secondFlag: Bool,
      secondIdx:  UInt,
      select:     Vec[Bool]
  ): Vec[Bool] =
    VecInit.tabulate(FetchBlockInstNum) { i =>
      ((firstIdx === i.U) && !select(i) && firstFlag) || ((secondIdx === i.U) && select(i) && secondFlag)
    }

  def bitMask(index: UInt, blockSize: Int, numBlocks: Int): UInt = {
    val selectOH = UIntToOH(index)
    val blocks   = VecInit((0 until numBlocks).map(i => Mux(selectOH(i), Fill(blockSize, 1.U(1.W)), 0.U(blockSize.W))))
    Cat(blocks.reverse)
  }
  def catPC(low: UInt, high: UInt, high1: UInt): GuardedPc =
    GuardedPcInit(Mux(
      low(PcCutPoint),
      Cat(high1, low(PcCutPoint - 1, 0)),
      Cat(high, low(PcCutPoint - 1, 0))
    ))

  def getInstrPc(instr: Instruction, fetchBlock: Vec[FetchBlock]): GuardedPc = {
    val pcLower = instr.lowerPC
    Mux(
      instr.isCrossBlockInstr,
      GuardedPcInit(fetchBlock(1).startVAddr.toUInt - 2.U),
      catPC(
        pcLower,
        Mux(instr.blockSel, fetchBlock(1).pcUpperBits, fetchBlock(0).pcUpperBits),
        Mux(instr.blockSel, fetchBlock(1).pcUpperBitsPlus1, fetchBlock(0).pcUpperBitsPlus1)
      )
    )
  }

  def catPC(lowVec: Vec[UInt], high: UInt, high1: UInt): Vec[GuardedPc] =
    VecInit(lowVec.map(catPC(_, high, high1)))

  def cutICacheData(cacheline: UInt): Vec[UInt] = {
    // FIXME: !HasCExtension
    require(HasCExtension)
    val result  = Wire(Vec(ICacheLineBytes / 2, UInt(32.W)))
    val dataVec = cacheline.asTypeOf(Vec(ICacheLineBytes / 2, UInt(16.W)))
    (0 until ICacheLineBytes / 2 - 1).foreach(i =>
      result(i) := Cat(dataVec(i + 1), dataVec(i))
    )
    result(ICacheLineBytes / 2 - 1) := Cat(dataVec(0), dataVec(ICacheLineBytes / 2 - 1))
    result
  }

  def selectInstrData(
      instr:              Instruction,
      firstData:          Vec[UInt],
      secondData:         Vec[UInt],
      secondStartRviData: UInt
  ): UInt =
    Mux(
      !instr.blockSel,
      Mux(
        instr.isCrossBlockInstr,
        Cat(secondStartRviData, firstData(instr.cacheIndex)(15, 0)),
        firstData(instr.cacheIndex)
      ),
      secondData(instr.cacheIndex)
    )

  def genBaseInstrData(
      instrVec:           Vec[Instruction],
      firstData:          Vec[UInt],
      secondData:         Vec[UInt],
      secondStartRviData: UInt
  ): Vec[UInt] =
    VecInit((0 until IBufferEnqueueWidth).map { i =>
      selectInstrData(instrVec(i), firstData, secondData, secondStartRviData)
    })

  def alignData[T <: Data](indataVec: Vec[T], shiftNum: UInt, default: T): Vec[T] = {
    require(shiftNum.getWidth == 2)
    val dataVec = VecInit((0 until IBufferEnqueueWidth).map(i =>
      if (i < indataVec.length) indataVec(i) else 0.U.asTypeOf(default)
    ))
    VecInit((0 until IBufferEnqueueWidth).map { i =>
      MuxLookup(shiftNum, 0.U.asTypeOf(default))(Seq(
        ShiftType.NoShift     -> dataVec(i),
        ShiftType.ShiftRight1 -> (if (i == 0) 0.U.asTypeOf(default) else dataVec(i - 1)),
        ShiftType.ShiftRight2 -> (if (i < 2) 0.U.asTypeOf(default) else dataVec(i - 2)),
        ShiftType.ShiftRight3 -> (if (i < 3) 0.U.asTypeOf(default) else dataVec(i - 3))
      ))
    })
  }

  def alignInstrCompact(indata: InstrCompactBundle, shiftNum: UInt): InstrCompactBundle = {
    val out = Wire(new InstrCompactBundle(IBufferEnqueueWidth))
    out.instrIndex     := alignData(indata.instrIndex, shiftNum, 0.U.asTypeOf(new InstrIndexEntry))
    out.instrIsRvc     := alignData(indata.instrIsRvc, shiftNum, false.B)
    out.selectBlock    := alignData(indata.selectBlock, shiftNum, false.B)
    out.instrPcLower   := alignData(indata.instrPcLower, shiftNum, 0.U((PcCutPoint + 1).W))
    out.instrEndOffset := alignData(indata.instrEndOffset, shiftNum, 0.U(log2Ceil(FetchBlockInstNum).W))
    out
  }

  // Compact the raw halfword slots from InstrBoundary before applying the fetch range.
  def compact(in: Vec[Instruction], fire: Bool): Vec[Instruction] = {
    val n = in.length
    require(n == FetchBlockInstNum && n % 2 == 0)
    val validVec = VecInit(in.map(_.valid))

    // S0: rank(i) counts valid slots strictly before i. With only 16/32-bit instructions,
    // two adjacent slots cannot both be invalid. Each pair contributes one entry, plus one more for 11.
    // Example in fetch order, with '-' marking invalid slots:
    //   pairIdx       0    1    2    3    4
    //   validVec     10   11   01   11   01
    //   bothValid     0    1    0    1    0
    //   extraBefore   0    0    1    1    2
    //   rank         0-   12   -3   45   -6
    val bothValid = (0 until n / 2).map(pairIdx => validVec(2 * pairIdx) && validVec(2 * pairIdx + 1))

    // Count only the extra entries in the p pairs preceding pair p. Both slots share this count.
    //   rank(2p)     = p + extraBefore(p)
    //   rank(2p + 1) = p + extraBefore(p) + validVec(2p)
    val extraBefore = bothValid.indices.map(pairIdx => if (pairIdx == 0) 0.U else PopCount(bothValid.take(pairIdx)))

    val inReg = RegEnable(in, fire)
    val out   = Wire(Vec(n, new Instruction))
    for (outIdx <- 0 until n) {
      // Slot 0 is valid even for a carried half RVI. Each subsequent entry advances one or two slots.
      val instrRange = outIdx until Math.min(2 * outIdx + 1, n)
      val validOH = instrRange.map { i =>
        // Compare rank(i) with outIdx by subtracting the fixed pair count at elaboration time.
        val pairIdx  = i / 2
        val required = outIdx - pairIdx
        if (i % 2 == 0) {
          validVec(i) && (extraBefore(pairIdx) === required.U)
        } else {
          // For an odd slot, compare both cases of extraBefore(pairIdx) + validVec(i - 1) == required
          // in parallel. Since i is odd and i <= 2 * outIdx, required is at least 1.
          validVec(i) && Mux(
            validVec(i - 1),
            extraBefore(pairIdx) === (required - 1).U,
            extraBefore(pairIdx) === required.U
          )
        }
      }

      // S1: select the instruction using the one-hot mask captured on the same fire as the data.
      val validOHReg = RegEnable(VecInit(validOH), fire)
      out(outIdx)       := Mux1H(validOHReg, instrRange.map(inReg(_)))
      out(outIdx).valid := validOHReg.reduce(_ || _)
    }
    out
  }

  def align[T <: Data](in: Vec[T], shamt: UInt): Vec[T] = {
    require(IBufferEnqueueWidth - FetchBlockInstNum == 4)
    require(shamt.getWidth == 2)

    val zero = 0.U.asTypeOf(in(0))

    val s0 = VecInit(in ++ Seq.fill(4)(zero))
    val s1 = VecInit(Seq.fill(1)(zero) ++ in ++ Seq.fill(3)(zero))
    val s2 = VecInit(Seq.fill(2)(zero) ++ in ++ Seq.fill(2)(zero))
    val s3 = VecInit(Seq.fill(3)(zero) ++ in ++ Seq.fill(1)(zero))

    Mux1H(UIntToOH(shamt), Seq(s0, s1, s2, s3))
  }

  // The PC comparison splits the address at the cache line boundary (low bits come from
  // `Instruction.index`, the high bits are compared once per fetch block).
  def frontendTriggerHighCmp(fetchBlock: FetchBlock, tdata: UInt): FrontendTriggerHighCmp = {
    val highPC    = fetchBlock.pcUpperBits(VAddrBits - PcCutPoint - 1, 0)
    val highPC1   = fetchBlock.pcUpperBitsPlus1(VAddrBits - PcCutPoint - 1, 0)
    val highTdata = tdata(VAddrBits - 1, PcCutPoint)
    val result    = Wire(new FrontendTriggerHighCmp)
    result.pcEq  := highPC === highTdata
    result.pc1Eq := highPC1 === highTdata
    result.pcGt  := highPC > highTdata
    result.pc1Gt := highPC1 > highTdata
    result.pcLt  := highPC < highTdata
    result.pc1Lt := highPC1 < highTdata
    result
  }

  def frontendTriggerCmpConsecutive(
      instrVec:   Vec[Instruction],
      tdata:      UInt,
      firstHigh:  FrontendTriggerHighCmp,
      secondHigh: FrontendTriggerHighCmp,
      matchType:  UInt,
      enable:     Bool
  ): Vec[Bool] = {
    // Only the two possible high parts (orig and orig + 1) need to be compared.
    val pcVecWidth = instrVec.length
    val highBits   = PcCutPoint
    val lowTdata   = tdata(highBits - 1, 0)

    val highPCEqualVec    = Wire(Vec(pcVecWidth, Bool()))
    val highPC1EqualVec   = Wire(Vec(pcVecWidth, Bool()))
    val highPCGreaterVec  = Wire(Vec(pcVecWidth, Bool()))
    val highPC1GreaterVec = Wire(Vec(pcVecWidth, Bool()))
    val highPCLessVec     = Wire(Vec(pcVecWidth, Bool()))
    val highPC1LessVec    = Wire(Vec(pcVecWidth, Bool()))

    for (i <- 0 until pcVecWidth) {
      val high = Mux(instrVec(i).blockSel, secondHigh, firstHigh)
      highPCEqualVec(i)    := high.pcEq
      highPC1EqualVec(i)   := high.pc1Eq
      highPCGreaterVec(i)  := high.pcGt
      highPC1GreaterVec(i) := high.pc1Gt
      highPCLessVec(i)     := high.pcLt
      highPC1LessVec(i)    := high.pc1Lt
    }

    val lowPCVec = Wire(Vec(pcVecWidth, UInt(highBits.W)))
    lowPCVec.zipWithIndex.foreach { case (low, i) => low := instrVec(i).lowerPC(PcCutPoint - 1, 0) }

    val carryVec = Wire(Vec(pcVecWidth, Bool()))
    carryVec.zipWithIndex.foreach { case (carry, i) =>
      carry := instrVec(i).lowerPC(PcCutPoint)
    }

    val lowPCEqualVec   = Wire(Vec(pcVecWidth, Bool()))
    val lowPCGreaterVec = Wire(Vec(pcVecWidth, Bool()))
    val lowPCLessVec    = Wire(Vec(pcVecWidth, Bool()))

    lowPCEqualVec.zipWithIndex.foreach { case (l, i) => l := lowPCVec(i) === lowTdata }
    lowPCGreaterVec.zipWithIndex.foreach { case (l, i) => l := lowPCVec(i) >= lowTdata }
    lowPCLessVec.zipWithIndex.foreach { case (l, i) => l := lowPCVec(i) < lowTdata }

    val overallEqualVec   = Wire(Vec(pcVecWidth, Bool()))
    val overallGreaterVec = Wire(Vec(pcVecWidth, Bool()))
    val overallLessVec    = Wire(Vec(pcVecWidth, Bool()))

    overallEqualVec.zipWithIndex.foreach { case (o, i) =>
      o := !carryVec(i) && highPCEqualVec(i) && lowPCEqualVec(i) ||
        carryVec(i) && highPC1EqualVec(i) && lowPCEqualVec(i)
    }

    overallGreaterVec.zipWithIndex.foreach { case (o, i) =>
      o := !carryVec(i) && (highPCGreaterVec(i) || highPCEqualVec(i) && lowPCGreaterVec(i)) ||
        carryVec(i) && (highPC1GreaterVec(i) || highPC1EqualVec(i) && lowPCGreaterVec(i))
    }

    overallLessVec.zipWithIndex.foreach { case (o, i) =>
      o := !carryVec(i) && (highPCLessVec(i) || highPCEqualVec(i) && lowPCLessVec(i)) ||
        carryVec(i) && (highPC1LessVec(i) || highPC1EqualVec(i) && lowPCLessVec(i))
    }

    val ret = Wire(Vec(pcVecWidth, Bool()))
    ret.zipWithIndex.foreach { case (r, i) =>
      r := MuxLookup(matchType, false.B)(
        Seq(
          TrigMatch.EQ.asUInt -> overallEqualVec(i),
          TrigMatch.GE.asUInt -> overallGreaterVec(i),
          TrigMatch.LT.asUInt -> overallLessVec(i)
        )
      ) && enable
    }
    ret
  }
}
