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

package xiangshan.backend.fu.NewCSR

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import xiangshan.XSModule
import xiangshan.backend.ctr.CtrPushBundle

class CtrEntryBundle extends Bundle {
  val srcPc = UInt(63.W)
  val tgtPc = UInt(63.W)
  val itype = UInt(4.W)
}

class CtrEntryStorage(implicit p: Parameters) extends XSModule {
  private val banks = ctrParams.writeWidth
  private val bankBits = log2Ceil(banks)
  private val rows = ctrParams.maxDepth / banks

  val io = IO(new Bundle {
    val wrptr = Input(UInt(8.W))
    val depthMask = Input(UInt(8.W))
    val clear = Input(Bool())
    val push = Input(Vec(banks, Valid(new CtrPushBundle)))
    val index = Input(UInt(8.W))
    // Bits 0, 1 and 2 select ctrsource, ctrtarget and ctrdata.
    val writeMask = Input(UInt(3.W))
    val writeData = Input(UInt(64.W))
    val readData = Output(Vec(3, UInt(64.W)))
  })

  private def slot(address: UInt): UInt = (address & io.depthMask)(ctrParams.ptrWidth - 1, 0)
  private def row(address: UInt): UInt = address(ctrParams.ptrWidth - 1, bankBits)
  private def bankHit(address: UInt, bank: Int): Bool =
    if (banks == 1) true.B else address(bankBits - 1, 0) === bank.U

  private val swSlot = slot(io.wrptr - io.index - 1.U)
  private val inRange = io.index <= io.depthMask
  private val hwSlots = io.push.indices.map(i => slot(io.wrptr + i.U))

  // Commit supplies a contiguous prefix, and drains before any CSR mutation.
  for (i <- 1 until banks) {
    assert(!io.push(i).valid || io.push(i - 1).valid)
  }
  assert(!(io.push.map(_.valid).reduce(_ || _) && (io.writeMask.orR || io.clear)))

  private val readBanks = (0 until banks).map { b =>
    val hits = io.push.indices.map(i => io.push(i).valid && bankHit(hwSlots(i), b))
    val hwWrite = hits.reduce(_ || _)
    val hwEntry = Mux1H(hits, io.push.map(_.bits))
    val swMask = Mux(bankHit(swSlot, b) && inRange, io.writeMask, 0.U)
    val writeMask = Mux(hwWrite, "b111".U, swMask)
    val writeRow = Mux(hwWrite, Mux1H(hits, hwSlots.map(row)), row(swSlot))
    val writeEntry = Wire(new CtrEntryBundle)
    writeEntry.srcPc := Mux(hwWrite, hwEntry.sourcePC(63, 1), io.writeData(63, 1))
    writeEntry.tgtPc := Mux(hwWrite, hwEntry.targetPC(63, 1), io.writeData(63, 1))
    writeEntry.itype := (if (ctrParams.hasType) Mux(hwWrite, hwEntry.itype, io.writeData(3, 0)) else 0.U)

    val readRow = row(swSlot)
    val entries = Reg(Vec(rows, new CtrEntryBundle))
    when(writeMask(0)) { entries(writeRow).srcPc := writeEntry.srcPc }
    when(writeMask(1)) { entries(writeRow).tgtPc := writeEntry.tgtPc }
    when(writeMask(2)) { entries(writeRow).itype := writeEntry.itype }
    val readEntry = entries(readRow)

    // Keep validity independent of the payload. After SCTRCLR each software
    // write makes only its own field visible, even when the source V bit is 0.
    val srcV = RegInit(VecInit(Seq.fill(rows)(false.B)))
    val zeroMask = RegInit(VecInit(Seq.fill(rows)("b111".U(3.W))))
    when(io.clear) {
      srcV.foreach(_ := false.B)
      zeroMask.foreach(_ := "b111".U)
    }.elsewhen(writeMask.orR) {
      zeroMask(writeRow) := zeroMask(writeRow) & ~writeMask
      when(writeMask(0)) {
        srcV(writeRow) := hwWrite || io.writeData(0)
      }
    }

    val visible = ~zeroMask(readRow)
    val data = VecInit(Seq(
      Mux(visible(0), Cat(readEntry.srcPc, srcV(readRow)), 0.U(64.W)),
      Mux(visible(1), Cat(readEntry.tgtPc, false.B), 0.U(64.W)),
      Mux(visible(2), readEntry.itype, 0.U(64.W)),
    ))
    bankHit(swSlot, b) -> data
  }
  io.readData := Mux(inRange, Mux1H(readBanks), 0.U.asTypeOf(io.readData))
}
