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

package xiangshan.frontend.bpu.sc

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility.DataHoldBypass
import utility.ChiselDB
import utility.XSPerfAccumulate
import utility.sram.SRAMTemplate
import xiangshan.frontend.PrunedAddr
import xiangshan.frontend.bpu.FoldedHistoryInfo
import xiangshan.frontend.bpu.WriteBuffer
import xiangshan.frontend.bpu.history.phr.PhrAllFoldedHistories

class ScTable(
    numSets:   Int,
    numWays:   Int,
    tableType: String,
    tableIdx:  Int
)(implicit p: Parameters)
    extends ScModule with HasScParameters with Helpers {
  class ScTableIO extends ScBundle {
    val predictReadReq:  Valid[ScTableReq] = Flipped(Valid(new ScTableReq(numSets, numWays)))
    val predictReadResp: Vec[ScEntry]      = Output(Vec(numWays, new ScEntry()))
    val trainReadReq:    Valid[ScTableReq] = Flipped(Valid(new ScTableReq(numSets, numWays)))
    val trainReadResp:   Vec[ScEntry]      = Output(Vec(numWays, new ScEntry()))
    val update:          ScTableTrain      = Input(new ScTableTrain(numSets, numWays))
    val sramResetDone:   Bool              = Output(Bool())
    val writeTrace: Option[Vec[Valid[ScTableWriteTrace]]] = Option.when(EnableScTrace)(
      Output(Vec(NumBanks, Valid(new ScTableWriteTrace(numSets, numWays))))
    )
  }

  val io = IO(new ScTableIO())

  println(f"Sc$tableType[$tableIdx]:")
  println(f"  Size(set, bank, way): $numSets * $NumBanks * $numWays")
  println(f"  Address fields:")
  addrFields.show(indent = 4)

  def numRows: Int = numSets

  // Permit isolated test elaborations without reusing a cached SRAM Definition
  // from another Chisel circuit. Production macro names retain their suffix.
  protected def sramSuffix: String = "bpu_sc"

  private val sram = Seq.fill(NumBanks)(
    Module(new SRAMTemplate(
      new ScEntry(),
      set = numRows,
      way = numWays,
      singlePort = true,
      shouldReset = true,
      withClockGate = true,
      hasMbist = hasMbist,
      hasSramCtl = hasSramCtl,
      suffix = Option(sramSuffix)
    ))
  )

  private val writeBuffer = Seq.tabulate(NumBanks)(bankIdx =>
    Module(new WriteBuffer(
      new ScTableSramWriteReq(numRows, numWays),
      WriteBufferSize,
      numPorts = 1,
      numWays = numWays,
      hasWayMask = true,
      nameSuffix = s"sc${tableType}${tableIdx}_${bankIdx}",
      numLookupPorts = 2,
      enableDiscardTrace = EnableScTrace,
      reuseDrainedEntry = ReuseDrainedWriteBufferEntry,
      forwardDrainedEntry = ForwardDrainedWriteBufferEntry
    ))
  )

  // read path table by setIndex
  sram.zipWithIndex.foreach { case (bank, bankIdx) =>
    val predictReadValid = io.predictReadReq.valid && io.predictReadReq.bits.bankMask(bankIdx)
    val trainReadValid   = io.trainReadReq.valid && io.trainReadReq.bits.bankMask(bankIdx)
    bank.io.r.req.valid       := predictReadValid || trainReadValid
    bank.io.r.req.bits.setIdx := Mux(predictReadValid, io.predictReadReq.bits.setIdx, io.trainReadReq.bits.setIdx)
    assert(!(predictReadValid && trainReadValid), s"read conflict in sc${tableType}${tableIdx}_${bankIdx}")
  }

  io.sramResetDone := sram.map(_.io.resetDone).reduce(_ && _)

  private val predictReadBankMaskNext = RegEnable(io.predictReadReq.bits.bankMask, io.predictReadReq.valid)
  private val predictReadSetIdxNext = RegEnable(io.predictReadReq.bits.setIdx, io.predictReadReq.valid)
  private val predictReadValidNext = RegNext(io.predictReadReq.valid, init = false.B)
  private val trainReadBankMaskNext = RegEnable(io.trainReadReq.bits.bankMask, io.trainReadReq.valid)
  private val trainReadSetIdxNext = RegEnable(io.trainReadReq.bits.setIdx, io.trainReadReq.valid)
  private val trainReadValidNext = RegNext(io.trainReadReq.valid, init = false.B)

  // SRAM writes can wait behind prediction/training reads. Bypass their latest
  // values rather than training from stale SRAM and overwriting pending updates.
  writeBuffer.zipWithIndex.foreach { case (buffer, bank) =>
    buffer.io.lookup.foreach(_.bits := 0.U.asTypeOf(new ScTableSramWriteReq(numRows, numWays)))
    buffer.io.lookup(0).valid := predictReadValidNext && predictReadBankMaskNext(bank)
    buffer.io.lookup(0).bits.setIdx := predictReadSetIdxNext
    buffer.io.lookup(1).valid := trainReadValidNext && trainReadBankMaskNext(bank)
    buffer.io.lookup(1).bits.setIdx := trainReadSetIdxNext
  }
  private def forwardedData(port: Int): Seq[Vec[ScEntry]] = sram.zip(writeBuffer).map { case (bank, buffer) =>
    val response = buffer.io.lookupResp(port)
    VecInit(bank.io.r.resp.data.zipWithIndex.map { case (entry, way) =>
      Mux(response.valid && response.bits.wayMask.get(way),
        response.bits.wayData.get(way).asTypeOf(new ScEntry), entry)
    })
  }
  private val predictReadData = Mux1H(predictReadBankMaskNext, forwardedData(0))
  // Preserve the prediction response across s1 stalls while training reads share the SRAM banks.
  io.predictReadResp := DataHoldBypass(predictReadData, predictReadValidNext)

  io.trainReadResp := Mux1H(trainReadBankMaskNext, forwardedData(1))

  // update path table
  private val updateValid    = io.update.valid && io.update.wayMask.reduce(_ || _)
  private val updateIdx      = io.update.setIdx
  private val updateWayMask  = io.update.wayMask
  private val updateBankMask = io.update.bankMask

  writeBuffer.zip(updateBankMask.asBools).foreach {
    case (buffer, bankEnable) =>
      val writeValid = updateValid && bankEnable
      buffer.io.write.head.valid       := writeValid
      buffer.io.write.head.bits.setIdx := updateIdx
      buffer.io.write.head.bits.wayMask.get := Mux(
        writeValid,
        updateWayMask,
        VecInit.fill(numWays)(false.B)
      )
      buffer.io.write.head.bits.wayData.get := Mux(
        writeValid,
        VecInit(io.update.entryVec.map(_.asUInt)),
        VecInit.fill(numWays)(0.U.asTypeOf(new ScEntry()).asUInt)
      )
  }

  sram.zip(writeBuffer).zipWithIndex.foreach {
    case ((bank, buffer), i) =>
      bank.io.w.req.valid            := buffer.io.read.head.valid && !bank.io.r.req.valid
      bank.io.w.req.bits.setIdx      := buffer.io.read.head.bits.setIdx
      bank.io.w.req.bits.waymask.get := buffer.io.read.head.bits.wayMask.get.asUInt
      bank.io.w.req.bits.data        := VecInit(buffer.io.read.head.bits.wayData.get.map(_.asTypeOf(new ScEntry())))
      buffer.io.read.head.ready      := bank.io.w.req.ready && !bank.io.r.req.valid
      buffer.io.read.head.ready      := bank.io.w.req.ready && !bank.io.r.req.valid

      io.writeTrace.foreach { events =>
        val trace = events(i)
        trace.bits.bank := i.U
        trace.bits.full := buffer.io.full.head
        trace.bits.fullMiss := buffer.io.overwrite.head
        trace.bits.readBlockedDrain := bank.io.r.req.valid
        trace.bits.update := buffer.io.write.head
        trace.bits.drain.valid := buffer.io.read.head.fire
        trace.bits.drain.bits := buffer.io.read.head.bits
        trace.bits.discarded := buffer.io.discarded.get.head
        trace.valid := trace.bits.update.valid || trace.bits.drain.valid || trace.bits.discarded.valid
        val table = ChiselDB.createTable(
          s"ScTableWriteTrace_${tableType}_${tableIdx}_${i}", new ScTableWriteTrace(numSets, numWays), true
        )
        table.log(data = trace.bits, en = trace.valid, clock = clock, reset = reset)
      }
  }
}
