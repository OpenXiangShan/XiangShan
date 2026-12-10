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

package xiangshan.frontend.bpu.tage

import chisel3._
import chisel3.util._
import chisel3.util.experimental.BoringUtils
import org.chipsalliance.cde.config.Parameters
import utility.XSPerfAccumulate
import utility.sram.FoldedSRAMTemplate
import utility.sram.SRAMTemplate
import xiangshan.frontend.bpu.TageTableInfo
import xiangshan.frontend.bpu.block2.SramMirror

/** One TAGE table.
  *
  * With `mirrorOf` set, the table is a read-only copy of that table: its arrays take exactly the writes that land in
  * the original's, and whatever it would write itself is discarded. See [[SramMirror]].
  */
class TageTable(
    tableIdx:          Int,
    implicit val info: TageTableInfo, // declare info as implicit val to pass it to Bundles / methods like TableReadReq
    mirrorOf:          Option[TageTable] = None
)(implicit p: Parameters) extends TageModule with TableHelper {
  class TageTableIO extends TageBundle {
    val readReq:  Vec[Valid[TableReadReq]] = Flipped(Vec(2, Valid(new TableReadReq)))
    val readResp: Vec[TableReadResp]       = Output(Vec(2, new TableReadResp))

    val writeReq: Vec[Valid[WayWriteReq]] = Flipped(Vec(NumWays, Valid(new WayWriteReq)))

    val usefulResetStart:    Bool = Input(Bool())
    val usefulResetInFlight: Bool = Output(Bool())

    val sramResetDone: Bool = Output(Bool())
  }

  val io: TageTableIO = IO(new TageTableIO)

  println(f"TageTable[$tableIdx]:")
  println(f"  Size(set, bank, way): $NumSets * $NumBanks * $NumWays = ${info.Size}")
  println(f"  History length: ${info.HistoryLength}")
  println(f"  Address fields:")
  addrFields.show(indent = 4)

  private val entrySram =
    Seq.tabulate(NumBanks, NumWays) { (bankIdx, wayIdx) =>
      Module(new SRAMTemplate(
        new TageEntry,
        set = NumSets,
        way = 1,
        singlePort = mirrorOf.isEmpty,
        conflictBehavior = SramMirror.conflictBehavior(mirrorOf.isDefined),
        shouldReset = true,
        withClockGate = true,
        hasMbist = hasMbist,
        hasSramCtl = hasSramCtl,
        suffix = Option("bpu_tage_entry")
      )).suggestName(s"tage_entry_sram_bank${bankIdx}_way${wayIdx}")
    }

  // Folding multiple ways of an SRAM with too small a data width together results in better area efficiency.
  private val usefulCtrSram =
    Seq.tabulate(NumBanks, NumWays) { (bankIdx, wayIdx) =>
      Module(new FoldedSRAMTemplate(
        UsefulCounter(),
        set = NumSets,
        width = NumUsefulCtrSramFolds,
        way = 1,
        singlePort = mirrorOf.isEmpty,
        conflictBehavior = SramMirror.conflictBehavior(mirrorOf.isDefined),
        shouldReset = true,
        withClockGate = true,
        hasMbist = hasMbist,
        hasSramCtl = hasSramCtl,
        suffix = Option("bpu_tage_useful")
      )).suggestName(s"tage_useful_sram_bank${bankIdx}_way${wayIdx}")
    }

  private val usefulResetSetIdx       = RegInit(VecInit.fill(NumBanks)(0.U(SetIdxWidth.W)))
  private val usefulResetInFlightMask = RegInit(VecInit.fill(NumBanks)(false.B))

  io.usefulResetInFlight := usefulResetInFlightMask.reduce(_ || _)

  // A copy runs no sweep of its own, but it reads as zero wherever the original does, since that is what the original
  // would have answered.
  private val readZeroMask =
    mirrorOf.map(m => BoringUtils.tapAndRead(m.usefulResetInFlightMask)).getOrElse(usefulResetInFlightMask)
  private val readZeroStart =
    mirrorOf.map(m => BoringUtils.tapAndRead(m.io.usefulResetStart)).getOrElse(io.usefulResetStart)
  private val readDuringUsefulReset = io.readReq.map { readReq =>
    readReq.valid && (readZeroStart || (readReq.bits.bankMask & readZeroMask.asUInt).orR)
  }

  // use a write buffer to store a entrySram write request
  private val writeBuffers =
    Seq.tabulate(NumBanks, NumWays) { (bankIdx, wayIdx) =>
      Module(new TageWriteBuffer(WriteBufferSize))
        .suggestName(s"writeBuffers_bank${bankIdx}_way${wayIdx}")
    }

  // read
  entrySram.zip(usefulCtrSram).zipWithIndex.foreach { case ((entryBank, usefulBank), bankIdx) =>
    val readValid = VecInit(
      io.readReq(0).valid && io.readReq(0).bits.bankMask(bankIdx),
      io.readReq(1).valid && io.readReq(1).bits.bankMask(bankIdx)
    )
    val readSetIdx = Mux(readValid(0), io.readReq(0).bits.setIdx, io.readReq(1).bits.setIdx)

    entryBank.foreach { way =>
      way.io.r.req.valid       := readValid.reduce(_ || _)
      way.io.r.req.bits.setIdx := readSetIdx
    }
    usefulBank.foreach { way =>
      way.io.r.req.valid       := readValid.reduce(_ || _) && !usefulResetInFlightMask(bankIdx)
      way.io.r.req.bits.setIdx := readSetIdx
    }

    // read write buffer
    writeBuffers(bankIdx).foreach(buffer => buffer.io.lookupSetIdx := readSetIdx)

    assert(!(readValid(0) && readValid(1)), s"read conflict in tage_table_${tableIdx}_bank_${bankIdx}")
  }

  // delay one cycle for better timing
  private val writeReqValid = VecInit(io.writeReq.map(req => RegNext(req.valid, init = false.B)))
  private val writeReq      = VecInit(io.writeReq.map(req => RegEnable(req.bits, req.valid)))

  // write to write buffer
  writeBuffers.zipWithIndex.foreach { case (bankBuffers, bankIdx) =>
    bankBuffers.zipWithIndex.foreach { case (buffer, wayIdx) =>
      val req        = writeReq(wayIdx)
      val writeValid = writeReqValid(wayIdx) && req.bankMask(bankIdx)

      buffer.io.write.valid := writeValid
      buffer.io.write.bits.fromWayWriteReq(req)
      buffer.io.resetUseful := io.usefulResetStart || usefulResetInFlightMask(bankIdx)
    }
  }

  private val readBankMaskNext = io.readReq.map(req => RegEnable(req.bits.bankMask, req.valid))
  private val readValidNext    = io.readReq.map(req => RegNext(req.valid, init = false.B))

  // A read request accesses both the SRAM and the write buffer; the write buffer
  // returns its read result on the next cycle.
  private val readBypass = io.readReq.indices.map { i =>
    VecInit((0 until NumWays).map { wayIdx =>
      val validByBank = VecInit(writeBuffers.map(_(wayIdx).io.lookupResp.valid))
      val entryByBank = writeBuffers.map(_(wayIdx).io.lookupResp.bits)
      val bypass      = Wire(Valid(new WriteBufferLookupResp))
      bypass.valid := readValidNext(i) && Mux1H(readBankMaskNext(i), validByBank)
      bypass.bits  := Mux1H(readBankMaskNext(i), entryByBank)
      bypass
    })
  }

  (0 until NumBanks).foreach { bankIdx =>
    when(io.usefulResetStart) {
      usefulResetInFlightMask(bankIdx) := true.B
      usefulResetSetIdx(bankIdx)       := 0.U
    }.elsewhen(usefulResetInFlightMask(bankIdx) && usefulCtrSram(bankIdx).head.io.w.req.fire) {
      when(usefulResetSetIdx(bankIdx) === (NumSets - 1).U) {
        usefulResetInFlightMask(bankIdx) := false.B
        usefulResetSetIdx(bankIdx)       := 0.U
      }.otherwise {
        usefulResetSetIdx(bankIdx) := usefulResetSetIdx(bankIdx) + 1.U
      }
    }

    (0 until NumWays).foreach { wayIdx =>
      val entryWay         = entrySram(bankIdx)(wayIdx)
      val usefulWay        = usefulCtrSram(bankIdx)(wayIdx)
      val buffer           = writeBuffers(bankIdx)(wayIdx)
      val bufferOut        = buffer.io.drain
      val entryDirty       = bufferOut.bits.entryDirty
      val usefulDirty      = bufferOut.bits.usefulDirty
      val usefulResetValid = io.usefulResetStart || usefulResetInFlightMask(bankIdx)

      // Complete both pending writes together. An unchanged field does not occupy its SRAM port.
      val entryReady  = !entryDirty || (!entryWay.io.r.req.valid && entryWay.io.w.req.ready)
      val usefulReady = !usefulDirty || (!usefulWay.io.r.req.valid && usefulWay.io.w.req.ready && !usefulResetValid)
      bufferOut.ready := entryReady && usefulReady

      val entryWriteValid  = bufferOut.fire && entryDirty
      val usefulWriteValid = bufferOut.fire && usefulDirty
      entryWay.io.w.apply(
        entryWriteValid,
        bufferOut.bits.tageEntry,
        bufferOut.bits.setIdx,
        1.U(1.W)
      )
      usefulWay.io.w.apply(
        usefulResetValid || usefulWriteValid,
        Mux(usefulResetValid, UsefulCounter.Zero, bufferOut.bits.usefulCtr),
        Mux(usefulResetValid, usefulResetSetIdx(bankIdx), bufferOut.bits.setIdx),
        1.U(1.W)
      )
      XSPerfAccumulate(s"entry_sram_write_bank${bankIdx}_way${wayIdx}", entryWay.io.w.req.fire)
      XSPerfAccumulate(s"useful_sram_write_bank${bankIdx}_way${wayIdx}", usefulWay.io.w.req.fire && !usefulResetValid)
    }
  }

  // A copy discards its own writes and takes the original's instead, overriding everything connected above. Its write
  // buffers are fed exactly what the original's are and drain when the original's do, so they hold the same pending
  // writes and a read here is bypassed exactly as the same read of the original would be.
  mirrorOf.foreach { original =>
    require(original.entrySram.flatten.size == entrySram.flatten.size, "a copy must have the original's shape")
    entrySram.flatten.zip(original.entrySram.flatten).foreach { case (copy, from) => SramMirror(copy.io.w, from.io.w) }
    usefulCtrSram.flatten.zip(original.usefulCtrSram.flatten).foreach { case (copy, from) =>
      SramMirror(copy.io.w, from.io.w)
    }
    writeBuffers.flatten.zip(original.writeBuffers.flatten).foreach { case (copy, from) =>
      copy.io.write       := BoringUtils.tapAndRead(from.io.write)
      copy.io.resetUseful := BoringUtils.tapAndRead(from.io.resetUseful)
      copy.io.drain.ready := BoringUtils.tapAndRead(from.io.drain.ready)
    }
  }

  io.readResp.zipWithIndex.foreach { case (resp, i) =>
    val readDuringUsefulResetNext = RegEnable(readDuringUsefulReset(i), io.readReq(i).valid)
    val sramEntries = Mux1H(
      readBankMaskNext(i),
      entrySram.map(bank => VecInit(bank.map(way => way.io.r.resp.data.head)))
    )
    val sramUsefulCtrs = Mux1H(
      readBankMaskNext(i),
      usefulCtrSram.map(bank => VecInit(bank.map(way => way.io.r.resp.data.head)))
    )

    resp.entries := VecInit(sramEntries.zip(readBypass(i)).map { case (sramEntry, bypassEntry) =>
      Mux(bypassEntry.valid && bypassEntry.bits.entryValid, bypassEntry.bits.tageEntry, sramEntry)
    })
    resp.usefulCtrs := Mux(
      readDuringUsefulResetNext,
      VecInit.fill(NumWays)(UsefulCounter.Zero),
      VecInit(sramUsefulCtrs.zip(sramEntries).zip(readBypass(i)).map { case ((sramUsefulCtr, sramEntry), bypassEntry) =>
        // A useful-only snapshot must belong to the entry supplied by SRAM.
        val sameEntry = bypassEntry.bits.entryValid ||
          (sramEntry.valid && sramEntry.tag === bypassEntry.bits.tageEntry.tag)
        val useBypass = bypassEntry.valid && bypassEntry.bits.usefulValid && sameEntry
        Mux(useBypass, bypassEntry.bits.usefulCtr, sramUsefulCtr)
      })
    )
  }

  io.sramResetDone := (
    entrySram.flatten.map(_.io.resetDone) ++ usefulCtrSram.flatten.map(_.io.resetDone)
  ).reduce(_ && _)

  XSPerfAccumulate("predict_read", io.readReq(0).valid)
  XSPerfAccumulate("train_read", io.readReq(1).valid)
  XSPerfAccumulate("write", io.writeReq.map(_.valid).reduce(_ || _))
  XSPerfAccumulate(s"tage_write_total_${tableIdx}", PopCount(io.writeReq.map(_.valid)))
  XSPerfAccumulate("overwrite", PopCount(writeBuffers.flatten.map(_.io.overwrite)))
  XSPerfAccumulate("predict_read_bypass_hit", PopCount(readBypass(0).map(_.valid)))
  XSPerfAccumulate("train_read_bypass_hit", PopCount(readBypass(1).map(_.valid)))
}
