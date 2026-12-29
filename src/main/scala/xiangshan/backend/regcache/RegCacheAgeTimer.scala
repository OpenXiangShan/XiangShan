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

package xiangshan.backend.regcache

import org.chipsalliance.cde.config.Parameters
import chisel3._
import chisel3.util._
import xiangshan._
import utils._

class RCAgeTimerReadPort(addrWidth: Int) extends Bundle {
  val ren  = Input(Bool())
  val addr = Input(UInt(addrWidth.W))
}

class RCAgeTimerWritePort(addrWidth: Int) extends Bundle {
  val wen  = Input(Bool())
  val addr = Input(UInt(addrWidth.W))
}

class RegCacheAgeTimer
(
  numEntries: Int,
  numReadPorts: Int,
  numWritePorts: Int,
  addrWidth: Int,
  holdOnBranchOrStoreDataRead: Boolean = false,
)(implicit p: Parameters) extends XSModule {
  val io = IO(new Bundle() {
    val readPorts = Vec(numReadPorts, new RCAgeTimerReadPort(addrWidth))
    val writePorts = Vec(numWritePorts, new RCAgeTimerWritePort(addrWidth))
    val validInfo = Vec(numEntries, Input(Bool()))
    val ageInfo = Vec(numEntries, Vec(numEntries, Output(Bool())))
  })

  require(numEntries % 4 == 0, "numEntries must be a multiple of 4")

  val ageTimer = RegInit(VecInit((0 until numEntries).map(i => (i / (numEntries / 4)).U(2.W))))
  val ageTimerNext = Seq.fill(numEntries)(Wire(UInt(2.W)))

  // Compact only the default integer timer; MemRegCacheAgeTimer keeps the exact original state.
  private val useCompactAgeInfo = holdOnBranchOrStoreDataRead && numEntries == IntRegCacheSize

  private val compactAgePhase = if (useCompactAgeInfo) {
    val phase = RegInit(0.U(2.W))
    phase := phase + 1.U
    Some(phase)
  } else None

  private val ageTimerExtra = if (useCompactAgeInfo) {
    None
  } else {
    val extra = RegInit(VecInit((0 until 4).map(_.U(2.W))))
    extra.foreach(i => i := i + 1.U)
    Some(extra)
  }

  // The compact integer path uses extra(g) = (compactAgePhase + g) mod 4 for g = 0..3.
  private val phaseGe01 = compactAgePhase.map(p => p === 3.U)
  private val phaseGe02 = compactAgePhase.map(p => p(1))
  private val phaseGe03 = compactAgePhase.map(p => p =/= 0.U)
  private val phaseGe12 = compactAgePhase.map(p => p === 2.U)
  private val phaseGe13 = compactAgePhase.map(p => p === 1.U || p === 2.U)
  private val phaseGe23 = compactAgePhase.map(p => p === 1.U)

  private def phaseGeFunc(lhsGroup: Int, rhsGroup: Int): Bool = (lhsGroup, rhsGroup) match {
    case (0, 0) | (1, 1) | (2, 2) | (3, 3) => true.B
    case (0, 1) => phaseGe01.get
    case (0, 2) => phaseGe02.get
    case (0, 3) => phaseGe03.get
    case (1, 2) => phaseGe12.get
    case (1, 3) => phaseGe13.get
    case (2, 3) => phaseGe23.get
    case _ if lhsGroup > rhsGroup => !phaseGeFunc(rhsGroup, lhsGroup)
    case _ => throw new IllegalArgumentException(s"unsupported RegCache age group pair: $lhsGroup, $rhsGroup")
  }

  // Follow DataPath's flattened integer source order. Suppress aging only
  // for branch and store-data reads, without changing data reads or write priority.
  private val ageReadPorts = if (holdOnBranchOrStoreDataRead) {
    val preservedSources = backendParams.intSchdParams.toSeq.flatMap(_.issueBlockParams)
      .flatMap(_.exuBlockParams.filterNot(_.fakeUnit))
      .flatMap(exu => Seq.fill(exu.numIntSrc)(exu.hasBrhFu || exu.hasStdFu))
    if (preservedSources.size != numReadPorts || !preservedSources.contains(true)) io.readPorts.toSeq
    else io.readPorts.zip(preservedSources).collect { case (port, true) => port }
  } else io.readPorts.toSeq
  val hasReadReq = (0 until numEntries).map { i =>
    ageReadPorts.map(r => r.ren && r.addr === i.U).reduce(_ || _)
  }
  private val notValidInfo = if (useCompactAgeInfo) Some(io.validInfo.map(v => !v)) else None
  val hasWriteReq = (0 until numEntries).map{ i => 
    io.writePorts.map(w => w.wen && w.addr === i.U).reduce(_ || _)
  }

  for ((atNext, i) <- ageTimerNext.zipWithIndex) {
    when(hasWriteReq(i)) {
      atNext := 0.U
    }.elsewhen(hasReadReq(i)) {
      atNext := ageTimer(i)
    }.elsewhen(ageTimer(i) === 3.U && io.validInfo(i)) {
      atNext := 3.U
    }.otherwise {
      atNext := ageTimer(i) + 1.U
    }
    ageTimer(i) := atNext
  }

  def age_cmp_func(row: Int, col: Int): Bool = {
    if (row == col)
      true.B
    else if (row < col) {
      val rowGroup = row / (numEntries / 4)
      val colGroup = col / (numEntries / 4)
      if (useCompactAgeInfo) {
        val notValid = notValidInfo.get
        val invalidRowOlder = notValid(row) && io.validInfo(col)
        val sameValidity = io.validInfo(row) === io.validInfo(col)
        val ordered = if (rowGroup == colGroup) {
          ageTimerNext(row) >= ageTimerNext(col)
        } else {
          val ageRowOlder = ageTimerNext(row) > ageTimerNext(col)
          val ageEqual = ageTimerNext(row) === ageTimerNext(col)
          ageRowOlder || (ageEqual && phaseGeFunc(rowGroup, colGroup))
        }
        invalidRowOlder || (sameValidity && ordered)
      } else {
        val extras = ageTimerExtra.get
        val res = Wire(Bool())
        when (io.validInfo(row) && !io.validInfo(col)) {
          res := false.B
        }.elsewhen (!io.validInfo(row) && io.validInfo(col)) {
          res := true.B
        }.otherwise {
          res := Cat(ageTimerNext(row), extras(rowGroup)) >= Cat(ageTimerNext(col), extras(colGroup))
        }
        res
      }
    }
    else
      !age_cmp_func(col, row)
  }

  for (i <- 0 until numEntries) {
    for (j <- 0 until numEntries) {
      io.ageInfo(i)(j) := age_cmp_func(i, j)
    }
  }
}
