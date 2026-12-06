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

package xiangshan.frontend.bpu.history.commonhr

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility.CircularQueuePtr
import xiangshan.XSCoreParamsKey
import xiangshan.frontend.Pc
import xiangshan.frontend.bpu.BranchAttribute
import xiangshan.frontend.bpu.Prediction

class CommonHREntry(implicit p: Parameters) extends CommonHRBundle {
  val valid: Bool = Bool()
  val ghr:   UInt = UInt(GhrHistoryLength.W)
  val bw:    UInt = UInt(BWHistoryLength.W)

  val predStartPc: Option[Pc] = Some(Pc()) // for debug
}

class Update(implicit p: Parameters) extends CommonHRBundle {
  val isOverride: Bool       = Bool()
  val startPc:    Pc         = Pc()
  val prediction: Prediction = new Prediction()
}

class S2Update(implicit p: Parameters) extends Update {
  val condHitMask: Vec[Bool] = Vec(NumBtbResultEntries, Bool())
  val positions:   Vec[UInt] = Vec(NumBtbResultEntries, UInt(CfiPositionWidth.W))
  val targets:     Vec[Pc]   = Vec(NumBtbResultEntries, Pc())
}

class S3Update(implicit p: Parameters) extends Update {
  val firstTakenBranchOH: Vec[Bool] = Vec(NumBtbResultEntries, Bool())
}

class CommonHRResolveMeta(implicit p: Parameters) extends CommonHRBundle {
  val valid: Bool = Bool() // commonHR valid bit
  val ghr:   UInt = UInt(GhrHistoryLength.W)
  val bw:    UInt = UInt(BWHistoryLength.W)

  val imli: UInt = UInt(ImliHistoryLength.W)
}
class CommonHRMeta(implicit p: Parameters) extends CommonHRBundle {
  val predictionStartPc: Option[Pc] =
    Option.when(RecoverRedirectConditionalPrefix || bpuParameters.scParameters.EnableScTrace)(Pc())
  val ghr:       UInt                 = UInt(GhrHistoryLength.W)
  val bw:        UInt                 = UInt(BWHistoryLength.W)
  val imli:      UInt                 = UInt(ImliHistoryLength.W)
  val hitMask:   Vec[Bool]            = Vec(NumBtbResultEntries, Bool())
  val attribute: Vec[BranchAttribute] = Vec(NumBtbResultEntries, new BranchAttribute)
  val position:  Vec[UInt]            = Vec(NumBtbResultEntries, UInt(CfiPositionWidth.W))
}

class CommonHRRedirect(implicit p: Parameters) extends CommonHRBundle {
  val valid:     Bool            = Bool()
  val cfiPc:     Pc              = Pc()
  val taken:     Bool            = Bool()
  val attribute: BranchAttribute = new BranchAttribute
  val target:    Pc              = Pc()
  val meta:      CommonHRMeta    = new CommonHRMeta
  val debug_scIdentity: Option[CommonHRTraceIdentity] =
    Option.when(bpuParameters.scParameters.EnableScTrace)(new CommonHRTraceIdentity)
}

/** Exact FTQ identity, separate from the end-halfword PC used by BPU recovery. */
class CommonHRTraceIdentity(implicit p: Parameters) extends CommonHRBundle {
  val predictionId: UInt = UInt(64.W)
  val startPc: UInt = UInt(VAddrBits.W)
  val rootPc: UInt = UInt(VAddrBits.W)
  val fromIfu: UInt = UInt(1.W)
  val isRvc: UInt = UInt(1.W)
}

class CommonHRRecoveryTrace(implicit p: Parameters) extends CommonHRBundle {
  val predictionId: UInt = UInt(64.W)
  val startPc: UInt = UInt(VAddrBits.W)
  val metadataStartPc: UInt = UInt(VAddrBits.W)
  val rootPc: UInt = UInt(VAddrBits.W)
  val cfiEndPc: UInt = UInt(VAddrBits.W)
  val fromIfu: UInt = UInt(1.W)
  val isRvc: UInt = UInt(1.W)
  // NumInsts is a sentinel after all saved slots, for a later non-control redirect.
  val position: UInt = UInt((CfiPositionWidth + 1).W)
  val canonicalPosition: UInt = UInt(CfiPositionWidth.W)
  val metadataPosition: UInt = UInt((CfiPositionWidth + 1).W)
  val taken: UInt = UInt(1.W)
  val conditional: UInt = UInt(1.W)
  val backward: UInt = UInt(1.W)
  val prefixEnabled: UInt = UInt(1.W)
  val hitMask: UInt = UInt(NumBtbResultEntries.W)
  val positions: Vec[UInt] = Vec(NumBtbResultEntries, UInt(CfiPositionWidth.W))
  val numLess: UInt = UInt(log2Ceil(NumBtbResultEntries + 1).W)
  val canonicalNumLess: UInt = UInt(log2Ceil(NumBtbResultEntries + 1).W)
  val metadataNumLess: UInt = UInt(log2Ceil(NumBtbResultEntries + 1).W)
  val legacyNumLess: UInt = UInt(log2Ceil(NumBtbResultEntries + 1).W)
  val numHit: UInt = UInt(log2Ceil(NumBtbResultEntries + 1).W)
  val actualShift: UInt = UInt(log2Ceil(NumBtbResultEntries + 2).W)
  val prefixShift: UInt = UInt(log2Ceil(NumBtbResultEntries + 2).W)
  val beforeGhr: UInt = UInt(GhrHistoryLength.W)
  val beforeBw: UInt = UInt(BWHistoryLength.W)
  val afterGhr: UInt = UInt(GhrHistoryLength.W)
  val afterBw: UInt = UInt(BWHistoryLength.W)
  val legacyGhr: UInt = UInt(GhrHistoryLength.W)
  val legacyBw: UInt = UInt(BWHistoryLength.W)
}

class HistPtr(entries: Int) extends CircularQueuePtr[HistPtr](entries) {
  def this()(implicit p: Parameters) =
    this(p(XSCoreParamsKey).frontendParameters.bpuParameters.commonHRParameters.HistQueueSize)
}

object HistPtr {
  def apply(f: Bool, v: UInt)(implicit p: Parameters): HistPtr = {
    val ptr = Wire(new HistPtr)
    ptr.flag  := f
    ptr.value := v
    ptr
  }

  def width(implicit p: Parameters): Int =
    log2Up(p(XSCoreParamsKey).frontendParameters.bpuParameters.commonHRParameters.HistQueueSize)
}
