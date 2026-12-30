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

package xiangshan.frontend

import chisel3._
import chisel3.util._
import xiangshan.HasXSParameter
import xiangshan.frontend.bpu.BpuParameters
import xiangshan.frontend.ftq.FtqParameters
import xiangshan.frontend.ibuffer.IBufferParameters
import xiangshan.frontend.icache.ICacheParameters
import xiangshan.frontend.ifu.IfuParameters

case class FrontendParameters(
    FetchBlockSize: Int = 64, // bytes
    FetchPorts:     Int = 2,  // 2-fetch
    // Bpu enqueues up to this many prediction blocks (i.e. Ftq entries) per cycle; only 2 is supported. A block ends
    // at a taken cfi, so enqueueing more than one means predicting more than one taken branch per cycle. Blocks of one
    // enqueue go to consecutive Ftq entries, and block i+1 starts at block i's target.
    MaxPredictionNum: Int = 2,
    // A group's second block is only put out while fewer than this many blocks wait for fetch; 0 removes the limit.
    // A second block saves a prediction cycle, which only matters when fetch is about to run dry, and a wrong one
    // costs a backend redirect wherever it is put out.
    TwoTakenMaxRunAhead:      Int = 8,
    ResolveEntryBranchNumber: Int = 8,
    PrefetchDepth:            Int = 32, // maximum icache prefetch / bpu runahead depth
    bpuParameters:            BpuParameters = BpuParameters(),
    ftqParameters:            FtqParameters = FtqParameters(),
    icacheParameters:         ICacheParameters = ICacheParameters(),
    ifuParameters:            IfuParameters = IfuParameters(),
    ibufferParameters:        IBufferParameters = IBufferParameters()
) {
  // according to style guide, this should be in `trait HasBpuParameters` and named `PhrHistoryLength`,
  // but, we need to use this value in `class PhrPtr` definition, so we cannot put it in a trait.
  def getPhrHistoryLength: Int = {
    def nextMultipleOf(number: Int, factor: Int): Int = (number + factor - 1) / factor * factor

    def MaxTableHistoryLength: Int = (
      bpuParameters.tageParameters.TableInfos.map(_.HistoryLength) ++
        bpuParameters.ittageParameters.TableInfos.map(_.HistoryLength) ++
        bpuParameters.scParameters.PathTableInfos.map(_.HistoryLength) ++
        bpuParameters.ptageParameters.Spans
    ).max

    def Shamt:   Int = bpuParameters.phrParameters.Shamt
    def FtqSize: Int = ftqParameters.FtqSize

    // when ftq is full, Phr can overflow, so we need some extra bits to save Phr overflow bits for error-recovery
    // magic, don't touch
    def FtqFullFix:   Int = 4
    def HistoryAlign: Int = bpuParameters.phrParameters.HistoryAlign

    nextMultipleOf(MaxTableHistoryLength + Shamt * FtqSize + FtqFullFix, HistoryAlign)
  }

  // sanity check
  require(isPow2(FetchBlockSize))
  require(FetchPorts == 1 || FetchPorts == 2, "Only 1 or 2-fetch is supported")
  require(MaxPredictionNum == 2, "Bpu predicts a group of exactly one first and one second block")
}

trait HasFrontendParameters extends HasXSParameter {
  def frontendParameters: FrontendParameters = coreParams.frontendParameters

  // frontend-backend/memblock port delays
  // these are highly coupled with pipeline design, so it's not parameterized for now
  // we define them as constants here for better code readability, change with caution
  def TlbCsrPortDelay:  Int = 1
  def CsrCtrlPortDelay: Int = 2
  def SfencePortDelay:  Int = 2
  def WfiReqPortDelay:  Int = 1
  def WfiSafePortDealy: Int = 1

  def FetchPorts: Int = frontendParameters.FetchPorts

  def FetchBlockSize:    Int = frontendParameters.FetchBlockSize
  def FetchBlockInstNum: Int = FetchBlockSize / instBytes
//  def FetchBlockInstOffsetWidth = log2Ceil(FetchBlockInstNum) inherited from HasXSParameter
  def CfiPositionWidth: Int = log2Ceil(FetchBlockInstNum) // 2/4B(inst) aligned

  def PrefetchDepth: Int = frontendParameters.PrefetchDepth

  // shared by Ifu and IBuffer
  // NOTE: we can enqueue FetchBlockInstNum instructions from Ifu,
  //       and we do pre-align in Ifu which generates NumWriteBank-1 bubbles at front,
  //       so the enqueue port width should be the sum of them
  // FIXME: maybe ...-1?
  def IBufferEnqueueWidth: Int = FetchBlockInstNum + frontendParameters.ibufferParameters.NumWriteBank

  def TwoTakenMaxRunAhead: Int = frontendParameters.TwoTakenMaxRunAhead

  def ResolveEntryBranchNumber: Int = frontendParameters.ResolveEntryBranchNumber

  def MaxPrefetchReqNum: Int = 2
  def MaxFetchReqNum:    Int = 2
  def MaxAccessLineNum:  Int = 2
  def MaxFetchLineNum:   Int = MaxFetchReqNum * MaxAccessLineNum
}
