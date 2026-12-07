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

package xiangshan.frontend.bpu

import chisel3.util._
import xiangshan.frontend.HasFrontendParameters
import xiangshan.frontend.bpu.abtb.AheadBtbParameters
import xiangshan.frontend.bpu.history.commonhr.CommonHR
import xiangshan.frontend.bpu.history.commonhr.CommonHRParameters
import xiangshan.frontend.bpu.history.phr.PhrParameters
import xiangshan.frontend.bpu.ittage.IttageParameters
import xiangshan.frontend.bpu.mbtb.MainBtbParameters
import xiangshan.frontend.bpu.ras.RasParameters
import xiangshan.frontend.bpu.sc.ScParameters
import xiangshan.frontend.bpu.tage.TageParameters
import xiangshan.frontend.bpu.ubtb.MicroBtbParameters
import xiangshan.frontend.bpu.utage.MicroTageParameters

// For users: these are default Bpu parameters set by dev, do not change them here,
// use top-level Parameters.scala instead.
case class BpuParameters(
    // general
    FetchBlockAlignSize: Option[Int] = None, // bytes, if None, use half-align (FetchBLockSize / 2) by default
    // ppa
    NumStartPcDuplicate: Int = 3, // duplicate pc-related register to control fan-out
    // debug
    EnableBpTrace: Boolean = false,
    // history
    phrParameters:      PhrParameters = PhrParameters(),
    commonHRParameters: CommonHRParameters = CommonHRParameters(),
    // sub predictors
    ubtbParameters:   MicroBtbParameters = MicroBtbParameters(),
    abtbParameters:   AheadBtbParameters = AheadBtbParameters(),
    utageParameters:  MicroTageParameters = MicroTageParameters(),
    mbtbParameters:   MainBtbParameters = MainBtbParameters(),
    tageParameters:   TageParameters = TageParameters(),
    scParameters:     ScParameters = ScParameters(),
    ittageParameters: IttageParameters = IttageParameters(),
    rasParameters:    RasParameters = RasParameters()
) {}

trait HasBpuParameters extends HasFrontendParameters {
  def bpuParameters: BpuParameters = frontendParameters.bpuParameters

  def EnableBpTrace: Boolean = bpuParameters.EnableBpTrace

  // general
  def FetchBlockSizeWidth:    Int = log2Ceil(FetchBlockSize)
  def FetchBlockAlignSize:    Int = bpuParameters.FetchBlockAlignSize.getOrElse(FetchBlockSize / 2)
  def FetchBlockAlignWidth:   Int = log2Ceil(FetchBlockAlignSize)
  def FetchBlockAlignInstNum: Int = FetchBlockAlignSize / instBytes

  // ppa
  def NumStartPcDuplicate: Int = bpuParameters.NumStartPcDuplicate

  def PhrHistoryLength: Int = frontendParameters.getPhrHistoryLength

  def NumAheadBtbPredictionEntries: Int = bpuParameters.abtbParameters.NumWays

  def NumBtbAlignBanks: Int = FetchBlockSize / FetchBlockAlignSize
  def NumBtbResultEntries: Int =
    (bpuParameters.mbtbParameters.NumWay + 1) * NumBtbAlignBanks // one VBTB result per align bank

  def GhrShamt:          Int = NumBtbResultEntries
  def GhrHistoryLength:  Int = bpuParameters.scParameters.GlobalTableInfos.map(_.HistoryLength).max
  def BWHistoryLength:   Int = bpuParameters.scParameters.BackwardTableInfos.map(_.HistoryLength).max
  def ImliHistoryLength: Int = bpuParameters.scParameters.ImliTableInfo.HistoryLength

  def CompareAddrLowWidth: Int = bpuParameters.mbtbParameters.TargetWidth

  def MaxBtbTargetWidth: Int = Seq(
    bpuParameters.mbtbParameters.TargetWidth + (if (bpuParameters.mbtbParameters.EnableTargetFix) 1 else 0),
    bpuParameters.ubtbParameters.TargetWidth + (if (bpuParameters.ubtbParameters.EnableTargetFix) 1 else 0),
    bpuParameters.abtbParameters.TargetWidth + (if (bpuParameters.abtbParameters.EnableTargetFix) 1 else 0)
  ).max

  // phr history
  def AllFoldedHistoryInfo: Set[FoldedHistoryInfo] =
    bpuParameters.tageParameters.TableInfos.flatMap { info =>
      val tage = bpuParameters.tageParameters
      (tage.MinNumSetsLog2 to tage.MaxNumSetsLog2).flatMap { numSetsLog2 =>
        (tage.MinTagWidth to tage.MaxTagWidth).flatMap { tagWidth =>
          new TageTableInfo(numSetsLog2, info.NumWays, info.HistoryLength)
            .getFoldedHistoryInfoSet(tagWidth)
        }
      }
    }.toSet ++
      bpuParameters.ittageParameters.TableInfos.map {
        _.getFoldedHistoryInfoSet(bpuParameters.ittageParameters.TagWidth, bpuParameters.ittageParameters.NumBanks)
      }.reduce(_ ++ _) ++
      bpuParameters.scParameters.PathHistoryLengths.flatMap { historyLength =>
        val sc = bpuParameters.scParameters
        (sc.MinNumSetsLog2 to sc.MaxNumSetsLog2).flatMap { numSetsLog2 =>
          new ScTableInfo(1 << numSetsLog2, historyLength).getFoldedHistoryInfoSet()
        }
      }.toSet ++
      bpuParameters.utageParameters.TableInfos.map {
        _.getFoldedHistoryInfoSet()
      }.reduce(_ ++ _)

  // sanity check
  // should do this check in `case class BpuParameters` constructor, but we don't have access to `FetchBlockSize` there
  require(isPow2(FetchBlockAlignSize))
}
