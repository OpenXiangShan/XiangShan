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
import scala.math.min
import utility.ChiselDB
import utility.ParallelSingedExpandingAdd
import utility.ParallelXOR
import utility.PerfCounterOptionsKey
import utility.XSError
import utility.XSPerfAccumulate
import utility.XSPerfMax
import utility.XSPerfMin
import utility.XSPerfReference
import utility.XSPerfRolling
import utility.XSPerfSeqRolling
import xiangshan.frontend.bpu.BasePredictor
import xiangshan.frontend.bpu.BasePredictorIO
import xiangshan.frontend.bpu.FoldedHistoryInfo
import xiangshan.frontend.bpu.Prediction
import xiangshan.frontend.bpu.SaturateCounter
import xiangshan.frontend.bpu.ScTableInfo
import xiangshan.frontend.bpu.history.commonhr.CommonHREntry
import xiangshan.frontend.bpu.history.phr.PhrAllFoldedHistories
import xiangshan.frontend.bpu.tage.{TakenCounter => TageTakenCounter}

/**
 * This module is the implementation of the Statistical Corrector.
 */
class Sc(implicit p: Parameters) extends BasePredictor with HasScParameters with Helpers {

  class ScIO(implicit p: Parameters) extends BasePredictorIO with HasScParameters {
    val mbtbResult: Vec[Valid[Prediction]] = Input(Vec(NumBtbResultEntries, Valid(new Prediction)))
    val providerTakenCtrs: Vec[Valid[SaturateCounter]] =
      Input(Vec(NumBtbResultEntries, Valid(TageTakenCounter()))) // s2 stage tage info
    val foldedPathHist:      PhrAllFoldedHistories = Input(new PhrAllFoldedHistories(AllFoldedHistoryInfo))
    val imli:                UInt                  = Input(UInt(ImliHistoryLength.W))
    val commonHR:            CommonHREntry         = Input(new CommonHREntry())
    val trainFoldedPathHist: PhrAllFoldedHistories = Input(new PhrAllFoldedHistories(AllFoldedHistoryInfo))
    val scTakenMask:         Vec[Bool]             = Output(Vec(NumBtbResultEntries, Bool()))
    val scUsed:              Vec[Bool]             = Output(Vec(NumBtbResultEntries, Bool()))
    val meta:                ScMeta                = Output(new ScMeta())
  }
  val io: ScIO = IO(new ScIO)

  /*
   * stage control signals
   */
  private val s0_fire = io.stageCtrl.s0_fire && io.enable
  private val s1_fire = io.stageCtrl.s1_fire && io.enable
  private val s2_fire = io.stageCtrl.s2_fire && io.enable

  /*
   *  instantiate tables
   */
  private val pathTable = PathTableInfos.zipWithIndex.map { case (info, i) =>
    Module(new ScTable(info.NumSets, NumWays, "pathTable", i) with PathTableHelper {
      override protected def TableInfo: ScTableInfo = info
    })
  }

  private val globalTable = GlobalTableInfos.zipWithIndex.map { case (info, i) =>
    Module(new ScTable(info.NumSets, NumWays, "globalTable", i) with CommonTableHelper {
      override protected def TableInfo: ScTableInfo = info
    })
  }

  private val bwTable = BackwardTableInfos.zipWithIndex.map { case (info, i) =>
    Module(new ScTable(info.NumSets, NumWays, "bwTable", i) with CommonTableHelper {
      override protected def TableInfo: ScTableInfo = info
    })
  }
  private val imliTable = Module(new ScTable(ImliTableInfo.NumSets, NumWays, "imliTable", 0) with CommonTableHelper {
    override protected def TableInfo: ScTableInfo = ImliTableInfo
  })

  private val biasTable =
    Module(new ScTable(BiasTableInfo.NumSets, BiasTableNumWays, "biasTable", 0) with BiasTableHelper {
      override protected def TableInfo: ScTableInfo = BiasTableInfo
    })

  private val scThreshold = RegInit(VecInit.tabulate(NumWays)(_ => ThresholdCounter.Init))

  io.sramResetDone := (
    pathTable.map(_.io.sramResetDone) ++
      globalTable.map(_.io.sramResetDone) ++
      bwTable.map(_.io.sramResetDone) :+
      imliTable.io.sramResetDone :+
      biasTable.io.sramResetDone
  ).reduce(_ && _)

  /*
   * ghr stage ctrl signals
   */
  private val s0_commonHR      = io.commonHR
  private val s1_commonHRValid = RegEnable(s0_commonHR.valid, s0_fire)

  /*
   *  predict pipeline stage 0
   */
  private val s0_startPc  = io.startPc.unGuard
  private val s0_bankMask = getBankMask(s0_startPc)
  private val s0_pathIdx = PathTableInfos.zip(pathTable).map { case (info, table) =>
    table.getPathTableIdx(
      s0_startPc,
      new FoldedHistoryInfo(info.HistoryLength, min(info.HistoryLength, log2Ceil(info.NumSets))),
      io.foldedPathHist
    )
  }

  private val s1_pathIdx = s0_pathIdx.map(RegEnable(_, s0_fire)) // for debug
  private val s2_pathIdx = s1_pathIdx.map(RegEnable(_, s1_fire)) // for debug

  private val s0_globalIdx = GlobalTableInfos.zip(globalTable).map { case (info, table) =>
    table.getTableIdx(s0_startPc, s0_commonHR.ghr(info.HistoryLength - 1, 0))
  }

  private val s1_globalIdx = s0_globalIdx.map(RegEnable(_, s0_fire)) // for debug
  private val s2_globalIdx = s1_globalIdx.map(RegEnable(_, s1_fire)) // for debug

  private val s0_imliIdx = imliTable.getTableIdx(s0_startPc, io.imli)
  private val s1_imliIdx = RegEnable(s0_imliIdx, s0_fire) // for debug
  private val s2_imliIdx = RegEnable(s1_imliIdx, s1_fire) // for debug

  private val s0_biasIdx = biasTable.getBiasTableIdx(s0_startPc)
  private val s1_biasIdx = RegEnable(s0_biasIdx, s0_fire) // for debug
  private val s2_biasIdx = RegEnable(s1_biasIdx, s1_fire) // for debug

  private val s0_bwIdx = BackwardTableInfos.zip(bwTable).map { case (info, table) =>
    table.getTableIdx(s0_startPc, s0_commonHR.bw(info.HistoryLength - 1, 0))
  }
  private val s1_bwIdx = s0_bwIdx.map(RegEnable(_, s0_fire)) // for debug
  private val s2_bwIdx = s1_bwIdx.map(RegEnable(_, s1_fire)) // for debug

  pathTable.zip(s0_pathIdx).foreach { case (table, idx) =>
    table.io.predictReadReq.valid         := s0_fire && PathEnable.B
    table.io.predictReadReq.bits.setIdx   := idx
    table.io.predictReadReq.bits.bankMask := s0_bankMask
  }

  globalTable.zip(s0_globalIdx).foreach { case (table, idx) =>
    table.io.predictReadReq.valid := s0_fire && s0_commonHR.valid && GlobalEnable.B // if ghr invalid not request global table
    table.io.predictReadReq.bits.setIdx   := idx
    table.io.predictReadReq.bits.bankMask := s0_bankMask
  }

  bwTable.zip(s0_bwIdx).foreach { case (table, idx) =>
    table.io.predictReadReq.valid         := s0_fire && s0_commonHR.valid && BWEnable.B
    table.io.predictReadReq.bits.setIdx   := idx
    table.io.predictReadReq.bits.bankMask := s0_bankMask
  }

  imliTable.io.predictReadReq.valid         := s0_fire && ImliEnable.B
  imliTable.io.predictReadReq.bits.setIdx   := s0_imliIdx
  imliTable.io.predictReadReq.bits.bankMask := s0_bankMask

  biasTable.io.predictReadReq.valid         := s0_fire && BiasEnable.B
  biasTable.io.predictReadReq.bits.setIdx   := s0_biasIdx
  biasTable.io.predictReadReq.bits.bankMask := s0_bankMask

  /*
   *  predict pipeline stage 1
   *  calculate each ctr's percsum
   */
  private val s1_startPc = RegEnable(s0_startPc, s0_fire)
  private val s1_pathResp = Mux(
    PathEnable.B,
    VecInit(pathTable.map(_.io.predictReadResp)),
    VecInit.fill(NumPathTables)(VecInit.fill(NumWays)(0.U.asTypeOf(new ScEntry())))
  )
  // if s0_commonHR invalid, global table resp is also invalid
  private val s1_globalResp = Mux(
    s1_commonHRValid && GlobalEnable.B,
    VecInit(globalTable.map(_.io.predictReadResp)),
    VecInit.fill(NumGlobalTables)(VecInit.fill(NumWays)(0.U.asTypeOf(new ScEntry())))
  )

  private val s1_bwResp = Mux(
    s1_commonHRValid && BWEnable.B,
    VecInit(bwTable.map(_.io.predictReadResp)),
    VecInit.fill(NumBWTables)(VecInit.fill(NumWays)(0.U.asTypeOf(new ScEntry())))
  )

  private val s1_imliResp = Mux(
    ImliEnable.B,
    imliTable.io.predictReadResp,
    VecInit.fill(NumWays)(0.U.asTypeOf(new ScEntry()))
  )

  private val s1_biasResp = Mux(
    BiasEnable.B,
    biasTable.io.predictReadResp,
    VecInit.fill(BiasTableNumWays)(0.U.asTypeOf(new ScEntry()))
  )

  private val s1_mergeResp = VecInit(s1_pathResp ++ s1_globalResp ++ s1_bwResp ++ Seq(s1_imliResp))

  private val s1_pathPercsum =
    VecInit.tabulate(NumWays)(w => s1_pathResp.map(entry => getPercsum(entry(w).ctr.value)).reduce(_ +& _))

  private val s1_globalPercsum =
    VecInit.tabulate(NumWays)(w => s1_globalResp.map(entry => getPercsum(entry(w).ctr.value)).reduce(_ +& _))

  private val s1_bwPercsum =
    VecInit.tabulate(NumWays)(w => s1_bwResp.map(entry => getPercsum(entry(w).ctr.value)).reduce(_ +& _))

  private val s1_imliPercsum = VecInit(s1_imliResp.map(entry => getPercsum(entry.ctr.value)))
  private val s1_biasPercsum = VecInit(s1_biasResp.map(entry => getPercsum(entry.ctr.value)))

  /*
   *  predict pipeline stage 2
   *  match entries and calculate final percSum
   */
  private val s2_startPc = RegEnable(s1_startPc, s1_fire)

  private val s2_biasPercsum = VecInit(s1_biasPercsum.map(RegEnable(_, s1_fire)))

  private val s2_bwPercsum     = VecInit(s1_bwPercsum.map(RegEnable(_, s1_fire)))
  private val s2_imliPercsum   = VecInit(s1_imliPercsum.map(RegEnable(_, s1_fire)))
  private val s2_pathPercsum   = VecInit(s1_pathPercsum.map(RegEnable(_, s1_fire)))
  private val s2_globalPercsum = VecInit(s1_globalPercsum.map(RegEnable(_, s1_fire)))

  private val s2_mergePercsum = Seq(s2_pathPercsum, s2_globalPercsum, s2_bwPercsum, s2_imliPercsum)
  private val s2_sumPercsum   = VecInit.tabulate(NumWays)(j => ParallelSingedExpandingAdd(s2_mergePercsum.map(_(j))))

  private val s2_mbtbResult    = io.mbtbResult
  private val s2_providerValid = VecInit(io.providerTakenCtrs.map(_.valid))
  private val s2_providerCtr   = VecInit(io.providerTakenCtrs.map(_.bits))

  private val s2_hitMask = VecInit(s2_mbtbResult.map { mbtbResult =>
    mbtbResult.valid && mbtbResult.bits.attribute.isConditional
  })

  private val s2_wayIdx = s2_mbtbResult.map(mbtbResult => getWayIdx(mbtbResult.bits.cfiPosition))
  private val s2_biasIdxLowBits = VecInit(s2_providerCtr.zip(s2_providerValid).map { case (ctr, valid) =>
    getBiasIdxLowBits(ctr, valid)
  })
  private val s2_biasWayIdx = s2_wayIdx.zipWithIndex.map {
    case (wayIdx, i) =>
      val biasIdx = Cat(wayIdx, s2_biasIdxLowBits(i))
      biasIdx
  }

  private val s2_pathPred   = s2_wayIdx.map(wayIdx => s2_pathPercsum(wayIdx) >= 0.S)       // for performance counter
  private val s2_globalPred = s2_wayIdx.map(wayIdx => s2_globalPercsum(wayIdx) >= 0.S)     // for performance counter
  private val s2_bwPred     = s2_wayIdx.map(wayIdx => s2_bwPercsum(wayIdx) >= 0.S)         // for performance counter
  private val s2_imliPred   = s2_wayIdx.map(wayIdx => s2_imliPercsum(wayIdx) >= 0.S)       // for performance counter
  private val s2_biasPred   = s2_biasWayIdx.map(biasIdx => s2_biasPercsum(biasIdx) >= 0.S) // for performance counter

  private val s2_totalPercsumAll = VecInit(s2_biasPercsum.zipWithIndex.map {
    case (biasPercsum, wayIdx) =>
      val idx = wayIdx >> BiasUseTageBitWidth
      biasPercsum +& s2_sumPercsum(idx)
  }.grouped(BiasTableNumWays / NumWays).toSeq.map(group => VecInit(group)))

  private val Seq(s2_sumAboveThresholdShift1All, s2_sumAboveThresholdShift2All, s2_sumAboveThresholdShift3All) =
    Seq(4, 5, 6).map(shiftRight =>
      VecInit(s2_totalPercsumAll.zipWithIndex.map { case (vec, idx) =>
        VecInit(vec.map(percsum =>
          aboveThreshold(percsum, scThreshold(idx).value >> shiftRight)
        ))
      })
    )

  private val s2_totalPercsum = VecInit(s2_wayIdx.zip(s2_biasIdxLowBits).map { case (wayIdx, lowBits) =>
    s2_totalPercsumAll(wayIdx)(lowBits)
  })

  private val s2_sumAboveThresholdShift1 = VecInit(s2_wayIdx.zip(s2_biasIdxLowBits).map { case (wayIdx, lowBits) =>
    s2_sumAboveThresholdShift1All(wayIdx)(lowBits)
  })
  private val s2_sumAboveThresholdShift2 = VecInit(s2_wayIdx.zip(s2_biasIdxLowBits).map { case (wayIdx, lowBits) =>
    s2_sumAboveThresholdShift2All(wayIdx)(lowBits)
  })
  private val s2_sumAboveThresholdShift3 = VecInit(s2_wayIdx.zip(s2_biasIdxLowBits).map { case (wayIdx, lowBits) =>
    s2_sumAboveThresholdShift3All(wayIdx)(lowBits)
  })

  require(
    NumBtbResultEntries == s2_mbtbResult.length,
    s"NumBtbResultEntries $NumBtbResultEntries != s2_mbtbResult.length ${s2_mbtbResult.length}"
  )

  private val s2_scPred        = VecInit(s2_totalPercsum.map(_ >= 0.S))
  private val s2_useScPred     = WireInit(VecInit.fill(NumBtbResultEntries)(false.B))
  private val s2_sumAboveThres = WireInit(VecInit.fill(NumBtbResultEntries)(false.B))

  for (i <- 0 until NumBtbResultEntries) {
    val predValid    = s2_hitMask(i) && s2_providerValid(i)
    val tageConfHigh = s2_providerCtr(i).isSaturatePositive || s2_providerCtr(i).isSaturateNegative
    val tageConfMid  = s2_providerCtr(i).isMid
    val tageConfLow  = s2_providerCtr(i).isWeak

    val conf = MuxCase(
      false.B,
      Seq(
        (predValid && tageConfHigh) -> s2_sumAboveThresholdShift1(i),
        (predValid && tageConfMid)  -> s2_sumAboveThresholdShift2(i),
        (predValid && tageConfLow)  -> s2_sumAboveThresholdShift3(i)
      )
    )
    s2_useScPred(i)     := conf && io.enable
    s2_sumAboveThres(i) := Mux(predValid, conf, true.B)
    dontTouch(tageConfHigh)
    dontTouch(tageConfMid)
    dontTouch(tageConfLow)
    dontTouch(conf)
  }

  io.scTakenMask := s2_scPred
  io.scUsed      := s2_useScPred

  s2_useScPred.zip(s2_providerValid).foreach { case (use, valid) =>
    XSError(s2_fire && use && !valid, "SC useScPred is true but tage provider is invalid!\n")
  }

  io.meta.scPred        := RegEnable(s2_scPred, s2_fire)
  io.meta.tagePredValid := RegEnable(s2_providerValid, s2_fire)
  io.meta.useScPred     := RegEnable(s2_useScPred, s2_fire)
  io.meta.sumAboveThres := RegEnable(s2_sumAboveThres, s2_fire)

  io.meta.debug_scPathTakenVec.get   := VecInit(s2_pathPred.map(RegEnable(_, s2_fire))) // for performance counter
  io.meta.debug_scGlobalTakenVec.get := VecInit(s2_globalPred.map(RegEnable(_, s2_fire)))
  io.meta.debug_scBWTakenVec.get     := VecInit(s2_bwPred.map(RegEnable(_, s2_fire)))
  io.meta.debug_scImliTakenVec.get   := VecInit(s2_imliPred.map(RegEnable(_, s2_fire)))
  io.meta.debug_scBiasTakenVec.get   := VecInit(s2_biasPred.map(RegEnable(_, s2_fire)))

  io.meta.debug_predPathIdx.get   := RegEnable(MixedVecInit(s2_pathIdx), s2_fire) // for debug
  io.meta.debug_predGlobalIdx.get := RegEnable(MixedVecInit(s2_globalIdx), s2_fire)
  io.meta.debug_predBWIdx.get     := RegEnable(MixedVecInit(s2_bwIdx), s2_fire)
  io.meta.debug_predImliIdx.get   := RegEnable(s2_imliIdx, s2_fire)
  io.meta.debug_predBiasIdx.get   := RegEnable(s2_biasIdx, s2_fire)

  /*
   *  train pipeline stage 0
   */
  private val t0_fire     = io.stageCtrl.t0_fire && io.enable
  private val t0_meta     = io.train.meta.sc
  private val t0_tageCtr  = VecInit(io.train.meta.tage.entries.map(_.providerTakenCtr))
  private val t0_tagePred = VecInit(t0_tageCtr.map(_.isPositive))
  private val t0_commonHR = io.train.meta.commonHR
  private val t0_bankMask = getBankMask(io.train.startPc)
  private val t0_pathIdx = PathTableInfos.zip(pathTable).map { case (info, table) =>
    table.getPathTableIdx(
      io.train.startPc,
      new FoldedHistoryInfo(info.HistoryLength, min(info.HistoryLength, log2Ceil(info.NumSets))),
      io.trainFoldedPathHist
    )
  }
  private val t0_globalIdx = GlobalTableInfos.zip(globalTable).map { case (info, table) =>
    table.getTableIdx(io.train.startPc, t0_commonHR.ghr(info.HistoryLength - 1, 0))
  }
  private val t0_bwIdx = BackwardTableInfos.zip(bwTable).map { case (info, table) =>
    table.getTableIdx(io.train.startPc, t0_commonHR.bw(info.HistoryLength - 1, 0))
  }
  private val t0_imliIdx     = imliTable.getTableIdx(io.train.startPc, t0_commonHR.imli)
  private val t0_biasIdx     = biasTable.getBiasTableIdx(io.train.startPc)
  private val t0_branches    = io.train.branches
  private val t0_mbtbEntries = io.train.meta.mbtb.entries.flatten
  // Reconstruct the S3 direction without SC from prediction-time metadata.
  private val t0_baselineTaken = VecInit(io.train.meta.tage.entries.zip(t0_mbtbEntries).map { case (tage, mbtb) =>
    MuxCase(
      mbtb.counter.isPositive,
      Seq(
        tage.useProvider -> tage.providerTakenCtr.isPositive,
        tage.hasAlt      -> tage.altTakenCtr.isPositive
      )
    )
  })

  // if the branch cfi not in mbtbResult, do not train
  // During training, find the predicted scPred and lowBits values in the order of the predicted mbtbResult
  // MBTB may invalidate entry with larger idx during multihit, and the order needs to be reversed
  private val t0_branchesScIdxHitVec = WireInit(VecInit.fill(ResolveEntryBranchNumber)(false.B))
  private val t0_branchesScIdxVec =
    WireInit(VecInit.fill(ResolveEntryBranchNumber)(0.U(log2Ceil(NumBtbResultEntries).W)))
  t0_branches.zipWithIndex.foreach { case (branch, branchIdx) =>
    for (i <- (0 until NumBtbResultEntries).reverse) {
      when(branch.valid && t0_mbtbEntries(i).hit(branch.bits)) {
        t0_branchesScIdxHitVec(branchIdx) := true.B
        t0_branchesScIdxVec(branchIdx)    := i.U
      }
    }
  }
  private val t0_writeTakenVec =
    VecInit(t0_branches.map(b => b.valid && b.bits.taken && b.bits.attribute.isConditional))
  // Only entry training needs an SRAM read. Threshold training uses prediction metadata in t1.
  private val t0_writeValidVec =
    VecInit(t0_branches.zip(t0_branchesScIdxHitVec).zip(t0_branchesScIdxVec).zip(t0_writeTakenVec).map {
      case (((b, hit), predIdx), taken) =>
        b.valid && b.bits.attribute.isConditional && hit && t0_meta.tagePredValid(predIdx) &&
        (!(t0_meta.useScPred(predIdx) && t0_meta.scPred(predIdx) === taken) || !(t0_meta.useScPred(predIdx) &&
          t0_meta.tagePredValid(predIdx) && t0_meta.scPred(predIdx) === t0_tagePred(predIdx)))
    })
  private val t0_needWrite    = t0_writeValidVec.reduce(_ || _)
  private val t0_bankConflict = t0_needWrite && s0_fire && t0_bankMask === s0_bankMask
  io.trainReady := !t0_bankConflict
  pathTable.zip(t0_pathIdx).foreach { case (table, idx) =>
    table.io.trainReadReq.valid         := t0_fire && t0_needWrite && PathEnable.B
    table.io.trainReadReq.bits.setIdx   := idx
    table.io.trainReadReq.bits.bankMask := t0_bankMask
  }
  globalTable.zip(t0_globalIdx).foreach { case (table, idx) =>
    table.io.trainReadReq.valid         := t0_fire && t0_needWrite && t0_commonHR.valid && GlobalEnable.B
    table.io.trainReadReq.bits.setIdx   := idx
    table.io.trainReadReq.bits.bankMask := t0_bankMask
  }
  bwTable.zip(t0_bwIdx).foreach { case (table, idx) =>
    table.io.trainReadReq.valid         := t0_fire && t0_needWrite && t0_commonHR.valid && BWEnable.B
    table.io.trainReadReq.bits.setIdx   := idx
    table.io.trainReadReq.bits.bankMask := t0_bankMask
  }
  imliTable.io.trainReadReq.valid         := t0_fire && t0_needWrite && ImliEnable.B
  imliTable.io.trainReadReq.bits.setIdx   := t0_imliIdx
  imliTable.io.trainReadReq.bits.bankMask := t0_bankMask

  biasTable.io.trainReadReq.valid         := t0_fire && t0_needWrite && BiasEnable.B
  biasTable.io.trainReadReq.bits.setIdx   := t0_biasIdx
  biasTable.io.trainReadReq.bits.bankMask := t0_bankMask

  /*
   *  train pipeline stage 1
   */
  private val t1_fire     = RegNext(t0_fire, false.B)
  private val t1_branches = RegEnable(io.train.branches, t0_fire)
  private val t1_meta     = RegEnable(t0_meta, 0.U.asTypeOf(t0_meta), t0_fire)
  private val t1_tageCtr  = RegEnable(t0_tageCtr, t0_fire)
  private val t1_tagePred = VecInit(t1_tageCtr.map(_.isPositive))
  private val t1_commonHR = RegEnable(t0_commonHR, t0_fire)
  private val t1_startPc  = RegEnable(io.train.startPc, t0_fire)

  private val t1_baselineTaken   = RegEnable(t0_baselineTaken, t0_fire)
  private val t1_mbtbConditional = RegEnable(VecInit(t0_mbtbEntries.map(_.attribute.isConditional)), t0_fire)

  private val t1_bankMask     = RegEnable(t0_bankMask, t0_fire)
  private val t1_pathSetIdx   = RegEnable(VecInit(t0_pathIdx), t0_fire)
  private val t1_globalSetIdx = RegEnable(VecInit(t0_globalIdx), t0_fire)

  private val t1_bwSetIdx   = RegEnable(VecInit(t0_bwIdx), t0_fire)
  private val t1_imliSetIdx = RegEnable(t0_imliIdx, t0_fire)
  private val t1_biasSetIdx = RegEnable(t0_biasIdx, t0_fire)

  private val t1_oldPathEntries = Mux(
    PathEnable.B,
    VecInit(pathTable.map(_.io.trainReadResp)),
    VecInit.fill(NumPathTables)(VecInit.fill(NumWays)(0.U.asTypeOf(new ScEntry())))
  )
  private val t1_oldGlobalEntries = Mux(
    t1_commonHR.valid && GlobalEnable.B,
    VecInit(globalTable.map(_.io.trainReadResp)),
    VecInit.fill(NumGlobalTables)(VecInit.fill(NumWays)(0.U.asTypeOf(new ScEntry())))
  )
  private val t1_oldBWEntries = Mux(
    t1_commonHR.valid && BWEnable.B,
    VecInit(bwTable.map(_.io.trainReadResp)),
    VecInit.fill(NumBWTables)(VecInit.fill(NumWays)(0.U.asTypeOf(new ScEntry())))
  )
  private val t1_oldImliEntries = Mux(
    ImliEnable.B,
    imliTable.io.trainReadResp,
    VecInit.fill(NumWays)(0.U.asTypeOf(new ScEntry()))
  )
  private val t1_oldBiasEntries = Mux(
    BiasEnable.B,
    biasTable.io.trainReadResp,
    VecInit.fill(BiasTableNumWays)(0.U.asTypeOf(new ScEntry()))
  )
  private val t1_oldBiasLowBits = Wire(Vec(NumBtbResultEntries, UInt(BiasUseTageBitWidth.W)))
  t1_oldBiasLowBits := VecInit(t1_tageCtr.zip(t1_meta.tagePredValid).map { case (ctr, valid) =>
    getBiasIdxLowBits(ctr, valid)
  })

  private val t1_branchesWayIdxVec   = VecInit(t1_branches.map(b => getWayIdx(b.bits.cfiPosition)))
  private val t1_branchesScIdxHitVec = RegEnable(t0_branchesScIdxHitVec, t0_fire)
  private val t1_branchesScIdxVec    = RegEnable(t0_branchesScIdxVec, t0_fire)

  private val t1_writeTakenVec    = RegEnable(t0_writeTakenVec, t0_fire)
  private val t1_writeValidVecReg = RegEnable(t0_writeValidVec, t0_fire)
  private val t1_writeValidVec    = VecInit(t1_writeValidVecReg.map(_ && t1_fire))
  private val t1_writeValid       = t1_writeValidVec.reduce(_ || _)

  require(
    t1_branchesWayIdxVec(0).getWidth == log2Ceil(NumWays),
    s"t1_branchesWayIdxVec entry width: ${t1_branchesWayIdxVec(0).getWidth} " +
      s"should be the same as log2Ceil(NumWays): ${log2Ceil(NumWays)}"
  )

  /************ get new threshold************/
  private val t1_thresholdOverflowVec  = WireInit(VecInit.fill(NumWays)(false.B))
  private val t1_thresholdUnderflowVec = WireInit(VecInit.fill(NumWays)(false.B))
  private val t1_thresholdUpdateIncVec = WireInit(VecInit.fill(NumWays)(false.B))
  private val t1_thresholdUpdateDecVec = WireInit(VecInit.fill(NumWays)(false.B))
  private val t1_writeThresVec         = VecInit.tabulate(NumWays)(_ => ThresholdCounter.Init)

  // All tables train on SC errors and scores at/below the prediction-time gate.
  private val t1_scWrong = VecInit(t1_branchesScIdxVec.zip(t1_writeTakenVec).map { case (lane, taken) =>
    t1_meta.scPred(lane) =/= taken
  })
  private val t1_updateCandidate = VecInit(t1_branchesScIdxVec.zipWithIndex.map { case (lane, i) =>
    t1_writeValidVec(i) && t1_meta.tagePredValid(lane) && (t1_scWrong(i) || !t1_meta.sumAboveThres(lane))
  })

  // In DefaultConfig the even SC sum gives the same effective gates throughout [832, 863].
  // All slots in a resolve batch use the way's pre-update threshold.
  private def nearFloor(value: UInt): Bool = value < (MinThreshold + 32).U
  private val t1_nearFloor = VecInit(scThreshold.map(entry => nearFloor(entry.value)))
  private val thresholdDecPending = RegInit(0.U(NumWays.W))
  private val t1_halfDec = VecInit(t1_branchesScIdxVec.zipWithIndex.map { case (lane, i) =>
    t1_nearFloor(t1_branchesWayIdxVec(i)) && t1_updateCandidate(i) && !t1_scWrong(i) &&
    t1_tageCtr(lane).isSaturate && t1_mbtbConditional(lane) && t1_baselineTaken(lane) === t1_writeTakenVec(i)
  })
  private val t1_halfDecMasks = t1_branchesWayIdxVec.zip(t1_halfDec).map { case (way, halfDec) =>
    Mux(halfDec, UIntToOH(way, NumWays), 0.U(NumWays.W))
  }

  // Every second eligible sample in the same way issues a decrement, in slot order.
  private val t1_needThresholdUpdate = VecInit(t1_branchesWayIdxVec.zipWithIndex.map { case (way, i) =>
    val pendingBefore = ParallelXOR(thresholdDecPending +: t1_halfDecMasks.take(i))
    t1_updateCandidate(i) && (!t1_halfDec(i) || pendingBefore(way))
  })
  private val thresholdWayMask =
    VecInit(Seq.fill(ResolveEntryBranchNumber)(VecInit(Seq.fill(NumWays)(false.B))))
  private val thresholdDirMask =
    VecInit(Seq.fill(ResolveEntryBranchNumber)(VecInit(Seq.fill(NumWays)(false.B))))
  t1_branchesWayIdxVec.zipWithIndex.foreach { case (way, i) =>
    thresholdWayMask(i)(way) := t1_needThresholdUpdate(i)
    thresholdDirMask(i)(way) := t1_scWrong(i)
  }
  private val t1_thresholdValid = t1_needThresholdUpdate.asUInt.orR
  scThreshold.zip(t1_writeThresVec).zipWithIndex.foreach { case ((oldEntry, newEntry), i) =>
    val writeHit = thresholdWayMask.map(_(i))
    val writeDir = thresholdDirMask.map(_(i))
    val inc      = PopCount(writeHit.zip(writeDir).map { case (hit, dir) => hit && dir })
    val dec      = PopCount(writeHit.zip(writeDir).map { case (hit, dir) => hit && !dir })
    val updated  = Mux(inc >= dec, oldEntry.getIncrease(inc - dec), oldEntry.getDecrease(dec - inc))
    t1_thresholdOverflowVec(i)  := updated.value > MaxThreshold.U
    t1_thresholdUnderflowVec(i) := updated.value < MinThreshold.U
    newEntry := Mux(
      updated.value >= MinThreshold.U && updated.value <= MaxThreshold.U,
      updated,
      scThreshold(i)
    )
    t1_thresholdUpdateIncVec(i) := t1_thresholdValid && newEntry.value > oldEntry.value
    t1_thresholdUpdateDecVec(i) := t1_thresholdValid && newEntry.value < oldEntry.value
  }
  dontTouch(t1_writeThresVec)

  // Discard an unpaired sample when its way leaves the floor interval.
  private val nextNearFloor = VecInit(t1_writeThresVec.map(entry => nearFloor(entry.value))).asUInt
  private val thresholdDecPendingNext = (thresholdDecPending ^ ParallelXOR(t1_halfDecMasks)) & nextNearFloor
  thresholdDecPending := thresholdDecPendingNext

  // calculate new path table entries
  private val t1_writePathEntryVec = WireInit(
    VecInit.fill(NumPathTables)(VecInit.fill(NumWays)(0.U.asTypeOf(new ScEntry())))
  )
  t1_oldPathEntries.zip(t1_writePathEntryVec).foreach {
    case (oldEntries: Vec[ScEntry], writeEntries: Vec[ScEntry]) =>
      writeEntries := updateEntry(oldEntries, t1_updateCandidate, t1_writeTakenVec, t1_branchesWayIdxVec)
  }
  dontTouch(t1_writePathEntryVec)

  // calculate new global table entries
  private val t1_writeGlobalEntryVec = WireInit(
    VecInit.fill(NumGlobalTables)(VecInit.fill(NumWays)(0.U.asTypeOf(new ScEntry())))
  )
  t1_oldGlobalEntries.zip(t1_writeGlobalEntryVec).foreach {
    case (oldEntries: Vec[ScEntry], writeEntries: Vec[ScEntry]) =>
      writeEntries := updateEntry(oldEntries, t1_updateCandidate, t1_writeTakenVec, t1_branchesWayIdxVec)
  }

  private val t1_writeBWEntryVec = WireInit(
    VecInit.fill(NumBWTables)(VecInit.fill(NumWays)(0.U.asTypeOf(new ScEntry())))
  )
  t1_oldBWEntries.zip(t1_writeBWEntryVec).foreach {
    case (oldEntries: Vec[ScEntry], writeEntries: Vec[ScEntry]) =>
      writeEntries := updateEntry(oldEntries, t1_updateCandidate, t1_writeTakenVec, t1_branchesWayIdxVec)
  }

  private val t1_writeImliEntryVec = updateEntry(
    t1_oldImliEntries,
    t1_updateCandidate,
    t1_writeTakenVec,
    t1_branchesWayIdxVec
  )

  // calculate bias table new entries and wayMask
  private val t1_writeBiasEntryVec = WireInit(VecInit.fill(BiasTableNumWays)(0.U.asTypeOf(new ScEntry())))

  // For each reslove branch, record its update direction, whether it has been updated, and which way it has been updated to
  private val writeBiasWayMask =
    VecInit(Seq.fill(t1_writeValidVec.length)(VecInit(Seq.fill(t1_oldBiasEntries.length)(false.B))))
  private val writeBiasDirMask =
    VecInit(Seq.fill(t1_writeValidVec.length)(VecInit(Seq.fill(t1_oldBiasEntries.length)(false.B))))
  t1_writeTakenVec.zip(t1_branchesWayIdxVec).zip(t1_branchesScIdxVec).zipWithIndex.foreach {
    case (((taken, writeIdx), oldIdx), i) =>
      val biasWayIdx = Cat(writeIdx, t1_oldBiasLowBits(oldIdx))
      writeBiasWayMask(i)(biasWayIdx) := t1_updateCandidate(i)
      writeBiasDirMask(i)(biasWayIdx) := taken
  }
  t1_oldBiasEntries.zip(t1_writeBiasEntryVec).zipWithIndex.foreach { case ((oldEntry, newEntry), i) =>
    val writeHit = writeBiasWayMask.map(_(i))
    val writeDir = writeBiasDirMask.map(_(i))
    val inc      = PopCount(writeHit.zip(writeDir).map { case (hit, dir) => hit && dir })
    val dec      = PopCount(writeHit.zip(writeDir).map { case (hit, dir) => hit && !dir })

    newEntry.ctr := Mux(inc >= dec, oldEntry.ctr.getIncrease(inc - dec), oldEntry.ctr.getDecrease(dec - inc))
  }
  dontTouch(t1_startPc)
  dontTouch(t1_branchesScIdxHitVec)
  dontTouch(writeBiasWayMask)
  dontTouch(writeBiasDirMask)
  dontTouch(t1_writeBiasEntryVec)

  when(t1_thresholdValid) {
    scThreshold := t1_writeThresVec
  }

  /*
   *  train pipeline stage 2
   */
  private val t2_writeValid          = RegNext(t1_writeValid, false.B)
  private val t2_bankMask            = RegEnable(t1_bankMask, t1_fire)
  private val t2_pathSetIdx          = RegEnable(t1_pathSetIdx, t1_fire)
  private val t2_globalSetIdx        = RegEnable(t1_globalSetIdx, t1_fire)
  private val t2_bwSetIdx            = RegEnable(t1_bwSetIdx, t1_fire)
  private val t2_imliSetIdx          = RegEnable(t1_imliSetIdx, t1_fire)
  private val t2_biasSetIdx          = RegEnable(t1_biasSetIdx, t1_fire)
  private val t2_commonHR            = RegEnable(t1_commonHR, t1_fire)
  private val t2_oldPathEntries      = RegEnable(t1_oldPathEntries, t1_fire)
  private val t2_oldGlobalEntries    = RegEnable(t1_oldGlobalEntries, t1_fire)
  private val t2_oldBWEntries        = RegEnable(t1_oldBWEntries, t1_fire)
  private val t2_oldImliEntries      = RegEnable(t1_oldImliEntries, t1_fire)
  private val t2_oldBiasEntries      = RegEnable(t1_oldBiasEntries, t1_fire)
  private val t2_writePathEntryVec   = RegEnable(t1_writePathEntryVec, t1_fire)
  private val t2_writeGlobalEntryVec = RegEnable(t1_writeGlobalEntryVec, t1_fire)
  private val t2_writeBWEntryVec     = RegEnable(t1_writeBWEntryVec, t1_fire)
  private val t2_writeBiasEntryVec   = RegEnable(t1_writeBiasEntryVec, t1_fire)
  private val t2_writeImliEntryVec   = RegEnable(t1_writeImliEntryVec, t1_fire)
  private val t2_writePathWayMaskVec =
    t2_oldPathEntries.zip(t2_writePathEntryVec).map { case (oldEntries, newEntries) =>
      updateWayMask(oldEntries, newEntries)
    }
  private val t2_writeGlobalEntryWayMaskVec =
    t2_oldGlobalEntries.zip(t2_writeGlobalEntryVec).map { case (oldEntries, newEntries) =>
      updateWayMask(oldEntries, newEntries)
    }
  private val t2_writeBWEntryWayMaskVec =
    t2_oldBWEntries.zip(t2_writeBWEntryVec).map { case (oldEntries, newEntries) =>
      updateWayMask(oldEntries, newEntries)
    }
  private val t2_writeBiasWayMask = WireInit(VecInit.fill(BiasTableNumWays)(false.B))
  t2_oldBiasEntries.zip(t2_writeBiasEntryVec).zip(t2_writeBiasWayMask).foreach {
    case ((oldEntry, newEntry), wayMask) =>
      when(oldEntry.ctr =/= newEntry.ctr) {
        wayMask := true.B
      }
  }
  private val t2_writeImliWayMask = updateWayMask(t2_oldImliEntries, t2_writeImliEntryVec)

  // new entries write back to tables
  pathTable.zip(t2_pathSetIdx).zip(t2_writePathEntryVec).zip(t2_writePathWayMaskVec).foreach {
    case (((table, idx), writeEntries), writeWayMask) =>
      table.io.update.valid    := t2_writeValid && PathEnable.B
      table.io.update.setIdx   := idx
      table.io.update.bankMask := t2_bankMask
      table.io.update.wayMask  := writeWayMask
      table.io.update.entryVec := writeEntries
  }

  globalTable.zip(t2_globalSetIdx).zip(t2_writeGlobalEntryVec).zip(t2_writeGlobalEntryWayMaskVec).foreach {
    case (((table, idx), writeEntries), writeWayMask) =>
      table.io.update.valid    := t2_writeValid && t2_commonHR.valid && GlobalEnable.B
      table.io.update.setIdx   := idx
      table.io.update.bankMask := t2_bankMask
      table.io.update.wayMask  := writeWayMask
      table.io.update.entryVec := writeEntries
  }

  bwTable.zip(t2_bwSetIdx).zip(t2_writeBWEntryVec).zip(t2_writeBWEntryWayMaskVec).foreach {
    case (((table, idx), writeEntries), writeWayMask) =>
      table.io.update.valid    := t2_writeValid && t2_commonHR.valid && BWEnable.B
      table.io.update.setIdx   := idx
      table.io.update.bankMask := t2_bankMask
      table.io.update.wayMask  := writeWayMask
      table.io.update.entryVec := writeEntries
  }

  imliTable.io.update.valid    := t2_writeValid && ImliEnable.B
  imliTable.io.update.setIdx   := t2_imliSetIdx
  imliTable.io.update.bankMask := t2_bankMask
  imliTable.io.update.wayMask  := t2_writeImliWayMask
  imliTable.io.update.entryVec := t2_writeImliEntryVec

  biasTable.io.update.valid    := t2_writeValid && BiasEnable.B
  biasTable.io.update.setIdx   := t2_biasSetIdx
  biasTable.io.update.bankMask := t2_bankMask
  biasTable.io.update.wayMask  := t2_writeBiasWayMask
  biasTable.io.update.entryVec := t2_writeBiasEntryVec

  /*
   *  PerfAccumulate
   */

  // Performance sampling assumes SC stays enabled from prediction through resolve.
  private val thresholdRollingPeriod = 10000
  if (p(PerfCounterOptionsKey).enablePerfPrint || p(PerfCounterOptionsKey).enablePerfDB) {
    val s3_fire = io.stageCtrl.s3_fire && io.enable
    val s3_providerCount = RegEnable(
      PopCount(s2_hitMask.zip(s2_providerValid).map { case (hit, provider) => hit && provider }),
      s2_fire
    )

    XSPerfAccumulate("total_pred_provider", Mux(s3_fire, s3_providerCount, 0.U))
    XSPerfAccumulate("total_pred_use_sc", Mux(s3_fire, PopCount(io.meta.useScPred), 0.U))

    case class ResolvedBranch(
        lane:        UInt,
        way:         UInt,
        conditional: Bool,
        hit:         Bool,
        provider:    Bool,
        useSc:       Bool,
        taken:       Bool,
        scCorrect:   Bool,
        tageCorrect: Bool
    )

    // Use the same MBTB lane as SC training, including branches it skips for updates.
    val resolved = t1_branches.zipWithIndex.map { case (branch, i) =>
      val lane        = t1_branchesScIdxVec(i)
      val way         = t1_branchesWayIdxVec(i)
      val conditional = t1_fire && branch.valid && branch.bits.attribute.isConditional
      val hit         = conditional && t1_branchesScIdxHitVec(i) && t1_mbtbConditional(lane)
      ResolvedBranch(
        lane,
        way,
        conditional,
        hit,
        hit && t1_meta.tagePredValid(lane),
        t1_meta.useScPred(lane),
        branch.bits.taken,
        t1_meta.scPred(lane) === branch.bits.taken,
        t1_baselineTaken(lane) === branch.bits.taken
      )
    }

    def countResolved(name: String)(event: ResolvedBranch => Bool): Unit =
      XSPerfAccumulate(name, PopCount(resolved.map(event)))

    def countByLane(name: String)(event: ResolvedBranch => Bool): Unit =
      for (lane <- 0 until NumBtbResultEntries) {
        countResolved(s"$name${lane}")(branch => branch.lane === lane.U && event(branch))
      }

    def countByWay(name: String)(event: ResolvedBranch => Bool): Unit =
      for (way <- 0 until NumWays) {
        countResolved(s"$name${way}")(branch => branch.way === way.U && event(branch))
      }

    val used   = (branch: ResolvedBranch) => branch.provider && branch.useSc
    val unused = (branch: ResolvedBranch) => branch.provider && !branch.useSc

    countResolved("total_resolved_conditional")(_.conditional)
    countResolved("total_resolved_no_mbtb_match")(branch => branch.conditional && !branch.hit)
    countResolved("total_resolved_no_provider")(branch => branch.hit && !branch.provider)
    countResolved("total_resolved_provider")(_.provider)
    countResolved("total_resolved_use_sc")(used)
    countResolved("total_resolved_not_use_sc")(unused)
    countByLane("t1_use_sc")(used)
    countByLane("t1_not_use_sc")(unused)
    countByWay("threshold_use_sc")(used)
    countByWay("threshold_not_use_sc")(unused)

    // Use prediction-time provider confidence and count each request before same-way aggregation.
    def countByConfidence(name: String)(matches: SaturateCounter => Bool): Unit = {
      val inClass  = resolved.map(branch => matches(t1_tageCtr(branch.lane)))
      val provider = resolved.indices.map(i => inClass(i) && resolved(i).provider)
      val inc = PopCount(resolved.indices.map(i => inClass(i) && t1_needThresholdUpdate(i) && t1_scWrong(i)))
      val dec = PopCount(resolved.indices.map(i => inClass(i) && t1_needThresholdUpdate(i) && !t1_scWrong(i)))
      XSPerfAccumulate(s"total_resolved_provider_$name", PopCount(provider))
      XSPerfAccumulate(s"threshold_attempt_inc_$name", inc)
      XSPerfAccumulate(s"threshold_attempt_dec_$name", dec)
      if (p(PerfCounterOptionsKey).enablePerfPrint) {
        def countOutcome(event: String)(matchesEvent: ResolvedBranch => Bool): Unit = {
          val hits = resolved.indices.map(i => inClass(i) && matchesEvent(resolved(i)))
          XSPerfAccumulate(s"${event}_$name", PopCount(hits))
        }

        countOutcome("total_resolved_use_sc")(used)
        countOutcome("total_sc_correct_tage_wrong")(b => used(b) && b.scCorrect && !b.tageCorrect)
        countOutcome("total_sc_wrong_tage_correct")(b => used(b) && !b.scCorrect && b.tageCorrect)
        countOutcome("total_not_use_sc_correct_tage_wrong")(b => unused(b) && b.scCorrect && !b.tageCorrect)
        countOutcome("total_not_use_sc_wrong_tage_correct")(b => unused(b) && !b.scCorrect && b.tageCorrect)

        // Attribute requests to the physical threshold way before same-cycle cancellation.
        for (way <- 0 until NumWays) {
          val hit    = resolved.indices.map(i => inClass(i) && thresholdWayMask(i)(way))
          val wayInc = PopCount(hit.indices.map(i => hit(i) && t1_scWrong(i)))
          val wayDec = PopCount(hit.indices.map(i => hit(i) && !t1_scWrong(i)))
          XSPerfAccumulate(s"threshold_attempt_inc_${name}_way$way", wayInc)
          XSPerfAccumulate(s"threshold_attempt_dec_${name}_way$way", wayDec)
        }
      }
      XSPerfRolling(s"rolling_sc_threshold_attempt_inc_$name", inc, thresholdRollingPeriod, clock, reset)
      XSPerfRolling(s"rolling_sc_threshold_attempt_dec_$name", dec, thresholdRollingPeriod, clock, reset)
    }
    countByConfidence("high")(_.isSaturate)
    countByConfidence("mid")(_.isMid)
    countByConfidence("low")(_.isWeak)

    for {
      scCorrect   <- Seq(true, false)
      tageCorrect <- Seq(true, false)
    } {
      val scResult   = if (scCorrect) "correct" else "wrong"
      val tageResult = if (tageCorrect) "correct" else "wrong"
      val name       = s"sc_${scResult}_tage_$tageResult"
      val outcome = (branch: ResolvedBranch) =>
        (branch.scCorrect === scCorrect.B) &&
          (branch.tageCorrect === tageCorrect.B)
      countByLane(name)(branch => used(branch) && outcome(branch))
      val usedCount   = PopCount(resolved.map(branch => used(branch) && outcome(branch)))
      val unusedCount = PopCount(resolved.map(branch => unused(branch) && outcome(branch)))
      XSPerfAccumulate(s"total_$name", usedCount)
      XSPerfAccumulate(s"total_not_use_$name", unusedCount)
      if (scCorrect != tageCorrect) {
        XSPerfRolling(s"rolling_$name", usedCount, thresholdRollingPeriod, clock, reset)
      }
      // Count both sources of raw decrement candidates before high-confidence pairing.
      if (scCorrect) {
        XSPerfRolling(s"rolling_not_use_$name", unusedCount, thresholdRollingPeriod, clock, reset)
      }
    }

    countResolved("total_sc_correct")(branch => used(branch) && branch.scCorrect)
    countResolved("total_sc_wrong")(branch => used(branch) && !branch.scCorrect)
    countResolved("total_tage_correct")(branch => used(branch) && branch.tageCorrect)
    countResolved("total_tage_wrong")(branch => used(branch) && !branch.tageCorrect)

    // Component direction is the sign of that table group's score, on adopted SC predictions.
    val components = Seq(
      ("path", t1_meta.debug_scPathTakenVec.get, PathEnable.B),
      ("global", t1_meta.debug_scGlobalTakenVec.get, GlobalEnable.B && t1_commonHR.valid),
      ("bw", t1_meta.debug_scBWTakenVec.get, BWEnable.B && t1_commonHR.valid),
      ("imli", t1_meta.debug_scImliTakenVec.get, ImliEnable.B),
      ("bias", t1_meta.debug_scBiasTakenVec.get, BiasEnable.B)
    )
    for {
      (table, predictions, valid) <- components
      correct                     <- Seq(true, false)
    } {
      val name = s"sc_${table}_${if (correct) "correct" else "wrong"}"
      val event = (branch: ResolvedBranch) =>
        used(branch) && valid &&
          ((predictions(branch.lane) === branch.taken) === correct.B)
      countByLane(name)(event)
      countResolved(s"total_$name")(event)
    }
  }

  // Count adopted SC branches that pass the t0 training filter.
  XSPerfAccumulate(
    "total_train_use_sc",
    PopCount(t1_writeValidVec.zip(t1_branchesScIdxVec).map { case (valid, lane) =>
      valid && t1_meta.useScPred(lane)
    })
  )

  // Count enabled t2 updates with the same way masks that feed the write buffers.
  private val tableGroups = Seq(
    "path"   -> pathTable,
    "global" -> globalTable,
    "bw"     -> bwTable,
    "imli"   -> Seq(imliTable),
    "bias"   -> Seq(biasTable)
  )
  private val changedByGroup = tableGroups.map { case (name, tables) =>
    val groupWidth = if (name == "bias") 1 << BiasUseTageBitWidth else 1
    (0 until NumWays).map { way =>
      val changed = tables.flatMap { table =>
        val ways = table.io.update.wayMask.slice(way * groupWidth, (way + 1) * groupWidth)
        ways.map(_ && table.io.update.valid)
      }.reduce(_ || _)
      XSPerfAccumulate(s"${name}_table_change$way", changed)
      changed
    }
  }
  private val changedScWays = (0 until NumWays).map { way =>
    val changed = changedByGroup.map(_(way)).reduce(_ || _)
    XSPerfAccumulate(s"sc_train$way", changed)
    changed
  }
  XSPerfAccumulate("total_sc_train", changedScWays.reduce(_ || _))

  private val thresholdWindowEnd = if (p(PerfCounterOptionsKey).enablePerfDB) {
    chisel3.util.Counter(true.B, thresholdRollingPeriod)._2
  } else false.B

  if (p(PerfCounterOptionsKey).enablePerfPrint) {
    // A training bundle shares a read across its branches. Count it once, even after a stall.
    val readForUsed = t0_writeValidVec.zip(t0_branchesScIdxVec).map { case (valid, lane) =>
      valid && t0_meta.useScPred(lane)
    }.reduce(_ || _)
    XSPerfAccumulate("train_read_bundles", t0_fire && t0_needWrite)
    XSPerfAccumulate("train_read_only_unused_sc", t0_fire && t0_needWrite && !readForUsed)

    XSPerfAccumulate("threshold_sample_cycles", io.enable)
    // Dump the state after this cycle's requests, including the one carried across warmup.
    XSPerfReference("threshold_half_dec_pending_mask", thresholdDecPendingNext)
    for (way <- 0 until NumWays) {
      val samples = t1_halfDecMasks.map(_(way))
      val pairs   = samples.indices.map(i => samples(i) && t1_needThresholdUpdate(i))
      XSPerfAccumulate(s"threshold_half_dec_samples_way$way", PopCount(samples))
      XSPerfAccumulate(s"threshold_half_dec_pairs_way$way", PopCount(pairs))

      // Match the existing minimum by sampling the register each enabled cycle.
      val value = scThreshold(way).value
      XSPerfMax(s"threshold_way$way", value, io.enable)
      XSPerfAccumulate(s"threshold_way${way}_sum", Mux(io.enable, value, 0.U))
      XSPerfAccumulate(s"threshold_way${way}_at_floor_cycles", io.enable && value === MinThreshold.U)
      XSPerfAccumulate(s"threshold_way${way}_above_init_cycles", io.enable && value > ThresholdInit.U)
      XSPerfReference(s"threshold_way${way}_end", t1_writeThresVec(way).value)
    }
  }

  for (way <- 0 until NumWays) {
    val writeHit = thresholdWayMask.map(_(way))
    val writeDir = thresholdDirMask.map(_(way))
    val thresholdAttemptInc = PopCount(writeHit.zip(writeDir).map { case (hit, dir) => hit && dir })
    val thresholdAttemptDec = PopCount(writeHit.zip(writeDir).map { case (hit, dir) => hit && !dir })
    XSPerfAccumulate(s"threshold_attempt_inc_way$way", thresholdAttemptInc)
    XSPerfAccumulate(s"threshold_attempt_dec_way$way", thresholdAttemptDec)
    XSPerfAccumulate(s"threshold_update_inc_way$way", t1_thresholdUpdateIncVec(way))
    XSPerfAccumulate(s"threshold_update_dec_way$way", t1_thresholdUpdateDecVec(way))
    val underflow = t1_thresholdValid && t1_thresholdUnderflowVec(way)
    val overflow  = t1_thresholdValid && t1_thresholdOverflowVec(way)
    XSPerfAccumulate(s"threshold_underflow_way$way", underflow)
    XSPerfAccumulate(s"threshold_overflow_way$way", overflow)
    XSPerfMin(s"threshold_way$way", scThreshold(way).value, io.enable)

    // Rolling sums its inputs. Sample the post-update threshold only on the last cycle of each window.
    XSPerfSeqRolling(
      "rolling_sc_threshold",
      true.B,
      Seq(
        (s"value_way$way", thresholdWindowEnd, t1_writeThresVec(way).value),
        (s"attempt_inc_way$way", true.B, thresholdAttemptInc),
        (s"attempt_dec_way$way", true.B, thresholdAttemptDec),
        (s"underflow_way$way", underflow),
        (s"overflow_way$way", overflow)
      ),
      thresholdRollingPeriod,
      clock,
      reset
    )
  }
  XSPerfAccumulate("threshold_try_overflow", Mux(t1_thresholdValid, PopCount(t1_thresholdOverflowVec), 0.U))
  XSPerfAccumulate("threshold_try_underflow", Mux(t1_thresholdValid, PopCount(t1_thresholdUnderflowVec), 0.U))

  dontTouch(s2_sumPercsum)
  dontTouch(s2_totalPercsum)
  dontTouch(s2_hitMask)
  dontTouch(s2_scPred)
  dontTouch(s2_useScPred)
  dontTouch(t1_branchesWayIdxVec)
  dontTouch(t1_writeThresVec)
  dontTouch(t1_meta)

  // Index mismatches are per train-read bundle, on tables that actually read.
  private val indexChecks = Seq(
    ("path", PathEnable.B, t1_meta.debug_predPathIdx.get.toSeq, t1_pathSetIdx.toSeq),
    ("global", GlobalEnable.B && t1_commonHR.valid, t1_meta.debug_predGlobalIdx.get.toSeq, t1_globalSetIdx.toSeq),
    ("bw", BWEnable.B && t1_commonHR.valid, t1_meta.debug_predBWIdx.get.toSeq, t1_bwSetIdx.toSeq),
    ("imli", ImliEnable.B, Seq(t1_meta.debug_predImliIdx.get), Seq(t1_imliSetIdx)),
    ("bias", BiasEnable.B, Seq(t1_meta.debug_predBiasIdx.get), Seq(t1_biasSetIdx))
  )
  indexChecks.foreach { case (table, enabled, predIndices, trainIndices) =>
    val diff = predIndices.zip(trainIndices).map { case (pred, train) => pred =/= train }.reduce(_ || _)
    XSPerfAccumulate(s"sc_${table}_predIdx_diff_trainIdx", t1_writeValid && enabled && diff)
  }

  XSPerfAccumulate("sc_global_table_invalid", s0_fire && GlobalEnable.B && !s0_commonHR.valid)
  XSPerfAccumulate("sc_global_table_valid", s0_fire && GlobalEnable.B && s0_commonHR.valid)

  /* *** Sc Trace *** */
  private val scTraceVec = Wire(Vec(ResolveEntryBranchNumber, Valid(new ScConditionalBranchTrace)))
  scTraceVec.zipWithIndex.foreach { case (trace, i) =>
    val predWayIdx  = t1_branchesScIdxVec(i)
    val tableWayIdx = t1_branchesWayIdxVec(i)
    trace.valid        := t1_writeValidVec(i)
    trace.bits.startPc := t1_startPc
    trace.bits.cfiPc   := t1_branches(i).bits.debug_realCfiPc.getOrElse(0.U(VAddrBits.W))

    trace.bits.providerValid := t1_meta.tagePredValid(predWayIdx)
    trace.bits.providerTaken := t1_tagePred(predWayIdx)
    trace.bits.providerCtr   := t1_tageCtr(predWayIdx).value

    trace.bits.pathResp   := VecInit(t1_oldPathEntries.map(v => v(tableWayIdx).asUInt))
    trace.bits.globalResp := VecInit(t1_oldGlobalEntries.map(v => v(tableWayIdx).asUInt))
    val biasWayIdx = Cat(tableWayIdx, t1_oldBiasLowBits(predWayIdx))
    trace.bits.biasResp := t1_oldBiasEntries(biasWayIdx).asUInt

    trace.bits.sumAboveThres := t1_meta.sumAboveThres(predWayIdx)
    trace.bits.scPred        := t1_meta.scPred(predWayIdx)
    trace.bits.useSc         := t1_meta.useScPred(predWayIdx)

    trace.bits.actualTaken := t1_writeTakenVec(i)
    trace.bits.mispredict  := t1_branches(i).bits.mispredict

    // The training trace compares SC against the provider recorded in this row.
    val scCorrect       = t1_meta.scPred(predWayIdx) === t1_writeTakenVec(i)
    val providerCorrect = t1_tagePred(predWayIdx) === t1_writeTakenVec(i)
    val useSc           = t1_meta.useScPred(predWayIdx)
    trace.bits.scCorrectTageWrong   := useSc && scCorrect && !providerCorrect
    trace.bits.scWrongTageCorrect   := useSc && !scCorrect && providerCorrect
    trace.bits.scCorrectTageCorrect := useSc && scCorrect && providerCorrect
    trace.bits.scWrongTageWrong     := useSc && !scCorrect && !providerCorrect
    trace.bits.scWrong              := useSc && !scCorrect
    trace.bits.scCorrect            := useSc && scCorrect

  }

  private val scTraceDBTables = (0 until ResolveEntryBranchNumber).map { i =>
    ChiselDB.createTable(s"scCondTrace_${i}", new ScConditionalBranchTrace, EnableScTrace)
  }
  scTraceDBTables.zip(scTraceVec).foreach { case (dbTable, condTrace) =>
    dbTable.log(
      data = condTrace.bits,
      en = condTrace.valid,
      clock = clock,
      reset = reset
    )
  }
}
