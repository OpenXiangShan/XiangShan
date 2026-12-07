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
import scala.math.min
import utility.Constantin
import utility.ParallelXOR
import utils.AddrField
import xiangshan.XSCoreParamsKey
import xiangshan.frontend.PrunedAddr
import xiangshan.frontend.bpu.FoldedHistoryInfo
import xiangshan.frontend.bpu.PhrHelper
import xiangshan.frontend.bpu.SaturateCounter
import xiangshan.frontend.bpu.SaturateCounterInit
import xiangshan.frontend.bpu.ScTableInfo
import xiangshan.frontend.bpu.SignedSaturateCounter
import xiangshan.frontend.bpu.SignedSaturateCounterInit
import xiangshan.frontend.bpu.history.phr.PhrAllFoldedHistories

trait Helpers extends HasScParameters with PhrHelper {
  /* *** Runtime DSE configuration ***
   * Physical tables are sized for the largest supported configuration. At the start of a
   * run Constantin selects the active configuration, which then stays constant. The helpers
   * below clamp and saturate all state to that active configuration.
   */

  private def clamp(value: UInt, min: Int, max: Int): UInt =
    Mux(value < min.U, min.U, Mux(value > max.U, max.U, value))

  // Generate the Constantin records that select the active SC configuration at runtime.
  def generateConstantinConfig(): ScConstantinConfig = {
    val hartId = p(XSCoreParamsKey).HartId
    val config = Wire(new ScConstantinConfig)

    def createRecord(name: String, initValue: Int, width: Int): UInt =
      Constantin.createRecord(name, initValue)(width - 1, 0)

    // Active set count per table.
    def connect(configs: Vec[ScTableConfig], infos: Seq[ScTableInfo], prefix: String): Unit =
      infos.zip(configs).zipWithIndex.foreach { case ((info, tableConfig), tableIdx) =>
        tableConfig.numSetsLog2 := createRecord(
          s"${prefix}NumSetsLog2_${hartId}_$tableIdx",
          log2Ceil(info.NumSets),
          tableConfig.numSetsLog2.getWidth
        )
      }
    connect(config.pathTableConfigs, PathTableInfos, "scPathTable")
    connect(config.globalTableConfigs, GlobalTableInfos, "scGlobalTable")
    connect(config.bwTableConfigs, BackwardTableInfos, "scBwTable")
    config.imliTableConfig.numSetsLog2 := createRecord(
      s"scImliTableNumSetsLog2_${hartId}",
      log2Ceil(ImliTableInfo.NumSets),
      config.imliTableConfig.numSetsLog2.getWidth
    )
    config.biasTableConfig.numSetsLog2 := createRecord(
      s"scBiasTableNumSetsLog2_${hartId}",
      log2Ceil(BiasTableInfo.NumSets),
      config.biasTableConfig.numSetsLog2.getWidth
    )

    // Active global knobs.
    config.ctrWidth := createRecord(
      s"scCtrWidth_${hartId}",
      scParameters.CtrWidth,
      config.ctrWidth.getWidth
    )
    config.thresholdInit := createRecord(
      s"scThresholdInit_${hartId}",
      scParameters.ThresholdInit,
      config.thresholdInit.getWidth
    )
    config
  }

  /* *** Active configuration resolution *** */

  def getActiveNumSetsLog2(requestedNumSetsLog2: UInt): UInt =
    clamp(requestedNumSetsLog2, MinNumSetsLog2, MaxNumSetsLog2)

  def getActiveNumSets(requestedNumSetsLog2: UInt): UInt =
    UIntToOH(getActiveNumSetsLog2(requestedNumSetsLog2), MaxSetIdxWidth + 1)

  def maskSetIndex(setIdx: UInt, requestedNumSetsLog2: UInt): UInt =
    setIdx & (getActiveNumSets(requestedNumSetsLog2) - 1.U)(MaxSetIdxWidth - 1, 0)

  def getActiveCtrWidth(requestedWidth: UInt): UInt =
    clamp(requestedWidth, MinCtrWidth, MaxCtrWidth)

  // Percsum of a saturated active-width counter: Cat(ctr, 1) has maximum (1 << W) - 1.
  def getActiveCtrPercsum(requestedWidth: UInt): UInt =
    (1.U << getActiveCtrWidth(requestedWidth)) - 1.U

  // Maximum threshold that the active counter width can drive at the highest TAGE confidence.
  def getActiveMaxThreshold(requestedWidth: UInt): UInt =
    (getActiveCtrPercsum(requestedWidth) * NumTables.U) << HighConfidenceThresholdShift

  def getThresholdCounter(init: UInt): SaturateCounter =
    SaturateCounterInit(ThresholdWidth, init)

  /* *** Counter saturation at the active width *** */

  private def getActiveCtrHalfValue(requestedWidth: UInt): UInt = {
    val width = getActiveCtrWidth(requestedWidth)
    (1.U((PhysicalCtrWidth + 1).W) << (width - 1.U))(PhysicalCtrWidth - 1, 0)
  }

  def getActiveCtrSaturatePositive(requestedWidth: UInt): SInt =
    (getActiveCtrHalfValue(requestedWidth) - 1.U).asSInt

  def getActiveCtrSaturateNegative(requestedWidth: UInt): SInt =
    (0.U(PhysicalCtrWidth.W) - getActiveCtrHalfValue(requestedWidth)).asSInt

  // Keep stored counters at the physical width, but saturate them at the active width.
  def normalizeCtr(counter: SignedSaturateCounter, requestedWidth: UInt): SignedSaturateCounter = {
    val value  = counter.value
    val posSat = getActiveCtrSaturatePositive(requestedWidth)
    val negSat = getActiveCtrSaturateNegative(requestedWidth)
    SignedSaturateCounterInit(PhysicalCtrWidth, Mux(value > posSat, posSat, Mux(value < negSat, negSat, value)))
  }

  /* *** Active configuration sanity checks *** */

  // Fail fast on unsupported DSE points instead of silently producing wrong predictions.
  def checkActiveConfig(config: ScConstantinConfig, fire: Bool): Unit = when(fire) {
    def check(tableConfig: ScTableConfig, name: String): Unit =
      assert(
        tableConfig.numSetsLog2 >= MinNumSetsLog2.U && tableConfig.numSetsLog2 <= MaxNumSetsLog2.U,
        s"$name active set count log2 must be between $MinNumSetsLog2 and $MaxNumSetsLog2"
      )
    config.pathTableConfigs.zipWithIndex.foreach { case (tableConfig, tableIdx) =>
      check(tableConfig, s"SC path table $tableIdx")
    }
    config.globalTableConfigs.zipWithIndex.foreach { case (tableConfig, tableIdx) =>
      check(tableConfig, s"SC global table $tableIdx")
    }
    config.bwTableConfigs.zipWithIndex.foreach { case (tableConfig, tableIdx) =>
      check(tableConfig, s"SC bw table $tableIdx")
    }
    check(config.imliTableConfig, "SC imli table")
    check(config.biasTableConfig, "SC bias table")
    assert(
      config.ctrWidth >= MinCtrWidth.U && config.ctrWidth <= MaxCtrWidth.U,
      s"SC active counter width must be between $MinCtrWidth and $MaxCtrWidth"
    )
    val activeMaxThreshold = getActiveMaxThreshold(config.ctrWidth)
    assert(
      MinThreshold.U <= activeMaxThreshold,
      s"SC active counter width leaves no valid threshold range (MinThreshold=$MinThreshold)"
    )
    assert(
      config.thresholdInit >= MinThreshold.U && config.thresholdInit <= activeMaxThreshold,
      s"SC threshold init must be between $MinThreshold and the maximum threshold of the active counter width"
    )
  }

  def sign(x: SInt): Bool = x(x.getWidth - 1)
  def pos(x:  SInt): Bool = !sign(x)
  def neg(x:  SInt): Bool = sign(x)

  protected def generateAddrField(setIdxWidth: Option[Int] = None): AddrField = AddrField(
    Seq(
      ("instOffset", instOffsetBits),
      ("bankIdx", BankWidth),
      ("shiftBits", ShiftBits)
    ) ++ (if (setIdxWidth.isDefined) Seq(("setIdx", setIdxWidth.get)) else Seq()),
    maxWidth = Option(VAddrBits)
  )

  lazy val addrFields = generateAddrField()

  // sc should start using startPc as setIdx from the highest bit of CfiPosition
  def getBankMask(pc: PrunedAddr): UInt =
    UIntToOH(addrFields.extract("bankIdx", pc))

  def getWayIdx(cfiPosition: UInt): UInt = {
    val nChunks = (cfiPosition.getWidth + log2Ceil(NumWays) - 1) / log2Ceil(NumWays)
    val hashChunks = (0 until nChunks) map { i =>
      cfiPosition(min((i + 1) * log2Ceil(NumWays), cfiPosition.getWidth) - 1, i * log2Ceil(NumWays))
    }
    ParallelXOR(hashChunks)
  }

  def getBiasIdxLowBits(ctr: SaturateCounter, valid: Bool): UInt =
    Cat(valid && ctr.isWeak, valid && ctr.isPositive)

  def getPercsum(ctr: SInt): SInt = Cat(ctr, 1.U(1.W)).asSInt

  def aboveThreshold(scSum: SInt, threshold: UInt): Bool =
    ((scSum > threshold.zext) && pos(scSum)) || ((scSum < -threshold.zext) && neg(scSum))

  // Accumulate update information for multiple branches using update methods
  def updateEntry(
      oldEntries:    Vec[ScEntry],
      writeValidVec: Vec[Bool],
      takenMask:     Vec[Bool],
      wayIdxVec:     Vec[UInt],
      branchIdxVec:  Vec[UInt],
      metaData:      ScMeta,
      ctrWidth:      UInt
  ): Vec[ScEntry] = {
    require(
      writeValidVec.length == takenMask.length &&
        writeValidVec.length == wayIdxVec.length &&
        writeValidVec.length == branchIdxVec.length,
      "Length of writeValidVec, takenMask, wayIdxVec and branchIdxVec should be the same"
    )
    val newEntries = Wire(Vec(oldEntries.length, new ScEntry()))
    // For each resolved branch, record its update direction, update requirement, and target way.
    val writeNeedMask = VecInit(Seq.fill(writeValidVec.length)(VecInit(Seq.fill(oldEntries.length)(false.B))))
    val writeDirMask  = VecInit(Seq.fill(writeValidVec.length)(VecInit(Seq.fill(oldEntries.length)(false.B))))
    writeValidVec.zip(takenMask).zip(wayIdxVec).zip(branchIdxVec).zipWithIndex.foreach {
      case ((((valid, taken), writeIdx), oldIdx), i) =>
        val needUpdate = valid && metaData.tagePredValid(oldIdx) &&
          (metaData.scPred(oldIdx) =/= taken || !metaData.sumAboveThres(oldIdx))
        writeNeedMask(i)(writeIdx) := needUpdate
        writeDirMask(i)(writeIdx)  := taken
    }
    oldEntries.zip(newEntries).zipWithIndex.foreach { case ((oldEntry, newEntry), i) =>
      val writeHit = writeNeedMask.map(_(i))
      val writeDir = writeDirMask.map(_(i))
      val inc      = PopCount(writeHit.zip(writeDir).map { case (hit, dir) => hit && dir })
      val dec      = PopCount(writeHit.zip(writeDir).map { case (hit, dir) => hit && !dir })
      newEntry.ctr := normalizeCtr(
        Mux(inc >= dec, oldEntry.ctr.getIncrease(inc - dec), oldEntry.ctr.getDecrease(dec - inc)),
        ctrWidth
      )
    }
    newEntries
  }

  def updateWayMask(
      oldEntries: Vec[ScEntry],
      newEntries: Vec[ScEntry]
  ): Vec[Bool] = {
    require(
      oldEntries.length == newEntries.length && newEntries.length == NumWays,
      "Length of oldEntries and newEntries should be same as NumWays"
    )
    val updateWayMask = WireInit(VecInit.fill(NumWays)(false.B))
    oldEntries.zip(newEntries).zip(updateWayMask).foreach {
      case ((oldEntry, newEntry), wayMask) =>
        when(oldEntry.ctr.value =/= newEntry.ctr.value) {
          wayMask := true.B
        }
    }
    updateWayMask
  }
}

trait AbstractTableHelper extends Helpers {
  protected def TableInfo: ScTableInfo

  // Physical resources are always sized to the maximum supported configuration.
  final protected def NumSets: Int = MaxNumSets

  final protected def SetIdxWidth: Int = MaxSetIdxWidth

  override lazy val addrFields = generateAddrField(Option(SetIdxWidth))

  // The folded history depends on the active set count, so generate the index for every
  // supported count and select the active one. This is the core DSE hook of SC indexing.
  protected def getSetIdx(pc: PrunedAddr, requestedNumSetsLog2: UInt)(foldedHistFor: Int => UInt): UInt = {
    val pcSetIdx          = addrFields.extract("setIdx", pc)
    val activeNumSetsLog2 = getActiveNumSetsLog2(requestedNumSetsLog2)
    val candidates = SupportedNumSetsLog2.map { numSetsLog2 =>
      val foldedHist = foldedHistFor(numSetsLog2)
      (activeNumSetsLog2 === numSetsLog2.U) ->
        maskSetIndex(pcSetIdx ^ foldedHist.pad(SetIdxWidth), activeNumSetsLog2)
    }
    MuxCase(candidates.head._2, candidates)
  }
}

trait PathTableHelper extends AbstractTableHelper {
  final protected def HistoryLength: Int = TableInfo.HistoryLength

  def getPathTableIdx(
      pc:                   PrunedAddr,
      allFh:                PhrAllFoldedHistories,
      requestedNumSetsLog2: UInt
  ): UInt = getSetIdx(pc, requestedNumSetsLog2) { numSetsLog2 =>
    if (HistoryLength > 0) {
      val info = new FoldedHistoryInfo(HistoryLength, min(HistoryLength, numSetsLog2))
      allFh.getHistWithInfo(info).foldedHist
    } else 0.U
  }
}

trait CommonTableHelper extends AbstractTableHelper {
  final protected def HistoryLength: Int = TableInfo.HistoryLength

  // Use pc ^ folded history as the set index (ghr/imli/bw tables).
  def getTableIdx(pc: PrunedAddr, hist: UInt, requestedNumSetsLog2: UInt): UInt =
    getSetIdx(pc, requestedNumSetsLog2) { numSetsLog2 =>
      if (HistoryLength > 0) computeFoldedHist(hist, numSetsLog2)(HistoryLength) else 0.U
    }
}

trait BiasTableHelper extends AbstractTableHelper {

  def getBiasTableIdx(pc: PrunedAddr, requestedNumSetsLog2: UInt): UInt =
    maskSetIndex(addrFields.extract("setIdx", pc), requestedNumSetsLog2)
}
