/***************************************************************************************
 * Copyright (c) 2025 Beijing Institute of Open Source Chip (BOSC)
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

package xiangshan.backend

import org.chipsalliance.cde.config.Parameters
import chisel3._
import chisel3.util._
import xiangshan._
import xiangshan.backend.Bundles._
import xiangshan.backend.datapath.DataConfig._
import xiangshan.backend.datapath._
import xiangshan.backend.datapath.WbConfig._
import xiangshan.backend.fu.{CSRFileIO, FenceIO, FuType}
import xiangshan.backend.regfile.RfWritePortBundle
import xiangshan.backend.exu.ExuBlock
import xiangshan.mem._
import xiangshan.mem.Bundles.LrqCreditUpdate
import utility._
import utils.BundleUtils.makeValid
import xiangshan.backend.fu.vector.Bundles.{VType, Vstart}
import xiangshan.backend.fu.wrapper.{CSRInput, CSRToDecode}
import xiangshan.backend.rob.RobPtr
import xiangshan.backend.issue.EntryBundles.RespType
import xiangshan.backend.issue._
import difftest.plugin.topdown.TopdownIQInfoCollect


class Region(val params: SchdBlockParams)(implicit p: Parameters) extends XSModule with HasCriticalErrors {
  val io = IO(new RegionIO(params))
  val issueQueues = params.issueBlockParams.map { case iqParam =>
     Module(new IssueQueueImp()(p,iqParam)).suggestName("issueQueue" + iqParam.allExuParams.map(_.name).reduce(_ + _) + "_" + iqParam.getIQFuName)
  }
  issueQueues.map(x =>{
    println(s"[Region] iqParam.getIQName = ${x.param.getIQName}")
    println(s"[Region] Class name: ${x.getClass.getSimpleName}")
    println(s"[Region] iqParam.inIntSchd: ${x.param.inIntSchd}")
    println(s"[Region] iqParam.isMemAddrIQ: ${x.param.isMemAddrIQ}")
  }
  )
  println(s"[Region] ${params.schdType}")
  val prefix = if (params.isIntSchd) "int" else if (params.isFpSchd) "fp" else "vec"
  val dataPath = Module(new DataPath()(p, backendParams, params)).suggestName(prefix + "DataPath")
  val bypassNetwork = Module(new BypassNetwork()(p, backendParams)).suggestName(prefix + "BypassNetwork")
  val exuBlock = Module(new ExuBlock()(p, params)).suggestName(prefix + "ExuBlock")
  val wbDataPath = Module(new WbDataPath(backendParams, params)).suggestName(prefix + "WBDataPath")
  val og2ForVector = Option.when(params.isVecSchd)(Module(new Og2ForVector(backendParams)).suggestName(prefix + "OG2ForVector"))
  val wbFuBusyTable = Module(new WbFuBusyTable()(p, backendParams)).suggestName(prefix + "WBFuBusyTable")

  wbFuBusyTable.io.in.intSchdBusyTable := io.intSchdBusyTable
  wbFuBusyTable.io.in.fpSchdBusyTable := io.fpSchdBusyTable
  wbFuBusyTable.io.in.vfSchdBusyTable := io.vfSchdBusyTable
  val og0Cancel = dataPath.io.og0Cancel
  val og1Cancel = dataPath.io.og1Cancel
  val allWakeup = if (params.isIntSchd) issueQueues.flatMap(_.io.wakeupToIQ) ++ io.wakeUpFromFp.get
                  else if (params.isFpSchd) issueQueues.flatMap(_.io.wakeupToIQ) ++ io.wakeUpFromInt.get.filter(_.bits.params.hasLoadExu)
                  else issueQueues.flatMap(_.io.wakeupToIQ)
  val iqWakeUpBundle: Map[Int, ValidIO[IssueQueueIQWakeUpBundle]] = allWakeup.map(x => (x.bits.exuIdx, x)).toMap
  val iqWakeUpBundleDelayed: Map[Int, ValidIO[IssueQueueIQWakeUpBundle]] =
    allWakeup
    .map{ case x =>
      val delayed = Wire(chiselTypeOf(x))
      // TODO: add clock gate use Wen, remove issuequeue wakeupToIQ logic Wen = Wen && valid
      delayed := RegNext(x)
      (x.bits.exuIdx, delayed)
    }.toMap
  // Connect bundles having the same wakeup source
  issueQueues.zipWithIndex.foreach { case (iq, i) =>
    println(s"[Region_${params.schdType}] iq.param.getIQName = ${iq.param.getIQName}")
    println(s"[Region_${params.schdType}] iq.io.wakeupFromIQ.size = ${iq.io.wakeupFromIQ.size}")
    if (params.isIntSchd) println(s"[Region_${params.schdType}] io.wakeUpFromFp.size = ${io.wakeUpFromFp.get.size}")
    if (params.isFpSchd) println(s"[Region_${params.schdType}] io.wakeUpFromInt.filter(_.bits.params.hasLoadExu).size = ${io.wakeUpFromInt.get.filter(_.bits.params.hasLoadExu).size}")
    println(s"[Region_${params.schdType}] iqWakeUpBundle = ${iqWakeUpBundle.keys.toList.sorted}")
    iq.io.wakeupFromIQ.foreach { wakeUp =>
      val exuIdx = wakeUp.bits.exuIdx
      println(s"[Region_${params.schdType}] Connect wakeup exuName = ${backendParams.allExuParams(exuIdx).name}, exuIdx = ${exuIdx}")
      val wakeUpIn = iqWakeUpBundle(wakeUp.bits.exuIdx)
      wakeUp.valid := wakeUpIn.valid
      connectSamePort(wakeUp.bits, wakeUpIn.bits)
      backendParams.connectWakeup(exuIdx)
      if (backendParams.isCopyPdest(exuIdx)) {
        println(s"[Region_${params.schdType}] exuIdx ${exuIdx} use pdestCopy ${backendParams.getCopyPdestIndex(exuIdx)}")
        wakeUp.bits.pdest := wakeUpIn.bits.pdestCopy.get(backendParams.getCopyPdestIndex(exuIdx))
        if (wakeUpIn.bits.rfWenCopy.nonEmpty) wakeUp.bits.rfWen := wakeUpIn.bits.rfWenCopy.get(backendParams.getCopyPdestIndex(exuIdx))
        if (wakeUpIn.bits.fpWenCopy.nonEmpty) wakeUp.bits.fpWen := wakeUpIn.bits.fpWenCopy.get(backendParams.getCopyPdestIndex(exuIdx))
        if (wakeUpIn.bits.vecWenCopy.nonEmpty) wakeUp.bits.vecWen := wakeUpIn.bits.vecWenCopy.get(backendParams.getCopyPdestIndex(exuIdx))
        if (wakeUpIn.bits.v0WenCopy.nonEmpty) wakeUp.bits.v0Wen := wakeUpIn.bits.v0WenCopy.get(backendParams.getCopyPdestIndex(exuIdx))
        if (wakeUpIn.bits.vlWenCopy.nonEmpty) wakeUp.bits.vlWen := wakeUpIn.bits.vlWenCopy.get(backendParams.getCopyPdestIndex(exuIdx))
        if (wakeUpIn.bits.loadDependencyCopy.nonEmpty) wakeUp.bits.loadDependency := wakeUpIn.bits.loadDependencyCopy.get(backendParams.getCopyPdestIndex(exuIdx))
      }
      if (iq.param.numIntSrc == 0) wakeUp.bits.rfWen := false.B
      if (iq.param.numFpSrc == 0) wakeUp.bits.fpWen := false.B
      if (iq.param.numVfSrc == 0) wakeUp.bits.vecWen := false.B
      if (iq.param.numV0Src == 0) wakeUp.bits.v0Wen := false.B
      if (iq.param.numVlSrc == 0) wakeUp.bits.vlWen := false.B
    }
    iq.io.wakeupFromIQDelayed.foreach { wakeUp =>
      val wakeUpIn = iqWakeUpBundleDelayed(wakeUp.bits.exuIdx)
      wakeUp.valid := wakeUpIn.valid
      connectSamePort(wakeUp.bits, wakeUpIn.bits)
      if (iq.param.numIntSrc == 0) wakeUp.bits.rfWen := false.B
      if (iq.param.numFpSrc == 0) wakeUp.bits.fpWen := false.B
      if (iq.param.numVfSrc == 0) wakeUp.bits.vecWen := false.B
      if (iq.param.numV0Src == 0) wakeUp.bits.v0Wen := false.B
      if (iq.param.numVlSrc == 0) wakeUp.bits.vlWen := false.B
    }
    if (iq.param.needLoadDependency)
      iq.io.ldCancel := io.ldCancel
    else
      iq.io.ldCancel := 0.U.asTypeOf(io.ldCancel)
  }
  issueQueues.filter(x => x.param.StdCnt == 0 && x.param.VStdCnt == 0).zip(io.fromDispatch).map{ case (sinks, sources) => {
    sinks.io.enq.zip(sources).map{ case (sink, source) => {
      sink.valid := source.valid
      // TODO add option connect method
      connectSamePort(sink.bits, source.bits)
      sinks.io.vlFromIntIsZero := false.B
      sinks.io.vlFromIntIsVlmax := false.B
      source.ready := sink.ready
    }}
  }}
  issueQueues.filterNot(_.param.StdCnt == 0).map { case stdiq => {
    stdiq.io.vlFromIntIsZero := false.B
    stdiq.io.vlFromIntIsVlmax := false.B
    }
  }
  issueQueues.filter(_.param.needUncertainWakeupFromExu).map(_.io.wakeupFromExu.get).flatten.zip(exuBlock.io.uncertainWakeupOut.get).map { case (iq, exuWakeUpIn) =>
    iq <> exuWakeUpIn
  }
  val iqWakeUpOutMap: Map[Int, ValidIO[IssueQueueIQWakeUpBundle]] =
    issueQueues.flatMap(_.io.wakeupToIQ)
      .map(x => (x.bits.exuIdx, x))
      .toMap
  io.wakeUpToDispatch.foreach { wakeUp =>
    wakeUp := iqWakeUpOutMap(wakeUp.bits.exuIdx)
  }


  // Response
  val fromDataPathResp = if (params.isIntSchd) dataPath.io.toIntIQ
                         else if (params.isFpSchd) dataPath.io.toFpIQ
                         else dataPath.io.toVfIQ
  // for fix timing, 1 iq use 1 flushCopyReg, oldestRedirect use 1 flushCopyReg, the other modules use 1 flushCopyReg
  val flushCopyRegVec = VecInit(Seq.tabulate(issueQueues.size + 2)(x => RegNextWithEnable(io.flush)))
  issueQueues.zipWithIndex.foreach { case (iq, i) =>
    iq.io.flush := flushCopyRegVec(i)
    iq.io.og0Cancel := og0Cancel
    iq.io.og1Cancel := og1Cancel
    iq.io.og0Resp.zipWithIndex.foreach { case (og0Resp, j) =>
      og0Resp := fromDataPathResp(i)(j).og0resp
    }
    iq.io.og1Resp.zipWithIndex.foreach { case (og1Resp, j) =>
      og1Resp := fromDataPathResp(i)(j).og1resp
    }
    iq.io.replaceRCIdx.foreach(x => x := 0.U.asTypeOf(x))
    iq.io.wakeupFromWB.foreach(x => x := 0.U.asTypeOf(x))
    iq.io.wakeupFromWBDelayed.foreach(x => x := 0.U.asTypeOf(x))
  }
  // 1 iq has 1 ldu, 1sta, 1vstu
  val ldAddrIQs = issueQueues.filter(iq => iq.param.LduCnt > 0)
  ldAddrIQs.zipWithIndex.foreach { case(imp, i) =>
    imp.io.memIO.get.loadWakeUp.head := io.wakeupFromLDU.get(i)
  }
  val stAddrIQs = issueQueues.filter(iq => iq.param.StaCnt > 0)
  stAddrIQs.zipWithIndex.foreach { case(imp, i) =>
    val feedBack = io.staFeedback.get(i).feedbackSlow
    imp.io.s2Resp.get.head.failed := feedBack.valid && !feedBack.bits.hit
    imp.io.s2Resp.get.head.finalSuccess := feedBack.valid && feedBack.bits.hit
    imp.io.s2Resp.get.head.fuType := 0.U
    imp.io.s2Resp.get.head.lqIdx.foreach(_ := feedBack.bits.lqIdx)
    imp.io.s2Resp.get.head.isFmac := false.B
  }
  val stDataIQs = issueQueues.filter(iq => iq.param.StdCnt > 0)
  if (params.isIntSchd) {
    val lrqWakeupFromIQ = (stAddrIQs ++ stDataIQs).flatMap(_.io.wakeupToLRQ.get)
    val lrqWakeupCancelFromIQ = (stAddrIQs ++ stDataIQs).flatMap(_.io.wakeupToLRQCancel.get)
    io.wakeupToLRQ.get.flatten.zip(lrqWakeupFromIQ).foreach { case (sink, source) => sink := source }
    io.wakeupToLRQCancel.get.flatten.zip(lrqWakeupCancelFromIQ).foreach { case (sink, source) => sink := source }
  }

  val stdIQs = issueQueues.filter(iq => iq.param.StdCnt > 0)
  stdIQs.zipWithIndex.foreach { case(imp, i) =>
    val feedBack = io.stdFeedback.get(i).feedbackSlow
    imp.io.s1Resp.get.head.failed := feedBack.valid && !feedBack.bits.hit
    imp.io.s1Resp.get.head.finalSuccess := feedBack.valid && feedBack.bits.hit
    imp.io.s1Resp.get.head.fuType := 0.U
    imp.io.s1Resp.get.head.isFmac := false.B
    imp.io.s1Resp.get.head.lqIdx.foreach(_ := feedBack.bits.lqIdx)
  }

  // other wakeup, int vec need WB wakeup
  def connectWakeupWB(sink: ValidIO[IssueQueueWBWakeUpBundle], source: RfWritePortBundle): Unit = {
    sink.valid := source.wen
    sink.bits.rfWen := source.rfWen
    sink.bits.fpWen := source.fpWen
    sink.bits.vecWen := source.vecWen
    sink.bits.v0Wen := source.v0Wen
    sink.bits.vlWen := source.vlWen
    sink.bits.pdest := source.pdest
    sink.bits.pdestV0 := source.pdest
    sink.bits.pdestVl := source.pdest
  }

  if (params.isIntSchd) {
    // exu can write to only one register file port
    val idxes = backendParams.vecSchdParams.get.exuBlockParams.filter(_.writeIntRf).map(_.wbPortConfigs.filter(_.isInstanceOf[IntWB]).head.port)
    println(s"[Region] vec write int port = ${idxes}")
    val wakeupFromWB = MixedVecInit(idxes.map(x => io.fromIntWb(x)))
    val wakeupFromWBDelayed = RegNext(wakeupFromWB)
    issueQueues.map { case iq =>
      val vecExuIndices = params.backendParam.allExuParams.filter(x => x.isVfExeUnit || x.isMemExeUnit && x.needVecWen).map(_.exuIdx)
      println(s"[Region_int] vecExuIndices = ${vecExuIndices}")
      val vecWBIndices = iq.io.wakeupFromWB.zipWithIndex.filter(x => x._1.bits.exuIndices.intersect(vecExuIndices).nonEmpty).map(_._2)
      println(s"[Region_int] vecWBIndices = ${vecWBIndices}")
      vecWBIndices.zip(wakeupFromWB).zip(wakeupFromWBDelayed).map { case ((i, source1), source2) =>
        connectWakeupWB(iq.io.wakeupFromWB(i), source1)
        connectWakeupWB(iq.io.wakeupFromWBDelayed(i), source2)
      }
      iq.io.wakeupFromF2I.foreach(_ := io.wakeupFromF2I.get)
      iq.io.busyTableF2I.foreach(_ := io.cross.busyTableF2I.get)
      iq.io.busyTableI2F.foreach(x => io.cross.busyTableI2F.get := x)
      println(s"[Region_int] wakeupFromWB.size = ${wakeupFromWB.size}")
      println(s"[Region_int] iq.io.wakeupFromWB.size = ${iq.io.wakeupFromWB.size}")
      println(s"[Region_int] ${iq.param.getIQName}: iq.param.needWakeupFromIntWBPort = ${iq.param.needWakeupFromIntWBPort.map(x => (x._1, x._2.map(_.name)))}")
    }
  }
  else if (params.isFpSchd) {
    val idxes = backendParams.vecSchdParams.get.exuBlockParams.filter(_.writeFpRf).map(_.wbPortConfigs.filter(_.isInstanceOf[FpWB]).head.port)
    println(s"[Region] vec write fp port = ${idxes}")
    val wakeupFromWB = MixedVecInit(idxes.map(x => io.fromFpWb(x)))
    val wakeupFromWBDelayed = RegNext(wakeupFromWB)
    issueQueues.map { case iq =>
      val vecExuIndices = params.backendParam.allExuParams.filter(x => x.isVfExeUnit || x.isMemExeUnit && x.needVecWen).map(_.exuIdx)
      println(s"[Region_fp] vecExuIndices = ${vecExuIndices}")
      val vecWBIndices = iq.io.wakeupFromWB.zipWithIndex.filter(x => x._1.bits.exuIndices.intersect(vecExuIndices).nonEmpty).map(_._2)
      println(s"[Region_fp] vecWBIndices = ${vecWBIndices}")
      vecWBIndices.zip(wakeupFromWB).zip(wakeupFromWBDelayed).map { case ((i, source1), source2) =>
        connectWakeupWB(iq.io.wakeupFromWB(i), source1)
        connectWakeupWB(iq.io.wakeupFromWBDelayed(i), source2)
      }
      iq.io.wakeupFromI2F.foreach(_ := io.wakeupFromI2F.get)
    }
  }
  else if (params.isVecSchd) {
    val wakeupFromWB = io.fromVfWb ++ io.fromV0Wb ++ io.fromVlWb
    val wakeupFromWBDelayedVf = RegNext(io.fromVfWb)
    val wakeupFromWBDelayedV0 = RegNext(io.fromV0Wb)
    val wakeupFromWBDelayedVl = RegNext(io.fromVlWb)
    issueQueues.map { case iq =>
      println(s"[Region_vec] wakeupFromWB.size = ${wakeupFromWB.size}")
      println(s"[Region_vec] iq.io.wakeupFromWB.size = ${iq.io.wakeupFromWB.size}")
      println(s"[Region_vec] ${iq.param.getIQName}: iq.param.needWakeupFromVfWBPort = ${iq.param.needWakeupFromVfWBPort.map(x => (x._1, x._2.map(_.name)))}")
      iq.io.wakeupFromWB.zip(wakeupFromWB).map(x => connectWakeupWB(x._1, x._2))
      iq.io.wakeupFromWBDelayed.zip(wakeupFromWBDelayedVf ++ wakeupFromWBDelayedV0 ++ wakeupFromWBDelayedVl).map(x => connectWakeupWB(x._1, x._2))
    }
  }
  // std dispatch
  val staEnqs = stAddrIQs.map(_.io.enq).flatten
  val stdEnqs = stDataIQs.map(_.io.enq).flatten.take(staEnqs.size)
  val vstdEnqs: Option[IndexedSeq[DecoupledIO[RegionInUop]]] = io.toVecRegionVStd.map(_.flatten)

  val noStdExuParams = params.issueBlockParams.map(x => Seq.fill(x.numEnq)(x.exuBlockParams)).flatten.filter { x => x.map(!_.hasStdFu).reduce(_ && _) }
  val staIdx = io.fromDispatch.zipWithIndex.filter(x => x._1.head.bits.params.isStAddrIQ).map(_._2)
  val staReady = stAddrIQs.map(_.io.enq.head.ready)
  val stdReady = stDataIQs.map(_.io.enq.head.ready)
  val vstdReady = io.toVecRegionVStd.map(_.map(_.head.ready))
  staIdx.zipWithIndex.map { case (sta, i) =>
    io.fromDispatch(sta).map(_.ready := staReady(i) && stdReady(i) && vstdReady.get(i))
  }
  val staFromDispatch = staIdx.map(x => io.fromDispatch(x)).flatten
  staEnqs.zip(staFromDispatch).map { case (sink, source) =>
    sink.valid := source.valid && !source.bits.isDropAmocasSta
  }
  (stdEnqs).zip(staFromDispatch).zipWithIndex.foreach { case ((stdIQEnq, staIQEnq), i) =>
    stdIQEnq.valid := staIQEnq.valid && Mux1H(Seq(
      FuType.isStore(staIQEnq.bits.fuType) -> LSUOpType.isScalaOp(staIQEnq.bits.fuOpType),
      FuType.isAMO(staIQEnq.bits.fuType) -> true.B,
    ))
    connectSamePort(stdIQEnq.bits, staIQEnq.bits)
    // Store data reuses store addr src(1) in dispatch2iq
    // [dispatch2iq] --src*------src*(0)--> [staIQ|hyaIQ]
    //                       \
    //                        ---src*(1)--> [stdIQ]
    // Since the src(1) of sta is easier to get, stdIQEnq.bits.src*(0) is assigned to staIQEnq.bits.src*(1)
    // instead of dispatch2Iq.io.out(x).bits.src*(1)
    val stdIdx = 1
    stdIQEnq.bits.srcState(0) := staIQEnq.bits.srcState(stdIdx)
    stdIQEnq.bits.srcLoadDependency(0) := staIQEnq.bits.srcLoadDependency(stdIdx)
    stdIQEnq.bits.srcType(0) := staIQEnq.bits.srcType(stdIdx)
    stdIQEnq.bits.psrc(0) := staIQEnq.bits.psrc(stdIdx)
    stdIQEnq.bits.sqIdx.get := staIQEnq.bits.sqIdx.get
    stdIQEnq.bits.useRegCache(0) := staIQEnq.bits.useRegCache(stdIdx)
    stdIQEnq.bits.regCacheIdx(0) := staIQEnq.bits.regCacheIdx(stdIdx)
  }
  vstdEnqs.foreach(_ zip staFromDispatch foreach { case (vstdEnq, staEnq) =>
    vstdEnq.valid := staEnq.valid && Mux1H(Seq(
      FuType.isStore(staEnq.bits.fuType) -> LSUOpType.isVecMemContinousOp(staEnq.bits.fuOpType),
      FuType.isAMO(staEnq.bits.fuType) -> false.B,
    ))

    vstdEnq.bits.isRVC.foreach(_ := staEnq.bits.isRVC.get)
    vstdEnq.bits.fuType := staEnq.bits.fuType
    vstdEnq.bits.fuOpType := staEnq.bits.fuOpType
    vstdEnq.bits.latency := staEnq.bits.latency
    vstdEnq.bits.robIdx := staEnq.bits.robIdx
    vstdEnq.bits.chanelIdx := staEnq.bits.chanelIdx
    vstdEnq.bits.tracertlInfo.foreach(_ := staEnq.bits.tracertlInfo.get)
    vstdEnq.bits.uopIdx.foreach(_ := staEnq.bits.uopIdx.get)
    vstdEnq.bits.lastUop.foreach(_ := staEnq.bits.lastUop.get)
    vstdEnq.bits.sqIdx.get := staEnq.bits.sqIdx.get

    vstdEnq.bits.debug.foreach(_ := staEnq.bits.debug.get)
    val vstdSrcIdx = 2 // vector store data is vs3
    vstdEnq.bits.srcState(0) := staEnq.bits.srcState(vstdSrcIdx)
    vstdEnq.bits.srcLoadDependency(0) := staEnq.bits.srcLoadDependency(vstdSrcIdx)
    vstdEnq.bits.srcType(0) := staEnq.bits.srcType(vstdSrcIdx)
    vstdEnq.bits.psrc(0) := staEnq.bits.psrc(vstdSrcIdx)

    vstdEnq.bits.vtype.foreach(_ := staEnq.bits.vtype.get)
    vstdEnq.bits.pdest := 0.U
    vstdEnq.bits.useRegCache := 0.U.asTypeOf(vstdEnq.bits.useRegCache)
    vstdEnq.bits.regCacheIdx := 0.U.asTypeOf(vstdEnq.bits.regCacheIdx)
    vstdEnq.bits.isDropAmocasSta := false.B
  })

  // Connect each replace RCIdx to IQ
  if (params.needWriteRegCache) {
    val iqReplaceRCIdxVec = issueQueues.filter(_.param.needWriteRegCache).flatMap { iq =>
      iq.param.allExuParams.zip(iq.io.replaceRCIdx.get).filter(_._1.needWriteRegCache).map(_._2)
    }
    iqReplaceRCIdxVec.zip(dataPath.io.toWakeupQueueRCIdx).foreach { case (iq, in) =>
      iq := in
    }

    if (backendParams.basicDebugEn && params.isIntSchd) {
      val delayedWakeupQueueRcIdx = issueQueues.flatMap(_.io.wakeupToIQ).map { case x =>
        val delayed = Wire(new DiffRCIdx)
        delayed.wen   := RegNextN(x.bits.rfWen, 3)
        delayed.rcIdx := RegNextN(x.bits.rcDest.get, 3)
        delayed
      }.toSeq
      dataPath.io.diffRcIdx.get.zipWithIndex.foreach { case (x, i) =>
        x.wen   := delayedWakeupQueueRcIdx(i).wen
        x.rcIdx := delayedWakeupQueueRcIdx(i).rcIdx
      }
    }
    println(s"[Region] numWriteRegCache: ${params.numWriteRegCache}")
    println(s"[Region] iqReplaceRCIdxVec: ${iqReplaceRCIdxVec.size}")
  }
  dataPath.io.hartId := io.hartId
  dataPath.io.og0CancelForStdFromFltRegion := io.og0CancelForStdFromFltRegion.get
  dataPath.io.flush := flushCopyRegVec.last
  dataPath.io.fromIntIQ.flatten.map(x => {
    x.valid := false.B
    x.bits := 0.U.asTypeOf(x.bits)
  })
  dataPath.io.fromFpIQ.flatten.map(x => {
    x.valid := false.B
    x.bits := 0.U.asTypeOf(x.bits)
  })
  dataPath.io.fromVfIQ.flatten.map(x => {
    x.valid := false.B
    x.bits := 0.U.asTypeOf(x.bits)
  })

  io.fromIntIQDeqOg1Payload.foreach(pl => dataPath.io.fromIntIQDeqOg1Payload := pl)
  io.fromFpIQDeqOg1Payload.foreach(pl => dataPath.io.fromFpIQDeqOg1Payload := pl)
  io.fromVecIQDeqOg1Payload.foreach(pl => dataPath.io.fromVecIQDeqOg1Payload := pl)

  val dataPathToExus = (dataPath.io.toIntExu ++ dataPath.io.toFpExu ++ dataPath.io.toVecExu).flatten
  dataPathToExus.map(x => {
    x.ready := false.B
  })
  dataPath.io.ldCancel := 0.U.asTypeOf(dataPath.io.ldCancel)
  dataPath.io.wbConfictRead := 0.U.asTypeOf(dataPath.io.wbConfictRead)
  dataPath.io.fromBypassNetwork := 0.U.asTypeOf(dataPath.io.fromBypassNetwork)
  dataPath.io.fromPcTargetMem.toDataPathTargetPC := 0.U.asTypeOf(dataPath.io.fromPcTargetMem.toDataPathTargetPC)
  dataPath.io.fromPcTargetMem.toDataPathPC := 0.U.asTypeOf(dataPath.io.fromPcTargetMem.toDataPathPC)

  bypassNetwork.io.fromDataPath.int.foreach(x => x.foreach{ xx =>
      xx.valid := false.B
      xx.bits := 0.U.asTypeOf(xx.bits)
  })
  bypassNetwork.io.fromDataPath.fp.foreach(x => x.foreach { xx =>
    xx.valid := false.B
    xx.bits := 0.U.asTypeOf(xx.bits)
  })
  bypassNetwork.io.fromDataPath.vf.foreach(x => x.foreach { xx =>
    xx.valid := false.B
    xx.bits := 0.U.asTypeOf(xx.bits)
  })
  bypassNetwork.io.fromDataPath.rcData := 0.U.asTypeOf(bypassNetwork.io.fromDataPath.rcData)
  bypassNetwork.io.fromExus := 0.U.asTypeOf(bypassNetwork.io.fromExus)
  val bypassNetworkToExus = (bypassNetwork.io.toExus.int ++ bypassNetwork.io.toExus.fp ++ bypassNetwork.io.toExus.vf).flatten
  bypassNetworkToExus.map(_.ready := false.B)

  wbDataPath.io.flush := flushCopyRegVec.last
  wbDataPath.io.fromTop.hartId := io.hartId
  wbDataPath.io.fromIntExu.flatten.map { case x =>
    x.valid := false.B
    x.bits := 0.U.asTypeOf(x.bits)
  }
  if (!params.isFpSchd){
    wbDataPath.io.fromFpExu.flatten.map { case x =>
      x.valid := false.B
      x.bits := 0.U.asTypeOf(x.bits)
    }
  }
  wbDataPath.io.fromVfExu.flatten.map { case x =>
    x.valid := false.B
    x.bits := 0.U.asTypeOf(x.bits)
  }
  wbDataPath.io.fromCSR.vstart := 0.U
  io.toIntPreg := 0.U.asTypeOf(io.toIntPreg)
  io.toFpPreg  := 0.U.asTypeOf(io.toFpPreg )
  io.toVfPreg  := 0.U.asTypeOf(io.toVfPreg )
  io.toV0Preg  := 0.U.asTypeOf(io.toV0Preg )
  io.toVlPreg  := 0.U.asTypeOf(io.toVlPreg )
  io.vlWriteBackInfoOut := 0.U.asTypeOf(io.vlWriteBackInfoOut)

  exuBlock.io.frm.foreach(_ := io.frm)
  exuBlock.io.vxrm.foreach(_ := io.vxrm)
  exuBlock.io.flush := flushCopyRegVec.last

  val wbFuBusyTableWrite = Wire(MixedVec(params.issueBlockParams.map(x => x.genWbFuBusyTableWriteBundle)))
  issueQueues.zipWithIndex.foreach { case (iq, i) =>
    wbFuBusyTableWrite(i) := iq.io.wbBusyTableWrite
  }
  io.wbFuBusyTableWriteOut := wbFuBusyTableWrite
  val criticalErrors = exuBlock.getCriticalErrors
  generateCriticalErrors()
  if (params.isIntSchd) {
    io.toFrontendBJUResolve.get := exuBlock.io.toFrontendBJUResolve.get
    issueQueues.zipWithIndex.foreach { case (iq, i) =>
      iq.io.wbBusyTableRead := wbFuBusyTable.io.out.intRespRead(i)
    }
    io.vlWriteBackInfoOut.vlFromIntIsZero := exuBlock.io.vlIsZero.get
    io.vlWriteBackInfoOut.vlFromIntIsVlmax := exuBlock.io.vlIsVlmax.get
    io.cross.I2FWakeupOut.get := exuBlock.io.cross.I2FWakeupOut.get
    io.cross.I2FDataOut.get   := exuBlock.io.cross.I2FDataOut.get
    exuBlock.io.cross.F2IDataIn.get := io.cross.F2IDataIn.get
    exuBlock.io.cross.busyTableF2I.get := io.cross.busyTableF2I.get
    exuBlock.io.csrio.get <> io.csrio.get
    exuBlock.io.csrin.get := io.csrin.get
    println(s"[Region_int] wbDataPath.io.fromIntExu.size = ${wbDataPath.io.fromIntExu.size}")
    println(s"[Region_int] exuBlock.io.out.size = ${exuBlock.io.out.size}")
    println(s"[Region_int] io.memIntWriteback.size = ${io.memIntWriteback.get.flatten.size}")
    wbDataPath.io.fromIntExu.flatten.zip((exuBlock.io.out ++ io.memIntWriteback.get).flatten).map{ case (sink, source) =>
      sink <> source
    }
    wbDataPath.io.fromFpExu.flatten.zip((io.fromFpExu.get).flatten).map { case (sink, source) =>
      sink.valid := source.valid
      sink.bits := source.bits
    }
    wbDataPath.io.fromVfExu.flatten.zip((io.fromVecExu.get).flatten).map { case (sink, source) =>
      sink.valid := source.valid
      sink.bits := source.bits
    }
    io.vtype.get := exuBlock.io.vtype.get
    io.toIntPreg := wbDataPath.io.toIntPreg
    io.fenceio.get <> exuBlock.io.fenceio.get
    io.csrToDecode.get <> exuBlock.io.csrToDecode.get

    dataPath.io.ldCancel := io.ldCancel
    dataPath.io.fromIntIQ.zip(issueQueues).zip(io.intIQOut.get).map{ case ((sink, source), iqOut) =>
      sink.zipWithIndex.map{ case (s, i) =>
        s.valid := source.io.deqDelay(i).valid
        iqOut(i).valid := source.io.deqDelay(i).valid
        s.bits := source.io.deqDelay(i).bits
        iqOut(i).bits := source.io.deqDelay(i).bits
        source.io.deqDelay(i).ready := s.ready && iqOut(i).ready
      }
    }
    dataPath.io.fromIntIQDeqOg1Payload.zip(issueQueues).zip(io.intIQDeqOg1PayloadOut.get).map { case ((sink, source), plOut) =>
      sink.zipWithIndex.map { case (s, i) =>
        s := source.io.deqOg1Payload(i)
        plOut(i) := source.io.deqOg1Payload(i)
      }
    }
    // for write int regfile and resp
    dataPath.io.fromFpIQ.zip(io.fromFpIQ.get).map { case (sink, source) =>
      sink <> source
    }

    dataPath.io.fromIntWb.get := wbDataPath.io.toIntPreg
    dataPath.io.fromVlWb.get := wbDataPath.io.toVlPreg
    dataPath.io.fromV0Wb.get := wbDataPath.io.toV0Preg
    dataPath.io.fromPcTargetMem <> io.fromPcTargetMem.get
    dataPath.io.fromBypassNetwork := bypassNetwork.io.toDataPath

    bypassNetwork.io.fromDataPath.int <> dataPath.io.toIntExu
    bypassNetwork.io.fromDataPath.rcData := dataPath.io.toBypassNetworkRCData
    bypassNetwork.io.fromExus.connectExuOutput(_.int)(MixedVecInit(exuBlock.io.out ++ io.memIntWriteback.get))
    bypassNetwork.io.fromExus.connectExuOutput(_.fp)(io.fromFpExuBlockOut.get)
    // no use
    io.fromFpExuBlockOut.get.flatten.map(_.ready := true.B)
    for (i <- 0 until exuBlock.io.in.length) {
      for (j <- 0 until exuBlock.io.in(i).length) {
        val shouldLdCancel = LoadShouldCancel(bypassNetwork.io.toExus.int(i)(j).bits.ctrl.loadDependency, io.ldCancel)
        val rightOut = Wire(chiselTypeOf(exuBlock.io.in(i)(j)))
        // no block for uops to exu, when idiv busy, use og1 resp
        rightOut.ready := true.B
        NewPipelineConnect(
          bypassNetwork.io.toExus.int(i)(j), rightOut, rightOut.fire,
          Mux(
            bypassNetwork.io.toExus.int(i)(j).valid,
            bypassNetwork.io.toExus.int(i)(j).bits.robIdx.needFlush(flushCopyRegVec.last) || shouldLdCancel,
            false.B
          ),
          Option(s"pipeTo${rightOut.bits.params.name}")
        )
        exuBlock.io.in(i)(j).valid := rightOut.valid
        exuBlock.io.in(i)(j).bits := rightOut.bits
        val ldCancelResp = !exuBlock.io.in(i)(j).bits.params.needUncertainWakeup.B || !shouldLdCancel
        bypassNetwork.io.toExus.int(i)(j).ready := exuBlock.io.in(i)(j).ready && ldCancelResp
      }
    }
    val toMem = Wire(io.toMemExu.get.cloneType)
    io.toMemExu.get <> toMem

    // A load which writes the FP register file can wake an FMA src2 four
    // cycles before its normal s3 writeback. Capture the event at the OG1 to
    // memory-pipeline transfer below, rather than inferring it from the
    // integer IQ deq interface (which is an earlier OG0/deqDelay stage).
    val loadM4Candidates: Array[Seq[(Bool, UInt)]] =
      Array.fill[Seq[(Bool, UInt)]](backendParams.getFpRfWriteSize)(Seq.empty)
    val firstMemExu = bypassNetwork.io.toExus.int.indexWhere(x => x.map(xx => xx.bits.params.isMemExeUnit).reduce(_ || _))
    println(s"[Regin_int] firstMemExu = $firstMemExu")

    // Reserve LRQ capacity at OG1 acceptance, before physical allocation at LoadUnit S0.
    val lrqCreditManager = Module(new LrqCreditManager)
    lrqCreditManager.io.update := io.lrqCreditUpdate.get
    lrqCreditManager.io.redirect := flushCopyRegVec.last.valid

    // Redirect recovery must also account for loads still held outside the LRQ.
    val heldLoadCredit = Wire(Vec(LoadPipelineWidth, Bool()))
    val canceledHeldCredit = Wire(Vec(LoadPipelineWidth, Bool()))
    lrqCreditManager.io.heldCount := PopCount(heldLoadCredit)
    lrqCreditManager.io.canceledHeldCount := PopCount(canceledHeldCredit)

    val loadInputs = bypassNetwork.io.toExus.int.flatten.filter(_.bits.params.hasLoadFu)
    for (i <- toMem.indices) {
      for (j <- toMem(i).indices) {
        val toMemExuInput = bypassNetwork.io.toExus.int(firstMemExu + i)(j)
        val shouldLdCancel = LoadShouldCancel(toMemExuInput.bits.ctrl.loadDependency, io.ldCancel)
        toMemExuInput.ready := true.B
        val toMemValidAfterCancel = toMemExuInput.valid && !(toMemExuInput.bits.robIdx.needFlush(flushCopyRegVec.last) || shouldLdCancel)

        val exuParams = toMemExuInput.bits.params
        if (exuParams.hasLoadFu && exuParams.writeFpRf) {
          val fpPort = exuParams.getFpWBPort.get.port
          val fpWen = toMemExuInput.bits.ctrl.fpWen.getOrElse(false.B)
          loadM4Candidates(fpPort) = loadM4Candidates(fpPort) :+
            ((toMemExuInput.fire && toMemValidAfterCancel && fpWen, toMemExuInput.bits.toRF.pdest))
        }

        toMem(i)(j).valid := RegNext(toMemValidAfterCancel)
        toMem(i)(j).bits := RegNext(toMemExuInput.bits)
        if (toMem(i)(j).bits.params.hasLoadFu){
          // Retain the accepted load until S0 consumes it or a redirect cancels it.
          val loadIdx = loadInputs.indexOf(toMemExuInput)
          val toMemValidReg = RegInit(false.B)
          val accepted = toMemExuInput.fire && toMemValidAfterCancel
          val holdBits = RegEnable(toMemExuInput.bits, accepted)
          val holdCancel = toMemValidReg && holdBits.robIdx.needFlush(flushCopyRegVec.last)

          // Prefetches own no credit; a canceled hold transferred to S0 is accounted for downstream.
          heldLoadCredit(loadIdx) := toMemValidReg && !LSUOpType.isPrefetch(holdBits.ctrl.fuOpType)
          canceledHeldCredit(loadIdx) := heldLoadCredit(loadIdx) && holdCancel && !toMem(i)(j).fire

          // Let the ROB head progress even when ordinary credit admission is blocked.
          val holdAvailable = !toMemValidReg || toMem(i)(j).fire
          val isPrefetch = LSUOpType.isPrefetch(toMemExuInput.bits.ctrl.fuOpType)
          val isOldest = toMemExuInput.bits.robIdx.isSameSlot(io.robHeadPtr.get)
          val admitted = isPrefetch || isOldest || lrqCreditManager.io.permit(loadIdx)
          toMemExuInput.ready := holdAvailable && admitted
          lrqCreditManager.io.accepted(loadIdx) := accepted && !isPrefetch

          // Allow same-cycle replacement when S0 consumes the previous load; otherwise retain only uncanceled loads.
          toMemValidReg := accepted || toMemValidReg && !toMem(i)(j).fire && !holdCancel
          toMem(i)(j).valid := toMemValidReg
          toMem(i)(j).bits := holdBits

          XSError(accepted && toMemValidReg && !toMem(i)(j).fire,
            p"LRQ hold overwritten: load=$loadIdx\n")
        }

        val thisIQ = issueQueues.filter(x => x.param.allExuParams.contains(toMem(i)(j).bits.params)).head
        if (thisIQ.io.s0Resp.nonEmpty) {
          thisIQ.io.s0Resp.get(j).failed := toMem(i)(j).valid && !toMem(i)(j).ready
          thisIQ.io.s0Resp.get(j).finalSuccess := toMem(i)(j).fire && !(thisIQ.param.isStAddrIQ || thisIQ.param.isStdIQ).B
          thisIQ.io.s0Resp.get(j).fuType := toMem(i)(j).bits.ctrl.fuType
          thisIQ.io.s0Resp.get(j).lqIdx.foreach(_ := 0.U.asTypeOf(new LqPtr))
          thisIQ.io.s0Resp.get(j).isFmac := false.B
        }
        // for intRegion's loadUnit
        if (thisIQ.io.snResp.nonEmpty) {
          thisIQ.io.snResp.get(j).failed := false.B
          thisIQ.io.snResp.get(j).finalSuccess := toMem(i)(j).fire && !(thisIQ.param.isStAddrIQ || thisIQ.param.isStdIQ).B
          thisIQ.io.snResp.get(j).fuType := toMem(i)(j).bits.ctrl.fuType
          thisIQ.io.snResp.get(j).lqIdx.foreach(_ := toMem(i)(j).bits.lqIdx.get)
          thisIQ.io.snResp.get(j).isFmac := false.B
        }
      }
    }

    // LRQ credit performance counters.
    val lastDataPathFlush = RegNextWithEnable(flushCopyRegVec.last)
    val og0LoadInputs = dataPath.io.fromIntIQ.flatten.filter(_.bits.exuParams.hasLoadFu)
    val loadHolds = toMem.flatten.filter(_.bits.params.hasLoadFu)
    val lrqCreditBlocked = VecInit(loadInputs.zip(og0LoadInputs).zip(loadHolds).map {
      case ((og1Input, og0Input), hold) =>
        // Match DataPath's request valid before ready-dependent OG1 failure filtering.
        val og0Flush = og0Input.bits.robIdx.needFlush(Seq(flushCopyRegVec.last, lastDataPathFlush))
        val og0LdCancel = LoadShouldCancel(og0Input.bits.loadDependency, io.ldCancel)
        val og1RequestValid = RegNext(og0Input.fire && !og0Flush && !og0LdCancel, false.B)

        val og1Canceled = og1Input.bits.robIdx.needFlush(flushCopyRegVec.last) ||
          LoadShouldCancel(og1Input.bits.ctrl.loadDependency, io.ldCancel)
        val holdAvailable = !hold.valid || hold.fire

        // With the hold available, ready can only be blocked by credit admission.
        og1RequestValid && !og1Canceled && holdAvailable && !og1Input.ready
    })

    // Repeated blockage of the same load counts once per blocked cycle.
    XSPerfAccumulate("lrq_credit_blocked_loads", PopCount(lrqCreditBlocked))
    XSPerfAccumulate("lrq_credit_blocked_cycles", lrqCreditBlocked.asUInt.orR)

    io.loadFpWbM4Wakeup.get.zip(loadM4Candidates).foreach { case (wakeup, candidates) =>
      if (candidates.nonEmpty) {
        wakeup.valid := candidates.map(_._1).foldLeft(false.B)(_ || _)
        wakeup.bits := Mux1H(candidates.map { case (valid, pdest) => valid -> pdest })
        assert(PopCount(candidates.map(_._1)) <= 1.U,
          "multiple load M4 wakeups targeting one FP write port")
      } else {
        wakeup.valid := false.B
        wakeup.bits := 0.U
      }
    }
    io.exuOut.flatten.zip((exuBlock.io.out ++ io.memIntWriteback.get).flatten).map { case (sink, source) =>
      sink.valid := source.valid
      sink.bits := source.bits
    }

    if (coreParams.EnableKmhV5ForwardBackend) {
      val intExuIssues = dataPath.io.toIntExu.flatten
      intExuIssues.foreach { exu =>
        XSPerfAccumulate(s"kmhv5_issue_${exu.bits.exuParams.name}", exu.fire)
      }
      val intExuOuts = (exuBlock.io.out ++ io.memIntWriteback.get).flatten
      intExuOuts.foreach { exu =>
        XSPerfAccumulate(s"kmhv5_wb_${exu.bits.params.name}", exu.valid)
      }
      wbDataPath.io.toCtrlBlock.writeback.foreach { wb =>
        XSPerfAccumulate(s"kmhv5_rob_wb_${wb.bits.params.name}", wb.valid)
      }
      (
        intExuIssues.find(_.bits.exuParams.name == "ALU6"),
        intExuIssues.find(_.bits.exuParams.name == "ALU7"),
      ) match {
        case (Some(a6), Some(a7)) =>
          XSPerfAccumulate("alu6_alu7_both_issue", a6.fire && a7.fire)
        case _ =>
      }
      val intExuIns = exuBlock.io.in.flatten
      (
        intExuIns.find(_.bits.params.name == "ALU6"),
        intExuIns.find(_.bits.params.name == "ALU7"),
      ) match {
        case (Some(a6), Some(a7)) =>
          XSPerfAccumulate("alu6_alu7_both_exec", a6.valid && a7.valid)
        case _ =>
      }
      (
        intExuOuts.find(_.bits.params.name == "ALU6"),
        intExuOuts.find(_.bits.params.name == "ALU7"),
      ) match {
        case (Some(a6), Some(a7)) =>
          XSPerfAccumulate("alu6_alu7_both_wb", a6.valid && a7.valid)
        case _ =>
      }
    }
  }
  else if (params.isFpSchd) {
    issueQueues.zipWithIndex.foreach { case (iq, i) =>
      iq.io.wbBusyTableRead := wbFuBusyTable.io.out.fpRespRead(i)
    }
    io.cross.F2IWakeupOut.get := exuBlock.io.cross.F2IWakeupOut.get
    exuBlock.io.cross.I2FDataIn.get := io.cross.I2FDataIn.get
    wbDataPath.io.fromFpExu.flatten.zip(exuBlock.io.out.flatten).map{ case (sink, source) =>
      sink.valid := source.valid
      sink.bits := source.bits
      source.ready := sink.ready
    }
    wbDataPath.io.fromIntExu.flatten.zip((io.fromIntExu.get).flatten).map { case (sink, source) =>
      sink.valid := source.valid
      sink.bits := source.bits
    }
    wbDataPath.io.fromVfExu.flatten.zip((io.fromVecExu.get).flatten).map { case (sink, source) =>
      sink.valid := source.valid
      sink.bits := source.bits
    }
    dataPath.io.ldCancel := io.ldCancel
    // for read fp regfile
    dataPath.io.fromIntIQ.zip(io.fromIntIQ.get).map { case (sink, source) =>
      sink <> source
    }
    dataPath.io.fromFpIQ.zip(issueQueues).zip(io.fpIQOut.get).map { case ((sink, source), iqOut) =>
      sink.zipWithIndex.map { case (s, i) =>
        s.valid := source.io.deqDelay(i).valid
        iqOut(i).valid := source.io.deqDelay(i).valid
        s.bits := source.io.deqDelay(i).bits
        iqOut(i).bits := source.io.deqDelay(i).bits
        source.io.deqDelay(i).ready := s.ready && iqOut(i).ready
      }
    }
    dataPath.io.fromFpIQDeqOg1Payload.zip(issueQueues).zip(io.fpIQDeqOg1PayloadOut.get).map { case ((sink, source), plOut) =>
      sink.zipWithIndex.map { case (s, i) =>
        s := source.io.deqOg1Payload(i)
        plOut(i) := source.io.deqOg1Payload(i)
      }
    }

    dataPath.io.fromFpWb.get := wbDataPath.io.toFpPreg
    dataPath.io.fromBypassNetwork <> bypassNetwork.io.toDataPath
    io.toFpPreg := wbDataPath.io.toFpPreg
    bypassNetwork.io.fromDataPath.fp <> dataPath.io.toFpExu

    val intLoadWB = bypassNetwork.io.fromExus.int.flatten.filter(_.bits.params.hasLoadExu)
    intLoadWB.zip(io.memFpWriteback.get.flatten).foreach { case (sink, source) =>
      sink.valid := source.valid
      sink.bits.intWen := false.B
      sink.bits.pdest := source.bits.pdest
      sink.bits.data := source.bits.toFpRf.get.bits
    }
    bypassNetwork.io.fromExus.connectExuOutput(_.fp)(exuBlock.io.out)
    for (i <- 0 until exuBlock.io.in.length) {
      for (j <- 0 until exuBlock.io.in(i).length) {
        val shouldLdCancel = LoadShouldCancel(bypassNetwork.io.toExus.fp(i)(j).bits.ctrl.loadDependency, io.ldCancel)
        val rightOut = Wire(chiselTypeOf(exuBlock.io.in(i)(j)))
        rightOut.ready := true.B
        NewPipelineConnect(
          bypassNetwork.io.toExus.fp(i)(j), rightOut, rightOut.fire,
          Mux(
            bypassNetwork.io.toExus.fp(i)(j).valid,
            bypassNetwork.io.toExus.fp(i)(j).bits.robIdx.needFlush(flushCopyRegVec.last) || shouldLdCancel,
            false.B
          ),
          Option(s"pipeTo${rightOut.bits.params.name}")
        )
        exuBlock.io.in(i)(j).valid := rightOut.valid
        exuBlock.io.in(i)(j).bits := rightOut.bits
        val ldCancelResp = !exuBlock.io.in(i)(j).bits.params.needUncertainWakeup.B || !shouldLdCancel
        bypassNetwork.io.toExus.fp(i)(j).ready := exuBlock.io.in(i)(j).ready && ldCancelResp
      }
    }
    io.exuOut.flatten.zip((exuBlock.io.out).flatten).map { case (sink, source) =>
      sink.valid := source.valid
      sink.bits := source.bits
    }
    io.fpExuBlockOut.get.flatten.zip(exuBlock.io.out.flatten).map{ case(sink, source) =>
      sink.valid := source.valid
      sink.bits := source.bits
    }
  }
  else if (params.isVecSchd) {
    val vstdIQEnqs: Seq[DecoupledIO[RegionInUop]] = issueQueues.filter(_.param.VStdCnt > 0).flatMap(_.io.enq)
    val dispatchVStdIQEnqs = io.fromIntRegionVStd.get
    vstdIQEnqs zip dispatchVStdIQEnqs.flatten foreach { case (vstdIQEnq, dispatchVStdIQEnq) =>
      vstdIQEnq.valid := dispatchVStdIQEnq.valid
      vstdIQEnq.bits := dispatchVStdIQEnq.bits
      dispatchVStdIQEnq.ready := vstdIQEnq.ready
    }

    issueQueues.zipWithIndex.foreach { case (iq, i) =>
      iq.io.wbBusyTableRead := wbFuBusyTable.io.out.vfRespRead(i)
      iq.io.vlFromIntIsZero := io.vlWriteBackInfoIn.vlFromIntIsZero
      iq.io.vlFromIntIsVlmax := io.vlWriteBackInfoIn.vlFromIntIsVlmax
    }
    val og2Resp = issueQueues.map(_.io.og2Resp.get).flatten
    og2Resp.zip(og2ForVector.get.io.toVfIQOg2Resp.flatten).map{ case (sink, source) =>
      sink := source
    }

    require(wbDataPath.io.fromVfExu.flatten.size == (exuBlock.io.out.flatten ++ io.memVecStdWriteback.get.flatten).size)

    wbDataPath.io.fromVfExu.flatten
      .zip(exuBlock.io.out.flatten ++ io.memVecStdWriteback.get.flatten)
      .foreach {
        case (sink, source) =>
          val sinkName = sink.bits.params.name
          val sourceName = source.bits.params.name
          require(sinkName == sourceName, s"sink name ${sinkName} != source name ${sourceName}")

          sink.valid := source.valid
          sink.bits := source.bits
          source.ready := sink.ready
    }

    io.memVecWriteback.get.flatten.foreach(_.ready := true.B)
    io.memVecStdWriteback.get.flatten.foreach(_.ready := true.B)

    val fromIntExu: Seq[ValidIO[NewExuOutput]] = io.fromIntExu.get.flatten.map {
      intExuOutput =>
        io.memVecWriteback.get.flatten.find(_.bits.params.name == intExuOutput.bits.params.name) match {
          case Some(value) => makeValid(value.valid, value.bits)
          case None => intExuOutput
        }
    }

    wbDataPath.io.fromIntExu.flatten.zip(fromIntExu).foreach {
      case (sink, source) =>
        require(sink.bits.params.name == source.bits.params.name)
        sink.valid := source.valid
        sink.bits := source.bits
    }
    wbDataPath.io.fromFpExu.flatten.zip((io.fromFpExu.get).flatten).map { case (sink, source) =>
      sink.valid := source.valid
      sink.bits := source.bits
    }
    wbDataPath.io.fromCSR.vstart := io.vstart.get
    io.toVfPreg := wbDataPath.io.toVfPreg
    io.toV0Preg := wbDataPath.io.toV0Preg
    io.toVlPreg := wbDataPath.io.toVlPreg
    io.toVecExcpMod.foreach(_ := dataPath.io.toVecExcpMod.get)
    // for read int/fp regfile
    dataPath.io.fromIntIQ.zip(io.fromIntIQ.get).map { case (sink, source) =>
      sink <> source
    }
    dataPath.io.fromFpIQ.zip(io.fromFpIQ.get).map { case (sink, source) =>
      sink <> source
    }
    dataPath.io.fromVfIQ.zip(issueQueues).map { case (sink, source) =>
      sink <> source.io.deqDelay
    }
    dataPath.io.fromVecIQDeqOg1Payload.zip(issueQueues).zip(io.vecIQDeqOg1PayloadOut.get).map { case ((sink, source), plOut) =>
      sink.zipWithIndex.map { case (s, i) =>
        s := source.io.deqOg1Payload(i)
        plOut(i) := source.io.deqOg1Payload(i)
      }
    }
    dataPath.io.fromVfWb.get := wbDataPath.io.toVfPreg
    dataPath.io.fromV0Wb.get := wbDataPath.io.toV0Preg
    dataPath.io.fromVlWb.get := wbDataPath.io.toVlPreg
    dataPath.io.fromBypassNetwork <> bypassNetwork.io.toDataPath
    dataPath.io.diffVlRat.foreach(_ := io.diffVlRat.get)

    dataPath.io.fromVecExcpMod.foreach(_ := io.fromVecExcpMod.get)
    og2ForVector.get.io.flush := flushCopyRegVec.last
    og2ForVector.get.io.ldCancel := io.ldCancel
    og2ForVector.get.io.fromOg1VfArith <> dataPath.io.toVecExu

    bypassNetwork.io.fromDataPath.vf <> og2ForVector.get.io.toVfArithExu
    bypassNetwork.io.fromExus.connectExuOutput(_.vf)(exuBlock.io.out)
    for (i <- 0 until exuBlock.io.in.size) {
      for (j <- 0 until exuBlock.io.in(i).size) {
        val leftIn = Wire(chiselTypeOf(bypassNetwork.io.toExus.vf(i)(j)))
        leftIn.valid := bypassNetwork.io.toExus.vf(i)(j).valid
        leftIn.bits := bypassNetwork.io.toExus.vf(i)(j).bits
        leftIn.ready := true.B
        bypassNetwork.io.toExus.vf(i)(j).ready := exuBlock.io.in(i)(j).ready && !(exuBlock.io.in(i)(j).fire && FuType.isUncertain(exuBlock.io.in(i)(j).bits.ctrl.fuType))
        NewPipelineConnect(
          leftIn, exuBlock.io.in(i)(j), exuBlock.io.in(i)(j).fire,
          Mux(
            bypassNetwork.io.toExus.vf(i)(j).fire,
            bypassNetwork.io.toExus.vf(i)(j).bits.robIdx.needFlush(flushCopyRegVec.last),
            exuBlock.io.in(i)(j).bits.robIdx.needFlush(flushCopyRegVec.last)
          ) || !bypassNetwork.io.toExus.vf(i)(j).ready,
          Option(s"pipeTo${leftIn.bits.params.name}")
        )
      }
    }

    val toMem: Seq[DecoupledIO[NewExuInput]] = io.toMemExu.get.flatten
    val vstdBypassNetworkOut: Seq[DecoupledIO[NewExuInput]] = bypassNetwork.io.toExus.vf.filter(_.exists(_.bits.params.hasVStdFu)).flatten

    toMem zip vstdBypassNetworkOut foreach { case (sink: DecoupledIO[NewExuInput], source: DecoupledIO[NewExuInput]) =>
      NewPipelineConnect(
        source, sink, sink.fire,
        Mux(
          source.fire,
          source.bits.robIdx.needFlush(io.flush),
          sink.bits.robIdx.needFlush(io.flush)
        ),
        Option(s"pipeTo${source.bits.params.name}")
      )
    }

    io.exuOut.flatten.sortBy(_.bits.params.exuIdx)
      .zip((exuBlock.io.out.flatten ++ io.memVecStdWriteback.get.flatten).sortBy(_.bits.params.exuIdx))
      .foreach {
        case (sink, source) =>
          val sinkName = sink.bits.params.name
          val sourceName = source.bits.params.name
          require(sinkName == sourceName, s"sink name ${sinkName}, source name ${sourceName}")
          sink.valid := source.valid
          sink.bits := source.bits
      }
  }
  io.wbDataPathToCtrlBlock.writeback := wbDataPath.io.toCtrlBlock.writeback
  // oldestRedirect
  if (params.isIntSchd) {
    val exuRedirects: Seq[ValidIO[Redirect]] = wbDataPath.io.toCtrlBlock.writeback.filter(_.bits.redirect.nonEmpty).map(x => {
      val out = Wire(Valid(new Redirect()))
      out.valid := x.valid && x.bits.redirect.get.valid &&
        !x.bits.robIdx.needFlush(Seq(io.flush, flushCopyRegVec(flushCopyRegVec.length - 2)))
      out.bits := x.bits.redirect.get.bits
      out.bits.debugIsCtrl := true.B
      out.bits.debugIsMemVio := false.B
      out
    }).toSeq
    val oldestOneHot = Redirect.selectOldestRedirect(exuRedirects)
    val oldestExuRedirect = Mux1H(oldestOneHot, exuRedirects)
    io.wbDataPathToCtrlBlock.delayedOldestExuRedirect.get.valid := RegNext(oldestExuRedirect.valid)
    io.wbDataPathToCtrlBlock.delayedOldestExuRedirect.get.bits  := RegEnable(oldestExuRedirect.bits, oldestExuRedirect.valid)
  }
  io.IQValidNumVec := issueQueues.filter(x => x.param.StdCnt == 0 && x.param.VStdCnt == 0).map(_.io.validCntDeqVec).flatten
  io.og0Cancel := dataPath.io.og0Cancel
  io.diffVl.foreach(_ := dataPath.io.diffVl.get)
  io.memFpWriteback.foreach(_.flatten.foreach(_.ready := true.B))
  io.fpRfRdataOut.foreach(_ := dataPath.io.fpRfRdataOut.get)
  dataPath.io.fpRfRdataIn.foreach(_ := io.fpRfRdataIn.get)

  io.uopTopDown.uopsIssued := dataPath.io.uopTopDown.uopsIssued
  io.uopTopDown.uopsIssuedCnt := dataPath.io.uopTopDown.uopsIssuedCnt
  io.uopTopDown.noStoreIssued := dataPath.io.uopTopDown.noStoreIssued

  // perf counter
  val staValidNum = stAddrIQs.map{ case staIQ =>
    PopCount(staIQ.io.validVec)
  }
  val stdValidNum = stDataIQs.map{ case stdIQ =>
    PopCount(stdIQ.io.validVec)
  }
  def andVec(a: Vec[Bool], b: Vec[Bool]): Vec[Bool] =
    VecInit(a.zip(b).map { case (x, y) => x && y })

  val staNumEnq = params.issueBlockParams.filter(iq => iq.StaCnt > 0).map(_.numEnq)
  val stdNumEnq = params.issueBlockParams.filter(iq => iq.StdCnt > 0).map(_.numEnq)
  val staEnqHasIssuedVec = stAddrIQs.zip(staNumEnq).map{ case (staIQ, numEnq) =>
    andVec(staIQ.io.issuedVec, staIQ.io.validVec).take(numEnq).reduce(_ & _)
  }
  val stdEnqHasIssuedVec = stDataIQs.zip(stdNumEnq).map{ case (stdIQ, numEnq) =>
    andVec(stdIQ.io.issuedVec, stdIQ.io.validVec).take(numEnq).reduce(_ & _)
  }


  val issueQueueValidNumVec: Vec[UInt] = io.debugIQValidNumVec.getOrElse(VecInit(Seq.fill(io.IQNum)(0.U)))
  issueQueues.filter(_.param.StdCnt == 0).zip(issueQueueValidNumVec).foreach{ case (issueQueue, validNum) =>
    validNum := PopCount(issueQueue.io.validVec)
  }
  staIdx.zipWithIndex.foreach { case (sta, i) =>
    issueQueueValidNumVec(sta) := Mux(staValidNum(i) > stdValidNum(i), staValidNum(i), stdValidNum(i))
  }

  val issueQueueEnqHasIssuedVec : Vec[Bool] = io.debugIQEnqHasIssuedVec.getOrElse(VecInit(Seq.fill(io.IQNum)(false.B)))
  issueQueues.filter(_.param.StdCnt == 0).zip(issueQueueEnqHasIssuedVec).foreach{ case (issueQueue, enqIssued) =>
    enqIssued := andVec(issueQueue.io.issuedVec, issueQueue.io.validVec).take(issueQueue.param.numEnq).reduce(_ & _)
  }
  staIdx.zipWithIndex.foreach { case (sta, i) =>
    issueQueueEnqHasIssuedVec(sta) := Mux(staValidNum(i) > stdValidNum(i), staEnqHasIssuedVec(i), stdEnqHasIssuedVec(i))
  }


  val srcReadyVec = issueQueues.flatMap(_.io.srcReadyVec)
  val validVec = issueQueues.flatMap(_.io.validVec)
  val allIssueParams = backendParams.allIssueParams.filter(_.StdCnt == 0)
  val allExuParams = allIssueParams.map(_.exuBlockParams).flatten
  val allFuConfigs = allExuParams.map(_.fuConfigs).flatten.toSet.toSeq
  val sortedFuConfigs = allFuConfigs.sortBy(_.fuType.id)

  val fuConfigsInIssueParams = allIssueParams.map(_.allExuParams.map(_.fuConfigs).flatten.toSet.toSeq)
  val fuMapPipelineNum = sortedFuConfigs.map( fu => {
    val fuInIQIdx = fuConfigsInIssueParams.zipWithIndex.filter { case (f, i) => f.contains(fu) }.map(_._2)
    var pipeLineNum = fuInIQIdx.length
    if (fu.fuType == FuType.stu) {
      pipeLineNum = pipeLineNum * 2
    }
    println(s"fu : ${fu.name} pipelinenum: ${pipeLineNum}")
    pipeLineNum.asUInt
  })

  if(backendParams.debugEn) {
    val topdownIQInfoVec = issueQueues.flatMap(_.io.topdownIQInfoVec.get)
    val topdownIQInfoCollect = Module(new TopdownIQInfoCollect(io.iqEntryNum))
    topdownIQInfoCollect.io.in.zip(topdownIQInfoVec).foreach{ case (sink, source) =>
      sink.valid := source.valid
      sink.robIdx := source.bits.robIdx.value
      sink.robFlag := source.bits.robIdx.flag
      sink.srcReady := source.bits.srcReady
      val currentPipelineNum = Mux1H(source.bits.fuType, fuMapPipelineNum)
      sink.pipeNum := currentPipelineNum
      sink.cancelSource := source.bits.cancelSource
      sink.futype := OHToUInt(source.bits.fuType)
      sink.issued := source.bits.issued
    }
    io.topdownIQInfoVec.foreach( _.zip(topdownIQInfoVec).zip(topdownIQInfoCollect.io.out).foreach{
      case ((sink, source), ideal) =>
        sink.valid := source.valid
        // connect base info
        connectSamePort(sink.bits, source.bits)
        sink.bits.idealIssueTime := ideal.idealIssueTime
    })
  }



  if (params.isIntSchd) {
    val iqNum = issueQueues.size
    case class FUConfig(filter: UInt => Bool, name: String, paramCheck: IssueBlockParams => Boolean)
    val fuConfigs = Seq(
      FUConfig(FuType.isAlu, "ALU", _.AluCnt > 0),
      FUConfig(FuType.isBJU, "BJU", _.BrhCnt > 0),
      FUConfig(FuType.isLoad, "LDU", _.LduCnt > 0)
    )
    def generatePerfCounters(fuConfig: FUConfig, checkSrcReady: Boolean): Unit = {
      for (i <- 0 until iqNum) {
        for (j <- 0 until iqNum) {
          if ((i != j) && fuConfig.paramCheck(issueQueues(i).param) && fuConfig.paramCheck(issueQueues(j).param)) {

            def getIssueSignals(iq: IssueQueueIO): Seq[Bool] = {
              val baseSignals = iq.validVec.zip(iq.issuedVec).zip(iq.canIssueVec).zip(iq.fuTypeVec).map {
                case (((v, issued), canIssue), fuType) =>
                  (v, !issued, canIssue, fuConfig.filter(fuType))
              }
              if (checkSrcReady) {
                baseSignals.zip(iq.srcReadyVec).map {
                  case ((v, notIssued, canIssue, fuMatch), srcReady) =>
                    v && notIssued && canIssue && fuMatch && srcReady
                }
              } else {
                baseSignals.map { case (v, notIssued, canIssue, fuMatch) =>
                  v && notIssued && canIssue && fuMatch
                }
              }
            }
            val iqiSignals = getIssueSignals(issueQueues(i).io)
            val iqjSignals = getIssueSignals(issueQueues(j).io)
            val cond = (PopCount(iqiSignals) > 1.U) && (PopCount(iqjSignals) === 0.U)
            val suffix = if (checkSrcReady) "SrcReady" else "CanIssue"
            XSPerfAccumulate(s"${fuConfig.name}_${suffix}_IQ${i}_more1_IQ${j}_none", PopCount(cond))
          }
        }
      }
    }
    fuConfigs.foreach { config =>
      generatePerfCounters(config, checkSrcReady = false)
      generatePerfCounters(config, checkSrcReady = true)
    }
  }
}

class RegionIO(val params: SchdBlockParams)(implicit p: Parameters) extends XSBundle {
  val intSchdParam = backendParams.intSchdParams.get
  val fpSchdParam = backendParams.fpSchdParams.get
  val vecSchdParam = backendParams.vecSchdParams.get
  // uops from dispatch, two level vec, not flatten
  val fromDispatch = MixedVec(params.issueBlockParams.filter(x => x.StdCnt == 0 && x.VStdCnt == 0).map(x => Flipped(Vec(x.numEnq, DecoupledIO(new RegionInUop(x))))))
  val fromIntRegionVStd = Option.when(params.isVecSchd)(MixedVec(
    vecSchdParam.issueBlockParams.filter(_.VStdCnt > 0).map(x => Vec(x.numEnq, Flipped(Decoupled(new RegionInUop(x)))))
  ))
  val toVecRegionVStd = Option.when(params.isIntSchd)(MixedVec(
    vecSchdParam.issueBlockParams.filter(_.VStdCnt > 0).map(x => Vec(x.numEnq, Decoupled(new RegionInUop(x))))
  ))

  // LRQ feedback and the ROB head slot drive load admission in the integer region.
  val lrqCreditUpdate = Option.when(params.isIntSchd)(Input(new LrqCreditUpdate))
  val robHeadPtr = Option.when(params.isIntSchd)(Input(new RobPtr))

  val hartId = Input(UInt(8.W))
  val flush = Flipped(ValidIO(new Redirect))
  val ldCancel = Vec(backendParams.LduCnt, Flipped(new LoadCancelIO))
  val fromPcTargetMem = Option.when(params.isIntSchd)(Flipped(new PcToDataPathIO(backendParams)))
  val diffVlRat = Option.when(backendParams.basicDebugEn && params.isVecSchd)(Input(Vec(1, UInt(log2Up(VlPhyRegs).W))))
  val diffVl = Option.when(backendParams.basicDebugEn && params.isVecSchd)(Output(UInt(VlData().dataWidth.W)))
  val vlWriteBackInfoIn = new Bundle {
    val vlFromIntIsZero = Input(Bool())
    val vlFromIntIsVlmax = Input(Bool())
  }
  val vlWriteBackInfoOut = Flipped(new Bundle {
    val vlFromIntIsZero = Input(Bool())
    val vlFromIntIsVlmax = Input(Bool())
  })
  val wakeUpToDispatch = params.genIQWakeUpOutValidBundle
  val wakeUpFromFp = Option.when(params.isIntSchd)(Flipped(fpSchdParam.genIQWakeUpOutValidBundle))
  val wakeUpFromInt = Option.when(params.isFpSchd)(Flipped(intSchdParam.genIQWakeUpOutValidBundle))
  val wakeupFromI2F = Option.when(params.isFpSchd)(Flipped(ValidIO(new IssueQueueIQWakeUpBundle(params.backendParam.getExuIdxI2F, params.backendParam))))
  val wakeupFromF2I = Option.when(params.isIntSchd)(Flipped(ValidIO(new IssueQueueIQWakeUpBundle(params.backendParam.getExuIdxF2I, params.backendParam))))
  val cross = new ExuCrossRegion(params)
  val toMemExu = Option.when(params.isIntSchd || params.isVecSchd)(params.genNewExuInputBundle(DecoupledIO(_), _.hasMemFu))
  // Accepted OG1 load transfers which write an FP physical register. The
  // vector is indexed by the global FP register-file write port.
  val loadFpWbM4Wakeup = Option.when(params.isIntSchd)(
    Output(Vec(backendParams.getFpRfWriteSize, ValidIO(UInt(backendParams.fpPregParams.addrWidth.W))))
  )
  //to Mem, wake up LoadQueueReplay
  val wakeupToLRQ = Option.when(params.isIntSchd)(intSchdParam.genMemWakeupLRQBundle)
  val wakeupToLRQCancel = Option.when(params.isIntSchd)(intSchdParam.genMemWakeupCancelBundle)
  // fromMem
  val wakeupFromLDU = Option.when(params.isIntSchd)(Vec(params.LdExuCnt, Flipped(Valid(new MemWakeUpBundle))))
  val staFeedback = Option.when(params.isIntSchd)(Flipped(Vec(params.StaCnt, new MemRSFeedbackIO)))
  val stdFeedback = Option.when(params.isIntSchd)(Flipped(Vec(params.StdCnt, new MemRSFeedbackIO)))
  val fromVecExcpMod = Option.when(params.isVecSchd)(Input(new ExcpModToVprf(maxMergeNumPerCycle * 2, maxMergeNumPerCycle)))
  val csrio = Option.when(params.hasCSR)(new CSRFileIO)
  val csrin = Option.when(params.hasCSR)(new CSRInput)
  val csrToDecode = Option.when(params.hasCSR)(Output(new CSRToDecode))
  val vtype = Option.when(params.writeVConfig)((Valid(new VType)))
  val wbDataPathToCtrlBlock = new Bundle {
    val writeback: MixedVec[ValidIO[WriteBackRobBundle]] = MixedVec(params.genWriteBackRobValidBundle(needExtraVld = false).flatten)
    val delayedOldestExuRedirect = Option.when(params.isIntSchd)(ValidIO(new Redirect))
  }
  // Todo: fix rebase
//  val memWriteback: MixedVec[MixedVec[DecoupledIO[NewExuOutput]]] = Flipped(params.genNewExuOutputDecoupledBundleMemBlock)
//  val lduWriteback: Option[MixedVec[MixedVec[DecoupledIO[NewExuOutput]]]] = Option.when(params.isFpSchd)(
//    Flipped(MixedVec(intSchdParam.issueBlockParams.filter(_.isLdAddrIQ).map(_.genNewExuOutputDecoupledBundle)))
  val memIntWriteback: Option[MixedVec[MixedVec[DecoupledIO[NewExuOutput]]]] = Option.when(params.isIntSchd)(Flipped(
    backendParams.genNewExuOutputBundle(
      DecoupledIO(_),
      exu => exu.hasMemAddrFu || exu.hasStdFu,
      Seq(IntData(), FpData()),
    )
  ))
  val memVecWriteback: Option[MixedVec[MixedVec[DecoupledIO[NewExuOutput]]]] = Option.when(params.isVecSchd)(Flipped(
    backendParams.genNewExuOutputBundle(
      DecoupledIO(_),
      exu => exu.writeVecRf && exu.hasMemAddrFu,
      Seq(VecData(), V0Data()),
    )
  ))
  val memVecStdWriteback: Option[MixedVec[MixedVec[DecoupledIO[NewExuOutput]]]] = Option.when(params.isVecSchd)(Flipped(
    backendParams.genNewExuOutputBundle(
      DecoupledIO(_),
      exu => exu.hasVStdFu,
      Seq(),
    )
  ))
  val memFpWriteback: Option[MixedVec[MixedVec[DecoupledIO[NewExuOutput]]]] = Option.when(params.isFpSchd)(
    Flipped(MixedVec(intSchdParam.issueBlockParams.filter(_.isLdAddrIQ).map(_.genNewExuOutputBundle(Decoupled(_)))))
  )

  val lqDeqPtr = Option.when(params.isVecSchd)(Input(new LqPtr))
  val sqDeqPtr = Option.when(params.isVecSchd)(Input(new SqPtr))
  val allIssueParams = params.issueBlockParams.filter(x => x.StdCnt == 0 && x.VStdCnt == 0)
  val IQNum = allIssueParams.size
  val IssueQueueDeqSum = allIssueParams.map(_.numDeq).sum
  val maxIQSize = allIssueParams.map(_.numEntries).max
  val IQValidNumVec = Output(Vec(IssueQueueDeqSum, UInt((maxIQSize).U.getWidth.W)))
  val toIntPreg = Output(backendParams.genIntWriteBackBundle)
  val toFpPreg = Output(backendParams.genFpWriteBackBundle)
  val toVfPreg = Output(backendParams.genVfWriteBackBundle)
  val toV0Preg = Output(backendParams.genV0WriteBackBundle)
  val toVlPreg = Output(backendParams.genVlWriteBackBundle)
  val fromIntWb = Input(backendParams.genIntWriteBackBundle)
  val fromFpWb = Input(backendParams.genFpWriteBackBundle)
  val fromVfWb = Input(backendParams.genVfWriteBackBundle)
  val fromV0Wb = Input(backendParams.genV0WriteBackBundle)
  val fromVlWb = Input(backendParams.genVlWriteBackBundle)
  val og0Cancel = Output(ExuVec())
  val fenceio = Option.when(params.isIntSchd)(new FenceIO)
  val frm = Input(UInt(3.W))
  val vxrm = Input(UInt(2.W))
  val vstart = Option.when(params.isVecSchd)(Input(Vstart()))
  val toVecExcpMod = Option.when(params.isVecSchd)(Output(new VprfToExcpMod(maxMergeNumPerCycle * 2)))
  val exuOut = params.genNewExuOutputValidBundle
  val fromIntExu = Option.when(!params.isIntSchd)(Flipped(intSchdParam.genNewExuOutputValidBundle))
  val fromFpExu = Option.when(!params.isFpSchd)(Flipped(fpSchdParam.genNewExuOutputValidBundle))
  val og0CancelForStdFromFltRegion = Option.when(params.isIntSchd)(Input(Vec(backendParams.getFltRegionParam.getFpWriteSize, Bool())))
  val fromVecExu = Option.when(!params.isVecSchd)(Flipped(vecSchdParam.genNewExuOutputValidBundle))
  val intSchdBusyTable = MixedVec(intSchdParam.issueBlockParams.map(x => Input(x.genWbFuBusyTableWriteBundle)))
  val fpSchdBusyTable = MixedVec(fpSchdParam.issueBlockParams.map(x => Input(x.genWbFuBusyTableWriteBundle)))
  val vfSchdBusyTable = MixedVec(vecSchdParam.issueBlockParams.map(x => Input(x.genWbFuBusyTableWriteBundle)))
  val wbFuBusyTableWriteOut = MixedVec(params.issueBlockParams.map(x => Output(x.genWbFuBusyTableWriteBundle)))
  val toFrontendBJUResolve = Option.when(params.isIntSchd)(Vec(backendParams.BrhCnt, Valid(new Resolve)))
  val fpExuBlockOut = Option.when(params.isFpSchd)(params.genNewExuOutputDecoupledBundle)
  val fromFpExuBlockOut = Option.when(params.isIntSchd)(Flipped(fpSchdParam.genNewExuOutputDecoupledBundle))
  // to read fp regfile
  val intIQOut  = Option.when(params.isIntSchd)(MixedVec(params.issueBlockParams.map(_.genIssueDecoupledBundle)))
  val fromIntIQ = Option.when(params.isFpSchd || params.isVecSchd)(Flipped(MixedVec(intSchdParam.issueBlockParams.map(_.genIssueDecoupledBundle))))
  // fp regfile read data
  val fpRfRdataIn = Option.when(params.isIntSchd)(Input(Vec(backendParams.numPregRd(FpData()), UInt(backendParams.fpSchdParams.get.rfDataWidth.W))))
  val fpRfRdataOut = Option.when(params.isFpSchd)(Output(Vec(backendParams.numPregRd(FpData()), UInt(backendParams.fpSchdParams.get.rfDataWidth.W))))
  // to write int regfile
  val fpIQOut = Option.when(params.isFpSchd)(MixedVec(params.issueBlockParams.map(_.genIssueDecoupledBundle)))
  val fromFpIQ = Option.when(params.isIntSchd || params.isVecSchd)(Flipped(MixedVec(fpSchdParam.issueBlockParams.map(_.genIssueDecoupledBundle))))

  // DeqOg1Payload
  val fromIntIQDeqOg1Payload: Option[MixedVec[MixedVec[IssueQueueDeqOg1Payload]]] =
    Option.when(!params.isIntSchd)(Input(MixedVec(backendParams.schdParams(IntScheduler()).issueBlockParams.map(_.genIssueDeqOg1PayloadBundle))))
  val fromFpIQDeqOg1Payload: Option[MixedVec[MixedVec[IssueQueueDeqOg1Payload]]] =
    Option.when(!params.isFpSchd)(Input(MixedVec(backendParams.schdParams(FpScheduler()).issueBlockParams.map(_.genIssueDeqOg1PayloadBundle))))
  val fromVecIQDeqOg1Payload: Option[MixedVec[MixedVec[IssueQueueDeqOg1Payload]]] =
    Option.when(!params.isVecSchd)(Input(MixedVec(backendParams.schdParams(VecScheduler()).issueBlockParams.map(_.genIssueDeqOg1PayloadBundle))))

  val intIQDeqOg1PayloadOut: Option[MixedVec[MixedVec[IssueQueueDeqOg1Payload]]] =
    Option.when(params.isIntSchd)(Output(MixedVec(backendParams.schdParams(IntScheduler()).issueBlockParams.map(_.genIssueDeqOg1PayloadBundle))))
  val fpIQDeqOg1PayloadOut: Option[MixedVec[MixedVec[IssueQueueDeqOg1Payload]]] =
    Option.when(params.isFpSchd)(Output(MixedVec(backendParams.schdParams(FpScheduler()).issueBlockParams.map(_.genIssueDeqOg1PayloadBundle))))
  val vecIQDeqOg1PayloadOut: Option[MixedVec[MixedVec[IssueQueueDeqOg1Payload]]] =
    Option.when(params.isVecSchd)(Output(MixedVec(backendParams.schdParams(VecScheduler()).issueBlockParams.map(_.genIssueDeqOg1PayloadBundle))))

  // TopDown
  val uopTopDown = new UopTopDown
  val iqDeqSum = params.issueBlockParams.map(_.numDeq).sum
  val iqEntryNum = params.issueBlockParams.map(_.numEntries).sum
  val debugIQValidNumVec = Option.when(backendParams.debugEn)(Vec(IQNum, Output(UInt(maxIQSize.U.getWidth.W))))
  val debugIQEnqHasIssuedVec = Option.when(backendParams.debugEn)(Vec(IQNum, Output(Bool())))
  val topdownIQInfoVec = Option.when(backendParams.debugEn)(Output(Vec(iqEntryNum, ValidIO(new TopdownIQExtendedInfo()))))
}
