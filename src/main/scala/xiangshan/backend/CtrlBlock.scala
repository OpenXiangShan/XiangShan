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

package xiangshan.backend

import xiangshan.mem.prefetch.icp._
import xiangshan.backend.rename.CompressType

import org.chipsalliance.cde.config.Parameters
import chisel3._
import chisel3.util._
import freechips.rocketchip.diplomacy.{LazyModule, LazyModuleImp}
import utility._
import utils._
import xiangshan._
import xiangshan.backend.Bundles._
import xiangshan.backend.ctrlblock.{DebugLSIO, DebugLsInfoBundle, LsTopdownInfo, MemCtrl, RedirectGenerator}
import xiangshan.backend.datapath.DataConfig.{FpData, IntData, V0Data, VAddrData, VecData, VlData}
import xiangshan.backend.decode.FusionDecoder
import xiangshan.backend.dispatch._
import xiangshan.backend.fu.NewCSR.{IcountEvent, IcountResponse}
import xiangshan.backend.fu.vector.Bundles.{VType, Vl}
import xiangshan.backend.fu.wrapper.CSRToDecode
import xiangshan.backend.rename.{RatReadPort, Rename, RenameTableWrapper, SnapshotGenerator}
import xiangshan.backend.rob.{Rob, RobPtr}
import xiangshan.backend.rob.Rob.{RobCSRIO, RobCoreTopDownIO, RobDebugRollingIO, RobLsqIO}
import xiangshan.frontend.ftq.{FtqPtr, FtqRead, HasFtqParameters}
import xiangshan.frontend.GuardedPc
import xiangshan.mem.{LqPtr, LsqEnqCtrl, LsqEnqIO, SqPtr, ToLsqEnqCtrl}
import xiangshan.backend.issue.{FpScheduler, IntScheduler, VecScheduler}
import xiangshan.backend.trace._
import xiangshan.frontend.bpu.BranchAttribute
import xiangshan.Redirect.findOldestRedirect
import xiangshan.TopDownCounters._
import xiangshan.backend.vector.{Decoder, VecIssueQueue}
import xiangshan.backend.float.FltIssueQueue.FltWakeUpBundle
import xiangshan.backend.vector.Decoder.DecodeStage

class CtrlToFtqIO(implicit p: Parameters) extends XSBundle {
  val redirect = Valid(new Redirect)
  val ftqIdxAhead = Valid(new FtqPtr)

  val resolve = Vec(backendParams.BrhCnt, Valid(new Resolve))

  val commit = Valid(new FtqPtr)
}

class BackendToIBufBundle(implicit p: Parameters) extends XSBundle {
  val decodeCanAccept = Bool()

  // VTypeBuffer is resuming vtype
  val resumingVType = Bool()
  val walkToArchVType = Bool()
  val walkVType   = ValidIO(new VType)
  val vsetvlVType = new VType
  val commitVType = new Bundle {
    val vtype = ValidIO(new VType)
    val hasVsetvl = Bool()
  }
}

class CtrlBlock(params: BackendParams)(implicit p: Parameters) extends LazyModule {
  override def shouldBeInlined: Boolean = false

  val rob = LazyModule(new Rob(params))
  val decode = LazyModule(new Decoder.DecodeStage())

  lazy val module = new CtrlBlockImp(this)(p, params)

  val gpaMem = LazyModule(new GPAMem())
}

class CtrlBlockImp(
  override val wrapper: CtrlBlock
)(implicit
  p: Parameters,
  params: BackendParams
) extends LazyModuleImp(wrapper)
  with HasXSParameter
  with HasCircularQueuePtrHelper
  with HasPerfEvents
  with HasCriticalErrors
{
  val pcMemRdIndexes = new NamedIndexes(Seq(
    "redirect"  -> 1,
    "memPredLoad"   -> 1,
    "memPredStore"  -> 1,
    "robFlush"  -> 1,
    "aluBjuPc"  -> params.aluBjuPcPortNum,
    "bjuTarget" -> params.BrhCnt,
    "load"      -> params.LduCnt,
    "hybrid"    -> params.HyuCnt,
    "store"     -> (if(EnableStorePrefetchSMS) params.StaCnt else 0),
    "trace"     -> TraceGroupNum
  ))

  private val numPcMemRead = pcMemRdIndexes.maxIdx

  // now pcMem read for exu is moved to PcTargetMem (OG0)
  println(s"pcMem read num: $numPcMemRead")

  val io = IO(new CtrlBlockIO())

  val dispatch = Module(new Dispatch)
  val gpaMem = wrapper.gpaMem.module
  val decode = wrapper.decode.module
  val fusionDecoder = Module(new FusionDecoder)
  val rename = Module(new Rename)
  val redirectGen = Module(new RedirectGenerator)
  val lsqEnqCtrl = Module(new LsqEnqCtrl)
  private def hasRen: Boolean = true
  private val pcMem = Module(new SyncDataModuleTemplate(GuardedPc(), FtqSize, numPcMemRead, 1, "BackendPC", hasRen = hasRen))
  private val rob = wrapper.rob.module
  private val memCtrl = Module(new MemCtrl(params))

  private val disableFusion = decode.in.fromCSR.singlestep || !decode.in.fromCSR.custom.fusionEnable

  private val s0_robFlushRedirect = rob.out.flushOut
  private val s0_robFlushPcInfo = rob.out.flushPcInfo
  private val s1_robFlushRedirect = Wire(Valid(new Redirect))
  private val s1_robFlushPcInfo = Wire(chiselTypeOf(rob.out.flushPcInfo))
  s1_robFlushRedirect.valid := GatedValidRegNext(s0_robFlushRedirect.valid, false.B)
  s1_robFlushRedirect.bits := RegEnable(s0_robFlushRedirect.bits, s0_robFlushRedirect.valid)
  s1_robFlushPcInfo := RegEnable(s0_robFlushPcInfo, s0_robFlushRedirect.valid)

  println(s"[CtrlBlock] pcMem read port for \"robFlush\": ${pcMemRdIndexes("robFlush").head}.")
  pcMem.io.ren.get(pcMemRdIndexes("robFlush").head) := s0_robFlushRedirect.valid
  pcMem.io.raddr(pcMemRdIndexes("robFlush").head) := s0_robFlushRedirect.bits.ftqIdx.value
  val robFlushPCOffset = Reg(UInt(GuardedVAddrBits.W))
  when(s0_robFlushRedirect.valid) {
    // exception-related datapath needs guard bit, apply signExt to offset
    robFlushPCOffset := SignExt(s0_robFlushRedirect.bits.getPcOffset(), GuardedVAddrBits)
  }
  private val s1_robFlushPc = pcMem.io.rdata(pcMemRdIndexes("robFlush").head).toUInt + robFlushPCOffset
  private val s1_robFlushPcAdjusted = s1_robFlushPc + s1_robFlushPcInfo.formerLen
  private val s3_redirectGen = redirectGen.io.stage2Redirect
  private val s1_s3_redirect = Mux(s1_robFlushRedirect.valid, s1_robFlushRedirect, s3_redirectGen)
  private val s2_s4_pendingRedirectValid = RegInit(false.B)
  when (s1_s3_redirect.valid) {
    s2_s4_pendingRedirectValid := true.B
  }.elsewhen (GatedValidRegNext(io.frontend.toFtq.redirect.valid)) {
    s2_s4_pendingRedirectValid := false.B
  }

  // Redirect will be RegNext at ExuBlocks and IssueBlocks
  val s2_s4_redirect = RegNextWithEnable(s1_s3_redirect)
  val s3_s5_redirect = RegNextWithEnable(s2_s4_redirect)

  private val delayedNotFlushedWriteBack = io.fromWB.wbData.map(x => {
    val valid = x.valid
    val killedByOlder = x.bits.robIdx.needFlush(Seq(s1_s3_redirect, s2_s4_redirect))
    val delayed = Wire(Valid(new WriteBackRobBundle(x.bits.params, backendParams)))
    delayed.valid := GatedValidRegNext(valid && !killedByOlder)
    delayed.bits := RegEnable(x.bits, x.valid)
    delayed.bits.perfDebugInfo.foreach(_.writebackTime := GTimer())
    delayed
  }).toSeq
  private val delayedWriteBack = Wire(chiselTypeOf(io.fromWB.wbData))
  delayedWriteBack.zipWithIndex.map{ case (x,i) =>
    x.valid := GatedValidRegNext(io.fromWB.wbData(i).valid)
    x.bits := delayedNotFlushedWriteBack(i).bits
  }
  val delayedNotFlushedWriteBackNeedFlush = Wire(Vec(params.getWrite2RobSize(_.needExceptionGen), Bool()))
  delayedNotFlushedWriteBackNeedFlush := delayedNotFlushedWriteBack.filter(_.bits.params.needExceptionGen).map{ x =>
    x.bits.exceptionVec.orR || x.bits.flushPipe.getOrElse(false.B) || x.bits.replay.getOrElse(false.B)
  }

  val wbData = io.fromWB.wbData
  val needPerfCounterExuName = Seq("ALU", "BJU", "LDU", "FEX", "STA", "STD")
  needPerfCounterExuName.map { name =>
    val exuWBValid = params.allExuParams.zip(delayedWriteBack).filter(_._1.name.contains(name)).map(_._2).map(_.valid)
    val exuNum = exuWBValid.size
    for (i <- 0 to exuNum) {
      XSPerfAccumulate(s"${name}_SameWBNum_$i", PopCount(exuWBValid) === i.U)
    }
  }
  val intScheWbData = io.fromWB.wbData.filter(_.bits.params.schdType.isInstanceOf[IntScheduler])
  val fpScheWbData = io.fromWB.wbData.filter(_.bits.params.schdType.isInstanceOf[FpScheduler])
  val vfScheWbData = io.fromWB.wbData.filter(_.bits.params.schdType.isInstanceOf[VecScheduler])
  val intScheNonStoreWbData = intScheWbData.filterNot(_.bits.params.hasStoreFu)
  val fpScheNonStoreWbData  = fpScheWbData.filterNot(_.bits.params.hasStoreFu)
  val vecScheNonStoreWbData = vfScheWbData.filterNot(_.bits.params.hasStoreFu)
  val storeWbData = io.fromWB.wbData.filter(_.bits.params.hasStoreFu)
  val i2vWbData = intScheWbData.filter(_.bits.params.writeVecRf)
  private val delayedNotFlushedWriteBackNums = wbData.map(x => {
    val valid = x.valid
    val oldestRedirect = findOldestRedirect(findOldestRedirect(s2_s4_redirect, s3_s5_redirect), s1_s3_redirect)
    val killedByOlder = x.bits.robIdx.needFlush(oldestRedirect)
    val delayed = Wire(Valid(UInt(io.fromWB.wbData.size.U.getWidth.W)))
    // delayed.valid := GatedValidRegNext(valid)
    delayed.valid := GatedValidRegNext(valid && !killedByOlder)
    val isIntSche = intScheWbData.contains(x)
    val isFpSche = fpScheWbData.contains(x)
    val isVfSche = vfScheWbData.contains(x)
    val isi2v = i2vWbData.contains(x)
    val isStore = storeWbData.contains(x)

    val canSameRobidxWbData = if(isVfSche && !isStore) {
      i2vWbData ++ vecScheNonStoreWbData
    } else if(isi2v) {
      intScheNonStoreWbData ++ fpScheNonStoreWbData ++ vecScheNonStoreWbData
    } else if (isIntSche && !isStore) {
      intScheNonStoreWbData ++ fpScheNonStoreWbData
    } else if (isFpSche) {
      intScheNonStoreWbData ++ fpScheNonStoreWbData
    } else if (isStore) {
      storeWbData
    } else {
      Seq(x)
    }
    val sameRobidxBools = VecInit(canSameRobidxWbData.map( wb => {
      val killedByOlderThat = wb.bits.robIdx.needFlush(oldestRedirect)
      wb.bits.robIdx.isSameEntry(x.bits.robIdx) && wb.valid && x.valid && !killedByOlderThat && !killedByOlder
    }).toSeq)
    delayed.bits := RegEnable(PopCount(sameRobidxBools), x.valid)
    delayed
  }).toSeq

  private val memViolation = io.fromMem.violation
  val loadReplay = Wire(ValidIO(new Redirect))
  loadReplay.valid := GatedValidRegNext(memViolation.valid)
  loadReplay.bits := RegEnable(memViolation.bits, memViolation.valid)
  loadReplay.bits.isFromLoad := true.B
  loadReplay.bits.debugIsCtrl := false.B
  loadReplay.bits.debugIsMemVio := true.B

  println(s"[CtrlBlock] pcMem read port for \"redirect\": ${pcMemRdIndexes("redirect").head}.")
  pcMem.io.ren.get(pcMemRdIndexes("redirect").head) := memViolation.valid
  pcMem.io.raddr(pcMemRdIndexes("redirect").head) := memViolation.bits.ftqIdx.value
  val mdpTrainValid = io.fromMem.mdpTrain.valid
  for ((pcMemIdx, i) <- pcMemRdIndexes("memPredLoad").zipWithIndex) {
    println(s"[CtrlBlock] pcMem read port for \"memPredLoad\" index $i: $pcMemIdx")
    val ren   = mdpTrainValid
    val raddr = io.fromMem.mdpTrain.bits.ftqIdx.value
    val offset = RegEnable(io.fromMem.mdpTrain.bits.getPcOffset(), mdpTrainValid)
    pcMem.io.ren.get(pcMemIdx) := ren
    pcMem.io.raddr(pcMemIdx) := raddr
    // pcMem.rdata includes a guard bit used only by exception-related path, do .unGuard explicitly
    memCtrl.io.memPredUpdate.ldpc := XORFold((pcMem.io.rdata(pcMemIdx).unGuard.toUInt + offset)(VAddrBits - 1, 1), MemPredPCWidth)

    // update wait table, will be remove in the future
    memCtrl.io.memPredUpdate.waddr := XORFold((pcMem.io.rdata(pcMemIdx).unGuard.toUInt + offset)(VAddrBits - 1, 1), MemPredPCWidth)
    memCtrl.io.memPredUpdate.wdata := true.B
  }
  for ((pcMemIdx, i) <- pcMemRdIndexes("memPredStore").zipWithIndex) {
    println(s"[CtrlBlock] pcMem read port for \"memPredStore\" index $i: $pcMemIdx")
    val ren   = mdpTrainValid
    val raddr = io.fromMem.mdpTrain.bits.stFtqIdx.value
    val offset = RegEnable(io.fromMem.mdpTrain.bits.getStPcOffset(), mdpTrainValid)
    pcMem.io.ren.get(pcMemIdx) := ren
    pcMem.io.raddr(pcMemIdx) := raddr
    memCtrl.io.memPredUpdate.stpc := XORFold((pcMem.io.rdata(pcMemIdx).unGuard.toUInt + offset)(VAddrBits - 1, 1), MemPredPCWidth)
  }
  memCtrl.io.memPredUpdate.valid := RegNext(mdpTrainValid) // pc is ready, 1 cycle later

  // StoreSet ChiselDB trace
  val storeSetTrainHartId = p(XSCoreParamsKey).HartId
  val storeSetTrainTable = ChiselDB.createTable(s"StoreSetTrainDB$storeSetTrainHartId", new StoreSetTrainDBEntry, basicDB = false)
  val storeSetTrainEntry = Wire(new StoreSetTrainDBEntry)
  storeSetTrainEntry.timeCnt := GTimer()
  storeSetTrainEntry.ldFoldPc := memCtrl.io.memPredUpdate.ldpc
  storeSetTrainEntry.stFoldPc := memCtrl.io.memPredUpdate.stpc
  storeSetTrainTable.log(
    data = storeSetTrainEntry,
    en = memCtrl.io.memPredUpdate.valid,
    site = s"CtrlBlock$storeSetTrainHartId",
    clock = clock,
    reset = reset
  )

  for ((pcMemIdx, i) <- pcMemRdIndexes("aluBjuPc").zipWithIndex) {
    println(s"[CtrlBlock] pcMem read port for \"aluBjuPc\" index $i: $pcMemIdx. EXU index: $i")
    val ren = io.toDataPath.pcToDataPathIO.fromDataPathValid(i)
    val raddr = io.toDataPath.pcToDataPathIO.fromDataPathFtqPtr(i).value
    val roffset = io.toDataPath.pcToDataPathIO.fromDataPathFtqOffset(i)
    pcMem.io.ren.get(pcMemIdx) := ren
    pcMem.io.raddr(pcMemIdx) := raddr
    // pcMem.rdata includes a guard bit used only by exception-related path, do .unGuard explicitly
    io.toDataPath.pcToDataPathIO.toDataPathPC(i) := pcMem.io.rdata(pcMemIdx).unGuard.toUInt
  }

  private val pcReadExuParams = params.allExuParams.filter(_.needPc)
  private val targetReadPcPortIndexes = params.allRealExuParams.filter(_.needTarget).map { targetExu =>
    val pcPortIdx = pcReadExuParams.indexOf(targetExu)
    require(pcPortIdx >= 0, s"${targetExu.name} needs target PC but has no matching pcMem read port")
    pcPortIdx
  }
  require(targetReadPcPortIndexes.size == params.numTargetReadPort)
  println(s"targetReadPcPortIndexes list: $targetReadPcPortIndexes")

  for ((pcMemIdx, i) <- pcMemRdIndexes("bjuTarget").zipWithIndex) {
    val pcPortIdx = targetReadPcPortIndexes(i)
    println(s"[CtrlBlock] pcMem read port for \"bjuTarget\" index $i: $pcMemIdx. EXU index: $pcPortIdx")
    val ren = io.toDataPath.pcToDataPathIO.fromDataPathValid(pcPortIdx)
    val raddr = io.toDataPath.pcToDataPathIO.fromDataPathFtqPtr(pcPortIdx).value + 1.U
    pcMem.io.ren.get(pcMemIdx) := ren
    pcMem.io.raddr(pcMemIdx) := raddr
    io.toDataPath.pcToDataPathIO.toDataPathTargetPC(i) := pcMem.io.rdata(pcMemIdx).unGuard.toUInt
  }

  val baseIdx = params.aluBjuPcPortNum
  for ((pcMemIdx, i) <- pcMemRdIndexes("load").zipWithIndex) {
    println(s"[CtrlBlock] pcMem read port for \"load\" index $i: $pcMemIdx. EXU index: ${baseIdx + i}")
    // load read pcMem (s0) -> get rdata (s1) -> reg next in Memblock (s2) -> reg next in Memblock (s3) -> consumed by pf (s3)
    val ren = io.toDataPath.pcToDataPathIO.fromDataPathValid(baseIdx+i)
    val raddr = io.toDataPath.pcToDataPathIO.fromDataPathFtqPtr(baseIdx+i).value
    val roffset = io.toDataPath.pcToDataPathIO.fromDataPathFtqOffset(baseIdx+i)
    pcMem.io.ren.get(pcMemIdx) := ren
    pcMem.io.raddr(pcMemIdx) := raddr
    io.toDataPath.pcToDataPathIO.toDataPathPC(baseIdx+i) := pcMem.io.rdata(pcMemIdx).unGuard.toUInt
  }

  for ((pcMemIdx, i) <- pcMemRdIndexes("hybrid").zipWithIndex) {
    println(s"[CtrlBlock] pcMem read port for \"hybrid\" index $i: $pcMemIdx.")
    // load read pcMem (s0) -> get rdata (s1) -> reg next in Memblock (s2) -> reg next in Memblock (s3) -> consumed by pf (s3)
    pcMem.io.ren.get(pcMemIdx) := io.memHyPcRead(i).valid
    pcMem.io.raddr(pcMemIdx) := io.memHyPcRead(i).ptr.value
    io.memHyPcRead(i).data := pcMem.io.rdata(pcMemIdx).unGuard.toUInt + (RegEnable(io.memHyPcRead(i).offset, io.memHyPcRead(i).valid) << instOffsetBits)
  }

  if (EnableStorePrefetchSMS) {
    for ((pcMemIdx, i) <- pcMemRdIndexes("store").zipWithIndex) {
      println(s"[CtrlBlock] pcMem read port for \"store\" index $i: $pcMemIdx.")
      pcMem.io.ren.get(pcMemIdx) := io.memStPcRead(i).valid
      pcMem.io.raddr(pcMemIdx) := io.memStPcRead(i).ptr.value
      // memStPcRead.data is not right bucasue memStPcRead don't have isRVC
      io.memStPcRead(i).data := pcMem.io.rdata(pcMemIdx).unGuard.toUInt + (RegEnable(io.memStPcRead(i).offset, io.memStPcRead(i).valid) << instOffsetBits)
    }
  } else {
    io.memStPcRead.foreach(_.data := 0.U)
  }

  /**
   * trace begin
   */
  val trace = Module(new Trace)
  trace.io.in.fromEncoder.stall  := io.traceCoreInterface.fromEncoder.stall
  trace.io.in.fromEncoder.enable := io.traceCoreInterface.fromEncoder.enable
  trace.io.in.fromRob            := rob.out.trace.traceCommitInfo
  rob.out.trace.blockCommit       := trace.io.out.blockRobCommit
  val tracePcStart = Wire(Vec(TraceGroupNum, UInt(IaddrWidth.W)))
  for ((pcMemIdx, i) <- pcMemRdIndexes("trace").zipWithIndex) {
    println(s"[CtrlBlock] pcMem read port for \"trace\" index $i: $pcMemIdx.")
    val traceValid = trace.toPcMem.blocks(i).valid
    pcMem.io.ren.get(pcMemIdx) := traceValid
    pcMem.io.raddr(pcMemIdx) := trace.toPcMem.blocks(i).bits.ftqIdx.get.value
    tracePcStart(i) := pcMem.io.rdata(pcMemIdx).unGuard.toUInt
  }

  // Trap/Xret only occur in block(0).
  val tracePriv = Mux(Itype.isTrapOrXret(trace.toEncoder.blocks(0).bits.tracePipe.itype),
    io.fromCSR.traceCSR.lastPriv,
    io.fromCSR.traceCSR.currentPriv
  )
  io.traceCoreInterface.toEncoder.trap.cause := io.fromCSR.traceCSR.cause
  io.traceCoreInterface.toEncoder.trap.tval  := io.fromCSR.traceCSR.tval
  io.traceCoreInterface.toEncoder.priv       := tracePriv
  io.traceCoreInterface.toEncoder.mstatus    := io.fromCSR.traceCSR.mstatus
  (0 until TraceGroupNum).foreach(i => {
    io.traceCoreInterface.toEncoder.groups(i).valid := trace.io.out.toEncoder.blocks(i).valid
    io.traceCoreInterface.toEncoder.groups(i).bits.iaddr := tracePcStart(i)
    io.traceCoreInterface.toEncoder.groups(i).bits.ftqOffset.foreach(_ := trace.io.out.toEncoder.blocks(i).bits.ftqOffset.getOrElse(0.U))
    io.traceCoreInterface.toEncoder.groups(i).bits.itype := trace.io.out.toEncoder.blocks(i).bits.tracePipe.itype
    io.traceCoreInterface.toEncoder.groups(i).bits.iretire := trace.io.out.toEncoder.blocks(i).bits.tracePipe.iretire
    io.traceCoreInterface.toEncoder.groups(i).bits.ilastsize := trace.io.out.toEncoder.blocks(i).bits.tracePipe.ilastsize
  })
  /**
   * trace end
   */

  val oldestExuRedirect = io.fromWB.delayedOldestExuRedirect
  redirectGen.io.hartId := io.fromTop.hartId
  redirectGen.io.oldestExuRedirect.valid := oldestExuRedirect.valid
  redirectGen.io.oldestExuRedirect.bits := oldestExuRedirect.bits
  redirectGen.io.oldestExuRedirect.bits.isFromLoad := false.B
  redirectGen.io.loadReplay <> loadReplay
  val loadRedirectPcOffset = Reg(UInt(GuardedVAddrBits.W))
  when(memViolation.valid) {
    // similar to robFlushPCOffset
    val thisPcOffset = SignExt(memViolation.bits.getPcOffset(), GuardedVAddrBits)
    // nextPcOffset is a positive value, does not need signExt
    val nextPcOffset = memViolation.bits.getNextPcOffset()
    loadRedirectPcOffset := Mux(memViolation.bits.flushItself(), thisPcOffset, nextPcOffset)
  }
  val loadRedirectStartPcRead = pcMem.io.rdata(pcMemRdIndexes("redirect").head).toUInt + loadRedirectPcOffset
  redirectGen.io.loadReplay.bits.pc := loadRedirectStartPcRead
  redirectGen.io.loadReplay.bits.target := loadRedirectStartPcRead // not typo, target is the same as pc for loadReplay

  redirectGen.io.robFlush := s1_robFlushRedirect
  redirectGen.io.robFlush.bits.isFromLoad := false.B

  val s4_flushFromRobValidAhead = DelayN(s1_robFlushRedirect.valid, 3)
  val s5_flushFromRobValid = GatedValidRegNext(s4_flushFromRobValidAhead)
  val frontendFlushBits = RegEnable(s1_robFlushRedirect.bits, s1_robFlushRedirect.valid) // ??

  // When ROB commits an instruction with a flush, we notify the frontend of the flush without the commit.
  // Flushes to frontend may be delayed by some cycles and commit before flush causes errors.
  // Thus, we make all flush reasons to behave the same as exceptions for frontend.
  // why flushOut: instructions with flushPipe are not commited to frontend
  // If we commit them to frontend, it will cause flush after commit, which is not acceptable by frontend.
  val frontendCommit = rob.out.commits.commitValid.reduce(_ || _) &&
    rob.out.commits.isCommit && !s0_robFlushRedirect.valid
  io.frontend.toFtq.commit.valid := RegNext(frontendCommit)
  io.frontend.toFtq.commit.bits := RegEnable(
    ParallelPriorityMux(
      rob.out.commits.commitValid.reverse,
      rob.out.commits.info.map(_.ftqIdx).reverse
    ),
    frontendCommit
  )

  val isEmptyDelay = !(RegNext(VecInit(decode.in.mop.map(_.valid))).asUInt.orR ||
    RegNext(VecInit(rename.io.in.map(_.valid))).asUInt.orR ||
    RegNext(VecInit(dispatch.io.enqRob.req.map(_.valid))).asUInt.orR) &&
    RegNext(rob.in.enq.isEmpty)
  io.frontend.backendEmpty := RegNext(isEmptyDelay)

  io.frontend.toFtq.redirect.valid := s5_flushFromRobValid || s3_redirectGen.valid
  io.frontend.toFtq.redirect.bits := Mux(s5_flushFromRobValid, frontendFlushBits, s3_redirectGen.bits)

  // jmp/brh, sel oldest first
  io.frontend.toFtq.ftqIdxAhead.valid := oldestExuRedirect.valid && !s1_robFlushRedirect.valid && !s4_flushFromRobValidAhead
  io.frontend.toFtq.ftqIdxAhead.bits := oldestExuRedirect.bits.ftqIdx

  // Be careful here:
  // T0: rob.out.flushOut, s0_robFlushRedirect
  // T1: s1_robFlushRedirect, rob.out.exception.valid
  // T2: csr.redirect.valid
  // T3: csr.exception.valid
  // T4: get csr.trapTarget from csr
  // T5: io.frontend.toFtq
  val s2_robFlushPc = RegEnable(Mux(s1_robFlushRedirect.bits.flushItself(),
    s1_robFlushPcAdjusted, // replay inst
    s1_robFlushPcAdjusted + Mux(s1_robFlushPcInfo.flushIsRVC, 2.U, 4.U) // flush pipe
  ), s1_robFlushRedirect.valid)
  private val s4_csrIsTrap = DelayN(rob.out.exception.valid, 3)
  private val s4_trapTargetFromCsr = io.robio.csr.trapTarget

  val flushTarget = Mux(s4_csrIsTrap, s4_trapTargetFromCsr.pc, s2_robFlushPc)
  val s4_trapTargetIAF = s4_csrIsTrap && s4_trapTargetFromCsr.raiseIAF
  val s4_trapTargetIPF = s4_csrIsTrap && s4_trapTargetFromCsr.raiseIPF
  val s4_trapTargetIGPF = s4_csrIsTrap && s4_trapTargetFromCsr.raiseIGPF
  when (s5_flushFromRobValid) {
    io.frontend.toFtq.redirect.bits.target := RegEnable(flushTarget, s4_flushFromRobValidAhead)
    io.frontend.toFtq.redirect.bits.backendIAF := RegEnable(s4_trapTargetIAF, s4_flushFromRobValidAhead)
    io.frontend.toFtq.redirect.bits.backendIPF := RegEnable(s4_trapTargetIPF, s4_flushFromRobValidAhead)
    io.frontend.toFtq.redirect.bits.backendIGPF := RegEnable(s4_trapTargetIGPF, s4_flushFromRobValidAhead)
  }

  for (i <- 0 until DecodeWidth) {
    gpaMem.io.fromIFU := io.frontend.fromIfu
    gpaMem.io.exceptionReadAddr.valid := rob.out.readGPAMemAddr.valid
    gpaMem.io.exceptionReadAddr.bits.ftqPtr := rob.out.readGPAMemAddr.bits.ftqPtr
    gpaMem.io.exceptionReadAddr.bits.ftqOffset := rob.out.readGPAMemAddr.bits.ftqOffset
    gpaMem.io.exceptionReadAddr.bits.isRVC := rob.out.readGPAMemAddr.bits.isRVC
  }

  // vtype commit
  decode.in.fromCSR := io.fromCSR.toDecode
  decode.in.icount := io.icountResponse
  decode.in.commit := rob.out.commits.isCommit && rob.out.commits.commitValid(0)
  decode.in.exception := rob.out.exception
  io.icountEvent <> decode.out.icountEvent
  decode.in.debugMode := io.fromCSR.debugMode
  // Only the permitted single-step instruction can execute and request a
  // non-trap flush-itself. A branch or flush-after has completed that step.
  decode.in.stepReplay := Mux(s1_robFlushRedirect.valid,
    s1_robFlushRedirect.bits.flushItself() && !s1_robFlushRedirect.bits.interrupt,
    s3_redirectGen.valid && s3_redirectGen.bits.flushItself())
  decode.in.redirect.valid := s1_s3_redirect.valid || s2_s4_pendingRedirectValid
  decode.in.redirect.bits := Mux(s1_s3_redirect.valid, s1_s3_redirect.bits, s2_s4_redirect.bits)
  decode.in.isResumeVType := rob.out.toDecode.isResumeVType

  io.frontend.toIBuf.resumingVType := rob.out.toDecode.isResumeVType
  io.frontend.toIBuf.walkToArchVType := rob.out.toDecode.walkToArchVType
  io.frontend.toIBuf.walkVType := rob.out.toDecode.walkVType
  io.frontend.toIBuf.vsetvlVType := io.toDecode.vsetvlVType
  io.frontend.toIBuf.commitVType := rob.out.toDecode.commitVType

  // add decode Buf for in.ready better timing
  /**
   * Decode buffer: when decode.in cannot accept all insts, use this buffer to temporarily store insts that cannot
   * be sent to DecodeStage.
   *
   * Decode buffer is a "DecodeWidth"-element long register Vector of DecodeInUop (in decodeBufBits), with valid signals
   * (in decodeBufValid). At the same time, fetch insts input from frontend and their valid bits. All valid elements
   * in these two vector of insts are at the beginning, with all invalid vector elements followed.
   *
   * After dealing with redirection, try to use all insts in decode buffer to fulfill decoder.io.in. If decode buffer
   * has no valid insts, use insts from frontend to supply decoder.
   */

  /** Insts to be decoded, Registers in vector of DecodeWidth */
  val decodeBufBits = Reg(Vec(DecodeWidth, new DecodeInUop))

  /** Valid receiving signals of instructions to be decoded, Registers in vector of DecodeWidth */
  val decodeBufValid = RegInit(VecInit(Seq.fill(DecodeWidth)(false.B)))

  /** Reasons for the empty slots following the instructions held in the decode buffer. */
  val decodeBufReason = Reg(chiselTypeOf(io.frontend.stallReason.reason))

  /** Insts input from frontend, in vector of DecodeWidth */
  val decodeFromFrontend = io.frontend.cfVec

  /** Insts in buffer that is not ready but valid in decodeBufValid */
  val decodeBufNotAccept = VecInit(decodeBufValid.zip(decode.in.mop).map(x => x._1 && !x._2.ready))

  /** Number of insts in decode buffer that is accepted. All accepted insts are before the first unaccepted one. */
  val decodeBufAcceptNum = PriorityMuxDefault(decodeBufNotAccept.zip(Seq.tabulate(DecodeWidth)(i => i.U)), DecodeWidth.U)

  /** Input valid insts from frontend that is not ready to be accepted, or decoder prefer insts in decode buffer */
  val decodeFromFrontendNotAccept = VecInit(decodeFromFrontend.zip(decode.in.mop).map(x => decodeBufValid(0) || x._1.valid && !x._2.ready))

  /** Number of input insts that is accepted.
   * All accepted insts are before the first unaccepted one. */
  val decodeFromFrontendAcceptNum = PriorityMuxDefault(decodeFromFrontendNotAccept.zip(Seq.tabulate(DecodeWidth)(i => i.U)), DecodeWidth.U)

  if (backendParams.debugEn) {
    dontTouch(decodeBufNotAccept)
    dontTouch(decodeBufAcceptNum)
    dontTouch(decodeFromFrontendNotAccept)
    dontTouch(decodeFromFrontendAcceptNum)
  }

  /**
   * State machine of "decodeBufValid(i)":
   *   redirect || decodeBufValid(i) is the last accepted instr in decodeBuf:
   *     false
   *   decodeBufValid(i) is true, decodeBufNotAccept.drop(i) has some true signals
   *     (decodeBufAcceptNum > DecodeWidth-1-i) ? false
   *                                     if not : decodeBufValid(i+decodeBufAcceptNum)
   *     Pop "decodeBufAcceptNum" insts out of the decodeBufValid, and move others forward
   *   decodeBufValid(0) is false, decodeFromFrontendNotAccept.drop(i) has some true signals
   *     (decodeFromFrontendAcceptNum > DecodeWidth-1-i) ? false
   *                                              if not : decodeFromFrontend(i+decodeFromFrontendAcceptNum).valid
   *     Get first "decodeFromFrontendAcceptNum" insts from decodeFromFrontend, and move others to decodeBufValid
   *
   * State machine of "decodeBufBits(i)":
   *   decodeBufValid(i) is true, decodeBufNotAccept.drop(i) has some true signals
   *     decodeBufBits(i+decodeBufAcceptNum)
   *   decodeBufValid(0) is false, decodeFromFrontendNotAccept.drop(i) has some true signals
   *     decodeFromFrontend(i+decodeFromFrontendAcceptNum)
   */
  for (i <- 0 until DecodeWidth) {
    // decodeBufValid update
    when(decode.in.redirect.valid || decodeBufValid(0) && decodeBufValid(i) && decode.in.mop(i).ready && !VecInit(decodeBufNotAccept.drop(i)).asUInt.orR) {
      decodeBufValid(i) := false.B
    }.elsewhen(decodeBufValid(i) && VecInit(decodeBufNotAccept.drop(i)).asUInt.orR) {
      decodeBufValid(i) := Mux(decodeBufAcceptNum > DecodeWidth.U - 1.U - i.U, false.B, decodeBufValid(i.U + decodeBufAcceptNum))
    }.elsewhen(!decodeBufValid(0) && VecInit(decodeFromFrontendNotAccept.drop(i)).asUInt.orR) {
      decodeBufValid(i) := Mux(decodeFromFrontendAcceptNum > DecodeWidth.U - 1.U - i.U, false.B, decodeFromFrontend(i.U + decodeFromFrontendAcceptNum).valid)
    }
    // decodeBufBits update
    when(decodeBufValid(i) && VecInit(decodeBufNotAccept.drop(i)).asUInt.orR) {
      decodeBufBits(i) := decodeBufBits(i.U + decodeBufAcceptNum)
    }.elsewhen(!decodeBufValid(0) && VecInit(decodeFromFrontendNotAccept.drop(i)).asUInt.orR) {
      decodeBufBits(i).connectCtrlFlow(decodeFromFrontend(i.U + decodeFromFrontendAcceptNum).bits)
    }
  }
  for (i <- 0 until DecodeWidth) {
    when(decodeBufValid(0) && decodeBufNotAccept.asUInt.orR) {
      decodeBufReason(i) := Mux(
        decodeBufAcceptNum + i.U < DecodeWidth.U,
        decodeBufReason(decodeBufAcceptNum + i.U),
        BackendOtherCoreStall.id.U
      )
    }.elsewhen(!decodeBufValid(0) && decodeFromFrontendNotAccept.asUInt.orR) {
      decodeBufReason(i) := Mux(
        decodeFromFrontendAcceptNum + i.U < DecodeWidth.U,
        io.frontend.stallReason.reason(decodeFromFrontendAcceptNum + i.U),
        BackendOtherCoreStall.id.U
      )
    }
  }
  /** Insts input from frontend, in vector of DecodeWidth */
  val decodeConnectFromFrontend = Wire(Vec(DecodeWidth, new DecodeInUop))
  decodeConnectFromFrontend.zip(decodeFromFrontend).map(x => x._1.connectCtrlFlow(x._2.bits))

  /**
   * DecodeStage's input:
   *   decode.in(i).valid:
   *     decodeBufValid(0) is true : decodeBufValid(i)            | from decode buffer
   *                         false : decodeFromFrontend(i).valid  | from frontend
   *
   *   decodeFromFrontend(i).ready:
   *     decodeFromFrontend(0).valid && !decodeBufValid(0) && decodeFromFrontend(i).valid && !decode.in.redirect
   *     valid instr in input, no instr in decode buffer, decodeFromFrontend(i) is valid, no redirection
   *
   *   decode.in(i).bits:
   *     decodeBufValid(i) is true : decodeBufBits(i)             | from decode buffer
   *                         false : decodeConnectFromFrontend(i) | from frontend
   */
  decode.in.mop.zipWithIndex.foreach { case (decodeIn, i) =>
    decodeIn.valid := Mux(decodeBufValid(0), decodeBufValid(i), decodeFromFrontend(i).valid)
    decodeFromFrontend(i).ready := decodeFromFrontend(0).valid && !decodeBufValid(0) && decodeFromFrontend(i).valid && !decode.in.redirect.valid
    decodeIn.bits := Mux(decodeBufValid(i), decodeBufBits(i), decodeConnectFromFrontend(i))
  }
  /** no valid instr in decode buffer && no valid instr from frontend --> can accept new instr from frontend */
  io.frontend.toIBuf.decodeCanAccept := !decodeBufValid(0) || !decodeFromFrontend(0).valid

  Seq(
    rename.io.intReadPorts -> decode.out.intRat,
    rename.io.fpReadPorts  -> decode.out.fpRat,
    rename.io.vecReadPorts -> decode.out.vecRat,
  ).foreach {
    case (readPort: Vec[Vec[RatReadPort]], decodeOut: Vec[Vec[RatReadPort]]) =>
      for (i <- readPort.indices) {
        for (j <- readPort(i).indices) {
          readPort(i)(j).hold := decodeOut(i)(j).hold
          readPort(i)(j).addr := decodeOut(i)(j).addr
          decodeOut(i)(j).data := 0.U // not be used
        }
      }
  }

  Seq(
    rename.io.vlReadPorts  -> decode.out.vlRat,
  ).foreach {
    case (readPort: Vec[RatReadPort], decodeOut: Vec[RatReadPort]) =>
      for (i <- readPort.indices) {
        readPort(i).hold := decodeOut(i).hold
        readPort(i).addr := decodeOut(i).addr
        decodeOut(i).data := 0.U // not be used
      }
  }

  decode.in.fusion := 0.U.asTypeOf(decode.in.fusion) // Todo
  decode.stallReason.in.reason := Mux(decodeBufValid(0), decodeBufReason, io.frontend.stallReason.reason)

  // snapshot check
  class CFIRobIdx extends Bundle {
    val robIdx = Vec(RenameWidth, new RobPtr)
    val isCFI = Vec(RenameWidth, Bool())
  }
  val genSnapshot = Cat(rename.io.out.map(out => out.fire && out.bits.snapshot)).orR
  val snpt = Module(new SnapshotGenerator(0.U.asTypeOf(new CFIRobIdx)))
  snpt.io.enq := genSnapshot
  snpt.io.enqData.robIdx := rename.io.out.map(_.bits.robIdx)
  snpt.io.enqData.isCFI := rename.io.out.map(_.bits.snapshot)
  snpt.io.deq := snpt.io.valids(snpt.io.deqPtr.value) && rob.out.commits.isCommit &&
    Cat(rob.out.commits.commitValid.zip(rob.out.commits.robIdx).map(x => x._1 && x._2.isSameEntry(snpt.io.snapshots(snpt.io.deqPtr.value).robIdx.head))).orR
  snpt.io.redirect := s1_s3_redirect.valid
  val flushVec = VecInit(snpt.io.snapshots.map { snapshot =>
    val notCFIMask = snapshot.isCFI.map(~_)
    val shouldFlush = snapshot.robIdx.map(robIdx =>
      robIdx.isNotBeforeSlot(s1_s3_redirect.bits.robIdx) || robIdx.isSameEntry(s1_s3_redirect.bits.robIdx))
    val shouldFlushMask = (1 to RenameWidth).map(shouldFlush take _ reduce (_ || _))
    s1_s3_redirect.valid && Cat(shouldFlushMask.zip(notCFIMask).map(x => x._1 | x._2)).andR
  })
  val flushVecNext = flushVec zip snpt.io.valids map (x => GatedValidRegNext(x._1 && x._2, false.B))
  snpt.io.flushVec := flushVecNext

  val redirectRobidx = s1_s3_redirect.bits.robIdx
  val useSnpt = VecInit.tabulate(RenameSnapshotNum){ case idx =>
    val snptRobidx = snpt.io.snapshots(idx).robIdx.head
    // (redirectRobidx.value =/= snptRobidx.value) for only flag diffrence
    snpt.io.valids(idx) && (redirectRobidx.isAfterSlot(snptRobidx) && !(redirectRobidx.value === snptRobidx.value && redirectRobidx.flag =/= snptRobidx.flag) ||
      !s1_s3_redirect.bits.flushItself() && redirectRobidx.isSameSlot(snptRobidx))
  }.reduceTree(_ || _)
  val snptSelect = MuxCase(
    0.U(log2Ceil(RenameSnapshotNum).W),
    (1 to RenameSnapshotNum).map(i => (snpt.io.enqPtr - i.U).value).map{case idx =>
      val thisSnapRobidx = snpt.io.snapshots(idx).robIdx.head
      (snpt.io.valids(idx) && (redirectRobidx.isAfterSlot(thisSnapRobidx) && !(redirectRobidx.value === thisSnapRobidx.value && redirectRobidx.flag =/= thisSnapRobidx.flag) ||
        !s1_s3_redirect.bits.flushItself() && redirectRobidx.isSameSlot(thisSnapRobidx)), idx)
    }
  )

  rob.in.snpt.snptEnq := DontCare
  rob.in.snpt.snptDeq := snpt.io.deq
  rob.in.snpt.useSnpt := useSnpt
  rob.in.snpt.snptSelect := snptSelect
  rob.in.snpt.flushVec := flushVecNext
  rename.io.ratSnpt.snptEnq := genSnapshot
  rename.io.ratSnpt.snptDeq := snpt.io.deq
  rename.io.ratSnpt.useSnpt := useSnpt
  rename.io.ratSnpt.snptSelect := snptSelect
  rename.io.ratSnpt.flushVec := flushVec

  val decodeHasException = decode.out.uop.map(x => x.bits.exceptionVec.orR)
  // fusion decoder
  fusionDecoder.io.disableFusion := disableFusion
  for (i <- 0 until DecodeWidth) {
    fusionDecoder.io.in(i).valid := decode.out.uop(i).valid && !decodeHasException(i)
    fusionDecoder.io.in(i).bits := decode.out.uop(i).bits.instr
    if (i > 0) {
      fusionDecoder.io.inReady(i - 1) := decode.out.uop(i).ready
    }
  }

  private val decodePipeRename = Wire(Vec(RenameWidth, DecoupledIO(new DecodeOutUop)))
  decode.in.toRenameValid := decodePipeRename.map(_.valid)
  for (i <- 0 until RenameWidth) {
    PipelineConnect(decode.out.uop(i), decodePipeRename(i), rename.io.in(i).ready,
      s1_s3_redirect.valid || s2_s4_pendingRedirectValid, moduleName = Some("decodePipeRenameModule"))

    decodePipeRename(i).ready := rename.io.in(i).ready
    rename.io.in(i).valid := decodePipeRename(i).valid && !fusionDecoder.io.clear(i)
    rename.io.in(i).bits := decodePipeRename(i).bits
    dispatch.io.renameIn(i).valid := decodePipeRename(i).valid && !fusionDecoder.io.clear(i) && !decodePipeRename(i).bits.isMove
    dispatch.io.renameIn(i).bits := decodePipeRename(i).bits
    rename.io.validVec(i) := decodePipeRename(i).valid
    rename.io.isFusionVec(i) := false.B
  }

  for (i <- 0 until RenameWidth - 1) {
    fusionDecoder.io.dec(i) := decodePipeRename(i).bits
    rename.io.fusionInfo(i) := fusionDecoder.io.info(i)

    // update the first RenameWidth - 1 instructions
    decode.in.fusion(i) := fusionDecoder.io.out(i).valid && rename.io.out(i).fire
    when (fusionDecoder.io.out(i).valid) {
      fusionDecoder.io.out(i).bits.update(rename.io.in(i).bits)
      fusionDecoder.io.out(i).bits.update(dispatch.io.renameIn(i).bits)
      // if second instruciton of fusion is move and it can also be fusion, it will not act as a move
      rename.io.in(i + 1).bits.isMove := false.B
      rename.io.isFusionVec(i) := true.B
    }
  }

  // memory dependency predict
  // when decode, send fold pc to mdp
  private val mdpFlodPcVecVld = Wire(Vec(DecodeWidth, Bool()))
  private val mdpFlodPcVec = Wire(Vec(DecodeWidth, UInt(MemPredPCWidth.W)))
  for (i <- 0 until DecodeWidth) {
    mdpFlodPcVecVld(i) := decode.out.uop(i).fire
    mdpFlodPcVec(i) := decode.out.uop(i).bits.foldpc
  }

  // currently, we only update mdp info when isReplay
  memCtrl.io.sqRedirectPtr := io.fromMemToLsqEnqCtrl.sqRedirectPtr.get
  memCtrl.io.csrCtrl := io.csrCtrl                          // RegNext in memCtrl
  memCtrl.io.stIn := io.fromMem.stIn                        // RegNext in memCtrl
  memCtrl.io.mdpFoldPcVecVld := mdpFlodPcVecVld
  memCtrl.io.mdpFlodPcVec := mdpFlodPcVec
  memCtrl.io.dispatchLFSTio <> dispatch.io.lfst

  rename.io.hartId := io.fromTop.hartId
  rename.io.diffRatCommitRobIdx.foreach(_ := rob.out.diffRatCommitRobIdx.get)
  rename.io.diffRatCommitRobIdxVec.foreach(_ := rob.out.diffRatCommitRobIdxVec.get)

  rename.io.redirect := s1_s3_redirect
  rename.io.rabCommits := rob.out.rabCommits
  rename.io.vlCommits := rob.out.vlCommits
  rename.io.singleStep := io.fromCSR.toDecode.singlestep
  rename.io.waittable := (memCtrl.io.waitTable2Rename zip decode.out.uop).map{ case(waittable2rename, decodeOut) =>
    RegEnable(waittable2rename, decodeOut.fire)
  }
  rename.io.ssit := memCtrl.io.ssit2Rename
  // disble mdp
  // dispatch.io.lfst.resp := 0.U.asTypeOf(dispatch.io.lfst.resp)
  // rename.io.waittable := 0.U.asTypeOf(rename.io.waittable)
  // rename.io.ssit := 0.U.asTypeOf(rename.io.ssit)
  rename.io.stallReason.in <> decode.stallReason.out
  rename.io.snpt.snptEnq := DontCare
  rename.io.snpt.snptDeq := snpt.io.deq
  rename.io.snpt.useSnpt := useSnpt
  rename.io.snpt.snptSelect := snptSelect
  rename.io.snptIsFull := snpt.io.valids.asUInt.andR
  rename.io.snpt.flushVec := flushVecNext
  rename.io.snptLastEnq.valid := !isEmpty(snpt.io.enqPtr, snpt.io.deqPtr)
  rename.io.snptLastEnq.bits := snpt.io.snapshots((snpt.io.enqPtr - 1.U).value).robIdx.head
  rename.io.debugDispatchAllFire.foreach(_ := dispatch.io.toRenameAllFire)

  for (i <- 0 until RenameWidth - 1) {
    when (fusionDecoder.io.out(i).valid) {
      // Topdown fusion bubble
      rename.io.stallReason.in.reason(i + 1) := TopDownCounters.FusionBubble.id.U
    }
  }

  val renameOut = Wire(chiselTypeOf(dispatch.io.fromRename))
  renameOut.zip(rename.io.out).map{ case (sink, source) => {
    sink.valid := source.valid
    source.ready := sink.ready
    sink.bits := source.bits
  }}
  // pass all snapshot in the first element for correctness of blockBackward
  renameOut.tail.foreach(_.bits.snapshot := false.B)
  renameOut.head.bits.snapshot := Mux(isFull(snpt.io.enqPtr, snpt.io.deqPtr),
    false.B,
    Cat(rename.io.out.map(out => out.valid && out.bits.snapshot)).orR
  )
  rename.io.toLsqEnqCtrl <> lsqEnqCtrl.io.fromRename

  io.icp.foreach { port =>
    val journal = Module(new IcpJournal(icpJournalParameters))
    journal.io.enable := port.enable
    journal.io.context := port.context
    journal.io.contextFlush := port.contextFlush
    port.learningReady := journal.io.learningReady
    journal.io.begin := port.begin
    journal.io.execute := port.execute
    port.probe.tail := journal.io.tail
    port.probe.generation := journal.io.nextGeneration
    val dispatched = dispatch.io.fromRename.map(uop => (uop.valid && uop.bits.icpJid.get.valid, uop.bits.icpJid.get.bits))
    journal.io.collisionMask := port.collisionMask | IcpJournalCollision.mask(port.probe, dispatched.toSeq)
    journal.io.redirect.valid := s1_s3_redirect.valid
    journal.io.redirect.bits.position.entry := s1_s3_redirect.bits.robIdx.value
    journal.io.redirect.bits.position.flag := s1_s3_redirect.bits.robIdx.flag
    journal.io.redirect.bits.position.former := s1_s3_redirect.bits.robIdx.isFormer
    journal.io.redirect.bits.flushSelf := s1_s3_redirect.bits.flushItself()
    for (lane <- 0 until RenameWidth) {
      val source = rename.io.out(lane)
      val original = rename.io.in(lane).bits
      val event = journal.io.rename(lane)
      val decoder = Module(new IcpDecode)
      decoder.io.instruction := Mux(original.isRVC, Cat(0.U(16.W), original.icpRaw16.get), original.instr)
      decoder.io.compressedEnabled := true.B
      event.valid := source.fire && !s1_s3_redirect.valid
      event.bits.position.entry := source.bits.robIdx.value
      event.bits.position.flag := source.bits.robIdx.flag
      event.bits.position.former := source.bits.robIdx.isFormer
      event.bits.slotMask := Mux(source.bits.robIdx.isFormer, rename.io.icpFormerMask.get(lane), rename.io.icpLatterMask.get(lane))
      event.bits.first := original.firstUop
      event.bits.last := original.lastUop
      event.bits.fusionHead := rename.io.isFusionVec(lane)
      val descriptor = event.bits.descriptor
      descriptor.pc := io.fromCSR.instrAddrTransType.extend(original.icpPc.get, 64)
      descriptor.instruction := decoder.io.decoded
      descriptor.source := VecInit(source.bits.psrc.take(2).map(_.pad(8)))
      descriptor.sourceValid := VecInit((0 until 2).map(index =>
        SrcType.isXp(source.bits.srcType(index)) && source.bits.psrc(index).orR))
      descriptor.logicalDestination := source.bits.ldest
      descriptor.destination := source.bits.pdest
      descriptor.destinationWrite := source.bits.rfWen
      descriptor.move := source.bits.isMove
      descriptor.compressed := original.isRVC
      descriptor.needPair := decoder.io.decoded.op =/= IcpOp.unsupported &&
        decoder.io.decoded.op =/= IcpOp.load && !decoder.io.decoded.usesImmediate && !source.bits.isMove
      renameOut(lane).bits.icpLoadPc.get := descriptor.pc
      renameOut(lane).bits.icpJid.get := journal.io.assigned(lane)
      renameOut(lane).bits.icpJid.get.valid := journal.io.assigned(lane).valid && descriptor.needPair
    }
    for (lane <- 0 until CommitWidth) {
      val source = rob.out.commits
      val event = journal.io.commit(lane)
      event.valid := source.isCommit && source.commitValid(lane)
      event.bits.position.entry := source.robIdx(lane).value
      event.bits.position.flag := source.robIdx(lane).flag
      event.bits.position.former := source.robIdx(lane).isFormer
      event.bits.paired := CompressType.isNotNORMAL(source.info(lane).entryPairType)
      event.bits.architecturalCount := rob.out.icpCommitCount.get(lane)
    }
    port.retire <> journal.io.retire
    XSPerfAccumulate("icp_journal_allocate", PopCount(journal.io.assigned.map(_.valid)))
    XSPerfAccumulate("icp_journal_deliver", Mux(journal.io.retire.fire, PopCount(journal.io.retire.bits.records.map(_.valid)), 0.U))
    XSPerfAccumulate("icp_journal_queued", journal.io.queued)
    dontTouch(journal.io.droppedInstructions)
    dontTouch(journal.io.droppedValues)
    dontTouch(journal.io.lateExecutions)
  }

  // pipeline between rename and dispatch
  PipeGroupConnect(renameOut, dispatch.io.fromRename, s1_s3_redirect.valid, dispatch.io.toRenameAllFire, "renamePipeDispatch")

  rename.io.debugOutValidVec.foreach(_ := dispatch.io.fromRename.map(_.valid))


  dispatch.io.redirect := s1_s3_redirect
  val enqRob = Wire(chiselTypeOf(rob.in.enq))
  enqRob.canAccept := rob.in.enq.canAccept
  enqRob.canAcceptForDispatch := rob.in.enq.canAcceptForDispatch
  enqRob.isEmpty := rob.in.enq.isEmpty
  enqRob.resp := rob.in.enq.resp
  enqRob.needAlloc := RegNext(dispatch.io.enqRob.needAlloc)
  enqRob.req.zip(dispatch.io.enqRob.req).map { case (sink, source) =>
    sink.valid := RegNext(source.valid && !rob.in.redirect.valid) && !s1_s3_redirect.valid
    sink.bits := RegEnable(source.bits, source.valid)
  }
  dispatch.io.enqRob.canAccept := enqRob.canAcceptForDispatch && !enqRob.req.map(x => x.valid && x.bits.blockBackward && enqRob.canAccept).reduce(_ || _)
  dispatch.io.enqRob.canAcceptForDispatch := enqRob.canAcceptForDispatch
  dispatch.io.enqRob.isEmpty := enqRob.isEmpty && !enqRob.req.map(_.valid).reduce(_ || _)
  dispatch.io.enqRob.resp := enqRob.resp
  rob.in.enq.needAlloc := enqRob.needAlloc
  rob.in.enq.req := enqRob.req
  dispatch.io.stallReason <> rename.io.stallReason.out
  dispatch.io.wakeUpAll.wakeUpInt := io.toDispatch.wakeUpInt
  dispatch.io.wakeUpFp  := io.toDispatch.wakeUpFp
  dispatch.io.wakeUpVec := io.toDispatch.wakeUpVec
  dispatch.io.IQValidNumVec := io.toDispatch.IQValidNumVec
  dispatch.io.ldCancel := io.toDispatch.ldCancel
  dispatch.io.og0Cancel := io.toDispatch.og0Cancel
  dispatch.io.wbPregsInt := io.toDispatch.wbPregsInt
  dispatch.io.wbPregsFp := io.toDispatch.wbPregsFp
  dispatch.io.wbPregsV0 := io.toDispatch.wbPregsV0
  dispatch.io.wbPregsVl := io.toDispatch.wbPregsVl
  dispatch.io.vlWriteBackInfo := io.toDispatch.vlWriteBackInfo

  val debugDispatched = dispatch.io.fromRename.map { uop =>
    uop.fire && uop.bits.firstUop && uop.bits.debugSerial
  }
  decode.in.debugDispatched := VecInit(debugDispatched).asUInt.orR

  // lsqEnqCtrl assign
  lsqEnqCtrl.io.redirect := s1_s3_redirect
  lsqEnqCtrl.io.fromDispatch <> dispatch.io.toLsqEnqCtrl.lsqEnqIO
  lsqEnqCtrl.io.lqDeq := io.fromMemToLsqEnqCtrl.lqDeq.get
  lsqEnqCtrl.io.sqDeq := io.fromMemToLsqEnqCtrl.sqDeq.get
  lsqEnqCtrl.io.lqRedirectPtr := io.fromMemToLsqEnqCtrl.lqRedirectPtr.get
  lsqEnqCtrl.io.sqRedirectPtr := io.fromMemToLsqEnqCtrl.sqRedirectPtr.get
  lsqEnqCtrl.io.lqRecoverStall := io.fromMemToLsqEnqCtrl.lqRecoverStall.get
  lsqEnqCtrl.io.sqRecoverStall := io.fromMemToLsqEnqCtrl.sqRecoverStall.get

  dispatch.io.fromLsqEnqCtrl.lsqHeadPtr := lsqEnqCtrl.io.toDispatch
  dispatch.io.fromLsqEnqCtrl.lqStall.foreach(_ := lsqEnqCtrl.io.lqStall.get)
  dispatch.io.fromLsqEnqCtrl.sqStall.foreach(_ := lsqEnqCtrl.io.sqStall.get)
  io.toMem.lsqEnqIO <> lsqEnqCtrl.io.enqLsq

  dispatch.io.debugBlockBackward.foreach(_ := rob.out.debugBlockBackward.get)
  dispatch.io.debugWaitForward.foreach(_ := rob.out.debugWaitForward.get)
  dispatch.io.debugIQValidNumVec.foreach(_ := io.toDispatch.debugIQValidNumVec.get)
  dispatch.io.debugIQEnqHasIssuedVec.foreach(_ := io.toDispatch.debugIQEnqHasIssuedVec.get)
  dispatch.io.debugRobHeadStall.foreach(_ := rob.out.debugRobHeadStall.get)
  val toIssueBlockUops = Seq(io.toIssueBlock.intUops, io.toIssueBlock.fpUops, io.toIssueBlock.vfUops).flatten
  println(s"[CtrlBlock] toIssueBlockUops.size = ${toIssueBlockUops.size}")
  println(s"[CtrlBlock] io.toIssueBlock.intUops.size = ${io.toIssueBlock.intUops.size}")
  println(s"[CtrlBlock] io.toIssueBlock.fpUops.size = ${io.toIssueBlock.fpUops.size}")
  println(s"[CtrlBlock] io.toIssueBlock.vfUops.size = ${io.toIssueBlock.vfUops.size}")
  println(s"[CtrlBlock] dispatch.io.toIssueQueues.size = ${dispatch.io.toIssueQueues.size}")
  toIssueBlockUops.zip(dispatch.io.toIssueQueues).map{ case (iq, dispatch) => {
    iq.valid := dispatch.valid
    iq.bits := dispatch.bits
    dispatch.ready := iq.ready
  }}
  io.toIssueBlock.flush := s1_s3_redirect

  pcMem.io.wen.head   := GatedValidRegNext(io.frontend.fromFtq.wen)
  pcMem.io.waddr.head := RegEnable(io.frontend.fromFtq.ftqIdx, io.frontend.fromFtq.wen)
  pcMem.io.wdata.head := RegEnable(io.frontend.fromFtq.startPc, io.frontend.fromFtq.wen)

  io.toDataPath.flush := s2_s4_redirect
  io.toExuBlock.flush := s2_s4_redirect


  rob.in.hartId := io.fromTop.hartId
  rob.in.redirect := s1_s3_redirect
  rob.in.writeback := delayedNotFlushedWriteBack
  rob.in.exuWriteback := delayedWriteBack
  rob.in.writebackNums := VecInit(delayedNotFlushedWriteBackNums)
  rob.in.writebackNeedFlush := delayedNotFlushedWriteBackNeedFlush
  rob.out.readGPAMemData := gpaMem.io.exceptionReadData
  rob.in.fromVecExcpMod.busy := io.fromVecExcpMod.busy

  io.redirect := s1_s3_redirect

  // rob to int block
  rob.in.csr.intrBitSet := io.robio.csr.intrBitSet
  rob.in.csr.trapTarget := io.robio.csr.trapTarget
  rob.in.csr.wfiEvent := io.robio.csr.wfiEvent
  rob.in.csr.criticalErrorState := io.robio.csr.criticalErrorState
  io.robio.csr.fflags := rob.out.csr.fflags
  io.robio.csr.vxsat := rob.out.csr.vxsat
  io.robio.csr.vstart := rob.out.csr.vstart
  io.robio.csr.dirtyFs := rob.out.csr.dirtyFs
  io.robio.csr.dirtyVs := rob.out.csr.dirtyVs
  io.robio.csr.perfinfo := rob.out.csr.perfinfo
  // When wfi is disabled, it will not block ROB commit.
  rob.in.csr.wfiEvent := io.robio.csr.wfiEvent
  rob.in.wfiEnable := decode.in.fromCSR.custom.wfiEnable
  rob.in.commitStuckCheckEnable := decode.in.fromCSR.custom.commitStuckCheckEnable

  io.toTop.cpuWfi := DelayN(rob.out.cpu_wfi, 5)

  io.robio.csr.perfinfo.retiredInstr <> RegNext(rob.out.csr.perfinfo.retiredInstr)
  io.robio.exception := rob.out.exception
  io.robio.diffCommitForTrap.zip(rob.out.diffCommitForTrap).foreach { case (sink, source) => sink := source }
  rob.in.diffArchEvent.zip(io.robio.diffArchEvent).foreach { case (sink, source) => sink := source }
  io.robio.exception.bits.pc := s1_robFlushPcAdjusted
  // bju resolve
  io.frontend.toFtq.resolve := io.fromBJUResolve
  // wfi
  io.frontend.wfi.wfiReq := rob.out.wfi.wfiReq
  io.toMem.wfi.wfiReq := rob.out.wfi.wfiReq
  rob.out.wfi.safeFromFrontend := io.frontend.wfi.wfiSafe
  rob.out.wfi.safeFromMem := io.toMem.wfi.wfiSafe

  // rob to mem block
  io.robio.lsq <> rob.out.lsq

  io.diff_vl_rat .foreach(_ := rename.io.diff_vl_rat.get)

  rob.in.debug_ls := io.robio.debug_ls
  rob.in.debugHeadLsIssue := io.robio.robHeadLsIssue
  rob.in.lsTopdownInfo := io.robio.lsTopdownInfo
  rob.in.csr.criticalErrorState := io.robio.csr.criticalErrorState
  rob.in.debugEnqLsq := io.debugEnqLsq
  rob.in.debugInstrAddrTransType := io.fromCSR.instrAddrTransType
  rob.in.topdownIQInfoVec.foreach(_ := io.robio.topdownIQInfoVec.get)

  io.robio.robDeqPtr := rob.out.robDeqPtr

  io.robio.storeDebugInfo <> rob.in.storeDebugInfo

  // rob to backend
  io.robio.commitVType := rob.out.toDecode.commitVType
  // backend to decode
  decode.in.vstart := io.toDecode.vstart
  // backend to rob
  rob.in.vstartIsZero := io.toDecode.vstart === 0.U

  io.toCSR.trapInstInfo := decode.out.toCSR.trapInstInfo

  io.toVecExcpMod.logicPhyRegMap := rob.out.toVecExcpMod.logicPhyRegMap
  io.toVecExcpMod.excpInfo       := rob.out.toVecExcpMod.excpInfo
  io.toVecExcpMod.ratOldPest := rename.io.ratOldPdest

  io.debugTopDown.fromRob := rob.out.debugTopDown.toCore
  rob.in.debugTopDown.fromCore := io.debugTopDown.fromCore
  io.debugRolling := rob.out.debugRolling
  dispatch.io.debugRobTrueCommit.foreach(_ := rob.out.debugTopDown.toDispatch.robTrueCommit)
  rename.io.debugRobHeadStall.foreach(_ := rob.out.debugRobHeadStall.get)

  io.perfInfo.ctrlInfo.robFull := GatedValidRegNext(rob.out.robFull)
  io.perfInfo.ctrlInfo.intdqFull := false.B
  io.perfInfo.ctrlInfo.fpdqFull := false.B
  io.perfInfo.ctrlInfo.lsdqFull := false.B

  val perfEvents = Seq(decode, rename, dispatch, rob).flatMap(_.getPerfEvents)
  generatePerfEvent()

  val criticalErrors = rob.getCriticalErrors
  generateCriticalErrors()
}

class CtrlBlockIO()(implicit p: Parameters, params: BackendParams) extends XSBundle {
  val icp = Option.when(EnableIcp)(new IcpJournalCoreIO(icpJournalParameters))
  val icountResponse = Input(new IcountResponse)
  val icountEvent = Valid(new IcountEvent)
  val fromTop = new Bundle {
    val hartId = Input(UInt(8.W))
  }
  val toTop = new Bundle {
    val cpuWfi = Output(Bool())
  }
  val frontend = Flipped(new FrontendToCtrlIO())
  val fromBJUResolve = Flipped(Vec(backendParams.BrhCnt, Valid(new Resolve)))
  val fromCSR = new Bundle{
    val debugMode = Input(Bool())
    val toDecode = Input(new CSRToDecode)
    val traceCSR = Input(new TraceCSR)
    val instrAddrTransType = Input(new AddrTransType)
  }
  val toIssueBlock = new Bundle {
    val flush = ValidIO(new Redirect)
    val intUopsNum = backendParams.intSchdParams.get.issueBlockParams.filter(_.StdCnt == 0).map(_.numEnq).sum
    val fpUopsNum = backendParams.fpSchdParams.get.issueBlockParams.map(_.numEnq).sum
    val vfUopsNum = backendParams.vecSchdParams.get.issueBlockParams.filter(_.VStdCnt == 0).map(_.numEnq).sum
    val intUops = Vec(intUopsNum, DecoupledIO(new DispatchOutUop))
    val fpUops = Vec(fpUopsNum, DecoupledIO(new DispatchOutUop))
    val vfUops = Vec(vfUopsNum, DecoupledIO(new DispatchOutUop))
  }
  val fromMemToLsqEnqCtrl = Flipped(new ToLsqEnqCtrl(params.hasStoreSchd, params.hasLoadSchd))
  //toMem
  val toMem = new Bundle {
    val lsqEnqIO = Flipped(new LsqEnqIO)
    val wfi = new WfiReqBundle
  }
  val toDispatch = new Bundle {
    val wakeUpInt = Flipped(backendParams.intSchdParams.get.genIQWakeUpOutValidBundle)
    val wakeUpFp: Vec[FltWakeUpBundle] = Input(
      Vec(backendParams.getFpWriteSize, new FltWakeUpBundle(backendParams.fpPregParams))
    )
    val wakeUpVec: Vec[VecIssueQueue.WakeUpBundle] = Input(
      Vec(backendParams.getVpWriteSize, new VecIssueQueue.WakeUpBundle(backendParams.vpPregParams))
    )
    val allIssueParams = backendParams.allIssueParams.filter(x => x.StdCnt == 0 && x.VStdCnt == 0)
    val allExuParams = allIssueParams.map(_.exuBlockParams).flatten
    val exuNum = allExuParams.size
    val IQNum = allIssueParams.size
    val maxIQSize = allIssueParams.map(_.numEntries).max
    val IQValidNumVec = Vec(exuNum, Input(UInt(maxIQSize.U.getWidth.W)))
    val og0Cancel = Input(ExuVec())
    val ldCancel = Vec(backendParams.LdExuCnt, Flipped(new LoadCancelIO))
    val wbPregsInt = Vec(backendParams.numPregWb(IntData()), Flipped(ValidIO(UInt(PhyRegIdxWidth.W))))
    val wbPregsFp = Vec(backendParams.numPregWb(FpData()), Flipped(ValidIO(UInt(PhyRegIdxWidth.W))))
    val wbPregsV0 = Vec(backendParams.numPregWb(V0Data()), Flipped(ValidIO(UInt(PhyRegIdxWidth.W))))
    val wbPregsVl = Vec(backendParams.numPregWb(VlData()), Flipped(ValidIO(UInt(PhyRegIdxWidth.W))))
    val vlWriteBackInfo = new Bundle {
      val vlFromIntIsVlmax = Input(Bool())
    }
    val debugIQValidNumVec = Option.when(backendParams.debugEn)(Vec(IQNum, Input(UInt(maxIQSize.U.getWidth.W))))
    val debugIQEnqHasIssuedVec = Option.when(backendParams.debugEn)(Vec(IQNum, Input(Bool())))
  }
  val toDataPath = new Bundle {
    val flush = ValidIO(new Redirect)
    val pcToDataPathIO = new PcToDataPathIO(params)
  }
  val toExuBlock = new Bundle {
    val flush = ValidIO(new Redirect)
  }
  val toCSR = new Bundle {
    val trapInstInfo = Output(ValidIO(new TrapInstInfo))
  }
  val fromWB = new Bundle {
    val wbData = Flipped(MixedVec(params.genWrite2RobBundles))
    val delayedOldestExuRedirect = Flipped(ValidIO(new Redirect))
  }
  val redirect = ValidIO(new Redirect)
  val fromMem = new Bundle {
    val stIn = Vec(params.StaExuCnt, Flipped(ValidIO(new StoreUnitToLFST))) // use storeSetHit, ssid, sqIdx
    val violation = Flipped(ValidIO(new Redirect))
    val mdpTrain = Flipped(ValidIO(new Redirect))
  }
  val memStPcRead = Vec(params.StaCnt, Flipped(new FtqRead(UInt(VAddrBits.W))))
  val memHyPcRead = Vec(params.HyuCnt, Flipped(new FtqRead(UInt(VAddrBits.W))))

  val csrCtrl = Input(new CustomCSRCtrlIO)

  val robio = new Bundle {
    val csr = new RobCSRIO
    val exception = ValidIO(new ExceptionInfo)
    val diffCommitForTrap = Option.when(env.EnableDifftest || env.AlwaysBasicDiff)(Output(Bool()))
    val diffArchEvent = Option.when(env.EnableDifftest || env.AlwaysBasicDiff)(Input(Valid(Bool())))
    val lsq = new RobLsqIO
    val lsTopdownInfo = Vec(params.LduCnt + params.HyuCnt, Input(new LsTopdownInfo))
    val debug_ls = Input(new DebugLSIO())
    val robHeadLsIssue = Input(Bool())
    val robDeqPtr = Output(new RobPtr)
    val commitVType = new Bundle {
      val vtype = Output(ValidIO(VType()))
      val hasVsetvl = Output(Bool())
    }
    // store event difftest information
    val storeDebugInfo = Vec(EnsbufferWidth, new Bundle {
      val robidx = Input(new RobPtr)
      val pc     = Output(UInt(VAddrBits.W))
      val storeOffset = Option.when(env.EnableDifftest)(Output(UInt(log2Ceil(RenameWidth + 1).W)))
      val preCommit = Option.when(env.EnableDifftest)(Output(Bool()))
    })
    val topdownIQInfoVec = Option.when(backendParams.debugEn)(Input(Vec(backendParams.iqEntryNum, Flipped(ValidIO(new TopdownIQExtendedInfo())))))
  }

  val toDecode = new Bundle {
    val vsetvlVType = Input(VType())
    val vstart = Input(Vl())
  }

  val fromVecExcpMod = Input(new Bundle {
    val busy = Bool()
  })

  val toVecExcpMod = Output(new Bundle {
    val logicPhyRegMap = Vec(RabCommitWidth, ValidIO(new RegWriteFromRab))
    val excpInfo = ValidIO(new VecExcpInfo)
    val ratOldPest = new RatToVecExcpMod
  })

  val traceCoreInterface = new TraceCoreInterface(hasOffset = true)

  val perfInfo = Output(new Bundle{
    val ctrlInfo = new Bundle {
      val robFull   = Bool()
      val intdqFull = Bool()
      val fpdqFull  = Bool()
      val lsdqFull  = Bool()
    }
  })
  val diff_vl_rat  = if (params.basicDebugEn) Some(Vec(1, Output(UInt(PhyRegIdxWidth.W)))) else None

  val sqCanAccept = Input(Bool())
  val lqCanAccept = Input(Bool())

  val debugTopDown = new Bundle {
    val fromRob = new RobCoreTopDownIO
    val fromCore = new CoreDispatchTopDownIO
  }
  val debugRolling = new RobDebugRollingIO
  val debugEnqLsq = Input(new LsqEnqIO)
}

class NamedIndexes(namedCnt: Seq[(String, Int)]) {
  require(namedCnt.map(_._1).distinct.size == namedCnt.size, "namedCnt should not have the same name")

  val maxIdx = namedCnt.map(_._2).sum
  val nameRangeMap: Map[String, (Int, Int)] = namedCnt.indices.map { i =>
    val begin = namedCnt.slice(0, i).map(_._2).sum
    val end = begin + namedCnt(i)._2
    (namedCnt(i)._1, (begin, end))
  }.toMap

  def apply(name: String): Seq[Int] = {
    require(nameRangeMap.contains(name))
    nameRangeMap(name)._1 until nameRangeMap(name)._2
  }
}
