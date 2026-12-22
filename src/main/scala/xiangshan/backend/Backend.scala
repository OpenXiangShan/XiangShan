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
*
*
* Acknowledgement
*
* This implementation is inspired by several key papers:
* [1] Robert. M. Tomasulo. "[An efficient algorithm for exploiting multiple arithmetic units.]
* (https://doi.org/10.1147/rd.111.0025)" IBM Journal of Research and Development (IBMJ) 11.1: 25-33. 1967.
***************************************************************************************/

package xiangshan.backend

import org.chipsalliance.cde.config.Parameters
import chisel3._
import chisel3.util._
import freechips.rocketchip.diplomacy.{LazyModule, LazyModuleImp}
import system.HasSoCParameter
import utility._
import utility.sram.SramBroadcastBundle
import xiangshan._
import xiangshan.backend.Bundles._
import xiangshan.backend.ctrlblock.{DebugLSIO, LsTopdownInfo}
import xiangshan.backend.datapath.DataConfig.{FpData, IntData, VecData}
import xiangshan.backend.datapath.WbConfig._
import xiangshan.backend.datapath.DataConfig._
import xiangshan.backend.dispatch.CoreDispatchTopDownIO
import xiangshan.backend.exu.ExeUnitParams
import xiangshan.backend.fu.vector.Bundles.VType
import xiangshan.backend.fu.{FenceIO, FuConfig, PerfCounterIO}
import xiangshan.backend.fu.NewCSR.PFEvent
import xiangshan.backend.regfile.RfWritePortBundle
import xiangshan.backend.rob.RobPtr
import xiangshan.backend.rob.Rob.{RobCoreTopDownIO, RobDebugRollingIO, RobLsqIO}
import xiangshan.backend.trace.TraceCoreInterface
import xiangshan.backend.vector.{Exu, VecIssueQueue, VecRegionImp, VecRegionModule}
import xiangshan.backend.float.{FltExu, FltIssueQueue, FltRegionImp, FltRegionModule}
import xiangshan.frontend.ftq.FtqPtr
import xiangshan.mem.Bundles.LrqCreditUpdate
import xiangshan.mem.{LqPtr, LsqEnqIO, SqPtr, StoreQueueDataWrite, ToLsqEnqCtrl}


class Backend(val params: BackendParams)(implicit p: Parameters) extends LazyModule
  with HasXSParameter {
  override def shouldBeInlined: Boolean = false

  val inner = LazyModule(new BackendInlined(params))
  lazy val module = new BackendImp(this)
}

class BackendImp(wrapper: Backend)(implicit p: Parameters) extends LazyModuleImp(wrapper) {
  val io = IO(new BackendIO()(p, wrapper.params))
  io <> wrapper.inner.module.io
  if (p(DebugOptionsKey).ResetGen) {
    ResetGen(ResetGenNode(Seq(ModuleNode(wrapper.inner.module))), reset, sim = false, io.dft_reset)
  }
}

class BackendInlined(val params: BackendParams)(implicit p: Parameters) extends LazyModule
  with HasXSParameter {

  override def shouldBeInlined: Boolean = true

  /**
   * updateExuIdx should be executed before the use of {{{
   *   ExeUnitParams.exuIdx
   * }}}
   */
  for ((exuCfg: ExeUnitParams, i) <- params.allExuParams.zipWithIndex) {
    exuCfg.bindBackendParam(params)
    exuCfg.updateIQWakeUpConfigs(params.iqWakeUpParams)
    exuCfg.updateExuIdx(i)
  }

  // check read & write port config
  params.configChecks

  println(params.iqWakeUpParams)

  for ((schdCfg, i) <- params.allSchdParams.zipWithIndex) {
    schdCfg.bindBackendParam(params)
  }

  for ((iqCfg, i) <- params.allIssueParams.zipWithIndex) {
    iqCfg.bindBackendParam(params)
    iqCfg.exuBlockParams.map(_.bindIssueBlockParam(iqCfg))
  }


  println(s"[Backend] debugEn:${backendParams.debugEn}")
  println(s"[Backend] basicDebugEn:${backendParams.basicDebugEn}")
  println("[Backend] ExuConfigs:")
  for (exuCfg <- params.allExuParams) {
    val fuConfigs = exuCfg.fuConfigs
    val wbPortConfigs = exuCfg.wbPortConfigs
    val immType = exuCfg.immType

    println("[Backend]   " +
      s"${exuCfg.name}: " +
      (if (exuCfg.fakeUnit) "fake, " else "") +
      (if (exuCfg.hasLoadFu || exuCfg.hasHyldaFu) s"LdExuIdx(${backendParams.getLdExuIdx(exuCfg)})" else "") +
      s"${fuConfigs.map(_.name).mkString("fu(s): {", ",", "}")}, " +
      s"${wbPortConfigs.mkString("wb: {", ",", "}")}, " +
      s"${immType.mkString("imm: {", ",", "}")}, " +
      s"latMax(${exuCfg.latencyValMax}), ${exuCfg.fuLatancySet.mkString("lat: {", ",", "}")}, " +
      s"srcReg(${exuCfg.numRegSrc})"
    )
    require(
      wbPortConfigs.collectFirst { case x: IntWB => x }.nonEmpty ==
        fuConfigs.map(_.writeIntRf).reduce(_ || _),
      s"${exuCfg.name} int wb port has no priority"
    )
    require(
      wbPortConfigs.collectFirst { case x: FpWB => x }.nonEmpty ==
        fuConfigs.map(x => x.writeFpRf).reduce(_ || _),
      s"${exuCfg.name} fp wb port has no priority"
    )
    require(
      wbPortConfigs.collectFirst { case x: VfWB => x }.nonEmpty ==
        fuConfigs.map(x => x.writeVecRf).reduce(_ || _),
      s"${exuCfg.name} vec wb port has no priority"
    )
  }

  println(s"[Backend] all fu configs")
  for (cfg <- FuConfig.allConfigs) {
    println(s"[Backend]   $cfg")
  }

  println(s"[Backend] Int RdConfigs: ExuName(Priority)")
  for ((port, seq) <- params.getRdPortParams(IntData())) {
    println(s"[Backend]   port($port): ${seq.map(x => params.getExuName(x._1) + "(" + x._2.toString + ")").mkString(",")}")
  }

  println(s"[Backend] Int WbConfigs: ExuName(Priority)")
  for ((port, seq) <- params.getWbPortParams(IntData())) {
    println(s"[Backend]   port($port): ${seq.map(x => params.getExuName(x._1) + "(" + x._2.toString + ")").mkString(",")}")
  }

  println(s"[Backend] Fp RdConfigs: ExuName(Priority)")
  for ((port, seq) <- params.getRdPortParams(FpData())) {
    println(s"[Backend]   port($port): ${seq.map(x => params.getExuName(x._1) + "(" + x._2.toString + ")").mkString(",")}")
  }

  println(s"[Backend] Fp WbConfigs: ExuName(Priority)")
  for ((port, seq) <- params.getWbPortParams(FpData())) {
    println(s"[Backend]   port($port): ${seq.map(x => params.getExuName(x._1) + "(" + x._2.toString + ")").mkString(",")}")
  }

  println(s"[Backend] Vf RdConfigs: ExuName(Priority)")
  for ((port, seq) <- params.getRdPortParams(VecData())) {
    println(s"[Backend]   port($port): ${seq.map(x => params.getExuName(x._1) + "(" + x._2.toString + ")").mkString(",")}")
  }

  println(s"[Backend] Vf WbConfigs: ExuName(Priority)")
  for ((port, seq) <- params.getWbPortParams(VecData())) {
    println(s"[Backend]   port($port): ${seq.map(x => params.getExuName(x._1) + "(" + x._2.toString + ")").mkString(",")}")
  }

  println(s"[Backend] Dispatch Configs:")
  println(s"[Backend] Load IQ enq width(${params.numLoadDp}), Store IQ enq width(${params.numStoreDp})")
  println(s"[Backend] Load DP width(${LSQLdEnqWidth}), Store DP width(${LSQStEnqWidth})")

  params.updateCopyPdestInfo
  println(s"[Backend] copyPdestInfo ${params.copyPdestInfo}")
  params.allExuParams.map(_.copyNum)
  val ctrlBlock = LazyModule(new CtrlBlock(params))

  val vecRegion: VecRegionModule = LazyModule(new VecRegionModule(params.getVecRegionParam))
  val fpRegion: FltRegionModule = LazyModule(new FltRegionModule(params.getFltRegionParam))

  lazy val module = new BackendInlinedImp(this)
}

class BackendInlinedImp(override val wrapper: BackendInlined)(implicit p: Parameters) extends LazyModuleImp(wrapper)
  with HasXSParameter
  with HasPerfEvents
  with HasCriticalErrors {
  implicit private val params: BackendParams = wrapper.params

  val io = IO(new BackendIO()(p, wrapper.params))

  private val ctrlBlock = wrapper.ctrlBlock.module
  private val intRegion = Module(new Region(params.intSchdParams.get))
  private val fpRegion: FltRegionImp = wrapper.fpRegion.module
  private val vecRegion: VecRegionImp = wrapper.vecRegion.module

  private val vecExcpMod = Module(new VecExcpDataMergeModule)
  private val topDownMod = Module(new TopDownGen)

  private val csrin = intRegion.io.csrin.get
  private val csrio = intRegion.io.csrio.get

  private val vlFromIntIsVlmax = false.B // Todo: enable this when vs3 dependency elimination is ready

  private val backendCriticalError = Wire(Bool())

  ctrlBlock.io.fromTop.hartId := io.fromTop.hartId
  ctrlBlock.io.fromCSR.debugMode := csrio.debugMode
  ctrlBlock.io.frontend <> io.frontend
  ctrlBlock.io.fromBJUResolve := intRegion.io.toFrontendBJUResolve.get
  ctrlBlock.io.fromCSR.toDecode := intRegion.io.csrToDecode.get
  ctrlBlock.io.fromCSR.traceCSR := intRegion.io.csrio.get.traceCSR
  ctrlBlock.io.fromCSR.instrAddrTransType := RegNext(intRegion.io.csrio.get.instrAddrTransType)
  val wbDataPathToCtrlBlock = intRegion.io.wbDataPathToCtrlBlock.writeback ++
    fpRegion.out.toRob.writeback.flatMap(_.map(_.map(x => x.toWriteBackRobBundle))) ++
    vecRegion.out.toRob.writeback.flatMap(_.map(_.map(x => x.toWriteBackRobBundle))) ++
    vecRegion.out.toRob.vldWriteback.flatMap(_.map(_.map(x => x.toWriteBackRobBundle)))
  val memVecWriteback: Seq[NewExuOutput] = io.mem.vecWriteback.flatten
  println(s"[Backend] intRegion.io.wbDataPathToCtrlBlock.writeback.size = ${intRegion.io.wbDataPathToCtrlBlock.writeback.size}")
  println(s"[Backend] fpRegion.out.toRob.writeback.size = ${fpRegion.out.toRob.writeback.size}")
  println(s"[Backend] vecRegion.io.toRob.writeback.size = ${vecRegion.out.toRob.writeback.size}")
  println(s"[Backend] ctrlBlock.io.fromWB.wbData.size = ${ctrlBlock.io.fromWB.wbData.size}, wbDataPathToCtrlBlock.size = ${wbDataPathToCtrlBlock.size}")
  assert(ctrlBlock.io.fromWB.wbData.size == wbDataPathToCtrlBlock.size, "ctrlBlock.io.fromWB.wbData.size == wbDataPathToCtrlBlock.size")
  ctrlBlock.io.fromWB.wbData.zip(wbDataPathToCtrlBlock.sortBy(_.bits.params.exuIdx)).map(x => x._1 := x._2)
  // TraceRTL raises exceptions only from the trace (at decode)
  if (env.TraceRTLMode) ctrlBlock.io.fromWB.wbData.foreach(wb => wb.bits.exceptionVec := 0.U.asTypeOf(wb.bits.exceptionVec))
  ctrlBlock.io.fromWB.delayedOldestExuRedirect := intRegion.io.wbDataPathToCtrlBlock.delayedOldestExuRedirect.get
  ctrlBlock.io.fromMem.stIn <> io.mem.stIn
  ctrlBlock.io.fromMem.violation <> io.mem.memoryViolation
  ctrlBlock.io.fromMem.mdpTrain <> io.mem.mdpTrain
  ctrlBlock.io.fromMemToLsqEnqCtrl := io.mem.toLsqEnqCtrl
  ctrlBlock.io.lqCanAccept := io.mem.lqCanAccept
  ctrlBlock.io.sqCanAccept := io.mem.sqCanAccept

  io.mem.wfi <> ctrlBlock.io.toMem.wfi

  io.mem.lsqEnqIO <> ctrlBlock.io.toMem.lsqEnqIO
  ctrlBlock.io.fromMemToLsqEnqCtrl  <> io.mem.toLsqEnqCtrl
  ctrlBlock.io.toDispatch.wakeUpInt := intRegion.io.wakeUpToDispatch
  ctrlBlock.io.toDispatch.wakeUpFp  := fpRegion.out.toDispatch.wakeUpFp
  ctrlBlock.io.toDispatch.wakeUpVec := vecRegion.out.toDispatch.wakeUpVec
  println(s"[Backend] sizes of IQValidNumVec: " +
    s"int(${intRegion.io.IQValidNumVec.size}), " +
    s"fp(${fpRegion.out.toDispatch.IQValidNumVec.size}), " +
    s"vec(${vecRegion.out.toDispatch.IQValidNumVec.size})"
  )
  ctrlBlock.io.toDispatch.IQValidNumVec := intRegion.io.IQValidNumVec ++ fpRegion.out.toDispatch.IQValidNumVec ++ vecRegion.out.toDispatch.IQValidNumVec
  ctrlBlock.io.toDispatch.debugIQValidNumVec.foreach(_ := intRegion.io.debugIQValidNumVec.get ++
    fpRegion.out.toDispatch.debugIQValidNumVec.get ++ vecRegion.out.toDispatch.debug.get.IQValidNumVec)
  ctrlBlock.io.toDispatch.debugIQEnqHasIssuedVec.foreach(_ := intRegion.io.debugIQEnqHasIssuedVec.get ++
    fpRegion.out.toDispatch.debugIQEnqHasIssuedVec.get ++ vecRegion.out.toDispatch.debug.get.IQEnqHasIssuedVec)
  ctrlBlock.io.toDispatch.ldCancel := io.mem.ldCancel
  // Todo: when add cross domain wake up, it is necessary to add assertions that fp and vec do not have 0 lat fu.
  ctrlBlock.io.toDispatch.og0Cancel := intRegion.io.og0Cancel
  ctrlBlock.io.toDispatch.wbPregsInt.zip(intRegion.io.toIntPreg).map(x => {
    x._1.valid := x._2.wen && x._2.rfWen
    x._1.bits := x._2.pdest
  })
  ctrlBlock.io.toDispatch.wbPregsFp.zip(fpRegion.out.fpWb).map(x => {
    x._1.valid := x._2.wen && x._2.wen
    x._1.bits := x._2.pdest
  })
  ctrlBlock.io.toDispatch.wbPregsV0.zip(vecRegion.out.v0Wb).map(x => {
    x._1.valid := x._2.wen
    x._1.bits := x._2.pdest
  })
  ctrlBlock.io.toDispatch.wbPregsVl.zip(vecRegion.out.vlWb0WakeUp).map(x => {
    x._1.valid := x._2.wen
    x._1.bits := x._2.pdest
  })
  ctrlBlock.io.toDispatch.vlWriteBackInfo.vlFromIntIsVlmax := vlFromIntIsVlmax
  ctrlBlock.io.csrCtrl <> intRegion.io.csrio.get.customCtrl
  private val csr2rob = ctrlBlock.io.robio.csr.csr2rob
  csr2rob.interruptState := csrio.interruptState
  csr2rob.trapTarget := csrio.trapTarget
  csr2rob.wfiEvent := csrio.wfiEvent
  csr2rob.criticalErrorState := csrio.criticalErrorState
  ctrlBlock.io.icountResponse := csrio.icountResponse
  csrio.icountEvent <> ctrlBlock.io.icountEvent
  ctrlBlock.io.robio.lsTopdownInfo <> io.mem.lsTopdownInfo
  ctrlBlock.io.robio.debug_ls <> io.mem.debugLS
  ctrlBlock.io.debugEnqLsq.canAccept := io.mem.lsqEnqIO.canAccept
  ctrlBlock.io.debugEnqLsq.recoverStall := io.mem.lsqEnqIO.recoverStall
  ctrlBlock.io.debugEnqLsq.resp := io.mem.lsqEnqIO.resp
  ctrlBlock.io.debugEnqLsq.req := ctrlBlock.io.toMem.lsqEnqIO.req
  ctrlBlock.io.debugEnqLsq.needAlloc := ctrlBlock.io.toMem.lsqEnqIO.needAlloc
  ctrlBlock.io.debugEnqLsq.iqAccept := ctrlBlock.io.toMem.lsqEnqIO.iqAccept
  ctrlBlock.io.fromVecExcpMod.busy := vecExcpMod.o.status.busy

  intRegion.io.hartId := io.fromTop.hartId
  intRegion.io.flush := ctrlBlock.io.toIssueBlock.flush
  intRegion.io.lrqCreditUpdate.get := io.mem.lrqCreditUpdate
  intRegion.io.robHeadPtr.get := io.mem.robLsqIO.pendingPtr
  intRegion.io.fromDispatch.flatten.zip(ctrlBlock.io.toIssueBlock.intUops).map { case (sink, source) => {
    sink.valid := source.valid
    connectSamePort(sink.bits, source.bits)
    source.ready := sink.ready
    // numSrc are different
    sink.bits.srcType.zip(source.bits.srcType).map(x => x._1 := x._2)
    sink.bits.psrc.zip(source.bits.psrc).map(x => x._1 := x._2)
    sink.bits.srcState.zip(source.bits.srcState).map(x => x._1 := x._2)
    sink.bits.psrcV0.foreach(_ := source.bits.psrcV0)
    sink.bits.srcStateV0.foreach(_ := source.bits.srcStateV0)
    // only the IQ contains VSET uop will use psrcVl and srcStateVl
    sink.bits.psrcVl.foreach(_ := source.bits.psrcVl)
    sink.bits.srcStateVl.foreach(_ := source.bits.srcStateVl)
    sink.bits.srcLoadDependency.zip(source.bits.srcLoadDependency).map(x => x._1 := x._2)
    sink.bits.pdestVl.foreach(_ := source.bits.pdestVl)
    sink.bits.oldVType.foreach(_ := source.bits.oldVType)
  }}
  println(s"[Backend] intRegion.io.memIntWriteback.get.size = ${intRegion.io.memIntWriteback.get.size}")

  intRegion.io.memIntWriteback.get.zip(io.mem.intWriteback).foreach { case (sinkWriteback, sourceWriteback) =>
    sinkWriteback.zip(sourceWriteback).foreach { case (sink, source) =>
      sink.valid := source.toRob.valid
      sink.bits := source.toNewExuOutputBundle()
    }
  }
  val lduWriteback = io.mem.intWriteback.flatten.filter(_.params.hasLoadFu)
  fpRegion.in.fromIntRegion.fpWbNext.flatten.tail.zip(lduWriteback).map { case (sink, source) =>
    sink.wen := source.toFpRf.get.valid
    sink.pdest := source.toFpRf.get.bits.pdest
    sink.data := source.toFpRf.get.bits.data
  }
  fpRegion.in.fromIntRegion.fpWbNext.flatten.zip(intRegion.io.exuOut.flatten.filter(_.bits.toFpRf.nonEmpty)).foreach { case (sink, source) =>
    sink.wen := source.bits.toFpRf.get.valid
    sink.data := source.bits.toFpRf.get.bits
    sink.pdest := source.bits.pdest
  }
  fpRegion.in.fromIntRegion.busyTableI2F := intRegion.io.cross.busyTableI2F.get
  intRegion.io.wakeUpFromFp.get.zip(fpRegion.out.toDispatch.wakeUpFp).zip(fpRegion.out.toDispatch.wakeUpFpIs1Lat).map{ case((sink, source), is1Lat) =>
    sink.valid := source.wen
    sink.bits := 0.U.asTypeOf(sink.bits)
    sink.bits.is0Lat := is1Lat
    sink.bits.fpWen := source.wen
    sink.bits.pdest := source.pdest
  }
  intRegion.io.wakeupFromF2I.foreach( x => {
      x.valid := fpRegion.out.toIntRegion.wakeupF2I.wen
      x.bits := 0.U.asTypeOf(x.bits)
      x.bits.is0Lat := false.B
      x.bits.rfWen := fpRegion.out.toIntRegion.wakeupF2I.wen
      x.bits.pdest := fpRegion.out.toIntRegion.wakeupF2I.pdest
    }
  )
  // fpRegion need load and i2f's wakeup
  fpRegion.in.fromIntRegion.wakeupFromI2F.wen := intRegion.io.cross.I2FWakeupOut.get.valid && intRegion.io.cross.I2FWakeupOut.get.bits.fpWen
  fpRegion.in.fromIntRegion.wakeupFromI2F.pdest := intRegion.io.cross.I2FWakeupOut.get.bits.pdest
  fpRegion.in.fromIntRegion.wakeupFromI2F.delay := 0.U
  intRegion.io.wakeupFromLDU.foreach(x => x := io.mem.wakeup)
  intRegion.io.wakeupToLRQ.foreach(x => io.mem.wakeupToLRQ.zip(x.flatten).foreach { case (sink, source) => sink := source })
  intRegion.io.wakeupToLRQCancel.foreach(x => io.mem.wakeupToLRQCancel.zip(x.flatten).foreach { case (sink, source) => sink := source })
  intRegion.io.staFeedback.  foreach(x => x := io.mem.staIqFeedback)
  intRegion.io.stdFeedback.  foreach(x => x := io.mem.stdIqFeedback)
  intRegion.io.ldCancel := io.mem.ldCancel
  intRegion.io.vlWriteBackInfoIn := 0.U.asTypeOf(intRegion.io.vlWriteBackInfoIn)
  val regions = Seq(intRegion)
  regions.map{ case x =>
    x.io.fromIntWb := 0.U.asTypeOf(x.io.fromIntWb)
    x.io.fromFpWb := 0.U.asTypeOf(x.io.fromFpWb)
    x.io.fromVfWb := 0.U.asTypeOf(x.io.fromVfWb)
    x.io.fromV0Wb := 0.U.asTypeOf(x.io.fromV0Wb)
    x.io.fromVlWb := 0.U.asTypeOf(x.io.fromVlWb)
  }
  intRegion.io.fromIntWb := intRegion.io.toIntPreg
  fpRegion.in.fromTop.hartId := io.fromTop.hartId
  fpRegion.in.flush := ctrlBlock.io.toIssueBlock.flush
  fpRegion.in.fromDispatch.uops.flatten
    .lazyZip(fpRegion.out.toDispatch.canAccept.flatten)
    .lazyZip(ctrlBlock.io.toIssueBlock.fpUops)
    .foreach {
      case (sink: ValidIO[VecIssueQueue.Enq], sinkCanAccept: Bool, source: DecoupledIO[DispatchOutUop]) =>
        sink.valid := source.valid
        sink.bits.fromDispatchOutUop(source.bits)
        source.ready := sinkCanAccept
    }
  fpRegion.in.fromMem.ldCancel := io.mem.ldCancel

  // for fast wakeup data
  intRegion.io.intSchdBusyTable := intRegion.io.wbFuBusyTableWriteOut
  intRegion.io.fpSchdBusyTable := 0.U.asTypeOf(intRegion.io.fpSchdBusyTable)
  intRegion.io.vfSchdBusyTable := 0.U.asTypeOf(intRegion.io.vfSchdBusyTable)


  val intRegionExuOutWriteFp = intRegion.io.exuOut.flatten.filter(_.bits.params.writeFpRf)
  fpRegion.in.fromIntRegion.fpWbNext.flatten lazyZip intRegionExuOutWriteFp foreach {
    case (sink, source) =>
      sink.wen := source.bits.toFpRf.get.valid
      sink.pdest := source.bits.pdest
      sink.data := source.bits.toFpRf.get.bits
  }
  val memFpWbM3Wakeup = io.mem.wakeup
  fpRegion.in.fromIntRegion.fpWbM3Wakeup.tail.zipWithIndex.foreach {
    case (sink, idx) =>
      sink.wen := memFpWbM3Wakeup(idx).valid && memFpWbM3Wakeup(idx).bits.fpWen
      sink.pdest := memFpWbM3Wakeup(idx).bits.pdest
      sink.loadDependency.zipWithIndex.foreach{ case (sink, loadIdx) =>
        if (idx == loadIdx) sink := 1.U
        else sink := 0.U
      }
  }
  // TODO
  fpRegion.in.fromIntRegion.fpWbM3Wakeup.head.wen := intRegion.io.cross.I2FWakeupOut.get.valid && intRegion.io.cross.I2FWakeupOut.get.bits.fpWen
  fpRegion.in.fromIntRegion.fpWbM3Wakeup.head.pdest := intRegion.io.cross.I2FWakeupOut.get.bits.pdest
  fpRegion.in.fromIntRegion.fpWbM3Wakeup.head.loadDependency := 0.U.asTypeOf(fpRegion.in.fromIntRegion.fpWbM3Wakeup.head.loadDependency)
  fpRegion.in.fromIntRegion.loadFpWbM4Wakeup.zip(intRegion.io.loadFpWbM4Wakeup.get).foreach {
    case (sink, source) =>
      sink.valid := source.valid
      sink.bits := source.bits
  }
  fpRegion.fromIntIQ <> intRegion.io.intIQOut.get
  fpRegion.in.fromIntRegion.fromIntIQDeqOg1Payload <> intRegion.io.intIQDeqOg1PayloadOut.get
  fpRegion.in.fromVecRegion := vecRegion.out.toFltRegion
  intRegion.io.cross.F2IDataIn.get.valid := fpRegion.out.toIntRegion.intWbNext.head.head.wen
  intRegion.io.cross.F2IDataIn.get.pdest := fpRegion.out.toIntRegion.intWbNext.head.head.pdest
  intRegion.io.cross.F2IDataIn.get.data := fpRegion.out.toIntRegion.intWbNext.head.head.data
  intRegion.io.cross.busyTableF2I.get := fpRegion.out.toIntRegion.busyTableF2I
  intRegion.io.og0CancelForStdFromFltRegion.get := fpRegion.out.toIntRegion.og0CancelForStd
  intRegion.io.fromFpExu.get := fpRegion.out.toIntRegion.fpExuOut
  intRegion.io.fromFpExuBlockOut.get.flatten.zip(fpRegion.out.toIntRegion.fpExuOut.flatten).foreach{ case (sink, source) =>
    sink.valid := source.valid
    sink.bits := source.bits
  }
  intRegion.io.fromVecExu.get := 0.U.asTypeOf(intRegion.io.fromVecExu.get)
  intRegion.io.fpRfRdataIn.get := fpRegion.out.toIntRegion.fpRfRdataOut
  intRegion.io.fromFpIQ.get.flatten.foreach { case x =>
    x.valid := false.B
    x.bits := 0.U.asTypeOf(x.bits)
  }
  intRegion.io.fromFpIQDeqOg1Payload.get.flatten.foreach { case x =>
    x := 0.U.asTypeOf(x)
  }
  intRegion.io.fromVecIQDeqOg1Payload.get.flatten.foreach { case x =>
    x := 0.U.asTypeOf(x)
  }

  /**
   *  Connection of [[vecRegion]] begin
   */

  vecRegion.in.fromTop.hartId := io.fromTop.hartId
  vecRegion.in.flush := ctrlBlock.io.toIssueBlock.flush
  vecRegion.in.fromDispatch.uops.flatten
    .lazyZip(vecRegion.out.toDispatch.canAccept.flatten)
    .lazyZip(ctrlBlock.io.toIssueBlock.vfUops)
    .foreach {
      case (sink: ValidIO[VecIssueQueue.Enq], sinkCanAccept: Bool, source: DecoupledIO[DispatchOutUop]) =>
        sink.valid := source.valid
        sink.bits.fromDispatchOutUop(source.bits)
        source.ready := sinkCanAccept
    }
  require(
    vecRegion.in.fromIntRegion.vstdUops.flatten.size == vecRegion.out.toIntRegion.vstdCanAccept.flatten.size &&
      vecRegion.out.toIntRegion.vstdCanAccept.flatten.size == intRegion.io.toVecRegionVStd.get.flatten.size,
    s"vecRegion vstd ports: in=${vecRegion.in.fromIntRegion.vstdUops.flatten.size}, " +
      s"canAccept=${vecRegion.out.toIntRegion.vstdCanAccept.flatten.size}, " +
      s"intRegion=${intRegion.io.toVecRegionVStd.get.flatten.size}"
  )
  vecRegion.in.fromIntRegion.vstdUops.flatten
    .lazyZip(vecRegion.out.toIntRegion.vstdCanAccept.flatten)
    .lazyZip(intRegion.io.toVecRegionVStd.get.flatten)
    .foreach {
      case (sink: ValidIO[VecIssueQueue.Enq], sinkCanAccept: Bool, source: DecoupledIO[RegionInUop]) =>
        sink.valid := source.valid
        sink.bits.fromRegionInUop(source.bits)
        source.ready := sinkCanAccept
    }
  vecRegion.in.fromIntRegion.gpWbWakeUp zip intRegion.io.exuOut.flatten.filter(_.bits.toIntRf.nonEmpty) foreach {
    case (sink: VecIssueQueue.WakeUpBundle, source: ValidIO[NewExuOutput]) =>
      sink.wen := source.valid && source.bits.toIntRf.get.valid
      sink.pdest := source.bits.pdest
      sink.delay := 0.U // Todo
  }
  vecRegion.in.fromIntRegion.vlWb0Next zip intRegion.io.exuOut.flatten.filter(_.bits.toVlRf.nonEmpty) foreach {
    case (sink: Exu.ToRf, source: ValidIO[NewExuOutput]) =>
      sink.wen := source.valid && source.bits.toVlRf.get.valid
      sink.pdest := source.bits.pdestVl.get
      sink.data := source.bits.toVlRf.get.bits
  }
  vecRegion.in.fromIntRegion.is0GpRdDataFail.foreach(_.foreach(_.foreach(_ := false.B))) // Todo: vec read gp
  vecRegion.in.fromIntRegion.is1GpRdDataNext.foreach(_.foreach(_.foreach(_ := 0.U))) // Todo: vec read gp

  vecRegion.in.fromFltRegion := fpRegion.out.toVecRegion

  vecRegion.in.fromMem.vldS3VpWbNext.flatten lazyZip io.mem.vecWriteback.flatten foreach {
    case (sink: Exu.ToRf, source: NewExuOutput) =>
      sink.wen := source.toVecRf.map(_.valid).getOrElse(false.B)
      sink.pdest := source.pdest
      sink.data := source.toVecRf.map(_.bits).getOrElse(0.U)
  }
  vecRegion.in.fromMem.vldS3RobWb.flatten zip io.mem.vecWriteback.flatten foreach {
    case (sink: ValidIO[Exu.ToRob], source: NewExuOutput) =>
      sink.valid := source.toRob.valid
      sink.bits.fromOldExuOutput(source)
  }

  vecRegion.in.fromMem.v0Wb.flatten lazyZip io.mem.vecWriteback.flatten foreach {
    case (sink, source) =>
      sink.wen := source.toV0Rf.map(_.valid).getOrElse(false.B)
      sink.pdest := source.pdest
      sink.data := source.toV0Rf.map(_.bits).getOrElse(0.U)
  }

  vecRegion.in.fromMem.vldS3WakeUp := io.mem.vldS3WakeUp

  vecRegion.in.fromVecExcpMod.r := vecExcpMod.o.toVPRF.r
  vecRegion.in.fromVecExcpMod.w := vecExcpMod.o.toVPRF.w

  vecRegion.in.fromCSR.frm := csrio.fpu.frm
  vecRegion.in.fromCSR.vxrm := csrio.vpu.vxrm

  vecRegion.in.vlWb0WakeUp := vecRegion.out.vlWb0WakeUp

  /**
   * Connection of [[vecRegion]] end
   */

  ctrlBlock.io.toDataPath.pcToDataPathIO <> intRegion.io.fromPcTargetMem.get

  csrin.hartId := io.fromTop.hartId
  csrin.msiInfo.valid := RegNext(io.fromTop.msiInfo.valid)
  csrin.msiInfo.bits := RegEnable(io.fromTop.msiInfo.bits, io.fromTop.msiInfo.valid)
  csrin.teemsiInfo zip io.fromTop.teemsiInfo foreach { case (csrin_teemsiInfo, fromTop_teemsiInfo) =>
    csrin_teemsiInfo.valid := RegNext(fromTop_teemsiInfo.valid)
    csrin_teemsiInfo.bits := RegEnable(fromTop_teemsiInfo.bits, fromTop_teemsiInfo.valid)
  }
  csrin.clintTime.valid := RegNext(io.fromTop.clintTime.valid)
  csrin.clintTime.bits := RegEnable(io.fromTop.clintTime.bits, io.fromTop.clintTime.valid)
  csrin.l2FlushDone := RegNext(io.fromTop.l2FlushDone)
  csrin.reset_mtvec.foreach(_ := io.fromTop.reset_mtvec.get)
  csrin.trapInstInfo := ctrlBlock.io.toCSR.trapInstInfo
  csrin.fromVecExcpMod.busy := vecExcpMod.o.status.busy
  csrin.criticalErrorState := backendCriticalError

  csrio.hartId := io.fromTop.hartId
  private val rob2csr = ctrlBlock.io.robio.csr.rob2csr
  csrio.fpu.fflags := rob2csr.fflags
  csrio.fpu.isIllegal := false.B // Todo: remove it
  csrio.fpu.dirtyFs := rob2csr.dirtyFs
  csrio.vpu <> WireDefault(0.U.asTypeOf(csrio.vpu)) // Todo

  val fromIntExuVsetVType = intRegion.io.vtype.getOrElse(0.U.asTypeOf((Valid(new VType))))
  val fromVsetVType = fromIntExuVsetVType.bits
  val vsetvlVType = RegEnable(fromVsetVType, 0.U.asTypeOf(new VType), fromIntExuVsetVType.valid)
  ctrlBlock.io.toDecode.vsetvlVType := vsetvlVType

  val commitVType = ctrlBlock.io.robio.commitVType.vtype
  val hasVsetvl = ctrlBlock.io.robio.commitVType.hasVsetvl
  val vtype = VType.toVtypeStruct(Mux(hasVsetvl, vsetvlVType, commitVType.bits)).asUInt

  csrio.vpu.setVxsat := rob2csr.vxsat
  csrio.vpu.setVstart := rob2csr.vstart
  ctrlBlock.io.toDecode.vstart := csrio.vpu.vstart
  //Todo here need change design
  csrio.vpu.setVtype.valid := commitVType.valid
  csrio.vpu.setVtype.bits := ZeroExt(vtype, XLEN)

  // Keep the shadow RAT and its consumers together: a layer cannot drive VL back into the design.
  if (params.basicDebugEn) utility.VerificationLayers.diff {
    import difftest._
    import utility.VerificationLayers.{sample => observe}
    val rat = utility.VerificationLayers.elideNestedLayers { Module(new rob.DiffRatStateBuffer) }
    ctrlBlock.connectDiffRat(rat.in)
    val state = rat.out.diffRat
    if (env.AlwaysBasicDiff || env.EnableDifftest) {
      // Match the two-cycle delay of the physical register files.
      val intRat = DifftestModule(new DiffArchIntRenameTable(IntPhyRegs), delay = 2)
      intRat.coreid := io.fromTop.hartId
      intRat.value := state.intRat
      val fpRat = DifftestModule(new DiffArchFpRenameTable(FpPhyRegs), delay = 2)
      fpRat.coreid := io.fromTop.hartId
      fpRat.value := state.fpRat
      // Each 128-bit physical vector register maps to two 64-bit DiffTest entries.
      val vecRat = DifftestModule(new DiffArchVecRenameTable(VLEN / 64 * VfPhyRegs), delay = 2)
      vecRat.coreid := io.fromTop.hartId
      vecRat.value := VecInit(state.vecRat.flatMap { r =>
        val lo = (r << 1).asUInt
        Seq(lo, lo + 1.U)
      })

      val retirement = observe(ctrlBlock.diffRetirement)
      val sample = observe(intRegion.exuBlock.diffCsr.diffTrap.get)
      val event = withClockAndReset(sample.csrClock, sample.csrReset) {
        sample.publish(retirement.release)
      }
      withClockAndReset(ctrlBlock.clock, ctrlBlock.reset) {
        retirement.check(event)
      }

      // Delay only VL; the other CSR fields are already aligned.
      val vecCSR = DifftestModule(new DiffVecCSRState)
      vecCSR := sample.vecCSR
      val vlValues = observe(vecRegion.vlDiffReadData.get)
      val vl = vlValues(state.vlRat.head(VlPhyRegIdxWidth - 1, 0))
      vecCSR.vl := DelayN(vl, 2)
    }
  }

  csrio.vpu.dirtyVs := rob2csr.dirtyVs
  csrio.exception := ctrlBlock.io.robio.exception
  csrio.robDeqPtr := ctrlBlock.io.robio.robDeqPtr
  csrio.memExceptionVAddr := io.mem.exceptionAddr.vaddr
  csrio.memExceptionGPAddr := io.mem.exceptionAddr.gpaddr
  csrio.memExceptionIsForVSnonLeafPTE := io.mem.exceptionAddr.isForVSnonLeafPTE
  csrio.externalInterrupt := RegNext(io.fromTop.externalInterrupt)
  csrio.perf <> io.perf
  csrio.perf.retiredInstr := rob2csr.perfinfo.retiredInstr
  private val fenceio = intRegion.io.fenceio.get
  io.fenceio <> fenceio

  intRegion.io.frm := csrio.fpu.frm
  intRegion.io.vxrm := csrio.vpu.vxrm
  fpRegion.in.fromCSR.frm := csrio.fpu.frm

  vecExcpMod.i.fromExceptionGen := ctrlBlock.io.toVecExcpMod.excpInfo
  vecExcpMod.i.fromRab.logicPhyRegMap := ctrlBlock.io.toVecExcpMod.logicPhyRegMap
  vecExcpMod.i.fromRat := ctrlBlock.io.toVecExcpMod.ratOldPest
  vecExcpMod.i.fromVprf := vecRegion.out.toVecExcpMod

  io.mem.redirect := ctrlBlock.io.redirect
  io.mem.intIssue.flatten.zip(intRegion.io.toMemExu.get.flatten).foreach { case (sink, source) =>
    connectExuInput(sink, source)
    val enableMdp = Constantin.createRecord("EnableMdp", true)
    sink.bits.pc.foreach(_ := source.bits.data.pc.get + (source.bits.ctrl.ftqOffset.get << instOffsetBits))
    sink.bits.loadWaitBit.foreach(_ := Mux(enableMdp, source.bits.loadWaitBit.get, false.B))
    sink.bits.waitSqIdx.foreach(_ := Mux(enableMdp, source.bits.waitSqIdx.get, 0.U.asTypeOf(new SqPtr)))
    sink.bits.storeSetHit.foreach(_ := Mux(enableMdp, source.bits.storeSetHit.get, false.B))
    sink.bits.loadWaitStrict.foreach(_ := Mux(enableMdp, source.bits.loadWaitStrict.get, false.B))
    sink.bits.ssid.foreach(_ := Mux(enableMdp, source.bits.ssid.get, 0.U(SSIDWidth.W)))
  }

  require(
    io.mem.vstdStoreData.flatten.size == vecRegion.out.toMem.vstd.flatten.size,
    s"sizes are not equal, io.mem.vstdStoreData.flatten.size = ${io.mem.vstdStoreData.flatten.size}, " +
      s"vecRegion.out.toMem.vstd.flatten.size = ${vecRegion.out.toMem.vstd.flatten.size}",
  )
  io.mem.vstdStoreData.flatten.zip(vecRegion.out.toMem.vstd.flatten).foreach {
    case (sink: ValidIO[StoreQueueDataWrite], source: ValidIO[StoreQueueDataWrite]) =>
      sink := source
  }

  io.mem.tlbCsr := csrio.tlb
  io.mem.csrCtrl := csrio.customCtrl
  io.mem.sfence := fenceio.sfence
  io.mem.isVlsException := ctrlBlock.io.robio.exception.bits.vls

  val issueSta = io.mem.intIssue.flatten.filter(_.bits.params.hasStoreAddrFu)
  val issueHya = io.mem.intIssue.flatten.filter(_.bits.params.hasHyldaFu)

  io.mem.storePcRead.zipWithIndex.foreach { case (storePcRead, i) =>
    storePcRead := ctrlBlock.io.memStPcRead(i).data
    ctrlBlock.io.memStPcRead(i).valid := issueSta(i).valid
    ctrlBlock.io.memStPcRead(i).ptr := issueSta(i).bits.ftqIdx.get
    ctrlBlock.io.memStPcRead(i).offset := issueSta(i).bits.ftqOffset.get
  }

  io.mem.hyuPcRead.zipWithIndex.foreach( { case (hyuPcRead, i) =>
    hyuPcRead := ctrlBlock.io.memHyPcRead(i).data
    ctrlBlock.io.memHyPcRead(i).valid := issueHya(i).valid
    ctrlBlock.io.memHyPcRead(i).ptr := issueHya(i).bits.ftqIdx.get
    ctrlBlock.io.memHyPcRead(i).offset := issueHya(i).bits.ftqOffset.get
  })

  ctrlBlock.io.robio.robHeadLsIssue := io.mem.intIssue.flatten.map(deq =>
    deq.fire && deq.bits.robIdx === ctrlBlock.io.robio.robDeqPtr
  ).reduce(_ || _)
  ctrlBlock.io.robio.topdownIQInfoVec.foreach { iqInfo =>
    val source = intRegion.io.topdownIQInfoVec.get ++ fpRegion.out.topdownIQInfoVec.get
    require(iqInfo.size == source.size, s"ROB TopDown IQ entries: ${iqInfo.size}, Int + FP entries: ${source.size}")
    iqInfo := source
  }

  // mem io
  io.mem.robLsqIO <> ctrlBlock.io.robio.lsq
  io.mem.storeDebugInfo <> ctrlBlock.io.robio.storeDebugInfo

  io.frontendSfence := fenceio.sfence
  io.frontendTlbCsr := csrio.tlb
  io.frontendCsrCtrl := csrio.customCtrl

  io.tlb <> csrio.tlb

  io.csrCustomCtrl := csrio.customCtrl

  io.toTop.cpuWfi := ctrlBlock.io.toTop.cpuWfi

  io.traceCoreInterface <> ctrlBlock.io.traceCoreInterface

  io.debugTopDown.fromRob := ctrlBlock.io.debugTopDown.fromRob
  ctrlBlock.io.debugTopDown.fromCore := io.debugTopDown.fromCore

  io.debugRolling := ctrlBlock.io.debugRolling

  // Top-Down
  topDownMod.io.intTopDown.uopsIssued    := intRegion.io.uopTopDown.uopsIssued
  topDownMod.io.intTopDown.uopsIssuedCnt := intRegion.io.uopTopDown.uopsIssuedCnt
  topDownMod.io.intTopDown.noStoreIssued := intRegion.io.uopTopDown.noStoreIssued
  topDownMod.io.fpTopDown.uopsIssued     := fpRegion.out.toTopDownMod.uopTopDown.uopsIssued
  topDownMod.io.fpTopDown.uopsIssuedCnt  := fpRegion.out.toTopDownMod.uopTopDown.uopsIssuedCnt
  topDownMod.io.fpTopDown.noStoreIssued  := fpRegion.out.toTopDownMod.uopTopDown.noStoreIssued
  topDownMod.io.vecTopDown.uopsIssued    := 0.U
  topDownMod.io.vecTopDown.uopsIssuedCnt := 0.U
  topDownMod.io.vecTopDown.noStoreIssued := 0.U
  topDownMod.io.topDownInfo.replayAllocate := DelayN(io.topDownInfo.replayAllocate, 2)
  topDownMod.io.topDownInfo.sqFull  := DelayN(io.topDownInfo.sqFull, 2)
  topDownMod.io.topDownInfo.sbFull  := DelayN(io.topDownInfo.sbFull, 2)
  topDownMod.io.topDownInfo.l1Miss  := RegNext(io.topDownInfo.l1Miss)
  topDownMod.io.topDownInfo.l2TopMiss.l2Miss := io.topDownInfo.l2TopMiss.l2Miss
  topDownMod.io.topDownInfo.l2TopMiss.l3Miss := io.topDownInfo.l2TopMiss.l3Miss

  private val cg = ClockGate.genTeSrc
  dontTouch(cg)
  if(hasMbist) {
    cg.cgen := io.dft.get.cgen
  } else {
    cg.cgen := false.B
  }
  // reset tree
  if (p(DebugOptionsKey).ResetGen) {
    val rightResetTree = ResetGenNode(Seq(
      ModuleNode(intRegion),
      ModuleNode(fpRegion),
      ModuleNode(topDownMod)
    ))
    val leftResetTree = ResetGenNode(Seq(
      ModuleNode(vecRegion),
      ModuleNode(vecExcpMod),
      ResetGenNode(Seq(
        ModuleNode(ctrlBlock),
        // ResetGenNode(Seq(
          CellNode(io.frontendReset)
        // ))
      ))
    ))
    ResetGen(leftResetTree, reset, sim = false, io.dft_reset)
    ResetGen(rightResetTree, reset, sim = false, io.dft_reset)
  } else {
    io.frontendReset := DontCare
  }

  // TODO fix perf events and topDown
  val pfevent = Module(new PFEvent)
  pfevent.io.distributeCsr := RegNext(csrio.customCtrl.distributeCsr)
  val csrevents = pfevent.io.hpmevent.slice(8,16)

  val ctrlBlockPerf    = ctrlBlock.getPerfEvents

  val topDownPerf = topDownMod.getPerfEvents

  XSPerfAccumulate("cpu_cycle", true.B)
  XSPerfAccumulate("ref_cpu_cycle", io.fromTop.clintTime.valid)

  val perfBackend  = Seq(
    ("cpu_cycle",     true.B),
    ("ref_cpu_cycle", io.fromTop.clintTime.valid)
  )
  // let index = 0 be no event
  val allPerfEvents = Seq(("noEvent", 0.U)) ++ ctrlBlockPerf ++ topDownPerf ++ perfBackend


  if (printEventCoding) {
    for (((name, inc), i) <- allPerfEvents.zipWithIndex) {
      println("backend perfEvents Set", name, inc, i)
    }
  }

  val allPerfInc = allPerfEvents.map(_._2.asTypeOf(new PerfEvent))
  val perfEvents = HPerfMonitor(csrevents, allPerfInc).getPerfEvents
  csrio.perf.perfEventsBackend := VecInit(perfEvents.map(_._2.asTypeOf(new PerfEvent)))

  val ctrlBlockError = ctrlBlock.getCriticalErrors
  val intExuBlockError = intRegion.getCriticalErrors
  val criticalErrors = ctrlBlockError ++ intExuBlockError

  for (((name, error), _) <- criticalErrors.zipWithIndex) {
    println(s"[Backend] critical error: $name \n")
  }

  // expand to collect frontend/memblock/L2 critical errors
  backendCriticalError := criticalErrors.map(_._2).reduce(_ || _)

  io.toTop.cpuCriticalError := csrio.criticalErrorState
  io.toTop.msiAck := csrio.msiAck
  io.toTop.teemsiAck zip csrio.teemsiAck foreach { case (toTop_teemsiAck, csrio_teemsiAck) =>
    toTop_teemsiAck := csrio_teemsiAck
  }
}

class BackendMemIO(implicit p: Parameters, params: BackendParams) extends XSBundle {
  // Since fast load replay always use load unit 0, Backend flips two load port to avoid conflicts
  val flippedLda = true
  // params alias
  private val LoadQueueSize = VirtualLoadQueueSize
  private val intSchdParams = params.intSchdParams.get
  private val vecSchdParams = params.vecSchdParams.get
  // In/Out // Todo: split it into one-direction bundle
  val lsqEnqIO = Flipped(new LsqEnqIO)
  val robLsqIO = new RobLsqIO
  val staIqFeedback = Vec(params.StaCnt, Flipped(new MemRSFeedbackIO))
  val stdIqFeedback = Vec(params.StdCnt, Flipped(new MemRSFeedbackIO))
  val hyuIqFeedback = Vec(params.HyuCnt, Flipped(new MemRSFeedbackIO))
  val ldCancel = Vec(params.LdExuCnt, Input(new LoadCancelIO))
  val wakeup = Vec(params.LdExuCnt, Flipped(Valid(new MemWakeUpBundle)))
  val vldS3WakeUp = Vec(params.LdExuCnt, Flipped(new VecIssueQueue.WakeUpBundle(params.vpPregParams)))
  val storePcRead = Vec(params.StaCnt, Output(UInt(VAddrBits.W)))
  val hyuPcRead = Vec(params.HyuCnt, Output(UInt(VAddrBits.W)))
  // Input
  val intWriteback: MixedVec[MixedVec[MemWriteBack]] =
    Flipped(intSchdParams.genMemWriteBackBundle)
  val vecWriteback: MixedVec[MixedVec[NewExuOutput]] = Flipped(
    params.genNewExuOutputBundle(
      identity,
      exu => exu.writeVecRf && exu.hasMemAddrFu,
      Seq(VecData(), V0Data()),
    )
  )
  val stIn = Input(Vec(params.StaExuCnt, ValidIO(new StoreUnitToLFST)))

  val memoryViolation = Flipped(ValidIO(new Redirect))
  val mdpTrain        = Flipped(ValidIO(new Redirect))
  val exceptionAddr = Input(new Bundle {
    val vaddr = UInt(XLEN.W)
    val gpaddr = UInt(XLEN.W)
    val isForVSnonLeafPTE = Bool()
  })

  val toLsqEnqCtrl = Flipped(new ToLsqEnqCtrl(params.hasStoreSchd, params.hasLoadSchd))
  val sqDeqPtr = Input(new SqPtr)
  val lqDeqPtr = Input(new LqPtr)

  val lqCanAccept = Input(Bool())
  val sqCanAccept = Input(Bool())

  val stIssuePtr = Input(new SqPtr())

  val debugLS = Flipped(Output(new DebugLSIO))

  val lsTopdownInfo = Vec(params.LduCnt + params.HyuCnt, Flipped(Output(new LsTopdownInfo)))
  // Output
  val redirect = ValidIO(new Redirect)   // rob flush MemBlock

  val tlbCsr = Output(new TlbCsrBundle)
  val csrCtrl = Output(new CustomCSRCtrlIO)
  val sfence = Output(new SfenceBundle)
  val isVlsException = Output(Bool())

  val wfi = new WfiReqBundle

  val lrqCreditUpdate = Input(new LrqCreditUpdate)
  val intIssue: MixedVec[MixedVec[DecoupledIO[ExuInput]]] = intSchdParams.genExuInputBundle(DecoupledIO(_), _.hasMemFu)
  val wakeupToLRQ = Vec(params.StaCnt + params.StdCnt, ValidIO(new IssueQueueLRQWakeUpBundle))
  val wakeupToLRQCancel = Vec(params.StaCnt + params.StdCnt, new IssueQueueLRQWakeUpCancelBundle)
  val vstdStoreData: MixedVec[MixedVec[ValidIO[StoreQueueDataWrite]]] =
    backendParams.getVecRegionParam.genExuBundle(_.hasVStd, ValidIO(new StoreQueueDataWrite))

  // store event difftest information
  val storeDebugInfo = Vec(EnsbufferWidth, new Bundle {
    val robidx = Input(new RobPtr)
    val pc     = Output(UInt(VAddrBits.W))
    val storeOffset = Option.when(env.EnableDifftest)(Output(UInt(log2Ceil(RenameWidth + 1).W)))
    val preCommit = Option.when(env.EnableDifftest)(Output(Bool()))
  })
}

class TopToBackendBundle(implicit p: Parameters) extends XSBundle with HasSoCParameter {
  val hartId            = Output(UInt(hartIdLen.W))
  val externalInterrupt = Output(new ExternalInterruptIO)
  val msiInfo           = Output(ValidIO(UInt(soc.IMSICParams.MSI_INFO_WIDTH.W)))
  val teemsiInfo        = Option.when(soc.IMSICParams.HasTEEIMSIC)(Output(ValidIO(UInt(soc.IMSICParams.MSI_INFO_WIDTH.W))))
  val clintTime         = Output(ValidIO(UInt(64.W)))
  val l2FlushDone       = Output(Bool())
  val reset_mtvec       = Option.when(enableResetMtvec)(Output(UInt(PAddrBits.W)))
}

class BackendToTopBundle(implicit p: Parameters) extends XSBundle with HasSoCParameter{
  val cpuWfi = Output(Bool())
  val cpuCriticalError = Output(Bool())
  val msiAck = Output(Bool())
  val teemsiAck = Option.when(soc.IMSICParams.HasTEEIMSIC)(Output(Bool()))
}

class BackendIO(implicit p: Parameters, params: BackendParams) extends XSBundle with HasSoCParameter {
  val fromTop = Flipped(new TopToBackendBundle)

  val toTop = new BackendToTopBundle

  val traceCoreInterface = new TraceCoreInterface(hasOffset = true)
  val fenceio = new FenceIO
  // Todo: merge these bundles into BackendFrontendIO
  val frontend = Flipped(new FrontendToCtrlIO)
  val frontendSfence = Output(new SfenceBundle)
  val frontendCsrCtrl = Output(new CustomCSRCtrlIO)
  val frontendTlbCsr = Output(new TlbCsrBundle)
  val frontendReset = Output(Reset())

  val mem = new BackendMemIO

  val perf = Input(new PerfCounterIO)

  val tlb = Output(new TlbCsrBundle)

  val csrCustomCtrl = Output(new CustomCSRCtrlIO)

  val debugTopDown = new Bundle {
    val fromRob = new RobCoreTopDownIO
    val fromCore = new CoreDispatchTopDownIO
  }
  val debugRolling = new RobDebugRollingIO
  val topDownInfo = new TopDownInfo
  val dft = Option.when(hasDFT)(Input(new SramBroadcastBundle))
  val dft_reset = Option.when(hasMbist)(Input(new DFTResetSignals()))
}
