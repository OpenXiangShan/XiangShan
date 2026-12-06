// Copyright (c) 2026 Beijing Institute of Open Source Chip (BOSC)
// Copyright (c) 2026 Institute of Computing Technology, Chinese Academy of Sciences
// SPDX-License-Identifier: MulanPSL-2.0

package xiangshan.frontend.ftq

import chisel3._
import chisel3.util._
import chisel3.simulator.EphemeralSimulator._
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import top.{ScStateTraceConfig, ScTrainingBoundaryTraceConfig}
import utility.{LogUtilsOptions, LogUtilsOptionsKey, PerfCounterOptions, PerfCounterOptionsKey, XSPerfLevel}
import xiangshan.{DebugOptionsKey, XSCoreParamsKey, XSTileKey}
import xiangshan.frontend.bpu.{BpuTrain, BranchAttribute, CompareMatrix}

/** Frozen pre-extraction cache controller, used only to prove the disabled mode
  * preserves ready/valid and every valid payload bit under identical stimuli.
  */
class LegacyFtqTrainingCache(implicit p: Parameters) extends FtqModule {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new FtqTrainingEntry))
    val out = Decoupled(new BpuTrain)
    val redirect = Input(Valid(new TrainingRedirectBoundary))
  })
  private val cache = RegInit(0.U.asTypeOf(Valid(new BpuTrain)))
  private val index = RegInit(0.U.asTypeOf(new FtqPtr))
  private val flush = io.redirect.valid && cache.valid && index > io.redirect.bits.ftqIdx
  io.in.ready := !cache.valid || io.out.fire
  when(flush) {
    cache.valid := false.B
  }.elsewhen(io.in.fire) {
    val drop = io.redirect.valid && io.in.bits.ftqIdx > io.redirect.bits.ftqIdx ||
      RegNext(io.redirect.valid) && io.in.bits.ftqIdx > RegNext(io.redirect.bits.ftqIdx)
    cache.valid := !drop
    cache.bits := io.in.bits.train
    index := io.in.bits.ftqIdx
  }.elsewhen(io.out.fire) {
    cache.valid := false.B
  }
  io.out.valid := cache.valid && !flush
  io.out.bits := cache.bits
}

class FtqTrainingBufferHarness(implicit p: Parameters) extends FtqModule {
  val io = IO(new Bundle {
    val valid = Input(Bool())
    val ptr = Input(UInt(FtqPtr.width.W))
    val flag = Input(Bool())
    val mask = Input(UInt(ResolveEntryBranchNumber.W))
    val positions = Input(Vec(ResolveEntryBranchNumber, UInt(CfiPositionWidth.W)))
    val marker = Input(UInt(64.W))
    val metaHit = Input(Bool())
    val metaPosition = Input(UInt(CfiPositionWidth.W))
    val ready = Input(Bool())
    val redirect = Input(Bool())
    val redirectPtr = Input(UInt(FtqPtr.width.W))
    val redirectFlag = Input(Bool())
    val redirectPosition = Input(UInt(CfiPositionWidth.W))
    val flushSelf = Input(Bool())
    val reuse = Input(Bool())
    val reusePtr = Input(UInt(FtqPtr.width.W))
    val reuseFlag = Input(Bool())
    val inReady = Output(Bool())
    val outValid = Output(Bool())
    val outMask = Output(UInt(ResolveEntryBranchNumber.W))
    val outMarker = Output(UInt(64.W))
    val inputRejected = Output(UInt(ResolveEntryBranchNumber.W))
    val outputRejected = Output(UInt(ResolveEntryBranchNumber.W))
    val legacyEqual = Output(Bool())
    val deliveredCandidates = Output(UInt(ResolveEntryBranchNumber.W))
    val candidateSequence = Output(UInt(64.W))
    val candidatePrediction = Output(UInt(64.W))
    val candidatePc = Output(UInt(VAddrBits.W))
  })
  private val filtered = Module(new FtqTrainingBuffer(true))
  private val disabled = Module(new FtqTrainingBuffer(false))
  private val legacy = Module(new LegacyFtqTrainingCache)
  Seq(filtered, disabled).foreach { buffer =>
    buffer.io.in.bits := 0.U.asTypeOf(buffer.io.in.bits)
    buffer.io.in.valid := io.valid
    buffer.io.in.bits.ftqIdx.value := io.ptr
    buffer.io.in.bits.ftqIdx.flag := io.flag
    buffer.io.in.bits.train.perfMeta.bpId := io.marker
    buffer.io.in.bits.train.meta.mbtb.entries.head.head.rawHit := io.metaHit
    buffer.io.in.bits.train.meta.mbtb.entries.head.head.position := io.metaPosition
    buffer.io.in.bits.train.startPcVec.foreach(_.foreach(_.addr := (0x1000 / 2).U))
    buffer.io.in.bits.train.branches.zipWithIndex.foreach { case (branch, lane) =>
      branch.valid := io.mask(lane)
      branch.bits.cfiPosition := io.positions(lane)
      branch.bits.attribute.branchType := BranchAttribute.BranchType.Conditional
      branch.bits.debug_scSeqNum.foreach(_ := io.marker + lane.U)
      branch.bits.debug_realCfiPc.foreach(_ := 0x1000.U + (io.positions(lane) << 1))
    }
    buffer.io.out.ready := io.ready
    buffer.io.redirect.valid := io.redirect
    buffer.io.redirect.bits.ftqIdx.value := io.redirectPtr
    buffer.io.redirect.bits.ftqIdx.flag := io.redirectFlag
    buffer.io.redirect.bits.position := io.redirectPosition
    buffer.io.redirect.bits.flushSelf := io.flushSelf
    buffer.io.reuse.valid := io.reuse
    buffer.io.reuse.bits.value := io.reusePtr
    buffer.io.reuse.bits.flag := io.reuseFlag
  }
  legacy.io.in.valid := io.valid
  legacy.io.in.bits := disabled.io.in.bits
  legacy.io.out.ready := io.ready
  legacy.io.redirect := disabled.io.redirect
  io.legacyEqual := legacy.io.in.ready === disabled.io.in.ready &&
    legacy.io.out.valid === disabled.io.out.valid &&
    (!legacy.io.out.valid || legacy.io.out.bits.asUInt === disabled.io.out.bits.asUInt)
  io.inReady := filtered.io.in.ready
  io.outValid := filtered.io.out.valid
  io.outMask := VecInit(filtered.io.out.bits.branches.map(_.valid)).asUInt
  io.outMarker := filtered.io.out.bits.perfMeta.bpId
  io.inputRejected := VecInit(filtered.io.trace.get.take(ResolveEntryBranchNumber).map(t =>
    t.valid && !t.bits.kept.asBool)).asUInt
  io.outputRejected := VecInit(filtered.io.trace.get.drop(ResolveEntryBranchNumber).map(t =>
    t.valid && !t.bits.kept.asBool)).asUInt
  private val deliveries = filtered.io.trace.get.drop(ResolveEntryBranchNumber)
  io.deliveredCandidates := VecInit(deliveries.map(t =>
    t.valid && t.bits.kept.asBool && t.bits.scCandidate.asBool)).asUInt
  io.candidateSequence := deliveries(1).bits.seqNum
  io.candidatePrediction := deliveries(1).bits.predictionId
  io.candidatePc := deliveries(1).bits.pc
}

/** The real resolve queue connected to the real production training buffer. */
class ResolveQueueFilteredTrainingHarness(implicit p: Parameters) extends FtqModule {
  val io = IO(new Bundle {
    val resolveValid = Input(Bool())
    val offset = Input(UInt(FetchBlockInstOffsetWidth.W))
    val mispredict = Input(Bool())
    val redirect = Input(Bool())
    val trainValid = Output(Bool())
    val trainPosition = Output(UInt(CfiPositionWidth.W))
  })
  private val queue = Module(new ResolveQueue)
  private val buffer = Module(new FtqTrainingBuffer(true))
  queue.io.backendResolve := 0.U.asTypeOf(queue.io.backendResolve)
  queue.io.ifuResolve := 0.U.asTypeOf(queue.io.ifuResolve)
  queue.io.bpuEnqueue := false.B
  queue.io.bpuEnqueuePtr := 0.U.asTypeOf(queue.io.bpuEnqueuePtr)
  queue.io.backendRedirect := io.redirect
  queue.io.backendRedirectPtr := FtqPtr(false.B, 5.U)
  private val branch = queue.io.backendResolve.head
  branch.valid := io.resolveValid
  branch.bits.ftqIdx := FtqPtr(false.B, 5.U)
  branch.bits.ftqOffset := io.offset
  branch.bits.pc.addr := (0x282152 / 2).U
  branch.bits.target.addr := (0x1000 / 2).U
  branch.bits.taken := true.B
  branch.bits.mispredict := io.mispredict
  branch.bits.attribute.branchType := BranchAttribute.BranchType.Conditional
  branch.bits.debug_isRVC.foreach(_ := true.B)
  branch.bits.debug_scSeqNum.foreach(_ := Mux(io.mispredict, 101.U, 102.U))
  buffer.io.in.valid := queue.io.bpuTrain.valid
  buffer.io.in.bits := 0.U.asTypeOf(buffer.io.in.bits)
  buffer.io.in.bits.ftqIdx := queue.io.bpuTrain.bits.ftqIdx
  buffer.io.in.bits.train.branches := queue.io.bpuTrain.bits.branches
  private val branches = queue.io.bpuTrain.bits.branches
  private val firstMask = CompareMatrix(VecInit(branches.map(_.bits.cfiPosition))).getLowerElementMask(
    VecInit(branches.map(b => b.valid && b.bits.mispredict)))
  buffer.io.in.bits.train.branches.zip(branches).zip(firstMask).foreach { case ((out, in), keep) =>
    out.valid := in.valid && keep
  }
  queue.io.bpuTrain.ready := buffer.io.in.ready
  buffer.io.out.ready := true.B
  buffer.io.redirect.valid := io.redirect
  buffer.io.redirect.bits.ftqIdx := FtqPtr(false.B, 5.U)
  buffer.io.redirect.bits.position := 12.U
  buffer.io.redirect.bits.flushSelf := false.B
  buffer.io.reuse := 0.U.asTypeOf(buffer.io.reuse)
  io.trainValid := buffer.io.out.valid
  io.trainPosition := buffer.io.out.bits.branches.head.bits.cfiPosition
}

class FtqTrainingBufferTest extends AnyFlatSpec {
  private val defaults = new ScStateTraceConfig
  private implicit val params: Parameters = defaults.alterPartial {
    case XSCoreParamsKey => defaults(XSTileKey).head
    case LogUtilsOptionsKey => LogUtilsOptions(enableDebug = false, enablePerf = false, fpgaPlatform = false)
    case PerfCounterOptionsKey => PerfCounterOptions(
      enablePerfPrint = false, enablePerfDB = false, perfLevel = XSPerfLevel.NORMAL, perfDBHartID = 0
    )
    case DebugOptionsKey => defaults(DebugOptionsKey).copy(EnablePerfDebug = false, EnableChiselDB = false)
  }

  behavior of "production FTQ training buffer"

  it should "retain native defaults and isolate the experimental configuration" in {
    assert(!defaults(XSTileKey).head.frontendParameters.ftqParameters.FilterRedirectedTraining)
    val experiment = new ScTrainingBoundaryTraceConfig
    assert(experiment(XSTileKey).head.frontendParameters.ftqParameters.FilterRedirectedTraining)
    assert(experiment(XSTileKey).head.frontendParameters.bpuParameters ==
      defaults(XSTileKey).head.frontendParameters.bpuParameters)
  }

  it should "filter both cache boundaries, preserve identities and exactly reproduce the legacy disabled controller" in {
    simulate(new FtqTrainingBufferHarness) { dut =>
      def tick(count: Int = 1): Unit = (0 until count).foreach { _ =>
        dut.io.legacyEqual.expect(true.B)
        dut.clock.step()
        dut.io.legacyEqual.expect(true.B)
      }
      def idle(): Unit = {
        dut.io.valid.poke(false.B); dut.io.ptr.poke(5.U); dut.io.flag.poke(false.B)
        dut.io.mask.poke(0.U); dut.io.marker.poke(0.U); dut.io.ready.poke(false.B)
        dut.io.metaHit.poke(false.B); dut.io.metaPosition.poke(0.U)
        dut.io.redirect.poke(false.B); dut.io.redirectPtr.poke(5.U); dut.io.redirectFlag.poke(false.B)
        dut.io.redirectPosition.poke(12.U); dut.io.flushSelf.poke(false.B)
        dut.io.reuse.poke(false.B); dut.io.reusePtr.poke(5.U); dut.io.reuseFlag.poke(false.B)
        dut.io.positions.foreach(_.poke(0.U))
      }
      def resetAll(): Unit = {
        idle(); dut.reset.poke(true.B); dut.clock.step(4); dut.reset.poke(false.B)
        tick(2); dut.io.outValid.expect(false.B); dut.io.inReady.expect(true.B)
      }
      def input(ptr: Int, positions: Seq[Int], marker: Int, flag: Boolean = false): Unit = {
        dut.io.valid.poke(true.B); dut.io.ptr.poke(ptr.U); dut.io.flag.poke(flag.B)
        dut.io.mask.poke(((1 << positions.size) - 1).U); dut.io.marker.poke(marker.U)
        dut.io.positions.zipWithIndex.foreach { case (p, i) => p.poke(positions.lift(i).getOrElse(0).U) }
      }
      def push(ptr: Int, positions: Seq[Int], marker: Int, flag: Boolean = false): Unit = {
        input(ptr, positions, marker, flag); dut.io.inReady.expect(true.B); tick(); dut.io.valid.poke(false.B)
      }
      def redirect(position: Int, flushSelf: Boolean = false, ptr: Int = 5, flag: Boolean = false): Unit = {
        dut.io.redirect.poke(true.B); dut.io.redirectPtr.poke(ptr.U); dut.io.redirectFlag.poke(flag.B)
        dut.io.redirectPosition.poke(position.U); dut.io.flushSelf.poke(flushSelf.B)
      }

      resetAll()
      push(5, Seq(3, 12, 26), 100)
      dut.io.outValid.expect(true.B); dut.io.outMask.expect(7.U)
      redirect(12); dut.io.outMask.expect(3.U); tick(); dut.io.redirect.poke(false.B)
      tick(4); dut.io.outMask.expect(3.U); dut.io.outMarker.expect(100.U)
      dut.io.ready.poke(true.B)
      input(5, Seq(26), 101)
      dut.io.outputRejected.expect(4.U); dut.io.inputRejected.expect(1.U)
      tick(); dut.io.valid.poke(false.B); dut.io.ready.poke(false.B)
      dut.io.outValid.expect(false.B); push(5, Seq(4), 102)
      dut.io.outValid.expect(true.B); dut.io.outMarker.expect(102.U)

      // Empty filtered batches must keep draining while the consumer stalls.
      resetAll(); redirect(12); tick(); dut.io.redirect.poke(false.B)
      for (delay <- Seq(0, 1, 4, 9)) {
        tick(delay); input(5, Seq(26), 110 + delay)
        dut.io.inputRejected.expect(1.U); dut.io.inReady.expect(true.B)
        tick(); dut.io.valid.poke(false.B); dut.io.outValid.expect(false.B)
      }
      push(5, Seq(3, 12), 125); dut.io.outMask.expect(3.U)

      // Slot reuse drops stale cache and same-cycle dequeue payloads, then clears
      // the cutoff even if the newly allocated FTQ has the same pointer flag.
      dut.io.reuse.poke(true.B); input(5, Seq(26), 126)
      dut.io.outValid.expect(false.B); dut.io.inReady.expect(true.B)
      dut.io.inputRejected.expect(1.U); tick()
      dut.io.reuse.poke(false.B); dut.io.valid.poke(false.B)
      push(5, Seq(26), 127); dut.io.outValid.expect(true.B); dut.io.outMarker.expect(127.U)

      // Successive redirects cannot relax an earlier cutoff or flush-self rule.
      resetAll(); push(5, Seq(4, 8, 12, 20), 130)
      redirect(12); dut.io.outMask.expect(7.U); tick()
      redirect(20); dut.io.outMask.expect(7.U); tick()
      redirect(12, flushSelf = true); dut.io.outMask.expect(3.U); tick()
      redirect(12); dut.io.outMask.expect(3.U); tick()
      redirect(8); dut.io.outMask.expect(3.U); tick()
      redirect(4, flushSelf = true); dut.io.outValid.expect(false.B); tick()
      dut.io.redirect.poke(false.B); dut.io.outValid.expect(false.B)

      // A full FTQ identity includes its flag; a different generation is allowed.
      resetAll(); redirect(12); tick(); dut.io.redirect.poke(false.B); tick(4)
      push(5, Seq(26), 140, flag = true); dut.io.outValid.expect(true.B)

      // Legacy circular pointer flushing also remains correct across wrap.
      resetAll(); push(0, Seq(3), 150, flag = true)
      redirect(12, ptr = 63); dut.io.outValid.expect(false.B); dut.io.inReady.expect(false.B)
      tick(); dut.io.redirect.poke(false.B); tick(4)
      push(62, Seq(26), 151); dut.io.outValid.expect(true.B)

      resetAll(); push(5, Seq(0), 160)
      redirect(0, flushSelf = true); dut.io.outValid.expect(false.B); tick()
      dut.io.redirect.poke(false.B); dut.io.outValid.expect(false.B)

      // Replacing an entirely masked cache with an older incoming block must
      // capture the new payload, instead of clearing its freshly assigned valid.
      resetAll(); push(5, Seq(26), 170); redirect(12); input(4, Seq(3), 171)
      dut.io.inReady.expect(true.B); tick()
      dut.io.redirect.poke(false.B); dut.io.valid.poke(false.B)
      dut.io.outValid.expect(true.B); dut.io.outMarker.expect(171.U)

      // Same-cycle replacement cannot erase a newly accepted redirect cutoff.
      resetAll(); dut.io.reuse.poke(true.B); redirect(12); tick()
      dut.io.reuse.poke(false.B); dut.io.redirect.poke(false.B)
      push(5, Seq(26), 180); dut.io.outValid.expect(false.B)
      push(5, Seq(12), 181); dut.io.outValid.expect(true.B)

      // A pointer flush wins over an otherwise available dropped cache; do not
      // acknowledge an incoming batch that the flush priority would discard.
      resetAll(); push(6, Seq(26), 190)
      dut.io.reuse.poke(true.B); dut.io.reusePtr.poke(6.U)
      redirect(12); input(4, Seq(3), 191)
      dut.io.inReady.expect(false.B); tick()
      dut.io.reuse.poke(false.B); dut.io.redirect.poke(false.B)
      dut.io.inReady.expect(true.B); tick(); dut.io.valid.poke(false.B)
      dut.io.outValid.expect(true.B); dut.io.outMarker.expect(191.U)

      // The disabled controller is checked bit-for-bit for all valid payloads,
      // including stalls, redirects, empty batches, reuse and arbitrary positions.
      resetAll()
      val random = new scala.util.Random(0x5343)
      for (cycle <- 0 until 512) {
        input(random.nextInt(64), Seq.fill(4)(random.nextInt(32)), 200 + cycle, random.nextBoolean())
        dut.io.valid.poke(random.nextBoolean().B); dut.io.ready.poke(random.nextBoolean().B)
        dut.io.mask.poke(random.nextInt(256).U)
        dut.io.redirect.poke((cycle % 13 == 0).B)
        dut.io.redirectPtr.poke(random.nextInt(64).U); dut.io.redirectFlag.poke(random.nextBoolean().B)
        dut.io.redirectPosition.poke(random.nextInt(32).U); dut.io.flushSelf.poke(random.nextBoolean().B)
        dut.io.reuse.poke((cycle % 7 == 0).B); dut.io.reusePtr.poke(random.nextInt(64).U)
        dut.io.reuseFlag.poke(random.nextBoolean().B)
        tick()
      }
    }
  }

  it should "reject all four reproduced same-FTQ suffix timings after the real resolve queue" in {
    simulate(new ResolveQueueFilteredTrainingHarness) { dut =>
      for (delay <- Seq(0, 1, 4, 9)) {
        dut.io.resolveValid.poke(false.B); dut.io.offset.poke(3.U)
        dut.io.mispredict.poke(false.B); dut.io.redirect.poke(false.B)
        dut.reset.poke(true.B); dut.clock.step(4); dut.reset.poke(false.B)
        dut.io.resolveValid.poke(true.B); dut.io.mispredict.poke(true.B); dut.clock.step()
        dut.io.resolveValid.poke(false.B); dut.clock.step()
        dut.io.trainValid.expect(true.B); dut.io.trainPosition.expect(12.U)
        dut.clock.step(); dut.io.trainValid.expect(false.B)
        dut.io.redirect.poke(true.B)
        if (delay > 0) {
          dut.clock.step(); dut.io.redirect.poke(false.B)
          if (delay > 1) dut.clock.step(delay - 1)
        }
        dut.io.resolveValid.poke(true.B); dut.io.offset.poke(17.U); dut.io.mispredict.poke(false.B)
        dut.clock.step(); dut.io.redirect.poke(false.B); dut.io.resolveValid.poke(false.B)
        dut.io.trainValid.expect(false.B)
        dut.clock.step(3); dut.io.trainValid.expect(false.B)
      }
    }
  }

  it should "emit exact candidate identities for delivered and rejected lanes" in {
    simulate(new FtqTrainingBufferHarness) { dut =>
      dut.io.valid.poke(false.B); dut.io.ptr.poke(5.U); dut.io.flag.poke(false.B)
      dut.io.mask.poke(7.U); dut.io.marker.poke(500.U)
      dut.io.metaHit.poke(true.B); dut.io.metaPosition.poke(12.U)
      dut.io.ready.poke(true.B); dut.io.redirect.poke(false.B)
      dut.io.redirectPtr.poke(5.U); dut.io.redirectFlag.poke(false.B)
      dut.io.redirectPosition.poke(8.U); dut.io.flushSelf.poke(false.B)
      dut.io.reuse.poke(false.B); dut.io.reusePtr.poke(5.U); dut.io.reuseFlag.poke(false.B)
      dut.io.positions.zipWithIndex.foreach { case (p, i) => p.poke(Seq(3, 12, 26).lift(i).getOrElse(0).U) }
      dut.reset.poke(true.B); dut.clock.step(4); dut.reset.poke(false.B)
      dut.io.valid.poke(true.B); dut.clock.step(); dut.io.valid.poke(false.B)
      dut.io.outValid.expect(true.B)
      dut.io.deliveredCandidates.expect(2.U) // Only position 12 hit the saved MBTB entry.
      dut.io.candidateSequence.expect(501.U)
      dut.io.candidatePrediction.expect(500.U)
      dut.io.candidatePc.expect(0x1018.U)
      dut.clock.step(); dut.io.outValid.expect(false.B)

      dut.io.valid.poke(true.B); dut.io.metaHit.poke(false.B)
      dut.clock.step(); dut.io.valid.poke(false.B)
      dut.io.outValid.expect(true.B); dut.io.deliveredCandidates.expect(0.U)
      dut.io.ready.poke(false.B); dut.io.redirect.poke(true.B)
      dut.io.outMask.expect(1.U) // Older position 3 survives; later two are masked.
      dut.io.ready.poke(true.B)
      dut.io.outputRejected.expect(6.U); dut.io.deliveredCandidates.expect(0.U)
      dut.clock.step(); dut.io.redirect.poke(false.B)
      dut.io.valid.poke(true.B); dut.io.mask.poke(2.U); dut.io.metaHit.poke(true.B)
      dut.io.inputRejected.expect(2.U)
      dut.clock.step(); dut.io.valid.poke(false.B)
      dut.io.outValid.expect(false.B); dut.io.deliveredCandidates.expect(0.U)
    }
  }
}
