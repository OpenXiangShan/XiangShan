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
* [1] James E. Smith, and Andrew R. Pleszkun. "[Implementation of precise interrupts in pipelined processors.]
* (https://dl.acm.org/doi/10.5555/327010.327125)" 12th Annual International Symposium on Computer Architecture (ISCA).
* 1985.
***************************************************************************************/

package xiangshan.backend.rob

import org.chipsalliance.cde.config.Parameters
import chisel3._
import chisel3.util._
import difftest._
import difftest.common._
import difftest.plugin.topdown._
import freechips.rocketchip.diplomacy.{LazyModule, LazyModuleImp}
import utility._
import utils._
import xiangshan._
import xiangshan.PerfDebugInfo
import xiangshan.backend.{BackendParams, Bundles, GPAMemEntry, RatToVecExcpMod, RegWriteFromRab, VecExcpInfo}
import xiangshan.backend.Bundles._
import xiangshan.backend.decode.isa.bitfield.XSInstBitFields
import xiangshan.backend.fu.FuType
import xiangshan.backend.fu.NewCSR.CSRBundles.InterruptState
import xiangshan.backend.fu.NewCSR.CSREvents.TargetPCBundle
import xiangshan.frontend.ftq.FtqPtr
import xiangshan.mem.{LqPtr, LsqEnqIO, SqPtr}
import xiangshan.backend.ctrlblock.{DebugLSIO, DebugLsInfo, LsTopdownInfo}
import xiangshan.backend.fu.vector.Bundles.VType
import xiangshan.backend.rename.{SnapshotGenerator, CompressType, NoCompressReason}
import xiangshan.backend.trace._
import chisel3.experimental.BundleLiterals._
import chisel3.util.experimental.decode.TruthTable
import xiangshan.TopDownCounters._
import xiangshan.backend.dispatch._
import xiangshan.backend.rob.Rob._

class Rob(params: BackendParams)(implicit p: Parameters) extends LazyModule with HasXSParameter {
  override def shouldBeInlined: Boolean = false

  lazy val module = new RobImp(this)(p, params)
}

class RobImp(override val wrapper: Rob)(implicit p: Parameters, params: BackendParams) extends LazyModuleImp(wrapper)
  with HasXSParameter with HasCircularQueuePtrHelper with HasPerfEvents with HasCriticalErrors {

  /**
   * Parameters
   */
  private val LduCnt = params.LduCnt
  private val StaCnt = params.StaCnt
  require(2 * RobCommitWidth < RobSize)

  /**
   * IO
   */
  val in = IO(new In(params))
  val out = IO(new Out(params))

  // hpm counters for performance monitoring
  override lazy val io_perf: Vec[PerfEvent] = out.perfEvents
  override lazy val io_error: Vec[Bool] = out.criticalErrors

  /**
   * ROB submodules
   */

  // Generate enqueue and dequeue pointers and track recovery walks.
  val enqPtrGenModule = Module(new RobEnqPtrWrapper)
  val deqPtrGenModule = Module(new RobDeqPtrWrapper)
  val walkStateModule = Module(new WalkStateModule)

  // Rename buffer to record the mapping from architectural to physical registers
  val rab = Module(new RenameBuffer(RabSize))
  // VType buffer to record the vector type information for each instruction
  // Seperate the vtype from rob entry to save storage because not all insts update vtype
  val vtypeBuffer = Module(new VTypeBuffer(VTypeBufferSize))
  // Collect all the exception info and report the oldest one
  val excpGen = Module(new ExceptionGen(params))

  // Snapshot to save enq pointer state for recovery speed-up
  val snapshotPtrVec = Wire(Vec(RobCommitWidth, new RobPtr))
  val snapshotGen = Module(new SnapshotGenerator(snapshotPtrVec)).suggestName("snapshots_snapshotGen")

  // flag tracker for dirtyFS and dirtyVS
  val enqFlagTracker = Module(new RobSetFlagTracker(
    width = 2, // dirtyFS and dirtyVS
    numUpdatePorts = in.enq.req.size,
    numCommitPorts = RobCommitWidth,
    orderedUpdatePorts = true
  ))

  private val writebackFflagsCandidates = (0 until in.writeback.size).filter { index =>
    in.writeback(index).bits.fflags.nonEmpty
  }
  private val writebackVxsatCandidates = (0 until in.writeback.size).filter { index =>
    in.writeback(index).bits.vxsat.nonEmpty
  }
  val fflagsWidth = in.writeback(writebackFflagsCandidates.head).bits.fflags.get.getWidth
  private val writebackFlagCandidates =
    Seq.fill(fflagsWidth)(writebackFflagsCandidates) :+ writebackVxsatCandidates
  val writebackFlagTracker = Module(new RobSetFlagTracker(
    width = fflagsWidth + 1, // fflags and vxsat
    numUpdatePorts = in.writeback.size,
    numCommitPorts = RobCommitWidth,
    candidateIndices = writebackFlagCandidates
  ))

  val commitStuckCounter = Module(new CommitStuckCounter(
    width = log2Up(maxCommitStuck),
    forceEnable = (env.EnableDifftest || env.FullBasicDiff).B
  ))

  /**
   * ROB entries
   */
  val robEntries = RegInit(VecInit.fill(RobSize)((new RobEntryBundle).Lit(_.valid -> false.B)))
  private val enqBanking = new RobBanking(RobSize, RenameWidth)
  // Per-slot functional state used by exception handling and performance
  // accounting.
  // TODO: move slotUopBuf back to RoB entries
  val slotUopBuf = Reg(Vec(RobSize, Vec(2, new RobSlotInfo)))
  // Keep fusion count outside Verification.Debug so always-on HPM counters can read it.
  val slotFusionNum = Option.when(backendParams.debugEn)(
    Reg(Vec(RobSize, Vec(2, UInt(log2Ceil(RenameWidth / 2 + 1).W))))
  )

  /**
   * ROB Pointers and Allocation
   */
  // Enqueue: consecutive allocation candidates starting at the ROB tail (enqPtr).
  val enqPtrVec = enqPtrGenModule.out.ptrVec
  val enqPtr = enqPtrVec.head

  // For each lane, advance the candidate pointer only for earlier valid first uops.
  val allocatePtrVec = VecInit((0 until RenameWidth).map { i =>
    enqPtrVec(PopCount(in.enq.req.take(i).map(req => req.valid && req.bits.firstUop)))
  })

  // Dequeue: the current commit candidates start at the ROB head (deqPtr).
  private val deqLookaheadPtrs = deqPtrGenModule.out.ptrVec
  val deqPtrVec = VecInit(deqLookaheadPtrs.take(RobCommitWidth))
  // Dequeue pointers for the next cycle after the current commit decision.
  val deqPtrVecNext = VecInit(deqPtrGenModule.out.nextPtrVec.take(RobCommitWidth))
  val deqPtr = deqPtrVec.head
  out.robDeqPtr := deqPtr

  // When enqPtr equal deqPtr, rob is empty.
  // When their value is the same but have different flag, rob is full.
  val isEmpty = enqPtr.isSameEntry(deqPtr)
  val numValidEntries = distanceBetween(enqPtr, deqPtr)

  // Walk: pointers to read entries and re-build rename mapping
  val walkLookaheadPtrs = walkStateModule.out.ptrVec
  val walkRemaining = walkStateModule.out.walkRemaining
  val walkPtrs = walkLookaheadPtrs.take(RobCommitWidth)
  val walkPtr = walkPtrs.head

  // Allocation controls.
  val allowEnqueue = RegInit(true.B)
  val allowEnqueueForDispatch = RegInit(true.B)
  val hasBlockBackward = RegInit(false.B)
  val hasWaitForward = RegInit(false.B)

  // The delayed redirect clears younger entries and invalidates the sampled window.
  private val delayedRedirect = RegNext(in.redirect.valid, false.B)

  val stateCommit = walkStateModule.out.stateCommit
  val stateWalk = walkStateModule.out.stateWalk

  /**
   * Enqueue (from dispatch)
   */

  // Dispatched uops reach the ROB one cycle after they are from dispatch stage, see CtrlBlock.
  // "canAcceptForDispatch" admits the batch at the dispatch stage.
  // "canAccept" admits the batch already at the ROB enq port.
  in.enq.canAcceptForDispatch := allowEnqueueForDispatch && !hasBlockBackward && rab.in.canEnqForDispatch &&
    vtypeBuffer.in.canEnqForDispatch && !in.fromVecExcpMod.busy
  in.enq.canAccept := allowEnqueue && !hasBlockBackward && rab.in.canEnq &&
    vtypeBuffer.in.canEnq && !in.fromVecExcpMod.busy
  in.enq.isEmpty := RegNext(isEmpty && !VecInit(in.enq.req.map(_.valid)).asUInt.orR)

  // Due to rob compression, a uop may enq rob but share an entry with other uops.
  // In other words, some uops may not allocate a new ROB entry and belong to an existing one.

  // Accepted uops: including those that continue an existing entry.
  // CtrlBlock masks the request valid bits during and immediately after a redirect.
  val enqFireVec = VecInit(in.enq.req.map(req => req.valid && in.enq.canAccept))
  // Allocated uops: only the first uop allocates an entry and supplies its entry metadata.
  val enqFirstUopFireVec = VecInit(in.enq.req.zip(enqFireVec).map { case (req, fire) =>
    fire && req.bits.firstUop
  })

  // Allocation follows the assigned pointer; other uops already carry their ROB index.
  // Compare with rob's allocate robIdx.
  // One hot that indicates which allocation port hits this entry.
  private def allocatingOHFor(entryIdx: UInt): Vec[Bool] =
    VecInit(enqFirstUopFireVec.zip(allocatePtrVec).map { case (fire, ptr) =>
      fire && ptr.value === entryIdx
    })

  // Compare with enq req's robIdx.
  // Multi-hot that means this enq req hits the given rob entry.
  private def enqUopHitsFor(entryIdx: UInt): Seq[Bool] =
    enqFireVec.zip(in.enq.req).map { case (fire, req) =>
      fire && req.bits.robIdx.value === entryIdx
    }

  // The uop that writes the rob entry.
  // Only the first uop of a batch will write the rob entry (for most fields).
  val allocatingOHByEntry = (0 until RobSize).map(i => allocatingOHFor(i.U))
  val allocatingByEntry = allocatingOHByEntry.map(_.asUInt.orR)

  // TODO: let CompressUnit generate final realDestSize for each entry
  val enqNeedWriteRFSeq = in.enq.req.map(_.bits.needEnqRab)

  // Share enqueue payload selection using a view sized for the allocation bandwidth.
  val enqBankSelectUops =
    enqBanking.bankWriteSelect(enqFirstUopFireVec.toSeq, allocatePtrVec.map(_.value), in.enq.req.map(_.bits))

  // Write the ROB entries
  for (i <- 0 until RobSize) {
    val enqOH = allocatingOHByEntry(i)
    val enqUopHitsByEntry = enqUopHitsFor(i.U)
    val enqUpdatesRealDestSizeByEntry = Mux(robEntries(i).valid, Cat(enqUopHitsByEntry).orR, allocatingByEntry(i))
    // Should not be allocated twice
    assert(PopCount(enqOH) < 2.U, s"ROB entry $i allocation lanes are not one-hot")

    val realDestEnqNum = PopCount(enqNeedWriteRFSeq.zip(enqUopHitsByEntry).map { case (needWrite, hit) =>
      needWrite && hit
    })
    when(enqUpdatesRealDestSizeByEntry) {
      robEntries(i).realDestSize := Mux(robEntries(i).valid, robEntries(i).realDestSize + realDestEnqNum, realDestEnqNum)
    }

    when(allocatingByEntry(i)) {
      robEntries(i).connectEnq(enqBankSelectUops(i))

      // uop belong to this rob entry
      val uopsBelongEntry = enqUopHitsByEntry.zip(in.enq.req.map(_.bits))
      // Select the youngest uop that hits this rob entry to update the traceBlockInPipe fields.
      val lastUop = ParallelPosteriorityMux(uopsBelongEntry)
      robEntries(i).traceBlockInPipe.itype := lastUop.traceBlockInPipe.itype
      robEntries(i).traceBlockInPipe.ilastsize := lastUop.traceBlockInPipe.ilastsize

      // Update the formerTraceBlockInPipe fields for the uop that is marked as former.
      robEntries(i).formerTraceBlockInPipe.iretire := enqBankSelectUops(i).formerTraceIretire
      // The allocating uop is in the former slot, so the selection is never empty here.
      val formerUopsBelongEntry = uopsBelongEntry.map { case (hit, uop) =>
        (hit && uop.robIdx.isFormer, uop)
      }
      val lastFormerUop = ParallelPosteriorityMux(formerUopsBelongEntry)
      robEntries(i).formerTraceBlockInPipe.itype := lastFormerUop.traceBlockInPipe.itype
      robEntries(i).formerTraceBlockInPipe.ilastsize := lastFormerUop.traceBlockInPipe.ilastsize
    }
  }

  /**
   * Dequeue for commit and recovery walk
   *
   * Commit and walk share a three-stage lookahead path.
   *
   * 1. Address selects the next commit or walk pointers and registers their binary
   *    indices. Using next pointers accounts for the current cycle's commit or walk
   *    advance without adding a recovery bubble.
   * 2. Select reads and registers 2 * RobCommitWidth consecutive ROB entries in deqCandidates.
   * 3. Consume selects RobCommitWidth entries from deqCandidates to form deqEntries.
   *
   * Timing optimizations
   * 1. Select uses registered binary indices for entry reads and writeback matching.
   *    Address keeps pointer selection and offset calculation ahead of Select.
   *    Consume uses the one-hot deqWindowOffsetOH to align the lanes.
   * 2. Select registers writeback counts and taken hits alongside the array data.
   *    Consume uses them for commit, and walk can proceed with writebacks still pending.
   *    A redirect sets the next walk base and invalidates the window sampled that cycle.
   * 3. Each Consume lane selects from RobCommitWidth + 1 consecutive candidates
   *    because the cursor can advance by 0 to RobCommitWidth entries.
   */

  /**
   * Select for walk and commit candidates
   *
   * Walk Timeline:
   * T0: Redirect blocks Consume and selects the walk start for the registered indices.
   * T1: Select reads the first walk window; delayedRedirect still blocks Consume.
   * T2: Consume can use the first group while Address prepares the next read.
   */
  // Selects walkPtr or the commit head (deqPtr) for this cycle's Select window.
  private val deqSelectWalk = walkStateModule.out.deqSelectWalk
  private val walkHasNextGroup = walkStateModule.out.walkHasNextGroup
  // Registered binary indices select entries and match delayed-forward updates in Select.
  private val deqSelectIndices = RegInit(VecInit((0 until 2 * RobCommitWidth).map(i =>
    i.U(log2Ceil(RobSize).W)
  )))

  /**
   * Delayed forward registers both slots' writeback counts and taken hits
   * with the array read. Consume uses the counts for completion and forwards
   * the youngest slot's taken hit to the trace itype. A metadataChanged hit
   * holds commit until a fresh array read captures the updated metadata.
   */
  private val deqCandidates = RegInit(VecInit.fill(2 * RobCommitWidth)(
    new DeqCandidate(in.writeback.size).Lit(_.entry.valid -> false.B)
  ))

  // Lookahead and select the entries for dequeue candidates
  for ((candidate, entryIdx) <- deqCandidates.zip(deqSelectIndices)) {
    candidate.entry := robEntries(entryIdx)
  }

  val excpWBs = in.writeback.filter(_.bits.params.needExceptionGen).toSeq
  val branchWBs = in.writeback.filter(_.bits.params.hasBrhFu).toSeq
  private val writebackNeedFlush = excpWBs.map { wb =>
    val bits = wb.bits
    bits.exceptionVec.orR || bits.flushPipe.getOrElse(false.B) || bits.replay.getOrElse(false.B)
  }

  // Update some signal like writeback counts and branch taken
  // To optimize timing, we register them and update candidate next cycle
  for ((candidate, entryIdx) <- deqCandidates.zip(deqSelectIndices)) {
    candidate.metadataChanged := metadataUpdateFor(entryIdx)
    candidate.formerWb := candidateWritebackCount(entryIdx, true.B, candidate.maxFormerWb)
    candidate.latterWb := candidateWritebackCount(entryIdx, false.B, candidate.maxLatterWb)
    candidate.formerBranchTaken := slotBranchTakenFor(entryIdx, true.B)
    candidate.latterBranchTaken := slotBranchTakenFor(entryIdx, false.B)
  }

  /**
   * Consume for commit and recovery walk
   */
  private val deqWindowValid = !delayedRedirect
  private val deqWindowOffsetOH = RegInit(1.U((RobCommitWidth + 1).W))
  // Comparing before lane alignment also handles late writebacks to a canceled (zero-count) slot.
  private val deqCandidateCompleted = deqCandidates.map { candidate =>
    val formerDone = !candidate.entry.formerNumWb.orR ||
      candidate.entry.formerNumWb === candidate.formerWb
    val latterDone = !candidate.entry.latterNumWb.orR ||
      candidate.entry.latterNumWb === candidate.latterWb
    formerDone && latterDone && !candidate.metadataChanged
  }
  val deqEntries = VecInit((0 until RobCommitWidth).map { i =>
    val deqCandidate = Mux1H(deqWindowOffsetOH, deqCandidates.slice(i, i + RobCommitWidth + 1))
    val deqEntryCompleted = Mux1H(deqWindowOffsetOH, deqCandidateCompleted.slice(i, i + RobCommitWidth + 1))
    val deqEntry = Wire(new RobCommitEntryBundle)
    deqEntry.connectCommitEntry(deqCandidate.entry, deqEntryCompleted)
    val deqBranchTaken = Mux(
      CompressType.isNORMAL(deqCandidate.entry.entryPairType),
      deqCandidate.formerBranchTaken,
      deqCandidate.latterBranchTaken
    )
    when(deqBranchTaken && Itype.isNonTaken(deqCandidate.entry.traceBlockInPipe.itype)) {
      deqEntry.traceBlockInPipe.itype := Itype.Taken
    }
    deqEntry
  })

  val commitHeadEntry = deqEntries.head
  val formerLenCommit = Wire(Vec(RobCommitWidth, UInt(log2Ceil(RenameWidth * 4 + 1).W)))

  // pipe rab commits for better timing and area
  out.rabCommits := RegNext(rab.out.commits)
  out.vlCommits := RegNext(vtypeBuffer.out.commits)

  /**
   * Writeback (from execution units)
   */

  // The entry-level trace block describes the youngest instruction in the
  // surviving compressed entry, while debug/difftest keep both slots exact.
  for (wb <- branchWBs) {
    val wbIdx = wb.bits.robIdx.value
    when(wb.valid && wb.bits.robIdx.isFormer && wb.bits.redirect.get.bits.taken &&
      Itype.isNonTaken(robEntries(wbIdx).formerTraceBlockInPipe.itype)) {
      robEntries(wbIdx).formerTraceBlockInPipe.itype := Itype.Taken
    }
  }

  /**
   * Walk when trap, branch misprediction and memory violation occur.
   */

  // when walkCanConsume, the walk is actually working
  val walkCanConsume = walkStateModule.out.walkCanConsume
  // when walkFinished, this is the last cycle or already completed.
  val walkFinished = walkStateModule.out.walkFinished

  val commitWindowValid = stateCommit && deqWindowValid
  val commitHeadValid = commitWindowValid && commitHeadEntry.valid

  /**
   * VType buffer interface
   */
  out.toDecode.walkToArchVType := vtypeBuffer.out.toDecode.walkToArchVType
  out.toDecode.commitVType := vtypeBuffer.out.toDecode.commitVType
  out.toDecode.walkVType := vtypeBuffer.out.toDecode.walkVType

  /**
   * Dispatch serialization and WFI
   */
  // Allow enqueue again once the ROB is empty.
  when(isEmpty) {
    hasBlockBackward := false.B
  }
  // Clear waitForward when any instruction commits or walks.
  when(out.commits.hasWalkInstr || out.commits.hasCommitInstr) {
    hasWaitForward := false.B
  }

  val enqUopsWithFire = enqFireVec.zip(in.enq.req.map(_.bits))
  val enqHasBlockBackward = VecInit(enqUopsWithFire.map { case (fire, uop) =>
    fire && uop.blockBackward
  }).asUInt.orR
  val enqHasWaitForward = VecInit(enqUopsWithFire.map { case (fire, uop) =>
    fire && uop.waitForward
  }).asUInt.orR

  when(enqHasBlockBackward) {
    hasBlockBackward := true.B
  }
  when(enqHasWaitForward) {
    hasWaitForward := true.B
  }

  // The wait-for-interrupt (WFI) instruction waits in the ROB until an interrupt might need servicing.
  // in.csr.wfiEvent will be asserted if the WFI can resume execution, and we change the state to s_wfi_idle.
  // It does not affect how interrupts are serviced. Note that WFI is noSpecExec and it does not trigger interrupts.
  val hasWFI = RegInit(false.B)
  val wfiSafe = out.wfi.safeFromMem && out.wfi.safeFromFrontend
  out.wfi.wfiReq := hasWFI
  out.cpuWfi := hasWFI && wfiSafe

  // WFI Timeout: 2^20 = 1M cycles
  val wfiCycles = RegInit(0.U(20.W))
  if (wfiResume) {
    when(hasWFI) {
      wfiCycles := wfiCycles + 1.U
    }.elsewhen(!hasWFI && RegNext(hasWFI)) {
      wfiCycles := 0.U
    }
  }

  // When wfi time out, clear WFI
  val wfiTimeout = wfiCycles.andR
  when(RegNext(RegNext(in.csr.wfiEvent)) || out.flushOut.valid || wfiTimeout) {
    hasWFI := false.B
  }

  // When enq has wfi ,set WFI.
  val enqHasWFI = VecInit(enqUopsWithFire.map { case (fire, uop) =>
    fire && uop.isWFI && !uop.exceptionVec.orR
  }).asUInt.orR
  when(enqHasWFI) {
    hasWFI := true.B
  }

  when(!in.wfiEnable) {
    hasWFI := false.B
  }

  /**
   * Trap: Interrupt and Exceptions
   */
  val excpState = excpGen.out.state

  // Slot-specific views of the head entry for exception and flush checks.
  val deqPtrFormer = WireInit(deqPtr).asFormer
  val deqPtrLatter = WireInit(deqPtr).asLatter

  val deqHasFlushed = RegInit(false.B)
  val formerNotFlushed = !deqPtrFormer.needFlush(in.redirect)
  val latterNotFlushed = !deqPtrLatter.needFlush(in.redirect)

  // Interrupt enable/pending signal.
  val intrState = RegNext(in.csr.interruptState, 0.U.asTypeOf(new InterruptState))
  val intrBitSetReg = intrState.interruptVec.valid
  val intrEnable = Wire(Bool())
  intrEnable := intrBitSetReg && !hasWaitForward && commitHeadEntry.interruptSafe && !deqHasFlushed

  // Exception infomation. Use the dequeue slot's info
  // TODO: move slot uop back to rob but notice the read port.
  val deqExcpIsFormer = intrEnable || commitHeadEntry.slotNeedFlush(0)
  val excpUopInfo = Mux(deqExcpIsFormer, slotUopBuf(deqPtr.value)(0), slotUopBuf(deqPtr.value)(1))
  // Select the exact slot (former/latter) that should provide exception state for the head entry.
  val deqExcpRobIdx = Mux(commitHeadEntry.slotNeedFlush(0), deqPtrFormer, deqPtrLatter)

  // Why delay one cycle?
  val commitHeadAllWritebackedReg = RegNext(commitHeadEntry.allWritebacked)
  val deqNeedFlush = (
    commitHeadEntry.slotNeedFlush(0) && formerNotFlushed ||
    commitHeadEntry.slotNeedFlush(1) &&
      CompressType.isNotNORMAL(commitHeadEntry.entryPairType) &&
      latterNotFlushed
  ) && commitHeadValid && commitHeadEntry.allWritebacked
  val deqNeedFlushAndHitExcpGenState = deqNeedFlush && excpState.valid && excpState.bits.robIdx.isSameSlot(deqExcpRobIdx)

  val excpGenStateIsExcp = excpState.bits.excpVec.orR
  val deqHasExcp = deqNeedFlushAndHitExcpGenState && excpGenStateIsExcp && commitHeadAllWritebackedReg
  val deqHasFlushPipe =
    deqNeedFlushAndHitExcpGenState && excpState.bits.flushPipe && !deqHasExcp && commitHeadAllWritebackedReg
  val deqHasReplayInst = deqNeedFlushAndHitExcpGenState && excpState.bits.replayInst

  /**
   * VLS exception
   */

  // delay 2 cycle wait excpGen out
  // vls exception can be committed only when RAB commit all its reg pairs
  // TODO: when vector is ready, check whether vls excp is needed
  val deqVlsCanCommit = RegInit(false.B)
  deqVlsCanCommit := RegNext(commitHeadAllWritebackedReg) && rab.in.status.commitEnd
  val deqIsVlsExcp = deqHasExcp && excpUopInfo.isVectorMemory && !excpState.bits.isEnqExcp
  val deqIsVlsFlushPipe = deqHasFlushPipe && excpUopInfo.isVectorMemory

  // lock at assertion of deqVlsExcpNeedCommit until condition not assert
  val deqVlsExcpLock = RegInit(false.B)
  val handleVlsExcp = deqIsVlsExcp && deqVlsCanCommit && !deqVlsExcpLock && stateCommit
  when(handleVlsExcp) {
    deqVlsExcpLock := true.B
  }.elsewhen(deqPtrVec.head =/= deqPtrVecNext.head) {
    deqVlsExcpLock := false.B
  }

  // Only assert once when deqVlsExcp occurs until condition not assert to avoid multi message passed to RAB
  val deqVlsExcpNeedCommit = RegInit(false.B)
  when (deqVlsExcpNeedCommit) {
    deqVlsExcpNeedCommit := false.B
  }.elsewhen(handleVlsExcp){
    deqVlsExcpNeedCommit := true.B
  }

  /**
   * Flush Out
   * Report flush to CtrlBlock for redirect handling
   * Flush out will return to rob cycles later.
   */
  // out.flushOut will trigger redirect at the next cycle.
  // Block any redirect or commit at the next cycle.
  val deqCanExcp = deqHasExcp && (!deqIsVlsExcp || deqVlsCanCommit)
  val deqCanFlushPipe = deqHasFlushPipe && (!deqIsVlsFlushPipe || deqVlsCanCommit)
  val lastCycleFlush = RegNext(out.flushOut.valid)

  out.flushOut.valid := stateCommit && commitHeadValid && (intrEnable || deqCanExcp || deqCanFlushPipe) && !lastCycleFlush
  out.flushOut.bits := DontCare
  val flushIsFormer = intrEnable || commitHeadEntry.slotNeedFlush(0)
  val flushBaseIsRVC = Mux(flushIsFormer, commitHeadEntry.slotHeadRvcMask(0), Mux(commitHeadEntry.predTaken, commitHeadEntry.slotHeadRvcMask(1), commitHeadEntry.slotHeadRvcMask(0)))
  out.flushOut.bits.isRVC := flushBaseIsRVC
  out.flushOut.bits.robIdx := deqPtr
  out.flushOut.bits.robIdx.isFormer := flushIsFormer
  out.flushOut.bits.ftqIdx := Mux(
    flushIsFormer,
    commitHeadEntry.ftqIdx,
    Mux(commitHeadEntry.predTaken, commitHeadEntry.ftqIdx + 1.U, commitHeadEntry.ftqIdx)
  )
  out.flushOut.bits.ftqOffset := Mux(
    flushIsFormer,
    commitHeadEntry.ftqOffset,
    Mux(
      commitHeadEntry.predTaken,
      Mux(commitHeadEntry.slotHeadRvcMask(1), 0.U.asTypeOf(commitHeadEntry.ftqOffset), 1.U.asTypeOf(commitHeadEntry.ftqOffset)),
      commitHeadEntry.ftqOffset
    )
  )
  out.flushPcInfo.formerLen := Mux(
    flushIsFormer || commitHeadEntry.predTaken,
    0.U.asTypeOf(out.flushPcInfo.formerLen),
    formerLenCommit(0)
  )
  out.flushPcInfo.flushIsRVC := Mux(flushIsFormer, commitHeadEntry.slotHeadRvcMask(0), commitHeadEntry.slotHeadRvcMask(1))
  // TODO: it could use the former instr's ftqIdx and ftqOffset to calculate the latter instr's PC
  // rather than calculate the latter instr's ftqIdx and ftqOffset which could be wrong!!!

  out.flushOut.bits.level := Mux(
    deqHasReplayInst || intrEnable || deqHasExcp,
    RedirectLevel.flush,
    RedirectLevel.flushAfter
  ) // TODO use this to implement "exception next"

  val isFlushPipe = commitHeadEntry.allWritebacked && (deqHasFlushPipe || deqHasReplayInst)
  out.flushOut.bits.interrupt := !isFlushPipe
  out.flushOut.bits.satpFlush := isFlushPipe && excpState.bits.satpFlush
  out.flushOut.bits.tracertlInfo.foreach(_ := excpUopInfo.tracertlInfo.get)

  /**
   * Exception report to csr
   * Collect exception information like gpaddr, pc, exception Num and other details.
   */
  val excpHappen = stateCommit && commitHeadValid && (intrEnable || deqCanExcp) && !lastCycleFlush
  val excpIsFormer = deqExcpIsFormer
  val trapInterrupt = Mux(intrEnable, intrState, 0.U.asTypeOf(new InterruptState))
  out.exception.valid := RegNext(excpHappen)
  // CtrlBlock reconstructs the exception PC from the FTQ.
  out.exception.bits.pc := DontCare
  out.exception.bits.gpaddr := out.readGPAMemData.gpaddr
  out.exception.bits.isForVSnonLeafPTE := out.readGPAMemData.isForVSnonLeafPTE
  out.exception.bits.isFormer := RegEnable(excpIsFormer, excpHappen)
  out.exception.bits.exceptionVec extendFrom RegEnable(excpState.bits.excpVec, excpHappen)
  out.exception.bits.satpFlushFirstFetchFault := RegEnable(excpState.bits.satpFlushFirstFetchFault && deqHasExcp, excpHappen)
  out.exception.bits.isFetchMalAddr := RegEnable(excpState.bits.isFetchMalAddr && deqHasExcp, excpHappen)
  out.exception.bits.crossPageIPFFix := RegEnable(excpState.bits.crossPageIPFFix, excpHappen)
  out.exception.bits.interruptState := RegEnable(trapInterrupt, excpHappen)
  out.exception.bits.isHls := RegEnable(excpUopInfo.isHls, excpHappen)
  out.exception.bits.vls := RegEnable(excpUopInfo.isVectorMemory, excpHappen)
  out.exception.bits.trigger := RegEnable(excpState.bits.trigger, excpHappen)
  out.exception.bits.tracertlInfo.foreach(_ := RegEnable(excpUopInfo.tracertlInfo.get, excpHappen))

  // data will be one cycle after valid
  out.readGPAMemAddr.valid := excpHappen
  out.readGPAMemAddr.bits.ftqPtr := excpState.bits.ftqPtr
  out.readGPAMemAddr.bits.ftqOffset := excpState.bits.ftqOffset
  out.readGPAMemAddr.bits.isRVC := excpState.bits.isRVC

  /**
   * When vset flushpipe, report to decode to resume vtype.
   */
  // vsetvl instruction need another one cycle to write to vtype gen
  // TODO: check whether it still works when vector is ready
  val isVsetFlushPipe = commitHeadEntry.allWritebacked && deqHasFlushed && excpState.bits.isVset
  out.toDecode.isResumeVType := vtypeBuffer.out.toDecode.isResumeVType || RegNext(isVsetFlushPipe)

  /**
   * CSR flags (fflags, dirtyFs, dirtyVs, vxsat) synchronization
   */
  val dirtyFs = enqFlagTracker.out.commitSetMask(0)
  val dirtyVs = enqFlagTracker.out.commitSetMask(1)

  // sync fflags/dirtyFs/vxsat to csr
  for(i <- 0 until fflagsWidth) {
    out.csr.fflags(i) := RegNext(writebackFlagTracker.out.commitSetMask(i), false.B)
  }
  out.csr.dirtyFs := GatedValidRegNext(dirtyFs)
  out.csr.dirtyVs := GatedValidRegNext(dirtyVs)
  out.csr.vxsat    := RegNext(writebackFlagTracker.out.commitSetMask(fflagsWidth), false.B)

  // Reset vstart if dirtyVs is set and vstart is not zero
  val resetVstart = dirtyVs && !in.vstartIsZero
  out.csr.vstart.valid := RegNext(Mux(excpHappen && deqHasExcp, excpState.bits.vstartEn, resetVstart))
  out.csr.vstart.bits := RegNext(Mux(excpHappen && deqHasExcp, excpState.bits.vstart, 0.U))

  /**
   * Vector Exception Info
   */
  val vecExcpInfo = RegInit(Valid(new VecExcpInfo).Lit(_.valid -> false.B))
  vecExcpInfo.valid := excpHappen && !intrEnable &&
    excpState.bits.vstartEn && excpState.bits.isVecLoad &&
    !excpState.bits.isEnqExcp
  when (excpHappen) {
    vecExcpInfo.bits.nf := excpState.bits.nf
    vecExcpInfo.bits.vsew := excpState.bits.vsew
    vecExcpInfo.bits.veew := excpState.bits.veew
    vecExcpInfo.bits.vlmul := excpState.bits.vlmul
    vecExcpInfo.bits.isStride := excpState.bits.isStrided
    vecExcpInfo.bits.isIndexed := excpState.bits.isIndexed
    vecExcpInfo.bits.isWhole := excpState.bits.isWhole
    vecExcpInfo.bits.isVlm := excpState.bits.isVlm
    vecExcpInfo.bits.vstart := excpState.bits.vstart
  }

  out.toVecExcpMod.logicPhyRegMap := rab.out.toVecExcpMod.logicPhyRegMap
  out.toVecExcpMod.excpInfo := vecExcpInfo

  /**
   * Retirement eligibility
   */
  val deqHasCommitted = out.commits.isCommit && out.commits.commitValid(0)
  when(deqHasCommitted){
    deqHasFlushed := false.B
  }.elsewhen(deqNeedFlush && out.flushOut.valid && !out.flushOut.bits.flushItself()){
    deqHasFlushed := true.B
  }

  // Keep the row-wide scan gated by CompressType.isNotNORMAL for slotNeedFlush(1) so a younger
  // downgraded entry never serializes older entries and a just-retired slot does not stall the
  // next cycle. Gate only the current commit head with slotNeedFlush(1) so a surviving former
  // slot after a latter-slot exception/flush always retires alone regardless of difftest config.
  val commitLimitToOne = VecInit(deqEntries.map(x =>
    x.valid && (x.slotNeedFlush(0) || x.slotNeedFlush(1) && CompressType.isNotNORMAL(x.entryPairType))
  )).asUInt.orR || (commitHeadValid && commitHeadEntry.slotNeedFlush(1)) || intrBitSetReg
  val headException = excpState.valid && excpState.bits.not_commit && excpState.bits.robIdx.isSameEntry(deqPtr) &&
    (excpState.bits.robIdx.isFormer || CompressType.isNotNORMAL(commitHeadEntry.entryPairType))

  // for instructions that may block others, we don't allow them to commit
  val blockCommit = lastCycleFlush || hasWFI || in.redirect.valid ||
    intrEnable || headException ||
    (deqNeedFlush && !deqHasFlushed) ||
    in.csr.criticalErrorState || out.trace.blockCommit

  // Commit state
  out.commits.isCommit := stateCommit && !blockCommit
  val commitEligible = deqEntries.zip(deqPtrVec).map { case (entry, ptr) =>
    // A continuation can add mappings to an existing entry while its old image is cached.
    val addingDest = in.enq.req.zip(enqFireVec).map { case (req, fire) =>
      fire && !req.bits.firstUop && req.bits.needEnqRab && req.bits.robIdx.isSameEntry(ptr)
    }.reduce(_ || _)
    entry.valid && entry.allWritebacked && !addingDest
  }
  out.commits.isWalk := stateWalk
  out.commits.walkValid := walkStateModule.out.walkValid
  for (i <- 0 until RobCommitWidth) {
    val commitLaneAllowed = if (i == 0) true.B else !commitLimitToOne
    out.commits.commitValid(i) := out.commits.isCommit && commitWindowValid && commitLaneAllowed &&
      commitEligible.take(i + 1).reduce(_ && _)
    val entry = deqEntries(i)
    out.commits.info(i) := entry
    out.commits.info(i).valid := entry.valid && (commitWindowValid || out.commits.walkValid(i))
    out.commits.info(i).ftqOffset := 0.U
    out.commits.info(i).ftqIdx := entry.ftqIdx - 1.U
    out.commits.robIdx(i) := Mux(stateWalk, walkPtrs(i), deqPtrVec(i))
  }

  /**
   * LSQ pending slot
   */

  // FIXME: Timing so bad when direct read rob Entries.
  val pendingEntry = robEntries(deqPtr.value)
  val pendingBackPtr = deqPtr.asLatter

  val redirectsHead = in.redirect.valid && in.redirect.bits.robIdx.isSameEntry(deqPtr)
  val redirectIsFormer = in.redirect.bits.robIdx.isFormer
  val redirectFlushesItself = in.redirect.bits.flushItself()
  val flushesHeadEntry = redirectIsFormer && redirectFlushesItself
  val clearsHeadLatter = CompressType.isNotNORMAL(pendingEntry.entryPairType) &&
    (redirectIsFormer =/= redirectFlushesItself)
  val resetsPendingSlot = redirectsHead && (flushesHeadEntry || clearsHeadLatter)

  // Entry validity is cleared one cycle after the redirect.
  // Keep the former slot selected until that delayed clear has taken effect.
  val resetsPendingSlotReg = RegNext(resetsPendingSlot, false.B)

  // An uncached access in the latter slot may wait for the LSQ pending pointer
  // before it can finish. Advance the pointer when the former slot finishes.
  val pendingPtrIsFormer = RegInit(true.B)
  when (
    resetsPendingSlot || resetsPendingSlotReg ||
      out.commits.isCommit && out.commits.commitValid.asUInt.orR
  ) {
    pendingPtrIsFormer := true.B
  }.elsewhen(
    !pendingBackPtr.needFlush(in.redirect) &&
    pendingEntry.valid &&
    CompressType.isNotNORMAL(pendingEntry.entryPairType) &&
    pendingEntry.formerNumWb === 0.U &&
    pendingEntry.latterNumWb =/= 0.U
  ) {
    pendingPtrIsFormer := false.B
  }

  val pendingPtrInput = WireInit(deqPtr)
  pendingPtrInput.isFormer := Mux(resetsPendingSlot, true.B, pendingPtrIsFormer)
  val pendingPtrReg = RegInit(RobPtr(false.B, 0.U))
  pendingPtrReg := pendingPtrInput

  // VirtualStoreQueue samples this boundary in the redirect cycle.  Do not let
  // a stale latter state survive either a whole-entry flush or a redirect that
  // removes only the latter half of the head entry.
  out.lsq.pendingPtr := Mux(resetsPendingSlot, deqPtr.asFormer, pendingPtrReg)

  val slotIsLoad = VecInit(slotUopBuf(deqPtr.value).map { slot =>
    FuType.isLoad(slot.fuType) && !LSUOpType.isVecMemOp(slot.fuOpType) && !LSUOpType.isPrefetch(slot.fuOpType)
  })
  val pendingIsLoad = pendingEntry.valid && slotIsLoad(!pendingPtrInput.isFormer)
  val pendingIsLoadReg = RegNext(pendingIsLoad, false.B)
  out.lsq.headIsLoad := Mux(resetsPendingSlot,
    pendingEntry.valid && slotIsLoad(0), pendingIsLoadReg) &&
    !out.lsq.pendingPtr.needFlush(in.redirect)

  out.lsq.pendingPtrNext := RegNext(deqPtrVecNext.head)

  /**
   * Pointer updates and capacity
   */

  val walkSnapshotPtrs = snapshotGen.io.snapshots(in.snpt.snptSelect)

  val commitValidMask = out.commits.commitValid.asUInt
  val commitAdvanceOH = Cat(commitValidMask, true.B) ^ Cat(false.B, commitValidMask)
  // Address registers the next Select window before entry reads and writeback matching.
  deqSelectIndices := VecInit(deqPtrGenModule.out.nextPtrVec.zip(walkStateModule.out.nextPtrVec).map {
    case (deq, walk) => Mux(walkStateModule.out.deqSelectWalkNext, walk.value, deq.value)
  })
  deqWindowOffsetOH := Mux(walkCanConsume && walkHasNextGroup, (BigInt(1) << RobCommitWidth).U, commitAdvanceOH)

  val commitCnt = PopCount(out.commits.commitValid)

  val dispatchNum = Mux(in.enq.canAccept, PopCount(in.enq.req.map(req => req.valid && req.bits.firstUop)), 0.U)
  allowEnqueue := numValidEntries + dispatchNum <= (RobSize - RenameWidth).U
  allowEnqueueForDispatch := numValidEntries + dispatchNum <= (RobSize - 2 * RenameWidth).U

  /**
   * ROB entry state updates by writeback and redirect
   */

  // Calculate the range of redirect.
  // Delay one cycle for better timing
  val redirectBegin = Reg(UInt(log2Up(RobSize).W))
  val redirectEnd = Reg(UInt(log2Up(RobSize).W))
  val redirectAll = RegInit(false.B)
  when(in.redirect.valid){
    redirectBegin := Mux(in.redirect.bits.robIdx.isFormer && in.redirect.bits.flushItself(),
      Mux(in.redirect.bits.robIdx.value === 0.U, (RobSize - 1).U, in.redirect.bits.robIdx.value - 1.U),
      in.redirect.bits.robIdx.value
    )
    redirectEnd := enqPtr.value
    // Only former+flushItself removes the redirect entry itself.  A latter-slot
    // redirect must retain the former slot even when the physical range wraps.
    redirectAll := in.redirect.bits.robIdx.isFormer && in.redirect.bits.flushItself() &&
      (in.redirect.bits.robIdx.value === enqPtr.value) && (in.redirect.bits.robIdx.flag ^ enqPtr.flag)
  }

  // update robEntries valid
  for (i <- 0 until RobSize) {
    val commitCond = out.commits.isCommit && out.commits.commitValid.zip(deqPtrVec.map(_.value === i.U)).map(x => x._1 && x._2).reduce(_ || _)
    // TODO: fix the needFlush logic for CROB
    // redirectBegin is still valid, but redirectBegin+1 is invalid
    val needFlush = delayedRedirect && (Mux(
      redirectEnd > redirectBegin,
      (i.U > redirectBegin) && (i.U < redirectEnd),
      (i.U > redirectBegin) || (i.U < redirectEnd)
    ) || redirectAll)

    when(commitCond || needFlush) {
      robEntries(i).valid := false.B
    }
  }

  val redirectFlushesLatterOnly = in.redirect.valid &&
    (in.redirect.bits.robIdx.isFormer =/= in.redirect.bits.flushItself())
  for (i <- 0 until RobSize) {
    val entry = robEntries(i)
    val entryPairType = entry.entryPairType
    val downgradeToFormer = redirectDropsLatterFor(i.U) && CompressType.isNotNORMAL(entryPairType)

    // Restore metadata for the surviving former slot.
    // CtrlBlock suppresses enqueue during a redirect.
    // Intentionally preserve any existing slotNeedFlush(1) so allowOnlyOneCommit forces a surviving
    // former slot to retire alone when it reaches the commit head; deqNeedFlush stays gated by
    // CompressType.isNotNORMAL(commitHeadEntry.entryPairType) to prevent triggering a second flush.
    when(downgradeToFormer) {
      entry.entryPairType := CompressType.NORMAL
      entry.traceBlockInPipe := entry.formerTraceBlockInPipe

      when(CompressType.isCC(entryPairType) || CompressType.isCS(entryPairType)) {
        entry.realDestSize := entry.complexSlotHasDest
      }.elsewhen(CompressType.isSC(entryPairType)) {
        entry.realDestSize := entry.realDestSize - entry.complexSlotHasDest
      }

      assert(entry.valid, s"ROB entry $i must be valid when dropping its latter slot")
    }

    val formerWbCnt = slotWritebackCount(i.U, true.B)
    val latterWbCnt = slotWritebackCount(i.U, false.B)
    val slotNeedFlush = robEntries(i).slotNeedFlush
    val canWbExcpNeedFlushSeq = flushWritebackHitsFor(i.U)
    val canWbFormerExcpNeedFlushSeq = canWbExcpNeedFlushSeq.zip(excpWBs).map {
      case (canWbExcpNeedFlush, writeback) => canWbExcpNeedFlush && writeback.bits.robIdx.isFormer
    }
    val canWbLaterExcpNeedFlushSeq = canWbExcpNeedFlushSeq.zip(excpWBs).map {
      case (canWbExcpNeedFlush, writeback) => canWbExcpNeedFlush && !writeback.bits.robIdx.isFormer
    }
    val needFlushWriteBack = Cat(canWbExcpNeedFlushSeq).orR
    val needFlushWriteBackFormer = Cat(canWbFormerExcpNeedFlushSeq).orR
    val needFlushWriteBackLater = Cat(canWbLaterExcpNeedFlushSeq).orR
    when(robEntries(i).valid && needFlushWriteBack){
      slotNeedFlush := slotNeedFlush | Cat(needFlushWriteBackLater, needFlushWriteBackFormer)
    }

    val redirectClearsLatter = entry.valid && downgradeToFormer
    // Keep canceled counts at zero if another writeback arrives before redirect.
    // A flush marked at enqueue can still have writebacks to count.
    val clearFormerNumWb = needFlushWriteBackFormer || slotNeedFlush(0) && !entry.formerNumWb.orR
    // An unpaired entry has no latter slot, even if a squashed uop writes back late.
    val clearLatterNumWb = CompressType.isNORMAL(entryPairType) || redirectClearsLatter ||
      needFlushWriteBackFormer || needFlushWriteBackLater || slotNeedFlush.orR && !entry.latterNumWb.orR
    // A new allocation initializes both counts in connectEnq.
    when(!allocatingByEntry(i)) {
      entry.formerNumWb := Mux(clearFormerNumWb, 0.U, entry.formerNumWb - formerWbCnt)
      entry.latterNumWb := Mux(clearLatterNumWb, 0.U, entry.latterNumWb - latterWbCnt)
    }

    when(entry.valid) {
      assert(clearFormerNumWb || formerWbCnt <= entry.formerNumWb,
        s"ROB entry $i former writeback count underflow")
      assert(clearLatterNumWb || latterWbCnt <= entry.latterNumWb,
        s"ROB entry $i latter writeback count underflow")
    }

    // Apply writeback to the surviving slot after restoring its trace above.
    val youngestSlotIsFormer = CompressType.isNORMAL(entryPairType) || redirectClearsLatter
    val traceType = Mux(
      redirectClearsLatter,
      robEntries(i).formerTraceBlockInPipe.itype,
      robEntries(i).traceBlockInPipe.itype
    )
    val taken = slotBranchTakenFor(i.U, youngestSlotIsFormer)
    val updateTrace = Itype.isNonTaken(traceType) && taken

    when(robEntries(i).valid && updateTrace) {
      robEntries(i).traceBlockInPipe.itype := Itype.Taken
    }
  }

  /**
   * Submodule input connections
   */

  // Enqueue pointer generator
  enqPtrGenModule.in.redirect := in.redirect
  enqPtrGenModule.in.allowEnqueue := allowEnqueue && rab.in.canEnq && !in.fromVecExcpMod.busy
  enqPtrGenModule.in.hasBlockBackward := hasBlockBackward
  enqPtrGenModule.in.enq := VecInit(in.enq.req.map(req => req.valid && req.bits.firstUop))

  // Dequeue pointer generator
  deqPtrGenModule.in.advanceOH := commitAdvanceOH

  // Walk state and pointers
  walkStateModule.in.redirect := in.redirect
  walkStateModule.in.delayedRedirect := delayedRedirect
  walkStateModule.in.deqPtrs := deqPtrVec
  walkStateModule.in.snapshotPtrs := walkSnapshotPtrs
  walkStateModule.in.useSnpt := in.snpt.useSnpt
  walkStateModule.in.rabWalkEnd := rab.in.status.walkEnd
  walkStateModule.in.vtypeWalkEnd := vtypeBuffer.in.status.walkEnd

  // Snapshot enqueue shared by the rename buffer, VType buffer, and snapshot generator.
  val snptEnq = in.enq.canAccept && in.enq.req.map(x => x.valid && x.bits.snapshot).reduce(_ || _)

  // Rename buffer
  val destSizeSums = VecInit((0 until RobCommitWidth).map { i =>
    deqEntries.take(i + 1).map(_.realDestSize).reduce(_ +& _)
  })
  val commitSizeSum = PriorityMuxDefault(out.commits.commitValid.reverse.zip(destSizeSums.reverse), 0.U)
  val walkSizeSum = PriorityMuxDefault(out.commits.walkValid.reverse.zip(destSizeSums.reverse), 0.U)
  val deqVlsExcpCommitSize = RegEnable(
    commitHeadEntry.realDestSize,
    0.U(log2Up(MaxUopSize + 1).W),
    !deqVlsExcpNeedCommit && handleVlsExcp
  )

  rab.in.req.zip(in.enq.req).zip(enqFireVec).foreach { case ((dest, src), fire) =>
    dest.bits := src.bits
    dest.valid := fire
  }
  rab.in.redirect := in.redirect.valid
  rab.in.fromRob.commitSize := Mux(deqVlsExcpNeedCommit, deqVlsExcpCommitSize, commitSizeSum)
  rab.in.fromRob.walkSize := walkSizeSum
  rab.in.snpt := in.snpt
  rab.in.snpt.snptEnq := snptEnq
  rab.in.fromRob.walkEnd := stateWalk && walkFinished
  // Forward vector load exception metadata to the rename buffer.
  rab.in.fromRob.vecLoadExcp.valid := RegNext(excpState.valid && excpState.bits.isVecLoad)
  rab.in.fromRob.vecLoadExcp.bits.isStrided := RegEnable(excpState.bits.isStrided, excpState.valid)
  rab.in.fromRob.vecLoadExcp.bits.isVlm := RegEnable(excpState.bits.isVlm, excpState.valid)

  // VType buffer
  private val commitIsVTypeVec = VecInit(out.commits.commitValid.zip(out.commits.info).map {
    case (valid, info) => out.commits.isCommit && valid && info.needVTB
  })
  private val walkIsVTypeVec = VecInit(out.commits.walkValid.zip(deqEntries).map {
    case (valid, info) => out.commits.isWalk && valid && info.needVTB
  })

  vtypeBuffer.in.req.zip(in.enq.req).zip(enqFireVec).foreach { case ((sink, source), fire) =>
    sink.valid := fire
    sink.bits := source.bits
  }
  vtypeBuffer.in.fromRob.commitSize := PopCount(commitIsVTypeVec)
  vtypeBuffer.in.fromRob.walkSize := PopCount(walkIsVTypeVec)
  vtypeBuffer.in.redirect := in.redirect.valid
  vtypeBuffer.in.snpt := in.snpt
  vtypeBuffer.in.snpt.snptEnq := snptEnq
  vtypeBuffer.in.fromRob.walkEnd := stateWalk && walkFinished

  // Exception generator
  excpGen.in.redirect <> in.redirect
  excpGen.in.flush := out.flushOut.valid

  for (i <- 0 until RenameWidth) {
    excpGen.in.enq(i).valid := enqFireVec(i)
    excpGen.in.enq(i).bits.robIdx := in.enq.req(i).bits.robIdx
    excpGen.in.enq(i).bits.ftqPtr := in.enq.req(i).bits.ftqPtr
    excpGen.in.enq(i).bits.ftqOffset := in.enq.req(i).bits.ftqOffset
    excpGen.in.enq(i).bits.isRVC := in.enq.req(i).bits.isRVC
    excpGen.in.enq(i).bits.excpVec := in.enq.req(i).bits.exceptionVec // TODO: can we merge all the flush input
    excpGen.in.enq(i).bits.satpFlushFirstFetchFault := in.enq.req(i).bits.satpFlushFirstFetchFault
    excpGen.in.enq(i).bits.hasExcp := in.enq.req(i).bits.hasException // FIXME: hasExcp is the same with enqExcp?
    excpGen.in.enq(i).bits.isEnqExcp := in.enq.req(i).bits.hasException
    excpGen.in.enq(i).bits.isFetchMalAddr := in.enq.req(i).bits.isFetchMalAddr
    excpGen.in.enq(i).bits.flushPipe := in.enq.req(i).bits.flushPipe
    excpGen.in.enq(i).bits.satpFlush := false.B
    excpGen.in.enq(i).bits.isVset := in.enq.req(i).bits.isVset
    excpGen.in.enq(i).bits.replayInst := false.B
    excpGen.in.enq(i).bits.crossPageIPFFix := in.enq.req(i).bits.crossPageIPFFix
    excpGen.in.enq(i).bits.trigger := in.enq.req(i).bits.trigger
    excpGen.in.enq(i).bits.vstartEn := false.B //DontCare
    excpGen.in.enq(i).bits.vstart := 0.U //DontCare
    excpGen.in.enq(i).bits.vuopIdx := 0.U
    excpGen.in.enq(i).bits.isVecLoad := false.B
    excpGen.in.enq(i).bits.isVlm := false.B
    excpGen.in.enq(i).bits.isStrided := false.B
    excpGen.in.enq(i).bits.isIndexed := false.B
    excpGen.in.enq(i).bits.isWhole := false.B
    excpGen.in.enq(i).bits.nf := 0.U
    excpGen.in.enq(i).bits.vsew := 0.U
    excpGen.in.enq(i).bits.veew := 0.U
    excpGen.in.enq(i).bits.vlmul := 0.U
  }

  require(excpWBs.length == excpGen.in.wb.length,
    f"excpWBs.length: ${excpWBs.length}, " +
      f"excpGen.in.wb.length: ${excpGen.in.wb.length}")
  for ((wb, exc_wb) <- excpWBs.zip(excpGen.in.wb)) {
    exc_wb.valid       := wb.valid
    exc_wb.bits.robIdx := wb.bits.robIdx
    // only enq inst use ftqPtr to read gpa
    exc_wb.bits.ftqPtr          := 0.U.asTypeOf(exc_wb.bits.ftqPtr)
    exc_wb.bits.ftqOffset       := 0.U.asTypeOf(exc_wb.bits.ftqOffset)
    exc_wb.bits.isRVC           := false.B
    exc_wb.bits.excpVec         := wb.bits.exceptionVec
    exc_wb.bits.satpFlushFirstFetchFault := false.B
    exc_wb.bits.hasExcp         := wb.bits.exceptionVec.orR
    exc_wb.bits.isEnqExcp       := false.B
    exc_wb.bits.isFetchMalAddr  := false.B
    exc_wb.bits.flushPipe       := wb.bits.flushPipe.getOrElse(false.B)
    exc_wb.bits.satpFlush       := wb.bits.satpFlush.getOrElse(false.B)
    exc_wb.bits.isVset          := false.B
    exc_wb.bits.replayInst      := wb.bits.replay.getOrElse(false.B)
    exc_wb.bits.crossPageIPFFix := false.B
    val trigger = wb.bits.trigger.getOrElse(TriggerAction.None).asTypeOf(exc_wb.bits.trigger)
    // EBREAK is the only breakpoint exception produced by the CSR execution unit.
    exc_wb.bits.trigger := (if (wb.bits.params.hasCSR) {
      Mux(wb.bits.exceptionVec(ExceptionNO.breakPoint), TriggerAction.Ebreak, trigger)
    } else trigger)
    exc_wb.bits.vstartEn := false.B // Todo[Vector]: support vector ls exception
    exc_wb.bits.vstart := 0.U // Todo[Vector]: support vector ls exception
    exc_wb.bits.vuopIdx :=  0.U // Todo[Vector]: support vector ls exception
    exc_wb.bits.isVecLoad := false.B // Todo[Vector]: support vector ls exception
    exc_wb.bits.isVlm := false.B // Todo[Vector]: support vector ls exception
    exc_wb.bits.isStrided := false.B // Todo[Vector]: remove it
    exc_wb.bits.isIndexed := false.B // Todo[Vector]: remove it
    exc_wb.bits.isWhole := false.B // Todo[Vector]: remove it
    exc_wb.bits.nf := 0.U // Todo[Vector]: support vector ls exception
    exc_wb.bits.vsew := 0.U // Todo[Vector]: support vector ls exception
    exc_wb.bits.veew := 0.U // Todo[Vector]: support vector ls exception
    exc_wb.bits.vlmul := 0.U // Todo[Vector]: support vector ls exception
  }

  // Recovery snapshot generator
  // TODO: Only the first entry is used. Other entry can simple gen by addEntries(i.U)
  snapshotPtrVec(0) := in.enq.req(0).bits.robIdx
  for (i <- 1 until RobCommitWidth) {
    snapshotPtrVec(i) := snapshotPtrVec(0).addEntries(i.U).asFormer
  }
  snapshotGen.io.enq := snptEnq
  snapshotGen.io.enqData := snapshotPtrVec
  snapshotGen.io.deq := in.snpt.snptDeq
  snapshotGen.io.redirect := in.redirect.valid
  snapshotGen.io.flushVec := in.snpt.flushVec

  // Enqueue flag tracker (dirtyFs and dirtyVs)
  enqFlagTracker.in.update.zip(in.enq.req).zip(enqFireVec).foreach {
    case ((update, req), fire) =>
      update.valid := fire
      update.bits.robIdx := req.bits.robIdx
      update.bits.setMask := Cat(req.bits.dirtyVs, req.bits.dirtyFs || req.bits.fflagsWen)
  }
  enqFlagTracker.in.commit.zip(out.commits.commitValid).zip(out.commits.robIdx).foreach {
    case ((commit, valid), robIdx) =>
      commit.valid := out.commits.isCommit && valid
      commit.bits := robIdx
  }
  enqFlagTracker.in.redirect := in.redirect

  // Writeback flag tracker (fflags and vxsat)
  // TODO: Need optimize timing. Timing too bad.
  private def wbSlotStillValid(robIdx: RobPtr): Bool = {
    val wbEntry = robEntries(robIdx.value) // FIXME: this will cause timing issue
    wbEntry.valid && (robIdx.isFormer || CompressType.isNotNORMAL(wbEntry.entryPairType))
  }

  writebackFlagTracker.in.update.zip(in.writeback).foreach { case (update, wb) =>
    val wbInRobWindow = wb.bits.robIdx.isNotBeforeSlot(deqPtr.asFormer) && wb.bits.robIdx.isBeforeSlot(enqPtr.asFormer)
    update.valid := wb.valid && wbInRobWindow && wbSlotStillValid(wb.bits.robIdx)
    update.bits.robIdx := wb.bits.robIdx
    update.bits.setMask := Cat(
      wb.bits.vxsat.getOrElse(false.B),
      wb.bits.fflags
        .map(flags => Mux(wb.bits.fflagsWen.getOrElse(false.B), flags, 0.U(fflagsWidth.W)))
        .getOrElse(0.U(fflagsWidth.W))
    )
  }
  writebackFlagTracker.in.redirect := in.redirect
  writebackFlagTracker.in.commit.zip(out.commits.commitValid).zip(out.commits.robIdx).foreach {
    case ((commit, valid), robIdx) =>
      commit.valid := out.commits.isCommit && valid
      commit.bits := robIdx
  }

  // Commit stuck critical error
  val mmioBusy = out.lsq.mmioBusy // lsq know uncache request is rob head
  val commitStuck = (!out.commits.commitValid.reduce(_ || _) || !out.commits.isCommit) &&
    !mmioBusy && (wfiResume.B || !hasWFI)
  val commitStuckOverflowEnabled = if (wfiResume) true.B else !hasWFI
  commitStuckCounter.in.stuck := commitStuck
  commitStuckCounter.in.runtimeEnable := in.commitStuckCheckEnable
  commitStuckCounter.in.overflowEnabled := commitStuckOverflowEnabled

  // check if stuck > 2^maxCommitStuckCycle
  val commitStuckOverflow = commitStuckCounter.out.overflow
  val criticalErrors = Seq(
    ("rob_commit_stuck  ", commitStuckOverflow),
  )
  require(criticalErrors.length == out.criticalErrors.length)
  generateCriticalErrors()

  /**
   * Assertion
   */

  XSError(enqPtr.isBeforeSlot(deqPtr) && !isFull(enqPtr, deqPtr), "\ndeqPtr is older than enqPtr!\n")
  for (i <- 0 until RenameWidth) {
    XSError(enqFirstUopFireVec(i) && in.enq.req(i).bits.replayInst, "enq should not set replayInst")
  }

  val deqSelectBase = Mux(deqSelectWalk, walkPtr, deqPtr)
  for ((idx, i) <- deqSelectIndices.zipWithIndex) {
    XSError(idx =/= deqSelectBase.addEntries(i.U).value, s"ROB read index $i is misaligned")
  }
  val deqSampledBase = RegNext(deqSelectBase, RobPtr(false.B, 0.U))
  val deqConsumeBase = Mux(stateWalk, walkPtr, deqPtr)
  for (k <- 0 to RobCommitWidth) {
    XSError(deqWindowOffsetOH(k) && (commitWindowValid || walkCanConsume) &&
      !deqSampledBase.addEntries(k.U).isSameEntry(deqConsumeBase), "ROB window and cursor are misaligned")
  }
  XSError(deqWindowValid && PopCount(deqWindowOffsetOH) =/= 1.U, "Invalid ROB window offset")
  for (i <- 0 until RobCommitWidth) {
    XSError(out.commits.walkValid(i) && !deqEntries(i).valid,
      s"The walking entry($i) should be valid\n")
  }

  /**
   * Debug and difftest metadata
   */
  private val numExuWbPorts = in.writeback.length
  println(s"Rob: size $RobSize, numExuWbPorts: $numExuWbPorts, commitwidth: $RobCommitWidth")

  println(s"ExceptionGen:")
  println(s"num of exceptions: ${params.numException}")

  val debug_lsTopdownInfo = RegInit(VecInit(Seq.fill(RobSize)(LsTopdownInfo.init)))
  val debug_lsIssued = RegInit(VecInit.fill(RobSize)(false.B))
  val enqHalfWritten = RegInit(VecInit(Seq.fill(RobSize)(VecInit(Seq.fill(2)(false.B)))))

  private def slotIndex(ptr: RobPtr): UInt = (!ptr.isFormer).asUInt
  private def debugMeta(uop: EnqRobUop): RenameOutUopDebug =
    uop.debug.getOrElse(0.U.asTypeOf(new RenameOutUopDebug))

  val debug_lsIssue = WireDefault(debug_lsIssued)
  debug_lsIssue(deqPtr.value) := in.debugHeadLsIssue

  // Enqueue slot metadata (per-lane enables shared with debug/DB/DiffTest layers).
  val enqSlotWriteVec = WireInit(VecInit.fill(RenameWidth)(false.B))
  val enqEntryResetVec = WireInit(VecInit.fill(RenameWidth)(false.B))
  for (i <- 0 until RenameWidth) {
    // we don't check whether in.redirect is valid here since redirect has higher priority
    val hasEarlierSameHalf =
      if (i == 0) {
        false.B
      } else {
        VecInit((0 until i).map { j =>
          enqFireVec(j) &&
          in.enq.req(j).bits.robIdx.isSameSlot(in.enq.req(i).bits.robIdx)
        }).asUInt.orR
      }
    val hasEarlierEntryReset =
      if (i == 0) {
        false.B
      } else {
        VecInit((0 until i).map { j =>
          enqFirstUopFireVec(j) &&
          in.enq.req(j).bits.robIdx.isSameEntry(in.enq.req(i).bits.robIdx)
        }).asUInt.orR
      }
    when(enqFireVec(i)) {
      val enqUop = in.enq.req(i).bits
      val enqIndex = in.enq.req(i).bits.robIdx.value
      val subIndex = !in.enq.req(i).bits.robIdx.isFormer
      val slotWritten = Mux(enqUop.firstUop || hasEarlierEntryReset, false.B, enqHalfWritten(enqIndex)(subIndex))
      enqSlotWriteVec(i) := !hasEarlierSameHalf && !slotWritten
      enqEntryResetVec(i) := enqUop.firstUop && !hasEarlierEntryReset
      when(enqUop.firstUop && !hasEarlierEntryReset) {
        enqHalfWritten(enqIndex)(0) := false.B
        enqHalfWritten(enqIndex)(1) := false.B
      }
      when(!hasEarlierSameHalf && !slotWritten) {
        // Keep the first instruction metadata in each rob-half.  The functional
        // fields feed exception handling; the full uop is only for debug/difftest.
        // TODO: move slotUopBuf to robEntries, out of debug part.
        slotUopBuf(enqIndex)(subIndex).commitType := enqUop.commitType
        slotUopBuf(enqIndex)(subIndex).fuType := enqUop.fuType
        slotUopBuf(enqIndex)(subIndex).fuOpType := enqUop.fuOpType
        slotUopBuf(enqIndex)(subIndex).tracertlInfo.foreach(_ := enqUop.tracertlInfo.get)
        slotFusionNum.foreach(_(enqIndex)(subIndex) := debugMeta(enqUop).fusionNum)
        enqHalfWritten(enqIndex)(subIndex) := true.B
      }
      when(enqUop.firstUop && !hasEarlierEntryReset) {
        debug_lsTopdownInfo(enqIndex) := LsTopdownInfo.init
        debug_lsIssued(enqIndex) := false.B
      }
    }
  }

  // Head load/store issue.
  when(in.debugHeadLsIssue) {
    debug_lsIssued(deqPtr.value) := true.B
  }

  // Pre-silicon debug/difftest slot metadata (invoked inside `debugLayer` below).
  private case class RobDebugState(
    debug_microOp: Vec[Vec[EnqRobUop]],
    debug_lqIdx: Vec[Vec[LqPtr]],
    debug_sqIdx: Vec[Vec[SqPtr]],
    debug_exuData: Vec[Vec[UInt]],
    timer: UInt,
  )

  private def initDebugState(): RobDebugState = {
    val debug_microOp = Reg(Vec(RobSize, Vec(2, new EnqRobUop)))
    val debug_lqIdx = Reg(Vec(RobSize, Vec(2, new LqPtr)))
    val debug_sqIdx = Reg(Vec(RobSize, Vec(2, new SqPtr)))
    val debug_exuData = Reg(Vec(RobSize, Vec(2, UInt(XLEN.W))))
    val timer = GTimer()

    for (i <- 0 until RenameWidth) {
      when(enqSlotWriteVec(i)) {
        val enqUop = in.enq.req(i).bits
        val enqIndex = enqUop.robIdx.value
        val subIndex = !enqUop.robIdx.isFormer
        debug_microOp(enqIndex)(subIndex) := enqUop
        debug_microOp(enqIndex)(subIndex).debug.foreach { debug =>
          debug.perfDebugInfo.dispatchTime := timer
          debug.perfDebugInfo.enqRsTime := timer
          debug.perfDebugInfo.selectTime := timer
          debug.perfDebugInfo.issueTime := timer
          debug.perfDebugInfo.writebackTime := timer
          debug.perfDebugInfo.tlbFirstReqTime := timer
          debug.perfDebugInfo.tlbRespTime := timer
        }
      }
    }

    // LSQ allocation precedes writeback so completion metadata retains priority.
    in.debugEnqLsq.needAlloc.map(_(0)).zip(in.debugEnqLsq.req).foreach { case (alloc, req) =>
      when(in.debugEnqLsq.canAccept && alloc && req.valid) {
        val ptr = req.bits.uop.robIdx
        debug_lqIdx(ptr.value)(slotIndex(ptr)) := req.bits.uop.lqIdx
      }
    }

    // Writeback metadata.
    for (wb <- in.writeback) {
      val wbIdx = wb.bits.robIdx.value
      val subIdx = slotIndex(wb.bits.robIdx)
      when(wb.valid) {
        debug_exuData(wbIdx)(subIdx) := wb.bits.data
        wb.bits.perfDebugInfo.foreach { x =>
          debug_microOp(wbIdx)(subIdx).debug.foreach { slotDebug =>
            slotDebug.perfDebugInfo.enqRsTime := x.enqRsTime
            slotDebug.perfDebugInfo.selectTime := x.selectTime
            slotDebug.perfDebugInfo.issueTime := x.issueTime
            slotDebug.perfDebugInfo.writebackTime := x.writebackTime
            slotDebug.perfDebugInfo.tlbFirstReqTime := x.tlbFirstReqTime
            slotDebug.perfDebugInfo.tlbRespTime := x.tlbRespTime
          }
        }
        debug_lqIdx(wbIdx)(subIdx) := wb.bits.lqIdx.getOrElse(0.U.asTypeOf(new LqPtr))
        debug_sqIdx(wbIdx)(subIdx) := wb.bits.sqIdx.getOrElse(0.U.asTypeOf(new SqPtr))
      }
      val debug_Uop = debug_microOp(wbIdx)(subIdx)
      val debug = debugMeta(debug_Uop)
      XSInfo(wb.valid,
        p"writebacked pc 0x${Hexadecimal(debug.pc)} wen ${debug_Uop.rfWen} " +
          p"data 0x${Hexadecimal(wb.bits.data)} ldst ${debug_Uop.ldest} pdst ${debug_Uop.pdest} " +
          p"skip ${wb.bits.debug.isSkipDiff} robIdx: ${wb.bits.robIdx}\n"
      )
    }

    RobDebugState(debug_microOp, debug_lqIdx, debug_sqIdx, debug_exuData, timer)
  }

  for (i <- 0 until LduCnt) {
    debug_lsTopdownInfo(in.lsTopdownInfo(i).s1.robIdx).s1SignalEnable(in.lsTopdownInfo(i))
    debug_lsTopdownInfo(in.lsTopdownInfo(i).s2.robIdx).s2SignalEnable(in.lsTopdownInfo(i))
  }

  /**
   * Trace extension
   */
  private val traceInstrCountWidth = log2Ceil(RenameWidth + 1)
  private val traceEncodeTable = (1 to RenameWidth).flatMap { instrNum =>
    (0 to instrNum).map(nonRVCNum => (instrNum, nonRVCNum))
  }
  private val traceDecodeTable = traceEncodeTable.map { case (instrNum, nonRVCNum) =>
    (instrNum, instrNum + nonRVCNum)
  }
  private def decodeTraceInstrCount(traceIretire: UInt): UInt = {
    chisel3.util.experimental.decode.decoder(
      traceIretire,
      TruthTable(
        traceDecodeTable.zipWithIndex.map { case ((instrNum, _), encode) =>
          BitPat((encode + 1).U(IretireWidthEncoded.W)) -> BitPat(instrNum.U(traceInstrCountWidth.W))
        },
        BitPat.N(traceInstrCountWidth)
      )
    )
  }
  private def decodeTraceHalfWords(traceIretire: UInt): UInt = {
    chisel3.util.experimental.decode.decoder(
      traceIretire,
      TruthTable(
        traceDecodeTable.zipWithIndex.map { case ((_, halfWords), encode) =>
          BitPat((encode + 1).U(IretireWidthEncoded.W)) -> BitPat(halfWords.U(IretireWidthCommited.W))
        },
        BitPat.N(IretireWidthCommited)
      )
    )
  }
  private def traceHalfWordsToBytes(halfWords: UInt): UInt = {
    val formerLenWidth = log2Ceil(RenameWidth * 4 + 1)
    Cat(halfWords, 0.U(1.W))(formerLenWidth - 1, 0)
  }

  // Shared trace results used by flush handling, commit metadata, and stall diagnostics.
  // The Trace extension section below drives these combinational wires without extra registers.
  val instrSizeCommit = Wire(Vec(RobCommitWidth, UInt(log2Ceil(RenameWidth + 1).W)))
  val formerInstrCntCommit = Wire(Vec(RobCommitWidth, UInt(log2Ceil(RenameWidth + 1).W)))
  val latterInstrCntCommit = Wire(Vec(RobCommitWidth, UInt(log2Ceil(RenameWidth + 1).W)))
  val commitInstrCntByEntry = instrSizeCommit.toSeq

  /*
    decode iretireEncoded => iretires, instrSize
    (instrNum((log2Ceil(RenameWidth + 1)).W), iretire(IretireWidthInPipe.W), encode(IretireWidthEncode.W))
    val instrSizeTable = Seq(
      (1, 1, 1), (1, 2, 2),
      (2, 2, 3), (2, 3, 4), (2, 4, 5),
      (3, 3, 6), (3, 4, 7), (3, 5, 8), (3, 6, 9),
      (4, 4, 10), (4, 5, 11), (4, 6, 12), (4, 7, 13), (4, 8, 14),
      (5, 5, 15), (5, 6, 16), (5, 7, 17), (5, 8, 18), (5, 9, 19), (5, 10, 20),
      (6, 6, 21), (6, 7, 22), (6, 8, 23), (6, 9, 24), (6, 10, 25), (6, 11, 26), (6, 12, 27),
    )
  */
  val iretireCommit = Wire(Vec(RobCommitWidth, UInt(IretireWidthCommited.W)))
  val formerHalfWordsCommit = Wire(Vec(RobCommitWidth, UInt(IretireWidthCommited.W)))

  for (i <- 0 until RobCommitWidth) {
    iretireCommit(i) := decodeTraceHalfWords(deqEntries(i).traceBlockInPipe.iretire)
    instrSizeCommit(i) := decodeTraceInstrCount(deqEntries(i).traceBlockInPipe.iretire)
    formerInstrCntCommit(i) := decodeTraceInstrCount(deqEntries(i).formerTraceIretire)
    formerHalfWordsCommit(i) := decodeTraceHalfWords(deqEntries(i).formerTraceIretire)
    latterInstrCntCommit(i) := Mux(
      CompressType.isNotNORMAL(deqEntries(i).entryPairType),
      instrSizeCommit(i) - formerInstrCntCommit(i),
      0.U
    )
    formerLenCommit(i) := traceHalfWordsToBytes(formerHalfWordsCommit(i))
    when(out.commits.info(i).valid && CompressType.isNotNORMAL(deqEntries(i).entryPairType)) {
      assert(instrSizeCommit(i) >= formerInstrCntCommit(i))
    }
    when(out.commits.info(i).valid && CompressType.isNORMAL(deqEntries(i).entryPairType)) {
      assert(latterInstrCntCommit(i) === 0.U)
    }
  }

  // Retired instruction totals are shared by CSR, performance counters, and difftest.
  val isCommit = out.commits.isCommit
  val isCommitReg = GatedValidRegNext(out.commits.isCommit)
  val fusionCommitCountNow = out.commits.commitValid.zip(out.commits.info).zip(deqPtrVec).map {
    case ((valid, info), ptr) =>
      val formerFusionCount = slotFusionNum.map(_(ptr.value)(0)).getOrElse(0.U)
      val latterFusionCount = slotFusionNum.map(_(ptr.value)(1)).getOrElse(0.U)
      val survivingFusionCount = formerFusionCount +& Mux(
        CompressType.isNotNORMAL(info.entryPairType),
        latterFusionCount,
        0.U
      )
      Mux(valid, survivingFusionCount, 0.U)
  }.reduce(_ +& _)
  val fuseCommitCnt = RegEnable(fusionCommitCountNow, isCommit)
  val trueCommitCnt = RegEnable(
    out.commits.commitValid.zip(commitInstrCntByEntry).map { case (v, instrCnt) =>
      Mux(v, instrCnt, 0.U)
    }.reduce(_ +& _),
    isCommit
  )
  val retireCounter = Mux(isCommitReg, trueCommitCnt, 0.U)
  out.csr.perfinfo.retiredInstr := retireCounter

  val traceValids = out.trace.traceCommitInfo.blocks.map(_.valid)
  val traceBlocks = out.trace.traceCommitInfo.blocks
  val traceBlockInPipe = out.trace.traceCommitInfo.blocks.map(_.bits.tracePipe)

  for (i <- 0 until RobCommitWidth) {
    traceBlocks(i).bits.ftqIdx.foreach(_ := deqEntries(i).ftqIdx)
    traceBlocks(i).bits.ftqOffset.foreach(_ := deqEntries(i).ftqOffset)
    traceBlockInPipe(i).itype := deqEntries(i).traceBlockInPipe.itype
    traceBlockInPipe(i).iretire := iretireCommit(i)
    traceBlockInPipe(i).ilastsize := deqEntries(i).traceBlockInPipe.ilastsize
    traceValids(i) := out.commits.isCommit && out.commits.commitValid(i)
    // exception only occur in block(0).
    if(i == 0) {
      when(out.exception.valid){ // trace exception
        traceBlocks(i).bits.tracePipe.itype := Mux(out.exception.bits.interruptState.interruptVec.valid,
          Itype.Interrupt,
          Itype.Exception
        )
        traceValids(i) := true.B
        traceBlockInPipe(i).iretire := 0.U
      }
    }
  }

  // Shared retirement views must precede HPM, simulation, database, and difftest users.
  // Normal RTL view used by the always-on performance events.
  val commitSlotInfo = deqPtrVec.map(_.value).map(slotUopBuf(_)).flatten
  val commitSlotValid = out.commits.commitValid.zip(out.commits.info).flatMap { case (valid, info) =>
    Seq(valid, valid && !CompressType.isNORMAL(info.entryPairType))
  }
  val commitLoadValid = commitSlotValid.zip(commitSlotInfo).map { case (v, uop) =>
    v && uop.commitType === CommitType.LOAD
  }
  val commitBranchValid = commitSlotValid.zip(commitSlotInfo).map { case (v, uop) =>
    v && FuType.isBrh(uop.fuType)
  }
  val commitStoreValid = commitSlotValid.zip(commitSlotInfo).map { case (v, uop) =>
    v && uop.commitType === CommitType.STORE
  }

  def ifCommit(counter: UInt): UInt = Mux(isCommit, counter, 0.U)
  def ifCommitReg(counter: UInt): UInt = Mux(isCommitReg, counter, 0.U)

  /**
   * Performance counters for HPM (after silicon)
   */
  val isBrhOrJmpWBs = in.writeback.filter(x => x.bits.params.hasBrhFu || x.bits.params.hasJmpFu).toSeq
  val misPred = in.redirect.valid && in.redirect.bits.isMisPred
  val brhJump = PopCount(isBrhOrJmpWBs.map(wb => wb.valid))

  val commitLoadVec = VecInit(commitLoadValid)
  val commitBranchVec = VecInit(commitBranchValid)
  val commitStoreVec = VecInit(commitStoreValid)
  val perfEvents = Seq(
    ("rob_interrupt_num      ", out.flushOut.valid && intrEnable),
    ("rob_exception_num      ", out.flushOut.valid && deqHasExcp),
    ("rob_flush_pipe_num     ", out.flushOut.valid && isFlushPipe),
    ("rob_replay_inst_num    ", out.flushOut.valid && isFlushPipe && deqHasReplayInst),
    ("rob_commitUop          ", ifCommit(commitCnt)),
    ("rob_commitInstr        ", ifCommitReg(trueCommitCnt)),
    ("rob_commitInstrFused   ", ifCommitReg(fuseCommitCnt)),
    ("rob_commitInstrLoad    ", ifCommitReg(PopCount(RegEnable(commitLoadVec, isCommit)))),
    ("rob_commitInstrBranch  ", ifCommitReg(PopCount(RegEnable(commitBranchVec, isCommit)))),
    ("rob_commitInstrStore   ", ifCommitReg(PopCount(RegEnable(commitStoreVec, isCommit)))),
    ("rob_walkInstr          ", Mux(out.commits.isWalk, PopCount(out.commits.walkValid), 0.U)),
    ("rob_walkCycle          ", (stateWalk)),
    ("rob_1_4_valid          ", numValidEntries <= (RobSize / 4).U),
    ("rob_2_4_valid          ", numValidEntries > (RobSize / 4).U && numValidEntries <= (RobSize / 2).U),
    ("rob_3_4_valid          ", numValidEntries > (RobSize / 2).U && numValidEntries <= (RobSize * 3 / 4).U),
    ("rob_4_4_valid          ", numValidEntries > (RobSize * 3 / 4).U),
    ("BRANCH_JUMP            ", brhJump),
    ("BR_MIS_PRED            ", misPred),
    ("TOTAL_FLUSH            ", in.redirect.valid)
  )
  require(perfEvents.length == out.perfEvents.length)
  generatePerfEvent()

  /**************************** Post-Silicon / Pre-Silicon Boundary ****************************/

  // The logic below supports pre-silicon simulation, including performance
  // counters and Difftest verification. It must not affect hardware behavior in silicon.

  // TraceRTLMode instantiates TraceCollectorHelper inline; otherwise isolate pre-silicon ROB logic in Verification.Debug.
  private def debugLayer(body: => Unit): Unit =
    if (env.TraceRTLMode) body else utility.VerificationLayers.debug(body)

  private case class RobDebugPerfState(
    commitDebugInfo: Vec[RobCommitDebugBundle],
    commitDebugUop: Seq[EnqRobUop],
    executeLatency: Seq[UInt],
    tlbLatency: Seq[UInt],
  )

  /**
   * Performance counters for simulation (pre-silicon)
   */
  private def emitDebugPerf(dbg: RobDebugState): RobDebugPerfState = {
    import dbg._

    // Keep simulation payloads separate from the entries used for retirement and recovery.
    val commitDebugInfo = Wire(Vec(RobCommitWidth, new RobCommitDebugBundle))
    commitDebugInfo := 0.U.asTypeOf(commitDebugInfo)
    val robEntryDebug = OptionWrapper(backendParams.basicDebugEn, Reg(Vec(RobSize, new RobEntryDebugBundle)))
    robEntryDebug.foreach { entries =>
      val deqCandidateDebug = Reg(Vec(2 * RobCommitWidth, new RobCommitDebugBundle))
      for (i <- 0 until RobSize) {
        when(allocatingByEntry(i)) {
          entries(i).connectEnq(enqBankSelectUops(i))
        }
        val downgradeToFormer = redirectFlushesLatterOnly && in.redirect.bits.robIdx.value === i.U &&
          CompressType.isNotNORMAL(robEntries(i).entryPairType)
        entries(i).commit.noCompressReason.foreach { reason =>
          when(downgradeToFormer) {
            reason := NoCompressReason.flushedHalf
          }
        }
      }

      for ((idx, i) <- deqSelectIndices.zipWithIndex) {
        deqCandidateDebug(i) := entries(idx).commit
      }
      for (i <- 0 until RobCommitWidth) {
        commitDebugInfo(i) := Mux1H(deqWindowOffsetOH, deqCandidateDebug.slice(i, i + RobCommitWidth + 1))
      }
      if (backendParams.debugEn) {
        dontTouch(entries)
      }
    }

    // Debug/difftest-only view of the full uop.
    val commitDebugUop = deqPtrVec.map(_.value).map(debug_microOp(_)).flatten

    if (env.TraceRTLMode) {
      // The TraceRTL runtime checks committed instructions against the trace.
      val traceCollector = Module(new xiangshan.tracertl.TraceCollectorHelper(RobCommitWidth))
      traceCollector.clock := clock
      traceCollector.reset := reset
      for (i <- 0 until RobCommitWidth) {
        val uop = commitDebugUop(2 * i)
        traceCollector.enable(i)  := out.commits.isCommit && out.commits.commitValid(0) && out.commits.commitValid(i)
        traceCollector.pc(i)      := SignExt(debugMeta(uop).pc, XLEN)
        traceCollector.inst(i)    := uop.tracertlInfo.get.inst
        traceCollector.instNum(i) := instrSizeCommit(i)
      }
    }

    // debug trigger for simulation
    if (backendParams.debugEn) {
      val debug_sim_trig = dontTouch(Wire(Bool()))
      debug_sim_trig := out.commits.isCommit && (commitSlotValid zip commitDebugUop map {
        case (valid, uop) => valid && debugMeta(uop).debug_sim_trig
      }).reduce(_ || _)
    }

    XSDebug(deqHasExcp && excpState.bits.trigger === TriggerAction.SingleStep, "Debug Mode: Deq has singlestep exception\n")
    XSDebug(deqHasExcp && TriggerAction.isDmode(excpState.bits.trigger), "Debug Mode: Deq has trigger entry debug Mode\n")

    XSDebug(out.flushOut.valid,
      p"generate redirect: intr $intrEnable " +
        p"excp $deqHasExcp flushPipe $isFlushPipe " +
        p"Trap_target 0x${Hexadecimal(in.csr.trapTarget.pc)} exceptionVec ${Binary(excpState.bits.excpVec.asUInt)}\n")

    // Retirement diagnostics.
    for (i <- 0 until RobCommitWidth) {
      XSInfo(out.commits.isCommit && out.commits.commitValid(i),
        "retired pc %x wen %d ldest %d pdest %x data %x\n",
        debugMeta(debug_microOp(deqPtrVec(i).value).head).pc,
        commitDebugInfo(i).rfWen.getOrElse(false.B),
        commitDebugInfo(i).basicDebug.map(_.ldest).getOrElse(0.U),
        commitDebugInfo(i).basicDebug.map(_.pdest).getOrElse(0.U),
        debug_exuData(deqPtrVec(i).value)(0)
      )
      XSInfo(stateWalk && out.commits.walkValid(i), "walked pc %x wen %d ldst %d data %x\n",
        debugMeta(debug_microOp(walkPtrs(i).value).head).pc,
        commitDebugInfo(i).rfWen.getOrElse(false.B),
        commitDebugInfo(i).basicDebug.map(_.ldest).getOrElse(0.U),
        debug_exuData(walkPtrs(i).value)(0)
      )
    }

    val noCommitCycleCnt = RegInit(0.U(20.W))
    when(out.commits.isCommit && out.commits.commitValid(0)) {
      noCommitCycleCnt := 0.U
    }.otherwise {
      noCommitCycleCnt := noCommitCycleCnt + 1.U
    }
    // The dequeue window caches readiness, so read the counts from the ROB entry.
    val deqPtrRobEntry: RobEntryBundle = robEntries(deqPtr.value)
    when(noCommitCycleCnt === 14999.U) {
      printf(p"[CROB-STUCK] deq=${Hexadecimal(deqPtr.value)} valid=${commitHeadEntry.valid} " +
        p"realDest=${commitHeadEntry.realDestSize} " +
        p"ctype=${Binary(commitHeadEntry.entryPairType)} slotNeedFlush=${Binary(commitHeadEntry.slotNeedFlush)} " +
        p"formerCnt=${formerInstrCntCommit(0)} latterCnt=${latterInstrCntCommit(0)} " +
        p"formerNumWb=${deqPtrRobEntry.formerNumWb} latterNumWb=${deqPtrRobEntry.latterNumWb} " +
        p"headPC=${Hexadecimal(debugMeta(debug_microOp(deqPtr.value).head).pc)} " +
        p"tailPC=${Hexadecimal(debugMeta(debug_microOp(deqPtr.value)(1)).pc)}\n")
    }

    /**
     * Simple performance counters like XSPerf
     */
    XSPerfAccumulate("flush_num", out.flushOut.valid)
    XSPerfAccumulate("interrupt_num", out.flushOut.valid && intrEnable)
    XSPerfAccumulate("exception_num", out.flushOut.valid && deqHasExcp)
    XSPerfAccumulate("flush_pipe_num", out.flushOut.valid && isFlushPipe)
    XSPerfAccumulate("replay_inst_num", out.flushOut.valid && isFlushPipe && deqHasReplayInst)

    val normalStateNext = walkStateModule.out.normalStateNext
    XSPerfAccumulate("s_idle_to_idle", stateCommit && normalStateNext)
    XSPerfAccumulate("s_idle_to_walk", stateCommit && !normalStateNext)
    XSPerfAccumulate("s_walk_to_idle", stateWalk && normalStateNext)
    XSPerfAccumulate("s_walk_to_walk", stateWalk && !normalStateNext)

    XSPerfAccumulate("branch_jump", brhJump)
    XSPerfAccumulate("br_mis_pred", misPred)
    XSPerfAccumulate("total_flush", in.redirect.valid)

    XSPerfAccumulate("clock_cycle", 1.U, XSPerfLevel.CRITICAL)
    QueuePerf(RobSize, numValidEntries, numValidEntries === RobSize.U)
    XSPerfAccumulate("commitUop", ifCommit(commitCnt))
    XSPerfAccumulate("commitInstr", ifCommitReg(trueCommitCnt), XSPerfLevel.CRITICAL)
    XSPerfRolling("ipc", ifCommitReg(trueCommitCnt), 1000, clock, reset)
    XSPerfRolling("cpi", perfCnt = 1.U /*Cycle*/ , eventTrigger = ifCommitReg(trueCommitCnt), granularity = 1000, clock, reset)
    XSPerfAccumulate("commitInstrFused", ifCommitReg(fuseCommitCnt))

    val commitIsLoad = deqPtrVec.map(ptr => debug_microOp(ptr.value)(0).commitType === CommitType.LOAD)
    XSPerfAccumulate("commitInstrLoad", ifCommit(PopCount(commitLoadValid)))
    val commitIsBranch = deqPtrVec.map(ptr => FuType.isBrh(debug_microOp(ptr.value)(0).fuType))
    XSPerfAccumulate("commitInstrBranch", ifCommit(PopCount(commitBranchValid)))
    val commitIsStore = deqPtrVec.map(ptr => debug_microOp(ptr.value)(0).commitType === CommitType.STORE)
    XSPerfAccumulate("commitInstrStore", ifCommit(PopCount(commitStoreValid)))
    XSPerfAccumulate("writeback", PopCount((0 until RobSize).map(i => robEntries(i).valid && robEntries(i).isWritebacked)))
    XSPerfAccumulate("walkInstr", Mux(out.commits.isWalk, PopCount(out.commits.walkValid), 0.U))
    XSPerfAccumulate("walkCycleTotal", stateWalk)
    XSPerfAccumulate("waitRabWalkEnd", stateWalk && walkFinished && !rab.in.status.walkEnd)
    val walkCycle = RegInit(0.U(8.W))
    val waitRabWalkCycle = RegInit(0.U(8.W))
    walkCycle := Mux(in.redirect.valid, 0.U, Mux(stateWalk, walkCycle + 1.U, 0.U))
    waitRabWalkCycle := Mux(stateWalk && walkFinished, 0.U, Mux(stateWalk, walkCycle + 1.U, 0.U))

    XSPerfHistogram("walkRobCycleHist", walkCycle, stateWalk && walkFinished, 0, 32)
    XSPerfHistogram("walkRabExtraCycleHist", waitRabWalkCycle, stateWalk && walkFinished && rab.in.status.walkEnd, 0, 32)
    XSPerfHistogram("walkTotalCycleHist", walkCycle, stateWalk && normalStateNext, 0, 32)

    val deqNotWritebacked = robEntries(deqPtr.value).valid && !robEntries(deqPtr.value).isWritebacked
    val deqHeadInfo = debug_microOp(deqPtr.value).head
    val deqHeadInfoFuType = deqHeadInfo.fuType
    val deqUopCommitType = deqHeadInfo.commitType

    XSPerfAccumulate("waitAluCycle", deqNotWritebacked && deqHeadInfoFuType === FuType.alu.U)
    XSPerfAccumulate("waitMulCycle", deqNotWritebacked && deqHeadInfoFuType === FuType.mul.U)
    XSPerfAccumulate("waitDivCycle", deqNotWritebacked && deqHeadInfoFuType === FuType.div.U)
    XSPerfAccumulate("waitBrhCycle", deqNotWritebacked && deqHeadInfoFuType === FuType.brh.U)
    XSPerfAccumulate("waitJmpCycle", deqNotWritebacked && deqHeadInfoFuType === FuType.jmp.U)
    XSPerfAccumulate("waitLinkCycle", deqNotWritebacked && deqHeadInfoFuType === FuType.link.U)
    XSPerfAccumulate("waitCsrCycle", deqNotWritebacked && deqHeadInfoFuType === FuType.csr.U)
    XSPerfAccumulate("waitFenCycle", deqNotWritebacked && deqHeadInfoFuType === FuType.fence.U)
    XSPerfAccumulate("waitBkuCycle", deqNotWritebacked && deqHeadInfoFuType === FuType.bku.U)
    XSPerfAccumulate("waitLduCycle", deqNotWritebacked && deqHeadInfoFuType === FuType.ldu.U)
    XSPerfAccumulate("waitStuCycle", deqNotWritebacked && deqHeadInfoFuType === FuType.stu.U)
    XSPerfAccumulate("waitAtmCycle", deqNotWritebacked && deqHeadInfoFuType === FuType.mou.U)

    XSPerfAccumulate("waitfaluCycle", deqNotWritebacked && deqHeadInfoFuType === FuType.falu.U)
    XSPerfAccumulate("waitfmulCycle", deqNotWritebacked && deqHeadInfoFuType === FuType.fmul.U)
    XSPerfAccumulate("waitfcvtCycle", deqNotWritebacked && deqHeadInfoFuType === FuType.fcvt.U)
    XSPerfAccumulate("waitfDivSqrtCycle", deqNotWritebacked && deqHeadInfoFuType === FuType.fDivSqrt.U)
    XSPerfAccumulate("waitfcmpCycle", deqNotWritebacked && deqHeadInfoFuType === FuType.fcmp.U)

    XSPerfAccumulate("waitVfmacCycle", deqNotWritebacked && deqHeadInfoFuType === FuType.vfmac.U)
    XSPerfAccumulate("waitVfdivCycle", deqNotWritebacked && deqHeadInfoFuType === FuType.vfdiv.U)

    XSPerfAccumulate("waitNormalCycle", deqNotWritebacked && deqUopCommitType === CommitType.NORMAL)
    XSPerfAccumulate("waitBranchCycle", deqNotWritebacked && FuType.isBrh(deqHeadInfoFuType))
    XSPerfAccumulate("waitLoadCycle", deqNotWritebacked   && deqUopCommitType === CommitType.LOAD)
    XSPerfAccumulate("waitStoreCycle", deqNotWritebacked  && deqUopCommitType === CommitType.STORE)
    XSPerfReference("robHeadPC",
      RegEnable(commitDebugInfo(0).debug_pc.getOrElse(0.U),
                0.U,
                out.commits.isCommit && out.commits.commitValid(0)))
    XSPerfAccumulate("commitCompressCntAll", PopCount(out.commits.commitValid.zip(commitInstrCntByEntry).map { case (valid, instrCnt) => out.commits.isCommit && valid && instrCnt > 1.U }))
    (1 to RenameWidth).foreach(i =>
      XSPerfAccumulate(s"commitCompressCnt${i}", PopCount(out.commits.commitValid.zip(commitInstrCntByEntry).map { case (valid, instrCnt) => out.commits.isCommit && valid && instrCnt === i.U }))
    )
    XSPerfAccumulate("compressSize", out.commits.commitValid.zip(commitInstrCntByEntry).map { case (valid, instrCnt) => Mux(out.commits.isCommit && valid && instrCnt > 1.U, instrCnt, 0.U) }.reduce(_ +& _))
    val compressTypeIsNORMAL = out.commits.commitValid.zip(out.commits.info).map(x => x._1 && CompressType.isNORMAL(x._2.entryPairType))
    val compressTypeIsCC = out.commits.commitValid.zip(out.commits.info).map(x => x._1 && CompressType.isCC(x._2.entryPairType))
    val compressTypeIsCS = out.commits.commitValid.zip(out.commits.info).map(x => x._1 && CompressType.isCS(x._2.entryPairType))
    val compressTypeIsSC = out.commits.commitValid.zip(out.commits.info).map(x => x._1 && CompressType.isSC(x._2.entryPairType))
    XSPerfAccumulate("compressType_NORMAL", ifCommit(PopCount(compressTypeIsNORMAL)))
    XSPerfAccumulate("compressType_CC", ifCommit(PopCount(compressTypeIsCC)))
    XSPerfAccumulate("compressType_CS", ifCommit(PopCount(compressTypeIsCS)))
    XSPerfAccumulate("compressType_SC", ifCommit(PopCount(compressTypeIsSC)))
    XSPerfAccumulate("RobEntriesCommited", ifCommit(PopCount(out.commits.commitValid)))

    // By CommitType
    val commitIsNormal = commitDebugInfo.map(_.commitType.map(_ === CommitType.NORMAL).getOrElse(false.B))

    XSPerfAccumulate("NoCompressIsLoad", ifCommit(PopCount(compressTypeIsNORMAL.zip(commitIsLoad).map(x => x._1 && x._2))))
    XSPerfAccumulate("NoCompressIsStore", ifCommit(PopCount(compressTypeIsNORMAL.zip(commitIsStore).map(x => x._1 && x._2))))
    XSPerfAccumulate("NoCompressIsBranch", ifCommit(PopCount(compressTypeIsNORMAL.zip(commitIsBranch).map(x => x._1 && x._2))))
    XSPerfAccumulate("NoCompressIsNORMAL", ifCommit(PopCount(compressTypeIsNORMAL.zip(commitIsNormal).map(x => x._1 && x._2))))

    // By FuType
    for (fuType <- FuType.functionNameMap.keys) {
      val fuName = FuType.functionNameMap(fuType)
      val commitIsFuType = compressTypeIsNORMAL.zip(deqPtrVec.map(ptr => debug_microOp(ptr.value).head)).map {
        case (commit, uop) => commit && uop.fuType === fuType.U
      }
      XSPerfAccumulate(s"NoCompress_$fuName", ifCommit(PopCount(commitIsFuType)))
      val NoCompress_Source = commitIsFuType.zip(commitDebugInfo).map {
        case (valid, info) =>
          val noEnoughInstr  = valid && info.noCompressReason.map(_ === NoCompressReason.noEnoughInstr).getOrElse(false.B)
          val flushedHalf    = valid && info.noCompressReason.map(_ === NoCompressReason.flushedHalf).getOrElse(false.B)
          val cannotCompress = valid && info.noCompressReason.map(_ === NoCompressReason.cannotCompress).getOrElse(false.B)
          (noEnoughInstr, flushedHalf, cannotCompress)
      }
      XSPerfAccumulate(s"NoCompress_${fuName}_by_noEnoughInstr", ifCommit(PopCount(NoCompress_Source.map(_._1))))
      XSPerfAccumulate(s"NoCompress_${fuName}_by_flushedHalf", ifCommit(PopCount(NoCompress_Source.map(_._2))))
      XSPerfAccumulate(s"NoCompress_${fuName}_by_cannotCompress", ifCommit(PopCount(NoCompress_Source.map(_._3))))
    }

    val dispatchLatency = commitDebugUop.map(uop => debugMeta(uop).perfDebugInfo.dispatchTime - debugMeta(uop).perfDebugInfo.renameTime)
    val enqRsLatency = commitDebugUop.map(uop => debugMeta(uop).perfDebugInfo.enqRsTime - debugMeta(uop).perfDebugInfo.dispatchTime)
    val selectLatency = commitDebugUop.map(uop => debugMeta(uop).perfDebugInfo.selectTime - debugMeta(uop).perfDebugInfo.enqRsTime)
    val issueLatency = commitDebugUop.map(uop => debugMeta(uop).perfDebugInfo.issueTime - debugMeta(uop).perfDebugInfo.selectTime)
    val executeLatency = commitDebugUop.map(uop => debugMeta(uop).perfDebugInfo.writebackTime - debugMeta(uop).perfDebugInfo.issueTime)
    val rsFuLatency = commitDebugUop.map(uop => debugMeta(uop).perfDebugInfo.writebackTime - debugMeta(uop).perfDebugInfo.enqRsTime)
    val commitLatency = commitDebugUop.map(uop => timer - debugMeta(uop).perfDebugInfo.writebackTime)
    val tlbLatency = commitDebugUop.map(uop => debugMeta(uop).perfDebugInfo.tlbRespTime - debugMeta(uop).perfDebugInfo.tlbFirstReqTime)

    def latencySum(cond: Seq[Bool], latency: Seq[UInt]): UInt = {
      cond.zip(latency).map(x => Mux(x._1, x._2, 0.U)).reduce(_ +& _)
    }

    for (fuType <- FuType.functionNameMap.keys) {
      val fuName = FuType.functionNameMap(fuType)
      val commitIsFuType = commitSlotValid.zip(commitDebugUop).map(x => x._1 && x._2.fuType === fuType.U)
      XSPerfRolling(s"ipc_futype_${fuName}", ifCommit(PopCount(commitIsFuType)), 1000, clock, reset)
      XSPerfAccumulate(s"${fuName}_instr_cnt", ifCommit(PopCount(commitIsFuType)))
      XSPerfAccumulate(s"${fuName}_latency_dispatch", ifCommit(latencySum(commitIsFuType, dispatchLatency)))
      XSPerfAccumulate(s"${fuName}_latency_enq_rs", ifCommit(latencySum(commitIsFuType, enqRsLatency)))
      XSPerfAccumulate(s"${fuName}_latency_select", ifCommit(latencySum(commitIsFuType, selectLatency)))
      XSPerfAccumulate(s"${fuName}_latency_issue", ifCommit(latencySum(commitIsFuType, issueLatency)))
      XSPerfAccumulate(s"${fuName}_latency_execute", ifCommit(latencySum(commitIsFuType, executeLatency)))
      XSPerfAccumulate(s"${fuName}_latency_enq_rs_execute", ifCommit(latencySum(commitIsFuType, rsFuLatency)))
      XSPerfAccumulate(s"${fuName}_latency_commit", ifCommit(latencySum(commitIsFuType, commitLatency)))
    }
    XSPerfAccumulate(s"redirect_use_snapshot", in.redirect.valid && in.snpt.useSnpt)

    RobDebugPerfState(commitDebugInfo, commitDebugUop, executeLatency, tlbLatency)
  }

  /**
   * Complex performance counters like TopDown
   */

  // TopDown IO logic stays outside `debugLayer` until follow-up PR #7490 isolates Backend TopDown.
  out.debugWaitForward.foreach(_ := hasWaitForward)
  out.debugBlockBackward.foreach(_ := hasBlockBackward)
  out.debugTopDown.toCore.robHeadVaddr.valid := debug_lsTopdownInfo(deqPtr.value).s1.vaddr_valid
  out.debugTopDown.toCore.robHeadVaddr.bits := debug_lsTopdownInfo(deqPtr.value).s1.vaddr_bits
  out.debugTopDown.toCore.robHeadPaddr.valid := debug_lsTopdownInfo(deqPtr.value).s2.paddr_valid
  out.debugTopDown.toCore.robHeadPaddr.bits := debug_lsTopdownInfo(deqPtr.value).s2.paddr_bits
  out.debugTopDown.toDispatch.robTrueCommit := ifCommitReg(trueCommitCnt)
  out.debugTopDown.toDispatch.robHeadLsIssue := debug_lsIssue(deqPtr.value)
  // No downstream consumer reads robHeadLqIdx; keep tied off outside debugLayer.
  out.debugTopDown.robHeadLqIdx := 0.U.asTypeOf(out.debugTopDown.robHeadLqIdx)

  val notIssue = !debug_lsIssue(deqPtr.value)
  val tlbReplay = in.debugTopDown.fromCore.fromMem.robHeadTlbReplay
  val tlbMiss = in.debugTopDown.fromCore.fromMem.robHeadTlbMiss
  val vioReplay = in.debugTopDown.fromCore.fromMem.robHeadLoadVio
  val mshrReplay = in.debugTopDown.fromCore.fromMem.robHeadLoadMSHR
  val l1Miss = in.debugTopDown.fromCore.fromMem.robHeadMissInDCache
  val l2Miss = in.debugTopDown.fromCore.l2MissMatch
  val l3Miss = in.debugTopDown.fromCore.l3MissMatch
  val ldReason = Mux(l3Miss, LoadMemStall.id.U,
    Mux(l2Miss, LoadL3Stall.id.U,
      Mux(l1Miss, LoadL2Stall.id.U,
        Mux(notIssue, MemNotReadyStall.id.U,
          Mux(tlbMiss, LoadTLBStall.id.U,
            Mux(tlbReplay, LoadTLBStall.id.U,
              Mux(mshrReplay, LoadMSHRReplayStall.id.U,
                Mux(vioReplay, LoadVioReplayStall.id.U,
                  LoadL1Stall.id.U))))))))

  val allIssueParams = backendParams.allIssueParams.filter(_.StdCnt == 0)
  val allExuParams = allIssueParams.map(_.exuBlockParams).flatten
  val allFuConfigs = allExuParams.map(_.fuConfigs).flatten.toSet.toSeq
  val sortedFuConfigs = allFuConfigs.sortBy(_.fuType.id)
  val sortedFulatency = sortedFuConfigs.map(_.latency.latencyVal.getOrElse(4).asUInt)
  val bypassLatency = 3.U
  val writeBackLatency = 1.U

  if (backendParams.topdownDebugEn) {
    val entryTopdown = Reg(Vec(RobSize, new RobTopdownDebugBundle))
    for (i <- 0 until RobSize) {
      when(allocatingByEntry(i)) {
        entryTopdown(i).connectEnq(enqBankSelectUops(i))
      }
    }
    val topdownRobInfoCollect = Module(new TopdownRobInfoCollect(backendParams.iqEntryNum, RobSize))
    topdownRobInfoCollect.io.in.zip(in.topdownIQInfoVec.get).foreach { case (sink, source) =>
      sink.valid := source.valid
      sink.robIdx := source.bits.robIdx.value
      sink.robFlag := source.bits.robIdx.flag
      sink.issued := source.bits.issued
      sink.cancelSource := source.bits.cancelSource
      sink.idealIssueTime := source.bits.idealIssueTime
    }
    val topdownRobCandidate = topdownRobInfoCollect.io.out
    for (i <- 0 until RobSize) {
      when(robEntries(i).valid) {
        val debug = entryTopdown(i)
        val hasWriteBack = robEntries(i).isWritebacked
        val isRobHead = i.U === deqPtr.value

        val topdownIQInfoCandidate = Mux(topdownRobCandidate(i).valid, topdownRobCandidate(i),
          0.U.asTypeOf(new TopdownRobInfo))
        val topdownIQInfoValid = topdownIQInfoCandidate.valid
        val topdownIQIssued = topdownIQInfoCandidate.issued
        val topdownIQIdealIssue = topdownIQInfoCandidate.idealIssueTime

        val topdownIQCancelSource = topdownIQInfoCandidate.cancelSource

        val topdownIssuedUpdate = topdownIQIssued || debug.topdownIssued
        val topdownCanceled = !topdownIQIssued && debug.topdownIssued && topdownIQInfoValid &&
          topdownIQCancelSource =/= IQCancelSource.none
        val topdownCanceledUpdate = topdownCanceled || debug.topdownCanceled
        val topdownRobHeadUpdate = isRobHead || debug.topdownRobHead
        val topdownIdealIssueUpdate = topdownIQIdealIssue || debug.topdownIdealIssue
        val topdownCancelSrcUpdate = Mux(topdownCanceled, topdownIQCancelSource,
          debug.topdownCancelSource)
        val topdownCancelTimeUpdate = topdownCanceled
        debug.topdownCanceled := topdownCanceledUpdate
        debug.topdownIssued := topdownIssuedUpdate
        debug.topdownRobHead := topdownRobHeadUpdate
        debug.topdownIdealIssue := topdownIdealIssueUpdate

        debug.topdownIssueTime := Mux(hasWriteBack, 0.U,
          debug.topdownIssueTime +& topdownIssuedUpdate)
        debug.topdownLastIssueTime := Mux(hasWriteBack, 0.U,
          Mux(topdownCanceled, 0.U,
            debug.topdownLastIssueTime +& topdownIssuedUpdate)
        )
        debug.topdownRobHeadTime := Mux(hasWriteBack, 0.U,
          debug.topdownRobHeadTime +& topdownRobHeadUpdate)
        // only caculate rising edge of ideal issue
        debug.topdownIdealIssueTime := Mux(hasWriteBack, 0.U,
          Mux(topdownIQIdealIssue && !debug.topdownIdealIssue, 1.U,
            debug.topdownIdealIssueTime +& debug.topdownIdealIssue)
        )
        debug.topdownCancelSource := topdownCancelSrcUpdate
        debug.topdownCancelTimeVec.zipWithIndex.foreach { case (cancelTime, index) =>
          val cancelMatch = topdownCancelSrcUpdate === index.asUInt
          cancelTime := Mux(hasWriteBack, 0.U,
            Mux(topdownCanceled && cancelMatch, debug.topdownCancelTimeVec(index) + debug.topdownLastIssueTime + 1.U,
              debug.topdownCancelTimeVec(index) +& (cancelMatch & topdownCancelTimeUpdate)))
        }
      }
    }
    out.debugRobHeadStall.foreach { case stall =>
      val deqEntry = robEntries(deqPtr.value)
      val debug = entryTopdown(deqPtr.value)
      val deqEntryNormalLatency = Mux1H(debug.debug_fuType, sortedFulatency) +& bypassLatency +& writeBackLatency
      val issueTime = debug.topdownIssueTime
      val lastIssueTime = debug.topdownLastIssueTime
      val idealIssueTime = debug.topdownIdealIssueTime
      val robHeadTime = debug.topdownRobHeadTime

      val topdownIQInfoCandidate = topdownRobCandidate(deqPtr.value)
      val issued = topdownIQInfoCandidate.issued && topdownIQInfoCandidate.valid

      when(deqEntry.valid) {
        assert(issueTime >= lastIssueTime)
        assert(issueTime <= idealIssueTime)
      }
      val waitTime = idealIssueTime - robHeadTime
      val idealWaitTime = idealIssueTime - issueTime
      val robHeadFutype = debug.debug_fuType
      val robHeadExecStall = deqEntry.valid && (lastIssueTime > deqEntryNormalLatency) && (lastIssueTime > waitTime)
      val robHeadNotIssued = deqEntry.valid && (!debug.topdownIssued && !issued)
      val robHeadIssueCancel = deqEntry.valid && debug.topdownCanceled && (issueTime > deqEntryNormalLatency)
      // issueDelay priority than cancel; only calculate idealWaitTime stall
      val robHeadIssueDelay = deqEntry.valid && (idealIssueTime > deqEntryNormalLatency) &&
        (robHeadTime < idealWaitTime)
      val robHeadExecStallReason = MuxCase(OtherNotReadyStall.id.U, Seq(
        FuType.isAMO(robHeadFutype)          -> AtomicStall.id.U          ,
        FuType.isStore(robHeadFutype)        -> StoreStall.id.U           ,
        FuType.isLoad(robHeadFutype)         -> ldReason                  ,
        FuType.isDivSqrt(robHeadFutype)      -> DivStall.id.U             ,
        FuType.isInt(robHeadFutype)          -> IntNotReadyStall.id.U     ,
        FuType.isFArith(robHeadFutype)       -> FPNotReadyStall.id.U      ,
      ))

      val cancelTimeVec = debug.topdownCancelTimeVec
      val cancelTimeFixVec = debug.topdownCancelTimeFixVec
      val fixedCancelTimeVec = cancelTimeVec.zip(cancelTimeFixVec).map { case (time, fix) =>
        Mux(time < fix, 0.U, Mux((time === fix) && time.orR, 1.U, time - fix))
      }
      val maxCancelTime = fixedCancelTimeVec.reduce { (a, b) => Mux(a > b, a, b) }
      val maxCancelTimeVec = VecInit(fixedCancelTimeVec.map(_ === maxCancelTime)).asUInt
      val lastMaxCancelTimeOH = Reverse(PriorityEncoderOH(Reverse(maxCancelTimeVec)))
      val lastMaxIdx = OHToUInt(lastMaxCancelTimeOH)
      val cancelTimeFixUpdateVec = VecInit(cancelTimeFixVec.zip(lastMaxCancelTimeOH.asBools).map {
        case (time, hit) => time +& hit
      })

      dontTouch(VecInit(lastMaxCancelTimeOH.asBools))

      val cancelStallReason = MuxCase(IssueCancelStallOther.id.U, Seq(
        IQCancelSource.isog0(lastMaxIdx) -> IssueCancelStallOg0.id.U  ,
        IQCancelSource.isog1(lastMaxIdx) -> IssueCancelStallOg1.id.U  ,
        IQCancelSource.isld(lastMaxIdx)  -> IssueCancelStallLd.id.U   ,
        IQCancelSource.isst(lastMaxIdx)  -> IssueCancelStallSt.id.U   ,
      ))
      debug.topdownCancelTimeFixVec := cancelTimeFixUpdateVec

      stall.valid := robHeadExecStall || robHeadNotIssued || robHeadIssueCancel || robHeadIssueDelay
      stall.bits := MuxCase(BackendOtherCoreStall.id.U, Seq(
        robHeadNotIssued                    -> RobHeadNotIssued.id.U     ,
        robHeadExecStall                    -> robHeadExecStallReason    ,
        robHeadIssueDelay                   -> IssueDelayStall.id.U      ,
        robHeadIssueCancel                  -> cancelStallReason         ,
      ))
    }
  }

  // connect rolling outside
  out.debugRolling.robTrueCommit := ifCommitReg(trueCommitCnt)

  /**
   * PerfCCT instruction timeline and database logging (pre-silicon)
   */
  private def emitDebugDb(dbg: RobDebugState, perf: RobDebugPerfState): Unit = {
    import dbg._
    import perf._
    for (i <- 0 until RobCommitWidth) {
      val deqDebugInst = debug_microOp(deqPtrVec(i).value).head
      deqDebugInst.debug.flatMap(_.debug_seqNum).foreach { seqNum =>
        PerfCCT.commitInstMeta(
          order_id = i.U,
          sn = seqNum.seqNum,
          block_size = commitInstrCntByEntry(i),
          en = out.commits.isCommit && out.commits.commitValid(i),
          clock = clock,
          reset = reset
        )
      }
    }

    if (backendParams.perfCCTEn) {
      PerfCCT.tick(clock, reset)
      in.writeback.foreach { wb =>
        wb.bits.debug_seqNum.foreach { seqNum =>
          PerfCCT.updateInstPos(
            seq = seqNum,
            pos = PerfCCT.InstPos.AtWriteVal.id.U,
            en = wb.valid,
            clock = clock,
            reset = reset
          )
        }
      }
    }

    /**
     * Rolling to capture statistics to database:
     * */

    utility.VerificationLayers.db {
      val debug_lsInfo = RegInit(VecInit(Seq.fill(RobSize)(DebugLsInfo.init)))
      for (i <- 0 until RenameWidth) {
        when(enqEntryResetVec(i)) {
          debug_lsInfo(in.enq.req(i).bits.robIdx.value) := DebugLsInfo.init
        }
      }

      // log when writeback
      if (!env.FPGAPlatform) {
        val instTableName = "InstTable" + p(XSCoreParamsKey).HartId.toString
        val instSiteName = "Rob" + p(XSCoreParamsKey).HartId.toString
        val debug_instTable = ChiselDB.createTable(instTableName, new InstInfoEntry, basicDB = true)

        // Load/store pipeline observations.
        for (i <- 0 until (LduCnt + StaCnt)) {
          debug_lsInfo(in.debug_ls.debugLsInfo(i).s1_robIdx).s1SignalEnable(in.debug_ls.debugLsInfo(i))
          debug_lsInfo(in.debug_ls.debugLsInfo(i).s2_robIdx).s2SignalEnable(in.debug_ls.debugLsInfo(i))
          debug_lsInfo(in.debug_ls.debugLsInfo(i).s3_robIdx).s3SignalEnable(in.debug_ls.debugLsInfo(i))
        }

        for (wb <- in.writeback) {
          when(wb.valid) {
            val debug_instData = Wire(new InstInfoEntry)
            val idx = wb.bits.robIdx.value
            debug_instData.robIdx := idx
            debug_instData.dvaddr := wb.bits.debug.vaddr
            debug_instData.dpaddr := wb.bits.debug.paddr
            debug_instData.issueTime := wb.bits.perfDebugInfo.get.issueTime
            debug_instData.writebackTime := wb.bits.perfDebugInfo.get.writebackTime
            debug_instData.dispatchLatency := wb.bits.perfDebugInfo.get.dispatchTime - wb.bits.perfDebugInfo.get.renameTime
            debug_instData.enqRsLatency := wb.bits.perfDebugInfo.get.enqRsTime - wb.bits.perfDebugInfo.get.dispatchTime
            debug_instData.selectLatency := wb.bits.perfDebugInfo.get.selectTime - wb.bits.perfDebugInfo.get.enqRsTime
            debug_instData.issueLatency := wb.bits.perfDebugInfo.get.issueTime - wb.bits.perfDebugInfo.get.selectTime
            debug_instData.executeLatency := wb.bits.perfDebugInfo.get.writebackTime - wb.bits.perfDebugInfo.get.issueTime
            debug_instData.rsFuLatency := wb.bits.perfDebugInfo.get.writebackTime - wb.bits.perfDebugInfo.get.enqRsTime
            debug_instData.tlbLatency := wb.bits.perfDebugInfo.get.tlbRespTime - wb.bits.perfDebugInfo.get.tlbFirstReqTime
            debug_instData.exceptType := wb.bits.exceptionVec.asUInt
            debug_instData.lsInfo := debug_lsInfo(idx)
            // debug_instData.globalID := wb.bits.uop.ctrl.debug_globalID
            // debug_instData.instType := wb.bits.uop.ctrl.fuType
            // debug_instData.ivaddr := wb.bits.uop.cf.pc
            // debug_instData.mdpInfo.ssid := wb.bits.uop.cf.ssid
            // debug_instData.mdpInfo.waitAllStore := wb.bits.uop.cf.loadWaitStrict && wb.bits.uop.cf.loadWaitBit
            debug_instTable.log(
              data = debug_instData,
              en = wb.valid,
              site = instSiteName,
              clock = clock,
              reset = reset
            )
          }
        }
      }

      // log when committing
      val load_debug_table = ChiselDB.createTable("LoadDebugTable" + p(XSCoreParamsKey).HartId.toString, new LoadInfoEntry, basicDB = true)
      for (i <- 0 until RobCommitWidth) {
        val commit_index = out.commits.robIdx(i).value
        for (j <- 0 until 2) {
          val slot = 2 * i + j
          val uop = commitDebugUop(slot)
          val log_enable = out.commits.isCommit && commitSlotValid(slot) && uop.commitType === CommitType.LOAD
          val load_debug_data = Wire(new LoadInfoEntry)

          load_debug_data.pc := debugMeta(uop).pc
          load_debug_data.vaddr := debug_lsTopdownInfo(commit_index).s1.vaddr_bits
          load_debug_data.paddr := debug_lsTopdownInfo(commit_index).s2.paddr_bits
          load_debug_data.cacheMiss := debug_lsTopdownInfo(commit_index).s2.first_real_miss
          load_debug_data.tlbQueryLatency := tlbLatency(slot)
          load_debug_data.exeLatency := executeLatency(slot)

          load_debug_table.log(
            data = load_debug_data,
            en = log_enable,
            site = "LoadDebugTable",
            clock = clock,
            reset = reset
          )
        }
      }

      /**
       * TIP simulation statistics
       */
      val tip_computing :: tip_stalled :: tip_walk :: tip_drained :: Nil = Enum(4)
      val tip_state = WireInit(0.U(4.W))
      when(!isEmpty) {  // One or more inst in ROB
        when(stateWalk || in.redirect.valid) {
          tip_state := tip_walk
        }.elsewhen(out.commits.isCommit && PopCount(out.commits.commitValid) =/= 0.U) {
          tip_state := tip_computing
        }.otherwise {
          tip_state := tip_stalled
        }
      }.otherwise {
        tip_state := tip_drained
      }
      val tip_table = ChiselDB.createTable("Tip_" + p(XSCoreParamsKey).HartId.toString, new TipEntry)
      val tip_data = Wire(new TipEntry())
      tip_data.state := tip_state
      tip_data.commits.isCommit := out.commits.isCommit
      tip_data.commits.commitValid := out.commits.commitValid
      tip_data.commits.isWalk := out.commits.isWalk
      tip_data.commits.walkValid := out.commits.walkValid
      tip_data.commits.robIdx := out.commits.robIdx
      for (i <- 0 until RobCommitWidth) {
        connectSamePort(tip_data.commits.info(i), out.commits.info(i))
        tip_data.commits.info(i).connectCommitDebug(commitDebugInfo(i))
      }
      tip_data.redirect := in.redirect
      tip_data.redirect_pc := debugMeta(debug_microOp(in.redirect.bits.robIdx.value)(slotIndex(in.redirect.bits.robIdx))).pc
      tip_data.debugLsInfo := debug_lsInfo(deqPtr.value)
      tip_table.log(tip_data, true.B, "", clock, reset)
    }
  }

  /**
   * Difftest
   */
  val hasCommit = out.commits.isCommit && out.commits.commitValid.asUInt.orR
  val diffCommit = Option.when(backendParams.basicDebugEn) {
    utility.VerificationLayers.expose(new DiffRatStateBuffer.Commits, utility.VerificationLayers.DiffTest) { commit =>
      val commitRobIdx = commit.newest
      val commitRobIdxVec = commit.slots
      val retiredSlotPtrs = out.commits.robIdx.zip(out.commits.info).map { case (ptr, info) =>
        val retired = WireDefault(ptr)
        retired.isFormer := CompressType.isNORMAL(info.entryPairType)
        retired
      }
      val newestCommit = PriorityMuxDefault(
        out.commits.commitValid.zip(retiredSlotPtrs).reverse,
        deqPtr
      )
      commitRobIdx.valid := hasCommit || deqVlsExcpNeedCommit
      commitRobIdx.bits := Mux(deqVlsExcpNeedCommit, deqPtr.asFormer, newestCommit)
      assert(!(deqVlsExcpNeedCommit && hasCommit), "VLS and normal commits overlap")
      for (i <- 0 until RobCommitWidth) {
        commitRobIdxVec(i).valid := out.commits.isCommit && out.commits.commitValid(i) &&
          !deqVlsExcpNeedCommit
        commitRobIdxVec(i).bits := retiredSlotPtrs(i)
      }
      when(deqVlsExcpNeedCommit) {
        commitRobIdxVec.head.valid := true.B
        commitRobIdxVec.head.bits := deqPtr.asFormer
      }
    }
  }

  private def emitDebugDiff(dbg: RobDebugState, perf: RobDebugPerfState): Unit = {
    import dbg._
    import perf._

    // A latter exception flushes itself but preserves its older former slot.
    // Hold only the difftest observation until that slot really retires after walk.
    if (env.EnableDifftest || env.AlwaysBasicDiff) {
      utility.VerificationLayers.expose(
        Rob.DiffRetirementKey,
        new Rob.DiffRetirement,
        utility.VerificationLayers.DiffTest,
      ) { retirement =>
        val pending = RegInit(false.B)
        val pendingPtr = Reg(new RobPtr)
        val release = pending && out.commits.isCommit && out.commits.commitValid.head &&
          deqPtr.isSameEntry(pendingPtr)
        when(excpHappen && !excpIsFormer) {
          assert(!pending, "A latter exception observation is already pending")
          assert(!excpUopInfo.isVectorMemory, "Vector memory instructions must not be compressed")
          pending := true.B
          pendingPtr := deqPtr
        }.elsewhen(release) {
          pending := false.B
        }
        when(release) {
          assert(CompressType.isNORMAL(out.commits.info.head.entryPairType))
          assert(commitHeadEntry.slotNeedFlush(1), "Downgraded entry must retain slotNeedFlush(1) to retire alone")
          assert(PopCount(out.commits.commitValid) === 1.U)
          assert(deqPtrVecNext.head.isSameEntry(deqPtr.addEntries(1.U)),
            "Dequeue pointer must advance by exactly one entry on latter-exception release")
        }
        retirement.release := release
        retirement.hasCommit := hasCommit
        retirement.headCommit := out.commits.isCommit && out.commits.commitValid.head
        val excpDebug = debugMeta(Mux(excpIsFormer,
          debug_microOp(deqPtr.value)(0), debug_microOp(deqPtr.value)(1)))
        retirement.exceptionInst := RegEnable(excpDebug.instr, excpHappen)
      }
    }

    if (env.EnableDifftest || env.AlwaysBasicDiff) utility.VerificationLayers.diff {
      val instrCntReg = RegInit(0.U(64.W))
      val instrCnt = instrCntReg + retireCounter
      when(isCommitReg){
        instrCntReg := instrCnt
      }

      val wdata = Wire(Vec(2 * RobCommitWidth, UInt(XLEN.W)))
      val wpc = Wire(Vec(2 * RobCommitWidth, UInt(XLEN.W)))

      for (i <- 0 until RobCommitWidth; j <- 0 until 2) {
        val idx = deqPtrVec(i).value
        wdata(2 * i + j) := debug_exuData(idx)(j)
        wpc(2 * i + j) := SignExt(debugMeta(commitDebugUop(2 * i + j)).pc, XLEN)
      }

      // Keep the mainline debug payload, independently sampled at each slot head.
      val fullBasicDiff = env.EnableDifftest || env.FullBasicDiff
      val dt_basicDebug = Reg(Vec(RobSize, Vec(2, new BasicDebugInfo)))
      val dt_pcTransType = Option.when(fullBasicDiff)(Reg(Vec(RobSize, Vec(2, new AddrTransType))))
      val dt_exuDebug = Reg(Vec(RobSize, Vec(2, new DebugBundle)))
      // Share vector destination history across all commit lanes.
      val debug_VecOtherPdest = Option.when(fullBasicDiff) {
        RegInit(VecInit.fill(RobSize)(VecInit.fill(8)(0.U(PhyRegIdxWidth.W))))
      }

      for (i <- 0 until RenameWidth) {
        when(enqSlotWriteVec(i)) {
          val uop = in.enq.req(i).bits
          val ptr = uop.robIdx.value
          val slot = slotIndex(uop.robIdx)
          dt_basicDebug(ptr)(slot).connectBasicDebug(uop)
          dt_pcTransType.foreach(_(ptr)(slot) := in.debugInstrAddrTransType)
          // A slot with no EXU writeback must not inherit a previous skip reason.
          dt_exuDebug(ptr)(slot).isMMIO := false.B
          dt_exuDebug(ptr)(slot).isNCIO := false.B
          dt_exuDebug(ptr)(slot).isPerfCnt := false.B
        }
      }
      for (wb <- in.writeback) {
        when(wb.valid) {
          dt_exuDebug(wb.bits.robIdx.value)(slotIndex(wb.bits.robIdx)) := wb.bits.debug
        }
      }

      for (i <- 0 until RobCommitWidth; j <- 0 until 2) {
        val index = 2 * i + j
        val ptr = deqPtrVec(i).value
        val uop = commitDebugUop(index)
        val uopDebug = debugMeta(uop)
        val exuOut = dt_exuDebug(ptr)(j)
        val basicDebug = dt_basicDebug(ptr)(j)
        val ordinaryValid = out.commits.isCommit && commitSlotValid(index)
        val slotInstrCount = if (j == 0) {
          Mux(CompressType.isNORMAL(out.commits.info(i).entryPairType), instrSizeCommit(i), formerInstrCntCommit(i))
        } else {
          latterInstrCntCommit(i)
        }
        val skip = !basicDebug.eliminatedMove && exuOut.isSkipDiff
        val isVLoad = uop.isVectorMemory && FuType.isLoad(uop.fuType)
        val diffMaxPhyRegs = Seq(MaxPhyRegs, 2 * (V0PhyRegs + VfPhyRegs)).max
        val difftest = DifftestModule(new DiffInstrCommit(diffMaxPhyRegs), delay = 3, dontCare = true)
        difftest.coreid := in.hartId
        difftest.index := index.U
        difftest.valid := ordinaryValid
        difftest.skip := ordinaryValid && skip
        difftest.isRVC := ordinaryValid && uop.isRVC
        difftest.rfwen := ordinaryValid && uop.rfWen && basicDebug.ldest =/= 0.U
        difftest.fpwen := ordinaryValid && basicDebug.fpWen
        difftest.vecwen := ordinaryValid && basicDebug.vecWen
        difftest.v0wen := ordinaryValid && (basicDebug.v0Wen || isVLoad && basicDebug.vd === 0.U)
        difftest.wpdest := basicDebug.pdest
        difftest.wdest := Mux(isVLoad, basicDebug.vd, basicDebug.ldest)
        difftest.nFused := Mux(ordinaryValid, slotInstrCount - 1.U, 0.U)
        when(ordinaryValid) {
          assert(slotInstrCount >= 1.U)
        }
        if (fullBasicDiff) {
          // Vector instructions are never compressed; retain mainline vector mapping.
          difftest.otherwpdest := debug_VecOtherPdest.get(ptr).zipWithIndex.flatMap { case (pdest, idx) =>
            val vecDest = if (idx == 0) Mux(difftest.v0wen, pdest, pdest + V0PhyRegs.U)
              else pdest + V0PhyRegs.U
            val splitDest = (vecDest << 1).asUInt
            Seq(splitDest, splitDest + 1.U)
          }
          val pcTransType = dt_pcTransType.get(ptr)(j)
          difftest.pc := pcTransType.extend(uopDebug.pc, XLEN)
          difftest.instr := uopDebug.instr
          difftest.robIdx := ZeroExt(ptr, 10)
          difftest.lqIdx := ZeroExt(debug_lqIdx(ptr)(j).value, 7)
          difftest.sqIdx := ZeroExt(debug_sqIdx(ptr)(j).value, 7)
          difftest.isLoad := ordinaryValid && uop.commitType === CommitType.LOAD
          difftest.isStore := ordinaryValid && uop.commitType === CommitType.STORE
        }
        if (env.EnableDifftest) {
          val difftestLoadEvent = DifftestModule(new DiffLoadEvent, delay = 3)
          val isLoad = FuType.isLoad(uop.fuType) && !LSUOpType.isPrefetch(uop.fuOpType)
          val loadCheck = (FuType.isAMO(uop.fuType) || isLoad || isVLoad) && !skip
          difftestLoadEvent.coreid := in.hartId
          difftestLoadEvent.index := index.U
          difftestLoadEvent.valid := ordinaryValid && loadCheck
          difftestLoadEvent.paddr := exuOut.paddr
          difftestLoadEvent.opType := LSUOpType.formLoadEventOpcode(FuType.isAMO(uop.fuType), uop.fuOpType)
          difftestLoadEvent.isAtomic := FuType.isAMO(uop.fuType)
          difftestLoadEvent.isLoad := isLoad
          difftestLoadEvent.isVLoad := isVLoad
        }
      }

      val trapVec = commitSlotValid.zip(commitDebugUop).map { case (valid, uop) =>
        out.commits.isCommit && valid && uop.isXSTrap
      }
      val hitTrap = trapVec.reduce(_ || _)
      val difftest = DifftestModule(new DiffTrapEvent, dontCare = true)
      difftest.coreid := in.hartId
      difftest.hasTrap := hitTrap
      difftest.cycleCnt := timer
      difftest.instrCnt := instrCnt
      difftest.hasWFI := hasWFI

      if (env.EnableDifftest || env.FullBasicDiff) {
        val trapCode = PriorityMux(wdata.zip(trapVec).map(x => x._2 -> x._1))
        val trapPC = SignExt(PriorityMux(wpc.zip(trapVec).map(x => x._2 -> x._1)), XLEN)
        difftest.code := trapCode
        difftest.pc := trapPC
      }
    }

    // store event difftest information
    if (env.EnableDifftest) {
      utility.VerificationLayers.expose(
        Rob.StoreDiffKey,
        new RobStoreDiffInfo,
        utility.VerificationLayers.DiffTest,
      ) { info =>
        for (i <- 0 until RobSize) {
          info.pc(i)(0) := debugMeta(debug_microOp(i)(0)).pc
          info.pc(i)(1) := debugMeta(debug_microOp(i)(1)).pc
          info.storeOffset(i) := decodeTraceInstrCount(robEntries(i).traceBlockInPipe.iretire) - 1.U
        }
        info.deqPtr := deqPtr
      }
    }


    if (env.EnableDifftest || env.FullBasicDiff) {
      commitDebugInfo.map(info => dontTouch(WireInit(info.debug_pc.get)))
    }
  }

  debugLayer {
    val dbg = initDebugState()
    val perf = emitDebugPerf(dbg)
    emitDebugDb(dbg, perf)
    emitDebugDiff(dbg, perf)
  }

  // Keep extension-plugin commit PC outside debugLayer so HasExtExec builds remain layer-safe.
  out.diffCommitPc.foreach { diffCommitPc =>
    val extPc = Reg(Vec(RobSize, UInt(VAddrBits.W)))
    val extPcTransType = Reg(Vec(RobSize, new AddrTransType))
    for (i <- 0 until RenameWidth) {
      val uop = in.enq.req(i).bits
      when(enqSlotWriteVec(i) && uop.robIdx.isFormer) {
        extPc(uop.robIdx.value) := debugMeta(uop).pc
        extPcTransType(uop.robIdx.value) := in.debugInstrAddrTransType
      }
    }
    for (i <- 0 until RobCommitWidth) {
      val ptr = deqPtrVec(i).value
      diffCommitPc(i) := extPcTransType(ptr).extend(extPc(ptr), XLEN)
    }
  }

  // dontTouch for debug
  if (backendParams.debugEn) {
    dontTouch(enqPtrVec)
    dontTouch(deqPtrVec)
    dontTouch(robEntries)
    dontTouch(deqCandidates)
    dontTouch(deqWindowOffsetOH)
    val excpWBsVec = MixedVecInit(excpWBs)
    dontTouch(excpWBsVec)
    dontTouch(commitSizeSum)
    dontTouch(walkSizeSum)
    dontTouch(destSizeSums)
    dontTouch(out.commits)
    dontTouch(commitIsVTypeVec)
    dontTouch(walkIsVTypeVec)
    dontTouch(walkPtr)
    dontTouch(walkRemaining)
    dontTouch(walkFinished)
  }

  // Returns the number of valid writebacks to this entry and slot in the current cycle.
  private def slotWritebackCount(entryIdx: UInt, isFormer: Bool): UInt =
    PopCount(in.writeback.map { wb =>
      wb.valid && wb.bits.robIdx.value === entryIdx && wb.bits.robIdx.isFormer === isFormer
    })

  // Returns the raw slot writeback count and asserts that it is at most maxCount.
  private def candidateWritebackCount(entryIdx: UInt, isFormer: Bool, maxCount: Int): UInt = {
    val count = slotWritebackCount(entryIdx, isFormer)
    assert(count <= maxCount.U, p"ROB entry $entryIdx writeback count $count exceeds $maxCount (isFormer=$isFormer)")
    count
  }

  // Returns one bit per excpWBs port, set for a valid exception, flushPipe, or replay hit on this entry.
  private def flushWritebackHitsFor(entryIdx: UInt): Seq[Bool] =
    excpWBs.zip(writebackNeedFlush).map { case (wb, needFlush) =>
      wb.valid && needFlush && wb.bits.robIdx.value === entryIdx
    }

  // Returns true if any valid branch writeback to this entry and slot reports taken.
  private def slotBranchTakenFor(entryIdx: UInt, isFormer: Bool): Bool =
    Cat(branchWBs.map { wb =>
      wb.valid && wb.bits.robIdx.value === entryIdx && wb.bits.robIdx.isFormer === isFormer &&
        wb.bits.redirect.get.bits.taken
    }).orR

  // Returns true if the current redirect targets this entry and would squash only its latter slot if paired.
  private def redirectDropsLatterFor(entryIdx: UInt): Bool =
    redirectFlushesLatterOnly && in.redirect.bits.robIdx.value === entryIdx

  // Returns true if a flush writeback or an enqueue adding RAB destinations hits this entry.
  // Commit needs a fresh array read to see the updated metadata.
  private def metadataUpdateFor(entryIdx: UInt): Bool = {
    val addingDest = Cat(enqUopHitsFor(entryIdx).zip(enqNeedWriteRFSeq).map { case (hit, writes) =>
      hit && writes
    }).orR
    Cat(flushWritebackHitsFor(entryIdx)).orR || addingDest
  }

}

object Rob {
  private val PerfEventCount = 19
  private val CriticalErrorCount = 1

  private[rob] class DeqCandidate(writebackPorts: Int)(implicit p: Parameters) extends XSBundle {
    val maxFormerWb = math.min(writebackPorts, MaxFormerNumWb) // Former-slot count limit.
    val maxLatterWb = math.min(writebackPorts, MaxLatterNumWb) // Latter-slot count limit.
    require(maxFormerWb > 0 && maxLatterWb > 0, "ROB dequeue candidate writeback counts require positive widths")

    val entry = new RobEntryBundle // Array snapshot for commit and walk.

    // Reread slotNeedFlush and counts after an exception, flushPipe, or replay
    // writeback, or realDestSize after an enqueue adds RAB destinations.
    val metadataChanged = Bool()
    val formerBranchTaken = Bool() // Taken hit used for unpaired entries.
    val latterBranchTaken = Bool() // Taken hit used for paired entries.
    val formerWb = UInt(log2Ceil(maxFormerWb + 1).W) // Former-slot writebacks in Select.
    val latterWb = UInt(log2Ceil(maxLatterWb + 1).W) // Latter-slot writebacks in Select.
  }

  class In(params: BackendParams)(implicit p: Parameters) extends XSBundle {
    // Core identity.
    val hartId = Input(UInt(hartIdLen.W))

    // Enqueue requests and admission responses.
    val enq = new RobEnqIO

    // ROB writeback reports with redirect filtering.
    val writeback: MixedVec[ValidIO[WriteBackRobBundle]] = Flipped(params.genWrite2RobBundles)

    // Accepted redirect.
    val redirect = Input(Valid(new Redirect))

    // Recovery snapshots.
    val snpt = Input(new SnapshotPort)

    // CSR control and trap state.
    val csr = new RobCSRInIO

    // Commit watchdog control.
    val commitStuckCheckEnable = Input(Bool())

    // Vector restart state.
    val vstartIsZero = Input(Bool())

    // Vector exception backpressure.
    val fromVecExcpMod = Input(new RobFromVecExcpModIO)

    // WFI control.
    val wfiEnable = Input(Bool())

    // Load/store debug events.
    val debug_ls = Flipped(new DebugLSIO)

    // LSQ enqueue observation.
    val debugEnqLsq = Input(new LsqEnqIO)

    // Head memory issue observation.
    val debugHeadLsIssue = Input(Bool())

    // Instruction address translation mode.
    val debugInstrAddrTransType = Input(new AddrTransType)

    // Core TopDown observations.
    val debugTopDown = new RobTopDownInIO

    // Issue queue TopDown samples.
    val topdownIQInfoVec = Option.when(backendParams.topdownDebugEn)(Input(Vec(backendParams.iqEntryNum, Flipped(ValidIO(new TopdownIQExtendedInfo())))))

    // Load pipeline TopDown samples.
    val lsTopdownInfo = Vec(params.LduCnt + params.HyuCnt, Input(new LsTopdownInfo))
  }

  class Out(params: BackendParams)(implicit p: Parameters) extends XSBundle {
    // ROB commit notifications.
    val commits = Output(new RobCommitIO)

    // Register mapping notifications.
    val rabCommits = Output(new RabCommitIO)

    // VL mapping notifications.
    val vlCommits = Output(new VlCommitBundle(RabCommitWidth))

    // ROB dequeue pointer status.
    val robDeqPtr = Output(new RobPtr)

    // Flush requests.
    val flushOut = ValidIO(new Redirect)
    val flushPcInfo = Output(new RobFlushPcInfo)

    // Precise exception reports.
    val exception = ValidIO(new ExceptionInfo)

    // Guest physical address requests and readback.
    val readGPAMemAddr = ValidIO(new RobGPAMemReadAddr)
    val readGPAMemData = Input(new GPAMemEntry)

    // CSR retirement side effects.
    val csr = new RobCSROutIO

    // Vector exception recovery.
    val toVecExcpMod = Output(new RobToVecExcpModIO)

    // Decode vector configuration.
    val toDecode = new RobToDecodeIO

    // Memory retirement and ordering feedback.
    val lsq = new RobLsqIO

    // WFI status.
    val cpuWfi = Output(Bool())

    // WFI requests and quiescence acknowledgments.
    val wfi = new RobWfiIO

    // Instruction trace and backpressure.
    val trace = new RobTraceIO

    // Core-extension commit PC (only populated when HasExtExec is enabled).
    val diffCommitPc = Option.when(env.EnableDifftest && coreParams.HasExtExec)(Output(Vec(RobCommitWidth, UInt(XLEN.W))))

    // Serialization debug state.
    val debugBlockBackward = Option.when(backendParams.debugEn)(Output(Bool()))
    val debugWaitForward   = Option.when(backendParams.debugEn)(Output(Bool()))

    // Core TopDown reports.
    val debugTopDown = new RobTopDownOutIO

    // ROB head stall reason.
    val debugRobHeadStall = Option.when(backendParams.topdownDebugEn)(ValidIO(UInt(log2Ceil(TopDownCounters.NumStallReasons.id).W)))

    // Rolling retirement statistics.
    val debugRolling = new RobDebugRollingIO

    // Hardware performance events.
    val perfEvents = Output(Vec(PerfEventCount, new PerfEvent))

    // Critical error notifications.
    val criticalErrors = Output(Vec(CriticalErrorCount, Bool()))
  }

  class RobTraceIO(implicit p: Parameters) extends XSBundle {
    // Trace backpressure.
    val blockCommit = Input(Bool())

    // Trace output.
    val traceCommitInfo = new TraceBundle(hasIaddr = false, RobCommitWidth, IretireWidthCommited)
  }

  class RobWfiIO extends Bundle {
    // WFI request.
    val wfiReq = Output(Bool())

    // Quiescence acknowledgments.
    val safeFromMem = Input(Bool())
    val safeFromFrontend = Input(Bool())
  }

  class RobCommitVTypeIO(implicit p: Parameters) extends XSBundle {
    // Committed VTYPE.
    val vtype = ValidIO(VType())

    // Committed vsetvl indication.
    val hasVsetvl = Output(Bool())
  }

  class RobToDecodeIO(implicit p: Parameters) extends XSBundle {
    // VTYPE recovery.
    val isResumeVType = Output(Bool())
    val walkToArchVType = Output(Bool())
    val walkVType = ValidIO(VType())

    // Committed VTYPE.
    val commitVType = new RobCommitVTypeIO
  }

  class RobFromVecExcpModIO extends Bundle {
    // Vector exception backpressure.
    val busy = Bool()
  }

  class RobGPAMemReadAddr(implicit p: Parameters) extends XSBundle {
    // Faulting instruction location.
    val ftqPtr = new FtqPtr()
    val ftqOffset = UInt(FetchBlockInstOffsetWidth.W)
    val isRVC = Bool()
  }

  class RobToVecExcpModIO(implicit p: Parameters) extends XSBundle {
    // Recovery register mappings.
    val logicPhyRegMap = Vec(RabCommitWidth, ValidIO(new RegWriteFromRab))

    // Vector exception metadata.
    val excpInfo = ValidIO(new VecExcpInfo)
  }

  class RobTopDownInIO(implicit p: Parameters) extends XSBundle {
    // Memory stall feedback.
    val fromCore = new CoreDispatchTopDownIO
  }

  class RobTopDownOutIO(implicit p: Parameters) extends XSBundle {
    // Core address observations.
    val toCore = new RobCoreTopDownIO

    // Dispatch retirement observations.
    val toDispatch = new RobDispatchTopDownIO

    // Head load queue identity.
    val robHeadLqIdx = Valid(new LqPtr)
  }

  class RobStoreDiffInfo(implicit p: Parameters) extends XSBundle {
    val pc = Vec(RobSize, Vec(2, UInt(VAddrBits.W)))
    val storeOffset = Vec(RobSize, UInt(log2Ceil(RenameWidth + 1).W))
    val deqPtr = new RobPtr
  }

  object StoreDiffKey extends utility.VerificationLayers.ProbeKey[RobStoreDiffInfo]

  class DiffRetirement extends Bundle {
    val release = Bool()
    val hasCommit = Bool()
    val headCommit = Bool()
    val exceptionInst = UInt(32.W)

    def check(event: Valid[Bool]): Unit = {
      when(release) {
        assert(
          event.valid && event.bits,
          "The surviving former and its latter exception must be observed together",
        )
      }
      when(event.valid) {
        when(event.bits) {
          assert(release && headCommit)
        }.otherwise {
          assert(!hasCommit, "An event at the former slot must not overlap ordinary retirement")
        }
      }
    }
  }

  object DiffRetirementKey extends utility.VerificationLayers.ProbeKey[DiffRetirement]

  class RobCSRPerfInfo extends Bundle {
    // Retired instruction count.
    val retiredInstr = Output(UInt(7.W))
  }

  class RobCSRInIO(implicit p: Parameters) extends XSBundle {
    // Pending interrupt and its metadata.
    val interruptState = Input(new InterruptState)

    // Trap target.
    val trapTarget = Input(new TargetPCBundle)

    // WFI wakeup.
    val wfiEvent   = Input(Bool())

    // Critical error status.
    val criticalErrorState = Input(Bool())
  }

  class RobCSROutIO(implicit p: Parameters) extends XSBundle {
    // Floating-point exception flags.
    val fflags     = Output(Vec(5, Bool()))

    // Vector saturation flag.
    val vxsat      = Output(Bool())

    // Vector restart index.
    val vstart     = Output(Valid(UInt(XLEN.W)))

    // Floating-point state dirtiness.
    val dirtyFs   = Output(Bool())

    // Vector state dirtiness.
    val dirtyVs   = Output(Bool())

    // Retired instruction count.
    val perfinfo   = new RobCSRPerfInfo
  }

  class RobCSRIO(implicit p: Parameters) extends XSBundle {
    val rob2csr = new RobCSROutIO
    val csr2rob = new RobCSRInIO
  }

  class RobLsqIO(implicit p: Parameters) extends XSBundle {
    // Ordered replay boundary.
    val pendingPtr = Output(new RobPtr)
    val pendingPtrNext = Output(new RobPtr)
    val headIsLoad = Output(Bool())

    // MMIO serialization.
    val mmioBusy = Input(Bool())
  }

  class RobEnqIO(implicit p: Parameters) extends XSBundle {
    // Enqueue permissions.
    val canAccept = Output(Bool())
    val canAcceptForDispatch = Output(Bool())

    // ROB occupancy.
    val isEmpty = Output(Bool())

    // Enqueue uops.
    val req = Vec(RenameWidth, Flipped(ValidIO(new EnqRobUop)))
  }

  class RobCoreTopDownIO(implicit p: Parameters) extends XSBundle {
    // Head memory addresses.
    val robHeadVaddr = Valid(UInt(VAddrBits.W))
    val robHeadPaddr = Valid(UInt(PAddrBits.W))
  }

  class RobDispatchTopDownIO extends Bundle {
    // Retired instruction count.
    val robTrueCommit = Output(UInt(64.W))

    // Head memory issue status.
    val robHeadLsIssue = Output(Bool())
  }

  class RobDebugRollingIO extends Bundle {
    // Retired instruction count.
    val robTrueCommit = Output(UInt(64.W))
  }

  class TipEntry()(implicit p: Parameters) extends XSBundle {
    val state = UInt(4.W)
    val commits = new TipCommitIO()      // info of commit
    val redirect = Valid(new Redirect)   // info of redirect
    val redirect_pc = UInt(VAddrBits.W)  // PC of the redirect uop
    val debugLsInfo = new DebugLsInfo()
  }
}
