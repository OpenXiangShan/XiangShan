package xiangshan.backend.rob

import org.chipsalliance.cde.config.Parameters
import chisel3._
import chisel3.util._
import xiangshan._
import utils._
import utility._
import utility.OneHot.UIntToOHSeq
import xiangshan.backend.Bundles.EnqRobUop
import xiangshan.backend.{RabToVecExcpMod, RegWriteFromRab}
import xiangshan.backend.rename.SnapshotGenerator
import chisel3.experimental.BundleLiterals._
import xiangshan.backend.rob.RenameBuffer._

class RenameBuffer(size: Int)(implicit p: Parameters) extends XSModule with HasCircularQueuePtrHelper {
  val in = IO(new In(size))
  val out = IO(new Out(size))

  // alias
  private val snptSelect = in.snpt.snptSelect

  // pointer
  private val enqPtrVec = RegInit(VecInit.tabulate(RenameWidth)(idx => RenameBufferPtr(flag = false, idx)))
  private val enqPtr = enqPtrVec.head
  private val enqPtrVecNext = Wire(enqPtrVec.cloneType)

  private val deqPtrVec = RegInit(VecInit.tabulate(RabCommitWidth)(idx => RenameBufferPtr(flag = false, idx)))
  private val deqPtr = deqPtrVec.head
  private val deqPtrOH = RegInit(1.U(size.W))
  private val deqPtrOHShift = CircularShift(deqPtrOH)
  private val deqPtrOHVec = VecInit.tabulate(RabCommitWidth + 1)(deqPtrOHShift.left)
  private val deqPtrVecNext = Wire(deqPtrVec.cloneType)
  XSError(deqPtr.toOH =/= deqPtrOH, p"wrong one-hot reg between $deqPtr and $deqPtrOH")

  private val walkPtr = Reg(new RenameBufferPtr)
  private val walkPtrOH = UIntToOHSeq(walkPtr.value, walkPtr.entries)
  private val walkPtrOHSeq = Seq.tabulate(RabCommitWidth + 1)(CircularShift(walkPtrOH).left)
  private val walkPtrNext = Wire(new RenameBufferPtr)

  private val walkPtrSnapshots = SnapshotGenerator(enqPtr, in.snpt.snptEnq, in.snpt.snptDeq, in.redirect, in.snpt.flushVec)

  val vcfgPtrOH = RegInit(1.U(size.W))
  val vcfgPtrOHShift = CircularShift(vcfgPtrOH)
  // may shift [0, 2) steps
  val vcfgPtrOHSeq = Seq.tabulate(2)(vcfgPtrOHShift.left)
  // Regs
  val renameBuffer = Reg(Vec(size, new RenameBufferEntry))
  val renameBufferEntries = VecInit((0 until size) map (i => renameBuffer(i)))

  val vecLoadExcp = Reg(in.fromRob.vecLoadExcp.cloneType)

  private val maxLMUL = 8
  private val vdIdxWidth = log2Up(maxLMUL + 1)
  val currentVdIdx = Reg(UInt(vdIdxWidth.W)) // store 0~8

  val s_idle :: s_special_walk :: s_walk :: Nil = Enum(3)
  val state = RegInit(s_idle)
  val stateNext = WireInit(state) // otherwise keep state value

  private val robWalkEndReg = RegInit(false.B)

  when(in.redirect) {
    robWalkEndReg := false.B
  }.elsewhen(in.fromRob.walkEnd) {
    robWalkEndReg := true.B
  }

  // only handle int, fp, vec and v0 wen, while vl is handled in VTypeBuffer
  val mayNeedAlloc = WireInit(VecInit(in.req.map(x => x.bits.needEnqRab)))
  val realNeedAlloc = in.req.zip(mayNeedAlloc).map { case (req, alloc) => req.valid && alloc }
  val enqCount    = PopCount(realNeedAlloc)
  val commitNum = Wire(UInt(RabCommitWidth.U.getWidth.W))
  val walkNum = Wire(UInt(RabCommitWidth.U.getWidth.W))
  commitNum := Mux(out.commits.commitValid(0), PriorityMux((0 until RabCommitWidth).map(
    i => out.commits.commitValid(RabCommitWidth - 1 - i) -> (RabCommitWidth - i).U
  )), 0.U)
  walkNum := Mux(out.commits.walkValid(0), PriorityMux((0 until RabCommitWidth).map(
    i => out.commits.walkValid(RabCommitWidth - 1 - i) -> (RabCommitWidth-i).U
  )), 0.U)
  val commitCount = Mux(out.commits.isCommit && !out.commits.isWalk, commitNum, 0.U)
  val walkCount   = Mux(out.commits.isWalk && !out.commits.isCommit, walkNum, 0.U)
  val specialWalkCount = Mux(out.commits.isCommit && out.commits.isWalk, walkNum, 0.U)

  // number of pair(ldest, pdest) ready to commit to arch_rat
  val rabSizeWidth = log2Up(size + 1)
  val commitSize = RegInit(0.U(rabSizeWidth.W))
  val walkSize = RegInit(0.U(rabSizeWidth.W))
  val specialWalkSize = RegInit(0.U(rabSizeWidth.W))

  val newCommitSize = in.fromRob.commitSize
  val newWalkSize = in.fromRob.walkSize

  val (commitSizeNxt, walkSizeNxt, newSpecialWalkSize, specialWalkSizeNext) =
    if (coreParams.EnableKmhV5ForwardBackend) {
      val commitWide = (commitSize +& newCommitSize) - commitCount
      val walkWide = (walkSize +& newWalkSize) - walkCount
      val cNxt = commitWide(rabSizeWidth - 1, 0)
      val wNxt = walkWide(rabSizeWidth - 1, 0)
      val nSpcl = Mux(in.redirect && !in.snpt.useSnpt, cNxt, 0.U(rabSizeWidth.W))
      val spclWide = (specialWalkSize +& nSpcl) - specialWalkCount
      val sNxt = spclWide(rabSizeWidth - 1, 0)
      if (backendParams.debugEn) {
        assert(commitSize +& newCommitSize >= commitCount, "RAB commitSize underflow")
        assert(walkSize +& newWalkSize >= walkCount, "RAB walkSize underflow")
        assert(specialWalkSize +& nSpcl >= specialWalkCount, "RAB specialWalkSize underflow")
        assert(commitWide <= size.U, "RAB commitSize overflow")
        assert(walkWide <= size.U, "RAB walkSize overflow")
        assert(spclWide <= size.U, "RAB specialWalkSize overflow")
      }
      (cNxt, wNxt, nSpcl, sNxt)
    } else {
      val cNxt = commitSize + newCommitSize - commitCount
      val wNxt = walkSize + newWalkSize - walkCount
      val nSpcl = Mux(in.redirect && !in.snpt.useSnpt, cNxt, 0.U)
      val sNxt = specialWalkSize + nSpcl - specialWalkCount
      (cNxt, wNxt, nSpcl, sNxt)
    }

  commitSize := Mux(in.redirect && !in.snpt.useSnpt, 0.U, commitSizeNxt)
  specialWalkSize := specialWalkSizeNext
  walkSize := Mux(in.redirect, 0.U, walkSizeNxt)

  walkPtrNext := MuxCase(walkPtr, Seq(
    (state === s_idle && stateNext === s_walk) -> walkPtrSnapshots(snptSelect),
    (state === s_special_walk && stateNext === s_walk) -> deqPtrVecNext.head,
    (state === s_walk && in.snpt.useSnpt && in.redirect) -> walkPtrSnapshots(snptSelect),
    (state === s_walk) -> (walkPtr + walkCount),
  ))

  walkPtr := walkPtrNext

  val walkCandidates   = VecInit(walkPtrOHSeq.map(sel => Mux1H(sel, renameBufferEntries)))
  val commitCandidates = VecInit(deqPtrOHVec.map(sel => Mux1H(sel, renameBufferEntries)))
  val vcfgCandidates   = VecInit(vcfgPtrOHSeq.map(sel => Mux1H(sel, renameBufferEntries)))

  // update vcfg pointer
  vcfgPtrOH := (deqPtr + newCommitSize).toOH

  // update enq pointer
  val enqPtrNext = Mux(
    state === s_walk && stateNext === s_idle,
    walkPtrNext,
    enqPtr + enqCount
  )
  enqPtr := enqPtrNext
  enqPtrVecNext.zipWithIndex.map{ case(ptr, i) => ptr := enqPtrNext + i.U }
  enqPtrVec := enqPtrVecNext

  val deqPtrSteps = Mux1H(Seq(
    (state === s_idle) -> commitCount,
    (state === s_special_walk) -> specialWalkCount,
  ))

  // update deq pointer
  val deqPtrNext = deqPtr + deqPtrSteps
  val deqPtrOHNext = deqPtrOHVec(deqPtrSteps)
  deqPtr := deqPtrNext
  deqPtrOH := deqPtrOHNext
  deqPtrVecNext.zipWithIndex.map{ case(ptr, i) => ptr := deqPtrNext + i.U }
  deqPtrVec := deqPtrVecNext

  val allocatePtrVec = VecInit((0 until RenameWidth).map(i => enqPtrVec(PopCount(realNeedAlloc.take(i))).value))
  allocatePtrVec.zip(in.req).zip(realNeedAlloc).map{ case((allocatePtr, req), realNeedAlloc) =>
    when(realNeedAlloc){
      renameBuffer(allocatePtr).info := req.bits
      renameBuffer(allocatePtr).robIdx.foreach(_ := req.bits.robIdx)
    }
  }

  out.commits.isCommit := state === s_idle || state === s_special_walk
  out.commits.isWalk := state === s_walk || state === s_special_walk

  for(i <- 0 until RabCommitWidth) {
    out.commits.commitValid(i) := state === s_idle && i.U < commitSize || state === s_special_walk && i.U < specialWalkSize
    out.commits.walkValid(i) := state === s_walk && i.U < walkSize || state === s_special_walk && i.U < specialWalkSize
    // special walk use commitPtr
    out.commits.info(i) := Mux(state === s_idle || state === s_special_walk, commitCandidates(i).info, walkCandidates(i).info)
    out.commits.robIdx.foreach(_(i) := Mux(state === s_idle || state === s_special_walk, commitCandidates(i).robIdx.get, walkCandidates(i).robIdx.get))
  }

  private val walkEndNext = walkSizeNxt === 0.U
  private val commitEndNext = commitSizeNxt === 0.U
  private val specialWalkEndNext = specialWalkSize <= RabCommitWidth.U
  // when robWalkEndReg is 1, walkSize donot increase and decrease RabCommitWidth per Cycle
  private val walkEndNextCycle = (robWalkEndReg || in.fromRob.walkEnd && in.fromRob.walkSize === 0.U) && (walkSize <= RabCommitWidth.U)
  // change state
  state := stateNext
  when(in.redirect) {
    when(in.snpt.useSnpt) {
      stateNext := s_walk
    }.otherwise {
      stateNext := s_special_walk
      vecLoadExcp := in.fromRob.vecLoadExcp
      when(in.fromRob.vecLoadExcp.valid) {
        currentVdIdx := 0.U
      }
    }
  }.otherwise {
    // change stateNext
    switch(state) {
      // this transaction is not used actually, just list all states
      is(s_idle) {
        stateNext := s_idle
      }
      is(s_special_walk) {
        currentVdIdx := currentVdIdx + specialWalkCount
        when(specialWalkEndNext) {
          stateNext := s_walk
          vecLoadExcp.valid := false.B
        }
      }
      is(s_walk) {
        when(walkEndNextCycle) {
          stateNext := s_idle
        }
      }
    }
  }

  val numValidEntries = distanceBetween(enqPtr, deqPtr)
  val allowEnqueue = GatedValidRegNext(
    (if (coreParams.EnableKmhV5ForwardBackend) numValidEntries +& enqCount else numValidEntries + enqCount) <= (size - RenameWidth).U,
    true.B,
  )
  val allowEnqueueForDispatch = GatedValidRegNext(
    (if (coreParams.EnableKmhV5ForwardBackend) numValidEntries +& enqCount else numValidEntries + enqCount) <= (size - 2 * RenameWidth).U,
    true.B,
  )
  if (coreParams.EnableKmhV5ForwardBackend && backendParams.debugEn) {
    assert(numValidEntries <= size.U, "RAB numValidEntries exceeded RabSize")
  }
  out.debug.foreach { d =>
    d.isIdle := state === s_idle
    d.numValidEntries := numValidEntries
    d.commitSize := commitSize
  }

  in.canEnq := allowEnqueue && state === s_idle
  in.canEnqForDispatch := allowEnqueueForDispatch && state === s_idle

  if (coreParams.EnableKmhV5ForwardBackend) {
    in.status.walkEnd := stateNext === s_idle
  } else {
    in.status.walkEnd := walkEndNext
  }
  in.status.commitEnd := commitEndNext

  for (i <- 0 until RabCommitWidth) {
    val valid = (state === s_special_walk) && vecLoadExcp.valid && out.commits.commitValid(i)
    out.toVecExcpMod.logicPhyRegMap(i).valid := RegNext(valid)
    out.toVecExcpMod.logicPhyRegMap(i).bits match {
      case x =>
        x.lreg := RegEnable(out.commits.info(i).ldest, valid)
        x.preg := RegEnable(out.commits.info(i).pdest, valid)
    }
  }

  XSError(isBefore(enqPtr, deqPtr) && !isFull(enqPtr, deqPtr), "\ndeqPtr is older than enqPtr!\n")

  QueuePerf(RabSize, numValidEntries, numValidEntries === size.U)

  if (backendParams.debugEn) {
    dontTouch(deqPtrVec)
    dontTouch(walkPtrNext)
    dontTouch(walkSizeNxt)
    dontTouch(walkEndNext)
    dontTouch(walkEndNextCycle)
  }

  XSPerfAccumulate("s_idle_to_idle", state === s_idle         && stateNext === s_idle)
  XSPerfAccumulate("s_idle_to_swlk", state === s_idle         && stateNext === s_special_walk)
  XSPerfAccumulate("s_idle_to_walk", state === s_idle         && stateNext === s_walk)
  XSPerfAccumulate("s_swlk_to_idle", state === s_special_walk && stateNext === s_idle)
  XSPerfAccumulate("s_swlk_to_swlk", state === s_special_walk && stateNext === s_special_walk)
  XSPerfAccumulate("s_swlk_to_walk", state === s_special_walk && stateNext === s_walk)
  XSPerfAccumulate("s_walk_to_idle", state === s_walk         && stateNext === s_idle)
  XSPerfAccumulate("s_walk_to_swlk", state === s_walk         && stateNext === s_special_walk)
  XSPerfAccumulate("s_walk_to_walk", state === s_walk         && stateNext === s_walk)

  XSPerfAccumulate("disallow_enq_cycle", !allowEnqueue)
  XSPerfAccumulate("disallow_enq_full_cycle", numValidEntries + enqCount > (size - RenameWidth).U)
  XSPerfAccumulate("disallow_enq_not_idle_cycle", state =/= s_idle)
}

object RenameBuffer {
  class In(size: Int)(implicit p: Parameters) extends XSBundle {
    // Enqueue requests and admission responses.
    val req = Vec(RenameWidth, Flipped(ValidIO(new EnqRobUop)))
    val canEnq = Output(Bool())
    val canEnqForDispatch = Output(Bool())

    // ROB quotas and completion responses.
    val fromRob = new RobToRabIO(size)
    val status = Output(new RabStatus)

    // Recovery redirect.
    val redirect = Input(Bool())

    // Recovery snapshots.
    val snpt = Input(new SnapshotPort)
  }

  class RabDebugIO(size: Int)(implicit p: Parameters) extends XSBundle {
    val isIdle = Bool()
    val numValidEntries = UInt(log2Up(size + 1).W)
    val commitSize = UInt(log2Up(size + 1).W)
  }

  class Out(size: Int)(implicit p: Parameters) extends XSBundle {
    // Register mapping notifications.
    val commits = Output(new RabCommitIO)

    // Vector exception mappings.
    val toVecExcpMod = Output(new RabToVecExcpMod)

    // Simulation-only debug state for cross-module ROB/RAB assertions (RM5/C01).
    val debug = Option.when(coreParams.EnableKmhV5ForwardBackend && backendParams.debugEn)(Output(new RabDebugIO(size)))
  }

  class RabVecLoadExcp extends Bundle {
    // Vector load format.
    val isStrided = Bool()
    val isVlm = Bool()
  }

  class RobToRabIO(size: Int)(implicit p: Parameters) extends XSBundle {
    // ROB commit quota.
    val commitSize = Input(UInt(log2Up(size + 1).W))

    // ROB walk quota.
    val walkSize = Input(UInt(log2Up(size + 1).W))
    // ROB walk completion.
    val walkEnd = Input(Bool())

    // Vector load exception mode.
    val vecLoadExcp = Input(ValidIO(new RabVecLoadExcp))
  }

  class RabStatus extends Bundle {
    // Walk completion.
    val walkEnd = Bool()

    // Commit completion.
    val commitEnd = Bool()
  }

  class RenameBufferEntry(implicit p: Parameters) extends XSBundle {
    val info = new RabCommitInfo
    val robIdx = OptionWrapper(!env.FPGAPlatform, new RobPtr)
  }

  class RenameBufferPtr(size: Int) extends CircularQueuePtr[RenameBufferPtr](size) {
    def this()(implicit p: Parameters) = this(p(XSCoreParamsKey).RabSize)
  }

  object RenameBufferPtr {
    def apply(flag: Boolean = false, v: Int = 0)(implicit p: Parameters): RenameBufferPtr = {
      val ptr = Wire(new RenameBufferPtr(p(XSCoreParamsKey).RabSize))
      ptr.flag := flag.B
      ptr.value := v.U
      ptr
    }
  }
}
