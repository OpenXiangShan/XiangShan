package xiangshan.backend.fu.NewCSR

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility.HasCircularQueuePtrHelper
import xiangshan._
import xiangshan.backend.fu.NewCSR.CSREvents.TargetPCBundle
import xiangshan.backend.rob.RobPtr

class TrapTvalMod(implicit p: Parameters) extends XSModule with HasCircularQueuePtrHelper {
  val io = IO(new Bundle {
    val fromCtrlBlock = Input(new Bundle {
      val flush = ValidIO(new Redirect)
      val robDeqPtr = Input(new RobPtr)
    })

    val targetPc = Input(ValidIO(new TargetPCBundle))
    val clear = Input(Bool())
    val tval = Output(UInt(XLEN.W))
  })

  private val valid = RegInit(false.B)
  private val tval = Reg(UInt(XLEN.W))
  private val robIdx = Reg(new RobPtr)
  // Entries from io.targetPc (e.g. faulting xtvec) record robDeqPtr (the faulting fetch slot itself),
  // so its T2 flushItself arrives 1 cycle before T3 io.clear and must not clear valid early.
  // Entries from updateFromFlush record the speculative producer slot, so a same-slot flushItself
  // (e.g. interrupt taken on that slot) cancels the producer and must clear valid.
  private val clearOnFlushItself = RegInit(false.B)

  private val updateFromFlush = io.fromCtrlBlock.flush.valid && io.fromCtrlBlock.flush.bits.cfiUpdate.hasBackendFault
  private val clearFromFlush = io.fromCtrlBlock.flush.valid && !io.fromCtrlBlock.flush.bits.cfiUpdate.hasBackendFault
  private val flushIsBefore = isBefore(io.fromCtrlBlock.flush.bits.robIdx, robIdx)
  private val flushItselfSameSlot =
    io.fromCtrlBlock.flush.bits.flushItself() && io.fromCtrlBlock.flush.bits.robIdx === robIdx

  when(io.targetPc.valid && io.targetPc.bits.raiseFault) {
    valid := true.B
    tval := io.targetPc.bits.pc
    robIdx := io.fromCtrlBlock.robDeqPtr
    clearOnFlushItself := false.B
  }.elsewhen(valid) {
    when(updateFromFlush && flushIsBefore) {
      valid := true.B
      tval := io.fromCtrlBlock.flush.bits.fullTarget
      robIdx := io.fromCtrlBlock.flush.bits.robIdx
      clearOnFlushItself := true.B
    }.elsewhen(clearFromFlush && (flushIsBefore || clearOnFlushItself && flushItselfSameSlot) || io.clear) {
      valid := false.B
      clearOnFlushItself := false.B
    }
  }.otherwise {
    when(updateFromFlush) {
      valid := true.B
      tval := io.fromCtrlBlock.flush.bits.fullTarget
      robIdx := io.fromCtrlBlock.flush.bits.robIdx
      clearOnFlushItself := true.B
    }
  }

  io.tval := tval

  when(io.clear) { assert(valid) }
}
