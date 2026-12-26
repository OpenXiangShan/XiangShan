package xiangshan.backend.trace

import chisel3._
import chisel3.util.{RegEnable, ValidIO}
import org.chipsalliance.cde.config.Parameters
import utility.SignExt
import xiangshan.HasXSParameter

class TraceParams(
  val TraceGroupNum  : Int,
  val IaddrWidth     : Int,
  val PrivWidth      : Int,
  val ItypeWidth     : Int,
  val IlastsizeWidth : Int,
)

class TraceIO(implicit val p: Parameters) extends Bundle with HasXSParameter {
  val in = new Bundle {
    val fromEncoder    = Input(new FromEncoder)
    val fromRob        = Flipped(new TraceBundle(hasIaddr = false, CommitWidth, IretireWidthCommited))
    val pcMemData      = Input(Vec(CommitWidth, UInt(IaddrWidth.W)))
    val trapPc         = Input(UInt(IaddrWidth.W))
  }
  val out = new Bundle {
    val toEncoder      = new TraceBundle(hasIaddr = true, TraceGroupNum, IretireWidthCompressed)
    val blockRobCommit = Output(Bool())
  }
}

class Trace(implicit val p: Parameters) extends Module with HasXSParameter {
  val io = IO(new TraceIO)
  val (fromEncoder, fromRob, toEncoder) = (io.in.fromEncoder, io.in.fromRob, io.out.toEncoder)

  /**
   * stage 0: CommitInfo from rob
   */
  val blockCommit = Wire(Bool())

  /**
   * stage 1: align retirement metadata with the PC read issued at retirement
   */
  val s1_in = fromRob
  val s1_out = Wire(new TraceBundle(hasIaddr = true, CommitWidth, IretireWidthCommited))

  // The ROB reports a trap one cycle after accepting it. Backpressure can
  // arrive in that cycle, while s1 still holds an older committed batch.
  val pendingTrap = RegInit(0.U.asTypeOf(ValidIO(new TraceBlock(true, IretireWidthCommited))))
  val incomingTrap = s1_in.blocks.head.valid && Itype.isTrap(s1_in.blocks.head.bits.tracePipe.itype)
  when(blockCommit && incomingTrap) {
    assert(!pendingTrap.valid)
    assert(!s1_in.blocks.drop(1).map(_.valid).foldLeft(false.B)(_ || _))
    pendingTrap.valid := true.B
    pendingTrap.bits.iaddr.get := io.in.trapPc
    pendingTrap.bits.tracePipe := s1_in.blocks.head.bits.tracePipe
  }.elsewhen(!blockCommit && pendingTrap.valid) {
    pendingTrap.valid := false.B
  }

  // Insert the pending trap behind the older retirement before accepting a
  // new ROB batch. Keep both the valid flags and the payload stable on stall.
  when(pendingTrap.valid) {
    assert(!s1_in.blocks.map(_.valid).reduce(_ || _))
  }
  io.out.blockRobCommit := blockCommit || pendingTrap.valid
  for(i <- 0 until CommitWidth) {
    val incoming = s1_in.blocks(i)
    val usePendingTrap = (i == 0).B && pendingTrap.valid
    val selectedValid = Mux(pendingTrap.valid, usePendingTrap, incoming.valid)
    val selectedPipe = Mux(usePendingTrap, pendingTrap.bits.tracePipe, incoming.bits.tracePipe)
    val accept = !blockCommit && selectedValid
    val acceptTrap = accept && (usePendingTrap || Itype.isTrap(incoming.bits.tracePipe.itype))
    val acceptRetirement = accept && !acceptTrap

    s1_out.blocks(i).valid := RegEnable(selectedValid, false.B, !blockCommit)
    s1_out.blocks(i).bits.tracePipe := RegEnable(
      selectedPipe,
      0.U.asTypeOf(selectedPipe),
      accept
    )

    // The FTQ can recycle retired entries even while Trace is stalled. The
    // synchronous read result is valid in the first cycle of this stage.
    // Forward it immediately and retain it if the stage has to wait.
    val pcOffset = RegEnable(incoming.bits.pcOffset.get, acceptRetirement)
    val pcFresh = RegNext(acceptRetirement, false.B)
    val readPc = io.in.pcMemData(i) + SignExt(pcOffset.asUInt, IaddrWidth)
    val savedPc = RegInit(0.U(IaddrWidth.W))
    when(acceptTrap) {
      savedPc := Mux(usePendingTrap, pendingTrap.bits.iaddr.get, io.in.trapPc)
    }.elsewhen(pcFresh) {
      savedPc := readPc
    }
    s1_out.blocks(i).bits.iaddr.get := Mux(pcFresh, readPc, savedPc)
  }

  /**
   * stage 2: compress and buffer groups with complete instruction addresses
   */
  val s2_in = s1_out
  val traceBuffer = Module(new TraceBuffer)
  traceBuffer.io.in.fromEncoder := fromEncoder
  traceBuffer.io.in.fromRob := s2_in
  val s2_out_groups = traceBuffer.io.out.groups
  blockCommit := traceBuffer.io.out.blockCommit

  /**
   * stage 3: groups -> encoder interface
   */
  val s3_in_groups = s2_out_groups
  val s3_out_groups = RegNext(s3_in_groups)
  toEncoder := s3_out_groups
}
