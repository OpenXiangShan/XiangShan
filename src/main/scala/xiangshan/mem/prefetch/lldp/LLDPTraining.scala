package xiangshan.mem.prefetch.lldp

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import xiangshan.{Redirect, XSBundle, XSModule}
import xiangshan.backend.rob.RobPtr
import xiangshan.mem.LqPtr
import xiangshan.mem.prefetch.lldp.LLDPPolicy.immediateBits

private[mem] class LLDPId(implicit p: Parameters) extends XSBundle {
  val lqIdx = new LqPtr
  val robIdx = new RobPtr
}

/** Associate producer writeback and consumer issue by dynamic instruction.
  * The LQ index selects a slot. Both wrap flags and the ROB sub-slot must
  * match, and a fresh allocation always discards the old value.
  */
private[mem] class LLDPTraining(lanes: Int)(implicit p: Parameters) extends XSModule {
  require(XLEN == 64)
  val io = IO(new Bundle {
    val flush = Input(Bool())
    val redirect = Flipped(Valid(new Redirect))
    val allocate = Flipped(Vec(LSQEnqWidth, Valid(new Bundle {
      val id = new LLDPId
      val load = Valid(new LLDPLoadInfo)
    })))
    val issue = Flipped(Vec(lanes, Valid(new Bundle {
      val id = new LLDPId
      val chain = new LLDPWakeup
      val src = UInt(XLEN.W)
      val imm = UInt(immediateBits.W)
    })))
    val writeback = Flipped(Vec(lanes, Valid(new Bundle {
      val id = new LLDPId
      val data = UInt(XLEN.W)
    })))
    val lookup = Input(Vec(lanes, new LLDPId))
    val info = Vec(lanes, Valid(new LLDPLoadInfo))
    val train = Vec(lanes, Valid(new LLDPDependence(VAddrBits)))
  })

  private val valid = RegInit(VecInit.fill(VirtualLoadQueueSize)(false.B))
  private val issued = RegInit(VecInit.fill(VirtualLoadQueueSize)(false.B))
  private val written = RegInit(VecInit.fill(VirtualLoadQueueSize)(false.B))
  private val owner = Reg(Vec(VirtualLoadQueueSize, new RobPtr))
  private val lqFlag = Reg(Vec(VirtualLoadQueueSize, Bool()))
  private val info = Reg(Vec(VirtualLoadQueueSize, new LLDPLoadInfo))
  private val values = Reg(Vec(VirtualLoadQueueSize, UInt(XLEN.W)))
  private def owns(lqIdx: LqPtr, robIdx: RobPtr): Bool = {
    val slot = lqIdx.value
    valid(slot) && lqFlag(slot) === lqIdx.flag && owner(slot).isSameSlot(robIdx)
  }

  for (i <- 0 until lanes) {
    val lookup = io.lookup(i)
    io.info(i).valid := owns(lookup.lqIdx, lookup.robIdx) && !io.flush
    io.info(i).bits := info(lookup.lqIdx.value)

    val wb = io.writeback(i)
    val writer = wb.bits.id
    when(wb.valid && owns(writer.lqIdx, writer.robIdx) && !writer.robIdx.needFlush(io.redirect)) {
      written(writer.lqIdx.value) := true.B
      values(writer.lqIdx.value) := wb.bits.data
    }

    val issue = io.issue(i)
    val reader = issue.bits.id
    val slot = reader.lqIdx.value
    val first = issue.valid && !io.flush && !reader.robIdx.needFlush(io.redirect) &&
      owns(reader.lqIdx, reader.robIdx) && !issued(slot)
    when(first) { issued(slot) := true.B }

    // Read one cycle later, including a producer writing back on the issue cycle.
    val capture = first && issue.bits.chain.valid
    val s1 = RegEnable(issue.bits, capture)
    val s1_info = RegEnable(info(slot), capture)
    val chain = s1.chain
    val producer = chain.producerLq.value
    val dep = LLDPWakeup.dependence(chain, s1_info, s1.imm)
    dep.base.valid := dep.descriptor.needsBase && written(producer) &&
      owns(chain.producerLq, chain.producerRob)
    // The consumer's src(0) is the SHxADD result *before* adding the signed
    // load displacement. Producer data already has the architectural extension.
    dep.base.bits := s1.src - dep.descriptor.steps.head.scale(values(producer))
    io.train(i).valid := RegNext(capture, false.B) && !io.flush && !s1.id.robIdx.needFlush(io.redirect)
    io.train(i).bits := dep
  }
  for (alloc <- io.allocate) {
    val id = alloc.bits.id
    val slot = id.lqIdx.value
    when(alloc.valid && !id.robIdx.needFlush(io.redirect)) {
      valid(slot) := alloc.bits.load.valid
      issued(slot) := false.B
      written(slot) := false.B
      lqFlag(slot) := id.lqIdx.flag
      owner(slot) := id.robIdx
      info(slot) := alloc.bits.load.bits
    }
  }
  when(io.flush) {
    valid.foreach(_ := false.B)
    issued.foreach(_ := false.B)
    written.foreach(_ := false.B)
  }
}
