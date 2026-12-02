package xiangshan.backend.trace

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility.{CircularQueuePtr, HasCircularQueuePtrHelper, ParallelOperation}
import xiangshan.HasXSParameter

class TraceBuffer(implicit val p: Parameters) extends Module with HasXSParameter with HasCircularQueuePtrHelper {

  val io = IO(new Bundle {
    val in = new Bundle {
      val fromEncoder = Input(new FromEncoder)
      val fromRob     = Flipped(new TraceBundle(hasIaddr = false, TraceCommitWidth, IretireWidthCompressed))
    }
    val out = new Bundle { // output groups to pcMem
      val blockCommit = Output(Bool())
      val groups = new TraceBundle(hasIaddr = false, TraceGroupNum, IretireWidthCompressed)
    }
  })

  val blockCommit = RegInit(false.B)
  val lanes = io.in.fromRob.blocks
  val valid = VecInit(lanes.map(_.valid)).asUInt
  val event = VecInit(lanes.map(b => b.valid && Itype.isNotNone(b.bits.tracePipe.itype))).asUInt
  val blockEnds = event | Reverse(PriorityEncoderOH(Reverse(valid)))

  // Take the PC from the first valid member, the type/size from the ending
  // lane, and the halfword count from all members of the block.
  def merge(members: Seq[(Bool, TraceBlock)]): (Bool, TraceBlock) = {
    val (included, parts) = members.unzip
    val mask = VecInit(included).asUInt
    val first = PriorityEncoderOH(mask)
    val block = WireInit(parts.last)
    block.ftqIdx.get := Mux1H(first, parts.map(_.ftqIdx.get))
    block.ftqOffset.get := Mux1H(first, parts.map(_.ftqOffset.get))
    val lengths = members.map { case (include, part) =>
      Mux(include, part.tracePipe.iretire, 0.U)
    }
    block.tracePipe.iretire := ParallelOperation(lengths, (a: UInt, b: UInt) => a + b)
    (mask.orR, block)
  }

  // Share the trailing block of each four-lane group across all younger
  // lanes. A group contributes only up to the next trace event.
  val laneGroups = lanes.indices.grouped(4).toSeq
  val localBlocks = laneGroups.flatMap { group =>
    group.map { i =>
      merge((group.head to i).map { j =>
        val include = if (j == i) valid(j) else valid(j) && !event(i - 1, j).orR
        (include, lanes(j).bits)
      })
    }
  }
  val blocks = laneGroups.zipWithIndex.flatMap { case (group, g) =>
    group.map { i =>
      val older = laneGroups.take(g).map { previous =>
        val last = previous.last
        val (present, block) = localBlocks(last)
        (present && !event(i - 1, last).orR, block)
      }
      merge(older :+ localBlocks(i))._2
    }
  }

  val enqPtr = RegInit(0.U.asTypeOf(new TracePtr(TraceCommitWidth)))
  val deqPtr = RegInit(0.U.asTypeOf(new TracePtr(TraceCommitWidth)))
  val deqPtrPre = RegNext(deqPtr, 0.U.asTypeOf(deqPtr))
  val enqPtrNext = Mux(blockCommit, enqPtr, enqPtr + PopCount(blockEnds))
  val deqLimit = deqPtr + TraceGroupNum.U
  val deqPtrNext = Mux(deqLimit > enqPtrNext, enqPtrNext, deqLimit)
  enqPtr := enqPtrNext
  deqPtr := deqPtrNext
  val pending = distanceBetween(enqPtrNext, deqPtrNext) =/= 0.U
  blockCommit := io.in.fromEncoder.enable && (pending || io.in.fromEncoder.stall)

  // Each ending lane has a distinct destination. Select it with a one-hot mux
  // so that writing an entry does not pass through a priority chain.
  val destinations = lanes.indices.map { i =>
    if (i == 0) enqPtr.value else (enqPtr + PopCount(blockEnds(i - 1, 0))).value
  }
  val traceEntries = Reg(chiselTypeOf(lanes))
  for (entry <- traceEntries.indices) {
    val select = lanes.indices.map(i => blockEnds(i) && destinations(i) === entry.U)
    when(!blockCommit && VecInit(select).asUInt.orR) {
      traceEntries(entry).valid := Mux1H(select, lanes.map(_.valid))
      traceEntries(entry).bits := Mux1H(select, blocks)
    }
  }

  val blockOut = WireInit(0.U.asTypeOf(io.out.groups))
  for (i <- blockOut.blocks.indices) {
    val ptr = deqPtrPre + i.U
    when(ptr < enqPtr) {
      blockOut.blocks(i) := traceEntries(ptr.value)
    }
  }

  io.out.blockCommit := blockCommit
  io.out.groups := blockOut
}

class TracePtr(entries: Int) extends CircularQueuePtr[TracePtr](entries)
