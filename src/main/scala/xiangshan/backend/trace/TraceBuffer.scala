package xiangshan.backend.trace

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility.CircularQueuePtr
import utility.HasCircularQueuePtrHelper
import utility.ParallelOperation
import xiangshan.HasXSParameter
import xiangshan.frontend.ftq.FtqPtr

class TraceBuffer(implicit val p: Parameters) extends Module with HasXSParameter with HasCircularQueuePtrHelper {
  require(TraceGroupNum >= 1, "TraceGroupNum must be at least 1")
  require(TraceCommitWidth >= 2, "TraceCommitWidth must be at least 2")

  val io = IO(new Bundle {
    val in = new Bundle {
      val fromEncoder       = Input(new FromEncoder)
      val fromRob           = Flipped(new TraceBundle(hasIaddr = false, TraceCommitWidth, IretireWidthCompressed))
      val isSurvivingFormer = Input(Bool())
    }
    val out = new Bundle { // output groups to pcMem
      val blockCommit          = Output(Bool())
      val groups               = new TraceBundle(hasIaddr = false, TraceGroupNum, IretireWidthCompressed)
      val oldestFtqIdx         = Output(Valid(new FtqPtr))
      val trapInFlight         = Output(Bool())
      val privChangeInFlight   = Output(Bool())
      val outIsSurvivingFormer = Output(Bool())
    }
  })

  val enable = io.in.fromEncoder.enable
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

  val zeroPtr = 0.U.asTypeOf(new TracePtr(TraceCommitWidth))
  val enqPtr = RegInit(zeroPtr)
  val deqPtr = RegInit(zeroPtr)
  val deqPtrPre = RegInit(zeroPtr)
  val enqPtrNext = Mux(blockCommit, enqPtr, enqPtr + PopCount(blockEnds))
  val occ = distanceBetween(enqPtrNext, deqPtr)
  val deqStep = Mux(occ < TraceGroupNum.U, occ, TraceGroupNum.U)
  val deqPtrNext = deqPtr + deqStep
  val pending = distanceBetween(enqPtrNext, deqPtrNext) =/= 0.U

  when(!enable) {
    enqPtr := zeroPtr
    deqPtr := zeroPtr
    deqPtrPre := zeroPtr
    blockCommit := false.B
  }.otherwise {
    enqPtr := enqPtrNext
    deqPtr := deqPtrNext
    deqPtrPre := deqPtr
    blockCommit := pending || io.in.fromEncoder.stall
  }

  // Each ending lane has a distinct destination. Select it with a one-hot mux
  // so that writing an entry does not pass through a priority chain.
  val destinations = lanes.indices.map { i =>
    if (i == 0) enqPtr.value else (enqPtr + PopCount(blockEnds(i - 1, 0))).value
  }
  val laneIsTrap = lanes.map(b => b.valid && Itype.isTrap(b.bits.tracePipe.itype))
  val laneIsPrivChange = lanes.map(b => b.valid && Itype.isTrapOrXret(b.bits.tracePipe.itype))
  val traceEntries = Reg(chiselTypeOf(lanes))
  val trapEntries = RegInit(VecInit(Seq.fill(TraceCommitWidth)(false.B)))
  val privChangeEntries = RegInit(VecInit(Seq.fill(TraceCommitWidth)(false.B)))
  val survivingFormerEntries = RegInit(VecInit(Seq.fill(TraceCommitWidth)(false.B)))
  for (entry <- traceEntries.indices) {
    val select = lanes.indices.map(i => blockEnds(i) && destinations(i) === entry.U)
    when(!enable) {
      trapEntries(entry) := false.B
      privChangeEntries(entry) := false.B
      survivingFormerEntries(entry) := false.B
    }.elsewhen(!blockCommit && VecInit(select).asUInt.orR) {
      traceEntries(entry).valid := Mux1H(select, lanes.map(_.valid))
      traceEntries(entry).bits := Mux1H(select, blocks)
      trapEntries(entry) := Mux1H(select, laneIsTrap)
      privChangeEntries(entry) := Mux1H(select, laneIsPrivChange)
      survivingFormerEntries(entry) := io.in.isSurvivingFormer && select.head
    }
  }

  val outOcc = distanceBetween(enqPtr, deqPtrPre)
  val blockOut = WireInit(0.U.asTypeOf(io.out.groups))
  when(enable) {
    for (i <- 0 until math.min(TraceGroupNum, TraceCommitWidth)) {
      val ptr = deqPtrPre + i.U
      when(i.U < outOcc) {
        blockOut.blocks(i) := traceEntries(ptr.value)
      }
    }
  }

  val activeEntryMask = VecInit((0 until TraceCommitWidth).map { idx =>
    val inRange = Mux(
      deqPtrPre.flag === enqPtr.flag,
      idx.U >= deqPtrPre.value && idx.U < enqPtr.value,
      idx.U >= deqPtrPre.value || idx.U < enqPtr.value
    )
    enable && inRange
  })

  io.out.blockCommit := enable && blockCommit
  io.out.groups := blockOut
  io.out.oldestFtqIdx.valid := enable && (deqPtrPre =/= enqPtr)
  io.out.oldestFtqIdx.bits := traceEntries(deqPtrPre.value).bits.ftqIdx.get
  io.out.trapInFlight := (activeEntryMask.asUInt & trapEntries.asUInt).orR
  io.out.privChangeInFlight := (activeEntryMask.asUInt & privChangeEntries.asUInt).orR
  io.out.outIsSurvivingFormer := enable && (0.U < outOcc) && survivingFormerEntries(deqPtrPre.value)
}

class TracePtr(entries: Int) extends CircularQueuePtr[TracePtr](entries)
