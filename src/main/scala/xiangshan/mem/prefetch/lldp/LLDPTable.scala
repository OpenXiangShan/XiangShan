package xiangshan.mem.prefetch.lldp

import xiangshan.mem.prefetch.lldp.LLDPPolicy._
import chisel3._
import chisel3.util._
import utility.ReplacementPolicy

private[xiangshan] class LLDPDataType extends Bundle {
  val size = UInt(2.W)
  val sext = Bool()
  val floating = Bool()
}

private[xiangshan] class LLDPDependence(inputPCBits: Int) extends Bundle {
  val producer = UInt(inputPCBits.W)
  val consumer = UInt(inputPCBits.W)
  val descriptor = new LLDPReplayDescriptor
  val consumerType = new LLDPDataType
}

private[prefetch] class LLDPDependencePCs(inputPCBits: Int) extends Bundle {
  val producerPC = UInt(inputPCBits.W)
  val consumerPC = UInt(inputPCBits.W)
}

private[xiangshan] object LLDPValueSource extends ChiselEnum {
  val Demand, Spatial, Chain = Value
}

private[prefetch] class LLDPValueHint(rowBits: Int, generationBits: Int, offsetBits: Int) extends Bundle {
  val row = UInt(rowBits.W)
  val generation = UInt(generationBits.W)
  val dataType = new LLDPDataType
  val offset = UInt(offsetBits.W)
  val source = LLDPValueSource()
}

private[prefetch] class LLDPTable(
  inputPCBits: Int, offsetBits: Int = 6, rows: Int = dependenceRows, cooperationLineBits: Int = 0
)
    extends Module {
  require(rows >= 2 && isPow2(rows))
  private val cooperate = cooperationLineBits > 0
  require(!cooperate || (rows == dependenceRows && offsetBits == 6))
  private val rowBits = log2Ceil(rows)
  private val generationBits = ownerGenerationBits

  val io = IO(new Bundle {
    val flush = Input(Bool())
    val train = Flipped(Decoupled(new Bundle {
      val dependence = new LLDPDependence(inputPCBits)
    }))
    val dependenceToTP = Decoupled(new LLDPDependencePCs(inputPCBits))
    val lookup = Flipped(Valid(new Bundle {
      val pc = UInt(inputPCBits.W)
      val dataType = new LLDPDataType
      val offset = UInt(offsetBits.W)
      val source = LLDPValueSource()
      val depth = Bool()
    }))
    val hint = Valid(new LLDPValueHint(rowBits, generationBits, offsetBits))
    val returned = Flipped(Decoupled(new Bundle {
      val hint = new LLDPValueHint(rowBits, generationBits, offsetBits)
      val bytes = UInt(64.W)
      val origin = Option.when(cooperate)(UInt(cooperationLineBits.W))
      val fieldLane = Option.when(cooperate)(Valid(Bool()))
    }))
    val cooperation = Option.when(cooperate)(new LLDPTableCooperation(inputPCBits, cooperationLineBits))
    val candidate = Decoupled(new Bundle {
      val vaddr = UInt(64.W)
      val consumer = UInt(inputPCBits.W)
      val dataType = new LLDPDataType
      val source = LLDPValueSource()
      val coopOwner = Option.when(cooperate)(Valid(UInt(12.W)))
    })
  })

  private class Entry extends Bundle {
    val dependence = new LLDPDependence(inputPCBits)
    val generation = UInt(generationBits.W)
  }

  require(initialProducerConfidence >= producerThreshold,
    "Every valid LLDT producer must satisfy the fixed producer threshold")

  private class Confidence extends Bundle {
    val consumerConf = UInt(confidenceBits.W)
    val offsetConf = UInt(confidenceBits.W)
  }

  private val rowsValid = RegInit(0.U(rows.W))
  private val entries = Reg(Vec(rows, new Entry))
  private val confidence = Reg(Vec(rows, new Confidence))
  private val generation = RegInit(0.U(generationBits.W))
  private val replace = ReplacementPolicy.fromString("plru", rows)
  private val dependenceTrainQueue = Module(new Queue(chiselTypeOf(io.train.bits), dependenceQueueDepth))
  dependenceTrainQueue.io.enq <> io.train

  // One role handshake covers both PCs and commits the corresponding rule.
  // The training queue absorbs bursts at the only producer of notifications.
  private val dependenceTrain = dependenceTrainQueue.io.deq
  io.dependenceToTP.valid := dependenceTrain.valid
  io.dependenceToTP.bits.producerPC := dependenceTrain.bits.dependence.producer
  io.dependenceToTP.bits.consumerPC := dependenceTrain.bits.dependence.consumer
  dependenceTrain.ready := io.dependenceToTP.ready

  private def matches(pc: UInt): UInt = VecInit(entries.zipWithIndex.map { case (entry, index) =>
    rowsValid(index) && entry.dependence.producer === pc
  }).asUInt

  private def increase(value: UInt): UInt = value + !value.andR

  private val sample = dependenceTrain.bits
  private val trainHits = matches(sample.dependence.producer)
  private val trainHit = trainHits.orR
  private val trainRow = Mux(trainHit, OHToUInt(trainHits),
    Mux(rowsValid.andR, replace.way, PriorityEncoder(~rowsValid)))
  private val trainOld = entries(trainRow)
  private val trainConfidence = confidence(trainRow)
  private val sameConsumer = trainHit && trainOld.dependence.consumer === sample.dependence.consumer
  private val sameOffset = trainOld.dependence.descriptor.displacement === sample.dependence.descriptor.displacement

  private def qualified(entry: Entry, conf: Confidence): Bool =
    conf.consumerConf >= consumerThreshold.U && conf.offsetConf >= consumerThreshold.U &&
      entry.dependence.descriptor.length.orR

  io.cooperation.foreach { joint =>
    // A new operation, displacement or load type also breaks address history,
    // even if the two PCs (and therefore the native generation) stay the same.
    val changed = !sameConsumer || trainOld.dependence.descriptor.asUInt =/= sample.dependence.descriptor.asUInt ||
      trainOld.dependence.consumerType.asUInt =/= sample.dependence.consumerType.asUInt
    joint.invalidate.valid := dependenceTrain.fire && rowsValid(trainRow) && changed
    joint.invalidate.bits := trainRow
    for ((relation, i) <- joint.relations.zipWithIndex) {
      val dep = entries(i).dependence
      relation.valid := rowsValid(i) && dep.producer.orR && dep.consumer.orR && dep.producer =/= dep.consumer &&
        !(joint.invalidate.valid && trainRow === i.U)
      relation.bits.producerPC := dep.producer
      relation.bits.consumerPC := dep.consumer
      relation.bits.current := qualified(entries(i), confidence(i))
    }
  }
  when(dependenceTrain.fire) {
    val entry = entries(trainRow)
    entry.dependence := sample.dependence
    trainConfidence.consumerConf := Mux(sameConsumer, increase(trainConfidence.consumerConf), 1.U)
    trainConfidence.offsetConf := Mux(!sameConsumer, 1.U,
      Mux(sameOffset, increase(trainConfidence.offsetConf), trainConfidence.offsetConf - trainConfidence.offsetConf.orR))
    when(!sameConsumer) {
      generation := generation + 1.U
      entry.generation := generation + 1.U
    }
    when(!trainHit) {
      rowsValid := rowsValid | UIntToOH(trainRow, rows)
    }
  }

  private val lookup = io.lookup.bits
  private val lookupHits = matches(lookup.pc)
  private val lookupRow = OHToUInt(lookupHits)
  private val lookupEntry = entries(lookupRow)
  private val lookupConfidence = confidence(lookupRow)
  private val dataFits = (lookup.offset +& (1.U(8.W) << lookup.dataType.size)) <= (1 << offsetBits).U
  private val depthFits = lookup.source =/= LLDPValueSource.Chain || !lookup.depth
  io.hint.valid := io.lookup.valid && lookupHits.orR &&
    dataFits && depthFits && !lookup.dataType.floating
  io.hint.bits.row := lookupRow
  io.hint.bits.generation := lookupEntry.generation
  io.hint.bits.dataType := lookup.dataType
  io.hint.bits.offset := lookup.offset
  io.hint.bits.source := lookup.source

  private val lookupTouch = io.lookup.valid && lookupHits.orR && depthFits
  when(dependenceTrain.fire || lookupTouch) {
    replace.access(Mux(dependenceTrain.fire, trainRow, lookupRow))
  }

  private class ReplayOwner extends Bundle {
    val consumer = UInt(inputPCBits.W)
    val dataType = new LLDPDataType
    val source = LLDPValueSource()
    val coopOwner = Option.when(cooperate)(Valid(UInt(12.W)))
  }
  private val replay = Module(new LLDPReplay((new ReplayOwner).getWidth))
  replay.io.flush := io.flush
  private val hint = io.returned.bits.hint
  private val returnedEntry = entries(hint.row)
  private val returnedConfidence = confidence(hint.row)
  private val isReplacing = dependenceTrain.fire && !sameConsumer && trainRow === hint.row
  private val field = io.returned.bits.fieldLane.map(_.valid).getOrElse(false.B)
  private val invalidating = io.cooperation.map(j => j.invalidate.valid && j.invalidate.bits === hint.row)
    .getOrElse(false.B)
  // Field replays come directly from the shared pending slots. An invalidation
  // kills a slot before it can be accepted, including on this very cycle.
  private val current = rowsValid(hint.row) && !isReplacing &&
    Mux(field, !invalidating, returnedEntry.generation === hint.generation)
  private val replayable = current && qualified(returnedEntry, returnedConfidence) && !hint.dataType.floating
  io.returned.ready := !replayable || replay.io.input.ready
  private val granted = io.cooperation.map(_.grant.valid).getOrElse(false.B)
  replay.io.input.valid := io.returned.valid && replayable && (!field || granted)
  replay.io.input.bits.bytes := io.returned.bits.bytes
  replay.io.input.bits.size := hint.dataType.size
  replay.io.input.bits.sext := hint.dataType.sext
  replay.io.input.bits.floating := hint.dataType.floating
  private val owner = Wire(new ReplayOwner)
  owner.consumer := returnedEntry.dependence.consumer
  owner.dataType := returnedEntry.dependence.consumerType
  owner.source := hint.source
  io.cooperation.foreach { joint =>
    // Only demand-derived LLDP sends can teach a field. When all owners are
    // busy keep the native request, but drop an untrackable cooperative one.
    joint.bind.valid := io.returned.fire && replayable && !invalidating && !io.flush &&
      (hint.source === LLDPValueSource.Demand || field)
    joint.bind.bits.training := !field
    joint.bind.bits.row := hint.row
    joint.bind.bits.field := Cat(hint.dataType.sext, hint.dataType.size, hint.offset)
    joint.bind.bits.origin := io.returned.bits.origin.get
    joint.bind.bits.lane := io.returned.bits.fieldLane.get.bits
    owner.coopOwner.get.valid := joint.bind.valid && joint.grant.valid
    owner.coopOwner.get.bits := joint.grant.bits
  }
  replay.io.input.bits.source := owner.asUInt
  replay.io.input.bits.descriptor := returnedEntry.dependence.descriptor

  private val replayOwner = replay.io.output.bits.source.asTypeOf(new ReplayOwner)
  io.candidate.valid := replay.io.output.valid
  io.candidate.bits.vaddr := replay.io.output.bits.vaddr
  io.candidate.bits.consumer := replayOwner.consumer
  io.candidate.bits.dataType := replayOwner.dataType
  io.candidate.bits.source := replayOwner.source
  io.candidate.bits.coopOwner.foreach(_ := replayOwner.coopOwner.get)
  replay.io.output.ready := io.candidate.ready
}
