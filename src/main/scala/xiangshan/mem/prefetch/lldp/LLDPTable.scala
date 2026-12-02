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

private[prefetch] class LLDPTable(inputPCBits: Int, offsetBits: Int = 6, rows: Int = dependenceRows)
    extends Module {
  require(rows >= 2 && isPow2(rows))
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
    // LLDPT uses the rule to look up a physical-address prediction.
    val addressRule = Valid(new Bundle {
      val consumer = UInt(inputPCBits.W)
      val dataType = new LLDPDataType
      val generation = UInt(generationBits.W)
    })
    // LLDPT address training checks that the producer/consumer rule still
    // exists and tags its sample with the returned rule generation.
    val addressTrainKey = Input(new Bundle {
      val producer = UInt(inputPCBits.W)
      val consumer = UInt(inputPCBits.W)
    })
    val addressTrainGeneration = Valid(UInt(generationBits.W))
    val returned = Flipped(Decoupled(new Bundle {
      val hint = new LLDPValueHint(rowBits, generationBits, offsetBits)
      val bytes = UInt(64.W)
    }))
    val candidate = Decoupled(new Bundle {
      val vaddr = UInt(64.W)
      val consumer = UInt(inputPCBits.W)
      val dataType = new LLDPDataType
      val source = LLDPValueSource()
    })
  })

  private class Entry extends Bundle {
    val dependence = new LLDPDependence(inputPCBits)
    val generation = UInt(generationBits.W)
  }

  private class Confidence extends Bundle {
    val producerConf = UInt(confidenceBits.W)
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
  when(dependenceTrain.fire) {
    val entry = entries(trainRow)
    entry.dependence := sample.dependence
    trainConfidence.producerConf := Mux(!trainHit, initialProducerConfidence.U,
      Mux(sameConsumer, trainConfidence.producerConf, increase(trainConfidence.producerConf)))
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
  io.hint.valid := io.lookup.valid && lookupHits.orR && lookupConfidence.producerConf >= producerThreshold.U &&
    dataFits && depthFits && !lookup.dataType.floating
  io.hint.bits.row := lookupRow
  io.hint.bits.generation := lookupEntry.generation
  io.hint.bits.dataType := lookup.dataType
  io.hint.bits.offset := lookup.offset
  io.hint.bits.source := lookup.source
  io.addressRule.valid := io.lookup.valid && lookupHits.orR && lookupConfidence.producerConf >= producerThreshold.U &&
    lookupConfidence.consumerConf >= consumerThreshold.U && dataFits && depthFits
  io.addressRule.bits.consumer := lookupEntry.dependence.consumer
  io.addressRule.bits.dataType := lookupEntry.dependence.consumerType
  io.addressRule.bits.generation := lookupEntry.generation
  private val addressTrainHits = matches(io.addressTrainKey.producer)
  private val addressTrainEntry = entries(OHToUInt(addressTrainHits))
  io.addressTrainGeneration.valid := addressTrainHits.orR &&
    addressTrainEntry.dependence.consumer === io.addressTrainKey.consumer
  io.addressTrainGeneration.bits := addressTrainEntry.generation

  private val lookupTouch = io.lookup.valid && lookupHits.orR && depthFits
  when(dependenceTrain.fire || lookupTouch) {
    replace.access(Mux(dependenceTrain.fire, trainRow, lookupRow))
  }

  private class ReplayOwner extends Bundle {
    val consumer = UInt(inputPCBits.W)
    val dataType = new LLDPDataType
    val source = LLDPValueSource()
  }
  private val replay = Module(new LLDPReplay((new ReplayOwner).getWidth))
  replay.io.flush := io.flush
  private val hint = io.returned.bits.hint
  private val returnedEntry = entries(hint.row)
  private val returnedConfidence = confidence(hint.row)
  private val isReplacing = dependenceTrain.fire && !sameConsumer && trainRow === hint.row
  private val current = rowsValid(hint.row) && returnedEntry.generation === hint.generation && !isReplacing
  private val replayable = current && returnedConfidence.consumerConf >= consumerThreshold.U &&
    returnedConfidence.offsetConf >= consumerThreshold.U &&
    returnedEntry.dependence.descriptor.length =/= 0.U && !hint.dataType.floating
  io.returned.ready := !replayable || replay.io.input.ready
  replay.io.input.valid := io.returned.valid && replayable
  replay.io.input.bits.bytes := io.returned.bits.bytes
  replay.io.input.bits.size := hint.dataType.size
  replay.io.input.bits.sext := hint.dataType.sext
  replay.io.input.bits.floating := hint.dataType.floating
  private val owner = Wire(new ReplayOwner)
  owner.consumer := returnedEntry.dependence.consumer
  owner.dataType := returnedEntry.dependence.consumerType
  owner.source := hint.source
  replay.io.input.bits.source := owner.asUInt
  replay.io.input.bits.descriptor := returnedEntry.dependence.descriptor

  private val replayOwner = replay.io.output.bits.source.asTypeOf(new ReplayOwner)
  io.candidate.valid := replay.io.output.valid
  io.candidate.bits.vaddr := replay.io.output.bits.vaddr
  io.candidate.bits.consumer := replayOwner.consumer
  io.candidate.bits.dataType := replayOwner.dataType
  io.candidate.bits.source := replayOwner.source
  replay.io.output.ready := io.candidate.ready
}
