package xiangshan.mem.prefetch

import chisel3._
import chisel3.util._
import utility.ReplacementPolicy

private[xiangshan] class LldpDataType extends Bundle {
  val size = UInt(2.W)
  val sext = Bool()
  val floating = Bool()
}

private[xiangshan] class LldpDependence(pcBits: Int) extends Bundle {
  val producer = UInt(pcBits.W)
  val consumer = UInt(pcBits.W)
  val descriptor = new LldpReplayDescriptor
  val consumerType = new LldpDataType
}

private[xiangshan] object LldpValueSource extends ChiselEnum {
  val Demand, Spatial, Chain = Value
}

private[prefetch] class LldpValueHint(rowBits: Int, generationBits: Int, offsetBits: Int, contextBits: Int)
    extends Bundle {
  val row = UInt(rowBits.W)
  val generation = UInt(generationBits.W)
  val context = UInt(contextBits.W)
  val dataType = new LldpDataType
  val offset = UInt(offsetBits.W)
  val source = LldpValueSource()
}

private[prefetch] class LldpTable(pcBits: Int, contextBits: Int, offsetBits: Int = 6, rows: Int = LldpPolicy.DependenceRows)
    extends Module {
  require(rows >= 2 && isPow2(rows))
  private val rowBits = log2Ceil(rows)
  import LldpPolicy._

  private val generationBits = RuleGenerationBits

  val io = IO(new Bundle {
    val context = Input(UInt(contextBits.W))
    val clear = Input(Bool())
    val train = Flipped(Decoupled(new Bundle {
      val dependence = new LldpDependence(pcBits)
    }))
    val role = Decoupled(new Bundle {
      val pc = UInt(pcBits.W)
      val context = UInt(contextBits.W)
      val roles = UInt(2.W)
    })
    val lookup = Flipped(Valid(new Bundle {
      val pc = UInt(pcBits.W)
      val dataType = new LldpDataType
      val offset = UInt(offsetBits.W)
      val source = LldpValueSource()
      val depth = Bool()
    }))
    val hint = Valid(new LldpValueHint(rowBits, generationBits, offsetBits, contextBits))
    val addressRule = Valid(new Bundle {
      val consumer = UInt(pcBits.W)
      val dataType = new LldpDataType
      val generation = UInt(generationBits.W)
    })
    val addressTrainKey = Input(new Bundle {
      val producer = UInt(pcBits.W)
      val consumer = UInt(pcBits.W)
    })
    val addressTrainGeneration = Valid(UInt(generationBits.W))
    val returned = Flipped(Decoupled(new Bundle {
      val hint = new LldpValueHint(rowBits, generationBits, offsetBits, contextBits)
      val bytes = UInt(64.W)
    }))
    val candidate = Decoupled(new Bundle {
      val vaddr = UInt(64.W)
      val context = UInt(contextBits.W)
      val consumer = UInt(pcBits.W)
      val dataType = new LldpDataType
      val source = LldpValueSource()
    })
  })

  private class Entry extends Bundle {
    val dependence = new LldpDependence(pcBits)
    val generation = UInt(generationBits.W)
    val producerConf = UInt(ConfidenceBits.W)
    val consumerConf = UInt(ConfidenceBits.W)
    val offsetConf = UInt(ConfidenceBits.W)
  }

  private val rowsValid = RegInit(0.U(rows.W))
  private val entries = Reg(Vec(rows, new Entry))
  private val generation = RegInit(0.U(generationBits.W))
  private val replace = ReplacementPolicy.fromString("plru", rows)
  private val train = Module(new Queue(chiselTypeOf(io.train.bits), TrainQueueDepth, hasFlush = true))
  train.io.flush.get := io.clear
  train.io.enq.valid := io.train.valid && !io.clear
  train.io.enq.bits := io.train.bits
  io.train.ready := train.io.enq.ready && !io.clear

  // Reserve a notification slot when the dependence commits. A slow role
  // consumer cannot hold the rule-table update until this queue fills.
  private val notifications = Module(new Queue(new Bundle {
    val producer = UInt(pcBits.W)
    val consumer = UInt(pcBits.W)
  }, RoleQueueDepth, hasFlush = true))
  notifications.io.flush.get := io.clear
  notifications.io.enq.valid := train.io.deq.valid && !io.clear
  notifications.io.enq.bits.producer := train.io.deq.bits.dependence.producer
  notifications.io.enq.bits.consumer := train.io.deq.bits.dependence.consumer
  train.io.deq.ready := notifications.io.enq.ready && !io.clear
  private val roleHead = notifications.io.deq
  private val consumerPending = RegInit(false.B)
  private val dual = roleHead.bits.producer === roleHead.bits.consumer
  io.role.valid := roleHead.valid && !io.clear
  io.role.bits.context := io.context
  io.role.bits.pc := Mux(consumerPending, roleHead.bits.consumer, roleHead.bits.producer)
  io.role.bits.roles := Mux(dual, 3.U, Mux(consumerPending, 2.U, 1.U))
  roleHead.ready := io.role.ready && (dual || consumerPending) && !io.clear
  when(io.role.fire) { consumerPending := !dual && !consumerPending }
  when(io.clear) { consumerPending := false.B }

  private def matches(pc: UInt): UInt = VecInit(entries.zipWithIndex.map { case (entry, index) =>
    rowsValid(index) && entry.dependence.producer === pc
  }).asUInt

  private def increase(value: UInt): UInt = value + !value.andR

  private val sample = train.io.deq.bits
  private val trainHits = matches(sample.dependence.producer)
  private val trainHit = trainHits.orR
  private val trainRow = Mux(trainHit, OHToUInt(trainHits),
    Mux(rowsValid.andR, replace.way, PriorityEncoder(~rowsValid)))
  private val trainOld = entries(trainRow)
  private val sameConsumer = trainHit && trainOld.dependence.consumer === sample.dependence.consumer
  private val sameOffset = trainOld.dependence.descriptor.displacement === sample.dependence.descriptor.displacement
  when(train.io.deq.fire) {
    val entry = entries(trainRow)
    entry.dependence := sample.dependence
    entry.producerConf := Mux(!trainHit, InitialProducerConfidence.U,
      Mux(sameConsumer, trainOld.producerConf, increase(trainOld.producerConf)))
    entry.consumerConf := Mux(sameConsumer, increase(trainOld.consumerConf), 1.U)
    entry.offsetConf := Mux(!sameConsumer, 1.U,
      Mux(sameOffset, increase(trainOld.offsetConf), trainOld.offsetConf - trainOld.offsetConf.orR))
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
  private val dataFits = (lookup.offset +& (1.U(8.W) << lookup.dataType.size)) <= (1 << offsetBits).U
  private val depthFits = lookup.source =/= LldpValueSource.Chain || !lookup.depth
  io.hint.valid := io.lookup.valid && !io.clear && lookupHits.orR && lookupEntry.producerConf >= 2.U &&
    dataFits && depthFits && !lookup.dataType.floating
  io.hint.bits.row := lookupRow
  io.hint.bits.generation := lookupEntry.generation
  io.hint.bits.context := io.context
  io.hint.bits.dataType := lookup.dataType
  io.hint.bits.offset := lookup.offset
  io.hint.bits.source := lookup.source
  io.addressRule.valid := io.lookup.valid && !io.clear && lookupHits.orR && lookupEntry.producerConf >= 2.U &&
    lookupEntry.consumerConf >= ConsumerThreshold.U && dataFits && depthFits
  io.addressRule.bits.consumer := lookupEntry.dependence.consumer
  io.addressRule.bits.dataType := lookupEntry.dependence.consumerType
  io.addressRule.bits.generation := lookupEntry.generation
  private val addressTrainHits = matches(io.addressTrainKey.producer)
  private val addressTrainEntry = entries(OHToUInt(addressTrainHits))
  io.addressTrainGeneration.valid := addressTrainHits.orR &&
    addressTrainEntry.dependence.consumer === io.addressTrainKey.consumer
  io.addressTrainGeneration.bits := addressTrainEntry.generation

  private val lookupTouch = io.lookup.valid && lookupHits.orR && depthFits
  when(train.io.deq.fire || lookupTouch) {
    replace.access(Mux(train.io.deq.fire, trainRow, lookupRow))
  }

  private class ReplayOwner extends Bundle {
    val context = UInt(contextBits.W)
    val consumer = UInt(pcBits.W)
    val dataType = new LldpDataType
    val source = LldpValueSource()
  }
  private val replay = Module(new LldpReplay((new ReplayOwner).getWidth))
  replay.io.clear := io.clear
  private val hint = io.returned.bits.hint
  private val returnedEntry = entries(hint.row)
  private val isReplacing = train.io.deq.fire && !sameConsumer && trainRow === hint.row
  private val current = rowsValid(hint.row) && returnedEntry.generation === hint.generation &&
    hint.context === io.context && !io.clear && !isReplacing
  private val replayable = current && returnedEntry.consumerConf >= ConsumerThreshold.U && returnedEntry.offsetConf >= 3.U &&
    returnedEntry.dependence.descriptor.length =/= 0.U && !hint.dataType.floating
  io.returned.ready := !replayable || replay.io.input.ready
  replay.io.input.valid := io.returned.valid && replayable
  replay.io.input.bits.bytes := io.returned.bits.bytes
  replay.io.input.bits.size := hint.dataType.size
  replay.io.input.bits.sext := hint.dataType.sext
  replay.io.input.bits.floating := hint.dataType.floating
  private val owner = Wire(new ReplayOwner)
  owner.context := hint.context
  owner.consumer := returnedEntry.dependence.consumer
  owner.dataType := returnedEntry.dependence.consumerType
  owner.source := hint.source
  replay.io.input.bits.source := owner.asUInt
  replay.io.input.bits.descriptor := returnedEntry.dependence.descriptor

  private val replayOwner = replay.io.output.bits.source.asTypeOf(new ReplayOwner)
  io.candidate.valid := replay.io.output.valid
  io.candidate.bits.vaddr := replay.io.output.bits.vaddr
  io.candidate.bits.context := replayOwner.context
  io.candidate.bits.consumer := replayOwner.consumer
  io.candidate.bits.dataType := replayOwner.dataType
  io.candidate.bits.source := replayOwner.source
  replay.io.output.ready := io.candidate.ready
}
