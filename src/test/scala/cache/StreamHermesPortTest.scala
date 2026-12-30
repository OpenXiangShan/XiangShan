package cache

import chisel3._
import chisel3.util._
import chisel3.simulator.scalatest.ChiselSim
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import top.DefaultConfig
import xiangshan.{XSCoreParamsKey, XSTileKey}
import xiangshan.mem.prefetch.{StreamBitVectorArray, HermesL1, TrainReqBundle}
import xscache.coupledL2.prefetch.{DecoupledBusyGate, HermesL2Filter}
import utility.Constantin

object PortTestParameters {
  def apply(): Parameters = {
    val base = new DefaultConfig(1)
    base.alterPartial {
      case XSCoreParamsKey => base(XSTileKey).head
      case utility.PerfCounterOptionsKey => utility.PerfCounterOptions(false, false, utility.XSPerfLevel.CRITICAL, 0)
      case utility.LogUtilsOptionsKey => utility.LogUtilsOptions(false, false, false)
    }
  }
}

class StreamPortHarness extends Module {
  implicit val p: Parameters = PortTestParameters()
  Constantin.init(false)
  val io = IO(new Bundle {
    val address = Input(UInt(64.W))
    val train = Input(Bool())
    val blocked = Input(Bool())
    val enabled = Input(Bool())
    val ddr = Valid(UInt(64.W))
    val trigger = Output(UInt(64.W))
    val ordinary = Output(Bool())
  })
  val stream = Module(new StreamBitVectorArray)
  stream.io.enable := true.B
  stream.io.fdbkDegree := 1.U
  stream.io.flush := false.B
  stream.io.dynamic_depth := 0.U
  stream.io.confidence := 1.U
  stream.io.ddrEnable := io.enabled
  stream.io.snPrefetchBlocked := io.blocked
  stream.io.train_req.valid := io.train
  stream.io.train_req.bits := 0.U.asTypeOf(stream.io.train_req.bits)
  stream.io.train_req.bits.vaddr := io.address
  stream.io.train_req.bits.paddr := io.address
  stream.io.train_req.bits.miss := true.B
  stream.io.stream_lookup_req.valid := false.B
  stream.io.stream_lookup_req.bits := 0.U
  val req = stream.io.ddr_prefetch_req.bits
  io.ddr.valid := stream.io.ddr_prefetch_req.valid
  io.ddr.bits := (req.region << (log2Ceil(req.bit_vec.getWidth) + 6)) | (PriorityEncoder(req.bit_vec) << 6)
  io.trigger := req.trigger_va
  io.ordinary := stream.io.l3_prefetch_req.valid
}

class ObservedHermesL1(implicit p: Parameters) extends HermesL1 {
  val trainingObserved = IO(Output(Bool()))
  val memoryTrainingObserved = IO(Output(Bool()))
  trainingObserved := updateValid
  memoryTrainingObserved := updateOffchip
}

class HermesL1PortHarness extends Module {
  implicit val p: Parameters = PortTestParameters()
  Constantin.init(false)
  val io = IO(new Bundle {
    val train = Input(Bool())
    val address = Input(UInt(64.W))
    val blocked = Input(Bool())
    val feedback = Input(Bool())
    val offchip = Input(Bool())
    val issue = Decoupled(UInt(64.W))
    val trained = Output(Bool())
    val trainedMemory = Output(Bool())
  })
  val h = Module(new ObservedHermesL1)
  h.io.enable := true.B
  h.io.snPrefetchBlocked := io.blocked
  h.io.snPrefetchRetry := false.B
  h.io.snPrefetchRetryEpoch := false.B
  for (lane <- h.io.train.indices) {
    h.io.train(lane).valid := io.train && (lane == 0).B
    h.io.train(lane).bits := 0.U.asTypeOf(h.io.train(lane).bits)
    h.io.train(lane).bits.paddr := io.address
    h.io.train(lane).bits.vaddr := io.address
    h.io.train(lane).bits.pc := "h80000040".U
    h.io.train(lane).bits.miss := true.B
    h.io.train(lane).bits.isFirstIssue := true.B
  }
  h.io.l2Feedback.valid := io.feedback
  h.io.l2Feedback.bits.addr := io.address
  h.io.l2Feedback.bits.offchip := io.offchip
  h.io.l2Feedback.bits.merged := false.B
  io.issue.valid := h.io.issue.valid
  io.issue.bits := h.io.issue.bits.addr
  h.io.issue.ready := io.issue.ready
  io.trained := h.trainingObserved
  io.trainedMemory := h.memoryTrainingObserved
}

class StreamHermesPortTest extends AnyFlatSpec with ChiselSim {
  behavior of "ported upstream Stream/Hermes controls"
  it should "retain the original 996-line Stream DDR lookahead while pressure suppresses only its DDR branch" in {
    simulate(new StreamPortHarness) { d =>
      d.io.enabled.poke(true.B)
      d.io.train.poke(true.B)
      var sent = 0; var normalBlocked = 0
      for (i <- 0 until 180) {
        val blocked = i >= 90
        d.io.blocked.poke(blocked.B)
        d.io.address.poke((BigInt("80000000", 16) + i * 64).U)
        if (d.io.ddr.valid.peek().litToBoolean) {
          if (i >= 94) fail("DDR request generated after pressure pipeline drained")
          val target = d.io.ddr.bits.peek().litValue
          val trigger = d.io.trigger.peek().litValue & ~BigInt(63)
          assert(target - trigger == 996 * 64, s"target=$target trigger=$trigger")
          sent += 1
        }
        if (blocked && d.io.ordinary.peek().litToBoolean) normalBlocked += 1
        d.clock.step()
      }
      assert(sent > 0, "Stream never generated DDR traffic")
      assert(normalBlocked > 0, "DDR pressure incorrectly stopped ordinary L3 stream prefetch")
    }
  }
  it should "stop new queued offers during pressure but finish an already presented request" in {
    simulate(new DecoupledBusyGate(UInt(32.W))) { d =>
      d.io.in.valid.poke(true.B); d.io.in.bits.poke(99.U)
      d.io.out.ready.poke(false.B); d.io.busy.poke(true.B)
      d.io.out.valid.expect(false.B)
      d.clock.step(3)
      d.io.busy.poke(false.B)
      d.io.out.valid.expect(true.B)
      d.clock.step()
      d.io.busy.poke(true.B)
      d.io.out.valid.expect(true.B)
      d.io.out.ready.poke(true.B)
      d.clock.step()
      d.io.out.valid.expect(false.B)
      d.io.in.ready.expect(false.B)
    }
  }
  it should "keep L2 training live when speculative issue is pressure-blocked" in {
    simulate(new HermesL2Filter(40, 1)) { d =>
      d.io.enable.poke(true.B); d.io.issueBlocked.poke(true.B)
      d.io.activation.poke((-18).S); d.io.trainingNegative.poke((-35).S); d.io.trainingPositive.poke(40.S)
      d.io.candidate.valid.poke(true.B)
      d.io.candidate.bits.addr.poke("h80001000".U); d.io.candidate.bits.context.poke(0.U)
      d.io.candidate.bits.source.poke(0.U); d.io.candidate.bits.alreadyMiss.poke(true.B)
      d.io.issue.ready.poke(true.B)
      d.io.outcomes(0).valid.poke(false.B)
      d.io.outcomes(0).bits.addr.poke("h80001000".U)
      d.io.outcomes(0).bits.lookupMiss.poke(false.B); d.io.outcomes(0).bits.merged.poke(false.B)
      d.io.outcomes(0).bits.trainable.poke(true.B); d.io.outcomes(0).bits.offchip.poke(true.B)
      d.clock.step()
      d.io.candidate.valid.poke(false.B)
      d.clock.step(3)
      d.io.issue.valid.expect(false.B)
      d.io.outcomes(0).valid.poke(true.B)
      d.clock.step()
      d.io.outcomes(0).valid.poke(false.B)
      d.io.training.valid.expect(true.B)
      d.io.training.bits.offchip.expect(true.B)
      d.io.training.bits.issued.expect(false.B)
    }
  }
  it should "train a pressure-suppressed L1 candidate from source feedback before issuing a later miss" in {
    simulate(new HermesL1PortHarness) { d =>
      d.io.train.poke(false.B); d.io.address.poke("h80001000".U)
      d.io.blocked.poke(true.B); d.io.feedback.poke(false.B); d.io.offchip.poke(true.B)
      d.io.issue.ready.poke(false.B)
      d.io.train.poke(true.B)
      d.clock.step()
      d.io.train.poke(false.B)
      d.clock.step(3)
      d.io.issue.valid.expect(false.B)
      d.io.feedback.poke(true.B)
      d.io.trained.expect(true.B)
      d.io.trainedMemory.expect(true.B)
      d.clock.step()
      d.io.feedback.poke(false.B)
      d.io.blocked.poke(false.B)
      d.io.address.poke("h80002000".U)
      d.io.train.poke(true.B)
      d.clock.step()
      d.io.train.poke(false.B)
      d.io.issue.valid.expect(true.B)
      d.io.issue.bits.expect("h80002000".U)
      d.clock.step(3)
      d.io.issue.valid.expect(true.B)
      d.io.issue.ready.poke(true.B)
      d.clock.step()
      d.io.issue.valid.expect(false.B)
    }
  }

}
