package prism

import chisel3._
import chisel3.util._
import chisel3.simulator.scalatest.ChiselSim
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import utility.{PerfCounterOptions, PerfCounterOptionsKey, XSPerfLevel}
import xscache.chi._

class PrismChiTransportHarness(implicit p: Parameters) extends Module {
  val io = IO(new Bundle {
    val request = Flipped(Decoupled(new CHIREQ))
    val origin = Input(UInt(67.W))
    val received = Decoupled(new CHIREQ)
    val receivedOrigin = Output(UInt(67.W))
    val active = Input(Bool())
    val reclaimed = Output(Bool())
  })
  val sender = Module(new Decoupled2LCredit(new CHIREQ, sidebandBits = 67))
  val receiver = Module(new LCredit2Decoupled(new CHIREQ, lcreditNum = 4, sidebandBits = 67))
  sender.io.in <> io.request
  sender.io.sidebandIn.get := io.origin
  receiver.io.in <> sender.io.out
  receiver.io.sidebandIn.get := sender.io.sidebandOut.get
  io.received <> receiver.io.out
  io.receivedOrigin := receiver.io.sidebandOut.get
  sender.io.state := LinkState(Mux(io.active, LinkStates.RUN, LinkStates.DEACTIVATE))
  receiver.io.state := LinkState(Mux(io.active, LinkStates.RUN, LinkStates.DEACTIVATE))
  io.reclaimed := receiver.io.reclaimLCredit
}

class PrismChiTransportTest extends AnyFlatSpec with ChiselSim {
  private implicit val parameters: Parameters = Parameters.empty.alterPartial {
    case PerfCounterOptionsKey => PerfCounterOptions(false, false, XSPerfLevel.NORMAL, 0)
  }
  behavior of "CHI origin sideband"

  it should "follow the same credits and queue slots as each request under backpressure" in {
    simulate(new PrismChiTransportHarness) { dut =>
      dut.io.active.poke(true.B)
      dut.io.request.valid.poke(false.B)
      dut.io.received.ready.poke(false.B)
      def zero(data: Data): Unit = data match {
        case value: Bool => value.poke(false.B)
        case value: UInt => value.poke(0.U)
        case value: Aggregate => value.getElements.foreach(zero)
      }
      zero(dut.io.request.bits)
      dut.clock.step(10)
      val expected = collection.mutable.Queue.empty[(Int, BigInt)]
      var sent = 0
      var received = 0
      var cycles = 0
      var stalled: Option[(BigInt, BigInt)] = None
      while (received < 64 && cycles < 2000) {
        val emit = sent < 64
        val ready = cycles > 20 && cycles % 13 >= 5
        val origin = (BigInt(1) << 66) | (BigInt(sent) << 31) | (BigInt(sent) * 0x1234567L)
        dut.io.request.valid.poke(emit.B)
        dut.io.request.bits.opcode.poke(1.U)
        dut.io.request.bits.txnID.poke(sent.U)
        dut.io.request.bits.addr.poke((0x80000000L + sent * 64L).U)
        dut.io.origin.poke(origin.U)
        dut.io.received.ready.poke(ready.B)
        if (emit && dut.io.request.ready.peek().litToBoolean) {
          expected.enqueue((sent, origin))
          sent += 1
        }
        if (dut.io.received.valid.peek().litToBoolean) {
          val observedId = dut.io.received.bits.txnID.peek().litValue
          val observedOrigin = dut.io.receivedOrigin.peek().litValue
          stalled.foreach { previous => assert(previous == ((observedId, observedOrigin))) }
          if (ready) {
            val (id, metadata) = expected.dequeue()
            assert(observedId == id && observedOrigin == metadata)
            dut.io.received.bits.addr.expect((0x80000000L + id * 64L).U)
            received += 1
            stalled = None
          } else stalled = Some((observedId, observedOrigin))
        }
        dut.clock.step()
        cycles += 1
      }
      assert(received == 64 && expected.isEmpty)
      dut.io.request.valid.poke(false.B)
      dut.io.active.poke(false.B)
      dut.clock.step(16)
      dut.io.reclaimed.expect(true.B)
      dut.io.received.valid.expect(false.B)
    }
  }
}
