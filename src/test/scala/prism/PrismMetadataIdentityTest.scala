package prism

import chisel3._
import chisel3.util._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import xscache.prism._

/** A registered metadata peer echoes identities and can put unrelated replies ahead of the real one. */
class PrismMetadataIdentityHarness extends Module {
  val io = IO(new Bundle {
    val fence = Input(Bool())
    val inject = Input(Bool())
    val mismatch = Input(UInt(3.W))
    val commands = Output(UInt(32.W))
    val completed = Output(UInt(32.W))
    val unmatched = Output(UInt(64.W))
    val waitingResult = Output(Bool())
    val wrapped = Output(Bool())
    val fault = Output(Bool())
  })
  val engine = Module(new PrismEngine)
  val replies = Module(new Queue(new PrismMetaResult, 1))
  val eventNumber = RegInit(1.U(64.W))
  val commands = RegInit(0.U(32.W))
  val completed = RegInit(0.U(32.W))
  val wrapped = RegInit(false.B)
  engine.io.event.valid := commands < 65538.U
  engine.io.event.bits := 0.U.asTypeOf(engine.io.event.bits)
  engine.io.event.bits.sequence := eventNumber
  engine.io.event.bits.pc := "h1000".U
  engine.io.event.bits.block := eventNumber(41, 0)
  when(engine.io.event.fire) { eventNumber := eventNumber + 1.U }
  when(engine.io.complete.valid) { completed := completed + 1.U }
  engine.io.markovWays := 8.U
  engine.io.patWays := 0.U
  engine.io.epoch := 0.U
  engine.io.permissionEpoch := 0.U
  engine.io.clearFilterThrough.valid := false.B
  engine.io.clearFilterThrough.bits := 0.U
  engine.io.candidate.ready := true.B
  engine.io.accepted.valid := false.B
  engine.io.accepted.bits := false.B
  engine.io.metadataIdle := io.fence && !replies.io.deq.valid
  replies.io.enq.valid := engine.io.metadata.valid
  engine.io.metadata.ready := replies.io.enq.ready
  replies.io.enq.bits := 0.U.asTypeOf(replies.io.enq.bits)
  replies.io.enq.bits.identify(engine.io.metadata.bits)
  replies.io.enq.bits.accepted := true.B
  replies.io.enq.bits.changed := engine.io.metadata.bits.update && !engine.io.metadata.bits.skip
  replies.io.enq.bits.status := Mux(!engine.io.metadata.bits.update, PrismMetaStatus.miss,
    Mux(engine.io.metadata.bits.skip, PrismMetaStatus.skip, PrismMetaStatus.insert))
  when(engine.io.metadata.fire) {
    assert(engine.io.metadata.bits.token === commands(15, 0))
    commands := commands + 1.U
    when(commands === 65536.U) {
      assert(io.fence)
      wrapped := true.B
    }
  }
  engine.io.metadataResult.valid := replies.io.deq.valid
  engine.io.metadataResult.bits := replies.io.deq.bits
  replies.io.deq.ready := engine.io.metadataResult.ready && !io.inject
  when(io.inject) {
    switch(io.mismatch) {
      is(0.U) { engine.io.metadataResult.bits.key := replies.io.deq.bits.key ^ 1.U }
      is(1.U) { engine.io.metadataResult.bits.sequence := replies.io.deq.bits.sequence ^ 1.U }
      is(2.U) { engine.io.metadataResult.bits.step := replies.io.deq.bits.step ^ 1.U }
      is(3.U) { engine.io.metadataResult.bits.pat := !replies.io.deq.bits.pat }
      is(4.U) { engine.io.metadataResult.bits.update := !replies.io.deq.bits.update }
      is(5.U) { engine.io.metadataResult.bits.epoch := replies.io.deq.bits.epoch ^ 1.U }
      is(6.U) { engine.io.metadataResult.bits.token := replies.io.deq.bits.token ^ 1.U }
      is(7.U) { engine.io.metadataResult.bits.status := PrismMetaStatus.ownershipRejected }
    }
  }
  io.commands := commands
  io.completed := completed
  io.unmatched := engine.io.unmatchedResults
  io.waitingResult := replies.io.deq.valid
  io.wrapped := wrapped
  io.fault := engine.io.fault
}

class PrismMetadataIdentityTest extends AnyFlatSpec with ChiselSim {
  behavior of "PRISM metadata credit and identities"

  it should "drain each unrelated identity without consuming the active credit" in {
    simulate(new PrismMetadataIdentityHarness) { dut =>
      dut.io.fence.poke(true.B)
      dut.io.inject.poke(false.B)
      dut.io.mismatch.poke(0.U)
      dut.clock.step(16400)
      var cycles = 0
      while (!dut.io.waitingResult.peek().litToBoolean && cycles < 100) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 100)
      val commands = dut.io.commands.peek().litValue
      val completed = dut.io.completed.peek().litValue
      dut.io.inject.poke(true.B)
      for (field <- 0 until 7) {
        dut.io.mismatch.poke(field.U)
        dut.clock.step()
        dut.io.unmatched.expect((field + 1).U)
        dut.io.commands.expect(commands.U)
        dut.io.completed.expect(completed.U)
        dut.io.fault.expect(false.B)
      }
      dut.io.inject.poke(false.B)
      dut.clock.step(100)
      assert(dut.io.completed.peek().litValue > completed)
      dut.io.unmatched.expect(7.U)
      dut.io.fault.expect(false.B)
    }
  }

  it should "wait for the complete metadata fence before reusing token zero after all 65536 tokens" in {
    simulate(new PrismMetadataIdentityHarness) { dut =>
      dut.io.fence.poke(false.B)
      dut.io.inject.poke(false.B)
      dut.io.mismatch.poke(0.U)
      var cycles = 0
      while (dut.io.commands.peek().litValue < 65536 && cycles < 3000000) {
        dut.clock.step(10000)
        cycles += 10000
      }
      assert(cycles < 3000000)
      dut.io.commands.expect(65536.U)
      dut.clock.step(100)
      dut.io.commands.expect(65536.U)
      dut.io.wrapped.expect(false.B)
      dut.io.fence.poke(true.B)
      dut.clock.step(100)
      dut.io.wrapped.expect(true.B)
      dut.io.unmatched.expect(0.U)
      dut.io.fault.expect(false.B)
      println(s"metadata token cycle covered in $cycles cycles")
    }
  }

  it should "release a matching rejected command once and latch a fault" in {
    simulate(new PrismMetadataIdentityHarness) { dut =>
      dut.io.fence.poke(true.B)
      dut.io.inject.poke(false.B)
      dut.io.mismatch.poke(7.U)
      dut.clock.step(16400)
      var cycles = 0
      while (!dut.io.waitingResult.peek().litToBoolean && cycles < 100) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 100)
      val completed = dut.io.completed.peek().litValue
      dut.io.inject.poke(true.B)
      dut.clock.step()
      dut.io.fault.expect(true.B)
      dut.io.inject.poke(false.B)
      dut.clock.step(20)
      dut.io.completed.expect((completed + 1).U)
      dut.io.unmatched.expect(1.U)
    }
  }
}
