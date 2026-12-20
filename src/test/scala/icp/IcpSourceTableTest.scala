package icp

import chisel3._
import chisel3.util._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import xiangshan.mem.prefetch.icp._

class IcpQueuedSourceTable extends Module {
  val table = Module(new IcpSourceTable)
  val io = IO(chiselTypeOf(table.io))
  table.io.allocate <> Queue(io.allocate, 2, flush = Some(io.flush))
  table.io.observe := io.observe
  table.io.query <> io.query
  io.result <> table.io.result
  table.io.context := io.context
  table.io.flush := io.flush
}

class IcpSourceTableTest extends AnyFlatSpec with ChiselSim {
  behavior of "IcpSourceTable"

  it should "track two stable values in retirement order and preserve held responses across a flush" in {
    simulate(new IcpSourceTable) { dut =>
      dut.io.context.poke(1.U)
      dut.io.flush.poke(false.B)
      dut.io.allocate.valid.poke(false.B)
      dut.io.allocate.bits.pc.poke(0x1000.U)
      dut.io.allocate.bits.operand.poke(false.B)
      dut.io.query.valid.poke(false.B)
      dut.io.query.bits.pc.poke(0x1000.U)
      dut.io.query.bits.operand.poke(false.B)
      dut.io.query.bits.context.poke(1.U)
      dut.io.query.bits.transaction.poke(7.U)
      dut.io.query.bits.requestId.poke(5.U)
      dut.io.result.ready.poke(false.B)
      for (lane <- 0 until 8) {
        dut.io.observe(lane).valid.poke(false.B)
        dut.io.observe(lane).bits.pc.poke(0x1000.U)
        dut.io.observe(lane).bits.context.poke(1.U)
        for (operand <- 0 until 2) {
          dut.io.observe(lane).bits.value(operand).poke(0.U)
          dut.io.observe(lane).bits.valueValid(operand).poke(false.B)
        }
      }
      def allocate(operand: Boolean): Unit = {
        dut.io.allocate.bits.operand.poke(operand.B)
        dut.io.allocate.valid.poke(true.B)
        dut.clock.step()
        dut.io.allocate.valid.poke(false.B)
      }
      def observe(lane: Int, first: Int, second: Int, valid: Boolean = true): Unit = {
        dut.io.observe(lane).valid.poke(true.B)
        dut.io.observe(lane).bits.value(0).poke(first.U)
        dut.io.observe(lane).bits.value(1).poke(second.U)
        dut.io.observe(lane).bits.valueValid(0).poke(valid.B)
        dut.io.observe(lane).bits.valueValid(1).poke(valid.B)
      }
      def clearObservations(): Unit =
        for (lane <- 0 until 8) dut.io.observe(lane).valid.poke(false.B)
      def query(operand: Boolean, hit: Boolean, confident: Boolean, value: Int, consume: Boolean = true): Unit = {
        dut.io.query.bits.operand.poke(operand.B)
        dut.io.query.valid.poke(true.B)
        dut.io.query.ready.expect(true.B)
        dut.clock.step()
        dut.io.query.valid.poke(false.B)
        dut.io.result.valid.expect(true.B)
        dut.io.result.bits.hit.expect(hit.B)
        dut.io.result.bits.confident.expect(confident.B)
        dut.io.result.bits.value.expect(value.U)
        if (consume) {
          dut.io.result.ready.poke(true.B)
          dut.clock.step()
          dut.io.result.ready.poke(false.B)
        }
      }
      allocate(false)
      allocate(true)
      observe(0, 9, 3)
      observe(1, 9, 3)
      dut.clock.step()
      clearObservations()
      query(false, hit = true, confident = true, value = 9)
      query(true, hit = true, confident = true, value = 3)

      observe(0, 9, 3)
      observe(1, 0, 0, valid = false)
      observe(2, 9, 3)
      dut.clock.step()
      clearObservations()
      query(false, hit = true, confident = false, value = 9)
      observe(0, 9, 3)
      dut.clock.step()
      clearObservations()
      query(false, hit = true, confident = true, value = 9)
      observe(0, 12, 3)
      dut.clock.step()
      clearObservations()
      query(false, hit = true, confident = false, value = 12, consume = false)
      dut.io.flush.poke(true.B)
      dut.io.context.poke(2.U)
      dut.clock.step(3)
      dut.io.result.valid.expect(true.B)
      dut.io.result.bits.value.expect(12.U)
      dut.io.result.bits.context.expect(1.U)
      dut.io.result.ready.poke(true.B)
      dut.clock.step()
      dut.io.result.ready.poke(false.B)
      dut.io.flush.poke(false.B)
      dut.io.query.bits.context.poke(2.U)
      query(false, hit = false, confident = false, value = 0)
    }
  }

  it should "remove queued contextless allocations when the learning context is flushed" in {
    simulate(new IcpQueuedSourceTable) { dut =>
      dut.io.context.poke(1.U)
      dut.io.flush.poke(false.B)
      dut.io.allocate.valid.poke(true.B)
      dut.io.allocate.bits.pc.poke(0x1000.U)
      dut.io.allocate.bits.operand.poke(false.B)
      dut.io.query.valid.poke(false.B)
      dut.io.query.bits.pc.poke(0x1000.U)
      dut.io.query.bits.operand.poke(false.B)
      dut.io.query.bits.context.poke(2.U)
      dut.io.query.bits.transaction.poke(1.U)
      dut.io.query.bits.requestId.poke(1.U)
      dut.io.result.ready.poke(false.B)
      for (port <- dut.io.observe) {
        port.valid.poke(false.B)
        port.bits.pc.poke(0.U)
        port.bits.context.poke(1.U)
        for (operand <- 0 until 2) {
          port.bits.value(operand).poke(0.U)
          port.bits.valueValid(operand).poke(false.B)
        }
      }
      dut.io.allocate.ready.expect(true.B)
      dut.clock.step()
      dut.io.allocate.valid.poke(false.B)
      dut.io.context.poke(2.U)
      dut.io.flush.poke(true.B)
      dut.clock.step()
      dut.io.flush.poke(false.B)
      dut.clock.step(3)
      dut.io.query.valid.poke(true.B)
      dut.io.query.ready.expect(true.B)
      dut.clock.step()
      dut.io.query.valid.poke(false.B)
      dut.io.result.valid.expect(true.B)
      dut.io.result.bits.hit.expect(false.B)
      dut.io.result.ready.poke(true.B)
      dut.clock.step()
      dut.io.result.ready.poke(false.B)
      dut.io.allocate.bits.pc.poke(0x2000.U)
      dut.io.allocate.valid.poke(true.B)
      dut.clock.step()
      dut.io.allocate.valid.poke(false.B)
      dut.clock.step(2)
      dut.io.query.bits.pc.poke(0x2000.U)
      dut.io.query.valid.poke(true.B)
      dut.clock.step()
      dut.io.query.valid.poke(false.B)
      dut.io.result.valid.expect(true.B)
      dut.io.result.bits.hit.expect(true.B)
      dut.io.result.bits.confident.expect(false.B)
    }
  }
}
