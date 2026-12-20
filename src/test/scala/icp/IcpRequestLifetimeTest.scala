package icp

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import top.IcpDefaultConfig
import utility.{PerfCounterOptions, PerfCounterOptionsKey, XSPerfLevel}
import xiangshan.{DebugOptionsKey, XSCoreParamsKey, XSTileKey}
import xiangshan.mem.prefetch.icp.IcpPrefetchIssue

class IcpRequestLifetimeTest extends AnyFlatSpec with ChiselSim {
  behavior of "ICP request lifetime"

  it should "deduplicate physical aliases and retain live identities across identifier wrap and cancellation" in {
    val base = new IcpDefaultConfig
    implicit val config = base.alterPartial {
      case XSCoreParamsKey => base(XSTileKey).head
      case DebugOptionsKey => base(DebugOptionsKey).copy(EnablePerfDebug = false)
      case PerfCounterOptionsKey => PerfCounterOptions(false, false, XSPerfLevel.VERBOSE, 0)
    }
    simulate(new IcpPrefetchIssue(completionPorts = 2, inflightEntries = 2)) { dut =>
      def zero(data: Data): Unit = data match {
        case value: Bool => value.poke(false.B)
        case value: UInt => value.poke(0.U)
        case value: Aggregate => value.getElements.foreach(zero)
      }
      zero(dut.io.prediction.bits)
      zero(dut.io.control)
      zero(dut.io.tlb.resp.bits)
      zero(dut.io.pmp)
      zero(dut.io.completed)
      dut.io.control.enable.poke(true.B)
      dut.io.control.context.poke(1.U)
      dut.io.control.transaction.poke(1.U)
      dut.io.prediction.valid.poke(false.B)
      dut.io.tlb.req.ready.poke(true.B)
      dut.io.tlb.resp.valid.poke(false.B)
      dut.io.request.ready.poke(false.B)
      dut.clock.step()

      def translate(virtual: BigInt, physical: BigInt, transaction: Int = 1): Unit = {
        zero(dut.io.prediction.bits)
        dut.io.prediction.bits.address.poke(virtual.U)
        dut.io.prediction.bits.pc.poke(0x1000.U)
        dut.io.prediction.bits.destination.poke(1.U)
        dut.io.prediction.bits.origin.context.poke(1.U)
        dut.io.prediction.bits.origin.transaction.poke(transaction.U)
        dut.io.prediction.valid.poke(true.B)
        dut.clock.step()
        dut.io.prediction.valid.poke(false.B)
        var cycles = 0
        while (!dut.io.tlb.req.valid.peek().litToBoolean && cycles < 20) {
          dut.clock.step()
          cycles += 1
        }
        dut.io.tlb.req.valid.expect(true.B)
        dut.clock.step()
        dut.io.tlb.resp.bits.paddr.foreach(_.poke(physical.U))
        dut.io.tlb.resp.valid.poke(true.B)
        dut.clock.step()
        dut.io.tlb.resp.valid.poke(false.B)
        dut.clock.step(2)
      }
      def send(): BigInt = {
        dut.io.request.valid.expect(true.B)
        val id = dut.io.request.bits.origin.requestId.peek().litValue
        dut.io.request.ready.poke(true.B)
        dut.clock.step()
        dut.io.request.ready.poke(false.B)
        id
      }
      def complete(id: BigInt, transaction: Int = 1): Unit = {
        dut.io.completed(0).valid.poke(true.B)
        dut.io.completed(0).bits.requestId.poke(id.U)
        dut.io.completed(0).bits.context.poke(1.U)
        dut.io.completed(0).bits.transaction.poke(transaction.U)
        dut.clock.step()
        dut.io.completed(0).valid.poke(false.B)
      }

      translate(0x4000, BigInt("80000000", 16))
      val heldId = send()
      dut.io.outstanding.expect(1.U)
      translate(0x5000, BigInt("80000000", 16))
      dut.io.request.valid.expect(false.B)
      dut.io.outstanding.expect(1.U)
      for (iteration <- 0 until 2050) {
        translate(0x6000, BigInt("80010000", 16))
        val id = send()
        assert(id != heldId)
        dut.io.outstanding.expect(2.U)
        complete(id)
      }
      dut.io.control.flush.poke(true.B)
      dut.clock.step()
      dut.io.control.flush.poke(false.B)
      dut.io.control.transaction.poke(2.U)
      dut.io.outstanding.expect(1.U)
      translate(0x7000, BigInt("80000000", 16), transaction = 2)
      val newId = send()
      assert(newId != heldId)
      complete(heldId)
      dut.io.outstanding.expect(1.U)
      complete(newId, transaction = 2)
      dut.io.outstanding.expect(0.U)
    }
  }
}
