package icp

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import top.IcpDefaultConfig
import utility.{PerfCounterOptions, PerfCounterOptionsKey, XSPerfLevel}
import xiangshan.{DebugOptionsKey, XSCoreParamsKey, XSTileKey}
import xiangshan.cache.mmu.TlbCmd
import xiangshan.mem.prefetch.icp._

class IcpPrefetchIssueTest extends AnyFlatSpec with ChiselSim {
  behavior of "IcpPrefetchIssue"

  it should "align PMP results, drain cancelled translations and bound translation retries" in {
    val base = new IcpDefaultConfig
    implicit val config = base.alterPartial {
      case XSCoreParamsKey => base(XSTileKey).head
      case DebugOptionsKey => base(DebugOptionsKey).copy(EnablePerfDebug = false)
      case PerfCounterOptionsKey => PerfCounterOptions(false, false, XSPerfLevel.VERBOSE, 0)
    }
    simulate(new IcpPrefetchIssue) { dut =>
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
      dut.io.control.transaction.poke(2.U)
      dut.io.prediction.valid.poke(false.B)
      dut.io.tlb.req.ready.poke(false.B)
      dut.io.tlb.resp.valid.poke(false.B)
      dut.io.request.ready.poke(false.B)
      dut.clock.step()

      def predict(address: BigInt, pc: Int = 0x1000, demand: Boolean = false,
                  transaction: Int = 2): Unit = {
        zero(dut.io.prediction.bits)
        dut.io.prediction.bits.address.poke(address.U)
        dut.io.prediction.bits.pc.poke(pc.U)
        dut.io.prediction.bits.lgSize.poke(3.U)
        dut.io.prediction.bits.destination.poke(1.U)
        dut.io.prediction.bits.origin.context.poke(1.U)
        dut.io.prediction.bits.origin.transaction.poke(transaction.U)
        dut.io.prediction.bits.origin.demand.poke(demand.B)
        dut.io.prediction.valid.poke(true.B)
        dut.io.prediction.ready.expect(true.B)
        dut.clock.step()
        dut.io.prediction.valid.poke(false.B)
      }
      def waitForTranslation(address: BigInt): Unit = {
        var cycles = 0
        while (!dut.io.tlb.req.valid.peek().litToBoolean && cycles < 30) {
          dut.clock.step()
          cycles += 1
        }
        dut.io.tlb.req.valid.expect(true.B)
        dut.io.tlb.req.bits.vaddr.expect((address & ~BigInt(63)).U)
        dut.io.tlb.req.bits.fullva.expect((address & ~BigInt(63)).U)
        dut.io.tlb.req.bits.checkfullva.expect(true.B)
        dut.io.tlb.req.bits.cmd.expect(TlbCmd.read)
        dut.io.tlb.req.bits.size.expect(6.U)
        dut.io.tlb.req.bits.isPrefetch.expect(true.B)
      }
      def acceptTranslation(): Unit = {
        dut.io.tlb.req.ready.poke(true.B)
        dut.clock.step()
        dut.io.tlb.req.ready.poke(false.B)
      }
      def respond(miss: Boolean = false, denied: Boolean = false, fault: Boolean = false): Unit = {
        zero(dut.io.tlb.resp.bits)
        dut.io.tlb.resp.bits.paddr.foreach(_.poke(BigInt("80010000", 16).U))
        dut.io.tlb.resp.bits.miss.poke(miss.B)
        dut.io.tlb.resp.bits.excp.head.pf.ld.poke(fault.B)
        dut.io.tlb.resp.valid.poke(true.B)
        dut.io.tlb.resp.ready.expect(true.B)
        dut.clock.step()
        dut.io.tlb.resp.valid.poke(false.B)
        dut.io.pmp.ld.poke(denied.B)
        dut.clock.step()
        dut.io.pmp.ld.poke(false.B)
        if (!miss && !denied && !fault) { dut.clock.step() }
      }
      def expectIdle(): Unit = {
        for (_ <- 0 until 8) {
          dut.io.tlb.req.valid.expect(false.B)
          dut.io.request.valid.expect(false.B)
          dut.clock.step()
        }
        dut.io.busy.expect(false.B)
      }

      predict(0x4024)
      waitForTranslation(0x4024)
      predict(0x400c, pc = 0x2000, demand = true)
      dut.io.tlb.req.bits.debug.pc.expect(0x1000.U)
      acceptTranslation()
      respond()
      dut.io.request.valid.expect(true.B)
      dut.io.request.bits.address.expect(BigInt("80010000", 16).U)
      dut.io.request.bits.origin.virtualAddress.expect(0x4000.U)
      dut.io.request.bits.origin.pc.expect(0x1000.U)
      dut.io.request.bits.origin.icp.expect(true.B)
      dut.clock.step(3)
      dut.io.request.valid.expect(true.B)
      dut.io.request.bits.origin.pc.expect(0x1000.U)
      dut.io.request.ready.poke(true.B)
      dut.clock.step()
      dut.io.request.ready.poke(false.B)
      expectIdle()

      predict(0x5000)
      waitForTranslation(0x5000)
      acceptTranslation()
      respond(denied = true)
      expectIdle()
      predict(0x6000)
      waitForTranslation(0x6000)
      acceptTranslation()
      respond(fault = true)
      expectIdle()

      predict(0x7000)
      waitForTranslation(0x7000)
      dut.io.control.flush.poke(true.B)
      dut.clock.step()
      dut.io.control.flush.poke(false.B)
      dut.io.control.transaction.poke(3.U)
      dut.io.tlb.req.valid.expect(true.B)
      dut.io.tlb.req.bits.fullva.expect(0x7000.U)
      acceptTranslation()
      respond()
      expectIdle()

      predict(0x8000, transaction = 3)
      for (_ <- 0 to 64) {
        waitForTranslation(0x8000)
        acceptTranslation()
        respond(miss = true)
      }
      expectIdle()
    }
  }
}
