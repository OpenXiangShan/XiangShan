// Copyright (c) 2026 Institute of Computing Technology, Chinese Academy of Sciences
// Licensed under Mulan PSL v2. See LICENSE for details.
package cache

import chisel3._
import chisel3.util._
import chisel3.simulator.EphemeralSimulator._
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import top.SDBPConfig
import utility.{Constantin, LogUtilsOptions, LogUtilsOptionsKey, PerfCounterOptions, PerfCounterOptionsKey, XSPerfLevel}
import xiangshan.{DebugOptionsKey, XSCoreParamsKey, XSTileKey}
import xiangshan.cache.DCacheModule
import xiangshan.mem.Sbuffer

private class SbufferPcHarness(implicit p: Parameters) extends DCacheModule {
  val io = IO(new Bundle {
    val in = Vec(2, Flipped(Decoupled(new Bundle {
      val addr = UInt(32.W)
      val pc = UInt(VAddrBits.W)
      val pcValid = Bool()
      val active = Bool()
    })))
    val flush = Input(Bool())
    val replay = Input(Bool())
    val out = Decoupled(new Bundle {
      val addr = UInt(32.W)
      val pc = UInt(VAddrBits.W)
      val sum = Valid(UInt((VAddrBits + 1).W))
    })
  })

  val sb = Module(new Sbuffer)
  sb.io := DontCare
  sb.io.force_write := false.B
  sb.io.sqempty := true.B
  sb.io.mshr_store_empty := true.B
  sb.io.flush.valid := io.flush
  sb.io.csrCtrl.sbuffer_timeout := 4096.U
  sb.io.diffStore := 0.U.asTypeOf(sb.io.diffStore)
  sb.io.forward.foreach(_.s0Req.valid := false.B)
  for ((req, in) <- sb.io.in.req.zip(io.in)) {
    req.valid := in.valid
    in.ready := req.ready
    req.bits := 0.U.asTypeOf(req.bits)
    req.bits.addr := in.bits.addr
    req.bits.vaddr := in.bits.addr
    req.bits.vecValid := in.bits.active
    req.bits.mask := 1.U
    req.bits.debugStorePc.foreach(_ := in.bits.pc)
    req.bits.storePc.foreach { pc =>
      pc.valid := in.bits.pcValid
      pc.bits := in.bits.pc
    }
  }

  val write = sb.io.dcache.req
  io.out.valid := write.valid
  write.ready := io.out.ready
  io.out.bits.addr := write.bits.addr
  io.out.bits.pc := sb.io.debugWritebackPc.getOrElse(0.U)
  io.out.bits.sum := 0.U.asTypeOf(io.out.bits.sum)
  write.bits.storePc.foreach(pc => io.out.bits.sum := pc)
  val response = sb.io.dcache.main_pipe_hit_resp
  response.valid := RegNext(write.fire && !io.replay, false.B)
  response.bits := 0.U.asTypeOf(response.bits)
  response.bits.id := RegEnable(write.bits.id, write.fire)
  val replay = sb.io.dcache.replay_resp
  replay.valid := RegNext(write.fire && io.replay, false.B)
  replay.bits := 0.U.asTypeOf(replay.bits)
  replay.bits.id := response.bits.id
  replay.bits.replay := true.B
}

class SbufferDifftestPCTest extends AnyFlatSpec {
  behavior of "SBuffer Difftest store PC"

  private def parameters(enableDifftest: Boolean, enableStorePc: Boolean): Parameters = {
    val config = new SDBPConfig
    config.alterPartial {
      case XSCoreParamsKey => config(XSTileKey).head.copy(EnableSbufferStorePC = enableStorePc)
      case DebugOptionsKey => config(DebugOptionsKey).copy(EnableDifftest = enableDifftest)
      case LogUtilsOptionsKey => LogUtilsOptions(false, false, false)
      case PerfCounterOptionsKey => PerfCounterOptions(false, false, XSPerfLevel.VERBOSE, 0)
    }
  }

  it should "retain the debug PC when store PC prediction is disabled" in {
    implicit val p: Parameters = parameters(enableDifftest = true, enableStorePc = false)
    // Standalone RTL simulation uses the default watermark constants.
    Constantin.init(false)
    simulate(new SbufferPcHarness) { dut =>
      def store(port: Int, addr: Int, pc: Int, active: Boolean = true): Unit = {
        val in = dut.io.in(port)
        in.valid.poke(true.B)
        in.bits.addr.poke(addr.U)
        in.bits.pc.poke(pc.U)
        in.bits.active.poke(active.B)
        in.ready.expect(true.B)
      }
      def idle(): Unit = dut.io.in.foreach(_.valid.poke(false.B))
      def expectWrite(addr: Int, pc: Int): Unit = {
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.addr.expect(addr.U)
        dut.io.out.bits.pc.expect(pc.U)
      }

      idle()
      dut.io.out.ready.poke(false.B)
      dut.io.replay.poke(false.B)
      dut.io.flush.poke(false.B)
      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)

      val a = 0x8000
      val b = 0x8040
      store(0, a, 0x1000)
      store(1, a + 16, 0x1004)
      dut.clock.step()
      store(0, b, 0)
      store(1, a, 0xdead, active = false)
      dut.io.flush.poke(true.B)
      dut.clock.step()
      idle()
      dut.io.flush.poke(false.B)
      val expected = scala.collection.mutable.Map(a -> 0x1004, b -> 0)
      while (expected.nonEmpty) {
        var waited = 0
        while (!dut.io.out.valid.peek().litToBoolean && waited < 16) {
          dut.clock.step()
          waited += 1
        }
        dut.io.out.valid.expect(true.B)
        val addr = dut.io.out.bits.addr.peek().litValue.toInt
        val pc = expected.remove(addr).getOrElse(fail(f"Unexpected writeback address 0x$addr%x"))
        expectWrite(addr, pc)
        dut.clock.step(2)
        expectWrite(addr, pc)
        dut.io.out.ready.poke(true.B)
        dut.clock.step()
        dut.io.out.ready.poke(false.B)
      }
      dut.clock.step(4)

      // Flush picks the only active entry in the exact cycle of its last merge.
      store(0, a, 0x2000)
      dut.clock.step()
      idle()
      dut.io.flush.poke(true.B)
      dut.clock.step()
      dut.io.flush.poke(false.B)
      store(0, a, 0x2004)
      dut.clock.step()
      idle()
      dut.io.out.valid.expect(false.B) // SBuffer waits for the merged data to land.
      dut.clock.step()
      expectWrite(a, 0x2004)

      // Another store to the same inflight line gets a separate entry.
      store(0, a, 0x2008)
      dut.clock.step()
      idle()
      expectWrite(a, 0x2004)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.ready.poke(false.B)
      dut.clock.step(5)
      expectWrite(a, 0x2008)
    }
  }

  it should "send the first plus last store PC on every writeback and retry without Difftest" in {
    implicit val p: Parameters = parameters(enableDifftest = false, enableStorePc = true)
    Constantin.init(false)
    simulate(new SbufferPcHarness) { dut =>
      val a = 0x8000
      val b = 0x8040
      def idle(): Unit = dut.io.in.foreach(_.valid.poke(false.B))
      def store(lane: Int, addr: Int, pc: BigInt, known: Boolean = true): Unit = {
        val req = dut.io.in(lane)
        req.valid.poke(true.B)
        req.bits.addr.poke(addr.U)
        req.bits.pc.poke(pc.U)
        req.bits.pcValid.poke(known.B)
        req.bits.active.poke(true.B)
        req.ready.expect(true.B)
      }
      def drain(): Unit = {
        idle()
        dut.io.flush.poke(true.B)
        dut.clock.step()
        dut.io.flush.poke(false.B)
      }
      def awaitWrite(): Unit = {
        var waited = 0
        while (!dut.io.out.valid.peek().litToBoolean && waited < 64) {
          dut.clock.step()
          waited += 1
        }
        dut.io.out.valid.expect(true.B)
      }
      def expectSum(addr: Int, value: BigInt): Unit = {
        awaitWrite()
        dut.io.out.bits.addr.expect(addr.U)
        dut.io.out.bits.sum.valid.expect(true.B)
        dut.io.out.bits.sum.bits.expect(value.U)
      }
      def accept(retry: Boolean = false): Unit = {
        dut.io.replay.poke(retry.B)
        dut.io.out.ready.poke(true.B)
        dut.clock.step()
        dut.io.replay.poke(false.B)
        dut.io.out.ready.poke(false.B)
      }
      idle()
      dut.io.flush.poke(false.B)
      dut.io.replay.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)

      // The two positive PCs sum above the positive range of one PC.
      val modulus = BigInt(1) << dut.io.in(0).bits.pc.getWidth
      val highPositive = modulus / 2 - 2
      store(0, a, highPositive)
      store(1, a + 16, 0x100)
      dut.clock.step()
      drain()
      store(0, a, 0x200)
      store(1, a + 32, 0x300)
      dut.clock.step() // last merge races selection for eviction
      idle()
      expectSum(a, highPositive + 0x300)
      store(0, a, modulus / 2) // most negative PC, in a new entry for the same line
      dut.clock.step()
      idle()
      expectSum(a, highPositive + 0x300)
      accept(retry = true)
      expectSum(a, highPositive + 0x300)
      accept()
      expectSum(a, modulus) // -modulus in the widened sum; a single store contributes twice
      accept()
      dut.clock.step(4)

      // Missing endpoint metadata is distinct from a valid PC sum of zero.
      val c = 0x8080
      store(0, a, 0x1234, known = false)
      store(1, b, 0)
      dut.clock.step()
      store(0, a + 16, 0x5678)
      store(1, c, 0x1234)
      dut.clock.step()
      store(0, b + 16, 0x456, known = false)
      store(1, c + 16, 0x456, known = false)
      dut.clock.step()
      store(0, b + 32, 0)
      dut.io.in(1).valid.poke(false.B)
      dut.clock.step()
      drain()
      val pending = scala.collection.mutable.Set(a, b, c)
      while (pending.nonEmpty) {
        awaitWrite()
        val addr = dut.io.out.bits.addr.peek().litValue.toInt
        assert(pending.remove(addr))
        dut.io.out.bits.sum.valid.expect((addr == b).B)
        if (addr == b) dut.io.out.bits.sum.bits.expect(0.U)
        accept()
      }
    }
  }
}
