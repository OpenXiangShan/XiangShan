// Copyright (c) 2026 Institute of Computing Technology, Chinese Academy of Sciences
// Licensed under Mulan PSL v2. See LICENSE for details.
package cache

import chisel3._
import chisel3.simulator.EphemeralSimulator._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import top.MinimalConfig
import utility.{Constantin, LogUtilsOptions, LogUtilsOptionsKey, PerfCounterOptions, PerfCounterOptionsKey, XSPerfLevel}
import xiangshan.{CtrlFlow, DebugOptionsKey, LSUOpType, XSCoreParamsKey, XSTileKey}
import xiangshan.backend.Bundles.{DecodeInUop, DecodeOutUop, DynInst, RenameOutUop, connectSamePort}
import xiangshan.backend.fu.FuType
import xiangshan.mem.{MemorySize, NewStoreQueue}

private class SQStorePCHarness(useStorePC: Boolean)(implicit p: Parameters) extends Module {
  val io = IO(new Bundle {
    val dispatch = Input(Bool())
    val sqIdx = Input(UInt(2.W))
    val pc = Input(UInt(32.W))
    val address = Input(Valid(UInt(32.W)))
    val split = Input(Bool())
    val last = Input(Bool())
    val out = Vec(2, Decoupled(new Bundle {
      val addr = UInt(32.W)
      val pc = UInt(32.W)
    }))
  })
  val sq = Module(new NewStoreQueue)
  sq.io := DontCare
  sq.io.redirect.valid := false.B
  sq.io.toUncacheBuffer.idResp.valid := false.B
  sq.io.toUncacheBuffer.resp.valid := false.B
  sq.io.fromVMergeBuffer.foreach(_.valid := false.B)
  sq.io.forward.foreach(_.s0Req.valid := false.B)
  sq.io.fromStoreUnit.unalignQueueReq.foreach(_.valid := false.B)
  sq.io.fromRob := 0.U.asTypeOf(sq.io.fromRob)
  sq.io.fromRob.pendingPtr.value := 1.U
  sq.io.enq.lqCanAccept := true.B
  sq.io.enq.req.foreach { port =>
    port.valid := false.B
    port.bits := 0.U.asTypeOf(port.bits)
  }
  val enq = sq.io.enq.req.head
  enq.valid := io.dispatch
  enq.bits.needAlloc := io.dispatch
  enq.bits.uop.sqIdx.value := io.sqIdx
  enq.bits.uop.robIdx.value := io.sqIdx
  enq.bits.uop.numLsElem := 1.U
  enq.bits.uop.fuType := FuType.stu.U
  // Exercise the actual bundle conversions that carry the fetch PC to the SQ dispatch port.
  val fetch = WireInit(0.U.asTypeOf(new CtrlFlow))
  fetch.pc := io.pc
  val decodeIn = Wire(new DecodeInUop)
  decodeIn.connectCtrlFlow(fetch)
  val decoded = WireInit(0.U.asTypeOf(new DecodeOutUop))
  decoded.connectDecodeInUop(decodeIn)
  val renamed = WireInit(0.U.asTypeOf(new RenameOutUop))
  connectSamePort(renamed, decoded)
  renamed.debug.foreach(debug => connectSamePort(debug, decoded.debug.get))
  val dispatched = Wire(new DynInst)
  dispatched.connectRenameOutUop(renamed)
  enq.bits.uop.pc.foreach(_ := dispatched.pc)
  enq.bits.debugUop.foreach(_.pc := dispatched.pc)

  sq.io.fromStoreUnit.storeAddrIn.foreach { port =>
    port.valid := false.B
    port.bits := 0.U.asTypeOf(port.bits)
  }
  val sta = sq.io.fromStoreUnit.storeAddrIn.head
  sta.valid := io.address.valid
  sta.bits.uop.sqIdx.value := io.sqIdx
  sta.bits.uop.fuOpType := LSUOpType.sd
  sta.bits.paddr := io.address.bits
  sta.bits.vaddr := io.address.bits
  sta.bits.size := MemorySize.D.U
  sta.bits.isUnalign := io.split
  sta.bits.cross16Byte := io.split
  sta.bits.isLastRequest := io.last
  sq.io.fromStoreUnit.storeAddrInRe.foreach { port =>
    port := 0.U.asTypeOf(port)
    port.memBackTypeMM := true.B
  }
  sq.io.fromStoreUnit.storeAddrInRe.head.isLastRequest := RegNext(io.last)
  sq.io.storeDataIn.foreach { port =>
    port.valid := false.B
    port.bits := 0.U.asTypeOf(port.bits)
  }
  sq.io.storeDataIn.head.valid := io.address.valid && io.last
  sq.io.storeDataIn.head.bits.sqIdx.value := io.sqIdx
  for ((write, out) <- sq.io.writeToSbuffer.req.zip(io.out)) {
    out.valid := write.valid
    write.ready := out.ready
    out.bits.addr := write.bits.addr
    out.bits.pc := (if (useStorePC) write.bits.storePc.get.bits else write.bits.debugStorePc.get)
    write.bits.storePc.foreach(pc => when(write.valid) { assert(pc.valid) })
  }
}

class SQStorePCTest extends AnyFlatSpec {
  it should "keep the Difftest PC paired with both halves of a split store through FIFO stalls" in {
    checkStorePC(useStorePC = false)
  }

  it should "keep the SDBP store PC paired through split stores and stalls with Difftest off" in {
    checkStorePC(useStorePC = true)
  }

  private def checkStorePC(useStorePC: Boolean): Unit = {
    val config = new MinimalConfig
    implicit val p: Parameters = config.alterPartial {
      case XSCoreParamsKey => config(XSTileKey).head.copy(EnableSbufferStorePC = useStorePC)
      case DebugOptionsKey => config(DebugOptionsKey).copy(EnableDifftest = !useStorePC)
      case LogUtilsOptionsKey => LogUtilsOptions(false, false, false)
      case PerfCounterOptionsKey => PerfCounterOptions(false, false, XSPerfLevel.VERBOSE, 0)
    }
    Constantin.init(false)
    simulate(new SQStorePCHarness(useStorePC)) { dut =>
      dut.io.out.foreach(_.ready.poke(false.B))
      dut.io.dispatch.poke(false.B)
      dut.io.address.valid.poke(false.B)
      dut.io.last.poke(false.B)
      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)

      val firstPC = 0x1102
      val nextPC = 0x2408
      dut.io.dispatch.poke(true.B)
      for ((pc, idx) <- Seq(firstPC, nextPC).zipWithIndex) {
        dut.io.sqIdx.poke(idx.U)
        dut.io.pc.poke(pc.U)
        dut.clock.step()
      }
      dut.io.dispatch.poke(false.B)
      def address(idx: Int, addr: Int, split: Boolean, last: Boolean): Unit = {
        dut.io.address.valid.poke(true.B)
        dut.io.address.bits.poke(addr.U)
        dut.io.sqIdx.poke(idx.U)
        dut.io.split.poke(split.B)
        dut.io.last.poke(last.B)
        dut.clock.step()
      }
      address(0, 0x800e, split = true, last = false)
      address(0, 0x8010, split = true, last = true)
      address(1, 0x8200, split = false, last = true)
      dut.io.address.valid.poke(false.B)
      dut.clock.step(8)

      def expectLane(lane: Int, addr: Int, pc: Int): Unit = {
        dut.io.out(lane).valid.expect(true.B)
        dut.io.out(lane).bits.addr.expect(addr.U)
        dut.io.out(lane).bits.pc.expect(pc.U)
      }
      expectLane(0, 0x8000, firstPC)
      expectLane(1, 0x8010, firstPC)
      dut.clock.step(3)
      expectLane(0, 0x8000, firstPC)
      expectLane(1, 0x8010, firstPC)
      dut.io.out(0).ready.poke(true.B)
      dut.clock.step()
      expectLane(0, 0x8010, firstPC)
      expectLane(1, 0x8200, nextPC)
      dut.clock.step()
      expectLane(0, 0x8200, nextPC)
    }
  }
}
