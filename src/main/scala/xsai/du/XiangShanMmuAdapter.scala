/***************************************************************************************
* Copyright (c) 2024-2026 Beijing Institute of Open Source Chip (BOSC)
* Copyright (c) 2020-2026 Institute of Computing Technology, Chinese Academy of Sciences
*
* XiangShan is licensed under Mulan PSL v2.
* You can use this software according to the terms and conditions of the Mulan PSL v2.
* You may obtain a copy of Mulan PSL v2 at:
*          http://license.coscl.org.cn/MulanPSL2
*
* THIS SOFTWARE IS PROVIDED ON AN "AS IS" BASIS, WITHOUT WARRANTIES OF ANY KIND,
* EITHER EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO NON-INFRINGEMENT,
* MERCHANTABILITY OR FIT FOR A PARTICULAR PURPOSE.
*
* See the Mulan PSL v2 for more details.
***************************************************************************************/

package xsai.du

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import xiangshan.TlbCsrBundle
import xiangshan.backend.fu.util.HasCSRConst
import xiangshan.cache.mmu._

import xsai.mmu.MmuIO

class XiangShanFaultMeta(implicit p: Parameters) extends xiangshan.XSBundle {
  val vaddr = UInt(XLEN.W)
  val gpaddr = UInt(XLEN.W)
  val isForVSnonLeafPTE = Bool()
}

/** One private PTW port, with no persistent translation state. */
class XiangShanMmuAdapter(implicit p: Parameters) extends TlbModule with HasCSRConst {
  val io = IO(new Bundle {
    val csr = Input(new TlbCsrBundle)
    val sfence = Input(Bool())
    val host = Flipped(new MmuIO(PAddrBits, (new XiangShanFaultMeta).getWidth))
    val ptw = new TlbPtwIO
  })
  val host = io.host
  val initialized = RegNext(true.B, false.B)
  val changed = initialized && io.csr.asUInt =/= RegNext(io.csr.asUInt)
  host.flush := io.sfence || changed
  val idle :: start :: waiting :: reply :: Nil = Enum(4)
  val state = RegInit(idle)
  host.req.ready := state === idle && !host.flush
  val request = RegEnable(host.req.bits, host.req.fire)
  val csr = RegEnable(io.csr, host.req.fire)
  val active = state === start || state === waiting
  when(host.req.fire) { state := start }

  val virt = csr.priv.virt
  val stage = getS2xlate(virt, csr.vsatp.mode, csr.hgatp.mode)
  val paging = csr.priv.dmode < ModeM && Mux(virt,
    csr.vsatp.mode =/= 0.U || csr.hgatp.mode =/= 0.U, csr.satp.mode =/= 0.U)
  val cmd = Mux(request.store, TlbCmd.write, TlbCmd.read)
  val prepare = Module(new TlbRequestPrepare(ldtlbParams))
  prepare.io.csr := csr
  prepare.io.req.valid := active
  prepare.io.req.bits := 0.U.asTypeOf(new TlbReq)
  prepare.io.req.bits.fullva := request.vaddr
  prepare.io.req.bits.vaddr := request.vaddr
  prepare.io.req.bits.checkfullva := true.B
  prepare.io.req.bits.cmd := cmd
  val va = prepare.io.resp.effectiveVa
  val vpn = va(VAddrBits - 1, 12)
  val preFault = prepare.io.resp.preFault

  val walk = io.ptw.req(0)
  val needsWalk = paging && !preFault.asUInt.orR
  walk.valid := state === start && needsWalk && !host.flush
  walk.bits := 0.U.asTypeOf(walk.bits)
  walk.bits.vpn := vpn
  walk.bits.s2xlate := stage
  when(walk.fire) { state := waiting }
  io.ptw.resp.ready := true.B
  val entry = io.ptw.resp.bits
  val hit = state === waiting && io.ptw.resp.fire && entry.s2xlate === stage &&
    entry.getVpn(vpn) === vpn
  val result = Wire(new Bundle {
    val paddr = UInt(PAddrBits.W)
    val meta = new XiangShanFaultMeta
    val fault = new TlbPreFault
  })
  result := 0.U.asTypeOf(result)
  val onlyG = stage === onlyStage2
  val usesG = onlyG || stage === allStage
  val gvpn = Mux(onlyG, vpn, entry.s1.genGVPN(vpn))
  val ppn = Mux(usesG, entry.s2.genPPNS2(gvpn), entry.s1.genPPN(vpn))

  val check = Module(new TlbAccessCheck)
  val in = check.io.in
  in := 0.U.asTypeOf(in)
  in.info.cmd := cmd
  in.info.mode := csr.priv.dmode
  in.info.s2xlate := stage
  in.info.translateEnable := paging
  in.info.sum := Mux(virt, csr.priv.vsum, csr.priv.sum)
  in.info.s1Mxr := csr.priv.mxr || (virt && csr.priv.vmxr)
  in.info.s2Mxr := csr.priv.mxr
  in.perm.apply(entry.s1)
  in.gPerm.applyS2(entry.s2)
  val exc = check.io.out.excp

  result.paddr := Mux(paging, Cat(ppn, va(11, 0)), va)
  result.meta.vaddr := Mux(preFault.asUInt.orR, request.vaddr, va)
  // Match the core TLB: a guest fault during a VS walk reports the PTE address.
  val pteLevel = Mux(entry.s1.isFakePte(), Mux(csr.vsatp.mode === Sv39, 2.U, 3.U),
    entry.s1.entry.level.get - 1.U)
  val offset = Mux(entry.s1.isLeaf(), va(11, 0), Cat(getVpnn(vpn, pteLevel), 0.U(3.W)))
  when(paging && usesG) {
    result.meta.gpaddr := Mux(onlyG || preFault.asUInt.orR, request.vaddr, Cat(gvpn, offset).pad(XLEN))
    result.meta.isForVSnonLeafPTE := !onlyG && hit && !preFault.asUInt.orR && check.io.out.isForVSnonLeafPTE
  }
  result.fault := preFault
  when(paging && hit && !preFault.asUInt.orR) {
    result.fault.af := exc.af.ld || exc.af.st
    result.fault.pf := exc.pf.ld || exc.pf.st
    result.fault.gpf := exc.gpf.ld || exc.gpf.st
  }


  // The aligned native flush cancels the private PTW/repeater. A CSR-only
  // change has no such guarantee, so keep draining the accepted walk.
  val discard = RegInit(false.B)
  when(active && changed) { discard := true.B }
  val finish = (state === start && (!needsWalk || host.flush)) || hit || (active && io.sfence)
  val data = Reg(chiselTypeOf(host.resp.bits))
  when(finish) {
    state := reply
    discard := false.B
    data.paddr := result.paddr
    data.fault := result.fault
    data.faultMeta.get := result.meta.asUInt
    data.cancelled := host.flush || discard
    data.allowExtTlbRefill := hit && !host.flush && !discard && !result.fault.asUInt.orR &&
      !virt && !csr.priv.debug && csr.satp.mode === Sv39 && !csr.pmm.asUInt.orR &&
      !csr.mbmc.asUInt.orR && !csr.mmpt.mode.orR && va === request.vaddr
  }
  host.resp.valid := state === reply
  host.resp.bits := data
  when(host.resp.fire) { state := idle }
}
