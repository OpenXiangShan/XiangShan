/***************************************************************************************
* Copyright (c) 2020-2021 Institute of Computing Technology, Chinese Academy of Sciences
* Copyright (c) 2020-2021 Peng Cheng Laboratory
*
* XiangShan is licensed under Mulan PSL v2.
* You can use this software according to the terms and conditions of the Mulan PSL v2.
* You may obtain a copy of Mulan PSL v2 at:
*          http://license.coscl.org.cn/MulanPSL2

* THIS SOFTWARE IS PROVIDED ON AN "AS IS" BASIS, WITHOUT WARRANTIES OF ANY KIND,
* EITHER EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO NON-INFRINGEMENT,
* MERCHANTABILITY OR FIT FOR A PARTICULAR PURPOSE.
*
* See the Mulan PSL v2 for more details.
*
*
* Acknowledgement
*
* This implementation is inspired by several key papers:
* [1] Binh Pham, Viswanathan Vaidyanathan, Aamer Jaleel, and Abhishek Bhattacharjee. "[Colt: Coalesced large-reach
* tlbs.](https://doi.org/10.1109/MICRO.2012.32)" 45th Annual IEEE/ACM International Symposium on Microarchitecture
* (MICRO). 2012.
***************************************************************************************/

package xiangshan.cache.mmu

import org.chipsalliance.cde.config.Parameters
import chisel3._
import chisel3.util._
import difftest._
import xiangshan._
import utils._
import utility._
import xiangshan.backend.rob.RobPtr
import xiangshan.backend.fu.util.HasCSRConst
import xiangshan.tracertl.TraceFakeMMU
import freechips.rocketchip.rocket.PMPConfig

/** TLB module
  * Accepts a virtual address request and returns its translated physical address in the next cycle;
  * PMP/PMA checks follow address translation
  * @param Width: The number of requestors
  * @param q: TLB parameters, like entry number, each TLB has its own parameters
  * @param p: XiangShan parameters, like XLEN
  */
class TLB(Width: Int, nRespDups: Int = 1, q: TLBParameters,
  hasCboAccess: Boolean = false)(implicit p: Parameters) extends TlbModule
  with HasCSRConst
  with HasPerfEvents
{
  val io = IO(new TlbIO(Width, nRespDups, q, hasCboAccess))

  // H_EXT_CTRL(hasHext): [TLB] 关闭 H 时在请求入口屏蔽 hyperinst/hlvx，预检查、req_out 锁存、PMP、PTW replay 和 difftest 共用该请求视图。
  // H_EXT_CTRL(hasHext): 结合 CSR 提供的 V=0、VSATP/HGATP=0，使 stage 恒为 noS2xlate；保留普通 SATP 翻译和现有总线位宽。
  val req = io.requestor.map(_.req)
  val resp = io.requestor.map(_.resp)
  val ptw = io.ptw
  val pmp = io.pmp

  /** Sfence.vma & Svinval
    * Sfence.vma will 1. flush old entries 2. flush inflight 3. flush pipe
    * Svinval will 1. flush old entries 2. flush inflight
    * So, Svinval will not flush pipe, which means
    * it should not drop reqs from pipe and should return right resp
    */
  val sfence = DelayN(io.sfence, q.fenceDelay)
  val csr = DelayN(io.csr, q.fenceDelay)

  val flush_mmu = csr.isMmuFlush(sfence)
  val flush_pipe = io.flushPipe
  val redirect = io.redirect
  val req_in = req
  val preCheck = (0 until Width).map { i =>
    val prepare = Module(new TlbRequestPrepare(q, hasCboAccess))
    prepare.io.req.bits := req_in(i).bits
    prepare.io.req.valid := req_in(i).valid
    prepare.io.csr := csr
    prepare.io.resp
  }
  val req_out = Reg(Vec(Width, new TlbReq(hasCboAccess)))
  for (i <- 0 until Width) {
    when (req(i).fire) {
      req_out(i) := req(i).bits
      req_out(i).fullva := preCheck(i).effectiveVa
    }
  }
  val req_out_v = (0 until Width).map(i => ValidHold(req_in(i).fire && !req_in(i).bits.kill, resp(i).fire, flush_pipe(i)))

  // CSR and flush from the backend are delayed together
  val ifetch = if (q.fetchi) true.B else false.B
  val mode_tmp = if (q.useDmode) csr.priv.dmode else csr.priv.imode
  val virt_in = csr.priv.virt
  val virt_out = req.map(a => RegEnable(csr.priv.virt, a.fire))
  val need_gpa = RegInit(false.B)
  val need_gpa_wire = WireInit(false.B)
  private val NeedGpaRespCountLimit = 512
  val need_gpa_count = RegInit(0.U(log2Ceil(NeedGpaRespCountLimit).W))
  val need_gpa_ptw_resp = need_gpa && ptw.resp.fire && ptw.resp.bits.getGpa
  val need_gpa_count_full = need_gpa_count.andR
  val maybe_need_gpa_not_allow_refill = WireInit(false.B)
  val need_clear_need_gpa = RegInit(false.B)
  val need_clear_need_gpa_vec = WireInit(VecInit.fill(Width)(false.B))
  val need_gpa_state_clear_vec = WireInit(VecInit.fill(Width)(false.B))
  val need_gpa_state_clear = need_gpa_state_clear_vec.asUInt.orR
  need_clear_need_gpa := need_clear_need_gpa_vec.asUInt.orR

  val need_gpa_robidx = Reg(new RobPtr)
  val need_gpa_robidx_valid = RegInit(false.B)
  val need_gpa_vpn = Reg(UInt(vpnLen.W))
  val need_gpa_s2xlate = RegInit(0.U(2.W))
  val resp_gpa_gvpn = Reg(UInt(ptePPNLen.W))
  val resp_gpa_refill = RegInit(false.B)
  val resp_s1_level = RegInit(0.U(log2Up(Level + 1).W))
  val resp_s1_isLeaf = RegInit(false.B)
  val resp_s1_isFakePte = RegInit(false.B)
  val hasGpf = Wire(Vec(Width, Bool()))
  val need_replay = WireInit(VecInit.fill(Width) {false.B})

  when (need_gpa_wire || need_gpa_state_clear || need_gpa_count_full) {
    need_gpa_count := 0.U
  } .elsewhen (need_gpa_ptw_resp) {
    need_gpa_count := need_gpa_count + 1.U
  }

  val Sv39Enable = csr.satp.mode === Sv39
  val Sv48Enable = csr.satp.mode === Sv48
  val Sv39vsEnable = csr.vsatp.mode === Sv39
  val Sv48vsEnable = csr.vsatp.mode === Sv48
  val Sv39x4Enable = csr.hgatp.mode === Sv39
  val Sv48x4Enable = csr.hgatp.mode === Sv48

  val BareMode = Option.when(HasMptCheck)(
    csr.hgatp.mode === 0.U && csr.vsatp.mode === 0.U && csr.satp.mode === 0.U)
  val useReqS1Paddr = (0 until Width).map(i => RegNext(req(i).bits.no_translate))
  val mptEn = Option.when(HasMptCheck)(csr.mmpt.mode =/= 0.U)
  val vmEnable = Seq.fill(Width)(Wire(Bool()))
  val accessInfo = (0 until Width).map { i =>
    val info = Wire(new TlbAccessCheckInfo)
    info.cmd := req_out(i).cmd
    info.hlvx := req_out(i).hlvx
    info.isHyper := req_out_v(i) && req_out(i).hyperinst
    info.mode := Mux(info.isHyper, csr.priv.spvp, mode_tmp)
    val isVirt = virt_out(i) || info.isHyper
    info.sum := Mux(isVirt, csr.priv.vsum, csr.priv.sum)
    info.s1Mxr := Mux(isVirt, csr.priv.vmxr || csr.priv.mxr, csr.priv.mxr)
    info.s2Mxr := csr.priv.mxr
    info.ifetch := ifetch
    info.s2xlate := getS2xlate(isVirt, csr.vsatp.mode, csr.hgatp.mode)
    if (HasShadowStack) {
      info.shadowStackUser.get := req_out(i).shadowStackUser.get
      info.isCbo.get := req_out(i).isCbo.getOrElse(false.B)
      val vsSse = csr.SSEVec.menvcfgSSE && csr.SSEVec.henvcfgSSE
      info.sseEn.get := MuxLookup(info.s2xlate, false.B)(Seq(
        noS2xlate -> csr.SSEVec.menvcfgSSE,
        onlyStage1 -> vsSse,
        allStage -> vsSse
      ))
    }
    vmEnable(i) := !isVirt && (
      if (EnableTlbDebug) (Sv39Enable || Sv48Enable)
      else (Sv39Enable || Sv48Enable) && (info.mode < ModeM))
    val s2xlateEnable = isVirt &&
      (Sv39vsEnable || Sv48vsEnable || Sv39x4Enable || Sv48x4Enable) && (info.mode < ModeM)
    info.translateEnable := (vmEnable(i) || s2xlateEnable) && !useReqS1Paddr(i)
    if (HasMptCheck) {
      info.mptCheckOnly.get := BareMode.get && RegEnable(!req(i).bits.no_translate, req(i).valid) &&
        mptEn.get && (info.mode < ModeM)
      io.ptw.req(i).bits.mptOnly.get := info.mptCheckOnly.get
    }
    info
  }
  val pmpMode = (0 until Width).map(i => Mux(req_out(i).fromHwPrefetch, mode_tmp, accessInfo(i).mode))
  val isRobMatch = (0 until Width).map(i => req_out(i).debug.robIdx === io.robPendingPtr)
  val canGetGpa = (0 until Width).map(i => isRobMatch(i) || TlbCmd.isExec(req_out(i).cmd) || req_out(i).frm_mabuf)

  for (i <- 0 until Width) {
    resp(i).bits.fullva := RegEnable(preCheck(i).effectiveVa, req(i).valid)
  }

  val refill = ptw.resp.fire &&
    (!(ptw.resp.bits.getGpa) && !need_gpa && !maybe_need_gpa_not_allow_refill ||
      (if (HasMptCheck) BareMode.get else false.B)) &&
    !flush_mmu
  // mpt only mode also returns and save to l1tlb
  // prevent ptw refill when: 1) it's a getGpa request; 2) l1tlb is in need_gpa state; 3) mmu is being flushed.

  val entries = Module(new TlbStorageWrapper(Width, q, nRespDups))
  entries.io.base_connect(sfence, csr, csr.satp)
  if (q.outReplace) { io.replace <> entries.io.replace }
  val pfClear = if (q.fetchi) Cat(flush_pipe).orR else Mux(need_gpa, need_gpa_robidx.needFlush(redirect), redirect.valid && !need_gpa_wire)
  entries.io.pfClear := pfClear
  entries.io.w_apply(refill, ptw.resp.bits)
  for (i <- 0 until Width) {
    entries.io.r.req(i).valid := io.requestor(i).req.valid
    entries.io.r.req(i).bits := preCheck(i).query
    // TODO: RegNext enable:req.valid
    resp(i).bits.debug.isFirstIssue := RegEnable(req(i).bits.debug.isFirstIssue, req(i).valid)
    resp(i).bits.debug.robIdx := RegEnable(req(i).bits.debug.robIdx, req(i).valid)
  }

  // read TLB, get hit/miss, paddr, perm bits
  val readResult = (0 until Width).map(TLBRead(_))
  val hitVec = readResult.map(_.hit)
  val missVec = readResult.map(_.miss)
  val pmp_addr = resp.map(_.bits.paddr(0))
  val perm = readResult.map(_.perm)
  val g_perm = readResult.map(_.gPerm)
  val pbmt = readResult.map(_.pbmt)
  val g_pbmt = readResult.map(_.gPbmt)
  val mptPerm = Option.when(HasMptCheck)(readResult.map(_.mptPerm.get))
  // check pmp use paddr (for timing optization, use pmp_addr here)
  // check permisson
  (0 until Width).foreach{i =>
    val noTranslateReg = RegNext(req(i).bits.no_translate)
    val addr = Mux(noTranslateReg, req(i).bits.pmp_addr, pmp_addr(i))
    io.pmpMode(i) := pmpMode(i)
    val pmpCmd = Mux(req_out(i).hlvx, TlbCmd.read_exec, req_out(i).cmd)
    pmp_check(addr, req_out(i).size, pmpCmd, noTranslateReg, i,
      accessInfo(i).shadowStackUser.getOrElse(false.B))
    for (d <- 0 until nRespDups) {
      val mptTemp = Option.when(HasMptCheck)(mptPerm.get(i)(d))
      access_check(perm(i)(d), i, d, g_perm(i)(d), pbmt(i)(d), g_pbmt(i)(d), preCheck(i).preFault, mptPerm = mptTemp)
    }
    hasGpf(i) := hitVec(i) && (resp(i).bits.excp(0).gpf.ld || resp(i).bits.excp(0).gpf.st || resp(i).bits.excp(0).gpf.instr)
  }

  (0 until Width).foreach(handle_nonblock)
  io.ptw.resp.ready := true.B

  // TraceRTL translates with the trace's address map and never raises translation faults.
  if (env.TraceRTLMode) {
    (0 until Width).foreach { idx =>
      val fakeMMU = Module(new TraceFakeMMU)
      fakeMMU.io.valid := req(idx).valid
      fakeMMU.io.vaddr := req(idx).bits.vaddr

      val fakePaddr = fakeMMU.io.paddr

      // Only replace translated addresses. Bare (e.g. M-mode) accesses keep the
      // native vaddr-as-paddr so the trace's vpn-keyed map cannot alias them
      // (and their PMA check) onto a user page with the same vpn.
      when (accessInfo(idx).translateEnable) {
        resp(idx).bits.paddr.foreach(_ := fakePaddr(PAddrBits - 1, 0))
        resp(idx).bits.gpaddr.foreach(_ := fakePaddr)
      }

      resp(idx).bits.excp.foreach { excp =>
        excp.pf := 0.U.asTypeOf(excp.pf)
        excp.af := 0.U.asTypeOf(excp.af)
        excp.gpf := 0.U.asTypeOf(excp.gpf)
        excp.vaNeedExt := false.B
        excp.isHyper := false.B
      }
    }
  }

  /************************  main body above | method/log/perf below ****************************/
  def TLBRead(i: Int) = {
    val storage = entries.io.r.resp(i).bits
    val bypass = ptw_resp_bypass(preCheck(i).query)
    val enable = accessInfo(i).translateEnable
    val mptOnlyEnable = Option.when(HasMptCheck) (accessInfo(i).mptCheckOnly.get)
    // when in check only mode, assign miss to true to start query mpt in l2tlb
    val isOnlys2xlate = accessInfo(i).s2xlate === onlyStage2
    val need_gpa_req_match = need_gpa_vpn === get_pn(req_out(i).vaddr) && need_gpa_s2xlate === accessInfo(i).s2xlate
    val isitlb = TlbCmd.isExec(req_out(i).cmd)
    val fromHwPrefetch = req_out(i).fromHwPrefetch
    val currentRedirect = req_out(i).debug.robIdx.needFlush(redirect)
    val lastCycleRedirect = req_out(i).debug.robIdx.needFlush(RegNext(redirect))

    when (
      (!isitlb && need_gpa_robidx_valid && need_gpa_robidx.needFlush(redirect)) ||
      (isitlb && flush_pipe(i)) || need_clear_need_gpa || need_gpa_count_full || entries.io.multiHit
    ) {
      need_gpa := false.B
      need_gpa_state_clear_vec(i) := true.B
      resp_gpa_refill := false.B
      need_gpa_vpn := 0.U
      need_gpa_robidx_valid := false.B
    }.elsewhen (
      req_out_v(i) && !bypass.hit && !(resp_gpa_refill && need_gpa_req_match) &&
        !isOnlys2xlate && hasGpf(i) && need_gpa === false.B &&
        !io.requestor(i).req_kill && !fromHwPrefetch && !currentRedirect && !lastCycleRedirect
    ) {
      when(canGetGpa(i)) {
        maybe_need_gpa_not_allow_refill := true.B
        need_gpa_wire := true.B
        need_gpa := true.B
        need_gpa_vpn := get_pn(req_out(i).vaddr)
        need_gpa_s2xlate := accessInfo(i).s2xlate
        resp_gpa_refill := false.B
        need_gpa_robidx := req_out(i).debug.robIdx
        need_gpa_robidx_valid := true.B
        when (bypass.hitFast) {
          need_clear_need_gpa_vec(i) := true.B
        }
      } .otherwise {
        need_replay(i) := true.B
      }

    }.elsewhen (ptw.resp.fire && need_gpa &&
      need_gpa_s2xlate === ptw.resp.bits.s2xlate &&
      need_gpa_vpn === ptw.resp.bits.getVpn(need_gpa_vpn)) {
      resp_gpa_gvpn := Mux(ptw.resp.bits.s2xlate === onlyStage2, ptw.resp.bits.s2.entry.tag, ptw.resp.bits.s1.genGVPN(need_gpa_vpn))
      resp_s1_level := ptw.resp.bits.s1.entry.level.get
      resp_s1_isLeaf := ptw.resp.bits.s1.isLeaf()
      resp_s1_isFakePte := ptw.resp.bits.s1.isFakePte()
      resp_gpa_refill := true.B
    }

    when (req_out_v(i) && hasGpf(i) && resp_gpa_refill && need_gpa_req_match){
      need_gpa := false.B
      need_gpa_state_clear_vec(i) := true.B
    }

    val result = Wire(new TlbReadResult(nRespDups))
    result.hit := storage.hit || bypass.hit
    result.miss := (!result.hit && enable) || hasGpf(i) && !bypass.hit &&
      !(resp_gpa_refill && need_gpa_req_match) && !isOnlys2xlate &&
      !fromHwPrefetch && !lastCycleRedirect ||
      (if (HasMptCheck) mptOnlyEnable.get && !result.hit else false.B) // for mpt only either hit or miss
    result.hit.suggestName(s"hit_read_${i}")
    result.miss.suggestName(s"miss_read_${i}")

    val vaddr = SignExt(req_out(i).vaddr, PAddrBits)
    val notTranslatePaddr = Mux(useReqS1Paddr(i), req_in(i).bits.pmp_addr, SignExt(req_out(i).vaddr, PAddrBits))
    val ppn = storage.ppn.map(storedPpn => Mux(bypass.hit, bypass.ppn, storedPpn))
    for (d <- 0 until nRespDups) {
      result.pbmt(d) := Mux(bypass.hit, bypass.pbmt, storage.pbmt(d))
      result.perm(d) := Mux(bypass.hit, bypass.perm, storage.perm(d))
      val gvpn = Mux(bypass.hit, bypass.gvpn, resp_gpa_gvpn)
      val level = Mux(bypass.hit, bypass.s1Level, resp_s1_level)
      val isLeaf = Mux(bypass.hit, bypass.s1IsLeaf, resp_s1_isLeaf)
      val isFakePte = Mux(bypass.hit, bypass.s1IsFakePte, resp_s1_isFakePte)
      result.gPbmt(d) := Mux(bypass.hit, bypass.gPbmt, storage.g_pbmt(d))
      result.gPerm(d) := Mux(bypass.hit, bypass.gPerm, storage.g_perm(d))
      val s2xlate = Mux(bypass.hit, bypass.s2xlate, storage.s2xlate(d))
      if (HasMptCheck) {
        result.mptPerm.get(d) := Mux(bypass.hit, bypass.mptPerm.get, storage.mptperm.get(d))
      }
      val paddr = Cat(ppn(d), get_off(req_out(i).vaddr))
      val vpn_idx = Mux1H(Seq(
        (isFakePte && csr.vsatp.mode === Sv39) -> 2.U,
        (isFakePte && csr.vsatp.mode === Sv48) -> 3.U,
        (!isFakePte) -> (level - 1.U),
      ))
      // We use `fullva` here when `isLeaf`, in order to cope with the situation of an unaligned load/store cross page
      // for example, a `ld` instruction on address 0x81000ffb will be splited into two loads
      // 1. ld 0x81000ff8. vaddr = 0x81000ff8, fullva = 0x81000ffb
      // 2. ld 0x81001000. vaddr = 0x81001000, fullva = 0x81000ffb
      // When load 1 trigger a guest page fault, we should use offset of fullva when generate gpaddr
      // and when load 2 trigger a guest page fault, we should just use offset of vaddr(all zero)
      // Also, when onlyS2, if crosspage, gpaddr = vaddr(start address of a new page), else gpaddr = fullva(original vaddr)
      // By the way, frontend handles the cross page instruction fetch by itself, so TLB doesn't need to do anything extra
      // Also, the fullva of iTLB is not used and always zero. crossPageVaddr should never use fullva in iTLB
      val crossPageVaddr = Mux(isitlb || req_out(i).fullva(12) =/= vaddr(12), req_out(i).vaddr, req_out(i).fullva)
      val gpaddr_offset = Mux(isLeaf, get_off(crossPageVaddr), Cat(getVpnn(get_pn(crossPageVaddr), vpn_idx), 0.U(log2Up(XLEN/8).W)))
      val gpaddr = Cat(gvpn, gpaddr_offset)
      result.paddr(d) := Mux(enable, paddr, notTranslatePaddr)
      result.gpaddr(d) := Mux(s2xlate === onlyStage2, crossPageVaddr, gpaddr)
    }
    resp(i).bits.paddr := result.paddr
    resp(i).bits.gpaddr := result.gpaddr
    resp(i).bits.miss := result.miss
    resp(i).bits.ptwBack := ptw.resp.fire
    resp(i).bits.fastMiss := !result.hit && enable

    XSDebug(req_out_v(i), p"(${i.U}) hit:${result.hit} miss:${result.miss} ppn:${Hexadecimal(ppn(0))} perm:${result.perm(0)}\n")
    result
  }

  def pmp_check(addr: UInt, size: UInt, cmd: UInt, noTranslate: Bool, idx: Int,
    isShadowStackAccess: Bool = false.B): Unit = {
    pmp(idx).valid := resp(idx).valid || noTranslate
    pmp(idx).bits.addr := addr
    pmp(idx).bits.size := size
    pmp(idx).bits.cmd := cmd
    pmp(idx).bits.isShadowStackAccess.foreach(_ := isShadowStackAccess)
  }

  def access_check(perm: TlbPermBundle, idx: Int, nDups: Int,
    g_perm: TlbPermBundle, pbmt: UInt, gPbmt: UInt,
    preFault: TlbPreFault, mptPerm: Option[MptPermBundle] = None): Unit = {
    val check = Module(new TlbAccessCheck)
    check.io.in.info := accessInfo(idx)
    if (HasMptCheck) { check.io.in.mptPerm.get := mptPerm.get }
    check.io.in.perm := perm
    check.io.in.gPerm := g_perm
    check.io.in.pbmt := pbmt
    check.io.in.gPbmt := gPbmt
    resp(idx).bits.excp(nDups) := check.io.out.excp
    resp(idx).bits.isForVSnonLeafPTE := check.io.out.isForVSnonLeafPTE
    resp(idx).bits.pbmt(nDups) := check.io.out.pbmt
    val cmd = accessInfo(idx).cmd
    val isShadowStack = accessInfo(idx).shadowStackUser.getOrElse(false.B)
    val isLd = TlbCmd.isRead(cmd) && !TlbCmd.isAmo(cmd)
    val isSt = TlbCmd.isWrite(cmd) || TlbCmd.isAmo(cmd)
    val isInst = TlbCmd.isExec(cmd)
    when (RegNext(preFault.pf || preFault.gpf || preFault.af)) {
      resp(idx).bits.isForVSnonLeafPTE := false.B
      resp(idx).bits.excp(nDups).pf.ld := RegNext(preFault.pf) && isLd && !isShadowStack
      resp(idx).bits.excp(nDups).pf.st := RegNext(preFault.pf) && (isSt || isShadowStack)
      resp(idx).bits.excp(nDups).pf.instr := RegNext(preFault.pf) && isInst

      resp(idx).bits.excp(nDups).gpf.ld := RegNext(preFault.gpf) && isLd && !isShadowStack
      resp(idx).bits.excp(nDups).gpf.st := RegNext(preFault.gpf) && (isSt || isShadowStack)
      resp(idx).bits.excp(nDups).gpf.instr := RegNext(preFault.gpf) && isInst

      resp(idx).bits.excp(nDups).af.ld := RegNext(preFault.af) && TlbCmd.isRead(cmd) && !isShadowStack
      resp(idx).bits.excp(nDups).af.st := RegNext(preFault.af) && (TlbCmd.isWrite(cmd) || isShadowStack)
      resp(idx).bits.excp(nDups).af.instr := RegNext(preFault.af) && isInst

      resp(idx).bits.excp(nDups).vaNeedExt := false.B
      // overwrite miss & gpaddr when exception related to high address truncation happens
      resp(idx).bits.miss := false.B
      // Instruction fetch only provides a VAddrBits+1-bit va (from the PC), which the frontend
      // can only sign-extend to XLEN since the current translation mode is unavailable there.
      // However, sequential fetch may overflow the PC into the invalid bit[50]=1 region under Sv48x4,
      // in such case, do sign-extension would wrongly set bits [63:51]=1.
      // Zero-extend instead to report the correct unsigned gpaddr on guest page faults
      // DTLB requests carry a full XLEN va, so keeping it as-is.
      resp(idx).bits.gpaddr(nDups) := Mux(isInst, ZeroExt(req_out(idx).fullva(VAddrBits, 0), XLEN), req_out(idx).fullva)
    }
  }

  def handle_nonblock(idx: Int): Unit = {
    io.requestor(idx).resp.valid := req_out_v(idx)
    io.requestor(idx).req.ready := io.requestor(idx).resp.ready // should always be true
    XSError(!io.requestor(idx).resp.ready, s"${q.name} port ${idx} is non-block, resp.ready must be true.B")

    val req_need_gpa = hasGpf(idx)
    val req_s2xlate = getS2xlate(virt_out(idx) || req_out(idx).hyperinst, csr.vsatp.mode, csr.hgatp.mode)

    val ptw_just_back = ptw.resp.fire && req_s2xlate === ptw.resp.bits.s2xlate && ptw.resp.bits.hit(get_pn(req_out(idx).vaddr), csr.satp.asid, csr.vsatp.asid, csr.hgatp.vmid, allType = true)
    // TODO: RegNext enable: ptw.resp.valid ? req.valid
    val ptw_resp_bits_reg = RegEnable(ptw.resp.bits, ptw.resp.valid)
    val ptw_already_back = GatedValidRegNext(ptw.resp.fire) && req_s2xlate === ptw_resp_bits_reg.s2xlate && ptw_resp_bits_reg.hit(get_pn(req_out(idx).vaddr), csr.satp.asid, csr.vsatp.asid, csr.hgatp.vmid, allType = true)
    val ptw_getGpa = req_need_gpa && hitVec(idx)
    val need_gpa_req_match = need_gpa_vpn === get_pn(req_out(idx).vaddr) && need_gpa_s2xlate === req_s2xlate

    io.ptw.req(idx).valid := false.B;
    io.tlbreplay(idx) := false.B;

    when (req_out_v(idx) && missVec(idx)) {
      // NOTE: for an miss tlb request: either send a ptw request, or ask for a replay
      when (ptw_just_back || ptw_already_back || need_replay(idx)) {
        io.tlbreplay(idx) := true.B;
      } .elsewhen (need_gpa && !need_gpa_req_match && !resp_gpa_refill) {
        // not send any unrelated ptw request when l1tlb is in need_gpa state
        io.tlbreplay(idx) := true.B;
      } .otherwise {
        io.ptw.req(idx).valid := true.B;
      }
    }
    dontTouch(need_replay(idx))
    when (io.requestor(idx).req_kill && GatedValidRegNext(io.requestor(idx).req.fire)) {
      io.ptw.req(idx).valid := false.B
      io.tlbreplay(idx) := true.B
    }

    io.ptw.req(idx).bits.vpn := get_pn(req_out(idx).vaddr)
    io.ptw.req(idx).bits.s2xlate := req_s2xlate
    io.ptw.req(idx).bits.getGpa := ptw_getGpa
    io.ptw.req(idx).bits.fromHwPrefetch := req_out(idx).fromHwPrefetch
  }

  // Bypass the PTW response when the corresponding TLB entry is still being refilled
  def ptw_resp_bypass(query: TlbQuery) = {
    val result = Wire(new TlbPtwBypassResult)
    val vpn = query.vpn
    val s2xlate = query.s2xlate
    val onlyS2 = s2xlate === onlyStage2
    val s2xlate_hit = s2xlate === ptw.resp.bits.s2xlate
    val resp_hit = ptw.resp.bits.hit(vpn, csr.satp.asid, csr.vsatp.asid, csr.hgatp.vmid, allType = true)
    result.hitFast := resp_hit && io.ptw.resp.fire && s2xlate_hit
    result.hit := GatedValidRegNext(result.hitFast)
    val ppn_s1 = ptw.resp.bits.s1.genPPN(vpn)(ppnLen - 1, 0)
    val gvpn = Mux(onlyS2, vpn, ppn_s1)
    val ppn_s2 = ptw.resp.bits.s2.genPPNS2(gvpn)(ppnLen - 1, 0)
    result.ppn := RegEnable(Mux(s2xlate === onlyStage2 || s2xlate === allStage, ppn_s2, ppn_s1), io.ptw.resp.fire)
    result.pbmt := RegEnable(ptw.resp.bits.s1.entry.pbmt, io.ptw.resp.fire)
    result.perm := RegEnable(ptwresp_to_tlbperm(ptw.resp.bits.s1), io.ptw.resp.fire)
    result.gvpn := RegEnable(Mux(onlyS2, ptw.resp.bits.s2.entry.tag, ptw.resp.bits.s1.genGVPN(vpn)), io.ptw.resp.fire)
    result.gPbmt := RegEnable(ptw.resp.bits.s2.entry.pbmt, io.ptw.resp.fire)
    result.gPerm := RegEnable(hptwresp_to_tlbperm(ptw.resp.bits.s2), io.ptw.resp.fire)
    result.s2xlate := RegEnable(ptw.resp.bits.s2xlate, io.ptw.resp.fire)
    result.s1Level := RegEnable(ptw.resp.bits.s1.entry.level.get, io.ptw.resp.fire)
    result.s1IsLeaf := RegEnable(ptw.resp.bits.s1.isLeaf(), io.ptw.resp.fire)
    result.s1IsFakePte := RegEnable(ptw.resp.bits.s1.isFakePte(), io.ptw.resp.fire)
    if (HasMptCheck) {
      val mptPerm = Wire(new MptPermBundle(isTlbPort = true))
      mptPerm.resp_apply(ptw.resp.bits.mpt.get)
      result.mptPerm.get := RegEnable(mptPerm, io.ptw.resp.fire)
    }
    result
  }

  // perf event
  val result_ok = req_in.map(a => GatedValidRegNext(a.fire))
  val perfEvents =
    Seq(
      ("access", PopCount((0 until Width).map{i => accessInfo(i).translateEnable && result_ok(i) })),
      ("miss  ", PopCount((0 until Width).map{i => ptw.req(i).fire })),
    )
  generatePerfEvent()

  // perf log
  for (i <- 0 until Width) {
    XSPerfAccumulate("first_access" + Integer.toString(i, 10), result_ok(i) && accessInfo(i).translateEnable && RegEnable(req(i).bits.debug.isFirstIssue, req(i).valid))
    XSPerfAccumulate("access" + Integer.toString(i, 10), result_ok(i) && accessInfo(i).translateEnable)
    XSPerfAccumulate("first_miss" + Integer.toString(i, 10), result_ok(i) && accessInfo(i).translateEnable && missVec(i) && RegEnable(req(i).bits.debug.isFirstIssue, req(i).valid))
    XSPerfAccumulate("miss" + Integer.toString(i, 10), result_ok(i) && accessInfo(i).translateEnable && missVec(i))
    XSPerfAccumulate(s"ptw_req${i}", ptw.req(i).fire)
    XSPerfAccumulate(s"tlb_replay${i}", io.tlbreplay(i))
  }
  XSPerfAccumulate("ptw_resp_count", ptw.resp.fire)
  XSPerfAccumulate("ptw_resp_pf_count", ptw.resp.fire && ptw.resp.bits.s1.pf)
  XSPerfAccumulate("refill_count", refill)

  // Log
  for(i <- 0 until Width) {
    XSDebug(req(i).valid, p"req(${i.U}): (${req(i).valid} ${req(i).ready}) ${req(i).bits}\n")
    XSDebug(resp(i).valid, p"resp(${i.U}): (${resp(i).valid} ${resp(i).ready}) ${resp(i).bits}\n")
  }

  XSDebug(io.sfence.valid, p"Sfence: ${io.sfence}\n")
  XSDebug(ParallelOR(req_out_v) || ptw.resp.valid, p"vmEnable:${vmEnable} hit:${Binary(VecInit(hitVec).asUInt)} miss:${Binary(VecInit(missVec).asUInt)}\n")
  for (i <- ptw.req.indices) {
    XSDebug(ptw.req(i).fire, p"L2TLB req:${ptw.req(i).bits}\n")
  }
  XSDebug(ptw.resp.valid, p"L2TLB resp:${ptw.resp.bits} (v:${ptw.resp.valid}r:${ptw.resp.ready}) \n")

  println(s"${q.name}: page: ${q.NWays} ${q.Associative} ${q.Replacer.get}")

  if (env.EnableDifftest) {
    for (i <- 0 until Width) {
      val pf = io.requestor(i).resp.bits.excp(0).pf.instr || io.requestor(i).resp.bits.excp(0).pf.st || io.requestor(i).resp.bits.excp(0).pf.ld
      val gpf = io.requestor(i).resp.bits.excp(0).gpf.instr || io.requestor(i).resp.bits.excp(0).gpf.st || io.requestor(i).resp.bits.excp(0).gpf.ld
      val af = io.requestor(i).resp.bits.excp(0).af.instr || io.requestor(i).resp.bits.excp(0).af.st || io.requestor(i).resp.bits.excp(0).af.ld
      val difftest = DifftestModule(new DiffL1TLBEvent)
      difftest.coreid := io.hartId
      difftest.valid := RegNext(io.requestor(i).req.fire) && !io.requestor(i).req_kill && io.requestor(i).resp.fire && !io.requestor(i).resp.bits.miss && !pf && !af && !gpf && accessInfo(i).translateEnable
      if (!Seq("itlb", "ldtlb", "sttlb").contains(q.name)) {
        difftest.valid := false.B
      }
      difftest.index := TLBDiffId(p(XSCoreParamsKey).HartId).U
      difftest.vpn := RegEnable(preCheck(i).query.vpn, req_in(i).valid)
      difftest.ppn := get_pn(io.requestor(i).resp.bits.paddr(0))
      difftest.satp := Cat(csr.satp.mode, csr.satp.asid, csr.satp.ppn)
      difftest.vsatp := Cat(csr.vsatp.mode, csr.vsatp.asid, csr.vsatp.ppn)
      difftest.hgatp := Cat(csr.hgatp.mode, csr.hgatp.vmid, csr.hgatp.ppn)
      val req_s2xlate = getS2xlate(RegNext(virt_in || req_in(i).bits.hyperinst), csr.vsatp.mode, csr.hgatp.mode)
      difftest.s2xlate := req_s2xlate
    }
  }
}

object TLBDiffId {
  var i: Int = 0
  var lastHartId: Int = -1
  def apply(hartId: Int): Int = {
    if (lastHartId != hartId) {
      i = 0
      lastHartId = hartId
    }
    i += 1
    i - 1
  }
}

class TlbReplace(Width: Int, q: TLBParameters)(implicit p: Parameters) extends TlbModule {
  val io = IO(new TlbReplaceIO(Width, q))

  if (q.Associative == "fa") {
    val re = ReplacementPolicy.fromString(q.Replacer, q.NWays)
    re.access(io.page.access.map(_.touch_ways))
    io.page.refillIdx := re.way
  } else { // set-acco && plru
    val re = ReplacementPolicy.fromString(q.Replacer, q.NSets, q.NWays)
    re.access(io.page.access.map(_.sets), io.page.access.map(_.touch_ways))
    io.page.refillIdx := { if (q.NWays == 1) 0.U else re.way(io.page.chosen_set) }
  }
}

// Check permissions and select PBMT
class TlbAccessCheck(implicit p: Parameters) extends TlbModule with HasCSRConst {
  val io = IO(new Bundle {
    val in = Input(new TlbAccessRequest)
    val out = Output(new TlbAccessResult)
  })
  val perm = io.in.perm
  val g_perm = io.in.gPerm
  val accessInfo = io.in.info
  val cmd = accessInfo.cmd
  val hlvx = accessInfo.hlvx
  val s2xlate = accessInfo.s2xlate
  val onlyS2 = s2xlate === onlyStage2
  val allS2xlate = s2xlate === allStage
  // noS2xlate || onlyS1 -> perm.af
  // onlyS2 -> g_perm.af
  // allS2xlate -> perm.af || g_perm.af
  val af = (!onlyS2 && perm.af) || ((onlyS2 || allS2xlate) && g_perm.af)

  // Stage 1 perm check
  val isShadowStack = accessInfo.shadowStackUser.getOrElse(false.B)
  val isLd = TlbCmd.isRead(cmd) && !TlbCmd.isAmo(cmd)
  val isSt = TlbCmd.isWrite(cmd) || TlbCmd.isAmo(cmd)
  val isInst = TlbCmd.isExec(cmd)
  val isFakePte = !perm.v.get && !perm.pf && !perm.af && !onlyS2
  val isNonLeaf = !(perm.r || perm.w || perm.x) && perm.v.get && !perm.pf && !perm.af
  val s1_valid = accessInfo.translateEnable && !onlyS2
  val modeCheck = !(accessInfo.mode === ModeU && !perm.u || accessInfo.mode === ModeS && perm.u && (!accessInfo.sum || accessInfo.ifetch))

  val (isSspPage, reservedSspEncodingPf, sspPermPf, isSspAf, instFetchSspAf) = if (HasShadowStack) {
    val isSspEncoding = perm.w && !perm.r && !perm.x
    val isSspReadOnlyEncoding = !perm.w && perm.r && !perm.x
    // Check U/SUM before the shadow-stack page type, then check R/W/X and A/D.
    val canCheckSspPageType = s1_valid && perm.v.get && !perm.pf && !perm.af && !isFakePte && !isNonLeaf && modeCheck
    val isSspPage = canCheckSspPageType && accessInfo.sseEn.get && isSspEncoding
    val isSspReadOnlyPage = canCheckSspPageType && isSspReadOnlyEncoding
    val reservedSspEncodingPf = canCheckSspPageType && !accessInfo.sseEn.get && isSspEncoding
    val sspWrongPageAf = isShadowStack && canCheckSspPageType &&
      !isSspPage && !isSspReadOnlyPage && !reservedSspEncodingPf
    val sspBareAf = isShadowStack && !s1_valid
    val writeSspAf = isSspPage && isSt && !isShadowStack
    // CBOs fault on SS pages even when their permission-check command is read.
    val cboSspAf = isSspPage && accessInfo.isCbo.get
    val sspPermPf = isShadowStack && isSspReadOnlyPage
    val instFetchSspAf = isInst && isSspPage
    (isSspPage, reservedSspEncodingPf, sspPermPf, sspWrongPageAf || sspBareAf || writeSspAf || cboSspAf, instFetchSspAf)
  } else {
    (false.B, false.B, false.B, false.B, false.B)
  }

  val pf = perm.pf || reservedSspEncodingPf || sspPermPf
  val ldUpdate = !perm.a && isLd && !isShadowStack // update A/D through exception
  val stUpdate = ((!perm.a || !perm.d) && isSt) || (!perm.a && isLd && isShadowStack)
  val instrUpdate = !perm.a && isInst // update A/D through exception
  val ldPermFail = !(modeCheck && (Mux(hlvx, perm.x, perm.r || accessInfo.s1Mxr && perm.x) || isSspPage))
  val stPermFail = !(modeCheck && perm.w)
  val instrPermFail = !(modeCheck && perm.x)
  val ldPf = (ldPermFail || pf) && isLd && !isShadowStack
  val stPf = (stPermFail || pf) && (isSt || isShadowStack)
  val instrPf = (instrPermFail || pf) && isInst

  // Stage 2 perm check
  val gpf = g_perm.pf
  val g_ldUpdate = !g_perm.a && isLd && !isShadowStack
  val g_stUpdate = ((!g_perm.a || !g_perm.d) && isSt) || (!g_perm.a && isLd && isShadowStack)
  val g_instrUpdate = !g_perm.a && isInst
  val g_ldPermFail = !Mux(hlvx, g_perm.x, (g_perm.r || accessInfo.s2Mxr && g_perm.x))
  val g_stPermFail = !g_perm.w
  val g_instrPermFail = !g_perm.x
  val g_sspPermPf = isShadowStack && !(g_perm.w && g_perm.r)
  val ldGpf = (g_ldPermFail || gpf) && isLd && !isShadowStack
  val stGpf = (g_stPermFail || gpf || g_sspPermPf) && (isSt || isShadowStack)
  val instrGpf = (g_instrPermFail || gpf) && isInst
  val s2_valid = accessInfo.translateEnable && (onlyS2 || allS2xlate)

  val fault_valid = s1_valid || s2_valid
  val mptValid = accessInfo.mptCheckOnly
  val mptPerm = io.in.mptPerm
  val mptInstf = Option.when(HasMptCheck)(!mptPerm.get.x && isInst)
  val mptWf = Option.when(HasMptCheck)(!(mptPerm.get.r && mptPerm.get.w) && (isSt || isShadowStack))
  val mptRf = Option.when(HasMptCheck)(!mptPerm.get.r && isLd)
  val mptAf = Option.when(HasMptCheck)(mptPerm.get.af.get)
  val isMptAf = if (HasMptCheck) (mptInstf.get || mptWf.get || mptRf.get || mptAf.get) && mptValid.get else false.B
  val isAf = af || isMptAf || isSspAf || instFetchSspAf

  // when pf and gpf can't happens simultaneously
  val hasPf = (ldPf || ldUpdate || stPf || stUpdate || instrPf || instrUpdate) && s1_valid && !isAf && !isFakePte && !isNonLeaf
  // isForVSnonLeafPTE is used only when gpf happens and it caused by a G-stage translation which supports VS-stage translation
  // it will be sent to CSR in order to modify the m/htinst.
  // Ref: The RISC-V Instruction Set Manual: Volume II: Privileged Architecture - 19.6.3. Transformed Instruction or Pseudoinstruction for mtinst or htinst
  val isForVSnonLeafPTE = isNonLeaf || isFakePte
  io.out.isForVSnonLeafPTE := isForVSnonLeafPTE
  io.out.excp.pf.ld := (ldPf || ldUpdate) && s1_valid && !isAf && !isFakePte && !isNonLeaf
  io.out.excp.pf.st := (stPf || stUpdate) && s1_valid && !isAf && !isFakePte && !isNonLeaf
  io.out.excp.pf.instr := (instrPf || instrUpdate) && s1_valid && !isAf && !isFakePte && !isNonLeaf
  // NOTE: pf need && with !af, page fault has higher priority than access fault
  // but ptw may also have access fault, then af happens, the translation is wrong.
  // In this case, pf has lower priority than af

  io.out.excp.gpf.ld := (ldGpf || g_ldUpdate) && s2_valid && !isAf && !hasPf
  io.out.excp.gpf.st := (stGpf || g_stUpdate) && s2_valid && !isAf && !hasPf
  io.out.excp.gpf.instr := (instrGpf || g_instrUpdate) && s2_valid && !isAf && !hasPf

  io.out.excp.af.ld := (af && TlbCmd.isRead(cmd) && !isShadowStack && fault_valid) ||
    (if (HasMptCheck) ((mptRf.get || (mptAf.get && TlbCmd.isRead(cmd))) && !isShadowStack && mptValid.get) else false.B)
  // MPT is checked in bare mode as well.
  val mptStoreAf = if (HasMptCheck) {
    val permFail = Mux(isShadowStack, mptRf.get || mptWf.get || (mptAf.get && TlbCmd.isRead(cmd)), mptWf.get)
    (permFail || (mptAf.get && TlbCmd.isWrite(cmd))) && mptValid.get
  } else false.B
  io.out.excp.af.st := (af && (TlbCmd.isWrite(cmd) || isShadowStack) && fault_valid) || mptStoreAf || isSspAf
  io.out.excp.af.instr := (af && TlbCmd.isExec(cmd) && fault_valid) ||
    (if (HasMptCheck) ((mptInstf.get || (mptAf.get && TlbCmd.isExec(cmd))) && mptValid.get) else false.B) || instFetchSspAf

  io.out.excp.vaNeedExt := true.B
  io.out.excp.isHyper := accessInfo.isHyper
  val pbmt = MuxLookup(s2xlate, 0.U)(Seq(
    onlyStage1 -> io.in.pbmt,
    onlyStage2 -> io.in.gPbmt,
    allStage -> Mux(io.in.pbmt =/= 0.U, io.in.pbmt, io.in.gPbmt),
    noS2xlate -> io.in.pbmt
  ))
  io.out.pbmt := Mux(accessInfo.translateEnable, pbmt, 0.U)
}

// Prepare request addresses and check pre-faults in S0
// H_EXT_CTRL(hasHext): [TLB] S0 预检查同步采用屏蔽后的 hyperinst/hlvx 和非虚拟 CSR 控制；与主 TLB 的权限/stage 选择一致。
// H_EXT_CTRL(hasHext): 此处也选择 premode/MXR/PMM；保持普通地址检查和 pointer masking，确保不产生 guest fault。
class TlbRequestPrepare(q: TLBParameters, hasCboAccess: Boolean = false)(implicit p: Parameters) extends TlbModule with HasCSRConst {
  val io = IO(new Bundle {
    val req = Input(ValidIO(new TlbReq(hasCboAccess)))
    val csr = Input(new TlbCsrBundle)
    val resp = Output(new TlbPreCheckResp)
  })
  val req = io.req.bits
  val csr = io.csr
  val virt_in = csr.priv.virt
  val ifetch = if (q.fetchi) true.B else false.B
  val mode_tmp = if (q.useDmode) csr.priv.dmode else csr.priv.imode
  val premode = Mux(req.hyperinst, csr.priv.spvp, mode_tmp)
  val Sv39Enable = csr.satp.mode === Sv39
  val Sv48Enable = csr.satp.mode === Sv48
  val Sv39vsEnable = csr.vsatp.mode === Sv39
  val Sv48vsEnable = csr.vsatp.mode === Sv48
  val Sv39x4Enable = csr.hgatp.mode === Sv39
  val Sv48x4Enable = csr.hgatp.mode === Sv48

  val prevmEnable = !(virt_in || req.hyperinst) && (
    if (EnableTlbDebug) (Sv39Enable || Sv48Enable)
    else (Sv39Enable || Sv48Enable) && (premode < ModeM))
  val pres2xlateEnable = (virt_in || req.hyperinst) &&
    (Sv39vsEnable || Sv48vsEnable || Sv39x4Enable || Sv48x4Enable) && (premode < ModeM)
  io.resp.query.vpn := get_pn(req.vaddr)
  io.resp.query.s2xlate := getS2xlate(virt_in || req.hyperinst, csr.vsatp.mode, csr.hgatp.mode)
  io.resp.query.fromHwPrefetch := req.fromHwPrefetch
  io.resp.preFault := 0.U.asTypeOf(new TlbPreFault)
  val pmm = WireInit(0.U(2.W))

  when (ifetch || req.hlvx) {
    pmm := 0.U
  } .elsewhen (premode === ModeM) {
    pmm := csr.pmm.mseccfg
  } .elsewhen (Mux(virt_in || req.hyperinst, csr.priv.vmxr || csr.priv.mxr, csr.priv.mxr)) {
    pmm := 0.U
  } .elsewhen (!(virt_in || req.hyperinst) && premode === ModeS) {
    pmm := csr.pmm.menvcfg
  } .elsewhen ((virt_in || req.hyperinst) && premode === ModeS) {
    pmm := csr.pmm.henvcfg
  } .elsewhen (req.hyperinst && csr.priv.imode === ModeU) {
    pmm := csr.pmm.hstatus
  } .elsewhen (premode === ModeU) {
    pmm := csr.pmm.senvcfg
  }

  when (prevmEnable || (pres2xlateEnable && csr.vsatp.mode =/= 0.U)) {
    when (pmm === PMLEN7) {
      io.resp.effectiveVa := SignExt(req.fullva(56, 0), XLEN)
    } .elsewhen (pmm === PMLEN16) {
      io.resp.effectiveVa := SignExt(req.fullva(47, 0), XLEN)
    } .otherwise {
      io.resp.effectiveVa := req.fullva
    }
  } .otherwise {
    when (pmm === PMLEN7) {
      io.resp.effectiveVa := ZeroExt(req.fullva(56, 0), XLEN)
    } .elsewhen (pmm === PMLEN16) {
      io.resp.effectiveVa := ZeroExt(req.fullva(47, 0), XLEN)
    } .otherwise {
      io.resp.effectiveVa := req.fullva
    }
  }

  val pf48 = SignExt(io.resp.effectiveVa(47, 0), XLEN) =/= io.resp.effectiveVa
  val pf39 = SignExt(io.resp.effectiveVa(38, 0), XLEN) =/= io.resp.effectiveVa
  val gpf48 = io.resp.effectiveVa(XLEN - 1, 48 + 2) =/= 0.U
  val gpf39 = io.resp.effectiveVa(XLEN - 1, 39 + 2) =/= 0.U
  val af = io.resp.effectiveVa(XLEN - 1, PAddrBits) =/= 0.U
  when (io.req.valid && req.checkfullva) {
    when (prevmEnable || pres2xlateEnable) {
      when (io.resp.query.s2xlate === onlyStage2) {
        when (Sv48x4Enable) {
          io.resp.preFault.gpf := gpf48
        } .elsewhen (Sv39x4Enable) {
          io.resp.preFault.gpf := gpf39
        }
      } .elsewhen (io.resp.query.s2xlate === onlyStage1 || io.resp.query.s2xlate === allStage) {
        when (Sv48vsEnable) {
          io.resp.preFault.pf := pf48
        } .elsewhen (Sv39vsEnable) {
          io.resp.preFault.pf := pf39
        }
      } .otherwise { // noS2xlate
        when (Sv48Enable) {
          io.resp.preFault.pf := pf48
        } .elsewhen (Sv39Enable) {
          io.resp.preFault.pf := pf39
        }
      }
    } .otherwise {
      io.resp.preFault.af := af
    }
  }

}
