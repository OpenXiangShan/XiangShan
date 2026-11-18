/***************************************************************************************
* Copyright (c) 2024 Beijing Institute of Open Source Chip (BOSC)
* Copyright (c) 2020-2024 Institute of Computing Technology, Chinese Academy of Sciences
* Copyright (c) 2020-2021 Peng Cheng Laboratory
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

// See LICENSE.SiFive for license details.

package xiangshan.backend.fu

import org.chipsalliance.cde.config.Parameters
import chisel3._
import chisel3.util._
import utility.MaskedRegMap.WritableMask
import xiangshan._
import xiangshan.backend.fu.util.HasCSRConst
import xiangshan.backend.decode.isa.CSRs
import utility._
import xiangshan.cache.mmu.TlbCmd
import system.HasSoCParameter

trait PMPConst extends HasPMParameters {
  val PMPOffBits = 2 // minimal 4bytes
  val CoarserGrain: Boolean = PlatformGrain > PMPOffBits
}

abstract class PMPBundle(implicit val p: Parameters) extends Bundle with PMPConst
abstract class PMPModule(implicit val p: Parameters) extends Module with PMPConst
abstract class PMPXSModule(implicit p: Parameters) extends XSModule with PMPConst

class PMPConfig(implicit p: Parameters) extends PMPBundle {
  val l = Bool()
  val c = Bool() // res(1), unuse in pmp
  val atomic = Bool() // res(0), unuse in pmp
  val a = UInt(2.W)
  val x = Bool()
  val w = Bool()
  val r = Bool()

  def res: UInt = Cat(c, atomic) // in pmp, unused
  def off = a === 0.U
  def tor = a === 1.U
  def na4 = { if (CoarserGrain) false.B else a === 2.U }
  def napot = { if (CoarserGrain) a(1).asBool else a === 3.U }
  def off_tor = !a(1)
  def na4_napot = a(1)

  def locked = l
  def addr_locked: Bool = locked
  def addr_locked(next: PMPConfig): Bool = locked || (next.locked && next.tor)
}

object PMPConfigUInt {
  def apply(
    l: Boolean = false,
    c: Boolean = false,
    atomic: Boolean = false,
    a: Int = 0,
    x: Boolean = false,
    w: Boolean = false,
    r: Boolean = false)(implicit p: Parameters): UInt = {
    var config = 0
    if (l) { config += (1 << 7) }
    if (c) { config += (1 << 6) }
    if (atomic) { config += (1 << 5) }
    if (a > 0) { config += (a << 3) }
    if (x) { config += (1 << 2) }
    if (w) { config += (1 << 1) }
    if (r) { config += (1 << 0) }
    config.U(8.W)
  }
}
trait PMPReadWriteMethodBare extends PMPConst with HasXSParameter {
  def match_mask(cfg: PMPConfig, paddr: UInt) = {
    val match_mask_c_addr = Cat(paddr, cfg.a(0)) | (((1 << PlatformGrain) - 1) >> PMPOffBits).U((paddr.getWidth + 1).W)
    Cat(match_mask_c_addr & ~(match_mask_c_addr + 1.U), ((1 << PMPOffBits) - 1).U(PMPOffBits.W))
  }

  def write_cfg_vec(mask: Vec[UInt], addr: Vec[UInt], index: Int, oldcfg: UInt, rlb: Bool = false.B)(cfgs: UInt): UInt = {
    val cfgVec = Wire(Vec(cfgs.getWidth/8, new PMPConfig))
    for (i <- cfgVec.indices) {
      val cfg_w_m_tmp = cfgs((i+1)*8-1, i*8).asUInt.asTypeOf(new PMPConfig)
      val cfg_old_tmp = oldcfg((i+1)*8-1, i*8).asUInt.asTypeOf(new PMPConfig)
      cfgVec(i) := cfg_old_tmp
      when (!cfg_old_tmp.l || Option.when(HasEpmp)(rlb).getOrElse(false.B)) {
        cfgVec(i) := cfg_w_m_tmp
        if (!HasEpmp) {cfgVec(i).w := cfg_w_m_tmp.w && cfg_w_m_tmp.r}
        if (CoarserGrain) { cfgVec(i).a := Cat(cfg_w_m_tmp.a(1), cfg_w_m_tmp.a.orR) }
        when (cfgVec(i).na4_napot) {
          mask(index + i) := match_mask(cfgVec(i), addr(index + i))
        }
      }
    }
    cfgVec.asUInt
  }

  def read_addr(cfg: PMPConfig)(addr: UInt): UInt = {
    val G = PlatformGrain - PMPOffBits
    require(G >= 0)
    if (G == 0) {
      addr
    } else if (G >= 2) {
      Mux(cfg.na4_napot, set_low_bits(addr, G-1), clear_low_bits(addr, G))
    } else { // G is 1
      Mux(cfg.off_tor, clear_low_bits(addr, G), addr)
    }
  }

  def write_addr(next: PMPConfig, mask: UInt)(paddr: UInt, cfg: PMPConfig, addr: UInt): UInt = {
    val locked = cfg.addr_locked(next)
    mask := Mux(!locked, match_mask(cfg, paddr), mask)
    Mux(!locked, paddr, addr)
  }

  def set_low_bits(data: UInt, num: Int): UInt = {
    require(num >= 0)
    data | ((1 << num)-1).U
  }

  /** mask the data's low num bits (lsb) */
  def clear_low_bits(data: UInt, num: Int): UInt = {
    require(num >= 0)
    // use Cat instead of & with mask to avoid "Signal Width" problem
    if (num == 0) { data }
    else { Cat(data(data.getWidth-1, num), 0.U(num.W)) }
  }
}

trait PMPReadWriteMethod extends PMPReadWriteMethodBare  { this: PMPBase =>
  def write_cfg_vec(oldcfg: UInt)(cfgs: UInt): UInt = {
    val cfgVec = Wire(Vec(cfgs.getWidth/8, new PMPConfig))
    for (i <- cfgVec.indices) {
      val cfg_w_tmp = cfgs((i+1)*8-1, i*8).asUInt.asTypeOf(new PMPConfig)
      val cfg_old_tmp = oldcfg((i+1)*8-1, i*8).asUInt.asTypeOf(new PMPConfig)
      cfgVec(i) := cfg_old_tmp
      when (!cfg_old_tmp.l) {
        cfgVec(i) := cfg_w_tmp
        cfgVec(i).w := cfg_w_tmp.w && cfg_w_tmp.r
        if (CoarserGrain) { cfgVec(i).a := Cat(cfg_w_tmp.a(1), cfg_w_tmp.a.orR) }
      }
    }
    cfgVec.asUInt
  }

  /** In general, the PMP grain is 2**{G+2} bytes. when G >= 1, na4 is not selectable.
   * When G >= 2 and cfg.a(1) is set(then the mode is napot), the bits addr(G-2, 0) read as zeros.
   * When G >= 1 and cfg.a(1) is clear(the mode is off or tor), the addr(G-1, 0) read as zeros.
   * The low OffBits is dropped
   */
  def read_addr(): UInt = {
    read_addr(cfg)(addr)
  }

  /** addr for inside addr, drop OffBits with.
   * compare_addr for inside addr for comparing.
   * paddr for outside addr.
   */
  def write_addr(next: PMPConfig)(paddr: UInt): UInt = {
    Mux(!cfg.addr_locked(next), paddr, addr)
  }
  def write_addr(paddr: UInt): UInt = {
    Mux(!cfg.addr_locked, paddr, addr)
  }
}

/** PMPBase for CSR unit
  * with only read and write logic
  */
class PMPBase(implicit p: Parameters) extends PMPBundle with PMPReadWriteMethod {
  val cfg = new PMPConfig
  val addr = UInt((PMPAddrBits - PMPOffBits).W)

  def gen(cfg: PMPConfig, addr: UInt) = {
    require(addr.getWidth == this.addr.getWidth)
    this.cfg := cfg
    this.addr := addr
  }
}

trait PMPMatchMethod extends PMPConst { this: PMPEntry =>
  /** compare_addr is used to compare with input addr */
  def compare_addr: UInt = ((addr << PMPOffBits) & ~(((1 << PlatformGrain) - 1).U(PMPAddrBits.W))).asUInt

  /** size and maxSize are all log2 Size
   * for dtlb, the maxSize is bPMXLEN which is 8
   * for itlb and ptw, the maxSize is log2(512) ?
   * but we may only need the 64 bytes? how to prevent the bugs?
   * TODO: handle the special case that itlb & ptw & dcache access wider size than PMXLEN
   */
  def is_match(paddr: UInt, lgSize: UInt, lgMaxSize: Int, last_pmp: PMPEntry): Bool = {
    Mux(cfg.na4_napot, napotMatch(paddr, lgSize, lgMaxSize),
      Mux(cfg.tor, torMatch(paddr, lgSize, lgMaxSize, last_pmp), false.B))
  }

  /** generate match mask to help match in napot mode */
  def match_mask(paddr: UInt): UInt = {
    match_mask(cfg, paddr)
  }

  def boundMatch(paddr: UInt, lgSize: UInt, lgMaxSize: Int): Bool = {
    if (lgMaxSize <= PlatformGrain) {
      (paddr < compare_addr)
    } else {
      val highLess = (paddr >> lgMaxSize) < (compare_addr >> lgMaxSize)
      val highEqual = (paddr >> lgMaxSize) === (compare_addr >> lgMaxSize)
      val lowLess = (paddr(lgMaxSize-1, 0) | OneHot.UIntToOH1(lgSize, lgMaxSize))  < compare_addr(lgMaxSize-1, 0)
      highLess || (highEqual && lowLess)
    }
  }

  def lowerBoundMatch(paddr: UInt, lgSize: UInt, lgMaxSize: Int): Bool = {
    !boundMatch(paddr, lgSize, lgMaxSize)
  }

  def higherBoundMatch(paddr: UInt, lgMaxSize: Int) = {
    boundMatch(paddr, 0.U, lgMaxSize)
  }

  def torMatch(paddr: UInt, lgSize: UInt, lgMaxSize: Int, last_pmp: PMPEntry): Bool = {
    last_pmp.lowerBoundMatch(paddr, lgSize, lgMaxSize) && higherBoundMatch(paddr, lgMaxSize)
  }

  def unmaskEqual(a: UInt, b: UInt, m: UInt) = {
    (a & ~m) === (b & ~m)
  }

  def napotMatch(paddr: UInt, lgSize: UInt, lgMaxSize: Int) = {
    if (lgMaxSize <= PlatformGrain) {
      unmaskEqual(paddr, compare_addr, mask)
    } else {
      val lowMask = mask | OneHot.UIntToOH1(lgSize, lgMaxSize)
      val highMatch = unmaskEqual(paddr >> lgMaxSize, compare_addr >> lgMaxSize, mask >> lgMaxSize)
      val lowMatch = unmaskEqual(paddr(lgMaxSize-1, 0), compare_addr(lgMaxSize-1, 0), lowMask(lgMaxSize-1, 0))
      highMatch && lowMatch
    }
  }

  def aligned(paddr: UInt, lgSize: UInt, lgMaxSize: Int, last: PMPEntry) = {
    if (lgMaxSize <= PlatformGrain) {
      true.B
    } else {
      val lowBitsMask = OneHot.UIntToOH1(lgSize, lgMaxSize)
      val lowerBound = ((paddr >> lgMaxSize) === (last.compare_addr >> lgMaxSize)) &&
        ((~paddr(lgMaxSize-1, 0) & last.compare_addr(lgMaxSize-1, 0)) =/= 0.U)
      val upperBound = ((paddr >> lgMaxSize) === (compare_addr >> lgMaxSize)) &&
        ((compare_addr(lgMaxSize-1, 0) & (paddr(lgMaxSize-1, 0) | lowBitsMask)) =/= 0.U)
      val torAligned = !(lowerBound || upperBound)
      val napotAligned = (lowBitsMask & ~mask(lgMaxSize-1, 0)) === 0.U
      Mux(cfg.na4_napot, napotAligned, torAligned)
    }
  }
}

/** PMPEntry for outside pmp copies
  * with one more elements mask to help napot match
  * TODO: make mask an element, not an method, for timing opt
  */
class PMPEntry(implicit p: Parameters) extends PMPBase with PMPMatchMethod {
  val mask = UInt(PMPAddrBits.W) // help to match in napot

  def write_addr(next: PMPConfig, mask: UInt, rlb: Bool)(paddr: UInt) = {
    mask := Mux(!cfg.addr_locked(next) || Option.when(HasEpmp)(rlb).getOrElse(false.B), match_mask(paddr), mask)
    Mux(!cfg.addr_locked(next) || Option.when(HasEpmp)(rlb).getOrElse(false.B), paddr, addr)
  }

  def write_addr(mask: UInt, rlb: Bool)(paddr: UInt) = {
    mask := Mux(!cfg.addr_locked || Option.when(HasEpmp)(rlb).getOrElse(false.B), match_mask(paddr), mask)
    Mux(!cfg.addr_locked || Option.when(HasEpmp)(rlb).getOrElse(false.B), paddr, addr)
  }

  def gen(cfg: PMPConfig, addr: UInt, mask: UInt) = {
    require(addr.getWidth == this.addr.getWidth)
    this.cfg := cfg
    this.addr := addr
    this.mask := mask
  }
}

trait PMPMethod extends PMPConst {
  def pmp_init() : (Vec[UInt], Vec[UInt], Vec[UInt])= {
    val cfg = WireInit(0.U.asTypeOf(Vec(NumPMPReal/8, UInt(PMXLEN.W))))
    // val addr = Wire(Vec(NumPMP, UInt((PMPAddrBits-PMPOffBits).W)))
    // val mask = Wire(Vec(NumPMP, UInt(PMPAddrBits.W)))
    // INFO: these CSRs could be uninitialized, but for difftesting with NEMU, we opt to initialize them.
    val addr = WireInit(0.U.asTypeOf(Vec(NumPMPReal, UInt((PMPAddrBits-PMPOffBits).W))))
    val mask = WireInit(0.U.asTypeOf(Vec(NumPMPReal, UInt(PMPAddrBits.W))))
    (cfg, addr, mask)
  }

  def pmp_gen_mapping
  (
    init: () => (Vec[UInt], Vec[UInt], Vec[UInt]),
    num: Int = 16,
    cfgBase: Int,
    addrBase: Int,
    entries: Vec[PMPEntry],
    rlb: Bool = false.B
  ) = {
    val pmpCfgPerCSR = PMXLEN / new PMPConfig().getWidth
    def pmpCfgIndex(i: Int) = (PMXLEN / 32) * (i / pmpCfgPerCSR)
    val init_value = init()
    /** to fit MaskedRegMap's write, declare cfgs as Merged CSRs and split them into each pmp */
    val cfgMerged = RegInit(init_value._1) //(Vec(num / pmpCfgPerCSR, UInt(PMXLEN.W))) // RegInit(VecInit(Seq.fill(num / pmpCfgPerCSR)(0.U(PMXLEN.W))))
    val cfgs = WireInit(cfgMerged).asTypeOf(Vec(num, new PMPConfig()))
    val addr = RegInit(init_value._2) // (Vec(num, UInt((PMPAddrBits-PMPOffBits).W)))
    val mask = RegInit(init_value._3) // (Vec(num, UInt(PMPAddrBits.W)))

    for (i <- entries.indices) {
      entries(i).gen(cfgs(i), addr(i), mask(i))
    }

    val cfg_mapping = (0 until num by pmpCfgPerCSR).map(i => {Map(
      MaskedRegMap(
        addr = cfgBase + pmpCfgIndex(i),
        reg = cfgMerged(i/pmpCfgPerCSR),
        wmask = WritableMask,
        wfn = new PMPBase().write_cfg_vec(mask, addr, i, cfgMerged(i/pmpCfgPerCSR), rlb)
      ))
    }).fold(Map())((a, b) => a ++ b) // ugly code, hit me if u have better codes

    val addr_mapping = (0 until num).map(i => {Map(
      MaskedRegMap(
        addr = addrBase + i,
        reg = addr(i),
        wmask = WritableMask,
        wfn = { if (i != num-1) entries(i).write_addr(entries(i+1).cfg, mask(i), rlb) else
          entries(i).write_addr(mask(i), rlb) },
        rmask = WritableMask,
        rfn = new PMPBase().read_addr(entries(i).cfg)
      ))
    }).fold(Map())((a, b) => a ++ b) // ugly code, hit me if u have better codes.

    cfg_mapping ++ addr_mapping
  }
}

class PMP(implicit p: Parameters) extends PMPXSModule with HasXSParameter with PMPMethod with PMAMethod with HasCSRConst {
  val io = IO(new Bundle {
    val distributeCsr = Flipped(new DistributedCSRIO())
    val pmp = Output(Vec(NumPMPReal, new PMPEntry()))
    val epmpCSR = Option.when(HasEpmp)(Output(new Bundle {
      val rlb  = Bool()
      val mmwp = Bool()
      val mml  = Bool()
    }))
    val pma = Output(Vec(NumPMAReal, new PMPEntry()))
  })

  val w = io.distributeCsr.w

  val pmp = Wire(Vec(NumPMPReal, new PMPEntry()))

  val mseccfgReg = Option.when(HasEpmp)(RegInit(0.U(3.W)))
  val anyPmpLocked = Option.when(HasEpmp)(pmp.exists(_.cfg.l))
  val epmpMapping = Option.when(HasEpmp) {
    MaskedRegMap(
      addr = CSRs.mseccfg,
      reg = mseccfgReg.get,
      wmask = 7.U(w.bits.data.getWidth.W), // only last 3 bit
      wfn = (data: UInt) => Cat(
        data(2) && (mseccfgReg.get(2) || !anyPmpLocked.get), // RLB
        mseccfgReg.get(1) || data(1),                      // MMWP
        mseccfgReg.get(0) || data(0)                       // MML
      )
    )
  }

  val pma = Wire(Vec(NumPMAReal, new PMPEntry()))

  val pmpMapping = pmp_gen_mapping(pmp_init, NumPMPReal, CSRs.pmpcfg0, CSRs.pmpaddr0, pmp,
    mseccfgReg.getOrElse(0.U)(2).asBool) //RLB controls pmp write
  val pmaMapping = pmp_gen_mapping(pma_init, NumPMAReal, PmacfgBase, PmaaddrBase, pma)
  val mapping = pmpMapping ++ pmaMapping ++ epmpMapping.toList

  val rdata = Wire(UInt(PMXLEN.W))
  MaskedRegMap.generate(mapping, w.bits.addr, rdata, w.valid, w.bits.data)

  if (HasEpmp) {
    io.epmpCSR.get.rlb  := mseccfgReg.getOrElse(0.U)(2).asBool
    io.epmpCSR.get.mmwp := mseccfgReg.getOrElse(0.U)(1).asBool
    io.epmpCSR.get.mml  := mseccfgReg.getOrElse(0.U)(0).asBool
  }

  io.pmp := pmp
  io.pma := pma
}

class PMPReqBundle(lgMaxSize: Int = 3, hasShadowStackAccess: Boolean = false)(implicit p: Parameters) extends PMPBundle {
  val addr = Output(UInt(PMPAddrBits.W))
  val size = Output(UInt(log2Ceil(lgMaxSize+1).W))
  val cmd = Output(TlbCmd())
  val isShadowStackAccess = Option.when(hasShadowStackAccess)(Output(Bool()))

  def apply(addr: UInt, size: UInt, cmd: UInt, isShadowStackAccess: Bool = false.B): Unit = {
    this.addr := addr
    this.size := size
    this.cmd := cmd
    this.isShadowStackAccess.foreach(_ := isShadowStackAccess)
  }

  def apply(addr: UInt): Unit = { // req minimal permission and req align size
    apply(addr, lgMaxSize.U, TlbCmd.read)
  }

}

class PMPRespBundle(implicit p: Parameters) extends PMPBundle {
  val ld = Output(Bool())
  val st = Output(Bool())
  val instr = Output(Bool())
  val mmio = Output(Bool())
  val atomic = Output(Bool())

  def |(resp: PMPRespBundle): PMPRespBundle = {
    val res = Wire(new PMPRespBundle())
    res.ld := this.ld || resp.ld
    res.st := this.st || resp.st
    res.instr := this.instr || resp.instr
    res.mmio := this.mmio || resp.mmio
    res.atomic := this.atomic || resp.atomic
    res
  }
}

trait PMPCheckMethod extends PMPConst with HasXSParameter {
  def pmp_check(cmd: UInt, cfg: PMPConfig, isShadowStackAccess: Option[Bool] = None) = {
    val resp = Wire(new PMPRespBundle)
    resp.ld := (TlbCmd.isRead(cmd) || TlbCmd.isReadExec(cmd)) && !TlbCmd.isAmo(cmd) &&
      (!cfg.r || isShadowStackAccess.map(_ && !cfg.w).getOrElse(false.B))
    resp.st := (TlbCmd.isWrite(cmd) || TlbCmd.isAmo(cmd)) && !cfg.w
    resp.instr := (TlbCmd.isExec(cmd) || TlbCmd.isReadExec(cmd)) && !cfg.x
    resp.mmio := false.B
    resp.atomic := false.B
    resp
  }

  def pmp_match_res(leaveHitMux: Boolean = false, valid: Bool = true.B)(
    addr: UInt,
    size: UInt,
    pmpEntries: Vec[PMPEntry],
    mode: UInt,
    debug: Bool,
    lgMaxSize: Int,
    mml: Bool = false.B,
    mmwp: Bool = false.B,
    cmd: UInt = 0.U
  ) = {
    val num = pmpEntries.size
    require(num == NumPMPReal)

    val passThrough = if (pmpEntries.isEmpty) true.B else
      Option.when(HasEpmp)(!(mmwp || ((TlbCmd.isExec(cmd) || TlbCmd.isReadExec(cmd)) && mml))).getOrElse(true.B) && (mode > 1.U)
      // matching region not found result
    val pmpDefault = WireInit(0.U.asTypeOf(new PMPEntry()))
    pmpDefault.cfg.r := passThrough
    pmpDefault.cfg.w := passThrough
    pmpDefault.cfg.x := passThrough

    val match_vec = Wire(Vec(num+1, Bool()))
    val cfg_vec = Wire(Vec(num+1, new PMPEntry()))

    pmpEntries.zip(pmpDefault +: pmpEntries.take(num-1)).zipWithIndex.foreach{ case ((pmp, last_pmp), i) =>
      val is_match = pmp.is_match(addr, size, lgMaxSize, last_pmp) &&
                     Mux(addr >= debugStart.U && addr <= debugEnd.U, debug, true.B)
      val ignore = (mode > 1.U) && !pmp.cfg.l
      val aligned = pmp.aligned(addr, size, lgMaxSize, last_pmp)
      val deny = Option.when(HasEpmp)(mml && ((!pmp.cfg.l && (mode > 1.U)) || (pmp.cfg.l && (mode <= 1.U)))).getOrElse(false.B)

      val sharedReadRWX = Option.when(HasEpmp)(mml && pmp.cfg.l && pmp.cfg.r && pmp.cfg.w && pmp.cfg.x).getOrElse(false.B)
      val sharedRead = Option.when(HasEpmp)(sharedReadRWX ||
        (!pmp.cfg.r && pmp.cfg.w && !pmp.cfg.x && mml && !pmp.cfg.l && mode <= 1.U)).getOrElse(false.B)

      val shareReadWrite = Option.when(HasEpmp)((!pmp.cfg.r && pmp.cfg.w && mml && !pmp.cfg.l && mode > 1.U) ||
        (!pmp.cfg.r && pmp.cfg.w && pmp.cfg.x && mml && !pmp.cfg.l)).getOrElse(false.B)

      val sharedExecute = Option.when(HasEpmp)(
        ((!pmp.cfg.r && pmp.cfg.w && !pmp.cfg.x) ||
        (!pmp.cfg.r && pmp.cfg.w && mode <= 1.U)) && mml && pmp.cfg.l).getOrElse(false.B)

      val sharedReadExecute = Option.when(HasEpmp)(
        (!pmp.cfg.r && pmp.cfg.w && pmp.cfg.x && mml && pmp.cfg.l && mode > 1.U)).getOrElse(false.B)

      val reserved = Option.when(HasEpmp)(!pmp.cfg.r && pmp.cfg.w).getOrElse(false.B)

      val cur = WireInit(pmp)
      cur.cfg.r := aligned && ((!reserved && !deny && (pmp.cfg.r || ignore)) || sharedRead || sharedReadExecute || shareReadWrite)
      cur.cfg.w := aligned && ((!reserved && !deny && (pmp.cfg.w || ignore)) && !sharedReadRWX || shareReadWrite)
      cur.cfg.x := aligned && ((!reserved && !deny && (pmp.cfg.x || ignore)) && !sharedReadRWX || sharedExecute || sharedReadExecute)

//      Mux(is_match, cur, prev)
      match_vec(i) := is_match
      cfg_vec(i) := cur
    }

    // default value
    match_vec(num) := true.B
    cfg_vec(num) := pmpDefault

    if (leaveHitMux) {
      ParallelPriorityMux(match_vec.map(RegEnable(_, false.B, valid)), RegEnable(cfg_vec, valid))
    } else {
      ParallelPriorityMux(match_vec, cfg_vec)
    }
  }
}

class PMPCheckerEnv(implicit p: Parameters) extends PMPBundle with HasXSParameter {
  val keyIDen = Bool()
  val cmode = Bool()
  val mode = UInt(2.W)
  val debug = Bool()
  val pmp = Vec(NumPMPReal, new PMPEntry())
  val pma = Vec(NumPMAReal, new PMPEntry())
  val epmpCSR = Option.when(HasEpmp)(Output(new Bundle {
    val rlb  = Bool()
    val mmwp = Bool()
    val mml  = Bool()
  }))

  def apply(keyIDen: Bool, cmode: Bool, mode: UInt, debug: Bool, pmp: Vec[PMPEntry], pma: Vec[PMPEntry]): Unit = {
    this.keyIDen := keyIDen
    this.cmode := cmode
    this.mode := mode
    this.debug := debug
    this.pmp := pmp
    this.pma := pma
  }

  def apply(cmode: Bool, mode: UInt, debug: Bool, pmp: Vec[PMPEntry], pma: Vec[PMPEntry]): Unit = {
    this.keyIDen := false.B
    this.cmode := cmode
    this.mode := mode
    this.debug := debug
    this.pmp := pmp
    this.pma := pma
  }

  def apply(mode: UInt, debug: Bool, pmp: Vec[PMPEntry], pma: Vec[PMPEntry]): Unit = {
    this.keyIDen := false.B
    this.cmode := true.B
    this.mode := mode
    this.debug := debug
    this.pmp := pmp
    this.pma := pma
  }
}

class PMPCheckIO(lgMaxSize: Int, hasShadowStackAccess: Boolean = false)(implicit p: Parameters) extends PMPBundle {
  val check_env = Input(new PMPCheckerEnv())
  val req = Flipped(Valid(new PMPReqBundle(lgMaxSize, hasShadowStackAccess))) // usage: assign the valid to fire signal
  val resp = new PMPRespBundle()

  def apply(keyIDen: Bool, cmode: Bool, mode: UInt, debug: Bool, pmp: Vec[PMPEntry], pma: Vec[PMPEntry], req: Valid[PMPReqBundle]) = {
    check_env.apply(keyIDen, cmode, mode, debug, pmp, pma)
    this.req := req
    resp
  }

  def apply(cmode: Bool, mode: UInt, debug: Bool, pmp: Vec[PMPEntry], pma: Vec[PMPEntry], req: Valid[PMPReqBundle]) = {
    check_env.apply(cmode, mode, debug, pmp, pma)
    this.req := req
    resp
  }

  def apply(mode: UInt, debug: Bool, pmp: Vec[PMPEntry], pma: Vec[PMPEntry], req: Valid[PMPReqBundle]) = {
    check_env.apply(mode, debug, pmp, pma)
    this.req := req
    resp
  }

  def req_apply(valid: Bool, addr: UInt): Unit = {
    this.req.valid := valid
    this.req.bits.apply(addr)
  }

  def apply(mode: UInt, debug: Bool, pmp: Vec[PMPEntry], pma: Vec[PMPEntry], valid: Bool, addr: UInt) = {
    check_env.apply(mode, debug, pmp, pma)
    req_apply(valid, addr)
    resp
  }
}

class PMPCheckv2IO(lgMaxSize: Int)(implicit p: Parameters) extends PMPBundle {
  val check_env = Input(new PMPCheckerEnv())
  val req = Flipped(Valid(new PMPReqBundle(lgMaxSize))) // usage: assign the valid to fire signal
  val resp = Output(new PMPConfig())

  def apply(cmode: Bool, mode: UInt, debug: Bool, pmp: Vec[PMPEntry], pma: Vec[PMPEntry], valid: Bool, addr: UInt) = {
    check_env.apply(cmode, mode, debug, pmp, pma)
    req_apply(valid, addr)
    resp
  }

  def apply(mode: UInt, debug: Bool, pmp: Vec[PMPEntry], pma: Vec[PMPEntry], req: Valid[PMPReqBundle]) = {
    check_env.apply(mode, debug, pmp, pma)
    this.req := req
    resp
  }

  def req_apply(valid: Bool, addr: UInt): Unit = {
    this.req.valid := valid
    this.req.bits.apply(addr)
  }

  def apply(mode: UInt, debug: Bool, pmp: Vec[PMPEntry], pma: Vec[PMPEntry], valid: Bool, addr: UInt) = {
    check_env.apply(mode, debug, pmp, pma)
    req_apply(valid, addr)
    resp
  }
}

class PMPChecker
(
  lgMaxSize: Int = 3,
  sameCycle: Boolean = false,
  leaveHitMux: Boolean = false,
  pmpUsed: Boolean = true,
  hasShadowStackAccess: Boolean = false
)(implicit p: Parameters) extends PMPModule
  with PMPCheckMethod
  with PMACheckMethod
{
  require(!(leaveHitMux && sameCycle))
  val io = IO(new PMPCheckIO(lgMaxSize, hasShadowStackAccess))

  val req = io.req.bits

  /* The KeyIDBits is used for memary encrypt, as part of address MSB,
   * so (PMPKeyIDBits > 0) usually set with HasMEMencryption = true.
   *
   * Example:
   * PAddrBits=48 & PMPKeyIDBits=5
   * [47,46,45,44,43, 42,41,.......,1,0]
   * {----KeyID----} {----RealPAddr----}
   *
   * The nonzero keyID is binding with Enclave/CVM(cmode=1) to select different memary encrypt key,
   * and the OS/VMM/APP/VM(cmode=0) can only use zero as KeyID.
   *
   * So only the RealPAddr need PMP&PMA check.
   */

  val check_addr = Mux(io.check_env.keyIDen, req.addr(PMPAddrBits-PMPKeyIDBits-1, 0), req.addr)
  val mml  = io.check_env.epmpCSR.map(_.mml).getOrElse(false.B)
  val mmwp = io.check_env.epmpCSR.map(_.mmwp).getOrElse(false.B)
  val res_pmp = pmp_match_res(leaveHitMux, io.req.valid)(check_addr, req.size, io.check_env.pmp, io.check_env.mode, io.check_env.debug, lgMaxSize, mml, mmwp, req.cmd)
  val res_pma = pma_match_res(leaveHitMux, io.req.valid)(check_addr, req.size, io.check_env.pma, io.check_env.mode, io.check_env.debug, lgMaxSize)

  val cmd = if(leaveHitMux) RegEnable(req.cmd, io.req.valid) else req.cmd
  val isShadowStackAccess = req.isShadowStackAccess.map { access =>
    if (leaveHitMux) RegEnable(access, io.req.valid) else access
  }
  val resp_pmp = pmp_check(cmd, res_pmp.cfg, isShadowStackAccess)
  val resp_pma = pma_check(cmd, res_pma.cfg)

  def keyid_check(leaveHitMux: Boolean = false, valid: Bool = true.B, addr: UInt) = {
    val resp = Wire(new PMPRespBundle)
    val keyid_nz = if (PMPKeyIDBits > 0) addr(PMPAddrBits-1, PMPAddrBits-PMPKeyIDBits) =/= 0.U else false.B
    resp.ld := keyid_nz && !io.check_env.cmode && (io.check_env.mode < 3.U) && io.check_env.keyIDen
    resp.st := keyid_nz && !io.check_env.cmode && (io.check_env.mode < 3.U) && io.check_env.keyIDen
    resp.instr := keyid_nz && !io.check_env.cmode && (io.check_env.mode < 3.U) && io.check_env.keyIDen
    resp.mmio := false.B
    resp.atomic := false.B
    if (leaveHitMux) {
      RegEnable(resp, valid)
    } else {
      resp
    }
  }

  val resp_keyid = keyid_check(leaveHitMux, io.req.valid, req.addr)

  val resp = if (pmpUsed) (resp_pmp | resp_pma | resp_keyid) else (resp_pma | resp_keyid)
  // TraceRTL raises access faults from the trace only.
  if (p(DebugOptionsKey).TraceRTLMode) {
    resp.ld     := false.B
    resp.st     := false.B
    resp.instr  := false.B
    resp.atomic := false.B
  }

  if (sameCycle || leaveHitMux) {
    io.resp := resp
  } else {
    io.resp := RegEnable(resp, io.req.valid)
  }
}

/* get config with check */
class PMPCheckerv2
(
  lgMaxSize: Int = 3,
  sameCycle: Boolean = false,
  leaveHitMux: Boolean = false
)(implicit p: Parameters) extends PMPModule
  with PMPCheckMethod
  with PMACheckMethod
{
  require(!(leaveHitMux && sameCycle))
  val io = IO(new PMPCheckv2IO(lgMaxSize))

  val req = io.req.bits

  val res_pmp = pmp_match_res(leaveHitMux, io.req.valid)(req.addr, req.size, io.check_env.pmp, io.check_env.mode, io.check_env.debug, lgMaxSize)
  val res_pma = pma_match_res(leaveHitMux, io.req.valid)(req.addr, req.size, io.check_env.pma, io.check_env.mode, io.check_env.debug, lgMaxSize)

  val resp = and(res_pmp, res_pma)

  if (sameCycle || leaveHitMux) {
    io.resp := resp
  } else {
    io.resp := RegEnable(resp, io.req.valid)
  }

  def and(pmp: PMPEntry, pma: PMPEntry): PMPConfig = {
    val tmp_res = Wire(new PMPConfig)
    tmp_res.l := DontCare
    tmp_res.a := DontCare
    tmp_res.r := pmp.cfg.r && pma.cfg.r
    tmp_res.w := pmp.cfg.w && pma.cfg.w
    tmp_res.x := pmp.cfg.x && pma.cfg.x
    tmp_res.c := pma.cfg.c
    tmp_res.atomic := pma.cfg.atomic
    tmp_res
  }
}
