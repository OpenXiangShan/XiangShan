/***************************************************************************************
* Copyright (c) 2021-2026 Beijing Institute of Open Source Chip (BOSC)
*
* XiangShan is licensed under Mulan PSL v2.
* You can use this software according to the terms and conditions of the Mulan PSL v2.
* You may obtain a copy of Mulan PSL v2 at:
*          http: // license.coscl.org.cn/MulanPSL2
*
* THIS SOFTWARE IS PROVIDED ON AN "AS IS" BASIS, WITHOUT WARRANTIES OF ANY KIND,
* EITHER EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO NON-INFRINGEMENT,
* MERCHANTABILITY OR FIT FOR A PARTICULAR PURPOSE.
*
* See the Mulan PSL v2 for more details.
***************************************************************************************/
package xiangshan.cache.mmu

import org.chipsalliance.cde.config.Parameters
import chisel3._
import chisel3.util._
import xiangshan._
import xiangshan.cache.{HasDCacheParameters, MemoryOpConstants}
import utils._
import xscache.coupledL2.utils.SplittedSRAM
import freechips.rocketchip.diplomacy.{LazyModule, LazyModuleImp}
import freechips.rocketchip.tilelink._
import utility.mbist.MbistPipeline
import xiangshan.backend.fu.{PMPReqBundle, PMPRespBundle}

class MptReqBundle(implicit p: Parameters) extends XSBundle with MPTCacheParam {
  // mpt io interface req and resp, id is not used in ptw
  val reqPA   = UInt(ppnLen.W)
  val id      = UInt(mptSourceWidth.W)
  val mptOnly = Bool() // 1bit control logic for L2TLB
}

class MptTlbRespBundle(implicit p: Parameters) extends XSBundle with MPTCacheParam {
  // L2TB return info to L1
  val mptOnly       = Bool()                  // 1bit control logic for L2TLB
  val accessFault   = Bool()
  // Set when response matching may use SDID but all other MPT metadata is invalid.
  val mptCheckSkipped = Bool()
  val mptPerm       = UInt(3.W)
  val mptLevel      = UInt(mptLevelLenUInt.W) // UInt level
  // Ordinary L0 MPTE permission compression; independent of MPTE.N.
  val permIs32KContinuous = Bool()
  val permIs64KContinuous = Bool()
  val sdid = UInt(sdidLen.W)
  def applyMptc2TlbResp(childBundle: MptRespBundle): Unit = {
    this.accessFault   := childBundle.accessFault
    this.mptCheckSkipped := false.B
    this.mptPerm       := childBundle.mptPerm
    this.permIs32KContinuous := childBundle.permIs32KContinuous
    this.mptLevel      := childBundle.mptLevel
    this.permIs64KContinuous := childBundle.permIs64KContinuous
    this.mptOnly       := childBundle.mptOnly
    this.sdid          := childBundle.sdid
  }
}
class MptRespBundle(implicit p: Parameters) extends MptTlbRespBundle with MPTCacheParam { // mptc
  val id    = UInt(mptSourceWidth.W)
  val reqPA = UInt(ppnLen.W) // in req to out req
}

class MptOutputSwitchBoxIO(implicit p: Parameters) extends MMUIOBaseBundle with MPTCacheParam {
  val mergeArb = Flipped(DecoupledIO(new Bundle() {
    val fault = Input(Bool())
  }))
  val mptIn = DecoupledIO()
  val mptOut = Flipped(ValidIO(new MptRespBundle()))
  val l1TLB = DecoupledIO(new Bundle() {
    val outData    = new MptTlbRespBundle()
    val outMptOnly = Bool()
    val reqPA      = UInt(ppnLen.W)
  })
}
class MptOutputSwitchBox(implicit p: Parameters) extends XSModule with MPTCacheParam {
  // All L2TLB address translations must be combined with the MPT response before returning.
  // Therefore, a small state machine is required to demultiplex control signals.
  // Additionally, the MPT output data needs to be stored in a register.

  val io = IO(new MptOutputSwitchBoxIO())

  val mptOutDataWire = Wire(new MptTlbRespBundle())
  mptOutDataWire.applyMptc2TlbResp(io.mptOut.bits)
  // Reset control state only. Data and its PA stay undefined until a complete response is latched.
  val l1ReturnValid         = RegInit(false.B)
  val l1ReturnSdid          = RegInit(0.U(sdidLen.W))
  val l1ReturnMptOnly       = RegInit(false.B)
  val l1ReturnAcksMergeArb  = RegInit(false.B)
  val l1ReturnData          = Reg(new MptTlbRespBundle())
  val l1ReturnReqPA         = Reg(UInt(ppnLen.W))
  val mptEn = io.csr.mmpt.mode =/= 0.U

  val flush = io.sfence.valid || io.csr.satp.changed || io.csr.vsatp.changed || io.csr.hgatp.changed ||
    io.csr.priv.virtChanged || io.csr.mmpt.changed

  io.l1TLB.bits.outData      := l1ReturnData
  io.l1TLB.bits.outData.sdid := l1ReturnSdid
  io.l1TLB.bits.outMptOnly   := l1ReturnMptOnly
  io.l1TLB.bits.reqPA        := l1ReturnReqPA

  object MptSwitchState extends ChiselEnum {
    val s_accept, s_wait_mpt, s_wait_l1 = Value
  }
  import MptSwitchState._
  val curState  = RegInit(s_accept)
  val nextState = WireDefault(curState)
  when(flush) {
    curState := s_accept
  }.otherwise {
    curState := nextState // 2 proc FSM
  }

  // fsm start
  io.mergeArb.ready := false.B
  io.mptIn.valid    := false.B
  io.l1TLB.valid    := false.B
  switch(curState) {
    is(s_accept) {
      when(io.mptOut.valid && io.mptOut.bits.mptOnly && !flush) {
        // mpt valid without merge arb first implies that it is mpt only request.try change later
        io.l1TLB.valid := true.B
        io.l1TLB.bits.outData := mptOutDataWire
        io.l1TLB.bits.outMptOnly := true.B
        io.l1TLB.bits.reqPA := io.mptOut.bits.reqPA
        when(!io.l1TLB.ready) {
          l1ReturnValid := true.B
          l1ReturnData := mptOutDataWire
          l1ReturnSdid := mptOutDataWire.sdid
          l1ReturnMptOnly := true.B
          l1ReturnReqPA := io.mptOut.bits.reqPA
          l1ReturnAcksMergeArb := false.B
          nextState := s_wait_l1
        }
      }.elsewhen(io.mergeArb.valid && !flush) {
        when(io.mergeArb.bits.fault || !mptEn) {
          val outData = io.l1TLB.bits.outData
          outData.sdid := Mux(io.mergeArb.bits.fault && mptEn, io.csr.mmpt.sdid, l1ReturnSdid)
          outData.mptOnly := false.B
          // MPT has no valid result on this path, including when MMPT is disabled.
          outData.mptCheckSkipped := true.B
          io.l1TLB.valid := true.B
          io.mergeArb.ready := io.l1TLB.ready
        }.otherwise {
          io.mptIn.valid := true.B
          when(io.mptIn.ready) {
            nextState := s_wait_mpt
          }
        }
      }
    }

    is(s_wait_mpt) { // delay+1+mptclk
      when(io.mptOut.valid && !flush) {
        when(io.mptOut.bits.mptOnly) {
          assert(false.B, "unexpected MPT-only response while waiting for a PTW MPT result")
        }.otherwise {
          io.l1TLB.valid := true.B
          io.l1TLB.bits.outData := mptOutDataWire
          when(io.l1TLB.ready) {
            io.mergeArb.ready := true.B
            nextState := s_accept
          }.otherwise {
            l1ReturnValid := true.B
            l1ReturnData := mptOutDataWire
            l1ReturnSdid := mptOutDataWire.sdid
            l1ReturnMptOnly := false.B
            l1ReturnAcksMergeArb := true.B
            nextState := s_wait_l1
          }
        }
      }
    }

    is(s_wait_l1) {
      when(l1ReturnValid && !flush) {
        io.l1TLB.valid := true.B
        when(io.l1TLB.ready) {
          io.mergeArb.ready := l1ReturnAcksMergeArb
          l1ReturnValid := false.B
          l1ReturnSdid := 0.U
          l1ReturnMptOnly := false.B
          l1ReturnAcksMergeArb := false.B
          nextState := s_accept
        }
      }
    }
  }
  // Discard in-flight work without a handshake on the flush cycle.
  when(flush) {
    io.mergeArb.ready := false.B
    io.mptIn.valid := false.B
    io.l1TLB.valid := false.B
    l1ReturnValid := false.B
    l1ReturnSdid := 0.U
    l1ReturnMptOnly := false.B
    l1ReturnAcksMergeArb := false.B
  }
  assert(
    !(!flush && io.mptOut.valid && io.mptOut.bits.mptOnly && curState === s_wait_mpt),
    "unexpected MPT-only response while waiting for a PTW MPT result"
  )
  assert(
    !(!flush && io.mptOut.valid && curState === s_wait_l1),
    "unexpected MPT response while returning a completed response to L1 TLB"
  )
  assert(
    curState =/= s_wait_l1 || l1ReturnValid || flush,
    "missing latched response while waiting for L1 TLB"
  )
  assert(
    !(io.l1TLB.valid && io.l1TLB.bits.outData.mptCheckSkipped && io.l1TLB.bits.outData.mptOnly),
    "MPT-only response cannot skip MPT metadata"
  )
  // fsm end
}

class PLRUOH(logWays: Int, isTop: Boolean = true) extends Module {
  val wayNum = 1 << logWays
  val io = IO(new Bundle {
    val access   = Flipped(ValidIO(UInt(wayNum.W)))
    val replace  = Output(UInt(wayNum.W))
    val upperCom = Option.when(!isTop)(Output(Bool()))
  })
  if (logWays == 0) {
    io.replace := 1.U // OH 1 is b0

  } else if (logWays == 1) { // delay 1 gate
    val changed = io.access.bits(1) || io.access.bits(0)
    // 01 will let state points to right 10 to left entry, 00 will disable state input,if input freezes,
    // i.e. same access value with valid for more than 1 clk, the state will not change, great
    if (!isTop) { io.upperCom.get := changed }
    val state = RegEnable(io.access.bits(0), false.B, io.access.valid && changed)
    // OH last bit indicates the next state 01 state 1, 10 state 0
    io.replace := Cat(state, ~state) // replace state 1 : 10, state 0 01 opposite of the direction iof input
  } else {
    val top      = wayNum
    val mid      = 1 << (logWays - 1)
    val plruleft = Module(new PLRUOH(logWays - 1, false)) // gen left and right entry
    plruleft.io.access.bits  := io.access.bits(top - 1, mid)
    plruleft.io.access.valid := io.access.valid

    val plruright = Module(new PLRUOH(logWays - 1, false))
    plruright.io.access.bits  := io.access.bits(mid - 1, 0)
    plruright.io.access.valid := io.access.valid

    val changed = plruleft.io.upperCom.get || plruright.io.upperCom.get
    val state =
      RegEnable(
        plruright.io.upperCom.get,
        false.B,
        io.access.valid && changed
      ) // OH last bit indicates the next state 01 state 1, 10 state 0
    if (!isTop) { io.upperCom.get := changed }
    val leftreplace  = Fill(plruleft.wayNum, state) & plruleft.io.replace
    val rightreplace = Fill(plruleft.wayNum, !state) & plruright.io.replace // replace state 1 : 10, state 0 01
    io.replace := Cat(leftreplace, rightreplace)
  }
}
class PLRUOHSet(setsLog2: Int, logWays: Int) extends Module {
  val wayNum = 1 << logWays
  val setNum = 1 << setsLog2
  val io = IO(new Bundle {
    val access  = Flipped(ValidIO(UInt(wayNum.W)))
    val replace = Output(UInt(wayNum.W))
    val idx     = Input(UInt(setsLog2.W))
  })

  val plruSet     = Array.fill(setNum)(Module(new PLRUOH(logWays)).io)
  val outputArray = Wire(Vec(setNum, UInt(wayNum.W)))
  val hitArray    = Wire(Vec(setNum, Bool()))

  for (i <- 0 until setNum) {
    val Idxhit = i.U === io.idx
    hitArray(i)             := Idxhit
    plruSet(i).access.bits  := io.access.bits
    plruSet(i).access.valid := io.access.valid & Idxhit
    outputArray(i)          := plruSet(i).replace
  }
  io.replace := Mux1H(hitArray, outputArray) // better readablity, select replace based on hit idx
}

class MptData(implicit p: Parameters) extends XSBundle with MPTCacheParam {
  val data = UInt(perms16Len.W)
  def apply(data: UInt): Unit = this.data := data // zero extended
  // MptData holds MPTE[55:8], so the implemented low ppnLen bits of
  // MPTE.PPN[53:10] are data[ppnLen + 1:2].
  def getPPN: UInt = this.data(ppnLen + 1, 2)
  def getAddr(offset: UInt): UInt = Cat(this.getPPN, Cat(offset, 0.U(3.W))) // 2|3 byte = 64bit
  def extractPerm(select: UInt): (UInt) = (this.data >> (select * 3.U))(2, 0) // extract XWR using 4bit offset
  // cal start end and extract
}

class MptEntry(implicit p: Parameters) extends XSBundle with MPTCacheParam {
  val N    = Bool()
  val data = new MptData()
  val g    = UInt(4.W)
  val L    = Bool()
  val V    = Bool()
  def apply(sMEMResp: UInt): Unit = {
    this.V := sMEMResp(0)
    this.L := sMEMResp(1)
    this.N := sMEMResp(2)
    this.g := sMEMResp(15, 12)
    this.data.apply(sMEMResp(55, 8))
  }
  def isValid: Bool =
    this.V

  def isLeaf: Bool =
    this.L

  def getAddr(offset: UInt): UInt =
    this.data.getAddr(offset)
}

class MptCacheTag(tagLen: Int, isSp: Boolean = false)(implicit p: Parameters) extends XSBundle with MPTCacheParam {
  val tag   = UInt(tagLen.W)
  val sdid = UInt(sdidLen.W)
  val level = Option.when(isSp)(UInt((mptLevelLenOH - 1).W)) // sp can not be l0
  val n = Option.when(isSp)(Bool())
  def hit(ppn: UInt): Bool =
    tag === ppn(ppnLen - 1, ppnLen - tagLen) // tag = 5, (47,43)
  def hitSdid(sdid: UInt): Bool =
    this.sdid === sdid
  def hitSp(ppn: UInt): Bool = {
    def prefixHit(width: Int): Bool =
      this.tag(tagLen - 1, tagLen - width) === ppn(ppnLen - 1, ppnLen - width)

    val normalHit = Mux1H(Seq(
      this.level.get(2) -> prefixHit(mptL3TagLen),
      this.level.get(1) -> prefixHit(mptL2TagLen),
      this.level.get(0) -> prefixHit(mptL1TagLen)
    ))
    val napotHit = Mux1H(Seq(
      this.level.get(2) -> prefixHit(mptL3TagLen + mptNapotExtraTagLen),
      this.level.get(1) -> prefixHit(mptL2TagLen + mptNapotExtraTagLen),
      this.level.get(0) -> prefixHit(mptL1TagLen + mptNapotExtraTagLen)
    )) // it is a tuple scala> 1 -> 2 res0: (Int, Int) = (1,2)
    Mux(this.n.get, napotHit, normalHit)
  }
}
class MptCacheData(isPerms: Boolean = false)(implicit p: Parameters) extends XSBundle with MPTCacheParam {
  val data = if (isPerms) UInt(perms16Len.W) else UInt(ppnLen.W) // 36.W
  def extractPerm(select: UInt): (UInt) = { // extract XWR using 4bit offset
    // cal start end and extract
    require(isPerms, "extractPerm is only valid when isPerms is true")
    (this.data >> (select * 3.U))(2,0)
    // not quite sure what kind of crap will be synthesized. I meant it to be a binary mux
  }
}

class MptCacheL0(implicit p: Parameters) extends XSBundle with MPTCacheParam {
  val cacheData = new MptCacheData(isPerms = true)
  val tag       = UInt(mptL0TagLen.W)
}

class MptCacheReq(implicit p: Parameters) extends XSBundle with MPTCacheParam {
  val mptOnly = Bool()
  val reqPA   = UInt(ppnLen.W)
  val source  = UInt(mptSourceWidth.W)
  val sdid    = UInt(sdidLen.W)
}

// create pipe with reset
class MPTPipe(implicit p: Parameters) extends MptCacheReq {
  val dataValid  = Bool()
  val flushPA = Bool()
  val flushSdid  = Bool()

  def applySplitData(MPTPipeControl: MPTPipeControl, MPTPipeData: MPTPipeData): Unit = {
    this.dataValid  := MPTPipeControl.dataValid
    this.flushPA := MPTPipeControl.flushPA
    this.flushSdid  := MPTPipeControl.flushSdid
    this.mptOnly    := MPTPipeControl.mptOnly
    this.reqPA      := MPTPipeData.reqPA
    this.source     := MPTPipeData.source
    this.sdid       := MPTPipeData.sdid
  }

  def createSplitData(): (MPTPipeControl, MPTPipeData) = {
    val mptPipeControl = Wire(new MPTPipeControl) // evil defination of hardware type :-(
    val mptPipeData    = Wire(new MPTPipeData)
    mptPipeData.reqPA  := this.reqPA
    mptPipeData.source := this.source
    mptPipeData.sdid   := this.sdid

    mptPipeControl.dataValid  := this.dataValid
    mptPipeControl.flushPA := this.flushPA
    mptPipeControl.flushSdid  := this.flushSdid
    mptPipeControl.mptOnly    := this.mptOnly
    (mptPipeControl, mptPipeData)
  }
}

class MPTPipeControl(implicit p: Parameters) extends XSBundle with MPTCacheParam {
  val dataValid  = Bool()
  val flushPA = Bool()
  val flushSdid  = Bool()
  val mptOnly    = Bool()
  def applyPipeData(mptPipe: MPTPipe): Unit = {
    this.dataValid  := mptPipe.dataValid
    this.flushPA := mptPipe.flushPA
    this.flushSdid  := mptPipe.flushSdid
    this.mptOnly    := mptPipe.mptOnly
  }
}

class MPTPipeData(implicit p: Parameters) extends XSBundle with MPTCacheParam {
  val reqPA  = UInt(ppnLen.W)
  val source = UInt(mptSourceWidth.W)
  val sdid   = UInt(sdidLen.W)
  def applyPipeData(MPTPipe: MPTPipe): Unit = {
    this.reqPA  := MPTPipe.reqPA
    this.source := MPTPipe.source
    this.sdid   := MPTPipe.sdid
  }
}

object MPTPipeWithReset {
  def apply(
      enqValid: Bool,
      enqBits: MPTPipe,
      reset: Bool,
  ): MPTPipe = {
      val (mptPipeControlIn, mptPipeDataIn) = enqBits.createSplitData() // split input as data and control
      val mptPipeData = RegEnable(mptPipeDataIn, (mptPipeControlIn.dataValid || mptPipeControlIn.flushPA || mptPipeControlIn.flushSdid) && enqValid)
      // data has no reset
      val mptPipeControl = RegEnable(mptPipeControlIn, 0.U.asTypeOf(mptPipeControlIn), enqValid) // control has reset
      val b              = Wire(chiselTypeOf(enqBits))
      // Kill ordinary in-flight requests on context-changing flush, but keep
      // fence cache invalidation requests alive.
      when(reset) {
        mptPipeControl.dataValid := false.B
        mptPipeControl.mptOnly   := false.B
      }
      b.applySplitData(mptPipeControl, mptPipeData) // merge pipe control and data signal
      b
  }
}

class RefillBundle(implicit p: Parameters) extends XSBundle with MPTCacheParam {
  val level      = UInt(mptLevelLenOH.W)
  val pa         = UInt((PAddrBits - mptOff).W)
  val refillData = new MptData()
  val isAf       = Bool()
  val isLeafMpte = Bool() // is leaf? decide what cache is refilled
  // Internal MPT-cache metadata.  The TLB only receives the effective level.
  val mpteNapot  = Bool()
  def useNapot: Bool = mpteNapot && !isAf
}
class MPTCacheIO(implicit p: Parameters) extends MMUIOBaseBundle with MPTCacheParam {
  val req = Flipped(DecoupledIO(new MptCacheReq()))

  val respHit = ValidIO(new Bundle { // source is waiting for cache to resp
    val accessFault      = Bool()
    val perm             = UInt(3.W)
    val permIs32KContinuous = Bool()
    val permIs64KContinuous = Bool()
    val source           = UInt(mptSourceWidth.W)
    val mptLevel         = UInt(log2Up(mptLevelLenOH).W)
    val mptOnly          = Bool()
    val reqPA            = UInt(ppnLen.W)
    val sdid             = UInt(sdidLen.W)
  })

  val respMiss = DecoupledIO(new Bundle {
    val hitLevel = UInt(mptLevelLenOH.W)
    val ppn      = UInt(ppnLen.W) // minsize is 4k,dont need 12bits offset
    val source   = UInt(mptSourceWidth.W)
    val pa       = UInt(ppnLen.W)
    val mptOnly  = Bool()
    val sdid     = UInt(sdidLen.W)
  })

  val refill = Flipped(ValidIO(new RefillBundle()))

}

class MPTCache(implicit p: Parameters) extends XSModule with MPTCacheParam {
  val io = IO(new MPTCacheIO)
  // mfence signal
  val mfencevalid    = io.sfence.valid && io.sfence.bits.mfence.get
  val rs1IsX0        = io.sfence.bits.rs1
  val rs2IsX0        = io.sfence.bits.rs2
  val mfenceHasPA    = mfencevalid && !rs1IsX0
  val mfenceHasSDID  = mfencevalid && !rs2IsX0
  val mfenceFenceAll = mfencevalid && rs1IsX0 && rs2IsX0
  val fenceSDIDReg    = io.sfence.bits.id(sdidLen - 1, 0)
  val flushPipe = io.sfence.valid || io.csr.satp.changed || io.csr.vsatp.changed || io.csr.hgatp.changed ||
    io.csr.priv.virtChanged || io.csr.mmpt.changed
  // This MPT design supports partial cache flushing by PA. When flushing, in addition to leaf nodes, intermediate nodes are also invalidated.

  val pipeFlowEn = Wire(Bool())
  val refilling     = Wire(Bool())
  val refillCounter = RegInit(0.U(4.W))
  when(io.refill.valid) { // && ! io.refill.bits.isAf) { // refill valid and not access fault
    refillCounter := "b1000".U
  }.elsewhen(io.sfence.valid) {
    refillCounter := 0.U
  }.otherwise {
    refillCounter := refillCounter >> 1.U
  }

  refilling := refillCounter > 0.U // is refiill state when counter ! = 0 for 4 rounds
  val respHitRegTmp = Wire(Bool()) // resphitreg is defined later
  pipeFlowEn := (io.respMiss.ready || respHitRegTmp) || refilling || io.sfence.valid
  // during the sfence valid, the pipe is flushed. pipe is empty and can recieve the fence req(if there is one)
  // Without respHitReg, if the final stage hits and stalls,
  // the hit control signal will get stuck at a high level, causing the entire MMU to fail.
  // Switch the pipeline input based on whether it is an mfence-PA operation or a refill operation.
  val fenceInputs = Wire(new MPTPipe)
  fenceInputs.reqPA      := io.sfence.bits.addr(47, 12)
  fenceInputs.source     := io.req.bits.source
  fenceInputs.dataValid  := false.B
  fenceInputs.flushPA := mfenceHasPA
  fenceInputs.mptOnly    := false.B
  fenceInputs.flushSdid  := mfenceHasSDID
  fenceInputs.sdid       := fenceSDIDReg

  val ioInputs = Wire(new MPTPipe)
  ioInputs.reqPA      := io.req.bits.reqPA
  ioInputs.source     := io.req.bits.source
  ioInputs.dataValid  := io.req.fire
  ioInputs.flushPA := false.B
  ioInputs.mptOnly    := io.req.bits.mptOnly
  ioInputs.flushSdid  := false.B
  ioInputs.sdid       := io.csr.mmpt.sdid

  val pipeInputs = Wire(new MPTPipe)

  // mmpt.changed also flush the pipe, apart from sfence.valid.
  // req stage will not reset during fence, as it needs to receive FenceInputs
  val stageReq = MPTPipeWithReset(pipeFlowEn, pipeInputs, flushPipe)
  val stageDelayin = stageReq
  val stageDelay = MPTPipeWithReset(pipeFlowEn, stageDelayin, flushPipe)
  val stageCheckin = stageDelay
  val stageCheck = MPTPipeWithReset(pipeFlowEn, stageCheckin, flushPipe)
  val stageRespin = stageCheck
  val stageResp = MPTPipeWithReset(pipeFlowEn, stageRespin, flushPipe)

  // priority
  // 1. fence PA
  // 2. refill and last stage valid
  // 3. normal request

  pipeInputs := Mux(io.sfence.valid, fenceInputs, Mux(refilling && stageResp.dataValid, stageResp, ioInputs))

  // A lookup accepted behind this fence would sample L0 valid bits before the fence clears them.
  io.req.ready := ((io.respMiss.ready && !refilling) || (refilling && !stageResp.dataValid)) &&
    !mfencevalid && !(stageReq.flushPA || stageReq.flushSdid)
  // init cache tag
  val l3Tag   = Reg(Vec(l3Size, new MptCacheTag(tagLen = mptL3TagLen)))
  val l3Valid = RegInit(Vec(l3Size, Bool()), 0.U.asTypeOf(Vec(l3Size, Bool())))

  val l2Tag   = Reg(Vec(l2Size, new MptCacheTag(tagLen = mptL2TagLen)))
  val l2Valid = RegInit(Vec(l2Size, Bool()), 0.U.asTypeOf(Vec(l2Size, Bool())))

  val l1Tag   = Reg(Vec(l1Size, new MptCacheTag(tagLen = mptL1TagLen)))
  val l1Valid = RegInit(Vec(l1Size, Bool()), 0.U.asTypeOf(Vec(l1Size, Bool())))

  val spTag   = Reg(Vec(spSize, new MptCacheTag(tagLen = mptspTagLen, isSp = true)))
  val spValid = RegInit(Vec(spSize, Bool()), 0.U.asTypeOf(Vec(spSize, Bool())))

  val l3Data = Reg(Vec(l3Size, new MptCacheData()))
  val l2Data = Reg(Vec(l2Size, new MptCacheData()))
  val l1Data = Reg(Vec(l1Size, new MptCacheData()))
  val spData = Reg(Vec(spSize, new MptCacheData(isPerms = true)))
  val l0Data = Module(new SplittedSRAM(
    new MptCacheL0(),
    set = l0nSets,
    way = l0nWays,
    setSplit = 1,
    waySplit = 2,
    dataSplit = 1,
    singlePort = sramSinglePort,
    readMCP2 = false,
    hasMbist = hasMbist,
    hasSramCtl = hasSramCtl
  )) // 1clk delay from req to resp
  val l0Valid = RegInit(Vec(l0nSets, Vec(l0nWays, Bool())), 0.U.asTypeOf(Vec(l0nSets, Vec(l0nWays, Bool()))))
  val l0Sdid = RegInit(
    Vec(l0nSets, Vec(l0nWays, UInt(sdidLen.W))),
    0.U.asTypeOf(Vec(l0nSets, Vec(l0nWays, UInt(sdidLen.W))))
  )

  val mptCacheL3Replace = Module(new PLRUOH(logWays = log2Up(l3Size))).io
  val mptCacheL2Replace = Module(new PLRUOH(logWays = log2Up(l2Size))).io
  val mptCacheL1Replace = Module(new PLRUOH(logWays = log2Up(l1Size))).io
  val MptCacheL0Replace = Module(new PLRUOHSet(setsLog2 = log2Up(l0nSets), logWays = log2Up(l0nWays))).io
  val mptCacheSpReplace = Module(new PLRUOH(logWays = log2Up(spSize))).io
  // alloc replacement policy,use PLRU with Onehot in/out

  val (l3Hit, l3hitPPN) = {
    // val hitVecTemp = l3Tag.zip(l3Valid).map { case (x, v) =>
    //   x.hitSdidPpn(stageReq.reqPA, stageReq.sdid) && v
    // } // hit when valid and tag equal stagereq
    val hitVecHitPA = l3Tag.zip(l3Valid).map { case (x, v) =>
      x.hit(stageReq.reqPA) && v
    }
    val hitVecHitSDID = l3Tag.zip(l3Valid).map { case (x, v) =>
      x.hitSdid(stageReq.sdid) && v
    }
    val hitVecTemp = hitVecHitPA.zip(hitVecHitSDID).map {case (a, b) =>
      a && b
    }
    switch(Cat(stageReq.flushPA, stageReq.flushSdid).asUInt) {
      is("b11".U) {
        hitVecTemp.zip(l3Valid).map { case (x, v) =>
          when(x)(v := false.B)
        }
      }
      is("b01".U) {
        hitVecHitSDID.zip(l3Valid).map { case (x, v) =>
          when(x)(v := false.B)
        }
      }
      is("b10".U) {
        hitVecHitPA.zip(l3Valid).map { case (x, v) =>
          when(x)(v := false.B)
        }
      }
      is("b00".U) {
        //NOP
      }
    }
    val hitVec = RegEnable(VecInit(hitVecTemp), stageReq.dataValid)
    // ready at stage check, use datavalid instead of stageReq.valid
    val hitData = RegEnable(Mux1H(hitVecTemp, l3Data), stageReq.dataValid)
    // we can use onehot mux, should be faster.
    val hit =RegEnable(hitVecTemp.reduce(_ || _), stageReq.dataValid)
    // 1 bit hit, avaliable at stage delay after 2 or gates
    mptCacheL3Replace.access.bits := hitVec.asUInt
    // assign hitVec to plru to update plru state, miss(hitVec = h0) will not change the plru state
    mptCacheL3Replace.access.valid := stageDelay.dataValid // ready at stage check
    (hit, hitData)
  }

  val (l2Hit, l2hitPPN) = {
     val hitVecHitPA = l2Tag.zip(l2Valid).map { case (x, v) =>
      x.hit(stageReq.reqPA) && v
    }
    val hitVecHitSDID = l2Tag.zip(l2Valid).map { case (x, v) =>
      x.hitSdid(stageReq.sdid) && v
    }
    val hitVecTemp = hitVecHitPA.zip(hitVecHitSDID).map {case (a, b) =>
      a && b
    }
    switch(Cat(stageReq.flushPA, stageReq.flushSdid).asUInt) {
      is("b11".U) {
        hitVecTemp.zip(l2Valid).map { case (x, v) =>
          when(x)(v := false.B)
        }
      }
      is("b01".U) {
        hitVecHitSDID.zip(l2Valid).map { case (x, v) =>
          when(x)(v := false.B)
        }
      }
      is("b10".U) {
        hitVecHitPA.zip(l2Valid).map { case (x, v) =>
          when(x)(v := false.B)
        }
      }
      is("b00".U) {
        //NOP
      }
    }
    val hitVec = RegEnable(VecInit(hitVecTemp), stageReq.dataValid) // ready at stage check
    val hitData = RegEnable(Mux1H(hitVecTemp, l2Data), stageReq.dataValid)
    // we can use onehot mux, should be faster.
    val hit = RegEnable(hitVecTemp.reduce(_ || _), stageReq.dataValid)
    // 1 bit hit, avaliable at stage delay after 2 or gates
    mptCacheL2Replace.access.bits := hitVec.asUInt
    // assign hitVec to plru to update plru state, miss(hitVec = h0) will not change the plru state
    mptCacheL2Replace.access.valid := stageDelay.dataValid // ready at stage check
    (hit, hitData)
  }

  val (l1Hit, l1hitPPN) = {
     val hitVecHitPA = l1Tag.zip(l1Valid).map { case (x, v) =>
      x.hit(stageReq.reqPA) && v
    }
    val hitVecHitSDID = l1Tag.zip(l1Valid).map { case (x, v) =>
      x.hitSdid(stageReq.sdid) && v
    }
    val hitVecTemp = hitVecHitPA.zip(hitVecHitSDID).map {case (a, b) =>
      a && b
    }
    switch(Cat(stageReq.flushPA, stageReq.flushSdid).asUInt) {
      is("b11".U) {
        hitVecTemp.zip(l1Valid).map { case (x, v) =>
          when(x)(v := false.B)
        }
      }
      is("b01".U) {
        hitVecHitSDID.zip(l1Valid).map { case (x, v) =>
          when(x)(v := false.B)
        }
      }
      is("b10".U) {
        hitVecHitPA.zip(l1Valid).map { case (x, v) =>
          when(x)(v := false.B)
        }
      }
      is("b00".U) {
        //NOP
      }
    }
    val hitVec = RegEnable(VecInit(hitVecTemp), stageReq.dataValid) // ready at stage check
    val hitData = RegEnable(Mux1H(hitVecTemp, l1Data), stageReq.dataValid)
    // we can use onehot mux, should be faster.
    val hit = RegEnable(hitVecTemp.reduce(_ || _), stageReq.dataValid)
    // 1 bit hit, avaliable at stage delay after 2 or gates

    mptCacheL1Replace.access.bits := hitVec.asUInt
    // assign hitVec to plru to update plru state, miss(hitVec = h0) will not change the plru state
    mptCacheL1Replace.access.valid := stageDelay.dataValid // ready at stage check
    (hit, hitData)

  }
  // // // // // // gen addr hit(l3-l1) at stage check // // // // // //
  val missLevel = Mux(io.csr.mmpt.mode === 2.U, "b1000".U, "b0100".U)
    // enablesmmpt52 = true, 0 delay since io.csr.mmpt.mode will not change during cache read
  val hitAddrLevelTemp = Mux(l1Hit, "b0001".U, Mux(l2Hit, "b0010".U, Mux(l3Hit, "b0100".U, missLevel)))
  val hitAddrDataTemp = Mux(l1Hit, l1hitPPN.data, Mux(l2Hit, l2hitPPN.data,
    Mux(l3Hit, l3hitPPN.data, io.csr.mmpt.ppn(ppnLen - 1, 0))))
  val hitAddrData  = RegEnable(hitAddrDataTemp, stageDelay.dataValid)
  val hitAddrLevel = RegEnable(hitAddrLevelTemp, stageDelay.dataValid)

  // // // // // // // // // // // // // /

  val (l0Hit, l0HitPerms, l0PermIs32KContinuous, l0PermIs64KContinuous) = {
    val idx = geL0Set(pipeInputs.reqPA) //

    l0Data.io.r.req.bits.apply(setIdx = idx) // .. 0 delay stagereq reg get valid at the same time
    l0Data.io.r.req.valid := pipeInputs.dataValid || pipeInputs.flushPA // read and write at the same time will not cause error, but read is invalid

    val reqSet = geL0Set(stageReq.reqPA)
    val captureResp = (stageReq.dataValid || stageReq.flushPA) && pipeFlowEn
    val l0validReg = RegEnable(l0Valid(reqSet), 0.U.asTypeOf(Vec(l0nWays, Bool())), captureResp)
    when(mfenceFenceAll) {
      l0validReg := 0.U.asTypeOf(Vec(l0nWays, Bool()))
    }
    // Capture SDID alongside the SRAM response for the same request and set.
    val setSdid = RegEnable(l0Sdid(reqSet), captureResp)
    val dataResp = RegEnable(l0Data.io.r.resp.data, captureResp)
    // data avaliable at stage delay
    val setTag  = dataResp.map(_.tag)
    val setData = dataResp.map(_.cacheData) // 4 entry+tag
    // some wire

    // MfencePA
    val reqTag = stageDelay.reqPA(ppnLen - 1, ppnLen - mptL0TagLen)
    val hitVecHitPA = setTag.zip(l0validReg).map { case (x, v) =>
      (x === reqTag) && v
    }
    val hitVecHitSDID = setSdid.map(_ === stageDelay.sdid)
    val hitVecTemp = hitVecHitPA.zip(hitVecHitSDID).map {case (a, b) =>
      a && b
    }

    switch(Cat(stageDelay.flushPA, stageDelay.flushSdid).asUInt) {
      is("b11".U) {
        hitVecTemp.zipWithIndex.map { case (x, i) =>
          when(x)(l0Valid(geL0Set(stageDelay.reqPA))(i) := false.B)
        }
      }
      is("b01".U) {
        for (set <- 0 until l0nSets) {
          for (way <- 0 until l0nWays) {
            when(l0Valid(set)(way) && l0Sdid(set)(way) === stageDelay.sdid) {
              l0Valid(set)(way) := false.B
            }
          }
        }
      }
      is("b10".U) {
        hitVecHitPA.zipWithIndex.map { case (x, i) =>
          when(x)(l0Valid(geL0Set(stageDelay.reqPA))(i) := false.B)
        }
      }
      is("b00".U) {
        //NOP
      }
    }
    //
    val hitVec = RegEnable(VecInit(hitVecTemp), stageDelay.dataValid) // valid at stage check
    val hitData = Mux1H(hitVecTemp, setData)
    // we use onehot mux, should be faster than ParallelPriorityMux. delay:log2(4)*2 = 4
    val hitDataReg = RegEnable(hitData, stageDelay.dataValid) // valid at stage check, total delay 11 gates
    val hit = RegEnable(hitVecTemp.reduce(_ || _), stageDelay.dataValid) // 4-> 1 bit hit

    val hitPermsTemp = hitDataReg.extractPerm(stageCheck.reqPA(3, 0)) // always 15:12 delay log2(16)*3 = 12 gates

    MptCacheL0Replace.access.bits := hitVec.asUInt // assign hitVec to plru to update plru state, miss(hitVec = h0) will not change the plru state
    MptCacheL0Replace.access.valid := stageCheck.dataValid // processing at stage check, ready at stage resp
    MptCacheL0Replace.idx          := geL0Set(stageCheck.reqPA)

    val permsAsVec = Wire(Vec(16, UInt(3.W))) // perm xwr bits, total 16 xwrs in one mpte
    for (i <- 0 until 16) {
      permsAsVec(i) := hitDataReg.data(2 + i * 3, i * 3)
    }
    val permsEqual = Wire(Vec(16 - 1, Bool()))
    for (i <- 0 until 16 - 1) {
      permsEqual(i) := permsAsVec(i + 1) === permsAsVec(i)
    } // delay 1XNOR + 2 and gates = 3
    val low8PermsAllEqual  = permsEqual.slice(0, 7).reduce(_ && _)                    // = permsEqual(6,0), delay 3
    val high8PermsAllEqual = permsEqual.slice(8, 15).reduce(_ && _)                   // = permsEqual(14,8)
    val allEqual           = low8PermsAllEqual && high8PermsAllEqual && permsEqual(7) // Delay 2
    val tlbCompress = Mux(stageCheck.reqPA(3, 0) < 8.U, low8PermsAllEqual, high8PermsAllEqual) // delay 3

    (
      hit,
      RegEnable(hitPermsTemp, stageCheck.dataValid),
      RegEnable(tlbCompress, stageCheck.dataValid),
      RegEnable(allEqual, stageCheck.dataValid)
    ) // ready at stage resp,hit reaady at stage check
  }

  // val (sphit,spHitPerms,spPermIsNAPOT,splevel) = {
  val (sphit, spHitPerms, splevel) = {
    val hitVecHitPA = spTag.zip(spValid).map { case (x, v) =>
      x.hitSp(stageReq.reqPA) && v
    }
    val hitVecHitSDID = spTag.zip(spValid).map { case (x, v) =>
      x.hitSdid(stageReq.sdid) && v
    }
    val hitVecTemp = hitVecHitPA.zip(hitVecHitSDID).map {case (a, b) =>
      a && b
    }
    switch(Cat(stageReq.flushPA, stageReq.flushSdid).asUInt) {
      is("b11".U) {
        hitVecTemp.zip(spValid).map { case (x, v) =>
          when(x)(v := false.B)
        }
      }
      is("b01".U) {
        hitVecHitSDID.zip(spValid).map { case (x, v) =>
          when(x)(v := false.B)
        }
      }
      is("b10".U) {
        hitVecHitPA.zip(spValid).map { case (x, v) =>
          when(x)(v := false.B)
        }
      }
      is("b00".U) {
        //NOP
      }
    }

    val hitVec = RegEnable(VecInit(hitVecTemp), stageReq.dataValid) // ready at stage delay
    // // // //
    val levelVec  = spTag.map(x => x.level.get)
    val level     = Mux1H(hitVec, levelVec)       // ready at stage delay, require cache to be consistent
    val levelReg  = RegEnable(level, stageDelay.dataValid)
    val levelUInt = Wire(UInt(mptLevelLenUInt.W)) // 4levels len 2
    levelUInt := OHToUInt(Cat(levelReg, 0.U(1.W)))

    val extractOffset = Mux1H(Seq(
      level(2) -> stageDelay.reqPA(3 + 9 * 3, 9 * 3),
      level(1) -> stageDelay.reqPA(3 + 9 * 2, 9 * 2),
      level(0) -> stageDelay.reqPA(3 + 9, 9)
    ))

    val extractOffsetReg = RegEnable(extractOffset, stageDelay.dataValid) // ready at stage check

    // val hitData = ParallelPriorityMux(hitVec zip l3Data)
    val hitData      = Mux1H(hitVec, spData)                         // we can use onehot mux, should be faster.
    val hitDataReg   = RegEnable(hitData, stageDelay.dataValid) // valid at stage check, total delay 11 gates
    val hitPermsTemp = hitDataReg.extractPerm(extractOffsetReg)      // always 15:12 delay log2(16)*3 = 12 gates
    val hit = RegEnable(hitVec.reduce(_ || _), stageDelay.dataValid) // 1 bit hit

    mptCacheSpReplace.access.bits := hitVec.asUInt // assign hitVec to plru to update plru state, miss(hitVec = h0) will not change the plru state
    mptCacheSpReplace.access.valid := stageDelay.dataValid // ready at stage check

    (
      hit,
      RegEnable(hitPermsTemp, stageCheck.dataValid),
      RegEnable(levelUInt, stageCheck.dataValid)
    ) // ready at stage resp,hit reaady at stage check

  }
  // gen perms hit l0 sp at stage check

  val hitPerms = sphit || l0Hit
  private val rangeCompareWidth = math.max(ppnLen, smmpt52PAddrBits - offLen)
  private def maxPpnForMode(pAddrBits: Int): UInt = {
    val modePpnBits = pAddrBits - offLen
    ((BigInt(1) << modePpnBits) - 1).U(rangeCompareWidth.W)
  }
  val smmpt43MaxPpn = maxPpnForMode(smmpt43PAddrBits)
  val smmpt52MaxPpn = maxPpnForMode(smmpt52PAddrBits)
  val reqPpnForRangeCheck = stageCheck.reqPA.pad(rangeCompareWidth)
  val overRangeFault = MuxLookup(io.csr.mmpt.mode, false.B)(Seq(
    1.U -> (reqPpnForRangeCheck > smmpt43MaxPpn),
    2.U -> (reqPpnForRangeCheck > smmpt52MaxPpn)
  ))
  val overRangeFaultReg = RegEnable(
    stageCheck.dataValid && overRangeFault,
    false.B,
    pipeFlowEn
  )

  val respHitReg = RegEnable(hitPerms & stageCheck.dataValid, false.B, pipeFlowEn)
  // Data is latched regardless of dataValid. If dataValid is low, the hit signal is also considered invalid.
  // In this case, hitPerms actually holds the result from the previous pipeline stage.

  respHitRegTmp    := respHitReg || overRangeFaultReg
  io.respHit.valid := (respHitReg || overRangeFaultReg) && !refilling && !flushPipe
  val (sphitReg, l0hitReg) = (RegEnable(sphit, pipeFlowEn), RegEnable(l0Hit, pipeFlowEn))
  val cacheHitPerm = Mux1H(
    Seq(sphitReg, l0hitReg),
    Seq(spHitPerms, l0HitPerms)
  ) // 1 mux at output, 2 gates, should be fine
  io.respHit.bits.perm             := Mux(overRangeFaultReg, 0.U, cacheHitPerm)
  io.respHit.bits.source           := stageResp.source
  io.respHit.bits.mptOnly          := stageResp.mptOnly
  io.respHit.bits.reqPA            := stageResp.reqPA
  io.respHit.bits.sdid             := stageResp.sdid
  io.respHit.bits.permIs32KContinuous := !overRangeFaultReg && l0hitReg && l0PermIs32KContinuous
  io.respHit.bits.permIs64KContinuous := !overRangeFaultReg && l0hitReg && l0PermIs64KContinuous
  io.respHit.bits.accessFault := overRangeFaultReg || ((!cacheHitPerm(0)) && cacheHitPerm(1))
  // not read but write // false.B // entry in mpt cache is always valid
  val cacheHitLevel = Mux1H(
    Seq(sphitReg, l0hitReg),
    Seq(splevel, 0.U(mptLevelLenUInt.W))
  ) // splevel is converted to binary for l1/l2tlb level compare with s1pte and s2pte
  io.respHit.bits.mptLevel := Mux(overRangeFaultReg, 0.U, cacheHitLevel)

  val respMissReg = RegEnable(
    !hitPerms && !overRangeFault && stageCheck.dataValid,
    false.B,
    pipeFlowEn
  )
  // read regardless of dataValid
  io.respMiss.valid := respMissReg && !refilling && !flushPipe
  io.respMiss.bits.hitLevel := RegEnable(hitAddrLevel, pipeFlowEn)
  io.respMiss.bits.ppn     := RegEnable(hitAddrData, pipeFlowEn)
  io.respMiss.bits.source  := stageResp.source
  io.respMiss.bits.mptOnly := stageResp.mptOnly
  io.respMiss.bits.pa      := stageResp.reqPA
  io.respMiss.bits.sdid    := stageResp.sdid
  // read logic end
  // refill write logic start
  /* If a circular pipe is used to resolve refill conflicts, the cache will be accessed twice with the same tag during the loop.
  For TLRU, this is not an issue as the LRU queue remains unchanged. But what about PLRU? It should probably be fine as well.
  If TLRU is used, when the cache is empty, the LRU pointer should point to an empty entry because empty entries have never been accessed.
  Therefore, we can normally use the entry pointed to by the LRU for refilling.
  If PLRU is used, when the cache is empty, accessing neighbors of an empty entry may cause the LRU to stop pointing to that empty entry.
  For example, with a 4-way PLRU sequence ABACAD, B would be replaced by D, while the empty entry next to A would not be written to.
  We could fill the cache from top to bottom regardless of the PLRU state when it is not full.
  However, due to tight timing constraints, let's try using only PLRU first to see how much waste/inefficiency it causes.*/

  val l3RefillEn =
    io.refill.bits.level(3).asBool & (!io.refill.bits.isLeafMpte) & (io.refill.valid && !io.refill.bits.isAf)
  val rfl3Tag     = io.refill.bits.pa(PAddrBits - mptOff - 1, PAddrBits - mptOff - mptL3TagLen)
  val l3VictimWay = mptCacheL3Replace.replace // ready after idx is set, OH encoding

  val l2RefillEn =
    io.refill.bits.level(2).asBool & (!io.refill.bits.isLeafMpte) & (io.refill.valid && !io.refill.bits.isAf)
  val rfl2Tag     = io.refill.bits.pa(PAddrBits - mptOff - 1, PAddrBits - mptOff - mptL2TagLen)
  val l2VictimWay = mptCacheL2Replace.replace // ready after idx is set, OH encoding

  val l1RefillEn =
    io.refill.bits.level(1).asBool & (!io.refill.bits.isLeafMpte) & (io.refill.valid && !io.refill.bits.isAf)
  val rfl1Tag     = io.refill.bits.pa(PAddrBits - mptOff - 1, PAddrBits - mptOff - mptL1TagLen)
  val l1VictimWay = mptCacheL1Replace.replace // ready after idx is set, OH encoding

  val l0RefillEn =
    io.refill.bits.level(0).asBool & (io.refill.bits.isLeafMpte) & (io.refill.valid && !io.refill.bits.isAf)
  val rfl0Tag     = io.refill.bits.pa(PAddrBits - mptOff - 1, PAddrBits - mptOff - mptL0TagLen)
  val rfl0SetIdx  = io.refill.bits.pa(PAddrBits - mptOff - mptL0TagLen - 1, 0)
  val l0VictimWay = MptCacheL0Replace.replace // ready after idx is set, OH encoding

  val spRefillEn =
    (!io.refill.bits.level(0).asBool) & io.refill.bits.isLeafMpte & (io.refill.valid && !io.refill.bits.isAf)
  val rfspTag     = io.refill.bits.pa(PAddrBits - mptOff - 1, PAddrBits - mptOff - mptspTagLen)
  val spVictimWay = mptCacheSpReplace.replace //

  // /write data into cache 1 cycle
  val l0Wdata = Wire(new MptCacheL0()) // 0 delay, wire signal assignment
  l0Wdata.tag            := rfl0Tag
  l0Wdata.cacheData.data := io.refill.bits.refillData.data
  l0Data.io.w.req <> DontCare // default val for write channel is invalid
  l0Data.io.w.req.valid := false.B
  when(l0RefillEn) {
    l0Data.io.w.apply(
      valid = true.B, // valid when refill
      setIdx = rfl0SetIdx,
      data = l0Wdata,
      waymask = l0VictimWay
    )
    for (j <- 0 until l0nSets) {
      for (i <- 0 until l0nWays) {
        when(l0VictimWay(i) === 1.U && rfl0SetIdx === j.U) {
          l0Valid(j)(i) := true.B
          l0Sdid(j)(i) := io.csr.mmpt.sdid
        }
      }
    }

    MptCacheL0Replace.idx := rfl0SetIdx
    /* During refill, switch the PLRU input to the refill data and update immediately.
    Timing breakdown: 4-way update delay (2 gates), 32-set index switching (3 gates),
    l0 refillEn (1 gate), mux for switching refillEn input (3 gates).*/
    MptCacheL0Replace.access.bits  := l0VictimWay
    MptCacheL0Replace.access.valid := true.B
  }

  when(l3RefillEn) {
    for (i <- 0 until l3Size) {
      when(l3VictimWay(i) === 1.U) {
        l3Tag(i).tag   := rfl3Tag
        l3Tag(i).sdid  := io.csr.mmpt.sdid
        l3Valid(i)     := true.B
        l3Data(i).data := io.refill.bits.refillData.getPPN
      }
    }
    mptCacheL3Replace.access.bits  := l3VictimWay
    mptCacheL3Replace.access.valid := true.B
  }

  when(l2RefillEn) {
    for (i <- 0 until l2Size) {
      when(l2VictimWay(i) === 1.U) {
        l2Tag(i).tag   := rfl2Tag
        l2Tag(i).sdid  := io.csr.mmpt.sdid
        l2Valid(i)     := true.B
        l2Data(i).data := io.refill.bits.refillData.getPPN
      }
    }
    mptCacheL2Replace.access.bits  := l2VictimWay
    mptCacheL2Replace.access.valid := true.B
  }
  when(l1RefillEn) {
    for (i <- 0 until l1Size) {
      when(l1VictimWay(i) === 1.U) {
        l1Tag(i).tag   := rfl1Tag
        l1Tag(i).sdid  := io.csr.mmpt.sdid
        l1Valid(i)     := true.B
        l1Data(i).data := io.refill.bits.refillData.getPPN
      }
    }
    mptCacheL1Replace.access.bits  := l1VictimWay
    mptCacheL1Replace.access.valid := true.B
  }
  when(spRefillEn) {
    /*spVictimWay.zipWithIndex.map{case(en,i) => // update cache content
              when(en) {*/
    for (i <- 0 until spSize) {
      when(spVictimWay(i) === 1.U) {
        spTag(i).tag       := rfspTag
        spTag(i).sdid      := io.csr.mmpt.sdid
        spValid(i)         := true.B
        spTag(i).level.get := io.refill.bits.level(3, 1)
        spTag(i).n.get     := io.refill.bits.mpteNapot
        spData(i).data     := io.refill.bits.refillData.data
      }
    }
    mptCacheSpReplace.access.bits  := spVictimWay
    mptCacheSpReplace.access.valid := true.B
  }

  when(mfenceFenceAll) {
    refillCounter := 0.U
    l3Valid := 0.U.asTypeOf(Vec(l3Size, Bool()))
    l2Valid := 0.U.asTypeOf(Vec(l2Size, Bool()))
    l1Valid := 0.U.asTypeOf(Vec(l1Size, Bool()))
    spValid := 0.U.asTypeOf(Vec(spSize, Bool()))
    l0Valid := 0.U.asTypeOf(Vec(l0nSets, Vec(l0nWays, Bool())))
    respHitReg := false.B
    overRangeFaultReg := false.B
    respMissReg := false.B
  }
  when(flushPipe) {
    respHitReg := false.B
    respMissReg := false.B
  }
}
// // // MptMissQueue START // // //

class MptMissQueueToTWReqBundle(implicit p: Parameters) extends XSBundle with MPTCacheParam {
  val hitAddr  = UInt(ppnLen.W)
  val reqPA    = UInt((PAddrBits - mptOff).W)
  val hitLevel = UInt(mptLevelLenOH.W)
}

class MissCacheBundle(implicit p: Parameters) extends XSBundle with MPTCacheParam {
  val hitLevel = UInt(mptLevelLenOH.W)
  val hitAddr  = UInt(ppnLen.W) // hit addr
  val source   = UInt(mptSourceWidth.W)
  val pa       = UInt(ppnLen.W) // req pa minsize is 4k,dont need 12bits offset
  val mptOnly  = Bool()         // 1bit control signal for tlb, does basically nothing in mptc
  val sdid     = UInt(sdidLen.W)
}

class MptMissQueueIO(implicit p: Parameters) extends MMUIOBaseBundle with MPTCacheParam {
  val missCache = Flipped(DecoupledIO(new MissCacheBundle()))

  val twReq = DecoupledIO(new MptMissQueueToTWReqBundle())

  val refill = Flipped(ValidIO(new RefillBundle()))
  val resp = ValidIO(new Bundle { // source is waiting for cache to resp
    val accessFault     = Bool()
    val mptLevel        = UInt(mptLevelLenOH.W)
    val perm            = UInt(3.W)
    val permIs32KContinuous = Bool()
    val permIs64KContinuous = Bool()
    val mptOnly         = Bool()
    val reqPA           = UInt(ppnLen.W)
    val source          = UInt(mptSourceWidth.W)
    val sdid            = UInt(sdidLen.W)
  })
}

class MptMissQueue(implicit p: Parameters) extends XSModule with MPTCacheParam {
  val io = IO(new MptMissQueueIO)

  val flush = io.csr.satp.changed || io.csr.vsatp.changed ||
    io.csr.hgatp.changed || io.csr.priv.virtChanged || io.sfence.valid || io.csr.mmpt.changed
  val reqFIFO = Module(new Queue(new MissCacheBundle(), entries = 4, pipe = true, hasFlush = true)).io
  // FIFO queue,record offset
  val fifoNotEmpty = reqFIFO.deq.valid
  val fifoNotFull  = reqFIFO.enq.ready
  val reqAltInput = Wire(new MissCacheBundle()) // alternative input for refill
  val refillReg = RegEnable(io.refill.bits, 0.U.asTypeOf(new RefillBundle()), io.refill.valid)
  // refill input, valid when refill is valid

  val refilling     = Wire(Bool())
  val refillCounter = RegInit(0.U(4.W))
  when(io.refill.valid) { // refill valid and not access fault
    refillCounter := "b1000".U
  }.otherwise {
    refillCounter := refillCounter >> 1.U
  }

  refilling := refillCounter > 0.U // is refiill state when counter ! = 0 4 clk

  def refillPrefixHit(width: Int): Bool =
    reqFIFO.deq.bits.pa(ppnLen - 1, ppnLen - width) ===
      refillReg.pa(PAddrBits - mptOff - 1, PAddrBits - mptOff - width)

  val l3Hit = Mux(
    refillReg.useNapot,
    refillPrefixHit(mptL3TagLen + mptNapotExtraTagLen),
    refillPrefixHit(mptL3TagLen)
  )
  val l2Hit = Mux(
    refillReg.useNapot,
    refillPrefixHit(mptL2TagLen + mptNapotExtraTagLen),
    refillPrefixHit(mptL2TagLen)
  )
  val l1Hit = Mux(
    refillReg.useNapot,
    refillPrefixHit(mptL1TagLen + mptNapotExtraTagLen),
    refillPrefixHit(mptL1TagLen)
  )
  val l0Hit = reqFIFO.deq.bits.pa(ppnLen - 1, mptOff - offLen) === refillReg.pa // 35:4 31:0
  val hitFIFO = Mux1H(Seq(
    refillReg.level(3) -> l3Hit,
    refillReg.level(2) -> l2Hit,
    refillReg.level(1) -> l1Hit,
    refillReg.level(0) -> l0Hit // 4k addr len can not repeat
  )) //

  io.missCache.ready := fifoNotFull && !refilling

  reqFIFO.enq.valid := (fifoNotFull && io.missCache.valid && !refilling) ||
    (refilling && fifoNotEmpty && !refillReg.isLeafMpte && !refillReg.isAf) ||
    (refilling && fifoNotEmpty && !hitFIFO && (refillReg.isLeafMpte || refillReg.isAf))
  // Entries are enqueued under three conditions: 1. Normal miss cache request; 2. Refill of a non-leaf MPTE;
  // 3. Refill of a leaf MPTE or access fault, provided it is not a hit.
  reqFIFO.enq.bits := Mux(refilling, reqAltInput, io.missCache.bits)

  reqFIFO.deq.ready := (fifoNotEmpty && refilling)

  reqAltInput := reqFIFO.deq.bits

  // A non-leaf refill contains the child table's PPN. Pair that pointer
  // with the next level to read, just as the cache miss path does.
  when(hitFIFO && refilling) {
    reqAltInput.hitLevel := refillReg.level >> 1
    reqAltInput.hitAddr  := refillReg.refillData.getPPN
  }

  val retPermOffset = Mux1H(Seq( // different level use different offset vpnnLen
    refillReg.level(3) -> reqFIFO.deq.bits.pa(mptOff - offLen - 1 + vpnnLen * 3, 0 + vpnnLen * 3), // 30:27
    refillReg.level(2) -> reqFIFO.deq.bits.pa(mptOff - offLen - 1 + vpnnLen * 2, 0 + vpnnLen * 2), // 21:18
    refillReg.level(1) -> reqFIFO.deq.bits.pa(mptOff - offLen - 1 + vpnnLen, 0 + vpnnLen),         // 12:9
    refillReg.level(0) -> reqFIFO.deq.bits.pa(mptOff - offLen - 1, 0)
  ) // 3:0
  )
  io.resp.bits.perm := refillReg.refillData.extractPerm(retPermOffset)
  // extractPerm is a function in MptData, extract perm from refillData, offset is the offset of the perm in refillData.data
  io.resp.valid := fifoNotEmpty && hitFIFO && refilling && (refillReg.isAf || refillReg.isLeafMpte)
  // refillCounter.orR means we are refilling, FIFO not empty means we have a request to respond
  io.resp.bits.accessFault := refillReg.isAf || ((!io.resp.bits.perm(0)) && io.resp.bits.perm(1))
  // not read but write is af // access fault, no need to refill, just return the fault
  io.resp.bits.mptLevel := OHToUInt(refillReg.level) // mptLevelLenOH.W
  io.resp.bits.reqPA := reqFIFO.deq.bits.pa // reqPA is the PA of the request, used to generate the refill address
  io.resp.bits.source  := reqFIFO.deq.bits.source // source is the source
  io.resp.bits.mptOnly := reqFIFO.deq.bits.mptOnly && io.resp.valid
  io.resp.bits.sdid := reqFIFO.deq.bits.sdid

  val permsAsVec = Wire(Vec(16, UInt(3.W))) // perm xwr bits, total 16 xwrs in one mpte
  for (i <- 0 until 16) { permsAsVec(i) := refillReg.refillData.data(2 + i * 3, i * 3) }
  val permsEqual = Wire(Vec(16 - 1, Bool()))
  for (i <- 0 until 16 - 1) { permsEqual(i) := permsAsVec(i + 1) === permsAsVec(i) } // delay 1XNOR + 2 and gates = 3
  val leftPermsAllEqual  = permsEqual.slice(0, 7).reduce(_ && _)  // = permsEqual(6,0), delay 3
  val rightPermsAllEqual = permsEqual.slice(8, 15).reduce(_ && _) // = permsEqual(14,8)
  // OH (refillReg.level === 1.U(4.W)) is (refillReg.level(0))
  io.resp.bits.permIs64KContinuous := (refillReg.level(0)) && leftPermsAllEqual && rightPermsAllEqual && permsEqual(
    7
  ) // Delay 2
  io.resp.bits.permIs32KContinuous := (refillReg.level(0)) && Mux(
    reqFIFO.deq.bits.pa(mptOff - offLen - 1, 0) < 8.U,
    leftPermsAllEqual,
    rightPermsAllEqual
  ) // delay 3

  io.twReq.bits.hitAddr  := reqFIFO.deq.bits.hitAddr
  io.twReq.bits.reqPA    := reqFIFO.deq.bits.pa(ppnLen - 1, mptOff - offLen)
  io.twReq.bits.hitLevel := reqFIFO.deq.bits.hitLevel
  io.twReq.valid         := fifoNotEmpty && !refilling

  reqFIFO.flush.get := flush
  when(flush) {
    refillReg := 0.U.asTypeOf(new RefillBundle())
    refillCounter := 0.U(4.W)
  }
}

class MptTableWalkerIO(implicit p: Parameters) extends MMUIOBaseBundle with MPTCacheParam {
  val req = Flipped(DecoupledIO(new MptMissQueueToTWReqBundle()))

  // val resp = DecoupledIO(new TWtoMptMissQueueRespBundle())

  val mem = new Bundle {
    val req  = DecoupledIO(new Bundle { val addr = UInt(PAddrBits.W) })
    val resp = Flipped(ValidIO(UInt(XLEN.W)))
    val mask = Input(Bool())
  }

  val pmp = new Bundle {
    val req  = ValidIO(new PMPReqBundle())
    val resp = Flipped(new PMPRespBundle())
  }
  val refill = ValidIO(new RefillBundle())
}

class MPTTableWalker(implicit p: Parameters) extends XSModule with MPTCacheParam {
  val io  = IO(new MptTableWalkerIO)
  val mem = io.mem

  io.pmp.req.bits.size := 3.U
  io.pmp.req.bits.cmd  := TlbCmd.read

  // Keep the same flush conditions as the regular PTW.  An MPT walk is also
  // an in-flight translation transaction, so a change of any translation
  // context must invalidate its local FSM state.
  val flush = io.sfence.valid || io.csr.satp.changed || io.csr.vsatp.changed ||
    io.csr.hgatp.changed || io.csr.priv.virtChanged || io.csr.mmpt.changed

  // PTW convention: true means that no response is currently expected.  The
  // L2TLB source ownership (io.mem.mask) remains asserted until the old
  // response drains, so a new request cannot reuse this fixed source ID while
  // the flushed transaction is still in flight.  Clearing this local latch on
  // flush makes the late response a drain-only response; it cannot be parsed
  // as the response to a post-flush request.
  val w_mem_resp = RegInit(true.B)
  val memRespAccepted = io.mem.resp.valid && !w_mem_resp && !flush

  val pa = RegEnable(io.req.bits.reqPA, 0.U, io.req.fire)
  // Store the received request PA in a register, used to generate the PN1/2/3 offsets for synthesizing the table walk address.
  io.refill.bits.pa := pa
  // define level reg
  val setLevel          = Wire(Bool())
  val setPmpCheckLevel  = Wire(Bool())
  val nextLevel         = Wire(UInt(mptLevelLenOH.W))
  val nextPmpCheckLevel = Wire(UInt(mptLevelLenOH.W))

  val level         = RegEnable(nextLevel, "b1000".U(mptLevelLenOH.W), setLevel)
  val pmpCheckLevel = RegEnable(nextPmpCheckLevel, "b1000".U(mptLevelLenOH.W), setPmpCheckLevel)

  val mpteResp = Wire(new MptEntry())

  mpteResp.apply(mem.resp.bits) // mem mpte mpteData

  val mpteData = Reg(new MptData())
  // Stores the returned permissions/lower-level address, or the incoming request address entry;
  // used to return permissions or synthesize the lower-level page table address with PA.
  io.refill.bits.refillData := mpteData // output alloc
  val isLeafMpte = RegEnable(mpteResp.isLeaf, false.B, memRespAccepted)
  io.refill.bits.isLeafMpte := isLeafMpte // tell cache if the current refill is leaf node
  val mpteInvalid = RegEnable(!mpteResp.isValid, false.B, memRespAccepted) // 1 level not on top of mem.resp
  val mpteN = RegEnable(mpteResp.N, false.B, memRespAccepted)
  val mpteG = RegEnable(mpteResp.g, 0.U(4.W), memRespAccepted)

  // Register the reserved-bit reductions directly from the memory response,
  // as in the original rsvZeroError path.  The state machine consumes them in
  // s_addr_proc, so the remaining entry-type checks are after this register.
  val nonLeafReserved = RegEnable(
    mem.resp.bits(9, 3).orR || mem.resp.bits(63, 54).orR || mem.resp.bits(53, PAddrBits - 2).orR, // Xiangshan support PAlen 48
    false.B,
    memRespAccepted
  )
  val normalLeafReserved = RegEnable(
    mem.resp.bits(7, 3).orR || mem.resp.bits(63, 56).orR,
    false.B,
    memRespAccepted
  )
  val napotLeafReserved = RegEnable(
    mem.resp.bits(7, 3).orR || mem.resp.bits(11) || mem.resp.bits(63, 16).orR,
    false.B,
    memRespAccepted
  )

  val topLevel = MuxLookup(io.csr.mmpt.mode, true.B)(Seq(
    1.U -> level(2), // Smmpt43: L2 NAPOT would describe an unsupported 512 GiB range.
    2.U -> level(3)  // Smmpt52: L3 NAPOT would describe an unsupported 256 TiB range.
  ))
  // XWR legality is checked when the selected permission is consumed.  This
  // stage only validates the MPTE form and its reserved fields.
  val napotEncodingError = isLeafMpte && mpteN &&
    (napotLeafReserved || mpteG =/= 4.U || topLevel)
  val normalLeafEncodingError = isLeafMpte && !mpteN && normalLeafReserved
  val nonLeafEncodingError = !isLeafMpte && (mpteN || nonLeafReserved)
  val encodingError = napotEncodingError || normalLeafEncodingError || nonLeafEncodingError
  io.refill.bits.mpteNapot := mpteN
  when(io.req.fire) {
    // hitAddr is already a PPN.  Place it at the same data[ppnLen + 1:2]
    // position used by raw MPTE[55:8] before calling getAddr.
    mpteData.apply(io.req.bits.hitAddr << 2)
  }.elsewhen(memRespAccepted) {
    // Keep MptEntry as the raw MPTE[55:8] view.  Convert only the NAPOT leaf
    // to the refill format expected by the cache and miss queue: all sixteen
    // permission slots carry the single MPTE[10:8] XWR tuple.
    mpteData.data := Mux(
      mpteResp.isLeaf && mpteResp.N,
      Fill(16, mpteResp.data.data(2, 0)),
      mpteResp.data.data
    )
  }

  val rootAddr = Cat(io.csr.mmpt.ppn(ppnLen - 1, 0), 0.U(offLen.W))
  val checkRootPMP = Wire(Bool())
  val rootLevel = Mux(
    io.csr.mmpt.mode === 2.U,
    "b1000".U(mptLevelLenOH.W), // Smmpt52
    "b0100".U(mptLevelLenOH.W)  // Smmpt43
  )

  val pn = Wire(UInt(9.W))
  pn := Mux1H(Seq( //level updated at s_addr_proc
    level(3) -> Cat(0.U(4.W), pa(47 - mptOff, 43 - mptOff)),
    level(2) -> pa(42 - mptOff, 34 - mptOff),
    level(1) -> pa(33 - mptOff, 25 - mptOff),
    level(0) -> pa(24 - mptOff, 16 - mptOff)
  ))

  // 3 layers of gate logic select the coresponding PN[i] based on cur level, just a onehot mux
  val memAddr = mpteData.getAddr(pn) // gen addr 0 delay
  // used at s_addr_proc
  io.pmp.req.valid := DontCare
  io.pmp.req.bits.addr := Mux(checkRootPMP, rootAddr, mpteData.getAddr(0.U(9.W)))

  io.mem.req.bits.addr := memAddr // used at s_mem_req
  // accessFault logic
  val pmpFail = ((!isLeafMpte && level =/= 1.U) || checkRootPMP) && (io.pmp.resp.ld || io.pmp.resp.mmio)
  // PMP delay unknown
  val entryError = mpteInvalid || encodingError || ((!isLeafMpte) && level === 1.U)
  // level == 0 non leaf, zero = / = 0,pmp fail,invalid casue accessFault
  val accessFault = entryError || pmpFail // pmp fail also cause accessFault
  val effectiveLevel = Mux(mpteN, (level << 1)(mptLevelLenOH - 1, 0), level)
  val faultLevel = Mux(pmpFail && !entryError, pmpCheckLevel, level)
  io.refill.bits.level := Mux(accessFault, faultLevel, effectiveLevel)
  io.refill.bits.isAf  := accessFault
  // pmp fail will not be recorded(if the root addr+ pn[i] cause pmp fail does not necessarily mean that
  // the root addr + other offset will cause pmp fail, so entry will be refilled as a normal intermidiate node)

  // // // FSM // // //
  object mystate extends ChiselEnum {
    val s_idle, s_mem_req, s_mem_resp, s_addr_proc = Value
  }
  import mystate._
  val curState  = RegInit(s_idle)
  val nextState = WireDefault(s_idle)
  curState := nextState // 2 proc FSM, no need to specify the flush, it is global
  // fsm start
  mem.req.valid     := false.B
  io.req.ready      := false.B
  nextState         := curState
  setLevel          := false.B
  setPmpCheckLevel  := false.B
  nextLevel         := level >> 1.U // onehotcounter-1 no aflevel
  nextPmpCheckLevel := pmpCheckLevel >> 1.U
  io.refill.valid   := false.B
  checkRootPMP      := false.B
  // default val
  switch(curState) {
    is(s_idle) {
      checkRootPMP := true.B
      io.req.ready := true.B
      when(io.req.fire) {
        when(pmpFail) {
          io.refill.valid           := true.B
          io.refill.bits.isAf       := true.B
          io.refill.bits.isLeafMpte := false.B
          io.refill.bits.mpteNapot  := false.B
          io.refill.bits.pa         := io.req.bits.reqPA
          io.refill.bits.level      := rootLevel
          nextState                 := s_idle
        }.otherwise {
          setPmpCheckLevel  := true.B
          nextLevel         := io.req.bits.hitLevel
          nextPmpCheckLevel := io.req.bits.hitLevel
          nextState         := s_mem_req // to mem req if fire
          setLevel          := true.B
        }
      }
    }
    is(s_mem_req) {
      // Do not issue during flush or reuse the fixed source ID while an old
      // response is outstanding.
      mem.req.valid := !mem.mask && !flush

      when(io.mem.req.fire) { // just waiting, timing safe
        nextState := s_mem_resp // to wait resp
      }.otherwise {}
    }
    is(s_mem_resp) {             // unknown in delay,timing?
      when(memRespAccepted) { // do nothing,delay one cycle OPTPOINT*
        nextState        := s_addr_proc
        setPmpCheckLevel := true.B
      }
    }
    is(s_addr_proc) { // known delay
      // process return
      when(accessFault || isLeafMpte) { // out delay unknown
        // when(isLeafMpte) {io.refill.valid := true.B}
        io.refill.valid := !flush
        nextState       := s_idle // OPTPOINT*
      }.otherwise {
        io.refill.valid := !flush   // start refill
        setLevel        := true.B
        nextState       := s_mem_req // OPTPOINT*
      }
    }

  }
  when(io.mem.req.fire) {
    assert(w_mem_resp, "MPT walker reused its memory source ID with a response outstanding")
    w_mem_resp := false.B
  }
  when(memRespAccepted) {
    assert(curState === s_mem_resp, "MPT walker accepted a memory response outside the wait state")
    w_mem_resp := true.B
  }
  when(flush){
    pa := 0.U
    level := "b1000".U(mptLevelLenOH.W)
    pmpCheckLevel := "b1000".U(mptLevelLenOH.W)
    isLeafMpte := false.B
    mpteInvalid := false.B
    mpteN := false.B
    mpteG := 0.U
    nonLeafReserved := false.B
    normalLeafReserved := false.B
    napotLeafReserved := false.B
    // Match PTW: invalidate the local transaction immediately, but leave the
    // L2TLB source occupied until its late response is drained.
    w_mem_resp := true.B
    curState := s_idle
  }
  // fsm end
}

class MptCheckerIO(implicit p: Parameters) extends MMUIOBaseBundle with HasPtwConst {
  val mem = new Bundle {
    val req  = DecoupledIO(new L2TlbMemReqBundle())
    val resp = Flipped(ValidIO(UInt(XLEN.W)))
    val mask = Input(Bool()) // mask bit
  }
  val req  = Flipped(DecoupledIO(new MptReqBundle()))
  val resp = ValidIO(new MptRespBundle())

  val pmp = new Bundle {
    val req  = ValidIO(new PMPReqBundle())
    val resp = Flipped(new PMPRespBundle())
  }
}

class MptChecker(implicit p: Parameters) extends XSModule with HasPtwConst {
  val io = IO(new MptCheckerIO)
  io.mem.req.bits.hptw_bypassed := true.B // never refill to page cache
  io.mem.req.bits.id            := mptcMemReqID.U(bMemID.W)
  val mptCacheInst     = Module(new MPTCache()).io
  val mptTWInst        = Module(new MPTTableWalker()).io
  val mptMissQueueInst = Module(new MptMissQueue()).io

  mptCacheInst.csr <> io.csr
  mptCacheInst.sfence <> io.sfence

  mptTWInst.csr <> io.csr
  mptTWInst.sfence <> io.sfence

  mptMissQueueInst.csr <> io.csr
  mptMissQueueInst.sfence <> io.sfence

  val mptEn = io.csr.mmpt.mode =/= 0.U

  mptCacheInst.req.bits.mptOnly := io.req.bits.mptOnly // need some fix
  mptCacheInst.req.bits.reqPA   := io.req.bits.reqPA
  mptCacheInst.req.bits.source  := io.req.bits.id
  mptCacheInst.req.bits.sdid    := io.csr.mmpt.sdid
  mptCacheInst.req.valid        := io.req.valid && mptEn
  io.req.ready                  := mptEn && mptCacheInst.req.ready

  val mptReturn = Wire(new MptRespBundle())
  mptReturn.mptPerm := Mux(mptMissQueueInst.resp.valid, mptMissQueueInst.resp.bits.perm, mptCacheInst.respHit.bits.perm)
  mptReturn.mptCheckSkipped := false.B
  mptReturn.permIs32KContinuous := Mux(
    mptMissQueueInst.resp.valid,
    mptMissQueueInst.resp.bits.permIs32KContinuous,
    mptCacheInst.respHit.bits.permIs32KContinuous
  )
  mptReturn.id := Mux(mptMissQueueInst.resp.valid, mptMissQueueInst.resp.bits.source, mptCacheInst.respHit.bits.source)
  mptReturn.mptLevel := Mux(
    mptMissQueueInst.resp.valid,
    mptMissQueueInst.resp.bits.mptLevel,
    mptCacheInst.respHit.bits.mptLevel
  )
  mptReturn.mptOnly := Mux(
    mptMissQueueInst.resp.valid,
    mptMissQueueInst.resp.bits.mptOnly,
    mptCacheInst.respHit.bits.mptOnly
  )
  mptReturn.reqPA := Mux(mptMissQueueInst.resp.valid, mptMissQueueInst.resp.bits.reqPA, mptCacheInst.respHit.bits.reqPA)
  mptReturn.sdid := Mux(mptMissQueueInst.resp.valid, mptMissQueueInst.resp.bits.sdid, mptCacheInst.respHit.bits.sdid)
  mptReturn.accessFault := Mux(
    mptMissQueueInst.resp.valid,
    mptMissQueueInst.resp.bits.accessFault,
    mptCacheInst.respHit.bits.accessFault
  )
  mptReturn.permIs64KContinuous := Mux(
    mptMissQueueInst.resp.valid,
    mptMissQueueInst.resp.bits.permIs64KContinuous,
    mptCacheInst.respHit.bits.permIs64KContinuous
  )
  io.resp.valid := mptEn && (mptMissQueueInst.resp.valid || mptCacheInst.respHit.valid)
  io.resp.bits <> mptReturn

  mptMissQueueInst.refill <> mptTWInst.refill
  // cache miss send MptMissQueue
  mptMissQueueInst.missCache.bits.mptOnly  := mptCacheInst.respMiss.bits.mptOnly
  mptMissQueueInst.missCache.bits.hitLevel := mptCacheInst.respMiss.bits.hitLevel
  mptMissQueueInst.missCache.bits.hitAddr  := mptCacheInst.respMiss.bits.ppn
  mptMissQueueInst.missCache.bits.source   := mptCacheInst.respMiss.bits.source
  mptMissQueueInst.missCache.bits.pa       := mptCacheInst.respMiss.bits.pa
  mptMissQueueInst.missCache.bits.sdid     := mptCacheInst.respMiss.bits.sdid
  mptMissQueueInst.missCache.valid         := mptCacheInst.respMiss.valid && mptEn
  mptCacheInst.respMiss.ready              := Mux(mptEn, mptMissQueueInst.missCache.ready, true.B)
  // cache refill io
  mptCacheInst.refill <> mptTWInst.refill
  // MptMissQueue-twio
  mptTWInst.req <> mptMissQueueInst.twReq
  // tw-MptMissQueueio
  // table walk read ram
  io.mem.req.bits.addr    := mptTWInst.mem.req.bits.addr
  io.mem.req.valid        := mptTWInst.mem.req.valid
  mptTWInst.mem.req.ready := io.mem.req.ready
  mptTWInst.mem.mask      := io.mem.mask

  mptTWInst.mem.resp.bits  := io.mem.resp.bits
  mptTWInst.mem.resp.valid := io.mem.resp.valid
  // mptTWInst.mem.resp.ready := true.B
  // PMP IO
  mptTWInst.pmp.resp <> io.pmp.resp
  io.pmp.req <> mptTWInst.pmp.req
}
