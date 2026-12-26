/***************************************************************************************
* Copyright (c) 2020-2021 Institute of Computing Technology, Chinese Academy of Sciences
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

package xiangshan.backend.ctr

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import xiangshan.{AddrTransType, XSBundle}
import xiangshan.backend.rename.CompressType
import xiangshan.backend.trace.TraceSlotPc
import xiangshan.frontend.ftq.FtqPtr

class RobCommitCtrEntry(implicit p: Parameters) extends XSBundle {
  val valid = Bool()
  val ftqIdx = new FtqPtr
  val ftqOffset = UInt(FetchBlockInstOffsetWidth.W)
  val entryPairType = CompressType()
  val slotHeadRvcMask = UInt(2.W)
  val formerItype = UInt(ItypeWidth.W)
  val latterItype = UInt(ItypeWidth.W)
  val latterTracePc = new TraceSlotPc
}

class RobHeadPeekIO(implicit p: Parameters) extends XSBundle {
  val canPeek = Bool()
  val ftqIdx = new FtqPtr
  val ftqOffset = UInt(FetchBlockInstOffsetWidth.W)
  val isRVC = Bool()
}

object RobHeadPeekIO {
  def canPeek(idle: Bool, commitV: Bool, redirect: Bool, prevRedirect: Bool, flushOut: Bool): Bool =
    idle && commitV && ((!redirect && !prevRedirect) || flushOut)
}

object RobCtrTrapGate {
  // Do not start a second architectural trap while CTR or Trace still blocks
  // trap entry (e.g. CTR pending trap draining older commits, or Trace draining
  // a prior trap/privilege change). Close the flushPipe bypass whenever an
  // interrupt is ready at the head, while letting standalone flushPipe proceed.
  // Head peek remains active so any pending transfer target can still resolve
  // without deadlock.
  def canTakeTrap(intrEnable: Bool, deqCanExcp: Bool, trapBlocked: Bool): Bool =
    (intrEnable || deqCanExcp) && !trapBlocked

  def flushOutValid(
    normalState: Bool,
    commitHeadValid: Bool,
    intrEnable: Bool,
    deqCanExcp: Bool,
    deqCanFlushPipe: Bool,
    trapBlocked: Bool,
    lastCycleFlush: Bool
  ): Bool =
    normalState && commitHeadValid &&
      (canTakeTrap(intrEnable, deqCanExcp, trapBlocked) || deqCanFlushPipe && !intrEnable) &&
      !lastCycleFlush

  def excpHappen(
    normalState: Bool,
    commitHeadValid: Bool,
    intrEnable: Bool,
    deqCanExcp: Bool,
    trapBlocked: Bool,
    lastCycleFlush: Bool
  ): Bool =
    normalState && commitHeadValid && canTakeTrap(intrEnable, deqCanExcp, trapBlocked) && !lastCycleFlush
}

class RobToCtrIO(implicit p: Parameters) extends XSBundle {
  val commits = Output(Vec(RobCommitWidth, new RobCommitCtrEntry))
  // A precise trap on the latter slot preserves the older former across ROB
  // walk. CTR observes it before the trap, then skips its post-walk retirement.
  val trapRetiresFormer = Output(Bool())
  val replayedFormer = Output(Bool())
  val headPeek = Output(new RobHeadPeekIO)
  val blockCommit = Input(Bool())
  val trapCtrPending = Input(Bool())
}

class CtrPcLoc(implicit p: Parameters) extends XSBundle {
  val ftqIdx = new FtqPtr
  val ftqOffset = UInt(FetchBlockInstOffsetWidth.W)
  val isRVC = Bool()
}

class CtrQueueEntry(implicit p: Parameters) extends XSBundle {
  val src = new CtrPcLoc
  val tgt = new CtrPcLoc
  val srcPcSaved = Bool()
  val srcBase = UInt((VAddrBits - 1).W)
  val tgtPcSaved = Bool()
  val tgtBase = UInt((VAddrBits - 1).W)
  val itype = UInt(ItypeWidth.W)
  val pendingTarget = Bool()
  val shouldBeSext = Bool()
}

class CtrPushBundle(implicit p: Parameters) extends XSBundle {
  val sourcePC = UInt(XLEN.W)
  val targetPC = UInt(XLEN.W)
  val itype = UInt(4.W)
}

class CtrCommitToCsrIO(implicit p: Parameters) extends XSBundle {
  // Valid lanes form a contiguous prefix in program order.
  val push = Vec(ctrParams.writeWidth, ValidIO(new CtrPushBundle))
  val pipeDrained = Bool()
}

class CsrToCtrCommitIO(implicit p: Parameters) extends XSBundle {
  val ctrActive = Bool()
  val trapCtrPending = Bool()
  val instrAddrTransType = new AddrTransType
}
