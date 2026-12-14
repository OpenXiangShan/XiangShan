// Copyright (c) 2026 Beijing Institute of Open Source Chip (BOSC)
//
// XiangShan is licensed under Mulan PSL v2.
// You can use this software according to the terms and conditions of the Mulan PSL v2.
// You may obtain a copy of Mulan PSL v2 at:
//          http://license.coscl.org.cn/MulanPSL2
//
// THIS SOFTWARE IS PROVIDED ON AN "AS IS" BASIS, WITHOUT WARRANTIES OF ANY KIND,
// EITHER EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO NON-INFRINGEMENT,
// MERCHANTABILITY OR FIT FOR A PARTICULAR PURPOSE.
//
// See the Mulan PSL v2 for more details.

package xiangshan.cache

import chisel3._

object L1DCohState {
  val width = 2

  def Invalid: UInt = 0.U(width.W)
  def SharedClean: UInt = 1.U(width.W)
  def UniqueClean: UInt = 2.U(width.W)
  def UniqueDirty: UInt = 3.U(width.W)

  def apply(state: UInt): L1DCohState = {
    val coh = Wire(new L1DCohState)
    coh.state := state
    coh
  }

  def onReset: L1DCohState = apply(Invalid)

  def isValid(state: UInt): Bool = state =/= Invalid

  def isDirty(state: UInt): Bool = state === UniqueDirty

  def onAccess(state: UInt, op: UInt): L1DCohAccessResult = {
    val result = Wire(new L1DCohAccessResult)
    val readOnly = op === L1DCohAccessOp.ReadOnly
    val writeIntent = op === L1DCohAccessOp.WriteIntent
    val write = op === L1DCohAccessOp.Write
    val hasRead = isValid(state)
    val hasUnique = state === UniqueClean || state === UniqueDirty

    assert(readOnly || writeIntent || write, "Invalid L1D coherence access operation")
    result.hit := Mux(readOnly, hasRead, hasUnique)
    result.request := Mux(
      result.hit,
      L1DCohRequest.None,
      Mux(
        state === Invalid && readOnly,
        L1DCohRequest.ReadShared,
        Mux(state === SharedClean, L1DCohRequest.SharedToUnique, L1DCohRequest.ReadUnique)
      )
    )
    result.nextState := Mux(result.hit && write && state === UniqueClean, UniqueDirty, state)
    result
  }

  def onRefill(op: UInt, shared: Bool, unique: Bool, dirty: Bool): UInt = {
    val validOp =
      op === L1DCohAccessOp.ReadOnly || op === L1DCohAccessOp.WriteIntent || op === L1DCohAccessOp.Write
    val uniqueState = Mux(dirty, UniqueDirty, UniqueClean)
    val readState = Mux(unique, uniqueState, Mux(shared, SharedClean, Invalid))
    val writeIntentState = Mux(unique, uniqueState, Invalid)
    val writeState = Mux(unique, UniqueDirty, Invalid)

    assert(validOp, "Invalid L1D coherence access operation")
    Mux(
      op === L1DCohAccessOp.ReadOnly,
      readState,
      Mux(op === L1DCohAccessOp.WriteIntent, writeIntentState, writeState)
    )
  }

  def onSnoop(state: UInt, target: UInt): L1DCohSnoopResult = {
    val result = Wire(new L1DCohSnoopResult)
    val dirty = isDirty(state)
    val targetInvalid = target === L1DCohSnoopTarget.Invalid
    val targetShared = target === L1DCohSnoopTarget.Shared
    val targetUnique = target === L1DCohSnoopTarget.Unique
    val downgradeToShared = state === UniqueClean || dirty
    val retainShared = state === SharedClean
    val retainUnique = state === UniqueClean || dirty

    result.nextState := Mux(
      targetInvalid,
      Invalid,
      Mux(
        targetShared,
        Mux(downgradeToShared, SharedClean, state),
        Mux(targetUnique, Mux(retainUnique, UniqueClean, Mux(retainShared, SharedClean, Invalid)), state)
      )
    )
    result.wasDirty := dirty
    result
  }
}

class L1DCohState extends Bundle {
  val state = UInt(L1DCohState.width.W)

  def isValid(): Bool = L1DCohState.isValid(state)

  def isDirty(): Bool = L1DCohState.isDirty(state)

  def ===(rhs: UInt): Bool = state === rhs

  def ===(rhs: L1DCohState): Bool = state === rhs.state

  def =/=(rhs: UInt): Bool = state =/= rhs

  def =/=(rhs: L1DCohState): Bool = state =/= rhs.state
}

object L1DCohAccessOp extends MemoryOpConstants {
  val width = 2

  def ReadOnly: UInt = 0.U(width.W)
  def WriteIntent: UInt = 1.U(width.W)
  def Write: UInt = 2.U(width.W)

  // isWriteIntent includes writes, so classify actual writes first.
  def fromCommand(cmd: UInt): UInt = Mux(isWrite(cmd), Write, Mux(isWriteIntent(cmd), WriteIntent, ReadOnly))
}

object L1DCohRequest {
  val width = 2

  def None: UInt = 0.U(width.W)
  def ReadShared: UInt = 1.U(width.W)
  def ReadUnique: UInt = 2.U(width.W)
  def SharedToUnique: UInt = 3.U(width.W)
}

object L1DCohSnoopTarget {
  val width = 2

  def Invalid: UInt = 0.U(width.W)
  def Shared: UInt = 1.U(width.W)
  def Unique: UInt = 2.U(width.W)
}

class L1DCohAccessResult extends Bundle {
  val hit = Bool()
  // Permission request needed for this access; None means the current state already permits it.
  val request = UInt(L1DCohRequest.width.W)
  val nextState = UInt(L1DCohState.width.W)
}

class L1DCohSnoopResult extends Bundle {
  val nextState = UInt(L1DCohState.width.W)
  val wasDirty = Bool()
}
