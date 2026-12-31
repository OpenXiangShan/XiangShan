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

package xsai.config

import org.chipsalliance.cde.config.Field

sealed trait XsaiMmuMode
object XsaiMmuMode {
  case class SingleAddrUTlb(entries: Int = 16) extends XsaiMmuMode {
    require(entries > 0 && (entries & (entries - 1)) == 0, s"SingleAddrUTlb entries must be power-of-2, got $entries")
  }
  case object External extends XsaiMmuMode
  case object BarePA extends XsaiMmuMode
}

sealed trait XsaiIssueMode
object XsaiIssueMode {
  case object StrictRobHead                   extends XsaiIssueMode
  case class PreCommitQueue(depth: Int = 16)  extends XsaiIssueMode {
    require(depth >= 16, s"PreCommitQueue depth must be >= 16, got $depth")
  }
}

case class XsaiParams(
  mmu:         XsaiMmuMode      = XsaiMmuMode.SingleAddrUTlb(16),
  issue:       XsaiIssueMode    = XsaiIssueMode.StrictRobHead,
  maxTileM:    Int              = 128,
  maxTileN:    Int              = 128,
  maxTileK:    Int              = 64,
  tlenb:       Int              = 8192,
  trlenb:      Int              = 64,
  alenb:       Int              = 65536,
  numSyncRegs: Int              = 32,
  enableMs:    Boolean          = false,
) {
  require(!enableMs || strictRobHead, "Matrix context tracking requires strict ROB-head issue")
  require(numSyncRegs > 0 && numSyncRegs <= 32, s"numSyncRegs must be in 1..32, got $numSyncRegs")

  def strictRobHead: Boolean = issue == XsaiIssueMode.StrictRobHead
  def preCommitDepth: Int = issue match {
    case XsaiIssueMode.PreCommitQueue(d) => d
    case XsaiIssueMode.StrictRobHead     => 16
  }
  def useUTlb: Boolean = mmu match {
    case _: XsaiMmuMode.SingleAddrUTlb => true
    case XsaiMmuMode.External => true
    case XsaiMmuMode.BarePA            => false
  }
  def uTlbEntries: Int = mmu match {
    case XsaiMmuMode.SingleAddrUTlb(n) => n
    case XsaiMmuMode.External => 0
    case XsaiMmuMode.BarePA            => 0
  }
}

case object XsaiParamsKey extends Field[Option[XsaiParams]](None)
