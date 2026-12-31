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

package xsai.isa

import chisel3._
import chisel3.util._
import xiangshan.backend.decode.isa.Extensions.CustomExt
import xiangshan.backend.decode.isa.Instructions.InstType
import xiangshan.backend.decode.opcode.Opcode
import xiangshan.backend.decode.opcode.Opcode.Opcode
import xsai.amu.{AmuEncodings, AmuOp}
import yunsuan.encoding.Opcode.OpcodeTraits._

object AmuInstructions {
  private object AmuInstType extends InstType {
    val allWithNames = AmuEncodings.entries.map(row => row.pat -> s"amu_${row.op}")
  }

  def buildCustomExt(strictRobHead: Boolean): CustomExt = {
    object AmuOpcodes extends Opcode.ExtProxyOpcodes {
      val table = AmuEncodings.entries.map { row =>
        implicit val name: sourcecode.Name = sourcecode.Name(s"amu_${row.op}")
        val v = Value(BitPat(row.op.U(AmuOp.width.W)))
        if (row.src1)                    v + Src1Gp
        if (row.src2)                    v + Src2Gp
        if (row.rfWen)                   v + GpWen
        if (row.noSpec || strictRobHead) v + NoSpec
        if (row.blockBack)               v + BlockBack
        if (row.flushPipe)               v + FlushPipe
        row.pat -> Seq(v)
      }.toMap
    }
    new CustomExt(Seq(AmuInstType), AmuOpcodes.table)
  }
}
