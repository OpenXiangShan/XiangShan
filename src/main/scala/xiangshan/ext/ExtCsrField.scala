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

package xiangshan.ext

import chisel3._
import chisel3.util.MixedVec
import xiangshan.backend.decode.isa.CSRs

/** Writable slices occupy reserved status bits. A summary contribution can only set SD. */
case class ExtCsrField(addr: Int, hi: Int, lo: Int, summary: Boolean = false) {
  require(Set(CSRs.mstatus, CSRs.sstatus, CSRs.vsstatus).contains(addr))
  require(if (summary) hi == 63 && lo == 63 else lo >= 25 && lo <= hi && hi <= 31)
  val width = hi - lo + 1
}

class ExtCsrSliceIO(widthBits: Int) extends Bundle {
  val value = Output(UInt(widthBits.W))
  val wen = Input(Bool())
  val wdata = Input(UInt(widthBits.W))
}

class ExtCsrFieldsIO(val specs: Seq[ExtCsrField]) extends Bundle {
  private val bits = specs.flatMap(s => (s.lo to s.hi).map(s.addr -> _))
  require(bits.distinct.size == bits.size, "Overlapping extension CSR fields")
  val ports = MixedVec(specs.map(s => new ExtCsrSliceIO(s.width)))
  val virtMode = Input(Bool())
  // Combinational permission for standalone extension CSRs, independent of ren/wen.
  val illegal = Output(Bool())
  val virtual = Output(Bool())
  val flushPipe = Output(Bool())

  def apply(field: ExtCsrField): ExtCsrSliceIO = ports(specs.indexOf(field))

  def merge(addr: Int, native: UInt): UInt =
    specs.filter(_.addr == addr).foldLeft(native) { (word, field) =>
      // Writable bits are zero in the native CSR. Preserve existing summary contributors.
      word | (apply(field).value << field.lo)
    }
}
