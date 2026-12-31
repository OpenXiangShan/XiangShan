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

package xsai.plugin

import chisel3._
import chisel3.util.Valid
import xiangshan.backend.decode.isa.CSRs
import xiangshan.ext.{ExtCsrField, ExtCsrFieldsIO}

private[xsai] object MatrixContextStatus {
  def ms(addr: Int): ExtCsrField = ExtCsrField(addr, 26, 25)
  def sd(addr: Int): ExtCsrField = ExtCsrField(addr, 63, 63, summary = true)
  val fields = Seq(CSRs.mstatus, CSRs.sstatus, CSRs.vsstatus).flatMap(a => Seq(ms(a), sd(a)))
}

/** One instance per hart. NewCSR has already resolved guest sstatus accesses to vsstatus. */
private[xsai] class MatrixContextStatus extends Module {
  import MatrixContextStatus._
  val fields = IO(new ExtCsrFieldsIO(MatrixContextStatus.fields))
  val setMs = IO(Flipped(Valid(UInt(2.W))))
  val hostOff = IO(Output(Bool()))
  val guestOff = IO(Output(Bool()))

  private val host = RegInit(0.U(2.W))
  private val guest = RegInit(0.U(2.W))
  hostOff := !host.orR
  guestOff := !guest.orR
  fields.illegal := hostOff
  fields.virtual := !hostOff && fields.virtMode && guestOff

  // A guest initialization also modifies physical matrix state.
  when(setMs.valid) {
    host := Mux(fields.virtMode, 3.U, setMs.bits)
    when(fields.virtMode) { guest := setMs.bits }
  }

  // An explicit status write wins over a coincident update from an older command.
  fields.flushPipe := false.B
  for (addr <- Seq(CSRs.mstatus, CSRs.sstatus, CSRs.vsstatus)) {
    val state = if (addr == CSRs.vsstatus) guest else host
    val port = fields(ms(addr))
    port.value := state
    fields(sd(addr)).value := state.andR
    when(port.wen) {
      state := port.wdata
      fields.flushPipe := state.orR =/= port.wdata.orR
    }
  }
}
