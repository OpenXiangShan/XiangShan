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

package xiangshan.cache

import chisel3._
import chisel3.util.RegEnable
import difftest.common.DifftestMem
import org.chipsalliance.cde.config.Parameters
import xiangshan._

class FakeDCache()(implicit p: Parameters) extends XSModule with HasDCacheParameters {
  val io = IO(new DCacheIO)

  io := DontCare
  // to LoadUnit
  for (i <- 0 until LoadPipelineWidth) {
    val ram = DifftestMem(64L * 1024 * 1024 * 1024, 8)
    val ren = RegNext(io.lsu.load(i).req.valid)
    val raddr = ((io.lsu.load(i).s1_paddr_dup_dcache - "h80000000".U) >> 3).asUInt

    io.lsu.load(i).req.ready := true.B
    io.lsu.load(i).resp.valid := RegNext(ren && !io.lsu.load(i).s1_kill)
    io.lsu.load(i).resp.bits.data := ram.readAndHold(raddr, ren)
    io.lsu.load(i).resp.bits.miss := false.B
    io.lsu.load(i).resp.bits.replay := false.B
    io.lsu.load(i).resp.bits.id := DontCare
    io.lsu.load(i).s2_hit := true.B
    io.lsu.load(i).s1_disable_fast_wakeup := false.B
  }
  // to LSQ
  //io.lsu.lsq.valid := false.B
  //io.lsu.lsq.bits := DontCare
  // to Store Buffer
  io.lsu.store.req.ready := true.B
  io.lsu.store.main_pipe_hit_resp := DontCare
  //io.lsu.store.refill_hit_resp := DontCare
  io.lsu.store.replay_resp := DontCare
  io.lsu.store.main_pipe_hit_resp.valid := RegNext(io.lsu.store.req.valid)
  io.lsu.store.main_pipe_hit_resp.bits.id := RegEnable(io.lsu.store.req.bits.id, io.lsu.store.req.valid)
  io.lsu.store.dbp.foreach { dbp =>
    dbp.dead := false.B
    dbp.reuse := false.B
  }
  io.lsu.store.storeOffload.foreach { storeOffload =>
    // FakeDCache completes stores through its ordinary hit response.
    storeOffload.classified.valid := false.B
    storeOffload.classified.bits := 0.U
    storeOffload.send.foreach(_.ready := false.B)
    storeOffload.read := 0.U.asTypeOf(storeOffload.read)
    storeOffload.sent.foreach { sent => sent.valid := false.B; sent.bits := 0.U }
    storeOffload.done.valid := false.B
    storeOffload.done.bits.id := 0.U
    storeOffload.done.bits.denied := false.B
  }
  // to atomics
  val amoHelper = Module(new AMOHelper)
  amoHelper.clock := clock
  amoHelper.enable := io.lsu.atomics.req.valid && !reset.asBool
  amoHelper.cmd := io.lsu.atomics.req.bits.cmd
  amoHelper.addr := io.lsu.atomics.req.bits.addr
  amoHelper.wdata := io.lsu.atomics.req.bits.amo_data
  amoHelper.mask := io.lsu.atomics.req.bits.amo_mask
  io.lsu.atomics.req.ready := true.B
  io.lsu.atomics.resp.valid := RegNext(io.lsu.atomics.req.valid)
  // assert(!io.lsu.atomics.resp.valid || io.lsu.atomics.resp.ready)
  io.lsu.atomics.resp.bits.data := amoHelper.rdata
  io.lsu.atomics.resp.bits.replay := false.B
  io.lsu.atomics.resp.bits.id := 1.U
}
