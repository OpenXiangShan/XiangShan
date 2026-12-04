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

package xiangshan.backend.decode

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility.{PerfCounterOptionsKey, XSDebug, XSLog, XSPerfAccumulate, XSPerfHistogram, XSPerfLevel, XSPerfPrint}
import xiangshan.XSModule
import xiangshan.backend.Bundles.DecodeOutUop

class FusionCompactor(implicit p: Parameters) extends XSModule {
  val io = IO(new Bundle {
    val base = Flipped(Vec(RenameWidth, Valid(new DecodeOutUop)))
    val filler = Flipped(Vec(FusionExtraWidth, Valid(new DecodeOutUop)))
    val fillOK = Input(Bool())
    val fillerSupply = Input(UInt(log2Ceil(FusionExtraWidth + 1).W))
    val disableFusion = Input(Bool())
    val toRename = Vec(RenameWidth, Decoupled(new DecodeOutUop))
    val fillTake = Output(UInt(log2Ceil(FusionExtraWidth + 1).W))
    val fusionBubble = Output(Vec(RenameWidth, Bool()))
  })

  private val ready = io.toRename.head.ready
  private val cleared = Wire(Vec(RenameWidth, Bool()))
  private val fusedData = WireInit(VecInit(io.base.map(_.bits)))
  cleared.head := false.B
  for (j <- 0 until RenameWidth - 1) {
    val pair = io.base.slice(j, j + 2).map { lane =>
      val inst = Wire(Valid(UInt(32.W)))
      inst.valid := lane.valid && !lane.bits.exceptionVec.orR
      inst.bits := lane.bits.instr
      inst
    }
    val cases = FusionDecoder.cases(pair)
    val matches = VecInit(cases.map(_.isValid))
    val pairValid = pair.map(_.valid).reduce(_ && _)
    val hit = pairValid && FusionDecoder.notHint(pair) && !io.disableFusion && matches.asUInt.orR
    cleared(j + 1) := hit && !cleared(j)
    val replace = Wire(new FusionDecodeReplace)
    FusionDecoder.connectReplacement(cases, matches, io.base(j).bits, !io.disableFusion,
      replace, Wire(new FusionDecodeInfo), None)
    when(hit) {
      replace.update(fusedData(j))
      fusedData(j).isMove := false.B
      fusedData(j).fusedPair.get := true.B
      fusedData(j).fusedSecondIsRVC.get := io.base(j + 1).bits.isRVC
    }
    assert(!pairValid || PopCount(matches) <= 1.U)
    cases.zip(matches).foreach { case (pattern, matched) =>
      XSPerfAccumulate(s"case_${pattern.fusionName}_$j", ready && pairValid && !cleared(j) && matched)
    }
    XSPerfAccumulate(s"conflict_fusion_$j", ready && pairValid && cleared(j) && matches.asUInt.orR)
  }

  private val vb = PopCount(io.base.map(_.valid))
  private val nFusion = PopCount(cleared)
  private val available = PopCount(io.filler.map(_.valid))
  private val possible = Mux(nFusion < available, nFusion, available)
  private val fill = if (FusionFullFillEnable) possible else 0.U
  private val outCount = vb - nFusion + fill
  io.fillTake := fill

  private val dropped = cleared.toSeq ++ Seq.fill(FusionExtraWidth)(false.B)
  private val prefix = dropped.indices.map(p => PopCount(dropped.take(p + 1)))
  private val taken = io.base.map(_.valid) ++ io.filler.indices.map(e => e.U < fill)
  private val data = fusedData.toSeq ++ io.filler.map(_.bits)
  for ((lane, r) <- io.toRename.zipWithIndex) {
    val candidates = r to (r + FusionExtraWidth)
    val select = candidates.map(p => taken(p) && !dropped(p) && prefix(p) === (p - r).U)
    lane.valid := VecInit(select).asUInt.orR
    lane.bits := Mux1H(select, candidates.map(data(_)))
    io.fusionBubble(r) := r.U >= outCount && r.U < vb
    assert(lane.valid === (r.U < outCount) && PopCount(select) <= 1.U)
  }
  assert(fill <= nFusion && nFusion <= FusionExtraWidth.U && outCount <= RenameWidth.U)
  assert(fill === 0.U || (io.fillOK && vb === RenameWidth.U))
  assert(available <= io.fillerSupply && PopCount(io.toRename.map(_.valid)) === outCount)

  private val decodeCount = vb +& fill
  XSDebug(ready && vb =/= 0.U, p"fusionFull vb=$vb pairs=$nFusion fill=$fill out=$outCount\n")
  XSPerfHistogram("fusionFull_decodeUop", decodeCount, ready, 0, DecodeWidth + 1)
  XSPerfHistogram("fusionFull_renameUop", outCount, ready, 0, RenameWidth + 1)
  XSPerfHistogram("fusionFull_pairs", nFusion, ready, 0, FusionExtraWidth + 1)
  XSPerfHistogram("fusionFull_fill", fill, ready, 0, FusionExtraWidth + 1)
  XSPerfAccumulate("fused_instr", Mux(ready, nFusion, 0.U))

  // Attribute unfilled slots to the first constraint on the prefix. NoFill
  // additionally counts slots which could have been filled with this input.
  private val baseFull = vb === RenameWidth.U
  private val stoppedOnInstruction = available < io.fillerSupply
  private val shortage = nFusion - possible
  private def lost(name: String, cond: Bool, count: UInt): Unit = {
    val options = p(PerfCounterOptionsKey)
    if (options.enablePerfPrint && options.perfLevel == XSPerfLevel.VERBOSE) {
      val source = chisel3.XSCompatibility.currentModule
      val increment = Mux(ready && cond, count, 0.U)
      val counterName = s"fusionFull_fillLost_$name"
      XSLog.registerCaller { ctrl =>
        val event = XSLog.tapOrGet(increment)
        val sum = RegInit(0.U(64.W)).suggestName(counterName)
        sum := Mux(ctrl.clean, 0.U, sum + event)
        // XSPerfHistogram prints the registered sum, excluding the dump edge.
        XSPerfPrint(source)(ctrl.dump, p"$counterName, $sum\n")
      }
    }
  }
  lost("baseNotFull", !baseFull, nFusion)
  lost("baseNotPure", baseFull && !io.fillOK, nFusion)
  lost("fillerSupply", io.fillOK && !stoppedOnInstruction, shortage)
  lost("fillerNotExt", io.fillOK && stoppedOnInstruction, shortage)
  if (!FusionFullFillEnable) lost("disabled", io.fillOK, possible)
}
