package cache

import chisel3._
import chisel3.util._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import sifive.enterprise.firrtl.FullAsyncResetAnnotation

class LegacyFullResetArbiter(n: Int) extends RRArbiter(UInt(8.W), n) {
  chisel3.experimental.annotate(this)(Seq(FullAsyncResetAnnotation(reset.toNamed)))
}

class ResetArbiterPair(n: Int) extends Module with RequireAsyncReset {
  val io = IO(new Bundle {
    val valid = Input(Vec(n, Bool()))
    val ready = Input(Bool())
    val oldChosen = Output(UInt(log2Ceil(n).W))
    val newChosen = Output(UInt(log2Ceil(n).W))
    val oldValid = Output(Bool())
    val newValid = Output(Bool())
    val oldReady = Output(Vec(n, Bool()))
    val newReady = Output(Vec(n, Bool()))
  })
  val legacy = Module(new LegacyFullResetArbiter(n))
  val ported = Module(new xs.utils.ResetRRArbiter(UInt(8.W), n))
  for (i <- 0 until n) {
    legacy.io.in(i).valid := io.valid(i)
    ported.io.in(i).valid := io.valid(i)
    legacy.io.in(i).bits := i.U
    ported.io.in(i).bits := i.U
    io.oldReady(i) := legacy.io.in(i).ready
    io.newReady(i) := ported.io.in(i).ready
  }
  legacy.io.out.ready := io.ready
  ported.io.out.ready := io.ready
  io.oldChosen := legacy.io.chosen
  io.newChosen := ported.io.chosen
  io.oldValid := legacy.io.out.valid
  io.newValid := ported.io.out.valid
}

class ResetArbiterCompatibilityTest extends AnyFlatSpec with ChiselSim {
  behavior of "explicit async reset versus original FullAsyncReset annotation"
  it should "emit native async-reset FIRRTL without the unsupported semantic annotation" in {
    val fir = _root_.circt.stage.ChiselStage.emitCHIRRTL(new xs.utils.ResetRRArbiter(UInt(8.W), 3))
    assert(!fir.contains("FullAsyncResetAnnotation"))
    assert(fir.contains("input reset : AsyncReset"))
    assert(fir.contains("regreset"))
  }
  for (n <- Seq(2, 3, 5)) {
    it should s"preserve selection and backpressure through repeated resets with $n inputs" in {
      simulate(new ResetArbiterPair(n)) { d =>
        d.io.ready.poke(false.B)
        d.io.valid.foreach(_.poke(true.B))
        for (cycle <- 0 until 180) {
          val inReset = cycle < 3 || (cycle >= 61 && cycle < 64) || (cycle >= 121 && cycle < 124)
          d.reset.poke(inReset.B)
          d.io.ready.poke((cycle % 7 >= 2).B)
          for (i <- 0 until n) d.io.valid(i).poke(((cycle * 5 + i * 3) % 11 < 7).B)
          d.clock.step()
          d.io.newValid.expect(d.io.oldValid.peek())
          d.io.newChosen.expect(d.io.oldChosen.peek())
          for (i <- 0 until n) d.io.newReady(i).expect(d.io.oldReady(i).peek())
        }
      }
    }
  }
}

object ResetArbiterNativeElaborate extends App {
  require(args.length == 1)
  _root_.circt.stage.ChiselStage.emitCHIRRTLFile(new xs.utils.ResetRRArbiter(UInt(8.W), 3),
    Array("--target-dir", args(0)))
}
