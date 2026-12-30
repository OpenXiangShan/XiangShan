package cache

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import org.chipsalliance.cde.config.Parameters
import xijiang.{NodeParam, NodeType}
import zhujiang.{ZJParameters, ZJParametersKey, HasCHIToZhuJiangBridge}
import zhujiang.chi.{DataFlit, DatOpcode}
import xscache.chi.CHIDAT
import xscache.coupledL2.prefetch.{HermesL2Filter, HermesRefillSource}
import zhujiang.chi.{ReturnDataSource, ReturnDataSourceTable}

class ReturnSourceDecodeHarness extends Module {
  val io = IO(new Bundle {
    val source = Input(UInt(8.W))
    val known = Output(Bool())
    val memory = Output(Bool())
  })
  io.known := ReturnDataSource.known(io.source)
  io.memory := ReturnDataSource.memory(io.source)
}

class HermesSourceBridgeHarness extends Module with HasCHIToZhuJiangBridge {
  implicit val p: Parameters = Parameters.empty.alterPartial {
    case ZJParametersKey => ZJParameters(tfbParams = None, nodeParams = Seq(
      NodeParam(nodeType = NodeType.CC), NodeParam(nodeType = NodeType.CC),
      NodeParam(nodeType = NodeType.HF, bankId = 0), NodeParam(nodeType = NodeType.HF, bankId = 1),
      NodeParam(nodeType = NodeType.HI, defaultHni = true), NodeParam(nodeType = NodeType.M),
      NodeParam(nodeType = NodeType.S)))
  }
  val io = IO(new Bundle {
    val source = Input(UInt(8.W))
    val opcode = Input(UInt(4.W))
    val out = Output(UInt(3.W))
  })
  val src = WireDefault(0.U.asTypeOf(new DataFlit))
  val dst = Wire(new CHIDAT)
  src.DataSource := io.source
  src.Opcode := io.opcode
  mapDat(dst, src)
  io.out := dst.dataSource
}

class HermesDataSourceTest extends AnyFlatSpec with ChiselSim {
  behavior of "Hermes return provenance"

  it should "decode only explicitly produced source encodings without truncating high bits" in {
    simulate(new ReturnSourceDecodeHarness) { d =>
      for (source <- 0 until 256) {
        d.io.source.poke(source.U)
        d.io.known.expect(Set(1, 3, 7).contains(source).B)
        d.io.memory.expect((source == 7).B)
      }
    }
  }

  it should "preserve known sources, reject narrowing aliases, and retain snoop FwdState in the real bridge" in {
    simulate(new HermesSourceBridgeHarness) { d =>
      d.io.opcode.poke(DatOpcode.CompData)
      for (source <- 0 until 256) {
        d.io.source.poke(source.U)
        d.io.out.expect((if (Set(1, 3, 7).contains(source)) source else 0).U)
      }
      d.io.opcode.poke(DatOpcode.SnpRespDataFwded)
      d.io.source.poke(7.U)
      d.io.out.expect(7.U)
    }
  }

  private def init(d: HermesRefillSource): Unit = {
    d.io.clear.poke(false.B)
    d.io.priorError.poke(false.B)
    d.io.responseComplete.poke(true.B)
    d.io.beat.valid.poke(false.B)
    d.io.beat.bits.source.poke(0.U)
    d.io.beat.bits.last.poke(false.B)
    d.io.beat.bits.error.poke(false.B)
  }

  private def beat(d: HermesRefillSource, source: Int, last: Boolean, error: Boolean = false): Unit = {
    d.io.beat.valid.poke(true.B)
    d.io.beat.bits.source.poke(source.U)
    d.io.beat.bits.last.poke(last.B)
    d.io.beat.bits.error.poke(error.B)
  }

  for (source <- Seq(1, 3, 7)) {
    it should s"classify a complete two-beat source-$source response once" in {
      simulate(new HermesRefillSource(8)) { d =>
        init(d)
        beat(d, source, false)
        d.io.result.valid.expect(false.B)
        d.clock.step()
        d.io.beat.valid.poke(false.B)
        d.clock.step(3)
        beat(d, source, true)
        d.io.result.valid.expect(true.B)
        d.io.result.bits.expect((source == 7).B)
        d.clock.step()
        d.io.beat.valid.poke(false.B)
        d.io.result.valid.expect(false.B)
      }
    }
  }

  for ((first, last) <- Seq((0, 7), (7, 0), (3, 7), (7, 3), (15, 7))) {
    it should s"skip unknown or inconsistent source beats $first/$last" in {
      simulate(new HermesRefillSource(8)) { d =>
        init(d)
        beat(d, first, false)
        d.clock.step()
        beat(d, last, true)
        d.io.result.valid.expect(false.B)
      }
    }
  }

  it should "reject errors on either beat and preceding split responses and clear recycled MSHRs" in {
    simulate(new HermesRefillSource(8)) { d =>
      init(d)
      for (errorAt <- 0 until 3) {
        d.io.clear.poke(true.B)
        d.io.beat.valid.poke(false.B)
        d.clock.step()
        d.io.clear.poke(false.B)
        beat(d, 7, false, errorAt == 0)
        d.clock.step()
        d.io.priorError.poke((errorAt == 2).B)
        beat(d, 7, true, errorAt == 1)
        d.io.result.valid.expect(false.B)
        d.clock.step()
        d.io.priorError.poke(false.B)
      }
      d.io.clear.poke(true.B)
      d.io.beat.valid.poke(false.B)
      d.clock.step()
      d.io.clear.poke(false.B)
      beat(d, 3, false)
      d.clock.step()
      beat(d, 3, true)
      d.io.result.valid.expect(true.B)
      d.io.result.bits.expect(false.B)
    }
  }

  it should "skip split data if its separate completion has not arrived" in {
    simulate(new HermesRefillSource(8)) { d =>
      init(d)
      d.io.responseComplete.poke(false.B)
      beat(d, 7, false)
      d.clock.step()
      beat(d, 7, true)
      d.io.result.valid.expect(false.B)
      d.clock.step()
      d.io.beat.valid.poke(false.B)
      d.io.responseComplete.poke(true.B)
      d.io.result.valid.expect(false.B) // No invented late success after retirement.
    }
  }

  it should "clear HN DB provenance on reuse and preserve memory through buffering" in {
    simulate(new ReturnDataSourceTable(4)) { d =>
      d.io.clear.foreach(_.poke(false.B))
      d.io.write.valid.poke(false.B)
      d.io.write.bits.index.poke(0.U)
      d.io.write.bits.source.poke(0.U)
      d.io.read.poke(2.U)
      d.io.source.expect(0.U)
      for (source <- Seq(7, 1, 3, 0)) {
        d.io.write.valid.poke(true.B)
        d.io.write.bits.index.poke(2.U)
        d.io.write.bits.source.poke(source.U)
        d.clock.step()
        d.io.write.valid.poke(false.B)
        d.io.source.expect(source.U)
      }
      d.io.write.valid.poke(true.B)
      d.io.write.bits.source.poke(7.U)
      d.clock.step()
      d.io.write.valid.poke(false.B)
      d.io.clear(2).poke(true.B)
      d.clock.step()
      d.io.clear(2).poke(false.B)
      d.io.source.expect(0.U)
    }
  }

  it should "retire unknown outcomes without changing weights or recent-hit suppression" in {
    simulate(new HermesL2Filter(40, 1)) { d =>
      d.io.enable.poke(true.B)
      d.io.issueBlocked.poke(false.B)
      d.io.activation.poke(1.S) // Zero score predicts negative.
      d.io.trainingNegative.poke((-35).S)
      d.io.trainingPositive.poke(40.S)
      d.io.issue.ready.poke(true.B)
      d.io.candidate.valid.poke(true.B)
      d.io.candidate.bits.addr.poke("h80001000".U)
      d.io.candidate.bits.context.poke(0.U)
      d.io.candidate.bits.source.poke(0.U)
      d.io.candidate.bits.alreadyMiss.poke(true.B)
      d.io.outcomes(0).valid.poke(false.B)
      d.io.outcomes(0).bits.addr.poke("h80001000".U)
      d.io.outcomes(0).bits.offchip.poke(false.B)
      d.io.outcomes(0).bits.lookupMiss.poke(false.B)
      d.io.outcomes(0).bits.merged.poke(false.B)
      d.io.outcomes(0).bits.trainable.poke(false.B)
      d.clock.step()
      d.io.candidate.valid.poke(false.B)
      d.io.outcomes(0).valid.poke(true.B)
      d.clock.step()
      d.io.outcomes(0).valid.poke(false.B)
      d.io.training.valid.expect(false.B)
      d.io.trainingUnknown.expect(true.B)
      d.clock.step()
      d.io.trainingUnknown.expect(false.B)
      // Unknown feedback must not decrement weights. A subsequent positive
      // prediction for the same line must not be suppressed as a recent hit.
      d.io.activation.poke((-1).S)
      d.io.candidate.valid.poke(true.B)
      d.clock.step()
      d.io.candidate.valid.poke(false.B)
      var issued = false
      for (_ <- 0 until 5) {
        issued ||= d.io.issue.valid.peek().litToBoolean
        d.clock.step()
      }
      assert(issued)
      d.io.outcomes(0).valid.poke(true.B)
      d.io.outcomes(0).bits.trainable.poke(true.B)
      d.io.outcomes(0).bits.offchip.poke(true.B)
      d.clock.step()
      d.io.outcomes(0).valid.poke(false.B)
      d.io.training.valid.expect(true.B)
      d.io.training.bits.score.expect(0.S)
      d.io.training.bits.offchip.expect(true.B)
    }
  }
}
