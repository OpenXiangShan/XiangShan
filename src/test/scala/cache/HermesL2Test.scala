package cache

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import xscache.coupledL2.prefetch.HermesL2Filter

class HermesL2Test extends AnyFlatSpec with ChiselSim {
  behavior of "L2-only Hermes"

  private def init(c: HermesL2Filter): Unit = {
    c.io.enable.poke(true.B)
    c.io.issueBlocked.poke(false.B)
    c.io.activation.poke((-18).S)
    c.io.trainingNegative.poke((-35).S)
    c.io.trainingPositive.poke(40.S)
    c.io.candidate.valid.poke(false.B)
    c.io.candidate.bits.addr.poke(0.U)
    c.io.candidate.bits.context.poke(0.U)
    c.io.candidate.bits.source.poke(0.U)
    c.io.candidate.bits.alreadyMiss.poke(false.B)
    c.io.issue.ready.poke(true.B)
    for (event <- c.io.outcomes) {
      event.valid.poke(false.B)
      event.bits.addr.poke(0.U)
      event.bits.offchip.poke(false.B)
      event.bits.lookupMiss.poke(false.B)
      event.bits.merged.poke(false.B)
      event.bits.trainable.poke(true.B)
    }
  }

  it should "retain negative predictions and train using their original score" in {
    simulate(new HermesL2Filter(40, 1)) { c =>
      init(c)
      c.io.activation.poke(1.S) // Cold score zero predicts no speculative request.
      c.io.candidate.valid.poke(true.B)
      c.io.candidate.bits.addr.poke("h80001000".U)
      c.clock.step()
      c.io.candidate.valid.poke(false.B)
      c.io.candidate.bits.context.poke("hdeadbeef".U) // Must not affect saved training indices.
      c.io.issue.valid.expect(false.B)
      c.io.outcomes(0).valid.poke(true.B)
      c.io.outcomes(0).bits.addr.poke("h80001000".U)
      c.io.outcomes(0).bits.offchip.poke(true.B)
      c.clock.step()
      c.io.outcomes(0).valid.poke(false.B)
      c.io.training.valid.expect(true.B)
      c.io.training.bits.predicted.expect(false.B)
      c.io.training.bits.score.expect(0.S)
      c.io.training.bits.offchip.expect(true.B)
      c.io.training.bits.issued.expect(false.B)
      c.clock.step(2)
      c.io.candidate.bits.context.poke(0.U)
      c.io.candidate.valid.poke(true.B)
      c.clock.step()
      c.io.candidate.valid.poke(false.B)
      c.io.outcomes(0).valid.poke(true.B)
      c.io.outcomes(0).bits.offchip.poke(false.B)
      c.io.outcomes(0).bits.lookupMiss.poke(true.B)
      c.clock.step()
      c.io.outcomes(0).valid.poke(false.B)
      c.clock.step()
      c.io.issue.valid.expect(true.B) // Five saved-index weights increased from zero.
      c.io.issue.bits.expect("h80001000".U)
    }
  }

  it should "filter pending and cache-hit lines without fabricating pressure labels" in {
    simulate(new HermesL2Filter(40, 1)) { c =>
      init(c)
      c.io.issue.ready.poke(false.B)
      c.io.candidate.valid.poke(true.B)
      c.io.candidate.bits.addr.poke("h80002000".U)
      c.clock.step()
      c.io.issue.valid.expect(false.B) // Do not speculate before the real L2 lookup.
      c.io.outcomes(0).valid.poke(true.B)
      c.io.outcomes(0).bits.addr.poke("h80002000".U)
      c.io.outcomes(0).bits.lookupMiss.poke(true.B)
      c.clock.step()
      c.io.outcomes(0).valid.poke(false.B)
      c.clock.step(3) // Repeated pending candidates must not enqueue duplicates.
      c.io.issue.valid.expect(true.B)
      c.io.candidate.valid.poke(false.B)
      c.io.training.valid.expect(false.B)
      c.io.issue.bits.expect("h80002000".U)
      c.io.issue.ready.poke(true.B)
      c.clock.step()
      c.io.issue.valid.expect(false.B)
      c.io.outcomes(0).valid.poke(true.B)
      c.io.outcomes(0).bits.addr.poke("h80002000".U)
      c.io.outcomes(0).bits.lookupMiss.poke(false.B)
      c.clock.step()
      c.io.outcomes(0).valid.poke(false.B)
      c.io.training.valid.expect(true.B)
      c.io.training.bits.offchip.expect(false.B)
      c.io.training.bits.issued.expect(true.B)
      c.clock.step(2)
      c.io.candidate.valid.poke(true.B)
      c.clock.step()
      c.io.candidate.valid.poke(false.B)
      c.io.outcomes(0).valid.poke(true.B)
      c.clock.step()
      c.io.outcomes(0).valid.poke(false.B)
      c.clock.step(2)
      c.io.issue.valid.expect(false.B) // A real cache hit, not a latency guess.
    }
  }

  it should "disable speculative issue and capture simultaneous outcomes losslessly" in {
    simulate(new HermesL2Filter(40, 2)) { c =>
      init(c)
      c.io.enable.poke(false.B)
      c.io.candidate.valid.poke(true.B)
      c.io.candidate.bits.addr.poke("h80003000".U)
      c.clock.step()
      c.io.issue.valid.expect(false.B)
      c.io.enable.poke(true.B)
    c.io.issueBlocked.poke(false.B)
      c.clock.step()
      c.io.candidate.bits.addr.poke("h80004000".U)
      c.clock.step()
      c.io.candidate.valid.poke(false.B)
      for ((event, addr) <- c.io.outcomes.zip(Seq("h80003000", "h80004000"))) {
        event.valid.poke(true.B)
        event.bits.addr.poke(addr.U)
        event.bits.offchip.poke(true.B)
      }
      c.clock.step()
      c.io.outcomes.foreach(_.valid.poke(false.B))
      c.io.training.valid.expect(true.B)
      c.io.training.bits.score.expect(0.S)
      c.clock.step()
      c.io.training.valid.expect(true.B)
      c.io.training.bits.score.expect(0.S) // The first update must not alter this saved score.
      c.clock.step()
      c.io.training.valid.expect(false.B)
    }
  }

  it should "keep queue-pressure drops unknown until actual L2 feedback arrives" in {
    simulate(new HermesL2Filter(40, 1)) { c =>
      init(c)
      c.io.issue.ready.poke(false.B)
      for (i <- 0 until 5) {
        val address = BigInt("80005000", 16) + i * 64
        c.io.candidate.valid.poke(true.B)
        c.io.candidate.bits.addr.poke(address.U)
        c.io.outcomes(0).valid.poke(true.B)
        c.io.outcomes(0).bits.addr.poke(address.U)
        c.io.outcomes(0).bits.lookupMiss.poke(true.B)
        c.clock.step()
      }
      c.io.candidate.valid.poke(false.B)
      c.io.outcomes(0).valid.poke(false.B)
      c.io.issueDrop.expect(true.B) // Four queued, fifth cannot be issued.
      c.io.training.valid.expect(false.B)
      c.io.issue.bits.expect("h80005000".U)
      c.clock.step()
      c.io.issueDrop.expect(false.B)
      c.io.training.valid.expect(false.B) // No fabricated negative on drop.
      c.io.outcomes(0).valid.poke(true.B)
      c.io.outcomes(0).bits.addr.poke("h80005100".U)
      c.io.outcomes(0).bits.lookupMiss.poke(false.B)
      c.io.outcomes(0).bits.offchip.poke(true.B)
      c.clock.step()
      c.io.outcomes(0).valid.poke(false.B)
      c.io.training.valid.expect(true.B)
      c.io.training.bits.predicted.expect(true.B)
      c.io.training.bits.offchip.expect(true.B)
      c.io.training.bits.issued.expect(false.B)
      c.io.issue.ready.poke(true.B)
      c.clock.step(4)
      c.io.issue.valid.expect(false.B)
    }
  }


  it should "capture a same-cycle accepted in-flight duplicate without issuing a hint" in {
    simulate(new HermesL2Filter(40, 1)) { c =>
      init(c)
      c.io.candidate.valid.poke(true.B)
      c.io.candidate.bits.addr.poke("h80006000".U)
      c.io.outcomes(0).valid.poke(true.B)
      c.io.outcomes(0).bits.addr.poke("h80006000".U)
      c.clock.step()
      c.io.candidate.valid.poke(false.B)
      c.io.outcomes(0).valid.poke(false.B)
      c.io.training.valid.expect(true.B)
      c.io.training.bits.offchip.expect(false.B)
      c.io.training.bits.issued.expect(false.B)
      c.io.issue.valid.expect(false.B)
      c.clock.step(3)
      c.io.issue.valid.expect(false.B)
    }
  }


  it should "issue an already-looked-up demand miss without a second directory event" in {
    simulate(new HermesL2Filter(40, 1, contextBits = 48)) { c =>
      init(c)
      c.io.issue.ready.poke(false.B)
      c.io.candidate.valid.poke(true.B)
      c.io.candidate.bits.addr.poke("h800073c0".U)
      c.io.candidate.bits.context.poke("h123480001234".U)
      c.io.candidate.bits.alreadyMiss.poke(true.B)
      c.clock.step()
      c.io.candidate.valid.poke(false.B)
      c.clock.step()
      c.io.issue.valid.expect(true.B)
      c.io.issue.bits.expect("h800073c0".U) // Keep the physical line/bank bits intact.
      c.clock.step(3)
      c.io.issue.bits.expect("h800073c0".U)
      c.io.issue.ready.poke(true.B)
      c.clock.step()
      c.io.issue.valid.expect(false.B)
    }
  }

  it should "retain a negative demand prediction and its prediction-time PC context" in {
    simulate(new HermesL2Filter(40, 1, contextBits = 48)) { c =>
      init(c)
      c.io.activation.poke(1.S)
      c.io.candidate.valid.poke(true.B)
      c.io.candidate.bits.addr.poke("h80008480".U)
      c.io.candidate.bits.context.poke("h123480001234".U)
      c.io.candidate.bits.alreadyMiss.poke(true.B)
      c.clock.step()
      c.io.candidate.valid.poke(false.B)
      c.io.candidate.bits.context.poke("hffffdeadbeef".U)
      c.io.issue.valid.expect(false.B)
      c.io.outcomes(0).valid.poke(true.B)
      c.io.outcomes(0).bits.addr.poke("h80008480".U)
      c.io.outcomes(0).bits.offchip.poke(true.B)
      c.clock.step()
      c.io.outcomes(0).valid.poke(false.B)
      c.io.training.valid.expect(true.B)
      c.io.training.bits.predicted.expect(false.B)
      c.io.training.bits.score.expect(0.S)
      c.io.training.bits.issued.expect(false.B)
      c.clock.step(2)
      c.io.candidate.valid.poke(true.B)
      c.io.candidate.bits.context.poke("h123480001234".U)
      c.clock.step()
      c.io.candidate.valid.poke(false.B)
      c.clock.step()
      c.io.issue.valid.expect(true.B) // Saved PC-index weights, no new lookup required.
    }
  }


  it should "use the reference lower-32-bit PC fold and source-salted fifth feature" in {
    simulate(new HermesL2Filter(40, 1, contextBits = 48)) { c =>
      init(c)
      c.io.activation.poke(1.S)
      c.io.candidate.bits.alreadyMiss.poke(true.B)
      c.io.candidate.bits.addr.poke("h80009540".U)
      c.io.candidate.bits.context.poke("h123480001234".U)
      c.io.candidate.bits.source.poke(1.U)
      c.io.candidate.valid.poke(true.B)
      c.io.outcomes(0).valid.poke(true.B)
      c.io.outcomes(0).bits.addr.poke("h80009540".U)
      c.io.outcomes(0).bits.offchip.poke(true.B)
      c.clock.step()
      c.io.candidate.valid.poke(false.B)
      c.io.outcomes(0).valid.poke(false.B)
      c.io.training.bits.score.expect(0.S)
      c.clock.step() // Wrong negative prediction increments exactly the five saved weights.
      c.io.activation.poke((-18).S)
      c.io.trainingNegative.poke(100.S)
      c.io.trainingPositive.poke(100.S)
      c.io.candidate.bits.context.poke("hffff80001234".U) // Upper PC bytes must not affect any index.
      c.io.candidate.valid.poke(true.B)
      c.io.outcomes(0).valid.poke(true.B)
      c.clock.step()
      c.io.candidate.valid.poke(false.B)
      c.io.outcomes(0).valid.poke(false.B)
      c.io.training.bits.score.expect(5.S)
      c.clock.step()
      c.io.candidate.bits.source.poke(2.U) // Only the fifth feature index changes.
      c.io.candidate.valid.poke(true.B)
      c.io.outcomes(0).valid.poke(true.B)
      c.clock.step()
      c.io.candidate.valid.poke(false.B)
      c.io.outcomes(0).valid.poke(false.B)
      c.io.training.bits.score.expect(4.S)
    }
  }

  it should "suppress a recently served line but not mistake a merge for recent residency" in {
    simulate(new HermesL2Filter(40, 1)) { c =>
      init(c)
      c.io.issue.ready.poke(false.B)
      c.io.outcomes(0).valid.poke(true.B)
      c.io.outcomes(0).bits.addr.poke("h8000a000".U)
      c.clock.step() // A hit or short refill populates the reference recent-hit table.
      c.io.outcomes(0).valid.poke(false.B)
      c.io.candidate.valid.poke(true.B)
      c.io.candidate.bits.addr.poke("h8000a000".U)
      c.io.candidate.bits.alreadyMiss.poke(true.B)
      c.clock.step()
      c.io.candidate.valid.poke(false.B)
      c.clock.step(2)
      c.io.issue.valid.expect(false.B)
      c.io.outcomes(0).valid.poke(true.B)
      c.io.outcomes(0).bits.addr.poke("h8000b000".U)
      c.io.outcomes(0).bits.merged.poke(true.B)
      c.clock.step() // Merges are negative labels, not recent-cache-hit insertions.
      c.io.outcomes(0).valid.poke(false.B)
      c.io.candidate.valid.poke(true.B)
      c.io.candidate.bits.addr.poke("h8000b000".U)
      c.clock.step()
      c.io.candidate.valid.poke(false.B)
      c.clock.step()
      c.io.issue.valid.expect(true.B)
      c.io.issue.bits.expect("h8000b000".U)
    }
  }

}
