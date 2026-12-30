package cache

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import utility.DdrPrefetchPressure

class DdrCbusyPortTest extends AnyFlatSpec with ChiselSim {
  behavior of "restored Stream/Hermes DDR pressure policy"
  it should "block on either busy SN, hold missing feedback, and require HN level three" in {
    simulate(new DdrPrefetchPressure(3, Seq(1, 2))) { d =>
      d.io.hnLevel.poke(0.U)
      for (s <- d.io.samples) {
        s.valid.poke(false.B); s.bits.endpoint.poke(0.U); s.bits.busy.poke(0.U)
      }
      d.io.blocked.expect(false.B)
      d.io.samples(0).valid.poke(true.B)
      d.io.samples(0).bits.endpoint.poke(1.U)
      d.io.samples(0).bits.busy.poke(2.U)
      d.clock.step()
      d.io.samples(0).valid.poke(false.B)
      d.io.blocked.expect(true.B)
      d.clock.step(1100)
      d.io.blocked.expect(true.B) // Silence is not an idle sample.
      d.io.samples(0).valid.poke(true.B)
      d.io.samples(0).bits.endpoint.poke(2.U)
      d.io.samples(0).bits.busy.poke(7.U) // Unsupported-high bit normalizes to maximum.
      d.io.samples(1).valid.poke(true.B)
      d.io.samples(1).bits.endpoint.poke(1.U)
      d.io.samples(1).bits.busy.poke(0.U)
      d.clock.step()
      d.io.samples.foreach(_.valid.poke(false.B))
      d.io.blocked.expect(true.B)
      d.io.samples(0).valid.poke(true.B)
      d.io.samples(0).bits.busy.poke(0.U)
      d.clock.step()
      d.io.samples(0).valid.poke(false.B)
      d.io.blocked.expect(false.B)
      d.io.hnLevel.poke(2.U)
      d.io.blocked.expect(false.B)
      d.io.hnLevel.poke(3.U)
      d.io.blocked.expect(true.B)
    }
  }
}
