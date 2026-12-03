package xiangshan.mem

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import chisel3.testing.HasTestingDirectory
import java.nio.file.Paths
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import top.DefaultConfig
import utility.{LogUtilsOptions, LogUtilsOptionsKey, PerfCounterOptions, PerfCounterOptionsKey, XSPerfLevel}
import xiangshan.{XSCoreParamsKey, XSTileKey}

class LoadReplayAgeDetectorTest extends AnyFlatSpec with ChiselSim with Matchers {
  private val config = new DefaultConfig
  private implicit val parameters: org.chipsalliance.cde.config.Parameters = config.alterPartial {
    case XSCoreParamsKey => config(XSTileKey).head.copy(VirtualLoadQueueSize = 16)
    case PerfCounterOptionsKey => PerfCounterOptions(false, false, XSPerfLevel.VERBOSE, 0)
    case LogUtilsOptionsKey => LogUtilsOptions(enableDebug = false, enablePerf = false, fpgaPlatform = false)
  }

  private implicit val testingDirectory: HasTestingDirectory = new HasTestingDirectory {
    override def getDirectory = Paths.get(System.getProperty("user.home"), ".tmp", "lrq-age-20261201", "age-unit")
  }

  behavior of "LRQ request age matrix"

  it should "follow request order across late arrival, wrap, ties, cancellation and reuse" in {
    simulate(new AgeDetector(6)) { dut =>
      val pointers = Array.fill(6)(0)
      val live = Array.fill(6)(false)
      val random = new scala.util.Random(20261201L)
      dut.io.enq.poke(0.U)
      dut.io.ready.poke(0.U)
      dut.io.lqIdx.foreach { ptr =>
        ptr.flag.poke(false.B)
        ptr.value.poke(0.U)
      }
      dut.clock.step(3)

      def allocate(entries: (Int, Int)*): Unit = {
        dut.io.ready.poke(0.U)
        for ((entry, pointer) <- entries) {
          pointers(entry) = pointer
          live(entry) = true
          dut.io.lqIdx(entry).flag.poke(((pointer / 16 % 2) != 0).B)
          dut.io.lqIdx(entry).value.poke((pointer % 16).U)
        }
        dut.io.enq.poke(entries.foldLeft(BigInt(0)) { case (mask, (entry, _)) => mask.setBit(entry) }.U)
        dut.clock.step()
        dut.io.enq.poke(0.U)
      }
      def check(): Unit = {
        for (mask <- 0 until (1 << 6)) {
          val ready = (0 until 6).filter(i => live(i) && (mask & (1 << i)) != 0)
          dut.io.ready.poke(ready.foldLeft(BigInt(0))((bits, i) => bits.setBit(i)).U)
          val expected = ready.sortBy(i => (pointers(i), i)).headOption.map(i => BigInt(1) << i).getOrElse(BigInt(0))
          dut.io.out.expect(expected.U)
        }
        dut.io.ready.poke(0.U)
      }

      // The older request arrives later, then simultaneous requests reverse slot order.
      allocate(0 -> 12)
      allocate(1 -> 9)
      allocate(2 -> 14, 3 -> 10)
      check()
      // Equal request ages remain selectable with a deterministic tie break.
      allocate(4 -> 9, 5 -> 9)
      check()
      // Cancellation only removes readiness; a reused slot refreshes both matrix directions.
      live(1) = false
      live(4) = false
      check()
      allocate(1 -> 15, 4 -> 8)
      check()

      // Advance an absolute software sequence across multiple pointer wraps. Every live
      // request stays within one LQ capacity, as required by CircularQueuePtr ordering.
      for (epoch <- 1 to 20) {
        java.util.Arrays.fill(live, false)
        dut.io.ready.poke(0.U)
        dut.clock.step()
        val base = epoch * 13
        val requests = random.shuffle((0 until 6).toList).map(i => i -> (base + random.nextInt(12)))
        requests.grouped(2).foreach { group =>
          allocate(group: _*)
          check()
        }
        val victim = random.nextInt(6)
        live(victim) = false
        check()
        allocate(victim -> (base + random.nextInt(12)))
        check()
      }
    }
  }
}
