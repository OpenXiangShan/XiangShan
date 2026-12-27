package xiangshan.mem.prefetch

import chisel3._
import chisel3.util._
import chisel3.util.experimental.BoringUtils.tapAndRead
import chisel3.simulator.scalatest.ChiselSim
import java.nio.file.Files
import java.util.regex.Pattern
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import top.ArgParser
import utility.{Constantin, XSLog, XSLogLevel}
import xiangshan.{XSCoreParamsKey, XSModule, XSTileKey}
import xiangshan.mem.HasL1PrefetchSourceParameter

private class PrefetchMshrStatisticsHarness(implicit p: Parameters)
    extends XSModule with HasL1PrefetchSourceParameter {
  val matchCount = MissReqPortCount + 2
  val io = IO(new Bundle {
    val matches = Input(Vec(MissReqPortCount, Vec(matchCount, Valid(UInt(L1PfSourceBits.W)))))
    val clean = Input(Bool())
    val dump = Input(Bool())
    val count = Output(UInt(MissReqPortCount.W))
    val valid = Output(Vec(MissReqPortCount, Bool()))
    val source = Output(Vec(MissReqPortCount, UInt(L1PfSourceBits.W)))
    val legacy = Output(Vec(3, UInt(MissReqPortCount.W)))
  })

  val stats = Wire(new MissPrefetchStatBundle)
  stats := 0.U.asTypeOf(stats)
  stats.setUsefulHits(io.matches.map(_.map(hit => hit.valid -> hit.bits)))
  io.count := stats.hit_pf_in_mshr
  io.valid := stats.hit_pf_in_mshr_valid
  io.source := stats.hit_pf_in_mshr_source

  val monitor = Module(new PrefetcherMonitor)
  val sourceIds = monitor.matrixSources.map(_._2.litValue.toInt)
  val sourceNames = monitor.matrixSources.map { case (name, source) => source.litValue.toInt -> name }.toMap
  monitor.io.loadinfo := 0.U.asTypeOf(monitor.io.loadinfo)
  monitor.io.maininfo := 0.U.asTypeOf(monitor.io.maininfo)
  monitor.io.missinfo := stats
  monitor.io.tpResidencyEvents.foreach(events => events := 0.U.asTypeOf(events))
  monitor.io.replinfo := 0.U.asTypeOf(monitor.io.replinfo)
  monitor.io.clear_flag := 0.U.asTypeOf(monitor.io.clear_flag)
  monitor.io.debugRolling := 0.U.asTypeOf(monitor.io.debugRolling)
  io.legacy(0) := tapAndRead(monitor.StreamMonitor.hit_pf_in_mshr)
  io.legacy(1) := tapAndRead(monitor.StrideMonitor.hit_pf_in_mshr)
  io.legacy(2) := tapAndRead(monitor.BertiMonitor.hit_pf_in_mshr)
  XSLog.collect(0.U, true.B, io.clean, io.dump)
  // Mirror the actual accumulated counter values to a file for assertions.
  // Chisel's default printf stream is inherited stderr in ChiselSim.
  val perfLog = SimLog.file("perf-counters.log")
  for (entry <- XSLog.tapInfos if entry.debugLevel == XSLogLevel.PERF) {
    when(entry.cond) {
      perfLog.printf(p"stats: " + Printable.pack(entry.fmt, entry.data: _*))
    }
  }
}

class PrefetchMshrStatisticsTest extends AnyFlatSpec with ChiselSim {
  behavior of "Prefetch MSHR statistics"

  it should "preserve every port's hit and source through native and legacy counters" in {
    val base = ArgParser.parse(Array("--config", "DefaultConfig"))._1
    implicit val config: Parameters = base.alterPartial { case XSCoreParamsKey => base(XSTileKey).head }
    val expected = scala.collection.mutable.Map.empty[String, Long]
    Constantin.init(false)
    try {
      simulate(new PrefetchMshrStatisticsHarness) { dut =>
        val ports = dut.io.matches.size
        val sources = dut.sourceIds
        sources.foreach(source => expected(dut.sourceNames(source)) = 0L)
        val empty = Seq.fill(ports)(Option.empty[(Int, Int)])
        dut.io.dump.poke(false.B)
        dut.io.clean.poke(true.B)

        def drive(hits: Seq[Option[(Int, Int)]]): Unit = {
          for (port <- 0 until ports; slot <- 0 until dut.matchCount) {
            dut.io.matches(port)(slot).valid.poke(false.B)
            dut.io.matches(port)(slot).bits.poke(sources((port + slot) % sources.size).U)
          }
          for ((hit, port) <- hits.zipWithIndex) {
            hit.foreach { case (slot, source) =>
              dut.io.matches(port)(slot).valid.poke(true.B)
              dut.io.matches(port)(slot).bits.poke(source.U)
            }
            dut.io.valid(port).expect(hit.isDefined.B)
            dut.io.source(port).expect(hit.map(_._2).getOrElse(0).U)
          }
          dut.io.count.expect(hits.count(_.isDefined).U)
        }

        def check(hits: Seq[Option[(Int, Int)]]): Unit = {
          drive(hits)
          hits.flatten.foreach { case (_, source) => expected(dut.sourceNames(source)) += 1 }
          dut.clock.step()
          for ((source, index) <- Seq(3, 2, 5).zipWithIndex) {
            dut.io.legacy(index).expect(hits.flatten.count(_._2 == source).U)
          }
        }

        drive(empty)
        dut.clock.step(2)
        dut.io.clean.poke(false.B)
        // A demand port can match any pipeline register or MSHR, independently
        // of its own port index. Inactive matches deliberately carry stale IDs.
        for (source <- sources; port <- 0 until ports; slot <- 0 until dut.matchCount) {
          check(empty.updated(port, Some(slot -> source)))
        }
        // Exercise every simultaneous-port mask, including counts 2, 3 and 4
        // whose binary representation exposed the original count/bit-vector bug.
        for (mask <- 0 until (1 << ports)) {
          check((0 until ports).map { port =>
            Option.when((mask & (1 << port)) != 0)(
              ((port + 1) % dut.matchCount) -> sources(port % sources.size)
            )
          })
        }
        check(empty)
        dut.io.dump.poke(true.B)
        dut.clock.step(2)
        val expectedCounts = expected.toSeq.sorted.map { case (source, count) => s"$source=$count" }.mkString(" ")
        info(s"MSHR_EXPECTED $expectedCounts")
        info(s"MSHR_TOTAL ${expected.values.sum}")
      }
    } finally {
      Constantin.init(true)
    }

    val log = Files.readString(implementation.getDirectory.resolve("workdir-verilator/perf-counters.log"))
    def lastCount(name: String): Long = {
      val pattern = ("(?m): " + Pattern.quote(name) + ",\\s*(\\d+)\\s*$").r
      val values = pattern.findAllMatchIn(log).map(_.group(1).toLong).toSeq
      assert(values.nonEmpty, s"Missing performance counter $name")
      values.last
    }
    for ((source, count) <- expected) {
      assert(lastCount(s"l1pfMatrix_${source}_usefulInMshr") == count, source)
    }
    val native = lastCount("l1prefetchHitInMSHR")
    assert(native == expected.values.sum)
    assert(expected.keysIterator.map(source => lastCount(s"l1pfMatrix_${source}_usefulInMshr")).sum == native)
    for (source <- Seq("Stream", "Stride", "Berti")) {
      assert(lastCount(s"l1prefetchHitInMSHR$source") == expected(source.toLowerCase), source)
    }
  }
}
