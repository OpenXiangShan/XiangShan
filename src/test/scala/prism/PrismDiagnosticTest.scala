package prism

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import java.nio.charset.StandardCharsets
import java.nio.file.Files
import org.scalatest.flatspec.AnyFlatSpec
import xscache.prism._

class PrismDiagnosticTest extends AnyFlatSpec with ChiselSim {
  behavior of "PRISM quota and issue diagnosis"

  it should "suppress only after the real protection check and return one stable rejection" in {
    simulate(new PrismIssue(trace = true, diagnosticSuppress = true)) { dut =>
      dut.io.candidate.valid.poke(false.B)
      dut.io.accepted.ready.poke(false.B)
      dut.io.request.ready.poke(true.B)
      dut.io.protection.changed.poke(false.B)
      dut.io.stop.poke(false.B)
      dut.io.protection.request.ready.poke(false.B)
      dut.io.protection.response.valid.poke(false.B)
      dut.io.protection.response.bits.poke(true.B)
      dut.clock.step()

      def submit(sequence: Int, block: Int, permitted: Boolean, revoke: Boolean = false,
        stale: Boolean = false): Unit = {
        dut.io.candidate.ready.expect(true.B)
        dut.io.candidate.bits.sequence.poke(sequence.U)
        dut.io.candidate.bits.step.poke(1.U)
        dut.io.candidate.bits.pat.poke((sequence % 2 == 0).B)
        dut.io.candidate.bits.block.poke(block.U)
        dut.io.candidate.bits.permissionEpoch.poke((if (stale) BigInt(0) else
          dut.io.permissionEpoch.peek().litValue).U)
        dut.io.candidate.valid.poke(true.B)
        dut.clock.step()
        dut.io.candidate.valid.poke(false.B)
        if (!stale) {
          dut.io.protection.request.valid.expect(true.B)
          dut.io.protection.request.bits.expect((block * 64).U)
          dut.clock.step(3)
          dut.io.protection.request.valid.expect(true.B)
          dut.io.protection.request.bits.expect((block * 64).U)
          dut.io.protection.request.ready.poke(true.B)
          dut.clock.step()
          dut.io.protection.request.ready.poke(false.B)
          dut.io.protection.changed.poke(revoke.B)
          dut.io.protection.response.bits.poke(permitted.B)
          dut.io.protection.response.valid.poke(true.B)
          dut.clock.step()
          dut.io.protection.response.valid.poke(false.B)
          dut.io.protection.changed.poke(false.B)
        } else dut.io.protection.request.valid.expect(false.B)
        for (_ <- 0 until 4) {
          dut.io.accepted.valid.expect(true.B)
          dut.io.accepted.bits.expect(false.B)
          dut.io.occupancy.expect(0.U)
          dut.io.request.valid.expect(false.B)
          dut.clock.step()
        }
        dut.io.accepted.ready.poke(true.B)
        dut.clock.step()
        dut.io.accepted.ready.poke(false.B)
        dut.io.accepted.valid.expect(false.B)
        dut.io.idle.expect(true.B)
      }
      submit(1, 4, permitted = true)
      submit(2, 5, permitted = true)
      submit(3, 0, permitted = true)
      submit(4, 6, permitted = false)
      submit(5, 7, permitted = true, revoke = true)
      submit(6, 8, permitted = true, stale = true)
      submit(7, 9, permitted = true)
    }
  }

  private def replay(settings: PrismDiagnostic, allocations: Seq[(Int, Int)], failLast: Boolean = false): Unit = {
    simulate(new PrismSampling(interval = 5, windowLength = 1, diagnostic = Some(settings))) { dut =>
      dut.io.restart.poke(false.B)
      dut.io.start.valid.poke(false.B)
      dut.io.start.bits.poke(true.B)
      dut.io.demand.valid.poke(false.B)
      dut.io.proceed.ready.poke(false.B)
      dut.io.complete.valid.poke(false.B)
      dut.io.complete.bits.sequence.poke(0.U)
      dut.io.complete.bits.failed.poke(true.B)
      dut.io.complete.bits.markovAccepted.poke(0.U)
      dut.io.complete.bits.eviction.poke(false.B)
      dut.io.complete.bits.aborted.poke(false.B)
      dut.io.resize.ready.poke(false.B)
      dut.io.resized.valid.poke(false.B)
      dut.io.resized.bits.poke(true.B)
      dut.io.reference.get.reference.valid.poke(true.B)
      dut.io.reference.get.reference.cycle.poke(0.U)
      dut.io.reference.get.reference.retired.poke(1000000.U)
      dut.io.reference.get.reference.retire.poke(0.U)
      dut.io.reference.get.sequence.poke(0.U)
      dut.clock.step()
      dut.io.start.valid.poke(true.B)
      dut.clock.step()
      dut.io.start.valid.poke(false.B)

      var allocation = (8, 0)
      var windows = 0
      var changes = 0
      val lastDemand = (allocations.size - 1) * 5 + 2
      for (index <- 1 to lastDemand) {
        val closing = index >= 2 && (index - 2) % 5 == 0
        dut.io.demand.ready.expect(true.B)
        dut.io.demand.bits.useful.poke(false.B)
        dut.io.demand.bits.llcHitPrefix.poke(index.U)
        dut.io.demand.bits.llcLoadPrefix.poke((index * 2).U)
        dut.io.reference.get.sequence.poke(index.U)
        dut.io.reference.get.reference.cycle.poke((index * 100).U)
        dut.io.demand.valid.poke(true.B)
        dut.clock.step()
        dut.io.demand.valid.poke(false.B)
        val expected = if (closing) allocations(windows) else allocation
        val shouldFail = failLast && closing && windows == allocations.size - 1
        var wait = 0
        var sawWindow = false
        while (!dut.io.proceed.valid.peek().litToBoolean && !dut.io.fault.peek().litToBoolean && wait < 40) {
          if (dut.io.window.valid.peek().litToBoolean) {
            assert(closing && !sawWindow)
            sawWindow = true
            dut.io.window.bits.llcHits.expect(1.U)
            dut.io.window.bits.llcLoads.expect(2.U)
            dut.io.window.bits.useful.expect(0.U)
            dut.io.window.bits.queued.expect(0.U)
          }
          if (dut.io.resize.valid.peek().litToBoolean) {
            assert(closing && expected != allocation)
            dut.io.resize.bits.markovWays.expect(expected._1.U)
            dut.io.resize.bits.patWays.expect(expected._2.U)
            dut.clock.step(3)
            dut.io.resize.valid.expect(true.B)
            dut.io.resize.ready.poke(true.B)
            dut.clock.step()
            dut.io.resize.ready.poke(false.B)
            dut.clock.step(4)
            dut.io.proceed.valid.expect(false.B)
            dut.io.allocation.markovWays.expect(allocation._1.U)
            dut.io.allocation.patWays.expect(allocation._2.U)
            dut.io.resized.valid.poke(true.B)
            dut.io.resized.bits.poke((!shouldFail).B)
            dut.io.abort.expect(shouldFail.B)
            dut.clock.step()
            dut.io.resized.valid.poke(false.B)
            changes += 1
          } else dut.clock.step()
          wait += 1
        }
        assert(wait < 40 && sawWindow == closing)
        if (shouldFail) {
          dut.io.fault.expect(true.B)
          dut.io.demand.ready.expect(false.B)
          dut.io.abort.expect(false.B)
          dut.io.allocation.markovWays.expect(allocation._1.U)
          dut.io.allocation.patWays.expect(allocation._2.U)
          dut.clock.step(4)
          dut.io.proceed.valid.expect(false.B)
        } else {
          allocation = expected
          dut.io.allocation.markovWays.expect(allocation._1.U)
          dut.io.allocation.patWays.expect(allocation._2.U)
          dut.clock.step(2)
          dut.io.proceed.valid.expect(true.B)
          dut.io.proceed.ready.poke(true.B)
          dut.clock.step()
          dut.io.proceed.ready.poke(false.B)
          dut.io.complete.valid.poke(true.B)
          dut.clock.step()
          dut.io.complete.valid.poke(false.B)
        }
        if (closing) windows += 1
      }
      assert(windows == allocations.size)
      assert(changes == allocations.zip((8, 0) +: allocations).count { case (next, prior) => next != prior })
    }
  }

  it should "hold an empty replay script while natural decisions request different ways" in {
    replay(PrismDiagnostic(replay = true, sourceWindows = 1), Seq((8, 0), (8, 0)))
  }

  it should "apply sparse changes after complete handshakes and hold past the script tail" in {
    val changes = Vector(PrismReplayChange(2, 8, 0, 1, 1), PrismReplayChange(3, 1, 1, 8, 2))
    replay(PrismDiagnostic(replay = true, changes = changes, sourceWindows = 3),
      Seq((8, 0), (1, 1), (8, 2), (8, 2)))
  }

  it should "abort a replay closing demand exactly once when its partition fails" in {
    replay(PrismDiagnostic(replay = true, changes = Vector(PrismReplayChange(1, 8, 0, 1, 2)), sourceWindows = 1),
      Seq((1, 2)), failLast = true)
  }

  it should "reject invalid and discontinuous replay changes before elaboration" in {
    intercept[IllegalArgumentException] { PrismDiagnostic(suppress = true) }
    intercept[IllegalArgumentException] {
      PrismDiagnostic(replay = true, sourceWindows = 2,
        changes = Vector(PrismReplayChange(1, 8, 0, 2, 0)))
    }
    intercept[IllegalArgumentException] {
      PrismDiagnostic(replay = true, sourceWindows = 2,
        changes = Vector(PrismReplayChange(1, 8, 0, 1, 0), PrismReplayChange(1, 1, 0, 8, 0)))
    }
    intercept[IllegalArgumentException] {
      PrismDiagnostic(replay = true, sourceWindows = 2,
        changes = Vector(PrismReplayChange(2, 8, 0, 1, 0), PrismReplayChange(1, 1, 0, 8, 0)))
    }
    intercept[IllegalArgumentException] {
      PrismDiagnostic(replay = true, sourceWindows = 2,
        changes = Vector(PrismReplayChange(3, 8, 0, 1, 0)))
    }
    intercept[IllegalArgumentException] {
      PrismDiagnostic(replay = true, sourceWindows = 2,
        changes = Vector(PrismReplayChange(1, 1, 0, 8, 0)))
    }
  }

  it should "validate script provenance, configuration, counts and incomplete changes" in {
    val path = Files.createTempFile("prism-quota-", ".json")
    val digest = "a" * 64
    val script = s"""{
      "version":1,"generatorVersion":"1","sessions":1,"tail":"hold-last","pendingPartitions":0,
      "source":{"runManifestSha256":"$digest","traceSha256":"$digest"},
      "initial":{"enabled":true,"epoch":0,"markov":8,"pat":0},
      "sampling":{"interval":5,"window":1,"warmup":1000000,"sampleAtReset":false},
      "sourceWindows":2,"sourceDecisions":2,"changeCount":1,
      "changes":[{"window":2,"oldMarkov":8,"oldPat":0,"markov":1,"pat":2}]
    }"""
    def load(text: String): PrismDiagnostic = {
      Files.write(path, text.getBytes(StandardCharsets.UTF_8))
      PrismQuotaScript.load(path, PrismParams(interval = 5, window = 1), suppress = true)
    }
    val settings = load(script)
    assert(settings.replay && settings.suppress && settings.changes.size == 1)
    assert(settings.scriptSha256.matches("[0-9a-f]{64}"))
    for ((before, after) <- Seq("\"version\":1" -> "\"version\":2",
      "\"pendingPartitions\":0" -> "\"pendingPartitions\":1",
      "\"sourceDecisions\":2" -> "\"sourceDecisions\":1",
      "\"interval\":5" -> "\"interval\":6",
      "\"changeCount\":1" -> "\"changeCount\":0",
      "\"sessions\":1" -> "\"sessions\":2")) {
      intercept[IllegalArgumentException] { load(script.replace(before, after)) }
    }
    load(script)
  }
}
