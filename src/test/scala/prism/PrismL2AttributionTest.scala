package prism

import chisel3._
import chisel3.util._
import chisel3.util.experimental.BoringUtils
import chisel3.simulator.scalatest.ChiselSim
import freechips.rocketchip.tilelink.{TLMessages, TLPermissions}
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import utility.MemReqSource
import xscache.prism._

class PrismL2AttributionHarness(implicit p: Parameters) extends PrismL2PermissionHarness {
  val observe = IO(new Bundle {
    val pending = Output(Vec(3, UInt(6.W)))
    val idle = Output(Bool())
    val mergeAccepted = Output(Bool())
  })
  val pending = BoringUtils.bore(slice.mainPipe.prismPendingSource.get)
  for (source <- 1 to 3) {
    observe.pending(source - 1) := PopCount(pending.flatMap(_.map(_ === source.U)))
  }
  observe.idle := slice.io_prismIdle.get
  observe.mergeAccepted := BoringUtils.bore(slice.reqBuf.io.aMergeTask.valid)
}

class PrismL2AttributionTest extends AnyFlatSpec with ChiselSim {
  private implicit val parameters: Parameters = PrismL2TestParameters(trace = true)
  behavior of "PRISM first use through the real L2 Slice"

  it should "consume each pure fill once, include excluded reads, preserve downgrades, and report actual invalidated blocks" in {
    simulate(new PrismL2AttributionHarness) { dut =>
      def zero(data: Data): Unit = data match {
        case value: Bool => value.poke(false.B)
        case value: UInt => value.poke(0.U)
        case aggregate: Aggregate => aggregate.getElements.foreach(zero)
      }
      zero(dut.io.cpu.a.bits)
      zero(dut.io.cpu.c.bits)
      zero(dut.io.cpu.e.bits)
      dut.io.cpu.a.valid.poke(false.B)
      dut.io.cpu.c.valid.poke(false.B)
      dut.io.cpu.e.valid.poke(false.B)
      dut.io.cpu.b.ready.poke(true.B)
      dut.io.cpu.d.ready.poke(true.B)
      zero(dut.io.prefetch.bits)
      dut.io.prefetch.valid.poke(false.B)
      dut.io.permission.epoch.poke(0.U)
      dut.io.permission.kill.poke(false.B)
      dut.io.downstream.tx.req.ready.poke(true.B)
      dut.io.downstream.tx.rsp.ready.poke(true.B)
      dut.io.downstream.tx.dat.ready.poke(true.B)
      dut.io.downstream.rx.snp.valid.poke(false.B)
      dut.io.downstream.rx.rsp.valid.poke(false.B)
      dut.io.downstream.rx.dat.valid.poke(false.B)
      zero(dut.io.downstream.rx.snp.bits)
      zero(dut.io.downstream.rx.rsp.bits)
      zero(dut.io.downstream.rx.dat.bits)
      val demands = collection.mutable.ArrayBuffer.empty[(BigInt, Boolean, Boolean)]
      val evictions = collection.mutable.ArrayBuffer.empty[BigInt]
      val requests = collection.mutable.ArrayBuffer.empty[BigInt]
      val ordered = collection.mutable.ArrayBuffer.empty[(String, BigInt)]
      val merged = collection.mutable.ArrayBuffer.empty[(BigInt, Boolean, Boolean, Boolean)]
      val probes = collection.mutable.ArrayBuffer.empty[(BigInt, BigInt)]
      var dBeats = 0
      var grantSink = BigInt(0)
      var mergeCount = 0
      def step(cycles: Int = 1): Unit = for (_ <- 0 until cycles) {
        if (dut.io.demand.valid.peek().litToBoolean) {
          demands += ((dut.io.demand.bits.pc.peek().litValue,
            dut.io.demand.bits.hit.peek().litToBoolean, dut.io.demand.bits.useful.peek().litToBoolean))
          ordered += (("normal", dut.io.demand.bits.pc.peek().litValue))
        }
        if (dut.io.merged.valid.peek().litToBoolean) {
          merged += ((dut.io.merged.bits.pc.peek().litValue, dut.io.merged.bits.hit.peek().litToBoolean,
            dut.io.merged.bits.useful.peek().litToBoolean, dut.io.merged.bits.late.peek().litToBoolean))
          ordered += (("merged", dut.io.merged.bits.pc.peek().litValue))
        }
        if (dut.observe.mergeAccepted.peek().litToBoolean) mergeCount += 1
        if (dut.io.eviction.valid.peek().litToBoolean) evictions += dut.io.eviction.bits.peek().litValue
        if (dut.io.cpu.b.valid.peek().litToBoolean && dut.io.cpu.b.ready.peek().litToBoolean) {
          probes += ((dut.io.cpu.b.bits.address.peek().litValue, dut.io.cpu.b.bits.source.peek().litValue))
        }
        if (dut.io.downstream.tx.req.valid.peek().litToBoolean) {
          requests += dut.io.downstream.tx.req.bits.txnID.peek().litValue
        }
        if (dut.io.cpu.d.valid.peek().litToBoolean && dut.io.cpu.d.ready.peek().litToBoolean) {
          dBeats += 1
          grantSink = dut.io.cpu.d.bits.sink.peek().litValue
        }
        dut.clock.step()
      }
      def until(condition: => Boolean): Unit = {
        var cycles = 0
        while (!condition && cycles < 300) {
          step()
          cycles += 1
        }
        assert(cycles < 300, s"L2 attribution wait exceeded 300 cycles, demands=$demands requests=$requests")
      }
      step(40)
      var ticket = 0
      def returnData(id: BigInt): Unit = {
        for (beat <- 0 until 2) {
          zero(dut.io.downstream.rx.dat.bits)
          dut.io.downstream.rx.dat.bits.opcode.poke(4.U)
          dut.io.downstream.rx.dat.bits.txnID.poke(id.U)
          dut.io.downstream.rx.dat.bits.dbID.poke(17.U)
          dut.io.downstream.rx.dat.bits.homeNID.poke(2.U)
          dut.io.downstream.rx.dat.bits.srcID.poke(2.U)
          dut.io.downstream.rx.dat.bits.resp.poke(1.U)
          dut.io.downstream.rx.dat.bits.dataID.poke((beat * 2).U)
          val data = BigInt(100 + beat)
          dut.io.downstream.rx.dat.bits.data.poke(data.U)
          val parity = (0 until 32).foldLeft(BigInt(0)) { (result, byte) =>
            val oddParity = (((data >> (8 * byte)) & 255).bitCount & 1) ^ 1
            result | (BigInt(oddParity) << byte)
          }
          dut.io.downstream.rx.dat.bits.dataCheck.foreach(_.poke(parity.U))
          dut.io.downstream.rx.dat.valid.poke(true.B)
          until(dut.io.downstream.rx.dat.ready.peek().litToBoolean)
          step()
          dut.io.downstream.rx.dat.valid.poke(false.B)
        }
      }
      def prefetch(address: BigInt, source: Int, fill: Boolean, complete: Boolean = true): Unit = {
        ticket += 1
        zero(dut.io.prefetch.bits)
        dut.io.prefetch.bits.tag.poke((address >> 9).U)
        dut.io.prefetch.bits.set.poke(((address >> 6) & 7).U)
        dut.io.prefetch.bits.pfSource.poke((if (source == 3) MemReqSource.Prefetch2L2BOP.id.U
          else MemReqSource.Prefetch2L2PRISM.id.U))
        dut.io.prefetch.bits.prismSource.get.poke((if (source == 3) 0 else source).U)
        dut.io.prefetch.bits.prismTicket.get.sequence.poke(ticket.U)
        val permissionEpoch = dut.io.permission.epoch.peek().litValue
        dut.io.prefetch.bits.prismPermissionEpoch.get.poke(permissionEpoch.U)
        dut.io.prefetch.bits.prismTicket.get.permissionEpoch.poke(permissionEpoch.U)
        dut.io.prefetch.valid.poke(true.B)
        until(dut.io.prefetch.ready.peek().litToBoolean)
        val before = requests.size
        step()
        dut.io.prefetch.valid.poke(false.B)
        if (fill) {
          until(requests.size > before)
          val id = requests.last
          if (complete) {
            returnData(id)
            until(dut.io.allocated.peek().litValue == 0)
            step(8)
          }
        } else {
          step(20)
          assert(requests.size == before, "a resident Hint unexpectedly sent a read")
        }
      }
      def get(address: BigInt, pc: BigInt, fetch: Boolean = false): Unit = {
        zero(dut.io.cpu.a.bits)
        dut.io.cpu.a.bits.opcode.poke(TLMessages.Get)
        dut.io.cpu.a.bits.source.poke(1.U)
        dut.io.cpu.a.bits.address.poke(address.U)
        dut.io.cpu.a.bits.size.poke(6.U)
        dut.io.cpu.a.bits.mask.poke("hffffffff".U)
        val origin = dut.io.cpu.a.bits.user(PrismOriginKey)
        origin.pc.poke(pc.U)
        origin.pcValid.poke((pc != 0).B)
        origin.isLoad.poke(true.B)
        origin.isFetch.poke(fetch.B)
        dut.io.cpu.a.bits.user(utility.ReqSourceKey).poke(MemReqSource.CPUInst.id.U)
        val before = dBeats
        dut.io.cpu.a.valid.poke(true.B)
        until(dut.io.cpu.a.ready.peek().litToBoolean)
        step()
        dut.io.cpu.a.valid.poke(false.B)
        until(dBeats == before + 2)
        step(5)
      }
      def snoop(address: BigInt, invalidate: Boolean): Unit = {
        zero(dut.io.downstream.rx.snp.bits)
        dut.io.downstream.rx.snp.bits.opcode.poke((if (invalidate) 10 else 1).U)
        dut.io.downstream.rx.snp.bits.addr.poke((address >> 3).U)
        dut.io.downstream.rx.snp.bits.txnID.poke(29.U)
        dut.io.downstream.rx.snp.bits.srcID.poke(2.U)
        dut.io.downstream.rx.snp.valid.poke(true.B)
        until(dut.io.downstream.rx.snp.ready.peek().litToBoolean)
        step()
        dut.io.downstream.rx.snp.valid.poke(false.B)
        step(30)
      }
      for (source <- 1 to 3) {
        val address = BigInt(0x80000000L) + source * 256
        prefetch(address, source, fill = true)
        dut.observe.pending(source - 1).expect(1.U)
        prefetch(address, source, fill = false)
        dut.observe.pending(source - 1).expect(1.U)
        get(address, 0x1000, fetch = true)
        assert(demands.last == ((BigInt(0x1000), true, true)))
        dut.observe.pending(source - 1).expect(0.U)
        get(address, 0x1000, fetch = true)
        assert(demands.last == ((BigInt(0x1000), true, false)))
      }
      val excluded = BigInt(0x80000400L)
      prefetch(excluded, 1, fill = true)
      val previousDemands = demands.size
      get(excluded, 0)
      assert(demands.size == previousDemands)
      dut.observe.pending(0).expect(0.U)
      get(excluded, 0x2000)
      assert(demands.last == ((BigInt(0x2000), true, false)))
      val victim = BigInt(0x80000800L)
      prefetch(victim, 2, fill = true)
      val beforeEvict = evictions.size
      snoop(victim, invalidate = false)
      assert(evictions.size == beforeEvict)
      dut.observe.pending(1).expect(1.U)
      snoop(victim, invalidate = true)
      assert(evictions.drop(beforeEvict).toSeq == Seq(victim >> 6))
      dut.observe.pending(1).expect(0.U)
      step(20)
      assert(evictions.size == beforeEvict + 1)

      val lateAddress = BigInt(0x80000d00L)
      prefetch(lateAddress, 1, fill = true, complete = false)
      val lateId = requests.last
      step(2)
      val beforeMerge = ordered.size
      val beforeMergeCount = mergeCount
      zero(dut.io.cpu.a.bits)
      dut.io.cpu.a.bits.opcode.poke(TLMessages.AcquireBlock)
      dut.io.cpu.a.bits.param.poke(TLPermissions.NtoB)
      dut.io.cpu.a.bits.source.poke(2.U)
      dut.io.cpu.a.bits.address.poke(lateAddress.U)
      dut.io.cpu.a.bits.size.poke(6.U)
      dut.io.cpu.a.bits.mask.poke("hffffffff".U)
      val lateOrigin = dut.io.cpu.a.bits.user(PrismOriginKey)
      lateOrigin.pc.poke(0x3000.U)
      lateOrigin.pcValid.poke(true.B)
      lateOrigin.isLoad.poke(true.B)
      dut.io.cpu.a.bits.user(utility.ReqSourceKey).poke(MemReqSource.CPULoadData.id.U)
      dut.io.cpu.a.valid.poke(true.B)
      until(dut.io.cpu.a.ready.peek().litToBoolean)
      step()
      dut.io.cpu.a.valid.poke(false.B)
      step(3)
      assert(mergeCount == beforeMergeCount + 1)
      assert(ordered.size == beforeMerge, "a merged demand was observed before its final return")
      get(BigInt(0x80000100L), 0x3000, fetch = true)
      assert(ordered.drop(beforeMerge).toSeq == Seq(("normal", BigInt(0x3000))))
      val beforeLateD = dBeats
      dut.io.permission.kill.poke(true.B)
      step()
      dut.io.permission.kill.poke(false.B)
      dut.io.permission.epoch.poke(1.U)
      dut.io.cpu.d.ready.poke(false.B)
      returnData(lateId)
      until(merged.nonEmpty)
      assert(merged.toSeq == Seq((BigInt(0x3000), false, false, true)))
      assert(ordered.drop(beforeMerge).toSeq == Seq(("normal", BigInt(0x3000)), ("merged", BigInt(0x3000))))
      step(5)
      assert(merged.size == 1)
      dut.io.cpu.d.ready.poke(true.B)
      until(dBeats == beforeLateD + 2)
      dut.io.cpu.e.bits.sink.poke(grantSink.U)
      dut.io.cpu.e.valid.poke(true.B)
      until(dut.io.cpu.e.ready.peek().litToBoolean)
      step()
      dut.io.cpu.e.valid.poke(false.B)
      until(dut.io.allocated.peek().litValue == 0)
      dut.observe.pending(0).expect(0.U)
      get(lateAddress, 0x3000)
      assert(demands.last == ((BigInt(0x3000), true, false)))
      assert(merged.size == 1)

      // Keep the snoop MSHR alive while an unrelated miss replaces the directory read result.
      val beforeProbe = probes.size
      val beforeDelayedEviction = evictions.size
      zero(dut.io.downstream.rx.snp.bits)
      dut.io.downstream.rx.snp.bits.opcode.poke(10.U)
      dut.io.downstream.rx.snp.bits.addr.poke((lateAddress >> 3).U)
      dut.io.downstream.rx.snp.bits.txnID.poke(30.U)
      dut.io.downstream.rx.snp.bits.srcID.poke(2.U)
      dut.io.downstream.rx.snp.valid.poke(true.B)
      until(dut.io.downstream.rx.snp.ready.peek().litToBoolean)
      step()
      dut.io.downstream.rx.snp.valid.poke(false.B)
      until(probes.size > beforeProbe)
      assert(probes.last._1 == lateAddress)
      assert(evictions.size == beforeDelayedEviction)

      val unrelated = BigInt(0xb0000000L)
      val beforeUnrelatedRequest = requests.size
      val beforeUnrelatedData = dBeats
      zero(dut.io.cpu.a.bits)
      dut.io.cpu.a.bits.opcode.poke(TLMessages.Get)
      dut.io.cpu.a.bits.address.poke(unrelated.U)
      dut.io.cpu.a.bits.size.poke(6.U)
      dut.io.cpu.a.bits.mask.poke("hffffffff".U)
      dut.io.cpu.a.bits.user(PrismOriginKey).pc.poke(0x4000.U)
      dut.io.cpu.a.bits.user(PrismOriginKey).pcValid.poke(true.B)
      dut.io.cpu.a.bits.user(PrismOriginKey).isLoad.poke(true.B)
      dut.io.cpu.a.valid.poke(true.B)
      until(dut.io.cpu.a.ready.peek().litToBoolean)
      step()
      dut.io.cpu.a.valid.poke(false.B)
      until(requests.size > beforeUnrelatedRequest)
      assert(evictions.size == beforeDelayedEviction)
      // The pending snoop's physical identity must survive the unrelated miss, including its refill.
      returnData(requests.last)
      until(dBeats == beforeUnrelatedData + 2)
      zero(dut.io.cpu.c.bits)
      dut.io.cpu.c.bits.opcode.poke(TLMessages.ProbeAck)
      dut.io.cpu.c.bits.param.poke(TLPermissions.BtoN)
      dut.io.cpu.c.bits.source.poke(probes.last._2.U)
      dut.io.cpu.c.bits.address.poke(lateAddress.U)
      dut.io.cpu.c.bits.size.poke(6.U)
      dut.io.cpu.c.valid.poke(true.B)
      until(dut.io.cpu.c.ready.peek().litToBoolean)
      step()
      dut.io.cpu.c.valid.poke(false.B)
      until(evictions.size > beforeDelayedEviction)
      until(dut.io.allocated.peek().litValue == 0)
      step(20)
      assert(evictions.drop(beforeDelayedEviction).toSeq == Seq(lateAddress >> 6))

      def cmo(address: BigInt, opcode: UInt): Unit = {
        val beforeData = dBeats
        var responseIndex = requests.size
        zero(dut.io.cpu.a.bits)
        dut.io.cpu.a.bits.opcode.poke(opcode)
        dut.io.cpu.a.bits.address.poke(address.U)
        dut.io.cpu.a.bits.size.poke(6.U)
        dut.io.cpu.a.bits.mask.poke("hffffffff".U)
        dut.io.cpu.a.valid.poke(true.B)
        until(dut.io.cpu.a.ready.peek().litToBoolean)
        step()
        dut.io.cpu.a.valid.poke(false.B)
        var cycles = 0
        while ((dBeats == beforeData || dut.io.allocated.peek().litValue != 0) && cycles < 300) {
          if (responseIndex < requests.size) {
            zero(dut.io.downstream.rx.rsp.bits)
            dut.io.downstream.rx.rsp.bits.opcode.poke(4.U)
            dut.io.downstream.rx.rsp.bits.txnID.poke(requests(responseIndex).U)
            dut.io.downstream.rx.rsp.bits.srcID.poke(2.U)
            dut.io.downstream.rx.rsp.valid.poke(true.B)
            until(dut.io.downstream.rx.rsp.ready.peek().litToBoolean)
            step()
            dut.io.downstream.rx.rsp.valid.poke(false.B)
            responseIndex += 1
          } else step()
          cycles += 1
        }
        assert(cycles < 300, s"CMO failed to drain for address $address opcode $opcode")
        assert(dBeats == beforeData + 1)
        step(10)
      }
      val cmoAddress = BigInt(0x80001500L)
      prefetch(cmoAddress, 2, fill = true)
      val beforeCmoEviction = evictions.size
      cmo(cmoAddress, TLMessages.CBOClean)
      assert(evictions.size == beforeCmoEviction)
      dut.observe.pending(1).expect(1.U)
      cmo(cmoAddress, TLMessages.CBOFlush)
      assert(evictions.drop(beforeCmoEviction).toSeq == Seq(cmoAddress >> 6))
      dut.observe.pending(1).expect(0.U)
      prefetch(cmoAddress, 1, fill = true)
      val beforeInval = evictions.size
      cmo(cmoAddress, TLMessages.CBOInval)
      assert(evictions.drop(beforeInval).toSeq == Seq(cmoAddress >> 6))
      dut.observe.pending(0).expect(0.U)
      cmo(cmoAddress, TLMessages.CBOInval)
      assert(evictions.size == beforeInval + 1)
      println(s"real Slice demands=${demands.size} merged=${merged.size} invalidations=${evictions.size} fills=$ticket")
    }
  }
}
