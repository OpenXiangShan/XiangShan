package xiangshan.mem

import chisel3._
import chisel3.reflect.DataMirror
import chisel3.simulator.scalatest.ChiselSim
import java.nio.file.Paths
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import top.DefaultConfig
import utility.{Constantin, LogUtilsOptions, LogUtilsOptionsKey, PerfCounterOptions, PerfCounterOptionsKey, XSPerfLevel}
import xiangshan.{XSCoreParamsKey, XSTileKey}

class LoadQueueReplayAgeIntegrationTest extends AnyFlatSpec with ChiselSim with Matchers {
  private val config = new DefaultConfig
  private implicit val parameters: org.chipsalliance.cde.config.Parameters = config.alterPartial {
    case XSCoreParamsKey => config(XSTileKey).head.copy(LoadQueueReplaySize = 12)
    case PerfCounterOptionsKey => PerfCounterOptions(false, false, XSPerfLevel.VERBOSE, 0)
    case LogUtilsOptionsKey => LogUtilsOptions(enableDebug = false, enablePerf = false, fpgaPlatform = false)
  }
  override def buildDir = Paths.get(System.getProperty("user.home"), ".tmp", "lrq-age-causefree-20261202", "integration")

  private def clearInputs(data: Data): Unit = data match {
    case record: Record => record.elements.values.foreach(clearInputs)
    case vec: Vec[_] => vec.foreach(clearInputs)
    case bit: Bool if DataMirror.directionOf(bit) == ActualDirection.Input => bit.poke(false.B)
    case uint: UInt if DataMirror.directionOf(uint) == ActualDirection.Input => uint.poke(0.U)
    case _ =>
  }

  behavior of "LoadQueueReplay request age"

  it should "follow LQ age through allocation, wrap, release, redirect and recovery" in {
    simulate({
      Constantin.init(false)
      try new LoadQueueReplay finally Constantin.init(true)
    }) { dut =>
      case class Owner(index: BigInt, rob: Int, lq: Int, flag: Boolean = false)

      def reset(): Unit = {
        clearInputs(dut.io)
        dut.reset.poke(true.B)
        dut.clock.step(2)
        dut.reset.poke(false.B)
        dut.clock.step(5)
      }
      def request(port: Int, rob: Int, lq: Int, flag: Boolean = false): Owner = {
        val alloc = dut.io.alloc(port)
        alloc.valid.poke(true.B)
        alloc.bits.robIdx.value.poke(rob.U)
        alloc.bits.robIdx.isFormer.poke(true.B)
        alloc.bits.lqIdx.value.poke(lq.U)
        alloc.bits.lqIdx.flag.poke(flag.B)
        Owner(dut.io.allocIndex(port).peek().litValue, rob, lq, flag)
      }
      def finishAllocation(): Unit = {
        dut.clock.step()
        dut.io.alloc.foreach(_.valid.poke(false.B))
      }
      def allocate(rob: Int, lq: Int, flag: Boolean = false): Owner = {
        val owner = request(0, rob, lq, flag)
        finishAllocation()
        owner
      }
      def result(port: Int, owner: Owner, cause: Option[Int]): Unit = {
        val enq = dut.io.enq(port)
        enq.valid.poke(true.B)
        enq.bits.schedIndex.poke(owner.index.U)
        enq.bits.uop.robIdx.value.poke(owner.rob.U)
        enq.bits.uop.robIdx.isFormer.poke(true.B)
        enq.bits.uop.lqIdx.value.poke(owner.lq.U)
        enq.bits.uop.lqIdx.flag.poke(owner.flag.B)
        enq.bits.rep_info.need_rep.poke(cause.nonEmpty.B)
        enq.bits.rep_info.cause.zipWithIndex.foreach { case (bit, index) => bit.poke(cause.contains(index).B) }
        enq.bits.rep_info.tlb_id.poke(1.U)
        enq.bits.rep_info.full_fwd.poke(true.B)
        enq.bits.handledByMSHR.poke(cause.contains(LoadReplayCauses.C_DM).B)
      }
      def finishResults(): Unit = {
        dut.clock.step()
        dut.io.enq.foreach(_.valid.poke(false.B))
      }
      def noReplay(): Unit = dut.io.replay.foreach(_.valid.expect(false.B))
      def expectReplay(owner: Owner): Unit = {
        val replay = dut.io.replay((owner.index % 3).toInt)
        replay.valid.expect(true.B)
        replay.bits.replayQueueIdx.get.expect(owner.index.U)
        replay.bits.uop.lqIdx.value.expect(owner.lq.U)
        replay.bits.uop.lqIdx.flag.expect(owner.flag.B)
      }
      def fire(owner: Owner): Unit = {
        val replay = dut.io.replay((owner.index % 3).toInt)
        expectReplay(owner)
        replay.ready.poke(true.B)
        dut.clock.step()
        replay.ready.poke(false.B)
      }
      def wakeTlb(): Unit = {
        dut.io.fast_tlb_hint.valid.poke(true.B)
        dut.io.fast_tlb_hint.bits.id.poke(1.U)
        dut.clock.step()
        dut.io.fast_tlb_hint.valid.poke(false.B)
      }

      // The later S0 allocation is older; S3 arrival order must not change that age.
      reset()
      val young = allocate(20, 20)
      allocate(30, 30)
      allocate(31, 31)
      val old = allocate(11, 11)
      old.index % 3 shouldBe young.index % 3
      dut.clock.step(3)
      noReplay() // Pending owners have no replay information yet.
      result(0, old, Some(LoadReplayCauses.C_TM))
      finishResults()
      result(0, young, Some(LoadReplayCauses.C_TM))
      finishResults()
      dut.clock.step(2)
      noReplay()
      wakeTlb()
      expectReplay(old)
      fire(old)
      expectReplay(young)

      // Full pointers compare correctly when LQ age crosses the circular boundary.
      reset()
      val afterWrap = allocate(20, 1, flag = true)
      allocate(30, 2, flag = true)
      allocate(31, 3, flag = true)
      val beforeWrap = allocate(11, parameters(XSCoreParamsKey).VirtualLoadQueueSize - 1)
      result(0, afterWrap, Some(LoadReplayCauses.C_TM))
      finishResults()
      result(0, beforeWrap, Some(LoadReplayCauses.C_TM))
      finishResults()
      dut.clock.step(2)
      wakeTlb()
      expectReplay(beforeWrap)
      fire(beforeWrap)
      expectReplay(afterWrap)

      // Fragmentation allows two same-bank owners to allocate together. Their
      // port order and physical index order both oppose their LQ age.
      reset()
      val full = (0 until 4).flatMap { batch =>
        val owners = (0 until 3).map(port => request(port, 40 + batch * 3 + port, 40 + batch * 3 + port))
        finishAllocation()
        owners
      }
      full.map(_.index).distinct.size shouldBe 12
      result(0, full.head, None)
      result(1, full(3), None)
      finishResults()
      dut.clock.step(4)
      val simultaneousYoung = request(0, 12, 12)
      val simultaneousOld = request(1, 11, 11)
      simultaneousYoung.index shouldBe full.head.index
      simultaneousOld.index shouldBe full(3).index
      simultaneousYoung.index % 3 shouldBe simultaneousOld.index % 3
      finishAllocation()
      dut.io.ldWbPtr.value.poke(10.U)
      result(0, simultaneousYoung, Some(LoadReplayCauses.C_TM))
      result(1, simultaneousOld, Some(LoadReplayCauses.C_TM))
      finishResults()
      dut.clock.step(2)
      wakeTlb()
      // Both are within ldWbPtr + 1..3; the former pointer override chose index 0.
      expectReplay(simultaneousOld)
      fire(simultaneousOld)
      expectReplay(simultaneousYoung)

      // A held S1 request is canceled by redirect; a reused slot gets its new age.
      reset()
      val canceled = (0 until 4).map(i => allocate(40 + i, 40 + i))
      result(0, canceled.head, Some(LoadReplayCauses.C_BC))
      finishResults()
      dut.clock.step(2)
      expectReplay(canceled.head)
      dut.io.redirect.valid.poke(true.B)
      dut.io.redirect.bits.robIdx.value.poke(10.U)
      dut.io.redirect.bits.robIdx.isFormer.poke(true.B)
      noReplay()
      dut.clock.step()
      dut.io.redirect.valid.poke(false.B)
      dut.clock.step(12)
      noReplay()
      val reused = (0 until 12).map(i => allocate(28 - i, 28 - i))
      reused.map(_.index).exists(canceled.map(_.index).contains) shouldBe true
      val reusedOld = reused.filter(owner => canceled.map(_.index).contains(owner.index)).minBy(_.lq)
      val sameBank = reused.filter(_.index % 3 == reusedOld.index % 3)
      val reusedYoung = sameBank.maxBy(_.lq)
      reusedOld.lq should be < reusedYoung.lq
      result(0, reusedOld, Some(LoadReplayCauses.C_TM))
      result(1, reusedYoung, Some(LoadReplayCauses.C_TM))
      finishResults()
      dut.clock.step(2)
      wakeTlb()
      expectReplay(reusedOld)
      fire(reusedOld)
      expectReplay(reusedYoung)

      // A younger DCache miss must not bypass an older ready bank-conflict replay.
      reset()
      val lowPriorityOld = allocate(11, 11)
      allocate(30, 30)
      allocate(31, 31)
      val highPriorityYoung = allocate(20, 20)
      result(0, lowPriorityOld, Some(LoadReplayCauses.C_BC))
      result(1, highPriorityYoung, Some(LoadReplayCauses.C_DM))
      finishResults()
      dut.clock.step(2)
      expectReplay(lowPriorityOld)
      fire(lowPriorityOld)
      expectReplay(highPriorityYoung)

      // A blocked older load stays ineligible until its TLB hint, then wins across causes.
      reset()
      val blockedOld = allocate(11, 11)
      allocate(30, 30)
      allocate(31, 31)
      val readyYoung = allocate(20, 20)
      blockedOld.index % 3 shouldBe readyYoung.index % 3
      result(0, blockedOld, Some(LoadReplayCauses.C_TM))
      result(1, readyYoung, Some(LoadReplayCauses.C_DM))
      finishResults()
      dut.clock.step(2)
      expectReplay(readyYoung)
      fire(readyYoung)
      dut.clock.step(2)
      noReplay()
      result(0, readyYoung, Some(LoadReplayCauses.C_DM))
      dut.io.fast_tlb_hint.valid.poke(true.B)
      dut.io.fast_tlb_hint.bits.id.poke(1.U)
      finishResults()
      dut.io.fast_tlb_hint.valid.poke(false.B)
      expectReplay(blockedOld)
      fire(blockedOld)
      expectReplay(readyYoung)

      // Recovery retains exact ldWbPtr matching, including the wrap bit.
      reset()
      dut.io.robHeadPtr.value.poke(10.U)
      dut.io.robHeadPtr.isFormer.poke(true.B)
      dut.io.robHeadIsLoad.poke(true.B)
      dut.io.ldWbPtr.value.poke(11.U)
      dut.clock.step(2050)
      dut.io.specialMode.expect(true.B)
      val target = allocate(11, 11)
      allocate(30, 30)
      allocate(31, 31)
      val nonTarget = allocate(12, 12)
      result(0, target, Some(LoadReplayCauses.C_BC))
      result(1, nonTarget, Some(LoadReplayCauses.C_BC))
      finishResults()
      dut.clock.step(2)
      expectReplay(target)
      fire(target)
      dut.clock.step(2)
      noReplay()
      dut.io.ldWbPtr.value.poke(nonTarget.lq.U)
      dut.io.ldWbPtr.flag.poke(true.B)
      dut.clock.step(2)
      noReplay()
      dut.io.ldWbPtr.flag.poke(false.B)
      dut.clock.step(2)
      expectReplay(nonTarget)
    }
  }
}
