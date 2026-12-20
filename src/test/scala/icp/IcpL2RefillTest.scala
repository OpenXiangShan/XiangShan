package icp

import chisel3._
import chisel3.experimental.UnlocatableSourceInfo
import chisel3.reflect.DataMirror
import chisel3.simulator.scalatest.ChiselSim
import chisel3.util._
import freechips.rocketchip.diplomacy.{AddressSet, IdRange, RegionType, TransferSizes}
import freechips.rocketchip.tile.MaxHartIdBits
import freechips.rocketchip.tilelink._
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import utility.{LogUtilsOptions, LogUtilsOptionsKey, PerfCounterOptions, PerfCounterOptionsKey, XSPerfLevel}
import xscache.chi.{CHIIssue, Issue}
import xscache.common.BankBitsKey
import xscache.coupledL2._
import xscache.icp._

class IcpL2RefillHarness(implicit p: Parameters) extends MainPipe {
  val training = IO(new Bundle {
    val capture = Flipped(Vec(2, Valid(new IcpTargetCapture(mshrsAll))))
    val descriptor = Decoupled(new IcpFillDescriptor)
    val extract = Flipped(Decoupled(new IcpExtract))
    val value = Decoupled(new IcpExtractedValue)
  })
  val tracker = Module(new IcpFillTracker(mshrsAll, 2, 1, 2, 1 + p(SliceIdKey)))
  tracker.io.capture := training.capture
  tracker.io.fill(0) := io.icpFill.get
  tracker.io.flush := io.icpControl.get.flush || !io.icpControl.get.enable
  training.descriptor <> tracker.io.descriptor
  tracker.io.extract <> training.extract
  training.value <> tracker.io.value
}

class IcpL2RefillTest extends AnyFlatSpec with ChiselSim {
  private val client = TLMasterPortParameters.v1(Seq(TLMasterParameters.v1(
    name = "dcache", sourceId = IdRange(0, 16), supportsProbe = TransferSizes(64, 64)
  )))
  private val manager = TLSlavePortParameters.v1(
    Seq(TLSlaveParameters.v1(
      address = Seq(AddressSet(0, (BigInt(1) << 48) - 1)), regionType = RegionType.CACHED,
      supportsAcquireB = TransferSizes(64, 64), supportsAcquireT = TransferSizes(64, 64),
      supportsGet = TransferSizes(1, 64), supportsPutFull = TransferSizes(1, 64),
      supportsPutPartial = TransferSizes(1, 64), supportsHint = TransferSizes(1, 64)
    )), beatBytes = 32, endSinkId = 16
  )
  private implicit val parameters: Parameters = Parameters.empty.alterPartial {
    case L2ParamKey => L2Param(icp = true, sets = 64, ways = 4, mshrs = 4,
      enablePerf = false, enableRollingDB = false, elaboratedTopDown = false)
    case EdgeInKey => new TLEdgeIn(client, manager, Parameters.empty, UnlocatableSourceInfo)
    case EdgeOutKey => new TLEdgeOut(client, manager, Parameters.empty, UnlocatableSourceInfo)
    case BankBitsKey => 2
    case SliceIdKey => 2
    case MaxHartIdBits => 1
    case CHIIssue => Issue.Eb
    case LogUtilsOptionsKey => LogUtilsOptions(false, false, false)
    case PerfCounterOptionsKey => PerfCounterOptions(false, false, XSPerfLevel.NORMAL, 0)
  }

  behavior of "CoupledL2 ICP refill"

  it should "settle a successful replacement grant before its deferred data write and survive retry and flush" in {
    simulate(new IcpL2RefillHarness) { dut =>
      def zero(data: Data): Unit = data match {
        case value: Bool => value.poke(false.B)
        case value: UInt => value.poke(0.U)
        case value: Aggregate => value.getElements.foreach(zero)
      }
      def zeroInputs(data: Data): Unit = data match {
        case value: Aggregate => value.getElements.foreach(zeroInputs)
        case value if DataMirror.directionOf(value) == ActualDirection.Input => zero(value)
        case _ =>
      }
      zeroInputs(dut.io)
      zeroInputs(dut.training)
      val control = dut.io.icpControl.get
      control.enable.poke(true.B)
      control.context.poke(7.U)
      control.transaction.poke(9.U)
      dut.io.toSourceD.ready.poke(true.B)
      dut.io.toTXREQ.ready.poke(true.B)
      dut.io.toTXRSP.ready.poke(true.B)
      dut.io.toTXDAT.ready.poke(true.B)
      dut.io.l1Hint.ready.poke(true.B)
      dut.clock.step(70)

      val task = dut.io.taskFromArb_s2
      val refill = dut.io.icpFill.get
      val completed = dut.io.icpCompleted.get
      val tag = BigInt(0x12345)
      val set = 13
      val newLine = (((tag << 6) | set) << 2) | 2
      val originalData = (BigInt(0xdeadbeefL) << 32) | 0x12345678

      def grant(id: Int, generation: Int, victimValid: Boolean, retry: Boolean = false,
                merged: Boolean = false): Unit = {
        zero(task.bits)
        task.bits.channel.poke(1.U)
        task.bits.opcode.poke(TLMessages.HintAck)
        task.bits.mshrTask.poke(true.B)
        task.bits.mshrId.poke(1.U)
        task.bits.icpMshrGeneration.get.poke(generation.U)
        task.bits.tag.poke(tag.U)
        task.bits.set.poke(set.U)
        task.bits.replTask.poke(true.B)
        task.bits.tagWen.poke(true.B)
        task.bits.metaWen.poke(true.B)
        task.bits.dsWen.poke(true.B)
        task.bits.meta.state.poke(MetaData.TIP)
        val origin = task.bits.icpOrigin.get
        origin.icp.poke(true.B)
        origin.destination.poke(1.U)
        origin.requestId.poke(id.U)
        origin.context.poke(7.U)
        origin.transaction.poke(9.U)
        task.bits.mergeA.poke(merged.B)
        task.bits.mshrRetry.poke(merged.B)
        if (merged) {
          task.bits.aMergeTask.opcode.poke(TLMessages.AcquireBlock)
          task.bits.aMergeTask.meta.state.poke(MetaData.BRANCH)
          val demand = task.bits.aMergeTask.icpOrigin.get
          demand.demand.poke(true.B)
          demand.pcValid.poke(true.B)
          demand.pc.poke(0x80000100L.U)
          demand.sizeValid.poke(true.B)
          demand.lgSize.poke(2.U)
          demand.offset.poke(4.U)
        }
        task.valid.poke(true.B)
        dut.clock.step()
        task.valid.poke(false.B)
        dut.io.replResp.valid.poke(true.B)
        dut.io.replResp.bits.validHold.poke(true.B)
        dut.io.replResp.bits.retry.poke(retry.B)
        dut.io.replResp.bits.meta.state.poke((if (victimValid) MetaData.TIP else MetaData.INVALID))
        dut.io.replResp.bits.way.poke(2.U)
        dut.io.dirReplWayOH_s3.poke(4.U)
        dut.io.refillBufResp_s3.valid.poke(true.B)
        dut.io.refillBufResp_s3.bits.data.poke(originalData.U)
        dut.io.releaseBufResp_s3.valid.poke(true.B)
        dut.io.releaseBufResp_s3.bits.data.poke((originalData + 1).U)
      }
      def expectSettlement(id: Int, generation: Int): Unit = {
        assert(completed.valid.peek().litToBoolean, s"grant request $id has no ICP completion")
        completed.valid.expect(true.B)
        completed.bits.requestId.expect(id.U)
        completed.bits.context.expect(7.U)
        completed.bits.transaction.expect(9.U)
        completed.bits.event.expect(IcpCompletionEvent.filled)
        refill.valid.expect(true.B)
        refill.bits.mshr.expect(1.U)
        refill.bits.generation.expect(generation.U)
        refill.bits.line.expect(newLine.U)
        refill.bits.data.expect(originalData.U)
        refill.bits.usable.expect(true.B)
        dut.io.tagWReq.valid.expect(true.B)
        dut.io.tagWReq.bits.wayOH.expect(4.U)
      }
      def drain(): Unit = {
        dut.clock.step()
        zero(dut.io.replResp)
        for (_ <- 0 until 8) {
          completed.valid.expect(false.B)
          refill.valid.expect(false.B)
          dut.clock.step()
        }
      }

      grant(1, 1, victimValid = false)
      withClue("invalid victim grant ") { expectSettlement(1, 1) }
      dut.io.toDS.req_s3.bits.wen.expect(true.B)
      drain()

      grant(2, 2, victimValid = true)
      withClue("valid victim grant ") { expectSettlement(2, 2) }
      dut.io.toDS.req_s3.valid.expect(true.B)
      dut.io.toDS.req_s3.bits.wen.expect(false.B)
      drain()

      grant(3, 3, victimValid = true, retry = true)
      completed.valid.expect(false.B)
      refill.valid.expect(false.B)
      dut.io.tagWReq.valid.expect(false.B)
      drain()
      grant(3, 3, victimValid = true)
      expectSettlement(3, 3)
      drain()

      // The merged demand keeps the original service value while the victim writeback is delayed.
      val capture = dut.training.capture(0)
      capture.valid.poke(true.B)
      capture.bits.allocate.poke(true.B)
      capture.bits.mshr.poke(1.U)
      capture.bits.generation.poke(4.U)
      capture.bits.line.poke(newLine.U)
      capture.bits.context.poke(7.U)
      capture.bits.transaction.poke(9.U)
      capture.bits.target.valid.poke(true.B)
      capture.bits.target.pcTag.poke(0x123.U)
      capture.bits.target.offset.poke(4.U)
      capture.bits.target.lgSize.poke(2.U)
      capture.bits.target.sizeValid.poke(true.B)
      capture.bits.target.demand.poke(true.B)
      dut.clock.step()
      capture.valid.poke(false.B)
      grant(4, 4, victimValid = true, merged = true)
      expectSettlement(4, 4)
      drain()
      dut.training.descriptor.valid.expect(true.B)
      dut.training.descriptor.bits.pcTag.expect(0x123.U)
      dut.training.descriptor.bits.demand.expect(true.B)
      dut.training.descriptor.bits.offset.expect(4.U)
      val token = dut.training.descriptor.bits.token.elements.map { case (name, value: UInt) =>
        name -> value.peek().litValue
      }
      dut.training.descriptor.ready.poke(true.B)
      dut.clock.step()
      dut.training.descriptor.ready.poke(false.B)
      dut.io.refillBufResp_s3.bits.data.poke((originalData + (BigInt(1) << 32)).U)
      dut.training.extract.bits.token.elements.foreach { case (name, value: UInt) =>
        value.poke(token(name).U)
      }
      dut.training.extract.bits.mask.poke((BigInt(1) << 4).U)
      dut.training.extract.bits.lgSize.poke(2.U)
      dut.training.extract.bits.signed.poke(false.B)
      dut.training.extract.valid.poke(true.B)
      dut.clock.step()
      dut.training.extract.valid.poke(false.B)
      dut.training.value.valid.expect(true.B)
      dut.training.value.bits.valueValid.expect(true.B)
      dut.training.value.bits.value.expect(0xdeadbeefL.U)
      dut.training.value.bits.last.expect(true.B)
      dut.training.value.ready.poke(true.B)
      dut.clock.step()
      dut.training.value.ready.poke(false.B)
      dut.training.descriptor.valid.expect(false.B)

      grant(5, 5, victimValid = true)
      control.flush.poke(true.B)
      control.context.poke(8.U)
      control.transaction.poke(10.U)
      expectSettlement(5, 5)
      drain()
      control.flush.poke(false.B)

      zero(task.bits)
      task.bits.mshrTask.poke(true.B)
      task.bits.txChannel.poke(1.U)
      task.bits.chiOpcode.get.poke(0x0d.U) // Evict writes the retained new line after victim handling.
      task.bits.tag.poke((tag - 1).U)
      task.bits.set.poke(set.U)
      task.bits.replTask.poke(true.B)
      task.bits.dsWen.poke(true.B)
      task.valid.poke(true.B)
      dut.clock.step()
      task.valid.poke(false.B)
      completed.valid.expect(false.B)
      refill.valid.expect(false.B)
      dut.io.toDS.req_s3.bits.wen.expect(true.B)
      drain()
    }
  }
}
