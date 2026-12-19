package prism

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
import utility.{MemReqSource, PerfCounterOptions, PerfCounterOptionsKey, XSPerfLevel}
import xscache.chi.DecoupledPortIO
import xscache.common.BankBitsKey
import xscache.coupledL2._
import xscache.coupledL2.prefetch.{PrefetchReceiverParams, PrefetchReq}
import xscache.prism._

object PrismL2TestParameters {
  def apply(trace: Boolean = false): Parameters = {
    val client = TLMasterPortParameters.v2(Seq(TLMasterParameters.v1(
      name = "dcache", sourceId = IdRange(0, 16), supportsProbe = TransferSizes(64))),
      channelBytes = TLChannelBeatBytes(32), requestFields = Seq(PrismOriginField(), utility.ReqSourceField()))
    val manager = TLSlavePortParameters.v1(Seq(TLSlaveParameters.v1(
      address = Seq(AddressSet(0, (BigInt(1) << 48) - 1)), regionType = RegionType.CACHED,
      supportsAcquireT = TransferSizes(64), supportsAcquireB = TransferSizes(64),
      supportsGet = TransferSizes(1, 64), supportsHint = TransferSizes(64))),
      beatBytes = 32, endSinkId = 256, requestKeys = Seq(PrismOriginKey, utility.ReqSourceKey))
    val base = Parameters.empty.alterPartial {
      case L2ParamKey => L2Param(sets = 8, ways = 4, mshrs = 4,
        clientCaches = Seq(L1Param()), prefetch = Seq(PrefetchReceiverParams()),
        prism = Some(PrismParams(moduleTestGeometry = true, trace = trace)), enablePerf = false, enableRollingDB = false,
        enableMonitor = false, enableTLLog = false, enableCHILog = false, elaboratedTopDown = false)
      case BankBitsKey => 2
      case SliceIdKey => 0
      case MaxHartIdBits => 1
      case PerfCounterOptionsKey => PerfCounterOptions(false, false, XSPerfLevel.NORMAL, 0)
    }
    base.alterPartial {
      case EdgeInKey => new TLEdgeIn(client, manager, base, UnlocatableSourceInfo)
      case EdgeOutKey => new TLEdgeOut(client, manager, base, UnlocatableSourceInfo)
    }
  }
}

class PrismL2PermissionHarness(implicit val p: Parameters) extends Module {
  private val dimensions = new HasCoupledL2Parameters { val p: Parameters = PrismL2PermissionHarness.this.p }
  val io = IO(new Bundle {
    val cpu = Flipped(new TLBundle(dimensions.edgeIn.bundle))
    val prefetch = Flipped(Decoupled(new PrefetchReq))
    val permission = Input(new PrismPermission)
    val downstream = new DecoupledPortIO
    val demand = Valid(new PrismDemand)
    val merged = Valid(new PrismDemand)
    val eviction = Valid(UInt(42.W))
    val allocated = Output(UInt(4.W))
    val commit = Output(Bool())
    val cancel = Output(Bool())
  })
  val slice = Module(new Slice)
  def tieInputs(data: Data): Unit = data match {
    case aggregate: Aggregate => aggregate.getElements.foreach(tieInputs)
    case leaf if DataMirror.directionOf(leaf) == ActualDirection.Input => leaf := 0.U.asTypeOf(leaf)
    case _ =>
  }
  tieInputs(slice.io)
  slice.io.in <> io.cpu
  // CoupledL2 restores the bank bits on the outward TileLink B channel.
  io.cpu.b.bits.address := dimensions.restoreAddress(slice.io.in.b.bits.address, 0)
  slice.io.out <> io.downstream
  slice.io.sliceId := 0.U
  slice.io.l1Hint.ready := true.B
  slice.io.error.ready := true.B
  slice.io.prefetch.get.req <> io.prefetch
  slice.io.prefetch.get.train.ready := true.B
  slice.io.prefetch.get.resp.ready := true.B
  slice.io_prismPermission.get := io.permission
  slice.io_pCrd.foreach(_.grant := false.B)
  io.demand := slice.io_prismDemand.get
  io.merged := slice.io_prismMerged.get
  io.eviction := slice.io_prismEviction.get
  io.allocated := PopCount(chisel3.util.experimental.BoringUtils.bore(slice.mshrCtl.io.msInfo).map(_.valid))
  io.commit := chisel3.util.experimental.BoringUtils.bore(slice.txreq.io.prismCommit.get.valid)
  io.cancel := chisel3.util.experimental.BoringUtils.bore(slice.txreq.io.prismCancel.get.valid)
}

class PrismL2PermissionTest extends AnyFlatSpec with ChiselSim {
  private implicit val parameters: Parameters = PrismL2TestParameters()
  behavior of "PRISM L2 permission cancellation"

  it should "cancel uncommitted misses through the real Slice and preserve an ordinary demand" in {
    simulate(new PrismL2PermissionHarness) { dut =>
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
      dut.io.downstream.tx.req.ready.poke(false.B)
      dut.io.downstream.tx.rsp.ready.poke(true.B)
      dut.io.downstream.tx.dat.ready.poke(true.B)
      dut.io.downstream.rx.snp.valid.poke(false.B)
      dut.io.downstream.rx.rsp.valid.poke(false.B)
      dut.io.downstream.rx.dat.valid.poke(false.B)
      zero(dut.io.downstream.rx.snp.bits)
      zero(dut.io.downstream.rx.rsp.bits)
      zero(dut.io.downstream.rx.dat.bits)
      dut.clock.step(40)

      var epoch = 0
      var cancelled = 0
      for (delay <- 0 to 16) {
        val address = BigInt(0x80000000L) + delay * 256
        zero(dut.io.prefetch.bits)
        dut.io.prefetch.bits.tag.poke((address >> 9).U)
        dut.io.prefetch.bits.set.poke(((address >> 6) & 7).U)
        dut.io.prefetch.bits.pfSource.poke(MemReqSource.Prefetch2L2PRISM.id.U)
        dut.io.prefetch.bits.prismSource.get.poke(1.U)
        dut.io.prefetch.bits.prismTicket.get.sequence.poke((delay + 1).U)
        dut.io.prefetch.bits.prismTicket.get.permissionEpoch.poke(epoch.U)
        dut.io.prefetch.bits.prismPermissionEpoch.get.poke(epoch.U)
        dut.io.prefetch.valid.poke(true.B)
        var cycles = 0
        while (!dut.io.prefetch.ready.peek().litToBoolean && cycles < 80) {
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 80)
        dut.clock.step()
        dut.io.prefetch.valid.poke(false.B)
        dut.clock.step(delay)
        dut.io.permission.kill.poke(true.B)
        dut.io.downstream.tx.req.ready.poke(true.B)
        dut.io.downstream.tx.req.valid.expect(false.B)
        if (dut.io.cancel.peek().litToBoolean) cancelled += 1
        dut.clock.step()
        epoch += 1
        dut.io.permission.epoch.poke(epoch.U)
        dut.io.permission.kill.poke(false.B)
        for (_ <- 0 until 32) {
          dut.io.downstream.tx.req.valid.expect(false.B)
          dut.io.commit.expect(false.B)
          if (dut.io.cancel.peek().litToBoolean) cancelled += 1
          dut.clock.step()
        }
        dut.io.allocated.expect(0.U)
        dut.io.downstream.tx.req.ready.poke(false.B)
      }
      assert(cancelled > 0, "the test must reach the TXREQ cancellation path")

      dut.io.cpu.a.bits.opcode.poke(TLMessages.Get)
      dut.io.cpu.a.bits.address.poke(0x90000000L.U)
      dut.io.cpu.a.bits.size.poke(6.U)
      dut.io.cpu.a.bits.mask.poke(((BigInt(1) << 32) - 1).U)
      dut.io.cpu.a.valid.poke(true.B)
      var cycles = 0
      while (!dut.io.cpu.a.ready.peek().litToBoolean && cycles < 80) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 80)
      dut.clock.step()
      dut.io.cpu.a.valid.poke(false.B)
      dut.io.permission.kill.poke(true.B)
      dut.io.downstream.tx.req.ready.poke(true.B)
      cycles = 0
      while (!dut.io.downstream.tx.req.valid.peek().litToBoolean && cycles < 80) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 80, "ordinary demand must progress during PRISM revocation")
      dut.io.downstream.tx.req.bits.addr.expect(0x90000000L.U)
      dut.io.commit.expect(false.B)
      dut.clock.step()
    }
  }
}
