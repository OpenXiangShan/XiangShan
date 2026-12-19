package prism

import chisel3._
import chisel3.util._
import chisel3.simulator.scalatest.ChiselSim
import freechips.rocketchip.diplomacy.AddressSet
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import scala.collection.mutable
import utility.{PerfCounterOptions, PerfCounterOptionsKey, XSPerfLevel}
import xscache.chi._
import xscache.coupledL2.L2Param
import xscache.openLLC._
import xscache.prism._

class PrismRouteHarness(implicit p: Parameters) extends Module {
  val io = IO(new Bundle {
    val request = Flipped(Decoupled(new CHIREQ))
    val origin = Input(new PrismOrigin)
    val mmioReady = Input(Bool())
    val memoryReady = Input(Bool())
    val mmio = Valid(new CHIREQ)
    val mmioOrigin = Output(new PrismOrigin)
    val memory = Valid(new CHIREQ)
    val load = Output(Vec(4, Bool()))
    val initialized = Output(Bool())
  })
  val source = Module(new TransmitterLinkMonitor((new PrismLinkRecord).getWidth))
  source.io.in.tx.req <> io.request
  source.io.in.tx.rsp.valid := false.B
  source.io.in.tx.rsp.bits := 0.U.asTypeOf(source.io.in.tx.rsp.bits)
  source.io.in.tx.dat.valid := false.B
  source.io.in.tx.dat.bits := 0.U.asTypeOf(source.io.in.tx.dat.bits)
  source.io.in.rx.rsp.ready := true.B
  source.io.in.rx.dat.ready := true.B
  source.io.in.rx.snp.ready := true.B
  val record = Wire(new PrismLinkRecord)
  record.origin := io.origin
  record.address := io.request.bits.addr
  record.transaction := io.request.bits.txnID
  record.source := io.request.bits.srcID
  source.io.sidebandIn.get := record.asUInt
  val transmitted = Wire(Valid(new PrismLinkRecord))
  transmitted.valid := source.io.out.tx.req.flitv
  transmitted.bits := source.io.sidebandOut.get.asTypeOf(new PrismLinkRecord)

  val llcRecord = Wire(Valid(new PrismLinkRecord))
  val mmioRecord = Wire(Valid(new PrismLinkRecord))
  val routes = mutable.Map(AddressSet(0x80000000L, 0x7fffffffL) -> 0x40,
    AddressSet(0, 0x7fffffffL) -> 0x41)
  val routed = TargetBinder.route(source.io.out, routes, Some(transmitted),
    mutable.Map(0x40 -> llcRecord, 0x41 -> mmioRecord))

  val llc = Module(new OpenLLC)
  llc.io.nodeID := 0x40.U
  llc.io.rn.head <> routed(0x40)
  llc.io.debugTopDown.robHeadPaddr.foreach { address =>
    address.valid := false.B
    address.bits := 0.U
  }
  val prism = llc.io.prism.get
  prism.origin := llcRecord
  prism.metadata.valid := false.B
  prism.metadata.bits := 0.U.asTypeOf(prism.metadata.bits)
  prism.metadataResult.ready := true.B
  prism.commit.valid := false.B
  prism.commit.bits := 0.U.asTypeOf(prism.commit.bits)
  for (bank <- 0 until 4) {
    prism.partition(bank).valid := false.B
    prism.partition(bank).bits := 0.U.asTypeOf(prism.partition(bank).bits)
    prism.partitionResult(bank).ready := true.B
  }
  io.load := prism.load
  io.initialized := prism.initialized

  val mmio = Module(new ReceiverLinkMonitor((new PrismLinkRecord).getWidth))
  mmio.io.in <> routed(0x41)
  mmio.io.sidebandIn.get := mmioRecord.bits.asUInt
  mmio.io.out.tx.req.ready := io.mmioReady
  mmio.io.out.tx.rsp.ready := true.B
  mmio.io.out.tx.dat.ready := true.B
  mmio.io.out.rx.snp.valid := false.B
  mmio.io.out.rx.snp.bits := 0.U.asTypeOf(mmio.io.out.rx.snp.bits)
  mmio.io.out.rx.rsp.valid := false.B
  mmio.io.out.rx.rsp.bits := 0.U.asTypeOf(mmio.io.out.rx.rsp.bits)
  mmio.io.out.rx.dat.valid := false.B
  mmio.io.out.rx.dat.bits := 0.U.asTypeOf(mmio.io.out.rx.dat.bits)
  io.mmio.valid := mmio.io.out.tx.req.fire
  io.mmio.bits := mmio.io.out.tx.req.bits
  io.mmioOrigin := mmio.io.sidebandOut.get.asTypeOf(new PrismLinkRecord).origin

  val memory = Module(new ReceiverLinkMonitor)
  llc.io.sn.connect(memory.io.in)
  memory.io.out.tx.req.ready := io.memoryReady
  memory.io.out.tx.rsp.ready := true.B
  memory.io.out.tx.dat.ready := true.B
  memory.io.out.rx.snp.valid := false.B
  memory.io.out.rx.snp.bits := 0.U.asTypeOf(memory.io.out.rx.snp.bits)
  memory.io.out.rx.rsp.valid := false.B
  memory.io.out.rx.rsp.bits := 0.U.asTypeOf(memory.io.out.rx.rsp.bits)
  memory.io.out.rx.dat.valid := false.B
  memory.io.out.rx.dat.bits := 0.U.asTypeOf(memory.io.out.rx.dat.bits)
  io.memory.valid := memory.io.out.tx.req.fire
  io.memory.bits := memory.io.out.tx.req.bits
}

class PrismRouteTest extends AnyFlatSpec with ChiselSim {
  private implicit val parameters: Parameters = Parameters.empty.alterPartial {
    case PerfCounterOptionsKey => PerfCounterOptions(false, false, XSPerfLevel.NORMAL, 0)
    case OpenLLCParamKey => OpenLLCParam(ways = 16, sets = 8, banks = 4, fullAddressBits = 48,
      clientCaches = Seq(L2Param(sets = 4, ways = 4)), hartIds = Seq(0), enablePerf = false,
      enableCHILog = false, elaboratedTopDown = false, prism = Some(PrismParams(moduleTestGeometry = true)))
  }
  behavior of "PRISM routed origin"

  it should "preserve identity through target routing and count only the corresponding LLC loads" in {
    simulate(new PrismRouteHarness) { dut =>
      def zero(data: Data): Unit = data match {
        case value: Bool => value.poke(false.B)
        case value: UInt => value.poke(0.U)
        case value: Aggregate => value.getElements.foreach(zero)
      }
      zero(dut.io.request.bits)
      zero(dut.io.origin)
      dut.io.request.valid.poke(false.B)
      dut.io.memoryReady.poke(false.B)
      dut.io.mmioReady.poke(false.B)
      var startup = 0
      while (!dut.io.initialized.peek().litToBoolean && startup < 20000) {
        dut.clock.step()
        startup += 1
      }
      assert(startup < 20000)
      var sent = 0
      var mmioReceived = 0
      var memoryReceived = 0
      var loads = 0
      val expectedMmio = mutable.Queue.empty[(Int, BigInt)]
      val memoryAddresses = mutable.Set.empty[BigInt]
      var cycles = 0
      while ((sent < 24 || mmioReceived < 12 || memoryReceived < 12) && cycles < 5000) {
        val isMmio = (sent & 1) != 0
        val index = sent / 2
        val address = (if (isMmio) BigInt(0x10000000L) else BigInt(0x80000000L)) + index * 64
        val pc = BigInt("ffffffc000100000", 16) + sent * 4
        dut.io.request.valid.poke((sent < 24).B)
        dut.io.request.bits.opcode.poke(7.U) // ReadUnique
        dut.io.request.bits.addr.poke(address.U)
        dut.io.request.bits.txnID.poke(sent.U)
        dut.io.request.bits.srcID.poke(0.U)
        dut.io.request.bits.size.poke(6.U)
        dut.io.origin.pc.poke(pc.U)
        dut.io.origin.pcValid.poke(true.B)
        dut.io.origin.isLoad.poke((index % 3 != 0).B)
        dut.io.origin.isFetch.poke((index % 3 == 2).B)
        dut.io.mmioReady.poke((cycles > 50 && cycles % 17 >= 7).B)
        dut.io.memoryReady.poke((cycles > 70 && cycles % 13 >= 5).B)
        if (sent < 24 && dut.io.request.ready.peek().litToBoolean) {
          if (isMmio) expectedMmio.enqueue((sent, pc))
          sent += 1
        }
        if (dut.io.mmio.valid.peek().litToBoolean) {
          val (id, expectedPc) = expectedMmio.dequeue()
          dut.io.mmio.bits.txnID.expect(id.U)
          dut.io.mmioOrigin.pc.expect(expectedPc.U)
          dut.io.mmioOrigin.isLoad.expect((id / 2 % 3 != 0).B)
          mmioReceived += 1
        }
        if (dut.io.memory.valid.peek().litToBoolean) {
          val observed = dut.io.memory.bits.addr.peek().litValue
          assert(observed >= 0x80000000L && !memoryAddresses(observed))
          memoryAddresses += observed
          memoryReceived += 1
        }
        loads += dut.io.load.map(_.peek().litToBoolean).count(identity)
        dut.clock.step()
        cycles += 1
      }
      dut.io.request.valid.poke(false.B)
      for (_ <- 0 until 20) {
        loads += dut.io.load.map(_.peek().litToBoolean).count(identity)
        dut.clock.step()
      }
      assert(sent == 24 && mmioReceived == 12 && memoryReceived == 12)
      assert(expectedMmio.isEmpty && loads == 8)
    }
  }
}
