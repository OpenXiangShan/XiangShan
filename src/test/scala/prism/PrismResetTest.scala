package prism

import chisel3._
import chisel3.util._
import chisel3.util.experimental.BoringUtils
import chisel3.simulator.scalatest.ChiselSim
import device.standalone.StandAloneDebugModule
import freechips.rocketchip.devices.debug.DebugModuleKey
import freechips.rocketchip.diplomacy._
import freechips.rocketchip.tilelink.TLMessages
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import top.{DefaultConfig, PrismDefaultConfig, PrismTraceConfig}

/** The production DebugModule wrapper, DTM and both DM clock domains. */
class PrismDebugHarness(implicit p: Parameters) extends Module {
  val io = IO(new Bundle {
    val tck = Input(Bool())
    val tms = Input(Bool())
    val tdi = Input(Bool())
    val tapReset = Input(Bool())
    val tdo = Output(Bool())
    val hartInReset = Input(Bool())
    val hartReset = Output(Bool())
    val hartResetPort = Output(Bool())
    val halt = Output(Bool())
    val resume = Output(Bool())
    val active = Output(Bool())
    val ndreset = Output(Bool())
    val notification = Flipped(Decoupled(UInt(12.W)))
    val notificationsCompleted = Output(UInt(32.W))
    val busMasterActivity = Output(Bool())
  })
  val device = LazyModule(new StandAloneDebugModule(useTL = true,
    baseAddress = BigInt("38020000", 16), addrWidth = 48, dataWidth = 64, hartNum = 1))
  val dm = Module(device.module)
  dm.io.clock := clock
  dm.io.reset := reset.asAsyncReset
  dm.io.debugIO.clock := clock
  dm.io.debugIO.reset := reset.asAsyncReset
  dm.io.debugIO.dmactiveAck := dm.io.debugIO.dmactive
  dm.io.resetCtrl.hartIsInReset(0) := io.hartInReset
  dm.io.debugIO.disableDebug.foreach(_ := false.B)
  require(dm.io.debugIO.extTrigger.isEmpty)
  val tap = dm.io.debugIO.systemjtag.get
  tap.jtag.TCK := io.tck.asClock
  tap.jtag.TMS := io.tms
  tap.jtag.TDI := io.tdi
  tap.reset := (reset.asBool || io.tapReset).asAsyncReset
  tap.mfr_id := 0x489.U
  tap.part_number := 0x1234.U
  tap.version := 1.U
  io.tdo := tap.jtag.TDO.data
  io.active := dm.io.debugIO.dmactive
  io.ndreset := dm.io.debugIO.ndreset
  io.hartResetPort := dm.io.resetCtrl.hartResetReq.nonEmpty.B
  io.hartReset := dm.io.resetCtrl.hartResetReq.map(_(0)).getOrElse(false.B)
  io.halt := device.int.getWrappedValue.head.head
  val resumeRequests = BoringUtils.bore(device.debugModule.debug.dmInner.dmInner.module.resumeReqRegs)
  io.resume := resumeRequests(0)

  val bus = device.tlnode.get.getWrappedValue.head
  bus.a.valid := io.notification.valid
  bus.a.bits := 0.U.asTypeOf(bus.a.bits)
  bus.a.bits.opcode := TLMessages.PutFullData
  bus.a.bits.size := 2.U
  bus.a.bits.address := BigInt("38020000", 16).U | io.notification.bits
  bus.a.bits.mask := 0xf.U
  io.notification.ready := bus.a.ready
  bus.b.ready := true.B
  bus.c.valid := false.B
  bus.c.bits := 0.U.asTypeOf(bus.c.bits)
  bus.d.ready := true.B
  bus.e.valid := false.B
  bus.e.bits := 0.U.asTypeOf(bus.e.bits)
  val notificationsCompleted = RegInit(0.U(32.W))
  when(bus.d.fire) { notificationsCompleted := notificationsCompleted + 1.U }
  io.notificationsCompleted := notificationsCompleted
  when(bus.d.fire) { assert(!bus.d.bits.denied && !bus.d.bits.corrupt) }

  val master = device.tlmasternode.get.getWrappedValue.head
  val response = Module(new Queue(chiselTypeOf(master.d.bits), 1))
  response.io.enq.valid := master.a.valid
  master.a.ready := response.io.enq.ready
  response.io.enq.bits := 0.U.asTypeOf(master.d.bits)
  response.io.enq.bits.opcode := Mux(master.a.bits.opcode === TLMessages.Get,
    TLMessages.AccessAckData, TLMessages.AccessAck)
  response.io.enq.bits.size := master.a.bits.size
  response.io.enq.bits.source := master.a.bits.source
  master.d <> response.io.deq
  master.b.valid := false.B
  master.b.bits := 0.U.asTypeOf(master.b.bits)
  master.c.ready := true.B
  master.e.ready := true.B
  io.busMasterActivity := master.a.fire
}

class PrismResetTest extends AnyFlatSpec with ChiselSim {
  behavior of "PRISM production Debug Module capabilities"

  it should "disable optional hart reset throughout the PRISM configuration family" in {
    val ordinary = new DefaultConfig(1).toInstance
    assert(ordinary(DebugModuleKey).exists(_.hasHartResets))
    val configs = Seq(new PrismDefaultConfig(1), new PrismTraceConfig(1),
      new PrismShortTraceConfig(1), new PrismRecordConfig(1))
    configs.foreach { config =>
      val params = config.toInstance(DebugModuleKey).get
      assert(!params.hasHartResets && params.hasBusMaster)
    }
  }

  for (prism <- Seq(true, false)) {
    it should s"probe hartreset through real JTAG and preserve halt, resume and ndmreset with prism=$prism" in {
      implicit val parameters: Parameters =
        (if (prism) new PrismDefaultConfig(1) else new DefaultConfig(1)).toInstance
      simulate(new PrismDebugHarness) { dut =>
        dut.io.tck.poke(false.B)
        dut.io.tms.poke(true.B)
        dut.io.tdi.poke(false.B)
        dut.io.tapReset.poke(true.B)
        dut.io.hartInReset.poke(false.B)
        dut.io.notification.valid.poke(false.B)
        dut.io.notification.bits.poke(0.U)

        def tick(tms: Boolean, tdi: Boolean = false): Boolean = {
          dut.io.tck.poke(false.B)
          dut.io.tms.poke(tms.B)
          dut.io.tdi.poke(tdi.B)
          dut.clock.step(3)
          val result = dut.io.tdo.peek().litToBoolean
          dut.io.busMasterActivity.expect(false.B)
          dut.io.tck.poke(true.B)
          dut.clock.step(3)
          result
        }
        def idle(): Unit = for (_ <- 0 until 12) tick(false)
        def scan(value: BigInt, width: Int, instruction: Boolean = false): BigInt = {
          tick(true)
          if (instruction) tick(true)
          tick(false)
          tick(false)
          var result = BigInt(0)
          for (bit <- 0 until width) {
            if (tick(bit == width - 1, value.testBit(bit))) result = result.setBit(bit)
          }
          tick(true)
          tick(false)
          result
        }
        def dmi(address: Int, data: BigInt, operation: Int): BigInt = {
          scan((BigInt(address) << 34) | (data << 2) | operation, 41)
          idle()
          val result = scan(0, 41)
          idle()
          assert((result & 3) == 0, s"DMI response failed address=$address op=$operation response=$result")
          (result >> 2) & BigInt("ffffffff", 16)
        }
        def write(data: BigInt): Unit = { dmi(0x10, data, 2) }
        def read(address: Int): BigInt = dmi(address, 0, 1)
        def notify(offset: Int): Unit = {
          val target = dut.io.notificationsCompleted.peek().litValue + 1
          dut.io.notification.bits.poke(offset.U)
          dut.io.notification.valid.poke(true.B)
          var waited = 0
          while (!dut.io.notification.ready.peek().litToBoolean && waited < 200) {
            dut.clock.step()
            waited += 1
          }
          assert(waited < 200)
          dut.clock.step()
          dut.io.notification.valid.poke(false.B)
          waited = 0
          while (dut.io.notificationsCompleted.peek().litValue != target && waited < 200) {
            dut.clock.step()
            waited += 1
          }
          assert(waited < 200)
          dut.clock.step(12)
          dut.io.notificationsCompleted.expect(target.U)
        }

        for (_ <- 0 until 8) tick(true)
        dut.io.tapReset.poke(false.B)
        for (_ <- 0 until 8) tick(true)
        tick(false)
        scan(0x10, 5, instruction = true)
        val dtm = scan(0, 32)
        assert((dtm & 15) == 1 && ((dtm >> 4) & 63) == 7 && ((dtm >> 12) & 7) == 5,
          s"unexpected real DTM capabilities $dtm")
        scan(0x11, 5, instruction = true)
        write(1)
        dut.io.active.expect(true.B)
        write(BigInt("10000001", 16))
        val beforeReset = read(0x11)
        assert((beforeReset & BigInt("c0000", 16)) == 0)
        write(BigInt("20000001", 16))
        val probed = read(0x10)
        assert(probed.testBit(29) == !prism, s"hartreset probe mismatch $probed")
        dut.io.hartResetPort.expect((!prism).B)
        dut.io.hartReset.expect((!prism).B)
        write(1)
        dut.io.hartReset.expect(false.B)
        assert((read(0x11) & BigInt("c0000", 16)) == 0)

        write(BigInt("80000001", 16))
        dut.io.halt.expect(true.B)
        notify(0x100)
        assert((read(0x11) & 0x300) == 0x300)
        write(1)
        dut.io.halt.expect(false.B)
        write(BigInt("40000001", 16))
        dut.io.resume.expect(true.B)
        notify(0x108)
        dut.io.resume.expect(false.B)
        val resumed = read(0x11)
        assert((resumed & 0x300) == 0 && (resumed & 0x30000) == 0x30000)
        write(3)
        dut.io.ndreset.expect(true.B)
        write(1)
        dut.io.ndreset.expect(false.B)

        dut.io.hartInReset.poke(true.B)
        dut.clock.step(24)
        assert((read(0x11) & BigInt("c0000", 16)) == BigInt("c0000", 16))
        dut.io.hartInReset.poke(false.B)
        dut.clock.step(24)
        write(BigInt("10000001", 16))
        assert((read(0x11) & BigInt("c0000", 16)) == 0)
        println(s"PRISM real JTAG Debug Module PASS prism=$prism hartResetPort=${!prism}")
      }
    }
  }
}
