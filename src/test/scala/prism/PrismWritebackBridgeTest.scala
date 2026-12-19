package prism

import cc.xiangshan.openncb._
import chisel3._
import chisel3.util._
import chisel3.util.experimental.BoringUtils
import chisel3.simulator.scalatest.ChiselSim
import freechips.rocketchip.amba.axi4._
import freechips.rocketchip.diplomacy._
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import utility.{PerfCounterOptions, PerfCounterOptionsKey, XSPerfLevel}
import xscache.chi._
import xscache.coupledL2.L2Param
import xscache.openLLC._
import xscache.prism._

import scala.collection.mutable

class PrismBridgeRead extends Bundle {
  val address = UInt(48.W)
  val id = UInt(12.W)
}

class PrismWritebackBridgeHarness(val injectOldAllowRetry: Boolean)(implicit p: Parameters) extends LazyModule {
  val bridge = LazyModule(new OpenNCB)
  val memory = AXI4SlaveNode(Seq(AXI4SlavePortParameters(
    slaves = Seq(AXI4SlaveParameters(
      address = Seq(AddressSet(BigInt(0), (BigInt(1) << 49) - 1)),
      supportsRead = TransferSizes(1, 64), supportsWrite = TransferSizes(1, 64))), beatBytes = 32)))
  memory := bridge.axi4node
  lazy val module = new PrismWritebackBridgeImp(this)
}

class PrismWritebackBridgeImp(outer: PrismWritebackBridgeHarness)(implicit p: Parameters)
    extends LazyModuleImp(outer) with HasCHIOpcodes {
  val axi = outer.memory.makeIOs()(ValName("memory")).head
  val io = IO(new Bundle {
    val victim = Vec(4, Flipped(Decoupled(new PrismVictim)))
    val ordinary = Vec(4, Flipped(Valid(new PrismVictim)))
    val read = Vec(4, Flipped(Decoupled(new PrismBridgeRead)))
    val mmioRead = Flipped(Decoupled(new PrismBridgeRead))
    val complete = Vec(4, Valid(new PrismVictim))
    val completeReady = Input(Vec(4, Bool()))
    val error = Output(Vec(4, Bool()))
    val busy = Output(Vec(4, Bool()))
    val rejected = Output(Vec(4, UInt(64.W)))
    val localRequest = Output(Vec(4, Bool()))
    val localData = Output(Vec(4, Bool()))
    val request = Valid(new CHIREQ)
    val rawRequest = Output(UInt(162.W))
    val data = Valid(new CHIDAT)
    val response = Vec(4, Valid(new CHIRSP))
    val readData = Vec(4, Valid(new CHIDAT))
    val mmioData = Valid(new CHIDAT)
    val allowData = Input(Bool())
    val allowResponse = Input(Bool())
    val bridgeError = Output(Bool())
  })
  require(io.request.bits.getWidth == 162 && io.data.bits.getWidth == 422)
  require(io.response.head.bits.getWidth == 73)
  require(axi.aw.bits.addr.getWidth == 49 && axi.aw.bits.id.getWidth == 6)
  require(axi.w.bits.data.getWidth == 256 && axi.w.bits.strb.getWidth == 32)

  val crossbar = Module(new SNXbar)
  val merger = Module(new MMIOMerger)
  val link = Module(new SNLinkMonitor)
  link.io.nodeID := 2.U
  merger.io.in.cache <> crossbar.io.out
  link.io.out <> outer.bridge.module.io.chi
  link.io.in.tx.req <> merger.io.out.tx.req
  link.io.in.tx.dat.valid := merger.io.out.tx.dat.valid && io.allowData
  link.io.in.tx.dat.bits := merger.io.out.tx.dat.bits
  merger.io.out.tx.dat.ready := link.io.in.tx.dat.ready && io.allowData
  merger.io.out.rx.rsp.valid := link.io.in.rx.rsp.valid && io.allowResponse
  merger.io.out.rx.rsp.bits := link.io.in.rx.rsp.bits
  link.io.in.rx.rsp.ready := merger.io.out.rx.rsp.ready && io.allowResponse
  merger.io.out.rx.dat <> link.io.in.rx.dat

  io.request.valid := link.io.out.tx.req.flitv
  io.request.bits := PrismChiFlit.unpack(link.io.out.tx.req.flit, new CHIREQ)
  if (outer.injectOldAllowRetry) {
    val bad = WireInit(io.request.bits)
    bad.allowRetry := false.B
    outer.bridge.module.io.chi.tx.req.flit := Cat(bad.getElements.map(_.asUInt))
  }
  io.rawRequest := outer.bridge.module.io.chi.tx.req.flit
  io.data.valid := link.io.out.tx.dat.flitv
  io.data.bits := PrismChiFlit.unpack(link.io.out.tx.dat.flit, new CHIDAT)
  io.bridgeError := BoringUtils.bore(outer.bridge.module.uNCB200.debug.valid)

  def readTask(read: PrismBridgeRead, bank: UInt): Task = {
    val task = WireInit(0.U.asTypeOf(new Task))
    task.bank := bank
    task.set := read.address(20, 8)
    task.tag := read.address(47, 21)
    task.size := 6.U
    task.reqID := read.id
    task.txnID := read.id
    task.srcID := 2.U
    task.chiOpcode := ReadNoSnp
    task.allowRetry := true.B
    task
  }
  merger.io.in.uncache.tx.req.valid := io.mmioRead.valid
  merger.io.in.uncache.tx.req.bits := readTask(io.mmioRead.bits, io.mmioRead.bits.address(7, 6)).toCHIREQBundle()
  io.mmioRead.ready := merger.io.in.uncache.tx.req.ready
  merger.io.in.uncache.tx.dat.valid := false.B
  merger.io.in.uncache.tx.dat.bits := 0.U.asTypeOf(new CHIDAT)
  merger.io.in.uncache.rx.rsp.ready := true.B
  merger.io.in.uncache.rx.dat.ready := true.B
  io.mmioData.valid := merger.io.in.uncache.rx.dat.fire
  io.mmioData.bits := merger.io.in.uncache.rx.dat.bits

  val writebacks = (0 until 4).map { bank =>
    val writeback = Module(new PrismWriteback)
    val memory = Module(new MemUnit)
    val txreq = Module(new TXREQ)
    val txdat = Module(new TXDAT)
    val rxrsp = Module(new RXRSP)
    writeback.io.bank := bank.U
    writeback.io.nodeID := 2.U
    writeback.io.victim <> io.victim(bank)
    writeback.io.complete.ready := io.completeReady(bank)
    io.complete(bank).valid := writeback.io.complete.valid
    io.complete(bank).bits := 0.U.asTypeOf(new PrismVictim)
    io.complete(bank).bits.set := writeback.io.complete.bits.set
    io.complete(bank).bits.way := writeback.io.complete.bits.way
    io.complete(bank).bits.tag := writeback.io.complete.bits.tag
    io.complete(bank).bits.epoch := writeback.io.complete.bits.epoch
    io.error(bank) := writeback.io.complete.bits.error
    io.busy(bank) := writeback.io.busy
    io.rejected(bank) := writeback.io.rejected
    io.localRequest(bank) := writeback.io.request.fire
    io.localData(bank) := writeback.io.data.fire
    writeback.io.externalRequest := io.request
    writeback.io.externalData := io.data
    memory.io.prismWriteback.get.request <> writeback.io.request
    memory.io.prismWriteback.get.data <> writeback.io.data
    memory.io.urgentRead.valid := io.read(bank).valid
    memory.io.urgentRead.bits := readTask(io.read(bank).bits, bank.U)
    io.read(bank).ready := memory.io.urgentRead.ready
    memory.io.rnRxdat := 0.U.asTypeOf(memory.io.rnRxdat)
    memory.io.rnRxrsp := 0.U.asTypeOf(memory.io.rnRxrsp)
    memory.io.respInfo := 0.U.asTypeOf(memory.io.respInfo)
    memory.io.fromMainPipe.alloc_s4 := 0.U.asTypeOf(memory.io.fromMainPipe.alloc_s4)
    val ordinary = memory.io.fromMainPipe.alloc_s6
    ordinary := 0.U.asTypeOf(ordinary)
    ordinary.valid := io.ordinary(bank).valid
    ordinary.bits.state.w_datRsp := true.B
    ordinary.bits.task.bank := bank.U
    ordinary.bits.task.set := io.ordinary(bank).bits.set
    ordinary.bits.task.tag := io.ordinary(bank).bits.tag
    ordinary.bits.task.size := 6.U
    ordinary.bits.task.reqID := (bank * 512 + 40).U
    ordinary.bits.task.txnID := (bank * 512 + 40).U
    ordinary.bits.task.srcID := 2.U
    ordinary.bits.task.chiOpcode := WriteNoSnpFull
    ordinary.bits.task.allowRetry := true.B
    ordinary.bits.data.get := io.ordinary(bank).bits.data
    txreq.io.task <> memory.io.txreq
    txdat.io.task <> memory.io.txdat
    crossbar.io.in(bank).tx.req <> txreq.io.req
    crossbar.io.in(bank).tx.dat <> txdat.io.dat
    rxrsp.io.in <> crossbar.io.in(bank).rx.rsp
    memory.io.snRxrsp := rxrsp.io.out
    writeback.io.response.valid := crossbar.io.in(bank).rx.rsp.fire
    writeback.io.response.bits := crossbar.io.in(bank).rx.rsp.bits
    io.response(bank) := writeback.io.response
    crossbar.io.in(bank).rx.dat.ready := true.B
    io.readData(bank).valid := crossbar.io.in(bank).rx.dat.fire
    io.readData(bank).bits := crossbar.io.in(bank).rx.dat.bits
    writeback
  }
  for (left <- 0 until 4; right <- left + 1 until 4) {
    val a = writebacks(left).io.activeDbid
    val b = writebacks(right).io.activeDbid
    when(a.valid && b.valid) { assert(a.bits =/= b.bits) }
  }
}

class PrismWritebackBridgeTest extends AnyFlatSpec with ChiselSim {
  private implicit val parameters: Parameters = Parameters.empty.alterPartial {
    case CHIIssue => Issue.Eb
    case CHIAddrWidthKey => 48
    case CHIDataCheckKey => "oddparity"
    case CHIPoisonKey => true
    case PerfCounterOptionsKey => PerfCounterOptions(false, false, XSPerfLevel.NORMAL, 0)
    case OpenLLCParamKey => OpenLLCParam(ways = 16, sets = 8192, banks = 4, fullAddressBits = 48,
      clientCaches = Seq(L2Param(sets = 2048, ways = 10)), hartIds = Seq(0),
      enablePerf = false, enableRollingDB = false, enableCHILog = false, elaboratedTopDown = false,
      prism = Some(PrismParams()))
    case NCBParametersKey => NCBParameters(outstandingDepth = 64, axiMasterOrder = EnumAXIMasterOrder.WriteAddress,
      readCompDMT = false, writeCancelable = false, writeNoError = true, axiBurstAlwaysIncr = true,
      chiDataCheck = EnumCHIDataCheck.OddParity)
  }

  behavior of "PRISM writeback through the production OpenNCB"

  it should "preserve four-bank ownership, early completion ordering and every AXI byte under backpressure" in {
    utility.Constantin.init(false)
    val injectOld = sys.env.get("PRISM_BRIDGE_INJECT_OLD_ALLOW_RETRY").contains("1")
    val top = LazyModule(new PrismWritebackBridgeHarness(injectOld))
    simulate(top.module) { dut =>
      val golden = mutable.Map.empty[BigInt, Int]
      case class Write(bank: Int, address: BigInt, epoch: Int, seed: Int, ordinary: Boolean = false,
                       dirtyPattern: Boolean = false) {
        val set = ((address >> 8) & 8191).toInt
        val tag = address >> 21
        val way = (seed % 8) + 8
        val txn = bank * 512 + (if (ordinary) 40 else 511)
        val bytes = Vector.tabulate(64) { index =>
          if (dirtyPattern) (((address + (index / 8) * 8) ^ 0x5a5a) >> ((index % 8) * 8) & 255).toInt
          else ((address + index * 37 + seed * 53) & 255).toInt
        }
        var requestSeen = false
        var responseSeen = false
        var awSeen = false
        var slot: Option[Int] = None
        var completed = false
        var bDone = false
        val beats = mutable.Set.empty[Int]
      }
      case class Read(bank: Int, address: BigInt, id: Int, mmio: Boolean = false) {
        val bytes = Vector.tabulate(64)(index => golden.getOrElse(address + index, 0xa5))
        var sent = false
        var arSeen = false
        val beats = mutable.Set.empty[Int]
      }
      case class Address(id: Int, address: BigInt, var beat: Int = 0)
      case class Data(value: BigInt, strobe: BigInt, last: Boolean)
      val memory = mutable.Map.empty[BigInt, Int]
      val writes = mutable.ArrayBuffer.empty[Write]
      val pendingVictims = Vector.fill(4)(mutable.Queue.empty[Write])
      val activeVictims = mutable.Map.empty[Int, Write]
      val slots = mutable.Map.empty[Int, Write]
      val awQueue = mutable.Queue.empty[Address]
      val wQueue = mutable.Queue.empty[Data]
      val pendingB = mutable.Queue.empty[(Int, Int)]
      val pendingR = mutable.Queue.empty[Address]
      val pendingReads = Vector.fill(4)(mutable.Queue.empty[Read])
      val pendingMmio = mutable.Queue.empty[Read]
      val reads = mutable.ArrayBuffer.empty[Read]
      val counters = mutable.Map.empty[String, Int].withDefaultValue(0)
      var cycle = 0
      var holdB = false
      var allowW = true
      var allowAW = true
      var bActive: Option[Int] = None
      var rActive: Option[(Int, BigInt, Boolean)] = None
      var ordinaryInput: Option[Write] = None
      var stalledW: Option[(BigInt, BigInt, Boolean)] = None
      var stalledAW: Option[(BigInt, BigInt)] = None
      def count(name: String): Unit = counters(name) += 1
      def packed(bytes: Seq[Int]): BigInt = bytes.zipWithIndex.foldLeft(BigInt(0)) {
        case (value, (byte, index)) => value | (BigInt(byte) << (index * 8))
      }
      def driveVictim(port: PrismVictim, write: Write): Unit = {
        port.set.poke(write.set.U)
        port.tag.poke(write.tag.U)
        port.way.poke(write.way.U)
        port.epoch.poke(write.epoch.U)
        port.data.data(0).data.poke(packed(write.bytes.take(32)).U)
        port.data.data(1).data.poke(packed(write.bytes.drop(32)).U)
      }
      def register(write: Write): Unit = {
        writes += write
        write.bytes.zipWithIndex.foreach { case (byte, index) => golden(write.address + index) = byte }
      }
      def bindSlot(write: Write, slot: Int): Unit = {
        assert(slot < 64)
        assert(write.slot.forall(_ == slot))
        assert(slots.get(slot).forall(_ eq write), s"bridge slot $slot reused before B")
        write.slot = Some(slot)
        slots(slot) = write
      }
      def checkData(port: CHIDAT, read: Read): Unit = {
        val beat = port.dataID.peek().litValue.toInt
        assert(beat == 0 || beat == 2)
        assert(!read.beats.contains(beat))
        read.beats += beat
        port.opcode.expect(4.U)
        port.srcID.expect(0.U)
        port.tgtID.expect(2.U)
        port.dbID.expect(0.U)
        port.respErr.expect(0.U)
        port.be.expect(0.U)
        port.poison.foreach(_.expect(0.U))
        val bytes = read.bytes.slice(beat * 16, beat * 16 + 32)
        port.data.expect(packed(bytes).U)
        val parity = bytes.zipWithIndex.foldLeft(BigInt(0)) { case (value, (byte, lane)) =>
          value | (BigInt(1 ^ (Integer.bitCount(byte) & 1)) << lane)
        }
        port.dataCheck.foreach(_.expect(parity.U))
        count("compData")
      }
      def tick(): Unit = {
        cycle += 1
        assert(cycle < 50000, s"no progress cycle=$cycle counters=$counters slots=${slots.keys}")
        for (bank <- 0 until 4) {
          dut.io.victim(bank).valid.poke(pendingVictims(bank).nonEmpty.B)
          pendingVictims(bank).headOption.foreach(driveVictim(dut.io.victim(bank).bits, _))
          dut.io.ordinary(bank).valid.poke(ordinaryInput.exists(_.bank == bank).B)
          ordinaryInput.filter(_.bank == bank).foreach(driveVictim(dut.io.ordinary(bank).bits, _))
          dut.io.read(bank).valid.poke(pendingReads(bank).nonEmpty.B)
          pendingReads(bank).headOption.foreach { read =>
            dut.io.read(bank).bits.address.poke(read.address.U)
            dut.io.read(bank).bits.id.poke(read.id.U)
          }
        }
        dut.io.mmioRead.valid.poke(pendingMmio.nonEmpty.B)
        pendingMmio.headOption.foreach { read =>
          dut.io.mmioRead.bits.address.poke(read.address.U)
          dut.io.mmioRead.bits.id.poke(read.id.U)
        }
        dut.axi.aw.ready.poke(allowAW.B)
        dut.axi.w.ready.poke((allowW && cycle % 5 != 0).B)
        if (bActive.isEmpty && !holdB && pendingB.headOption.exists(_._2 <= cycle)) {
          bActive = Some(pendingB.dequeue()._1)
        }
        dut.axi.b.valid.poke(bActive.nonEmpty.B)
        dut.axi.b.bits.id.poke(bActive.getOrElse(0).U)
        dut.axi.b.bits.resp.poke(0.U)
        dut.axi.ar.ready.poke(true.B)
        if (rActive.isEmpty && pendingR.nonEmpty && cycle % 3 != 0) {
          val read = pendingR.front
          val bytes = Vector.tabulate(32)(lane => memory.getOrElse(read.address + read.beat * 32 + lane, 0xa5))
          rActive = Some((read.id, packed(bytes), read.beat == 1))
        }
        dut.axi.r.valid.poke(rActive.nonEmpty.B)
        dut.axi.r.bits.id.poke(rActive.map(_._1).getOrElse(0).U)
        dut.axi.r.bits.data.poke(rActive.map(_._2).getOrElse(BigInt(0)).U)
        dut.axi.r.bits.last.poke(rActive.exists(_._3).B)
        dut.axi.r.bits.resp.poke(0.U)
        if (!injectOld) dut.io.bridgeError.expect(false.B)

        for (bank <- 0 until 4) {
          if (pendingVictims(bank).nonEmpty && dut.io.victim(bank).ready.peek().litToBoolean) {
            val write = pendingVictims(bank).dequeue()
            assert(!activeVictims.contains(bank))
            activeVictims(bank) = write
            register(write)
            count("victim")
          }
          if (pendingReads(bank).nonEmpty && dut.io.read(bank).ready.peek().litToBoolean) {
            pendingReads(bank).dequeue()
            count("readAccepted")
          }
          if (dut.io.localRequest(bank).peek().litToBoolean) count("localRequest")
          if (dut.io.localData(bank).peek().litToBoolean) count("localData")
          if (dut.io.response(bank).valid.peek().litToBoolean) {
            val response = dut.io.response(bank).bits
            val txn = response.txnID.peek().litValue.toInt
            val write = writes.find(write => write.txn == txn && write.requestSeen && !write.responseSeen).get
            response.opcode.expect(5.U)
            response.srcID.expect(0.U)
            response.tgtID.expect(2.U)
            response.respErr.expect(0.U)
            write.responseSeen = true
            bindSlot(write, response.dbID.peek().litValue.toInt)
            count("response")
          }
          if (dut.io.readData(bank).valid.peek().litToBoolean) {
            val data = dut.io.readData(bank).bits
            val read = reads.find(read => read.id == data.txnID.peek().litValue.toInt).get
            assert(read.bank == bank && !read.mmio)
            checkData(data, read)
          }
          if (dut.io.complete(bank).valid.peek().litToBoolean) {
            val write = activeVictims(bank)
            assert(write.responseSeen && write.beats.size == 2)
            dut.io.complete(bank).bits.set.expect(write.set.U)
            dut.io.complete(bank).bits.way.expect(write.way.U)
            dut.io.complete(bank).bits.tag.expect(write.tag.U)
            dut.io.complete(bank).bits.epoch.expect(write.epoch.U)
            dut.io.error(bank).expect(false.B)
            if (dut.io.completeReady(bank).peek().litToBoolean) {
              assert(!write.completed)
              write.completed = true
              activeVictims.remove(bank)
              count("complete")
            }
          }
          dut.io.rejected(bank).expect(0.U)
        }
        ordinaryInput.foreach { write => register(write); count("ordinary") }
        ordinaryInput = None
        if (pendingMmio.nonEmpty && dut.io.mmioRead.ready.peek().litToBoolean) {
          pendingMmio.dequeue()
          count("mmioAccepted")
        }
        if (dut.io.mmioData.valid.peek().litToBoolean) {
          val data = dut.io.mmioData.bits
          val read = reads.find(read => read.id == data.txnID.peek().litValue.toInt).get
          assert(read.mmio)
          checkData(data, read)
        }
        if (dut.io.request.valid.peek().litToBoolean && dut.io.request.bits.opcode.peek().litValue != 0) {
          val request = dut.io.request.bits
          val txn = request.txnID.peek().litValue.toInt
          val address = request.addr.peek().litValue
          request.srcID.expect(2.U)
          request.tgtID.expect(0.U)
          request.size.expect(6.U)
          request.allowRetry.expect(true.B)
          request.pCrdType.expect(0.U)
          request.order.expect(0.U)
          request.expCompAck.expect(false.B)
          if (request.opcode.peek().litValue == 0x1d) {
            val write = writes.find(write => write.txn == txn && write.address == address && !write.requestSeen).get
            write.requestSeen = true
            count("writeRequest")
            val raw = dut.io.rawRequest.peek().litValue
            println(s"BRIDGE request cycle=$cycle txn=$txn address=$address raw=0x${raw.toString(16)} " +
              s"srcID=2 tgtID=0 opcode=WriteNoSnpFull allowRetry=${(raw >> 122) & 1} pCrdType=${(raw >> 125) & 15}")
          } else {
            request.opcode.expect(4.U)
            val read = reads.find(_.id == txn).get
            assert(read.address == address && !read.sent)
            read.sent = true
            count("readRequest")
          }
        }
        if (dut.io.data.valid.peek().litToBoolean && dut.io.data.bits.opcode.peek().litValue != 0) {
          val data = dut.io.data.bits
          data.opcode.expect(3.U)
          data.srcID.expect(2.U)
          data.tgtID.expect(0.U)
          data.be.expect("hffffffff".U)
          val write = slots(data.txnID.peek().litValue.toInt)
          val beat = data.dataID.peek().litValue.toInt
          assert((beat == 0 || beat == 2) && !write.beats.contains(beat))
          assert(write.responseSeen)
          write.beats += beat
          data.data.expect(packed(write.bytes.slice(beat * 16, beat * 16 + 32)).U)
          count("writeData")
        }
        val awValid = dut.axi.aw.valid.peek().litToBoolean
        val awPayload = (dut.axi.aw.bits.addr.peek().litValue, dut.axi.aw.bits.id.peek().litValue)
        stalledAW.foreach(previous => assert(awValid && awPayload == previous))
        stalledAW = if (awValid && !allowAW) Some(awPayload) else None
        if (awValid && allowAW) {
          val address = awPayload._1
          val write = writes.find(write => write.address == address && !write.awSeen).get
          write.awSeen = true
          bindSlot(write, awPayload._2.toInt)
          dut.axi.aw.bits.len.expect(1.U)
          dut.axi.aw.bits.size.expect(5.U)
          dut.axi.aw.bits.burst.expect(1.U)
          dut.axi.aw.bits.lock.expect(0.U)
          dut.axi.aw.bits.cache.expect(2.U)
          dut.axi.aw.bits.prot.expect(2.U)
          dut.axi.aw.bits.qos.expect(0.U)
          awQueue.enqueue(Address(awPayload._2.toInt, address))
          count("aw")
        }
        val wValid = dut.axi.w.valid.peek().litToBoolean
        val wPayload = (dut.axi.w.bits.data.peek().litValue, dut.axi.w.bits.strb.peek().litValue,
          dut.axi.w.bits.last.peek().litToBoolean)
        stalledW.foreach(previous => assert(wValid && wPayload == previous))
        val wReady = dut.axi.w.ready.peek().litToBoolean
        stalledW = if (wValid && !wReady) Some(wPayload) else None
        if (wValid && wReady) {
          wQueue.enqueue(Data(wPayload._1, wPayload._2, wPayload._3))
          count("w")
        }
        while (awQueue.nonEmpty && wQueue.nonEmpty) {
          val address = awQueue.front
          val data = wQueue.dequeue()
          assert(data.strobe == BigInt("ffffffff", 16) && data.last == (address.beat == 1))
          for (lane <- 0 until 32) {
            val byte = ((data.value >> (8 * lane)) & 255).toInt
            val destination = address.address + address.beat * 32 + lane
            assert(byte == golden(destination), s"AXI byte mismatch at $destination")
            memory(destination) = byte
          }
          address.beat += 1
          if (data.last) { awQueue.dequeue(); pendingB.enqueue((address.id, cycle + 7)) }
        }
        if (bActive.nonEmpty && dut.axi.b.ready.peek().litToBoolean) {
          val slot = bActive.get
          slots(slot).bDone = true
          slots.remove(slot)
          bActive = None
          count("b")
        }
        if (dut.axi.ar.valid.peek().litToBoolean) {
          val address = dut.axi.ar.bits.addr.peek().litValue
          val read = reads.find(read => read.address == address && read.sent && !read.arSeen).get
          assert(writes.filter(_.address == address).forall(_.bDone), "same-address AR passed an unfinished write")
          read.arSeen = true
          dut.axi.ar.bits.len.expect(1.U)
          dut.axi.ar.bits.size.expect(5.U)
          dut.axi.ar.bits.burst.expect(1.U)
          pendingR.enqueue(Address(dut.axi.ar.bits.id.peek().litValue.toInt, address))
          count("ar")
        }
        if (rActive.nonEmpty && dut.axi.r.ready.peek().litToBoolean) {
          pendingR.front.beat += 1
          if (rActive.get._3) pendingR.dequeue()
          rActive = None
          count("r")
        }
        dut.clock.step()
      }
      def until(condition: => Boolean): Unit = while (!condition) tick()
      def step(cycles: Int): Unit = for (_ <- 0 until cycles) tick()
      def enqueue(write: Write): Unit = pendingVictims(write.bank).enqueue(write)
      def read(write: Write, mmio: Boolean = false): Read = {
        val id = (if (mmio) 0x800 else write.bank * 512) + 64 + reads.size
        val result = Read(write.bank, write.address, id, mmio)
        reads += result
        if (mmio) pendingMmio.enqueue(result) else pendingReads(write.bank).enqueue(result)
        result
      }
      def drained: Boolean = pendingVictims.forall(_.isEmpty) && activeVictims.isEmpty &&
        writes.forall(_.bDone) && reads.forall(_.beats.size == 2) && slots.isEmpty &&
        awQueue.isEmpty && wQueue.isEmpty && pendingB.isEmpty && bActive.isEmpty &&
        pendingR.isEmpty && rActive.isEmpty

      dut.io.allowData.poke(true.B)
      dut.io.allowResponse.poke(true.B)
      dut.io.completeReady.foreach(_.poke(true.B))
      step(30)
      val original = Write(0, BigInt("81000000", 16), 2, 0, dirtyPattern = true)
      enqueue(original)
      until(original.completed && original.bDone)
      read(original)
      until(drained)
      println(s"BRIDGE case=original cycle=$cycle")

      val concurrent = for (round <- 0 until 3; bank <- 0 until 4) yield {
        val address = (BigInt("20000000000", 16) + (round + 1) * 0x200000) | (BigInt(8191 - round) << 8) | (bank * 64)
        Write(bank, address, 10 + round, round * 4 + bank + 1)
      }
      allowAW = false
      concurrent.foreach(enqueue)
      step(20)
      allowAW = true
      until(concurrent.forall(write => write.completed && write.bDone))
      concurrent.foreach(read(_))
      until(drained)
      println(s"BRIDGE case=four-bank-continuous cycle=$cycle")

      val blocked = Write(1, BigInt("82000040", 16), 20, 20)
      dut.io.allowData.poke(false.B)
      dut.io.allowResponse.poke(false.B)
      enqueue(blocked)
      until(blocked.requestSeen)
      step(20)
      assert(!blocked.responseSeen && blocked.beats.isEmpty && !blocked.completed)
      dut.io.allowResponse.poke(true.B)
      until(blocked.responseSeen && counters("localData") >= counters("victim"))
      step(10)
      assert(blocked.beats.isEmpty && !blocked.completed)
      allowW = false
      dut.io.allowData.poke(true.B)
      tick()
      dut.io.allowData.poke(false.B)
      until(blocked.beats.size == 1)
      step(10)
      assert(!blocked.completed)
      holdB = true
      dut.io.completeReady(1).poke(false.B)
      dut.io.allowData.poke(true.B)
      until(dut.io.complete(1).valid.peek().litToBoolean)
      step(10)
      assert(!blocked.completed && !blocked.bDone)
      dut.io.completeReady(1).poke(true.B)
      until(blocked.completed)
      allowW = true
      until(pendingB.nonEmpty)
      val orderedRead = read(blocked)
      until(orderedRead.sent)
      step(20)
      assert(!orderedRead.arSeen)
      holdB = false
      until(drained)
      println(s"BRIDGE case=backpressure-early-order cycle=$cycle")

      val first = Write(2, BigInt("83000080", 16), 30, 30)
      holdB = true
      enqueue(first)
      until(first.completed && pendingB.nonEmpty)
      val second = Write(2, first.address, 31, 31)
      enqueue(second)
      until(second.requestSeen)
      step(20)
      assert(!second.awSeen && !second.responseSeen)
      holdB = false
      until(second.completed && second.bDone)
      read(second)
      until(drained)
      println(s"BRIDGE case=same-address-writes cycle=$cycle")

      val mixed = Write(3, BigInt("840000c0", 16), 40, 40)
      val ordinary = Write(3, BigInt("850000c0", 16), 41, 41, ordinary = true)
      enqueue(mixed)
      ordinaryInput = Some(ordinary)
      tick()
      read(original, mmio = true)
      until(mixed.completed && mixed.bDone && ordinary.bDone)
      read(mixed)
      read(ordinary)
      until(drained)
      println(s"BRIDGE case=mixed cycle=$cycle")

      holdB = true
      val capacity = (0 until 65).map { index =>
        Write(index % 4, BigInt("90000000", 16) + index * 256 + (index % 4) * 64,
          50 + index, 50 + index)
      }
      capacity.foreach(enqueue)
      val beforeCapacity = counters("writeRequest")
      until(counters("writeRequest") == beforeCapacity + 64 && capacity.count(_.completed) == 64)
      step(50)
      assert(counters("writeRequest") == beforeCapacity + 64 && capacity.count(!_.requestSeen) == 1)
      assert(slots.size == 64)
      holdB = false
      until(capacity.forall(write => write.completed && write.bDone))
      capacity.foreach(read(_))
      until(drained)
      step(20)
      assert(counters("victim") == counters("complete"))
      assert(counters("localRequest") == counters("victim") && counters("localData") == counters("victim"))
      assert(counters("writeRequest") == writes.size && counters("aw") == writes.size)
      assert(counters("writeData") == writes.size * 2 && counters("w") == writes.size * 2)
      assert(counters("response") == writes.size && counters("b") == writes.size)
      assert(counters("readRequest") == reads.size && counters("ar") == reads.size)
      assert(counters("r") == reads.size * 2 && counters("compData") == reads.size * 2)
      assert(memory == golden)
      dut.io.busy.foreach(_.expect(false.B))
      println(s"BRIDGE PASS cycles=$cycle counts=${counters.toSeq.sortBy(_._1).mkString(",")}")
    }
  }
}
