package xiangshan.mem.prefetch

import chisel3._
import chisel3.util._
import chisel3.simulator.scalatest.ChiselSim
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import top.ArgParser
import xiangshan.{ALUOpType, FuOpType, LSUOpType, XSCoreParamsKey, XSTileKey}
import xiangshan.backend.Bundles.DynInst
import xiangshan.backend.fu.FuType
import xiangshan.backend.rob.RobPtr
import xiangshan.mem.LqPtr
import xiangshan.mem.prefetch.lldp._

/** Use actual wakeup, pairing and issue logic. The two loads are allocated
  * together, but producer writeback and consumer issue use different lanes.
  */
private class ShAddHarness(implicit p: Parameters) extends PrefetchModule {
  val io = IO(new Bundle {
    val prefix = Flipped(Valid(FuOpType()))
    val prefixImm = Input(UInt(12.W))
    val prefixReg = Input(Bool())
    val tailImm = Input(Bool())
    val length = Output(UInt(LLDPPolicy.descriptorLengthBits.W))
    val opcode = Input(FuOpType())
    val shift = Input(UInt(6.W))
    val swap = Input(Bool())
    val alloc = Input(Bool())
    val reuse = Input(Bool())
    val write = Input(Bool())
    val issue = Input(Bool())
    val wrap = Input(Bool())
    val former = Input(Bool())
    val squash = Input(Bool())
    val flush = Input(Bool())
    val value = Input(UInt(64.W))
    val src = Input(UInt(64.W))
    val train = Valid(new LLDPDependence(VAddrBits))
    val current = Output(Bool())
    val field = Input(Bool())
    val demand = Input(Bool())
    val refill = Input(Bool())
    val bytes = Input(UInt(64.W))
    val tlb = Valid(UInt(64.W))
    val respond = Input(Bool())
    val request = Valid(UInt(PAddrBits.W))
    val ready = Input(Bool())
    val drop = Valid(UInt(12.W))
    val role = Output(Bool())
  })

  private val t = Module(new LLDPTraining(2)).io
  t.flush := io.flush
  t.redirect := 0.U.asTypeOf(t.redirect)
  t.redirect.valid := io.squash
  t.redirect.bits.robIdx := RobPtr(false.B, 9.U)
  t.redirect.bits.level := 1.U
  t.allocate := 0.U.asTypeOf(t.allocate)
  t.writeback := 0.U.asTypeOf(t.writeback)
  t.issue := 0.U.asTypeOf(t.issue)
  t.lookup := 0.U.asTypeOf(t.lookup)
  for (i <- 0 to 1) {
    val a = t.allocate(i)
    a.valid := io.alloc || (i == 1).B && io.reuse
    a.bits.id.lqIdx := LqPtr(false.B, (i + 1).U)
    a.bits.id.robIdx := RobPtr(false.B, (i + 8).U)
    a.bits.load.valid := true.B
    a.bits.load.bits.pc := (16 + i * 16).U
    a.bits.load.bits.dataType.size := 2.U
    a.bits.load.bits.dataType.sext := true.B
  }
  private val wb = t.writeback.head
  wb.valid := io.write
  wb.bits.id := t.allocate.head.bits.id
  wb.bits.data := io.value

  private val inst = WireDefault(0.U.asTypeOf(new DynInst))
  inst.pc := 18.U
  inst.rfWen := true.B
  inst.pdest := 1.U
  inst.fuType := FuType.ldu.U
  inst.fuOpType := LSUOpType.lw.encode.value.U
  inst.lqIdx := LqPtr(io.wrap, 1.U)
  inst.robIdx := RobPtr(false.B, 8.U)
  inst.robIdx.isFormer := io.former
  private val root = LLDPWakeup.fromLoad(inst)
  private val empty = 0.U.asTypeOf(root)
  private val first = LLDPWakeup.decodeStep(!io.prefixReg, io.prefixReg, io.prefix.bits, io.prefixImm)
  private val beforeShift = Mux(io.prefix.valid, LLDPWakeup.extend(Seq(root, empty), true.B, Some(first)), root)
  private val slli = LLDPWakeup.decodeStep(true.B, false.B, ALUOpType.sll.encode.value.U(FuOpType.getWidth.W),
    io.shift.pad(12))
  private val shifted = LLDPWakeup.extend(Seq(beforeShift, empty), true.B, Some(slli))
  private val index = Mux(io.shift.orR, shifted, beforeShift)
  private val decoded = LLDPWakeup.decodeStep(io.tailImm, !io.tailImm, io.opcode, 0.U(12.W))
  private val chain = LLDPWakeup.extend(Seq(Mux(io.swap, empty, index), Mux(io.swap, index, empty)),
    true.B, Some(decoded))
  io.length := chain.length
  private val consumer = t.issue.last
  consumer.valid := io.issue
  consumer.bits.id := t.allocate(1).bits.id
  consumer.bits.chain := chain
  consumer.bits.src := io.src
  consumer.bits.imm := "hff4".U // lw -12(rs1)
  io.train := t.train.last

  private val pf = Module(new L1LLDPPrefetcher).io
  pf.enable := true.B
  pf.translationFlush := io.flush
  pf.train := 0.U.asTypeOf(pf.train)
  pf.train.head := t.train.last
  pf.dependenceToTP.ready := true.B
  io.role := pf.dependenceToTP.valid
  pf.prefetch := 0.U.asTypeOf(pf.prefetch)
  pf.demand := 0.U.asTypeOf(pf.demand)
  pf.demand.head.valid := io.demand
  pf.demand.head.bits.info := t.allocate.head.bits.load.bits
  pf.demand.head.bits.load.missAccepted.get := true.B
  pf.demand.head.bits.load.mshr.get := 1.U
  pf.demand.head.bits.load.paddr := "h80000004".U
  pf.refill := 0.U.asTypeOf(pf.refill)
  pf.refill.valid := io.refill
  pf.refill.bits.readable := true.B
  pf.refill.bits.paddr := "h80000000".U
  pf.refill.bits.mshr := 1.U
  pf.refill.bits.data := io.bytes << 32
  pf.tlb.req.ready := true.B
  pf.tlb.resp.valid := io.respond
  pf.tlb.resp.bits := 0.U.asTypeOf(pf.tlb.resp.bits)
  pf.tlb.resp.bits.paddr.head := "h80000134".U
  pf.pmp := 0.U.asTypeOf(pf.pmp)
  io.tlb.valid := pf.tlb.req.valid
  io.tlb.bits := pf.tlb.req.bits.fullva
  pf.request.ready := io.ready
  pf.l2Request.ready := true.B
  io.request.valid := pf.request.valid
  io.request.bits := pf.request.bits.paddr
  private val joint = pf.cooperation.get
  joint.grant.valid := true.B
  joint.grant.bits := 43.U
  joint.fieldReplay.valid := io.field
  joint.fieldReplay.bits := 0.U.asTypeOf(joint.fieldReplay.bits)
  joint.fieldReplay.bits.field := 384.U // signed 32-bit producer
  joint.fieldReplay.bits.bytes := io.bytes
  io.drop := joint.drop
  io.current := joint.relations.head.valid && joint.relations.head.bits.current
}

class LLDPShAddTest extends AnyFlatSpec with ChiselSim {
  "LLDP scaled address replay" should "pair dynamic loads, qualify a stable base and cancel stale translations" in {
    val base = ArgParser.parse(Array("--config", "DefaultConfig", "--disable-perf"))._1
    implicit val config: Parameters = base.alterPartial { case XSCoreParamsKey => base(XSTileKey).head }
    simulate(new ShAddHarness) { dut =>
      val io = dut.io
      val mask = (BigInt(1) << 64) - 1
      val address = BigInt("ffffffff80000400", 16)
      io.prefix.valid.poke(false.B)
      io.prefix.bits.poke(0.U)
      io.prefixImm.poke(0.U)
      io.prefixReg.poke(false.B)
      io.tailImm.poke(false.B)
      io.flush.poke(false.B)
      io.squash.poke(false.B)
      io.wrap.poke(false.B)
      io.former.poke(true.B)
      io.swap.poke(false.B)
      io.shift.poke(0.U)
      io.alloc.poke(false.B)
      io.reuse.poke(false.B)
      io.issue.poke(false.B)
      io.write.poke(false.B)
      io.field.poke(false.B)
      io.demand.poke(false.B)
      io.refill.poke(false.B)
      io.bytes.poke("hfffffffe".U)
      io.respond.poke(false.B)
      io.ready.poke(false.B)
      def sample(k: Int, idx: Int, rs2: BigInt = address, paired: Boolean = true, scaled: Boolean = true,
        reuse: Boolean = false, write: Boolean = true, squash: Boolean = false, expectDrop: Boolean = false,
        prefix: Option[Int => Long] = None): Unit = {
        io.alloc.poke((!reuse).B)
        io.reuse.poke(reuse.B)
        dut.clock.step()
        io.alloc.poke(false.B)
        io.reuse.poke(false.B)
        io.value.poke((BigInt(idx) & mask).U)
        val index = prefix.fold(idx.toLong)(f => f(idx))
        io.src.poke(((rs2 + (BigInt(index) << k)) & mask).U)
        io.issue.poke(true.B)
        io.write.poke(write.B)
        dut.clock.step()
        io.write.poke(false.B)
        io.squash.poke(squash.B)
        io.train.valid.expect((!squash).B)
        if (!squash) {
          val d = io.train.bits
          d.producer.expect(16.U)
          d.consumer.expect(32.U)
          d.descriptor.displacement.expect((-12).S)
          val tail = if (prefix.isDefined) 1 else 0
          d.descriptor.length.expect((if (scaled) 2 + tail else 0).U)
          d.base.valid.expect((paired && scaled).B)
          if (scaled) {
            d.descriptor.steps(tail).op.expect(LLDPReplayOp.ShAdd)
            d.descriptor.steps(tail).immediate.expect(k.S)
            if (paired) d.base.bits.expect(rs2.U)
          }
        }
        // A repeated issue of the same dynamic consumer cannot raise confidence.
        dut.clock.step()
        io.issue.poke(false.B)
        io.squash.poke(false.B)
        io.train.valid.expect(false.B)
        io.role.expect((!squash).B)
        io.drop.valid.expect(expectDrop.B)
        if (expectDrop) {
          io.drop.bits.expect(43.U)
          io.request.valid.expect(false.B)
        }
        dut.clock.step()
      }

      def demandMiss(): Unit = {
        io.demand.poke(true.B)
        dut.clock.step()
        io.demand.poke(false.B)
        dut.clock.step()
      }

      def replay(expected: Option[BigInt], refill: Boolean = false): Unit = {
        io.field.poke((!refill).B)
        io.refill.poke(refill.B)
        dut.clock.step()
        io.field.poke(false.B)
        io.refill.poke(false.B)
        for (_ <- 0 until 8) {
          if (!io.tlb.valid.peek().litToBoolean) dut.clock.step()
        }
        io.tlb.valid.expect(expected.isDefined.B)
        expected.foreach { addr =>
          io.tlb.bits.expect((addr & mask).U)
          dut.clock.step()
          io.respond.poke(true.B)
          dut.clock.step()
          io.respond.poke(false.B)
          dut.clock.step()
          io.request.valid.expect(true.B)
          io.request.bits.expect("h80000100".U)
        }
      }

      for (op <- Seq(ALUOpType.sh1adduw, ALUOpType.sh2adduw, ALUOpType.sh3adduw,
        ALUOpType.sh4add, ALUOpType.add)) {
        io.opcode.poke(op.encode.value.U)
        sample(0, 5, scaled = false)
      }
      io.opcode.poke(ALUOpType.sh2add.encode.value.U)
      io.swap.poke(true.B)
      sample(2, 3, scaled = false)
      io.swap.poke(false.B)
      sample(2, 7, squash = true)
      io.wrap.poke(true.B)
      sample(2, 7, paired = false)
      io.wrap.poke(false.B)
      io.former.poke(false.B)
      sample(2, 7, paired = false)
      io.former.poke(true.B)
      sample(2, 7, paired = false, write = false)
      io.current.expect(false.B)

      for ((op, k) <- Seq(ALUOpType.sh1add, ALUOpType.sh2add, ALUOpType.sh3add).zip(1 to 3)) {
        io.opcode.poke(op.encode.value.U)
        sample(k, -4)
        io.current.expect(false.B)
        sample(k, -4, reuse = true, write = false)
        io.current.expect(false.B)
        replay(None)
        // Reallocating the same slot invalidates its value without negative training.
        sample(k, 1, paired = false, write = false)
        io.current.expect(false.B)
        // Both operand orders of an unfused ADD must train the same rule.
        io.opcode.poke(ALUOpType.add.encode.value.U)
        io.shift.poke(k.U)
        io.swap.poke((k != 2).B)
        sample(k, 17)
        io.current.expect(true.B)
        replay(Some(address - (2 << k) - 12))
        io.swap.poke(false.B)
        io.shift.poke(0.U)
        io.opcode.poke(op.encode.value.U)
        io.ready.poke(true.B)
        dut.clock.step()
        io.ready.poke(false.B)
      }

      sample(3, -3, paired = false, write = false)
      io.current.expect(true.B)
      demandMiss()
      replay(Some(address - 28))
      // Change rs2 while stalled at the final L1 port.
      sample(3, 2, rs2 = 0, expectDrop = true)
      io.request.valid.expect(false.B)
      io.current.expect(false.B)
      sample(3, 5, rs2 = 0)
      io.current.expect(false.B)
      sample(3, 7, rs2 = 0)
      io.current.expect(true.B)
      // An old MSHR returning after the replacement base qualifies must be discarded.
      replay(None, refill = true)
      demandMiss()
      replay(Some(BigInt(-28)), refill = true)
      io.flush.poke(true.B)
      io.request.valid.expect(false.B)
      dut.clock.step()
      io.flush.poke(false.B)
      io.current.expect(false.B)
      replay(None)

      val prefixes = Seq[(BigInt, Int, Int => Long)](
        (ALUOpType.add.encode.value, -9, x => x.toLong - 9),
        (ALUOpType.addw.encode.value, -9, x => (x - 9).toLong),
        (ALUOpType.sll.encode.value, 2, x => x.toLong << 2),
        (ALUOpType.sllw.encode.value, 2, x => (x << 2).toLong),
        (ALUOpType.srl.encode.value, 6, x => x.toLong >>> 6),
        (ALUOpType.srlw.encode.value, 6, x => (x >>> 6).toLong),
        (ALUOpType.sra.encode.value, 6, x => x.toLong >> 6),
        (ALUOpType.sraw.encode.value, 6, x => (x >> 6).toLong),
        (ALUOpType.and.encode.value, -64, x => x.toLong & -64L),
        (ALUOpType.or.encode.value, 8, x => x.toLong | 8L),
        (ALUOpType.xor.encode.value, -8, x => x.toLong ^ -8L)
      )
      val tails = Seq(ALUOpType.sh1add, ALUOpType.sh2add, ALUOpType.sh3add).map(_.encode.value)
      val ops = prefixes.map(_._1 -> false) ++ tails.map(_ -> true)
      io.prefix.valid.poke(true.B)
      for ((first, firstReg) <- ops; (last, lastReg) <- ops) {
        io.prefix.bits.poke(first.U)
        io.prefixReg.poke(firstReg.B)
        io.opcode.poke(last.U)
        io.tailImm.poke((!lastReg).B)
        io.length.expect((if (firstReg) 0 else 3).U)
      }

      // Each pair gets one native and two unfused samples in opposite ADD
      // orders. They must share a rule, then replay a different signed load.
      io.prefixReg.poke(false.B)
      io.tailImm.poke(false.B)
      io.bytes.poke("hffffff7e".U)
      for ((tail, k) <- tails.zip(1 to 3); (op, imm, f) <- prefixes) {
        io.prefix.bits.poke(op.U)
        io.prefixImm.poke((imm & 4095).U)
        io.opcode.poke(tail.U)
        io.shift.poke(0.U)
        io.swap.poke(false.B)
        sample(k, Int.MinValue + 5, prefix = Some(f))
        io.current.expect(false.B)
        io.shift.poke(k.U)
        io.opcode.poke(ALUOpType.add.encode.value.U)
        sample(k, 130, prefix = Some(f))
        io.current.expect(false.B)
        io.swap.poke(true.B)
        sample(k, -4, prefix = Some(f))
        io.current.expect(true.B)
        replay(Some(address + (BigInt(f(-130)) << k) - 12))
        io.ready.poke(true.B)
        dut.clock.step()
        io.ready.poke(false.B)
      }
    }
  }
}
