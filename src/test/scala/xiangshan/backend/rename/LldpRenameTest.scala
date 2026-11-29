package xiangshan.backend.rename

import chisel3._
import chiseltest._
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import top.L1LldpConfig
import xiangshan.{ALUOpType, LSUOpType, SelImm, SrcType, XSCoreParamsKey, XSTileKey}
import xiangshan.backend.fu.FuType
import xiangshan.mem.prefetch.LldpReplayOp

class LldpRenameTest extends AnyFlatSpec with ChiselScalatestTester {
  private val base = new L1LldpConfig()
  private implicit val config: Parameters = base.alterPartial {
    case XSCoreParamsKey => base(XSTileKey).head
  }

  private def stage(dut: LldpRename, lane: Int, pc: Int, dest: Int,
    left: Int = 0, right: Int = 0, leftType: UInt = SrcType.xp, rightType: UInt = SrcType.imm,
    unit: UInt = FuType.ldu.U, operation: UInt = LSUOpType.ld, immediate: Int = 0,
    fpDest: Boolean = false, move: Boolean = false, accepted: Boolean = true): Unit = {
    val input = dut.io.input(lane)
    val uop = input.bits.uop
    input.valid.poke(accepted.B)
    uop.pc.poke(pc.U)
    uop.robIdx.value.poke(((pc >> 1) & 127).U)
    uop.robIdx.flag.poke(false.B)
    uop.pdest.poke(dest.U)
    uop.psrc(0).poke(left.U)
    uop.psrc(1).poke(right.U)
    uop.srcType(0).poke(leftType)
    uop.srcType(1).poke(rightType)
    uop.fuType.poke(unit)
    uop.fuOpType.poke(operation)
    uop.imm.poke((immediate & 4095).U)
    uop.selImm.poke(SelImm.IMM_I)
    uop.rfWen.poke((!fpDest).B)
    uop.fpWen.poke(fpDest.B)
    uop.vecWen.poke(false.B)
    uop.vlsInstr.poke(false.B)
    uop.hasException.poke(false.B)
    uop.isMove.poke(move.B)
  }

  private def advance(dut: LldpRename): Unit = {
    dut.clock.step()
    dut.io.input.foreach(_.valid.poke(false.B))
  }

  private def expectDependency(dut: LldpRename, lane: Int, producer: Int, consumer: Int, length: Int): Unit = {
    val load = dut.io.load(lane)
    load.valid.expect(true.B)
    load.bits.producer.valid.expect(true.B)
    load.bits.producer.bits.producer.expect(producer.U)
    load.bits.producer.bits.consumer.expect(consumer.U)
    load.bits.producer.bits.descriptor.length.expect(length.U)
  }

  it should "follow the address base through rename bypasses, moves and physical register reuse" in {
    test(new LldpRename) { dut =>
      dut.io.input.foreach(_.valid.poke(false.B))
      stage(dut, 0, 0x102, 40)
      stage(dut, 1, 0x104, 41, left = 40)
      stage(dut, 2, 0x106, 40, left = 40, unit = FuType.alu.U, operation = ALUOpType.add, move = true)
      stage(dut, 3, 0x108, 42, left = 40)
      stage(dut, 4, 0x10a, 43, left = 41)
      stage(dut, 5, 0x10c, 44, left = 39, right = 40, rightType = SrcType.xp)
      expectDependency(dut, 1, 0x102, 0x104, 1)
      expectDependency(dut, 3, 0x102, 0x108, 1)
      expectDependency(dut, 4, 0x104, 0x10a, 1)
      dut.io.load(5).bits.producer.valid.expect(false.B)
      val firstIdentity = dut.io.load(0).bits.identity.peek().litValue
      advance(dut)

      stage(dut, 0, 0x202, 40, accepted = false)
      stage(dut, 1, 0x204, 45, left = 40)
      expectDependency(dut, 1, 0x102, 0x204, 1)
      dut.io.load(1).bits.producerIdentity.expect(firstIdentity.U)
      advance(dut)

      stage(dut, 0, 0x206, 40, unit = FuType.alu.U, operation = ALUOpType.add)
      stage(dut, 1, 0x208, 46, left = 40)
      dut.io.load(1).bits.producer.valid.expect(false.B)
      advance(dut)

      stage(dut, 0, 0x102, 40)
      stage(dut, 1, 0x20c, 47, left = 40)
      expectDependency(dut, 1, 0x102, 0x20c, 1)
      assert(dut.io.load(1).bits.producerIdentity.peek().litValue != firstIdentity)
      advance(dut)

      stage(dut, 0, 0x402, 48)
      stage(dut, 1, 0x404, 48, fpDest = true)
      stage(dut, 2, 0x406, 48)
      stage(dut, 3, 0x408, 48, fpDest = true)
      stage(dut, 4, 0x40a, 49, left = 48)
      expectDependency(dut, 4, 0x406, 0x40a, 1)
      advance(dut)

      stage(dut, 0, 0x412, 68, left = 48)
      stage(dut, 1, 0x414, 69, left = 48, leftType = SrcType.fp, unit = FuType.falu.U, operation = 0.U)
      stage(dut, 2, 0x416, 70, left = 69)
      expectDependency(dut, 0, 0x406, 0x412, 1)
      expectDependency(dut, 2, 0x408, 0x416, 0)
    }
  }

  it should "describe immediate steps and keep dual-source and floating-point chains eligible only for observation" in {
    test(new LldpRename) { dut =>
      dut.io.input.foreach(_.valid.poke(false.B))
      stage(dut, 0, 0x302, 50)
      stage(dut, 1, 0x304, 51)
      stage(dut, 2, 0x306, 50, operation = LSUOpType.lw, fpDest = true)
      advance(dut)

      stage(dut, 0, 0x308, 52, left = 50, unit = FuType.alu.U, operation = ALUOpType.add, immediate = -16)
      stage(dut, 1, 0x30a, 53, left = 52, unit = FuType.alu.U, operation = ALUOpType.sraw, immediate = 0x403)
      stage(dut, 2, 0x30c, 54, left = 53, unit = FuType.alu.U, operation = ALUOpType.xor, immediate = 3)
      stage(dut, 3, 0x30e, 55, left = 52, immediate = 8)
      stage(dut, 4, 0x310, 56, left = 53, operation = LSUOpType.lwu)
      stage(dut, 5, 0x312, 57, left = 54)
      expectDependency(dut, 3, 0x302, 0x30e, 2)
      expectDependency(dut, 4, 0x302, 0x310, 3)
      expectDependency(dut, 5, 0x302, 0x312, 0)
      val descriptor = dut.io.load(4).bits.producer.bits.descriptor
      descriptor.steps(0).op.expect(LldpReplayOp.Add)
      descriptor.steps(0).immediate.expect((-16).S)
      descriptor.steps(1).op.expect(LldpReplayOp.Sar)
      descriptor.steps(1).word.expect(true.B)
      dut.io.load(3).bits.producer.bits.descriptor.displacement.expect(8.S)
      dut.io.load(4).bits.dataType.size.expect(2.U)
      dut.io.load(4).bits.dataType.sext.expect(false.B)
      advance(dut)

      for (((left, right, producer), i) <- Seq((50, 39, 0x302), (39, 51, 0x304), (50, 51, 0x302)).zipWithIndex) {
        stage(dut, 2 * i, 0x320 + 4 * i, 58 + i, left = left, right = right, rightType = SrcType.xp,
          unit = FuType.alu.U, operation = ALUOpType.add)
        stage(dut, 2 * i + 1, 0x322 + 4 * i, 61 + i, left = 58 + i)
        expectDependency(dut, 2 * i + 1, producer, 0x322 + 4 * i, 0)
      }
      advance(dut)

      stage(dut, 0, 0x330, 64, left = 50, leftType = SrcType.fp, unit = FuType.falu.U, operation = 0.U)
      stage(dut, 1, 0x332, 65, left = 64)
      stage(dut, 2, 0x334, 66, left = 50, unit = FuType.jmp.U, operation = 0.U)
      stage(dut, 3, 0x336, 67, left = 66)
      expectDependency(dut, 1, 0x306, 0x332, 0)
      dut.io.load(3).bits.producer.valid.expect(false.B)
    }
  }
}
