package cache

import chisel3.simulator.scalatest.ChiselSim
import freechips.rocketchip.diplomacy.LazyModule
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import top.{DefaultConfig, MemXbar}
import xiangshan.DebugOptionsKey
import zhujiang.PrefetchTgtKey

class MemXbarPrefetchContractTest extends AnyFlatSpec with ChiselSim {
  behavior of "the actual SimTop MemXbar prefetch contract"
  it should "preserve the CPU marker and leave a disjoint token tail despite full 18-bit external IDs" in {
    val defaults = new DefaultConfig
    implicit val p: Parameters = defaults.alterPartial {
      case DebugOptionsKey => defaults(DebugOptionsKey).copy(UseYuQuan = true)
    }
    var fabric: MemXbar = null
    simulate({
      fabric = LazyModule(new MemXbar)
      fabric.module
    }) { _ =>
      val (cpu, _) = fabric.cpuNode.out.head
      val (dev, _) = fabric.devNode.out.head
      val (mem, edge) = fabric.memNode.in.head
      assert(cpu.aw.bits.user.lift(PrefetchTgtKey).isDefined, "MemXbar CPU edge dropped PrefetchTgt")
      assert(dev.aw.bits.user.lift(PrefetchTgtKey).isEmpty, "Device edge must not fabricate hint capability")
      assert(mem.aw.bits.user.lift(PrefetchTgtKey).isDefined, "MemXbar memory edge dropped PrefetchTgt")
      assert(mem.ar.bits.id.getWidth == 18, "Regression must exercise the real 17-bit device plus 14-bit CPU namespace")
      assert(edge.master.endId <= (1 << 18) - 256, "No disjoint internal prefetch token tail remains")
    }
  }
  it should "leave legacy non-YuQuan memory ports unmarked" in {
    implicit val p: Parameters = new DefaultConfig
    var fabric: MemXbar = null
    simulate({
      fabric = LazyModule(new MemXbar)
      fabric.module
    }) { _ =>
      assert(fabric.cpuNode.out.head._1.aw.bits.user.lift(PrefetchTgtKey).isEmpty)
      assert(fabric.memNode.in.head._1.aw.bits.user.lift(PrefetchTgtKey).isEmpty)
    }
  }

}
