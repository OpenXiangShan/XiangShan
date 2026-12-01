package xiangshan.mem.prefetch

import chisel3._
import utility.mbist.Mbist.maxMbistDataWidth
import utility.sram.{SRAMReadBus, SRAMTemplate, SRAMWriteBus, SramHelper}

/** One synchronous RW port. Preserve logical way masks even when the SRAM
  * template subdivides a wide way into equal-width physical mask segments.
  */
private[prefetch] class PrefetchSRAM[T <: Data](gen: T, set: Int, way: Int = 1) extends Module {
  val io = IO(new Bundle {
    val r = Flipped(new SRAMReadBus(gen, set, way))
    val w = Flipped(new SRAMWriteBus(gen, set, way))
  })

  private val wordBits = Iterator.from(gen.getWidth).find { width =>
    val (segments, _) = SramHelper.getNodeNumForEachWayAndNodeNum_Nto1(width, 1, maxMbistDataWidth)
    width % segments == 0
  }.get
  private val array = Module(new SRAMTemplate(UInt(wordBits.W), set, way, singlePort = true))
  array.io.r(io.r.req.valid, io.r.req.bits.setIdx)
  io.r.req.ready := array.io.r.req.ready
  array.io.w(io.w.req.valid, VecInit(io.w.req.bits.data.map(_.asUInt.pad(wordBits))),
    io.w.req.bits.setIdx, io.w.req.bits.waymask.getOrElse(1.U(1.W)))
  io.w.req.ready := array.io.w.req.ready
  for (i <- 0 until way) {
    io.r.resp.data(i) := array.io.r.resp.data(i)(gen.getWidth - 1, 0).asTypeOf(gen)
  }
  assert(!(io.r.req.fire && io.w.req.fire))
}
