package xiangshan.mem.prefetch.temporal

import chisel3._
import chisel3.util._

/** Track the physical location of a queued snapshot, independently of the
  * queue's payload. A replacement marks just that snapshot stale, even if
  * its generation subsequently wraps while the head is blocked. All queues
  * here are non-flowing. A simultaneous pop/push reads the old head.
  */
private[prefetch] object TPProbeFence {
  private def watch[T <: Data](q: Queue[T], location: UInt, replaced: UInt => Bool): Bool = {
    val slots = q.entries
    val enq = Counter(slots)
    val deq = Counter(slots)
    val tags = Reg(Vec(slots, UInt(location.getWidth.W)))
    val stale = RegInit(VecInit.fill(slots)(false.B))
    for (i <- 0 until slots) {
      when(q.io.enq.fire && enq.value === i.U) {
        tags(i) := location
        stale(i) := replaced(location)
      }.elsewhen(replaced(tags(i))) {
        stale(i) := true.B
      }
    }
    when(q.io.enq.fire) { enq.inc() }
    when(q.io.deq.fire) { deq.inc() }
    q.io.flush.foreach { flush =>
      when(flush) { enq.reset(); deq.reset() }
    }
    q.io.deq.valid && (stale(deq.value) || replaced(tags(deq.value)))
  }

  def conf[T <: Data](q: Queue[T], id: TPConfIdentity, allocations: Vec[ValidIO[TPConfIdentity]]): Bool =
    watch(q, Cat(id.set, id.way), tag => allocations.map { a =>
      a.valid && Cat(a.bits.set, a.bits.way) === tag
    }.reduce(_ || _))

  def record[T <: Data](q: Queue[T], ref: TPRecordRef, installation: ValidIO[TPRecordRef]): Bool =
    watch(q, ref.slot, tag => installation.valid && installation.bits.slot === tag)
}
