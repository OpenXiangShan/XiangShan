package xiangshan.cache

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility.XSPerfAccumulate

case class AtomicContentionParams(sets: Int = 8, agePeriod: Int = 1024) {
  require(sets >= 2 && isPow2(sets))
  require(agePeriod >= 2 && isPow2(agePeriod))
}

object AtomicPolicy extends ChiselEnum {
  val local, offload, trial = Value
}

class AtomicHistory(tagBits: Int) extends Bundle {
  val valid = Bool()
  val tag = UInt(tagBits.W)
  val policy = AtomicPolicy()
  val uses = UInt(2.W)
  val conflict = Bool()
  val completed = UInt(5.W)
  val backoff = UInt(2.W)
  val age = UInt(4.W)
}

class AtomicContentionTable(params: AtomicContentionParams)(implicit p: Parameters) extends DCacheModule {
  require(blockBytes == 64)
  val io = IO(new Bundle {
    val query = Input(UInt(PAddrBits.W))
    val offload = Output(Bool())
    val localUse = Flipped(Valid(UInt(PAddrBits.W)))
    val remoteUse = Flipped(Valid(UInt(PAddrBits.W)))
    val lost = Flipped(Valid(UInt(PAddrBits.W)))
    val external = Input(Bool())
  })

  val indexBits = log2Ceil(params.sets)
  val historyTagBits = PAddrBits - blockOffBits - indexBits
  def index(addr: UInt): UInt = addr(blockOffBits + indexBits - 1, blockOffBits)
  def tag(addr: UInt): UInt = addr(PAddrBits - 1, blockOffBits + indexBits)
  val empty = 0.U.asTypeOf(new AtomicHistory(historyTagBits))
  val rows = RegInit(VecInit.fill(params.sets)(VecInit.fill(2)(empty)))
  val victim = RegInit(VecInit.fill(params.sets)(false.B))
  val (_, tick) = Counter(true.B, params.agePeriod)
  val lookup = rows(index(io.query))
  io.offload := lookup.map(entry => entry.valid && entry.tag === tag(io.query) &&
    entry.policy === AtomicPolicy.offload).reduce(_ || _)

  assert(!(io.localUse.valid && io.remoteUse.valid))
  val addr = Mux(io.localUse.valid, io.localUse.bits, io.remoteUse.bits)
  val bank = index(addr)
  val ways = rows(bank)
  val hits = VecInit(ways.map(entry => entry.valid && entry.tag === tag(addr)))
  val hit = hits.asUInt.orR
  val way = Mux(hit, hits(1), ways(0).valid && (!ways(1).valid || victim(bank)))
  val update = io.localUse.valid || io.remoteUse.valid && hit
  val previous = Mux(hit, ways(way), empty)
  val next = WireDefault(previous)
  next.valid := true.B
  next.tag := tag(addr)
  next.age := 0.U
  val limit = MuxLookup(previous.backoff, 31.U)(Seq(0.U -> 7.U, 1.U -> 15.U))
  val trial = previous.policy === AtomicPolicy.trial
  when(io.localUse.valid) {
    when(previous.uses === 0.U) {
      next.uses := 1.U
    }.otherwise {
      next.uses := 2.U
      next.conflict := false.B
      next.policy := AtomicPolicy.local
      next.completed := 0.U
      next.backoff := 0.U
    }
  }.elsewhen(previous.policy === AtomicPolicy.offload) {
    next.completed := previous.completed + 1.U
    when(previous.completed === limit) {
      next.policy := AtomicPolicy.trial
      next.completed := 0.U
    }
  }

  when(update) { victim(bank) := !way }
  for ((row, setId) <- rows.zipWithIndex) {
    for ((entry, wayId) <- row.zipWithIndex) {
      val loss = io.lost.valid && index(io.lost.bits) === setId.U && entry.valid && entry.tag === tag(io.lost.bits)
      val write = update && bank === setId.U && way === wayId.U
      when(write && !(hit && loss)) {
        entry := next
      }.elsewhen(loss) {
        when(io.external && entry.uses === 1.U) {
          entry.age := 0.U
          entry.uses := 0.U
          entry.conflict := true.B
          entry.completed := 0.U
          when(entry.conflict) {
            entry.policy := AtomicPolicy.offload
            when(entry.policy === AtomicPolicy.trial && entry.backoff < 2.U) {
              entry.backoff := entry.backoff + 1.U
            }
          }
        }.otherwise {
          entry.valid := false.B
        }
      }.elsewhen(tick && entry.valid) {
        entry.age := entry.age + 1.U
        when(entry.age.andR) { entry.valid := false.B }
      }
    }
  }

  XSPerfAccumulate("act_external_loss", io.lost.valid && io.external)
  XSPerfAccumulate("act_trial", io.localUse.valid && trial && previous.uses === 0.U)
  XSPerfAccumulate("act_reuse", io.localUse.valid && previous.uses =/= 0.U)
  XSPerfAccumulate("act_victim", io.localUse.valid && !hit && ways(way).valid)
}
