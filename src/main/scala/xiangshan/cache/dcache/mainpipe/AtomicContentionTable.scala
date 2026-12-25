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
}
