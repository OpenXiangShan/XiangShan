package xiangshan.mem.prefetch.temporal

import chisel3._
import chisel3.util._

private[prefetch] class TPPeek(lineBits: Int, pcBits: Int) extends Bundle {
  val pc = UInt(pcBits.W)
  val line = UInt(lineBits.W)
  val resident = Bool()
  val stale = Bool()
}

private[prefetch] class TPJointDemand extends Bundle {
  val miss = Bool()
  val field = UInt(9.W)
  val fieldValid = Bool()
  val tpData = Valid(UInt(64.W))
}

private[prefetch] class TPJointContext(aliasBits: Int, pcBits: Int) extends TPJointDemand {
  val pc = UInt(pcBits.W)
  val alias = UInt(aliasBits.W)
  val resident = Bool()
  val producer = Bool()
}

private[prefetch] class TPJointResult(lineBits: Int, aliasBits: Int, pcBits: Int)
    extends TPJointContext(aliasBits, pcBits) {
  val peek = Bool()
  val line = UInt(lineBits.W)
  val hit = Bool()
  val replay = Bool()
  val length = UInt(log2Ceil(TPAddress.maxRecordLength + 1).W)
  val targets = Vec(TPAddress.maxRecordLength, new TPLine(lineBits, aliasBits))
}

private[prefetch] class TPJointCandidate(lineBits: Int, aliasBits: Int) extends Bundle {
  val target = new TPLine(lineBits, aliasBits)
  val id = UInt(12.W)
}

private[prefetch] class TPJointSendIO(lineBits: Int, aliasBits: Int) extends Bundle {
  val candidate = Flipped(Decoupled(new TPJointCandidate(lineBits, aliasBits)))
  // Candidate queue, L1 send queue, TLB stage, PMP stage, and an input reject
  // can all release distinct cooperative owners in the same cycle.
  val drop = Vec(5, Valid(UInt(12.W)))
}

private[prefetch] class TPJointIO(
  lineBits: Int,
  aliasBits: Int,
  pcBits: Int,
  withPause: Boolean = false
)
    extends TPJointSendIO(lineBits, aliasBits) {
  val enable = Input(Bool())
  val peek = Flipped(Decoupled(new TPPeek(lineBits, pcBits)))
  val result = Valid(new TPJointResult(lineBits, aliasBits, pcBits))
  val resultEligible = Option.when(withPause)(Bool())
  val paused = Option.when(withPause)(Bool())
}

private[prefetch] class TPRolelessStats extends Bundle {
  val trials = Bool()
  val protectedHit = Bool()
  val restored = Bool()
  val sampled = Bool()
  val skipped = Bool()
}

/** Only the Filter path is sampled. The probe advances on accepted weak hits
  * so stalls and eligible high-confidence streams do not change its phase.
  */
private[prefetch] class TPRoleless extends Module {
  val io = IO(new Bundle {
    val enable = Input(Bool())
    val hit = Input(Bool())
    val accepted = Input(Bool())
    val conf = Input(new TPConfResult)
    val skip = Output(Bool())
    val stats = Output(new TPRolelessStats)
  })

  private val trial = io.enable && io.hit && !io.conf.roles.orR
  private val protect = io.conf.sentEvidence >= 8.U && io.conf.timeliness >= 40.U
  private val restore = io.conf.sentEvidence >= 3.U && io.conf.timeliness >= 34.U
  private val probe = RegInit(0.U(3.W))
  private val weakHit = trial && !restore
  when(io.accepted && weakHit) { probe := probe + 1.U }
  io.skip := weakHit && !probe.andR
  io.stats.trials := io.accepted && trial
  io.stats.protectedHit := io.stats.trials && protect
  io.stats.restored := io.stats.trials && restore && !protect
  io.stats.sampled := io.accepted && weakHit && probe.andR
  io.stats.skipped := io.accepted && io.skip
}
