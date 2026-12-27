package xiangshan.mem.prefetch

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility.XSPerfAccumulate
import xiangshan.mem.prefetch.lldp._
import xiangshan.mem.prefetch.temporal._

/** Shared policy for LLDP and temporal L1 prefetching. All tags are physical
  * lines except the LLDT row and its PCs. Each bank has one update per cycle.
  * LLDT replacement and address-space flush take precedence over updates.
  */
private[prefetch] class LldpTpCooperation(withPause: Boolean = false)(implicit p: Parameters) extends PrefetchModule {
  import CooperationPolicy._
  require(blockOffBits == 6)
  private val lineBits = PAddrBits - blockOffBits
  private val aliasBits = cacheParams.aliasBitsOpt.getOrElse(1)
  private val lineLimit = (BigInt(1) << math.min(42, lineBits)).S
  val io = IO(new Bundle {
    val enable = Input(Bool())
    val cache = Input(new CooperationCacheEvents)
    val lldp = Flipped(new LLDPCooperation(VAddrBits, lineBits))
    val tp = Flipped(new TPJointIO(lineBits, aliasBits, VAddrBits, withPause))
  })
  private val ll = io.lldp
  private val tp = io.tp
  private val active = io.enable && !io.cache.clear
  private val pause = tp.paused.getOrElse(false.B)
  private val sendWindow = !pause
  private val owners = Module(new CooperationOwners)
  private val events = owners.io
  private val cache = RegNext(io.cache, 0.U.asTypeOf(io.cache))
  events.active := active
  events.pause := pause
  events.cache := Mux(RegNext(active, false.B), cache, 0.U.asTypeOf(cache))
  events.bind := ll.bind
  ll.grant := events.grant
  events.invalidate := ll.invalidate
  events.drop(0) := ll.drop
  for (i <- tp.drop.indices) { events.drop(i + 1) := tp.drop(i) }
  tp.enable := active
  tp.peek <> events.peek

  private val time = RegInit(0.U(16.W))
  time := time + 1.U
  private def invalid(row: UInt): Bool = ll.invalidate.valid && ll.invalidate.bits === row
  private def inc(v: UInt): UInt = v + !v.andR
  private def inRange(line: UInt): Bool = line.zext < lineLimit
  private val q = RegEnable(tp.result.bits, tp.result.valid)
  private val qEligible = if (withPause) RegEnable(tp.resultEligible.get, tp.result.valid) else true.B
  private val query = RegNext(tp.result.valid && active, false.B) && active && inRange(q.line)
  private val demand = query && !q.peek
  private val producers = VecInit(ll.relations.map(r => r.valid && r.bits.producerPC === q.pc))
  private val consumers = VecInit(ll.relations.map(r => r.valid && r.bits.consumerPC === q.pc))
  private val producerRow = OHToUInt(producers)
  private val consumerRow = OHToUInt(consumers)
  private val unique = PopCount(consumers) === 1.U
  private val producer = producers.asUInt.orR
  private val current = producer && ll.relations(producerRow).bits.current && q.fieldValid
  private def native(line: UInt): Bool = q.hit && q.targets.zipWithIndex.map { case (t, i) =>
    i.U < q.length && t.line === line
  }.reduce(_ || _)

  // Field replay and shortcut scoring share the descriptor, with independent
  // utility and probe counters in lanes 0/1 and 2/3 respectively.
  private class Control extends Bundle {
    val valid = Bool()
    val row = UInt(6.W)
    val kind = UInt(3.W)
    val reverse = Bool()
    val code = UInt(9.W)
    val strict = UInt(2.W)
    val relaxed = UInt(2.W)
    val score = Vec(4, SInt(3.W))
    val probe = Vec(4, UInt(4.W))
    def matches(r: UInt, k: UInt, d: Bool): Bool =
      valid && row === r && kind === k && reverse === d
  }
  private val controls = RegInit(0.U.asTypeOf(Vec(8, new Control)))
  // The first requesting writer wins. Hits can still read another slot.
  // Feedback precedes send training, edge allocation, then query probes.
  private case class Write(granted: Bool, index: UInt, value: Control, kill: Bool)
  private val writes = scala.collection.mutable.ArrayBuffer.empty[Write]
  private def write(want: Bool, index: UInt, value: Control, kill: Bool): Bool = {
    val grant = want && !writes.map(_.granted).foldLeft(false.B)(_ || _)
    writes += Write(grant, index, value, kill)
    grant
  }
  private def oldRef(index: UInt): Bool =
    writes.map(w => w.granted && w.index === index && w.kill).foldLeft(false.B)(_ || _)
  private def fresh(r: UInt, k: UInt, d: Bool): Control = {
    val c = WireDefault(0.U.asTypeOf(new Control))
    c.valid := true.B
    c.row := r
    c.kind := k
    c.reverse := d
    c
  }
  private val fb = events.feedback.bits
  private val ref = fb.ref
  private val relation = ll.relations(ref.row)
  private val expected = Mux(ref.reverse, relation.bits.producerPC, relation.bits.consumerPC)
  private val correct = ref.kind =/= edge || !fb.timely || (relation.valid && expected === fb.reader)
  private val fbIndex = ref.index
  private val oldScore = controls(fbIndex)
  private val update = WireDefault(oldScore)
  private val scoreLane = Cat(ref.kind === shortcut, ref.kind =/= edge && ref.lane)
  private val score = oldScore.score(scoreLane)
  update.score(scoreLane) := Mux(fb.timely, Mux(score >= 1.S, 3.S, score + 2.S),
    Mux(score === (-4).S, score, score - 1.S))
  private val reward = events.feedback.valid && correct &&
    oldScore.matches(ref.row, Mux(ref.kind === shortcut, field, ref.kind), ref.reverse)
  private val rewarded = write(reward, fbIndex, update, false.B)
  private val edgeRead = rewarded && fb.timely && ref.kind === edge

  private val t = events.train.bits
  private val train = events.train.valid && inRange(t.origin) && inRange(t.target.line)
  private val fieldIndex = control(t.row, field)
  private val oldField = controls(fieldIndex)
  private val sameRule = oldField.matches(t.row, field, false.B)
  private val sameType = sameRule && oldField.strict.orR && oldField.code(8, 6) === t.field(8, 6)
  private val sameField = sameType && oldField.code === t.field
  private val observed = WireDefault(Mux(sameRule, oldField, fresh(t.row, field, false.B)))
  observed.code := t.field
  observed.strict := Mux(sameField, inc(oldField.strict), 1.U)
  observed.relaxed := Mux(sameType, inc(oldField.relaxed), 1.U)
  when(!sameField) {
    for (i <- Seq(0, 2, 3)) {
      observed.score(i) := 0.S
      observed.probe(i) := 0.U
    }
  }
  private val trainedField = write(train, fieldIndex, observed, !sameField)

  private class History extends Bundle {
    val valid = Bool()
    val row = UInt(6.W)
    val kind = UInt(3.W)
    val reverse = Bool()
    val code = UInt(9.W)
    val origin = UInt(lineBits.W)
    val target = new TPLine(lineBits, aliasBits)
    val exact = UInt(2.W)
    val distance = UInt(2.W)
    val diverse = Bool()
    val admitted = Bool()
    val probe = UInt(3.W)
    def delta: SInt = target.line.zext - origin.zext
    def matches(r: UInt, k: UInt, d: Bool): Bool = valid && row === r && kind === k && reverse === d
  }
  private val history = RegInit(0.U.asTypeOf(Vec(4, new History)))
  private def predict(row: UInt, kind: UInt, reverse: Bool): (Bool, TPLine, Bool) = {
    val h = history(hash(row, kind, reverse)(1, 0))
    val matches = h.matches(row, kind, reverse) && Mux(kind === edge, h.admitted, h.code === q.field)
    val exact = h.exact >= 2.U && h.origin === q.line && h.target.line =/= q.line
    val sum = q.line.zext +& h.delta
    val distance = h.distance >= 3.U && (kind === edge || h.diverse) &&
      sum >= 0.S && sum < lineLimit && sum =/= q.line.zext
    val target = WireDefault(h.target)
    target.line := Mux(exact, h.target.line, sum.asUInt(lineBits - 1, 0))
    (matches && (exact || distance), target, !exact)
  }
  private val reverse = unique
  private val row = Mux(reverse, consumerRow, producerRow)
  private val visit = demand && (unique || producer)
  private val (edgeHit, edgeTarget, edgeLane) = predict(row, edge, reverse)
  private val (shortcutHit, shortcutTarget, shortcutLane) = predict(producerRow, shortcut, false.B)
  private val propose = visit && q.miss && edgeHit && !(q.replay && native(edgeTarget.line))
  private val proposals = RegInit(0.U(6.W))
  private val edgeSent = RegInit(0.U(8.W))
  private val edgeReady = RegInit(0.U(8.W))
  private val otherSent = RegInit(false.B)
  private val sample = RegInit(false.B)
  private val nextWindow = proposals === 32.U && propose
  private val sampleNow = Mux(nextWindow, !otherSent && edgeSent >= 8.U &&
    3.U * edgeReady < 2.U * edgeSent, sample)
  private val ordinal = Mux(nextWindow, 1.U, proposals + 1.U)
  private val edgeAllowed = propose && (!sampleNow || ordinal(1, 0) === 0.U)
  private val sentCount = Mux(nextWindow, 0.U, edgeSent) +& events.edgeSent
  edgeSent := Mux(sentCount > 255.U, 255.U, sentCount)
  edgeReady := Mux(nextWindow, edgeRead.asUInt, Mux(edgeRead, inc(edgeReady), edgeReady))
  otherSent := (!nextWindow && otherSent) || events.otherSent
  when(propose) { proposals := ordinal }
  when(nextWindow) { sample := sampleNow }
  when(!active) {
    proposals := 0.U
    sample := false.B
    edgeReady := 0.U
    edgeSent := 0.U
    otherSent := false.B
  }

  private def accessEdge(request: Bool, dir: Bool): (Bool, SInt) = {
    val index = control(row, edge, dir)
    val c = controls(index)
    val hit = c.matches(row, edge, dir) && !oldRef(index)
    val allocated = write(request && !hit, index, fresh(row, edge, dir), c.valid)
    (request && (hit || allocated), Mux(hit, c.score(0), 0.S))
  }
  private val (offerEdge, _) = accessEdge(edgeAllowed, reverse)

  // The last visit is for the pair, while gap samples are per direction.
  // A miss trains the edge from the previous endpoint to this endpoint.
  private class Visit extends Bundle {
    val valid = Bool()
    val row = UInt(6.W)
    val reverse = Bool()
    val line = UInt(lineBits.W)
    val time = UInt(16.W)
    val gaps = Vec(2, UInt(8.W))
    val count = Vec(2, UInt(4.W))
  }
  private val visits = RegInit(0.U.asTypeOf(Vec(4, new Visit)))
  private val vi = hash(row, hint)(1, 0)
  private val last = visits(vi)
  private val same = last.valid && last.row === row
  private val previous = Mux(same, last, 0.U.asTypeOf(last))
  private val gaps = Cat(previous.gaps(reverse)(6, 0), q.miss)
  private val count = previous.count(reverse) + (previous.count(reverse) < 8.U)
  private val pair = visit && q.miss && same && reverse =/= last.reverse && last.line =/= q.line &&
    time >= last.time && (time - last.time) <= 256.U
  private val (learnEdge, edgeScore) = accessEdge(pair, !reverse)
  when(visit) {
    val v = visits(vi)
    v := previous
    v.valid := true.B
    v.row := row
    v.reverse := reverse
    v.line := q.line
    v.time := time
    v.gaps(reverse) := gaps
    v.count(reverse) := count
  }

  // One shared history write. Actual LLDP sends take priority over visits.
  private val learnShortcut = train && t.origin =/= t.target.line
  private val hRow = Mux(learnShortcut, t.row, row)
  private val hKind = Mux(learnShortcut, shortcut, edge)
  private val hReverse = !learnShortcut && !reverse
  private val hi = hash(hRow, hKind, hReverse)(1, 0)
  private val prior = history(hi)
  private val retained = prior.matches(hRow, hKind, hReverse) && (!learnShortcut || prior.code === t.field)
  private val retainedHistory = Mux(retained, prior, 0.U.asTypeOf(prior))
  private val origin = Mux(learnShortcut, t.origin, last.line)
  private val target = Mux(learnShortcut, t.target.line, q.line)
  private val delta = target.zext - origin.zext
  private val small = delta =/= 0.S && delta > (-65536).S && delta < 65536.S
  private val stable = retainedHistory.distance.orR && retainedHistory.delta === delta
  private val exact = Mux(
    retainedHistory.exact.orR && retainedHistory.origin === origin && retainedHistory.target.line === target,
    inc(retainedHistory.exact),
    1.U
  )
  private val distance = Mux(!small, 0.U, Mux(stable, inc(retainedHistory.distance), 1.U))
  private val admit = (exact >= 2.U || distance >= 3.U) && count >= 3.U && PopCount(gaps) >= 2.U &&
    edgeScore >= (-1).S
  when(learnShortcut || learnEdge) {
    val h = history(hi)
    h.valid := true.B
    h.row := hRow
    h.kind := hKind
    h.reverse := hReverse
    h.code := Mux(learnShortcut, t.field, 0.U)
    h.origin := origin
    h.target.line := target
    h.target.alias := Mux(learnShortcut, t.target.alias, q.alias)
    h.exact := exact
    h.distance := distance
    h.diverse := small && stable && (retainedHistory.diverse || retainedHistory.origin =/= origin)
    h.admitted := !learnShortcut && (admit || retainedHistory.probe.andR)
    h.probe := Mux(learnShortcut || admit, retainedHistory.probe, retainedHistory.probe + 1.U)
  }

  private val hintFirst = q.targets(7)
  private val hintSecond = Mux(q.resident, q.targets(11), q.targets(4))
  private val hintEligible = query && q.peek && q.hit && unique && q.length > 7.U && hintFirst.line =/= q.line
  private val secondEligible = hintEligible && Mux(q.resident, q.length > 11.U, q.length > 4.U) &&
    hintSecond.line =/= q.line && hintSecond.line =/= hintFirst.line && inRange(hintSecond.line)
  private val descriptor = controls(control(producerRow, field))
  private val strict = descriptor.strict >= 2.U && descriptor.code === q.field
  private val fieldEligible = demand && !q.miss && q.producer && current && q.tpData.valid &&
    descriptor.matches(producerRow, field, false.B) && descriptor.code(8, 6) === q.field(8, 6) &&
    (strict || descriptor.relaxed >= 2.U)
  private val shortcutEligible = demand && q.miss && current && shortcutHit && !native(shortcutTarget.line)

  // Only one of these three decisions can come from a given query. The
  // second hint position has its own probe and is deferred by one cycle.
  private val choose = hintEligible || fieldEligible || shortcutEligible
  private val choiceRow = Mux(q.peek, consumerRow, producerRow)
  private val choiceKind = Mux(q.peek, hint, field)
  private val choiceLane = Mux(q.peek, false.B, Mux(q.miss, shortcutLane, !strict))
  private val ci = control(choiceRow, choiceKind)
  private val priorChoice = controls(ci)
  private val choiceHit = priorChoice.matches(choiceRow, choiceKind, false.B) && !oldRef(ci)
  private val newControl = fresh(choiceRow, choiceKind, false.B)
  private val create = write(choose && !fieldEligible && !choiceHit, ci, newControl, priorChoice.valid)
  private val available = choose && (choiceHit || create)
  private val choice = Mux(choiceHit, priorChoice, newControl)
  private val lowUtility = Mux(shortcutEligible, choice.score(2), choice.score(0)) < (-1).S
  private val highUtility = Mux(shortcutEligible, choice.score(3) >= 0.S, choice.score(1) >= 2.S)
  private val eligible = !lowUtility && (!choiceLane || highUtility)
  private val second = available && secondEligible && !lowUtility
  private val probeSecond = second && !highUtility
  private val lane = Cat(shortcutEligible, choiceLane || probeSecond)
  private val probed = WireDefault(choice)
  probed.probe(lane) := choice.probe(lane) + 1.U
  private val probe = write(available && (!eligible || probeSecond), ci, probed, false.B)
  private val sampled = probe && choice.probe(lane).andR
  private val allowed = available && (eligible || (sampled && !probeSecond))
  private val allowSecond = second && (highUtility || sampled)

  private val writeValid = writes.map(_.granted).reduce(_ || _)
  private val writeIndex = PriorityMux(writes.map(w => w.granted -> w.index).toSeq)
  private val writeValue = PriorityMux(writes.map(w => w.granted -> w.value).toSeq)
  private val kill = Wire(Valid(UInt(3.W)))
  kill.valid := writes.map(w => w.granted && w.kill).reduce(_ || _)
  kill.bits := writeIndex
  events.kill := kill
  when(writeValid) { controls(writeIndex) := writeValue }
  for ((c, i) <- controls.zipWithIndex) {
    when(!active || (invalid(c.row) && !(writeValid && writeIndex === i.U))) { c.valid := false.B }
  }
  for ((h, i) <- history.zipWithIndex) {
    when(!active || (invalid(h.row) && !((learnEdge || learnShortcut) && hi === i.U))) { h.valid := false.B }
  }
  for ((v, i) <- visits.zipWithIndex) {
    when(!active || time.andR || (invalid(v.row) && !(visit && vi === i.U))) { v.valid := false.B }
  }

  // Four shared deferred replay slots. The payload is either an aligned
  // scalar with its field code or a TP line with its virtual alias.
  private class Pending extends Bundle {
    val row = UInt(6.W)
    val isField = Bool()
    val lane = Bool()
    val code = UInt(9.W)
    val payload = UInt(64.W)
    val sameHint = Bool()
    def index: UInt = control(row, Mux(isField, field, hint))
    def killed: Bool = invalid(row) || (kill.valid && kill.bits === index)
  }
  private val pending = Reg(Vec(4, new Pending))
  private val canceled = RegInit(VecInit.fill(4)(false.B))
  private val head = RegInit(0.U(2.W))
  private val tail = RegInit(0.U(2.W))
  private val countPending = RegInit(0.U(3.W))
  private val entry = pending(head)
  private val pendingLive = active && countPending.orR && !canceled(head) && !entry.killed &&
    ll.relations(entry.row).valid
  ll.fieldReplay.valid := pendingLive && entry.isField
  ll.fieldReplay.bits.row := entry.row
  ll.fieldReplay.bits.lane := entry.lane
  ll.fieldReplay.bits.field := entry.code
  ll.fieldReplay.bits.bytes := entry.payload
  private val deferred = pendingLive && !entry.isField && sendWindow
  private val retire = countPending.orR && (!ll.fieldReplay.valid || ll.fieldReplay.ready)
  private val querySend = qEligible && sendWindow
  private val reserve = (allowSecond && querySend) || (allowed && fieldEligible)
  private val enqueue = reserve && (countPending < 4.U || retire)
  private val deferredTarget = entry.payload.asTypeOf(new TPLine(lineBits, aliasBits))
  private val directTarget = Mux(offerEdge, edgeTarget, Mux(hintEligible, hintFirst, shortcutTarget))
  private val candidate = Mux(deferred, deferredTarget, directTarget)
  private val issue = Wire(new CooperationRef)
  issue.kind := Mux(deferred || hintEligible, hint, Mux(offerEdge, edge, shortcut))
  issue.row := Mux(deferred, entry.row, Mux(offerEdge, row, choiceRow))
  issue.lane := deferred || Mux(offerEdge, edgeLane, choiceLane)
  issue.reverse := !deferred && offerEdge && reverse

  // TP sends (including native TP) own the recent-line write port first.
  private class Recent extends Bundle {
    val valid = Bool()
    val line = UInt(lineBits.W)
    val time = UInt(16.W)
    val sent = Bool()
  }
  private val recent = RegInit(0.U.asTypeOf(Vec(8, new Recent)))
  private def recentIndex(line: UInt): UInt = (line ^ (line >> 5))(2, 0)
  private def seen(line: UInt, actual: Bool): Bool = {
    val r = recent(recentIndex(line))
    r.valid && r.line === line && time >= r.time && (time - r.time) < 64.U && (!actual || r.sent)
  }
  private val cooldown = RegInit(0.U(2.W))
  private val attempt = deferred ||
    (querySend && (offerEdge || (allowed && (hintEligible || shortcutEligible))))
  private val admission = !events.tpSend.valid && (!cooldown.orR || (deferred && entry.sameHint)) &&
    inRange(candidate.line) && !seen(candidate.line, false.B)
  tp.candidate.valid := attempt && admission && events.grant.valid && !ll.bind.valid
  tp.candidate.bits.id := events.grant.bits
  tp.candidate.bits.target := candidate
  events.issue.valid := tp.candidate.fire
  events.issue.bits := issue
  private val send = events.tpSend.valid && inRange(events.tpSend.bits)
  private val recentLine = Mux(send, events.tpSend.bits, candidate.line)
  when(send || tp.candidate.fire) {
    val r = recent(recentIndex(recentLine))
    r.valid := true.B
    r.line := recentLine
    r.time := time
    r.sent := send
  }
  when(tp.candidate.fire) { cooldown := 3.U }
    .elsewhen(cooldown.orR) { cooldown := cooldown - 1.U }
  when(!active || time.andR) { recent.foreach(_.valid := false.B) }
  when(!active) { cooldown := 0.U }

  // A pause invalidates deferred hints, while independent LLDP field replays
  // remain live. New deferred hints are admitted only inside sendWindow.
  when(pause) {
    for ((slot, i) <- pending.zipWithIndex) {
      when(!slot.isField) { canceled(i) := true.B }
    }
  }
  for ((slot, i) <- pending.zipWithIndex) {
    when(slot.killed) { canceled(i) := true.B }
  }
  private val secondRecent = seen(hintSecond.line, true.B) ||
    (send && events.tpSend.bits === hintSecond.line)
  private val push = enqueue && !(allowSecond && secondRecent)
  when(push) {
    val slot = pending(tail)
    slot.row := choiceRow
    slot.isField := fieldEligible
    slot.lane := Mux(fieldEligible, choiceLane, true.B)
    slot.code := q.field
    slot.payload := Mux(fieldEligible, q.tpData.bits, hintSecond.asUInt)
    slot.sameHint := tp.candidate.fire && !deferred && hintEligible
    canceled(tail) := false.B
    tail := tail + 1.U
  }
  when(retire) { head := head + 1.U }
  countPending := countPending + push - retire
  when(!active) {
    countPending := 0.U
    head := 0.U
    tail := 0.U
  }

  XSPerfAccumulate("coop_hint_lookup", tp.peek.fire)
  XSPerfAccumulate("coop_hint_hit", query && q.peek && q.hit)
  XSPerfAccumulate("coop_hint_eligible", hintEligible)
  XSPerfAccumulate("coop_hint_second_queued", deferred && tp.candidate.fire)
  XSPerfAccumulate("coop_field_eligible", fieldEligible)
  XSPerfAccumulate("coop_shortcut_eligible", shortcutEligible)
  XSPerfAccumulate("coop_edge_eligible", propose)
  XSPerfAccumulate("coop_edge_sent", events.edgeSent)
  XSPerfAccumulate("coop_field_train", trainedField)
  XSPerfAccumulate("coop_field_deferred", push && fieldEligible)
  XSPerfAccumulate("coop_edge_train", learnEdge && !learnShortcut && (admit || retainedHistory.probe.andR))
  XSPerfAccumulate("coop_edge_sample_window", nextWindow && sampleNow)
  XSPerfAccumulate("coop_edge_wrong_reader", events.feedback.valid && !correct)
  XSPerfAccumulate("coop_shortcut_train", learnShortcut)
  XSPerfAccumulate("coop_port_conflict", (train && !trainedField) || (learnShortcut && learnEdge))
  XSPerfAccumulate("coop_control_replaced", kill.valid)
  XSPerfAccumulate("coop_replay_full", reserve && !enqueue)
  XSPerfAccumulate("coop_probe", sampled)
  XSPerfAccumulate("coop_admission_drop", attempt && !tp.candidate.fire)
  for ((k, name) <- Seq(hint -> "hint", field -> "field", edge -> "edge", shortcut -> "shortcut")) {
    val issued = if (name == "field") ll.bind.valid && !ll.bind.bits.training && ll.grant.valid
      else tp.candidate.fire && issue.kind === k
    XSPerfAccumulate(s"coop_${name}_queued", issued)
    XSPerfAccumulate(s"coop_${name}_timely", rewarded && fb.timely && ref.kind === k)
    XSPerfAccumulate(s"coop_${name}_negative", rewarded && !fb.timely && ref.kind === k)
  }
}
