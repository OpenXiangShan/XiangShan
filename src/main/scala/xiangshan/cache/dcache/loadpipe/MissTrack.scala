/***************************************************************************************
* Copyright (c) 2020-2021 Institute of Computing Technology, Chinese Academy of Sciences
* Copyright (c) 2020-2021 Peng Cheng Laboratory
*
* XiangShan is licensed under Mulan PSL v2.
* You can use this software according to the terms and conditions of the Mulan PSL v2.
* You may obtain a copy of Mulan PSL v2 at:
*          http://license.coscl.org.cn/MulanPSL2
*
* THIS SOFTWARE IS PROVIDED ON AN "AS IS" BASIS, WITHOUT WARRANTIES OF ANY KIND,
* EITHER EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO NON-INFRINGEMENT,
* MERCHANTABILITY OR FIT FOR A PARTICULAR PURPOSE.
*
* See the Mulan PSL v2 for more details.
***************************************************************************************/

package xiangshan.cache

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility._

class MissTrackLine(implicit p: Parameters) extends DCacheBundle {
  val vaddr = UInt(VAddrBits.W)
  val paddr = UInt(PAddrBits.W)
}

class MissTrackResident(implicit p: Parameters) extends DCacheBundle {
  val vaddr = UInt(VAddrBits.W)
  val way = UInt(nWays.W)
}

class MissTrackInvalidate(implicit p: Parameters) extends DCacheBundle {
  val idx = UInt(idxBits.W)
  val way = UInt(nWays.W)
}

class MissTrackLoadIO(implicit p: Parameters) extends DCacheBundle {
  val s0_valid = Bool()
  val s0_vaddr = UInt(VAddrBits.W)
  // Accurate resident-hit training, independent of WPU prediction.
  val s2 = Valid(new MissTrackResident)
}

class MissTrackUpdate(implicit p: Parameters) extends DCacheBundle {
  val idx = UInt(idxBits.W)
  val tag = UInt((VAddrBits - blockOffBits - log2Ceil(cfg.missTrackSets)).W)
  val wayIndex = UInt(wayBits.W)
}

/** Two-way history of confirmed L1 residents. The low virtual line bits select a set.
  * S0 compares both remaining tags and registers a unique match for S1. All matching
  * L1 slots can refresh in parallel, while a round-robin arbiter admits one new slot.
  * MissQueue and the normal S2 miss path retain ownership of in-flight transactions.
  */
class MissTrack(implicit p: Parameters) extends DCacheModule {
  private val sets = cfg.missTrackSets
  private val setBits = log2Ceil(sets)
  // Both L1 index modes retain the page-offset bits used to locate a predictor set.
  require(setBits <= pgUntagBits - blockOffBits)

  val io = IO(new Bundle {
    val loads = Input(Vec(LoadPipelineWidth, new MissTrackLoadIO))
    val install = Flipped(Valid(new MissTrackResident))
    // Tag replacement OR meta invalidation, at the actual write handshake.
    val invalidate = Flipped(Valid(new MissTrackInvalidate))
    val clear = Input(Bool())
    val spec = Output(Vec(LoadPipelineWidth, Bool()))
  })

  private val ways = 0 until 2
  private val virtualTagBits = VAddrBits - blockOffBits - setBits
  private val slotBits = idxBits - setBits + wayBits
  private val tags = ways.map(_ => Reg(Vec(sets, UInt(virtualTagBits.W))))
  private val slots = ways.map(_ => Reg(Vec(sets, UInt(slotBits.W))))
  private val valids = ways.map(_ => RegInit(VecInit(Seq.fill(sets)(false.B))))

  private def setOf(lineOrIndex: UInt): UInt = if (setBits == 0) 0.U else lineOrIndex(setBits - 1, 0)
  private def tagOf(va: UInt): UInt = va(VAddrBits - 1, blockOffBits + setBits)
  // Low L1 index bits are implicit in the row. Retain the hashed high index bits
  // and L1 way to distinguish cache slots that share this predictor set.
  private def slotOf(u: MissTrackUpdate): UInt =
    if (idxBits == setBits) u.wayIndex else Cat(u.idx(idxBits - 1, setBits), u.wayIndex)
  private def sameSlot(a: MissTrackUpdate, b: MissTrackUpdate): Bool =
    a.idx === b.idx && a.wayIndex === b.wayIndex
  private def overlaps(idx: UInt, way: UInt, inv: Valid[MissTrackInvalidate]): Bool =
    inv.valid && inv.bits.idx === idx && (inv.bits.way & way).orR

  // A hit observed in s1 is trained in s2. Do not resurrect a line invalidated
  // either during that observation or during the training cycle.
  val previousInvalidate = RegNext(io.invalidate, 0.U.asTypeOf(io.invalidate))
  val previousClear = RegNext(io.clear, false.B)
  val events = Wire(Vec(1 + LoadPipelineWidth, Valid(new MissTrackUpdate)))
  events := 0.U.asTypeOf(events)
  // Count existing S1 decisions without a separate monitor or truth interface
  val filterHit = Wire(Vec(LoadPipelineWidth, Bool()))

  private def makeUpdate(va: UInt, way: UInt): MissTrackUpdate = {
    val u = Wire(new MissTrackUpdate)
    u.idx := get_dcache_idx(va)
    u.tag := tagOf(va)
    u.wayIndex := OHToUInt(way)
    u
  }

  // The wrapper delays a completed MainPipe installation by one cycle. A newer
  // invalidation wins; the previous invalidation may be this install's own write.
  events(0).valid := io.install.valid && PopCount(io.install.bits.way) === 1.U &&
    !overlaps(get_dcache_idx(io.install.bits.vaddr), io.install.bits.way, io.invalidate)
  events(0).bits := makeUpdate(io.install.bits.vaddr, io.install.bits.way)
  for (w <- 0 until LoadPipelineWidth) {
    val q = io.loads(w)
    val truth = q.s2.bits
    val training = events(1 + w)
    training.bits := makeUpdate(truth.vaddr, truth.way)
    val truthIdx = get_dcache_idx(truth.vaddr)
    training.valid := q.s2.valid && PopCount(truth.way) === 1.U && !previousClear &&
      !overlaps(truthIdx, truth.way, io.invalidate) &&
      !overlaps(truthIdx, truth.way, previousInvalidate)

    val set = setOf(q.s0_vaddr >> blockOffBits)
    val hits = ways.map(w => valids(w)(set) && tags(w)(set) === tagOf(q.s0_vaddr))
    // An ambiguous virtual line in two distinct L1 slots must still speculate.
    val s0Resident = (hits(0) ^ hits(1)) && !io.clear
    // Compare the pre-maintenance S0 table, then capture only the decision.
    // Stale records or changed mappings can still lose an early reservation.
    val s1Resident = RegNext(s0Resident, false.B)
    val s1Sampled = RegNext(q.s0_valid, false.B)
    io.spec(w) := !s1Resident && s1Sampled && !io.clear
    filterHit(w) := s1Resident && s1Sampled && !io.clear
  }

  // Select one event per cache slot for both maintenance and insertion. The events
  // are ordered by semantic priority: installation, then hit.
  val canonicalEvents = Wire(Vec(events.length, Valid(new MissTrackUpdate)))
  for (i <- events.indices) {
    canonicalEvents(i).bits := events(i).bits
    val shadowed = if (i == 0) false.B else VecInit((0 until i).map { j =>
      events(j).valid && sameSlot(events(j).bits, events(i).bits)
    }).asUInt.orR
    canonicalEvents(i).valid := events(i).valid && !shadowed
  }

  val eventSets = canonicalEvents.map(u => setOf(u.bits.idx))
  val refreshes = canonicalEvents.zipWithIndex.map { case (event, i) =>
    VecInit(ways.map { w =>
      val set = eventSets(i)
      event.valid && valids(w)(set) && slots(w)(set) === slotOf(event.bits)
    })
  }

  val inv = io.invalidate
  val invSet = setOf(inv.bits.idx)
  val invalidated = VecInit(ways.map { w =>
    val slot = slots(w)(invSet)
    val sameIdx = if (idxBits == setBits) true.B else (slot >> wayBits) === (inv.bits.idx >> setBits)
    inv.valid && valids(w)(invSet) && sameIdx && inv.bits.way(slot(wayBits - 1, 0))
  })

  val insert = Module(new RRArbiter(new MissTrackUpdate, events.length))
  for (i <- events.indices) {
    insert.io.in(i).valid := !io.clear && canonicalEvents(i).valid && !refreshes(i).asUInt.orR
    insert.io.in(i).bits := canonicalEvents(i).bits
  }
  insert.io.out.ready := true.B
  val incoming = insert.io.out.bits
  val insertSet = setOf(incoming.idx)
  val nextVictim = RegInit(VecInit(Seq.fill(sets)(false.B)))
  for (s <- 0 until sets) {
    val insertHere = insert.io.out.fire && insertSet === s.U
    val invalidateHere = invSet === s.U
    // Select this set's victim in parallel with arbitration, treating same-cycle invalidations as empty ways.
    val occupied = ways.map { w =>
      valids(w)(s) && !(invalidateHere && invalidated(w))
    }
    val victim = occupied(0) && (!occupied(1) || nextVictim(s))
    when (io.clear) { nextVictim(s) := false.B }
      .elsewhen (insertHere) { nextVictim(s) := !victim }

    for (w <- ways) {
      val replace = insertHere && victim === w.U
      val refresh = events.indices.map(i => eventSets(i) === s.U && refreshes(i)(w))
      when (replace) {
        tags(w)(s) := incoming.tag
        slots(w)(s) := slotOf(incoming)
      }.elsewhen (ParallelORR(refresh)) {
        tags(w)(s) := ParallelMux(refresh.zip(canonicalEvents.map(_.bits.tag)))
      }
      when (io.clear) { valids(w)(s) := false.B }
        .elsewhen (replace) { valids(w)(s) := true.B }
        .elsewhen (invalidateHere && invalidated(w)) { valids(w)(s) := false.B }
    }
  }

  XSPerfAccumulate("mtrack_queries", PopCount(io.loads.map(_.s0_valid)))
  XSPerfAccumulate("mtrack_hits", PopCount(filterHit))
  XSPerfAccumulate("mtrack_eligible", PopCount(io.spec))
  XSPerfAccumulate("mtrack_update_hit_seen", PopCount(io.loads.map(_.s2.valid)))
  XSPerfAccumulate("mtrack_update_install", io.install.valid)
  XSPerfAccumulate("mtrack_resident_invalidated", PopCount(invalidated))
  XSPerfAccumulate("mtrack_insert", insert.io.out.fire)
  XSPerfAccumulate("mtrack_insert_not_selected", PopCount(insert.io.in.map(_.valid)) - insert.io.out.fire.asUInt)
  XSPerfAccumulate("mtrack_event_coalesced", PopCount(events.map(_.valid)) - PopCount(canonicalEvents.map(_.valid)))
  XSPerfAccumulate("mtrack_clear", io.clear)
}
