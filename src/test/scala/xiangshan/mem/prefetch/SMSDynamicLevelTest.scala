// Copyright (c) 2026 Beijing Institute of Open Source Chip (BOSC)
// XiangShan is licensed under Mulan PSL v2. See LICENSE for details.

package xiangshan.mem.prefetch

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import top.DefaultConfig
import utility.{PerfCounterOptions, PerfCounterOptionsKey, XSPerfLevel}
import xiangshan.{DFTOptions, DFTOptionsKey, XSCoreParamsKey, XSTileKey}

class SMSDynamicLevelTest extends AnyFlatSpec with ChiselSim {
  private def config(sms: SMSParams): Parameters = {
    val base = new DefaultConfig
    lazy val core = base(XSTileKey).head.copy(prefetcher = Seq(sms))
    base.alterPartial {
      case XSCoreParamsKey => core
      case DFTOptionsKey => DFTOptions(EnableMbist = false)
      case PerfCounterOptionsKey => PerfCounterOptions(false, false, XSPerfLevel.VERBOSE, 0)
    }
  }

  private def mask(lines: Int*): Int = lines.foldLeft(0)((bits, line) => bits | (1 << line))

  "ACT" should "mark allocations including adjacent matches as triggers, and resident hits as nontriggers" in {
    simulate(new ActiveGenerationTable()(config(SMSParams()))) { dut =>
      val in = dut.io.s0_lookup
      dut.io.agt_en.poke(false.B)
      dut.io.s2_stride_hit.poke(false.B)
      dut.io.s0_dcache_evict.valid.poke(false.B)
      dut.io.act_threshold.poke(12.U)
      dut.io.act_stride.poke(1.U)
      def lookup(region: Int, offset: Int, trigger: Boolean): Unit = {
        in.valid.poke(true.B)
        in.bits.region_tag.poke(region.U)
        in.bits.region_p1_tag.poke((region + 1).U)
        in.bits.region_m1_tag.poke((region - 1).U)
        in.bits.region_offset.poke(offset.U)
        in.bits.pht_index.poke(1.U)
        in.bits.pht_tag.poke(2.U)
        in.bits.allow_cross_region_p1.poke(true.B)
        in.bits.allow_cross_region_m1.poke(true.B)
        in.bits.region_p1_cross_page.poke(false.B)
        in.bits.region_m1_cross_page.poke(false.B)
        in.bits.region_paddr.poke(region.U)
        in.bits.region_vaddr.poke(region.U)
        dut.clock.step()
        in.valid.poke(false.B)
        dut.clock.step()
        dut.io.s2_pht_lookup.valid.expect(true.B)
        dut.io.s2_pht_lookup.bits.trigger.expect(trigger.B)
        dut.io.s2_pht_lookup.bits.region_offset.expect(offset.U)
      }
      lookup(8, 0, trigger = true)
      lookup(9, 1, trigger = true)
      lookup(9, 2, trigger = false)
      lookup(7, 3, trigger = true)
    }
  }

  private def trainPht(dut: PatternHistoryTable, scores: Map[Int, Int]): Unit = {
    val train = dut.io.agt_update
    train.bits.pht_index.poke(1.U)
    train.bits.pht_tag.poke(2.U)
    train.bits.region_tag.poke(8.U)
    train.bits.region_bit_single.poke(0.U)
    train.bits.single_update.poke(false.B)
    train.bits.has_been_signal_updated.poke(false.B)
    train.bits.decr_mode.poke(false.B)
    dut.io.s2_agt_lookup.valid.poke(false.B)
    // Full AGT evictions at opposite ends train both halves of the relative histogram.
    // For each bit, all absent rounds precede all increments.
    val rounds = scores.values.max
    for (origin <- Seq(0, 15); round <- 1 to rounds) {
      val lines = scores.collect {
        case (delta, score) if (0 until 16).contains(origin + delta) && round > rounds - score => origin + delta
      }.toSeq
      train.valid.poke(true.B)
      train.bits.region_offset.poke(origin.U)
      train.bits.region_bits.poke((mask(lines: _*) | mask(origin)).U)
      train.bits.access_cnt.poke((lines.size + 1).U)
      dut.clock.step()
      train.valid.poke(false.B)
      dut.clock.step(7)
    }
  }

  private def lookupPht(dut: PatternHistoryTable, va: Int, pa: Int, origin: Int, trigger: Boolean): Unit = {
    val lookup = dut.io.s2_agt_lookup
    lookup.valid.poke(true.B)
    lookup.bits.trigger.poke(trigger.B)
    lookup.bits.pht_tag.poke(2.U)
    lookup.bits.pht_index.poke(1.U)
    lookup.bits.region_vaddr.poke(va.U)
    lookup.bits.region_paddr.poke(pa.U)
    lookup.bits.region_offset.poke(origin.U)
    lookup.bits.region_bit_single.poke(mask(origin).U)
    dut.clock.step()
    lookup.valid.poke(false.B)
  }

  for ((mode, params) <- Seq(
    "default" -> SMSParams(),
    "custom" -> SMSParams(pht_hist_bits = 4, pht_high_threshold = 7, pht_mid_threshold = 5, pht_low_threshold = 2),
    "legacy" -> SMSParams(pht_hist_bits = 2, enable_dynamic_level = false)
  )) {
    "PHT " + mode should "classify trained counters and align both masks in all three regions" in {
      simulate(new PatternHistoryTable()(config(params))) { dut =>
        val out = dut.io.pf_gen_req
        val scores = Map(-15 -> 3, -14 -> 4, -2 -> 6, -1 -> 2, 1 -> 1, 2 -> 3, 3 -> 4, 4 -> 5,
          5 -> 6, 6 -> 7, 14 -> 4, 15 -> 3)
        trainPht(dut, scores)

        // Each expected address comes from signed line arithmetic, independently of the RTL shifts.
        for (trigger <- Seq(true, false); origin <- Seq(0, 7, 15)) {
          val va = if (origin == 0) 0x100 else 0x103
          val pa = 0x200000 + (va & 3)
          val expected = scala.collection.mutable.Map.empty[Int, (Int, Int, Boolean, Boolean)]
          for ((delta, raw) <- scores) {
            val (l2, l3) = mode match {
              case "default" => (trigger && raw >= 4, if (trigger) raw == 3 else raw >= 6)
              case "custom" =>
                val toL2 = trigger && raw >= params.pht_mid_threshold
                (toL2, !toL2 && raw >= (if (trigger) params.pht_low_threshold else params.pht_high_threshold))
              case "legacy" => (raw >= (1 << (params.pht_hist_bits - 1)), false)
            }
            if (l2 || l3) {
              val region = Math.floorDiv(origin + delta, 16)
              val bit = mask(Math.floorMod(origin + delta, 16))
              val physical = (va + region) / 4 == va / 4
              val addr = (if (physical) pa else va) + region
              val (bits, maskL2, _, _) = expected.getOrElse(addr, (0, 0, physical, region < 0))
              expected(addr) = (bits | bit, if (l2) maskL2 | bit else maskL2, physical, region < 0)
            }
          }
          lookupPht(dut, va, pa, origin, trigger)
          dut.io.s2_agt_lookup.bits.trigger.poke((!trigger).B)
          for (_ <- 0 until 12) {
            if (out.valid.peek().litToBoolean) {
              val addr = out.bits.region_addr.peek().litValue.toInt
              val (bits, maskL2, physical, decr) = expected.remove(addr).getOrElse(
                fail(s"unexpected or duplicate region $addr for $mode, trigger=$trigger, origin=$origin"))
              out.bits.region_bits.expect(bits.U)
              out.bits.l2_mask.expect(maskL2.U)
              out.bits.paddr_valid.expect(physical.B)
              out.bits.region_vaddr.expect((if (physical) va + (addr - pa) else addr).U)
              out.bits.decr_mode.expect(decr.B)
            }
            dut.clock.step()
          }
          assert(expected.isEmpty, s"missing regions for $mode, trigger=$trigger, origin=$origin: $expected")
        }
      }
    }
  }

  // Distinct PHT sizes keep SramProto.defMap from reusing an SRAM across elaborations.
  for ((direction, dynamic, phtSize) <- Seq((1, true, 8), (-1, true, 16), (1, false, 32))) {
    s"PHT adjacent slot ($direction, dynamic=$dynamic)" should "merge only held predictions for the same target" in {
      simulate(new PatternHistoryTable()(config(SMSParams(enable_dynamic_level = dynamic, pht_size = phtSize)))) { dut =>
        trainPht(dut, Map(direction -> 6, 2 * direction -> 6, 4 * direction -> 4))
        val decr = direction < 0
        def line(i: Int): Int = if (decr) 15 - i else i
        def lines(offsets: Int*): Int = mask(offsets.map(line): _*)
        val va = if (decr) 0x102 else 0x103 // decrement within the page, increment across it
        val pa = 0x200000 + (va & 3)
        val out = dut.io.pf_gen_req

        def expectReq(vaddr: Int, addr: Int, physical: Boolean, bits: Int, l2: Int, descending: Boolean): Unit = {
          out.valid.expect(true.B)
          out.bits.region_vaddr.expect(vaddr.U)
          out.bits.region_addr.expect(addr.U)
          out.bits.paddr_valid.expect(physical.B)
          out.bits.region_bits.expect(bits.U)
          out.bits.l2_mask.expect(l2.U)
          out.bits.decr_mode.expect(descending.B)
          dut.clock.step()
        }

        def pair(nextVa: Int, nextPa: Int, held: Boolean, merge: Boolean): Unit = {
          lookupPht(dut, va, pa, line(if (held) 14 else 15), trigger = true)
          lookupPht(dut, nextVa, nextPa, line(15), trigger = false)
          dut.clock.step(3) // First lookup advances from S1 to S4.
          if (held) {
            // The current region wins arbitration while adjacent lines 0 and 2 (mirrored for decr) wait.
            expectReq(va, pa, true, lines(15), lines(15), false)
          } else {
            val target = va + direction
            val physical = target / 4 == va / 4
            val firstBits = lines(0, 1, 3)
            expectReq(target, if (physical) pa + direction else target, physical, firstBits, firstBits, decr)
          }
          val fresh = if (dynamic) lines(0, 1) else lines(0, 1, 3)
          val kept = if (merge) lines(0, 2) else 0
          val target = nextVa + direction
          val physical = target / 4 == nextVa / 4
          expectReq(target, if (physical) nextPa + direction else target, physical,
            fresh | kept, if (dynamic) kept else fresh, decr)
          out.valid.expect(false.B)
        }

        pair(va, pa, held = true, merge = dynamic)
        pair(va, pa, held = false, merge = false)
        pair(va + 0x840, pa, held = true, merge = false) // colliding VA hash, same source PA
        if (decr) pair(va, pa + 4, held = true, merge = false) // same VA but distinct known target PAs
      }
    }
  }

  private val filterConfig = config(SMSParams(pf_filter_size = 2))
  private val baseRegion = 0x200000

  private def initFilter(dut: PrefetchFilter): Unit = {
    dut.io.enable.poke(false.B)
    dut.io.allow_insert.poke(true.B)
    dut.io.gen_req.valid.poke(false.B)
    dut.io.gen_req.bits.debug_source_type.poke(dut.HW_PREFETCH_PHT_CUR.U)
    dut.io.l2_pf_addr.ready.poke(true.B)
    dut.io.l3_pf_addr.ready.poke(true.B)
    dut.io.tlb_req.req.ready.poke(true.B)
    dut.io.tlb_req.resp.valid.poke(false.B)
    val resp = dut.io.tlb_req.resp.bits
    resp.miss.poke(false.B)
    resp.excp.head.pf.ld.poke(false.B)
    resp.excp.head.gpf.ld.poke(false.B)
    resp.excp.head.af.ld.poke(false.B)
    resp.pbmt.head.poke(0.U)
    dut.io.pmp_resp.ld.poke(false.B)
    dut.io.pmp_resp.mmio.poke(false.B)
  }

  private def insert(dut: PrefetchFilter, region: Int, bits: Int, l2: Int, decr: Boolean = false,
                     physical: Boolean = true, paddrRegion: Option[Int] = None): Unit = {
    val va = 0x100 + region
    val addr = paddrRegion.getOrElse(if (physical) baseRegion + region else va)
    if (physical) assert((addr & 3) == (va & 3), "translation must preserve the region's offset in its 4 KiB page")
    val in = dut.io.gen_req
    in.valid.poke(true.B)
    in.bits.region_vaddr.poke(va.U)
    in.bits.region_addr.poke(addr.U)
    in.bits.region_bits.poke(bits.U)
    in.bits.l2_mask.poke(l2.U)
    in.bits.paddr_valid.poke(physical.B)
    in.bits.decr_mode.poke(decr.B)
    in.bits.alias_bits.poke(0.U)
    dut.clock.step()
    in.valid.poke(false.B)
  }

  private def pfAddress(region: Int, line: Int): BigInt = BigInt(region) * 1024 + line * 64

  private def expectL2Addresses(dut: PrefetchFilter, expected: Set[BigInt]): Unit = {
    val remaining = scala.collection.mutable.Set.from(expected)
    for (_ <- 0 until expected.size) {
      dut.io.l3_pf_addr.valid.expect(false.B)
      dut.io.l2_pf_addr.valid.expect(true.B)
      val address = dut.io.l2_pf_addr.bits.peek().litValue
      assert(remaining.remove(address), s"unexpected or duplicate L2 address 0x${address.toString(16)}")
      dut.clock.step()
    }
    expectLines(dut, None, None)
    assert(remaining.isEmpty, s"missing L2 addresses $remaining")
  }

  private def expectLines(dut: PrefetchFilter, l2: Option[(Int, Int)], l3: Option[(Int, Int)]): Unit = {
    for ((port, line) <- Seq(dut.io.l2_pf_addr -> l2, dut.io.l3_pf_addr -> l3)) {
      port.valid.expect(line.nonEmpty.B)
      line.foreach { case (region, offset) =>
        port.bits.expect(((baseRegion.toLong + region) * 1024 + offset * 64).U)
      }
    }
  }

  "SMS filter" should "merge consecutive writes, drain both ports independently and promote each line once" in {
    simulate(new PrefetchFilter()(filterConfig)) { dut =>
      initFilter(dut)
      insert(dut, 1, mask(1, 2), mask(2), decr = true)
      insert(dut, 1, mask(4, 5, 7), mask(5))
      insert(dut, 1, mask(8), mask(8))
      dut.clock.step(3)
      expectLines(dut, None, None)
      dut.io.enable.poke(true.B)
      expectLines(dut, Some(1 -> 8), Some(1 -> 7))
      // S0 coincides with both fires. At S1, line 7 has fired, 4 is still pending,
      // and incoming L3 line 8 must not downgrade the L2 line that just fired.
      insert(dut, 1, mask(4, 6, 7, 8), mask(4, 7))
      expectLines(dut, Some(1 -> 5), Some(1 -> 1))
      dut.clock.step() // both fire on the S1 merge
      dut.io.l2_pf_addr.ready.poke(false.B)
      expectLines(dut, Some(1 -> 7), Some(1 -> 6))
      dut.clock.step()
      expectLines(dut, Some(1 -> 7), None)
      dut.io.l2_pf_addr.ready.poke(true.B)
      for (line <- Seq(7, 4, 2)) {
        expectLines(dut, Some(1 -> line), None)
        dut.clock.step()
      }
      insert(dut, 1, mask(1, 4, 6, 7, 8), mask(4, 7))
      dut.clock.step()
      expectLines(dut, None, None)

      // Both all-L2 producers can promote a sent PHT line. Only one L2 replay per line.
      for ((source, line) <- Seq(dut.HW_PREFETCH_AGT -> 1, dut.HW_PREFETCH_STRIDE -> 6)) {
        dut.io.gen_req.bits.debug_source_type.poke(source.U)
        insert(dut, 1, mask(line), mask(line))
        dut.clock.step()
        expectLines(dut, Some(1 -> line), None)
        insert(dut, 1, mask(line), mask(line))
        dut.clock.step()
        expectLines(dut, None, None)
      }

      dut.io.enable.poke(false.B)
      dut.io.gen_req.bits.debug_source_type.poke(dut.HW_PREFETCH_PHT_CUR.U)
      insert(dut, 2, mask(3, 13), mask(3, 13))
      insert(dut, 3, mask(10, 14), 0)
      dut.clock.step()
      dut.io.enable.poke(true.B)
      dut.io.allow_insert.poke(false.B) // smsDegree == 0 while both ports drain
      expectLines(dut, Some(2 -> 3), Some(3 -> 10))
      insert(dut, 4, mask(0, 1), mask(0))
      expectLines(dut, Some(2 -> 13), Some(3 -> 14))
      dut.clock.step()
      expectLines(dut, None, None)
    }
  }

  it should "keep colliding VA hashes separate on forwarded and resident matches" in {
    simulate(new PrefetchFilter()(filterConfig)) { dut =>
      initFilter(dut)
      // Region VAs 0x101 and 0x941 differ in two bits that cancel in the old XOR hash.
      // Their line 1 PAs are 0x80000440 and 0x80210440.
      val a = 1
      val b = 0x841
      insert(dut, a, mask(1), 0)
      insert(dut, b, mask(1), mask(1))
      dut.clock.step()
      dut.io.enable.poke(true.B)
      expectLines(dut, Some(b -> 1), Some(a -> 1))
      dut.clock.step()
      // A resident hit on A promotes A alone. B has already sent this line to L2.
      insert(dut, a, mask(1), mask(1))
      dut.clock.step()
      expectLines(dut, Some(a -> 1), None)
      dut.clock.step()
      expectLines(dut, None, None)
    }
  }

  it should "disown replaced TLB responses and forward fresh requests across a PMP rejection" in {
    simulate(new PrefetchFilter()(filterConfig)) { dut =>
      initFilter(dut)
      val tlb = dut.io.tlb_req
      insert(dut, 1, mask(1), mask(1), physical = false)
      insert(dut, 2, mask(2), mask(2))
      dut.clock.step()
      tlb.req.valid.expect(true.B)
      tlb.req.bits.vaddr.expect((0x101 * 1024).U)
      // PLRU picks entry 1's way. Its TLB response and entry 3's allocation coincide.
      insert(dut, 3, mask(3), mask(3), physical = false)
      tlb.resp.bits.paddr.head.poke("h80000400".U)
      tlb.resp.valid.poke(true.B)
      dut.clock.step()
      tlb.resp.valid.poke(false.B)
      dut.clock.step()
      tlb.req.valid.expect(true.B)
      tlb.req.bits.vaddr.expect((0x103 * 1024).U)
      dut.clock.step()
      tlb.resp.valid.poke(true.B)
      tlb.resp.bits.paddr.head.poke("h80000c00".U)
      insert(dut, 3, mask(4), 0, physical = false)
      tlb.resp.valid.poke(false.B)
      dut.io.pmp_resp.ld.poke(true.B)
      // S1 line 4 restarts translation. Consecutive S0 line 5 must join the new owner.
      insert(dut, 3, mask(5), mask(5), physical = false)
      dut.io.pmp_resp.ld.poke(false.B)
      dut.clock.step()
      tlb.req.valid.expect(true.B)
      tlb.req.bits.vaddr.expect((0x103 * 1024).U)
      dut.clock.step()
      tlb.resp.valid.poke(true.B)
      dut.clock.step()
      tlb.resp.valid.poke(false.B)
      dut.clock.step()
      dut.io.enable.poke(true.B)
      val l2 = (0 until 2).map { cycle =>
        dut.io.l2_pf_addr.valid.expect(true.B)
        val addr = dut.io.l2_pf_addr.bits.peek().litValue
        dut.io.l3_pf_addr.valid.expect((cycle == 0).B)
        if (cycle == 0) dut.io.l3_pf_addr.bits.expect("h80000d00".U)
        dut.clock.step()
        addr
      }
      assert(l2.toSet == Set(BigInt("80000880", 16), BigInt("80000d40", 16)))
      expectLines(dut, None, None)
      // After translation the same VA still hits and promotes line 4 at the translated PA.
      insert(dut, 3, mask(4), mask(4), physical = false)
      dut.clock.step()
      expectLines(dut, Some(3 -> 4), None)
      tlb.req.valid.expect(false.B)
    }
  }

  it should "replace a remapped VA owner while preserving other ways and resident physical ownership" in {
    simulate(new PrefetchFilter()(filterConfig)) { dut =>
      initFilter(dut)
      val oldPa = baseRegion + 0x11
      val newPa = baseRegion + 0x21
      val otherPa = baseRegion + 0x32

      insert(dut, 1, mask(1, 2), mask(1, 2), paddrRegion = Some(oldPa))
      dut.clock.step()
      dut.io.enable.poke(true.B)
      dut.io.l2_pf_addr.valid.expect(true.B)
      dut.io.l2_pf_addr.bits.expect(pfAddress(oldPa, 1).U)
      dut.clock.step() // Old line 1 is now filtered, while line 2 remains pending.
      dut.io.l2_pf_addr.ready.poke(false.B)

      // Fill the other way while A's old line 2 is held at the output.
      insert(dut, 2, mask(6), mask(6), paddrRegion = Some(otherPa))
      dut.clock.step()

      // The first S1 remaps A. The next S0 forwards that allocation into its original way,
      // and its S1 update must merge only with the new PA owner.
      insert(dut, 1, mask(1, 4), mask(1, 4), paddrRegion = Some(newPa))
      insert(dut, 1, mask(5), mask(5), paddrRegion = Some(newPa))
      insert(dut, 1, mask(7), mask(7), physical = false)
      dut.clock.step()
      dut.io.tlb_req.req.valid.expect(false.B)

      dut.io.l2_pf_addr.ready.poke(true.B)
      expectL2Addresses(dut, Set(
        pfAddress(newPa, 1),
        pfAddress(newPa, 4),
        pfAddress(newPa, 5),
        pfAddress(newPa, 7),
        pfAddress(otherPa, 6)
      ))
    }
  }

  for (mergeFirst <- Seq(false, true)) {
    val firstWrite = if (mergeFirst) "merge" else "allocation"
    it should s"remap a forwarded PA after an S1 $firstWrite and discard its pending L3 lines" in {
      simulate(new PrefetchFilter()(filterConfig)) { dut =>
        initFilter(dut)
        val oldPa = baseRegion + 0x11
        val newPa = baseRegion + 0x21
        insert(dut, 2, mask(6), mask(6))
        if (mergeFirst) insert(dut, 1, mask(3), 0, paddrRegion = Some(oldPa))
        dut.clock.step()

        // S0 sees the same VA at P1 while S1 allocates or merges P0's L3 lines.
        insert(dut, 1, mask(1, 2), 0, paddrRegion = Some(oldPa))
        insert(dut, 1, mask(1), mask(1), paddrRegion = Some(newPa))

        // Check L3 from the remap edge onward. Hold L2 until both P1 requests have landed.
        dut.io.l2_pf_addr.ready.poke(false.B)
        dut.io.enable.poke(true.B)
        dut.io.l3_pf_addr.valid.expect(false.B)
        insert(dut, 1, mask(5), mask(5), paddrRegion = Some(newPa))
        dut.io.l3_pf_addr.valid.expect(false.B)
        dut.clock.step()

        dut.io.l2_pf_addr.ready.poke(true.B)
        expectL2Addresses(dut, Set(pfAddress(newPa, 1), pfAddress(newPa, 5), pfAddress(baseRegion + 2, 6)))
      }
    }
  }

  it should "replace an untranslated owner when its TLB request fires as a known PA enters S0" in {
    simulate(new PrefetchFilter()(filterConfig)) { dut =>
      initFilter(dut)
      val tlb = dut.io.tlb_req
      val oldPa = baseRegion + 0x41
      val newPa = baseRegion + 0x51
      insert(dut, 1, mask(1, 2), mask(1), physical = false)
      dut.clock.step(2) // Allocate the untranslated owner, then select its TLB request.
      tlb.req.valid.expect(true.B)
      tlb.req.bits.vaddr.expect((0x101 * 1024).U)
      insert(dut, 1, mask(4), mask(4), paddrRegion = Some(newPa))

      // The old response arrives during S1 replacement. S0 forwards line 5 to the new owner.
      tlb.resp.valid.poke(true.B)
      tlb.resp.bits.paddr.head.poke(pfAddress(oldPa, 0).U)
      insert(dut, 1, mask(5), mask(5), physical = false)
      tlb.resp.valid.poke(false.B)
      dut.clock.step()

      dut.io.enable.poke(true.B)
      expectL2Addresses(dut, Set(pfAddress(newPa, 4), pfAddress(newPa, 5)))
    }
  }

  for ((description, samePa) <- Seq(
    "discard a concurrent old TLB refill when a known PA remaps its VA" -> false,
    "merge pending lines when a concurrent TLB refill confirms the incoming PA" -> true
  )) {
    it should description in {
      simulate(new PrefetchFilter()(filterConfig)) { dut =>
        initFilter(dut)
        val tlb = dut.io.tlb_req
        val oldPa = baseRegion + 0x41
        val newPa = if (samePa) oldPa else baseRegion + 0x51
        insert(dut, 1, mask(1, 2), mask(1, 2), physical = false)
        dut.clock.step(2) // Allocate the untranslated owner, then select its TLB request.
        tlb.req.valid.expect(true.B)
        tlb.req.bits.vaddr.expect((0x101 * 1024).U)
        dut.clock.step() // The TLB request fires.

        // The S0 insert coincides with the response, so S1 sees the PA from S3.
        tlb.resp.bits.paddr.head.poke(pfAddress(oldPa, 0).U)
        tlb.resp.valid.poke(true.B)
        insert(dut, 1, mask(4), mask(4), paddrRegion = Some(newPa))
        tlb.resp.valid.poke(false.B)
        dut.clock.step()
        tlb.req.valid.expect(false.B)

        dut.io.enable.poke(true.B)
        val lines = if (samePa) Set(1, 2, 4) else Set(4)
        expectL2Addresses(dut, lines.map(line => pfAddress(newPa, line)))
      }
    }
  }
}
