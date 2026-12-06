// Copyright (c) 2024-2025 Beijing Institute of Open Source Chip (BOSC)
// Copyright (c) 2020-2025 Institute of Computing Technology, Chinese Academy of Sciences
// Copyright (c) 2020-2021 Peng Cheng Laboratory
//
// XiangShan is licensed under Mulan PSL v2.
// You can use this software according to the terms and conditions of the Mulan PSL v2.
// You may obtain a copy of Mulan PSL v2 at:
//          https://license.coscl.org.cn/MulanPSL2
//
// THIS SOFTWARE IS PROVIDED ON AN "AS IS" BASIS, WITHOUT WARRANTIES OF ANY KIND,
// EITHER EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO NON-INFRINGEMENT,
// MERCHANTABILITY OR FIT FOR A PARTICULAR PURPOSE.
//
// See the Mulan PSL v2 for more details.

package xiangshan.frontend.bpu

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility.ReplacementPolicy
import utility.XSError
import utility.XSPerfAccumulate
import utility.XSPerfHistogram
import xiangshan.XSModule

/**
 * A write buffer that supports multiple write ports and read ports, including the following features:
 * 1. Handling SRAM Read-Write Conflicts
 * 2. The temporary write data can be updated
 * 3. Written SRAM entries undergo write comparison - only differing data triggers re-write
 * 4. Entries with saturation counters support counter updates
 * 5. Single-write-multiple-read (SWMR) port configuration
 * Write requests are non-backpressured. A miss on a full row overwrites a dirty victim.
 * @param gen The type of the write request bundle
 * @param numEntries The number of entries in the write buffer
 * @param numPorts The number of write ports
 * @param numWays The number of ways for each entry, used when hasWayMask is true
 * @param hasCnt Whether the write request bundle has a counter field, used to update the entry's useful counter
 * @param hasWayMask Whether the write request bundle has wayMask and wayData fields,
 * used to update the entry's wayMask and wayData when hit the same entry
 * @param hasFlush Whether the write buffer has a flush signal, used to reset the write buffer
 * @param hasInvalidate Whether external SRAM writes can invalidate clean shadows by set index
 * @param nameSuffix Suffix of name, used for clearer logging
*/
class WriteBuffer[T <: WriteReqBundle](
    gen:                 T,
    numEntries:          Int = 1,
    numPorts:            Int = 1,
    numWays:             Int = 1,
    hasCnt:              Boolean = false,
    hasWayMask:          Boolean = false,
    hasFlush:            Boolean = false,
    hasInvalidate:       Boolean = false,
    nameSuffix:          String = "",
    numLookupPorts:      Int = 0,
    enableDiscardTrace:  Boolean = false,
    reuseDrainedEntry:   Boolean = false,
    forwardDrainedEntry: Boolean = false
)(implicit p: Parameters) extends XSModule {
  require(numEntries >= 0)
  require(numPorts >= 1)
  require(numPorts <= numEntries)
  require(numLookupPorts >= 0)
  require(!enableDiscardTrace || numPorts == 1, "Discard diagnostics currently support a single write port")
  require(!reuseDrainedEntry || numPorts == 1, "Drain-slot reuse currently supports a single write port")
  require(!forwardDrainedEntry || numLookupPorts > 0, "Drained-entry forwarding requires a lookup port")
  class WriteBufferIO extends Bundle {
    val write: Vec[ValidIO[T]]     = Vec(numPorts, Flipped(Valid(gen)))
    val read:  Vec[DecoupledIO[T]] = Vec(numPorts, DecoupledIO(gen))
    val full:  Vec[Bool]           = Output(Vec(numPorts, Bool()))
    // A full miss overwrites a pending dirty entry.
    val overwrite:  Vec[Bool]             = Output(Vec(numPorts, Bool()))
    val takenMask:  Option[Vec[Bool]]     = Option.when(hasCnt)(Vec(numPorts, Input(Bool())))
    val flush:      Option[Bool]          = Option.when(hasFlush)(Input(Bool()))
    val invalidate: Option[ValidIO[UInt]] = Option.when(hasInvalidate)(Flipped(Valid(UInt(gen.setIdx.getWidth.W))))
    // Optional read forwarding from the latest shadow entries, including writes
    // accepted in this cycle. Consumers merge only the returned wayMask lanes.
    val lookup:     Vec[ValidIO[T]] = Vec(numLookupPorts, Flipped(Valid(gen)))
    val lookupResp: Vec[ValidIO[T]] = Vec(numLookupPorts, Valid(gen))
    // A replacement really loses pending data only if its dirty victim is not
    // also drained in this cycle. The legacy overwrite flag counts full misses.
    val discarded: Option[Vec[ValidIO[T]]] = Option.when(enableDiscardTrace)(Vec(numPorts, Valid(gen)))
  }
  val io: WriteBufferIO = IO(new WriteBufferIO)
  io.discarded.foreach(_.foreach { event =>
    event.valid := false.B
    event.bits := 0.U.asTypeOf(gen.cloneType)
  })

  private val namePrefix = s"WriteBuffer_${nameSuffix}"

  // clean write buffer when flush is true
  private val flush = io.flush.getOrElse(false.B)

  private def mergeSameWay(entry: T, writeGen: T): T = {
    val merged = WireInit(entry)
    require(
      hasWayMask && entry.wayMask.isDefined && writeGen.wayMask.isDefined && entry.wayData.isDefined && writeGen.wayData.isDefined,
      "hasWayMask is true, entry and writeGen should have wayMask and wayData"
    )
    for (i <- 0 until numWays) {
      merged.wayMask.foreach(_(i) := entry.wayMask.get(i) || writeGen.wayMask.get(i))
      merged.wayData.foreach(_(i) := Mux(writeGen.wayMask.get(i), writeGen.wayData.get(i), entry.wayData.get(i)))
    }
    merged
  }

  private val dirty   = RegInit(VecInit(Seq.fill(numPorts)(VecInit(Seq.fill(numEntries)(false.B)))))
  private val entries = RegInit(VecInit(Seq.fill(numPorts)(VecInit(Seq.fill(numEntries)(0.U.asTypeOf(gen.cloneType))))))
  private val shadowValid     = RegInit(VecInit(Seq.fill(numPorts)(VecInit(Seq.fill(numEntries)(false.B)))))
  private val nextDirty       = WireInit(dirty)
  private val nextEntries     = WireInit(entries)
  private val nextShadowValid = WireInit(shadowValid)

  private val writePortValid = VecInit(Seq.fill(numPorts)(false.B))
  private val writePortBits  = VecInit(Seq.fill(numPorts)(0.U.asTypeOf(gen.cloneType)))
  // Record the hitTouch situation for each row of all write requests
  private val hitTouchVec =
    WireInit(VecInit.fill(numPorts)(VecInit.fill(numPorts)(0.U.asTypeOf(Valid(UInt(log2Ceil(numEntries).W))))))
  private val writeTouchVec = WireInit(VecInit.fill(numPorts)(0.U.asTypeOf(Valid(UInt(log2Ceil(numEntries).W)))))

  private val replacerWay  = Wire(Vec(numPorts, UInt(log2Ceil(numEntries).W)))
  private val readValidVec = WireInit(VecInit.fill(numPorts)(VecInit.fill(numEntries)(false.B)))
  private val readReadyVec = WireInit(VecInit(Seq.fill(numPorts)(false.B)))
  private val emptyVec     = WireInit(VecInit(Seq.fill(numPorts)(false.B)))
  private val fullVec      = WireInit(VecInit(Seq.fill(numPorts)(false.B)))
  // Replace is to prioritize replacing the entry of the same port as setIdx
  private val victimSameSetIdx = WireInit(VecInit.fill(numPorts)(0.U.asTypeOf(Valid(UInt(log2Ceil(numEntries).W)))))

  writePortValid := io.write.map(_.valid)
  writePortBits  := io.write.map(_.bits)

  // Apply drain first. Write requests below override it when they update the same slot,
  // and flush overrides both at the end of the next-state calculation.
  for (rowIdx <- 0 until numPorts) {
    val drainIdx = PriorityEncoder(dirty(rowIdx))
    when(io.read(rowIdx).fire) {
      nextDirty(rowIdx)(drainIdx) := false.B
    }
  }

  // External SRAM writes make matching clean shadows stale. Apply invalidation
  // before incoming writes so a new request to a different set can reuse the slot.
  // The caller must serialize external writes with pending/incoming writes to the same set.
  io.invalidate.foreach { invalidate =>
    when(invalidate.valid) {
      assert(
        !io.write.map(write => write.valid && write.bits.setIdx === invalidate.bits).reduce(_ || _),
        "WriteBuffer shadow invalidation conflicts with an incoming write"
      )
      for (rowIdx <- 0 until numPorts; entryIdx <- 0 until numEntries) {
        val hit = shadowValid(rowIdx)(entryIdx) && entries(rowIdx)(entryIdx).setIdx === invalidate.bits
        assert(!(hit && dirty(rowIdx)(entryIdx)), "WriteBuffer shadow invalidation conflicts with a pending write")
        when(hit && !dirty(rowIdx)(entryIdx)) {
          nextShadowValid(rowIdx)(entryIdx) := false.B
        }
      }
    }
  }

  writePortValid.zipWithIndex.foreach { case (writeValid, portIdx) =>
    val setIdxHitVec = entries(portIdx).zip(shadowValid(portIdx)).map { case (entry, valid) =>
      writeValid && valid && writePortBits(portIdx).setIdx === entry.setIdx
    }
    XSError(
      writeValid && PopCount(setIdxHitVec) > 1.U,
      f"WriteBuffer_$nameSuffix port${portIdx}_hitMask should be no more than 1"
    )
    victimSameSetIdx(portIdx).valid := setIdxHitVec.reduce(_ || _)
    victimSameSetIdx(portIdx).bits  := OHToUInt(VecInit(setIdxHitVec))
  }

  // not allowed to write entries with same setIdx and tag
  for {
    i <- 0 until numPorts
    j <- i + 1 until numPorts
  } {
    val writeSameEntry =
      writePortValid(i) && writePortValid(j) && writePortBits(i).setIdx === writePortBits(j).setIdx &&
        writePortBits(i).tag.getOrElse(0.U) === writePortBits(j).tag.getOrElse(0.U)
    XSError(
      writeSameEntry,
      f"WriteBuffer cannot write same data simultaneously, WriteBuffer_$nameSuffix port$i and $j violated"
    )
  }

  /**
     * Write request processing cases:
     * 1. Write req miss
     *  1.1 Write data into WriteBuffer
     * 2. Write req hit
     *  2.1 Hit occurs on a useful entry update the entry
     *  2.2 Hit occurs on a useless entry with data mismatch, triggers re-write
     *  2.3 Hit and hasCnt, update the entry's counter
    */
  writePortValid.zipWithIndex.foreach { case (writeValid, portIdx) =>
    // maintain hitMask for each write port
    val hitMask = VecInit.fill(numPorts)(VecInit.fill(numEntries)(false.B))
    for (p <- 0 until numPorts; e <- 0 until numEntries) {
      hitMask(p)(e) := writeValid && shadowValid(p)(e) &&
        writePortBits(portIdx).setIdx === entries(p)(e).setIdx &&
        writePortBits(portIdx).tag.getOrElse(0.U) === entries(p)(e).tag.getOrElse(0.U)
    }
    // each write port can only hit at most one entry
    XSError(
      writeValid && PopCount(hitMask.flatten) > 1.U,
      f"WriteBuffer_$nameSuffix port${portIdx}_hitMask should be no more than 1"
    )

    val hitMaskUInt  = VecInit(hitMask.flatten).asUInt
    val dirtyUInt    = VecInit(dirty.flatten).asUInt
    val hit          = hitMaskUInt.orR                        // whether this write port hits any entry
    val hitRowsVec   = VecInit(hitMask.map(_.reduce(_ || _))) // Mark hit status of each row
    val hitRowIdxVec = VecInit(hitMask.map(OHToUInt(_)))      // if hit record which entry hit each line

    for (row <- 0 until numPorts) {
      hitTouchVec(row)(portIdx).valid := hitRowsVec(row)
      hitTouchVec(row)(portIdx).bits  := hitRowIdxVec(row)
    }

    val rowIdx        = OHToUInt(hitRowsVec) // hitRow's idx
    val hitIdx        = hitRowIdxVec(rowIdx) // hit entry's idx
    val hitNotWritten = (hitMaskUInt & dirtyUInt).orR
    val hitWritten    = (hitMaskUInt & ~dirtyUInt).orR

    when(writeValid) {
      // if the entry is not written, it is useful
      val notUsefulVec = dirty(portIdx).map(!_)
      val notUseful    = notUsefulVec.reduce(_ || _)
      val notUsefulIdx = PriorityEncoder(notUsefulVec)
      // On a full miss, this cycle's drain makes its slot available before
      // allocation. Reusing it avoids discarding another still-dirty victim.
      val fullVictim = if (reuseDrainedEntry) {
        Mux(io.read(portIdx).fire, PriorityEncoder(dirty(portIdx)), replacerWay(portIdx))
      } else {
        replacerWay(portIdx)
      }
      val victim = Mux(
        victimSameSetIdx(portIdx).valid,
        victimSameSetIdx(portIdx).bits,
        Mux(notUseful, notUsefulIdx, fullVictim)
      )
      // if this write port !hit need to write a new entry
      when(!hit) {
        io.discarded.foreach { events =>
          val victimDrained = io.read(portIdx).fire && PriorityEncoder(dirty(portIdx)) === victim
          events(portIdx).valid := dirty(portIdx)(victim) && !victimDrained
          events(portIdx).bits := entries(portIdx)(victim)
        }
        nextEntries(portIdx)(victim)     := io.write(portIdx).bits
        nextShadowValid(portIdx)(victim) := true.B
        nextDirty(portIdx)(victim)       := true.B
        writeTouchVec(portIdx).valid     := true.B
        writeTouchVec(portIdx).bits      := victim
      }

      // if hit need to update the entry
      when(hit) {
        val mergedEntry =
          if (hasWayMask) mergeSameWay(entries(rowIdx)(hitIdx), io.write(portIdx).bits) else io.write(portIdx).bits
        when(hitNotWritten) {
          nextEntries(rowIdx)(hitIdx)     := mergedEntry
          nextShadowValid(rowIdx)(hitIdx) := true.B
          nextDirty(rowIdx)(hitIdx)       := true.B
        }.elsewhen(hitWritten) {
          val entryCompareBits  = entries(rowIdx)(hitIdx).compareBits
          val mergedCompareBits = mergedEntry.compareBits
          val entryChange = if (entryCompareBits.isDefined) {
            entryCompareBits.get =/= mergedCompareBits.get
          } else { entries(rowIdx)(hitIdx).asUInt =/= mergedEntry.asUInt }
          when(entryChange) {
            nextDirty(rowIdx)(hitIdx)       := true.B
            nextEntries(rowIdx)(hitIdx)     := mergedEntry
            nextShadowValid(rowIdx)(hitIdx) := true.B
          }
        }
      }

      // If the write request has counter need update counter
      val temporarily = WireInit(io.write(portIdx).bits)
      if (hasCnt) {
        val takenMask = io.takenMask.getOrElse(VecInit.fill(numPorts)(false.B))
        when(hit) {
          // If a write request hits an entry, update its counter using 'taken'
          // and write other entry information
          val writePortTaken = takenMask(portIdx)
          val updateCnt      = entries(rowIdx)(hitIdx).cnt.get.getUpdate(writePortTaken)
          temporarily.cnt.get             := updateCnt.asTypeOf(temporarily.cnt.get)
          nextEntries(rowIdx)(hitIdx)     := temporarily
          nextShadowValid(rowIdx)(hitIdx) := true.B
          // Counter updates make the shadow entry differ from SRAM again.
          nextDirty(rowIdx)(hitIdx) := true.B
        }
      }
    }
    XSPerfAccumulate(f"${namePrefix}_port${portIdx}_hit_not_written", writeValid && hitNotWritten)
    XSPerfAccumulate(f"${namePrefix}_port${portIdx}_hit_written", writeValid && hitWritten)
    XSPerfAccumulate(f"${namePrefix}_port${portIdx}_hit", writeValid && hit)
    XSPerfAccumulate(f"${namePrefix}_port${portIdx}_not_hit", writeValid && !hit)
    io.overwrite(portIdx) := writeValid && fullVec(portIdx) && !hit

  }

  //  read buffer entry
  for (nRows <- 0 until numPorts) {
    val replacer = ReplacementPolicy.fromString("plru", numEntries)
    readReadyVec(nRows) := io.read(nRows).ready
    readValidVec(nRows) := dirty(nRows)
    emptyVec(nRows)     := !readValidVec(nRows).reduce(_ || _)
    fullVec(nRows)      := readValidVec(nRows).reduce(_ && _)
    io.full(nRows)      := fullVec(nRows)
    val readIdx = PriorityEncoder(readValidVec(nRows))

    io.read(nRows).valid := !emptyVec(nRows)
    io.read(nRows).bits  := entries(nRows)(readIdx)

    val touchWays = if (numPorts == 1) {
      val touch = WireInit(writeTouchVec(nRows))
      when(hitTouchVec(nRows).head.valid) {
        touch := hitTouchVec(nRows).head
      }
      Seq(touch)
    } else {
      Seq(writeTouchVec(nRows)) ++ hitTouchVec(nRows).toSeq
    }
    replacerWay(nRows) := replacer.way
    replacer.access(touchWays)
    when(flush) {
      // Discard all pending SRAM writes while retaining the shadow entries.
      for (i <- 0 until numEntries) {
        nextDirty(nRows)(i) := false.B
      }
    }
    XSPerfAccumulate(f"${namePrefix}_port${nRows}_is_full", writePortValid(nRows) && fullVec(nRows))
    XSPerfHistogram(
      f"${namePrefix}_port${nRows}_useful",
      PopCount(readValidVec(nRows)),
      readReadyVec(nRows),
      0,
      numEntries
    )
  }

  dirty       := nextDirty
  entries     := nextEntries
  shadowValid := nextShadowValid

  io.lookup.zip(io.lookupResp).foreach { case (request, response) =>
    val candidates = nextEntries.flatten.zip(nextShadowValid.flatten)
    val hit = candidates.map { case (entry, valid) =>
      request.valid && valid && entry.setIdx === request.bits.setIdx &&
        entry.tag.getOrElse(0.U) === request.bits.tag.getOrElse(0.U)
    }
    XSError(request.valid && PopCount(hit) > 1.U, s"WriteBuffer_$nameSuffix lookup matches multiple entries")
    val nextHit = hit.reduce(_ || _)
    val nextData = Mux1H(hit, candidates.map(_._1))
    if (forwardDrainedEntry) {
      // A response may belong to the previous cycle's SRAM read. If this cycle
      // drains and replaces its shadow entry, SRAM still returns the old value.
      // Forward the drained payload, while giving a newer accepted write priority.
      val drained = io.read.map { port =>
        request.valid && port.fire && port.bits.setIdx === request.bits.setIdx &&
          port.bits.tag.getOrElse(0.U) === request.bits.tag.getOrElse(0.U)
      }
      XSError(request.valid && PopCount(drained) > 1.U, s"WriteBuffer_$nameSuffix lookup matches multiple drains")
      response.valid := nextHit || drained.reduce(_ || _)
      response.bits := Mux(nextHit, nextData, Mux1H(drained, io.read.map(_.bits)))
    } else {
      response.valid := nextHit
      response.bits := nextData
    }
  }
}
