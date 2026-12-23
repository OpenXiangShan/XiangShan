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

import org.chipsalliance.cde.config.Parameters
import chisel3._
import chisel3.util._
import utility.XSPerfAccumulate
import utility.mbist.MbistPipeline
import utility.sram.SplittedSRAMTemplate

class TagReadReq(implicit p: Parameters) extends DCacheBundle {
  val idx = UInt(idxBits.W)
  val way_en = UInt(nWays.W)
}

class TagWriteReq(implicit p: Parameters) extends TagReadReq {
  val vaddr = UInt(vtagBits.W)
  val tag = UInt(tagBits.W)
  val ecc = UInt(tagECCBits.W)

  def asECCTag() = {
    if (EnableTagEcc) {
      Cat(ecc, tag)
    } else {
      tag
    }
  }
}

class TagEccWriteReq(implicit p: Parameters) extends TagReadReq {
  val ecc = UInt(tagECCBits.W)
}

case object HasTagEccParam

abstract class AbstractTagArray(implicit p: Parameters) extends DCacheModule {
  val TagEccParam = if(EnableTagEcc) Some(HasTagEccParam) else None
}

class TagSRAMBank(index: Int)(implicit p: Parameters) extends AbstractTagArray {
  val io = IO(new Bundle() {
    val read = Flipped(DecoupledIO(new TagReadReq {
      override val way_en = UInt(DCacheWayDiv.W)
    }))
    val resp = Output(Vec(DCacheWayDiv, UInt(encTagBits.W)))
    val write = Flipped(DecoupledIO(new TagWriteReq {
      override val way_en = UInt(DCacheWayDiv.W)
    }))
    val resetDone = Output(Bool())
  })
  // Use the same low set bit as the data array and reset both groups in parallel.
  val tag_array = Module(new SplittedSRAMTemplate(UInt(encTagBits.W), set = nSets, way = DCacheWayDiv,
    setSplit = DCacheSetDiv, shouldReset = true, holdRead = false, singlePort = true, withClockGate = true,
    hasMbist = hasMbist, hasSramCtl = hasSramCtl, suffix = Some("dcsh_tag")))

  io.resetDone := tag_array.io.resetDone
  io.write.ready := tag_array.io.w.req.ready
  tag_array.io.w.req.valid := io.write.valid
  tag_array.io.w.req.bits.apply(
    setIdx = io.write.bits.idx,
    data = io.write.bits.asECCTag(),
    waymask = io.write.bits.way_en
  )

  // The template captures the response group on valid, so pass only accepted reads.
  io.read.ready := tag_array.io.r.req.ready
  tag_array.io.r.req.valid := io.read.fire
  tag_array.io.r.req.bits.apply(setIdx = io.read.bits.idx)
  io.resp := tag_array.io.r.resp.data

  XSPerfAccumulate("part_tag_read_counter_" + index, tag_array.io.r.req.valid)
}

class TagArray(implicit p: Parameters) extends AbstractTagArray {
  val io = IO(new Bundle() {
    val read = Flipped(DecoupledIO(new TagReadReq))
    val resp = Output(Vec(nWays, UInt(encTagBits.W)))
    val write = Flipped(DecoupledIO(new TagWriteReq))
    val resetDone = Output(Bool())
  })

  val tag_arrays = List.tabulate(nWays / DCacheWayDiv)(i => Module(new TagSRAMBank(i)))
  tag_arrays.zipWithIndex.foreach { case (tag_array, i) =>
    tag_array.io.read <> io.read
    tag_array.io.read.bits.way_en := io.read.bits.way_en((i + 1) * DCacheWayDiv - 1, i * DCacheWayDiv)
    tag_array.io.write <> io.write
    tag_array.io.write.bits.way_en := io.write.bits.way_en((i + 1) * DCacheWayDiv - 1, i * DCacheWayDiv)
  }
  io.resp.zip(tag_arrays.map(_.io.resp).flatten).foreach {
    case (resp, bank_resp) =>
      resp := bank_resp
  }
  io.resetDone := tag_arrays.map(_.io.resetDone).reduce(_ && _)
}

class DuplicatedTagArray(readPorts: Int)(implicit p: Parameters) extends AbstractTagArray {
  val io = IO(new Bundle() {
    val read = Vec(readPorts, Flipped(DecoupledIO(new TagReadReq)))
    val resp = Output(Vec(readPorts, Vec(nWays, UInt(encTagBits.W))))
    val write = Flipped(DecoupledIO(new TagWriteReq))
    val resetDone = Output(Bool())
  })

  val array = Seq.fill(readPorts) { Module(new TagArray) }
  val mbistPl = MbistPipeline.PlaceMbistPipeline(1, s"MbistPipeDcacheTag", hasMbist)
  io.resetDone := array.map(_.io.resetDone).reduce(_ && _)
  // Broadcast each write only after every replica has finished clearing its groups.
  io.write.ready := io.resetDone

  def getECCFromEncTag(encTag: UInt) = {
    if (EnableTagEcc) {
      require(encTag.getWidth == encTagBits, s"encTag=$encTag != encTagBits=$encTagBits!")
      encTag(encTagBits - 1, tagBits)
    } else {
      0.U
    }
  }

  val tag_read_oh = WireInit(VecInit(Seq.fill(readPorts)(0.U(XLEN.W))))
  for (i <- 0 until readPorts) {
    // normal read / write
    array(i).io.write.valid := io.write.fire
    array(i).io.write.bits.idx := io.write.bits.idx
    array(i).io.write.bits.way_en := io.write.bits.way_en
    array(i).io.write.bits.vaddr := io.write.bits.vaddr
    array(i).io.write.bits.tag := io.write.bits.tag
    array(i).io.write.bits.ecc := getECCFromEncTag(cacheParams.tagCode.encode(io.write.bits.tag))

    array(i).io.read <> io.read(i)
    io.read(i).ready := array(i).io.read.ready
    io.resp(i) := array(i).io.resp
    tag_read_oh(i) := PopCount(array(i).io.read.fire)
  }

  XSPerfAccumulate("tag_read_counter", tag_read_oh.reduce(_ + _))
}
