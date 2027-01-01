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
import freechips.rocketchip.tilelink.ClientMetadata
import org.chipsalliance.cde.config.Parameters

class Meta(implicit p: Parameters) extends DCacheBundle {
  val coh = new ClientMetadata
}

object Meta {
  def apply(meta: UInt)(implicit p: Parameters) = {
    val m = Wire(new Meta)
    m.coh := meta.asTypeOf(new ClientMetadata)
    m
  }
}

class TLError(implicit p: Parameters) extends DCacheBundle {
  val tl_denied = Bool()
  val tl_corrupt = Bool()
}

class MetaReadReq(implicit p: Parameters) extends DCacheBundle {
  val idx = UInt(idxBits.W)
  val way_en = UInt(nWays.W)
}

class CohMetaWriteReq(implicit p: Parameters) extends MetaReadReq {
  val meta = new Meta
}

class FlagMetaWriteReq(implicit p: Parameters) extends MetaReadReq {
  val flag = Bool()
}

class ErrorMetaWriteReq(implicit p: Parameters) extends MetaReadReq {
  val error = new TLError()
}

class L1CohMetaArray(readPorts: Int, writePorts: Int, bypassRead: Boolean = true)(implicit p: Parameters) extends DCacheModule {
  val io = IO(new Bundle() {
    val read = Vec(readPorts, Flipped(DecoupledIO(new MetaReadReq)))
    val resp = Output(Vec(readPorts, Vec(nWays, new Meta)))
    val write = Vec(writePorts, Flipped(DecoupledIO(new CohMetaWriteReq)))
  })

  val meta_array = RegInit(
    VecInit(Seq.fill(nSets)(
      VecInit(Seq.fill(nWays)(0.U.asTypeOf(new Meta)))
    ))
  )

  val s0_way_wen = Wire(Vec(nWays, Vec(writePorts, Bool())))
  val s0_way_waddr = Wire(Vec(nWays, Vec(writePorts, UInt(idxBits.W))))
  val s0_way_wdata = Wire(Vec(nWays, Vec(writePorts, new Meta)))
  val s1_way_wen = Wire(Vec(nWays, Vec(writePorts, Bool())))
  val s1_way_waddr = Wire(Vec(nWays, Vec(writePorts, UInt(idxBits.W))))
  val s1_way_wdata = Wire(Vec(nWays, Vec(writePorts, new Meta)))

  (io.read.zip(io.resp)).zipWithIndex.foreach {
    case ((read, resp), i) =>
      read.ready := true.B
      // LoadPipe consumes the response unconditionally in S1. Register
      // the set index and read the updated array alongside tag comparison.
      // The most recent write is already held in the S1 write registers.
      if (bypassRead && i < LoadPipelineWidth && writePorts == 1 && idxBits <= resp.getWidth) {
        val index = RegEnable(read.bits.idx, read.valid)
        for (way <- 0 until nWays) {
          val bypass = s1_way_wen(way)(0) && s1_way_waddr(way)(0) === index
          resp(way) := Mux(bypass, s1_way_wdata(way)(0), meta_array(index)(way))
        }
      } else (0 until nWays).foreach { way =>
        val read_way_bypass = WireInit(false.B)
        val bypass_data = Wire(new Meta)
        bypass_data := DontCare
        (0 until writePorts).map { wport =>
          when(s1_way_wen(way)(wport) && s1_way_waddr(way)(wport) === read.bits.idx) {
            read_way_bypass := true.B
            bypass_data := s1_way_wdata(way)(wport)
          }
          when(s0_way_wen(way)(wport) && s0_way_waddr(way)(wport) === read.bits.idx) {
            read_way_bypass := true.B
            bypass_data := s0_way_wdata(way)(wport)
          }
        }
        if (bypassRead) {
          resp(way) := Mux(
            RegEnable(read_way_bypass, read.valid),
            RegEnable(bypass_data, read_way_bypass),
            RegEnable(meta_array(read.bits.idx)(way), read.valid)
          )
        } else {
          resp(way) := meta_array(RegEnable(read.bits.idx, read.valid))(way)
        }
      }
  }

  io.write.zipWithIndex.foreach {
    case (write, wport) =>
      write.ready := true.B
      write.bits.way_en.asBools.zipWithIndex.foreach {
        case (wen, way) =>
          s0_way_wen(way)(wport) := write.valid && wen
          s0_way_waddr(way)(wport) := write.bits.idx
          s0_way_wdata(way)(wport) := write.bits.meta
          s1_way_wen(way)(wport) := RegNext(s0_way_wen(way)(wport))
          s1_way_waddr(way)(wport) := RegEnable(s0_way_waddr(way)(wport), s0_way_wen(way)(wport))
          s1_way_wdata(way)(wport) := RegEnable(s0_way_wdata(way)(wport), s0_way_wen(way)(wport))
          when (s1_way_wen(way)(wport)) {
            meta_array(s1_way_waddr(way)(wport))(way) := s1_way_wdata(way)(wport)
          }
      }
  }
}

class L1FlagMetaArray(readPorts: Int, writePorts: Int, enableBypass: Boolean = false)(implicit p: Parameters) extends DCacheModule {
  val io = IO(new Bundle() {
    val read = Vec(readPorts, Flipped(DecoupledIO(new MetaReadReq)))
    val resp = Output(Vec(readPorts, Vec(nWays, Bool())))
    val write = Vec(writePorts, Flipped(DecoupledIO(new FlagMetaWriteReq)))
    // customized cache op port
    // val cacheOp = Flipped(new L1CacheInnerOpIO)
  })

  val meta_array = RegInit(
    VecInit(Seq.fill(nSets)(
      VecInit(Seq.fill(nWays)(0.U.asTypeOf(false.B)))
    ))
  )

  val s0_way_wen = Wire(Vec(nWays, Vec(writePorts, Bool())))
  val s0_way_waddr = Wire(Vec(nWays, Vec(writePorts, UInt(idxBits.W))))
  val s0_way_wdata = Wire(Vec(nWays, Vec(writePorts, Bool())))
  val s1_way_wen = Wire(Vec(nWays, Vec(writePorts, Bool())))
  val s1_way_waddr = Wire(Vec(nWays, Vec(writePorts, UInt(idxBits.W))))
  val s1_way_wdata = Wire(Vec(nWays, Vec(writePorts, Bool())))

  (io.read.zip(io.resp)).zipWithIndex.foreach {
    case ((read, resp), i) =>
      read.ready := true.B
      (0 until nWays).map(way => {
        val read_way_bypass = WireInit(false.B)
        val bypass_data = Wire(Bool())
        bypass_data := DontCare
        (0 until writePorts).map { wport =>
          when(s1_way_wen(way)(wport) && s1_way_waddr(way)(wport) === read.bits.idx) {
            read_way_bypass := true.B
            bypass_data := s1_way_wdata(way)(wport)
          }
          when(s0_way_wen(way)(wport) && s0_way_waddr(way)(wport) === read.bits.idx) {
            read_way_bypass := true.B
            bypass_data := s0_way_wdata(way)(wport)
          }
        }

        if (enableBypass) {
          resp(way) := Mux(
            RegEnable(read_way_bypass, read.valid),
            RegEnable(bypass_data, read_way_bypass),
            meta_array(RegEnable(read.bits.idx, read.valid))(way)
          )
        } else {
          resp(way) := meta_array(RegEnable(read.bits.idx, read.valid))(way)
        }
      })
  }

  io.write.zipWithIndex.foreach {
    case (write, wport) =>
      write.ready := true.B
      write.bits.way_en.asBools.zipWithIndex.foreach {
        case (wen, way) =>
          s0_way_wen(way)(wport) := write.valid && wen
          s0_way_waddr(way)(wport) := write.bits.idx
          s0_way_wdata(way)(wport) := write.bits.flag
          s1_way_wen(way)(wport) := RegNext(s0_way_wen(way)(wport))
          s1_way_waddr(way)(wport) := RegEnable(s0_way_waddr(way)(wport), s0_way_wen(way)(wport))
          s1_way_wdata(way)(wport) := RegEnable(s0_way_wdata(way)(wport), s0_way_wen(way)(wport))
          when (s1_way_wen(way)(wport)) {
            meta_array(s1_way_waddr(way)(wport))(way) := s1_way_wdata(way)(wport)
          }
      }
  }
}

class L1ErrorMetaArray(readPorts: Int, writePorts: Int, enableBypass: Boolean = true)(implicit p: Parameters) extends DCacheModule {
  val io = IO(new Bundle() {
    val read = Vec(readPorts, Flipped(DecoupledIO(new MetaReadReq)))
    val resp = Output(Vec(readPorts, Vec(nWays, new TLError())))
    val write = Vec(writePorts, Flipped(DecoupledIO(new ErrorMetaWriteReq())))
  })

  val meta_array = RegInit(
    VecInit(Seq.fill(nSets)(
      VecInit(Seq.fill(nWays)(0.U.asTypeOf(new TLError())))
    ))
  )

  val s0_way_wen = Wire(Vec(nWays, Vec(writePorts, Bool())))
  val s0_way_waddr = Wire(Vec(nWays, Vec(writePorts, UInt(idxBits.W))))
  val s0_way_wdata = Wire(Vec(nWays, Vec(writePorts, new TLError())))
  val s1_way_wen = Wire(Vec(nWays, Vec(writePorts, Bool())))
  val s1_way_waddr = Wire(Vec(nWays, Vec(writePorts, UInt(idxBits.W))))
  val s1_way_wdata = Wire(Vec(nWays, Vec(writePorts, new TLError())))

  (io.read.zip(io.resp)).zipWithIndex.foreach {
    case ((read, resp), i) =>
      read.ready := true.B
      if (enableBypass && i < LoadPipelineWidth && writePorts == 1) {
        val index = RegEnable(read.bits.idx, read.valid)
        for (way <- 0 until nWays) {
          val bypass = s1_way_wen(way)(0) && s1_way_waddr(way)(0) === index
          resp(way) := Mux(bypass, s1_way_wdata(way)(0), meta_array(index)(way))
        }
      } else (0 until nWays).foreach { way =>
        val read_way_bypass = WireInit(false.B)
        val bypass_data = Wire(new TLError())
        bypass_data := DontCare
        (0 until writePorts).map { wport =>
          when(s1_way_wen(way)(wport) && s1_way_waddr(way)(wport) === read.bits.idx) {
            read_way_bypass := true.B
            bypass_data := s1_way_wdata(way)(wport)
          }
          when(s0_way_wen(way)(wport) && s0_way_waddr(way)(wport) === read.bits.idx) {
            read_way_bypass := true.B
            bypass_data := s0_way_wdata(way)(wport)
          }
        }

        if (enableBypass) {
          resp(way) := Mux(
            RegEnable(read_way_bypass, read.valid),
            RegEnable(bypass_data, read_way_bypass),
            meta_array(RegEnable(read.bits.idx, read.valid))(way)
          )
        } else {
          resp(way) := meta_array(RegEnable(read.bits.idx, read.valid))(way)
        }
      }
  }

  io.write.zipWithIndex.foreach {
    case (write, wport) =>
      write.ready := true.B
      write.bits.way_en.asBools.zipWithIndex.foreach {
        case (wen, way) =>
          s0_way_wen(way)(wport) := write.valid && wen
          s0_way_waddr(way)(wport) := write.bits.idx
          s0_way_wdata(way)(wport) := write.bits.error
          s1_way_wen(way)(wport) := RegNext(s0_way_wen(way)(wport))
          s1_way_waddr(way)(wport) := RegEnable(s0_way_waddr(way)(wport), s0_way_wen(way)(wport))
          s1_way_wdata(way)(wport) := RegEnable(s0_way_wdata(way)(wport), s0_way_wen(way)(wport))
          when (s1_way_wen(way)(wport)) {
            meta_array(s1_way_waddr(way)(wport))(way) := s1_way_wdata(way)(wport)
          }
      }
  }
}

class SourceMetaWriteReq(implicit p: Parameters) extends MetaReadReq {
  val source = UInt(L1PfSourceBits.W)
}

class L1PrefetchSourceArray(readPorts: Int, writePorts: Int)(implicit p: Parameters) extends DCacheModule {
  val io = IO(new Bundle() {
    val read = Vec(readPorts, Flipped(DecoupledIO(new MetaReadReq)))
    val resp = Output(Vec(readPorts, Vec(nWays, UInt(L1PfSourceBits.W))))
    val write = Vec(writePorts, Flipped(DecoupledIO(new SourceMetaWriteReq)))
  })

  val meta_array = RegInit(
    VecInit(Seq.fill(nSets)(
      VecInit(Seq.fill(nWays)(0.U(L1PfSourceBits.W)))
    ))
  )

  val s0_way_wen = Wire(Vec(nWays, Vec(writePorts, Bool())))
  val s1_way_wen = Wire(Vec(nWays, Vec(writePorts, Bool())))
  val s1_way_waddr = Wire(Vec(nWays, Vec(writePorts, UInt(idxBits.W))))
  val s1_way_wdata = Wire(Vec(nWays, Vec(writePorts, UInt(L1PfSourceBits.W))))

  // S1 writes commit on the same edge that captures the read index.
  // The registered array already has the winning write on a collision.
  io.read.zip(io.resp).foreach { case (read, resp) =>
    read.ready := true.B
    resp := meta_array(RegEnable(read.bits.idx, read.valid))
  }

  io.write.zipWithIndex.foreach {
    case (write, wport) =>
      write.ready := true.B
      write.bits.way_en.asBools.zipWithIndex.foreach {
        case (wen, way) =>
          s0_way_wen(way)(wport) := write.valid && wen
          s1_way_wen(way)(wport) := RegNext(s0_way_wen(way)(wport))
          s1_way_waddr(way)(wport) := RegEnable(write.bits.idx, s0_way_wen(way)(wport))
          s1_way_wdata(way)(wport) := RegEnable(write.bits.source, s0_way_wen(way)(wport))
          when (s1_way_wen(way)(wport)) {
            meta_array(s1_way_waddr(way)(wport))(way) := s1_way_wdata(way)(wport)
          }
      }
  }
}

// TODO lyq: here can use abstract class to replace L1CohMetaArray\L1FlagMetaArray\L1PrefetchSourceArray
class LatencyMetaWriteReq(implicit p: Parameters) extends MetaReadReq {
  val latency = UInt(LATENCY_WIDTH.W)
}
class L1RefillLatencyArray(readPorts: Int, writePorts: Int)(implicit p: Parameters) extends DCacheModule {

  def DataType: UInt = UInt(LATENCY_WIDTH.W)

  val io = IO(new Bundle() {
    val read = Vec(readPorts, Flipped(DecoupledIO(new MetaReadReq)))
    val resp = Output(Vec(readPorts, Vec(nWays, DataType)))
    val write = Vec(writePorts, Flipped(DecoupledIO(new LatencyMetaWriteReq)))
  })

  val array = RegInit(
    VecInit(Seq.fill(nSets)(
      VecInit(Seq.fill(nWays)(0.U.asTypeOf(DataType)))
    ))
  )

  val s0_way_wen = Wire(Vec(nWays, Vec(writePorts, Bool())))
  val s1_way_waddr = Wire(Vec(nWays, Vec(writePorts, UInt(idxBits.W))))
  val s1_way_wen = Wire(Vec(nWays, Vec(writePorts, Bool())))
  val s1_way_wdata = Wire(Vec(nWays, Vec(writePorts, DataType)))

  // S1 writes commit on the same edge that captures the read index.
  // The registered array already has the winning write on a collision.
  io.read.zip(io.resp).foreach { case (read, resp) =>
    read.ready := true.B
    resp := array(RegEnable(read.bits.idx, read.valid))
  }

  io.write.zipWithIndex.foreach {
    case (write, wport) =>
      write.ready := true.B
      write.bits.way_en.asBools.zipWithIndex.foreach {
        case (wen, way) =>
          s0_way_wen(way)(wport) := write.valid && wen
          s1_way_wen(way)(wport) := RegNext(s0_way_wen(way)(wport))
          s1_way_waddr(way)(wport) := RegEnable(write.bits.idx, s0_way_wen(way)(wport))
          s1_way_wdata(way)(wport) := RegEnable(write.bits.latency, s0_way_wen(way)(wport))
          when (s1_way_wen(way)(wport)) {
            array(s1_way_waddr(way)(wport))(way) := s1_way_wdata(way)(wport)
          }
      }
  }
}
