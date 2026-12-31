/***************************************************************************************
* Copyright (c) 2026 Beijing Institute of Open Source Chip (BOSC)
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

package top

import chisel3._
import chisel3.util._
import device.AXI4MemorySlave
import freechips.rocketchip.amba.axi4.{
  AXI4BundleA,
  AXI4Parameters,
  AXI4SlaveNode,
  AXI4SlaveParameters,
  AXI4SlavePortParameters
}
import freechips.rocketchip.diplomacy.{AddressSet, LazyModule, LazyModuleImp, RegionType, TransferSizes}
import org.chipsalliance.cde.config.Parameters
import utility.{ClockGate, XSPerfAccumulate}

class YuQuanPreloadDoneHelper(zhuJiang: Boolean) extends ExtModule {
  // Bake the elaborated configuration into both simulator implementations.
  private val qosMode = 0
  private val profile = qosMode + (if (zhuJiang) 4 else 0)
  val clock = IO(Input(Clock()))
  val reset = IO(Input(Bool()))
  val done  = IO(Output(Bool()))

  private val cppExtModule =
    s"""
      |void YuQuanPreloadDoneHelper(
      |  uint8_t  reset,
      |  uint8_t& done
      |) {
      |  done = reset ? 0 : yuquan_checked_preload($profile);
      |}
      |""".stripMargin
  difftest.DifftestModule.createCppExtModule("YuQuanPreloadDoneHelper", cppExtModule, Some("\"dfi/yuquan_dpi.h\""))

  private val verilogLines = Seq(
    "`ifndef SYNTHESIS",
    "import \"DPI-C\" function byte unsigned yuquan_checked_preload(input byte unsigned profile);",
    "`endif",
    "",
    "module YuQuanPreloadDoneHelper(",
    "  input      clock,",
    "  input      reset,",
    "  output reg done",
    ");",
    "  always @(posedge clock or posedge reset) begin",
    "    if (reset) begin",
    "      done <= 1'b0;",
    "    end else begin",
    "`ifndef SYNTHESIS",
    s"      done <= yuquan_checked_preload(8'd$profile) != 0;",
    "`else",
    "      done <= 1'b1;",
    "`endif",
    "    end",
    "  end",
    "endmodule"
  )
  setInline(s"$desiredName.sv", verilogLines.mkString("\n"))
}

class YuQuanDfiDpiHelper(channel: Int)
    extends ExtModule(Map("CHANNEL" -> channel)) {
  val clock    = IO(Input(Clock()))
  val reset    = IO(Input(Bool()))
  val en       = IO(Input(Bool()))
  val req      = IO(Input(new OpenMc.sim.YuQuanDfiReqIO))
  val resp     = IO(Output(new OpenMc.sim.YuQuanDfiRespIO))
  val is_async = IO(Output(Bool()))

  private val cppExtModule =
    """
      |void YuQuanDfiDpiHelper(
      |  int       CHANNEL,
      |  uint8_t   reset,
      |  uint8_t   en,
      |  uint32_t  req_frequency,
      |  uint32_t  req_ctrlupdReq,
      |  uint32_t  req_lpReq,
      |  uint32_t  req_cmdValid,
      |  uint32_t  req_cmdKind,
      |  uint32_t  req_cmdRank,
      |  uint32_t  req_cmdBank,
      |  uint64_t  req_cmdArg0,
      |  uint64_t  req_cmdArg1,
      |  uint32_t  req_rddataEn,
      |  uint32_t  req_wrdataEn,
      |  uint32_t  req_wrdataMask,
      |  uint64_t  req_wrdata_w0,
      |  uint64_t  req_wrdata_w1,
      |  uint64_t  req_wrdata_w2,
      |  uint64_t  req_wrdata_w3,
      |  uint64_t& resp_rddata_w0,
      |  uint64_t& resp_rddata_w1,
      |  uint64_t& resp_rddata_w2,
      |  uint64_t& resp_rddata_w3,
      |  uint16_t& resp_rddataValid,
      |  uint32_t& resp_rddataDbiN,
      |  uint8_t&  resp_ctrlupdAck,
      |  uint8_t&  resp_lpAck,
      |  uint8_t&  is_async
      |) {
      |  is_async = 1;
      |  if (reset) {
      |    resp_rddata_w0 = 0;
      |    resp_rddata_w1 = 0;
      |    resp_rddata_w2 = 0;
      |    resp_rddata_w3 = 0;
      |    resp_rddataValid = 0;
      |    resp_rddataDbiN = 0;
      |    resp_ctrlupdAck = 0;
      |    resp_lpAck = 0;
      |    yuquan_dfi_reset(static_cast<uint32_t>(CHANNEL));
      |  } else if (en) {
      |    uint32_t tmp_rddata_valid = 0;
      |    uint32_t tmp_ctrlupd_ack = 0;
      |    uint32_t tmp_ctrlupd_ack2 = 0;
      |    uint32_t tmp_lp_ack = 0;
      |    yuquan_dfi_cycle(
      |      static_cast<uint32_t>(CHANNEL),
      |      req_frequency,
      |      req_ctrlupdReq,
      |      req_lpReq,
      |      req_cmdValid,
      |      req_cmdKind,
      |      req_cmdRank,
      |      req_cmdBank,
      |      req_cmdArg0,
      |      req_cmdArg1,
      |      req_rddataEn,
      |      req_wrdataEn,
      |      req_wrdataMask,
      |      req_wrdata_w0,
      |      req_wrdata_w1,
      |      req_wrdata_w2,
      |      req_wrdata_w3,
      |      &resp_rddata_w0,
      |      &resp_rddata_w1,
      |      &resp_rddata_w2,
      |      &resp_rddata_w3,
      |      &tmp_rddata_valid,
      |      &resp_rddataDbiN,
      |      &tmp_ctrlupd_ack,
      |      &tmp_ctrlupd_ack2,
      |      &tmp_lp_ack
      |    );
      |    resp_rddataValid = static_cast<uint16_t>(tmp_rddata_valid & 0xFFFFU);
      |    resp_ctrlupdAck  = static_cast<uint8_t>(tmp_ctrlupd_ack & 0x1U);
      |    resp_lpAck       = static_cast<uint8_t>(tmp_lp_ack & 0x1U);
      |  } else {
      |    resp_rddata_w0 = 0;
      |    resp_rddata_w1 = 0;
      |    resp_rddata_w2 = 0;
      |    resp_rddata_w3 = 0;
      |    resp_rddataValid = 0;
      |    resp_rddataDbiN = 0;
      |    resp_ctrlupdAck = 0;
      |    resp_lpAck = 0;
      |  }
      |}
      |""".stripMargin
  difftest.DifftestModule.createCppExtModule("YuQuanDfiDpiHelper", cppExtModule, Some("\"dfi/yuquan_dpi.h\""))

  private val verilogLines = Seq(
    "`ifndef SYNTHESIS",
    "import \"DPI-C\" function void yuquan_dfi_reset(input int unsigned channel);",
    "import \"DPI-C\" function void yuquan_dfi_cycle(",
    "  input  int unsigned     channel,",
    "  input  int unsigned     frequency,",
    "  input  int unsigned     ctrlupd_req,",
    "  input  int unsigned     lp_req,",
    "  input  int unsigned     cmd_valid,",
    "  input  int unsigned     cmd_kind,",
    "  input  int unsigned     cmd_rank,",
    "  input  int unsigned     cmd_bank,",
    "  input  longint unsigned cmd_arg0,",
    "  input  longint unsigned cmd_arg1,",
    "  input  int unsigned     rddata_en,",
    "  input  int unsigned     wrdata_en,",
    "  input  int unsigned     wrdata_mask,",
    "  input  longint unsigned wrdata0,",
    "  input  longint unsigned wrdata1,",
    "  input  longint unsigned wrdata2,",
    "  input  longint unsigned wrdata3,",
    "  output longint unsigned rddata0,",
    "  output longint unsigned rddata1,",
    "  output longint unsigned rddata2,",
    "  output longint unsigned rddata3,",
    "  output int unsigned     rddata_valid,",
    "  output int unsigned     rddata_dbi,",
    "  output int unsigned     ctrlupd_ack,",
    "  output int unsigned     ctrlupd_ack2,",
    "  output int unsigned     lp_ack",
    ");",
    "`endif",
    "",
    "module YuQuanDfiDpiHelper #(",
    "  parameter int CHANNEL = 0",
    ")(",
    "  input             clock,",
    "  input             reset,",
    "  input             en,",
    "  input      [31:0] req_frequency,",
    "  input      [31:0] req_ctrlupdReq,",
    "  input      [31:0] req_lpReq,",
    "  input      [31:0] req_cmdValid,",
    "  input      [31:0] req_cmdKind,",
    "  input      [31:0] req_cmdRank,",
    "  input      [31:0] req_cmdBank,",
    "  input      [63:0] req_cmdArg0,",
    "  input      [63:0] req_cmdArg1,",
    "  input      [31:0] req_rddataEn,",
    "  input      [31:0] req_wrdataEn,",
    "  input      [31:0] req_wrdataMask,",
    "  input      [63:0] req_wrdata_w0,",
    "  input      [63:0] req_wrdata_w1,",
    "  input      [63:0] req_wrdata_w2,",
    "  input      [63:0] req_wrdata_w3,",
    "  output reg [63:0] resp_rddata_w0,",
    "  output reg [63:0] resp_rddata_w1,",
    "  output reg [63:0] resp_rddata_w2,",
    "  output reg [63:0] resp_rddata_w3,",
    "  output reg [15:0] resp_rddataValid,",
    "  output reg [31:0] resp_rddataDbiN,",
    "  output reg        resp_ctrlupdAck,",
    "  output reg        resp_lpAck,",
    "  output            is_async",
    ");",
    "  assign is_async = 1'b0;",
    "",
    "  always @(posedge clock or posedge reset) begin",
    "    if (reset) begin",
    "      resp_rddata_w0   <= 64'd0;",
    "      resp_rddata_w1   <= 64'd0;",
    "      resp_rddata_w2   <= 64'd0;",
    "      resp_rddata_w3   <= 64'd0;",
    "      resp_rddataValid <= 16'd0;",
    "      resp_rddataDbiN  <= 32'd0;",
    "      resp_ctrlupdAck  <= 1'b0;",
    "      resp_lpAck       <= 1'b0;",
    "`ifndef SYNTHESIS",
    "      yuquan_dfi_reset(CHANNEL);",
    "`endif",
    "    end else if (en) begin",
    "`ifndef SYNTHESIS",
    "      automatic longint unsigned tmp_rddata_0;",
    "      automatic longint unsigned tmp_rddata_1;",
    "      automatic longint unsigned tmp_rddata_2;",
    "      automatic longint unsigned tmp_rddata_3;",
    "      automatic int unsigned     tmp_rddata_valid;",
    "      automatic int unsigned     tmp_rddata_dbi;",
    "      automatic int unsigned     tmp_ctrlupd_ack;",
    "      automatic int unsigned     tmp_ctrlupd_ack2;",
    "      automatic int unsigned     tmp_lp_ack;",
    "      yuquan_dfi_cycle(",
    "        CHANNEL,",
    "        req_frequency,",
    "        req_ctrlupdReq,",
    "        req_lpReq,",
    "        req_cmdValid,",
    "        req_cmdKind,",
    "        req_cmdRank,",
    "        req_cmdBank,",
    "        req_cmdArg0,",
    "        req_cmdArg1,",
    "        req_rddataEn,",
    "        req_wrdataEn,",
    "        req_wrdataMask,",
    "        req_wrdata_w0,",
    "        req_wrdata_w1,",
    "        req_wrdata_w2,",
    "        req_wrdata_w3,",
    "        tmp_rddata_0,",
    "        tmp_rddata_1,",
    "        tmp_rddata_2,",
    "        tmp_rddata_3,",
    "        tmp_rddata_valid,",
    "        tmp_rddata_dbi,",
    "        tmp_ctrlupd_ack,",
    "        tmp_ctrlupd_ack2,",
    "        tmp_lp_ack",
    "      );",
    "      resp_rddata_w0   <= tmp_rddata_0;",
    "      resp_rddata_w1   <= tmp_rddata_1;",
    "      resp_rddata_w2   <= tmp_rddata_2;",
    "      resp_rddata_w3   <= tmp_rddata_3;",
    "      resp_rddataValid <= tmp_rddata_valid[15:0];",
    "      resp_rddataDbiN  <= tmp_rddata_dbi;",
    "      resp_ctrlupdAck  <= tmp_ctrlupd_ack[0];",
    "      resp_lpAck       <= tmp_lp_ack[0];",
    "`else",
    "      resp_rddata_w0   <= 64'd0;",
    "      resp_rddata_w1   <= 64'd0;",
    "      resp_rddata_w2   <= 64'd0;",
    "      resp_rddata_w3   <= 64'd0;",
    "      resp_rddataValid <= 16'd0;",
    "      resp_rddataDbiN  <= 32'd0;",
    "      resp_ctrlupdAck  <= 1'b0;",
    "      resp_lpAck       <= 1'b0;",
    "`endif",
    "    end",
    "  end",
    "endmodule"
  )
  setInline(s"$desiredName.sv", verilogLines.mkString("\n"))
}

class AXI4YuQuanDDR(
  val address:    Seq[AddressSet],
  val memByte:    Long,
  val executable: Boolean = true,
  val beatBytes:  Int,
  val burstLen:   Int
)(implicit p: Parameters)
    extends LazyModule {
  val node = AXI4SlaveNode(Seq(AXI4SlavePortParameters(
    Seq(AXI4SlaveParameters(
      address,
      regionType = RegionType.UNCACHED,
      executable = executable,
      supportsWrite = TransferSizes(1, beatBytes * burstLen),
      supportsRead = TransferSizes(1, beatBytes * burstLen),
      interleavedId = Some(0)
    )),
    beatBytes = beatBytes
  )))

  override lazy val module = new AXI4YuQuanDDRImp(this)
}

class AXI4YuQuanDDRImp(outer: AXI4YuQuanDDR) extends LazyModuleImp(outer) {
  val (in, _) = outer.node.in.head
  dontTouch(in)

  private val yuquanAddrBits = OpenMc.AXI_PARAM.AXI_ADDRW
  private val yuquanIdBits   = OpenMc.AXI_PARAM.AXI_IDW
  private val yuquanDataBits = OpenMc.AXI_PARAM.AXI_DATAW
  private val yuquanCapacity = BigInt(1) << 35 // Dual-channel, dual-rank MAP3 covers 32 GiB.
  private val ramBase        = outer.address.map(_.base).min

  require(
    outer.beatBytes * 8 == yuquanDataBits,
    s"YuQuan uses a $yuquanDataBits-bit AXI data bus, got ${outer.beatBytes * 8} bits"
  )
  require(
    in.aw.bits.id.getWidth <= yuquanIdBits,
    s"YuQuan AXI ID width is $yuquanIdBits, got ${in.aw.bits.id.getWidth}"
  )
  require(
    in.ar.bits.id.getWidth <= yuquanIdBits,
    s"YuQuan AXI ID width is $yuquanIdBits, got ${in.ar.bits.id.getWidth}"
  )

  private def fitTo(x: UInt, width: Int): UInt =
    if (x.getWidth >= width) x(width - 1, 0)
    else Cat(0.U((width - x.getWidth).W), x)

  val mc      = Module(new OpenMc.sim.YuQuanDualChannel)
  // The MC clock is gated. Sample the two channels only on active MC edges.
  private val perfChannels = mc.io.channelPerf.toSeq
  private val perfEdge = mc.io.mcClkEn && mc.io.trainingOver
  private def memoryPerf(name: String, value: UInt): Unit =
    XSPerfAccumulate(s"yuquan_mc_$name", Mux(perfEdge, value, 0.U))
  private def sumPerf(samples: Seq[Bundle]): Unit = {
    samples.head.elements.keys.foreach { name =>
      val values = samples.map(_.elements(name).asUInt)
      val total = if (values.head.getWidth == 1) PopCount(values.map(_.asBool))
                  else VecInit(values).reduceTree(_ +& _)
      memoryPerf(name, total)
    }
  }
  sumPerf(perfChannels.flatMap(_.banks.toSeq))
  sumPerf(perfChannels.map(_.scheduler))
  memoryPerf("cycles", 1.U)
  memoryPerf("idleChannelCycles", PopCount(perfChannels.map(_.idle)))
  memoryPerf("busyChannelCycles", PopCount(perfChannels.map(c => !c.idle && !c.unsafe)))
  memoryPerf("unsafeChannelCycles", PopCount(perfChannels.map(_.unsafe)))
  memoryPerf("bothIdleCycles", perfChannels.map(_.idle).reduce(_ && _))
  // Keep the existing Feature log keys for DFI counts (all physical traffic).
  mc.io.physical.elements.foreach { case (name, value) =>
    XSPerfAccumulate(s"yuquan_prefetch_physical${name.capitalize}", value.asUInt)
  }
  // Count AXI read transactions, not beats. A disabled tagger has no origin data.
  private def count(name: String, value: UInt): Unit =
    utility.XSPerfAccumulate(name, value, utility.XSPerfLevel.CRITICAL)
  private val arFire = in.ar.fire
  private val origin = 0.U(2.W) // Base ARQOS is not a request-source tag.
  private val lastFire = in.r.fire && in.r.bits.last
  // Keep the live gauge across ROI clean pulses, not the accumulated integral.
  private val outstanding = RegInit(0.U(32.W))
  when(arFire =/= lastFire) {
    outstanding := Mux(arFire, outstanding + 1.U, outstanding - 1.U)
  }
  count("ddr_read_total", arFire)
  count("ddr_read_return_total", lastFire)
  count("ddr_read_backpressure_cpu_clk", in.ar.valid && !in.ar.ready)
  count("ddr_read_return_blocked_cpu_clk", in.r.valid && !in.r.ready)
  count("ddr_read_busy_cpu_clk", outstanding.orR)
  count("ddr_read_outstanding_cpu_clk", outstanding)
  Seq("unknown", "l3_pf", "l1_l2_pf", "demand").zipWithIndex.foreach { case (name, i) =>
    count(s"ddr_read_$name", arFire && origin === i.U)
  }
  // Keep a common dump schema. Mode 0 has no source tags or RLP arbitration.
  count("rlp_station_total", Mux(perfEdge, perfChannels.map(_.scheduler.readStationEnqueues).reduce(_ +& _), 0.U))
  Seq("station_demand", "station_pf", "candidate", "same_row_override", "closed_row_override",
    "locality_reject", "dependency_reject", "bypass_cap_reject", "conflict_reject", "open_row_reject")
    .foreach(name => count(s"rlp_$name", WireDefault(0.U(1.W))))
  val preload = Module(new YuQuanPreloadDoneHelper(p(system.SoCParamsKey).LLC == LLCType.ZhuJiang))
  preload.clock := clock
  preload.reset := reset.asBool

  val mcClk   = ClockGate(false.B, mc.io.mcClkEn, clock)
  val mcReset = reset.asAsyncReset
  mc.io.mcClk := mcClk

  // Bind both DFI channels on root `clock` gated by `mcClkEn`; in GSIM (`is_async == 1`),
  // register the response bundle on `mcClk` to match Verilator's 1-MC-cycle NBA latency.
  mc.io.dfi.zipWithIndex.foreach { case (dfi, ch) =>
    val dpi = Module(new YuQuanDfiDpiHelper(ch))
    dpi.clock := clock
    dpi.reset := reset.asBool
    dpi.en    := mc.io.mcClkEn
    dpi.req   := dfi.req
    val respReg = withClockAndReset(mcClk, mcReset) {
      RegNext(dpi.resp, 0.U.asTypeOf(new OpenMc.sim.YuQuanDfiRespIO))
    }
    dfi.resp := Mux(dpi.is_async, respReg, dpi.resp)
  }

  val mcReady = mc.io.trainingOver && preload.done

  private def gateChannel[T <: Data, U <: Data](
    src: ReadyValidIO[T],
    dst: ReadyValidIO[U]
  )(mapBits: (T, U) => Unit): Unit = {
    dst.valid := src.valid && mcReady
    src.ready := dst.ready && mcReady
    mapBits(src.bits, dst.bits)
  }

  private def connectAddr[T <: AXI4BundleA](
    src:  ReadyValidIO[T],
    dst:  ReadyValidIO[OpenMc.sim.YuQuanAxiAddrBits],
    name: String
  ): Unit = {
    // The YuQuan DFI backend binds difftest RAM at offset zero.
    val ramOffset = src.bits.addr - ramBase.U
    gateChannel(src, dst) { (s, d) =>
      d.id    := fitTo(s.id, yuquanIdBits)
      d.addr  := fitTo(ramOffset, yuquanAddrBits)
      d.len   := fitTo(s.len, 8)
      d.size  := fitTo(s.size, 3)
      d.burst := fitTo(s.burst, 2)
      d.user  := 0.U
      d.qos   := fitTo(s.qos, 4)
    }
    when(src.fire) {
      assert(src.bits.burst === AXI4Parameters.BURST_INCR, s"YuQuan only supports AXI INCR bursts ($name)")
      assert(
        src.bits.addr >= ramBase.U && ramOffset < yuquanCapacity.U,
        p"YuQuan $name physical address 0x${Hexadecimal(src.bits.addr)} is outside the 32 GiB MAP3 RAM window"
      )
    }
  }

  connectAddr(in.aw, mc.io.axi.aw, "AW")
  connectAddr(in.ar, mc.io.axi.ar, "AR")

  gateChannel(in.w, mc.io.axi.w) { (s, d) =>
    d.user := 0.U
    d.data := fitTo(s.data, yuquanDataBits)
    d.strb := fitTo(s.strb, yuquanDataBits / 8)
    d.last := s.last
  }

  gateChannel(mc.io.axi.b, in.b) { (s, d) =>
    d.id   := fitTo(s.id, d.id.getWidth)
    d.resp := fitTo(s.resp, d.resp.getWidth)
    d.user := 0.U.asTypeOf(d.user)
    d.echo := 0.U.asTypeOf(d.echo)
  }

  gateChannel(mc.io.axi.r, in.r) { (s, d) =>
    d.id   := fitTo(s.id, d.id.getWidth)
    d.data := fitTo(s.data, d.data.getWidth)
    d.resp := fitTo(s.resp, d.resp.getWidth)
    d.user := 0.U.asTypeOf(d.user)
    d.echo := 0.U.asTypeOf(d.echo)
    d.last := s.last
  }
}

class AXI4YuQuanDDRWrapper(
  slave:   AXI4SlaveNode,
  memByte: Long
)(implicit p: Parameters)
    extends AXI4MemorySlave(slave, memByte, useBlackBox = false) {
  val ddr = LazyModule(new AXI4YuQuanDDR(
    slaveParam.address,
    memByte,
    slaveParam.executable,
    portParam.beatBytes,
    burstLen
  ))
  ddr.node := master
}
