/***************************************************************************************
* Copyright (c) 2024 Beijing Institute of Open Source Chip (BOSC)
* Copyright (c) 2020-2024 Institute of Computing Technology, Chinese Academy of Sciences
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

package top

import org.chipsalliance.cde.config.Parameters
import chisel3._
import chisel3.util._
import chisel3.experimental.dataview._
import device.{AXI4MemorySlave, SimJTAG}
import difftest._
import difftest.fpga.DifftestMemCtrl
import difftest.gateway.Gateway
import freechips.rocketchip.amba.axi4._
import freechips.rocketchip.diplomacy._
import freechips.rocketchip.util.{BundleMap, HeterogeneousBag}
import utility.{ChiselDB, ClockGate, Constantin, FileRegisters, GTimer, XSLog}
import xiangshan.DebugOptionsKey
import system._
import device._

class MemXbar(implicit p: Parameters) extends LazyModule
  with HasSoCParameter
  with HasPeripheralRanges
{

  val cpuNode = AXI4MasterNode(Seq(AXI4MasterPortParameters(
    Seq(AXI4MasterParameters(
      name = "cpu_node",
      id = IdRange(0, 1 << 14),
      aligned = true
    )),
    requestFields = if (debugOpts.UseYuQuan) Seq(zhujiang.PrefetchTgtField()) else Seq.empty
  )))

  val devNode = AXI4MasterNode(Seq(AXI4MasterPortParameters(
    Seq(AXI4MasterParameters(
      name = "device_node",
      // IOMMU translated traffic and page-table walks are merged by an AXI
      // crossbar before reaching this port.  Preserve its full 17-bit ID so
      // responses can be routed back to the originating IOMMU master.
      id = IdRange(0, 1 << 17),
      aligned = true
    ))
  )))

  val device = new MemoryDevice
  val memRange = AddressSet(0x00000000L, 0xffffffffffffL).subtract(AddressSet(0x0L, 0x7fffffffL))
  val memNode = AXI4SlaveNode(Seq(
    AXI4SlavePortParameters(
      slaves = Seq(
        AXI4SlaveParameters(
          address = memRange,
          regionType = RegionType.UNCACHED,
          executable = true,
          supportsRead = TransferSizes(1, L3BlockSize),
          supportsWrite = TransferSizes(1, L3BlockSize),
          interleavedId = Some(0),
          resources = device.reg("mem")
        )
      ),
      beatBytes = L3OuterBusWidth / 8,
      requestKeys = (if (debugOpts.FPGAPlatform) Seq() else Seq(ReqSourceKey)) ++
        (if (debugOpts.UseYuQuan) Seq(zhujiang.PrefetchTgtKey) else Seq.empty),
    )
  ))

  val memXbar = AXI4Xbar()

  memXbar := cpuNode
  memXbar := devNode
  memNode := memXbar

  val io_cpuNode = InModuleBody {cpuNode.makeIOs()}
  val io_devNode = InModuleBody {devNode.makeIOs()}
  val io_memNode = InModuleBody {memNode.makeIOs()}

  lazy val module = new Imp
  class Imp extends LazyModuleImp(this)
}

class XiangShanSim(implicit p: Parameters) extends Module with HasDiffTestInterfaces {
  val debugOpts = p(DebugOptionsKey)
  require(
    !(debugOpts.UseDRAMSim && debugOpts.UseMCSim),
    "DRAMSim3 and MCSim memory backends are mutually exclusive"
  )
  require(
    !(debugOpts.UseDRAMSim && debugOpts.UseYuQuan),
    "DRAMSim3 and YuQuan DDR memory backends are mutually exclusive"
  )
  require(
    !(debugOpts.UseMCSim && debugOpts.UseYuQuan),
    "MCSim and YuQuan DDR memory backends are mutually exclusive"
  )

  val hermesDefault = p(xscache.coupledL2.HermesDdrDefault)
  require(!hermesDefault || debugOpts.UseYuQuan, "Hermes DDR hints require YuQuan")
  println(s"[DDR config] LLC=${p(SoCParamsKey).LLC} YuQuan=${debugOpts.UseYuQuan} " +
    s"DRAMsim3=${debugOpts.UseDRAMSim} HermesL2Default=$hermesDefault StreamDdrDefault=false")

  val l_soc = LazyModule(new XSTop())
  val soc = Module(l_soc.module)
  // Don't allow the top-level signals to be optimized out,
  // so that we can re-use this XiangShanSim for any generated Verilog RTL.
  dontTouch(soc.io)

  l_soc.module.imsic_axi4.foreach { port =>
    port <> WireDefault(0.U.asTypeOf(port))
  }
  l_soc.module.imsic_axi4s.foreach { ports =>
    ports.foreach { port =>
      port <> WireDefault(0.U.asTypeOf(port))
    }
  }

  val l_simMMIO = LazyModule(new SimMMIO(l_soc.misc.peripheralNode.in.head._2)(p.alter((site, here, up) => {
    case SoCParamsKey => up(SoCParamsKey).copy(UARTLiteForDTS = false)
  })))
  val simMMIO = Module(l_simMMIO.module)
  l_simMMIO.io_axi4.elements.head._2 <> soc.peripheral.viewAs[AXI4Bundle]

  val l_memXbar = LazyModule(new MemXbar())
  val memXbar = Module(l_memXbar.module)

  val l_simAXIMem = if (debugOpts.UseYuQuan) {
    LazyModule(new AXI4YuQuanDDRWrapper(l_memXbar.memNode, debugOpts.SimMemSize))
  } else {
    AXI4MemorySlave(
      l_memXbar.memNode,
      debugOpts.SimMemSize,
      useBlackBox = true,
      dynamicLatency = debugOpts.UseDRAMSim || debugOpts.UseMCSim
    )
  }
  val simAXIMem = Module(l_simAXIMem.module)

  // The memory fabric advertises hint support only for YuQuan. Other SoC
  // masters/backends may omit the optional key; preserve matches and default
  // absent keys without weakening the required AXI channel connections.
  BundleMap.waiveAndSetAlignedDefaults(l_memXbar.io_cpuNode.elements.head._2).squeezeAll :<>=
    BundleMap.waiveAndSetFlippedDefaults(soc.memory.viewAs[AXI4Bundle]).squeezeAll
  l_memXbar.io_devNode.elements.head._2 <> l_simMMIO.io_mem.elements.head._2
  l_simAXIMem.io_axi4.elements.head._2 <> l_memXbar.io_memNode.elements.head._2

  val memIO = Option.when(DifftestModule.isFPGA) {
    DifftestMemCtrl.exposeIO(soc.memory.viewAs[AXI4Bundle], l_simAXIMem.io_axi4.elements.head._2)
  }
  override def difftestMemIO: Option[DifftestMemIO] = memIO

  soc.io.clock := clock
  soc.io.reset := (reset.asBool || soc.io.debug_reset).asAsyncReset
  soc.io.extIntrs := simMMIO.io.interrupt.intrVec
  soc.io.sram_config := 0.U
  soc.io.pll0_lock := true.B
  soc.io.cacheable_check := DontCare
  // TraceRTL boots straight into the traced workload.
  soc.io.riscv_rst_vec.foreach(_ := (if (p(DebugOptionsKey).TraceRTLMode) 0x80000000L else 0x10000000L).U)
  soc.io.riscv_rst_mtvec.foreach{ _.foreach(_ := 0.U) }
  l_soc.nmi.foreach(_.foreach(intr => { intr := false.B; dontTouch(intr) }))
  soc.io.traceCoreInterface.foreach(_.fromEncoder.enable := false.B)
  soc.io.traceCoreInterface.foreach(_.fromEncoder.stall  := false.B)

  // soc.io.rtc_clock is a div100 of soc.io.clock
  val rtcClockDiv = 100
  val rtcTickCycle = rtcClockDiv / 2
  val rtcCounter = RegInit(0.U(log2Ceil(rtcTickCycle + 1).W))
  rtcCounter := Mux(rtcCounter === (rtcTickCycle - 1).U, 0.U, rtcCounter + 1.U)
  val rtcClock = RegInit(false.B)
  when (rtcCounter === 0.U) {
    rtcClock := ~rtcClock
  }
  // rtc_clock has one rising edge per rtcClockDiv cycles, on the cycle where rtcClock above would rise. It is generated
  // through a clock gate instead of a register-divided clock, so that GSIM, which has no derived-clock support,
  // evaluates the rtc domain once per rtcClockDiv cycles.
  soc.io.rtc_clock := ClockGate(false.B, rtcCounter === 0.U && !rtcClock, clock)

  val success = Wire(Bool())
  val jtag = Module(new SimJTAG(tickDelay = 3)(p))
  jtag.connect(soc.io.systemjtag.jtag, clock, reset.asBool, !reset.asBool, success)
  soc.io.systemjtag.reset := reset.asAsyncReset
  soc.io.systemjtag.mfr_id := 0.U(11.W)
  soc.io.systemjtag.part_number := 0.U(16.W)
  soc.io.systemjtag.version := 0.U(4.W)

  override def cpuName: Option[String] = Some("XIANGSHAN_KMHV3")

  val uart = IO(new UARTIO)
  simMMIO.io.uart <> uart

  override def connectTopIOs(difftest: DifftestTopIO): Unit = {
    difftest.uart <> uart

    val hasPerf = !debugOpts.FPGAPlatform && debugOpts.EnablePerfDebug
    val hasLog = !debugOpts.FPGAPlatform && debugOpts.EnableDebug
    val hasPerfLog = hasPerf || hasLog
    val timer = if (hasPerfLog) GTimer() else WireDefault(0.U(64.W))
    val logEnable = if (hasPerfLog) WireDefault(difftest.logCtrl.enable(timer)) else WireDefault(false.B)
    val clean = if (hasPerf) WireDefault(difftest.perfCtrl.clean) else WireDefault(false.B)
    val dump = if (hasPerf) WireDefault(difftest.perfCtrl.dump) else WireDefault(false.B)

    XSLog.collect(timer, logEnable, clean, dump)
  }
}

object XiangShanSim extends App {
  // Keep this the same as TopMain except that XiangShanSim is used here instead of XSTop
  val (config, firrtlOpts, firtoolOpts) = ArgParser.parse(args)

  // tools: init to close dpi-c when in fpga
  val envInFPGA = config(DebugOptionsKey).FPGAPlatform
  val enableChiselDB = config(DebugOptionsKey).EnableChiselDB
  val enableConstantin = config(DebugOptionsKey).EnableConstantin
  Constantin.init(enableConstantin && !envInFPGA)
  ChiselDB.init(enableChiselDB && !envInFPGA, gsim = Gateway.isGSIM)

  Generator.execute(
    firrtlOpts,
    DisableMonitors(p => DifftestModule.top(new XiangShanSim()(p)))(config),
    firtoolOpts
  )

  // tools: write cpp files
  ChiselDB.addToFileRegisters
  Constantin.addToFileRegisters
  FileRegisters.write(fileDir = sys.env.getOrElse("XS_BUILD_DIR", "./build"))
}
