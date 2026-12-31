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

package xiangshan.backend.regfile

import org.chipsalliance.cde.config.Parameters
import chisel3._
import chisel3.util._
import utils.OptionWrapper
import xiangshan._
import xiangshan.backend.datapath.DataConfig._
import xiangshan.backend.exu.ExeUnitParams
import xiangshan.backend.rob.RobPtr

class RfDebugReadPort(dataWidth: Int, addrWidth: Int) extends Bundle {
  val addr = Input(UInt(addrWidth.W))
  val data = Output(UInt(dataWidth.W))
}

class RfReadPort(dataWidth: Int, addrWidth: Int) extends Bundle {
  val rfren = Input(Bool())
  val addr = Input(UInt(addrWidth.W))
  val data = Output(UInt(dataWidth.W))
}

class RfReadPortBank(dataWidth: Int, addrWidth: Int, numBank: Int) extends Bundle {
  val rfren = Input(Vec(numBank, Bool()))
  val addr = Input(Vec(numBank, UInt((addrWidth - log2Ceil(numBank)).W)))
  val data = Output(Vec(numBank, UInt(dataWidth.W)))
}
class RfWritePort(dataWidth: Int, addrWidth: Int) extends Bundle {
  val wen = Input(Bool())
  val addr = Input(UInt(addrWidth.W))
  val data = Input(UInt(dataWidth.W))
}

class RfReadPortWithConfig(val rfReadDataCfg: DataConfig, addrWidth: Int)(implicit p: Parameters) extends Bundle {
  val addr    = UInt(addrWidth.W)
  val robIdx  = new RobPtr
  val issueValid = Bool()

  def readInt: Boolean = IntRegSrcDataSet.contains(rfReadDataCfg)
  def readFp : Boolean = FpRegSrcDataSet .contains(rfReadDataCfg)
  def readVec: Boolean = VecRegSrcDataSet.contains(rfReadDataCfg)
  def readVf : Boolean = VecRegSrcDataSet .contains(rfReadDataCfg)
}

class RfWritePortBundle(val pregParams: PregParams) extends Bundle {
  val dataWidth = pregParams.dataCfg.dataWidth
  val addrWidth = pregParams.addrWidth
  val wen = Bool()
  val pdest = UInt(addrWidth.W)
  val data = UInt(dataWidth.W)
  val rfWen = Bool()
  val fpWen = Bool()
  val vecWen = Bool()
  val v0Wen = Bool()
  val vlWen = Bool()
}

class Regfile
(
  name: String,
  numPregs: Int,
  numReadPorts: Int,
  numWritePorts: Int,
  hasZero: Boolean,
  len: Int,
  width: Int,
  bankNum: Int = 1,
  isVlRegfile: Boolean = false,
  debugRdPort: Boolean = false,
  debugRdPortSize: Int = 1,
  debugAllRdata: Boolean = false,
) extends Module {
  val io = IO(new Bundle() {
    val readPorts = Vec(numReadPorts, new RfReadPort(len, width))
    val writePorts = Vec(numWritePorts, new RfWritePort(len, width))
    val debug_rports = Option.when(debugRdPort)(Vec(debugRdPortSize, new RfDebugReadPort(len, width)))
    val debug_all_rdata = Option.when(debugAllRdata)(Vec(numPregs, UInt(len.W)))
  })
  override def desiredName = name
  println(name + ": size:" + numPregs + " read: " + numReadPorts + " write: " + numWritePorts)

  val mem_0 = if (isVlRegfile) RegInit(0.U(len.W)) else Reg(UInt(len.W))
  val mem = Reg(Vec(numPregs, UInt(len.W)))
  val memForRead = Wire(Vec(numPregs, UInt(len.W)))
  memForRead.zipWithIndex.map{ case(m, i) =>
    if (i == 0) m := mem_0
    else m := mem(i)
  }
  require(Seq(1, 2, 4).contains(bankNum), "bankNum must be 1 or 2 or 4")
  for (r <- io.readPorts) {
    if (bankNum == 1) {
      r.data := memForRead(RegEnable(r.addr, r.rfren))
    }
    else {
      val banks = (0 until bankNum).map { case i =>
        memForRead.zipWithIndex.filter{ case (m, index) => (index % bankNum) == i }.map(_._1)
      }
      val bankWidth = bankNum.U.getWidth - 1
      val hitBankWire = VecInit((0 until bankNum).map { case i => r.addr(bankWidth - 1, 0) === i.U })
      val hitBankReg = RegEnable(hitBankWire, r.rfren)
      val banksRdata = Wire(Vec(bankNum, UInt(len.W)))
      for (i <- 0 until bankNum) {
        banksRdata(i) := RegEnable(VecInit(banks(i))(r.addr(r.addr.getWidth - 1, bankWidth)), r.rfren && hitBankWire(i))
      }
      r.data := Mux1H(hitBankReg, banksRdata)
    }
  }
  val writePorts = io.writePorts
  for (i <- 0 until writePorts.size - 1) {
    val hasSameWrite = writePorts.drop(i + 1).map(w => w.wen && w.addr === writePorts(i).addr && writePorts(i).wen).reduce(_ || _)
    assert(!hasSameWrite, "RegFile two or more writePorts write same addr")
  }
  for (i <- mem.indices) {
    if (hasZero && i == 0) {
      mem_0 := 0.U
    }
    else {
      val wenOH = VecInit(io.writePorts.map(w => w.wen && w.addr === i.U))
      val wData = Mux1H(wenOH, io.writePorts.map(_.data))
      when(wenOH.asUInt.orR) {
        if (i == 0) mem_0 := wData
        else mem(i) := wData
      }
    }
  }

  if (io.debug_rports.nonEmpty) {
    io.debug_rports.get.foreach { rport =>
      rport.data := memForRead(rport.addr)
    }
  }

  if (io.debug_all_rdata.nonEmpty) {
    io.debug_all_rdata.get.zipWithIndex.foreach { case (rdata, idx) =>
      if (idx == 0)
        rdata := mem_0
      else
        rdata := mem(idx)
    }
  }
}

class RegfileGroup(
  numEntries: Int,
  numReadPorts: Int,
  numWritePorts: Int,
  len: Int,
  hasZero: Boolean,
  debugReadData: Boolean,
  isVlRegfile: Boolean,
) extends Module {
  val io = IO(new Bundle {
    val readOH = Input(Vec(numReadPorts, UInt(numEntries.W)))
    val readData = Output(Vec(numReadPorts, UInt(len.W)))
    val writeOH = Input(Vec(numWritePorts, UInt(numEntries.W)))
    val writeData = Input(Vec(numWritePorts, UInt(len.W)))
    val entries = Option.when(debugReadData)(Output(Vec(numEntries, UInt(len.W))))
  })

  val entries = Wire(Vec(numEntries, UInt(len.W)))

  for (i <- 0 until numEntries) {
    if (hasZero && i == 0) {
      entries(i) := 0.U
    } else {
      val entry = if (isVlRegfile && i == 0) RegInit(0.U(len.W)) else Reg(UInt(len.W))
      val writeHits = io.writeOH.map(_(i))
      when(writeHits.reduce(_ || _)) {
        entry := Mux1H(writeHits, io.writeData)
      }
      entries(i) := entry
    }
  }

  for (port <- io.readOH.indices) {
    // An unselected group must contribute zero, even for a single-entry tail.
    io.readData(port) := entries.zipWithIndex.map { case (data, i) =>
      Fill(len, io.readOH(port)(i)) & data
    }.reduce(_ | _)
  }

  if (debugReadData) {
    io.entries.get := entries
  }
}

class RegfileBank(
  numEntries: Int,
  numReadPorts: Int,
  numWritePorts: Int,
  len: Int,
  addrWidth: Int,
  hasZero: Boolean,
  debugReadData: Boolean,
  isVlRegfile: Boolean,
) extends Module {
  val io = IO(new Bundle {
    val readPorts = Vec(numReadPorts, new RfReadPort(len, addrWidth))
    val writePorts = Vec(numWritePorts, new RfWritePort(len, addrWidth))
    val entries = Option.when(debugReadData)(Output(Vec(numEntries, UInt(len.W))))
  })

  val readOH = io.readPorts.map { port =>
    VecInit((0 until numEntries).map(i => port.addr === i.U)).asUInt
  }
  val writeOH = io.writePorts.map { port =>
    VecInit((0 until numEntries).map(i => port.wen && port.addr === i.U)).asUInt
  }

  val groupSize = 16 // power of 2
  val groups = (0 until numEntries by groupSize).map { base =>
    val size = math.min(groupSize, numEntries - base)
    val group = Module(new RegfileGroup(
      size, numReadPorts, numWritePorts, len, hasZero && base == 0, debugReadData, isVlRegfile && base == 0
    )).suggestName(s"group_${base / groupSize}")
    for (port <- readOH.indices) {
      group.io.readOH(port) := readOH(port)(base + size - 1, base)
    }
    for (port <- writeOH.indices) {
      group.io.writeOH(port) := writeOH(port)(base + size - 1, base)
      group.io.writeData(port) := io.writePorts(port).data
    }

    if (debugReadData) {
      for (i <- 0 until size) {
        io.entries.get(base + i) := group.io.entries.get(i)
      }
    }

    group
  }

  for (port <- io.readPorts.indices) {
    io.readPorts(port).data := groups.map(_.io.readData(port)).reduce(_ | _)
  }
}

class RegfileByBank
(
  name: String,
  numPregs: Int,
  numBank: Int,
  numReadPorts: Int,
  numWritePorts: Int,
  hasZero: Boolean,
  len: Int,
  width: Int,
  isVlRegfile: Boolean = false,
  debugRdPort: Boolean = false,
  debugRdPortSize: Int = 1,
  debugAllRdata: Boolean = false,
) extends Module {
  val io = IO(new Bundle() {
    val readPorts = Vec(numReadPorts, new RfReadPortBank(len, width, numBank))
    val writePorts = Vec(numWritePorts, new RfWritePort(len, width))
    val debug_rports = Option.when(debugRdPort)(Vec(debugRdPortSize, new RfDebugReadPort(len, width)))
    val debug_all_rdata = Option.when(debugAllRdata)(Vec(numPregs, UInt(len.W)))
  })

  override def desiredName = name
  println(name + ": size: " + numPregs + " read: " + numReadPorts + " write: " + numWritePorts + " numBank: " + numBank)
  require(isPow2(numBank), s"numBank must be a power of two, but got $numBank")
  require(numPregs >= numBank, s"numPregs ($numPregs) must be no less than numBank ($numBank)")
  require(width == log2Up(numPregs), s"address width ($width) does not match numPregs ($numPregs)")

  val debugAllData = Option.when(debugRdPort || debugAllRdata)(Wire(Vec(numPregs, UInt(len.W))))

  val bankIdxWidth = log2Ceil(numBank)
  val addrWidth = width - bankIdxWidth

  val readPorts_s1 = Wire(Vec(numReadPorts, new RfReadPortBank(len, width, numBank)))

  readPorts_s1.zip(io.readPorts).foreach { case (port_s1, port) =>
    port_s1.rfren := port.rfren
    for (bank <- 0 until numBank) {
      port_s1.addr(bank) := RegEnable(port.addr(bank), port.rfren(bank))
    }
    port.data := port_s1.data
  }

  Seq.tabulate(numBank) { bankIdx =>
    val indices = bankIdx until numPregs by numBank // indices is for valid register address in this bank
    val bank = Module(new RegfileBank(indices.size, numReadPorts, numWritePorts, len, addrWidth, hasZero && bankIdx == 0, debugRdPort || debugAllRdata, isVlRegfile && bankIdx == 0)).suggestName(s"bank_$bankIdx")

    // Local row i in this bank holds physical register i * numBank + bankIdx.
    bank.io.readPorts.zip(readPorts_s1).foreach { case (local, port) =>
      local.addr := port.addr(bankIdx)
      local.rfren := port.rfren(bankIdx)
      port.data(bankIdx) := local.data
    }
    bank.io.writePorts.zip(io.writePorts).foreach { case (local, port) =>
      val bankHit = if (numBank == 1) true.B else port.addr(bankIdxWidth - 1, 0) === bankIdx.U
      local.wen := port.wen && bankHit
      local.addr := port.addr(width - 1, bankIdxWidth)
      local.data := port.data
    }

    if (debugRdPort || debugAllRdata) {
      for ((index, row) <- indices.zipWithIndex) {
        debugAllData.get(index) := bank.io.entries.get(row)
      }
    }
  }

  if (io.debug_rports.nonEmpty) {
    io.debug_rports.get.foreach { rport =>
      rport.data := debugAllData.get(rport.addr)
    }
  }
  if (io.debug_all_rdata.nonEmpty) {
    io.debug_all_rdata.get := debugAllData.get
  }

  for (i <- 0 until io.writePorts.size - 1) {
    val hasSameWrite = io.writePorts.drop(i + 1).map(w => w.wen && w.addr === io.writePorts(i).addr && io.writePorts(i).wen).reduce(_ || _)
    assert(!hasSameWrite, "RegFile two or more writePorts write same addr")
  }
}

object Regfile {
  // non-return version
  def apply(
    name         : String,
    numEntries   : Int,
    raddr        : Seq[UInt],
    rfren        : Seq[Bool],
    rdata        : Vec[UInt],
    wen          : Seq[Bool],
    waddr        : Seq[UInt],
    wdata        : Seq[UInt],
    hasZero      : Boolean,
    withReset    : Boolean = false,
    bankNum      : Int = 1,
    debugReadAddr: Option[Seq[UInt]],
    debugReadData: Option[Vec[UInt]],
    debugAllRData: Option[Vec[UInt]],
    isVlRegfile  : Boolean = false,
  )(implicit p: Parameters): Unit = {
    val numReadPorts = raddr.length
    require(rfren.length == numReadPorts)
    val numWritePorts = wen.length
    require(wen.length == waddr.length)
    require(wen.length == wdata.length)
    val dataBits = wdata.map(_.getWidth).min
    require(wdata.map(_.getWidth).min == wdata.map(_.getWidth).max, s"dataBits != $dataBits")
    val addrBits = waddr.map(_.getWidth).min
    require(waddr.map(_.getWidth).min == waddr.map(_.getWidth).max, s"addrBits != $addrBits")

    val instanceName = name(0).toLower.toString() + name.drop(1)
    require(instanceName != name, "Regfile Instance Name can't be same as Module name")

    val debugRdPort = debugReadAddr.nonEmpty
    val debugRdPortSize = if (debugReadAddr.nonEmpty) debugReadAddr.get.length else 1
    val debugAllRdata = debugAllRData.nonEmpty
    val regfile = Module(new Regfile(name, numEntries, numReadPorts, numWritePorts, hasZero, dataBits, addrBits, bankNum, isVlRegfile, debugRdPort, debugRdPortSize, debugAllRdata)).suggestName(instanceName)
    rdata := regfile.io.readPorts.zipWithIndex.map { case (rport, i) =>
      rport.addr := raddr(i)
      rport.rfren := rfren(i)
      rport.data
    }

    regfile.io.writePorts.zip(wen).zip(waddr).zip(wdata).foreach{ case (((wport, en), addr), data) =>
      wport.wen := en
      wport.addr := addr
      wport.data := data
    }
    if (withReset) {
      val numResetCycles = math.ceil(numEntries / numWritePorts).toInt
      val resetCounter = RegInit(numResetCycles.U)
      val resetWaddr = RegInit(VecInit((0 until numWritePorts).map(_.U(log2Up(numEntries + 1).W))))
      val inReset = resetCounter =/= 0.U
      when (inReset) {
        resetCounter := resetCounter - 1.U
        resetWaddr := VecInit(resetWaddr.map(_ + numWritePorts.U))
      }
      when (!inReset) {
        resetWaddr.map(_ := 0.U)
      }
      for ((wport, i) <- regfile.io.writePorts.zipWithIndex) {
        wport.wen := inReset || wen(i)
        wport.addr := Mux(inReset, resetWaddr(i), waddr(i))
        wport.data := wdata(i)
      }
    }

    require(debugReadAddr.nonEmpty == debugReadData.nonEmpty, "Both debug addr and data bundles should be empty or not")
    if (debugReadAddr.nonEmpty && debugReadData.nonEmpty) {
      require(debugReadAddr.get.size == debugReadData.get.size, "Both debug addr and data bundles should be empty or not")
      debugReadData.get := VecInit(regfile.io.debug_rports.get.zip(debugReadAddr.get).map { case (rport, addr) =>
        rport.addr := addr
        rport.data
      })
    }
    if (debugAllRData.nonEmpty) {
      debugAllRData.get := regfile.io.debug_all_rdata.get
    }
  }
}

object RegfileByBank {
  // non-return version
  def apply(
             name         : String,
             numEntries   : Int,
             numBank      : Int,
             raddr        : Seq[Seq[UInt]],
             rfren        : Seq[Seq[Bool]],
             rdata        : Vec[Vec[UInt]],
             wen          : Seq[Bool],
             waddr        : Seq[UInt],
             wdata        : Seq[UInt],
             hasZero      : Boolean,
             withReset    : Boolean = false,
             debugReadAddr: Option[Seq[UInt]],
             debugReadData: Option[Vec[UInt]],
             debugAllRData: Option[Vec[UInt]],
             isVlRegfile  : Boolean = false,
           )(implicit p: Parameters): Unit = {
    val numReadPorts = raddr.length
    require(rfren.length == numReadPorts)
    require(raddr.forall(_.length == numBank))
    require(rfren.forall(_.length == numBank))
    val numWritePorts = wen.length
    require(wen.length == waddr.length)
    require(wen.length == wdata.length)
    val dataBits = wdata.map(_.getWidth).min
    require(wdata.map(_.getWidth).min == wdata.map(_.getWidth).max, s"dataBits != $dataBits")
    val addrBits = waddr.map(_.getWidth).min
    require(waddr.map(_.getWidth).min == waddr.map(_.getWidth).max, s"addrBits != $addrBits")

    val instanceName = name(0).toLower.toString() + name.drop(1)
    require(instanceName != name, "Regfile Instance Name can't be same as Module name")

    val debugRdPort = debugReadAddr.nonEmpty
    val debugRdPortSize = if (debugReadAddr.nonEmpty) debugReadAddr.get.length else 1
    val debugAllRdata = debugAllRData.nonEmpty
    val regfile = Module(new RegfileByBank(name, numEntries, numBank, numReadPorts, numWritePorts, hasZero, dataBits, addrBits, isVlRegfile, debugRdPort, debugRdPortSize, debugAllRdata)).suggestName(instanceName)

    rdata := regfile.io.readPorts.zipWithIndex.map { case (rport, i) =>
      rport.addr := VecInit(raddr(i))
      rport.rfren := VecInit(rfren(i))
      rport.data
    }

    (regfile.io.writePorts lazyZip wen lazyZip waddr lazyZip wdata).foreach{ case (wport, en, addr, data) =>
      wport.wen := en
      wport.addr := addr
      wport.data := data
    }

    if (withReset) {
      val numResetCycles = math.ceil(numEntries / numWritePorts).toInt
      val resetCounter = RegInit(numResetCycles.U)
      val resetWaddr = RegInit(VecInit((0 until numWritePorts).map(_.U(log2Up(numEntries + 1).W))))
      val inReset = resetCounter =/= 0.U
      when (inReset) {
        resetCounter := resetCounter - 1.U
        resetWaddr := VecInit(resetWaddr.map(_ + numWritePorts.U))
      }
      when (!inReset) {
        resetWaddr.map(_ := 0.U)
      }
      for ((wport, i) <- regfile.io.writePorts.zipWithIndex) {
        wport.wen := inReset || wen(i)
        wport.addr := Mux(inReset, resetWaddr(i), waddr(i))
        wport.data := wdata(i)
      }
    }

    require(debugReadAddr.nonEmpty == debugReadData.nonEmpty, "Both debug addr and data bundles should be empty or not")
    if (debugReadAddr.nonEmpty && debugReadData.nonEmpty) {
      require(debugReadAddr.get.size == debugReadData.get.size, "Both debug addr and data bundles should be empty or not")
      debugReadData.get := VecInit(regfile.io.debug_rports.get.zip(debugReadAddr.get).map { case (rport, addr) =>
        rport.addr := addr
        rport.data
      })
    }
    if (debugAllRData.nonEmpty) {
      debugAllRData.get := regfile.io.debug_all_rdata.get
    }
  }
}

object IntRegFile {
  // non-return version
  def apply(
    name         : String,
    numEntries   : Int,
    raddr        : Seq[UInt],
    rfren        : Seq[Bool],
    rdata        : Vec[UInt],
    wen          : Seq[Bool],
    waddr        : Seq[UInt],
    wdata        : Seq[UInt],
    debugReadAddr: Option[Seq[UInt]] = None,
    debugReadData: Option[Vec[UInt]] = None,
    debugAllRData: Option[Vec[UInt]] = None,
    withReset    : Boolean = false,
    bankNum      : Int,
  )(implicit p: Parameters): Unit = {
    Regfile(
      name, numEntries, raddr, rfren, rdata, wen, waddr, wdata,
      hasZero = true, withReset, bankNum, debugReadAddr, debugReadData, debugAllRData)
  }
}

// object IntRegFileSplit {
//   // non-return version
//   def apply(
//     name         : String,
//     numEntries   : Int,
//     splitNum     : Int,
//     raddr        : Seq[UInt],
//     rdata        : Vec[UInt],
//     wen          : Seq[Bool],
//     waddr        : Seq[UInt],
//     wdata        : Seq[UInt],
//     debugReadAddr: Option[Seq[UInt]] = None,
//     debugReadData: Option[Vec[UInt]] = None,
//     debugAllRData: Option[Vec[UInt]] = None,
//     withReset    : Boolean = false,
//     bankNum      : Int,
//  )(implicit p: Parameters): Unit = {
//     require(Seq(1, 2, 4, 8).contains(splitNum))
//     val rdataVec = Wire(Vec(splitNum, Vec(rdata.length, UInt((rdata.head.getWidth / splitNum).W))))
//     rdata.zipWithIndex.map{ case (r, i) =>
//       r := Cat((0 until splitNum).map(x => rdataVec(x)(i)).reverse)
//     }
//     val debugReadDataVec = OptionWrapper(debugReadData.nonEmpty, Wire(Vec(splitNum, Vec(debugReadData.get.length, UInt((debugReadData.get.head.getWidth / splitNum).W)))))
//     if (debugReadData.nonEmpty) {
//       debugReadData.get.zipWithIndex.map { case (r, i) =>
//         r := Cat((0 until splitNum).map(x => debugReadDataVec.get(x)(i)).reverse)
//       }
//     }
//     val debugAllRDataVec = OptionWrapper(debugAllRData.nonEmpty, Wire(Vec(splitNum, Vec(debugAllRData.get.length, UInt((debugAllRData.get.head.getWidth / splitNum).W)))))
//     if (debugAllRData.nonEmpty) {
//       debugAllRData.get.zipWithIndex.map { case (r, i) =>
//         r := Cat((0 until splitNum).map(x => debugAllRDataVec.get(x)(i)).reverse)
//       }
//     }
//     for (i <- 0 until splitNum){
//       val wdataThisPart = wdata.map { case x =>
//         val widthThisPart = x.getWidth / splitNum
//         x((i + 1) * widthThisPart - 1, i * widthThisPart)
//       }
//       val nameSuffix = if (splitNum > 1) s"Part${i}" else ""
//       Regfile(
//         name + nameSuffix, numEntries, raddr, rdataVec(i), wen, waddr, wdataThisPart,
//         hasZero = true, withReset, bankNum, debugReadAddr, OptionWrapper(debugReadData.nonEmpty, debugReadDataVec.get(i)),
//         OptionWrapper(debugAllRData.nonEmpty, debugAllRDataVec.get(i))
//       )
//     }
//   }
// }

object IntRegFileBank {
  // non-return version
  def apply(
             name         : String,
             numEntries   : Int,
             numBank      : Int,
             raddr        : Vec[Vec[UInt]],
             rfren        : Vec[Vec[Bool]],
             rdata        : Vec[Vec[UInt]],
             wen          : Seq[Bool],
             waddr        : Seq[UInt],
             wdata        : Seq[UInt],
             debugReadAddr: Option[Seq[UInt]] = None,
             debugReadData: Option[Vec[UInt]] = None,
             debugAllRData: Option[Vec[UInt]] = None,
             withReset    : Boolean = false,
           )(implicit p: Parameters): Unit = {
    require(Seq(1, 2, 4).contains(numBank), "bankNum must be 1 or 2 or 4")
    RegfileByBank(
      name, numEntries, numBank, raddr, rfren, rdata, wen, waddr, wdata,
      hasZero = true, withReset, debugReadAddr, debugReadData, debugAllRData
    )
  }
}

object FpRegFile {
  // non-return version
  def apply(
             name         : String,
             numEntries   : Int,
             raddr        : Seq[UInt],
             rfren        : Seq[Bool],
             rdata        : Vec[UInt],
             wen          : Seq[Bool],
             waddr        : Seq[UInt],
             wdata        : Seq[UInt],
             debugReadAddr: Option[Seq[UInt]] = None,
             debugReadData: Option[Vec[UInt]] = None,
             debugAllRData: Option[Vec[UInt]] = None,
             withReset    : Boolean = false,
             bankNum      : Int,
             isVlRegfile  : Boolean = false,
           )(implicit p: Parameters): Unit = {
    Regfile(
      name, numEntries, raddr, rfren, rdata, wen, waddr, wdata,
      hasZero = false, withReset, bankNum, debugReadAddr, debugReadData, debugAllRData, isVlRegfile)
  }
}

object FpRegFileSplit {
  // non-return version
  def apply(
             name         : String,
             numEntries   : Int,
             splitNum     : Int,
             raddr        : Seq[UInt],
             rfren        : Seq[Bool],
             rdata        : Vec[UInt],
             wen          : Seq[Bool],
             waddr        : Seq[UInt],
             wdata        : Seq[UInt],
             debugReadAddr: Option[Seq[UInt]] = None,
             debugReadData: Option[Vec[UInt]] = None,
             debugAllRData: Option[Vec[UInt]] = None,
             withReset    : Boolean = false,
             bankNum      : Int,
             isVlRegfile  : Boolean = false,
           )(implicit p: Parameters): Unit = {
    require(Seq(1, 2, 4, 8).contains(splitNum))
    val rdataVec = Wire(Vec(splitNum, Vec(rdata.length, UInt((rdata.head.getWidth / splitNum).W))))
    rdata.zipWithIndex.map{ case (r, i) =>
      r := Cat((0 until splitNum).map(x => rdataVec(x)(i)).reverse)
    }
    val debugReadDataVec = OptionWrapper(debugReadData.nonEmpty, Wire(Vec(splitNum, Vec(debugReadData.get.length, UInt((debugReadData.get.head.getWidth / splitNum).W)))))
    if (debugReadData.nonEmpty) {
      debugReadData.get.zipWithIndex.map { case (r, i) =>
        r := Cat((0 until splitNum).map(x => debugReadDataVec.get(x)(i)).reverse)
      }
    }
    val debugAllRDataVec = OptionWrapper(debugAllRData.nonEmpty, Wire(Vec(splitNum, Vec(debugAllRData.get.length, UInt((debugAllRData.get.head.getWidth / splitNum).W)))))
    if (debugAllRData.nonEmpty) {
      debugAllRData.get.zipWithIndex.map { case (r, i) =>
        r := Cat((0 until splitNum).map(x => debugAllRDataVec.get(x)(i)).reverse)
      }
    }
    for (i <- 0 until splitNum){
      val wdataThisPart = wdata.map { case x =>
        val widthThisPart = x.getWidth / splitNum
        x((i + 1) * widthThisPart - 1, i * widthThisPart)
      }
      val nameSuffix = if (splitNum > 1) s"Part${i}" else ""
      Regfile(
        name + nameSuffix, numEntries, raddr, rfren, rdataVec(i), wen, waddr, wdataThisPart,
        hasZero = false, withReset, bankNum, debugReadAddr, OptionWrapper(debugReadData.nonEmpty, debugReadDataVec.get(i)),
        OptionWrapper(debugAllRData.nonEmpty, debugAllRDataVec.get(i)), isVlRegfile)
    }
  }
}

object VfRegFile {
  // non-return version
  def apply(
    name         : String,
    numEntries   : Int,
    splitNum     : Int,
    raddr        : Seq[UInt],
    rfren        : Seq[Bool],
    rdata        : Vec[UInt],
    wen          : Seq[Seq[Bool]],
    waddr        : Seq[UInt],
    wdata        : Seq[UInt],
    debugReadAddr: Option[Seq[UInt]] = None,
    debugReadData: Option[Vec[UInt]] = None,
    debugAllRData: Option[Vec[UInt]] = None,
    withReset    : Boolean = false,
  )(implicit p: Parameters): Unit = {
    require(splitNum >= 1, "splitNum should be no less than 1")
    require(splitNum == wen.length, "splitNum should be equal to length of wen vec")
    if (splitNum == 1) {
      Regfile(
        name, numEntries, raddr, rfren, rdata, wen.head, waddr, wdata,
        hasZero = false, withReset, bankNum = 1, debugReadAddr, debugReadData, debugAllRData)
    } else {
      val dataWidth = wdata.head.getWidth / splitNum
      val numReadPorts = raddr.length
      require(splitNum > 1 && wdata.head.getWidth == dataWidth * splitNum)
      val wdataVec = Wire(Vec(splitNum, Vec(wdata.length, UInt(dataWidth.W))))
      val rdataVec = Wire(Vec(splitNum, Vec(raddr.length, UInt(dataWidth.W))))
      val debugRDataVec: Option[Vec[Vec[UInt]]] = debugReadData.map(x => Wire(Vec(splitNum, Vec(x.length, UInt(dataWidth.W)))))
      val debugAllRDataVec: Option[Vec[Vec[UInt]]] = debugAllRData.map(x => Wire(Vec(splitNum, Vec(x.length, UInt(dataWidth.W)))))
      for (i <- 0 until splitNum) {
        wdataVec(i) := wdata.map(_ ((i + 1) * dataWidth - 1, i * dataWidth))
        Regfile(
          name + s"Part${i}", numEntries, raddr, rfren, rdataVec(i), wen(i), waddr, wdataVec(i),
          hasZero = false, withReset, bankNum = 1, debugReadAddr, debugRDataVec.map(_(i)), debugAllRDataVec.map(_(i))
        )
      }
      for (i <- 0 until rdata.length) {
        rdata(i) := Cat(rdataVec.map(_ (i)).reverse)
      }
      if (debugReadData.nonEmpty) {
        for (i <- 0 until debugReadData.get.length) {
          debugReadData.get(i) := Cat(debugRDataVec.get.map(_ (i)).reverse)
        }
      }
      if (debugAllRData.nonEmpty) {
        for (i <- 0 until debugAllRData.get.length) {
          debugAllRData.get(i) := Cat(debugAllRDataVec.get.map(_(i)).reverse)
        }
      }
    }
  }
}
