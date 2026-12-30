package top

import chisel3._
import device.MemoryHelper
import _root_.circt.stage.ChiselStage

// Exercise the actual inline MemoryRequestHelper and the same DPI ABI as SimTop.
class RlpDpiSmoke extends Module with MemoryHelper {
  val addr = IO(Input(UInt(64.W)))
  val id = IO(Input(UInt(32.W)))
  val qos = IO(Input(UInt(4.W)))
  val wr = IO(Input(Bool()))
  val valid = IO(Input(Bool()))
  val ready = IO(Output(Bool()))
  val rdAck = readRequest(valid && !wr, addr, id, qos)
  val wrAck = writeRequest(valid && wr, addr, id)
  ready := Mux(wr, wrAck, rdAck)
}

object EmitRlpDpiSmoke extends App {
  ChiselStage.emitSystemVerilogFile(new RlpDpiSmoke, args = args,
    firtoolOpts = Array("-disable-all-randomization"))
}
