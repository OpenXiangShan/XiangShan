/** *************************************************************************************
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
 * ************************************************************************************* */
package xiangshan.mem.mdp

import chisel3._
import chisel3.experimental.ExtModule
import chisel3.util._
import difftest.DifftestModule.createCppExtModule
import utility.{Constantin, GTimer}

/** Simulation events are ordered by cycle and kind in the host, independent of DPI scheduling. */
class MdpOracleEvent(kind: Int, width: Int) extends ExtModule with HasExtModuleInline {
  override def desiredName: String = s"MdpOracleEvent${kind}x$width"
  val clock = IO(Input(Clock()))
  val reset = IO(Input(Reset()))
  val cycle = IO(Input(UInt(64.W)))
  val mode = IO(Input(UInt(64.W)))
  val enable = IO(Input(Vec(width, Bool())))
  val payload = (0 until 7).map(j => IO(Input(Vec(width, UInt(64.W)))).suggestName(s"p$j"))

  private val ports = (0 until width).flatMap { i =>
    Seq(s"input enable_$i") ++ (0 until 7).map(j => s"input [63:0] p${j}_$i")
  }
  private def args(i: Int) = s"cycle, mode, $kind, $i, " + (0 until 7).map(j => s"p${j}_$i").mkString(", ")
  private val calls = (0 until width).map(i => s"if (enable_$i) mdp_oracle_event(${args(i)});").mkString("\n")
  private val cppPorts = (0 until width).map(i => s"uint8_t enable_$i") ++
    (0 until 7).flatMap(j => (0 until width).map(i => s"uint64_t p${j}_$i"))
  createCppExtModule(desiredName,
    s"void $desiredName(uint8_t reset, uint64_t cycle, uint64_t mode, ${cppPorts.mkString(", ")}) { if (!reset) { $calls } }",
    Some("\"mdp_oracle.h\""))
  setInline(s"$desiredName.sv", s"""
    |import "DPI-C" function void mdp_oracle_event(
    | input longint cycle, mode, kind, lane, p0, p1, p2, p3, p4, p5, p6);
    |module $desiredName(input clock, reset, input [63:0] cycle, mode, ${ports.mkString(", ")});
    |always @(negedge clock) if (!reset) begin
    |$calls
    |end
    |endmodule
    |""".stripMargin)
}

class MdpOracleQuery extends ExtModule with HasExtModuleInline {
  val reset = IO(Input(Reset()))
  val valid = IO(Input(Bool()))
  val cycle = IO(Input(UInt(64.W)))
  val mode = IO(Input(UInt(64.W)))
  val seq = IO(Input(UInt(64.W)))
  val sq = IO(Input(UInt(64.W)))
  val result = IO(Output(UInt(64.W)))
  createCppExtModule(desiredName, """
    |void MdpOracleQuery(uint8_t reset, uint8_t valid, uint64_t cycle, uint64_t mode,
    |                    uint64_t seq, uint64_t sq, uint64_t& result) {
    |  result = (!reset && valid) ? mdp_oracle_query(cycle, mode, seq, sq) : 0;
    |}
    |""".stripMargin, Some("\"mdp_oracle.h\""))
  setInline(s"$desiredName.sv", """
    |import "DPI-C" function longint mdp_oracle_query(input longint cycle, mode, seq, sq);
    |module MdpOracleQuery(input reset, valid, input [63:0] cycle, mode, seq, sq, output reg [63:0] result);
    |always @* result = (!reset && valid) ? mdp_oracle_query(cycle, mode, seq, sq) : 0;
    |endmodule
    |""".stripMargin)
}

object MdpOracle {
  def mode: UInt = Constantin.createRecord("MdpOracleMode", 3)

  def event(kind: Int, enable: Seq[Bool], data: Seq[Seq[UInt]], clock: Clock, reset: Reset): Unit = {
    val helper = Module(new MdpOracleEvent(kind, enable.size))
    helper.clock := clock
    helper.reset := reset
    helper.cycle := GTimer()
    helper.mode := mode
    helper.enable := VecInit(enable)
    for (i <- enable.indices; j <- 0 until 7) {
      helper.payload(j)(i) := data(i).lift(j).getOrElse(0.U)
    }
  }
}
