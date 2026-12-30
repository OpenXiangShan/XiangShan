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

package cache

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import freechips.rocketchip.amba.axi4._
import freechips.rocketchip.diplomacy.{AddressSet, IdRange, LazyModule, LazyModuleImp, TransferSizes}
import freechips.rocketchip.util.{BundleField, BundleMap, ControlKey}
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec

private[cache] object AxiOptionalFields {
  val responseDefault = 0xa5
  val echoDefault = 0x3c

  case object ResponseKey extends ControlKey[UInt]("optionalResponse")
  case class ResponseField() extends BundleField[UInt](
    ResponseKey, Output(UInt(8.W)), x => x := responseDefault.U(8.W)
  )

  case object EchoKey extends ControlKey[UInt]("optionalEcho")
  case class EchoField() extends BundleField[UInt](
    EchoKey, Output(UInt(8.W)), x => x := echoDefault.U(8.W)
  )
}

private[cache] class AxiOptionalFieldsIO(
  keyedParams: AXI4BundleParameters,
  plainParams: AXI4BundleParameters,
  suppliedParams: AXI4BundleParameters,
  missingParams: AXI4BundleParameters
) extends Bundle {
  val keyed = Flipped(new AXI4Bundle(keyedParams))
  val plain = Flipped(new AXI4Bundle(plainParams))
  val supplied = new AXI4Bundle(suppliedParams)
  val missing = new AXI4Bundle(missingParams)
}

private[cache] class AxiOptionalFieldsHarness(implicit p: Parameters) extends LazyModule {
  import AxiOptionalFields._

  val keyed = AXI4MasterNode(Seq(AXI4MasterPortParameters(
    masters = Seq(AXI4MasterParameters("keyed", IdRange(0, 4), aligned = true, maxFlight = Some(1))),
    echoFields = Seq(EchoField()),
    responseKeys = Seq(ResponseKey)
  )))
  val plain = AXI4MasterNode(Seq(AXI4MasterPortParameters(
    masters = Seq(AXI4MasterParameters("plain", IdRange(0, 4), aligned = true, maxFlight = Some(1)))
  )))
  val bus = LazyModule(new AXI4Xbar)
  val supplied = AXI4SlaveNode(Seq(AXI4SlavePortParameters(
    slaves = Seq(AXI4SlaveParameters(
      address = Seq(AddressSet(0x1000L, 0xfffL)),
      supportsRead = TransferSizes(1, 8),
      supportsWrite = TransferSizes(1, 8)
    )),
    beatBytes = 8,
    responseFields = Seq(ResponseField())
  )))
  val missing = AXI4SlaveNode(Seq(AXI4SlavePortParameters(
    slaves = Seq(AXI4SlaveParameters(
      address = Seq(AddressSet(0x2000L, 0xfffL)),
      supportsRead = TransferSizes(1, 8),
      supportsWrite = TransferSizes(1, 8)
    )),
    beatBytes = 8
  )))
  bus.node := keyed
  bus.node := plain
  supplied := bus.node
  missing := bus.node

  override lazy val module = new AxiOptionalFieldsHarnessImp(this)
}

private[cache] class AxiOptionalFieldsHarnessImp(outer: AxiOptionalFieldsHarness) extends LazyModuleImp(outer) {
  import AxiOptionalFields._

  private val (keyedPort, _) = outer.keyed.out.head
  private val (plainPort, _) = outer.plain.out.head
  private val (suppliedPort, _) = outer.supplied.in.head
  private val (missingPort, _) = outer.missing.in.head

  for ((port, hasFields) <- Seq((keyedPort, true), (plainPort, false))) {
    Seq(port.b.bits.user, port.r.bits.user).foreach { user =>
      require(user.lift(ResponseKey).isDefined == hasFields)
    }
    Seq(port.aw.bits.echo, port.ar.bits.echo, port.b.bits.echo, port.r.bits.echo).foreach { echo =>
      require(echo.lift(EchoKey).isDefined == hasFields)
    }
  }
  for ((port, hasResponse) <- Seq((suppliedPort, true), (missingPort, false))) {
    Seq(port.b.bits.user, port.r.bits.user).foreach { user =>
      require(user.lift(ResponseKey).isDefined == hasResponse)
    }
    // Echo is the union of master echo fields, even on requests originating at the plain master.
    Seq(port.aw.bits.echo, port.ar.bits.echo, port.b.bits.echo, port.r.bits.echo).foreach { echo =>
      require(echo.lift(EchoKey).isDefined)
    }
  }

  val io = IO(new AxiOptionalFieldsIO(keyedPort.params, plainPort.params, suppliedPort.params, missingPort.params))
  keyedPort <> io.keyed
  plainPort <> io.plain
  io.supplied <> suppliedPort
  io.missing <> missingPort
}

class AxiOptionalFieldsTest extends AnyFlatSpec with ChiselSim {
  import AxiOptionalFields._

  private def driveAddress(bits: AXI4BundleA, address: BigInt, id: Int, echo: Int): Unit = {
    bits.id.poke(id.U)
    bits.addr.poke(address.U)
    bits.len.poke(0.U)
    bits.size.poke(3.U)
    bits.burst.poke(1.U)
    bits.lock.poke(0.U)
    bits.cache.poke(0.U)
    bits.prot.poke(0.U)
    bits.qos.poke(0.U)
    bits.echo.lift(EchoKey).foreach(_.poke(echo.U(8.W)))
  }

  private def idleMaster(port: AXI4Bundle): Unit = {
    port.aw.valid.poke(false.B)
    port.w.valid.poke(false.B)
    port.ar.valid.poke(false.B)
    port.b.ready.poke(false.B)
    port.r.ready.poke(false.B)
    driveAddress(port.aw.bits, 0, 0, 0)
    driveAddress(port.ar.bits, 0, 0, 0)
    port.w.bits.data.poke(0.U)
    port.w.bits.strb.poke(0.U)
    port.w.bits.last.poke(true.B)
  }

  private def idleSink(port: AXI4Bundle): Unit = {
    port.aw.ready.poke(true.B)
    port.w.ready.poke(true.B)
    port.ar.ready.poke(true.B)
    port.b.valid.poke(false.B)
    port.b.bits.id.poke(0.U)
    port.b.bits.resp.poke(0.U)
    port.b.bits.user.lift(ResponseKey).foreach(_.poke(0.U))
    port.b.bits.echo(EchoKey).poke(0.U)
    port.r.valid.poke(false.B)
    port.r.bits.id.poke(0.U)
    port.r.bits.data.poke(0.U)
    port.r.bits.resp.poke(0.U)
    port.r.bits.last.poke(true.B)
    port.r.bits.user.lift(ResponseKey).foreach(_.poke(0.U))
    port.r.bits.echo(EchoKey).poke(0.U)
  }

  private def expectOptionalResponse(
    user: BundleMap,
    echo: BundleMap,
    keyed: Boolean,
    expectedResponse: Int,
    expectedEcho: BigInt
  ): Unit = {
    if (keyed) {
      user(ResponseKey).expect(expectedResponse.U(8.W))
      echo(EchoKey).expect(expectedEcho.U(8.W))
    } else {
      assert(user.lift(ResponseKey).isEmpty)
      assert(echo.lift(EchoKey).isEmpty)
    }
  }

  behavior of "AXI4Xbar heterogeneous response and echo fields"

  it should "preserve supplied fields, apply nonzero defaults, and route manually echoed B/R with restored IDs" in {
    implicit val p: Parameters = Parameters.empty
    simulate(LazyModule(new AxiOptionalFieldsHarness).module) { d =>
      val masters = Seq(d.io.keyed, d.io.plain)
      val sinks = Seq(d.io.supplied, d.io.missing)
      masters.foreach(idleMaster)
      sinks.foreach(idleSink)
      d.clock.step()

      def waitUntil(clue: String)(condition: => Boolean): Unit = {
        var cycles = 0
        while (!condition && cycles < 32) {
          d.clock.step()
          cycles += 1
        }
        assert(condition, s"Timed out waiting for $clue")
      }

      def write(masterIndex: Int, sinkIndex: Int): BigInt = {
        val master = masters(masterIndex)
        val otherMaster = masters(1 - masterIndex)
        val sink = sinks(sinkIndex)
        val otherSink = sinks(1 - sinkIndex)
        val keyed = masterIndex == 0
        val address = BigInt(0x1000L * (sinkIndex + 1) + 0x40)
        val sentEcho = 0x90 + sinkIndex
        val expectedEcho = if (keyed) sentEcho else echoDefault
        val suppliedResponse = 0x50 + masterIndex
        val expectedResponse = if (sinkIndex == 0) suppliedResponse else responseDefault
        val data = BigInt("fedcba9876543210", 16) + masterIndex

        driveAddress(master.aw.bits, address, 3, sentEcho)
        master.aw.valid.poke(true.B)
        waitUntil("AW acceptance")(master.aw.ready.peek().litToBoolean)
        sink.aw.valid.expect(true.B)
        otherSink.aw.valid.expect(false.B)
        sink.aw.bits.addr.expect(address.U)
        sink.aw.bits.len.expect(0.U)
        sink.aw.bits.echo(EchoKey).expect(expectedEcho.U(8.W))
        val capturedId = sink.aw.bits.id.peek().litValue
        val capturedEcho = sink.aw.bits.echo(EchoKey).peek().litValue
        assert((capturedId & BigInt(3)) == BigInt(3))
        d.clock.step()
        master.aw.valid.poke(false.B)

        master.w.bits.data.poke(data.U)
        master.w.bits.strb.poke(0xff.U)
        master.w.valid.poke(true.B)
        waitUntil("W acceptance")(master.w.ready.peek().litToBoolean)
        sink.w.valid.expect(true.B)
        otherSink.w.valid.expect(false.B)
        sink.w.bits.data.expect(data.U)
        sink.w.bits.strb.expect(0xff.U)
        sink.w.bits.last.expect(true.B)
        d.clock.step()
        master.w.valid.poke(false.B)

        // The testbench sink returns what it captured; the Xbar does not store echo state.
        sink.b.bits.id.poke(capturedId.U)
        sink.b.bits.echo(EchoKey).poke(capturedEcho.U(8.W))
        sink.b.bits.user.lift(ResponseKey).foreach(_.poke(suppliedResponse.U(8.W)))
        sink.b.valid.poke(true.B)
        waitUntil("B routing")(master.b.valid.peek().litToBoolean)
        def checkB(): Unit = {
          master.b.valid.expect(true.B)
          otherMaster.b.valid.expect(false.B)
          master.b.bits.id.expect(3.U)
          master.b.bits.resp.expect(0.U)
          expectOptionalResponse(master.b.bits.user, master.b.bits.echo, keyed, expectedResponse, capturedEcho)
        }
        checkB()
        sink.b.ready.expect(false.B)
        d.clock.step(2)
        checkB()
        master.b.ready.poke(true.B)
        waitUntil("B acceptance")(sink.b.ready.peek().litToBoolean)
        checkB()
        d.clock.step()
        sink.b.valid.poke(false.B)
        master.b.ready.poke(false.B)
        master.b.valid.expect(false.B)
        capturedId
      }

      def read(masterIndex: Int, sinkIndex: Int): BigInt = {
        val master = masters(masterIndex)
        val otherMaster = masters(1 - masterIndex)
        val sink = sinks(sinkIndex)
        val otherSink = sinks(1 - sinkIndex)
        val keyed = masterIndex == 0
        val address = BigInt(0x1000L * (sinkIndex + 1) + 0x80)
        val sentEcho = 0xd0 + sinkIndex
        val expectedEcho = if (keyed) sentEcho else echoDefault
        val suppliedResponse = 0x70 + masterIndex
        val expectedResponse = if (sinkIndex == 0) suppliedResponse else responseDefault
        val data = BigInt("0123456789abcdef", 16) + sinkIndex

        driveAddress(master.ar.bits, address, 2, sentEcho)
        master.ar.valid.poke(true.B)
        waitUntil("AR acceptance")(master.ar.ready.peek().litToBoolean)
        sink.ar.valid.expect(true.B)
        otherSink.ar.valid.expect(false.B)
        sink.ar.bits.addr.expect(address.U)
        sink.ar.bits.len.expect(0.U)
        sink.ar.bits.echo(EchoKey).expect(expectedEcho.U(8.W))
        val capturedId = sink.ar.bits.id.peek().litValue
        val capturedEcho = sink.ar.bits.echo(EchoKey).peek().litValue
        assert((capturedId & BigInt(3)) == BigInt(2))
        d.clock.step()
        master.ar.valid.poke(false.B)

        sink.r.bits.id.poke(capturedId.U)
        sink.r.bits.data.poke(data.U)
        sink.r.bits.echo(EchoKey).poke(capturedEcho.U(8.W))
        sink.r.bits.user.lift(ResponseKey).foreach(_.poke(suppliedResponse.U(8.W)))
        sink.r.valid.poke(true.B)
        waitUntil("R routing")(master.r.valid.peek().litToBoolean)
        def checkR(): Unit = {
          master.r.valid.expect(true.B)
          otherMaster.r.valid.expect(false.B)
          master.r.bits.id.expect(2.U)
          master.r.bits.data.expect(data.U)
          master.r.bits.resp.expect(0.U)
          master.r.bits.last.expect(true.B)
          expectOptionalResponse(master.r.bits.user, master.r.bits.echo, keyed, expectedResponse, capturedEcho)
        }
        checkR()
        sink.r.ready.expect(false.B)
        d.clock.step(2)
        checkR()
        master.r.ready.poke(true.B)
        waitUntil("R acceptance")(sink.r.ready.peek().litToBoolean)
        checkR()
        d.clock.step()
        sink.r.valid.poke(false.B)
        master.r.ready.poke(false.B)
        master.r.valid.expect(false.B)
        capturedId
      }

      // Exercise both masters against both sinks, including the same local ID at different masters.
      for (sinkIndex <- sinks.indices) {
        val writeIds = masters.indices.map { masterIndex =>
          withClue(s"write master=$masterIndex sink=$sinkIndex: ") { write(masterIndex, sinkIndex) }
        }
        assert(writeIds.toSet == Set(BigInt(3), BigInt(7)), "AW IDs must identify distinct master ranges")
        val readIds = masters.indices.map { masterIndex =>
          withClue(s"read master=$masterIndex sink=$sinkIndex: ") { read(masterIndex, sinkIndex) }
        }
        assert(readIds.toSet == Set(BigInt(2), BigInt(6)), "AR IDs must identify distinct master ranges")
      }
    }
  }
}
