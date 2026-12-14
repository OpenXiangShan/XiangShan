/***************************************************************************************
  * Copyright (c) 2020-2021 Institute of Computing Technology, Chinese Academy of Sciences
  * Copyright (c) 2020-2021 Peng Cheng Laboratory
  *
  * XiangShan is licensed under Mulan PSL v2.
  ***************************************************************************************/

package xiangshan

import chisel3._
import chisel3.util._
import freechips.rocketchip.diplomacy._
import freechips.rocketchip.tilelink._
import freechips.rocketchip.util.{BundleField, SeqBoolBitwiseOps, UIntIsOneOf}
import org.chipsalliance.cde.config.Parameters
import utility.{MemReqSource, ReqSourceKey, XSPerfAccumulate}
import xscache.common.{AliasKey, PrefetchKey}
import xscache.coupledL2.{IsKeywordKey, MemBackTypeMM, MemPageTypeNC, PCKey, SpecMissPreview, VaddrKey}
import xiangshan.cache.SpecMissFabricIO

/**
  * The private L1-to-L2 TileLink fabric.
  *
  * Ordinary A travels through the crossbar. Each idle slice can enqueue a tentative
  * Acquire in its A queue. A directly connected CoupledL2 can accept it one cycle
  * before confirmation and discard a canceled transfer in S2.
  *
  * The nexus keeps all protocol duties of TLXbar (global source IDs, B/D return routing,
  * C/E arbitration and multi-beat locking). Each downstream port (one per L2 slice) has
  * its own buffers, placed after arbitration on A/C/E and before return routing on B/D,
  * matching a downstream TLBuffer while removing the former per-DCache-client TLBuffer.
  */
class CustomL1L2Fabric(
  policy: TLArbiter.Policy = TLArbiter.roundRobin,
  a: BufferParams = BufferParams.default,
  b: BufferParams = BufferParams.default,
  c: BufferParams = BufferParams.default,
  d: BufferParams = BufferParams.default,
  e: BufferParams = BufferParams.default,
  specChannels: Int = 0,
  specOwners: Int = 0,
  specBlockBytes: Int = 0,
  previewAtL2: Boolean = false
)(implicit p: Parameters) extends LazyModule {

  require(specChannels == 0 || (specOwners > 0 && specBlockBytes > 0 && a.depth >= 2))
  require(!previewAtL2 || specChannels > 0)
  val specSink = Option.when(specChannels > 0)(
    BundleBridgeSink[SpecMissFabricIO](Some(() => new SpecMissFabricIO))
  )

  val node = new TLNexusNode(
    clientFn = { ports =>
      require(ports.nonEmpty, "CustomL1L2Fabric requires at least one upstream client")
      ports.head.v1copy(
        echoFields = BundleField.union(ports.flatMap(_.echoFields)),
        requestFields = BundleField.union(ports.flatMap(_.requestFields)),
        responseKeys = ports.flatMap(_.responseKeys).distinct,
        minLatency = ports.map(_.minLatency).min + b.latency + c.latency,
        clients = (TLXbar.mapInputIds(ports) zip ports).flatMap { case (range, port) =>
          port.clients.map { client =>
            client.v1copy(sourceId = client.sourceId.shift(range.start))
          }
        }
      )
    },
    managerFn = { ports =>
      require(ports.nonEmpty, "CustomL1L2Fabric requires at least one downstream manager port")
      // BankBinder partitions the L2 address space before it propagates through
      // CoupledL2. Routing is unicast, never broadcast to overlapping slice ports.
      val portAddresses = ports.map(_.managers.flatMap(_.address))
      for (i <- ports.indices; j <- 0 until i) {
        require(!portAddresses(i).exists(a => portAddresses(j).exists(a.overlaps)),
          s"CustomL1L2Fabric downstream ports $j and $i have overlapping address sets")
      }
      val fifoIdFactory = TLXbar.relabeler()
      ports.head.v1copy(
        responseFields = BundleField.union(ports.flatMap(_.responseFields)),
        requestKeys = ports.flatMap(_.requestKeys).distinct,
        minLatency = ports.map(_.minLatency).min + a.latency + d.latency,
        endSinkId = TLXbar.mapOutputIds(ports).map(_.end).max,
        managers = ports.flatMap { port =>
          require(port.beatBytes == ports.head.beatBytes,
            s"CustomL1L2Fabric data widths do not match: ${port.beatBytes}B vs ${ports.head.beatBytes}B")
          val fifoIdMapper = fifoIdFactory()
          port.managers.map { manager =>
            manager.v1copy(fifoId = manager.fifoId.map(fifoIdMapper))
          }
        }
      )
    }
  ) {
    // This fabric contains real channel queues and must never collapse to a wire.
    override def circuitIdentity: Boolean = false
  }

  lazy val module = new FabricImp

  class FabricImp extends LazyModuleImp(CustomL1L2Fabric.this) {
    require(node.out.nonEmpty, "CustomL1L2Fabric requires at least one downstream connection")
    val specPreview = Option.when(previewAtL2)(IO(Output(Vec(node.out.size, new SpecMissPreview))))

    val arbitrationOutputs = node.out.map { case (downstream, downstreamEdge) =>
      (Wire(TLBundle(downstream.params)), downstreamEdge)
    }

    // Reuse the protocol-complete TileLink routing primitive, but do not instantiate a
    // TLXbar LazyModule. Buffering and the module boundary are owned by this fabric.
    // Pass every slice to the circuit so A/C use address routing and E uses the global
    // sink namespace. B/D are arbitrated back to each originating client by source ID.
    TLXbar.circuit(policy, node.in, arbitrationOutputs)
    val slices = node.out.zip(arbitrationOutputs)
    slices.foreach { case ((downstream, _), (arbitrationOut, _)) =>
      if (specChannels == 0) downstream.a <> a(arbitrationOut.a)
      arbitrationOut.b <> b(downstream.b)
      downstream.c <> c(arbitrationOut.c)
      arbitrationOut.d <> d(downstream.d)
      downstream.e <> e(arbitrationOut.e)
    }

    specSink.foreach { sink =>
      val spec = sink.bundle
      val dcacheInputs = (0 until specChannels).map { ch =>
        val name = if (ch == 0) "dcache" else s"dcache_ch$ch"
        val index = node.in.indexWhere { case (_, edge) => edge.client.clients.exists(_.name == name) }
        require(index >= 0, s"SpecMiss DCache client $name is not connected to fabric")
        index
      }
      require(dcacheInputs.distinct.size == specChannels)

      // A bypassed Acquire uses the same global source as an A from its DCache channel.
      val inputRanges = TLXbar.mapInputIds(node.in.map(_._2.client))
      val sourceBases = dcacheInputs.map(i => inputRanges(i).start.U)
      val channelVisibility = dcacheInputs.map(i => node.in(i)._2.client.clients.flatMap(_.visibility))
      val bankAddresses = node.out.map(_._2.manager.managers.flatMap(_.address))

      // Match TLXbar's per-input decode. A client that sees only part of the banks
      // can route on fewer address bits than a candidate with a global address.
      def bankHits(address: UInt, banks: Seq[Seq[AddressSet]]): UInt = {
        val mask = AddressDecoder(banks)
        VecInit(banks.map { addresses =>
          val routes = AddressSet.unify(addresses.map(_.widen(~mask)).distinct)
          routes.map(_.contains(address)).foldLeft(false.B)(_ || _)
        }).asUInt
      }
      val ordinaryBanks = node.in.map { case (in, edge) =>
        val visibility = edge.client.clients.flatMap(_.visibility)
        val banks = bankAddresses.map { addresses =>
          if (visibility.exists(region => addresses.exists(region.overlaps))) addresses else Nil
        }
        in.a.valid -> bankHits(edge.address(in.a.bits), banks)
      }
      val candidateBanks = spec.candidate.map(req => bankHits(req.bits.paddr, bankAddresses))
      val readyBySlice = Wire(Vec(slices.size, Vec(specOwners, Bool())))

      slices.zipWithIndex.foreach { case (((downstream, edge), (arbitrationOut, _)), slice) =>
        val ordinary = arbitrationOut.a
        val buffer = Module(new SpecMissABuffer(chiselTypeOf(ordinary.bits), a.depth, earlyA = previewAtL2))
        ordinary.ready := buffer.io.enq.ready
        // A bubble between beats of an ordinary Put still belongs to that Put.
        val first = edge.first(ordinary)
        val idle = !ordinary.valid && first
        val specReady = idle && buffer.io.enq.ready

        val addresses = bankAddresses(slice)
        val channels = channelVisibility.indices.filter { ch =>
          channelVisibility(ch).exists(region => addresses.exists(region.overlaps))
        }
        val targets = spec.candidate.zip(candidateBanks).map { case (req, banks) =>
          banks(slice) && req.bits.channel.isOneOf(channels.map(_.U))
        }
        val valids = VecInit(spec.candidate.zip(targets).map { case (req, hit) => req.valid && hit }).asUInt
        val permits = TLArbiter.roundRobin(specOwners, valids, specReady)
        val winner = (permits & valids).asBools
        val request = Mux1H(winner, spec.candidate.map(_.bits))
        // An address-partitioned slice has a constant DCache source prefix.
        val sourceBase = if (channels.size == 1) sourceBases(channels.head) else {
          Mux1H(dcacheInputs.indices.map(ch => request.channel === ch.U), sourceBases)
        }

        val specA = Wire(chiselTypeOf(ordinary.bits))
        specA := 0.U.asTypeOf(specA)
        specA.opcode := TLMessages.AcquireBlock
        specA.param := request.grow
        specA.size := log2Ceil(specBlockBytes).U
        specA.source := request.id | sourceBase
        specA.address := request.paddr
        specA.mask := Fill(specA.mask.getWidth, 1.U(1.W))
        specA.user.lift(AliasKey).foreach(_ := request.alias)
        specA.user.lift(VaddrKey).foreach(_ := request.vaddr >> log2Ceil(specBlockBytes))
        specA.user.lift(PCKey).foreach(_ := request.pc)
        specA.user.lift(PrefetchKey).foreach(_ := request.prefetch)
        specA.user.lift(ReqSourceKey).foreach(_ := MemReqSource.CPULoadData.id.U)
        specA.user.lift(MemBackTypeMM).foreach(_ := true.B)
        specA.user.lift(MemPageTypeNC).foreach(_ := false.B)
        specA.echo.lift(IsKeywordKey).foreach(_ := false.B)

        buffer.io.enq.valid := ordinary.valid || (idle && valids.orR)
        buffer.io.enq.bits.data := Mux(ordinary.valid, ordinary.bits, specA)
        buffer.io.enq.bits.speculative := !ordinary.valid
        // Route the registered decision using the lane that actually enqueued in this bank.
        val accepted = Mux(buffer.io.enq.fire && !ordinary.valid, valids & permits, 0.U(specOwners.W))
        val ownerS2 = RegNext(RegNext(accepted, 0.U), 0.U)
        val decision = Mux1H(spec.resolve.zipWithIndex.map { case (result, w) => ownerS2(w) -> result })
        assert(decision.valid === ownerS2.orR)

        // A pending A that fired at T+1 is in L2 S2 when its decision arrives at T+2.
        val sentPending = RegNext(buffer.io.deq.fire && buffer.io.pending, false.B)
        assert(!sentPending || decision.valid)
        buffer.io.decision.valid := decision.valid && !sentPending
        buffer.io.decision.bits := decision.bits
        specPreview.foreach { banks =>
          banks(slice).pending := buffer.io.pending
          banks(slice).commit := sentPending && decision.bits
        }
        for (w <- 0 until specOwners) {
          readyBySlice(slice)(w) := first && buffer.io.enq.ready && targets(w) && permits(w)
        }
        downstream.a <> buffer.io.deq
        XSPerfAccumulate(s"specmiss_a_fire_$slice", buffer.io.deq.fire && buffer.io.deq_speculative)
      }

      val ordinaryValid = VecInit(arbitrationOutputs.map(_._1.a.valid)).asUInt
      for (w <- 0 until specOwners) {
        val request = spec.candidate(w)
        val ready = VecInit(readyBySlice.map(_(w))).asUInt
        // On a first beat any ordinary request to this bank takes priority.
        // Check that conflict in parallel with the candidate grant and slot lookup.
        val conflict = ordinaryBanks.map { case (valid, banks) =>
          valid && (banks & candidateBanks(w)).orR
        }.orR
        request.ready := ready.orR && !conflict
        assert(request.ready === (ready & ~ordinaryValid).orR)
        when(request.valid) {
          assert(request.bits.channel < specChannels.U)
          assert(PopCount(ready) <= 1.U, "SpecMiss candidate may reserve at most one slice")
        }
      }
    }
  }
}
