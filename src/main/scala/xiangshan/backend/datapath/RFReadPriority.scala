package xiangshan.backend.datapath

import scala.collection.mutable
import xiangshan.backend.BackendParams
import xiangshan.backend.datapath.DataConfig._
import xiangshan.backend.datapath.RdConfig._
import xiangshan.backend.issue.{FpScheduler, IntScheduler}

/** Check the static RF read order used to break ties within one ROB slot.
  * Requests from different slots still use ROB age in [[OldestArbiter]].
  *
  * A uop must win every required read and clear the issue-time WB collision check.
  * In the example below, an arrow points from the preferred EXU to the one it blocks:
  * {{{
  *   RD0: A -> B     RD1: B -> C     issue-time WB0: C -> A
  * }}}
  * If all three orders apply at once, each uop can lose a required grant even though
  * each individual port picks a winner. A read-only graph would miss the WB edge.
  *
  * At elaboration, `constraints` builds the per-port orders, `cyclicComponents` finds
  * mutually reachable EXUs, and `describeCycles` maps a short cycle back to the
  * configured ports and sources. `suggestEdits` can propose a consistent alternative
  * without changing any parameters. This checks static orders, not runtime progress:
  * request enables, retries, and WB starvation handling can change who contends or wins.
  */
private[backend] object RFReadPriority {
  private case class Port(rf: String, index: Int, write: Boolean) {
    /** Use the RF and the physical port number in diagnostics. */
    override def toString: String = s"$rf ${if (write) "WB" else "RD"}$index"
  }

  private case class Request(exu: Int, src: Int, priority: Int) {
    /** Name the source to edit, distinguishing multiple RD sources on one EXU. */
    def source(names: Seq[String]): String = s"${names(exu)} src$src"
  }

  private case class Order(port: Port, before: Request, after: Request) {
    /** Identify parallel edges from different ports that constrain the same EXU pair. */
    def pair: (Int, Int) = before.exu -> after.exu

    /** Show the two contenders and why the port orders them this way. */
    def describe(names: Seq[String]): String = {
      val a = if (port.write) names(before.exu) else before.source(names)
      val b = if (port.write) names(after.exu) else after.source(names)
      val tie = if (before.priority == after.priority) "; equal priority, input order breaks tie" else ""
      s"$port: $a (priority ${before.priority}) before $b (priority ${after.priority})$tie"
    }
  }

  /** Mirror the hardware's per-port sort, including its original input order for ties. */
  private def portInputs(entries: Seq[(Port, Request)]): Seq[(Port, Seq[Request])] =
    entries.groupBy(_._1).toSeq.sortBy { case (port, _) => (port.rf, port.index) }.map { case (port, group) =>
      // For equal priorities the hardware keeps the flattened input order.
      port -> group.map(_._2).sortBy(_.priority)
    }

  /** Any two inputs may contend even when all inputs between them are idle. */
  private def orders(inputs: Seq[(Port, Seq[Request])]): Seq[Order] =
    inputs.flatMap { case (port, requests) =>
      requests.combinations(2).map { pair => Order(port, pair.head, pair.last) }.toSeq
    }

  /** Collect the orders that can interact at issue.
    *
    * Ordinary RD entries count only if the EXU can actually assert the read enable for
    * that source and RF. For example, adding an FpRD entry to an integer-only source
    * must not introduce an edge for a request that the RTL will never make.
    *
    * @return sorted RD inputs, pairwise RD edges, and issue-time WB edges to keep fixed
    */
  private def constraints(params: BackendParams): (Seq[(Port, Seq[Request])], Seq[Order], Seq[Order]) = {
    val exus = params.allExuParams
    val usesIntDataPath = exus.map(_.schdType == IntScheduler())
    val sources = exus.map(_.getRfReadSrcIdx)
    val readCfgs = Seq(params.getRdCfgs[IntRD], params.getRdCfgs[FpRD], params.getRdCfgs[VfRD],
      params.getV0RdCfgs, params.getVlRdCfgs)
    val reads = portInputs(readCfgs.flatMap(_.flatten.zipWithIndex.flatMap { case (srcs, exu) =>
      srcs.zipWithIndex.collect {
        // V0/VL use dedicated inputs. Ordinary sources must be able to assert the RTL read enable.
        case (rd, src) if rd.port >= 0 && (usesIntDataPath(exu) || rd.isInstanceOf[FpRD]) &&
          sources(exu).get(rd.getDataConfig).forall(_.contains(src)) =>
          Port(rd.getDataConfig.name, rd.port, write = false) -> Request(exu, src, rd.priority)
      }
    }))
    for ((port, requests) <- reads) {
      for ((exu, inputs) <- requests.groupBy(_.exu).toSeq.sortBy(_._1)) {
        require(inputs.size == 1, s"[Duplicate RF Read Mapping] ${exus(exu).name} has sources " +
          s"${inputs.map(_.src).sorted.mkString(", ")} on $port. Map them to different read ports.")
      }
      // FltIssuePipe has no physical read-grant retry path.
      val fltReaders = requests.filter(r => exus(r.exu).schdType == FpScheduler())
      require(requests.size == 1 || fltReaders.isEmpty,
        s"[Unsupported RF Read Sharing] $port: ${requests.map(r => exus(r.exu).name).mkString(", ")}; " +
          s"${fltReaders.map(r => exus(r.exu).name).mkString(", ")} cannot retry a denied FP read. " +
          "Give these EXUs dedicated FP read ports.")
    }
    val readOrders = orders(reads)

    // Use the static order of the issue-time WB collision checker, not the final RF writeback order.
    val wbCfgs = params.getAllWbCfgs
    val writes = portInputs(params.pregParams.filterNot(_.isFake).flatMap { preg =>
      RFWBCollideCheckerParams(wbCfgs, preg).filteredCfgs.flatten.zipWithIndex.collect {
        case (wb, exu) if wb.port >= 0 && usesIntDataPath(exu) =>
          Port(wb.dataCfg.name, wb.port, write = true) -> Request(exu, 0, wb.priority)
      }
    })
    val writeOrders = orders(writes)
    val (_, components) = cyclicComponents(exus.size, readOrders ++ writeOrders)
    // Leave a component with no internal RD edge to the WB arbiter's starvation handling.
    // Keep its external edges: a WB order can still be part of a path between RD contenders.
    val wbOnlyComponents = components.map(_.toSet).filterNot { members =>
      readOrders.exists(edge => members(edge.before.exu) && members(edge.after.exu))
    }
    val hardOrders = writeOrders.filterNot { edge =>
      wbOnlyComponents.exists(members => members(edge.before.exu) && members(edge.after.exu))
    }
    (reads, readOrders, hardOrders)
  }

  /** Build a graph with one vertex per EXU; parallel port edges need only one adjacency entry. */
  private def cyclicComponents(size: Int, edges: Seq[Order]): (Vector[Vector[Int]], Vector[Vector[Int]]) = {
    val adjacency = edges.groupMap(_.before.exu)(_.after.exu)
    val next = Vector.tabulate(size)(i => adjacency.getOrElse(i, Seq.empty).distinct.sorted.toVector)
    (next, cyclicComponents(next))
  }

  /** Report one short cycle per component and identify the ports behind each edge. */
  private def describeCycles(
    names: Seq[String],
    edges: Seq[Order],
    next: Vector[Vector[Int]],
    components: Vector[Vector[Int]],
  ): String = {
    val sources = edges.groupBy(_.pair)
    components.map { component =>
      val cycle = shortestCycle(next, component)
      val path = cycle.map(names).mkString(" -> ")
      val ports = cycle.zip(cycle.tail).flatMap { case (a, b) =>
        sources(a -> b).map(e => s"    ${e.describe(names)}")
      }
      (s"  Cycle: $path" +: ports).mkString("\n")
    }.mkString("\n\n")
  }

  /** Collect the numeric constraints for EXU pairs sharing both an RD port and a WB port.
    *
    * Return the WB edge and the two RD inputs in WB order. Unlike a graph edge, this only
    * requires the first RD priority to be less than or equal to the second. At equal priority
    * the actual RD order can still differ from WB because the port breaks ties by input order.
    * This uses the configured Int/FP/VF WB ports, not the filtered issue-time graph above.
    */
  private def writeReadOrders(params: BackendParams, readOrders: Seq[Order]): Seq[(Order, Order)] = {
    val writes = portInputs(params.allExuParams.zipWithIndex.flatMap { case (exu, index) =>
      Seq(exu.getIntWBPort, exu.getFpWBPort, exu.getVfWBPort).flatten.collect {
        case wb if wb.port >= 0 => Port(wb.dataCfg.name, wb.port, write = true) -> Request(index, 0, wb.priority)
      }
    })
    val writesByPair = orders(writes).groupBy(e => Set(e.before.exu, e.after.exu))
    readOrders.filter(e => e.port.rf != V0Data().name && e.port.rf != VlData().name).flatMap { rd =>
      val (a, b) = rd.pair
      writesByPair.getOrElse(Set(a, b), Seq.empty).map { wb =>
        val readInWriteOrder = if (wb.before.exu == a) rd else Order(rd.port, rd.after, rd.before)
        wb -> readInWriteOrder
      }
    }
  }

  /** Validate the configuration as written. A cycle made entirely of retained WB edges
    * cannot be fixed by changing RD priorities. Otherwise, check the combined order and
    * then the numeric WB/RD constraints, which can fail even when the graph is acyclic.
    */
  def check(params: BackendParams): Unit = {
    val (reads, readOrders, hardOrders) = constraints(params)
    val names = params.allExuParams.map(_.name)
    val (wbNext, wbCycles) = cyclicComponents(names.size, hardOrders)
    if (wbCycles.nonEmpty) {
      throw new IllegalArgumentException(s"[Hard WB Conflict]\n${describeCycles(names, hardOrders, wbNext, wbCycles)}\n" +
        "Changing RD priorities alone cannot break this cycle; review the WB port order or mapping.")
    }

    val compatibility = writeReadOrders(params, readOrders)
    val edges = readOrders ++ hardOrders
    val (next, components) = cyclicComponents(names.size, edges)
    if (components.nonEmpty) {
      val suggestion = suggestEdits(names, reads, readOrders, hardOrders, compatibility, components)
      throw new IllegalArgumentException(s"[RF Read Priority Conflict]\n${describeCycles(names, edges, next, components)}\n" +
        suggestion)
    }
    for ((wb, rd) <- compatibility) {
      require(rd.before.priority <= rd.after.priority,
        s"[RF Read/Write Priority Conflict]\n  ${wb.describe(names)}\n" +
          s"  ${rd.port}: ${rd.before.source(names)} has priority ${rd.before.priority}, " +
          s"${rd.after.source(names)} has priority ${rd.after.priority}.\n" +
          s"Set ${rd.before.source(names)}'s RD priority no higher numerically than " +
          s"${rd.after.source(names)}'s priority to match the WB constraint, then rerun the checks.")
    }
  }

  /** Propose one set of manual RD edits for the reported cycles.
    *
    * First keep the issue-time WB edges and the RD edges outside cyclic components.
    * On ports that might be reordered, also keep the RD precedence required by WB if the
    * new priorities are distinct. Try to retain the remaining original RD orders without
    * closing a cycle. Then use a topological order to number the inputs on changed ports.
    * The result is a diagnostic, not a replacement configuration or a minimal set of edits.
    */
  private def suggestEdits(
    names: Seq[String],
    reads: Seq[(Port, Seq[Request])],
    readOrders: Seq[Order],
    hardOrders: Seq[Order],
    compatibility: Seq[(Order, Order)],
    components: Vector[Vector[Int]],
  ): String = {
    val componentOf = names.indices.toArray
    components.foreach(vertices => vertices.foreach(exu => componentOf(exu) = vertices.head))
    val (conflicting, fixed) = readOrders.partition { edge =>
      val (a, b) = edge.pair
      componentOf(a) == componentOf(b)
    }
    val affectedPorts = conflicting.map(_.port).toSet
    // With distinct RD priorities on an edited port, each WB/RD numeric constraint requires the same RD order.
    val mandatory = hardOrders ++ fixed ++ compatibility.collect {
      case (_, rd) if affectedPorts(rd.port) => rd
    }
    val (mandatoryNext, mandatoryCycles) = cyclicComponents(names.size, mandatory)
    if (mandatoryCycles.nonEmpty) {
      // shortcut: this suggestion uses distinct priorities; extend it if configurations need equal-priority ties.
      return "No suggestion using distinct RD priorities could preserve these required orders:\n" +
        describeCycles(names, mandatory, mandatoryNext, mandatoryCycles) +
        "\nReview the listed RD/WB mappings or priority ties, then rerun the checks."
    }
    val next = mandatoryNext.map(edges => mutable.BitSet.fromSpecific(edges))

    /** Preserve an original RD order only when it does not close another cycle. */
    def keepIfAcyclic(before: Int, after: Int): Unit = {
      val seen = mutable.BitSet.empty
      // Search from the proposed successor back toward its proposed predecessor.
      def reachesBefore(v: Int): Boolean = v == before || (seen.add(v) && next(v).exists(reachesBefore))
      if (!reachesBefore(after)) next(before).add(after)
    }

    // shortcut: preserve explicit orders greedily; optimize the edit count only if needed.
    conflicting.sortBy(e => e.before.priority == e.after.priority).foreach { edge =>
      keepIfAcyclic(edge.before.exu, edge.after.exu)
    }

    // Assign an EXU rank from the remaining acyclic graph. When several EXUs have no
    // predecessors left, pick by EXU index so the suggested edits are reproducible.
    val indegree = Array.fill(names.size)(0)
    next.foreach(_.foreach(v => indegree(v) += 1))
    val roots = mutable.BitSet.fromSpecific(names.indices.filter(indegree(_) == 0))
    val rank = new Array[Int](names.size)
    for (i <- names.indices) {
      val exu = roots.head
      roots -= exu
      rank(exu) = i
      for (v <- next(exu)) {
        indegree(v) -= 1
        if (indegree(v) == 0) roots += v
      }
    }

    // Skip ports whose order is unchanged. For a reordered port, print the changed
    // priorities together so the user can apply the new order as a set.
    val edits = reads.flatMap { case (port, original) =>
      val reordered = original.sortBy(r => rank(r.exu))
      if (reordered == original) Seq.empty
      else reordered.zipWithIndex.collect {
        case (r, priority) if r.priority != priority =>
          s"  $port: ${r.source(names)}, priority ${r.priority} -> $priority"
      }
    }
    ("Suggested manual RD priority changes (apply together, then rerun the checks):" +: edits).mkString("\n")
  }

  /** Find cyclic strongly connected components with Tarjan's algorithm.
    *
    * `index` records DFS discovery order; `low` tracks how far back a vertex can reach
    * on the active stack. When the search closes a component, keep it only if it has
    * multiple vertices: duplicate EXU sources on one port are rejected before building
    * the graph, so there are no self-edges to report here.
    */
  private def cyclicComponents(next: Vector[Vector[Int]]): Vector[Vector[Int]] = {
    val index = Array.fill(next.size)(-1)
    val low = new Array[Int](next.size)
    val onStack = Array.fill(next.size)(false)
    val stack = mutable.Stack.empty[Int]
    val result = Vector.newBuilder[Vector[Int]]
    var count = 0

    // Track the earliest stack entry each vertex can reach; a root closes one component.
    def visit(v: Int): Unit = {
      index(v) = count
      low(v) = count
      count += 1
      stack.push(v)
      onStack(v) = true
      for (w <- next(v)) {
        if (index(w) == -1) {
          visit(w)
          low(v) = math.min(low(v), low(w))
        } else if (onStack(w)) low(v) = math.min(low(v), index(w))
      }
      if (low(v) == index(v)) {
        val component = Vector.newBuilder[Int]
        var w = -1
        while (w != v) {
          w = stack.pop()
          onStack(w) = false
          component += w
        }
        val vertices = component.result()
        if (vertices.size > 1) result += vertices.sorted
      }
    }

    for (v <- next.indices if index(v) == -1) visit(v)
    result.result().sortBy(_.head)
  }

  /** Use breadth-first search from each member to find the shortest cycle to display. */
  private def shortestCycle(next: Vector[Vector[Int]], component: Vector[Int]): Vector[Int] = {
    val members = component.toSet
    // Find the shortest path back to start without leaving this component.
    def from(start: Int): Vector[Int] = {
      val seen = mutable.Set(start)
      val paths = mutable.Queue(Vector(start))
      while (paths.nonEmpty) {
        val path = paths.dequeue()
        val successors = next(path.last)
        if (successors.contains(start)) return path :+ start
        successors.filter(members).foreach { v => if (seen.add(v)) paths.enqueue(path :+ v) }
      }
      throw new IllegalStateException("No cycle in a nontrivial strongly connected component")
    }
    component.iterator.map(from).minBy(_.size)
  }
}
