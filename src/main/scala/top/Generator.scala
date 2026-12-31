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

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import scala.jdk.CollectionConverters._
import scala.util.Using

import circt.stage._
import chisel3.stage.ChiselGeneratorAnnotation

object Generator {
  def execute(args: Array[String], mod: => chisel3.RawModule, firtoolOpts: Array[String]) = {
    val annotations = firtoolOpts.map(FirtoolOption.apply).toSeq
    var topName: Option[String] = None
    val result = (new XiangShanStage).execute(
      args,
      ChiselGeneratorAnnotation(() => {
        val m = mod
        topName = Some(m.name)
        m
      }) +: annotations,
    )
    val targetDir = args.sliding(2)
      .collectFirst { case Array("--target-dir" | "-td", dir) => Paths.get(dir) }
      .getOrElse(Paths.get("."))
    topName.foreach(emitLayerFilelists(targetDir, _))
    result
  }

  private val BindPattern = """(?m)^\s*bind\s+""".r

  /**
   * Generate layer-aware filelists from firtool's `filelist.f`:
   * - Prunes empty extracted layer directories (0 module files and 0 `bind` statements, e.g. disabled
   *   `ChiselDB`/`Perf`/`Log`/`assume`/`cover`) so no empty `layers-*.sv` stubs remain.
   * - `rtl.f`: base synthesis RTL only (excludes `verification/` and simulation top `<prefix>SimTop`).
   * - `verification/define.sv`: macro-gated include wrapper (`LAYER_ALL` / `LAYER_<NAME>`) for `topName`.
   * - `sim.f`: self-contained simulation filelist (`+incdir+` + `filelist.f` + `verification/define.sv`).
   * - Removes raw `filelist.f` after generating `rtl.f` and `sim.f` to prevent accidental misuse.
   * When no extracted layers exist for `topName`, `sim.f` mirrors `filelist.f` and `verification/define.sv` is removed.
   */
  private def pruneEmptyLayerDirs(dir: Path): Boolean = {
    if (!Files.isDirectory(dir)) return false
    val children = Using.resource(Files.list(dir))(_.iterator().asScala.toSeq)
    val (subDirs, files) = children.partition(Files.isDirectory(_))
    val keptSubDirs = subDirs.count(pruneEmptyLayerDirs)
    val hasModules = files.exists { p =>
      val name = p.getFileName.toString
      !(name.startsWith("layers-") && name.endsWith(".sv"))
    }
    val hasBinds = !hasModules && keptSubDirs == 0 && files.exists { p =>
      BindPattern.findFirstIn(Files.readString(p, StandardCharsets.UTF_8)).isDefined
    }
    if (keptSubDirs > 0 || hasModules || hasBinds) {
      true
    } else {
      files.foreach(Files.deleteIfExists)
      Files.deleteIfExists(dir)
      false
    }
  }

  private def emitLayerFilelists(targetDir: Path, topName: String): Unit = {
    val filelistPath = targetDir.resolve("filelist.f")
    if (!Files.isRegularFile(filelistPath)) return

    val allFiles = Files.readAllLines(filelistPath, StandardCharsets.UTF_8).asScala.toSeq.map(_.trim).filter(_.nonEmpty)
    val rtlFiles = allFiles.filterNot { f =>
      val clean = f.stripPrefix("./")
      clean.startsWith("verification/") ||
        (topName.endsWith("SimTop") && (clean == s"$topName.sv" || clean == s"$topName.v"))
    }
    Files.write(targetDir.resolve("rtl.f"), rtlFiles.asJava, StandardCharsets.UTF_8)

    val verifDir = targetDir.resolve("verification")
    val ctrlPath = verifDir.resolve("define.sv")
    Files.deleteIfExists(ctrlPath)
    val prefix = s"layers-$topName-"
    val hasExtractedLayers = allFiles.exists(_.stripPrefix("./").startsWith("verification/"))
    if (hasExtractedLayers) pruneEmptyLayerDirs(verifDir)
    val (incDirs, layerFiles) = if (hasExtractedLayers && Files.isDirectory(verifDir)) {
      Using.resource(Files.walk(verifDir)) { s =>
        val ps = s.iterator().asScala.toSeq
        (
          ps.filter(Files.isDirectory(_)).map(targetDir.relativize(_).toString).sorted,
          ps.filter(Files.isRegularFile(_)).map(_.getFileName.toString).filter(f => f.startsWith(prefix) && f.endsWith(".sv")).sorted,
        )
      }
    } else (Nil, Nil)

    if (layerFiles.isEmpty) {
      Files.write(targetDir.resolve("sim.f"), allFiles.asJava, StandardCharsets.UTF_8)
      Files.deleteIfExists(filelistPath)
      return
    }

    val parsed = layerFiles.map { f =>
      val parts = f.stripPrefix(prefix).stripSuffix(".sv").split("-")
      (parts.last.toUpperCase, parts.mkString("_").toUpperCase, f)
    }
    val counts = parsed.groupBy(_._1).view.mapValues(_.size)
    val entries = parsed.map { case (leaf, full, f) => (s"LAYER_${if (counts(leaf) == 1) leaf else full}", f) }.sortBy(_._1)

    val ctrlLines = Seq(
      "// Auto-generated layer control wrapper.",
      "// Enable layers via +define+LAYER_<NAME> or +define+LAYER_ALL.",
      "`ifdef LAYER_ALL",
    ) ++ entries.map { case (_, f) => s"""  `include "$f"""" } ++ Seq("`else") ++
      entries.flatMap { case (m, f) => Seq(s"  `ifdef $m", s"""    `include "$f"""", "  `endif") } :+ "`endif"

    Files.write(ctrlPath, ctrlLines.asJava, StandardCharsets.UTF_8)
    Files.write(
      targetDir.resolve("sim.f"),
      (incDirs.map(d => s"+incdir+$d") ++ allFiles :+ "verification/define.sv").asJava,
      StandardCharsets.UTF_8,
    )
    Files.deleteIfExists(filelistPath)
  }
}
