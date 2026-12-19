package prism

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.security.MessageDigest
import org.json4s._
import org.json4s.jackson.JsonMethods.parse
import xscache.prism.{PrismDiagnostic, PrismParams, PrismReplayChange}

/** Validates the offline export before any replay hardware is elaborated. */
object PrismQuotaScript {
  def load(path: Path, params: PrismParams, suppress: Boolean): PrismDiagnostic = {
    val bytes = Files.readAllBytes(path)
    val root = parse(new String(bytes, StandardCharsets.UTF_8))
    def number(value: JValue, name: String): BigInt = (value \ name) match {
      case JInt(number) => number
      case _ => throw new IllegalArgumentException(s"Invalid quota integer $name")
    }
    def boolean(value: JValue, name: String): Boolean = (value \ name) match {
      case JBool(flag) => flag
      case _ => throw new IllegalArgumentException(s"Invalid quota boolean $name")
    }
    def text(value: JValue, name: String): String = (value \ name) match {
      case JString(string) => string
      case _ => throw new IllegalArgumentException(s"Invalid quota text $name")
    }

    require(number(root, "version") == 1, "Unsupported PRISM quota script version")
    require(text(root, "generatorVersion") == "1", "Unsupported PRISM quota exporter version")
    require(number(root, "sessions") == 1, "Quota replay requires one sampling session")
    require(text(root, "tail") == "hold-last", "Unsupported PRISM quota tail policy")
    require(number(root, "pendingPartitions") == 0, "Quota export ends during a partition change")
    val source = root \ "source"
    for (name <- Seq("runManifestSha256", "traceSha256")) {
      require(text(source, name).matches("[0-9a-f]{64}"), s"Invalid source digest $name")
    }
    val initial = root \ "initial"
    require(boolean(initial, "enabled") && number(initial, "epoch") == 0 &&
      number(initial, "markov") == 8 && number(initial, "pat") == 0, "Invalid initial PRISM allocation")
    val sampling = root \ "sampling"
    require(number(sampling, "interval") == params.interval && number(sampling, "window") == params.window &&
      number(sampling, "warmup") == params.warmupInsts &&
      boolean(sampling, "sampleAtReset") == params.sampleAtReset, "PRISM sampling configuration mismatch")
    val windows = number(root, "sourceWindows")
    require(number(root, "sourceDecisions") == windows, "Quota source has an undecided closing window")
    val rows = (root \ "changes") match {
      case JArray(values) => values.toVector
      case _ => throw new IllegalArgumentException("Invalid quota changes array")
    }
    val changes = rows.map { row =>
      def allocation(name: String): Int = {
        val value = number(row, name)
        require(value.isValidInt, s"Quota field $name exceeds Int range")
        value.toInt
      }
      PrismReplayChange(number(row, "window"), allocation("oldMarkov"), allocation("oldPat"),
        allocation("markov"), allocation("pat"))
    }
    require(number(root, "changeCount") == changes.size, "Quota change count mismatch")
    val digest = MessageDigest.getInstance("SHA-256").digest(bytes).map(byte => f"${byte & 0xff}%02x").mkString
    println(s"PRISM quota script path=${path.toAbsolutePath} sha256=$digest windows=$windows changes=${changes.size}")
    PrismDiagnostic(replay = true, suppress = suppress, changes = changes,
      sourceWindows = windows, scriptSha256 = digest)
  }
}
