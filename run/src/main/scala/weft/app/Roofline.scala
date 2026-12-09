package weft.app

import okay.effects.json.Json
import weft.*
import weft.models.Catalog

import java.nio.file.{Files, Path}

/** THE MEMORY ROOFLINE of decode (SPEC §16.1): a token of one sequence reads the weights once, so a step cannot be
 * faster than (bytes read) ÷ (memory bandwidth). `Roofline` says how many bytes a step reads and what the chip's
 * bandwidth is, so a measured speed can be put as a share of the wall instead of a bare number.
 *
 * An estimate, said as such: the bytes are the files' tensors by their types (no cache, no activations, the KV
 * cache ignored: a few kilobytes a token at a short context); the experts of a mixture are scaled to those a
 * step draws; the peak is the chip's published figure. */
object Roofline:
  private def bytesOf(t: Ty): Double =
    val n = t.shape.concrete.map(_.product.toDouble).getOrElse(0.0)
    n * (t.dtype match
      case DType.F32 | DType.I32 | DType.U32 => 4
      case DType.F16 | DType.BF16 => 2)

  /** the bytes of a model's tensors, split: the experts' (`switch_mlp`, read only in part), the embedding table (read as
   * rows by a lookup, whole by a tied output layer) and the rest (read whole by every step) */
  final case class Split(experts: Double, embedding: Double, rest: Double, tied: Boolean, expertCount: Int, perToken: Int):
    /** the bytes one step of ONE sequence reads: everything but the experts, the output layer, and the experts it picks */
    def single: Double = rest + (if tied then embedding else 0.0) + (if expertCount > 0 then experts * perToken / expertCount else 0.0)
    /** the bytes one step of `rows` sequences reads, if each draws its experts uniformly at random: the weights shared
     * by all rows once, the expected number of distinct experts of `rows * perToken` draws among `expertCount` */
    def together(rows: Int): Double =
      val distinct = if expertCount == 0 then 0.0
        else expertCount * (1 - math.pow(1 - perToken.toDouble / expertCount, rows))
      rest + (if tied then embedding else 0.0) + (if expertCount > 0 then experts * distinct / expertCount else 0.0)

  def split(dir: Path): Split =
    val cat = Catalog.fromDirectory(dir)
    val j = Json.fromText(Files.readString(dir.resolve("config.json")))
    val t = j.field("text_config").getOrElse(j)
    val experts = t.field("num_experts").map(_.int).getOrElse(0)
    val perToken = t.field("num_experts_per_tok").map(_.int).getOrElse(0)
    val tied = t.field("tie_word_embeddings").forall(_.boolean)
    val parts = cat.names.toVector.map(n => (n, bytesOf(cat.ty(n).get)))
    def sum(p: String => Boolean) = parts.filter(x => p(x._1)).map(_._2).sum
    val exp = sum(_.contains("switch_mlp"))
    val emb = sum(n => n.contains("embed_tokens") || n.contains("lm_head"))
    val all = parts.map(_._2).sum
    Split(exp, emb, all - exp - emb, tied, experts, perToken)

  /** the unified memory's peak bandwidth in GB/s of this machine, if known (`WEFT_BANDWIDTH` overrides: GB/s) */
  def peakGBs(): Option[Double] =
    sys.env.get("WEFT_BANDWIDTH").flatMap(_.toDoubleOption).orElse {
      def run(cmd: String*): String =
        scala.util.Try(String(new ProcessBuilder(cmd*).redirectErrorStream(true).start().getInputStream.readAllBytes()))
          .getOrElse("")
      val chip = run("sysctl", "-n", "machdep.cpu.brand_string").trim
      val gpu = "Total Number of Cores: (\\d+)".r.findFirstMatchIn(run("system_profiler", "SPDisplaysDataType"))
        .map(_.group(1).toInt).getOrElse(0)
      chip match
        case "Apple M4 Max" => Some(if gpu >= 40 then 546.0 else 410.0)
        case "Apple M4 Pro" => Some(273.0)
        case "Apple M4" => Some(120.0)
        case "Apple M3 Max" => Some(if gpu >= 40 then 400.0 else 300.0)
        case "Apple M3 Pro" => Some(150.0)
        case "Apple M2 Max" => Some(400.0)
        case "Apple M2 Ultra" => Some(800.0)
        case "Apple M1 Max" => Some(400.0)
        case _ => None }

  /** a speed as a share of the wall: `rounds` steps a second each reading `bytes` */
  def line(rounds: Double, bytes: Double, peak: Option[Double]): String =
    val gbs = rounds * bytes / 1e9
    f"reads ${bytes / 1e9}%.2f GB a step, ${gbs}%.0f GB/s" + peak.fold("")(p => f" = ${gbs / p * 100}%.0f%% of ${p}%.0f GB/s peak")
