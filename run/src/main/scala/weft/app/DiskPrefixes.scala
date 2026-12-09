package weft.app

import java.io.{DataInputStream, DataOutputStream}
import java.nio.file.{Files, Path, StandardCopyOption}
import java.util.Properties
import scala.jdk.CollectionConverters.*

/** PROMPT STATES ON THE DISK: a long prompt's state (a model's `snapshot`) kept in files, so a restart of the service or
 * the LRU's eviction does not cost the prompt again. One directory a model; per state `<id>.safetensors` (the tensors),
 * `<id>.tokens` (the text it stands for: ints) and `<id>.meta` (the state's own text). The oldest files go first when
 * the directory passes its budget. Nothing here knows a model: `Engine` asks the model for the snapshot. */
final class DiskPrefixes(val dir: Path, budgetBytes: Long):
  import DiskPrefixes.Saved

  Files.createDirectories(dir)
  private var saved: Vector[Saved] = Files.list(dir).iterator.asScala.filter(_.toString.endsWith(".tokens")).toVector.sorted
    .flatMap(p => scala.util.Try(read(p.getFileName.toString.stripSuffix(".tokens"))).toOption)

  private def read(id: String): Saved =
    val in = DataInputStream(Files.newInputStream(dir.resolve(id + ".tokens")))
    val tokens = try Vector.fill(in.readInt())(in.readInt()) finally in.close()
    val props = Properties()
    val r = Files.newBufferedReader(dir.resolve(id + ".meta"))
    try props.load(r) finally r.close()
    require(Files.exists(dir.resolve(id + ".safetensors")), s"$id: no tensors")
    Saved(id, tokens, props.stringPropertyNames.asScala.map(k => k -> props.getProperty(k)).toMap, dir.resolve(id + ".safetensors"))

  def all: Vector[Saved] = saved

  /** the longest saved state whose text is a prefix of `prompt` (and leaves one token to feed) */
  def best(prompt: Vector[Int]): Option[Saved] =
    saved.filter(s => s.tokens.length < prompt.length && prompt.startsWith(s.tokens)).maxByOption(_.tokens.length)

  def has(tokens: Vector[Int]): Boolean = saved.exists(_.tokens == tokens)

  /** where a state's tensors are written first (renamed to the final name when complete) */
  def pending(tokens: Vector[Int]): Path = dir.resolve(s"${id(tokens)}.part.safetensors")
  def id(tokens: Vector[Int]): String = s"${tokens.length}-${java.lang.Long.toHexString(tokens.hashCode.toLong & 0xffffffffL)}"

  /** the tensors are in `pending(tokens)`: the text beside them, then the file takes its name */
  def commit(tokens: Vector[Int], meta: Map[String, String]): Unit =
    val i = id(tokens)
    val out = DataOutputStream(Files.newOutputStream(dir.resolve(i + ".tokens")))
    try { out.writeInt(tokens.length); tokens.foreach(out.writeInt) } finally out.close()
    val props = Properties()
    meta.foreach((k, v) => props.setProperty(k, v))
    val w = Files.newBufferedWriter(dir.resolve(i + ".meta"))
    try props.store(w, null) finally w.close()
    Files.move(pending(tokens), dir.resolve(i + ".safetensors"), StandardCopyOption.REPLACE_EXISTING)
    // a shorter state this one extends stays: a recurrent state cannot go back to where the shorter one stands, and
    // that one (a prompt's end) is what the next turn of the conversation finds; the budget drops the oldest
    saved = saved.filterNot(_.id == i) :+ Saved(i, tokens, meta, dir.resolve(i + ".safetensors"))
    evict()

  def drop(s: Saved): Unit =
    Seq(".safetensors", ".tokens", ".meta").foreach(e => Files.deleteIfExists(dir.resolve(s.id + e)))
    saved = saved.filterNot(_.id == s.id)

  def discard(tokens: Vector[Int]): Unit = Files.deleteIfExists(pending(tokens))

  private def size(s: Saved): Long = scala.util.Try(Files.size(s.tensors)).getOrElse(0L)
  private def evict(): Unit =
    // the least recently written go first
    while saved.length > 1 && saved.map(size).sum > budgetBytes do
      drop(saved.minBy(s => scala.util.Try(Files.getLastModifiedTime(s.tensors).toMillis).getOrElse(0L)))

object DiskPrefixes:
  final case class Saved(id: String, tokens: Vector[Int], meta: Map[String, String], tensors: Path)

  /** WEFT_PREFIX_DIR (default ~/.okay-weft/prefix), a directory a model; WEFT_PREFIX_DISK_GB (default 8, 0 = none) */
  def forModel(name: String): Option[DiskPrefixes] =
    val gb = sys.env.get("WEFT_PREFIX_DISK_GB").flatMap(_.toDoubleOption).getOrElse(8.0)
    if gb <= 0 then None
    else
      val root = sys.env.get("WEFT_PREFIX_DIR").map(Path.of(_))
        .getOrElse(Path.of(sys.props("user.home"), ".okay-weft", "prefix"))
      val safe = name.replaceAll("[^A-Za-z0-9._-]", "_")
      scala.util.Try(DiskPrefixes(root.resolve(safe), (gb * (1L << 30)).toLong)).toOption
