package weft.models

import okay.effects.json.Json
import weft.*

import java.nio.ByteBuffer
import java.nio.ByteOrder
import java.nio.channels.FileChannel
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, StandardOpenOption}
import scala.jdk.CollectionConverters.*

/** the tensors a model's files hold and their types: what a program declares its weights against */
trait Catalog:
  def ty(name: String): Option[Ty]
  def names: Set[String]
  /** the scale of the LoRA adapter whose tensors are named `lora.…` (alpha / rank) */
  def loraScale: Float = 1f

object Catalog:
  def of(m: Map[String, Ty]): Catalog = new Catalog:
    def ty(name: String): Option[Ty] = m.get(name)
    def names: Set[String] = m.keySet

  /** the .safetensors files of a directory: their headers only (8 bytes of length, then JSON), no tensor read */
  def fromDirectory(dir: Path): Catalog =
    val files = Files.list(dir).iterator.asScala.filter(_.getFileName.toString.endsWith(".safetensors")).toVector.sorted
    require(files.nonEmpty, s"$dir has no .safetensors files")
    of(files.flatMap(header).toMap)

  /** the base catalog with an adapter's tensors (`lora.<layer>.<proj>.a`, `.b`) and its scale (`rank`, `alpha` in the file's metadata) */
  def withAdapter(base: Catalog, file: Path): Catalog =
    val tensors = header(file).collect { case (n, ty) if n.endsWith(".a") || n.endsWith(".b") => s"lora.$n" -> ty }.toMap
    val meta = adapterMeta(file)
    val scale = (for r <- meta.get("rank"); a <- meta.get("alpha") yield a.toFloat / r.toFloat).getOrElse(1f)
    new Catalog:
      def ty(name: String): Option[Ty] = tensors.get(name).orElse(base.ty(name))
      def names: Set[String] = base.names ++ tensors.keySet
      override def loraScale: Float = scale

  private def adapterMeta(file: Path): Map[String, String] =
    val ch = FileChannel.open(file, StandardOpenOption.READ)
    try
      val len = ByteBuffer.allocate(8).order(ByteOrder.LITTLE_ENDIAN)
      ch.read(len, 0)
      len.flip()
      val buf = ByteBuffer.allocate(len.getLong.toInt)
      ch.read(buf, 8)
      Json.fromText(new String(buf.array, StandardCharsets.UTF_8)).field("__metadata__")
        .map(_.record.map((k, v) => k -> v.string).toMap).getOrElse(Map.empty)
    finally ch.close()

  private def header(file: Path): Vector[(String, Ty)] =
    val ch = FileChannel.open(file, StandardOpenOption.READ)
    try
      val len = ByteBuffer.allocate(8).order(ByteOrder.LITTLE_ENDIAN)
      ch.read(len, 0)
      len.flip()
      val n = len.getLong.toInt
      val buf = ByteBuffer.allocate(n)
      ch.read(buf, 8)
      val json = Json.fromText(new String(buf.array, StandardCharsets.UTF_8))
      json.record.collect { case (name, v) if name != "__metadata__" =>
        val dtype = v("dtype").string match
          case "BF16" => Some(DType.BF16)
          case "F16" => Some(DType.F16)
          case "F32" => Some(DType.F32)
          case "U32" => Some(DType.U32)
          case "I32" => Some(DType.I32)
          // a tensor of a type the core does not know is not in the catalog: a program cannot ask for it
          case _ => None
        dtype.map(d => name -> Ty(d, Shape(v("shape").list.map(x => Dim.lit(x.int.toLong))*))) }.flatten.toVector
    finally ch.close()
