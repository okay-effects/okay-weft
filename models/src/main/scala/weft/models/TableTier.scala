package weft.models

import okay.effects.json.Json
import weft.*

import java.nio.ByteBuffer
import java.nio.ByteOrder
import java.nio.channels.FileChannel
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, StandardOpenOption}
import scala.jdk.CollectionConverters.*

/** WHERE A TENSOR LIES IN THE FILES: its file, the byte it starts at, its length */
final case class Located(path: Path, offset: Long, nbytes: Long)

object Located:
  /** every tensor of the .safetensors files of a directory, by name: the headers only */
  def ofDirectory(dir: Path): Map[String, Located] =
    val files = Files.list(dir).iterator.asScala.filter(_.getFileName.toString.endsWith(".safetensors")).toVector.sorted
    files.flatMap { f =>
      val ch = FileChannel.open(f, StandardOpenOption.READ)
      try
        val len = ByteBuffer.allocate(8).order(ByteOrder.LITTLE_ENDIAN)
        ch.read(len, 0)
        len.flip()
        val n = len.getLong.toInt
        val buf = ByteBuffer.allocate(n)
        ch.read(buf, 8)
        val json = Json.fromText(new String(buf.array, StandardCharsets.UTF_8))
        json.record.collect { case (name, v) if name != "__metadata__" =>
          val Vector(from, to) = v("data_offsets").list.map(_.long).toVector: @unchecked
          name -> Located(f, 8L + n + from, to - from) }
      finally ch.close()
    }.toMap

/** A TIER OF TABLES THAT STAY ON THE DISK (SPEC §15.1): a quantized table is never loaded; the rows a program names
 * (`Expr.QRows`) are read by byte range from its files and dequantized on the host (affine: q · scale + bias a group).
 * The weights themselves are not served: this is only the tier of tables. */
final class TableTier(files: Map[String, Located]) extends WeightSource:
  private val channels = scala.collection.mutable.HashMap.empty[Path, FileChannel]
  private def channel(f: Path): FileChannel =
    channels.synchronized(channels.getOrElseUpdate(f, FileChannel.open(f, StandardOpenOption.READ)))

  def load(name: String, ty: Ty): Vector[Double] =
    throw new NoSuchElementException(s"$name: this tier serves rows of tables only")

  private def read(t: Located, row: Long, bytes: Int): ByteBuffer =
    val b = ByteBuffer.allocate(bytes).order(ByteOrder.LITTLE_ENDIAN)
    val ch = channel(t.path)
    var at = t.offset + row * bytes
    while b.hasRemaining do
      val r = ch.read(b, at)
      require(r > 0, "short read")
      at += r
    b.flip()
    b

  override def rows(table: String, idx: Vector[Int], width: Int, group: Int, bits: Int, shardRows: Int): Vector[Double] =
    require(bits == 4 && width % 8 == 0, "tables of 4 bits")
    val groups = width / group
    val out = new Array[Double](idx.length * width)
    def at(s: Int, part: String) = files.getOrElse(s"$table.$s.$part", throw new NoSuchElementException(s"no $table.$s.$part"))
    // the reads are small random ones on a disk that answers many at once: one task a row, in parallel
    val work = (r: Int, j: Int) =>
      val s = r / shardRows
      val local = (r % shardRows).toLong
      val words = read(at(s, "weight"), local, width / 8 * 4).asIntBuffer
      val scales = read(at(s, "scales"), local, groups * 2).asShortBuffer
      val biases = read(at(s, "biases"), local, groups * 2).asShortBuffer
      var k = 0
      while k < width do
        val q = (words.get(k / 8) >>> (4 * (k % 8))) & 0xF
        val g = k / group
        val scale = java.lang.Float.intBitsToFloat(scales.get(g).toInt << 16)
        val bias = java.lang.Float.intBitsToFloat(biases.get(g).toInt << 16)
        out(j * width + k) = (q * scale + bias).toDouble
        k += 1
    java.util.stream.IntStream.range(0, idx.length).parallel().forEach(j => work(idx(j), j))
    out.toVector
