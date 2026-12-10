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
  /** the dequantized rows read, the most recently used `TableTier.keptRows` of them: an n-gram bucket a text repeats
   * is read once */
  private val kept = new java.util.LinkedHashMap[(String, Int), Array[Double]](16, 0.75f, true):
    override def removeEldestEntry(e: java.util.Map.Entry[(String, Int), Array[Double]]): Boolean =
      size() > TableTier.keptRows

  def load(name: String, ty: Ty): Vector[Double] =
    throw new NoSuchElementException(s"$name: this tier serves rows of tables only")

  private def read(t: Located, row: Long, bytes: Int): ByteBuffer = TableTier.reader(t.path, t.offset + row * bytes, bytes)

  override def rows(table: String, idx: Vector[Int], width: Int, group: Int, bits: Int, shardRows: Int): Vector[Double] =
    require(bits == 4 && width % 8 == 0, "tables of 4 bits")
    val groups = width / group
    val out = new Array[Double](idx.length * width)
    def at(s: Int, part: String) = files.getOrElse(s"$table.$s.$part", throw new NoSuchElementException(s"no $table.$s.$part"))
    // the reads are small random ones on a disk that answers many at once: one task a row, in parallel
    def fill(r: Int, j: Int): Unit =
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
      val row = java.util.Arrays.copyOfRange(out, j * width, (j + 1) * width)
      kept.synchronized { kept.put((table, r), row); () }
    val work = (r: Int, j: Int) =>
      val hit = kept.synchronized(kept.get((table, r)))
      if hit != null then System.arraycopy(hit, 0, out, j * width, width)
      else fill(r, j)
    java.util.stream.IntStream.range(0, idx.length).parallel().forEach(j => work(idx(j), j))
    out.toVector

object TableTier:
  /** how the bytes of a table's row are read: `bytes` of a file at an offset. The default is a plain `FileChannel`
   * (the OS keeps the pages); the app sets one that bypasses the OS's cache (mlx-scala's `Rows.read`, F_NOCACHE) */
  @volatile var reader: (Path, Long, Int) => ByteBuffer = plain

  private val channels = scala.collection.mutable.HashMap.empty[Path, FileChannel]
  private def plain(file: Path, at: Long, bytes: Int): ByteBuffer =
    val ch = channels.synchronized(channels.getOrElseUpdate(file, FileChannel.open(file, StandardOpenOption.READ)))
    val b = ByteBuffer.allocate(bytes).order(ByteOrder.LITTLE_ENDIAN)
    var pos = at
    while b.hasRemaining do
      val r = ch.read(b, pos)
      require(r > 0, "short read")
      pos += r
    b.flip()
    b

  /** the dequantized rows kept (WEFT_PLE_ROWS, default 65536 over all the layers; 0: none) */
  val keptRows: Int = sys.env.get("WEFT_PLE_ROWS").flatMap(_.toIntOption).getOrElse(65536)
