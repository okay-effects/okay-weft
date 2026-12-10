package weft.models

import java.nio.{ByteBuffer, ByteOrder}
import java.nio.file.Files
import java.util.concurrent.atomic.AtomicInteger

/** the rows of a table on the disk: the reader the tier is given is the one asked, and a row read once is kept */
class TableTierSuite extends munit.FunSuite:
  // a table of 4 rows, width 8, group 8: a row = 4 bytes of 4-bit codes, one scale and one bias (bf16, 2 bytes each)
  private def bf16(f: Float): Short = (java.lang.Float.floatToIntBits(f) >>> 16).toShort
  private def table() =
    val dir = Files.createTempDirectory("tier")
    val words = ByteBuffer.allocate(16).order(ByteOrder.LITTLE_ENDIAN)
    val scales = ByteBuffer.allocate(8).order(ByteOrder.LITTLE_ENDIAN)
    val biases = ByteBuffer.allocate(8).order(ByteOrder.LITTLE_ENDIAN)
    for r <- 0 until 4 do
      words.putInt(0x76543210 + r * 0x11111111 & 0x77777777)
      scales.putShort(bf16(0.5f * (r + 1)))
      biases.putShort(bf16(-1f * r))
    def put(name: String, b: ByteBuffer) =
      val f = dir.resolve(name)
      Files.write(f, b.array)
      name -> Located(f, 0, b.array.length)
    val parts = Seq(put("w", words), put("s", scales), put("b", biases))
    val files = Map("t.0.weight" -> parts(0)._2, "t.0.scales" -> parts(1)._2, "t.0.biases" -> parts(2)._2)
    files

  test("rows: read once through the given reader, then kept; the values are the dequantized ones"):
    val files = table()
    val reads = new AtomicInteger
    val before = TableTier.reader
    TableTier.reader = (file, at, bytes) =>
      reads.incrementAndGet()
      before(file, at, bytes)
    try
      val tier = TableTier(files)
      val first = tier.rows("t", Vector(2, 3), 8, 8, 4, 4)
      val after = reads.get
      assertEquals(after, 6)   // two rows, three parts each
      val again = tier.rows("t", Vector(3, 2), 8, 8, 4, 4)
      assertEquals(reads.get, after)   // nothing read again
      assertEquals(again.take(8), first.drop(8))
      assertEquals(again.drop(8), first.take(8))
      // row 2: codes of 0x76543210 + 0x22222222 & 0x77777777 = 0x....; value = q * 1.5 - 2
      val q = ((0x76543210 + 2 * 0x11111111) & 0x77777777)
      assertEquals(first.take(8).toList, (0 until 8).map(k => (((q >>> (4 * k)) & 0xF) * 1.5 - 2.0)).toList)
    finally TableTier.reader = before
