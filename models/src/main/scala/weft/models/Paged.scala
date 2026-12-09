package weft.models

import okay.scala3.*
import okay.scala3.std.*
import weft.*

import java.nio.ByteBuffer
import java.nio.ByteOrder
import java.nio.file.{Files, Path}
import java.util.concurrent.{CompletableFuture, ConcurrentHashMap, Executors}

/** WHERE A PAGE LIVES IS AN EFFECT (SPEC §15). A page is a block of `pageSize` tokens' keys and values, immutable and
 * content-addressed: the same content is the same page, so a fork of a cache shares every page it did not change. The
 * program asks `Put`, `Get`, `Prefetch`; which tier answers (memory, an SSD, another machine) is the handler's. */
type PageId = String

enum Pages[X]:
  case Put(data: Vector[Float]) extends Pages[PageId]
  case Get(id: PageId) extends Pages[Vector[Float]]
  /** these pages will be asked soon: start bringing them (a tier that is already fast does nothing) */
  case Prefetch(ids: List[PageId]) extends Pages[Unit]

object Pages:
  def put[R[_]](data: Vector[Float])(using In[Pages, R]): PageId ! R = perform[Pages](Put(data))
  def get[R[_]](id: PageId)(using In[Pages, R]): Vector[Float] ! R = perform[Pages](Get(id))
  def prefetch[R[_]](ids: List[PageId])(using In[Pages, R]): Unit ! R = perform[Pages](Prefetch(ids))

  /** the id of a page: its content's hash */
  def idOf(data: Vector[Float]): PageId =
    val b = ByteBuffer.allocate(data.length * 4).order(ByteOrder.LITTLE_ENDIAN)
    data.foreach(b.putFloat)
    // 128 bits from two 64-bit mixes of the bytes (FNV-1a with different bases and a final avalanche): the same on the
    // JVM and natively, where java.security is not; a page id names a cache entry, it is no signature
    var h1 = 0xcbf29ce484222325L
    var h2 = 0x9e3779b97f4a7c15L
    b.array.foreach { x =>
      h1 = (h1 ^ (x & 0xff)) * 0x100000001b3L
      h2 = (h2 ^ (x & 0xff)) * 0xff51afd7ed558ccdL
      h2 ^= h2 >>> 29 }
    def mix(z0: Long): Long =
      var z = z0
      z = (z ^ (z >>> 33)) * 0xff51afd7ed558ccdL
      z = (z ^ (z >>> 33)) * 0xc4ceb9fe1a85ec53L
      z ^ (z >>> 33)
    f"${mix(h1 ^ data.length)}%016x${mix(h2 + data.length)}%016x"

  /** a tier: what a handler of `Pages` is made of. Real resources live here, not in programs */
  trait Tier:
    def put(data: Vector[Float]): PageId
    def get(id: PageId): Vector[Float]
    def prefetch(ids: List[PageId]): Unit
    def close(): Unit = ()

  def handler[R[_], Rest[_], A](tier: Tier)(p: A ! R)(using Split[Pages, R, Rest]): A ! Rest =
    handle(p, Handler.tail[Pages, Rest, A, A](a => pure(a))(
      [X] => (op: Pages[X]) => op match
        case Put(d) => tier.put(d)
        case Get(id) => tier.get(id)
        case Prefetch(ids) => tier.prefetch(ids)))

  /** RAM: every read at once; prefetch has nothing to do */
  final class Memory extends Tier:
    private val pages = ConcurrentHashMap[PageId, Vector[Float]]()
    def put(data: Vector[Float]): PageId = { val id = idOf(data); pages.putIfAbsent(id, data); id }
    def get(id: PageId): Vector[Float] = pages.get(id)
    def prefetch(ids: List[PageId]): Unit = ()
    def size: Int = pages.size

  /** A DISK (an SSD): one file a page, nothing kept in memory. `latencyMillis` is the time to the first byte of a read
   * (a model of the device: a real SSD's is tens of microseconds, a network disk's more). A prefetched page is read in
   * the background while the program computes; `hits` count the reads that were already on their way, `misses` the
   * reads the program waited for from the start. */
  final class Disk(dir: Path, latencyMillis: Long = 0) extends Tier:
    Files.createDirectories(dir)
    private val pool = Executors.newFixedThreadPool(4, r => { val t = Thread(r); t.setDaemon(true); t })
    private val coming = ConcurrentHashMap[PageId, CompletableFuture[Vector[Float]]]()
    @volatile var hits = 0
    @volatile var misses = 0
    private def file(id: PageId): Path = dir.resolve(id + ".page")
    private def read(id: PageId): Vector[Float] =
      if latencyMillis > 0 then Thread.sleep(latencyMillis)
      val b = ByteBuffer.wrap(Files.readAllBytes(file(id))).order(ByteOrder.LITTLE_ENDIAN).asFloatBuffer
      Vector.tabulate(b.remaining)(i => b.get(i))
    def put(data: Vector[Float]): PageId =
      val id = idOf(data)
      if !Files.exists(file(id)) then
        val b = ByteBuffer.allocate(data.length * 4).order(ByteOrder.LITTLE_ENDIAN)
        data.foreach(b.putFloat)
        Files.write(file(id), b.array)
      id
    def prefetch(ids: List[PageId]): Unit =
      ids.foreach(id => coming.computeIfAbsent(id, _ => CompletableFuture.supplyAsync(() => read(id), pool)))
    def get(id: PageId): Vector[Float] =
      Option(coming.remove(id)) match
        case Some(f) => hits += 1; f.get()
        case None => misses += 1; read(id)
    override def close(): Unit = pool.shutdown()

/** A page's address and the small summary the indexer keeps in fast memory: the mean key of its tokens, per head
 * (`kvHeads * headDim` numbers). The whole history lives behind `Pages`; the index is what stays close. */
final case class PageRef(id: PageId, summary: Vector[Float])

/** THE KV CACHE AS PAGES, a value like `KvState`: full pages by reference, and a tail of the tokens that do not fill a
 * page yet (kept as numbers, always attended). `append` returns the next value; the old one is still a value, so a
 * fork is keeping it and the pages are shared. A token's key and value are `kvHeads * headDim` numbers, head by head. */
final case class PagedKv(kvHeads: Int, headDim: Int, pageSize: Int, pages: Vector[PageRef],
    tailK: Vector[Vector[Float]], tailV: Vector[Vector[Float]]):
  def tokens: Int = pages.length * pageSize + tailK.length

object PagedKv:
  def empty(kvHeads: Int, headDim: Int, pageSize: Int): PagedKv =
    PagedKv(kvHeads, headDim, pageSize, Vector.empty, Vector.empty, Vector.empty)

  /** one token written; a tail that fills a page is put to the tier and leaves only its summary behind */
  def append[R[_]](kv: PagedKv, k: Vector[Float], v: Vector[Float])(using In[Pages, R]): PagedKv ! R =
    require(k.length == kv.kvHeads * kv.headDim && v.length == k.length, "a token is kvHeads * headDim numbers")
    val tk = kv.tailK :+ k
    val tv = kv.tailV :+ v
    if tk.length < kv.pageSize then pure(kv.copy(tailK = tk, tailV = tv))
    else
      val (h, d, b) = (kv.kvHeads, kv.headDim, kv.pageSize)
      // [kvHeads, pageSize, headDim]
      def laid(ts: Vector[Vector[Float]]): Vector[Float] =
        Vector.tabulate(h * b * d)(i => ts((i / d) % b)((i / (b * d)) * d + i % d))
      val summary = Vector.tabulate(h * d)(i => tk.map(_(i)).sum / b)
      Pages.put[R](laid(tk) ++ laid(tv)).map(id => kv.copy(pages = kv.pages :+ PageRef(id, summary),
        tailK = Vector.empty, tailV = Vector.empty))

  /** THE INDEXER: which `topK` pages a query reads — the highest scores of its dot product with the pages'
   * summaries, summed over the query's heads (a head reads the summary of its key head); returned in page order.
   * `q` is `heads * headDim` numbers. Pure and small: it touches only the index. */
  def choose(kv: PagedKv, q: Vector[Float], topK: Int): Vector[Int] =
    val heads = q.length / kv.headDim
    val group = heads / kv.kvHeads
    def score(p: PageRef): Double = (0 until heads).map { hq =>
      val hk = hq / group
      (0 until kv.headDim).map(i => q(hq * kv.headDim + i).toDouble * p.summary(hk * kv.headDim + i)).sum }.sum
    kv.pages.indices.sortBy(i => (-score(kv.pages(i)), i)).take(topK).sorted.toVector

  /** the pages' reads started (the program computes meanwhile) */
  def prefetch[R[_]](kv: PagedKv, chosen: Vector[Int])(using In[Pages, R]): Unit ! R =
    Pages.prefetch[R](chosen.map(kv.pages(_).id).toList)

  /** ATTENTION OVER THE CHOSEN PAGES and the tail: their keys and values joined along the sequence and read by the
   * ordinary fused attention (`q` [1, heads, 1, headDim], no mask: every position read is in the past) */
  def attend[R[_]](kv: PagedKv, q: T, chosen: Vector[Int], scale: Float)(
      using In[Tensor, R], In[Throws % ShapeError, R], In[Pages, R]): T ! R =
    val (h, d, b) = (kv.kvHeads, kv.headDim, kv.pageSize)
    def chunk(data: Vector[Float], n: Int): T ! R = Tensor.const[R](Shape(1, h, n, d), data*)
    def pagePart(i: Int): (T, T) ! R =
      Pages.get[R](kv.pages(i).id).flatMap { data =>
        val half = h * b * d
        for k <- chunk(data.take(half), b); v <- chunk(data.drop(half), b) yield (k, v) }
    def tailPart: Vector[(T, T)] ! R =
      if kv.tailK.isEmpty then pure(Vector.empty)
      else
        val n = kv.tailK.length
        def laid(ts: Vector[Vector[Float]]) = Vector.tabulate(h * n * d)(i => ts((i / d) % n)((i / (n * d)) * d + i % d))
        for k <- chunk(laid(kv.tailK), n); v <- chunk(laid(kv.tailV), n) yield Vector((k, v))
    for
      parts <- chosen.foldLeft(pure(Vector.empty[(T, T)]): Vector[(T, T)] ! R)((acc, i) =>
        acc.flatMap(a => pagePart(i).map(a :+ _)))
      tail <- tailPart
      all = parts ++ tail
      k <- if all.length == 1 then pure(all.head._1) else Tensor.concat[R](all.map(_._1).toList, 2)
      v <- if all.length == 1 then pure(all.head._2) else Tensor.concat[R](all.map(_._2).toList, 2)
      out <- Tensor.attention[R](q, k, v, scale, causal = false)
    yield out
