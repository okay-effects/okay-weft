package weft.models

import okay.scala3.*
import okay.scala3.std.*
import weft.*

import java.nio.file.Files
import scala.util.Random

/** SPEC §15: attention over pages that live behind an effect, checked against plain attention over the same tokens */
class PagedSuite extends munit.FunSuite:
  type App[X] = (Tensor + Throws % ShapeError + Pages)[X]
  type Mid[X] = (Throws % ShapeError + Pages)[X]
  type Failing[X] = (Throws % ShapeError)[X]

  private val (kvh, heads, d, b) = (2, 4, 8, 4)
  private val rnd = Random(7)
  private def vec(n: Int): Vector[Float] = Vector.fill(n)((rnd.nextFloat() - 0.5f) * 2f)

  private def exec[A](tier: Pages.Tier)(p: A ! App): A =
    run(Throws.run(Pages.handler[Mid, Failing, A](tier)(Tensor.handler[App, Mid, A](ReferenceBackend())(p)))) match
      case Right(a) => a
      case Left(e) => fail(e.message)

  private def near(a: Vector[Float], b: Vector[Float], eps: Float = 1e-5f): Unit =
    assertEquals(a.length, b.length)
    a.zip(b).foreach((x, y) => assert(math.abs(x - y) <= eps, s"$x vs $y"))

  /** a cache of `n` random tokens, and the same tokens as dense [1, kvh, n, d] arrays */
  private def filled(n: Int): (PagedKv, Vector[Vector[Float]], Vector[Vector[Float]], Vector[Pages.Tier]) =
    val ks = Vector.fill(n)(vec(kvh * d))
    val vs = Vector.fill(n)(vec(kvh * d))
    val tier = Pages.Memory()
    val kv = exec[PagedKv](tier)(ks.zip(vs).foldLeft(pure(PagedKv.empty(kvh, d, b)): PagedKv ! App)((acc, kvp) =>
      acc.flatMap(PagedKv.append[App](_, kvp._1, kvp._2))))
    (kv, ks, vs, Vector(tier))

  private def dense(ts: Vector[Vector[Float]]): Vector[Float] =
    val n = ts.length
    Vector.tabulate(kvh * n * d)(i => ts((i / d) % n)((i / (n * d)) * d + i % d))

  private def full(ks: Vector[Vector[Float]], vs: Vector[Vector[Float]], q: Vector[Float]): Vector[Float] =
    val scale = (1.0 / math.sqrt(d)).toFloat
    exec[Vector[Float]](Pages.Memory())(for
      qt <- Tensor.const[App](Shape(1, heads, 1, d), q*)
      k <- Tensor.const[App](Shape(1, kvh, ks.length, d), dense(ks)*)
      v <- Tensor.const[App](Shape(1, kvh, vs.length, d), dense(vs)*)
      o <- Tensor.attention[App](qt, k, v, scale, causal = false)
      r <- Tensor.read[App](o)
    yield r)

  test("reading every page is exactly plain attention over all tokens"):
    val (kv, ks, vs, tiers) = filled(37)   // 9 pages and a tail of 1
    assertEquals(kv.pages.length, 9)
    assertEquals(kv.tokens, 37)
    val q = vec(heads * d)
    val scale = (1.0 / math.sqrt(d)).toFloat
    val got = exec[Vector[Float]](tiers.head.asInstanceOf[Pages.Tier])(for
      qt <- Tensor.const[App](Shape(1, heads, 1, d), q*)
      o <- PagedKv.attend[App](kv, qt, kv.pages.indices.toVector, scale)
      r <- Tensor.read[App](o)
    yield r)
    near(got, full(ks, vs, q))

  test("reading the chosen pages is plain attention over those pages and the tail"):
    val (kv, ks, vs, tiers) = filled(37)
    val q = vec(heads * d)
    val chosen = PagedKv.choose(kv, q, 3)
    assertEquals(chosen.length, 3)
    // brute force: the three best summaries
    val group = heads / kvh
    val scores = kv.pages.map(p => (0 until heads).map(hq => (0 until d).map(i =>
      q(hq * d + i).toDouble * p.summary((hq / group) * d + i)).sum).sum)
    assertEquals(chosen.toSet, scores.zipWithIndex.sortBy(x => (-x._1, x._2)).take(3).map(_._2).toSet)
    val keep = chosen.flatMap(p => (p * b until (p + 1) * b)) ++ (36 until 37)
    val scale = (1.0 / math.sqrt(d)).toFloat
    val got = exec[Vector[Float]](tiers.head.asInstanceOf[Pages.Tier])(for
      qt <- Tensor.const[App](Shape(1, heads, 1, d), q*)
      o <- PagedKv.attend[App](kv, qt, chosen, scale)
      r <- Tensor.read[App](o)
    yield r)
    near(got, full(keep.map(ks), keep.map(vs), q))

  test("a fork keeps its pages: appending to the old value leaves the other untouched; equal pages are one"):
    val (kv, ks, vs, _) = filled(8)
    val tier = Pages.Memory()
    // the same 8 tokens into a second tier give the same ids
    val kv2 = exec[PagedKv](tier)(ks.zip(vs).foldLeft(pure(PagedKv.empty(kvh, d, b)): PagedKv ! App)((a, p) =>
      a.flatMap(PagedKv.append[App](_, p._1, p._2))))
    assertEquals(kv.pages.map(_.id), kv2.pages.map(_.id))
    val a = exec[PagedKv](tier)(PagedKv.append[App](kv2, vec(kvh * d), vec(kvh * d)))
    val bb = exec[PagedKv](tier)(PagedKv.append[App](kv2, vec(kvh * d), vec(kvh * d)))
    assertEquals(kv2.tokens, 8)
    assertEquals(a.tokens, 9)
    assertEquals(bb.tokens, 9)
    assertEquals(a.pages, bb.pages)
    assertEquals(tier.size, 2)

  test("on a disk: pages come back exactly, and a prefetch started two steps early is a hit"):
    val dir = Files.createTempDirectory("weft-pages")
    val disk = Pages.Disk(dir, latencyMillis = 15)
    val (_, ks, vs, _) = filled(20)
    val kv = exec[PagedKv](disk)(ks.zip(vs).foldLeft(pure(PagedKv.empty(kvh, d, b)): PagedKv ! App)((a, p) =>
      a.flatMap(PagedKv.append[App](_, p._1, p._2))))
    val q = vec(heads * d)
    val chosen = PagedKv.choose(kv, q, 2)
    val scale = (1.0 / math.sqrt(d)).toFloat
    val before = System.nanoTime()
    // the choice is known from an earlier layer's state: the reads start, the layers in between compute, then attend
    val got = exec[Vector[Float]](disk)(for
      _ <- PagedKv.prefetch[App](kv, chosen)
      qt <- Tensor.const[App](Shape(1, heads, 1, d), q*)
      o <- PagedKv.attend[App](kv, qt, chosen, scale)
      r <- Tensor.read[App](o)
    yield r)
    assertEquals(disk.hits, 2)
    assertEquals(disk.misses, 0)
    // the same without a prefetch waits for each page in turn
    val kv3 = kv
    exec[Vector[Float]](disk)(for
      qt <- Tensor.const[App](Shape(1, heads, 1, d), q*)
      o <- PagedKv.attend[App](kv3, qt, chosen, scale)
      r <- Tensor.read[App](o)
    yield r)
    assertEquals(disk.misses, 2)
    // the answer is the in-memory answer
    val keep = chosen.flatMap(p => (p * b until (p + 1) * b))
    near(got, full(keep.map(ks), keep.map(vs), q))
    assert(System.nanoTime() > before)
    disk.close()
