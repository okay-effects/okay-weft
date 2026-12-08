package weft

import okay.scala3.*
import okay.scala3.std.*
import Tensor.*

/** the reference meaning of the operations a decoder needs, checked against hand computation */
class OpsSuite extends munit.FunSuite:
  type App[X] = (Tensor + Throws % ShapeError)[X]

  def runRef[A](p: A ! App, weights: WeightSource = WeightSource.none): A =
    run(Throws.run(Tensor.reference(Map.empty, weights)(p))) match
      case Right(a) => a
      case Left(e) => fail(e.message)

  def near(a: Vector[Float], b: Seq[Double], eps: Double = 1e-4): Unit =
    assertEquals(a.length, b.length)
    a.zip(b).foreach((x, y) => assert(math.abs(x - y) <= eps, s"$x vs $y in $a / $b"))

  def ty(dt: DType, ds: Dim*) = Ty(dt, Shape(ds*))

  test("transpose, slice and slice-update"):
    val v = runRef:
      for
        x <- const[App](Shape(2, 3), 1, 2, 3, 4, 5, 6)
        t <- transpose[App](x, 1, 0)
        s <- slice[App](t, List(1, 0), List(3, 2))
        z <- zeros[App](ty(DType.F32, 3, 3))
        u <- sliceUpdate[App](z, s, List(0, 1))
        a <- read[App](t)
        b <- read[App](s)
        c <- read[App](u)
      yield (a, b, c)
    assertEquals(v._1, Vector(1f, 4f, 2f, 5f, 3f, 6f))
    assertEquals(v._2, Vector(2f, 5f, 3f, 6f))
    assertEquals(v._3, Vector(0f, 2f, 5f, 0f, 3f, 6f, 0f, 0f, 0f))

  test("a quantized product is the dense product of the dequantized weights"):
    // N = 2 rows, K = 32 inputs, 4 bits, group 32: a row is 4 words of 8 values; value = scale * q + bias
    val (n, k, group, bits) = (2, 32, 32, 4)
    val q = Vector.tabulate(n * k)(i => (i * 7 + i / 5) % 16)
    val words = q.grouped(8).map(g => g.zipWithIndex.map((v, j) => v.toLong << (4 * j)).sum.toDouble).toVector
    val scales = Vector(0.5, 0.25)
    val biases = Vector(-1.0, 0.5)
    val x = Vector.tabulate(k)(i => (i % 5 - 2) * 0.5)
    val expected = (0 until n).map(r => (0 until k).map(c => x(c) * (scales(r) * q(r * k + c) + biases(r))).sum)
    val weights = WeightSource.of(Map("w" -> words, "s" -> scales, "b" -> biases))
    val got = runRef(
      for
        xt <- const[App](Shape(1, k), x.map(_.toFloat)*)
        w <- weight[App]("w", ty(DType.U32, n, 4))
        s <- weight[App]("s", ty(DType.F32, n, 1))
        b <- weight[App]("b", ty(DType.F32, n, 1))
        y <- qmatmul[App](xt, w, s, b, group, bits)
        d <- read[App](y)
      yield d, weights)
    near(got, expected)

  test("an embedding row is a dequantized row of the table"):
    val (n, k, group, bits) = (3, 32, 32, 4)
    val q = Vector.tabulate(n * k)(i => (i * 3) % 16)
    val words = q.grouped(8).map(g => g.zipWithIndex.map((v, j) => v.toLong << (4 * j)).sum.toDouble).toVector
    val (scales, biases) = (Vector(1.0, 2.0, 0.5), Vector(0.0, 1.0, -1.0))
    val weights = WeightSource.of(Map("w" -> words, "s" -> scales, "b" -> biases))
    val got = runRef(
      for
        i <- ids[App](Shape(2), 2, 0)
        w <- weight[App]("w", ty(DType.U32, n, 4))
        s <- weight[App]("s", ty(DType.F32, n, 1))
        b <- weight[App]("b", ty(DType.F32, n, 1))
        e <- embed[App](i, w, s, b, group, bits)
        d <- read[App](e)
      yield d, weights)
    def row(r: Int) = (0 until k).map(c => scales(r) * q(r * k + c) + biases(r))
    near(got, row(2) ++ row(0))

  test("rope: row 1 of two positions is that row alone at offset 1; offset 0 leaves position 0 as it is"):
    val x = Seq.tabulate(8)(i => (i + 1).toFloat * 0.25f)
    val (both, alone) = runRef:
      for
        two <- const[App](Shape(1, 1, 2, 4), x*)
        rotated <- rope[App](two, 0, 10000f)
        row <- slice[App](two, List(0, 0, 1, 0), List(1, 1, 2, 4))
        shifted <- rope[App](row, 1, 10000f)
        b <- read[App](rotated)
        a <- read[App](shifted)
      yield (b, a)
    near(both.take(4), x.take(4).map(_.toDouble))         // angle 0: unchanged
    near(both.drop(4), alone.map(_.toDouble), 1e-5)
    assert(alone.zip(x.drop(4)).exists((r, o) => math.abs(r - o) > 1e-3))   // and it did rotate

  test("attention: a query attends to the positions up to itself, the keys longer than the queries (a cache)"):
    // 1 head, d = 1, queries 2 (the last two positions of 3 keys): query 0 sees keys 0..1, query 1 sees 0..2
    val got = runRef:
      for
        q <- const[App](Shape(1, 1, 2, 1), 1, 2)
        k <- const[App](Shape(1, 1, 3, 1), 0, 1, 2)
        v <- const[App](Shape(1, 1, 3, 1), 10, 20, 30)
        o <- attention[App](q, k, v, 1f, causal = true)
        d <- read[App](o)
      yield d
    def soft(s: Seq[Double], v: Seq[Double]) =
      val e = s.map(math.exp); e.zip(v).map(_ * _).sum / e.sum
    near(got, Seq(soft(Seq(0.0, 1.0), Seq(10.0, 20.0)), soft(Seq(0.0, 2.0, 4.0), Seq(10.0, 20.0, 30.0))))

  test("grouped-query attention: two query heads share one key head"):
    val got = runRef:
      for
        q <- const[App](Shape(1, 2, 1, 1), 0, 5)
        k <- const[App](Shape(1, 1, 2, 1), 0, 1)
        v <- const[App](Shape(1, 1, 2, 1), 1, 3)
        o <- attention[App](q, k, v, 1f, causal = false)
        d <- read[App](o)
      yield d
    near(got, Seq(2.0, (1 + 3 * math.exp(5)) / (1 + math.exp(5))))

  test("argmax over the last axis"):
    val got = runRef:
      for
        x <- const[App](Shape(2, 3), 1, 9, 2, 7, 3, 5)
        a <- argmax[App](x)
        r <- readInts[App](a)
      yield r
    assertEquals(got, Vector(1, 0))

