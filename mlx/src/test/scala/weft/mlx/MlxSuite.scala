package weft.mlx

import _root_.mlx.{Arr, Dtype, Mlx, Scope}
import okay.scala3.*
import okay.scala3.std.*
import weft.*
import weft.Tensor.*

import scala.util.Random

/** the kernel check of SPEC §9: every operation on MLX against the reference meaning, on the same inputs */
class MlxSuite extends munit.FunSuite:
  type App[X] = (Tensor + Throws % ShapeError)[X]
  given scope: Scope = new Scope
  override def afterAll(): Unit = scope.close()

  private def rnd(n: Int, seed: Int): Array[Float] =
    val r = new Random(seed)
    Array.fill(n)((r.nextFloat() - 0.5f) * 2f)

  /** the same program on both backends; the answers must agree */
  def agree(name: String, mlxWeights: Map[String, Arr] = Map.empty, refWeights: WeightSource = WeightSource.none,
      tol: Double = 2e-3, tier: WeightSource = WeightSource.none)(p: => Vector[Float] ! App): Unit =
    test(name):
      def under(b: Backend) = run(Throws.run(Tensor.handler[App, Throws % ShapeError, Vector[Float]](b)(p))) match
        case Right(v) => v
        case Left(e) => fail(e.message)
      val ref = under(ReferenceBackend(Map.empty, refWeights))
      val mlx = under(MlxBackend(mlxWeights, tier = tier))
      assertEquals(mlx.length, ref.length)
      val worst = ref.zip(mlx).map((a, b) => math.abs(a - b) / (1.0 + math.abs(a))).maxOption.getOrElse(0.0)
      assert(worst <= tol, s"$name: MLX and the reference differ by $worst (tolerance $tol)")

  private def data(n: Int, seed: Int) = rnd(n, seed).toSeq
  private def ty(dt: DType, ds: Int*) = Ty(dt, Shape(ds.map(Dim.lit(_)): _*))

  agree("elementwise: add, mul, silu"):
    for
      a <- const[App](Shape(3, 4), data(12, 1)*)
      b <- const[App](Shape(3, 4), data(12, 2)*)
      s <- add[App](a, b)
      m <- mul[App](s, b)
      u <- silu[App](m)
      r <- read[App](u)
    yield r

  agree("concat along the middle axis"):
    for
      a <- const[App](Shape(2, 3, 4), data(24, 6)*)
      b <- const[App](Shape(2, 1, 4), data(8, 7)*)
      c <- const[App](Shape(2, 2, 4), data(16, 8)*)
      j <- concat[App](List(a, b, c), 1)
      r <- read[App](j)
    yield r

  agree("sigmoid, normalize, silu gate, decay gate"):
    for
      a <- const[App](Shape(3, 8), data(24, 11)*)
      b <- const[App](Shape(3, 8), data(24, 12)*)
      s <- sigmoid[App](a)
      n <- normalize[App](b, 1e-6f)
      sg <- siluGate[App](a, b, s)
      al <- const[App](Shape(8), data(8, 13)*)
      dt <- const[App](Shape(8), data(8, 14)*)
      g <- decayGate[App](al, a, dt)
      m <- concat[App](List(s, n, sg, g), 0)
      r <- read[App](m)
    yield r

  agree("scale by a constant"):
    for
      a <- const[App](Shape(3, 4), data(12, 31)*)
      s <- scale[App](a, 0.125f)
      r <- read[App](s)
    yield r

  agree("partial rope: the first dims rotate, the rest stay"):
    for
      x <- const[App](Shape(1, 2, 3, 8), data(48, 15)*)
      r <- rope[App](x, 5, 10000f, 4)
      o <- read[App](r)
    yield o


  agree("rope with the positions scaled"):
    for
      x <- const[App](Shape(1, 2, 5, 8), data(80, 30)*)
      r <- rope[App](x, 3, 10000f, 4, 4f)
      o <- read[App](r)
    yield o

  agree("rope with its own angle steps and a factor (Llama 3's, Phi-3's)"):
    for
      x <- const[App](Shape(1, 2, 5, 8), data(80, 32)*)
      r <- rope[App](x, 3, 10000f, 0, 1f, Vector(1.0f, 0.3f, 0.05f, 0.001f), 1.2f)
      o <- read[App](r)
    yield o

  agree("partial rope with its own angle steps"):
    for
      x <- const[App](Shape(1, 2, 5, 8), data(80, 33)*)
      r <- rope[App](x, 7, 10000f, 4, 1f, Vector(0.9f, 0.02f))
      o <- read[App](r)
    yield o

  agree("take along an axis"):
    for
      x <- const[App](Shape(1, 2, 6, 4), data(48, 31)*)
      i <- ids[App](Shape(3), 5, 0, 2)
      t <- take[App](x, i, 2)
      o <- read[App](t)
    yield o

  agree("attention under a mask: each query sees what its row allows"):
    val (n, t) = (3, 7)
    val mask = for q <- 0 until n; s <- 0 until t yield if (s + q) % 3 == 0 || s == t - 1 then 1f else 0f
    for
      q <- const[App](Shape(1, 4, n, 8), data(96, 32)*)
      k <- const[App](Shape(1, 2, t, 8), data(112, 33)*)
      v <- const[App](Shape(1, 2, t, 8), data(112, 34)*)
      m <- const[App](Shape(1, 1, n, t), mask*)
      qq <- cast[App](q, DType.BF16)
      kk <- cast[App](k, DType.BF16)
      vv <- cast[App](v, DType.BF16)
      a <- attentionMask[App](qq, kk, vv, 0.35f, m)
      f <- cast[App](a, DType.F32)
      o <- read[App](f)
    yield o


  agree("block mask: a selection per query, its incomplete block, and a dense row"):
    // 3 queries; 4 blocks of 2 tokens; 9 keys. Query 0 selects blocks 1 and 3, query 1 block 0, query 2 sees all its past
    val picked = Seq(0f, 1f, 0f, 1f, 1f, 0f, 0f, 0f, 0f, 0f, 0f, 0f)
    for
      p <- const[App](Shape(1, 3, 4), picked*)
      b <- ids[App](Shape(3, 3), 9, 8, 1, 8, 8, 1, 6, 6, 0)
      m <- blockMask[App](p, b, 2, 9)
      o <- read[App](m)
    yield o

  agree("depthwise causal convolution"):
    for
      x <- const[App](Shape(1, 9, 6), data(54, 16)*)
      w <- const[App](Shape(6, 4, 1), data(24, 17)*)
      c <- conv1d[App](x, w)
      r <- read[App](c)
    yield r

  agree("dilated depthwise convolution"):
    for
      x <- const[App](Shape(1, 14, 6), data(84, 18)*)
      w <- const[App](Shape(6, 3, 1), data(18, 19)*)
      c <- conv1d[App](x, w, 3)
      r <- read[App](c)
    yield r

  agree("signed square root keeps the sign and floors the size"):
    for
      x <- const[App](Shape(2, 9), (data(15, 20) :+ 0f :+ 1e-9f :+ -1e-9f)*)
      s <- signedSqrt[App](x, 1e-6f)
      r <- read[App](s)
    yield r

  // a table on a tier: the rows named, each a deterministic function of (row, column)
  private val tinyTier: WeightSource = new WeightSource:
    def load(name: String, ty: Ty) = throw new NoSuchElementException(name)
    override def rows(table: String, idx: Vector[Int], width: Int, group: Int, bits: Int, shardRows: Int) =
      idx.flatMap(r => Vector.tabulate(width)(c => ((r % 7) * 0.25 - c * 0.125) + (r / shardRows)))
  agree("rows of a table on a tier", tier = tinyTier, refWeights = tinyTier, tol = 1e-2):
    for
      i <- ids[App](Shape(2, 3), 5, 0, 11, 3, 3, 8)
      t <- qRows[App]("tbl", i, 8, 8, 4, 4)
      r <- read[App](t)
    yield r

  for (name, hk, hv, dk, dv) <- Seq(("generic kernel", 2, 4, 32, 16), ("packed kernel", 2, 4, 128, 16)) do
    agree(s"gated delta rule, $name: y and the state"):
      val n = 5
      for
        q <- const[App](Shape(1, n, hk, dk), data(n * hk * dk, 21).map(_ * 0.3f)*)
        k <- const[App](Shape(1, n, hk, dk), data(n * hk * dk, 22).map(_ * 0.3f)*)
        v <- const[App](Shape(1, n, hv, dv), data(n * hv * dv, 23)*)
        g <- const[App](Shape(1, n, hv), data(n * hv, 24).map(x => 0.5f + x * 0.4f)*)
        b <- const[App](Shape(1, n, hv), data(n * hv, 25).map(x => 0.5f + x * 0.4f)*)
        s <- const[App](Shape(1, hv, dv, dk), data(hv * dv * dk, 26).map(_ * 0.1f)*)
        ys <- deltaRule[App](q, k, v, g, b, s)
        yy <- read[App](ys._1)
        ss <- read[App](ys._2)
      yield yy ++ ss

  agree("relu: max(x, 0)"):
    for
      a <- const[App](Shape(3, 4), data(12, 5)*)
      u <- relu[App](a)
      r <- read[App](u)
    yield r

  agree("softmax and rmsnorm over the last axis"):
    for
      x <- const[App](Shape(2, 3, 8), data(48, 3)*)
      w <- const[App](Shape(8), data(8, 4).map(_ + 1.5f)*)
      s <- softmax[App](x)
      n <- rmsNorm[App](x, w, 1e-6f)
      a <- read[App](s)
      b <- read[App](n)
    yield a ++ b

  agree("a batched matmul"):
    for
      a <- const[App](Shape(2, 3, 5), data(30, 5)*)
      b <- const[App](Shape(2, 5, 4), data(40, 6)*)
      c <- matmul[App](a, b)
      r <- read[App](c)
    yield r

  agree("transpose, slice, slice-update"):
    for
      x <- const[App](Shape(2, 3, 4), data(24, 7)*)
      t <- transpose[App](x, 2, 0, 1)
      s <- slice[App](t, List(1, 0, 1), List(3, 2, 3))
      z <- zeros[App](ty(DType.F32, 4, 4, 4))
      u <- sliceUpdate[App](z, s, List(1, 2, 0))
      a <- read[App](s)
      b <- read[App](u)
    yield a ++ b

  agree("rope at an offset"):
    for
      x <- const[App](Shape(1, 2, 3, 8), data(48, 8)*)
      r <- rope[App](x, 5, 1000000f)
      d <- read[App](r)
    yield d

  agree("attention: grouped queries, keys longer than queries (a cache), causal"):
    for
      q <- const[App](Shape(1, 4, 2, 8), data(64, 9)*)
      k <- const[App](Shape(1, 2, 5, 8), data(80, 10)*)
      v <- const[App](Shape(1, 2, 5, 8), data(80, 11)*)
      o <- attention[App](q, k, v, (1.0 / math.sqrt(8)).toFloat, causal = true)
      d <- read[App](o)
    yield d

  agree("attention of one query"):
    for
      q <- const[App](Shape(1, 2, 1, 8), data(16, 12)*)
      k <- const[App](Shape(1, 2, 6, 8), data(96, 13)*)
      v <- const[App](Shape(1, 2, 6, 8), data(96, 14)*)
      o <- attention[App](q, k, v, 0.35f, causal = true)
      d <- read[App](o)
    yield d

  // quantized weights made by MLX itself: 4 bits, group 64, then read back for the reference
  private val (qw, qs, qb) = Mlx.quantize(Mlx.floats(rnd(6 * 128, 20), 6, 128), 64, 4)
  Mlx.evalAll(Seq(qw, qs, qb))
  private def asDoubles(a: Arr): Vector[Double] =
    if a.dtype == Dtype.UInt32 then
      Mlx.astype(a, Dtype.Int32).toInts.toVector.map(i => (i.toLong & 0xFFFFFFFFL).toDouble)
    else Mlx.astype(a, Dtype.Float32).toFloats.toVector.map(_.toDouble)
  private val mlxW = Map("w" -> qw, "s" -> qs, "b" -> qb)
  private val refW = WeightSource.of(mlxW.map((k, v) => k -> asDoubles(v)))
  private val qshape = (ty(DType.U32, 6, 16), ty(DType.F32, 6, 2), ty(DType.F32, 6, 2))

  agree("rows of a weight (a fused projection's part): the reference's slice and the backend's", mlxW, refW):
    for
      w <- weightRows[App]("s", Ty(DType.F32, Shape(6, 2)), 2, 5)
      o <- read[App](w)
    yield o

  agree("a quantized product (4 bits, group 64)", mlxW, refW):
    for
      x <- const[App](Shape(3, 128), data(384, 21)*)
      w <- weight[App]("w", qshape._1)
      s <- weight[App]("s", qshape._2)
      b <- weight[App]("b", qshape._3)
      y <- qmatmul[App](x, w, s, b, 64, 4)
      d <- read[App](y)
    yield d

  agree("embedding rows of a quantized table", mlxW, refW):
    for
      i <- ids[App](Shape(2, 2), 5, 0, 3, 3)
      w <- weight[App]("w", qshape._1)
      s <- weight[App]("s", qshape._2)
      b <- weight[App]("b", qshape._3)
      e <- embed[App](i, w, s, b, 64, 4)
      d <- read[App](e)
    yield d

  // three experts' quantized weights [3, 6, 128], made by MLX
  private val (ew, es, eb) = Mlx.quantize(Mlx.floats(rnd(3 * 6 * 128, 40), 3, 6, 128), 64, 4)
  Mlx.evalAll(Seq(ew, es, eb))
  private val mlxE = Map("w" -> ew, "s" -> es, "b" -> eb)
  private val refE = WeightSource.of(mlxE.map((k, v) => k -> asDoubles(v)))
  private val eshape = (ty(DType.U32, 3, 6, 16), ty(DType.F32, 3, 6, 2), ty(DType.F32, 3, 6, 2))

  for n <- Seq(2, 40) do
    agree(s"experts' matmul over $n tokens, 2 picks each (${if n * 2 < 64 then "as is" else "sorted by expert"})", mlxE, refE):
      val picks = Vector.tabulate(n * 2)(i => (i * 7 + i / 2) % 3)
      for
        x <- const[App](Shape(1, n, 1, 1, 128), data(n * 128, 41)*)
        i <- ids[App](Shape(1, n, 2), picks*)
        w <- weight[App]("w", eshape._1)
        s <- weight[App]("s", eshape._2)
        b <- weight[App]("b", eshape._3)
        y <- gatherQMatMul[App](x, w, s, b, i, 64, 4)
        d <- read[App](y)
      yield d

  for n <- Seq(2, 40) do
    agree(s"experts' matmul, an input for each pick, $n tokens", mlxE, refE):
      val picks = Vector.tabulate(n * 2)(i => (i * 5 + i / 2) % 3)
      for
        x <- const[App](Shape(1, n, 2, 1, 128), data(n * 2 * 128, 44)*)
        i <- ids[App](Shape(1, n, 2), picks*)
        w <- weight[App]("w", eshape._1)
        s <- weight[App]("s", eshape._2)
        b <- weight[App]("b", eshape._3)
        y <- gatherQMatMul[App](x, w, s, b, i, 64, 4)
        d <- read[App](y)
      yield d

  // gate, up [3, 64, 128] and down [3, 128, 64] experts: the whole expert MLP, as the Qwen3.5 MoE writes it
  private val (gw, gs, gb) = Mlx.quantize(Mlx.floats(rnd(3 * 64 * 128, 50), 3, 64, 128), 64, 4)
  private val (uw, us, ub) = Mlx.quantize(Mlx.floats(rnd(3 * 64 * 128, 51), 3, 64, 128), 64, 4)
  private val (dw, ds, db) = Mlx.quantize(Mlx.floats(rnd(3 * 128 * 64, 52), 3, 128, 64), 64, 4)
  Mlx.evalAll(Seq(gw, gs, gb, uw, us, ub, dw, ds, db))
  private val mlxG = Map("gw" -> gw, "gs" -> gs, "gb" -> gb, "uw" -> uw, "us" -> us, "ub" -> ub, "dw" -> dw, "ds" -> ds,
    "db" -> db)
  private val refG = WeightSource.of(mlxG.map((k, v) => k -> asDoubles(v)))

  for n <- Seq(2, 40) do
    agree(s"the expert MLP (gate, up, silu·up, down) over $n tokens: ${if n * 2 < 64 then "as is" else "sorted domain"}",
        mlxG, refG):
      val picks = Vector.tabulate(n * 2)(i => (i * 7 + i / 2) % 3)
      for
        x <- const[App](Shape(1, n, 1, 1, 128), data(n * 128, 53)*)
        i <- ids[App](Shape(1, n, 2), picks*)
        w1 <- weight[App]("gw", ty(DType.U32, 3, 64, 16)); s1 <- weight[App]("gs", ty(DType.F32, 3, 64, 2))
        b1 <- weight[App]("gb", ty(DType.F32, 3, 64, 2))
        w2 <- weight[App]("uw", ty(DType.U32, 3, 64, 16)); s2 <- weight[App]("us", ty(DType.F32, 3, 64, 2))
        b2 <- weight[App]("ub", ty(DType.F32, 3, 64, 2))
        w3 <- weight[App]("dw", ty(DType.U32, 3, 128, 8)); s3 <- weight[App]("ds", ty(DType.F32, 3, 128, 1))
        b3 <- weight[App]("db", ty(DType.F32, 3, 128, 1))
        g <- gatherQMatMul[App](x, w1, s1, b1, i, 64, 4)
        u <- gatherQMatMul[App](x, w2, s2, b2, i, 64, 4)
        gs0 <- silu[App](g)
        gu <- mul[App](gs0, u)
        y <- gatherQMatMul[App](gu, w3, s3, b3, i, 64, 4)
        d <- read[App](y)
      yield d

  agree("routing: top-k by score, take along, normalize by the sum, broadcast multiply, sum"):
    for
      s <- const[App](Shape(1, 3, 6), data(18, 42).map(math.abs)*)
      top <- topK[App](s, 2)
      picked <- takeAlong[App](s, top)
      total <- sum[App](picked, 2, keep = true)
      w <- div[App](picked, total)
      t <- const[App](Shape(1, 3, 6), data(18, 43)*)
      ty <- takeAlong[App](t, top)
      y <- reshape[App](ty, Shape(1, 3, 2, 1))
      wb <- reshape[App](w, Shape(1, 3, 2, 1))
      m <- mul[App](y, wb)
      mix <- sum[App](m, 2)
      o1 <- read[App](mix)
      o2 <- readInts[App](top)
    yield o1 ++ o2.grouped(2).flatMap(_.sorted).map(_.toFloat)

  agree("a sweep keeps what the program asks for and the answer is the same"):
    for
      a <- const[App](Shape(2, 2), 1, 2, 3, 4)
      b <- add[App](a, a)
      c <- mul[App](b, b)
      _ <- sweep[App](c)
      d <- add[App](c, c)
      r <- read[App](d)
    yield r

  private val stackName = "model.layers.0.mlp.switch_mlp.gate_proj.weight"
  private val stack = Mlx.floats(Array.fill(16)(0f), 4, 2, 2)

  agree("resident with no tier: ones, as the reference (the gates unchanged)", mlxWeights = Map(stackName -> stack),
    refWeights = new WeightSource { def load(name: String, ty: Ty) = Vector.fill(ty.shape.concrete.get.product.toInt)(0.0) }):
    for
      w <- weight[App](stackName, ty(DType.F32, 4, 2, 2))
      r <- resident[App](w, 0.5f)
      d <- read[App](r)
    yield d

  test("resident with a hot tier: 1 + alpha for the experts in a slot, 1 for the rest; the picks follow"):
    val tier = new ExpertTier:
      def resident(prefix: String, ids: Array[Int]) = None
      override def residents(prefix: String) =
        if prefix == "model.layers.0.mlp.switch_mlp" then Some(Array(false, false, true, false)) else None
    val p =
      for
        w <- weight[App](stackName, ty(DType.F32, 4, 2, 2))
        lean <- resident[App](w, 0.5f)
        gates <- const[App](Shape(1, 1, 4), 0.30f, 0.35f, 0.25f, 0.10f)
        pick <- mul[App](gates, lean)
        top <- topK[App](pick, 1)
        a <- read[App](lean)
        b <- readInts[App](top)
      yield (a, b)
    val (lean, top) = run(Throws.run(Tensor.handler[App, Throws % ShapeError, (Vector[Float], Vector[Int])](
      MlxBackend(Map(stackName -> stack), experts = tier))(p))).fold(e => fail(e.message), identity)
    assertEquals(lean.toList, List(1f, 1f, 1.5f, 1f))
    assertEquals(top.toList, List(2))   // 0.25 · 1.5 = 0.375 beats 0.35

  test("a weight declared with another shape is refused naming both"):
    val e = intercept[IllegalArgumentException]:
      run(Throws.run(Tensor.handler[App, Throws % ShapeError, T](MlxBackend(mlxW))(
        weight[App]("w", ty(DType.U32, 6, 15))))).toString
    assert(e.getMessage.contains("weight w") && e.getMessage.contains("6x16"), e.getMessage)

  test("a swept node is dead: asking for it is a mistake of the program"):
    val e = intercept[IllegalStateException]:
      run(Throws.run(Tensor.handler[App, Throws % ShapeError, Vector[Float]](MlxBackend(Map.empty))(
        for
          a <- const[App](Shape(1), 1f)
          b <- const[App](Shape(1), 2f)
          _ <- sweep[App](b)
          r <- read[App](a)
        yield r))).toString
    assert(e.getMessage.contains("swept"), e.getMessage)

  /** a random op is checked by its distribution, not by a value (SPEC §9) */
  private def draws(logits: Seq[Float], n: Int, temperature: Float, topK: Int, topP: Float): Vector[Int] =
    val b = MlxBackend(Map.empty)
    val out = run(Throws.run(Tensor.handler[App, Throws % ShapeError, Vector[Int]](b)(
      for
        x <- const[App](Shape(1, 1, logits.length), logits*)
        ts <- (0 until n).foldLeft(pure(Vector.empty[Int]): Vector[Int] ! App)((acc, i) =>
          for
            v <- acc
            s <- sample[App](x, temperature, topK, topP, 1000 + i)
            r <- readInts[App](s)
          yield v :+ r.head)
      yield ts))).toOption.get
    b.close()
    out

  test("sample: frequencies follow softmax(logits / temperature)"):
    val logits = Seq(2f, 1f, 0f, -1f)
    val n = 1500
    val got = draws(logits, n, 1f, 0, 1f)
    val z = logits.map(l => math.exp(l.toDouble)).sum
    for (l, i) <- logits.zipWithIndex do
      val p = math.exp(l.toDouble) / z
      val f = got.count(_ == i).toDouble / n
      assert(math.abs(f - p) < 0.045, s"token $i: frequency $f, probability $p")

  test("sample: top-k keeps the k likeliest, top-p the smallest set reaching p, a low temperature the likeliest"):
    val logits = Seq(3f, 2.5f, 0f, -1f, -2f)
    assert(draws(logits, 300, 1f, 2, 1f).toSet.subsetOf(Set(0, 1)), "top-k 2")
    assertEquals(draws(logits, 100, 1f, 1, 1f).toSet, Set(0))
    assert(draws(logits, 300, 1f, 0, 0.5f).toSet.subsetOf(Set(0, 1)), "top-p 0.5: softmax is ~.55 and .33 for the first two")
    assertEquals(draws(logits, 100, 0.05f, 0, 1f).toSet, Set(0))

  test("sample: the same seed gives the same draw, another seed may not"):
    val a = draws(Seq(1f, 1f, 1f, 1f), 40, 1f, 0, 1f)
    assertEquals(a, draws(Seq(1f, 1f, 1f, 1f), 40, 1f, 0, 1f))
    assert(a.toSet.size > 1)

  // SPEC §16.2: B rows each at its own position — the three operations a batched step uses
  agree("rope rows: each of 3 rows from its own position (the whole head, and a partial one)"):
    for
      x <- const[App](Shape(3, 2, 1, 8), data(48, 70)*)
      r <- ropeRows[App](x, List(0, 5, 17), 10000f)
      p <- const[App](Shape(3, 2, 1, 8), data(48, 71)*)
      q <- ropeRows[App](p, List(3, 1, 9), 1000000f, 4)
      a <- read[App](r)
      b <- read[App](q)
    yield a ++ b

  agree("write rows: row b of the new keys lands at position pos(b) of its own buffer"):
    for
      buf <- const[App](Shape(3, 2, 6, 4), data(144, 72)*)
      src <- const[App](Shape(3, 2, 1, 4), data(24, 73)*)
      w <- writeRows[App](buf, src, List(0, 5, 2))
      r <- read[App](w)
    yield r

  agree("attend rows: GQA, 3 rows of lengths 1, 4 and 6 over buffers of 6"):
    for
      q <- const[App](Shape(3, 4, 1, 8), data(96, 74)*)
      k <- const[App](Shape(3, 2, 6, 8), data(288, 75)*)
      v <- const[App](Shape(3, 2, 6, 8), data(288, 76)*)
      o <- attendRows[App](q, k, v, (1.0 / math.sqrt(8)).toFloat, List(1, 4, 6))
      r <- read[App](o)
    yield r

  agree("a batched step's attention equals each row apart: write, rope, attend over a shared buffer"):
    // row b alone is the single-sequence path (rope at its offset, slice-update, causal attention over its length)
    for
      k0 <- const[App](Shape(2, 2, 6, 8), data(192, 77)*)
      v0 <- const[App](Shape(2, 2, 6, 8), data(192, 78)*)
      qn <- const[App](Shape(2, 4, 1, 8), data(64, 79)*)
      kn <- const[App](Shape(2, 2, 1, 8), data(32, 80)*)
      vn <- const[App](Shape(2, 2, 1, 8), data(32, 81)*)
      qr <- ropeRows[App](qn, List(2, 4), 10000f)
      kr <- ropeRows[App](kn, List(2, 4), 10000f)
      kb <- writeRows[App](k0, kr, List(2, 4))
      vb <- writeRows[App](v0, vn, List(2, 4))
      o <- attendRows[App](qr, kb, vb, 0.35f, List(3, 5))
      r <- read[App](o)
    yield r

  // SPEC §16.4: B sequences, one token each, a state each — the delta rule and the convolution over a batch
  for (name, hk, hv, dk, dv) <- Seq(("generic kernel", 2, 4, 32, 16), ("packed kernel", 2, 4, 128, 16)) do
    agree(s"gated delta rule over a batch of 3 sequences of one token, $name"):
      val b0 = 3
      for
        q <- const[App](Shape(b0, 1, hk, dk), data(b0 * hk * dk, 31).map(_ * 0.3f)*)
        k <- const[App](Shape(b0, 1, hk, dk), data(b0 * hk * dk, 32).map(_ * 0.3f)*)
        v <- const[App](Shape(b0, 1, hv, dv), data(b0 * hv * dv, 33)*)
        g <- const[App](Shape(b0, 1, hv), data(b0 * hv, 34).map(x => 0.5f + x * 0.4f)*)
        b <- const[App](Shape(b0, 1, hv), data(b0 * hv, 35).map(x => 0.5f + x * 0.4f)*)
        s <- const[App](Shape(b0, hv, dv, dk), data(b0 * hv * dv * dk, 36).map(_ * 0.1f)*)
        ys <- deltaRule[App](q, k, v, g, b, s)
        yy <- read[App](ys._1)
        ss <- read[App](ys._2)
      yield yy ++ ss

  agree("conv1d over a batch: each sequence's window and its new token"):
    for
      x <- const[App](Shape(3, 4, 6), data(72, 37)*)
      w <- const[App](Shape(6, 4, 1), data(24, 38)*)
      c <- conv1d[App](x, w)
      r <- read[App](c)
    yield r
