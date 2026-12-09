package weft.app

import _root_.mlx.{Arr, Dtype, Mlx, Scope}
import okay.scala3.*
import okay.scala3.std.*
import weft.*
import weft.mlx.MlxBackend
import weft.models.*

import scala.util.Random

/** the decoder program end to end on a tiny random model, reference backend against MLX: the whole KV-cache path (a
 * prompt, then one token a step), both families (q/k norms, or projection biases), without a download */
class SyntheticSuite extends munit.FunSuite:
  type Row[X] = (Tensor + Throws % ShapeError + Emit % Int)[X]
  type Rest[X] = (Throws % ShapeError + Emit % Int)[X]
  type Failing[X] = (Throws % ShapeError)[X]
  given scope: Scope = new Scope
  override def afterAll(): Unit = scope.close()

  private val (hidden, inter, layers, heads, kvHeads, hd, vocab) = (64, 128, 2, 4, 2, 16, 64)
  private val rnd = new Random(42)
  private def randn(n: Int, s: Float): Array[Float] = Array.fill(n)((rnd.nextGaussian() * s).toFloat)

  private def weights(qkNorm: Boolean, bias: Boolean): Map[String, Arr] =
    val m = scala.collection.mutable.Map.empty[String, Arr]
    def lin(name: String, out: Int, in: Int, withBias: Boolean = false): Unit =
      val (w, s, b) = Mlx.quantize(Mlx.floats(randn(out * in, 0.08f), out, in), 64, 4)
      Mlx.evalAll(Seq(w, s, b))
      m(s"$name.weight") = w; m(s"$name.scales") = s; m(s"$name.biases") = b
      if withBias then m(s"$name.bias") = Mlx.floats(randn(out, 0.1f), out).eval()
    def norm(name: String, n: Int): Unit = m(name) = Mlx.floats(Array.fill(n)(1f + rnd.nextFloat() * 0.2f), n).eval()
    lin("model.embed_tokens", vocab, hidden)
    norm("model.norm.weight", hidden)
    for i <- 0 until layers do
      val p = s"model.layers.$i"
      norm(s"$p.input_layernorm.weight", hidden)
      norm(s"$p.post_attention_layernorm.weight", hidden)
      lin(s"$p.self_attn.q_proj", heads * hd, hidden, bias)
      lin(s"$p.self_attn.k_proj", kvHeads * hd, hidden, bias)
      lin(s"$p.self_attn.v_proj", kvHeads * hd, hidden, bias)
      lin(s"$p.self_attn.o_proj", hidden, heads * hd)
      if qkNorm then { norm(s"$p.self_attn.q_norm.weight", hd); norm(s"$p.self_attn.k_norm.weight", hd) }
      lin(s"$p.mlp.gate_proj", inter, hidden)
      lin(s"$p.mlp.up_proj", inter, hidden)
      lin(s"$p.mlp.down_proj", hidden, inter)
    m.toMap

  private def tyOf(a: Arr): Ty =
    val dt = a.dtype match
      case Dtype.Float32 => DType.F32
      case Dtype.UInt32 => DType.U32
      case other => sys.error(s"$other")
    Ty(dt, Shape(a.shape.map(d => Dim.lit(d.toLong))*))

  private def asDoubles(a: Arr): Vector[Double] =
    if a.dtype == Dtype.UInt32 then
      Mlx.astype(a, Dtype.Int32).toInts.toVector.map(i => (i.toLong & 0xFFFFFFFFL).toDouble)
    else a.toFloats.toVector.map(_.toDouble)

  private val cfg = DecoderConfig(hidden, inter, layers, heads, kvHeads, hd, vocab, 10000f, 1e-6f, 64, 4, Set.empty, true)

  private def tokens(b: Backend, cat: Catalog, prompt: Vector[Int], n: Int): Vector[Int] =
    run(Throws.run(Emit.each[Int, Rest, Failing, Vector[Int]](_ => pure(()))(
      Tensor.handler[Row, Rest, Vector[Int]](b)(
        Decoder.load[Row](cfg, cat).flatMap(_.generate[Row](prompt, n, Set.empty)))))) match
      case Right(t) => t
      case Left(e) => fail(e.message)

  private def logitsAfter(b: Backend, cat: Catalog, prompt: Vector[Int], next: Int): (Vector[Float], Vector[Float]) =
    type App[X] = (Tensor + Throws % ShapeError)[X]
    run(Throws.run(Tensor.handler[App, Throws % ShapeError, (Vector[Float], Vector[Float])](b)(
      for
        m <- Decoder.load[App](cfg, cat)
        c0 <- m.newCache[App](16)
        p <- Tensor.ids[App](Shape(1, prompt.length), prompt*)
        r1 <- m.step[App](p, c0)
        l1 <- Tensor.read[App](r1._1)
        n <- Tensor.ids[App](Shape(1, 1), next)
        r2 <- m.step[App](n, r1._2)
        l2 <- Tensor.read[App](r2._1)
      yield (l1, l2)))) match
      case Right(v) => v
      case Left(e) => fail(e.message)

  for (name, qkNorm, bias) <- Seq(("Qwen3 style (q/k norms)", true, false), ("Qwen2 style (biases)", false, true)) do
    test(s"$name: the reference and MLX agree on a prompt, a cached step, and the tokens that follow"):
      val w = weights(qkNorm, bias)
      val cat = Catalog.of(w.map((k, v) => k -> tyOf(v)))
      val prompt = Vector(3, 17, 5, 41, 8)
      val ref = () => ReferenceBackend(Map.empty, WeightSource.of(w.map((k, v) => k -> asDoubles(v))))
      val (r1, r2) = logitsAfter(ref(), cat, prompt, 9)
      val (m1, m2) = logitsAfter(MlxBackend(w), cat, prompt, 9)
      def worst(a: Vector[Float], b: Vector[Float]) = a.zip(b).map((x, y) => math.abs(x - y)).max
      println(f"$name: prompt logits differ by ${worst(r1, m1)}%.2e, cached step by ${worst(r2, m2)}%.2e " +
        f"(logits up to ${r1.map(math.abs).max}%.2f)")
      assert(worst(r1, m1) < 2e-3, "prompt logits")
      assert(worst(r2, m2) < 2e-3, "cached step logits")
      assertEquals(tokens(MlxBackend(w), cat, prompt, 8), tokens(ref(), cat, prompt, 8))

  /** the logits of each round for each sequence: B sequences of different lengths (prompts of 3, 14, 5 tokens in a
   * cache of 16, so one crosses its capacity), fed `next` tokens one at a time, stepped alone or all together */
  private def rounds(b: Backend, cat: Catalog, together: Boolean): Vector[Vector[Vector[Float]]] =
    type App[X] = (Tensor + Throws % ShapeError)[X]
    val prompts = Vector(Vector(3, 17, 5), Vector.tabulate(14)(i => (i * 5 + 1) % vocab), Vector(9, 2, 30, 4, 11))
    val next = Vector(Vector(7, 8, 9, 10), Vector(20, 21, 22, 23), Vector(40, 41, 42, 43))
    def seqs[A](xs: Vector[A ! App]): Vector[A] ! App =
      xs.foldLeft(pure(Vector.empty[A]): Vector[A] ! App)((acc, x) => acc.flatMap(v => x.map(v :+ _)))
    run(Throws.run(Tensor.handler[App, Throws % ShapeError, Vector[Vector[Vector[Float]]]](b)(
      for
        m <- Decoder.load[App](cfg, cat)
        // each prefill keeps the states already made (a sweep frees what it is not told to keep)
        states <- prompts.foldLeft(pure(Vector.empty[KvState]): Vector[KvState] ! App)((acc, p) =>
          acc.flatMap { done =>
            for
              c0 <- m.newCache[App](16, done.toList.flatMap(m.keep))
              ids <- Tensor.ids[App](Shape(1, p.length), p*)
              r <- m.step[App](ids, c0, done.toList.flatMap(m.keep))
            yield done :+ r._2 })
        out <-
          if together then
            def go(r: Int, sts: Vector[KvState], acc: Vector[Vector[Vector[Float]]]): Vector[Vector[Vector[Float]]] ! App =
              if r == next.head.length then pure(acc)
              else
                for
                  res <- m.stepMany[App](next.map(_(r)), sts)
                  flat <- Tensor.read[App](res._1)
                  rows = flat.grouped(vocab).toVector
                  all <- go(r + 1, res._2, acc :+ rows)
                yield all
            go(0, states, Vector.empty)
          else
            // each alone, then regrouped by round
            seqs(states.indices.toVector.map { i =>
              def go(r: Int, st: KvState, acc: Vector[Vector[Float]]): Vector[Vector[Float]] ! App =
                if r == next(i).length then pure(acc)
                else
                  for
                    ids <- Tensor.ids[App](Shape(1, 1), next(i)(r))
                    res <- m.step[App](ids, st, states.drop(i + 1).toList.flatMap(m.keep))
                    l <- Tensor.read[App](res._1)
                    all <- go(r + 1, res._2, acc :+ l)
                  yield all
              go(0, states(i), Vector.empty) }).map(perSeq => perSeq.transpose)
      yield out))) match
      case Right(v) => v
      case Left(e) => fail(e.message)

  test("stepMany: B sequences stepped together give each one's own logits (reference exactly, MLX to bf16 noise)"):
    val w = weights(qkNorm = true, bias = false)
    val cat = Catalog.of(w.map((k, v) => k -> tyOf(v)))
    val ref = () => ReferenceBackend(Map.empty, WeightSource.of(w.map((k, v) => k -> asDoubles(v))))
    def worst(a: Vector[Vector[Vector[Float]]], b: Vector[Vector[Vector[Float]]]) =
      a.flatten.flatten.zip(b.flatten.flatten).map((x, y) => math.abs(x - y)).max
    val alone = rounds(ref(), cat, together = false)
    val together = rounds(ref(), cat, together = true)
    assertEquals(together.length, 4)
    assertEquals(together.head.length, 3)
    assert(worst(alone, together) < 1e-6, s"reference: ${worst(alone, together)}")
    val mlxAlone = rounds(MlxBackend(w), cat, together = false)
    val mlxTogether = rounds(MlxBackend(w), cat, together = true)
    println(f"stepMany on MLX: together vs alone differ by ${worst(mlxAlone, mlxTogether)}%.2e, reference by ${worst(alone, mlxTogether)}%.2e")
    assert(worst(alone, mlxTogether) < 2e-3, "MLX together against the reference")
