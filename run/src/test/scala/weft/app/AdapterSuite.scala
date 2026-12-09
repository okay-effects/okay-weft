package weft.app

import _root_.mlx.{Arr, Dtype, Mlx, Scope}
import okay.scala3.*
import okay.scala3.std.*
import weft.*
import weft.mlx.MlxBackend
import weft.models.*

import scala.util.Random

/** LoRA adapters where a projection is not a plain one: the routed experts (a pair of low-rank matrices an expert) and
 * the fused projections of Phi (qkv, gate_up), without a download */
class AdapterSuite extends munit.FunSuite:
  type App[X] = (Tensor + Throws % ShapeError)[X]
  given scope: Scope = new Scope
  override def afterAll(): Unit = scope.close()
  private val rnd = new Random(7)
  private def randn(n: Int, s: Float): Array[Float] = Array.fill(n)((rnd.nextGaussian() * s).toFloat)

  private def runWith[A](b: Backend)(p: A ! App): A =
    run(Throws.run(Tensor.handler[App, Throws % ShapeError, A](b)(p))) match
      case Right(a) => a
      case Left(e) => fail(e.message)

  test("experts: each picked expert's low-rank part is added, as computed by hand (reference and MLX)"):
    val (e, in, r, out, n, k) = (4, 3, 2, 5, 3, 2)
    val xs = randn(n * in, 1f)
    val as = randn(e * in * r, 1f)
    val bs = randn(e * r * out, 1f)
    val ids = Vector(0, 3, 2, 2, 1, 0)
    val scale = 0.5f
    val base = randn(n * k * out, 1f)
    val expected = Vector.tabulate(n * k * out) { i =>
      val (t, j, o) = (i / (k * out), (i / out) % k, i % out)
      val ex = ids(t * k + j)
      val mid = Vector.tabulate(r)(q => (0 until in).map(c => xs(t * in + c).toDouble * as((ex * in + c) * r + q)).sum)
      (base(i) + scale * (0 until r).map(q => mid(q) * bs((ex * r + q) * out + o)).sum).toFloat
    }
    def program: Vector[Float] ! App =
      for
        x <- Tensor.const[App](Shape(1, n, 1, 1, in), xs*)
        idx <- Tensor.ids[App](Shape(1, n, k), ids*)
        y <- Tensor.const[App](Shape(1, n, k, 1, out), base*)
        a <- Tensor.const[App](Shape(e, in, r), as*)
        b <- Tensor.const[App](Shape(e, r, out), bs*)
        o <- Adapter.experts[App](QLinear(a, a, a, None, 0, 0, Some(LoraW(a, b, scale))), x, idx, y)
        data <- Tensor.read[App](o)
      yield data
    val ref = runWith(ReferenceBackend())(program)
    val mlx = runWith(MlxBackend(Map.empty))(program)
    assert(ref.zip(expected).forall((a, b) => math.abs(a - b) < 1e-4), "reference differs from the hand computation")
    assert(mlx.zip(expected).forall((a, b) => math.abs(a - b) < 1e-4), "MLX differs from the hand computation")

  // ---- a tiny decoder: the same adapter on fused files and on plain files gives the same logits
  private val (hidden, inter, layers, heads, kvHeads, hd, vocab) = (64, 128, 2, 4, 2, 16, 64)
  private def quant(out: Int, in: Int): (Arr, Arr, Arr) =
    val q = Mlx.quantize(Mlx.floats(randn(out * in, 0.08f), out, in), 64, 4)
    Mlx.evalAll(Seq(q._1, q._2, q._3))
    q
  private def put(m: scala.collection.mutable.Map[String, Arr], name: String, q: (Arr, Arr, Arr)): Unit =
    m(s"$name.weight") = q._1; m(s"$name.scales") = q._2; m(s"$name.biases") = q._3
  private def tyOf(a: Arr): Ty =
    val dt = a.dtype match
      case Dtype.Float32 => DType.F32
      case Dtype.UInt32 => DType.U32
      case other => sys.error(s"$other")
    Ty(dt, Shape(a.shape.map(d => Dim.lit(d.toLong))*))
  private def asDoubles(a: Arr): Vector[Double] =
    if a.dtype == Dtype.UInt32 then Mlx.astype(a, Dtype.Int32).toInts.toVector.map(i => (i.toLong & 0xFFFFFFFFL).toDouble)
    else a.toFloats.toVector.map(_.toDouble)
  private def rows(parts: Seq[Arr]): Arr = Mlx.concatenate(parts.toList, 0).eval()

  private def adapter(names: Seq[(String, Int, Int)], rank: Int): Map[String, Arr] =
    names.flatMap((k, in, out) => Seq(s"lora.$k.a" -> Mlx.floats(randn(in * rank, 0.3f), in, rank).eval(),
      s"lora.$k.b" -> Mlx.floats(randn(rank * out, 0.3f), rank, out).eval())).toMap

  private def logits(cfg: DecoderConfig, w: Map[String, Arr], scale: Float): Vector[Float] =
    val cat0 = Catalog.of(w.map((k, v) => k -> tyOf(v)))
    val cat = new Catalog:
      def ty(name: String) = cat0.ty(name)
      def names = cat0.names
      override def loraScale = scale
    runWith(ReferenceBackend(Map.empty, WeightSource.of(w.map((k, v) => k -> asDoubles(v)))))(
      for
        m <- Decoder.load[App](cfg, cat)
        c0 <- m.newCache[App](16)
        p <- Tensor.ids[App](Shape(1, 5), 3, 17, 5, 41, 8)
        r <- m.step[App](p, c0)
        l <- Tensor.read[App](r._1)
      yield l)

  test("fused projections: an adapter on q, k, v, gate, up gives the same logits as on the unfused files"):
    val plain = scala.collection.mutable.Map.empty[String, Arr]
    val fused = scala.collection.mutable.Map.empty[String, Arr]
    val emb = quant(vocab, hidden); put(plain, "model.embed_tokens", emb); put(fused, "model.embed_tokens", emb)
    val fn = Mlx.floats(Array.fill(hidden)(1.1f), hidden).eval()
    plain("model.norm.weight") = fn; fused("model.norm.weight") = fn
    val named = Seq.newBuilder[(String, Int, Int)]
    for i <- 0 until layers do
      val p = s"model.layers.$i"
      for n <- Seq("input_layernorm", "post_attention_layernorm") do
        val a = Mlx.floats(Array.fill(hidden)(1f + rnd.nextFloat() * 0.2f), hidden).eval()
        plain(s"$p.$n.weight") = a; fused(s"$p.$n.weight") = a
      val parts = Seq(("self_attn.q_proj", heads * hd, hidden), ("self_attn.k_proj", kvHeads * hd, hidden),
        ("self_attn.v_proj", kvHeads * hd, hidden), ("mlp.gate_proj", inter, hidden), ("mlp.up_proj", inter, hidden))
      val qs = parts.map((n, o, i) => (n, quant(o, i)))
      qs.foreach((n, q) => put(plain, s"$p.$n", q))
      def fuse(ns: Seq[String]) = (rows(ns.map(n => qs.find(_._1 == n).get._2._1)), rows(ns.map(n => qs.find(_._1 == n).get._2._2)),
        rows(ns.map(n => qs.find(_._1 == n).get._2._3)))
      put(fused, s"$p.self_attn.qkv_proj", fuse(Seq("self_attn.q_proj", "self_attn.k_proj", "self_attn.v_proj")))
      put(fused, s"$p.mlp.gate_up_proj", fuse(Seq("mlp.gate_proj", "mlp.up_proj")))
      val o = quant(hidden, heads * hd); put(plain, s"$p.self_attn.o_proj", o); put(fused, s"$p.self_attn.o_proj", o)
      val d = quant(hidden, inter); put(plain, s"$p.mlp.down_proj", d); put(fused, s"$p.mlp.down_proj", d)
      named ++= parts.map((n, o2, i2) => (s"$i.${n.split('.').last.stripSuffix("_proj")}", i2, o2))
    val lora = adapter(named.result(), 4)
    val cfgPlain = DecoderConfig(hidden, inter, layers, heads, kvHeads, hd, vocab, 10000f, 1e-6f, 64, 4, Set.empty, true)
    val without = logits(cfgPlain, plain.toMap, 1f)
    val withPlain = logits(cfgPlain, plain.toMap ++ lora, 2f)
    val withFused = logits(cfgPlain.copy(fused = true), fused.toMap ++ lora, 2f)
    val moved = without.zip(withPlain).map((a, b) => math.abs(a - b)).max
    val gap = withPlain.zip(withFused).map((a, b) => math.abs(a - b)).max
    println(f"the adapter moves the logits by $moved%.3f; fused and plain differ by $gap%.2e")
    assert(moved > 0.05f, "the adapter changes nothing")
    assert(gap < 1e-4f, s"fused and plain differ by $gap")

  // ---- a real mixture of experts (OLMoE): an adapter on layer 0's routed experts runs and moves the logits
  _root_.mlx.llm.Models.snapshot("mlx-community/OLMoE-1B-7B-0125-Instruct-4bit") match
    case None => test("OLMoE (not in the cache)")(println("skipped"))
    case Some(dir) =>
      test("OLMoE: an adapter on the routed experts of layer 0 changes the logits"):
        val family = LmFamily.parse(java.nio.file.Files.readString(dir.resolve("config.json")))
        val (e, h, im, r) = (64, 2048, 1024, 4)
        def pair(k: String, in: Int, out: Int) = Seq(s"$k.a" -> Mlx.floats(randn(e * in * r, 0.2f), e, in, r).eval(),
          s"$k.b" -> Mlx.floats(randn(e * r * out, 0.2f), e, r, out).eval())
        val tensors = pair("0.switch.gate", h, im) ++ pair("0.switch.up", h, im) ++ pair("0.switch.down", im, h)
        val path = java.nio.file.Files.createTempFile("olmoe-adapter", ".safetensors")
        Mlx.saveSafetensors(path.toString, tensors, Map("kind" -> "lora", "rank" -> "4", "alpha" -> "4"))
        val base = Catalog.fromDirectory(dir)
        val prompt = Vector(1, 2, 3, 4, 5, 6, 7, 8)
        def go(adapted: Boolean): Vector[Float] =
          val cat = if adapted then Catalog.withAdapter(base, path) else base
          val backend = Open.backend(dir, family, if adapted then Some(path) else None)
          val out = runWith(backend)(
            for
              m <- family.load[App](cat)
              s <- m.fresh[App](16)
              ids <- Tensor.ids[App](Shape(1, prompt.length), prompt*)
              rr <- m.step[App](ids, s)
              l <- Tensor.read[App](rr._1)
            yield l)
          backend.close()
          out
        val plain = go(false)
        val got = go(true)
        java.nio.file.Files.delete(path)
        val moved = plain.zip(got).map((a, b) => math.abs(a - b)).max
        println(s"OLMoE: the expert adapter moves the logits by $moved")
        assert(moved > 0.01f, "the adapter changes nothing")
